;;; rary-org.el --- Org notes and agenda as rary boards  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Two boards for any Org user, with no setup:
;;
;; - `rary-org-graph': one node for each note of a directory, one
;;   edge for each link between two notes.  A note is an Org file, or
;;   a heading with an ID property (the model of org-roam).  The scan
;;   reads the files as text in a temporary buffer: it does not visit
;;   them, it does not run their local variables or hooks, and it does
;;   not need org-roam.
;; - `rary-org-agenda': one column for each TODO keyword, one card for
;;   each TODO heading of the agenda files.  A drag of a card to
;;   another column changes the TODO state of the heading with
;;   `org-todo'.
;;
;; `rary-org-demo' writes example files to a new temporary directory
;; and opens both boards.

;;; Code:

(require 'cl-lib)
(require 'rary)
(require 'rary-text)
(require 'rary-file)
(require 'rary-showcase)
(require 'org)
(require 'org-id)

(declare-function rary-core-text-height "rary-core" (board id))

(defvar org-roam-directory)
(defvar org-log-setup)

(defgroup rary-org nil
  "Org notes and agenda as rary boards."
  :group 'rary)

(defcustom rary-org-save-after-change t
  "Non-nil means that the agenda board saves the Org buffer after a change.
The changes are a new TODO state, a new priority and the new IDs.
Nil leaves the buffer modified: save it yourself."
  :type 'boolean)

(defcustom rary-org-hide-done-days 7
  "The agenda board hides done headings that were closed more than N days ago.
A done heading without a CLOSED time stays.  Nil shows all."
  :type '(choice (const :tag "Show all" nil) natnum))

(defcustom rary-org-animate-limit 500
  "The note graph grows with an animation up to this number of notes.
A larger graph gets a grid spiral at once, with no animation.  The
growth of 500 notes shows about 30 frames per second; above, the read
of the notes and the draw make it slower than the layout."
  :type 'natnum)

;;; Scan

(cl-defstruct (rary-org-note (:copier nil))
  "A note: an Org file, or an Org heading with an ID."
  key file id title tag start end links)

(defvar rary-org--cache (make-hash-table :test #'equal)
  "Hash table from a file name to (MTIME . NOTES): the scan of the file.")

(defconst rary-org--file-re "\\`[^.#].*\\.org\\'"
  "Regexp of the Org file names that the scan reads.")

(defun rary-org--files (dir)
  "Return the Org files of DIR and its sub-directories, without hidden ones."
  (directory-files-recursively
   dir rary-org--file-re nil
   (lambda (d) (not (string-prefix-p "." (file-name-nondirectory d))))))

(defun rary-org--keyword (name)
  "Return the value of the first #+NAME: line of the buffer, or nil."
  (save-excursion
    (goto-char (point-min))
    (let ((case-fold-search t))
      (when (re-search-forward (format "^#\\+%s:[ \t]*\\(.*?\\)[ \t]*$" name) nil t)
        (match-string-no-properties 1)))))

(defun rary-org--parse (file)
  "Return the notes of FILE, whose text is in the current buffer.
The first note is the file note.  The others are the headings with an
ID.  The links of each note are a list of (\"id\" . ID) and (\"file\"
. ABSOLUTE-NAME); a link belongs to the deepest heading note around
it, else to the file note."
  (let* ((case-fold-search t)
         (tags (rary-org--keyword "filetags"))
         (fnote (make-rary-org-note
                 :key file :file file
                 :title (or (rary-org--keyword "title") (file-name-base file))
                 :tag (car (split-string (or tags "") "[: \t]+" t))))
         (first (save-excursion
                  (goto-char (point-min))
                  (if (re-search-forward "^\\*+ " nil t) (match-beginning 0) (point-max))))
         heads)
    (goto-char (point-min))
    (while (re-search-forward "^[ \t]*:ID:[ \t]+\\(\\S-+\\)[ \t]*$" nil t)
      (let ((id (match-string-no-properties 1)))
        (if (< (point) first)
            (unless (rary-org-note-id fnote)
              (setf (rary-org-note-id fnote) id))
          (save-excursion
            (when (re-search-backward "^\\(\\*+\\) \\(.*\\)$" nil t)
              (let ((level (length (match-string 1)))
                    (title (nth 1 (rary-text--split-heading (match-string-no-properties 2))))
                    (start (point)))
                (goto-char (line-end-position))
                (push (make-rary-org-note
                       :key (concat "id:" id) :file file :id id :title title
                       :tag (rary-org-note-tag fnote) :start start
                       :end (if (re-search-forward (format "^\\*\\{1,%d\\} " level) nil t)
                                (match-beginning 0)
                              (point-max)))
                      heads)))))))
    (goto-char (point-min))
    (while (re-search-forward "\\[\\[\\(id\\|file\\):\\([^]\n]+?\\)\\]" nil t)
      (let* ((pos (match-beginning 0))
             (type (downcase (match-string-no-properties 1)))
             (target (match-string-no-properties 2))
             (owner fnote))
        ;; The deepest heading note around the link owns it.
        (dolist (h heads)
          (when (and (<= (rary-org-note-start h) pos) (< pos (rary-org-note-end h))
                     (or (eq owner fnote) (> (rary-org-note-start h) (rary-org-note-start owner))))
            (setq owner h)))
        (when (equal type "file")
          (setq target (expand-file-name (replace-regexp-in-string "::.*" "" target)
                                         (file-name-directory file))))
        (unless (and (equal type "file") (not (string-suffix-p ".org" target)))
          (push (cons type target) (rary-org-note-links owner)))))
    (dolist (n (cons fnote heads))
      (setf (rary-org-note-links n) (nreverse (rary-org-note-links n))))
    (cons fnote (nreverse heads))))

(defun rary-org-scan-file (file)
  "Return the notes of the Org FILE.
Read the file as text: no mode, no local variables, no hooks.  Keep
the result in `rary-org--cache' until the modification time changes."
  (let ((mtime (file-attribute-modification-time (file-attributes file)))
        (hit (gethash file rary-org--cache)))
    (if (and hit (equal (car hit) mtime))
        (cdr hit)
      (let ((notes (with-temp-buffer
                     (insert-file-contents file)
                     (rary-org--parse file))))
        (puthash file (cons mtime notes) rary-org--cache)
        notes))))

(defun rary-org-scan (dir)
  "Return the notes of the Org files in DIR, with a progress report."
  (let* ((files (rary-org--files dir))
         (report (make-progress-reporter "Reading notes..." 0 (length files)))
         (i 0))
    (prog1 (cl-loop for f in files
                    append (rary-org-scan-file f)
                    do (progress-reporter-update report (cl-incf i)))
      (progress-reporter-done report))))

;;; Graph model

(defun rary-org-graph-model (notes dir)
  "Return the graph of NOTES as (NODES EDGES MISSING).
NODES is a list of (NODE-ID NOTE DEGREE).  The ID of a file note is its
file name relative to DIR, the ID of a heading note is \"id:\" and its
ID.  EDGES is a list of unique (FROM . TO) node IDs, without loops.
MISSING is the number of links to notes that are not in NOTES."
  (let ((ids (make-hash-table :test #'equal))
        (files (make-hash-table :test #'equal))
        (degree (make-hash-table :test #'equal))
        (seen (make-hash-table :test #'equal))
        (missing 0)
        edges)
    (cl-flet ((nid (n) (if (rary-org-note-start n)
                           (rary-org-note-key n)
                         (file-relative-name (rary-org-note-file n) dir))))
      (dolist (n notes)
        (when (rary-org-note-id n)
          (puthash (rary-org-note-id n) (nid n) ids))
        (unless (rary-org-note-start n)
          (puthash (rary-org-note-file n) (nid n) files)))
      (dolist (n notes)
        (pcase-dolist (`(,type . ,target) (rary-org-note-links n))
          (let ((to (gethash target (if (equal type "id") ids files)))
                (from (nid n)))
            (cond ((null to) (cl-incf missing))
                  ((or (equal to from) (gethash (cons from to) seen)))
                  (t (puthash (cons from to) t seen)
                     (cl-incf (gethash from degree 0))
                     (cl-incf (gethash to degree 0))
                     (push (cons from to) edges))))))
      (list (let ((done (make-hash-table :test #'equal)))
              ;; ponytail: a duplicate ID keeps its first note only.
              (cl-loop for n in notes
                       unless (gethash (nid n) done)
                       collect (progn (puthash (nid n) t done)
                                      (list (nid n) n (gethash (nid n) degree 0)))))
            (nreverse edges)
            missing))))

;;; Note nodes

(defun rary-org--note-view (src)
  "Show a note: its #+title as title, and its first lines as text.
SRC is (TITLE TEXT FORMAT DATA).  A function of `rary-text-view-functions'."
  (pcase-let ((`(,title ,text ,format ,data) src))
    (let ((case-fold-search t))
      (when (and (equal (plist-get data :ref-type) "file")
                 (string-match "^#\\+title:[ \t]*\\(.*?\\)[ \t]*$" text))
        (setq title (match-string 1 text))))
    (list title
          ;; ponytail: the first 12 lines, not the lines that fit the node.
          (string-join (take 12 (cl-remove-if (lambda (l) (string-match-p "\\`\\(?:#\\+\\|[ \t]*:[^ \t]+:\\)" l))
                                              (split-string text "\n")))
                       "\n")
          format data)))

(defun rary-org--node-size (degree)
  "Return (W . H) of a note node with DEGREE links."
  (let ((d (min degree 12)))
    (cons (+ 240 (* 8 d)) (+ 120 (* 5 d)))))

(defun rary-org--color-keys (notes dir)
  "Return the color key function for NOTES in DIR.
The key is the first file tag when a note has one, else the
sub-directory of the note."
  (if (cl-some #'rary-org-note-tag notes)
      (lambda (n) (or (rary-org-note-tag n) "No tag"))
    (lambda (n) (let ((d (file-name-directory (file-relative-name (rary-org-note-file n) dir))))
                  (if d (directory-file-name d) "Top")))))

(defun rary-org--palette (keys)
  "Return an alist (KEY . COLOR) for the list KEYS, the most frequent first.
The 7 most frequent keys get the first colors of `rary-colors', the
others the last color."
  (let ((counts nil))
    (dolist (k keys)
      (cl-incf (alist-get k counts 0 nil #'equal)))
    (setq counts (sort counts (lambda (a b) (> (cdr a) (cdr b)))))
    (cl-loop with n = (length rary-colors)
             for (k . c) in counts
             for i from 0
             collect (list k (cdr (nth (min i (1- n)) rary-colors)) c))))

(defun rary-org--strong (color)
  "Return a strong variant of the fill COLOR for text on any background."
  (pcase-let* ((`(,r ,g ,b) (mapcar (lambda (s) (/ (logand (ash color (- s)) 255) 255.0)) '(16 8 0)))
               (`(,h ,_ ,_) (color-rgb-to-hsl r g b)))
    (apply #'logior (cl-mapcar (lambda (c s) (ash (round (* 255 c)) s))
                               (color-hsl-to-rgb h 0.65 0.5) '(16 8 0)))))

(defun rary-org--legend (palette)
  "Show PALETTE, a value of `rary-org--palette', as a legend in the HUD."
  (rary-set-hud
   (cl-loop for (k color count) in (take 8 palette)
            for i from 0
            collect (list (format "\u25a0 %s  %d" k count) 0.99 (+ 12 (* 20 i)) 'right 11
                          (rary-org--strong color)))))

;;; Graph board

(defvar-local rary-org--focus nil
  "ID of the note of the neighbors-only mode, or nil.")

(defun rary-org--note-nodes ()
  "Return the note nodes of the current board."
  (cl-remove-if-not (lambda (n) (equal (plist-get (rary-node-data n) :view) "note")) (rary-nodes)))

(defun rary-org--add-note (id note degree color x y)
  "Add the node ID for NOTE with DEGREE links and COLOR at X, Y.  Return ID."
  (let ((size (rary-org--node-size degree))
        (rel (file-relative-name (rary-org-note-file note))))
    (if (rary-org-note-start note)
        (rary-text-add-ref-node "org-id" (rary-org-note-id note)
                                :id id :x x :y y :w (car size) :h (cdr size) :color color
                                :data (list :ref-file rel :view "note"))
      (rary-text-add-ref-node "file" (rary-org-note-file note)
                              :id id :x x :y y :w (car size) :h (cdr size) :color color
                              :data (list :view "note")))))

(defun rary-org--grid (ids x0 y0)
  "Put the nodes IDS in a grid of 6 columns with its top left at X0, Y0."
  (cl-loop for id in ids
           for i from 0
           do (rary-move-node id (+ x0 (* 300 (% i 6))) (+ y0 (* 170 (/ i 6))))))

(defun rary-org--order (ids edges)
  "Return the linked IDS in growth order, as a list (ID . PARENT).
Breadth first from the node with the most links of each component,
the largest component first.  EDGES is a list of (FROM . TO)."
  (let ((adj (make-hash-table :test #'equal))
        (done (make-hash-table :test #'equal))
        out)
    (pcase-dolist (`(,a . ,b) edges)
      (push b (gethash a adj))
      (push a (gethash b adj)))
    (dolist (root (sort (cl-remove-if-not (lambda (id) (gethash id adj)) ids)
                        (lambda (a b) (> (length (gethash a adj)) (length (gethash b adj))))))
      (unless (gethash root done)
        (puthash root t done)
        (let ((queue (list (cons root nil))))
          (while queue
            (let ((it (pop queue)))
              (push it out)
              (dolist (nb (gethash (car it) adj))
                (unless (gethash nb done)
                  (puthash nb t done)
                  (setq queue (nconc queue (list (cons nb (car it))))))))))))
    (nreverse out)))

(defun rary-org--seed (parent k)
  "Return the start point (X . Y) of the K-th node of a growth, near PARENT.
Without PARENT, the point is on a large spiral around the origin."
  (let ((a (* k 2.39996)))
    (if-let* ((p (and parent (rary-node parent))))
        (cons (+ (rary-node-x p) (* 300 (cos a))) (+ (rary-node-y p) (* 300 (sin a))))
      (let ((r (* 500 (sqrt k))))
        (cons (* r (cos a)) (* r (sin a)))))))

(defun rary-org--spiral (ids)
  "Return the places of IDS on a grid: a hash table from ID to (X . Y).
The first ID gets the cell nearest the origin, the next IDs the next
nearest cells.  A cell is larger than a note node, so no two nodes
overlap.  The cost is O(N log N)."
  (let* ((r (1+ (ceiling (sqrt (length ids)))))
         (cells (sort (cl-loop for i from (- r) to r
                               nconc (cl-loop for j from (- r) to r
                                              collect (cons (* i 360) (* j 200))))
                      (lambda (a b) (< (+ (* (car a) (car a)) (* (cdr a) (cdr a)))
                                       (+ (* (car b) (car b)) (* (cdr b) (cdr b)))))))
         (out (make-hash-table :test #'equal)))
    (cl-loop for id in ids
             for cell in cells
             do (puthash id cell out))
    out))

(defun rary-org--edge-specs (edges)
  "Return the board edges of the model EDGES as a list (ID FROM TO KIND).
Two links in opposite directions make one edge of kind `line'."
  (let ((set (make-hash-table :test #'equal)))
    (dolist (e edges)
      (puthash e t set))
    (cl-loop for (a . b) in edges
             for back = (gethash (cons b a) set)
             unless (and back (string< b a))
             collect (list (concat a ">" b) a b (if back 'line 'arrow)))))

(defun rary-org--layout-running-p ()
  "Return non-nil when the layout of the current board runs."
  (assoc 'layout rary--anims))

(defun rary-org--place-unlinked (ids)
  "Put the unlinked note nodes IDS in a grid at the right of the other nodes."
  (when ids
    (let ((others (cl-remove-if (lambda (n) (member (rary-node-id n) ids)) (rary-nodes))))
      (rary-org--grid ids
                      (if others (+ 200 (cl-loop for n in others
                                                 maximize (+ (rary-node-x n) (rary-node-w n))))
                        0)
                      (if others (cl-loop for n in others minimize (rary-node-y n)) 0)))))

(defun rary-org--build (model palette key)
  "Fill the empty current board with the graph MODEL.
PALETTE and KEY give the color of each note.  The linked notes grow
from the center with a live layout, up to `rary-org-animate-limit'
notes; the unlinked notes go to a grid at the right.  Return the
message for the echo area."
  (pcase-let* ((`(,nodes ,edges ,_) model)
               (info (make-hash-table :test #'equal))
               (order (rary-org--order (mapcar #'car nodes) edges))
               (unlinked (cl-loop for (id _ d) in nodes when (zerop d) collect id))
               (animate (and rary-animate (<= (length nodes) rary-org-animate-limit)
                             (rary--visible-p)))
               (specs (make-hash-table :test #'equal))
               (queue order)
               (start (float-time))
               (step (max 6 (/ (length order) 10)))
               (next-layout step)
               (added 0)
               (linked nil))
    (pcase-dolist (`(,id ,note ,d) nodes)
      (puthash id (cons note d) info))
    ;; The edges of each node, to add them with their second node.
    (dolist (spec (rary-org--edge-specs edges))
      (push spec (gethash (nth 1 spec) specs))
      (push spec (gethash (nth 2 spec) specs)))
    (cl-labels
        ((add (it)
           (pcase-let* ((`(,id . ,parent) it)
                        (`(,note . ,d) (gethash id info))
                        (xy (rary-org--seed (if animate parent t) added))
                        (rary-inhibit-undo t))
             (rary-org--add-note id note d (nth 1 (assoc (funcall key note) palette))
                                 (car xy) (cdr xy))
             (when animate
               (rary-fade-node id 0.0 1.0 0.4))
             (push id linked)
             (cl-incf added)
             (pcase-dolist (`(,eid ,a ,b ,kind) (gethash id specs))
               (when (and (rary-node a) (rary-node b))
                 (rary-add-edge a b :id eid :kind kind)))))
         (finish ()
           (let ((rary-inhibit-undo t))
             (dolist (id unlinked)
             (pcase-let ((`(,note . ,d) (gethash id info)))
                 (rary-org--add-note id note d (nth 1 (assoc (funcall key note) palette)) 0 0)))
             (rary-org--place-unlinked unlinked))
           ;; The growth is not an undo step.
           (rary--reset-undo)
           (rary-select nil)
           (set-buffer-modified-p nil)
           (apply #'rary-animate-view (rary--fit-target 60))))
      (if (not animate)
          (let ((rary-animate nil)
                (places (and (> (length nodes) rary-org-animate-limit)
                                (rary-org--spiral (mapcar #'car order)))))
            (mapc #'add order)
            ;; ponytail: a graph above `rary-org-animate-limit' gets a grid
            ;; spiral in breadth first order: no overlap, but long edges.
            ;; The module layout of 2000 nodes takes about 0.5 s.
            (if places
                (maphash (lambda (id xy) (rary-move-node id (car xy) (cdr xy))) places)
              (when linked
                (rary-layout linked)))
            (finish))
        ;; The view starts at the center and follows the growth.
        (let ((s (* 0.8 rary--scale)))
          (rary-set-view (- (/ (rary--width) 2.0 s)) (- (/ (rary--height) 2.0 s)) 0.8))
        (rary-showcase--follow (lambda () (null queue)))
        (rary-run-animation
         'rary-org-grow
         (lambda (now)
           (cond ((or (null now) (= now 1.0e+INF))
                  (mapc #'add queue)
                  (setq queue nil)
                  (rary-stop-animation 'layout t)
                  (finish)
                  nil)
                 (queue
                  ;; The growth takes about 4 seconds for any size.
                  (while (and queue (< added (* (length order) (/ (- now start) 4.0))))
                    (add (pop queue)))
                  (when (or (>= added next-layout) (null queue))
                    (setq next-layout (+ added step))
                    (rary-layout linked))
                  t)
                 ((rary-org--layout-running-p) t)
                 (t (finish) nil)))))
      (format "%d notes, %d links%s" (length nodes) (length edges)
              (if animate "" (format " (%s)" (if (> (length nodes) rary-org-animate-limit)
                                                 (format "more than %d notes: spiral layout, no animation"
                                                         rary-org-animate-limit)
                                               "no animation")))))))

(defun rary-org--dir ()
  "Return the default note directory."
  (file-name-as-directory
   (expand-file-name
    (or (and (featurep 'org-roam) (bound-and-true-p org-roam-directory)) org-directory))))

;;;###autoload
(defun rary-org-graph (dir)
  "Show the notes of DIR and the links between them on a new board.
A note is an Org file, or an Org heading with an ID property.  The
edges are the id: links and the file: links between notes.  DIR
defaults to `org-roam-directory' when org-roam is loaded, else to
`org-directory'.  With a prefix argument, ask for DIR.  Return the
board buffer."
  (interactive (list (if current-prefix-arg
                         (read-directory-name "Note directory: " (rary-org--dir) nil t)
                       (rary-org--dir))))
  (setq dir (file-name-as-directory (expand-file-name dir)))
  (unless (file-directory-p dir)
    (user-error "No directory %s" dir))
  (let* ((t0 (float-time))
         (notes (rary-org-scan dir))
         (scan (- (float-time) t0))
         (buf (generate-new-buffer (format "*Org notes: %s*"
                                           (file-name-nondirectory (directory-file-name dir))))))
    (with-current-buffer buf
      (setq default-directory dir)
      (rary-file-mode)
      (rary-org-graph-mode 1))
    (switch-to-buffer buf)
    (rary--fit (selected-window))
    (let* ((model (rary-org-graph-model notes dir))
           (key (rary-org--color-keys notes dir))
           (palette (rary-org--palette (mapcar key notes)))
           (msg (rary-org--build model palette key)))
      (rary-org--legend palette)
      (set-buffer-modified-p nil)
      (message "%s; read in %.2f s%s" msg scan
               (if (> (nth 2 model) 0) (format "; %d links to missing notes" (nth 2 model)) "")))
    buf))

(defun rary-org-graph-refresh ()
  "Read the notes again and update the graph board.
The nodes keep their places.  The new notes go next to a linked note,
or to a grid at the right.  The nodes of deleted notes go away."
  (interactive)
  (rary--check)
  (let* ((dir default-directory)
         (notes (rary-org-scan dir))
         (model (rary-org-graph-model notes dir))
         (key (rary-org--color-keys notes dir))
         (palette (rary-org--palette (mapcar key notes)))
         (want (make-hash-table :test #'equal))
         (wanted-edges (make-hash-table :test #'equal))
         new-linked new-unlinked)
    (pcase-dolist (`(,id ,note ,d) (nth 0 model))
      (puthash id (cons note d) want))
    (pcase-dolist (`(,eid ,a ,b ,kind) (rary-org--edge-specs (nth 1 model)))
      (puthash eid (list a b kind) wanted-edges))
    (when rary-org--focus
      (rary-org-neighbors))
    (rary-undo-group
      (dolist (n (rary-org--note-nodes))
        (unless (gethash (rary-node-id n) want)
          (rary-delete-node (rary-node-id n))))
      (dolist (e (rary-edges))
        (let ((spec (gethash (rary-edge-id e) wanted-edges)))
          (cond ((and (null spec) (gethash (rary-edge-from e) want) (gethash (rary-edge-to e) want))
                 (rary-delete-edge (rary-edge-id e)))
                ((and spec (not (eq (nth 2 spec) (rary-edge-kind e))))
                 (rary-update-edge (rary-edge-id e) :kind (nth 2 spec))))))
      (pcase-dolist (`(,id ,note ,d) (nth 0 model))
        (let ((color (nth 1 (assoc (funcall key note) palette)))
              (size (rary-org--node-size d)))
          (if-let* ((n (rary-node id)))
              (progn
                (rary-text--refresh-node n)
                (unless (and (eql (rary-node-color n) color) (= (rary-node-w n) (car size))
                             (= (rary-node-h n) (cdr size)))
                  (rary-update-node id :color color :w (car size) :h (cdr size))))
            (rary-org--add-note id note d color 0 0)
            (push id (if (zerop d) new-unlinked new-linked)))))
      (maphash (lambda (eid spec)
                 (unless (rary-edge eid)
                   (rary-add-edge (nth 0 spec) (nth 1 spec) :id eid :kind (nth 2 spec))))
               wanted-edges)
      ;; A new linked note starts next to an old neighbor.
      (cl-loop for id in new-linked
               for k from 0
               do (let* ((nb (cl-loop for e in (rary-node-edges id)
                                      for o = (if (equal (rary-edge-from e) id)
                                                  (rary-edge-to e) (rary-edge-from e))
                                      unless (member o new-linked) return o))
                         (xy (rary-org--seed nb k)))
                    (rary-move-node id (car xy) (cdr xy))))
      (rary-org--place-unlinked new-unlinked))
    (when new-linked
      (rary-layout new-linked))
    (rary--fade-in (append new-linked new-unlinked))
    (rary-org--legend palette)
    (message "%d notes, %d new" (hash-table-count want)
             (+ (length new-linked) (length new-unlinked)))))

(defun rary-org--note-id-at ()
  "Return the ID of the single selected note node, or signal a `user-error'."
  (let ((n (rary-text--selected)))
    (unless (equal (plist-get (rary-node-data n) :view) "note")
      (user-error "Select a note"))
    (rary-node-id n)))

(defun rary-org-find ()
  "Ask for a note with completion, then select it and center the view on it."
  (interactive)
  (rary--check)
  (let* ((cands (mapcar (lambda (n) (cons (format "%s  (%s)" (rary-node-title n) (rary-node-id n))
                                          (rary-node-id n)))
                        (rary-org--note-nodes)))
         (id (cdr (assoc (completing-read "Note: " cands nil t) cands)))
         (n (rary-node id))
         (zoom (max 0.9 (nth 2 (rary-view))))
         (s (* zoom rary--scale)))
    (rary-select (list id))
    (rary-animate-view (- (+ (rary-node-x n) (/ (rary-node-w n) 2.0)) (/ (rary--width) 2.0 s))
                       (- (+ (rary-node-y n) (/ (rary-node-h n) 2.0)) (/ (rary--height) 2.0 s))
                       zoom 0.5)))

(defun rary-org-neighbors (&optional id)
  "Show only note ID and its neighbors: dim the other nodes.
Without ID, use the selected note.  When the mode is on, turn it off.
Return non-nil when the mode is on."
  (interactive)
  (rary--check)
  (if rary-org--focus
      (progn (setq rary-org--focus nil)
             (dolist (n (rary-nodes))
               (rary-fade-node (rary-node-id n) 0.12 1.0 0.3))
             (message "All notes")
             nil)
    (setq id (or id (rary-org--note-id-at)))
    (let ((keep (cons id (mapcar (lambda (e) (if (equal (rary-edge-from e) id)
                                                 (rary-edge-to e) (rary-edge-from e)))
                                 (rary-node-edges id)))))
      (setq rary-org--focus id)
      (dolist (n (rary-nodes))
        (unless (member (rary-node-id n) keep)
          (rary-fade-node (rary-node-id n) 1.0 0.12 0.3)))
      (message "%d neighbors of %s; press %s again to show all"
               (1- (length (delete-dups keep))) (rary-node-title (rary-node id))
               (key-description (where-is-internal #'rary-org-neighbors nil t)))
      t)))

(defun rary-org--note-text (title id)
  "Return the text of a new note file with TITLE and ID."
  (format ":PROPERTIES:\n:ID:       %s\n:END:\n#+title: %s\n\n" id title))

(defun rary-org--slug (title)
  "Return a file name part for TITLE: lower case words joined by dashes."
  (let ((s (string-trim (replace-regexp-in-string "[^[:alnum:]]+" "-" (downcase title)) "-+" "-+")))
    (if (string-empty-p s) "note" s)))

(defun rary-org--append-link (file end id title)
  "Insert a link to ID with TITLE at END in FILE, or at its end when END is nil.
Use the live buffer of FILE and save it, else write the file."
  (let ((link (format "[[id:%s][%s]]\n" id title)))
    (cl-flet ((ins ()
                (goto-char (or end (point-max)))
                (unless (bolp) (insert "\n"))
                (insert link)))
      (if-let* ((buf (find-buffer-visiting file)))
          (with-current-buffer buf
            (save-excursion (save-restriction (widen) (ins)))
            (save-buffer))
        (with-temp-buffer
          (insert-file-contents file)
          (ins)
          (write-region nil nil file nil 'silent))))))

(defun rary-org-new-linked-note (title &optional confirm)
  "Make a new note with TITLE and link the selected note to it.
The new note is a file in the board directory with an ID and a
#+title line.  The link goes to the end of the selected note (its
file, or its heading subtree).  Interactively, or with CONFIRM, ask
first.  Return the node ID of the new note."
  (interactive (list (read-string "Title of the new note: ") t))
  (rary--check)
  (let* ((src-id (rary-org--note-id-at))
         (src (rary-node src-id))
         (src-file (rary-text--ref-file src))
         (heading (equal (plist-get (rary-node-data src) :ref-type) "org-id"))
         (file (expand-file-name (format "%s-%s.org" (format-time-string "%Y%m%d%H%M%S")
                                         (rary-org--slug title))))
         (id (org-id-uuid)))
    (when (string-empty-p (string-trim title))
      (user-error "Give a title"))
    (when (file-exists-p file)
      (user-error "File %s exists" file))
    (when (or (not confirm)
              (y-or-n-p (format "Make %s and add a link at the end of %s? "
                                (file-relative-name file) (rary-node-title src))))
      (write-region (rary-org--note-text title id) nil file nil 'silent nil 'excl)
      (rary-org--append-link
       src-file
       (and heading
            (rary-text--in-file src-file (lambda () (nth 3 (rary-text--subtree
                                                            (plist-get (rary-node-data src) :ref))))))
       id title)
      (rary-org-graph-refresh)
      (let ((new (file-relative-name file)))
        (rary-select (list new))
        (rary-reveal-node new)
        (message "Made %s; RET opens it" new)
        new))))

(defun rary-org-open-note ()
  "Visit the file of the selected note at its place."
  (interactive)
  (rary-org--note-id-at)
  (rary-text-visit-source))

(defun rary-org--graph-menu (menu hit x y)
  "Add the note graph items to the context MENU of HIT at X, Y."
  (ignore x y)
  (when (bound-and-true-p rary-org-graph-mode)
    (pcase hit
      (`(node ,id . ,_)
       (when (equal (plist-get (rary-node-data (rary-node id)) :view) "note")
         (define-key-after menu [rary-org-sep] menu-bar-separator)
         (define-key-after menu [rary-org-neighbors]
           `(menu-item (if rary-org--focus "Show all notes" "Show neighbors only")
                       rary-org-neighbors))
         (define-key-after menu [rary-org-open] '(menu-item "Open note" rary-org-open-note))
         (define-key-after menu [rary-org-new]
           '(menu-item "New note linked to this one..." rary-org-new-linked-note))))
      ('nil
       (define-key menu [rary-org-refresh] '(menu-item "Read the notes again" rary-org-graph-refresh))
       (define-key menu [rary-org-find] '(menu-item "Find note..." rary-org-find)))))
  menu)

(add-hook 'rary-context-menu-functions #'rary-org--graph-menu)

(defvar-keymap rary-org-graph-mode-map
  :doc "Keys of a note graph board."
  "/" #'rary-org-find
  "s" #'rary-org-find
  "v" #'rary-org-neighbors
  "o" #'rary-org-open-note
  "N" #'rary-org-new-linked-note
  "g" #'rary-org-graph-refresh)

(define-minor-mode rary-org-graph-mode
  "Minor mode of a board that shows the notes of a directory.
The directory is the `default-directory' of the board.

\\{rary-org-graph-mode-map}"
  :lighter " Notes")

(defun rary-org--after-load ()
  "Turn on `rary-org-graph-mode' on a board file that shows notes."
  (when (rary-org--note-nodes)
    (rary-org-graph-mode 1)))

;;;###autoload
(add-hook 'rary-file-after-load-hook #'rary-org--after-load)

;;; Agenda board

(defvar-local rary-org--agenda nil
  "Plist of the agenda board: :files :mode :tag :category.
:mode is `ids' or `read-only'.")

(defvar-local rary-org--markers nil
  "Hash table from a card ID to the marker of its heading (read-only mode).")

(defvar-local rary-org--states nil
  "Hash table from a card ID to the TODO state that its column shows.")

(defvar-local rary-org--columns nil
  "TODO keywords of the columns, in order.")

(defvar-local rary-org--categories nil
  "Alist (CATEGORY COLOR COUNT) of the agenda board, or nil for one category.")

(defvar rary-org--tidy-timer nil "Timer of the next tidy of a board, or nil.")

(defconst rary-org--col-w 300 "Width of an agenda column.")
(defconst rary-org--card-w 260 "Width of an agenda card.")
(defconst rary-org--gap 40 "Gap between two agenda columns.")

(defun rary-org--today ()
  "Return the time of the start of today."
  (org-time-string-to-time (format-time-string "%Y-%m-%d")))

(defun rary-org--date (time)
  "Return TIME as YYYY-MM-DD."
  (format-time-string "%Y-%m-%d" time))

(defun rary-org--task ()
  "Return the plist of the TODO heading at point in an Org buffer, or nil.
Keys: :title :todo :done :priority :tags :scheduled :deadline :closed
:category :id :file :pos."
  (let ((todo (org-get-todo-state)))
    (when todo
      (setq todo (substring-no-properties todo)))
    (when todo
      (let ((closed (org-entry-get nil "CLOSED")))
        (list :title (substring-no-properties (org-get-heading t t t t)) :todo todo
              :done (and (member todo org-done-keywords) t)
              :priority (nth 3 (org-heading-components))
              :tags (org-get-tags)
              :scheduled (org-get-scheduled-time (point))
              :deadline (org-get-deadline-time (point))
              :closed (and closed (org-time-string-to-time closed))
              :category (org-get-category)
              :id (org-entry-get nil "ID")
              :file (buffer-file-name (buffer-base-buffer))
              :pos (point))))))

(defun rary-org--late-p (task)
  "Return non-nil when the deadline of TASK is before today and TASK is not done."
  (let ((deadline (plist-get task :deadline)))
    (and deadline (not (plist-get task :done)) (time-less-p deadline (rary-org--today)))))

(defun rary-org--card-color (task)
  "Return the fill color of the card of TASK.
Red for an overdue task.  Else the color of its category when the board
has two categories or more, else the color of its priority."
  (cl-flet ((named (name) (cdr (assoc name rary-colors))))
    (cond ((rary-org--late-p task) (named "Red"))
          (rary-org--categories (nth 1 (assoc (plist-get task :category) rary-org--categories)))
          (t (pcase (plist-get task :priority)
               (?A (named "Orange")) (?B (named "Yellow")) (?C (named "Blue")))))))

(defun rary-org--card-text (task)
  "Return the Org text of the card of TASK."
  (let* ((deadline (plist-get task :deadline))
         (late (rary-org--late-p task)))
    (string-join
     (delq nil
           (list (and deadline (if late
                                   (format "*Overdue*, deadline %s" (rary-org--date deadline))
                                 (format "Deadline %s" (rary-org--date deadline))))
                 (and (plist-get task :scheduled)
                      (format "Scheduled %s" (rary-org--date (plist-get task :scheduled))))
                 (let ((p (plist-get task :priority))
                       (tags (plist-get task :tags)))
                   (and (or p tags)
                        (string-join (delq nil (list (and p (format "Priority %c" p))
                                                     (and tags (concat "Tags: " (string-join tags ", ")))))
                                     " \u00b7 ")))
                 (let ((file (file-name-nondirectory (plist-get task :file)))
                       (cat (plist-get task :category)))
                   (format "/%s/" (if (equal cat (file-name-base file)) file
                                    (format "%s \u00b7 %s" cat file))))))
     "\n")))

(defun rary-org--task-of (data)
  "Return the task plist of the heading of the reference DATA, or nil.
Read the live buffer of the file, else the file in a temporary Org
buffer without the mode hooks."
  (rary-text--in-file
   (rary-text--ref-file (make-rary-node :data data))
   (lambda ()
     (unless (derived-mode-p 'org-mode)
       (delay-mode-hooks (org-mode)))
     (when-let* ((b (rary-text--subtree (plist-get data :ref))))
       (goto-char (nth 2 b))
       (rary-org--task)))))

(defun rary-org--task-view (src)
  "Show an agenda card: the heading title, and its dates, priority and tags.
SRC is (TITLE TEXT FORMAT DATA).  A function of `rary-text-view-functions'."
  (let* ((data (nth 3 src))
         (task (rary-org--task-of data)))
    (if task
        (list (plist-get task :title) (rary-org--card-text task) 'org
              (plist-put (copy-sequence data) :todo (plist-get task :todo)))
      src)))

(setf (alist-get "note" rary-text-view-functions nil nil #'equal) #'rary-org--note-view
      (alist-get "task" rary-text-view-functions nil nil #'equal) #'rary-org--task-view)

(defun rary-org--agenda-files (arg)
  "Return the Org files for ARG: a file, a directory or a list of both."
  (cl-loop for f in (if (listp arg) arg (list arg))
           append (if (file-directory-p f) (rary-org--files f) (list (expand-file-name f)))))

(defun rary-org--buffer (file)
  "Return the buffer of the Org FILE.  Visit it when no buffer has it.
The visit runs only the safe local variables of the file."
  (or (find-buffer-visiting file)
      (let ((enable-local-variables :safe))
        (find-file-noselect file))))

(defun rary-org--collect (files)
  "Return (KEYWORDS . TASKS) of FILES.
KEYWORDS are the TODO keywords of `org-todo-keywords' and of the
#+TODO lines of the files, in order.  TASKS are the plists of
`rary-org--task' with a :marker."
  (let (kws tasks)
    (dolist (f files)
      (with-current-buffer (rary-org--buffer f)
        (unless (derived-mode-p 'org-mode)
          (org-mode))
        (dolist (k org-todo-keywords-1)
          (unless (member k kws) (setq kws (append kws (list k)))))
        (org-with-wide-buffer
         (org-map-entries
          (lambda ()
            (when-let* ((task (rary-org--task)))
              (push (plist-put task :marker (point-marker)) tasks)))
          nil 'file))))
    (cons kws (nreverse tasks))))

(defun rary-org--save (buf)
  "Save BUF when `rary-org-save-after-change' is non-nil.
Return non-nil when BUF has no unsaved change at the end."
  (with-current-buffer buf
    (when (and rary-org-save-after-change (buffer-modified-p))
      (save-buffer))
    (not (buffer-modified-p))))

(defun rary-org--visible-p (task)
  "Return non-nil when the filters of the board and the options show TASK."
  (let ((tag (plist-get rary-org--agenda :tag))
        (cat (plist-get rary-org--agenda :category))
        (closed (plist-get task :closed)))
    (and (or (not tag) (member tag (plist-get task :tags)))
         (or (not cat) (equal cat (plist-get task :category)))
         (not (and rary-org-hide-done-days (plist-get task :done) closed
                   (time-less-p closed (time-subtract (rary-org--today)
                                                      (days-to-time rary-org-hide-done-days))))))))

(defun rary-org--task-key (task)
  "Return the sort key of TASK: priority, deadline, scheduled, place in the file."
  (list (or (plist-get task :priority) org-priority-default)
        (if-let* ((d (plist-get task :deadline))) (float-time d) 1.0e+INF)
        (if-let* ((s (plist-get task :scheduled))) (float-time s) 1.0e+INF)
        (plist-get task :pos)))

(defun rary-org--key< (a b)
  "Return non-nil when the sort key A comes before B."
  (cl-loop for x in a for y in b
           if (< x y) return t
           if (> x y) return nil))

(defun rary-org--card-task (node)
  "Return the task plist of the card NODE, read from its heading, or nil."
  (if-let* ((m (and rary-org--markers (gethash (rary-node-id node) rary-org--markers))))
      (and (marker-buffer m)
           (with-current-buffer (marker-buffer m)
             (org-with-wide-buffer (goto-char m) (rary-org--task))))
    (rary-org--task-of (rary-node-data node))))

(defun rary-org--cards ()
  "Return the card nodes of the current agenda board."
  (cl-remove-if (lambda (n) (eq (rary-node-kind n) 'frame)) (rary-nodes)))

(defun rary-org--targets ()
  "Return the places of the cards of the agenda board as (TARGETS . HEIGHT).
TARGETS is a list (ID X Y).  HEIGHT is the height of the columns."
  (let ((cols (mapcar (lambda (k) (cons k nil)) rary-org--columns))
        out (bottom 0))
    (dolist (n (rary-org--cards))
      (when-let* ((col (assoc (gethash (rary-node-id n) rary-org--states) cols)))
        (push (cons (plist-get (rary-node-data n) :sort) n) (cdr col))))
    (cl-loop for (_ . cards) in cols
             for i from 0
             do (let ((y 50) (x (+ (* i (+ rary-org--col-w rary-org--gap))
                                   (/ (- rary-org--col-w rary-org--card-w) 2))))
                  (dolist (c (sort cards (lambda (a b) (rary-org--key< (car a) (car b)))))
                    (push (list (rary-node-id (cdr c)) x y) out)
                    (setq y (+ y (rary-node-h (cdr c)) 14)))
                  (setq bottom (max bottom y))))
    (cons out (max 400 (+ bottom 36)))))

(defun rary-org-agenda-tidy (&optional now)
  "Put the columns and the cards of the agenda board at their places.
The cards glide to their place in 0.3 seconds, unless NOW is non-nil."
  (rary--check)
  (pcase-let* ((`(,targets . ,height) (rary-org--targets))
               (from (mapcar (lambda (tg) (let ((n (rary-node (car tg))))
                                            (cons (rary-node-x n) (rary-node-y n))))
                             targets))
               (start (float-time)))
    (cl-loop for k in rary-org--columns
             for i from 0
             do (let ((f (rary-node (concat "col:" k)))
                      (x (* i (+ rary-org--col-w rary-org--gap))))
                  (unless (and (= (rary-node-h f) height) (= (rary-node-x f) x) (= (rary-node-y f) 0))
                    (rary-update-node (rary-node-id f) :x x :y 0 :h height))))
    (cl-flet ((put (u)
                (cl-loop for (id x1 y1) in targets
                         for (x0 . y0) in from
                         when (rary-node id)
                         do (rary-move-node id (+ x0 (* u (- x1 x0))) (+ y0 (* u (- y1 y0)))))))
      (if now
          (progn (rary-stop-animation 'rary-org-tidy) (put 1.0))
        (rary-run-animation
         'rary-org-tidy
         (lambda (time)
           (when time
             (let ((u (if (< time 1.0e+INF) (rary--ease (/ (- time start) 0.3)) 1.0)))
               (put u)
               (< u 1.0)))))))))

(defun rary-org--schedule-tidy (buffer)
  "Tidy the agenda board BUFFER soon."
  (unless rary-org--tidy-timer
    (setq rary-org--tidy-timer
          (run-with-timer 0 nil (lambda ()
                                  (setq rary-org--tidy-timer nil)
                                  (when (buffer-live-p buffer)
                                    (with-current-buffer buffer (rary-org-agenda-tidy))))))))

(defun rary-org--card-changed (op type id)
  "Move card ID to its new column when its TODO state changed.
OP and TYPE come from `rary-change-functions'."
  (when (and (eq op 'update) (eq type 'node) rary-org--states)
    (when-let* ((n (rary-node id))
                (state (plist-get (rary-node-data n) :todo)))
      (unless (equal state (gethash id rary-org--states))
        (puthash id state rary-org--states)
        (let ((rary-inhibit-undo t))
          (rary-update-node id :data (plist-put (copy-sequence (rary-node-data n))
                                                :sort (rary-org--task-key (rary-org--card-task n)))))
        (rary-org--schedule-tidy (current-buffer))))))

(defun rary-org--column-at (node)
  "Return the TODO keyword of the column under the center of NODE, or nil."
  (let ((cx (+ (rary-node-x node) (/ (rary-node-w node) 2.0)))
        (cy (+ (rary-node-y node) (/ (rary-node-h node) 2.0))))
    (cl-loop for k in rary-org--columns
             for f = (rary-node (concat "col:" k))
             when (and (<= (rary-node-x f) cx (+ (rary-node-x f) (rary-node-w f)))
                       (<= (- (rary-node-y f) 40) cy (+ (rary-node-y f) (rary-node-h f))))
             return k)))

(defun rary-org--at-heading (node fn)
  "Call FN at the heading of the card NODE in its Org buffer; return the buffer.
Signal a `user-error' when the heading is not found."
  (let ((m (and rary-org--markers (gethash (rary-node-id node) rary-org--markers))))
    (if m
        (with-current-buffer (or (marker-buffer m) (user-error "The buffer of the heading is gone"))
          (org-with-wide-buffer (goto-char m) (funcall fn))
          (current-buffer))
      (let* ((data (rary-node-data node))
             (buf (rary-org--buffer (rary-text--ref-file node))))
        (with-current-buffer buf
          (org-with-wide-buffer
           (goto-char (point-min))
           (goto-char (or (nth 2 (rary-text--subtree (plist-get data :ref)))
                          (user-error "Heading not found: %s" (rary-node-title node))))
           (funcall fn)))
        buf))))

(defun rary-org--writable ()
  "Signal a `user-error' when the agenda board is read-only."
  (when (eq (plist-get rary-org--agenda :mode) 'read-only)
    (user-error "This agenda board is read-only.  Run M-x rary-org-agenda and accept the IDs to change states")))

(defun rary-org--save-after-note (buf)
  "Save BUF when Org has written the note of the last state change.
Org writes the note after the command, in `post-command-hook'.  A
note that you type has its own buffer: save when that buffer goes
away, after C-c C-c or C-c C-k."
  (letrec ((save (lambda ()
                   (when (buffer-live-p buf)
                     (message "%s %s" (if (rary-org--save buf) "Saved" "Not saved:") (buffer-name buf)))))
           (after (lambda ()
                    (remove-hook 'post-command-hook after)
                    (if-let* ((note (get-buffer "*Org Note*")))
                        (with-current-buffer note
                          ;; The note is in BUF after the kill: save in a timer.
                          (add-hook 'kill-buffer-hook (lambda () (run-at-time 0 nil save)) nil t))
                      (funcall save)))))
    ;; After the function of Org, which has the depth 90.
    (add-hook 'post-command-hook after 100)))

(defun rary-org--after-change (node buf what)
  "Show the change WHAT of the card NODE, made in BUF, and save BUF.
Read the heading again and tidy the columns.  When Org takes a note
of the change (`org-log-done' or the state settings), save after the
note."
  (let ((saved (if (bound-and-true-p org-log-setup)
                   (progn (rary-org--save-after-note buf) 'note)
                 (rary-org--save buf)))
        (rary-inhibit-undo t))
    (rary-text--refresh-node node)
    (rary-update-node (rary-node-id node) :color (rary-org--card-color (rary-org--card-task node)))
    (rary-org--card-changed 'update 'node (rary-node-id node))
    (rary-org-agenda-tidy)
    (message "%s: %s (%s %s)" what (rary-node-title node)
             (pcase saved ('note "saved after the note in") ('nil "not saved:") (_ "saved in"))
             (buffer-name buf))))

(defun rary-org-agenda-set-state (id keyword)
  "Set the TODO state of the heading of card ID to KEYWORD with `org-todo'.
The logging rules of Org apply.  Save the Org buffer as
`rary-org-save-after-change' says.  Return the new state."
  (rary--check)
  (rary-org--writable)
  (let* ((node (rary-node id))
         (buf (rary-org--at-heading node (lambda () (org-todo keyword))))
         (state (plist-get (rary-org--card-task node) :todo)))
    (rary-org--after-change node buf (or state "No state"))
    state))

(defun rary-org--drop (ids)
  "Change the state of the dropped card in IDS to the state of its new column.
A drop outside a column, or on a read-only board, puts the card back.
A function of `rary-drop-functions'."
  (let ((node (and (null (cdr ids)) (rary-node (car ids)))))
    (if (or (null node) (eq (rary-node-kind node) 'frame))
        (rary-org-agenda-tidy)
      (let ((col (rary-org--column-at node)))
        (cond ((or (null col) (equal col (gethash (car ids) rary-org--states)))
               (rary-org-agenda-tidy))
              ((eq (plist-get rary-org--agenda :mode) 'read-only)
               (rary-org-agenda-tidy)
               (message "This agenda board is read-only"))
              (t (condition-case err
                     (rary-org-agenda-set-state (car ids) col)
                   (error (rary-org-agenda-tidy)
                          (message "%s" (error-message-string err))))))))))

(defun rary-org--selected-card ()
  "Return the single selected card, or signal a `user-error'."
  (let ((n (rary-text--selected)))
    (when (eq (rary-node-kind n) 'frame)
      (user-error "Select a card"))
    n))

(defun rary-org-agenda-todo ()
  "Change the TODO state of the selected card with `org-todo'.
Org uses its fast selection when the keywords have keys, else it asks
for the keyword with completion."
  (interactive)
  (rary-org--writable)
  (let* ((node (rary-org--selected-card))
         (kw (unless (rary-org--at-heading node (lambda () org-todo-key-alist))
               (completing-read "State: " rary-org--columns nil t)))
         (buf (rary-org--at-heading node (lambda () (if kw (org-todo kw) (org-todo))))))
    (rary-org--after-change node buf (or (plist-get (rary-org--card-task node) :todo) "No state"))))

(defun rary-org-agenda-priority ()
  "Change the priority of the selected card with `org-priority'."
  (interactive)
  (rary-org--writable)
  (let* ((node (rary-org--selected-card))
         (buf (rary-org--at-heading node (lambda () (call-interactively #'org-priority)))))
    (rary-org--after-change node buf "Priority")))

(defun rary-org-agenda-visit ()
  "Show the heading of the selected card in its file."
  (interactive)
  (let ((node (rary-org--selected-card)))
    (if-let* ((m (and rary-org--markers (gethash (rary-node-id node) rary-org--markers))))
        (progn (pop-to-buffer (or (marker-buffer m) (user-error "The buffer of the heading is gone")))
               (widen)
               (goto-char m)
               (org-fold-show-context))
      (rary-text-visit-source))))

(defun rary-org--agenda-activate (id)
  "Open the heading of card ID in the editor; on a read-only board, visit it."
  (if (and rary-org--markers (gethash id rary-org--markers))
      (progn (rary-select (list id)) (rary-org-agenda-visit))
    (rary-text-edit id)))

(defun rary-org-agenda-open ()
  "Open the heading of the selected card in the editor."
  (interactive)
  (rary-org--agenda-activate (rary-node-id (rary-org--selected-card))))

(defun rary-org--all (key)
  "Return the values of KEY in the tasks of the agenda board files."
  (let (out)
    (dolist (task (cdr (rary-org--collect (plist-get rary-org--agenda :files))))
      (let ((v (plist-get task key)))
        (dolist (x (if (listp v) v (list v)))
          (cl-pushnew x out :test #'equal))))
    (sort out #'string<)))

(defun rary-org-agenda-filter-tag (tag)
  "Show only the cards with TAG.  An empty TAG shows all cards."
  (interactive (list (completing-read "Tag (empty for all): " (rary-org--all :tags))))
  (setq rary-org--agenda (plist-put rary-org--agenda :tag (and (not (string-empty-p tag)) tag)))
  (rary-org-agenda-refresh))

(defun rary-org-agenda-filter-category (category)
  "Show only the cards of CATEGORY.  An empty CATEGORY shows all cards."
  (interactive (list (completing-read "Category (empty for all): " (rary-org--all :category))))
  (setq rary-org--agenda (plist-put rary-org--agenda :category
                                    (and (not (string-empty-p category)) category)))
  (rary-org-agenda-refresh))

(defun rary-org--fill (kws tasks)
  "Fill the current agenda board with columns for KWS and cards for TASKS."
  (let* ((mode (plist-get rary-org--agenda :mode))
         (cats (rary-org--palette (mapcar (lambda (tk) (plist-get tk :category)) tasks)))
         (rary-inhibit-undo t))
    (setq rary-org--categories (and (cdr cats) cats))
    (rary-clear)
    (setq rary-org--columns kws
          rary-org--markers (and (eq mode 'read-only) (make-hash-table :test #'equal))
          rary-org--states (make-hash-table :test #'equal))
    (cl-loop for k in kws
             for i from 0
             do (rary-add-node :id (concat "col:" k) :kind 'frame :title k
                               :x (* i (+ rary-org--col-w rary-org--gap)) :y 0
                               :w rary-org--col-w :h 400))
    (dolist (task tasks)
      (when (rary-org--visible-p task)
        (let* ((color (rary-org--card-color task))
               (rel (file-relative-name (plist-get task :file)))
               (sort (rary-org--task-key task))
               (id (if (eq mode 'read-only)
                       (let ((id (format "task:%s:%d" rel (plist-get task :pos))))
                         (rary-add-node :id id :title (plist-get task :title) :format 'org
                                        :text (rary-org--card-text task) :w rary-org--card-w
                                        :color color
                                        :data (list :todo (plist-get task :todo) :sort sort))
                         (puthash id (plist-get task :marker) rary-org--markers)
                         id)
                     (rary-text-add-ref-node "org-id" (plist-get task :id)
                                             :id (concat "task:" (plist-get task :id))
                                             :x 0 :y 0 :w rary-org--card-w :color color
                                             :data (list :ref-file rel :view "task")))))
          (rary-update-node id :h (max 70 (rary-core-text-height rary--board id))
                            :data (plist-put (copy-sequence (rary-node-data (rary-node id)))
                                             :sort sort))
          (puthash id (plist-get task :todo) rary-org--states))))
    (rary-org-agenda-tidy t)
    (rary-select nil)
    (let ((f (plist-get rary-org--agenda :tag))
          (c (plist-get rary-org--agenda :category)))
      (rary-set-hud (delq nil (list (and (eq mode 'read-only)
                                         (list "Read-only: no IDs, no changes" 0.01 12 'left 11 nil))
                                    (and (or f c)
                                         (list (concat "Filter: " (string-join (delq nil (list f c)) ", "))
                                               0.99 12 'right 11 nil))))))))

(defun rary-org--add-ids (tasks)
  "Give an ID to each shown task of TASKS that has none and save the buffers.
See `rary-org--visible-p'.  Return TASKS with their :id."
  (let (bufs)
    (dolist (task tasks)
      (unless (or (plist-get task :id) (not (rary-org--visible-p task)))
        (let ((m (plist-get task :marker)))
          (with-current-buffer (marker-buffer m)
            (org-with-wide-buffer
             (goto-char m)
             (plist-put task :id (org-id-get-create)))
            (cl-pushnew (current-buffer) bufs)))))
    (mapc #'rary-org--save bufs)
    tasks))

(defun rary-org-agenda-refresh ()
  "Read the agenda files again and build the agenda board again."
  (interactive)
  (rary--check)
  (pcase-let* ((`(,kws . ,tasks) (rary-org--collect (plist-get rary-org--agenda :files))))
    (when (eq (plist-get rary-org--agenda :mode) 'ids)
      (rary-org--add-ids tasks))
    (rary-org--fill kws tasks)
    (apply #'rary-animate-view (rary--fit-target 60 1.0))
    (message "%d cards in %d columns" (length (rary-org--cards)) (length kws))))

(defvar-keymap rary-org-agenda-mode-map
  :doc "Keys of an agenda board."
  "t" #'rary-org-agenda-todo
  "," #'rary-org-agenda-priority
  "RET" #'rary-org-agenda-open
  "o" #'rary-org-agenda-visit
  "g" #'rary-org-agenda-refresh
  "T" #'rary-org-agenda-filter-tag
  "C" #'rary-org-agenda-filter-category)

(define-minor-mode rary-org-agenda-mode
  "Minor mode of a board that shows the TODO headings of Org files.
Drag a card to another column to change its TODO state.

\\{rary-org-agenda-mode-map}"
  :lighter " Agenda"
  (if rary-org-agenda-mode
      (progn
        ;; The Org buffers keep the undo of the changes: the board does not.
        (setq-local rary-inhibit-undo t)
        (setq-local rary-node-activate-functions (list #'rary-org--agenda-activate))
        (add-hook 'rary-drop-functions #'rary-org--drop nil t)
        (add-hook 'rary-change-functions #'rary-org--card-changed nil t))
    (kill-local-variable 'rary-inhibit-undo)
    (kill-local-variable 'rary-node-activate-functions)
    (remove-hook 'rary-drop-functions #'rary-org--drop t)
    (remove-hook 'rary-change-functions #'rary-org--card-changed t)))

;;;###autoload
(defun rary-org-agenda (&optional files mode)
  "Show the TODO headings of FILES as cards in columns, one for each keyword.
FILES is a file, a directory or a list of both; the default is
`org-agenda-files'.  With a prefix argument, ask for a file or a
directory.  A card shows the heading of an ID.  When some headings
have no ID, ask whether to add IDs (this writes to the files) or to
make a read-only board, unless MODE is `ids' or `read-only'.  Return
the board buffer."
  (interactive (list (when current-prefix-arg
                       (read-file-name "Org file or directory: " nil nil t))))
  (let* ((files (rary-org--agenda-files (or files (org-agenda-files t))))
         (collected (or (and files (rary-org--collect files)) (user-error "No Org file")))
         (tasks (cdr collected))
         (no-id (cl-remove-if (lambda (tk) (or (plist-get tk :id) (not (rary-org--visible-p tk))))
                              tasks))
         (mode (cond (mode)
                     ((null no-id) 'ids)
                     ((y-or-n-p (format "Add IDs to %d headings in %d files? (No: a read-only board) "
                                        (length no-id)
                                        (length (delete-dups (mapcar (lambda (tk) (plist-get tk :file))
                                                                     no-id)))))
                      'ids)
                     (t 'read-only)))
         (buf (or (get-buffer "*Org agenda board*") (rary-board-create "*Org agenda board*"))))
    (when (eq mode 'ids)
      (rary-org--add-ids tasks))
    (with-current-buffer buf
      (rary-org-agenda-mode 1)
      (setq rary-org--agenda (list :files files :mode mode)))
    (switch-to-buffer buf)
    (rary--fit (selected-window))
    (rary-org--fill (car collected) tasks)
    (apply #'rary-set-view (rary--fit-target 60 1.0))
    (message "%d cards in %d columns%s" (length (rary-org--cards)) (length (car collected))
             (if (eq mode 'read-only) " (read-only)" ""))
    buf))

;;; Demo

(defconst rary-org--demo-notes
  '(("emacs" "Emacs" "tools" ("org" "elisp" "rary" "packages"))
    ("org" "Org mode" "tools" ("emacs" "agenda" "zettelkasten" "export"))
    ("elisp" "Emacs Lisp" "code" ("emacs" "lexical-binding" "packages"))
    ("lexical-binding" "Lexical binding" "code" ("elisp"))
    ("packages" "Packages" "code" ("emacs" "elisp"))
    ("rary" "rary boards" "code" ("emacs" "rust" "graphs"))
    ("rust" "Rust" "code" ("rary" "cairo"))
    ("cairo" "Cairo drawing" "code" ("rust"))
    ("agenda" "Agenda" "method" ("org" "gtd" "weekly-review"))
    ("gtd" "Getting things done" "method" ("agenda" "weekly-review" "inbox"))
    ("weekly-review" "Weekly review" "method" ("gtd"))
    ("inbox" "Inbox zero" "method" ("gtd"))
    ("zettelkasten" "Zettelkasten" "method" ("org" "graphs" "export"))
    ("graphs" "Graphs of notes" "ideas" ("zettelkasten" "rary"))
    ("export" "Export to HTML" "tools" ()))
  "The demo notes: (NAME TITLE TAG LINKS).")

(defun rary-org--demo-tasks ()
  "Return the text of the demo TODO file, with dates around today."
  (cl-flet ((d (days) (format-time-string "%Y-%m-%d %a" (time-add nil (days-to-time days))))
            (b (days) (format-time-string "%Y-%m-%d %a" (time-subtract nil (days-to-time days)))))
    (concat "#+title: Demo tasks\n#+TODO: TODO NEXT | DONE\n\n"
            (format "* TODO [#A] Write the release notes :work:\nDEADLINE: <%s>\n" (b 2))
            (format "* TODO Book the train tickets :home:\nSCHEDULED: <%s>\n" (d 3))
            "* TODO [#C] Read the Org manual chapter on agenda :learn:\n"
            (format "* TODO Fix the bike :home:\nDEADLINE: <%s>\n" (d 6))
            (format "* NEXT [#A] Review the pull request :work:\nSCHEDULED: <%s>\n" (d 0))
            (format "* NEXT Prepare the weekly review :work:\nDEADLINE: <%s>\n" (d 1))
            "* NEXT [#B] Call the plumber :home:\n"
            "* NEXT Try the rary agenda board :learn:\n"
            (format "* DONE Send the invoice :work:\nCLOSED: [%s]\n" (b 1))
            (format "* DONE [#B] Clean the garage :home:\nCLOSED: [%s]\n" (b 2))
            (format "* DONE Install Emacs 32 :learn:\nCLOSED: [%s]\n" (b 3))
            (format "* DONE Plan the holidays :home:\nCLOSED: [%s]\n" (b 4)))))

(defun rary-org-demo-files (dir)
  "Write the demo notes in DIR and the demo TODO file in its parent directory.
Return the name of the TODO file."
  (let ((ids (make-hash-table :test #'equal)))
    (pcase-dolist (`(,name . ,_) rary-org--demo-notes)
      (puthash name (format "rary-demo-%s" name) ids))
    (pcase-dolist (`(,name ,title ,tag ,links) rary-org--demo-notes)
      (with-temp-file (expand-file-name (concat name ".org") dir)
        (insert (format ":PROPERTIES:\n:ID:       %s\n:END:\n#+title: %s\n#+filetags: :%s:\n\n"
                        (gethash name ids) title tag)
                (format "A note about %s.\n\n" (downcase title)))
        (dolist (l links)
          (insert (format "- See [[id:%s][%s]].\n" (gethash l ids)
                          (nth 1 (assoc l rary-org--demo-notes)))))
        (when (equal name "org")
          (insert "\n* Capture templates\n:PROPERTIES:\n:ID:       rary-demo-capture\n:END:\n"
                  "A heading note inside the Org note.  It links to [[id:rary-demo-inbox][Inbox zero]].\n"))))
    (let ((tasks (expand-file-name "../tasks.org" dir)))
      (with-temp-file tasks
        (insert (rary-org--demo-tasks)))
      tasks)))

;;;###autoload
(defun rary-org-demo ()
  "Write example notes and tasks to a new temporary directory and show them.
Open the note graph, then offer the agenda board of the tasks.  The
example files are not your files."
  (interactive)
  (let* ((dir (file-name-as-directory
               (expand-file-name "notes" (make-temp-file "rary-org-demo-" t))))
         (tasks (progn (make-directory dir) (rary-org-demo-files dir))))
    (rary-org-graph dir)
    ;; The minibuffer, not a dialog box: the graph grows during the question.
    (when (let ((use-dialog-box nil))
            (y-or-n-p "Open the agenda board of the example tasks too? "))
      (pop-to-buffer (save-window-excursion (rary-org-agenda (list tasks) 'ids))))))

(provide 'rary-org)
;;; rary-org.el ends here
