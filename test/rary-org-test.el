;;; rary-org-test.el --- Tests for rary-org  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run in batch.  Each test writes its Org files to a new temporary
;; directory.  The Org ID locations go to a temporary file.

;;; Code:

(require 'ert)
(require 'rary-org)

(setq org-id-locations-file (make-temp-file "rary-org-test-ids-"))

(defmacro rary-org-test--with-dir (files &rest body)
  "Write FILES, an alist (NAME . TEXT), to a new directory and run BODY there.
`dir' is the directory in BODY.  Kill the boards and the buffers of
the files at the end, then delete the directory."
  (declare (indent 1))
  `(let* ((dir (file-name-as-directory (make-temp-file "rary-org-test-" t)))
          (default-directory dir)
          (old (window-buffer))
          (rary-animate nil))
     (unwind-protect
         (progn
           (pcase-dolist (`(,name . ,text) ,files)
             (let ((f (expand-file-name name dir)))
               (make-directory (file-name-directory f) t)
               (with-temp-file f (insert text))))
           ,@body)
       (switch-to-buffer old)
       (dolist (b (buffer-list))
         (when (or (provided-mode-derived-p (buffer-local-value 'major-mode b) 'rary-mode)
                   (and (buffer-file-name b) (string-prefix-p dir (buffer-file-name b))))
           (with-current-buffer b (set-buffer-modified-p nil))
           (kill-buffer b)))
       (delete-directory dir t))))

(defconst rary-org-test--notes
  `(("a.org" . ":PROPERTIES:\n:ID: id-a\n:END:\n#+title: Note A\n#+filetags: :work:x:\n\nLinks to [[id:id-b][B]] and [[file:sub/c.org][C]].\n* Heading H\n:PROPERTIES:\n:ID: id-h\n:END:\nH links to [[id:id-c]] and [[id:nowhere]].\n** Child\nChild text [[id:id-b]].\n")
    ("b.org" . ":PROPERTIES:\n:ID: id-b\n:END:\n#+title: Note B\n\nBack to [[id:id-a][A]] and [[file:missing.org]] and [[file:image.png]].\n")
    ("sub/c.org" . ":PROPERTIES:\n:ID: id-c\n:END:\n#+title: Note C\n")
    ("lonely.org" . "#+title: Lonely\nNo link.\n")
    ("evil.org" . "#+title: Evil\n\n# Local Variables:\n# eval: (setq rary-org-test--evil t)\n# End:\n")
    ("readme.txt" . "[[id:id-a]] not an Org file\n")
    (".hidden/x.org" . "#+title: Hidden\n"))
  "The notes of the scan tests.")

(defvar rary-org-test--evil nil "Set by the local variables of evil.org, which must not run.")

(defun rary-org-test--note (notes key)
  "Return the note of NOTES with KEY, a file base name or an id: key."
  (cl-find-if (lambda (n) (or (equal (rary-org-note-key n) key)
                              (equal (file-name-nondirectory (rary-org-note-key n)) key)))
              notes))

;;; Scan and model

(ert-deftest rary-org-test-scan ()
  (rary-org-test--with-dir rary-org-test--notes
    (let* ((notes (rary-org-scan dir))
           (a (rary-org-test--note notes "a.org"))
           (h (rary-org-test--note notes "id:id-h"))
           (b (rary-org-test--note notes "b.org")))
      ;; Org files and heading notes; no .txt, no hidden directory.
      (should (equal (sort (mapcar (lambda (n) (file-relative-name (rary-org-note-key n) dir))
                                   (cl-remove-if #'rary-org-note-start notes))
                           #'string<)
                     '("a.org" "b.org" "evil.org" "lonely.org" "sub/c.org")))
      (should (equal (mapcar #'rary-org-note-key (cl-remove-if-not #'rary-org-note-start notes))
                     '("id:id-h")))
      (should (equal (rary-org-note-title a) "Note A"))
      (should (equal (rary-org-note-id a) "id-a"))
      (should (equal (rary-org-note-tag a) "work"))
      (should (equal (rary-org-note-title h) "Heading H"))
      ;; The links belong to the deepest note around them.
      (should (equal (rary-org-note-links a)
                     `(("id" . "id-b") ("file" . ,(expand-file-name "sub/c.org" dir)))))
      (should (equal (rary-org-note-links h) '(("id" . "id-c") ("id" . "nowhere") ("id" . "id-b"))))
      ;; A file link to a non-Org file is not a note link.
      (should (equal (rary-org-note-links b)
                     `(("id" . "id-a") ("file" . ,(expand-file-name "missing.org" dir)))))
      ;; The scan never runs the local variables of a file.
      (should-not rary-org-test--evil)
      (should-not (find-buffer-visiting (expand-file-name "evil.org" dir))))))

(ert-deftest rary-org-test-cache ()
  (rary-org-test--with-dir '(("n.org" . "#+title: One\n"))
    (let ((f (expand-file-name "n.org" dir))
          (reads 0))
      (cl-letf* ((real (symbol-function 'rary-org--parse))
                 ((symbol-function 'rary-org--parse)
                  (lambda (file) (cl-incf reads) (funcall real file))))
        (should (equal (rary-org-note-title (car (rary-org-scan-file f))) "One"))
        (rary-org-scan-file f)
        (should (= reads 1))
        (with-temp-file f (insert "#+title: Two\n"))
        (set-file-times f (time-add nil 10))
        (should (equal (rary-org-note-title (car (rary-org-scan-file f))) "Two"))
        (should (= reads 2))))))

(ert-deftest rary-org-test-model ()
  (rary-org-test--with-dir rary-org-test--notes
    (pcase-let ((`(,nodes ,edges ,missing) (rary-org-graph-model (rary-org-scan dir) dir)))
      (should (equal (sort (mapcar #'car nodes) #'string<)
                     '("a.org" "b.org" "evil.org" "id:id-h" "lonely.org" "sub/c.org")))
      (should (equal (sort (mapcar (lambda (e) (concat (car e) ">" (cdr e))) edges) #'string<)
                     '("a.org>b.org" "a.org>sub/c.org" "b.org>a.org" "id:id-h>b.org" "id:id-h>sub/c.org")))
      ;; id:nowhere and missing.org.
      (should (= missing 2))
      (should (= (nth 2 (assoc "a.org" nodes)) 3))
      (should (= (nth 2 (assoc "lonely.org" nodes)) 0)))))

(ert-deftest rary-org-test-spiral-no-overlap ()
  (let* ((ids (cl-loop for i below 73 collect (format "n%d" i)))
         (places (rary-org--spiral ids))
         (boxes (mapcar (lambda (id) (cons id (gethash id places))) ids)))
    ;; The first node is at the center.
    (should (equal (gethash "n0" places) '(0 . 0)))
    ;; No two note nodes (at most 336 x 180) overlap.
    (should-not (cl-loop for (a ax . ay) in boxes
                         thereis (cl-loop for (b bx . by) in boxes
                                          thereis (and (not (equal a b))
                                                       (< (abs (- ax bx)) 340) (< (abs (- ay by)) 180)))))))

;;; Graph board

(ert-deftest rary-org-test-graph-board ()
  (rary-org-test--with-dir rary-org-test--notes
    (with-current-buffer (rary-org-graph dir)
      (should rary-org-graph-mode)
      (should (= (length (rary-nodes)) 6))
      ;; a>b and b>a make one line.
      (should (= (length (rary-edges)) 4))
      (should (eq (rary-edge-kind (rary-edge "a.org>b.org")) 'line))
      (should-not (rary-edge "b.org>a.org"))
      (should (eq (rary-edge-kind (rary-edge "a.org>sub/c.org")) 'arrow))
      (let ((a (rary-node "a.org"))
            (h (rary-node "id:id-h"))
            (lonely (rary-node "lonely.org"))
            (evil (rary-node "evil.org")))
        ;; Reference nodes with the title of the note.
        (should (equal (rary-node-title a) "Note A"))
        (should (equal (plist-get (rary-node-data a) :ref-type) "file"))
        (should (equal (plist-get (rary-node-data h) :ref-type) "org-id"))
        (should (equal (rary-node-title h) "Heading H"))
        (should-not (string-match-p "#\\+title" (rary-node-text a)))
        ;; More links, a larger node.
        (should (> (rary-node-w a) (rary-node-w lonely)))
        ;; The unlinked notes are in a grid at the right of the graph.
        (let ((right (cl-loop for n in (list a h (rary-node "b.org") (rary-node "sub/c.org"))
                              maximize (+ (rary-node-x n) (rary-node-w n)))))
          (should (> (rary-node-x lonely) right))
          (should (= (rary-node-y lonely) (rary-node-y evil))))
        ;; Colors by the first file tag, and a legend.
        (should (eql (rary-node-color a) (rary-node-color h)))
        (should-not (eql (rary-node-color a) (rary-node-color lonely)))
        (should (cl-find-if (lambda (it) (string-match-p "work" (car it))) rary--hud)))
      ;; The board is not modified and has no undo step.
      (should-not (buffer-modified-p))
      (should-not rary--undo))))

(ert-deftest rary-org-test-refresh-keeps-places ()
  (rary-org-test--with-dir rary-org-test--notes
    (with-current-buffer (rary-org-graph dir)
      (rary-move-node "a.org" 5000 6000)
      (let ((b (cons (rary-node-x (rary-node "b.org")) (rary-node-y (rary-node "b.org")))))
        (with-temp-file (expand-file-name "d.org" dir)
          (insert "#+title: Note D\n[[id:id-a]]\n"))
        (with-temp-file (expand-file-name "e.org" dir)
          (insert "#+title: Note E\n"))
        (delete-file (expand-file-name "lonely.org" dir))
        (rary-org-graph-refresh)
        (should (equal (list (rary-node-x (rary-node "a.org")) (rary-node-y (rary-node "a.org")))
                       '(5000 6000)))
        (should (equal (cons (rary-node-x (rary-node "b.org")) (rary-node-y (rary-node "b.org"))) b))
        (should-not (rary-node "lonely.org"))
        (should (rary-node "d.org"))
        (should (rary-edge "d.org>a.org"))
        ;; The new linked note is near its neighbor.
        (should (< (abs (- (rary-node-x (rary-node "d.org")) 5000)) 1500))
        ;; The new unlinked note is at the right of all nodes.
        (should (> (rary-node-x (rary-node "e.org")) 5000))))))

(ert-deftest rary-org-test-save-and-load ()
  (rary-org-test--with-dir rary-org-test--notes
    (let ((file (expand-file-name "notes.rary" dir)))
      (with-current-buffer (rary-org-graph dir)
        (rary-move-node "a.org" 777 888)
        (rary-file-write file))
      (with-current-buffer (find-file-noselect file)
        (should rary-org-graph-mode)
        (should (equal (rary-node-x (rary-node "a.org")) 777))
        (should (equal (rary-node-title (rary-node "a.org")) "Note A"))
        (rary-org-graph-refresh)
        (should (equal (rary-node-x (rary-node "a.org")) 777))))))

(ert-deftest rary-org-test-neighbors ()
  (rary-org-test--with-dir rary-org-test--notes
    (with-current-buffer (rary-org-graph dir)
      (let (alphas)
        (cl-letf (((symbol-function 'rary-core-set-node-opacity)
                   (lambda (_board id alpha) (push (cons id alpha) alphas))))
          (rary-select '("sub/c.org"))
          (should (rary-org-neighbors))
          (should (equal rary-org--focus "sub/c.org"))
          (should (= (alist-get "lonely.org" alphas nil nil #'equal) 0.12))
          (should-not (assoc "a.org" alphas))
          (should-not (assoc "id:id-h" alphas))
          (setq alphas nil)
          (should-not (rary-org-neighbors))
          (should (= (alist-get "lonely.org" alphas nil nil #'equal) 1.0)))))))

(ert-deftest rary-org-test-new-linked-note ()
  (rary-org-test--with-dir rary-org-test--notes
    (with-current-buffer (rary-org-graph dir)
      (rary-select '("b.org"))
      ;; No: nothing is written.
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
        (should-not (rary-org-new-linked-note "My idea" t)))
      (should (= (length (directory-files dir nil "my-idea")) 0))
      (let (asked)
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) (setq asked t))))
          (let ((new (rary-org-new-linked-note "My idea" t)))
            (should asked)
            (should (string-match-p "\\`[0-9]+-my-idea\\.org\\'" new))
            (should (rary-node new))
            (should (equal (rary-node-title (rary-node new)) "My idea"))
            (should (rary-edge (concat "b.org>" new)))
            (with-temp-buffer
              (insert-file-contents new)
              (should (looking-at ":PROPERTIES:\n:ID: +\\([-0-9a-f]+\\)\n:END:\n#\\+title: My idea\n"))
              (let ((id (match-string 1)))
                (with-temp-buffer
                  (insert-file-contents "b.org")
                  (should (string-suffix-p (format "\n[[id:%s][My idea]]\n" id) (buffer-string))))))))))))

(ert-deftest rary-org-test-new-note-under-heading ()
  (rary-org-test--with-dir rary-org-test--notes
    (with-current-buffer (rary-org-graph dir)
      (rary-select '("id:id-h"))
      (let ((new (rary-org-new-linked-note "Sub idea")))
        (should (rary-edge (concat "id:id-h>" new)))
        (with-temp-buffer
          (insert-file-contents "a.org")
          ;; The link is at the end of the subtree of H, with its child.
          (should (string-suffix-p "Child text [[id:id-b]].\n" (car (split-string (buffer-string) "\\[\\[id:[^]]+\\]\\[Sub idea\\]\\]"))))
          (should (string-suffix-p "[Sub idea]]\n" (buffer-string))))))))

(ert-deftest rary-org-test-graph-menu ()
  (rary-org-test--with-dir rary-org-test--notes
    (with-current-buffer (rary-org-graph dir)
      (rary-select '("a.org"))
      (let ((node (rary-context-menu '(node "a.org" body) 0 0))
            (bg (rary-context-menu nil 0 0)))
        ;; The note items are at the end, after a separator.
        (should (equal (last (mapcar #'car (cdr node)) 4)
                       '(rary-org-sep rary-org-neighbors rary-org-open rary-org-new)))
        (should (lookup-key bg [rary-org-find]))
        (should (lookup-key bg [rary-org-refresh]))))))

;;; Agenda board

(defconst rary-org-test--tasks
  "#+TODO: TODO NEXT | DONE
* TODO [#B] Plain task :home:
* TODO [#A] Urgent task :work:
DEADLINE: <2000-01-01 Sat>
* TODO Late task
DEADLINE: <2000-01-02 Sun>
* TODO Scheduled task
SCHEDULED: <2000-01-03 Mon>
* NEXT [#C] Next task :work:
:PROPERTIES:
:ID: task-next
:END:
* DONE Old done
CLOSED: [2000-01-01 Sat 10:00]
* DONE Recent done
* Not a task
"
  "The TODO file of the agenda tests.")

(defvar rary-org-test--message nil "The last message of `rary-org--after-change'.")

(advice-add 'rary-org--after-change :filter-return
            (lambda (msg) (setq rary-org-test--message msg)))

(defun rary-org-test--column (id)
  "Return the keyword of the column that card ID shows."
  (gethash id rary-org--states))

(defun rary-org-test--card (title)
  "Return the card with TITLE."
  (cl-find title (rary-org--cards) :key #'rary-node-title :test #'equal))

(ert-deftest rary-org-test-agenda-ids ()
  (rary-org-test--with-dir `(("tasks.org" . ,rary-org-test--tasks))
    (let (question)
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (q) (setq question q) t)))
        (with-current-buffer (rary-org-agenda (list (expand-file-name "tasks.org" dir)))
          ;; One question for the headings without ID.
          (should (string-match-p "Add IDs to 5 headings in 1 files" question))
          (should (equal rary-org--columns '("TODO" "NEXT" "DONE")))
          (should (equal (mapcar #'rary-node-title (cl-remove-if-not (lambda (n) (eq (rary-node-kind n) 'frame))
                                                                     (rary-nodes)))
                         '("TODO" "NEXT" "DONE")))
          ;; The old DONE is hidden.
          (should (= (length (rary-org--cards)) 6))
          (should-not (rary-org-test--card "Old done"))
          ;; The file has the IDs and is saved.
          (with-current-buffer (find-buffer-visiting (expand-file-name "tasks.org" dir))
            (should-not (buffer-modified-p)))
          (with-temp-buffer
            (insert-file-contents (expand-file-name "tasks.org" dir))
            (should (= (count-matches ":ID:" (point-min) (point-max)) 6)))
          ;; Card content.
          (let ((urgent (rary-org-test--card "Urgent task")))
            (should (equal (plist-get (rary-node-data urgent) :ref-type) "org-id"))
            (should (string-match-p "\\*Overdue\\*, deadline 2000-01-01" (rary-node-text urgent)))
            (should (string-match-p "Priority A" (rary-node-text urgent)))
            (should (string-match-p "Tags: work" (rary-node-text urgent)))
            (should (string-match-p "tasks.org" (rary-node-text urgent)))
            ;; One category: red for overdue, else the priority color.
            (should (eql (rary-node-color urgent) (cdr (assoc "Red" rary-colors))))
            (should (eql (rary-node-color (rary-org-test--card "Plain task"))
                         (cdr (assoc "Yellow" rary-colors)))))
          (should (string-match-p "Scheduled 2000-01-03"
                                  (rary-node-text (rary-org-test--card "Scheduled task"))))
          ;; Order in the TODO column: priority, then deadline, then scheduled.
          (should (equal (mapcar #'rary-node-title
                                 (sort (cl-remove-if-not (lambda (n) (equal (rary-org-test--column (rary-node-id n)) "TODO"))
                                                         (rary-org--cards))
                                       (lambda (a b) (< (rary-node-y a) (rary-node-y b)))))
                         '("Urgent task" "Late task" "Scheduled task" "Plain task")))
          ;; The cards are in their column frame.
          (let ((f (rary-node "col:NEXT"))
                (c (rary-node "task:task-next")))
            (should (<= (rary-node-x f) (rary-node-x c) (+ (rary-node-x c) (rary-node-w c))
                        (+ (rary-node-x f) (rary-node-w f))))))))))

(ert-deftest rary-org-test-agenda-drop ()
  (rary-org-test--with-dir `(("tasks.org" . ,rary-org-test--tasks))
    (let ((file (expand-file-name "tasks.org" dir))
          (org-log-done nil))
      (with-current-buffer (rary-org-agenda (list file) 'ids)
        (let* ((card (rary-org-test--card "Plain task"))
               (id (rary-node-id card))
               (done (rary-node "col:DONE"))
               (x0 (rary-node-x card))
               (y0 (rary-node-y card)))
          ;; A drop outside any column puts the card back.
          (rary-move-node id -3000 -3000)
          (rary-org--drop (list id))
          (should (equal (list (rary-node-x card) (rary-node-y card)) (list x0 y0)))
          (should (equal (rary-org-test--column id) "TODO"))
          ;; A drop on the DONE column changes the state in the file and saves it.
          (with-current-buffer (find-buffer-visiting file) (undo-boundary))
          (rary-move-node id (+ (rary-node-x done) 20) (+ (rary-node-y done) 300))
          (rary-org--drop (list id))
          (should (equal (rary-org-test--column id) "DONE"))
          (should (string-match-p "\\`DONE: Plain task (saved in tasks.org)" rary-org-test--message))
          (with-temp-buffer
            (insert-file-contents file)
            (should (re-search-forward "^\\* DONE \\[#B\\] Plain task" nil t)))
          ;; The card is in the DONE column now.
          (should (<= (rary-node-x done) (rary-node-x card) (+ (rary-node-x done) (rary-node-w done))))
          ;; Undo in the Org buffer: the board follows.
          (rary-text--watch)
          (with-current-buffer (find-buffer-visiting file)
            (undo-boundary)
            (let ((last-command nil)) (undo))
            (should (save-excursion (goto-char (point-min))
                                    (re-search-forward "^\\* TODO \\[#B\\] Plain task" nil t))))
          (rary-text--sync)
          (should (equal (rary-org-test--column id) "TODO")))))))

(ert-deftest rary-org-test-agenda-keys ()
  (rary-org-test--with-dir `(("tasks.org" . ,rary-org-test--tasks))
    (let ((file (expand-file-name "tasks.org" dir))
          (org-log-done nil))
      (with-current-buffer (rary-org-agenda (list file) 'ids)
        (rary-select '("task:task-next"))
        ;; t: the keyword with completion (the keywords have no fast keys).
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "DONE")))
          (rary-org-agenda-todo))
        (should (equal (rary-org-test--column "task:task-next") "DONE"))
        ;; ,: the priority with the Org command.
        (cl-letf (((symbol-function 'read-char-exclusive) (lambda (&rest _) ?A)))
          (rary-org-agenda-priority))
        (with-temp-buffer
          (insert-file-contents file)
          (should (re-search-forward "^\\* DONE \\[#A\\] Next task" nil t)))
        (should (string-match-p "Priority A" (rary-node-text (rary-node "task:task-next"))))))))

(ert-deftest rary-org-test-agenda-no-save ()
  (rary-org-test--with-dir `(("tasks.org" . ,rary-org-test--tasks))
    (let ((file (expand-file-name "tasks.org" dir))
          (org-log-done nil)
          (rary-org-save-after-change nil))
      (with-current-buffer (rary-org-agenda (list file) 'ids)
        (rary-org-agenda-set-state "task:task-next" "TODO")
        (should (buffer-modified-p (find-buffer-visiting file)))
        (should (string-match-p "not saved" rary-org-test--message))))))

(ert-deftest rary-org-test-agenda-read-only ()
  (rary-org-test--with-dir `(("tasks.org" . ,rary-org-test--tasks))
    (let ((file (expand-file-name "tasks.org" dir)))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) nil)))
        (with-current-buffer (rary-org-agenda (list file))
          (should (eq (plist-get rary-org--agenda :mode) 'read-only))
          (should (= (length (rary-org--cards)) 6))
          ;; Plain nodes, with a marker for each card.
          (let ((card (rary-org-test--card "Plain task")))
            (should-not (plist-get (rary-node-data card) :ref-type))
            (should (markerp (gethash (rary-node-id card) rary-org--markers)))
            ;; A drop on DONE puts the card back and changes nothing.
            (let ((done (rary-node "col:DONE")))
              (rary-move-node (rary-node-id card) (+ (rary-node-x done) 20) 300)
              (rary-org--drop (list (rary-node-id card)))
              (should (equal (rary-org-test--column (rary-node-id card)) "TODO")))
            (should-error (rary-org-agenda-set-state (rary-node-id card) "DONE") :type 'user-error)
            ;; o visits the heading.
            (rary-select (list (rary-node-id card)))
            (save-window-excursion
              (rary-org-agenda-visit)
              (should (looking-at "\\* TODO \\[#B\\] Plain task")))))
          (should-not (buffer-modified-p (find-buffer-visiting file)))
          (with-temp-buffer
            (insert-file-contents file)
            (should (= (count-matches ":ID:" (point-min) (point-max)) 1)))))))

(ert-deftest rary-org-test-agenda-filters ()
  (rary-org-test--with-dir `(("tasks.org" . ,rary-org-test--tasks)
                             ("other.org" . "#+CATEGORY: errands\n* TODO Buy milk :home:\n* WAIT Hold :home:\n"))
    (let ((files (list (expand-file-name "tasks.org" dir) (expand-file-name "other.org" dir)))
          (rary-org-hide-done-days nil))
      (with-current-buffer (rary-org-agenda files 'ids)
        ;; WAIT is not a keyword of other.org: its heading is not a task.
        (should (equal rary-org--columns '("TODO" "NEXT" "DONE")))
        (should (= (length (rary-org--cards)) 8))
        (rary-org-agenda-filter-tag "home")
        (should (equal (sort (mapcar #'rary-node-title (rary-org--cards)) #'string<)
                       '("Buy milk" "Plain task")))
        (rary-org-agenda-filter-tag "")
        (rary-org-agenda-filter-category "errands")
        (should (equal (mapcar #'rary-node-title (rary-org--cards)) '("Buy milk")))
        (should (string-match-p "errands" (rary-node-text (car (rary-org--cards)))))))))

(ert-deftest rary-org-test-agenda-file-keywords ()
  (rary-org-test--with-dir '(("k.org" . "#+TODO: IDEA DOING | SHIPPED\n* IDEA One\n* SHIPPED Two\n"))
    (with-current-buffer (rary-org-agenda (list (expand-file-name "k.org" dir)) 'read-only)
      (should (equal rary-org--columns '("IDEA" "DOING" "SHIPPED")))
      (should (= (length (rary-org--cards)) 2)))))

;;; Demo

(ert-deftest rary-org-test-demo-files ()
  (rary-org-test--with-dir nil
    (let* ((notes (expand-file-name "notes/" dir))
           (tasks (progn (make-directory notes) (rary-org-demo-files notes))))
      (pcase-let ((`(,nodes ,edges ,missing) (rary-org-graph-model (rary-org-scan notes) notes)))
        (should (= (length nodes) 16))
        (should (> (length edges) 20))
        (should (= missing 0)))
      (with-current-buffer (rary-org-agenda (list tasks) 'ids)
        (should (equal rary-org--columns '("TODO" "NEXT" "DONE")))
        (should (= (length (rary-org--cards)) 12))))))

(provide 'rary-org-test)
;;; Note after a state change

(defun rary-org-test--saved-p (file)
  "Wait at most 5 s until the buffer of FILE has no unsaved change."
  (let ((end (+ (float-time) 5)))
    (while (and (buffer-modified-p (find-buffer-visiting file)) (< (float-time) end))
      (accept-process-output nil 0.02))
    (not (buffer-modified-p (find-buffer-visiting file)))))

(ert-deftest rary-org-test-agenda-note-after-state ()
  ;; With `org-log-done' set to `note', Org asks for a note after the
  ;; command.  The board saves the file after the note, with the note.
  (rary-org-test--with-dir `(("tasks.org" . ,rary-org-test--tasks))
    (let ((file (expand-file-name "tasks.org" dir))
          (org-log-done 'note))
      (with-current-buffer (rary-org-agenda (list file) 'ids)
        (rary-org-agenda-set-state (rary-node-id (rary-org-test--card "Plain task")) "DONE")
        (should (string-match-p "saved after the note in tasks.org" rary-org-test--message))
        (should (buffer-modified-p (find-buffer-visiting file)))
        ;; The command ends: Org opens its note buffer.  C-c C-c stores the note.
        (run-hooks 'post-command-hook)
        (with-current-buffer "*Org Note*"
          (insert "Finished early.")
          (org-ctrl-c-ctrl-c))
        (should (rary-org-test--saved-p file))
        (with-temp-buffer
          (insert-file-contents file)
          (should (re-search-forward "^\\* DONE \\[#B\\] Plain task" nil t))
          (should (re-search-forward "CLOSING NOTE .*\n *Finished early\\." nil t)))
        ;; C-c C-k drops the note: the state change is saved.
        (rary-org-agenda-set-state (rary-node-id (rary-org-test--card "Late task")) "DONE")
        (run-hooks 'post-command-hook)
        (with-current-buffer "*Org Note*"
          (org-kill-note-or-show-branches))
        (should (rary-org-test--saved-p file))
        (with-temp-buffer
          (insert-file-contents file)
          (should (re-search-forward "^\\* DONE Late task" nil t)))
        ;; No note: the save is at once, as before.
        (let ((org-log-done nil))
          (rary-org-agenda-set-state (rary-node-id (rary-org-test--card "Scheduled task")) "DONE")
          (should (string-match-p "(saved in tasks.org)" rary-org-test--message))
          (should-not (buffer-modified-p (find-buffer-visiting file))))))))

;;; Layout limit

(ert-deftest rary-org-test-animate-limit ()
  ;; 300 linked notes get the force layout, as the module layout is fast.
  ;; Above `rary-org-animate-limit', the grid spiral.
  (rary-org-test--with-dir
      (cl-loop for i below 300
               collect (cons (format "n%d.org" i)
                             (format ":PROPERTIES:\n:ID: n-%d\n:END:\n#+title: N%d\n%s" i i
                                     (if (> i 0) (format "[[id:n-%d]]\n" (/ i 2)) ""))))
    (let* ((spiral nil)
           (orig (symbol-function 'rary-org--spiral)))
      (cl-letf (((symbol-function 'rary-org--spiral)
                 (lambda (ids) (setq spiral t) (funcall orig ids))))
        (should (>= rary-org-animate-limit 300))
        (with-current-buffer (rary-org-graph dir)
          (should (= (length (rary-nodes)) 300))
          (should-not spiral))
        (let ((rary-org-animate-limit 100))
          (rary-org-graph dir)
          (should spiral))))))

;;; rary-org-test.el ends here
