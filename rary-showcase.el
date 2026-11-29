;;; rary-showcase.el --- A film in which rary draws its own source code  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.  See the file LICENSE.

;;; Commentary:

;; `rary-showcase' plays a film of about 50 seconds on a new board.
;; rary reads its own source files with `read' (it never evaluates
;; them), makes one node for each function and one edge for each call,
;; and lets the force layout place the graph while it grows.  Then the
;; camera walks along a call chain with the hover effects of `rary-fx',
;; a link drag joins two cards, the board follows a dark theme and
;; back, and the film ends on a normal board.  Any input stops the film.
;;
;; The film is a list of timed steps that one timer plays: Emacs stays
;; free during the film.

;;; Code:

(require 'cl-lib)
(require 'rary)

(declare-function rary-core-bounds "rary-core" (board))
(declare-function rary-core-set-node-opacity "rary-core" (board id alpha))
(declare-function rary-core-text-height "rary-core" (board id))
(declare-function rary-core-set-link "rary-core" (board link))

;;; Call graph

(defconst rary-showcase-files '("rary.el" "rary-text.el" "rary-file.el")
  "Source files of the film, relative to the rary directory.")

(defconst rary-showcase--limit 130
  "Maximum count of nodes in the graph of the film.")

(defconst rary-showcase--hub 6
  "A function with more callers than this is a hub.
The graph does not show hubs: their edges would hide the structure.")

(defun rary-showcase--definitions (source)
  "Return the function definitions of SOURCE, a string of Emacs Lisp.
Read the forms with `read' and never evaluate them.  Each element is
\(NAME DOC BODY COMMAND): DOC is the docstring or nil, BODY the list
of body forms, COMMAND non-nil for a command."
  (let ((pos 0) defs)
    (condition-case nil
        (while t
          (pcase-let ((`(,form . ,next) (read-from-string source pos)))
            (setq pos next)
            (pcase form
              (`(,(or 'defun 'defmacro 'defsubst 'cl-defun) ,(and name (pred symbolp)) ,_ . ,body)
               (let ((doc (and (stringp (car body)) (cdr body) (car body))))
                 (push (list name doc body
                             (eq (car-safe (car (if doc (cdr body) body))) 'interactive))
                       defs))))))
      ;; The end of the text, or a form that `read' cannot read.
      (error nil))
    (nreverse defs)))

(defun rary-showcase--calls (form names)
  "Return the symbols of the hash table NAMES that FORM calls.
A call is a list with the symbol first, or the symbol after #'.
Quoted data is not a call."
  (let (found)
    (cl-labels ((walk (f)
                  (cond ((vectorp f) (mapc #'walk f))
                        ((not (consp f)))
                        ((eq (car f) 'quote))
                        ((eq (car f) 'function)
                         (when (and (symbolp (cadr f)) (gethash (cadr f) names))
                           (push (cadr f) found)))
                        (t (when (and (symbolp (car f)) (gethash (car f) names))
                             (push (car f) found))
                           (while (consp f)
                             (walk (car f))
                             (setq f (cdr f)))))))
      (walk form))
    (delete-dups found)))

(defun rary-showcase--public-p (name)
  "Return non-nil when the symbol NAME is a public name (no \"--\")."
  (not (string-search "--" (symbol-name name))))

(defun rary-showcase-graph (sources &optional limit)
  "Return the call graph of SOURCES as (NODES . EDGES).
SOURCES is a list of (FILE . TEXT), TEXT is Emacs Lisp source code.
The function only reads TEXT, it never evaluates it.  NODES is a list
of (NAME FILE DOC COMMAND), EDGES a list of (CALLER . CALLEE) names.
The graph keeps at most LIMIT nodes (default `rary-showcase--limit'):
the public names first, then the private names with the most
callers.  It drops the hubs (see `rary-showcase--hub') and the nodes
without edges."
  (let ((defs (make-hash-table :test #'eq))
        (callers (make-hash-table :test #'eq))
        order edges)
    (pcase-dolist (`(,file . ,text) sources)
      (pcase-dolist (`(,name ,doc ,body ,command) (rary-showcase--definitions text))
        (unless (gethash name defs)
          (push name order)
          (puthash name (list name file doc command body) defs))))
    (setq order (nreverse order))
    (dolist (name order)
      (dolist (callee (rary-showcase--calls (nth 4 (gethash name defs)) defs))
        (unless (eq callee name)
          (push (cons name callee) edges)
          (cl-incf (gethash callee callers 0)))))
    (let* ((kept (cl-remove-if (lambda (n) (> (gethash n callers 0) rary-showcase--hub)) order))
           (ranked (sort (copy-sequence kept)
                         (lambda (a b)
                           (let ((pa (rary-showcase--public-p a)) (pb (rary-showcase--public-p b)))
                             (if (eq pa pb)
                                 (> (gethash a callers 0) (gethash b callers 0))
                               pa)))))
           (in (make-hash-table :test #'eq))
           (linked (make-hash-table :test #'eq)))
      (dolist (n (take (or limit rary-showcase--limit) ranked))
        (puthash n t in))
      (setq edges (cl-remove-if-not (lambda (e) (and (gethash (car e) in) (gethash (cdr e) in)))
                                    (nreverse edges)))
      (dolist (e edges)
        (puthash (car e) t linked)
        (puthash (cdr e) t linked))
      (cons (cl-loop for n in order
                     when (gethash n linked)
                     collect (take 4 (gethash n defs)))
            edges))))

;;; Film

(defvar rary-showcase--steps nil
  "Steps of the film that did not run yet: a sorted list (TIME . FUNCTION).
TIME is in seconds from the film start.")

(defvar rary-showcase--start nil "Time of the film start, or nil when no film plays.")
(defvar rary-showcase--timer nil "Timer of the next step, or nil.")
(defvar rary-showcase--board nil "Board buffer of the film.")
(defvar rary-showcase--themes nil "Themes that were enabled before the film.")

(defconst rary-showcase--colors
  '(("rary.el" . "Blue") ("rary-text.el" . "Green") ("rary-file.el" . "Orange"))
  "Color name of `rary-colors' for the nodes of each source file.")

(defun rary-showcase--sources ()
  "Return the source files of the film as a list (FILE . TEXT)."
  (cl-loop for f in rary-showcase-files
           for file = (expand-file-name f rary--directory)
           when (file-readable-p file)
           collect (cons f (with-temp-buffer
                             (insert-file-contents file)
                             (buffer-string)))))

(defun rary-showcase--chain (nodes edges)
  "Return a call chain of 5 to 7 names for the walk of the film.
NODES and EDGES are a graph of `rary-showcase-graph'.  Prefer the
longest chain from a command, and from `rary-demo' when it has 5
nodes or more."
  (let ((next (make-hash-table :test #'eq))
        best demo)
    (pcase-dolist (`(,from . ,to) edges)
      (push to (gethash from next)))
    (cl-labels ((walk (path)
                  ;; The longest simple path that starts with PATH (reversed).
                  (let ((found path))
                    (when (< (length path) 7)
                      (dolist (n (gethash (car path) next))
                        (unless (memq n path)
                          (let ((p (walk (cons n path))))
                            (when (> (length p) (length found))
                              (setq found p))))))
                    found)))
      (pcase-dolist (`(,name ,_ ,_ ,command) nodes)
        (when command
          (let ((p (walk (list name))))
            (cond ((and (eq name 'rary-demo) (>= (length p) 5)) (setq demo p))
                  ((> (length p) (length best)) (setq best p))))))
      (reverse (or demo best)))))

(defun rary-showcase--order (nodes edges root)
  "Return the names of NODES in the order of a breadth-first walk from ROOT.
EDGES link the names in both directions for the walk.  The other
parts of the graph follow.  Each element is (NAME . PARENT), PARENT
is nil for the first node of a part."
  (let ((near (make-hash-table :test #'eq))
        (seen (make-hash-table :test #'eq))
        order)
    (pcase-dolist (`(,a . ,b) edges)
      (push b (gethash a near))
      (push a (gethash b near)))
    (dolist (start (cons root (mapcar #'car nodes)))
      (unless (gethash start seen)
        (puthash start t seen)
        (let ((queue (list (cons start nil))))
          (while queue
            (let ((item (pop queue)))
              (push item order)
              (dolist (n (reverse (gethash (car item) near)))
                (unless (gethash n seen)
                  (puthash n t seen)
                  (setq queue (nconc queue (list (cons n (car item))))))))))))
    (nreverse order)))

(defun rary-showcase--follow (until)
  "Make the camera follow the whole graph while (funcall UNTIL) is nil.
The view moves a part of the way to the view of `rary--fit-target' at
each frame, so a growing graph stays in view without jumps."
  (let ((last (float-time)))
    (rary--animate
     'view
     (lambda (now)
       (when (and now (< now 1.0e+INF) (not (funcall until)))
         (pcase-let* ((`(,tx ,ty ,tz) (rary--fit-target 80 0.9))
                      (a (- 1 (exp (/ (- last now) 0.7))))
                      (s0 (* rary--zoom rary--scale))
                      (s1 (* tz rary--scale))
                      ;; Move the center, and the zoom in log space.
                      (cx (+ rary--view-x (/ (rary--width) 2.0 s0)))
                      (cy (+ rary--view-y (/ (rary--height) 2.0 s0)))
                      (gx (+ tx (/ (rary--width) 2.0 s1)))
                      (gy (+ ty (/ (rary--height) 2.0 s1)))
                      (z (* rary--zoom (expt (/ tz rary--zoom) a)))
                      (s (* z rary--scale)))
           (setq last now)
           (rary--put-view (- (+ cx (* a (- gx cx))) (/ (rary--width) 2.0 s))
                           (- (+ cy (* a (- gy cy))) (/ (rary--height) 2.0 s))
                           z)
           t))))))

(defun rary-showcase--focus (id zoom seconds)
  "Select node ID and move the camera to center it at ZOOM in SECONDS."
  (let* ((n (rary-node id))
         (s (* zoom rary--scale)))
    (rary-select (list id))
    (rary-animate-view (- (+ (rary-node-x n) (/ (rary-node-w n) 2.0)) (/ (rary--width) 2.0 s))
                       (- (+ (rary-node-y n) (/ (rary-node-h n) 2.0)) (/ (rary--height) 2.0 s))
                       zoom seconds)))

(defun rary-showcase--hover (id)
  "Show the hover effects of node ID as if the pointer were on it.
ID nil ends them.  The real pointer does not move: the film runs
`rary-hover-functions', so `rary-fx' lifts the card and shows its
connections."
  (run-hook-with-args 'rary-hover-functions (and id (list 'node id 'body)) nil nil))

(defun rary-showcase--link-pair ()
  "Return (FROM . TO), two card IDs for a new edge in the film, or nil.
FROM is at the left of TO with a gap of 250 to 600 world units, the
two cards have no edge between them, and no other card is in the
corridor between the right side of FROM and the left side of TO.
The best pair has a vertical offset near 120 units, so that a step
edge shows its corners."
  (let ((cards (cl-remove-if-not (lambda (n) (eq (rary-node-kind n) 'card)) rary--order))
        best score)
    (dolist (a cards)
      (dolist (b cards)
        (let* ((x0 (+ (rary-node-x a) (rary-node-w a)))
               (x1 (rary-node-x b))
               (ya (+ (rary-node-y a) (/ (rary-node-h a) 2.0)))
               (yb (+ (rary-node-y b) (/ (rary-node-h b) 2.0)))
               (y0 (- (min ya yb) 40))
               (y1 (+ (max ya yb) 40))
               (k (abs (- (abs (- yb ya)) 120))))
          (when (and (<= 250 (- x1 x0) 600) (< k 100)
                     (or (null score) (< k score))
                     (not (rary--edge-between (rary-node-id a) (rary-node-id b)))
                     (not (rary--edge-between (rary-node-id b) (rary-node-id a)))
                     (not (cl-some (lambda (n)
                                     (and (< (rary-node-x n) x1) (> (+ (rary-node-x n) (rary-node-w n)) x0)
                                          (< (rary-node-y n) y1) (> (+ (rary-node-y n) (rary-node-h n)) y0)))
                                   rary--order)))
            (setq best (cons (rary-node-id a) (rary-node-id b)) score k)))))
    best))

(defun rary-showcase--link (from to seconds)
  "Drag an edge from node FROM toward node TO in SECONDS, as with the mouse.
The end stops a little before TO, inside the magnet distance, so the
edge in creation snaps to its anchor.  Return the link state for
`rary--link-release'."
  (let* ((tn (rary-node to))
         (port (rary--port-at (rary-node from) (+ (rary-node-x tn) (/ (rary-node-w tn) 2.0))
                              (+ (rary-node-y tn) (/ (rary-node-h tn) 2.0))))
         (link (rary--link-start from (cadr port) (cddr port)))
         (anchor (rary--link-anchor-to link to))
         (dx (- (cadr port) (nth 0 anchor)))
         (dy (- (cddr port) (nth 1 anchor)))
         (r (/ 16.0 rary--zoom (max 1.0 (sqrt (+ (* dx dx) (* dy dy))))))
         (x0 (cadr port)) (y0 (cddr port))
         (x1 (+ (nth 0 anchor) (* r dx))) (y1 (+ (nth 1 anchor) (* r dy)))
         (t0 (float-time)))
    (rary--animate
     'showcase-link
     (lambda (now)
       (when now
         (let* ((k (rary--ease (/ (- (min now (+ t0 seconds 0.3)) t0) seconds)))
                (s (* rary--zoom rary--scale)))
           (rary--link-step link (* s (- (+ x0 (* k (- x1 x0))) rary--view-x))
                            (* s (- (+ y0 (* k (- y1 y0))) rary--view-y))
                            (min now (+ t0 seconds 0.3)))
           (< now (+ t0 seconds 0.3))))))
    link))

(defun rary-showcase--link-release (link to)
  "End the link drag LINK at the anchor of node TO: add the edge.
Return the new edge ID, or nil."
  (pcase-let ((`(,x ,y . ,_) (rary--link-anchor-to link to))
              (s (* rary--zoom rary--scale)))
    (rary--link-release link (* s (- x rary--view-x)) (* s (- y rary--view-y)) nil)))

(defun rary-showcase--card (id x y title text)
  "Add the text card ID centered on world X, Y with TITLE and TEXT, at opacity 0.
The card is as narrow as its longest line, so its text looks centered."
  (rary-add-node :id id :kind 'text :w 1000 :title title :text text)
  (let ((h (rary-core-text-height rary--board id))
        (lo 20)
        (hi 1000))
    ;; The smallest width that keeps the height of one line for each line.
    (while (> (- hi lo) 1)
      (let ((mid (/ (+ lo hi) 2)))
        (rary-update-node id :w mid)
        (if (> (rary-core-text-height rary--board id) h)
            (setq lo mid)
          (setq hi mid))))
    (rary-update-node id :x (- x (/ hi 2.0)) :y (- y (/ h 2.0)) :w hi :h h))
  (rary--send #'rary-core-set-node-opacity id 0.0))

(defun rary-showcase--script (graph)
  "Return the steps of the film for GRAPH, a value of `rary-showcase-graph'.
The value is a list (TIME . FUNCTION) sorted by TIME."
  (let* ((nodes (car graph))
         (edges (cdr graph))
         (chain (rary-showcase--chain nodes edges))
         (order (rary-showcase--order nodes edges (car chain)))
         (info (make-hash-table :test #'eq))
         (grow 10.0)
         (gap (/ grow (length order)))
         (t0 4.2)
         (t1 (+ t0 grow 2.6))
         (walk (+ t1 2.4))
         (pace 2.4)
         (walk-end (+ walk (* pace (length chain))))
         ;; The magnetic link takes 4.4 seconds after the walk.
         (end-walk (+ walk-end 4.4))
         grown steps)
    (dolist (n nodes)
      (puthash (car n) n info))
    (cl-flet ((at (time fn) (push (cons time fn) steps))
              (id (name) (symbol-name name)))
      ;; 1. The title card.
      (at 0.0 (lambda ()
                (let ((s (* 3.2 rary--scale)))
                  (rary-set-view (- (/ (rary--width) 2.0 s)) (- (/ (rary--height) 2.0 s)) 3.2))))
      (at 0.6 (lambda ()
                (rary-showcase--card "title" 0 0 "rary" "A node canvas for Emacs")
                (rary-fade-node "title" 0.0 1.0 1.2)))
      (at 3.2 (lambda () (rary-fade-node "title" 1.0 0.0 0.7)))
      ;; 2. The graph grows from the center, with a live layout.
      (at (- t0 0.2)
          (lambda ()
            (rary-delete-node "title")
            (rary-showcase--follow (lambda () grown))))
      (cl-loop
       for (name . parent) in order
       for k from 0
       do (let ((name name) (parent parent) (k k))
            (at (+ t0 (* k gap))
                (lambda ()
                  (pcase-let* ((`(,_ ,file ,doc ,_) (gethash name info))
                               (p (and parent (rary-node (id parent))))
                               (angle (* k 2.39996))
                               (x (if p (+ (rary-node-x p) (* 300 (cos angle))) 0))
                               (y (if p (+ (rary-node-y p) (* 300 (sin angle))) 0)))
                    (rary-add-node :id (id name) :x x :y y :w 260
                                   :title (id name)
                                   :text (car (split-string (or doc "") "\n"))
                                   :color (alist-get (alist-get file rary-showcase--colors nil nil #'equal)
                                                     rary-colors nil nil #'equal))
                    (rary-node-fit-height (id name))
                    (rary--fade-in (list (id name)))
                    (pcase-dolist (`(,a . ,b) edges)
                      (when (and (or (eq a name) (eq b name))
                                 (rary-node (id a)) (rary-node (id b)))
                        (rary-add-edge (id a) (id b) :id (format "%s>%s" a b))))
                    (when (or (zerop (% k 6)) (= k (1- (length order))))
                      (rary-layout)))))))
      (at (- t1 0.6) (lambda () (setq grown t)))
      ;; 3. The camera shows the whole graph, the minimap turns on.
      (at (- t1 0.5) (lambda () (apply #'rary-animate-view (append (rary--fit-target 60) '(1.4)))))
      (at (+ t1 1.0) (lambda () (rary-toggle-minimap)))
      ;; 4. A walk along a call chain.
      (at walk (lambda () (rary-showcase--focus (id (car chain)) 1.15 1.6)))
      (at (+ walk 1.0) (lambda () (rary-showcase--hover (id (car chain)))))
      (cl-loop
       for (from to) on chain
       for k from 1
       while to
       do (let ((from from) (to to) (time (+ walk (* pace k))))
            (at (- time 0.6)
                (lambda () (rary-update-edge (format "%s>%s" from to) :kind 'flow)))
            (at time (lambda () (rary-showcase--focus (id to) 1.15 1.2)))
            (at (+ time 0.7) (lambda () (rary-showcase--hover (id to))))))
      ;; 4b. A magnetic link between two cards with a free corridor.
      (let (pair link)
        (at (+ walk-end 0.1)
            (lambda ()
              (rary-showcase--hover nil)
              (rary-select nil)
              (setq pair (rary-showcase--link-pair))
              (when pair
                (let* ((a (rary-node (car pair))) (b (rary-node (cdr pair)))
                       (x0 (rary-node-x a)) (x1 (+ (rary-node-x b) (rary-node-w b)))
                       (y0 (min (rary-node-y a) (rary-node-y b)))
                       (y1 (max (+ (rary-node-y a) (rary-node-h a)) (+ (rary-node-y b) (rary-node-h b))))
                       (z 1.1)
                       (s (* z rary--scale)))
                  (rary-animate-view (- (/ (+ x0 x1) 2.0) (/ (rary--width) 2.0 s))
                                     (- (/ (+ y0 y1) 2.0) (/ (rary--height) 2.0 s))
                                     z 1.4)))))
        (at (+ walk-end 1.4) (lambda () (when pair (rary-select (list (car pair))))))
        ;; The edge in creation and the new edge are step paths.
        (at (+ walk-end 1.8) (lambda ()
                               (when pair
                                 (setq-local rary-default-edge-kind 'step)
                                 (setq link (rary-showcase--link (car pair) (cdr pair) 1.3)))))
        (at (+ walk-end 3.6) (lambda ()
                               (when link
                                 (rary-showcase--link-release link (cdr pair))
                                 (kill-local-variable 'rary-default-edge-kind)))))
      ;; 5. The board follows the Emacs theme.
      (at (+ end-walk 0.2)
          (lambda ()
            (rary-select nil)
            (rary-showcase--focus (id (nth (/ (length chain) 2) chain)) 0.55 1.4)))
      (at (+ end-walk 2.0)
          (lambda ()
            (mapc #'disable-theme custom-enabled-themes)
            (load-theme 'modus-vivendi t)))
      (at (+ end-walk 6.0) #'rary-showcase--restore-themes)
      ;; 6. The finale: the whole graph and a card with hints.
      (at (+ end-walk 8.0)
          (lambda ()
            (pcase-let ((`[,x ,y ,w ,_] (rary-core-bounds rary--board)))
              (rary-showcase--card "hints" (+ x (/ w 2.0)) (- y 160) "Your turn"
                                   "Drag a node to move it.\nRight click for the menu.\nPress L to lay out again.\n\nMore: make live-demo, make org-demo\nYour notes: M-x rary-org-graph"))
            (apply #'rary-animate-view (append (rary--fit-target 60) '(1.6)))))
      (at (+ end-walk 9.8) (lambda () (rary-fade-node "hints" 0.0 1.0 0.8)))
      ;; Come near the card, so that its text can be read.
      (at (+ end-walk 11.4)
          (lambda ()
            (let* ((n (rary-node "hints"))
                   (s (* 0.7 rary--scale)))
              (rary-animate-view (- (+ (rary-node-x n) (/ (rary-node-w n) 2.0)) (/ (rary--width) 2.0 s))
                                 (- (rary-node-y n) (/ 100.0 s))
                                 0.7 2.0))))
      (at (+ end-walk 14.0) (lambda () (rary-showcase-stop))))
    (sort steps (lambda (a b) (< (car a) (car b))))))

(defun rary-showcase--restore-themes ()
  "Enable again the themes that were enabled before the film, and only them."
  (unless (equal custom-enabled-themes rary-showcase--themes)
    (mapc #'disable-theme custom-enabled-themes)
    (mapc #'enable-theme (reverse rary-showcase--themes))))

(defun rary-showcase--next ()
  "Run the steps of the film that are due and plan the next step."
  (setq rary-showcase--timer nil)
  (if (not (buffer-live-p rary-showcase--board))
      (rary-showcase-stop)
    (let ((now (- (float-time) rary-showcase--start)))
      (condition-case err
          (with-current-buffer rary-showcase--board
            (let ((rary-inhibit-undo t))
              (while (and rary-showcase--steps (<= (caar rary-showcase--steps) now))
                (funcall (cdr (pop rary-showcase--steps))))))
        (error (rary-showcase-stop)
               (message "The film stopped: %s" (error-message-string err))))
      (when rary-showcase--steps
        (setq rary-showcase--timer
              (run-at-time (max 0.0 (- (caar rary-showcase--steps) now)) nil
                           #'rary-showcase--next))))))

(defun rary-showcase--input ()
  "Stop the film.  This is in `pre-command-hook' during the film."
  (rary-showcase-stop))

(defun rary-showcase-stop ()
  "Stop the film and leave a normal board.
Restore the themes and the mode line, stop the camera and the layout,
and empty the undo stacks of the film."
  (interactive)
  (remove-hook 'pre-command-hook #'rary-showcase--input)
  (when rary-showcase--timer
    (cancel-timer rary-showcase--timer))
  (when rary-showcase--start
    (setq rary-showcase--timer nil
          rary-showcase--steps nil
          rary-showcase--start nil)
    (rary-showcase--restore-themes)
    (when (buffer-live-p rary-showcase--board)
      (with-current-buffer rary-showcase--board
        (rary--stop 'view)
        (rary--stop 'layout)
        (rary--stop 'showcase-link)
        (rary-core-set-link rary--board nil)
        (kill-local-variable 'rary-default-edge-kind)
        (rary-showcase--hover nil)
        (kill-local-variable 'mode-line-format)
        (rary--reset-undo)
        (message "%s" (substitute-command-keys
                       "The board is yours: drag a node, right click for the menu, \
\\<rary-mode-map>\\[rary-layout] to lay out, \\[rary-toggle-minimap] for the minimap"))))))

;;;###autoload
(defun rary-showcase ()
  "Play a film of about 50 seconds in which rary draws its own source code.
rary reads its source files, shows one node for each function and one
edge for each call, places them with `rary-layout', walks along a call
chain with the hover effects, joins two cards with a link drag,
follows a dark theme and back, and ends on a normal board.
Any key or mouse press stops the film at once."
  (interactive)
  (rary--require-module)
  (rary-showcase-stop)
  (when-let* ((old (get-buffer "*rary showcase*")))
    (kill-buffer old))
  (let ((graph (rary-showcase-graph (rary-showcase--sources)))
        (buf (rary-board-create "*rary showcase*")))
    (unless (car graph)
      (kill-buffer buf)
      (user-error "No source files of rary in %s" rary--directory))
    (delete-other-windows)
    (switch-to-buffer buf)
    (setq mode-line-format nil)
    (rary--fit (selected-window))
    (setq rary-showcase--board buf
          rary-showcase--themes custom-enabled-themes
          rary-showcase--steps (rary-showcase--script graph)
          rary-showcase--start (float-time))
    (add-hook 'pre-command-hook #'rary-showcase--input)
    (rary-showcase--next)
    (message "Press any key to stop the film")))

(provide 'rary-showcase)
;;; rary-showcase.el ends here
