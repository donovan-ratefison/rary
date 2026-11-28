;;; rary.el --- Node canvas boards drawn by a Rust module  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; Version: 0.1.0
;; Package-Requires: ((emacs "32"))

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.  See the file LICENSE.

;;; Commentary:

;; Emacs 32 only.  A board is a buffer in `rary-mode'.  The Elisp side
;; owns the model: nodes, edges, selection and view.  The dynamic
;; module `rary-core' keeps a copy of the scene, draws it into a canvas
;; image and answers geometry questions (docs/module-api.md).
;;
;; A mutation updates the model and the module, and schedules one
;; redraw with a zero-delay timer.  `rary-redraw' draws at once.
;;
;; Entry points: `rary-board-create', `rary-demo' and `rary-bench'.

;;; Code:

(require 'cl-lib)
(require 'color)
(require 'rary-core)

;;; Data

(cl-defstruct rary-node
  "A node of a board.
ID is a string.  X, Y, W and H are world units.  TITLE is plain text.
TEXT is the body source and FORMAT names its format (see
`rary-format-functions').  KIND is `card', `text' or `frame'.  COLOR is
an integer #xRRGGBB or nil for the theme.  DATA is a free plist for
client applications; the framework does not read it."
  id x y w h title text format kind color data)

(cl-defstruct rary-edge
  "An edge of a board, from node FROM to node TO (IDs).
LABEL is plain text.  KIND is `arrow', `line' or `dashed'.  DATA is a
free plist for client applications; the framework does not read it."
  id from to label kind data)

;;; Options and hooks

(defgroup rary nil
  "Node canvas boards."
  :group 'applications)

(defcustom rary-theme-function #'rary-theme
  "Function that returns the theme vector for the module.
See `rary-theme' for the format."
  :type 'function)

(defvar rary-format-functions '((plain . rary-format-plain))
  "Alist (FORMAT . FUNCTION).
FUNCTION takes a node and returns its body as a Pango markup string.
A node with an unknown format uses `plain'.")

(defvar rary-change-functions nil
  "Functions called after each model change, with OP, TYPE and ID.
OP is `add', `update' or `delete'.  TYPE is `node' or `edge'.")

(defvar rary-selection-changed-hook nil
  "Normal hook run after the selection changes.")

(defvar rary-node-activate-functions nil
  "Functions called with a node ID by the command `rary-activate'.")

(defvar rary-bench-output "bench-emacs.txt"
  "File for the results of `rary-bench'.
A relative name is relative to `default-directory' when the bench starts.")

(defvar rary-bench-exit nil
  "When non-nil, `rary-bench' kills Emacs at the end.")

;;; Board state (buffer-local)

(defvar-local rary--board nil "Module board handle.")
(defvar-local rary--canvas nil "Canvas image spec.  The same list for the life of the board.")
(defvar-local rary--nodes nil "Hash table from ID to node.")
(defvar-local rary--order nil "Nodes in reverse z-order: the top node first.")
(defvar-local rary--edges nil "Hash table from ID to edge.")
(defvar-local rary--selected-nodes nil "Selected node IDs.")
(defvar-local rary--selected-edges nil "Selected edge IDs.")
(defvar-local rary--view-x 0.0 "World x at the left edge of the canvas.")
(defvar-local rary--view-y 0.0 "World y at the top edge of the canvas.")
(defvar-local rary--zoom 1.0 "Zoom of the user: screen pixels per world unit at scale 1.")
(defvar-local rary--scale 1.0
  "Scale factor of the screen.  The module gets the zoom multiplied by it.")
(defvar-local rary--counter 0 "Counter for generated IDs.")
(defvar-local rary--timer nil "Pending redraw timer, or nil.")
(defvar-local rary--dirty nil "Non-nil when the board needs a redraw.")

(defvar rary--bulk nil
  "When non-nil, mutations do not update the module.
Bind it around many mutations, then call `rary--sync'.")

(defconst rary--default-theme
  [#xf6f7f9 #xffffff #xc5cbd6 #x1f2937 #x4b5563 #x8a94a6 #x2563eb "Sans 10"]
  "Theme vector when the faces have no colors (for example in batch).")

;;; Internals

(defun rary--check ()
  "Signal a `user-error' when the current buffer is not a board."
  (unless (derived-mode-p 'rary-mode)
    (user-error "Not a rary board: %s" (buffer-name))))

(defun rary--get-node (id)
  "Return node ID, or signal an error."
  (or (gethash id rary--nodes) (error "Unknown node ID: %S" id)))

(defun rary--get-edge (id)
  "Return edge ID, or signal an error."
  (or (gethash id rary--edges) (error "Unknown edge ID: %S" id)))

(defun rary--id-p (v)
  "Return non-nil when V is a valid ID (a non-empty string)."
  (and (stringp v) (> (length v) 0)))

(defun rary--color-p (v)
  "Return non-nil when V is nil or an integer #xRRGGBB."
  (or (null v) (and (natnump v) (<= v #xffffff))))

(defconst rary--node-keys
  '((:x . numberp) (:y . numberp) (:w . numberp) (:h . numberp)
    (:title . string-or-null-p) (:text . string-or-null-p)
    (:format . symbolp) (:kind . symbolp) (:color . rary--color-p) (:data . listp))
  "Keys of `rary-update-node' with their predicates.")

(defconst rary--edge-keys
  '((:label . string-or-null-p) (:kind . symbolp) (:data . listp))
  "Keys of `rary-update-edge' with their predicates.")

(defun rary--set (type obj keys plist)
  "Set the slots of OBJ, a struct of TYPE, from PLIST.
KEYS is an alist (KEY . PREDICATE).  Check all values before the first change."
  (cl-loop for (key val) on plist by #'cddr
           for pred = (or (alist-get key keys) (error "Unknown key: %S" key))
           unless (funcall pred val) do (signal 'wrong-type-argument (list pred val key)))
  (cl-loop for (key val) on plist by #'cddr
           do (setf (cl-struct-slot-value type (intern (substring (symbol-name key) 1)) obj)
                    val)))

(defun rary--new-id (prefix table)
  "Return a new ID with PREFIX that is not a key of TABLE."
  (let (id)
    (while (gethash (setq id (format "%s%d" prefix (cl-incf rary--counter))) table))
    id))

(defun rary-format-plain (node)
  "Return the text of NODE as Pango markup: escape &, < and >."
  (replace-regexp-in-string
   "[&<>]" (lambda (c) (pcase c ("&" "&amp;") ("<" "&lt;") (_ "&gt;")))
   (or (rary-node-text node) "") t t))

(defun rary--node-vector (node)
  "Return the module vector of NODE."
  (vector (rary-node-id node) (rary-node-x node) (rary-node-y node)
          (rary-node-w node) (rary-node-h node) (or (rary-node-title node) "")
          (funcall (or (alist-get (rary-node-format node) rary-format-functions)
                       #'rary-format-plain)
                   node)
          (symbol-name (rary-node-kind node)) (rary-node-color node)))

(defun rary--edge-vector (edge)
  "Return the module vector of EDGE."
  (vector (rary-edge-id edge) (rary-edge-from edge) (rary-edge-to edge)
          (or (rary-edge-label edge) "") (symbol-name (rary-edge-kind edge))))

(defun rary--send (fn &rest args)
  "Call the module function FN with the board and ARGS.
Do nothing when `rary--bulk' is non-nil."
  (unless rary--bulk
    (apply fn rary--board args)))

(defun rary--sync ()
  "Send the whole model to the module."
  (rary-core-set-nodes rary--board (vconcat (mapcar #'rary--node-vector (rary-nodes))))
  (rary-core-set-edges rary--board (vconcat (mapcar #'rary--edge-vector (rary-edges))))
  (rary-core-set-selection rary--board (vconcat rary--selected-nodes)
                           (vconcat rary--selected-edges))
  (rary--schedule))

(defun rary--schedule ()
  "Mark the board dirty and start one redraw timer if none is pending."
  (setq rary--dirty t)
  (unless rary--timer
    (setq rary--timer (run-with-timer 0 nil #'rary--timer-redraw (current-buffer)))))

(defun rary--timer-redraw (buffer)
  "Redraw the board in BUFFER if it is live and dirty."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq rary--timer nil)
      (when rary--dirty
        (rary-redraw)))))

(defun rary--changed (op type id)
  "Schedule a redraw and run `rary-change-functions' with OP, TYPE and ID."
  (rary--schedule)
  (run-hook-with-args 'rary-change-functions op type id))

(defun rary--set-selection (nodes edges)
  "Set the selection to the ID lists NODES and EDGES.
Run `rary-selection-changed-hook' when the selection changes."
  (unless (and (equal nodes rary--selected-nodes) (equal edges rary--selected-edges))
    (setq rary--selected-nodes nodes
          rary--selected-edges edges)
    (rary--send #'rary-core-set-selection (vconcat nodes) (vconcat edges))
    (rary--schedule)
    (run-hooks 'rary-selection-changed-hook)))

(defun rary--width ()
  "Return the canvas width in pixels."
  (plist-get (cdr rary--canvas) :data-width))

(defun rary--height ()
  "Return the canvas height in pixels."
  (plist-get (cdr rary--canvas) :data-height))

(defun rary--free ()
  "Cancel the redraw timer and free the module board."
  (when rary--timer
    (cancel-timer rary--timer)
    (setq rary--timer nil))
  (when rary--board
    (rary-core-board-free rary--board)
    (setq rary--board nil)))

(defun rary--fit (window)
  "Resize the canvas to the body of WINDOW and draw when the size changed."
  (with-current-buffer (window-buffer window)
    (let ((w (window-body-width window t))
          (h (window-body-height window t))
          (plist (cdr rary--canvas)))
      (when (and (> w 0) (> h 0)
                 (not (and (eql w (rary--width)) (eql h (rary--height)))))
        ;; The keys exist, so `plist-put' changes the spec in place.
        (plist-put plist :data-width w)
        (plist-put plist :data-height h)
        (rary-redraw)))))

;;; Theme

(defun rary--rgb (name)
  "Return color NAME as an integer #xRRGGBB."
  (apply #'logior (cl-mapcar (lambda (c shift) (ash (round (* 255 c)) shift))
                             (color-name-to-rgb name) '(16 8 0))))

(defun rary-theme ()
  "Return the theme vector for the module, made from the faces.
The vector is [BACKGROUND NODE-FILL NODE-BORDER TITLE TEXT EDGE SELECTION FONT].
The colors come from the `default', `shadow' and `region' faces.  The
font is the family and height of the `default' face.  Without a
graphic display, return the default theme of the module."
  (if (not (display-graphic-p))
      rary--default-theme
    (let* ((bg (face-background 'default nil t))
           (fg (face-foreground 'default nil t))
           (shadow (or (face-foreground 'shadow nil t) fg))
           (sel (or (face-background 'region nil t) (face-background 'highlight nil t) fg))
           (dark (color-dark-p (color-name-to-rgb bg)))
           ;; AWAY moves a color away from the background, TOWARD moves it nearer.
           (away (if dark #'color-lighten-name #'color-darken-name))
           (toward (if dark #'color-darken-name #'color-lighten-name)))
      (vector (rary--rgb bg)
              (rary--rgb (funcall away bg (if dark 6 3)))
              (rary--rgb (funcall toward shadow 20))
              (rary--rgb fg)
              (rary--rgb (funcall toward fg 15))
              (rary--rgb shadow)
              (rary--rgb (funcall away sel (if dark 20 30)))
              (format "%s %g" (face-attribute 'default :family nil t)
                      (/ (face-attribute 'default :height nil t) 10.0))))))

(defun rary--send-theme ()
  "Send the theme to the module and schedule a redraw."
  (rary-core-set-theme rary--board (funcall rary-theme-function))
  (rary--schedule))

(defun rary--theme-changed (&rest _)
  "Send the new theme to all boards."
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (and (derived-mode-p 'rary-mode) rary--board)
        (rary--send-theme)))))

;;; Public API: boards and nodes

;;;###autoload
(defun rary-board-create (&optional name)
  "Make a new empty board buffer and return it.
The buffer name comes from NAME (default \"*rary*\") and is unique.
This function does not display the buffer."
  (let ((buf (generate-new-buffer (or name "*rary*"))))
    (with-current-buffer buf
      (rary-mode))
    buf))

(defun rary-add-node (&rest plist)
  "Add a node from PLIST and return its ID.
Keys: :id :x :y :w :h :title :text :format :kind :color :data.
Defaults: x 0, y 0, w 220, h 110, format `plain', kind `card'.
Without :id, make a new ID.  A duplicate ID signals an error."
  (rary--check)
  (let ((id (or (plist-get plist :id) (rary--new-id "n" rary--nodes)))
        (node (make-rary-node :x 0 :y 0 :w 220 :h 110 :format 'plain :kind 'card)))
    (when (gethash id rary--nodes)
      (error "Duplicate node ID: %S" id))
    (rary--set 'rary-node node (cons '(:id . rary--id-p) rary--node-keys) plist)
    (setf (rary-node-id node) id)
    (puthash id node rary--nodes)
    (push node rary--order)
    (rary--send #'rary-core-put-node (rary--node-vector node))
    (rary--changed 'add 'node id)
    id))

(defun rary-update-node (id &rest plist)
  "Change node ID from PLIST.  Keys are those of `rary-add-node' except :id."
  (rary--check)
  (let ((node (rary--get-node id)))
    (rary--set 'rary-node node rary--node-keys plist)
    (rary--send #'rary-core-put-node (rary--node-vector node))
    (rary--changed 'update 'node id)))

(defun rary-move-node (id x y)
  "Move node ID to world X, Y."
  (rary--check)
  (cl-check-type x number)
  (cl-check-type y number)
  (let ((node (rary--get-node id)))
    (setf (rary-node-x node) x
          (rary-node-y node) y)
    (rary--send #'rary-core-move-node id x y)
    (rary--changed 'update 'node id)))

(defun rary-raise-node (id)
  "Move node ID to the top of the z-order."
  (rary--check)
  (let ((node (rary--get-node id)))
    (setq rary--order (cons node (delq node rary--order)))
    (rary--send #'rary-core-raise-node id)
    (rary--changed 'update 'node id)))

(defun rary-delete-node (id)
  "Delete node ID and its edges."
  (rary--check)
  (let ((node (rary--get-node id)))
    (dolist (edge (rary-node-edges id))
      (rary-delete-edge (rary-edge-id edge)))
    (remhash id rary--nodes)
    (setq rary--order (delq node rary--order))
    (rary--send #'rary-core-remove-node id)
    (rary--set-selection (remove id rary--selected-nodes) rary--selected-edges)
    (rary--changed 'delete 'node id)))

(defun rary-node (id)
  "Return node ID, or nil."
  (rary--check)
  (gethash id rary--nodes))

(defun rary-nodes ()
  "Return the list of nodes in z-order (the top node last)."
  (rary--check)
  (reverse rary--order))

;;; Public API: edges

(defun rary-add-edge (from to &rest plist)
  "Add an edge from node FROM to node TO and return its ID.
PLIST keys: :id :label :kind :data.  Default kind `arrow'.  FROM and TO
must exist.  Without :id, make a new ID.  A duplicate ID signals an error."
  (rary--check)
  (rary--get-node from)
  (rary--get-node to)
  (let ((id (or (plist-get plist :id) (rary--new-id "e" rary--edges)))
        (edge (make-rary-edge :from from :to to :kind 'arrow)))
    (when (gethash id rary--edges)
      (error "Duplicate edge ID: %S" id))
    (rary--set 'rary-edge edge (cons '(:id . rary--id-p) rary--edge-keys) plist)
    (setf (rary-edge-id edge) id)
    (puthash id edge rary--edges)
    (rary--send #'rary-core-put-edge (rary--edge-vector edge))
    (rary--changed 'add 'edge id)
    id))

(defun rary-update-edge (id &rest plist)
  "Change edge ID from PLIST.  Keys: :label :kind :data."
  (rary--check)
  (let ((edge (rary--get-edge id)))
    (rary--set 'rary-edge edge rary--edge-keys plist)
    (rary--send #'rary-core-put-edge (rary--edge-vector edge))
    (rary--changed 'update 'edge id)))

(defun rary-delete-edge (id)
  "Delete edge ID."
  (rary--check)
  (rary--get-edge id)
  (remhash id rary--edges)
  (rary--send #'rary-core-remove-edge id)
  (rary--set-selection rary--selected-nodes (remove id rary--selected-edges))
  (rary--changed 'delete 'edge id))

(defun rary-edge (id)
  "Return edge ID, or nil."
  (rary--check)
  (gethash id rary--edges))

(defun rary-edges ()
  "Return the list of edges."
  (rary--check)
  (cl-loop for e being the hash-values of rary--edges collect e))

(defun rary-node-edges (node-id)
  "Return the list of edges from or to node NODE-ID."
  (rary--check)
  (rary--get-node node-id)
  (cl-loop for e being the hash-values of rary--edges
           when (or (equal (rary-edge-from e) node-id) (equal (rary-edge-to e) node-id))
           collect e))

(defun rary-clear ()
  "Remove all nodes and edges."
  (rary--check)
  (let ((edges (rary-edges))
        (nodes (rary-nodes)))
    (clrhash rary--edges)
    (clrhash rary--nodes)
    (setq rary--order nil)
    (rary--set-selection nil nil)
    (unless rary--bulk
      (rary--sync))
    (rary--schedule)
    (dolist (e edges)
      (run-hook-with-args 'rary-change-functions 'delete 'edge (rary-edge-id e)))
    (dolist (n nodes)
      (run-hook-with-args 'rary-change-functions 'delete 'node (rary-node-id n)))))

;;; Public API: selection

(defun rary-select (node-ids &optional edge-ids)
  "Replace the selection with the lists NODE-IDS and EDGE-IDS."
  (rary--check)
  (mapc #'rary--get-node node-ids)
  (mapc #'rary--get-edge edge-ids)
  (rary--set-selection (delete-dups (copy-sequence node-ids))
                       (delete-dups (copy-sequence edge-ids))))

(defun rary-selected-nodes ()
  "Return the list of selected node IDs."
  (rary--check)
  rary--selected-nodes)

(defun rary-selected-edges ()
  "Return the list of selected edge IDs."
  (rary--check)
  rary--selected-edges)

;;; Public API: view and geometry

(defun rary-view ()
  "Return the view as (X Y ZOOM).  X, Y is the world point at the top left."
  (rary--check)
  (list rary--view-x rary--view-y rary--zoom))

(defun rary-set-view (x y zoom)
  "Show world point X, Y at the top left, with ZOOM clamped to 0.1..4.0."
  (rary--check)
  (setq rary--view-x (float x)
        rary--view-y (float y)
        rary--zoom (min 4.0 (max 0.1 (float zoom))))
  (rary--schedule))

(defun rary-fit-view ()
  "Set the view so that all nodes are visible with a margin."
  (rary--check)
  (if (null rary--order)
      (rary-set-view 0 0 1.0)
    (let ((margin 40.0)
          (w (rary--width))
          (h (rary--height)))
      (cl-loop for n in rary--order
               minimize (rary-node-x n) into x0
               minimize (rary-node-y n) into y0
               maximize (+ (rary-node-x n) (rary-node-w n)) into x1
               maximize (+ (rary-node-y n) (rary-node-h n)) into y1
               finally do
               (let* ((fit (min (/ (max 1.0 (- w (* 2 margin))) (max 1.0 (- x1 x0)))
                                (/ (max 1.0 (- h (* 2 margin))) (max 1.0 (- y1 y0)))))
                      (zoom (min 4.0 (max 0.1 (/ fit rary--scale))))
                      (s (* zoom rary--scale)))
                 (rary-set-view (- (/ (+ x0 x1) 2.0) (/ w 2.0 s))
                                (- (/ (+ y0 y1) 2.0) (/ h 2.0 s))
                                zoom))))))

(defun rary-pixel-to-world (px py)
  "Return the world point (X . Y) at canvas pixel PX, PY."
  (rary--check)
  (let ((s (* rary--zoom rary--scale)))
    (cons (+ rary--view-x (/ px s)) (+ rary--view-y (/ py s)))))

(defun rary-hit (px py)
  "Return the top element at canvas pixel PX, PY, or nil.
The result is (node ID PART) with PART `body', `port' or `resize', or
\(edge ID).  The tolerance for edges is 6 pixels."
  (rary--check)
  (let* ((w (rary-pixel-to-world px py))
         (hit (rary-core-hit rary--board (car w) (cdr w)
                             (/ 6.0 (* rary--zoom rary--scale)))))
    (cond ((null hit) nil)
          ((equal (aref hit 0) "edge") (list 'edge (aref hit 1)))
          (t (list 'node (aref hit 1) (intern (aref hit 2)))))))

(defun rary-node-fit-height (id)
  "Set the height of node ID to the height that its text needs."
  (rary--check)
  (rary--get-node id)
  (rary-update-node id :h (rary-core-text-height rary--board id)))

(defun rary-redraw ()
  "Draw the board now and cancel the pending redraw.
Return the module draw time in milliseconds, or nil when no graphic
window shows the board."
  (rary--check)
  (when rary--timer
    (cancel-timer rary--timer)
    (setq rary--timer nil))
  (setq rary--dirty nil)
  (let ((win (get-buffer-window nil t)))
    (when (and win (display-graphic-p (window-frame win)))
      (prog1 (rary-core-render rary--board rary--canvas (rary--width) (rary--height)
                               rary--view-x rary--view-y (* rary--zoom rary--scale))
        (canvas-refresh rary--canvas)))))

;;; Commands

(defun rary--event-xy (event)
  "Return the pixel position (X . Y) of EVENT in the canvas."
  (let ((posn (event-start event)))
    ;; Outside the image (during a drag), use the window position.
    ;; The image is at the top left of the text area.
    (if (posn-image posn) (posn-object-x-y posn) (posn-x-y posn))))

(defun rary-mouse-down (event)
  "Select and drag the node under EVENT, or pan the view when there is no node."
  (interactive "e")
  (select-window (posn-window (event-start event)))
  (let* ((start (rary--event-xy event))
         (hit (rary-hit (car start) (cdr start)))
         (id (and (eq (car hit) 'node) (cadr hit)))
         (node (and id (rary-node id)))
         (nx (and node (rary-node-x node)))
         (ny (and node (rary-node-y node)))
         (vx rary--view-x)
         (vy rary--view-y)
         (s (* rary--zoom rary--scale))
         ;; Without this, Emacs sends no movement events while the
         ;; pointer stays on the same glyph (the whole canvas).
         (mouse-fine-grained-tracking t)
         ev)
    (rary-select (and id (list id)))
    (rary-redraw)
    (track-mouse
      (while (mouse-movement-p (setq ev (read-event)))
        (let* ((xy (rary--event-xy ev))
               (dx (/ (- (car xy) (car start)) s))
               (dy (/ (- (cdr xy) (cdr start)) s)))
          (if node
              (rary-move-node id (+ nx dx) (+ ny dy))
            (rary-set-view (- vx dx) (- vy dy) rary--zoom))
          (rary-redraw)
          (redisplay))))
    ;; The loop reads the button release.  Give a double click back to
    ;; the command loop, for `rary-activate'.
    (when (memq 'double (event-modifiers ev))
      (push ev unread-command-events))))

(defun rary-activate (&optional event)
  "Run `rary-node-activate-functions' with a node ID.
For a mouse EVENT, use the node under the pointer.  Else use the
selected node when exactly one node is selected."
  (interactive (list last-nonmenu-event))
  (rary--check)
  (let ((id (if (mouse-event-p event)
                (let* ((xy (rary--event-xy event))
                       (hit (rary-hit (car xy) (cdr xy))))
                  (and (eq (car hit) 'node) (cadr hit)))
              (and (null (cdr rary--selected-nodes)) (car rary--selected-nodes)))))
    (when id
      (run-hook-with-args 'rary-node-activate-functions id))))

(defun rary--zoom-at (factor px py)
  "Multiply the zoom by FACTOR.
The world point at pixel PX, PY stays at that pixel."
  (let* ((w (rary-pixel-to-world px py))
         (zoom (min 4.0 (max 0.1 (* rary--zoom factor))))
         (s (* zoom rary--scale)))
    (rary-set-view (- (car w) (/ px s)) (- (cdr w) (/ py s)) zoom)))

(defun rary-zoom-in-at-mouse (event)
  "Zoom in around the pointer position of EVENT."
  (interactive "e")
  (let ((xy (rary--event-xy event)))
    (rary--zoom-at 1.1 (car xy) (cdr xy))))

(defun rary-zoom-out-at-mouse (event)
  "Zoom out around the pointer position of EVENT."
  (interactive "e")
  (let ((xy (rary--event-xy event)))
    (rary--zoom-at (/ 1 1.1) (car xy) (cdr xy))))

(defun rary-zoom-in ()
  "Zoom in around the center of the canvas."
  (interactive)
  (rary--zoom-at 1.1 (/ (rary--width) 2.0) (/ (rary--height) 2.0)))

(defun rary-zoom-out ()
  "Zoom out around the center of the canvas."
  (interactive)
  (rary--zoom-at (/ 1 1.1) (/ (rary--width) 2.0) (/ (rary--height) 2.0)))

(defun rary--pan (dx dy)
  "Move the view by DX, DY pixels."
  (let ((s (* rary--zoom rary--scale)))
    (rary-set-view (+ rary--view-x (/ dx s)) (+ rary--view-y (/ dy s)) rary--zoom)))

(defun rary-pan-left () "Pan the view left." (interactive) (rary--pan -60.0 0))
(defun rary-pan-right () "Pan the view right." (interactive) (rary--pan 60.0 0))
(defun rary-pan-up () "Pan the view up." (interactive) (rary--pan 0 -60.0))
(defun rary-pan-down () "Pan the view down." (interactive) (rary--pan 0 60.0))

(defun rary-reset-view ()
  "Show the world origin at zoom 1."
  (interactive)
  (rary-set-view 0 0 1.0))

(defvar-keymap rary-mode-map
  "<down-mouse-1>" #'rary-mouse-down
  "<double-mouse-1>" #'rary-activate
  "RET" #'rary-activate
  "<wheel-up>" #'rary-zoom-in-at-mouse
  "<wheel-down>" #'rary-zoom-out-at-mouse
  "<mouse-4>" #'rary-zoom-in-at-mouse
  "<mouse-5>" #'rary-zoom-out-at-mouse
  "<left>" #'rary-pan-left
  "<right>" #'rary-pan-right
  "<up>" #'rary-pan-up
  "<down>" #'rary-pan-down
  "+" #'rary-zoom-in
  "=" #'rary-zoom-in
  "-" #'rary-zoom-out
  "0" #'rary-reset-view
  "q" #'bury-buffer)

(define-derived-mode rary-mode special-mode "Rary"
  "Major mode for a rary board.
The mode makes a new empty board in the module and a canvas image
for it.  Killing the buffer frees the board."
  (setq-local cursor-type nil
              truncate-lines t
              left-fringe-width 0
              right-fringe-width 0)
  (setq rary--board (rary-core-board-create)
        rary--canvas (list 'image :type 'canvas
                           :id (intern (format "rary-%d" rary--board))
                           :data-width 1 :data-height 1)
        rary--nodes (make-hash-table :test #'equal)
        rary--edges (make-hash-table :test #'equal))
  (add-hook 'kill-buffer-hook #'rary--free nil t)
  (add-hook 'change-major-mode-hook #'rary--free nil t)
  (add-hook 'window-size-change-functions #'rary--fit nil t)
  (add-hook 'enable-theme-functions #'rary--theme-changed)
  (add-hook 'disable-theme-functions #'rary--theme-changed)
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert (propertize " " 'display rary--canvas))
    (goto-char (point-min)))
  (rary--send-theme))

;;; Demo and bench

(defconst rary--words
  ["graph" "node" "edge" "canvas" "emacs" "module" "pixel" "frame" "render" "layout"
   "text" "card" "board" "zoom" "pan" "drag" "scene" "buffer" "cairo" "pango" "list"
   "vector" "window" "point"]
  "Words for the demo cards.")

(defconst rary--colors [#xdbeafe #xdcfce7 #xfef3c7 #xfce7f3 #xede9fe #xffedd5]
  "Fill colors of the demo cards.")

;; Middle of the demo grid: nodes cover x 0..6460, y 0..2960.
(defconst rary--center-x 3230.0 "World x of the middle of the demo grid.")
(defconst rary--center-y 1480.0 "World y of the middle of the demo grid.")

(defun rary--demo-build ()
  "Fill the current board with the demo scene (same rules as examples/bench.rs)."
  (let ((rary--bulk t)
        (ids (make-vector 500 nil)))
    (dotimes (n 500)
      (aset ids n (rary-add-node
                   :x (* (% n 25) 260) :y (* (/ n 25) 150)
                   :title (format "Card %d" n)
                   :text (mapconcat (lambda (i)
                                      (aref rary--words
                                            (% (+ (* n 13) (* i 7)) (length rary--words))))
                                    (number-sequence 0 (+ 14 (% (* n 7) 26)))
                                    " ")
                   :color (aref rary--colors (% n 6)))))
    (dotimes (n 499)
      (rary-add-edge (aref ids n) (aref ids (1+ n))))
    (dotimes (n 475)
      (when (zerop (% n 3))
        (rary-add-edge (aref ids n) (aref ids (+ n 25))))))
  (rary--sync))

;;;###autoload
(defun rary-demo ()
  "Show 500 cards with edges in the buffer *rary-demo*."
  (interactive)
  (when-let* ((old (get-buffer "*rary-demo*")))
    (kill-buffer old))
  (let ((buf (rary-board-create "*rary-demo*")))
    (with-current-buffer buf
      (rary--demo-build))
    ;; The mode sets the fringe widths before the window shows the buffer.
    (switch-to-buffer buf)
    (rary--fit (selected-window))))

(defun rary--ramp (i n)
  "Zoom at frame I of N: smooth ramp from 0.15 to 2.0 and back."
  (let* ((s (/ (* 2.0 i) (1- n)))
         (u (if (<= s 1) s (- 2 s))))
    (* 0.15 (expt (/ 2.0 0.15) (/ (- 1 (cos (* float-pi u))) 2)))))

(defun rary--bench-case (name step)
  "Draw 300 frames.  Call STEP with the frame index before each frame.
Return a result line for case NAME."
  (let ((draw 0.0)
        (start (float-time)))
    (dotimes (i 300)
      (funcall step i)
      (setq draw (+ draw (rary-redraw)))
      (redisplay t))
    (let* ((total (- (float-time) start))
           (draw-ms (/ draw 300)))
      (format "case=%s fps=%.1f draw_ms=%.2f other_ms=%.2f width=%d height=%d"
              name (/ 300 total) draw-ms (- (/ (* total 1000) 300) draw-ms)
              (rary--width) (rary--height)))))

;;;###autoload
(defun rary-bench ()
  "Measure frame times for pan, zoom and drag, 300 frames each.
Write the results to `rary-bench-output' and show them.
When `rary-bench-exit' is non-nil, kill Emacs at the end."
  (interactive)
  (let ((out (expand-file-name rary-bench-output))
        (n 0))
    ;; From the command line, the frame can be not visible yet.
    (while (and (not (eq (frame-visible-p (selected-frame)) t)) (< n 100))
      (sit-for 0.05)
      (setq n (1+ n)))
    (unless (derived-mode-p 'rary-mode)
      (rary-demo))
    (rary-redraw)
    (redisplay t)
    (let* ((id (rary-node-id (car (rary-nodes))))
           (x0 (rary-node-x (rary-node id)))
           (y0 (rary-node-y (rary-node id)))
           (w (rary--width))
           (h (rary--height))
           (lines
            (list
             (format "emacs-version=%s window-system=%s" emacs-version window-system)
             (rary--bench-case
              "pan" (lambda (i) (rary-set-view (* 8.0 i) 0.0 1.0)))
             (rary--bench-case
              "zoom" (lambda (i)
                       (let ((z (rary--ramp i 300)))
                         (rary-set-view (- rary--center-x (/ w 2.0 z))
                                        (- rary--center-y (/ h 2.0 z))
                                        z))))
             (rary--bench-case
              "drag" (lambda (i)
                       (rary-set-view 0.0 0.0 1.0)
                       (rary-move-node id (+ x0 (* 2.0 (1+ i))) y0))))))
      (rary-move-node id x0 y0)
      (rary-reset-view)
      (with-temp-file out
        (insert (mapconcat #'identity lines "\n") "\n"))
      (dolist (line lines)
        (message "%s" line))))
  (when rary-bench-exit
    (kill-emacs 0)))

(provide 'rary)
;;; rary.el ends here
