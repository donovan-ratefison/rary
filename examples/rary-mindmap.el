;;; rary-mindmap.el --- A mind map of an Org outline  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; An example client of rary.  `rary-mindmap' shows the outline of the
;; current Org buffer as a tree: one card for each heading, one line
;; from each heading to its parent, and one color for each top-level
;; branch.  RET or a double click on a card visits its heading.
;;
;;   emacs -Q -L . -l examples/rary-mindmap.el -f rary-mindmap
;;
;; From a buffer that is not in Org mode, the command shows the sample
;; file examples/mindmap-sample.org.

;;; Code:

(require 'rary)
(require 'org)

(defconst rary-mindmap--sample
  (expand-file-name "mindmap-sample.org" (file-name-directory (macroexp-file-name)))
  "Org file that `rary-mindmap' shows from a buffer that is not in Org mode.")

(defvar-local rary-mindmap--markers nil
  "Hash table of the board: node ID to the marker of its heading.")

(defun rary-mindmap-outline ()
  "Return the headings of the current Org buffer as a list (MARKER LEVEL TITLE)."
  (org-map-entries (lambda () (list (point-marker) (org-current-level) (org-get-heading t t t t)))))

(defun rary-mindmap--place (id children next)
  "Give node ID and its CHILDREN tree a y from the leaf row NEXT.
CHILDREN is a hash table: node ID to its child IDs.  Return the next
free leaf row.  A parent is centered on its first and last child."
  (let ((kids (gethash id children)))
    (dolist (kid kids)
      (setq next (rary-mindmap--place kid children next)))
    (rary-move-node id 0 (if kids
                             (/ (+ (rary-node-y (rary-node (car kids)))
                                   (rary-node-y (rary-node (car (last kids)))))
                                2.0)
                           (* next 70)))
    (if kids next (1+ next))))

(defun rary-mindmap--columns (children)
  "Put each depth of the CHILDREN tree in a column at the right of its parents.
The gap between two columns is wider than the vertical gap of each
parent and child, so each line leaves its parent at the right side."
  (let ((column '("root")) (x 0))
    (while column
      (let ((gap 80) next)
        (dolist (id column)
          (let ((p (rary-node id)))
            (dolist (kid (gethash id children))
              (let ((c (rary-node kid)))
                (setq gap (max gap (1+ (- (rary-node-y c) (rary-node-y p) (rary-node-h p)))
                               (1+ (- (rary-node-y p) (rary-node-y c) (rary-node-h c)))))
                (push kid next)))))
        (setq x (+ x (apply #'max (mapcar (lambda (id) (rary-node-w (rary-node id))) column)) gap))
        (dolist (kid next)
          (rary-move-node kid x (rary-node-y (rary-node kid))))
        (setq column next)))))

(defun rary-mindmap-build (title outline)
  "Fill the current board with the root TITLE and the OUTLINE tree.
OUTLINE is a value of `rary-mindmap-outline'.  The root ID is \"root\"."
  (let ((children (make-hash-table :test #'equal))
        (stack (list (cons 0 "root")))
        (colors (mapcar #'cdr rary-colors))
        (k 0))
    (setq rary-mindmap--markers (make-hash-table :test #'equal))
    (rary-add-node :id "root" :title title :w 240 :h 40)
    (pcase-dolist (`(,marker ,level ,heading) outline)
      (while (>= (caar stack) level)
        (pop stack))
      (let* ((parent (cdar stack))
             (id (format "h%d" (cl-incf k)))
             (color (if (equal parent "root")
                        (nth (% (length (gethash "root" children)) (length colors)) colors)
                      (rary-node-color (rary-node parent)))))
        (rary-add-node :id id :title heading :w 220 :h 40 :color color)
        (rary-add-edge parent id :kind 'line)
        (puthash id marker rary-mindmap--markers)
        (push id (gethash parent children))
        (push (cons level id) stack)))
    (maphash (lambda (key kids) (puthash key (nreverse kids) children)) children)
    (rary-mindmap--place "root" children 0)
    (rary-mindmap--columns children)))

(defun rary-mindmap--visit (id)
  "Visit the heading of node ID.  This is in `rary-node-activate-functions'."
  (when-let* ((marker (gethash id rary-mindmap--markers)))
    (pop-to-buffer (marker-buffer marker))
    (goto-char marker)
    (org-fold-show-context)))

;;;###autoload
(defun rary-mindmap ()
  "Show the outline of the current Org buffer as a mind map board."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (set-buffer (find-file-noselect rary-mindmap--sample)))
  (let ((title (or (org-get-title) (buffer-name)))
        (outline (rary-mindmap-outline))
        (board (rary-board-create "*rary mind map*")))
    (with-current-buffer board
      (rary-mindmap-build title outline)
      (setq-local rary-node-activate-functions (list #'rary-mindmap--visit)))
    (pop-to-buffer-same-window board)
    (redisplay)
    (rary-fit-view)
    board))

(provide 'rary-mindmap)
;;; rary-mindmap.el ends here
