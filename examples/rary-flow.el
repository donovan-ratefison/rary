;;; rary-flow.el --- A tiny flow editor on a rary board  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; An example client of rary.  A flow has three node types:
;;
;; - Input: its text is a Lisp value, read with `read'.
;; - Transform: its text is an Emacs Lisp expression of the variable x.
;;   x is the value of the input node, or the list of the values when
;;   the node has several inputs (from the top node to the bottom node).
;; - Output: it shows the value of its input.
;;
;;   emacs -Q -L . -l examples/rary-flow.el -f rary-flow
;;
;; Connect the nodes with the port of a selected node, edit a text with
;; RET, add nodes from the context menu of the background.  C-c C-c runs
;; the flow from the inputs to the outputs: each node shows its result
;; in its title, and the edges that carry the result become `flow' edges
;; for a moment.
;;
;; A run evaluates the text of the Transform nodes.  The command asks
;; once for each run and shows the expressions first.  Nothing else
;; evaluates them: a board file that you open runs nothing.

;;; Code:

(require 'rary)

(defvar rary-flow-step-seconds 0.6
  "Seconds that the flow animation shows each step of a run.")

(defconst rary-flow--colors '(("input" . "Green") ("transform" . "Blue") ("output" . "Orange"))
  "Color name of `rary-colors' for each node type.")

(defun rary-flow-add (type x y &optional text)
  "Add a flow node of TYPE (\"input\", \"transform\" or \"output\") at X, Y with TEXT.
Return its ID."
  (rary-add-node :x x :y y :w 240 :h 90 :title (capitalize type) :text (or text "")
                 :data (list :flow type)
                 :color (cdr (assoc (cdr (assoc type rary-flow--colors)) rary-colors))))

(defun rary-flow--inputs (id)
  "Return the edges into node ID, from the top source node to the bottom one."
  (sort (cl-remove-if-not (lambda (e) (equal (rary-edge-to e) id)) (rary-node-edges id))
        (lambda (a b) (< (rary-node-y (rary-node (rary-edge-from a)))
                         (rary-node-y (rary-node (rary-edge-from b)))))))

(defun rary-flow-order ()
  "Return the IDs of the flow nodes in run order: each node after its inputs."
  (let ((todo (cl-loop for n in (rary-nodes)
                       when (plist-get (rary-node-data n) :flow) collect (rary-node-id n)))
        order)
    ;; ponytail: quadratic passes, good for the small flows of an example.
    (while todo
      (let ((ready (cl-find-if (lambda (id)
                                 (cl-every (lambda (e) (member (rary-edge-from e) order))
                                           (rary-flow--inputs id)))
                               todo)))
        (unless ready
          (user-error "The flow has a cycle"))
        (setq todo (delete ready todo))
        (setq order (append order (list ready)))))
    order))

(defun rary-flow--value (type text x)
  "Return the value of a node of TYPE with TEXT for the input value X."
  (pcase type
    ("input" (and (not (string-blank-p text)) (car (read-from-string text))))
    ("transform" (eval (car (read-from-string text)) `((x . ,x))))
    (_ x)))

(defun rary-flow-run (&optional confirmed)
  "Run the flow of the current board and show the result of each node.
Ask first and show the expressions of the Transform nodes, unless
CONFIRMED is non-nil.  Return a hash table: node ID to its value."
  (interactive)
  (let* ((order (rary-flow-order))
         (exprs (cl-loop for id in order for n = (rary-node id)
                         when (equal (plist-get (rary-node-data n) :flow) "transform")
                         collect (concat "  " (rary-node-text n))))
         (values (make-hash-table :test #'equal))
         (rary-inhibit-undo t))
    (unless (or confirmed (null exprs)
                (yes-or-no-p (format "Evaluate these expressions?\n%s\n" (string-join exprs "\n"))))
      (user-error "The flow did not run"))
    (dolist (id order)
      (let* ((node (rary-node id))
             (type (plist-get (rary-node-data node) :flow))
             (inputs (mapcar (lambda (e) (gethash (rary-edge-from e) values)) (rary-flow--inputs id)))
             (value (condition-case err
                        (rary-flow--value type (rary-node-text node) (if (cdr inputs) inputs (car inputs)))
                      (error (rary-update-node id :title (format "%s: %s" (capitalize type)
                                                                 (error-message-string err)))
                             (user-error "The %s node failed: %s" type (error-message-string err))))))
        (puthash id value values)
        (if (equal type "output")
            (rary-update-node id :text (format "%S" value))
          (rary-update-node id :title (format "%s = %S" (capitalize type) value)))
        ;; The edges out of the node carry its value.
        (let ((out (cl-remove-if-not (lambda (e) (equal (rary-edge-from e) id)) (rary-node-edges id))))
          (when (and out (> rary-flow-step-seconds 0))
            (dolist (e out) (rary-update-edge (rary-edge-id e) :kind 'flow))
            (sit-for rary-flow-step-seconds)
            (dolist (e out) (rary-update-edge (rary-edge-id e) :kind 'arrow))))))
    values))

(defun rary-flow--menu (menu hit x y)
  "Add the flow items to the background MENU when HIT is nil, at X, Y."
  (unless hit
    (define-key-after menu [rary-flow-sep] '(menu-item "--"))
    (dolist (type '("input" "transform" "output"))
      (define-key-after menu (vector (intern type))
        `(menu-item ,(format "Add %s here" (capitalize type))
                    ,(lambda () (interactive) (rary-flow-add type x y)))))
    (define-key-after menu [rary-flow-run] '(menu-item "Run the flow" rary-flow-run)))
  menu)

(define-minor-mode rary-flow-mode
  "Minor mode of a flow board.  \\<rary-flow-mode-map>\\[rary-flow-run] runs the flow."
  :keymap (list (cons (kbd "C-c C-c") #'rary-flow-run))
  (if rary-flow-mode
      (add-hook 'rary-context-menu-functions #'rary-flow--menu nil t)
    (remove-hook 'rary-context-menu-functions #'rary-flow--menu t)))

;;;###autoload
(defun rary-flow ()
  "Show a new flow board with an example flow."
  (interactive)
  (let ((board (rary-board-create "*rary flow*")))
    (with-current-buffer board
      (let ((a (rary-flow-add "input" 0 0 "3"))
            (b (rary-flow-add "input" 0 180 "4"))
            (sum (rary-flow-add "transform" 340 90 "(apply #'+ x)"))
            (square (rary-flow-add "transform" 680 90 "(* x x)"))
            (out (rary-flow-add "output" 1020 90)))
        (rary-add-edge a sum)
        (rary-add-edge b sum)
        (rary-add-edge sum square)
        (rary-add-edge square out))
      (rary-flow-mode 1)
      (setq header-line-format "Flow: C-c C-c runs it.  RET edits a node.  Right click adds a node."))
    (pop-to-buffer-same-window board)
    (redisplay)
    (rary-fit-view)
    board))

(provide 'rary-flow)
;;; rary-flow.el ends here
