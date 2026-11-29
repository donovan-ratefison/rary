;;; rary-examples-test.el --- Tests for the examples  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The examples in examples/ build their graphs in batch from fixtures.

;;; Code:

(require 'ert)
(require 'rary)
(require 'rary-file)
(require 'rary-mindmap (expand-file-name "../examples/rary-mindmap" (file-name-directory (macroexp-file-name))))
(require 'rary-deps (expand-file-name "../examples/rary-deps" (file-name-directory (macroexp-file-name))))
(require 'rary-flow (expand-file-name "../examples/rary-flow" (file-name-directory (macroexp-file-name))))

(defmacro rary-examples-test--with-board (&rest body)
  "Run BODY in a new board buffer, then kill the buffer."
  (declare (indent 0))
  `(let ((buf (rary-board-create "*rary-examples-test*"))
         (rary-animate nil))
     (unwind-protect
         (with-current-buffer buf ,@body)
       (kill-buffer buf))))

(defun rary-examples-test--title (id)
  "Return the title of node ID."
  (rary-node-title (rary-node id)))

(ert-deftest rary-examples-test-mindmap ()
  (let (outline)
    (with-temp-buffer
      (insert "* A\n** A1\n*** A1a\n** A2\n* B\n*** B deep\n")
      (org-mode)
      (setq outline (rary-mindmap-outline))
      (rary-examples-test--with-board
        (rary-mindmap-build "Root" outline)
        (should (equal (mapcar #'rary-node-title (rary-nodes))
                       '("Root" "A" "A1" "A1a" "A2" "B" "B deep")))
        (should (equal (sort (mapcar (lambda (e) (cons (rary-examples-test--title (rary-edge-from e))
                                                       (rary-examples-test--title (rary-edge-to e))))
                                     (rary-edges))
                             (lambda (a b) (string< (cdr a) (cdr b))))
                       '(("Root" . "A") ("A" . "A1") ("A1" . "A1a") ("A" . "A2")
                         ("Root" . "B") ("B" . "B deep"))))
        ;; A tree from left to right: one column for each depth, each line
        ;; leaves its parent at the right side, a parent between its children.
        (should (equal (mapcar (lambda (id) (rary-node-x (rary-node id))) '("h2" "h4" "h6"))
                       (make-list 3 (rary-node-x (rary-node "h2")))))
        (dolist (e (rary-edges))
          (let ((p (rary-node (rary-edge-from e))) (c (rary-node (rary-edge-to e))))
            (should (> (- (rary-node-x c) (rary-node-x p) (rary-node-w p))
                       (max 0
                            (- (rary-node-y c) (rary-node-y p) (rary-node-h p))
                            (- (rary-node-y p) (rary-node-y c) (rary-node-h c)))))))
        (let ((a (rary-node "h1")) (a1 (rary-node "h2")) (a2 (rary-node "h4")))
          (should (= (rary-node-y a) (/ (+ (rary-node-y a1) (rary-node-y a2)) 2.0))))
        ;; A branch has one color, the next branch another.
        (should (eql (rary-node-color (rary-node "h1")) (rary-node-color (rary-node "h3"))))
        (should-not (eql (rary-node-color (rary-node "h1")) (rary-node-color (rary-node "h5"))))
        ;; Activation visits the heading.
        (let ((src (marker-buffer (car (nth 3 outline)))))
          (rary-mindmap--visit "h4")
          (should (eq (current-buffer) src))
          (should (looking-at "\\*\\* A2")))))))

(ert-deftest rary-examples-test-deps ()
  (let ((dir (file-name-as-directory (make-temp-file "rary-deps-test-" t)))
        (marker (make-temp-name (expand-file-name "rary-deps-ran-" temporary-file-directory))))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "a.el" dir)
            (insert ";;; a.el --- The A file\n(require 'b)\n(require 'cl-lib)\n"
                    (format "(with-temp-file %S)\n" marker)
                    "(defun a-f () (require 'c))\n(provide 'a)\n"))
          (with-temp-file (expand-file-name "b.el" dir)
            (insert ";;; b.el --- The B file\n(require 'c nil t)\n(provide 'b)\n"))
          (with-temp-file (expand-file-name "c.el" dir)
            (insert ";;; c.el --- The C file\n(provide 'c)\n(require 'c)\n(defun c-broken (\n"))
          (should (equal (rary-deps-scan-file (expand-file-name "a.el" dir))
                         '("The A file" (a) ((b . t) (cl-lib . t) (c)))))
          (rary-examples-test--with-board
            (rary-deps-build dir)
            (should (equal (sort (mapcar #'rary-node-title (rary-nodes)) #'string<)
                           '("a.el" "b.el" "c.el" "cl-lib")))
            (should (equal (rary-node-text (rary-node (expand-file-name "a.el" dir))) "The A file"))
            (should (equal (sort (mapcar (lambda (e)
                                           (format "%s %s %s"
                                                   (rary-examples-test--title (rary-edge-from e))
                                                   (rary-examples-test--title (rary-edge-to e))
                                                   (rary-edge-kind e)))
                                         (rary-edges))
                                 #'string<)
                           '("a.el b.el arrow" "a.el c.el dashed" "a.el cl-lib arrow"
                             "b.el c.el dashed"))))
          ;; The files were read, never evaluated.
          (should-not (file-exists-p marker)))
      (delete-directory dir t))))

(defun rary-examples-test--flow ()
  "Fill the current board with a flow and return the ID of its output."
  (let ((a (rary-flow-add "input" 0 0 "3"))
        (b (rary-flow-add "input" 0 200 "4"))
        (sum (rary-flow-add "transform" 300 100 "(apply #'- x)"))
        (out (rary-flow-add "output" 600 100)))
    (rary-add-edge b sum)
    (rary-add-edge a sum)
    (rary-add-edge sum out)
    out))

(ert-deftest rary-examples-test-flow ()
  (rary-examples-test--with-board
    (let ((out (rary-examples-test--flow))
          (rary-flow-step-seconds 0))
      ;; x is the list of the input values from the top node down.
      (should (equal (rary-flow-order) '("n1" "n2" "n3" "n4")))
      (should (= (gethash out (rary-flow-run t)) -1))
      (should (equal (rary-node-text (rary-node out)) "-1"))
      (should (equal (rary-examples-test--title "n3") "Transform = -1"))
      (should (cl-every (lambda (e) (eq (rary-edge-kind e) 'arrow)) (rary-edges)))
      ;; The command asks first and shows the expression; no runs nothing.
      (rary-update-node "n3" :text "(setq rary-examples-test--ran t)")
      (defvar rary-examples-test--ran)
      (setq rary-examples-test--ran nil)
      (let (prompt)
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (p) (setq prompt p) nil)))
          (should-error (call-interactively #'rary-flow-run) :type 'user-error))
        (should (string-search "(setq rary-examples-test--ran t)" prompt)))
      (should-not rary-examples-test--ran)
      ;; An error shows in the node.
      (rary-update-node "n3" :text "(car x 1)")
      (should-error (rary-flow-run t) :type 'user-error)
      (should (string-prefix-p "Transform: " (rary-examples-test--title "n3")))
      ;; A cycle stops the run before any evaluation.
      (rary-add-edge "n4" "n3")
      (should-error (rary-flow-order) :type 'user-error))))

(ert-deftest rary-examples-test-flow-file-runs-nothing ()
  (let ((file (make-temp-file "rary-flow-test-" nil ".rary")))
    (unwind-protect
        (progn
          (rary-examples-test--with-board
            (rary-examples-test--flow)
            (rary-update-node "n3" :text "(setq rary-examples-test--ran t)")
            (rary-file-write file))
          (defvar rary-examples-test--ran)
          (setq rary-examples-test--ran nil)
          (let ((buf (find-file-noselect file)))
            (unwind-protect
                (with-current-buffer buf
                  (should (derived-mode-p 'rary-mode))
                  (should (equal (rary-node-text (rary-node "n3")) "(setq rary-examples-test--ran t)")))
              (kill-buffer buf)))
          (should-not rary-examples-test--ran))
      (delete-file file))))

;;; rary-examples-test.el ends here
