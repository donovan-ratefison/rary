;;; rary-layout-test.el --- Tests for the module layout of rary  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run with `make test'.  `rary-layout' with the module functions
;; `rary-core-layout-start', `rary-core-layout-step' and
;; `rary-core-layout-stop', compared with the Elisp steps.

;;; Code:

(require 'ert)
(require 'rary)

(declare-function rary-core-hit "rary-core" (board x y tolerance))
(declare-function rary-core-layout-start "rary-core" (board nodes links params))
(declare-function rary-core-layout-step "rary-core" (board n))
(declare-function rary-core-layout-stop "rary-core" (board end))

(defmacro rary-layout-test--with-board (shown &rest body)
  "Run BODY in a new board buffer.  With SHOWN, show it in the selected window."
  (declare (indent 1))
  `(let ((buf (rary-board-create "*rary-layout-test*"))
         (old (window-buffer)))
     (unwind-protect
         (progn (when ,shown (switch-to-buffer buf))
                (with-current-buffer buf ,@body))
       (switch-to-buffer old)
       (kill-buffer buf))))

(defun rary-layout-test--graph (n)
  "Add N nodes of 200 x 80 in a grid, a chain and links from I to I + 40."
  (dotimes (i n)
    (rary-add-node :id (format "n%d" i) :x (* 220 (% i 15)) :y (* 100 (/ i 15)) :w 200 :h 80))
  (dotimes (i (1- n))
    (rary-add-edge (format "n%d" i) (format "n%d" (1+ i))))
  (dotimes (i (- n 40))
    (when (cl-evenp i)
      (rary-add-edge (format "n%d" i) (format "n%d" (+ i 40))))))

(defun rary-layout-test--spread ()
  "Return (LINKED OTHER OVERLAPS) of the current board.
LINKED and OTHER are the mean center distances of the linked pairs and
of the other pairs, OVERLAPS the count of overlapping pairs."
  (let* ((nodes (vconcat (rary-nodes)))
         (n (length nodes))
         (links (make-hash-table :test #'equal))
         (la 0.0) (ln 0) (oa 0.0) (on 0) (over 0))
    (dolist (e (rary-edges))
      (puthash (cons (rary-edge-from e) (rary-edge-to e)) t links)
      (puthash (cons (rary-edge-to e) (rary-edge-from e)) t links))
    (dotimes (i n)
      (let ((a (aref nodes i)))
        (cl-loop
         for j from (1+ i) below n do
         (let* ((b (aref nodes j))
                (dx (- (+ (rary-node-x a) (/ (rary-node-w a) 2.0))
                       (+ (rary-node-x b) (/ (rary-node-w b) 2.0))))
                (dy (- (+ (rary-node-y a) (/ (rary-node-h a) 2.0))
                       (+ (rary-node-y b) (/ (rary-node-h b) 2.0))))
                (d (sqrt (+ (* dx dx) (* dy dy)))))
           (when (and (< (abs dx) (/ (+ (rary-node-w a) (rary-node-w b)) 2.0))
                      (< (abs dy) (/ (+ (rary-node-h a) (rary-node-h b)) 2.0)))
             (cl-incf over))
           (if (gethash (cons (rary-node-id a) (rary-node-id b)) links)
               (setq la (+ la d) ln (1+ ln))
             (setq oa (+ oa d) on (1+ on)))))))
    (list (/ la (max 1 ln)) (/ oa (max 1 on)) over)))

(ert-deftest rary-layout-test-same-as-elisp ()
  ;; The module layout gives the spacing of the Elisp layout.
  (let (module elisp)
    (rary-layout-test--with-board nil
      (rary-layout-test--graph 150)
      (rary-layout)
      (setq module (rary-layout-test--spread)))
    (cl-letf (((symbol-function 'rary-core-layout-start) nil))
      (rary-layout-test--with-board nil
        (rary-layout-test--graph 150)
        (rary-layout)
        (setq elisp (rary-layout-test--spread))))
    (message "Module %S, Elisp %S" module elisp)
    (should (= (nth 2 module) 0))
    (should (= (nth 2 elisp) 0))
    (should (< (abs (- (/ (nth 0 module) (nth 0 elisp)) 1)) 0.05))
    (should (< (abs (- (/ (nth 1 module) (nth 1 elisp)) 1)) 0.05))
    ;; Connected nodes closer than unconnected ones.
    (should (< (* 2 (nth 0 module)) (nth 1 module)))))

(ert-deftest rary-layout-test-large ()
  ;; 600 nodes lay out without overlap, in place of the Elisp steps.
  (rary-layout-test--with-board nil
    (rary-layout-test--graph 600)
    (let ((t0 (float-time)))
      (rary-layout)
      (should (< (- (float-time) t0) 5.0)))
    (should (= (nth 2 (rary-layout-test--spread)) 0))
    (should (cl-every (lambda (n) (integerp (rary-node-x n))) (rary-nodes)))))

(ert-deftest rary-layout-test-restart ()
  ;; A second layout during a layout replaces it: the first one stops
  ;; and records its undo step, the second one runs to its end.
  (rary-layout-test--with-board t
    (rary-layout-test--graph 60)
    (let ((steps (length rary--undo)))
      (rary-layout)
      (funcall (cdr (assq 'layout rary--anims)) (float-time))
      (rary-layout)
      (should (= (length rary--undo) (1+ steps)))
      (should (assq 'layout rary--anims))
      (rary-stop-animation 'layout t)
      (should-not rary--anims)
      (should (= (length rary--undo) (+ 2 steps)))
      (should (= (nth 2 (rary-layout-test--spread)) 0)))))

(ert-deftest rary-layout-test-module-steps ()
  ;; The module moves its scene nodes and returns the corners.
  (rary-layout-test--with-board nil
    (rary-add-node :id "a" :x 0 :y 0 :w 100 :h 50)
    (rary-add-node :id "b" :x 10 :y 0 :w 100 :h 50)
    (should (= (rary-core-layout-start rary--board [["a" 0 0 100 50 nil] ["b" 10 0 100 50 t]]
                                       [0 1] [40 3])
               2))
    (let ((pos (rary-core-layout-step rary--board 1)))
      (should (= (length pos) 4))
      ;; A fixed node stays, the free node moves right.
      (should (equal (list (aref pos 0) (aref pos 1)) '(0 0)))
      (should (integerp (aref pos 2)))
      (should (> (aref pos 2) 10.0))
      (should (equal (aref (rary-core-hit rary--board (+ (aref pos 2) 99) 25 0) 1) "b")))
    (should (rary-core-layout-step rary--board 5))
    ;; All 3 steps ran.
    (should-not (rary-core-layout-step rary--board 1))
    (let ((pos (rary-core-layout-stop rary--board t)))
      ;; No overlap with the gap of 20 on each side.
      (should (>= (- (aref pos 2) (aref pos 0)) 100.0)))
    (should-not (rary-core-layout-stop rary--board nil))
    (should-error (rary-core-layout-step rary--board 1))))

(ert-deftest rary-layout-test-module-errors ()
  (rary-layout-test--with-board nil
    (let ((nodes [["a" 0 0 100 50 t] ["b" 10 0 100 50 t]]))
      (should-error (rary-core-layout-start rary--board nodes [0] [40 3]))
      (should-error (rary-core-layout-start rary--board nodes [0 2] [40 3]))
      (should-error (rary-core-layout-start rary--board nodes [1 1] [40 3]))
      (should-error (rary-core-layout-start rary--board nodes [0 1] [40 0]))
      (should-error (rary-core-layout-start rary--board nodes [0 1] [-1 3]))
      (should-error (rary-core-layout-start rary--board [["a" 0 0 100 t]] [] [40 3]))
      (should-error (rary-core-layout-start rary--board [["a" 0 0 1.0e+INF 50 t]] [] [40 3]))
      (should-error (rary-core-layout-start -1 nodes [0 1] [40 3])))))

;;; rary-layout-test.el ends here
