;;; rary-speed-test.el --- Tests for the frame rate work of rary  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run with `make test'.  The clock, the overlap pass of the layout,
;; the garbage of a layout step and the dark colors option.

;;; Code:

(require 'ert)
(require 'rary)

(defmacro rary-speed-test--with-shown-board (&rest body)
  "Run BODY in a new board buffer shown in the selected window."
  (declare (indent 0))
  `(let ((buf (rary-board-create "*rary-speed-test*"))
         (old (window-buffer)))
     (unwind-protect
         (progn (switch-to-buffer buf)
                ,@body)
       (switch-to-buffer old)
       (kill-buffer buf))))

(defun rary-speed-test--clocks ()
  "Return the count of pending timers of the animation clock."
  (cl-count-if (lambda (tm) (eq (timer--function tm) #'rary--tick)) timer-list))

(ert-deftest rary-speed-test-one-clock ()
  ;; An animation that starts another one in a clock tick does not
  ;; start a second clock: each frame renders once.
  (rary-speed-test--with-shown-board
    (let ((started nil))
      (rary-run-animation 'outer (lambda (now)
                                   (when (and now (not started) (< now 1.0e+INF))
                                     (setq started t)
                                     (rary-animate-view 100 100 2 0.5))
                                   now))
      (let ((end (+ (float-time) 0.1)))
        (while (< (float-time) end)
          (accept-process-output nil 0.01)))
      (should started)
      (should (assq 'view rary--anims))
      (should (<= (rary-speed-test--clocks) 1))
      (rary-stop-animation 'outer)
      (rary-stop-animation 'view))))

(ert-deftest rary-speed-test-separate ()
  ;; 200 boxes of different sizes in a small area: no two overlap
  ;; after the pass.
  (random "rary")
  (let* ((n 200)
         (cx (make-vector n 0.0)) (cy (make-vector n 0.0))
         (hw (make-vector n 0.0)) (hh (make-vector n 0.0))
         (free (make-vector n t)))
    (dotimes (i n)
      (aset cx i (float (random 1600)))
      (aset cy i (float (random 600)))
      (aset hw i (+ 40.0 (random 100)))
      (aset hh i (+ 20.0 (random 40))))
    (rary--separate cx cy hw hh free 20.0)
    (dotimes (i n)
      (cl-loop for j from (1+ i) below n do
               (should-not (and (< (abs (- (aref cx i) (aref cx j))) (+ (aref hw i) (aref hw j)))
                                (< (abs (- (aref cy i) (aref cy j))) (+ (aref hh i) (aref hh j))))))))
  ;; A fixed box does not move: the free boxes leave it.
  (let ((cx (vector 0.0 10.0 -10.0 0.0)) (cy (vector 0.0 5.0 -5.0 10.0))
        (hw (make-vector 4 50.0)) (hh (make-vector 4 20.0))
        (free (vector nil t t t)))
    (rary--separate cx cy hw hh free 10.0)
    (should (equal (list (aref cx 0) (aref cy 0)) '(0.0 0.0)))
    (dotimes (i 4)
      (cl-loop for j from (1+ i) below 4 do
               (should (or (>= (abs (- (aref cx i) (aref cx j))) 110.0)
                           (>= (abs (- (aref cy i) (aref cy j))) 50.0)))))))

;; The layout step of float math made about 290 KB of garbage on this
;; board, the fixnum step about 11 KB.
(ert-deftest rary-speed-test-layout-step-memory ()
  ;; One step of the animated layout on 150 nodes and 259 edges makes
  ;; little garbage: the garbage collection does not stop the motion.
  (rary-speed-test--with-shown-board
    (dotimes (i 150)
      (rary-add-node :id (format "n%d" i) :x (* 220 (% i 15)) :y (* 100 (/ i 15)) :w 200 :h 80))
    (dotimes (i 149)
      (rary-add-edge (format "n%d" i) (format "n%d" (1+ i))))
    (dotimes (i 110)
      (rary-add-edge (format "n%d" i) (format "n%d" (+ i 40))))
    ;; `make test' loads the source: measure the compiled code, without
    ;; the change hooks of other files.
    (mapc #'byte-compile '(rary-layout rary--changed rary--schedule))
    (let ((rary-change-functions nil)
          (rary-animate t))
      (rary-layout)
      (let ((step (cdr (assq 'layout rary--anims))))
        (should step)
        (funcall step (float-time))
        (let* ((m0 (memory-use-counts))
               (_ (funcall step (float-time)))
               (d (cl-mapcar #'- (memory-use-counts) m0))
               (bytes (+ (* 16 (nth 0 d)) (* 16 (nth 1 d)) (* 8 (nth 2 d))
                         (nth 4 d) (* 32 (nth 6 d)))))
          (message "Bytes of one layout step: %d" bytes)
          (should (< bytes 40000))))
      (rary-stop-animation 'layout))))

(ert-deftest rary-speed-test-exact-colors ()
  ;; The option goes to the module with the theme.
  (let (sent)
    (cl-letf (((symbol-function 'rary-core-set-exact-colors)
               (lambda (_board flag) (push flag sent))))
      (with-current-buffer (rary-board-create "*rary-speed-test*")
        (let ((rary-exact-colors t))
          (rary--send-theme))
        (rary--send-theme)
        (kill-buffer)))
    (should (equal (take 2 sent) '(nil t)))))

(provide 'rary-speed-test)
;;; rary-speed-test.el ends here
