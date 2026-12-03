;;; rary-guide-test.el --- Tests for rary-guide  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run with `make test'.  In batch, no graphic frame shows the board:
;; each gesture ends at once, as with `rary-animate' nil.  The tests
;; of the clock stub `rary-guide--live-p'.  The tests of the parts
;; draw the board in a canvas of 900 x 700 pixels.

;;; Code:

(require 'ert)
(require 'rary)
(require 'rary-panel)
(require 'rary-guide)

(declare-function rary-core-render "rary-core" (board canvas width height view-x view-y zoom))
(declare-function rary-core-set-guide "rary-core" (board guide))

(defmacro rary-guide-test--with-board (&rest body)
  "Run BODY in a new board buffer shown in the selected window.
The window is on the terminal frame of batch: no graphic frame."
  (declare (indent 0))
  `(let ((buf (rary-board-create "*rary-guide-test*"))
         (old (window-buffer)))
     (unwind-protect
         (progn (switch-to-buffer buf)
                ,@body)
       (switch-to-buffer old)
       (kill-buffer buf))))

(defmacro rary-guide-test--sent (var &rest body)
  "Run BODY with the guides sent to the module pushed on VAR."
  (declare (indent 1))
  `(let ((real (symbol-function 'rary-core-set-guide)))
     (cl-letf (((symbol-function 'rary-core-set-guide)
                (lambda (board guide) (push guide ,var) (funcall real board guide))))
       ,@body)))

(defun rary-guide-test--draw ()
  "Draw the board in a canvas of 900 x 700 pixels, in the view 0 0 1."
  (rary-core-render rary--board
                    (list 'image :type 'canvas :id 'rary-guide-test :data-width 900 :data-height 700)
                    900 700 0 0 1))

(defun rary-guide-test--panel ()
  "Show a panel with a choice, a switch and two buttons."
  (rary-show-panel
   (list :title "Send"
         :sections (list (list :items (list (list :type 'choice :key 'agent :value 'claude
                                                  :rows (list (list :value 'claude :title "claude")
                                                              (list :value 'pi :title "pi")))
                                            (list :type 'toggle :key 'clear :label "Clear"))))
         :buttons (list (list :key 'later :label "Later")
                        (list :key 'ok :label "OK" :primary t)))
   #'ignore))

(defun rary-guide-test--center (box)
  "Return the center (X . Y) of BOX, rounded."
  (cons (round (/ (+ (nth 0 box) (nth 2 box)) 2.0)) (round (/ (+ (nth 1 box) (nth 3 box)) 2.0))))

(ert-deftest rary-guide-test-targets ()
  (rary-guide-test--with-board
    (let ((rary-animate nil))
      (rary-add-node :id "a" :x 10 :y 20 :w 200 :h 100)
      (should (equal (rary-guide--box '(node "a")) '(10.0 20.0 210.0 120.0)))
      (should (equal (rary-guide--box '(world 100 50)) '(86.0 36.0 114.0 64.0)))
      (should (equal (rary-guide--box '(screen 300 200)) '(286.0 186.0 314.0 214.0)))
      (should (equal (rary-guide--box '(box 1 2 3 4)) '(1 2 3 4)))
      ;; The node and world boxes follow the view.
      (rary-set-view 10 20 2)
      (should (equal (rary-guide--box '(node "a")) '(0.0 0.0 400.0 200.0)))
      (should (equal (rary-guide--box '(world 20 30)) '(6.0 6.0 34.0 34.0)))
      (rary-set-view 0 0 1)
      ;; No frame yet: the parts give no box, and no error.
      (rary-set-toolbar 'top-left '((:key undo) (:key redo)))
      (should-not (rary-guide--box '(toolbar redo)))
      (should-not (rary-guide--box '(popover edit)))
      (should-not (rary-guide--box '(panel ok)))
      ;; After a frame: the box of the button, and its center hits it.
      (rary-guide-test--draw)
      (let ((xy (rary-guide-test--center (rary-guide--box '(toolbar redo)))))
        (should (equal (rary-hit (car xy) (cdr xy)) '(toolbar redo))))
      (rary-guide-test--panel)
      (rary-guide-test--draw)
      (pcase-dolist (`(,target . ,hit)
                     '(((panel ok) panel button ok)
                       ((panel later) panel button later)
                       ((panel clear) panel toggle clear)
                       ((panel agent) panel choice agent claude)
                       ((panel agent pi) panel choice agent pi)))
        (let ((xy (rary-guide-test--center (rary-guide--box target))))
          (should (equal (rary-hit (car xy) (cdr xy)) hit))))
      (should-not (rary-guide--box '(toolbar missing)))
      (should-not (rary-guide--box '(panel missing)))
      (dolist (bad '((foo 1) (box 1 2 3) (box 1 2 3 "4") (world "1" 2) (screen 1) (toolbar 3) nil))
        (should-error (rary-guide--box bad)))
      (should-error (rary-guide--box '(node "missing"))))))

(ert-deftest rary-guide-test-at-once ()
  ;; In batch (a board shown on no graphic frame) with `rary-animate'
  ;; t, and with `rary-animate' nil: each gesture ends before the call
  ;; returns, and no part box is needed.
  (dolist (animate '(t nil))
    (rary-guide-test--with-board
      (let ((rary-animate animate) order sent)
        (rary-set-toolbar 'top-left '((:key undo)))
        (rary-guide-test--sent sent
          (rary-guide-say "Undo the move")
          (rary-guide-click '(screen 300 200) (lambda () (push (list 'click (rary-guide-busy-p)) order)))
          (should (equal order '((click nil))))
          (should-not (rary-guide-busy-p))
          ;; The pointer is on the target, up, with its frame; the ripple ended.
          (should (equal (car sent) [[300.0 200.0 0.0] nil [286.0 186.0 314.0 214.0 1.0] "Undo the move" [] 0.0 24 nil]))
          ;; A part that the last frame did not draw: the pointer stays.
          (rary-guide-click '(toolbar undo) (lambda () (push 'toolbar order)))
          (should (eq (car order) 'toolbar))
          (should (equal (aref (car sent) 0) [300.0 200.0 0.0]))
          (should-not (aref (car sent) 2))
          (rary-guide-move '(box 0 0 10 20) 0.3 (lambda () (push 'move order)))
          (should (eq (car order) 'move))
          (should (equal (aref (car sent) 0) [5.0 10.0 0.0]))
          ;; A drag: STEP-FN gets 1.0 once, then THEN runs.
          (rary-guide-drag '(screen 100 100) '(screen 400 300) 0.5
                           (lambda (k) (push (list 'step k) order))
                           (lambda () (push 'drop order)))
          (should (equal (seq-take order 2) '(drop (step 1.0))))
          (should (= (cl-count-if (lambda (o) (eq (car-safe o) 'step)) order) 1))
          (should (equal (aref (car sent) 0) [400.0 300.0 0.0]))
          ;; Keys: a string of key names, pressed and up again, then shown.
          (rary-guide-keys "C-x C-s" (lambda () (push 'keys order)))
          (should (eq (car order) 'keys))
          (should (equal (seq-subseq (car sent) 3 6) ["Undo the move" ["C-x" "C-s"] 0.0]))
          ;; A new subtitle removes the keys.
          (rary-guide-say "Save")
          (should (equal (seq-subseq (car sent) 3 5) ["Save" []]))
          (should-not (rary-guide-busy-p))
          ;; The client moves the subtitle up.
          (setq rary-guide-bottom-margin 80)
          (rary-guide-say "Higher")
          (should (= (aref (car sent) 6) 80))
          ;; Hide removes all.
          (rary-guide-hide)
          (should-not (car sent))
          (should-not (or rary-guide--at rary-guide--frame rary-guide--text rary-guide--keys))
          ;; The next pointer comes in from the bottom right corner.
          (rary-guide-move '(screen 10 10))
          (should (equal (aref (car sent) 0) [10.0 10.0 0.0])))
        (dolist (bad (list (lambda () (rary-guide-click '(box 1)))
                           (lambda () (rary-guide-move '(screen 1 1) -1))
                           (lambda () (rary-guide-click '(screen 1 1) 3))
                           (lambda () (rary-guide-drag '(screen 1 1) '(screen 2 2) nil))
                           (lambda () (rary-guide-keys nil))
                           (lambda () (rary-guide-keys '("a" 2)))
                           (lambda () (rary-guide-say 3))))
          (should-error (funcall bad)))))))

(ert-deftest rary-guide-test-progress ()
  ;; The progress goes to the module as [STEP COUNT PAUSED HINT]; the
  ;; subtitle keeps it, hide removes it.  Unframe removes the frame only.
  (rary-guide-test--with-board
    (let ((rary-animate nil) sent)
      (rary-guide-test--sent sent
        (rary-guide-progress 12 40 nil "Space pause")
        (should (equal (car sent) [nil nil nil nil [] 0.0 24 [12 40 nil "Space pause"]]))
        (rary-guide-progress 1 1 'yes)
        (should (equal (aref (car sent) 7) [1 1 t nil]))
        (rary-guide-say "Save")
        (should (equal (aref (car sent) 7) [1 1 t nil]))
        (rary-guide-say nil)
        (should (equal (aref (car sent) 7) [1 1 t nil]))
        ;; STEP nil removes the progress; the rest is not used.
        (rary-guide-progress nil 'any 'thing 3)
        (should-not (car sent))
        (rary-guide-progress 40 40 t "Space")
        (rary-guide-hide)
        (should-not (car sent))
        (should-not rary-guide--progress)
        ;; Unframe: the pointer stays, the frame goes.
        (rary-guide-move '(screen 300 200))
        (should (aref (car sent) 2))
        (rary-guide-unframe)
        (should (equal (aref (car sent) 0) [300.0 200.0 0.0]))
        (should-not (aref (car sent) 2))
        (rary-guide-hide)
        ;; The module draws a progress without a subtitle.
        (rary-guide-progress 3 7 t "Space")
        (rary-guide-test--draw))
      (dolist (args '((0 40) (41 40) (1.0 4) (1 nil) ("1" 4) (-1 4) (1 4 nil 3) (1 4 t sym)))
        (should-error (apply #'rary-guide-progress args)))
      (dolist (bad '([1 1] [nil nil nil nil [] 0.0 24 [0 4 nil nil]] [nil nil nil nil [] 0.0 24 [5 4 nil nil]]
                     [nil nil nil nil [] 0.0 24 [1 4 nil]]))
        (should-error (rary-core-set-guide rary--board bad))))))

(ert-deftest rary-guide-test-clock ()
  ;; With the clock: the gesture runs over frames, `rary-guide-busy-p'
  ;; is non-nil until it ends, and THEN runs once at its end.
  (rary-guide-test--with-board
    (cl-letf (((symbol-function 'rary-guide--live-p) (lambda () t)))
      (let ((rary-animate t) order sent)
        (rary-guide-test--sent sent
          (rary-guide-click '(screen 300 200) (lambda () (push 'click order)))
          (should (rary-guide-busy-p))
          (should-not order)
          (with-timeout (5 (ert-fail "The click did not end"))
            (while (rary-guide-busy-p)
              (accept-process-output nil 0.01)))
          (should (equal order '(click)))
          ;; The pointer came from the bottom right corner to the target, step by step.
          (let ((ps (delq nil (mapcar (lambda (g) (and g (aref g 0))) (reverse sent)))))
            (should (< (abs (- (aref (car ps) 0) (rary--width))) 1))
            (should (< (abs (- (aref (car ps) 1) (rary--height))) 1))
            (should (equal (seq-take (car (last ps)) 2) [300.0 200.0]))
            (should (> (length (delete-dups (mapcar (lambda (p) (aref p 1)) ps))) 3)))
          ;; A press went down and up again.
          (should (cl-some (lambda (g) (and g (aref g 0) (> (aref (aref g 0) 2) 0.5))) sent))
          ;; A new gesture ends the running one first: its THEN runs.
          (setq order nil)
          (rary-guide-move '(screen 10 10) 10 (lambda () (push 'first order)))
          (rary-guide-keys '("E") (lambda () (push 'second order)))
          (should (equal order '(first)))
          (should (rary-guide-busy-p))
          ;; Hide stops the gesture: its THEN does not run.
          (rary-guide-hide)
          (should-not (rary-guide-busy-p))
          (rary-guide-test--wait 0.1)
          (should (equal order '(first)))
          (should-not (car sent)))))))

(defun rary-guide-test--wait (seconds)
  "Let the timers run for SECONDS."
  (let ((end (+ (float-time) seconds)))
    (while (< (float-time) end)
      (accept-process-output nil 0.01))))

(provide 'rary-guide-test)
;;; rary-guide-test.el ends here
