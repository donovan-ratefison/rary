;;; rary-fx-test.el --- Tests for rary-fx  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run with `make test'.  Most tests use a fake clock: they call the
;; animation of the effects (`rary-fx--frame') with their own times and
;; do not wait for the timers.

;;; Code:

(require 'ert)
(require 'rary)
(require 'rary-fx)

(declare-function rary-core-hit "rary-core" (board x y tolerance))
(declare-function rary-core-bounds "rary-core" (board))

(defvar rary-fx-test--now 1000.0 "Time of the fake clock.")

(defmacro rary-fx-test--with-board (&rest body)
  "Run BODY in a new board shown in the selected window, with the fake clock.
In batch the selected window is on a visible frame, so the effects animate."
  (declare (indent 0))
  `(let* ((rary-fx-test--now 1000.0)
          (rary-fx--clock (lambda () rary-fx-test--now))
          (rary-fx t)
          (rary-animate t)
          (rary-hover-focus t)
          (buf (rary-board-create "*rary-fx-test*"))
          (old (window-buffer)))
     (unwind-protect
         (progn (switch-to-buffer buf)
                ,@body)
       (switch-to-buffer old)
       (kill-buffer buf))))

(defun rary-fx-test--at (dt)
  "Move the fake clock DT seconds on and draw one frame of the effects.
Return non-nil while tweens run."
  (setq rary-fx-test--now (+ rary-fx-test--now dt))
  (rary-fx--frame rary-fx-test--now))

(defun rary-fx-test--run (&optional seconds)
  "Step the fake clock by 1/60 s for SECONDS (default 1) or until no tween runs."
  (let ((n (round (* 60 (or seconds 1)))))
    (while (and (> n 0) (rary-fx-test--at (/ 1.0 60)))
      (setq n (1- n)))))

(defun rary-fx-test--v (id prop &optional type)
  "Return the effect PROP of node ID (or of TYPE `edge')."
  (rary-fx-value (cl-list* (or type 'node) id prop)))

(defun rary-fx-test--three ()
  "Add the nodes a, b, c and the edges a-b, b-c."
  (rary-add-node :id "a" :x 0 :y 0)
  (rary-add-node :id "b" :x 400 :y 0)
  (rary-add-node :id "c" :x 800 :y 0)
  (rary-add-edge "a" "b" :id "ab")
  (rary-add-edge "b" "c" :id "bc"))

(ert-deftest rary-fx-test-ease-end-points ()
  (dolist (e '(out in in-out spring linear))
    (should (eql (rary-fx-ease e 0) 0.0))
    (should (eql (rary-fx-ease e 1) 1.0))
    (should (eql (rary-fx-ease e -0.5) 0.0))
    (should (eql (rary-fx-ease e 1.5) 1.0)))
  ;; The spring has one small overshoot: the curve goes up, then down to 1.
  (let* ((vals (mapcar (lambda (i) (rary-fx-ease 'spring (/ i 100.0))) (number-sequence 0 100)))
         (top (apply #'max vals))
         (turns (cl-loop for (a b c) on vals while c count (and (> b a) (> b c)))))
    (should (> top 1.0))
    (should (< top 1.11))
    (should (= turns 1)))
  (should (< (rary-fx-ease 'out 0.5) 1.0))
  (should (> (rary-fx-ease 'out 0.5) 0.5))
  (should (< (rary-fx-ease 'in 0.5) 0.5)))

(ert-deftest rary-fx-test-tween-retarget-and-reverse ()
  (rary-fx-test--with-board
    (rary-add-node :id "a")
    (let ((key '(node "a" . ring)))
      (rary-fx-tween key 1.0 0.2)
      (should (= (rary-fx-value key) 0.0))
      (rary-fx-test--at 0.1)
      (let ((mid (rary-fx-value key)))
        (should (< 0.5 mid 1.0))
        ;; A new target reverses from the current value: no jump.
        (rary-fx-tween key 0.0 0.2)
        (rary-fx-test--at 0.0)
        (should (= (rary-fx-value key) mid))
        (rary-fx-test--at 0.05)
        (should (< (rary-fx-value key) mid)))
      ;; The same target again does not restart the tween.
      (let ((tw (gethash key rary-fx--tweens)))
        (rary-fx-tween key 0.0 0.2)
        (should (eq (gethash key rary-fx--tweens) tw)))
      (rary-fx-test--run)
      (should (= (rary-fx-value key) 0.0))
      (should (= (hash-table-count rary-fx--tweens) 0))
      ;; The end value of the default leaves no entry.
      (should-not (gethash key rary-fx--values)))))

(ert-deftest rary-fx-test-hover-lift-and-port ()
  (rary-fx-test--with-board
    (rary-add-node :id "a")
    (rary-fx--hover '(node "a" body) 10 10)
    (rary-fx-test--at 0.08)
    (let ((half (rary-fx-test--v "a" 'lift)))
      (should (< 0.3 half 1.0))
      ;; Out before the end: the lift goes down from where it is.
      (rary-fx--hover nil nil nil)
      (rary-fx-test--at 0.0)
      (should (= (rary-fx-test--v "a" 'lift) half))
      (rary-fx-test--run)
      (should (= (rary-fx-test--v "a" 'lift) 0.0)))
    (rary-fx--hover '(node "a" body) 10 10)
    (rary-fx-test--run)
    (should (= (rary-fx-test--v "a" 'lift) 1.0))
    (should (= (rary-fx-test--v "a" 'port) 1.0))
    (should (= (rary-fx-test--v "a" 'grow) 0.0))
    ;; The port hint is a port of the hit test.
    (should (equal (rary-core-hit rary--board 220 55 1) ["node" "a" "port"]))
    (rary-fx--hover '(node "a" port) 220 55)
    (rary-fx-test--run)
    (should (= (rary-fx-test--v "a" 'grow) 1.0))
    ;; A selected node has its own port: no hint.
    (rary-select '("a"))
    (rary-fx-test--run)
    (should (= (rary-fx-test--v "a" 'port) 0.0))))

(ert-deftest rary-fx-test-edge-hover ()
  (rary-fx-test--with-board
    (rary-fx-test--three)
    (rary-fx--hover '(edge "ab") 300 55)
    (rary-fx-test--run)
    (should (= (rary-fx-test--v "ab" 'width 'edge) 1.8))
    (rary-fx--hover nil nil nil)
    (rary-fx-test--run)
    (should (= (rary-fx-test--v "ab" 'width 'edge) 1.0))))

(ert-deftest rary-fx-test-focus-delay-and-rules ()
  (rary-fx-test--with-board
    (rary-fx-test--three)
    (rary-fx--hover '(node "b" body) 10 10)
    ;; No focus before the delay.
    (should-not rary-fx--focus)
    (should rary-fx--focus-timer)
    (should (< (abs (- (float-time (timer--time rary-fx--focus-timer)) (float-time) rary-fx-focus-delay))
               0.05))
    (timer-event-handler rary-fx--focus-timer)
    (should (equal rary-fx--focus "b"))
    (rary-fx-test--run)
    (should (= (rary-fx-value '(board . dim)) rary-fx--dim))
    (should (= (rary-fx-test--v "ab" 'mix 'edge) 1.0))
    (should (= (rary-fx-test--v "ab" 'width 'edge) 1.5))
    (should (= (rary-fx-test--v "a" 'ring) 1.0))
    (should (= (rary-fx-test--v "b" 'ring) 0.0))
    ;; A move to another card switches the focus at once.
    (rary-fx--hover '(node "a" body) 10 10)
    (should (equal rary-fx--focus "a"))
    (should-not rary-fx--focus-timer)
    (should (equal rary-fx--focus-sets '(("a" "b") "ab")))
    (rary-fx-test--run)
    (should (= (rary-fx-test--v "bc" 'mix 'edge) 0.0))
    (should (= (rary-fx-test--v "c" 'ring) 0.0))
    ;; A move in a drag turns the focus off.
    (let ((track-mouse t))
      (rary-move-node "a" 5 5))
    (should-not rary-fx--focus)
    (rary-fx-test--run)
    (should (= (rary-fx-value '(board . dim)) 0.0))
    ;; The end of the command gives it back after the delay.
    (with-current-buffer buf (rary-fx--post-command))
    (should rary-fx--focus-timer)
    ;; A timer that fires in a drag does not focus.
    (let ((track-mouse t))
      (timer-event-handler rary-fx--focus-timer))
    (should-not rary-fx--focus)
    ;; The background: no focus, no timer.
    (rary-fx--post-command)
    (rary-fx--hover nil nil nil)
    (should-not rary-fx--focus-timer)
    ;; The option turns it off.
    (let ((rary-hover-focus nil))
      (rary-fx--hover '(node "b" body) 10 10)
      (should-not rary-fx--focus-timer))))

(ert-deftest rary-fx-test-focus-needs-three-nodes ()
  (rary-fx-test--with-board
    (rary-add-node :id "a")
    (rary-add-node :id "b" :x 400)
    (rary-add-edge "a" "b")
    (rary-fx--hover '(node "a" body) 10 10)
    (should-not rary-fx--focus-timer)
    (should-not rary-fx--focus)))

(ert-deftest rary-fx-test-pop-in-and-stagger ()
  (rary-fx-test--with-board
    (let ((id (rary-new-node 0 0)))
      (should (= (rary-fx-test--v id 'scale) 0.92))
      (should (= (rary-fx-test--v id 'alpha) 0.0))
      (let ((top 0.0))
        (while (rary-fx-test--at (/ 1.0 60))
          (setq top (max top (rary-fx-test--v id 'scale))))
        ;; One small overshoot, then exactly the end.
        (should (> top 1.0))
        (should (< top 1.01)))
      (should (= (rary-fx-test--v id 'scale) 1.0))
      (should (= (rary-fx-test--v id 'alpha) 1.0))
      (should (= (hash-table-count rary-fx--values) 0))
      ;; A paste of 6 nodes: each starts 25 ms after the one before.
      (rary-select (list id))
      (rary-copy)
      (dotimes (_ 5) (rary-duplicate))
      (rary-select (mapcar #'rary-node-id (rary-nodes)))
      (rary-copy)
      (let ((ids (rary-paste)))
        (should (= (length ids) 6))
        (rary-fx-test--at 0.03)
        (should (> (rary-fx-test--v (nth 0 ids) 'alpha) 0.0))
        (should (> (rary-fx-test--v (nth 1 ids) 'alpha) 0.0))
        (should (= (rary-fx-test--v (nth 2 ids) 'alpha) 0.0))
        (rary-fx-test--at 0.1)
        (should (> (rary-fx-test--v (nth 5 ids) 'alpha) 0.0))
        (rary-fx-test--run)
        (should (cl-every (lambda (i) (= (rary-fx-test--v i 'scale) 1.0)) ids))))))

(ert-deftest rary-fx-test-no-ghost-of-a-hidden-node ()
  (rary-fx-test--with-board
    (rary-fx-test--three)
    (rary-fx-test--run)
    ;; A node that `rary-fade-node' fades to 0 has no ghost, nor its edges.
    (rary-fade-node "b" 1.0 0.0)
    (rary-delete-node "b")
    (should (= (hash-table-count rary-fx--ghosts) 0))
    ;; No ghost under `rary-inhibit-change-hooks'.
    (let ((rary-inhibit-change-hooks t))
      (rary-delete-node "c"))
    (should (= (hash-table-count rary-fx--ghosts) 0))
    ;; A node back with the same ID has its ghost again.
    (rary-add-node :id "b" :x 400 :y 0)
    (rary-fx-test--run)
    (rary-delete-node "b")
    (should (gethash "rary-fx-ghost:b" rary-fx--ghosts))
    ;; A fade to 0.5 keeps the ghost.
    (rary-fx-test--run)
    (rary-fade-node "a" 1.0 0.5)
    (rary-delete-node "a")
    (should (gethash "rary-fx-ghost:a" rary-fx--ghosts))))

(ert-deftest rary-fx-test-leave-and-undo-in-the-fade ()
  (rary-fx-test--with-board
    (rary-fx-test--three)
    (rary-select '("b"))
    (rary-fx-test--run)
    (rary-delete-selection)
    ;; The model changed at once; the picture has ghosts.
    (should-not (rary-node "b"))
    (should-not (rary-edge "ab"))
    (should (gethash "rary-fx-ghost:b" rary-fx--ghosts))
    (should (gethash "rary-fx-ghost:ab" rary-fx--ghosts))
    ;; A ghost has no hit and no bounds.
    (should-not (rary-core-hit rary--board 500 50 1))
    (should (equal (rary-core-bounds rary--board) [0.0 0.0 1020.0 110.0]))
    (rary-fx-test--at 0.08)
    (should (< 0.94 (rary-fx-test--v "rary-fx-ghost:b" 'scale) 1.0))
    ;; Undo in the fade: the node and its edges come back, the ghosts go.
    (rary-undo)
    (should (rary-node "b"))
    (should (rary-edge "ab"))
    (should (= (hash-table-count rary-fx--ghosts) 0))
    (should (equal (rary-core-hit rary--board 500 50 1) ["node" "b" "body"]))
    (rary-fx-test--run)
    (should (= (rary-fx-test--v "b" 'alpha) 1.0))
    (should (= (hash-table-count rary-fx--values) 0))
    ;; A delete that ends its fade removes the ghosts from the module.
    (rary-select '("c"))
    (rary-delete-selection)
    (rary-fx-test--run)
    (should (= (hash-table-count rary-fx--ghosts) 0))
    (should (equal (rary-core-bounds rary--board) [0.0 0.0 620.0 110.0]))
    ;; Undo after the fade brings it back too.
    (rary-undo)
    (should (rary-node "c"))
    (rary-fx-test--run)
    (should (= (hash-table-count rary-fx--values) 0))))

(ert-deftest rary-fx-test-edge-from-port-draws-itself ()
  (rary-fx-test--with-board
    (rary-add-node :id "a")
    (rary-add-node :id "b" :x 400)
    (let ((e (let ((this-command 'rary-mouse-down)) (rary-add-edge "a" "b"))))
      (should (= (rary-fx-test--v e 'length 'edge) 0.0))
      (rary-fx-test--at 0.1)
      (should (< 0.0 (rary-fx-test--v e 'length 'edge) 1.0))
      (rary-fx-test--run)
      (should (= (rary-fx-test--v e 'length 'edge) 1.0)))
    ;; An edge from Lisp does not.
    (let ((e (rary-add-edge "b" "a")))
      (should (= (rary-fx-test--v e 'length 'edge) 1.0)))))

(ert-deftest rary-fx-test-selection-grows-in ()
  (rary-fx-test--with-board
    (rary-add-node :id "a")
    (rary-select '("a"))
    (should (= (rary-fx-test--v "a" 'select) 0.0))
    (rary-fx-test--at 0.06)
    (should (< 0.0 (rary-fx-test--v "a" 'select) 1.0))
    (rary-fx-test--run)
    (should (= (rary-fx-test--v "a" 'select) 1.0))
    ;; A node that stays selected does not grow again.
    (rary-add-node :id "b" :x 400)
    (rary-select '("a" "b"))
    (should (= (rary-fx-test--v "a" 'select) 1.0))
    (should (= (rary-fx-test--v "b" 'select) 0.0))))

(ert-deftest rary-fx-test-off-gives-end-states-at-once ()
  (rary-fx-test--with-board
    (rary-fx-test--three)
    ;; `rary-animate' nil: the effects jump to their end.
    (let ((rary-animate nil))
      (rary-fx--hover '(node "a" body) 10 10)
      (should (= (rary-fx-test--v "a" 'lift) 1.0))
      (should (equal rary-fx--focus "a"))
      (should (= (rary-fx-value '(board . dim)) rary-fx--dim))
      (let ((id (rary-new-node 0 300)))
        (should (= (rary-fx-test--v id 'scale) 1.0)))
      (rary-select '("b"))
      (should (= (rary-fx-test--v "b" 'select) 1.0))
      (rary-delete-selection)
      (should (= (hash-table-count rary-fx--ghosts) 0))
      (should (= (hash-table-count rary-fx--tweens) 0))
      (rary-fx--hover nil nil nil)
      (should (= (rary-fx-value '(board . dim)) 0.0)))
    ;; `rary-fx' nil: no effect, and the old values go back to the defaults.
    (rary-fx--hover '(node "a" body) 10 10)
    (let ((rary-fx nil))
      (rary-fx--hover nil nil nil)
      (should (= (hash-table-count rary-fx--values) 0))
      (should (= (rary-fx-test--v "a" 'lift) 0.0))
      (rary-fx--hover '(node "a" body) 10 10)
      (should (= (rary-fx-test--v "a" 'lift) 0.0))
      (let ((id (rary-new-node 0 300)))
        ;; The plain fade of rary.el.
        (should (assoc (cons 'fade id) rary--anims))
        (should (= (hash-table-count rary-fx--values) 0))))))

(ert-deftest rary-fx-test-idle-hovered-board-has-no-clock ()
  ;; The real clock: the transition ends, then no timer runs.
  (let ((rary-fx t) (rary-animate t)
        (buf (rary-board-create "*rary-fx-test*"))
        (old (window-buffer)))
    (unwind-protect
        (progn
          (switch-to-buffer buf)
          (rary-add-node :id "a")
          (rary-add-node :id "b" :x 400)
          (rary-add-node :id "c" :x 800)
          (rary-add-edge "a" "b")
          (rary-fx--hover '(node "a" body) 10 10)
          (should rary--anim-timer)
          (let ((end (+ (float-time) 1.0)))
            (while (< (float-time) end)
              (accept-process-output nil 0.01)))
          (should (= (rary-fx-test--v "a" 'lift) 1.0))
          (should (equal rary-fx--focus "a"))
          (should-not rary--anim-timer)
          (should-not rary--anims)
          (should-not rary-fx--focus-timer)
          (should-not (cl-find-if (lambda (tm) (memq (timer--function tm) '(rary--tick rary-fx--focus-fire)))
                                  timer-list)))
      (switch-to-buffer old)
      (kill-buffer buf))))

(ert-deftest rary-fx-test-link-highlight ()
  (require 'rary-text)
  (rary-fx-test--with-board
    (rary-add-node :id "a" :x 0 :y 0 :w 300 :title "" :format 'org
                   :text "[[https://example.com][link]] and more text")
    (rary-redraw)
    (rary-fx--hover '(node "a" body) 14 16)
    (rary-fx--motion 14 16)
    (should (equal rary-fx--link '("a" 0 4)))
    (rary-fx--motion 200 16)
    (should-not rary-fx--link)
    (rary-fx--motion 14 16)
    (rary-fx--hover nil nil nil)
    (should-not rary-fx--link)))

(provide 'rary-fx-test)
;;; rary-fx-test.el ends here
