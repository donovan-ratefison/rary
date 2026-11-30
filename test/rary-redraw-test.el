;;; rary-redraw-test.el --- Tests of the partial redraw  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run with `make test'.  `rary-redraw' asks the module for a partial
;; draw when the view and the canvas size did not change, and for a
;; full draw else.

;;; Code:

(require 'ert)
(require 'rary)
(require 'rary-fx)

(declare-function rary-core-render "rary-core" (board canvas width height view-x view-y zoom))
(declare-function rary-core-render-partial "rary-core" (board canvas width height view-x view-y zoom))
(declare-function rary-core-set-dirty-overlay "rary-core" (board flag))
(declare-function rary-core-dirty "rary-core" (board))

(defvar rary-redraw-test--calls nil "The draws, the last first: `full' or `partial'.")

(defmacro rary-redraw-test--with-board (&rest body)
  "Run BODY in a new board shown in the selected window, with fake draws.
Each draw pushes `full' or `partial' to `rary-redraw-test--calls'."
  (declare (indent 0))
  `(let ((buf (rary-board-create "*rary-redraw-test*"))
         (old (window-buffer))
         (rary-redraw-test--calls nil)
         (rary-fx t)
         (rary-animate t)
         (rary-full-redraw nil)
         (rary-show-dirty nil))
     (unwind-protect
         (cl-letf (((symbol-function 'display-graphic-p) #'always)
                   ((symbol-function 'canvas-refresh) #'ignore)
                   ((symbol-function 'rary-core-render)
                    (lambda (&rest _) (push 'full rary-redraw-test--calls) 1.0))
                   ((symbol-function 'rary-core-render-partial)
                    (lambda (&rest _) (push 'partial rary-redraw-test--calls) 1.0)))
           (switch-to-buffer buf)
           ,@body)
       (switch-to-buffer old)
       (kill-buffer buf))))

(defun rary-redraw-test--last ()
  "Return the kind of the last draw."
  (car rary-redraw-test--calls))

(ert-deftest rary-redraw-test-effects-draw-partial-frames ()
  ;; The first draw is full.  The frames of a hover effect, which
  ;; change no view, are partial.
  (rary-redraw-test--with-board
    (rary-add-node :id "a" :x 0 :y 0)
    (rary-add-node :id "b" :x 400 :y 0)
    (rary-redraw)
    (should (eq (rary-redraw-test--last) 'full))
    (rary-fx--hover '(node "a" body) 10 10)
    (should (assoc 'rary-fx rary--anims))
    (setq rary-redraw-test--calls nil)
    (dotimes (_ 3)
      (rary--tick (current-buffer)))
    (should (equal rary-redraw-test--calls '(partial partial partial)))
    (when rary--anim-timer
      (cancel-timer rary--anim-timer)
      (setq rary--anim-timer nil))))

(ert-deftest rary-redraw-test-view-changes-draw-full-frames ()
  ;; A pan, a zoom, `rary-full-redraw' and a new canvas size draw in full.
  (rary-redraw-test--with-board
    (rary-add-node :id "a" :x 0 :y 0)
    (rary-redraw)
    (rary-redraw)
    (should (eq (rary-redraw-test--last) 'partial))
    (rary-set-view 50 0 1.0)
    (rary-redraw)
    (should (eq (rary-redraw-test--last) 'full))
    (rary-redraw)
    (should (eq (rary-redraw-test--last) 'partial))
    (rary-set-view 50 0 1.5)
    (rary-redraw)
    (should (eq (rary-redraw-test--last) 'full))
    (let ((rary-full-redraw t))
      (rary-redraw)
      (should (eq (rary-redraw-test--last) 'full)))
    (cl-letf (((symbol-function 'rary--width) (lambda () 333)))
      (rary-redraw)
      (should (eq (rary-redraw-test--last) 'full)))))

(ert-deftest rary-redraw-test-view-hook-runs-once-for-each-view ()
  ;; The hook runs before the draw of a new view, once.  A HUD that it
  ;; sets draws in the same frame: no redraw timer stays.
  (rary-redraw-test--with-board
    (let ((views nil))
      (add-hook 'rary-view-changed-hook
                (lambda () (push (rary-view) views) (rary-set-hud nil)) nil t)
      (rary-redraw)
      (rary-redraw)
      (should (= (length views) 1))
      (rary--pan 30.0 0)
      (rary-redraw)
      (should (equal (car views) '(30.0 0.0 1.0)))
      (should (= (length views) 2))
      (should-not rary--timer))))

(ert-deftest rary-redraw-test-dirty-overlay-goes-to-the-module ()
  ;; The option goes to the module once for each change.
  (rary-redraw-test--with-board
    (let ((sent nil))
      (cl-letf (((symbol-function 'rary-core-set-dirty-overlay)
                 (lambda (_ flag) (push flag sent))))
        (rary-redraw)
        (should-not sent)
        (let ((rary-show-dirty t))
          (rary-redraw)
          (rary-redraw))
        (should (equal sent '(t)))
        (rary-redraw)
        (should (equal sent '(nil t)))))))

(ert-deftest rary-redraw-test-module-partial-draw ()
  ;; The module: a full frame has no dirty boxes, a partial frame after a
  ;; move has boxes in the canvas.
  (skip-unless (fboundp 'rary-core-render-partial))
  (let ((buf (rary-board-create "*rary-redraw-test*")))
    (unwind-protect
        (with-current-buffer buf
          (rary-add-node :id "a" :x 20 :y 20 :w 100 :h 60)
          (rary-add-node :id "b" :x 200 :y 120 :w 100 :h 60)
          (let ((canvas (list 'image :type 'canvas :id 'rary-redraw-test :data-width 400 :data-height 300)))
            ;; The first frame of a view keeps only the view, the second one
            ;; makes the copy of the elements.
            (rary-core-render rary--board canvas 400 300 0 0 1)
            (should-not (rary-core-dirty rary--board))
            (rary-core-render-partial rary--board canvas 400 300 0 0 1)
            (should-not (rary-core-dirty rary--board))
            (rary-move-node "a" 30 25)
            (rary-core-render-partial rary--board canvas 400 300 0 0 1)
            (let ((boxes (rary-core-dirty rary--board)))
              (should boxes)
              (dolist (b boxes)
                (should (and (>= (aref b 0) 0) (>= (aref b 1) 0)
                             (<= (+ (aref b 0) (aref b 2)) 400) (<= (+ (aref b 1) (aref b 3)) 300))))
              ;; The box of node b is not dirty.
              (should-not (cl-some (lambda (b) (and (> (+ (aref b 0) (aref b 2)) 210) (> (+ (aref b 1) (aref b 3)) 130)))
                                   boxes)))
            ;; A pan draws in full.
            (rary-core-render-partial rary--board canvas 400 300 5 0 1)
            (should-not (rary-core-dirty rary--board))
            (rary-core-set-dirty-overlay rary--board t)
            (rary-core-render-partial rary--board canvas 400 300 5 0 1)
            (rary-core-set-dirty-overlay rary--board nil)))
      (kill-buffer buf))))

(provide 'rary-redraw-test)
;;; rary-redraw-test.el ends here
