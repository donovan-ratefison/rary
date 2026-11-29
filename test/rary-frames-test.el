;;; rary-frames-test.el --- Tests for the animated images of rary  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run with `make test'.  The keys :frames, :fps and :phase, the calls
;; to the module, the board files and the clock of the animated images.
;; Batch has no graphic frame: the tests replace the answer of the
;; module about the last draw.

;;; Code:

(require 'ert)
(require 'rary)
(require 'rary-file)

(declare-function rary-core-render "rary-core" (board canvas width height view-x view-y zoom))

(defmacro rary-frames-test--with-board (&rest body)
  "Run BODY in a new board buffer shown in the selected window.
`calls' is bound to the list of the argument lists of
`rary-core-set-node-frames', the last call first."
  (declare (indent 0))
  `(let ((buf (rary-board-create "*rary-frames-test*"))
         (old (window-buffer))
         (calls nil))
     (cl-letf* ((frames (symbol-function 'rary-core-set-node-frames))
                ((symbol-function 'rary-core-set-node-frames)
                 (lambda (&rest args) (push (cdr args) calls) (apply frames args))))
       (unwind-protect
           (progn (switch-to-buffer buf)
                  ,@body)
         (switch-to-buffer old)
         (kill-buffer buf)))))

(defun rary-frames-test--timer ()
  "Return the pending timer of the animation clock, or nil."
  (cl-find #'rary--tick timer-list :key #'timer--function))

(defun rary-frames-test--tick ()
  "Cancel the pending clock timer and run one tick now.
Return the delay in seconds of the next tick, or nil when the clock stops."
  (when rary--anim-timer
    (cancel-timer rary--anim-timer))
  (rary--tick (current-buffer))
  (when-let* ((tm (rary-frames-test--timer)))
    (- (float-time (timer--time tm)) (float-time))))

(ert-deftest rary-frames-test-keys ()
  (rary-frames-test--with-board
    (rary-add-node :id "a" :kind 'image :frames '("/f/a0.svg" "/f/a1.svg") :fps 6 :phase 0.5)
    (let ((n (rary-node "a")))
      (should (equal (rary-node-frames n) '("/f/a0.svg" "/f/a1.svg")))
      (should (equal (list (rary-node-fps n) (rary-node-phase n)) '(6 0.5))))
    ;; One call with the files, the rate and the phase.
    (should (equal calls '(("a" ["/f/a0.svg" "/f/a1.svg"] 6 0.5))))
    ;; Bad values change nothing.
    (dolist (bad '((:frames "/f/a.svg") (:frames ("/f/a.svg" 3)) (:fps 0) (:fps 31)
                   (:fps "6") (:phase a) (:phase 1.0e+INF)))
      (should-error (apply #'rary-update-node "a" :title "x" bad) :type 'wrong-type-argument))
    (should-not (rary-node-title (rary-node "a")))
    (should-error (rary-add-node :id "b" :fps -1) :type 'wrong-type-argument)
    (should-not (rary-node "b"))
    ;; The defaults: 8 images per second, phase 0.
    (setq calls nil)
    (rary-update-node "a" :fps nil :phase nil)
    (should (equal calls '(("a" ["/f/a0.svg" "/f/a1.svg"] 8 0))))
    ;; Undo puts the old values back.
    (rary-undo)
    (should (equal (rary-node-fps (rary-node "a")) 6))
    ;; No frames: an empty vector removes the animation.
    (setq calls nil)
    (rary-update-node "a" :frames nil)
    (should (equal (car calls) '("a" [] 6 0.5)))
    (rary-undo)
    (should (equal (rary-node-frames (rary-node "a")) '("/f/a0.svg" "/f/a1.svg")))
    ;; A node with no frames sends none.
    (setq calls nil)
    (rary-add-node :id "c" :kind 'image :image "/f/c.svg")
    (rary-update-node "c" :tint #x112233)
    (should-not calls)))

(ert-deftest rary-frames-test-first-frame-is-the-image ()
  (rary-frames-test--with-board
    (let (images)
      (cl-letf* ((image (symbol-function 'rary-core-set-node-image))
                 ((symbol-function 'rary-core-set-node-image)
                  (lambda (&rest args) (push (cdr args) images) (apply image args))))
        (rary-add-node :id "a" :kind 'image :frames '("/f/a0.svg" "/f/a1.svg") :tint #x445566 :flip t)
        (should (equal (car images) '("a" "/f/a0.svg" #x445566 t)))
        (rary-update-node "a" :image "/f/still.svg")
        (should (equal (car images) '("a" "/f/still.svg" #x445566 t)))
        ;; `rary-animate' nil: only the first frame.
        (let ((rary-animate nil))
          (rary-update-node "a" :fps 4))
        (should (equal (car calls) '("a" ["/f/a0.svg"] 4 0)))))))

(ert-deftest rary-frames-test-add-nodes-copy-and-delete ()
  (rary-frames-test--with-board
    (rary-add-nodes (list (list :id "a" :kind 'image :frames '("/f/a0.svg" "/f/a1.svg") :fps 5)
                          (list :id "b" :kind 'image :image "/f/b.svg")))
    (should (equal calls '(("a" ["/f/a0.svg" "/f/a1.svg"] 5 0))))
    (should-error (rary-add-nodes (list (list :id "c") (list :id "d" :frames 3)))
                  :type 'wrong-type-argument)
    (should-not (rary-node "c"))
    ;; A copy keeps the frames.
    (rary-select '("a"))
    (rary-copy)
    (let ((id (car (rary-paste))))
      (should (equal (rary-node-frames (rary-node id)) '("/f/a0.svg" "/f/a1.svg")))
      (should (equal (rary-node-fps (rary-node id)) 5)))
    ;; Undo of a delete puts them back.
    (rary-delete-node "a")
    (rary-undo)
    (should (equal (rary-node-frames (rary-node "a")) '("/f/a0.svg" "/f/a1.svg")))))

(ert-deftest rary-frames-test-board-file ()
  (let ((dir (file-name-as-directory (make-temp-file "rary-frames-test-" t))))
    (unwind-protect
        (let ((file (expand-file-name "b.rary" dir))
              (out (expand-file-name "/other/x.svg")))
          (rary-frames-test--with-board
            (rary-add-node :id "a" :kind 'image :fps 2.5 :phase -1
                           :frames (list (expand-file-name "img/a0.svg" dir) out))
            (rary-add-node :id "b")
            (rary-file-write file))
          (let ((text (with-temp-buffer (insert-file-contents file) (buffer-string))))
            ;; Relative names in the directory of the file, no keys for a plain node.
            (should (string-search "\"frames\":[\"img/a0.svg\",\"/other/x.svg\"],\"fps\":2.5,\"phase\":-1" text))
            (should-not (string-search "\"fps\"" (substring text (string-search "\"id\":\"b\"" text)))))
          (rary-frames-test--with-board
            (rary-file-read file)
            (let ((n (rary-node "a")))
              (should (equal (rary-node-frames n) (list (expand-file-name "img/a0.svg" dir) out)))
              (should (equal (list (rary-node-fps n) (rary-node-phase n)) '(2.5 -1))))
            (should-not (rary-node-frames (rary-node "b"))))
          ;; A bad value is an error.
          (with-temp-file file
            (insert "{\"rary\": 1, \"nodes\": [{\"id\":\"a\",\"x\":0,\"y\":0,\"w\":1,\"h\":1,\"fps\":40}], \"edges\": []}"))
          (rary-frames-test--with-board
            (should-error (rary-file-read file) :type 'user-error)))
      (delete-directory dir t))))

(ert-deftest rary-frames-test-ambient-rate ()
  (rary-frames-test--with-board
    (should-not (rary--ambient-rate))
    (rary-add-node :id "a" :kind 'image :frames '("/f/a0.svg" "/f/a1.svg") :fps 4)
    (should (equal (rary--ambient-rate) 4))
    ;; One frame is not an animation.
    (rary-add-node :id "s" :kind 'image :frames '("/f/s.svg") :fps 30)
    (should (equal (rary--ambient-rate) 4))
    ;; The least common multiple, rounded up, at most `rary-ambient-fps'.
    (rary-add-node :id "b" :kind 'image :frames '("/f/b0.svg" "/f/b1.svg") :fps 2.5)
    (should (equal (rary--ambient-rate) 12))
    (let ((rary-ambient-fps 10))
      (should (equal (rary--ambient-rate) 10)))
    (let ((rary-ambient-fps 0))
      (should-not (rary--ambient-rate)))))

(ert-deftest rary-frames-test-ambient-clock ()
  (rary-frames-test--with-board
    (let ((shown nil) (focus t))
      (cl-letf (((symbol-function 'rary-core-animated-visible-p) (lambda (_) shown))
                ((symbol-function 'rary--focus-p) (lambda () focus)))
        (rary-add-node :id "a" :kind 'image :frames '("/f/a0.svg" "/f/a1.svg") :fps 4)
        (rary-add-node :id "b" :kind 'image :frames '("/f/b0.svg" "/f/b1.svg") :fps 6)
        ;; No animated image in the view of the last draw: no clock.
        (rary--clock)
        (should-not (rary-frames-test--timer))
        (setq shown t)
        (rary--clock)
        (should (rary-frames-test--timer))
        ;; 12 images per second for 4 and 6.
        (should (< 0.07 (rary-frames-test--tick) 0.09))
        (should (< 0.07 (rary-frames-test--tick) 0.09))
        ;; A running animation or a flow edge: 60 frames per second.
        (rary-run-animation 'test (lambda (now) (and now (< now 1.0e+INF))))
        (should (< (rary-frames-test--tick) 0.02))
        (rary-stop-animation 'test)
        (rary-add-edge "a" "b" :id "ab" :kind 'flow)
        (should (< (rary-frames-test--tick) 0.02))
        (rary-delete-edge "ab")
        (rary-frames-test--tick)
        (while rary--anims
          (rary-frames-test--tick))
        (should (< 0.07 (rary-frames-test--tick) 0.09))
        ;; No focus: the clock stops at its next frame, and starts again with the focus.
        (setq focus nil)
        (should-not (rary-frames-test--tick))
        (should-not rary--anim-timer)
        (rary--focus-changed)
        (should-not rary--anim-timer)
        (setq focus t)
        (rary--focus-changed)
        (should (rary-frames-test--timer))
        ;; Out of the view, then back.
        (setq shown nil)
        (should-not (rary-frames-test--tick))
        (setq shown t)
        (rary--clock)
        (should (rary-frames-test--timer))
        ;; A hidden board: no clock, and the clock again when it shows.
        (switch-to-buffer (get-buffer-create "*rary-frames-test-other*"))
        (with-current-buffer buf
          (should-not (rary-frames-test--tick)))
        (switch-to-buffer buf)
        (rary--shown (selected-window))
        (should (rary-frames-test--timer))
        (kill-buffer "*rary-frames-test-other*")
        ;; `rary-ambient-fps' 0 and `rary-animate' nil: no clock.
        (let ((rary-ambient-fps 0))
          (should-not (rary-frames-test--tick))
          (rary--clock)
          (should-not rary--anim-timer))
        (let ((rary-animate nil))
          (rary--clock)
          (should-not rary--anim-timer))))))

(ert-deftest rary-frames-test-draw-starts-the-clock ()
  ;; A draw that shows an animated image starts the clock.
  (rary-frames-test--with-board
    (let ((shown nil))
      (cl-letf (((symbol-function 'rary-core-animated-visible-p) (lambda (_) shown))
                ((symbol-function 'display-graphic-p) #'always)
                ((symbol-function 'rary--focus-p) #'always)
                ((symbol-function 'rary-core-render) (lambda (&rest _) 1.0))
                ((symbol-function 'canvas-refresh) #'ignore))
        (rary-add-node :id "a" :kind 'image :frames '("/f/a0.svg" "/f/a1.svg"))
        (rary-redraw)
        (should-not rary--anim-timer)
        (setq shown t)
        (rary-redraw)
        (should (rary-frames-test--timer))
        ;; In a tick, the draw starts no second clock.
        (rary-frames-test--tick)
        (should (= 1 (cl-count #'rary--tick timer-list :key #'timer--function)))))))

(provide 'rary-frames-test)
;;; rary-frames-test.el ends here
