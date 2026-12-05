;;; rary-motion-test.el --- Tests for the glide, the smooth zoom and the snap  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run with `make test'.  The math of rary-motion.el, and the pan
;; glide, the wheel, the pinch, the snap and the guides of a board.

;;; Code:

(require 'ert)
(require 'rary)
(require 'rary-motion)

(defmacro rary-motion-test--with-board (&rest body)
  "Run BODY in a new board of 1000 x 800 pixels in the selected window.
In batch, the selected window is on a visible frame, so the clock can
run.  The view is the world origin at zoom 1."
  (declare (indent 0))
  `(let ((buf (rary-board-create "*rary-motion-test*"))
         (old (window-buffer)))
     (unwind-protect
         (progn (switch-to-buffer buf)
                (plist-put (cdr rary--canvas) :data-width 1000)
                (plist-put (cdr rary--canvas) :data-height 800)
                (setq rary--scale 1.0)
                ,@body)
       (switch-to-buffer old)
       (kill-buffer buf))))

(defun rary-motion-test--frames (&optional seconds)
  "Let the timers run for SECONDS (default 0.1)."
  (let ((end (+ (float-time) (or seconds 0.1))))
    (while (< (float-time) end)
      (accept-process-output nil 0.01))))

(defun rary-motion-test--clock-p ()
  "Return non-nil when a rary animation timer is in `timer-list'."
  (cl-find #'rary--tick timer-list :key #'timer--function))

(defun rary-motion-test--posn (x y &optional ms)
  "Return a mouse position at pixel X, Y with the time stamp MS."
  (list (selected-window) nil (cons x y) (or ms 0) nil 1 nil nil nil nil))

(defun rary-motion-test--drag (events &optional down)
  "Press at the first position of EVENTS and drag.
EVENTS is a list of (X Y MS): the pixel and the time stamp in
milliseconds.  The last element is the release.  DOWN is the type of
the press event, `down-mouse-1' by default."
  (let* ((p (car events))
         (start (rary-motion-test--posn (nth 0 p) (nth 1 p) (nth 2 p)))
         (queue (append (mapcar (lambda (e) (list 'mouse-movement (apply #'rary-motion-test--posn e)))
                                (butlast (cdr events)))
                        (list (list 'drag-mouse-1 start
                                    (apply #'rary-motion-test--posn (car (last events))))))))
    (cl-letf (((symbol-function 'read-event) (lambda (&rest _) (pop queue))))
      (rary-mouse-down (list (or down 'down-mouse-1) start)))))

(defun rary-motion-test--xy (id)
  "Return the position (X Y) of node ID."
  (let ((n (rary-node id)))
    (list (rary-node-x n) (rary-node-y n))))

;;; Glide math

(ert-deftest rary-motion-test-velocity ()
  ;; The speed of the last 70 ms: from the sample at 0.95 to the release.
  (let ((v (rary-motion-velocity '((1.0 200 0) (0.99 190 0) (0.98 180 0) (0.95 150 10) (0.9 100 10)))))
    (should (< (abs (- (car v) 1000.0)) 1e-6))
    (should (< (abs (- (cdr v) -200.0)) 1e-6)))
  ;; The pointer stopped 100 ms before the release: no glide.
  (should-not (rary-motion-velocity '((1.2 200 0) (1.1 200 0) (1.09 190 0) (1.08 180 0))))
  ;; A pointer that slows down gives a lower speed.
  (should (< (car (rary-motion-velocity '((1.04 200 0) (1.0 200 0) (0.99 190 0) (0.98 180 0))))
             1000.0))
  ;; A slow pan and the same time stamps give no glide.
  (should-not (rary-motion-velocity '((1.0 103 0) (0.95 100 0))))
  (should-not (rary-motion-velocity '((0.0 300 0) (0.0 100 0))))
  (should-not (rary-motion-velocity nil))
  ;; A very fast pan is capped.
  (let ((v (rary-motion-velocity '((1.0 10000 0) (0.95 0 0)))))
    (should (< (abs (- (car v) rary-motion-glide-max)) 1e-6))))

(ert-deftest rary-motion-test-glide-math ()
  (should (= (rary-motion-glide 1000.0 0.0) 0.0))
  ;; The glide goes on less and less, up to V * TAU.
  (let ((last 0.0))
    (dotimes (i 50)
      (let ((d (rary-motion-glide 1000.0 (* i 0.05))))
        (should (>= d last))
        (should (< d (* 1000.0 rary-motion-glide-tau)))
        (setq last d))))
  ;; The speed decays as exp(-t / TAU).
  (dolist (tm '(0.0 0.2 0.5))
    (let ((speed (/ (- (rary-motion-glide 1000.0 (+ tm 1e-6)) (rary-motion-glide 1000.0 tm)) 1e-6)))
      (should (< (abs (- speed (* 1000.0 (exp (- (/ tm rary-motion-glide-tau)))))) 0.01))))
  ;; At the stop time, the speed is the stop speed.
  (let ((end (rary-motion-glide-time 1000.0)))
    (should (< (abs (- (* 1000.0 (exp (- (/ end rary-motion-glide-tau)))) rary-motion-glide-stop))
               1e-6)))
  (should (= (rary-motion-glide-time 10.0) 0.0)))

;;; Pan glide on a board

(ert-deftest rary-motion-test-pan-glide ()
  (rary-motion-test--with-board
    ;; A fast drag of the background: 30 pixels each 10 ms.
    (rary-motion-test--drag '((100 100 1000) (130 100 1010) (160 100 1020) (190 100 1030)
                              (220 100 1040) (220 100 1040)))
    (should (= (car (rary-view)) -120.0))
    (should (assq 'view rary--anims))
    (should (rary-motion-test--clock-p))
    ;; The view glides on to the left, then stops.  No timer is left.
    (rary-motion-test--frames 0.15)
    (let ((x (car (rary-view))))
      (should (< x -130.0))
      (rary-motion-test--frames 2.0)
      (should (< (car (rary-view)) x)))
    (should-not rary--anims)
    (should-not (rary-motion-test--clock-p))
    ;; The glide is not longer than V * TAU.
    (should (> (car (rary-view)) (- -120.0 (* 3000.0 rary-motion-glide-tau))))
    ;; A press stops the glide where it is.
    (rary-set-view 0 0 1)
    (rary-motion-test--drag '((100 100 1000) (130 100 1010) (160 100 1020) (190 100 1030)
                              (220 100 1040) (220 100 1040)))
    (rary-motion-test--frames 0.05)
    (rary--input)
    (let ((x (car (rary-view))))
      (should-not rary--anims)
      (rary-motion-test--frames 0.05)
      (should (= (car (rary-view)) x)))
    ;; The pointer stopped 100 ms before the release: no glide.
    (rary-set-view 0 0 1)
    (rary-motion-test--drag '((100 100 1000) (130 100 1010) (160 100 1020) (190 100 1030)
                              (190 100 1130)))
    (should-not rary--anims)
    (should (= (car (rary-view)) -90.0))
    ;; No glide when `rary-animate' is nil.
    (let ((rary-animate nil))
      (rary-set-view 0 0 1)
      (rary-motion-test--drag '((100 100 1000) (130 100 1010) (160 100 1020) (190 100 1030)
                                (190 100 1030)))
      (should-not rary--anims)
      (should (= (car (rary-view)) -90.0)))))

;;; Wheel, keys and pinch

(defun rary-motion-test--pixel (w)
  "Return the canvas pixel (X . Y) of the world point W (X . Y)."
  (pcase-let ((`(,vx ,vy ,z) (rary-view)))
    (cons (* z rary--scale (- (car w) vx)) (* z rary--scale (- (cdr w) vy)))))

(ert-deftest rary-motion-test-background-click ()
  "A plain click on the background runs `rary-background-click-functions'; a drag does not."
  (rary-motion-test--with-board
    (let* ((calls nil)
           (rary-background-click-functions (list (lambda (x y) (push (list x y) calls)))))
      (rary-motion-test--drag '((100 100 1000) (100 100 1010)))
      (should (equal calls '((100.0 100.0))))
      (rary-motion-test--drag '((100 100 1000) (160 100 1010) (220 100 1020) (220 100 1020)))
      (should (= (length calls) 1)))))

(ert-deftest rary-motion-test-wheel-zoom ()
  (rary-motion-test--with-board
    (rary-set-view 50 20 1)
    (let ((w (rary-pixel-to-world 300 200))
          (posn (rary-motion-test--posn 300 200)))
      ;; Three fast notches: one moving target, 1.1^3.
      (dotimes (_ 3)
        (rary--input)
        (rary-wheel (list 'wheel-up posn)))
      (should (= (length rary--anims) 1))
      (should (< (abs (- (nth 2 rary--view-goal) (* 1.1 1.1 1.1))) 1e-9))
      ;; At each step of the glide, the world point stays under the pointer.
      (let ((fn (cdr (assq 'view rary--anims)))
            (t0 (float-time)))
        (dotimes (i 20)
          (funcall fn (+ t0 (* i 0.01)))
          (let ((p (rary-motion-test--pixel w)))
            (should (< (abs (- (car p) 300)) 1e-6))
            (should (< (abs (- (cdr p) 200)) 1e-6)))))
      (rary-motion-test--frames 0.3)
      (should-not rary--anims)
      (should-not (rary-motion-test--clock-p))
      (should (< (abs (- (nth 2 (rary-view)) 1.331)) 1e-9))
      ;; A notch at another pointer place keeps the new point fixed.
      (let ((w2 (rary-pixel-to-world 700 500)))
        (rary-wheel (list 'wheel-down (rary-motion-test--posn 700 500)))
        (rary-motion-test--frames 0.3)
        (let ((p (rary-motion-test--pixel w2)))
          (should (< (abs (- (car p) 700)) 1e-6))
          (should (< (abs (- (cdr p) 500)) 1e-6))))
      (should (< (abs (- (nth 2 (rary-view)) 1.21)) 1e-9))
      ;; `rary-animate' nil: the end state at once.
      (let ((rary-animate nil))
        (rary-wheel (list 'mouse-5 posn))
        (should-not rary--anims)
        (should (< (abs (- (nth 2 (rary-view)) 1.1)) 1e-9))))))

(ert-deftest rary-motion-test-wheel-pan-and-pinch ()
  (rary-motion-test--with-board
    (rary-set-view 0 0 2)
    ;; Shift and the wheel pan 80 pixels to the right with a glide.
    (rary-wheel (list 'S-wheel-down (rary-motion-test--posn 300 200)))
    (rary-motion-test--frames 0.3)
    (should (equal (rary-view) '(40.0 0.0 2.0)))
    (rary-wheel (list 'wheel-left (rary-motion-test--posn 300 200)))
    (rary-motion-test--frames 0.3)
    (should (equal (rary-view) '(0.0 0.0 2.0)))
    ;; A touchpad scroll pans by its pixel delta at once.
    (cl-letf (((symbol-function 'rary--touchpad-p) #'always))
      (rary-wheel (list 'wheel-down (rary-motion-test--posn 300 200) 1 nil '(0.0 . -12.0)))
      (should (equal (rary-view) '(0.0 6.0 2.0)))
      ;; Control and a touchpad scroll zoom.
      (rary-wheel (list 'C-wheel-up (rary-motion-test--posn 300 200) 1 nil '(0.0 . 12.0)))
      (rary-motion-test--frames 0.3)
      (should (< (abs (- (nth 2 (rary-view)) 2.2)) 1e-9)))
    ;; A pinch zooms by the scale ratio around its position.
    (rary-set-view 0 0 1)
    (let ((w (rary-pixel-to-world 400 300)))
      (rary-pinch (list 'pinch (rary-motion-test--posn 400 300) 0.0 0.0 1.0 0.0))
      (rary-pinch (list 'pinch (rary-motion-test--posn 400 300) 0.0 0.0 1.5 0.5))
      (should (< (abs (- (nth 2 (rary-view)) 1.5)) 1e-9))
      (let ((p (rary-motion-test--pixel w)))
        (should (< (abs (- (car p) 400)) 1e-6))))))

(ert-deftest rary-motion-test-zoom-commands ()
  (rary-motion-test--with-board
    (rary-add-node :id "a" :x 1000 :y 1000 :w 200 :h 100)
    (rary-add-node :id "b" :x 0 :y 0 :w 200 :h 100)
    (rary-select '("a"))
    (let ((rary-animate nil))
      ;; z frames the selection, with the zoom capped at 2.
      (rary-zoom-to-selection)
      (should (equal (rary-view) '(850.0 850.0 2.0)))
      ;; 0 goes to zoom 1 around the center of the view.
      (rary-zoom-reset)
      (should (equal (rary-view) '(600.0 650.0 1.0)))
      ;; Without a selection, z shows all nodes.
      (rary-select nil)
      (rary-zoom-to-selection)
      (should (equal (rary-view) (rary--fit-target))))
    (should (eq (keymap-lookup rary-mode-map "z") #'rary-zoom-to-selection))
    (should (eq (keymap-lookup rary-mode-map "Z") #'rary-fit-view))
    (should (eq (keymap-lookup rary-mode-map "0") #'rary-zoom-reset))
    (should (memq 'zoom-to (mapcar #'car (cl-remove-if-not #'consp (cdr (rary-context-menu '(node "a" body) 0 0))))))
    ;; The camera moves with the clock.
    (rary-select '("a"))
    (rary-zoom-to-selection)
    (should (assq 'view rary--anims))
    (rary-motion-test--frames 0.5)
    (should (equal (rary-view) '(850.0 850.0 2.0)))
    (should-not (rary-motion-test--clock-p))))

;;; Snap math

(defun rary-motion-test--gaps (index box)
  "Return the gap guides of BOX against INDEX, sorted by their start."
  (sort (cl-remove-if-not (lambda (g) (eq (car g) 'gap)) (rary-motion-guides index box))
        (lambda (a b) (< (nth 2 a) (nth 2 b)))))

(defun rary-motion-test--snap-x (boxes box &optional state)
  "Return the snapped x0 of BOX against BOXES, with a 6 unit threshold."
  (car (car (rary-motion-snap (rary-motion-index boxes) box 6.0 state))))

(ert-deftest rary-motion-test-snap-kinds ()
  (let ((b '((0 0 100 100))))
    ;; A 40 x 40 box below B: each line of it on each line of B.
    (should (= (rary-motion-test--snap-x b '(3 200 43 240)) 0.0))     ; left on left
    (should (= (rary-motion-test--snap-x b '(32 200 72 240)) 30.0))   ; center on center
    (should (= (rary-motion-test--snap-x b '(64 200 104 240)) 60.0))  ; right on right
    (should (= (rary-motion-test--snap-x b '(103 200 143 240)) 100.0)) ; left on right
    (should (= (rary-motion-test--snap-x b '(-43 200 -3 240)) -40.0)) ; right on left
    ;; Out of the threshold: no snap.
    (should (= (rary-motion-test--snap-x b '(20 200 60 240)) 20))
    ;; The y axis: a box at the right of B.
    (dolist (c '((2 . 0.0) (28 . 30.0) (63 . 60.0) (-38 . -40.0) (104 . 100.0)))
      (should (= (nth 1 (car (rary-motion-snap (rary-motion-index b)
                                               (list 200 (car c) 240 (+ (car c) 40)) 6.0 nil)))
                 (cdr c))))
    ;; The guides: a line across the two boxes, one for each shared line.
    (should (equal (rary-motion-guides (rary-motion-index b) '(0 200 40 240))
                   '((line 0 0.0 0.0 240.0))))
    (should (equal (rary-motion-guides (rary-motion-index b) '(30 200 70 240))
                   '((line 0 50.0 0.0 240.0))))
    (should (equal (rary-motion-guides (rary-motion-index b) '(200 60 240 100))
                   '((line 1 100.0 0.0 240.0))))
    ;; Two boxes on the same line: the guide crosses the two.
    (should (equal (rary-motion-guides (rary-motion-index '((0 0 100 100) (0 500 50 600)))
                                       '(0 200 40 240))
                   '((line 0 0.0 0.0 600.0))))
    (should-not (rary-motion-guides (rary-motion-index b) '(5 200 45 240)))
    ;; The top and the bottom align: no middle guide between them.
    (should (equal (rary-motion-guides (rary-motion-index b) '(300 0 340 100))
                   '((line 1 0.0 0.0 340.0) (line 1 100.0 0.0 340.0))))))

(ert-deftest rary-motion-test-snap-hysteresis ()
  (let* ((index (rary-motion-index '((0 0 40 40) (10 100 50 140))))
         (state nil)
         targets)
    ;; Lines at 0 and 10 (the left edges).  A 400 wide box moves
    ;; between them and back: no flicker between the two candidates.
    (dolist (x '(4 5 6 5 4 6 8 9 10 11 9 6 5))
      (pcase-let ((`(,box . ,st) (rary-motion-snap index (list x 300 (+ x 400) 340) 6.0 state)))
        (setq state st)
        (push (car box) targets)))
    (should (equal (nreverse targets) '(0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 10.0 10.0 10.0 10.0 10.0)))
    ;; The snap holds up to 1.5 times the threshold, then lets go.
    (let ((s (cdr (rary-motion-snap index '(3 300 403 340) 6.0 nil))))
      (should (= (car (car (rary-motion-snap index '(-8 300 392 340) 6.0 s))) 0.0))
      (should (= (car (car (rary-motion-snap index '(-10 300 390 340) 6.0 s))) -10)))))

(ert-deftest rary-motion-test-equal-spacing ()
  (let ((row (rary-motion-index '((0 0 100 50) (300 0 400 50)))))
    ;; Between two neighbors: the same gap at the two sides.
    (should (= (car (car (rary-motion-snap row '(147 0 247 50) 6.0 nil))) 150.0))
    (should (equal (rary-motion-test--gaps row '(150 0 250 50))
                   '((gap 0 100.0 150.0 25.0) (gap 0 250.0 300.0 25.0)))))
  ;; After two neighbors: the gap of the two neighbors.
  (let ((row (rary-motion-index '((0 0 100 50) (150 10 250 60)))))
    (should (= (car (car (rary-motion-snap row '(296 20 396 70) 6.0 nil))) 300.0))
    (should (equal (rary-motion-test--gaps row '(300 20 400 70))
                   '((gap 0 100.0 150.0 30.0) (gap 0 250.0 300.0 40.0))))
    ;; Before two neighbors.
    (should (= (car (car (rary-motion-snap (rary-motion-index '((150 0 250 50) (300 0 400 50)))
                                           '(-3 0 97 50) 6.0 nil)))
               0.0)))
  ;; A column: the y axis.
  (let ((col (rary-motion-index '((0 0 100 50) (0 250 100 300)))))
    (should (= (nth 1 (car (rary-motion-snap col '(0 122 100 172) 6.0 nil))) 125.0))
    (should (equal (rary-motion-test--gaps col '(0 125 100 175))
                   '((gap 1 50.0 125.0 50.0) (gap 1 175.0 250.0 50.0))))))

(ert-deftest rary-motion-test-resize-snap ()
  (let ((index (rary-motion-index '((0 0 100 100)))))
    ;; The right and the bottom edges snap; the top left stays.
    (should (equal (car (rary-motion-snap index '(0 200 97 304) 6.0 nil t)) '(0 200 100.0 304)))
    (should (equal (car (rary-motion-snap index '(200 0 260 96) 6.0 nil t)) '(200 0 260 100.0)))
    ;; The left edge does not snap in a resize.
    (should (equal (car (rary-motion-snap index '(3 200 70 280) 6.0 nil t)) '(3 200 70 280)))
    ;; Only the right and the bottom edges give guides.
    (should (equal (rary-motion-guides index '(0 200 100 300) t) '((line 0 100.0 0.0 300.0))))
    (should (equal (rary-motion-guides index '(200 0 260 100) t) '((line 1 100.0 0.0 260.0))))))

;;; Snap on a board

(ert-deftest rary-motion-test-drag-snap ()
  (rary-motion-test--with-board
    (rary-add-node :id "b" :x 0 :y 0 :w 100 :h 50)
    (rary-add-node :id "a" :x 0 :y 200 :w 100 :h 50)
    (rary--reset-undo)
    (let (decor)
      (cl-letf (((symbol-function 'rary-core-set-decor)
                 (lambda (_board items) (push items decor))))
        ;; A drag 4 pixels to the right and 30 down: the left edge snaps to B.
        (rary-motion-test--drag '((10 210) (12 220) (14 240) (14 240))))
      (should (equal (rary-motion-test--xy "a") '(0.0 230.0)))
      ;; The guide showed in the front decor in the color of the face
      ;; `rary-guide' (its light default in batch).
      (should (cl-some (lambda (items)
                         (cl-some (lambda (v) (and (equal (aref v 0) "front") (equal (aref v 1) "line")
                                                   (equal (aref (aref v 2) 0) 0.5)
                                                   (eql (aref (aref v 3) 0) #xd6336c)))
                                  items))
                       decor))
      ;; The guides fade out after the release, then the decor is the
      ;; decor of the client again.  No timer is left.
      (should rary--guides)
      (rary-motion-test--frames 0.4)
      (should-not rary--guides)
      (should-not rary--anims)
      (should-not (rary-motion-test--clock-p))
      ;; One undo step.
      (rary-undo)
      (should (equal (rary-motion-test--xy "a") '(0 200)))
      ;; Alt at the press: no snap.
      (rary-motion-test--drag '((10 210) (12 220) (14 240) (14 240)) 'M-down-mouse-1)
      (should (equal (rary-motion-test--xy "a") '(4.0 230.0)))
      (should-not rary--guides)
      (rary-undo)
      ;; `rary-snap' nil: no snap.
      (let ((rary-snap nil))
        (rary-motion-test--drag '((10 210) (14 240) (14 240)))
        (should (equal (rary-motion-test--xy "a") '(4.0 230.0))))
      (rary-undo)
      ;; `rary-animate' nil: the end state at once, no animation.
      (let ((rary-animate nil))
        (rary-motion-test--drag '((10 210) (12 220) (14 240) (14 240)))
        (should (equal (rary-motion-test--xy "a") '(0.0 230.0)))
        (should-not rary--anims)
        (should-not rary--guides))
      (rary-undo)
      ;; A grid: the top left of the node under the pointer.
      (let ((rary-snap-grid 24))
        (rary-motion-test--drag '((10 210) (30 215) (40 220) (40 220)))
        (should (equal (rary-motion-test--xy "a") '(24.0 216.0)))))))

(ert-deftest rary-motion-test-settle ()
  (rary-motion-test--with-board
    (rary-add-node :id "b" :x 0 :y 0 :w 100 :h 50)
    (rary-add-node :id "a" :x 0 :y 200 :w 100 :h 50)
    (let (moves)
      (cl-letf (((symbol-function 'rary-core-move-node)
                 (lambda (_board id x y) (push (list id x y) moves))))
        ;; A drag that snaps at the release: the model is at the snap at
        ;; once, the module shows the rest of the way.
        (rary-motion-test--drag '((10 210) (14 240) (14 240)))
        (should (equal (rary-motion-test--xy "a") '(0.0 230.0)))
        (should (assq 'settle rary--anims))
        (rary-motion-test--frames 0.3))
      (should-not rary--anims)
      (should (equal (car moves) '("a" 0.0 230.0)))
      ;; After the release, the module shows the node where it was,
      ;; then moves it to the snap with no jump back.
      (let ((xs (cdr (member 0.0 (mapcar #'cadr (reverse moves))))))
        (should (> (car xs) 3.0))
        (should (cl-every #'>= xs (cdr xs)))))))

(ert-deftest rary-motion-test-resize-drag ()
  (rary-motion-test--with-board
    (rary-add-node :id "b" :x 0 :y 0 :w 100 :h 50)
    (rary-add-node :id "a" :x 0 :y 200 :w 96 :h 40)
    (rary-select '("a"))
    (cl-letf (((symbol-function 'rary-hit) (lambda (&rest _) '(node "a" resize))))
      (rary-motion-test--drag '((96 240) (98 245) (99 248) (99 248))))
    ;; The right edge snaps to the right edge of B.
    (should (= (rary-node-w (rary-node "a")) 100.0))
    (should (= (rary-node-h (rary-node "a")) 48))
    (should (cl-some (lambda (e) (equal (car e) '(line 0 100.0))) rary--guides))))

(ert-deftest rary-motion-test-fit-target ()
  (rary-motion-test--with-board
    (rary-add-node :id "a" :x 0 :y 0 :w 100 :h 100)
    ;; One small card: the zoom stops at MAX-ZOOM, and the view does not change.
    (should (equal (rary-fit-target 0 1.25) '(-350.0 -270.0 1.25)))
    (should (equal (rary-view) '(0.0 0.0 1.0)))
    (should (equal (nth 2 (rary-fit-target)) 4.0))
    (should (equal (rary-fit-target 40 nil [0 0 1000 800]) (rary--fit-target 40 nil [0 0 1000 800])))
    (let ((rary-animate nil))
      (rary-fit-view 1.5)
      (should (equal (nth 2 (rary-view)) 1.5)))))

(provide 'rary-motion-test)
;;; rary-motion-test.el ends here
