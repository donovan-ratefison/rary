;;; canvas-graph.el --- Spike: a card graph drawn by a Rust module into a canvas image  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "32"))

;;; Commentary:

;; Emacs 32 only.  The scene and the interactions are in Elisp.  The
;; dynamic module `canvas-graph-core' keeps a copy of the scene and
;; draws the pixels into a canvas image.
;;
;; Entry points: `canvas-graph-demo' and `canvas-graph-bench'.

;;; Code:

(require 'canvas-graph-core)

(defvar canvas-graph-bench-output "bench-emacs.txt"
  "File for the results of `canvas-graph-bench'.
A relative name is relative to `default-directory' when the bench starts.")

(defvar canvas-graph-bench-exit nil
  "When non-nil, `canvas-graph-bench' kills Emacs at the end.")

(defvar-local canvas-graph--nodes nil "Vector of nodes [X Y W H TITLE BODY COLOR SELECTED].")
(defvar-local canvas-graph--edges nil "Vector of edges [FROM TO].")
(defvar-local canvas-graph--view-x 0.0 "World x at the left edge of the canvas.")
(defvar-local canvas-graph--view-y 0.0 "World y at the top edge of the canvas.")
(defvar-local canvas-graph--zoom 1.0 "Pixels per world unit.")
(defvar-local canvas-graph--canvas nil "Canvas image spec.  The same list for the life of the buffer.")
(defvar-local canvas-graph--selected nil "Index of the selected node, or nil.")

;;; Demo scene (same rules as examples/bench.rs)

(defconst canvas-graph--words
  ["graph" "node" "edge" "canvas" "emacs" "module" "pixel" "frame" "render" "layout"
   "text" "card" "board" "zoom" "pan" "drag" "scene" "buffer" "cairo" "pango" "list"
   "vector" "window" "point"])

(defconst canvas-graph--colors [#xdbeafe #xdcfce7 #xfef3c7 #xfce7f3 #xede9fe #xffedd5])

;; Middle of the demo grid: nodes cover x 0..6460, y 0..2960.
(defconst canvas-graph--center-x 3230.0)
(defconst canvas-graph--center-y 1480.0)

(defun canvas-graph--demo-scene ()
  "Return (NODES . EDGES) for the demo scene of 500 cards."
  (let ((nodes (make-vector 500 nil))
        edges)
    (dotimes (n 500)
      (aset nodes n
            (vector (* (% n 25) 260) (* (/ n 25) 150) 220 110
                    (format "Card %d" n)
                    (mapconcat (lambda (i)
                                 (aref canvas-graph--words
                                       (% (+ (* n 13) (* i 7)) (length canvas-graph--words))))
                               (number-sequence 0 (+ 14 (% (* n 7) 26)))
                               " ")
                    (aref canvas-graph--colors (% n 6))
                    nil)))
    (dotimes (n 499)
      (push (vector n (1+ n)) edges))
    (dotimes (n 475)
      (when (zerop (% n 3))
        (push (vector n (+ n 25)) edges)))
    (cons nodes (vconcat (nreverse edges)))))

(defun canvas-graph--ramp (i n)
  "Zoom at frame I of N: smooth ramp from 0.15 to 2.0 and back."
  (let* ((s (/ (* 2.0 i) (1- n)))
         (u (if (<= s 1) s (- 2 s))))
    (* 0.15 (expt (/ 2.0 0.15) (/ (- 1 (cos (* float-pi u))) 2)))))

;;; Drawing

(defun canvas-graph--width ()
  "Return the canvas width in pixels."
  (plist-get (cdr canvas-graph--canvas) :data-width))

(defun canvas-graph--height ()
  "Return the canvas height in pixels."
  (plist-get (cdr canvas-graph--canvas) :data-height))

(defun canvas-graph--render ()
  "Draw the scene into the canvas and refresh it.  Return the module draw time in ms."
  (prog1 (canvas-graph-core-render canvas-graph--canvas
                                   (canvas-graph--width) (canvas-graph--height)
                                   canvas-graph--view-x canvas-graph--view-y canvas-graph--zoom)
    (canvas-refresh canvas-graph--canvas)))

(defun canvas-graph--fit (window)
  "Resize the canvas to the body of WINDOW and draw again when the size changed."
  (with-current-buffer (window-buffer window)
    (let ((w (window-body-width window t))
          (h (window-body-height window t))
          (plist (cdr canvas-graph--canvas)))
      (when (and (> w 0) (> h 0)
                 (not (and (eql w (canvas-graph--width)) (eql h (canvas-graph--height)))))
        ;; The keys exist, so `plist-put' changes the spec in place.
        (plist-put plist :data-width w)
        (plist-put plist :data-height h)
        (canvas-graph--render)))))

;;; Scene changes

(defun canvas-graph--node-at (px py)
  "Return the index of the top node at pixel PX, PY, or nil."
  (let ((wx (+ canvas-graph--view-x (/ px canvas-graph--zoom)))
        (wy (+ canvas-graph--view-y (/ py canvas-graph--zoom)))
        (i (1- (length canvas-graph--nodes)))
        found)
    (while (and (not found) (>= i 0))
      (let ((n (aref canvas-graph--nodes i)))
        (when (and (<= (aref n 0) wx (+ (aref n 0) (aref n 2)))
                   (<= (aref n 1) wy (+ (aref n 1) (aref n 3))))
          (setq found i)))
      (setq i (1- i)))
    found))

(defun canvas-graph--select (index)
  "Select only node INDEX.  Nil clears the selection."
  (when canvas-graph--selected
    (aset (aref canvas-graph--nodes canvas-graph--selected) 7 nil))
  (when index
    (aset (aref canvas-graph--nodes index) 7 t))
  (setq canvas-graph--selected index)
  (canvas-graph-core-select index))

(defun canvas-graph--move-node (index x y)
  "Move node INDEX to world X, Y."
  (let ((n (aref canvas-graph--nodes index)))
    (aset n 0 x)
    (aset n 1 y)
    (canvas-graph-core-move-node index x y)))

(defun canvas-graph--zoom-at (factor px py)
  "Multiply the zoom by FACTOR.  The world point at pixel PX, PY stays at that pixel."
  (let* ((z canvas-graph--zoom)
         (nz (min 4.0 (max 0.1 (* z factor))))
         (wx (+ canvas-graph--view-x (/ px z)))
         (wy (+ canvas-graph--view-y (/ py z))))
    (setq canvas-graph--zoom nz
          canvas-graph--view-x (- wx (/ px nz))
          canvas-graph--view-y (- wy (/ py nz)))
    (canvas-graph--render)))

;;; Commands

(defun canvas-graph--event-xy (event)
  "Return the pixel position (X . Y) of EVENT in the canvas."
  (let ((posn (event-start event)))
    ;; Outside the image (during a drag), use the window position.
    ;; The image is at the top left of the text area.
    (if (posn-image posn) (posn-object-x-y posn) (posn-x-y posn))))

(defun canvas-graph-mouse-down (event)
  "Select and drag the node under EVENT, or pan the view when there is no node."
  (interactive "e")
  (select-window (posn-window (event-start event)))
  (let* ((start (canvas-graph--event-xy event))
         (i (canvas-graph--node-at (car start) (cdr start)))
         (node (and i (aref canvas-graph--nodes i)))
         (nx (and node (aref node 0)))
         (ny (and node (aref node 1)))
         (vx canvas-graph--view-x)
         (vy canvas-graph--view-y)
         (z (float canvas-graph--zoom))
         ;; Without this, Emacs sends no movement events while the
         ;; pointer stays on the same glyph (the whole canvas).
         (mouse-fine-grained-tracking t)
         ev)
    (canvas-graph--select i)
    (canvas-graph--render)
    (track-mouse
      (while (mouse-movement-p (setq ev (read-event)))
        (let* ((xy (canvas-graph--event-xy ev))
               (dx (/ (- (car xy) (car start)) z))
               (dy (/ (- (cdr xy) (cdr start)) z)))
          (if node
              (canvas-graph--move-node i (+ nx dx) (+ ny dy))
            (setq canvas-graph--view-x (- vx dx)
                  canvas-graph--view-y (- vy dy)))
          (canvas-graph--render)
          (redisplay))))))

(defun canvas-graph-zoom-in-at-mouse (event)
  "Zoom in around the pointer position of EVENT."
  (interactive "e")
  (let ((xy (canvas-graph--event-xy event)))
    (canvas-graph--zoom-at 1.1 (car xy) (cdr xy))))

(defun canvas-graph-zoom-out-at-mouse (event)
  "Zoom out around the pointer position of EVENT."
  (interactive "e")
  (let ((xy (canvas-graph--event-xy event)))
    (canvas-graph--zoom-at (/ 1 1.1) (car xy) (cdr xy))))

(defun canvas-graph-zoom-in ()
  "Zoom in around the center of the canvas."
  (interactive)
  (canvas-graph--zoom-at 1.1 (/ (canvas-graph--width) 2.0) (/ (canvas-graph--height) 2.0)))

(defun canvas-graph-zoom-out ()
  "Zoom out around the center of the canvas."
  (interactive)
  (canvas-graph--zoom-at (/ 1 1.1) (/ (canvas-graph--width) 2.0) (/ (canvas-graph--height) 2.0)))

(defun canvas-graph--pan (dx dy)
  "Move the view by DX, DY pixels and draw."
  (setq canvas-graph--view-x (+ canvas-graph--view-x (/ dx canvas-graph--zoom))
        canvas-graph--view-y (+ canvas-graph--view-y (/ dy canvas-graph--zoom)))
  (canvas-graph--render))

(defun canvas-graph-pan-left () "Pan the view left." (interactive) (canvas-graph--pan -60.0 0))
(defun canvas-graph-pan-right () "Pan the view right." (interactive) (canvas-graph--pan 60.0 0))
(defun canvas-graph-pan-up () "Pan the view up." (interactive) (canvas-graph--pan 0 -60.0))
(defun canvas-graph-pan-down () "Pan the view down." (interactive) (canvas-graph--pan 0 60.0))

(defun canvas-graph-reset-view ()
  "Show the world origin at zoom 1."
  (interactive)
  (setq canvas-graph--view-x 0.0 canvas-graph--view-y 0.0 canvas-graph--zoom 1.0)
  (canvas-graph--render))

(defvar-keymap canvas-graph-mode-map
  "<down-mouse-1>" #'canvas-graph-mouse-down
  "<wheel-up>" #'canvas-graph-zoom-in-at-mouse
  "<wheel-down>" #'canvas-graph-zoom-out-at-mouse
  "<mouse-4>" #'canvas-graph-zoom-in-at-mouse
  "<mouse-5>" #'canvas-graph-zoom-out-at-mouse
  "<left>" #'canvas-graph-pan-left
  "<right>" #'canvas-graph-pan-right
  "<up>" #'canvas-graph-pan-up
  "<down>" #'canvas-graph-pan-down
  "+" #'canvas-graph-zoom-in
  "=" #'canvas-graph-zoom-in
  "-" #'canvas-graph-zoom-out
  "0" #'canvas-graph-reset-view
  "q" #'bury-buffer)

(define-derived-mode canvas-graph-mode special-mode "Canvas-Graph"
  "Major mode for the canvas graph spike."
  (setq-local cursor-type nil
              truncate-lines t
              left-fringe-width 0
              right-fringe-width 0)
  (add-hook 'window-size-change-functions #'canvas-graph--fit nil t))

;;;###autoload
(defun canvas-graph-demo ()
  "Show 500 cards with edges in the buffer *canvas-graph*."
  (interactive)
  (let ((buf (get-buffer-create "*canvas-graph*")))
    (with-current-buffer buf
      (canvas-graph-mode)
      (let ((scene (canvas-graph--demo-scene)))
        (setq canvas-graph--nodes (car scene)
              canvas-graph--edges (cdr scene)))
      (canvas-graph-core-set-nodes canvas-graph--nodes)
      (canvas-graph-core-set-edges canvas-graph--edges)
      (setq canvas-graph--canvas
            (list 'image :type 'canvas :id 'canvas-graph :data-width 1 :data-height 1))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize " " 'display canvas-graph--canvas))
        (goto-char (point-min))))
    ;; The mode sets the fringe widths before the window shows the buffer.
    (switch-to-buffer buf)
    (canvas-graph--fit (selected-window))))

;;; Bench

(defun canvas-graph--bench-case (name step)
  "Draw 300 frames.  Call STEP with the frame index before each frame.
Return a result line for case NAME."
  (let ((draw 0.0)
        (start (float-time)))
    (dotimes (i 300)
      (funcall step i)
      (setq draw (+ draw (canvas-graph--render)))
      (redisplay t))
    (let* ((total (- (float-time) start))
           (draw-ms (/ draw 300)))
      (format "case=%s fps=%.1f draw_ms=%.2f other_ms=%.2f width=%d height=%d"
              name (/ 300 total) draw-ms (- (/ (* total 1000) 300) draw-ms)
              (canvas-graph--width) (canvas-graph--height)))))

;;;###autoload
(defun canvas-graph-bench ()
  "Measure frame times for pan, zoom and drag, 300 frames each.
Write the results to `canvas-graph-bench-output' and show them.
When `canvas-graph-bench-exit' is non-nil, kill Emacs at the end."
  (interactive)
  (let ((out (expand-file-name canvas-graph-bench-output))
        (n 0))
    ;; From the command line, the frame can be not visible yet.
    (while (and (not (eq (frame-visible-p (selected-frame)) t)) (< n 100))
      (sit-for 0.05)
      (setq n (1+ n)))
    (unless (eq major-mode 'canvas-graph-mode)
      (canvas-graph-demo))
    (canvas-graph--render)
    (redisplay t)
    (let* ((x0 (aref (aref canvas-graph--nodes 0) 0))
           (y0 (aref (aref canvas-graph--nodes 0) 1))
           (w (canvas-graph--width))
           (h (canvas-graph--height))
           (lines
            (list
             (format "emacs-version=%s window-system=%s" emacs-version window-system)
             (canvas-graph--bench-case
              "pan" (lambda (i)
                      (setq canvas-graph--zoom 1.0
                            canvas-graph--view-x (* 8.0 i)
                            canvas-graph--view-y 0.0)))
             (canvas-graph--bench-case
              "zoom" (lambda (i)
                       (let ((z (canvas-graph--ramp i 300)))
                         (setq canvas-graph--zoom z
                               canvas-graph--view-x (- canvas-graph--center-x (/ w 2.0 z))
                               canvas-graph--view-y (- canvas-graph--center-y (/ h 2.0 z))))))
             (canvas-graph--bench-case
              "drag" (lambda (i)
                       (setq canvas-graph--zoom 1.0
                             canvas-graph--view-x 0.0
                             canvas-graph--view-y 0.0)
                       (canvas-graph--move-node 0 (+ x0 (* 2.0 (1+ i))) y0))))))
      (canvas-graph--move-node 0 x0 y0)
      (canvas-graph-reset-view)
      (with-temp-file out
        (insert (mapconcat #'identity lines "\n") "\n"))
      (dolist (line lines)
        (message "%s" line))))
  (when canvas-graph-bench-exit
    (kill-emacs 0)))

(provide 'canvas-graph)
;;; canvas-graph.el ends here
