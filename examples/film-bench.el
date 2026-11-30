;;; film-bench.el --- Frame rate of the film cases  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `make bench-film' loads this file in a graphic Emacs and runs
;; `rary-film-bench'.  It measures the three slow cases of the film:
;;
;; - zoom: the camera goes from a readable zoom on a card to the zoom
;;   that fits the settled call graph of the film, and back.
;; - layout: `rary-layout' on 150 nodes and 259 edges.
;; - zoom-dark: the zoom case in the theme `modus-vivendi'.
;;
;; Each case runs twice.  The "max" run draws the frames in a loop as
;; fast as possible: it gives the frames per second that the machine
;; can draw, and the mean cost of each part of a frame (module draw,
;; `canvas-refresh', `redisplay', Elisp work).  The "clock" run uses
;; the animation clock of rary.el, as in the film: it gives the frames
;; per second that a user sees (at most 60) and the count of renders.

;;; Code:

(require 'rary)
(require 'rary-showcase)

(defvar rary-film-bench-output "bench-film.txt"
  "File for the results of `rary-film-bench'.")

(defvar rary-film-bench--renders 0 "Count of module renders.")

(defvar rary-film-bench--times nil "Start times of the module renders, the last first.")

(defun rary-film-bench--count (&rest _)
  "Count one module render.
This is an advice on `rary-core-render' and `rary-core-render-partial'."
  (push (float-time) rary-film-bench--times)
  (setq rary-film-bench--renders (1+ rary-film-bench--renders)))

(defun rary-film-bench--board (graph)
  "Fill the current board with the nodes and the edges of GRAPH.
GRAPH is a value of `rary-showcase-graph'.  The nodes look like the
nodes of the film and start on a loose grid.  Return the node IDs."
  (let ((k 0) ids)
    (pcase-dolist (`(,name ,file ,doc ,_) (car graph))
      (let ((id (symbol-name name)))
        (rary-add-node :id id :x (* 340 (% k 15)) :y (* 150 (/ k 15)) :w 260
                       :title id
                       :text (car (split-string (or doc "") "\n"))
                       :color (alist-get (alist-get file rary-showcase--colors nil nil #'equal)
                                         rary-colors nil nil #'equal))
        (rary-node-fit-height id)
        (push id ids)
        (setq k (1+ k))))
    (pcase-dolist (`(,a . ,b) (cdr graph))
      (let ((a (symbol-name a)) (b (symbol-name b)))
        (when (and (rary-node a) (rary-node b) (not (rary--edge-between a b)))
          (rary-add-edge a b))))
    (nreverse ids)))

(defun rary-film-bench--graph-150 ()
  "Return a graph of 150 nodes and 259 edges made from the film graph."
  (let* ((g (rary-showcase-graph (rary-showcase--sources) 400))
         (nodes (take 150 (car g)))
         (names (mapcar #'car nodes))
         (edges (cl-remove-if-not (lambda (e) (and (memq (car e) names) (memq (cdr e) names)))
                                  (cdr g)))
         (v (vconcat names))
         (i 0))
    (setq edges (delete-dups edges))
    ;; More edges between near nodes of the list, until 259.
    (while (< (length edges) 259)
      (let ((e (cons (aref v (% i 150)) (aref v (% (+ i 1 (% (* i 7) 13)) 150)))))
        (unless (or (eq (car e) (cdr e)) (member e edges) (member (cons (cdr e) (car e)) edges))
          (setq edges (append edges (list e)))))
      (setq i (1+ i)))
    (cons nodes edges)))

(defun rary-film-bench--frame (step)
  "Call STEP, then draw one frame.  Return (ELISP DRAW REFRESH REDISPLAY) in ms."
  (let* ((t0 (float-time))
         (_ (funcall step))
         (t1 (float-time))
         (draw (progn (setq rary--dirty nil)
                      (rary-core-render rary--board rary--canvas (rary--width) (rary--height)
                                        rary--view-x rary--view-y (* rary--zoom rary--scale))))
         (t2 (float-time))
         (_ (canvas-refresh rary--canvas))
         (t3 (float-time))
         (_ (redisplay t))
         (t4 (float-time)))
    (ignore draw)
    (mapcar (lambda (d) (* 1000 d)) (list (- t1 t0) (- t2 t1) (- t3 t2) (- t4 t3)))))

(defun rary-film-bench--max (name n step)
  "Draw N frames as fast as possible.  Call STEP with I before frame I.
Return a result line for case NAME."
  (let ((sum (list 0.0 0.0 0.0 0.0))
        (start (float-time)))
    (dotimes (i n)
      (setq sum (cl-mapcar #'+ sum (rary-film-bench--frame (lambda () (funcall step i))))))
    (let ((total (- (float-time) start)))
      (apply #'format "%-10s max   fps=%5.1f elisp=%5.2f draw=%5.2f refresh=%5.2f redisplay=%5.2f ms"
             name (/ n total) (mapcar (lambda (s) (/ s n)) sum)))))

(defun rary-film-bench--clock (name start-fn key)
  "Run the animation that START-FN starts with the clock of rary.el.
KEY is the key of the animation.  Return a result line for case NAME
with the frames per second of the clock and the count of renders."
  (setq rary-film-bench--renders 0 rary-film-bench--times nil)
  (let ((start (float-time)) (ticks 0) (gc gc-elapsed) (gcs gcs-done))
    (advice-add 'rary-core-render :before #'rary-film-bench--count)
    (advice-add 'rary-core-render-partial :before #'rary-film-bench--count)
    (unwind-protect
        (progn
          (funcall start-fn)
          (while (assoc key rary--anims)
            (sit-for 0.001)
            (setq ticks (1+ ticks))))
      (advice-remove 'rary-core-render #'rary-film-bench--count)
      (advice-remove 'rary-core-render-partial #'rary-film-bench--count))
    (let* ((total (- (float-time) start))
           (times (reverse rary-film-bench--times))
           ;; Gaps between two renders in time order, in ms.
           (order (cl-mapcar (lambda (a b) (* 1000 (- b a))) times (cdr times)))
           (gaps (sort (copy-sequence order) #'<))
           (n (length gaps))
           (worst (car (last gaps))))
      (format "%-10s clock fps=%5.1f renders=%d seconds=%.2f gap median=%.1f p90=%.1f max=%.1f ms (gap %d) gc=%d %.0f ms"
              name (/ rary-film-bench--renders total) rary-film-bench--renders total
              (nth (/ n 2) gaps) (nth (/ (* n 9) 10) gaps) worst
              (1+ (cl-position worst order))
              (- gcs-done gcs) (* 1000 (- gc-elapsed gc))))))

(defun rary-film-bench--zoom-cases (name)
  "Measure the zoom case of the film board in the current buffer.
NAME is the case name.  Return a list of result lines."
  (pcase-let* ((`(,fx ,fy ,fz) (rary--fit-target 60))
               (n (rary-node (rary-node-id (nth 40 (rary-nodes)))))
               (rz 1.15)
               (s (* rz rary--scale))
               (rx (- (+ (rary-node-x n) (/ (rary-node-w n) 2.0)) (/ (rary--width) 2.0 s)))
               (ry (- (+ (rary-node-y n) (/ (rary-node-h n) 2.0)) (/ (rary--height) 2.0 s)))
               (frames 240))
    (rary-set-view rx ry rz)
    (rary-redraw)
    (redisplay t)
    ;; The clock run first: after the forced redisplays of the max run, the
    ;; first frames of a clock run wait about 0.2 s.
    (list
     (rary-film-bench--clock
      name (lambda ()
             (rary-set-view rx ry rz)
             (rary-animate-view fx fy fz 1.5)
             ;; The way back starts when the way out ends.
             (let ((back nil))
               (rary-run-animation
                'film-bench
                (lambda (now)
                  (cond ((null now) nil)
                        ((assoc 'view rary--anims) t)
                        (back nil)
                        (t (setq back t) (rary-animate-view rx ry rz 1.5) t))))))
      'film-bench)
     (rary-film-bench--max
      name frames
      (lambda (i)
        ;; Ease from the readable view to the fit view and back.
        (let* ((u (rary--ease (let ((v (/ (* 2.0 i) (1- frames)))) (if (<= v 1) v (- 2 v)))))
               (z (* rz (expt (/ fz rz) u)))
               (sz (* z rary--scale))
               (cx (+ (* (- 1 u) (+ rx (/ (rary--width) 2.0 s)))
                      (* u (+ fx (/ (rary--width) 2.0 (* fz rary--scale))))))
               (cy (+ (* (- 1 u) (+ ry (/ (rary--height) 2.0 s)))
                      (* u (+ fy (/ (rary--height) 2.0 (* fz rary--scale)))))))
          (rary--put-view (- cx (/ (rary--width) 2.0 sz)) (- cy (/ (rary--height) 2.0 sz)) z)))))))

(defun rary-film-bench--layout-cases (&optional dump)
  "Measure `rary-layout' on 150 nodes and 259 edges.  Return result lines.
With DUMP (a file name prefix), write the board before the layout to
DUMP-start.tsv and the positions at each step to DUMP-trace.txt."
  (let ((graph (rary-film-bench--graph-150))
        lines)
    (rary-clear)
    (rary-film-bench--board graph)
    (apply #'rary-set-view (rary--fit-target 60))
    (rary-redraw)
    (redisplay t)
    (push (format "layout     nodes=%d edges=%d" (length (rary-nodes)) (length (rary-edges))) lines)
    (when dump
      (rary-film-bench--dump (concat dump "-start.tsv")))
    (let ((positions (mapcar (lambda (n) (list (rary-node-id n) (rary-node-x n) (rary-node-y n)))
                             (rary-nodes))))
      ;; The clock run first (see `rary-film-bench--zoom-cases').
      (push (rary-film-bench--clock "layout" #'rary-layout 'layout) lines)
      ;; Back to the start positions.
      (let ((rary-inhibit-undo t))
        (pcase-dolist (`(,id ,x ,y) positions)
          (rary-move-node id x y)))
      ;; Max: the layout steps in a loop.  The step is the Elisp part of the frame.
      (rary-layout)
      (let ((fn (cdr (assoc 'layout rary--anims))))
        (setq rary--anims nil)
        (when rary--anim-timer
          (cancel-timer rary--anim-timer)
          (setq rary--anim-timer nil))
        (let (trace)
          (push (rary-film-bench--max
                 "layout" rary--layout-steps
                 (lambda (_)
                   (funcall fn (float-time))
                   (when dump
                     (push (mapconcat (lambda (n) (format "%d %d" (rary-node-x n) (rary-node-y n)))
                                      (rary-nodes) " ")
                           trace))))
                lines)
          ;; One line for each step: X Y of each node, in the order of DUMP-start.tsv.
          (when dump
            (with-temp-file (concat dump "-trace.txt")
              (insert (mapconcat #'identity (nreverse trace) "\n") "\n"))))))
    (nreverse lines)))

(defun rary-film-bench--dump (file)
  "Write the nodes and the edges of the current board to FILE.
Each line is a node: N, ID, X, Y, W, H, COLOR, TITLE, MARKUP, or an
edge: E, FROM, TO.  The fields are separated by tabs.  The Rust
benchmark `examples/bench.rs' reads this file."
  (let ((lines
         (append
          (mapcar (lambda (n)
                    (pcase-let ((`[,id ,x ,y ,w ,h ,title ,markup ,_ ,color] (rary--node-vector n)))
                      (format "N\t%s\t%s\t%s\t%s\t%s\t%d\t%s\t%s" id x y w h (or color -1) title
                              (replace-regexp-in-string "[\t\n]" " " markup))))
                  (rary-nodes))
          (mapcar (lambda (e) (format "E\t%s\t%s" (rary-edge-from e) (rary-edge-to e)))
                  (rary-edges)))))
    (with-temp-file file
      (insert (mapconcat #'identity lines "\n") "\n"))))

(defun rary-film-bench (&optional dump)
  "Measure the frame rate of the film cases and write `rary-film-bench-output'.
With DUMP (a file name prefix), also write the settled film board to
DUMP-film.tsv and the layout board to DUMP-start.tsv and
DUMP-trace.txt.
Run it in a graphic frame of the size to measure."
  (interactive)
  (let ((buf (rary-board-create "*rary film bench*"))
        (themes custom-enabled-themes)
        lines)
    (switch-to-buffer buf)
    (delete-other-windows)
    (rary--fit (selected-window))
    (push (format "size=%dx%d emacs=%s load=%s" (rary--width) (rary--height) emacs-version
                  (mapconcat (lambda (l) (format "%.2f" l)) (load-average t) " "))
          lines)
    ;; The settled film graph: the layout runs to its end at once.
    (let ((rary-animate nil))
      (rary-film-bench--board (rary-showcase-graph (rary-showcase--sources)))
      (rary-layout))
    (push (format "zoom       nodes=%d edges=%d" (length (rary-nodes)) (length (rary-edges))) lines)
    (when dump
      (rary-film-bench--dump (concat dump "-film.tsv")))
    (setq lines (append (reverse (rary-film-bench--zoom-cases "zoom")) lines))
    (mapc #'disable-theme custom-enabled-themes)
    (load-theme 'modus-vivendi t)
    (setq lines (append (reverse (rary-film-bench--zoom-cases "zoom-dark")) lines))
    (mapc #'disable-theme custom-enabled-themes)
    (mapc #'enable-theme (reverse themes))
    (setq lines (append (reverse (rary-film-bench--layout-cases dump)) lines))
    (setq lines (nreverse lines))
    (let ((out (expand-file-name rary-film-bench-output)))
      (with-temp-file out
        (insert (mapconcat #'identity lines "\n") "\n")))
    (dolist (l lines)
      (message "%s" l))
    (kill-buffer buf)))

(provide 'film-bench)
;;; film-bench.el ends here
