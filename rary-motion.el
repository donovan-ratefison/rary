;;; rary-motion.el --- Glide and snap math for rary boards  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Pure functions with no board state, for `rary-mouse-down' and the
;; view commands of rary.el:
;;
;; - the speed of a pan from the last pointer samples and the glide
;;   after the release (an exponential decay);
;; - the snap of a dragged or resized box to the edges and the centers
;;   of other boxes and to equal gaps, and the guides that show it.
;;
;; The snap works in fixnums of 1/16 world unit: float math in Elisp
;; makes a new object for each value, and a drag event must make
;; almost no garbage.

;;; Code:

(require 'cl-lib)

;;; Glide

(defconst rary-motion-glide-tau 0.35
  "Time constant of the pan glide in seconds.
The speed falls to 37 % of its value in this time.")

(defconst rary-motion-glide-stop 20.0
  "Speed in pixels per second under which a glide stops.")

(defconst rary-motion-glide-start 150.0
  "Minimum release speed in pixels per second for a glide.")

(defconst rary-motion-glide-max 6000.0
  "Maximum glide speed in pixels per second.")

(defconst rary-motion-sample-window 0.07
  "Seconds of pointer samples before the release that give the speed.")

(defun rary-motion-velocity (samples)
  "Return the release speed (VX . VY) in pixels per second, or nil.
SAMPLES is a list of (TIME X Y), the newest first: the first sample
is the release.  TIME is in seconds.  The speed is the motion from the
oldest sample of the last `rary-motion-sample-window' seconds to the
release.  When the pointer stopped before that window, only the
release is in it and the value is nil.  The value is also nil when the
speed is less than `rary-motion-glide-start'.  The speed is at most
`rary-motion-glide-max'."
  (when-let* ((new (car samples)))
    (let ((old new))
      (dolist (s (cdr samples))
        (when (>= (car s) (- (car new) rary-motion-sample-window))
          (setq old s)))
      (let ((dt (- (car new) (car old))))
        (when (> dt 0.008)
          (let* ((vx (/ (- (nth 1 new) (nth 1 old)) dt))
                 (vy (/ (- (nth 2 new) (nth 2 old)) dt))
                 (speed (sqrt (+ (* vx vx) (* vy vy))))
                 (k (min 1.0 (/ rary-motion-glide-max (max speed 1e-9)))))
            (when (>= speed rary-motion-glide-start)
              (cons (* k vx) (* k vy)))))))))

(defun rary-motion-glide (v elapsed)
  "Return the glide distance after ELAPSED seconds at the start speed V.
The speed decays as exp(-t / `rary-motion-glide-tau'), so the
distance is V * TAU * (1 - exp(-ELAPSED / TAU))."
  (* v rary-motion-glide-tau (- 1.0 (exp (- (/ elapsed rary-motion-glide-tau))))))

(defun rary-motion-glide-time (speed)
  "Return the seconds until a glide at SPEED falls under the stop speed.
SPEED is in pixels per second.  The value is 0.0 for a slow SPEED."
  (if (> speed rary-motion-glide-stop)
      (* rary-motion-glide-tau (log (/ speed rary-motion-glide-stop)))
    0.0))

;;; Snap

(defsubst rary-motion--fix (v)
  "Return the world value V in fixnums of 1/16 world unit."
  (round (* 16 v)))

(defsubst rary-motion--world (f)
  "Return the fixnum F of 1/16 world unit as a world value."
  (/ f 16.0))

(defun rary-motion--lines (boxes axis)
  "Return the sorted vector of (VALUE . BOX) of the lines of BOXES on AXIS.
BOXES is a vector of fixnum boxes [X0 Y0 X1 Y1].  AXIS 0 gives the
left, center and right lines, AXIS 1 the top, middle and bottom lines.
BOX is the index of the box."
  (let (lines)
    (dotimes (i (length boxes))
      (let* ((b (aref boxes i))
             (lo (aref b axis))
             (hi (aref b (+ axis 2))))
        (push (cons lo i) lines)
        (push (cons (/ (+ lo hi) 2) i) lines)
        (push (cons hi i) lines)))
    (vconcat (sort lines (lambda (a b) (< (car a) (car b)))))))

(defun rary-motion-index (boxes)
  "Return a snap index of BOXES, a list of world boxes (X0 Y0 X1 Y1).
Make it once at the start of a drag: `rary-motion-snap' and
`rary-motion-guides' search it at each event."
  (let ((fixed (vconcat (mapcar (lambda (b) (vconcat (mapcar #'rary-motion--fix b))) boxes))))
    (vector fixed (rary-motion--lines fixed 0) (rary-motion--lines fixed 1))))

(defun rary-motion--nearest (lines q)
  "Return the index in the sorted vector LINES of the value nearest to Q.
Return nil when LINES is empty."
  (let ((lo 0) (hi (length lines)))
    (unless (zerop hi)
      ;; LO: the first value that is not less than Q.
      (while (< lo hi)
        (let ((mid (/ (+ lo hi) 2)))
          (if (< (car (aref lines mid)) q) (setq lo (1+ mid)) (setq hi mid))))
      (cond ((= lo (length lines)) (1- lo))
            ((zerop lo) 0)
            ((< (- q (car (aref lines (1- lo)))) (- (car (aref lines lo)) q)) (1- lo))
            (t lo)))))

(defun rary-motion--row (boxes axis olo ohi)
  "Return the boxes of BOXES that overlap OLO..OHI on the other axis than AXIS."
  (let ((o (- 1 axis)) row)
    (dotimes (i (length boxes))
      (let ((b (aref boxes i)))
        (when (and (< (aref b o) ohi) (> (aref b (+ o 2)) olo))
          (push b row))))
    row))

(defun rary-motion--before (row axis pos)
  "Return the box of ROW that ends nearest before POS on AXIS, or nil."
  (let (best)
    (dolist (b row)
      (when (and (<= (aref b (+ axis 2)) pos)
                 (or (null best) (> (aref b (+ axis 2)) (aref best (+ axis 2)))))
        (setq best b)))
    best))

(defun rary-motion--after (row axis pos)
  "Return the box of ROW that starts nearest after POS on AXIS, or nil."
  (let (best)
    (dolist (b row)
      (when (and (>= (aref b axis) pos)
                 (or (null best) (< (aref b axis) (aref best axis))))
        (setq best b)))
    best))

(defun rary-motion--spacing (boxes axis lo hi olo ohi)
  "Return the start positions on AXIS that give equal gaps to neighbors.
LO..HI is the box on AXIS and OLO..OHI on the other axis.  The
neighbors are the boxes of BOXES that overlap OLO..OHI on the other
axis.  A position is the middle between the two nearest neighbors, or
the place after (before) two neighbors with the same gap as theirs."
  (let* ((row (rary-motion--row boxes axis olo ohi))
         (w (- hi lo))
         (a (rary-motion--before row axis lo))
         (b (rary-motion--after row axis hi))
         (a2 (and a (rary-motion--before row axis (aref a axis))))
         (b2 (and b (rary-motion--after row axis (aref b (+ axis 2)))))
         targets)
    (when (and a b)
      (let ((s (/ (- (+ (aref a (+ axis 2)) (aref b axis)) w) 2)))
        (when (> s (aref a (+ axis 2)))
          (push s targets))))
    (when a2
      (push (+ (aref a (+ axis 2)) (- (aref a axis) (aref a2 (+ axis 2)))) targets))
    (when b2
      (push (- (aref b axis) (- (aref b2 axis) (aref b (+ axis 2))) w) targets))
    targets))

(defun rary-motion--axis (index axis box thr prev resize)
  "Return the snap target on AXIS for BOX, a fixnum box, or nil.
For a move, the target is the new start of BOX on AXIS; for a RESIZE,
the new end.  THR is the snap distance in fixnums.  PREV is the target
of the last event or nil: it stays while it is less than 1.5 THR away,
so that the snap does not flicker between two candidates."
  (let* ((lo (aref box axis))
         (hi (aref box (+ axis 2)))
         (p (if resize hi lo)))
    (if (and prev (<= (abs (- prev p)) (/ (* 3 thr) 2)))
        prev
      (let ((lines (aref index (1+ axis)))
            best best-d)
        (cl-flet ((try (target)
                    (let ((d (abs (- target p))))
                      (when (and (<= d thr) (or (null best-d) (< d best-d)))
                        (setq best target best-d d)))))
          (dolist (off (if resize '(0) (list 0 (/ (- hi lo) 2) (- hi lo))))
            (when-let* ((k (rary-motion--nearest lines (+ p off))))
              (try (- (car (aref lines k)) off))))
          (unless resize
            (mapc #'try (rary-motion--spacing (aref index 0) axis lo hi
                                              (aref box (- 1 axis)) (aref box (- 3 axis))))))
        best))))

(defun rary-motion-snap (index box thr state &optional resize)
  "Snap BOX to the boxes of INDEX.  Return (SNAPPED . STATE).
BOX is a world box (X0 Y0 X1 Y1): a dragged group, or a node that a
RESIZE changes.  THR is the snap distance in world units.  STATE is
the value of the last call in the same drag, or nil.  A move snaps
the left, center and right of BOX to a line of a box of INDEX (and
the same for the top, middle and bottom), or to an equal gap.  A
RESIZE snaps only the right and the bottom edges.  SNAPPED is the new
world box."
  (let* ((fbox (vconcat (mapcar #'rary-motion--fix box)))
         (thr (rary-motion--fix thr))
         (tx (rary-motion--axis index 0 fbox thr (car state) resize))
         (ty (rary-motion--axis index 1 fbox thr (cdr state) resize))
         (snapped (copy-sequence box)))
    (cl-flet ((put (axis target)
                (when target
                  (let ((d (rary-motion--world
                            (- target (aref fbox (if resize (+ axis 2) axis))))))
                    (unless resize
                      (cl-incf (nth axis snapped) d))
                    (cl-incf (nth (+ axis 2) snapped) d)))))
      (put 0 tx)
      (put 1 ty))
    (cons snapped (cons tx ty))))

(defun rary-motion--line-guides (index axis fbox)
  "Return the guides on AXIS of the lines of FBOX that other boxes share.
When the two edges of FBOX have a guide, the center has none.  A
guide is (line AXIS VALUE FROM TO) in world units: a line at VALUE on
AXIS, from FROM to TO on the other axis, across FBOX and the boxes
that have a line at VALUE."
  (let ((lines (aref index (1+ axis)))
        (boxes (aref index 0))
        (o (- 1 axis))
        (lo (aref fbox axis))
        (hi (aref fbox (+ axis 2)))
        guides)
    (dolist (v (delete-dups (list lo (/ (+ lo hi) 2) hi)))
      (when-let* ((k (rary-motion--nearest lines v))
                  ((<= (abs (- (car (aref lines k)) v)) 1)))
        (let ((from (aref fbox o)) (to (aref fbox (+ o 2))))
          ;; The equal values are next to each other in LINES.
          (while (and (> k 0) (<= (abs (- (car (aref lines (1- k))) v)) 1))
            (setq k (1- k)))
          (while (and (< k (length lines)) (<= (abs (- (car (aref lines k)) v)) 1))
            (let ((b (aref boxes (cdr (aref lines k)))))
              (setq from (min from (aref b o)) to (max to (aref b (+ o 2)))))
            (setq k (1+ k)))
          (push (list 'line axis (rary-motion--world v) (rary-motion--world from)
                      (rary-motion--world to))
                guides))))
    ;; When the two edges have guides, the center guide says nothing more.
    (if (and (= (length guides) 3) (< lo hi))
        (cl-remove (rary-motion--world (/ (+ lo hi) 2)) guides :key #'cl-third)
      guides)))

(defun rary-motion--gap (axis from to a b)
  "Return a gap guide on AXIS from FROM to TO between the fixnum boxes A and B.
The guide is (gap AXIS FROM TO AT) in world units.  AT is the middle
of the overlap of A and B on the other axis."
  (let ((o (- 1 axis)))
    (list 'gap axis (rary-motion--world from) (rary-motion--world to)
          (rary-motion--world (/ (+ (max (aref a o) (aref b o)) (min (aref a (+ o 2)) (aref b (+ o 2))))
                                 2)))))

(defun rary-motion--gap-guides (index axis fbox)
  "Return the gap guides on AXIS when FBOX has an equal gap to neighbors.
See `rary-motion--spacing' for the three cases."
  (let* ((e (+ axis 2))
         (lo (aref fbox axis))
         (hi (aref fbox e))
         (row (rary-motion--row (aref index 0) axis (aref fbox (- 1 axis)) (aref fbox (- 3 axis))))
         (a (rary-motion--before row axis lo))
         (b (rary-motion--after row axis hi))
         (a2 (and a (rary-motion--before row axis (aref a axis))))
         (b2 (and b (rary-motion--after row axis (aref b e))))
         guides)
    (cl-flet ((same (g1 g2) (and (> g1 0) (<= (abs (- g1 g2)) 1))))
      (when (and a b (same (- lo (aref a e)) (- (aref b axis) hi)))
        (push (rary-motion--gap axis (aref a e) lo a fbox) guides)
        (push (rary-motion--gap axis hi (aref b axis) fbox b) guides))
      (when (and a2 (same (- lo (aref a e)) (- (aref a axis) (aref a2 e))))
        (push (rary-motion--gap axis (aref a2 e) (aref a axis) a2 a) guides)
        (push (rary-motion--gap axis (aref a e) lo a fbox) guides))
      (when (and b2 (same (- (aref b axis) hi) (- (aref b2 axis) (aref b e))))
        (push (rary-motion--gap axis hi (aref b axis) fbox b) guides)
        (push (rary-motion--gap axis (aref b e) (aref b2 axis) b b2) guides)))
    (delete-dups guides)))

(defun rary-motion-guides (index box &optional resize)
  "Return the guides of the world box BOX (X0 Y0 X1 Y1) against INDEX.
A guide is (line AXIS VALUE FROM TO) for a line of BOX that a box of
INDEX shares, or (gap AXIS FROM TO AT) for a gap of BOX or of its
neighbors that is equal to another gap (see `rary-motion--spacing').
AXIS 0 is x: a line guide at x = VALUE is vertical, a gap guide is
horizontal at y = AT.  With RESIZE, only the right and the bottom
edges give line guides, and no gap guide shows."
  (let ((fbox (vconcat (mapcar #'rary-motion--fix box)))
        guides)
    (dolist (axis '(0 1))
      (dolist (g (rary-motion--line-guides index axis fbox))
        (when (or (not resize) (= (rary-motion--fix (nth 2 g)) (aref fbox (+ axis 2))))
          (push g guides)))
      (unless resize
        (setq guides (nconc (rary-motion--gap-guides index axis fbox) guides))))
    guides))

(provide 'rary-motion)
;;; rary-motion.el ends here
