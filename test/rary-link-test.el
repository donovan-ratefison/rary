;;; rary-link-test.el --- Tests for linking and edge styles  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The magnetic link drag, the ports, the source and target sides of an
;; edge, the drop on a port, the drag of an end of an edge, the default
;; edge kind, the `step' kind and the flow style.  Run in
;; batch: no window shows the board, the zoom is 1 and a canvas pixel
;; is a world unit.

;;; Code:

(require 'ert)
(require 'rary-file)

(declare-function rary-core-hit "rary-core" (board x y tolerance))
(declare-function rary-core-edge-ends "rary-core" (board from to sides))
(declare-function rary-core-set-edge-side "rary-core" (board id sides))
(declare-function rary-core-set-link "rary-core" (board link))
(declare-function rary-core-set-flow-style "rary-core" (board style))

(defmacro rary-link-test--with-board (&rest body)
  "Run BODY in a new board with the nodes a, b and c, then kill it.
A is at 0, 0, B at the right of A and C below A, all 100 x 50."
  (declare (indent 0))
  `(let ((buf (rary-board-create "*rary-link-test*")))
     (unwind-protect
         (with-current-buffer buf
           (rary-add-node :id "a" :x 0 :y 0 :w 100 :h 50)
           (rary-add-node :id "b" :x 300 :y 0 :w 100 :h 50)
           (rary-add-node :id "c" :x 0 :y 200 :w 100 :h 50)
           (setq rary--undo nil)
           ,@body)
       (kill-buffer buf))))

(defun rary-link-test--start (from x y)
  "Start a link drag from the port of FROM nearest to world X, Y."
  (rary-select (list from))
  (rary--link-start from x y))

(ert-deftest rary-link-test-ports-on-four-sides ()
  (rary-link-test--with-board
    (rary-select '("a"))
    (pcase-dolist (`(,side ,x . ,y) (rary--ports (rary-node "a")))
      (should (equal (rary-hit x y) '(node "a" port)))
      (should (equal (car (rary--port-at (rary-node "a") (+ x 2) (- y 1))) side)))
    (should (equal (mapcar #'car (rary--ports (rary-node "a"))) '("right" "left" "top" "bottom")))
    (should (equal (rary-hit 50 25) '(node "a" body)))
    ;; A node that is not selected has no port.
    (rary-select nil)
    (should (equal (rary-hit 0 25) '(node "a" body)))
    (let ((link (rary-link-test--start "a" 49 1)))
      (should (equal (rary--link-side link) "top"))
      (should (equal (list (rary--link-x0 link) (rary--link-y0 link)) '(50.0 0)))
      (should (equal (rary--link-end link) '(50.0 . 0))))))

(ert-deftest rary-link-test-magnetic-target ()
  (rary-link-test--with-board
    (rary-add-edge "a" "c" :id "ac")
    (rary-add-node :id "cap" :x 600 :y 0 :w 100 :h 50 :kind 'caption)
    ;; On B, and up to 24 pixels from its box.
    (should (equal (rary--link-candidate "a" 350 25) '("b" . t)))
    (should (equal (rary--link-candidate "a" 280 25) '("b" . t)))
    (should (equal (rary--link-candidate "a" 277 25) '("b" . t)))
    (should-not (rary--link-candidate "a" 275 25))
    (should (equal (rary--link-candidate "a" 290 -15) '("b" . t)))
    ;; The threshold is in pixels: at zoom 2 it is 12 world units.
    (let ((rary--zoom 2.0))
      (should-not (rary--link-candidate "a" 570 50))
      (should (equal (rary--link-candidate "a" 580 50) '("b" . t))))
    ;; C has an edge from A already: it is a target that does not take the edge.
    (should (equal (rary--link-candidate "a" 50 210) '("c" . nil)))
    (should (equal (rary--link-candidate "a" 50 190) '("c" . nil)))
    ;; The edge goes the other way: C to A is new.
    (should (equal (rary--link-candidate "c" 50 25) '("a" . t)))
    ;; The source: only deep inside it, and it does not take the edge.
    (should-not (rary--link-candidate "a" 100 25))
    (should-not (rary--link-candidate "a" 110 25))
    (should (equal (rary--link-candidate "a" 50 25) '("a" . nil)))
    ;; A caption never takes an edge.
    (should-not (rary--link-candidate "a" 650 25))
    ;; The nearest of two near cards.
    (rary-add-node :id "d" :x 300 :y 70 :w 100 :h 50)
    (should (equal (rary--link-candidate "a" 290 30) '("b" . t)))
    (should (equal (rary--link-candidate "a" 290 66) '("d" . t)))))

(ert-deftest rary-link-test-snap-animation ()
  (rary-link-test--with-board
    (let ((rary-animate t)
          (link (rary-link-test--start "a" 100 25)))
      ;; Free: the end is at the pointer, nothing moves.
      (should-not (rary--link-step link 200 30 10.0))
      (should (equal (rary--link-end link) '(200.0 . 30.0)))
      (should (null (rary--link-target link)))
      ;; Near B: the end moves to the anchor of the final edge, the left side of B.
      (should (rary--link-step link 285 30 11.0))
      (should (equal (rary--link-target link) "b"))
      (should (equal (rary--link-end link) '(200.0 . 30.0)))
      (should (equal (rary--link-amount link) 0.0))
      (should (equal (rary--link-anchor link) '(300.0 25.0 "left" (100.0 25.0 "right") nil)))
      (should (rary--link-step link 285 30 11.04))
      (let ((e (rary--link-end link)))
        (should (< 280 (car e) 300))
        (should (< 25 (cdr e) 30))
        (should (< 0.8 (rary--link-amount link) 0.9)))
      (should-not (rary--link-step link 285 30 11.08))
      (should (equal (rary--link-end link) '(300.0 . 25.0)))
      (should (equal (rary--link-amount link) 1.0))
      ;; Away from B: back to the pointer in the same time.
      (should (rary--link-step link 200 100 12.0))
      (should (equal (rary--link-end link) '(300.0 . 25.0)))
      (should-not (rary--link-step link 200 100 12.1))
      (should (equal (rary--link-end link) '(200.0 . 100.0)))
      ;; Near C, which has no edge from A yet: valid.  With an edge: not valid,
      ;; no anchor, the end stays at the pointer.
      (rary-add-edge "a" "c" :id "ac")
      (rary--link-step link 50 195 13.0)
      (should (equal (rary--link-target link) "c"))
      (should-not (rary--link-valid link))
      (should-not (rary--link-anchor link))
      (rary--link-step link 50 195 13.2)
      (should (equal (rary--link-end link) '(50.0 . 195.0)))
      (should (equal (rary--link-amount link) 1.0)))
    ;; Without animation: the end is at the anchor at once.
    (let ((rary-animate nil)
          (link (rary-link-test--start "a" 100 25)))
      (should-not (rary--link-step link 285 30 20.0))
      (should (equal (rary--link-end link) '(300.0 . 25.0))))))

(ert-deftest rary-link-test-release-and-retract ()
  (rary-link-test--with-board
    (let ((link (rary-link-test--start "a" 100 25)))
      (rary--link-step link 285 30 1.0)
      ;; A release on B adds the edge, with the default kind and no label.
      (let ((id (rary--link-release link 285 30 nil)))
        (should (equal (list (rary-edge-from (rary-edge id)) (rary-edge-to (rary-edge id))
                             (rary-edge-kind (rary-edge id)) (rary-edge-label (rary-edge id))
                             (rary-edge-data (rary-edge id)))
                       '("a" "b" arrow nil nil))))
      ;; A second release on B adds nothing: the edge exists.
      (should-not (rary--link-release link 285 30 nil))
      (should (= (length (rary-edges)) 1)))
    ;; A release on nothing: the end goes back to the port, with an ease-in motion.
    (let ((link (rary-link-test--start "a" 100 25))
          (rary-animate t)
          fn)
      (rary--link-step link 200 120 1.0)
      (cl-letf (((symbol-function 'rary--visible-p) #'always)
                ((symbol-function 'rary--clock) #'ignore))
        (should-not (rary--link-release link 200 120 nil))
        (setq fn (cdr (assoc 'link rary--anims))))
      (should fn)
      (should (= (length (rary-edges)) 1))
      (let ((t0 (float-time)))
        (should (funcall fn (+ t0 0.075)))
        ;; Ease-in: a quarter of the way at the half of the time.
        (let ((e (rary--link-end link)))
          (should (< 172 (car e) 177))
          (should (< 92 (cdr e) 97)))
        (should-not (funcall fn (+ t0 0.2)))
        (should (equal (rary--link-end link) '(100 . 25.0)))))
    ;; Without a window, the retract ends at once.
    (let ((link (rary-link-test--start "a" 100 25)))
      (rary--link-step link 200 120 1.0)
      (rary--link-release link 200 120 nil)
      (should-not (assoc 'link rary--anims)))))

(ert-deftest rary-link-test-control-release-adds-a-node ()
  (rary-link-test--with-board
    (let ((link (rary-link-test--start "a" 100 25))
          (rary-default-edge-kind 'step))
      (rary--link-step link 600 300 1.0)
      (let* ((id (rary--link-release link 600 300 t))
             (e (rary-edge id))
             (n (rary-node (rary-edge-to e))))
        (should (equal (rary-edge-from e) "a"))
        (should (eq (rary-edge-kind e) 'step))
        ;; The new node is centered on the drop point, and selected.
        (should (= (+ (rary-node-x n) (/ (rary-node-w n) 2.0)) 600))
        (should (= (+ (rary-node-y n) (/ (rary-node-h n) 2.0)) 300))
        (should (equal (rary-selected-nodes) (list (rary-node-id n))))
        (should (= (length (rary-nodes)) 4))
        ;; One undo step removes the node and the edge.
        (rary-undo)
        (should (= (length (rary-nodes)) 3))
        (should (null (rary-edges)))))
    ;; With Control near a card: the card takes the edge, no new node.
    (let ((link (rary-link-test--start "a" 100 25)))
      (rary--link-release link 290 25 t)
      (should (= (length (rary-nodes)) 3))
      (should (equal (mapcar #'rary-edge-to (rary-edges)) '("b"))))
    ;; The menu command adds a node at the right and an edge, one undo step.
    (rary-select '("c"))
    (let* ((id (rary-link-new-node)) (n (rary-node id)))
      (should (= (rary-node-x n) 180))
      (should (= (+ (rary-node-y n) (/ (rary-node-h n) 2.0)) 225))
      (should (rary--edge-between "c" id))
      (rary-undo)
      (should-not (rary-node id)))
    (rary-select '("a" "b"))
    (should-error (rary-link-new-node) :type 'user-error)))

(ert-deftest rary-link-test-from-side ()
  (rary-link-test--with-board
    ;; From the right port to B at the right: the facing sides, no :from-side.
    (let ((link (rary-link-test--start "a" 100 25)))
      (should (equal (rary-edge-data (rary-edge (rary--link-release link 290 25 nil))) nil)))
    ;; From the top port to C below: the edge keeps the top side.
    (let* ((link (rary-link-test--start "a" 50 0))
           (id (progn (rary--link-step link 25 212 1.0)
                      (rary--link-release link 25 212 nil))))
      (should (equal (rary-edge-data (rary-edge id)) '(:from-side "top")))
      (rary-select nil)
      (should (equal (rary-core-edge-ends rary--board "a" "c" "top")
                     [50.0 0.0 "top" 0.0 225.0 "left"]))
      ;; The module draws the edge from the top: the path goes up from A.
      (should (equal (rary-hit 50 -10) (list 'edge id)))
      (rary-update-edge id :data nil)
      (should-not (rary-hit 50 -10))
      (rary-undo)
      (should (equal (rary-hit 50 -10) (list 'edge id)))
      ;; A bad side is no side.
      (rary-update-edge id :data '(:from-side "nowhere"))
      (should-not (rary-hit 50 -10)))
    (should-error (rary-core-set-edge-side rary--board "nope" nil))
    (should-error (rary-core-edge-ends rary--board "a" "b" "middle"))))

(ert-deftest rary-link-test-to-side ()
  (rary-link-test--with-board
    ;; Into the top of B: A leaves by its right side, which faces it.
    (should (equal (rary-core-edge-ends rary--board "a" "b" [nil "top"])
                   [100.0 25.0 "right" 350.0 0.0 "top"]))
    (should (equal (rary-core-edge-ends rary--board "a" "b" ["bottom" "top"])
                   [50.0 50.0 "bottom" 350.0 0.0 "top"]))
    ;; A side name alone is the source side, as before.
    (should (equal (rary-core-edge-ends rary--board "a" "b" ["top" nil])
                   (rary-core-edge-ends rary--board "a" "b" "top")))
    (rary-add-edge "a" "b" :id "ab" :data '(:to-side "top"))
    ;; The module draws the edge into the top of B: it comes down from above.
    (should (equal (rary-hit 349 -10) '(edge "ab")))
    (rary-update-edge "ab" :data nil)
    (should-not (rary-hit 349 -10))
    (rary-undo)
    (should (equal (rary-hit 349 -10) '(edge "ab")))
    ;; Both keys: out of the bottom of A too.
    (should-not (rary-hit 58 54))
    (rary-update-edge "ab" :data '(:from-side "bottom" :to-side "top"))
    (should (equal (rary-hit 58 54) '(edge "ab")))
    (should (equal (rary-hit 341 -4) '(edge "ab")))
    ;; A full sync sends the sides again.
    (rary--sync)
    (should (equal (rary-hit 58 54) '(edge "ab")))
    (should-error (rary-core-set-edge-side rary--board "ab" ["top"]))
    (should-error (rary-core-edge-ends rary--board "a" "b" [nil "middle"]))))

(ert-deftest rary-link-test-drop-on-port ()
  (rary-link-test--with-board
    (let ((rary-animate nil)
          (link (rary-link-test--start "a" 100 25)))
      ;; Near the top port of B: the end snaps to it, and A leaves by the
      ;; side that faces it, with no :from-side.
      (rary--link-step link 352 -3 1.0)
      (should (equal (rary--link-anchor link)
                     '(350.0 0.0 "top" (100.0 25.0 "right") (nil . "top"))))
      (should (equal (rary--link-end link) '(350.0 . 0.0)))
      ;; On the body of B: the facing side, and the ring keeps its progress.
      (rary--link-step link 380 40 2.0)
      (should (equal (rary--link-anchor link) '(300.0 25.0 "left" (100.0 25.0 "right") nil)))
      (should (equal (rary--link-t1 link) 1.0))
      ;; A release on the port keeps its side.
      (let ((id (rary--link-release link 352 -3 nil)))
        (should (equal (rary-edge-data (rary-edge id)) '(:to-side "top")))
        ;; The module draws it into the top of B.
        (should (equal (rary-core-edge-ends rary--board "a" "b" [nil "top"])
                       [100.0 25.0 "right" 350.0 0.0 "top"]))
        (should (equal (rary-hit 349 -10) (list 'edge id)))
        (rary-delete-edge id)))
    ;; A release on the body: the facing sides, no key.
    (let ((link (rary-link-test--start "a" 100 25)))
      (should (null (rary-edge-data (rary-edge (rary--link-release link 350 25 nil)))))
      (rary-delete-edge (rary-edge-id (car (rary-edges)))))
    ;; The port on the facing side is not kept: the edge takes it anyway.
    (let ((link (rary-link-test--start "a" 100 25)))
      (should (null (rary-edge-data (rary-edge (rary--link-release link 298 27 nil)))))
      (rary-delete-edge (rary-edge-id (car (rary-edges)))))
    ;; From the top of A to the right port of C below: both sides.
    (let ((link (rary-link-test--start "a" 50 0)))
      (should (equal (rary-edge-data (rary-edge (rary--link-release link 103 224 nil)))
                     '(:from-side "top" :to-side "right"))))
    ;; The port distance is in pixels: at zoom 2, 6 world units.
    (let ((rary--zoom 2.0))
      (should (equal (rary--link-port (rary-node "b") 708 0) "top"))
      (should-not (rary--link-port (rary-node "b") 720 0)))
    ;; A node without ports takes no drop on a port.
    (rary-add-node :id "img" :x 600 :y 0 :w 100 :h 50 :kind 'image)
    (should-not (rary--link-port (rary-node "img") 650 0))))

(ert-deftest rary-link-test-ports-option-off ()
  (rary-link-test--with-board
    (let ((rary-edge-ports nil))
      ;; A release on the top port of B keeps no side.
      (let ((link (rary-link-test--start "a" 100 25)))
        (rary--link-step link 352 -3 1.0)
        (should (equal (rary--link-anchor link) '(300.0 25.0 "left" (100.0 25.0 "right") nil)))
        (should (null (rary-edge-data (rary-edge (rary--link-release link 352 -3 nil))))))
      ;; A drag from the top port of A to C keeps no :from-side: the edge
      ;; leaves by the facing side, and the preview starts there.
      (let ((link (rary-link-test--start "a" 50 0)))
        (rary--link-step link 25 212 1.0)
        (should (equal (nth 3 (rary--link-anchor link)) '(50.0 50.0 "bottom")))
        (should (null (rary-edge-data (rary-edge (rary--link-release link 25 212 nil)))))))
    ;; An edge with sides keeps them and draws with them.
    (rary-add-edge "b" "c" :id "bc" :data '(:to-side "right"))
    (let ((rary-edge-ports nil))
      (rary--sync)
      (should (equal (rary-edge-data (rary-edge "bc")) '(:to-side "right")))
      (should (equal (rary-hit 110 225) '(edge "bc"))))))

(ert-deftest rary-link-test-edge-handles ()
  (rary-link-test--with-board
    (rary-add-edge "a" "b" :id "ab")
    ;; An edge that is not selected has no handle.
    (should (equal (rary-hit 100 25) '(node "a" body)))
    (rary-select nil '("ab"))
    (should (equal (rary-hit 100 25) '(edge "ab" from)))
    (should (equal (rary-hit 302 27) '(edge "ab" to)))
    (should (equal (rary-hit 200 25) '(edge "ab")))
    ;; The drag of the end TO starts at the other end, with its side.
    (let ((link (rary--reattach-start "ab" 'to)))
      (should (equal (list (rary--link-from link) (rary--link-side link)
                           (rary--link-x0 link) (rary--link-y0 link)
                           (rary--link-home link) (rary--link-reverse link))
                     '("a" "right" 100.0 25.0 (300.0 . 25.0) nil))))
    (let ((link (rary--reattach-start "ab" 'from)))
      (should (equal (list (rary--link-from link) (rary--link-side link)
                           (rary--link-home link) (rary--link-reverse link))
                     '("b" "left" (100.0 . 25.0) t))))
    ;; The menu and the double click of a handle are those of its edge.
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "uses")))
      (rary-activate (list 'double-mouse-1 (list (selected-window) 1 '(300 . 25) 0
                                                 nil 1 '(300 . 25) nil '(300 . 25) '(1 . 1)))))
    (should (equal (rary-edge-label (rary-edge "ab")) "uses"))))

(ert-deftest rary-link-test-reattach-to-a-port-and-a-card ()
  (rary-link-test--with-board
    (rary-add-edge "a" "b" :id "ab")
    (rary-select nil '("ab"))
    (setq rary--undo nil)
    (let (changes)
      (add-hook 'rary-change-functions (lambda (&rest args) (push args changes)) nil t)
      ;; The end TO to the bottom port of B, its own card.
      (let ((link (rary--reattach-start "ab" 'to)))
        (rary--link-step link 352 52 1.0)
        (should (equal (rary--link-target link) "b"))
        (should (rary--link-valid link))
        (should (equal (rary--link-anchor link)
                       '(350.0 50.0 "bottom" (100.0 25.0 "right") (nil . "bottom"))))
        (should (equal (rary--link-release link 352 52 nil) "ab")))
      (should (equal (rary-edge-to (rary-edge "ab")) "b"))
      (should (equal (rary-edge-data (rary-edge "ab")) '(:to-side "bottom")))
      (should (equal changes '((update edge "ab"))))
      ;; The module draws the new end, and the edge draws again.
      (should (equal (rary-hit 352 60) '(edge "ab" to)))
      ;; The end TO to the body of C: the side goes.
      (let ((link (rary--reattach-start "ab" 'to)))
        (rary--link-step link 25 212 1.0)
        (rary--link-release link 25 212 nil))
      (should (equal (list (rary-edge-from (rary-edge "ab")) (rary-edge-to (rary-edge "ab"))
                           (rary-edge-data (rary-edge "ab")))
                     '("a" "c" nil)))
      ;; Each reattach is one undo step.
      (should (= (length rary--undo) 2))
      (rary-undo)
      (should (equal (list (rary-edge-to (rary-edge "ab")) (rary-edge-data (rary-edge "ab")))
                     '("b" (:to-side "bottom"))))
      (should (equal (rary-hit 352 60) '(edge "ab" to)))
      (rary-undo)
      (should (equal (list (rary-edge-to (rary-edge "ab")) (rary-edge-data (rary-edge "ab")))
                     '("b" nil)))
      ;; The end FROM to the top port of C: the edge goes from C, and the
      ;; edge in creation has its head at its start, on B.
      (let ((link (rary--reattach-start "ab" 'from)))
        (rary--link-step link 52 198 1.0)
        (should (equal (rary--link-anchor link)
                       '(50.0 200.0 "top" (350.0 50.0 "bottom") ("top"))))
        (rary--link-release link 52 198 nil))
      (should (equal (list (rary-edge-from (rary-edge "ab")) (rary-edge-to (rary-edge "ab"))
                           (rary-edge-data (rary-edge "ab")))
                     '("c" "b" (:from-side "top"))))
      (rary-undo)
      (should (equal (rary-edge-from (rary-edge "ab")) "a"))
      (should (null (rary-edge-data (rary-edge "ab")))))))

(ert-deftest rary-link-test-reattach-refused ()
  (rary-link-test--with-board
    (rary-add-edge "a" "b" :id "ab" :data '(:to-side "top" :x 1))
    (rary-add-edge "a" "c" :id "ac")
    (rary-select nil '("ab"))
    (setq rary--undo nil)
    (let ((before (copy-rary-edge (rary-edge "ab"))))
      ;; Its own source (a loop), C (a second edge from A to C) and the
      ;; background do not take the end.
      (pcase-dolist (`(,x . ,y) '((50 . 25) (50 . 225) (200 . 150)))
        (let ((link (rary--reattach-start "ab" 'to)))
          (rary--link-step link x y 1.0)
          (should-not (rary--link-anchor link))
          (should-not (rary--link-release link x y nil))
          (should (equal (rary-edge "ab") before))
          ;; It draws again: its handle is there.
          (should (equal (rary-hit 351 1) '(edge "ab" to)))))
      ;; The end FROM: B itself, or A to B again from A, does not change it.
      (let ((link (rary--reattach-start "ab" 'from)))
        (should-not (rary--link-release link 350 25 nil)))
      (should (equal (rary-edge "ab") before))
      ;; A drop at its place changes nothing: no undo step.
      (let ((link (rary--reattach-start "ab" 'to)))
        (should (equal (rary--link-release link 351 1 nil) "ab")))
      (should (equal (rary-edge "ab") before))
      (should-not rary--undo)
      ;; Other data keys stay.
      (let ((link (rary--reattach-start "ab" 'to)))
        (rary--link-release link 380 40 nil))
      (should (equal (rary-edge-data (rary-edge "ab")) '(:x 1))))))

(ert-deftest rary-link-test-reattach-option-off ()
  (rary-link-test--with-board
    (rary-add-edge "a" "b" :id "ab" :data '(:from-side "bottom" :to-side "top"))
    (rary-select nil '("ab"))
    (let ((rary-edge-ports nil)
          (link (rary--reattach-start "ab" 'to)))
      ;; A drop on a port keeps no side for the end that moves; the end
      ;; that stays keeps its side.
      (rary--link-release link 352 52 nil)
      (should (equal (rary-edge-data (rary-edge "ab")) '(:from-side "bottom"))))))

(defun rary-link-test--drag (events &optional last)
  "Press the mouse button at the first point of EVENTS and drag.
EVENTS is a list of (X . Y), the last one the release.  With LAST, a
key, the drag ends with that key in place of a release."
  (let* ((posn (lambda (xy) (list (selected-window) nil xy 0 nil 1 nil nil nil nil)))
         (start (funcall posn (car events)))
         (queue (append (mapcar (lambda (xy) (list 'mouse-movement (funcall posn xy)))
                                (if last (cdr events) (butlast (cdr events))))
                        (list (or last (list 'drag-mouse-1 start
                                             (funcall posn (car (last events)))))))))
    (cl-letf (((symbol-function 'read-event) (lambda (&rest _) (pop queue))))
      (rary-mouse-down (list 'down-mouse-1 start)))))

(ert-deftest rary-link-test-reattach-drag ()
  (rary-link-test--with-board
    (switch-to-buffer (current-buffer))
    (rary-add-edge "a" "b" :id "ab")
    (rary-select nil '("ab"))
    (setq rary--undo nil)
    ;; A drag of the handle of the end TO to the right port of C.
    (rary-link-test--drag '((300 . 25) (200 . 100) (102 . 226) (102 . 226)))
    (should (equal (list (rary-edge-to (rary-edge "ab")) (rary-edge-data (rary-edge "ab")))
                   '("c" (:to-side "right"))))
    (should (= (length rary--undo) 1))
    (should (equal (rary-selected-edges) '("ab")))
    ;; Escape ends the drag with no change.
    (rary-link-test--drag '((100 . 225) (200 . 100) (352 . 2)) 'escape)
    (should (equal (rary-edge-to (rary-edge "ab")) "c"))
    (should (= (length rary--undo) 1))
    ;; The edge draws again: its handle is there.
    (should (equal (rary-hit 100 225) '(edge "ab" to)))
    ;; A click on a handle keeps the edge selected and changes nothing.
    (rary-link-test--drag '((100 . 225) (100 . 225)))
    (should (equal (rary-selected-edges) '("ab")))
    (should (= (length rary--undo) 1))
    (rary-undo)
    (should (equal (rary-edge-to (rary-edge "ab")) "b"))
    (should (null (rary-edge-data (rary-edge "ab"))))))

(ert-deftest rary-link-test-file-keeps-side-and-step ()
  (let* ((dir (make-temp-file "rary-link-test-" t))
         (file (expand-file-name "b.rary" dir)))
    (unwind-protect
        (progn
          (rary-link-test--with-board
            (rary-add-edge "a" "b" :id "ab" :kind 'step)
            (rary-add-edge "a" "c" :id "ac" :data '(:from-side "top"))
            (rary-file-write file))
          (should (string-match-p "\"kind\":\"step\"" (with-temp-buffer
                                                         (insert-file-contents file)
                                                         (buffer-string))))
          (let ((buf (rary-board-create "*rary-link-test-2*")))
            (unwind-protect
                (with-current-buffer buf
                  (rary-file-read file)
                  (should (eq (rary-edge-kind (rary-edge "ab")) 'step))
                  (should (equal (rary-edge-data (rary-edge "ac")) '(:from-side "top")))
                  ;; The read sends the side to the module (`rary--sync').
                  (should (equal (rary-hit 50 -10) '(edge "ac")))
                  ;; The step path of AB is straight at y = 25.
                  (should (equal (rary-hit 200 25) '(edge "ab"))))
              (kill-buffer buf))))
      (delete-directory dir t))))

(ert-deftest rary-link-test-default-kind-and-flow-style ()
  (rary-link-test--with-board
    (setq-local rary-default-edge-kind 'step)
    (rary-select '("a" "b"))
    (should (eq (rary-edge-kind (rary-edge (rary-link))) 'step))
    ;; The API default stays `arrow'.
    (should (eq (rary-edge-kind (rary-edge (rary-add-edge "b" "c"))) 'arrow))
    ;; The flow style goes to the module with the theme.
    (let ((rary-flow-style 'pulse))
      (rary-refresh-theme))
    (rary-refresh-theme)
    (should-error (rary-core-set-flow-style rary--board "sparkle"))
    ;; The step kind is in the Kind menu of an edge.
    (let* ((e (car (rary-edges)))
           (m (progn (rary-select nil (list (rary-edge-id e)))
                     (rary-context-menu (list 'edge (rary-edge-id e)) 0 0)))
           (kinds (nth 3 (assq 'kind (cdr m)))))
      (should (assq 'step (cdr kinds))))))

(ert-deftest rary-link-test-double-click-edits-a-label ()
  (rary-link-test--with-board
    (rary-add-edge "a" "b" :id "ab")
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "  uses ")))
      (rary-activate (list 'double-mouse-1 (list (selected-window) 1 '(200 . 25) 0
                                                 nil 1 '(200 . 25) nil '(200 . 25) '(1 . 1)))))
    (should (equal (rary-edge-label (rary-edge "ab")) "uses"))
    (should (equal (rary-selected-edges) '("ab")))))

(provide 'rary-link-test)
;;; rary-link-test.el ends here
