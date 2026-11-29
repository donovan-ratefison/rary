;;; rary-group-test.el --- Tests for rary-group  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run with `make test'.

;;; Code:

(require 'ert)
(require 'rary)
(require 'rary-file)
(require 'rary-group)

(defmacro rary-group-test--with-board (&rest body)
  "Run BODY in a new board shown in the selected window, then kill it."
  (declare (indent 0))
  `(let ((buf (rary-board-create "*rary-group-test*"))
         (old (window-buffer))
         (rary-animate nil))
     (unwind-protect
         (progn (switch-to-buffer buf)
                ,@body)
       (switch-to-buffer old)
       (kill-buffer buf))))

(defun rary-group-test--posn (x y)
  "Return a mouse position at pixel X, Y of the selected window."
  (list (selected-window) nil (cons x y) 0 nil 1 nil nil nil nil))

(defun rary-group-test--drag (events)
  "Press the mouse button at the first position of EVENTS and drag to the last.
The last position is the release: the nodes are at the position before it."
  (let* ((start (rary-group-test--posn (caar events) (cdar events)))
         (queue (append (mapcar (lambda (xy) (list 'mouse-movement (rary-group-test--posn (car xy) (cdr xy))))
                                (butlast (cdr events)))
                        (let ((end (car (last events))))
                          (list (list 'drag-mouse-1 start (rary-group-test--posn (car end) (cdr end))))))))
    (cl-letf (((symbol-function 'read-event) (lambda (&rest _) (pop queue))))
      (let ((rary-snap nil))
        (rary-mouse-down (list 'down-mouse-1 start))))))

(defun rary-group-test--xy (id)
  "Return the position (X Y) of node ID."
  (let ((n (rary-node id))) (list (round (rary-node-x n)) (round (rary-node-y n)))))

(defun rary-group-test--state ()
  "Return the nodes as plists, in z-order."
  (mapcar (lambda (n) (list (rary-node-id n) (rary-node-x n) (rary-node-y n) (rary-node-w n)
                            (rary-node-h n) (rary-node-kind n) (rary-node-title n) (rary-node-data n)))
          (rary-nodes)))

(defun rary-group-test--two ()
  "Add the cards a and b and a free card c, and group a and b.
Return the group ID."
  (rary-add-node :id "a" :x 100 :y 100 :w 100 :h 50)
  (rary-add-node :id "b" :x 300 :y 100 :w 100 :h 50)
  (rary-add-node :id "c" :x 700 :y 500 :w 100 :h 50)
  (rary-group '("a" "b") "Pair"))

(ert-deftest rary-group-test-group ()
  (rary-group-test--with-board
    (rary-add-node :id "a" :x 100 :y 100 :w 100 :h 50)
    (rary-add-node :id "b" :x 300 :y 200 :w 100 :h 50)
    (let* ((s0 (rary-group-test--state))
           (g (rary-group '("a" "b") "Pair"))
           (n (rary-node g)))
      (should (rary-group-p g))
      ;; A frame around the nodes with a margin of 24.
      (should (equal (list (rary-node-kind n) (rary-node-x n) (rary-node-y n) (rary-node-w n) (rary-node-h n))
                     '(frame 76 76 348 198)))
      (should (equal (rary-node-title n) "Pair"))
      (should (equal (rary-group-members g) '("a" "b")))
      (should (equal (rary-group-parent "a") g))
      ;; Below the members in the z-order, and selected.
      (should (equal (mapcar #'rary-node-id (rary-nodes)) (list g "a" "b")))
      (should (equal (rary-selected-nodes) (list g)))
      ;; One undo step.
      (rary-undo)
      (should (equal (rary-group-test--state) s0))
      ;; Interactively, the title is read; an empty answer gives "Group".
      (rary-select '("a"))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "")))
        (call-interactively #'rary-group))
      (should (equal (rary-node-title (rary-node (car (rary-selected-nodes)))) "Group"))
      (rary-select '("b"))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Mine")))
        (call-interactively #'rary-group))
      (should (equal (rary-node-title (rary-node (car (rary-selected-nodes)))) "Mine"))
      (rary-select nil)
      (should-error (call-interactively #'rary-group) :type 'user-error))))

(ert-deftest rary-group-test-drag-moves-members ()
  (rary-group-test--with-board
    (let* ((g (rary-group-test--two))
           (s0 (rary-group-test--state)))
      (rary-select nil)
      ;; Press on the left border of the frame (x 76) and drag by 40, 30.
      (rary-group-test--drag '((76 . 100) (96 . 115) (116 . 130) (116 . 130)))
      (should (equal (rary-group-test--xy g) '(116 106)))
      (should (equal (rary-group-test--xy "a") '(140 130)))
      (should (equal (rary-group-test--xy "b") '(340 130)))
      (should (equal (rary-group-test--xy "c") '(700 500)))
      ;; The group comes to the top with its members, the frame below them.
      (should (equal (mapcar #'rary-node-id (rary-nodes)) (list "c" g "a" "b")))
      (should (equal (rary-group-members g) '("a" "b")))
      ;; One undo step.
      (rary-undo)
      (should (equal (rary-group-test--state) s0))
      ;; A nudge of the group moves the members too.
      (rary-select (list g))
      (rary-nudge 'right)
      (should (equal (rary-group-test--xy "a") '(110 100)))
      ;; A resize of the group does not move or scale them.
      (rary-update-node g :w 600 :h 400)
      (should (equal (rary-group-test--xy "a") '(110 100)))
      (should (= (rary-node-w (rary-node "a")) 100)))))

(ert-deftest rary-group-test-drop-in-and-out ()
  (rary-group-test--with-board
    (let ((g (rary-group-test--two)))
      (rary-select nil)
      ;; Drag c (700, 500) into the group: its center ends at 255, 150.
      (rary-group-test--drag '((710 . 510) (400 . 300) (215 . 135) (215 . 135)))
      (should (equal (rary-group-test--xy "c") '(205 125)))
      (should (equal (rary-group-parent "c") g))
      (should (equal (rary-group-members g) '("a" "b" "c")))
      ;; Drag a out of the group: it leaves the group, the others stay.
      (rary-group-test--drag '((110 . 110) (110 . 400) (110 . 600) (110 . 600)))
      (should-not (rary-group-parent "a"))
      (should (equal (rary-group-members g) '("b" "c")))
      ;; A move in the group keeps the node in it.
      (rary-group-test--drag '((310 . 110) (320 . 120) (320 . 120)))
      (should (equal (rary-group-parent "b") g))
      ;; The undo of the drop puts a back in the group.
      (rary-undo)
      (rary-undo)
      (should (equal (rary-group-parent "a") g)))))

(ert-deftest rary-group-test-drag-highlight ()
  (rary-group-test--with-board
    (let ((g (rary-group-test--two)))
      ;; c over the group: the group is highlighted, c far away: no highlight.
      (rary-move-node "c" 200 120)
      (rary-group--dragging '("c"))
      (should (equal (nth 3 rary-group--drag) (list g)))
      (should (= (rary-fx-value (cl-list* 'node g 'drop)) 1.0))
      (rary-move-node "c" 900 900)
      (rary-group--dragging '("c"))
      (should-not (nth 3 rary-group--drag))
      (should (= (rary-fx-value (cl-list* 'node g 'drop)) 0.0))
      ;; A member in its own group: no highlight.
      (rary-group--dragging '("a"))
      (should-not (nth 3 rary-group--drag))
      ;; The drop removes the state.
      (rary-move-node "c" 200 120)
      (rary-group--dragging '("c"))
      (rary-group--drop '("c"))
      (should-not rary-group--drag)
      (should (= (rary-fx-value (cl-list* 'node g 'drop)) 0.0)))))

(ert-deftest rary-group-test-copy-paste-duplicate ()
  (rary-group-test--with-board
    (let ((g (rary-group-test--two))
          (rary--clipboard nil))
      (rary-select (list g))
      (rary-copy)
      ;; The copy has the group and its members.
      (should (equal (mapcar #'car (car rary--clipboard)) (list g "a" "b")))
      (let* ((ids (rary-paste 1000 1000))
             (ng (car ids)))
        (should (= (length ids) 3))
        (should (rary-group-p ng))
        (should (equal (rary-group-members ng) (cdr ids)))
        ;; The old group keeps its members.
        (should (equal (rary-group-members g) '("a" "b")))
        ;; One undo step.
        (rary-undo)
        (should-not (rary-node ng)))
      (rary-select (list g))
      (let ((ids (rary-duplicate)))
        (should (equal (rary-group-members (car ids)) (cdr ids))))
      ;; A copy of one member pasted far away is in no group.
      (rary-select '("a"))
      (rary-copy)
      (should-not (rary-group-parent (car (rary-paste 2000 2000))))
      ;; Pasted in the box of a group, it goes in that group.
      (should (equal (rary-group-parent (car (rary-paste 220 110))) g)))))

(ert-deftest rary-group-test-delete ()
  (rary-group-test--with-board
    (let* ((g (rary-group-test--two))
           (s0 (rary-group-test--state)))
      ;; Yes: the members go too, in one undo step.
      (rary-select (list g))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
        (rary-delete-selection t))
      (should (equal (mapcar #'rary-node-id (rary-nodes)) '("c")))
      (rary-undo)
      (should (equal (rary-group-test--state) s0))
      ;; No to the members: they stay, out of all groups.
      (rary-select (list g))
      (let ((answers '(t nil)))
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) (pop answers))))
          (rary-delete-selection t)))
      (should (equal (mapcar #'rary-node-id (rary-nodes)) '("a" "b" "c")))
      (should-not (rary-group-parent "a"))
      (should-not (plist-member (rary-node-data (rary-node "a")) :parent))
      (rary-undo)
      (should (equal (rary-group-test--state) s0))
      ;; From Lisp and with a cut, the members go with the group.
      (rary-select (list g))
      (rary-delete-selection)
      (should (equal (mapcar #'rary-node-id (rary-nodes)) '("c")))
      (rary-undo)
      ;; A delete of the frame from Lisp leaves the members free.
      (rary-delete-node g)
      (should-not (rary-group-parent "a")))))

(ert-deftest rary-group-test-ungroup-and-select-members ()
  (rary-group-test--with-board
    (let* ((g (rary-group-test--two))
           (s0 (rary-group-test--state)))
      (rary-select (list g))
      (rary-group-select-members)
      (should (equal (rary-selected-nodes) '("a" "b")))
      (rary-select (list g))
      (rary-ungroup)
      (should-not (rary-node g))
      (should (equal (rary-selected-nodes) '("a" "b")))
      (should-not (plist-member (rary-node-data (rary-node "a")) :parent))
      (rary-undo)
      (should (equal (rary-group-test--state) s0))
      (rary-select '("a"))
      (should-error (rary-ungroup) :type 'user-error))))

(ert-deftest rary-group-test-nested ()
  (rary-group-test--with-board
    (let* ((inner (rary-group-test--two))
           (outer (rary-group (list inner "c") "Outer")))
      (should (equal (rary-group-parent inner) outer))
      (should (equal (rary-group-members outer) (list inner "c")))
      (should (equal (sort (rary-group-members outer t) #'string<) (sort (list inner "a" "b" "c") #'string<)))
      ;; The outer frame is below the inner frame, which is below its members.
      (let ((order (mapcar #'rary-node-id (rary-nodes))))
        (should (< (cl-position outer order :test #'equal) (cl-position inner order :test #'equal)
                   (cl-position "a" order :test #'equal))))
      ;; A nudge of the outer group moves all.
      (rary-select (list outer))
      (rary-nudge 'down)
      (should (equal (rary-group-test--xy "a") '(100 110)))
      (should (equal (rary-group-test--xy "c") '(700 510)))
      ;; A group in a group: the new group goes in it.
      (let ((g2 (rary-group '("a") "One")))
        (should (equal (rary-group-parent g2) inner)))
      ;; Ungroup of the inner group: its members go to the outer group.
      (rary-ungroup (list inner))
      (should (equal (rary-group-parent "b") outer)))))

(ert-deftest rary-group-test-new-group-and-menu ()
  (rary-group-test--with-board
    (let ((g (rary-new-group 500 400 "Empty")))
      (should (equal (list (rary-node-x (rary-node g)) (rary-node-y (rary-node g))) '(320 280)))
      (should (rary-group-p g))
      (should-not (rary-group-members g))
      (rary-undo)
      (should-not (rary-node g)))
    (let ((g (rary-group-test--two)))
      (let ((keys (mapcar #'car (cdr (rary-context-menu nil 0 0)))))
        (should (memq 'rary-new-group keys))
        (should (equal (seq-take keys 3) '(new-node paste paste-text))))
      (rary-select '("a"))
      (let ((keys (mapcar #'car (cdr (rary-context-menu '(node "a" body) 0 0)))))
        (should (memq 'rary-group keys))
        (should-not (memq 'rary-ungroup keys)))
      (rary-select (list g))
      (let ((keys (mapcar #'car (cdr (rary-context-menu (list 'node g 'body) 0 0)))))
        (should (memq 'rary-ungroup keys))
        (should (memq 'rary-group-select-members keys)))
      (should (eq (keymap-lookup rary-mode-map "G") #'rary-group)))))

(defun rary-group-test--offsets (ids)
  "Return the places of the nodes IDS relative to the first one."
  (let ((o (rary-group-test--xy (car ids))))
    (mapcar (lambda (id) (cl-mapcar #'- (rary-group-test--xy id) o)) ids)))

(defun rary-group-test--box (ids)
  "Return the box (X0 Y0 X1 Y1) of the nodes IDS."
  (let ((ns (mapcar #'rary-node ids)))
    (list (apply #'min (mapcar #'rary-node-x ns)) (apply #'min (mapcar #'rary-node-y ns))
          (apply #'max (mapcar (lambda (n) (+ (rary-node-x n) (rary-node-w n))) ns))
          (apply #'max (mapcar (lambda (n) (+ (rary-node-y n) (rary-node-h n))) ns)))))

(defun rary-group-test--overlap-p (a b)
  "Return non-nil when the boxes A and B overlap."
  (and (< (nth 0 a) (nth 2 b)) (< (nth 0 b) (nth 2 a))
       (< (nth 1 a) (nth 3 b)) (< (nth 1 b) (nth 3 a))))

(ert-deftest rary-group-test-layout-moves-blocks ()
  (rary-group-test--with-board
    (rary-add-node :id "a" :x 100 :y 100 :w 100 :h 50)
    (rary-add-node :id "b" :x 300 :y 100 :w 100 :h 50)
    (rary-add-node :id "c" :x 700 :y 500 :w 100 :h 50)
    (rary-add-node :id "e" :x 120 :y 300 :w 100 :h 50)
    ;; A group in a group: it moves with the outer group.
    (let* ((inner (rary-group '("e") "Inner"))
           (g (rary-group (list "a" "b" inner) "Pair"))
           (outer-members (list g "a" "b" inner "e"))
           (before (rary-group-test--offsets outer-members))
           s0)
      (should (equal (rary-group-parent inner) g))
      ;; Free cards on top of the group, and an edge from a member.
      (rary-add-node :id "d" :x 150 :y 110 :w 100 :h 50)
      (rary-add-node :id "f" :x 320 :y 320 :w 100 :h 50)
      (rary-add-edge "a" "d")
      (setq s0 (rary-group-test--state))
      (rary-layout)
      (should (equal (rary-group-test--offsets outer-members) before))
      (let ((box (rary-group-test--box outer-members)))
        (dolist (id '("c" "d" "f"))
          (should-not (rary-group-test--overlap-p box (rary-group-test--box (list id))))))
      ;; Integer places, and one undo step.
      (dolist (id outer-members)
        (should (integerp (rary-node-x (rary-node id)))))
      (rary-undo)
      (should (equal (rary-group-test--state) s0))
      ;; A layout of some nodes: the block moves only when its frame is in them.
      (let ((xy (rary-group-test--xy g)))
        (rary-layout '("d" "f" "a"))
        (should (equal (rary-group-test--xy g) xy))
        (should (equal (rary-group-test--xy "a") '(100 100))))
      (rary-layout (list g "d" "f"))
      (should (equal (rary-group-test--offsets outer-members) before))
      (should-not (equal (rary-group-test--xy "d") '(150 110))))))

(ert-deftest rary-group-test-plain-frame-is-no-group ()
  (rary-group-test--with-board
    (rary-add-node :id "col" :kind 'frame :x 0 :y 0 :w 400 :h 400)
    (rary-add-node :id "c" :x 700 :y 500 :w 100 :h 50)
    (rary-group-test--drag '((710 . 510) (400 . 300) (110 . 110) (110 . 110)))
    (should-not (plist-member (rary-node-data (rary-node "c")) :parent))))

(ert-deftest rary-group-test-board-file ()
  (let* ((dir (make-temp-file "rary-group-test-" t))
         (file (expand-file-name "g.rary" dir))
         state)
    (unwind-protect
        (progn
          (rary-group-test--with-board
            (rary-group-test--two)
            (rary-file-write file)
            (setq state (rary-group-test--state)))
          (rary-group-test--with-board
            (rary-file-read file)
            (should (equal (rary-group-test--state) state))
            (should (equal (rary-group-members (car (car state))) '("a" "b")))))
      (delete-directory dir t))))

(provide 'rary-group-test)
;;; rary-group-test.el ends here
