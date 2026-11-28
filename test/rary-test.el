;;; rary-test.el --- Tests for rary  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run with `make test'.  The tests run in batch: no board is shown.

;;; Code:

(require 'ert)
(require 'rary)

(defmacro rary-test--with-board (&rest body)
  "Run BODY in a new board buffer, then kill the buffer."
  (declare (indent 0))
  `(let ((buf (rary-board-create "*rary-test*")))
     (unwind-protect
         (with-current-buffer buf ,@body)
       (kill-buffer buf))))

(ert-deftest rary-test-node-add-update-delete ()
  (rary-test--with-board
    (should (equal (rary-add-node :id "a" :title "A" :text "body") "a"))
    (let ((n (rary-node "a")))
      (should (equal (list (rary-node-x n) (rary-node-y n) (rary-node-w n) (rary-node-h n))
                     '(0 0 220 110)))
      (should (eq (rary-node-format n) 'plain))
      (should (eq (rary-node-kind n) 'card)))
    (rary-update-node "a" :title "B" :color #xff0000 :data '(:k 1))
    (should (equal (rary-node-title (rary-node "a")) "B"))
    (should (equal (rary-node-data (rary-node "a")) '(:k 1)))
    (rary-move-node "a" 10 20)
    (should (equal (list (rary-node-x (rary-node "a")) (rary-node-y (rary-node "a"))) '(10 20)))
    (rary-add-node :id "b")
    (rary-raise-node "a")
    (should (equal (mapcar #'rary-node-id (rary-nodes)) '("b" "a")))
    (rary-delete-node "a")
    (should-not (rary-node "a"))
    (should (equal (mapcar #'rary-node-id (rary-nodes)) '("b")))
    ;; A bad value changes nothing.
    (should-error (rary-update-node "b" :title "ok" :x "bad") :type 'wrong-type-argument)
    (should (null (rary-node-title (rary-node "b"))))
    (should-error (rary-update-node "b" :nope 1))))

(ert-deftest rary-test-edge-add-update-delete ()
  (rary-test--with-board
    (rary-add-node :id "a")
    (rary-add-node :id "b")
    (rary-add-node :id "c")
    (should (equal (rary-add-edge "a" "b" :id "ab" :label "L") "ab"))
    (should (eq (rary-edge-kind (rary-edge "ab")) 'arrow))
    (rary-update-edge "ab" :kind 'dashed)
    (should (eq (rary-edge-kind (rary-edge "ab")) 'dashed))
    (rary-add-edge "b" "c" :id "bc")
    (should (= (length (rary-edges)) 2))
    (should (equal (mapcar #'rary-edge-id (rary-node-edges "a")) '("ab")))
    (rary-delete-edge "bc")
    (should-not (rary-edge "bc"))
    (should-error (rary-add-edge "a" "zz"))
    (should-error (rary-delete-edge "bc"))))

(ert-deftest rary-test-delete-node-removes-edges ()
  (rary-test--with-board
    (rary-add-node :id "a")
    (rary-add-node :id "b")
    (rary-add-node :id "c")
    (rary-add-edge "a" "b" :id "ab")
    (rary-add-edge "c" "a" :id "ca")
    (rary-add-edge "b" "c" :id "bc")
    (rary-delete-node "a")
    (should (equal (mapcar #'rary-edge-id (rary-edges)) '("bc")))))

(ert-deftest rary-test-errors ()
  (rary-test--with-board
    (rary-add-node :id "a")
    (should-error (rary-add-node :id "a"))
    (should-error (rary-move-node "zz" 0 0))
    (should-error (rary-update-node "zz"))
    (should-error (rary-delete-node "zz"))
    (should-error (rary-select '("zz"))))
  (with-temp-buffer
    (should-error (rary-add-node) :type 'user-error)))

(ert-deftest rary-test-generated-ids ()
  (rary-test--with-board
    (rary-add-node :id "n2")
    (should (equal (rary-add-node) "n1"))
    (should (equal (rary-add-node) "n3"))
    (should (string-prefix-p "e" (rary-add-edge "n1" "n2")))))

(ert-deftest rary-test-selection ()
  (rary-test--with-board
    (let ((count 0))
      (add-hook 'rary-selection-changed-hook (lambda () (cl-incf count)) nil t)
      (rary-add-node :id "a")
      (rary-add-node :id "b")
      (rary-add-edge "a" "b" :id "ab")
      (rary-select '("a" "b") '("ab"))
      (should (equal (rary-selected-nodes) '("a" "b")))
      (should (equal (rary-selected-edges) '("ab")))
      (rary-select '("a" "b") '("ab"))
      (should (= count 1))
      (rary-delete-node "b")
      (should (equal (rary-selected-nodes) '("a")))
      (should (equal (rary-selected-edges) nil))
      (should (= count 3))
      (rary-select nil)
      (should (null (rary-selected-nodes))))))

(ert-deftest rary-test-change-hooks ()
  (rary-test--with-board
    (let (calls)
      (add-hook 'rary-change-functions (lambda (&rest args) (push args calls)) nil t)
      (rary-add-node :id "a")
      (rary-add-node :id "b")
      (rary-add-edge "a" "b" :id "ab")
      (rary-move-node "a" 1 1)
      (rary-update-edge "ab" :label "x")
      (rary-clear)
      (should (equal (nreverse calls)
                     '((add node "a") (add node "b") (add edge "ab")
                       (update node "a") (update edge "ab")
                       (delete edge "ab") (delete node "a") (delete node "b"))))
      (should (null (rary-nodes))))))

(ert-deftest rary-test-boards-are-independent ()
  (let ((a (rary-board-create))
        (b (rary-board-create)))
    (unwind-protect
        (progn
          (should-not (equal (buffer-name a) (buffer-name b)))
          (with-current-buffer a
            (rary-add-node :id "x" :x 0 :y 0))
          (with-current-buffer b
            (should-not (rary-node "x"))
            (should-not (rary-hit 10 10))
            (rary-add-node :id "x" :x 500 :y 500))
          (with-current-buffer a
            (should (equal (rary-hit 10 10) '(node "x" body)))
            (should (= (rary-node-x (rary-node "x")) 0))))
      (kill-buffer a)
      (kill-buffer b))))

(ert-deftest rary-test-kill-frees-board ()
  (let* ((buf (rary-board-create))
         (board (buffer-local-value 'rary--board buf)))
    (kill-buffer buf)
    (should-error (rary-core-hit board 0 0 1))))

(ert-deftest rary-test-view ()
  (rary-test--with-board
    (rary-set-view 1 2 100)
    (should (equal (rary-view) '(1.0 2.0 4.0)))
    (rary-set-view 0 0 0.001)
    (should (equal (rary-view) '(0.0 0.0 0.1)))
    (rary-set-view 100 50 2)
    (should (equal (rary-pixel-to-world 20 10) '(110.0 . 55.0)))
    (rary-fit-view)
    (should (equal (rary-view) '(0.0 0.0 1.0)))))

(ert-deftest rary-test-hit ()
  (rary-test--with-board
    (rary-add-node :id "a" :x 0 :y 0 :w 100 :h 50)
    (rary-add-node :id "b" :x 300 :y 0 :w 100 :h 50)
    (rary-add-edge "a" "b" :id "ab")
    (should (equal (rary-hit 10 10) '(node "a" body)))
    (should (equal (rary-hit 200 28) '(edge "ab")))
    (should-not (rary-hit 200 300))
    (rary-select '("a"))
    (should (equal (rary-hit 100 25) '(node "a" port)))
    (should (equal (rary-hit 95 45) '(node "a" resize)))))

(ert-deftest rary-test-fit-height-and-format ()
  (rary-test--with-board
    (rary-add-node :id "a" :title "T" :text (string-join (make-list 80 "word") " "))
    (rary-node-fit-height "a")
    (should (> (rary-node-h (rary-node "a")) 110))
    (rary-add-node :id "u" :text "a & <b>" :format 'unknown)
    (should (equal (rary-format-plain (rary-node "u")) "a &amp; &lt;b&gt;"))))

(ert-deftest rary-test-batch-redraw ()
  (rary-test--with-board
    (rary-add-node :id "a")
    (should rary--timer)
    (should-not (rary-redraw))
    (should-not rary--timer)
    (rary-add-node :id "b")
    ;; The timer runs and does not fail without a graphic window.
    (accept-process-output nil 0.05)
    (should-not rary--timer)
    (should-not rary--dirty)
    (should (equal (rary-theme) rary--default-theme))))

(defun rary-test--state ()
  "Return a copy of the nodes in z-order and of the edges sorted by ID."
  (list (mapcar #'copy-rary-node (rary-nodes))
        (sort (mapcar #'copy-rary-edge (rary-edges))
              (lambda (a b) (string< (rary-edge-id a) (rary-edge-id b))))))

(ert-deftest rary-test-undo-redo ()
  (rary-test--with-board
    (rary-add-node :id "a" :x 0 :y 0 :w 100 :h 50 :title "A" :data '(:k 1))
    (rary-add-node :id "b" :x 300 :y 0 :w 100 :h 50 :color #x00ff00)
    (rary-add-node :id "c" :x 0 :y 300)
    (rary-add-edge "a" "b" :id "ab" :label "L" :kind 'dashed)
    (rary-add-edge "c" "a" :id "ca")
    (let ((s0 (rary-test--state))
          (calls 0))
      (add-hook 'rary-change-functions (lambda (&rest _) (cl-incf calls)) nil t)
      ;; Update, move and raise: one step each.
      (rary-update-node "a" :title "B" :w 150)
      (rary-move-node "b" 5 6)
      (rary-raise-node "a")
      (rary-update-edge "ab" :label "M")
      (rary-undo)
      (should (equal (rary-edge-label (rary-edge "ab")) "L"))
      (rary-undo)
      (should (equal (mapcar #'rary-node-id (rary-nodes)) '("a" "b" "c")))
      (rary-undo)
      (rary-undo)
      (should (equal (rary-test--state) s0))
      (should (> calls 4))
      ;; Redo all, then undo all again.
      (dotimes (_ 4) (rary-redo))
      (should (equal (rary-node-title (rary-node "a")) "B"))
      (should (equal (mapcar #'rary-node-id (rary-nodes)) '("b" "c" "a")))
      (should-error (rary-redo) :type 'user-error)
      (dotimes (_ 4) (rary-undo))
      (should (equal (rary-test--state) s0))
      ;; Delete a node in the middle of the z-order with its edges.
      (rary-delete-node "b")
      (should-not (rary-edge "ab"))
      (rary-undo)
      (should (equal (rary-test--state) s0))
      ;; The module has the node back at its place: "c" is above "b".
      (should (equal (rary-hit 310 10) '(node "b" body)))
      (rary-redo)
      (should-not (rary-node "b"))
      (rary-undo)
      ;; Undo of an add deletes the node.
      (rary-add-node :id "d")
      (rary-undo)
      (should-not (rary-node "d"))
      (should (equal (rary-test--state) s0)))))

(ert-deftest rary-test-undo-group-and-limit ()
  (rary-test--with-board
    (rary-add-node :id "a")
    (rary-add-node :id "b")
    (let ((s0 (rary-test--state)))
      (rary-undo-group
        (dotimes (i 50)
          (rary-move-node "a" i i)
          (rary-move-node "b" (- i) i))
        (rary-undo-group
          (rary-update-node "a" :title "T")))
      (should (equal (length rary--undo) 3))
      (rary-undo)
      (should (equal (rary-test--state) s0))
      ;; A new action clears the redo stack.
      (rary-move-node "a" 1 1)
      (should-error (rary-redo) :type 'user-error))
    (let ((rary-undo-limit 5))
      (dotimes (i 10) (rary-move-node "a" i 0))
      (should (= (length rary--undo) 5)))
    ;; Bulk mode and `rary-clear' do not record and empty the stacks.
    (let ((rary--bulk t))
      (rary-add-node :id "c"))
    (should (null rary--undo))
    (rary-move-node "a" 0 0)
    (rary-undo)
    (rary-clear)
    (should (null rary--undo))
    (should (null rary--redo))))

(ert-deftest rary-test-delete-selection ()
  (rary-test--with-board
    (rary-add-node :id "a")
    (rary-add-node :id "b")
    (rary-add-node :id "c")
    (rary-add-edge "a" "b" :id "ab")
    (rary-add-edge "b" "c" :id "bc")
    (rary-add-edge "c" "a" :id "ca")
    (let ((s0 (rary-test--state)))
      (rary-select '("a") '("bc"))
      (rary-delete-selection)
      (should (equal (mapcar #'rary-node-id (rary-nodes)) '("b" "c")))
      (should (null (rary-edges)))
      (should (null (rary-selected-nodes)))
      (rary-undo)
      (should (equal (rary-test--state) s0)))))

(ert-deftest rary-test-link ()
  (rary-test--with-board
    (rary-add-node :id "a")
    (rary-add-node :id "b")
    (rary-select '("b" "a"))
    (let ((id (rary-link)))
      (should (equal (rary-edge-from (rary-edge id)) "b"))
      (should (equal (rary-edge-to (rary-edge id)) "a")))
    (should-not (rary-link))
    (should (= (length (rary-edges)) 1))
    (rary-select '("a"))
    (should-not (rary-link))))

(ert-deftest rary-test-toggle-and-order ()
  (should (equal (rary--toggle "b" '("a")) '("a" "b")))
  (should (equal (rary--toggle "a" '("a" "b")) '("b")))
  (rary-test--with-board
    (dolist (id '("a" "b" "c")) (rary-add-node :id id))
    (rary-select '("c" "a" "b" "a"))
    (should (equal (rary-selected-nodes) '("c" "a" "b")))
    (rary-select-all)
    (should (equal (rary-selected-nodes) '("a" "b" "c")))
    (rary-select-none)
    (should (null (rary-selected-nodes)))
    (rary-select-next)
    (should (equal (rary-selected-nodes) '("a")))
    (rary-select-previous)
    (should (equal (rary-selected-nodes) '("c")))
    (rary-select-next)
    (should (equal (rary-selected-nodes) '("a")))))

(ert-deftest rary-test-nearest ()
  (let* ((mk (lambda (id x y) (make-rary-node :id id :x x :y y :w 100 :h 50)))
         (o (funcall mk "o" 0 0))
         (r (funcall mk "r" 400 20))
         (r2 (funcall mk "r2" 200 150))
         (u (funcall mk "u" 30 -300))
         (far (funcall mk "far" 300 -290))
         (nodes (list o r r2 u far)))
    ;; "r2" is nearer than "r" but at 37 degrees: still in the cone.
    (should (eq (rary--nearest o nodes 'right) r2))
    (should (eq (rary--nearest o nodes 'up) u))
    ;; "far" is at 44 degrees above the right direction of "u".
    (should (eq (rary--nearest u nodes 'right) far))
    (should-not (rary--nearest o nodes 'left))
    (should-not (rary--nearest o (list o) 'down))))

(ert-deftest rary-test-nodes-in-rect ()
  (let ((nodes (list (make-rary-node :id "a" :x 0 :y 0 :w 100 :h 50)
                     (make-rary-node :id "b" :x 200 :y 0 :w 100 :h 50)
                     (make-rary-node :id "c" :x 0 :y 200 :w 100 :h 50))))
    (should (equal (rary--nodes-in-rect nodes 90 40 210 60) '("a" "b")))
    ;; Corners in any order.
    (should (equal (rary--nodes-in-rect nodes 210 60 90 40) '("a" "b")))
    (should (equal (rary--nodes-in-rect nodes -10 -10 5 300) '("a" "c")))
    (should-not (rary--nodes-in-rect nodes 120 60 180 190))))

(ert-deftest rary-test-new-node ()
  (rary-test--with-board
    (let ((id (rary-new-node 100 100)))
      (should (equal (rary-node-title (rary-node id)) "New node"))
      ;; The default function centers the node on the point.
      (should (= (rary-node-x (rary-node id)) -10))
      (should (equal (rary-selected-nodes) (list id)))
      (rary-undo)
      (should-not (rary-nodes)))
    (let ((rary-new-node-function
           (lambda (x y) (rary-add-node :id "custom" :x x :y y :kind 'text))))
      (should (equal (rary-new-node 5 6) "custom"))
      (should (eq (rary-node-kind (rary-node "custom")) 'text))
      (should (= (rary-node-x (rary-node "custom")) 5)))))

(ert-deftest rary-test-reveal-and-nudge ()
  (rary-test--with-board
    (rary-add-node :id "a" :x 1000 :y 500 :w 100 :h 50)
    (rary-set-view 0 0 1)
    ;; The canvas is 1 x 1 pixel in batch: the node is larger than the
    ;; view, so the view shows its top left with the margin.
    (rary-reveal-node "a")
    (should (equal (rary-view) '(980.0 480.0 1.0)))
    (rary-select '("a"))
    (rary-nudge 'left)
    (rary-nudge 'down)
    (should (equal (list (rary-node-x (rary-node "a")) (rary-node-y (rary-node "a")))
                   '(990 510)))))

(provide 'rary-test)
;;; rary-test.el ends here
