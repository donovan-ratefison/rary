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

(provide 'rary-test)
;;; rary-test.el ends here
