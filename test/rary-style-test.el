;;; rary-style-test.el --- Tests of the node styles  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run in batch: the :style key of the nodes, its check, its save in a
;; board file, its undo and the calls to the module.

;;; Code:

(require 'ert)
(require 'rary)
(require 'rary-file)

(declare-function rary-core-set-node-style "rary-core" (board id style))

(defmacro rary-style-test--with-board (&rest body)
  "Run BODY in a new board buffer, then kill the buffer."
  (declare (indent 0))
  `(let ((buf (rary-board-create "*rary-style-test*")))
     (unwind-protect
         (with-current-buffer buf ,@body)
       (kill-buffer buf))))

(defmacro rary-style-test--spy (var &rest body)
  "Run BODY and push the ID and the style vector of each module style call on VAR."
  (declare (indent 1))
  `(let ((real (symbol-function 'rary-core-set-node-style)))
     (cl-letf (((symbol-function 'rary-core-set-node-style)
                (lambda (board id style) (push (list id style) ,var) (funcall real board id style))))
       ,@body)))

(defconst rary-style-test--urgent
  '(:outline rail :halo t :mark sticker :icon exclamation :color "#f43f5e")
  "The urgent preset of the Toko tag styles.")

(ert-deftest rary-style-test-keys-are-checked ()
  (rary-style-test--with-board
    (rary-add-node :id "a" :style rary-style-test--urgent)
    (rary-add-node :id "b" :style '(:silhouette tab :label "ref" :outline double :color #xf97316))
    (rary-add-node :id "c" :style '(:stack 7 :mark badge :label "7 cards" :presence raised))
    (rary-add-node :id "d" :style '(:surface hatched :presence faded :silhouette nil))
    (should (equal (rary-node-style (rary-node "a")) rary-style-test--urgent))
    (dolist (bad '((:shape note) (:silhouette circle) (:mark sticker :icon heart) (:stack 1)
                   (:stack 2.5) (:color "#12345") (:color "red") (:color -1) (:label 3)
                   (:outline) "note" 3))
      (should-error (rary-add-node :id "x" :style bad) :type 'wrong-type-argument)
      (should-error (rary-update-node "a" :style bad) :type 'wrong-type-argument)
      (should-not (rary-node "x"))
      (should (equal (rary-node-style (rary-node "a")) rary-style-test--urgent)))
    ;; The module vector: names as strings, the icon file, the color as an integer.
    (let ((v (rary--style-vector rary-style-test--urgent)))
      (should (equal (aref v 1) "rail"))
      (should (eq (aref v 2) t))
      (should (equal (aref v 3) "sticker"))
      (should (file-exists-p (aref v 4)))
      (should (equal (aref v 9) #xf43f5e)))
    (dolist (icon (alist-get :icon rary--style-values))
      (should (file-exists-p (aref (rary--style-vector (list :mark 'stamp :icon icon)) 4))))
    ;; The module reads all the icons.
    (dolist (icon (alist-get :icon rary--style-values))
      (should (eq (rary-core-set-node-style rary--board "a" (rary--style-vector (list :mark 'stamp :icon icon))) t)))
    (should-error (rary-core-set-node-style rary--board "a" ["circle" nil nil nil nil nil nil nil nil nil]))
    (should-error (rary-core-set-node-style rary--board "nope" nil))))

(ert-deftest rary-style-test-module-calls ()
  (rary-style-test--with-board
    (let (calls)
      (rary-style-test--spy calls
        ;; A node without a style makes no call.
        (rary-add-node :id "a")
        (should-not calls)
        (rary-add-node :id "b" :style '(:silhouette note))
        (should (equal calls '(("b" ["note" nil nil nil nil nil nil nil nil nil]))))
        (setq calls nil)
        (rary-add-nodes '((:id "c" :style (:presence struck)) (:id "d")))
        (should (equal (mapcar #'car calls) '("c")))
        ;; A change of style is a box change: no new node vector.
        (setq calls nil)
        (let (puts)
          (cl-letf* ((real (symbol-function 'rary-core-put-node))
                     ((symbol-function 'rary-core-put-node) (lambda (b n) (push n puts) (funcall real b n))))
            (rary-update-node "a" :style '(:mark stamp :icon check)))
          (should-not puts))
        (pcase-let ((`(,id ,v) (car calls)))
          (should (equal id "a"))
          (should (equal (aref v 3) "stamp"))
          (should (string-suffix-p "icons/marks/check.svg" (aref v 4))))
        ;; No style: nil to the module.
        (rary-update-node "a" :style nil)
        (should (equal (car calls) '("a" nil)))))))

(ert-deftest rary-style-test-undo ()
  (rary-style-test--with-board
    (rary-add-node :id "a" :style '(:silhouette ticket))
    (rary-update-node "a" :style rary-style-test--urgent)
    (rary-update-node "a" :style nil)
    (should-not (rary-node-style (rary-node "a")))
    (rary-undo)
    (should (equal (rary-node-style (rary-node "a")) rary-style-test--urgent))
    (rary-undo)
    (should (equal (rary-node-style (rary-node "a")) '(:silhouette ticket)))
    (rary-redo)
    (should (equal (rary-node-style (rary-node "a")) rary-style-test--urgent))
    ;; Delete and undo: the style comes back, in the module too.
    (let (calls)
      (rary-style-test--spy calls
        (rary-delete-node "a")
        (rary-undo))
      (should (equal (rary-node-style (rary-node "a")) rary-style-test--urgent))
      (should (assoc "a" calls)))))

(ert-deftest rary-style-test-board-file ()
  (let* ((dir (make-temp-file "rary-style-test-" t))
         (file (expand-file-name "s.rary" dir)))
    (unwind-protect
        (progn
          (rary-style-test--with-board
            (rary-add-node :id "a" :style rary-style-test--urgent)
            (rary-add-node :id "b" :style '(:silhouette tab :label "ref" :outline double :color #xf97316 :halo nil))
            (rary-add-node :id "c" :style '(:stack 7 :mark badge :label "7 cards"))
            (rary-add-node :id "d")
            (rary-file-write file))
          (with-temp-buffer
            (insert-file-contents file)
            (should (search-forward "\"style\":{\"outline\":\"rail\",\"halo\":true,\"mark\":\"sticker\",\"icon\":\"exclamation\",\"color\":\"#f43f5e\"}" nil t))
            (should (= (how-many "\"style\"" (point-min) (point-max)) 3)))
          (rary-style-test--with-board
            (let (calls)
              (rary-style-test--spy calls
                (rary-file-read file))
              (should (equal (rary-node-style (rary-node "a")) rary-style-test--urgent))
              (should (equal (rary-node-style (rary-node "b")) '(:silhouette tab :label "ref" :outline double :color #xf97316)))
              (should (equal (rary-node-style (rary-node "c")) '(:stack 7 :mark badge :label "7 cards")))
              (should-not (rary-node-style (rary-node "d")))
              (should (equal (cadr (assoc "c" calls)) [nil nil nil "badge" nil "7 cards" nil nil 7 nil]))))
          ;; A bad style in a file: an error that names it, and the board does not change.
          (dolist (style '("{\"shape\":\"note\"}" "{\"silhouette\":\"circle\"}" "{\"stack\":1}" "[1]" "\"note\""))
            (write-region (format "{\"rary\": 1, \"nodes\": [{\"id\": \"a\", \"x\": 0, \"y\": 0, \"w\": 1, \"h\": 1, \"style\": %s}]}" style)
                          nil file nil 'silent)
            (rary-style-test--with-board
              (rary-add-node :id "keep")
              (should-error (rary-file-read file) :type 'user-error)
              (should (rary-node "keep")))))
      (delete-directory dir t))))

(provide 'rary-style-test)

;;; rary-style-test.el ends here
