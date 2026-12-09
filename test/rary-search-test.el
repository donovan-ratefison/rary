;;; rary-search-test.el --- Tests for the board search and the echo  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run with `make test'.  The tests run in batch: no board is shown.
;; A keyboard macro drives the minibuffer of `rary-search'.

;;; Code:

(require 'ert)
(require 'rary)

(defmacro rary-search-test--with-board (&rest body)
  "Run BODY in a new board with four nodes, shown in the selected window.
In reading order: \"b\" (0, 10), \"a\" (300, 0), \"c\" (0, 200), \"d\"
\(300, 200).  \"b\" and \"c\" contain \"parser\"."
  (declare (indent 0))
  `(let ((buf (rary-board-create "*rary-search-test*"))
         (rary-search-history nil))
     (unwind-protect
         (save-window-excursion
           (set-window-buffer (selected-window) buf)
           (with-current-buffer buf
             (rary-add-node :id "a" :title "Alpha" :x 300 :y 0)
             (rary-add-node :id "b" :title "Beta parser" :x 0 :y 10)
             (rary-add-node :id "c" :text "\n  Fix the Parser\nmore" :x 0 :y 200)
             (rary-add-node :id "d" :title "Delta" :x 300 :y 200)
             ,@body))
       (kill-buffer buf))))

(ert-deftest rary-search-test-reading-order ()
  "The rows go from top to bottom; a row goes from left to right."
  (rary-search-test--with-board
    (should (equal (mapcar #'rary-node-id (rary--reading-order (rary-nodes)))
                   '("b" "a" "c" "d")))
    ;; 41 units below the top of the row: a new row.
    (rary-move-node "a" 300 51)
    (should (equal (mapcar #'rary-node-id (rary--reading-order (rary-nodes)))
                   '("b" "a" "c" "d")))
    (rary-move-node "b" 400 10)
    (should (equal (mapcar #'rary-node-id (rary--reading-order (rary-nodes)))
                   '("b" "a" "c" "d")))
    (rary-move-node "a" 300 50)
    (should (equal (mapcar #'rary-node-id (rary--reading-order (rary-nodes)))
                   '("a" "b" "c" "d")))))

(ert-deftest rary-search-test-matches-case ()
  "Lower case ignores the case; an upper-case letter makes it sensitive."
  (rary-search-test--with-board
    (let ((case-fold-search t))
      (should (equal (rary--search-matches "parser") '("b" "c")))
      (should (equal (rary--search-matches "Parser") '("c")))
      (should (equal (rary--search-matches "more") '("c")))
      (should-not (rary--search-matches ""))
      (should-not (rary--search-matches "zzz")))
    (let ((case-fold-search nil))
      (should (equal (rary--search-matches "parser") '("b"))))))

(ert-deftest rary-search-test-first-match ()
  "The search selects the first match in reading order; RET keeps it."
  (rary-search-test--with-board
    (rary-select '("d"))
    (execute-kbd-macro (kbd "C-s p a r s e r RET"))
    (should (equal (rary-selected-nodes) '("b")))
    (should (equal rary-search-history '("parser")))))

(ert-deftest rary-search-test-reads-input ()
  "The search reads the minibuffer input, not the text of the board buffer."
  (rary-search-test--with-board
    (execute-kbd-macro (kbd "C-s a l p RET"))
    (should (equal (rary-selected-nodes) '("a")))))

(ert-deftest rary-search-test-next-and-wrap ()
  "C-s goes to the next match and wraps; C-r goes back."
  (rary-search-test--with-board
    (execute-kbd-macro (kbd "C-s p a r C-s RET"))
    (should (equal (rary-selected-nodes) '("c")))
    (execute-kbd-macro (kbd "C-s p a r C-s C-s RET"))
    (should (equal (rary-selected-nodes) '("b")))
    (execute-kbd-macro (kbd "C-s p a r C-r RET"))
    (should (equal (rary-selected-nodes) '("c")))
    ;; The backward search starts at the last match.
    (execute-kbd-macro (kbd "C-r p a r RET"))
    (should (equal (rary-selected-nodes) '("c")))
    ;; C-s with an empty input uses the last search string.
    (execute-kbd-macro (kbd "C-s C-s RET"))
    (should (equal (rary-selected-nodes) '("b")))))

(ert-deftest rary-search-test-step ()
  "The step wraps at the two ends."
  (rary-search-test--with-board
    (let ((rary--search-board (current-buffer))
          (rary--search-matches '("b" "c" "d"))
          (rary--search-index 0))
      (rary--search-step 3)
      (should (= rary--search-index 0))
      (rary--search-step -1)
      (should (= rary--search-index 2))
      (should (equal (rary-selected-nodes) '("d")))
      (should (equal (rary--search-status "x") " [3/3] Delta"))
      (rary--search-step 3)
      (should (equal (rary--search-status "x") " [1/3] Beta parser"))
      (setq rary--search-matches nil)
      (should (equal (rary--search-status "x") " [no match]"))
      (should (equal (rary--search-status "") "")))))

(ert-deftest rary-search-test-quit-restores ()
  "C-g puts back the selection and the view of before the search."
  (rary-search-test--with-board
    (rary-select '("d") nil)
    (rary-set-view 10 20 1.0)
    (condition-case nil (execute-kbd-macro (kbd "C-s p a r C-g")) (quit nil))
    (should (equal (rary-selected-nodes) '("d")))
    (should (equal (take 2 (rary-view)) '(10.0 20.0)))
    (should-not rary--search-board)))

(ert-deftest rary-search-test-keys ()
  (should (eq (keymap-lookup rary-mode-map "C-s") #'rary-search))
  (should (eq (keymap-lookup rary-mode-map "C-r") #'rary-search-backward))
  (should (eq (lookup-key rary-mode-map [remap isearch-forward]) #'rary-search))
  (should (eq (lookup-key rary-mode-map [remap isearch-backward]) #'rary-search-backward))
  (should (eq (keymap-lookup rary-search-map "C-s") #'rary-search-next))
  (should (eq (keymap-lookup rary-search-map "C-r") #'rary-search-previous)))

(ert-deftest rary-search-test-menu ()
  "The background menu has the search."
  (rary-search-test--with-board
    (should (eq (lookup-key (rary-context-menu nil 0 0) [search]) #'rary-search))))

(ert-deftest rary-search-test-echo-text ()
  "One node gives its label, two give a count, none gives nil."
  (rary-search-test--with-board
    (rary-select '("a"))
    (should (equal (rary--selection-echo) "Alpha"))
    ;; No title: the first non-empty line of the text.
    (rary-select '("c"))
    (should (equal (rary--selection-echo) "Fix the Parser"))
    (rary-select '("a" "b" "d"))
    (should (equal (rary--selection-echo) "3 selected"))
    (rary-select nil)
    (should-not (rary--selection-echo))
    (rary-add-node :id "e")
    (rary-select '("e"))
    (should-not (rary--selection-echo))))

(ert-deftest rary-search-test-echo-message ()
  "The hook shows the text, not in *Messages*, and not when the option is nil."
  (rary-search-test--with-board
    (let (shown)
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (list (apply #'format fmt args) message-log-max) shown))))
        (rary-select '("a"))
        (should (equal shown '(("Alpha" nil))))
        (rary-select nil)
        (should (= (length shown) 1))
        (let ((rary-echo-selection nil))
          (rary-select '("b")))
        (should (= (length shown) 1))
        (let ((rary--search-board (current-buffer)))
          (rary-select '("d")))
        (should (= (length shown) 1))))))

;;; rary-search-test.el ends here
