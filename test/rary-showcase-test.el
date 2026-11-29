;;; rary-showcase-test.el --- Tests for rary-showcase  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run with `make test'.  The tests build graphs from small sources.

;;; Code:

(require 'ert)
(require 'rary-showcase)
(require 'rary-fx)

(defvar rary-showcase-test--evaluated nil
  "Set to t by the fixture source if something evaluates it.")

(defconst rary-showcase-test--source
  ";;; A fixture.  Nothing in it may run.
(setq rary-showcase-test--evaluated t)
(defun fx-main ()
  \"Start all.
Second line.\"
  (interactive)
  (fx-a 1)
  (mapc #'fx-b '(1 2))
  (list 'fx-c (fx-main)))
(defun fx-a (n)
  \"Do A with N.\"
  (when (> n 0) (fx--hidden (fx-b n))))
(defun fx-b (_n) \"Do B.\" (setq rary-showcase-test--evaluated t))
(defun fx-c () \"Never called, only quoted.\" nil)
(defmacro fx--hidden (form) \"Wrap FORM.\" form)
(defvar fx-var (fx-a 1))
(defun fx-alone () \"No calls.\" 42)"
  "Emacs Lisp source for the graph tests.")

(ert-deftest rary-showcase-test-definitions ()
  (let ((defs (rary-showcase--definitions rary-showcase-test--source)))
    (should (equal (mapcar #'car defs) '(fx-main fx-a fx-b fx-c fx--hidden fx-alone)))
    (should (equal (nth 1 (assq 'fx-main defs)) "Start all.\nSecond line."))
    (should (nth 3 (assq 'fx-main defs)))
    (should-not (nth 3 (assq 'fx-a defs)))
    ;; A body that is only a string has no docstring.
    (should-not (nth 1 (car (rary-showcase--definitions "(defun g () \"value\")"))))
    ;; A source that `read' cannot read to the end gives the forms before.
    (should (equal (mapcar #'car (rary-showcase--definitions "(defun ok () 1) (defun bad ("))
                   '(ok)))
    (should-not rary-showcase-test--evaluated)))

(ert-deftest rary-showcase-test-graph ()
  (let* ((graph (rary-showcase-graph (list (cons "fx.el" rary-showcase-test--source))))
         (names (mapcar #'car (car graph))))
    ;; Calls and #' references are edges, quoted data and self calls are not.
    (should (equal (sort (copy-sequence (cdr graph))
                         (lambda (a b) (string< (format "%s" a) (format "%s" b))))
                   '((fx-a . fx--hidden) (fx-a . fx-b) (fx-main . fx-a) (fx-main . fx-b))))
    ;; The nodes without edges are dropped.
    (should (equal names '(fx-main fx-a fx-b fx--hidden)))
    (should (equal (car (car graph)) '(fx-main "fx.el" "Start all.\nSecond line." t)))
    ;; The limit keeps the public names first.
    (should (equal (mapcar #'car (car (rary-showcase-graph
                                       (list (cons "fx.el" rary-showcase-test--source)) 3)))
                   '(fx-main fx-a fx-b)))
    (should-not rary-showcase-test--evaluated)))

(ert-deftest rary-showcase-test-chain-and-order ()
  (let ((nodes '((a "f" nil t) (b "f" nil nil) (c "f" nil nil) (d "f" nil nil)
                 (e "f" nil nil) (f "f" nil nil) (z "f" nil t)))
        (edges '((a . b) (b . c) (c . d) (d . e) (e . f) (f . b) (z . a))))
    ;; The longest simple path from a command, at most 7 nodes.
    (should (equal (rary-showcase--chain nodes edges) '(z a b c d e f)))
    (should (equal (rary-showcase--order nodes edges 'c)
                   '((c) (b . c) (d . c) (a . b) (f . b) (e . d) (z . a))))))

(ert-deftest rary-showcase-test-own-sources ()
  ;; The film reads the sources of rary and finds a walk.
  (let* ((graph (rary-showcase-graph (rary-showcase--sources)))
         (chain (rary-showcase--chain (car graph) (cdr graph))))
    (should (<= 60 (length (car graph)) rary-showcase--limit))
    (should (<= 5 (length chain) 7))
    (should (cl-every (lambda (n) (assq n (car graph))) chain))))

;; The film shows the hover effects and a magnetic link with public
;; entry points: no real pointer moves.
(ert-deftest rary-showcase-test-hover-and-link ()
  (let ((buf (rary-board-create "*rary-showcase-test*")))
    (unwind-protect
        (with-current-buffer buf
          (rary-add-node :id "a" :x 0 :y 0 :w 260 :h 80)
          (rary-add-node :id "b" :x 600 :y 120 :w 260 :h 80)
          (rary-add-node :id "c" :x 0 :y 400 :w 260 :h 80)
          (rary-add-node :id "d" :x 600 :y 520 :w 260 :h 80)
          ;; A card in the corridor of C and D: that pair is not free.
          (rary-add-node :id "m" :x 350 :y 450 :w 100 :h 80)
          (rary-add-edge "a" "c")
          (should (equal (rary-showcase--link-pair) '("a" . "b")))
          ;; The hover lifts the card and puts its connections in focus.
          (rary-showcase--hover "a")
          (should (= (rary-fx-value '(node "a" . lift)) 1.0))
          (should (equal rary-fx--focus "a"))
          (rary-showcase--hover nil)
          (should (= (rary-fx-value '(node "a" . lift)) 0.0))
          (should-not rary-fx--focus)
          ;; The link drag ends on B and adds a step edge.
          (rary-select '("a"))
          (let* ((rary-default-edge-kind 'step)
                 (id (rary-showcase--link-release (rary-showcase--link "a" "b" 1.3) "b")))
            (should id)
            (should (equal (rary-edge-from (rary-edge id)) "a"))
            (should (equal (rary-edge-to (rary-edge id)) "b"))
            (should (eq (rary-edge-kind (rary-edge id)) 'step)))
          (should-not (rary-showcase--link-pair)))
      (kill-buffer buf))))

(provide 'rary-showcase-test)
;;; rary-showcase-test.el ends here
