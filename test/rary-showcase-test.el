;;; rary-showcase-test.el --- Tests for rary-showcase  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run with `make test'.  The tests build graphs from small sources.

;;; Code:

(require 'ert)
(require 'rary-showcase)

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

(provide 'rary-showcase-test)
;;; rary-showcase-test.el ends here
