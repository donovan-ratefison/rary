;;; rary-deps.el --- The require graph of Emacs Lisp files  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; An example client of rary.  `rary-deps' shows the Elisp files of a
;; directory and the libraries that they require.  The default
;; directory is the directory of rary.
;;
;;   emacs -Q -L . -l examples/rary-deps.el -f rary-deps
;;
;; - A blue card is a file of the directory, with the summary line of
;;   its header.  A gray card is a library from outside the directory.
;; - A solid arrow is a `require' at the top level: the file loads the
;;   library when it loads.  A dashed arrow is an optional or a late
;;   `require': with the NOERROR argument, or inside a function.
;;
;; The files are read with `read'.  They are never loaded or evaluated.
;; RET or a double click on a blue card visits the file.

;;; Code:

(require 'rary)
(require 'lisp-mnt)

(defun rary-deps-scan-file (file)
  "Return (SUMMARY PROVIDES REQUIRES) for the Emacs Lisp FILE.
Read the forms with `read' and never evaluate them.  PROVIDES is a list
of features, REQUIRES a list of (FEATURE . HARD).  HARD is non-nil for
a `require' at the top level without the NOERROR argument."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((summary (lm-summary)) provides requires)
      (cl-labels ((walk (f top)
                    (pcase f
                      (`(provide ',(and feature (pred symbolp)) . ,_) (push feature provides))
                      (`(require ',(and feature (pred symbolp)) . ,rest)
                       (push (cons feature (and top (not (cadr rest)))) requires)))
                    (unless (eq (car-safe f) 'quote)
                      (while (consp f)
                        (walk (car f) nil)
                        (setq f (cdr f))))))
        (goto-char (point-min))
        (condition-case nil
            (while t (walk (read (current-buffer)) t))
          ;; The end of the file, or a form that `read' cannot read.
          (error nil)))
      (list summary provides (nreverse requires)))))

(defun rary-deps-build (dir)
  "Fill the current board with the require graph of the Elisp files of DIR."
  (let* ((files (directory-files dir t "\\`[^.#].*\\.el\\'"))
         (scans (mapcar #'rary-deps-scan-file files))
         (owner (make-hash-table :test #'eq))
         (edges (make-hash-table :test #'equal))
         (k 0))
    (cl-loop for file in files for (summary provides) in scans
             for angle = (* (cl-incf k) 2.39996)
             do (rary-add-node :id file :title (file-name-nondirectory file) :text summary
                               :x (* 400 (cos angle)) :y (* 400 (sin angle)) :w 240 :h 80
                               :color (cdr (assoc "Blue" rary-colors)))
             (dolist (feature provides) (puthash feature file owner)))
    (cl-loop for file in files for (_ _ requires) in scans
             do (pcase-dolist (`(,feature . ,hard) requires)
                  (let ((to (or (gethash feature owner) (symbol-name feature))))
                    (unless (or (equal to file) (rary-node to))
                      (rary-add-node :id to :title to :w 140 :h 40 :x (* 15 (cl-incf k))
                                     :color (cdr (assoc "Gray" rary-colors))))
                    (unless (equal to file)
                      (let ((key (cons file to)))
                        (puthash key (or hard (gethash key edges)) edges))))))
    (maphash (lambda (key hard)
               (rary-add-edge (car key) (cdr key) :kind (if hard 'arrow 'dashed)))
             edges)
    (let ((rary-animate nil))
      (rary-layout))))

;;;###autoload
(defun rary-deps (&optional dir)
  "Show the require graph of the Emacs Lisp files of DIR on a new board.
DIR defaults to the directory of rary.  With a prefix argument, ask for it."
  (interactive (list (and current-prefix-arg (read-directory-name "Directory: "))))
  (let ((board (rary-board-create "*rary deps*")))
    (with-current-buffer board
      (rary-deps-build (or dir (file-name-directory (locate-library "rary"))))
      (setq-local rary-node-activate-functions
                  (list (lambda (id) (when (file-exists-p id) (find-file-other-window id))))))
    (pop-to-buffer-same-window board)
    (redisplay)
    (rary-fit-view)
    board))

(provide 'rary-deps)
;;; rary-deps.el ends here
