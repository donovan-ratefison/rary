;;; rary-module-test.el --- Tests for rary-install-module  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run with `make test'.  The release is a directory behind a file URL.

;;; Code:

(require 'ert)
(require 'rary)

(defmacro rary-module-test--with-release (data sum &rest body)
  "Run BODY with a release that holds DATA and the checksum SUM.
When SUM is nil, use the true checksum of DATA.  When DATA is nil,
the release has no module.  BODY runs with `rary--directory' bound to
an empty directory."
  (declare (indent 2))
  `(let* ((root (make-temp-file "rary-release" t))
          (rary--directory (file-name-as-directory (make-temp-file "rary-pkg" t)))
          (rary-module-release-url (concat "file://" root "/v%s/"))
          (dir (expand-file-name (concat "v" rary-version) root))
          (name (format "rary-core-%s-linux-gnu.so"
                        (car (split-string system-configuration "-")))))
     (unwind-protect
         (progn
           (make-directory dir)
           (when ,data
             (let ((coding-system-for-write 'no-conversion))
               (write-region ,data nil (expand-file-name name dir) nil 'silent)
               (write-region (concat (or ,sum (secure-hash 'sha256 ,data)) "  " name "\n")
                             nil (expand-file-name (concat name ".sha256") dir) nil 'silent)))
           ,@body)
       (delete-directory root t)
       (delete-directory rary--directory t))))

(defconst rary-module-test--data (unibyte-string 10 0 13 10 10 127 69 76 70 255)
  "Bytes of a fake module: a newline first, a NUL, CR LF, a blank line.")

(ert-deftest rary-module-test-install ()
  (rary-module-test--with-release rary-module-test--data nil
    (rary-install-module)
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally
       (expand-file-name (concat "rary-core" module-file-suffix) rary--directory))
      (should (equal (buffer-string) rary-module-test--data)))))

(ert-deftest rary-module-test-bad-checksum ()
  (rary-module-test--with-release rary-module-test--data (make-string 64 ?0)
    (should (string-match-p "checksum"
                            (cadr (should-error (rary-install-module) :type 'user-error))))
    (should-not (directory-files rary--directory nil "rary-core"))))

(ert-deftest rary-module-test-no-release ()
  (rary-module-test--with-release nil nil
    (should (string-match-p "rary-build-module"
                            (cadr (should-error (rary-install-module) :type 'user-error))))))

(provide 'rary-module-test)
;;; rary-module-test.el ends here
