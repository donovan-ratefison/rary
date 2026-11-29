;;; rary-image-test.el --- Tests for rary-image  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run with `make test'.  A fake clipboard replaces `gui-get-selection'.

;;; Code:

(require 'ert)
(require 'rary)
(require 'rary-file)
(require 'rary-image)
(require 'image-converter)
(require 'url-util)

(defconst rary-image-test--png
  (base64-decode-string
   "iVBORw0KGgoAAAANSUhEUgAAAAQAAAACCAYAAAB/qH1jAAAAEklEQVR4nGNQSLjwHxkzoAsAAC31EnmXAbOhAAAAAElFTkSuQmCC")
  "A PNG image of 4 x 2 pixels.")

(defmacro rary-image-test--with-dir (&rest body)
  "Run BODY with `dir' bound to a new temporary directory, then delete it."
  (declare (indent 0))
  `(let ((dir (file-name-as-directory (make-temp-file "rary-image-test-" t))))
     (unwind-protect (progn ,@body)
       (delete-directory dir t))))

(defmacro rary-image-test--with-board (&rest body)
  "Run BODY in a new board shown in the selected window, then kill it."
  (declare (indent 0))
  `(let ((buf (rary-board-create "*rary-image-test*"))
         (old (window-buffer))
         (rary-animate nil))
     (unwind-protect
         (progn (switch-to-buffer buf)
                ,@body)
       (switch-to-buffer old)
       (kill-buffer buf))))

(defun rary-image-test--png-file (dir &optional name)
  "Write the test PNG in DIR as NAME (default t.png) and return its name."
  (let ((file (expand-file-name (or name "t.png") dir)))
    (rary-image--write rary-image-test--png file)
    file))

(defun rary-image-test--svg-file (dir w h)
  "Write an SVG of W x H units in DIR and return its name."
  (let ((file (expand-file-name (format "s%dx%d.svg" w h) dir)))
    (write-region (format "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 %d %d\"><rect width=\"%d\" height=\"%d\"/></svg>" w h w h)
                  nil file nil 'silent)
    file))

(defmacro rary-image-test--clipboard (targets values &rest body)
  "Run BODY with a fake clipboard of another program.
TARGETS is the vector of targets and VALUES an alist (TYPE . VALUE)."
  (declare (indent 2))
  `(cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
             ((symbol-function 'gui-backend-selection-owner-p) (lambda (&rest _) nil))
             ((symbol-function 'gui-get-selection)
              (lambda (_sel type) (if (eq type 'TARGETS) ,targets (alist-get type ,values)))))
     ,@body))

(defun rary-image-test--box (id)
  "Return (X Y W H) of node ID."
  (let ((n (rary-node id)))
    (list (rary-node-x n) (rary-node-y n) (rary-node-w n) (rary-node-h n))))

(ert-deftest rary-image-test-insert ()
  (rary-image-test--with-dir
    (rary-image-test--with-board
      ;; An SVG of 800 x 400: 480 on the long side, centered on the point.
      (let* ((svg (rary-image-test--svg-file dir 800 400))
             (id (rary-insert-image svg 1000 1000))
             (n (rary-node id)))
        (should (eq (rary-node-kind n) 'image))
        (should (equal (rary-image-test--box id) '(760 880 480 240)))
        (should (equal (rary-selected-nodes) (list id)))
        ;; The board has no file: the image is a copy in a temporary directory.
        (should (string-prefix-p (file-truename temporary-file-directory)
                                 (file-truename (rary-node-image n))))
        (should-not (equal (rary-node-image n) svg))
        (should (file-exists-p (rary-node-image n)))
        (rary-undo)
        (should-not (rary-node id)))
      ;; A small PNG grows to 96 on its long side, with its proportions.
      (let ((id (rary-insert-image (rary-image-test--png-file dir) 0 0)))
        (should (equal (rary-image-test--box id) '(-48 -24 96 48))))
      ;; Not an image, a missing file, bad PNG data.
      (write-region "x" nil (expand-file-name "a.txt" dir))
      (should-error (rary-insert-image (expand-file-name "a.txt" dir)) :type 'user-error)
      (should-error (rary-insert-image (expand-file-name "no.png" dir)) :type 'user-error)
      (write-region "not a png" nil (expand-file-name "bad.png" dir))
      (should-error (rary-insert-image (expand-file-name "bad.png" dir)) :type 'user-error))))

(ert-deftest rary-image-test-convert ()
  (rary-image-test--with-dir
    (rary-image-test--with-board
      (let ((jpg (expand-file-name "p.jpg" dir)))
        (write-region "x" nil jpg)
        ;; Without a converter, a clear message.
        (cl-letf (((symbol-function 'image-convert-p) (lambda (&rest _) nil)))
          (should (string-match-p "PNG and SVG"
                                  (cadr (should-error (rary-insert-image jpg) :type 'user-error)))))
        ;; With a converter, the PNG data goes in the assets directory.
        (cl-letf (((symbol-function 'image-convert-p) (lambda (&rest _) t))
                  ((symbol-function 'image-convert) (lambda (&rest _) rary-image-test--png)))
          (let ((id (rary-insert-image jpg 0 0)))
            (should (equal (file-name-nondirectory (rary-node-image (rary-node id))) "p.png"))
            (should (equal (rary-image-test--box id) '(-48 -24 96 48)))))
        ;; A converter that fails gives a clear message.
        (cl-letf (((symbol-function 'image-convert-p) (lambda (&rest _) t))
                  ((symbol-function 'image-convert) (lambda (&rest _) (error "Bad data"))))
          (should (string-match-p "Cannot convert p.jpg: Bad data"
                                  (cadr (should-error (rary-insert-image jpg) :type 'user-error)))))))))

(ert-deftest rary-image-test-paste-png ()
  (rary-image-test--with-board
    (rary-image-test--clipboard [TARGETS image/png] `((image/png . ,rary-image-test--png))
      (let* ((ids (rary-image-yank 100 100))
             (file (rary-node-image (rary-node (car ids)))))
        (should (= (length ids) 1))
        (should (string-match-p "/pasted-[0-9]+-[0-9]+\\.png\\'" file))
        (should (equal (with-temp-buffer (set-buffer-multibyte nil)
                                         (insert-file-contents-literally file) (buffer-string))
                       rary-image-test--png))
        (should (equal (rary-image-test--box (car ids)) '(52 76 96 48)))
        ;; A second paste gets another file.
        (let ((ids2 (rary-image-yank 100 100)))
          (should-not (equal (rary-node-image (rary-node (car ids2))) file)))
        (rary-undo)
        (rary-undo)
        (should-not (rary-nodes))))
    ;; Data that is not a PNG image.
    (rary-image-test--clipboard [image/png] '((image/png . "GIF89a........"))
      (should-error (rary-image-yank) :type 'user-error))))

(ert-deftest rary-image-test-paste-files ()
  (rary-image-test--with-dir
    (let ((png (rary-image-test--png-file dir "a b.png"))
          (svg (rary-image-test--svg-file dir 100 200)))
      (rary-image-test--with-board
        ;; A URI list: two images and a text file, which is not an image.
        (rary-image-test--clipboard [text/uri-list]
            `((text/uri-list . ,(concat "file://" (url-hexify-string png url-path-allowed-chars) "\r\n"
                                        "file://" svg "\r\nfile:///etc/passwd\r\n")))
          (let ((ids (rary-image-yank 0 0)))
            (should (= (length ids) 2))
            (should (equal (rary-selected-nodes) ids))
            ;; One undo step for both.
            (rary-undo)
            (should-not (rary-nodes))))
        ;; The copied files of a file manager.
        (rary-image-test--clipboard [x-special/gnome-copied-files]
            `((x-special/gnome-copied-files . ,(concat "copy\nfile://" svg)))
          (should (= (length (rary-image-yank 0 0)) 1)))
        ;; The name of an image file as text.
        (rary-image-test--clipboard [UTF8_STRING] `((UTF8_STRING . ,(concat svg "\n")))
          (should (= (length (rary-image-yank 0 0)) 1)))))))

(ert-deftest rary-image-test-paste-text-keeps-node-paste ()
  (rary-image-test--with-board
    (rary-add-node :id "a" :title "A")
    (rary-select '("a"))
    (let ((rary--clipboard nil))
      (rary-copy)
      ;; Text of another program that is not an image file: paste the nodes.
      (rary-image-test--clipboard [UTF8_STRING] '((UTF8_STRING . "/etc/passwd"))
        (should (= (length (rary-image-yank)) 1)))
      (rary-image-test--clipboard [UTF8_STRING] '((UTF8_STRING . "Some text"))
        (should (= (length (rary-image-yank)) 1)))
      ;; Emacs owns the clipboard (after `rary-copy'): paste the nodes,
      ;; even when the clipboard has an image target.
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                ((symbol-function 'gui-backend-selection-owner-p) (lambda (&rest _) t))
                ((symbol-function 'gui-get-selection) (lambda (&rest _) (error "Not read"))))
        (should (= (length (rary-image-yank)) 1)))
      (should (= (length (rary-nodes)) 4))
      (should-not (cl-some #'rary-node-image (rary-nodes))))))

(ert-deftest rary-image-test-board-file-assets ()
  (rary-image-test--with-dir
    (let ((png (rary-image-test--png-file dir "outside.png"))
          (board (expand-file-name "b/plan.rary" dir))
          temp)
      (make-directory (expand-file-name "b" dir))
      ;; A board with no file: the first save moves the images to plan.rary.assets.
      (rary-image-test--with-board
        (let ((id (rary-insert-image png 0 0)))
          (setq temp (rary-node-image (rary-node id)))
          (rary-file-write board)
          (should (equal (rary-node-image (rary-node id))
                         (expand-file-name "b/plan.rary.assets/outside.png" dir)))
          ;; The board file has the relative name.
          (should (string-search "\"image\":\"plan.rary.assets/outside.png\""
                                 (with-temp-buffer (insert-file-contents board) (buffer-string))))
          ;; The move is not an undo step.
          (rary-undo)
          (should-not (rary-node id))))
      ;; The temporary directory goes with the board buffer.
      (should-not (file-exists-p temp))
      ;; A board that visits a file puts new images in its assets directory.
      (let ((buf (find-file-noselect board)))
        (unwind-protect
            (with-current-buffer buf
              (should (equal (rary-node-image (car (rary-nodes)))
                             (expand-file-name "b/plan.rary.assets/outside.png" dir)))
              (let ((id (rary-insert-image png 0 0)))
                (should (equal (rary-node-image (rary-node id))
                               (expand-file-name "b/plan.rary.assets/outside-1.png" dir))))
              ;; An image in the directory of the board stays where it is.
              (let* ((own (rary-image-test--png-file (expand-file-name "b" dir) "own.png"))
                     (id (rary-insert-image own 0 0)))
                (should (equal (rary-node-image (rary-node id)) own)))
              (set-buffer-modified-p nil))
          (kill-buffer buf))))))

(ert-deftest rary-image-test-replace-and-view ()
  (rary-image-test--with-dir
    (rary-image-test--with-board
      (let ((id (rary-insert-image (rary-image-test--svg-file dir 800 400) 0 0)))
        (rary-image-replace id (rary-image-test--svg-file dir 100 200))
        ;; Same width and center, the new proportions.
        (should (equal (rary-image-test--box id) '(-240 -480 480 960)))
        (rary-undo)
        (should (equal (rary-image-test--box id) '(-240 -120 480 240)))
        ;; View: the image fills the view (zoom 4 at most).
        (rary-image-view id)
        (should (equal (rary-selected-nodes) (list id)))
        (should (> (nth 2 (rary-view)) 0.0))))))

(ert-deftest rary-image-test-drop ()
  (rary-image-test--with-dir
    (rary-image-test--with-board
      (let ((png (rary-image-test--png-file dir)))
        (cl-letf (((symbol-function 'rary--pointer-xy) (lambda () '(300 . 200))))
          (should (eq (rary-image--dnd (concat "file://" png) 'copy) 'copy)))
        (should (equal (rary-image-test--box (car (rary-selected-nodes))) '(252 176 96 48)))
        ;; A drop of another file goes to the default handlers.
        (let (called)
          (cl-letf (((symbol-function 'dnd-handle-multiple-urls)
                     (lambda (_win urls _action) (setq called urls) 'private)))
            (rary-image--dnd "file:///etc/passwd" 'copy))
          (should (equal called '("file:///etc/passwd")))
          (should (= (length (rary-nodes)) 1)))
        ;; The board has the handler of file: URIs.
        (should (eq (cdr (assoc "^file:" dnd-protocol-alist)) #'rary-image--dnd))))))

(ert-deftest rary-image-test-menu ()
  (rary-image-test--with-dir
    (rary-image-test--with-board
      (let ((rary--clipboard nil))
        (rary-image-test--clipboard [image/png] `((image/png . ,rary-image-test--png))
          (let ((menu (rary-context-menu nil 10 20)))
            (should (lookup-key menu [rary-insert-image]))
            (should (plist-get (nthcdr 3 (cdr (assq 'paste (cdr menu)))) :enable))
            (funcall (nth 3 (assq 'paste (cdr menu))))
            (should (equal (rary-image-test--box (car (rary-selected-nodes))) '(-38 -4 96 48)))))
        (rary-image-test--clipboard [] nil
          (should-not (plist-get (nthcdr 3 (cdr (assq 'paste (cdr (rary-context-menu nil 0 0))))) :enable)))
        (let ((id (rary-insert-image (rary-image-test--png-file dir) 0 0)))
          (let ((menu (rary-context-menu (list 'node id 'body) 0 0)))
            (should (lookup-key menu [rary-image-view]))
            (should (lookup-key menu [rary-image-replace]))))
        (should (eq (keymap-lookup rary-mode-map "<remap> <yank>") #'rary-image-yank))))))

(provide 'rary-image-test)
;;; rary-image-test.el ends here
