;;; rary-image.el --- Insert, paste and drop images on rary boards  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Image nodes from files, from the clipboard and from a drop:
;;
;; - `rary-insert-image' (background menu: Insert image...) reads an
;;   image file and adds an image node at the point of the click, with
;;   the proportions of the image and 480 world units at most on its
;;   long side.
;; - `C-y' and Paste here paste an image when another program put one on
;;   the clipboard: PNG data, or the name or the file: URI of an image
;;   file.  Else they paste the nodes of `rary-copy', as before.
;; - A drop of an image file from a file manager adds an image node at
;;   the pointer.
;;
;; The module draws PNG and SVG files.  A file in another format (JPEG,
;; GIF, WebP and others) becomes a PNG file with `image-convert', which
;; needs ImageMagick, GraphicsMagick or ffmpeg.  A GIF gives its first
;; frame.
;;
;; The images go in the directory NAME.rary.assets next to the board
;; file NAME.rary.  An image file that is in the directory of the board
;; file, or below it, stays where it is.  A board with no file keeps its
;; images in a directory under `temporary-file-directory', and the first
;; save moves them to its assets directory.  Board files keep the names
;; of these images relative to the board file.
;;
;; Nothing from the clipboard or from a drop runs: rary only reads image
;; files and copies them.  `rary-mode' loads this file.

;;; Code:

(require 'cl-lib)
(require 'rary)

(declare-function rary-core-image-size "rary-core" (file))
(declare-function image-convert "image-converter" (image &optional image-format))
(declare-function image-convert-p "image-converter" (source &optional data-p))
(declare-function dnd-get-local-file-name "dnd" (uri &optional must-exist))
(defvar dnd-protocol-alist)
(defvar image-convert-to-format)
(defvar rary-file-before-write-functions)

(defconst rary-image--max 480
  "Size in world units of the long side of a new image node, at most.")

(defconst rary-image--min 96
  "Size in world units of the long side of a new image node, at least.")

(defconst rary-image--drawn '("png" "svg")
  "Extensions of the image files that the module draws.")

(defconst rary-image--extensions
  '("png" "svg" "jpg" "jpeg" "gif" "webp" "bmp" "tif" "tiff")
  "Extensions of the image files that rary takes.")

(defvar-local rary-image--temp nil
  "Assets directory of a board with no file, or nil.")

;;; Files

(defun rary-image-p (file)
  "Return non-nil when FILE has the extension of an image."
  (member (downcase (or (file-name-extension file) "")) rary-image--extensions))

(defun rary-image-directory (&optional make)
  "Return the assets directory of the current board, with a final slash.
It is NAME.rary.assets/ next to the board file NAME.rary, or a
directory under `temporary-file-directory' for a board with no file.
With MAKE, make the directory when it does not exist."
  (let ((dir (cond (buffer-file-name (file-name-as-directory (concat buffer-file-name ".assets")))
                   (rary-image--temp)
                   (make (setq rary-image--temp
                               (file-name-as-directory (make-temp-file "rary-assets-" t)))))))
    (when (and make dir (not (file-directory-p dir)))
      (make-directory dir t))
    dir))

(defun rary-image--free-name (dir name)
  "Return a file name in DIR for NAME that no file has yet."
  (let ((base (file-name-sans-extension name))
        (ext (file-name-extension name t))
        (i 1)
        (file (expand-file-name name dir)))
    (while (file-exists-p file)
      (setq file (expand-file-name (format "%s-%d%s" base i ext) dir)
            i (1+ i)))
    file))

(defun rary-image--own-p (file)
  "Return non-nil when FILE is in the directory of the board file or below it.
A file in the assets directory of a board with no file is its own too."
  (let ((dir (if buffer-file-name (file-name-directory buffer-file-name) rary-image--temp)))
    (and dir (file-in-directory-p file dir))))

(defun rary-image-import (file)
  "Return the name of an image file for the image FILE on the current board.
A PNG or SVG file in the directory of the board file, or below it
\(for a board with no file: in its assets directory), stays where it is.  Another PNG or SVG file is copied to the assets
directory.  A file in another format becomes a PNG file in the assets
directory, with `image-convert'.  Signal a `user-error' when FILE is
not an image that rary can draw."
  (let ((file (expand-file-name file)))
    (unless (and (file-regular-p file) (file-readable-p file))
      (user-error "Cannot read the image file %s" file))
    (unless (rary-image-p file)
      (user-error "Not an image file: %s" file))
    (if (member (downcase (file-name-extension file)) rary-image--drawn)
        (if (rary-image--own-p file)
            file
          (let ((out (rary-image--free-name (rary-image-directory t) (file-name-nondirectory file))))
            (copy-file file out)
            out))
      (rary-image--convert file))))

(defun rary-image--convert (file)
  "Write FILE as a PNG file in the assets directory and return its name.
Signal a `user-error' when Emacs has no image converter."
  (require 'image-converter)
  (unless (and (fboundp 'image-convert-p) (image-convert-p file))
    (user-error "rary draws PNG and SVG images; %s needs ImageMagick, GraphicsMagick or ffmpeg"
                (file-name-nondirectory file)))
  (let ((data (condition-case err
                  (let ((image-convert-to-format "png")) (image-convert file))
                (error (user-error "Cannot convert %s: %s" (file-name-nondirectory file)
                                   (string-trim (error-message-string err))))))
        (out (rary-image--free-name (rary-image-directory t)
                                    (concat (file-name-base file) ".png"))))
    (rary-image--write data out)
    out))

(defun rary-image--write (data file)
  "Write the bytes DATA to FILE."
  (with-temp-file file
    (set-buffer-multibyte nil)
    (insert (if (multibyte-string-p data) (encode-coding-string data 'binary) data))))

(defun rary-image--size (file)
  "Return the size (W . H) of a new node for the image FILE.
The node has the proportions of the image.  Its long side is the
size of the image, from `rary-image--min' to `rary-image--max'."
  (pcase (rary-core-image-size file)
    (`[,w ,h]
     (let* ((long (max w h))
            (k (/ (float (min rary-image--max (max rary-image--min long))) long)))
       (cons (max 1 (round (* k w))) (max 1 (round (* k h))))))
    (_ (user-error "Cannot read the image %s" file))))

;;; Commands

(defun rary-image--read-file (prompt)
  "Read the name of an image file with PROMPT."
  (read-file-name prompt nil nil t nil
                  (lambda (f) (or (file-directory-p f) (rary-image-p f)))))

(defun rary-image--node (file x y)
  "Add an image node for the image FILE centered on world X, Y and return its ID.
Copy or convert the file as `rary-image-import' does."
  (let* ((file (rary-image-import file))
         (size (rary-image--size file)))
    (rary-add-node :kind 'image :image file
                   :x (round (- x (/ (car size) 2.0))) :y (round (- y (/ (cdr size) 2.0)))
                   :w (car size) :h (cdr size))))

(defun rary-image-add (files &optional x y)
  "Add an image node for each image file of FILES centered on world X, Y.
FILES is a file name or a list of them.  Without X and Y, use the
center of the view.  The nodes go 24 units apart.  Copy or convert
the files as `rary-image-import' does.  Select the nodes and show them
with the effects of new nodes.  This is one undo step.  Return the
list of the node IDs."
  (rary--check)
  (let* ((c (rary-pixel-to-world (/ (rary--width) 2.0) (/ (rary--height) 2.0)))
         (x (or x (car c)))
         (y (or y (cdr c)))
         (ids (rary-undo-group
                (cl-loop for f in (ensure-list files) for d from 0 by 24
                         collect (rary-image--node f (+ x d) (+ y d))))))
    (rary-select ids)
    (rary--fade-in ids)
    ids))

(defun rary-insert-image (file &optional x y)
  "Read an image FILE and add an image node for it at world X, Y.
Without X and Y, use the center of the view.  The node has the
proportions of the image and 480 world units at most on its long side.
Return the node ID."
  (interactive (progn (rary--check) (list (rary-image--read-file "Insert image: "))))
  (car (rary-image-add file x y)))

(defun rary-image-replace (id file)
  "Show the image FILE in the image node ID.
The node keeps its width and its center, and takes the proportions of
the new image.  This is one undo step."
  (interactive (progn (rary--check)
                      (list (car (rary-selected-nodes)) (rary-image--read-file "Replace with image: "))))
  (rary--check)
  (let* ((n (or (rary-node id) (user-error "Select an image node")))
         (file (rary-image-import file))
         (size (rary-image--size file))
         (w (rary-node-w n))
         (h (max 1 (round (* w (/ (float (cdr size)) (car size)))))))
    (rary-update-node id :image file :kind 'image
                      :y (round (- (+ (rary-node-y n) (/ (rary-node-h n) 2.0)) (/ h 2.0)))
                      :h h)))

(defun rary-image-view (id)
  "Move the view to show the image node ID large, with a smooth motion.
The image fills the view with a margin of 48 pixels, at zoom 4 at most.
`f' shows all nodes again."
  (interactive (list (car (rary-selected-nodes))))
  (rary--check)
  (let ((n (or (rary-node id) (user-error "Select an image node"))))
    (rary-select (list id))
    (apply #'rary-animate-view
           (append (rary--fit-target (* 48.0 rary--scale) 4.0
                                     (vector (rary-node-x n) (rary-node-y n)
                                             (rary-node-w n) (rary-node-h n)))
                   '(0.35)))))

;;; Clipboard

(defun rary-image--uri-files (text)
  "Return the local image files of the file: URIs in TEXT, one URI on each line."
  (require 'dnd)
  (cl-loop for line in (split-string (or text "") "[\r\n]+" t "[ \t]+")
           for file = (and (string-prefix-p "file:" line) (dnd-get-local-file-name line t))
           when (and file (rary-image-p file)) collect file))

(defun rary-image--clipboard ()
  "Return the image on the clipboard of another program, or nil.
The value is (png . DATA) for PNG data, or (files . FILES) for image
files: a file: URI list, the copied files of a file manager, or the
absolute name of an existing image file as text.  Return nil when
Emacs owns the clipboard: its text comes from Emacs, for example from
`rary-copy'."
  (when (and (display-graphic-p)
             (not (ignore-errors (gui-backend-selection-owner-p 'CLIPBOARD))))
    (let ((targets (ignore-errors (gui-get-selection 'CLIPBOARD 'TARGETS))))
      (cl-flet ((get (type) (ignore-errors (gui-get-selection 'CLIPBOARD type))))
        (cond
         ((seq-contains-p targets 'image/png)
          (let ((data (get 'image/png)))
            (and (stringp data) (> (length data) 8) (cons 'png data))))
         ((seq-contains-p targets 'text/uri-list)
          (when-let* ((files (rary-image--uri-files (get 'text/uri-list))))
            (cons 'files files)))
         ((seq-contains-p targets 'x-special/gnome-copied-files)
          (when-let* ((files (rary-image--uri-files (get 'x-special/gnome-copied-files))))
            (cons 'files files)))
         (t
          (let ((text (string-trim (or (get 'UTF8_STRING) (get 'STRING) ""))))
            (and (not (string-match-p "\n" text)) (file-name-absolute-p text)
                 (rary-image-p text) (file-regular-p text)
                 (cons 'files (list text))))))))))

(defun rary-image--paste-data (data)
  "Write the PNG bytes DATA to the assets directory and return the file name.
Signal a `user-error' when DATA is not a PNG image."
  (let ((data (if (multibyte-string-p data) (encode-coding-string data 'binary) data)))
    (unless (string-prefix-p "\x89PNG\r\n\x1a\n" data)
      (user-error "The clipboard image is not a PNG image"))
    (let ((file (rary-image--free-name (rary-image-directory t)
                                       (format-time-string "pasted-%Y%m%d-%H%M%S.png"))))
      (rary-image--write data file)
      (unless (rary-core-image-size file)
        (delete-file file)
        (user-error "Cannot read the clipboard image"))
      file)))

(defun rary-image-paste (&optional x y)
  "Add image nodes for the image on the clipboard at world X, Y.
Without X and Y, use the center of the view.  Return the IDs of the
new nodes, or nil when the clipboard of another program has no image.
All new nodes are one undo step."
  (rary--check)
  (when-let* ((clip (rary-image--clipboard)))
    (rary-image-add (if (eq (car clip) 'png) (rary-image--paste-data (cdr clip)) (cdr clip))
                    x y)))

(defun rary-image-yank (&optional x y)
  "Paste the image of the clipboard, or else the nodes of `rary-copy'.
An image of another program (PNG data, an image file name or a file:
URI) gives an image node at world X, Y, or at the center of the view.
Else run `rary-paste' with X and Y."
  (interactive)
  (rary--check)
  (or (rary-image-paste x y)
      (rary-paste x y)))

;;; Drop

(defun rary-image--dnd (uri action)
  "Add an image node at the pointer for the dropped file URI.
A URI that is not a local image file goes to the next handler of
`dnd-protocol-alist'.  ACTION is the action of the drop.  This is in
the buffer-local `dnd-protocol-alist' of a board."
  (let ((file (dnd-get-local-file-name uri t)))
    (if (not (and file (rary-image-p file)))
        (let ((dnd-protocol-alist (default-value 'dnd-protocol-alist)))
          (dnd-handle-multiple-urls (selected-window) (list uri) action))
      (let* ((xy (rary--pointer-xy))
             (w (and xy (rary-pixel-to-world (car xy) (cdr xy)))))
        (rary-image-add file (car w) (cdr w))
        'copy))))

;;; Menu, keys and save

(defun rary-image--context-menu (menu hit x y)
  "Add the image items to the context MENU of HIT at world X, Y.
A function of `rary-context-menu-functions'."
  (pcase hit
    ('nil
     (define-key menu [paste]
       `(menu-item "Paste here" ,(lambda () (interactive) (rary-image-yank x y))
                   :enable ,(and (or rary--clipboard (rary-image--clipboard)) t)))
     (define-key-after menu [rary-insert-image]
       `(menu-item "Insert image..."
                   ,(lambda () (interactive)
                      (rary-insert-image (rary-image--read-file "Insert image: ") x y)))
       ;; After the items of `rary-text', which go after Paste text as node.
       (if (lookup-key menu [rary-text-add-file]) 'rary-text-add-file 'paste-text)))
    (`(node ,id . ,_)
     (when (eq (rary-node-kind (rary-node id)) 'image)
       (define-key-after menu [rary-image-view]
         `(menu-item "View image" ,(lambda () (interactive) (rary-image-view id))) 'zoom-to)
       (define-key-after menu [rary-image-replace]
         `(menu-item "Replace image..."
                     ,(lambda () (interactive)
                        (rary-image-replace id (rary-image--read-file "Replace with image: "))))
         'rary-image-view))))
  menu)

(defun rary-image--before-write (file)
  "Move the images of a board with no file to the assets directory of FILE.
This is in `rary-file-before-write-functions'."
  (when rary-image--temp
    (let ((dir (file-name-as-directory (concat file ".assets")))
          (rary-inhibit-undo t))
      (dolist (n (rary-nodes))
        (let ((img (rary-node-image n)))
          (when (and img (file-in-directory-p img rary-image--temp) (file-exists-p img))
            (make-directory dir t)
            (let ((out (rary-image--free-name dir (file-name-nondirectory img))))
              ;; A copy: an undo step can still name the old file.
              (copy-file img out)
              (rary-update-node (rary-node-id n) :image out))))))))

(defun rary-image--kill ()
  "Delete the temporary assets directory of the board.
This is in `kill-buffer-hook'."
  (when (and rary-image--temp (file-directory-p rary-image--temp)
             (string-prefix-p (file-truename temporary-file-directory)
                              (file-truename rary-image--temp)))
    (delete-directory rary-image--temp t)))

(defun rary-image--setup ()
  "Take the drops of image files on the board.  This is in `rary-mode-hook'."
  (setq-local dnd-protocol-alist (cons '("^file:" . rary-image--dnd)
                                       (default-value 'dnd-protocol-alist)))
  (add-hook 'kill-buffer-hook #'rary-image--kill nil t))

(keymap-set rary-mode-map "<remap> <yank>" #'rary-image-yank)

(add-hook 'rary-mode-hook #'rary-image--setup)
(add-hook 'rary-context-menu-functions #'rary-image--context-menu)
(with-eval-after-load 'rary-file
  (add-hook 'rary-file-before-write-functions #'rary-image--before-write))

(provide 'rary-image)
;;; rary-image.el ends here
