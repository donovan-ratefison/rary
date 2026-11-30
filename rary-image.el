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
;; The module draws PNG and SVG files, and the formats that gdk-pixbuf
;; reads (JPEG and GIF, WebP with its loader).  Insert and paste still
;; make a PNG file of a file in another format with `image-convert',
;; which needs ImageMagick, GraphicsMagick or ffmpeg: the board then
;; draws without gdk-pixbuf too.  A GIF gives its first frame.
;;
;; The images go in the directory NAME.rary.assets next to the board
;; file NAME.rary.  An image file that is in the directory of the board
;; file, or below it, stays where it is.  A board with no file keeps its
;; images in a directory under `temporary-file-directory', and the first
;; save moves them to its assets directory.  Board files keep the names
;; of these images relative to the board file.
;;
;; Images in the text of a card: Org and Markdown image links show the
;; image in the card body (see `rary-text').  The Image button and
;; C-c C-x i of a node editor insert a link to a copy of an image file
;; in the assets, C-y in an editor inserts a link to the clipboard
;; image, and Insert image into the card (node menu and action bar)
;; adds a link at the end of the text.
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
(declare-function rary-core-text-height "rary-core" (board id))
(declare-function rary-text--edit-check "rary-text" ())
(declare-function rary-text--image-file "rary-text" (target))
(declare-function rary-text--image-link-p "rary-text" (target))
(declare-function rary-text--file-format "rary-text" (file))
(declare-function rary-text--base-dir "rary-text" (node))
(declare-function org-link-escape "ol" (link))
(declare-function org-link-unescape "ol" (link))
(defvar dnd-protocol-alist)
(defvar image-convert-to-format)
(defvar rary-file-before-write-functions)
(defvar rary-file--file)
(defvar rary-text-edit-mode)
(defvar rary-text--edit-board)
(defvar rary-text--edit-id)
(defvar rary-text--edit-ref)
(defvar rary-text--edit-entry)
(defvar rary-text--syntax)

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

(defvar-local rary-image-assets-directory nil
  "The assets directory of the current board, or nil for the default.
A client with its own storage sets it with `setq-local' in the board
buffer, for example to \"~/notes/assets/\".  The images that rary
inserts, pastes, drops or converts go there, and a file in it is the
board's own: it is not copied again.  rary never deletes this
directory.  Nil means NAME.rary.assets/ next to the board file NAME.rary,
or a temporary directory for a board with no file.")

;;; Files

(defun rary-image-p (file)
  "Return non-nil when FILE has the extension of an image."
  (member (downcase (or (file-name-extension file) "")) rary-image--extensions))

(defun rary-image-directory (&optional make)
  "Return the assets directory of the current board, with a final slash.
It is `rary-image-assets-directory' when it is set.  Else it is
NAME.rary.assets/ next to the board file NAME.rary, or a
directory under `temporary-file-directory' for a board with no file.
With MAKE, make the directory when it does not exist."
  (let ((dir (cond (rary-image-assets-directory
                    (file-name-as-directory (expand-file-name rary-image-assets-directory)))
                   (buffer-file-name (file-name-as-directory (concat buffer-file-name ".assets")))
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
A file in the assets directory of a board with no file, or in
`rary-image-assets-directory', is its own too."
  (let ((dir (if buffer-file-name (file-name-directory buffer-file-name) rary-image--temp)))
    (or (and dir (file-in-directory-p file dir))
        (and rary-image-assets-directory
             (file-in-directory-p file rary-image-assets-directory)))))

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
     (when (rary-image--card-p (rary-node id))
       (define-key-after menu [rary-image-insert-into-card]
         `(menu-item "Insert image into the card..."
                     ,(lambda () (interactive)
                        (rary-image-insert-into-card
                         id (rary-image--read-file "Insert image into the card: "))))
         'duplicate))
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
The image nodes and the image links in the texts name the new files.
This is in `rary-file-before-write-functions'."
  (when rary-image--temp
    (let* ((dir (file-name-as-directory (concat file ".assets")))
           (rary-inhibit-undo t)
           (moved nil)
           (move (lambda (img)
                   (when (and (file-in-directory-p img rary-image--temp) (file-exists-p img))
                     (or (cdr (assoc img moved))
                         (progn
                           (make-directory dir t)
                           (let ((out (rary-image--free-name dir (file-name-nondirectory img))))
                             ;; A copy: an undo step can still name the old file.
                             (copy-file img out)
                             (push (cons img out) moved)
                             out)))))))
      (dolist (n (rary-nodes))
        (let* ((img (rary-node-image n))
               (out (and img (funcall move img))))
          (when out
            (rary-update-node (rary-node-id n) :image out)))
        (when (rary-image--own-text-p n)
          (let ((text (rary-image--relink (rary-node-text n) (rary-node-format n)
                                          default-directory (file-name-directory file) move)))
            (unless (equal text (rary-node-text n))
              (rary-update-node (rary-node-id n) :text text))))))))

;;; Images in the text of a card

(defvar-local rary-image--edit-grow nil
  "Non-nil when this node editor got an image link: a save grows the node.")
(put 'rary-image--edit-grow 'permanent-local t)

(defun rary-image--own-text-p (node)
  "Return non-nil when NODE owns an Org or Markdown text."
  (and (memq (rary-node-format node) '(org markdown))
       (not (plist-get (rary-node-data node) :ref-type))))

(defun rary-image--card-p (node)
  "Return non-nil when an image can go at the end of the text of NODE.
NODE is a card or a text node that owns an Org or Markdown text."
  (and (memq (rary-node-kind node) '(card text)) (rary-image--own-text-p node)))

(defun rary-image--link-name (file format base)
  "Return the link target of the image FILE in a text in FORMAT.
The name is relative to the directory BASE when FILE is in it or below
it, else absolute.  An Org target starts with file: and has the
escapes of `org-link-escape'.  A Markdown target has % escapes for
the characters that end a link."
  (let ((name (if (file-in-directory-p file base)
                  (file-relative-name file base)
                (abbreviate-file-name file))))
    (if (eq format 'markdown)
        (replace-regexp-in-string "[][ ()%<>]" (lambda (c) (format "%%%02X" (string-to-char c)))
                                  name t t)
      (require 'ol)
      (concat "file:" (org-link-escape name)))))

(defun rary-image--link (file format base &optional alt)
  "Return a link to the image FILE in a text in FORMAT (`org' or `markdown').
BASE is the directory of relative names.  ALT is the alt text of a
Markdown link: it shows as the caption of the image."
  (let ((target (rary-image--link-name file format base)))
    (if (eq format 'markdown)
        (format "![%s](%s)" (replace-regexp-in-string "[][]" "" (or alt "")) target)
      (format "[[%s]]" target))))

(defconst rary-image--link-res
  '((org . "\\[\\[\\(\\(?:[^][\\]\\|\\\\\\(?:\\\\\\\\\\)*[][]\\|\\\\+[^][]\\)+\\)\\]")
    (markdown . "!\\[[^]]*\\](\\([^)[:space:]]+\\)"))
  "Per format, the regexp of a link.  Group 1 is the link target.
An Org target can have the escapes of `org-link-escape'.")

(defun rary-image--relink (text format base new-base fn)
  "Return TEXT in FORMAT with its local image links for the directory NEW-BASE.
The relative names in TEXT are relative to the directory BASE.  FN gets
the absolute name of each image file and returns a new file name, or
nil to keep the file.  A link changes when its file changes or when
BASE and NEW-BASE differ.  Remote links do not change."
  (let ((re (alist-get format rary-image--link-res))
        (rary-text--syntax format)
        (start 0)
        out)
    (while (and re (string-match re text start))
      (let* ((target (match-string 1 text))
             (beg (match-beginning 1))
             (end (match-end 1))
             (plain (if (eq format 'org) (progn (require 'ol) (org-link-unescape target)) target))
             (file (and (or (eq format 'markdown) (rary-text--image-link-p plain))
                        (rary-text--image-file plain)))
             (abs (and file (expand-file-name file base)))
             (new (and abs (funcall fn abs))))
        (push (substring text start beg) out)
        (push (if (and abs (or new (not (equal (expand-file-name base) (expand-file-name new-base)))))
                  (rary-image--link-name (or new abs) format new-base)
                target)
              out)
        (setq start end)))
    (push (substring text start) out)
    (apply #'concat (nreverse out))))

(defun rary-image--grow (id)
  "Make node ID as high as its text needs, when it needs more height."
  (let ((h (ceiling (rary-core-text-height rary--board id))))
    (when (> h (rary-node-h (rary-node id)))
      (rary-update-node id :h h))))

(defun rary-image-insert-into-card (id file)
  "Add a link to the image FILE at the end of the text of node ID.
Copy or convert FILE as `rary-image-import' does.  The node is a card
or a text node with its own Org or Markdown text.  It grows to show
the image.  This is one undo step."
  (interactive
   (progn
     (rary--check)
     (let ((n (rary-node (car (rary-selected-nodes)))))
       (unless (and n (rary-image--card-p n))
         (user-error "Select a card with Org or Markdown text"))
       (list (rary-node-id n) (rary-image--read-file "Insert image into the card: ")))))
  (rary--check)
  (let ((node (rary-node id)))
    (unless (and node (rary-image--card-p node))
      (user-error "Images go in a card with its own Org or Markdown text"))
    (let* ((alt (file-name-base file))
           (file (rary-image-import file))
           (text (or (rary-node-text node) ""))
           (sep (if (or (equal text "") (string-suffix-p "\n" text)) "" "\n")))
      (rary-undo-group
        (rary-update-node id :text (concat text sep
                                           (rary-image--link file (rary-node-format node)
                                                             default-directory alt)
                                           "\n"))
        (rary-image--grow id))
      id)))

(defun rary-image--text-target ()
  "Return (BOARD FORMAT BASE) for an image link in the current node editor.
FORMAT is `org' or `markdown', BASE the directory of relative names.
Return nil when the text of the editor is not Org or Markdown.  Signal
a `user-error' when the editor has no board, or when the source file of
the editor is on a board with no file: the file would name a temporary
image."
  (rary-text--edit-check)
  (let* ((board rary-text--edit-board)
         (source (and (or rary-text--edit-ref rary-text--edit-entry)
                      (buffer-file-name (or (buffer-base-buffer) (current-buffer)))))
         (id (and (not rary-text--edit-entry) rary-text--edit-id))
         (node (and id (buffer-live-p board) (with-current-buffer board (rary-node id))))
         (format (cond (source (rary-text--file-format source))
                       (node (rary-node-format node)))))
    (unless (buffer-live-p board)
      (user-error "The board of this editor is gone"))
    (when (memq format '(org markdown))
      (when (and source (not (buffer-file-name board)))
        (user-error "Save the board first: the source file cannot name a temporary image"))
      (list board format (if source
                             (file-name-directory source)
                           (buffer-local-value 'default-directory board))))))

(defun rary-image--insert-links (files format base alts)
  "Insert a link to each image file of FILES at point, each on its own line.
FORMAT and BASE are those of `rary-image--link'.  ALTS is the list of
the alt texts of the Markdown links, or nil for no alt text.  The next
save grows the node."
  (unless (bolp)
    (insert "\n"))
  (dolist (f files)
    (insert (rary-image--link f format base (pop alts)) "\n"))
  (setq rary-image--edit-grow t))

(defun rary-image-edit-insert (file)
  "Insert a link to the image FILE at point in a node editor.
Copy or convert FILE to the assets of the board as `rary-image-import'
does.  The link is Org [[file:NAME]] or Markdown ![BASE](NAME), with
NAME relative to the board file (to the source file for a node with a
source).  The save of the editor grows the node to show the image."
  (interactive (progn (or (rary-image--text-target)
                          (user-error "Images show in Org and Markdown text only"))
                      ;; A click on the Image button: a child frame cannot open a dialog.
                      (let ((use-dialog-box nil))
                        (list (rary-image--read-file "Insert image: ")))))
  (pcase-let ((`(,board ,format ,base) (or (rary-image--text-target)
                                           (user-error "Images show in Org and Markdown text only"))))
    (rary-image--insert-links (list (with-current-buffer board (rary-image-import file)))
                              format base (list (file-name-base file)))))

(defun rary-image-edit-yank ()
  "In a node editor, insert a link to the image of the clipboard, or yank.
An image of another program (PNG data, an image file name or a file:
URI) goes to the assets of the board as for `rary-image-yank', and a
link to it goes at point.  Else run the command of C-y without the
editor: the text paste does not change."
  (interactive)
  (let* ((clip (rary-image--clipboard))
         (target (and clip (rary-image--text-target))))
    (if (not (and target clip))
        (let ((cmd (let ((rary-text-edit-mode nil)) (key-binding (kbd "C-y")))))
          (setq this-command (if (memq cmd '(nil rary-image-edit-yank)) #'yank cmd))
          (call-interactively this-command))
      (pcase-let ((`(,board ,format ,base) target))
        (rary-image--insert-links
         (with-current-buffer board
           (if (eq (car clip) 'png)
               (list (rary-image--paste-data (cdr clip)))
             (mapcar #'rary-image-import (cdr clip))))
         format base (and (eq (car clip) 'files) (mapcar #'file-name-base (cdr clip))))))))

(defconst rary-image--icon-file
  (expand-file-name "icons/image.svg" (file-name-directory (or load-file-name buffer-file-name "")))
  "The image icon of the Image button.")

(defvar rary-image--icons nil "Alist (KEY . ICON) of `rary-image-icon'.")

(defun rary-image-icon ()
  "Return the image icon in the color of the header line and a space, or nil.
Nil when the display cannot show SVG images."
  (when (and (display-graphic-p) (image-type-available-p 'svg) (file-readable-p rary-image--icon-file))
    (let* ((color (face-foreground 'header-line nil 'default))
           (size (frame-char-height))
           (key (cons color size)))
      (or (cdr (assoc key rary-image--icons))
          (let ((svg (with-temp-buffer
                       (insert-file-contents rary-image--icon-file)
                       (buffer-string))))
            (setq svg (string-replace "stroke=\"#000\"" (format "stroke=\"%s\"" (or color "black")) svg))
            (setq svg (string-replace "viewBox=" (format "width=\"%d\" height=\"%d\" viewBox=" size size) svg))
            (cdar (push (cons key (concat (propertize " " 'display (create-image svg 'svg t :ascent 'center))
                                          " "))
                        rary-image--icons)))))))

(defun rary-image--paste (new)
  "Keep the image links of the pasted nodes NEW right on this board.
NEW is the alist (OLD-ID . NEW-ID) of `rary-paste-functions'.  When the
copy comes from a board in another directory, a relative image name
becomes relative to this board, or absolute when the file is not in
the directory of this board or below it."
  (when (and rary--clipboard-directory
             (not (equal (file-truename rary--clipboard-directory) (file-truename default-directory))))
    (pcase-dolist (`(,_ . ,id) new)
      (let ((n (rary-node id)))
        (when (rary-image--own-text-p n)
          (let ((text (rary-image--relink (or (rary-node-text n) "") (rary-node-format n)
                                          rary--clipboard-directory default-directory #'ignore)))
            (unless (equal text (rary-node-text n))
              (rary-update-node id :text text))))))))

;;; Assets

(defun rary-image--used ()
  "Return the true names of the image files that the nodes of the board use.
The images of image nodes and the image links of the Org and Markdown
texts count."
  (mapcan (lambda (n) (mapcar #'file-truename (rary-image-files n))) (rary-nodes)))

(defun rary-image-files (node)
  "Return the absolute names of the image files of NODE, in order.
For an image node, it is its image.  For an Org or Markdown text, it
is the files of its local image links, in text order, also the files
that do not exist.  Remote links do not count.  A relative name is
relative to the source file of NODE, else to `default-directory'."
  (let ((files (and (rary-node-image node) (list (expand-file-name (rary-node-image node))))))
    (when (memq (rary-node-format node) '(org markdown))
      (rary-image--relink (or (rary-node-text node) "") (rary-node-format node)
                          (if (fboundp 'rary-text--base-dir) (rary-text--base-dir node) default-directory)
                          default-directory
                          (lambda (f) (push f files) nil)))
    (nreverse files)))

(defun rary-image-unused-assets ()
  "Return the files of the assets directory of the board that no node uses.
The nodes of all open boards with the same assets directory count.  A
file named in their undo and redo steps, or in the nodes of
`rary-copy', stays too: an undo or a paste can show it again.  A board
that is not open does not count."
  (rary--check)
  (when-let* ((dir (rary-image-directory))
              ((file-directory-p dir)))
    (let ((dir (file-truename dir))
          (used nil)
          (keep (list (prin1-to-string rary--clipboard))))
      (dolist (b (buffer-list))
        (with-current-buffer b
          (when-let* (((and (derived-mode-p 'rary-mode) rary--board))
                      (d (rary-image-directory))
                      ((equal (file-truename d) dir)))
            (setq used (nconc (rary-image--used) used))
            (push (prin1-to-string (list rary--undo rary--redo)) keep))))
      (setq keep (apply #'concat keep))
      (sort (cl-remove-if (lambda (f)
                            (or (member (file-truename f) used)
                                ;; The printed form of the name, as in KEEP.
                                (string-search (substring (prin1-to-string (file-name-nondirectory f)) 1 -1)
                                               keep)))
                          (directory-files-recursively dir ""))
            #'string<))))

(defun rary-image--confirm-delete (files dir)
  "Show the FILES of DIR in a window and ask whether to delete them."
  (let ((buf (get-buffer-create "*rary unused assets*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Files of %s that no node uses:\n\n" (abbreviate-file-name dir)))
        (dolist (f files)
          (insert "  " (file-relative-name f dir) "\n")))
      (special-mode))
    (unwind-protect
        (save-window-excursion
          (display-buffer buf)
          (yes-or-no-p (if (cdr files)
                           (format "Delete these %d files? " (length files))
                         "Delete this file? ")))
      (kill-buffer buf))))

(defun rary-clean-assets (&optional confirm)
  "Delete the files of the assets directory that no node of the board uses.
See `rary-image-unused-assets' for the files that stay.  With CONFIRM
\(interactively), list the files and ask first.  `delete-file' moves
them to the trash when `delete-by-moving-to-trash' is non-nil.  Return
the list of the deleted files."
  (interactive (list t))
  (rary--check)
  (let ((files (rary-image-unused-assets))
        (dir (rary-image-directory)))
    (cond ((null files)
           (when confirm
             (message "No unused files in the assets directory"))
           nil)
          ((and confirm (not (rary-image--confirm-delete files dir)))
           nil)
          (t
           (dolist (f files)
             (delete-file f t))
           (when confirm
             (message "Deleted %d unused file%s" (length files) (if (cdr files) "s" "")))
           files))))

(defun rary-image--write-elsewhere (file)
  "Copy the images of the board on a save to the new board file FILE.
When the buffer visited another board file before (`write-file'),
copy the files of the old assets directory that the board uses to
FILE.assets/.  The image nodes and the image links in the texts then
name the copies, and the relative names of the other images stay
right next to FILE.  The old files stay.  Nothing changes with
`rary-image-assets-directory'.  This is in
`rary-file-before-write-functions'."
  (let ((old (bound-and-true-p rary-file--file)))
    (when (and old buffer-file-name (not rary-image-assets-directory)
               (equal (expand-file-name file) (expand-file-name buffer-file-name))
               (not (equal (file-truename old) (file-truename file))))
      (let* ((old-dir (file-name-directory (expand-file-name old)))
             (old-assets (file-name-as-directory (concat (expand-file-name old) ".assets")))
             (new-assets (file-name-as-directory (concat (expand-file-name file) ".assets")))
             (rary-inhibit-undo t)
             (copied nil)
             (copy (lambda (img)
                     (when (and (file-in-directory-p img old-assets) (file-regular-p img))
                       (or (cdr (assoc img copied))
                           (let ((out (rary-image--free-name new-assets (file-relative-name img old-assets))))
                             (make-directory (file-name-directory out) t)
                             (copy-file img out)
                             (push (cons img out) copied)
                             out))))))
        (dolist (n (rary-nodes))
          (when-let* ((img (rary-node-image n))
                      (out (funcall copy (expand-file-name img))))
            (rary-update-node (rary-node-id n) :image out))
          (when (rary-image--own-text-p n)
            (let ((text (rary-image--relink (or (rary-node-text n) "") (rary-node-format n)
                                            old-dir (file-name-directory (expand-file-name file)) copy)))
              (unless (equal text (rary-node-text n))
                (rary-update-node (rary-node-id n) :text text)))))))))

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
(add-hook 'rary-paste-functions #'rary-image--paste)
(with-eval-after-load 'rary-file
  (add-hook 'rary-file-before-write-functions #'rary-image--before-write)
  (add-hook 'rary-file-before-write-functions #'rary-image--write-elsewhere 10))

(provide 'rary-image)
;;; rary-image.el ends here
