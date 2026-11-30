;;; rary-inline-test.el --- Tests for the images in the text of a card  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run with `make test'.  Org and Markdown image links, the insert and
;; paste commands of rary-image, the fit height and the copy between
;; boards.  A fake clipboard replaces `gui-get-selection'.

;;; Code:

(require 'ert)
(require 'rary)
(require 'rary-file)
(require 'rary-image)
(require 'rary-text)

(declare-function rary-core-text-height "rary-core" (board id))

(defconst rary-inline-test--png
  (base64-decode-string
   "iVBORw0KGgoAAAANSUhEUgAAAAQAAAACCAYAAAB/qH1jAAAAEklEQVR4nGNQSLjwHxkzoAsAAC31EnmXAbOhAAAAAElFTkSuQmCC")
  "A PNG image of 4 x 2 pixels.")

(defmacro rary-inline-test--with-dir (&rest body)
  "Run BODY with `dir' bound to a new temporary directory, then delete it."
  (declare (indent 0))
  `(let ((dir (file-name-as-directory (make-temp-file "rary-inline-test-" t))))
     (unwind-protect (progn ,@body)
       (delete-directory dir t))))

(defmacro rary-inline-test--with-board (&rest body)
  "Run BODY in a new board shown in the selected window, then kill it.
`board' is the board buffer."
  (declare (indent 0))
  `(let ((board (rary-board-create "*rary-inline-test*"))
         (old (window-buffer))
         (rary-animate nil)
         (rary-text-edit-display 'window))
     (unwind-protect
         (progn (switch-to-buffer board)
                ,@body)
       (switch-to-buffer old)
       (kill-buffer board))))

(defun rary-inline-test--svg (dir name w h)
  "Write an SVG image NAME of W x H units in DIR and return its file name."
  (let ((file (expand-file-name name dir)))
    (make-directory (file-name-directory file) t)
    (write-region (format "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 %d %d\"><rect width=\"%d\" height=\"%d\"/></svg>" w h w h)
                  nil file nil 'silent)
    file))

(defun rary-inline-test--png-file (dir name)
  "Write the test PNG in DIR as NAME and return its file name."
  (let ((file (expand-file-name name dir)))
    (rary-image--write rary-inline-test--png file)
    file))

(defun rary-inline-test--images (markup)
  "Return the <img/> elements of MARKUP as a list of attribute alists."
  (let ((pos 0) out)
    (while (string-match "<img\\([^>]*\\)/>" markup pos)
      (let ((attrs (match-string 1 markup)) (p 0) alist)
        (setq pos (match-end 0))
        (while (string-match " \\([a-z]+\\)=\"\\([^\"]*\\)\"" attrs p)
          (push (cons (intern (match-string 1 attrs)) (match-string 2 attrs)) alist)
          (setq p (match-end 0)))
        (push (nreverse alist) out)))
    (nreverse out)))

(ert-deftest rary-inline-test-org-links ()
  (let ((default-directory "/tmp/board/"))
    (pcase-let ((`(,a ,b ,c ,d ,e)
                 (rary-inline-test--images
                  (rary-text-org-to-markup
                   (concat "[[file:assets/x.png]] and [[./y.png]]\n"
                           "#+CAPTION: The plan\n#+ATTR_ORG: :width 300\n[[/abs/z.svg]]\n"
                           "[[file:~/w.png][A caption]]\n[[https://example.com/p.png]]")))))
      (should (equal a '((src . "/tmp/board/assets/x.png"))))
      (should (equal b '((src . "/tmp/board/y.png"))))
      (should (equal c '((src . "/abs/z.svg") (width . "300") (alt . "The plan"))))
      (should (equal d `((src . ,(expand-file-name "~/w.png")) (alt . "A caption"))))
      ;; A remote image has no file name: the module never reads it.
      (should (equal e '((remote . "example.com"))))))
  ;; The keyword lines apply to the next line only, and they do not show.
  (let ((m (rary-text-org-to-markup "#+ATTR_ORG: :width 50\nText\n[[./a.png]]")))
    (should (equal (rary-inline-test--images m) `(((src . ,(expand-file-name "a.png"))))))
    (should-not (string-search "ATTR" m)))
  ;; Not images: a file that is not an image, a fuzzy link, a code block.
  (dolist (s '("[[file:doc.pdf]]" "[[x.png]]" "~[[./a.png]]~" "#+begin_src\n[[./a.png]]\n#+end_src"))
    (should-not (string-search "<img" (rary-text-org-to-markup s)))))

(ert-deftest rary-inline-test-markdown-links ()
  (let ((default-directory "/tmp/board/"))
    (pcase-let ((`(,a ,b ,c ,d)
                 (rary-inline-test--images
                  (rary-text-markdown-to-markup
                   (concat "![alt](assets/x.png) ![](my%20pic.png \"The title\")\n"
                           "![a \"q\" & b](/abs/y.svg)\n![remote](https://user@cdn.example.org:8080/i.png)")))))
      (should (equal a '((src . "/tmp/board/assets/x.png") (alt . "alt"))))
      (should (equal b '((src . "/tmp/board/my pic.png") (alt . "The title"))))
      (should (equal c '((src . "/abs/y.svg") (alt . "a &quot;q&quot; &amp; b"))))
      (should (equal d '((remote . "cdn.example.org") (alt . "remote"))))))
  ;; A normal link stays a link.
  (should (string-search "underline" (rary-text-markdown-to-markup "[x](x.png)"))))

(ert-deftest rary-inline-test-image-is-one-character ()
  ;; The link positions after an image count it as one character.
  (pcase-let ((`((,start ,end ,target)) (rary-text-links "ab [[./a.png]] [[https://x.org][x]]" 'org)))
    (should (equal (list start end target) '(5 6 "https://x.org")))))

(ert-deftest rary-inline-test-base-directory ()
  (rary-inline-test--with-dir
    (rary-inline-test--with-board
      (setq default-directory dir)
      (let ((src (expand-file-name "notes/a.org" dir)))
        (make-directory (file-name-directory src))
        (write-region "[[./pic.png]]" nil src nil 'silent)
        (rary-add-node :id "own" :format 'org :text "[[./pic.png]]")
        (rary-text-add-ref-node "file" src :id "ref")
        ;; A node that owns its text: relative to the board.  A node
        ;; with a source: relative to the source file.
        (should (equal (rary-inline-test--images (rary-text-format (rary-node "own")))
                       `(((src . ,(expand-file-name "pic.png" dir))))))
        (should (equal (rary-inline-test--images (rary-text-format (rary-node "ref")))
                       `(((src . ,(expand-file-name "notes/pic.png" dir))))))))))

(ert-deftest rary-inline-test-image-files ()
  (rary-inline-test--with-dir
    (rary-inline-test--with-board
      (setq default-directory dir)
      (let ((src (expand-file-name "notes/a.org" dir)))
        (make-directory (file-name-directory src))
        (write-region "[[./pic.png]]" nil src nil 'silent)
        (rary-add-node :id "org" :format 'org
                       :text "[[./b.png]] [[https://x.org/r.png]] [[file:sub/a.svg]] [[./notes.org]]")
        (rary-add-node :id "md" :format 'markdown :text "![x](b.png) and ![y](/abs/c.png)")
        (rary-add-node :id "plain" :text "[[./b.png]]")
        (rary-text-add-ref-node "file" src :id "ref")
        ;; Local image links in text order, missing files too; no remote
        ;; link and no link to a file that is not an image.
        (should (equal (rary-image-files (rary-node "org"))
                       (list (expand-file-name "b.png" dir) (expand-file-name "sub/a.svg" dir))))
        (should (equal (rary-image-files (rary-node "md")) (list (expand-file-name "b.png" dir) "/abs/c.png")))
        (should-not (rary-image-files (rary-node "plain")))
        ;; A node with a source: relative to the source file.
        (should (equal (rary-image-files (rary-node "ref")) (list (expand-file-name "notes/pic.png" dir))))
        ;; An image node: its image.
        (let ((png (expand-file-name "i.png" dir)))
          (write-region rary-inline-test--png nil png nil 'silent)
          (rary-add-node :id "img" :kind 'image :image png)
          (should (equal (rary-image-files (rary-node "img")) (list png))))))))

(ert-deftest rary-inline-test-fit-height ()
  (rary-inline-test--with-dir
    (rary-inline-test--with-board
      (setq default-directory dir)
      (rary-inline-test--svg dir "w.svg" 100 50)
      (rary-add-node :id "plain" :w 220 :h 60 :format 'org :text "Top\nBottom")
      (rary-add-node :id "img" :w 220 :h 60 :format 'org :text "Top\n[[./w.svg]]\nBottom")
      (rary-add-node :id "md" :w 220 :h 60 :format 'markdown :text "Top\n![](w.svg)\nBottom")
      (let ((plain (rary-core-text-height rary--board "plain")))
        ;; The image line: 50 high and two margins of 6.
        (should (< (abs (- (rary-core-text-height rary--board "img") plain 62)) 1.5))
        (should (< (abs (- (rary-core-text-height rary--board "md") plain 62)) 1.5))
        (rary-select '("img"))
        (rary-text-fit)
        (should (= (rary-node-h (rary-node "img")) (rary-core-text-height rary--board "img")))
        ;; A delete of the link removes the image from the card.
        (rary-update-node "img" :text "Top\nBottom")
        (should (= (rary-core-text-height rary--board "img") plain))))))

(ert-deftest rary-inline-test-insert-into-card ()
  (rary-inline-test--with-dir
    (let ((png (rary-inline-test--png-file dir "pic.png"))
          (file (expand-file-name "b/plan.rary" dir)))
      (make-directory (expand-file-name "b" dir))
      (rary-inline-test--with-board
        (rary-add-node :id "o" :w 220 :h 40 :format 'org :text "Text")
        (rary-add-node :id "m" :w 220 :h 40 :format 'markdown :text "")
        ;; A board with no file: a copy in its temporary assets directory, by its absolute name.
        (rary-image-insert-into-card "o" png)
        (let ((temp (rary-image-directory)))
          (should (equal (rary-node-text (rary-node "o"))
                         (format "Text\n[[file:%s]]\n" (abbreviate-file-name (expand-file-name "pic.png" temp)))))
          (should (file-exists-p (expand-file-name "pic.png" temp))))
        ;; The card grows to show the image.
        (should (> (rary-node-h (rary-node "o")) 40))
        (should (= (rary-node-h (rary-node "o")) (ceiling (rary-core-text-height rary--board "o"))))
        (rary-image-insert-into-card "m" png)
        (should (string-match-p "\\`!\\[pic\\](/.*/pic-1\\.png)\n\\'" (rary-node-text (rary-node "m"))))
        ;; One undo step: the text and the height.
        (rary-undo)
        (should (equal (rary-node-text (rary-node "m")) ""))
        (should (= (rary-node-h (rary-node "m")) 40))
        ;; The first save moves the image to the assets and the link names it.
        (rary-file-write file)
        (should (equal (rary-node-text (rary-node "o")) "Text\n[[file:plan.rary.assets/pic.png]]\n"))
        (should (file-exists-p (expand-file-name "b/plan.rary.assets/pic.png" dir)))
        ;; Not for an image node or a node with a source.
        (rary-add-node :id "i" :kind 'image)
        (should-error (rary-image-insert-into-card "i" png) :type 'user-error))
      ;; A board with a file: the link is relative to the board file.
      (let ((buf (find-file-noselect file)))
        (unwind-protect
            (with-current-buffer buf
              (rary-image-insert-into-card "o" png)
              (should (string-suffix-p "[[file:plan.rary.assets/pic-1.png]]\n"
                                       (rary-node-text (rary-node "o"))))
              (set-buffer-modified-p nil))
          (kill-buffer buf))))))

(ert-deftest rary-inline-test-editor-insert-and-paste ()
  (rary-inline-test--with-dir
    (let ((png (rary-inline-test--png-file dir "shot.png")))
      (rary-inline-test--with-board
        (setq default-directory dir)
        (rary-add-node :id "a" :w 220 :h 40 :format 'org :text "Hello")
        (rary-add-node :id "p" :format 'plain :text "x")
        (let ((ed (rary-text-edit "a")))
          (with-current-buffer ed
            (should (rary-image--text-target))
            (should (eq (keymap-lookup rary-text-edit-mode-map "C-c C-x i") #'rary-image-edit-insert))
            (should (string-search "Image" (rary-text--header "a")))
            (goto-char (point-max))
            (rary-image-edit-insert png)
            (should (string-match-p "\\`Hello\n\\[\\[file:/.*/shot\\.png\\]\\]\n\\'" (buffer-string)))
            ;; C-y with a PNG image of another program on the clipboard.
            (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                      ((symbol-function 'gui-backend-selection-owner-p) (lambda (&rest _) nil))
                      ((symbol-function 'gui-get-selection)
                       (lambda (_sel type)
                         (if (eq type 'TARGETS) [TARGETS image/png] rary-inline-test--png))))
              (rary-image-edit-yank))
            (should (string-match-p "\\[\\[file:/.*/pasted-[0-9]+-[0-9]+\\.png\\]\\]\n\\'" (buffer-string)))
            ;; C-y with text: the normal yank.
            (kill-new "plain text")
            (rary-image-edit-yank)
            (should (string-suffix-p "plain text" (buffer-string)))
            (rary-text-edit-finish))
          (should-not (buffer-live-p ed)))
        ;; The save grows the node to show the two images.
        (should (= (rary-node-h (rary-node "a")) (ceiling (rary-core-text-height rary--board "a"))))
        (should (> (rary-node-h (rary-node "a")) 60))
        ;; A plain node: no Image button, and C-y yanks text.
        (let ((ed (rary-text-edit "p")))
          (with-current-buffer ed
            (should-not (rary-image--text-target))
            (should-not (string-search "Image" (rary-text--header "p")))
            (rary-text-edit-abort)))))))

(ert-deftest rary-inline-test-copy-between-boards ()
  (rary-inline-test--with-dir
    (let ((a-dir (expand-file-name "a/" dir))
          (b-dir (expand-file-name "b/" dir)))
      (rary-inline-test--svg a-dir "a.rary.assets/x.svg" 10 10)
      (make-directory b-dir)
      (rary-inline-test--with-board
        (setq default-directory a-dir)
        (rary-add-node :id "o" :format 'org :text "See [[file:a.rary.assets/x.svg]] and [[https://h.org/r.png]]")
        (rary-add-node :id "m" :format 'markdown :text "![x](a.rary.assets/x.svg)")
        (rary-select '("o" "m"))
        (rary-copy)
        ;; A paste on the same board keeps the text.
        (let ((ids (rary-paste)))
          (should (equal (mapcar (lambda (id) (rary-node-text (rary-node id))) ids)
                         (list "See [[file:a.rary.assets/x.svg]] and [[https://h.org/r.png]]"
                               "![x](a.rary.assets/x.svg)"))))
        ;; Duplicate on this board keeps it too, after a copy elsewhere.
        (let ((rary--clipboard-directory b-dir))
          (rary-select '("o"))
          (should (equal (rary-node-text (rary-node (car (rary-duplicate))))
                         "See [[file:a.rary.assets/x.svg]] and [[https://h.org/r.png]]"))))
      ;; A board in another directory: the absolute name, and the image still shows.
      (let ((x (abbreviate-file-name (expand-file-name "a.rary.assets/x.svg" a-dir))))
        (rary-inline-test--with-board
          (setq default-directory b-dir)
          (let ((ids (rary-paste)))
            (should (equal (mapcar (lambda (id) (rary-node-text (rary-node id))) ids)
                           (list (format "See [[file:%s]] and [[https://h.org/r.png]]" x)
                                 (format "![x](%s)" x))))
            (should (equal (rary-inline-test--images (rary-text-format (rary-node (car ids))))
                           `(((src . ,(expand-file-name x))) ((remote . "h.org"))))))))
      ;; A board in the parent directory: a relative name.
      (rary-inline-test--with-board
        (setq default-directory dir)
        (let ((ids (rary-paste)))
          (should (equal (rary-node-text (rary-node (car ids)))
                         "See [[file:a/a.rary.assets/x.svg]] and [[https://h.org/r.png]]")))))))

(ert-deftest rary-inline-test-org-escapes ()
  (let ((default-directory "/tmp/board/"))
    ;; A file name with [ and ], escaped as `org-link-escape' does.
    (should (equal (mapcar (lambda (e) (cdr (assq 'src e)))
                           (rary-inline-test--images
                            (rary-text-org-to-markup
                             "[[file:a\\[1\\].png]] [[file:b\\[x\\]\\.png][Cap]] [[file:c\\d.png]]")))
                   '("/tmp/board/a[1].png" "/tmp/board/b[x]\\.png" "/tmp/board/c\\d.png")))
    ;; A link that is not an image shows its unescaped target.
    (should (string-search ">file:x[2].org<" (rary-text-org-to-markup "[[file:x\\[2\\].org]]")))
    ;; The links that rary writes have the escapes.
    (rary-inline-test--with-dir
      (should (equal (rary-image--link (expand-file-name "a[1].png" dir) 'org dir) "[[file:a\\[1\\].png]]"))
      (should (equal (rary-image--link-name (expand-file-name "b]\\.png" dir) 'org dir)
                     (concat "file:" (org-link-escape "b]\\.png")))))
    ;; A move of the base keeps the escapes right.
    (should (equal (rary-image--relink "See [[file:a\\[1\\].png]]." 'org "/tmp/board/" "/tmp/other/" #'ignore)
                   "See [[file:/tmp/board/a\\[1\\].png]]."))))

(provide 'rary-inline-test)
;;; rary-inline-test.el ends here
