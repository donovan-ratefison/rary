;;; rary-look-test.el --- Tests for the board look of rary  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The appearance (auto, light, dark) and its button, the edge colors
;; and the background color and pattern.  Run with `make test'.

;;; Code:

(require 'ert)
(require 'rary)
(require 'rary-file)

(declare-function rary-core-render "rary-core" (board canvas width height view-x view-y zoom))
(declare-function rary-core-hit "rary-core" (board x y tolerance))
;; From test/rary-test.el, which `make test' loads too.
(declare-function rary-test--drag "rary-test" (events))

(defmacro rary-look-test--with-board (&rest body)
  "Run BODY in a new board buffer with an empty clipboard, then kill the buffer."
  (declare (indent 0))
  `(let ((buf (rary-board-create "*rary-look-test*"))
         (rary--clipboard nil) (rary--paste-count 0) (kill-ring nil) (kill-ring-yank-pointer nil)
         (interprogram-cut-function nil) (interprogram-paste-function nil)
         (rary-context-menu-functions nil))
     (unwind-protect
         (with-current-buffer buf ,@body)
       (kill-buffer buf))))

(defun rary-look-test--item (menu key)
  "Return the menu item KEY of MENU: (menu-item NAME COMMAND . PROPS)."
  (cdr (assq key (cdr menu))))

(defun rary-look-test--keys (menu)
  "Return the item keys of MENU in order."
  (mapcar #'car (cl-remove-if-not #'consp (cdr menu))))

(defun rary-look-test--state ()
  "Return a copy of the nodes in z-order and of the edges sorted by ID."
  (list (mapcar #'copy-rary-node (rary-nodes))
        (sort (mapcar #'copy-rary-edge (rary-edges))
              (lambda (a b) (string< (rary-edge-id a) (rary-edge-id b))))))

(defmacro rary-look-test--spy (fn var &rest body)
  "Run BODY with the module function FN wrapped: push each argument list on VAR."
  (declare (indent 2))
  `(let ((real (symbol-function ',fn)))
     (cl-letf (((symbol-function ',fn)
                (lambda (&rest args) (push (cdr args) ,var) (apply real args))))
       ,@body)))

(defun rary-look-test--contrast (a b)
  "Return the WCAG contrast ratio of the colors A and B."
  (let ((la (rary--luminance a)) (lb (rary--luminance b)))
    (/ (+ (max la lb) 0.05) (+ (min la lb) 0.05))))

(ert-deftest rary-look-test-palettes-have-contrast ()
  (dolist (p (list rary--light-theme rary--dark-theme))
    (pcase-let ((`[,bg ,fill ,border ,title ,text ,edge ,sel ,_] p))
      (dolist (c (list title text))
        (should (>= (rary-look-test--contrast c fill) 4.5))
        (should (>= (rary-look-test--contrast c bg) 4.5)))
      (should (>= (rary-look-test--contrast edge bg) 3.0))
      (should (>= (rary-look-test--contrast sel bg) 3.0))
      (should (> (rary-look-test--contrast border fill) 1.3))))
  (should-not (rary-dark-p rary--light-theme))
  (should (rary-dark-p rary--dark-theme)))

(ert-deftest rary-look-test-appearance-cycle ()
  (rary-look-test--with-board
    (let (themes changed (undo rary--undo))
      (add-hook 'rary-board-changed-hook (lambda () (push (rary-appearance) changed)) nil t)
      (should (eq (rary-appearance) 'auto))
      ;; In batch, auto is the default theme of the module.
      (should (equal (rary--look-theme) rary--default-theme))
      (rary-look-test--spy rary-core-set-theme themes
        (rary-set-appearance 'dark)
        (let ((sent (caar themes)))
          (should (equal (substring sent 0 7) (substring rary--dark-theme 0 7)))
          ;; The font stays the font of the theme.
          (should (equal (aref sent 7) (aref rary--default-theme 7))))
        ;; The toggle switches light and dark.
        (rary-toggle-appearance)
        (should (eq (rary-appearance) 'light))
        (should (equal (substring (caar themes) 0 7) (substring rary--light-theme 0 7)))
        (rary-toggle-appearance)
        (should (eq (rary-appearance) 'dark))
        ;; Auto: back to the theme, and the toggle goes to the other look.
        (rary-set-appearance 'auto)
        (should (equal (caar themes) rary--default-theme))
        (rary-toggle-appearance)
        (should (eq (rary-appearance) 'dark))
        ;; The same appearance again sends nothing.
        (setq themes nil)
        (rary-set-appearance 'dark)
        (should-not themes))
      (should (equal changed '(dark auto dark light dark)))
      ;; Not an undo step, and a bad value changes nothing.
      (should (eq rary--undo undo))
      (should-error (rary-set-appearance 'sepia))
      (should (eq (rary-appearance) 'dark)))
    (should (eq (lookup-key rary-mode-map "T") #'rary-toggle-appearance))))

(ert-deftest rary-look-test-appearance-button ()
  (rary-look-test--with-board
    (let ((moon (expand-file-name "icons/moon.svg" rary--directory))
          (sun (expand-file-name "icons/sun.svg" rary--directory))
          sent)
      (should (file-readable-p moon))
      (should (file-readable-p sun))
      (rary-look-test--spy rary-core-set-toolbar sent
        ;; No toolbar of the client: one button at the top right.  It shows
        ;; the look that a click gives.
        (rary-refresh-theme)
        (should (equal (caar sent) `["top-right" [["rary-appearance" ,moon "Dark appearance (T)"
                                                    "normal" "" nil]]]))
        (rary-set-appearance 'dark)
        (should (equal (caar sent) `["top-right" [["rary-appearance" ,sun "Light appearance (T)"
                                                    "normal" "" nil]]]))
        ;; A toolbar of the client: the button is at its end, after a separator.
        (rary-set-toolbar 'left '((:key a) (:key b :state off)))
        (should (equal (caar sent) `["left" [["a" nil "" "normal" "" nil]
                                             ["b" nil "" "off" "" nil]
                                             ["" nil "" "normal" "" nil]
                                             ["rary-appearance" ,sun "Light appearance (T)"
                                              "normal" "" nil]]]))
        (should (equal (rary-toolbar) '(left ((:key a) (:key b :state off)))))
        (rary-update-toolbar-button 'a :badge "2")
        (should (= (length (aref (caar sent) 1)) 4))
        ;; The client removes its toolbar: the button stays.
        (rary-set-toolbar nil nil)
        (should (equal (aref (caar sent) 0) "top-right"))
        ;; The option nil: no button, and no toolbar at all.
        (setq-local rary-appearance-button nil)
        (rary-refresh-theme)
        (should (equal (car sent) '(nil)))
        (rary-set-toolbar 'top '((:key a)))
        (should (equal (caar sent) ["top" [["a" nil "" "normal" "" nil]]]))
        (rary-set-toolbar nil nil)
        (kill-local-variable 'rary-appearance-button)
        (rary-refresh-theme))
      ;; The module draws the button and finds it.
      (when (fboundp 'rary-core-render)
        (let ((canvas (list 'image :type 'canvas :id 'rary-look-test :data-width 300 :data-height 200)))
          (rary-core-render rary--board canvas 300 200 0 0 1)
          ;; The bar is 44 wide, 8 from the right side: the button is 248 to 292.
          (should (equal (rary-hit 270 30) '(toolbar rary-appearance)))
          (should-not (rary-hit 200 30))))))
  ;; A click on the button toggles the appearance and does not run the
  ;; hook of the client.
  (skip-unless (fboundp 'rary-test--drag))
  (let ((buf (rary-board-create "*rary-look-test*"))
        (old (window-buffer))
        clicks)
    (unwind-protect
        (progn
          (switch-to-buffer buf)
          (add-hook 'rary-toolbar-functions (lambda (key) (push key clicks)) nil t)
          (cl-letf (((symbol-function 'rary-core-hit) (lambda (&rest _) ["toolbar" "rary-appearance"])))
            (rary-test--drag '((10 . 10) (10 . 10))))
          (should (eq (rary-appearance) 'dark))
          (should-not clicks))
      (switch-to-buffer old)
      (kill-buffer buf))))

(define-derived-mode rary-look-test-mode rary-mode "Look"
  "A board without the appearance button."
  (setq-local rary-appearance-button nil))

(ert-deftest rary-look-test-mode-body-turns-the-button-off ()
  ;; A mode derived from `rary-mode' turns the button off in its body.
  (let (sent)
    (rary-look-test--spy rary-core-set-toolbar sent
      (with-temp-buffer
        (rary-look-test-mode)
        (should (equal (car sent) '(nil)))))))

(ert-deftest rary-look-test-edge-color ()
  (progn
    (rary-look-test--with-board
      (rary-add-node :id "a")
      (rary-add-node :id "b" :x 300)
      (rary-add-node :id "c" :x 600)
      (rary-add-edge "a" "b" :id "ab")
      (rary-add-edge "b" "c" :id "bc" :color #xdbeafe)
      (should (eql (rary-edge-color (rary-edge "bc")) #xdbeafe))
      (should-error (rary-update-edge "ab" :color "red") :type 'wrong-type-argument)
      (let ((s0 (rary-look-test--state)) colors)
        (rary-look-test--spy rary-core-set-edge-color colors
          ;; All selected edges, one undo step.
          (rary-select nil '("ab" "bc"))
          (rary-set-edge-color #xfee2e2)
          (should (equal (mapcar #'rary-edge-color (list (rary-edge "ab") (rary-edge "bc")))
                         '(#xfee2e2 #xfee2e2)))
          (should (member '("ab" #xfee2e2) colors))
          (rary-undo)
          (should (equal (rary-look-test--state) s0))
          (should (member '("ab" nil) colors))
          ;; The edge menu: Color with the node palette, Default and Custom...
          (let* ((m (rary-context-menu '(edge "bc") 0 0))
                 (sub (nth 2 (rary-look-test--item m 'color))))
            (should (equal (rary-look-test--keys sub)
                           (append (mapcar (lambda (c) (intern (car c))) rary-colors)
                                   '(Default custom))))
            (should (equal (plist-get (nthcdr 3 (rary-look-test--item sub 'Blue)) :button) '(:radio . t)))
            (funcall (nth 2 (rary-look-test--item sub 'Default)))
            (should-not (rary-edge-color (rary-edge "ab")))
            (should-not (rary-edge-color (rary-edge "bc")))
            (rary-undo)
            (should (equal (rary-look-test--state) s0)))
          ;; The module gets the colors again after a full sync.
          (setq colors nil)
          (rary--sync)
          (should (equal colors '(("bc" #xdbeafe)))))
        ;; A copy keeps the color, a delete and its undo too.
        (rary-select '("b" "c"))
        (rary-copy)
        (let ((new (rary-paste)))
          (should (eql (rary-edge-color (car (rary-node-edges (car new)))) #xdbeafe)))
        (rary-delete-edge "bc")
        (rary-undo)
        (should (eql (rary-edge-color (rary-edge "bc")) #xdbeafe))))))

(ert-deftest rary-look-test-background ()
  (rary-look-test--with-board
    (let (patterns themes changed)
      (add-hook 'rary-board-changed-hook (lambda () (push (rary-background) changed)) nil t)
      (should (equal (rary-background) '(:color nil :pattern dots)))
      (rary-look-test--spy rary-core-set-pattern patterns
        (rary-look-test--spy rary-core-set-theme themes
          (rary-set-background :pattern 'grid)
          (should (equal (car patterns) '("grid")))
          ;; A key that is not given does not change.
          (rary-set-background :color #xf1f4f8)
          (should (equal (rary-background) '(:color #xf1f4f8 :pattern grid)))
          (should (eql (aref (caar themes) 0) #xf1f4f8))
          ;; A tint shows the color of the look: the dark tint on a dark board.
          (rary-set-appearance 'dark)
          (should (eql (aref (caar themes) 0) #x181b21))
          (rary-set-appearance 'light)
          (should (eql (aref (caar themes) 0) #xf1f4f8))
          ;; A custom color stays.
          (rary-set-background :color #x123456)
          (rary-set-appearance 'dark)
          (should (eql (aref (caar themes) 0) #x123456))
          (rary-set-appearance 'auto)))
      ;; Each change is one undo step.
      (rary-undo)
      (should (equal (rary-background) '(:color #xf1f4f8 :pattern grid)))
      (rary-undo)
      (rary-undo)
      (should (equal (rary-background) '(:color nil :pattern dots)))
      (rary-redo)
      (should (equal (rary-background) '(:color nil :pattern grid)))
      ;; 7 changes, 3 undo steps and 1 redo step.
      (should (= (length changed) 11))
      ;; Bad values change nothing.
      (should-error (rary-set-background :pattern 'stripes))
      (should-error (rary-set-background :color "white") :type 'wrong-type-argument)
      (should (equal (rary-background) '(:color nil :pattern grid)))
      (rary-set-background :pattern nil)
      (should (eq (plist-get (rary-background) :pattern) 'dots)))))

(ert-deftest rary-look-test-background-menu ()
  (progn
    (rary-look-test--with-board
      (let* ((m (rary-context-menu nil 0 0))
             (look (nth 2 (rary-look-test--item m 'appearance)))
             (bg (nth 2 (rary-look-test--item m 'background)))
             (colors (nth 2 (rary-look-test--item bg 'color)))
             (patterns (nth 2 (rary-look-test--item bg 'pattern))))
        (should (equal (rary-look-test--keys look) '(auto light dark)))
        (should (equal (plist-get (nthcdr 3 (rary-look-test--item look 'auto)) :button) '(:radio . t)))
        (should (equal (rary-look-test--keys bg) '(color pattern)))
        (should (equal (rary-look-test--keys colors)
                       (append (mapcar (lambda (c) (intern (car c))) rary-background-colors)
                               '(default custom))))
        (should (equal (rary-look-test--keys patterns) '(dots grid cross lines none)))
        (should (equal (plist-get (nthcdr 3 (rary-look-test--item patterns 'dots)) :button) '(:radio . t)))
        (funcall (nth 2 (rary-look-test--item look 'dark)))
        (should (eq (rary-appearance) 'dark))
        (funcall (nth 2 (rary-look-test--item patterns 'cross)))
        (should (eq (plist-get (rary-background) :pattern) 'cross))
        ;; On a dark board, a tint sets its dark color.
        (funcall (nth 2 (rary-look-test--item colors 'Sage)))
        (should (eql (plist-get (rary-background) :color) #x181c19)))
      (let* ((m (rary-context-menu nil 0 0))
             (bg (nth 2 (rary-look-test--item m 'background))))
        (should (equal (plist-get (nthcdr 3 (rary-look-test--item (nth 2 (rary-look-test--item bg 'color)) 'Sage))
                                  :button)
                       '(:radio . t)))
        (funcall (nth 2 (rary-look-test--item (nth 2 (rary-look-test--item bg 'color)) 'default)))
        (should-not (plist-get (rary-background) :color))))))

(ert-deftest rary-look-test-file-round-trip ()
  (let* ((dir (make-temp-file "rary-look-test-" t))
         (file (expand-file-name "b.rary" dir)))
    (unwind-protect
        (progn
          (rary-look-test--with-board
            (rary-add-node :id "a")
            (rary-add-node :id "b" :x 300)
            (rary-add-edge "a" "b" :id "ab" :color #x2563eb)
            ;; The defaults are not written.
            (rary-file-write file)
            (with-temp-buffer
              (insert-file-contents file)
              (should-not (search-forward "\"board\"" nil t))
              (goto-char (point-min))
              (should (search-forward "\"color\":2450411" nil t)))
            (rary-set-appearance 'dark)
            (rary-set-background :color #xf7f5f0 :pattern 'lines)
            (rary-file-write file))
          (with-temp-buffer
            (insert-file-contents file)
            (should (search-forward "\"board\": {\"appearance\":\"dark\",\"background\":16250352,\"pattern\":\"lines\"}" nil t)))
          (let ((buf (find-file-noselect file)))
            (unwind-protect
                (with-current-buffer buf
                  (should (eq (rary-appearance) 'dark))
                  (should (equal (rary-background) '(:color #xf7f5f0 :pattern lines)))
                  (should (eql (rary-edge-color (rary-edge "ab")) #x2563eb))
                  (should-not rary--undo)
                  (should-not (buffer-modified-p))
                  ;; A change of the settings marks the buffer modified.
                  (rary-set-appearance 'light)
                  (should (buffer-modified-p))
                  (set-buffer-modified-p nil)
                  (rary-set-background :pattern 'none)
                  (should (buffer-modified-p))
                  (set-buffer-modified-p nil))
              (kill-buffer buf)))
          ;; A bad board object is an error; an old file has the defaults.
          (with-temp-file file
            (insert "{\"rary\": 1, \"board\": {\"pattern\":\"stripes\"}, \"nodes\": [], \"edges\": []}"))
          (should-error (rary-file--parse file) :type 'user-error)
          (with-temp-file file
            (insert "{\"rary\": 1, \"board\": {\"appearance\":3}, \"nodes\": [], \"edges\": []}"))
          (should-error (rary-file--parse file) :type 'user-error)
          (with-temp-file file
            (insert "{\"rary\": 1, \"nodes\": [], \"edges\": [{\"id\":\"e\",\"from\":\"a\",\"to\":\"b\",\"color\":\"red\"}]}"))
          (should-error (rary-file--parse file) :type 'user-error)
          (with-temp-file file
            (insert "{\"rary\": 1, \"nodes\": [], \"edges\": []}"))
          (should (equal (nth 3 (rary-file--parse file))
                         '(:appearance auto :background nil :pattern dots))))
      (delete-directory dir t))))

(ert-deftest rary-look-test-fit-leaves-the-truncation-edge ()
  ;; Emacs keeps the width of the truncation glyph free at the right
  ;; side of a line with no right fringe: the canvas leaves it, plus one
  ;; pixel that the default face fills in the board background color.
  (let ((buf (rary-board-create "*rary-look-test*"))
        (old (window-buffer)))
    (unwind-protect
        (progn
          (switch-to-buffer buf)
          (let ((glyph (display-table-slot buffer-display-table 'truncation)))
            (should (eq (glyph-char glyph) ?\s))
            (should (eq (glyph-face glyph) 'rary--edge-glyph)))
          (should (= (rary--edge (selected-window)) 0))
          (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                    ((symbol-function 'string-pixel-width) (lambda (&rest _) 1))
                    ((symbol-function 'rary-redraw) #'ignore))
            (should (= (rary--edge (selected-window)) 2))
            (rary--fit (selected-window))
            (should (= (rary--width) (- (window-body-width nil t) 2))))
          ;; The default face has the background of the board, one remap.
          (let ((bg (lambda () (cl-loop for e in (alist-get 'default face-remapping-alist)
                                        when (and (consp e) (plist-get e :background))
                                        collect (plist-get e :background)))))
            (should (equal (funcall bg) (list (format "#%06x" (aref (rary--look-theme) 0)))))
            (rary-set-appearance 'dark)
            (should (equal (funcall bg) (list (format "#%06x" (aref rary--dark-theme 0)))))
            (rary-set-background :color #x123456)
            (should (equal (funcall bg) '("#123456")))))
      (switch-to-buffer old)
      (kill-buffer buf))))

(ert-deftest rary-look-test-appearance-changed-hook ()
  (rary-look-test--with-board
    (let (looks)
      (add-hook 'rary-appearance-changed-hook (lambda () (push (rary-dark-p) looks)) nil t)
      ;; In batch, auto is the light default theme: light keeps the look.
      (rary-set-appearance 'light)
      (should-not looks)
      (rary-set-appearance 'dark)
      (should (equal looks '(t)))
      (rary-toggle-appearance)
      (should (equal looks '(nil t)))
      ;; The same look again, a background or a font change: no run.
      (rary-set-appearance 'auto)
      (rary-set-background :pattern 'grid)
      (rary-refresh-theme)
      (should (equal looks '(nil t)))
      ;; In auto, a theme change that gives a dark look runs it.
      (let ((rary-theme-function (lambda () (let ((v (copy-sequence rary--dark-theme)))
                                              (aset v 7 (aref rary--default-theme 7))
                                              v))))
        (rary--theme-changed))
      (should (equal looks '(t nil t)))
      ;; The hook runs in the board buffer.
      (let (buffers)
        (add-hook 'rary-appearance-changed-hook (lambda () (push (current-buffer) buffers)) nil t)
        (with-temp-buffer (with-current-buffer buf (rary-set-appearance 'light)))
        (should (equal buffers (list buf)))))))

(provide 'rary-look-test)
;;; rary-look-test.el ends here
