;;; rary-live-test.el --- Tests for rary-live  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run in batch: no board is shown.  A test that needs a visible
;; board binds `rary--visible-p' and gives the canvas a size.

;;; Code:

(require 'ert)
(require 'rary-live)
(require 'rary-file)
(require 'xml)

(declare-function rary-core-text-height "rary-core" (board id))

(defmacro rary-live-test--with-board (&rest body)
  "Run BODY in a new board buffer with a 1000 x 800 canvas, then kill it."
  (declare (indent 0))
  `(let ((buf (rary-board-create "*rary-live-test*")))
     (unwind-protect
         (with-current-buffer buf
           (setf (plist-get (cdr rary--canvas) :data-width) 1000
                 (plist-get (cdr rary--canvas) :data-height) 800)
           ,@body)
       (kill-buffer buf))))

(defmacro rary-live-test--with-source (var text &rest body)
  "Run BODY with VAR bound to a new buffer with TEXT, then kill the buffer."
  (declare (indent 2))
  `(let ((,var (generate-new-buffer "*rary-live-src*")))
     (unwind-protect
         (progn (with-current-buffer ,var (insert ,text)) ,@body)
       (when (buffer-live-p ,var)
         (let ((kill-buffer-query-functions nil))
           (kill-buffer ,var))))))

(defun rary-live-test--valid-p (markup)
  "Return non-nil when MARKUP is well-formed and has no bad characters."
  (and (not (string-match-p rary-live--bad-char markup))
       (with-temp-buffer
         (insert "<markup>" markup "</markup>")
         (ignore-errors (xml-parse-region (point-min) (point-max))))))

(defun rary-live-test--plain (rows)
  "Return ROWS as plain strings."
  (mapcar #'substring-no-properties rows))

(defun rary-live-test--wait (pred &optional seconds)
  "Wait until PRED returns non-nil, at most SECONDS (default 10).
Return its value."
  (let ((end (+ (float-time) (or seconds 10))) v)
    (while (and (not (setq v (funcall pred))) (< (float-time) end))
      (accept-process-output nil 0.05))
    v))

(defun rary-live-test--ticks ()
  "Return the pending timers of `rary-live--tick'."
  (cl-remove-if-not (lambda (tm) (eq (timer--function tm) #'rary-live--tick)) timer-list))

;;; Markup

(ert-deftest rary-live-test-escape-and-faces ()
  (rary-live-test--with-source src
      (concat "a <b> & c\n"
              (propertize "red" 'face '(:foreground "#ff0000" :weight bold)) " "
              (propertize "it" 'font-lock-face '(:slant italic :underline t)) " "
              (propertize "kw" 'face '(bold (:background "#00ff00"))) "\n"
              "ansi \e[31mred\e[0m \e[1mbold\e[0m\n"
              "bad" (string 7 0 #x1b #x7f #x3fff90 #xfffe) "end\n"
              "\t<tab>\n")
    (let* ((rows (rary-live--rows src 10 80 nil))
           (m (rary-live-rows-markup rows)))
      (should (rary-live-test--valid-p m))
      (should (equal (rary-live-test--plain rows)
                     '("a <b> & c" "red it kw" "ansi red bold" "bad��end" "        <tab>")))
      (should (string-search "a &lt;b&gt; &amp; c" m))
      (should (string-search "<span foreground=\"#ff0000\" weight=\"bold\">red</span>" m))
      (should (string-search "<span style=\"italic\" underline=\"single\">it</span>" m))
      (should (string-search "<span background=\"#00ff00\" weight=\"bold\">kw</span>" m))
      (should (string-search ">red</span>" (nth 2 (split-string m "\n"))))
      (should (string-search "weight=\"bold\">bold</span>" m))
      ;; The module reads the markup: it must be valid UTF-8 without raw bytes.
      (should (equal (encode-coding-string m 'utf-8)
                     (encode-coding-string (decode-coding-string
                                            (encode-coding-string m 'utf-8) 'utf-8)
                                           'utf-8))))))

(ert-deftest rary-live-test-long-lines-cut ()
  (rary-live-test--with-source src (concat (make-string 5000 ?x) "\nshort\n")
    (should (equal (mapcar #'length (rary-live--rows src 10 30 nil)) '(30 5)))
    ;; A buffer with visual lines wraps: the last rows are the end.
    (with-current-buffer src (visual-line-mode 1))
    (let ((rows (rary-live--rows src 3 30 t)))
      (should (equal (rary-live-test--plain rows) (list (make-string 30 ?x) (make-string 20 ?x) "short"))))))

(ert-deftest rary-live-test-invisible-and-display ()
  (rary-live-test--with-source src "* Head\nbody 1\nbody 2\n* Next\nshown SECRET text\n"
    (with-current-buffer src
      (org-mode)
      (goto-char (point-min))
      (org-fold-hide-subtree)
      (goto-char (point-min))
      (search-forward "SECRET")
      (put-text-property (match-beginning 0) (match-end 0) 'display "public"))
    (should (equal (rary-live-test--plain (rary-live--rows src 10 80 nil))
                   '("* Head..." "* Next" "shown public text")))))

(ert-deftest rary-live-test-tail-and-top ()
  (rary-live-test--with-source src (mapconcat #'number-to-string (number-sequence 1 50) "\n")
    (should (equal (rary-live-test--plain (rary-live--rows src 3 10 t)) '("48" "49" "50")))
    (should (equal (rary-live-test--plain (rary-live--rows src 3 10 nil)) '("1" "2" "3")))
    (rary-live-test--with-board
      (let* ((id (rary-live-add-buffer src 0 0))
             (node (rary-node id)))
        ;; A fundamental buffer shows its top, a comint buffer its end.
        (should-not (rary-live--tail-p node src))
        (with-current-buffer src (comint-mode))
        (should (rary-live--tail-p node src))
        (rary-live-toggle-tail id)
        (should (equal (rary-live--data (rary-node id) :live-view) "top"))
        (should-not (rary-live--tail-p (rary-node id) src))
        (rary-undo)
        (should (rary-live--tail-p (rary-node id) src))))))

(ert-deftest rary-live-test-lines-and-columns ()
  (rary-live-test--with-board
    (rary-live-test--with-source src "x"
      (let* ((id (rary-live-add-buffer src 0 0))
             (node (rary-node id)))
        (pcase-let ((`(,lh ,base ,cw ,pad) (rary-live--measure)))
          (should (< 8 lh 40))
          (should (< 3 cw 20))
          (rary-update-node id :w (+ pad (* 40 cw)) :h (+ base (* 10 lh)))
          (should (equal (rary-live--fit node) '(10 . 40)))
          (rary-update-node id :w (+ pad (* 80.5 cw)) :h (+ base (* 20.5 lh)))
          (should (equal (rary-live--fit node) '(20 . 80)))
          ;; The node shows all rows of the fit: the module needs no more height.
          (with-current-buffer src
            (erase-buffer)
            (insert (mapconcat (lambda (_) (make-string 100 ?M)) (number-sequence 1 30) "\n")))
          (rary-live--refresh id)
          (should (<= (rary-core-text-height rary--board id) (+ (rary-node-h node) 0.5)))
          ;; The probe node of the measure is not in the module scene.
          (should-error (rary-core-text-height rary--board rary-live--probe)))))))

;;; Refresh

(ert-deftest rary-live-test-debounce ()
  (rary-live-test--with-board
    (rary-live-test--with-source src "start\n"
      (cl-letf (((symbol-function 'rary--visible-p) #'always))
        (let* ((id (rary-live-add-buffer src 0 0))
               (count 0))
          (rary-live-toggle-tail id)
          (advice-add 'rary-live--refresh :before (lambda (&rest _) (cl-incf count))
                      '((name . rary-live-test)))
          (unwind-protect
              (progn
                (with-current-buffer src
                  (dotimes (i 500) (insert (format "line %d\n" i))))
                (should (= (length (rary-live-test--ticks)) 1))
                (rary-live-test--wait (lambda () (null rary-live--timer)) 2)
                (should (= count 1))
                (should (equal (car (last (rary-live-test--plain
                                           (rary-live--st-rows (rary-live--state id)))))
                               "line 499")))
            (advice-remove 'rary-live--refresh 'rary-live-test)))))))

(ert-deftest rary-live-test-outside-view ()
  (rary-live-test--with-board
    (rary-live-test--with-source src "a\n"
      (cl-letf (((symbol-function 'rary--visible-p) #'always))
        (let ((far (rary-live-add-buffer src 5000 5000))
              (near (rary-live-add-buffer src 0 0)))
          (rary-set-view 0 0 1.0)
          (with-current-buffer src (insert "b\n"))
          (rary-live--tick (current-buffer))
          ;; The near node refreshed, the far node stays dirty.
          (should (equal rary-live--dirty (list far)))
          (should (member "b" (rary-live-test--plain (rary-live--st-rows (rary-live--state near)))))
          (should-not (member "b" (rary-live-test--plain (rary-live--st-rows (rary-live--state far)))))
          ;; A pan that shows it refreshes it.
          (rary-set-view 4900 4900 1.0)
          (rary-live--tick (current-buffer))
          (should-not rary-live--dirty)
          (should (member "b" (rary-live-test--plain (rary-live--st-rows (rary-live--state far))))))))
    ;; A board that no window shows refreshes nothing.
    (rary-live-test--with-source src "a\n"
      (let ((id (rary-live-add-buffer src 0 0)))
        (with-current-buffer src (insert "b\n"))
        (rary-live--tick (current-buffer))
        (should (equal rary-live--dirty (list id)))))))

(ert-deftest rary-live-test-cleanup ()
  (rary-live-test--with-source src "a\n"
    (let ((board (rary-board-create "*rary-live-cleanup*")))
      (with-current-buffer board
        (let ((a (rary-live-add-buffer src 0 0))
              (b (rary-live-add-buffer src 0 400)))
          (with-current-buffer src
            (should (memq #'rary-live--source-changed after-change-functions))
            (should (= (length rary-live--watchers) 2)))
          (with-current-buffer src (insert "b\n"))
          (should (rary-live-test--ticks))
          ;; Delete one node: the other still watches.
          (rary-delete-node a)
          (with-current-buffer src
            (should (equal rary-live--watchers (list (cons board b)))))
          ;; Undo brings the node back and it watches again.
          (rary-undo)
          (with-current-buffer src (should (= (length rary-live--watchers) 2)))
          ;; Detach makes a plain node with the text, without hooks.
          (rary-live-detach b)
          (should (eq (rary-node-format (rary-node b)) 'plain))
          (should (string-search "a" (rary-node-text (rary-node b))))
          (with-current-buffer src (should (= (length rary-live--watchers) 1)))))
      (kill-buffer board)
      (should-not (rary-live-test--ticks))
      (with-current-buffer src
        (should-not rary-live--watchers)
        (should-not (memq #'rary-live--source-changed after-change-functions))
        (should-not (memq #'rary-live--source-killed kill-buffer-hook))))))

(ert-deftest rary-live-test-buffer-killed ()
  (rary-live-test--with-board
    (let* ((src (get-buffer-create "*rary-live-killed*"))
           (id (progn (with-current-buffer src (insert "last words\n"))
                      (rary-live-add-buffer src 0 0))))
      (kill-buffer src)
      (should (eq (rary-live--st-status (rary-live--state id)) 'closed))
      (should (string-prefix-p "[closed] " (rary-node-title (rary-node id))))
      (let ((m (rary-live-format (rary-node id))))
        (should (string-search "Buffer closed" m))
        (should (string-search "last words" m))
        (should (rary-live-test--valid-p m)))
      ;; A restart of a node without a kind finds a new buffer with the name.
      (with-current-buffer (get-buffer-create "*rary-live-killed*") (insert "again\n"))
      (rary-live-restart (list id) t)
      (should (eq (rary-live--st-status (rary-live--state id)) 'live))
      (should (member "again" (rary-live-test--plain (rary-live--st-rows (rary-live--state id)))))
      (kill-buffer "*rary-live-killed*"))))

;;; Commands, files and security

(ert-deftest rary-live-test-command-status ()
  (rary-live-test--with-board
    (let* ((dir (make-temp-file "rary-live-test-" t))
           (ok (rary-live-add-command "echo hello" dir 0 0))
           (bad (rary-live-add-command "echo oops; exit 3" dir 0 400)))
      (unwind-protect
          (progn
            (should (string-prefix-p "[running] " (rary-node-title (rary-node ok))))
            (rary-live-test--wait (lambda () (and (eq (rary-live--st-status (rary-live--state ok)) 'done)
                                                  (eq (rary-live--st-status (rary-live--state bad)) 'failed))))
            (should (string-prefix-p "[exit 0] " (rary-node-title (rary-node ok))))
            (should (string-prefix-p "[failed, exit 3] " (rary-node-title (rary-node bad))))
            ;; Run again: it ran in this session, so no question.
            (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) (error "Asked"))))
              (rary-live-run-again ok))
            (should (eq (rary-live--st-status (rary-live--state ok)) 'running))
            (rary-live-test--wait (lambda () (eq (rary-live--st-status (rary-live--state ok)) 'done))))
        (dolist (id (list ok bad))
          (let ((kill-buffer-query-functions nil))
            (kill-buffer (rary-live--st-buffer (rary-live--state id)))))
        (delete-directory dir t)))))

(ert-deftest rary-live-test-save-load-runs-nothing ()
  (let* ((dir (make-temp-file "rary-live-test-" t))
         (marker (expand-file-name "ran" dir))
         (log (expand-file-name "a.log" dir))
         (board-file (expand-file-name "b.rary" dir))
         asked)
    (unwind-protect
        (progn
          (write-region "log line\n" nil log nil 'silent)
          (rary-live-test--with-board
            (setq default-directory (file-name-as-directory dir))
            (rary-add-node :id "cmd" :format 'live
                           :data (list :live-buffer "*rary-live-test-cmd*" :live-kind "command"
                                       :live-command (format "touch %s" marker) :live-dir dir))
            (rary-add-node :id "sh" :format 'live
                           :data (list :live-buffer "*rary-live-test-sh*" :live-kind "shell"
                                       :live-dir dir))
            (rary-live-add-file log 0 400)
            (rary-file-write board-file))
          (let ((kill-buffer-query-functions nil))
            (kill-buffer (find-buffer-visiting log)))
          (let ((board (find-file-noselect board-file)))
            (unwind-protect
                (with-current-buffer board
                  ;; Nothing runs on load: no process, no marker.
                  (should-not (file-exists-p marker))
                  (should-not (get-buffer "*rary-live-test-sh*"))
                  (should (eq (rary-live--st-status (rary-live--state "cmd")) 'not-started))
                  (should (string-prefix-p "[not started] " (rary-node-title (rary-node "cmd"))))
                  (should (string-search "Not started" (rary-live-format (rary-node "sh"))))
                  ;; A file node reopens: reading a file runs nothing.
                  (let ((file-node (cl-find-if (lambda (n) (equal (rary-live--data n :live-kind) "file"))
                                               (rary-nodes))))
                    (should (eq (rary-live--st-status (rary-live--state (rary-node-id file-node))) 'live))
                    (should (member "log line" (rary-live-test--plain
                                                (rary-live--st-rows
                                                 (rary-live--state (rary-node-id file-node)))))))
                  ;; Restart all: the question lists what runs; no runs nothing.
                  (cl-letf (((symbol-function 'yes-or-no-p)
                             (lambda (prompt) (setq asked prompt) nil)))
                    (should-error (rary-live-restart-all t) :type 'user-error))
                  (should (string-search (format "command \"touch %s\" in %s" marker dir) asked))
                  (should (string-search (format "shell in %s" dir) asked))
                  (should-not (string-search "a.log" asked))
                  (should-not (file-exists-p marker))
                  ;; Yes runs the command.
                  (cl-letf (((symbol-function 'yes-or-no-p) #'always))
                    (rary-live-restart (list "cmd") t))
                  (should (rary-live-test--wait (lambda () (file-exists-p marker))))
                  (let ((kill-buffer-query-functions nil))
                    (kill-buffer (rary-live--st-buffer (rary-live--state "cmd")))))
              (kill-buffer board))))
      (delete-directory dir t))))

(ert-deftest rary-live-test-delete-asks-to-kill ()
  (rary-live-test--with-board
    (rary-live-test--with-source other "not made by rary\n"
      (let* ((made (generate-new-buffer "*rary-live-made*"))
             (a (rary-live-add-buffer other 0 0))
             (b (progn (rary-live--add made nil 0 400 t))))
        ;; A delete from Lisp does not ask.
        (rary-delete-node b)
        (should-not (memq #'rary-live--ask-kill (default-value 'post-command-hook)))
        (rary-undo)
        ;; The delete command asks for the buffer that rary made only.
        (rary-select (list a b))
        (let ((this-command 'rary-delete-selection) prompt)
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (p) (setq prompt p) t)))
            (rary-delete-selection t)
            (should (memq #'rary-live--ask-kill (default-value 'post-command-hook)))
            (run-hooks 'post-command-hook))
          (should (string-search "*rary-live-made*" prompt))
          (should-not (string-search (buffer-name other) prompt)))
        (should-not (buffer-live-p made))
        (should (buffer-live-p other))
        (should-not (memq #'rary-live--ask-kill (default-value 'post-command-hook)))))))

(ert-deftest rary-live-test-babel ()
  (rary-live-test--with-board
    (let ((org-confirm-babel-evaluate nil)
          (src (rary-add-node :id "org" :format 'org :w 300
                              :text "* B\n#+begin_src emacs-lisp\n(+ 40 2)\n#+end_src\n")))
      (rary-select (list src))
      (let* ((id (rary-live-add-babel))
             (buf (rary-live--st-buffer (rary-live--state id))))
        (should (equal (with-current-buffer buf (buffer-string)) "42"))
        (should (eq (rary-live--st-status (rary-live--state id)) 'done))
        (should (eq (rary-edge-kind (rary--edge-between "org" id)) 'arrow))
        ;; The node text is not changed: the result is silent.
        (should-not (string-search "RESULTS" (rary-node-text (rary-node "org"))))
        ;; The Babel confirmation is honored: a refusal runs nothing.
        (let ((org-confirm-babel-evaluate t))
          (cl-letf (((symbol-function 'yes-or-no-p) #'ignore)
                    ((symbol-function 'y-or-n-p) #'ignore))
            (rary-update-node "org" :text "* B\n#+begin_src emacs-lisp\n(+ 1 1)\n#+end_src\n")
            (rary-live--babel-run id)))
        (should (equal (with-current-buffer buf (buffer-string)) "Evaluation refused."))
        (should (eq (rary-live--st-status (rary-live--state id)) 'failed))
        (kill-buffer buf)))))

(ert-deftest rary-live-test-babel-org-file ()
  (let* ((org-confirm-babel-evaluate nil)
         (file (make-temp-file "rary-live-test-" nil ".org"
                               "* H\n#+begin_src emacs-lisp\n(* 6 7)\n#+end_src\n"))
         (org (find-file-noselect file)))
    (unwind-protect
        (rary-live-test--with-board
          (let ((board (current-buffer)) id)
            (with-current-buffer org
              (goto-char (point-min))
              (search-forward "(* 6")
              (setq id (rary-live-add-babel)))
            (should (eq (current-buffer) board))
            (let ((buf (rary-live--st-buffer (rary-live--state id))))
              (should (equal (with-current-buffer buf (buffer-string)) "42"))
              (should (equal (rary-live--data (rary-node id) :live-babel-pos) 5))
              ;; The Org buffer is not changed: the result is silent.
              (should-not (buffer-modified-p org))
              ;; Run again reads the block again.
              (with-current-buffer org
                (goto-char (point-min))
                (search-forward "(* 6 7)")
                (replace-match "(* 6 8)"))
              (rary-live-run-again id)
              (should (equal (with-current-buffer buf (buffer-string)) "48"))
              (kill-buffer buf))))
      (with-current-buffer org (set-buffer-modified-p nil))
      (kill-buffer org)
      (delete-file file))))

(ert-deftest rary-live-test-context-menu ()
  (rary-live-test--with-board
    (rary-live-test--with-source src "a\n"
      (let ((id (rary-live-add-buffer src 0 0)))
        (rary-select (list id))
        (let ((menu (rary-context-menu (list 'node id 'body) 10 10)))
          (dolist (key '(rary-live-focus rary-live-open-side rary-live-open-bottom
                                         rary-live-toggle-tail rary-live-detach rary-live-restart))
            (should (lookup-key menu (vector key))))
          (should-not (lookup-key menu [rary-text-edit])))
        (let ((live (lookup-key (rary-context-menu nil 10 10) [rary-live])))
          (should (keymapp live))
          (dolist (key '(buffer shell command file restart-all))
            (should (lookup-key live (vector key)))))
        (should-error (rary-live--rename id) :type 'user-error)))))

(ert-deftest rary-live-test-shell ()
  (rary-live-test--with-board
    (let* ((dir (make-temp-file "rary-live-test-" t))
           (id (rary-live-add-shell dir 0 0))
           (buf (rary-live--st-buffer (rary-live--state id))))
      (unwind-protect
          (progn
            (should (process-live-p (get-buffer-process buf)))
            (should (equal (rary-live--data (rary-node id) :live-kind) "shell"))
            ;; Wait for the prompt: input before it can be lost.
            (should (rary-live-test--wait (lambda () (> (buffer-size buf) 0))))
            (with-current-buffer buf
              (goto-char (point-max))
              (insert "echo rary-$((40+2))")
              (comint-send-input))
            (should (rary-live-test--wait
                     (lambda () (with-current-buffer buf
                                  (save-excursion (goto-char (point-min))
                                                  (re-search-forward "^rary-42" nil t))))))
            (rary-live--refresh id)
            (should (member "rary-42" (rary-live-test--plain (rary-live--st-rows (rary-live--state id)))))
            ;; Kill the shell: the node is closed.  A restart makes a new shell.
            (let ((kill-buffer-query-functions nil))
              (kill-buffer buf))
            (should (eq (rary-live--st-status (rary-live--state id)) 'closed))
            (cl-letf (((symbol-function 'yes-or-no-p) #'always))
              (rary-live-restart (list id) t))
            (setq buf (rary-live--st-buffer (rary-live--state id)))
            (should (process-live-p (get-buffer-process buf)))
            (should (equal (rary-live--data (rary-node id) :live-buffer) (buffer-name buf))))
        (let ((kill-buffer-query-functions nil))
          (kill-buffer buf))
        (delete-directory dir t)))))

;;; Faces of other sizes

(ert-deftest rary-live-test-org-faces-fit ()
  ;; An Org buffer whose heading face is larger (as in some themes) and
  ;; has rows with glyphs of other fonts: the snapshot fits the node, in
  ;; top and tail mode, and a heading is bold, not larger.
  (require 'org)
  (let ((old (face-attribute 'org-level-1 :height)))
    (unwind-protect
        (progn
          (set-face-attribute 'org-level-1 nil :height 1.6)
          (rary-live-test--with-source src ""
            (with-current-buffer src
              (dotimes (i 20)
                (insert (format "* Heading %d \u2026 \u6f22\u5b57 \U0001F600\n** Sub %d [[https://example.org][link]]\nBody %d\n" i i i)))
              (org-mode)
              (font-lock-ensure))
            (rary-live-test--with-board
              (let ((id (rary-live-add-buffer src 0 0)))
                (pcase-let ((`(,lh ,base ,cw ,pad) (rary-live--measure)))
                  (rary-update-node id :w (+ pad (* 60 cw)) :h (+ base (* 20 lh))))
                (dolist (view '("top" "tail"))
                  (rary-update-node id :data (list :live-buffer (buffer-name src) :live-view view))
                  (rary-live--refresh id)
                  (let ((node (rary-node id))
                        (markup (rary-live-format (rary-node id))))
                    (should (<= (rary-core-text-height rary--board id) (+ (rary-node-h node) 0.5)))
                    (should (string-match-p "weight=\"bold\"" markup))
                    (should-not (string-match-p "size=" markup))
                    ;; The node shows more than half of the rows.  With
                    ;; hinted metrics, a row with glyphs of other fonts
                    ;; can have the height of the other rows: then all
                    ;; 20 rows fit.  Else rows were dropped.
                    (should (< 10 (length (split-string markup "\n")) 21))
                    (should (string-match-p (if (equal view "tail") "Body 19</tt>\\'" "\\`<tt>[^\n]*Heading 0")
                                            markup))))))))
      (set-face-attribute 'org-level-1 nil :height old))))

(ert-deftest rary-live-test-set-status ()
  (rary-live-test--with-board
    (rary-live-test--with-source src "out\n"
      (let ((id (rary-live-add-buffer src 0 0))
            (name (buffer-name src)))
        (should (equal (rary-node-title (rary-node id)) name))
        (rary-live-set-status id "running")
        (should (equal (rary-node-title (rary-node id)) (concat "[running] " name)))
        ;; A refresh of the snapshot keeps the status.
        (with-current-buffer src (insert "more\n"))
        (rary-live--refresh id)
        (should (equal (rary-node-title (rary-node id)) (concat "[running] " name)))
        (rary-live-set-status id "failed, exit 3")
        (should (equal (rary-node-title (rary-node id)) (concat "[failed, exit 3] " name)))
        ;; The status is not undo data and is not saved.
        (should-not (plist-get (rary-node-data (rary-node id)) :live-status))
        (rary-live-set-status id nil)
        (should (equal (rary-node-title (rary-node id)) name))
        (rary-add-node :id "card")
        (should-error (rary-live-set-status "card" "x"))
        (should-error (rary-live-set-status id 3))))))

(provide 'rary-live-test)
;;; rary-live-test.el ends here
