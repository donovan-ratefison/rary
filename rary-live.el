;;; rary-live.el --- Live nodes: nodes that show Emacs buffers  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.  See the file LICENSE.

;;; Commentary:

;; A live node shows the content of an Emacs buffer: a shell, a
;; compilation, a log file, the result of an Org Babel block, any
;; buffer.  The node format is `live'.  The node data names the buffer
;; and, optionally, how to make it again:
;;
;;   (:live-buffer "NAME")
;;   (:live-buffer "NAME" :live-kind "file" :live-file "PATH")
;;   (:live-buffer "NAME" :live-kind "shell" :live-dir "DIR")
;;   (:live-buffer "NAME" :live-kind "command" :live-command "make" :live-dir "DIR")
;;   (:live-buffer "NAME" :live-kind "babel" ...)
;;
;; The body is a snapshot: Pango markup made from the buffer text and
;; its faces, in a monospace font.  It scales with the zoom and costs
;; nothing while the buffer does not change.  A change of the buffer
;; marks the node dirty.  One timer for each board refreshes the dirty
;; nodes that are in the visible view, at most 15 times per second.
;;
;; RET or a double click on a live node starts the focus mode: a child
;; frame with the real buffer covers the node, so you type in the
;; shell in place.  A press on the board outside the child frame, or
;; \\`C-c C-]', gives the snapshot back.
;;
;; Security: a board file never runs anything.  A node read from a
;; file comes back "not started".  `rary-live-restart' and
;; `rary-live-restart-all' list the commands and directories and ask
;; before they run.
;;
;; Entry points: `rary-live-demo', `rary-live-add-buffer',
;; `rary-live-add-shell', `rary-live-add-command', `rary-live-add-file',
;; `rary-live-add-babel'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'ansi-color)
(require 'rary)
(require 'rary-text)
(require 'ob-core)

(declare-function compilation-start "compile")
(declare-function eat-make "eat")
(declare-function vterm "vterm")
(declare-function rary-core-put-node "rary-core" (board node))
(declare-function rary-core-remove-node "rary-core" (board id))
(declare-function rary-core-text-height "rary-core" (board id))
(defvar compilation-finish-functions)
(defvar auto-revert-tail-mode)
(defvar auto-revert-verbose)

;;; Options

(defcustom rary-live-terminal 'shell
  "Terminal of `rary-live-add-shell'.
`shell' is the built-in `shell'.  `eat' and `vterm' use these
packages when they are installed."
  :type '(choice (const shell) (const eat) (const vterm))
  :group 'rary)

(defconst rary-live--interval (/ 1.0 15)
  "Seconds between two refreshes of the dirty live nodes of a board.")

(defconst rary-live--size '(560 . 300)
  "Default size (W . H) of a new live node, in world units.")

;;; State

(cl-defstruct (rary-live--st (:constructor rary-live--st-make))
  "The state of a live node in this session.  It is not saved.
BUFFER is the source buffer or nil.  ROWS are the last snapshot
rows (propertized strings).  STATUS is `live', `running', `done',
`failed', `closed' or `not-started'.  EXIT is the exit code of the
last run.  RAN is non-nil when the node ran its command in this
session.  LABEL is the state text of a client, or nil: see
`rary-live-set-status'."
  buffer rows status exit ran label)

(defvar-local rary-live--states nil
  "Hash table from node ID to `rary-live--st', in a board buffer.")
(defvar-local rary-live--dirty nil "IDs of the live nodes to refresh, in a board buffer.")
(defvar-local rary-live--timer nil "Refresh timer of a board, or nil.")
(defvar-local rary-live--metrics nil
  "Cached (LINE-HEIGHT BASE CHAR-WIDTH PAD-X) of the board font, or nil.")

(defvar-local rary-live--watchers nil
  "In a source buffer: the list of (BOARD . ID) of the live nodes that show it.")
(put 'rary-live--watchers 'permanent-local t)

(defvar-local rary-live--made nil
  "In a source buffer: non-nil when rary made the buffer for a live node.")
(put 'rary-live--made 'permanent-local t)

(defvar rary-live--kill-candidates nil
  "Buffers that rary made, of the live nodes that the last command deleted.")

(defvar rary-live--face-cache (make-hash-table :test #'equal)
  "Hash table from a face value to its Pango span (OPEN . CLOSE).")

(defvar rary-live--probe "\0rary-live-probe"
  "ID of the temporary module node that measures the font.")

(defun rary-live--states ()
  "Return the state table of the current board."
  (or rary-live--states
      (setq rary-live--states (make-hash-table :test #'equal))))

(defun rary-live--state (id)
  "Return the state of live node ID in the current board, or nil."
  (gethash id (rary-live--states)))

(defun rary-live-node-p (node)
  "Return non-nil when NODE is a live node."
  (and node (eq (rary-node-format node) 'live)))

(defun rary-live--data (node key)
  "Return the value of KEY in the data of NODE."
  (plist-get (rary-node-data node) key))

;;; Text of a buffer

(defconst rary-live--bad-char
  (rx (any (0 . 8) (11 . 31) 127 (#x80 . #x9f) #xfffe #xffff (#x3fff80 . #x3fffff)))
  "Characters that Pango markup cannot show: control characters and raw bytes.")

(defun rary-live--clean (s)
  "Return S without control characters, with U+FFFD for raw bytes.
Keep the text properties.  Tabs and newlines stay."
  (if (not (string-match-p rary-live--bad-char s))
      s
    (replace-regexp-in-string
     rary-live--bad-char
     (lambda (m) (if (>= (aref m 0) #xfffe) "�" "")) s t t)))

(defun rary-live--untabify (s width)
  "Return S with each tab replaced by spaces to the next tab stop of WIDTH."
  (let ((i 0))
    (while (setq i (string-search "\t" s i))
      (let ((n (- width (% (string-width s 0 i) width))))
        (setq s (concat (substring s 0 i) (make-string n ?\s) (substring s (1+ i))))))
    s))

(defun rary-live--face-at (pos)
  "Return the face value at POS: the `face' or else the `font-lock-face' property."
  (or (get-char-property pos 'face) (get-char-property pos 'font-lock-face)))

(defun rary-live--visible (beg end)
  "Return the visible text from BEG to END of the current buffer.
The text has a `face' property for each run.  Invisible text is
dropped; invisible text with an ellipsis gives \"...\" once.  A
`display' string replaces its text."
  (let ((pos beg) parts dots)
    (while (< pos end)
      (let ((inv (invisible-p pos))
            (disp (get-char-property pos 'display))
            (next (min end (next-char-property-change pos end))))
        (cond (inv
               (unless (or (eq inv t) dots)
                 (push "..." parts)
                 (setq dots t)))
              ((stringp disp)
               (setq next (min end (next-single-char-property-change pos 'display nil end)))
               (push disp parts)
               (setq dots nil))
              (t
               (let ((s (buffer-substring-no-properties pos next))
                     (face (rary-live--face-at pos)))
                 (when face
                   (put-text-property 0 (length s) 'face face s))
                 (push s parts)
                 (setq dots nil))))
        (setq pos next)))
    (apply #'concat (nreverse parts))))

(defun rary-live--line (wrap cols)
  "Return the visible text of the line at point, as a propertized string.
When the invisible text after the line has an ellipsis, add \"...\".
A line that is longer than needed is cut early: without WRAP at
about COLS columns, with WRAP at 20000 characters."
  ;; Not `line-beginning-position': it stops at a field (a comint prompt).
  (let* ((bol (pos-bol))
         (eol (pos-eol))
         (end (min eol (+ bol (if wrap 20000 (+ (* 4 cols) 1000)))))
         (s (rary-live--visible bol end)))
    (when (and (< eol (point-max)) (not (eq (invisible-p eol) t)) (invisible-p eol))
      (setq s (concat s "...")))
    (when (string-search "\e" s)
      (let ((ansi-color-context nil))
        (setq s (ansi-color-apply s))))
    (rary-live--untabify (rary-live--clean s) tab-width)))

(defun rary-live--cut (s cols wrap)
  "Return the rows of the line S for COLS columns.
Without WRAP, one row cut at COLS.  With WRAP, rows of COLS columns."
  (if (not wrap)
      (list (truncate-string-to-width s cols))
    (let (rows)
      (while (> (string-width s) cols)
        (let ((row (truncate-string-to-width s cols)))
          (when (equal row "")
            (setq row (substring s 0 1)))
          (push row rows)
          (setq s (substring s (length row)))))
      (nreverse (cons s rows)))))

(defun rary-live--rows (buf lines cols tail)
  "Return the rows of the snapshot of BUF: at most LINES rows of COLS columns.
With TAIL, the last lines of BUF, else the lines from the start of a
window that shows BUF, or from the top.  Lines that start in invisible
text are skipped.  Long lines are cut, or wrapped in a buffer with
`visual-line-mode'."
  (with-current-buffer buf
    (save-excursion
      (save-restriction
        (let ((wrap (bound-and-true-p visual-line-mode))
              rows)
          (if tail
              (progn
                (goto-char (point-max))
                (skip-chars-backward "\n")
                (while (progn
                         (unless (invisible-p (pos-bol))
                           (setq rows (append (rary-live--cut (rary-live--line wrap cols) cols wrap)
                                              rows)))
                         (and (< (length rows) lines) (zerop (forward-line -1))))))
            (let ((win (get-buffer-window buf t)))
              (goto-char (if win (window-start win) (point-min))))
            (while (and (< (length rows) lines) (not (eobp)))
              (unless (invisible-p (point))
                (setq rows (nconc rows (rary-live--cut (rary-live--line wrap cols) cols wrap))))
              (forward-line 1)))
          (if tail (last rows lines) (take lines rows)))))))

;;; Faces to Pango markup

(defun rary-live--hex (color)
  "Return COLOR, a color name, as \"#rrggbb\", or nil when it is unknown."
  (when-let* (((stringp color))
              (rgb (color-name-to-rgb color)))
    (apply #'format "#%02x%02x%02x" (mapcar (lambda (c) (round (* 255 c))) rgb))))

(defun rary-live--attr (face attr)
  "Return the value of ATTR in FACE, or nil.
FACE is a face name, a plist of attributes, a (foreground-color . C)
or (background-color . C) cons, or a list of these (the first one
with a value wins).  A face name gives its value with inheritance,
but nil when the value is the value of the `default' face."
  (cond ((null face) nil)
        ((symbolp face)
         (when (facep face)
           (let ((v (face-attribute face attr nil t)))
             (unless (or (eq v 'unspecified) (equal v (face-attribute 'default attr nil t)))
               v))))
        ((keywordp (car-safe face))
         (if (plist-member face attr)
             (let ((v (plist-get face attr)))
               (unless (eq v 'unspecified) v))
           (rary-live--attr (plist-get face :inherit) attr)))
        ((memq (car-safe face) '(foreground-color background-color))
         (and (eq attr (if (eq (car face) 'foreground-color) :foreground :background))
              (cdr face)))
        ((consp face)
         (cl-some (lambda (f) (rary-live--attr f attr)) face))))

(defun rary-live--span (face)
  "Return the Pango span (OPEN . CLOSE) of FACE, or nil for no change."
  (pcase (gethash face rary-live--face-cache 'none)
    ('none
     (let* ((fg (rary-live--hex (rary-live--attr face :foreground)))
            (bg (rary-live--hex (rary-live--attr face :background)))
            (weight (rary-live--attr face :weight))
            (slant (rary-live--attr face :slant))
            (under (rary-live--attr face :underline))
            (attrs (concat (and fg (format " foreground=\"%s\"" fg))
                           (and bg (format " background=\"%s\"" bg))
                           (pcase weight
                             ((or 'semi-bold 'demibold) " weight=\"semibold\"")
                             ((or 'bold 'extra-bold 'ultra-bold 'heavy 'black) " weight=\"bold\"")
                             ((or 'light 'semi-light 'extra-light 'ultra-light 'thin)
                              " weight=\"light\""))
                           (and (memq slant '(italic oblique reverse-italic reverse-oblique))
                                " style=\"italic\"")
                           (and under " underline=\"single\"")))
            (span (and (> (length attrs) 0) (cons (concat "<span" attrs ">") "</span>"))))
       (puthash face span rary-live--face-cache)
       span))
    (span span)))

(defun rary-live--escape (s)
  "Return S with &, < and > escaped for Pango markup."
  (replace-regexp-in-string
   "[&<>]" (lambda (c) (pcase c ("&" "&amp;") ("<" "&lt;") (_ "&gt;"))) s t t))

(defun rary-live--row-markup (row)
  "Return the Pango markup of ROW, a string with `face' properties."
  (let ((i 0) (n (length row)) parts)
    (while (< i n)
      (let* ((next (min (next-single-property-change i 'face row n)
                        (next-single-property-change i 'font-lock-face row n)))
             (span (rary-live--span (or (get-text-property i 'face row)
                                        (get-text-property i 'font-lock-face row))))
             (text (rary-live--escape (substring-no-properties row i next))))
        (push (if span (concat (car span) text (cdr span)) text) parts)
        (setq i next)))
    (apply #'concat (nreverse parts))))

(defun rary-live-rows-markup (rows)
  "Return the Pango markup of the snapshot ROWS, in a monospace font."
  (concat "<tt>" (mapconcat #'rary-live--row-markup rows "\n") "</tt>"))

;;; Size of the snapshot

(defun rary-live--probe-height (w body)
  "Return the text height of a probe node of width W with the markup BODY."
  (rary-core-put-node rary--board (vector rary-live--probe 0 0 w 10 "X" body "card" nil))
  (rary-core-text-height rary--board rary-live--probe))

(defun rary-live--one-line-width (body one)
  "Return the smallest node width that shows BODY on one line.
ONE is the text height of one line."
  (let ((lo 1.0) (hi 4000.0))
    (while (> (- hi lo) 0.1)
      (let ((mid (/ (+ lo hi) 2)))
        (if (<= (rary-live--probe-height mid body) (+ one 0.5))
            (setq hi mid)
          (setq lo mid))))
    hi))

(defun rary-live--measure ()
  "Return (LINE-HEIGHT BASE CHAR-WIDTH PAD-X) of the board font.
The module measures a probe node: a node of height BASE + N x
LINE-HEIGHT shows N lines, a node of width PAD-X + N x CHAR-WIDTH
shows N columns."
  (or rary-live--metrics
      (setq rary-live--metrics
            (unwind-protect
                (let* ((h1 (rary-live--probe-height 10000 "<tt>M</tt>"))
                       (lh (- (rary-live--probe-height 10000 "<tt>M\nM</tt>") h1))
                       (w100 (rary-live--one-line-width
                              (concat "<tt>" (make-string 100 ?M) "</tt>") h1))
                       (w50 (rary-live--one-line-width
                             (concat "<tt>" (make-string 50 ?M) "</tt>") h1))
                       (cw (/ (- w100 w50) 50.0)))
                  (list lh (- h1 lh) cw (- w100 (* 100 cw))))
              (rary-core-remove-node rary--board rary-live--probe)))))

(defun rary-live--fit-rows (node rows tail)
  "Return the ROWS of the snapshot that the module shows in NODE.
`rary-live--fit' counts rows of the board font.  A row with a glyph of
another font (an emoji, a CJK character) can be taller: drop rows
until the module text fits the node.  With TAIL, drop the first rows,
else the last ones.  Keep one row at least."
  (let ((h (+ (rary-node-h node) 0.5))
        probed)
    (unwind-protect
        (while (and (cdr rows)
                    (setq probed t)
                    (> (rary-live--probe-height (rary-node-w node) (rary-live-rows-markup rows)) h))
          (setq rows (if tail (cdr rows) (butlast rows))))
      (when probed
        (rary-core-remove-node rary--board rary-live--probe)))
    rows))

(defun rary-live--fit (node)
  "Return (LINES . COLS) that fit in NODE.  At least one of each."
  (pcase-let ((`(,lh ,base ,cw ,pad) (rary-live--measure)))
    (cons (max 1 (floor (+ 1e-6 (/ (- (rary-node-h node) base) lh))))
          (max 1 (floor (+ 1e-6 (/ (- (rary-node-w node) pad) cw)))))))

;;; Format

(defun rary-live--tail-p (node buf)
  "Return non-nil when the snapshot of NODE shows the end of BUF.
The node data key :live-view (\"tail\" or \"top\") wins.  Else a
buffer that follows its end (comint, compilation, terminal, messages,
`auto-revert-tail-mode') shows its end."
  (pcase (rary-live--data node :live-view)
    ("tail" t)
    ("top" nil)
    (_ (with-current-buffer buf
         (or (derived-mode-p 'comint-mode 'compilation-mode 'term-mode 'eat-mode 'vterm-mode
                             'messages-buffer-mode)
             (bound-and-true-p auto-revert-tail-mode))))))

(defun rary-live--source (node)
  "Return the live source buffer of NODE, or nil."
  (let* ((st (rary-live--state (rary-node-id node)))
         (buf (if st (rary-live--st-buffer st)
                (get-buffer (or (rary-live--data node :live-buffer) "")))))
    (and (buffer-live-p buf) buf)))

(defun rary-live--note (text)
  "Return TEXT as a dim italic line of Pango markup."
  (concat "<span alpha=\"60%\"><i>" (rary-live--escape text) "</i></span>"))

(defun rary-live-format (node)
  "Return the body of the live NODE as Pango markup.
A node with a live buffer shows a snapshot of it.  A node without one
shows a state line and its last snapshot."
  (let* ((st (rary-live--state (rary-node-id node)))
         (buf (rary-live--source node)))
    (if buf
        (let* ((fit (rary-live--fit node))
               (tail (rary-live--tail-p node buf))
               (rows (rary-live--fit-rows node (rary-live--rows buf (car fit) (cdr fit) tail) tail)))
          (when st
            (setf (rary-live--st-rows st) rows))
          (rary-live-rows-markup rows))
      (let ((rows (and st (rary-live--st-rows st))))
        (concat (rary-live--note
                 (concat (if (eq (and st (rary-live--st-status st)) 'closed)
                             "Buffer closed."
                           "Not started.")
                         ;; Without a kind, a restart only finds a buffer by name.
                         (if (rary-live--data node :live-kind)
                             " Right click > Restart."
                           (format " Restart finds a buffer named %s."
                                   (rary-live--data node :live-buffer)))))
                ;; The state line takes the place of one row.
                (and rows (concat "\n" (rary-live-rows-markup
                                        (last rows (1- (car (rary-live--fit node))))))))))))

(setf (alist-get 'live rary-format-functions) #'rary-live-format)

(defun rary-live--title (node)
  "Return the title of the live NODE: its state, then its buffer name.
The state comes first: the end of a long title is cut."
  (let* ((st (rary-live--state (rary-node-id node)))
         (buf (and st (rary-live--st-buffer st))))
    (concat (pcase (and st (rary-live--st-status st))
              ((guard (and st (rary-live--st-label st))) (format "[%s] " (rary-live--st-label st)))
              ('running "[running] ")
              ('done "[exit 0] ")
              ('failed (format "[failed, exit %s] " (or (rary-live--st-exit st) "?")))
              ('closed "[closed] ")
              ((or 'not-started 'nil) "[not started] ")
              (_ ""))
            (if (buffer-live-p buf) (buffer-name buf)
              (or (rary-live--data node :live-buffer) "?")))))

;;; Refresh

(defun rary-live--refresh (id)
  "Draw live node ID of the current board again: title and snapshot.
This is not a user change: no undo step, no `rary-change-functions'."
  (when-let* ((node (rary-node id))
              ((rary-live-node-p node)))
    (setf (rary-node-title node) (rary-live--title node))
    (rary--send #'rary-core-put-node (rary--node-vector node))
    (rary--schedule)))

(defun rary-live-set-status (id status)
  "Show STATUS in the title of live node ID of the current board.
STATUS is a short string, for example \"running\" or \"failed, exit
3\".  The title is then \"[STATUS] \" and the buffer name, in place of
the state of rary.  STATUS nil shows the state of rary again.  The
status is not saved in the board file."
  (rary--check)
  (unless (rary-live-node-p (rary-node id))
    (error "Not a live node: %s" id))
  (cl-check-type status (or null string))
  (unless (rary-live--state id)
    (rary-live--attach id))
  (setf (rary-live--st-label (rary-live--state id))
        (and status (not (string-empty-p status)) status))
  (rary-live--refresh id))

(defun rary-live--in-view-p (node)
  "Return non-nil when NODE is in the visible view of the board."
  (pcase-let* ((`(,vx ,vy ,zoom) (rary-view))
               (s (* zoom rary--scale)))
    (and (< (rary-node-x node) (+ vx (/ (rary--width) s)))
         (< (rary-node-y node) (+ vy (/ (rary--height) s)))
         (> (+ (rary-node-x node) (rary-node-w node)) vx)
         (> (+ (rary-node-y node) (rary-node-h node)) vy))))

(defun rary-live--schedule ()
  "Start the refresh timer of the current board if none is pending."
  (unless rary-live--timer
    (setq rary-live--timer
          (run-with-timer rary-live--interval nil #'rary-live--tick (current-buffer)))))

(defun rary-live--tick (board)
  "Refresh the dirty live nodes of BOARD that are in the visible view.
The other dirty nodes stay dirty: they refresh when the view or the
window shows them."
  (when (buffer-live-p board)
    (with-current-buffer board
      ;; A direct call cancels the pending timer.
      (when rary-live--timer
        (cancel-timer rary-live--timer)
        (setq rary-live--timer nil))
      (when (and rary--board (rary--visible-p))
        (dolist (id rary-live--dirty)
          (let ((node (rary-node id)))
            (cond ((not (rary-live-node-p node))
                   (setq rary-live--dirty (delete id rary-live--dirty)))
                  ((rary-live--in-view-p node)
                   (setq rary-live--dirty (delete id rary-live--dirty))
                   (rary-live--refresh id)))))
        ;; A view animation can bring a dirty node into the view.
        (when (and rary-live--dirty rary--anims)
          (rary-live--schedule))))))

(defun rary-live--mark (board id)
  "Mark live node ID of BOARD dirty and start the refresh timer."
  (when (buffer-live-p board)
    (with-current-buffer board
      (unless (member id rary-live--dirty)
        (push id rary-live--dirty))
      (rary-live--schedule))))

(defun rary-live--source-changed (&rest _)
  "Mark the live nodes of the current source buffer dirty.
This is in `after-change-functions' of the source buffer."
  (dolist (w rary-live--watchers)
    (rary-live--mark (car w) (cdr w))))
(put 'rary-live--source-changed 'permanent-local-hook t)

(defun rary-live--source-killed ()
  "Show the live nodes of the current source buffer as closed.
This is in `kill-buffer-hook' of the source buffer."
  (let ((watchers rary-live--watchers))
    (setq rary-live--watchers nil)
    (dolist (w watchers)
      (when (buffer-live-p (car w))
        (with-current-buffer (car w)
          (when-let* ((st (rary-live--state (cdr w))))
            (setf (rary-live--st-buffer st) nil
                  (rary-live--st-status st) 'closed))
          (rary-live--refresh (cdr w)))))))
(put 'rary-live--source-killed 'permanent-local-hook t)

(defun rary-live--finished (buf msg)
  "Set the exit state of the live nodes of BUF from the compilation MSG.
This is in `compilation-finish-functions' of BUF."
  (let ((code (cond ((string-prefix-p "finished" msg) 0)
                    ((string-match "code \\([0-9]+\\)" msg)
                     (string-to-number (match-string 1 msg))))))
    (dolist (w (buffer-local-value 'rary-live--watchers buf))
      (when (buffer-live-p (car w))
        (with-current-buffer (car w)
          (when-let* ((st (rary-live--state (cdr w))))
            (setf (rary-live--st-status st) (if (eql code 0) 'done 'failed)
                  (rary-live--st-exit st) code))
          (rary-live--refresh (cdr w)))))))
(put 'rary-live--finished 'permanent-local-hook t)

;;; Attach and detach

(defun rary-live--watch (buf board id)
  "Add the live node ID of BOARD to the watchers of the source BUF."
  (with-current-buffer buf
    (unless (member (cons board id) rary-live--watchers)
      (push (cons board id) rary-live--watchers))
    (add-hook 'after-change-functions #'rary-live--source-changed nil t)
    (add-hook 'kill-buffer-hook #'rary-live--source-killed nil t)))

(defun rary-live--unwatch (buf board id)
  "Remove the live node ID of BOARD from the watchers of BUF.
Remove the hooks of BUF when no node watches it any more."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (setq rary-live--watchers (delete (cons board id) rary-live--watchers))
      (unless rary-live--watchers
        (remove-hook 'after-change-functions #'rary-live--source-changed t)
        (remove-hook 'kill-buffer-hook #'rary-live--source-killed t)
        (remove-hook 'compilation-finish-functions #'rary-live--finished t)))))

(defun rary-live--reopen-file (node)
  "Visit the file of the live NODE of kind \"file\" and follow its end.
Return the buffer, or nil when the file is missing or large.  This
only reads the file: local variables are off."
  (let ((file (expand-file-name (rary-live--data node :live-file))))
    (when (and (file-readable-p file)
               (< (or (file-attribute-size (file-attributes file)) 0)
                  (or large-file-warning-threshold most-positive-fixnum)))
      (let ((enable-local-variables nil)
            (enable-dir-local-variables nil))
        (with-current-buffer (find-file-noselect file)
          (unless (bound-and-true-p auto-revert-tail-mode)
            (setq-local auto-revert-verbose nil)
            (auto-revert-tail-mode 1))
          (current-buffer))))))

(defun rary-live--attach (id &optional buf owned)
  "Attach live node ID of the current board to its source buffer.
BUF is the source buffer; without it, use the live buffer with the
name of the node data, or visit the file of a node of kind \"file\".
OWNED non-nil means that rary made BUF.  Nothing runs here: a node
without a buffer is in the state `not-started'."
  (let* ((node (rary-node id))
         (old (rary-live--state id))
         (buf (or buf
                  (get-buffer (or (rary-live--data node :live-buffer) ""))
                  (and (equal (rary-live--data node :live-kind) "file")
                       (rary-live--reopen-file node))))
         (st (or old (rary-live--st-make :status 'not-started))))
    (puthash id st (rary-live--states))
    ;; A board made before this file was loaded has no hooks yet.
    (rary-live--board-setup)
    (when (and (rary-live--st-buffer st) (not (eq buf (rary-live--st-buffer st))))
      (rary-live--unwatch (rary-live--st-buffer st) (current-buffer) id))
    (when (and owned (buffer-live-p buf))
      (with-current-buffer buf (setq rary-live--made t)))
    (if (not (buffer-live-p buf))
        (unless (eq (rary-live--st-status st) 'closed)
          (setf (rary-live--st-status st) 'not-started))
      (setf (rary-live--st-buffer st) buf)
      (when (memq (rary-live--st-status st) '(not-started closed nil))
        (setf (rary-live--st-status st)
              (if (process-live-p (get-buffer-process buf)) 'running 'live))
        (unless (equal (rary-live--data node :live-kind) "command")
          (setf (rary-live--st-status st) 'live)))
      (rary-live--watch buf (current-buffer) id))
    (rary-live--refresh id)))

(defun rary-live--detach (id)
  "Forget live node ID of the current board: remove its hooks and its state."
  (when-let* ((st (rary-live--state id)))
    (rary-live--unwatch (rary-live--st-buffer st) (current-buffer) id)
    (remhash id (rary-live--states))
    (setq rary-live--dirty (delete id rary-live--dirty))))

(defun rary-live--model-changed (op type id)
  "Attach or detach live node ID after the change OP of TYPE.
This is in `rary-change-functions'."
  (when (and (eq type 'node) (derived-mode-p 'rary-mode))
    (let ((node (and (not (eq op 'delete)) (rary-node id)))
          (st (rary-live--state id)))
      (cond ((rary-live-node-p node)
             ;; A node keeps its buffer, also when the user renames it.
             (when (or (null st) (eq op 'add))
               (rary-live--attach id)))
            (st
             (when (and (eq op 'delete) (memq this-command '(rary-delete-selection))
                        (buffer-live-p (rary-live--st-buffer st))
                        (buffer-local-value 'rary-live--made (rary-live--st-buffer st))
                        (null (cdr (buffer-local-value 'rary-live--watchers
                                                       (rary-live--st-buffer st)))))
               (cl-pushnew (rary-live--st-buffer st) rary-live--kill-candidates)
               (add-hook 'post-command-hook #'rary-live--ask-kill))
             (rary-live--detach id))))))

(defun rary-live--ask-kill ()
  "Ask whether to kill the buffers of the live nodes that the command deleted.
This runs once in `post-command-hook', after the usual confirmation of
the delete."
  (remove-hook 'post-command-hook #'rary-live--ask-kill)
  (let ((bufs (cl-remove-if-not #'buffer-live-p rary-live--kill-candidates)))
    (setq rary-live--kill-candidates nil)
    (when (and bufs (y-or-n-p (format "Also kill %s and its process? "
                                      (mapconcat #'buffer-name bufs ", "))))
      (let ((kill-buffer-query-functions nil))
        (mapc #'kill-buffer bufs)))))

(defun rary-live--board-killed ()
  "Remove the hooks and the timer of the live nodes of the current board."
  (when rary-live--timer
    (cancel-timer rary-live--timer)
    (setq rary-live--timer nil))
  (when rary-live--states
    (dolist (id (hash-table-keys rary-live--states))
      (rary-live--detach id))))

(defun rary-live--view-changed (&rest _)
  "Refresh soon when the board has dirty live nodes.
This is in `post-command-hook' and `window-buffer-change-functions' of
a board: a pan, a zoom or a new window can show a dirty node."
  (when rary-live--dirty
    (rary-live--schedule)))

(defun rary-live--theme-changed (&rest _)
  "Measure the fonts again and draw the live nodes of all boards again."
  (clrhash rary-live--face-cache)
  (dolist (b (rary-text--boards))
    (with-current-buffer b
      (setq rary-live--metrics nil)
      (when (and rary--board rary-live--states)
        (mapc #'rary-live--refresh (hash-table-keys rary-live--states))))))

(defun rary-live--board-setup ()
  "Install the live node hooks of the current board."
  (add-hook 'kill-buffer-hook #'rary-live--board-killed nil t)
  (add-hook 'change-major-mode-hook #'rary-live--board-killed nil t)
  (add-hook 'post-command-hook #'rary-live--view-changed nil t)
  (add-hook 'window-buffer-change-functions #'rary-live--view-changed nil t))

(defun rary-live--rename (id)
  "Refuse to rename live node ID: its title is the name of its buffer."
  (when (rary-live-node-p (rary-node id))
    (user-error "The title of a live node is the name of its buffer")))

(add-hook 'rary-change-functions #'rary-live--model-changed)
(add-hook 'rary-mode-hook #'rary-live--board-setup)
(add-hook 'rary-rename-functions #'rary-live--rename)
;; After the theme hooks of rary and rary-text: the module has the new font.
(add-hook 'enable-theme-functions #'rary-live--theme-changed 90)
(add-hook 'disable-theme-functions #'rary-live--theme-changed 90)

;;; Making nodes

(defun rary-live--add (buf data &optional x y owned)
  "Add a live node for BUF with DATA at X, Y (default: the view center).
OWNED non-nil means that rary made BUF.  Select the node, fade it in
and return its ID."
  (rary--check)
  (let* ((w (car rary-live--size))
         (h (cdr rary-live--size))
         (xy (if x (list x y) (rary-text--view-center w h)))
         (id (rary-undo-group
               (rary-add-node :x (car xy) :y (cadr xy) :w w :h h :format 'live
                              :title (buffer-name buf)
                              :data (cl-list* :live-buffer (buffer-name buf) data)))))
    (rary-live--attach id buf owned)
    (rary-select (list id))
    (rary--fade-in (list id))
    id))

(defun rary-live--board-dir ()
  "Return the directory of the current board."
  (abbreviate-file-name default-directory))

;;;###autoload
(defun rary-live-add-buffer (buffer &optional x y)
  "Add a live node that shows BUFFER, at X, Y.  Return its ID."
  (interactive
   (progn (rary--check)
          (list (read-buffer "Show buffer: " (other-buffer) t
                             (lambda (b)
                               (let ((b (get-buffer (if (consp b) (car b) b))))
                                 (not (provided-mode-derived-p
                                       (buffer-local-value 'major-mode b) 'rary-mode))))))))
  (rary-live--add (get-buffer buffer) nil x y))

(defun rary-live--make-shell (dir)
  "Start a terminal in DIR as `rary-live-terminal' says, and return its buffer.
Do not show it in a window."
  (let ((default-directory (file-name-as-directory (expand-file-name dir)))
        (name (generate-new-buffer-name
               (format "*shell %s*" (abbreviate-file-name (directory-file-name dir))))))
    (save-window-excursion
      (pcase rary-live-terminal
        ('eat (unless (require 'eat nil t) (user-error "The package eat is not installed"))
              (eat-make (substring name 1 -1) shell-file-name))
        ('vterm (unless (require 'vterm nil t) (user-error "The package vterm is not installed"))
                (vterm name))
        (_ (shell name))))))

;;;###autoload
(defun rary-live-add-shell (dir &optional x y)
  "Add a live node with a new shell in DIR, at X, Y.  Return its ID.
The option `rary-live-terminal' selects the terminal."
  (interactive (progn (rary--check)
                      (list (read-directory-name "Shell in directory: " default-directory nil t))))
  (rary-live--add (rary-live--make-shell dir)
                  (list :live-kind "shell" :live-dir (abbreviate-file-name dir)) x y t))

(defun rary-live--run-command (command dir &optional buf)
  "Run COMMAND in DIR in a compilation buffer and return the buffer.
The buffer is interactive (comint): a focus lets you type an answer.
BUF is the buffer of an earlier run, else make a new one."
  (require 'compile)
  (let* ((default-directory (file-name-as-directory (expand-file-name dir)))
         (name (if (buffer-live-p buf) (buffer-name buf)
                 (generate-new-buffer-name
                  (format "*rary: %s*" (truncate-string-to-width command 40 nil nil "...")))))
         (out (save-window-excursion
                (compilation-start command t (lambda (_) name)))))
    (with-current-buffer out
      (add-hook 'compilation-finish-functions #'rary-live--finished nil t))
    out))

;;;###autoload
(defun rary-live-add-command (command dir &optional x y)
  "Add a live node that runs the shell COMMAND in DIR, at X, Y.  Return its ID.
The title shows the state: running, exit 0 or failed."
  (interactive (progn (rary--check)
                      (list (read-shell-command "Run command: ")
                            (read-directory-name "In directory: " default-directory nil t))))
  (let* ((buf (rary-live--run-command command dir))
         (id (rary-live--add buf (list :live-kind "command" :live-command command
                                       :live-dir (abbreviate-file-name dir))
                             x y t))
         (st (rary-live--state id)))
    (setf (rary-live--st-ran st) t)
    (unless (memq (rary-live--st-status st) '(done failed))
      (setf (rary-live--st-status st) 'running))
    (rary-live--refresh id)
    id))

;;;###autoload
(defun rary-live-add-file (file &optional x y)
  "Add a live node that follows the end of FILE, at X, Y.  Return its ID.
The file buffer uses `auto-revert-tail-mode'."
  (interactive (progn (rary--check) (list (read-file-name "Follow file: " nil nil t))))
  (let* ((owned (not (find-buffer-visiting file)))
         (data (list :live-kind "file" :live-file (rary-text--file-name file)))
         (buf (or (rary-live--reopen-file (make-rary-node :data data))
                  (user-error "Cannot read %s, or it is too large" file))))
    (rary-live--add buf data x y owned)))

;;; Org Babel

(defun rary-live--babel-block (data)
  "Call the function in DATA position: go to the Babel block of DATA.
Return (BUFFER . POS) of the block, or signal a `user-error'.  DATA
has :live-babel-file and :live-babel-pos."
  (let ((file (expand-file-name (plist-get data :live-babel-file))))
    (unless (file-readable-p file)
      (user-error "Cannot read %s" file))
    (let ((buf (let ((enable-local-variables nil)) (find-file-noselect file)))
          (pos (plist-get data :live-babel-pos)))
      (with-current-buffer buf
        (save-excursion
          (goto-char (min pos (point-max)))
          (unless (org-in-src-block-p)
            (user-error "No source block at position %d of %s" pos file))))
      (cons buf pos))))

(defun rary-live--babel-text (text index)
  "Return a temporary Org buffer with TEXT and point on its block INDEX (0-based)."
  (let ((buf (generate-new-buffer " *rary-babel-src*")))
    (with-current-buffer buf
      (insert text)
      (org-mode)
      (goto-char (point-min))
      (dotimes (_ (1+ index))
        (unless (re-search-forward org-babel-src-block-regexp nil t)
          (kill-buffer buf)
          (user-error "The node has no source block %d" (1+ index))))
      (goto-char (match-beginning 0)))
    buf))

(defun rary-live--babel-describe (node)
  "Return a short text that names the Babel block of the live NODE."
  (let ((data (rary-node-data node)))
    (if (plist-get data :live-babel-node)
        (format "Org Babel block %d of node %s" (1+ (or (plist-get data :live-babel-index) 0))
                (plist-get data :live-babel-node))
      (format "Org Babel block at position %s of %s"
              (plist-get data :live-babel-pos) (plist-get data :live-babel-file)))))

(defun rary-live--babel-result (r)
  "Return the Babel result R as text.  A list of lists is an Org table."
  (cond ((stringp r) r)
        ((and (consp r) (cl-every (lambda (x) (or (consp x) (eq x 'hline))) r))
         (orgtbl-to-orgtbl r nil))
        (t (format "%S" r))))

(defun rary-live--babel-run (id)
  "Run the Org Babel block of live node ID of the current board.
The result replaces the text of the node buffer.  The normal Babel
confirmation (`org-confirm-babel-evaluate') asks first.  The edge from
the source node is a flow edge while the block runs."
  (let* ((board (current-buffer))
         (node (rary-node id))
         (data (rary-node-data node))
         (st (rary-live--state id))
         (src-id (plist-get data :live-babel-node))
         (edge (and src-id (rary-node src-id) (rary--edge-between src-id id)))
         (buf (or (rary-live--st-buffer st)
                  (get-buffer-create (rary-live--data node :live-buffer)))))
    (unless (eq (rary-live--st-buffer st) buf)
      (rary-live--attach id buf t))
    (setf (rary-live--st-status st) 'running
          (rary-live--st-ran st) t)
    (let ((rary-inhibit-undo t))
      (when edge (rary-update-edge (rary-edge-id edge) :kind 'flow)))
    (rary-live--refresh id)
    (rary-redraw)
    (cl-flet ((done (ok text)
                (with-current-buffer buf
                  (let ((inhibit-read-only t))
                    (erase-buffer)
                    (insert text)))
                (with-current-buffer board
                  (setf (rary-live--st-status st) (if ok 'done 'failed)
                        (rary-live--st-exit st) (if ok 0 1))
                  (let ((rary-inhibit-undo t))
                    (when (and edge (rary-edge (rary-edge-id edge)))
                      (rary-update-edge (rary-edge-id edge) :kind 'arrow)))
                  (rary-live--refresh id))))
      (let* ((src-node (and src-id (rary-node src-id)))
             (block (cond (src-node
                           (cons (rary-live--babel-text (or (rary-node-text src-node) "")
                                                        (or (plist-get data :live-babel-index) 0))
                                 nil))
                          (t (rary-live--babel-block data))))
             (dir default-directory))
        (unwind-protect
            (condition-case err
                (with-current-buffer (car block)
                  (save-excursion
                    (when (cdr block) (goto-char (cdr block)))
                    (let* ((default-directory (if src-node dir default-directory))
                           (info (org-babel-get-src-block-info)))
                      ;; The normal Babel question, once.  It honors
                      ;; `org-confirm-babel-evaluate' and the :eval header.
                      (if (not (org-babel-confirm-evaluate info))
                          (done nil "Evaluation refused.")
                        (let ((org-confirm-babel-evaluate nil))
                          (done t (rary-live--babel-result
                                   (org-babel-execute-src-block
                                    nil info '((:results . "silent"))))))))))
              (error (done nil (format "Error: %s" (error-message-string err))))
              (quit (done nil "Evaluation stopped.")))
          (when src-node (kill-buffer (car block))))))))

(defun rary-live--src-node-block (node)
  "Return the index of the first source block in the text of NODE, or nil."
  (and (eq (rary-node-format node) 'org)
       (string-match-p org-babel-src-block-regexp (or (rary-node-text node) ""))
       0))

(defun rary-live--editor-block-index ()
  "Return the index (0-based) of the source block at point in this Org buffer."
  (save-excursion
    (let ((start (org-babel-where-is-src-block-head)) (n 0))
      (goto-char (point-min))
      (while (and (re-search-forward org-babel-src-block-regexp nil t)
                  (< (match-beginning 0) start))
        (cl-incf n))
      n)))

(defun rary-live--board-of-file (file pos)
  "Return (BOARD . NODE-ID) of a node whose source is FILE and contains POS.
The node is the first board node that references FILE, best a heading
that contains POS.  Without such a node, return (BOARD) with the most
recent board, or nil when there is no board."
  (let (any)
    (or (cl-loop for b in (rary-text--boards) thereis
                 (with-current-buffer b
                   (cl-loop for n in (rary-text--ref-nodes)
                            when (equal (rary-text--ref-file n) file)
                            do (setq any (or any (cons b (rary-node-id n))))
                            and thereis
                            (and (equal (plist-get (rary-node-data n) :ref-type) "org-id")
                                 (with-current-buffer (find-buffer-visiting file)
                                   (save-excursion
                                     (goto-char (point-min))
                                     (pcase (rary-text--subtree (plist-get (rary-node-data n) :ref))
                                       (`(,_ ,_ ,start ,end) (and (<= start pos) (< pos end))))))
                                 (cons b (rary-node-id n))))))
        any
        (and (rary-text--boards) (list (car (rary-text--boards)))))))

(defun rary-live--add-babel-node (board src-id data label)
  "Add a Babel result node to BOARD for DATA, linked from SRC-ID.
LABEL names the block in the buffer name.  Run the block and return
the new node ID."
  (with-current-buffer board
    (let* ((src (and src-id (rary-node src-id)))
           (name (generate-new-buffer-name (format "*rary-babel: %s*" label)))
           (buf (get-buffer-create name))
           (id (rary-live--add buf (cl-list* :live-kind "babel" data)
                               (and src (+ (rary-node-x src) (rary-node-w src) 80))
                               (and src (rary-node-y src))
                               t)))
      (when src
        (let ((rary-inhibit-undo t))
          (rary-add-edge src-id id)))
      (rary-live--babel-run id)
      id)))

;;;###autoload
(defun rary-live-add-babel ()
  "Run an Org Babel source block and show its result in a new live node.
In an Org buffer with point in a source block: the block of a node
editor, of a file that a node shows, or of any Org file.  On a board:
the first source block of the selected Org node.  The new node has an
edge from the Org node of the block, a flow edge while it runs.  The
normal Babel confirmation asks first."
  (interactive)
  (cond
   ((derived-mode-p 'rary-mode)
    (let* ((node (rary-text--selected))
           (index (or (rary-live--src-node-block node)
                      (user-error "The selected node has no Org source block"))))
      (rary-live--add-babel-node (current-buffer) (rary-node-id node)
                                 (list :live-babel-node (rary-node-id node)
                                       :live-babel-index index)
                                 (or (rary-node-title node) (rary-node-id node)))))
   ((and (derived-mode-p 'org-mode) (org-in-src-block-p))
    (let ((lang (or (car (org-babel-get-src-block-info t)) "block")))
      (if (and rary-text-edit-mode (not rary-text--edit-ref) (buffer-live-p rary-text--edit-board))
          ;; The editor of an owned node: the block is in the node text.
          (rary-live--add-babel-node rary-text--edit-board rary-text--edit-id
                                     (list :live-babel-node rary-text--edit-id
                                           :live-babel-index (rary-live--editor-block-index))
                                     lang)
        (let* ((file (or (buffer-file-name (buffer-base-buffer))
                         (user-error "The Org buffer has no file; save it first")))
               (pos (save-excursion (goto-char (org-babel-where-is-src-block-head)) (point)))
               (target (or (rary-live--board-of-file file pos)
                           (user-error "Open a board first"))))
          (rary-live--add-babel-node (car target) (cdr target)
                                     ;; A relative name is relative to the board.
                                     (list :live-babel-file (with-current-buffer (car target)
                                                              (rary-text--file-name file))
                                           :live-babel-pos pos)
                                     lang)))))
   (t (user-error "Put point in an Org source block, or select an Org node on a board"))))

;;; Restart

(defun rary-live--describe (node)
  "Return what a restart of the live NODE runs, as one line, or nil.
A node of kind \"file\" or without a kind runs nothing."
  (let ((dir (rary-live--data node :live-dir)))
    (pcase (rary-live--data node :live-kind)
      ("shell" (format "shell in %s" dir))
      ("command" (format "command \"%s\" in %s" (rary-live--data node :live-command) dir))
      ("babel" (rary-live--babel-describe node)))))

(defun rary-live--restart-1 (id)
  "Start live node ID of the current board again.  No question here."
  (let* ((node (rary-node id))
         (st (or (rary-live--state id) (progn (rary-live--attach id) (rary-live--state id))))
         (buf (rary-live--source node))
         (dir (or (rary-live--data node :live-dir) default-directory)))
    (pcase (rary-live--data node :live-kind)
      ("shell"
       (unless (and buf (process-live-p (get-buffer-process buf)))
         (let ((new (rary-live--make-shell dir)))
           (rary-update-node id :data (plist-put (copy-sequence (rary-node-data node))
                                                 :live-buffer (buffer-name new)))
           (rary-live--attach id new t))))
      ("command"
       (let ((new (rary-live--run-command (rary-live--data node :live-command) dir buf)))
         (unless (equal (buffer-name new) (rary-live--data node :live-buffer))
           (rary-update-node id :data (plist-put (copy-sequence (rary-node-data node))
                                                 :live-buffer (buffer-name new))))
         (rary-live--attach id new t)
         (setf (rary-live--st-status st) 'running
               (rary-live--st-ran st) t)
         (rary-live--refresh id)))
      ("babel" (rary-live--babel-run id))
      (_ (rary-live--attach id)
         (unless (rary-live--source node)
           (message "No buffer %s" (rary-live--data node :live-buffer)))))))

(defun rary-live-restart (ids &optional confirm)
  "Start the live nodes IDS of the current board again.
A node with a live buffer and a running process keeps it; a command
runs again.  With CONFIRM non-nil (always for an interactive call),
list the commands and directories that will run and ask first, unless
all of them ran in this session already."
  (interactive (list (cl-remove-if-not (lambda (id) (rary-live-node-p (rary-node id)))
                                       (rary-selected-nodes))
                     t))
  (rary--check)
  (let ((runs (cl-loop for id in ids
                       for node = (rary-node id)
                       for st = (rary-live--state id)
                       for what = (rary-live--describe node)
                       when (and what (not (and st (rary-live--st-ran st))))
                       collect what)))
    (when (and confirm runs
               (not (yes-or-no-p (format "Run on this machine:\n  %s\nRun them? "
                                         (string-join runs "\n  ")))))
      (user-error "Nothing runs"))
    (mapc #'rary-live--restart-1 ids)))

(defun rary-live-restart-all (&optional confirm)
  "Start all the live nodes of the board that are not started or closed.
With CONFIRM non-nil (always for an interactive call), list the
commands and directories that will run and ask first."
  (interactive (list t))
  (rary--check)
  (rary-live-restart
   (cl-loop for n in (rary-nodes)
            for st = (rary-live--state (rary-node-id n))
            when (and (rary-live-node-p n)
                      (memq (and st (rary-live--st-status st)) '(nil not-started closed)))
            collect (rary-node-id n))
   confirm))

(defun rary-live-run-again (id)
  "Run the command or the Babel block of live node ID again.
A node read from a board file asks first: see `rary-live-restart'."
  (interactive (list (rary-node-id (rary-live--selected))))
  (rary-live-restart (list id) t))

;;; Commands on a live node

(defun rary-live--selected ()
  "Return the single selected live node, or signal a `user-error'."
  (let ((node (rary-text--selected)))
    (unless (rary-live-node-p node)
      (user-error "Select a live node"))
    node))

(defun rary-live-toggle-tail (id)
  "Toggle whether live node ID shows the end or the top of its buffer."
  (interactive (list (rary-node-id (rary-live--selected))))
  (let* ((node (rary-node id))
         (buf (or (rary-live--source node) (user-error "The node has no buffer")))
         (tail (rary-live--tail-p node buf)))
    (rary-update-node id :data (plist-put (copy-sequence (rary-node-data node))
                                          :live-view (if tail "top" "tail")))
    (message "The node shows the %s of %s" (if tail "top" "end") (buffer-name buf))))

(defun rary-live-detach (id)
  "Turn live node ID into a plain text node with the text of its snapshot.
The buffer stays."
  (interactive (list (rary-node-id (rary-live--selected))))
  (let* ((node (rary-node id))
         (st (rary-live--state id))
         (data (rary-node-data node)))
    (dolist (k '(:live-buffer :live-kind :live-file :live-dir :live-command :live-view
                              :live-babel-node :live-babel-index :live-babel-file :live-babel-pos))
      (setq data (org-plist-delete data k)))
    (rary-update-node id :format 'plain :data data
                      :title (or (rary-live--data node :live-buffer) (rary-node-title node))
                      :text (mapconcat #'substring-no-properties
                                       (and st (rary-live--st-rows st)) "\n"))))

(defun rary-live-open-side (id)
  "Show the buffer of live node ID in the side window at the right."
  (interactive (list (rary-node-id (rary-live--selected))))
  (rary-live--open id 'side-window))

(defun rary-live-open-bottom (id)
  "Show the buffer of live node ID in the side window at the bottom."
  (interactive (list (rary-node-id (rary-live--selected))))
  (rary-live--open id 'bottom-window))

(defun rary-live--open (id place)
  "Show the buffer of live node ID at PLACE, a value of `rary-text-edit-display'."
  (let* ((node (rary-node id))
         (buf (or (rary-live--source node)
                  (user-error "The buffer is closed: restart the node first"))))
    (save-current-buffer
      (rary-text--show buf node place))
    buf))

;;; Focus

(defvar-keymap rary-live-focus-mode-map
  "C-c C-]" #'rary-live-focus-end)

(define-minor-mode rary-live-focus-mode
  "Minor mode of a buffer that a live node shows in focus.
\\<rary-live-focus-mode-map>\\[rary-live-focus-end] or a press on the board gives the snapshot back.
\\{rary-live-focus-mode-map}"
  :lighter " Focus")

(defun rary-live--focus-header ()
  "Return the header line of a live node in focus."
  (concat " " (rary-text--button "Done" #'rary-live-focus-end
                                 "Close the focus and show the snapshot (C-c C-])")
          "  " (rary-text--button "To right" #'rary-live-focus-to-side
                                  "Show the buffer in a side window at the right")
          "  " (rary-text--button "To bottom" #'rary-live-focus-to-bottom
                                  "Show the buffer in a side window at the bottom")
          "   " (string-replace "%" "%%" (buffer-name))))

(defun rary-live-focus (id)
  "Show the real buffer of live node ID in a child frame over the node.
Type in it as in any buffer.  A press on the board outside the child
frame, or \\<rary-live-focus-mode-map>\\[rary-live-focus-end], closes the frame.
Without a graphic display, show the buffer in a window.  Return the
buffer."
  (interactive (list (rary-node-id (rary-live--selected))))
  (let* ((board (current-buffer))
         (node (rary-node id))
         (buf (or (rary-live--source node)
                  (user-error "The buffer is closed: restart the node first"))))
    (save-current-buffer
      (rary-text--show buf node 'child-frame))
    (with-current-buffer buf
      (setq-local rary-text--edit-board board
                  rary-text--edit-id id
                  rary-text--edit-close-function #'rary-live-focus-end)
      (rary-live-focus-mode 1)
      (add-hook 'kill-buffer-hook #'rary-text--delete-frame nil t)
      (when (frame-live-p rary-text--edit-frame)
        (let ((win (frame-root-window rary-text--edit-frame)))
          (set-window-parameter win 'header-line-format '(:eval (rary-live--focus-header)))
          (when (rary-live--tail-p node buf)
            (set-window-point win (point-max))))))
    buf))

(defun rary-live--focus-close ()
  "Close the focus of the current buffer.  Return its board and node ID."
  (unless rary-live-focus-mode
    (user-error "This buffer is not in focus"))
  (let ((board rary-text--edit-board)
        (id rary-text--edit-id))
    (rary-text--delete-frame)
    ;; `select-window' changes the current buffer: keep this one.
    (save-current-buffer (rary-text--focus-board))
    (rary-live-focus-mode -1)
    (remove-hook 'kill-buffer-hook #'rary-text--delete-frame t)
    (kill-local-variable 'rary-text--edit-board)
    (kill-local-variable 'rary-text--edit-id)
    (kill-local-variable 'rary-text--edit-close-function)
    (when (buffer-live-p board)
      (with-current-buffer board
        (rary-live--refresh id)))
    (cons board id)))

(defun rary-live-focus-end ()
  "Close the child frame of the live node in focus and show its snapshot."
  (interactive)
  (rary-live--focus-close)
  nil)

(defun rary-live-focus-to-side ()
  "Close the focus and show the buffer in a side window at the right."
  (interactive)
  (pcase-let ((`(,board . ,id) (rary-live--focus-close)))
    (with-current-buffer board (rary-live--open id 'side-window))))

(defun rary-live-focus-to-bottom ()
  "Close the focus and show the buffer in a side window at the bottom."
  (interactive)
  (pcase-let ((`(,board . ,id) (rary-live--focus-close)))
    (with-current-buffer board (rary-live--open id 'bottom-window))))

(defun rary-live--activate (id)
  "Start the focus of node ID when it is a live node with a buffer.
This is in `rary-node-activate-functions'."
  (let ((node (rary-node id)))
    (when (rary-live-node-p node)
      (if (rary-live--source node)
          (rary-live-focus id)
        (message "%s" (substitute-command-keys
                       "The node is not started: right click > Restart"))))))

(add-hook 'rary-node-activate-functions #'rary-live--activate)

;;; Context menu

(defun rary-live--context-menu (menu hit x y)
  "Add the live node items to the context MENU of HIT at X, Y.
A function of `rary-context-menu-functions'."
  (pcase hit
    (`(node ,id . ,_)
     (let ((node (rary-node id))
           (one (= (length (rary-selected-nodes)) 1)))
       (if (rary-live-node-p node)
           (let* ((buf (rary-live--source node))
                  (kind (rary-live--data node :live-kind))
                  (on (and one buf t)))
             ;; The editor items do nothing on a live node, and its title
             ;; is the buffer name.
             (dolist (key '(rary-text-edit rary-text-edit-side rary-text-edit-bottom rary-text-fit
                                           rename))
               (keymap-unset menu (format "<%s>" key) t))
             ;; `define-key' puts an item first: add them in reverse order.
             (when (member kind '("command" "babel"))
               (define-key menu [rary-live-run-again]
                 `(menu-item "Run again" rary-live-run-again :enable ,one)))
             (define-key menu [rary-live-restart]
               `(menu-item "Restart" rary-live-restart :enable ,(not (and buf t))))
             (define-key menu [rary-live-sep] '(menu-item "--"))
             (define-key menu [rary-live-detach]
               `(menu-item "Detach (keep the text)" rary-live-detach :enable ,one))
             (define-key menu [rary-live-toggle-tail]
               `(menu-item "Follow end" rary-live-toggle-tail :enable ,on
                           :button (:toggle . ,(and buf (rary-live--tail-p node buf) t))))
             (define-key menu [rary-live-open-bottom]
               `(menu-item "Open at the bottom" rary-live-open-bottom :enable ,on))
             (define-key menu [rary-live-open-side]
               `(menu-item "Open in side window" rary-live-open-side :enable ,on))
             (define-key menu [rary-live-focus]
               `(menu-item "Focus" rary-live-focus :enable ,on :keys "RET")))
         (when (and one (rary-live--src-node-block node))
           (define-key-after menu [rary-live-add-babel]
             '(menu-item "Run source block" rary-live-add-babel) 'raise)))))
    ('nil
     (let ((live (make-sparse-keymap)))
       (rary--item live 'buffer "Add buffer..."
                   (lambda () (interactive)
                     (rary-live-add-buffer (read-buffer "Show buffer: " (other-buffer) t) x y))
                   t)
       (rary--item live 'shell "Add shell..."
                   (lambda () (interactive)
                     (rary-live-add-shell
                      (read-directory-name "Shell in directory: " default-directory nil t) x y))
                   t)
       (rary--item live 'command "Add command..."
                   (lambda () (interactive)
                     (rary-live-add-command
                      (read-shell-command "Run command: ")
                      (read-directory-name "In directory: " default-directory nil t) x y))
                   t)
       (rary--item live 'file "Follow file..."
                   (lambda () (interactive)
                     (rary-live-add-file (read-file-name "Follow file: " nil nil t) x y))
                   t)
       (rary--item live 'sep "--" nil)
       (rary--item live 'restart-all "Restart all live nodes..." #'rary-live-restart-all
                   (cl-some (lambda (n)
                              (and (rary-live-node-p n) (not (rary-live--source n))))
                            (rary-nodes)))
       (define-key-after menu [rary-live] `(menu-item "Live" ,live) 'sep-view))))
  menu)

;; After the function of rary-text: it removes the editor items there.
(add-hook 'rary-context-menu-functions #'rary-live--context-menu 90)

;;; Demo

(defconst rary-live--demo-org
  "* Babel block
Right click > Run source block, or run it in the editor.

#+begin_src emacs-lisp
(mapcar (lambda (n) (list n (* n n) (expt 2 n)))
        (number-sequence 1 8))
#+end_src
"
  "Text of the Org node of `rary-live-demo'.")

(defconst rary-live--demo-hint
  "Live nodes show Emacs buffers.

- Double click the shell node, type a command, then click the board.
- The command node prints a line each second and ends with exit 0.
- The file node follows the log that the command writes.
- Right click a live node: Restart, Run again, Follow end, Detach.
- The wheel zooms: the text scales."
  "Text of the title card of `rary-live-demo'.")

;;;###autoload
(defun rary-live-demo ()
  "Show a board with live nodes in the buffer *rary-live-demo*.
It has a shell, a command that prints lines over time, a file that the
command writes, and an Org node with a Babel block and its result."
  (interactive)
  (when-let* ((old (get-buffer "*rary-live-demo*")))
    ;; Kill the buffers that the old demo made, without questions.
    (let ((kill-buffer-query-functions nil))
      (dolist (st (with-current-buffer old
                    (and rary-live--states (hash-table-values rary-live--states))))
        (let ((b (rary-live--st-buffer st)))
          (when (and (buffer-live-p b) (buffer-local-value 'rary-live--made b))
            (kill-buffer b))))
      (kill-buffer old)))
  (let* ((dir (make-temp-file "rary-live-demo-" t))
         (log (expand-file-name "demo.log" dir))
         (buf (rary-board-create "*rary-live-demo*")))
    (write-region "" nil log nil 'silent)
    (switch-to-buffer buf)
    (setq default-directory (file-name-as-directory dir))
    (rary--fit (selected-window))
    (rary-add-node :id "hint" :x 0 :y -260 :w 1180 :h 220 :title "Live nodes"
                   :format 'org :text rary-live--demo-hint)
    (let ((shell (rary-live-add-shell dir 0 0))
          (cmd (rary-live-add-command
                (format "for i in $(seq 1 20); do echo \"line $i at $(date +%%T)\" | tee -a %s; sleep 1; done"
                        (shell-quote-argument log))
                dir 620 0))
          (file (rary-live-add-file log 620 360))
          (org (rary-add-node :id "babel" :x 0 :y 360 :w 300 :h 300 :title "Org Babel"
                              :format 'org :text rary-live--demo-org)))
      (ignore shell)
      (rary-add-edge cmd file :label "writes")
      (rary-select (list org))
      (let ((result (rary-live-add-babel)))
        (rary-update-node result :x 340 :y 360 :w 260 :h 300))
      (rary-select nil))
    (rary-node-fit-height "hint")
    (rary-move-node "hint" 0 (- -40 (rary-node-h (rary-node "hint"))))
    (rary-fit-view)
    buf))

(provide 'rary-live)
;;; rary-live.el ends here
