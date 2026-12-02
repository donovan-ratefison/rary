;;; panel-demo.el --- A send dialog, a help panel, a board title and an empty hint  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run with `make panel-demo', or:
;;
;;   emacs -Q -L . -l examples/panel-demo.el -f rary-panel-demo
;;
;; A board with some cards, a title pill at the top left and a send
;; dialog in the look of the Toko client.  On the board: `s' shows the
;; send dialog, `a' shows it next to the selected card, `m' shows a
;; menu of actions next to it, `d' shows a drawing picker with image
;; tiles and a library of images with thumbnails (its header icon and
;; its toast show an image in its own colors), a HUD shows a date with
;; a color icon under it, `c' shows a calendar, `i' runs an iris
;; transition from the selected card to the last card, `?' (or a click on
;; the title) shows the help panel, `E' empties the board to show the empty hint, `n' adds a
;; card.  The dialog changes its preview when the context changes.  It
;; has two text fields (a model name with completions, extra arguments
;; that send with RET) and an Archive button that shows a toast with an
;; Undo action.

;;; Code:

(require 'rary)
(require 'rary-panel)

(defconst rary-panel-demo--icons
  (expand-file-name "../icons/" (file-name-directory (or load-file-name buffer-file-name)))
  "Directory of the icons of rary.")

(defconst rary-panel-demo--root
  (expand-file-name "../" (file-name-directory (or load-file-name buffer-file-name)))
  "Root directory of rary.")

(defun rary-panel-demo--preview (context)
  "Return the prompt preview for the CONTEXT value."
  (pcase context
    ('card "Refactor the parser of the board files.\nKeep the format of version 1.")
    ('last "Refactor the parser of the board files.\nKeep the format of version 1.\n\nLast exchange:\n> The reader fails on a node without :w.\n< I added a default width of 220.")
    (_ "Refactor the parser of the board files.\nKeep the format of version 1.\n\nWhole chain (4 cards):\n1. Read the spec of the board files\n2. List the keys of a node\n3. Add the default width\n4. Test the reader on old files")))

(defun rary-panel-demo--send-spec (&optional context anchor)
  "Return the spec of the send dialog with CONTEXT, next to ANCHOR or centered."
  (let ((context (or context 'card)))
    (list
     :title "Send \"Refactor the parser\""
     :subtitle "The agent gets the card and the context that you pick."
     :icon (expand-file-name "send.svg" rary-panel-demo--icons)
     :anchor anchor
     :width 500
     :sections
     `((:label "Agent"
        :items ((:type choice :key agent :value claude
                 :rows ((:value claude :title "claude" :detail "Continues conversation c3039ab9" :badge "idle")
                        (:value pi :title "pi" :detail "New conversation" :badge "2 queued")
                        (:value custom :title "Custom..." :detail "Type a command")))))
       (:label "Model"
        :items ((:type chips :key model :value default
                 :options ((:value default :label "Default") (:value opus :label "opus")
                           (:value sonnet :label "sonnet") (:value haiku :label "haiku")
                           (:value custom :label "Custom...")))
                (:type field :key model-name :label "Custom model" :value ""
                 :placeholder "Type a model name"
                 :completions ("claude-opus-4" "claude-sonnet-4" "claude-haiku-4"))))
       (:label "Context"
        :items ((:type chips :key context :value ,context
                 :options ((:value card :label "This card") (:value last :label "Last exchange")
                           (:value chain :label "Whole chain")))
                (:type toggle :key clear :label "Clear context first"
                 :detail "The agent forgets the conversation before this prompt.")))
       (:label "When"
        :items ((:type chips :key when :value now
                 :options ((:value now :label "Now") (:value hour :label "In 1 hour")
                           (:value tomorrow :label "Tomorrow 9:00") (:value pick :label "Pick a time...")))))
       (:label "Options"
        :items ((:type toggle :key notify :label "Notify me at the end"
                 :detail "A desktop notification when the agent stops." :value t)
                (:type field :key args :label "Extra arguments" :value ""
                 :placeholder "--verbose" :submit t
                 :detail "RET in this field sends the card.")
                (:type toggle :key tests :label "Run the tests after"
                 :detail "The agent runs make test before it stops.")
                (:type toggle :key thread :label "Open the thread"
                 :detail "Show the conversation in a side window.")
                (:type toggle :key keep :label "Keep the card in the queue"
                 :detail "The card stays in the queue after the send.")))
       (:label "Prompt"
        :items ((:type text :face code :text ,(rary-panel-demo--preview context)))))
     :buttons '((:key cancel-button :label "Cancel" :hint "Esc")
                (:key archive :label "Archive")
                (:key send :label "Send" :hint "RET" :primary t))
     :footer "Tab moves between the fields")))

(defun rary-panel-demo--send-callback (action values)
  "Answer the send dialog: ACTION and VALUES as `rary-show-panel' gives them."
  (pcase action
    ('change (let ((spec (copy-tree (rary-panel-demo--send-spec (alist-get 'context values)
                                                                (plist-get (rary-panel) :anchor)))))
               ;; Keep the values of the user: drop the :value keys of the spec.
               (dolist (sec (plist-get spec :sections))
                 (dolist (item (plist-get sec :items))
                   (cl-remf item :value)))
               (rary-panel-update spec)))
    ('send (message "Send to %s, model %s %s, args %S, context %s, %s"
                    (alist-get 'agent values) (alist-get 'model values)
                    (alist-get 'model-name values) (alist-get 'args values)
                    (alist-get 'context values) (alist-get 'when values)))
    ('archive (rary-show-toast "Card archived: Refactor the parser"
                               :action "Undo" :hint "C-/"
                               :icon (expand-file-name "marks/check.svg" rary-panel-demo--icons)
                               :callback (lambda () (message "Archive undone"))))
    (_ (message "Canceled"))))

(defun rary-panel-demo-send (&optional anchored)
  "Show the send dialog: centered, or next to the selected card with ANCHORED."
  (interactive "P")
  (let ((anchor (and anchored (car (rary-selected-nodes)))))
    (rary-show-panel (rary-panel-demo--send-spec nil anchor) #'rary-panel-demo--send-callback)))

(defun rary-panel-demo-send-here ()
  "Show the send dialog next to the selected card (or the first card)."
  (interactive)
  (unless (rary-selected-nodes)
    (rary-select (list (rary-node-id (car (rary-nodes))))))
  (rary-panel-demo-send t))

(defun rary-panel-demo-more ()
  "Show a menu of actions next to the selected card (or the first card).
The choice list has :radio nil: the rows of a menu, with no radio mark."
  (interactive)
  (unless (rary-selected-nodes)
    (rary-select (list (rary-node-id (car (rary-nodes))))))
  (let ((icon (lambda (name) (expand-file-name name rary-panel-demo--icons))))
    (rary-show-panel
     (list :title "Refactor the parser"
           :anchor (car (rary-selected-nodes))
           :width 320
           :sections
           `((:items ((:type choice :key action :radio nil
                       :rows ((:value edit :title "Edit" :icon ,(funcall icon "edit.svg") :badge "e")
                              (:value duplicate :title "Duplicate" :icon ,(funcall icon "duplicate.svg"))
                              (:value copy :title "Copy as text" :icon ,(funcall icon "copy.svg"))
                              (:value focus :title "Focus" :icon ,(funcall icon "focus.svg") :badge "f")
                              (:value color :title "Color" :icon ,(funcall icon "color.svg"))
                              (:value delete :title "Delete" :icon ,(funcall icon "delete.svg") :badge "DEL"))))))
           :buttons '((:key run :label "Run" :hint "RET" :primary t)))
     (lambda (action values)
       (when (eq action 'run)
         (message "Run %s" (alist-get 'action values)))))))

(defun rary-panel-demo-drawing ()
  "Show a drawing picker: image tiles, and a library of images with thumbnails.
The images are SVG and PNG files of rary in their own colors.  The last
file does not exist: its tile and its row show an empty box."
  (interactive)
  (let* ((file (lambda (name) (expand-file-name name rary-panel-demo--root)))
         (images `((fountain "Fountain" ,(funcall file "examples/assets/fountain-0.svg"))
                   (flag "Flag" ,(funcall file "examples/assets/flag-0.svg"))
                   (logo "Logo" ,(funcall file "docs/logo.svg"))
                   (board "Board" ,(funcall file "docs/board.png"))
                   (missing "Missing" ,(funcall file "examples/assets/missing.svg")))))
    (rary-show-panel
     (list :title "Drawing of the card"
           :image (funcall file "examples/assets/fountain-0.svg")
           :subtitle "Pick an image for \"Refactor the parser\"."
           :width 460
           :sections
           `((:label "Drawing"
              :items ((:type chips :key drawing :value fountain
                       :options ,(mapcar (lambda (i) (list :value (nth 0 i) :label (nth 1 i) :image (nth 2 i)))
                                         images))))
             (:label "Library"
              :items ((:type choice :key library :value fountain
                       :rows ,(mapcar (lambda (i) (list :value (nth 0 i) :title (nth 1 i)
                                                        :detail (file-name-nondirectory (nth 2 i))
                                                        :image (nth 2 i)))
                                      images)))))
           :buttons '((:key cancel-button :label "Cancel" :hint "Esc")
                      (:key pick :label "Use" :hint "RET" :primary t)))
     (lambda (action values)
       (when (eq action 'pick)
         (let ((i (assq (alist-get 'drawing values) images)))
           (rary-show-toast (format "Drawing: %s" (nth 1 i)) :image (nth 2 i))))))))

(defun rary-panel-demo-calendar ()
  "Show a calendar to pick the day of the selected card.
Today has a ring, and two days have a mark."
  (interactive)
  (let* ((day (lambda (n)
                (let ((tm (decode-time (time-add nil (* n 86400)))))
                  (list (decoded-time-year tm) (decoded-time-month tm) (decoded-time-day tm)))))
         (today (funcall day 0)))
    (rary-show-panel
     (list :title "Due date"
           :subtitle "Pick the day of \"Refactor the parser\"."
           :width 360
           :sections `((:label "Day"
                        :items ((:type calendar :key date :value ,today :today ,today
                                 :marks (,(funcall day 3) ,(funcall day 10))))))
           :buttons '((:key cancel-button :label "Cancel" :hint "Esc")
                      (:key pick :label "Set" :hint "RET" :primary t)))
     (lambda (action values)
       (when (eq action 'pick)
         (pcase-let ((`(,y ,m ,d) (alist-get 'date values)))
           (rary-show-toast (format "Due on %d-%02d-%02d" y m d))))))))

(defun rary-panel-demo-iris ()
  "Close an iris on the selected card (else the first), open it on the last card.
At the midpoint, the view jumps to the last card and selects it."
  (interactive)
  (let* ((nodes (rary-nodes))
         (from (or (and (rary-selected-nodes) (rary-node (car (rary-selected-nodes)))) (car nodes)))
         (to (car (last nodes)))
         (mid (lambda (n) (list (+ (rary-node-x n) (/ (rary-node-w n) 2.0))
                                (+ (rary-node-y n) (/ (rary-node-h n) 2.0))))))
    (when to
      (pcase-let ((`(,x ,y) (funcall mid from))
                  (`(,x2 ,y2) (funcall mid to)))
        (rary-run-transition
         'iris :x x :y y :x2 x2 :y2 y2
         :midpoint (lambda ()
                     (rary-select (list (rary-node-id to)))
                     (apply #'rary-set-view
                            (rary-fit-target 200 1.2 (vector (rary-node-x to) (rary-node-y to)
                                                             (rary-node-w to) (rary-node-h to)))))
         :done (lambda () (rary-show-toast (format "Now on \"%s\"" (rary-node-title to)))))))))

(defun rary-panel-demo-help (&rest _)
  "Show the help panel with the keys of the demo."
  (interactive)
  (rary-show-panel
   (list :title "Keys of this board"
         :subtitle "rary panel demo"
         :width 440
         :sections '((:label "Panels"
                      :items ((:type keys :rows (("s" . "Send dialog, centered")
                                                 ("a" . "Send dialog next to the selected card")
                                                 ("m" . "Menu of actions next to the selected card")
                                                 ("d" . "Drawing picker with images")
                                                 ("c" . "Calendar")
                                                 ("i" . "Iris transition to the last card")
                                                 ("?" . "This help")
                                                 ("E" . "Empty the board")))))
                     (:label "In a panel"
                      :items ((:type keys :rows (("TAB" . "Next field")
                                                 ("Up Down" . "Move in a list")
                                                 ("Left Right" . "Move in a segmented control")
                                                 ("SPC" . "Turn a switch")
                                                 ("RET" . "Primary button")
                                                 ("Esc" . "Close"))))))
         :buttons '((:key close :label "Close" :hint "RET" :primary t)))
   #'ignore))

(defun rary-panel-demo-empty ()
  "Delete all cards: the empty hint shows."
  (interactive)
  (rary-clear)
  (rary-set-board-title "Refactor sprint" "0 cards" (expand-file-name "board.svg" rary-panel-demo--icons)))

(defun rary-panel-demo--count (&rest _)
  "Show the card count in the board title."
  (rary-set-board-title "Refactor sprint" (format "%d cards" (length (rary-nodes)))
                        (expand-file-name "board.svg" rary-panel-demo--icons)))

(defvar-keymap rary-panel-demo-mode-map
  :doc "Keys of the panel demo."
  "s" #'rary-panel-demo-send
  "a" #'rary-panel-demo-send-here
  "m" #'rary-panel-demo-more
  "d" #'rary-panel-demo-drawing
  "c" #'rary-panel-demo-calendar
  "i" #'rary-panel-demo-iris
  "?" #'rary-panel-demo-help
  "E" #'rary-panel-demo-empty)

(define-minor-mode rary-panel-demo-mode
  "Keys of the panel demo board."
  :lighter " Demo")

(defun rary-panel-demo ()
  "Show a board with a title pill, an empty hint and the send dialog."
  (interactive)
  (when-let* ((old (get-buffer "*rary panel demo*")))
    (kill-buffer old))
  (let ((buf (rary-board-create "*rary panel demo*")))
    (switch-to-buffer buf)
    (with-current-buffer buf
      (rary-panel-demo-mode 1)
      (let ((titles '("Read the spec of the board files" "List the keys of a node"
                      "Add the default width" "Test the reader on old files"
                      "Refactor the parser" "Write the changelog")))
        (dotimes (i (length titles))
          (rary-add-node :x (* (% i 3) 300) :y (* (/ i 3) 190) :title (nth i titles)
                         :text "A step of the refactor sprint."))
        (dotimes (i (1- (length titles)))
          (unless (= (% (1+ i) 3) 0)
            (rary-add-edge (rary-node-id (nth i (rary-nodes))) (rary-node-id (nth (1+ i) (rary-nodes))))))))
    (with-current-buffer buf
      (rary-set-empty-hint "An empty board"
                           "Add a card to start. Paste text from another program to make a card of it."
                           '(("n" . "New card") ("C-y" . "Paste") ("?" . "Help")))
      (rary-panel-demo--count)
      (rary-set-hud `(("Wednesday 2 December" 0.5 14 center 13 nil)
                      (nil 0.5 38 center nil nil
                           :image ,(expand-file-name "examples/assets/flag-0.svg" rary-panel-demo--root)
                           :size 22)))
      (add-hook 'rary-change-functions #'rary-panel-demo--count nil t)
      (add-hook 'rary-board-title-functions #'rary-panel-demo-help nil t)
      (rary--fit (selected-window))
      (apply #'rary-set-view (rary-fit-target 120 1.0))
      (run-with-timer 0.5 nil (lambda () (when (buffer-live-p buf)
                                          (with-current-buffer buf (rary-panel-demo-send))))))
    buf))

(provide 'panel-demo)
;;; panel-demo.el ends here
