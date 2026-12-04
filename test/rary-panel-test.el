;;; rary-panel-test.el --- Tests for rary-panel  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run with `make test'.  The board is not shown, so the motions jump
;; to their end.  The tests draw the board in a canvas of 900 x 700
;; pixels and find the parts of the panel with the hit test.

;;; Code:

(require 'ert)
(require 'rary)
(require 'rary-panel)
(require 'ert-x)

(declare-function rary-test--drag "rary-test" (events))

(declare-function rary-core-render "rary-core" (board canvas width height view-x view-y zoom))

(defmacro rary-panel-test--with-board (&rest body)
  "Run BODY in a new board buffer with a callback log in `calls'."
  (declare (indent 0))
  `(let ((buf (rary-board-create "*rary-panel-test*"))
         (rary-animate nil))
     (unwind-protect
         (with-current-buffer buf ,@body)
       (kill-buffer buf))))

(defun rary-panel-test--spec (&rest plist)
  "Return the send dialog spec, with the keys of PLIST in place of its keys."
  (let ((spec (list :title "Send \"Refactor the parser\""
                    :subtitle "Pick the agent"
                    :sections
                    (list (list :label "Agent"
                                :items (list (list :type 'choice :key 'agent :value 'claude
                                                   :rows (list (list :value 'claude :title "claude"
                                                                     :detail "Continues conversation c3039ab9"
                                                                     :badge "idle")
                                                               (list :value 'pi :title "pi"
                                                                     :detail "New conversation")
                                                               (list :value 'off :title "Off" :disabled t)
                                                               (list :value 'custom :title "Custom...")))))
                          (list :label "Model"
                                :items (list (list :type 'chips :key 'model :value 'default
                                                   :options (list (list :value 'default :label "Default")
                                                                  (list :value 'opus :label "opus")
                                                                  (list :value 'sonnet :label "sonnet")
                                                                  (list :value 'custom :label "Custom...")))))
                          (list :items (list (list :type 'toggle :key 'clear :label "Clear context first")
                                             (list :type 'text :face 'code :text "Refactor the parser."))))
                    :buttons (list (list :key 'cancel-button :label "Cancel")
                                   (list :key 'send :label "Send" :hint "RET" :primary t)
                                   (list :key 'later :label "Later" :hint "l"))
                    :footer "Esc to cancel")))
    (while plist
      (setq spec (plist-put spec (pop plist) (pop plist))))
    spec))

(defvar rary-panel-test--height 700 "Height in pixels of the test canvas.")

(defun rary-panel-test--draw ()
  "Draw the board in a canvas of 900 x `rary-panel-test--height' pixels."
  (rary-core-render rary--board
                    (list 'image :type 'canvas :id 'rary-panel-test
                          :data-width 900 :data-height rary-panel-test--height)
                    900 rary-panel-test--height 0 0 1))

(defun rary-panel-test--find (part n i)
  "Return the pixel (X . Y) of the panel part PART N I, or nil.
PART is a string as `rary-panel--spot' gives it."
  (rary-panel-test--draw)
  (catch 'found
    (cl-loop for y from 0 below rary-panel-test--height by 5
             do (cl-loop for x from 0 below 900 by 5
                         when (equal (rary-panel--spot x y) (list part n i))
                         do (throw 'found (cons (+ x 2) (+ y 2)))))
    nil))

(defun rary-panel-test--posn (xy)
  "Return a mouse position at the pixel XY of the selected window."
  (list (selected-window) nil xy 0 nil 1 nil nil nil nil))

(defun rary-panel-test--click (xy &optional double)
  "Click at the pixel XY: a press and its release.  DOUBLE: a double click."
  (let* ((p (rary-panel-test--posn xy))
         (queue (list (list (if double 'double-mouse-1 'mouse-1) p))))
    (cl-letf (((symbol-function 'read-event) (lambda (&rest _) (pop queue))))
      (rary-panel-click (list (if double 'double-down-mouse-1 'down-mouse-1) p)))))

(defun rary-panel-test--key (key)
  "Run the command of KEY (a `kbd' string) in the board, as a key press."
  (let* ((keys (kbd key))
         (last-command-event (aref keys (1- (length keys)))))
    (call-interactively (key-binding keys))))

(defmacro rary-panel-test--log (&rest body)
  "Run BODY with `calls', the list of the callback calls, the last first."
  (declare (indent 0))
  `(let ((calls nil))
     (ignore calls)
     (cl-flet ((cb (action values) (push (list action values) calls)))
       ,@body)))

(ert-deftest rary-panel-test-spec-check ()
  (rary-panel-test--with-board
    (rary-add-node :id "a")
    (rary-panel-test--log
      (should (eq (rary-show-panel (rary-panel-test--spec) #'cb) t))
      (let ((spec (rary-panel)))
        ;; A bad type, key or value is an error and changes nothing.
        (dolist (bad (append
                      (list (rary-panel-test--spec :title nil)
                            (rary-panel-test--spec :title 'x)
                            (rary-panel-test--spec :color 3)
                            (rary-panel-test--spec :width 50)
                            (rary-panel-test--spec :width "480")
                            (rary-panel-test--spec :anchor "zz")
                            (rary-panel-test--spec :anchor 4)
                            (rary-panel-test--spec :focus 'nope)
                            (rary-panel-test--spec :footer 3)
                            (rary-panel-test--spec :buttons '((:key a :label "A" :primary t)
                                                              (:key b :label "B" :primary t)))
                            (rary-panel-test--spec :buttons '((:key cancel :label "A")))
                            (rary-panel-test--spec :buttons '((:key a :label "A") (:key a :label "B")))
                            (rary-panel-test--spec :buttons '((:key a)))
                            '(:title "A" . "B"))
                      (mapcar (lambda (items)
                                (rary-panel-test--spec :sections (list (list :label "A" :items items))))
                              '(((:type slider :key s))
                                ((:type choice :key c :rows nil))
                                ((:type choice :key c :value zz :rows ((:value a :title "A"))))
                                ((:type choice :rows ((:value a :title "A"))))
                                ((:type choice :key c :rows ((:value a :title 1))))
                                ((:type chips :key c :options ((:value a))))
                                ((:type toggle :key c :label "T" :value 1))
                                ((:type toggle :key c :label "T") (:type toggle :key c :label "U"))
                                ((:type text :text "x" :face bold))
                                ((:type keys :rows (("a" . 1))))
                                ((:type text :text "x" :size 3))
                                ((:type choice :key c :radio 1 :rows ((:value a :title "A"))))
                                ((:type choice :key c :rows ((:value a :title "A" :color 3))))
                                ((:type choice :key c :rows ((:value a :title "A" :color "no-such-color"))))
                                ((:type chips :key c :radio nil :options ((:value a :label "A"))))))))
          (should-error (rary-show-panel bad #'cb))
          (should-error (rary-panel-update bad))
          (should (eq (rary-panel) spec)))
        (should-error (rary-show-panel spec 'not-a-function))
        ;; A choice item with :radio nil is a menu: the module gets nil, else t.
        ;; A row :color goes as an integer #xRRGGBB.
        (let ((menu (rary-panel-test--spec
                     :sections '((:items ((:type choice :key act :radio nil
                                           :rows ((:value a :title "Archive" :color "#2563eb")
                                                  (:value b :title "Delete" :color "red"))))))))
              (sent nil)
              (real (symbol-function 'rary-core-set-panel)))
          (cl-letf (((symbol-function 'rary-core-set-panel)
                     (lambda (b v) (push v sent) (funcall real b v))))
            (should (rary-show-panel menu #'cb))
            (should (rary-show-panel (rary-panel-test--spec) #'cb)))
          (should (equal (mapcar (lambda (v) (aref (aref (aref (aref v 5) 0) 1) 0)) (nreverse sent))
                         '(["choice" [["Archive" "" nil "" nil #x2563eb nil] ["Delete" "" nil "" nil #xff0000 nil]]
                            nil 0 nil]
                           ["choice" [["claude" "Continues conversation c3039ab9" nil "idle" nil nil nil]
                                      ["pi" "New conversation" nil "" nil nil nil]
                                      ["Off" "" nil "" t nil nil]
                                      ["Custom..." "" nil "" nil nil nil]]
                            0 0 t]))))
        ;; An anchored panel needs a node of the board.
        (should (rary-show-panel (rary-panel-test--spec :anchor "a") #'cb))
        ;; An icon file that cannot be read gives nil, and the panel shows.
        (should-not (rary-show-panel (rary-panel-test--spec :icon "/no/icon.svg") #'cb))
        (should (rary-panel))
        (rary-hide-panel)
        (should-not (rary-panel))
        (should-error (rary-panel-update spec))
        ;; No callback call: a hide is not a cancel.
        (should-not calls)))))

(ert-deftest rary-panel-test-clicks ()
  (skip-unless (fboundp 'rary-core-render))
  (rary-panel-test--with-board
    (rary-panel-test--log
      (rary-show-panel (rary-panel-test--spec) #'cb)
      (should (equal (rary-panel-values) '((agent . claude) (model . default) (clear))))
      ;; A click on a row selects it and calls back with `change'.
      (rary-panel-test--click (rary-panel-test--find "row" 0 1))
      (should (equal (car calls) '(change ((agent . pi) (model . default) (clear)))))
      ;; The hit of the panel parts.
      (let ((xy (rary-panel-test--find "row" 0 3)))
        (should (equal (rary-hit (car xy) (cdr xy)) '(panel choice agent custom))))
      (should-not (rary-panel-test--find "row" 0 2))
      ;; A click on a chip, on the toggle.
      (rary-panel-test--click (rary-panel-test--find "chip" 1 2))
      (should (equal (car calls) '(change ((agent . pi) (model . sonnet) (clear)))))
      (rary-panel-test--click (rary-panel-test--find "toggle" 2 0))
      (should (equal (car calls) '(change ((agent . pi) (model . sonnet) (clear . t)))))
      ;; The custom value is a normal value.
      (rary-panel-test--click (rary-panel-test--find "chip" 1 3))
      (should (equal (car calls) '(change ((agent . pi) (model . custom) (clear . t)))))
      ;; A click on the body or on the selected row changes nothing.
      (let ((n (length calls)))
        (rary-panel-test--click (rary-panel-test--find "row" 0 1))
        (should (equal (rary-hit 230 300) '(panel nil)))
        (rary-panel-test--click '(230 . 300))
        (should (= (length calls) n)))
      ;; A click on a button closes the panel, then calls back with its key.
      (rary-panel-test--click (rary-panel-test--find "button" 1 0))
      (should (equal (car calls) '(send ((agent . pi) (model . custom) (clear . t)))))
      (should-not (rary-panel))
      ;; A double click on a row presses the primary button.
      (rary-show-panel (rary-panel-test--spec) #'cb)
      (let ((xy (rary-panel-test--find "row" 0 1)))
        (rary-panel-test--click xy)
        (rary-panel-test--click xy t))
      (should (equal (car calls) '(send ((agent . pi) (model . default) (clear)))))
      ;; A click on the scrim cancels.
      (rary-show-panel (rary-panel-test--spec) #'cb)
      (rary-panel-test--draw)
      (should-not (rary-hit 10 10))
      (rary-panel-test--click '(10 . 10))
      (should (equal (car calls) '(cancel ((agent . claude) (model . default) (clear)))))
      (should-not (rary-panel))
      ;; With no panel, the hit is the board again.
      (rary-panel-test--draw)
      (should-not (rary-panel--spot 10 10)))))

(ert-deftest rary-panel-test-keys ()
  (skip-unless (fboundp 'rary-core-render))
  (rary-panel-test--with-board
    (rary-panel-test--log
      (rary-show-panel (rary-panel-test--spec) #'cb)
      (should (eq rary-panel--focus 'agent))
      ;; The keys of the board do not run; the other keys of Emacs do.
      (should (eq (key-binding "n") #'ignore))
      (should (eq (key-binding (kbd "C-/")) #'ignore))
      (should (eq (key-binding (kbd "C-y")) #'ignore))
      (should (eq (key-binding (kbd "<down-mouse-3>")) #'ignore))
      (should (eq (key-binding (kbd "C-x b")) #'switch-to-buffer))
      (should (eq (key-binding (kbd "M-x")) #'execute-extended-command))
      ;; Down and up select in the choice list, past the disabled row.
      (rary-panel-test--key "<down>")
      (should (equal (car calls) '(change ((agent . pi) (model . default) (clear)))))
      (rary-panel-test--key "<down>")
      (should (equal (car calls) '(change ((agent . custom) (model . default) (clear)))))
      (rary-panel-test--key "C-p")
      (should (equal (caar (cdr (car calls))) '(agent . pi)))
      (rary-panel-test--key "<up>")
      (should (equal (caar (cdr (car calls))) '(agent . claude)))
      ;; A digit selects that row of the focused list; a disabled row does not take it.
      (rary-panel-test--key "2")
      (should (equal (caar (cdr (car calls))) '(agent . pi)))
      (let ((n (length calls)))
        (rary-panel-test--key "3")
        (should (= (length calls) n)))
      ;; Tab moves the focus; left and right move between the chips.
      (rary-panel-test--key "TAB")
      (should (eq rary-panel--focus 'model))
      (rary-panel-test--key "<right>")
      (should (equal (car calls) '(change ((agent . pi) (model . opus) (clear)))))
      (rary-panel-test--key "<left>")
      (should (equal (car calls) '(change ((agent . pi) (model . default) (clear)))))
      ;; Space turns the switch.
      (rary-panel-test--key "TAB")
      (should (eq rary-panel--focus 'clear))
      (rary-panel-test--key "SPC")
      (should (equal (car calls) '(change ((agent . pi) (model . default) (clear . t)))))
      ;; Tab goes round, back tab goes back.
      (rary-panel-test--key "TAB")
      (should (eq rary-panel--focus 'agent))
      (rary-panel-test--key "<backtab>")
      (should (eq rary-panel--focus 'clear))
      ;; RET presses the primary button from any item.
      (rary-panel-test--key "RET")
      (should (equal (car calls) '(send ((agent . pi) (model . default) (clear . t)))))
      (should-not (rary-panel))
      ;; The panel keys are off: the board keys are back.
      (should (eq (key-binding "n") #'rary-new-node))
      ;; Escape and C-g cancel; a one-letter hint presses its button.
      (dolist (k '("<escape>" "C-g" "l"))
        (rary-show-panel (rary-panel-test--spec :focus 'model) #'cb)
        (should (eq rary-panel--focus 'model))
        (rary-panel-test--key k)
        (should (eq (caar calls) (if (equal k "l") 'later 'cancel)))
        (should-not (rary-panel))))))

(ert-deftest rary-panel-test-wheel-and-scroll ()
  (skip-unless (fboundp 'rary-core-render))
  (rary-panel-test--with-board
    (rary-panel-test--log
      (rary-show-panel (list :title "Many"
                             :sections (list (list :items (list (list :type 'choice :key 'k :value 20
                                                                      :rows (cl-loop for i below 30 collect
                                                                                     (list :value i :title (format "Row %d" i))))))))
                       #'cb)
      ;; The selected row shows: the list scrolls to it.
      (should (= (alist-get 'k rary-panel--scroll) 9))
      (should (rary-panel-test--find "row" 0 20))
      (should-not (rary-panel-test--find "row" 0 8))
      ;; The wheel scrolls by one row.
      (let ((xy (rary-panel-test--find "row" 0 12)))
        (rary-panel-wheel (list 'wheel-up (rary-panel-test--posn xy)))
        (should (= (alist-get 'k rary-panel--scroll) 8))
        (rary-panel-wheel (list 'wheel-down (rary-panel-test--posn xy)))
        (rary-panel-wheel (list 'wheel-down (rary-panel-test--posn xy)))
        (should (= (alist-get 'k rary-panel--scroll) 10)))
      ;; Down at the last row shown scrolls the list.
      (dotimes (_ 2) (rary-panel-test--key "<down>"))
      (should (equal (car calls) '(change ((k . 22)))))
      (dotimes (_ 10) (rary-panel-test--key "<down>"))
      (should (= (alist-get 'k rary-panel--scroll) 18))
      (should (equal (car calls) '(change ((k . 29))))))))

;; A tall panel: a choice list of 20 rows, then 30 switches.
(defun rary-panel-test--tall-spec (&rest plist)
  "Return a panel with a long choice list and 30 switches, with PLIST keys."
  (let ((spec (list :title "Many switches"
                    :sections
                    (list (list :label "List"
                                :items (list (list :type 'choice :key 'k :value 0
                                                   :rows (cl-loop for i below 20 collect
                                                                  (list :value i :title (format "Row %d" i))))))
                          (list :label "Switches"
                                :items (cl-loop for i below 30 collect
                                                (list :type 'toggle :key (intern (format "t%d" i))
                                                      :label (format "Switch %d" i)))))
                    :buttons (list (list :key 'cancel-button :label "Cancel")
                                   (list :key 'ok :label "OK" :hint "RET" :primary t)))))
    (while plist
      (setq spec (plist-put spec (pop plist) (pop plist))))
    spec))

(ert-deftest rary-panel-test-tall-panel-scrolls ()
  (skip-unless (fboundp 'rary-core-render))
  (rary-panel-test--with-board
    (rary-panel-test--log
      (let ((rary-panel-test--height 500))
        (rary-panel-test--draw)
        (rary-show-panel (rary-panel-test--tall-spec) #'cb)
        (pcase-let ((`(,view ,max . ,_) (rary-panel--body)))
          ;; The panel fits in the canvas less 24 pixels at the top and the bottom.
          (should (> max 1000))
          (should (< view 400))
          (rary-panel-test--draw)
          (should (equal (rary-panel--spot 450 20) '("outside" 0 0)))
          (should (equal (car (rary-panel--spot 450 30)) ""))
          ;; The buttons are in the canvas and take the clicks.
          (let ((ok (rary-panel-test--find "button" 1 0)))
            (should (and ok (< (cdr ok) 476)))
            (should (equal (rary-hit (car ok) (cdr ok)) '(panel button ok))))
          ;; The last switches are out of view.
          (should-not (rary-panel-test--find "toggle" 30 0))
          ;; The wheel on the body scrolls it by 80 pixels a notch, the touchpad by its delta.
          ;; The left padding of the body, next to the choice list.
          (let* ((xy (let ((r (rary-panel-test--find "row" 0 3))) (cons (- (car r) 12) (cdr r))))
                 (ev (lambda (type &optional delta)
                       (list type (rary-panel-test--posn xy) 1 nil delta))))
            (should (equal (rary-panel--spot (car xy) (cdr xy)) '("" 0 0)))
            (rary-panel-wheel (funcall ev 'wheel-down))
            (should (= rary-panel--top 80.0))
            (rary-panel-wheel (funcall ev 'wheel-down))
            (rary-panel-wheel (funcall ev 'wheel-up))
            (should (= rary-panel--top 80.0))
            (cl-letf (((symbol-function 'rary--touchpad-p) #'always))
              (rary-panel-wheel (funcall ev 'wheel-down '(0 . 17.0))))
            (should (= rary-panel--top 97.0))
            ;; The bar shows, then fades after a pause.
            (should (= rary-panel--bar 1.0))
            (should (timerp rary-panel--bar-timer))
            (rary-panel--hide-bar (current-buffer))
            (should (= rary-panel--bar 0.0))
            ;; Wheel up past the top stops at 0.
            (dotimes (_ 5) (rary-panel-wheel (funcall ev 'wheel-up)))
            (should (= rary-panel--top 0.0)))
          ;; On the choice list, the wheel scrolls the list while it can, then the body.
          (let ((xy (rary-panel-test--find "row" 0 3)))
            (dotimes (_ 8)
              (rary-panel-wheel (list 'wheel-down (rary-panel-test--posn xy))))
            (should (= (alist-get 'k rary-panel--scroll) 8))
            (should (= rary-panel--top 0.0))
            (rary-panel-wheel (list 'wheel-down (rary-panel-test--posn xy)))
            (should (= rary-panel--top 80.0))
            (rary-panel-wheel (list 'wheel-up (rary-panel-test--posn xy)))
            (should (= (alist-get 'k rary-panel--scroll) 7)))
          ;; Back tab goes to the last switch: the body scrolls to its end.
          (rary-panel-test--key "<backtab>")
          (should (eq rary-panel--focus 't29))
          (should (= rary-panel--top max))
          (should (rary-panel-test--find "toggle" 30 0))
          ;; Tab goes round to the list: the body scrolls to the top.
          (rary-panel-test--key "TAB")
          (should (eq rary-panel--focus 'k))
          (should (= rary-panel--top 0.0))
          ;; Tab down the switches: each focused switch shows in full.
          (dotimes (i 12)
            (rary-panel-test--key "TAB")
            (pcase-let ((`(,view ,_ ,y0 ,y1) (rary-panel--body)))
              (should (eq rary-panel--focus (intern (format "t%d" i))))
              (should (and (>= y0 rary-panel--top) (<= y1 (+ rary-panel--top view))))))
          (should (> rary-panel--top 0))
          ;; An update keeps the scroll and the focus.
          (let ((top rary-panel--top))
            (rary-panel-update (rary-panel-test--tall-spec :title "Many switches, new"))
            (should (= rary-panel--top top))
            (should (eq rary-panel--focus 't11)))
          ;; SPC, RET and Esc still work.
          (rary-panel-test--key "SPC")
          (should (eq (alist-get 't11 (cadr (car calls))) t))
          (rary-panel-test--key "RET")
          (should (eq (caar calls) 'ok))
          (should-not (rary-panel))
          (should (= rary-panel--top 0.0))
          (rary-show-panel (rary-panel-test--tall-spec :focus 't20) #'cb)
          ;; A first focus out of view: the body opens on it.
          (should (> rary-panel--top 0))
          (rary-panel-test--key "<escape>")
          (should (eq (caar calls) 'cancel))
          (should-not (rary-panel)))))))

(ert-deftest rary-panel-test-update-keeps-focus ()
  (rary-panel-test--with-board
    (rary-panel-test--log
      (rary-show-panel (rary-panel-test--spec) #'cb)
      (rary-panel-next-item)
      (rary-panel-right)
      (setq calls nil)
      (should (eq rary-panel--focus 'model))
      (should (equal (rary-panel-values) '((agent . claude) (model . opus) (clear))))
      ;; A new preview: the focus and the values without a :value stay.
      (let ((spec (rary-panel-test--spec)))
        (setf (plist-get (nth 1 (plist-get (nth 2 (plist-get spec :sections)) :items)) :text) "New preview")
        (cl-remf (nth 0 (plist-get (nth 1 (plist-get spec :sections)) :items)) :value)
        (rary-panel-update spec))
      (should (eq rary-panel--focus 'model))
      (should (equal (rary-panel-values) '((agent . claude) (model . opus) (clear))))
      ;; A :value wins.
      (rary-panel-update (rary-panel-test--spec))
      (should (equal (rary-panel-values) '((agent . claude) (model . default) (clear))))
      (should (eq rary-panel--focus 'model))
      ;; The focused item goes: the focus goes to the first item.
      (rary-panel-update (rary-panel-test--spec :sections (list (nth 0 (plist-get (rary-panel-test--spec) :sections)))))
      (should (eq rary-panel--focus 'agent))
      ;; An update is not a change: no call.
      (should-not calls))))

(ert-deftest rary-panel-test-hover ()
  (skip-unless (fboundp 'rary-core-render))
  (rary-panel-test--with-board
    (rary-panel-test--log
      (rary-show-panel (rary-panel-test--spec) #'cb)
      (let ((xy (rary-panel-test--find "row" 0 1))
            (sent nil)
            (real (symbol-function 'rary-core-set-panel-hover)))
        (cl-letf (((symbol-function 'rary-core-set-panel-hover)
                   (lambda (b v) (push v sent) (funcall real b v))))
          (rary-panel--hover-fn nil (car xy) (cdr xy))
          (rary-panel--hover-fn nil (car xy) (1+ (cdr xy)))
          (rary-panel--hover-fn nil 230 300)
          (rary-panel--hover-fn nil nil nil))
        ;; One module call for each change only; the body has no hover look.
        (should (equal (nreverse sent) '(["row" 0 1] nil)))
        (should (eq (rary--pointer-at 230 300) 'arrow))
        (should (eq (rary--pointer-at (car xy) (cdr xy)) 'hand))))))

(ert-deftest rary-panel-test-board-title ()
  (skip-unless (and (fboundp 'rary-core-render) (fboundp 'rary-test--drag)))
  (rary-panel-test--with-board
    ;; The drag of `rary-mouse-down' needs the board in the selected window.
    (switch-to-buffer (current-buffer))
    (progn
      (should (eq (rary-set-board-title "Week board" "12 cards") t))
      (should-not (rary-set-board-title "Week board" nil "/no/icon.svg"))
      (should-error (rary-set-board-title 'x))
      (should-error (rary-set-board-title "A" 3))
      (rary-set-board-title "Week board" "12 cards")
      (rary-panel-test--draw)
      (should (equal (rary-hit 20 20) '(title)))
      ;; The hover look is sent once for each change.
      (let ((sent nil) (real (symbol-function 'rary-core-set-board-title)))
        (cl-letf (((symbol-function 'rary-core-set-board-title)
                   (lambda (b v) (push v sent) (funcall real b v))))
          (rary-panel--hover-fn '(title) 20 20)
          (rary-panel--hover-fn '(title) 22 20)
          (rary-panel--hover-fn nil 400 400))
        (should (equal (mapcar (lambda (v) (aref v 3)) (nreverse sent)) '(t nil))))
      ;; A click runs the hook with the press event.
      (let (events)
        (add-hook 'rary-board-title-functions (lambda (ev) (push ev events)) nil t)
        (cl-letf (((symbol-function 'rary-redraw) #'ignore))
          (rary-test--drag '((20 . 20) (20 . 20))))
        (should (= (length events) 1))
        (should (eq (car (car events)) 'down-mouse-1)))
      (rary-set-board-title nil)
      (rary-panel-test--draw)
      (should-not (rary-hit 20 20)))))

(ert-deftest rary-panel-test-empty-hint ()
  (rary-panel-test--with-board
    (let ((sent nil) (real (symbol-function 'rary-core-set-empty-hint)))
      (cl-letf (((symbol-function 'rary-core-set-empty-hint)
                 (lambda (b v) (push v sent) (funcall real b v))))
        (should-error (rary-set-empty-hint "A" nil '(("n" . 1))))
        (rary-set-empty-hint "An empty board" "Add a card." '(("n" . "New card")))
        ;; The board has no node: the hint shows.
        (should (= rary-panel--hint-alpha 1.0))
        (should (equal (car sent) ["An empty board" "Add a card." [["n" "New card"]] 1.0]))
        ;; A node: the hint goes at the next draw.
        (rary-add-node :id "a")
        (rary-redraw)
        (should (= rary-panel--hint-alpha 0.0))
        (should-not (car sent))
        ;; No draw sends it again while nothing changes.
        (let ((n (length sent)))
          (rary-redraw)
          (should (= (length sent) n)))
        (rary-delete-node "a")
        (rary-redraw)
        (should (= rary-panel--hint-alpha 1.0))
        (rary-set-empty-hint nil nil nil)
        (should-not (car sent))))))

;;; Field

(defun rary-panel-test--field-spec (&rest plist)
  "Return a panel with a name field, a model field and a send button.
The keys of PLIST go in the name field."
  (list :title "Agent"
        :sections (list (list :items (list (append plist
                                                   (list :type 'field :key 'name :label "Name"
                                                         :value "ab" :placeholder "A name"))
                                           (list :type 'toggle :key 'clear :label "Clear")
                                           (list :type 'field :key 'model :label "Model"
                                                 :completions '("opus" "sonnet") :submit t))))
        :buttons (list (list :key 'send :label "Send" :primary t))))

(defmacro rary-panel-test--keys (keys &rest body)
  "Run BODY with KEYS (a `kbd' string) as the next input events."
  (declare (indent 1))
  `(ert-simulate-keys (kbd ,keys) ,@body))

(ert-deftest rary-panel-test-field-spec ()
  (rary-panel-test--with-board
    (rary-panel-test--log
      (should (rary-show-panel (rary-panel-test--field-spec) #'cb))
      (should (equal (rary-panel-values) '((name . "ab") (clear) (model . ""))))
      (dolist (bad '((:value 3) (:label x) (:prompt 1) (:placeholder 1) (:detail 2) (:error 3) (:history "h")
                     (:completions ("a" 1)) (:completions "a") (:submit 1) (:color 1)
                     (:value "a" . "b")))
        (should-error (rary-show-panel (apply #'rary-panel-test--field-spec bad) #'cb))
        (should-error (rary-panel-update (apply #'rary-panel-test--field-spec bad))))
      (should-error (rary-show-panel '(:title "A" :sections ((:items ((:type field :value "a"))))) #'cb))
      (should-error (rary-show-panel '(:title "A" :sections ((:items ((:type field :key a :value "a")
                                                                    (:type field :key a :value "b")))))
                                     #'cb))
      ;; The module vector of a field: no caret out of an edit, the error last.
      (let ((sent nil)
            (real (symbol-function 'rary-core-set-panel)))
        (cl-letf (((symbol-function 'rary-core-set-panel)
                   (lambda (b v) (push v sent) (funcall real b v))))
          (rary-show-panel (rary-panel-test--field-spec :detail "Shown below") #'cb)
          (rary-panel-update (rary-panel-test--field-spec :detail "Shown below" :error "Bad name")))
        (should (equal (aref (aref (aref (aref (cadr sent) 5) 0) 1) 0)
                       ["field" "Name" "ab" "A name" "Shown below" nil ""]))
        (should (equal (aref (aref (aref (aref (car sent) 5) 0) 1) 0)
                       ["field" "Name" "ab" "A name" "Shown below" nil "Bad name"])))
      ;; An update keeps a field value without :value, and takes a new :value.
      (rary-panel-update '(:title "A" :sections ((:items ((:type field :key name))))))
      (should (equal (rary-panel-values) '((name . "ab"))))
      (rary-panel-update '(:title "A" :sections ((:items ((:type field :key name :value nil))))))
      (should (equal (rary-panel-values) '((name . ""))))
      (should-not calls))))

(ert-deftest rary-panel-test-field-edit ()
  (rary-panel-test--with-board
    (rary-panel-test--log
      (rary-show-panel (rary-panel-test--field-spec) #'cb)
      (should (eq rary-panel--focus 'name))
      ;; RET starts the edit; each key changes the value; RET commits.
      (let ((carets nil)
            (real (symbol-function 'rary-core-set-panel)))
        (cl-letf (((symbol-function 'rary-core-set-panel)
                   (lambda (b v) (push (aref (aref (aref (aref v 5) 0) 1) 0) carets) (funcall real b v))))
          (rary-panel-test--keys "c d C-b RET"
            (rary-panel-test--key "RET")))
        ;; The panel showed the text and the caret at each command, and no caret after.
        (should (equal (mapcar (lambda (v) (list (aref v 2) (aref v 5))) (reverse carets))
                       '(("ab" 2) ("abc" 3) ("abcd" 4) ("abcd" 3) ("abcd" nil)))))
      (should (equal (mapcar #'car calls) '(change change)))
      (should (equal (cadr (car calls)) '((name . "abcd") (clear) (model . ""))))
      (should (equal (rary-panel-values) '((name . "abcd") (clear) (model . ""))))
      (should (rary-panel))
      (should-not rary-panel--edit)
      ;; A printing character starts the edit with it after the value.
      (setq calls nil)
      (rary-panel-test--keys "RET" (rary-panel-test--key "x"))
      (should (equal (alist-get 'name (rary-panel-values)) "abcdx"))
      (should (equal (mapcar #'car calls) '(change)))
      ;; C-g and escape cancel: the old value comes back with a `change' call.
      (dolist (k '("C-g" "<escape>"))
        (setq calls nil)
        (rary-panel-test--keys (concat "y z " k) (rary-panel-test--key "RET"))
        (should (equal (alist-get 'name (rary-panel-values)) "abcdx"))
        (should (equal (mapcar (lambda (c) (alist-get 'name (cadr c))) calls) '("abcdx" "abcdxyz" "abcdxy")))
        (should (rary-panel)))
      ;; TAB commits and moves the focus; S-TAB moves it back.
      (rary-panel-test--keys "1 TAB" (rary-panel-test--key "RET"))
      (should (equal (alist-get 'name (rary-panel-values)) "abcdx1"))
      (should (eq rary-panel--focus 'clear))
      (rary-panel-test--key "<backtab>")
      (rary-panel-test--keys "2 <backtab>" (rary-panel-test--key "RET"))
      (should (equal (alist-get 'name (rary-panel-values)) "abcdx12"))
      (should (eq rary-panel--focus 'model))
      ;; With completions, TAB completes in the minibuffer.  :submit: RET
      ;; in the minibuffer also presses the primary button.
      (setq calls nil)
      (rary-panel-test--keys "s o TAB RET" (rary-panel-test--key "RET"))
      (should (equal (car calls) '(send ((name . "abcdx12") (clear) (model . "sonnet")))))
      (should-not (rary-panel)))))

(ert-deftest rary-panel-test-field-public-edit ()
  (rary-panel-test--with-board
    (rary-panel-test--log
      ;; No panel, or no field KEY: an error.
      (should-error (rary-panel-edit 'name))
      (rary-show-panel (rary-panel-test--field-spec) #'cb)
      (should-error (rary-panel-edit 'clear))
      (should-error (rary-panel-edit 'nothing))
      (should (eq rary-panel--focus 'name))
      ;; The edit of the model field: the focus moves to it, the panel shows the
      ;; text and the caret during the edit, and RET commits (:submit sends).
      (let ((seen nil))
        (rary-panel-test--keys "o p u s RET"
          (cl-letf (((symbol-function 'rary-panel--reveal)
                     (let ((real (symbol-function 'rary-panel--reveal)))
                       (lambda (&rest args) (push rary-panel--focus seen) (apply real args)))))
            (rary-panel-edit 'model)))
        (should (equal seen '(model))))
      (should (equal (car calls) '(send ((name . "ab") (clear) (model . "opus")))))
      (should-not rary-panel--edit))))

;; The minibuffer prompt is :prompt, else :label, else the key.
(ert-deftest rary-panel-test-button-stay ()
  ;; A button with :stay calls the callback and keeps the panel, with no
  ;; fade: the callback empties the field for the next input.  :submit
  ;; presses it too.  Another button still closes the panel.
  (rary-panel-test--with-board
    (let ((calls nil)
          (spec (lambda (text)
                  `(:title "Sections"
                    :sections ((:items ((:type field :key title :value ,text :submit t))))
                    :buttons ((:key done :label "Done")
                              (:key add :label "Add" :primary t :stay t))))))
      (rary-show-panel (funcall spec "")
                       (lambda (action values)
                         (push (list action (alist-get 'title values)) calls)
                         (when (eq action 'add)
                           (rary-panel-update (funcall spec "")))))
      (rary-panel-test--keys "A RET" (rary-panel-test--key "RET"))
      (should (equal (car calls) '(add "A")))
      (should (rary-panel))
      (should (= 1.0 rary-panel--alpha))
      (should (equal (alist-get 'title (rary-panel-values)) ""))
      (should (eq rary-panel--focus 'title))
      (rary-panel-test--keys "B RET" (rary-panel-test--key "RET"))
      (should (equal (car calls) '(add "B")))
      (should (rary-panel))
      (rary-panel--press 'done)
      (should (equal (car calls) '(done "")))
      (should-not (rary-panel))
      (should-error (rary-show-panel '(:title "A" :buttons ((:key b :label "B" :stay 1))) #'ignore)))))

(ert-deftest rary-panel-test-field-prompt ()
  (rary-panel-test--with-board
    (rary-panel-test--log
      (dolist (case '(((:prompt "Custom model" :label "Model") . "Custom model: ")
                      ((:label "Model") . "Model: ")
                      (nil . "model: ")))
        (let (prompt)
          (rary-show-panel `(:title "A" :sections ((:items ((:type field :key model ,@(car case))))))
                           #'cb)
          (cl-letf (((symbol-function 'read-from-minibuffer)
                     (lambda (p &rest _) (setq prompt p) "x")))
            (rary-panel-edit 'model))
          (should (equal prompt (cdr case))))))))

(ert-deftest rary-panel-test-field-update-and-close ()
  (rary-panel-test--with-board
    ;; The callback filters a list as the user types: an update during
    ;; the edit keeps the edit and the text typed.
    (let* ((spec (rary-panel-test--field-spec))
           (calls nil)
           (cb (lambda (action values)
                 (push (list action values) calls)
                 (when (eq action 'change)
                   (rary-panel-update
                    (rary-panel-test--field-spec
                     :detail (format "%d matches" (length (alist-get 'name values)))))))))
      (rary-show-panel spec cb)
      (rary-panel-test--keys "1 2 RET" (rary-panel-test--key "RET"))
      (should (equal (alist-get 'name (rary-panel-values)) "ab12"))
      (should (equal (plist-get (car (plist-get (car (plist-get (rary-panel) :sections)) :items)) :detail)
                     "4 matches"))
      ;; An update that removes the field ends the edit: the next key ends the read.
      (setq cb (lambda (action _)
                 (push action calls)
                 (when (eq action 'change)
                   (rary-panel-update (list :title "No field" :sections nil)))))
      (rary-show-panel spec cb)
      (setq calls nil)
      (rary-panel-test--keys "z RET" (rary-panel-test--key "RET")
        (should-not rary-panel--edit)
        (should-not (active-minibuffer-window))
        ;; The read ended after the first key: RET stays for the board.
        (should (equal (car unread-command-events) ?\r)))
      (should (equal calls '(change)))
      ;; A panel that closes during an edit ends it.
      (setq cb (lambda (action _)
                 (push action calls)
                 (when (eq action 'change)
                   (rary-hide-panel))))
      (rary-show-panel spec cb)
      (setq calls nil)
      (rary-panel-test--keys "z RET" (rary-panel-test--key "RET"))
      (should (equal calls '(change)))
      (should-not (rary-panel))
      (should-not rary-panel--edit))))

;; A chip :color goes to the module as #xRRGGBB; a swatch (label "") can be clicked.
(ert-deftest rary-panel-test-chip-color ()
  (rary-panel-test--with-board
    (rary-panel-test--log
      (dolist (bad '("no-such-color" 3))
        (should-error (rary-show-panel `(:title "A" :sections ((:items ((:type chips :key c :options ((:value a :label "A" :color ,bad)))))))
                                       #'cb)))
      (let ((sent nil)
            (real (symbol-function 'rary-core-set-panel))
            (spec '(:title "Color" :sections ((:items ((:type chips :key c :value nil
                                                        :options ((:value rose :label "" :color "#e11d48")
                                                                  (:value teal :label "Teal" :color "#0d9488")
                                                                  (:value none :label "None")))))))))
        (cl-letf (((symbol-function 'rary-core-set-panel)
                   (lambda (b v) (push v sent) (funcall real b v))))
          (should (rary-show-panel spec #'cb)))
        (should (equal (aref (aref (aref (car sent) 5) 0) 1)
                       [["chips" [["" nil #xe11d48 nil nil nil] ["Teal" nil #x0d9488 nil nil nil] ["None" nil nil nil nil nil]] nil]]))
        (when (fboundp 'rary-core-render)
          (let ((xy (rary-panel-test--find "chip" 0 0)))
            (should xy)
            (rary-panel-test--click xy)
            (should (eq (alist-get 'c (rary-panel-values)) 'rose))
            (should (equal (car calls) '(change ((c . rose)))))))))))

;; Columns, a preview item, tiles (chips with :node), icon chips and a
;; :bind: a key that presses a panel button or an item button.
(ert-deftest rary-panel-test-bind ()
  (rary-panel-test--with-board
    (let* ((calls nil)
           (cb (lambda (action _values) (push action calls)))
           (spec '(:title "B"
                   :sections ((:items ((:type buttons :buttons ((:key up :label "Up" :bind "M-<up>")
                                                                 (:key down :label "Down" :bind "M-<down>"
                                                                  :disabled t))))))
                   :buttons ((:key go :label "Go" :bind "C-c C-c")))))
      (should-error (rary-show-panel '(:title "B" :sections nil :buttons ((:key go :label "Go" :bind "M-<<"))) cb))
      (should-error (rary-show-panel '(:title "B" :sections ((:items ((:type buttons :buttons ((:key u :label "U" :bind 3))))))) cb))
      (rary-show-panel spec cb)
      (let ((map (alist-get 'rary-panel--mode minor-mode-overriding-map-alist)))
        (call-interactively (keymap-lookup map "M-<up>"))
        (should (equal calls '(up)))
        ;; A disabled button does not act; the panel stays.
        (call-interactively (keymap-lookup map "M-<down>"))
        (should (equal calls '(up)))
        (should rary-panel--spec)
        ;; An update binds the keys of the new spec.
        (rary-panel-update (plist-put (copy-sequence spec) :buttons '((:key ok :label "OK" :bind "C-c C-o"))))
        (setq map (alist-get 'rary-panel--mode minor-mode-overriding-map-alist))
        (call-interactively (keymap-lookup map "C-c C-o")))
      (should (equal calls '(ok up)))
      (should-not rary-panel--spec))))

;; buttons item: the checks, the module vector, a click and a key.
(ert-deftest rary-panel-test-preview-tiles-buttons ()
  (rary-panel-test--with-board
    (rary-panel-test--log
      (let* ((icon (expand-file-name "icons/marks/check.svg" rary--directory))
             (spec `(:title "Tag" :columns (200 300)
                     :sections ((:label "Preview" :column 1
                                 :items ((:type preview :node (:title "Card" :text "Body" :style (:outline rail))
                                          :height 150)
                                         (:type buttons :buttons ((:key up :label "Move up" :hint "u")
                                                                  (:key down :label "Move down" :disabled t)))))
                                (:label "Outline" :column 2
                                 :items ((:type chips :key outline :value none
                                          :options ((:value none :label "None" :node (:w 120 :h 76))
                                                    (:value rail :label "Rail" :node (:style (:outline rail)))
                                                    (:value rose :label "Rose" :node (:theme dark :background #xf8f2f2 :pattern grid))
                                                    (:value plain :label "Plain" :node (:background nil))))
                                         (:type chips :key icon :options ((:value check :label "" :icon ,icon))))))))
             (sent nil)
             (real (symbol-function 'rary-core-set-panel)))
        ;; The checks.
        (dolist (bad (append
                      '((:title "A" :columns (10) :sections nil)
                        (:title "A" :columns (100) :sections ((:column 2 :items nil)))
                        (:title "A" :sections ((:column 2 :items nil))))
                      (mapcar (lambda (item) `(:title "A" :sections ((:items (,item)))))
                              '((:type preview)
                                (:type preview :node (:w 0))
                                (:type preview :node (:bad 1))
                                (:type preview :node (:title "x") :height 5)
                                (:type buttons :buttons nil)
                                (:type buttons :buttons ((:key cancel :label "x")))
                                (:type chips :key c :options ((:value a :label "A" :icon 3)))
                                (:type chips :key c :options ((:value a :label "A" :node (:style (:outline bad)))))
                                (:type preview :node (:theme blue))
                                (:type preview :node (:theme [1 2]))
                                (:type preview :node (:background "red"))
                                (:type preview :node (:pattern stripes))))))
          (should-error (rary-show-panel bad #'cb)))
        ;; The module vector: the sample is [NODE STYLE THEME PATTERN], the section has its
        ;; column, the panel its columns.
        (cl-letf (((symbol-function 'rary-core-set-panel)
                   (lambda (b v) (push v sent) (funcall real b v))))
          (should (rary-show-panel spec #'cb)))
        (let* ((v (car sent))
               (sec1 (aref (aref v 5) 0))
               (sec2 (aref (aref v 5) 1))
               (preview (aref (aref sec1 1) 0))
               (tiles (aref (aref sec2 1) 0)))
          (should (equal (aref v 9) [200.0 300.0]))
          (should (equal (aref sec1 2) 0))
          (should (equal (aref sec2 2) 1))
          (should (equal (aref preview 0) "preview"))
          (should (equal (aref preview 2) 150.0))
          (should (equal (aref (aref (aref preview 1) 0) 5) "Card"))
          (should (equal (aref (aref (aref preview 1) 1) 1) "rail"))
          (should (equal (aref (aref (aref sec1 1) 1) 1)
                         [["Move up" "u" nil nil] ["Move down" "" nil t]]))
          ;; A tile node has the default size 200 x 120, or its own.
          (should (equal (aref (aref (aref (aref (aref tiles 1) 0) 4) 0) 3) 120))
          (should (equal (aref (aref (aref (aref (aref tiles 1) 1) 4) 0) 3) 200))
          ;; A sample without a look of its own: nil theme and pattern (those of the board).
          (should (equal (seq-subseq (aref preview 1) 2) [nil nil]))
          ;; A tile with a look: the dark palette with the dark tone of the tint Rose.
          (let ((rose (aref (aref (aref tiles 1) 2) 4))
                (plain (aref (aref (aref tiles 1) 3) 4)))
            (should (equal (aref rose 2) (let ((v (copy-sequence rary--dark-theme)))
                                           (aset v 0 #x1f1a1b)
                                           (aset v 7 (aref (rary--look-palette) 7))
                                           v)))
            (should (equal (aref rose 3) "grid"))
            ;; :background nil is the background of the palette of the board.
            (should (equal (aref plain 2) (rary--look-palette)))
            (should-not (aref plain 3)))
          (should (equal (aref (aref (aref (aref sec2 1) 1) 1) 0) (vector "" nil nil icon nil nil))))
        ;; The key of a button of a buttons item: the panel stays.
        (rary-panel-test--key "u")
        (should (equal (car calls) '(up ((outline . none) (icon)))))
        (should (rary-panel))
        (when (fboundp 'rary-core-render)
          ;; A click on the button acts and the panel stays; the disabled button
          ;; has no hit; a click on a tile selects it.
          (let ((xy (rary-panel-test--find "action" 1 0)))
            (should xy)
            (should (equal (rary-hit (car xy) (cdr xy)) '(panel action up)))
            (setq calls nil)
            (rary-panel-test--click xy)
            (should (equal (car calls) '(up ((outline . none) (icon)))))
            (should (rary-panel)))
          (should-not (rary-panel-test--find "action" 1 1))
          (rary-panel-test--click (rary-panel-test--find "chip" 2 1))
          (should (eq (alist-get 'outline (rary-panel-values)) 'rail)))))))

;; :image of an option (a tile) and of a row (a thumbnail): the checks, the
;; module vector, and a file that cannot be read (no error, the return is nil).
(ert-deftest rary-panel-test-image ()
  (rary-panel-test--with-board
    (rary-panel-test--log
      (let* ((svg (expand-file-name "examples/assets/tree.svg" rary--directory))
             (item (lambda (image)
                     `(:title "A" :sections ((:items ((:type chips :key c :options ((:value a :label "A" :image ,image)))
                                                      (:type choice :key r :rows ((:value a :title "A" :image ,image))))))))))
        (dolist (bad (list 3 "tree.svg" "/tmp/tree.txt" "/tmp/tree"))
          (should-error (rary-show-panel `(:title "A" :sections ((:items ((:type chips :key c :options ((:value a :label "A" :image ,bad)))))))
                                         #'cb))
          (should-error (rary-show-panel `(:title "A" :sections ((:items ((:type choice :key c :rows ((:value a :title "A" :image ,bad)))))))
                                         #'cb)))
        (should (string-match-p "absolute file name"
                                (cadr (should-error (rary-show-panel (funcall item "tree.svg") #'cb)))))
        (should-error (rary-show-panel `(:title "A" :sections ((:items ((:type chips :key c :options ((:value a :label "A" :image ,svg :node (:title "x")))))))) #'cb))
        (let ((sent nil)
              (real (symbol-function 'rary-core-set-panel)))
          (cl-letf (((symbol-function 'rary-core-set-panel)
                     (lambda (b v) (push v sent) (funcall real b v))))
            (should (eq (rary-show-panel (funcall item svg) #'cb) t))
            (let ((items (aref (aref (aref (car sent) 5) 0) 1)))
              (should (equal (aref (aref (aref items 0) 1) 0) (vector "A" nil nil nil nil svg)))
              (should (equal (aref (aref (aref items 1) 1) 0) (vector "A" "" nil "" nil nil svg))))
            ;; A missing file: an empty box, no error, and the return is nil.
            (should-not (rary-show-panel (funcall item "/nonexistent/tree.PNG") #'cb))
            (should (rary-panel))))
        ;; The :image of a panel and of a toast: in the ICON place, with COLORS t; it wins
        ;; over :icon.
        (let ((icon (expand-file-name "icons/marks/check.svg" rary--directory))
              (sent nil)
              (real (symbol-function 'rary-core-set-panel))
              (real-toast (symbol-function 'rary-core-set-toast)))
          (dolist (bad (list 3 "tree.svg" "/tmp/tree.txt"))
            (should-error (rary-show-panel `(:title "A" :image ,bad :sections nil) #'cb))
            (should-error (rary-show-toast "A" :image bad)))
          (cl-letf (((symbol-function 'rary-core-set-panel)
                     (lambda (b v) (push v sent) (funcall real b v)))
                    ((symbol-function 'rary-core-set-toast)
                     (lambda (b v) (push v sent) (funcall real-toast b v))))
            (should (rary-show-panel `(:title "A" :icon ,icon :image ,svg :sections nil) #'cb))
            (should (equal (aref (car sent) 2) svg))
            (should (eq (aref (car sent) 10) t))
            (should (rary-show-panel `(:title "A" :icon ,icon :sections nil) #'cb))
            (should (equal (aref (car sent) 2) icon))
            (should-not (aref (car sent) 10))
            ;; A missing file: no icon, no error.
            (should-not (rary-show-panel '(:title "A" :image "/nonexistent/sun.svg" :sections nil) #'cb))
            (should (eq (rary-show-toast "Rain" :icon icon :image svg) t))
            (should (equal (car sent) (vector "Rain" svg nil nil t)))
            (should (eq (rary-show-toast "Rain" :image "/nonexistent/sun.svg") t))
            (rary-hide-toast)))))))

;; A field with :list is the search field of a choice list: the arrows
;; select its rows during the edit, RET with :submit presses the primary
;; button, and escape closes the panel.
(ert-deftest rary-panel-test-field-list ()
  (rary-panel-test--with-board
    (rary-panel-test--log
      (let ((spec '(:title "Go" :focus q
                    :sections ((:items ((:type field :key q :list hits :submit t)
                                        (:type choice :key hits :radio nil :value a
                                         :rows ((:value a :title "A") (:value b :title "B")
                                                (:value c :title "C"))))))
                    :buttons ((:key run :label "Run" :hint "RET" :primary t)))))
        (should-error (rary-show-panel '(:title "A" :sections ((:items ((:type field :key q :list "x")))))
                                       #'cb))
        (rary-show-panel spec #'cb)
        (rary-panel-test--keys "x <down> <down> <up> C-n RET" (rary-panel-test--key "RET"))
        (should (equal (car calls) '(run ((q . "x") (hits . c)))))
        (should-not (rary-panel))
        ;; Escape during the edit closes the panel: a cancel.
        (rary-show-panel spec #'cb)
        (setq calls nil)
        (rary-panel-test--keys "y <down> <escape>" (rary-panel-test--key "RET"))
        (should (equal (car calls) '(cancel ((q . "y") (hits . b)))))
        (should-not (rary-panel))
        (should-not rary-panel--edit)
        ;; Without the list, the arrows do nothing.
        (rary-show-panel '(:title "Go" :sections ((:items ((:type field :key q :list hits))))) #'cb)
        (setq calls nil)
        (rary-panel-test--keys "z <down> RET" (rary-panel-test--key "RET"))
        (should (equal (rary-panel-values) '((q . "z"))))))))

(ert-deftest rary-panel-test-field-click ()
  (skip-unless (fboundp 'rary-core-render))
  (rary-panel-test--with-board
    (rary-panel-test--log
      (switch-to-buffer (current-buffer))
      (rary-show-panel (rary-panel-test--field-spec) #'cb)
      (let* ((name (rary-panel-test--find "field" 0 0))
             (toggle (rary-panel-test--find "toggle" 1 0))
             (press (list 'down-mouse-1 (rary-panel-test--posn toggle)))
             (seen nil))
        (should (equal (rary-hit (car name) (cdr name)) '(panel field name)))
        ;; A click on the field starts its edit; a click on the panel
        ;; during the edit commits it and comes again after it.
        (define-key minibuffer-local-map (kbd "<f9>")
                    (lambda () (interactive) (rary-panel-click press)))
        (unwind-protect
            (rary-panel-test--keys "q <f9>"
              (rary-panel-test--click name)
              (setq seen (car unread-command-events)))
          (define-key minibuffer-local-map (kbd "<f9>") nil))
        (should (equal seen press))
        (should (equal (alist-get 'name (rary-panel-values)) "abq"))
        (should (eq rary-panel--focus 'name))
        (should-not rary-panel--edit)
        ;; The click acts after the edit: it turns the switch.
        (rary-panel-test--click toggle)
        (should (equal (car calls) '(change ((name . "abq") (clear . t) (model . "")))))))))

;;; Toast

(defun rary-panel-test--toast-at ()
  "Draw the board and return the pixel (X . Y) of the toast action, or nil."
  (rary-panel-test--draw)
  (let ((y (- rary-panel-test--height 24 20)))
    (cl-loop for x from 0 below 900 by 2
             when (equal (rary-hit x y) '(toast action)) return (cons (+ x 4) y))))

(ert-deftest rary-panel-test-toast ()
  (skip-unless (fboundp 'rary-core-render))
  (rary-panel-test--with-board
    (let ((undone 0)
          (sent nil)
          (real (symbol-function 'rary-core-set-toast)))
      (cl-letf (((symbol-function 'rary-core-set-toast)
                 (lambda (b v) (push v sent) (funcall real b v))))
        (should (eq (rary-show-toast "3 cards archived" :action "Undo" :hint "C-/"
                                     :callback (lambda () (setq undone (1+ undone))))
                    t)))
      (should (equal (car sent) ["3 cards archived" nil "Undo" "C-/" nil]))
      ;; At the bottom center, on top: the hit of its action and of the rest.
      (let ((xy (rary-panel-test--toast-at)))
        (should xy)
        (should (equal (rary-hit 450 (- 700 24 3)) '(toast nil)))
        (should (equal (rary-hit 450 (- 700 24 50)) nil))
        ;; A toast above a panel: a click on its action calls the callback
        ;; and hides the toast, the panel stays.
        (rary-show-panel (rary-panel-test--field-spec) #'ignore)
        (rary-panel-test--draw)
        (should (equal (rary-hit (car xy) (cdr xy)) '(toast action)))
        (rary-panel-test--click xy)
        (should (= undone 1))
        (should-not rary-toast--props)
        (should (rary-panel))
        (rary-hide-panel))
      ;; A new toast replaces the old one with no callback call.
      (rary-show-toast "One" :action "Undo" :callback (lambda () (setq undone 10)))
      (rary-show-toast "Two" :timeout nil)
      (should (equal (plist-get rary-toast--props :text) "Two"))
      (should-not rary-toast--timer)
      (should-not (rary-panel-test--toast-at))
      (rary-hide-toast)
      (should-not rary-toast--props)
      (should (= undone 1))
      ;; Bad arguments.
      (should-error (rary-show-toast 3))
      (should-error (rary-show-toast "A" :timeout 0))
      (should-error (rary-show-toast "A" :timeout "6"))
      (should-error (rary-show-toast "A" :color 1))
      (should-error (rary-show-toast "A" :callback 3))
      (should-error (rary-show-toast "A" :action))
      (should-not rary-toast--props))))

(ert-deftest rary-panel-test-toast-click-on-board ()
  (skip-unless (and (fboundp 'rary-core-render) (fboundp 'rary-test--drag)))
  (rary-panel-test--with-board
    (switch-to-buffer (current-buffer))
    (let ((undone nil))
      (rary-show-toast "Archived" :action "Undo" :callback (lambda () (setq undone (current-buffer))))
      (let ((xy (rary-panel-test--toast-at)))
        (rary-test--drag (list xy xy))
        (should (eq undone (current-buffer)))
        (should-not rary-toast--props)))))

(ert-deftest rary-panel-test-toast-timeout ()
  (rary-panel-test--with-board
    (rary-show-toast "Saved" :timeout 0.2)
    (should rary-toast--props)
    (with-timeout (10 (ert-fail "The toast did not hide"))
      (while rary-toast--props
        (accept-process-output nil 0.05)))
    ;; The pointer on the toast stops the timer; when it leaves, the
    ;; toast stays 2 seconds more at least.
    (rary-show-toast "Saved" :timeout 0.5)
    (rary-toast--hover-fn '(toast nil) 0 0)
    (should-not rary-toast--timer)
    (should (<= 0.0 rary-toast--left 0.5))
    (rary-toast--hover-fn '(toast action) 0 0)
    (should (eq rary-toast--hover 'action))
    (rary-toast--hover-fn nil 0 0)
    (should (>= (- (timer-until rary-toast--timer (current-time))) 1.9))
    ;; A killed board stops the timer.
    (let ((timer rary-toast--timer))
      (kill-buffer (current-buffer))
      (should-not (memq timer timer-list)))))

;;; Calendar

(defun rary-panel-test--calendar (&rest plist)
  "Return a panel spec with a calendar item of the keys PLIST.
The panel also has a switch and a primary button."
  (list :title "Date"
        :sections (list (list :items (list (append (list :type 'calendar :key 'date) plist)
                                           (list :type 'toggle :key 'all :label "All day"))))
        :buttons '((:key ok :label "OK" :primary t))))

(defun rary-panel-test--calendar-vector ()
  "Return the module vector of the calendar item of the panel."
  (aref (aref (aref (aref (rary-panel--vector) 5) 0) 1) 0))

(ert-deftest rary-panel-test-calendar-spec ()
  (rary-panel-test--with-board
    (rary-panel-test--log
      ;; A bad value is an error with the name of the key, and changes nothing.
      (dolist (bad '((:value (2026 2 30)) (:value (2026 13 1)) (:value "2026-12-02") (:value (2026 12))
                     (:month (2026 0)) (:month (2026 1 1)) (:today (2026 12)) (:first-day 7)
                     (:day-names ("L")) (:month-names ("a" "b")) (:marks ((2026 12 32))) (:marks 3)
                     (:color 3)))
        (should-error (rary-show-panel (apply #'rary-panel-test--calendar bad) #'cb))
        (should-not (rary-panel)))
      (should (string-match-p "calendar :value"
                              (cadr (should-error (rary-show-panel (rary-panel-test--calendar :value '(2026 2 30))
                                                                   #'cb)))))
      (should (string-match-p "calendar :first-day"
                              (cadr (should-error (rary-show-panel (rary-panel-test--calendar :first-day 9) #'cb)))))
      ;; The defaults: Monday first, English names, the month of the value.
      (should (rary-show-panel (rary-panel-test--calendar :value '(2026 12 2) :today '(2026 12 25)
                                                          :marks '((2026 12 15)))
                               #'cb))
      (should (equal (rary-panel-values) '((date 2026 12 2) (date-month 2026 12) (all))))
      (should (eq rary-panel--focus 'date))
      (let* ((v (rary-panel-test--calendar-vector))
             (days (aref v 3)))
        (should (equal (aref v 1) "December 2026"))
        (should (equal (aref v 2) ["Mo" "Tu" "We" "Th" "Fr" "Sa" "Su"]))
        (should (= (length days) 42))
        ;; 1 December 2026 is a Tuesday: the grid starts on Monday 30 November.
        (should (equal (aref days 0) ["30" t nil nil nil]))
        (should (equal (aref days 1) ["1" nil nil nil nil]))
        (should (equal (aref days 2) ["2" nil t nil nil]))
        (should (equal (aref days 15) ["15" nil nil nil t]))
        (should (equal (aref days 25) ["25" nil nil t nil]))
        (should (equal (aref days 41) ["10" t nil nil nil])))
      ;; Sunday first, the names of the client, a month without a value.
      (rary-show-panel (rary-panel-test--calendar :month '(2027 2) :first-day 0
                                                  :day-names '("D" "L" "M" "M" "J" "V" "S")
                                                  :month-names '("Janvier" "Février" "Mars" "Avril" "Mai" "Juin" "Juillet"
                                                                 "Août" "Septembre" "Octobre" "Novembre" "Décembre"))
                       #'cb)
      (should (equal (rary-panel-values) '((date) (date-month 2027 2) (all))))
      (let ((v (rary-panel-test--calendar-vector)))
        (should (equal (aref v 1) "Février 2027"))
        (should (equal (aref v 2) ["D" "L" "M" "M" "J" "V" "S"]))
        ;; 1 February 2027 is a Monday.
        (should (equal (aref (aref v 3) 0) ["31" t nil nil nil]))
        (should (equal (aref (aref v 3) 1) ["1" nil nil nil nil])))
      (should-not calls))))

(ert-deftest rary-panel-test-calendar-keys ()
  (rary-panel-test--with-board
    (rary-panel-test--log
      (rary-show-panel (rary-panel-test--calendar :value '(2026 12 2) :today '(2026 12 25)) #'cb)
      (let ((date (lambda () (alist-get 'date (cadr (car calls))))))
        ;; The arrows move by a day and a week, and call back with `change'.
        (rary-panel-test--key "<right>")
        (should (equal (car calls) '(change ((date 2026 12 3) (date-month 2026 12) (all)))))
        (rary-panel-test--key "<down>")
        (should (equal (funcall date) '(2026 12 10)))
        (rary-panel-test--key "<up>")
        (rary-panel-test--key "<left>")
        (should (equal (funcall date) '(2026 12 2)))
        ;; The month that shows follows the value.
        (rary-panel-test--key "<left>")
        (rary-panel-test--key "<left>")
        (should (equal (funcall date) '(2026 11 30)))
        (should (equal (aref (rary-panel-test--calendar-vector) 1) "November 2026"))
        (rary-panel-test--key "<up>")
        (should (equal (funcall date) '(2026 11 23)))
        ;; PageUp and PageDown move by a month, at most to its last day.
        (rary-panel-test--key "<next>")
        (should (equal (funcall date) '(2026 12 23)))
        (rary-panel-test--key "<prior>")
        (rary-panel-test--key "<prior>")
        (should (equal (funcall date) '(2026 10 23)))
        (rary-panel-update (rary-panel-test--calendar :value '(2027 1 31) :today '(2026 12 25)))
        (rary-panel-test--key "<next>")
        (should (equal (funcall date) '(2027 2 28)))
        (should (equal (aref (rary-panel-test--calendar-vector) 1) "February 2027"))
        ;; Home goes to :today.
        (rary-panel-test--key "<home>")
        (should (equal (funcall date) '(2026 12 25)))
        ;; TAB goes to the next item: the arrows do not move the date there.
        (rary-panel-test--key "TAB")
        (should (eq rary-panel--focus 'all))
        (let ((n (length calls)))
          (rary-panel-test--key "<right>")
          (should (= (length calls) n)))
        (rary-panel-test--key "<backtab>")
        (should (eq rary-panel--focus 'date))
        ;; RET presses the primary button.
        (rary-panel-test--key "RET")
        (should (equal (car calls) '(ok ((date 2026 12 25) (date-month 2026 12) (all)))))
        (should-not (rary-panel))
        ;; Home without :today goes to today.
        (rary-show-panel (rary-panel-test--calendar :value '(2020 1 1)) #'cb)
        (rary-panel-test--key "<home>")
        (should (equal (funcall date) (rary-panel--today nil)))))))

(ert-deftest rary-panel-test-calendar-clicks ()
  (skip-unless (fboundp 'rary-core-render))
  (rary-panel-test--with-board
    (rary-panel-test--log
      (rary-show-panel (rary-panel-test--calendar :value '(2026 12 2)) #'cb)
      ;; A click on a day selects it and calls back with `change'.
      (let ((xy (rary-panel-test--find "day" 0 17)))
        (should (equal (rary-hit (car xy) (cdr xy)) '(panel calendar date (2026 12 17))))
        (rary-panel-test--click xy))
      (should (equal (car calls) '(change ((date 2026 12 17) (date-month 2026 12) (all)))))
      ;; The buttons of the header change the month, not the value.
      (let ((n (length calls))
            (xy (rary-panel-test--find "nav" 0 1)))
        (should (equal (rary-hit (car xy) (cdr xy)) '(panel calendar date next)))
        (rary-panel-test--click xy)
        (should (= (length calls) (1+ n)))
        (should (equal (car calls) '(month ((date 2026 12 17) (date-month 2027 1) (all)))))
        (should (equal (aref (rary-panel-test--calendar-vector) 1) "January 2027"))
        ;; An update without :month keeps the month that shows, with :month it shows that month.
        (rary-panel-update (rary-panel-test--calendar :value '(2026 12 18)))
        (should (equal (aref (rary-panel-test--calendar-vector) 1) "January 2027"))
        (should (equal (rary-panel-values) '((date 2026 12 18) (date-month 2027 1) (all))))
        (rary-panel-update (rary-panel-test--calendar :month '(2026 6)))
        (should (equal (aref (rary-panel-test--calendar-vector) 1) "June 2026"))
        (should (equal (rary-panel-values) '((date 2026 12 18) (date-month 2026 6) (all))))
        (rary-panel-test--click (rary-panel-test--find "nav" 0 0))
        (should (equal (aref (rary-panel-test--calendar-vector) 1) "May 2026"))
        (should (= (length calls) (+ 2 n))))
      ;; A click on a day out of the month shows its month.
      (rary-panel-test--click (rary-panel-test--find "day" 0 0))
      (should (equal (seq-take calls 2) '((month ((date 2026 4 27) (date-month 2026 4) (all)))
                                          (change ((date 2026 4 27) (date-month 2026 4) (all))))))
      (should (equal (aref (rary-panel-test--calendar-vector) 1) "April 2026"))
      ;; A double click selects the day and presses the primary button.
      (let ((xy (rary-panel-test--find "day" 0 10)))
        (rary-panel-test--click xy)
        (rary-panel-test--click xy t))
      (should (equal (car calls) '(ok ((date 2026 4 9) (date-month 2026 4) (all)))))
      (should-not (rary-panel)))))

(ert-deftest rary-panel-test-calendar-month ()
  (rary-panel-test--with-board
    (let ((calls nil) (updates 0))
      ;; The client changes the marks of the month that shows, with no :month.
      (rary-show-panel
       (rary-panel-test--calendar :value '(2026 12 30))
       (lambda (action values)
         (push (list action values) calls)
         (when (eq action 'month)
           (pcase-let ((`(,y ,m) (alist-get 'date-month values)))
             (cl-incf updates)
             (rary-panel-update (rary-panel-test--calendar :marks (list (list y m 15))))))))
      (let ((month (lambda () (alist-get 'date-month (rary-panel-values))))
            (marked (lambda () (cl-position ["15" nil nil nil t] (aref (rary-panel-test--calendar-vector) 3)
                                            :test #'equal))))
        (should (equal (funcall month) '(2026 12)))
        ;; An arrow in the month: `change' only.
        (rary-panel-test--key "<left>")
        (should (equal (mapcar #'car calls) '(change)))
        ;; An arrow out of the month: `change', then `month'.
        (rary-panel-test--key "<down>")
        (should (equal (mapcar #'car calls) '(month change change)))
        (should (equal (cadr (car calls)) '((date 2027 1 5) (date-month 2027 1) (all))))
        ;; The update in the callback keeps the month and the value, and the panel stays.
        (should (rary-panel))
        (should (equal (funcall month) '(2027 1)))
        (should (equal (alist-get 'date (rary-panel-values)) '(2027 1 5)))
        (should (equal (aref (rary-panel-test--calendar-vector) 1) "January 2027"))
        (should (funcall marked))
        ;; PageDown: a new month.
        (rary-panel-test--key "<next>")
        (should (equal (seq-take (mapcar #'car calls) 2) '(month change)))
        (should (equal (funcall month) '(2027 2)))
        (should (= updates 2))
        ;; The month buttons: `month' only, the value stays.
        (setq calls nil)
        (rary-panel--act '("nav" 0 1) nil)
        (should (equal calls '((month ((date 2027 2 5) (date-month 2027 3) (all))))))
        (should (equal (aref (rary-panel-test--calendar-vector) 1) "March 2027"))
        (should (funcall marked))
        (rary-panel--act '("nav" 0 0) nil)
        (rary-panel--act '("nav" 0 0) nil)
        (should (equal (funcall month) '(2027 1)))
        (should (= updates 5))
        ;; Home goes back to today: `change' and `month' when the month changes.
        (setq calls nil)
        (rary-panel-test--key "<home>")
        (should (equal (mapcar #'car calls) (if (equal (take 2 (rary-panel--today nil)) '(2027 1))
                                                '(change)
                                              '(month change))))))
    ;; No item can have the month key of a calendar.
    (should-error (rary-show-panel (list :title "D"
                                         :sections '((:items ((:type calendar :key date)
                                                              (:type toggle :key date-month :label "M")))))
                                   #'ignore))
    ;; `month' is an action: no button has this key.
    (should-error (rary-show-panel (list :title "D" :buttons '((:key month :label "M"))) #'ignore))
    (should-error (rary-show-panel (list :title "D" :sections '((:items ((:type buttons :buttons ((:key month :label "M")))))))
                                   #'ignore))))

;;; Banner

(defconst rary-panel-test--svg
  "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"40\" height=\"20\"><rect width=\"40\" height=\"20\" fill=\"#16a34a\"/></svg>"
  "A green SVG document, two times wider than high.")

(ert-deftest rary-panel-test-banner ()
  (skip-unless (fboundp 'rary-core-render))
  (rary-panel-test--with-board
    (rary-panel-test--log
      (let* ((svg rary-panel-test--svg)
             (red (string-replace "#16a34a" "#dc2626" svg)))
        ;; A bad banner is an error.
        (dolist (b (list "x" '(:svg 3 :height 100) `(:svg ,svg) `(:svg ,svg :height 10)
                         `(:svg ,svg :height 401) `(:svg ,svg :height "80") `(:svg ,svg :height 80 :width 9)))
          (should-error (rary-show-panel (rary-panel-test--spec :banner b) #'cb)))
        (should-not (rary-panel))
        (should-error (rary-panel-set-banner svg))
        (rary-show-panel (rary-panel-test--spec) #'cb)
        (should-error (rary-panel-set-banner svg))
        (should-not (rary-panel-test--find "banner" 0 0))
        ;; The module gets [SVG HEIGHT] as the twelfth element.
        (let ((spec (rary-panel-test--spec :banner (list :svg svg :height 80)))
              (sent nil)
              (real (symbol-function 'rary-core-set-panel)))
          (cl-letf (((symbol-function 'rary-core-set-panel)
                     (lambda (b v) (push v sent) (funcall real b v))))
            (should (eq (rary-show-panel spec #'cb) t))
            (should (equal (aref (car sent) 11) (vector svg 80.0)))
            ;; The banner hits as (panel banner), and a click on it does nothing.
            (let ((xy (rary-panel-test--find "banner" 0 0))
                  (body (rary-panel-test--find "" 0 0)))
              (should xy)
              (should (equal (rary-hit (car xy) (cdr xy)) '(panel banner)))
              (rary-panel-test--click xy)
              (should (rary-panel))
              (should-not calls)
              ;; The hover functions get (panel banner) on it, then another element.
              (let* ((seen nil)
                     (rary-hover-functions (cons (lambda (hit &rest _) (push hit seen)) rary-hover-functions)))
                (rary--hover-update (car xy) (cdr xy))
                (rary--hover-update (car body) (cdr body))
                (should (equal (nreverse seen) '((panel banner) (panel nil))))
                ;; No hover look on the banner.
                (rary--hover-update (car xy) (cdr xy))
                (should-not rary-panel--hover)))
            ;; A new SVG: the spec gets it, the focus and the values stay, no new panel.
            (rary-panel-next-item)
            (should (eq rary-panel--focus 'model))
            (setq sent nil)
            (should (eq (rary-panel-set-banner red) t))
            (should-not sent)
            (should (equal (plist-get (rary-panel) :banner) (list :svg red :height 80)))
            (should (equal (plist-get (plist-get spec :banner) :svg) svg))
            (should (eq rary-panel--focus 'model))
            (should (equal (rary-panel-values) '((agent . claude) (model . default) (clear))))
            (should (rary-panel-test--find "banner" 0 0))
            ;; An SVG that cannot be read: nil, and the panel stays.
            (should-not (rary-panel-set-banner "<svg"))
            (should-error (rary-panel-set-banner 3))
            (should (rary-panel))
            (should-not (rary-panel-test--find "banner" 0 0))
            (should (rary-panel-set-banner svg))
            (should (rary-panel-test--find "banner" 0 0))))
        ;; A banner SVG that cannot be read: nil, and the panel shows.
        (should-not (rary-show-panel (rary-panel-test--spec :banner '(:svg "<svg" :height 80)) #'cb))
        (should (rary-panel))
        (should (rary-panel-update (rary-panel-test--spec :banner (list :svg svg :height 40))))
        (should (rary-panel-test--find "banner" 0 0))
        (should-not calls)))))

(provide 'rary-panel-test)
;;; rary-panel-test.el ends here
