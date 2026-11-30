;;; rary-actions-test.el --- Tests for rary-actions  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run with `make test'.  The tests call the timer functions themselves
;; and record the calls to the module functions of the action bar.

;;; Code:

(require 'ert)
(require 'rary)
(require 'rary-actions)

(declare-function rary-core-set-action-bar "rary-core" (board bar))
(declare-function rary-core-set-action-bar-state "rary-core" (board key alpha))

(defvar rary-actions-test--sent nil "Calls to the module functions of the bar, the newest first.")

(defmacro rary-actions-test--with-board (&rest body)
  "Run BODY in a new board shown in the selected window, then kill it.
`rary-animate' is nil, so the fades end at once.  The calls to the
module functions of the bar go to `rary-actions-test--sent'."
  (declare (indent 0))
  `(let* ((buf (rary-board-create "*rary-actions-test*"))
          (old (window-buffer))
          (rary-animate nil)
          (rary-action-bar t)
          (rary-actions-test--sent nil)
          (bar (symbol-function 'rary-core-set-action-bar))
          (state (symbol-function 'rary-core-set-action-bar-state)))
     (cl-letf (((symbol-function 'rary-core-set-action-bar)
                (lambda (b v) (push (list 'bar v) rary-actions-test--sent) (funcall bar b v)))
               ((symbol-function 'rary-core-set-action-bar-state)
                (lambda (b k a) (push (list 'state k a) rary-actions-test--sent) (funcall state b k a))))
       (unwind-protect
           (progn (switch-to-buffer buf)
                  ,@body)
         (switch-to-buffer old)
         (kill-buffer buf)))))

(defun rary-actions-test--keys (id)
  "Return the keys of the buttons of the action bar of node ID."
  (mapcar (lambda (b) (plist-get b :key)) (rary-actions--buttons (rary-node id))))

(defun rary-actions-test--hover (hit)
  "Set the hovered element to HIT and run `rary-hover-functions' as a pointer move."
  (setq rary--hovered hit)
  (run-hook-with-args 'rary-hover-functions hit 10 10))

(ert-deftest rary-actions-test-buttons ()
  (rary-actions-test--with-board
    (rary-add-node :id "card" :format 'org :text "x")
    (rary-add-node :id "img" :kind 'image)
    (rary-add-node :id "live" :format 'live)
    (rary-add-node :id "ref" :format 'org :data '(:ref-type "file" :ref "/tmp/a.org"))
    (rary-add-node :id "frame" :kind 'frame)
    (should (equal (rary-actions-test--keys "card") '(edit image copy duplicate color delete)))
    (should (equal (rary-actions-test--keys "img") '(view copy replace delete)))
    (should (equal (rary-actions-test--keys "ref") '(edit source copy color delete)))
    (should-not (rary-actions-test--keys "frame"))
    (require 'rary-live)
    (should (equal (rary-actions-test--keys "live") '(focus restart delete)))
    ;; Each button has an icon file and a tip.
    (dolist (id '("card" "img" "live" "ref"))
      (dolist (b (rary-actions--buttons (rary-node id)))
        (should (file-exists-p (plist-get b :icon)))
        (should (stringp (plist-get b :tip)))
        (should (functionp (plist-get b :run)))))
    ;; A client adds buttons: after the buttons of rary, 6 at most.
    (let ((rary-node-actions-functions
           (list (lambda (n) (list (list :key 'zoom :icon "/x.svg" :tip "Zoom" :run #'ignore
                                         :node (rary-node-id n)))))))
      (should (equal (rary-actions-test--keys "img") '(view copy replace delete zoom)))
      (should (equal (rary-actions-test--keys "card") '(edit image copy duplicate color delete)))
      (should (equal (rary-actions-test--keys "frame") '(zoom))))))

(ert-deftest rary-actions-test-show-and-hide ()
  (rary-actions-test--with-board
    (rary-add-node :id "a" :x 0 :y 0)
    (rary-add-node :id "b" :x 400 :y 0)
    ;; A hover starts the delay; the bar shows when the timer fires.
    (rary-actions-test--hover '(node "a" body))
    (should rary-actions--timer)
    (should-not rary-actions--node)
    (rary-actions--fire (current-buffer) "a")
    (should (equal rary-actions--node "a"))
    (should (= rary-actions--alpha 1.0))
    (should (equal (car (last rary-actions-test--sent))
                   (list 'bar (vector "a" (vconcat (mapcar (lambda (b) (rary--toolbar-button
                                                                       (list :key (plist-get b :key)
                                                                             :icon (plist-get b :icon)
                                                                             :tip (plist-get b :tip))))
                                                       (rary-actions--buttons (rary-node "a"))))))))
    (should (equal (car rary-actions-test--sent) '(state nil 1.0)))
    ;; The pointer goes to the bar and on a button: the key goes to the module.
    (rary-actions-test--hover '(actions "a" nil))
    (should-not rary-actions--timer)
    (rary-actions-test--hover '(actions "a" copy))
    (should (equal (car rary-actions-test--sent) '(state "copy" 1.0)))
    (should (eq rary-actions--key 'copy))
    ;; Out of the card and the bar: the bar goes after the grace delay.
    (rary-actions-test--hover nil)
    (should (equal rary-actions--node "a"))
    (should rary-actions--timer)
    ;; Back on the card in time: it stays.
    (rary-actions-test--hover '(node "a" body))
    (should-not rary-actions--timer)
    (rary-actions-test--hover nil)
    (rary-actions--fire (current-buffer) nil)
    (should-not rary-actions--node)
    (should (equal (car rary-actions-test--sent) '(bar nil)))
    ;; The timer of a card that the pointer left does not show the bar.
    (rary-actions-test--hover '(node "a" body))
    (rary-actions-test--hover nil)
    (rary-actions--fire (current-buffer) "a")
    (should-not rary-actions--node)
    ;; When a bar shows, the next card takes it at once.
    (rary-actions-show "a")
    (rary-actions-test--hover '(node "b" body))
    (should (equal rary-actions--node "b"))))

(ert-deftest rary-actions-test-no-bar ()
  (rary-actions-test--with-board
    (rary-add-node :id "a" :x 0 :y 0)
    (rary-add-node :id "f" :kind 'frame :x 0 :y 300)
    ;; A hover from Lisp (no pixel), for example the film: no bar.
    (setq rary--hovered '(node "a" body))
    (run-hook-with-args 'rary-hover-functions '(node "a" body) nil nil)
    (should-not rary-actions--timer)
    ;; Turned off for the board.
    (setq-local rary-action-bar nil)
    (rary-actions-test--hover '(node "a" body))
    (should-not rary-actions--timer)
    (kill-local-variable 'rary-action-bar)
    ;; A node with no button: no bar.
    (rary-actions-test--hover '(node "f" body))
    (rary-actions--fire (current-buffer) "f")
    (should-not rary-actions--node)
    ;; During a drag: no bar.
    (rary-actions-test--hover '(node "a" body))
    (let ((track-mouse t))
      (rary-actions--fire (current-buffer) "a"))
    (should-not rary-actions--node)
    ;; A node with a popover: no bar.
    (rary-show-popover "a" "T" nil #x2563eb nil)
    (rary-actions-test--hover nil)
    (rary-actions-test--hover '(node "a" body))
    (should-not rary-actions--timer)))

(ert-deftest rary-actions-test-click-and-press ()
  (rary-actions-test--with-board
    (rary-add-node :id "a" :x 0 :y 0 :title "A")
    (rary-add-node :id "b" :x 400 :y 0)
    (rary-actions-show "a")
    (let ((rary--clipboard nil)
          (hit '(actions "a" copy)))
      ;; A click on Copy: one press and one release on the button.
      (cl-letf (((symbol-function 'rary-hit) (lambda (&rest _) hit))
                ((symbol-function 'read-event)
                 (lambda (&rest _) (list 'mouse-1 (list (selected-window) nil '(5 . 5) 0)))))
        (rary-mouse-down (list 'down-mouse-1 (list (selected-window) nil '(5 . 5) 0))))
      (should (equal (mapcar #'car (car rary--clipboard)) '("a")))
      (should (equal (rary-selected-nodes) '("a")))
      ;; Duplicate and Delete through `rary-action-bar-functions'.
      (run-hook-with-args 'rary-action-bar-functions "a" 'duplicate)
      (should (= (length (rary-nodes)) 3))
      (rary-actions-show "a")
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
        (run-hook-with-args 'rary-action-bar-functions "a" 'delete))
      (should-not (rary-node "a"))
      ;; The bar of a deleted node goes at once.
      (should-not rary-actions--node)
      ;; A key of another node does nothing.
      (rary-actions-show "b")
      (run-hook-with-args 'rary-action-bar-functions "zz" 'copy)
      ;; A press elsewhere hides the bar at once, a press on the bar does not.
      (let ((last-input-event (list 'down-mouse-1 (list (selected-window) nil '(5 . 5) 0))))
        (setq hit '(actions "b" nil))
        (cl-letf (((symbol-function 'rary-hit) (lambda (&rest _) hit)))
          (rary-actions--pre-command)
          (should (equal rary-actions--node "b"))
          (setq hit '(node "b" body))
          (rary-actions--pre-command)
          (should-not rary-actions--node))))))

(ert-deftest rary-actions-test-edit-and-color ()
  (rary-actions-test--with-board
    (rary-add-node :id "a")
    (rary-actions-show "a")
    ;; Edit runs the activate functions and hides the bar.
    (let (opened)
      (let ((rary-node-activate-functions (list (lambda (id) (setq opened id)))))
        (run-hook-with-args 'rary-action-bar-functions "a" 'edit))
      (should (equal opened "a"))
      (should-not rary-actions--node))
    ;; `rary-actions-edit' is the same Edit for a client.
    (rary-add-node :id "b")
    (rary-actions-show "a")
    (let (opened)
      (let ((rary-node-activate-functions (list (lambda (id) (setq opened id)))))
        (rary-actions-edit "b"))
      (should (equal opened "b"))
      (should (equal (rary-selected-nodes) '("b")))
      (should-not rary-actions--node))
    ;; Color shows the Color menu of the node at the pointer.
    (rary-actions-show "a")
    (let (shown)
      (cl-letf (((symbol-function 'popup-menu)
                 (lambda (menu &rest _)
                   (setq shown (mapcar #'car (cdr menu)))
                   (funcall (nth 3 (assq 'Blue (cdr menu)))))))
        (run-hook-with-args 'rary-action-bar-functions "a" 'color))
      (should (memq 'custom shown))
      (should (equal (rary-node-color (rary-node "a")) (alist-get "Blue" rary-colors nil nil #'equal))))))

(ert-deftest rary-actions-test-hit-and-pointer ()
  (rary-actions-test--with-board
    (cl-letf (((symbol-function 'rary-core-hit) (lambda (&rest _) ["actions" "a" "copy"])))
      (should (equal (rary-hit 1 1) '(actions "a" copy)))
      (should (eq (rary--pointer-at 1 1) 'hand)))
    (cl-letf (((symbol-function 'rary-core-hit) (lambda (&rest _) ["actions" "a" ""])))
      (should (equal (rary-hit 1 1) '(actions "a" nil)))
      (should (eq (rary--pointer-at 1 1) 'arrow)))
    ;; The module checks the bar and its state.
    (rary-add-node :id "a")
    (should (eq (rary-core-set-action-bar rary--board ["a" [["copy" nil "Copy" "normal" "" nil]]]) t))
    (should-not (rary-core-set-action-bar rary--board ["a" [["copy" "/no/icon.svg" "Copy" "normal" "" nil]]]))
    (should-error (rary-core-set-action-bar rary--board ["a"]))
    (should-error (rary-core-set-action-bar-state rary--board nil 1.0e+INF))
    (rary-core-set-action-bar rary--board nil)
    (rary-core-set-action-bar-state rary--board "copy" 0.5)))

(ert-deftest rary-actions-test-filter ()
  (rary-actions-test--with-board
    (rary-add-node :id "card" :format 'org :text "x")
    (rary-add-node :id "img" :kind 'image)
    (let* ((send (list :key 'send :icon "/tmp/send.svg" :tip "Send" :run #'ignore))
           (tags (list :key 'tags :icon "/tmp/tags.svg" :tip "Tags" :run #'ignore))
           (rary-node-actions-functions (list (lambda (_node) (list send tags))))
           (rary-node-actions-filter-functions nil))
      ;; Without a filter, the buttons of the functions are cut at 6.
      (should (equal (rary-actions-test--keys "card") '(edit image copy duplicate color delete)))
      ;; A filter drops Copy and Duplicate and puts Send and Tags after Edit.
      (add-hook 'rary-node-actions-filter-functions
                (lambda (node buttons)
                  (if (eq (rary-node-kind node) 'image)
                      buttons
                    (let* ((key (lambda (b) (plist-get b :key)))
                           (own (cl-remove-if (lambda (b) (memq (funcall key b) '(copy duplicate send tags)))
                                              buttons)))
                      (cons (car own) (append (cl-remove-if-not (lambda (b) (memq (funcall key b) '(send tags)))
                                                                buttons)
                                              (cdr own)))))))
      (should (equal (rary-actions-test--keys "card") '(edit send tags image color delete)))
      (should (equal (rary-actions-test--keys "img") '(view copy replace delete send tags)))
      ;; A second filter runs on the result of the first, and the bar keeps 6 buttons.
      (let ((constant (list send tags send tags send tags send)))
        (add-hook 'rary-node-actions-filter-functions (lambda (_node _buttons) constant) 90)
        (should (equal (length (rary-actions--buttons (rary-node "card"))) 6))
        ;; The cut does not change the list of the filter.
        (should (equal (length constant) 7)))
      ;; A click runs the button of the filtered bar.
      (let (ran)
        (setq rary-node-actions-filter-functions
              (list (lambda (_node buttons)
                      (cons (list :key 'mine :icon "/tmp/m.svg" :tip "Mine" :run (lambda (id) (setq ran id)))
                            buttons))))
        (rary-actions-show "card")
        (rary-actions--click "card" 'mine)
        (should (equal ran "card"))))))

(provide 'rary-actions-test)
;;; rary-actions-test.el ends here
