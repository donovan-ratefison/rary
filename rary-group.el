;;; rary-group.el --- Groups of nodes on rary boards  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A group is a node of kind `frame' with `:group t' in its data.  A
;; member of a group has the ID of the group as `:parent' in its data
;; (as `parentId' in React Flow).  A group can be a member of another
;; group.  A `:parent' that does not name a group of the board is no
;; parent: a delete of a group frame from Lisp leaves its members free.
;;
;; - A drag or a nudge of a group moves its members.  A resize does not
;;   change them.
;; - A drop puts each moved node in the smallest group under its center,
;;   or out of all groups.  During the drag, a highlight shows the group that
;;   takes the node.
;; - A copy, a cut and a duplicate of a group take its members.
;; - A delete of a group asks whether its members go too.
;; - `rary-layout' moves a group and its members as one block: the
;;   members keep their places in the group.
;; - A group frame stays below its members in the z-order.
;;
;; Each command is one undo step.  `rary-mode' loads this file.

;;; Code:

(require 'cl-lib)
(require 'rary)

(declare-function rary-fx-tween "rary-fx" (key to dur &optional ease from delay done))

(defconst rary-group--margin 24
  "Space in world units between a new group frame and its members.")

(defconst rary-group--size '(360 . 240)
  "Size (W . H) in world units of a new empty group.")

;;; Model

(defun rary-group-p (node)
  "Return non-nil when NODE (a node or an ID) is a group frame."
  (let ((n (if (stringp node) (rary-node node) node)))
    (and n (eq (rary-node-kind n) 'frame) (plist-get (rary-node-data n) :group))))

(defun rary-group-parent (node)
  "Return the ID of the group of NODE (a node or an ID), or nil."
  (let* ((n (if (stringp node) (rary-node node) node))
         (p (and n (plist-get (rary-node-data n) :parent))))
    (and (stringp p) (not (equal p (rary-node-id n))) (rary-group-p p) p)))

(defun rary-group--children ()
  "Return a hash table from a group ID to the list of the IDs of its members."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (n (rary-nodes))
      (when-let* ((p (rary-group-parent n)))
        (push (rary-node-id n) (gethash p table))))
    table))

(defun rary-group-members (id &optional deep)
  "Return the IDs of the members of group ID, in z-order.
With DEEP, also the members of the groups in it, at all depths."
  (if (not deep)
      (cl-loop for n in (rary-nodes)
               when (equal (rary-group-parent n) id) collect (rary-node-id n))
    (cl-set-difference (rary-group--deep (list id)) (list id) :test #'equal)))

(defun rary-group--deep (ids)
  "Return IDS and the members of the groups in IDS, at all depths."
  (let ((children (rary-group--children))
        (seen (make-hash-table :test #'equal))
        (todo (copy-sequence ids))
        out)
    (while todo
      (let ((id (pop todo)))
        (unless (gethash id seen)
          (puthash id t seen)
          (push id out)
          (setq todo (append (gethash id children) todo)))))
    (nreverse out)))

(defun rary-group--members-of (ids)
  "Return the members of the groups in IDS, at all depths.
This is in `rary-members-functions'."
  (when (cl-some #'rary-group-p ids)
    (cl-set-difference (rary-group--deep ids) ids :test #'equal)))

(defun rary-group--set-parent (id parent)
  "Make PARENT (a group ID, or nil for none) the group of node ID."
  (let ((data (rary-node-data (rary-node id))))
    (unless (equal (plist-get data :parent) parent)
      (rary-update-node id :data (if parent
                                     (plist-put (copy-sequence data) :parent parent)
                                   (cl-loop for (k v) on data by #'cddr
                                            unless (eq k :parent) nconc (list k v)))))))

(defun rary-group--sink (id)
  "Put the frame of group ID below all its members in the z-order.
Then do the same for the group of ID."
  (let* ((order (reverse (rary-nodes)))
         (pos (cl-position (rary-node id) order))
         (low (cl-loop for m in (rary-group-members id t)
                       maximize (cl-position (rary-node m) order))))
    (when (and low (< pos low))
      (rary--move-z id low))
    (when-let* ((p (rary-group-parent id)))
      (rary-group--sink p))))

(defun rary-group--box (ids)
  "Return the box (X0 Y0 X1 Y1) of the nodes IDS."
  (let ((nodes (mapcar #'rary-node ids)))
    (list (apply #'min (mapcar #'rary-node-x nodes))
          (apply #'min (mapcar #'rary-node-y nodes))
          (apply #'max (mapcar (lambda (n) (+ (rary-node-x n) (rary-node-w n))) nodes))
          (apply #'max (mapcar (lambda (n) (+ (rary-node-y n) (rary-node-h n))) nodes)))))

(defun rary-group--roots (ids)
  "Return the nodes of IDS whose group is not in IDS."
  (cl-remove-if (lambda (id) (member (rary-group-parent id) ids)) ids))

;;; Commands

(defun rary-group--read-title ()
  "Read the title of a new group.  An empty answer or \\[keyboard-quit] gives \"Group\"."
  (condition-case nil
      (let ((s (read-string (format-prompt "Group name" "Group") nil nil "Group")))
        (if (string-empty-p (string-trim s)) "Group" s))
    (quit "Group")))

(defun rary-group (&optional ids title)
  "Put the nodes IDS in a new group and return the ID of the group.
IDS defaults to the selected nodes.  The group is a frame around the
nodes with a margin, below them in the z-order, with the title TITLE.
Interactively, read the title (default \"Group\").  When all the nodes
are in the same group, the new group goes in it.  Select the new group.
This is one undo step."
  (interactive (list nil 'ask))
  (rary--check)
  (let* ((ids (cl-remove-if (lambda (id) (eq (rary-node-kind (rary-node id)) 'caption))
                            (or ids (rary-selected-nodes)))))
    (unless ids
      (user-error "Select the nodes to group"))
    (let* ((roots (rary-group--roots ids))
           (parents (delete-dups (mapcar #'rary-group-parent roots)))
           (m rary-group--margin)
           (box (rary-group--box (rary-group--deep roots)))
           (gid (rary-undo-group
                  (let ((gid (rary-add-node :kind 'frame :title "Group"
                                            :x (- (nth 0 box) m) :y (- (nth 1 box) m)
                                            :w (+ (- (nth 2 box) (nth 0 box)) (* 2 m))
                                            :h (+ (- (nth 3 box) (nth 1 box)) (* 2 m))
                                            :data (list :group t))))
                    (when (and (car parents) (null (cdr parents)))
                      (rary-group--set-parent gid (car parents)))
                    (dolist (id roots)
                      (rary-group--set-parent id gid))
                    (rary-group--sink gid)
                    (rary-select (list gid))
                    (let ((title (if (eq title 'ask) (rary-group--read-title) title)))
                      (unless (member title '(nil "Group"))
                        (rary-update-node gid :title title)))
                    gid))))
      gid)))

(defun rary-new-group (&optional x y title)
  "Add an empty group centered on world X, Y and return its ID.
Without X and Y, use the center of the view.  Interactively, read the
title (default \"Group\").  Select the group.  This is one undo step."
  (interactive (list nil nil 'ask))
  (rary--check)
  (let* ((c (rary-pixel-to-world (/ (rary--width) 2.0) (/ (rary--height) 2.0)))
         (w (car rary-group--size))
         (h (cdr rary-group--size))
         (gid (rary-undo-group
                (let ((gid (rary-add-node :kind 'frame :title "Group"
                                          :x (- (or x (car c)) (/ w 2)) :y (- (or y (cdr c)) (/ h 2))
                                          :w w :h h :data (list :group t))))
                  (rary-group--drop (list gid))
                  (rary-select (list gid))
                  (let ((title (if (eq title 'ask) (rary-group--read-title) title)))
                    (unless (member title '(nil "Group"))
                      (rary-update-node gid :title title)))
                  gid))))
    (rary--fade-in (list gid))
    gid))

(defun rary-ungroup (&optional ids)
  "Remove the groups IDS and keep their members.
IDS defaults to the selected groups.  The members go to the group of
the removed group, or out of all groups.  Select the members.  This
is one undo step."
  (interactive)
  (rary--check)
  (let ((groups (cl-remove-if-not #'rary-group-p (or ids (rary-selected-nodes))))
        members)
    (unless groups
      (user-error "Select a group"))
    (rary-undo-group
      (dolist (gid groups)
        (let ((parent (rary-group-parent gid)))
          (dolist (m (rary-group-members gid))
            (rary-group--set-parent m (unless (member parent groups) parent))
            (push m members))))
      (rary-delete-nodes groups)
      (rary-select (cl-remove-if-not #'rary-node (nreverse members))))))

(defun rary-group-select-members (&optional id)
  "Select the members of group ID, by default the selected group."
  (interactive)
  (rary--check)
  (let ((gid (or id (car (cl-remove-if-not #'rary-group-p (rary-selected-nodes))))))
    (unless (rary-group-p gid)
      (user-error "Select a group"))
    (rary-select (rary-group-members gid))))

;;; Drop and drag

(defun rary-group--target (id groups)
  "Return the smallest group of GROUPS that takes node ID, or nil.
GROUPS is a list of (GID AREA X0 Y0 X1 Y1).  A group takes a node when
the center of the node is in its box and the group is larger."
  (let* ((n (rary-node id))
         (cx (+ (rary-node-x n) (/ (rary-node-w n) 2.0)))
         (cy (+ (rary-node-y n) (/ (rary-node-h n) 2.0)))
         (area (* (rary-node-w n) (rary-node-h n)))
         best)
    (pcase-dolist (`(,gid ,a ,x0 ,y0 ,x1 ,y1) groups)
      (when (and (> a area) (<= x0 cx x1) (<= y0 cy y1)
                 (or (null best) (< a (cadr best))))
        (setq best (list gid a))))
    (car best)))

(defun rary-group--candidates (moving)
  "Return the groups that can take a node, as for `rary-group--target'.
The groups of the list MOVING do not take part."
  (cl-loop for n in (rary-nodes)
           when (and (rary-group-p n) (not (member (rary-node-id n) moving)))
           collect (let ((x (rary-node-x n)) (y (rary-node-y n)) (w (rary-node-w n)) (h (rary-node-h n)))
                     (list (rary-node-id n) (* w h) x y (+ x w) (+ y h)))))

(defvar-local rary-group--drag nil
  "State of the drag: a list (IDS ROOTS GROUPS LIT), or nil.
IDS are the moved nodes, ROOTS the moved nodes whose group does not
move, GROUPS the candidates and LIT the groups with a highlight.")

(defun rary-group--highlight (ids)
  "Highlight the groups IDS as drop targets, and no other group."
  (let ((old (nth 3 rary-group--drag)))
    (dolist (gid (cl-union old ids :test #'equal))
      (when (and (rary-node gid) (fboundp 'rary-fx-tween))
        (rary-fx-tween (cl-list* 'node gid 'drop) (if (member gid ids) 1.0 0.0) 0.12)))
    (when rary-group--drag
      (setf (nth 3 rary-group--drag) ids))))

(defun rary-group--dragging (ids)
  "Highlight the groups that take the dragged nodes IDS.
This is in `rary-drag-functions'."
  (unless (equal (car rary-group--drag) ids)
    (let ((groups (rary-group--candidates ids)))
      (setq rary-group--drag
            (list ids (and groups (rary-group--roots ids)) groups (nth 3 rary-group--drag)))))
  (pcase-let ((`(,_ ,roots ,groups ,_) rary-group--drag))
    (when groups
      ;; ponytail: roots x groups at each move; fine for some groups.
      (rary-group--highlight
       (delete-dups (cl-loop for id in roots
                             for g = (rary-group--target id groups)
                             when (and g (not (equal g (rary-group-parent id))))
                             collect g))))))

(defun rary-group--drop (ids)
  "Put each node of IDS in the group under its center, or out of all groups.
A node whose group moves with it stays in it.  This is in
`rary-drop-functions'."
  (let ((groups (rary-group--candidates ids)))
    (dolist (id (rary-group--roots ids))
      (let ((g (rary-group--target id groups)))
        (unless (equal g (rary-group-parent id))
          (rary-group--set-parent id g)
          (when g
            (rary-group--sink g))))))
  (rary-group--end-drag))

(defun rary-group--end-drag ()
  "Remove the highlights of the last drag."
  (when rary-group--drag
    (rary-group--highlight nil)
    (setq rary-group--drag nil)))

(defun rary-group--post-command ()
  "Remove the highlights of a drag that ended without a drop.
This is in `post-command-hook'."
  (when (and rary-group--drag (not track-mouse) (derived-mode-p 'rary-mode))
    (rary-group--end-drag)))

;;; Paste and delete

(defun rary-group--pasted (new)
  "Give the pasted nodes their new groups.  NEW maps the old IDs to the new IDs.
A node whose group was copied goes in the copy of the group.  Another
node goes in the group under its center.  This is in
`rary-paste-functions'."
  (let (free)
    (pcase-dolist (`(,_ . ,id) new)
      (let ((p (plist-get (rary-node-data (rary-node id)) :parent)))
        (if-let* ((np (and p (cdr (assoc p new)))))
            (rary-group--set-parent id np)
          (when p
            (rary-group--set-parent id nil))
          (push id free))))
    (let ((groups (rary-group--candidates (mapcar #'cdr new))))
      (when groups
        (dolist (id free)
          (when-let* ((g (rary-group--target id groups)))
            (rary-group--set-parent id g)
            (rary-group--sink g)))))))

(defun rary-group--deleting (confirm)
  "Ask whether the members of the selected groups go with them.
With CONFIRM nil (a call from Lisp), the members go.  Else ask: on yes,
add the members to the selection; on no, they leave the group.  This
is in `rary-delete-selection-functions'."
  (let* ((sel (rary-selected-nodes))
         (groups (cl-remove-if-not #'rary-group-p sel))
         (members (and groups (cl-set-difference (rary-group--deep groups) sel :test #'equal))))
    (when members
      (if (or (not confirm)
              (y-or-n-p (format "Delete the %d member%s of the group too? "
                                (length members) (if (cdr members) "s" ""))))
          (rary-select (append sel members) (rary-selected-edges))
        (dolist (gid groups)
          (let ((parent (rary-group-parent gid)))
            (dolist (m (rary-group-members gid))
              (unless (member m sel)
                (rary-group--set-parent m (unless (member parent groups) parent))))))))))

;;; Menu and keys

(defun rary-group--context-menu (menu hit x y)
  "Add the group items to the context MENU of HIT at world X, Y.
A function of `rary-context-menu-functions'."
  (pcase hit
    (`(node ,id . ,_)
     (define-key-after menu [rary-group]
       '(menu-item "Group" rary-group :keys "G") 'duplicate)
     (when (rary-group-p id)
       (define-key-after menu [rary-ungroup] '(menu-item "Ungroup" rary-ungroup) 'rary-group)
       (define-key-after menu [rary-group-select-members]
         '(menu-item "Select members" rary-group-select-members) 'rary-ungroup)))
    ('nil
     (define-key-after menu [rary-new-group]
       `(menu-item "New group" ,(lambda () (interactive) (rary-new-group x y 'ask)))
       ;; After the items of `rary-text', which go after Paste text as node.
       (if (lookup-key menu [rary-text-add-file]) 'rary-text-add-file 'paste-text))))
  menu)

(keymap-set rary-mode-map "G" #'rary-group)

(add-hook 'rary-members-functions #'rary-group--members-of)
(add-hook 'rary-drag-functions #'rary-group--dragging)
(add-hook 'rary-drop-functions #'rary-group--drop)
(add-hook 'rary-paste-functions #'rary-group--pasted)
(add-hook 'rary-delete-selection-functions #'rary-group--deleting)
(add-hook 'rary-context-menu-functions #'rary-group--context-menu)
(add-hook 'post-command-hook #'rary-group--post-command)

(provide 'rary-group)
;;; rary-group.el ends here
