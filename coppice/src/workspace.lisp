;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A group: an ordered arrangement of frames, and which client has focus.
;;;;
;;;; A group is policy state, not protocol state.  It names the clients a region has
;;;; chosen to show together and keeps the frame tree that arranges them.  The same
;;;; client can be in more than one group (a tag) or in exactly one (a desktop); that
;;;; choice is the region's, and the group itself is the same object either way.  A
;;;; group can also be empty, and it can hold a frame with no client in it: a slot
;;;; made on purpose, waiting for a launch.
;;;;
;;;; APPLY-WORKSPACE-LAYOUT is the bridge to the scene: it turns the layout's
;;;; rectangles into node positions and asks each client for its slot's size.  A
;;;; layout computes the rectangles for the frames; the frame decides which of its
;;;; tabbed clients is displayed.

(in-package #:cl-user)

(in-package #:coppice)

(defclass workspace ()
  ((name :initarg :name :reader workspace-name)
   (layout :initarg :layout :initform nil :accessor workspace-layout)
   (frames :initform (make-frame) :accessor workspace-frames)
   (focused :initform nil :accessor workspace-focused)
   (target-frame :initform nil :accessor workspace-target-frame)
   (layout-state :initform nil :accessor workspace-layout-state)
   (region :initform nil :accessor workspace-region))
  (:documentation
   "One named set of clients arranged together in one region.

NAME is what the group is called in bindings and queries, as a string.  LAYOUT is
this group's own rule for dividing the region, or NIL to use the region's.
FRAMES is the tree of containers: its leaves are frames, and a frame holds 0..n
clients with one shown.  FOCUSED is the client that had the keyboard when the group
was last shown, or NIL.  TARGET-FRAME is the frame a new client should join, set by
focusing an empty frame, or NIL to let the layout decide.  LAYOUT-STATE is a plist a
layout may keep per-group settings in -- a scrolling group's column width, for instance
-- because a region's layout object is shared by its groups and a policy's per-group
state cannot live on it.  REGION is the region this group belongs to, or NIL for a group
that has not been given one."))

;; The two questions a group asks about the region it lives in.  They are declared
;; here because this file asks them, and answered by REGION.lisp, which is where a
;; region and its group set are built.
(defgeneric region-rect (region)
  (:documentation
   "The rectangle REGION occupies, as (X Y WIDTH HEIGHT)."))

(defgeneric region-layout (region)
  (:documentation
   "REGION's own layout, or NIL when it has none and each group brings its own."))

(defun make-workspace (&key name layout)
  "A group named NAME using LAYOUT, which defaults to the region's own.

NAME defaults to the empty string and is stored as given.  The group starts with one
empty frame, so a client that arrives has somewhere to go.  Returns the group."
  (make-instance 'workspace :name (or name "") :layout layout))

(defun workspace-region-rect (workspace)
  "The rectangle of WORKSPACE's region, or a stand-in for a group without one.

The stand-in is 1280 by 800 at the origin, the size the built-in defaults use, so a
group built on its own (in a test, or before a region claims it) still has geometry to
cascade a floating frame into."
  (let ((region (workspace-region workspace)))
    (or (and region (region-rect region))
        (list 0 0 1280 800))))

(defun workspace-effective-layout (workspace)
  "The layout that actually divides WORKSPACE's region.

The group's own LAYOUT when it has one, else the region's, else a master-and-stack
layout made for the occasion, so a caller that asks twice gets two objects but the
same geometry."
  (or (workspace-layout workspace)
      (let ((region (workspace-region workspace)))
        (and region (region-layout region)))
      (make-master-stack-layout)))

(defun workspace-layout-setting (workspace key &optional default)
  "WORKSPACE's per-group setting called KEY, or DEFAULT.

A layout's own slots are shared by every group of a region, because a region has one
layout object; a policy's per-group state -- a scrolling group's column width, the
frame a stack was last scrolled to -- goes here instead, under the keyword the policy
names."
  (getf (workspace-layout-state workspace) key default))

(defun (setf workspace-layout-setting) (value workspace key)
  "Store VALUE as WORKSPACE's per-group setting KEY and return VALUE."
  (setf (getf (workspace-layout-state workspace) key) value))

;;; ---------------------------------------------------------------------------
;;; The clients of a group
;;; ---------------------------------------------------------------------------

(defun workspace-windows (workspace)
  "Every client of WORKSPACE, in layout order: frame order, then each frame's stack.

An empty frame contributes nothing.  Returns a fresh list, so a caller may walk it
while removing clients."
  (container-clients (workspace-frames workspace)))

(defun workspace-shown-windows (workspace)
  "The displayed client of each frame of WORKSPACE, in layout order.

This is what a group actually puts on the screen: one client per frame, the frame's
tab.  A frame that is empty contributes NIL, so the list stays aligned with
CONTAINER-FRAMES and an empty slot is still visible as a position."
  (mapcar #'frame-shown-client (container-frames (workspace-frames workspace))))

(defun workspace-frame-of (workspace client)
  "The frame of WORKSPACE holding CLIENT, or NIL when no frame does."
  (container-frame-of (workspace-frames workspace) client))

(defun workspace-window-index (workspace window)
  "The position of WINDOW in WORKSPACE's layout order, or NIL when it is not there."
  (position window (workspace-windows workspace) :test #'eq))

;;; ---------------------------------------------------------------------------
;;; Clients joining and leaving
;;; ---------------------------------------------------------------------------

(defun workspace-insert-frame (workspace frame &key target direction)
  "Put FRAME into WORKSPACE beside TARGET and return FRAME.

TARGET defaults to the last frame, which appends the new one in layout order.
DIRECTION defaults to :ROW and only a layout that reads the tree (DWINDLE) cares."
  (let* ((tree (workspace-frames workspace))
         (target (or target (container-last-frame tree))))
    (setf (workspace-frames workspace)
          (if (eq tree target)
              (make-frame-split tree frame :direction (or direction :row))
              (container-insert-frame tree frame
                                      :target target
                                      :direction (or direction :row))))
    frame))

(defun workspace-add-window (workspace window &key frame (focus t))
  "Add WINDOW to WORKSPACE and return WINDOW.

WINDOW is a mapped toplevel client.  FRAME, when given, is the frame the client joins
as a tab and shown; that is the explicit 'move this into that group' case.  Otherwise
the client goes where the group is set up to put it:

- the target frame, when the user focused an empty one, so a launch fills the slot
  that was chosen;
- the group's only frame, when it is still empty, so the first client fills the group
  rather than sitting beside an empty slot;
- a new frame, by the layout's insertion rule: appended for MASTER-STACK, split off
  the focused frame for DWINDLE, cascaded for FLOATING.

A client already in the group keeps its place, and a client added to a second frame of
the same group is moved there.  FOCUS defaults to true and makes WINDOW the group's
focused client; pass NIL to add without taking the keyboard."
  (let ((existing (workspace-frame-of workspace window)))
    (cond
      (frame (frame-add-client frame window))
      (existing (frame-show-client existing window))
      (t
       (let* ((tree (workspace-frames workspace))
              (frames (container-frames tree))
              (target (workspace-target-frame workspace))
              (layout (workspace-effective-layout workspace)))
         (cond
           ((and target (member target frames :test #'eq) (frame-empty-p target))
            (frame-add-client target window))
           ((and (= 1 (length frames)) (frame-empty-p (first frames)))
            (frame-add-client (first frames) window))
           (t
            (let* ((anchor (or (and target (member target frames :test #'eq) target)
                               (and (workspace-focused workspace)
                                    (workspace-frame-of workspace
                                                        (workspace-focused workspace)))
                               (container-last-frame tree)))
                   (new-frame (make-frame)))
              (ecase (layout-insertion layout)
                (:column
                 (workspace-insert-frame workspace new-frame
                                         :target (container-last-frame tree)
                                         :direction :row))
                (:scroll
                 ;; A scrolling strip takes the newcomer as a column at the right, which
                 ;; is a :ROW split with the whole existing strip on one side; the
                 ;; layout flattens nested row splits, so it reads as one more column.
                 (setf (workspace-frames workspace)
                       (make-frame-split tree new-frame :direction :row)))
                (:split
                 (workspace-insert-frame
                  workspace new-frame
                  :target anchor
                  :direction (dwindle-split-direction tree anchor)))
                (:float
                 (let ((rect (workspace-region-rect workspace)))
                   (setf (frame-rect new-frame)
                         (cascade-rect (length frames)
                                       (first rect) (second rect)
                                       (third rect) (fourth rect)
                                       :offset (max 1 (layout-gap layout)))))
                 (workspace-insert-frame workspace new-frame
                                         :target (container-last-frame tree)
                                         :direction :row)))
              (frame-add-client new-frame window)))))))
    (when focus
      (setf (workspace-focused workspace) window)
      (setf (workspace-target-frame workspace) (workspace-frame-of workspace window)))
    window))

(defun workspace-remove-window (workspace window)
  "Remove WINDOW from WORKSPACE and return WINDOW, or NIL when it was not there.

When the removed window had the focus, the window that takes its place in layout order
gets the focus; at the end of the list that is the previous window, and an empty group
has no focused window.  A frame left empty is removed from the tree unless it is the
group's only frame, so closing a window gives its space back but a group always has a
frame to put the next one in.  This is the answer to the keyboard question a closing
window raises, made where the layout order is known."
  (let* ((frame (workspace-frame-of workspace window)))
    (when frame
      (let ((before (workspace-windows workspace))
            (was-focused (eq window (workspace-focused workspace))))
        (frame-remove-client frame window)
        (when (and (frame-empty-p frame)
                   (> (container-frame-count (workspace-frames workspace)) 1))
          (setf (workspace-frames workspace)
                (container-without-frame (workspace-frames workspace) frame))
          (when (eq (workspace-target-frame workspace) frame)
            (setf (workspace-target-frame workspace) nil)))
        (when was-focused
          (let* ((index (or (position window before :test #'eq) 0))
                 (after (remove window before :test #'eq)))
            (setf (workspace-focused workspace)
                  (if (< index (length after))
                      (nth index after)
                      (car (last after)))
                  (workspace-target-frame workspace)
                  (let ((focus (workspace-focused workspace)))
                    (and focus (workspace-frame-of workspace focus)))))))
      window)))

(defun workspace-focus-window (workspace window)
  "Make WINDOW the focused window of WORKSPACE and return it.

WINDOW must already be in the group; a window that is not there is refused with NIL
rather than silently focused, because a focused window that the layout does not
contain cannot be drawn or typed at.  Focusing a client that lives in a frame with
several shows its tab, so cycling windows and cycling tabs are the same key."
  (let ((frame (workspace-frame-of workspace window)))
    (when frame
      (frame-show-client frame window)
      (setf (workspace-focused workspace) window
            (workspace-target-frame workspace) frame))))

(defun workspace-focus-frame (workspace frame)
  "Make FRAME the slot the next client joins, and show and focus its client.

FRAME must be one of the group's frames.  An empty frame has no client to focus, so
the group's focused client is left alone; the frame is remembered as the target, which
is the point of focusing an empty slot: the next launch fills it.  Returns FRAME, or
NIL when it is not in the group."
  (when (member frame (container-frames (workspace-frames workspace)) :test #'eq)
    (setf (workspace-target-frame workspace) frame)
    (let ((client (frame-shown-client frame)))
      (when client
        (setf (workspace-focused workspace) client)))
    frame))

;;; ---------------------------------------------------------------------------
;;; Frames and tabs
;;; ---------------------------------------------------------------------------

(defun workspace-split-frame (workspace &key frame (direction :row))
  "Split the selected frame of WORKSPACE in two and return the new tree.

FRAME defaults to the target frame, else the focused client's frame, else the group's
only frame.  An empty frame splits into two empty frames, which is how a user lays out
slots before launching anything; a frame with a client keeps it and gains an empty
neighbour.  DIRECTION is :ROW or :COLUMN.  The target becomes the frame the next
client joins, so the user chooses which of the two to fill."
  (let* ((tree (workspace-frames workspace))
         (frames (container-frames tree))
         (frame (or (and frame (member frame frames :test #'eq) frame)
                    (workspace-target-frame workspace)
                    (and (workspace-focused workspace)
                         (workspace-frame-of workspace (workspace-focused workspace)))
                    (container-first-frame tree))))
    (setf (workspace-frames workspace)
          (container-split-frame tree frame :direction direction))
    (workspace-frames workspace)))

(defun workspace-rotate-frame (workspace &key frame (direction :next))
  "Show the next (:NEXT) or previous (:PREVIOUS) tab of FRAME and return the client.

FRAME defaults to the frame of the focused client; a client that is not in a frame of
this group is refused with NIL.  The newly shown client takes the focus, so rotating a
frame also moves the keyboard into it, which is what makes a tab click and a tab key
do the same thing."
  (let* ((frame (or frame
                    (and (workspace-focused workspace)
                         (workspace-frame-of workspace (workspace-focused workspace)))))
         (client (and frame (frame-rotate frame :direction direction))))
    (when client
      (setf (workspace-focused workspace) client
            (workspace-target-frame workspace) frame))
    client))

(defun workspace-tab-count (workspace)
  "How many frames, empty ones included, WORKSPACE has."
  (container-frame-count (workspace-frames workspace)))

;;; ---------------------------------------------------------------------------
;;; Applying the geometry
;;; ---------------------------------------------------------------------------

(defun place-window (window x y width height &key visible)
  "Move WINDOW's node to X, Y and ask its client to be WIDTH by HEIGHT.

The position is the compositor's to set, so the node moves at once.  The size belongs
to the client's buffer, so the compositor asks for it with a configure and the client
answers by committing a buffer of that size.  A window whose toplevel already knows
this size is not asked again, which keeps a group switch from sending a configure
per window when nothing about the slot changed.  VISIBLE, when given, also sets the
node's visibility, which is how a hidden tab and a hidden group are both expressed.
Returns WINDOW."
  (let ((node (cf:surface-scene-node window)))
    (when node
      (scene:set-node-position node x y)
      (when visible
        (setf (scene:node-visible-p node) (and visible t)))))
  (let* ((shell (and window (srv:surface-shell-surface window)))
         (toplevel (and shell (srv:xdg-surface-role shell))))
    (when (typep toplevel 'srv:xdg-toplevel)
      (unless (and (= width (srv:xdg-toplevel-configure-width toplevel))
                   (= height (srv:xdg-toplevel-configure-height toplevel)))
        (srv:request-toplevel-size toplevel width height))))
  window)

(defun workspace-visible-clients (workspace)
  "The clients WORKSPACE's layout puts on the screen, in layout order.

The layout decides how many: :FRAME shows one client per frame (the frame's tab),
:STACK shows every client of every frame, and :SINGLE shows only the focused frame's
tab.  A group whose focused client is gone falls back to its first frame, because a
monocle with nothing to monocle has to show something.  Returns the clients, and may
return duplicates only if a client is in two frames of one group, which the model does
not allow."
  (let ((layout (workspace-effective-layout workspace)))
    (case (layout-display layout)
      (:stack (remove nil (workspace-windows workspace)))
      (:single
       (let* ((focus (workspace-focused workspace))
              (frame (or (and focus (workspace-frame-of workspace focus))
                         (container-first-frame (workspace-frames workspace)))))
         (remove nil (list (and frame (frame-shown-client frame))))))
      (t (remove nil (workspace-shown-windows workspace))))))

(defun workspace-frame-rects (workspace x y width height)
  "The rectangle every frame of WORKSPACE gets inside X, Y, WIDTH, HEIGHT.

Returns a list of (FRAME FRAME-X FRAME-Y FRAME-WIDTH FRAME-HEIGHT), frames in layout
order, empty ones included.  Nothing is applied, which is what lets one function draw
the screen and another draw an overview of groups that are not on screen."
  (layout-frame-rects (workspace-effective-layout workspace)
                      workspace x y width height))

(defun apply-workspace-layout (workspace x y width height)
  "Place WORKSPACE's frames in X, Y, WIDTH, HEIGHT and return the rectangles.

Every client moves to its frame's rectangle and is asked for its size; whether it is
shown is the layout's answer (WORKSPACE-VISIBLE-CLIENTS), so a tabbed frame shows one
client, a stacking layout shows the pile, and a monocle shows the focused frame.  Empty
frames place nothing and still take their share of the space.  Returns the frame
rectangles, as WORKSPACE-FRAME-RECTS gives them."
  (let ((rects (workspace-frame-rects workspace x y width height))
        (visible (workspace-visible-clients workspace)))
    (dolist (rect rects)
      (destructuring-bind (frame frame-x frame-y frame-width frame-height) rect
        (dolist (client (frame-stack frame))
          (place-window client frame-x frame-y frame-width frame-height
                        :visible (and (member client visible :test #'eq) t)))))
    rects))
