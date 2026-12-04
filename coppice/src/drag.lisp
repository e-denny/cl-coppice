;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Dragging a line the arrangement is divided by.
;;;;
;;;; What a drag writes is one of four things, and each answers a question the model can
;;;; ask rather than one this file guesses:
;;;;
;;;;   A REGION SPLIT divides the screen, so every layout respects it: change its ratio
;;;;   and each side's layout divides the smaller rectangle by its own rule.
;;;;
;;;;   A FRAME SPLIT is an arrangement inside one group, so the policy says where its
;;;;   lines are -- LAYOUT-BOUNDARIES (D151).  Dwindle's lines are its tree's splits;
;;;;   a policy that arranges by position answers NIL, because dragging a line it would
;;;;   ignore is a control that does nothing.
;;;;
;;;;   A MASTER RATIO and a COLUMN WIDTH are also inside one group, and the policy that
;;;;   divides by them answers with them (D152).  Both are written as the group's own
;;;;   settings, never as the layout's: a region shares its layout object among its
;;;;   groups, so dragging the divider in one group must not move it in every group.
;;;
;;;;   A FLOATING FRAME's RECTANGLE is the fifth, and it is not a line at all: a floating
;;;;   window is outside the tree a layout divides, so the press that moves or resizes it
;;;;   is the press that would otherwise be its own.  The grab writes the frame's
;;;;   rectangle, which is the floating frame's whole place and size (D156, D158).
;;;;
;;;; Enumerating all of them through the same description keeps one hit test and one
;;;; grab: a boundary is a line (its axis, its position, its own extent) and a value to
;;;; write (the span it divides and what object owns the value).  A region split's span
;;;; is its rectangle; the others' are the spaces the layout drew, with the same
;;;; arithmetic the layout used to draw them.
;;;;
;;;; The gesture is Super and the left button within a few pixels of a line.  A
;;;; modifier is required because a line is the edge of a client's rectangle rather
;;;; than a gap (a split has no gap, D143), so without one the press belongs to the
;;;; client -- and a compositor that takes those silently is a compositor whose windows
;;;; cannot be clicked at their edges.

(in-package #:cl-user)

(in-package #:coppice)

(defparameter +boundary-tolerance+ 5
  "How far from a boundary a press still grabs it, in layout pixels.")

(defun drag-modifier-p (&optional (compositor *compositor*))
  "True when the modifier that turns a press into a boundary drag is held.

Super, because the default bindings use Alt and a pointer gesture should not share a
modifier with the keys that walk windows and groups."
  (and compositor
       (logtest input:+modifier-mod4+
                (input:modifiers-depressed (cf:compositor-modifiers compositor)))))

;;; ---------------------------------------------------------------------------
;;; Which lines exist
;;; ---------------------------------------------------------------------------

(defun region-splits (node)
  "Every split of NODE, in layout order."
  (if (typep node 'region-split)
      (cons node (append (region-splits (region-first node))
                         (region-splits (region-second node))))
      '()))

(defun region-split-boundary (split)
  "SPLIT as a boundary description, the line between its two sides.

The position comes from the first side's own rectangle rather than from the ratio, so
the line is exactly where the arithmetic that drew it put it; a region split has no gap,
so the pointer and the line agree exactly."
  (let ((first (region-first split)))
    (ecase (region-split-direction split)
      (:row (list :kind :region-split :target split :axis :x
                  :origin (region-x split)
                  :extent (max 1 (region-width split))
                  :position (+ (region-x first) (region-width first))
                  :start (region-y split)
                  :length (region-height split)))
      (:column (list :kind :region-split :target split :axis :y
                     :origin (region-y split)
                     :extent (max 1 (region-height split))
                     :position (+ (region-y first) (region-height first))
                     :start (region-x split)
                     :length (region-width split))))))

(defun region-split-boundaries (node)
  "Every draggable line of the region tree NODE."
  (mapcar #'region-split-boundary (region-splits node)))

(defun layout-boundaries-of (region)
  "Every draggable line of REGION's selected group, or NIL when it shows none."
  (let ((group (region-selection region)))
    (when group
      (layout-boundaries (workspace-effective-layout group) group
                         (region-x region) (region-y region)
                         (region-width region) (region-height region)))))

(defun boundary-at (compositor x y)
  "The boundary of COMPOSITOR nearest (X, Y) within tolerance, or NIL.

The nearest line wins, so a press in a corner where a region division and a frame
division meet moves the one that is closer -- and a line whose span does not cover the
press is not a candidate, which is what keeps a press on one half of a nested division
from grabbing the other half's line."
  (let ((best nil)
        (best-distance (1+ +boundary-tolerance+)))
    (dolist (output (compositor-outputs compositor))
      (let ((tree (first (output-regions output))))
        (dolist (boundary (append (region-split-boundaries tree)
                                  (loop for region in (region-leaves tree)
                                        append (layout-boundaries-of region))))
          (let ((distance (boundary-distance boundary x y)))
            (when (and distance (< distance best-distance))
              (setf best boundary
                    best-distance distance))))))
    best))

(defun boundary-distance (boundary x y)
  "How far (X, Y) is from BOUNDARY, or NIL when the press is not beside it."
  (let ((start (getf boundary :start))
        (length (getf boundary :length)))
    (ecase (getf boundary :axis)
      (:x (when (<= start y (+ start length))
            (abs (- x (getf boundary :position)))))
      (:y (when (<= start x (+ start length))
            (abs (- y (getf boundary :position))))))))

;;; ---------------------------------------------------------------------------
;;; What a drag writes
;;; ---------------------------------------------------------------------------

(defun boundary-ratio (boundary coordinate)
  "The ratio BOUNDARY gets when the pointer is at COORDINATE on its axis.

COORDINATE is the pointer's X for a vertical line and its Y for a horizontal one.  The
result is clamped to the range a split may have, so a drag past an edge stops at a
sliver rather than turning a side inside out."
  (let ((ratio (/ (- coordinate (getf boundary :origin))
                  (max 1 (getf boundary :extent)))))
    (max 0.05 (min 0.95 (coerce ratio 'single-float)))))

(defun resize-boundary (boundary coordinate)
  "Move BOUNDARY to COORDINATE and return the value it now has.

The value is a ratio for the things that divide space by a share -- a region split, a
frame split, a master column -- and pixels for a scrolling column, which is a width.
A region split is resized after its ratio changes, because its children's rectangles
are derived from it; a frame split only records the ratio and the layout recomputes; a
master ratio and a column width are written as the group's own settings, so the other
groups of the region keep theirs (D148, D152)."
  (let ((target (getf boundary :target)))
    (ecase (getf boundary :kind)
      (:region-split
       (let ((ratio (boundary-ratio boundary coordinate)))
         (setf (region-split-ratio target) ratio)
         (region-resize target (region-x target) (region-y target)
                        (region-width target) (region-height target))
         ratio))
      (:frame-split
       (let ((ratio (boundary-ratio boundary coordinate)))
         (setf (split-ratio target) ratio)
         ratio))
      (:master-ratio
       ;; A master column narrower than a tenth or wider than nine tenths is what the
       ;; constructor refuses, so a drag stops at the same place a configuration does.
       (let ((ratio (max 0.1 (min 0.9 (boundary-ratio boundary coordinate)))))
         (setf (workspace-layout-setting target :master-ratio) ratio)
         ratio))
      (:column-width
       (let* ((region (workspace-region target))
              (region-width (if region (region-width region) 1280))
              (width (max (floor region-width 10)
                          (min region-width (- coordinate (getf boundary :origin))))))
         (setf (workspace-layout-setting target :column-width) width)
         width)))))

;;; ---------------------------------------------------------------------------
;;; The grab
;;; ---------------------------------------------------------------------------

(defclass boundary-grab (cf.grab:grab)
  ((boundary :initarg :boundary :reader boundary-grab-boundary)
   (compositor :initarg :compositor :reader boundary-grab-compositor)
   ;; How far the pointer was from the line when the drag began.  Kept so the line
   ;; follows the pointer's *movement*: a press five pixels off the line does not jump
   ;; the line five pixels on the first motion.
   (offset :initarg :offset :reader boundary-grab-offset))
  (:documentation
   "A drag of one boundary: a region split's line, a frame split's, or a group setting's.

The grab holds the boundary description, the compositor, and the pointer's offset from
the line.  Every motion writes the new value through RESIZE-BOUNDARY and lays the screen
out again, so the window keeps up with the mouse; there is nothing to commit when the
button is released, because the value *is* the state.  A region split's ratio is not
written to the state file (a region tree is configuration, D143); a frame split's lives
in the group's frame tree, and a master ratio or column width in the group's layout
settings -- both the group's own arrangement, not the region's."))

(defmethod cf.grab:grab-motion ((grab boundary-grab) x y)
  "Move the boundary GRAB holds to the pointer, and lay the screen out again."
  (let* ((boundary (boundary-grab-boundary grab))
         (coordinate (ecase (getf boundary :axis)
                       (:x x)
                       (:y y))))
    (resize-boundary boundary (+ coordinate (boundary-grab-offset grab)))
    (apply-layout (boundary-grab-compositor grab))))

(defun begin-boundary-grab (compositor boundary x y)
  "Start dragging BOUNDARY, with the pointer at (X, Y), and return the grab."
  (let ((pointer (ecase (getf boundary :axis) (:x x) (:y y))))
    (cf:start-grab
     compositor
     (make-instance 'boundary-grab
                    :boundary boundary
                    :compositor compositor
                    :offset (- (getf boundary :position) pointer)))))

;;; ---------------------------------------------------------------------------
;;; Moving and resizing a floating window
;;;
;; A floating frame is outside the tree a layout divides, so the arrangement cannot say
;; where the press inside it belongs: the window's own rectangle is what a drag changes.
;; The grab writes the frame's RECT, which is the same slot a floating layout uses
;; (D156), and lays the screen out again, so the model and the pixels cannot disagree.
;; ---------------------------------------------------------------------------

(defparameter +floating-resize-tolerance+ 8
  "How close to a floating window's edge a press resizes rather than moves, in pixels.

Wider than a boundary's five because a floating window's edge is also where its shadow
and its client-side decoration live, so a person aiming at the edge is less exact there.")

(defparameter +floating-minimum-size+ 64
  "The smallest a drag may make a floating window, in both directions.

A window smaller than this has no title area left to grab and nothing to read, so a drag
stops here rather than at a sliver.")

(defun floating-frame-at (compositor x y)
  "The floating frame under (X, Y), as a plist, or NIL.

Only the selected group of each region is on screen, so only those groups are searched.
The rectangles are the ones WORKSPACE-FRAME-RECTS reports, so the press lands where the
window is drawn.  A later floating frame is stacked over an earlier one, so the search
runs from the top of the list down."
  (dolist (output (compositor-outputs compositor))
    (dolist (region (region-leaves (first (output-regions output))))
      (let ((group (region-selection region)))
        (when group
          (dolist (entry (reverse (workspace-frame-rects group
                                                          (region-x region)
                                                          (region-y region)
                                                          (region-width region)
                                                          (region-height region))))
            (destructuring-bind (frame frame-x frame-y frame-width frame-height) entry
              (when (and (member frame (workspace-floating-frames group) :test #'eq)
                         (<= frame-x x (+ frame-x frame-width))
                         (<= frame-y y (+ frame-y frame-height)))
                (return-from floating-frame-at
                  (list :frame frame :group group :region region
                        :rect (list frame-x frame-y frame-width frame-height))))))))))
  nil)

(defun floating-edges (rect x y)
  "The edges or corner of RECT the pointer at (X, Y) is close enough to resize from.

Returns a list of :LEFT, :RIGHT, :TOP and :BOTTOM; two of them is a corner.  The empty
list means the press moves the window instead.  A window narrower than twice the
tolerance matches both of its edges, which is harmless: the drag then resizes the whole
width."
  (destructuring-bind (rect-x rect-y width height) rect
    (let ((edges '()))
      (when (<= (abs (- x rect-x)) +floating-resize-tolerance+)
        (push :left edges))
      (when (<= (abs (- x (+ rect-x width))) +floating-resize-tolerance+)
        (push :right edges))
      (when (<= (abs (- y rect-y)) +floating-resize-tolerance+)
        (push :top edges))
      (when (<= (abs (- y (+ rect-y height))) +floating-resize-tolerance+)
        (push :bottom edges))
      (nreverse edges))))

(defclass floating-grab (cf.grab:grab)
  ((frame :initarg :frame :reader floating-grab-frame)
   (group :initarg :group :reader floating-grab-group)
   (region :initarg :region :reader floating-grab-region)
   (compositor :initarg :compositor :reader floating-grab-compositor)
   ;; :MOVE when the press was inside the window, :RESIZE when it was on an edge.
   (mode :initarg :mode :reader floating-grab-mode)
   (edges :initarg :edges :initform nil :reader floating-grab-edges)
   (start-x :initarg :start-x :reader floating-grab-start-x)
   (start-y :initarg :start-y :reader floating-grab-start-y)
   ;; The rectangle the drag started from, so the movement is applied to it each time
   ;; rather than accumulated: a lost motion event cannot leave the window drifting.
   (origin-rect :initarg :origin-rect :reader floating-grab-origin-rect))
  (:documentation
   "A drag of one floating window: its position when the press was inside it, its size
when the press was on an edge.

The grab writes the frame's rectangle and lays the screen out again, so the window's
place is model state that the next layout pass agrees with -- the same contract a
boundary drag has with a ratio.  There is nothing to commit on release: the rectangle
is the state.  It is not written to the state file, so a restart cascades the window
again (D156)."))

(defun move-floating-rect (rect dx dy region)
  "RECT moved by (DX, DY) on REGION, kept inside the region."
  (destructuring-bind (x y width height) rect
    (clamp-frame-rect (list (+ x dx) (+ y dy) width height)
                      (region-x region) (region-y region)
                      (region-width region) (region-height region))))

(defun resize-floating-rect (rect edges dx dy region)
  "RECT resized from EDGES by (DX, DY), with the opposite edges held still.

The edge or edges the drag started on follow the pointer; the others stay where they
were, so dragging the left edge moves the left side under the hand and lets the right
side alone.  The result stays inside REGION and no side goes below
+FLOATING-MINIMUM-SIZE+.  A drag that cannot move a side as far as the pointer asks
stops that side at the limit and lets the other axis keep following."
  (destructuring-bind (x y width height) rect
    (let* ((left (region-x region))
           (top (region-y region))
           (right (+ left (region-width region)))
           (bottom (+ top (region-height region)))
           (new-x x) (new-y y) (new-width width) (new-height height))
      (when (member :left edges)
        (setf new-x (max left (min (+ x dx) (+ x width (- +floating-minimum-size+))))
              new-width (- (+ x width) new-x)))
      (when (member :right edges)
        (setf new-width (max +floating-minimum-size+
                             (min (+ width dx) (- right x)))))
      (when (member :top edges)
        (setf new-y (max top (min (+ y dy) (+ y height (- +floating-minimum-size+))))
              new-height (- (+ y height) new-y)))
      (when (member :bottom edges)
        (setf new-height (max +floating-minimum-size+
                              (min (+ height dy) (- bottom y)))))
      (list new-x new-y new-width new-height))))

(defmethod cf.grab:grab-motion ((grab floating-grab) x y)
  "Move or resize the floating frame GRAB holds, and lay the screen out again."
  (let* ((rect (floating-grab-origin-rect grab))
         (dx (- x (floating-grab-start-x grab)))
         (dy (- y (floating-grab-start-y grab)))
         (region (floating-grab-region grab))
         (moved (if (eq (floating-grab-mode grab) :move)
                    (move-floating-rect rect dx dy region)
                    (resize-floating-rect rect (floating-grab-edges grab)
                                          dx dy region))))
    (setf (frame-rect (floating-grab-frame grab)) moved)
    (apply-layout (floating-grab-compositor grab))))

(defun begin-floating-grab (compositor floating x y)
  "Start moving or resizing the window FLOATING describes, with the pointer at (X, Y).

A press within +FLOATING-RESIZE-TOLERANCE+ of an edge or corner resizes from it, and a
press anywhere else inside the window moves it.  Returns the grab."
  (let* ((rect (getf floating :rect))
         (edges (floating-edges rect x y)))
    (cf:start-grab
     compositor
     (make-instance 'floating-grab
                    :frame (getf floating :frame)
                    :group (getf floating :group)
                    :region (getf floating :region)
                    :compositor compositor
                    :mode (if edges :resize :move)
                    :edges edges
                    :start-x x
                    :start-y y
                    :origin-rect rect))))

(defun floating-frame-of-client (compositor client)
  "The floating frame holding CLIENT, and the group and region it belongs to.

Returns three values: the frame, or NIL when the client is tiled or not placed; the
group; the region.  Every group of every region is searched, not only the selected
ones, because a client that asked to move is on screen but the model does not have to
agree about which group is showing to say where it lives."
  (dolist (output (compositor-outputs compositor))
    (dolist (region (region-leaves (first (output-regions output))))
      (dolist (group (coerce (region-groups region) 'list))
        (let ((frame (workspace-frame-of group client)))
          (when (and frame
                     (member frame (workspace-floating-frames group) :test #'eq))
            (return-from floating-frame-of-client
              (values frame group region)))))))
  nil)

(defun coppice-compositor-of-grab (grab)
  "The coppice compositor owning GRAB, or NIL when another system's compositor does.

The framework's move and resize grabs are used by every compositor built on it --
tinywl, the framework's own tests -- so the write-back that ends a drag must answer only
for a compositor whose windows are coppice's regions and frames."
  (let ((compositor (cf.grab:grab-owner grab)))
    (and (typep compositor 'coppice-compositor) compositor)))

(defun client-of-node (node)
  "The surface drawn by scene NODE, or NIL when NODE is not a client's buffer."
  (and (typep node 'scene:buffer-node) (scene:buffer-node-surface node)))

(defun commit-floating-rect (compositor client rect)
  "Set the floating frame holding CLIENT to RECT, clamped inside its region, or do nothing.

This is how a drag that the framework ran ends in the model: the grab moved a scene node,
and a floating window's place is the frame's rectangle, so the node becomes the rectangle
rather than the next layout pass undoing the move.  A tiled client has no floating frame,
so nothing is committed and the layout pass is what puts it back where the arrangement
says.  Returns the frame it wrote, or NIL."
  (multiple-value-bind (frame group region) (floating-frame-of-client compositor client)
    (declare (ignore group))
    (when frame
      (setf (frame-rect frame)
            (clamp-frame-rect rect
                              (region-x region) (region-y region)
                              (region-width region) (region-height region))))))

(defmethod cf.grab:grab-ended :after ((grab cf.grab:move-grab) reason)
  "A client-requested move of a floating window becomes the frame's rectangle.

A client moves itself with xdg_toplevel.move from a title bar it drew, and the framework
runs that as a move grab on the scene node.  For a floating window the node's position is
not the state -- the frame's rectangle is -- so the drag is written back here; a tiled
window is arranged by its layout, which the layout pass restores.  A move that was
superseded commits what it had done rather than losing it, so REASON is not consulted."
  (declare (ignore reason))
  (let ((compositor (coppice-compositor-of-grab grab))
        (node (cf.grab:grab-node grab)))
    (when compositor
      (let ((client (client-of-node node)))
        (when client
          (multiple-value-bind (frame group region)
              (floating-frame-of-client compositor client)
            (declare (ignore group region))
            (when frame
              (let ((rect (frame-rect frame)))
                (commit-floating-rect compositor client
                                      (list (scene:node-x node) (scene:node-y node)
                                            (third rect) (fourth rect))))))))
      (apply-layout compositor)
      (update-cursor-shape compositor))))

(defmethod cf.grab:grab-ended :after ((grab cf.grab:resize-grab) reason)
  "A client-requested resize of a floating window becomes the frame's rectangle.

The size is the one the drag asked for, which the grab has already sent as a configure;
the client's own buffer may still be on its way, and the frame's rectangle is what the
next layout pass asks for.  A tiled window is put back by the layout pass as above."
  (declare (ignore reason))
  (let ((compositor (coppice-compositor-of-grab grab))
        (node (cf.grab:grab-node grab)))
    (when compositor
      (let ((client (client-of-node node)))
        (when client
          (commit-floating-rect compositor client
                                (list (scene:node-x node) (scene:node-y node)
                                      (cf.grab:resize-grab-requested-width grab)
                                      (cf.grab:resize-grab-requested-height grab)))))
      (apply-layout compositor)
      (update-cursor-shape compositor))))

;;; ---------------------------------------------------------------------------
;;; What the pointer looks like
;;;
;; A ring around a line or a window edge is a promise about the next press, so the picture
;; is chosen from the same hit tests the press uses: no second idea of where a boundary is.
;; ---------------------------------------------------------------------------

(defun cursor-shape-at (compositor x y)
  "The shape the pointer should have at (X, Y): the gesture under it, or :ARROW.

A floating window is over the tiles, so its edges are asked first: a corner is a diagonal
arrow, one edge its axis, and the body of the window the four-way move arrow.  A boundary
line is a resize arrow on its axis.  Anything else is the arrow, because the press there
belongs to the client."
  (let ((floating (floating-frame-at compositor x y)))
    (if floating
        (cursor-shape-for-edges (floating-edges (getf floating :rect) x y))
        (let ((boundary (boundary-at compositor x y)))
          (if boundary
              (cursor-shape-for-axis (getf boundary :axis))
              :arrow)))))

(defun update-cursor-shape (compositor)
  "Show the shape the gesture under the pointer would use, and return it.

The gesture needs the modifier (D150, D158), so a shape is shown only while it is held: a
resize arrow without the modifier would promise a press that the client receives.  Nothing
happens when nothing is under the pointer, which is the arrow."
  (set-cursor-shape (if (drag-modifier-p compositor)
                        (cursor-shape-at compositor
                                         (cf:compositor-cursor-x compositor)
                                         (cf:compositor-cursor-y compositor))
                        :arrow)
                    compositor))

(defmethod cf:on-pointer-motion ((compositor coppice-compositor))
  "A motion over a boundary or a floating edge shows what the press would do.

The shape is decided before the seat hears the motion, so the picture and the hit test
that a press would use are the same arithmetic.  The keys decide the modifier, and a
modifier pressed while the pointer rests does not reach here: the shape changes on the
next motion, which is the event a person produces before pressing anyway."
  (update-cursor-shape compositor))

(defmethod cf.grab:grab-motion :before ((grab boundary-grab) x y)
  "A boundary drag keeps its arrow while the button is down, modifier or no modifier."
  (declare (ignore x y))
  (set-cursor-shape (cursor-shape-for-axis (getf (boundary-grab-boundary grab) :axis))
                    (boundary-grab-compositor grab)))

(defmethod cf.grab:grab-motion :before ((grab floating-grab) x y)
  "A floating drag keeps the shape it started with: the move arrow or the corner's."
  (declare (ignore x y))
  (set-cursor-shape (if (eq (floating-grab-mode grab) :move)
                        :move
                        (cursor-shape-for-edges (floating-grab-edges grab)))
                    (floating-grab-compositor grab)))

(defmethod cf.grab:grab-ended :after ((grab boundary-grab) reason)
  "When a boundary drag ends, the pointer goes back to what it is over now.

The release is consumed by the grab, so ON-POINTER-BUTTON never sees it; this is where
the arrow, or the shape the pointer would have without a drag, comes back."
  (declare (ignore reason))
  (update-cursor-shape (boundary-grab-compositor grab)))

(defmethod cf.grab:grab-ended :after ((grab floating-grab) reason)
  "A floating drag's release asks the pointer what it is over, like a boundary's."
  (declare (ignore reason))
  (update-cursor-shape (floating-grab-compositor grab)))

(defmethod cf:on-pointer-button ((compositor coppice-compositor) button state)
  "Super and the left button drag a floating window or a boundary; everything else is the client's.

A press on a floating window moves it, or resizes it from the edge or corner it landed
on; a floating window is drawn over the tiles, so it hears the press before a boundary
line behind it does.  A press on a boundary line resizes the two sides as before.  The
press that starts a drag is consumed, and so is the release: the grab owns the pointer
until then, which is why a client never sees a press it should not act on.  A press that
is on neither, or without the modifier, takes the framework's path -- focus what is
under the pointer and let the client hear the click.  A drag-and-drop in flight owns the
pointer, so the press belongs to the drag that is carrying something."
  (prog1
      (if (and (eq button :left) (eq state :pressed)
               (not (srv:data-drag-active-p (cf:compositor-seat compositor)))
               (drag-modifier-p compositor))
          (let* ((x (cf:compositor-cursor-x compositor))
                 (y (cf:compositor-cursor-y compositor))
                 (floating (floating-frame-at compositor x y)))
            (cond
              (floating (begin-floating-grab compositor floating x y) t)
              (t
               (let ((boundary (boundary-at compositor x y)))
                 (if boundary
                     (progn (begin-boundary-grab compositor boundary x y) t)
                     (call-next-method))))))
          (call-next-method))
    ;; A release ends the drag, so the picture goes back to what the pointer is over now;
    ;; a press that started a drag keeps the shape it started with.
    (when (eq state :released)
      (update-cursor-shape compositor))))

(defun end-grab (&optional (compositor *compositor*))
  "End the pointer interaction COMPOSITOR is in and return true when one ended.

This is the command a binding gives a drag a way out of, because the default bindings
leave Escape to the clients:
(bind \"Super+Escape\" (end-grab)).  It ends any grab, not only a boundary drag, since
cancelling the mouse is what a person means by it."
  (and compositor (cf:end-active-grab compositor :reason :requested)))
