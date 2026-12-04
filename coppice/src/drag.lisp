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

(defmethod cf:on-pointer-button ((compositor coppice-compositor) button state)
  "Super and the left button on a boundary drag it; everything else is the client's.

The press that starts a drag is consumed, and so is the release: the grab owns the
pointer until then, which is why a client never sees a press it should not act on.  A
press that is not on a boundary, or without the modifier, takes the framework's path --
focus what is under the pointer and let the client hear the click.  A drag-and-drop in
flight owns the pointer, so the press belongs to the drag that is carrying something."
  (if (and (eq button :left) (eq state :pressed)
           (not (srv:data-drag-active-p (cf:compositor-seat compositor)))
           (drag-modifier-p compositor))
      (let* ((x (cf:compositor-cursor-x compositor))
             (y (cf:compositor-cursor-y compositor))
             (boundary (boundary-at compositor x y)))
        (if boundary
            (progn (begin-boundary-grab compositor boundary x y) t)
            (call-next-method)))
      (call-next-method)))

(defun end-grab (&optional (compositor *compositor*))
  "End the pointer interaction COMPOSITOR is in and return true when one ended.

This is the command a binding gives a drag a way out of, because the default bindings
leave Escape to the clients:
(bind \"Super+Escape\" (end-grab)).  It ends any grab, not only a boundary drag, since
cancelling the mouse is what a person means by it."
  (and compositor (cf:end-active-grab compositor :reason :requested)))
