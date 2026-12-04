;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Dragging a line the arrangement is divided by.
;;;;
;;;; Two things are draggable, and they are the two the model can answer for:
;;;;
;;;;   A REGION SPLIT divides the screen, so every layout respects it: change its ratio
;;;;   and each side's layout divides the smaller rectangle by its own rule.
;;;;
;;;;   A FRAME SPLIT is an arrangement inside one group, so the policy says where its
;;;;   lines are -- LAYOUT-BOUNDARIES (D151).  Dwindle's lines are its tree's splits;
;;;;   master and stack tile by position and answer NIL, which is why dragging a line
;;;;   that policy would ignore is not offered.
;;;;
;;;; Enumerating both through the same description keeps one hit test and one grab: a
;;;; boundary is a line (its axis, its position, its own extent) and a ratio to write
;;;; (the span it divides and what object owns the value).  A region split's span is
;;;; its rectangle; a frame split's is the space its parent gave it, which is the same
;;;; arithmetic the layout used to draw it.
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
  "Move BOUNDARY to COORDINATE and return the ratio it now has.

A region split is resized after its ratio changes, because its children's rectangles are
derived from it.  A frame split only records the ratio: the layout recomputes every
rectangle from the tree, so there is nothing to derive here."
  (let ((ratio (boundary-ratio boundary coordinate))
        (target (getf boundary :target)))
    (ecase (getf boundary :kind)
      (:region-split
       (setf (region-split-ratio target) ratio)
       (region-resize target (region-x target) (region-y target)
                      (region-width target) (region-height target)))
      (:frame-split
       (setf (split-ratio target) ratio)))
    ratio))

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
   "A drag of one boundary: a region split's line or a frame split's.

The grab holds the boundary description, the compositor, and the pointer's offset from
the line.  Every motion writes the new ratio through RESIZE-BOUNDARY and lays the screen
out again, so the window keeps up with the mouse; there is nothing to commit when the
button is released, because the ratio *is* the state.  A region split's ratio is not
written to the state file (a region tree is configuration, D143) and a frame split's
lives in the group's frame tree, which is the group's own arrangement."))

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
