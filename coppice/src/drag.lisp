;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Dragging a boundary between two regions.
;;;;
;;;; A region split is the one boundary in the model that is the model's business: every
;;;; layout respects it, because the layout of a region is handed the rectangle the split
;;;; gave it.  So the gesture is a grab that changes one REGION-SPLIT's ratio, and the
;;;; layouts do the rest -- a dwindle half and a floating half both get narrower together.
;;;;
;;;; A frame split's ratio is not dragged here, and the reason is a property of the
;;;; design rather than an omission: a frame split is an arrangement inside one group, and
;;;; whether it means anything is the layout policy's answer -- dwindle divides by it,
;;;; master and stack tile by position and ignore it.  Dragging a line that most policies
;;;; would ignore needs a fourth question for the protocol (where may this layout be
;;;; dragged?) and belongs with it, not before it.
;;;;
;;;; The gesture is Super and the left button on a boundary, within a few pixels.  A
;;;; modifier is required because a boundary is a line between two clients rather than a
;;;; gap (a split has no gap, D143), so without one the press belongs to the client whose
;;;; rectangle it is on -- and a compositor that takes those presses silently is a
;;;; compositor whose windows cannot be clicked at their edges.

(in-package #:cl-user)

(in-package #:coppice)

(defparameter +boundary-tolerance+ 5
  "How far from a split's boundary a press still grabs it, in layout pixels.")

(defun drag-modifier-p (&optional (compositor *compositor*))
  "True when the modifier that turns a press into a boundary drag is held.

Super, because the default bindings use Alt and a pointer gesture should not share a
modifier with the keys that walk windows and groups."
  (and compositor
       (logtest input:+modifier-mod4+
                (input:modifiers-depressed (cf:compositor-modifiers compositor)))))

(defun region-splits (node)
  "Every split of NODE, in layout order."
  (if (typep node 'region-split)
      (cons node (append (region-splits (region-first node))
                         (region-splits (region-second node))))
      '()))

(defun split-boundary (split)
  "The line between SPLIT's two sides, as four values.

Returns the boundary's X, its Y, how far it runs, and its axis: :X for a row split,
whose boundary is a vertical line, and :Y for a column split, whose boundary is a
horizontal one.  The position comes from the first side's own rectangle rather than
from the ratio, so the line is exactly where the arithmetic that drew it put it."
  (let ((first (region-first split)))
    (ecase (region-split-direction split)
      (:row (values (+ (region-x first) (region-width first))
                    (region-y split)
                    (region-height split)
                    :x))
      (:column (values (region-x split)
                       (+ (region-y first) (region-height first))
                       (region-width split)
                       :y)))))

(defun split-boundary-distance (split x y)
  "How far (X, Y) is from SPLIT's boundary, or NIL when it is not beside it.

Beside means within the split's own extent along the boundary, so a press next to one
half of a nested division does not grab the outer line."
  (multiple-value-bind (boundary-x boundary-y length axis)
      (split-boundary split)
    (ecase axis
      (:x (and (<= boundary-y y (+ boundary-y length))
               (abs (- x boundary-x))))
      (:y (and (<= boundary-x x (+ boundary-x length))
               (abs (- y boundary-y)))))))

(defun split-at (compositor x y)
  "The split of COMPOSITOR whose boundary is at (X, Y), or NIL.

The nearest boundary within +BOUNDARY-TOLERANCE+ wins, so a press near a corner where
an outer and an inner division meet moves the inner one -- the line a person aiming
there meant."
  (let ((best nil)
        (best-distance (1+ +boundary-tolerance+)))
    (dolist (output (compositor-outputs compositor))
      (dolist (split (region-splits (first (output-regions output))))
        (let ((distance (split-boundary-distance split x y)))
          (when (and distance (< distance best-distance))
            (setf best split
                  best-distance distance)))))
    best))

;;; ---------------------------------------------------------------------------
;;; The grab
;;; ---------------------------------------------------------------------------

(defclass split-grab (cf.grab:grab)
  ((split :initarg :split :reader split-grab-split)
   (compositor :initarg :compositor :reader split-grab-compositor)
   ;; How far the pointer was from the boundary when the drag began.  Kept so the
   ;; boundary follows the pointer's *movement*: a press five pixels off the line does
   ;; not jump the line five pixels on the first motion.
   (offset :initarg :offset :reader split-grab-offset))
  (:documentation
   "A drag of one region split's boundary.

The grab holds the split and the compositor, and remembers the pointer's offset from
the boundary.  Every motion writes the new ratio onto the split and resizes the tree,
so the window keeps up with the mouse; there is nothing to commit when the button is
released, because the ratio *is* the state.  The ratio survives until the session ends
and is not written to the state file: a region tree is configuration (D143), and where
a person put a boundary lasts as long as the arrangement it belongs to."))

(defun split-grab-ratio (grab coordinate)
  "The ratio GRAB's split gets when the pointer is at COORDINATE on its axis.

COORDINATE is the pointer's X for a row split and its Y for a column split.  The result
is clamped to the range a split may have, so a drag past an edge stops at a sliver
rather than turning a region inside out."
  (let* ((split (split-grab-split grab))
         (row (eq (region-split-direction split) :row))
         (origin (if row (region-x split) (region-y split)))
         (extent (max 1 (if row (region-width split) (region-height split))))
         (ratio (/ (- coordinate (split-grab-offset grab) origin) extent)))
    (max 0.05 (min 0.95 (coerce ratio 'single-float)))))

(defmethod cf.grab:grab-motion ((grab split-grab) x y)
  "Move the boundary GRAB holds to the pointer, and lay the screen out again."
  (let* ((split (split-grab-split grab))
         (row (eq (region-split-direction split) :row))
         (coordinate (if row x y)))
    (setf (region-split-ratio split) (split-grab-ratio grab coordinate))
    (region-resize split (region-x split) (region-y split)
                   (region-width split) (region-height split))
    (apply-layout (split-grab-compositor grab))))

(defun begin-split-grab (compositor split x y)
  "Start dragging SPLIT's boundary, with the pointer at (X, Y), and return the grab."
  (multiple-value-bind (boundary-x boundary-y length axis)
      (split-boundary split)
    (declare (ignore length))
    (let* ((row (eq axis :x))
           (boundary (if row boundary-x boundary-y))
           (pointer (if row x y)))
      (cf:start-grab
       compositor
       (make-instance 'split-grab
                      :split split
                      :compositor compositor
                      :offset (- pointer boundary))))))

(defmethod cf:on-pointer-button ((compositor coppice-compositor) button state)
  "Super and the left button on a split boundary drags it; everything else is the client's.

The press that starts a drag is consumed, and so is the release: the grab owns the
pointer until then, which is why a client never sees a press it should not act on.  A
press that is not on a boundary, or without the modifier, takes the framework's path --
focus what is under the pointer and let the client hear the click."
  (if (and (eq button :left) (eq state :pressed)
           ;; A drag-and-drop in flight owns the pointer: the press belongs to the drag
           ;; that is carrying something, not to a line the pointer happens to cross.
           (not (srv:data-drag-active-p (cf:compositor-seat compositor)))
           (drag-modifier-p compositor))
      (let* ((x (cf:compositor-cursor-x compositor))
             (y (cf:compositor-cursor-y compositor))
             (split (split-at compositor x y)))
        (if split
            (progn (begin-split-grab compositor split x y) t)
            (call-next-method)))
      (call-next-method)))

(defun end-grab (&optional (compositor *compositor*))
  "End the pointer interaction COMPOSITOR is in and return true when one ended.

This is the command a binding gives a drag a way out of, because the default bindings
leave Escape to the clients:
(bind \"Super+Escape\" (end-grab)).  It ends any grab, not only a boundary drag, since
cancelling the mouse is what a person means by it."
  (and compositor (cf:end-active-grab compositor :reason :requested)))
