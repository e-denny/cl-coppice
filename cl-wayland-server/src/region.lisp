;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; wl_region: a set of rectangles with real union and difference.
;;;;
;;;; A region describes the opaque or the input part of a surface.  A compositor
;;;; culls what an opaque region covers and hit-tests an input region, so the
;;;; set arithmetic has to mean what the client asked for:
;;;;
;;;;   add      union: the new rectangle joins the list and the old ones stay
;;;;   subtract difference: every stored rectangle is clipped against the
;;;;            removed one, which can break it into up to four pieces
;;;;
;;;; Three rules keep the representation honest:
;;;;
;;;;   The stored rectangles may overlap or touch.  The protocol defines only
;;;;   the area, so a reader asks REGION-CONTAINS-P or walks REGION-RECTANGLES
;;;;   instead of taking the first rectangle as the whole region.
;;;;
;;;;   A degenerate rectangle (width or height <= 0) covers no area.  The
;;;;   protocol has no error for one, so it is ignored rather than refused.
;;;;
;;;;   The surface copies the rectangle list out when a request sets the region,
;;;;   because the client is free to destroy the wl_region immediately after.

(in-package #:wayland.server)

;;; ---------------------------------------------------------------------------
;;; Rectangle arithmetic
;;; ---------------------------------------------------------------------------

(defun rectangle-area-positive-p (rectangle)
  (destructuring-bind (x y width height) rectangle
    (declare (ignore x y))
    (and (plusp width) (plusp height))))

(defun rectangle-difference (rectangle cut)
  "Remove CUT from RECTANGLE and return the remaining area as a list.

RECTANGLE and CUT are (X Y WIDTH HEIGHT) lists, and the result holds zero to
four rectangles in that same form: the pieces to the left, to the right, above
and below the overlap.  The list is empty when CUT covers RECTANGLE whole, and
holds RECTANGLE itself when the two do not overlap.  RECTANGLE is not modified;
the caller owns the list."
  (destructuring-bind (x y width height) rectangle
    (destructuring-bind (cx cy cwidth cheight) cut
      (let ((x-end (+ x width))
            (y-end (+ y height))
            (cx-end (+ cx cwidth))
            (cy-end (+ cy cheight)))
        (let ((left (max x cx))
              (top (max y cy))
              (right (min x-end cx-end))
              (bottom (min y-end cy-end)))
          (if (or (>= left right) (>= top bottom))
              (list rectangle)                  ; no overlap: survives whole
              (let ((pieces '()))
                ;; The four slabs around the overlap; a slab with no area is
                ;; skipped.
                (when (> left x)
                  (push (list x y (- left x) height) pieces))
                (when (> x-end right)
                  (push (list right y (- x-end right) height) pieces))
                (when (> top y)
                  (push (list left y (- right left) (- top y)) pieces))
                (when (> y-end bottom)
                  (push (list left bottom (- right left) (- y-end bottom)) pieces))
                (nreverse pieces))))))))

;;; ---------------------------------------------------------------------------
;;; The operations
;;; ---------------------------------------------------------------------------

(defun region-add-rectangle (region rectangle)
  "Union: make RECTANGLE part of REGION's area.

RECTANGLE is (X Y WIDTH HEIGHT).  The rectangle is pushed onto the region's list
and the stored rectangles are left as they are, so the list can end up with
overlapping or adjacent rectangles; that is legal, because only the area is
defined.  A rectangle whose width or height is not positive covers nothing and
is ignored.  REGION is modified and returned."
  (when (rectangle-area-positive-p rectangle)
    (push rectangle (region-rects region)))
  region)

(defun region-subtract-rectangle (region rectangle)
  "Difference: drop the part of REGION that RECTANGLE covers.

RECTANGLE is (X Y WIDTH HEIGHT).  Each stored rectangle is clipped against it on
its own (RECTANGLE-DIFFERENCE) and can break into up to four pieces, so the list
grows; the area is exact and the rectangle count is not minimal.  A rectangle
whose width or height is not positive covers nothing, and the region is left
untouched.  REGION is modified and returned."
  (when (rectangle-area-positive-p rectangle)
    (setf (region-rects region)
          (loop for existing in (region-rects region)
                append (rectangle-difference existing rectangle))))
  region)

(defun region-empty-p (region)
  (null (region-rects region)))

(defun region-contains-p (region x y)
  "Return true when the point (X, Y) lies inside REGION's area.

X and Y are surface-local coordinates.  The test is half-open, as every
rectangle in the protocol is: a rectangle ten wide starting at x = 0 contains
x = 0 through 9 and not 10.  This is the question hit testing asks of an input
region.  Each stored rectangle is tried in turn, so the cost is linear in the
number of rectangles, and a rectangle with a non-positive width or height
contains nothing."
  (loop for (rx ry width height) in (region-rects region)
        thereis (and (<= rx x) (< x (+ rx width))
                     (<= ry y) (< y (+ ry height)))))

(defun region-rectangles (region)
  "Return a copy of REGION's rectangles that outlives REGION.

The result is a new list of the same (X Y WIDTH HEIGHT) lists, which the caller
may keep: no operation mutates a rectangle in place, so the copy stays valid
once the region is destroyed.  This is what the surface stores when a request
sets an opaque or input region, since the client may destroy the wl_region as
soon as the request has been sent.  The result is NIL for an empty region."
  (copy-list (region-rects region)))

;;; ---------------------------------------------------------------------------
;;; wl_compositor.create_region
;;; ---------------------------------------------------------------------------

(defmethod wl-compositor.create-region ((compositor compositor))
  (let ((region (allocate-resource (resource-client compositor)
                                   (resolve-interface "wl_region")
                                   :version (resource-version compositor)
                                   :class 'region
                                   :destroy-function #'destroy-region)))
    (log-message :debug "client ~D: region ~D created"
                 (client-id (resource-client compositor)) (resource-id region))
    region))

(defun destroy-region (region)
  (setf (region-rects region) nil)
  nil)

;;; ---------------------------------------------------------------------------
;;; wl_region
;;; ---------------------------------------------------------------------------

(defmethod wl-region.add ((region region) x y width height)
  (region-add-rectangle region (list x y width height)))

(defmethod wl-region.subtract ((region region) x y width height)
  (region-subtract-rectangle region (list x y width height)))

(defmethod wl-region.destroy ((region region))
  (destroy-resource region))
