;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Master and stack: a column of masters on the left, a stack of the rest on the right.
;;;;
;;;; The frames are taken in layout order and tiled in two columns, so the group's frame
;;;; tree is irrelevant here: a hand-made split does not survive a switch to this layout,
;;;; which is the price of a layout that arranges by position rather than by structure.
;;;; An empty frame takes a slot like any other, which is what lets a user lay out slots
;;;; before launching anything.

(in-package #:cl-user)

(in-package #:coppice)

(defclass master-stack (layout)
  ((master-count :initarg :master-count :initform 1 :accessor master-count)
   (master-ratio :initarg :master-ratio :initform 0.55 :accessor master-ratio))
  (:documentation
   "A column of masters on the left and a stack of the rest on the right.

MASTER-COUNT is how many frames the master column holds, and stops at the number of
frames there are: a group with one frame is one full-height column, whatever the count
says.  MASTER-RATIO is the master column's share of the width, between 0 and 1, and
applies only while a stack exists."))

(defun make-master-stack-layout (&key (master-count 1) (master-ratio 0.55)
                                      (gap 0) (margin 0))
  "A master-and-stack layout with the given parameters.

MASTER-COUNT defaults to 1 and must be at least 1.  MASTER-RATIO defaults to 0.55 and
is clamped to the range 0.1 to 0.9, which keeps both columns usable at any region
size.  GAP and MARGIN default to 0 and must not be negative.  Returns the layout."
  (unless (and (integerp master-count) (plusp master-count))
    (error "MASTER-COUNT must be a positive integer, not ~S" master-count))
  (unless (and (numberp gap) (not (minusp gap)) (integerp gap))
    (error "GAP must be a non-negative integer, not ~S" gap))
  (unless (and (integerp margin) (not (minusp margin)))
    (error "MARGIN must be a non-negative integer, not ~S" margin))
  (make-instance 'master-stack
                 :name :master
                 :master-count master-count
                 :master-ratio (max 0.1 (min 0.9 master-ratio))
                 :gap gap
                 :margin margin))

(defun master-stack-rects (layout x y width height count)
  "COUNT rectangles in the master and stack columns inside X, Y, WIDTH, HEIGHT.

This is the arithmetic behind both LAYOUT-RECTANGLES and LAYOUT-FRAME-RECTS, written
once so a count and a frame list cannot disagree."
  (when (plusp count)
    (multiple-value-bind (x y width height)
        (inset-rect x y width height (layout-margin layout))
      (let* ((gap (layout-gap layout))
             (masters (min (master-count layout) count))
             (stacked (- count masters))
             (columns (if (plusp stacked) 2 1))
             (inner-width (max 1 (- width (* gap (1- columns)))))
             (master-width (if (= columns 2)
                               (max 1 (min (1- inner-width)
                                           (floor (* inner-width (master-ratio layout)))))
                               inner-width))
             (stack-width (if (= columns 2) (- inner-width master-width) 0))
             (rectangles '()))
        (loop with column-x = x
              with column-y = y
              for tile-height in (tile-sizes height masters gap)
              do (push (list column-x column-y master-width tile-height) rectangles)
                 (incf column-y (+ tile-height gap)))
        (loop with column-x = (+ x master-width gap)
              with column-y = y
              for tile-height in (tile-sizes height stacked gap)
              do (push (list column-x column-y stack-width tile-height) rectangles)
                 (incf column-y (+ tile-height gap)))
        (nreverse rectangles)))))

(defmethod layout-rectangles ((layout master-stack) width height count)
  "Lay COUNT windows out in a master column and a stack column.

WIDTH and HEIGHT are the region's size in layout coordinates.  The first
MASTER-COUNT windows fill the master column from the top down; the remaining windows
fill the stack column beside it.  With no stack the master column takes the whole
width, and MASTER-RATIO has no effect.  Returns the list of (X Y WIDTH HEIGHT)
rectangles described by LAYOUT-RECTANGLES."
  (master-stack-rects layout 0 0 width height count))

(defmethod layout-frame-rects ((layout master-stack) group x y width height)
  "Tile GROUP's frames in a master column and a stack column inside the region.

The frames are taken in layout order, so the tree's shape does not matter; an empty
frame takes a slot like any other, which is what lets a user arrange slots before
launching anything."
  (let ((frames (container-frames (workspace-frames group))))
    (pair-frames-with-rects
     frames
     (master-stack-rects layout x y width height (length frames)))))

(define-layout :master (options)
  "Masters on the left, a stack on the right (:MASTER and :MASTER-STACK)."
  (make-master-stack-layout :master-count (getf options :master-count 1)
                            :master-ratio (getf options :master-ratio 0.55)
                            :gap (getf options :gaps 0)
                            :margin (getf options :margin 0)))

(define-layout :master-stack (options)
  "Masters on the left, a stack on the right (:MASTER and :MASTER-STACK)."
  (make-master-stack-layout :master-count (getf options :master-count 1)
                            :master-ratio (getf options :master-ratio 0.55)
                            :gap (getf options :gaps 0)
                            :margin (getf options :margin 0)))
