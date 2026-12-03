;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Layouts: where the windows of a workspace go.
;;;;
;;;; A layout turns an ordered list of windows into rectangles inside an output.
;;;; It is geometry and nothing else: no scene node is moved and no client is asked
;;;; for a size here, so the arithmetic can be tested on numbers alone.
;;;; WORKSPACE.lisp applies the rectangles to the scene.
;;;;
;;;; The first layout is master and stack: the first MASTER-COUNT windows form a
;;;; column on the left, and the rest are stacked in a column on the right.

(in-package #:cl-user)

(in-package #:coppice)

(defclass layout ()
  ()
  (:documentation
   "A rule that divides an output among the windows of one workspace.

LAYOUT-RECTANGLES is the whole interface.  A layout carries its own parameters as
slots, so changing a workspace's layout is changing one object rather than a global
setting, and two outputs may run different rules at the same time."))

(defclass master-stack (layout)
  ((master-count :initarg :master-count :initform 1 :accessor master-count)
   (master-ratio :initarg :master-ratio :initform 0.55 :accessor master-ratio)
   (gap :initarg :gap :initform 0 :accessor layout-gap)
   (margin :initarg :margin :initform 0 :accessor layout-margin))
  (:documentation
   "A column of masters on the left and a stack of the rest on the right.

MASTER-COUNT is how many windows the master column holds, and stops at the number of
windows there are: a workspace with one window is one full-height column, whatever
the count says.  MASTER-RATIO is the master column's share of the width, between 0
and 1, and applies only while a stack exists.  GAP is the space between neighbouring
tiles, and MARGIN is the space between the outer tiles and the output's edge."))

(defun make-master-stack-layout (&key (master-count 1) (master-ratio 0.55)
                                      (gap 0) (margin 0))
  "A master-and-stack layout with the given parameters.

MASTER-COUNT defaults to 1 and must be at least 1.  MASTER-RATIO defaults to 0.55 and
is clamped to the range 0.1 to 0.9, which keeps both columns usable at any output
size.  GAP and MARGIN default to 0 and must not be negative.  Returns the layout."
  (unless (and (integerp master-count) (plusp master-count))
    (error "MASTER-COUNT must be a positive integer, not ~S" master-count))
  (unless (and (numberp gap) (not (minusp gap)) (integerp gap))
    (error "GAP must be a non-negative integer, not ~S" gap))
  (unless (and (integerp margin) (not (minusp margin)))
    (error "MARGIN must be a non-negative integer, not ~S" margin))
  (make-instance 'master-stack
                 :master-count master-count
                 :master-ratio (max 0.1 (min 0.9 master-ratio))
                 :gap gap
                 :margin margin))

(defun tile-sizes (length count gap)
  "COUNT sizes that fill LENGTH with GAP between neighbours.

The sizes are as equal as integer arithmetic allows: every tile but the last gets
the base size, and the last takes what is left, so the tiles end exactly at the far
edge instead of a few pixels short.  Returns a list of COUNT positive integers, or
NIL when COUNT is zero."
  (when (plusp count)
    (let* ((inner (max count (- length (* gap (1- count)))))
           (base (max 1 (floor inner count)))
           (last (max 1 (- inner (* base (1- count))))))
      (loop for index below count
            collect (if (= index (1- count)) last base)))))

(defgeneric layout-rectangles (layout width height count)
  (:documentation
   "The rectangles LAYOUT gives COUNT windows in a WIDTH by HEIGHT output.

Returns a list of (X Y WIDTH HEIGHT) in window order: the first rectangle is the
first window's slot.  A count of zero returns NIL."))

(defmethod layout-rectangles ((layout master-stack) width height count)
  "Lay COUNT windows out in a master column and a stack column.

WIDTH and HEIGHT are the output's size in layout coordinates.  The first
MASTER-COUNT windows fill the master column from the top down; the remaining windows
fill the stack column beside it.  With no stack the master column takes the whole
width, and MASTER-RATIO has no effect.  Returns the list of (X Y WIDTH HEIGHT)
rectangles described by LAYOUT-RECTANGLES."
  (when (plusp count)
    (let* ((margin (layout-margin layout))
           (gap (layout-gap layout))
           (available-width (max 1 (- width (* 2 margin))))
           (available-height (max 1 (- height (* 2 margin))))
           (masters (min (master-count layout) count))
           (stacked (- count masters))
           (columns (if (plusp stacked) 2 1))
           (inner-width (max 1 (- available-width (* gap (1- columns)))))
           (master-width (if (= columns 2)
                             (max 1 (min (1- inner-width)
                                         (floor (* inner-width (master-ratio layout)))))
                             inner-width))
           (stack-width (if (= columns 2) (- inner-width master-width) 0))
           (rectangles '()))
      (loop with x = margin
            with y = margin
            for tile-height in (tile-sizes available-height masters gap)
            do (push (list x y master-width tile-height) rectangles)
               (incf y (+ tile-height gap)))
      (loop with x = (+ margin master-width gap)
            with y = margin
            for tile-height in (tile-sizes available-height stacked gap)
            do (push (list x y stack-width tile-height) rectangles)
               (incf y (+ tile-height gap)))
      (nreverse rectangles))))
