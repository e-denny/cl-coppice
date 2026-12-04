;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Layouts: where the frames of a group go.
;;;;
;;;; A layout turns the frames of one group into rectangles inside a region.  It is
;;;; geometry and nothing else: no scene node is moved and no client is asked for a
;;;; size here, so the arithmetic can be tested on numbers alone.  WORKSPACE.lisp
;;;; applies the rectangles to the scene.
;;;;
;;;; A region is a rectangle of an output, not the whole output, so the same layout
;;;; can run in half a screen while another runs in the other half.  Three layouts
;;;; exist: MASTER-STACK tiles the frames in two columns, DWINDLE follows the frame
;;;; tree's own splits (which is how a user divides space by hand), and FLOATING
;;;; uses each frame's remembered rectangle.

(in-package #:cl-user)

(in-package #:coppice)

(defclass layout ()
  ((gap :initarg :gap :initform 0 :accessor layout-gap)
   (margin :initarg :margin :initform 0 :accessor layout-margin))
  (:documentation
   "A rule that divides a region among the frames of one group.

LAYOUT-FRAME-RECTS is the whole interface.  A layout carries its own parameters as
slots, so changing a region's layout is changing one object rather than a global
setting, and two regions may run different rules at the same time.  GAP is the space
between neighbouring frames and MARGIN the space between the outer frames and the
region's edge; both default to 0."))

(defgeneric layout-frame-rects (layout container x y width height)
  (:documentation
   "The rectangle each frame of CONTAINER gets inside X, Y, WIDTH, HEIGHT.

Returns a list of (FRAME X Y WIDTH HEIGHT), one per frame, in layout order.  The
rectangles are the layout's whole answer; nothing is applied here."))

(defgeneric layout-insertion (layout)
  (:documentation
   "How a client that arrives with no frame named is placed, as a keyword.

:COLUMN appends a new frame in layout order, :SPLIT divides the focused frame's space
with the newcomer, and :FLOAT gives the newcomer its own rectangle.  The default is
:COLUMN, which is what a tiling layout wants."))

(defmethod layout-insertion ((layout layout))
  :column)

;;; ---------------------------------------------------------------------------
;;; Shared arithmetic
;;; ---------------------------------------------------------------------------

(defun inset-rect (x y width height margin)
  "X, Y, WIDTH, HEIGHT shrunk by MARGIN on every side, never below one pixel."
  (values (+ x margin) (+ y margin)
          (max 1 (- width (* 2 margin)))
          (max 1 (- height (* 2 margin)))))

(defun split-rects (x y width height direction ratio gap)
  "Two rectangles sharing X, Y, WIDTH, HEIGHT, divided by DIRECTION at RATIO.

DIRECTION is :ROW for side by side and :COLUMN for one above the other.  GAP is the
space between them, taken from the second rectangle's share so the pair still ends at
the far edge.  Returns eight values: the first rectangle's X, Y, WIDTH, HEIGHT and
then the second's."
  (ecase direction
    (:row
     (let* ((inner (max 2 (- width gap)))
            (first-width (max 1 (min (1- inner) (floor (* inner ratio))))))
       (values x y first-width height
               (+ x first-width gap) y (- inner first-width) height)))
    (:column
     (let* ((inner (max 2 (- height gap)))
            (first-height (max 1 (min (1- inner) (floor (* inner ratio))))))
       (values x y width first-height
               x (+ y first-height gap) width (- inner first-height))))))

(defun cascade-rect (index x y width height &key (offset 32) (share 2/3))
  "The rectangle a floating frame with INDEX gets, inside X, Y, WIDTH, HEIGHT.

Each frame is offset from the last so a cascade of them is visible as a stack of
titles rather than one frame; the size is SHARE of the region, clamped to it so a
frame is never placed outside the region it belongs to.  Returns (X Y WIDTH HEIGHT)."
  (let* ((frame-width (max 1 (min width (floor (* width share)))))
         (frame-height (max 1 (min height (floor (* height share)))))
         (step (* offset index))
         (max-x (max 0 (- width frame-width)))
         (max-y (max 0 (- height frame-height))))
    (list (min (+ x (mod step (1+ max-x))) (+ x max-x))
          (min (+ y (mod step (1+ max-y))) (+ y max-y))
          frame-width frame-height)))

;;; ---------------------------------------------------------------------------
;;; Master and stack
;;; ---------------------------------------------------------------------------

(defclass master-stack (layout)
  ((master-count :initarg :master-count :initform 1 :accessor master-count)
   (master-ratio :initarg :master-ratio :initform 0.55 :accessor master-ratio))
  (:documentation
   "A column of masters on the left and a stack of the rest on the right.

MASTER-COUNT is how many frames the master column holds, and stops at the number of
frames there are: a group with one frame is one full-height column, whatever the
count says.  MASTER-RATIO is the master column's share of the width, between 0 and 1,
and applies only while a stack exists.  The frame tree's shape is ignored: the frames
are tiled in layout order, so a hand-made split does not survive a switch to this
layout."))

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

(defgeneric layout-rectangles (layout width height count)
  (:documentation
   "The rectangles LAYOUT gives COUNT windows in a WIDTH by HEIGHT region.

Returns a list of (X Y WIDTH HEIGHT) in window order: the first rectangle is the
first window's slot.  A count of zero returns NIL.  This is the arithmetic layouts
are tested on; LAYOUT-FRAME-RECTS is what a group uses, because a frame can hold more
than one client and an empty frame still takes a slot."))

(defmethod layout-rectangles ((layout master-stack) width height count)
  "Lay COUNT windows out in a master column and a stack column.

WIDTH and HEIGHT are the region's size in layout coordinates.  The first
MASTER-COUNT windows fill the master column from the top down; the remaining windows
fill the stack column beside it.  With no stack the master column takes the whole
width, and MASTER-RATIO has no effect.  Returns the list of (X Y WIDTH HEIGHT)
rectangles described by LAYOUT-RECTANGLES."
  (master-stack-rects layout 0 0 width height count))

(defmethod layout-frame-rects ((layout master-stack) container x y width height)
  "Tile CONTAINER's frames in a master column and a stack column inside the region.

The frames are taken in layout order, so the tree's shape does not matter; an empty
frame takes a slot like any other, which is what lets a user arrange slots before
launching anything."
  (let ((frames (container-frames container)))
    (loop for frame in frames
          for (rect-x rect-y rect-width rect-height)
            in (master-stack-rects layout x y width height (length frames))
          collect (list frame rect-x rect-y rect-width rect-height))))

;;; ---------------------------------------------------------------------------
;;; Dwindle
;;; ---------------------------------------------------------------------------

(defclass dwindle (layout)
  ()
  (:documentation
   "A layout that follows the frame tree: every split divides its space by its own
direction and ratio.

This is the layout for a user who arranges the screen by hand.  The first client fills
the region, the next splits it across, the next splits one of those along the other
axis, and so on, because WORKSPACE-ADD-WINDOW alternates the split direction as it
inserts.  A split the user dragged is honoured exactly: the tree is the geometry."))

(defun make-dwindle-layout (&key (gap 0) (margin 0))
  "A dwindle layout with GAP between frames and MARGIN at the region's edge.

Both default to 0 and must not be negative.  Returns the layout."
  (unless (and (integerp gap) (not (minusp gap)))
    (error "GAP must be a non-negative integer, not ~S" gap))
  (unless (and (integerp margin) (not (minusp margin)))
    (error "MARGIN must be a non-negative integer, not ~S" margin))
  (make-instance 'dwindle :gap gap :margin margin))

(defmethod layout-insertion ((layout dwindle))
  :split)

(defmethod layout-frame-rects ((layout dwindle) container x y width height)
  "Divide the region by CONTAINER's own splits, recursively.

A frame leaf takes whatever rectangle the splits above it left it, empty or not.  The
margin applies once, at the region's edge, and the gap is taken at each split."
  (multiple-value-bind (x y width height)
      (inset-rect x y width height (layout-margin layout))
    (labels ((walk (node node-x node-y node-width node-height)
               (if (typep node 'frame)
                   (list (list node node-x node-y node-width node-height))
                   (multiple-value-bind (first-x first-y first-width first-height
                                         second-x second-y second-width second-height)
                       (split-rects node-x node-y node-width node-height
                                    (split-direction node) (split-ratio node)
                                    (layout-gap layout))
                     (append (walk (split-first node) first-x first-y
                                   first-width first-height)
                             (walk (split-second node) second-x second-y
                                   second-width second-height))))))
      (walk container x y width height))))

;;; ---------------------------------------------------------------------------
;;; Floating
;;; ---------------------------------------------------------------------------

(defclass floating (layout)
  ()
  (:documentation
   "A layout that leaves every frame where the user put it.

Each frame's own RECT is its place, clamped so it stays inside the region; a frame
with no rectangle yet is cascaded from the region's corner.  Nothing is tiled, so a
frame keeps the size a client asked for and two frames may overlap, which is why a
region can run this beside another region that tiles."))

(defun make-floating-layout (&key (gap 0) (margin 0))
  "A floating layout with MARGIN around the region and GAP between cascaded frames.

Both default to 0 and must not be negative.  Returns the layout."
  (unless (and (integerp margin) (not (minusp margin)))
    (error "MARGIN must be a non-negative integer, not ~S" margin))
  (make-instance 'floating :gap gap :margin margin))

(defmethod layout-insertion ((layout floating))
  :float)

(defun clamp-frame-rect (rect x y width height)
  "RECT clamped inside X, Y, WIDTH, HEIGHT, so a frame cannot be dragged off-screen.

RECT is (X Y WIDTH HEIGHT) or NIL, and NIL answers NIL.  The size shrinks to the
region's when it is bigger, and the origin moves so the frame's far edge is at the
region's."
  (when rect
    (destructuring-bind (frame-x frame-y frame-width frame-height) rect
      (let* ((frame-width (max 1 (min frame-width width)))
             (frame-height (max 1 (min frame-height height)))
             (frame-x (max x (min frame-x (+ x (- width frame-width)))))
             (frame-y (max y (min frame-y (+ y (- height frame-height))))))
        (list frame-x frame-y frame-width frame-height)))))

(defmethod layout-frame-rects ((layout floating) container x y width height)
  "Give each frame of CONTAINER its own rectangle inside the region.

A frame with a remembered rectangle keeps it, clamped; one without is cascaded by its
position in layout order, so a newly launched window is visible rather than exactly on
top of the last one."
  (multiple-value-bind (x y width height)
      (inset-rect x y width height (layout-margin layout))
    (loop for frame in (container-frames container)
          for index from 0
          for rect = (or (clamp-frame-rect (frame-rect frame) x y width height)
                         (cascade-rect index x y width height
                                       :offset (max 1 (layout-gap layout))))
          collect (list* frame rect))))

;;; ---------------------------------------------------------------------------
;;; What an insertion does
;;; ---------------------------------------------------------------------------

(defun dwindle-split-direction (container target)
  "The direction a new frame splits off TARGET with, alternating from TARGET's parent.

A target at the root splits :ROW, so the second window is side by side; one already
under a :ROW split splits :COLUMN, and the other way round.  Returns :ROW or :COLUMN."
  (ecase (or (container-depth-direction container target) :column)
    (:row :column)
    (:column :row)))
