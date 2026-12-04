;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Scrolling: a strip of columns that follows the focus, in niri's sense.
;;;;
;;;; The group's frame tree is read as columns: a :ROW split's children are columns, a
;;;; :COLUMN split is one column with its frames stacked vertically, and a lone frame is
;;;; one column.  Columns are laid left to right and the strip is shifted so the focused
;;;; column starts at the region's left edge -- so moving the focus to the right scrolls,
;;;; and the column after it appears in the space that is left.  Nothing is animated and
;;;; nothing is cached: the offset is a sum of widths, recomputed when the focus moves.
;;;;
;;;; A column's width is the group's own setting first (WORKSPACE-LAYOUT-SETTING),
;;;; then the layout's, then the default share of the region.  That ordering is what
;;;; makes ADJUST-COLUMN-WIDTH a per-group command rather than a per-region one: a
;;;; region's layout object is shared by its groups, and widening a column should not
;;;; widen it on every group of the screen.

(in-package #:cl-user)

(in-package #:coppice)

(defclass scrolling (layout)
  ((column-width :initarg :column-width :initform nil :accessor scrolling-column-width)
   (share :initarg :share :initform 1/2 :accessor scrolling-share))
  (:documentation
   "Columns laid left to right, scrolled so the focused column is at the left edge.

COLUMN-WIDTH, when set, is every column's width in layout coordinates; when it is NIL a
column takes SHARE of the region's width (one half by default), except that a group
with a single column uses the whole width, because one window that is half a screen and
scrolled to the edge looks like a bug.  The group's own :COLUMN-WIDTH setting overrides
both (ADJUST-COLUMN-WIDTH writes it)."))

(defun make-scrolling-layout (&key column-width (share 1/2) (gap 0) (margin 0))
  "A scrolling layout with COLUMN-WIDTH (or SHARE of the region) and a gap.

COLUMN-WIDTH is a positive integer or NIL; SHARE is between 1/5 and 1, which keeps a
column wide enough to use.  GAP is the space between columns and inside a column's
stack; MARGIN is the space around the region.  Returns the layout."
  (unless (or (null column-width)
              (and (integerp column-width) (plusp column-width)))
    (error "COLUMN-WIDTH must be a positive integer or NIL, not ~S" column-width))
  (make-instance 'scrolling
                 :name :scrolling
                 :column-width column-width
                 :share (max 1/5 (min 1 share))
                 :gap gap :margin margin))

(defmethod layout-insertion ((layout scrolling))
  :scroll)

(defun scrolling-columns (container)
  "The columns of CONTAINER, each a list of frames, left to right.

A :ROW split's children are columns; a :COLUMN split is one column whose frames stack;
a lone frame is a column of one.  The walk flattens nested :ROW splits, so a column
appended by wrapping the tree -- which is what the :SCROLL insertion does -- reads as one
more column at the right rather than as a column of columns."
  (labels ((collect (node)
             (cond ((typep node 'frame) (list (list node)))
                   ((eq (split-direction node) :row)
                    (append (collect (split-first node))
                            (collect (split-second node))))
                   (t (list (container-frames node))))))
    (collect container)))

(defun scrolling-column-of (columns frame)
  "The index of the column of COLUMNS holding FRAME, or NIL."
  (position frame columns :test (lambda (frame column) (member frame column :test #'eq))))

(defun scrolling-focus-column (group columns)
  "The column of COLUMNS the group's focused client is in, or 0.

The focused frame is where the keyboard is; a group whose focused client is gone, or
which has no focus at all, shows its first column, because a strip with no focus has to
start somewhere and the leftmost column is where a user would look."
  (let* ((focus (workspace-focused group))
         (frame (and focus (workspace-frame-of group focus))))
    (or (and frame (scrolling-column-of columns frame)) 0)))

(defun scrolling-column-size (layout group columns region-width)
  "The width every column gets, from the group's setting, the layout's, or the share.

A group with one column takes the whole region width unless a width was asked for
explicitly: a single window at half the screen, scrolled to the edge, is not what a
person means by 'a scrolling layout'.  The answer never exceeds the region's width."
  (let* ((setting (workspace-layout-setting group :column-width))
         (asked (or setting (scrolling-column-width layout)))
         (natural (if (and (null asked) (<= (length columns) 1))
                      region-width
                      (floor (* region-width (scrolling-share layout))))))
    (max 1 (min region-width (or asked natural)))))

(defmethod layout-frame-rects ((layout scrolling) group x y width height)
  "Lay GROUP's columns out as a strip, shifted so the focused column is at the edge.

Frames inside a column share its height, top to bottom, with the layout's gap between
them.  The strip starts at the region's left edge, so a column to the right of the
focused one appears in the remaining space and a column to the left is off the edge;
the offsets are the same arithmetic the overview uses, so an overview of a scrolling
group is a picture of the strip, not of the visible part of it."
  (multiple-value-bind (x y width height)
      (inset-rect x y width height (layout-margin layout))
    (let* ((columns (scrolling-columns (workspace-frames group)))
           (gap (layout-gap layout))
           (column-width (scrolling-column-size layout group columns width))
           (focus (scrolling-focus-column group columns))
           (offset (loop for index below focus
                         sum (+ column-width gap))))
      (loop with column-x = (- x offset)
            for column in columns
            for column-height = height
            append (pair-frames-with-rects
                    column
                    (loop for tile-height in (tile-sizes column-height (length column) gap)
                          for index from 0
                          collect (list column-x (+ y (* index (+ tile-height gap)))
                                        column-width tile-height)))
            do (incf column-x (+ column-width gap))))))

(defmethod layout-boundaries ((layout scrolling) group x y width height)
  "The right edge of the focused column, when another column is divided off by it.

A strip with one column is not divided, so it has no line: the region's edge is not a
boundary between windows.  The focused column starts at the region's left inset -- the
strip is scrolled so the focus is at the edge -- so its right edge is the first line a
pointer can mean, and dragging it writes the group's :COLUMN-WIDTH setting in pixels,
which is the value ADJUST-COLUMN-WIDTH writes too."
  (multiple-value-bind (x y width height)
      (inset-rect x y width height (layout-margin layout))
    (let* ((columns (scrolling-columns (workspace-frames group)))
           (gap (layout-gap layout))
           (column-width (scrolling-column-size layout group columns width)))
      (when (> (length columns) 1)
        (list (list :kind :column-width :target group :axis :x
                    :origin x :extent width
                    :position (+ x column-width (floor gap 2))
                    :start y :length height))))))

(defun adjust-column-width (group delta &optional (layout nil))
  "Widen (positive DELTA) or narrow (negative) GROUP's columns by DELTA pixels.

The width is stored as the group's own :COLUMN-WIDTH setting, so a region's other
groups keep the width they had; LAYOUT defaults to the group's effective layout and is
used only to read the starting width.  The result is clamped to the region: narrower
than a tenth of it is unusable, wider than it is pointless.  Returns the new width."
  (let* ((layout (or layout (workspace-effective-layout group)))
         (region (workspace-region group))
         (region-width (if region (region-width region) 1280))
         (columns (scrolling-columns (workspace-frames group)))
         (current (or (workspace-layout-setting group :column-width)
                      (scrolling-column-size layout group columns region-width)))
         (new (max (floor region-width 10) (min region-width (+ current delta)))))
    (setf (workspace-layout-setting group :column-width) new)
    new))

(define-layout :scrolling (options)
  "Columns left to right, scrolled so the focused column is at the left edge (niri)."
  (make-scrolling-layout :column-width (getf options :column-width nil)
                         :gap (getf options :gaps 0)
                         :margin (getf options :margin 0)))
