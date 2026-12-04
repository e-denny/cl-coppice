;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Regions: the rectangles an output is divided into, and the groups they show.
;;;;
;;;; A region is a part of a screen with its own policy.  A LEAF region holds an
;;;; ordered set of groups, one of which is selected, and one layout; a REGION-SPLIT
;;;; divides a rectangle between two regions.  So an ultra-wide screen can run a
;;;; DWINDLE layout in its left half and a FLOATING layout in its right, side by side,
;;;; each with its own groups -- a layout is not a property of a whole screen.
;;;;
;;;; GROUPING is the region's answer to what a group is for:
;;;;
;;;;   :DESKTOPS  a conventional virtual desktop set.  A client is in one group, so
;;;;              selecting another group hides it, and assigning it to a second group
;;;;              moves it there.
;;;;   :TAGS      a tag set in the StumpWM/dwl/mango sense.  A client may be in several
;;;;              groups at once and is arranged differently in each; selecting a group
;;;;              shows the clients whose membership includes it.
;;;;
;;;; Both are the same data -- a client's membership is a place in a group's frame
;;;; tree -- and differ only in what ASSIGN-CLIENT is allowed to leave behind.  A
;;;; region always has exactly one selected group, which is what keeps a client
;;;; displayed at most once even under :TAGS.

(in-package #:cl-user)

(in-package #:coppice)

(defclass region-node ()
  ((x :initarg :x :initform 0 :accessor region-x)
   (y :initarg :y :initform 0 :accessor region-y)
   (width :initarg :width :initform 1280 :accessor region-width)
   (height :initarg :height :initform 800 :accessor region-height)
   (output :initform nil :accessor region-output))
  (:documentation
   "A rectangle of an output: the leaves hold groups and the splits divide space.

X, Y, WIDTH and HEIGHT are in the output's layout coordinates.  OUTPUT is the output
the region belongs to, which is what makes "displayed once across all monitors" a
question with an answer: a client's groups all live in one region, and a region lives
on one output."))

(defclass region (region-node)
  ((grouping :initarg :grouping :initform :desktops :accessor region-grouping)
   (groups :initarg :groups :initform #() :accessor region-groups)
   (selection :initform nil :accessor region-selection)
   (layout :initarg :layout :initform nil :accessor region-layout))
  (:documentation
   "A part of a screen that shows one of its groups at a time.

GROUPING is :DESKTOPS or :TAGS (see the file commentary).  GROUPS is a vector of
WORKSPACE objects, oldest first as the user named them; SELECTION is the one being
shown.  LAYOUT is the rule that divides the region among the selected group's frames,
or NIL when each group brings its own."))

(defclass region-split (region-node)
  ((direction :initarg :direction :initform :row :accessor region-split-direction)
   (ratio :initarg :ratio :initform 1/2 :accessor region-split-ratio)
   (first :initarg :first :accessor region-first)
   (second :initarg :second :accessor region-second))
  (:documentation
   "Two regions sharing a rectangle, divided by DIRECTION and RATIO.

DIRECTION is :ROW for side by side and :COLUMN for one above the other; RATIO is the
first's share.  Each side is itself a region or a split, so a screen divides as far as
the user wants.  The split's own rectangle is the one its parent gave it."))

;;; ---------------------------------------------------------------------------
;;; Building a region
;;; ---------------------------------------------------------------------------

(defmethod region-rect ((node region-node))
  "The rectangle NODE occupies, as (X Y WIDTH HEIGHT)."
  (list (region-x node) (region-y node) (region-width node) (region-height node)))

(defmethod region-rect (node)
  (error "~S is not a region: a group needs a region to ask for its rectangle" node))

(defmethod region-layout ((node region-node))
  "A split has no layout of its own; its leaves do."
  nil)

(defun region-group-names (region)
  "The names of REGION's groups, in order, as strings."
  (map 'list #'workspace-name (region-groups region)))

(defun make-groups (names &key layout)
  "A vector of new groups named NAMES, each with LAYOUT when given."
  (coerce (loop for name in names
                collect (make-instance 'workspace
                                       :name (if (stringp name) name (string name))
                                       :layout layout))
          'vector))

(defun make-region (&key (x 0) (y 0) (width 1280) (height 800)
                         (grouping :desktops) layout
                         group-names (workspace-count 9))
  "A leaf region at X, Y, WIDTH by HEIGHT, with its own grouping and groups.

GROUPING is :DESKTOPS (the default) or :TAGS.  GROUP-NAMES, when given, names the
groups and decides how many there are; otherwise WORKSPACE-COUNT groups are made,
named \"1\" through the count, as an output's workspaces are.  LAYOUT is the region's
own rule and NIL lets each group bring its own.  The first group is selected.
Returns the region."
  (unless (member grouping '(:desktops :tags))
    (error "GROUPING must be :DESKTOPS or :TAGS, not ~S" grouping))
  (unless (and (integerp workspace-count) (plusp workspace-count))
    (error "WORKSPACE-COUNT must be a positive integer, not ~S" workspace-count))
  (let* ((names (or group-names
                    (loop for index below workspace-count
                          collect (format nil "~D" (1+ index)))))
         (region (make-instance 'region
                                :x x :y y :width width :height height
                                :grouping grouping :layout layout
                                :groups (make-groups names :layout layout))))
    (setf (region-selection region) (aref (region-groups region) 0))
    (dolist (group (coerce (region-groups region) 'list))
      (setf (workspace-region group) region))
    region))

(defun region-set-groups (region groups)
  "Give REGION these groups and return the vector it now holds.

Each group is told which region it belongs to, which is how a group answers where its
rectangle is when a floating layout cascades a new frame.  The selection is kept when
it is still one of the groups and is the first group otherwise; an empty set leaves no
selection, which a region may have while it waits to be given some.  GROUPS may be a
vector or a list of WORKSPACE objects."
  (let ((previous (region-selection region))
        (groups (coerce groups 'vector)))
    (setf (region-groups region) groups)
    (loop for group across groups
          do (setf (workspace-region group) region))
    (setf (region-selection region)
          (if (and previous (position previous groups :test #'eq))
              previous
              (and (plusp (length groups)) (aref groups 0))))
    groups))

(defun make-region-split (first second &key (direction :row) (ratio 1/2))
  "A split of FIRST and SECOND, divided by DIRECTION at RATIO.

The split's rectangle is the two children's, and the children are then given their
shares of it, so a split built from placed leaves keeps its geometry and a split built
from bare ones starts as a division of their union.  RATIO is clamped the way a frame
split's is, because it is the same arithmetic.  Returns the split."
  (let* ((row (eq direction :row))
         (width (if row (+ (region-width first) (region-width second))
                    (max (region-width first) (region-width second))))
         (height (if row (max (region-height first) (region-height second))
                     (+ (region-height first) (region-height second))))
         (split (make-instance 'region-split
                               :direction direction
                               :ratio (max 0.05 (min 0.95 ratio))
                               :first first :second second)))
    (region-resize split (min (region-x first) (region-x second))
                   (min (region-y first) (region-y second))
                   width height)))

(defun region-resize (node x y width height)
  "Move and resize NODE, and give a split's children their shares again.

A leaf simply takes the new rectangle.  A split divides its new rectangle by its own
direction and ratio with no gap, because the gap between frames is the layout's
business and a split of regions is a division of the screen, not of a group's
arrangement.  Returns NODE."
  (setf (region-x node) x
        (region-y node) y
        (region-width node) (max 1 width)
        (region-height node) (max 1 height))
  (when (typep node 'region-split)
    (multiple-value-bind (first-x first-y first-width first-height
                          second-x second-y second-width second-height)
        (split-rects x y (max 1 width) (max 1 height)
                     (region-split-direction node) (region-split-ratio node) 0)
      (region-resize (region-first node) first-x first-y first-width first-height)
      (region-resize (region-second node) second-x second-y second-width second-height)))
  node)

(defun region-split-area (node &key region (direction :row) (ratio 1/2)
                                  groups grouping layout)
  "Split a leaf of NODE in two and return the new tree.

REGION names the leaf to divide and defaults to the first one.  The groups of that
leaf stay on the first side; the second side starts with a copy of the group names,
empty, so bindings and queries that name a group find one on both sides of the split.
GROUPS overrides that with the second side's own group objects, GROUPING its grouping
model, and LAYOUT its layout.  Signals an error when REGION is not a leaf of NODE."
  (let ((target (or region (first (region-leaves node)))))
    (unless (member target (region-leaves node) :test #'eq)
      (error "~S is not a leaf of ~S" target node))
    (labels ((divide (node)
               (cond ((eq node target)
                      (let ((second (make-region
                                     :x (region-x node) :y (region-y node)
                                     :width (region-width node)
                                     :height (region-height node)
                                     :grouping (or grouping (region-grouping node))
                                     :layout (or layout (region-layout node))
                                     :group-names (region-group-names node))))
                        (when groups
                          (region-set-groups second groups))
                        (let ((split (make-instance 'region-split
                                                    :direction direction
                                                    :ratio (max 0.05 (min 0.95 ratio))
                                                    :first node :second second)))
                          (region-resize split (region-x node) (region-y node)
                                         (region-width node) (region-height node)))))
                     ((typep node 'region-split)
                      (let ((split (make-instance 'region-split
                                                  :direction (region-split-direction node)
                                                  :ratio (region-split-ratio node)
                                                  :first (divide (region-first node))
                                                  :second (divide (region-second node)))))
                        (region-resize split (region-x node) (region-y node)
                                       (region-width node) (region-height node))))
                     (t node))))
      (divide node))))
(defun region-leaves (node)
  "The leaf regions of NODE, in layout order."
  (if (typep node 'region-split)
      (append (region-leaves (region-first node))
              (region-leaves (region-second node)))
    (list node)))

;;; ---------------------------------------------------------------------------
;;; Groups and their clients
;;; ---------------------------------------------------------------------------

(defun region-group (region name)
  "The group of REGION called NAME, or NIL.

NAME is matched as a string, so both \"2\" and a symbol with that name work."
  (find (string name) (region-groups region)
        :key #'workspace-name :test #'string=))

(defun region-group-index (region group)
  "The position of GROUP in REGION's group order, or NIL."
  (position group (region-groups region) :test #'eq))

(defun region-select (region group)
  "Show GROUP on REGION and return it.

GROUP is a group of REGION or a name for one.  Only the selection changes here: the
caller shows and hides windows, because that is the scene's business.  A group that
does not belong to REGION is an error rather than a silent NIL, because a binding that
names a group on the wrong side of a split has made a mistake worth hearing about."
  (let ((group (etypecase group
                 (workspace group)
                 (string (or (region-group region group)
                             (error "no group named ~S in region ~S" group region)))
                 (symbol (or (region-group region (string group))
                             (error "no group named ~S in region ~S" group region))))))
    (unless (region-group-index region group)
      (error "the group ~S is not in region ~S" (workspace-name group) region))
    (setf (region-selection region) group)
    group))

(defun region-selected-p (region group)
  "True when GROUP is what REGION is showing."
  (eq group (region-selection region)))

(defun region-clients (region &key all)
  "The clients REGION is showing, or with ALL every client of every one of its groups.

The shown clients are those of the selected group: one per frame, the frame's tab.  A
client that is a member of two groups appears once, in the group that is selected,
which is exactly the single-display rule seen from the region's side."
  (if all
      (loop for group across (region-groups region)
            append (workspace-windows group))
      (let ((selection (region-selection region)))
        (and selection (remove nil (workspace-shown-windows selection))))))

(defun region-all-groups (node)
  "Every group of every leaf of NODE, in order."
  (loop for leaf in (region-leaves node)
        append (coerce (region-groups leaf) 'list)))

;;; ---------------------------------------------------------------------------
;;; Laying a region out
;;; ---------------------------------------------------------------------------

(defun region-apply-layout (region)
  "Lay REGION's selected group out inside REGION and return the frame rectangles.

The group's own layout, or the region's, divides the rectangle; each frame's shown
client is placed in its frame.  A leaf with no group selected does nothing, which is a
region waiting for its groups to be given to it."
  (let ((selection (region-selection region)))
    (when selection
      (apply-workspace-layout selection
                              (region-x region) (region-y region)
                              (region-width region) (region-height region)))))

(defun region-show (region group visible)
  "Show or hide GROUP's clients on REGION.

VISIBLE true shows each frame's tab and hides the other members of the frame; NIL hides
the whole group.  A group that is not selected is not shown, whatever VISIBLE says,
because a region displays one group and the selection is the answer to which.  Hiding
moves nothing: only the scene nodes change, so a hidden group keeps its geometry until
it is shown again.  Returns GROUP."
  (if (and visible (region-selected-p region group))
      (apply-workspace-layout group
                              (region-x region) (region-y region)
                              (region-width region) (region-height region))
      (dolist (client (workspace-windows group))
        (let ((node (and client (cf:surface-scene-node client))))
          (when node
            (setf (scene:node-visible-p node) nil)))))
  group)
