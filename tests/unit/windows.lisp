;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Frames, tabs, regions and the three layouts, checked on symbols.
;;;;
;;;; None of this needs a compositor: a frame's stack, a group's tree and a region's
;;;; rectangle are data, so the arrangements the model allows -- empty slots, tabs,
;;;; a dwindle half beside a floating half -- are asserted on numbers and lists.  What
;;;; a client's configure looks like belongs to tests/unit/coppice.lisp, which has a
;;;; compositor to ask.

(in-package #:cl-user)

(defpackage #:wayland.test.windows
  (:use #:cl #:rove)
  (:documentation "Tests for frames, tabs, regions and layout arithmetic."))

(in-package #:wayland.test.windows)

;;; ---------------------------------------------------------------------------
;;; Frames
;;; ---------------------------------------------------------------------------

(deftest an-empty-frame-holds-nothing
  (let ((frame (coppice:make-frame)))
    (ok (coppice:frame-empty-p frame)
        "a frame made with no client is empty")
    (ok (null (coppice:frame-shown-client frame))
        "an empty frame displays nothing")
    (ok (zerop (coppice:frame-client-count frame))
        "and counts no clients")))

(deftest a-frame-shows-the-client-that-arrived
  (let ((frame (coppice:make-frame)))
    (coppice:frame-add-client frame 'a)
    (coppice:frame-add-client frame 'b)
    (ok (equal '(a b) (coppice:frame-stack frame))
        "clients are appended in the order they arrive")
    (ok (eq 'b (coppice:frame-shown-client frame))
        "the newest client is the tab on top")
    (coppice:frame-add-client frame 'a)
    (ok (equal '(a b) (coppice:frame-stack frame))
        "adding a client twice does not duplicate it")
    (ok (eq 'a (coppice:frame-shown-client frame))
        "and shows the one that was added again")))

(deftest rotating-a-frame-visits-every-tab
  (let ((frame (coppice:make-frame :stack (list 'a 'b 'c) :shown 0)))
    (ok (eq 'b (coppice:frame-rotate frame :direction :next))
        "next shows the following tab")
    (ok (eq 'c (coppice:frame-rotate frame :direction :next))
        "and the one after that")
    (ok (eq 'a (coppice:frame-rotate frame :direction :next))
        "wrapping at the end")
    (ok (eq 'c (coppice:frame-rotate frame :direction :previous))
        "previous wraps at the start")
    (let ((single (coppice:make-frame :stack (list 'only))))
      (ok (eq 'only (coppice:frame-rotate single :direction :next))
          "a frame with one client rotates to itself"))))

(deftest removing-the-shown-tab-shows-its-neighbour
  (let ((frame (coppice:make-frame :stack (list 'a 'b 'c) :shown 1)))
    (ok (eq 'b (coppice:frame-remove-client frame 'b))
        "the removed client is the answer")
    (ok (equal '(a c) (coppice:frame-stack frame))
        "the stack keeps the others in order")
    (ok (eq 'c (coppice:frame-shown-client frame))
        "the tab that took its place is shown")
    (coppice:frame-remove-client frame 'c)
    (ok (eq 'a (coppice:frame-shown-client frame))
        "removing the last of a tail falls back to the previous tab")
    (ok (null (coppice:frame-remove-client frame 'never))
        "removing an absent client reports that it was absent")))

(deftest a-frame-hiding-a-tab-reports-one-shown-client
  (let ((group (coppice:make-workspace :name "1"))
        (a 'a) (b 'b))
    (coppice:workspace-add-window group a)
    (let ((frame (coppice:workspace-frame-of group a)))
      (coppice:workspace-add-window group b :frame frame)
      (ok (equal '(a b) (coppice:workspace-windows group))
          "a tab is a client of the group, in stack order")
      (ok (equal (list b) (remove nil (coppice:workspace-shown-windows group)))
          "but the group displays one client per frame"))))

;;; ---------------------------------------------------------------------------
;;; Empty slots and splitting
;;; ---------------------------------------------------------------------------

(deftest splitting-an-empty-frame-gives-two-empty-slots
  (let* ((group (coppice:make-workspace :name "1"
                                        :layout (coppice:make-dwindle-layout)))
         (tree (coppice:workspace-split-frame group :direction :row)))
    (ok (= 2 (coppice:container-frame-count tree))
        "the empty frame became two")
    (ok (every #'coppice:frame-empty-p (coppice:container-frames tree))
        "and both are empty, waiting for a launch")
    (ok (eq (coppice:workspace-target-frame group) nil)
        "splitting does not pick a target by itself")
    (coppice:workspace-focus-frame group (first (coppice:container-frames tree)))
    (coppice:workspace-add-window group 'launched)
    (ok (eq 'launched
            (coppice:frame-shown-client (first (coppice:container-frames tree))))
        "the client launched into the frame the user selected")
    (ok (coppice:frame-empty-p (second (coppice:container-frames tree)))
        "and the other slot is still empty")))

(deftest splitting-a-frame-with-a-client-keeps-the-client
  (let ((group (coppice:make-workspace :name "1")))
    (coppice:workspace-add-window group 'a)
    (let* ((tree (coppice:workspace-split-frame group :direction :column))
           (frames (coppice:container-frames tree)))
      (ok (= 2 (length frames))
          "one client and one empty slot")
      (ok (eq 'a (coppice:frame-shown-client (first frames)))
          "the client stayed where it was")
      (ok (coppice:frame-empty-p (second frames))
          "and the new slot is empty"))))

(deftest closing-a-window-gives-its-frame-back
  (let ((group (coppice:make-workspace :name "1")))
    (coppice:workspace-add-window group 'a)
    (coppice:workspace-add-window group 'b)
    (ok (= 2 (coppice:workspace-tab-count group))
        "two clients are two frames in a tiling layout")
    (coppice:workspace-remove-window group 'b)
    (ok (= 1 (coppice:workspace-tab-count group))
        "the empty frame left with it")
    (coppice:workspace-remove-window group 'a)
    (ok (= 1 (coppice:workspace-tab-count group))
        "but a group always keeps one frame for the next client")))

(deftest a-group-with-tabs-keeps-the-frame-when-a-tab-closes
  (let ((group (coppice:make-workspace :name "1")))
    (coppice:workspace-add-window group 'a)
    (let ((frame (coppice:workspace-frame-of group 'a)))
      (coppice:workspace-add-window group 'b :frame frame)
      (coppice:workspace-remove-window group 'a)
      (ok (= 1 (coppice:workspace-tab-count group))
          "the frame is still there for its remaining tab")
      (ok (eq 'b (coppice:frame-shown-client frame))
          "and the remaining tab is shown"))))

;;; ---------------------------------------------------------------------------
;;; Insertion rules
;;; ---------------------------------------------------------------------------

(deftest dwindle-splits-the-focused-frame-across-the-other-axis
  (let* ((group (coppice:make-workspace :name "1"
                                        :layout (coppice:make-dwindle-layout)))
         (a 'a) (b 'b) (c 'c))
    (coppice:workspace-add-window group a)
    (coppice:workspace-add-window group b)
    (let ((tree (coppice:workspace-frames group)))
      (ok (eq :row (coppice:container-depth-direction
                    tree (coppice:workspace-frame-of group b)))
          "the second client splits the first's space side by side"))
    (coppice:workspace-add-window group c)
    (let ((tree (coppice:workspace-frames group)))
      (ok (= 3 (coppice:container-frame-count tree))
          "every client got its own frame")
      (ok (eq :column (coppice:container-depth-direction
                       tree (coppice:workspace-frame-of group c)))
          "the third splits the second's space the other way")
      (ok (equal (list (list 0 0 50 100) (list 50 0 50 50) (list 50 50 50 50))
                 (mapcar #'rest (coppice:workspace-frame-rects group 0 0 100 100)))
          "and the rectangles follow the splits"))))

(deftest master-stack-tiles-every-frame-including-empty-ones
  (let* ((group (coppice:make-workspace :name "1"
                                        :layout (coppice:make-master-stack-layout
                                                 :master-ratio 1/2)))
         (rects nil))
    (coppice:workspace-add-window group 'a)
    (coppice:workspace-add-window group 'b)
    (coppice:workspace-split-frame group :direction :row)
    (setf rects (coppice:workspace-frame-rects group 0 0 1000 600))
    (ok (= 3 (length rects))
        "two clients and an empty slot are three tiles")
    (ok (equal '(0 0 500 600) (rest (first rects)))
        "the master column takes its ratio of the width")
    (ok (equal '(500 0 500 300) (rest (second rects)))
        "the stack column is tiled from the top")
    (ok (equal '(500 300 500 300) (rest (third rects)))
        "and the empty frame still gets its share")))

(deftest a-floating-frame-keeps-the-rectangle-it-was-given
  (let* ((region (coppice:make-region :x 600 :y 0 :width 600 :height 400
                                      :grouping :desktops
                                      :layout (coppice:make-floating-layout)
                                      :workspace-count 1))
         (group (coppice:region-selection region)))
    (coppice:workspace-add-window group 'a)
    (setf (coppice:frame-rect (coppice:workspace-frame-of group 'a))
          '(700 50 300 200))
    (ok (equal '((700 50 300 200))
               (mapcar #'rest (coppice:workspace-frame-rects group 600 0 600 400)))
        "a floating frame is where the user put it")
    (ok (equal '(600 0 600 400)
               (coppice:clamp-frame-rect '(0 0 900 900) 600 0 600 400))
        "and a rectangle bigger than its region is clamped to the region")))

;;; ---------------------------------------------------------------------------
;;; Regions
;;; ---------------------------------------------------------------------------

(deftest a-region-selects-one-of-its-groups
  (let* ((region (coppice:make-region :width 800 :height 600 :workspace-count 3))
         (first-group (coppice:region-selection region)))
    (ok (string= "1" (coppice:workspace-name first-group))
        "the first group is selected when the region is made")
    (ok (eq (coppice:region-group region "2") (coppice:region-select region "2"))
        "a group can be selected by name")
    (ok (string= "2" (coppice:workspace-name (coppice:region-selection region)))
        "and the selection is what the region reports")
    (ok (eq first-group (coppice:region-group region "1"))
        "the old group is still there, just not shown")))

(deftest a-region-keeps-its-groups-out-of-each-others-way
  (let* ((region (coppice:make-region :width 800 :height 600 :workspace-count 2))
         (one (coppice:region-group region "1"))
         (two (coppice:region-group region "2")))
    (coppice:workspace-add-window one 'a)
    (coppice:workspace-add-window two 'b)
    (ok (equal '(a) (coppice:region-clients region))
        "only the selected group's clients are shown")
    (coppice:region-select region two)
    (ok (equal '(b) (coppice:region-clients region))
        "selecting the other group shows its clients instead")
    (ok (equal '(a b) (coppice:region-clients region :all t))
        "and every group keeps its own arrangement")))

(deftest a-region-splits-into-two-halves-with-their-own-policy
  (let* ((region (coppice:make-region :width 1200 :height 800 :workspace-count 3))
         (tree (coppice:region-split-area region
                                          :direction :row
                                          :ratio 1/2
                                          :grouping :tags
                                          :layout (coppice:make-floating-layout)))
         (leaves (coppice:region-leaves tree)))
    (ok (= 2 (length leaves))
        "the screen is two regions")
    (ok (equal (list 0 0 600 800) (coppice:region-rect (first leaves)))
        "the left half starts at the origin")
    (ok (equal (list 600 0 600 800) (coppice:region-rect (second leaves)))
        "the right half starts where the left one ends")
    (ok (eq :desktops (coppice:region-grouping (first leaves)))
        "the original half keeps its grouping")
    (ok (eq :tags (coppice:region-grouping (second leaves)))
        "the new half takes the grouping it was given")
    (ok (typep (coppice:region-layout (second leaves)) 'coppice:floating)
        "and each half runs its own layout")
    (ok (equal (list "1" "2" "3") (coppice:region-group-names (second leaves)))
        "the new half has its own groups of the same names")))

(deftest resizing-a-split-region-re-shares-the-space
  (let* ((region (coppice:make-region :width 1000 :height 500 :workspace-count 1))
         (tree (coppice:region-split-area region :direction :column :ratio 1/4)))
    (coppice:region-resize tree 0 0 1000 800)
    (let ((leaves (coppice:region-leaves tree)))
      (ok (equal '(0 0 1000 200) (coppice:region-rect (first leaves)))
          "the top quarter follows the new height")
      (ok (equal '(0 200 1000 600) (coppice:region-rect (second leaves)))
          "and the bottom takes the rest"))))

(deftest a-dwindle-in-one-half-does-not-reach-into-the-other
  (let* ((region (coppice:make-region :x 0 :y 0 :width 1200 :height 600
                                      :layout (coppice:make-dwindle-layout)
                                      :workspace-count 1))
         (group (coppice:region-selection region)))
    (coppice:workspace-add-window group 'a)
    (coppice:workspace-add-window group 'b)
    (let ((rects (mapcar #'rest
                         (coppice:workspace-frame-rects group 0 0 600 600))))
      (ok (= 2 (length rects))
          "two frames in the left half")
      (ok (every (lambda (rect) (<= (+ (first rect) (third rect)) 600)) rects)
          "and neither of them crosses the half's edge"))))

;;; ---------------------------------------------------------------------------
;;; The layout a group falls back to
;;; ---------------------------------------------------------------------------

(deftest a-group-without-a-layout-borrows-its-regions
  (let* ((region (coppice:make-region :width 800 :height 600
                                      :layout (coppice:make-dwindle-layout)
                                      :workspace-count 1))
         (group (coppice:region-selection region)))
    (ok (typep (coppice:workspace-effective-layout group) 'coppice:dwindle)
        "the region's layout is the group's when it has none")
    (setf (coppice:workspace-layout group) (coppice:make-master-stack-layout))
    (ok (typep (coppice:workspace-effective-layout group) 'coppice:master-stack)
        "and a group's own layout wins over the region's")))

(deftest a-group-on-its-own-still-has-geometry
  (let ((group (coppice:make-workspace :name "1")))
    (ok (equal (list (list 0 0 1280 800))
               (mapcar #'rest (coppice:workspace-frame-rects group 0 0 1280 800)))
        "a group with no region lays out in the default rectangle")
    (ok (typep (coppice:workspace-effective-layout group) 'coppice:master-stack)
        "and falls back to master and stack")))
