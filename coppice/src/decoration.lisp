;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Frame decorations: the border and the bar a frame draws around its clients.
;;;;
;;;; A frame is the unit of arrangement and therefore the unit of drawing: one client is
;;;; a window, several are tabs, and the frame's own rectangle is what a border belongs
;;;; around.  The layout divides the space into frame rectangles; decoration does not
;;;; change that division.  FRAME-CONTENT-RECT insets a frame's rectangle by the border
;;;; and the bar, and that inner rectangle is what the shown client is configured to, so
;;;; a border is part of where a window is rather than something painted over it.
;;;;
;;;; A DECORATION is the set of values that say how: widths and radii, the colours of an
;;;; active and an inactive frame, and the bar's height, font and colours.  The values
;;;; come from the configuration's (decoration ...) section, which a (rule ...) may
;;;; override per window.  A frame resolves its decoration from the client it is showing,
;;;; so a tab group wears the decoration of its shown tab, and drawing reads the frame.
;;;;
;;;; The scene nodes are the frame's too.  A frame owns one background rectangle, four
;;;; border rectangles and one text node for the bar, created when the frame is first
;;;; drawn and reused afterwards.  They sit directly beneath the frame's shown client in
;;;; the scene's stacking order, so a window covers its own bar's remainder and never the
;;;; neighbour's border.

(in-package #:cl-user)

(in-package #:coppice)

;;; ---------------------------------------------------------------------------
;;; Colours
;;; ---------------------------------------------------------------------------

(defun premultiply-colour (red green blue alpha)
  "The four channels RED, GREEN, BLUE and ALPHA as premultiplied 0xAARRGGBB.

The channels are 0 to 255.  The renderer's rectangles and images are premultiplied, so
a translucent colour is scaled before it is stored; an opaque colour is unchanged,
which is why every colour a user writes without an alpha keeps its exact value."
  (flet ((scale (channel) (round (* channel alpha) 255)))
    (logior (ash alpha 24)
            (ash (scale red) 16)
            (ash (scale green) 8)
            (scale blue))))

(defun parse-colour (string)
  "STRING, a CSS-order colour, as premultiplied 0xAARRGGBB, or NIL when it is not one.

The spelling is #RRGGBB or #RRGGBBAA, the order a person writing CSS already knows, and
the alpha last so a six-digit colour is the common case and needs no alpha.  Values are
hexadecimal and case-insensitive.  NIL means the text is not a colour, which is what
lets the configuration checker report it with the line it came from."
  (when (and (stringp string)
             (plusp (length string))
             (char= (char string 0) #\#))
    (let* ((digits (subseq string 1))
           (length (length digits)))
      (when (member length '(6 8) :test #'=)
        (let ((value (handler-case (parse-integer digits :radix 16)
                       (error () nil))))
          (when (and value (not (minusp value)))
            (if (= length 6)
                (premultiply-colour (ldb (byte 8 16) value)
                                    (ldb (byte 8 8) value)
                                    (ldb (byte 8 0) value)
                                    255)
                (premultiply-colour (ldb (byte 8 24) value)
                                    (ldb (byte 8 16) value)
                                    (ldb (byte 8 8) value)
                                    (ldb (byte 8 0) value)))))))))

;;; ---------------------------------------------------------------------------
;;; The values
;;; ---------------------------------------------------------------------------

(defstruct (decoration (:constructor %make-decoration))
  "How a frame draws itself: its border, its background and its bar.

BORDER-WIDTH is the thickness in layout pixels, all four sides alike, and RADIUS the
corner rounding of the background and the border -- a value the rectangle drawing does
not consume, and that a rounded-rectangle renderer reads.  BORDER-ACTIVE, BORDER-INACTIVE,
BACKGROUND-ACTIVE and BACKGROUND-INACTIVE are premultiplied 0xAARRGGBB, chosen by
whether the frame holds the keyboard.  BAR says whether a bar is drawn -- :AUTO,
:ALWAYS or :NEVER -- and BAR-HEIGHT its height in layout pixels; BAR-FONT is the font
description a shaped-text renderer reads, and the bitmap font draws the bar until one
is present.  TITLE-COLOUR-ACTIVE and TITLE-COLOUR-INACTIVE colour the text.
TAB-MAX-WIDTH and TAB-GAP are the widths a tab strip uses, and BAR-POSITION is :TOP or
:BOTTOM."
  (border-width 2)
  (border-active #xFF4A90D9)
  (border-inactive #xFF2A2A2A)
  (radius 0)
  (background-active #xFF1E1E1E)
  (background-inactive #xFF181818)
  (bar :auto)
  (bar-height 26)
  (bar-font "Inter 10")
  (title-colour-active #xFFFFFFFF)
  (title-colour-inactive #xFFA0A0A0)
  (tab-max-width 220)
  (tab-gap 2)
  (bar-position :top))

(defun make-decoration (&rest plist)
  "A DECORATION with every value, those in PLIST replacing the defaults.

PLIST is keyword/value pairs, the same keys a (decoration ...) section takes; the
configuration has already checked them, so this only fills in what it was not told.
Returns the decoration."
  (apply #'%make-decoration plist))

(defun decoration-plist (decoration)
  "DECORATION as a property list of the values a configuration may set.

The keys are the configuration's own, so a decoration and a (decoration ...) section
say the same things in the same order; that is what lets a rule's overrides be merged
into a base without a second vocabulary.  Returns the list."
  (list :border-width (decoration-border-width decoration)
        :border-active (decoration-border-active decoration)
        :border-inactive (decoration-border-inactive decoration)
        :radius (decoration-radius decoration)
        :background-active (decoration-background-active decoration)
        :background-inactive (decoration-background-inactive decoration)
        :bar (decoration-bar decoration)
        :bar-height (decoration-bar-height decoration)
        :bar-font (decoration-bar-font decoration)
        :title-colour-active (decoration-title-colour-active decoration)
        :title-colour-inactive (decoration-title-colour-inactive decoration)
        :tab-max-width (decoration-tab-max-width decoration)
        :tab-gap (decoration-tab-gap decoration)
        :bar-position (decoration-bar-position decoration)))

(defun decoration-over (base overrides)
  "The decoration BASE is, with every key in OVERRIDES replaced by its value.

OVERRIDES is a property list as a (rule ...) section writes it, so a rule that names
one key changes that key and leaves the rest of the frame's chrome as the (decoration
...) section or the built-in default said.  Returns a new DECORATION."
  (apply #'make-decoration
         (loop for (key value) on (decoration-plist base) by #'cddr
               append (list key (if (member key overrides) (getf overrides key) value)))))

(defparameter +plain-decoration+
  (%make-decoration :border-width 0 :bar :never
                    :background-active #x00000000
                    :background-inactive #x00000000)
  "The decoration a frame has when the configuration says nothing about decorations.

No border, no bar and nothing behind the client: a session that has not asked for chrome
draws only its clients' rectangles and leaves the rest of the output as it was, which
makes a border something a configuration asks for rather than a built-in.  Every value
is still present, so a section that sets one key keeps the rest.")

(defparameter +bar-text-padding+ 4
  "Space between a bar's edge and its text, in layout pixels.")

(defun decoration-bar-drawn-p (decoration)
  "True when DECORATION draws a bar for a frame.

:AUTO and :ALWAYS draw one and :NEVER does not.  A client that has not asked for
server-side decoration is a client with no preference, so :AUTO draws the bar for it: a
frame with no title at all is worse than a frame whose title is doubled."
  (and (plusp (decoration-bar-height decoration))
       (not (eq (decoration-bar decoration) :never))))

;;; ---------------------------------------------------------------------------
;;; Geometry
;;; ---------------------------------------------------------------------------

(defun frame-content-rect (decoration x y width height)
  "Four values: the rectangle inside DECORATION's border and bar in X, Y, WIDTH, HEIGHT.

X, Y, WIDTH and HEIGHT are a frame's outer rectangle, as its layout gives it.  The
border is taken from all four sides and the bar from the top or the bottom, whichever
BAR-POSITION says.  That inner rectangle is what the frame's shown client is configured
to, so dragging, hit testing and the client's own pixels all agree with the chrome.  A
frame too small to hold its chrome still answers a rectangle at least one pixel wide and
high, because a client is asked for a size and zero is not one."
  (let* ((border (max 0 (decoration-border-width decoration)))
         (bar (if (decoration-bar-drawn-p decoration)
                  (max 0 (decoration-bar-height decoration))
                  0))
         (top (if (eq (decoration-bar-position decoration) :bottom) 0 bar))
         (bottom (if (eq (decoration-bar-position decoration) :bottom) bar 0)))
    (values (+ x border)
            (+ y border top)
            (max 1 (- width (* 2 border)))
            (max 1 (- height (* 2 border) bottom top)))))

(defun frame-bar-rect (decoration x y width height)
  "The bar's rectangle inside DECORATION in X, Y, WIDTH, HEIGHT, or NIL.

Answers (X Y WIDTH HEIGHT) inside the frame's border, at the top or the bottom as
BAR-POSITION says, or NIL when DECORATION draws no bar.  The bar spans the frame's inner
width: the border is beside it, not over it."
  (when (decoration-bar-drawn-p decoration)
    (let* ((border (max 0 (decoration-border-width decoration)))
           (bar-height (max 0 (decoration-bar-height decoration)))
           (inner-x (+ x border))
           (inner-width (max 1 (- width (* 2 border))))
           (bar-y (if (eq (decoration-bar-position decoration) :bottom)
                      (- (+ y height) border bar-height)
                      (+ y border))))
      (list inner-x bar-y inner-width bar-height))))

(defun frame-title-text (frame)
  "The text FRAME's bar shows: its shown client's title, else its application id, else \"\".

The title is what a person reads, and the application id is the honest second choice: a
client that sets no title still says what it is.  An empty frame answers the empty
string, which is a bar with no text rather than a bar with nothing to say."
  (let ((client (frame-shown-client frame)))
    (or (and client (cf:window-title client)) "")))

;;; ---------------------------------------------------------------------------
;;; The nodes a frame draws
;;; ---------------------------------------------------------------------------

(defstruct (frame-decoration-nodes (:constructor %make-frame-decoration-nodes))
  "The scene nodes one frame draws its decoration with.

BACKGROUND is the rectangle behind the frame's contents; BORDERS are the four
rectangles of the border, in the order top, bottom, left, right; TITLE is the text
node in the bar.  ANCHOR is the client node the block is placed beneath, so the block
follows the tab the frame shows.  RECT, ACTIVE, VISIBLE and DECORATION are the values
the last drawing used, which is what lets a commit redraw a bar without being told the
frame's geometry again.  SCENE is the scene the nodes belong to."
  (scene nil)
  (background nil)
  (borders nil)
  (title nil)
  (anchor nil)
  (rect nil)
  (active nil)
  (visible nil)
  (decoration nil))

(defun make-frame-decoration-nodes (scene)
  "The nodes a frame draws with in SCENE, created but not yet placed.

One background rectangle, four border rectangles and one text node for the bar, all
one pixel square until the first drawing sizes them.  Returns the node record."
  (%make-frame-decoration-nodes
   :scene scene
   :background (scene:make-rect-node 1 1 0)
   :borders (loop repeat 4 collect (scene:make-rect-node 1 1 0))
   :title (scene:make-text-node "")))

(defun decoration-nodes (frame scene)
  "FRAME's decoration nodes in SCENE, creating them on first use."
  (or (frame-decoration-nodes frame)
      (setf (frame-decoration-nodes frame) (make-frame-decoration-nodes scene))))

(defun place-decoration-nodes (nodes anchor)
  "Put NODES' rectangles and text directly beneath ANCHOR in NODES' scene.

ANCHOR is the frame's shown client node, or NIL for a frame with no visible client, in
which case the block goes to the bottom of the stack.  Placing the block beneath the
client is what makes a border belong to the window it surrounds: a client raised by a
click takes its decoration with it only as far as the block's own place in the stack
allows, and a tab that is not shown has no decoration of its own.  Returns NODES."
  (let* ((scene (frame-decoration-nodes-scene nodes))
         (background (frame-decoration-nodes-background nodes))
         (borders (frame-decoration-nodes-borders nodes))
         (title (frame-decoration-nodes-title nodes))
         (ordered (list* background (append borders (list title)))))
    ;; Beneath a node is inserted immediately before it, so the order of insertion is
    ;; the order of drawing; with no anchor each insertion goes to the bottom, which
    ;; means the block is placed in reverse.
    (dolist (node (if anchor ordered (reverse ordered)))
      (scene:scene-place-node-below scene node :below anchor))
    (setf (frame-decoration-nodes-anchor nodes) anchor))
  nodes)

(defun set-decoration-rect (node x y width height colour visible)
  "Draw NODE as a filled rectangle at X, Y, WIDTH, HEIGHT in COLOUR, or hide it.

WIDTH and HEIGHT are at least one pixel, because a rectangle node with no size has
nothing to draw and a zero-size node in the scene is a draw item that paints nothing.
Returns NODE."
  (scene:set-node-position node x y)
  (scene:set-node-size node (max 1 width) (max 1 height))
  (setf (scene:rect-node-color node) colour
        (scene:node-visible-p node) (and visible t))
  node)

(defun sync-frame-decoration (scene frame x y width height
                              &key (decoration (or (frame-decoration frame)
                                                   +plain-decoration+))
                                   (active nil)
                                   (visible t))
  "Draw FRAME's decoration in SCENE for the rectangle X, Y, WIDTH, HEIGHT.

DECORATION is the frame's values, ACTIVE says whether the frame holds the keyboard and
therefore which colours are used, and VISIBLE says whether the frame is on screen.  The
frame's background, four border rectangles and bar text are created on first use and
then moved, resized, recoloured or hidden, so the nodes outlive a layout change and the
scene's own diff repaints only what changed.  Returns FRAME."
  (let* ((nodes (decoration-nodes frame scene))
         (background (frame-decoration-nodes-background nodes))
         (borders (frame-decoration-nodes-borders nodes))
         (title (frame-decoration-nodes-title nodes))
         (anchor (let ((client (frame-shown-client frame)))
                   (and client (cf:surface-scene-node client))))
         (border (max 0 (decoration-border-width decoration)))
         (border-colour (if active
                            (decoration-border-active decoration)
                            (decoration-border-inactive decoration)))
         (background-colour (if active
                                (decoration-background-active decoration)
                                (decoration-background-inactive decoration)))
         (bar (frame-bar-rect decoration x y width height)))
    (setf (frame-decoration-nodes-scene nodes) scene
          (frame-decoration-nodes-decoration nodes) decoration
          (frame-decoration-nodes-rect nodes) (list x y width height)
          (frame-decoration-nodes-active nodes) active
          (frame-decoration-nodes-visible nodes) visible)
    (unless (and (eq anchor (frame-decoration-nodes-anchor nodes))
                 (scene:node-parent background))
      (place-decoration-nodes nodes anchor))
    (set-decoration-rect background x y width height background-colour visible)
    (destructuring-bind (top bottom left right) borders
      (let ((side-height (max 0 (- height (* 2 border)))))
        (set-decoration-rect top x y width border border-colour
                             (and visible (plusp border)))
        (set-decoration-rect bottom x (- (+ y height) border) width border
                             border-colour (and visible (plusp border)))
        (set-decoration-rect left x (+ y border) border side-height border-colour
                             (and visible (plusp border) (plusp side-height)))
        (set-decoration-rect right (- (+ x width) border) (+ y border) border
                             side-height border-colour
                             (and visible (plusp border) (plusp side-height)))))
    (if (and visible bar)
        (let* ((padding +bar-text-padding+)
               (room (max 0 (- (third bar) (* 2 padding))))
               (text (font:truncate-text (frame-title-text frame) room))
               (colour (if active
                           (decoration-title-colour-active decoration)
                           (decoration-title-colour-inactive decoration))))
          (setf (scene:text-node-text title) text
                (scene:text-node-colour title) colour)
          (scene:set-node-position
           title
           (+ (first bar) padding)
           (+ (second bar) (max 0 (floor (- (fourth bar) (font:text-height)) 2))))
          (setf (scene:node-visible-p title) (and (plusp (length text)) t)))
        (progn
          (setf (scene:text-node-text title) ""
                (scene:node-visible-p title) nil)))
    ;; The bar's own rectangle is not a node: the frame's background is already the
    ;; colour behind it, and the text is drawn on that.  A frame with a bar and no
    ;; client therefore still shows the bar's colour and border, which is what makes an
    ;; empty slot visible before it is filled.
    frame))

(defun frame-decoration-title (frame)
  "The text node FRAME's bar draws, or NIL before the frame has been drawn.

The node is the frame's own and outlives a title change, so a caller that wants to read
or check what the bar says asks the frame rather than searching the scene."
  (let ((nodes (frame-decoration-nodes frame)))
    (and nodes (frame-decoration-nodes-title nodes))))

(defun hide-frame-decoration (frame)
  "Take FRAME's decoration off the screen without forgetting its geometry.

Hiding is a frame that a hidden group owns: the nodes keep their place and size so that
showing the group again draws them where they were.  Returns FRAME."
  (let ((nodes (frame-decoration-nodes frame)))
    (when nodes
      (dolist (node (list* (frame-decoration-nodes-background nodes)
                           (append (frame-decoration-nodes-borders nodes)
                                   (list (frame-decoration-nodes-title nodes)))))
        (when node
          (setf (scene:node-visible-p node) nil))))
    frame))

(defun remove-frame-decoration (frame)
  "Take FRAME's decoration nodes out of the scene.

A frame that is thrown away takes its chrome with it.  Hiding would be enough for the
picture and not for the scene: an invisible node stays in the draw list, so a session
that closes and reopens windows would collect them.  Idempotent.  Returns FRAME."
  (let ((nodes (frame-decoration-nodes frame)))
    (when nodes
      (dolist (node (list* (frame-decoration-nodes-background nodes)
                           (append (frame-decoration-nodes-borders nodes)
                                   (list (frame-decoration-nodes-title nodes)))))
        (when node (scene:scene-remove-node node)))
      (setf (frame-decoration-nodes frame) nil)))
  frame)

(defun resync-frame-decoration (frame)
  "Draw FRAME's decoration again with the values the last drawing used.

A client's title or application id can change without a layout: the client sets a new
title and commits, and the bar is the only thing that owes a different picture.  The
nodes remember the rectangle, the focus and the visibility, so the drawing is repeated
with them and only the changed text is new.  Does nothing for a frame that has never
been drawn.  Returns FRAME."
  (let* ((nodes (frame-decoration-nodes frame))
         (rect (and nodes (frame-decoration-nodes-rect nodes))))
    (when (and nodes rect)
      (destructuring-bind (x y width height) rect
        (sync-frame-decoration (frame-decoration-nodes-scene nodes) frame x y width height
                               :decoration (frame-decoration-nodes-decoration nodes)
                               :active (frame-decoration-nodes-active nodes)
                               :visible (frame-decoration-nodes-visible nodes))))
    frame))
