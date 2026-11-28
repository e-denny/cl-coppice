;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The renderer seam: what a frame is drawn *with* (D69).
;;;;
;;;; A compositor draws a scene into a target, and this package is the interface
;;;; between the two.  A renderer owns whatever it takes to draw -- nothing at all
;;;; for the reference pixman renderer, a device and a GL context for a GPU one.
;;;; A target is one drawable surface: a renderer behind it, a size and a stride in
;;;; device pixels, and whatever the renderer keeps to write into it.
;;;;
;;;; The seam exists because there are two implementations and there will be two
;;;; consumers.  The pixman renderer came first and is the definition of correct
;;;; (docs/memory-and-rendering.md §6-§7); the GLES2 renderer draws the same
;;;; scene through textures and framebuffers.  Anything both must agree about --
;;;; the geometry of a scaled or rotated buffer, the meaning of a clip, the colour
;;;; of a fill -- is decided here, once, so that "the GPU drew it wrong" can only
;;;; ever be one of two things: a bug in the renderer, or a disagreement that this
;;;; file should have prevented.
;;;;
;;;; Regions live here rather than in the pixman renderer.  A region is pixman's
;;;; set algebra over rectangles, and it is the currency of *where* to draw: the
;;;; damage a frame owes, the clip an item is drawn through, the area an opaque
;;;; surface hides.  Both renderers consume those rectangles, and a GL renderer
;;;; scissors with them exactly as pixman clips with them, so putting them behind
;;;; the interface keeps one implementation of one answer.  libpixman is therefore
;;;; this package's dependency, and its one: the seam draws nothing.

(in-package #:cl-user)

(in-package #:cf.render)

;;; ---------------------------------------------------------------------------
;;; The library
;;; ---------------------------------------------------------------------------
;;
;; libpixman is loaded here and nowhere else (D4).  The renderer below uses it to
;; draw; the seam uses it only for regions, but one load is one load.

(cffi:define-foreign-library libpixman
  (:unix (:or "libpixman-1.so.0" "libpixman-1.so")))

(cffi:use-foreign-library libpixman)

;;; ---------------------------------------------------------------------------
;;; Regions: damage and clip
;;; ---------------------------------------------------------------------------
;;
;; A pixman region is a set of rectangles kept normalised by pixman (unioned,
;; sorted, merged, emptied), and it is the currency of everything that decides *where*
;; to draw: the damage a frame has to repaint, the clip an item is drawn through, and
;; the area an opaque surface hides from the surfaces under it (docs/memory-and-rendering.md §7).
;;
;; pixman_region32_t is a box (four int32s) and a pointer to its rectangle array, so
;; the Lisp side holds one address and pixman owns everything behind it.  The struct is
;; never read field by field: the accessors below are the whole interface.

(cffi:defcstruct pixman-region32
  (x1 :int32) (y1 :int32) (x2 :int32) (y2 :int32)
  (data :pointer))

(cffi:defcfun ("pixman_region32_init" %region-init) :void
  (region :pointer))

(cffi:defcfun ("pixman_region32_init_rect" %region-init-rect) :void
  (region :pointer) (x :int) (y :int) (width :unsigned-int) (height :unsigned-int))

(cffi:defcfun ("pixman_region32_fini" %region-fini) :void
  (region :pointer))

(cffi:defcfun ("pixman_region32_clear" %region-clear-foreign) :void
  (region :pointer))

(cffi:defcfun ("pixman_region32_union" %region-union-foreign) :pointer
  (destination :pointer) (a :pointer) (b :pointer))

(cffi:defcfun ("pixman_region32_union_rect" %region-union-rect-foreign) :pointer
  (destination :pointer) (source :pointer)
  (x :int) (y :int) (width :unsigned-int) (height :unsigned-int))

(cffi:defcfun ("pixman_region32_intersect" %region-intersect-foreign) :pointer
  (destination :pointer) (a :pointer) (b :pointer))

(cffi:defcfun ("pixman_region32_intersect_rect" %region-intersect-rect-foreign) :pointer
  (destination :pointer) (source :pointer)
  (x :int) (y :int) (width :unsigned-int) (height :unsigned-int))

(cffi:defcfun ("pixman_region32_subtract" %region-subtract-foreign) :pointer
  (destination :pointer) (a :pointer) (b :pointer))

(cffi:defcfun ("pixman_region32_copy" %region-copy-foreign) :pointer
  (destination :pointer) (source :pointer))

(cffi:defcfun ("pixman_region32_translate" %region-translate-foreign) :void
  (region :pointer) (x :int) (y :int))

(cffi:defcfun ("pixman_region32_not_empty" %region-not-empty) :int
  (region :pointer))

(cffi:defcfun ("pixman_region32_n_rects" %region-n-rects) :int
  (region :pointer))

(cffi:defcfun ("pixman_region32_rectangles" %region-rectangles-foreign) :pointer
  (region :pointer) (n :pointer))

(cffi:defcfun ("pixman_region32_extents" %region-extents-foreign) :pointer
  (region :pointer))

(defstruct (region (:constructor %make-region (pointer)))
  ;; A region is one allocation that pixman may resize behind it; the Lisp object
  ;; is the address and nothing else.  Every function below takes regions, never
  ;; bare pointers, so the address never leaks into the scene.
  (pointer (cffi:null-pointer) :type cffi:foreign-pointer))

(defun make-region (&key (x 0) (y 0) (width 0) (height 0))
  "An empty region, or the single WIDTH x HEIGHT rectangle at X, Y.

INIT-RECT initialises as well as sets, so calling INIT first would allocate a
rectangle block that is then leaked."
  (let* ((pointer (cffi:foreign-alloc '(:struct pixman-region32)))
         (region (%make-region pointer)))
    (if (and (plusp width) (plusp height))
        (%region-init-rect pointer x y width height)
        (%region-init pointer))
    region))

(defun destroy-region (region)
  "Free REGION's rectangles and the region itself; a second call is a no-op."
  (let ((pointer (region-pointer region)))
    (unless (cffi:null-pointer-p pointer)
      (%region-fini pointer)
      (cffi:foreign-free pointer)
      (setf (region-pointer region) (cffi:null-pointer))))
  nil)

(declaim (inline region-pointer-or-nil))
(defun region-pointer-or-nil (region)
  (and region (region-pointer region)))

(defun region-clear (region)
  "Empty REGION; returns it."
  (%region-clear-foreign (region-pointer region))
  region)

(defun region-empty-p (region)
  "True when REGION covers no pixels."
  (or (null region)
      (zerop (%region-not-empty (region-pointer region)))))

(defun region-add (region x y width height)
  "Add a WIDTH x HEIGHT rectangle at X, Y to REGION; returns REGION.

A degenerate rectangle adds nothing -- a client is allowed to damage zero pixels,
and pixman would rather not be asked."
  (when (and (plusp width) (plusp height))
    (%region-union-rect-foreign (region-pointer region) (region-pointer region)
                                x y width height))
  region)

(defun region-add-box (region box)
  "Add a (X Y WIDTH HEIGHT) rectangle to REGION."
  (region-add region (first box) (second box) (third box) (fourth box)))

(defun region-union (into a b)
  "INTO := A union B.  Returns INTO; INTO may be A or B."
  (%region-union-foreign (region-pointer into) (region-pointer a) (region-pointer b))
  into)

(defun region-intersect (into a b)
  "INTO := A intersected with B.  Returns INTO; INTO may be A or B."
  (%region-intersect-foreign (region-pointer into) (region-pointer a) (region-pointer b))
  into)

(defun region-subtract (into a b)
  "INTO := A minus B.  Returns INTO; INTO may be A or B (pixman handles the alias)."
  (%region-subtract-foreign (region-pointer into) (region-pointer a) (region-pointer b))
  into)

(defun region-copy (into from)
  "INTO := FROM.  Returns INTO."
  (%region-copy-foreign (region-pointer into) (region-pointer from))
  into)

(defun region-intersect-rect (into from x y width height)
  "INTO := FROM intersected with a WIDTH x HEIGHT rectangle at X, Y."
  (if (and (plusp width) (plusp height))
      (%region-intersect-rect-foreign (region-pointer into) (region-pointer from)
                                      x y width height)
      (region-clear into))
  into)

(defun region-set-rect (region x y width height)
  "REGION := the single WIDTH x HEIGHT rectangle at X, Y; returns REGION."
  (region-clear region)
  (region-add region x y width height))

(defun region-translate (region dx dy)
  "Move every rectangle of REGION by (DX, DY); returns it."
  (%region-translate-foreign (region-pointer region) dx dy)
  region)

(defun region-rectangles (region)
  "REGION as a list of (X Y WIDTH HEIGHT) rectangles.

Read straight off pixman's array -- four int32 per box -- so this does not need the
box struct to have been declared yet and cannot disagree with it about layout."
  (if (region-empty-p region)
      '()
      (cffi:with-foreign-object (count :int)
        (let ((pointer (%region-rectangles-foreign (region-pointer region) count))
              (n (cffi:mem-ref count :int)))
          (loop for index below n
                for base = (* index 4)
                collect (list (cffi:mem-aref pointer :int32 base)
                              (cffi:mem-aref pointer :int32 (+ base 1))
                              (- (cffi:mem-aref pointer :int32 (+ base 2))
                                 (cffi:mem-aref pointer :int32 base))
                              (- (cffi:mem-aref pointer :int32 (+ base 3))
                                 (cffi:mem-aref pointer :int32 (+ base 1)))))))))

(defun region-area (region)
  "The pixel area REGION covers and the number of rectangles it is made of.

BOUNDS are not AREA: the bounds of \"the top-left corner and the bottom-right corner\"
are the whole output, and a frame log that reports bounds cannot tell a background
repaint from two cursors.  This is the honest number, and it is what the frame line
prints."
  (let ((area 0) (count 0))
    (dolist (rect (region-rectangles region))
      (destructuring-bind (x y width height) rect
        (declare (ignore x y))
        (incf area (* width height))
        (incf count)))
    (values area count)))

(defun region-bounds (region)
  "The smallest rectangle containing REGION, as (X Y WIDTH HEIGHT); NIL when empty."
  (unless (region-empty-p region)
    (let ((extents (%region-extents-foreign (region-pointer region))))
      (let ((x1 (cffi:mem-aref extents :int32 0))
            (y1 (cffi:mem-aref extents :int32 1))
            (x2 (cffi:mem-aref extents :int32 2))
            (y2 (cffi:mem-aref extents :int32 3)))
        (list x1 y1 (- x2 x1) (- y2 y1))))))

;;; ---------------------------------------------------------------------------
;;; Transforms: buffer scale, and the eight buffer transforms
;;; ---------------------------------------------------------------------------
;;
;; A surface's buffer is drawn into a rectangle whose size the scene decides: a
;; client that drew at buffer scale 2 supplies twice the pixels of its surface, and
;; an output at scale 2 wants twice the pixels of the layout coordinate.  The ratio
;; between the two is what a renderer has to apply, and how it applies it is its own
;; business: pixman calls it a transform and maps *destination* to *source*, so the
;; matrices below read backwards at first glance (docs/memory-and-rendering.md §7);
;; a GL renderer calls the same numbers a scale and a texture-coordinate flip.
;;
;; The eight wl_output.transform values are the protocol's: 90/180/270 are
;; counter-clockwise rotations of the buffer contents, and the `flipped' family is a
;; flip around a vertical axis followed by the rotation (protocols/wayland/wayland.xml,
;; wl_output.transform).  Each matrix was checked against rendered pixels -- the
;; scene suite draws a 3x2 source through all eight and asserts the result -- so the
;; table is evidence, not an interpretation, and it is evidence for both renderers.

(defun buffer-display-size (buffer-width buffer-height transform)
  "The size a BUFFER-WIDTH x BUFFER-HEIGHT buffer occupies, after TRANSFORM.

A quarter turn swaps the axes; everything else keeps them."
  (if (oddp transform)
      (values buffer-height buffer-width)
      (values buffer-width buffer-height)))

(defun transform-matrix (buffer-width buffer-height display-width display-height transform)
  "Nine 16.16 values, row-major, mapping a destination point to a source point.

W/H are the buffer's pixels and DW/DH the rectangle it is drawn into.  For the
rotated transforms the two disagree by a swap, which is why they are passed
separately rather than derived here."
  (let ((w buffer-width) (h buffer-height)
        (dw (max 1 display-width)) (dh (max 1 display-height)))
    (multiple-value-bind (a b tx c d ty)
        (ecase transform
          ;; Each case is sx = a*dx + b*dy + tx, sy = c*dx + d*dy + ty.
          (0 (values (/ w dw) 0 0 0 (/ h dh) 0))
          (1 (values 0 (- (/ w dh)) w (/ h dw) 0 0))          ; 90 CCW
          (2 (values (- (/ w dw)) 0 w 0 (- (/ h dh)) h))     ; 180
          (3 (values 0 (/ w dh) 0 (- (/ h dw)) 0 h))         ; 270 CCW
          (4 (values (- (/ w dw)) 0 w 0 (/ h dh) 0))         ; flipped
          (5 (values 0 (/ w dh) 0 (/ h dw) 0 0))             ; flipped 90
          (6 (values (/ w dw) 0 0 0 (- (/ h dh)) h))         ; flipped 180
          (7 (values 0 (- (/ w dh)) w (- (/ h dw)) 0 h)))    ; flipped 270
      (list a b tx c d ty 0 0 1))))

;;; ---------------------------------------------------------------------------
;;; Renderers
;;; ---------------------------------------------------------------------------
;;
;; The object a target is made from, and the one class both implementations agree on.
;; It is a class rather than a symbol because a renderer is a resource: the
;; reference renderer owns nothing and a GPU renderer owns a device and a context
;; that have to be given back, and a caller that has the object can ask it to die.

(defclass renderer ()
  ((name :initarg :name :initform "renderer" :reader renderer-name)
   (description :initarg :description :initform nil :reader renderer-description))
  (:documentation
   "Something that turns a target and a scene into pixels.

NAME is a short string for logs and tests (`pixman', `gles2'); DESCRIPTION is one
sentence for a person.  A renderer that holds device resources owns their
teardown; the reference renderer holds none."))

(defvar *reference-renderer* nil
  "The renderer a caller means when it does not name one.

Installed by the reference renderer when it loads, because this package cannot
instantiate a renderer it does not know about.  Everything in a phase-4 session
draws through it; a session with a GPU renderer passes that renderer explicitly.")

(defun reference-renderer ()
  "The reference renderer, or an error explaining that it is not loaded."
  (or *reference-renderer*
      (error "no reference renderer is loaded (load cf.render.pixman)")))

;;; ---------------------------------------------------------------------------
;;; Targets
;;; ---------------------------------------------------------------------------
;;
;; A target is a rectangle of device pixels plus the renderer's own way of writing
;; into it.  The size and stride are the seam's because damage arithmetic, cursor
;; placement and readback all need them and must not depend on which renderer made
;; the target; the pixels are emphatically not, because a pixman target is memory
;; and a GL target is a framebuffer object.

(defclass render-target ()
  ((renderer :initarg :renderer :reader target-renderer)
   (width :initarg :width :reader target-width)
   (height :initarg :height :reader target-height)
   (stride :initarg :stride :reader target-stride))
  (:documentation
   "A drawable rectangle: WIDTH x HEIGHT device pixels, STRIDE bytes per row.

The renderer that made it is part of it, because every drawing call dispatches on
the target: there is exactly one way to draw into a target, and it is the way its
own renderer knows."))

(defgeneric make-render-target (renderer width height)
  (:documentation
   "A cleared WIDTH x HEIGHT target whose pixels RENDERER owns and will free.

This is the primitive; MAKE-TARGET is the convenience that names the reference
renderer for you."))

(defgeneric make-render-target-over-mapping (renderer pointer width height &key stride)
  (:documentation
   "A target over memory somebody else owns and keeps alive.

The pixels are not copied and not freed: DESTROY-TARGET releases only the
renderer's view of them.  POINTER is a foreign pointer to STRIDE x HEIGHT bytes,
and the caller keeps both valid for as long as the target is drawn into."))

(defun make-target (width height &key (renderer (reference-renderer)))
  "A cleared WIDTH x HEIGHT target, in the reference renderer unless one is named."
  (make-render-target renderer width height))

(defun make-target-over-pointer (pointer width height &key (stride (* width 4))
                                                        (renderer (reference-renderer)))
  "A target over POINTER, in the reference renderer unless one is named."
  (make-render-target-over-mapping renderer pointer width height :stride stride))

(defgeneric flush-target (target)
  (:documentation
   "Make everything drawn into TARGET visible to whatever reads it next.

For a pixman target this is nothing: the pixels are memory and a fill wrote them.  For
a GPU target it is a fence, because a driver may still be executing the frame when the
call returns -- and a scanout buffer is read by the *CRTC*, not by us, so a frame that
has not finished reaching the memory is a torn or stale screen.  A frame that is only
read back through the renderer needs no flush; a frame that is flipped does."))

(defgeneric destroy-target (target)
  (:documentation "Give TARGET's resources back.  A second call is a no-op."))

(defgeneric target-octets-copy (target)
  (:documentation
   "TARGET's pixels as a Lisp octet vector.

For screenshots, thumbnails and tests -- never for the render path, which draws
into the target's own memory."))

(defgeneric target-pixel (target x y)
  (:documentation
   "The premultiplied 0xAARRGGBB pixel at X, Y of TARGET, and its SETF.

A debugging and test accessor, not a render path: pixman reads the word out of memory
and a GPU target answers with a one-pixel readback, which costs what a readback of one
pixel costs.  It exists because a frame's correctness is judged in pixels, and
`ask the target' is the same question of either renderer."))

(defgeneric (setf target-pixel) (argb target x y)
  (:documentation "Set one pixel of TARGET; see TARGET-PIXEL."))

(defgeneric target-set-clip (target region)
  (:documentation
   "Draw only inside REGION until the clip is cleared; NIL means everywhere.

The renderer copies the region, so the caller may reuse it as soon as this
returns.  That is what the scene's per-item clips rely on, and a renderer that
kept the pointer would be a use-after-free waiting for a frame boundary."))

(defgeneric target-clear-clip (target)
  (:documentation "Remove TARGET's clip: draw everywhere again."))

(defgeneric copy-target-region (source target region)
  (:documentation
   "Copy REGION of SOURCE into the same place in TARGET, pixel for pixel.

This is the primitive a two-buffer backend needs to repair the frames one buffer
missed: the other buffer holds exactly that frame, and holds pixels that were
committed when whoever painted them said so (D74).  It is a copy, not a composite --
nothing is read out of a client's buffer, which is the whole point, because a client
that paints in place (Emacs uses one shm buffer for thousands of frames) is otherwise
read at a moment it did not choose, and a sample taken mid-paint is a one-refresh
flash of that window.

REGION is the source and destination rectangle at once, so the two targets must be
the same size and agree about which row is first; a renderer whose pair disagrees
answers NIL rather than draw the frame upside down.  The copy ignores TARGET's clip
and takes REGION as its own, because its caller is repairing a region, not drawing an
item."))

(defgeneric fill-target (target argb)
  (:documentation
   "Fill TARGET with a premultiplied 0xAARRGGBB colour, through its clip.

An opaque colour is written exactly, not blended: a partial repaint sets the clip
to its damage and calls this, and only the damaged rectangles may change."))

(defgeneric fill-rect (target x y width height argb)
  (:documentation
   "Fill one rectangle of TARGET with a premultiplied 0xAARRGGBB colour.

A rectangle hanging off the edge is drawn as much as fits and a degenerate one
draws nothing, both of which are the seam's contract rather than a detail of one
renderer: a window dragged past the edge goes through exactly this call."))

(defgeneric composite-buffer (target buffer &key x y width height transform filter)
  (:documentation
   "Draw a client's wl_shm BUFFER into the WIDTH x HEIGHT rectangle at X, Y.

WIDTH and HEIGHT default to the buffer's own size (the 1:1 case), so the ratio
between them and the buffer is the client's buffer scale.  TRANSFORM is a
wl_output.transform value and FILTER is :NEAREST or :BILINEAR.  Returns true when
it drew, NIL for a buffer format the renderer cannot draw."))

(defgeneric composite-bitmap (target octets width height &key x y dest-width dest-height)
  (:documentation
   "Draw premultiplied ARGB8888 OCTETS over TARGET at X, Y.

OVER, not SRC: a bitmap has transparent pixels and what is underneath must survive
them, which is what a cursor needs.  DEST-WIDTH and DEST-HEIGHT scale it."))
