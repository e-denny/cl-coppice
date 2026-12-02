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

(defconstant +region-int-max+ (1- (expt 2 31))
  "The largest coordinate a pixman box can hold: 32-bit signed.")

(defconstant +region-int-min+ (- (expt 2 31)))

(defun region-add (region x y width height)
  "Add a WIDTH x HEIGHT rectangle at X, Y to REGION; returns REGION.

A degenerate rectangle adds nothing -- a client is allowed to damage zero pixels, and
pixman would rather not be asked.  A rectangle pixman cannot *represent* adds nothing
either: its boxes are 32-bit signed, and `x1 > x2' is what it logs as `Invalid
rectangle passed'.  Callers clip to their surface or target first (D79); this is the
one place that guarantees a bad rectangle never reaches pixman, whatever the caller."
  (when (and (plusp width) (plusp height)
             (<= +region-int-min+ x +region-int-max+)
             (<= +region-int-min+ y +region-int-max+)
             (<= (+ x width) +region-int-max+)
             (<= (+ y height) +region-int-max+))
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
  "INTO := FROM intersected with a WIDTH x HEIGHT rectangle at X, Y.

The same representability rule as REGION-ADD: a rectangle pixman cannot hold clears
the result rather than reaching it (D79)."
  (if (and (plusp width) (plusp height)
           (<= +region-int-min+ x +region-int-max+)
           (<= +region-int-min+ y +region-int-max+)
           (<= (+ x width) +region-int-max+)
           (<= (+ y height) +region-int-max+))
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
;;; Client buffers: the facts both renderers must agree about
;;; ---------------------------------------------------------------------------
;;
;; A client can hand us its pixels two ways: as bytes in a wl_shm pool, which the
;; renderer reads in place or uploads, or as a dma-buf, which the GPU imports as an
;; EGLImage (D72).  Everything above the renderer -- the scene's placement, the
;; opaque optimisation, the damage arithmetic -- needs the same three facts from
;; either: how big it is, whether it has alpha, and whether it can be drawn right
;; now.  They are generics because the answer is a property of the buffer's kind,
;; and the alternative is a `typecase' in the scene that would have to learn about
;; every future one.

(defgeneric buffer-pixel-width (buffer)
  (:documentation "BUFFER's width in its own pixels, not in layout coordinates."))

(defgeneric buffer-pixel-height (buffer)
  (:documentation "BUFFER's height in its own pixels."))

(defgeneric buffer-opaque-p (buffer)
  (:documentation
   "True when BUFFER has no alpha channel whose values mean anything.

An XRGB buffer's fourth byte is undefined, so it must be drawn with blending off --
both because its pixels hide whatever is beneath them and because blending an
alpha the client never wrote is a colour nobody asked for (D48)."))

(defgeneric buffer-drawable-p (buffer)
  (:documentation
   "Can BUFFER be read as pixels right now?

A buffer is drawable when it has not been destroyed, has a positive size, and its
pixels are still addressable -- a pool still mapped for wl_shm, a successful import
for a dma-buf.  The protocol's state machine refuses everything else, but a buffer
can outlive the mapping that gave it a pointer for a moment, and a snapshot must not
be the thing that follows it there."))

(defmethod buffer-pixel-width ((buffer wayland.server:shm-buffer))
  (wayland.server:shm-buffer-width buffer))

(defmethod buffer-pixel-height ((buffer wayland.server:shm-buffer))
  (wayland.server:shm-buffer-height buffer))

(defmethod buffer-opaque-p ((buffer wayland.server:shm-buffer))
  "XRGB8888 has an undefined fourth byte; ARGB8888 is premultiplied and not opaque."
  (= (wayland.server:shm-buffer-format buffer) 1))

(defmethod buffer-drawable-p ((buffer wayland.server:shm-buffer))
  (and buffer
       (not (wayland.server:resource-destroyed-p buffer))
       (plusp (buffer-pixel-width buffer))
       (plusp (buffer-pixel-height buffer))
       (let ((pool (wayland.server:shm-buffer-pool buffer)))
         (and pool (wayland.server:shm-pool-mapping pool) t))))

;;; ---------------------------------------------------------------------------
;;; A client's dma-buf
;;; ---------------------------------------------------------------------------
;;
;; The buffer type linux-dmabuf creates (D72).  It is a wl_buffer like a shm buffer --
;; the same release, the same lifetime rules -- and what is new is that its pixels
;; live in somebody else's GPU memory and have to be imported *once* per renderer.
;; The import is the renderer's business (only a GPU can make one), so it is stored
;; here as an opaque object and created through a generic the renderer implements.

(defstruct (dmabuf-plane (:constructor make-dmabuf-plane (fd offset stride modifier)))
  (fd -1 :type fixnum)
  (offset 0 :type integer)
  (stride 0 :type integer)
  (modifier 0 :type integer))

(defclass dmabuf-buffer (wayland.server:resource)
  ((width :initarg :width :initform 0 :accessor dmabuf-buffer-width)
   (height :initarg :height :initform 0 :accessor dmabuf-buffer-height)
   (fourcc :initarg :fourcc :initform 0 :accessor dmabuf-buffer-fourcc)
   (modifier :initarg :modifier :initform 0 :accessor dmabuf-buffer-modifier)
   (flags :initarg :flags :initform 0 :accessor dmabuf-buffer-flags)
   ;; One per plane, in plane order.  This stack supports the single-plane 32-bit
   ;; formats only (D72), so the list has one entry; the protocol's multi-plane and
   ;; YUV formats wait for a conversion shader and are not advertised.
   (planes :initarg :planes :initform nil :accessor dmabuf-buffer-planes)
   (opaque-p :initarg :opaque-p :initform nil :accessor dmabuf-buffer-opaque-p)
   ;; (RENDERER . IMPORT), one entry per renderer that has imported the buffer.  A
   ;; buffer is imported once and drawn many times, and a compositor that swapped
   ;; renderers would need one per renderer; the alist is the general shape.
   (imports :initform nil :accessor dmabuf-buffer-imports)
   ;; Set by a create_immed whose import failed: the client has a wl_buffer that
   ;; cannot be drawn, which the protocol allows the server to hand back with a
   ;; `failed' event rather than disconnecting a client that merely guessed wrong.
   (failed-p :initform nil :accessor dmabuf-buffer-failed-p)
   (in-use-p :initform nil :accessor dmabuf-buffer-in-use-p)
   (released-p :initform t :accessor dmabuf-buffer-released-p))
  (:documentation
   "A wl_buffer whose pixels are dma-buf planes rather than shared memory.

WIDTH, HEIGHT, FOURCC and MODIFIER describe the pixels; PLANES is where they are.
OPAQUE-P is the format's answer (an XRGB-style format has no usable alpha), and
IMPORTS is the renderer's opaque import object, made once and reused."))

(defmethod buffer-pixel-width ((buffer dmabuf-buffer))
  (dmabuf-buffer-width buffer))

(defmethod buffer-pixel-height ((buffer dmabuf-buffer))
  (dmabuf-buffer-height buffer))

(defmethod buffer-opaque-p ((buffer dmabuf-buffer))
  (dmabuf-buffer-opaque-p buffer))

(defmethod buffer-drawable-p ((buffer dmabuf-buffer))
  (and buffer
       (not (wayland.server:resource-destroyed-p buffer))
       (not (dmabuf-buffer-failed-p buffer))
       (plusp (dmabuf-buffer-width buffer))
       (plusp (dmabuf-buffer-height buffer))
       (plusp (length (dmabuf-buffer-imports buffer)))))

;;; ---------------------------------------------------------------------------
;;; The other direction: a surface rectangle in the buffer's own pixels
;;; ---------------------------------------------------------------------------
;;
;; TRANSFORM-MATRIX above maps a point of the rectangle a buffer is drawn into back
;; onto the buffer's pixels, which is what both renderers need to *draw*.  A client's
;; damage runs the other way: it is stated in surface-local coordinates, and the
;; renderer that keeps a copy of the pixels needs to know which of them changed.  It
;; is the same table, read in the same direction -- a surface point is a display
;; point -- so the two answers cannot disagree, which is the whole reason damage may
;; be used to update a copy (D81).

(defun surface-rect-to-buffer-rect (rect layout-width layout-height
                                    buffer-width buffer-height transform)
  "(X Y WIDTH HEIGHT) surface-local as a rectangle in BUFFER's pixels.

LAYOUT-WIDTH/HEIGHT are the surface's size in layout coordinates (its buffer's size
with the transform applied and the buffer scale divided out), which is the space a
client's damage is stated in.  The result is clipped to the buffer and may be empty
(zero width) for a rectangle that falls outside it entirely.

A quarter turn maps a rectangle to a rectangle, so two corners are enough.  They are
rounded *outwards*: covering a pixel too many costs a texel of upload, and missing one
leaves a stale pixel on screen for as long as the buffer lives."
  (destructuring-bind (x y width height) rect
    (let ((matrix (transform-matrix buffer-width buffer-height
                                    layout-width layout-height transform)))
      (destructuring-bind (a b tx c d ty &rest _) matrix
        (declare (ignore _))
        (flet ((source-x (dx dy) (+ (* a dx) (* b dy) tx))
               (source-y (dx dy) (+ (* c dx) (* d dy) ty)))
          (let* ((far-x (source-x (+ x width) (+ y height)))
                 (far-y (source-y (+ x width) (+ y height)))
                 (near-x (source-x x y))
                 (near-y (source-y x y))
                 (left (min buffer-width (max 0 (floor (min near-x far-x)))))
                 (top (min buffer-height (max 0 (floor (min near-y far-y)))))
                 (right (min buffer-width (ceiling (max near-x far-x))))
                 (bottom (min buffer-height (ceiling (max near-y far-y)))))
            (list left top (max 0 (- right left)) (max 0 (- bottom top)))))))))

(defgeneric note-buffer-damage (buffer surface damage)
  (:documentation
   "BUFFER's pixels that DAMAGE (surface-local rectangles) says have changed.

A compositor calls this when a surface commits: the damage a client reports is the
only statement anyone makes about its pixels between two draws, and a renderer that
has copied them somewhere it trusts has no other way to learn what to re-read.  The
default does nothing, which is honest for a buffer kind or a renderer that keeps no
copy -- the reference renderer reads the mapping every frame.")
  (:method (buffer surface damage)
    (declare (ignore buffer surface damage))
    nil))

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

(defgeneric dmabuf-buffer-import (renderer buffer)
  (:documentation
   "RENDERER's import of BUFFER, created on first use, or NIL when it cannot.

An import is the renderer's own object: an EGLImage and a texture for the GPU
renderer, nothing for a renderer that cannot sample a dma-buf.  The default answer
is NIL, which is exactly the truth -- a renderer with no import path cannot draw a
dma-buf -- and it is why ADVERTISE-DMABUF-P has to ask the renderer rather than the
protocol.")
  (:method ((renderer renderer) (buffer dmabuf-buffer))
    (declare (ignore renderer buffer))
    nil))

(defgeneric release-dmabuf-buffer-import (renderer buffer)
  (:documentation
   "Free RENDERER's import of BUFFER.  A second call, or a renderer that never
imported it, is a no-op.")
  (:method ((renderer renderer) (buffer dmabuf-buffer))
    (declare (ignore renderer buffer))
    nil))

(defgeneric release-buffer-texture (renderer buffer)
  (:documentation
   "Free RENDERER's copy of BUFFER's pixels, if it keeps one; a no-op otherwise.

The reference renderer keeps none -- it composites straight out of the client's
mapping -- and a GPU renderer keeps a texture per buffer.  This is the one operation
the renderer's side of the cache has to expose, because the buffer's side of the list
is walked by RELEASE-BUFFER-CACHES, which lives out here.")
  (:method ((renderer renderer) buffer)
    (declare (ignore renderer buffer))
    nil))

(defgeneric release-buffer-caches (buffer)
  (:documentation
   "Free every renderer's copy of BUFFER's pixels: what its destroy function does.

An import for a dma-buf (one EGLImage and one texture per renderer), a texture for a
shared-memory buffer.  Two kinds of copy, one lifetime, and the destroy function is
the only moment at which either can be given back.")
  (:method ((buffer dmabuf-buffer))
    (dolist (entry (copy-list (dmabuf-buffer-imports buffer)))
      (release-dmabuf-buffer-import (car entry) buffer))
    (setf (dmabuf-buffer-imports buffer) nil)
    nil)
  (:method ((buffer wayland.server:shm-buffer))
    (dolist (entry (copy-list (wayland.server:shm-buffer-caches buffer)))
      (release-buffer-texture (car entry) buffer))
    (setf (wayland.server:shm-buffer-caches buffer) nil)
    nil)
  (:method (buffer)
    (declare (ignore buffer))
    nil))

(defgeneric renderer-dmabuf-p (renderer)
  (:documentation
   "True when RENDERER can import a client's dma-buf and draw it.

This is the question ADVERTISE-DMABUF-P asks before offering the global: a
compositor that offered zwp_linux_dmabuf_v1 from a pixman session would promise an
import it cannot perform (D72).")
  (:method ((renderer renderer)) nil))

(defgeneric renderer-dmabuf-formats (renderer)
  (:documentation
   "The (FOURCC . MODIFIERS) pairs RENDERER can import, as the driver answered.

A format with no importable modifier is a pair whose MODIFIERS is empty; that is a
different statement from not offering the format, and linux-dmabuf's feedback says so
with DRM_FORMAT_MOD_INVALID (D72).  A renderer with no import path answers NIL, which
is why the protocol half cannot advertise a format the renderer would refuse.")
  (:method ((renderer renderer)) nil))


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

;;; ---------------------------------------------------------------------------
;;; What a frame cost the *card*
;;; ---------------------------------------------------------------------------
;;
;; A frame has two costs and they are measured by different clocks.  The compositor's
;; own is CPU time -- what DRAW-MS counts, and what a frame log's DRAW= reports (D113).
;; The other is the GPU's: the microseconds between the first and the last command the
;; card executes for that frame, which no number on this side of the driver can infer.
;; It is asked for with a timer query when the driver has one (GL_EXT_disjoint_timer_query
;; is the GLES2 spelling), and the answer arrives one or two frames late -- a query
;; cannot be waited for without stalling the very pipeline it is measuring, so a frame
;; line reports the most recent *completed* measurement.  A renderer that cannot ask
;; answers NIL and nothing is printed: a made-up GPU time is worse than none (D136).

(defgeneric begin-gpu-timing (renderer)
  (:documentation
   "Start measuring the GPU time of the frame about to be drawn, if this renderer can.

Called by a frame before its first draw and paired with END-GPU-TIMING.  A renderer that
has no timer query does nothing, and every call is a no-op that costs nothing.")
  (:method ((renderer renderer)) nil))

(defgeneric end-gpu-timing (renderer)
  (:documentation
   "Stop measuring this frame's GPU time; harvest any result older queries now hold.

Answers the number of seconds of the most recently completed measurement, or NIL when
there is none yet -- the caller of a fresh measurement gets the previous frame's.")
  (:method ((renderer renderer)) nil))

(defgeneric gpu-frame-seconds (renderer)
  (:documentation
   "The most recent completed GPU measurement, in seconds, or NIL if there is none.

The one-frame lag is the price of not stalling the pipeline (see BEGIN-GPU-TIMING).")
  (:method ((renderer renderer)) nil))

(defgeneric gpu-timing-available-p (renderer)
  (:documentation
   "Can this renderer measure the card's time, or only the CPU's?

The diagnostic a startup line needs: a run whose frame log has no `gpu=' must be able to
say whether that is because the driver has no timer query or because the compositor never
asked it.")
  (:method ((renderer renderer)) nil))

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

(defgeneric renderer-begin-pass (renderer)
  (:documentation
   "Tell RENDERER that a pass of drawing is about to start on one of its targets.

This is the seam's one statement about *when*: a renderer is told that the drawing
it is about to do belongs to a new pass, and the scene calls it exactly once per
call to SCENE-RENDER-ITEMS, so no backend can forget it.  A renderer that keeps
something between draws -- a texture of a client's pixels, for one -- ages it here:
nothing the pass that is starting will draw can be older than the pass itself, which
is the whole safety property a policy that evicts what a renderer does not need has
to have (D82).

The default does nothing, which is the truth for a renderer that keeps nothing.
Nothing a caller does depends on the answer, so a renderer that ignores this is
correct, just unbounded.")
  (:method ((renderer renderer))
    (declare (ignore renderer))
    nil))
