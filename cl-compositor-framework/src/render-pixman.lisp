;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The pixman renderer: the reference implementation (docs/memory-and-rendering.md
;;;; §6-§7).
;;;;
;;;; Everything here is libpixman through CFFI -- CPU compositing, no EGL, no GPU
;;;; (D3: shm first, pixman as the definition of correct).  A target is a pixman
;;;; image over foreign memory; a source is a pixman image over a client's wl_shm
;;;; buffer, read in place.  Nothing is copied per frame unless the platform makes
;;;; us.
;;;;
;;;; This file implements `cf.render' for pixman (D69).  It is the interface's first
;;;; implementation and its definition of correct: a golden test comparing a GPU
;;;; frame against this one is comparing the GPU against the thing that was right
;;;; first, which is the only reason to have a reference renderer at all.

(in-package #:cl-user)

(in-package #:cf.render.pixman)

;; The library is loaded by the seam, which needs it for regions; the DEFCFUNs
;; below refer to that same loaded libpixman, so D3 and D4 still name one library
;; and one loader.

;;; ---------------------------------------------------------------------------
;;; pixman, by hand
;;; ---------------------------------------------------------------------------
;;
;; The format codes are pixman's `PIXMAN_FORMAT(bpp, type, a, r, g, b)' macro,
;; spelled out so the arithmetic can be checked against the header:
;;
;;   0x20028888 = (32 << 24) | (ARGB << 16) | (8 << 12) | (8 << 8) | (8 << 4) | 8
;;
;; a8r8g8b8 is what wl_shm calls ARGB8888 in memory: the 32-bit word is
;; 0xAARRGGBB, which little-endian stores as B, G, R, A.

(defconstant +format-a8r8g8b8+ #x20028888)
(defconstant +format-x8r8g8b8+ #x20020888)

(defconstant +op-src+ 1)
(defconstant +op-over+ 3)

(cffi:defcfun ("pixman_image_create_bits" %create-bits) :pointer
  (format :unsigned-int) (width :int) (height :int) (bits :pointer) (stride :int))

(cffi:defcfun ("pixman_image_unref" %image-unref) :int
  (image :pointer))

(cffi:defcfun ("pixman_image_composite32" %composite32) :void
  (op :unsigned-int)
  (source :pointer) (mask :pointer) (destination :pointer)
  (source-x :int) (source-y :int)
  (mask-x :int) (mask-y :int)
  (destination-x :int) (destination-y :int)
  (width :int) (height :int))

(defun pixman-format-for-shm (shm-format)
  "The pixman format code for a wl_shm format, or NIL if we do not render it."
  (declare (type integer shm-format))
  (cond ((= shm-format 0) +format-a8r8g8b8+)   ; argb8888, premultiplied
        ((= shm-format 1) +format-x8r8g8b8+)   ; xrgb8888, opaque
        (t nil)))

(defun op-for-shm-format (shm-format)
  "SRC for opaque content into a cleared target, OVER for anything with alpha.

Getting this the other way round is both slower and, for XRGB sources, wrong:
the x bits are undefined and OVER would blend them."
  (if (= shm-format 1) +op-src+ +op-over+))


;;; ---------------------------------------------------------------------------
;;; The renderer
;;; ---------------------------------------------------------------------------

(defclass pixman-renderer (renderer)
  ()
  (:documentation
   "The reference renderer: libpixman over whatever memory it is handed.

It owns no device, no context and no pixels of its own, so it has nothing to
destroy -- which is exactly why it can be the default that a caller does not have
to pass."))

(defun make-pixman-renderer ()
  "The reference renderer.  Targets made from it composite on the CPU."
  (make-instance 'pixman-renderer
                 :name "pixman"
                 :description "libpixman, CPU compositing"))

;;; ---------------------------------------------------------------------------
;;; Targets
;;; ---------------------------------------------------------------------------
;;
;; The pixels live in foreign memory, never in a Lisp vector.  pixman keeps the
;; address for the image's whole life, and SBCL's GC may move a vector that has
;; been handed out as a SAP (found the hard way: a full GC between creating the
;; target and drawing turned every frame into background).  A wl_shm mapping and
;; a headless target are therefore the same shape -- someone else's memory that
;; nothing in Lisp moves -- and readback copies.
;;
;; The size and stride are the seam's (RENDER-TARGET); what is pixman's is the
;; image, the address, and whether this target is the one that has to free it.

(defclass pixman-target (render-target)
  ((pointer :initarg :pointer :accessor target-pointer)
   (image :initarg :image :accessor target-image)
   ;; True only for a target that allocated its own pixels, so DESTROY-TARGET
   ;; knows whether freeing the pointer would free someone else's mapping.
   (owned-p :initarg :owned-p :initform nil :accessor target-owned-p))
  (:documentation
   "A pixman image over foreign memory, with the address it was made from."))

;;; ---------------------------------------------------------------------------
;;; Solid colours and boxes
;;; ---------------------------------------------------------------------------
;;
;; Two things every drawing call needs: a pixman colour (straight, not
;; premultiplied, so a translucent colour is divided back out exactly once) and the
;; boxes pixman fills.  They are declared here because the target fill and the
;; scene's rectangles both use them.

(cffi:defcstruct pixman-color
  (red :uint16) (green :uint16) (blue :uint16) (alpha :uint16))

(cffi:defcstruct pixman-box32
  (x1 :int32) (y1 :int32) (x2 :int32) (y2 :int32))

(cffi:defcfun ("pixman_image_fill_boxes" %pixman-fill-boxes) :int
  (op :unsigned-int) (destination :pointer) (color :pointer)
  (n-boxes :int) (boxes :pointer))

(cffi:defcfun ("pixman_image_set_repeat" %set-repeat) :void
  (image :pointer) (repeat :int))

(defconstant +repeat-normal+ 1)

(defun fill-box-premultiplied (target x y width height argb)
  "Fill one rectangle with a premultiplied colour, translucent or not, correctly.

One pixel in foreign memory, repeated across the rectangle and composited OVER: the
only shape of a translucent fill this pixman gets right (see FILL-BOXES-WITH)."
  (when (and (plusp width) (plusp height))
    (let ((pixel (cffi:foreign-alloc :uint32 :count 1 :initial-element argb)))
      (unwind-protect
           (let ((image (%create-bits +format-a8r8g8b8+ 1 1 pixel 4)))
             (when (cffi:null-pointer-p image)
               (return-from fill-box-premultiplied nil))
             (unwind-protect
                  (progn
                    (%set-repeat image +repeat-normal+)
                    (%composite32 +op-over+ image (cffi:null-pointer)
                                  (target-image target)
                                  0 0 0 0 x y width height)
                    t)
               (%image-unref image)))
        (cffi:foreign-free pixel)))))

(defun straight-channel (premultiplied alpha shift)
  "One 8-bit straight channel from a premultiplied pixel.

pixman_colour_t is *not* premultiplied (pixman_image_fill_boxes multiplies), and
our targets and buffers are, so a translucent rectangle has to be divided back
out.  An opaque colour -- every rectangle v0 draws -- passes through unchanged."
  (if (zerop alpha)
      0
      (min 255 (round (* 255 (ldb (byte 8 shift) premultiplied)) alpha))))

(defun fill-boxes-with (target boxes count argb)
  "Fill COUNT consecutive pixman boxes at BOXES with premultiplied ARGB.

An *opaque* colour goes through pixman_image_fill_boxes, which writes it exactly and
honours the target's clip region -- that is the common case, a background or a
window border, and the reason a partial repaint costs what it damages.

A translucent colour cannot: pixman 0.46's fill_boxes turns a pixman_color_t into a
*straight* alpha pixel and then composites it as if it were premultiplied, so a 50%
white rectangle comes out opaque white -- measured, not assumed (filltest in the
2b session; the same call over a green destination gives #xFFFFFFFF instead of
#xFF80FF80).  A one-pixel premultiplied image, repeated, is correct: it is the same
call COMPOSITE-BITMAP makes and pixman blends it exactly.  Translucent rectangles are
rare (a border, a veil), so the extra image per fill is not on any hot path, and a
wrong pixel would be on the screen."
  (when (plusp count)
    (let ((alpha (ldb (byte 8 24) argb)))
      (cffi:with-foreign-object (color '(:struct pixman-color))
        (flet ((set-slot (name value)
                 (setf (cffi:foreign-slot-value color '(:struct pixman-color) name)
                       (* 257 value))))
          (set-slot 'red (straight-channel argb alpha 16))
          (set-slot 'green (straight-channel argb alpha 8))
          (set-slot 'blue (straight-channel argb alpha 0))
          (set-slot 'alpha alpha))
        (cond
          ((= alpha 255)
           (plusp (%pixman-fill-boxes +op-over+ (target-image target) color count boxes)))
          (t
           (loop for index below count
                 for box = (cffi:mem-aptr boxes '(:struct pixman-box32) index)
                 do (fill-box-premultiplied
                     target
                     (cffi:foreign-slot-value box '(:struct pixman-box32) 'x1)
                     (cffi:foreign-slot-value box '(:struct pixman-box32) 'y1)
                     (- (cffi:foreign-slot-value box '(:struct pixman-box32) 'x2)
                        (cffi:foreign-slot-value box '(:struct pixman-box32) 'x1))
                     (- (cffi:foreign-slot-value box '(:struct pixman-box32) 'y2)
                        (cffi:foreign-slot-value box '(:struct pixman-box32) 'y1))
                     argb))
           t))))))


(defmethod make-render-target ((renderer pixman-renderer) width height)
  "A cleared ARGB8888 target of WIDTH x HEIGHT, in allocated foreign memory."
  (let* ((stride (* width 4))
         (size (* stride height))
         (pointer (cffi:foreign-alloc :unsigned-char :count size :initial-element 0))
         (image (%create-bits +format-a8r8g8b8+ width height pointer stride)))
    (when (cffi:null-pointer-p image)
      (cffi:foreign-free pointer)
      (error "pixman_image_create_bits failed for ~Dx~D" width height))
    (make-instance 'pixman-target
                   :renderer renderer
                   :width width :height height :stride stride
                   :pointer pointer :image image :owned-p t)))

(defmethod make-render-target-over-mapping ((renderer pixman-renderer)
                                            pointer width height
                                            &key (stride (* width 4)))
  "An ARGB8888 target over memory someone else owns (a wl_shm mapping).

The caller keeps the memory alive and of the stated stride for as long as the
target is drawn into; nothing is copied and nothing is unmapped or freed here."
  (unless (plusp width)
    (error "a target needs a positive width, got ~S" width))
  (let ((image (%create-bits +format-a8r8g8b8+ width height pointer stride)))
    (when (cffi:null-pointer-p image)
      (error "pixman_image_create_bits failed for ~Dx~D over a mapping" width height))
    (make-instance 'pixman-target
                   :renderer renderer
                   :width width :height height :stride stride
                   :pointer pointer :image image)))

(defmethod destroy-target ((target pixman-target))
  "Unref the image, and free the pixels when this target allocated them.

A target made over a mapping (a nested session's parent buffer, a scanout
buffer) releases only its pixman image: the mapping belongs to whoever owns it.
A second call is a no-op."
  (unless (cffi:null-pointer-p (target-image target))
    (%image-unref (target-image target))
    (setf (target-image target) (cffi:null-pointer)))
  (when (and (target-owned-p target)
             (not (cffi:null-pointer-p (target-pointer target))))
    (cffi:foreign-free (target-pointer target))
    (setf (target-pointer target) (cffi:null-pointer)))
  nil)

(defmethod flush-target ((target pixman-target))
  "Nothing to do: pixman wrote the pixels directly into the target's memory."
  (declare (ignore target))
  nil)

(defmethod target-octets-copy ((target pixman-target))
  "The target's pixels as a Lisp octet vector, row by row and *packed*.

For screenshots and tests.  The render path never calls this: it draws through
pixman straight into the memory POINTER names.

The rows are copied one at a time through the target's stride, because a scanout
buffer's pitch is the driver's (D58) and a caller that writes WIDTH x HEIGHT out of a
stride x HEIGHT copy gets a picture sheared by the padding -- four pixels a row for the
sixteen bytes a padded pitch adds here.  The length is WIDTH * 4 * HEIGHT either way,
which is what a PNG encoder and a pixel comparison both expect."
  (let* ((row-bytes (* (target-width target) 4))
         (stride (target-stride target))
         (height (target-height target))
         (octets (make-array (* row-bytes height) :element-type '(unsigned-byte 8)))
         (pointer (target-pointer target)))
    (dotimes (row height octets)
      (dotimes (index row-bytes)
        (setf (aref octets (+ (* row row-bytes) index))
              (cffi:mem-aref pointer :unsigned-char (+ (* row stride) index)))))))

(cffi:defcfun ("pixman_image_set_clip_region32" %set-clip-region) :int
  (image :pointer) (region :pointer))

(defmethod target-set-clip ((target pixman-target) region)
  "Draw only inside REGION from now on; NIL removes the clip.

pixman copies the region into the image, so the caller may free or reuse REGION as
soon as this returns -- which is what the scene's per-item clips rely on."
  (%set-clip-region (target-image target) (region-pointer-or-nil region))
  target)

(defmethod target-clear-clip ((target pixman-target))
  "Remove TARGET's clip region: draw everywhere again."
  (%set-clip-region (target-image target) (cffi:null-pointer))
  target)

(defmethod copy-target-region ((source pixman-target) (target pixman-target) region)
  "Copy REGION of SOURCE into TARGET with pixman's SRC operator, one rect at a time.

SRC and not OVER: the point of the copy is that the pixels underneath are replaced,
and a copy that left them would be wrong on exactly the frame where the debt shrank.
Each rectangle is one call because a pixman composite takes a box, not a region --
which is also what makes a many-rectangle debt cost what it is made of."
  (let ((target-image (target-image target))
        (source-image (target-image source)))
    (dolist (rect (region-rectangles region))
      (destructuring-bind (x y width height) rect
        (when (and (plusp width) (plusp height))
          (%composite32 +op-src+ source-image (cffi:null-pointer) target-image
                        x y 0 0 x y width height))))
    t))

(defmethod fill-target ((target pixman-target) argb)
  "Fill TARGET with a premultiplied 0xAARRGGBB colour.

Through pixman, so the target's clip region applies: a partial repaint sets the
clip to its damage and calls this, and only the damaged rectangles are painted.
An opaque colour is written exactly (OVER with alpha 255), not blended."
  (cffi:with-foreign-object (box '(:struct pixman-box32))
    (setf (cffi:foreign-slot-value box '(:struct pixman-box32) 'x1) 0
          (cffi:foreign-slot-value box '(:struct pixman-box32) 'y1) 0
          (cffi:foreign-slot-value box '(:struct pixman-box32) 'x2) (target-width target)
          (cffi:foreign-slot-value box '(:struct pixman-box32) 'y2) (target-height target))
    (fill-boxes-with target box 1 argb))
  target)

(defmethod target-pixel ((target pixman-target) x y)
  "The premultiplied 0xAARRGGBB pixel at X, Y, read straight from the target.

A pixman target's pixels are memory, so a test can read one word without
compositing anything -- which is what makes the pixel-level assertions in the
suites cheap.  A GPU target has no such thing and says so by being a different
class."
  (cffi:mem-aref (target-pointer target) :uint32
                 (ash (+ (* y (target-stride target)) (* x 4)) -2)))

(defmethod (setf target-pixel) (argb (target pixman-target) x y)
  (setf (cffi:mem-aref (target-pointer target) :uint32
                       (ash (+ (* y (target-stride target)) (* x 4)) -2))
        argb)
  argb)

;;; ---------------------------------------------------------------------------
;;; Sources: wl_shm buffers, read in place
;;; ---------------------------------------------------------------------------

(defun buffer-image (buffer)
  "A pixman image over a wl_shm buffer's pixels, or NIL for a format we cannot draw.

The image borrows the pool's mapping; it must be unref'd before the buffer dies,
which RENDER-SURFACE guarantees by unref'ing in its own unwind-protect."
  (let ((format (pixman-format-for-shm (wayland.server:shm-buffer-format buffer))))
    (and format
         (%create-bits format
                       (wayland.server:shm-buffer-width buffer)
                       (wayland.server:shm-buffer-height buffer)
                       (wayland.server:shm-buffer-pointer buffer)
                       (wayland.server:shm-buffer-stride buffer)))))

;;; ---------------------------------------------------------------------------
;;; Transforms: buffer scale, and the eight buffer transforms
;;; ---------------------------------------------------------------------------
;;
;; A surface's buffer is drawn into a rectangle whose size the scene decides: a
;; client that drew at buffer scale 2 supplies twice the pixels of its surface, and
;; an output at scale 2 wants twice the pixels of the layout coordinate.  The ratio
;; between the two is a pixman transform, and pixman's transform maps *destination*
;; to *source* -- which is why the matrices below read backwards at first glance
;; (docs/memory-and-rendering.md §7).
;;
;; The eight wl_output.transform values are the protocol's: 90/180/270 are
;; counter-clockwise rotations of the buffer contents, and the `flipped' family is a
;; flip around a vertical axis followed by the rotation (protocols/wayland/wayland.xml,
;; wl_output.transform).  Each matrix was checked against rendered pixels -- the
;; scene suite draws a 3x2 source through all eight and asserts the result -- so the
;; table is evidence, not an interpretation.

(cffi:defcstruct pixman-transform32
  (matrix :int32 :count 9))

(cffi:defcfun ("pixman_image_set_transform" %set-transform) :int
  (image :pointer) (transform :pointer))

(cffi:defcfun ("pixman_image_set_filter" %set-filter) :void
  (image :pointer) (filter :int) (filter-params :pointer) (n-filter-params :int))

(defconstant +filter-nearest+ 0)
(defconstant +filter-bilinear+ 1)

(defvar *transform-scratch* nil
  "One pixman_transform_t, allocated once and rewritten per draw.

Compositing is single-threaded and pixman copies nothing out of the transform, so a
frame that scales ten surfaces writes this ten times rather than allocating ten of
them (docs/memory-and-rendering.md §11).")

(defun %set-image-transform (image buffer-width buffer-height display-width display-height transform)
  "Map IMAGE's destination rectangle back onto its pixels; returns IMAGE."
  (let ((scratch (or *transform-scratch*
                     (setf *transform-scratch*
                           (cffi:foreign-alloc '(:struct pixman-transform32)))))
        (index 0))
    (dolist (value (transform-matrix buffer-width buffer-height
                                     display-width display-height transform))
      (setf (cffi:mem-aref scratch :int32 index) (round (* value 65536)))
      (incf index))
    ;; Nearest is faster *and* sharper for an integer ratio: a client that drew at
    ;; the output's scale should be copied pixel for pixel, not blurred.
    (%set-filter image +filter-nearest+ (cffi:null-pointer) 0)
    (%set-transform image scratch)
    image))

(defmethod composite-buffer ((target pixman-target) buffer &key (x 0) (y 0) width height
                                                             (transform 0) (filter :nearest))
  "Draw BUFFER into the WIDTH x HEIGHT rectangle at X, Y of TARGET.

WIDTH and HEIGHT default to the buffer's own size, which is the 1:1 case; a
surface drawn at a buffer scale different from the output's passes the device size
and is scaled to fit it.  TRANSFORM is a wl_output.transform value (the client's
`set_buffer_transform'), applied on top of the scale.  Returns true when it drew.

Clipping is the target's job: pixman clips to the destination image (and to its
clip region), so a window hanging off the edge loses the outside part."
  (let ((image (buffer-image buffer)))
    (unless image
      (return-from composite-buffer nil))
    (unwind-protect
         (let* ((buffer-width (wayland.server:shm-buffer-width buffer))
                (buffer-height (wayland.server:shm-buffer-height buffer))
                (display-width (or width buffer-width))
                (display-height (or height buffer-height)))
           (unless (and (= transform 0)
                        (= display-width buffer-width)
                        (= display-height buffer-height))
             (%set-image-transform image buffer-width buffer-height
                                   display-width display-height transform)
             (unless (eq filter :nearest)
               (%set-filter image +filter-bilinear+ (cffi:null-pointer) 0)))
           (%composite32 (op-for-shm-format (wayland.server:shm-buffer-format buffer))
                         image (cffi:null-pointer) (target-image target)
                         0 0 0 0 x y display-width display-height)
           t)
      (%image-unref image))))

;;; ---------------------------------------------------------------------------
;;; A dma-buf, which this renderer cannot draw
;;; ---------------------------------------------------------------------------

(defmethod composite-buffer ((target pixman-target) (buffer dmabuf-buffer)
                           &key (x 0) (y 0) width height (transform 0) (filter :nearest))
  "A client dma-buf never reaches the reference renderer, and this says so.

The protocol half advertises zwp_linux_dmabuf_v1 only when the renderer can import
(D72), so a pixman session offers no dmabuf global and no client can make such a
buffer.  This method exists so that the impossible case names itself instead of
failing inside a pixman call that was written for shared memory."
  (declare (ignore x y width height transform filter))
  (error "cf.render.pixman cannot draw a client dma-buf (~Dx~D, fourcc #x~8,'0X); ~
this session must not advertise zwp_linux_dmabuf_v1"
         (buffer-pixel-width buffer) (buffer-pixel-height buffer)
         (dmabuf-buffer-fourcc buffer)))

;;; ---------------------------------------------------------------------------
;;; Solid rectangles and images we own
;;; ---------------------------------------------------------------------------
;;
;; The scene needs two things the shm path does not: a solid rectangle (a
;; background, a border) and a bitmap that is ours rather than a client's (the
;; cursor).  FILL-RECT and COMPOSITE-BITMAP are those two, and both go through
;; pixman so a clip region is honoured without a Lisp pixel loop anywhere.

(defmethod fill-rect ((target pixman-target) x y width height argb)
  "Fill a X, Y, WIDTH x HEIGHT rectangle of TARGET with premultiplied ARGB.

A rectangle hanging off the edge is drawn as much as fits; a degenerate one draws
nothing.  The intersection with the target is computed *here* and not left to
pixman: `pixman_image_fill_boxes' with a box that starts left of the image writes
before the first pixel, and a target over a wl_shm or dumb-buffer mapping has
unmapped memory there -- a fault, not a wrong pixel.  Measured: a strip at x=-15
on a 1024-wide memfd target wrote 60 bytes at mapping-4 and killed the process.
The scene draws a window dragged past the left edge through exactly this call."
  (when (and (plusp width) (plusp height))
    (let ((x1 (max 0 x))
          (y1 (max 0 y))
          (x2 (min (target-width target) (+ x width)))
          (y2 (min (target-height target) (+ y height))))
      (when (and (< x1 x2) (< y1 y2))
        (cffi:with-foreign-object (box '(:struct pixman-box32))
          (setf (cffi:foreign-slot-value box '(:struct pixman-box32) 'x1) x1
                (cffi:foreign-slot-value box '(:struct pixman-box32) 'y1) y1
                (cffi:foreign-slot-value box '(:struct pixman-box32) 'x2) x2
                (cffi:foreign-slot-value box '(:struct pixman-box32) 'y2) y2)
          (fill-boxes-with target box 1 argb))))))

(defmethod composite-bitmap ((target pixman-target) octets width height &key (x 0) (y 0)
                                                                         dest-width dest-height)
  "Draw premultiplied ARGB8888 OCTETS (WIDTH x HEIGHT) over TARGET at X, Y.

OVER, not SRC: a bitmap has transparent pixels and the thing underneath must
survive them -- which is exactly what the cursor needs.  The octets are pinned
for the duration of the call, so pixman never reads a moved vector.  DEST-WIDTH
and DEST-HEIGHT scale the bitmap (the cursor is 16x16 pixels and an output at
scale 2 draws it 32x32), nearest-neighbour so it stays an arrow."
  (when (and (plusp width) (plusp height))
    (cffi:with-pointer-to-vector-data (pointer octets)
      (let* ((image (%create-bits +format-a8r8g8b8+ width height pointer (* 4 width)))
             (draw-width (or dest-width width))
             (draw-height (or dest-height height)))
        (when (cffi:null-pointer-p image)
          (return-from composite-bitmap nil))
        (unwind-protect
             (progn
               (unless (and (= draw-width width) (= draw-height height))
                 (%set-image-transform image width height draw-width draw-height 0))
               (%composite32 +op-over+ image (cffi:null-pointer) (target-image target)
                             0 0 0 0 x y draw-width draw-height)
               t)
          (%image-unref image))))))

;;; ---------------------------------------------------------------------------
;;; Scaling a bitmap we own: the pointer, at the size it will be shown
;;; ---------------------------------------------------------------------------
;;
;; A cursor plane shows a picture whole, at the picture's own pixel size (D110-D112):
;; it takes 64x64 and up, and a 16x16 arrow is therefore written into a 64x64
;; transparent picture rather than cropped out of one.  A pointer that has to appear
;; at a *different* size from its image -- an output at scale 2, a client whose cursor
;; is buffer-scale 2 -- is the other half of the same rule: the image is scaled here,
;; once, into the picture, so the commit stays one buffer pixel to one device pixel.
;;
;; This is the reference renderer's scaling and it is deliberately inside the seam's
;; implementation rather than behind a generic: the dma-buf pointer, which is the one
;; image pixman cannot read, answers :SCENE and says so, so nothing here has to answer
;; for a second implementation that does not exist yet.

(defun %scale-premultiplied (source source-stride width height
                             dest dest-width dest-height)
  "Scale WIDTH x HEIGHT premultiplied ARGB8888 at SOURCE into DEST; returns DEST.

SOURCE is a foreign pointer to the image's first pixel, SOURCE-STRIDE its row size in
bytes.  DEST is a Lisp octet vector that receives DEST-WIDTH x DEST-HEIGHT pixels; it
must already hold that many octets, because the caller keeps it between frames and a
function that allocated would cons on the pointer's path.

The op is SRC and not OVER: the vector may still hold the previous pointer, and a
smaller image over a larger one has to replace it rather than blend with it -- the same
reason the plane's buffer is cleared when the picture shrinks (D112).  Nearest
neighbour, for COMPOSITE-BITMAP's reason: the ratio a pointer meets is an integer
scale, and an arrow should stay an arrow."
  (let ((needed (* 4 dest-width dest-height)))
    (unless (>= (length dest) needed)
      (error "the destination holds ~D octets; ~Dx~D needs ~D"
             (length dest) dest-width dest-height needed)))
  (unless (and (plusp width) (plusp height) (plusp dest-width) (plusp dest-height))
    (error "a bitmap needs positive sizes, got ~Dx~D into ~Dx~D"
           width height dest-width dest-height))
  (let ((source-image (%create-bits +format-a8r8g8b8+ width height source source-stride)))
    (when (cffi:null-pointer-p source-image)
      (error "pixman_image_create_bits failed for a ~Dx~D source" width height))
    (unwind-protect
         (cffi:with-pointer-to-vector-data (dest-pointer dest)
           (let ((dest-image (%create-bits +format-a8r8g8b8+ dest-width dest-height
                                           dest-pointer (* 4 dest-width))))
             (when (cffi:null-pointer-p dest-image)
               (error "pixman_image_create_bits failed for a ~Dx~D destination"
                      dest-width dest-height))
             (unwind-protect
                  (progn
                    (%set-image-transform source-image width height dest-width dest-height 0)
                    (%composite32 +op-src+ source-image (cffi:null-pointer) dest-image
                                  0 0 0 0 0 0 dest-width dest-height))
               (%image-unref dest-image))))
      (%image-unref source-image)))
  dest)

(defun scale-premultiplied-bitmap (source width height dest dest-width dest-height)
  "Scale premultiplied ARGB8888 SOURCE octets into DEST octets; returns DEST.

What the built-in arrow needs: its pixels are an octet vector already, and an output
at scale 2 shows the 16x16 arrow at 32x32."
  (unless (>= (length source) (* 4 width height))
    (error "the source holds ~D octets; ~Dx~D needs ~D"
           (length source) width height (* 4 width height)))
  (cffi:with-pointer-to-vector-data (pointer source)
    (%scale-premultiplied pointer (* 4 width) width height dest dest-width dest-height)))

(defun scale-premultiplied-bitmap-rows (source stride width height
                                        dest dest-width dest-height)
  "Scale premultiplied ARGB8888 rows at SOURCE into DEST octets; returns DEST.

What a client's shared-memory cursor needs: its image is a subrectangle of a pool with
the driver's stride, so the rows are read through STRIDE and written packed."
  (%scale-premultiplied source stride width height dest dest-width dest-height))

;;; ---------------------------------------------------------------------------
;;; Installing the reference renderer
;;; ---------------------------------------------------------------------------
;;
;; The seam cannot instantiate a renderer it does not know, so the reference one
;; announces itself here, once, when its own file loads.  MAKE-TARGET uses it
;; whenever a caller does not name a renderer.

(setf cf.render:*reference-renderer* (make-pixman-renderer))
