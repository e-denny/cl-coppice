;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; zwp_linux_dmabuf_v1: a client's pixels without a copy (D72).
;;;;
;;;; This is the protocol half of the dma-buf path.  The renderer half is
;;;; cf.render.gles2's import: an EGLImage over the client's plane, made once and
;;;; sampled every frame.  Between them sits one rule, and it is the rule the whole
;;;; slice exists for: **a global is a promise**.  zwp_linux_dmabuf_v1 is advertised
;;;; only when the renderer can import, and the format and modifier list a client
;;;; hears is the driver's own answer -- eglQueryDmaBufFormatsEXT and
;;;; eglQueryDmaBufModifiersEXT -- so "we said we could import it" and "we can import
;;;; it" cannot drift apart.
;;;;
;;;; What is offered:
;;;;
;;;;   version 3   format and modifier events, which is the last version before
;;;;               feedback objects; a client that binds 3 never calls
;;;;               get_default_feedback and never waits for a format_table.
;;;;   single-plane, 32-bit RGB formats only.  A YUV or multi-plane buffer needs a
;;;;               conversion shader, and offering a format we cannot draw would be
;;;;               the same lie one level down (D72).
;;;;
;;;; What is not:
;;;;
;;;;   feedback (v4+), dma-buf feedback's fd-bearing format_table (v5), the
;;;;   sampling-device request (v6).  They are a later slice, and binding at 3 is
;;;;   how a client is told so without a word of it being untrue.
;;;;
;;;; The XML's error codes are the validation checklist (D72).  Every one of them is
;;;; a check below, because each is a condition a client -- accidental or hostile --
;;;; can otherwise turn into a read of memory it does not own:
;;;;
;;;;   already_used        a params object creates one buffer, ever
;;;;   plane_idx           an index outside 0..3 is not a plane
;;;;   plane_set           each index may be set once
;;;;   incomplete          the format's planes must be exactly the ones added
;;;;   invalid_format      a format we did not advertise
;;;;   invalid_dimensions  width and height in 1..16384
;;;;   out_of_bounds       offset + stride * (height - 1) + width * 4 <= the dma-buf
;;;;   invalid_wl_buffer   create_immed's failure answer

(in-package #:cf.dmabuf)

;;; ---------------------------------------------------------------------------
;;; What this stack can draw
;;; ---------------------------------------------------------------------------

(defparameter +dmabuf-version+ 3
  "The zwp_linux_dmabuf_v1 version this compositor advertises.

3 is `format and modifier events' and nothing after it: feedback objects arrived in 4,
and a client that binds 3 does not ask for one.  Raising this is a slice of its own,
because v4 makes the two events deprecated and replaces them with an fd-bearing
format table.")

(defparameter +dmabuf-max-dimension+ 16384
  "Largest buffer side, the same limit wl_shm has.  Four of these exceed 4K.")

(defparameter +dmabuf-max-planes+ 4
  "How many plane indices the protocol numbers: 0..3.

No supported format has more than one plane, but a client may still send an index up
to 3 before it says which format it means, and PLANE_IDX is the answer to anything
larger -- not a crash on an array reference.")

(defparameter +drm-format-mod-invalid+ #x00FFFFFFFFFFFFFF
  "DRM_FORMAT_MOD_INVALID: the client's way of saying `the layout is implicit'.")

(defparameter *format-table*
  ;; (FOURCC NAME . OPAQUE-P), for the single-plane 32-bit formats a texture program
  ;; can sample.  EGL defines the texture's RGBA components from the fourcc, so all
  ;; eight are the same shader; OPAQUE-P only says whether the fourth byte means
  ;; anything, which decides blending (D48, D72).
  (list (cons #x34325241 (cons "AR24" nil))    ; DRM_FORMAT_ARGB8888
        (cons #x34325258 (cons "XR24" t))      ; DRM_FORMAT_XRGB8888
        (cons #x34324241 (cons "AB24" nil))    ; DRM_FORMAT_ABGR8888
        (cons #x34324258 (cons "XB24" t))      ; DRM_FORMAT_XBGR8888
        (cons #x34324152 (cons "RA24" nil))    ; DRM_FORMAT_RGBA8888
        (cons #x34325852 (cons "RX24" t))      ; DRM_FORMAT_RGBX8888
        (cons #x34324742 (cons "BG24" nil))    ; DRM_FORMAT_BGRA8888
        (cons #x34325842 (cons "BX24" t)))     ; DRM_FORMAT_BGRX8888
  "Every format this module will advertise, if the driver can import it.

The list is a *filter*, not the advertisement: the advertisement is the intersection of
this and the driver's own list, because the format codes alone say what we can draw
and the driver alone says what it can import (D72).")

(defun format-entry (fourcc)
  (assoc fourcc *format-table*))

(defun format-name (fourcc)
  "The four characters a DRM format code is spelled with."
  (let ((entry (format-entry fourcc)))
    (if entry
        (cadr entry)
        (format nil "#x~8,'0X" fourcc))))

(defun format-opaque-p (fourcc)
  (let ((entry (format-entry fourcc)))
    (and entry (cddr entry) t)))

(defun supported-formats (renderer)
  "The (FOURCC . MODIFIERS) pairs to advertise: the driver's list, filtered.

A pair whose MODIFIERS is empty is still a format the driver knows; it is offered with
DRM_FORMAT_MOD_INVALID (the implicit layout) rather than dropped, which is the
difference between `never heard of it' and `can import it, whatever the tiling'."
  (let ((answer '()))
    (dolist (entry (render:renderer-dmabuf-formats renderer) (nreverse answer))
      (let ((fourcc (car entry))
            (modifiers (cdr entry)))
        (when (format-entry fourcc)
          (push (cons fourcc (or modifiers (list +drm-format-mod-invalid+)))
                answer))))))

;;; ---------------------------------------------------------------------------
;;; The global
;;; ---------------------------------------------------------------------------

(defclass dmabuf (srv:resource)
  ((renderer :initform nil :accessor dmabuf-renderer)
   (formats :initform nil :accessor dmabuf-formats))
  (:documentation
   "zwp_linux_dmabuf_v1: the global, its renderer and the list it advertises.

The list is computed once, when the global is registered, for the same reason the
renderer's capability list is: it is a property of the device and the driver, not of a
frame, and a client's create request is answered against it synchronously."))

(defclass buffer-params (srv:resource)
  ((owner :initform nil :accessor buffer-params-owner)
   ;; (PLANE-INDEX . DMABUF-PLANE), in the order they arrived.  A list, not a
   ;; vector, because the interesting operation is `is this index already set', and
   ;; a list of at most four answers it without a bounds question.
   (planes :initform nil :accessor buffer-params-planes)
   (used-p :initform nil :accessor buffer-params-used-p))
  (:documentation
   "zwp_linux_buffer_params_v1: planes collected for one wl_buffer, used at most once.

USED-P is set by the first create or create_immed, whatever its outcome: the protocol
says a params object can create one buffer in its lifetime, and `destroy' is the only
thing legal afterwards."))

(defparameter +drm-format-mod-vendor-amd+ #x02
  "The vendor byte AMD's modifiers carry in bits 63:56 (drm_fourcc.h).")

(defun dmabuf-modifier-planes (modifier)
  "How many planes the layout MODIFIER describes, as far as this project can tell.

DRM_FORMAT_MOD_LINEAR and DRM_FORMAT_MOD_INVALID describe one plane.  An AMD modifier says
so itself, in its own bits: DCC needs a second, displayable surface and DCC_RETILE a third,
pipe-aligned one (drm_fourcc.h's AMD_FMT_MOD block, measured on card1's Vulkan client --
its DCC-RETILED XRGB8888 buffer is three planes and AddFB2 refused it while this path named
only the first, D120).

Any other vendor's modifier is taken to describe one plane.  That is the answer that
changes nothing: a card that disagrees refuses the framebuffer, and the frame composites
with the card's own words in the log."
  (if (/= +drm-format-mod-vendor-amd+ (ldb (byte 8 56) modifier))
      1
      (cond ((logbitp 14 modifier) 3)   ; DCC_RETILE: main, displayable DCC, pipe-aligned
            ((logbitp 13 modifier) 2)   ; DCC: main and its metadata surface
            (t 1))))

(defun dmabuf-feedback-formats (importable scanout)
  "The (FOURCC . MODIFIERS) pairs to advertise: what can be imported and what can be shown.

IMPORTABLE is SUPPORTED-FORMATS' answer (the renderer's list, filtered).  SCANOUT is the
screen's primary plane in the same shape, or NIL when nothing described a plane -- the
nested and headless backends, where no buffer is ever scanned and the renderer's list is
the only true one.

With a plane, the answer is the intersection, format by format and modifier by modifier, and
then the layouts this scanout can actually *name*: the framebuffer path fills one plane
(DRM-ADD-FRAMEBUFFER2), so a modifier whose layout needs more than one is not offered until
that path can carry them (DMABUF-MODIFIER-PLANES, D120).  A client chooses from what it is
told: measured on card1, the Vulkan client picked an AMD DCC modifier this compositor had
offered it -- importable, listed by the plane, and three planes deep -- and AddFB2 refused it
with EINVAL (D117, D120).  Advertising a layout the scanout cannot show is not generosity,
it is a promise the card cannot keep.

An empty intersection falls back to the importable list and says so once: a client told
nothing is a client that cannot draw, and a composited frame is a worse frame than no frame
at all (D118)."
  (if (null scanout)
      importable
      (let ((answer (loop for (fourcc . modifiers) in importable
                          for scannable = (cdr (assoc fourcc scanout))
                          ;; MOD_INVALID is the renderer saying `this format, whatever
                          ;; the tiling' (SUPPORTED-FORMATS), so the plane's own
                          ;; modifiers are the ones to name; a client never picks
                          ;; MOD_INVALID, and dropping the format instead would take
                          ;; away something both sides can handle.
                          for candidates = (and scannable
                                                (if (equal modifiers
                                                           (list +drm-format-mod-invalid+))
                                                    scannable
                                                    (intersection modifiers scannable
                                                                  :test #'=)))
                          for keep = (remove-if-not
                                      (lambda (modifier)
                                        (= 1 (dmabuf-modifier-planes modifier)))
                                      candidates)
                          when keep collect (cons fourcc keep))))
        (or answer
            (progn
              (srv:log-message
               :info
               "cf: no layout this renderer imports is scannable; offering the importable ~
list, so direct scanout will decline (D118)")
              importable)))))

(defun add-dmabuf-global (display renderer &key scanout-formats)
  "Offer zwp_linux_dmabuf_v1 on DISPLAY, if RENDERER can import a dma-buf.

Returns the global, or NIL when the renderer cannot -- which is the whole of D72's
first rule, and why a pixman session has no such global to bind.

SCANOUT-FORMATS is the primary plane's (FOURCC . MODIFIERS) table, when there is one:
what a client is told it may use is then the intersection of that with what the renderer
can import (DMABUF-FEEDBACK-FORMATS), so the buffer a client allocates is one this
screen can show straight to the plane."
  (when (render:renderer-dmabuf-p renderer)
    (let ((formats (dmabuf-feedback-formats (supported-formats renderer)
                                            scanout-formats)))
      (when formats
        (srv:add-global display
                        :interface "zwp_linux_dmabuf_v1"
                        :version +dmabuf-version+
                        :resource-class 'dmabuf
                        :bind (lambda (resource)
                                (setf (dmabuf-renderer resource) renderer
                                      (dmabuf-formats resource) formats)
                                (send-dmabuf-formats resource)))))))

(defun send-dmabuf-formats (dmabuf)
  "The format and modifier events a client gets the moment it binds the global.

One format event per format, then one modifier event per (format, modifier) pair --
the driver's own list, so a client that chooses from it chooses something the import
will accept."
  (dolist (entry (dmabuf-formats dmabuf))
    (let ((fourcc (car entry)))
      (zwp-linux-dmabuf-v1.format dmabuf fourcc)
      (dolist (modifier (cdr entry))
        (zwp-linux-dmabuf-v1.modifier dmabuf fourcc
                                      (ldb (byte 32 32) modifier)
                                      (ldb (byte 32 0) modifier)))))
  dmabuf)

;;; ---------------------------------------------------------------------------
;;; Events
;;; ---------------------------------------------------------------------------

(defmethod zwp-linux-dmabuf-v1.format ((dmabuf dmabuf) format)
  (srv:send-event dmabuf +zwp-linux-dmabuf-v1-format+ format))

(defmethod zwp-linux-dmabuf-v1.modifier ((dmabuf dmabuf) format modifier-hi modifier-lo)
  (srv:send-event dmabuf +zwp-linux-dmabuf-v1-modifier+
                  format modifier-hi modifier-lo))

(defmethod zwp-linux-buffer-params-v1.created ((params buffer-params) buffer)
  (srv:send-event params +zwp-linux-buffer-params-v1-created+ buffer))

(defmethod zwp-linux-buffer-params-v1.failed ((params buffer-params))
  (srv:send-event params +zwp-linux-buffer-params-v1-failed+))

;;; ---------------------------------------------------------------------------
;;; Requests
;;; ---------------------------------------------------------------------------

(defmethod zwp-linux-dmabuf-v1.destroy ((dmabuf dmabuf))
  (srv:destroy-resource dmabuf))

(defmethod zwp-linux-dmabuf-v1.create-params ((dmabuf dmabuf))
  (let ((params (srv:allocate-resource
                 (srv:resource-client dmabuf)
                 (wayland.protocol:resolve-interface "zwp_linux_buffer_params_v1")
                 :version (srv:resource-version dmabuf)
                 :class 'buffer-params
                 :destroy-function #'destroy-buffer-params)))
    (setf (buffer-params-owner params) dmabuf)
    params))

;; get_default_feedback and get_surface_feedback are since 4.  This compositor
;; advertises 3, so the dispatch layer refuses them by version before they reach a
;; handler, and defining one here would be a method no client could call.

;;; ---------------------------------------------------------------------------
;;; Descriptors
;;; ---------------------------------------------------------------------------

(defun close-plane-fds (planes)
  "Close every descriptor in PLANES that is still open, and mark it closed.

The fd arrives with the add request and is ours from then on, so every *failure* path has
to close it, because the kernel's copy is nobody else's to close.

The success path does **not** call this: a buffer that was imported keeps its descriptors
for its whole life, because there are two consumers of that memory -- the renderer, and
the plane that may scan it straight to the screen -- and DRM-IMPORT-DMABUF names it with
the original descriptor (DESTROY-DMABUF-BUFFER closes it).  EGL does not need the
descriptor after the import; the scanout does, and closing it here is what turned the
first covering dma-buf client into `drmPrimeFDToHandle: Bad file descriptor' and a dead
compositor (D119)."
  (dolist (plane planes)
    (when (and plane (>= (render:dmabuf-plane-fd plane) 0))
      (wayland.ffi:close-fd (render:dmabuf-plane-fd plane))
      (setf (render:dmabuf-plane-fd plane) -1)))
  nil)

(defun destroy-buffer-params (params)
  "The params object is gone: nobody imported its planes, so close them."
  (close-plane-fds (mapcar #'cdr (buffer-params-planes params)))
  (setf (buffer-params-planes params) nil))

(defun destroy-dmabuf-buffer (buffer)
  "Free the renderer imports, then close the descriptors the buffer held.

The descriptors live as long as the wl_buffer, which is what makes the scanout path
possible (D119); the memory itself is the client's, for the wl_buffer's whole lifetime,
as the protocol promises (D72).  The imports go first: a cached EGL image over memory
whose descriptor is gone is a dangling reference, not a leak."
  (render:release-buffer-caches buffer)
  (close-plane-fds (render:dmabuf-buffer-planes buffer))
  (setf (render:dmabuf-buffer-planes buffer) nil))

(defmethod wl-buffer.destroy ((buffer render:dmabuf-buffer))
  (srv:destroy-resource buffer))

(defmethod wl-buffer.release ((buffer render:dmabuf-buffer))
  "The wl_buffer.release event, sent by the compositor: this is the event emitter."
  (srv:send-event buffer +wl-buffer-release+))

(defmethod srv:claim-buffer ((buffer render:dmabuf-buffer))
  (unless (srv:resource-destroyed-p buffer)
    (setf (render:dmabuf-buffer-released-p buffer) nil
          (render:dmabuf-buffer-in-use-p buffer) t))
  buffer)

(defmethod srv:release-buffer ((buffer render:dmabuf-buffer))
  "Tell the client it may reuse BUFFER -- once per attach, never after its death."
  (unless (srv:resource-destroyed-p buffer)
    (unless (render:dmabuf-buffer-released-p buffer)
      (setf (render:dmabuf-buffer-released-p buffer) t
            (render:dmabuf-buffer-in-use-p buffer) nil)
      (wl-buffer.release buffer)))
  buffer)

;;; ---------------------------------------------------------------------------
;;; Building a buffer
;;; ---------------------------------------------------------------------------

(defun dmabuf-size (fd)
  "The dma-buf's size in octets, or NIL when the kernel will not say.

lseek(SEEK_END) on a dma-buf is how the size is asked for; a driver that implements no
llseek answers with an error, and then the out-of-bounds check is skipped rather than
the buffer refused -- refusing every buffer from such a driver would be a worse answer
than the one the import itself gives."
  (handler-case (wayland.ffi:file-size fd)
    (error () nil)))

(defun validate-parameters (params width height format flags)
  "Signal the protocol's argument errors, or answer NIL when the buffer may be made.

The checks are in the XML's order and each names the error code it raises, because
this is the checklist D72 says it is.  What is *not* here: whether the driver will
accept the modifier.  That is not an argument error, and the answer to it is
`failed' (or a failed wl_buffer), not a disconnected client."
  (let ((client (srv:resource-client params))
        (id (srv:resource-id params)))
    (flet ((reject (code control &rest arguments)
             (apply #'srv:protocol-error client id code control arguments)))
      (unless (and (integerp width) (integerp height)
                   (plusp width) (plusp height)
                   (<= width +dmabuf-max-dimension+)
                   (<= height +dmabuf-max-dimension+))
        (reject +zwp-linux-buffer-params-v1-error-invalid-dimensions+
                "buffer dimensions ~Sx~S are not in 1..~D"
                width height +dmabuf-max-dimension+))
      (unless (format-entry format)
        (reject +zwp-linux-buffer-params-v1-error-invalid-format+
                "format ~S (~A) is not one this compositor advertised (~{~A~^, ~})"
                format (format-name format)
                (mapcar (lambda (entry) (format-name (car entry)))
                        (dmabuf-formats (buffer-params-owner params)))))
      ;; A buffer's *memory* planes, not the format's components.  An uncompressed
      ;; XRGB8888 buffer has one; an AMD tiled buffer keeps its compression metadata
      ;; in a second plane at a later offset, and weston-simple-dmabuf-egl adds one
      ;; `add` per plane GBM reports -- so requiring the fourcc's plane count would
      ;; disconnect a correct client (D78).  What must hold is what the protocol says:
      ;; the indices are consecutive from zero, and they all describe one modifier.
      (let ((planes (sort (copy-list (buffer-params-planes params)) #'< :key #'car)))
        (unless (plusp (length planes))
          (reject +zwp-linux-buffer-params-v1-error-incomplete+
                  "format ~A needs its planes added; none were" (format-name format)))
        (let ((indices (mapcar #'car planes)))
          (unless (equal indices (loop for index below (length planes) collect index))
            (reject +zwp-linux-buffer-params-v1-error-incomplete+
                    "plane indices ~{~D~^, ~} are not 0..~D with no gap"
                    indices (1- (length planes)))))
        (let ((modifier (render:dmabuf-plane-modifier (cdr (first planes)))))
          (unless (every (lambda (entry)
                           (= modifier (render:dmabuf-plane-modifier (cdr entry))))
                         planes)
            (reject +zwp-linux-buffer-params-v1-error-invalid-format+
                    "all planes of ~A must use the same modifier"
                    (format-name format)))))
      (let ((minimum (* width 4)))
        (dolist (entry (sort (copy-list (buffer-params-planes params)) #'< :key #'car))
          (let* ((plane (cdr entry))
                 (index (car entry))
                 (offset (render:dmabuf-plane-offset plane))
                 (stride (render:dmabuf-plane-stride plane)))
            ;; Plane 0 is the colour plane and must describe the pixels; a plane after
            ;; it is the format's own business (compression metadata has a stride of a
            ;; few bytes per block, so applying the colour rule to it would refuse a
            ;; buffer the driver can import -- measured with weston's client, D78).
            (when (zerop index)
              (unless (>= stride minimum)
                (reject +zwp-linux-buffer-params-v1-error-out-of-bounds+
                        "stride ~D is less than ~D, the width ~D of ~A pixels"
                        stride minimum width (format-name format))))
            (unless (and (integerp stride) (plusp stride))
              (reject +zwp-linux-buffer-params-v1-error-out-of-bounds+
                      "plane ~D: stride ~S is not positive" index stride))
            (unless (and (integerp offset) (not (minusp offset)))
              (reject +zwp-linux-buffer-params-v1-error-out-of-bounds+
                      "plane ~D: offset ~S is negative" index offset))
            (let* ((size (dmabuf-size (render:dmabuf-plane-fd plane)))
                   (end (if (zerop index)
                            ;; The colour plane's extent: last row start plus its pixels.
                            (+ offset (* stride (1- height)) minimum)
                            ;; A metadata plane's extent is not derivable from the
                            ;; fourcc (the DCC plane here is 65536 bytes: 512 across
                            ;; 128 block rows, not 256), so the check is that its first
                            ;; row is inside the buffer.  The driver's import is the
                            ;; check that the layout is one it can map.
                            (+ offset stride))))
              (when (and size (> end size))
                (reject +zwp-linux-buffer-params-v1-error-out-of-bounds+
                        "plane ~D needs ~D octets from offset ~D, but its dma-buf is ~D"
                        index end offset size)))))
        ;; From here on the answer is `this buffer cannot be made', and the caller
        ;; sends `failed'; NIL means the parameters are worth importing.
        (when (plusp flags)
          ;; A y-inverted or interlaced buffer is not a bad request, it is a shape
          ;; this renderer does not draw yet; the honest answer is that we cannot.
          (return-from validate-parameters
            "flags: only progressive, top-down buffers are supported"))
        nil))))

(defun populate-buffer (buffer width height format flags planes)
  "Give BUFFER its pixels: size, format, and the planes it will import."
  (setf (render:dmabuf-buffer-width buffer) width
        (render:dmabuf-buffer-height buffer) height
        (render:dmabuf-buffer-fourcc buffer) format
        (render:dmabuf-buffer-modifier buffer) (render:dmabuf-plane-modifier (cdr (first planes)))
        (render:dmabuf-buffer-flags buffer) flags
        (render:dmabuf-buffer-opaque-p buffer) (format-opaque-p format)
        (render:dmabuf-buffer-planes buffer) (mapcar #'cdr planes))
  buffer)

(defun import-buffer (params buffer)
  "Import BUFFER into the params' renderer; answer true when it can be drawn.

An import failure is not a protocol error: it is the driver declining a modifier or a
memory the process cannot see, which is exactly what `failed' exists for (D72).  The
reason is logged, because a client that falls back to wl_shm anyway gives nobody else
a chance to read it."
  (let* ((dmabuf (buffer-params-owner params))
         (renderer (dmabuf-renderer dmabuf)))
    (handler-case
        (let ((import (render:dmabuf-buffer-import renderer buffer)))
          (if import
              ;; The descriptors stay open until the buffer dies (D119): EGL is done with
              ;; them -- its import holds the memory through the driver's own object --
              ;; and the scanout path is not, because naming this memory to a plane is
              ;; DRM-IMPORT-DMABUF on the same descriptor.
              t
              (progn
                (srv:log-message :debug "client ~D: a dma-buf import was refused"
                                 (srv:client-id (srv:resource-client params)))
                nil)))
      (error (condition)
        (srv:log-message :debug "client ~D: a dma-buf import failed: ~A"
                         (srv:client-id (srv:resource-client params)) condition)
        nil))))

(defun finish-create (params width height format flags buffer)
  "Validate, populate and import BUFFER, the resource the caller already allocated.

Answers two values: the buffer when it can be drawn, and a failure description when it
cannot -- never NIL for both, because the caller has to say *why* it sent `failed'.  The
caller allocates first because `create' and `create_immed' differ in exactly one thing,
whose id the buffer carries, and nothing else."
  (let ((reason (validate-parameters params width height format flags))
        (planes (sort (copy-list (buffer-params-planes params)) #'< :key #'car)))
    (cond
      (reason
       ;; The parameters are unusable.  The fds are ours and die with the params.
       (values nil reason))
      (t
       (populate-buffer buffer width height format flags planes)
       ;; Ownership of the descriptors moves to the buffer: it may need to close
       ;; them if the import declines, and it is the resource that outlives the
       ;; params object (which the client should destroy now).
       (setf (buffer-params-planes params) nil)
       (if (import-buffer params buffer)
           (values buffer nil)
           (values nil (format nil "the driver refused ~A (~Dx~D, modifier #x~X)"
                               (format-name format) width height
                               (render:dmabuf-buffer-modifier buffer))))))))

;;; ---------------------------------------------------------------------------
;;; add
;;; ---------------------------------------------------------------------------

(defmethod zwp-linux-buffer-params-v1.add ((params buffer-params) fd plane-idx
                                           offset stride modifier-hi modifier-lo)
  "Collect one plane.  The descriptor is ours from here, including on every error."
  (let ((client (srv:resource-client params))
        (id (srv:resource-id params)))
    (flet ((reject (code control &rest arguments)
             ;; The descriptor arrived with the request; a refused plane still owns
             ;; it until we close it.
             (wayland.ffi:close-fd fd)
             (apply #'srv:protocol-error client id code control arguments)))
      (when (buffer-params-used-p params)
        (reject +zwp-linux-buffer-params-v1-error-already-used+
                "this params object already created a buffer"))
      (unless (and (integerp plane-idx) (<= 0 plane-idx)
                   (< plane-idx +dmabuf-max-planes+))
        (reject +zwp-linux-buffer-params-v1-error-plane-idx+
                "plane index ~S is outside 0..~D" plane-idx (1- +dmabuf-max-planes+)))
      (when (assoc plane-idx (buffer-params-planes params))
        (reject +zwp-linux-buffer-params-v1-error-plane-set+
                "plane ~D was already set" plane-idx)))
    (push (cons plane-idx (render:make-dmabuf-plane
                           fd offset stride (logior (ash modifier-hi 32) modifier-lo)))
          (buffer-params-planes params))
    params))

;;; ---------------------------------------------------------------------------
;;; create and create_immed
;;; ---------------------------------------------------------------------------

(defmethod zwp-linux-buffer-params-v1.create ((params buffer-params)
                                              width height format flags)
  "Make the buffer and tell the client its id with `created', or say `failed'.

The id is the *server's*, because this request names none: the created event carries a
new_id and the client registers it.  A buffer that cannot be drawn never reaches the
client -- the server id is given straight back -- so a client that hears `failed' does
not also have a wl_buffer to destroy."
  (let ((client (srv:resource-client params)))
    (when (buffer-params-used-p params)
      (srv:protocol-error client (srv:resource-id params)
                          +zwp-linux-buffer-params-v1-error-already-used+
                          "this params object already created a buffer"))
    (setf (buffer-params-used-p params) t)
    (let* ((id (wayland.object:allocate-server-id (srv:client-objects client)))
           (buffer (srv:make-resource
                    client id
                    (wayland.protocol:resolve-interface "wl_buffer")
                    :version 1
                    :class 'render:dmabuf-buffer
                    :destroy-function #'destroy-dmabuf-buffer)))
      (multiple-value-bind (drawn reason)
          (finish-create params width height format flags buffer)
        (cond
          (drawn
           (zwp-linux-buffer-params-v1.created params drawn)
           (srv:log-message :debug
                            "client ~D: dma-buf buffer ~D is ~A ~Dx~D, plane stride ~D"
                            (srv:client-id client) id (format-name format)
                            width height
                            (render:dmabuf-plane-stride
                             (first (render:dmabuf-buffer-planes drawn))))
           drawn)
          (t
           ;; Nobody heard of this id: the resource goes, and with it the server id.
           (srv:destroy-resource buffer)
           (srv:log-message :debug "client ~D: dma-buf create failed: ~A"
                            (srv:client-id client) reason)
           (zwp-linux-buffer-params-v1.failed params)
           nil))))))

(defmethod zwp-linux-buffer-params-v1.create-immed ((params buffer-params) width height
                                                    format flags)
  "Make the buffer on the client's id; on failure, hand back a wl_buffer that says so.

The protocol allows either a fatal INVALID_WL_BUFFER or `a failed wl_buffer plus a
failed event', and the second is the one a client can recover from without losing its
connection -- so an import this driver declines becomes a buffer that cannot be drawn
(BUFFER-DRAWABLE-P answers NIL) and a `failed' event, not a disconnect."
  (let ((client (srv:resource-client params)))
    (when (buffer-params-used-p params)
      (srv:protocol-error client (srv:resource-id params)
                          +zwp-linux-buffer-params-v1-error-already-used+
                          "this params object already created a buffer"))
    (setf (buffer-params-used-p params) t)
    ;; The id is the client's, so the resource is claimed before the parameters can
    ;; be judged: a protocol error below still leaves a request that created its id,
    ;; which is the dispatch layer's rule (D15).
    (let ((buffer (srv:allocate-resource
                   client
                   (wayland.protocol:resolve-interface "wl_buffer")
                   :version 1
                   :class 'render:dmabuf-buffer
                   :destroy-function #'destroy-dmabuf-buffer)))
      (multiple-value-bind (drawn reason)
          (finish-create params width height format flags buffer)
        (cond
          (drawn
           (srv:log-message :debug
                            "client ~D: dma-buf buffer ~D is ~A ~Dx~D"
                            (srv:client-id client) (srv:resource-id buffer)
                            (format-name format) width height)
           drawn)
          (t
           (setf (render:dmabuf-buffer-failed-p buffer) t)
           (srv:log-message :debug "client ~D: dma-buf create_immed failed: ~A"
                            (srv:client-id client) reason)
           (zwp-linux-buffer-params-v1.failed params)
           buffer))))))

(defmethod zwp-linux-buffer-params-v1.destroy ((params buffer-params))
  (srv:destroy-resource params))
