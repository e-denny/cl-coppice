;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The GPU renderer: EGL, a context, and what that context can do (D69).
;;;;
;;;; This is the first half of the GLES2 renderer and deliberately only half: it
;;;; opens the driver, makes a context current, and asks the driver what it is and
;;;; what it can import.  It draws nothing.  The next slice turns a target into a
;;;; texture and a framebuffer and the scene's rectangles into draw calls; the
;;;; slice after that gives the scanout path a dma-buf to render into.
;;;;
;;;; Two decisions are visible in the code below and worth stating where they are
;;;; made.
;;;;
;;;; **Surfaceless, not GBM.**  EGL_PLATFORM_GBM_KHR is the usual way to reach a
;;;; GPU with no window, and it is what PLAN.md phase 5 says.  It is not what this
;;;; does, because it is not needed: Mesa imports a linear dma-buf into a texture
;;;; and renders into it through a framebuffer (measured on this machine: a
;;;; 256x256 XRGB8888 dumb buffer, exported with PRIME_HANDLE_TO_FD, imported with
;;;; EGL_EXT_image_dma_buf_import, cleared green through an FBO, and the colour
;;;; read back out of the dumb buffer's own mapping), so libgbm's allocator is a
;;;; dependency that buys nothing here -- and our scanout buffers are libdrm dumb
;;;; buffers already.  One import mechanism then serves our own buffers and a
;;;; client's linux-dmabuf buffers alike.
;;;;
;;;; **The libwayland in the image is the driver's, and it is not ours.**  Creating
;;;; any EGL context here makes Mesa dlopen libwayland-client.so even on the
;;;; surfaceless platform -- measured, five mappings, before we call anything
;;;; Wayland-shaped.  So the purity rule (D1: no libwayland, no libwlroots) can
;;;; only mean what it was written to mean: *our* code links and calls neither.
;;;; D69 says so where the rule is stated, and scripts/purity-check.sh stays the
;;;; check it was, on the image as built; the GL renderer's driver is declared
;;;; there rather than hidden.

(in-package #:cl-user)

(in-package #:cf.render.gles2)

;;; ---------------------------------------------------------------------------
;;; The library
;;; ---------------------------------------------------------------------------
;;
;; libEGL is a driver API, which is what D4 allows CFFI for.  It is loaded on
;; demand rather than at load time: a machine with no GPU must be able to run the
;; reference renderer without libEGL installed at all, and the framework must not
;; turn into "needs a GPU to start".

(cffi:define-foreign-library libegl
  (:unix (:or "libEGL.so.1" "libEGL.so")))

;;; ---------------------------------------------------------------------------
;;; EGL, by hand
;;; ---------------------------------------------------------------------------
;;
;; The headers are not compiled against (D4's rule for every library here): the
;; constants are spelled out and the shapes are simple enough that a wrong one is a
;; compile error at the call site rather than a silent misread.

(defconstant +egl-platform-surfaceless-mesa+ #x31DD)
(defconstant +egl-opengl-es-api+ #x30A0)
(defconstant +egl-context-client-version+ #x3098)
(defconstant +egl-vendor+ #x3053)
(defconstant +egl-version+ #x3054)
(defconstant +egl-extensions+ #x3055)
(defconstant +egl-success+ #x3000)
(defconstant +egl-none+ #x3038)
(defconstant +gl-version+ #x1F02)
(defconstant +gl-renderer+ #x1F01)

(defconstant +egl-no-config-khr+ (cffi:null-pointer)
  "EGL_NO_CONFIG_KHR: a context without a config, when the display allows it.

EGL_KHR_no_config_context is what a renderer with no window needs: the config
describes a surface, and there is no surface.")

(cffi:defcfun ("eglGetProcAddress" %egl-get-proc-address) :pointer
  (name :string))

(cffi:defcfun ("eglInitialize" %egl-initialize) :unsigned-int
  (display :pointer) (major :pointer) (minor :pointer))

(cffi:defcfun ("eglTerminate" %egl-terminate) :unsigned-int
  (display :pointer))

(cffi:defcfun ("eglQueryString" %egl-query-string) :string
  (display :pointer) (name :int))

(cffi:defcfun ("eglBindAPI" %egl-bind-api) :unsigned-int
  (api :unsigned-int))

(cffi:defcfun ("eglCreateContext" %egl-create-context) :pointer
  (display :pointer) (config :pointer) (share-context :pointer) (attribs :pointer))

(cffi:defcfun ("eglDestroyContext" %egl-destroy-context) :unsigned-int
  (display :pointer) (context :pointer))

(cffi:defcfun ("eglMakeCurrent" %egl-make-current) :unsigned-int
  (display :pointer) (draw :pointer) (read :pointer) (context :pointer))

(cffi:defcfun ("eglGetError" %egl-get-error) :int)

(defun egl-proc (name)
  "The extension entry point NAME, or an error naming it.

eglGetProcAddress answers NULL for a function the driver does not have, and calling
a null pointer is a crash rather than a diagnosis; every extension call goes through
here so that a missing extension is a sentence."
  (let ((pointer (%egl-get-proc-address name)))
    (when (cffi:null-pointer-p pointer)
      (error "EGL entry point ~S is not available on this driver" name))
    pointer))

(defun egl-error-string (code)
  "The EGL error name for CODE, for a message; unknown codes as hex."
  (case code
    (#x3000 "EGL_SUCCESS") (#x3001 "EGL_NOT_INITIALIZED") (#x3002 "EGL_BAD_ACCESS")
    (#x3003 "EGL_BAD_ALLOC") (#x3004 "EGL_BAD_ATTRIBUTE") (#x3005 "EGL_BAD_CONFIG")
    (#x3006 "EGL_BAD_CONTEXT") (#x3007 "EGL_BAD_CURRENT_SURFACE")
    (#x3008 "EGL_BAD_DISPLAY") (#x3009 "EGL_BAD_MATCH") (#x300A "EGL_BAD_NATIVE_PIXMAP")
    (#x300B "EGL_BAD_NATIVE_WINDOW") (#x300C "EGL_BAD_PARAMETER")
    (#x300D "EGL_BAD_SURFACE") (#x300E "EGL_CONTEXT_LOST")
    (otherwise (format nil "EGL error #x~X" code))))

(define-condition gles2-error (error)
  ((detail :initarg :detail :initform nil :reader gles2-error-detail))
  (:report (lambda (condition stream)
             (format stream "GLES2 renderer: ~A"
                     (or (gles2-error-detail condition) "failed"))))
  (:documentation "The GPU renderer could not be opened; DETAIL is the reason."))

;;; ---------------------------------------------------------------------------
;;; dma-buf formats
;;; ---------------------------------------------------------------------------
;;
;; What the driver can import, and with which modifiers, is the whole of
;; linux-dmabuf's format feedback (phase 5's protocol half).  It is asked here,
;; once, at open time: the answer is a property of the device and the driver, not
;; of a frame, and a client's params object needs it synchronously.

(defun fourcc-string (fourcc)
  "The four characters a DRM format code is spelled with, e.g. 0x34325241 -> \"AR24\"."
  (let ((code fourcc))
    (coerce (loop repeat 4
                  collect (code-char (ldb (byte 8 0) code))
                  do (setf code (ash code -8)))
            'string)))

(defun query-dmabuf-formats (display)
  "A list of (FOURCC . MODIFIERS) for every format DISPLAY can import.

MODIFIERS is a list of 64-bit modifier values; a format with none importable is
still listed with an empty list, which is the difference between `the driver has
never heard of this format' and `it can import it but not with the tiling the
client chose'."
  (let ((formats-fn (egl-proc "eglQueryDmaBufFormatsEXT"))
        (modifiers-fn (egl-proc "eglQueryDmaBufModifiersEXT")))
    (cffi:with-foreign-object (count :int)
      (cffi:foreign-funcall-pointer formats-fn ()
        :pointer display :int 0 :pointer (cffi:null-pointer) :pointer count)
      (let ((total (cffi:mem-ref count :int)))
        (if (zerop total)
            '()
            (cffi:with-foreign-object (array :int total)
              (cffi:foreign-funcall-pointer formats-fn ()
                :pointer display :int total :pointer array :pointer count)
              (loop for index below total
                    for format = (cffi:mem-aref array :int index)
                    collect (cons format (query-dmabuf-modifiers modifiers-fn display format)))))))))

(defconstant +modifier-capacity+ 64
  "How many modifiers to ask for per format.

Mesa's own lists are under ten for every format tried here, and a format with more
is a format whose first 64 are as good as any: the list is a capability, not a
contract, and a modifier we do not say we can import makes a client fall back --
which is the safe direction.  One call with real arrays rather than two calls with
NULL, because a NULL array plus a count pointer is not accepted by every version of
this extension and a segfault is a poor way to learn that."
  )

(defun query-dmabuf-modifiers (modifiers-fn display format)
  "The modifiers FORMAT can be imported with, as a list of integers."
  (cffi:with-foreign-objects ((array :uint64 +modifier-capacity+)
                              (external :unsigned-char +modifier-capacity+)
                              (count :int))
    (setf (cffi:mem-ref count :int) 0)
    (cffi:foreign-funcall-pointer modifiers-fn ()
      :pointer display :int format :int +modifier-capacity+
      :pointer array :pointer external :pointer count)
    (loop for index below (min +modifier-capacity+ (cffi:mem-ref count :int))
          collect (cffi:mem-aref array :uint64 index))))

;;; ---------------------------------------------------------------------------
;;; The renderer
;;; ---------------------------------------------------------------------------

(defclass gles2-renderer (renderer)
  ((display :initarg :display :reader gles2-renderer-display)
   (context :initarg :context :reader gles2-renderer-context)
   (egl-vendor :initarg :egl-vendor :reader gles2-renderer-egl-vendor)
   (egl-version :initarg :egl-version :reader gles2-renderer-egl-version)
   (egl-extensions :initarg :egl-extensions :reader gles2-renderer-egl-extensions)
   (gl-version :initarg :gl-version :reader gles2-renderer-gl-version)
   (gl-renderer :initarg :gl-renderer :reader gles2-renderer-gl-renderer)
   (dmabuf-formats :initarg :dmabuf-formats :reader gles2-renderer-dmabuf-formats))
  (:documentation
   "A GLES2 context on the machine's GPU, with the driver's dma-buf capabilities.

DISPLAY and CONTEXT are EGL objects and are freed by CLOSE-GLES2-RENDERER; nothing
else holds a device resource.  The capability slots are what the driver said at
open time: they do not change while the context lives, and asking them once is why
a client's format feedback can be answered without a round trip."))

(defmethod print-object ((renderer gles2-renderer) stream)
  (print-unreadable-object (renderer stream :type t)
    (format stream "~A on ~A" (gles2-renderer-gl-version renderer)
            (gles2-renderer-gl-renderer renderer))))

(defun load-egl ()
  "Load libEGL, or signal GLES2-ERROR saying the machine has none.

Loaded on demand rather than at load time: a machine with no GPU must be able to run
the reference renderer, and a compositor that cannot start without a GPU is not the
compositor this project is building."
  (handler-case (cffi:load-foreign-library 'libegl)
    (error (condition)
      (error 'gles2-error
             :detail (format nil "libEGL could not be loaded: ~A" condition)))))

(defun split-extensions (string)
  "STRING as a list of extension names; NIL for NIL or an empty string."
  (let ((extensions '())
        (start 0))
    (when (or (null string) (zerop (length string)))
      (return-from split-extensions '()))
    (loop for space = (position #\Space string :start start)
          do (push (subseq string start space) extensions)
          if space
            do (setf start (1+ space))
          else
            do (return (nreverse extensions)))))

(defun make-gles2-renderer (&key (client-version 2))
  "Open the GPU and make a GLES2 (or CLIENT-VERSION) context current.

Signals GLES2-ERROR when the machine has no usable EGL, and says which step failed:
a machine without libEGL is a fact about the machine, not a compositor bug."
  (load-egl)
  (let ((display (cffi:null-pointer))
        (context (cffi:null-pointer))
        (renderer nil))
    (unwind-protect
         (progn
           (let ((get-platform-display (egl-proc "eglGetPlatformDisplayEXT")))
             (setf display
                   (cffi:foreign-funcall-pointer get-platform-display ()
                     :unsigned-int +egl-platform-surfaceless-mesa+
                     :pointer (cffi:null-pointer) :pointer (cffi:null-pointer)
                     :pointer))
             (when (cffi:null-pointer-p display)
               (error 'gles2-error
                      :detail "eglGetPlatformDisplayEXT(EGL_PLATFORM_SURFACELESS_MESA) returned no display")))
           (cffi:with-foreign-objects ((major :int) (minor :int))
             (unless (plusp (%egl-initialize display major minor))
               (error 'gles2-error
                      :detail (format nil "eglInitialize failed: ~A"
                                      (egl-error-string (%egl-get-error)))))
             (unless (plusp (%egl-bind-api +egl-opengl-es-api+))
               (error 'gles2-error
                      :detail (format nil "eglBindAPI(EGL_OPENGL_ES_API) failed: ~A"
                                      (egl-error-string (%egl-get-error)))))
             (cffi:with-foreign-object (attribs :int 3)
               (setf (cffi:mem-aref attribs :int 0) +egl-context-client-version+
                     (cffi:mem-aref attribs :int 1) client-version
                     (cffi:mem-aref attribs :int 2) +egl-none+)
               (setf context (%egl-create-context display +egl-no-config-khr+
                                                  (cffi:null-pointer) attribs)))
             (when (cffi:null-pointer-p context)
               (error 'gles2-error
                      :detail (format nil "eglCreateContext (GLES ~D) failed: ~A"
                                      client-version (egl-error-string (%egl-get-error)))))
             (unless (plusp (%egl-make-current display (cffi:null-pointer)
                                               (cffi:null-pointer) context))
               (error 'gles2-error
                      :detail (format nil "eglMakeCurrent failed: ~A"
                                      (egl-error-string (%egl-get-error)))))
             (setf renderer
                   (make-instance 'gles2-renderer
                                  :name "gles2"
                                  :description "EGL surfaceless, GLES2"
                                  :display display
                                  :context context
                                  :egl-vendor (or (%egl-query-string display +egl-vendor+) "")
                                  :egl-version (or (%egl-query-string display +egl-version+) "")
                                  :egl-extensions
                                  (split-extensions (%egl-query-string display +egl-extensions+))
                                  :gl-version (gl-string +gl-version+)
                                  :gl-renderer (gl-string +gl-renderer+)
                                  :dmabuf-formats (query-dmabuf-formats display)))
             renderer))
      ;; A failure before the renderer exists leaves only what is below to free.
      (unless renderer
        (unless (cffi:null-pointer-p context)
          (%egl-destroy-context display context))
        (unless (cffi:null-pointer-p display)
          (%egl-terminate display))))))

(defun gl-string (name)
  "A GL string for NAME (GL_VERSION, GL_RENDERER), through eglGetProcAddress.

The GL entry points are reached through EGL rather than by loading libGLESv2: the
context that answers them is EGL's, and a second library load could be a second
copy of the loader's state."
  (let ((function (egl-proc "glGetString")))
    (let ((pointer (cffi:foreign-funcall-pointer function ()
                     :unsigned-int name :pointer)))
      (if (cffi:null-pointer-p pointer)
          ""
          (cffi:foreign-string-to-lisp pointer)))))

(defun close-gles2-renderer (renderer)
  "Release the context and the display; a second call is a no-op."
  (let ((display (gles2-renderer-display renderer))
        (context (gles2-renderer-context renderer)))
    (unless (or (cffi:null-pointer-p display) (cffi:null-pointer-p context))
      (%egl-make-current display (cffi:null-pointer) (cffi:null-pointer)
                         (cffi:null-pointer))
      (%egl-destroy-context display context))
    (unless (cffi:null-pointer-p display)
      (%egl-terminate display))
    (setf (slot-value renderer 'display) (cffi:null-pointer)
          (slot-value renderer 'context) (cffi:null-pointer)))
  nil)

;;; ---------------------------------------------------------------------------
;;; What the renderer reports
;;; ---------------------------------------------------------------------------

(defun gles2-renderer-dmabuf-import-p (renderer)
  "True when the driver import dma-bufs at all (EGL_EXT_image_dma_buf_import)."
  (member "EGL_EXT_image_dma_buf_import"
          (gles2-renderer-egl-extensions renderer) :test #'string=))

(defun gles2-renderer-dmabuf-import-modifiers-p (renderer)
  "True when the driver can import a specific modifier, not only the linear case."
  (member "EGL_EXT_image_dma_buf_import_modifiers"
          (gles2-renderer-egl-extensions renderer) :test #'string=))

(defun check-gles2-renderer (renderer)
  "True when RENDERER is what a GPU renderer has to be to be useful.

Three things, and each one is a dependency of phase 5 rather than of this slice: a
context, a dma-buf import path, and at least one format to import.  A renderer that
answers no is still a valid renderer -- it just cannot serve a dma-buf client."
  (and (not (cffi:null-pointer-p (gles2-renderer-context renderer)))
       (gles2-renderer-dmabuf-import-p renderer)
       (plusp (length (gles2-renderer-dmabuf-formats renderer)))))
