;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; linux-dmabuf tests: the parts that need no GPU and no socket.
;;;;
;;;; The whole path -- a real dma-buf from a real card, imported and drawn -- is
;;;; clause 29 (scripts/render-dmabuf-gate.lisp), because it needs a driver.  What is
;;;; testable anywhere is the decision making: which formats a renderer's answer
;;;; becomes once it is filtered to what this stack can draw, and whether a buffer is
;;;; drawable.  Those are the two places D72 says cannot be allowed to drift, and a
;;;; fake renderer is enough to pin them.

(in-package #:cl-user)

(defpackage #:wayland.test.dmabuf
  (:use #:cl #:rove)
  (:local-nicknames (#:render #:cf.render)
                    (#:dmabuf #:cf.dmabuf)
                    (#:srv #:wayland.server)
                    (#:wp #:wayland.protocol))
  (:documentation "Tests for linux-dmabuf's format filtering and buffer drawability."))

(in-package #:wayland.test.dmabuf)

;;; ---------------------------------------------------------------------------
;;; Renderers with answers we choose
;;; ---------------------------------------------------------------------------

(defparameter *driver-formats* nil
  "What the fake renderer says the driver can import: (FOURCC MODIFIER ...).")

(defclass test-renderer (render:renderer)
  ()
  (:documentation "A renderer whose capability answers are this file's."))

(defmethod render:renderer-dmabuf-formats ((renderer test-renderer))
  (declare (ignore renderer))
  *driver-formats*)

(defclass lame-renderer (render:renderer)
  ()
  (:documentation "A renderer with no import path at all -- the pixman situation."))

(defclass importing-renderer (test-renderer)
  ()
  (:documentation "A renderer whose import succeeds and takes nothing away."))

(defmethod render:dmabuf-buffer-import ((renderer importing-renderer) buffer)
  (declare (ignore renderer))
  (list :fake-import buffer))

(defun make-buffer (&key (width 64) (height 48) (fourcc #x34325258)
                         (planes '((0 . nil))) (opaque-p t))
  "A dmabuf-buffer resource that was never imported."
  (make-instance 'render:dmabuf-buffer
                 :client nil
                 :id 5
                 :interface (wp:resolve-interface "wl_buffer")
                 :width width
                 :height height
                 :fourcc fourcc
                 :planes (mapcar (lambda (entry)
                                   (declare (ignore entry))
                                   (render:make-dmabuf-plane 3 0 256 0))
                                 planes)
                 :opaque-p opaque-p))

;;; ---------------------------------------------------------------------------
;;; What gets advertised
;;; ---------------------------------------------------------------------------

(deftest supported-formats-are-the-intersection-with-what-we-draw
  (let ((*driver-formats* (list (list #x34325258 0 #x20000044051BA01) ; XR24, linear+tiled
                                (list #x3231564E 0)                  ; NV12: a texture program cannot
                                (list #x34324152))))                 ; RA24, no modifier list
    (let ((formats (dmabuf:supported-formats (make-instance 'test-renderer))))
      (ok (= 2 (length formats))
          "the driver's list minus the formats this renderer cannot draw")
      (ok (equal (list #x34325258 #x34324152) (mapcar #'car formats))
          "in the driver's order")
      (ok (equal (list 0 #x20000044051BA01) (cdr (first formats)))
          "every modifier the driver offered, untouched")
      (ok (equal (list dmabuf:+drm-format-mod-invalid+) (cdr (second formats)))
          "a format with no modifier is offered with MOD_INVALID, not dropped"))))

(deftest a-format-with-no-importable-modifier-is-not-the-same-as-absent
  (let ((*driver-formats* (list (list #x34325258))))
    (let ((formats (dmabuf:supported-formats (make-instance 'test-renderer))))
      (ok (= 1 (length formats)))
      (ok (equal (list dmabuf:+drm-format-mod-invalid+) (cdr (first formats)))))))

(deftest the-format-names-and-alpha-rule
  (ok (equal "XR24" (dmabuf:format-name #x34325258)))
  (ok (equal "AR24" (dmabuf:format-name #x34325241)))
  (ok (dmabuf:format-opaque-p #x34325258) "XRGB has no usable alpha")
  (ok (not (dmabuf:format-opaque-p #x34325241)) "ARGB is premultiplied, not opaque")
  (ok (equal "#x3231564E" (dmabuf:format-name #x3231564E))
      "an unknown format prints as its code, not as a crash"))

(deftest the-advertised-layouts-are-what-the-plane-will-scan
  ;; D117: the client picks from what it is told.  card1 refused a Vulkan client's
  ;; XRGB8888-with-DCC buffer because that modifier was in our feedback (the renderer
  ;; can import it) and not in the plane's table (the scanout cannot show it).
  (let ((*driver-formats* (list (list #x34325258 0 #x20000044051BA01)  ; XR24: linear + DCC
                                (list #x34324152)                    ; RA24: no modifier list
                                (list #x34325241 0))))               ; AR24: linear only
    (let ((importable (dmabuf:supported-formats (make-instance 'test-renderer))))
      (ok (equal importable (dmabuf:dmabuf-feedback-formats importable nil))
          "with no screen described, the renderer's list is the honest answer")
      (let ((answer (dmabuf:dmabuf-feedback-formats
                     importable (list (cons #x34325258 (list 0))))))
        (ok (= 1 (length answer)) "a format and a modifier both sides know survives")
        (ok (= #x34325258 (caar answer)))
        (ok (equal (list 0) (cdar answer))
            "and DCC -- importable but not scannable -- is not offered")
        (ok (null (assoc #x34324152 answer))
            "a format the plane never listed is not offered at all"))
      (let ((answer (dmabuf:dmabuf-feedback-formats
                     importable (list (cons #x34324152 (list 0 #x1234))))))
        (ok (equal (list 0 #x1234) (cdr (assoc #x34324152 answer)))
            "a format the renderer can import `whatever the tiling' gets the plane's list"))
      (let* ((log (make-string-output-stream))
             (srv:*log-level* :info)
             (srv:*log-stream* log)
             (answer (dmabuf:dmabuf-feedback-formats
                      importable (list (cons #x3231564E (list 0))))))
        (ok (equal importable answer)
            "nothing in common: the importable list, because no list is no client")
        (ok (search "direct scanout will decline" (get-output-stream-string log))
            "and the fallback says why it is a fallback")))))

(deftest a-layout-that-needs-more-than-one-plane-is-not-offered
  ;; D120: the client's ADDFB2 was refused because its XRGB8888 buffer was DCC-RETILED --
  ;; three planes -- and the framebuffer path names one.  A layout we cannot name is a
  ;; promise the card cannot keep, so it is not advertised.
  (ok (= 1 (dmabuf:dmabuf-modifier-planes 0))
      "LINEAR describes one plane")
  (ok (= 1 (dmabuf:dmabuf-modifier-planes dmabuf:+drm-format-mod-invalid+))
      "MOD_INVALID describes one plane")
  (ok (= 1 (dmabuf:dmabuf-modifier-planes #x200000000401901))
      "an AMD modifier without DCC describes one plane (64K_S)")
  (ok (= 2 (dmabuf:dmabuf-modifier-planes #x200000000413901))
      "DCC needs its metadata surface")
  (ok (= 3 (dmabuf:dmabuf-modifier-planes #x200000440517901))
      "DCC_RETILE needs the pipe-aligned surface too -- the client's own choice")
  (ok (= 1 (dmabuf:dmabuf-modifier-planes #x100000000000001))
      "another vendor's modifier is taken at its word")
  (let ((*driver-formats* (list (list #x34325258 0 #x200000000401901 #x200000440517901))))
    (let ((importable (dmabuf:supported-formats (make-instance 'test-renderer))))
      (ok (equal (list 0 #x200000000401901 #x200000440517901)
                 (cdr (first importable)))
          "the renderer imports all three")
      (let ((answer (dmabuf:dmabuf-feedback-formats
                     importable
                     (list (cons #x34325258 (list 0 #x200000000401901
                                                 #x200000440517901))))))
        (ok (equal (list 0 #x200000000401901)
                   (sort (copy-list (cdr (first answer))) #'<))
            "the scanout is offered only what one framebuffer can name")))))

(deftest a-renderer-with-no-import-path-offers-no-global
  (let ((*driver-formats* (list (list #x34325258 0))))
    (ok (not (null (render:renderer-dmabuf-formats (make-instance 'test-renderer))))
        "sanity: the test renderer answers what the driver said"))
  (ok (null (render:renderer-dmabuf-p (make-instance 'lame-renderer)))
      "the default answer is no")
  (ok (null (dmabuf:add-dmabuf-global nil (make-instance 'lame-renderer)))
      "so there is no global to register (D72's first rule)"))

(deftest a-buffer-that-was-imported-keeps-the-descriptor-a-plane-needs
  ;; D119: closing the descriptor once EGL had imported it left the scanout path with
  ;; `drmPrimeFDToHandle: Bad file descriptor', which ended the session the first time a
  ;; dma-buf client covered the output.  The descriptors belong to the buffer.
  (let* ((path "/dev/null")
         (fd (sb-posix:open path (logior sb-posix:o-rdonly)))
         (dmabuf (make-instance 'dmabuf:dmabuf :client nil :id 9 :interface nil))
         (params (make-instance 'dmabuf:buffer-params :client nil :id 10 :interface nil))
         (plane (render:make-dmabuf-plane fd 0 256 0))
         (buffer (make-buffer :planes '((0 . nil)))))
    (unwind-protect
         (progn
           (setf (dmabuf::dmabuf-renderer dmabuf) (make-instance 'importing-renderer)
                 (dmabuf::buffer-params-owner params) dmabuf
                 (render:dmabuf-buffer-planes buffer) (list plane))
           (ok (dmabuf::import-buffer params buffer) "the renderer imported the buffer")
           (ok (= fd (render:dmabuf-plane-fd plane))
               "and the descriptor the plane will import is still open")
           (ok (handler-case (progn (sb-posix:fstat fd) t)
                 (error () nil))
               "genuinely open, not just a number")
           (dmabuf::destroy-dmabuf-buffer buffer)
           (ok (minusp (render:dmabuf-plane-fd plane))
               "the buffer closes it at its death, and only then"))
      (ignore-errors (sb-posix:close fd)))))

;;; ---------------------------------------------------------------------------
;;; Drawability
;;; ---------------------------------------------------------------------------

(deftest a-dmabuf-buffer-is-drawable-only-when-imported
  (let ((buffer (make-buffer)))
    (ok (= 64 (render:buffer-pixel-width buffer)))
    (ok (= 48 (render:buffer-pixel-height buffer)))
    (ok (render:buffer-opaque-p buffer))
    (ok (not (render:buffer-drawable-p buffer))
        "no import yet: there are no pixels to sample")
    (push (cons (make-instance 'test-renderer) :an-import)
          (render:dmabuf-buffer-imports buffer))
    (ok (render:buffer-drawable-p buffer))
    (setf (render:dmabuf-buffer-failed-p buffer) t)
    (ok (not (render:buffer-drawable-p buffer))
        "a buffer whose import was refused is not drawable, even with an entry")))

(deftest a-dmabuf-buffer-answers-the-buffer-generics
  (let ((buffer (make-buffer :fourcc #x34324152 :opaque-p nil)))
    (ok (not (render:buffer-opaque-p buffer))
        "ARGB: the client's alpha is what gets blended")))

(deftest the-reference-renderer-refuses-a-dmabuf
  (let ((target (render:make-target 8 8))
        (buffer (make-buffer :width 8 :height 8)))
    (unwind-protect
         (ok (signals (render:composite-buffer target buffer) 'error))
      (render:destroy-target target))))
