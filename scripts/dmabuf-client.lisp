;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A linux-dmabuf client in Lisp: a dumb buffer's memory, a descriptor, a wl_buffer.
;;;;
;;;; This is the self-test client for phase 5d (D72).  It is deliberately the smallest
;;;; thing that exercises the whole protocol path: bind zwp_linux_dmabuf_v1, read the
;;;; format and modifier events, describe one plane of a *real* dma-buf, ask for a
;;;; wl_buffer, attach it and wait for the frame callback.  The pixels come from a
;;;; libdrm dumb buffer, exported with drmPrimeHandleToFD -- the same memory the
;;;; compositor will import -- so "did the client's pixels reach the frame" is
;;;; answerable pixel by pixel, which is the question D76 says a gate must ask.
;;;;
;;;; RUN takes a PUMP function rather than driving a reactor itself.  That is what
;;;; makes the same code work in two places: scripts/render-dmabuf-gate.lisp runs the
;;;; compositor in this process and pumps both ends, and MAIN below runs alone against
;;;; whatever compositor is in WAYLAND_DISPLAY.
;;;;
;;;; Modes:
;;;;
;;;;   :immed         create_immed, the client's id (the ordinary path)
;;;;   :create        create, the server's id, delivered in the `created' event
;;;;   :bad-planes      two planes for a one-plane format; INCOMPLETE (code 3)
;;;;   :bad-format      NV12, which this compositor does not advertise; INVALID_FORMAT (4)
;;;;   :bad-plane-index plane index 9; PLANE_IDX (1)
;;;;   :duplicate-plane  plane 0 twice; PLANE_SET (2)
;;;;   :bad-stride      a stride narrower than the width; OUT_OF_BOUNDS (6)
;;;;   :bad-dimensions  a zero width; INVALID_DIMENSIONS (5)
;;;;   :twice           a second create on the same params object; ALREADY_USED (0)

(asdf:load-system "cl-compositor-framework")

(defpackage #:dmabuf-client
  (:use #:cl)
  (:local-nicknames (#:wc #:wayland.client)
                    (#:drm #:cf.backend.drm)
                    (#:ffi #:wayland.ffi))
  (:export #:run
          #:main
          #:fill-pattern
          #:pattern-quadrants
          #:+pattern-width+
          #:+pattern-height+
          #:+attach-x+
          #:+attach-y+
          #:+format-xrgb8888+
          #:+format-nv12+
          #:+modifier-linear+
          #:+modifier-invalid+))

(in-package #:dmabuf-client)

;;; ---------------------------------------------------------------------------
;;; The picture
;;; ---------------------------------------------------------------------------
;;
;; Four quadrants, and each one earns its place:
;;
;;   red   top left      a channel swap turns it blue
;;   blue  top right     a channel swap turns it red
;;   white bottom left   a row-order flip puts it top left
;;   green bottom right  a flip moves it to top right
;;
;; So one comparison catches both of D76's mistakes at once, and neither colour can
;; hide behind the other.  XRGB8888's fourth byte is padding: it is written but the
;; reference comparison ignores it.

(defparameter +pattern-width+ 64)
(defparameter +pattern-height+ 48)
(defparameter +attach-x+ 10)
(defparameter +attach-y+ 10)

(defparameter +format-xrgb8888+ #x34325258)     ; "XR24", what a dumb buffer is
(defparameter +format-nv12+ #x3231564E)         ; "NV12", which we must refuse
(defparameter +modifier-linear+ 0)
(defparameter +modifier-invalid+ #x00FFFFFFFFFFFFFF)

(defun pattern-quadrants ()
  "The pattern in buffer coordinates: (X Y WIDTH HEIGHT ARGB), row 0 on top."
  (list (list 0 0 32 24 #xFFFF0000)             ; red
        (list 32 0 32 24 #xFF0000FF)            ; blue
        (list 0 24 32 24 #xFFFFFFFF)            ; white
        (list 32 24 32 24 #xFF00FF00)))         ; green

(defun fill-pattern (buffer)
  "Write the pattern into BUFFER's mapping, honouring the driver's pitch."
  (let* ((pitch (drm:dumb-buffer-pitch buffer))
         (pointer (drm:dumb-buffer-mapping buffer)))
    (dolist (quadrant (pattern-quadrants))
      (destructuring-bind (x0 y0 width height argb) quadrant
        (dotimes (row height)
          (dotimes (column width)
            (setf (cffi:mem-aref pointer :uint32
                                 (ash (+ (* pitch (+ y0 row))
                                         (* 4 (+ x0 column)))
                                      -2))
                  argb)))))
    buffer))

;;; ---------------------------------------------------------------------------
;;; Waiting, through the caller's pump
;;; ---------------------------------------------------------------------------

(defun wait-for (pump predicate what &key (seconds 20))
  "Pump both ends until PREDICATE is true; a timeout is an error, not a shrug.

A gate that proceeds after a timeout compares whatever happened to be on screen --
which is how clause 27 compared empty frames for four slices (D76)."
  (unless (funcall pump predicate :seconds seconds)
    (error "timed out after ~Ds waiting for ~A" seconds what)))

(defun roundtrip (display pump)
  "wl_display.sync, with the caller's pump, so a compositor in this process answers."
  (let* ((callback (wc:wl-display.sync display))
         (done nil))
    (push (lambda (event &rest arguments)
            (declare (ignore arguments))
            (when (eq event :done)
              (setf done t)))
          (wc:proxy-hooks callback))
    (wc:flush display)
    (wait-for pump (lambda () done) "wl_display.sync"))
  display)

;;; ---------------------------------------------------------------------------
;;; The global and its format list
;;; ---------------------------------------------------------------------------

(defun collect-globals (display pump)
  "Every (NAME INTERFACE VERSION) the first roundtrip reports, newest first."
  (let* ((registry (wc:wl-display.get-registry display))
         (globals '()))
    (push (lambda (event &rest arguments)
            (when (eq event :global)
              (destructuring-bind (name interface version) arguments
                (push (list name interface version) globals))))
          (wc:proxy-hooks registry))
    (roundtrip display pump)
    (values registry (nreverse globals))))

(defun find-global (globals interface)
  (find interface globals :key #'second :test #'string=))

(defun choose-format (dmabuf)
  "XRGB8888 with the linear modifier when it is on offer, else the first pair.

The dumb buffer is XR24 and linear, so anything else here means the advertisement and
the import would disagree -- which is the thing this chooses in order not to hide."
  (let* ((formats (wc:dmabuf-formats dmabuf))
         (entry (or (assoc +format-xrgb8888+ formats) (first formats))))
    (unless entry
      (error "the compositor advertised zwp_linux_dmabuf_v1 but no formats"))
    (let ((modifiers (cdr entry)))
      (unless modifiers
        (error "format ~A was advertised with no modifier at all"
               (format nil "#x~8,'0X" (car entry))))
      (values (car entry)
              (or (find +modifier-linear+ modifiers)
                  (find +modifier-invalid+ modifiers)
                  (first modifiers))))))

;;; ---------------------------------------------------------------------------
;;; One run
;;; ---------------------------------------------------------------------------

(defun run (display &key (mode :immed) pump
                            (card (or (uiop:getenv "CL_DMABUF_CARD") "/dev/dri/card1")))
  "Draw one dumb buffer through linux-dmabuf and wait for the frame callback.

Answers (values FORMAT MODIFIER WIDTH HEIGHT PITCH BUFFER-PROXY) -- the numbers the
gate needs to build the same picture in pixman.  Every :BAD-* mode lets the compositor's
protocol error propagate as WC:DISPLAY-ERROR instead of drawing anything."
  (unless pump
    (error "RUN needs a PUMP function: it cannot know whether a compositor shares this process"))
  (multiple-value-bind (registry globals) (collect-globals display pump)
    (let* ((compositor-entry (find-global globals "wl_compositor"))
           (dmabuf-entry (find-global globals "zwp_linux_dmabuf_v1")))
      (unless compositor-entry
        (error "the compositor has no wl_compositor global"))
      (unless dmabuf-entry
        (error "the compositor has no zwp_linux_dmabuf_v1 global -- it cannot import a dma-buf"))
      (let* ((compositor (wc:wl-registry.bind registry (first compositor-entry)
                                              "wl_compositor"
                                              (min 3 (third compositor-entry))))
             (dmabuf (wc:wl-registry.bind registry (first dmabuf-entry)
                                          "zwp_linux_dmabuf_v1"
                                          (min 3 (third dmabuf-entry))))
             (version (wc:proxy-version dmabuf)))
        (roundtrip display pump)
        (multiple-value-bind (format modifier) (choose-format dmabuf)
          (let* ((device (drm:open-drm-device card))
                 (dumb (drm:drm-create-dumb device +pattern-width+ +pattern-height+)))
            (unwind-protect
                 (progn
                   (drm:drm-map-dumb device dumb)
                   (fill-pattern dumb)
                   (draw-once display pump compositor dmabuf device dumb format modifier
                              version mode))
              (drm:drm-destroy-dumb device dumb)
              (drm:close-drm-device device))))))))

(defun wait-for-error (display pump what)
  "Pump until the compositor's protocol error arrives and is raised.

The predicate is never true: the only way out is the WC:DISPLAY-ERROR the client's
dispatch raises, and a timeout means the compositor accepted something it should have
refused -- which the caller turns into a failed check."
  (wc:flush display)
  (wait-for pump (lambda () nil) what :seconds 5))

(defun draw-once (display pump compositor dmabuf device dumb format modifier version mode)
  "Describe a plane, make a wl_buffer, attach it, and present one frame.

The :BAD-* modes each send one specific thing the protocol forbids and then pump until the
compositor disconnects with the matching error code; they never attach anything, so a
compositor that *accepts* the request is the only way past WAIT-FOR-ERROR."
  (declare (ignore version))
  (let* ((fd (drm:drm-export-dmabuf device dumb))
         (pitch (drm:dumb-buffer-pitch dumb))
         (width +pattern-width+)
         (height +pattern-height+)
         (hi (ldb (byte 32 32) modifier))
         (lo (ldb (byte 32 0) modifier))
         (params (wc:zwp-linux-dmabuf-v1.create-params dmabuf)))
    (flet ((die-unless-rejected (what)
             (wait-for-error display pump what)
             ;; Only reachable through the timeout: the compositor took the request.
             (error "the compositor accepted ~A instead of refusing it" what)))
      (cond
        ;; PLANE_SET: the same plane index twice.
        ((eq mode :duplicate-plane)
         (wc:zwp-linux-buffer-params-v1.add params fd 0 0 pitch hi lo)
         (wc:zwp-linux-buffer-params-v1.add params fd 0 0 pitch hi lo)
         (die-unless-rejected "plane 0 given twice"))
        ;; PLANE_IDX: an index outside 0..3, before any format is even known.
        ((eq mode :bad-plane-index)
         (wc:zwp-linux-buffer-params-v1.add params fd 9 0 pitch hi lo)
         (die-unless-rejected "plane index 9"))
        ;; OUT_OF_BOUNDS: a stride narrower than the width it describes.
        ((eq mode :bad-stride)
         (wc:zwp-linux-buffer-params-v1.add params fd 0 0 4 hi lo)
         (wc:zwp-linux-buffer-params-v1.create-immed params width height format 0)
         (die-unless-rejected "a stride of 4 for a 64-pixel-wide plane"))
        ;; INVALID_DIMENSIONS: a zero width.
        ((eq mode :bad-dimensions)
         (wc:zwp-linux-buffer-params-v1.add params fd 0 0 pitch hi lo)
         (wc:zwp-linux-buffer-params-v1.create-immed params 0 height format 0)
         (die-unless-rejected "a zero-width buffer"))
        ;; ALREADY_USED: a second create on a params object that made a buffer.
        ((eq mode :twice)
         (wc:zwp-linux-buffer-params-v1.add params fd 0 0 pitch hi lo)
         (wc:zwp-linux-buffer-params-v1.create-immed params width height format 0)
         (wc:zwp-linux-buffer-params-v1.create params width height format 0)
         (die-unless-rejected "a second create on the same params object"))
        (t
         (wc:zwp-linux-buffer-params-v1.add params fd 0 0 pitch hi lo)
         (when (eq mode :bad-planes)
           ;; A one-plane format with two planes: INCOMPLETE.  The second descriptor is
           ;; a fresh SCM_RIGHTS copy of the same dma-buf.
           (wc:zwp-linux-buffer-params-v1.add params fd 1 0 pitch hi lo))
         (let ((buffer
                 (ecase mode
                   ((:immed :bad-format)
                    (wc:zwp-linux-buffer-params-v1.create-immed
                     params width height
                     (if (eq mode :bad-format) +format-nv12+ format)
                     0))
                   ((:create :bad-planes)
                    ;; BAD-PLANES keeps a format we advertised and breaks the plane
                    ;; count, so the answer must be INCOMPLETE, not INVALID_FORMAT.
                    (wc:zwp-linux-buffer-params-v1.create params width height format 0)
                    (wc:flush display)
                    (wait-for pump
                              (lambda ()
                                (or (wc:buffer-params-created-buffer params)
                                    (wc:buffer-params-failed-p params)))
                              "created or failed")
                    (wc:buffer-params-created-buffer params)))))
           (when (eq mode :bad-planes)
             ;; Reached only when the compositor failed to reject the second plane: the
             ;; pump above raised the protocol error it should have sent.
             (return-from draw-once
               (values format modifier width height pitch buffer :not-rejected)))
           (unless buffer
             (error "the compositor answered `failed' for a linear XR24 dumb buffer"))
           (let ((surface (wc:wl-compositor.create-surface compositor))
                 (presented nil))
             (wc:wl-surface.attach surface buffer +attach-x+ +attach-y+)
             (wc:wl-surface.damage surface 0 0 width height)
             (let ((frame (wc:wl-surface.frame surface)))
               (push (lambda (event &rest arguments)
                       (declare (ignore arguments))
                       (when (eq event :done)
                         (setf presented t)))
                     (wc:proxy-hooks frame)))
             (wc:wl-surface.commit surface)
             (wc:flush display)
             (wait-for pump (lambda () presented) "the frame callback")
             (values format modifier width height pitch buffer))))))))

;;; ---------------------------------------------------------------------------
;;; Alone, against whatever compositor is in WAYLAND_DISPLAY
;;; ---------------------------------------------------------------------------

(defun main ()
  (let* ((display (wc:connect))
         (pump (lambda (predicate &key (seconds 20))
                 (let ((deadline (+ (get-internal-real-time)
                                    (* seconds internal-time-units-per-second))))
                   (loop
                     (when (funcall predicate) (return t))
                     (when (> (get-internal-real-time) deadline) (return nil))
                     (wc:dispatch display :timeout 0.01))))))
    (unwind-protect
         (multiple-value-bind (format modifier width height pitch buffer)
             (run display :mode :immed :pump pump)
           (format t "dmabuf-client: drew ~A~@[ (modifier #x~X)~] ~Dx~D, pitch ~D, buffer ~A~%"
                   (format nil "#x~8,'0X" format) modifier width height pitch
                   (and buffer (wc:proxy-id buffer))))
      (wc:disconnect display))))
