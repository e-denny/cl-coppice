;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The phase-5 gate, fourth half (clause 29): a client hands us a dma-buf (D72).
;;;;
;;;; Run by scripts/render-dmabuf-gate.sh.  A Lisp client (scripts/dmabuf-client.lisp)
;;;; allocates a libdrm dumb buffer, writes four coloured quadrants into it, exports it
;;;; with drmPrimeHandleToFD, and describes that plane through zwp_linux_dmabuf_v1.
;;;; This compositor imports it as an EGLImage and draws it with the texture program.
;;;; The frame is then compared, byte for byte, with the same quadrants filled by the
;;;; reference renderer -- and every quadrant's colour is counted, because a frame with
;;;; no client in it compares equal to another frame with no client in it (D76).
;;;;
;;;; What is checked, in order:
;;;;
;;;;   1. a pixman compositor does not advertise the global at all (D72's first rule);
;;;;   2. a GPU compositor does, at version 3, and offers XRGB8888 with LINEAR;
;;;;   3. create_immed's buffer arrives and is drawn exactly where pixman would draw it;
;;;;   4. create's buffer, whose id the *server* chose and delivered in `created', too;
;;;;   5. an unadvertised format is INVALID_FORMAT (code 4), not a crash;
;;;;   6. two planes for a one-plane format is INCOMPLETE (code 3), not a crash.
;;;;
;;;; No master, no mode, no screen: a dumb buffer can be made on a card another
;;;; compositor owns, which is why this runs while the machine is in use.  No GPU or no
;;;; card answers 77, which is a skip.

(asdf:load-system "cl-compositor-framework")
(load (merge-pathnames "dmabuf-client.lisp" (make-pathname :name nil :type nil
                                                           :defaults *load-truename*)))

(defpackage #:dmabuf-gate
  (:use #:cl)
  (:local-nicknames (#:wc #:wayland.client)))

(in-package #:dmabuf-gate)

(defparameter *directory* nil)
(defparameter *gl* nil)
(defparameter *compositor* nil)
(defparameter *client* nil)
(defparameter *frame* nil)
(defparameter *captured* nil)
(defparameter *checks* 0)
(defparameter *failures* 0)

(defparameter *width* 200)
(defparameter *height* 150)
(defparameter *background* #xFF000000)

(defun find-global (display interface)
  "The global named INTERFACE on DISPLAY, comparing the wire names.

FIND-GLOBAL in the server compares with EQL, which is right for a symbol and wrong for
a string -- two equal strings are two objects.  A gate that asked it by name would
conclude, wrongly, that nothing was advertised."
  (find interface (wayland.server:display-globals display)
        :key #'wayland.server:global-interface :test #'string=))

(defun record-check (ok description &optional detail)
  (incf *checks*)
  (if ok
      (format t "  ok   ~A~@[ — ~A~]~%" description detail)
      (progn
        (incf *failures*)
        (format t "  FAIL ~A~@[ — ~A~]~%" description detail))))

;;; ---------------------------------------------------------------------------
;;; Pumping both ends
;;; ---------------------------------------------------------------------------

(defun surface-mapped ()
  (some (lambda (surface)
          (and (wayland.server:surface-mapped-p surface)
               (wayland.server:surface-current-buffer surface)))
        (cf:compositor-surfaces *compositor*)))

(defun capture-frame ()
  "Render the frame while the client's buffer is on screen, and keep its pixels.

Rendering here, once, at the moment the surface is first mapped, is the whole point:
a frame captured after the client has gone is a frame with no client in it (D76)."
  (cf:invalidate-output *compositor*)
  (cf:render-frame *compositor*)
  (setf *frame* (cf:frame-octets *compositor*)
        *captured* t))

(defun pump (predicate &key (seconds 30))
  "One reactor step for the compositor and one for the client, until PREDICATE.

Both ends live in this process, so neither can be allowed to block: the compositor's
run-once and the client's dispatch each get a turn, and a mapped client is photographed
the first time it is seen."
  (let ((display (cf:compositor-display *compositor*))
        (deadline (+ (get-internal-real-time)
                     (* seconds internal-time-units-per-second))))
    (loop
      (when (funcall predicate)
        (return t))
      (when (> (get-internal-real-time) deadline)
        (return nil))
      (wayland.server:run-once display :timeout 0)
      ;; The third-party case has no in-process client: it is a child process, and the
      ;; compositor's own socket is what it talks to.
      (when *client*
        (wc:dispatch *client* :timeout 0))
      (when (and (not *captured*) (surface-mapped))
        (capture-frame))
      (sleep 0.001))))

;;; ---------------------------------------------------------------------------
;;; The reference frame
;;; ---------------------------------------------------------------------------

(defun reference-frame ()
  "The client's four quadrants at its attach offset, drawn by the reference renderer."
  (let ((target (cf.render:make-target *width* *height*
                                       :renderer (cf.render:reference-renderer))))
    (unwind-protect
         (progn
           (cf.render:fill-target target *background*)
           (dolist (quadrant (dmabuf-client:pattern-quadrants))
             (destructuring-bind (x y width height argb) quadrant
               (cf.render:fill-rect target
                                    (+ dmabuf-client:+attach-x+ x)
                                    (+ dmabuf-client:+attach-y+ y)
                                    width height argb)))
           (cf.render:target-octets-copy target))
      (cf.render:destroy-target target))))

(defun word-at (octets x y)
  "The premultiplied ARGB word at X, Y of a frame of *WIDTH*."
  (let ((index (+ (* y *width* 4) (* x 4))))
    (logior (aref octets index)
            (ash (aref octets (1+ index)) 8)
            (ash (aref octets (+ index 2)) 16)
            (ash (aref octets (+ index 3)) 24))))

(defun count-word (octets word)
  (loop for index below (length octets) by 4
        count (= word (logior (aref octets index)
                              (ash (aref octets (1+ index)) 8)
                              (ash (aref octets (+ index 2)) 16)
                              (ash (aref octets (+ index 3)) 24)))))

(defun first-difference (a b)
  (loop for index below (min (length a) (length b))
        when (/= (aref a index) (aref b index))
          return index))

(defun describe-difference (a b index)
  (let* ((pixel-start (- index (mod index 4)))
         (word-a (logior (aref a pixel-start) (ash (aref a (1+ pixel-start)) 8)
                         (ash (aref a (+ pixel-start 2)) 16)
                         (ash (aref a (+ pixel-start 3)) 24)))
         (word-b (logior (aref b pixel-start) (ash (aref b (1+ pixel-start)) 8)
                         (ash (aref b (+ pixel-start 2)) 16)
                         (ash (aref b (+ pixel-start 3)) 24)))
         (total (loop for i below (min (length a) (length b))
                      count (/= (aref a i) (aref b i)))))
    (format nil "first at byte ~D (pixel ~D, ~D,~D): pixman #x~8,'0X, compositor #x~8,'0X; ~D of ~D bytes differ"
            index (floor pixel-start 4) (mod (floor pixel-start 4) *width*)
            (floor (floor pixel-start 4) *width*)
            word-a word-b total (length a))))

;;; ---------------------------------------------------------------------------
;;; One compositor, one client, one mode
;;; ---------------------------------------------------------------------------

(defparameter *compositor-arguments* nil
  "Extra keyword arguments for WITH-COMPOSITOR's session.

Only the feedback case uses any: naming the card's dev_t and its render node's is what
lets the dma-buf global be version 5 instead of 3 (D134), and a headless session has no
card of its own to ask.")

(defmacro with-compositor (&body body)
  `(let ((*compositor* (apply #'cf:make-headless-compositor
                              :width *width* :height *height* :scale 1
                              :display-name "wayland-0"
                              :runtime-dir *directory*
                              :background *background*
                              :renderer *gl*
                              *compositor-arguments*))
         (*frame* nil)
         (*captured* nil)
         (*client* nil))
     ;; The arrow would be a bitmap item over the client's buffer; this clause is
     ;; about the client's pixels, so the pointer is taken out of the picture.
     (setf (cf:compositor-cursor-visible-p *compositor*) nil)
     (unwind-protect (locally ,@body)
       (when *client*
         (ignore-errors (wc:disconnect *client*)))
       ;; A protocol error closed the connection from the other side; one more turn
       ;; lets the compositor finish tearing that client down cleanly.
       (ignore-errors (wayland.server:run-once (cf:compositor-display *compositor*)
                                               :timeout 0.01))
       (wayland.server:close-display (cf:compositor-display *compositor*)))))

(defun run-client (mode)
  "Connect, run one dmabuf-client session, and answer its (format modifier ...) values."
  (setf *client* (wc:connect))
  (dmabuf-client:run *client* :mode mode :pump #'pump))

(defun check-frame (name)
  "The captured frame against the reference, plus every quadrant's colour."
  (record-check (and *frame* (= (length *frame*) (* *width* *height* 4)))
                (format nil "~A: a frame was captured while the client was mapped" name)
                (format nil "~D octets" (if *frame* (length *frame*) 0)))
  (let* ((reference (reference-frame))
         (index (and *frame* (first-difference reference *frame*))))
    (record-check (and *frame* (null index))
                  (format nil "~A: the frame equals the same pattern drawn by pixman" name)
                  (if index
                      (describe-difference reference *frame* index)
                      (format nil "~D bytes, all equal" (length reference)))))
  (when *frame*
    (let ((red (count-word *frame* #xFFFF0000))
          (blue (count-word *frame* #xFF0000FF))
          (white (count-word *frame* #xFFFFFFFF))
          (green (count-word *frame* #xFF00FF00)))
      (record-check (and (= red 768) (= blue 768) (= white 768) (= green 768))
                    (format nil "~A: all four quadrants arrived, none of them swapped" name)
                    (format nil "red ~D, blue ~D, white ~D, green ~D (768 each expected)"
                            red blue white green)))
    (flet ((where (x y) (word-at *frame* (+ dmabuf-client:+attach-x+ x)
                                 (+ dmabuf-client:+attach-y+ y))))
      (record-check (= #xFFFF0000 (where 4 4))
                    (format nil "~A: the client's red is red, at its own top left" name)
                    (format nil "#x~8,'0X" (where 4 4)))
      (record-check (= #xFF0000FF (where 36 4))
                    (format nil "~A: its blue is blue, to the right of the red" name)
                    (format nil "#x~8,'0X" (where 36 4)))
      (record-check (= #xFFFFFFFF (where 4 28))
                    (format nil "~A: its white is *below* the red, not above it" name)
                    (format nil "#x~8,'0X" (where 4 28))))))

(defun the-immediate-case ()
  (format t "~%1. create_immed: the client's id, the ordinary path~%")
  (with-compositor
    (multiple-value-bind (format modifier width height pitch buffer)
        (run-client :immed)
      (record-check (= format dmabuf-client:+format-xrgb8888+)
                    "the client drew an XRGB8888 dma-buf"
                    (format nil "format #x~8,'0X, modifier #x~X, ~Dx~D, pitch ~D, buffer ~D"
                            format modifier width height pitch
                            (and buffer (wc:proxy-id buffer))))
      (check-frame "create_immed"))))

(defun the-create-case ()
  (format t "~%2. create: the buffer's id is the server's, delivered in `created'~%")
  (with-compositor
    (multiple-value-bind (format modifier width height pitch buffer)
        (run-client :create)
      (record-check (and buffer (>= (wc:proxy-id buffer) wayland.object:+first-server-id+))
                    "the wl_buffer's id came from the server's range, via `created'"
                    (format nil "buffer ~D, format #x~8,'0X, modifier #x~X, ~Dx~D pitch ~D"
                            (and buffer (wc:proxy-id buffer)) format modifier
                            width height pitch))
      (check-frame "create"))))

;;; ---------------------------------------------------------------------------
;;; The protocol errors
;;; ---------------------------------------------------------------------------

(defun expect-protocol-error (name mode code)
  "Run MODE and insist the compositor answers with protocol error CODE."
  (let ((seen :nothing))
    (with-compositor
      (handler-case
          (progn
            (run-client mode)
            (setf seen :no-error))
        (wc:display-error (condition)
          (setf seen (wc:display-error-code condition)))
        (error (condition)
          (setf seen (format nil "~A" condition)))))
    (record-check (eql seen code)
                  name
                  (format nil "error code ~A (expected ~D)" seen code))))

(defun frame-nonblack (frame)
  "How many pixels of FRAME are not (nearly) black: is the client drawn at all?"
  (loop for index below (length frame) by 4
        for word = (logior (aref frame index)
                           (ash (aref frame (1+ index)) 8)
                           (ash (aref frame (+ index 2)) 16)
                           (ash (aref frame (+ index 3)) 24))
        count (or (> (ldb (byte 8 16) word) 40)
                  (> (ldb (byte 8 8) word) 40)
                  (> (ldb (byte 8 0) word) 40))))

(defun find-executable (name)
  "NAME on PATH, as a namestring, or NIL.  The gate may not run it."
  (let ((path (uiop:getenv "PATH")))
    (when path
      (loop for directory in (uiop:split-string path :separator '(#\:))
            for candidate = (merge-pathnames name
                                             (uiop:ensure-directory-pathname directory))
            when (and (probe-file candidate)
                      (not (uiop:directory-pathname-p candidate)))
              return (namestring candidate)))))

(defvar *client-commits* 0
  "How many commits that named damage any client has made: a client's own beat.

The animation check below has to catch the client *changing something*, and this is the
only statement that says it did.  Counting commits and waiting for the count to move is
what makes that check evidence: the earlier version photographed the next pump iteration,
which is a millisecond later, and two captures of a client that renders at 60 Hz are the
same picture unless a commit happened to land in between (measured: two frames of
weston-simple-dmabuf-egl, 12305 non-black pixels each, while the cube was turning).")

(defmethod wayland.server:surface-committed :after ((surface wayland.server:surface) damage)
  (declare (ignore surface))
  (when damage
    (incf *client-commits*)))

(defun the-third-party-case ()
  "A real client that allocates its own dma-buf with GBM, against this compositor.

The gate's own client is in this repository and allocates with a dumb buffer, so it
would not notice a client that describes an *allocator's* buffer: weston's client adds
one plane per plane GBM reports, and on this driver an AMD tiled buffer has two (colour
and compression metadata).  Requiring two planes for a one-plane format disconnected it
-- the defect this case exists for (D78).  Skipped, not failed, when the client is not
installed: it is weston's, not ours."
  (format t "~%5. a real client: weston-simple-dmabuf-egl~%")
  (let ((binary (find-executable "weston-simple-dmabuf-egl")))
    (unless binary
      (format t "  skip  weston-simple-dmabuf-egl is not installed~%")
      (return-from the-third-party-case nil))
    (with-compositor
      (let ((process (sb-ext:run-program binary nil :wait nil
                                         :output *standard-output*
                                         :error *standard-output*)))
        (unwind-protect
             (progn
               (unless (pump (lambda () *captured*) :seconds 30)
                 (error "weston-simple-dmabuf-egl never put a frame on screen"))
               (let* ((surface (find-if (lambda (surface)
                                          (and (wayland.server:surface-mapped-p surface)
                                               (wayland.server:surface-current-buffer surface)))
                                        (cf:compositor-surfaces *compositor*)))
                      (buffer (and surface (wayland.server:surface-current-buffer surface))))
                 (record-check (typep buffer 'cf.render:dmabuf-buffer)
                               "weston-simple-dmabuf-egl's buffer is a dma-buf, not shm"
                               (format nil "~A" (and buffer (type-of buffer))))
                 (record-check (plusp (frame-nonblack *frame*))
                               "and its window is on screen"
                               (format nil "~D non-black pixels" (frame-nonblack *frame*)))
                 ;; Its own content is a square that moves across the window, so the
                 ;; *second* frame is the honest test that what is on screen is the
                 ;; client's live pixels rather than a stale copy -- and unlike a count
                 ;; of saturated colours it does not depend on where the square happened
                 ;; to be (a colour count of the gradient at one instant was 0 red on a
                 ;; run that was otherwise fine).
                 (let ((first *frame*)
                       (commits *client-commits*))
                   ;; :MANUAL: PUMP does not photograph on its next iteration -- this
                   ;; picture waits for the commit that says something changed, which is
                   ;; what makes "the next frame differs" evidence rather than a coin
                   ;; toss on whether the client redrew in the millisecond between two
                   ;; captures (found by the D81 gate run: two captures, 12305 non-black
                   ;; pixels each, of a cube that was turning).
                   (setf *captured* :manual
                         *frame* nil)
                   (unless (pump (lambda () (> *client-commits* commits)) :seconds 10)
                     (error "weston-simple-dmabuf-egl stopped presenting"))
                   (capture-frame)
                   (record-check (not (equalp first *frame*))
                                 "and the next frame differs: its animation is live"
                                 (format nil "~D non-black pixels, after a commit that damaged ~D"
                                         (frame-nonblack *frame*)
                                         (- *client-commits* commits))))))
          (when (sb-ext:process-alive-p process)
            (sb-ext:process-kill process 15)))))))

(defun third-party-frame-checks (name process &key expected-buffer-type (animated t))
  "The checks every real client's frame has to pass, whatever allocated its buffer.

ANIMATED is NIL for a client whose picture is deliberately static: weston's feedback
client exists to exercise the parameters, and one commit is the whole of what it promises."
  (unless (pump (lambda () *captured*) :seconds 30)
    (error "~A never put a frame on screen" name))
  (let* ((surface (find-if (lambda (surface)
                             (and (wayland.server:surface-mapped-p surface)
                                  (wayland.server:surface-current-buffer surface)))
                           (cf:compositor-surfaces *compositor*)))
         (buffer (and surface (wayland.server:surface-current-buffer surface))))
    (record-check (typep buffer expected-buffer-type)
                  (format nil "~A's buffer is ~A, not ~A"
                          name
                          (if (eq expected-buffer-type 'cf.render:dmabuf-buffer)
                              "a dma-buf" "a client buffer")
                          (if (eq expected-buffer-type 'cf.render:dmabuf-buffer)
                              "shm" "something else"))
                  (format nil "~A" (and buffer (type-of buffer))))
    (record-check (plusp (frame-nonblack *frame*))
                  (format nil "~A's window is on screen" name)
                  (format nil "~D non-black pixels" (frame-nonblack *frame*)))
    (when animated
      (let ((first *frame*)
            (commits *client-commits*))
        ;; :MANUAL tells PUMP not to photograph on its next iteration: this picture is
        ;; taken only once the client has said its pixels changed.
        (setf *captured* :manual
              *frame* nil)
        (unless (pump (lambda () (> *client-commits* commits)) :seconds 10)
          (error "~A stopped presenting" name))
        (capture-frame)
        (record-check (not (equalp first *frame*))
                      (format nil "~A's next frame differs: it is animating" name)
                      (format nil "~D non-black pixels, after a commit that damaged ~D"
                              (frame-nonblack *frame*) (- *client-commits* commits)))))
    (unless (sb-ext:process-alive-p process)
      (error "~A exited before the gate finished with it" name))))

(defun the-vulkan-case ()
  "A Vulkan client's swapchain, which is the half of the exit gate a toolkit does not test.

Mesa's Wayland WSI can present through `wl_shm`, so a Vulkan client that draws is not by
itself evidence of the linux-dmabuf path -- the buffer's type is.  vkcube is started with
its Wayland WSI named explicitly because the XCB one is its default when X is around, and
it is skipped, not failed, when the binary is not installed (it is the Vulkan SDK's, not
ours).  The cube spins for as long as the gate needs it and is killed afterwards."
  (format t "~%6. a Vulkan client: vkcube --wsi wayland~%")
  (let ((binary (or (find-executable "vkcube")
                    (find-executable "vkcube-wayland"))))
    (unless binary
      (format t "  skip  vkcube is not installed\n")
      (return-from the-vulkan-case nil))
    (with-compositor
      (let ((process (sb-ext:run-program binary
                                         (list "--wsi" "wayland" "--c" "100000")
                                         :wait nil
                                         :output *standard-output*
                                         :error *standard-output*)))
        (unwind-protect
             (third-party-frame-checks "vkcube" process
                                       :expected-buffer-type 'cf.render:dmabuf-buffer)
          (when (sb-ext:process-alive-p process)
            (sb-ext:process-kill process 15)))))))

(defun mapped-window-count ()
  "How many surfaces are on screen with pixels: a window, or a window and its menu."
  (count-if (lambda (surface)
              (and (wayland.server:surface-mapped-p surface)
                   (wayland.server:surface-current-buffer surface)))
            (cf:compositor-surfaces *compositor*)))

(defun the-menu-case ()
  "A fullscreen dma-buf window with an xdg_popup over it (phase 5's last sentence).

The gate sentence is `direct scanout engages for a fullscreen 1080p client and disengages
on popup'; the card measures the engage/disengage transition, and this measures the client
and the compositor that have to make it possible without a card in the way.  No plane
here, so no frame is direct -- what the popup can add is the *second item* the decision
refuses on, and that is a fact about the scene, not about the card (the unit suite pins
the refusal itself).  What this case proves is that the client holds both roles at once
and that the menu's pixels arrive over the window's and leave when it is destroyed.

Skipped, not failed, when the fixture was not built: the shell builds it when a compiler
and libdrm are there, and a machine without them can still run the rest of clause 29."
  (format t "~%8. a fullscreen dma-buf window with a menu over it: the popup half~%")
  (let ((binary (uiop:getenv "DMABUF_POPUP_CLIENT")))
    (unless (and binary (plusp (length binary)))
      (format t "  skip  the dma-buf popup client was not built~%")
      (return-from the-menu-case nil))
    (let ((card (or (uiop:getenv "CL_DMABUF_CARD") "/dev/dri/card1")))
      (with-compositor
        ;; Nothing is photographed on the way to a predicate: the window-only frame,
        ;; the menu frame and the frame after the menu are three different claims.
        (setf *captured* :manual)
        (let ((process (sb-ext:run-program binary
                                           (list "--hold" "2" "--popup-hold" "2"
                                                 "--card" card)
                                           :wait nil :search nil
                                           :output *standard-output*
                                           :error *standard-output*)))
          (unwind-protect
               (progn
                 ;; The window first, before the menu: the toplevel is the dma-buf.
                 (unless (pump (lambda () (>= (mapped-window-count) 1)) :seconds 30)
                   (error "the dma-buf window never mapped"))
                 (let ((window (find-if (lambda (surface)
                                          (and (wayland.server:surface-mapped-p surface)
                                               (wayland.server:surface-current-buffer surface)))
                                        (cf:compositor-surfaces *compositor*))))
                   (record-check (typep (wayland.server:surface-current-buffer window)
                                        'cf.render:dmabuf-buffer)
                                 "the fullscreen window's buffer is a dma-buf"
                                 (format nil "~A" (type-of (wayland.server:surface-current-buffer
                                                            window)))))
                 ;; Then the menu: two things to draw is what the direct decision refuses on.
                 (record-check (pump (lambda () (>= (mapped-window-count) 2)) :seconds 30)
                               "the menu mapped over the window")
                 (capture-frame)
                 (let ((magenta (count-word *frame* #xFFCC33CC))
                       (blue (count-word *frame* #xFF203060)))
                   (record-check (> magenta 9500)
                                 "the menu's pixels are on screen, over the window"
                                 (format nil "~D magenta pixels" magenta))
                   (record-check (plusp blue)
                                 "and the window under it is drawn too, not replaced"
                                 (format nil "~D of its blue pixels" blue)))
                 ;; The dismissal: one window again, and no menu pixels anywhere.
                 (record-check (pump (lambda () (<= (mapped-window-count) 1)) :seconds 30)
                               "the menu was destroyed, leaving the window")
                 ;; CAPTURE-FRAME prunes the unmapped surface and repaints the whole
                 ;; output, so this is the frame after the menu on a screen it owned.
                 (capture-frame)
                 (let ((magenta (count-word *frame* #xFFCC33CC))
                       (red (count-word *frame* #xFF6E1E28)))
                   (record-check (zerop magenta)
                                 "no menu pixel survives the dismissal"
                                 (format nil "~D magenta pixels" magenta))
                   (record-check (plusp red)
                                 "and the window is still there, in its third-phase colour"
                                 (format nil "~D red pixels" red))))
            (when (sb-ext:process-alive-p process)
              (sb-ext:process-kill process 15))
            (ignore-errors (sb-ext:process-close process))))))))

(defun the-feedback-case ()
  "A client that allocates by the feedback it is given (D134).

weston-simple-dmabuf-feedback reads the format table, the sampling device and the tranches,
allocates a buffer with GBM that the first tranche says this plane will scan, and draws it.
Its buffer arriving at all is the answer: a client that never heard the parameters, or heard
a table it could not resolve, has no dma-buf to hand us.  Skipped, not failed, when the
client is not installed -- it is weston's, not ours."
  (format t "~%7. a client that allocates by feedback: weston-simple-dmabuf-feedback~%")
  (let ((binary (find-executable "weston-simple-dmabuf-feedback")))
    (unless binary
      (format t "  skip  weston-simple-dmabuf-feedback is not installed~%")
      (return-from the-feedback-case nil))
    (let* ((card (or (uiop:getenv "CL_DMABUF_CARD") "/dev/dri/card1"))
           (scanout-device (cf.backend.drm:drm-device-number card))
           (main-device (cf.backend.drm:drm-render-node-number card)))
      (unless (and scanout-device main-device)
        (format t "  skip  ~A has no pair of device numbers to name~%" card)
        (return-from the-feedback-case nil))
      (let ((*compositor-arguments* (list :main-device main-device
                                          :scanout-device scanout-device)))
        (with-compositor
          (let ((global (find-global (cf:compositor-display *compositor*)
                                     "zwp_linux_dmabuf_v1")))
            (record-check (eql 5 (and global (wayland.server:global-version global)))
                          "a session that can name its devices offers version 5"
                          (format nil "main_device #x~X, scanout #x~X"
                                  main-device scanout-device)))
          (let ((process (sb-ext:run-program binary nil :wait nil
                                             :output *standard-output*
                                             :error *standard-output*)))
            (unwind-protect
                 (third-party-frame-checks
                  "weston-simple-dmabuf-feedback" process
                  :expected-buffer-type 'cf.render:dmabuf-buffer
                  ;; Its picture is a still: the protocol is what this case tests.
                  :animated nil)
              (when (sb-ext:process-alive-p process)
                (sb-ext:process-kill process 15)))))))))

(defun the-error-cases ()
  (format t "~%3. the XML's error codes, which are the validation checklist~%")
  (expect-protocol-error
   "an unadvertised format is INVALID_FORMAT, not a crash"
   :bad-format
   linux-dmabuf-v1:+zwp-linux-buffer-params-v1-error-invalid-format+)
  (expect-protocol-error
   "a gap in the plane indices is INCOMPLETE, not a crash"
   :plane-gap
   linux-dmabuf-v1:+zwp-linux-buffer-params-v1-error-incomplete+)
  (expect-protocol-error
   "the same plane index twice is PLANE_SET"
   :duplicate-plane
   linux-dmabuf-v1:+zwp-linux-buffer-params-v1-error-plane-set+)
  (expect-protocol-error
   "plane index 9 is PLANE_IDX, refused before any format is known"
   :bad-plane-index
   linux-dmabuf-v1:+zwp-linux-buffer-params-v1-error-plane-idx+)
  (expect-protocol-error
   "a zero width is INVALID_DIMENSIONS"
   :bad-dimensions
   linux-dmabuf-v1:+zwp-linux-buffer-params-v1-error-invalid-dimensions+)
  (expect-protocol-error
   "a stride narrower than the width it describes is OUT_OF_BOUNDS"
   :bad-stride
   linux-dmabuf-v1:+zwp-linux-buffer-params-v1-error-out-of-bounds+)
  (expect-protocol-error
   "a second create on one params object is ALREADY_USED"
   :twice
   linux-dmabuf-v1:+zwp-linux-buffer-params-v1-error-already-used+))

;;; ---------------------------------------------------------------------------
;;; What a session without a GPU renderer advertises
;;; ---------------------------------------------------------------------------

(defun the-pixman-case ()
  (format t "~%0. a session that cannot import does not offer the global (D72)~%")
  (let* ((directory *directory*)
         (compositor (cf:make-headless-compositor
                      :width 64 :height 64 :display-name "wayland-1"
                      :runtime-dir directory :renderer nil)))
    (unwind-protect
         (let ((display (cf:compositor-display compositor)))
           (record-check (null (find-global display "zwp_linux_dmabuf_v1"))
                         "a pixman compositor offers no zwp_linux_dmabuf_v1")
           (record-check (not (null (find-global display "wl_shm")))
                         "it still offers wl_shm, which is what its clients fall back to"))
      (wayland.server:close-display (cf:compositor-display compositor)))))

(defun the-global-case ()
  (format t "~%1. a GPU session offers it, at version 3, with the driver's formats~%")
  (let* ((compositor (cf:make-headless-compositor
                      :width 64 :height 64 :display-name "wayland-1"
                      :runtime-dir *directory* :renderer *gl*))
         (display (cf:compositor-display compositor)))
    (unwind-protect
         (let ((global (find-global display "zwp_linux_dmabuf_v1")))
           (record-check (not (null global))
                         "a GPU compositor offers zwp_linux_dmabuf_v1")
           (record-check (eql 3 (and global (wayland.server:global-version global)))
                         "at version 3: format and modifier events, no feedback objects")
           (let* ((formats (cf.dmabuf:supported-formats *gl*))
                  (entry (assoc dmabuf-client:+format-xrgb8888+ formats)))
             (record-check (not (null entry))
                           "XRGB8888 is offered"
                           (format nil "~D format~:P from the driver" (length formats)))
             (record-check (and entry (member dmabuf-client:+modifier-linear+ (cdr entry)))
                           "with the LINEAR modifier, which is what a dumb buffer is"
                           (format nil "modifier #x~X" (and entry (first (cdr entry)))))))
      (wayland.server:close-display display))))

;;; ---------------------------------------------------------------------------
;;; Main
;;; ---------------------------------------------------------------------------

(defun main ()
  (setf *directory* (uiop:getenv "XDG_RUNTIME_DIR"))
  (unless (and *directory* (plusp (length *directory*)))
    (format t "  FAIL no XDG_RUNTIME_DIR; the driver script provides one~%")
    (uiop:quit 1))
  (format t "render-dmabuf-gate: a client's dma-buf, imported and drawn (phase 5, D72)~%")
  ;; A card is needed by the *client* half, so its absence is a skip and not a
  ;; failure of the compositor.
  (handler-case
      (let ((device (cf.backend.drm:open-drm-device
                     (or (uiop:getenv "CL_DMABUF_CARD") "/dev/dri/card1"))))
        (cf.backend.drm:close-drm-device device))
    (error (condition)
      (format t "  SKIP no card for a dma-buf client: ~A~%" condition)
      (uiop:quit 77)))
  (handler-case (setf *gl* (cf.render.gles2:make-gles2-renderer))
    (cf.render.gles2:gles2-error (condition)
      (format t "  SKIP no GPU renderer on this machine: ~A~%"
              (cf.render.gles2:gles2-error-detail condition))
      (uiop:quit 77))
    (error (condition)
      (format t "  FAIL opening the GPU renderer signalled ~A: ~A~%"
              (type-of condition) condition)
      (uiop:quit 1)))
  (unwind-protect
       (handler-case
           (progn
             (the-pixman-case)
             (the-global-case)
             (the-immediate-case)
             (the-create-case)
             (the-error-cases)
             (the-third-party-case)
             (the-vulkan-case)
             (the-feedback-case)
             (the-menu-case))
         (error (condition)
           (format t "  FAIL the gate itself failed: ~A~%" condition)
           (incf *failures*)))
    (cf.render.gles2:close-gles2-renderer *gl*))
  (format t "  ---- ~D checks, ~D failed~%" *checks* *failures*)
  (uiop:quit (if (and (zerop *failures*) (plusp *checks*)) 0 1)))

(main)
