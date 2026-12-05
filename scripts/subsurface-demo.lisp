;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A demonstration sub-surface client: a window with a second surface inside it.
;;;;
;;;; This is the consumer wl_subcompositor needs in order to be exercised end to
;;;; end: a toplevel filled with one colour, a child surface filled with another,
;;;; and a wl_subsurface that puts the child at a position inside the parent.  It
;;;; is the smallest client that draws through the commit rule -- the child's own
;;;; commit and then the parent's -- rather than something the compositor can
;;;; pretend about.
;;;;
;;;; Run it through scripts/subsurface-demo.sh, which sets up the Lisp image:
;;;;
;;;;   subsurface-demo.sh                          a window, a child above it
;;;;   subsurface-demo.sh --offset 40,30           move the child
;;;;   subsurface-demo.sh --place below            put the child under the parent
;;;;   subsurface-demo.sh --mode desync            the child applies its own commit
;;;;   subsurface-demo.sh --size 320x240 --hold 5  a bigger window, five seconds
;;;;
;;;; --hold exists so a screenshot can be taken while the tree is up; without it
;;;; the client exits as soon as the frames it asked for have arrived.

(asdf:load-system "cl-wayland-client")

(defpackage #:coppice-subsurface-demo
  (:use #:cl)
  (:local-nicknames (#:wc #:wayland.client)
                    (#:ffi #:wayland.ffi))
  (:export #:main
           #:run-demo))

(in-package #:coppice-subsurface-demo)

(defparameter +answer-timeout+ 5
  "How long to wait for a compositor's answers, in seconds.")

(defstruct demo-request
  "What one invocation asked for."
  (parent-colour #xFF303880)
  (child-colour #xFF40C060)
  (offset-x 40)
  (offset-y 30)
  (width 200)
  (height 150)
  (place :above)
  (mode :sync)
  (frames 3)
  (hold 0))

(defun parse-colour (text)
  "Parse RRGGBB from TEXT as an opaque ARGB colour, or signal an error."
  (unless (and (= 6 (length text))
               (every (lambda (character) (digit-char-p character 16)) text))
    (error "~S is not a colour; the form is six hexadecimal digits, for example 40C060"
           text))
  (logior #xFF000000 (parse-integer text :radix 16)))

(defun parse-size (text)
  "Parse WIDTHxHEIGHT from TEXT; signals an error on anything else."
  (let ((x (position #\x text)))
    (unless x
      (error "~S is not a size; the form is WIDTHxHEIGHT, for example 320x240" text))
    (let ((width (parse-integer text :end x :junk-allowed t))
          (height (parse-integer text :start (1+ x) :junk-allowed t)))
      (unless (and width height (plusp width) (plusp height))
        (error "~S is not a size" text))
      (values width height))))

(defun parse-offset (text)
  "Parse X,Y from TEXT; signals an error on anything else."
  (let ((comma (position #\, text)))
    (unless comma
      (error "~S is not an offset; the form is X,Y, for example 40,30" text))
    (let ((x (parse-integer text :end comma :junk-allowed t))
          (y (parse-integer text :start (1+ comma) :junk-allowed t)))
      (unless (and x y)
        (error "~S is not an offset" text))
      (values x y))))

(defun parse-arguments (arguments)
  "Turn the command line into a DEMO-REQUEST; signals an error on misuse."
  (let ((request (make-demo-request)))
    (loop while arguments
          do (let ((argument (pop arguments)))
               (cond
                 ((string= argument "--parent-colour")
                  (setf (demo-request-parent-colour request)
                        (parse-colour (or (pop arguments)
                                          (error "--parent-colour needs a colour")))))
                 ((string= argument "--child-colour")
                  (setf (demo-request-child-colour request)
                        (parse-colour (or (pop arguments)
                                          (error "--child-colour needs a colour")))))
                 ((string= argument "--offset")
                  (multiple-value-bind (x y)
                      (parse-offset (or (pop arguments) (error "--offset needs X,Y")))
                    (setf (demo-request-offset-x request) x
                          (demo-request-offset-y request) y)))
                 ((string= argument "--size")
                  (multiple-value-bind (width height)
                      (parse-size (or (pop arguments) (error "--size needs WIDTHxHEIGHT")))
                    (setf (demo-request-width request) width
                          (demo-request-height request) height)))
                 ((string= argument "--place")
                  (let ((value (or (pop arguments) (error "--place needs above or below"))))
                    (setf (demo-request-place request)
                          (cond ((string= value "above") :above)
                                ((string= value "below") :below)
                                (t (error "~S is not above or below" value))))))
                 ((string= argument "--mode")
                  (let ((value (or (pop arguments) (error "--mode needs sync or desync"))))
                    (setf (demo-request-mode request)
                          (cond ((string= value "sync") :sync)
                                ((string= value "desync") :desync)
                                (t (error "~S is not sync or desync" value))))))
                 ((string= argument "--frames")
                  (setf (demo-request-frames request)
                        (parse-integer (or (pop arguments) (error "--frames needs a number"))
                                       :junk-allowed t)))
                 ((string= argument "--hold")
                  (setf (demo-request-hold request)
                        (parse-integer (or (pop arguments) (error "--hold needs seconds"))
                                       :junk-allowed t)))
                 ((string= argument "--help")
                  (return-from parse-arguments :help))
                 (t (error "~S is not an option this tool knows" argument)))))
    request))

;;; ---------------------------------------------------------------------------
;;; Talking to the compositor
;;; ---------------------------------------------------------------------------

(defun find-global (globals interface)
  "The (NAME INTERFACE VERSION) entry for INTERFACE in GLOBALS, or NIL."
  (find interface globals :key #'second :test #'string=))

(defun bind-interface (registry globals interface version)
  "Bind INTERFACE at VERSION from REGISTRY, clamped to what the compositor offered."
  (let ((global (find-global globals interface)))
    (unless global
      (error "the compositor does not offer ~A" interface))
    (wc:wl-registry.bind registry (first global) interface
                         (min version (third global)))))

(defun wait-for (display predicate description)
  "Dispatch DISPLAY until PREDICATE is true, or signal an error naming DESCRIPTION."
  (let ((limit (+ (get-internal-real-time)
                  (* +answer-timeout+ internal-time-units-per-second))))
    (loop
      (when (funcall predicate) (return t))
      (when (>= (get-internal-real-time) limit)
        (error "the compositor did not answer ~A within ~D seconds"
               description +answer-timeout+))
      (wc:dispatch display :timeout 0.05))))

(defun fill-surface (shm colour width height)
  "A pool and buffer of COLOUR sized WIDTH x HEIGHT; returns (values POOL BUFFER)."
  (let* ((stride (* 4 width))
         (pool (wc:make-client-pool shm (* stride height)))
         (buffer (wc:allocate-client-buffer pool
                                            :width width :height height
                                            :stride stride :format 0)))
    (wc:client-buffer-fill buffer colour)
    (values pool buffer)))

(defun make-window (display registry globals request)
  "Map a toplevel of the requested size; returns its surface, shell and buffers."
  (let* ((compositor (bind-interface registry globals "wl_compositor" 1))
         (shm (bind-interface registry globals "wl_shm" 1))
         (wm-base (bind-interface registry globals "xdg_wm_base" 1))
         (surface (wc:wl-compositor.create-surface compositor))
         (shell (wc:xdg-wm-base.get-xdg-surface wm-base surface))
         (toplevel (wc:xdg-surface.get-toplevel shell))
         (configure nil))
    (push (lambda (event &rest arguments)
            (when (eq event :configure)
              (setf configure arguments)))
          (wc:proxy-hooks shell))
    (wc:xdg-toplevel.set-title toplevel "subsurface-demo")
    (wc:xdg-toplevel.set-app-id toplevel "subsurface-demo")
    (wc:wl-surface.commit surface)
    (wc:flush display)
    (wait-for display (lambda () configure) "the first configure")
    (multiple-value-bind (pool buffer)
        (fill-surface shm (demo-request-parent-colour request)
                      (demo-request-width request) (demo-request-height request))
      (wc:xdg-surface.ack-configure shell (first configure))
      (wc:wl-surface.attach surface buffer 0 0)
      (wc:wl-surface.damage surface 0 0
                            (demo-request-width request)
                            (demo-request-height request))
      (wc:wl-surface.commit surface)
      (wc:flush display)
      (values surface shell toplevel pool buffer compositor shm))))

(defun make-child (display compositor shm subcompositor parent request)
  "Put a coloured child surface into PARENT; returns its surface and buffers."
  (let* ((surface (wc:wl-compositor.create-surface compositor))
         (subsurface (wc:wl-subcompositor.get-subsurface subcompositor surface parent)))
    (wc:wl-subsurface.set-position subsurface
                                    (demo-request-offset-x request)
                                    (demo-request-offset-y request))
    (ecase (demo-request-place request)
      (:above (wc:wl-subsurface.place-above subsurface parent))
      (:below (wc:wl-subsurface.place-below subsurface parent)))
    (ecase (demo-request-mode request)
      (:sync (wc:wl-subsurface.set-sync subsurface))
      (:desync (wc:wl-subsurface.set-desync subsurface)))
    (multiple-value-bind (pool buffer)
        (fill-surface shm (demo-request-child-colour request) 60 40)
      (wc:wl-surface.attach surface buffer 0 0)
      (wc:wl-surface.damage surface 0 0 60 40)
      ;; The child's own commit, then the parent's: in synchronized mode only the
      ;; second one makes the pixels visible.
      (wc:wl-surface.commit surface)
      (wc:flush display)
      (values surface pool buffer subsurface))))

(defun await-frames (display surface count)
  "Ask SURFACE for COUNT frames and dispatch until they have arrived."
  (dotimes (index count)
    (let ((done nil))
      (let ((callback (wc:wl-surface.frame surface)))
        (push (lambda (event &rest arguments)
                (declare (ignore arguments))
                (when (eq event :done)
                  (setf done t)))
              (wc:proxy-hooks callback)))
      (wc:wl-surface.commit surface)
      (wc:flush display)
      (wait-for display (lambda () done) "a frame callback"))))

(defun run-demo (request)
  "Draw a window with a sub-surface in it; returns true.

REQUEST is a DEMO-REQUEST.  Signals an error when the compositor does not offer
wl_subcompositor or never answers."
  (let* ((display (wc:connect))
         (globals '())
         (pools '())
         (buffers '()))
    (unwind-protect
         (progn
           (let ((registry (wc:wl-display.get-registry display)))
             (push (lambda (event &rest arguments)
                     (when (eq event :global)
                       (push arguments globals)))
                   (wc:proxy-hooks registry))
             (wc:roundtrip display)
             (let ((subcompositor (bind-interface registry globals
                                                  "wl_subcompositor" 1)))
               (multiple-value-bind (surface shell toplevel pool buffer compositor shm)
                   (make-window display registry globals request)
                 (declare (ignore shell toplevel))
                 (push pool pools)
                 (push buffer buffers)
                 (multiple-value-bind (child child-pool child-buffer subsurface)
                     (make-child display compositor shm subcompositor surface request)
                   (declare (ignore subsurface))
                   (push child-pool pools)
                   (push child-buffer buffers)
                   ;; The parent's commit is what a synchronized child was waiting
                   ;; for; in desynchronized mode it changes nothing.
                   (wc:wl-surface.commit surface)
                   (wc:flush display)
                   (await-frames display surface (demo-request-frames request))
                   (format t "subsurface-demo: ~Dx~D window, child at (~D, ~D) ~A, ~A~%"
                           (demo-request-width request) (demo-request-height request)
                           (demo-request-offset-x request)
                           (demo-request-offset-y request)
                           (string-downcase (symbol-name (demo-request-place request)))
                           (string-downcase (symbol-name (demo-request-mode request))))
                   (when (plusp (demo-request-hold request))
                     (let ((deadline (+ (get-internal-real-time)
                                        (* (demo-request-hold request)
                                           internal-time-units-per-second))))
                       (loop while (< (get-internal-real-time) deadline)
                             do (wc:dispatch display :timeout 0.05))
                       (wc:wl-surface.commit child)
                       (wc:wl-surface.commit surface)
                       (wc:flush display)
                       (format t "subsurface-demo: held, exiting~%")))
                   (ignore-errors (wc:wl-surface.destroy child)))))))
      (dolist (buffer buffers)
        (ignore-errors (wc:destroy-client-buffer buffer)))
      (dolist (pool pools)
        (ignore-errors (wc:destroy-client-pool pool)))
      (ignore-errors (wc:disconnect display)))
    t))

(defun script-arguments ()
  "The words after -- on the command line, which is where the shell wrapper puts them."
  (let ((arguments (uiop:command-line-arguments)))
    (or (cdr (member "--" arguments :test #'string=)) '())))

(defun main (&optional (arguments (script-arguments)))
  "The command line; returns an exit status.

--help prints the usage and returns success; a compositor that does not answer or
does not offer wl_subcompositor prints the reason and returns 1."
  (handler-case
      (let ((request (parse-arguments arguments)))
        (if (eq request :help)
            (progn
              (format t "usage: subsurface-demo [--parent-colour RRGGBB] [--child-colour RRGGBB]~%")
              (format t "~&                     [--offset X,Y] [--size WIDTHxHEIGHT]~%")
              (format t "~&                     [--place above|below] [--mode sync|desync]~%")
              (format t "~&                     [--frames N] [--hold SECONDS]~%")
              (format t "~&A window with a second surface inside it.~%")
              0)
            (progn (run-demo request) 0)))
    (error (condition)
      (format *error-output* "subsurface-demo: ~A~%" condition)
      1)))
