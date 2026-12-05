;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A demonstration lock client: take the session with ext-session-lock and give it back.
;;;;
;;;; This is the consumer the session lock flow needs in order to be exercised end to
;;;; end: the compositor starts it when the session has been idle, it asks for the lock,
;;;; one lock surface per output is configured and covered, and it unlocks when it is
;;;; told to.  It is deliberately *not* a product lock screen -- it authenticates nobody,
;;;; draws one flat colour, and unlocks on any key press or after a fixed delay -- and it
;;;; says so, because a lock screen that lets anybody in is worse than no lock screen at
;;;; all.  A real one asks PAM for a password; that is a product decision of its own.
;;;;
;;;; Run it through scripts/lock-demo.sh, which sets up the Lisp image:
;;;;
;;;;   lock-demo.sh                          lock, then unlock on a key press
;;;;   lock-demo.sh --unlock-after 3         lock, then unlock after three seconds
;;;;   lock-demo.sh --colour 203040          fill the lock surface with that colour
;;;;
;;;; --unlock-after exists for a session with no input at all -- a headless check, a
;;;; nested session nobody is touching -- so that the unlock path can be tested without
;;;; a person at the keyboard.  A key press is the real answer and the default.

(asdf:load-system "cl-wayland-client")

(defpackage #:coppice-lock-demo
  (:use #:cl)
  (:local-nicknames (#:wc #:wayland.client)
                    (#:ffi #:wayland.ffi))
  (:export #:main
           #:run-demo))

(in-package #:coppice-lock-demo)

(defparameter +answer-timeout+ 5
  "How long to wait for a compositor's answers, in seconds.")

(defstruct demo-request
  "What one invocation asked for."
  (colour #xFF202020)
  (unlock-after nil))

(defun parse-colour (text)
  "Parse RRGGBB from TEXT as an opaque ARGB colour, or signal an error."
  (unless (and (= 6 (length text))
               (every (lambda (character) (digit-char-p character 16)) text))
    (error "~S is not a colour; the form is six hexadecimal digits, for example 203040"
           text))
  (logior #xFF000000 (parse-integer text :radix 16)))

(defun parse-arguments (arguments)
  "Turn the command line into a DEMO-REQUEST; signals an error on misuse."
  (let ((request (make-demo-request)))
    (loop while arguments
          do (let ((argument (pop arguments)))
               (cond
                 ((string= argument "--colour")
                  (let ((value (pop arguments)))
                    (unless value (error "--colour needs six hexadecimal digits"))
                    (setf (demo-request-colour request) (parse-colour value))))
                 ((string= argument "--unlock-after")
                  (let ((value (pop arguments)))
                    (unless value (error "--unlock-after needs a number of seconds"))
                    (let ((seconds (parse-integer value :junk-allowed t)))
                      (unless (and seconds (not (minusp seconds)))
                        (error "~S is not a number of seconds" value))
                      (setf (demo-request-unlock-after request) seconds))))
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

(defun wait-for (display predicate description &key deadline)
  "Dispatch DISPLAY until PREDICATE is true, or signal an error naming DESCRIPTION.

DEADLINE, when given, is an internal-time deadline: the wait ends there and the
description is reported, which is what a --unlock-after timer waits on."
  (let ((limit (+ (get-internal-real-time)
                  (* +answer-timeout+ internal-time-units-per-second))))
    (loop
      (when (funcall predicate) (return t))
      (when (or (and deadline (>= (get-internal-real-time) deadline))
                (>= (get-internal-real-time) limit))
        (error "the compositor did not answer ~A within ~D seconds"
               description +answer-timeout+))
      (wc:dispatch display :timeout 0.05))))

(defun cover-output (display lock compositor output shm colour)
  "Create OUTPUT's lock surface on LOCK, cover it with COLOUR and return its proxies.

Returns a plist of the wl_surface, the lock surface and the pool and buffer that
keep the pixels alive; the caller destroys them when it unlocks."
  (let ((surface (wc:wl-compositor.create-surface compositor))
        (configure nil)
        (lock-surface nil))
    (setf lock-surface (wc:ext-session-lock-v1.get-lock-surface
                        lock surface output))
    (push (lambda (event &rest arguments)
            (when (eq event :configure)
              (setf configure arguments)))
          (wc:proxy-hooks lock-surface))
    (wc:flush display)
    (wait-for display (lambda () configure) "the lock surface's configure")
    (destructuring-bind (serial width height) configure
      (let* ((stride (* 4 width))
             (pool (wc:make-client-pool shm (* stride height)))
             (buffer (wc:allocate-client-buffer pool
                                                :width width :height height
                                                :stride stride :format 0)))
        (wc:client-buffer-fill buffer colour)
        (wc:ext-session-lock-surface-v1.ack-configure lock-surface serial)
        (wc:wl-surface.attach surface buffer 0 0)
        (wc:wl-surface.damage surface 0 0 width height)
        (wc:wl-surface.commit surface)
        (wc:flush display)
        (list :surface surface :lock-surface lock-surface
              :pool pool :buffer buffer :width width :height height)))))

(defun run-demo (request)
  "Lock the session, cover every output, wait, and unlock; returns true.

REQUEST is a DEMO-REQUEST: the colour to fill with and an optional number of
seconds after which to unlock without a key press.  Signals an error when the
compositor refuses the lock or never answers."
  (let* ((display (wc:connect))
         (globals '())
         (lock nil)
         (answer nil)
         (locked-at nil)
         (key-pressed nil)
         (surfaces '())
         (pool nil)
         (buffer nil))
    (unwind-protect
         (progn
           (let ((registry (wc:wl-display.get-registry display)))
             (push (lambda (event &rest arguments)
                     (when (eq event :global)
                       (push arguments globals)))
                   (wc:proxy-hooks registry))
             (wc:roundtrip display)
             (let* ((compositor (bind-interface registry globals "wl_compositor" 1))
                    (shm (bind-interface registry globals "wl_shm" 1))
                    (output (bind-interface registry globals "wl_output" 1))
                    (seat (bind-interface registry globals "wl_seat" 1))
                    (manager (bind-interface registry globals
                                             "ext_session_lock_manager_v1" 1))
                    (keyboard (wc:wl-seat.get-keyboard seat)))
               (push (lambda (event &rest arguments)
                       (declare (ignore arguments))
                       (when (eq event :key)
                         (setf key-pressed t)))
                     (wc:proxy-hooks keyboard))
               (setf lock (wc:ext-session-lock-manager-v1.lock manager))
               (push (lambda (event &rest arguments)
                       (declare (ignore arguments))
                       (when (member event '(:locked :finished))
                         (setf answer event)))
                     (wc:proxy-hooks lock))
               (wc:flush display)
               (wait-for display (lambda () answer) "the lock's answer")
               (when (eq answer :finished)
                 (error "the compositor refused the lock"))
               (format t "lock-demo: lock requested~%")
               (setf locked-at (get-internal-real-time))
               (let ((covered (cover-output display lock compositor output shm
                                            (demo-request-colour request))))
                 (push (getf covered :lock-surface) surfaces)
                 (push (getf covered :surface) surfaces)
                 (format t "lock-demo: locked, ~Dx~D~%"
                         (getf covered :width) (getf covered :height))
                 ;; Keep the buffer and pool alive until the unlock: they are the
                 ;; pixels the lock surface is showing.
                 (setf pool (getf covered :pool)
                       buffer (getf covered :buffer))
                 (wc:flush display)
                 (let ((deadline (and (demo-request-unlock-after request)
                                      (+ locked-at
                                         (* (demo-request-unlock-after request)
                                            internal-time-units-per-second)))))
                   (loop
                     (when (or key-pressed
                               (and deadline (>= (get-internal-real-time) deadline)))
                       (return))
                     (wc:dispatch display :timeout 0.05)))
                 (when key-pressed
                   (format t "lock-demo: a key was pressed~%"))))))
      (ignore-errors
        (when lock
          (wc:ext-session-lock-v1.unlock-and-destroy lock)
          (wc:flush display)
          (format t "lock-demo: unlocked~%")))
      (dolist (surface surfaces)
        (ignore-errors
          (typecase surface
            (wc:session-lock-surface (wc:ext-session-lock-surface-v1.destroy surface))
            (t (wc:wl-surface.destroy surface)))))
      (ignore-errors
        (when buffer (wc:destroy-client-buffer buffer)))
      (ignore-errors
        (when pool (wc:destroy-client-pool pool)))
      (ignore-errors (wc:disconnect display)))
    t))

(defun script-arguments ()
  "The words after -- on the command line, which is where scripts/lock-demo.sh
puts this tool's own arguments: everything before them belongs to SBCL."
  (let ((arguments (uiop:command-line-arguments)))
    (or (cdr (member "--" arguments :test #'string=)) '())))

(defun main (&optional (arguments (script-arguments)))
  "The command line; returns an exit status.

--help prints the usage and returns success; a refused lock or an unanswered
request prints the reason and returns 1."
  (handler-case
      (let ((request (parse-arguments arguments)))
        (if (eq request :help)
            (progn
              (format t "usage: lock-demo [--colour RRGGBB] [--unlock-after SECONDS]~%")
              (format t "~&A demonstration lock client: it authenticates nobody.~%")
              0)
            (progn (run-demo request) 0)))
    (error (condition)
      (format *error-output* "lock-demo: ~A~%" condition)
      1)))
