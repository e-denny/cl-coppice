;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; coppice's command line: start a session, run it, and stop it on the way out.
;;;;
;;;; The command line is the one interface that must work before there is a REPL to
;;;; attach to, so it stays small and hand-written.  Everything it sets has a
;;;; default that is right for a session started inside another compositor, and the
;;;; running image is the control surface after that.

(in-package #:cl-user)

(in-package #:coppice)

(defparameter +usage+
  "Usage: coppice [OPTIONS]

  --size WxH            output size in layout pixels (default 1280x800)
  --scale N             device pixels per layout pixel (default 1)
  --workspaces N        how many workspaces each output has (default 9)
  --display NAME        the name of our socket (default coppice-1)
  --runtime-dir DIR     where the socket goes (default XDG_RUNTIME_DIR)
  --help                this text

coppice starts a headless session and draws into memory.  Point clients at it with
WAYLAND_DISPLAY, for example:

  WAYLAND_DISPLAY=coppice-1 weston-terminal

Alt+Escape quits, Alt+j and Alt+k focus the next and previous window, and Alt with a
digit from 1 to 9 shows that workspace.  SIGINT, SIGTERM and SIGHUP stop the session
as Alt+Escape does.  The running image is the control surface: attach a REPL and call
(COPPICE:WORKSPACES), (COPPICE:SWITCH-WORKSPACE \"2\") and the rest.
")

(defun parse-size (text)
  "WIDTHxHEIGHT as two integers, or an error a person can act on.

TEXT is the argument as typed.  Both dimensions must be positive integers.  Returns
WIDTH and HEIGHT."
  (let ((x (position #\x text)))
    (unless x
      (error "~S is not a size; the form is WIDTHxHEIGHT, for example 1280x800" text))
    (let ((width (parse-integer text :end x :junk-allowed t))
          (height (parse-integer text :start (1+ x) :junk-allowed t)))
      (unless (and width height (plusp width) (plusp height))
        (error "~S is not a size; both dimensions must be positive integers" text))
      (values width height))))

(defun parse-arguments (arguments)
  "ARGUMENTS as keyword arguments to MAKE-COPPICE, or :HELP.

ARGUMENTS is the command-line tail as a list of strings.  Signals an error naming the
offending argument when an option is unknown or a value is missing.  Returns :HELP
when --help was given."
  (let ((options '())
        (help nil))
    (loop for rest on arguments
          for argument = (first rest)
          do (flet ((value ()
                      (or (second rest) (error "~A needs a value" argument)))
                    (skip ()
                      (setf rest (cdr rest))))
               (cond
                 ((string= argument "--size")
                  (multiple-value-bind (width height) (parse-size (value))
                    (setf options (list* :width width :height height options)))
                  (skip))
                 ((string= argument "--scale")
                  (let ((scale (parse-integer (value) :junk-allowed t)))
                    (unless (and scale (plusp scale))
                      (error "~A is not a scale; it must be a positive integer" (value)))
                    (setf options (list* :scale scale options)))
                  (skip))
                 ((string= argument "--workspaces")
                  (let ((count (parse-integer (value) :junk-allowed t)))
                    (unless (and count (plusp count))
                      (error "~A is not a workspace count; it must be a positive integer"
                             (value)))
                    (setf options (list* :workspace-count count options)))
                  (skip))
                 ((string= argument "--display")
                  (setf options (list* :display-name (value) options))
                  (skip))
                 ((string= argument "--runtime-dir")
                  (setf options (list* :runtime-dir (value) options))
                  (skip))
                 ((string= argument "--help") (setf help t))
                 (t (error "unknown option ~S" argument)))))
    (if help :help options)))

(defun install-stop-signals (compositor)
  "Stop COMPOSITOR cleanly on SIGINT, SIGTERM and SIGHUP, and return it.

The reactor's signal handler runs inside a cycle, so stopping there is safe: RUN
returns, the caller's UNWIND-PROTECT closes the display, and clients hear about it.
Signals are the way a session started from a script or a terminal ends when nobody is
there to press Alt+Escape."
  (reactor:add-signal-handler
   (srv:display-reactor (cf:compositor-display compositor))
   (list ffi:+sigint+ ffi:+sigterm+ ffi:+sighup+)
   :on-signal (lambda (message signal)
                (declare (ignore message))
                (srv:log-message :info "coppice: signal ~D, stopping" signal)
                (cf:stop-compositor compositor)))
  compositor)

(defun main (&optional (arguments (uiop:command-line-arguments)))
  "Run coppice from ARGUMENTS and return the exit code.

ARGUMENTS defaults to the process command line.  Returns 0 after a normal stop or after
--help, and 2 when the arguments or the session were refused."
  (handler-case
      (let ((options (parse-arguments arguments)))
        (if (eq options :help)
            (progn (write-string +usage+) (finish-output) 0)
            (let ((compositor (apply #'make-coppice options)))
              (install-stop-signals compositor)
              (format t "coppice: headless session on ~A, ~Dx~D, ~D workspace~:P~%"
                      (srv:display-socket-path (cf:compositor-display compositor))
                      (output-width (focused-output compositor))
                      (output-height (focused-output compositor))
                      (length (output-workspaces (focused-output compositor))))
              (finish-output)
              (unwind-protect
                   (progn (run compositor) 0)
                (stop compositor)
                (format t "coppice: stopped~%")
                (finish-output)))))
    (error (condition)
      (format *error-output* "coppice: ~A~%" condition)
      (write-string +usage+ *error-output*)
      2)))
