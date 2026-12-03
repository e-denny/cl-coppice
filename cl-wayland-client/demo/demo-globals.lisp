;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; demo-globals: connect to the compositor named by the environment, print the
;;;; globals its registry advertises, and exit.
;;;;
;;;; The output is deliberately wayland-info's line format, one line per global,
;;;; so the two programs' output can be compared with diff:
;;;;
;;;;   interface: '<interface>', <pad>version: <version>, name: <name>
;;;;
;;;; <pad> is spaces that put "version:" in the same column for every interface
;;;; name of 42 characters or fewer, and the closing quote hugs the name.
;;;;
;;;; Nothing is bound: the program reads the registry, completes one sync
;;;; roundtrip and stops.  It never sends a request the compositor must react to
;;;; beyond that, and it never draws.

(in-package #:cl-user)

(defpackage #:wayland.client.demo
  (:use #:cl #:wayland.client)
  (:documentation
   "A demo client that connects to a compositor and prints its globals.")
  (:export #:run #:main))

(in-package #:wayland.client.demo)

(defun collect-globals (registry)
  "Install a hook on REGISTRY and return a function that yields the globals.

The hook is installed here, so it must be in place before the roundtrip: the
burst of global events the server sends in response to get_registry then lands
in the list.  A global_remove event deletes its entry again, which keeps the
list honest for a long-lived client.  Each entry is (NAME INTERFACE VERSION) as
the registry reported it.

The returned function sorts a copy of the list by NAME, lowest first, so a
caller can bind globals at any later point and still get a stable order."
  (let ((globals '()))
    (push (lambda (event &rest arguments)
            (ecase event
              (:global
               (destructuring-bind (name interface version) arguments
                 (push (list name interface version) globals)))
              (:global-remove
               (destructuring-bind (name) arguments
                 (setf globals (delete name globals :key #'first))))))
          (proxy-hooks registry))
    (lambda () (sort (copy-list globals) #'< :key #'first))))

(defun print-globals (globals stream)
  "Write one line per global to STREAM, in wayland-info's line format.

GLOBALS is a list of (NAME INTERFACE VERSION) entries, sorted by NAME first so
that the output is stable; STREAM is any character output stream.  Lining the
version column up, rather than the interface names, is what lets diff compare
this output with wayland-info's directly."
  (dolist (global (sort (copy-list globals) #'< :key #'first))
    (destructuring-bind (name interface version) global
      ;; The padding sits after "'," so the closing quote hugs the name, as
      ;; wayland-info prints it.  43 minus the name length keeps "version:" in
      ;; one column for every name of 42 characters or fewer; a longer name
      ;; keeps a single separating space.
      (format stream "interface: '~A',~Aversion: ~2D, name: ~2D~%"
              interface
              (make-string (max 1 (- 43 (length interface))) :initial-element #\Space)
              version name))))

(defun run (&key (stream *standard-output*) (error-stream *error-output*))
  "Print the live session's globals and return the process exit status.

STREAM receives one line per global and defaults to *STANDARD-OUTPUT*.
ERROR-STREAM receives the total count of globals and any error message, and
defaults to *ERROR-OUTPUT*.  The connection is opened with WITH-OPEN-DISPLAY,
which reads the socket name from the environment, and DISCONNECT runs on every
path, so the socket is closed whether or not the body signals.

Returns 0 when the globals were printed.  Returns 1, after reporting the
condition on ERROR-STREAM, for a DISPLAY-ERROR, any other CLIENT-ERROR, or a
WAYLAND.FFI:IO-ERROR; conditions outside those three classes propagate to the
caller."
  (handler-case
      (with-open-display (display)
        (let* ((registry (wl-display.get-registry display))
               (current (collect-globals registry)))
          (roundtrip display)
          (let ((globals (funcall current)))
            (print-globals globals stream)
            (format error-stream "~&~D global~:P~%" (length globals))
            0)))
    (display-error (condition)
      (format error-stream "~&demo-globals: ~A~%" condition)
      1)
    (client-error (condition)
      (format error-stream "~&demo-globals: ~A~%" condition)
      1)
    ;; A failing syscall signals WAYLAND.FFI:IO-ERROR, a plain ERROR rather than
    ;; a CLIENT-ERROR, so it needs a clause of its own.
    (wayland.ffi:io-error (condition)
      (format error-stream "~&demo-globals: ~A~%" condition)
      1)))

(defun main ()
  "Entry point for the built binary and for `sbcl --eval`.

Calls RUN with the default streams and exits the image with its status through
UIOP:QUIT, so it never returns normally."
  (uiop:quit (run)))
