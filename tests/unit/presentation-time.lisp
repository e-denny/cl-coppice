;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; presentation-time: the clock announcement, feedback arming, the presented
;;;; timestamp, discard on supersession/unmap/destroy, and the compositor's
;;;; sync_output.
;;;;
;;;; The wire tests are raw connections in the style of tests/unit/idle-inhibit.lisp:
;;;; a presentation is triggered by calling the server's own SURFACE-PRESENTED, which
;;;; is the contract a compositor fulfils from its frame path.  The last test uses a
;;;; headless compositor, so the feedback is answered by a real render and names the
;;;; output the client bound.

(in-package #:cl-user)

(defpackage #:wayland.test.presentation-time
  (:use #:cl #:rove)
  (:local-nicknames (#:srv #:wayland.server)
                    (#:cf #:cf)
                    (#:wire #:wayland.wire)
                    (#:ffi #:wayland.ffi)
                    (#:rt #:wayland.reactor))
  (:import-from #:wayland.test.server
                #:with-display
                #:run-server
                #:raw-connect
                #:send-message
                #:send-bind
                #:send-get-registry
                #:read-events
                #:error-reply
                #:make-client-pool
                #:send-create-pool
                #:send-create-buffer
                #:attach-buffer
                #:server-object)
  (:documentation
   "Tests for presentation-time: feedback lifetime, timestamps and sync_output."))

(in-package #:wayland.test.presentation-time)

;;; ---------------------------------------------------------------------------
;;; Fixtures
;;; ---------------------------------------------------------------------------

(defvar *directory-counter* 0)

(defun make-test-directory ()
  "A private runtime directory for a compositor fixture."
  (let ((path (format nil "/tmp/cl-wayland-presentation-test-~D-~D/"
                      (get-universal-time) (incf *directory-counter*))))
    (ensure-directories-exist path)
    (ffi:chmod-path (string-right-trim "/" path) #o700)
    path))

(defmacro with-presentation-display ((display) &body body)
  "A display offering wl_shm (1), wl_compositor (2) and wp_presentation (3)."
  `(with-display (,display)
     (srv:add-global ,display
                     :interface "wl_shm"
                     :version 1
                     :resource-class 'srv:shm
                     :bind #'srv:send-shm-formats)
     (srv:add-global ,display
                     :interface "wl_compositor"
                     :version 1
                     :resource-class 'srv:compositor)
     (srv:add-presentation-global ,display)
     (locally ,@body)))

(defmacro with-presentation-compositor ((compositor) &body body)
  "A headless compositor on a private socket, and a quiet server."
  (let ((directory (gensym "DIRECTORY")))
    `(let ((,directory (make-test-directory))
           (srv:*log-level* :warn))
       (unwind-protect
            (let ((,compositor (cf:make-headless-compositor
                                :width 800 :height 600
                                :display-name "presentation-test-0"
                                :runtime-dir ,directory)))
              (unwind-protect (locally ,@body)
                (srv:close-display (cf:compositor-display ,compositor))))
         (ignore-errors (uiop:delete-directory-tree (pathname ,directory)
                                                    :validate t))))))

(defun bind-presentation (display socket &key (shm-id 33) (compositor-id 30)
                                           (presentation-id 5) (surface-id 31))
  "Bind the fixture's globals and make a surface; returns the events the binds sent.

The events are the two wl_shm formats and the presentation clock announcement, in
that order."
  (send-get-registry socket 2)
  (run-server display)
  (read-events socket)                          ; three global announcements
  (send-bind socket 2 1 "wl_shm" 1 shm-id)
  (send-bind socket 2 2 "wl_compositor" 1 compositor-id)
  (send-bind socket 2 3 "wp_presentation" 1 presentation-id)
  (send-message socket compositor-id 0
                (lambda (buffer) (wire:put-new-id buffer surface-id)))
  (run-server display)
  (read-events socket))

(defun request-feedback (display socket &key (presentation-id 5) (surface-id 31)
                                          (feedback-id 40))
  "wp_presentation.feedback (opcode 1): the surface first, then the new id."
  (send-message socket presentation-id 1
                (lambda (buffer)
                  (wire:put-object buffer surface-id)
                  (wire:put-new-id buffer feedback-id)))
  (run-server display))

(defun commit-surface (display socket &optional (surface-id 31))
  "wl_surface.commit (opcode 6)."
  (send-message socket surface-id 6 nil)
  (run-server display))

(defun detach-surface (socket &optional (surface-id 31))
  "Attach the null buffer, which unmaps the surface at the next commit."
  (send-message socket surface-id 1
                (lambda (buffer)
                  (wire:put-object buffer nil)
                  (wire:put-int buffer 0)
                  (wire:put-int buffer 0))))

(defun map-surface (display socket &key (shm-id 33) (surface-id 31)
                                      (pool-id 20) (buffer-id 21))
  "Give SURFACE an 8x4 ARGB8888 buffer and commit it, so it maps."
  (multiple-value-bind (fd size) (make-client-pool 8 4 #xFF00FF00)
    (unwind-protect
         (progn
           (send-create-pool socket pool-id fd size :shm-id shm-id)
           (run-server display)
           (send-create-buffer socket pool-id buffer-id 0 8 4 32
                               srv:+wl-shm-format-argb8888+)
           (run-server display))
      (ffi:close-fd fd)))
  (attach-buffer socket buffer-id surface-id)
  (commit-surface display socket surface-id))

(defun global-named (display interface)
  "The GLOBAL DISPLAY advertises for INTERFACE, or NIL."
  (find interface (srv:display-globals display)
        :key #'srv:global-interface :test #'string=))

(defun messages-on (events object-id &optional opcode)
  "The messages in EVENTS that arrived on OBJECT-ID, optionally only OPCODE."
  (remove-if-not (lambda (event)
                   (and (= object-id (first event))
                        (or (null opcode) (= opcode (second event)))))
                 events))

(defun presented-arguments (event)
  "EVENT's seven presented arguments as a list."
  (let ((reader (third event)))
    (loop repeat 7 collect (wire:read-uint reader))))

(defun present-surface (display)
  "Tell the server the frame holding surface 31 has been presented."
  (srv:surface-presented (server-object display 31))
  (run-server display))

;;; ---------------------------------------------------------------------------
;;; The global and the clock
;;; ---------------------------------------------------------------------------

(deftest the-presentation-global-announces-the-monotonic-clock
  (with-presentation-display (display)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (let ((events (bind-presentation display socket)))
             (let* ((global (global-named display "wp_presentation"))
                    (clock (messages-on events 5 0)))
               (ok global "the headless presentation global is advertised")
               (ok (= 3 (srv:global-version global))
                   "presentation-time is advertised at version 3")
               (ok (= 1 (length clock)) "clock_id arrives once at bind")
               (ok (= 1 (wire:read-uint (third (first clock))))
                   "CLOCK_MONOTONIC is 1")))
        (ffi:close-fd socket)))))

;;; ---------------------------------------------------------------------------
;;; Arming and presenting
;;; ---------------------------------------------------------------------------

(deftest a-feedback-is-armed-until-the-next-commit
  (with-presentation-display (display)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-presentation display socket)
             (request-feedback display socket)
             (let* ((surface (server-object display 31))
                    (feedback (server-object display 40)))
               (ok (typep feedback 'srv:wp-presentation-feedback))
               (ok (eq surface (srv:wp-presentation-feedback-surface feedback)))
               (ok (eq :armed (srv:wp-presentation-feedback-state feedback)))
               (ok (equal (list feedback)
                          (srv:surface-pending-presentation-feedbacks surface)))
               (ok (null (srv:surface-submitted-presentation-feedbacks surface))))
             (map-surface display socket)
             (let* ((surface (server-object display 31))
                    (feedback (server-object display 40)))
               (ok (eq :submitted (srv:wp-presentation-feedback-state feedback))
                   "the mapped commit submitted the feedback")
               (ok (null (srv:surface-pending-presentation-feedbacks surface)))
               (ok (equal (list feedback)
                          (srv:surface-submitted-presentation-feedbacks surface)))))
        (ffi:close-fd socket)))))

(deftest presented-carries-a-monotonic-timestamp-and-destroys-the-feedback
  (with-presentation-display (display)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-presentation display socket)
             (request-feedback display socket)
             (map-surface display socket)
             (present-surface display)
             (let* ((events (read-events socket))
                    (presented (messages-on events 40 1)))
               (ok (= 1 (length presented))
                   "a transport-only server has no output to synchronise")
               (destructuring-bind (id opcode reader) (first presented)
                 (ok (= 40 id) "the presented event names the feedback")
                 (ok (= 1 opcode) "wp_presentation_feedback.presented is opcode 1")
                 (let ((seconds (+ (ash (wire:read-uint reader) 32)
                                   (wire:read-uint reader)))
                       (nanoseconds (wire:read-uint reader)))
                   (ok (< nanoseconds 1000000000)
                       "tv_nsec is below one thousand million")
                   (ok (<= 0 (- (rt:monotonic-now) seconds) 5)
                       "the timestamp is on the clock the client was told about")
                   (ok (= 0 (wire:read-uint reader)) "refresh is unknown, hence 0")
                   (ok (= 0 (wire:read-uint reader)) "seq_hi is 0")
                   (ok (= 0 (wire:read-uint reader)) "seq_lo is 0")
                   (ok (= 0 (wire:read-uint reader))
                       "no vsync or hardware-timestamp claim is made"))))
             (ok (null (server-object display 40))
                 "presented is a destructor event")
             (let ((surface (server-object display 31)))
               (ok (null (srv:surface-submitted-presentation-feedbacks surface)))))
        (ffi:close-fd socket)))))

(deftest two-feedbacks-for-one-commit-receive-the-same-information
  (with-presentation-display (display)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-presentation display socket)
             (request-feedback display socket :feedback-id 40)
             (request-feedback display socket :feedback-id 41)
             (map-surface display socket)
             (present-surface display)
             (let* ((events (read-events socket))
                    (first-presented (first (messages-on events 40 1)))
                    (second-presented (first (messages-on events 41 1))))
               (ok first-presented)
               (ok second-presented)
               (ok (equal (presented-arguments first-presented)
                          (presented-arguments second-presented))
                   "both feedbacks for one submission carry the same seven values")))
        (ffi:close-fd socket)))))

(deftest a-newer-commit-discards-the-submission-it-supersedes
  (with-presentation-display (display)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-presentation display socket)
             (map-surface display socket)        ; mapped by a first frame
             (read-events socket)                ; the wl_buffer.release, if any
             (request-feedback display socket :feedback-id 40)
             (commit-surface display socket)     ; first submission
             (request-feedback display socket :feedback-id 41)
             (commit-surface display socket)     ; supersedes the first
             (let ((events (read-events socket)))
               (ok (messages-on events 40 2)
                   "the superseded feedback is answered with discarded")
               (ok (null (server-object display 40))))
             (present-surface display)
             (let ((events (read-events socket)))
               (ok (messages-on events 41 1)
                   "the newer submission is presented")
               (ok (null (messages-on events 40 1))
                   "the discarded submission is never presented")))
        (ffi:close-fd socket)))))

(deftest a-feedback-requested-after-a-commit-waits-for-the-next-one
  (with-presentation-display (display)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-presentation display socket)
             (map-surface display socket)
             (read-events socket)
             (request-feedback display socket)
             (let ((feedback (server-object display 40)))
               (ok (eq :armed (srv:wp-presentation-feedback-state feedback))
                   "the commit that already happened does not claim this feedback"))
             (commit-surface display socket)
             (ok (eq :submitted
                     (srv:wp-presentation-feedback-state
                      (server-object display 40)))))
        (ffi:close-fd socket)))))

;;; ---------------------------------------------------------------------------
;;; Discard
;;; ---------------------------------------------------------------------------

(deftest an-unmapping-commit-discards-the-feedback
  (with-presentation-display (display)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-presentation display socket)
             (map-surface display socket)
             (read-events socket)
             (request-feedback display socket)
             (detach-surface socket)
             (commit-surface display socket)
             (let ((events (read-events socket)))
               (ok (messages-on events 40 2)
                   "nothing will present a commit that unmapped the surface"))
             (ok (null (server-object display 40)))
             (ok (not (srv:surface-mapped-p (server-object display 31)))))
        (ffi:close-fd socket)))))

(deftest destroying-the-surface-discards-armed-and-submitted-feedback
  (with-presentation-display (display)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-presentation display socket)
             (map-surface display socket)
             (read-events socket)
             (request-feedback display socket :feedback-id 40)
             (commit-surface display socket)     ; 40 becomes submitted
             (request-feedback display socket :feedback-id 41) ; 41 stays armed
             (send-message socket 31 0 nil)      ; wl_surface.destroy
             (run-server display)
             (let ((events (read-events socket)))
               (ok (messages-on events 40 2) "the submitted feedback is discarded")
               (ok (messages-on events 41 2) "the armed feedback is discarded too"))
             (ok (null (server-object display 40)))
             (ok (null (server-object display 41))))
        (ffi:close-fd socket)))))

(deftest destroying-the-manager-leaves-feedback-working
  (with-presentation-display (display)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-presentation display socket)
             (request-feedback display socket)
             (send-message socket 5 0 nil)       ; wp_presentation.destroy
             (run-server display)
             (ok (null (server-object display 5)))
             (map-surface display socket)
             (present-surface display)
             (ok (messages-on (read-events socket) 40 1)
                 "the spec says existing feedback objects are not affected"))
        (ffi:close-fd socket)))))

(deftest feedback-needs-a-wl-surface
  (with-presentation-display (display)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-presentation display socket)
             (send-message socket 5 1
                           (lambda (buffer)
                             (wire:put-object buffer 5)
                             (wire:put-new-id buffer 40)))
             (run-server display)
             (destructuring-bind (object-id code message)
                 (error-reply (read-events socket))
               (ok (= 5 object-id) "the error names the presentation object")
               (ok (= 0 code) "wl_display.error.invalid_object")
               (ok (search "wl_surface" message)))
             (ok (null (srv:display-clients display)) "the client is disconnected"))
        (ffi:close-fd socket)))))

;;; ---------------------------------------------------------------------------
;;; A real frame, and the output it names
;;; ---------------------------------------------------------------------------

(deftest the-headless-compositor-names-its-output-before-presenting
  (with-presentation-compositor (compositor)
    (let* ((display (cf:compositor-display compositor))
           (socket (raw-connect display)))
      (unwind-protect
           (flet ((global (interface)
                    (global-named display interface)))
             (let ((compositor-global (global "wl_compositor"))
                   (shm-global (global "wl_shm"))
                   (presentation-global (global "wp_presentation"))
                   (output-global (global "wl_output")))
               (ok presentation-global "the compositor advertises presentation-time")
               (ok output-global)
               (send-get-registry socket 2)
               (run-server display)
               (read-events socket)
               (send-bind socket 2 (srv:global-name compositor-global)
                          "wl_compositor" 1 30)
               (send-bind socket 2 (srv:global-name shm-global) "wl_shm" 1 33)
               (send-bind socket 2 (srv:global-name presentation-global)
                          "wp_presentation" 3 5)
               (send-bind socket 2 (srv:global-name output-global)
                          "wl_output" 4 50)
               (send-message socket 30 0
                             (lambda (buffer) (wire:put-new-id buffer 31)))
               (run-server display)
               (read-events socket)            ; binds: formats, clock, output
               (request-feedback display socket)
               (map-surface display socket :shm-id 33 :surface-id 31)
               (cf:render-frame compositor)
               (let* ((events (read-events socket))
                      (sync (messages-on events 40 0))
                      (presented (messages-on events 40 1)))
                 (ok (= 1 (length sync))
                     "one sync_output for the one output the client bound")
                 (ok (= 50 (wire:read-uint (third (first sync))))
                     "sync_output names the bound wl_output instance")
                 (ok presented "the real frame answered the feedback")
                 (ok (null (server-object display 40))
                     "the feedback was consumed by its destructor event")))
             )
        (ffi:close-fd socket)))))
