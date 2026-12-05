;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; xdg-output and fractional-scale, plus the protocol half of output hotplug.
;;;;
;;;; A headless compositor is the fixture: it advertises the output and both
;;;; managers, so the tests see the same events a client would.  The hotplug test
;;;; adds a second wl_output at runtime and withdraws it, which is the part of a
;;;; hotplug the protocol layer owns while the scene still renders one output.

(in-package #:cl-user)

(defpackage #:wayland.test.output-protocols
  (:use #:cl #:rove)
  (:local-nicknames (#:srv #:wayland.server)
                    (#:cf #:cf)
                    (#:wire #:wayland.wire)
                    (#:ffi #:wayland.ffi))
  (:import-from #:wayland.test.server
                #:run-server
                #:raw-connect
                #:send-message
                #:send-bind
                #:send-get-registry
                #:read-events
                #:error-reply
                #:server-object)
  (:documentation
   "Tests for xdg-output, fractional-scale and output announcement."))

(in-package #:wayland.test.output-protocols)

;;; ---------------------------------------------------------------------------
;;; Fixtures
;;; ---------------------------------------------------------------------------

(defvar *directory-counter* 0)

(defun make-test-directory ()
  "A private runtime directory for a compositor fixture."
  (let ((path (format nil "/tmp/cl-wayland-output-test-~D-~D/"
                      (get-universal-time) (incf *directory-counter*))))
    (ensure-directories-exist path)
    (ffi:chmod-path (string-right-trim "/" path) #o700)
    path))

(defmacro with-output-compositor ((compositor &key (width 800) (height 600)
                                                    (scale 1))
                                  &body body)
  "A headless compositor on a private socket, and a quiet server."
  (let ((directory (gensym "DIRECTORY")))
    `(let ((,directory (make-test-directory))
           (srv:*log-level* :warn))
       (unwind-protect
            (let ((,compositor (cf:make-headless-compositor
                                :width ,width :height ,height :scale ,scale
                                :display-name "output-test-0"
                                :runtime-dir ,directory)))
              (unwind-protect (locally ,@body)
                (srv:close-display (cf:compositor-display ,compositor))))
         (ignore-errors (uiop:delete-directory-tree (pathname ,directory)
                                                    :validate t))))))

(defun global-named (display interface)
  "The GLOBAL DISPLAY advertises for INTERFACE, or NIL."
  (find interface (srv:display-globals display)
        :key #'srv:global-interface :test #'string=))

(defun bind-outputs (display socket &key (output-version 4) (xdg-version 3)
                                       (fractional-version 1)
                                       (compositor-id 30) (shm-id 33)
                                       (output-id 34) (xdg-id 5)
                                       (fractional-id 6) (surface-id 31))
  "Bind wl_compositor, wl_shm, wl_output and both managers; return the events.

The events are the two wl_shm format events and the six wl_output events, in that
order, so a test can look at them or discard them before creating an object."
  (send-get-registry socket 2)
  (run-server display)
  (read-events socket)                          ; the global announcements
  (send-bind socket 2 (srv:global-name (global-named display "wl_compositor"))
             "wl_compositor" 1 compositor-id)
  (send-bind socket 2 (srv:global-name (global-named display "wl_shm"))
             "wl_shm" 1 shm-id)
  (send-bind socket 2 (srv:global-name (global-named display "wl_output"))
             "wl_output" output-version output-id)
  (send-bind socket 2 (srv:global-name (global-named display "zxdg_output_manager_v1"))
             "zxdg_output_manager_v1" xdg-version xdg-id)
  (send-bind socket 2
             (srv:global-name (global-named display "wp_fractional_scale_manager_v1"))
             "wp_fractional_scale_manager_v1" fractional-version fractional-id)
  (send-message socket compositor-id 0
                (lambda (buffer) (wire:put-new-id buffer surface-id)))
  (run-server display)
  (read-events socket))

(defun create-xdg-output (display socket &key (xdg-id 5) (output-id 34)
                                            (object-id 40))
  "zxdg_output_manager_v1.get_xdg_output: the new id comes before the output."
  (send-message socket xdg-id 1
                (lambda (buffer)
                  (wire:put-new-id buffer object-id)
                  (wire:put-object buffer output-id)))
  (run-server display))

(defun create-fractional-scale (display socket &key (manager-id 6)
                                                 (surface-id 31) (object-id 41))
  "wp_fractional_scale_manager_v1.get_fractional_scale."
  (send-message socket manager-id 1
                (lambda (buffer)
                  (wire:put-new-id buffer object-id)
                  (wire:put-object buffer surface-id)))
  (run-server display))

(defun messages-on (events object-id &optional opcode)
  "The messages in EVENTS that arrived on OBJECT-ID, optionally only OPCODE."
  (remove-if-not (lambda (event)
                   (and (= object-id (first event))
                        (or (null opcode) (= opcode (second event)))))
                 events))

(defun read-position (event)
  "An xdg_output.logical_position as (X Y)."
  (let ((reader (third event)))
    (list (wire:read-int reader) (wire:read-int reader))))

(defun read-size (event)
  "An xdg_output.logical_size as (WIDTH HEIGHT)."
  (let ((reader (third event)))
    (list (wire:read-int reader) (wire:read-int reader))))

(defun read-string-event (event)
  (wire:read-string (third event)))

;;; ---------------------------------------------------------------------------
;;; xdg-output
;;; ---------------------------------------------------------------------------

(deftest xdg-output-sends-logical-geometry-and-ends-with-wl-output-done
  (with-output-compositor (compositor)
    (let* ((display (cf:compositor-display compositor))
           (socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-outputs display socket)
             (create-xdg-output display socket)
             (let ((events (read-events socket)))
               (let ((position (first (messages-on events 40 0)))
                     (size (first (messages-on events 40 1)))
                     (name (first (messages-on events 40 3)))
                     (description (first (messages-on events 40 4))))
                 (ok (equal '(0 0) (read-position position)))
                 (ok (equal '(800 600) (read-size size)))
                 (ok (equal "HEADLESS-1" (read-string-event name)))
                 (ok (search "cl-compositor-framework"
                             (read-string-event description)))
                 (ok (messages-on events 34 2)
                     "a version-3 object ends with wl_output.done")
                 (ok (null (messages-on events 40 2))
                     "and does not send the deprecated xdg_output.done"))))
        (ffi:close-fd socket)))))

(deftest a-version-two-xdg-output-gets-its-own-done
  (with-output-compositor (compositor)
    (let* ((display (cf:compositor-display compositor))
           (socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-outputs display socket :xdg-version 2)
             (create-xdg-output display socket)
             (let ((events (read-events socket)))
               (ok (messages-on events 40 2)
                   "xdg_output.done is the version-2 terminator")))
        (ffi:close-fd socket)))))

(deftest a-resize-updates-the-logical-size
  (with-output-compositor (compositor)
    (let* ((display (cf:compositor-display compositor))
           (socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-outputs display socket)
             (create-xdg-output display socket)
             (read-events socket)              ; the initial properties
             (cf:resize-compositor compositor 512 384)
             (run-server display)
             (let* ((events (read-events socket))
                    (size (first (messages-on events 40 1))))
               (ok (equal '(512 384) (read-size size))
                   "xdg-output follows the output's layout size")
               (ok (messages-on events 34 2))
               (let ((reader (third (first (messages-on events 34 1)))))
                 (wire:read-uint reader)     ; the mode's flags word
                 (ok (equal (list (wire:read-uint reader)
                                  (wire:read-uint reader))
                            '(512 384))
                     "wl_output.mode carries the new hardware size"))))
        (ffi:close-fd socket)))))

(deftest destroying-the-xdg-manager-leaves-its-objects-working
  (with-output-compositor (compositor)
    (let* ((display (cf:compositor-display compositor))
           (socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-outputs display socket)
             (create-xdg-output display socket)
             (read-events socket)
             (send-message socket 5 0 nil)      ; manager.destroy
             (run-server display)
             (ok (null (server-object display 5)))
             (cf:resize-compositor compositor 500 400)
             (run-server display)
             (ok (messages-on (read-events socket) 40 1)
                 "the spec says existing objects are not affected"))
        (ffi:close-fd socket)))))

;;; ---------------------------------------------------------------------------
;;; Output announcement: the protocol half of hotplug
;;; ---------------------------------------------------------------------------

(deftest an-output-can-be-added-and-removed-while-a-client-is-connected
  (with-output-compositor (compositor)
    (let* ((display (cf:compositor-display compositor))
           (socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-outputs display socket)
             (let ((global (cf:add-output-global compositor
                                                 :name "SECOND-1"
                                                 :x 1280 :y 0
                                                 :width 800 :height 600)))
               (run-server display)
               (let ((announcement (first (read-events socket))))
                 (ok (= 0 (second announcement)) "wl_registry.global")
                 (ok (= (srv:global-name global)
                        (wire:read-uint (third announcement)))
                     "the announced global is the one just added"))
               (send-bind socket 2 (srv:global-name global)
                          "wl_output" 4 35)
               (run-server display)
               (read-events socket)          ; the second output's own events
               (create-xdg-output display socket :output-id 35 :object-id 42)
               (let ((events (read-events socket)))
                 (ok (equal '(1280 0) (read-position (first (messages-on events 42 0)))))
                 (ok (equal '(800 600) (read-size (first (messages-on events 42 1)))))
                 (ok (equal "SECOND-1"
                            (read-string-event (first (messages-on events 42 3))))))
               (cf:remove-output-global compositor global)
               (run-server display)
               (let ((removal (first (read-events socket))))
                 (ok (= 1 (second removal)) "wl_registry.global_remove")
                 (ok (= (srv:global-name global)
                        (wire:read-uint (third removal)))))
               (ok (server-object display 35)
                   "a client that already bound the output keeps its resource")))
        (ffi:close-fd socket)))))

;;; ---------------------------------------------------------------------------
;;; Fractional scale
;;; ---------------------------------------------------------------------------

(deftest fractional-scale-is-announced-in-120ths
  (with-output-compositor (compositor :scale 2)
    (let* ((display (cf:compositor-display compositor))
           (socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-outputs display socket)
             (create-fractional-scale display socket)
             (let ((event (first (messages-on (read-events socket) 41 0))))
               (ok event "preferred_scale arrived")
               (ok (= 240 (wire:read-uint (third event)))
                   "a scale-2 output is 240/120")))
        (ffi:close-fd socket)))))

(deftest a-second-fractional-scale-object-for-one-surface-is-refused
  (with-output-compositor (compositor)
    (let* ((display (cf:compositor-display compositor))
           (socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-outputs display socket)
             (create-fractional-scale display socket)
             (read-events socket)
             (create-fractional-scale display socket :object-id 42)
             (destructuring-bind (object-id code message)
                 (error-reply (read-events socket))
               (ok (= 6 object-id) "the error names the manager")
               (ok (= 0 code) "fractional_scale_exists")
               (ok (search "already has" message))))
        (ffi:close-fd socket)))))

(deftest the-compositor-can-re-announce-a-preferred-scale
  (with-output-compositor (compositor :scale 2)
    (let* ((display (cf:compositor-display compositor))
           (socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-outputs display socket)
             (create-fractional-scale display socket)
             (read-events socket)
             (srv:notify-fractional-scale-changed (server-object display 31))
             (run-server display)
             (let ((event (first (messages-on (read-events socket) 41 0))))
               (ok (= 240 (wire:read-uint (third event)))))
             (send-message socket 41 0 nil)     ; fractional_scale.destroy
             (run-server display)
             (srv:notify-fractional-scale-changed (server-object display 31))
             (run-server display)
             (ok (null (messages-on (read-events socket) 41 0))
                 "a destroyed object is not told anything"))
        (ffi:close-fd socket)))))

(deftest destroying-the-fractional-scale-manager-leaves-its-object-alive
  (with-output-compositor (compositor :scale 2)
    (let* ((display (cf:compositor-display compositor))
           (socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-outputs display socket)
             (create-fractional-scale display socket)
             (read-events socket)
             (send-message socket 6 0 nil)      ; manager.destroy
             (run-server display)
             (srv:notify-fractional-scale-changed (server-object display 31))
             (run-server display)
             (ok (messages-on (read-events socket) 41 0)))
        (ffi:close-fd socket)))))
