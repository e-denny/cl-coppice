;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ext-session-lock: the protocol on the wire, and the framework's policy.
;;;;
;;;; The wire tests use a raw display and the server's own objects, in the style of
;;;; tests/unit/layer-shell.lisp: who may lock, what the two answers mean, the
;;;; configure/ack handshake, and every refusal the XML defines.  A display has no
;;;; compositor behind it, so the accepting cases install a policy object whose only
;;;; purpose is to say yes; the refusing cases leave the default in place.
;;;;
;;;; The policy tests use a headless compositor and two real connections: a window
;;;; client and a lock client.  What they check is what the protocol cannot say --
;;;; that locking hides the window, that the lock surface is drawn above everything
;;;; at the output's origin, that the lock client has the keyboard, and that
;;;; unlocking gives the session back.

(in-package #:cl-user)

(defpackage #:wayland.test.session-lock
  (:use #:cl #:rove)
  (:local-nicknames (#:srv #:wayland.server)
                    (#:cf #:cf)
                    (#:wc #:wayland.client)
                    (#:scene #:cf.scene)
                    (#:wire #:wayland.wire)
                    (#:ffi #:wayland.ffi))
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
   "Tests for ext-session-lock: the state machine, its refusals and its policy."))

(in-package #:wayland.test.session-lock)

;;; ---------------------------------------------------------------------------
;;; Raw-wire fixtures
;;; ---------------------------------------------------------------------------

(defclass accepting-lock-policy ()
  ()
  (:documentation
   "A compositor stand-in that accepts every lock.

It exists so the wire tests can reach the locked path without a renderer: the
server asks the display's compositor for its decision, and this object's method
answers yes."))

(defmethod srv:session-lock-requested ((policy accepting-lock-policy) lock)
  "Accept LOCK; no frame is drawn because a bare display has no output pixels."
  (declare (ignore policy lock))
  t)

(defmacro with-lock-display ((display &key accept) &body body)
  "A display offering wl_shm (1), wl_compositor (2), wl_output (3) and the lock (4)."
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
     (srv:add-global ,display
                     :interface "wl_output"
                     :version 4
                     :resource-class 'srv:output
                     :bind (lambda (resource)
                             (setf (srv:output-logical-width resource) 640
                                   (srv:output-logical-height resource) 480)))
     (srv:add-session-lock-manager-global ,display)
     (when ,accept
       (setf (srv:display-compositor ,display)
             (make-instance 'accepting-lock-policy)))
     (locally ,@body)))

(defun bind-lock (display socket)
  "get_registry, then bind wl_shm, wl_compositor, wl_output and the lock manager.

Ids: shm 33, compositor 30, output 34, manager 5, and one wl_surface at 31."
  (send-get-registry socket 2)
  (run-server display)
  (read-events socket)                          ; four global announcements
  (send-bind socket 2 1 "wl_shm" 1 33)
  (send-bind socket 2 2 "wl_compositor" 1 30)
  (send-bind socket 2 3 "wl_output" 4 34)
  (send-bind socket 2 4 "ext_session_lock_manager_v1" 1 5)
  (send-message socket 30 0
                (lambda (buffer) (wire:put-new-id buffer 31)))
  (run-server display)
  (read-events socket)                          ; formats and output events
  socket)

(defun create-raw-surface (display socket &key (surface-id 35))
  "An extra wl_surface on the fixture's compositor."
  (send-message socket 30 0
                (lambda (buffer) (wire:put-new-id buffer surface-id)))
  (run-server display)
  nil)

(defun send-lock (display socket &key (manager-id 5) (lock-id 6))
  "ext_session_lock_manager_v1.lock (opcode 1)."
  (send-message socket manager-id 1
                (lambda (buffer) (wire:put-new-id buffer lock-id)))
  (run-server display))

(defun read-lock-answer (socket &key (lock-id 6))
  "Read events until LOCK-ID answers; returns :LOCKED or :FINISHED."
  (let ((event (find-if (lambda (event) (= lock-id (first event)))
                        (read-events socket))))
    (ok event "the lock was answered with locked or finished")
    (case (second event)
      (0 :locked)
      (1 :finished)
      (t (error "unknown ext_session_lock_v1 event opcode ~D" (second event))))))

(defun get-lock-surface (display socket &key (lock-id 6) (surface-id 31)
                                             (lock-surface-id 32) (output-id 34))
  "ext_session_lock_v1.get_lock_surface (opcode 1)."
  (send-message socket lock-id 1
                (lambda (buffer)
                  (wire:put-new-id buffer lock-surface-id)
                  (wire:put-object buffer surface-id)
                  (wire:put-object buffer output-id)))
  (run-server display))

(defun read-lock-surface-configure (socket &key (lock-surface-id 32))
  "One ext_session_lock_surface_v1.configure, as (values SERIAL WIDTH HEIGHT)."
  (let ((event (find-if (lambda (event) (= lock-surface-id (first event)))
                        (read-events socket))))
    (ok event "the lock surface was configured")
    (let ((reader (third event)))
      (ok (= 0 (second event))
          "ext_session_lock_surface_v1.configure is opcode 0")
      (values (wire:read-uint reader)
              (wire:read-uint reader)
              (wire:read-uint reader)))))

(defun ack-lock-configure (display socket serial &key (lock-surface-id 32))
  "ext_session_lock_surface_v1.ack_configure (opcode 1)."
  (send-message socket lock-surface-id 1
                (lambda (buffer) (wire:put-uint buffer serial)))
  (run-server display))

(defun commit-surface (display socket &key (surface-id 31))
  "wl_surface.commit."
  (send-message socket surface-id 6 nil)
  (run-server display))

(defun destroy-lock (display socket &key (lock-id 6))
  "ext_session_lock_v1.destroy (opcode 0)."
  (send-message socket lock-id 0 nil)
  (run-server display))

(defun unlock-lock (display socket &key (lock-id 6))
  "ext_session_lock_v1.unlock_and_destroy (opcode 2)."
  (send-message socket lock-id 2 nil)
  (run-server display))

(defun destroy-lock-surface (display socket &key (lock-surface-id 32))
  "ext_session_lock_surface_v1.destroy (opcode 0)."
  (send-message socket lock-surface-id 0 nil)
  (run-server display))

(defun make-test-buffer (display socket &key (shm-id 33) (pool-id 20)
                                          (buffer-id 21) (width 8) (height 4))
  "A real WIDTH x HEIGHT ARGB8888 buffer on the fixture's wl_shm."
  (multiple-value-bind (fd size) (make-client-pool width height #xFF00FF00)
    (unwind-protect
         (progn
           (send-create-pool socket pool-id fd size :shm-id shm-id)
           (run-server display)
           (send-create-buffer socket pool-id buffer-id 0 width height
                               (* 4 width) srv:+wl-shm-format-argb8888+)
           (run-server display))
      (ffi:close-fd fd))))

(defun expect-error (socket &key object-id code)
  "Read one wl_display.error and check its object and code.

Returns the message string."
  (destructuring-bind (error-object error-code message)
      (error-reply (read-events socket))
    (ok (= object-id error-object)
        (format nil "the error names object ~D" object-id))
    (ok (= code error-code)
        (format nil "the error code is ~D" code))
    message))

;;; ---------------------------------------------------------------------------
;;; The protocol
;;; ---------------------------------------------------------------------------

(deftest the-lock-manager-is-advertised
  (with-lock-display (display)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (send-get-registry socket 2)
             (run-server display)
             (let ((global
                     (find-if (lambda (event)
                                (and (= 0 (second event))
                                     (let ((reader (third event)))
                                       (wire:read-uint reader)
                                       (equal "ext_session_lock_manager_v1"
                                              (wire:read-string reader)))))
                              (read-events socket))))
               (ok global "the lock manager is offered")))
        (ffi:close-fd socket)))))

(deftest a-refused-lock-answers-finished
  (with-lock-display (display)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-lock display socket)
             (send-lock display socket)
             (ok (eq :finished (read-lock-answer socket))
                 "a display with no policy refuses")
             (let ((lock (server-object display 6)))
               (ok (srv:ext-session-lock-v1-finished-p lock))
               (ok (not (srv:ext-session-lock-v1-locked-p lock)))
               (ok (null (srv:display-session-lock display))
                   "a refused lock is not the lock in force")))
        (ffi:close-fd socket)))))

(deftest an-accepted-lock-answers-locked
  (with-lock-display (display :accept t)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-lock display socket)
             (send-lock display socket)
             (ok (eq :locked (read-lock-answer socket)))
             (let ((lock (server-object display 6)))
               (ok (srv:ext-session-lock-v1-locked-p lock))
               (ok (not (srv:ext-session-lock-v1-finished-p lock)))
               (ok (eq lock (srv:display-session-lock display))
                   "the accepted lock is the lock in force")))
        (ffi:close-fd socket)))))

(deftest a-second-lock-is-refused-while-one-is-in-force
  (with-lock-display (display :accept t)
    (let ((first (raw-connect display))
          (second (raw-connect display)))
      (unwind-protect
           (progn
             (bind-lock display first)
             (send-lock display first)
             (ok (eq :locked (read-lock-answer first :lock-id 6)))
             (bind-lock display second)
             (send-lock display second :lock-id 7)
             (ok (eq :finished (read-lock-answer second :lock-id 7))
                 "one lock at a time is the policy")
             (ok (eq (server-object display 6)
                     (srv:display-session-lock display))
                 "the first client keeps the session"))
        (ffi:close-fd first)
        (ffi:close-fd second)))))

(deftest a-lock-surface-is-configured-with-the-outputs-size
  (with-lock-display (display :accept t)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-lock display socket)
             (send-lock display socket)
             (ok (eq :locked (read-lock-answer socket)))
             (get-lock-surface display socket)
             (multiple-value-bind (serial width height)
                 (read-lock-surface-configure socket)
               (ok (= 640 width) "the configure asks for the output's width")
               (ok (= 480 height) "and its height")
               (let* ((lock-surface (server-object display 32))
                      (surface (server-object display 31))
                      (lock (server-object display 6)))
                 (ok (eq surface (srv:ext-session-lock-surface-v1-surface
                                  lock-surface)))
                 (ok (eq lock-surface (srv:surface-shell-surface surface))
                     "the wl_surface's role is the lock surface")
                 (ok (eq lock (srv:ext-session-lock-surface-v1-lock lock-surface)))
                 (ok (member lock-surface (srv:ext-session-lock-v1-surfaces lock)))
                 (ok (= 1 (srv:ext-session-lock-surface-v1-configure-count
                           lock-surface)))
                 (ok (equal (list serial)
                            (srv:ext-session-lock-surface-v1-pending-serials
                             lock-surface))
                     "the serial is kept for the ack to name"))))
        (ffi:close-fd socket)))))

(deftest a-commit-before-the-first-ack-is-refused
  (with-lock-display (display :accept t)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-lock display socket)
             (send-lock display socket)
             (ok (eq :locked (read-lock-answer socket)))
             (make-test-buffer display socket)
             (get-lock-surface display socket)
             (read-lock-surface-configure socket)
             (attach-buffer socket 21 31)
             (commit-surface display socket)
             (let ((message (expect-error socket :object-id 32 :code 0)))
               (ok (search "acknowledged" message)
                   "commit_before_first_ack"))
             (ok (null (srv:display-clients display)) "the client is disconnected"))
        (ffi:close-fd socket)))))

(deftest a-null-buffer-commit-is-refused
  (with-lock-display (display :accept t)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-lock display socket)
             (send-lock display socket)
             (ok (eq :locked (read-lock-answer socket)))
             (get-lock-surface display socket)
             (multiple-value-bind (serial width height)
                 (read-lock-surface-configure socket)
               (declare (ignore width height))
               (ack-lock-configure display socket serial))
             (commit-surface display socket)
             (let ((message (expect-error socket :object-id 32 :code 1)))
               (ok (search "null buffer" message) "null_buffer"))
             (ok (null (srv:display-clients display))))
        (ffi:close-fd socket)))))

(deftest a-buffer-of-the-wrong-size-is-refused
  (with-lock-display (display :accept t)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-lock display socket)
             (send-lock display socket)
             (ok (eq :locked (read-lock-answer socket)))
             (make-test-buffer display socket :width 8 :height 4)
             (get-lock-surface display socket)
             (multiple-value-bind (serial width height)
                 (read-lock-surface-configure socket)
               (declare (ignore width height))
               (ack-lock-configure display socket serial))
             (attach-buffer socket 21 31)
             (commit-surface display socket)
             (let ((message (expect-error socket :object-id 32 :code 2)))
               (ok (search "does not match" message) "dimensions_mismatch"))
             (ok (null (srv:display-clients display))))
        (ffi:close-fd socket)))))

(deftest a-buffer-of-the-acked-size-maps-the-lock-surface
  (with-lock-display (display :accept t)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-lock display socket)
             (send-lock display socket)
             (ok (eq :locked (read-lock-answer socket)))
             (make-test-buffer display socket :width 640 :height 480)
             (get-lock-surface display socket)
             (multiple-value-bind (serial width height)
                 (read-lock-surface-configure socket)
               (ack-lock-configure display socket serial)
               (ok (= width (srv:ext-session-lock-surface-v1-acked-width
                             (server-object display 32))))
               (ok (= height (srv:ext-session-lock-surface-v1-acked-height
                              (server-object display 32)))))
             (attach-buffer socket 21 31)
             (commit-surface display socket)
             (let* ((lock-surface (server-object display 32))
                    (surface (server-object display 31)))
               (ok (srv:surface-mapped-p surface) "the surface is mapped")
               (ok (srv:ext-session-lock-surface-v1-mapped-p lock-surface))
               (ok (srv:ext-session-lock-surface-v1-acknowledged-p lock-surface))))
        (ffi:close-fd socket)))))

(deftest a-second-lock-surface-for-the-same-output-is-refused
  (with-lock-display (display :accept t)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-lock display socket)
             (send-lock display socket)
             (ok (eq :locked (read-lock-answer socket)))
             (get-lock-surface display socket)
             (read-lock-surface-configure socket)
             (create-raw-surface display socket :surface-id 35)
             (get-lock-surface display socket :surface-id 35 :lock-surface-id 36)
             (let ((message (expect-error socket :object-id 6 :code 3)))
               (ok (search "already has a lock surface" message)
                   "duplicate_output"))
             (ok (null (srv:display-clients display))))
        (ffi:close-fd socket)))))

(deftest a-surface-that-already-has-a-role-is-refused
  (with-lock-display (display :accept t)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-lock display socket)
             (send-lock display socket)
             (ok (eq :locked (read-lock-answer socket)))
             (get-lock-surface display socket)
             (read-lock-surface-configure socket)
             (get-lock-surface display socket :lock-surface-id 36)
             (let ((message (expect-error socket :object-id 6 :code 2)))
               (ok (search "already has a role" message) "role"))
             (ok (null (srv:display-clients display))))
        (ffi:close-fd socket)))))

(deftest a-committed-surface-cannot-become-a-lock-surface
  (with-lock-display (display :accept t)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-lock display socket)
             (send-lock display socket)
             (ok (eq :locked (read-lock-answer socket)))
             (create-raw-surface display socket :surface-id 35)
             (commit-surface display socket :surface-id 35)
             (get-lock-surface display socket :surface-id 35 :lock-surface-id 36)
             (let ((message (expect-error socket :object-id 6 :code 4)))
               (ok (search "committed" message) "already_constructed"))
             (ok (null (srv:display-clients display))))
        (ffi:close-fd socket)))))

(deftest an-ack-for-a-serial-that-was-never-sent-is-refused
  (with-lock-display (display :accept t)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-lock display socket)
             (send-lock display socket)
             (ok (eq :locked (read-lock-answer socket)))
             (get-lock-surface display socket)
             (read-lock-surface-configure socket)
             (ack-lock-configure display socket 4242)
             (let ((message (expect-error socket :object-id 32 :code 3)))
               (ok (search "never sent" message) "invalid_serial"))
             (ok (null (srv:display-clients display))))
        (ffi:close-fd socket)))))

(deftest destroy-while-locked-is-refused
  (with-lock-display (display :accept t)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-lock display socket)
             (send-lock display socket)
             (ok (eq :locked (read-lock-answer socket)))
             (destroy-lock display socket)
             (let ((message (expect-error socket :object-id 6 :code 0)))
               (ok (search "unlock_and_destroy" message) "invalid_destroy"))
             (ok (null (srv:display-clients display))))
        (ffi:close-fd socket)))))

(deftest unlock-before-locked-is-refused
  (with-lock-display (display)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-lock display socket)
             (send-lock display socket)
             (ok (eq :finished (read-lock-answer socket)))
             (unlock-lock display socket)
             (let ((message (expect-error socket :object-id 6 :code 1)))
               (ok (search "never reported as locked" message) "invalid_unlock"))
             (ok (null (srv:display-clients display))))
        (ffi:close-fd socket)))))

(deftest unlocking-ends-the-lock
  (with-lock-display (display :accept t)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-lock display socket)
             (send-lock display socket)
             (ok (eq :locked (read-lock-answer socket)))
             (unlock-lock display socket)
             (ok (null (srv:display-session-lock display))
                 "the display has no lock in force")
             (let ((client (first (srv:display-clients display))))
               (ok (null (wayland.object:object-table-ref
                          (srv:client-objects client) 6))
                   "the lock id is gone")))
        (ffi:close-fd socket)))))

(deftest a-destroyed-lock-surface-leaves-the-wl-surface-roleless
  (with-lock-display (display :accept t)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-lock display socket)
             (send-lock display socket)
             (ok (eq :locked (read-lock-answer socket)))
             (make-test-buffer display socket :width 640 :height 480)
             (get-lock-surface display socket)
             (multiple-value-bind (serial width height)
                 (read-lock-surface-configure socket)
               (declare (ignore width height))
               (ack-lock-configure display socket serial))
             (attach-buffer socket 21 31)
             (commit-surface display socket)
             (destroy-lock-surface display socket)
             (let ((surface (server-object display 31)))
               (ok (null (srv:surface-shell-surface surface))
                   "the wl_surface has no role again")
               (ok (not (srv:surface-mapped-p surface))))
             (let ((client (first (srv:display-clients display))))
               (ok (null (wayland.object:object-table-ref
                          (srv:client-objects client) 32))
                   "the lock surface's id is gone")))
        (ffi:close-fd socket)))))

;;; ---------------------------------------------------------------------------
;;; The framework's policy
;;; ---------------------------------------------------------------------------

(defvar *directory-counter* 0)
(defvar *display* nil "The compositor's display, during a test.")
(defvar *compositor* nil "The compositor, during a framework test.")
(defvar *clients* '() "Every connected test client, for the pump.")
(defvar *globals* nil "Registry proxy -> the globals it announced.")

(defun make-test-directory ()
  "A private runtime directory for a compositor fixture."
  (let ((path (format nil "/tmp/cl-wayland-lock-test-~D-~D/"
                      (get-universal-time) (incf *directory-counter*))))
    (ensure-directories-exist path)
    (ffi:chmod-path (string-right-trim "/" path) #o700)
    path))

(defmacro with-lock-compositor ((compositor &key (width 160) (height 120)) &body body)
  "A headless compositor on a private socket, and a quiet server."
  (let ((directory (gensym "DIRECTORY")))
    `(let ((,directory (make-test-directory))
           (srv:*log-level* :warn)
           (*clients* '())
           (*globals* (make-hash-table :test #'eq)))
       (unwind-protect
            (let ((,compositor (cf:make-headless-compositor
                                :width ,width :height ,height
                                :background #xFF202020
                                :display-name "lock-test-0"
                                :runtime-dir ,directory)))
              (setf (cf:compositor-cursor-visible-p ,compositor) nil)
              (let ((*compositor* ,compositor)
                    (*display* (cf:compositor-display ,compositor)))
                (unwind-protect (locally ,@body)
                  (dolist (client *clients*)
                    (ignore-errors (wc:disconnect client)))
                  (srv:close-display *display*))))
         (ignore-errors (uiop:delete-directory-tree (pathname ,directory)
                                                    :validate t))))))

(defun pump ()
  "One server cycle and one client cycle, flushing what the clients queued."
  (dolist (client *clients*)
    (ignore-errors (wc:flush client)))
  (srv:run-once *display* :timeout 0)
  (dolist (client *clients*)
    (ignore-errors (wc:dispatch client :timeout 0))))

(defun pump-until (predicate &key (seconds 5))
  "Pump until PREDICATE is true; true when it became true in time."
  (let ((deadline (+ (get-internal-real-time)
                     (* seconds internal-time-units-per-second))))
    (loop
      (when (funcall predicate) (return t))
      (when (> (get-internal-real-time) deadline) (return nil))
      (pump)
      (sleep 0.001))))

(defun connect-client ()
  "A client on the fixture's socket, registered for the pump."
  (let ((client (wc:connect :path (srv:display-socket-path *display*))))
    (push client *clients*)
    client))

(defun settle (client)
  "A roundtrip the pump drives, because the server is our job here."
  (let ((callback (wc:wl-display.sync client))
        (done nil))
    (push (lambda (event &rest arguments)
            (declare (ignore arguments))
            (when (eq event :done)
              (setf done t)))
          (wc:proxy-hooks callback))
    (wc:flush client)
    (ok (pump-until (lambda () done)) "the roundtrip completed")
    t))

(defun make-registry (client)
  "CLIENT's registry, with a hook collecting the globals it announces."
  (let ((registry (wc:wl-display.get-registry client)))
    (setf (gethash registry *globals*) '())
    (push (lambda (event &rest arguments)
            (when (eq event :global)
              (push arguments (gethash registry *globals*))))
          (wc:proxy-hooks registry))
    registry))

(defun announced-global (registry interface)
  "The (NAME INTERFACE VERSION) entry REGISTRY announced for INTERFACE, or NIL."
  (find interface (gethash registry *globals*) :key #'second :test #'string=))

(defun bind-global (client registry interface version)
  "Bind INTERFACE at VERSION from CLIENT's registry, waiting until it is offered."
  (declare (ignore client))
  (ok (pump-until (lambda () (announced-global registry interface)))
      (format nil "~A was announced" interface))
  (let ((global (announced-global registry interface)))
    (unless global
      (error "the compositor does not offer ~A" interface))
    (wc:wl-registry.bind registry (first global) interface
                         (min version (third global)))))

(defun make-window (client title &key (width 40) (height 30))
  "Create, configure and map an xdg toplevel on CLIENT.

Returns a plist with the client's proxies and the server's own wl_surface for the
window, which is what a visibility or focus assertion compares against."
  (let* ((registry (make-registry client))
         (compositor (bind-global client registry "wl_compositor" 1))
         (shm (bind-global client registry "wl_shm" 1))
         (wm-base (bind-global client registry "xdg_wm_base" 1))
         (surface (wc:wl-compositor.create-surface compositor))
         (shell (wc:xdg-wm-base.get-xdg-surface wm-base surface))
         (toplevel (wc:xdg-surface.get-toplevel shell))
         (configure nil))
    (push (lambda (event &rest arguments)
            (when (eq event :configure)
              (setf configure arguments)))
          (wc:proxy-hooks shell))
    (wc:xdg-toplevel.set-title toplevel title)
    (wc:wl-surface.commit surface)
    (wc:flush client)
    (ok (pump-until (lambda () configure)) "the first configure arrived")
    (let* ((stride (* 4 width))
           (pool (wc:make-client-pool shm (* stride height)))
           (buffer (wc:allocate-client-buffer pool
                                              :width width :height height
                                              :stride stride :format 0)))
      (wc:client-buffer-fill buffer #xFFFFFFFF)
      (wc:xdg-surface.ack-configure shell (first configure))
      (wc:wl-surface.attach surface buffer 0 0)
      (wc:wl-surface.damage surface 0 0 width height)
      (wc:wl-surface.commit surface)
      (wc:flush client)
      (ok (pump-until
           (lambda ()
             (find-if (lambda (candidate)
                        (let* ((candidate-shell (srv:surface-shell-surface candidate))
                               (role (and candidate-shell
                                          (srv:xdg-surface-role candidate-shell))))
                          (and (typep role 'srv:xdg-toplevel)
                               (equal title (srv:xdg-toplevel-title role)))))
                      (cf:compositor-surfaces *compositor*))))
          "the window mapped")
      (let ((server (find-if
                     (lambda (candidate)
                       (let* ((candidate-shell (srv:surface-shell-surface candidate))
                              (role (and candidate-shell
                                         (srv:xdg-surface-role candidate-shell))))
                         (and (typep role 'srv:xdg-toplevel)
                              (equal title (srv:xdg-toplevel-title role)))))
                     (cf:compositor-surfaces *compositor*))))
        (list :surface surface :shell shell :toplevel toplevel :pool pool :server server)))))

(defun lock-manager-client ()
  "A client that binds the lock manager, a seat and the globals a lock surface needs.

Returns a plist: the client, its wl_compositor, wl_shm, wl_output, wl_seat and manager,
plus :KEY-EVENTS and :BUTTON-EVENTS, two functions returning what the seat has delivered.
The output is the compositor's own, which is the one a lock surface covers.  The seat is
bound so that a test can ask whether a key or a click reached the lock client rather than
the compositor or a hidden window."
  (let* ((client (connect-client))
         (registry (make-registry client))
         (compositor (bind-global client registry "wl_compositor" 1))
         (shm (bind-global client registry "wl_shm" 1))
         (output (bind-global client registry "wl_output" 4))
         (seat (bind-global client registry "wl_seat" 1))
         (manager (bind-global client registry "ext_session_lock_manager_v1" 1))
         (keyboard (wc:wl-seat.get-keyboard seat))
         (pointer (wc:wl-seat.get-pointer seat))
         (keys nil)
         (buttons nil))
    (push (lambda (event &rest arguments)
            (when (eq event :key)
              (push arguments keys)))
          (wc:proxy-hooks keyboard))
    (push (lambda (event &rest arguments)
            (when (eq event :button)
              (push arguments buttons)))
          (wc:proxy-hooks pointer))
    (wc:flush client)
    (list :client client :compositor compositor :shm shm :output output
          :seat seat :manager manager :keyboard keyboard :pointer pointer
          :key-events (lambda () (copy-list keys))
          :button-events (lambda () (copy-list buttons)))))

(defun request-lock (lock-client)
  "Ask LOCK-CLIENT for the session and wait for :locked or :finished.

Returns (values LOCK-PROXY ANSWER)."
  (let* ((client (getf lock-client :client))
         (lock (wc:ext-session-lock-manager-v1.lock
                (getf lock-client :manager)))
         (answer nil))
    (push (lambda (event &rest arguments)
            (declare (ignore arguments))
            (when (member event '(:locked :finished))
              (setf answer event)))
          (wc:proxy-hooks lock))
    (wc:flush client)
    (ok (pump-until (lambda () answer)) "the lock was answered")
    (values lock answer)))

(defun make-lock-surface (lock-client lock)
  "Create a wl_surface, make it LOCK's lock surface, and wait for the configure.

Returns a plist: the proxies, the configure the client saw, and the server's own
lock surface and wl_surface.  Nothing is committed yet, so the caller decides
whether to ack and attach."
  (let* ((client (getf lock-client :client))
         (surface (wc:wl-compositor.create-surface
                   (getf lock-client :compositor)))
         (configure nil)
         (lock-surface (wc:ext-session-lock-v1.get-lock-surface
                        lock surface (getf lock-client :output))))
    (push (lambda (event &rest arguments)
            (when (eq event :configure)
              (setf configure arguments)))
          (wc:proxy-hooks lock-surface))
    (wc:flush client)
    (ok (pump-until (lambda () configure)) "the lock surface was configured")
    (let ((server (find-if (lambda (candidate)
                             (typep (srv:surface-shell-surface candidate)
                                    'srv:ext-session-lock-surface-v1))
                           (cf:compositor-surfaces *compositor*))))
      (list :surface surface :lock-surface lock-surface :configure configure
            :server server
            :server-lock-surface (and server (srv:surface-shell-surface server))))))

(defun map-lock-surface (lock-client lock-surface-info &key (colour #xFF00FF00))
  "Ack the configure, attach a buffer of the configured size, and commit.

COLOUR is written into the buffer so a frame test can tell the lock surface's pixels
from the background's; the default is opaque green."
  (let* ((client (getf lock-client :client))
         (surface (getf lock-surface-info :surface))
         (configure (getf lock-surface-info :configure))
         (serial (first configure))
         (width (second configure))
         (height (third configure))
         (stride (* 4 width))
         (pool (wc:make-client-pool (getf lock-client :shm) (* stride height))))
    (wc:ext-session-lock-surface-v1.ack-configure
     (getf lock-surface-info :lock-surface) serial)
    (let ((buffer (wc:allocate-client-buffer pool
                                             :width width :height height
                                             :stride stride :format 0)))
      (wc:client-buffer-fill buffer colour)
      (wc:wl-surface.attach surface buffer 0 0)
      (wc:wl-surface.damage surface 0 0 width height)
      (wc:wl-surface.commit surface)
      (wc:flush client))
    (ok (pump-until (lambda () (server-lock-surface-of *compositor*)))
        "the lock surface mapped")
    (let ((server (server-lock-surface-of *compositor*)))
      (setf (getf lock-surface-info :server) server
            (getf lock-surface-info :server-lock-surface)
            (and server (srv:surface-shell-surface server))))
    (ok (srv:surface-mapped-p (getf lock-surface-info :server))
        "the lock surface's wl_surface is mapped")
    lock-surface-info))

(defun server-lock-surface-of (compositor)
  "The server's lock surface, or NIL while none has mapped."
  (find-if (lambda (surface)
             (typep (srv:surface-shell-surface surface)
                    'srv:ext-session-lock-surface-v1))
           (cf:compositor-surfaces compositor)))

(defun window-node (compositor title)
  "The scene node of the window titled TITLE, or NIL."
  (let ((server (find-if
                 (lambda (candidate)
                   (let* ((shell (srv:surface-shell-surface candidate))
                          (role (and shell (srv:xdg-surface-role shell))))
                     (and (typep role 'srv:xdg-toplevel)
                          (equal title (srv:xdg-toplevel-title role)))))
                 (cf:compositor-surfaces compositor))))
    (and server (cf:surface-scene-node server))))

(deftest locking-hides-the-window-and-shows-the-lock-surface
  (with-lock-compositor (compositor)
    (let* ((window-client (connect-client))
           (window (make-window window-client "locked-out"))
           (lock-client (lock-manager-client))
           (node (window-node compositor "locked-out")))
      (declare (ignore window))
      (ok node "the window has a node")
      (ok (scene:node-visible-p node) "and it is visible before locking")
      (multiple-value-bind (lock answer) (request-lock lock-client)
        (ok (eq :locked answer) "the compositor accepts the lock")
        (ok (cf:compositor-locked-p compositor))
        (ok (eq (srv:display-session-lock *display*)
                (cf:compositor-session-lock compositor))
            "the framework and the display name the same lock")
        (ok (srv:ext-session-lock-v1-locked-p
             (cf:compositor-session-lock compositor)))
        (ok (not (scene:node-visible-p node))
            "the window is hidden while the session is locked")
        (ok (null (srv:seat-keyboard-focus (cf:compositor-seat compositor)))
            "no window keeps the keyboard")
        (let* ((info (make-lock-surface lock-client lock))
               (configure (getf info :configure)))
          (ok (= 160 (second configure))
              "the lock surface is configured with the output's width")
          (ok (= 120 (third configure))
              "and its height")
          (map-lock-surface lock-client info)
          (let ((server (getf info :server))
                (server-lock-surface (getf info :server-lock-surface)))
            (ok server "the lock surface is one of the compositor's surfaces")
            (ok (cf:lock-surface-p server))
            (let ((lock-node (cf:surface-scene-node server)))
              (ok lock-node "the lock surface has a node")
              (ok (scene:node-visible-p lock-node) "which is visible")
              (ok (eq (scene:node-parent lock-node)
                      (scene:scene-overlay (cf:compositor-scene compositor)))
                  "in the overlay, above every window")
              (ok (zerop (scene:node-x lock-node)))
              (ok (zerop (scene:node-y lock-node))))
            (ok (eq server (srv:seat-keyboard-focus (cf:compositor-seat compositor)))
                "the lock client has the keyboard")
            (ok (srv:ext-session-lock-surface-v1-mapped-p
                 server-lock-surface))))))))

(deftest a-locked-session-draws-nothing-but-the-lock-surface
  (with-lock-compositor (compositor)
    (let* ((window-client (connect-client))
           (window (make-window window-client "covered"))
           (lock-client (lock-manager-client)))
      (declare (ignore window))
      (multiple-value-bind (lock answer) (request-lock lock-client)
        (ok (eq :locked answer))
        (let ((info (make-lock-surface lock-client lock)))
          (map-lock-surface lock-client info)
          (cf:render-frame compositor)
          ;; The window's buffer is white; the lock surface's is transparent-ish
          ;; green (ARGB #xFF00FF00), and the background is black while locked.
          (ok (= #xFF00FF00 (cf:frame-pixel compositor 8 8))
              "the lock surface covers the window")
          (ok (= #xFF00FF00 (cf:frame-pixel compositor 100 60))
              "and the rest of the output it was configured for"))))))

(deftest a-second-lock-is-refused-by-the-framework
  (with-lock-compositor (compositor)
    (let* ((first (lock-manager-client))
           (second (lock-manager-client)))
      (multiple-value-bind (lock answer) (request-lock first)
        (ok (eq :locked answer))
        (multiple-value-bind (second-lock second-answer) (request-lock second)
          (declare (ignore second-lock))
          (ok (eq :finished second-answer)
              "a second client is refused while the session is locked")
          (ok (srv:ext-session-lock-v1-locked-p
               (cf:compositor-session-lock compositor))
              "the first client keeps the session"))))))

(deftest a-lock-client-that-dies-leaves-the-session-locked
  (with-lock-compositor (compositor)
    (let* ((window-client (connect-client))
           (window (make-window window-client "abandoned"))
           (lock-client (lock-manager-client))
           (node (window-node compositor "abandoned")))
      (declare (ignore window))
      (multiple-value-bind (lock answer) (request-lock lock-client)
        (ok (eq :locked answer))
        (wc:disconnect (getf lock-client :client))
        (setf *clients* (remove (getf lock-client :client) *clients*))
        (run-server *display*)
        (ok (cf:compositor-locked-p compositor)
            "the session stays locked when its client dies")
        (ok (not (scene:node-visible-p node)) "the window stays hidden")
        (let ((second (lock-manager-client)))
          (multiple-value-bind (second-lock second-answer) (request-lock second)
            (declare (ignore second-lock))
            (ok (eq :finished second-answer)
                "a new lock is refused while the abandoned lock is in force")
            (ok (srv:ext-session-lock-v1-locked-p
                 (cf:compositor-session-lock compositor))
                "the lock in force is the one the display still names")))))))

(deftest unlocking-shows-the-window-again
  (with-lock-compositor (compositor)
    (let* ((window-client (connect-client))
           (window (make-window window-client "comes-back"))
           (lock-client (lock-manager-client))
           (node (window-node compositor "comes-back")))
      (multiple-value-bind (lock answer) (request-lock lock-client)
        (ok (eq :locked answer))
        (let ((info (make-lock-surface lock-client lock)))
          (map-lock-surface lock-client info)
          (let ((server (getf info :server)))
            (ok (not (scene:node-visible-p node)))
            (ok (scene:node-visible-p (cf:surface-scene-node server)))
            (wc:ext-session-lock-v1.unlock-and-destroy lock)
            (wc:flush (getf lock-client :client))
            (ok (pump-until (lambda () (not (cf:compositor-locked-p compositor))))
                "the session unlocked")
            (ok (null (cf:compositor-session-lock compositor)))
            (ok (null (srv:display-session-lock *display*)))
            (ok (scene:node-visible-p node) "the window is visible again")
            (ok (null (cf:surface-scene-node server))
                "the lock surface's picture is gone")
            ;; The client's own ending after an unlock is to destroy the surface.
            (wc:ext-session-lock-surface-v1.destroy
             (getf info :lock-surface))
            (wc:flush (getf lock-client :client))
            (ok (pump-until (lambda () (null (srv:surface-shell-surface server))))
                "the client destroyed the lock surface")
            (ok (null (srv:surface-mapped-p server)))
            (ok (eq (getf window :server)
                    (srv:seat-keyboard-focus (cf:compositor-seat compositor)))
                "the keyboard goes back to the window that had it")))))))

(deftest the-pointer-is-hidden-while-locked
  (with-lock-compositor (compositor)
    (let* ((window-client (connect-client))
           (window (make-window window-client "hides-pointer"))
           (lock-client (lock-manager-client)))
      (declare (ignore window))
      ;; The fixture hides the pointer so that pixel tests do not sample the arrow; this
      ;; test is about the lock's own hiding, so it starts with a visible one.
      (setf (cf:compositor-cursor-visible-p compositor) t)
      (ok (cf:compositor-cursor-visible-p compositor)
          "the pointer is visible before the lock")
      (multiple-value-bind (lock answer) (request-lock lock-client)
        (ok (eq :locked answer))
        (let ((info (make-lock-surface lock-client lock)))
          (map-lock-surface lock-client info)
          (ok (not (cf:compositor-cursor-visible-p compositor))
              "the pointer is hidden while the session is locked")
          (wc:ext-session-lock-v1.unlock-and-destroy lock)
          (wc:flush (getf lock-client :client))
          (ok (pump-until (lambda () (not (cf:compositor-locked-p compositor))))
              "the session unlocked")
          (ok (cf:compositor-cursor-visible-p compositor)
              "and the pointer is back"))))))

(deftest a-key-while-locked-is-the-lock-clients
  (with-lock-compositor (compositor)
    (let* ((window-client (connect-client))
           (window (make-window window-client "keys"))
           (lock-client (lock-manager-client))
           (fired nil))
      (declare (ignore window))
      (cf:add-keybinding compositor "a" (lambda () (setf fired t)))
      (multiple-value-bind (lock answer) (request-lock lock-client)
        (ok (eq :locked answer))
        (let ((info (make-lock-surface lock-client lock)))
          (map-lock-surface lock-client info)
          (cf:inject-key compositor "a" :pressed)
          (cf:inject-key compositor "a" :released)
          (ok (not fired) "no keybinding runs while the session is locked")
          (ok (pump-until
               (lambda ()
                 (plusp (length (funcall (getf lock-client :key-events))))))
              "the lock client hears the key")
          (ok (eq (getf info :server)
                  (srv:seat-keyboard-focus (cf:compositor-seat compositor)))
              "and the keyboard focus is the lock surface"))))))

(deftest a-click-while-locked-goes-to-the-lock-surface
  (with-lock-compositor (compositor)
    (let* ((window-client (connect-client))
           (window (make-window window-client "clicked"))
           (lock-client (lock-manager-client)))
      (declare (ignore window))
      (multiple-value-bind (lock answer) (request-lock lock-client)
        (ok (eq :locked answer))
        (let ((info (make-lock-surface lock-client lock)))
          (map-lock-surface lock-client info)
          (cf:inject-pointer-motion compositor 10 10)
          (cf:inject-pointer-button compositor :left :pressed)
          (cf:inject-pointer-button compositor :left :released)
          (ok (eq (getf info :server)
                  (srv:seat-pointer-focus (cf:compositor-seat compositor)))
              "the pointer belongs to the lock surface")
          (ok (pump-until
               (lambda ()
                 (plusp (length (funcall (getf lock-client :button-events))))))
              "the lock client hears the click")
          (ok (eq (getf info :server)
                  (srv:seat-keyboard-focus (cf:compositor-seat compositor)))
              "and the click did not move the keyboard to the hidden window"))))))

(deftest a-window-that-closed-while-locked-leaves-the-keyboard-unowned
  (with-lock-compositor (compositor)
    (let* ((window-client (connect-client))
           (window (make-window window-client "closes"))
           (lock-client (lock-manager-client))
           (server (getf window :server)))
      (multiple-value-bind (lock answer) (request-lock lock-client)
        (ok (eq :locked answer))
        (let ((info (make-lock-surface lock-client lock)))
          (map-lock-surface lock-client info)
          (wc:xdg-toplevel.destroy (getf window :toplevel))
          (wc:wl-surface.destroy (getf window :surface))
          (wc:flush window-client)
          (ok (pump-until (lambda () (not (srv:surface-mapped-p server))))
              "the window went away while the session was locked")
          (wc:ext-session-lock-v1.unlock-and-destroy lock)
          (wc:flush (getf lock-client :client))
          (ok (pump-until (lambda () (not (cf:compositor-locked-p compositor))))
              "the session unlocked")
          (ok (null (srv:seat-keyboard-focus (cf:compositor-seat compositor)))
              "unlocking does not focus a window that has gone"))))))
