;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; idle-inhibit: the manager, the inhibitor, and the compositor's answer.
;;;;
;;;; The wire tests are in the style of tests/unit/data-device.lisp: raw
;;;; connections and the server's own objects, because "the client created an
;;;; inhibitor" and "the compositor may not blank" are two different claims and
;;;; both are worth checking.  The last test uses a headless compositor and a
;;;; real raw client to check that the framework's answer follows a surface's
;;;; mapping and the inhibitor's lifetime.

(in-package #:cl-user)

(defpackage #:wayland.test.idle-inhibit
  (:use #:cl #:rove)
  (:local-nicknames (#:srv #:wayland.server)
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
   "Tests for idle-inhibit: creation, destruction, surface loss and the query."))

(in-package #:wayland.test.idle-inhibit)

;;; ---------------------------------------------------------------------------
;;; Fixtures
;;; ---------------------------------------------------------------------------

(defvar *directory-counter* 0)

(defun make-test-directory ()
  "A private runtime directory for a compositor fixture."
  (let ((path (format nil "/tmp/cl-wayland-idle-test-~D-~D/"
                      (get-universal-time) (incf *directory-counter*))))
    (ensure-directories-exist path)
    (ffi:chmod-path (string-right-trim "/" path) #o700)
    path))

(defmacro with-idle-display ((display) &body body)
  "A display offering wl_shm (1), wl_compositor (2) and the idle manager (3)."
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
     (srv:add-idle-inhibit-manager-global ,display)
     (locally ,@body)))

(defmacro with-idle-compositor ((compositor) &body body)
  "A headless compositor on a private socket, and a quiet server."
  (let ((directory (gensym "DIRECTORY")))
    `(let ((,directory (make-test-directory))
           (srv:*log-level* :warn))
       (unwind-protect
            (let ((,compositor (cf:make-headless-compositor
                                :width 800 :height 600
                                :display-name "idle-test-0"
                                :runtime-dir ,directory)))
              (unwind-protect (locally ,@body)
                (srv:close-display (cf:compositor-display ,compositor))))
         (ignore-errors (uiop:delete-directory-tree (pathname ,directory)
                                                    :validate t))))))

(defun bind-idle (display socket &key (shm-id 33) (compositor-id 30)
                                    (manager-id 5) (surface-id 31))
  "Bind wl_shm, wl_compositor and zwp_idle_inhibit_manager_v1, then make a surface."
  (send-get-registry socket 2)
  (run-server display)
  (read-events socket)                          ; three global announcements
  (send-bind socket 2 1 "wl_shm" 1 shm-id)
  (send-bind socket 2 2 "wl_compositor" 1 compositor-id)
  (send-bind socket 2 3 "zwp_idle_inhibit_manager_v1" 1 manager-id)
  (send-message socket compositor-id 0
                (lambda (buffer) (wire:put-new-id buffer surface-id)))
  (run-server display)
  (read-events socket)                          ; the two shm format events
  socket)

(defun create-inhibitor (display socket &key (manager-id 5) (surface-id 31)
                                          (inhibitor-id 40))
  "zwp_idle_inhibit_manager_v1.create_inhibitor (opcode 1)."
  (send-message socket manager-id 1
                (lambda (buffer)
                  (wire:put-new-id buffer inhibitor-id)
                  (wire:put-object buffer surface-id)))
  (run-server display))

(defun destroy-inhibitor (display socket &key (inhibitor-id 40))
  "zwp_idle_inhibitor_v1.destroy (opcode 0)."
  (send-message socket inhibitor-id 0 nil)
  (run-server display))

(defun destroy-surface (display socket &key (surface-id 31))
  "wl_surface.destroy (opcode 0)."
  (send-message socket surface-id 0 nil)
  (run-server display))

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
  (send-message socket surface-id 6 nil)        ; wl_surface.commit
  (run-server display))

(defun global-named (display interface)
  "The GLOBAL DISPLAY advertises for INTERFACE, or NIL."
  (find interface (srv:display-globals display)
        :key #'srv:global-interface :test #'string=))

(defmacro with-idle-xdg-display ((display) &body body)
  "A display offering wl_shm (1), wl_compositor (2), xdg_wm_base (3) and the
idle manager (4), so a test can inhibit a surface that has a window role."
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
                     :interface "xdg_wm_base"
                     :version 1
                     :resource-class 'srv:xdg-wm-base)
     (srv:add-idle-inhibit-manager-global ,display)
     (locally ,@body)))

(defun bind-idle-xdg (display socket)
  "Bind the fixture's globals and make a toplevel: surface 31, shell 32, window 34."
  (send-get-registry socket 2)
  (run-server display)
  (read-events socket)                          ; four global announcements
  (send-bind socket 2 1 "wl_shm" 1 33)
  (send-bind socket 2 2 "wl_compositor" 1 30)
  (send-bind socket 2 3 "xdg_wm_base" 1 6)
  (send-bind socket 2 4 "zwp_idle_inhibit_manager_v1" 1 5)
  (send-message socket 30 0
                (lambda (buffer) (wire:put-new-id buffer 31)))
  (send-message socket 6 2
                (lambda (buffer)
                  (wire:put-new-id buffer 32)
                  (wire:put-object buffer 31)))
  (send-message socket 32 1
                (lambda (buffer) (wire:put-new-id buffer 34)))
  (run-server display)
  (read-events socket)                          ; the two shm format events
  socket)

(defun read-xdg-configure-serial (socket)
  "The serial of the initial xdg configure pair, checking both events."
  (let ((events (read-events socket)))
    (ok (= 2 (length events))
        (format nil "the configure pair expected, got ~D message~:P"
                (length events)))
    (destructuring-bind ((toplevel-id toplevel-op &rest ignored)
                         (surface-id surface-op reader)) events
      (declare (ignore ignored))
      (ok (= 34 toplevel-id))
      (ok (= 0 toplevel-op) "xdg_toplevel.configure is opcode 0")
      (ok (= 32 surface-id))
      (ok (= 0 surface-op) "xdg_surface.configure is opcode 0")
      (wire:read-uint reader))))

;;; ---------------------------------------------------------------------------
;;; The protocol
;;; ---------------------------------------------------------------------------

(deftest the-idle-manager-is-advertised-at-version-one
  (with-idle-display (display)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (send-get-registry socket 2)
             (run-server display)
             (let* ((events (read-events socket))
                    (globals (mapcar
                              (lambda (event)
                                (destructuring-bind (id opcode reader) event
                                  (declare (ignore id opcode))
                                  (list (wire:read-uint reader)
                                        (wire:read-string reader)
                                        (wire:read-uint reader))))
                              events)))
               (ok (= 3 (length globals))
                   "wl_shm, wl_compositor and the idle manager")
               (let ((found (find "zwp_idle_inhibit_manager_v1" globals
                                  :key #'second :test #'string=)))
                 (ok found "the manager is announced")
                 (ok (= 3 (first found)) "the manager is the third global")
                 (ok (= 1 (third found)) "idle-inhibit has only version 1")))
             (let ((global (global-named display "zwp_idle_inhibit_manager_v1")))
               (ok global)
               (ok (= 1 (srv:global-version global)))))
        (ffi:close-fd socket)))))

(deftest creating-an-inhibitor-links-it-to-its-surface
  (with-idle-display (display)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-idle display socket)
             (create-inhibitor display socket)
             (let* ((surface (server-object display 31))
                    (manager (server-object display 5))
                    (inhibitor (server-object display 40)))
               (ok (typep inhibitor 'srv:zwp-idle-inhibitor-v1))
               (ok (eq surface (srv:zwp-idle-inhibitor-v1-surface inhibitor))
                   "the inhibitor points at the wl_surface")
               (ok (eq manager (srv:zwp-idle-inhibitor-v1-manager inhibitor)))
               (ok (srv:zwp-idle-inhibitor-v1-live-p inhibitor))
               (ok (equal (list inhibitor) (srv:surface-idle-inhibitors surface)))
               (ok (equal (list inhibitor)
                          (srv:zwp-idle-inhibit-manager-v1-inhibitors manager)))
               (ok (not (srv:surface-idle-inhibited-p surface))
                   "an unmapped surface does not hold the output awake")))
        (ffi:close-fd socket)))))

(deftest a-mapped-surface-with-an-inhibitor-is-inhibiting
  (with-idle-display (display)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-idle display socket)
             (create-inhibitor display socket)
             (map-surface display socket)
             (let ((surface (server-object display 31)))
               (ok (srv:surface-mapped-p surface))
               (ok (srv:surface-idle-inhibited-p surface)
                   "a mapped surface with a live inhibitor holds the output awake")))
        (ffi:close-fd socket)))))

(deftest destroying-the-inhibitor-stops-it-and-nothing-else
  (with-idle-display (display)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-idle display socket)
             (create-inhibitor display socket)
             (map-surface display socket)
             (destroy-inhibitor display socket)
             (let ((surface (server-object display 31)))
               (ok (srv:surface-mapped-p surface) "the surface is still mapped")
               (ok (null (srv:surface-idle-inhibitors surface)))
               (ok (not (srv:surface-idle-inhibited-p surface)))
               (ok (null (server-object display 40))
                   "the client's object id is gone")))
        (ffi:close-fd socket)))))

(deftest two-inhibitors-on-one-surface-are-independent
  (with-idle-display (display)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-idle display socket)
             (create-inhibitor display socket :inhibitor-id 40)
             (create-inhibitor display socket :inhibitor-id 41)
             (map-surface display socket)
             (let ((surface (server-object display 31)))
               (ok (= 2 (length (srv:surface-idle-inhibitors surface))))
               (destroy-inhibitor display socket :inhibitor-id 40)
               (ok (srv:surface-idle-inhibited-p surface)
                   "the second inhibitor still holds the surface awake")
               (ok (equal (list (server-object display 41))
                          (srv:surface-idle-inhibitors surface)))
               (destroy-inhibitor display socket :inhibitor-id 41)
               (ok (not (srv:surface-idle-inhibited-p surface)))))
        (ffi:close-fd socket)))))

(deftest destroying-the-manager-leaves-its-inhibitors-in-force
  (with-idle-display (display)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-idle display socket)
             (create-inhibitor display socket)
             (map-surface display socket)
             (send-message socket 5 0 nil)        ; manager.destroy
             (run-server display)
             (let* ((surface (server-object display 31))
                    (inhibitor (server-object display 40)))
               (ok (null (server-object display 5)) "the manager's id is gone")
               (ok inhibitor "the inhibitor survives its manager")
               (ok (srv:zwp-idle-inhibitor-v1-live-p inhibitor))
               (ok (null (srv:zwp-idle-inhibitor-v1-manager inhibitor))
                   "the inhibitor no longer points at the destroyed manager")
               (ok (srv:surface-idle-inhibited-p surface))
               (destroy-inhibitor display socket)
               (ok (not (srv:surface-idle-inhibited-p surface)))))
        (ffi:close-fd socket)))))

(deftest a-destroyed-surface-leaves-its-inhibitors-alive-but-inert
  (with-idle-display (display)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-idle display socket)
             (create-inhibitor display socket)
             (map-surface display socket)
             (let ((surface (server-object display 31)))
               (ok (srv:surface-idle-inhibited-p surface))
               (destroy-surface display socket)
               (ok (srv:resource-destroyed-p surface))
               (ok (null (srv:surface-idle-inhibitors surface)))
               (let ((inhibitor (server-object display 40)))
                 (ok inhibitor
                     "the client still owns the inhibitor's id after the surface died")
                 (ok (not (srv:zwp-idle-inhibitor-v1-live-p inhibitor)))
                 (ok (null (srv:zwp-idle-inhibitor-v1-surface inhibitor)))
                 ;; The client's later destroy is a legal request, not a dangling one.
                 (destroy-inhibitor display socket)
                 (ok (null (server-object display 40))))
               (ok (= 1 (length (srv:display-clients display)))
                   "the client is still connected")))
        (ffi:close-fd socket)))))

(deftest a-surface-with-a-window-role-can-be-inhibited
  (with-idle-xdg-display (display)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-idle-xdg display socket)
             (create-inhibitor display socket)
             (send-message socket 31 6 nil)     ; the initial bufferless commit
             (run-server display)
             (let ((serial (read-xdg-configure-serial socket)))
               (send-message socket 32 4
                             (lambda (buffer) (wire:put-uint buffer serial))))
             (run-server display)
             (map-surface display socket :shm-id 33 :surface-id 31)
             (let ((surface (server-object display 31)))
               (ok (typep (srv:surface-shell-surface surface) 'srv:xdg-surface)
                   "the surface's role is the window, not the inhibitor")
               (ok (srv:surface-mapped-p surface))
               (ok (srv:surface-idle-inhibited-p surface)
                   "a toplevel playing something holds the output awake")
               (destroy-inhibitor display socket)
               (ok (not (srv:surface-idle-inhibited-p surface))
                   "the window itself is unaffected")))
        (ffi:close-fd socket)))))

(deftest an-inhibitor-needs-a-wl-surface
  (with-idle-display (display)
    (let ((socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-idle display socket)
             ;; The manager is not a surface, and it is an object the sender owns,
             ;; so the request reaches the handler and is refused there.
             (send-message socket 5 1
                           (lambda (buffer)
                             (wire:put-new-id buffer 40)
                             (wire:put-object buffer 5)))
             (run-server display)
             (destructuring-bind (object-id code message)
                 (error-reply (read-events socket))
               (ok (= 5 object-id) "the error names the manager")
               (ok (= 0 code) "wl_display.error.invalid_object")
               (ok (search "wl_surface" message)))
             (ok (null (srv:display-clients display)) "the client is disconnected"))
        (ffi:close-fd socket)))))

;;; ---------------------------------------------------------------------------
;;; The compositor's answer
;;; ---------------------------------------------------------------------------

(deftest the-headless-compositor-follows-mapping-and-the-inhibitors-lifetime
  (with-idle-compositor (compositor)
    (let* ((display (cf:compositor-display compositor))
           (socket (raw-connect display)))
      (unwind-protect
           (flet ((global (interface)
                    (global-named display interface)))
             (let ((compositor-global (global "wl_compositor"))
                   (shm-global (global "wl_shm"))
                   (manager-global (global "zwp_idle_inhibit_manager_v1")))
               (ok compositor-global)
               (ok manager-global "the headless compositor advertises idle-inhibit")
               (ok (= 1 (srv:global-version manager-global)))
               (send-get-registry socket 2)
               (run-server display)
               (read-events socket)
               (send-bind socket 2 (srv:global-name compositor-global)
                          "wl_compositor" 1 30)
               (send-bind socket 2 (srv:global-name shm-global) "wl_shm" 1 33)
               (send-bind socket 2 (srv:global-name manager-global)
                          "zwp_idle_inhibit_manager_v1" 1 5)
               (run-server display)
               (read-events socket)              ; the two shm format events
               (send-message socket 30 0
                             (lambda (buffer) (wire:put-new-id buffer 31)))
               (run-server display)
               (ok (not (cf:idle-inhibited-p compositor))
                   "a surface with no inhibitor does not inhibit")
               (create-inhibitor display socket)
               (ok (not (cf:idle-inhibited-p compositor))
                   "an unmapped surface's inhibitor is not honoured")
               (map-surface display socket :shm-id 33 :surface-id 31)
               (ok (cf:idle-inhibited-p compositor)
                   "a mapped surface with an inhibitor holds the compositor awake")
               (destroy-inhibitor display socket)
               (ok (not (cf:idle-inhibited-p compositor)))))
        (ffi:close-fd socket)))))
