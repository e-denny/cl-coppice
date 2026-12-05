;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; xdg-activation and wlr-foreign-toplevel: tokens, the taskbar's list, and the
;;;; click-to-focus policy they act on.
;;;;
;;;; One process owns all three ends -- a compositor, a window client and a taskbar
;;;; -- so the pump runs them one at a time: the server one cycle, then every
;;;; client one cycle, until the predicate is true.  That is a test arrangement,
;;;; not a design: the point is that each end is a real connection speaking the
;;;; wire protocol.
;;;;
;;;; The activation flow is the interesting one.  A launcher makes a token; the
;;;; string travels out of band to the client to be activated, which is the whole
;;;; reason the token table is on the display.  The tests pass the string between
;;;; two connections exactly as a shell would.

(in-package #:cl-user)

(defpackage #:wayland.test.activation-toplevels
  (:use #:cl #:rove)
  (:local-nicknames (#:srv #:wayland.server)
                    (#:cf #:cf)
                    (#:wc #:wayland.client)
                    (#:scene #:cf.scene)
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
   "Tests for xdg-activation, foreign-toplevel and the click-to-focus raise."))

(in-package #:wayland.test.activation-toplevels)

;;; ---------------------------------------------------------------------------
;;; Fixtures
;;; ---------------------------------------------------------------------------

(defvar *directory-counter* 0)
(defvar *display* nil "The compositor's display, during a test.")
(defvar *clients* '() "Every connected test client, for the pump.")
(defvar *globals* nil "Registry proxy -> the globals it announced.")

(defun make-test-directory ()
  "A private runtime directory for a compositor fixture."
  (let ((path (format nil "/tmp/cl-wayland-toplevel-test-~D-~D/"
                      (get-universal-time) (incf *directory-counter*))))
    (ensure-directories-exist path)
    (ffi:chmod-path (string-right-trim "/" path) #o700)
    path))

(defmacro with-toplevel-compositor ((compositor &key (width 200) (height 150))
                                    &body body)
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
                                :display-name "toplevel-test-0"
                                :runtime-dir ,directory)))
              (setf (cf:compositor-cursor-visible-p ,compositor) nil)
              (let ((*display* (cf:compositor-display ,compositor)))
                (unwind-protect (locally ,@body)
                  (dolist (client *clients*)
                    (ignore-errors (wc:disconnect client)))
                  (srv:close-display *display*))))
         (ignore-errors (uiop:delete-directory-tree (pathname ,directory)
                                                    :validate t))))))

(defun pump ()
  "One server cycle and one client cycle, flushing what the clients queued.

A client's dispatch reads and answers events; sending is what its own cycle does
at the end, and a test that never flushes would leave every request in the out
buffer.  The roundtrip helper below flushes for the same reason."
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

;;; ---------------------------------------------------------------------------
;;; A real window
;;; ---------------------------------------------------------------------------

(defun server-window (compositor title)
  "The framework's wl_surface for the mapped window titled TITLE, or NIL."
  (find-if (lambda (surface)
             (let* ((shell (srv:surface-shell-surface surface))
                    (role (and shell (srv:xdg-surface-role shell))))
               (and (typep role 'srv:xdg-toplevel)
                    (equal title (srv:xdg-toplevel-title role))
                    (srv:xdg-toplevel-mapped-p role))))
           (cf:compositor-surfaces compositor)))

(defun make-window (headless client title app-id &key (width 80) (height 60))
  "Create, configure and map an xdg toplevel on CLIENT.

Returns a plist: the client's surface and toplevel proxies, the shell, the pool,
the window's activation object, and the server's own surface for the window,
which is what a test asserting focus has to compare against."
  (let* ((registry (make-registry client))
         (compositor (bind-global client registry "wl_compositor" 1))
         (shm (bind-global client registry "wl_shm" 1))
         (wm-base (bind-global client registry "xdg_wm_base" 1))
         (activation (bind-global client registry "xdg_activation_v1" 1))
         (surface (wc:wl-compositor.create-surface compositor))
         (shell (wc:xdg-wm-base.get-xdg-surface wm-base surface))
         (toplevel (wc:xdg-surface.get-toplevel shell))
         (configure nil))
    (push (lambda (event &rest arguments)
            (when (eq event :configure)
              (setf configure arguments)))
          (wc:proxy-hooks shell))
    (wc:xdg-toplevel.set-title toplevel title)
    (wc:xdg-toplevel.set-app-id toplevel app-id)
    (wc:wl-surface.commit surface)
    (wc:flush client)
    (ok (pump-until (lambda () configure)) "the first configure arrived")
    (let* ((stride (* 4 width))
           (pool (wc:make-client-pool shm (* stride height)))
           (buffer (wc:allocate-client-buffer pool
                                              :width width :height height
                                              :stride stride :format 0)))
      (wc:xdg-surface.ack-configure shell (first configure))
      (wc:wl-surface.attach surface buffer 0 0)
      (wc:wl-surface.damage surface 0 0 width height)
      (wc:wl-surface.commit surface)
      (wc:flush client)
      (ok (pump-until (lambda () (server-window headless title)))
          "the window mapped")
      (let ((server (server-window headless title)))
        (list :surface surface :toplevel toplevel :shell shell :pool pool
              :activation activation
              :server server
              :server-toplevel (srv:xdg-surface-role
                                (srv:surface-shell-surface server)))))))

;;; ---------------------------------------------------------------------------
;;; A taskbar
;;; ---------------------------------------------------------------------------

(defstruct (taskbar (:constructor %make-taskbar))
  "One taskbar client and what its hooks have seen."
  client
  manager
  seat
  (toplevels '())
  (titles '())
  (app-ids '())
  (states '())
  (closed '())
  (finished nil))

(defun make-taskbar ()
  "Connect a taskbar client, bind the manager, and record its events."
  (let* ((client (connect-client))
         (registry (make-registry client))
         (seat (bind-global client registry "wl_seat" 4))
         (manager (bind-global client registry
                               "zwlr_foreign_toplevel_manager_v1" 3))
         (taskbar (%make-taskbar :client client :manager manager :seat seat)))
    (push (lambda (event &rest arguments)
            (case event
              (:toplevel
               (let ((handle (first arguments)))
                 (push handle (taskbar-toplevels taskbar))
                 (push (lambda (event &rest arguments)
                         (case event
                           (:title (push (first arguments) (taskbar-titles taskbar)))
                           (:app-id (push (first arguments)
                                          (taskbar-app-ids taskbar)))
                           (:state (push (first arguments) (taskbar-states taskbar)))
                           (:closed (push handle (taskbar-closed taskbar)))))
                       (wc:proxy-hooks handle))))
              (:finished (setf (taskbar-finished taskbar) t))))
          (wc:proxy-hooks manager))
    (settle client)
    taskbar))

(defun last-state (taskbar)
  "The most recent decoded state array TASKBAR saw, or NIL."
  (let ((octets (first (taskbar-states taskbar))))
    (and octets (wc:decode-toplevel-states octets))))

;;; ---------------------------------------------------------------------------
;;; Activation tokens
;;; ---------------------------------------------------------------------------

(defun make-token (client activation &key serial seat surface app-id)
  "Ask for a token on CLIENT and return (values TOKEN-PROXY TOKEN-STRING).

The string is what the compositor answered with; empty means it refused.  The
call waits for the done event by pumping."
  (let ((token (wc:xdg-activation-v1.get-activation-token activation))
        (string nil))
    (push (lambda (event &rest arguments)
            (when (eq event :done)
              (setf string (first arguments))))
          (wc:proxy-hooks token))
    (when serial
      (wc:xdg-activation-token-v1.set-serial token serial seat))
    (when surface
      (wc:xdg-activation-token-v1.set-surface token surface))
    (when app-id
      (wc:xdg-activation-token-v1.set-app-id token app-id))
    (wc:xdg-activation-token-v1.commit token)
    (wc:flush client)
    (ok (pump-until (lambda () string)) "the token was answered")
    (values token string)))

(deftest a-launch-token-is-issued-and-redeemable-by-another-client
  (with-toplevel-compositor (compositor)
    (let* ((launcher (connect-client))
           (launcher-registry (make-registry launcher))
           (activation (bind-global launcher launcher-registry
                                    "xdg_activation_v1" 1))
           (window (connect-client))
           (parts (make-window compositor window "Editor" "editor"))
           (surface (getf parts :server))
           (window-activation (getf parts :activation)))
      (multiple-value-bind (token-object token)
          (make-token launcher activation :app-id "editor")
        (declare (ignore token-object))
        (ok (stringp token))
        (ok (plusp (length token))
            "a token without a serial is a launch, and is issued")
        (flet ((focus ()
                 (srv:seat-keyboard-focus (cf:compositor-seat compositor))))
          ;; A window that maps takes the keyboard, so the activation below has to
          ;; start from a known unfocused state or it would prove nothing.
          (srv:set-keyboard-focus (cf:compositor-seat compositor) nil)
          (pump)
          (ok (null (focus)) "nothing has the keyboard")
          ;; The string travels out of band; the window's own activation object
          ;; redeems it for the window's own surface, which is what a started
          ;; application does after reading XDG_ACTIVATION_TOKEN.
          (wc:xdg-activation-v1.activate window-activation token
                                         (getf parts :surface))
          (wc:flush window)
          (ok (pump-until (lambda () (eq surface (focus))))
              "the window took the keyboard")
          ;; One use only: the same string again is ignored, so the focus stays
          ;; where clearing it left it.
          (srv:set-keyboard-focus (cf:compositor-seat compositor) nil)
          (pump)
          (ok (null (focus)) "the keyboard is free again")
          (wc:xdg-activation-v1.activate window-activation token
                                         (getf parts :surface))
          (wc:flush window)
          (pump)
          (ok (null (focus)) "a redeemed token does not activate twice"))))))

(deftest a-token-with-a-stale-serial-is-refused
  (with-toplevel-compositor (compositor)
    (let* ((client (connect-client))
           (registry (make-registry client))
           (seat (bind-global client registry "wl_seat" 4))
           (activation (bind-global client registry "xdg_activation_v1" 1)))
      (multiple-value-bind (token string)
          (make-token client activation :serial 4000000 :seat seat)
        (declare (ignore token))
        (ok (stringp string))
        (ok (zerop (length string))
            "an unknown serial is answered with the empty token")))))

;;; ---------------------------------------------------------------------------
;;; The taskbar's list
;;; ---------------------------------------------------------------------------

(deftest a-taskbar-sees-a-mapped-window
  (with-toplevel-compositor (compositor)
    (let* ((window (connect-client)))
      (make-window compositor window "Files" "files")
      (let ((taskbar (make-taskbar)))
        (ok (= 1 (length (taskbar-toplevels taskbar)))
            "one toplevel event for one window")
        (ok (member "Files" (taskbar-titles taskbar) :test #'string=))
        (ok (member "files" (taskbar-app-ids taskbar) :test #'string=))
        (ok (member wc:+state-activated+ (last-state taskbar))
            "the window that mapped has the keyboard, and the taskbar knows")))))

(deftest a-rename-reaches-the-taskbar
  (with-toplevel-compositor (compositor)
    (let* ((window (connect-client))
           (parts (make-window compositor window "untitled" "files"))
           (toplevel (getf parts :toplevel))
           (taskbar (make-taskbar)))
      (ok (member "untitled" (taskbar-titles taskbar) :test #'string=))
      (wc:xdg-toplevel.set-title toplevel "README")
      (wc:flush window)
      (ok (pump-until (lambda ()
                        (member "README" (taskbar-titles taskbar) :test #'string=)))
          "the new title arrived"))))

(deftest focus-reaches-the-taskbar-as-the-activated-state
  (with-toplevel-compositor (compositor)
    (let* ((window (connect-client))
           (parts (make-window compositor window "Terminal" "term"))
           (surface (getf parts :server))
           (taskbar (make-taskbar)))
      (cf:focus-surface compositor surface)
      (cf:request-frame compositor)
      (ok (pump-until (lambda ()
                        (member wc:+state-activated+ (last-state taskbar))))
          "the taskbar was told the window is active"))))

(deftest a-taskbar-can-activate-and-close-a-window
  (with-toplevel-compositor (compositor)
    (let* ((window (connect-client))
           (parts (make-window compositor window "Reader" "reader"))
           (surface (getf parts :server))
           (server-toplevel (getf parts :server-toplevel))
           (toplevel (getf parts :toplevel))
           (taskbar (make-taskbar))
           (handle (first (taskbar-toplevels taskbar)))
           (close-seen nil))
      (srv:set-keyboard-focus (cf:compositor-seat compositor) nil)
      (push (lambda (event &rest arguments)
              (declare (ignore arguments))
              (when (eq event :close)
                (setf close-seen t)))
            (wc:proxy-hooks toplevel))
      (wc:zwlr-foreign-toplevel-handle-v1.activate handle
                                                  (taskbar-seat taskbar))
      (wc:flush (taskbar-client taskbar))
      (ok (pump-until (lambda ()
                        (eq surface (srv:seat-keyboard-focus
                                     (cf:compositor-seat compositor)))))
          "activate gave the window the keyboard")
      (wc:zwlr-foreign-toplevel-handle-v1.close handle)
      (wc:flush (taskbar-client taskbar))
      (ok (pump-until (lambda () close-seen))
          "close reached the window's client")
      (ok (srv:xdg-toplevel-closed-p server-toplevel)
          "and the protocol layer marked it asked once"))))

(deftest an-unmapped-window-is-closed-and-its-handle-inert
  (with-toplevel-compositor (compositor)
    (let* ((window (connect-client))
           (parts (make-window compositor window "Gone" "gone"))
           (surface (getf parts :surface))
           (server-toplevel (getf parts :server-toplevel))
           (taskbar (make-taskbar))
           (handle (first (taskbar-toplevels taskbar))))
      (wc:wl-surface.attach surface nil 0 0)
      (wc:wl-surface.commit surface)
      (wc:flush window)
      (ok (pump-until (lambda () (taskbar-closed taskbar)))
          "the taskbar was told the window is gone")
      ;; The handle outlives the window: destroy is still legal, and nothing else
      ;; has an effect.
      (wc:zwlr-foreign-toplevel-handle-v1.activate handle (taskbar-seat taskbar))
      (wc:zwlr-foreign-toplevel-handle-v1.close handle)
      (wc:zwlr-foreign-toplevel-handle-v1.set-maximized handle)
      (wc:zwlr-foreign-toplevel-handle-v1.destroy handle)
      (wc:flush (taskbar-client taskbar))
      (pump)
      (ok (null (srv:xdg-toplevel-foreign-handles server-toplevel))
          "the requests were ignored and the destruction unlinked the handle"))))

;;; ---------------------------------------------------------------------------
;;; Click-to-focus raises the window it focuses
;;; ---------------------------------------------------------------------------

(deftest a-click-raises-the-window-it-focuses
  (with-toplevel-compositor (compositor)
    (let* ((first-client (connect-client))
           (second-client (connect-client))
           (first (make-window compositor first-client "below" "below"))
           (second (make-window compositor second-client "above" "above"))
           (first-surface (getf first :server))
           (second-surface (getf second :server))
           (root (scene:scene-root (cf:compositor-scene compositor))))
      ;; Both windows over the same place: whichever is on top is the one a click
      ;; there belongs to, and the only way to tell them apart is the stacking order.
      (dolist (surface (list first-surface second-surface))
        (scene:set-node-position (cf:surface-scene-node surface) 20 20))
      (cf:raise-window-with-popups compositor (cf:surface-scene-node second-surface))
      (cf:focus-surface compositor first-surface)
      (pump)
      (ok (eq first-surface (srv:seat-keyboard-focus (cf:compositor-seat compositor)))
          "the window below has the keyboard")
      (ok (eq (cf:surface-scene-node second-surface)
              (car (last (scene:node-children root))))
          "and the window above is on top")
      (cf:inject-pointer-motion compositor 30 30)
      (cf:inject-pointer-button compositor :left :pressed)
      (cf:inject-pointer-button compositor :left :released)
      (pump)
      (ok (eq second-surface
              (srv:seat-keyboard-focus (cf:compositor-seat compositor)))
          "the click focused the window it landed on")
      (ok (eq (cf:surface-scene-node second-surface)
              (car (last (scene:node-children root))))
          "and left it on top"))))
