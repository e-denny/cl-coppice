;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; logind: the subscription, and what each signal asks the compositor to do.
;;;;
;;;; A scripted bus stands in for logind: a socket pair with the answers to the handshake,
;;;; Hello, GetSession and three AddMatch calls already written, followed by whatever
;;;; signal the test is about.  Nothing here forks a process or talks to the real system
;;;; bus, so the suite runs in a container and on a machine with no logind alike.
;;;;
;;;; The hooks are recorded rather than performed, because what a compositor does with
;;;; "the machine is going to sleep" is coppice's policy and has its own test there; this
;;;; file is about the plumbing that gets the signal from the bus to the hook.

(in-package #:cl-user)

(defpackage #:wayland.test.logind
  (:use #:cl #:rove)
  (:local-nicknames (#:cf #:cf)
                    (#:dbus #:cf.dbus)
                    (#:ffi #:wayland.ffi))
  (:import-from #:wayland.test.dbus
                #:auth-ok
                #:reply-message
                #:signal-message
                #:write-octets)
  (:documentation
   "Tests for cf.backend.headless's logind monitor: the signals and the hooks."))

(in-package #:wayland.test.logind)

;;; ---------------------------------------------------------------------------
;;; Fixtures
;;; ---------------------------------------------------------------------------

(defclass recording-compositor (cf:headless-compositor)
  ((sleeps :initform nil :accessor recording-sleeps)
   (locks :initform 0 :accessor recording-locks)
   (unlocks :initform 0 :accessor recording-unlocks))
  (:documentation
   "A compositor whose three logind hooks are recorded instead of performed.

The display is not needed for these tests -- no hook draws anything -- so the instance is
made with a NIL display rather than through MAKE-HEADLESS-COMPOSITOR, which would open a
socket for a subject that never uses one."))

(defmethod cf:prepare-for-sleep ((compositor recording-compositor) starting-p)
  (push starting-p (recording-sleeps compositor)))

(defmethod cf:logind-session-lock-requested ((compositor recording-compositor))
  (incf (recording-locks compositor)))

(defmethod cf:logind-session-unlock-requested ((compositor recording-compositor))
  (incf (recording-unlocks compositor)))

(defun set-session-id (value)
  "Set XDG_SESSION_ID to VALUE, or remove it when VALUE is NIL."
  (if value
      (setf (uiop:getenv "XDG_SESSION_ID") value)
      #+sbcl (sb-posix:unsetenv "XDG_SESSION_ID")
      #-sbcl (setf (uiop:getenv "XDG_SESSION_ID") "")))

(defmacro with-session-id ((id) &body body)
  "Run BODY with XDG_SESSION_ID set to ID (or removed for NIL), then restore it."
  `(let ((previous (uiop:getenv "XDG_SESSION_ID")))
     (unwind-protect
          (progn
            (set-session-id ,id)
            ,@body)
       (set-session-id previous))))

(defparameter *session-path* "/org/freedesktop/login1/session/_9")

(defun logind-script (&rest extra)
  "The broker's answers to the handshake, Hello, GetSession and three AddMatch calls,
followed by EXTRA."
  (apply #'concatenate '(vector (unsigned-byte 8))
         (append (list (auth-ok)
                       (reply-message 1 1 :signature "s" :arguments '(":1.30"))
                       (reply-message 2 2 :signature "o" :arguments (list *session-path*))
                       (reply-message 3 3)
                       (reply-message 4 4)
                       (reply-message 5 5))
                 extra)))

(defmacro with-scripted-logind ((monitor compositor &rest extra) &body body)
  "Open a monitor on a scripted bus around a RECORDING-COMPOSITOR.

The script is the standard subscription followed by EXTRA, so a test names only the
signals it is about.  The connection, the monitor and the broker's end are all closed on
the way out."
  `(multiple-value-bind (client broker) (ffi:make-socket-pair)
     (unwind-protect
          (let ((connection nil) (,monitor nil))
            (write-octets broker (logind-script ,@extra))
            (setf connection (dbus:connect-fd client))
            (let ((,compositor (make-instance 'recording-compositor
                                              :display nil :width 100 :height 80)))
              (setf ,monitor (cf:open-logind-monitor ,compositor :connection connection))
              (unwind-protect (locally ,@body)
                (when ,monitor (cf:close-logind-monitor ,monitor)))))
       (ignore-errors (ffi:close-fd broker)))))

;;; ---------------------------------------------------------------------------
;;; The subscription
;;; ---------------------------------------------------------------------------

(deftest the-session-is-found-through-the-environment
  (with-session-id ("9")
    (with-scripted-logind (monitor compositor)
      (ok monitor "a bus that answers every question yields a monitor")
      (ok (string= *session-path* (cf:logind-monitor-session-path monitor))
          "the session id in XDG_SESSION_ID is the one asked about")
      (ok (eq compositor (cf:logind-monitor-compositor monitor)))
      (ok (not (cf:logind-monitor-disabled-p monitor))
          "and the connection is live"))))

(deftest a-process-with-no-session-gets-no-monitor
  (with-session-id (nil)
    (multiple-value-bind (client broker) (ffi:make-socket-pair)
      (unwind-protect
           (let ((connection nil))
             (write-octets broker
                           (concatenate '(vector (unsigned-byte 8))
                                        (auth-ok)
                                        (reply-message 1 1 :signature "s" :arguments '(":1.31"))
                                        (reply-message 2 2 :type dbus:+error-message+
                                                              :error-name "org.freedesktop.login1.NoSessionForPID"
                                                              :signature "s"
                                                              :arguments '("PID 1 does not belong to any known session"))))
             (setf connection (dbus:connect-fd client))
             (let* ((compositor (make-instance 'recording-compositor
                                               :display nil :width 100 :height 80))
                    (monitor (cf:open-logind-monitor compositor :connection connection)))
               (ok (null monitor) "no session means no monitor, not an error")
               (ok (not (ffi:fd-open-p client))
                   "and the connection the monitor would have owned is closed")))
        (ignore-errors (ffi:close-fd broker))))))

(deftest the-monitor-asks-for-the-address-the-environment-names
  (with-session-id ("9")
    (multiple-value-bind (client broker) (ffi:make-socket-pair)
      (unwind-protect
           (let ((connection nil) (asked :none))
             (write-octets broker (logind-script))
             (setf connection (dbus:connect-fd client))
             (let ((cf.backend.headless:*logind-connector*
                     (lambda (&key address)
                       (setf asked address)
                       connection)))
               (let ((monitor (cf:open-logind-monitor
                               (make-instance 'recording-compositor
                                              :display nil :width 100 :height 80))))
                 (ok (not (eq :none asked)) "the connector was asked for a bus")
                 (ok (string= (dbus:system-bus-address) asked)
                     "with the address SYSTEM-BUS-ADDRESS names, not NIL")
                 (ok monitor "and the monitor uses the connection it answered with")
                 (when monitor (cf:close-logind-monitor monitor)))))
        (ignore-errors (ffi:close-fd broker))))))

(deftest an-unreachable-bus-is-not-an-error
  (with-session-id ("9")
    (let* ((compositor (make-instance 'recording-compositor
                                      :display nil :width 100 :height 80))
           (monitor (cf:open-logind-monitor
                     compositor
                     :address "unix:path=/tmp/cl-wayland-no-such-bus-socket")))
      (ok (null monitor) "a session with no system bus simply has no sleep signals"))))

;;; ---------------------------------------------------------------------------
;;; The signals
;;; ---------------------------------------------------------------------------

(deftest prepare-for-sleep-is-a-boolean-hook
  (with-session-id ("9")
    (with-scripted-logind
        (monitor compositor
         (signal-message 6 "/org/freedesktop/login1"
                         "org.freedesktop.login1.Manager" "PrepareForSleep"
                         :signature "b" :arguments '(t))
         (signal-message 7 "/org/freedesktop/login1"
                         "org.freedesktop.login1.Manager" "PrepareForSleep"
                         :signature "b" :arguments '(nil)))
      (cf:poll-logind-monitor monitor)
      (ok (equal '(nil t) (recording-sleeps compositor))
          "going to sleep is true and waking is false, newest first"))))

(deftest the-session-lock-signal-asleep-is-the-lock-request
  (with-session-id ("9")
    (with-scripted-logind
        (monitor compositor
         (signal-message 6 *session-path* "org.freedesktop.login1.Session" "Lock"))
      (cf:poll-logind-monitor monitor)
      (ok (= 1 (recording-locks compositor))
          "Session.Lock asks the compositor to lock"))))

(deftest the-session-unlock-signal-is-noted-not-performed
  (with-session-id ("9")
    (with-scripted-logind
        (monitor compositor
         (signal-message 6 *session-path* "org.freedesktop.login1.Session" "Unlock"))
      (cf:poll-logind-monitor monitor)
      (ok (= 1 (recording-unlocks compositor))
          "Session.Unlock reaches its hook")
      (ok (zerop (recording-locks compositor))
          "and asks for no lock"))))

(deftest another-signal-on-the-same-connection-is-ignored
  (with-session-id ("9")
    (with-scripted-logind
        (monitor compositor
         (signal-message 6 "/org/freedesktop/login1"
                         "org.freedesktop.login1.Manager" "SessionNew"
                         :signature "so" :arguments '("3" "/org/freedesktop/login1/session/_33")))
      (cf:poll-logind-monitor monitor)
      (ok (null (recording-sleeps compositor)))
      (ok (zerop (recording-locks compositor)))
      (ok (zerop (recording-unlocks compositor))
          "a signal the monitor did not subscribe to does nothing"))))

(deftest polling-a-closed-connection-disables-the-monitor-once
  (with-session-id ("9")
    (multiple-value-bind (client broker) (ffi:make-socket-pair)
      (unwind-protect
           (let ((connection nil))
             (write-octets broker (logind-script))
             (setf connection (dbus:connect-fd client))
             (let* ((compositor (make-instance 'recording-compositor
                                               :display nil :width 100 :height 80))
                    (monitor (cf:open-logind-monitor compositor :connection connection)))
               (ffi:close-fd broker)
               (cf:poll-logind-monitor monitor)
               (ok (cf:logind-monitor-disabled-p monitor)
                   "a bus that has gone closes the monitor")
               (ok (eq monitor (cf:poll-logind-monitor monitor))
                   "polling a disabled monitor is harmless")))
        (ignore-errors (ffi:close-fd broker))))))

(deftest closing-a-monitor-twice-is-harmless
  (with-session-id ("9")
    (with-scripted-logind (monitor compositor)
      (cf:close-logind-monitor monitor)
      (ok (cf:logind-monitor-disabled-p monitor) "the first close disables it")
      (ok (eq monitor (cf:close-logind-monitor monitor))
          "and a second close finds the work already done"))))
