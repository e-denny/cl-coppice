;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; logind: the session's own state, as the system service tells it.
;;;;
;;;; A compositor learns about a lid closing, a sleep or a request to lock the session
;;;; from logind over D-Bus; no kernel interface says so, and a VT switch is a different
;;;; event.  This file subscribes to the two signals that matter and turns them into the
;;;; policy hooks a compositor answers:
;;;;
;;;;   PrepareForSleep(true)   the machine is about to sleep
;;;;   Session.Lock           the session has been asked to lock
;;;;   Session.Unlock         the session has been asked to unlock
;;;;
;;;; The monitor is deliberately best-effort.  A container has no system bus, a seatd
;;;; session has no logind session, and a headless test has neither; each of those is a
;;;; reason to carry on without sleep and lock signals, not a reason to fail to start.
;;;; OPEN-LOGIND-MONITOR says so in the log and returns NIL.
;;;;
;;;; What is done with a signal is the compositor's, so it is a generic hook.  The
;;;; defaults only log: a compositor that has no lock program cannot lock, and one that
;;;; does answers PREPARE-FOR-SLEEP by locking through the same path the idle timeout uses.
;;;;
;;;; One thing this file does not do is hold the session open until the lock frame is on
;;;; screen.  That needs logind's delay inhibitor, which is an fd passed over the bus and
;;;; closed when the caller is ready; it is not implemented, so a sleep may begin before
;;;; the lock client has painted.  The lock request is made before the machine goes down
;;;; and the resume repaints, so the session is locked when it matters.

(in-package #:cf.backend.headless)

;;; ---------------------------------------------------------------------------
;;; The hooks
;;; ---------------------------------------------------------------------------

(defgeneric prepare-for-sleep (compositor starting-p)
  (:documentation
   "Tell COMPOSITOR that the machine is going to sleep, or has woken up.

STARTING-P is true for the signal before the sleep and NIL for the one after it.  The
framework's method only logs: whether to lock, and what to do with a session that is
still locked on the way back, is a compositor's policy.  A compositor that has a lock
program normally requests a lock when STARTING-P is true.")
  (:method ((compositor headless-compositor) starting-p)
    (declare (ignore compositor))
    (srv:log-message :info "logind: the machine is ~:[waking~;going to sleep~]"
                     starting-p)))

(defgeneric logind-session-lock-requested (compositor)
  (:documentation
   "Tell COMPOSITOR that logind asked its session to lock.

This is the same request the idle timeout makes, arriving from the session manager
instead of from a person's absence; the framework's method only logs.")
  (:method ((compositor headless-compositor))
    (declare (ignore compositor))
    (srv:log-message :info "logind: the session has been asked to lock")))

(defgeneric logind-session-unlock-requested (compositor)
  (:documentation
   "Tell COMPOSITOR that logind asked its session to unlock.

The session lock belongs to a client, so a compositor cannot release it and the
framework's method only logs.  What a compositor with a lock client can do about it is
that client's business, not this hook's.")
  (:method ((compositor headless-compositor))
    (declare (ignore compositor))
    (srv:log-message :info "logind: the session has been asked to unlock")))

;;; ---------------------------------------------------------------------------
;;; The monitor
;;; ---------------------------------------------------------------------------

(defvar *logind-connector* #'dbus:connect
  "How a monitor reaches the bus: a function of :ADDRESS returning a connection.

The default connects.  A test binds this to a scripted connection so that the call path
which chooses the address is exercised without a system bus; it is the same kind of seam
as coppice's lock launcher, and for the same reason.")

(defparameter *prepare-for-sleep-rule*
  "type='signal',sender='org.freedesktop.login1',interface='org.freedesktop.login1.Manager',member='PrepareForSleep'"
  "The match rule for the sleep signal, which is the manager's rather than a session's.")

(defclass logind-monitor ()
  ((connection :initarg :connection :reader logind-monitor-connection)
   (compositor :initarg :compositor :reader logind-monitor-compositor)
   (session-path :initarg :session-path :initform nil :reader logind-monitor-session-path)
   (disabled-p :initform nil :accessor logind-monitor-disabled-p))
  (:documentation
   "A subscription to the parts of logind a compositor cares about.

CONNECTION is the system-bus connection, COMPOSITOR the compositor the hooks are called
on, and SESSION-PATH the logind session object this process belongs to -- the path whose
Lock and Unlock signals are wanted.  DISABLED-P is set once the connection has failed or
been closed, so an outer loop stops asking."))

(defun logind-session-object (connection interface member signature arguments)
  "Ask logind for one session object path, or NIL when it knows no such session."
  (handler-case
      (let ((reply (dbus:call connection "/org/freedesktop/login1"
                              "org.freedesktop.login1.Manager" member
                              :destination "org.freedesktop.login1"
                              :signature signature
                              :arguments arguments)))
        (declare (ignore interface))
        (dbus:reader-string (dbus:message-reader reply)))
    (dbus:dbus-call-error () nil)))

(defun logind-session-path (connection)
  "The logind session object path this process belongs to, or NIL.

The session id from XDG_SESSION_ID comes first: logind puts it in the session's
environment, it survives being started through a shell, and it is the identifier a person
and loginctl use.  GetSessionByPID is the fallback for a process whose environment does
not carry it; it answers only when the kernel's session scope has the process, which a
compositor started by a display manager normally is and a test run from a terminal
usually is not.  A process outside any logind session -- a container, a seatd session --
has no answer at all, which is not an error."
  (let ((id (uiop:getenv "XDG_SESSION_ID")))
    (or (and (stringp id) (plusp (length id))
             (logind-session-object connection "org.freedesktop.login1.Manager"
                                    "GetSession" "s" (list id)))
        (logind-session-object connection "org.freedesktop.login1.Manager"
                               "GetSessionByPID" "u" (list (ffi:process-id))))))

(defun open-logind-monitor (compositor &key (address (dbus:system-bus-address)) connection)
  "Subscribe COMPOSITOR to logind's sleep and session lock signals, and return a monitor.

ADDRESS is the system bus, taken from the environment by default.  CONNECTION is an
already-open bus connection to use instead of opening ADDRESS, which is the seam a test
uses to stand a scripted bus in place; either way the monitor owns the connection until
CLOSE-LOGIND-MONITOR.  Returns NIL, after logging at info level, when the bus is
unreachable, the handshake fails, or this process belongs to no logind session: a
compositor without sleep signals is a compositor with less policy, not a compositor that
cannot start."
  (handler-case
      (let* ((connection (or connection (funcall *logind-connector* :address address)))
             (session (logind-session-path connection)))
        (if (null session)
            (progn
              (dbus:disconnect connection)
              (srv:log-message :info
                               "logind: this process belongs to no logind session, so sleep and lock signals are off")
              nil)
            ;; A subscription that fails half way gives the connection back rather than
            ;; leaving a socket nobody can reach: the monitor is the only owner it has.
            (handler-case
                (progn
                  (dbus:add-match connection *prepare-for-sleep-rule*)
                  (dolist (member '("Lock" "Unlock"))
                    (dbus:add-match connection
                                    (format nil "type='signal',sender='org.freedesktop.login1',path='~A',interface='org.freedesktop.login1.Session',member='~A'"
                                            session member)))
                  (srv:log-message :info "logind: watching ~A for sleep and lock signals" session)
                  (make-instance 'logind-monitor
                                 :connection connection
                                 :compositor compositor
                                 :session-path session))
              (dbus:dbus-error (condition)
                (dbus:disconnect connection)
                (error condition)))))
    (dbus:dbus-error (condition)
      (srv:log-message :info "logind: the session monitor is off (~A)" condition)
      nil)
    (ffi:io-error (condition)
      (srv:log-message :info "logind: the system bus is not reachable (~A)" condition)
      nil)))

(defun dispatch-logind-message (monitor message)
  "Run the hook MESSAGE implies on MONITOR's compositor.

Only signals are interesting, and only the three the monitor subscribes to; anything else
-- a reply, another service's signal that a match let through -- is ignored."
  (when (= (dbus:message-type message) dbus:+signal-message+)
    (let ((compositor (logind-monitor-compositor monitor))
          (interface (dbus:message-interface message))
          (member (dbus:message-member message)))
      (cond
        ((and (string= interface "org.freedesktop.login1.Manager")
              (string= member "PrepareForSleep"))
         (prepare-for-sleep compositor
                            (dbus:reader-boolean (dbus:message-reader message))))
        ((string= interface "org.freedesktop.login1.Session")
         (cond
           ((string= member "Lock") (logind-session-lock-requested compositor))
           ((string= member "Unlock") (logind-session-unlock-requested compositor))))))))

(defun poll-logind-monitor (monitor)
  "Read whatever the bus has for MONITOR, run the hooks, and return MONITOR.

Called once per session cycle with no wait.  A connection that has failed is closed and
the monitor is disabled, which is logged once rather than every cycle."
  (when (and monitor (not (logind-monitor-disabled-p monitor)))
    (handler-case
        (dolist (message (dbus:drain-messages (logind-monitor-connection monitor)
                                              :timeout-ms 0))
          (dispatch-logind-message monitor message))
      (dbus:dbus-error (condition)
        (srv:log-message :warn "logind: the session monitor is off: ~A" condition)
        (setf (logind-monitor-disabled-p monitor) t)
        (ignore-errors (dbus:disconnect (logind-monitor-connection monitor))))))
  monitor)

(defun close-logind-monitor (monitor)
  "Close MONITOR's bus connection and mark it disabled; returns MONITOR.

Idempotent, so a session that stops twice does not close a descriptor twice."
  (when monitor
    (ignore-errors (dbus:disconnect (logind-monitor-connection monitor)))
    (setf (logind-monitor-disabled-p monitor) t))
  monitor)
