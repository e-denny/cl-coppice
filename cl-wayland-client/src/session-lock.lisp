;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ext-session-lock on the client side: lock the session, cover an output, unlock.
;;;;
;;;; A lock client does four things and waits for two answers:
;;;;
;;;;   ext_session_lock_manager_v1.lock              -> a lock proxy
;;;;     locked | finished                           one of the two, once
;;;;   lock.get_lock_surface(surface, output)        -> a lock surface
;;;;     configure(serial, width, height)            immediately, and again at will
;;;;     surface.ack_configure(serial)               before the first attach
;;;;     surface.attach ... ; surface.commit
;;;;   lock.unlock_and_destroy                        when the session should end
;;;;
;;;; The compositor decides whether the session locks; `finished' is that answer
;;;; and the client destroys the lock with `destroy' rather than unlocking.  While
;;;; the lock is in force the compositor shows nothing but these surfaces, which is
;;;; why the client is expected to make one for every output as soon as it has the
;;;; lock object: until one is presented, the compositor may be showing a blanked
;;;; output instead of the client's own.

(in-package #:wayland.client)

;;; ---------------------------------------------------------------------------
;;; The objects
;;; ---------------------------------------------------------------------------

(defclass session-lock-manager (proxy) ()
  (:documentation
   "ext_session_lock_manager_v1: the global a lock client binds.

EXT-SESSION-LOCK-MANAGER-V1.LOCK makes a lock object; the manager itself holds no
state.  The class adds no slots of its own; id, interface and version come from
PROXY."))

(defclass session-lock (proxy) ()
  (:documentation
   "ext_session_lock_v1: one attempt to lock the session.

The answer is exactly one of the proxy's :locked or :finished events.  After
:locked the session is the client's, lock surfaces are made with GET-LOCK-SURFACE,
and UNLOCK-AND-DESTROY is the only legal ending; after :finished the client calls
DESTROY.  The class adds no slots of its own; id, interface and version come from
PROXY."))

(defclass session-lock-surface (proxy) ()
  (:documentation
   "ext_session_lock_surface_v1: one output's picture of a locked session.

The first configure arrives without a request having asked for it, and its size is
exact: the client acks the serial and then commits a buffer of that size.  A commit
before the ack, a null buffer, or a buffer of another size is a protocol error.
The class adds no slots of its own; id, interface and version come from PROXY."))

(register-proxy-class "ext_session_lock_manager_v1" 'session-lock-manager)
(register-proxy-class "ext_session_lock_v1" 'session-lock)
(register-proxy-class "ext_session_lock_surface_v1" 'session-lock-surface)

;;; ---------------------------------------------------------------------------
;;; The manager
;;; ---------------------------------------------------------------------------

(defmethod ext-session-lock-manager-v1.destroy ((manager session-lock-manager))
  "Destroy MANAGER; locks it already made stay valid.

Signals DESTROYED-PROXY when MANAGER is already dead.  Returns the request
description from SEND-REQUEST."
  (check-live manager)
  (send-request manager (interface-request (proxy-interface manager) 0)))

(defmethod ext-session-lock-manager-v1.lock ((manager session-lock-manager))
  "Ask to lock the session and return the new lock proxy.

The answer is the lock's :locked or :finished event, delivered to the proxy's
hooks; nothing is true before one of them arrives.  Signals DESTROYED-PROXY when
MANAGER is no longer usable."
  (check-live manager)
  (let ((lock (allocate-child manager "ext_session_lock_v1" :class 'session-lock)))
    (send-request manager (interface-request (proxy-interface manager) 1)
                  (proxy-id lock))
    lock))

;;; ---------------------------------------------------------------------------
;;; The lock
;;; ---------------------------------------------------------------------------

(defmethod ext-session-lock-v1.get-lock-surface ((lock session-lock) surface output)
  "Make SURFACE the lock surface for OUTPUT and return the new proxy.

SURFACE must be a wl_surface with no role and no commit, and OUTPUT a wl_output the
same connection bound; the protocol refuses it otherwise.  The first configure is
sent immediately, so the proxy's hooks should already be in place.  Signals
DESTROYED-PROXY when LOCK is no longer usable."
  (check-live lock)
  (let ((lock-surface (allocate-child lock "ext_session_lock_surface_v1"
                                      :class 'session-lock-surface)))
    (send-request lock (interface-request (proxy-interface lock) 1)
                  (proxy-id lock-surface) surface output)
    lock-surface))

(defmethod ext-session-lock-v1.unlock-and-destroy ((lock session-lock))
  "Unlock the session and destroy LOCK; only legal after :locked.

A client that exits straight after this should finish with a wl_display.sync: the
request is asynchronous, and the protocol does not promise the unlock was seen
otherwise.  Signals DESTROYED-PROXY when LOCK is already dead.  Returns the request
description from SEND-REQUEST."
  (check-live lock)
  (send-request lock (interface-request (proxy-interface lock) 2)))

(defmethod ext-session-lock-v1.destroy ((lock session-lock))
  "Destroy LOCK, which is only legal when the session was never locked.

After :finished this is the ending; after :locked the protocol wants
UNLOCK-AND-DESTROY instead.  Signals DESTROYED-PROXY when LOCK is already dead.
Returns the request description from SEND-REQUEST."
  (check-live lock)
  (send-request lock (interface-request (proxy-interface lock) 0)))

;;; ---------------------------------------------------------------------------
;;; The lock surface
;;; ---------------------------------------------------------------------------

(defmethod ext-session-lock-surface-v1.ack-configure
    ((lock-surface session-lock-surface) serial)
  "Consume the configure SERIAL named, and every one sent before it.

This must arrive before the surface's first buffer commit.  Signals
DESTROYED-PROXY when LOCK-SURFACE is no longer usable.  Returns the request
description from SEND-REQUEST."
  (check-live lock-surface)
  (send-request lock-surface (interface-request (proxy-interface lock-surface) 1)
                serial))

(defmethod ext-session-lock-surface-v1.destroy ((lock-surface session-lock-surface))
  "Destroy the lock surface; its wl_surface loses the role.

Signals DESTROYED-PROXY when LOCK-SURFACE is already dead.  Returns the request
description from SEND-REQUEST."
  (check-live lock-surface)
  (send-request lock-surface (interface-request (proxy-interface lock-surface) 0)))
