;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; wlr-foreign-toplevel-management on the client side: what a taskbar binds.
;;;;
;;;; The server sends one `toplevel' event per window and a handle object for it;
;;;; the handle then carries the window's properties.  A client that wants to be a
;;;; bar watches the manager's proxy hooks for :toplevel, and each handle's hooks
;;;; for :title, :app-id, :output-enter, :output-leave, :state, :done, :closed and
;;;; :parent.
;;;;
;;;; The requests are the bar's verbs: ACTIVATE asks for a window to be brought
;;;; forward, CLOSE asks its client to close it, and the state requests ask for
;;;; maximize, minimize and fullscreen.  All of them are requests: the compositor
;;;; may ignore one, and the answer -- when it acts -- is new property events, not
;;;; a reply to the call.

(in-package #:wayland.client)

;;; ---------------------------------------------------------------------------
;;; The objects
;;; ---------------------------------------------------------------------------

(defclass foreign-toplevel-manager (proxy) ()
  (:documentation
   "zwlr_foreign_toplevel_manager_v1: a taskbar's list of windows.

A manager sends one :toplevel event per window, with the new handle as its
argument, and :finished when the compositor stops sending.  FOREIGN-TOPLEVEL-
MANAGER.STOP ends the list.  The class adds no slots of its own; id, interface
and version come from PROXY."))

(defclass foreign-toplevel-handle (proxy) ()
  (:documentation
   "zwlr_foreign_toplevel_handle_v1: one taskbar's view of one window.

The properties arrive as hooks: :title and :app-id for the labels, :output-enter
and :output-leave for where it is, :state for its state array, :done when the
change is complete, :closed when the window goes away, and :parent for a dialog's
parent handle.  The request methods are the bar's verbs.  The class adds no slots
of its own; id, interface and version come from PROXY."))

(register-proxy-class "zwlr_foreign_toplevel_manager_v1" 'foreign-toplevel-manager)
(register-proxy-class "zwlr_foreign_toplevel_handle_v1" 'foreign-toplevel-handle)

;;; ---------------------------------------------------------------------------
;;; Reading a state array
;;; ---------------------------------------------------------------------------

(defconstant +state-maximized+ 0 "The window is maximized.")
(defconstant +state-minimized+ 1 "The window is minimized.")
(defconstant +state-activated+ 2 "The window is active.")
(defconstant +state-fullscreen+ 3 "The window is fullscreen (version 2 and later).")

(defun decode-toplevel-states (octets)
  "OCTETS, a little-endian uint32 array, as a list of state values.

The wire carries the array as bytes and the values are the protocol's enum, so a
bar compares them with the +STATE- constants here.  Returns the list, in the order
the compositor sent."
  (loop for index from 0 below (length octets) by 4
        collect (logior (aref octets index)
                        (ash (aref octets (+ index 1)) 8)
                        (ash (aref octets (+ index 2)) 16)
                        (ash (aref octets (+ index 3)) 24))))

;;; ---------------------------------------------------------------------------
;;; The manager
;;; ---------------------------------------------------------------------------

(defmethod zwlr-foreign-toplevel-manager-v1.stop ((manager foreign-toplevel-manager))
  "Ask MANAGER to stop sending events and return the request description.

The compositor answers with :finished and destroys the object; the client must
not send another request on it.  Signals DESTROYED-PROXY when MANAGER is already
dead."
  (check-live manager)
  (send-request manager (interface-request (proxy-interface manager) 0)))

;;; ---------------------------------------------------------------------------
;;; The handle's verbs
;;; ---------------------------------------------------------------------------

(defmethod zwlr-foreign-toplevel-handle-v1.activate ((handle foreign-toplevel-handle)
                                                    seat)
  "Ask for this window to be activated on SEAT and return the request.

SEAT is a wl_seat proxy.  There is no guarantee the compositor acts; when it does,
the answer is a :state event naming the activated state.  Signals DESTROYED-PROXY
when HANDLE is no longer usable."
  (check-live handle)
  (send-request handle (interface-request (proxy-interface handle) 4) seat))

(defmethod zwlr-foreign-toplevel-handle-v1.close ((handle foreign-toplevel-handle))
  "Ask this window's client to close, as a window decoration's close button would.

The client may refuse, so the answer is the :closed event if and when it does
close.  Signals DESTROYED-PROXY when HANDLE is no longer usable.  Returns the
request description from SEND-REQUEST."
  (check-live handle)
  (send-request handle (interface-request (proxy-interface handle) 5)))

(defmethod zwlr-foreign-toplevel-handle-v1.set-maximized ((handle foreign-toplevel-handle))
  "Ask for this window to be maximized; the answer is a :state event.

Signals DESTROYED-PROXY when HANDLE is no longer usable.  Returns the request
description from SEND-REQUEST."
  (check-live handle)
  (send-request handle (interface-request (proxy-interface handle) 0)))

(defmethod zwlr-foreign-toplevel-handle-v1.unset-maximized ((handle foreign-toplevel-handle))
  "Ask for this window to leave maximized; the answer is a :state event.

Signals DESTROYED-PROXY when HANDLE is no longer usable.  Returns the request
description from SEND-REQUEST."
  (check-live handle)
  (send-request handle (interface-request (proxy-interface handle) 1)))

(defmethod zwlr-foreign-toplevel-handle-v1.set-minimized ((handle foreign-toplevel-handle))
  "Ask for this window to be minimized; the answer is a :state event.

Signals DESTROYED-PROXY when HANDLE is no longer usable.  Returns the request
description from SEND-REQUEST."
  (check-live handle)
  (send-request handle (interface-request (proxy-interface handle) 2)))

(defmethod zwlr-foreign-toplevel-handle-v1.unset-minimized ((handle foreign-toplevel-handle))
  "Ask for this window to leave minimized; the answer is a :state event.

Signals DESTROYED-PROXY when HANDLE is no longer usable.  Returns the request
description from SEND-REQUEST."
  (check-live handle)
  (send-request handle (interface-request (proxy-interface handle) 3)))

(defmethod zwlr-foreign-toplevel-handle-v1.set-fullscreen ((handle foreign-toplevel-handle)
                                                           output)
  "Ask for this window to be fullscreen on OUTPUT, or on the compositor's choice.

OUTPUT is a wl_output proxy or NIL.  The request needs a handle at version 2 or
newer.  Signals DESTROYED-PROXY when HANDLE is no longer usable.  Returns the
request description from SEND-REQUEST."
  (check-live handle)
  (send-request handle (interface-request (proxy-interface handle) 8) output))

(defmethod zwlr-foreign-toplevel-handle-v1.unset-fullscreen ((handle foreign-toplevel-handle))
  "Ask for this window to leave fullscreen.

The request needs a handle at version 2 or newer.  Signals DESTROYED-PROXY when
HANDLE is no longer usable.  Returns the request description from SEND-REQUEST."
  (check-live handle)
  (send-request handle (interface-request (proxy-interface handle) 9)))

(defmethod zwlr-foreign-toplevel-handle-v1.set-rectangle ((handle foreign-toplevel-handle)
                                                          surface x y width height)
  "Tell the compositor which rectangle represents this window on SURFACE.

The rectangle is in surface coordinates and is a hint for minimizing and icon
placement; width and height of zero clear it.  SURFACE is the bar's own surface
when it draws the window's representation, not the window's.  Signals
DESTROYED-PROXY when HANDLE is no longer usable.  Returns the request description
from SEND-REQUEST."
  (check-live handle)
  (send-request handle (interface-request (proxy-interface handle) 6)
                surface x y width height))

(defmethod zwlr-foreign-toplevel-handle-v1.destroy ((handle foreign-toplevel-handle))
  "Destroy HANDLE, after :closed or when the bar stops using it.

Signals DESTROYED-PROXY when HANDLE is already dead.  Returns the request
description from SEND-REQUEST."
  (check-live handle)
  (send-request handle (interface-request (proxy-interface handle) 7)))
