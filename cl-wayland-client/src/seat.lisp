;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; wl_seat on the client side, and the three device objects it hands out:
;;;; wl_pointer, wl_keyboard and wl_touch.
;;;;
;;;; A seat announces a capability mask; a client that wants a pointer calls
;;;; get-pointer and then listens for enter, motion and button on the object it
;;;; got back.  The events themselves need no methods here: they arrive as hooks
;;;; or as methods on the generated event generic functions
;;;; (docs/protocol-layer.md §6).  This file holds the factories, the four
;;;; release requests, and the cursor request.
;;;;
;;;; Each device is allocated at the seat's version, clamped to what the device
;;;; interface itself knows, so a request added later in the protocol is never
;;;; sent to a compositor that would reject it.  A device also outlives its
;;;; capability: the compositor withdraws the capability, stops sending events,
;;;; and leaves the release to the client.  Deciding when to let go of a device
;;;; is a decision about state the client owns, so it lives in the callers, not
;;;; here.  A release only puts a request on the wire; the proxy stays in the
;;;; object table until wl_display.delete_id arrives (see RELEASE-OBJECT).

(in-package #:wayland.client)

(defclass seat (proxy) ()
  (:documentation "A wl_seat: a group of input devices and a capability mask.

A seat is obtained by binding the wl_seat global.  Its capabilities event names
which of WL-SEAT.GET-POINTER, WL-SEAT.GET-KEYBOARD and WL-SEAT.GET-TOUCH the
seat will accept, and a later capabilities event reports a change.  The class
adds no slots of its own; id, interface and version come from PROXY."))

(defclass pointer (proxy) ()
  (:documentation "A wl_pointer: focus, motion, button, axis and frame events.

Create one with WL-SEAT.GET-POINTER.  The class adds no slots of its own; id,
interface and version come from PROXY."))

(defclass keyboard (proxy) ()
  (:documentation "A wl_keyboard: a keymap, then key and modifier events.

The keymap arrives as an event carrying a format, a file descriptor and a size;
key events can only be interpreted once it has been mapped.  The class adds no
slots of its own; id, interface and version come from PROXY."))

(defclass touch (proxy) ()
  (:documentation "A wl_touch: down, up, motion, frame and cancel events.

Each event carries a touch point id that identifies the finger within the
gesture.  The class adds no slots of its own; id, interface and version come
from PROXY."))

(register-proxy-class "wl_seat" 'seat)
(register-proxy-class "wl_pointer" 'pointer)
(register-proxy-class "wl_keyboard" 'keyboard)
(register-proxy-class "wl_touch" 'touch)

;;; ---------------------------------------------------------------------------
;;; Factories
;;; ---------------------------------------------------------------------------
;;
;; The opcode is written as a number on purpose: it is what the XML says, it is
;; stable, and a reader can check it against protocols/wayland.xml without
;; following a chain of constants.  wl_seat: 0 get_pointer, 1 get_keyboard,
;; 2 get_touch, 3 release.
;;
;; The new_id argument is a proxy allocated first, so its id is already on the
;; wire as an ordinary argument when SEND-REQUEST runs.
;;
;; The protocol makes each factory an error (missing_capability) on a seat that
;; has never had that capability, so a caller reads the capabilities event
;; first; this file does not second-guess the caller.

(defmethod wl-seat.get-pointer ((seat seat))
  "Create a wl_pointer for SEAT and return it.

The new proxy speaks SEAT's version, clamped to what wl_pointer knows.  The
protocol allows this only on a seat that has the pointer capability or has had
it, so a caller checks the capabilities event first.  Signals DESTROYED-PROXY
when SEAT is no longer usable."
  (check-live seat)
  (let ((pointer (allocate-child seat "wl_pointer" :class 'pointer)))
    (send-request seat (interface-request (proxy-interface seat) 0)
                  (proxy-id pointer))
    pointer))

(defmethod wl-seat.get-keyboard ((seat seat))
  "Create a wl_keyboard for SEAT and return it.

The new proxy speaks SEAT's version, clamped to what wl_keyboard knows.  The
keymap arrives as an event, descriptor and all, so no request carries it.  The
protocol allows this only on a seat that has the keyboard capability or has had
it, so a caller checks the capabilities event first.  Signals DESTROYED-PROXY
when SEAT is no longer usable."
  (check-live seat)
  (let ((keyboard (allocate-child seat "wl_keyboard" :class 'keyboard)))
    (send-request seat (interface-request (proxy-interface seat) 1)
                  (proxy-id keyboard))
    keyboard))

(defmethod wl-seat.get-touch ((seat seat))
  "Create a wl_touch for SEAT and return it.

The new proxy speaks SEAT's version, clamped to what wl_touch knows.  The
protocol allows this only on a seat that has the touch capability or has had it,
so a caller checks the capabilities event first.  Signals DESTROYED-PROXY when
SEAT is no longer usable."
  (check-live seat)
  (let ((touch (allocate-child seat "wl_touch" :class 'touch)))
    (send-request seat (interface-request (proxy-interface seat) 2)
                  (proxy-id touch))
    touch))

(defmethod wl-seat.release ((seat seat))
  "Release SEAT, telling the compositor the client is done with it.

This is wl_seat.release, which exists since seat version 5, so a seat bound at
an older version has no way to release.  The devices already obtained from the
seat are separate objects and keep working; releasing the seat says nothing
about them.  The proxy stays in the object table until wl_display.delete_id
arrives.  Signals DESTROYED-PROXY when SEAT is no longer usable.  Returns the
request description from SEND-REQUEST."
  (check-live seat)
  (send-request seat (interface-request (proxy-interface seat) 3)))

(defmethod wl-pointer.release ((pointer pointer))
  ;; wl_pointer.release (opcode 1) is a destructor and exists since pointer
  ;; version 3.  It sends a request only: the proxy stays in the object table
  ;; until wl_display.delete_id arrives, and nothing may be sent on it after
  ;; that point.  A compositor that withdraws the pointer capability sends the
  ;; reduced mask and stops sending events, leaving the release to the client.
  (check-live pointer)
  (send-request pointer (interface-request (proxy-interface pointer) 1)))

(defmethod wl-keyboard.release ((keyboard keyboard))
  ;; wl_keyboard.release is opcode 0: the interface had no other request.
  ;; It exists since keyboard version 3, and like every release here it only
  ;; puts a request on the wire; the proxy lives on until wl_display.delete_id.
  (check-live keyboard)
  (send-request keyboard (interface-request (proxy-interface keyboard) 0)))

(defmethod wl-touch.release ((touch touch))
  ;; wl_touch.release (opcode 0) is a destructor and exists since touch version
  ;; 3.  As with the other releases, the proxy is only gone once
  ;; wl_display.delete_id comes back for it.
  (check-live touch)
  (send-request touch (interface-request (proxy-interface touch) 0)))

;;; ---------------------------------------------------------------------------
;;; A cursor image is a surface plus a hotspot
;;; ---------------------------------------------------------------------------
;;
;; wl_pointer.set_cursor takes (serial, surface, hotspot-x, hotspot-y).  The
;; serial has to match the latest wl_pointer.enter serial, which is a fact about
;; the event stream, not about this object, so it is an argument rather than
;; something remembered here; a stale serial makes the compositor ignore the
;; request silently, with no error to report.

(defmethod wl-pointer.set-cursor ((pointer pointer) serial surface hotspot-x hotspot-y)
  "Set POINTER's image to SURFACE with the hotspot at (HOTSPOT-X, HOTSPOT-Y).

SERIAL is the serial of the latest wl_pointer.enter event; the compositor
ignores the request when it does not match, so a stale value fails silently.
SURFACE is a wl_surface, which takes the cursor role and must not have another
one; NIL hides the cursor.  HOTSPOT-X and HOTSPOT-Y are surface-local
coordinates: the surface's top-left corner is placed at the pointer position
minus the hotspot.  Setting the surface again with new hotspot values moves the
hotspot.  Signals DESTROYED-PROXY when POINTER is no longer usable.  Returns
the request description from SEND-REQUEST."
  (check-live pointer)
  (send-request pointer (interface-request (proxy-interface pointer) 0)
                serial surface hotspot-x hotspot-y))
