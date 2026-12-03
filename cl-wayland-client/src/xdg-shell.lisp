;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; xdg-shell on the client side: the requests that turn a wl_surface into a
;;;; window with a title, an application id and compositor-driven state.
;;;;
;;;; Mapping a window is the compositor's rule seen from the other end
;;;; (cl-wayland-server/src/xdg-shell.lisp):
;;;;
;;;;   get_xdg_surface, get_toplevel, commit      -> configure(serial)
;;;;   ack_configure(serial), attach + commit     -> mapped
;;;;   ping(serial)                               -> pong(serial)
;;;;
;;;; The client proposes a size with a buffer; the compositor may answer with a
;;;; configure asking for another.  This file sends what the protocol requires.
;;;; What to do about a configure is policy, and it belongs to whoever owns the
;;;; window (cf.backend.nested).
;;;;
;;;; A ping is answered here rather than by every caller: a compositor may kill
;;;; a client that ignores a ping as unresponsive, and there is no useful policy
;;;; to vary.

(in-package #:wayland.client)

;;; ---------------------------------------------------------------------------
;;; The objects
;;; ---------------------------------------------------------------------------

(defclass xdg-wm-base (proxy) ()
  (:documentation "xdg_wm_base: the shell's entry point for one connection.

Bind the xdg_wm_base global to get one.  XDG-WM-BASE.GET-XDG-SURFACE makes the
xdg_surface that carries a role for a wl_surface, XDG-WM-BASE.PONG answers a
liveness ping and XDG-WM-BASE.DESTROY destroys the object; destroying it while
an xdg_surface it created is alive is a defunct_surfaces protocol error.
Positioners and the popup role (CREATE-POSITIONER, XDG-SURFACE.GET-POPUP) have
no method here.  The class adds no slots of its own; id, interface and version
come from PROXY."))

(defclass xdg-surface (proxy) ()
  (:documentation "xdg_surface: the role holder for a wl_surface's window.

Create one with XDG-WM-BASE.GET-XDG-SURFACE, then assign the role with
XDG-SURFACE.GET-TOPLEVEL.  The compositor answers the first commit with
xdg_surface.configure, and XDG-SURFACE.ACK-CONFIGURE consumes its serial before
the commit that applies the new state.  XDG-SURFACE.SET-WINDOW-GEOMETRY declares
the visible bounds the compositor aligns, places and clips to.  Destroy the role
object (here the toplevel) before the xdg_surface, or the compositor raises a
defunct_role_object error.  The class adds no slots of its own; id, interface
and version come from PROXY."))

(defclass xdg-toplevel (proxy) ()
  (:documentation "xdg_toplevel: a window, with title, application id and state.

Create one with XDG-SURFACE.GET-TOPLEVEL.  XDG-TOPLEVEL.SET-TITLE is the text a
task bar shows, and XDG-TOPLEVEL.SET-APP-ID is the identity a shell groups
windows by; both may be sent again after the window is mapped to update the
property.  Sizes and states arrive as xdg_toplevel.configure events, and what to
do about them is the caller's policy.  The class adds no slots of its own; id,
interface and version come from PROXY."))

(register-proxy-class "xdg_wm_base" 'xdg-wm-base)
(register-proxy-class "xdg_surface" 'xdg-surface)
(register-proxy-class "xdg_toplevel" 'xdg-toplevel)

;;; ---------------------------------------------------------------------------
;;; The handshake
;;; ---------------------------------------------------------------------------
;;
;; The opcodes as protocols/wayland-protocols/stable/xdg-shell/xdg-shell.xml
;; numbers them, so each method can be checked against the XML description.
;;
;; xdg_wm_base: 0 destroy, 1 create_positioner, 2 get_xdg_surface, 3 pong.
;; xdg_surface: 0 destroy, 1 get_toplevel, 2 get_popup, 3 set_window_geometry,
;;              4 ack_configure.

(defmethod xdg-wm-base.get-xdg-surface ((base xdg-wm-base) surface)
  "Create an xdg_surface for SURFACE and return it.

SURFACE is a wl_surface with no role and no buffer attached or committed; either
one is a client error, and so is a wl_surface that already has a role.  The role
is assigned next, with XDG-SURFACE.GET-TOPLEVEL, and a role must be in place
before any other request on the xdg_surface.  The new proxy speaks BASE's
version, clamped to what xdg_surface knows.  Signals DESTROYED-PROXY when BASE
is no longer usable.  Returns the new XDG-SURFACE proxy."
  (check-live base)
  (let ((shell (allocate-child base "xdg_surface" :class 'xdg-surface)))
    (send-request base (interface-request (proxy-interface base) 2)
                  (proxy-id shell) surface)
    shell))

(defmethod xdg-wm-base.pong ((base xdg-wm-base) serial)
  "Answer the ping with SERIAL, telling the compositor this client is alive.

SERIAL is the serial the ping event carried, and a client that never answers may
be disconnected as unresponsive.  The request is queued in the display's output
buffer and reaches the compositor on the next FLUSH or ROUNDTRIP.  Signals
DESTROYED-PROXY when BASE is no longer usable.  Returns the request description
from SEND-REQUEST."
  (check-live base)
  (send-request base (interface-request (proxy-interface base) 3) serial))

(defmethod xdg-wm-base.destroy ((base xdg-wm-base))
  (check-live base)
  (send-request base (interface-request (proxy-interface base) 0)))

(defmethod xdg-surface.get-toplevel ((surface xdg-surface))
  "Assign the xdg_toplevel role to SURFACE and return the new toplevel proxy.

The role is what makes the wl_surface an xdg_shell window, so it comes before
any other request on SURFACE.  Once the window's properties are set, an initial
commit with no buffer attached makes the compositor send the first configure;
attaching a buffer before that configure arrives is an error.  The new proxy
speaks SURFACE's version, clamped to what xdg_toplevel knows.  Signals
DESTROYED-PROXY when SURFACE is no longer usable.  Returns the new XDG-TOPLEVEL
proxy."
  (check-live surface)
  (let ((toplevel (allocate-child surface "xdg_toplevel" :class 'xdg-toplevel)))
    (send-request surface (interface-request (proxy-interface surface) 1)
                  (proxy-id toplevel))
    toplevel))

(defmethod xdg-surface.set-window-geometry ((surface xdg-surface) x y width height)
  "Declare the visible bounds of the window, in surface-local coordinates.

X and Y are the top-left corner of the window inside the surface, and WIDTH and
HEIGHT its size, which must both be greater than zero or the compositor reports
an invalid_size error.  The rectangle is what the user sees, without invisible
parts of client-side decorations such as drop shadows; the compositor aligns,
places and constrains the window by it and may clip rendering to it, so
functional elements belong inside.  It may extend past the surface to take in
subsurfaces, and the geometry the compositor uses is this rectangle clamped to
the surface and its subsurfaces.  The state is double-buffered, so it takes
effect at the next commit and can be changed later; until it is first set, the
window geometry is the full bounds of the surface, subsurfaces included.
Signals DESTROYED-PROXY when SURFACE is no longer usable.  Returns the request
description from SEND-REQUEST."
  (check-live surface)
  (send-request surface (interface-request (proxy-interface surface) 3)
                x y width height))

(defmethod xdg-surface.ack-configure ((surface xdg-surface) serial)
  "Consume the configure with SERIAL, so the next commit may apply it.

SERIAL is the serial of an xdg_surface.configure event.  A commit that answers a
configure must be preceded by an ack of that serial.  Acking a serial the
compositor never sent, acking the same configure twice, or acking an older
configure than the last acked one is an invalid_serial protocol error.  When
several configures arrive before the reply, acking the last one is enough.
Signals DESTROYED-PROXY when SURFACE is no longer usable.  Returns the request
description from SEND-REQUEST."
  (check-live surface)
  (send-request surface (interface-request (proxy-interface surface) 4) serial))

(defmethod xdg-surface.destroy ((surface xdg-surface))
  (check-live surface)
  (send-request surface (interface-request (proxy-interface surface) 0)))

;;; ---------------------------------------------------------------------------
;;; The toplevel
;;; ---------------------------------------------------------------------------
;;
;; xdg_toplevel: 0 destroy, 1 set_parent, 2 set_title, 3 set_app_id.  Only the
;; identity requests are implemented: the window's parent, its size and state
;; requests and the interactive move and resize are absent.

(defmethod xdg-toplevel.set-title ((toplevel xdg-toplevel) title)
  (check-live toplevel)
  (send-request toplevel (interface-request (proxy-interface toplevel) 2) title))

(defmethod xdg-toplevel.set-app-id ((toplevel xdg-toplevel) app-id)
  "Set APP-ID, the identity a shell groups this window by.

APP-ID is the general class of application the window belongs to, by convention
the basename of its .desktop file, for example org.freedesktop.FooViewer.  A
compositor uses it to group windows together, to pick a place in a task bar, and
to launch the application; for a D-Bus activatable application it is the D-Bus
service name.  The string is UTF-8, and the request may be sent again after the
window is mapped to update the property.  Signals DESTROYED-PROXY when TOPLEVEL
is no longer usable.  Returns the request description from SEND-REQUEST."
  (check-live toplevel)
  (send-request toplevel (interface-request (proxy-interface toplevel) 3) app-id))

(defmethod xdg-toplevel.destroy ((toplevel xdg-toplevel))
  (check-live toplevel)
  (send-request toplevel (interface-request (proxy-interface toplevel) 0)))

;;; ---------------------------------------------------------------------------
;;; Events the protocol says a client must answer
;;; ---------------------------------------------------------------------------

(defmethod xdg-wm-base.ping ((base xdg-wm-base) serial)
  "Answer the compositor's liveness check with SERIAL at once.

This runs from the client's event dispatch (display.lisp), so the pong is queued
as the ping is handled and the next FLUSH or ROUNDTRIP sends it.  A client that
dispatches and then flushes in one cycle, as the nested backend does, answers
within that cycle; answering here rather than in the caller leaves no way to
drop the reply by accident.  SERIAL is the serial the ping event carried.
Signals DESTROYED-PROXY when BASE is no longer usable.  Returns the request
description from SEND-REQUEST."
  (xdg-wm-base.pong base serial))
