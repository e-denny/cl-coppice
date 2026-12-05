;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Surfaces, regions, buffers and frame callbacks: the objects a client draws
;;;; with.
;;;;
;;;; The protocol schema defines wl_compositor.create-surface and its siblings
;;;; as generic functions whose lambda lists follow the XML
;;;; (cl-wayland-core/src/schema.lisp).  This file supplies the client method
;;;; for each one: check that the proxy is alive, allocate the id of a new
;;;; object when the request makes one, and put a single request on the wire.
;;;;
;;;; The methods are deliberately thin.  A surface is an id and a hook list, the
;;;; pools, mappings and pixels live in src/shm.lisp, and what a commit means to
;;;; a compositor is the compositor's business.
;;;;
;;;; A child object speaks its parent's version, clamped to what its own
;;;; interface knows (CLAMP-VERSION in proxy.lisp).  A wl_surface created from
;;;; a version 3 wl_compositor is a version 3 wl_surface, so a request added
;;;; later in the protocol, wl_surface.damage_buffer at version 4 for one, is
;;;; never sent to a compositor that would answer with an error.

(in-package #:wayland.client)

;;; ---------------------------------------------------------------------------
;;; The objects
;;; ---------------------------------------------------------------------------

(defclass compositor (proxy) ()
  (:documentation "wl_compositor: the singleton that makes surfaces and regions.

Bind the wl_compositor global to get one.  WL-COMPOSITOR.CREATE-SURFACE and
WL-COMPOSITOR.CREATE-REGION take it, and the objects they make inherit its
version.  The class adds no slots of its own; id, interface and version come
from PROXY."))

(defclass surface (proxy) ()
  (:documentation "wl_surface: a rectangular area a client draws into.

Create one with WL-COMPOSITOR.CREATE-SURFACE.  Its state is double-buffered:
attach, damage, the region requests, the buffer transform and the buffer scale
change pending state, and WL-SURFACE.COMMIT makes that state current.  Positions
and sizes in the surface requests are surface-local, which differ from buffer
coordinates once a buffer transform or a buffer scale is in effect.  The class
adds no slots of its own; id, interface and version come from PROXY."))

(defclass region (proxy) ()
  (:documentation "wl_region: a set of rectangles, added and subtracted.

Create one with WL-COMPOSITOR.CREATE-REGION and give it to
WL-SURFACE.SET-OPAQUE-REGION or WL-SURFACE.SET-INPUT-REGION; both copy the
rectangles, so a region can be destroyed as soon as it has been set.  An empty
region is a value in its own right: as an input region it makes the surface
transparent to pointer and touch events, which then reach whatever lies below.
The class adds no slots of its own; id, interface and version come from
PROXY."))

(defclass buffer (proxy) ()
  (:documentation "wl_buffer: the content of a surface.

A wl_buffer is made by a factory, wl_shm_pool.create-buffer for shared memory or
zwp_linux_buffer_params_v1.create for a dmabuf, and handed to
WL-SURFACE.ATTACH.  The geometry, mapping and pixels live in CLIENT-BUFFER and
in the dmabuf structs; this class is the wire object alone.  The class adds no
slots of its own; id, interface and version come from PROXY."))

(defclass callback (proxy) ()
  (:documentation "wl_callback: the one-shot object WL-SURFACE.FRAME returns.

The compositor sends its done event once and then destroys the object, so the
reply arrives as a hook on the proxy or as a method on the done event."))

(dolist (entry '(("wl_compositor" . compositor)
                 ("wl_surface" . surface)
                 ("wl_region" . region)
                 ("wl_buffer" . buffer)
                 ("wl_callback" . callback)))
  (register-proxy-class (car entry) (cdr entry)))

(defun allocate-child (parent interface &key class)
  "A new proxy for INTERFACE, spoken at PARENT's version."
  (allocate-proxy (proxy-display parent) interface
                  :version (proxy-version parent)
                  :class class))

;;; ---------------------------------------------------------------------------
;;; wl_compositor
;;; ---------------------------------------------------------------------------

(defmethod wl-compositor.create-surface ((compositor compositor))
  "Create a wl_surface on COMPOSITOR and return the new SURFACE proxy.

The new object speaks COMPOSITOR's version, clamped to what wl_surface knows.
The surface starts empty and has no role: it draws nothing until a buffer is
attached and committed, and it is not shown anywhere until a role such as
xdg-toplevel claims it.  Signals DESTROYED-PROXY when COMPOSITOR is no longer
usable."
  (check-live compositor)
  (let ((surface (allocate-child compositor "wl_surface")))
    (send-request compositor (interface-request (proxy-interface compositor) 0)
                  (proxy-id surface))
    surface))

(defmethod wl-compositor.create-region ((compositor compositor))
  "Create a wl_region on COMPOSITOR and return the new REGION proxy.

The region starts empty, and an empty region is not the same as no region: NIL
as an input region accepts input over the whole surface, while an empty region
accepts it nowhere and lets pointer and touch events through to the surface
below.  The new object speaks COMPOSITOR's version, clamped to what wl_region
knows.  Signals DESTROYED-PROXY when COMPOSITOR is no longer usable."
  (check-live compositor)
  (let ((region (allocate-child compositor "wl_region")))
    (send-request compositor (interface-request (proxy-interface compositor) 1)
                  (proxy-id region))
    region))

;;; ---------------------------------------------------------------------------
;;; wl_surface
;;; ---------------------------------------------------------------------------
;;
;; NIL is a meaningful argument in three requests here, not a missing one:
;; attach with NIL removes the surface content at the next commit, and NIL
;; passed to either region request resets that region to its default, infinite
;; for input and empty for opaque.  The schema declares all three arguments
;; :allow-null, so the encoder accepts NIL and puts a zero id on the wire.

(defmethod wl-surface.attach ((surface surface) buffer x y)
  "Set BUFFER as the pending content of SURFACE.

BUFFER is a wl_buffer proxy, a CLIENT-BUFFER, a raw id or NIL; NIL attached
before a commit removes the surface content.  X and Y are surface-local and
place the new buffer's upper-left corner relative to the current buffer's
upper-left corner, so a client that only moves its pixels re-attaches the same
buffer at a different offset.  The buffer becomes current at WL-SURFACE.COMMIT,
and the compositor sends wl_buffer.release when it has finished reading it.
From wl_surface version 5 on, a non-zero X or Y is a protocol error and
wl_surface.offset carries the position instead.  Signals DESTROYED-PROXY when
SURFACE is no longer usable.  Returns the request description from
SEND-REQUEST."
  (check-live surface)
  (send-request surface (interface-request (proxy-interface surface) 1)
                buffer x y))

(defmethod wl-surface.damage ((surface surface) x y width height)
  "Add the rectangle at (X, Y), WIDTH by HEIGHT, to SURFACE's pending damage.

Coordinates are surface-local and the size is in pixels; parts of the rectangle
that fall outside the surface are ignored.  Damage is a repaint hint rather than
a clip: the compositor may repaint more or less than the rectangle asks for.  It
is double-buffered, so it takes effect at WL-SURFACE.COMMIT, and the compositor
clears it as it repaints.  Signals DESTROYED-PROXY when SURFACE is no longer
usable.  Returns the request description from SEND-REQUEST."
  (check-live surface)
  (send-request surface (interface-request (proxy-interface surface) 2)
                x y width height))

(defmethod wl-surface.damage-buffer ((surface surface) x y width height)
  "Add a damage rectangle in SURFACE's buffer pixels to its pending damage.

X, Y, WIDTH and HEIGHT are buffer coordinates, unaffected by the buffer scale and the
buffer transform, which is what makes this the request a drawing library can answer
without knowing either.  It accumulates with any surface-local damage until the
commit; the compositor turns both into one space after that.  A rectangle with no
area is ignored.  Signals DESTROYED-PROXY when SURFACE is no longer usable, and the
compositor refuses it below wl_compositor version 4.  Returns the request description
from SEND-REQUEST."
  (check-live surface)
  (send-request surface (interface-request (proxy-interface surface) 9)
                x y width height))

(defmethod wl-surface.frame ((surface surface))
  "Request a frame callback for SURFACE and return the new CALLBACK proxy.

The callback fires once, when it is time to draw the frame that presents the
next commit, which is how a client throttles drawing to the compositor's refresh
rate.  Its done event carries a millisecond timestamp whose base is undefined.
The compositor destroys the object after done, so the id comes back through
wl_display.delete_id without the client doing anything.  Signals DESTROYED-PROXY
when SURFACE is no longer usable."
  (check-live surface)
  (let ((callback (allocate-child surface "wl_callback" :class 'callback)))
    (send-request surface (interface-request (proxy-interface surface) 3)
                  (proxy-id callback))
    callback))

(defmethod wl-surface.set-opaque-region ((surface surface) region)
  "Declare REGION as the part of SURFACE that is fully opaque.

REGION is a wl_region proxy, a raw id or NIL; NIL resets the pending opaque
region to empty.  The opaque region is a hint that lets the compositor skip
drawing what lies behind those pixels, and marking translucent content opaque
produces repaint artifacts.  Coordinates are surface-local, the state is
double-buffered, and the rectangles have copy semantics, so REGION can be
destroyed as soon as this returns.  Signals DESTROYED-PROXY when SURFACE is no
longer usable.  Returns the request description from SEND-REQUEST."
  (check-live surface)
  (send-request surface (interface-request (proxy-interface surface) 4)
                region))

(defmethod wl-surface.set-input-region ((surface surface) region)
  "Declare REGION as the part of SURFACE that accepts input.

REGION is a wl_region proxy, a raw id or NIL; NIL resets the input region to
infinite, so the whole surface accepts pointer and touch events, which is the
initial value.  Input outside the region goes to the next surface below.
Coordinates are surface-local, the state is double-buffered, and the rectangles
have copy semantics, so REGION can be destroyed as soon as this returns.
Signals DESTROYED-PROXY when SURFACE is no longer usable.  Returns the request
description from SEND-REQUEST."
  (check-live surface)
  (send-request surface (interface-request (proxy-interface surface) 5)
                region))

(defmethod wl-surface.commit ((surface surface))
  "Make SURFACE's pending state current.

Attach, damage, the region requests, the buffer transform and the buffer scale
all change pending state, and one commit hands all of it to the compositor as a
single atomic update.  The compositor reads the attached buffer from then on and
sends wl_buffer.release when it is done with it.  Signals DESTROYED-PROXY when
SURFACE is no longer usable.  Returns the request description from
SEND-REQUEST."
  (check-live surface)
  (send-request surface (interface-request (proxy-interface surface) 6)))

(defmethod wl-surface.set-buffer-transform ((surface surface) transform)
  "Tell the compositor which transform the client applied to the buffer content.

TRANSFORM is one of wl_output.transform: 0 normal, 1, 2 and 3 are rotations of
90, 180 and 270 degrees counter-clockwise, 4 flips around the vertical axis, and
5, 6 and 7 flip and then rotate.  The compositor applies the inverse of the
transform when it composites, and any other value is a protocol error.  The
state is double-buffered and a new surface is normal.  The request exists since
wl_surface version 2, so sending it on an older surface is a protocol error.
Signals DESTROYED-PROXY when SURFACE is no longer usable.  Returns the request
description from SEND-REQUEST."
  (check-live surface)
  (send-request surface (interface-request (proxy-interface surface) 7)
                transform))

(defmethod wl-surface.set-buffer-scale ((surface surface) scale)
  "Tell the compositor how many buffer pixels make one surface pixel.

SCALE is a positive integer, 1 by default.  At scale 2 the client attaches a
buffer twice as large as the surface in each dimension, so the compositor draws
it without upscaling and text stays crisp on a high-density output.  The state
is double-buffered.  A value of zero or less is a protocol error, and so is
sending the request to a wl_surface below version 3.  Signals DESTROYED-PROXY
when SURFACE is no longer usable.  Returns the request description from
SEND-REQUEST."
  (check-live surface)
  (send-request surface (interface-request (proxy-interface surface) 8)
                scale))

(defmethod wl-surface.destroy ((surface surface))
  "Destroy SURFACE and invalidate its object id.

A surface that has been given a role must have its role object destroyed first,
otherwise the compositor raises a defunct_role_object error.  The proxy stays in
the object table, marked destroyed, until wl_display.delete_id arrives.
Signals DESTROYED-PROXY when SURFACE is already dead.  Returns the request
description from SEND-REQUEST."
  (check-live surface)
  (send-request surface (interface-request (proxy-interface surface) 0)))

;;; ---------------------------------------------------------------------------
;;; wl_region
;;; ---------------------------------------------------------------------------

(defmethod wl-region.add ((region region) x y width height)
  "Add the rectangle at (X, Y), WIDTH by HEIGHT, to REGION.

Coordinates are surface-local and the size is in pixels.  The rectangle joins
whatever REGION already covers.  Signals DESTROYED-PROXY when REGION is no
longer usable.  Returns the request description from SEND-REQUEST."
  (check-live region)
  (send-request region (interface-request (proxy-interface region) 1)
                x y width height))

(defmethod wl-region.subtract ((region region) x y width height)
  "Remove the rectangle at (X, Y), WIDTH by HEIGHT, from REGION.

Coordinates are surface-local and the size is in pixels.  The rectangle is taken
out of whatever REGION already covers, whether or not it was added first.
Signals DESTROYED-PROXY when REGION is no longer usable.  Returns the request
description from SEND-REQUEST."
  (check-live region)
  (send-request region (interface-request (proxy-interface region) 2)
                x y width height))

(defmethod wl-region.destroy ((region region))
  "Destroy REGION and invalidate its object id.

Setting a region on a surface copies its rectangles, so a region can be
destroyed as soon as it has been set; the surface keeps the state.  The proxy
stays in the object table, marked destroyed, until wl_display.delete_id arrives.
Signals DESTROYED-PROXY when REGION is already dead.  Returns the request
description from SEND-REQUEST."
  (check-live region)
  (send-request region (interface-request (proxy-interface region) 0)))

;;; ---------------------------------------------------------------------------
;;; wl_buffer
;;; ---------------------------------------------------------------------------

(defmethod wl-buffer.destroy ((buffer buffer))
  "Destroy BUFFER and invalidate its object id.

The backing storage is the factory's business: shared-memory pixels stay mapped
until the client unmaps the pool, and a dmabuf's planes belong to the client's
descriptors.  Destroying a buffer the compositor is still reading is allowed as
long as that storage is not reused or changed before wl_buffer.release arrives.
The proxy stays in the object table, marked destroyed, until
wl_display.delete_id arrives.  Signals DESTROYED-PROXY when BUFFER is already
dead.  Returns the request description from SEND-REQUEST."
  (check-live buffer)
  (send-request buffer (interface-request (proxy-interface buffer) 0)))
