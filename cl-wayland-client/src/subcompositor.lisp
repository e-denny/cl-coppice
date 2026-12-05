;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; wl_subcompositor on the client side: a surface placed inside another one.
;;;;
;;;; The requests are thin, as everywhere in this directory: the schema supplies
;;;; the generic functions and this file supplies the id allocation and the wire
;;;; call.  What a client has to think about is the commit rule, and that rule is
;;;; the compositor's to keep: a sub-surface that behaves as synchronized shows
;;;; its state when the *parent* commits, which is why a client that draws into a
;;;; sub-surface commits the child and then the parent as one step.
;;;;
;;;; SET-POSITION, PLACE-ABOVE and PLACE-BELOW are double-buffered on the parent
;;;; rather than on the child, so they take effect at the parent's commit too.
;;;; DESTROY is immediate, as the protocol says.

(in-package #:wayland.client)

;;; ---------------------------------------------------------------------------
;;; The objects
;;; ---------------------------------------------------------------------------

(defclass subcompositor (proxy) ()
  (:documentation
   "wl_subcompositor: the global a client binds to make sub-surfaces.

One surface becomes another's sub-surface through WL-SUBCOMPOSITOR.GET-SUBSURFACE,
and the parent/child pair is then a single window as far as the compositor's
window policy is concerned.  The class adds no slots of its own; id, interface
and version come from PROXY."))

(defclass subsurface (proxy) ()
  (:documentation
   "wl_subsurface: one wl_surface's place relative to its parent.

The surface keeps its own pixels and its own commit; this object adds the parent
link, the position, the stacking among siblings and the synchronized or
desynchronized mode.  A sub-surface starts synchronized: its own commit only
caches the state, and the parent's commit makes it visible.  The class adds no
slots of its own; id, interface and version come from PROXY."))

(register-proxy-class "wl_subcompositor" 'subcompositor)
(register-proxy-class "wl_subsurface" 'subsurface)

;;; ---------------------------------------------------------------------------
;;; wl_subcompositor
;;; ---------------------------------------------------------------------------

(defmethod wl-subcompositor.destroy ((subcompositor subcompositor))
  "Destroy SUBCOMPOSITOR; the sub-surfaces it made stay valid.

Signals DESTROYED-PROXY when SUBCOMPOSITOR is already dead.  Returns the request
description from SEND-REQUEST."
  (check-live subcompositor)
  (send-request subcompositor (interface-request (proxy-interface subcompositor) 0)))

(defmethod wl-subcompositor.get-subsurface ((subcompositor subcompositor)
                                            surface parent)
  "Make SURFACE a sub-surface of PARENT and return the new proxy.

SURFACE must be a wl_surface with no role and PARENT a wl_surface of the same
connection that is not below SURFACE; the compositor refuses otherwise.  The new
object speaks SUBCOMPOSITOR's version and starts synchronized, at (0, 0), and
top-most among its siblings.  Its association becomes visible at PARENT's next
commit.  Signals DESTROYED-PROXY when SUBCOMPOSITOR is no longer usable."
  (check-live subcompositor)
  (let ((subsurface (allocate-child subcompositor "wl_subsurface" :class 'subsurface)))
    (send-request subcompositor (interface-request (proxy-interface subcompositor) 1)
                  (proxy-id subsurface) surface parent)
    subsurface))

;;; ---------------------------------------------------------------------------
;;; wl_subsurface
;;; ---------------------------------------------------------------------------

(defmethod wl-subsurface.destroy ((subsurface subsurface))
  "Remove the sub-surface role, unmapping the surface immediately.

Signals DESTROYED-PROXY when SUBSURFACE is already dead.  Returns the request
description from SEND-REQUEST."
  (check-live subsurface)
  (send-request subsurface (interface-request (proxy-interface subsurface) 0)))

(defmethod wl-subsurface.set-position ((subsurface subsurface) x y)
  "Set SUBSURFACE's pending position in its parent's coordinates.

X and Y are integers, and negative or out-of-bounds values are legal: a
sub-surface is not clipped to its parent.  The position takes effect at the
parent's next commit, not the child's.  Signals DESTROYED-PROXY when SUBSURFACE
is no longer usable.  Returns the request description from SEND-REQUEST."
  (check-live subsurface)
  (send-request subsurface (interface-request (proxy-interface subsurface) 1) x y))

(defmethod wl-subsurface.place-above ((subsurface subsurface) sibling)
  "Put SUBSURFACE just above SIBLING at the parent's next commit.

SIBLING is the parent surface or a sibling sub-surface's surface; anything else is
a protocol error.  Signals DESTROYED-PROXY when SUBSURFACE is no longer usable.
Returns the request description from SEND-REQUEST."
  (check-live subsurface)
  (send-request subsurface (interface-request (proxy-interface subsurface) 2)
                sibling))

(defmethod wl-subsurface.place-below ((subsurface subsurface) sibling)
  "Put SUBSURFACE just below SIBLING at the parent's next commit.

SIBLING is the parent surface or a sibling sub-surface's surface; anything else is
a protocol error.  Signals DESTROYED-PROXY when SUBSURFACE is no longer usable.
Returns the request description from SEND-REQUEST."
  (check-live subsurface)
  (send-request subsurface (interface-request (proxy-interface subsurface) 3)
                sibling))

(defmethod wl-subsurface.set-sync ((subsurface subsurface))
  "Make SUBSURFACE synchronized, so its commits wait for the parent's.

The mode changes immediately, unlike the state it governs.  Signals
DESTROYED-PROXY when SUBSURFACE is no longer usable.  Returns the request
description from SEND-REQUEST."
  (check-live subsurface)
  (send-request subsurface (interface-request (proxy-interface subsurface) 4)))

(defmethod wl-subsurface.set-desync ((subsurface subsurface))
  "Make SUBSURFACE desynchronized, so its own commits apply at once.

A commit that was waiting is applied when the mode changes, which is what makes
switching modes lose nothing.  The mode changes immediately.  Signals
DESTROYED-PROXY when SUBSURFACE is no longer usable.  Returns the request
description from SEND-REQUEST."
  (check-live subsurface)
  (send-request subsurface (interface-request (proxy-interface subsurface) 5)))
