;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The registry: how a client learns what the compositor offers, and how it
;;;; takes the objects it wants.
;;;;
;;;; wl_display.get_registry creates one registry object per connection.  From
;;;; then on the server sends one wl_registry.global event per global, and a
;;;; wl_registry.global-remove whenever a global goes away; nothing else is said
;;;; on this object.  Those events are the only advertisement of the globals, so
;;;; a client that wants one has to bind it.
;;;;
;;;; wl_registry.bind is the interesting one.  The XML says (name, id); the wire
;;;; says (name, interface, version, id), signature "usun", because the server
;;;; needs the interface name and version to instantiate the right resource
;;;; class (docs/protocol-layer.md §8).  The id is allocated here, before the
;;;; call, because a new_id is always the sender's choice, and the version is
;;;; clamped to what the loaded protocol knows.

(in-package #:wayland.client)

(defclass registry (proxy) ()
  (:documentation
   "The connection's wl_registry, the object WL-DISPLAY.GET-REGISTRY returns.

It adds no slots to PROXY; the class exists so that a client can specialise
wl-registry.global and wl-registry.global-remove as methods on its own registry
subclass instead of attaching hooks to a bare proxy.  Every registry proxy is an
instance of this class."))

(defmethod wl-display.get-registry ((display display))
  "Send wl_display.get-registry and return the new wl_registry proxy.

DISPLAY is the connection to ask.  The registry gets a fresh client id and
interface version 1; the globals themselves arrive later, as wl_registry.global
events.  Signals DESTROYED-PROXY if DISPLAY is gone."
  (check-live display)
  (let ((registry (allocate-proxy display "wl_registry" :version 1
                                  :class 'registry)))
    (send-request display (interface-request "wl_display" 1) (proxy-id registry))
    registry))

(defmethod wl-registry.bind ((registry registry) name interface version)
  "Bind the global NAME, which speaks INTERFACE, at VERSION; return the proxy.

REGISTRY is the object WL-DISPLAY.GET-REGISTRY returned.  NAME is the numeric
global name carried by a wl_registry.global event, INTERFACE is the interface's
wire name as a string or symbol, and VERSION is the version the client asks
for.

VERSION is clamped to the maximum the interface declares, and the clamped value
is what goes on the wire.  The request carries four arguments (name, interface
name, version, id) even though the XML says two.  INTERFACE must be one this
image has a schema for, since a proxy whose events cannot be decoded would only
move the failure to the first event.

Signals DESTROYED-PROXY if REGISTRY is gone, CLIENT-ERROR if VERSION is not a
positive integer, and INVALID-SCHEMA if no loaded protocol defines INTERFACE."
  (check-live registry)
  (let* ((interface (resolve-interface interface))
         (bound (allocate-proxy (proxy-display registry) interface :version version)))
    (send-request registry (interface-request "wl_registry" 0)
                  name
                  (interface-name (proxy-interface bound))
                  (proxy-version bound)
                  (proxy-id bound))
    bound))
