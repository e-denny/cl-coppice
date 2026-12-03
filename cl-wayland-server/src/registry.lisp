;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The wl_display and wl_registry requests, and the destructors of the globals
;;;; the demo offers.
;;;;
;;;; Each request is a method on a generated request generic function,
;;;; specialised on this server's resource class for the object.  A request that
;;;; creates an object does not take the client's new_id as an argument: the
;;;; dispatch layer has already validated the id the client chose and parked it
;;;; on the client, and the method claims it by calling ALLOCATE-RESOURCE.
;;;;
;;;; wl_display.sync is answered when the batch of requests ends rather than
;;;; inside its own method, which is what makes it a barrier; that ordering
;;;; lives in CLIENT.LISP and is described here from the caller's side.

(in-package #:wayland.server)

;;; ---------------------------------------------------------------------------
;;; wl_display
;;; ---------------------------------------------------------------------------

(defmethod wl-display.get-registry ((display display-resource))
  "Create a wl_registry for DISPLAY and send it every global.

DISPLAY is the wl_display resource of the connection that asked.  Each call
makes a new wl_registry at version 1: a client is allowed to ask more than once,
and each registry is an independent object that receives its own copy of the
global list, and of the global and global_remove events that follow.  The
globals are announced in registration order.

Returns the new REGISTRY resource."
  (let ((client (resource-client display)))
    (let ((registry (allocate-resource client
                                       (resolve-interface "wl_registry")
                                       :version 1
                                       :class 'registry)))
      (dolist (global (display-globals (client-display client)))
        (wl-registry.global registry
                            (global-name global)
                            (global-interface global)
                            (global-version global)))
      registry)))

(defmethod wl-display.sync ((display display-resource))
  "Queue a wl_callback for DISPLAY's connection and return it.

DISPLAY is the wl_display resource.  The callback is created at version 1 and
appended to the client's pending callbacks.  Its done event goes out when the
current batch of requests ends rather than inside this method: SERVICE-CLIENT
runs the pending callbacks after PUMP returns, so every request that arrived in
the same read is handled first.  That ordering is what makes sync a barrier
(docs/protocol-layer.md §5).

Returns the new CALLBACK resource."
  (let* ((client (resource-client display))
         (callback (allocate-resource client
                                      (resolve-interface "wl_callback")
                                      :version 1
                                      :class 'callback)))
    (setf (client-pending-callbacks client)
          (append (client-pending-callbacks client) (list callback)))
    callback))

;;; ---------------------------------------------------------------------------
;;; wl_registry
;;; ---------------------------------------------------------------------------

(defmethod wl-registry.bind ((registry registry) name interface version)
  "Bind global NAME of INTERFACE at VERSION and return the new resource.

REGISTRY is the wl_registry the request arrived on, NAME the numeric name the
server gave the global, INTERFACE the interface string the client sent, and
VERSION the interface version it wants.  The wire carries four arguments,
(name, interface, version, id), where the XML documents only (name, id): the
server needs the interface string and the version to pick the resource class and
to know which requests are legal on the bound object, and libwayland sends the
same four (docs/protocol-layer.md §8).

The global's resource class is instantiated at VERSION under the client-chosen
id, and the global's bind function, when it has one, is called with the new
resource to send the interface's initial events.

Each failure below is the client's fault and signals a protocol error on the
registry's id, which ends the connection with wl_display.error:

  * no global with that name                       -> invalid_object
  * INTERFACE is not the global's interface        -> invalid_object
  * VERSION outside 1..the global's version        -> invalid_object

An id that is in use, or outside the client's range, is caught by the dispatch
layer before this method runs.

Returns the new resource."
  (let* ((client (resource-client registry))
         (display (client-display client))
         (object-id (resource-id registry))
         (global (find-global display name)))
    (unless global
      (protocol-error client object-id +error-invalid-object+
                      "no global with name ~D" name))
    (unless (string= interface (global-interface global))
      (protocol-error client object-id +error-invalid-object+
                      "global ~D is ~A, not ~A"
                      name (global-interface global) interface))
    (unless (<= 1 version (global-version global))
      (protocol-error client object-id +error-invalid-object+
                      "cannot bind ~A at version ~D; this server offers 1..~D"
                      interface version (global-version global)))
    (let ((resource (allocate-resource client
                                       (resolve-interface interface)
                                       :version version
                                       :class (global-resource-class global))))
      (when (global-bind-function global)
        (funcall (global-bind-function global) resource))
      resource)))

;;; ---------------------------------------------------------------------------
;;; Destructors
;;; ---------------------------------------------------------------------------

;; The release requests of the two globals the demo offers do the one thing left
;; to do: DESTROY-RESOURCE unlinks the id, recycles it, and sends the
;; wl_display.delete_id that tells the client it may reuse it.

(defmethod wl-compositor.release ((compositor compositor))
  (destroy-resource compositor))

(defmethod wl-output.release ((output output))
  (destroy-resource output))
