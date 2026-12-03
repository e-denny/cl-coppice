;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Resource lifetime: creating a protocol object, and destroying it exactly
;;;; once.
;;;;
;;;; A resource is born either from a client's new_id (the client chose the id)
;;;; or from the server's own range (the server chose it and names it in an
;;;; event).  DESTROY-RESOURCE is the single way out, and three things happen
;;;; together there (docs/protocol-layer.md §3, §8):
;;;;
;;;;   1. the id leaves the client's object table, so a later request on it is
;;;;      invalid_object rather than a use-after-free;
;;;;   2. a client-chosen id goes back into circulation, and the client is told
;;;;      with wl_display.delete_id so it knows it may reuse the id;
;;;;   3. a server-chosen id gets no delete_id: it was never the client's to
;;;;      reuse, and it returns to the server's own range instead.
;;;;
;;;; The destroy function runs last, once nothing can reach the object again.

(in-package #:wayland.server)

;;; ---------------------------------------------------------------------------
;;; Creating
;;; ---------------------------------------------------------------------------

(defun make-resource (client id interface &key (version 1) (class 'resource)
                                             destroy-function)
  "Create the resource for ID and install it in CLIENT's table.

CLIENT is the connection that owns the object, ID the id it is named by, and
INTERFACE a WL-INTERFACE (the schema), not a string, so that a resource can
never exist whose opcodes are unknown.  VERSION is the version the client bound
and decides which requests are legal on the object.  CLASS is the resource
subclass to instantiate and DESTROY-FUNCTION, when given, is called with the
resource at destruction to release whatever foreign memory it owns.

Signals INTERNAL-ERROR when ID is already in use, which is a bug in the caller
and not something a client can provoke.  Returns the new resource."
  (when (object-table-ref (client-objects client) id)
    (error 'internal-error
           :client client
           :detail (format nil "object id ~D is already in use" id)))
  (let ((resource (make-instance class
                                 :client client
                                 :id id
                                 :interface interface
                                 :version version
                                 :destroy-function destroy-function)))
    (object-table-set (client-objects client) id resource)
    ;; Newest first, so TEARDOWN-CLIENT, which walks the list in order, destroys
    ;; resources in reverse creation order (docs/architecture.md §7).
    (push resource (client-resources client))
    resource))

(defun allocate-resource (client interface &key (version 1) (class 'resource)
                                               destroy-function)
  "Create the resource for the new_id the request being dispatched named.

This is how a request method gets the object the wire asked for: the id came
from the client, the dispatch layer validated it and stashed it on CLIENT, and
the handler claims it here.  INTERFACE is the schema object for the new
resource, VERSION the version it is created at, CLASS the resource subclass to
instantiate, and DESTROY-FUNCTION the function run when the resource dies.

Signals INTERNAL-ERROR when the request carried no new_id, or when the id is
already in use.  Returns the new resource."
  (let ((id (take-new-id client)))
    (unless id
      (error 'internal-error
             :client client
             :detail "a request with no new_id tried to allocate a resource"))
    (make-resource client id interface :version version :class class
                   :destroy-function destroy-function)))

;;; ---------------------------------------------------------------------------
;;; The id the current request carries
;;; ---------------------------------------------------------------------------

(defun pending-new-id (client)
  "Return the next new_id of the request being dispatched without consuming it.

CLIENT is the connection being dispatched.  Returns NIL when the request
carried no unclaimed id."
  (first (client-pending-new-ids client)))

(defun take-new-id (client)
  "Consume the next new_id of the request being dispatched and return it.

CLIENT is the connection being dispatched.  Returns NIL when the request
carried no unclaimed id, which means a handler asked for one too many times."
  (pop (client-pending-new-ids client)))

;;; ---------------------------------------------------------------------------
;;; Destroying
;;; ---------------------------------------------------------------------------

(defun destroy-resource (resource)
  "Destroy RESOURCE: unlink the id, recycle it, tell the client.  Returns T.

RESOURCE is the object to destroy.  Its id leaves the client's object table and
the resource leaves the client's creation-ordered list, so a later request on
the id is invalid_object.  A client-chosen id is recycled and announced with
wl_display.delete_id unless the client is already closed; a server-chosen id is
recycled into the server's range with no event.  RESOURCE's destroy function
runs last, after the id is unusable, so release code can no longer be reached
through the wire.

Idempotent: a resource that is already destroyed is left alone, and T is
returned either way."
  (unless (resource-destroyed-p resource)
    (setf (resource-destroyed-p resource) t)
    (let* ((client (resource-client resource))
           (id (resource-id resource)))
      (object-table-remove (client-objects client) id)
      ;; The resource also leaves the client's creation-ordered list.  A list
      ;; that only ever grows is a leak that looks like a lifetime bug: every
      ;; wl_callback a client asks for (one per frame, 60 a second for an
      ;; animating client) would stay alive until the connection ended.  The
      ;; removal is O(n) in the list of live resources, which is the number of
      ;; objects a client holds at once, not the number it has ever created.
      (setf (client-resources client)
            (delete resource (client-resources client) :test #'eq))
      ;; Only a client-chosen id is the client's to reuse, and only a live
      ;; client needs to hear about it: on teardown there is nobody left to
      ;; reuse it.
      (if (client-id-p id)
          (progn
            (release-client-id (client-objects client) id)
            (unless (client-closed-p client)
              (let ((display (client-display-resource client)))
                (when (and display (not (resource-destroyed-p display)))
                  ;; delete_id goes out while the destructor request is being
                  ;; processed, and ahead of any event that could reuse the id
                  ;; (docs/protocol-layer.md §8).
                  (wl-display.delete-id display id)))))
          ;; A server-chosen id was never the client's to reuse, but it is the
          ;; server's: wl_data_offer is created by the server, one per selection
          ;; or drag it tells the client about, and a client that runs for days
          ;; would exhaust the server range if those ids were never recycled.
          (release-server-id (client-objects client) id))
      ;; Foreign memory or descriptors attached to the resource go last, after
      ;; the id is unusable, so no wire message can reach the object during
      ;; the release.
      (let ((destroy (resource-destroy-function resource)))
        (when destroy
          (funcall destroy resource)))))
  t)

;;; ---------------------------------------------------------------------------
;;; Encoding an event argument that names an object
;;; ---------------------------------------------------------------------------

(defun resource-id-of (value)
  "Return VALUE as the object id the wire carries, or NIL for a null object.

VALUE is a resource, an integer id, or NIL.  A resource contributes its own id;
an integer contributes itself, except that 0 becomes NIL because the wire
spells a null object as 0."
  (etypecase value
    (null nil)
    (resource (resource-id value))
    (integer (if (zerop value) nil value))))
