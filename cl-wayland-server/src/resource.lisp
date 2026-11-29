;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Resource lifetime.
;;;;
;;;; A resource is born either from a client's new_id (the client chose the id)
;;;; or from the server's own range, and dies exactly once.  The three things
;;;; that must happen together are (docs/protocol-layer.md §3, §8):
;;;;
;;;;   1. the id leaves the client's object table, so a later request on it is
;;;;      invalid_object rather than a use-after-free;
;;;;   2. a client-chosen id goes back into circulation, and the client is told
;;;;      with wl_display.delete_id;
;;;;   3. a server-chosen id does *not* get a delete_id: it was never the
;;;;      client's to reuse.

(in-package #:wayland.server)

;;; ---------------------------------------------------------------------------
;;; Creating
;;; ---------------------------------------------------------------------------

(defun make-resource (client id interface &key (version 1) (class 'resource)
                                             destroy-function)
  "Create the resource for ID and install it in CLIENT's table.

INTERFACE is a WL-INTERFACE (the schema), not a string, so that a resource can
never exist whose opcodes are unknown."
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
    ;; Newest first; TEARDOWN-CLIENT walks this list in order, which is
    ;; therefore reverse creation order (docs/architecture.md §7).
    (push resource (client-resources client))
    resource))

(defun allocate-resource (client interface &key (version 1) (class 'resource)
                                               destroy-function)
  "Create the resource for the new_id the request being dispatched named.

This is how a compositor's request method gets the object the wire asked for
(D15): the id came from the client, the dispatch layer stashed it, and the
handler claims it here."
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
  "The next new_id of the request being dispatched, without consuming it."
  (first (client-pending-new-ids client)))

(defun take-new-id (client)
  "Consume the next new_id of the request being dispatched."
  (pop (client-pending-new-ids client)))

;;; ---------------------------------------------------------------------------
;;; Destroying
;;; ---------------------------------------------------------------------------

(defun destroy-resource (resource)
  "Destroy RESOURCE: unlink the id, recycle it, tell the client.  Idempotent."
  (unless (resource-destroyed-p resource)
    (setf (resource-destroyed-p resource) t)
    (let* ((client (resource-client resource))
           (id (resource-id resource)))
      (object-table-remove (client-objects client) id)
      ;; And out of the client's creation-ordered list: TEARDOWN-CLIENT walks it, and
      ;; a list that only ever grows is a leak that looks like a lifetime bug -- every
      ;; wl_callback a client asks for (one per frame, 60 a second for an animating
      ;; client) stayed alive until the connection ended (D85).  The removal is O(n)
      ;; on a list of *live* resources, which is what the number of objects a client
      ;; holds at once is; the list this used to be was the number it ever created.
      (setf (client-resources client)
            (delete resource (client-resources client) :test #'eq))
      ;; Only a client-chosen id is recyclable, and only a live client needs to
      ;; hear about it: on teardown there is nobody left to reuse it.
      (if (client-id-p id)
          (progn
            (release-client-id (client-objects client) id)
            (unless (client-closed-p client)
              (let ((display (client-display-resource client)))
                (when (and display (not (resource-destroyed-p display)))
                  ;; delete_id after the destructor has been fully processed, and
                  ;; before any event that could reuse the id (docs/protocol-layer.md §8).
                  (wl-display.delete-id display id)))))
          ;; A server-chosen id was never the client's to reuse, but it is the
          ;; *server's* to reuse: a buffer the server created for `created'
          ;; allocates one per buffer, and a client at 60 frames a second would
          ;; exhaust the server range in hours if those were never recycled.
          (release-server-id (client-objects client) id))
      ;; Foreign memory or descriptors attached to the resource go last, after
      ;; the id is unusable: nothing may reach the object again.
      (let ((destroy (resource-destroy-function resource)))
        (when destroy
          (funcall destroy resource)))))
  t)

;;; ---------------------------------------------------------------------------
;;; Encoding an event argument that names an object
;;; ---------------------------------------------------------------------------

(defun resource-id-of (value)
  "A resource, or a raw id, as the u32 the wire wants (NIL stays null)."
  (etypecase value
    (null nil)
    (resource (resource-id value))
    (integer (if (zerop value) nil value))))
