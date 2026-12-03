;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Inbound dispatch: an octet stream becomes a resource, a request and its
;;;; arguments, and then a call on a request method.
;;;;
;;;; This is the inverse of the client's encoder.  It carries the server's share
;;;; of the protocol robustness checklist (docs/protocol-layer.md §9), and every
;;;; item below is a wl_display.error followed by a disconnect, never a Lisp
;;;; condition escaping into the event loop:
;;;;
;;;;   * unknown object id                            -> invalid_object
;;;;   * no request at that opcode                    -> invalid_method
;;;;   * request's since-version above the resource's -> invalid_method
;;;;   * new_id out of range or in use                -> invalid_object
;;;;   * argument naming a missing object             -> invalid_object
;;;;   * octets left over afterwards                  -> invalid_method
;;;;   * no method specialised on the resource        -> implementation
;;;;
;;;; The last case is reported to the client as `implementation' and disconnects
;;;; it: a compositor is expected to implement the requests of the interfaces it
;;;; advertises, so an unclaimed request is a gap in the server.

(in-package #:wayland.server)

(defun dispatch-message (client object-id opcode reader)
  "Dispatch one decoded message from CLIENT.

OBJECT-ID names the target resource and OPCODE the request; READER supplies the
arguments.  An unknown id, an opcode the interface does not declare, and a
request newer than the resource's version are all rejected before a single
argument is read.  Returns the value of the request method that handled the
message.  A malformed message signals a WL-PROTOCOL-ERROR, which the connection
layer turns into a wl_display.error, a flush and a disconnect."
  (let ((resource (object-table-ref (client-objects client) object-id)))
    (unless resource
      (protocol-error client object-id +error-invalid-object+
                      "no object with id ~D" object-id))
    (let* ((interface (resource-interface resource))
           (request (request-at-opcode interface opcode)))
      (unless request
        (protocol-error client object-id +error-invalid-method+
                        "~A has no request with opcode ~D"
                        (interface-name interface) opcode))
      (when (> (message-since request) (resource-version resource))
        (protocol-error client object-id +error-invalid-method+
                        "~A.~A needs version ~D, but this object is version ~D"
                        (interface-name interface)
                        (message-name request)
                        (message-since request)
                        (resource-version resource)))
      ;; A decode failure is the *request's* fault, so the error names the
      ;; interface and the request; that is the difference between a usable trace
      ;; and a puzzle.
      (handler-case
          (call-request client resource request reader)
        (wayland.wire:wire-error (condition)
          (protocol-error client (resource-id resource) +error-invalid-method+
                          "malformed ~A.~A: ~A"
                          (interface-name interface)
                          (message-name request)
                          condition))))))

(defun call-request (client resource request reader)
  "Decode REQUEST's arguments from READER and call its method on RESOURCE.

Arguments are read in wire order under the schema's types, and every octet of
the message must belong to an argument: leftovers mean the client encoded
something else, and they are reported as invalid_method before the method runs.

The new_id arguments are not values.  They are collected separately, in wire
order, and published for the method to claim with ALLOCATE-RESOURCE; the list is
cleared on the way out.  A method that leaves an id unclaimed has failed to
create an object the client was promised, so that is an internal error.

Returns the value of the request method."
  (let ((arguments '())
        (new-ids '()))
    (dolist (argument (message-args request))
      (if (eq (arg-type argument) :new-id)
          (push (read-new-id client argument reader) new-ids)
          (push (decode-request-argument client argument reader) arguments)))
    (unless (reader-done-p reader)
      (protocol-error client (resource-id resource) +error-invalid-method+
                      "~A carries ~D octet~:P after its arguments"
                      (message-name request) (reader-remaining reader)))
    (let ((arguments (nreverse arguments))
          (function (handler-function request)))
      (unless (and function
                   (compute-applicable-methods function (cons resource arguments)))
        (protocol-error client (resource-id resource) +error-implementation+
                        "~A.~A is not implemented by this compositor"
                        (interface-name (resource-interface resource))
                        (message-name request)))
      ;; Published in wire order, for the handler to claim through
      ;; ALLOCATE-RESOURCE.
      (setf (client-pending-new-ids client) (nreverse new-ids))
      (unwind-protect
           (progn
             (apply function resource arguments)
             (when (client-pending-new-ids client)
               (error 'internal-error
                      :client client
                      :detail (format nil "~A.~A did not create its new id"
                                      (interface-name (resource-interface resource))
                                      (message-name request)))))
        (setf (client-pending-new-ids client) nil)))))

;;; ---------------------------------------------------------------------------
;;; Arguments
;;; ---------------------------------------------------------------------------

(defun read-new-id (client argument reader)
  "Read the new_id the client chose for ARGUMENT and validate it.

The id must lie inside the client range and must not already be in the client's
object table.  Both failures are reported on wl_display, object 1, because the
id belongs to no object yet.  Returns the id.  It is not installed in the object
table here; the request method claims it later through ALLOCATE-RESOURCE."
  (let ((id (read-uint reader)))
    (unless (client-id-p id)
      (protocol-error client 1 +error-invalid-object+
                      "new id ~D for ~A is outside the client range (~D..~D)"
                      id (arg-name argument) +first-client-id+ +client-id-max+))
    (when (object-table-ref (client-objects client) id)
      (protocol-error client 1 +error-invalid-object+
                      "new id ~D for ~A is already in use"
                      id (arg-name argument)))
    id))

(defun decode-request-argument (client argument reader)
  "Decode and validate one request argument from READER.

The type and the nullability come from ARGUMENT, the schema entry, so a null
object is accepted only where the protocol declares it nullable.  An object
argument carrying an id resolves to the resource the client named.

Returns the decoded value: a number, a string, an array, a file descriptor, a
resource or NIL.  A null where the protocol requires an object, and an id with
no resource behind it, are both invalid_object errors.  new_id arguments never
reach here; CALL-REQUEST collects them instead."
  (ecase (arg-type argument)
    (:int (read-int reader))
    (:uint (read-uint reader))
    (:fixed (read-fixed reader))
    (:string (read-string reader))
    (:array (read-array reader))
    (:fd (read-fd reader))
    (:new-id
     ;; A new_id is not a parameter: CALL-REQUEST collects it and the request
     ;; method claims it.
     (error 'internal-error
            :client client
            :detail (format nil "new_id argument ~A reached the value decoder"
                            (arg-name argument))))
    (:object
     (let ((id (read-object reader)))
       (cond
         ((null id)
          (unless (arg-allow-null argument)
            (protocol-error client nil +error-invalid-object+
                            "argument ~A is null, and the protocol says non-null"
                            (arg-name argument)))
          nil)
         (t
          (or (object-table-ref (client-objects client) id)
              (protocol-error client id +error-invalid-object+
                              "argument ~A names object ~D, which does not exist"
                              (arg-name argument) id))))))))
