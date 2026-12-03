;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Object tables and the two id namespaces.
;;;;
;;;; Every Wayland connection, at either end, is a table from object id to
;;;; object, plus an allocator for the ids not yet in use.  The ranges follow
;;;; docs/protocol-layer.md §3:
;;;;
;;;;   id 1            wl_display, always, on both ends
;;;;   2..0xFEFFFFFF   the client allocates; the server only records
;;;;   0xFF000000..    the server allocates, for objects it creates without a
;;;;                   client-supplied new_id (wl_data_offer, wl_callback, and
;;;;                   the keyboard and pointer objects)
;;;;
;;;; Allocation returns the lowest free id, so a trace of this code reads in
;;;; ascending numeric order.  Which free id a client picks is invisible to the
;;;; peer, so a readable order costs nothing.
;;;;
;;;; This file is deliberately ignorant of *what* the objects are: wayland.client
;;;; stores proxies here, wayland.server stores resources.  It also does not know
;;;; about destruction: who sends wl_display.delete_id, and when, is the
;;;; dispatch layer's business, because it differs between the two directions.

(in-package #:wayland.object)

;;; ---------------------------------------------------------------------------
;;; The id namespaces
;;; ---------------------------------------------------------------------------

(defconstant +first-client-id+ 2
  "The first id a client may allocate.  Id 1 is always wl_display, which
neither side allocates.")

(defconstant +client-id-max+ #xFEFFFFFF
  "The last id a client may allocate.  The server's range starts above it.")

(defconstant +first-server-id+ #xFF000000
  "The first id only a server may allocate, for objects the client did not
name.")

(defconstant +max-id+ #xFFFFFFFF
  "The last id on the wire: the id field is 32 bits, so this ends both ranges.")

(defun client-id-p (id)
  "True when ID is an integer inside the client range.

The range runs from +FIRST-CLIENT-ID+ (2) through +CLIENT-ID-MAX+.  Returns a
boolean; ids 0 and 1, every server id, and every non-integer answer NIL."
  (and (integerp id) (<= +first-client-id+ id +client-id-max+)))

;; True when ID is an integer inside the server range, +FIRST-SERVER-ID+ through
;; +MAX-ID+.  Like CLIENT-ID-P it answers NIL rather than signalling.
(defun server-id-p (id)
  (and (integerp id) (<= +first-server-id+ id +max-id+)))

;;; ---------------------------------------------------------------------------
;;; Conditions
;;; ---------------------------------------------------------------------------

;; Signalled when an allocator finds its range full.  The LIMIT slot holds the
;; first id past the end of the range, one more than the last usable id, and is
;; what the report prints; ID-SPACE-EXHAUSTED-LIMIT reads it.  Only a peer that
;; ignores wl_display.delete_id can exhaust the client range, which is what the
;; report is talking about.
(define-condition id-space-exhausted (error)
  ((limit :initarg :limit :reader id-space-exhausted-limit))
  (:report (lambda (condition stream)
             (format stream
                     "no free object id left below ~D; the peer is leaking ids"
                     (id-space-exhausted-limit condition)))))

;;; ---------------------------------------------------------------------------
;;; The table
;;; ---------------------------------------------------------------------------

;; A table maps ids to objects and remembers where each id namespace stands.
;; OBJECTS holds the registered objects.  CLIENT-NEXT-ID and SERVER-NEXT-ID are
;; the counters for ids never handed out yet; CLIENT-FREE-IDS and
;; SERVER-FREE-IDS hold released ids in ascending order, so the next allocation
;; can take the lowest one.  Construct with MAKE-OBJECT-TABLE;
;; %MAKE-OBJECT-TABLE is its private constructor.
(defstruct (object-table (:constructor %make-object-table))
  (objects (make-hash-table :test #'eql) :type hash-table)
  (client-next-id +first-client-id+ :type fixnum)
  ;; Ascending, so an allocation takes the lowest free id and a trace reads in
  ;; numeric order.  The peer cannot see which free id was chosen.
  (client-free-ids nil)
  (server-next-id +first-server-id+ :type fixnum)
  (server-free-ids nil))

(defun make-object-table ()
  "Return a new, empty object table.

A table holds the objects of one connection together with the allocator state
for its ids: the server keeps one per client connection, and a client keeps one
for its connection.  Returns the table."
  (%make-object-table))

(defun object-table-ref (table id)
  "The object registered under ID in TABLE, or NIL when ID is not present.

Id 0 is the wire's null object and is never a key, so NIL unambiguously means
'no such object' rather than a stored NIL."
  (gethash id (object-table-objects table)))

(defun object-table-set (table id object)
  "Register OBJECT under ID in TABLE and return OBJECT.

Signals an error when ID is already in use.  The dispatch layer validates a new
id before it reaches here, so a clash means the caller lost track of an object.
The id itself is not range-checked; keeping the two namespaces straight is the
allocators' job."
  (let ((objects (object-table-objects table)))
    (when (gethash id objects)
      (error "object id ~D is already in use in this table" id))
    (setf (gethash id objects) object)))

(defun object-table-remove (table id)
  "Remove ID from TABLE and return the object that was there, or NIL when ID was
absent.

Dropping the id does not recycle it; pass it to RELEASE-CLIENT-ID or
RELEASE-SERVER-ID for that."
  (let ((objects (object-table-objects table)))
    (multiple-value-bind (object present-p) (gethash id objects)
      (when present-p
        (remhash id objects))
      object)))

;; The number of objects currently registered in TABLE.
(defun object-table-count (table)
  (hash-table-count (object-table-objects table)))

(defun object-table-ids (table)
  "Every id in TABLE, in ascending order.

For diagnostics and tests; dispatch looks an object up by id instead of
scanning.  Collecting the keys and sorting them costs O(n log n), so keep it
off the hot path."
  (sort (loop for id being the hash-keys of (object-table-objects table)
              collect id)
        #'<))

;;; ---------------------------------------------------------------------------
;;; The client half
;;; ---------------------------------------------------------------------------

(defun allocate-client-id (table)
  "Allocate the lowest free client id from TABLE and return it.

A released id from the free list is chosen ahead of the counter, so ids freed by
wl_display.delete_id get refilled first.  The id is not registered in the table;
the caller stores its object with OBJECT-TABLE-SET.  Signals ID-SPACE-EXHAUSTED
when the client range has no id left."
  (if (object-table-client-free-ids table)
      (pop (object-table-client-free-ids table))
      (let ((id (object-table-client-next-id table)))
        (when (> id +client-id-max+)
          (error 'id-space-exhausted :limit (1+ +client-id-max+)))
        (setf (object-table-client-next-id table) (1+ id))
        id)))

(defun release-client-id (table id)
  "Return ID to TABLE's client free list and return ID.

Ids outside the client range are ignored: a server-chosen id is not the client's
to reuse, and that range check is what keeps the two namespaces from colliding
even when a caller asks.  The free list stays ascending so the next allocation
takes the lowest free id, and releasing the same id twice leaves one copy."
  (when (client-id-p id)
    (let ((free (object-table-client-free-ids table)))
      (unless (member id free)
        (setf (object-table-client-free-ids table)
              (merge 'list (list id) free #'<)))))
  id)

;;; ---------------------------------------------------------------------------
;;; The server half
;;; ---------------------------------------------------------------------------

(defun allocate-server-id (table)
  "Allocate the lowest free server id from TABLE and return it.

The server uses this for objects the client did not name, so no
wl_display.delete_id follows their destruction.  As with ALLOCATE-CLIENT-ID a
released id is preferred over the counter, and the id is registered by the
caller.  Signals ID-SPACE-EXHAUSTED when the server range is full."
  (if (object-table-server-free-ids table)
      (pop (object-table-server-free-ids table))
      (let ((id (object-table-server-next-id table)))
        (when (> id +max-id+)
          (error 'id-space-exhausted :limit (1+ +max-id+)))
        (setf (object-table-server-next-id table) (1+ id))
        id)))

;; Return ID to TABLE's server free list and return ID.  Ids outside the server
;; range are ignored, mirroring RELEASE-CLIENT-ID, and a repeated release leaves
;; one entry.
(defun release-server-id (table id)
  (when (server-id-p id)
    (let ((free (object-table-server-free-ids table)))
      (unless (member id free)
        (setf (object-table-server-free-ids table)
              (merge 'list (list id) free #'<)))))
  id)
