;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Proxies: the client's objects, its id range, and the wire codec for
;;;; requests and events.
;;;;
;;;; A proxy is the client-side handle for an object that lives on the server.
;;;; Most ids are the client's to choose, allocate and reuse: they start at 2
;;;; (1 is wl_display), run to +CLIENT-ID-MAX+, and come back into circulation
;;;; when the server sends wl_display.delete_id (docs/protocol-layer.md §3).
;;;; An object the server creates without a client-supplied new_id carries a
;;;; server-chosen id, and DECODE-ARGUMENT registers it when the event arrives.
;;;;
;;;; The schema says what the bytes are; ENCODE-ARGUMENT turns Lisp values into
;;;; them and DECODE-ARGUMENT turns them back, checking the promises the wire
;;;; itself cannot enforce.

(in-package #:wayland.client)

;;; ---------------------------------------------------------------------------
;;; Conditions
;;; ---------------------------------------------------------------------------

(define-condition client-error (error)
  ((detail :initarg :detail :initform nil :reader client-error-detail))
  (:report (lambda (condition stream)
             (format stream "wayland client error~@[: ~A~]"
                     (client-error-detail condition)))))

(define-condition connection-failed (client-error)
  ((path :initarg :path :reader connection-failed-path)
   (cause :initarg :cause :reader connection-failed-cause))
  (:report (lambda (condition stream)
             (format stream "cannot connect to ~A: ~A"
                     (connection-failed-path condition)
                     (connection-failed-cause condition)))))

(define-condition protocol-error (client-error)
  ((interface :initarg :interface :initform nil :reader protocol-error-interface)
   (message :initarg :message :initform nil :reader protocol-error-message))
  (:report (lambda (condition stream)
             (format stream "protocol mismatch~@[ on ~A~]~@[: ~A~]"
                     (protocol-error-interface condition)
                     (protocol-error-message condition)))))

(define-condition display-error (client-error)
  ((object-id :initarg :object-id :reader display-error-object-id)
   (code :initarg :code :reader display-error-code)
   (message :initarg :message :reader display-error-message))
  (:report (lambda (condition stream)
             (format stream "compositor reported a protocol error: object ~D, code ~D: ~A"
                     (display-error-object-id condition)
                     (display-error-code condition)
                     (display-error-message condition)))))

(define-condition unknown-object (client-error)
  ((id :initarg :id :reader unknown-object-id)
   (opcode :initarg :opcode :initform nil :reader unknown-object-opcode))
  (:report (lambda (condition stream)
             (format stream
                     "event for object id ~D, which this client does not have~@[ (opcode ~D)~]"
                     (unknown-object-id condition)
                     (unknown-object-opcode condition)))))

(define-condition unknown-message (protocol-error) ())

(define-condition id-exhausted (client-error) ()
  (:report (lambda (condition stream)
             (declare (ignore condition))
             (format stream
                     "the client id range (2 .. ~D) is exhausted; the server never sent delete_id"
                     +client-id-max+))))

(define-condition destroyed-proxy (client-error)
  ((object :initarg :object :reader destroyed-proxy-object))
  (:report (lambda (condition stream)
             (format stream "object ~D (~A) was destroyed by the server"
                     (proxy-id (destroyed-proxy-object condition))
                     (interface-name (proxy-interface (destroyed-proxy-object condition)))))))

(define-condition roundtrip-timeout (client-error)
  ((seconds :initarg :seconds :reader roundtrip-timeout-seconds))
  (:report (lambda (condition stream)
             (format stream "no reply to the sync within ~,3F s"
                     (roundtrip-timeout-seconds condition)))))

;;; ---------------------------------------------------------------------------
;;; Which Lisp class speaks for an interface
;;; ---------------------------------------------------------------------------
;;
;; A bound global is a PROXY unless some client module says otherwise:
;; wl_surface has state and methods, wl_shm does not.  The table is keyed by
;; wire name, and a module registers itself at load time.  The schema cannot
;; generate the class per interface, because a class is behaviour and the
;; schema is only data.

(defvar *proxy-classes* (make-hash-table :test #'equal)
  "Maps a wire interface name to the class REGISTER-PROXY instantiates.

An interface with no entry here gets PROXY.  REGISTER-PROXY-CLASS normalises a
name or a WL-INTERFACE into the key this table expects.")

(defun register-proxy-class (interface class)
  "Make proxies for INTERFACE be instances of CLASS.

INTERFACE is an interface name, a symbol or a WL-INTERFACE, and CLASS is the
class REGISTER-PROXY instantiates for it from now on; proxies already built keep
their own class.  Returns CLASS."
  (setf (gethash (interface-name (ensure-interface interface)) *proxy-classes*) class)
  class)

(defun proxy-class-for (interface)
  "The class a proxy for INTERFACE is built from.

INTERFACE is a name, a symbol or a WL-INTERFACE.  Returns the class registered
by REGISTER-PROXY-CLASS, or PROXY when nothing is registered."
  (gethash (interface-name (ensure-interface interface)) *proxy-classes* 'proxy))

;;; ---------------------------------------------------------------------------
;;; The proxy
;;; ---------------------------------------------------------------------------

(defclass proxy ()
  ((display :initarg :display :initform nil :accessor proxy-display)
   (id :initarg :id :reader proxy-id)
   (interface :initarg :interface :reader proxy-interface)
   (version :initarg :version :initform 1 :reader proxy-version)
   ;; Handlers called as (HOOK EVENT-KEYWORD &rest ARGS); push onto this list.
   (hooks :initarg :hooks :initform nil :accessor proxy-hooks)
   (destroyed-p :initform nil :accessor proxy-destroyed-p))
  (:documentation
   "A client-side object, the Lisp stand-in for something on the server.

ID is the object's id and INTERFACE its WL-INTERFACE; both are fixed at
creation, and ID is what goes on the wire.  DISPLAY is the connection that owns
the object.  VERSION is the interface version the proxy speaks, set when the
proxy is created.  HOOKS is the list of event handlers called as
(HOOK EVENT-KEYWORD &rest ARGS); push onto it.  DESTROYED-P is set when the
server has deleted the object, after which CHECK-LIVE refuses to use it.

Subclass it to give an interface behaviour and register the class with
REGISTER-PROXY-CLASS.  The schema still owns the wire, so a subclass adds state
and methods, not message layout."))

(defun object-for-id (display id)
  "The proxy registered under ID on DISPLAY, or NIL.

NIL means no such object: id 0 is the wire's null object and is never a key."
  (object-table-ref (display-objects display) id))

(defun clamp-version (interface version)
  "The version to speak: VERSION forced into 1 .. the interface's maximum.

libwayland keeps whatever the client asked for and refuses anything above the
interface's own maximum; clamping instead lets a client written against newer
XML run against an older compositor.  INTERFACE is a name, a symbol or a
WL-INTERFACE.  Signals CLIENT-ERROR when VERSION is not a positive integer."
  (unless (and (integerp version) (plusp version))
    (error 'client-error
           :detail (format nil "interface version must be a positive integer, got ~S"
                           version)))
  (min version (interface-version interface)))

(defun ensure-interface (designator)
  "The WL-INTERFACE named by DESIGNATOR, which may already be one.

A WL-INTERFACE is returned as is; a name or a symbol is resolved against the
protocol schema."
  (if (typep designator 'wl-interface)
      designator
      (resolve-interface designator)))

(defun register-proxy (display id interface &key (version 1) class)
  "Install a proxy on DISPLAY for ID and return it.

INTERFACE is a name, a symbol or a WL-INTERFACE, and CLASS the class to
instantiate, defaulting to PROXY-CLASS-FOR of that interface so a server-chosen
wl_pointer becomes a POINTER.  VERSION defaults to 1.

An id the server introduced (wl_data_device.data_offer, for example) carries no
negotiated version anywhere on the wire; DECODE-ARGUMENT passes the interface's
own maximum, which the server cannot exceed either.  The proxy is recorded in
the display's object table, so OBJECT-FOR-ID finds it."
  (let* ((interface (ensure-interface interface))
         (class (or class (proxy-class-for interface)))
         (object (make-instance class
                                :display display
                                :id id
                                :interface interface
                                :version version)))
    (object-table-set (display-objects display) id object)
    object))

(defun allocate-id (display)
  "The lowest free client id on DISPLAY: a released one first, else the counter.

Signals ID-EXHAUSTED when the client range is used up, which means the server
stopped sending delete_id."
  (handler-case
      (allocate-client-id (display-objects display))
    (wayland.object:id-space-exhausted ()
      (error 'id-exhausted))))

(defun check-live (object)
  "Signal DESTROYED-PROXY unless OBJECT is still usable, and return OBJECT.

Request methods call this before allocating an id, so a call on a dead proxy
cannot leave a proxy behind in the table for an id the server has already
reused."
  (when (proxy-destroyed-p object)
    (error 'destroyed-proxy :object object))
  object)

(defun allocate-proxy (display interface &key (version 1) class)
  "Create a proxy for INTERFACE on DISPLAY under a freshly allocated client id.

INTERFACE is a name, a symbol or a WL-INTERFACE; VERSION is clamped by
CLAMP-VERSION to the interface's range; CLASS defaults to PROXY-CLASS-FOR of the
interface.  Returns the new proxy, which is also in the display's object table.
Signals ID-EXHAUSTED when no client id is free."
  (let* ((interface (ensure-interface interface))
         (version (clamp-version interface version))
         (id (allocate-id display)))
    (register-proxy display id interface :version version :class class)))

(defun release-object (display id)
  "Forget the proxy for ID on DISPLAY and offer the id for reuse.

Returns the forgotten proxy, or NIL when no object had that id.  The proxy is
marked destroyed, so later requests through it signal DESTROYED-PROXY.

Called on wl_display.delete_id, which the server sends after it has destroyed
an object the client created; after that event nothing may arrive for the id
again."
  (let ((object (object-table-remove (display-objects display) id)))
    (when object
      (setf (proxy-destroyed-p object) t)
      ;; Only the client's half is recyclable; RELEASE-CLIENT-ID checks the
      ;; range itself, so a server-chosen id can never collide with ours.
      (release-client-id (display-objects display) id)
      object)))

;;; ---------------------------------------------------------------------------
;;; Looking up request and event specifications
;;; ---------------------------------------------------------------------------
;;
;; The schema holds each interface's requests and events as lists in opcode
;; order, so an opcode is an index.  Both lookups check the bound and signal
;; UNKNOWN-MESSAGE for an opcode the schema does not define, so a message from a
;; peer that speaks a newer protocol version cannot index past the end.

(defun interface-request (interface opcode)
  (let* ((interface (ensure-interface interface))
         (requests (interface-requests interface)))
    (or (and (< opcode (length requests)) (nth opcode requests))
        (error 'unknown-message
               :interface (interface-name interface)
               :message (format nil "no request with opcode ~D" opcode)))))

(defun interface-event (interface opcode)
  (let* ((interface (ensure-interface interface))
         (events (interface-events interface)))
    (or (and (< opcode (length events)) (nth opcode events))
        (error 'unknown-message
               :interface (interface-name interface)
               :message (format nil "no event with opcode ~D" opcode)))))

;;; ---------------------------------------------------------------------------
;;; Encoding a request
;;; ---------------------------------------------------------------------------

(defun encode-argument (buffer argument value)
  "Write VALUE for ARGUMENT into BUFFER, checking what the XML promised.

ARGUMENT is a schema argument description and VALUE the Lisp value the caller
passed.  The checks are the ones the wire cannot make: a null object or string
where the protocol says non-null, and a list that cannot be an octet vector.
Objects are turned into ids by OBJECT-ID-OF, so a proxy, a client buffer and a
raw id all work.

A wrong type here is a client bug, and finding it at the call site beats
diagnosing it from the compositor's error event."
  (let ((type (arg-type argument)))
    (ecase type
      (:int (put-int buffer value))
      (:uint (put-uint buffer value))
      (:fixed (put-fixed buffer value))
      (:string
       (unless (or (stringp value) (and (null value) (arg-allow-null argument)))
         (error 'client-error
                :detail (format nil "argument ~A: ~S is not a string~@[, and null is not allowed here~]"
                                (arg-name argument) value (null value))))
       (put-string buffer value))
      (:object
       (unless (or value (arg-allow-null argument))
         (error 'client-error
                :detail (format nil "argument ~A: null object, but the protocol says non-null"
                                (arg-name argument))))
       (put-object buffer (object-id-of value)))
      (:new-id
       (put-new-id buffer (object-id-of value)))
      (:array
       (put-array buffer (coerce-array value argument)))
      (:fd
       (unless (integerp value)
         (error 'client-error
                :detail (format nil "argument ~A: a file descriptor must be an integer, got ~S"
                                (arg-name argument) value)))
       (put-fd buffer value)))))

(defgeneric object-id-of (value)
  (:documentation
   "The u32 the wire wants, for a proxy or an object standing in for one.

VALUE is a PROXY, a client-side buffer, a raw integer id or NIL; the result is
NIL for NIL and the id otherwise.  A generic function rather than an ETYPECASE,
so a module can teach the encoder about an object it owns: a CLIENT-BUFFER is no
proxy, but attaching it has to put its wl_buffer id on the wire, and the caller
should not have to say so.")
  (:method ((value null)) nil)
  (:method ((value proxy)) (proxy-id value))
  (:method ((value integer)) value))

(defun coerce-array (value argument)
  (etypecase value
    (null nil)
    (vector value)
    (list
     (unless (every (lambda (octet) (typep octet '(unsigned-byte 8))) value)
       (error 'client-error
              :detail (format nil "argument ~A: array elements must be octets, got ~S"
                              (arg-name argument) value)))
     (coerce value '(vector (unsigned-byte 8))))))

(defun send-request (object request &rest arguments)
  "Encode REQUEST on OBJECT with wire ARGUMENTS, including any new_id.

OBJECT is any live proxy, REQUEST a schema message description, and ARGUMENTS
the values for its arguments in order.  The ids for new_id arguments are already
allocated by the caller: the generated request methods in registry.lisp do
that, so the argument list is complete here.

The message is appended to the display's output buffer; FLUSH or ROUNDTRIP sends
it.  Returns REQUEST.  Signals DESTROYED-PROXY when OBJECT is dead and
CLIENT-ERROR when the number of ARGUMENTS does not match the schema."
  (check-live object)
  (let* ((display (proxy-display object))
         (buffer (display-output display))
         (specs (message-args request)))
    (unless (= (length specs) (length arguments))
      (error 'client-error
             :detail (format nil "~A.~A takes ~D argument~:P, got ~D"
                             (interface-name (proxy-interface object))
                             (message-name request)
                             (length specs) (length arguments))))
    (let ((start (begin-message buffer (proxy-id object) (message-opcode request))))
      (loop for spec in specs
            for value in arguments
            do (encode-argument buffer spec value))
      (end-message buffer start))
    request))

;;; ---------------------------------------------------------------------------
;;; Decoding an event
;;; ---------------------------------------------------------------------------

(defun decode-argument (argument display reader)
  "Read one event argument of ARGUMENT from READER.

ARGUMENT is a schema argument description, DISPLAY the connection the event
arrived on, and READER the message reader positioned at the argument.

Object ids become proxies; an id this client does not know (the server may still
reference an object the client has forgotten) is passed through as an integer,
which a hook can inspect.  A new_id becomes a proxy registered under the id the
server chose, at the interface's maximum version, since no version is negotiated
on the wire.  Signals PROTOCOL-ERROR when a new_id argument names no interface."
  (ecase (arg-type argument)
    (:int (read-int reader))
    (:uint (read-uint reader))
    (:fixed (read-fixed reader))
    (:string (read-string reader))
    (:object
     (let ((id (read-object reader)))
       (and id (or (object-for-id display id) id))))
    (:new-id
     ;; The server picked this id, so the object is created here rather than
     ;; allocated; see REGISTER-PROXY for why the version is the maximum.
     (let ((id (read-uint reader)))
       (unless (arg-interface argument)
         (error 'protocol-error
                :interface nil
                :message (format nil "event argument ~A is a new_id with no interface"
                                 (arg-name argument))))
       (register-proxy display id (arg-interface argument)
                       :version (interface-version
                                 (resolve-interface (arg-interface argument))))))
    (:array (read-array reader))
    (:fd (read-fd reader))))
