;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; cf.dbus: the D-Bus wire protocol, as much of it as a session monitor needs.
;;;;
;;;; logind is a D-Bus service, and nothing in the tree spoke D-Bus until this file.  The
;;;; alternative was a foreign library -- libsystemd's sd-bus or libdbus -- which would put
;;;; a system service behind a dependency the rest of the stack does not carry.  The part
;;;; that matters here is small: authenticate on a Unix socket, send a method call, read
;;;; the reply, and listen for signals.  So it is written down instead of linked.
;;;;
;;;; Four rules shape the encoding, and a peer enforces every one of them:
;;;;
;;;;   1. A header field is a (byte, variant) struct, and every field begins on an 8-byte
;;;;      boundary of the *message* -- not of a buffer holding that field alone.
;;;;   2. The body begins on an 8-byte boundary too, and its declared length is the
;;;;      marshalled length with no trailing padding.  A peer given either wrong hangs up
;;;;      instead of answering.
;;;;   3. Alignment inside the body is relative to the message start; because a body
;;;;      begins 8-aligned, aligning from the body's own start gives the same answer.
;;;;   4. A reply is matched by serial.  The bus pushes NameAcquired as an ordinary signal
;;;;      as soon as Hello returns, so the next message on the socket is not the reply.
;;;;
;;;; Descriptor passing is a separate handshake step and a separate write: the connection
;;;; asks for it before BEGIN, and a message that names a descriptor carries it as
;;;; SCM_RIGHTS ancillary data on the first octets that go out.  The body holds only an
;;;; index into the descriptors the message arrived with.
;;;;
;;;; This is not a general D-Bus binding.  It speaks little-endian, the EXTERNAL
;;;; authentication a local socket needs, the four message types, and the argument types
;;;; a logind subscription uses: string, object path, signature, uint32, boolean and Unix
;;;; descriptor.  Any other type raises an error naming it rather than being guessed at.

(in-package #:cf.dbus)

;;; ---------------------------------------------------------------------------
;;; Constants
;;; ---------------------------------------------------------------------------

(defconstant +little-endian+ #x6c
  "The endianness byte of a little-endian message; big-endian is not implemented.")

(defconstant +protocol-version+ 1)

(defconstant +method-call+ 1)
(defconstant +method-return+ 2)
(defconstant +error-message+ 3)
(defconstant +signal-message+ 4)

(defconstant +field-path+ 1)
(defconstant +field-interface+ 2)
(defconstant +field-member+ 3)
(defconstant +field-error-name+ 4)
(defconstant +field-reply-serial+ 5)
(defconstant +field-destination+ 6)
(defconstant +field-sender+ 7)
(defconstant +field-signature+ 8)

(defconstant +fixed-header-size+ 16
  "The four type bytes, the body length, the serial and the header field array length.")

(defconstant +maximum-message-size+ (* 128 1024 1024))

;;; ---------------------------------------------------------------------------
;;; Conditions
;;; ---------------------------------------------------------------------------

(define-condition dbus-error (error)
  ((operation :initarg :operation :initform nil :reader dbus-error-operation)
   (detail :initarg :detail :initform nil :reader dbus-error-detail))
  (:report (lambda (condition stream)
             (format stream "D-Bus~@[ ~A~] failed~@[: ~A~]"
                     (dbus-error-operation condition)
                     (dbus-error-detail condition)))))

(define-condition dbus-connection-error (dbus-error) ()
  (:documentation
   "The socket to the bus failed, so the connection cannot be used again.

A caller that keeps a monitor does not retry into a broken socket: it closes the
monitor and says so, because a bus connection carries state -- matches, the unique
name -- that a fresh socket would not have."))

(define-condition dbus-connection-closed (dbus-connection-error) ()
  (:documentation
   "The peer closed the connection.  The usual cause is a malformed message, which is
the bus's way of refusing to guess what was meant."))

(define-condition dbus-call-error (dbus-error)
  ((error-name :initarg :error-name :initform nil :reader dbus-call-error-name)
   (message :initarg :message :initform nil :reader dbus-call-error-message))
  (:report (lambda (condition stream)
             (format stream "D-Bus~@[ ~A~] answered with an error~@[ ~A~]~@[: ~A~]"
                     (dbus-error-operation condition)
                     (dbus-call-error-name condition)
                     (dbus-call-error-message condition)))))

;;; ---------------------------------------------------------------------------
;;; Writing octets
;;; ---------------------------------------------------------------------------
;;
;; One writer per message, and every alignment is taken from its current position, so a
;; field or an argument cannot be aligned against the wrong origin.  The vector grows as
;; needed and is copied out when the message is complete.

(defstruct (octet-writer (:constructor %make-octet-writer (octets)))
  (octets nil)
  (fds nil))

(defun make-octet-writer (&optional (capacity 128))
  "A writer with room for CAPACITY octets, growing as more are added."
  (%make-octet-writer (make-array capacity :element-type '(unsigned-byte 8)
                                  :adjustable t :fill-pointer 0)))

(defun writer-position (writer)
  "How many octets WRITER has written."
  (fill-pointer (octet-writer-octets writer)))

(defun writer-octets (writer)
  "WRITER's contents as a fresh simple octet vector."
  (let ((octets (octet-writer-octets writer)))
    (subseq octets 0 (fill-pointer octets))))

(defun writer-byte (writer value)
  "Append VALUE as one octet."
  (vector-push-extend (ldb (byte 8 0) value) (octet-writer-octets writer))
  writer)

(defun writer-pad (writer boundary)
  "Pad WRITER to BOUNDARY octets, counting from the start of the message."
  (let* ((octets (octet-writer-octets writer))
         (padding (mod (- (fill-pointer octets)) boundary)))
    (loop repeat padding
          do (vector-push-extend 0 octets)))
  writer)

(defun writer-uint32 (writer value)
  "Append VALUE as a little-endian uint32, aligned to four octets."
  (writer-pad writer 4)
  (let ((octets (octet-writer-octets writer)))
    (dotimes (index 4)
      (vector-push-extend (ldb (byte 8 (* 8 index)) value) octets)))
  writer)

(defun writer-raw-octets (writer octets)
  "Append OCTETS without any alignment or length prefix."
  (let ((target (octet-writer-octets writer)))
    (loop for octet across octets
          do (vector-push-extend octet target)))
  writer)

(defun writer-string (writer string)
  "Append STRING as a D-Bus string: a uint32 length, the UTF-8 octets and a NUL."
  (writer-pad writer 4)
  (let ((octets (wire:string-to-utf8 string)))
    (writer-uint32 writer (length octets))
    (writer-raw-octets writer octets)
    (writer-byte writer 0))
  writer)

(defun writer-signature (writer signature)
  "Append SIGNATURE as a D-Bus signature: one length byte, the octets and a NUL."
  (let ((octets (wire:string-to-utf8 signature)))
    (when (> (length octets) 255)
      (error 'dbus-error :operation 'encode
                         :detail "a signature is at most 255 octets"))
    (writer-byte writer (length octets))
    (writer-raw-octets writer octets)
    (writer-byte writer 0))
  writer)

(defun writer-fd (writer fd)
  "Append FD to WRITER's descriptor list and write the index that names it.

The body carries an index rather than a descriptor; the descriptor itself travels as
SCM_RIGHTS ancillary data, and the peer pairs them up by order."
  (writer-uint32 writer (length (octet-writer-fds writer)))
  (setf (octet-writer-fds writer)
        (nconc (octet-writer-fds writer) (list fd)))
  writer)

(defun write-argument (writer signature value)
  "Append VALUE to WRITER as the single type named by SIGNATURE.

Supported are \"s\" (string), \"o\" (object path), \"g\" (signature), \"u\" (uint32),
\"b\" (boolean) and \"h\" (Unix descriptor).  For \"h\", VALUE is the descriptor and
WRITER collects it for the send; anything else is an error rather than a guess."
  (cond
    ((string= signature "s") (writer-string writer value))
    ((string= signature "o") (writer-string writer value))
    ((string= signature "g") (writer-signature writer value))
    ((string= signature "u") (writer-uint32 writer value))
    ((string= signature "b") (writer-uint32 writer (if value 1 0)))
    ((string= signature "h") (writer-fd writer value))
    (t (error 'dbus-error :operation 'encode
                          :detail (format nil "argument type ~S is not implemented"
                                          signature))))
  writer)

(defun set-uint32 (octets offset value)
  "Store VALUE as a little-endian uint32 at OFFSET in OCTETS."
  (dotimes (index 4)
    (setf (aref octets (+ offset index)) (ldb (byte 8 (* 8 index)) value)))
  octets)

(defun get-uint32 (octets offset)
  "Read a little-endian uint32 at OFFSET from OCTETS."
  (let ((value 0))
    (dotimes (index 4)
      (setf value (logior value (ash (aref octets (+ offset index)) (* 8 index)))))
    value))

(defun align-up (position boundary)
  "POSITION rounded up to the next multiple of BOUNDARY."
  (+ position (mod (- position) boundary)))

;;; ---------------------------------------------------------------------------
;;; Encoding a message
;;; ---------------------------------------------------------------------------
;;
;; The two lengths cannot be known until their contents are written, so both are written
;; as zero and patched at the end.  Everything between them is written in field-code
;; order, which the specification prefers even though a peer may accept any order.

(defun encode-message (type serial &key path interface member error-name reply-serial
                                        destination signature arguments)
  "Encode one message and return its octets and any descriptors it carries.

TYPE is one of the four message-type constants and SERIAL is the sender's sequence
number.  PATH, INTERFACE, MEMBER and DESTINATION are names; ERROR-NAME and REPLY-SERIAL
belong to an error or a reply.  SIGNATURE is a D-Bus signature and ARGUMENTS its values,
one per signature character, encoded by WRITE-ARGUMENT.  The returned vector is the
message exactly as it goes on the wire: header, 8-byte padding, body, and no padding
after the body.  The second value is the list of descriptors an \"h\" argument named, in
argument order; the caller sends them with the octets and owns them until it does."
  (let ((writer (make-octet-writer 128)))
    (writer-byte writer +little-endian+)
    (writer-byte writer type)
    (writer-byte writer 0)
    (writer-byte writer +protocol-version+)
    (writer-uint32 writer 0)              ; body length, patched below
    (writer-uint32 writer serial)
    (writer-uint32 writer 0)              ; header field array length, patched below
    (let ((fields-start (writer-position writer)))
      (flet ((field (code signature value)
               (writer-pad writer 8)
               (writer-byte writer code)
               (writer-signature writer signature)
               (write-argument writer signature value)))
        (when path (field +field-path+ "o" path))
        (when interface (field +field-interface+ "s" interface))
        (when member (field +field-member+ "s" member))
        (when error-name (field +field-error-name+ "s" error-name))
        (when reply-serial (field +field-reply-serial+ "u" reply-serial))
        (when destination (field +field-destination+ "s" destination))
        (when signature (field +field-signature+ "g" signature)))
      (let ((field-length (- (writer-position writer) fields-start)))
        (writer-pad writer 8)
        (let ((body-start (writer-position writer)))
          (loop for index from 0 below (length signature)
                for argument in arguments
                do (write-argument writer (subseq signature index (1+ index)) argument))
          (let ((octets (octet-writer-octets writer)))
            (set-uint32 octets 4 (- (writer-position writer) body-start))
            (set-uint32 octets 12 field-length)))))
    (values (writer-octets writer) (octet-writer-fds writer))))

;;; ---------------------------------------------------------------------------
;;; Reading octets
;;; ---------------------------------------------------------------------------

(defstruct (octet-reader (:constructor make-octet-reader (octets position &key fds)))
  (octets nil)
  (position 0 :type fixnum)
  (fds nil))

(defun reader-align (reader boundary)
  "Move READER to the next BOUNDARY-aligned offset."
  (setf (octet-reader-position reader)
        (align-up (octet-reader-position reader) boundary))
  reader)

(defun reader-byte (reader)
  "Read one octet from READER."
  (let ((octets (octet-reader-octets reader))
        (position (octet-reader-position reader)))
    (when (>= position (length octets))
      (error 'dbus-error :operation 'decode :detail "a message ended inside an argument"))
    (setf (octet-reader-position reader) (1+ position))
    (aref octets position)))

(defun reader-uint32 (reader)
  "Read a little-endian uint32 from READER."
  (reader-align reader 4)
  (let ((value (get-uint32 (octet-reader-octets reader)
                           (octet-reader-position reader))))
    (incf (octet-reader-position reader) 4)
    value))

(defun reader-string (reader)
  "Read a D-Bus string or object path from READER and return it as a Lisp string."
  (let* ((octets (octet-reader-octets reader))
         (length (reader-uint32 reader))
         (start (octet-reader-position reader)))
    (unless (<= (+ start length) (length octets))
      (error 'dbus-error :operation 'decode :detail "a string runs past the message"))
    (incf (octet-reader-position reader) (1+ length))
    (wire:utf8-to-string octets start (+ start length))))

(defun reader-signature (reader)
  "Read a D-Bus signature from READER and return it as a Lisp string."
  (let* ((octets (octet-reader-octets reader))
         (length (reader-byte reader))
         (start (octet-reader-position reader)))
    (unless (<= (+ start length) (length octets))
      (error 'dbus-error :operation 'decode :detail "a signature runs past the message"))
    (incf (octet-reader-position reader) (1+ length))
    (wire:utf8-to-string octets start (+ start length))))

(defun reader-boolean (reader)
  "Read a D-Bus boolean from READER, answering true for any non-zero octet."
  (not (zerop (reader-uint32 reader))))

(defun reader-fd (reader)
  "Read a D-Bus Unix descriptor from READER and return the descriptor.

The body holds an index into the descriptors the message arrived with, so a reader with
no descriptors -- a decoded message that carried none -- signals an error rather than
inventing a descriptor number."
  (let* ((index (reader-uint32 reader))
         (fds (octet-reader-fds reader)))
    (unless (< index (length fds))
      (error 'dbus-error :operation 'decode
                         :detail (format nil "descriptor index ~D with ~D descriptor~:P in the message"
                                          index (length fds))))
    (nth index fds)))

(defun signature-fd-count (signature)
  "How many Unix descriptors SIGNATURE names."
  (if signature (count #\h signature) 0))

(defun read-variant-value (reader signature)
  "Read a variant's value from READER according to its SIGNATURE."
  (cond
    ((string= signature "s") (reader-string reader))
    ((string= signature "o") (reader-string reader))
    ((string= signature "g") (reader-signature reader))
    ((string= signature "u") (reader-uint32 reader))
    (t (error 'dbus-error :operation 'decode
                          :detail (format nil "variant type ~S is not implemented"
                                          signature)))))

;;; ---------------------------------------------------------------------------
;;; Messages
;;; ---------------------------------------------------------------------------

(defstruct (dbus-message (:constructor make-dbus-message)
                         (:conc-name message-))
  (type 0 :type (unsigned-byte 8) :read-only t)
  (flags 0 :type (unsigned-byte 8) :read-only t)
  (serial 0 :type (unsigned-byte 32) :read-only t)
  (fields nil :read-only t)
  (fds nil)
  (octets nil :read-only t)
  (body-start 0 :type fixnum :read-only t)
  (body-end 0 :type fixnum :read-only t))

(defun message-field (message code)
  "The value of header field CODE in MESSAGE, or NIL."
  (cdr (assoc code (message-fields message))))

(defun message-path (message) (message-field message +field-path+))
(defun message-interface (message) (message-field message +field-interface+))
(defun message-member (message) (message-field message +field-member+))
(defun message-error-name (message) (message-field message +field-error-name+))
(defun message-reply-serial (message) (message-field message +field-reply-serial+))
(defun message-destination (message) (message-field message +field-destination+))
(defun message-sender (message) (message-field message +field-sender+))
(defun message-signature (message) (message-field message +field-signature+))

(defun message-reader (message)
  "A reader positioned at MESSAGE's first argument, holding its descriptors."
  (make-octet-reader (message-octets message) (message-body-start message)
                     :fds (message-fds message)))

(defun message-error-text (message)
  "The first string argument of an error MESSAGE, or NIL when it has none."
  (let ((signature (message-signature message)))
    (when (and signature (plusp (length signature)) (char= (char signature 0) #\s))
      (reader-string (message-reader message)))))

(defun message-reference (message)
  "A short description of MESSAGE for a log line or an error report."
  (format nil "~A~@[ ~A~]~@[ ~A.~A~]"
          (case (message-type message)
            (#.+method-call+ "call")
            (#.+method-return+ "reply")
            (#.+error-message+ "error")
            (#.+signal-message+ "signal")
            (t "message"))
          (message-sender message)
          (message-interface message)
          (message-member message)))

(defun decode-message (octets &key fds)
  "Decode OCTETS, one complete message, and return a DBUS-MESSAGE.

FDS are the descriptors that arrived with the message, in order, and are attached to it
for READER-FD to read by index.  Signals an error for a message shorter than its header,
an unknown endianness, or a body that runs past the octets it came in."
  (when (< (length octets) +fixed-header-size+)
    (error 'dbus-error :operation 'decode :detail "a message is shorter than its header"))
  (unless (= (aref octets 0) +little-endian+)
    (error 'dbus-error :operation 'decode
                       :detail (format nil "endianness ~S is not implemented" (aref octets 0))))
  (let* ((type (aref octets 1))
         (flags (aref octets 2))
         (serial (get-uint32 octets 8))
         (body-length (get-uint32 octets 4))
         (field-length (get-uint32 octets 12))
         (fields-end (+ +fixed-header-size+ field-length))
         (body-start (align-up fields-end 8))
         (body-end (+ body-start body-length))
         (reader (make-octet-reader octets +fixed-header-size+))
         (fields nil))
    (unless (<= body-end (length octets))
      (error 'dbus-error :operation 'decode
                         :detail (format nil "a message declares ~D octets but ~D arrived"
                                         body-end (length octets))))
    (loop while (< (octet-reader-position reader) fields-end)
          do (reader-align reader 8)
             (let* ((code (reader-byte reader))
                    (signature (reader-signature reader))
                    (value (read-variant-value reader signature)))
               (push (cons code value) fields)))
    (make-dbus-message :type type :flags flags :serial serial :fields (nreverse fields)
                       :fds fds
                       :octets octets :body-start body-start :body-end body-end)))

;;; ---------------------------------------------------------------------------
;;; Connections
;;; ---------------------------------------------------------------------------

(defclass dbus-connection ()
  ((fd :initarg :fd :reader connection-fd)
   (serial :initform 0 :accessor connection-serial)
   (unique-name :initform nil :accessor connection-unique-name)
   (unix-fd-p :initform nil :accessor connection-unix-fd-p)
   (input :initform (make-array 1024 :element-type '(unsigned-byte 8)
                                :adjustable t :fill-pointer 0)
          :reader connection-input)
   (pending-fds :initform nil :accessor connection-pending-fds)
   (queued :initform nil :accessor connection-queued-messages)
   (closed :initform nil :accessor connection-closed-p))
  (:documentation
   "One authenticated connection to a bus.

FD is the socket, SERIAL the next number a message this side sends will carry, and
UNIQUE-NAME the bus name Hello assigned.  UNIX-FD-P records whether the handshake agreed
to descriptor passing.  INPUT holds octets read but not yet framed, PENDING-FDS the
descriptors that arrived with those octets and are not yet attached to a message, and
QUEUED messages arrived while a synchronous CALL was waiting for its own reply -- signals,
normally -- so they are not lost.  CLOSED is set once the socket has been given back."))

(defun next-serial (connection)
  "The next message serial number for CONNECTION, skipping zero."
  (let ((serial (1+ (connection-serial connection))))
    (when (zerop (ldb (byte 32 0) serial))
      (setf serial 1))
    (setf (connection-serial connection) serial)
    serial))

(defun send-octets (connection octets &key fds)
  "Write OCTETS to CONNECTION completely, waiting when the socket is full.

FDS, when given, travel with the octets as SCM_RIGHTS ancillary data on the first write
that puts octets on the socket, which is the write the peer associates them with.  The
connection must have negotiated descriptor passing, and the descriptors are the peer's
once they travel; one that does not travel is still the caller's.

OCTETS is copied into a simple array first: CFFI needs a vector with no fill pointer and
no adjustability, and the vectors this file builds are both.  A socket that has failed
becomes a DBUS-CONNECTION-ERROR rather than an I/O condition, because every caller has
the same answer to it: the connection is finished."
  (when (connection-closed-p connection)
    (error 'dbus-connection-closed :operation 'send
                                   :detail "the connection has already been closed"))
  (when (and fds (not (connection-unix-fd-p connection)))
    (error 'dbus-error :operation 'send
                       :detail "this connection did not negotiate descriptor passing"))
  (let ((octets (coerce octets '(simple-array (unsigned-byte 8) (*))))
        (attached fds))
    (handler-case
        (let ((offset 0)
              (length (length octets)))
          (loop while (< offset length)
                do (let ((written
                           (if attached
                               (ffi:send-with-ancillary (connection-fd connection)
                                                         octets offset length attached)
                               (cffi:with-pointer-to-vector-data (data octets)
                                 (ffi:write-from-pointer
                                  (connection-fd connection)
                                  (cffi:inc-pointer data offset)
                                  (- length offset))))))
                     (cond
                       ((plusp written)
                        (incf offset written)
                        ;; The descriptors went with the first octets; a later write in
                        ;; this message must not announce them a second time.
                        (setf attached nil))
                       (t
                        (case (ffi:poll-fd (connection-fd connection)
                                           :events :write :timeout-ms 5000)
                          (:write nil)
                          (:timeout (error 'dbus-connection-error :operation 'send
                                                                     :detail "the socket stayed full"))
                          (t (error 'dbus-connection-closed :operation 'send
                                                             :detail "the bus closed the socket"))))))))
      (ffi:io-error (condition)
        (error 'dbus-connection-error :operation 'send
                                      :detail (princ-to-string condition)))))
  octets)

(defun fill-input (connection timeout-ms)
  "Read whatever CONNECTION's socket has into its input buffer.

Descriptors the peer sent along are added to the connection's pending list for
EXTRACT-MESSAGE to attach to the message whose signature names them.  Returns :DATA when
octets arrived, :TIMEOUT when none did within TIMEOUT-MS, :AGAIN for a socket that was
readable with nothing to give, and :CLOSED when the peer has gone.  Nothing is framed
here; EXTRACT-MESSAGE is the only reader."
  (when (connection-closed-p connection)
    (return-from fill-input :closed))
  (handler-case
      (case (ffi:poll-fd (connection-fd connection) :events :read :timeout-ms timeout-ms)
        (:timeout :timeout)
        ((:hung-up :error :invalid) :closed)
        (:read
         (let ((scratch (make-array 4096 :element-type '(unsigned-byte 8))))
           (multiple-value-bind (count fds truncated eof)
               (ffi:receive-with-ancillary (connection-fd connection) scratch 0
                                           (length scratch))
             (cond
               (truncated
                ;; The kernel dropped descriptors that cannot be recovered, so a message
                ;; that named them would be wrong; the descriptors that did arrive are
                ;; still ours to close before the connection goes.
                (dolist (fd fds) (ignore-errors (ffi:close-fd fd)))
                (error 'dbus-connection-error
                       :operation 'receive
                       :detail "the kernel dropped descriptors from a message"))
               (eof :closed)
               ((zerop count) :again)
               (t
                ;; Descriptors are collected here and matched to a message when it is
                ;; framed, because the octets of several messages can arrive in one read
                ;; and the negotiation's answer is itself read here during the handshake.
                (when fds
                  (setf (connection-pending-fds connection)
                        (nconc (connection-pending-fds connection) fds)))
                (let ((input (connection-input connection)))
                  (loop for index from 0 below count
                        do (vector-push-extend (aref scratch index) input)))
                :data))))))
    (ffi:io-error () :closed)))

(defun consume-input (connection count)
  "Remove the first COUNT octets from CONNECTION's input buffer."
  (let ((input (connection-input connection)))
    (loop for index from 0 below (- (fill-pointer input) count)
          do (setf (aref input index) (aref input (+ index count))))
    (decf (fill-pointer input) count)))

(defun extract-message (connection)
  "Frame and decode the next complete message in CONNECTION's buffer, or NIL.

A message's total length is its header, the padding before the body, and the declared
body: the body is not padded after itself, which is what the bus enforces.  A descriptor
message takes its descriptors from the front of the connection's pending list, in the
order the peer sent them."
  (let ((input (connection-input connection)))
    (when (>= (fill-pointer input) +fixed-header-size+)
      (let* ((body-length (get-uint32 input 4))
             (field-length (get-uint32 input 12))
             (body-start (align-up (+ +fixed-header-size+ field-length) 8))
             (total (+ body-start body-length)))
        (when (> total +maximum-message-size+)
          (error 'dbus-connection-error :operation 'receive
                                        :detail (format nil "a ~D-octet message is too large" total)))
        (when (>= (fill-pointer input) total)
          (let* ((octets (subseq input 0 total))
                 (message (decode-message octets))
                 (wanted (signature-fd-count (message-signature message))))
            (consume-input connection total)
            (when (plusp wanted)
              (unless (connection-unix-fd-p connection)
                (dolist (fd (connection-pending-fds connection))
                  (ignore-errors (ffi:close-fd fd)))
                (setf (connection-pending-fds connection) nil)
                (error 'dbus-connection-error
                       :operation 'receive
                       :detail "the bus sent a descriptor that was never negotiated"))
              (unless (<= wanted (length (connection-pending-fds connection)))
                (error 'dbus-connection-error
                       :operation 'receive
                       :detail (format nil "a message names ~D descriptor~:P but ~D arrived"
                                       wanted (length (connection-pending-fds connection)))))
              (setf (message-fds message)
                    (subseq (connection-pending-fds connection) 0 wanted)
                    (connection-pending-fds connection)
                    (nthcdr wanted (connection-pending-fds connection))))
            message))))))

(defun wait-for-message (connection timeout-ms)
  "The next message from CONNECTION's socket, or NIL on TIMEOUT-MS expiry.

TIMEOUT-MS bounds the whole wait, not one read, so a message that arrives in pieces is
still waited for.  A closed socket raises DBUS-CONNECTION-CLOSED."
  (let ((deadline (and (plusp timeout-ms)
                       (+ (get-internal-real-time)
                          (ceiling (* timeout-ms
                                      (/ internal-time-units-per-second 1000)))))))
    (loop
      (let ((message (extract-message connection)))
        (when message (return message)))
      (let ((status (fill-input connection
                                (if deadline
                                    (max 0 (ceiling (* (- deadline (get-internal-real-time))
                                                       (/ 1000 internal-time-units-per-second))))
                                    -1))))
        (case status
          (:data nil)
          (:again nil)
          (:timeout (return nil))
          (:closed (error 'dbus-connection-closed :operation 'receive
                                                     :detail "the bus closed the socket")))))))

(defun next-message (connection &key (timeout-ms 5000))
  "The next message for CONNECTION: a queued one first, then the socket.

QUEUED messages are signals that arrived while a call was waiting for its reply.  Returns
NIL when TIMEOUT-MS passed with nothing to read."
  (or (pop (connection-queued-messages connection))
      (wait-for-message connection timeout-ms)))

(defun drain-messages (connection &key (timeout-ms 0) each)
  "Every message that has arrived, waiting up to TIMEOUT-MS for the first, as a list.

The wait applies once; after the first octets arrive the function drains what is there
and returns, so a session loop calls this with zero and never blocks.  EACH, when given,
is called with each message as it is framed, before the next one is read, so a handler
that makes its own call on CONNECTION finds the reply it is waiting for rather than
leaving it for a later pass of this loop."
  (let ((messages (nreverse (prog1 (connection-queued-messages connection)
                              (setf (connection-queued-messages connection) nil))))
        (wait timeout-ms))
    (loop
      (let ((message (extract-message connection)))
        (if message
            (progn
              (when each (funcall each message))
              (push message messages)
              (setf wait 0))
            (case (fill-input connection wait)
              (:data (setf wait 0))
              ;; A socket that wakes readable and then reads nothing is polled again next
              ;; cycle; returning here is what keeps a spurious wakeup from spinning.
              ((:timeout :again) (return))
              (:closed (error 'dbus-connection-closed :operation 'receive
                                                         :detail "the bus closed the socket"))))))
    (nreverse messages)))

;;; ---------------------------------------------------------------------------
;;; Calls, matches and the handshake
;;; ---------------------------------------------------------------------------

(defun call (connection path interface member &key destination signature arguments
                                                   (timeout-ms 5000))
  "Make one method call on CONNECTION and return its reply message.

PATH, INTERFACE and MEMBER name the method and DESTINATION the service that answers it.
SIGNATURE and ARGUMENTS are the body, as in ENCODE-MESSAGE, and a \"h\" argument's
descriptor travels with the call.  The reply is matched by serial: anything else that
arrives meanwhile is queued for DRAIN-MESSAGES.  A reply that carries descriptors has
them attached to the message it returns.  Signals DBUS-CALL-ERROR when the service
answers with an error, and DBUS-ERROR when no reply arrives within TIMEOUT-MS."
  (let ((serial (next-serial connection)))
    (multiple-value-bind (octets fds)
        (encode-message +method-call+ serial
                        :path path :interface interface :member member
                        :destination destination :signature signature
                        :arguments arguments)
      (send-octets connection octets :fds fds))
    (loop
      (let ((message (wait-for-message connection timeout-ms)))
        (unless message
          (error 'dbus-error :operation (format nil "~A.~A" interface member)
                             :detail "the service did not answer"))
        (cond
          ((and (member (message-type message) (list +method-return+ +error-message+))
                (eql (message-reply-serial message) serial))
           (when (= (message-type message) +error-message+)
             (error 'dbus-call-error :operation (format nil "~A.~A" interface member)
                                     :error-name (message-error-name message)
                                     :message (message-error-text message)))
           (return message))
          (t
           (push message (connection-queued-messages connection))))))))

(defun add-match (connection rule)
  "Ask CONNECTION's bus to deliver signals matching RULE, and return CONNECTION.

RULE is the bus's own match-rule syntax, for example
\"type='signal',interface='org.freedesktop.login1.Manager',member='PrepareForSleep'\"."
  (call connection "/org/freedesktop/DBus" "org.freedesktop.DBus" "AddMatch"
        :destination "org.freedesktop.DBus" :signature "s" :arguments (list rule))
  connection)

(defun effective-user-id ()
  "This process's effective uid, as the handshake's EXTERNAL identity."
  (ffi:effective-uid))

(defun hex-encode-octets (octets)
  "OCTETS as an upper-case hexadecimal string, the EXTERNAL handshake's encoding."
  (with-output-to-string (stream)
    (loop for octet across octets
          do (format stream "~2,'0X" octet))))

(defun authenticate (connection &key unix-fd)
  "Run the EXTERNAL handshake on CONNECTION and leave it ready for messages.

The identity is this process's effective uid, which a Unix-socket bus verifies from the
peer credentials rather than trusting the claim.  A REJECTED answer raises DBUS-ERROR
with the bus's own reason.

UNIX-FD asks the bus for descriptor passing before the connection is used for messages;
the request can only be made during the handshake, so it is one extra round trip here
rather than a later upgrade.  A bus that answers ERROR leaves the connection usable
without descriptors, and CONNECTION-UNIX-FD-P records which answer arrived."
  (let ((uid (hex-encode-octets (wire:string-to-utf8 (princ-to-string (effective-user-id))))))
    (send-octets connection (wire:string-to-utf8 (format nil "~CAUTH EXTERNAL ~A~C~C"
                                                         (code-char 0) uid #\Return #\Linefeed))))
  (let ((line (read-auth-line connection)))
    (unless (and (>= (length line) 3) (string= line "OK " :end1 3 :end2 3))
      (error 'dbus-error :operation 'authenticate
                         :detail (format nil "the bus answered ~S" line))))
  (when unix-fd
    (send-octets connection (wire:string-to-utf8 (format nil "NEGOTIATE_UNIX_FD~C~C"
                                                         #\Return #\Linefeed)))
    (let ((answer (read-auth-line connection)))
      (when (string= answer "AGREE_UNIX_FD")
        (setf (connection-unix-fd-p connection) t))))
  (send-octets connection (wire:string-to-utf8 (format nil "BEGIN~C~C" #\Return #\Linefeed)))
  connection)

(defun read-auth-line (connection)
  "Read one CRLF-terminated line from CONNECTION during the handshake, and return it."
  (let ((deadline (+ (get-internal-real-time)
                     (ceiling (* 5 internal-time-units-per-second)))))
    (loop
      (let ((input (connection-input connection)))
        (dotimes (index (max 0 (1- (fill-pointer input))))
          (when (and (= (aref input index) 13)
                     (= (aref input (1+ index)) 10))
            (let ((line (wire:utf8-to-string input 0 index)))
              (consume-input connection (+ index 2))
              (return-from read-auth-line line)))))
      (case (fill-input connection
                        (max 0 (ceiling (* (- deadline (get-internal-real-time))
                                           (/ 1000 internal-time-units-per-second)))))
        ((:timeout :closed)
         (error 'dbus-error :operation 'authenticate
                            :detail "the bus did not answer the handshake"))))))

(defun connect-fd (fd &key unix-fd)
  "Authenticate FD, say Hello, and return an open DBUS-CONNECTION.

UNIX-FD asks for descriptor passing during the handshake, as AUTHENTICATE does.  Used by
CONNECT after connecting the socket and by a test that stands a scripted bus in its place;
the caller owns FD either way and gives it back with DISCONNECT."
  (let ((connection (make-instance 'dbus-connection :fd fd)))
    (handler-case
        (progn
          (authenticate connection :unix-fd unix-fd)
          (let ((reply (call connection "/org/freedesktop/DBus" "org.freedesktop.DBus" "Hello"
                             :destination "org.freedesktop.DBus")))
            (setf (connection-unique-name connection)
                  (reader-string (message-reader reply))))
          connection)
      (error (condition)
        (ignore-errors (ffi:close-fd fd))
        (error condition)))))

(defun disconnect (connection)
  "Close CONNECTION's socket and mark it closed; returns CONNECTION.

Descriptors the connection already received and has not handed to a caller go with it,
because nobody else can reach them."
  (unless (connection-closed-p connection)
    (setf (connection-closed-p connection) t)
    (dolist (fd (connection-pending-fds connection))
      (ignore-errors (ffi:close-fd fd)))
    (setf (connection-pending-fds connection) nil)
    (dolist (message (connection-queued-messages connection))
      (dolist (fd (message-fds message))
        (ignore-errors (ffi:close-fd fd))))
    (setf (connection-queued-messages connection) nil)
    (ignore-errors (ffi:close-fd (connection-fd connection))))
  connection)

;;; ---------------------------------------------------------------------------
;;; Bus addresses
;;; ---------------------------------------------------------------------------

(defparameter *system-bus-address* "unix:path=/run/dbus/system_bus_socket"
  "Where the system bus listens when the environment does not say otherwise.")

(defun system-bus-address ()
  "The system bus address: the environment's DBUS_SYSTEM_BUS_ADDRESS, or the default."
  (or (uiop:getenv "DBUS_SYSTEM_BUS_ADDRESS") *system-bus-address*))

(defun parse-address (address)
  "The socket path of ADDRESS, a D-Bus address.

Only the unix transport with a path is implemented, which is what a local bus uses; any
other transport is an error naming it rather than a connection to the wrong place."
  (unless (and (>= (length address) 5) (string= address "unix:" :end1 5 :end2 5))
    (error 'dbus-error :operation 'connect
                       :detail (format nil "address ~S is not a Unix socket" address)))
  (let ((path (cdr (assoc "path" (mapcar (lambda (entry)
                                              (let ((equals (position #\= entry)))
                                                (when equals
                                                  (cons (subseq entry 0 equals)
                                                        (subseq entry (1+ equals))))))
                                            (uiop:split-string (subseq address 5)
                                                               :separator ","))
                              :test #'string=))))
    (unless (and path (plusp (length path)))
      (error 'dbus-error :operation 'connect
                         :detail (format nil "address ~S names no socket path" address)))
    path))

(defun connect (&key (address (system-bus-address)) unix-fd)
  "Connect and authenticate to the bus at ADDRESS, and return a DBUS-CONNECTION.

ADDRESS defaults to SYSTEM-BUS-ADDRESS.  UNIX-FD asks for descriptor passing during the
handshake.  Signals IO-ERROR when the socket cannot be reached and DBUS-ERROR when the
handshake or Hello fails."
  (let ((fd (ffi:connect-unix-socket (parse-address address))))
    (connect-fd fd :unix-fd unix-fd)))
