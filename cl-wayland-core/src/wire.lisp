;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Wayland wire format: message framing and the argument codec.
;;;;
;;;; A message is
;;;;
;;;;     u32 object id
;;;;     u32 (size << 16) | opcode
;;;;     arguments, in interface declaration order
;;;;
;;;; where size counts the 8-octet header and is a multiple of 4.  Wayland
;;;; connections are local, so both ends are the same machine and byte order is
;;;; not negotiated; the codec writes little-endian numbers and checks the host
;;;; at load time.
;;;;
;;;; The file holds no I/O and no protocol knowledge: it turns Lisp values into
;;;; octets and back, including file descriptors, which travel beside the
;;;; message rather than inside it.  Sockets and object tables live elsewhere;
;;;; see docs/protocol-layer.md §1-§2 for the format.

(in-package #:wayland.wire)

;;; ---------------------------------------------------------------------------
;;; Constants
;;; ---------------------------------------------------------------------------

(defconstant +header-size+ 8
  "Number of octets in the header in front of every message: the object id and
the combined size and opcode word.")

(defparameter *max-message-size* 65532
  "Largest message accepted, header included (docs/protocol-layer.md §1).
A larger message is a protocol error, not a request for more memory.

The size field is 16 bits and sizes are multiples of 4, so 65532 is the largest
message that can exist at all.  The cap is a parameter rather than a constant so
that a server can tighten it per connection without touching the codec.")

(defconstant +max-fds-per-flush+ 28
  "Number of file descriptors that fit in libwayland's 128-octet ancillary
buffer, namely 28.  PUT-FD refuses to queue more without a flush, and the I/O
layer must flush at this ceiling.")

;;; ---------------------------------------------------------------------------
;;; Conditions
;;; ---------------------------------------------------------------------------

(define-condition wire-error (error)
  ((format-control
    :initarg :format-control
    :initform "wire format error"
    :reader wire-error-format-control)
   (format-arguments
    :initarg :format-arguments
    :initform '()
    :reader wire-error-format-arguments))
  (:report (lambda (condition stream)
             (apply #'format stream
                    (wire-error-format-control condition)
                    (wire-error-format-arguments condition)))))

(defmacro define-wire-error (name (parent) format-control)
  "Define a WIRE-ERROR subtype NAME under PARENT with FORMAT-CONTROL as its
default report.

FORMAT-CONTROL is a FORMAT control string; the arguments that fill it are
supplied where the condition is signaled."
  `(define-condition ,name (,parent)
     ((format-control :initform ,format-control))))

;; The caller handed the codec something the wire format cannot express, which
;; is a bug on this side.
(define-wire-error encode-error (wire-error)
  "cannot encode value")
(define-wire-error value-out-of-range (encode-error)
  "value out of range for its wire type")

;; Neither side is at fault in particular.
(define-wire-error message-too-large (wire-error)
  "message exceeds the accepted maximum size")
(define-wire-error unsupported-host-endianness (wire-error)
  "this host is not little-endian; the wire codec assumes little-endian")

;; The peer is at fault.  In a server these become protocol errors and the
;; connection is dropped; they must never reach the debugger.
(define-wire-error decode-error (wire-error)
  "malformed message from peer")
(define-wire-error truncated-message (decode-error)
  "message is shorter than its arguments require")
(define-wire-error invalid-message-header (decode-error)
  "invalid message header")
(define-wire-error invalid-string (decode-error)
  "invalid string argument")
(define-wire-error invalid-array (decode-error)
  "invalid array argument")
(define-wire-error missing-fd (decode-error)
  "message declares a file descriptor that did not arrive")

;;; ---------------------------------------------------------------------------
;;; Host byte order
;;; ---------------------------------------------------------------------------

(defun host-little-endian-p ()
  "Return true when this host stores integers little-endian, which the wire
codec requires.  SBCL checks by storing 1 in the low octet of a word and
reading it back; other implementations assume little-endian.  The check runs
once at load time, because a silently byte-swapped codec stays invisible until
something subtle breaks."
  #+sbcl
  (let ((octets (make-array 4 :element-type '(unsigned-byte 8)
                              :initial-element 0)))
    (setf (aref octets 0) 1)
    (= 1 (sb-sys:with-pinned-objects (octets)
           (sb-sys:sap-ref-32 (sb-sys:vector-sap octets) 0))))
  #-sbcl
  t)

(eval-when (:load-toplevel :execute)
  (unless (host-little-endian-p)
    (error 'unsupported-host-endianness
           :format-control
           "this host is big-endian; ~A assumes little-endian like libwayland"
           :format-arguments (list "wayland.wire"))))

;;; ---------------------------------------------------------------------------
;;; Octet helpers
;;; ---------------------------------------------------------------------------

(declaim (inline load-u32))
(defun load-u32 (octets offset)
  "Read a little-endian u32 from OCTETS at OFFSET and return it.

OCTETS is an octet vector and OFFSET a byte index; four octets from OFFSET must
be readable, since the helper bounds-checks nothing."
  (logior (aref octets offset)
          (ash (aref octets (+ offset 1)) 8)
          (ash (aref octets (+ offset 2)) 16)
          (ash (aref octets (+ offset 3)) 24)))

(declaim (inline load-u64))
(defun load-u64 (octets offset)
  "Read a little-endian u64 from OCTETS at OFFSET and return it.

OCTETS is an octet vector and OFFSET a byte index; eight octets from OFFSET
must be readable, since the helper bounds-checks nothing."
  (logior (load-u32 octets offset)
          (ash (load-u32 octets (+ offset 4)) 32)))

(declaim (inline store-u32-at))
(defun store-u32-at (octets offset value)
  "Write VALUE as a little-endian u32 into OCTETS at OFFSET and return VALUE.

Four octets from OFFSET must be writable.  The helper tracks no size: callers
keep the buffer's octet count themselves, and a fill pointer is not moved."
  (setf (aref octets offset) (ldb (byte 8 0) value)
        (aref octets (+ offset 1)) (ldb (byte 8 8) value)
        (aref octets (+ offset 2)) (ldb (byte 8 16) value)
        (aref octets (+ offset 3)) (ldb (byte 8 24) value))
  value)

(declaim (inline store-u64-at))
(defun store-u64-at (octets offset value)
  "Write VALUE as a little-endian u64 into OCTETS at OFFSET and return VALUE.

Two u32 stores, so a u64 such as the modifier in linux-dmabuf's format table
follows the same little-endian assumption as every other number on the wire.
Callers track the size, and a fill pointer is not moved."
  (store-u32-at octets offset (ldb (byte 32 0) value))
  (store-u32-at octets (+ offset 4) (ldb (byte 32 32) value))
  value)

(defun pad4 (n)
  "Return the smallest multiple of 4 that is greater than or equal to N.
Strings and arrays use it to round their lengths up to the next word."
  (logand (+ n 3) (lognot 3)))

;;; ---------------------------------------------------------------------------
;;; Range checks (encode side)
;;; ---------------------------------------------------------------------------

(defun check-signed-32 (value what)
  (unless (typep value '(signed-byte 32))
    (error 'value-out-of-range
           :format-control "~A must be a signed 32-bit integer, got ~S"
           :format-arguments (list what value)))
  value)

(defun check-unsigned-32 (value what)
  (unless (typep value '(unsigned-byte 32))
    (error 'value-out-of-range
           :format-control "~A must be an unsigned 32-bit integer, got ~S"
           :format-arguments (list what value)))
  value)

(defun check-object-id (value what)
  (unless (and (typep value '(unsigned-byte 32)) (plusp value))
    (error 'value-out-of-range
           :format-control "~A must be a non-zero 32-bit object id, got ~S"
           :format-arguments (list what value)))
  value)

;;; ---------------------------------------------------------------------------
;;; The message buffer (encode side)
;;; ---------------------------------------------------------------------------

(defstruct (message-buffer (:constructor %make-message-buffer (octets size fds)))
  ;; A simple array with an explicit size, not an adjustable vector with a fill
  ;; pointer: the transport pins this vector and hands the kernel a raw pointer
  ;; (cffi:with-pointer-to-vector-data), which requires an unboxed simple array.
  (octets #() :type (simple-array (unsigned-byte 8) (*)))
  (size 0 :type fixnum)
  ;; Most recently queued descriptor first; callers see BUFFER-FDS in order.
  (fds '() :type list))

(defun make-message-buffer (&key (capacity 256))
  "Return a fresh, empty outbound message buffer.

CAPACITY (default 256) is only a growth hint for the initial octet vector; it
is not a limit, because ENSURE-CAPACITY grows the vector as arguments arrive."
  (%make-message-buffer (make-array (max capacity 1)
                                    :element-type '(unsigned-byte 8))
                        0
                        nil))

(defun buffer-octets (buffer)
  "Return the buffer's octet vector, the whole allocation rather than a view.

The first (BUFFER-SIZE BUFFER) octets are the valid ones; there is no fill
pointer, because the transport pins this simple array and hands the kernel a raw
pointer to it."
  (message-buffer-octets buffer))

(defun buffer-size (buffer)
  "Return the number of octets written so far, including the provisional
headers of messages that BEGIN-MESSAGE opened and END-MESSAGE has not yet
closed."
  (message-buffer-size buffer))

(defun buffer-contents (buffer)
  "Return a fresh simple vector holding only the octets written so far.

BUFFER-OCTETS is the whole allocation and is what the transport pins; this copy
is the view tests, hashes and traces want."
  (subseq (message-buffer-octets buffer) 0 (message-buffer-size buffer)))

(defun buffer-fds (buffer)
  "Return the queued descriptors in the order their arguments appeared.

The buffer stores them most recent first; this reverses that."
  (reverse (message-buffer-fds buffer)))

(defun buffer-fd-count (buffer)
  (length (message-buffer-fds buffer)))

(defun clear-message-buffer (buffer)
  "Discard the buffered octets and descriptors and return BUFFER.

The caller keeps ownership of the descriptors: clearing does not close them.
The I/O layer closes what it dequeued, or hands them to their `release'."
  (setf (message-buffer-size buffer) 0)
  (setf (message-buffer-fds buffer) nil)
  buffer)

(defun trim-buffer (buffer count &key drop-fds)
  "Discard the first COUNT octets, which a successful write consumed, and
return BUFFER.

COUNT must lie between 0 and the current size; anything else signals
ENCODE-ERROR.  DROP-FDS also clears the descriptor queue, because descriptors
ride with the first octets of a write: once any part of the buffer went out,
their queue is spent."
  (let ((size (buffer-size buffer)))
    (unless (<= 0 count size)
      (error 'encode-error
             :format-control "cannot trim ~D octets from a ~D-octet buffer"
             :format-arguments (list count size)))
    (when (plusp count)
      (let ((octets (message-buffer-octets buffer)))
        (replace octets octets :start1 0 :start2 count :end2 size))
      (setf (message-buffer-size buffer) (- size count))))
  (when drop-fds
    (setf (message-buffer-fds buffer) nil))
  buffer)

(defun ensure-capacity (buffer extra)
  "Make room for EXTRA more octets, growing the vector to at least twice its
current length, and return BUFFER."
  (let* ((octets (message-buffer-octets buffer))
         (size (message-buffer-size buffer))
         (needed (+ size extra)))
    (when (> needed (length octets))
      (let ((new (make-array (max needed (* 2 (length octets)) 64)
                             :element-type '(unsigned-byte 8))))
        (replace new octets :end2 size)
        (setf (message-buffer-octets buffer) new)))
    buffer))

(declaim (inline store-u8))
(defun store-u8 (buffer octet)
  (ensure-capacity buffer 1)
  (setf (aref (message-buffer-octets buffer) (message-buffer-size buffer)) octet)
  (incf (message-buffer-size buffer))
  buffer)

(defun store-u32 (buffer value)
  (ensure-capacity buffer 4)
  (store-u32-at (message-buffer-octets buffer) (message-buffer-size buffer) value)
  (incf (message-buffer-size buffer) 4)
  buffer)

(defun begin-message (buffer object-id opcode)
  "Write the header of a message to OBJECT-ID with OPCODE and return the
offset at which the message starts.

OBJECT-ID must be a non-zero 32-bit object id and OPCODE a 16-bit unsigned
integer; anything else signals VALUE-OUT-OF-RANGE.  The size field is
provisional (8) until END-MESSAGE patches it, so several messages may share one
buffer and be flushed with a single writev."
  (check-object-id object-id 'object-id)
  (unless (typep opcode '(unsigned-byte 16))
    (error 'value-out-of-range
           :format-control "opcode must be a 16-bit unsigned integer, got ~S"
           :format-arguments (list opcode)))
  (let ((start (buffer-size buffer)))
    (store-u32 buffer object-id)
    (store-u32 buffer (logior (ash +header-size+ 16) opcode))
    start))

(defun end-message (buffer start)
  "Close the message that starts at START and return its final size in octets,
header included.

START is the offset BEGIN-MESSAGE returned.  The size word is patched in place.
A message shorter than the header or not a multiple of 4 signals ENCODE-ERROR,
and one above *MAX-MESSAGE-SIZE* signals MESSAGE-TOO-LARGE."
  (let* ((octets (message-buffer-octets buffer))
         (size (- (buffer-size buffer) start))
         (word (load-u32 octets (+ start 4))))
    (unless (<= +header-size+ size)
      (error 'encode-error
             :format-control "message at ~D is only ~D octets; the header alone is ~D"
             :format-arguments (list start size +header-size+)))
    (unless (zerop (logand size 3))
      ;; Unreachable if every writer pads, which is exactly why it is asserted:
      ;; a new argument writer that forgets padding must fail here, loudly.
      (error 'encode-error
             :format-control "message at ~D is ~D octets, not a multiple of 4"
             :format-arguments (list start size)))
    (when (> size *max-message-size*)
      (error 'message-too-large
             :format-control "message at ~D is ~D octets; the maximum is ~D"
             :format-arguments (list start size *max-message-size*)))
    (store-u32-at octets (+ start 4)
                  (logior (ash size 16) (logand word #xFFFF)))
    size))

;;; ---------------------------------------------------------------------------
;;; Argument writers
;;; ---------------------------------------------------------------------------

(defun put-int (buffer value)
  "Write VALUE as an i32 argument and return BUFFER.

Signals VALUE-OUT-OF-RANGE when VALUE is not a signed 32-bit integer."
  (store-u32 buffer (check-signed-32 value 'int))
  buffer)

(defun put-uint (buffer value)
  "Write VALUE as a u32 argument and return BUFFER.

Signals VALUE-OUT-OF-RANGE when VALUE is not an unsigned 32-bit integer."
  (store-u32 buffer (check-unsigned-32 value 'uint))
  buffer)

(defun fixed-to-rational (wire-value)
  "Convert the signed 24.8 fixed-point wire value WIRE-VALUE to an exact
rational by dividing by 256.

The result is exact, so 0.5 arrives as 1/2 rather than as a float."
  (/ wire-value 256))

(defun rational-to-fixed (value)
  "Convert VALUE, an exact rational or a float, to a signed 24.8 fixed-point
integer.

Rounding is half away from zero, as libwayland's wl_fixed_from_double does.
The signed 32-bit range is checked by PUT-FIXED, not here."
  (let ((scaled (* value 256)))
    (truncate (if (minusp scaled)
                  (- scaled 1/2)
                  (+ scaled 1/2)))))

(defun put-fixed (buffer value)
  "Write VALUE as a wl_fixed_t argument and return BUFFER.

Fixed point is signed 24.8 in four octets.  VALUE is an exact rational or a
float and is converted with RATIONAL-TO-FIXED; a fixed-point value outside
signed 32 bits signals VALUE-OUT-OF-RANGE."
  (store-u32 buffer (check-signed-32 (rational-to-fixed value) 'fixed))
  buffer)

(defun put-string (buffer value)
  "Write VALUE as a string argument and return BUFFER.

The encoding is a u32 length including the terminating NUL, the UTF-8 octets, a
NUL, and padding to a multiple of 4 octets.  NIL is the wire's null string
(length 0) and is distinct from \"\" (length 1, a lone NUL); callers that
round-trip a null string must use NIL, not \"\".  A string holding a character
above U+10FFFF signals ENCODE-ERROR."
  (etypecase value
    (null (store-u32 buffer 0))
    (string
     (let* ((octets (string-to-utf8 value))
            (length (1+ (length octets))))
       (store-u32 buffer length)
       (loop for octet across octets do (store-u8 buffer octet))
       (store-u8 buffer 0)
       (loop repeat (- (pad4 length) length) do (store-u8 buffer 0)))))
  buffer)

(defun put-object (buffer id)
  "Write ID as an object argument and return BUFFER.

ID is a non-zero 32-bit object id, or NIL for the null object, which encodes as
0.  A non-NIL ID outside that range signals VALUE-OUT-OF-RANGE."
  (store-u32 buffer (if id (check-object-id id 'object) 0))
  buffer)

(defun put-new-id (buffer id)
  "Write ID as a new_id argument and return BUFFER.

The sender allocates the id and it cannot be null, so ID must be a non-zero
32-bit object id; anything else signals VALUE-OUT-OF-RANGE."
  (store-u32 buffer (check-object-id id 'new-id))
  buffer)

(defun put-array (buffer octets)
  "Write OCTETS as an array argument and return BUFFER.

The encoding is a u32 byte length, the bytes, and padding to a multiple of 4
octets.  NIL and an empty array both encode as length 0; the format cannot
distinguish them."
  (etypecase octets
    (null (store-u32 buffer 0))
    ((array (unsigned-byte 8) (*))
     (let ((length (length octets)))
       (store-u32 buffer length)
       (loop for octet across octets do (store-u8 buffer octet))
       (loop repeat (- (pad4 length) length) do (store-u8 buffer 0)))))
  buffer)

(defun put-fd (buffer fd)
  "Queue FD as an fd argument and return BUFFER.

A file descriptor occupies zero octets of a message.  It travels in the
ancillary data of the write (SCM_RIGHTS), and the receiver assigns descriptors
to fd arguments in argument order, as libwayland does.  libwayland-client's
wl_shm.create_pool(new_id, fd, size) is a 16-octet message for that reason, and
wayflan's encoder likewise sizes :fd as zero.  So a message's size does not
change when it carries a descriptor; only the write does.

FD must be an open, non-negative fixnum.  The wire format cannot express a null
descriptor, and neither can the protocol XML, which has no nullable fd argument.
Queueing more than +MAX-FDS-PER-FLUSH+ descriptors without flushing signals
ENCODE-ERROR: the I/O layer must flush at the ceiling, as libwayland does, so
batching matches everyone else's."
  (unless (typep fd '(integer 0 #.most-positive-fixnum))
    (error 'value-out-of-range
           :format-control "fd must be a non-negative fixnum, got ~S"
           :format-arguments (list fd)))
  (when (>= (buffer-fd-count buffer) +max-fds-per-flush+)
    (error 'encode-error
           :format-control
           "~D descriptors already queued; flush before queueing more"
           :format-arguments (list +max-fds-per-flush+)))
  (push fd (message-buffer-fds buffer))
  buffer)

;;; ---------------------------------------------------------------------------
;;; UTF-8 (decode is lenient, encode is exact)
;;; ---------------------------------------------------------------------------

(defun string-to-utf8 (string)
  "Encode STRING as UTF-8 and return a fresh adjustable octet vector with a
fill pointer.

Signals ENCODE-ERROR for a character above U+10FFFF, which UTF-8 cannot
represent."
  (let ((out (make-array (length string)
                         :element-type '(unsigned-byte 8)
                         :adjustable t
                         :fill-pointer 0)))
    (loop for character across string
          for code = (char-code character)
          do (cond
               ((< code #x80)
                (vector-push-extend code out))
               ((< code #x800)
                (vector-push-extend (logior #xC0 (ash code -6)) out)
                (vector-push-extend (logior #x80 (logand code #x3F)) out))
               ((< code #x10000)
                (vector-push-extend (logior #xE0 (ash code -12)) out)
                (vector-push-extend (logior #x80 (logand (ash code -6) #x3F)) out)
                (vector-push-extend (logior #x80 (logand code #x3F)) out))
               ((<= code #x10FFFF)
                (vector-push-extend (logior #xF0 (ash code -18)) out)
                (vector-push-extend (logior #x80 (logand (ash code -12) #x3F)) out)
                (vector-push-extend (logior #x80 (logand (ash code -6) #x3F)) out)
                (vector-push-extend (logior #x80 (logand code #x3F)) out))
               (t
                (error 'encode-error
                       :format-control "~S encodes to U+~X, beyond the UTF-8 range"
                       :format-arguments (list character code)))))
    out))

(declaim (inline continuation-octet-p))
(defun continuation-octet-p (octet)
  (= (logand octet #xC0) #x80))

(defun utf8-to-string (octets start end)
  "Decode OCTETS[START:END] as UTF-8 and return a fresh simple string.

START and END are bounding indexes into OCTETS.  Decoding is lenient by design:
a malformed sequence becomes U+FFFD and decoding continues, so that a peer
sending bad bytes produces a protocol error the caller chooses instead of a
condition thrown from deep inside a decoder.  Overlong forms are accepted and
decoded as their numeric value."
  (declare (type (array (unsigned-byte 8) (*)) octets)
           (type fixnum start end))
  (let ((out (make-array (max 0 (- end start))
                         :element-type 'character
                         :adjustable t
                         :fill-pointer 0)))
    (flet ((emit (code) (vector-push-extend (code-char code) out))
           (bail () (vector-push-extend (code-char #xFFFD) out)))
      (loop with i of-type fixnum = start
            while (< i end)
            for b of-type (unsigned-byte 8) = (aref octets i)
            do (cond
                 ((< b #x80)
                  (emit b)
                  (incf i))
                 ((= (logand b #xE0) #xC0)
                  (if (and (< (1+ i) end)
                           (continuation-octet-p (aref octets (1+ i))))
                      (progn
                        (emit (logior (ash (logand b #x1F) 6)
                                      (logand (aref octets (1+ i)) #x3F)))
                        (incf i 2))
                      (progn (bail) (incf i))))
                 ((= (logand b #xF0) #xE0)
                  (if (and (< (+ i 2) end)
                           (continuation-octet-p (aref octets (+ i 1)))
                           (continuation-octet-p (aref octets (+ i 2))))
                      (progn
                        (emit (logior (ash (logand b #x0F) 12)
                                      (ash (logand (aref octets (+ i 1)) #x3F) 6)
                                      (logand (aref octets (+ i 2)) #x3F)))
                        (incf i 3))
                      (progn (bail) (incf i))))
                 ((= (logand b #xF8) #xF0)
                  (if (and (< (+ i 3) end)
                           (continuation-octet-p (aref octets (+ i 1)))
                           (continuation-octet-p (aref octets (+ i 2)))
                           (continuation-octet-p (aref octets (+ i 3))))
                      (let ((code (logior (ash (logand b #x07) 18)
                                          (ash (logand (aref octets (+ i 1)) #x3F) 12)
                                          (ash (logand (aref octets (+ i 2)) #x3F) 6)
                                          (logand (aref octets (+ i 3)) #x3F))))
                        (if (<= code #x10FFFF)
                            (progn (emit code) (incf i 4))
                            (progn (bail) (incf i))))
                      (progn (bail) (incf i))))
                 (t
                  (bail)
                  (incf i)))))
    (coerce out 'simple-string)))

;;; ---------------------------------------------------------------------------
;;; Header decoding
;;; ---------------------------------------------------------------------------

(defun decode-header (octets &key (start 0) (end (length octets)))
  "Decode the message header at START and return three values: the object id,
the opcode, and SIZE in octets, header included.

OCTETS is the octet vector to read, and START and END bound the readable region
(0 and the vector's length by default).  Returns NIL when fewer than eight
octets are available; a partial message is not an error.  A header that no
message could have signals INVALID-MESSAGE-HEADER (object id 0, size below 8,
size not a multiple of 4) or MESSAGE-TOO-LARGE (size above *MAX-MESSAGE-SIZE*).
Only the header is checked: whether SIZE octets actually arrived is the caller's
business."
  (let ((available (- end start)))
    (when (< available +header-size+)
      (return-from decode-header nil))
    (let* ((object-id (load-u32 octets start))
           (word (load-u32 octets (+ start 4)))
           (size (ash word -16))
           (opcode (logand word #xFFFF)))
      (when (zerop object-id)
        (error 'invalid-message-header
               :format-control "message at ~D names object id 0, which is never valid"
               :format-arguments (list start)))
      (when (< size +header-size+)
        (error 'invalid-message-header
               :format-control "message at ~D declares ~D octets; the header alone is ~D"
               :format-arguments (list start size +header-size+)))
      (when (logtest size 3)
        (error 'invalid-message-header
               :format-control "message at ~D declares ~D octets, not a multiple of 4"
               :format-arguments (list start size)))
      (when (> size *max-message-size*)
        (error 'message-too-large
               :format-control "message at ~D declares ~D octets; the maximum is ~D"
               :format-arguments (list start size *max-message-size*)))
      (values object-id opcode size))))

;;; ---------------------------------------------------------------------------
;;; The reader (decode side)
;;; ---------------------------------------------------------------------------

(defstruct (reader (:constructor %make-reader (octets position end fds)))
  (octets #() :type (array (unsigned-byte 8) (*)))
  (position 0 :type fixnum)
  (end 0 :type fixnum)
  ;; Descriptors that arrived with this batch, consumed in argument order.
  (fds #() :type simple-vector)
  (fd-index 0 :type fixnum))

(defun make-reader (octets &key (start 0) (end (length octets)) (fds #()))
  "Return a reader over OCTETS[START:END] that consumes FDS on demand.

OCTETS is the vector to decode, START and END bound the message, and FDS is a
sequence of descriptors that arrived with the same read, empty by default.
Bounds that do not fit OCTETS signal ENCODE-ERROR, because that is a caller bug
rather than a malformed peer message."
  (unless (<= 0 start end (length octets))
    (error 'encode-error
           :format-control "reader bounds ~D..~D do not fit an octet vector of length ~D"
           :format-arguments (list start end (length octets))))
  (%make-reader octets start end (coerce fds 'simple-vector)))

(defun reader-remaining (reader)
  (- (reader-end reader) (reader-position reader)))

(defun reader-done-p (reader)
  (>= (reader-position reader) (reader-end reader)))

(defun reader-fds-consumed (reader)
  "Return how many descriptors the decoded arguments have claimed.

Fewer than arrived means surplus descriptors, which the caller must close."
  (reader-fd-index reader))

(defun need (reader octets)
  (when (> (+ (reader-position reader) octets) (reader-end reader))
    (error 'truncated-message
           :format-control
           "argument needs ~D octet~:P at offset ~D but only ~D remain"
           :format-arguments (list octets (reader-position reader)
                                   (reader-remaining reader))))
  reader)

(defun read-uint (reader)
  "Read a u32 argument, advance past it, and return it.

Signals TRUNCATED-MESSAGE when fewer than four octets remain in the reader."
  (need reader 4)
  (prog1 (load-u32 (reader-octets reader) (reader-position reader))
    (incf (reader-position reader) 4)))

(defun read-int (reader)
  "Read an i32 argument, advance past it, and return it as a signed integer."
  (let ((value (read-uint reader)))
    (if (logbitp 31 value)
        (- value #x100000000)
        value)))

(defun read-fixed (reader)
  "Read a fixed argument and return it as an exact rational.

The four octets are read as an i32 and converted with FIXED-TO-RATIONAL."
  (fixed-to-rational (read-int reader)))

(defun read-string (reader)
  "Read a string argument and return it, or NIL for the null string.

The length, the NUL terminator and the padding are checked against the message
bounds: a missing terminator signals INVALID-STRING, and a short buffer signals
TRUNCATED-MESSAGE.  A string with an embedded NUL keeps it, since the length is
authoritative."
  (let ((length (read-uint reader)))
    (when (zerop length)
      (return-from read-string nil))
    (need reader (pad4 length))
    (let* ((octets (reader-octets reader))
           (start (reader-position reader))
           (last (1- (+ start length))))
      (unless (zerop (aref octets last))
        (error 'invalid-string
               :format-control
               "string at offset ~D declares ~D octets but does not end in NUL"
               :format-arguments (list start length)))
      (let ((string (utf8-to-string octets start last)))
        (incf (reader-position reader) (pad4 length))
        string))))

(defun read-object (reader)
  "Read an object argument and return the object id, or NIL for the null
object, which is id 0."
  (let ((id (read-uint reader)))
    (if (zerop id) nil id)))

(defun read-array (reader)
  "Read an array argument and return a fresh octet vector, or NIL for a
zero-length array.

Signals TRUNCATED-MESSAGE when the declared length and padding do not fit the
message."
  (let ((length (read-uint reader)))
    (when (zerop length)
      (return-from read-array nil))
    (need reader (pad4 length))
    (let ((start (reader-position reader)))
      (prog1 (subseq (reader-octets reader) start (+ start length))
        (incf (reader-position reader) (pad4 length))))))

(defun read-fd (reader)
  "Read an fd argument and return the next descriptor that arrived with this
batch.

No octets are consumed: the descriptor queue is the whole representation, and
descriptors are handed out in argument order across the batch (PUT-FD explains
why an fd occupies no octets).  Signals MISSING-FD when the message declares
more descriptors than arrived."
  (let* ((fds (reader-fds reader))
         (index (reader-fd-index reader)))
    (cond
      ((>= index (length fds))
       (error 'missing-fd
              :format-control
              "message declares a file descriptor but only ~D arrived"
              :format-arguments (list (length fds))))
      (t
       (incf (reader-fd-index reader))
       (aref fds index)))))
