;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; dbus: the wire protocol, framed against bytes another implementation wrote.
;;;;
;;;; The decoder is checked against messages captured from busctl (sd-bus): if the two
;;;; disagree about a header field or a body offset, one of them is wrong, and the
;;;; capture is the one that talks to the system bus.  The encoder is checked by its
;;;; framing (an 8-byte body origin, a body length that excludes the padding) and by
;;;; decoding what it wrote.
;;;;
;;;; A connection test stands a scripted bus in place of the real one: a socket pair
;;;; with the broker's answers written before the client connects, so replies, the
;;;; NameAcquired signal and an error reply all arrive in a known order.

(in-package #:cl-user)

(defpackage #:wayland.test.dbus
  (:use #:cl #:rove)
  (:local-nicknames (#:dbus #:cf.dbus)
                    (#:ffi #:wayland.ffi)
                    (#:wire #:wayland.wire))
  (:export
   #:auth-ok
   #:agree-unix-fd
   #:reply-message
   #:signal-message
   #:write-octets
   #:octets-of-hex)
  (:documentation
   "Tests for cf.dbus: the capture, the framing rules, and a scripted bus."))

(in-package #:wayland.test.dbus)

;;; ---------------------------------------------------------------------------
;;; Small helpers, shared with the logind tests
;;; ---------------------------------------------------------------------------

(defun octets-of-hex (hex)
  "The octet vector HEX spells, ignoring whitespace."
  (let* ((digits (remove-if (lambda (character)
                              (member character '(#\Space #\Newline #\Tab #\Return)))
                            hex))
         (octets (make-array (/ (length digits) 2) :element-type '(unsigned-byte 8))))
    (loop for index from 0 below (length octets)
          do (setf (aref octets index)
                   (parse-integer digits :start (* 2 index) :end (+ 2 (* 2 index))
                                  :radix 16)))
    octets))

(defun write-octets (fd octets)
  "Write OCTETS to FD completely, for a scripted broker."
  (let ((octets (coerce octets '(simple-array (unsigned-byte 8) (*)))))
    (cffi:with-pointer-to-vector-data (data octets)
      (let ((offset 0))
        (loop while (< offset (length octets))
              do (let ((written (ffi:write-from-pointer
                                 fd (cffi:inc-pointer data offset)
                                 (- (length octets) offset))))
                   (if (plusp written)
                       (incf offset written)
                       (error "the scripted broker could not write"))))))))

(defun auth-ok (&optional (guid "0123456789abcdef0123456789abcdef"))
  "The broker's answer to the EXTERNAL handshake, as octets."
  (wire:string-to-utf8 (format nil "OK ~A~C~C" guid #\Return #\Linefeed)))

(defun agree-unix-fd ()
  "The broker's answer to NEGOTIATE_UNIX_FD, as octets."
  (wire:string-to-utf8 (format nil "AGREE_UNIX_FD~C~C" #\Return #\Linefeed)))

(defun reply-message (serial reply-serial &key signature arguments (type dbus:+method-return+)
                                                error-name)
  "One reply or error message, as a peer would send it."
  (dbus:encode-message type serial
                       :reply-serial reply-serial
                       :error-name error-name
                       :signature (and signature (plusp (length signature)) signature)
                       :arguments arguments))

(defun signal-message (serial path interface member &key signature arguments)
  "One signal message, as a peer would send it."
  (dbus:encode-message dbus:+signal-message+ serial
                       :path path :interface interface :member member
                       :signature (and signature (plusp (length signature)) signature)
                       :arguments arguments))

;;; ---------------------------------------------------------------------------
;;; The capture: what sd-bus actually sent
;;; ---------------------------------------------------------------------------

(defparameter *busctl-hello*
  (octets-of-hex
   "6c0100010000000001000000 6d000000
    01016f00150000002f6f72672f667265656465736b746f702f44427573000000
    03017300 05000000 48656c6c6f 000000
    02017300 14000000 6f72672e667265656465736b746f702e44427573 00000000
    06017300 14000000 6f72672e667265656465736b746f702e44427573 00000000")
  "busctl's Hello, captured from a real system-bus connection.")

(defparameter *busctl-add-match*
  (octets-of-hex
   "6c010401 76000000 02000000 7f000000
    01016f00150000002f6f72672f667265656465736b746f702f44427573000000
    03017300 08000000 4164644d61746368 0000000000000000
    02017300 14000000 6f72672e667265656465736b746f702e44427573 00000000
    06017300 14000000 6f72672e667265656465736b746f702e44427573 00000000
    08016700 017300
    00
    71000000
    747970653d277369676e616c272c73656e6465723d276f72672e667265656465736b746f702e6c6f67696e31272c696e746572666163653d276f72672e667265656465736b746f702e6c6f67696e312e4d616e61676572272c6d656d6265723d2750726570617265466f72536c65657027
    00")
  "busctl's AddMatch for PrepareForSleep, header and body captured separately.")

(defparameter *prepare-for-sleep-rule*
  "type='signal',sender='org.freedesktop.login1',interface='org.freedesktop.login1.Manager',member='PrepareForSleep'")

;;; ---------------------------------------------------------------------------
;;; Decoding what another implementation wrote
;;; ---------------------------------------------------------------------------

(deftest hello-from-busctl-decodes
  (ok (= 128 (length *busctl-hello*)) "the capture is one 128-octet message")
  (let ((message (dbus:decode-message *busctl-hello*)))
    (ok (= dbus:+method-call+ (dbus:message-type message)))
    (ok (= 1 (dbus:message-serial message)))
    (ok (string= "/org/freedesktop/DBus" (dbus:message-path message)))
    (ok (string= "org.freedesktop.DBus" (dbus:message-interface message)))
    (ok (string= "Hello" (dbus:message-member message)))
    (ok (string= "org.freedesktop.DBus" (dbus:message-destination message)))
    (ok (null (dbus:message-signature message)))
    (ok (= 128 (dbus:message-body-start message))
        "Hello's body begins on the next 8-byte boundary, at the end of the message")
    (ok (= 128 (dbus:message-body-end message))
        "an empty body ends where it starts")))

(deftest add-match-from-busctl-decodes
  (ok (= 262 (length *busctl-add-match*)) "the capture's body carries no trailing padding")
  (let* ((message (dbus:decode-message *busctl-add-match*))
         (body (dbus:message-reader message)))
    (ok (= dbus:+method-call+ (dbus:message-type message)))
    (ok (string= "AddMatch" (dbus:message-member message)))
    (ok (string= "s" (dbus:message-signature message)))
    (ok (= 144 (dbus:message-body-start message)))
    (ok (= 262 (dbus:message-body-end message)))
    (ok (string= *prepare-for-sleep-rule* (dbus:reader-string body))
        "the rule survives the capture's string encoding")))

;;; ---------------------------------------------------------------------------
;;; Encoding and the framing rules
;;; ---------------------------------------------------------------------------

(deftest an-encoded-message-has-no-trailing-padding
  (let* ((octets (dbus:encode-message dbus:+method-call+ 2
                                      :path "/org/freedesktop/DBus"
                                      :interface "org.freedesktop.DBus"
                                      :member "AddMatch"
                                      :destination "org.freedesktop.DBus"
                                      :signature "s"
                                      :arguments (list *prepare-for-sleep-rule*)))
         (message (dbus:decode-message octets)))
    (ok (= 262 (length octets))
        "the same fields and body as the capture, so the same total")
    (ok (= 144 (dbus:message-body-start message)))
    (ok (= 262 (dbus:message-body-end message)))
    (ok (= (length octets) (dbus:message-body-end message))
        "nothing follows the body, which is what the bus enforces")
    (ok (zerop (mod (dbus:message-body-start message) 8)))
    (ok (string= *prepare-for-sleep-rule* (dbus:reader-string (dbus:message-reader message))))))

(deftest an-encoded-signal-round-trips
  (let* ((octets (dbus:encode-message dbus:+signal-message+ 9
                                      :path "/org/freedesktop/login1"
                                      :interface "org.freedesktop.login1.Manager"
                                      :member "PrepareForSleep"
                                      :signature "b"
                                      :arguments (list t)))
         (message (dbus:decode-message octets)))
    (ok (= dbus:+signal-message+ (dbus:message-type message)))
    (ok (string= "PrepareForSleep" (dbus:message-member message)))
    (ok (eq t (dbus:reader-boolean (dbus:message-reader message))))
    (ok (= (length octets) (dbus:message-body-end message)))))

(deftest body-alignment-follows-the-message
  (let* ((octets (dbus:encode-message dbus:+method-return+ 3
                                      :reply-serial 1
                                      :signature "us"
                                      :arguments (list 42 "after")))
         (reader (dbus:message-reader (dbus:decode-message octets))))
    (ok (= 42 (dbus:reader-uint32 reader)))
    (ok (string= "after" (dbus:reader-string reader)))))

(deftest a-truncated-body-is-refused
  (ok (signals (dbus:decode-message (subseq *busctl-add-match* 0 200))
               'dbus:dbus-error)))

(deftest an-unknown-endianness-is-refused
  (let ((octets (copy-seq *busctl-hello*)))
    (setf (aref octets 0) #x42)
    (ok (signals (dbus:decode-message octets) 'dbus:dbus-error))))

;;; ---------------------------------------------------------------------------
;;; A scripted bus
;;; ---------------------------------------------------------------------------

(deftest parse-address-takes-a-unix-path
  (ok (string= "/run/dbus/system_bus_socket"
               (dbus:parse-address "unix:path=/run/dbus/system_bus_socket")))
  (ok (signals (dbus:parse-address "tcp:host=localhost") 'dbus:dbus-error))
  (ok (signals (dbus:parse-address "unix:abstract=/tmp/x") 'dbus:dbus-error)))

(defmacro with-scripted-bus ((connection &rest script) &body body)
  "A connection whose broker answers are the concatenation of SCRIPT."
  `(multiple-value-bind (client broker) (ffi:make-socket-pair)
     (unwind-protect
          (progn
            (write-octets broker (concatenate '(vector (unsigned-byte 8)) ,@script))
            (let ((,connection (dbus:connect-fd client)))
              ,@body))
       (ignore-errors (ffi:close-fd broker)))))

(deftest the-handshake-names-the-connection
  (with-scripted-bus (connection (auth-ok) (reply-message 1 1 :signature "s" :arguments '(":1.7")))
    (ok (string= ":1.7" (dbus:connection-unique-name connection)))))

(deftest a-signal-before-the-reply-is-not-lost
  (with-scripted-bus
      (connection
       (auth-ok)
       (signal-message 2 "/org/freedesktop/DBus" "org.freedesktop.DBus" "NameAcquired"
                       :signature "s" :arguments '(":1.9"))
       (reply-message 3 1 :signature "s" :arguments '(":1.9")))
    (ok (string= ":1.9" (dbus:connection-unique-name connection)))
    (let ((queued (dbus:drain-messages connection)))
      (ok (= 1 (length queued)) "the signal that arrived during Hello is kept")
      (ok (string= "NameAcquired" (dbus:message-member (first queued)))))))

(deftest an-error-reply-keeps-its-name-and-text
  (with-scripted-bus
      (connection
       (auth-ok)
       (reply-message 1 1 :signature "s" :arguments '(":1.10"))
       (reply-message 2 2 :type dbus:+error-message+
                             :error-name "org.freedesktop.login1.NoSuchSession"
                             :signature "s"
                             :arguments '("no session for that id")))
    (handler-case
        (progn (dbus:call connection "/org/freedesktop/login1" "org.freedesktop.login1.Manager"
                          "GetSessionByPID"
                          :destination "org.freedesktop.login1" :signature "u"
                          :arguments (list 1))
               (ok nil "the call should have failed"))
      (dbus:dbus-call-error (condition)
        (ok (string= "org.freedesktop.login1.NoSuchSession"
                     (dbus:dbus-call-error-name condition)))
        (ok (string= "no session for that id"
                     (dbus:dbus-call-error-message condition)))))))

(deftest a-refused-handshake-is-an-error
  (multiple-value-bind (client broker) (ffi:make-socket-pair)
    (unwind-protect
         (progn
           (write-octets broker (wire:string-to-utf8 (format nil "REJECTED EXTERNAL~C~C"
                                                             #\Return #\Linefeed)))
           (ok (signals (dbus:connect-fd client) 'dbus:dbus-error)))
      (ignore-errors (ffi:close-fd broker)))))

(deftest a-bus-that-hangs-up-mid-call-is-a-connection-error
  (multiple-value-bind (client broker) (ffi:make-socket-pair)
    (unwind-protect
         (progn
           (write-octets broker (auth-ok))
           (ffi:close-fd broker)
           (ok (signals (dbus:connect-fd client) 'dbus:dbus-connection-error)))
      (ignore-errors (ffi:close-fd broker)))))

;;; ---------------------------------------------------------------------------
;;; Descriptors
;;;
;;; Descriptor passing is a handshake step and a separate write, so the tests are about
;;; the three places it can go wrong: an unnegotiated connection, a body whose index names
;;; nothing, and a message that names more descriptors than arrived.

(deftest a-message-that-names-a-descriptor-round-trips
  (multiple-value-bind (an-end another-end) (ffi:make-socket-pair)
    (unwind-protect
         (multiple-value-bind (octets fds)
             (dbus:encode-message dbus:+method-return+ 4
                                  :reply-serial 2 :signature "h"
                                  :arguments (list an-end))
           (ok (equal (list an-end) fds)
               "the descriptor the body indexes is returned with the octets")
           (let ((reader (dbus:message-reader (dbus:decode-message octets :fds fds))))
             (ok (= an-end (dbus:reader-fd reader))
                 "and the body names it by index")))
      (ignore-errors (ffi:close-fd an-end))
      (ignore-errors (ffi:close-fd another-end)))))

(deftest a-descriptor-index-with-no-descriptors-is-an-error
  (multiple-value-bind (octets fds)
      (dbus:encode-message dbus:+method-return+ 4 :reply-serial 2
                           :signature "h" :arguments (list 0))
    (declare (ignore fds))
    (ok (signals (dbus:reader-fd (dbus:message-reader (dbus:decode-message octets)))
                 'dbus:dbus-error)
        "a message decoded without its descriptors cannot invent one")))

(deftest the-handshake-negotiates-descriptor-passing
  (multiple-value-bind (client broker) (ffi:make-socket-pair)
    (unwind-protect
         (progn
           (write-octets broker (concatenate '(vector (unsigned-byte 8))
                                             (auth-ok) (agree-unix-fd)
                                             (reply-message 1 1 :signature "s"
                                                                  :arguments '(":1.41"))))
           (let ((connection (dbus:connect-fd client :unix-fd t)))
             (ok (dbus:connection-unix-fd-p connection)
                 "AGREE_UNIX_FD is the answer that turns descriptor passing on")))
      (ignore-errors (ffi:close-fd broker)))))

(deftest a-bus-that-refuses-descriptors-still-connects
  (multiple-value-bind (client broker) (ffi:make-socket-pair)
    (unwind-protect
         (progn
           (write-octets broker
                         (concatenate '(vector (unsigned-byte 8))
                                      (auth-ok)
                                      (wire:string-to-utf8
                                       (format nil "ERROR \"no fds here\"~C~C"
                                               #\Return #\Linefeed))
                                      (reply-message 1 1 :signature "s"
                                                           :arguments '(":1.42"))))
           (let ((connection (dbus:connect-fd client :unix-fd t)))
             (ok (not (dbus:connection-unix-fd-p connection))
                 "an ERROR answer leaves the connection usable without descriptors")))
      (ignore-errors (ffi:close-fd broker)))))

(deftest a-descriptor-on-an-unnegotiated-connection-is-refused
  (with-scripted-bus (connection (auth-ok)
                                 (reply-message 1 1 :signature "s" :arguments '(":1.43")))
    (ok (not (dbus:connection-unix-fd-p connection)))
    (ok (signals (dbus:send-octets connection (make-array 1 :element-type '(unsigned-byte 8))
                                   :fds (list 1))
                 'dbus:dbus-error)
        "a descriptor cannot be announced to a bus that never agreed to carry one")))

(deftest descriptors-arrive-with-the-message-that-names-them
  (multiple-value-bind (client broker) (ffi:make-socket-pair)
    (multiple-value-bind (held held-other) (ffi:make-socket-pair)
      (unwind-protect
           (let ((connection nil))
             (write-octets broker (concatenate '(vector (unsigned-byte 8))
                                               (auth-ok) (agree-unix-fd)
                                               (reply-message 1 1 :signature "s"
                                                                    :arguments '(":1.44"))))
             (setf connection (dbus:connect-fd client :unix-fd t))
             (let ((reply (reply-message 2 2 :signature "h" :arguments '(0))))
               (ffi:send-with-ancillary broker reply 0 (length reply) (list held)))
             (let* ((message (dbus:call connection "/org/freedesktop/login1"
                                        "org.freedesktop.login1.Manager" "Inhibit"
                                        :destination "org.freedesktop.login1"
                                        :signature "ssss"
                                        :arguments (list "sleep" "a" "b" "delay")))
                    (fd (dbus:reader-fd (dbus:message-reader message))))
               (ok (ffi:fd-open-p fd) "the reply carries an open descriptor")
               (ok (not (= fd held))
                   "which is the receiver's own number, not the sender's")
               (ignore-errors (ffi:close-fd fd))))
        (ignore-errors (ffi:close-fd broker))
        (ignore-errors (ffi:close-fd held))
        (ignore-errors (ffi:close-fd held-other))))))

(deftest a-message-naming-more-descriptors-than-arrived-breaks-the-connection
  (multiple-value-bind (client broker) (ffi:make-socket-pair)
    (unwind-protect
         (let ((connection nil))
           (write-octets broker (concatenate '(vector (unsigned-byte 8))
                                             (auth-ok) (agree-unix-fd)
                                             (reply-message 1 1 :signature "s"
                                                                  :arguments '(":1.45"))
                                             (reply-message 2 2 :signature "h"
                                                                  :arguments '(0))))
           (setf connection (dbus:connect-fd client :unix-fd t))
           (ok (signals (dbus:call connection "/org/freedesktop/login1"
                                   "org.freedesktop.login1.Manager" "Inhibit"
                                   :destination "org.freedesktop.login1"
                                   :signature "ssss"
                                   :arguments (list "sleep" "a" "b" "delay"))
                        'dbus:dbus-connection-error)
               "a body that indexes a descriptor the peer never sent is not guessed at"))
      (ignore-errors (ffi:close-fd broker)))))
