;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Transport for a Wayland connection: message buffers go out, the message
;;;; stream comes in.
;;;;
;;;; WAYLAND.WIRE owns the octets; this file owns the socket.  SOCKET-PATH
;;;; answers where the socket lives, which both ends need.  FLUSH-BUFFER writes
;;;; an outbound buffer and its descriptors and trims what the socket accepted.
;;;; PUMP receives into an INPUT-BUFFER, splits whole messages out of the stream
;;;; and leaves the partial tail for the next read.
;;;;
;;;; Descriptors are what make the transport more than a byte pipe.  They ride
;;;; with the first octets of a write, exactly as libwayland does, and the
;;;; receiver queues them in arrival order and hands them to messages in
;;;; argument order; attaching them later, or reordering them, would give a peer
;;;; descriptors that belong to a different message.

(in-package #:wayland.io)

;;; ---------------------------------------------------------------------------
;;; Where the socket lives
;;; ---------------------------------------------------------------------------
;;
;; Both ends need this rule and neither owns it: WAYLAND_DISPLAY names the
;; socket, an absolute name is used as-is (the nested and CI case), and
;; otherwise the socket lives in $XDG_RUNTIME_DIR.  The client connects to that
;; path; the server creates the socket there.

(define-condition socket-path-error (error)
  ((detail :initarg :detail :reader socket-path-error-detail))
  (:report (lambda (condition stream)
             (format stream "cannot determine the socket path: ~A"
                     (socket-path-error-detail condition)))))

(defun socket-path (&key display-name
                         (wayland-display (uiop:getenv "WAYLAND_DISPLAY"))
                         (runtime-dir (uiop:getenv "XDG_RUNTIME_DIR")))
  "Return the filesystem path of the Wayland socket to use.

DISPLAY-NAME, when non-NIL, wins over WAYLAND-DISPLAY, which wins over the name
\"wayland-0\"; passing NIL for both is how a caller asks for the bare default
regardless of the environment.  WAYLAND-DISPLAY defaults to $WAYLAND_DISPLAY
and RUNTIME-DIR to $XDG_RUNTIME_DIR, both read at call time.  A name may be
absolute, which is how a nested compositor names its socket; any other name
lives in RUNTIME-DIR, with redundant trailing slashes removed.

Returns the path as a string.  Signals SOCKET-PATH-ERROR when the effective
name is empty, or when the name is relative and RUNTIME-DIR is unset.  Only the
path is computed here: the client connects to it and the server creates it."
  (let ((name (or display-name wayland-display "wayland-0")))
    (cond
      ((zerop (length name))
       (error 'socket-path-error :detail "WAYLAND_DISPLAY is empty"))
      ((char= (char name 0) #\/)
       name)
      ((null runtime-dir)
       (error 'socket-path-error
              :detail "XDG_RUNTIME_DIR is not set, and WAYLAND_DISPLAY is not an absolute path"))
      (t
       (format nil "~A/~A" (string-right-trim "/" runtime-dir) name)))))

;;; ---------------------------------------------------------------------------
;;; Outbound
;;; ---------------------------------------------------------------------------

(defun flush-buffer (socket buffer)
  "Write as much of BUFFER as the socket accepts and return the octets written.

SOCKET is the file descriptor and BUFFER a WAYLAND.WIRE:MESSAGE-BUFFER, whose
queued descriptors are attached to this write.  A return of zero means nothing
was written and nothing was consumed: either BUFFER was already empty, or the
socket answered EAGAIN.  A short write trims only the octets that went out and
still empties the descriptor queue, because the descriptors traveled with those
octets.

Returns a non-negative octet count."
  (let ((size (buffer-size buffer)))
    (when (zerop size)
      (return-from flush-buffer 0))
    (let ((written (wayland.ffi:send-with-ancillary
                    socket
                    (buffer-octets buffer)
                    0 size
                    (buffer-fds buffer))))
      (when (plusp written)
        (trim-buffer buffer written :drop-fds t))
      written)))

;;; ---------------------------------------------------------------------------
;;; Inbound
;;; ---------------------------------------------------------------------------

(defstruct (input-buffer (:constructor %make-input-buffer (octets size fds)))
  ;; A simple array with an explicit size: recvmsg writes straight into the free
  ;; tail through a pinned pointer.
  (octets (make-array 65536 :element-type '(unsigned-byte 8))
          :type (simple-array (unsigned-byte 8) (*)))
  (size 0 :type fixnum)
  ;; Descriptors that have arrived but that no message has claimed yet, in
  ;; arrival order.
  (fds '() :type list))

(defun make-input-buffer (&key (capacity 65536))
  (%make-input-buffer (make-array (max capacity 1)
                                  :element-type '(unsigned-byte 8))
                      0
                      nil))

(defun input-buffer-capacity (input-buffer)
  "Allocated octets, which a caller checking a growth bound compares against."
  (length (input-buffer-octets input-buffer)))

(defun input-buffer-pending-octets (input-buffer)
  "Octets received but not yet part of a whole message."
  (input-buffer-size input-buffer))

(defun input-buffer-pending-fds (input-buffer)
  "Descriptors received but not yet claimed by a message."
  (input-buffer-fds input-buffer))

(defun reset-input-buffer (input-buffer &key (close-fds t))
  "Discard pending octets and the descriptor queue, returning how many closed.

For when the stream can no longer be trusted -- a protocol error, a dead
connection, or a fuzzer feeding garbage -- rather than between ordinary partial
messages.  Queued descriptors are duplicates the kernel made for this process
and nobody else will close them, so they are closed here; pass :CLOSE-FDS NIL
when the caller has already taken ownership of them.

Returns the number of descriptors closed, which is zero for :CLOSE-FDS NIL."
  (let ((fds (input-buffer-fds input-buffer)))
    (when close-fds
      (dolist (fd fds) (wayland.ffi:close-fd fd)))
    (setf (input-buffer-size input-buffer) 0)
    (setf (input-buffer-fds input-buffer) nil)
    (if close-fds (length fds) 0)))

(defun ensure-input-room (input-buffer extra)
  (let* ((octets (input-buffer-octets input-buffer))
         (size (input-buffer-size input-buffer))
         (capacity (length octets))
         (needed (+ size extra)))
    (when (> needed capacity)
      (let ((new (make-array (max needed (* 2 capacity) 1024)
                             :element-type '(unsigned-byte 8))))
        (replace new octets :end2 size)
        (setf (input-buffer-octets input-buffer) new)))
    input-buffer))

(defun pump (socket input-buffer handler &key (max-receives 16))
  "Read what the socket has, then dispatch every complete message to HANDLER.

HANDLER is called once per message with (OBJECT-ID OPCODE READER), where READER
is a WAYLAND.WIRE:READER over the message body.  Descriptors are offered to the
decoder in arrival order and claimed as READER-FDS-CONSUMED reports them, so a
handler that reads fewer descriptors than the message carried leaves the rest
queued for the next message; that is a protocol-layer bug this function does
not try to catch.

At most MAX-RECEIVES receive calls (default 16) are made per call, so a socket
that keeps producing data cannot hold the caller's loop for an unbounded time.
Receiving also stops at EAGAIN and at end of stream.

Returns the number of messages dispatched.  Signals TRUNCATED-DESCRIPTORS, after
closing the descriptors that did arrive, when the kernel had to drop some: an
argument has been lost, so the connection cannot be trusted and the complete
messages already buffered are not dispatched.  Signals
WAYLAND.FFI:CONNECTION-CLOSED at end of stream, after dispatching what arrived."
  (let ((eof nil))
    (loop repeat max-receives
      do (ensure-input-room input-buffer 1)
      (multiple-value-bind (count fds truncated-p eof-p)
          (wayland.ffi:receive-with-ancillary
           socket
           (input-buffer-octets input-buffer)
           (input-buffer-size input-buffer)
           (length (input-buffer-octets input-buffer))
           :fds-max +max-fds-per-flush+)
        (when truncated-p
          ;; Descriptors are already lost; close the ones that did arrive so
          ;; they do not join the leak, and let the connection die.
          (dolist (fd fds)
            (wayland.ffi:close-fd fd))
          (error 'truncated-descriptors :count (length fds)))
        (when fds
          (setf (input-buffer-fds input-buffer)
                (nconc (input-buffer-fds input-buffer) fds)))
        (incf (input-buffer-size input-buffer) count)
        (when eof-p
          (setf eof t)
          (return))
        (when (zerop count)
          (return))))                   ; EAGAIN: nothing more yet.
    (let ((dispatched (drain-input input-buffer handler)))
      (when eof
        (error 'wayland.ffi:connection-closed
               :operation 'pump
               :errno wayland.ffi:+epipe+))
      dispatched)))

(define-condition truncated-descriptors (error)
  ((count :initarg :count :reader truncated-descriptors-count))
  (:report (lambda (condition stream)
             (format stream
                     "received descriptors were truncated (~D arrived, more were dropped); the connection cannot be trusted"
                     (truncated-descriptors-count condition)))))

(defun drain-input (input-buffer handler)
  "Dispatch every complete message in INPUT-BUFFER, keeping the partial tail.

Messages are dispatched in stream order, and the descriptors each one claims are
removed from the queue before the next is decoded.  Octets that form no whole
message are moved to the front of the vector, so the next read appends after
them.

Returns the number of messages dispatched."
  (let* ((octets (input-buffer-octets input-buffer))
         (end (input-buffer-size input-buffer))
         (start 0)
         (dispatched 0))
    (loop
      (multiple-value-bind (object-id opcode size)
          (decode-header octets :start start :end end)
        (unless object-id
          (return))                     ; Not even a full header yet.
        (when (> (+ start size) end)
          (return))                     ; A header, but not the body yet.
        (let ((reader (make-reader octets
                                   :start (+ start +header-size+)
                                   :end (+ start size)
                                   :fds (coerce (input-buffer-fds input-buffer)
                                                'vector))))
          (funcall handler object-id opcode reader)
          (let ((claimed (reader-fds-consumed reader)))
            (when (plusp claimed)
              (setf (input-buffer-fds input-buffer)
                    (nthcdr claimed (input-buffer-fds input-buffer)))))
          (incf start size)
          (incf dispatched))))
    (when (plusp start)
      (replace octets octets :start1 0 :start2 start :end2 end)
      (setf (input-buffer-size input-buffer) (- end start)))
    dispatched))
