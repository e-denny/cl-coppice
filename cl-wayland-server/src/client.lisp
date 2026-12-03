;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One client connection from accept to teardown: read and dispatch requests,
;;;; fire the callbacks a batch of them queued, flush events, and release
;;;; everything the peer held.
;;;;
;;;; How a connection ends is the important part (docs/architecture.md §6):
;;;;
;;;;   * a failure the client caused (malformed message, bad id, version
;;;;     violation) becomes wl_display.error, a flush, and a disconnect --
;;;;     never a debugger;
;;;;   * the peer going away (EOF, EPIPE, ECONNRESET) is an orderly teardown;
;;;;   * a Lisp error in the server's own code is logged with a backtrace while
;;;;     the stack is still live, reported to the client as `implementation',
;;;;     and also disconnects: a server that cannot trust its own state must not
;;;;     keep serving that client.
;;;;
;;;; Backpressure lives here too: a client that stops reading stops being read
;;;; from, so the events it generates cannot grow the output buffer
;;;; (docs/protocol-layer.md §2).

(in-package #:wayland.server)

;;; ---------------------------------------------------------------------------
;;; Accept
;;; ---------------------------------------------------------------------------

(defun create-client (display fd &key pid uid gid)
  "Wrap an accepted descriptor in a CLIENT and start serving it.

DISPLAY owns the new connection, FD is the accepted socket, and PID, UID and GID
are the peer credentials the kernel reported at accept time.  CLIENT joins
DISPLAY's client list and gets a reactor source that reads and flushes it.

The wl_display resource (id 1) exists before any message can arrive, because
every client is allowed to call get_registry on it immediately.

Returns the new CLIENT."
  (let* ((id (prog1 (display-next-client-id display)
               (incf (display-next-client-id display))))
         (client (make-instance 'client
                                :id id
                                :display display
                                :fd fd
                                :pid pid
                                :uid uid
                                :gid gid)))
    ;; Oldest first: dispatch order, and the order CLOSE-DISPLAY tears down in.
    (setf (display-clients display)
          (append (display-clients display) (list client)))
    (setf (client-display-resource client)
          (make-resource client
                         1
                         (resolve-interface "wl_display")
                         :version 1
                         :class 'display-resource))
    (setf (client-source client)
          (add-source (display-reactor display) fd
                      :name (format nil "client ~D" id)
                      :interest :read
                      :on-readable
                      (lambda (source events)
                        (declare (ignore source events))
                        (service-client client))
                      :on-writable
                      (lambda (source events)
                        (declare (ignore source events))
                        (flush-client client))))
    (client-log client :info "connected")
    client))

;;; ---------------------------------------------------------------------------
;;; Reading and dispatching
;;; ---------------------------------------------------------------------------

(defun receive-messages (client)
  "Read what CLIENT's socket holds and dispatch every complete message in it.

A message that arrives only in part stays in the input buffer until the rest of
it does; DISPATCH-MESSAGE handles one complete message with its object id,
opcode and a reader over the body.  End of stream and truncated descriptor
arrivals signal, for SERVICE-CLIENT to turn into an ending."
  (pump (client-fd client)
        (client-input client)
        (lambda (object-id opcode reader)
          (dispatch-message client object-id opcode reader))))

(defun service-client (client)
  "One readable event on CLIENT: read and dispatch, fire callbacks, flush.

Every way a connection can fail is caught here and turned into one ending.  A
protocol error, truncated descriptors, a wire error and an I/O error all go
through FAIL-CLIENT, which reports them to the client; end of stream takes the
orderly TEARDOWN-CLIENT path; and a Lisp error from the server's own code is
logged with its backtrace first, reported to the client as `implementation', and
then disconnects.  Nothing escapes to the reactor.

Returns what FLUSH-CLIENT returns, or NIL when the failure path reported an
error to the client first; end of stream returns what TEARDOWN-CLIENT returns."
  (unless (client-closed-p client)
    (handler-case
        (handler-bind
            ((error (lambda (condition)
                      (when (unexpected-error-p condition)
                        (log-internal-error client condition)))))
          (receive-messages client)
          ;; wl_display.sync is answered at the end of the batch, not inside the
          ;; request: that is what makes it a roundtrip (docs/protocol-layer.md §5).
          (run-pending-callbacks client)
          (flush-client client))
      (wl-protocol-error (condition)
        (fail-client client condition))
      (truncated-descriptors (condition)
        (fail-client client (as-protocol-error client condition)))
      (wire-error (condition)
        (fail-client client (as-protocol-error client condition)))
      (connection-closed (condition)
        (declare (ignore condition))
        (teardown-client client))
      (io-error (condition)
        (fail-client client (as-protocol-error client condition)))
      (error (condition)
        (fail-client client (as-internal-error client condition))))))

(defun run-pending-callbacks (client)
  "Fire the wl_callback.done events queued by this batch of requests.

Each callback is destroyed right after its done event, since the id was the
client's and destroying it sends the wl_display.delete_id that frees it.  A
callback the client already destroyed is skipped.

Returns the number of callbacks in the batch."
  (let ((callbacks (nreverse (client-pending-callbacks client))))
    (setf (client-pending-callbacks client) nil)
    (dolist (callback callbacks)
      (unless (resource-destroyed-p callback)
        (wl-callback.done callback 0)
        ;; The callback id was the client's, so destroying it sends delete_id.
        (destroy-resource callback)))
    (length callbacks)))

;;; ---------------------------------------------------------------------------
;;; Flushing and backpressure
;;; ---------------------------------------------------------------------------

(defparameter +output-high-water-mark+ (* 64 1024)
  "Octets of unflushed output above which CLIENT-CONGESTED-P is true.

Clients that do not read must not be able to make the server grow: the buffer
stops growing because the requests that would produce more events stop arriving
(docs/protocol-layer.md §2).  The buffers grow by doubling rather than living in
a fixed 64 KiB ring, so this watermark, and not the ring size, is what bounds a
hostile client.")

;; Compared with the output buffer's size by CLIENT-CONGESTED-P, which is where
;; congestion changes behaviour.
(defun client-congested-p (client)
  (>= (buffer-size (client-output client)) +output-high-water-mark+))

(defun update-client-interest (client)
  "Ask epoll for exactly what CLIENT's state allows.

An empty output buffer asks for read only.  On a congested client it asks for
write only, so a client that is not reading stops generating requests, and the
buffer drains without growing.  Anything in between asks for read and write."
  (let ((source (client-source client)))
    (when source
      (set-source-interest (display-reactor (client-display client))
                           source
                           (cond ((zerop (buffer-size (client-output client))) :read)
                                 ((client-congested-p client) :write)
                                 (t :read-write))))))

(defun flush-client (client)
  "Write as much of CLIENT's out buffer as the socket accepts.

Returns true when the buffer is empty, NIL when the socket said EAGAIN and the
reactor now owns the rest of the write.  Either way the client's epoll interest
is recomputed from the new buffer size, so a congested client stops being read.

Descriptors queued by an event are the server's until they travel: SCM_RIGHTS
duplicates them into the client, so once the write succeeded the server's copies
are closed here.  This is the only place the server can know a descriptor has
left, because the successful write drops the descriptor queue itself
(docs/protocol-layer.md §2).  Closing the copies here is what keeps a keymap
descriptor from leaking one per keyboard bind."
  (unless (client-closed-p client)
    (when (plusp (buffer-size (client-output client)))
      (log-message :debug "client ~D: flushing ~D octets"
                   (client-id client) (buffer-size (client-output client))))
    (loop while (plusp (buffer-size (client-output client)))
          do (let* ((output (client-output client))
                    (descriptors (when (plusp (buffer-fd-count output))
                                   (buffer-fds output)))
                    (written (flush-buffer (client-fd client) output)))
               (when (plusp written)
                 (dolist (descriptor descriptors)
                   (when (fd-open-p descriptor)
                     (close-fd descriptor))))
               (when (zerop written)
                 (update-client-interest client)
                 (return-from flush-client nil))))
    (update-client-interest client)
    t))

(defun flush-all (display)
  "Flush every client of DISPLAY and return how many clients it has left.

Called at the end of every reactor cycle (RUN-ONCE) and by a backend right after
it renders a frame, because events produced outside a client's readable event --
by a timer, an idle, or a backend injecting input -- have no read to carry their
write out.

A client can die between the dispatch that queued an event and this write.  The
render idle is the usual place to notice, because a client that exited while the
compositor was drawing is exactly what an EPIPE on the next flush means.
Tearing it down here, rather than letting the condition escape the reactor, is
what keeps one client's exit from stopping the compositor."
  (log-message :debug "flush-all: ~D client~:P" (length (display-clients display)))
  (dolist (client (copy-list (display-clients display)))
    (unless (client-closed-p client)
      (handler-case (flush-client client)
        (wayland.ffi:io-error ()
          (teardown-client client)))))
  (length (display-clients display)))

;;; ---------------------------------------------------------------------------
;;; Errors
;;; ---------------------------------------------------------------------------

(defun unexpected-error-p (condition)
  "True for a condition the connection layer neither expects nor maps itself.

WL-PROTOCOL-ERROR, WIRE-ERROR, TRUNCATED-DESCRIPTORS and IO-ERROR all have a
handler in SERVICE-CLIENT; anything else came from the server's own code, and
SERVICE-CLIENT logs it with its backtrace before reporting it to the client as
`implementation'."
  (not (or (typep condition 'wl-protocol-error)
           (typep condition 'wire-error)
           (typep condition 'truncated-descriptors)
           (typep condition 'io-error))))

#+sbcl
(defun log-internal-error (client condition)
  "Log a Lisp error with the stack still live, from inside HANDLER-BIND.

The backtrace follows the log line only when the :debug level is enabled,
because formatting it costs more than the line that names the error."
  (client-log client :error "internal error (~A): ~A" (type-of condition) condition)
  (when (log-enabled-p :debug)
    (let ((*print-right-margin* 120))
      (format *log-stream* "~&~A~%" (with-output-to-string (stream)
                                      (sb-debug:print-backtrace
                                       :stream stream :count 30))))))

#-sbcl
(defun log-internal-error (client condition)
  (client-log client :error "internal error (~A): ~A" (type-of condition) condition))

(defun as-protocol-error (client condition &key (object-id 1)
                                            (code +error-invalid-method+))
  "CONDITION, which the client caused, re-expressed as the protocol error it is.

OBJECT-ID is the object named in wl_display.error and defaults to 1, the
wl_display resource, for a failure that has no better object to blame; CODE is
the wl_display.error code and defaults to +error-invalid-method+.  The printed
CONDITION becomes the message the client reads.  Returns a WL-PROTOCOL-ERROR for
CLIENT."
  (make-condition 'wl-protocol-error
                  :client client
                  :object-id object-id
                  :code code
                  :message (princ-to-string condition)))

;; The server caused this one, so the client is told `implementation': the
;; connection dies because of a fault on this side, not because of its requests.
(defun as-internal-error (client condition)
  (make-condition 'wl-protocol-error
                  :client client
                  :object-id 1
                  :code +error-implementation+
                  :message (format nil "compositor internal error: ~A" condition)))

(defun send-client-error (client object-id code message)
  "Send wl_display.error on CLIENT's wl_display resource.

OBJECT-ID is the object the client will see named, CODE the wl_display.error
code, and MESSAGE the text it reads.  Nothing is sent when the client's
wl_display resource is already destroyed.

The flush afterwards is best effort: a client that will not take the error is
gone anyway, and the teardown that follows is what matters, not this write."
  (let ((display (client-display-resource client)))
    (when (and display (not (resource-destroyed-p display)))
      (wl-display.error display object-id code message)
      ;; A client that will not take the error is gone anyway; the teardown
      ;; below is what matters, not this write.
      (handler-case (flush-client client)
        (wayland.ffi:io-error () nil)))))

(defun fail-client (client condition)
  "Report CONDITION to CLIENT as wl_display.error, then disconnect it.

The error names the object CONDITION blames, or wl_display when it blames none,
and is logged at :error for an implementation failure and at :warn for anything
else.  Returns NIL, and CONDITION never escapes, so a HANDLER-CASE clause can
call this and let its value be the clause's value."
  (let ((object-id (or (wl-protocol-error-object-id condition) 1))
        (code (wl-protocol-error-code condition)))
    (client-log client (if (= code +error-implementation+) :error :warn)
                "disconnecting: ~A" condition)
    (send-client-error client object-id code (wl-protocol-error-message condition))
    (teardown-client client))
  nil)

;;; ---------------------------------------------------------------------------
;;; Registries
;;; ---------------------------------------------------------------------------

(defun client-registries (client)
  "Return every live wl_registry of CLIENT, oldest first.

A client may call get_registry more than once, and each registry gets its own
copy of the global list: registries are objects like any other.  A destroyed
registry is left out."
  (loop for resource in (reverse (client-resources client))
        when (and (typep resource 'registry)
                  (not (resource-destroyed-p resource)))
          collect resource))

;;; ---------------------------------------------------------------------------
;;; Teardown
;;; ---------------------------------------------------------------------------

(defun teardown-client (client)
  "The one way a connection ends: end of stream, protocol error, or shutdown.

Idempotent: a second call on the same CLIENT does nothing.  It unregisters the
client's reactor source, destroys its live resources in reverse creation order,
drops the pending callbacks and new ids, resets the input buffer, closes the
descriptors still queued in the output buffer, closes the socket, and unlinks
CLIENT from its display.

Descriptors are closed here and nowhere else: the socket, the descriptors that
arrived but that no message claimed, and any descriptor queued in the output
buffer that never went out (docs/architecture.md §7).  Returns true."
  (unless (client-closed-p client)
    (setf (client-closed-p client) t)
    (when (client-source client)
      (remove-source (display-reactor (client-display client)) (client-source client))
      (setf (client-source client) nil))
    (dolist (resource (client-resources client))
      (unless (resource-destroyed-p resource)
        (destroy-resource resource)))
    (setf (client-resources client) nil)
    (setf (client-pending-callbacks client) nil)
    (setf (client-pending-new-ids client) nil)
    (reset-input-buffer (client-input client))
    (dolist (fd (buffer-fds (client-output client)))
      (close-fd fd))
    (clear-message-buffer (client-output client))
    (close-fd (client-fd client))
    (setf (display-clients (client-display client))
          (remove client (display-clients (client-display client))))
    (client-log client :info "disconnected"))
  t)

(defun disconnect-client (client)
  "End CLIENT's connection deliberately, when the compositor decides rather than
the wire.

No wl_display.error is sent; the client sees its socket close.  TEARDOWN-CLIENT
does the work and is idempotent, so calling this on a client that has already
gone is safe.  Returns true."
  (teardown-client client))
