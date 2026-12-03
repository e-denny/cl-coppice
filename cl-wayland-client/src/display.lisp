;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The display: one socket, one reactor and one table of objects.
;;;;
;;;; wl_display is object 1 and is the display itself, which is why DISPLAY is a
;;;; subclass of PROXY: (proxy-id display) is 1, so a request method treats the
;;;; display like any other object.
;;;;
;;;; Outbound requests accumulate in one buffer and are flushed in batches, as
;;;; libwayland does: a burst of create_surface/attach/commit costs one writev
;;;; rather than three.  EAGAIN is not an error; the socket source switches to
;;;; read-write interest and the reactor calls back once the socket drains.
;;;;
;;;; Inbound, the socket is just a reactor source: readable means there are
;;;; messages, and WAYLAND.IO:PUMP turns the stream back into them for
;;;; DISPATCH-MESSAGE, which hands each one to the object it names.  This is the
;;;; client half of the protocol layer (docs/protocol-layer.md §6).

(in-package #:wayland.client)

;;; ---------------------------------------------------------------------------
;;; The display
;;; ---------------------------------------------------------------------------

(defclass display (proxy)
  ((socket :initarg :socket :reader display-socket)
   (reactor :initarg :reactor :reader display-reactor)
   (input :initform (make-input-buffer) :reader display-input)
   (output :initform (make-message-buffer :capacity 4096) :reader display-output)
   ;; Ids and objects live in one table (wayland.object): the client half of the
   ;; shared namespace, 2 .. +CLIENT-ID-MAX+, allocated lowest-free-first.
   (objects :initform (make-object-table) :reader display-objects)
   (source :initform nil :accessor display-source)
   (closed-p :initform nil :accessor display-closed-p))
  (:documentation
   "A connection to a compositor: one socket, one reactor, one object table.

Each slot has an accessor.  SOCKET is the connected file descriptor, REACTOR the
event loop that watches it, and SOURCE the reactor source for that socket, which
is NIL once the display is disconnected.  INPUT holds the bytes read but not yet
turned into messages, OUTPUT the encoded requests waiting for a flush.  OBJECTS
maps ids to proxies, and CLOSED-P is the flag that makes DISCONNECT idempotent.
DISCONNECT closes the socket and the reactor and drops the source."))

;;; ---------------------------------------------------------------------------
;;; Where the socket lives
;;; ---------------------------------------------------------------------------

(defun socket-path (&key display-name
                         (wayland-display (uiop:getenv "WAYLAND_DISPLAY"))
                         (runtime-dir (uiop:getenv "XDG_RUNTIME_DIR")))
  "The path of the socket to connect to, as a string (docs/protocol-layer.md §5).

DISPLAY-NAME is a bare socket name and defaults to NIL.  WAYLAND-DISPLAY is the
value of the WAYLAND_DISPLAY environment variable, read at call time, and may be
a bare name or an absolute path.  RUNTIME-DIR is $XDG_RUNTIME_DIR, where a bare
name is resolved.  A name is taken from DISPLAY-NAME first, then
WAYLAND-DISPLAY, then the built-in default name wayland-0.

The rule itself lives in WAYLAND.IO:SOCKET-PATH, because the server creates the
socket the client connects to and the two must agree on its name.  Here a
WAYLAND.IO:SOCKET-PATH-ERROR is re-signalled as a CLIENT-ERROR, the condition
this package reports everything in, so a caller sees one condition type when the
environment does not name a usable socket."
  (handler-case
      (wayland.io:socket-path :display-name display-name
                              :wayland-display wayland-display
                              :runtime-dir runtime-dir)
    (wayland.io:socket-path-error (condition)
      (error 'client-error :detail (wayland.io:socket-path-error-detail condition)))))

;;; ---------------------------------------------------------------------------
;;; Connecting
;;; ---------------------------------------------------------------------------

(defun connect (&key display-name path)
  "Connect to a compositor and return the new DISPLAY.

PATH is a socket path to connect to directly and defaults to NIL.  DISPLAY-NAME
is a bare socket name and also defaults to NIL.  When PATH is NIL the path comes
from SOCKET-PATH, which resolves DISPLAY-NAME against WAYLAND_DISPLAY and then
$XDG_RUNTIME_DIR.

Signals CONNECTION-FAILED, carrying the path and the underlying IO-ERROR, when
the connect itself fails."
  (let ((path (or path (socket-path :display-name display-name))))
    (handler-case
        (make-display-from-fd (connect-unix-socket path))
      (io-error (condition)
        (error 'connection-failed :path path :cause condition)))))

(defun make-display-from-fd (fd &key (reactor (make-reactor)))
  "Wrap the already connected socket FD in a display and return it.

FD is a connected unix socket.  REACTOR is the event loop that will watch it and
defaults to a fresh one from MAKE-REACTOR; tests pass their own and connect FD
through a socket pair.

The display takes ownership of FD and REACTOR: DISCONNECT closes both.  The new
display becomes its own proxy, id 1, interface wl_display, and a readable reactor
source is installed so that arriving bytes reach RECEIVE-MESSAGES."
  (let ((display (make-instance 'display
                                :id 1
                                :interface (resolve-interface "wl_display")
                                :version 1
                                :socket fd
                                :reactor reactor)))
    (setf (proxy-display display) display)
    (object-table-set (display-objects display) 1 display)
    (setf (display-source display)
          (add-source reactor fd
                      :name "wayland display"
                      :interest :read
                      :on-readable
                      (lambda (source events)
                        (declare (ignore source events))
                        (receive-messages display))
                      :on-writable
                      (lambda (source events)
                        (declare (ignore source events))
                        (flush display))))
    display))

(defmacro with-open-display ((display &rest arguments) &body body)
  "Run BODY with DISPLAY bound to a fresh connection, then disconnect.

DISPLAY is the variable to bind; CONNECT is called with ARGUMENTS, so
(WITH-OPEN-DISPLAY (display) ...) reads the name from the environment, and a
:PATH argument names a socket directly.  DISCONNECT runs in the cleanup, so the
connection is closed even when BODY signals.

Returns the value of the last form in BODY."
  `(let ((,display (connect ,@arguments)))
     (unwind-protect (progn ,@body)
       (disconnect ,display))))

(defun disconnect (display)
  "Close DISPLAY and release what it owns.  Idempotent.

DISPLAY is marked closed first, so a second call does nothing.  The reactor
source is removed, the socket descriptor is closed, the reactor is closed, and
the display proxy is marked destroyed, which makes later requests on it signal
DESTROYED-PROXY.  DISCONNECT is the only way a display goes away.

Returns T."
  (unless (display-closed-p display)
    (setf (display-closed-p display) t)
    (when (display-source display)
      (remove-source (display-reactor display) (display-source display))
      (setf (display-source display) nil))
    (close-fd (display-socket display))
    (close-reactor (display-reactor display))
    ;; The object table dies with the display: its entries are proxies the GC
    ;; collects, and a closed connection has no ids left to reclaim from the
    ;; server.
    (setf (proxy-destroyed-p display) t))
  t)

;;; ---------------------------------------------------------------------------
;;; Outbound
;;; ---------------------------------------------------------------------------

(defun pending-output-p (display)
  (plusp (buffer-size (display-output display))))

(defun update-source-interest (display)
  "Set the socket source's interest from whether output is waiting.

Writability is requested only while the output buffer holds bytes; interest is
read alone once it is empty, so a level-triggered epoll does not report the
socket writable on every cycle for nothing."
  (let ((source (display-source display)))
    (when source
      (set-source-interest (display-reactor display) source
                           (if (pending-output-p display) :read-write :read)))))

(defun flush (display)
  "Write as much of the output buffer as the socket accepts.

Source interest is updated on the way out, so writability is asked for exactly as
long as bytes remain.

Returns true when the buffer is empty, and NIL when the socket made us stop with
EAGAIN; the reactor then calls back on writability.  Does nothing and returns NIL
when DISPLAY is already closed."
  (unless (display-closed-p display)
    (loop while (pending-output-p display)
          do (let ((written (flush-buffer (display-socket display)
                                          (display-output display))))
               (when (zerop written)
                 (update-source-interest display)
                 (return-from flush nil))))
    (update-source-interest display)
    t))

;;; ---------------------------------------------------------------------------
;;; Inbound
;;; ---------------------------------------------------------------------------

(defun receive-messages (display)
  "Read everything the socket offers and dispatch each complete message in it.

Bytes that do not yet make up a whole message stay in the input buffer until the
next readable event."
  (pump (display-socket display)
        (display-input display)
        (lambda (object-id opcode reader)
          (dispatch-message display object-id opcode reader))))

(defun dispatch-message (display object-id opcode reader)
  "Decode one message on DISPLAY and hand it to the object it names.

OBJECT-ID is the id from the message header, OPCODE its opcode, and READER the
wire reader positioned after the header.  Signals UNKNOWN-OBJECT for an id the
table does not hold.  The decoded arguments must consume the message exactly:
bytes left over signal PROTOCOL-ERROR, because they mean the schema and the wire
disagree about the event."
  (let ((object (object-for-id display object-id)))
    (unless object
      (error 'unknown-object :id object-id :opcode opcode))
    (let* ((interface (proxy-interface object))
           (event (interface-event (interface-name interface) opcode)))
      (when (eq (message-kind event) :request)
        ;; Unreachable through INTERFACE-EVENT; if it ever fires, the generated
        ;; metadata filed a request under an event list and nothing above this
        ;; layer can be trusted.
        (error 'protocol-error
               :interface (interface-name interface)
               :message (format nil "opcode ~D of ~A is a request, not an event"
                                opcode (interface-name interface))))
      (let ((arguments (loop for argument in (message-args event)
                             collect (decode-argument argument display reader))))
        (unless (reader-done-p reader)
          (error 'protocol-error
                 :interface (interface-name interface)
                 :message (format nil "event ~A left ~D octet~:P undecoded; schema and wire disagree"
                                  (message-name event) (reader-remaining reader))))
        (handle-event display object event arguments)))))

(defun handle-event (display object event arguments)
  "Handle the wl_display events the connection layer owns, else the object's.

The wl_display.error event signals DISPLAY-ERROR, because a protocol error ends
the connection.  The wl_display.delete_id event returns the id to circulation.
Any other event goes to RUN-EVENT-HANDLERS."
  (let ((name (message-name event))
        (interface (interface-name (proxy-interface object))))
    (cond
      ;; A protocol error ends the connection, as in libwayland: no request can
      ;; repair a client the compositor refuses to talk to.
      ((and (string= interface "wl_display") (string= name "error"))
       (destructuring-bind (object-id code message) arguments
         (error 'display-error :object-id object-id :code code :message message)))
      ;; The server destroyed an object it created for the client (a sync
      ;; callback, most often), so the id comes back into circulation.  Users do
      ;; not see this event.
      ((and (string= interface "wl_display") (string= name "delete_id"))
       (release-object display (first arguments))
       nil)
      (t
       (run-event-handlers object event arguments)))))

(defun event-keyword (event)
  "The keyword EVENT dispatches under: wl_registry.global_remove becomes
:GLOBAL-REMOVE.

Wire names use underscores and Lisp code matches on the hyphenated keyword."
  (intern (string-upcase (substitute #\- #\_ (message-name event))) :keyword))

(defun run-event-handlers (object event arguments)
  "Call the object's hooks, then a method specialised on the event function.

Both dispatch models share one schema: a hook is the quick way to observe an
event, a method is how one interface gets behaviour of its own.  Hooks run first,
then the method when the event names a generic function with an applicable method
for OBJECT.  Each event is handled at most once by each mechanism.

Returns NIL."
  (let ((keyword (event-keyword event)))
    (dolist (hook (proxy-hooks object))
      (apply hook keyword arguments))
    (let* ((symbol (message-symbol event))
           (function (and symbol (fboundp symbol) (fdefinition symbol))))
      (when (and function
                 (typep function 'generic-function)
                 (compute-applicable-methods function (cons object arguments)))
        (apply function object arguments))))
  nil)

;;; ---------------------------------------------------------------------------
;;; The loop
;;; ---------------------------------------------------------------------------

(defun dispatch (display &key timeout)
  "Run one reactor cycle on DISPLAY: read what arrived, dispatch it, run timers
and idles.

TIMEOUT is a number of seconds to wait for something to happen and defaults to
NIL, which blocks until it does.  Returns the number of callbacks RUN-ONCE
reports, and NIL when DISPLAY is already closed."
  (unless (display-closed-p display)
    (run-once (display-reactor display) :timeout timeout)))

(defmethod wl-display.sync ((display display))
  "Send wl_display.sync and return the wl_callback proxy it creates.

The callback's done event arrives after the compositor has processed every
request sent before this one, which is what gives ROUNDTRIP its meaning and makes
a sync a barrier.  Signals DESTROYED-PROXY when DISPLAY is no longer usable."
  (check-live display)
  (let ((callback (allocate-proxy display "wl_callback" :version 1)))
    (send-request display (interface-request "wl_display" 0) (proxy-id callback))
    callback))

(defun roundtrip (display &key (timeout 10))
  "Send a sync and dispatch until its done event arrives.

TIMEOUT is the number of seconds to wait for that event and defaults to 10.
Signals ROUNDTRIP-TIMEOUT if the callback does not complete within TIMEOUT, and
DISPLAY-ERROR if the server reports a protocol error first.

Returns true.  Requests queued by the events handled along the way are flushed
before returning, so a caller that never touches the socket again still gets its
requests to the compositor."
  (let* ((callback (wl-display.sync display))
         (done nil))
    (push (lambda (event &rest arguments)
            (declare (ignore arguments))
            (when (eq event :done)
              (setf done t)))
          (proxy-hooks callback))
    (flush display)
    (let ((deadline (+ (monotonic-now) timeout)))
      (loop until done
            do (let ((remaining (- deadline (monotonic-now))))
                 (when (<= remaining 0)
                   (error 'roundtrip-timeout :seconds timeout))
                 (dispatch display :timeout remaining))))
    ;; Anything a hook queued goes out now, so a caller that never touches the
    ;; socket again still gets its requests to the compositor.
    (flush display)
    t))
