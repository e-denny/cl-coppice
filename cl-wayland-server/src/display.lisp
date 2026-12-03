;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The display: one listening socket, the clients connected to it, the globals
;;;; it offers, and the reactor cycles that serve them.
;;;;
;;;; MAKE-DISPLAY resolves the socket name, takes the lock, binds and listens,
;;;; and registers the accept source.  RUN-ONCE runs one reactor cycle and then
;;;; flushes every client's queued events; RUN repeats cycles until something
;;;; asks to stop.  There is no thread and no hidden loop: the compositor owns
;;;; the loop and calls these functions from it, so one thread owns all protocol
;;;; state, and re-entering a cycle from inside a callback is an error.
;;;;
;;;; Serials are issued per display and remembered in a bounded window, so a
;;;; client can only echo a number the server sent it recently.

(in-package #:wayland.server)

;;; ---------------------------------------------------------------------------
;;; Creating and closing
;;; ---------------------------------------------------------------------------

(defun make-display (&key (display-name (uiop:getenv "WAYLAND_DISPLAY"))
                          (runtime-dir (uiop:getenv "XDG_RUNTIME_DIR"))
                          (reactor (make-reactor))
                          (accept-budget 16))
  "Create a listening socket for DISPLAY-NAME and start accepting clients.

DISPLAY-NAME defaults to $WAYLAND_DISPLAY, falling back to \"wayland-0\"; an
absolute name is used as-is, which is how a nested compositor or a test gets its
own socket.  RUNTIME-DIR defaults to $XDG_RUNTIME_DIR and holds the socket and
its lock file.  REACTOR defaults to a new reactor, and CLOSE-DISPLAY closes it
whichever way it arrived.  ACCEPT-BUDGET caps the connections one readable
event accepts (default 16, clamped to at least 1).

Returns the new DISPLAY.  Signals SOCKET-CONDITION when the name cannot be
resolved or the socket cannot be bound, and SOCKET-IN-USE when another process
holds the lock."
  (let* ((name (or display-name "wayland-0"))
         (path (handler-case
                   (wayland.io:socket-path :display-name name
                                           :runtime-dir runtime-dir)
                 (wayland.io:socket-path-error (condition)
                   (error 'socket-condition
                          :path name
                          :cause condition
                          :detail "cannot resolve the socket name")))))
    (multiple-value-bind (socket-fd lock-fd) (open-display-socket path)
      (let ((display (make-instance 'display
                                    :reactor reactor
                                    :name name
                                    :socket-path path
                                    :socket-fd socket-fd
                                    :lock-fd lock-fd
                                    :accept-budget (max 1 accept-budget))))
        (setf (display-source display)
              (add-source reactor socket-fd
                          :name "wayland socket"
                          :interest :read
                          :on-readable
                          (lambda (source events)
                            (declare (ignore source events))
                            (accept-pending-clients display))))
        (log-message :info "listening on ~A" path)
        display))))

(defun close-display (display)
  "Stop accepting, disconnect every client, and remove the socket file.

DISPLAY's accept source is removed from its reactor, every client is torn down,
the socket and lock descriptors and their files are released, and the reactor
is closed.  A second call does nothing, so a shutdown path that may run twice is
safe.

Returns T."
  (unless (display-closed-p display)
    (setf (display-closed-p display) t)
    (when (display-source display)
      (remove-source (display-reactor display) (display-source display))
      (setf (display-source display) nil))
    (dolist (client (copy-list (display-clients display)))
      (teardown-client client))
    (close-display-socket (display-socket-path display)
                          (display-socket-fd display)
                          (display-lock-fd display))
    (close-reactor (display-reactor display))
    (log-message :info "closed ~A" (display-socket-path display)))
  t)

;;; ---------------------------------------------------------------------------
;;; Accepting
;;; ---------------------------------------------------------------------------

(defun accept-pending-clients (display)
  "Accept connections on DISPLAY until its accept budget is used up.

Returns the number accepted.  A connection from another user is refused and
closed by ACCEPT-PEER, which also ends the pass.  The budget is what keeps a
connect storm from starving the clients that are already connected:
level-triggered epoll reports the socket again next cycle, so nothing is lost by
stopping early."
  (let ((accepted 0))
    (loop repeat (display-accept-budget display)
          do (multiple-value-bind (fd pid uid gid) (accept-peer display)
               (unless fd (return))
               (create-client display fd :pid pid :uid uid :gid gid)
               (incf accepted)))
    accepted))

;;; ---------------------------------------------------------------------------
;;; The loop
;;; ---------------------------------------------------------------------------

(defun run-once (display &key timeout)
  "Run one cycle of DISPLAY's reactor, then flush every client.

The cycle runs the reactor's commands, waits for readiness, dispatches the ready
sources, fires the timers that are due, then runs the queued idles once.
TIMEOUT, in seconds, limits the wait; NIL leaves the wait to the nearest timer
deadline alone.

Returns the number of callbacks the cycle dispatched, which is 0 when it had
nothing to do.  Client output queued by any of those callbacks is written before
this returns.  The flush belongs here, at the end of every cycle, and not only
where events are produced: a compositor that queues events outside a client's
readable event (a backend injecting input, a timer, an idle) would otherwise
leave them in the buffer until something unrelated flushed.
libwayland-server's loop flushes its clients every iteration for the same
reason."
  (prog1 (wayland.reactor:run-once (display-reactor display) :timeout timeout)
    (flush-all display)))

(defun run (display &key timeout stop)
  "Run cycles of DISPLAY's reactor until something asks to stop.

Cycles continue until REQUEST-STOP is called on the reactor, the STOP predicate
(called once per cycle) returns true, or TIMEOUT seconds have elapsed.  TIMEOUT
is measured on the monotonic clock from the start of this call; NIL means no
limit.

Returns :STOPPED or :TIMEOUT.  This is the compositor's main loop.  Errors from
client callbacks are handled inside SERVICE-CLIENT and do not escape it;
conditions raised by other sources, timers or idles propagate to the caller."
  (wayland.reactor:run (display-reactor display) :timeout timeout :stop stop))

;;; ---------------------------------------------------------------------------
;;; Serials
;;; ---------------------------------------------------------------------------

(defparameter +recent-serial-limit+ 64
  "How many issued serials stay valid for a client to echo back.

A serial is a capability, not an identity: a client that can name one is allowed
to act on it (start a grab, take a selection).  Keeping the last 64 is long
enough for a click-to-request round trip to complete and short enough that a
stale serial from an earlier interaction cannot be replayed into a new one.")

(defun display-next-serial (display)
  "Issue the next serial for DISPLAY and remember it as recent.

Returns a 32-bit serial, one more than the previous and wrapped at 32 bits.
Every serial the server sends -- enter, leave, button, key, configure, ping --
comes from here, so a client can only ever echo one the server issued.  The
serial is pushed onto DISPLAY's recent list, which is capped at
+RECENT-SERIAL-LIMIT+ entries and is what DISPLAY-VALID-SERIAL-P consults."
  (let ((serial (logand (1+ (display-serial display)) #xFFFFFFFF)))
    (setf (display-serial display) serial
          (display-recent-serials display)
          (cons serial (subseq (display-recent-serials display)
                               0 (min (length (display-recent-serials display))
                                      (1- +recent-serial-limit+)))))
    serial))

(defun display-valid-serial-p (display serial)
  "Return true when SERIAL is in DISPLAY's recent serial window.

SERIAL has to be a positive integer and a member of DISPLAY's recent serial list.
A serial the display never issued, or one old enough to have fallen out of the
window, is refused, which is the whole point: a client cannot move its own
window by inventing a number, and cannot replay a serial from an interaction
that has aged out.  The window belongs to the display rather than to a
connection, so a serial issued to one client is also accepted from another
while it remains in the window."
  (and (integerp serial)
       (plusp serial)
       (member serial (display-recent-serials display) :test #'=)))
