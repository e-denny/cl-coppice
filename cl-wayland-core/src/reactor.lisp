;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The reactor: one thread, one epoll, one timerfd, an eventfd for wakeups and
;;;; signalfd sources for signals.
;;;;
;;;; A cycle runs in a fixed order (docs/protocol-layer.md §7):
;;;;
;;;;   1. run commands posted from other threads;
;;;;   2. arm the timerfd for the nearest deadline, then wait;
;;;;   3. dispatch ready sources, readable callbacks before writable ones;
;;;;   4. fire timers that are due;
;;;;   5. run idle callbacks, once per cycle.
;;;;
;;;; The order is the contract: a command posted before a cycle runs before
;;;; anything that cycle waits for, and an idle never runs ahead of a descriptor
;;;; that was already readable.  The wait is level-triggered, so readiness that
;;;; does not fit one batch of events is reported again next cycle rather than
;;;; lost, and a source can be read until EAGAIN without bookkeeping.
;;;;
;;;; Re-entrancy is refused on purpose.  A callback may post a command or append
;;;; to an out buffer, but calling RUN-ONCE from inside a callback signals
;;;; REACTOR-REENTRY.  The ordering above holds only while there is exactly one
;;;; loop, so work a compositor wants to do "later" is a post or a timer.

(in-package #:wayland.reactor)

(defparameter *max-events-per-wait* 64
  "How many ready descriptors one epoll_wait reports.

Readiness beyond this batch is still ready when the next wait runs, because the
wait is level-triggered, so a small batch costs a cycle of latency and never an
event.")

;;; ---------------------------------------------------------------------------
;;; Conditions
;;; ---------------------------------------------------------------------------
;;
;; REACTOR-ERROR carries a DETAIL string that its report function prints, so a
;; condition signaled deep in the reactor arrives with an explanation, and
;; REACTOR-REENTRY fills that slot with the remedy.  The fd is the reactor's key
;; for a source (it travels in the epoll data word), so a second registration of
;; one descriptor would silently overwrite the first; it is a DUPLICATE-SOURCE
;; error instead, and it names the fd the caller must free.

(define-condition reactor-error (error)
  ((detail :initarg :detail :initform nil :reader reactor-error-detail))
  (:report (lambda (condition stream)
             (format stream "reactor error~@[: ~A~]"
                     (reactor-error-detail condition)))))

(define-condition reactor-reentry (reactor-error) ()
  (:default-initargs
   :detail "run-once called from inside a callback; post a command instead"))

(define-condition duplicate-source (reactor-error)
  ((fd :initarg :fd :reader duplicate-source-fd))
  (:report (lambda (condition stream)
             (format stream "fd ~D already has a source; remove it first"
                     (duplicate-source-fd condition)))))

;;; ---------------------------------------------------------------------------
;;; The reactor structure
;;; ---------------------------------------------------------------------------
;;
;; The structure comes before any function that touches its slots, so the whole
;; file compiles through the real accessors.

(defstruct (reactor (:constructor %make-reactor))
  (epfd -1 :type fixnum)
  (wake-fd -1 :type fixnum)
  (timer-fd -1 :type fixnum)
  (events (cffi:null-pointer))
  (max-events *max-events-per-wait* :type fixnum)
  (sources (make-hash-table) :type hash-table)
  (timers nil)
  (idles nil)
  (commands nil)
  (command-lock nil)
  (dispatching-p nil)
  (stop-p nil)
  (armed-deadline nil)
  (closed-p nil))

;;; ---------------------------------------------------------------------------
;;; Sources
;;; ---------------------------------------------------------------------------

(defstruct (fd-source (:constructor %make-source
                                    (fd interest on-readable on-writable name)))
  (fd 0 :type fixnum)
  (interest :read :type keyword)
  on-readable
  on-writable
  (name nil :type (or null string)))

(defun source-fd (source) (fd-source-fd source))
(defun source-name (source) (fd-source-name source))
(defun source-interest (source) (fd-source-interest source))

;; A source's interest is the epoll mask it registers.  :NONE registers no event
;; bits, so a source can stay in the table without being dispatched: pausing one
;; costs no remove and no re-add.
(defun interest-events (interest)
  (ecase interest
    (:read +epoll-in+)
    (:write +epoll-out+)
    (:read-write (logior +epoll-in+ +epoll-out+))
    (:none 0)))

(defun add-source (reactor fd &key (interest :read) on-readable on-writable name)
  "Register FD with REACTOR and return the new source.

INTEREST is one of :READ (the default), :WRITE, :READ-WRITE or :NONE, and
becomes the epoll mask the descriptor registers.  ON-READABLE is called with
(SOURCE EVENTS) when that mask reports EPOLLIN, EPOLLRDHUP, EPOLLHUP or
EPOLLERR: a hangup is readable news, because the caller's next read reports
why.  ON-WRITABLE is called with (SOURCE EVENTS) when the mask reports
EPOLLOUT.  EVENTS is the raw mask, so a callback that cares which bit fired
tests it against the +EPOLL-*+ constants.  NAME is an optional label stored on
the source.

Signals DUPLICATE-SOURCE when FD already has a source.  The reactor never
closes FD: whoever opened it closes it, after REMOVE-SOURCE."
  (when (nth-value 1 (gethash fd (reactor-sources reactor)))
    (error 'duplicate-source :fd fd))
  (let ((source (%make-source fd interest on-readable on-writable name)))
    (setf (gethash fd (reactor-sources reactor)) source)
    (epoll-add (reactor-epfd reactor) fd (interest-events interest) fd)
    source))

(defun remove-source (reactor source)
  "Forget SOURCE and take its descriptor out of epoll.

Returns true when SOURCE was registered.  Removing a source that is not in the
table, or that was removed already, does nothing and returns NIL, so a teardown
path may run twice.  The descriptor stays open: it belongs to whoever opened it,
and that code closes it after this returns."
  (let ((fd (source-fd source)))
    (when (gethash fd (reactor-sources reactor))
      (remhash fd (reactor-sources reactor))
      (epoll-del (reactor-epfd reactor) fd)
      t)))

(defun set-source-interest (reactor source interest)
  "Change SOURCE's epoll interest to INTEREST and return SOURCE.

INTEREST has the same meaning as in ADD-SOURCE.  This is how a connection
moves between reading and writing: a socket whose out buffer filled becomes
:WRITE or :READ-WRITE, and goes back to :READ once the buffer is empty, which
keeps a client that does not read from growing its buffer without bound."
  (setf (fd-source-interest source) interest)
  (epoll-mod (reactor-epfd reactor) (source-fd source)
             (interest-events interest) (source-fd source))
  source)

;;; ---------------------------------------------------------------------------
;;; Timers
;;; ---------------------------------------------------------------------------

(defstruct (timer (:constructor %make-timer (deadline interval function)))
  (deadline 0d0 :type real)
  (interval nil :type (or null real))
  function
  (cancelled-p nil))

(defun add-timer (reactor delay function &key repeat)
  "Call FUNCTION with the timer after DELAY seconds and return the timer.

DELAY is a non-negative number of seconds, measured on the monotonic clock.
REPEAT, when given, is a positive number of seconds: the timer re-arms itself
and the deadline advances by whole intervals, so a loop that slept too long
fires the timer once instead of bursting.  Without REPEAT the timer fires once
and leaves the reactor.  FUNCTION is called with the timer as its argument.

Signals REACTOR-ERROR when DELAY is negative or REPEAT is not positive."
  (unless (and (realp delay) (not (minusp delay)))
    (error 'reactor-error :detail (format nil "bad timer delay ~S" delay)))
  (when repeat
    (unless (and (realp repeat) (plusp repeat))
      (error 'reactor-error :detail (format nil "bad repeat interval ~S" repeat))))
  (let ((timer (%make-timer (+ (monotonic-now) delay) repeat function)))
    (push timer (reactor-timers reactor))
    timer))

(defun cancel-timer (reactor timer)
  (setf (timer-cancelled-p timer) t)
  (setf (reactor-timers reactor) (delete timer (reactor-timers reactor)))
  t)

(defun nearest-deadline (reactor)
  (let ((best nil))
    (dolist (timer (reactor-timers reactor) best)
      (unless (timer-cancelled-p timer)
        (when (or (null best) (< (timer-deadline timer) best))
          (setf best (timer-deadline timer)))))))

(defun run-due-timers (reactor)
  (let ((now (monotonic-now))
        (fired 0))
    (dolist (timer (reactor-timers reactor))
      (when (and (not (timer-cancelled-p timer))
                 (<= (timer-deadline timer) now))
        (let ((interval (timer-interval timer)))
          (if interval
              (loop while (<= (timer-deadline timer) now)
                    do (incf (timer-deadline timer) interval))
              (setf (timer-cancelled-p timer) t)))
        (funcall (timer-function timer) timer)
        (incf fired)))
    (when (some #'timer-cancelled-p (reactor-timers reactor))
      (setf (reactor-timers reactor)
            (delete-if #'timer-cancelled-p (reactor-timers reactor))))
    fired))

(defun arm-timer-fd (reactor)
  ;; The timerfd is reprogrammed only when the nearest deadline moved.  A cycle
  ;; with no timer changes then costs no timerfd_settime call, and an armed
  ;; timer keeps running across cycles without being re-armed from a time that
  ;; has moved on.
  (let ((deadline (nearest-deadline reactor)))
    (unless (equal deadline (reactor-armed-deadline reactor))
      (wayland.ffi:set-timer-absolute (reactor-timer-fd reactor) deadline)
      (setf (reactor-armed-deadline reactor) deadline))))

;;; ---------------------------------------------------------------------------
;;; Idles and posted commands
;;; ---------------------------------------------------------------------------

(defun add-idle (reactor function)
  "Run FUNCTION once, after the descriptors and timers of a cycle are done.

An idle queued inside a cycle runs at the end of that same cycle; one queued
between cycles runs at the end of the next.  Idles do work that is due but has
no descriptor behind it: a redraw after the client messages of the cycle
landed, or one reply to several requests that arrived together, because an idle
queued many times in one cycle still runs once.  Returns FUNCTION."
  (push function (reactor-idles reactor))
  function)

(defun remove-idle (reactor function)
  (setf (reactor-idles reactor) (remove function (reactor-idles reactor)))
  function)

(defun run-idles (reactor)
  ;; The list is taken and cleared before the first idle runs, so an idle that
  ;; queues another idle gets it run next cycle, not in this one.
  (let ((idles (nreverse (reactor-idles reactor))))
    (setf (reactor-idles reactor) nil)
    (dolist (idle idles) (funcall idle))
    (length idles)))

;; The command queue is written from other threads and read by the reactor
;; thread, so it needs a lock.  On an implementation without threads the lock is
;; NIL and the macro expands to the bare body, which keeps POST and RUN-COMMANDS
;; written the same way at both ends.
(defun make-command-lock ()
  #+sb-thread (sb-thread:make-mutex :name "wayland.reactor commands")
  #-sb-thread nil)

(defmacro with-command-lock ((reactor) &body body)
  #+sb-thread `(sb-thread:with-mutex ((reactor-command-lock ,reactor)) ,@body)
  #-sb-thread `(progn ,@body))

(defun post (reactor function)
  "Queue FUNCTION to run on the reactor thread, and wake the loop.

Safe from another thread: the queue is locked, and the eventfd write makes
epoll_wait return even when nothing else is happening.  This is how a thread
that must not touch compositor state directly -- a REPL, an eval socket, a
control client -- asks for work to happen inside a cycle.  FUNCTION runs at
the top of the next cycle, before anything the reactor waits for.  Returns
FUNCTION."
  (with-command-lock (reactor)
    (push function (reactor-commands reactor)))
  (wayland.ffi:signal-event-fd (reactor-wake-fd reactor))
  function)

(defun run-commands (reactor)
  (let ((commands (with-command-lock (reactor)
                    (prog1 (nreverse (reactor-commands reactor))
                      (setf (reactor-commands reactor) nil)))))
    (dolist (command commands)
      (funcall command))
    (length commands)))

;;; ---------------------------------------------------------------------------
;;; The reactor
;;; ---------------------------------------------------------------------------

(defun monotonic-now ()
  "Seconds on the monotonic clock, as a double float.

The reactor measures every deadline and every timeout on this clock, so an NTP
step or a manual clock change cannot make a timer fire early or late."
  (wayland.ffi:monotonic-seconds))

;; MAKE-REACTOR allocates the batch buffer once, at the size of the largest wait
;; it will ask for, because EPOLL-WAIT fills that buffer in place: a cycle then
;; allocates nothing of its own.  MAX-EVENTS defaults to *MAX-EVENTS-PER-WAIT*.
(defun make-reactor (&key (max-events *max-events-per-wait*))
  (let ((reactor (%make-reactor)))
    (setf (reactor-max-events reactor) max-events
          (reactor-events reactor)
          (cffi:foreign-alloc :char :count (* +epoll-event-size+ max-events))
          (reactor-command-lock reactor) (make-command-lock)
          (reactor-epfd reactor) (epoll-create)
          (reactor-wake-fd reactor) (wayland.ffi:make-event-fd)
          (reactor-timer-fd reactor) (wayland.ffi:make-timer-fd))
    ;; The wakeup and timer descriptors are sources like any other; their
    ;; callbacks only drain the counter, because everything they trigger
    ;; (commands, due timers) happens at a defined point in the cycle.
    (add-source reactor (reactor-wake-fd reactor)
                :name "wakeup"
                :on-readable (lambda (source events)
                               (declare (ignore events))
                               (wayland.ffi:read-event-fd (source-fd source))))
    (add-source reactor (reactor-timer-fd reactor)
                :name "timer"
                :on-readable (lambda (source events)
                               (declare (ignore events))
                               (wayland.ffi:read-timer-fd (source-fd source))))
    reactor))

(defun close-reactor (reactor)
  "Close every descriptor the reactor owns and return true.

The wakeup eventfd, the timerfd, the epoll descriptor and the event buffer are
released.  The descriptors of registered sources stay open, because they belong
to their owners, but their sources are forgotten.  Closing a reactor that is
already closed does nothing and still returns true; a closed reactor refuses
RUN-ONCE with REACTOR-ERROR."
  (unless (reactor-closed-p reactor)
    (setf (reactor-closed-p reactor) t)
    ;; EPOLL_CTL_DEL fails for a source whose owner closed the descriptor first,
    ;; and the epoll set is about to go away with every registration in it, so
    ;; the error carries no information and must not stop the teardown.
    (loop for source being the hash-values of (reactor-sources reactor)
          do (ignore-errors (epoll-del (reactor-epfd reactor) (source-fd source))))
    (clrhash (reactor-sources reactor))
    (wayland.ffi:close-fd (reactor-wake-fd reactor))
    (wayland.ffi:close-fd (reactor-timer-fd reactor))
    (wayland.ffi:close-fd (reactor-epfd reactor))
    (unless (cffi:null-pointer-p (reactor-events reactor))
      (cffi:foreign-free (reactor-events reactor))
      (setf (reactor-events reactor) (cffi:null-pointer))
      (setf (reactor-armed-deadline reactor) nil)))
  t)

;; DISPATCHING-P is true only inside RUN-ONCE, which is what makes re-entry
;; detectable; STOPPED-P reports a pending REQUEST-STOP, and RUN clears that
;; flag when it starts, so a stop request made before the loop runs does not
;; end it.
(defun dispatching-p (reactor)
  (reactor-dispatching-p reactor))

(defun stopped-p (reactor)
  (reactor-stop-p reactor))

(defun request-stop (reactor)
  "Ask RUN to return after the cycle in progress, and return REACTOR.

The flag is checked at the top of each cycle in RUN, and the eventfd write
wakes a loop that is already blocked in epoll_wait, so a stop requested from
another thread takes effect at once.  RUN-ONCE ignores the flag and RUN clears
it on entry, so a caller that wants to keep a reactor usable starts the loop
again afterwards."
  (setf (reactor-stop-p reactor) t)
  (wayland.ffi:signal-event-fd (reactor-wake-fd reactor))
  reactor)

(defun timeout-milliseconds (reactor timeout)
  "The epoll timeout for this cycle, in milliseconds, rounded up to a whole one.

TIMEOUT is the caller's limit in seconds, and NIL means no caller limit.  The
nearest timer deadline limits the wait further; a deadline that has already
passed gives 0, which polls.  The result is NIL only when neither limit
exists, which blocks until a source is ready or a wakeup arrives.  Rounding up
matters: a wait shorter than the remaining time would return early and spin."
  (let* ((deadline (nearest-deadline reactor))
         (timer-limit (when deadline
                        (max 0 (ceiling (* 1000 (- deadline (monotonic-now)))))))
         (caller-limit (when timeout
                         (max 0 (ceiling (* 1000 timeout))))))
    (cond ((and timer-limit caller-limit) (min timer-limit caller-limit))
          (timer-limit timer-limit)
          (caller-limit caller-limit)
          (t nil))))

(defun dispatch-source (reactor source events)
  (declare (ignore reactor))
  ;; Readable covers EPOLLIN, EPOLLRDHUP, EPOLLHUP and EPOLLERR: after a hangup
  ;; or an error the next read reports what happened, so all four reach the
  ;; readable callback.
  (let ((dispatched 0)
        (readable (logior +epoll-in+ +epoll-rdhup+ +epoll-hup+ +epoll-err+)))
    (when (and (logtest events readable) (fd-source-on-readable source))
      (funcall (fd-source-on-readable source) source events)
      (incf dispatched))
    (when (and (logtest events +epoll-out+) (fd-source-on-writable source))
      (funcall (fd-source-on-writable source) source events)
      (incf dispatched))
    dispatched))

(defun dispatch-event (reactor index)
  ;; An earlier callback in this same batch can remove a source, and the event
  ;; for its descriptor is already in the buffer, so a miss is normal and
  ;; dispatches nothing.
  (let* ((events (event-events (reactor-events reactor) index))
         (fd (event-data (reactor-events reactor) index))
         (source (gethash fd (reactor-sources reactor))))
    (if source
        (dispatch-source reactor source events)
        0)))

(defun run-once (reactor &key timeout)
  "Run one cycle and return the number of callbacks it dispatched.

The cycle runs the posted commands, waits for events, dispatches the ready
sources, fires the timers that are due, then runs the queued idles once.
TIMEOUT is the caller's limit on the wait, in seconds, and NIL means the wait
is limited only by the nearest timer deadline.  The count includes commands,
source callbacks, timers and idles, so a cycle with nothing to do returns 0.

Signals REACTOR-REENTRY when called from inside a callback, and REACTOR-ERROR
when the reactor is closed.  The dispatching flag is cleared on the way out
even when a callback signals, so a failed cycle leaves the reactor usable."
  (when (reactor-dispatching-p reactor)
    (error 'reactor-reentry))
  (when (reactor-closed-p reactor)
    (error 'reactor-error :detail "reactor is closed"))
  (setf (reactor-dispatching-p reactor) t)
  (unwind-protect
       (let ((dispatched 0))
         ;; 1. Commands queued before the wait.  A command posted by a callback
         ;;    below runs next cycle, so this phase stays the first thing that
         ;;    happens after a wakeup.
         (incf dispatched (run-commands reactor))
         ;; 2. Wait; the timerfd is armed for the nearest deadline first, so a
         ;;    timer due sooner than the caller's timeout ends the wait early.
         (arm-timer-fd reactor)
         (let ((count (epoll-wait (reactor-epfd reactor)
                                  (reactor-events reactor)
                                  (reactor-max-events reactor)
                                  (timeout-milliseconds reactor timeout))))
           (dotimes (index count)
             (incf dispatched (dispatch-event reactor index))))
         ;; 3. Timers due now.  The deadline comparison is the authority; the
         ;;    timerfd only makes sure the wait ended on time, and a timer can
         ;;    also become due during the dispatch above.
         (incf dispatched (run-due-timers reactor))
         ;; 4. Idles, once each.  The list was filled by this cycle's callbacks.
         (incf dispatched (run-idles reactor))
         dispatched)
    (setf (reactor-dispatching-p reactor) nil)))

(defun run (reactor &key timeout stop)
  "Run cycles until the loop is stopped, and return why it stopped.

REQUEST-STOP, from a callback or from another thread, makes RUN return
:STOPPED before the next cycle starts.  STOP is a predicate called once per
iteration; when it returns true RUN returns :TIMEOUT, which is also the answer
when TIMEOUT seconds have elapsed.  TIMEOUT is measured on the monotonic clock
from the start of the call, and each cycle waits only for the part of it that
is left, so the limit holds however much work a cycle finds.

The stop flag is cleared when RUN starts, so a stop request made before this
call does not end it.  Conditions signaled by commands, sources, timers or
idles propagate to the caller, whose UNWIND-PROTECT is then responsible for
closing the reactor."
  (let ((deadline (when timeout (+ (monotonic-now) timeout))))
    (setf (reactor-stop-p reactor) nil)
    (loop
      (when (reactor-stop-p reactor)
        (return :stopped))
      (when (or (and stop (funcall stop))
                (and deadline (>= (monotonic-now) deadline)))
        (return :timeout))
      (run-once reactor :timeout (when deadline
                                   (max 0 (- deadline (monotonic-now))))))))

;;; ---------------------------------------------------------------------------
;;; Signals
;;; ---------------------------------------------------------------------------

(defun add-signal-source (reactor signals &key on-signal (name "signals"))
  "Create a signalfd for SIGNALS and deliver them to ON-SIGNAL; return the
source.

SIGNALS is a list of signal numbers, and they are blocked in the calling thread
and read from the descriptor instead of arriving as a handler that preempts a
callback.  Each signal read reaches ON-SIGNAL as (SOURCE SIGNAL) during
dispatch, so a burst of pending signals is delivered in one callback.  NAME
labels the source and defaults to \"signals\".

Blocking is per thread, so this delivers a process-directed signal only while
every thread blocks it.  Use ADD-SIGNAL-HANDLER on an implementation that
creates threads of its own; the constraint, and what goes wrong without it, is
the subject of the comment below."
  (let* ((fd (apply #'wayland.ffi:make-signal-fd signals))
         (source (add-source reactor fd
                             :name name
                             :on-readable
                             (lambda (source events)
                               (declare (ignore events))
                               (loop for signal =
                                     (wayland.ffi:read-signal (source-fd source))
                                     while signal
                                     do (funcall on-signal source signal))))))
    source))

;;; ---------------------------------------------------------------------------
;;; Signals, when signalfd is not enough
;;; ---------------------------------------------------------------------------
;;;
;;; signalfd only sees a process-directed signal if *every* thread blocks it,
;;; and an implementation brings threads of its own: SBCL creates a finalizer
;;; thread on demand, so a SIGTERM sent to the process can be delivered there
;;; and never reach our descriptor.  The loop then waits in epoll_wait for a
;;; wakeup that cannot come, and the signal meant to stop the process never
;;; does.
;;;
;;; ADD-SIGNAL-HANDLER has the shape that problem demands: an
;;; implementation-level handler that does nothing but enqueue a command.  It
;;; may run on any thread, it never touches protocol state, and the command
;;; itself runs between messages at the top of a cycle.  ADD-SIGNAL-SOURCE
;;; stays for signals whose blocking is controlled from the start of the image,
;;; and for implementations with no extra threads.

#+sbcl
(defun add-signal-handler (reactor signals &key on-signal (name "signals"))
  "Deliver SIGNALS to ON-SIGNAL as (NIL SIGNAL-NUMBER), through posted commands.

Unlike ADD-SIGNAL-SOURCE this blocks nothing, so it works no matter how many
threads the runtime has.  The implementation's handler only posts; ON-SIGNAL
runs inside a reactor cycle, between messages, exactly like any other command.
NAME is accepted and ignored, so call sites read the same as with
ADD-SIGNAL-SOURCE.

The handler stays installed for the life of the process, and a signal that
arrives after the reactor closed is ignored rather than posted."
  (declare (ignore name))
  (dolist (signal signals)
    ;; SB-SYS:ENABLE-INTERRUPT takes the signal number, not a keyword, and the
    ;; handler it installs receives that same number as its first argument.
    (sb-sys:enable-interrupt
     signal
     (lambda (signal-number code context)
       (declare (ignore code context))
       (unless (reactor-closed-p reactor)
         (post reactor (lambda () (funcall on-signal nil signal-number))))))
    ;; Check that it took, and fail loudly at startup if it did not.  A handler
    ;; that silently fails to install turns "SIGTERM stops the compositor
    ;; cleanly" into "SIGTERM kills it and leaves a socket file behind", and the
    ;; only symptom is a shutdown that looks like a crash.
    (unless (wayland.ffi:signal-handler-installed-p signal)
      (error 'reactor-error
             :detail (format nil "no handler was installed for signal ~D" signal))))
  t)

#-sbcl
(defun add-signal-handler (reactor signals &key on-signal (name "signals"))
  "Fall back to ADD-SIGNAL-SOURCE, which is cheaper where nothing else has
threads."
  (add-signal-source reactor signals :on-signal on-signal :name name))
