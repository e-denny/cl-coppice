;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The epoll edge of the reactor: thin wrappers over epoll_create1,
;;;; epoll_ctl and epoll_wait, plus the packed event layout they exchange.
;;;;
;;;; The wait is level-triggered (docs/protocol-layer.md §7).  A caller reads
;;;; its descriptor until EAGAIN, and whatever is still ready is reported again
;;;; next cycle, so readiness is never lost and no source has to remember
;;;; partial state.  Edge triggering would push that bookkeeping into every
;;;; source, and a client that trickles half a message would be dispatched a
;;;; cycle late.
;;;;
;;;; struct epoll_event is packed: 12 bytes on x86-64, with the 64-bit data
;;;; word at offset 4.  The event array is a foreign byte buffer addressed by
;;;; hand rather than a CFFI struct, and SET-EVENT, EVENT-EVENTS and EVENT-DATA
;;;; are the only code that knows the layout.  The data word carries the file
;;;; descriptor, which is also the reactor's key for a source.

(in-package #:wayland.reactor)

;;; ---------------------------------------------------------------------------
;;; Constants (linux/eventpoll.h, x86-64)
;;; ---------------------------------------------------------------------------

;; The masks are exported because a source callback receives the raw mask and
;; may want to test bits of it: readable data, room to write, a socket error, a
;; hangup on either end, and a peer that shut down its writing half.

(defconstant +epoll-in+ #x1)
(defconstant +epoll-out+ #x4)
(defconstant +epoll-err+ #x8)
(defconstant +epoll-hup+ #x10)
(defconstant +epoll-rdhup+ #x2000)
(defconstant +epoll-cloexec+ #x80000)

(defconstant +epoll-ctl-add+ 1)
(defconstant +epoll-ctl-del+ 2)
(defconstant +epoll-ctl-mod+ 3)

(defconstant +epoll-event-size+ 12
  "sizeof(struct epoll_event) on x86-64: a uint32 event mask, then the 8-byte
data union, all under __attribute__((packed)), which places the data word at
offset 4.  CFFI lays the same struct out as 16 bytes, so this file addresses the
event array as bytes.")

;;; ---------------------------------------------------------------------------
;;; Conditions
;;; ---------------------------------------------------------------------------

;; The wrappers are uniform on the error path: a negative result becomes an
;; EPOLL-ERROR carrying the errno, and any other result is returned unchanged
;; for the caller to interpret.

(define-condition epoll-error (wayland.ffi:io-error) ()
  (:default-initargs :operation 'epoll))

(defun epoll-check (result operation)
  (when (minusp result)
    (error 'epoll-error :operation operation :errno (wayland.ffi:errno)))
  result)

;;; ---------------------------------------------------------------------------
;;; libc
;;; ---------------------------------------------------------------------------

;; Raw libc prototypes.  The event argument of epoll_ctl and the array argument
;; of epoll_wait stay untyped pointers, because the packed layout is handled in
;; this file.

(cffi:defcfun ("epoll_create1" %epoll-create1) :int
  (flags :int))

(cffi:defcfun ("epoll_ctl" %epoll-ctl) :int
  (epoll-fd :int) (operation :int) (fd :int) (event :pointer))

(cffi:defcfun ("epoll_wait" %epoll-wait) :int
  (epoll-fd :int) (events :pointer) (max-events :int) (timeout :int))

;;; ---------------------------------------------------------------------------
;;; Wrapper
;;; ---------------------------------------------------------------------------

(defun epoll-create ()
  "Create an epoll instance and return its descriptor.

The instance is created with EPOLL_CLOEXEC, so it cannot leak into a child
process such as Xwayland.  Signals EPOLL-ERROR on failure."
  (epoll-check (%epoll-create1 +epoll-cloexec+) 'epoll-create1))

(defun set-event (event events data)
  "Store one packed epoll_event in the EVENT byte buffer and return EVENT.

EVENTS is the uint32 mask written at offset 0, and DATA the uint64 word written
at offset 4.  EVENT must be at least +EPOLL-EVENT-SIZE+ bytes long."
  (setf (cffi:mem-ref event :uint32 0) events)
  (setf (cffi:mem-ref event :uint64 4) data)
  event)

;; ADD and MOD are the same control call under two operation codes; a negative
;; result reports EEXIST (already registered), ENOENT (not registered) or EBADF
;; through EPOLL-CHECK.

(defun epoll-add (epoll-fd fd events data)
  (cffi:with-foreign-object (event :char +epoll-event-size+)
    (set-event event events data)
    (epoll-check (%epoll-ctl epoll-fd +epoll-ctl-add+ fd event) 'epoll-ctl)))

(defun epoll-mod (epoll-fd fd events data)
  (cffi:with-foreign-object (event :char +epoll-event-size+)
    (set-event event events data)
    (epoll-check (%epoll-ctl epoll-fd +epoll-ctl-mod+ fd event) 'epoll-ctl)))

(defun epoll-del (epoll-fd fd)
  ;; Linux ignores the event argument for EPOLL_CTL_DEL, so NULL is passed.
  (epoll-check (%epoll-ctl epoll-fd +epoll-ctl-del+ fd (cffi:null-pointer))
               'epoll-ctl))

(defun epoll-wait (epoll-fd buffer max-events timeout-ms)
  "Wait for ready events and return how many events were written to BUFFER.

TIMEOUT-MS is the wait in milliseconds: 0 polls and NIL blocks until something
becomes ready.  MAX-EVENTS is the capacity of BUFFER, a foreign byte buffer that
receives packed epoll_event records and that the caller usually allocates once
and reuses.  A wait interrupted by a signal reports zero events: the array is
untouched, and level triggering reports the same readiness on the next cycle.
Any other failure signals EPOLL-ERROR with the errno."
  (loop
    (let ((result (%epoll-wait epoll-fd buffer max-events
                               (if timeout-ms timeout-ms -1))))
      (cond ((>= result 0) (return result))
            ((= (wayland.ffi:errno) wayland.ffi:+eintr+) (return 0))
            (t (error 'epoll-error :operation 'epoll-wait
                                   :errno (wayland.ffi:errno)))))))

;; The two readers of the packed layout.  Both index into the array that
;; EPOLL-WAIT just filled.

(defun event-events (buffer index)
  "Return the event mask of the INDEXth packed epoll_event in BUFFER.

INDEX counts from zero.  Test the mask with LOGTEST against +EPOLL-IN+,
+EPOLL-OUT+ and the other mask constants."
  (cffi:mem-ref buffer :uint32 (* index +epoll-event-size+)))

(defun event-data (buffer index)
  "Return the 64-bit data word stored with the INDEXth event in BUFFER.

The reactor registers each source with its file descriptor as the data word, so
here that word is the key into the source table."
  (cffi:mem-ref buffer :uint64 (+ (* index +epoll-event-size+) 4)))
