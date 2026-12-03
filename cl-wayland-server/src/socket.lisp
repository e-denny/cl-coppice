;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The listening socket: lock file, bind, accept, and teardown.
;;;;
;;;; The layout follows libwayland's convention, which clients and session
;;;; managers assume (docs/protocol-layer.md §5):
;;;;
;;;;   $XDG_RUNTIME_DIR/wayland-0          the socket, mode 0700
;;;;   $XDG_RUNTIME_DIR/wayland-0.lock     a lock file holding the server's pid,
;;;;                                       mode 0600, locked for the server's life
;;;;
;;;; The lock answers "is a compositor already here?" without a race: a second
;;;; server fails to take it and reports the name as in use instead of unlinking
;;;; a live socket.  A stale socket, left behind by a crash, comes with a free
;;;; lock, so the process that takes the lock removes that file before binding,
;;;; exactly as libwayland does.

(in-package #:wayland.server)

(defconstant +socket-mode+ #o700
  "The socket file's permission bits: only the owning user may connect.")

(defconstant +lock-mode+ #o600)

(defconstant +listen-backlog+ 32
  "The listen(2) backlog: enough for a session's worth of clients queueing at
once.  A client that is not accepted yet is not a failure.")

;;; ---------------------------------------------------------------------------
;;; Setup and teardown
;;; ---------------------------------------------------------------------------

(defun lock-path-for (socket-path)
  (concatenate 'string socket-path ".lock"))

(defun take-socket-lock (socket-path)
  "Lock the name SOCKET-PATH and return the descriptor that holds the lock.

The descriptor must stay open for as long as the socket exists, because closing
it releases the lock.  A lock held by another process signals SOCKET-IN-USE: it
is the case the user needs to be told about, because \"is a compositor
running?\" is the question they were asking.  Any other IO-ERROR signals
SOCKET-CONDITION with the cause attached."
  (let ((lock-path (lock-path-for socket-path)))
    (handler-case
        (wayland.ffi:open-lock-file lock-path :mode +lock-mode+)
      (wayland.ffi:io-error (condition)
        (if (= (wayland.ffi:io-error-errno condition) wayland.ffi:+eagain+)
            (error 'socket-in-use :path socket-path)
            (error 'socket-condition
                   :path socket-path
                   :cause condition
                   :detail "cannot create the lock file"))))))

(defun open-display-socket (socket-path)
  "Lock SOCKET-PATH, bind a listening socket there, and return two descriptors.

Returns (values SOCKET-FD LOCK-FD).  The order is libwayland's: take the lock
first, so that only the process allowed to own the name removes and rebinds it.
On failure the lock descriptor and lock file are released and SOCKET-CONDITION
is signalled with the cause attached."
  (let ((lock-fd (take-socket-lock socket-path)))
    (handler-case
        (progn
          ;; A socket file from a crashed server is stale, and unlinking it is
          ;; safe because the lock is held.  UIOP's DELETE-FILE-IF-EXISTS is
          ;; unlink(2) with the missing-file case already handled.
          (uiop:delete-file-if-exists socket-path)
          (values (wayland.ffi:listen-unix-socket socket-path
                                                  :backlog +listen-backlog+
                                                  :mode +socket-mode+)
                  lock-fd))
      (error (condition)
        (close-fd lock-fd)
        (uiop:delete-file-if-exists (lock-path-for socket-path))
        (error 'socket-condition
               :path socket-path
               :cause condition
               :detail "cannot bind the socket")))))

(defun close-display-socket (socket-path socket-fd lock-fd)
  "Remove SOCKET-PATH's socket file, release the lock, and remove the lock file.

SOCKET-FD and LOCK-FD are the descriptors OPEN-DISPLAY-SOCKET returned, and
each is closed here; a NIL descriptor is ignored.  The order reverses setup:
while the lock is still held nobody else can claim the name, so the socket file
being unlinked is certainly ours.  Removing a file that is already gone is not
an error.  Each descriptor is closed once, so a caller that may run twice is
guarded by the display's closed flag.  Returns NIL."
  (when socket-fd
    (close-fd socket-fd))
  (uiop:delete-file-if-exists socket-path)
  (when lock-fd
    (close-fd lock-fd))
  (uiop:delete-file-if-exists (lock-path-for socket-path))
  nil)

;;; ---------------------------------------------------------------------------
;;; Accepting
;;; ---------------------------------------------------------------------------

(defun accept-peer (display)
  "Accept one connection from DISPLAY's listening socket.

Returns (values FD PID UID GID): the peer's descriptor and credentials, or NIL
when nobody is waiting or the connection died before accept.  A peer whose uid
is not this process's effective uid is logged, closed, and reported as NIL: a
client from another user has no business talking to this compositor, and
accepting it only to disconnect it later would let it queue messages first."
  (multiple-value-bind (fd pid uid gid)
      (wayland.ffi:accept-unix-socket (display-socket-fd display))
    (when fd
      (if (/= uid (wayland.ffi:effective-uid))
          (progn
            (log-message :warn
                         "refusing connection from uid ~D (pid ~D): not our user"
                         uid pid)
            (close-fd fd)
            nil)
          (values fd pid uid gid)))))
