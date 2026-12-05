;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ext-session-lock version 1 on the server side: ext_session_lock_manager_v1,
;;;; ext_session_lock_v1 and ext_session_lock_surface_v1.
;;;;
;;;; The protocol lets a privileged client take the session over: while a lock is
;;;; in force the compositor shows nothing but the lock surfaces, and the client
;;;; decides when the session may be unlocked.  This file is the state machine --
;;;; who may lock, what a lock surface may commit, and the configure/ack
;;;; handshake -- and nothing about what locking *means*.  Blanking the outputs,
;;;; choosing what else stays visible, and who holds the keyboard are the
;;;; compositor's answers, reached through the hooks below.
;;;;
;;;; Two of the protocol's rules shape the code more than the rest:
;;;;
;;;;   - The locked event must not be sent until a frame that hides the unlocked
;;;;     session has been presented on every output.  SESSION-LOCK-REQUESTED is
;;;;     therefore allowed to draw that frame before answering true, and the
;;;;     server sends locked immediately afterwards.  A compositor that cannot
;;;;     make that promise answers false, which is answered with finished.
;;;;   - A lock surface is configured with an exact size the moment it is made,
;;;;     so the surface's first commit can only come after an ack, must carry a
;;;;     buffer, and that buffer must be the acked size.
;;;;
;;;; A lock is a client's object, not a display setting: the display remembers
;;;; which one is in force so a second client can be refused, and the lock object
;;;; outlives the surfaces made through it, because the protocol says so.

(in-package #:wayland.server)

(defconstant +session-lock-version+ 1
  "The only ext_session_lock_manager_v1 version there has been.")

;;; ---------------------------------------------------------------------------
;;; What a compositor knows and the server does not
;;; ---------------------------------------------------------------------------

(defgeneric session-lock-requested (compositor lock)
  (:documentation
   "COMPOSITOR has been asked to lock the session by LOCK's client.

Answering true means the session is locked and the compositor takes
responsibility for it: by the time this returns, a frame that leaves none of the
unlocked session visible must have been presented on every output, which is what
lets the server send the locked event.  Answering NIL (or having no compositor at
all) refuses the request, and the server sends finished instead.

The default refuses.  That is the honest answer for a transport with no outputs
and no drawing policy: claiming a locked session it cannot show would break the
one promise the protocol is about.")
  (:method (compositor lock)
    (declare (ignore compositor))
    (log-message :debug
                 "session lock ~D refused: this server has no locking policy"
                 (resource-id lock))
    nil))

(defgeneric session-lock-surface-size (output)
  (:documentation "The size a lock surface for OUTPUT must be, as WIDTH and HEIGHT.

The values are in the surface's own coordinates, the space ext_session_lock_v1's
configure names, and they must be positive: a lock surface covers an output
rather than asking the compositor to choose a size.

The default answers the output's logical rectangle when it has one, so a server
that describes an output can lock it without further policy.")
  (:method ((output output))
    (let ((width (output-logical-width output))
          (height (output-logical-height output)))
      (values (max 1 width) (max 1 height)))))

(defgeneric session-lock-surface-committed (surface lock-surface)
  (:documentation "LOCK-SURFACE's wl_surface SURFACE has committed.

Called after the commit's checks have passed and the surface's buffer has become
current, so MAPPED-P and the buffer are both readable.  A compositor answers by
making the surface the picture of its output: moving its node, raising it above
everything, and asking for a frame.  The default does nothing, which is right for
a server that draws nothing.")
  (:method (surface lock-surface)
    (declare (ignore surface lock-surface))
    nil))

(defgeneric session-lock-surface-closed (surface lock-surface)
  (:documentation "LOCK-SURFACE is being destroyed; SURFACE is its wl_surface, or NIL.

The compositor must fall back to whatever it draws for an output with no lock
surface -- a solid colour, normally -- so a compositor that drew the surface
removes its node here.  The default does nothing.")
  (:method (surface lock-surface)
    (declare (ignore surface lock-surface))
    nil))

(defgeneric session-lock-unlocked (compositor lock)
  (:documentation "The session LOCK's client has unlocked it.

Called before the lock object is destroyed, so a compositor can restore what it
hid: show the windows again, forget the lock surfaces, and decide who has the
keyboard.  The default does nothing, because a compositor that hid nothing has
nothing to restore.")
  (:method (compositor lock)
    (declare (ignore compositor lock))
    nil))

;;; ---------------------------------------------------------------------------
;;; The global
;;; ---------------------------------------------------------------------------

(defun add-session-lock-manager-global (display &key (version +session-lock-version+))
  "Register ext_session_lock_manager_v1 on DISPLAY and return the GLOBAL.

VERSION is advertised to every client.  The protocol leaves privilege separation
to the compositor; this global offers the interface to any client that binds it,
and a compositor that cares adds its own check at the bind."
  (add-global display
              :interface "ext_session_lock_manager_v1"
              :version version
              :resource-class 'ext-session-lock-manager-v1))

;;; ---------------------------------------------------------------------------
;;; Answering a lock: locked or finished
;;; ---------------------------------------------------------------------------

(defun finish-session-lock (lock)
  "Refuse LOCK: send finished once and leave the object for the client to destroy.

The event is a statement that the lock will never be in force, so it is sent at
most once and the surfaces made through it are never displayed.  Returns true when
the event was sent."
  (when (and (not (ext-session-lock-v1-finished-p lock))
             (not (resource-destroyed-p lock)))
    (setf (ext-session-lock-v1-finished-p lock) t)
    (ext-session-lock-v1.finished lock)
    t))

;;; ---------------------------------------------------------------------------
;;; The manager
;;; ---------------------------------------------------------------------------

(defmethod ext-session-lock-manager-v1.destroy
    ((manager ext-session-lock-manager-v1))
  "Destroy MANAGER; the lock objects it made stay valid, as the protocol says."
  (destroy-resource manager))

(defmethod ext-session-lock-manager-v1.lock ((manager ext-session-lock-manager-v1))
  "Create a session lock for MANAGER's client and answer it with locked or finished.

One lock at a time is enough for this server: a request while another lock is in
force is answered with finished, which the protocol allows and which keeps two
clients from each believing they own the screen.  Returns the new lock."
  (let* ((client (resource-client manager))
         (display (resource-display manager))
         (lock (allocate-resource client
                                  (resolve-interface "ext_session_lock_v1")
                                  :version (resource-version manager)
                                  :class 'ext-session-lock-v1
                                  :destroy-function #'destroy-session-lock)))
    (setf (ext-session-lock-v1-manager lock) manager
          (ext-session-lock-v1-compositor lock) (display-compositor display))
    (let ((active (display-session-lock display)))
      (cond
        (active
         (log-message :debug "client ~D: session lock ~D refused, ~D holds the lock"
                      (client-id client) (resource-id lock) (resource-id active))
         (finish-session-lock lock))
        ((session-lock-requested (ext-session-lock-v1-compositor lock) lock)
         (setf (display-session-lock display) lock
               (ext-session-lock-v1-locked-p lock) t)
         (ext-session-lock-v1.locked lock)
         (log-message :info "client ~D: session locked by lock ~D"
                      (client-id client) (resource-id lock)))
        (t
         (finish-session-lock lock))))
    lock))

;;; ---------------------------------------------------------------------------
;;; The lock
;;; ---------------------------------------------------------------------------

(defmethod ext-session-lock-v1.destroy ((lock ext-session-lock-v1))
  "Destroy LOCK, which is only legal while the session was never locked.

The locked event makes destroy a protocol error, because destroying the object
would unlock a session nobody asked to unlock; unlock_and_destroy is the request
for that case.  Surfaces made through LOCK remain valid and destroyable.
Returns NIL."
  (when (ext-session-lock-v1-locked-p lock)
    (protocol-error (resource-client lock) (resource-id lock)
                    +ext-session-lock-v1-error-invalid-destroy+
                    "destroy on a lock that was reported as locked; use \
unlock_and_destroy"))
  (destroy-resource lock)
  nil)

(defmethod ext-session-lock-v1.unlock-and-destroy ((lock ext-session-lock-v1))
  "Unlock the session and destroy LOCK.

Only legal once the locked event was sent: unlocking a session that was never
locked is invalid_unlock, and the client must use destroy instead.  The compositor
is told through SESSION-LOCK-UNLOCKED before the object leaves, so it can restore
what it hid.  Returns NIL."
  (unless (ext-session-lock-v1-locked-p lock)
    (protocol-error (resource-client lock) (resource-id lock)
                    +ext-session-lock-v1-error-invalid-unlock+
                    "unlock_and_destroy on a lock that was never reported as locked"))
  (let ((compositor (ext-session-lock-v1-compositor lock)))
    (setf (ext-session-lock-v1-locked-p lock) nil)
    (when (eq lock (display-session-lock (resource-display lock)))
      (setf (display-session-lock (resource-display lock)) nil))
    (session-lock-unlocked compositor lock)
    (log-message :info "client ~D: session unlocked, lock ~D destroyed"
                 (client-id (resource-client lock)) (resource-id lock))
    (destroy-resource lock)
    nil))

(defun destroy-session-lock (lock)
  "LOCK's id is gone: unlink it from its manager and its surfaces.

Reachable three ways.  A client that was refused destroys its lock.  A client that
was never answered is disconnected and its objects die with it.  And a client that
died while its lock was in force: the protocol says the session must not unlock in
response, so the display keeps naming LOCK even though its id is gone, and every
later request to lock is refused.  That leaves the session locked until a compositor
adds a recovery path of its own, which is exactly what the protocol permits.

The lock surfaces keep their ids and are told their lock is gone.  Returns NIL."
  (let ((display (resource-display lock)))
    (when (and (not (ext-session-lock-v1-locked-p lock))
               (eq lock (display-session-lock display)))
      (setf (display-session-lock display) nil)))
  (dolist (lock-surface (copy-list (ext-session-lock-v1-surfaces lock)))
    (unless (resource-destroyed-p lock-surface)
      (setf (ext-session-lock-surface-v1-lock lock-surface) nil)))
  (setf (ext-session-lock-v1-surfaces lock) nil
        (ext-session-lock-v1-manager lock) nil)
  nil)

;;; ---------------------------------------------------------------------------
;;; The lock's requests
;;; ---------------------------------------------------------------------------

(defun lock-surface-for-output (lock output)
  "LOCK's live lock surface for OUTPUT, or NIL.

A destroyed surface no longer counts, which is what lets a client replace a lock
surface after its output was re-announced."
  (find-if (lambda (lock-surface)
             (and (eq output (ext-session-lock-surface-v1-output lock-surface))
                  (not (resource-destroyed-p lock-surface))))
           (ext-session-lock-v1-surfaces lock)))

(defmethod ext-session-lock-v1.get-lock-surface ((lock ext-session-lock-v1)
                                                 surface output)
  "Give SURFACE the role of lock surface for OUTPUT and return the new object.

SURFACE must belong to LOCK's client, must not already have a role, and must not
have been committed or given a buffer: a lock surface's size comes from its
configure, so a surface that already chose one cannot become a lock surface.
OUTPUT must be a wl_output from the same client and must not already have a lock
surface in this lock, in which case the answer is duplicate_output.  The first
configure is sent before this returns."
  (let ((client (resource-client lock)))
    (unless (and (typep surface 'surface)
                 (eq client (resource-client surface)))
      (protocol-error client (resource-id lock) +error-invalid-object+
                      "get_lock_surface needs a wl_surface from this connection"))
    (unless (and (typep output 'output)
                 (eq client (resource-client output)))
      (protocol-error client (resource-id lock) +error-invalid-object+
                      "get_lock_surface needs a wl_output from this connection"))
    (when (surface-shell-surface surface)
      (protocol-error client (resource-id lock) +ext-session-lock-v1-error-role+
                      "wl_surface ~D already has a role" (resource-id surface)))
    (when (or (surface-committed-p surface) (surface-current-buffer surface)
              (surface-pending-attach-p surface))
      (protocol-error client (resource-id lock)
                      +ext-session-lock-v1-error-already-constructed+
                      "wl_surface ~D has a buffer attached or was committed"
                      (resource-id surface)))
    (when (lock-surface-for-output lock output)
      (protocol-error client (resource-id lock)
                      +ext-session-lock-v1-error-duplicate-output+
                      "wl_output ~D already has a lock surface"
                      (resource-id output)))
    (let ((lock-surface (allocate-resource
                         client
                         (resolve-interface "ext_session_lock_surface_v1")
                         :version (resource-version lock)
                         :class 'ext-session-lock-surface-v1
                         :destroy-function #'destroy-session-lock-surface)))
      (setf (ext-session-lock-surface-v1-lock lock-surface) lock
            (ext-session-lock-surface-v1-surface lock-surface) surface
            (ext-session-lock-surface-v1-output lock-surface) output
            (surface-shell-surface surface) lock-surface)
      (push lock-surface (ext-session-lock-v1-surfaces lock))
      (multiple-value-bind (width height) (session-lock-surface-size output)
        (configure-session-lock-surface lock-surface width height))
      (log-message :debug "client ~D: lock surface ~D for wl_surface ~D on wl_output ~D"
                   (client-id client) (resource-id lock-surface)
                   (resource-id surface) (resource-id output))
      lock-surface)))

;;; ---------------------------------------------------------------------------
;;; The lock surface
;;; ---------------------------------------------------------------------------

(defun lock-surface-open-p (lock-surface)
  "Whether LOCK-SURFACE may still be changed: alive, and its wl_surface is."
  (and (not (resource-destroyed-p lock-surface))
       (ext-session-lock-surface-v1-live-p lock-surface)
       (ext-session-lock-surface-v1-surface lock-surface)))

(defun configure-session-lock-surface (lock-surface width height)
  "Send LOCK-SURFACE a configure of exactly WIDTH x HEIGHT and return its serial.

WIDTH and HEIGHT are in surface-local coordinates and must be positive: unlike
xdg-shell there is no \"you choose\" value, because a lock surface covers an
output.  The serial is recorded before the event leaves, because the client's
ack_configure consumes it and that record is what makes a stale ack detectable.
Returns NIL when the surface is already gone."
  (unless (lock-surface-open-p lock-surface)
    (return-from configure-session-lock-surface nil))
  (let* ((client (resource-client lock-surface))
         (serial (display-next-serial (resource-display lock-surface))))
    (ext-session-lock-surface-v1.configure lock-surface serial width height)
    (setf (ext-session-lock-surface-v1-configure-serial lock-surface) serial
          (ext-session-lock-surface-v1-configure-width lock-surface) width
          (ext-session-lock-surface-v1-configure-height lock-surface) height
          (ext-session-lock-surface-v1-configure-count lock-surface)
          (1+ (ext-session-lock-surface-v1-configure-count lock-surface))
          (ext-session-lock-surface-v1-pending-serials lock-surface)
          (cons serial (ext-session-lock-surface-v1-pending-serials lock-surface)))
    (log-message :debug "client ~D: lock surface ~D configured ~Dx~D (serial ~D)"
                 (client-id client) (resource-id lock-surface) width height serial)
    serial))

(defmethod ext-session-lock-surface-v1.ack-configure
    ((lock-surface ext-session-lock-surface-v1) serial)
  "Consume SERIAL and every configure sent before it on LOCK-SURFACE.

A serial never sent, or one already consumed, is invalid_serial.  The size that
serial configured becomes the size the next commit's buffer must match.  A
destroyed object or one whose wl_surface is gone ignores the request, because the
client may still be draining its queue.  Returns NIL."
  (unless (lock-surface-open-p lock-surface)
    (return-from ext-session-lock-surface-v1.ack-configure nil))
  (let* ((client (resource-client lock-surface))
         (pending (ext-session-lock-surface-v1-pending-serials lock-surface))
         (tail (member serial pending)))
    (unless tail
      (protocol-error client (resource-id lock-surface)
                      +ext-session-lock-surface-v1-error-invalid-serial+
                      "serial ~D was never sent by this lock surface, or was \
already acknowledged (pending: ~S)"
                      serial pending))
    (setf (ext-session-lock-surface-v1-pending-serials lock-surface) (ldiff pending tail)
          (ext-session-lock-surface-v1-last-acked-serial lock-surface) serial
          (ext-session-lock-surface-v1-acknowledged-p lock-surface) t
          (ext-session-lock-surface-v1-acked-width lock-surface)
          (ext-session-lock-surface-v1-configure-width lock-surface)
          (ext-session-lock-surface-v1-acked-height lock-surface)
          (ext-session-lock-surface-v1-configure-height lock-surface))
    (log-message :debug "client ~D: ack_configure ~D on lock surface ~D"
                 (client-id client) serial (resource-id lock-surface))
    nil))

(defmethod ext-session-lock-surface-v1.destroy
    ((lock-surface ext-session-lock-surface-v1))
  "Destroy LOCK-SURFACE; the wl_surface stays alive and loses its role."
  (destroy-resource lock-surface))

(defun destroy-session-lock-surface (lock-surface)
  "LOCK-SURFACE's id is gone: unlink it from its wl_surface, its lock and the compositor.

The wl_surface returns to the state it had before get_lock_surface, ready for
another role after a fresh commit.  The compositor is told through
SESSION-LOCK-SURFACE-CLOSED, which is where a fallback for the output belongs.
Returns NIL."
  (let ((surface (ext-session-lock-surface-v1-surface lock-surface)))
    (when (and surface
               (not (resource-destroyed-p surface))
               (eq (surface-shell-surface surface) lock-surface))
      (setf (surface-shell-surface surface) nil
            (surface-mapped-p surface) nil)
      (session-lock-surface-closed surface lock-surface))
    (let ((lock (ext-session-lock-surface-v1-lock lock-surface)))
      (when lock
        (setf (ext-session-lock-v1-surfaces lock)
              (remove lock-surface (ext-session-lock-v1-surfaces lock)
                      :test #'eq))))
    (setf (ext-session-lock-surface-v1-live-p lock-surface) nil
          (ext-session-lock-surface-v1-surface lock-surface) nil
          (ext-session-lock-surface-v1-lock lock-surface) nil
          (ext-session-lock-surface-v1-pending-serials lock-surface) nil))
  nil)

;;; ---------------------------------------------------------------------------
;;; Committing: the role's checks and hooks
;;; ---------------------------------------------------------------------------

(defmethod surface-shell-check-commit ((lock-surface ext-session-lock-surface-v1)
                                       surface)
  "Refuse a lock surface commit the protocol does not allow.

Three rules.  A commit before the first configure was acknowledged has no size to
be measured against, and the protocol makes it an error.  A commit whose buffer
would be null is an error at any time: a lock surface is a picture of an output,
and unlocking is the request that takes it away.  And the buffer that becomes
current must be the size the last acked configure named, measured in the
surface's own coordinates through its buffer scale."
  (unless (lock-surface-open-p lock-surface)
    (return-from surface-shell-check-commit nil))
  (let ((client (resource-client lock-surface)))
    (unless (ext-session-lock-surface-v1-acknowledged-p lock-surface)
      (protocol-error client (resource-id lock-surface)
                      +ext-session-lock-surface-v1-error-commit-before-first-ack+
                      "the surface was committed before its first configure was \
acknowledged"))
    (let ((buffer (if (surface-pending-attach-p surface)
                      (surface-pending-buffer surface)
                      (surface-current-buffer surface))))
      (unless buffer
        (protocol-error client (resource-id lock-surface)
                        +ext-session-lock-surface-v1-error-null-buffer+
                        "a lock surface cannot be committed with a null buffer"))
      (multiple-value-bind (width height) (buffer-pixel-size buffer)
        (when (and (plusp width) (plusp height))
          (let ((scale (max 1 (surface-buffer-scale surface)))
                (acked-width (ext-session-lock-surface-v1-acked-width lock-surface))
                (acked-height (ext-session-lock-surface-v1-acked-height lock-surface)))
            (unless (and (= width (* acked-width scale))
                         (= height (* acked-height scale)))
              (protocol-error client (resource-id lock-surface)
                              +ext-session-lock-surface-v1-error-dimensions-mismatch+
                              "buffer ~Dx~D at scale ~D does not match the acked \
size ~Dx~D"
                              width height scale acked-width acked-height)))))))
  nil)

(defmethod surface-shell-committed ((lock-surface ext-session-lock-surface-v1)
                                    surface damage)
  "Follow SURFACE's mapping and tell the compositor the lock surface committed.

DAMAGE is the client's own damage and is not this layer's business: a lock
surface that draws itself anew keeps its node and the compositor's normal damage
accounting does the rest.  Returns NIL."
  (declare (ignore damage))
  (unless (lock-surface-open-p lock-surface)
    (return-from surface-shell-committed nil))
  (let ((mapped (and (surface-mapped-p surface) t)))
    (unless (eq mapped (ext-session-lock-surface-v1-mapped-p lock-surface))
      (setf (ext-session-lock-surface-v1-mapped-p lock-surface) mapped)
      (log-message :debug "client ~D: lock surface ~D ~:[unmapped~;mapped~]"
                   (client-id (resource-client lock-surface))
                   (resource-id lock-surface) mapped))
    (session-lock-surface-committed surface lock-surface))
  nil)

(defmethod surface-shell-lost ((lock-surface ext-session-lock-surface-v1) surface)
  "The wl_surface died under this role: stop pointing at it and tell the compositor.

SURFACE is already unlinked, so the fallback for the output is the compositor's
answer and is asked for with a NIL surface.  Returns NIL."
  (declare (ignore surface))
  (when (ext-session-lock-surface-v1-live-p lock-surface)
    (setf (ext-session-lock-surface-v1-live-p lock-surface) nil
          (ext-session-lock-surface-v1-mapped-p lock-surface) nil
          (ext-session-lock-surface-v1-surface lock-surface) nil
          (ext-session-lock-surface-v1-pending-serials lock-surface) nil)
    (session-lock-surface-closed nil lock-surface))
  nil)
