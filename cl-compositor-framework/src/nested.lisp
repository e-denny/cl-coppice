;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The nested backend: our compositor as a client of another compositor.
;;;; (docs/framework.md §2, docs/roadmap.md phase 3.)
;;;;
;;;; There is no new rendering here.  A nested session is a HEADLESS-COMPOSITOR --
;;;; same display, same scene, same seat -- whose frame destination is a wl_shm
;;;; buffer in a parent compositor instead of a target of its own, and whose input
;;;; devices are the parent's wl_pointer and wl_keyboard instead of a test's
;;;; INJECT-* calls.  Two function slots on the compositor (compositor-frame-preparer
;;;; and compositor-frame-presenter) are the whole seam, which is why this file can
;;;; live outside cf.backend.headless and the headless backend never learns that a
;;;; parent exists.
;;;;
;;;; What the parent sees is an ordinary toplevel: an xdg_surface with a title and
;;;; an app_id, double-buffered shm buffers attached and committed, and a frame
;;;; callback requested per commit.  What the nested compositor sees is its own
;;;; display on its own socket, with clients of its own -- the two are the same
;;;; process and still two separate protocol endpoints.
;;;;
;;;; Input crosses in the other direction: a parent pointer motion becomes
;;;; CF:INJECT-POINTER-MOTION in our output space, and a parent key becomes
;;;; CF:INJECT-KEY after its evdev code is translated back to a key name.  Modifier
;;;; state is recomputed from our own key table rather than copied from the parent's
;;;; masks, because the masks belong to the parent's keymap and our clients are sent
;;;; ours.
;;;;
;;;; v0 limits, stated so they are not mistaken for bugs:
;;;;   * a parent configure that carries a size *is* honoured (RESIZE-OUTPUT): the
;;;;     output, its scene and its buffers become that size, because a tiling parent
;;;;     is telling us how much space we were given.  Inner clients are not resized
;;;;     -- a client's size is its own statement -- so a window can end up larger
;;;;     than the output, exactly as on a tiny screen
;;;;   * two shm buffers, no more: a frame that finds no free buffer is deferred
;;;;     until the parent releases one
;;;;   * the pointer's *image* is the parent's: the parent already draws its cursor
;;;;     over our surface, from its own theme at its own scale, so this session does
;;;;     not draw a second one inside the output (D39).  A client that installs a
;;;;     cursor surface (wl_pointer.set_cursor) is still ignored -- cursor surfaces
;;;;     are phase 5 -- and what a person sees is the parent's pointer
;;;;   * the two reactors are polled, not merged into one epoll set
;;;;   * only the toplevel role is created; no popups, no decoration negotiation

(in-package #:cf.backend.nested)

;;; ---------------------------------------------------------------------------
;;; State
;;; ---------------------------------------------------------------------------

(defstruct (buffer-slot (:constructor make-buffer-slot))
  (buffer nil)                    ; wayland.client:client-buffer
  (target nil)                    ; pixman target over the buffer's pixels
  (free-p t)
  ;; The frame this slot's pixels were brought up to date with, or NIL for a buffer
  ;; the parent has never seen (D50).
  (frame nil)
  ;; What this slot owes, accumulated frame by frame rather than derived from a
  ;; two-frame history, and the region its last answer handed out (D133).
  (debt nil))

(defstruct (buffer-debt (:constructor make-buffer-debt))
  "What one parent buffer owes (D133); the nested twin of VT-BUFFER-DEBT.

PENDING is the union of the damage of the frames this slot missed, or FULL-P when a
frame that painted everything is one of them.  ANSWERED is the region the last
SLOT-REPAINT-REGION handed out, which the caller may still be drawing from: the two are
swapped when the answer is given, so a frame allocates nothing."
  (pending (render:make-region))
  (answered (render:make-region))
  (full-p nil))

(defclass nested-backend ()
  ((display :initarg :display :reader nested-display)
   (compositor :initarg :compositor :reader nested-compositor)
   (width :initarg :width :accessor nested-width)
   (height :initarg :height :accessor nested-height)
   (parent-compositor :initform nil :accessor nested-parent-compositor)
   (surface :initform nil :accessor nested-surface)
   (shm :initform nil :accessor nested-shm)
   (seat :initarg :seat :initform nil :accessor nested-seat)
   (seat-name :initform nil :accessor nested-seat-name)
   (pointer :initform nil :accessor nested-pointer)
   (keyboard :initform nil :accessor nested-keyboard)
   (wm-base :initform nil :accessor nested-wm-base)
   (xdg-surface :initform nil :accessor nested-xdg-surface)
   (toplevel :initform nil :accessor nested-toplevel)
   (pool :initform nil :accessor nested-pool)
   (buffers :initform nil :accessor nested-buffers)
   (current :initform nil :accessor nested-current)
   ;; The frame number every prepare consumes, whether or not the frame reaches
   ;; the parent: a frame that painted nothing still advances the sequence, or a
   ;; slot taken for it could never be told apart from the one before (D50).
   (sequence :initform 0 :accessor nested-sequence)
   (configure-serial :initform nil :accessor nested-configure-serial)
   (configured-p :initform nil :accessor nested-configured-p)
   (mapped-p :initform nil :accessor nested-mapped-p)
   (awaiting-frame-p :initform nil :accessor nested-awaiting-frame-p)
   ;; The parent's pointer: the serial of its last enter (set_cursor requires one),
   ;; the picture we have asked it to show (:blank, or :default before we have asked),
   ;; and the serial we last asked with -- a new enter is worth asking again, because
   ;; a compositor may reset a client's cursor when the pointer comes back.  See
   ;; SYNC-PARENT-CURSOR (D41).
   (parent-pointer-serial :initform nil :accessor nested-parent-pointer-serial)
   (parent-cursor-state :initform :default :accessor nested-parent-cursor-state)
   (parent-cursor-serial :initform nil :accessor nested-parent-cursor-serial)
   (blank-cursor-surface :initform nil :accessor nested-blank-cursor-surface)
   (blank-cursor-pool :initform nil :accessor nested-blank-cursor-pool)
   (blank-cursor-buffer :initform nil :accessor nested-blank-cursor-buffer)
   (closing-p :initform nil :accessor nested-closing-p)
   ;; An optional hook that lets the *parent's own* reactor run: it takes a timeout
   ;; in seconds.  It is NIL in the ordinary case (the parent is another process, so
   ;; our socket read is all the waiting there is); the in-process gate passes one
   ;; that runs the parent compositor's reactor.  Dispatching our own connection is
   ;; this package's job and happens whether a pump is set or not.
   (pump :initarg :pump :initform nil :accessor nested-pump)
   ;; Evidence a gate can read without guessing (all counted, never inferred).
   (frame-count :initform 0 :accessor nested-frame-count)
   (pointer-event-count :initform 0 :accessor nested-pointer-event-count)
   (key-count :initform 0 :accessor nested-key-count)
   (parent-keymap-size :initform 0 :accessor nested-parent-keymap-size))
  (:documentation
   "A nested session: the parent connection, the parent-side window, and the
nested compositor that draws into it."))

(defmethod print-object ((backend nested-backend) stream)
  (print-unreadable-object (backend stream :type t)
    (format stream "~Dx~D, ~D frame~:P, ~:[not mapped~;mapped~]"
            (nested-width backend) (nested-height backend)
            (nested-frame-count backend) (nested-mapped-p backend))))

;;; ---------------------------------------------------------------------------
;;; Waiting without blocking the parent
;;; ---------------------------------------------------------------------------

(defun wait-until (backend predicate &key (timeout 10) (interval 0.01))
  "Pump the parent connection until PREDICATE returns true, or TIMEOUT seconds pass.

Every wait in this file goes through here, so the in-process gate (where the parent
compositor is in this image and must be pumped) and a real session (where the
parent is another process and its reply arrives on the socket) take the same path."
  (let ((deadline (+ (get-internal-real-time)
                     (round (* timeout internal-time-units-per-second)))))
    (loop
      (when (funcall predicate)
        (return t))
      (when (> (get-internal-real-time) deadline)
        (return nil))
      (handler-case
          (wc:dispatch (nested-display backend) :timeout interval)
        (wc:client-error ()
          (return nil)))
      (when (nested-pump backend)
        (funcall (nested-pump backend) 0)))))

;;; ---------------------------------------------------------------------------
;;; Starting
;;; ---------------------------------------------------------------------------

(defun make-parent-pointer (backend)
  "Bind the parent's wl_pointer and route its events into our seat."
  (let ((pointer (wc:wl-seat.get-pointer (nested-seat backend))))
    (push (lambda (event &rest arguments)
            (handle-pointer-event backend event arguments))
          (wc:proxy-hooks pointer))
    pointer))

(defun make-parent-keyboard (backend)
  "Bind the parent's wl_keyboard and route its events into our seat."
  (let ((keyboard (wc:wl-seat.get-keyboard (nested-seat backend))))
    (push (lambda (event &rest arguments)
            (handle-keyboard-event backend event arguments))
          (wc:proxy-hooks keyboard))
    keyboard))

(defun update-devices (backend capabilities)
  "Create the devices the parent's new capability mask allows.

A device is not destroyed when a capability goes away: releasing it is a request
the client sends, and a nested session that lost its pointer is a session whose
parent stopped offering one -- it will not be sent events either way."
  (when (and (logtest srv:+wl-seat-capability-pointer+ capabilities)
             (null (nested-pointer backend)))
    (setf (nested-pointer backend) (make-parent-pointer backend)))
  (when (and (logtest srv:+wl-seat-capability-keyboard+ capabilities)
             (null (nested-keyboard backend)))
    (setf (nested-keyboard backend) (make-parent-keyboard backend))))

(defun parent-seat-hooks (backend seat)
  (push (lambda (event &rest arguments)
          ;; CASE, not ECASE: a newer parent may send a seat event this version has
          ;; no use for, and that is not an error.
          (case event
            (:capabilities (update-devices backend (first arguments)))
            (:name (setf (nested-seat-name backend) (first arguments)))))
        (wc:proxy-hooks seat)))

(defun bind-parent-globals (backend registry)
  "Bind what a nested output needs; return false when the parent cannot host us."
  (let ((globals '()))
    (push (lambda (event &rest arguments)
            (when (eq event :global)
              (push arguments globals)))
          (wc:proxy-hooks registry))
    (wc:flush (nested-display backend))
    (unless (wait-until backend
                        (lambda ()
                          (and (find "wl_compositor" globals :key #'second :test #'string=)
                               (find "wl_shm" globals :key #'second :test #'string=)))
                        :timeout 10)
      (error "the parent did not announce wl_compositor and wl_shm"))
    (flet ((bind (interface version)
             (let ((global (find interface globals :key #'second :test #'string=)))
               (and global
                    (wc:wl-registry.bind registry (first global) interface version)))))
      (let ((compositor (bind "wl_compositor" 3))
            (shm (bind "wl_shm" 1))
            (seat (bind "wl_seat" 4))
            (wm-base (bind "xdg_wm_base" 1)))
        (unless (and compositor shm)
          (error "the parent does not offer wl_compositor and wl_shm"))
        (when seat
          (setf (nested-seat backend) seat)
          (parent-seat-hooks backend seat))
        (when wm-base
          (setf (nested-wm-base backend) wm-base))
        ;; The parent answers get_registry, the binds, the seat's capabilities and
        ;; (with xdg-shell) nothing else yet; one roundtrip after the binds is where
        ;; the devices exist and a configure can be acked.
        (setf (nested-parent-compositor backend) compositor
              (nested-shm backend) shm)
        t))))

(defun nested-scale (backend)
  "Device pixels per layout coordinate for this session: the inner output's scale.

One number, read from the compositor, so the output this session offers its clients,
the buffers it hands the parent and the scene it draws cannot disagree (D49)."
  (max 1 (round (headless:compositor-scale (nested-compositor backend)))))

(defun create-parent-surface (backend)
  "Create the parent-side wl_surface our output is presented into.

The surface says `set_buffer_scale' when the output is scaled: our buffers are
device pixels, and the parent must divide that scale out to get the layout size it
configures us at.  Without it a scale-2 session would ask for a window twice the
size its buffer describes -- or, at scale 1, change nothing at all."
  (let* ((surface (wc:wl-compositor.create-surface
                   (nested-parent-compositor backend)))
         (scale (nested-scale backend)))
    (setf (nested-surface backend) surface)
    (when (> scale 1)
      (wc:wl-surface.set-buffer-scale surface scale))
    surface))

(defun pump-roundtrip (backend)
  "A roundtrip that lets the parent (in another process, or in this image) run."
  (let* ((display (nested-display backend))
         (callback (wc:wl-display.sync display))
         (done nil))
    (push (lambda (event &rest arguments)
            (declare (ignore arguments))
            (when (eq event :done)
              (setf done t)))
          (wc:proxy-hooks callback))
    (wc:flush display)
    (unless (wait-until backend (lambda () done) :timeout 10)
      (error "the parent did not answer a sync"))))

(defun request-parent-frame (backend &key after)
  "Ask the parent for a frame callback; call AFTER, if any, when it fires."
  (let ((callback (wc:wl-surface.frame (nested-surface backend))))
    (push (lambda (event &rest arguments)
            (declare (ignore arguments))
            (when (eq event :done)
              (setf (nested-awaiting-frame-p backend) nil)
              (when after (funcall after))))
          (wc:proxy-hooks callback))
    callback))

(defun create-buffers (backend)
  "One pool, two buffers, one pixman target per buffer, and their release hooks.

The buffers are the output's *device* size: the layout size the parent configured
times the output scale.  At scale 1 that is the same rectangle it always was."
  (let* ((scale (nested-scale backend))
         (width (* (nested-width backend) scale))
         (height (* (nested-height backend) scale))
         (stride (* width 4))
         (frame-size (* stride height))
         (pool (wc:make-client-pool (nested-shm backend) (* 2 frame-size))))
    (setf (nested-pool backend) pool)
    (dotimes (index 2)
      (let* ((buffer (wc:allocate-client-buffer pool
                                                :offset (* index frame-size)
                                                :width width :height height
                                                :stride stride :format 0))
             (slot (make-buffer-slot
                    :buffer buffer
                    :target (render:make-target-over-pointer
                             (wc:client-buffer-pointer buffer) width height
                             :stride stride))))
        ;; A release is the parent saying "I have the pixels".  The slot becomes
        ;; drawable again, and if a frame was deferred for want of a buffer it is
        ;; requested now -- only when something is actually dirty, or every release
        ;; would schedule another frame forever.
        (push (lambda (event &rest arguments)
                (declare (ignore arguments))
                (when (eq event :release)
                  (setf (buffer-slot-free-p slot) t)
                  (when (headless:compositor-dirty-p (nested-compositor backend))
                    (headless:request-frame (nested-compositor backend)))))
              (wc:proxy-hooks (wc:client-buffer-proxy buffer)))
        (push slot (nested-buffers backend))))))

(defun resize-output (backend width height)
  "Make the nested output WIDTH x HEIGHT: new buffers, new scene size, new frame.

The parent's `xdg_toplevel.configure' is the only way a nested session learns how much
space it was given, and v0 used to ignore it: a tiling parent then drew a 1024x640
window inside a much larger slot and the manual test looked 'too small' (D37).  The
buffers belong to the old size, so they are destroyed first and made again; inner
clients are not resized, and the scene keeps every node where it was.

A configure that arrives while the parent still holds our last buffer cannot destroy
the buffer being presented -- but it does not need to: presenting happens
synchronously inside a frame, and a configure is dispatched between frames, so the
buffer in `nested-current' is ours again by the time this runs."
  (unless (and (= width (nested-width backend)) (= height (nested-height backend)))
    (setf (nested-width backend) width
          (nested-height backend) height)
    (dolist (slot (nested-buffers backend))
      (ignore-errors (wc:destroy-client-buffer (buffer-slot-buffer slot))))
    ;; The new buffers hold nothing anyone has seen, and their debts go with the
    ;; old slots: a slot is made again by CREATE-BUFFERS (D50, D133).
    (setf (nested-buffers backend) nil
          (nested-current backend) nil)
    (when (nested-pool backend)
      (ignore-errors (wc:destroy-client-pool (nested-pool backend)))
      (setf (nested-pool backend) nil))
    (create-buffers backend)
    (headless:resize-compositor (nested-compositor backend) width height)
    (srv:log-message :info "nested: the parent gave us ~Dx~D" width height)
    (headless:request-frame (nested-compositor backend)))
  backend)

(defun create-parent-toplevel (backend)
  "Give our parent surface the toplevel role and wait for the initial configure.

The commit that asks for the configure carries no buffer on purpose: the protocol's
first commit is the client saying \"tell me a size\".  Our size is chosen already, so
the configure is acknowledged and its size ignored (see the header)."
  (let* ((wm-base (nested-wm-base backend))
         (surface (nested-surface backend))
         (shell (wc:xdg-wm-base.get-xdg-surface wm-base surface))
         (toplevel (wc:xdg-surface.get-toplevel shell)))
    (setf (nested-xdg-surface backend) shell
          (nested-toplevel backend) toplevel)
    (wc:xdg-toplevel.set-title toplevel "coppice nested")
    (wc:xdg-toplevel.set-app-id toplevel "coppice")
    (push (lambda (event &rest arguments)
            (declare (ignore arguments))
            (when (eq event :close)
              ;; The user closed the window: end the nested session, do not
              ;; pretend the surface is still there.
              (setf (nested-closing-p backend) t)
              (headless:stop-compositor (nested-compositor backend))))
          (wc:proxy-hooks toplevel))
    ;; xdg_toplevel.configure carries the size the parent offers.  A tiling parent
    ;; offers the slot we were given; 0x0 is "choose for yourself", which is what the
    ;; first configure says and what our fixed size already answered.
    (push (lambda (event &rest arguments)
            (when (eq event :configure)
              (destructuring-bind (width height &rest states) arguments
                (declare (ignore states))
                (when (and (integerp width) (plusp width)
                           (integerp height) (plusp height))
                  (resize-output backend width height)))))
          (wc:proxy-hooks toplevel))
    ;; xdg_surface.configure arrives on the xdg_surface object, not the toplevel.
    (push (lambda (event &rest arguments)
            (when (eq event :configure)
              (let ((serial (first arguments)))
                (setf (nested-configure-serial backend) serial)
                (wc:xdg-surface.ack-configure shell serial)
                (setf (nested-configured-p backend) t))))
          (wc:proxy-hooks shell))
    (wc:wl-surface.commit surface)
    (wc:flush (nested-display backend))
    (unless (wait-until backend (lambda () (nested-configured-p backend)) :timeout 10)
      (error "the parent never configured our toplevel"))))

(defun start-nested (&key parent-path (width 256) (height 256) (scale 1)
                          (display-name "wayland-1")
                          runtime-dir
                          (pump nil)
                          (compositor-class 'headless:headless-compositor))
  "Run a compositor inside the compositor at PARENT-PATH.

Returns a NESTED-BACKEND.  The nested compositor's own display is
`(compositor-display (nested-compositor ...))`; a client is started against it the
same way a client is started against any compositor.  DISPLAY-NAME defaults to
wayland-1, which is wrong if the parent is also wayland-1: pass one.

PUMP takes a timeout in seconds and is for the case where the parent compositor is
in *this* image (the gate); it is NIL by default, which is right when the parent is
another process, because then our own socket read is the only thing that has to
wait.

COMPOSITOR-CLASS is passed through to MAKE-HEADLESS-COMPOSITOR: a nested
session is a session of *this* compositor, so its policy (cl-tinywl's,
coppice's) applies when the input device is a parent pointer instead of a
test's injection."
  (let ((display nil)
        (compositor nil)
        (backend nil))
    (handler-case
        (progn
          (setf display (wc:connect :path parent-path)
                compositor (headless:make-headless-compositor
                            :width width :height height :scale scale
                            :display-name display-name
                            :runtime-dir runtime-dir
                            :compositor-class compositor-class)
                backend (make-instance 'nested-backend
                                       :display display
                                       :compositor compositor
                                       :width width
                                       :height height
                                       :pump pump))
          ;; Our own cursor is the fallback inside this window: when the client under
          ;; the pointer has an image we draw that, and when it has none we draw our
          ;; own arrow.  The parent is told to draw nothing over our surface for as
          ;; long as we are alive (SYNC-PARENT-CURSOR), so exactly one pointer is ever
          ;; visible.  D39 hid our cursor instead and let the parent's through; that
          ;; left the client's image with nowhere to appear, and handing the pointer
          ;; back mid-window is what made it vanish (D41, revised).
          (let ((registry (wc:wl-display.get-registry display)))
            ;; BIND-PARENT-GLOBALS fills in the slots of what the parent offers.
            (unless (bind-parent-globals backend registry)
              (error "the parent cannot host a nested output"))
            (create-parent-surface backend)
            (pump-roundtrip backend)
            (when (nested-wm-base backend)
              (create-parent-toplevel backend))
            (create-buffers backend)
            ;; From here on the compositor owns the frame clock: a dirty output asks
            ;; for a render, our preparer hands it a free parent buffer, and the
            ;; presenter attaches and commits it.
            (setf (headless:compositor-frame-preparer compositor)
                  (lambda (inner)
                    (declare (ignore inner))
                    (prepare-nested-frame backend))
                  (headless:compositor-frame-presenter compositor)
                  (lambda (inner target damage)
                    (declare (ignore inner target))
                    (present-nested-frame backend damage)))
            (headless:request-frame compositor)
            backend))
      (error (condition)
        ;; A half-started backend owns a socket, a parent connection and a display;
        ;; leaving any of them behind turns a failed start into a leaked one.
        (cond
          (backend (ignore-errors (stop-nested backend)))
          (t
           (when display (ignore-errors (wc:disconnect display)))
           (when compositor
             (ignore-errors (srv:close-display
                             (headless:compositor-display compositor))))))
        (error condition)))))

;;; ---------------------------------------------------------------------------
;;; Drawing and presenting
;;; ---------------------------------------------------------------------------

(defun slot-debt (slot)
  "SLOT's debt, made on first use."
  (or (buffer-slot-debt slot)
      (setf (buffer-slot-debt slot) (make-buffer-debt))))

(defun slot-repaint-region (slot)
  "What SLOT's buffer has to repaint before a frame can be shown from it.

A buffer the parent has never seen is painted whole, and so is one whose pixels are
unknown: a frame that painted everything (a new buffer, a resize) while this slot was not
the one being drawn.

Otherwise the answer is the union of the damage of every frame this slot missed,
accumulated per slot as the frames are recorded -- so a frame that painted nothing adds
nothing, and a debt never goes stale for being old (D133).  Answering resets the debt: the
region returned is exactly what the frame now being prepared is responsible for.  It
belongs to the backend and is reused for that slot, so a caller must draw before the next
prepare."
  (if (null (buffer-slot-frame slot))
      :full
      (let* ((debt (slot-debt slot))
             (answered (buffer-debt-answered debt)))
        (if (buffer-debt-full-p debt)
            ;; The frame taking this answer repaints the slot whole, so the debt
            ;; restarts empty -- in PENDING, which no caller is reading.
            (progn (setf (buffer-debt-full-p debt) nil)
                   (render:region-clear (buffer-debt-pending debt))
                   :full)
            (let ((pending (buffer-debt-pending debt)))
              (render:region-clear answered)
              (setf (buffer-debt-pending debt) answered
                    (buffer-debt-answered debt) pending)
              pending)))))

(defun record-frame-damage (backend frame damage)
  "Remember what FRAME painted: DAMAGE (a region) or NIL for \"everything\".

Every slot the frame is newer than owes it: the union of its debt and DAMAGE, or \"pixels
unknown\" when DAMAGE is NIL.  A slot drawn *in* FRAME owes nothing -- the paint that frame
made brought its pixels up to date -- which is why PREPARE-NESTED-FRAME records the slot's
frame number before PRESENT-NESTED-FRAME gets here.

DAMAGE is what the frame painted against the frame before, and an empty frame adds
nothing: that is the point of a debt accumulated per slot rather than a two-frame history,
which an empty frame would evict an entry from (D133)."
  (dolist (slot (nested-buffers backend))
    (let ((held (buffer-slot-frame slot)))
      (when (and held (< held frame))
        (let ((debt (slot-debt slot)))
          (cond
            ((null damage)
             (setf (buffer-debt-full-p debt) t))
            ((or (buffer-debt-full-p debt)
                 (render:region-empty-p damage)))
            (t
             (render:region-union (buffer-debt-pending debt)
                                  (buffer-debt-pending debt)
                                  damage)))))))
  nil)

(defun prepare-nested-frame (backend)
  "The target for this frame, and the least it must repaint; NIL when it cannot draw.

The target is the first parent buffer the parent has released.  One frame in flight:
the parent's frame callback is the clock, so a second commit before it arrives would
be a second frame the parent never asked for.

The second value is this buffer's own damage requirement -- :FULL for a buffer the
parent has not seen, else the damage of the frames this buffer missed -- which the
compositor merges with what changed since its last frame (D48, D50)."
  (when (or (nested-closing-p backend)
            (nested-awaiting-frame-p backend))
    (return-from prepare-nested-frame nil))
  (let ((slot (find-if #'buffer-slot-free-p (nested-buffers backend))))
    (unless slot
      (return-from prepare-nested-frame nil))
    (setf (buffer-slot-free-p slot) nil
          (nested-current backend) slot)
    (let ((next-frame (1+ (nested-sequence backend))))
      (prog1 (values (buffer-slot-target slot)
                     (slot-repaint-region slot))
        (setf (nested-sequence backend) next-frame)
        ;; The frame this buffer will be, decided before it is drawn so that the
        ;; presenter's history and the next prepare agree about age.
        (setf (buffer-slot-frame slot) next-frame)))))

(defun damage-in-surface-coordinates (compositor damage)
  "DAMAGE (device pixels) as (X Y WIDTH HEIGHT) rectangles in surface-local units.

wl_surface.damage takes surface-local coordinates, so a scaled output divides by the
scale -- rounding outwards, because a damage rectangle that is a pixel too small
leaves a stale pixel on screen and one too large only repaints it."
  (let ((scale (max 1 (round (headless:compositor-scale compositor)))))
    (loop for (x y width height) in (render:region-rectangles damage)
          collect (list (floor x scale)
                        (floor y scale)
                        (ceiling (+ x width) scale)
                        (ceiling (+ y height) scale)))))

(defun present-nested-frame (backend damage)
  "Attach the frame we just drew, damage what changed, commit, ask for a frame.

Presenting before the inner clients' buffers are released is deliberate: the
pixels are in the parent's buffer now, so the frame that contains them exists.

DAMAGE is what the compositor painted: :FULL (a new buffer, or one too old to
trust), or a device-pixel region.  The parent is told exactly that, in surface
coordinates, instead of the whole buffer -- which is what makes a nested frame cost
its damage rather than its size (D48, D50)."
  (let ((slot (nested-current backend)))
    (unless slot
      (return-from present-nested-frame nil))
    (let ((surface (nested-surface backend))
          (compositor (nested-compositor backend))
          (frame (buffer-slot-frame slot)))
      (when (and (not (eq damage :full))
                 (render:region-empty-p damage))
        ;; Nothing changed since the last frame, so the buffer this slot holds is
        ;; already what the parent is showing: do not attach, do not commit, and
        ;; give the slot straight back.  Committing an unchanged frame every time
        ;; the compositor was dirty for a non-visual reason would cost a round trip
        ;; and a parent repaint for nothing (D48, D50).
        (setf (buffer-slot-free-p slot) t)
        (record-frame-damage backend frame damage)
        (return-from present-nested-frame nil))
      (wc:wl-surface.attach surface (buffer-slot-buffer slot) 0 0)
      (cond
        ((eq damage :full)
         (wc:wl-surface.damage surface 0 0 (nested-width backend) (nested-height backend)))
        (t
         (dolist (rect (damage-in-surface-coordinates compositor damage))
           (wc:wl-surface.damage surface (first rect) (second rect)
                                 (third rect) (fourth rect)))))
      (request-parent-frame backend
                            :after (lambda ()
                                     (when (and (not (nested-closing-p backend))
                                                (headless:compositor-dirty-p
                                                 (nested-compositor backend)))
                                       (headless:request-frame
                                        (nested-compositor backend)))))
      (wc:wl-surface.commit surface)
      (wc:flush (nested-display backend))
      ;; Only after the commit is the buffer's contents the parent's business, so
      ;; this frame's damage is what the slots will owe when they come round again.
      (record-frame-damage backend frame (unless (eq damage :full) damage))
      (setf (nested-awaiting-frame-p backend) t
            (nested-mapped-p backend) t)
      (incf (nested-frame-count backend))))
  nil)

;;; ---------------------------------------------------------------------------
;;; The pointer's picture, again
;;; ---------------------------------------------------------------------------
;;
;; D39 stopped this session drawing a cursor of its own, because the parent draws one
;; over our surface.  That left the client's cursor image with nowhere to appear: a
;; terminal's I-beam over its text and its resize arrow on its frame are the client
;; saying what the pointer *means* there, and a session that shows one arrow
;; everywhere throws that away (D41).
;;
;; So the division is by picture, not by session: this compositor draws the client's
;; image, and the parent is told to draw nothing while it is being drawn.  The way to
;; say "nothing" to another compositor as its client is wl_pointer.set_cursor with a
;; fully transparent image, and to give the parent its own cursor back, set_cursor
;; with no surface at all.  When there is no client image (over the bare output, or
;; over a window whose client sets none) this session stays out of it and the parent's
;; cursor is what a person sees.

(defun ensure-blank-cursor-surface (backend)
  "A 1x1 fully transparent cursor surface, made once."
  (or (nested-blank-cursor-surface backend)
      (let* ((surface (wc:wl-compositor.create-surface (nested-parent-compositor backend)))
             (pool (wc:make-client-pool (nested-shm backend) 4))
             ;; A fresh pool is a fresh memfd: the pixel is already #x00000000, which
             ;; is premultiplied transparent.  Nothing to write.
             (buffer (wc:allocate-client-buffer pool :offset 0 :width 1 :height 1
                                                :stride 4 :format 0)))
        (setf (nested-blank-cursor-pool backend) pool
              (nested-blank-cursor-buffer backend) buffer
              (nested-blank-cursor-surface backend) surface))))

(defun sync-parent-cursor (backend)
  "Tell the parent to draw nothing while we draw the client's pointer image.

Called once per dispatched cycle, after the inner frame has decided what the scene's
cursor is.  Three cases, and the middle one is the point: a client image is being drawn
-- hide the parent's; no client image -- give the parent the pointer back; nothing
changed --- say nothing, because a set_cursor per cycle would be a request per frame for
a picture nobody is looking at."
  (let ((pointer (nested-pointer backend))
        (serial (nested-parent-pointer-serial backend)))
    ;; Blank for as long as this session exists, and blank again on every new enter:
    ;; "give the parent its cursor back" was the earlier design and it does not work,
    ;; because set_cursor with no surface means *hide* to a compositor, not "use your
    ;; default" -- so the pointer disappeared whenever this session had nothing of its
    ;; own to draw (the fifth manual test's vanishing arrow, D41 revised).
    (when (and pointer serial
               (not (nested-closing-p backend))
               (or (not (eq :blank (nested-parent-cursor-state backend)))
                   (not (eql serial (nested-parent-cursor-serial backend)))))
      (handler-case
          (let ((surface (ensure-blank-cursor-surface backend)))
            (when surface
              (wc:wl-surface.attach surface (nested-blank-cursor-buffer backend) 0 0)
              (wc:wl-surface.damage surface 0 0 1 1))
            ;; set_cursor first, then the commit that carries the image into effect:
            ;; the protocol applies the image at the surface's *next* commit.
            (wc:wl-pointer.set-cursor pointer serial surface 0 0)
            (when surface
              (wc:wl-surface.commit surface))
            (wc:flush (nested-display backend))
            (setf (nested-parent-cursor-state backend) :blank
                  (nested-parent-cursor-serial backend) serial))
        (wc:client-error () nil))))
  nil)

;;; ---------------------------------------------------------------------------
;;; Input from the parent
;;; ---------------------------------------------------------------------------
;;
;; Every event is translated into the same call a test or a future libinput
;; backend makes (docs/framework.md §2: a backend only reports).  The pointer's
;; coordinates are surface-local to our parent surface, which is output-local to
;; us because the parent surface starts at (0, 0) inside itself.

(defparameter +parent-pointer-buttons+
  '((#x110 . :left) (#x111 . :right) (#x112 . :middle)))

(defun handle-pointer-event (backend event arguments)
  (let ((compositor (nested-compositor backend)))
    (incf (slot-value backend 'pointer-event-count))
    (ecase event
      (:enter
       (destructuring-bind (serial surface x y) arguments
         (declare (ignore surface))
         ;; Kept: wl_pointer.set_cursor takes the serial of a recent enter, and a
         ;; nested session sets the parent's cursor (SYNC-PARENT-CURSOR).
         (setf (nested-parent-pointer-serial backend) serial)
         (cf:inject-pointer-motion compositor (round x) (round y))))
      (:leave
       ;; The parent has taken the pointer: no coordinates follow, so this is a
       ;; statement about the pointer rather than a position off the output, and it
       ;; is what ends a drag (D43, D47).
       (cf:inject-pointer-leave compositor))
      (:motion
       (destructuring-bind (time x y) arguments
         (declare (ignore time))
         (cf:inject-pointer-motion compositor (round x) (round y))))
      (:button
       (destructuring-bind (serial time button state) arguments
         (declare (ignore serial time))
         (cf:inject-pointer-button compositor
                                   (or (cdr (assoc button +parent-pointer-buttons+))
                                       button)
                                   (if (= state 1) :pressed :released))))
      (:axis
       (destructuring-bind (time axis value) arguments
         (declare (ignore time))
         (cf:inject-pointer-axis compositor axis (round value))))
      (t nil))
    nil))

(defun handle-keyboard-event (backend event arguments)
  (let ((compositor (nested-compositor backend)))
    (ecase event
      (:keymap
       (destructuring-bind (format fd size) arguments
         (declare (ignore format))
         ;; The parent's keymap belongs to the parent's layout; our clients are sent
         ;; ours (D28), so the descriptor is read for evidence and closed.  A client
         ;; that never closes a received descriptor leaks one per keyboard.
         (setf (slot-value backend 'parent-keymap-size) size)
         (when (and (integerp size) (plusp size))
           (let ((pointer (ignore-errors
                           (ffi:map-file fd size :protection ffi:+prot-read+))))
             (when pointer
               (unwind-protect
                    ;; Read a little of it: enough to prove the descriptor was
                    ;; delivered and is readable, without pretending to parse
                    ;; another compositor's keymap.
                    (ffi:mapped-octets pointer 0 (min size 64))
                 (ignore-errors (ffi:unmap-file pointer size))))))
         (ignore-errors (ffi:close-fd fd))))
      (:key
       (destructuring-bind (serial time key state) arguments
         (declare (ignore serial time))
         ;; wl_keyboard.key carries the evdev code, and the keymap names it.  A
         ;; key this compositor has no name for is not forwarded: sending the wrong
         ;; name would be worse than dropping one key.
         (let ((name (handler-case (input:key-name-for-code key) (error () nil))))
           (when name
             (incf (slot-value backend 'key-count))
             (cf:inject-key compositor name
                            (if (= state 1) :pressed :released))))))
      ((:enter :leave :modifiers :repeat-info) nil)
      (t nil))
    nil))

;;; ---------------------------------------------------------------------------
;;; Running
;;; ---------------------------------------------------------------------------

(defun nested-dispatch (backend &key (timeout 0))
  "One pass: the parent's events, then a cycle of the nested compositor.

TIMEOUT is how long to wait for a parent event.  The two reactors are separate
epoll sets in v0, so this is a poll loop rather than one merged wait; a nested
session is a debugging and test backend, and merging waits is phase-4 work."
  (unless (nested-closing-p backend)
    (handler-case
        (wc:dispatch (nested-display backend) :timeout timeout)
      (wc:client-error ()
        (setf (nested-closing-p backend) t)))
    (when (nested-pump backend)
      (funcall (nested-pump backend) 0)))
  ;; After STOP-NESTED the inner display is closed, and running a closed reactor is
  ;; an error rather than a no-op: the caller may still pump the parent.
  (unless (nested-closing-p backend)
    (srv:run-once (headless:compositor-display (nested-compositor backend))
                  :timeout 0)
    ;; After the inner frame, because the scene learns which client image to draw
    ;; during it (D41).
    (sync-parent-cursor backend))
  backend)

(defun run-nested (backend &key (timeout 0.01))
  "The nested session's main loop, until the nested compositor stops or the parent goes."
  (let ((reactor (srv:display-reactor
                  (headless:compositor-display (nested-compositor backend)))))
    (loop until (or (nested-closing-p backend) (reactor:stopped-p reactor))
          do (nested-dispatch backend :timeout timeout))
    backend))

;;; ---------------------------------------------------------------------------
;;; Stopping
;;; ---------------------------------------------------------------------------

(defun stop-nested (backend)
  "Tear the nested session down; idempotent.

Order matters: the parent-side objects are destroyed (so the parent unmaps a window
instead of noticing a dead socket), then our own buffers and pool, then the inner
display.  Every step is guarded, because a failed start may have created only some
of them."
  (unless (nested-closing-p backend)
    (setf (nested-closing-p backend) t)
    (let ((display (nested-display backend)))
      (handler-case
          (progn
            (when (nested-toplevel backend)
              (ignore-errors (wc:xdg-toplevel.destroy (nested-toplevel backend))))
            (when (nested-xdg-surface backend)
              (ignore-errors (wc:xdg-surface.destroy (nested-xdg-surface backend))))
            (when (nested-surface backend)
              (ignore-errors (wc:wl-surface.destroy (nested-surface backend))))
            (wc:flush display))
        (wc:client-error () nil))
      (dolist (slot (nested-buffers backend))
        (ignore-errors (wc:destroy-client-buffer (buffer-slot-buffer slot))))
      (when (nested-pool backend)
        (ignore-errors (wc:destroy-client-pool (nested-pool backend))))
      (when (nested-blank-cursor-buffer backend)
        (ignore-errors (wc:destroy-client-buffer (nested-blank-cursor-buffer backend))))
      (when (nested-blank-cursor-pool backend)
        (ignore-errors (wc:destroy-client-pool (nested-blank-cursor-pool backend))))
      (ignore-errors (wc:disconnect display)))
    (let ((compositor (nested-compositor backend)))
      (headless:stop-compositor compositor)
      (ignore-errors (srv:close-display (headless:compositor-display compositor)))))
  backend)
