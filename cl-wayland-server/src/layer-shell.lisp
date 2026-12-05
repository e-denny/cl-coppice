;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; wlr-layer-shell version 4 on the server side: zwlr_layer_shell_v1 and
;;;; zwlr_layer_surface_v1.
;;;;
;;;; The protocol gives a wl_surface a role outside the window model: a panel, a
;;;; wallpaper, a notification.  A layer surface is anchored to the edges of an
;;;; output instead of being placed by a window manager, it may reserve an
;;;; exclusive zone so that other surfaces avoid it, and it says whether it wants
;;;; the keyboard.  This file is the state machine: what the requests mean, what a
;;;; commit applies, and the configure/ack handshake.  Where the surface actually
;;;; goes, and what size a zero dimension becomes, is a compositor question and
;;;; lives behind LAYER-SURFACE-COMMITTED and CONFIGURE-LAYER-SURFACE.
;;;;
;;;; State is double-buffered by the protocol itself.  Unlike xdg-shell, where
;;;; set_title and set_max_size are immediate, every layer surface request here
;;;; writes a pending state that the next wl_surface.commit makes current.  That
;;;; is why there are two LAYER-SURFACE-STATE structs on the object.
;;;;
;;;; The handshake is the same one xdg_surface uses, and it is the whole reason a
;;;; bufferless commit exists: get_layer_surface, an initial commit with nothing
;;;; attached, a configure with a size, an ack, and only then a buffer.

(in-package #:wayland.server)

(defconstant +layer-shell-version+ 4
  "The newest zwlr_layer_shell_v1 version implemented.

Version 2 added set_layer, version 3 destroy on the manager and version 4 added
on_demand keyboard interactivity.  Version 5's set_exclusive_edge is a disambiguation
for corner-anchored exclusive zones, which this implementation does not need yet, so
advertising 4 keeps the promise smaller than the protocol allows.")

;;; ---------------------------------------------------------------------------
;;; The state a commit applies
;;; ---------------------------------------------------------------------------

(defstruct (layer-surface-state (:constructor make-layer-surface-state))
  "One buffered copy of a layer surface's protocol state.

The object holds two: STATE is what a client's commit has made current, PENDING is
what its requests have asked for.  Every slot is plain data, so copying the pending
state to the current one is COPY-LAYER-SURFACE-STATE."
  ;; :BACKGROUND, :BOTTOM, :TOP or :OVERLAY, bottom-most first.
  (layer :top)
  ;; The size the client asked for, in surface-local coordinates.  Zero means the
  ;; compositor assigns that dimension.
  (width 0)
  (height 0)
  ;; The zwlr_layer_surface_v1.anchor bitfield: top, bottom, left and right.
  (anchor 0)
  ;; How much of the output this surface reserves for itself along its exclusive
  ;; edge; -1 means "do not move me", 0 means "move me out of the way".
  (exclusive-zone 0)
  (margin-top 0)
  (margin-right 0)
  (margin-bottom 0)
  (margin-left 0)
  ;; :NONE, :EXCLUSIVE or :ON-DEMAND.
  (keyboard-interactivity :none))

(defun layer-keyword (value)
  "VALUE, a zwlr_layer_shell_v1.layer wire value, as a keyword or NIL.

NIL is a value the enum does not define, which GET-LAYER-SURFACE and SET-LAYER
report as invalid_layer."
  (case value
    (0 :background)
    (1 :bottom)
    (2 :top)
    (3 :overlay)
    (t nil)))

(defun keyboard-interactivity-keyword (value version)
  "VALUE, a keyboard_interactivity wire value, as a keyword or NIL.

VERSION is the layer surface's version: on_demand is version 4, so a version-3
client that sends 2 is refused rather than silently given a rule it cannot know."
  (case value
    (0 :none)
    (1 :exclusive)
    (2 (and (>= version 4) :on-demand))
    (t nil)))

;;; ---------------------------------------------------------------------------
;;; Reading the committed state
;;; ---------------------------------------------------------------------------

(defun layer-surface-layer (layer-surface)
  "The layer LAYER-SURFACE is on: :BACKGROUND, :BOTTOM, :TOP or :OVERLAY."
  (layer-surface-state-layer (zwlr-layer-surface-v1-state layer-surface)))

(defun layer-surface-anchor (layer-surface)
  "LAYER-SURFACE's committed anchor bitfield."
  (layer-surface-state-anchor (zwlr-layer-surface-v1-state layer-surface)))

(defun layer-surface-size (layer-surface)
  "LAYER-SURFACE's requested size, as two values, WIDTH and HEIGHT.

Zero in a value means the compositor assigns that dimension; it is the client's
request, not the size it was configured with."
  (let ((state (zwlr-layer-surface-v1-state layer-surface)))
    (values (layer-surface-state-width state)
            (layer-surface-state-height state))))

(defun layer-surface-exclusive-zone (layer-surface)
  "LAYER-SURFACE's committed exclusive zone: positive, zero, or -1."
  (layer-surface-state-exclusive-zone (zwlr-layer-surface-v1-state layer-surface)))

(defun layer-surface-margins (layer-surface)
  "LAYER-SURFACE's committed margins, as four values: top, right, bottom, left."
  (let ((state (zwlr-layer-surface-v1-state layer-surface)))
    (values (layer-surface-state-margin-top state)
            (layer-surface-state-margin-right state)
            (layer-surface-state-margin-bottom state)
            (layer-surface-state-margin-left state))))

(defun layer-surface-keyboard-interactivity (layer-surface)
  "LAYER-SURFACE's committed keyboard interactivity: :NONE, :EXCLUSIVE or :ON-DEMAND."
  (layer-surface-state-keyboard-interactivity
   (zwlr-layer-surface-v1-state layer-surface)))

(defun layer-surface-output (layer-surface)
  "The wl_output LAYER-SURFACE named, or NIL when the compositor chooses one."
  (zwlr-layer-surface-v1-output layer-surface))

;;; ---------------------------------------------------------------------------
;;; The global
;;; ---------------------------------------------------------------------------

(defun add-layer-shell-global (display &key (version +layer-shell-version+))
  "Register zwlr_layer_shell_v1 on DISPLAY and return the GLOBAL.

VERSION is the version advertised and defaults to +LAYER-SHELL-VERSION+.  Every
client that binds the global may create layer surfaces; privilege separation, when a
compositor adds one, belongs at the bind rather than in the protocol."
  (add-global display
              :interface "zwlr_layer_shell_v1"
              :version version
              :resource-class 'zwlr-layer-shell-v1
              :bind (lambda (resource) resource)))

;;; ---------------------------------------------------------------------------
;;; The manager
;;; ---------------------------------------------------------------------------

(defmethod zwlr-layer-shell-v1.destroy ((manager zwlr-layer-shell-v1))
  "Destroy MANAGER; the layer surfaces it made are unaffected, as the spec says."
  (destroy-resource manager))

(defmethod zwlr-layer-shell-v1.get-layer-surface
    ((manager zwlr-layer-shell-v1) surface output layer namespace)
  "Give SURFACE the layer surface role and return the new object.

SURFACE must be a wl_surface from MANAGER's connection that has neither a role nor a
committed state, and LAYER must be one of the four layer values.  OUTPUT is the
wl_output the client wants the surface on, or NIL to let the compositor choose.  The
handshake starts with the client's next bufferless commit."
  (let ((client (resource-client manager)))
    (unless (and (typep surface 'surface)
                 (eq client (resource-client surface)))
      (protocol-error client (resource-id manager) +error-invalid-object+
                      "get_layer_surface needs a wl_surface from this connection"))
    (when (surface-shell-surface surface)
      (protocol-error client (resource-id manager)
                      +zwlr-layer-shell-v1-error-role+
                      "wl_surface ~D already has a role" (resource-id surface)))
    (when (or (surface-committed-p surface) (surface-current-buffer surface))
      (protocol-error client (resource-id manager)
                      +zwlr-layer-shell-v1-error-already-constructed+
                      "wl_surface ~D has already been committed"
                      (resource-id surface)))
    (unless (layer-keyword layer)
      (protocol-error client (resource-id manager)
                      +zwlr-layer-shell-v1-error-invalid-layer+
                      "~D is not a layer; 0 is background, 3 is overlay" layer))
    (when output
      (unless (and (typep output 'output)
                   (eq client (resource-client output)))
        (protocol-error client (resource-id manager) +error-invalid-object+
                        "the output must be a wl_output from this connection")))
    (let ((layer-surface (allocate-resource
                          client
                          (resolve-interface "zwlr_layer_surface_v1")
                          :version (resource-version manager)
                          :class 'zwlr-layer-surface-v1
                          :destroy-function #'destroy-layer-surface)))
      (setf (zwlr-layer-surface-v1-manager layer-surface) manager
            (zwlr-layer-surface-v1-surface layer-surface) surface
            (zwlr-layer-surface-v1-output layer-surface) output
            (zwlr-layer-surface-v1-namespace layer-surface) (or namespace "")
            (zwlr-layer-surface-v1-state layer-surface) (make-layer-surface-state)
            (zwlr-layer-surface-v1-pending layer-surface) (make-layer-surface-state)
            (surface-shell-surface surface) layer-surface)
      (setf (layer-surface-state-layer
             (zwlr-layer-surface-v1-pending layer-surface))
            (layer-keyword layer))
      (setf (zwlr-layer-shell-v1-surfaces manager)
            (append (zwlr-layer-shell-v1-surfaces manager) (list layer-surface)))
      (log-message :debug "client ~D: layer surface ~D for wl_surface ~D (~A ~S)"
                   (client-id client) (resource-id layer-surface)
                   (resource-id surface) (layer-keyword layer) namespace)
      layer-surface)))

;;; ---------------------------------------------------------------------------
;;; Committing: the role's hooks
;;; ---------------------------------------------------------------------------

(defun layer-surface-dimension-anchored-p (anchor horizontal-p)
  "Whether ANCHOR names both opposite edges on the axis HORIZONTAL-P chooses.

A zero size asks the compositor to assign that dimension, and the protocol says the
client must then anchor both edges of it, because otherwise there are no two edges to
span between."
  (if horizontal-p
      (and (logtest anchor +zwlr-layer-surface-v1-anchor-left+)
           (logtest anchor +zwlr-layer-surface-v1-anchor-right+))
      (and (logtest anchor +zwlr-layer-surface-v1-anchor-top+)
           (logtest anchor +zwlr-layer-surface-v1-anchor-bottom+))))

(defmethod surface-shell-check-commit ((shell zwlr-layer-surface-v1) surface)
  "Refuse a commit the layer surface protocol does not allow.

Two rules.  A buffer before the first configure has been acknowledged is invalid:
the handshake is what gives the client a size.  And a zero dimension is only legal
when that axis is anchored to both edges, because zero is a request for the
compositor to assign the dimension between them."
  (unless (and (zwlr-layer-surface-v1-live-p shell)
               (not (zwlr-layer-surface-v1-closed-p shell)))
    (return-from surface-shell-check-commit nil))
  (let ((pending (zwlr-layer-surface-v1-pending shell))
        (client (resource-client shell)))
    (when (and (surface-pending-attach-p surface)
               (surface-pending-buffer surface)
               (not (zwlr-layer-surface-v1-acknowledged-p shell)))
      (protocol-error client (resource-id shell)
                      +zwlr-layer-surface-v1-error-invalid-surface-state+
                      "a buffer was attached before the first configure was \
acknowledged"))
    (let ((anchor (layer-surface-state-anchor pending)))
      (when (and (zerop (layer-surface-state-width pending))
                 (not (layer-surface-dimension-anchored-p anchor t)))
        (protocol-error client (resource-id shell)
                        +zwlr-layer-surface-v1-error-invalid-size+
                        "a zero width asks for the anchored span, but this surface \
is not anchored to both the left and right edges"))
      (when (and (zerop (layer-surface-state-height pending))
                 (not (layer-surface-dimension-anchored-p anchor nil)))
        (protocol-error client (resource-id shell)
                        +zwlr-layer-surface-v1-error-invalid-size+
                        "a zero height asks for the anchored span, but this surface \
is not anchored to both the top and bottom edges"))))
  nil)

(defmethod surface-shell-committed ((shell zwlr-layer-surface-v1) surface damage)
  "Apply SHELL's pending state, follow SURFACE's mapping, and tell the compositor.

The pending state becomes current first, because everything after this point -- the
compositor's placement, the configure it may send -- reads the committed state.  The
mapping flag follows the wl_surface's buffer, and a bufferless commit is the normal
first state rather than an unmapping.  The compositor is told through
LAYER-SURFACE-COMMITTED; its default method answers the initial configure, and a
compositor with a placement policy overrides it."
  (declare (ignore damage))
  (unless (and (zwlr-layer-surface-v1-live-p shell)
               (not (zwlr-layer-surface-v1-closed-p shell)))
    (return-from surface-shell-committed nil))
  (setf (zwlr-layer-surface-v1-state shell)
        (copy-layer-surface-state (zwlr-layer-surface-v1-pending shell)))
  (let ((mapped (and (surface-mapped-p surface) t)))
    (unless (eq mapped (zwlr-layer-surface-v1-mapped-p shell))
      (setf (zwlr-layer-surface-v1-mapped-p shell) mapped)
      (log-message :debug "client ~D: layer surface ~D ~:[unmapped~;mapped~] (~A ~S)"
                   (client-id (resource-client shell)) (resource-id shell)
                   mapped (layer-surface-layer shell)
                   (zwlr-layer-surface-v1-namespace shell))))
  (layer-surface-committed surface shell)
  nil)

(defmethod surface-shell-lost ((shell zwlr-layer-surface-v1) surface)
  "The wl_surface died under this role: stop pointing at it, keep the id honest."
  (declare (ignore surface))
  (setf (zwlr-layer-surface-v1-live-p shell) nil
        (zwlr-layer-surface-v1-surface shell) nil
        (zwlr-layer-surface-v1-mapped-p shell) nil
        (zwlr-layer-surface-v1-pending-serials shell) nil)
  nil)

;;; ---------------------------------------------------------------------------
;;; The hook a compositor answers
;;; ---------------------------------------------------------------------------

(defgeneric layer-surface-committed (surface layer-surface)
  (:documentation
   "LAYER-SURFACE's pending state has been applied by SURFACE's commit.

SURFACE is the wl_surface and LAYER-SURFACE the role object.  A compositor answers
with CONFIGURE-LAYER-SURFACE once it has decided a size -- the size is the only thing
the client needs from it -- and moves the surface's scene node if it has one.  The
default method echoes the client's requested size, with zero meaning 'you decide',
which is all a transport-only server can answer; it sends nothing once the size is
unchanged, so a buffer commit costs no configure.")
  (:method (surface layer-surface)
    (declare (ignore surface))
    (multiple-value-bind (width height) (layer-surface-size layer-surface)
      (configure-layer-surface layer-surface width height))))

(defgeneric layer-surface-closed (surface layer-surface)
  (:documentation
   "LAYER-SURFACE has been closed by the compositor and will not be shown again.

SURFACE is its wl_surface, or NIL when that has gone already.  The closed event has
been queued; a compositor that drew the surface removes its scene node here.  The
default does nothing.")
  (:method (surface layer-surface)
    (declare (ignore surface layer-surface))
    nil))

;;; ---------------------------------------------------------------------------
;;; Configuring, acknowledging, closing
;;; ---------------------------------------------------------------------------

(defun configure-layer-surface (layer-surface width height &key force)
  "Send LAYER-SURFACE a configure for WIDTH x HEIGHT and return its serial.

WIDTH and HEIGHT are the size the compositor decided, in surface-local coordinates;
zero means the client chooses that dimension.  The serial is recorded before the
event leaves, because the client's ack_configure consumes it and that record is what
makes a stale ack detectable.

Nothing is sent when the size is the one last configured and FORCE is NIL: a
compositor arranges every layer surface after any of them commits, and a configure
that changes nothing would make every client allocate a buffer for no reason.  Returns
NIL when the surface is gone, closed, or already configured at that size."
  (unless (and (zwlr-layer-surface-v1-live-p layer-surface)
               (not (zwlr-layer-surface-v1-closed-p layer-surface))
               (not (resource-destroyed-p layer-surface)))
    (return-from configure-layer-surface nil))
  (unless (or force
              (not (zwlr-layer-surface-v1-configured-p layer-surface))
              (/= width (zwlr-layer-surface-v1-configure-width layer-surface))
              (/= height (zwlr-layer-surface-v1-configure-height layer-surface)))
    (return-from configure-layer-surface nil))
  (let ((serial (display-next-serial (resource-display layer-surface))))
    (zwlr-layer-surface-v1.configure layer-surface serial width height)
    (setf (zwlr-layer-surface-v1-configure-serial layer-surface) serial
          (zwlr-layer-surface-v1-configured-p layer-surface) t
          (zwlr-layer-surface-v1-configure-width layer-surface) width
          (zwlr-layer-surface-v1-configure-height layer-surface) height
          (zwlr-layer-surface-v1-configure-count layer-surface)
          (1+ (zwlr-layer-surface-v1-configure-count layer-surface))
          (zwlr-layer-surface-v1-pending-serials layer-surface)
          (cons serial (zwlr-layer-surface-v1-pending-serials layer-surface)))
    (log-message :debug "client ~D: layer surface ~D configured ~Dx~D (serial ~D)"
                 (client-id (resource-client layer-surface))
                 (resource-id layer-surface) width height serial)
    serial))

(defun close-layer-surface (layer-surface)
  "Tell LAYER-SURFACE's client that it will not be shown again.

The closed event is sent at most once; the object stays addressable so the client can
destroy it, and every further state change is ignored.  Returns true when the event
was sent and NIL when there was nothing left to close."
  (unless (or (zwlr-layer-surface-v1-closed-p layer-surface)
              (not (zwlr-layer-surface-v1-live-p layer-surface))
              (resource-destroyed-p layer-surface))
    (setf (zwlr-layer-surface-v1-closed-p layer-surface) t)
    (zwlr-layer-surface-v1.closed layer-surface)
    (layer-surface-closed (zwlr-layer-surface-v1-surface layer-surface) layer-surface)
    (log-message :debug "client ~D: layer surface ~D closed"
                 (client-id (resource-client layer-surface))
                 (resource-id layer-surface))
    t))

;;; ---------------------------------------------------------------------------
;;; The layer surface
;;; ---------------------------------------------------------------------------

(defun layer-surface-open-p (layer-surface)
  "Whether LAYER-SURFACE may still be changed: live, and not closed.

A request on a closed or surface-less layer surface is ignored rather than refused,
which is what the protocol asks for: the client has already been told the surface is
gone and may destroy it at its leisure."
  (and (zwlr-layer-surface-v1-live-p layer-surface)
       (not (zwlr-layer-surface-v1-closed-p layer-surface))
       (not (resource-destroyed-p layer-surface))))

(defmethod zwlr-layer-surface-v1.set-size ((layer-surface zwlr-layer-surface-v1)
                                           width height)
  "Ask for WIDTH x HEIGHT in the next commit; zero means the compositor assigns it."
  (when (layer-surface-open-p layer-surface)
    (let ((pending (zwlr-layer-surface-v1-pending layer-surface)))
      (setf (layer-surface-state-width pending) width
            (layer-surface-state-height pending) height)))
  nil)

(defmethod zwlr-layer-surface-v1.set-anchor ((layer-surface zwlr-layer-surface-v1)
                                             anchor)
  "Ask for ANCHOR in the next commit, and refuse a bitfield with unknown bits."
  (unless (layer-surface-open-p layer-surface)
    (return-from zwlr-layer-surface-v1.set-anchor nil))
  (when (logtest anchor (lognot #x0F))
    (protocol-error (resource-client layer-surface) (resource-id layer-surface)
                    +zwlr-layer-surface-v1-error-invalid-anchor+
                    "~D is not an anchor bitfield; top is 1, bottom 2, left 4, \
right 8" anchor))
  (setf (layer-surface-state-anchor (zwlr-layer-surface-v1-pending layer-surface))
        anchor)
  nil)

(defmethod zwlr-layer-surface-v1.set-exclusive-zone ((layer-surface zwlr-layer-surface-v1)
                                                     zone)
  "Ask for ZONE in the next commit: a reserved distance, 0, or -1 to ignore others.

A positive zone is only meaningful on one edge (or one edge and both perpendicular
ones); a compositor that cannot deduce the edge treats it as zero, as the protocol
says.  The request itself is never invalid."
  (when (layer-surface-open-p layer-surface)
    (setf (layer-surface-state-exclusive-zone
           (zwlr-layer-surface-v1-pending layer-surface))
          zone))
  nil)

(defmethod zwlr-layer-surface-v1.set-margin ((layer-surface zwlr-layer-surface-v1)
                                             top right bottom left)
  "Ask for the four edge margins in the next commit."
  (when (layer-surface-open-p layer-surface)
    (let ((pending (zwlr-layer-surface-v1-pending layer-surface)))
      (setf (layer-surface-state-margin-top pending) top
            (layer-surface-state-margin-right pending) right
            (layer-surface-state-margin-bottom pending) bottom
            (layer-surface-state-margin-left pending) left)))
  nil)

(defmethod zwlr-layer-surface-v1.set-keyboard-interactivity
    ((layer-surface zwlr-layer-surface-v1) interactivity)
  "Ask for INTERACTIVITY in the next commit: none, exclusive or on-demand."
  (unless (layer-surface-open-p layer-surface)
    (return-from zwlr-layer-surface-v1.set-keyboard-interactivity nil))
  (let ((keyword (keyboard-interactivity-keyword
                  interactivity (resource-version layer-surface))))
    (unless keyword
      (protocol-error (resource-client layer-surface) (resource-id layer-surface)
                      +zwlr-layer-surface-v1-error-invalid-keyboard-interactivity+
                      "~D is not a keyboard interactivity; 0 is none, 1 is \
exclusive, 2 is on-demand (version 4)"
                      interactivity))
    (setf (layer-surface-state-keyboard-interactivity
           (zwlr-layer-surface-v1-pending layer-surface))
          keyword))
  nil)

(defmethod zwlr-layer-surface-v1.set-layer ((layer-surface zwlr-layer-surface-v1)
                                            layer)
  "Ask to move LAYER-SURFACE to LAYER in the next commit."
  (unless (layer-surface-open-p layer-surface)
    (return-from zwlr-layer-surface-v1.set-layer nil))
  (let ((keyword (layer-keyword layer)))
    (unless keyword
      (protocol-error (resource-client layer-surface) (resource-id layer-surface)
                      +zwlr-layer-shell-v1-error-invalid-layer+
                      "~D is not a layer; 0 is background, 3 is overlay" layer))
    (setf (layer-surface-state-layer (zwlr-layer-surface-v1-pending layer-surface))
          keyword))
  nil)

(defmethod zwlr-layer-surface-v1.get-popup ((layer-surface zwlr-layer-surface-v1)
                                            popup)
  "Make LAYER-SURFACE the parent of POPUP and return LAYER-SURFACE.

POPUP is an xdg_popup its client created with a null xdg_surface parent, and it must
not have been committed yet: this request supplies the parent its initial configure
was waiting for.  The layer surface's geometry is the space the popup is placed in.
Returns LAYER-SURFACE when the popup was adopted."
  (let ((client (resource-client layer-surface)))
    (unless (layer-surface-open-p layer-surface)
      (return-from zwlr-layer-surface-v1.get-popup nil))
    (unless (and (typep popup 'xdg-popup)
                 (eq client (resource-client popup)))
      (protocol-error client (resource-id layer-surface) +error-invalid-object+
                      "get_popup needs an xdg_popup from this connection"))
    (when (xdg-popup-parent popup)
      (protocol-error client (resource-id layer-surface)
                      +zwlr-layer-surface-v1-error-invalid-surface-state+
                      "popup ~D already has an xdg_surface parent"
                      (resource-id popup)))
    (when (xdg-popup-layer-parent popup)
      (protocol-error client (resource-id layer-surface)
                      +zwlr-layer-surface-v1-error-invalid-surface-state+
                      "popup ~D already has a layer surface parent"
                      (resource-id popup)))
    (let ((shell (xdg-popup-shell-surface popup)))
      (when (and shell (xdg-surface-configured-p shell))
        (protocol-error client (resource-id layer-surface)
                        +zwlr-layer-surface-v1-error-invalid-surface-state+
                        "popup ~D was committed before it had a parent"
                        (resource-id popup))))
    (setf (xdg-popup-layer-parent popup) layer-surface)
    (log-message :debug "client ~D: popup ~D adopted by layer surface ~D"
                 (client-id client) (resource-id popup)
                 (resource-id layer-surface))
    layer-surface))

(defmethod zwlr-layer-surface-v1.ack-configure ((layer-surface zwlr-layer-surface-v1)
                                                serial)
  "Consume SERIAL and every configure sent before it.

A serial never sent, or already consumed, is invalid_surface_state.  Acknowledging
the older serials too is what the spec asks for, and what stops a client from
answering the oldest configure in a burst while pretending to have applied the
newest.  Returns NIL."
  (unless (layer-surface-open-p layer-surface)
    (return-from zwlr-layer-surface-v1.ack-configure nil))
  (let* ((client (resource-client layer-surface))
         (pending (zwlr-layer-surface-v1-pending-serials layer-surface))
         (tail (member serial pending)))
    (unless tail
      (protocol-error client (resource-id layer-surface)
                      +zwlr-layer-surface-v1-error-invalid-surface-state+
                      "serial ~D was never sent by this layer surface, or was \
already acknowledged (pending: ~S)"
                      serial pending))
    (setf (zwlr-layer-surface-v1-pending-serials layer-surface) (ldiff pending tail)
          (zwlr-layer-surface-v1-last-acked-serial layer-surface) serial
          (zwlr-layer-surface-v1-acknowledged-p layer-surface) t
          (zwlr-layer-surface-v1-ack-count layer-surface)
          (1+ (zwlr-layer-surface-v1-ack-count layer-surface)))
    (log-message :debug "client ~D: ack_configure ~D on layer surface ~D"
                 (client-id client) serial (resource-id layer-surface))
    nil))

(defmethod zwlr-layer-surface-v1.destroy ((layer-surface zwlr-layer-surface-v1))
  "Destroy LAYER-SURFACE; the wl_surface stays alive and loses its role."
  (destroy-resource layer-surface))

(defun destroy-layer-surface (layer-surface)
  "LAYER-SURFACE's id is gone: unlink it from its wl_surface and manager.

The wl_surface returns to the state it had before get_layer_surface: no role, no
buffer-driven mapping, and ready for another role after a fresh commit.  Returns NIL."
  (let ((surface (zwlr-layer-surface-v1-surface layer-surface)))
    (when (and surface
               (not (resource-destroyed-p surface))
               (eq (surface-shell-surface surface) layer-surface))
      (setf (surface-shell-surface surface) nil
            (surface-mapped-p surface) nil)))
  (let ((manager (zwlr-layer-surface-v1-manager layer-surface)))
    (when manager
      (setf (zwlr-layer-shell-v1-surfaces manager)
            (remove layer-surface (zwlr-layer-shell-v1-surfaces manager)
                    :test #'eq))))
  (setf (zwlr-layer-surface-v1-live-p layer-surface) nil
        (zwlr-layer-surface-v1-surface layer-surface) nil
        (zwlr-layer-surface-v1-state layer-surface) nil
        (zwlr-layer-surface-v1-pending layer-surface) nil
        (zwlr-layer-surface-v1-pending-serials layer-surface) nil)
  nil)
