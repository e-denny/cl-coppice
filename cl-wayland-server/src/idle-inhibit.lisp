;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; idle-inhibit version 1 on the server side: zwp_idle_inhibit_manager_v1 and
;;;; zwp_idle_inhibitor_v1.
;;;;
;;;; The protocol is the smallest in the desktop set: a client creates an
;;;; inhibitor for a surface, and while that inhibitor exists the compositor
;;;; should not blank, dim, lock or otherwise make the output unusable for lack
;;;; of input.  There are no events, no double-buffered state and no error enum;
;;;; the whole state machine is "the object exists" and "the object does not".
;;;;
;;;; Two facts make the implementation less small than the XML looks.  An
;;;; inhibitor is not a role: any surface may have one, a surface may have
;;;; several, and a layer surface or a toplevel is no different from a bare
;;;; surface.  And an inhibitor outlives its surface: the protocol says an
;;;; inhibitor whose surface is destroyed, unmapped or occluded is simply not
;;;; honoured, so the client's object stays alive and idle until the client
;;;; destroys it, while the surface's own list forgets it.
;;;;
;;;; This file keeps the state.  Honouring it is a compositor question, and the
;;;; framework answers it with IDLE-INHIBITED-P.  The timeout, lock screen and
;;;; blanking policy do not exist yet; the protocol state is what this slice can
;;;; honestly implement, and the decision record says so.

(in-package #:wayland.server)

;;; ---------------------------------------------------------------------------
;;; The global
;;; ---------------------------------------------------------------------------

(defun add-idle-inhibit-manager-global (display &key (version 1))
  "Register zwp_idle_inhibit_manager_v1 on DISPLAY and return the GLOBAL.

VERSION is the version advertised, which the protocol has only ever had as 1.
The global is a promise that an inhibitor is honoured; a compositor that has no
idle timeout yet advertises it so the state exists before the timeout does, and
answers IDLE-INHIBITED-P when a policy needs to know.  Every client that binds it
may inhibit any surface it owns."
  (add-global display
              :interface "zwp_idle_inhibit_manager_v1"
              :version version
              :resource-class 'zwp-idle-inhibit-manager-v1))

;;; ---------------------------------------------------------------------------
;;; The manager
;;; ---------------------------------------------------------------------------

(defmethod zwp-idle-inhibit-manager-v1.destroy ((manager zwp-idle-inhibit-manager-v1))
  "Destroy MANAGER; the inhibitors it made stay alive, as the spec says.

Each inhibitor drops its pointer to the manager, because the manager's object id is
gone and nothing may write to it again.  The inhibitors remain linked from their
surfaces and keep inhibiting until their clients destroy them."
  (dolist (inhibitor (zwp-idle-inhibit-manager-v1-inhibitors manager))
    (when (eq (zwp-idle-inhibitor-v1-manager inhibitor) manager)
      (setf (zwp-idle-inhibitor-v1-manager inhibitor) nil)))
  (setf (zwp-idle-inhibit-manager-v1-inhibitors manager) nil)
  (destroy-resource manager))

(defmethod zwp-idle-inhibit-manager-v1.create-inhibitor
    ((manager zwp-idle-inhibit-manager-v1) surface)
  "Create an inhibitor for SURFACE and return it.

SURFACE must be a wl_surface from MANAGER's connection; anything else is
invalid_object on the manager, since the protocol defines no error of its own.  A
surface may have any number of inhibitors, including several from the same client,
and each one holds the surface awake on its own.  The inhibitor takes effect at
once: there is no commit or configure to wait for."
  (let ((client (resource-client manager)))
    (unless (and (typep surface 'surface)
                 (eq client (resource-client surface)))
      (protocol-error client (resource-id manager) +error-invalid-object+
                      "create_inhibitor needs a wl_surface from this connection"))
    (let ((inhibitor (allocate-resource
                      client
                      (resolve-interface "zwp_idle_inhibitor_v1")
                      :version (resource-version manager)
                      :class 'zwp-idle-inhibitor-v1
                      :destroy-function #'destroy-inhibitor)))
      (setf (zwp-idle-inhibitor-v1-manager inhibitor) manager
            (zwp-idle-inhibitor-v1-surface inhibitor) surface)
      (push inhibitor (surface-idle-inhibitors surface))
      (setf (zwp-idle-inhibit-manager-v1-inhibitors manager)
            (append (zwp-idle-inhibit-manager-v1-inhibitors manager)
                    (list inhibitor)))
      (log-message :debug "client ~D: idle inhibitor ~D for wl_surface ~D"
                   (client-id client) (resource-id inhibitor)
                   (resource-id surface))
      inhibitor)))

;;; ---------------------------------------------------------------------------
;;; The inhibitor
;;; ---------------------------------------------------------------------------

(defun destroy-inhibitor (inhibitor)
  "INHIBITOR's id is gone: unlink it from its surface and manager.

The surface may already be destroyed, in which case SURFACE-DESTROYED has taken the
inhibitor off its list and cleared the pointer; the checks here make either order
harmless.  Returns NIL."
  (let ((surface (zwp-idle-inhibitor-v1-surface inhibitor)))
    (when surface
      (setf (surface-idle-inhibitors surface)
            (remove inhibitor (surface-idle-inhibitors surface) :test #'eq))
      (setf (zwp-idle-inhibitor-v1-surface inhibitor) nil)))
  (let ((manager (zwp-idle-inhibitor-v1-manager inhibitor)))
    (when manager
      (setf (zwp-idle-inhibit-manager-v1-inhibitors manager)
            (remove inhibitor (zwp-idle-inhibit-manager-v1-inhibitors manager)
                    :test #'eq))
      (setf (zwp-idle-inhibitor-v1-manager inhibitor) nil)))
  (setf (zwp-idle-inhibitor-v1-live-p inhibitor) nil)
  nil)

(defmethod zwp-idle-inhibitor-v1.destroy ((inhibitor zwp-idle-inhibitor-v1))
  "Stop INHIBITOR from holding its surface awake."
  (destroy-resource inhibitor))

(defun forget-surface-idle-inhibitors (surface)
  "The surface died: its inhibitors stop inhibiting, but their ids stay alive.

The protocol honours an inhibitor only while its surface is visible, and a
destroyed surface is not.  Destroying the inhibitor resources here would be wrong:
the client still owns those ids and may destroy them later, which must remain a
legal request.  Called from the surface teardown hook.  Returns NIL."
  (dolist (inhibitor (surface-idle-inhibitors surface))
    (setf (zwp-idle-inhibitor-v1-surface inhibitor) nil
          (zwp-idle-inhibitor-v1-live-p inhibitor) nil))
  (setf (surface-idle-inhibitors surface) nil)
  nil)

;;; ---------------------------------------------------------------------------
;;; The answer a compositor asks for
;;; ---------------------------------------------------------------------------

(defun surface-idle-inhibited-p (surface)
  "Whether SURFACE should keep the output awake.

True when SURFACE is mapped and holds at least one live inhibitor.  Mapping is part
of the answer because the protocol says an inhibitor on an unmapped, hidden or
occluded surface is not honoured, and being visible again makes it effective once
more; this implementation checks mapping and not occlusion, because the framework
has one output and no occluded-surface model.  A destroyed surface is unmapped, so
its inhibitors answer NIL even before the client destroys them."
  (and (surface-mapped-p surface)
       (loop for inhibitor in (surface-idle-inhibitors surface)
             thereis (zwp-idle-inhibitor-v1-live-p inhibitor))
       t))
