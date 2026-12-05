;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; fractional-scale version 1 on the server side: wp_fractional_scale_manager_v1
;;;; and wp_fractional_scale_v1.
;;;;
;;;; A client asking for this protocol says it can draw at a fractional scale.  The
;;;; compositor answers each surface with a preferred scale in 120ths (240 is 2x,
;;;; 180 is 1.5x) and the client submits a buffer at that scale, using a viewport
;;;; destination to make its surface size the layout size.  There are no requests
;;;; after creation: the object exists only to receive preferred_scale.
;;;;
;;;; The value is a compositor question -- it depends on the output the surface is
;;;; on -- so SURFACE-PREFERRED-SCALE is the hook, with 120 as the transport-only
;;;; answer.  NOTIFY-FRACTIONAL-SCALE-CHANGED is what a compositor calls after a
;;;; scale change; the framework calls it when its output scale changes.

(in-package #:wayland.server)

(defconstant +fractional-scale-version+ 1
  "The only wp_fractional_scale_manager_v1 version there has been.")

;;; ---------------------------------------------------------------------------
;;; The hook a compositor answers
;;; ---------------------------------------------------------------------------

(defgeneric surface-preferred-scale (surface)
  (:documentation
   "SURFACE's preferred scale in 120ths: 120 is 1.0, 180 is 1.5, 240 is 2.0.

A client that bound fractional-scale draws its buffer at this scale and uses a
viewport destination of the surface's layout size.  The default is 120, the
identity that a transport-only server can honestly offer.  Returns a positive
integer.")
  (:method (surface)
    (declare (ignore surface))
    120))

;;; ---------------------------------------------------------------------------
;;; The global
;;; ---------------------------------------------------------------------------

(defun add-fractional-scale-manager-global (display
                                            &key (version +fractional-scale-version+))
  "Register wp_fractional_scale_manager_v1 on DISPLAY and return the GLOBAL."
  (add-global display
              :interface "wp_fractional_scale_manager_v1"
              :version version
              :resource-class 'wp-fractional-scale-manager-v1))

;;; ---------------------------------------------------------------------------
;;; The manager
;;; ---------------------------------------------------------------------------

(defmethod wp-fractional-scale-manager-v1.destroy
    ((manager wp-fractional-scale-manager-v1))
  "Destroy MANAGER; the objects it made stay alive, as the spec says."
  (dolist (object (wp-fractional-scale-manager-v1-objects manager))
    (when (eq (wp-fractional-scale-v1-manager object) manager)
      (setf (wp-fractional-scale-v1-manager object) nil)))
  (setf (wp-fractional-scale-manager-v1-objects manager) nil)
  (destroy-resource manager))

(defmethod wp-fractional-scale-manager-v1.get-fractional-scale
    ((manager wp-fractional-scale-manager-v1) surface)
  "Create a fractional-scale object for SURFACE and send its preferred scale.

SURFACE must be a wl_surface from MANAGER's connection and must not already have
a live fractional-scale object, which the protocol calls fractional_scale_exists.
The object inherits the manager's version.  The first preferred_scale is sent
before this method returns, so a client does not need a commit to learn it.
Returns the new object."
  (let ((client (resource-client manager)))
    (unless (and (typep surface 'surface)
                 (eq client (resource-client surface)))
      (protocol-error client (resource-id manager) +error-invalid-object+
                      "get_fractional_scale needs a wl_surface from this connection"))
    (let ((existing (surface-fractional-scale surface)))
      (when (and existing (not (resource-destroyed-p existing)))
        (protocol-error client (resource-id manager)
                        +wp-fractional-scale-manager-v1-error-fractional-scale-exists+
                        "wl_surface ~D already has fractional-scale object ~D"
                        (resource-id surface) (resource-id existing))))
    (let ((object (allocate-resource
                   client
                   (resolve-interface "wp_fractional_scale_v1")
                   :version (resource-version manager)
                   :class 'wp-fractional-scale-v1
                   :destroy-function #'destroy-fractional-scale)))
      (setf (wp-fractional-scale-v1-manager object) manager
            (wp-fractional-scale-v1-surface object) surface
            (surface-fractional-scale surface) object)
      (setf (wp-fractional-scale-manager-v1-objects manager)
            (append (wp-fractional-scale-manager-v1-objects manager)
                    (list object)))
      (log-message :debug "client ~D: fractional scale ~D for wl_surface ~D"
                   (client-id client) (resource-id object) (resource-id surface))
      (wp-fractional-scale-v1.preferred-scale object
                                              (surface-preferred-scale surface))
      object)))

;;; ---------------------------------------------------------------------------
;;; Changing the answer
;;; ---------------------------------------------------------------------------

(defun notify-fractional-scale-changed (surface)
  "Send SURFACE's current preferred scale to its fractional-scale object, if any.

Called by a compositor after a scale change.  A surface with no object sends
nothing, and one whose object has been destroyed sends nothing either.  Returns
SURFACE when an event was queued and NIL otherwise."
  (let ((object (surface-fractional-scale surface)))
    (when (and object (not (resource-destroyed-p object)))
      (wp-fractional-scale-v1.preferred-scale object
                                              (surface-preferred-scale surface))
      surface)))

;;; ---------------------------------------------------------------------------
;;; Destruction
;;; ---------------------------------------------------------------------------

(defmethod wp-fractional-scale-v1.destroy ((object wp-fractional-scale-v1))
  "Destroy OBJECT; preferred_scale events stop, as the spec says."
  (destroy-resource object))

(defun destroy-fractional-scale (object)
  "OBJECT's id is gone: unlink it from its surface and manager.  Returns NIL."
  (let ((surface (wp-fractional-scale-v1-surface object)))
    (when (and surface (eq object (surface-fractional-scale surface)))
      (setf (surface-fractional-scale surface) nil))
    (setf (wp-fractional-scale-v1-surface object) nil))
  (let ((manager (wp-fractional-scale-v1-manager object)))
    (when manager
      (setf (wp-fractional-scale-manager-v1-objects manager)
            (remove object (wp-fractional-scale-manager-v1-objects manager)
                    :test #'eq))
      (setf (wp-fractional-scale-v1-manager object) nil)))
  nil)

(defun forget-surface-fractional-scale (surface)
  "The surface died: its fractional-scale object becomes inert, not destroyed.

The client still owns the object's id and may destroy it later.  Called from the
surface teardown hook.  Returns NIL."
  (let ((object (surface-fractional-scale surface)))
    (when object
      (setf (surface-fractional-scale surface) nil
            (wp-fractional-scale-v1-surface object) nil)))
  nil)
