;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; viewporter version 1 on the server side: wp_viewporter and wp_viewport.
;;;;
;;;; A viewport disconnects a buffer's size from a surface's size.  The client
;;;; names a source rectangle and a destination size; the source is cropped out of
;;;; the buffer and scaled into the destination.  The state is double-buffered by
;;;; wl_surface.commit, like every other surface property, and the compositor's
;;;; geometry and renderer read it from the surface afterwards.
;;;;
;;;; The protocol's awkward corners are all at commit time.  A source rectangle
;;;; with a fractional width needs a destination to be an integer size for, a
;;;; source outside the buffer is out_of_buffer, and a viewport destroyed before
;;;; the commit removes the state at that commit rather than at destruction.  The
;;;; requests themselves only check the values they can see in isolation.

(in-package #:wayland.server)

(defconstant +viewporter-version+ 1
  "The only wp_viewporter version there has been.")

;;; ---------------------------------------------------------------------------
;;; The buffer size a source rectangle is checked against
;;; ---------------------------------------------------------------------------

(defgeneric buffer-pixel-size (buffer)
  (:documentation
   "BUFFER's pixel width and height, as two values.

The default answers zero, which means \"this server does not know\" and makes the
source-extent check skip.  Shared-memory buffers answer here; the framework adds a
method for dma-bufs, whose dimensions are known only to the renderer's buffer
class.")
  (:method (buffer)
    (declare (ignore buffer))
    (values 0 0)))

(defmethod buffer-pixel-size ((buffer shm-buffer))
  (values (shm-buffer-width buffer) (shm-buffer-height buffer)))

(defun surface-buffer-display-size (surface)
  "SURFACE's current buffer size after its transform, or NIL without a buffer.

This is the space the viewport's source rectangle is expressed in before the
client's buffer scale is divided out, so the source check compares like with like."
  (let ((buffer (surface-current-buffer surface)))
    (when buffer
      (multiple-value-bind (width height) (buffer-pixel-size buffer)
        (if (oddp (or (surface-buffer-transform surface) 0))
            (values height width)
            (values width height))))))

;;; ---------------------------------------------------------------------------
;;; The global
;;; ---------------------------------------------------------------------------

(defun add-viewporter-global (display &key (version +viewporter-version+))
  "Register wp_viewporter on DISPLAY and return the GLOBAL."
  (add-global display
              :interface "wp_viewporter"
              :version version
              :resource-class 'wp-viewporter))

;;; ---------------------------------------------------------------------------
;;; The manager
;;; ---------------------------------------------------------------------------

(defmethod wp-viewporter.destroy ((viewporter wp-viewporter))
  "Destroy VIEWPORTER; the viewports it made stay alive, as the spec says."
  (dolist (viewport (wp-viewporter-viewports viewporter))
    (when (eq (wp-viewport-manager viewport) viewporter)
      (setf (wp-viewport-manager viewport) nil)))
  (setf (wp-viewporter-viewports viewporter) nil)
  (destroy-resource viewporter))

(defmethod wp-viewporter.get-viewport ((viewporter wp-viewporter) surface)
  "Create a viewport for SURFACE and return it.

SURFACE must be a wl_surface from VIEWPORTER's connection and must not already
have a live viewport, which is viewport_exists.  The viewport starts with neither
source nor destination, so it changes nothing until the client sets one."
  (let ((client (resource-client viewporter)))
    (unless (and (typep surface 'surface)
                 (eq client (resource-client surface)))
      (protocol-error client (resource-id viewporter) +error-invalid-object+
                      "get_viewport needs a wl_surface from this connection"))
    (let ((existing (surface-viewport surface)))
      (when (and existing (not (resource-destroyed-p existing)))
        (protocol-error client (resource-id viewporter)
                        +wp-viewporter-error-viewport-exists+
                        "wl_surface ~D already has viewport ~D"
                        (resource-id surface) (resource-id existing))))
    (let ((viewport (allocate-resource
                     client
                     (resolve-interface "wp_viewport")
                     :version (resource-version viewporter)
                     :class 'wp-viewport
                     :destroy-function #'destroy-viewport)))
      (setf (wp-viewport-manager viewport) viewporter
            (wp-viewport-surface viewport) surface
            (surface-viewport surface) viewport)
      (setf (wp-viewporter-viewports viewporter)
            (append (wp-viewporter-viewports viewporter) (list viewport)))
      (log-message :debug "client ~D: viewport ~D for wl_surface ~D"
                   (client-id client) (resource-id viewport) (resource-id surface))
      viewport)))

;;; ---------------------------------------------------------------------------
;;; The viewport
;;; ---------------------------------------------------------------------------

(defun note-viewport-pending (surface)
  "Start a pending commit from SURFACE's committed viewport state.

The protocol's double buffer means a request changes one half of the state and
leaves the other as it was; seeding the pending copy once per commit cycle is
what makes SET-SOURCE followed by SET-DESTINATION preserve each other.  Returns
SURFACE."
  (unless (surface-viewport-pending-p surface)
    (setf (surface-viewport-pending-source surface)
          (surface-viewport-source surface)
          (surface-viewport-pending-destination surface)
          (surface-viewport-destination surface)))
  (setf (surface-viewport-pending-p surface) t
        (surface-viewport-pending-clear-p surface) nil)
  surface)

(defmethod wp-viewport.set-source ((viewport wp-viewport) x y width height)
  "Set VIEWPORT's pending source rectangle, or unset it.

X, Y, WIDTH and HEIGHT are fixed-point values.  All four -1 unsets the source.
Any other set with a negative coordinate or a non-positive size is bad_value.
The state takes effect at the surface's next commit; the source is then checked
against the buffer and against the \"integer width without a destination\" rule.
Returns NIL."
  (let ((surface (wp-viewport-surface viewport)))
    (unless (and surface (not (resource-destroyed-p surface)))
      (protocol-error (resource-client viewport) (resource-id viewport)
                      +wp-viewport-error-no-surface+
                      "this viewport's wl_surface no longer exists"))
    (note-viewport-pending surface)
    (if (and (= x -1) (= y -1) (= width -1) (= height -1))
        (setf (surface-viewport-pending-source surface) nil)
        (progn
          (when (or (minusp x) (minusp y) (not (plusp width)) (not (plusp height)))
            (protocol-error (resource-client viewport) (resource-id viewport)
                            +wp-viewport-error-bad-value+
                            "source (~A, ~A, ~A, ~A) is not a positive rectangle"
                            x y width height))
          (setf (surface-viewport-pending-source surface)
                (list x y width height))))
    nil))

(defmethod wp-viewport.set-destination ((viewport wp-viewport) width height)
  "Set VIEWPORT's pending destination size, or unset it.

WIDTH and HEIGHT are integers.  Both -1 unsets the destination; any other pair
with a non-positive member is bad_value.  The state takes effect at the surface's
next commit.  Returns NIL."
  (let ((surface (wp-viewport-surface viewport)))
    (unless (and surface (not (resource-destroyed-p surface)))
      (protocol-error (resource-client viewport) (resource-id viewport)
                      +wp-viewport-error-no-surface+
                      "this viewport's wl_surface no longer exists"))
    (note-viewport-pending surface)
    (if (and (= width -1) (= height -1))
        (setf (surface-viewport-pending-destination surface) nil)
        (progn
          (when (or (not (plusp width)) (not (plusp height)))
            (protocol-error (resource-client viewport) (resource-id viewport)
                            +wp-viewport-error-bad-value+
                            "destination ~Ax~A is not positive" width height))
          (setf (surface-viewport-pending-destination surface)
                (list width height))))
    nil))

(defmethod wp-viewport.destroy ((viewport wp-viewport))
  "Destroy VIEWPORT, scheduling the committed crop-and-scale state to be removed."
  (destroy-resource viewport))

(defun destroy-viewport (viewport)
  "VIEWPORT's id is gone: unlink it and mark the surface's state for removal.

The protocol says the change is applied at the next wl_surface.commit, so the
surface keeps its old source and destination until then.  A new viewport made
before that commit overwrites the pending removal, which is why the flags are
cleared by the SET-* requests.  Returns NIL."
  (let ((surface (wp-viewport-surface viewport)))
    (when surface
      (when (eq viewport (surface-viewport surface))
        (setf (surface-viewport surface) nil))
      (unless (resource-destroyed-p surface)
        (setf (surface-viewport-pending-p surface) t
              (surface-viewport-pending-clear-p surface) t
              (surface-viewport-pending-source surface) nil
              (surface-viewport-pending-destination surface) nil))
      (setf (wp-viewport-surface viewport) nil)))
  (let ((manager (wp-viewport-manager viewport)))
    (when manager
      (setf (wp-viewporter-viewports manager)
            (remove viewport (wp-viewporter-viewports manager) :test #'eq))
      (setf (wp-viewport-manager viewport) nil)))
  nil)

;;; ---------------------------------------------------------------------------
;;; Applying the state at commit
;;; ---------------------------------------------------------------------------

(defmethod surface-viewport-commit ((surface surface))
  "Validate and apply SURFACE's pending viewport state.

The new buffer is current by now, which is what the extent check needs.  A source
with a fractional size and no destination is bad_size; a source that reaches past
the buffer is out_of_buffer, unless there is no buffer.  A viewport destroyed since
the last commit clears the state instead.  Returns NIL."
  (when (surface-viewport-pending-p surface)
    (let ((viewport (surface-viewport surface)))
      (cond
        ((surface-viewport-pending-clear-p surface)
         (setf (surface-viewport-source surface) nil
               (surface-viewport-destination surface) nil))
        (t
         (let ((source (surface-viewport-pending-source surface))
               (destination (surface-viewport-pending-destination surface)))
           (when (and source (null destination)
                      (or (not (integerp (third source)))
                          (not (integerp (fourth source)))))
             (protocol-error (resource-client viewport) (resource-id viewport)
                             +wp-viewport-error-bad-size+
                             "source size ~Ax~A is not integral and no destination \
was set"
                             (third source) (fourth source)))
           (when source
             (validate-viewport-source viewport source))
           (setf (surface-viewport-source surface) source
                 (surface-viewport-destination surface) destination)))))
    (setf (surface-viewport-pending-p surface) nil
          (surface-viewport-pending-clear-p surface) nil
          (surface-viewport-pending-source surface) nil
          (surface-viewport-pending-destination surface) nil))
  nil)

(defun validate-viewport-source (viewport source)
  "Signal out_of_buffer when SOURCE reaches outside the current buffer.

SOURCE is (X Y WIDTH HEIGHT) in surface coordinates after the buffer transform,
which is the space the protocol defines it in.  The available area is the buffer's
display size divided by its buffer scale; a buffer whose size this server does not
know (the default BUFFER-PIXEL-SIZE) skips the check."
  (let* ((surface (wp-viewport-surface viewport))
         (buffer (and surface (surface-current-buffer surface))))
    (when buffer
      (multiple-value-bind (display-width display-height)
          (surface-buffer-display-size surface)
        (when (plusp display-width)
          (let ((scale (max 1 (or (surface-buffer-scale surface) 1))))
            (destructuring-bind (x y width height) source
              (when (or (minusp x) (minusp y)
                        (> (+ x width) (/ display-width scale))
                        (> (+ y height) (/ display-height scale)))
                (protocol-error (resource-client viewport) (resource-id viewport)
                                +wp-viewport-error-out-of-buffer+
                                "source (~A, ~A, ~A, ~A) is outside the ~Ax~A \
buffer area"
                                x y width height
                                (/ display-width scale)
                                (/ display-height scale)))))))))
  nil)

;;; ---------------------------------------------------------------------------
;;; The geometry a compositor reads
;;; ---------------------------------------------------------------------------

(defun surface-viewport-size (surface)
  "SURFACE's viewport size in layout coordinates, or NIL when it has no viewport.

The destination wins when it is set; otherwise an integral source rectangle makes
the surface that size, which is crop without scaling; with neither, NIL means the
buffer's own layout size applies.  Returns two values."
  (let ((destination (surface-viewport-destination surface)))
    (if destination
        (values (first destination) (second destination))
        (let ((source (surface-viewport-source surface)))
          (when source
            (values (third source) (fourth source)))))))

(defun forget-surface-viewport (surface)
  "The surface died: its viewport becomes inert, not destroyed.

The client still owns the viewport's id and may destroy it later; every request
other than destroy then raises no_surface.  Returns NIL."
  (let ((viewport (surface-viewport surface)))
    (when viewport
      (setf (surface-viewport surface) nil
            (wp-viewport-surface viewport) nil)))
  (setf (surface-viewport-source surface) nil
        (surface-viewport-destination surface) nil
        (surface-viewport-pending-p surface) nil
        (surface-viewport-pending-clear-p surface) nil
        (surface-viewport-pending-source surface) nil
        (surface-viewport-pending-destination surface) nil)
  nil)
