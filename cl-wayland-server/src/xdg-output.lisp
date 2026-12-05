;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; xdg-output version 3 on the server side: zxdg_output_manager_v1 and
;;;; zxdg_output_v1.
;;;;
;;;; wl_output says what the pins carry and how many pixels they scan; xdg-output
;;;; says where that output sits in the compositor's space and how large it is in
;;;; layout coordinates.  This file sends those properties and keeps the objects
;;;; on the wl_output so a resize or a hotplug can update all of them.
;;;;
;;;; Version 3 is the whole point of the slice: a v3 client applies the
;;;; properties when wl_output.done arrives, not when the deprecated
;;;; xdg_output.done does.  So a creation or a change sends the logical events and
;;;; then exactly one done on the wl_output; a v1 or v2 object gets its own done
;;;; because that is the only one it understands.

(in-package #:wayland.server)

(defconstant +xdg-output-version+ 3
  "The newest zxdg_output_manager_v1 version implemented.

Version 2 added name and description, and version 3 replaced xdg_output.done with
wl_output.done.  Both are implemented, so 3 promises nothing that is not sent.")

;;; ---------------------------------------------------------------------------
;;; The global
;;; ---------------------------------------------------------------------------

(defun add-xdg-output-manager-global (display &key (version +xdg-output-version+))
  "Register zxdg_output_manager_v1 on DISPLAY and return the GLOBAL.

VERSION is advertised to every client and inherited by the objects it makes."
  (add-global display
              :interface "zxdg_output_manager_v1"
              :version version
              :resource-class 'zxdg-output-manager-v1))

;;; ---------------------------------------------------------------------------
;;; The manager
;;; ---------------------------------------------------------------------------

(defmethod zxdg-output-manager-v1.destroy ((manager zxdg-output-manager-v1))
  "Destroy MANAGER; the xdg outputs it made stay alive, as the spec says."
  (dolist (xdg-output (zxdg-output-manager-v1-outputs manager))
    (when (eq (zxdg-output-v1-manager xdg-output) manager)
      (setf (zxdg-output-v1-manager xdg-output) nil)))
  (setf (zxdg-output-manager-v1-outputs manager) nil)
  (destroy-resource manager))

(defmethod zxdg-output-manager-v1.get-xdg-output ((manager zxdg-output-manager-v1)
                                                  output)
  "Create an xdg-output for OUTPUT and send its properties.

OUTPUT must be a wl_output from MANAGER's connection.  The object inherits the
manager's version, and a client may create more than one for the same output;
each is an independent handle on the same state.  Returns the new object."
  (let ((client (resource-client manager)))
    (unless (and (typep output 'output)
                 (eq client (resource-client output)))
      (protocol-error client (resource-id manager) +error-invalid-object+
                      "get_xdg_output needs a wl_output from this connection"))
    (let ((xdg-output (allocate-resource
                       client
                       (resolve-interface "zxdg_output_v1")
                       :version (resource-version manager)
                       :class 'zxdg-output-v1
                       :destroy-function #'destroy-xdg-output)))
      (setf (zxdg-output-v1-manager xdg-output) manager
            (zxdg-output-v1-output xdg-output) output)
      (setf (output-xdg-outputs output)
            (append (output-xdg-outputs output) (list xdg-output)))
      (setf (zxdg-output-manager-v1-outputs manager)
            (append (zxdg-output-manager-v1-outputs manager)
                    (list xdg-output)))
      (log-message :debug "client ~D: xdg output ~D for wl_output ~D"
                   (client-id client) (resource-id xdg-output)
                   (resource-id output))
      (send-xdg-output-properties xdg-output :initial t)
      xdg-output)))

;;; ---------------------------------------------------------------------------
;;; The events
;;; ---------------------------------------------------------------------------

(defun send-xdg-output-properties (xdg-output &key initial)
  "Send XDG-OUTPUT's logical geometry, name and description, then done.

INITIAL is true when the object has just been made: name is sent only then, as
its documentation says, while description is sent whenever it may have changed.
For a version-3 object the done event is wl_output.done on the output, because
the two interfaces are one atomic description by then; an older object gets its
own done.  An output whose wl_output has been destroyed sends nothing.  Returns
XDG-OUTPUT."
  (let* ((output (zxdg-output-v1-output xdg-output))
         (version (resource-version xdg-output)))
    (when (and output (not (resource-destroyed-p output)))
      (zxdg-output-v1.logical-position xdg-output
                                      (output-logical-x output)
                                      (output-logical-y output))
      (zxdg-output-v1.logical-size xdg-output
                                  (output-logical-width output)
                                  (output-logical-height output))
      (when (>= version 2)
        (when initial
          (zxdg-output-v1.name xdg-output (output-name output)))
        (zxdg-output-v1.description xdg-output (output-description output)))
      (if (>= version 3)
          (wl-output.done output)
          (zxdg-output-v1.done xdg-output)))
    xdg-output))

(defun notify-xdg-output-changed (output)
  "Tell every xdg-output of OUTPUT that its logical properties changed.

Called by a compositor after it has sent the wl_output events for a resize or a
hotplug.  The list is copied first because an event may prompt a client to destroy
an object.  Returns NIL."
  (dolist (xdg-output (copy-list (output-xdg-outputs output)))
    (unless (resource-destroyed-p xdg-output)
      (send-xdg-output-properties xdg-output :initial nil)))
  nil)

;;; ---------------------------------------------------------------------------
;;; Destruction
;;; ---------------------------------------------------------------------------

(defmethod zxdg-output-v1.destroy ((xdg-output zxdg-output-v1))
  "Destroy XDG-OUTPUT; the wl_output and its other handles are unaffected."
  (destroy-resource xdg-output))

(defun destroy-xdg-output (xdg-output)
  "XDG-OUTPUT's id is gone: unlink it from its output and manager.  Returns NIL."
  (let ((output (zxdg-output-v1-output xdg-output)))
    (when output
      (setf (output-xdg-outputs output)
            (remove xdg-output (output-xdg-outputs output) :test #'eq))
      (setf (zxdg-output-v1-output xdg-output) nil)))
  (let ((manager (zxdg-output-v1-manager xdg-output)))
    (when manager
      (setf (zxdg-output-manager-v1-outputs manager)
            (remove xdg-output (zxdg-output-manager-v1-outputs manager)
                    :test #'eq))
      (setf (zxdg-output-v1-manager xdg-output) nil)))
  nil)
