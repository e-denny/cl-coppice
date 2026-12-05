;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ext-data-control version 1 on the server side:
;;;; ext_data_control_manager_v1 and its four objects.
;;;;
;;;; A data-control client is a clipboard manager: it wants to see what is on the
;;;; clipboard and put things on it, without owning a surface or the keyboard.
;;;; The protocol is therefore the data device's shape with both selections in
;;;; it and no focus rule:
;;;;
;;;;   * the normal selection is mirrored to every data-control device,
;;;;   * the primary selection too, whether or not the manager has focus,
;;;;   * and a set_selection from the manager reaches every wl_data_device and
;;;;     wp_primary_selection_device on the seat.
;;;;
;;;; The mirroring is a hook on the seat, not a special case in the data device:
;;;; SET-SEAT-SELECTION and SET-SEAT-PRIMARY-SELECTION call
;;;; NOTE-SELECTION-CHANGE, data-control registers
;;;; NOTIFY-DATA-CONTROL-SELECTION-CHANGE once per seat, and the two modules
;;;; never name each other.  The same shared source generics let an offer from
;;;; this protocol forward a receive to a wl_data_source, and the other way.
;;;;
;;;; A data-control source is used once, for either selection; a second use is
;;;; used_source and an offer after use is invalid_offer.  `finished' is not sent
;;;; because a seat outlives every client in this server; the event exists for a
;;;; seat that goes away, which is a backend lifetime we do not have yet.

(in-package #:wayland.server)

(defconstant +data-control-manager-version+ 1
  "The newest ext_data_control_manager_v1 version implemented.

Version 1 is the only version the protocol has; it already carries both
selections and the used_source error.")

;;; ---------------------------------------------------------------------------
;;; The global
;;; ---------------------------------------------------------------------------

(defun add-data-control-manager-global
    (display &key (version +data-control-manager-version+))
  "Register ext_data_control_manager_v1 on DISPLAY and return the GLOBAL.

VERSION is the version advertised and defaults to
+DATA-CONTROL-MANAGER-VERSION+.  This server has no privilege separation yet, so
every client that binds the global can manage the seat's selections; a
compositor that adds one would gate the bind here."
  (add-global display
              :interface "ext_data_control_manager_v1"
              :version version
              :resource-class 'ext-data-control-manager
              :bind (lambda (resource) resource)))

;;; ---------------------------------------------------------------------------
;;; The manager
;;; ---------------------------------------------------------------------------

(defmethod ext-data-control-manager-v1.destroy ((manager ext-data-control-manager))
  "Destroy MANAGER; the devices and sources it made stay alive."
  (destroy-resource manager))

(defmethod ext-data-control-manager-v1.create-data-source
    ((manager ext-data-control-manager))
  "Create and return an empty ext_data_control_source_v1 for MANAGER's client.

The source is empty until its offer requests arrive and belongs to the client
until it is handed to a seat by set_selection or set_primary_selection."
  (allocate-resource (resource-client manager)
                     (resolve-interface "ext_data_control_source_v1")
                     :version (resource-version manager)
                     :class 'ext-data-control-source
                     :destroy-function #'destroy-data-control-source))

(defmethod ext-data-control-manager-v1.get-data-device
    ((manager ext-data-control-manager) seat)
  "Return a new ext_data_control_device_v1 for SEAT.

SEAT must be a wl_seat object from the same connection; anything else is
invalid_object.  The device is told both current selections at once, as the
protocol requires: the first selection event on binding, and the first
primary_selection too because this compositor supports primary selection."
  (let ((client (resource-client manager)))
    (unless (typep seat 'seat-resource)
      (protocol-error client (resource-id manager) +error-invalid-object+
                      "get_data_device needs a wl_seat object, not ~S"
                      (and seat (resource-interface seat))))
    (unless (eq client (resource-client seat))
      (protocol-error client (resource-id manager) +error-invalid-object+
                      "that wl_seat belongs to another connection"))
    (let* ((the-seat (seat-resource-seat seat))
           (device (allocate-resource client
                                      (resolve-interface
                                       "ext_data_control_device_v1")
                                      :version (resource-version manager)
                                      :class 'ext-data-control-device
                                      :destroy-function #'destroy-data-control-device)))
      (setf (ext-data-control-device-seat device) the-seat)
      (note-data-control-device the-seat device)
      (log-message :debug "client ~D: data-control device ~D for seat ~A"
                   (client-id client) (resource-id device) (seat-name the-seat))
      (send-data-control-selection device (seat-selection the-seat))
      (send-data-control-primary-selection device (seat-primary-selection the-seat))
      device)))

;;; ---------------------------------------------------------------------------
;;; Sources and offers
;;; ---------------------------------------------------------------------------

(defmethod selection-source-mime-types ((source ext-data-control-source))
  "The mime types SOURCE offers, oldest first.  Returns a fresh list."
  (reverse (ext-data-control-source-mime-types source)))

(defmethod selection-source-send ((source ext-data-control-source) mime-type fd)
  "Ask SOURCE's client to write MIME-TYPE to FD; returns the send event's value."
  (ext-data-control-source-v1.send source mime-type fd))

(defmethod selection-source-cancelled ((source ext-data-control-source))
  "Tell SOURCE's client it no longer owns the selection; returns it."
  (ext-data-control-source-v1.cancelled source))

(defmethod ext-data-control-source-v1.offer ((source ext-data-control-source) mime-type)
  "Add MIME-TYPE to what SOURCE offers and return it.

An offer after the source was handed to a seat is invalid_offer: its mime types
are already being copied into every offer a target holds."
  (when (ext-data-control-source-used-p source)
    (protocol-error (resource-client source) (resource-id source)
                    +ext-data-control-source-v1-error-invalid-offer+
                    "offer after the source was used for the ~(~A~)"
                    (ext-data-control-source-purpose source)))
  (pushnew mime-type (ext-data-control-source-mime-types source)
           :test #'string=)
  mime-type)

(defmethod ext-data-control-source-v1.destroy ((source ext-data-control-source))
  (destroy-resource source))

(defun destroy-data-control-source (source)
  "Clear whichever seat selection SOURCE holds, then forget it.

The resource is already marked destroyed when this runs, so the setters do not
try to cancel it; every device hears the null event that says the selection is
empty.  Returns NIL."
  (let ((seat (ext-data-control-source-seat source)))
    (when seat
      (ecase (ext-data-control-source-purpose source)
        (:selection
         (when (eq (seat-selection seat) source)
           (set-seat-selection seat nil)))
        (:primary
         (when (eq (seat-primary-selection seat) source)
           (set-seat-primary-selection seat nil)))
        ((nil)
         ;; Destroyed before it was ever set; there is nothing to clear.
         nil))))
  (log-message :debug "client ~D: data-control source ~D destroyed"
               (client-id (resource-client source)) (resource-id source)))

(defun check-data-control-source (client object-id source what)
  "Return SOURCE after checking that it is a data-control source CLIENT made.

SOURCE may be NIL, and NIL is returned unchanged.  OBJECT-ID and WHAT are the id
and request name a protocol error is reported against."
  (cond
    ((null source) nil)
    ((not (typep source 'ext-data-control-source))
     (protocol-error client object-id +error-invalid-object+
                     "~A needs an ext_data_control_source_v1, not a ~A"
                     what (interface-name (resource-interface source))))
    ((not (eq client (resource-client source)))
     (protocol-error client object-id +error-invalid-object+
                     "~A names a source from another connection" what))
    (t source)))

(defun make-data-control-offer (device source)
  "Create the ext_data_control_offer_v1 DEVICE sees over SOURCE.

The offer copies the source's mime types in the order the client will hear
them; its id is from the server's range because the target learns it from
data_offer.  Returns the offer."
  (let ((offer (make-resource (resource-client device)
                              (allocate-server-id (client-objects
                                                   (resource-client device)))
                              (resolve-interface "ext_data_control_offer_v1")
                              :version (resource-version device)
                              :class 'ext-data-control-offer
                              :destroy-function #'destroy-data-control-offer)))
    (setf (ext-data-control-offer-source offer) source
          (ext-data-control-offer-device offer) device
          (ext-data-control-offer-mime-types offer)
          (selection-source-mime-types source))
    offer))

(defun announce-data-control-offer (device offer)
  "Name OFFER to DEVICE's client, then send its mime types.

data_offer comes first, because an event about an object the client has not been
told about names an id it cannot resolve.  Returns OFFER."
  (ext-data-control-device-v1.data-offer device offer)
  (dolist (mime-type (ext-data-control-offer-mime-types offer))
    (ext-data-control-offer-v1.offer offer mime-type))
  offer)

(defmethod ext-data-control-offer-v1.receive
    ((offer ext-data-control-offer) mime-type fd)
  "Forward FD to OFFER's source as its protocol's send event, and return T.

FD is closed here instead when the source is gone or MIME-TYPE is not one it
offered, so a dead client cannot leak a descriptor per receive."
  (let ((source (ext-data-control-offer-source offer)))
    (if (and source (not (resource-destroyed-p source))
             (member mime-type (ext-data-control-offer-mime-types offer)
                     :test #'string=))
        (selection-source-send source mime-type fd)
        (when (and fd (not (minusp fd)))
          (close-fd fd))))
  t)

(defmethod ext-data-control-offer-v1.destroy ((offer ext-data-control-offer))
  (destroy-resource offer))

(defun destroy-data-control-offer (offer)
  "Forget OFFER; the source's offer list is the source's, not the device's."
  (log-message :debug "client ~D: data-control offer ~D destroyed"
               (client-id (resource-client offer)) (resource-id offer)))

;;; ---------------------------------------------------------------------------
;;; The device
;;; ---------------------------------------------------------------------------

(defmethod ext-data-control-device-v1.set-selection
    ((device ext-data-control-device) source)
  "Make SOURCE the seat's normal selection, or clear it when SOURCE is null.

A source may be used once, for either selection; a second use is used_source.
There is no serial: a data-control client is trusted with the clipboard by the
global's existence, and it has no input event of its own to quote.  Returns
SOURCE."
  (let ((seat (ext-data-control-device-seat device)))
    (check-data-control-source (resource-client device) (resource-id device)
                               source "ext_data_control_device_v1.set_selection")
    (when (and source (ext-data-control-source-used-p source))
      (protocol-error (resource-client device) (resource-id device)
                      +ext-data-control-device-v1-error-used-source+
                      "that ext_data_control_source_v1 was already used"))
    (when source
      (setf (ext-data-control-source-used-p source) t
            (ext-data-control-source-purpose source) :selection
            (ext-data-control-source-seat source) seat))
    (set-seat-selection seat source)))

(defmethod ext-data-control-device-v1.set-primary-selection
    ((device ext-data-control-device) source)
  "Make SOURCE the seat's primary selection, or clear it when SOURCE is null.

Like set_selection, the source is used once and a second use is used_source.
Returns SOURCE."
  (let ((seat (ext-data-control-device-seat device)))
    (check-data-control-source (resource-client device) (resource-id device)
                               source
                               "ext_data_control_device_v1.set_primary_selection")
    (when (and source (ext-data-control-source-used-p source))
      (protocol-error (resource-client device) (resource-id device)
                      +ext-data-control-device-v1-error-used-source+
                      "that ext_data_control_source_v1 was already used"))
    (when source
      (setf (ext-data-control-source-used-p source) t
            (ext-data-control-source-purpose source) :primary
            (ext-data-control-source-seat source) seat))
    (set-seat-primary-selection seat source)))

(defmethod ext-data-control-device-v1.destroy ((device ext-data-control-device))
  (destroy-resource device))

(defun destroy-data-control-device (device)
  "Forget DEVICE on its seat."
  (let ((seat (ext-data-control-device-seat device)))
    (when seat
      (setf (seat-data-control-devices seat)
            (remove device (seat-data-control-devices seat))))
    (log-message :debug "client ~D: data-control device ~D destroyed"
                 (client-id (resource-client device)) (resource-id device))))

;;; ---------------------------------------------------------------------------
;;; Mirroring the seat's selections
;;; ---------------------------------------------------------------------------

(defun send-data-control-selection (device source)
  "Tell DEVICE what the normal selection is: an offer, then `selection'.

SOURCE nil means the clipboard is empty, which is one event with a null id.
Returns the offer when one was made."
  (if source
      (let ((offer (make-data-control-offer device source)))
        (announce-data-control-offer device offer)
        (ext-data-control-device-v1.selection device offer)
        offer)
      (ext-data-control-device-v1.selection device nil)))

(defun send-data-control-primary-selection (device source)
  "Tell DEVICE what the primary selection is: an offer, then primary_selection.

SOURCE nil means the primary is empty.  Returns the offer when one was made."
  (if source
      (let ((offer (make-data-control-offer device source)))
        (announce-data-control-offer device offer)
        (ext-data-control-device-v1.primary-selection device offer)
        offer)
      (ext-data-control-device-v1.primary-selection device nil)))

(defun notify-data-control-selection-change (seat source primary-p)
  "Send SOURCE to every data-control device on SEAT.

PRIMARY-P chooses which event the devices hear.  This is the seat hook the data
device and the primary selection protocol run after they change a selection;
returns NIL."
  (dolist (device (seat-data-control-devices seat))
    (unless (resource-destroyed-p device)
      (if primary-p
          (send-data-control-primary-selection device source)
          (send-data-control-selection device source))))
  nil)
