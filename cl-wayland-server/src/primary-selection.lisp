;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Primary selection version 1 on the server side:
;;;; zwp_primary_selection_device_manager_v1 and its four objects.
;;;;
;;;; The primary selection is X11's middle-click clipboard: selecting text in one
;;;; client makes it available to another without a Ctrl+C.  The shape is the
;;;; data device's -- manager, source, offer, device -- with one difference that
;;;; decides the whole implementation:
;;;;
;;;;   * wl_data_device.selection goes to every device on the seat, because the
;;;;     clipboard belongs to the seat.
;;;   * wp_primary_selection_device.selection goes only to the client with the
;;;;     keyboard focus.  A client that is not focused hears a null selection,
;;;;     and a client that loses focus hears null for the offer it had.
;;;;
;;;; That is why the devices and the offer each one holds are kept here: a focus
;;;; change has to know whether a client is holding a stale offer before sending
;;;; it another null, and the seat's primary selection is the answer every
;;;; focused client is given.
;;;;
;;;; The offer is the bridge between two clients, as in the data device: it
;;;; copies the source's mime types and forwards a receive to the source's send
;;;; event.  It uses the shared source generics in OBJECTS.LISP, so a primary
;;;; selection set through data-control (EXT-DATA-CONTROL.LISP) is visible to a
;;;; wl_data_device client and a wl_data_source is visible to a data-control one.
;;;;
;;;; A source is used once.  The protocol defines no used_source error, unlike
;;;; wl_data_source, so a second set_selection is accepted; the previous source
;;;; is told cancelled, which is the protocol's own way of saying it is no longer
;;;; the owner.

(in-package #:wayland.server)

(defconstant +primary-selection-manager-version+ 1
  "The newest zwp_primary_selection_device_manager_v1 version implemented.

Version 1 is the only version the protocol has, so this is also a ceiling: a
future version must not be advertised until its requests are implemented.")

;;; ---------------------------------------------------------------------------
;;; The global
;;; ---------------------------------------------------------------------------

(defun add-primary-selection-manager-global
    (display &key (version +primary-selection-manager-version+))
  "Register zwp_primary_selection_device_manager_v1 on DISPLAY and return the GLOBAL.

VERSION is the version advertised and defaults to
+PRIMARY-SELECTION-MANAGER-VERSION+.  A client that binds it can create sources
and per-seat devices; the compositor publishes it beside wl_data_device_manager
because the two are one clipboard's two halves."
  (add-global display
              :interface "zwp_primary_selection_device_manager_v1"
              :version version
              :resource-class 'primary-selection-device-manager
              :bind (lambda (resource) resource)))

;;; ---------------------------------------------------------------------------
;;; The manager
;;; ---------------------------------------------------------------------------

(defmethod zwp-primary-selection-device-manager-v1.destroy
    ((manager primary-selection-device-manager))
  "Destroy MANAGER; the sources and devices it made stay alive."
  (destroy-resource manager))

(defmethod zwp-primary-selection-device-manager-v1.create-source
    ((manager primary-selection-device-manager))
  "Create and return an empty zwp_primary_selection_source_v1 for MANAGER's client.

The source holds no mime types until its offer requests arrive; it belongs to the
client, not to a seat, until it is set as the primary selection."
  (allocate-resource (resource-client manager)
                     (resolve-interface "zwp_primary_selection_source_v1")
                     :version (resource-version manager)
                     :class 'primary-selection-source
                     :destroy-function #'destroy-primary-selection-source))

(defmethod zwp-primary-selection-device-manager-v1.get-device
    ((manager primary-selection-device-manager) seat)
  "Return a new zwp_primary_selection_device_v1 for SEAT.

SEAT must be a wl_seat object from the same connection, as GET-DATA-DEVICE
requires; anything else is invalid_object.  The device is told the current
primary selection only if its client has the keyboard focus, because a client
without focus may not see a non-null offer."
  (let ((client (resource-client manager)))
    (unless (typep seat 'seat-resource)
      (protocol-error client (resource-id manager) +error-invalid-object+
                      "get_device needs a wl_seat object, not ~S"
                      (and seat (resource-interface seat))))
    (unless (eq client (resource-client seat))
      (protocol-error client (resource-id manager) +error-invalid-object+
                      "that wl_seat belongs to another connection"))
    (let* ((the-seat (seat-resource-seat seat))
           (device (allocate-resource client
                                      (resolve-interface
                                       "zwp_primary_selection_device_v1")
                                      :version (resource-version manager)
                                      :class 'primary-selection-device
                                      :destroy-function #'destroy-primary-selection-device)))
      (setf (primary-selection-device-seat device) the-seat)
      (push device (seat-primary-selection-devices the-seat))
      (log-message :debug "client ~D: primary selection device ~D for seat ~A"
                   (client-id client) (resource-id device) (seat-name the-seat))
      (send-primary-selection-to device (seat-primary-selection the-seat))
      device)))

;;; ---------------------------------------------------------------------------
;;; Sources and offers
;;; ---------------------------------------------------------------------------

(defmethod selection-source-mime-types ((source primary-selection-source))
  "The mime types SOURCE offers, oldest first.  Returns a fresh list."
  (reverse (primary-selection-source-mime-types source)))

(defmethod selection-source-send ((source primary-selection-source) mime-type fd)
  "Ask SOURCE's client to write MIME-TYPE to FD; returns the send event's value."
  (zwp-primary-selection-source-v1.send source mime-type fd))

(defmethod selection-source-cancelled ((source primary-selection-source))
  "Tell SOURCE's client it no longer owns the primary selection; returns it."
  (zwp-primary-selection-source-v1.cancelled source))

(defmethod zwp-primary-selection-source-v1.offer
    ((source primary-selection-source) mime-type)
  "Add MIME-TYPE to what SOURCE offers and return it.

The list is newest-first, so the offer handed to a target can reverse it back
into the order the client sent.  A source may keep offering after it is set;
this protocol has no invalid_offer error."
  (pushnew mime-type (primary-selection-source-mime-types source) :test #'string=)
  mime-type)

(defmethod zwp-primary-selection-source-v1.destroy ((source primary-selection-source))
  (destroy-resource source))

(defun destroy-primary-selection-source (source)
  "Clear SOURCE's seat when it is still the primary selection, then forget it.

The resource is already marked destroyed when this runs, so
SET-SEAT-PRIMARY-SELECTION does not try to cancel it; every device hears the
null selection that says the primary is empty.  Returns NIL."
  (let ((seat (primary-selection-source-seat source)))
    (when (and seat (eq (seat-primary-selection seat) source))
      (set-seat-primary-selection seat nil)))
  (log-message :debug "client ~D: primary selection source ~D destroyed"
               (client-id (resource-client source)) (resource-id source)))

(defun check-primary-source (client object-id source what)
  "Return SOURCE after checking that it is a primary selection source CLIENT made.

SOURCE may be NIL, and NIL is returned unchanged.  OBJECT-ID and WHAT are the id
and request name a protocol error is reported against.  The dispatcher resolves
an object argument without checking its interface, so a source from another
connection or another interface must not reach the method."
  (cond
    ((null source) nil)
    ((not (typep source 'primary-selection-source))
     (protocol-error client object-id +error-invalid-object+
                     "~A needs a zwp_primary_selection_source_v1, not a ~A"
                     what (interface-name (resource-interface source))))
    ((not (eq client (resource-client source)))
     (protocol-error client object-id +error-invalid-object+
                     "~A names a source from another connection" what))
    (t source)))

(defun make-primary-offer (device source)
  "Create the zwp_primary_selection_offer_v1 DEVICE sees over SOURCE.

The offer copies the source's mime types in the order the client will hear them;
the id is from the server's range because the target never asked for the object
and learns it from data_offer.  Returns the offer."
  (let ((offer (make-resource (resource-client device)
                              (allocate-server-id (client-objects
                                                   (resource-client device)))
                              (resolve-interface "zwp_primary_selection_offer_v1")
                              :version (resource-version device)
                              :class 'primary-selection-offer
                              :destroy-function #'destroy-primary-selection-offer)))
    (setf (primary-selection-offer-source offer) source
          (primary-selection-offer-device offer) device
          (primary-selection-offer-mime-types offer)
          (selection-source-mime-types source))
    offer))

(defun announce-primary-offer (device offer)
  "Name OFFER to DEVICE's client, then send its mime types.

data_offer comes first because an event about an object the client has not been
told about names an id it cannot resolve.  Returns OFFER."
  (zwp-primary-selection-device-v1.data-offer device offer)
  (dolist (mime-type (primary-selection-offer-mime-types offer))
    (zwp-primary-selection-offer-v1.offer offer mime-type))
  offer)

(defmethod zwp-primary-selection-offer-v1.receive
    ((offer primary-selection-offer) mime-type fd)
  "Forward FD to OFFER's source as its protocol's send event, and return T.

This is the one place a descriptor crosses between two clients.  FD is closed
here instead when the source is gone or MIME-TYPE is not one it offered, so a
dead client cannot leak a descriptor per receive."
  (let ((source (primary-selection-offer-source offer)))
    (if (and source (not (resource-destroyed-p source))
             (member mime-type (primary-selection-offer-mime-types offer)
                     :test #'string=))
        (selection-source-send source mime-type fd)
        (when (and fd (not (minusp fd)))
          (close-fd fd))))
  t)

(defmethod zwp-primary-selection-offer-v1.destroy ((offer primary-selection-offer))
  (destroy-resource offer))

(defun destroy-primary-selection-offer (offer)
  "Forget OFFER, clearing it from its device's record if it is current."
  (let ((device (primary-selection-offer-device offer)))
    (when (and device (eq (primary-selection-device-offer device) offer))
      (setf (primary-selection-device-offer device) nil)))
  (log-message :debug "client ~D: primary selection offer ~D destroyed"
               (client-id (resource-client offer)) (resource-id offer)))

;;; ---------------------------------------------------------------------------
;;; The device
;;; ---------------------------------------------------------------------------

(defmethod zwp-primary-selection-device-v1.set-selection
    ((device primary-selection-device) source serial)
  "Make SOURCE the seat's primary selection, or clear it when SOURCE is null.

SERIAL is the serial of the input event that asked for the change.  A serial
this display did not issue is ignored rather than fatal, exactly as
wl_data_device.set_selection treats it; clearing is always allowed so an expired
number cannot leave a stale selection behind.  Returns SOURCE."
  (let ((seat (primary-selection-device-seat device)))
    (check-primary-source (resource-client device) (resource-id device) source
                          "zwp_primary_selection_device_v1.set_selection")
    (cond
      ((and (null source) (not (valid-serial-p seat serial)))
       (log-message :info
                    "client ~D: clearing the primary selection with serial ~D, not ours"
                    (client-id (resource-client device)) serial)
       (set-seat-primary-selection seat nil))
      ((not (valid-serial-p seat serial))
       (log-message :info
                    "client ~D: primary set_selection with serial ~D was not ours, ignored"
                    (client-id (resource-client device)) serial)
       nil)
      (t
       (when source
         (setf (primary-selection-source-seat source) seat))
       (set-seat-primary-selection seat source)))))

(defmethod zwp-primary-selection-device-v1.destroy ((device primary-selection-device))
  (destroy-resource device))

(defun destroy-primary-selection-device (device)
  "Forget DEVICE on its seat and drop the offer it was shown."
  (let ((seat (primary-selection-device-seat device)))
    (when seat
      (setf (seat-primary-selection-devices seat)
            (remove device (seat-primary-selection-devices seat))))
    (setf (primary-selection-device-offer device) nil)
    (log-message :debug "client ~D: primary selection device ~D destroyed"
                 (client-id (resource-client device)) (resource-id device))))

;;; ---------------------------------------------------------------------------
;;; The selection and the keyboard
;;; ---------------------------------------------------------------------------

(defun primary-client-focused-p (seat client)
  "Is CLIENT the one with the keyboard focus on SEAT?  Returns a boolean."
  (let ((surface (seat-keyboard-focus seat)))
    (and surface (eq client (resource-client surface)))))

(defun send-primary-selection-to (device source)
  "Tell DEVICE what the primary selection is now, if it is entitled to know.

SOURCE nil means the primary is empty.  A device whose client owns SOURCE is
sent a null selection, the same rule the data device follows: a client already
knows what it put there, and telling it about its own offer looks like somebody
else taking the selection.  Only a focused client is sent a non-null offer, and
a device without one is not sent a null it already knows.  Returns the new offer
when one was made."
  (let ((current (primary-selection-device-offer device))
        (seat (primary-selection-device-seat device))
        (client (resource-client device)))
    (cond
      ((null source)
       (when current
         (setf (primary-selection-device-offer device) nil)
         (zwp-primary-selection-device-v1.selection device nil)))
      ((eq client (resource-client source))
       (when current
         (setf (primary-selection-device-offer device) nil)
         (zwp-primary-selection-device-v1.selection device nil)))
      ((not (primary-client-focused-p seat client))
       (when current
         (setf (primary-selection-device-offer device) nil)
         (zwp-primary-selection-device-v1.selection device nil)))
      (t
       (let ((offer (make-primary-offer device source)))
         (announce-primary-offer device offer)
         (setf (primary-selection-device-offer device) offer)
         (zwp-primary-selection-device-v1.selection device offer)
         offer)))))

(defun set-seat-primary-selection (seat source)
  "Make SOURCE the seat's primary selection and tell every device it changed.

The previous source is told cancelled once the new one is in place, so a client
that reacts by destroying it cannot clear the new selection on the way out.  The
seat's selection-change hooks run last, which is how data-control mirrors the
primary selection.  Returns SOURCE."
  (let ((old (seat-primary-selection seat)))
    (setf (seat-primary-selection seat) source)
    (when (and old (not (eq old source)) (not (resource-destroyed-p old)))
      (selection-source-cancelled old))
    (dolist (device (seat-primary-selection-devices seat))
      (unless (resource-destroyed-p device)
        (send-primary-selection-to device source)))
    (note-selection-change seat source t))
  source)

(defmethod primary-selection-focus-changed ((seat seat) old-surface new-surface)
  "Give the primary selection to the client that gained the keyboard focus.

OLD-SURFACE's client is sent a null selection for the offer it held, and
NEW-SURFACE's client is given the current one.  A focus move within one client
changes nothing.  Returns NIL."
  (let ((old-client (and old-surface (resource-client old-surface)))
        (new-client (and new-surface (resource-client new-surface))))
    (unless (eq old-client new-client)
      (dolist (device (seat-primary-selection-devices seat))
        (unless (resource-destroyed-p device)
          (let ((client (resource-client device)))
            (cond
              ((eq client old-client)
               (when (primary-selection-device-offer device)
                 (setf (primary-selection-device-offer device) nil)
                 (zwp-primary-selection-device-v1.selection device nil)))
              ((eq client new-client)
               (send-primary-selection-to device
                                          (seat-primary-selection seat))))))))
    nil)
)
