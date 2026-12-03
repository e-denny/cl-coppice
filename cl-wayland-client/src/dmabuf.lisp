;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; zwp_linux_dmabuf_v1 on the client side: a descriptor, a plane, a wl_buffer.
;;;;
;;;; The client half of the compositor's side in cl-compositor-framework/src/dmabuf.lisp.
;;;; Nothing here allocates pixels.  The memory belongs to someone else -- a GBM
;;;; allocation, a libdrm dumb buffer -- and this file describes one plane of it in four
;;;; numbers (descriptor, plane index, offset, stride) plus a 64-bit modifier, then asks
;;;; the compositor to import that description as a wl_buffer.  The descriptor travels as
;;;; ancillary data, so the add request spends no octets of message body on it.
;;;;
;;;; Three objects carry the protocol.  ZWP_LINUX_DMABUF_V1 is the factory: it advertises
;;;; what the compositor can import -- through the deprecated format and modifier events
;;;; below version 4, through a DMABUF-FEEDBACK object at 4 and later -- and it makes
;;;; BUFFER-PARAMS objects.  A params object collects the planes of one wl_buffer and
;;;; answers with created or failed.  A feedback object hands over the format table in a
;;;; descriptor, the sampling device, and the preference tranches that name the device to
;;;; allocate on and the order in which to prefer formats.
;;;;
;;;; CREATE is the odd one out: the wl_buffer's id is the *server's*, arriving in the
;;;; created event, so the proxy for it is registered by the event decoder rather than
;;;; allocated here.  What CREATE gives the caller is the params object and a place to
;;;; watch for created and failed.

(in-package #:wayland.client)

;;; ---------------------------------------------------------------------------
;;; The objects
;;; ---------------------------------------------------------------------------

(defclass dmabuf (proxy)
  ((formats :initform nil :accessor dmabuf-formats))
  (:documentation
   "zwp_linux_dmabuf_v1: the format list and the params factory.

FORMATS is accumulated from the `format' and `modifier' events as they arrive: an alist
of (FOURCC . MODIFIERS) with the newest format first, and the modifiers within an entry
newest first as well.  A roundtrip after binding fills it, so a client can then read
every format and modifier the compositor said it can import.  A compositor at version 4
or later says the same thing in a DMABUF-FEEDBACK object instead of those events, and
FORMATS stays NIL."))

(defclass buffer-params (proxy)
  ((created-buffer :initform nil :accessor buffer-params-created-buffer)
   (failed-p :initform nil :accessor buffer-params-failed-p))
  (:documentation
   "zwp_linux_buffer_params_v1: the planes of one wl_buffer, and the answer.

A params object is used once: add a plane per plane of the format, send CREATE or
CREATE-IMMED, then destroy it.  CREATED-BUFFER is the wl_buffer proxy the `created'
event registered -- the id is the server's -- or NIL until that event arrives.  FAILED-P
records a `failed' event, and a later `created' clears it again."))

(register-proxy-class "zwp_linux_dmabuf_v1" 'dmabuf)
(register-proxy-class "zwp_linux_buffer_params_v1" 'buffer-params)

;;; ---------------------------------------------------------------------------
;;; The format list, as events
;;; ---------------------------------------------------------------------------
(defmethod zwp-linux-dmabuf-v1.format ((dmabuf dmabuf) format)
  "Record that the compositor can import FORMAT, a DRM_FORMAT code.

The event only names the format; the modifiers that go with it follow in `modifier'
events.  The entry is created here, empty, so a format the compositor lists with no
modifier at all still reaches the caller.  Returns DMABUF's updated DMABUF-FORMATS."
  (unless (assoc format (dmabuf-formats dmabuf))
    (push (cons format nil) (dmabuf-formats dmabuf)))
  (dmabuf-formats dmabuf))

(defmethod zwp-linux-dmabuf-v1.modifier ((dmabuf dmabuf) format modifier-hi modifier-lo)
  "Record one layout modifier for a format the compositor advertised.

FORMAT is the DRM_FORMAT code, and MODIFIER-HI and MODIFIER-LO are the high and the low
32 bits of the 64-bit modifier, in the order the wire sends them.  The halves are
combined into one integer and put at the front of that format's list, so a MODIFIER
event for a format that had no `format' event creates the entry instead of dropping the
pair.  Returns DMABUF's updated DMABUF-FORMATS."
  (let ((entry (assoc format (dmabuf-formats dmabuf))))
    (unless entry
      (setf entry (cons format nil))
      (push entry (dmabuf-formats dmabuf)))
    (push (logior (ash modifier-hi 32) modifier-lo) (cdr entry)))
  (dmabuf-formats dmabuf))

(defmethod zwp-linux-buffer-params-v1.created ((params buffer-params) buffer)
  (setf (buffer-params-created-buffer params) buffer
        (buffer-params-failed-p params) nil)
  buffer)

(defmethod zwp-linux-buffer-params-v1.failed ((params buffer-params))
  (setf (buffer-params-failed-p params) t)
  t)

;;; ---------------------------------------------------------------------------
;;; Feedback (version 4 and later): the parameters a client allocates by
;;; ---------------------------------------------------------------------------

;; The factory's two deprecated events say what the compositor can import.  A feedback
;; object says what it *prefers*: an ordered set of tranches, each naming the device its
;; formats are meant for, plus a table of format and modifier pairs that the indices in
;; the tranches refer to.  This side of it is deliberately the smallest thing that proves
;; the answer is readable: map the table the server offers, resolve the indices it sends
;; against that table, and keep the tranches in the order they arrived, because the order
;; is the preference (the first one the server sends is what a client should try first).

(defclass dmabuf-feedback (proxy)
  ((table :initform nil :accessor feedback-table)
   (table-size :initform 0 :accessor feedback-table-size)
   (main-device :initform nil :accessor feedback-main-device)
   (tranches :initform nil :accessor feedback-tranches)
   (pending :initform nil :accessor feedback-pending)
   (done-count :initform 0 :accessor feedback-done-count)
   (done-p :initform nil :accessor feedback-done-p))
  (:documentation
   "zwp_linux_dmabuf_feedback_v1: the table, the devices and the tranches.

TABLE is the server's table file as a list of (FOURCC . MODIFIER) pairs in the table's own
order, and TABLE-SIZE is that file's length in octets.  MAIN-DEVICE is the dev_t of the
sampling device named by the `main_device' event, NIL until that event arrives and NIL
throughout at version 6, where the event is no longer sent.

TRANCHES holds one (:device DEV-T :flags FLAGS :formats PAIRS) plist per tranche, each
pushed on the front when its `tranche_done' arrives.  The list therefore runs newest
first, which means the most preferred tranche -- the first the server sent -- is last in
it.  PENDING is the tranche being assembled and is NIL between tranches.

DONE-P says whether the `done' of the current parameter set has arrived: the compositor
sends one after everything else, so a client or a test that waits for it knows the set is
complete rather than half re-sent.  DONE-COUNT counts the `done' events seen."))

(register-proxy-class "zwp_linux_dmabuf_feedback_v1" 'dmabuf-feedback)

(defun table-pairs (octets)
  "The format and modifier pairs in OCTETS, the mapped table file.

Each record is 16 octets: a 32-bit DRM_FORMAT code, four octets of padding, then the
64-bit layout modifier.  Returns a list of (FOURCC . MODIFIER) pairs in the table's own
order; duplicate pairs are kept, since the protocol allows a compositor to store them."
  (loop for offset from 0 below (length octets) by 16
        collect (cons (load-u32 octets offset)
                      (load-u64 octets (+ offset 8)))))

(defun index-pairs (octets table)
  "Resolve the 16-bit indices in OCTETS against TABLE, the format table.

Each index names one entry of the table.  Returns the (FOURCC . MODIFIER) pairs the
indices name, in the order they are listed.  An index outside TABLE is the server's bug,
not the client's: that pair is dropped rather than used to read past the list, and the
rest of the tranche still arrives."
  (loop for offset from 0 below (length octets) by 2
        for index = (logior (aref octets offset) (ash (aref octets (+ offset 1)) 8))
        for pair = (nth index table)
        when pair collect pair))

(defmethod zwp-linux-dmabuf-feedback-v1.format-table ((feedback dmabuf-feedback) fd size)
  "Read the compositor's format table from FD, a descriptor holding SIZE octets.

The file is mapped read-only and private, as the protocol requires, and copied into a
fresh vector, so TABLE outlives the mapping.  The descriptor is the client's once the
event has been decoded and nobody else will use it, so the mapping is dropped and FD is
closed before this returns -- including when the mapping itself fails.  Signals IO-ERROR
when the mapping fails.

Returns the new value of TABLE: the pairs the file holds, in the file's order.
TABLE-SIZE is set to SIZE, the length of the file in octets."
  (let ((mapping nil))
    (unwind-protect
         (progn
           (setf mapping (map-file fd size :protection +prot-read+ :private t))
           (let ((octets (mapped-octets mapping 0 size)))
             (setf (feedback-table feedback) (table-pairs octets)
                   (feedback-table-size feedback) size)))
      (when mapping (unmap-file mapping size))
      (close-fd fd)))
  (feedback-table feedback))

(defmethod zwp-linux-dmabuf-feedback-v1.main-device ((feedback dmabuf-feedback) device)
  "Record the sampling device the `main_device' event names, and return it.

DEVICE is the event's array: sizeof(dev_t) octets of the native dev_t, read here as a
64-bit number when at least 8 octets arrive.  A shorter array stores NIL in MAIN-DEVICE
and returns NIL.

Every buffer has to be readable by this device, or the create request fails, so it is the
device to allocate on unless a tranche says otherwise.  Compositors at version 6 do not
send the event at all and name a sampling device with a tranche flag instead."
  (setf (feedback-main-device feedback)
        (when (>= (length device) 8) (load-u64 device 0))))

;; A tranche arrives as four events: tranche_target_device opens one, tranche_flags and
;; tranche_formats fill it in, and tranche_done pushes it onto TRANCHES.  PENDING is what
;; makes that a sequence; the flags and formats events of a tranche whose target device
;; never arrived are dropped with it.

(defmethod zwp-linux-dmabuf-feedback-v1.tranche-target-device ((feedback dmabuf-feedback)
                                                              device)
  (setf (feedback-pending feedback)
        (list :device (when (>= (length device) 8) (load-u64 device 0))
              :flags 0
              :formats nil))
  (feedback-pending feedback))

(defmethod zwp-linux-dmabuf-feedback-v1.tranche-flags ((feedback dmabuf-feedback) flags)
  (when (feedback-pending feedback)
    (setf (getf (feedback-pending feedback) :flags) flags))
  flags)

(defmethod zwp-linux-dmabuf-feedback-v1.tranche-formats ((feedback dmabuf-feedback) indices)
  (when (feedback-pending feedback)
    (setf (getf (feedback-pending feedback) :formats)
          (index-pairs indices (feedback-table feedback))))
  (feedback-pending feedback))

(defmethod zwp-linux-dmabuf-feedback-v1.tranche-done ((feedback dmabuf-feedback))
  (let ((tranche (feedback-pending feedback)))
    (when tranche
      (push tranche (feedback-tranches feedback))
      (setf (feedback-pending feedback) nil)))
  (feedback-tranches feedback))

(defmethod zwp-linux-dmabuf-feedback-v1.done ((feedback dmabuf-feedback))
  (incf (feedback-done-count feedback))
  (setf (feedback-done-p feedback) t)
  feedback)

;;; ---------------------------------------------------------------------------
;;; Requests
;;; ---------------------------------------------------------------------------

(defmethod zwp-linux-dmabuf-v1.create-params ((dmabuf dmabuf))
  "Make an empty params object and return it.

The object holds the planes of one wl_buffer: send ADD once per plane, then CREATE or
CREATE-IMMED, then destroy it.  DMABUF must not have been destroyed, or this signals
DESTROYED-PROXY.  Returns the new BUFFER-PARAMS proxy."
  (check-live dmabuf)
  (let ((params (allocate-child dmabuf "zwp_linux_buffer_params_v1"
                                :class 'buffer-params)))
    (send-request dmabuf (interface-request (proxy-interface dmabuf) 1)
                  (proxy-id params))
    params))

(defmethod zwp-linux-dmabuf-v1.destroy ((dmabuf dmabuf))
  "Destroy the factory object.

Buffers created through it stay valid: the request unbinds the global and nothing else.
DMABUF must not have been destroyed, or this signals DESTROYED-PROXY.  Returns the
request description, queued on the display's output for the next flush or roundtrip."
  (check-live dmabuf)
  (send-request dmabuf (interface-request (proxy-interface dmabuf) 0)))

(defmethod zwp-linux-dmabuf-v1.get-default-feedback ((dmabuf dmabuf))
  "Feedback not tied to a surface: the parameter set a client should allocate by.

This is the request to use when the buffer a client is about to make is not meant for one
particular surface.  DMABUF must not have been destroyed, or this signals
DESTROYED-PROXY.  Returns the new DMABUF-FEEDBACK proxy; its parameters arrive as events,
ending with `done'."
  (check-live dmabuf)
  (let ((feedback (allocate-child dmabuf "zwp_linux_dmabuf_feedback_v1"
                                  :class 'dmabuf-feedback)))
    (send-request dmabuf (interface-request (proxy-interface dmabuf) 2)
                  (proxy-id feedback))
    feedback))

(defmethod zwp-linux-dmabuf-v1.get-surface-feedback ((dmabuf dmabuf) surface)
  "Feedback for buffers attached to SURFACE.

SURFACE is a wl_surface proxy; the feedback object stays useful until the surface is
destroyed, after which it is inert.  A compositor with one plane behind every surface
answers the same set for all of them.  DMABUF must not have been destroyed, or this
signals DESTROYED-PROXY.  Returns the new DMABUF-FEEDBACK proxy; its parameters arrive as
events, ending with `done'."
  (check-live dmabuf)
  (let ((feedback (allocate-child dmabuf "zwp_linux_dmabuf_feedback_v1"
                                  :class 'dmabuf-feedback)))
    (send-request dmabuf (interface-request (proxy-interface dmabuf) 3)
                  (proxy-id feedback) (proxy-id surface))
    feedback))

(defmethod zwp-linux-dmabuf-feedback-v1.destroy ((feedback dmabuf-feedback))
  (check-live feedback)
  (send-request feedback (interface-request (proxy-interface feedback) 0)))

(defmethod zwp-linux-buffer-params-v1.add ((params buffer-params)
                                           fd plane-idx offset stride modifier-hi modifier-lo)
  "Describe one plane of the buffer PARAMS is building.

FD is the dma-buf descriptor, PLANE-IDX the plane's index in the format (0 for a
single-plane format; every index the format needs must be set exactly once, in any
order, and a second ADD for one index is a protocol error), OFFSET the plane's start in
octets from the beginning of the dma-buf, and STRIDE the distance in octets from the
start of one row to the start of the next.  MODIFIER-HI and MODIFIER-LO are the high and
the low 32 bits of the 64-bit DRM layout modifier, in the order the wire asks for them.

FD costs no octets of message body: the socket passes the descriptor once, as ancillary
data, and ADD leaves it open, so the descriptor stays the client's.  PARAMS must not have
been destroyed, or this signals DESTROYED-PROXY.  Returns the request description, queued
for the next flush."
  (check-live params)
  (send-request params (interface-request (proxy-interface params) 1)
                fd plane-idx offset stride modifier-hi modifier-lo))

(defmethod zwp-linux-buffer-params-v1.create ((params buffer-params)
                                              width height format flags)
  "Ask for a wl_buffer built from the planes PARAMS already holds.

WIDTH and HEIGHT are the base plane's size in pixels and must be positive, FORMAT is a
DRM_FORMAT code, and FLAGS selects y_invert, interlaced and bottom_first.  The id is the
server's, so there is no proxy to return here, and the request may be sent only once in
the object's lifetime; after it the only legal request is DESTROY.  PARAMS must not have
been destroyed, or this signals DESTROYED-PROXY.

Returns the request description.  The answer arrives as the `created' event, which
registers the wl_buffer under the server's id, or as `failed'; watch the params object,
where CREATED-BUFFER holds the wl_buffer and FAILED-P the refusal."
  (check-live params)
  (send-request params (interface-request (proxy-interface params) 2)
                width height format flags))

(defmethod zwp-linux-buffer-params-v1.create-immed ((params buffer-params)
                                                     width height format flags)
  "Ask for a wl_buffer at once, under a client-chosen id, and return its proxy.

The arguments have the same meaning and the same restrictions as CREATE.  On success the
compositor sends no event and the buffer is ready to draw.  On a refused import it either
raises a fatal protocol error or marks the wl_buffer as failed and sends `failed'; in the
latter case the proxy exists but using it in a request has a compositor-defined result.
Use CREATE when the buffer must not exist unless it can be drawn.  PARAMS must not have
been destroyed, or this signals DESTROYED-PROXY.  Returns the new wl_buffer proxy, whose
id this call allocated."
  (check-live params)
  (let ((buffer (allocate-child params "wl_buffer" :class 'buffer)))
    (send-request params (interface-request (proxy-interface params) 3)
                  (proxy-id buffer) width height format flags)
    buffer))

(defmethod zwp-linux-buffer-params-v1.destroy ((params buffer-params))
  "Destroy the params object after its one buffer has been created (or refused).

Destroying it before CREATE cancels the buffer: the compositor drops the planes it was
given.  PARAMS must not have been destroyed, or this signals DESTROYED-PROXY.  Returns
the request description, queued on the display's output for the next flush or roundtrip."
  (check-live params)
  (send-request params (interface-request (proxy-interface params) 0)))
