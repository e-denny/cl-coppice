;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; zwp_linux_dmabuf_v1 on the client side: a descriptor, a plane, a wl_buffer.
;;;;
;;;; The mirror of cf.dmabuf (D72).  There is no allocation here: the pixels belong to
;;;; something else -- a libdrm dumb buffer, in the self-test client -- and all this
;;;; does is describe one plane of it in four numbers and say where it is.  The
;;;; descriptor travels as ancillary data, so the add request costs no octets beyond
;;;; its arguments (D23).
;;;;
;;;; `create' is the odd one out: the wl_buffer's id is the *server's*, arriving in the
;;;; created event, so the proxy for it is registered by the event decoder rather than
;;;; allocated here.  What this file gives the caller is the params object and a
;;;; place to watch for created/failed.

(in-package #:wayland.client)

;;; ---------------------------------------------------------------------------
;;; The objects
;;; ---------------------------------------------------------------------------

(defclass dmabuf (proxy)
  ((formats :initform nil :accessor dmabuf-formats))
  (:documentation
   "zwp_linux_dmabuf_v1: the format list, and the params factory.

FORMATS is accumulated from the `.format' and `.modifier' events as they arrive: a
( FOURCC . MODIFIERS ) alist, newest format first, so a client can look at it after a
roundtrip and see exactly what the compositor said it can import."))

(defclass buffer-params (proxy)
  ((created-buffer :initform nil :accessor buffer-params-created-buffer)
   (failed-p :initform nil :accessor buffer-params-failed-p))
  (:documentation
   "zwp_linux_buffer_params_v1: planes collected for one wl_buffer, and its answer.

CREATED-BUFFER is the wl_buffer proxy the `.created' event registered (the id is the
server's), or NIL until that event arrives; FAILED-P records a `.failed'."))

(register-proxy-class "zwp_linux_dmabuf_v1" 'dmabuf)
(register-proxy-class "zwp_linux_buffer_params_v1" 'buffer-params)

;;; ---------------------------------------------------------------------------
;;; The format list, as events
;;; ---------------------------------------------------------------------------
(defmethod zwp-linux-dmabuf-v1.format ((dmabuf dmabuf) format)
  "Record a format the compositor can import; its modifiers follow."
  (unless (assoc format (dmabuf-formats dmabuf))
    (push (cons format nil) (dmabuf-formats dmabuf)))
  (dmabuf-formats dmabuf))

(defmethod zwp-linux-dmabuf-v1.modifier ((dmabuf dmabuf) format modifier-hi modifier-lo)
  "Record one layout modifier for a format already advertised."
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
;;; Feedback (v4+): the parameters a client allocates by
;;; ---------------------------------------------------------------------------

;; The factory's two deprecated events say what the compositor can import; a feedback
;; object says what it *prefers*, in an order, and names the device each preference is
;; for.  This side of it is deliberately the smallest thing that proves the answer is
;; readable: map the table the server offers, resolve the indices it sends against that
;; table, and keep the tranches in the order they arrived, because the order is the
;; preference (the first one is what a client should try first).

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

TABLE is the file's content as a list of (FOURCC . MODIFIER) pairs, in the table's own
order; TRANCHES is a list of (:device DEV_T :flags FLAGS :formats PAIRS), newest first,
so the *last* one pushed is the preferred one.  DONE-P is what a test (or a client) waits
for: the protocol sends one `done' after the whole set, so nothing before it is a
complete answer."))

(register-proxy-class "zwp_linux_dmabuf_feedback_v1" 'dmabuf-feedback)

(defun table-pairs (octets)
  "The 16-octet records in OCTETS as (FOURCC . MODIFIER) pairs."
  (loop for offset from 0 below (length octets) by 16
        collect (cons (load-u32 octets offset)
                      (load-u64 octets (+ offset 8)))))

(defun index-pairs (octets table)
  "The 16-bit indices in OCTETS, resolved against TABLE.

An index outside the table is the server's bug, not the client's: the pair is dropped
rather than used to read past the list, and the rest of the tranche still arrives."
  (loop for offset from 0 below (length octets) by 2
        for index = (logior (aref octets offset) (ash (aref octets (+ offset 1)) 8))
        for pair = (nth index table)
        when pair collect pair))

(defmethod zwp-linux-dmabuf-feedback-v1.format-table ((feedback dmabuf-feedback) fd size)
  "Map the server's table, read it, and let the descriptor go.

Mapped read-only and private, as the XML asks; the descriptor is ours once the event has
been decoded and nobody else will use it, so it is closed here -- including when the mapping
itself fails."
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
  "The sampling device: sizeof(dev_t) bytes of the native value."
  (setf (feedback-main-device feedback)
        (when (>= (length device) 8) (load-u64 device 0))))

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
  "An empty params object: add planes, then create or create_immed."
  (check-live dmabuf)
  (let ((params (allocate-child dmabuf "zwp_linux_buffer_params_v1"
                                :class 'buffer-params)))
    (send-request dmabuf (interface-request (proxy-interface dmabuf) 1)
                  (proxy-id params))
    params))

(defmethod zwp-linux-dmabuf-v1.destroy ((dmabuf dmabuf))
  "Destroy the factory object; buffers made through it stay valid."
  (check-live dmabuf)
  (send-request dmabuf (interface-request (proxy-interface dmabuf) 0)))

(defmethod zwp-linux-dmabuf-v1.get-default-feedback ((dmabuf dmabuf))
  "Feedback not tied to a surface: the set a client should allocate by."
  (check-live dmabuf)
  (let ((feedback (allocate-child dmabuf "zwp_linux_dmabuf_feedback_v1"
                                  :class 'dmabuf-feedback)))
    (send-request dmabuf (interface-request (proxy-interface dmabuf) 2)
                  (proxy-id feedback))
    feedback))

(defmethod zwp-linux-dmabuf-v1.get-surface-feedback ((dmabuf dmabuf) surface)
  "Feedback for SURFACE's buffers; this compositor answers the same set for every surface."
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
  "Describe one plane.  FD is the dma-buf descriptor; the compositor gets a copy.

MODIFIER-HI and MODIFIER-LO are the two halves of the 64-bit DRM modifier, in the
order the wire asks for them.  This function does not take the descriptor: the socket
does, once, with SCM_RIGHTS."
  (check-live params)
  (send-request params (interface-request (proxy-interface params) 1)
                fd plane-idx offset stride modifier-hi modifier-lo))

(defmethod zwp-linux-buffer-params-v1.create ((params buffer-params)
                                              width height format flags)
  "Ask for a wl_buffer; the answer is the `.created' or `.failed' event.

The id is the server's, so there is no proxy to return here.  Watch the params object:
CREATED-BUFFER holds the wl_buffer the event registered, FAILED-P the refusal."
  (check-live params)
  (send-request params (interface-request (proxy-interface params) 2)
                width height format flags))

(defmethod zwp-linux-buffer-params-v1.create-immed ((params buffer-params)
                                                     width height format flags)
  "Ask for a wl_buffer now, on a client-chosen id; returns its proxy.

A server may answer a refused import with a failed wl_buffer plus a `.failed' event
instead of a fatal error, so the proxy is real either way -- it just cannot be drawn.
Use CREATE when the buffer must not exist unless it can be drawn."
  (check-live params)
  (let ((buffer (allocate-child params "wl_buffer" :class 'buffer)))
    (send-request params (interface-request (proxy-interface params) 3)
                  (proxy-id buffer) width height format flags)
    buffer))

(defmethod zwp-linux-buffer-params-v1.destroy ((params buffer-params))
  "Destroy the params object after its one buffer has been created (or refused)."
  (check-live params)
  (send-request params (interface-request (proxy-interface params) 0)))
