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
