;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; wlr-screencopy on the client side: ask for an output's pixels, then fill a
;;;; shared-memory buffer with them.
;;;;
;;;; The exchange is short and strictly ordered (cl-wayland-server/src/wlr-screencopy.lisp):
;;;;
;;;;   capture_output / capture_output_region  -> frame proxy
;;;;   buffer (format, width, height, stride), buffer_done
;;;;   copy(buffer) or copy_with_damage(buffer) -> flags, [damage,] ready
;;;;                                             or failed
;;;;
;;;; The client creates the frame object, so the new id travels with the request,
;;;; and the frame announces the buffer shape before anything is copied.  A frame
;;;; answers exactly one copy; a second is an already_used protocol error, so a
;;;; caller that wants the next frame asks the manager for another frame.
;;;;
;;;; What this file does not do is decide anything: it sends the requests and
;;;; leaves the events to the caller's hooks, because a screenshot tool and a
;;;; recorder want different things from the same answers.

(in-package #:wayland.client)

;;; ---------------------------------------------------------------------------
;;; The objects
;;; ---------------------------------------------------------------------------

(defclass screencopy-manager (proxy) ()
  (:documentation
   "zwlr_screencopy_manager_v1: the global a capture starts from.

Destroying the manager leaves the frames it made valid, as the protocol says;
each of them still answers its own copy request.  The class adds no slots of its
own; id, interface and version come from PROXY."))

(defclass screencopy-frame (proxy) ()
  (:documentation
   "zwlr_screencopy_frame_v1: one requested capture of an output or a region.

Watch the proxy's hooks for :buffer (the shape to allocate), :buffer-done (the
end of that list, from version 3), :flags, :damage, :ready (the timestamp) and
:failed.  After ready or failed the object is finished and should be destroyed.
The class adds no slots of its own; id, interface and version come from PROXY."))

(register-proxy-class "zwlr_screencopy_manager_v1" 'screencopy-manager)
(register-proxy-class "zwlr_screencopy_frame_v1" 'screencopy-frame)

;;; ---------------------------------------------------------------------------
;;; The manager
;;; ---------------------------------------------------------------------------

(defmethod zwlr-screencopy-manager-v1.capture-output ((manager screencopy-manager)
                                                     overlay-cursor output)
  "Ask for the next frame of OUTPUT and return the new frame proxy.

OVERLAY-CURSOR is an integer hint: non-zero asks for the pointer to be part of
the capture.  What a frame contains is the compositor's answer, so a compositor
that composites its pointer always, or never, may ignore the hint.  OUTPUT is a
wl_output proxy bound from the same connection.  The frame announces the buffer
shape with its first events; wait for those before allocating anything.  Signals
DESTROYED-PROXY when MANAGER is no longer usable."
  (check-live manager)
  (let ((frame (allocate-child manager "zwlr_screencopy_frame_v1")))
    (send-request manager (interface-request (proxy-interface manager) 0)
                  (proxy-id frame) overlay-cursor output)
    frame))

(defmethod zwlr-screencopy-manager-v1.capture-output-region
    ((manager screencopy-manager) overlay-cursor output x y width height)
  "Ask for one region of OUTPUT and return the new frame proxy.

X and Y are the region's upper-left corner in the output's logical coordinates,
the space xdg-output's logical size describes, and WIDTH and HEIGHT its size.  The
compositor clips the rectangle to the output and announces the resulting buffer
shape; a region that clips away is answered with failed rather than with a
zero-sized buffer.  Signals DESTROYED-PROXY when MANAGER is no longer usable."
  (check-live manager)
  (let ((frame (allocate-child manager "zwlr_screencopy_frame_v1")))
    (send-request manager (interface-request (proxy-interface manager) 1)
                  (proxy-id frame) overlay-cursor output x y width height)
    frame))

(defmethod zwlr-screencopy-manager-v1.destroy ((manager screencopy-manager))
  "Destroy MANAGER; the frames it made stay valid.

Signals DESTROYED-PROXY when MANAGER is already dead.  Returns the request
description from SEND-REQUEST."
  (check-live manager)
  (send-request manager (interface-request (proxy-interface manager) 2)))

;;; ---------------------------------------------------------------------------
;;; The frame
;;; ---------------------------------------------------------------------------

(defmethod zwlr-screencopy-frame-v1.copy ((frame screencopy-frame) buffer)
  "Ask FRAME to copy its pixels into BUFFER and answer with ready.

BUFFER is a wl_buffer proxy or a CLIENT-BUFFER whose size, stride and format
match the shape the frame announced.  The answer arrives as the frame's ready
event, whose timestamp is in the presentation clock, or as failed.  Signals
DESTROYED-PROXY when FRAME is no longer usable.  Returns the request description
from SEND-REQUEST."
  (check-live frame)
  (send-request frame (interface-request (proxy-interface frame) 0) buffer))

(defmethod zwlr-screencopy-frame-v1.copy-with-damage ((frame screencopy-frame) buffer)
  "Ask FRAME to copy its pixels into BUFFER and report what changed.

Same as COPY, with a damage event before ready describing what the compositor
believes has changed since the previous capture.  A compositor that keeps no such
log reports the whole frame, which is always true and costs a full copy.  The
request needs a frame at version 2 or newer.  Signals DESTROYED-PROXY when FRAME
is no longer usable.  Returns the request description from SEND-REQUEST."
  (check-live frame)
  (send-request frame (interface-request (proxy-interface frame) 2) buffer))

(defmethod zwlr-screencopy-frame-v1.destroy ((frame screencopy-frame))
  "Destroy FRAME, whether it was used or not.

Signals DESTROYED-PROXY when FRAME is already dead.  Returns the request
description from SEND-REQUEST."
  (check-live frame)
  (send-request frame (interface-request (proxy-interface frame) 1)))
