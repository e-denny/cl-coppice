;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; xdg-activation on the client side: make a token, then redeem it.
;;;;
;;;; A launcher makes a token from the input event that asked for it, hands the
;;;; string to the client it is starting -- the XDG_ACTIVATION_TOKEN environment
;;;; variable is the usual channel -- and the started client redeems it with
;;;; activate.  The compositor may refuse, and the only sign is that the token it
;;;; answers with is empty.
;;;;
;;;; The exchange is short and strictly ordered:
;;;;
;;;;   get_activation_token                    -> token proxy
;;;;   set_serial / set_app_id / set_surface    (optional, before commit)
;;;;   commit                                  -> done(token-string)
;;;;   activate(token-string, surface)          on the other client
;;;;
;;;; A token is single-use; a second commit on one object is already_used, and so
;;;; is a second activate with the same string (the compositor ignores it).

(in-package #:wayland.client)

;;; ---------------------------------------------------------------------------
;;; The objects
;;; ---------------------------------------------------------------------------

(defclass activation (proxy) ()
  (:documentation
   "xdg_activation_v1: the global a launcher binds to ask for a token.

XDG-ACTIVATION-V1.GET-ACTIVATION-TOKEN makes a token object and
XDG-ACTIVATION-V1.ACTIVATE redeems a token string for a surface.  The class adds no
slots of its own; id, interface and version come from PROXY."))

(defclass activation-token (proxy) ()
  (:documentation
   "xdg_activation_token_v1: one request for an activation token.

The setters record what the token is for, COMMIT asks the compositor for the
string, and the done event carries it -- the empty string when the request was
not acceptable.  The object has no state of its own; the wire is the state.  The
class adds no slots of its own; id, interface and version come from PROXY."))

(register-proxy-class "xdg_activation_v1" 'activation)
(register-proxy-class "xdg_activation_token_v1" 'activation-token)

;;; ---------------------------------------------------------------------------
;;; The activation object
;;; ---------------------------------------------------------------------------

(defmethod xdg-activation-v1.destroy ((activation activation))
  "Destroy ACTIVATION; the tokens it made stay valid.

Signals DESTROYED-PROXY when ACTIVATION is already dead.  Returns the request
description from SEND-REQUEST."
  (check-live activation)
  (send-request activation (interface-request (proxy-interface activation) 0)))

(defmethod xdg-activation-v1.get-activation-token ((activation activation))
  "Ask ACTIVATION for a token object and return the new proxy.

The object is empty until COMMIT; fill it in with the requests this file also
implements, then watch the proxy's hooks for :done.  Signals DESTROYED-PROXY when
ACTIVATION is no longer usable."
  (check-live activation)
  (let ((token (allocate-child activation "xdg_activation_token_v1"
                               :class 'activation-token)))
    (send-request activation (interface-request (proxy-interface activation) 1)
                  (proxy-id token))
    token))

(defmethod xdg-activation-v1.activate ((activation activation) token surface)
  "Redeem TOKEN, a string, for SURFACE and return the request description.

TOKEN is what a previous COMMIT answered with; an empty string is the protocol's
'this will not work', and a compositor is expected to ignore an unknown one.  The
activation is one-shot: the same string twice activates once.  Signals
DESTROYED-PROXY when ACTIVATION is no longer usable."
  (check-live activation)
  (send-request activation (interface-request (proxy-interface activation) 2)
                token surface))

;;; ---------------------------------------------------------------------------
;;; The token object
;;; ---------------------------------------------------------------------------

(defmethod xdg-activation-token-v1.set-serial ((token activation-token) serial seat)
  "Name the input event TOKEN is being made for: SERIAL on SEAT.

SEAT is the wl_seat proxy the event arrived on.  A compositor may refuse a token
whose serial is not one it issued recently; leaving the serial unset makes the
token a launch rather than a reaction to input.  Must be sent before COMMIT.
Returns the request description from SEND-REQUEST."
  (check-live token)
  (send-request token (interface-request (proxy-interface token) 0) serial seat))

(defmethod xdg-activation-token-v1.set-app-id ((token activation-token) app-id)
  "Name the application the token is being made for.

APP-ID is the application id the activated client is expected to use, which a
compositor can use for a launch hint.  Must be sent before COMMIT.  Returns the
request description from SEND-REQUEST."
  (check-live token)
  (send-request token (interface-request (proxy-interface token) 1) app-id))

(defmethod xdg-activation-token-v1.set-surface ((token activation-token) surface)
  "Name the surface the activation was requested from, when there is one.

SURFACE is the requesting client's own wl_surface -- not the one to be activated.
Must be sent before COMMIT.  Returns the request description from SEND-REQUEST."
  (check-live token)
  (send-request token (interface-request (proxy-interface token) 2) surface))

(defmethod xdg-activation-token-v1.commit ((token activation-token))
  "Ask the compositor for the token and return the request description.

The answer is the proxy's :done event: the token string, or the empty string when
the compositor refused.  Signals DESTROYED-PROXY when TOKEN is no longer usable."
  (check-live token)
  (send-request token (interface-request (proxy-interface token) 3)))

(defmethod xdg-activation-token-v1.destroy ((token activation-token))
  "Destroy TOKEN; a token string it already answered with stays valid.

Signals DESTROYED-PROXY when TOKEN is already dead.  Returns the request
description from SEND-REQUEST."
  (check-live token)
  (send-request token (interface-request (proxy-interface token) 4)))
