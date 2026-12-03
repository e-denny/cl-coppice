;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Message lookup: from an opcode to the request or event it names, and from a
;;;; request to the function that handles it.
;;;;
;;;; The schema stores an interface's requests and events as lists whose
;;;; position is the opcode (docs/protocol-layer.md §4.1), so an opcode lookup
;;;; is an indexed reference with a range check.
;;;;
;;;; The two lookups fail in opposite ways, because a missing message means
;;;; something different in each direction.  An undeclared request is the
;;;; client's error, so REQUEST-AT-OPCODE answers NIL and the dispatcher turns
;;;; that into wl_display.error invalid_method.  An undeclared event is the
;;;; server's own error, so EVENT-AT-OPCODE signals an INTERNAL-ERROR instead of
;;;; putting something on the wire that no client can parse.
;;;;
;;;; Handler lookup is a third step, kept separate from dispatch so that the
;;;; dispatcher can hold the generic function itself and ask whether the
;;;; compositor has a method for the resource.  A request that reaches a
;;;; resource with no method is a gap in the compositor, reported as
;;;; wl_display.error implementation.

(in-package #:wayland.server)

(defun request-at-opcode (interface opcode)
  "Return the request of INTERFACE at OPCODE, or NIL when there is none.

OPCODE is a wire opcode, and the schema keeps an interface's requests in opcode
order, so the lookup is an index into that list.  A miss means the client named
a request the XML does not declare, which the dispatcher reports as
wl_display.error invalid_method."
  (let ((requests (interface-requests interface)))
    (and (< opcode (length requests))
         (nth opcode requests))))

(defun event-at-opcode (interface opcode)
  "Return the event of INTERFACE at OPCODE.

Signals an INTERNAL-ERROR when the interface declares no event at OPCODE.  Every
event the server sends is declared in the protocol XML, so a miss points at the
server's own metadata or bookkeeping and never at the client."
  (let ((events (interface-events interface)))
    (or (and (< opcode (length events)) (nth opcode events))
        (error 'internal-error
               :detail (format nil "~A has no event with opcode ~D"
                               (interface-name interface) opcode)))))

(defun handler-function (request)
  "Return the function that implements REQUEST, or NIL when this image has none.

REQUEST is a schema message, and its symbol is the generated request generic
function.  Answers NIL when the message carries no symbol or when that symbol is
not yet defined, which is what a protocol whose generated code is absent from
this image looks like.  The function value is returned rather than the symbol so
that the dispatcher can call COMPUTE-APPLICABLE-METHODS on it and reject a
request the compositor does not implement."
  (let ((symbol (message-symbol request)))
    (and symbol (fboundp symbol) (fdefinition symbol))))
