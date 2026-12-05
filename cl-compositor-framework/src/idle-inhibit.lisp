;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The compositor's answer to idle-inhibit: is any visible surface holding the
;;;; output awake?
;;;;
;;;; The protocol state machine and the global live in cl-wayland-server's
;;;; IDLE-INHIBIT.LISP.  This file is the one question the framework adds, the
;;;; question a future idle timer asks before it blanks, dims or locks anything:
;;;; a client that is playing a video, giving a presentation or waiting on a long
;;;; build has said "not yet".
;;;;
;;;; The answer walks the surfaces committed to this compositor rather than a
;;;; counter maintained by the protocol, because the condition is not simply "an
;;;; inhibitor exists": the surface must also be mapped.  The server's
;;;; SURFACE-IDLE-INHIBITED-P is that judgement, and keeping it there means the
;;;; module that owns the surface and the inhibitors owns the rule.

(in-package #:cf.backend.headless)

(defgeneric idle-inhibited-p (compositor)
  (:documentation
   "Whether COMPOSITOR has a visible surface that asked to inhibit idle behaviour.

True when at least one mapped surface believes it holds a live idle inhibitor.  A
surface that is unmapped or destroyed does not count, because the protocol does not
honour an inhibitor whose surface is not visible.  There is no idle timeout in this
compositor yet, so nothing calls this in the frame loop; it is the state a timer or
lock flow will consult, and the tests call it directly.")
  (:method ((compositor headless-compositor))
    (loop for surface in (compositor-surfaces compositor)
          thereis (srv:surface-idle-inhibited-p surface))))
