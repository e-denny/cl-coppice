;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The compositor's half of presentation-time: which output presented a surface.
;;;;
;;;; The protocol state machine lives in cl-wayland-server's PRESENTATION-TIME.LISP.
;;;; The server can measure when it painted a frame, but only the compositor knows
;;;; which output that frame went to; the presented event may carry one sync_output
;;;; per matching wl_output instance, and a feedback for a client that never bound
;;;; wl_output carries none.
;;;;
;;;; The framework has one output and remembers, per client, the wl_output resource
;;;; that client bound.  That resource is the sync_output answer.  There is no
;;;; refresh prediction to make -- the default, 0, is the protocol's \"unknown\" --
;;;; because a headless target has no vertical retrace.

(in-package #:cf.backend.headless)

(defmethod srv:presentation-sync-outputs ((surface cf-surface))
  "The wl_output resource SURFACE's client bound, if the surface reached a compositor.

A surface with no owner, a client that never bound wl_output, or an output that has
already been destroyed all answer NIL, and the protocol sends no sync_output.  With
one output the client's single bound instance is the one that displayed the
surface; a multi-output compositor narrows this per output."
  (let* ((owner (srv:surface-owner surface))
         (compositor (and owner (cf-compositor-headless owner)))
         (output (and compositor
                       (gethash (srv:resource-client surface)
                                (compositor-outputs compositor)))))
    (and output
         (not (srv:resource-destroyed-p output))
         (list output))))
