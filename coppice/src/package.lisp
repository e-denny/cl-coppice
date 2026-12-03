;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package #:cl-user)

(defpackage #:coppice.config
  (:use #:cl)
  (:export #:read-config-file #:proper-list-p)
  (:documentation
   "The package configuration forms are read into.

Configuration is data, not code: the reader interns every symbol here, and a form
such as (bind ... (quit)) is inspected and executed by COPPICE rather than evaluated
by the Lisp reader.  Keeping the symbols in their own package is what makes that
possible without polluting the compositor's namespace."))

(defpackage #:coppice
  (:use #:cl)
  (:local-nicknames (#:scene #:cf.scene)
                    (#:srv #:wayland.server)
                    (#:reactor #:wayland.reactor)
                    (#:input #:cf.input)
                    (#:nested #:cf.backend.nested)
                    (#:vt #:cf.backend.vt)
                    (#:seat #:cf.session)
                    (#:drm #:cf.backend.drm)
                    (#:gles2 #:cf.render.gles2)
                    (#:config #:coppice.config)
                    (#:ffi #:wayland.ffi))
  (:documentation
   "The compositor: outputs, workspaces, layouts and the commands that change them.

The exported functions are the control surface.  A REPL attached to the running image
calls them directly, and the eval channel reaches the same functions from a script or
a bar, so there is no second command protocol (docs/config-and-control.md).  Queries
default to *COMPOSITOR*, the running session, and commands take the session as their
last optional argument so a test can drive a session it made itself.

COPPICE-COMPOSITOR extends CF:HEADLESS-COMPOSITOR with placement policy.
COPPICE-OUTPUT owns a vector of WORKSPACE objects, each with a LAYOUT; a window that
maps joins the current workspace of the focused output.  A SESSION pairs a compositor
with the backend it draws through -- headless, nested inside another compositor, or
on a VT -- and START/STOP own the lifetime of both.")
  (:export
   ;; the session
   #:*compositor*
   #:*session*
   #:session
   #:session-mode
   #:session-compositor
   #:session-nested
   #:session-vt-output
   #:session-seat
   #:session-input
   #:start
   #:run
   #:advance
   #:stop
   #:main
   #:coppice-compositor
   #:make-coppice
   #:initialize-coppice
   ;; remembered state
   #:compositor-state-file
   #:compositor-state
   #:save-state
   #:restore-state
   #:default-state-file
   #:make-state
   #:read-state
   #:write-state
   #:state-output-workspace
   #:+state-version+
   ;; configuration
   #:config
   #:config-path
   #:config-default-layout
   #:config-workspace-layouts
   #:config-bindings
   #:config-binding
   #:config-binding-key
   #:config-binding-modifiers
   #:config-binding-description
   #:config-section-count
   #:config-error
   #:config-error-file
   #:config-error-line
   #:config-error-form
   #:config-error-expected
   #:config-error-got
   #:config-error-hint
   #:config-error-detail
   #:compositor-config
   #:compositor-config-bindings
   #:default-config-file
   #:parse-config
   #:check-config
   #:report-config-check
   #:apply-config
   #:current-config
   #:config-schema
   ;; outputs and workspaces
   #:coppice-output
   #:make-coppice-output
   #:compositor-outputs
   #:focused-output
   #:output-name
   #:output-width
   #:output-height
   #:output-workspaces
   #:output-current-workspace
   #:workspace
   #:make-workspace
   #:workspace-name
   #:workspace-layout
   #:workspace-windows
   #:workspace-focused
   #:workspace-add-window
   #:workspace-remove-window
   #:workspace-focus-window
   #:switch-workspace
   #:apply-layout
   #:prune-workspaces
   #:sync-output-size
   ;; queries
   #:workspaces
   #:workspace-named
   #:current-workspace
   #:focus-window
   #:focus-next-window
   #:focus-previous-window
   #:quit
   ;; layouts
   #:layout
   #:master-stack
   #:make-master-stack-layout
   #:master-count
   #:master-ratio
   #:layout-gap
   #:layout-margin
   #:layout-rectangles))
