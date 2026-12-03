;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package #:cl-user)

(defpackage #:coppice
  (:use #:cl)
  (:local-nicknames (#:scene #:cf.scene)
                    (#:srv #:wayland.server)
                    (#:reactor #:wayland.reactor)
                    (#:input #:cf.input)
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
maps joins the current workspace of the focused output.")
  (:export
   ;; the session
   #:*compositor*
   #:coppice-compositor
   #:make-coppice
   #:run
   #:advance
   #:stop
   #:main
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
   ;; queries
   #:workspaces
   #:workspace-named
   #:current-workspace
   #:focus-window
   ;; layouts
   #:layout
   #:master-stack
   #:make-master-stack-layout
   #:master-count
   #:master-ratio
   #:layout-gap
   #:layout-margin
   #:layout-rectangles))
