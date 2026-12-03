;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Workspaces: an ordered set of windows, its layout, and which one has focus.
;;;;
;;;; A workspace is policy state, not protocol state.  It names the windows a
;;;; compositor has chosen to show together, keeps them in layout order, and
;;;; remembers which one was focused when the workspace was last left.  Moving a
;;;; window between workspaces is removing it from one list and adding it to
;;;; another; nothing in the client or the scene changes.
;;;;
;;;; APPLY-WORKSPACE-LAYOUT is the bridge to the scene: it turns the layout's
;;;; rectangles into node positions and asks each client for its slot's size.

(in-package #:cl-user)

(in-package #:coppice)

(defclass workspace ()
  ((name :initarg :name :reader workspace-name)
   (layout :initarg :layout :initform nil :accessor workspace-layout)
   (windows :initform nil :accessor workspace-windows)
   (focused :initform nil :accessor workspace-focused))
  (:documentation
   "One named set of windows, shown together on one output.

NAME is what the workspace is called in bindings and queries, as a string.  LAYOUT
is the rule that divides the output among WINDOWS, and defaults to a master-and-stack
layout.  WINDOWS is the list of surfaces in layout order, oldest first.  FOCUSED is
the surface that had the keyboard when the workspace was last shown, or NIL."))

(defmethod initialize-instance :after ((workspace workspace) &key)
  (unless (workspace-layout workspace)
    (setf (workspace-layout workspace) (make-master-stack-layout))))

(defun make-workspace (&key name layout)
  "A workspace named NAME using LAYOUT, which defaults to master and stack.

NAME defaults to the empty string and is stored as given.  Returns the workspace."
  (make-instance 'workspace :name (or name "") :layout layout))

(defun workspace-window-index (workspace window)
  "The position of WINDOW in WORKSPACE's layout order, or NIL when it is not there."
  (position window (workspace-windows workspace) :test #'eq))

(defun workspace-add-window (workspace window &key (focus t))
  "Put WINDOW at the end of WORKSPACE's layout order and return WINDOW.

WINDOW is a mapped toplevel surface.  A window already in the workspace keeps its
place, so adding it twice is harmless.  FOCUS defaults to true and makes WINDOW the
workspace's focused window; pass NIL to add a window without taking the focus."
  (unless (workspace-window-index workspace window)
    (setf (workspace-windows workspace)
          (append (workspace-windows workspace) (list window))))
  (when focus
    (setf (workspace-focused workspace) window))
  window)

(defun workspace-remove-window (workspace window)
  "Remove WINDOW from WORKSPACE and return WINDOW, or NIL when it was not there.

When the removed window had the focus, the window that takes its place in the layout
gets the focus; at the end of the list that is the previous window, and an empty
workspace has no focused window.  This is the answer to the keyboard question a
closing window raises, made where the layout order is known."
  (let ((index (workspace-window-index workspace window)))
    (when index
      (setf (workspace-windows workspace)
            (remove window (workspace-windows workspace) :test #'eq))
      (when (eq window (workspace-focused workspace))
        (setf (workspace-focused workspace)
              (let ((windows (workspace-windows workspace)))
                (cond ((null windows) nil)
                      ((< index (length windows)) (nth index windows))
                      (t (car (last windows)))))))
      window)))

(defun workspace-focus-window (workspace window)
  "Make WINDOW the focused window of WORKSPACE and return it.

WINDOW must already be in the workspace; a window that is not there is refused with
NIL rather than silently focused, because a focused window that the layout does not
contain cannot be drawn or typed at."
  (when (workspace-window-index workspace window)
    (setf (workspace-focused workspace) window)))

(defun place-window (window x y width height)
  "Move WINDOW's node to X, Y and ask its client to be WIDTH by HEIGHT.

The position is the compositor's to set, so the node moves at once.  The size belongs
to the client's buffer, so the compositor asks for it with a configure and the client
answers by committing a buffer of that size.  A window whose toplevel already knows
this size is not asked again, which keeps a workspace switch from sending a configure
per window when nothing about the slot changed.  Returns WINDOW."
  (let ((node (cf:surface-scene-node window)))
    (when node
      (scene:set-node-position node x y)))
  (let* ((shell (and window (srv:surface-shell-surface window)))
         (toplevel (and shell (srv:xdg-surface-role shell))))
    (when (typep toplevel 'srv:xdg-toplevel)
      (unless (and (= width (srv:xdg-toplevel-configure-width toplevel))
                   (= height (srv:xdg-toplevel-configure-height toplevel)))
        (srv:request-toplevel-size toplevel width height))))
  window)

(defun apply-workspace-layout (workspace width height)
  "Place WORKSPACE's windows in the slots its layout gives them in WIDTH by HEIGHT.

WIDTH and HEIGHT are the output's size in layout coordinates.  Each window is moved
to its slot's origin and asked for the slot's size, in layout order.  Returns the
list of rectangles the layout produced."
  (let ((rectangles (layout-rectangles (workspace-layout workspace)
                                       width height
                                       (length (workspace-windows workspace)))))
    (loop for window in (workspace-windows workspace)
          for (x y tile-width tile-height) in rectangles
          do (place-window window x y tile-width tile-height))
    rectangles))
