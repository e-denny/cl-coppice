;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The compositor: its outputs, their workspaces, and what a new window joins.
;;;;
;;;; The framework owns the protocol, the scene and the frame.  This file owns the
;;;; answer to "where does a window go": a running compositor has one or more
;;;; outputs, each output shows one workspace at a time, and each workspace lays
;;;; its windows out with its own layout.  A window that maps joins the current
;;;; workspace of the focused output, which is the whole placement policy.
;;;;
;;;; The exported query functions read this model without a message layer: a REPL
;;;; attached to the running image calls WORKSPACES, and a script calls the same
;;;; function through the image.  *COMPOSITOR* is the running one, so the common
;;;; case needs no argument.

(in-package #:cl-user)

(in-package #:coppice)

(defvar *compositor* nil
  "The running compositor, or NIL outside a session.

The control functions default to it, so a REPL or a script asks about the session
that is running rather than naming it on every call.")

(defclass coppice-output ()
  ((name :initarg :name :initform "output-1" :reader output-name)
   (width :initarg :width :initform 1280 :accessor output-width)
   (height :initarg :height :initform 800 :accessor output-height)
   (workspaces :initarg :workspaces :initform #() :accessor output-workspaces)
   (current :initarg :current :initform nil :accessor output-current-workspace))
  (:documentation
   "One output of the compositor and the workspaces it shows.

NAME is the output's name in queries.  WIDTH and HEIGHT are its size in layout
coordinates.  WORKSPACES is a vector of WORKSPACE objects, and CURRENT is the one
being shown.  A workspace belongs to exactly one output, so switching outputs never
moves a workspace, only the selection of which one is visible."))

(defun make-coppice-output (&key (name "output-1") (width 1280) (height 800)
                                 (workspace-count 9))
  "An output named NAME, WIDTH by HEIGHT, with WORKSPACE-COUNT workspaces.

The workspaces are named \"1\" through the count and each gets its own master-and-stack
layout.  WORKSPACE-COUNT defaults to 9 and the first workspace is current.  Returns
the output."
  (unless (and (integerp workspace-count) (plusp workspace-count))
    (error "WORKSPACE-COUNT must be a positive integer, not ~S" workspace-count))
  (let ((workspaces (coerce (loop for index below workspace-count
                                  collect (make-workspace
                                           :name (format nil "~D" (1+ index))))
                            'vector)))
    (make-instance 'coppice-output
                   :name name :width width :height height
                   :workspaces workspaces
                   :current (aref workspaces 0))))

(defclass coppice-compositor (cf:headless-compositor)
  ((outputs :initform nil :accessor compositor-outputs)
   (focused-output :initform nil :accessor focused-output)
   (state-file :initform nil :accessor compositor-state-file)
   ;; The configuration that produced this compositor's bindings and layouts, and the
   ;; (KEY . MODIFIERS) pairs this compositor's config layer installed.  Both exist so
   ;; that applying a new configuration removes exactly what the old one added.
   (config :initform nil :accessor compositor-config)
   (config-bindings :initform nil :accessor compositor-config-bindings))
  (:documentation
   "A headless compositor whose placement policy is workspaces and layouts.

OUTPUTS is the list of COPPICE-OUTPUT objects, and FOCUSED-OUTPUT is the one that has
the keyboard.  STATE-FILE is the file this session remembers its current workspaces
in, or NIL for a session that should not touch the disk.  The framework's headless
compositor is one output; the model here already separates output from workspace so
that a second output is another instance and another entry in the list, not a
rewrite."))

(defun initialize-coppice (compositor &key width height (workspace-count 9) state-file)
  "Give COMPOSITOR its output, workspaces, bindings and remembered state.

COMPOSITOR is a COPPICE-COMPOSITOR made by the framework, either directly or by a
backend such as the nested one, which creates the compositor itself.  WIDTH, HEIGHT,
WORKSPACE-COUNT and STATE-FILE have the same meaning as in MAKE-COPPICE.  When
STATE-FILE is non-NIL and holds a state this build understands, each output shows the
workspace it was showing when the file was written.  Makes COMPOSITOR *COMPOSITOR*
and returns it."
  (let ((output (make-coppice-output :name "output-1" :width width :height height
                                     :workspace-count workspace-count)))
    (setf (compositor-outputs compositor) (list output)
          (focused-output compositor) output
          (compositor-state-file compositor) state-file)
    (when state-file
      (restore-state compositor))
    (install-keybindings compositor)
    (setf *compositor* compositor)))

(defun make-coppice (&key (width 1280) (height 800) (scale 1) (workspace-count 9)
                          (background #xFF000000)
                          (display-name "coppice-1")
                          (runtime-dir (uiop:getenv "XDG_RUNTIME_DIR"))
                          (renderer nil)
                          (scanout-formats nil)
                          (scanout-device nil)
                          (main-device nil)
                          (state-file nil))
  "A coppice compositor with one output and WORKSPACE-COUNT workspaces.

WIDTH and HEIGHT are the output's size in layout coordinates and default to 1280 by
800.  SCALE is device pixels per layout coordinate.  BACKGROUND is the premultiplied
0xAARRGGBB colour the screen is cleared to.  DISPLAY-NAME defaults to \"coppice-1\"
rather than wayland-0, because a compositor is commonly started inside another
session whose socket already owns wayland-0; RUNTIME-DIR defaults to
$XDG_RUNTIME_DIR, and RENDERER defaults to the reference renderer.

SCANOUT-FORMATS, SCANOUT-DEVICE and MAIN-DEVICE describe the primary plane and the
GPU when a session has them; a session that renders into memory passes none of them.
STATE-FILE is where the current workspace is remembered, and NIL keeps a session from
touching the disk.

Installs the default keybindings and makes the new compositor *COMPOSITOR*.  Returns
the compositor."
  (initialize-coppice
   (cf:make-headless-compositor
    :width width :height height :scale scale
    :background background
    :display-name display-name
    :runtime-dir (or runtime-dir (uiop:getenv "XDG_RUNTIME_DIR"))
    :renderer renderer
    :scanout-formats scanout-formats
    :scanout-device scanout-device
    :main-device main-device
    :compositor-class 'coppice-compositor)
   :width width :height height :workspace-count workspace-count :state-file state-file))

;;; ---------------------------------------------------------------------------
;;; Queries
;;; ---------------------------------------------------------------------------

(defun current-workspace (&optional (compositor *compositor*)
                                    (output (focused-output compositor)))
  "The workspace OUTPUT is showing, or NIL when the output has none.

COMPOSITOR defaults to *COMPOSITOR* and OUTPUT to its focused output, so
(CURRENT-WORKSPACE) answers for the running session."
  (and output (output-current-workspace output)))

(defun workspaces (&optional (compositor *compositor*))
  "The workspaces of COMPOSITOR's focused output, in order.

COMPOSITOR defaults to *COMPOSITOR*.  Returns a list of WORKSPACE objects; a caller
that wants names maps WORKSPACE-NAME over it."
  (let ((output (and compositor (focused-output compositor))))
    (and output (coerce (output-workspaces output) 'list))))

(defun workspace-named (name &optional (compositor *compositor*))
  "The workspace of COMPOSITOR's focused output called NAME, or NIL.

NAME is matched as a string, so both \"2\" and a symbol with that name work.  Returns
the WORKSPACE, or NIL when no workspace on that output has this name."
  (find (string name) (workspaces compositor)
        :key #'workspace-name :test #'string=))

;;; ---------------------------------------------------------------------------
;;; Placement
;;; ---------------------------------------------------------------------------

(defun live-window-p (window)
  "True when WINDOW is a surface that is still alive and mapped."
  (and window
       (not (srv:resource-destroyed-p window))
       (srv:surface-mapped-p window)))

(defun show-workspace (workspace visible)
  "Show or hide every window of WORKSPACE.

VISIBLE is true to show the windows and NIL to hide them.  Visibility is the scene
node's, so a hidden workspace keeps its windows, their state and their focus history
without drawing them.  Returns WORKSPACE."
  (dolist (window (workspace-windows workspace))
    (let ((node (cf:surface-scene-node window)))
      (when node
        (setf (scene:node-visible-p node) (and visible t)))))
  workspace)

;;; ---------------------------------------------------------------------------
;;; Remembered state
;;; ---------------------------------------------------------------------------

(defun compositor-state (compositor)
  "COMPOSITOR's state as a plist the state file can write.

Each output contributes its name and the name of the workspace it is showing, so a
restart can show the same workspaces again.  Returns the plist."
  (make-state
   :outputs (loop for output in (compositor-outputs compositor)
                  for workspace = (output-current-workspace output)
                  collect (list (output-name output)
                                (or (and workspace (workspace-name workspace)) "")))))

(defun save-state (&optional (compositor *compositor*) path)
  "Write COMPOSITOR's state to PATH, or to its STATE-FILE, and return the path.

COMPOSITOR defaults to *COMPOSITOR*.  PATH defaults to the compositor's STATE-FILE;
when neither is set, nothing is written and the answer is NIL, which is what a test
session or a session started without a state file wants.  Signals an error when the
write fails; callers that must not stop for a disk problem ignore it."
  (let ((path (or path (and compositor (compositor-state-file compositor)))))
    (when path
      (write-state path (compositor-state compositor)))))

(defun restore-state (&optional (compositor *compositor*) state)
  "Show the workspaces COMPOSITOR's state file records and return COMPOSITOR.

STATE defaults to the result of reading the compositor's STATE-FILE.  An output whose
recorded workspace no longer exists keeps the workspace it has, because a renamed or
removed workspace is not a reason to refuse to start."
  (let ((state (or state
                   (and compositor
                        (compositor-state-file compositor)
                        (read-state (compositor-state-file compositor))))))
    (when state
      (dolist (output (compositor-outputs compositor))
        (let ((name (state-output-workspace state (output-name output))))
          (when name
            (let ((workspace (find name (coerce (output-workspaces output) 'list)
                                   :key #'workspace-name :test #'string=)))
              (when (and workspace (not (eq workspace (output-current-workspace output))))
                (show-workspace (output-current-workspace output) nil)
                (setf (output-current-workspace output) workspace)
                (show-workspace workspace t)))))))
    compositor))

(defun apply-layout (&optional (compositor *compositor*))
  "Give every output's current workspace its layout at the output's size.

COMPOSITOR defaults to *COMPOSITOR*.  Windows move at once and clients are asked for
their slots' sizes; the frame is requested so the new geometry is drawn even though
no client committed anything.  Returns COMPOSITOR."
  (dolist (output (compositor-outputs compositor))
    (let ((workspace (output-current-workspace output)))
      (when workspace
        (apply-workspace-layout workspace (output-width output) (output-height output)))))
  (cf:request-frame compositor)
  compositor)

(defun sync-output-size (&optional (compositor *compositor*))
  "Give the focused output the compositor's current size, and report a change.

A nested session's window can be resized by its parent, and the framework updates the
compositor's size while the output's cached layout size stays where it was.  This
copies the new size to the output and returns true when it changed, so the caller can
lay the workspace out again."
  (let ((output (focused-output compositor)))
    (when output
      (let ((width (cf:compositor-width compositor))
            (height (cf:compositor-height compositor)))
        (unless (and (= width (output-width output))
                     (= height (output-height output)))
          (setf (output-width output) width
                (output-height output) height)
          t)))))

(defun switch-workspace (target &optional (compositor *compositor*))
  "Show TARGET on COMPOSITOR's focused output and return the workspace.

TARGET is a WORKSPACE, a name or a symbol naming one, or a zero-based index into the
output's workspaces.  The windows of the workspace being left are hidden, the new ones are
shown and laid out, and the new workspace's remembered window takes the keyboard; an
empty workspace clears it.  Signals an error for a name or index that does not exist,
because a binding or a script that asks for workspace 12 on a nine-workspace output
has made a mistake worth hearing about."
  (let* ((output (focused-output compositor))
         (old (output-current-workspace output))
         (new (etypecase target
                (workspace target)
                (integer (or (and (<= 0 target (1- (length (output-workspaces output))))
                                  (aref (output-workspaces output) target))
                             (error "no workspace at index ~D on ~A" target (output-name output))))
                (string (or (workspace-named target compositor)
                            (error "no workspace named ~S on ~A" target (output-name output))))
                (symbol (or (workspace-named (string target) compositor)
                            (error "no workspace named ~S on ~A" target (output-name output)))))))
    (unless (eq old new)
      (when old (show-workspace old nil))
      (setf (output-current-workspace output) new)
      (show-workspace new t)
      (apply-layout compositor)
      (let ((focus (or (workspace-focused new) (first (workspace-windows new)))))
        (cf:focus-surface compositor (and (live-window-p focus) focus)))
      (when (compositor-state-file compositor)
        (ignore-errors (save-state compositor))))
    new))

;;; ---------------------------------------------------------------------------
;;; Focus
;;; ---------------------------------------------------------------------------

(defun focus-window (&key (direction :next) (compositor *compositor*))
  "Focus the next or previous window of the current workspace and return it.

DIRECTION is :NEXT (the default) or :PREVIOUS and wraps at either end, so two keys
visit every window without a separate first or last command.  The window is raised
with its popups, takes the keyboard, and a frame is requested.  Returns the focused
window, or NIL when the workspace has none."
  (let* ((workspace (current-workspace compositor))
         (windows (and workspace
                       (remove-if-not #'live-window-p (workspace-windows workspace)))))
    (when windows
      (let* ((current (and workspace (workspace-focused workspace)))
             (index (or (position current windows :test #'eq) 0))
             (step (ecase direction (:next 1) (:previous -1)))
             (target (nth (mod (+ index step) (length windows)) windows)))
        (workspace-focus-window workspace target)
        (let ((node (cf:surface-scene-node target)))
          (when node (cf:raise-window-with-popups compositor node)))
        (cf:focus-surface compositor target)
        (cf:request-frame compositor)
        target))))

(defun focus-next-window (&optional (compositor *compositor*))
  "Focus the next window of the current workspace and return it.

COMPOSITOR defaults to *COMPOSITOR*.  This is the command a binding calls; it is the
same path as FOCUS-WINDOW with :DIRECTION :NEXT."
  (focus-window :direction :next :compositor compositor))

(defun focus-previous-window (&optional (compositor *compositor*))
  "Focus the previous window of the current workspace and return it.

COMPOSITOR defaults to *COMPOSITOR*.  This is the command a binding calls; it is the
same path as FOCUS-WINDOW with :DIRECTION :PREVIOUS."
  (focus-window :direction :previous :compositor compositor))

(defun quit (&optional (compositor *compositor*))
  "Ask COMPOSITOR to stop at the end of the current cycle.

COMPOSITOR defaults to *COMPOSITOR*.  Returns true: the stop is a request queued for
the reactor, not a synchronous teardown, so the loop unwinds through the same path a
signal takes."
  (when compositor
    (cf:stop-compositor compositor))
  t)

;;; ---------------------------------------------------------------------------
;;; Keys
;;; ---------------------------------------------------------------------------

(defun install-keybindings (compositor)
  "Install coppice's default bindings and return COMPOSITOR.

Alt+Escape stops the compositor.  Alt+j and Alt+k focus the next and previous window.
Alt along with a digit from 1 to 9 shows that workspace.  The workspace bindings stop
at the number of workspaces the output actually has, so a key that would name a
workspace nobody created is never bound."
  (cf:add-keybinding compositor "Escape"
                     (lambda () (cf:stop-compositor compositor))
                     :modifiers input:+modifier-mod1+
                     :description "quit")
  (cf:add-keybinding compositor "j"
                     (lambda () (focus-window :direction :next :compositor compositor))
                     :modifiers input:+modifier-mod1+
                     :description "focus next window")
  (cf:add-keybinding compositor "k"
                     (lambda () (focus-window :direction :previous :compositor compositor))
                     :modifiers input:+modifier-mod1+
                     :description "focus previous window")
  (loop for index below (length (output-workspaces (focused-output compositor)))
        for key = (format nil "~D" (1+ index))
        do (let ((index index))
             (cf:add-keybinding compositor key
                                (lambda ()
                                  (switch-workspace index compositor))
                                :modifiers input:+modifier-mod1+
                                :description (format nil "workspace ~D" (1+ index)))))
  compositor)

;;; ---------------------------------------------------------------------------
;;; The loop
;;; ---------------------------------------------------------------------------

(defun prune-workspaces (&optional (compositor *compositor*))
  "Drop windows that have been destroyed or unmapped from every workspace.

The framework prunes its scene during the render pass, so a closed window is gone
from the draw list but still in the workspace that placed it.  This is the matching
half: a workspace that remembered a dead surface would keep a slot for it, and the
layout would leave a hole where a window used to be.  Returns true when something was
removed."
  (let ((removed nil))
    (dolist (output (compositor-outputs compositor))
      (dolist (workspace (coerce (output-workspaces output) 'list))
        (dolist (window (copy-list (workspace-windows workspace)))
          (unless (live-window-p window)
            (workspace-remove-window workspace window)
            (setf removed t)))))
    removed))

;;; ---------------------------------------------------------------------------
;;; The framework's placement question
;;; ---------------------------------------------------------------------------

(defmethod cf:on-new-toplevel ((compositor coppice-compositor) surface)
  "Put a newly mapped window at the end of the current workspace.

The window joins the focused output's current workspace, which lays it out at once;
it is raised, takes the keyboard, and a frame is requested.  Returns its scene node.
A window that maps while its workspace is hidden is placed by that workspace when it
is next shown; the current one is the common case and the only one this policy
chooses."
  (let ((node (call-next-method))
        (workspace (current-workspace compositor)))
    (when workspace
      (workspace-add-window workspace surface)
      (apply-layout compositor)
      (setf (scene:node-visible-p node) t)
      (cf:raise-window-with-popups compositor node)
      (cf:focus-surface compositor surface)
      (cf:request-frame compositor))
    node))
