;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Globals: the interfaces this compositor offers to every client, and the
;;;; bookkeeping behind a bind.
;;;;
;;;; A global is a name (a small integer the server picks), an interface name, a
;;;; version, and optionally a function that sends the interface's initial
;;;; events once a client binds it (docs/protocol-layer.md §5).  The globals of
;;;; a display sit in DISPLAY-GLOBALS in registration order, and each one is
;;;; announced to every connected wl_registry.
;;;;
;;;; One ordering rule matters to clients: everything a client is entitled to
;;;; know is queued before the wl_callback.done that answers its next sync.
;;;; Events are appended to a client's out buffer as they are produced, and done
;;;; is queued when the batch ends, so an announcement made in between reaches
;;;; the registry first.  Announcements are therefore queued at the point of
;;;; registration, with no deferral.

(in-package #:wayland.server)

(defun find-global (display name)
  "Return the global of DISPLAY registered as NAME, or NIL if there is none.

NAME is the small integer a client passes to wl_registry.bind, not the interface
string; match on GLOBAL-INTERFACE for that."
  (find name (display-globals display) :key #'global-name))

(defun check-global (interface version)
  "Return the schema of INTERFACE after checking that this image can serve it.

Signals SERVER-ERROR when the image holds no schema for INTERFACE, and when
VERSION falls outside 1..the schema's version.  The check belongs at
registration time: a global whose interface the server cannot decode would
otherwise fail at the client's first request, the worst place to find out."
  (let ((schema (handler-case (resolve-interface interface)
                  (error () nil))))
    (unless schema
      (error 'server-error
             :detail (format nil "cannot offer ~A: this image has no schema for it"
                             interface)))
    (unless (<= 1 version (interface-version schema))
      (error 'server-error
             :detail (format nil "cannot offer ~A at version ~D; the schema knows 1..~D"
                             interface version (interface-version schema))))
    schema))

(defun add-global (display &key interface version
                                (resource-class 'resource) bind data)
  "Register a global on DISPLAY and announce it to every connected registry.

INTERFACE is the wire name a client binds, such as wl_compositor, and VERSION is
the highest version offered; CHECK-GLOBAL confirms that this image has the
schema and that VERSION is within it.  RESOURCE-CLASS defaults to RESOURCE and
is the class instantiated when a client binds.  BIND is a function of the new
resource, called right after allocation, and is where the interface's initial
events go.  DATA is the compositor's own slot for whatever state the global
needs.

The name comes from DISPLAY-NEXT-GLOBAL-NAME and bumps it.  Returns the new
GLOBAL.  The announcement is queued at once, in registration order, so a client
that has not yet synced sees it before its callback fires."
  (check-global interface version)
  (let ((global (make-instance 'global
                               :name (display-next-global-name display)
                               :interface interface
                               :version version
                               :resource-class resource-class
                               :bind bind
                               :data data)))
    (incf (display-next-global-name display))
    (setf (display-globals display)
          (append (display-globals display) (list global)))
    (dolist (client (display-clients display))
      (dolist (registry (client-registries client))
        (wl-registry.global registry
                            (global-name global)
                            (global-interface global)
                            (global-version global))))
    global))

(defun remove-global (display global)
  "Remove GLOBAL from DISPLAY and tell every connected registry that it is gone.

Each connected wl_registry receives a wl_registry.global-remove carrying the
global's name.  Clients that already bound the interface keep their resources;
removal only stops further binds of that name.  Returns GLOBAL.  GLOBAL need
not be registered on DISPLAY, in which case the list is unchanged and the
removal is still announced."
  (setf (display-globals display) (remove global (display-globals display)))
  (dolist (client (display-clients display))
    (dolist (registry (client-registries client))
      (wl-registry.global-remove registry (global-name global))))
  global)
