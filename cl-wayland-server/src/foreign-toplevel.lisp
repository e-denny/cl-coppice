;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; wlr-foreign-toplevel-management version 3 on the server side:
;;;; zwlr_foreign_toplevel_manager_v1 and zwlr_foreign_toplevel_handle_v1.
;;;;
;;;; This is the protocol a taskbar, a dock or a window switcher uses to see the
;;;; session's windows and to ask the compositor to do something with one.  The
;;;; protocol layer owns the objects and the property events; which windows exist
;;;; is the compositor's statement, made through ANNOUNCE-FOREIGN-TOPLEVEL and
;;;; WITHDRAW-FOREIGN-TOPLEVEL, and what a request means -- activate, close,
;;;; maximize, minimize, fullscreen -- is policy, so each one is a hook.
;;;;
;;;; Titles and application ids are pure protocol data and are sent from the
;;;; xdg_toplevel requests that set them, so a taskbar sees a rename without the
;;;; compositor having to notice.  The state array is a compositor statement
;;;; (activated, fullscreen, maximized, minimized) and is recomputed from the
;;;; toplevel's own slots; a notification that changes nothing sends nothing.
;;;;
;;;; A handle is a server-allocated object (the `toplevel' event carries its id)
;;;; and it outlives its window: when the window goes away the handle is sent
;;;; closed and becomes inert, with only destroy left legal, until the client
;;;; releases it.

(in-package #:wayland.server)

(defconstant +foreign-toplevel-version+ 3
  "The newest zwlr_foreign_toplevel_manager_v1 version implemented.

Version 2 added set_fullscreen, unset_fullscreen and the fullscreen state;
version 3 added the parent event.  Both are implemented, so 3 promises nothing
that is not sent.")

;;; ---------------------------------------------------------------------------
;;; What a compositor knows and the server does not
;;; ---------------------------------------------------------------------------

(defgeneric foreign-toplevel-outputs (toplevel client)
  (:documentation
   "The wl_output resources CLIENT has bound that TOPLEVEL is shown on.

CLIENT is the taskbar's connection, which may have bound no output at all: the
events can only name objects that client owns, so an output it never bound is
simply not announced.  The default answers NIL, which is the answer for a server
that has no outputs; a compositor with an output map specialises it.  The default is not
specialised on xdg-toplevel, so a compositor's method for that class is a method of
its own rather than a replacement for this one.")
  (:method (toplevel client)
    (declare (ignore toplevel client))
    nil))

(defgeneric foreign-toplevel-activate-requested (toplevel seat)
  (:documentation
   "A taskbar asked for TOPLEVEL to be activated on SEAT.

SEAT is the seat the request named, or NIL when it named none.  A compositor
answers by showing the window -- switching to its workspace or group -- and
giving it focus.  The default does nothing and logs it, which is the honest
answer for a server with no windows to show.")
  (:method (toplevel seat)
    (declare (ignore seat))
    (log-message :debug "toplevel ~D: activation asked, but this server has no policy"
                 (resource-id toplevel))
    nil))

(defgeneric foreign-toplevel-maximize-requested (toplevel maximize-p)
  (:documentation
   "A taskbar asked for TOPLEVEL to be MAXIMIZE-P (true) or restored.

The default does nothing and logs it: this server has no maximized layout, and
claiming a state it cannot configure would be a lie to the taskbar and to the
client.  A compositor with a maximized layout specialises this and calls
NOTIFY-FOREIGN-TOPLEVEL-STATE afterwards.")
  (:method (toplevel maximize-p)
    (log-message :debug "toplevel ~D: maximize ~:[off~;on~] asked, no layout for it"
                 (resource-id toplevel) maximize-p)
    nil))

(defgeneric foreign-toplevel-minimize-requested (toplevel minimize-p)
  (:documentation
   "A taskbar asked for TOPLEVEL to be MINIMIZE-P (true) or restored.

The default does nothing and logs it, for the same reason the maximize hook
does: nothing in this server hides a window yet.  A compositor that can iconify
specialises this and calls NOTIFY-FOREIGN-TOPLEVEL-STATE afterwards.")
  (:method (toplevel minimize-p)
    (log-message :debug "toplevel ~D: minimize ~:[off~;on~] asked, no iconify policy"
                 (resource-id toplevel) minimize-p)
    nil))

;;; ---------------------------------------------------------------------------
;;; The global
;;; ---------------------------------------------------------------------------

(defun add-foreign-toplevel-manager-global (display
                                            &key (version +foreign-toplevel-version+))
  "Register zwlr_foreign_toplevel_manager_v1 on DISPLAY and return the GLOBAL.

VERSION is advertised to every client.  A client that binds it is sent one
`toplevel' event per window the compositor has already announced, with the
window's properties following in the same cycle."
  (add-global display
              :interface "zwlr_foreign_toplevel_manager_v1"
              :version version
              :resource-class 'zwlr-foreign-toplevel-manager-v1
              :bind (lambda (manager)
                      (setf (display-foreign-toplevel-managers display)
                            (append (display-foreign-toplevel-managers display)
                                    (list manager)))
                      (dolist (toplevel
                               (reverse (display-foreign-toplevel-toplevels
                                         display)))
                        (create-foreign-toplevel-handle manager toplevel)))))

;;; ---------------------------------------------------------------------------
;;; Announcing and withdrawing windows
;;; ---------------------------------------------------------------------------

(defun live-foreign-toplevel-managers (display)
  "DISPLAY's foreign-toplevel managers, with the destroyed ones dropped.

A manager is a client-chosen object with no destroy function, so a disconnected
client leaves one behind in the list; pruning here is what keeps an announcement
from walking a dead resource.  Returns the live list, which is also stored."
  (let ((live (remove-if #'resource-destroyed-p
                         (display-foreign-toplevel-managers display))))
    (setf (display-foreign-toplevel-managers display) live)
    live))

(defun announce-foreign-toplevel (display toplevel)
  "Tell every bound manager that TOPLEVEL is shown; return the handles made.

TOPLEVEL is an xdg_toplevel.  Announcing it twice is a no-op, so a compositor
may call this on every mapped commit.  Each manager gets a handle of its own,
with the window's title, application id, outputs, state and parent sent before
the first done."
  (unless (member toplevel (display-foreign-toplevel-toplevels display))
    (push toplevel (display-foreign-toplevel-toplevels display))
    (log-message :debug "toplevel ~D announced to ~D taskbar~:P"
                 (resource-id toplevel)
                 (length (live-foreign-toplevel-managers display)))
    (loop for manager in (live-foreign-toplevel-managers display)
          for handle = (create-foreign-toplevel-handle manager toplevel)
          when handle collect handle)))

(defun withdraw-foreign-toplevel (display toplevel)
  "Tell every manager that TOPLEVEL is gone; return the number of handles closed.

The handles stay alive and destroyable, as the protocol says, but they become
inert: everything but destroy is ignored until the client releases them."
  (setf (display-foreign-toplevel-toplevels display)
        (remove toplevel (display-foreign-toplevel-toplevels display)
                :test #'eq))
  (let ((count 0))
    (dolist (handle (copy-list (xdg-toplevel-foreign-handles toplevel)))
      (unless (resource-destroyed-p handle)
        (zwlr-foreign-toplevel-handle-v1.closed handle)
        (setf (zwlr-foreign-toplevel-handle-v1-toplevel handle) nil)
        (incf count)))
    (setf (xdg-toplevel-foreign-handles toplevel) nil)
    (when (plusp count)
      (log-message :debug "toplevel ~D withdrawn from ~D taskbar~:P"
                   (resource-id toplevel) count))
    count))

;;; ---------------------------------------------------------------------------
;;; Property notifications
;;; ---------------------------------------------------------------------------

(defun notify-foreign-toplevel-title (toplevel)
  "Send TOPLEVEL's title and a done to every handle, when one changed.

Called from the xdg_toplevel.set_title request, so a taskbar sees a rename
without the compositor having to notice it.  Returns the number of handles told."
  (send-foreign-toplevel-property toplevel
                                  (lambda (handle)
                                    (zwlr-foreign-toplevel-handle-v1.title
                                     handle (or (xdg-toplevel-title toplevel) "")))))

(defun notify-foreign-toplevel-app-id (toplevel)
  "Send TOPLEVEL's application id and a done to every handle.

Called from xdg_toplevel.set_app_id.  Returns the number of handles told."
  (send-foreign-toplevel-property
   toplevel
   (lambda (handle)
     (zwlr-foreign-toplevel-handle-v1.app-id
      handle (or (xdg-toplevel-app-id toplevel) "")))))

(defun notify-foreign-toplevel-parent (toplevel)
  "Send TOPLEVEL's parent, as a handle or nil, to every handle.

Called when xdg_toplevel.set_parent changes it.  A parent that has no handle in
the same manager is sent as nil: the taskbar can only be told about objects it
owns, and a window it does not know is not a parent it can show."
  (send-foreign-toplevel-property toplevel
                                  (lambda (handle)
                                    (zwlr-foreign-toplevel-handle-v1.parent
                                     handle (parent-handle-of handle)))))

(defun notify-foreign-toplevel-state (toplevel)
  "Send TOPLEVEL's state array and a done to every handle, when it changed.

The state is recomputed from what the compositor has configured -- activated,
fullscreen, maximized and minimized -- so a compositor calls this after a focus
change or a state change and pays nothing when the answer is the same as last
time.  Returns the number of handles told."
  (send-foreign-toplevel-property
   toplevel
   (lambda (handle)
     (let ((state (foreign-toplevel-state handle)))
       (unless (equal state (zwlr-foreign-toplevel-handle-v1-state handle))
         (setf (zwlr-foreign-toplevel-handle-v1-state handle) state)
         (zwlr-foreign-toplevel-handle-v1.state handle
                                                (foreign-toplevel-state-array state)))))))

(defun send-foreign-toplevel-property (toplevel sender)
  "Call SENDER with each live handle of TOPLEVEL, then send done; return the count.

TOPLEVEL is the xdg_toplevel and SENDER a function of one handle that sends the
property events.  A handle whose window is gone is skipped, and so is a destroyed
one.  The done that follows is the protocol's atomicity boundary: a taskbar
applies a whole change or none of it."
  (let ((told 0))
    (dolist (handle (copy-list (xdg-toplevel-foreign-handles toplevel)))
      (when (and (eq toplevel (zwlr-foreign-toplevel-handle-v1-toplevel handle))
                 (not (resource-destroyed-p handle)))
        (funcall sender handle)
        (zwlr-foreign-toplevel-handle-v1.done handle)
        (incf told)))
    told))

;;; ---------------------------------------------------------------------------
;;; Handles
;;; ---------------------------------------------------------------------------

(defun create-foreign-toplevel-handle (manager toplevel)
  "Make MANAGER's handle for TOPLEVEL, send its properties, and return it.

The handle is a server-allocated object: the `toplevel' event carries its id, so
the client learns it rather than choosing it.  Its initial events are title,
application id, the outputs the taskbar's client has bound, state, parent and
done, in that order, and nothing is sent on a finished manager."
  (when (and manager (not (resource-destroyed-p manager)))
    (let* ((client (resource-client manager))
           (handle (make-resource client
                                  (allocate-server-id (client-objects client))
                                  (resolve-interface
                                   "zwlr_foreign_toplevel_handle_v1")
                                  :version (resource-version manager)
                                  :class 'zwlr-foreign-toplevel-handle-v1
                                  :destroy-function
                                  #'destroy-foreign-toplevel-handle)))
      (setf (zwlr-foreign-toplevel-handle-v1-manager handle) manager
            (zwlr-foreign-toplevel-handle-v1-toplevel handle) toplevel)
      (push handle (zwlr-foreign-toplevel-manager-v1-handles manager))
      (push handle (xdg-toplevel-foreign-handles toplevel))
      (zwlr-foreign-toplevel-manager-v1.toplevel manager handle)
      (zwlr-foreign-toplevel-handle-v1.title handle (or (xdg-toplevel-title toplevel) ""))
      (zwlr-foreign-toplevel-handle-v1.app-id
       handle (or (xdg-toplevel-app-id toplevel) ""))
      (dolist (output (foreign-toplevel-outputs toplevel client))
        (unless (resource-destroyed-p output)
          (zwlr-foreign-toplevel-handle-v1.output-enter handle output)))
      (let ((state (foreign-toplevel-state handle)))
        (setf (zwlr-foreign-toplevel-handle-v1-state handle) state)
        (zwlr-foreign-toplevel-handle-v1.state handle
                                               (foreign-toplevel-state-array state)))
      (zwlr-foreign-toplevel-handle-v1.parent handle (parent-handle-of handle))
      (zwlr-foreign-toplevel-handle-v1.done handle)
      handle)))

(defun destroy-foreign-toplevel-handle (handle)
  "HANDLE's client is gone or destroying it: unlink it from manager and window.

The window may already be gone, which is why both links are cleared defensively.
Returns NIL."
  (let ((manager (zwlr-foreign-toplevel-handle-v1-manager handle)))
    (when manager
      (setf (zwlr-foreign-toplevel-manager-v1-handles manager)
            (remove handle (zwlr-foreign-toplevel-manager-v1-handles manager)
                    :test #'eq))
      (setf (zwlr-foreign-toplevel-handle-v1-manager handle) nil)))
  (let ((toplevel (zwlr-foreign-toplevel-handle-v1-toplevel handle)))
    (when toplevel
      (setf (xdg-toplevel-foreign-handles toplevel)
            (remove handle (xdg-toplevel-foreign-handles toplevel) :test #'eq))
      (setf (zwlr-foreign-toplevel-handle-v1-toplevel handle) nil)))
  nil)

(defun parent-handle-of (handle)
  "The handle that names HANDLE's toplevel's parent to the same manager, or NIL.

The parent is only nameable if the same taskbar has a handle for it; a window the
client was never told about is indistinguishable from one with no parent."
  (let* ((toplevel (zwlr-foreign-toplevel-handle-v1-toplevel handle))
         (parent (and toplevel (xdg-toplevel-parent toplevel)))
         (manager (zwlr-foreign-toplevel-handle-v1-manager handle)))
    (and parent manager
         (find parent (zwlr-foreign-toplevel-manager-v1-handles manager)
               :key #'zwlr-foreign-toplevel-handle-v1-toplevel
               :test #'eq))))

(defun foreign-toplevel-state (handle)
  "The state values HANDLE's toplevel has, as a list of numbers.

The order is the protocol's enum order, which is also what a taskbar expects to
see; a handle older than the fullscreen entry simply never includes it.  Returns
the list, empty for a window in no state."
  (let ((toplevel (zwlr-foreign-toplevel-handle-v1-toplevel handle))
        (version (resource-version handle)))
    (if (null toplevel)
        nil
        (remove nil
                (list (when (xdg-toplevel-maximized-p toplevel)
                        +zwlr-foreign-toplevel-handle-v1-state-maximized+)
                      (when (xdg-toplevel-minimized-p toplevel)
                        +zwlr-foreign-toplevel-handle-v1-state-minimized+)
                      (when (xdg-toplevel-activated-p toplevel)
                        +zwlr-foreign-toplevel-handle-v1-state-activated+)
                      (when (and (>= version 2) (xdg-toplevel-fullscreen-p toplevel))
                        +zwlr-foreign-toplevel-handle-v1-state-fullscreen+))))))

(defun foreign-toplevel-state-array (state)
  "STATE, a list of enum values, as the little-endian octet array the wire wants.

The `state' event carries an array of uint32s, and our array type is a vector of
octets, so the numbers are written four bytes at a time."
  (let ((octets (make-array (* 4 (length state)) :element-type '(unsigned-byte 8)))
        (position 0))
    (dolist (value state octets)
      (setf (aref octets position) (ldb (byte 8 0) value)
            (aref octets (+ position 1)) (ldb (byte 8 8) value)
            (aref octets (+ position 2)) (ldb (byte 8 16) value)
            (aref octets (+ position 3)) (ldb (byte 8 24) value))
      (incf position 4))))

;;; ---------------------------------------------------------------------------
;;; The manager's requests
;;; ---------------------------------------------------------------------------

(defmethod zwlr-foreign-toplevel-manager-v1.stop
    ((manager zwlr-foreign-toplevel-manager-v1))
  "Stop sending events to MANAGER: send finished and destroy the object.

The protocol makes finished a destructor, so the manager becomes unusable and the
client must not send another request on it.  Returns the value of DESTROY-RESOURCE."
  (zwlr-foreign-toplevel-manager-v1.finished manager)
  (setf (display-foreign-toplevel-managers
         (client-display (resource-client manager)))
        (remove manager
                (display-foreign-toplevel-managers
                 (client-display (resource-client manager)))
                :test #'eq))
  (destroy-resource manager))

;;; ---------------------------------------------------------------------------
;;; The handle's requests
;;; ---------------------------------------------------------------------------

(defun handle-toplevel (handle)
  "HANDLE's window, or NIL once the window is gone and the handle is inert."
  (zwlr-foreign-toplevel-handle-v1-toplevel handle))

(defmethod zwlr-foreign-toplevel-handle-v1.activate
    ((handle zwlr-foreign-toplevel-handle-v1) seat)
  "A taskbar asked for this window to be activated on SEAT.

SEAT may be nil, and a seat the taskbar did not bind is an invalid object.  A
handle whose window is gone ignores the request.  Returns the value of
FOREIGN-TOPLEVEL-ACTIVATE-REQUESTED."
  (let ((toplevel (handle-toplevel handle)))
    (when (and seat (not (typep seat 'seat-resource)))
      (protocol-error (resource-client handle) (resource-id handle)
                      +error-invalid-object+
                      "activate needs a wl_seat from this connection"))
    (when toplevel
      (foreign-toplevel-activate-requested
       toplevel (and seat (seat-resource-seat seat))))))

(defmethod zwlr-foreign-toplevel-handle-v1.close
    ((handle zwlr-foreign-toplevel-handle-v1))
  "A taskbar asked for this window to close: send xdg_toplevel.close.

The client may refuse, so the window stays until its surface goes away and the
handle is sent closed.  Returns true when the event was sent."
  (let ((toplevel (handle-toplevel handle)))
    (and toplevel (close-toplevel toplevel))))

(defmethod zwlr-foreign-toplevel-handle-v1.set-maximized
    ((handle zwlr-foreign-toplevel-handle-v1))
  "A taskbar asked for this window to be maximized.  Returns the policy's answer."
  (let ((toplevel (handle-toplevel handle)))
    (when toplevel (foreign-toplevel-maximize-requested toplevel t))))

(defmethod zwlr-foreign-toplevel-handle-v1.unset-maximized
    ((handle zwlr-foreign-toplevel-handle-v1))
  "A taskbar asked for this window to leave maximized.  Returns the policy's answer."
  (let ((toplevel (handle-toplevel handle)))
    (when toplevel (foreign-toplevel-maximize-requested toplevel nil))))

(defmethod zwlr-foreign-toplevel-handle-v1.set-minimized
    ((handle zwlr-foreign-toplevel-handle-v1))
  "A taskbar asked for this window to be minimized.  Returns the policy's answer."
  (let ((toplevel (handle-toplevel handle)))
    (when toplevel (foreign-toplevel-minimize-requested toplevel t))))

(defmethod zwlr-foreign-toplevel-handle-v1.unset-minimized
    ((handle zwlr-foreign-toplevel-handle-v1))
  "A taskbar asked for this window to leave minimized.  Returns the policy's answer."
  (let ((toplevel (handle-toplevel handle)))
    (when toplevel (foreign-toplevel-minimize-requested toplevel nil))))

(defmethod zwlr-foreign-toplevel-handle-v1.set-fullscreen
    ((handle zwlr-foreign-toplevel-handle-v1) output)
  "A taskbar asked for this window to be fullscreen on OUTPUT, when it names one.

The state change and the configure are the xdg-shell machinery's, so this asks
the same hook a client's own set_fullscreen does: the compositor places the
window and the protocol layer configures it.  Returns the hook's answer, or NIL
for an inert handle."
  (let* ((toplevel (handle-toplevel handle))
         (surface (and toplevel (toplevel-surface toplevel))))
    (when (and output (not (typep output 'output)))
      (protocol-error (resource-client handle) (resource-id handle)
                      +error-invalid-object+
                      "set_fullscreen needs a wl_output from this connection"))
    (when (and toplevel surface)
      (toplevel-fullscreen-requested surface toplevel output))))

(defmethod zwlr-foreign-toplevel-handle-v1.unset-fullscreen
    ((handle zwlr-foreign-toplevel-handle-v1))
  "A taskbar asked for this window to leave fullscreen.

The configure is the protocol layer's, as for the client's own request, and the
compositor hook puts the window back where it was.  Returns the hook's answer, or
NIL when the window was not fullscreen."
  (let* ((toplevel (handle-toplevel handle))
         (surface (and toplevel (toplevel-surface toplevel))))
    (when (and toplevel surface (unset-toplevel-fullscreen toplevel))
      (toplevel-fullscreen-ended surface toplevel))))

(defmethod zwlr-foreign-toplevel-handle-v1.set-rectangle
    ((handle zwlr-foreign-toplevel-handle-v1) surface x y width height)
  "Record the rectangle a taskbar says represents this window.

SURFACE must be the window's own surface, and WIDTH and HEIGHT must not be
negative; anything else is invalid_rectangle.  A zero width and height clears
the rectangle.  The compositor does not use it yet -- it is a hint for
minimizing and for icon placement -- but refusing a malformed one is the
protocol's rule.  Returns the rectangle, or NIL."
  (let* ((client (resource-client handle))
         (toplevel (handle-toplevel handle)))
    (unless (and (typep surface 'surface)
                 (eq client (resource-client surface))
                 (or (null toplevel)
                     (eq surface (toplevel-surface toplevel)))
                 (not (minusp width))
                 (not (minusp height)))
      (protocol-error client (resource-id handle)
                      +zwlr-foreign-toplevel-handle-v1-error-invalid-rectangle+
                      "the rectangle names another surface or a negative size"))
    (setf (zwlr-foreign-toplevel-handle-v1-rectangle handle)
          (unless (and (zerop width) (zerop height))
            (list x y width height)))))

(defmethod zwlr-foreign-toplevel-handle-v1.destroy
    ((handle zwlr-foreign-toplevel-handle-v1))
  "Destroy HANDLE, whether its window is alive or not."
  (destroy-resource handle))
