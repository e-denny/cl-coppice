;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; wl_subcompositor and wl_subsurface: one surface placed inside another.
;;;;
;;;; A sub-surface is a wl_surface with a role: it belongs to a parent surface, sits
;;;; at a position in the parent's coordinates, and has a place in the parent's
;;;; stacking order.  What makes it worth an interface rather than a slot is the
;;;; commit rule.  A sub-surface that *behaves as synchronized* -- its own mode is
;;;; synchronization, or its parent behaves that way -- does not apply its own
;;;; commit: the state waits for the parent's commit.  That is what lets a client
;;;; draw a video frame into one surface and have it appear in step with the window
;;;; around it rather than a frame ahead.
;;;;
;;;; This file caches by leaving the surface's pending state where it is and
;;;; recording that a commit is waiting.  wl_surface's pending/current pair is the
;;;; buffer, and the sub-surface adds a note saying "apply this with the parent".
;;;; Applying is then APPLY-SURFACE-COMMIT, the same function a normal commit uses,
;;;; so the framework sees the child's commit exactly as it sees any other: damage,
;;;; a node, a frame request.
;;;;
;;;; Position and stacking are the other half.  SET_POSITION, PLACE_ABOVE and
;;;; PLACE_BELOW are requests on the child that write *the parent's* pending state,
;;;; so they are held in SURFACE-PENDING-SUBSURFACES-BELOW/-ABOVE and a pending
;;;; position per child, seeded when the first request in a commit cycle writes
;;;; them and made current by the parent's commit.  A sub-surface is added at the
;;;; parent's next commit for the same reason, and destroyed immediately.

(in-package #:wayland.server)

(defconstant +subcompositor-version+ 1
  "The only wl_subcompositor version there has been.")

;;; ---------------------------------------------------------------------------
;;; The global and the manager
;;; ---------------------------------------------------------------------------

(defun add-subcompositor-global (display &key (version +subcompositor-version+))
  "Register wl_subcompositor on DISPLAY and return the GLOBAL.

VERSION defaults to the only version there is.  The framework advertises it beside
wl_compositor, because a client that wants sub-surfaces binds both."
  (add-global display
              :interface "wl_subcompositor"
              :version version
              :resource-class 'subcompositor))

(defmethod wl-subcompositor.destroy ((subcompositor subcompositor))
  "Destroy SUBCOMPOSITOR; the sub-surfaces it made stay alive, as the spec says."
  (destroy-resource subcompositor))

(defmethod wl-subcompositor.get-subsurface ((subcompositor subcompositor)
                                            surface parent)
  "Give SURFACE the sub-surface role under PARENT, and return the new object.

SURFACE and PARENT must be live wl_surfaces of this connection.  SURFACE must not
already have a role -- a shell role or an existing wl_subsurface -- which is
bad_surface, and PARENT must not be SURFACE or one of its descendants, which is
bad_parent.  The association becomes visible at PARENT's next commit; the position
starts at (0, 0) and the mode starts synchronized, as the protocol says."
  (let ((client (resource-client subcompositor)))
    (unless (and (typep surface 'surface)
                 (eq client (resource-client surface))
                 (not (resource-destroyed-p surface)))
      (protocol-error client (resource-id subcompositor)
                      +wl-subcompositor-error-bad-surface+
                      "get_subsurface needs a live wl_surface from this connection"))
    (unless (and (typep parent 'surface)
                 (eq client (resource-client parent))
                 (not (resource-destroyed-p parent)))
      (protocol-error client (resource-id subcompositor)
                      +wl-subcompositor-error-bad-parent+
                      "the parent must be a live wl_surface from this connection"))
    (when (or (eq surface parent) (surface-ancestor-p surface parent))
      (protocol-error client (resource-id subcompositor)
                      +wl-subcompositor-error-bad-parent+
                      "wl_surface ~D is the same as, or below, its parent ~D"
                      (resource-id surface) (resource-id parent)))
    (when (or (surface-shell-surface surface) (surface-subsurface surface))
      (protocol-error client (resource-id subcompositor)
                      +wl-subcompositor-error-bad-surface+
                      "wl_surface ~D already has a role" (resource-id surface)))
    (let ((subsurface (allocate-resource client
                                         (resolve-interface "wl_subsurface")
                                         :version (resource-version subcompositor)
                                         :class 'subsurface
                                         :destroy-function #'destroy-subsurface)))
      (setf (subsurface-surface subsurface) surface
            (subsurface-parent subsurface) parent
            (surface-subsurface surface) subsurface)
      ;; A new sub-surface is top-most among its siblings and above its parent,
      ;; which is the protocol's initial stacking, so the addition itself is a
      ;; pending change on the parent rather than an immediate link.
      (note-subsurface-pending parent)
      (setf (surface-pending-subsurfaces-above parent)
            (append (surface-pending-subsurfaces-above parent) (list subsurface)))
      (log-message :debug "client ~D: subsurface ~D for wl_surface ~D under ~D"
                   (client-id client) (resource-id subsurface)
                   (resource-id surface) (resource-id parent))
      subsurface)))

(defun surface-ancestor-p (ancestor surface)
  "True when SURFACE has ANCESTOR above it in the sub-surface tree.

The parent chain is followed through the wl_subsurface objects, so a cycle that a
client tried to build is caught before it exists.  A surface with no sub-surface
parent has no ancestors.  Returns a boolean."
  (loop for current = surface then parent
        for subsurface = (and current (surface-subsurface current))
        for parent = (and subsurface (subsurface-parent subsurface))
        while parent
        thereis (eq parent ancestor)))

;;; ---------------------------------------------------------------------------
;;; The sub-surface
;;; ---------------------------------------------------------------------------

(defun note-subsurface-pending (parent)
  "Seed PARENT's pending sub-surface state from the state its last commit made current.

The protocol double-buffers SET_POSITION, PLACE_ABOVE and PLACE_BELOW on the parent,
so a request changes one entry and leaves the rest as they were.  Copying the two
lists and every child's position once per commit cycle is what makes a sequence of
requests compose instead of each one starting from the committed order.  Returns
PARENT."
  (unless (surface-subsurfaces-pending-p parent)
    (setf (surface-pending-subsurfaces-below parent)
          (copy-list (surface-subsurfaces-below parent))
          (surface-pending-subsurfaces-above parent)
          (copy-list (surface-subsurfaces-above parent))
          (surface-subsurfaces-pending-p parent) t)
    (dolist (subsurface (append (surface-subsurfaces-below parent)
                                (surface-subsurfaces-above parent)))
      (setf (subsurface-pending-x subsurface) (subsurface-x subsurface)
            (subsurface-pending-y subsurface) (subsurface-y subsurface))))
  parent)

(defun subsurface-live-p (subsurface)
  "True when SUBSURFACE still has both of the surfaces its requests need."
  (let ((surface (subsurface-surface subsurface))
        (parent (subsurface-parent subsurface)))
    (and surface parent
         (not (resource-destroyed-p surface))
         (not (resource-destroyed-p parent)))))

(defmethod wl-subsurface.set-position ((subsurface subsurface) x y)
  "Set SUBSURFACE's pending position in its parent's coordinates.

X and Y are integers and may be negative or outside the parent's area, as the
protocol says: a sub-surface is not clipped to its parent.  The position becomes
current at the parent's next commit.  A request whose surface or parent has gone is
ignored, which is what wlroots does and what a client that destroyed the surface
should expect.  Returns NIL."
  (when (subsurface-live-p subsurface)
    (note-subsurface-pending (subsurface-parent subsurface))
    (setf (subsurface-pending-x subsurface) x
          (subsurface-pending-y subsurface) y))
  nil)

(defun move-subsurface-next-to (list subsurface sibling above-p)
  "LIST without SUBSURFACE, with it placed just above or below SIBLING.

SIBLING must be in LIST.  The insertion point is computed after SUBSURFACE is taken
out, because removing an element before the reference would otherwise shift the
reference one place."
  (let* ((without (remove subsurface list :test #'eq))
         (position (position sibling without :test #'eq)))
    (if position
        (let ((index (if above-p (1+ position) position)))
          (append (subseq without 0 index) (list subsurface) (subseq without index)))
        without)))

(defun place-subsurface (subsurface sibling above-p)
  "Move SUBSURFACE just above or below SIBLING in the pending stacking order.

SIBLING is the parent surface or a sibling sub-surface.  The reference's own list
decides where the moved one joins, so placing a sub-surface above a sibling that is
below the parent keeps the moved one below the parent too.  Returns SUBSURFACE."
  (let* ((parent (subsurface-parent subsurface))
         (sibling-subsurface (and (typep sibling 'surface)
                                  (surface-subsurface sibling))))
    (note-subsurface-pending parent)
    (setf (surface-pending-subsurfaces-below parent)
          (remove subsurface (surface-pending-subsurfaces-below parent) :test #'eq)
          (surface-pending-subsurfaces-above parent)
          (remove subsurface (surface-pending-subsurfaces-above parent) :test #'eq))
    (cond
      ;; The parent sits between the two lists: above it is the bottom of the
      ;; above list, below it is the top of the below list.
      ((eq sibling parent)
       (if above-p
           (push subsurface (surface-pending-subsurfaces-above parent))
           (setf (surface-pending-subsurfaces-below parent)
                 (append (surface-pending-subsurfaces-below parent)
                         (list subsurface)))))
      ((member sibling-subsurface (surface-pending-subsurfaces-below parent)
               :test #'eq)
       (setf (surface-pending-subsurfaces-below parent)
             (move-subsurface-next-to (surface-pending-subsurfaces-below parent)
                                      subsurface sibling-subsurface above-p)))
      (t
       (setf (surface-pending-subsurfaces-above parent)
             (move-subsurface-next-to (surface-pending-subsurfaces-above parent)
                                      subsurface sibling-subsurface above-p))))
    subsurface))

(defmethod wl-subsurface.place-above ((subsurface subsurface) sibling)
  "Put SUBSURFACE just above SIBLING at the parent's next commit; returns NIL.

SIBLING must be the parent surface or another sibling sub-surface, which is
bad_surface otherwise: the protocol has no meaning for an arbitrary surface here,
and using the sub-surface itself is refused too.  A request whose surface has gone is
ignored, as wlroots ignores it."
  (when (subsurface-live-p subsurface)
    (let* ((parent (subsurface-parent subsurface))
           (sibling-subsurface (and (typep sibling 'surface)
                                    (surface-subsurface sibling))))
      (unless (and (typep sibling 'surface)
                   (not (eq sibling-subsurface subsurface))
                   (or (eq sibling parent)
                       (and sibling-subsurface
                            (eq (subsurface-parent sibling-subsurface) parent))))
        (protocol-error (resource-client subsurface) (resource-id subsurface)
                        +wl-subsurface-error-bad-surface+
                        "place_above needs the parent or another sibling"))
      (place-subsurface subsurface sibling t)))
  nil)

(defmethod wl-subsurface.place-below ((subsurface subsurface) sibling)
  "Put SUBSURFACE just below SIBLING at the parent's next commit; returns NIL.

The validation and the ignoring of a dead surface are PLACE-ABOVE's; only the
direction differs."
  (when (subsurface-live-p subsurface)
    (let* ((parent (subsurface-parent subsurface))
           (sibling-subsurface (and (typep sibling 'surface)
                                    (surface-subsurface sibling))))
      (unless (and (typep sibling 'surface)
                   (not (eq sibling-subsurface subsurface))
                   (or (eq sibling parent)
                       (and sibling-subsurface
                            (eq (subsurface-parent sibling-subsurface) parent))))
        (protocol-error (resource-client subsurface) (resource-id subsurface)
                        +wl-subsurface-error-bad-surface+
                        "place_below needs the parent or another sibling"))
      (place-subsurface subsurface sibling nil)))
  nil)

(defmethod wl-subsurface.set-sync ((subsurface subsurface))
  "Make SUBSURFACE synchronized; returns NIL.

The mode is immediate state, not double-buffered.  A commit already cached for the
parent stays cached, because the parent's commit is still the moment it applies."
  (setf (subsurface-synchronized-p subsurface) t)
  nil)

(defmethod wl-subsurface.set-desync ((subsurface subsurface))
  "Make SUBSURFACE desynchronized, applying a commit that was waiting; returns NIL.

The mode is immediate state.  If the surface still behaves as synchronized because
one of its parents is, the cached commit keeps waiting for that parent's commit;
otherwise the state that was waiting is applied now, exactly as wlroots does, so a
client that switches modes does not lose the frame it just drew."
  (setf (subsurface-synchronized-p subsurface) nil)
  (let ((surface (subsurface-surface subsurface)))
    (when (and surface
               (subsurface-cached-p subsurface)
               (not (surface-effectively-synchronized-p surface)))
      (setf (subsurface-cached-p subsurface) nil)
      (apply-surface-commit surface)))
  nil)

(defmethod wl-subsurface.destroy ((subsurface subsurface))
  "Destroy SUBSURFACE, removing the association immediately."
  (destroy-resource subsurface))

(defun destroy-subsurface (subsurface)
  "SUBSURFACE's id is gone: unlink it from its surface and its parent.

The protocol makes this immediate rather than double-buffered, so the parent's
committed and pending orders lose it now, and the surface is unmapped.  The
wl_surface survives and may still be used, but it no longer has this role.  Returns
NIL."
  (let ((surface (subsurface-surface subsurface))
        (parent (subsurface-parent subsurface)))
    (when surface
      (when (eq subsurface (surface-subsurface surface))
        (setf (surface-subsurface surface) nil))
      (surface-subsurface-lost surface))
    (when parent
      (unlink-subsurface parent subsurface))
    (setf (subsurface-surface subsurface) nil
          (subsurface-parent subsurface) nil
          (subsurface-cached-p subsurface) nil))
  nil)

(defun unlink-subsurface (parent subsurface)
  "Take SUBSURFACE out of PARENT's committed and pending stacking orders.

Removal is immediate, so the pending lists lose it as well as the current ones: a
commit that follows the destroy must not resurrect it.  Returns PARENT."
  (setf (surface-subsurfaces-below parent)
        (remove subsurface (surface-subsurfaces-below parent) :test #'eq)
        (surface-subsurfaces-above parent)
        (remove subsurface (surface-subsurfaces-above parent) :test #'eq)
        (surface-pending-subsurfaces-below parent)
        (remove subsurface (surface-pending-subsurfaces-below parent) :test #'eq)
        (surface-pending-subsurfaces-above parent)
        (remove subsurface (surface-pending-subsurfaces-above parent) :test #'eq))
  parent)

;;; ---------------------------------------------------------------------------
;;; Commits: caching and applying
;;; ---------------------------------------------------------------------------

(defun surface-effectively-synchronized-p (surface)
  "Whether SURFACE behaves as synchronized, which is not the same as its own mode.

A surface is effectively synchronized when it is a sub-surface in synchronized mode,
or when its parent behaves that way; the rule is applied recursively because a
desynchronized child of a synchronized parent must still wait for the parent.
A main surface has no parent in this sense and is never synchronized.  Returns a
boolean."
  (labels ((synchronized (surface)
             (let ((subsurface (surface-subsurface surface)))
               (and subsurface
                    (or (subsurface-synchronized-p subsurface)
                        (let ((parent (subsurface-parent subsurface)))
                          (and parent (synchronized parent))))))))
    (and (synchronized surface) t)))

(defmethod surface-commit-cached-p ((surface surface))
  "True for a sub-surface that behaves as synchronized; see the generic."
  (surface-effectively-synchronized-p surface))

(defmethod surface-commit-cached ((surface surface))
  "Record that SURFACE's commit waits for its parent's commit; returns SURFACE."
  (let ((subsurface (surface-subsurface surface)))
    (when subsurface
      (setf (subsurface-cached-p subsurface) t)))
  surface)

(defmethod surface-subsurfaces-commit ((surface surface))
  "Make SURFACE's pending sub-surface placement current, then apply cached commits.

The pending order is committed first, so a sub-surface added or moved in this cycle
is in place before its own state is applied.  Each child with a cached commit is
applied through APPLY-SURFACE-COMMIT, which is what calls the compositor's
SURFACE-COMMITTED for it and lets a grandchild cached by this child apply too.
Returns NIL."
  (when (surface-subsurfaces-pending-p surface)
    (setf (surface-subsurfaces-below surface) (surface-pending-subsurfaces-below surface)
          (surface-subsurfaces-above surface) (surface-pending-subsurfaces-above surface)
          (surface-subsurfaces-pending-p surface) nil)
    (dolist (subsurface (append (surface-subsurfaces-below surface)
                                (surface-subsurfaces-above surface)))
      (setf (subsurface-x subsurface) (subsurface-pending-x subsurface)
            (subsurface-y subsurface) (subsurface-pending-y subsurface))))
  (dolist (subsurface (append (surface-subsurfaces-below surface)
                              (surface-subsurfaces-above surface)))
    (let ((child (subsurface-surface subsurface)))
      (when (and child (not (resource-destroyed-p child)))
        (cond
          ((subsurface-cached-p subsurface)
           (setf (subsurface-cached-p subsurface) nil)
           (apply-surface-commit child))
          ;; A synchronized child with no commit of its own can still have
          ;; placement waiting for it -- a grandchild added but not yet current --
          ;; because that state is applied when *this* surface's state is applied.
          ((surface-effectively-synchronized-p child)
           (surface-subsurfaces-commit child))))))
  nil)

;;; ---------------------------------------------------------------------------
;;; Teardown
;;; ---------------------------------------------------------------------------

(defun forget-surface-subsurface (surface)
  "SURFACE died while it was a sub-surface: its wl_subsurface becomes inert.

The parent's order loses it at once and the wl_subsurface keeps its id, so the
client may still destroy it; every other request on it is then ignored.  Returns
NIL."
  (let ((subsurface (surface-subsurface surface)))
    (when subsurface
      (setf (surface-subsurface surface) nil)
      (let ((parent (subsurface-parent subsurface)))
        (when parent (unlink-subsurface parent subsurface)))
      (setf (subsurface-surface subsurface) nil
            (subsurface-parent subsurface) nil
            (subsurface-cached-p subsurface) nil)))
  nil)

(defun forget-surface-subsurfaces (surface)
  "SURFACE died while it was a parent: its sub-surfaces are detached and unmapped.

The protocol says a sub-surface is unmapped when its parent dies.  The children stay
alive -- their clients still own them -- but they are no longer sub-surfaces in
effect, so a compositor is told through SURFACE-SUBSURFACE-LOST and forgets their
nodes.  Returns NIL."
  (let ((children (append (surface-subsurfaces-below surface)
                          (surface-subsurfaces-above surface))))
    (setf (surface-subsurfaces-below surface) nil
          (surface-subsurfaces-above surface) nil
          (surface-pending-subsurfaces-below surface) nil
          (surface-pending-subsurfaces-above surface) nil
          (surface-subsurfaces-pending-p surface) nil)
    (dolist (subsurface children)
      (setf (subsurface-parent subsurface) nil
            (subsurface-cached-p subsurface) nil)
      (let ((child (subsurface-surface subsurface)))
        (when (and child (not (resource-destroyed-p child)))
          (surface-subsurface-lost child)))))
  nil)

;;; ---------------------------------------------------------------------------
;;; What a compositor reads
;;; ---------------------------------------------------------------------------

(defun subsurface-position (subsurface)
  "SUBSURFACE's committed position in its parent's coordinates, as two values.

The committed position, not the pending one: the protocol makes SET_POSITION take
effect at the parent's commit, and that is what a frame must draw.  A destroyed
sub-surface answers (0, 0)."
  (if subsurface
      (values (subsurface-x subsurface) (subsurface-y subsurface))
      (values 0 0)))

(defun surface-subsurfaces (surface)
  "SURFACE's committed sub-surfaces, bottom to top, parent not included.

The order is the protocol's: the ones below SURFACE come first, then the ones above
it, each list bottom first.  The parent sits between the two, so a compositor that
wants the full stacking order walks the below list, then SURFACE itself, then the
above list.  A helper for the framework and for tests; it allocates."
  (append (surface-subsurfaces-below surface) (surface-subsurfaces-above surface)))
