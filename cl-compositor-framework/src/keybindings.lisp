;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Keybindings: compositor policy consulted before the client
;;;; (docs/framework.md §5).  A binding pairs a key name and a modifier mask
;;;; with a function, and the key path asks the table first, so a key that a
;;;; binding consumes never reaches the focused window.
;;;;
;;;; Keys are named, not numbered, as in cf.input's tables: the name is what a
;;;; config file contains, and the evdev code -- the number the wire carries
;;;; -- is derived from it in one place.
;;;;
;;;; Matching is exact on the modifier mask at the moment of the press.  A
;;;; binding on Alt+Escape therefore does not fire while Alt+Shift is held,
;;;; which is what makes a binding table predictable; a compositor that wants
;;;; "any of these" adds more bindings.

(in-package #:cl-user)

(in-package #:cf.keybindings)

;;; ---------------------------------------------------------------------------
;;; Bindings and the table
;;; ---------------------------------------------------------------------------

(defclass keybinding ()
  ((key :initarg :key :reader keybinding-key)
   (modifiers :initarg :modifiers :initform 0 :reader keybinding-modifiers)
   (function :initarg :function :reader keybinding-function)
   (description :initarg :description :initform nil :reader keybinding-description))
  (:documentation
   "One binding: KEY pressed with exactly MODIFIERS runs FUNCTION.

KEY is a cf.input key name, compared with STRING-EQUAL.  MODIFIERS is the mask
that must be depressed at the press, with no other modifier bits set, and
defaults to 0.  FUNCTION is called with no arguments; whatever it needs it
closes over, which is what makes a config file and a REPL session the same
thing.  DESCRIPTION is an optional human-readable label, so a table can be
listed back or checked against what was bound."))

(defclass keybinding-table ()
  ((bindings :initarg :bindings :initform nil :accessor keybinding-table-bindings))
  (:documentation
   "The bindings a compositor consults, most recently added first.

BINDINGS holds the KEYBINDING instances and is read and replaced through
KEYBINDING-TABLE-BINDINGS.  Lookup is exact on the key name and on the modifier
mask, and the first match wins, so the newest binding is the one a press finds
and an older binding for the same pair is unreachable.  MAKE-KEYBINDING-TABLE
builds an empty table, or one over a copy of a supplied binding list."))

(defun make-keybinding-table (&key (bindings nil))
  (make-instance 'keybinding-table :bindings (copy-list bindings)))

(defun add-keybinding (table key function &key (modifiers 0) description)
  "Bind KEY with MODIFIERS to FUNCTION in TABLE, and return TABLE.

KEY is a cf.input key name, MODIFIERS the exact mask that must be depressed
(default 0), and FUNCTION called with no arguments.  DESCRIPTION is an optional
human-readable label.  A binding for the same KEY and MODIFIERS is replaced; the
new binding goes to the front of the table, which is where lookup starts."
  (setf (keybinding-table-bindings table)
        (cons (make-instance 'keybinding :key key :modifiers modifiers
                                        :function function
                                        :description description)
              (remove-if (lambda (binding)
                           (and (string-equal key (keybinding-key binding))
                                (= modifiers (keybinding-modifiers binding))))
                         (keybinding-table-bindings table))))
  table)

(defun remove-keybinding (table key &key (modifiers 0))
  "Drop the binding for KEY with MODIFIERS from TABLE.

KEY is a cf.input key name and MODIFIERS the exact mask, default 0.  Returns
true when a binding was removed and NIL when there was nothing to drop."
  (let ((before (length (keybinding-table-bindings table))))
    (setf (keybinding-table-bindings table)
          (remove-if (lambda (binding)
                       (and (string-equal key (keybinding-key binding))
                            (= modifiers (keybinding-modifiers binding))))
                     (keybinding-table-bindings table)))
    (/= before (length (keybinding-table-bindings table)))))

(defun binding-for (table key modifiers)
  "Return the binding for KEY pressed with exactly MODIFIERS, or NIL.

KEY is a cf.input key name, compared with STRING-EQUAL, so case does not matter.
MODIFIERS is the exact mask depressed at the press: a binding for Alt+Escape is
not found while Alt+Shift is held."
  (find-if (lambda (binding)
             (and (string-equal key (keybinding-key binding))
                  (= modifiers (keybinding-modifiers binding))))
           (keybinding-table-bindings table)))

(defun dispatch-keybinding (table key modifiers)
  "Run the binding for KEY pressed with exactly MODIFIERS, and return true when
one ran.

KEY is a cf.input key name, MODIFIERS the exact mask depressed at the press,
and TABLE the table to consult.  True means the key was consumed, so the
caller forwards the key to the focused client only when this returns NIL.  A
binding whose function returns NIL still consumed the key: whether the
function did something and whether the client got the key are different
questions, and the second one is the question here."
  (let ((binding (binding-for table key modifiers)))
    (when binding
      (funcall (keybinding-function binding))
      t)))
