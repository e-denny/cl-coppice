;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Keymaps, keycodes and modifier state: `cf.input` (docs/framework.md §5).
;;;;
;;;; A Wayland client never sees a keysym.  It receives a *keycode* (the Linux
;;;; evdev code) and a keymap; it adds 8 to the keycode, feeds that to
;;;; xkbcommon, and translates the result into a keysym itself.  So the
;;;; compositor owes the client two things: a keymap the client's xkbcommon can
;;;; parse, and the modifiers each key produced.
;;;;
;;;; libxkbcommon supplies both.  The keymap is compiled from the *rules* -- the
;;;; evdev model, the user's layout, variant and options -- and serialized for
;;;; clients, and the library answers every question asked about it:
;;;;
;;;;   1. `xkb_keymap_new_from_names` resolves the layout's includes and
;;;;      `xkb_keymap_get_as_string` writes the merged result, so a client
;;;;      parses a real layout -- four levels per key, dead keys, the works --
;;;;      without looking at /usr/share/X11/xkb itself.
;;;;   2. `keysym-name` is `xkb_keysym_get_name`, and the reverse index a
;;;;      binding needs is built by walking the keymap once, because xkbcommon
;;;;      has no "which key is Tab?" call.
;;;;   3. `modifier-mask` reads each modifier's bit out of the compiled keymap,
;;;;      and the +MODIFIER-*+ constants are checked against it at load time.
;;;;      Shift 1 and Mod1 8 are the standard rules' answer, not a constant of
;;;;      the wire.
;;;;
;;;; The evdev code is what wl_keyboard.key carries; XKB keycodes are evdev + 8
;;;; and are computed, never stored.  The seat's modifier state is an xkb_state,
;;;; updated per key and serialized per event.

(in-package #:cl-user)

(in-package #:cf.input)

;;; ---------------------------------------------------------------------------
;;; The library
;;; ---------------------------------------------------------------------------
;;
;; libxkbcommon is a leaf dependency of the input path, loaded here and nowhere
;; else.  Its objects are opaque and reference counted: a context, a keymap, a
;; state, each unref'd where it was made.  Nothing is transcribed from a header,
;; so there is no struct to check at load time; what replaces that check is the
;; assertion below that the compiled keymap's modifier masks are the ones the
;; constants claim.

(cffi:define-foreign-library libxkbcommon
  (:unix (:or "libxkbcommon.so.0" "libxkbcommon.so")))

(cffi:use-foreign-library libxkbcommon)

(cffi:defcstruct xkb-rule-names
  (rules :pointer)
  (model :pointer)
  (layout :pointer)
  (variant :pointer)
  (options :pointer))

(cffi:defcfun ("xkb_context_new" %context-new) :pointer
  (flags :int))

(cffi:defcfun ("xkb_context_unref" %context-unref) :void
  (context :pointer))

(cffi:defcfun ("xkb_keymap_new_from_names" %keymap-new-from-names) :pointer
  (context :pointer) (names :pointer) (flags :int))

(cffi:defcfun ("xkb_keymap_new_from_string" %keymap-new-from-string) :pointer
  (context :pointer) (string :string) (format :int) (flags :int))

(cffi:defcfun ("xkb_keymap_unref" %keymap-unref) :void
  (keymap :pointer))

(cffi:defcfun ("xkb_keymap_get_as_string" %keymap-get-as-string) :pointer
  (keymap :pointer) (format :int))

(cffi:defcfun ("xkb_keymap_min_keycode" %keymap-min-keycode) :uint32
  (keymap :pointer))

(cffi:defcfun ("xkb_keymap_max_keycode" %keymap-max-keycode) :uint32
  (keymap :pointer))

(cffi:defcfun ("xkb_keymap_key_get_syms_by_level" %key-syms-by-level) :int
  (keymap :pointer) (key :uint32) (layout :uint32) (level :uint32)
  (syms-out :pointer))

(cffi:defcfun ("xkb_keymap_mod_get_mask" %mod-get-mask) :uint32
  (keymap :pointer) (name :string))

(cffi:defcfun ("xkb_keymap_mod_get_index" %mod-get-index) :uint32
  (keymap :pointer) (name :string))

(cffi:defcfun ("xkb_keymap_key_repeats" %key-repeats) :int
  (keymap :pointer) (key :uint32))

(cffi:defcfun ("xkb_keysym_get_name" %keysym-get-name) :int
  (keysym :uint32) (buffer :pointer) (size :size))

(cffi:defcfun ("xkb_keysym_from_name" %keysym-from-name) :uint32
  (name :string) (flags :int))

(cffi:defcfun ("xkb_state_new" %state-new) :pointer
  (keymap :pointer))

(cffi:defcfun ("xkb_state_unref" %state-unref) :void
  (state :pointer))

(cffi:defcfun ("xkb_state_update_key" %state-update-key) :int
  (state :pointer) (key :uint32) (direction :int))

(cffi:defcfun ("xkb_state_key_get_syms" %state-key-get-syms) :int
  (state :pointer) (key :uint32) (syms-out :pointer))

(cffi:defcfun ("xkb_state_key_get_one_sym" %state-key-get-one-sym) :uint32
  (state :pointer) (key :uint32))

(cffi:defcfun ("xkb_state_serialize_mods" %state-serialize-mods) :uint32
  (state :pointer) (components :int))

(cffi:defcfun ("xkb_state_serialize_layout" %state-serialize-layout) :uint32
  (state :pointer) (components :int))

(defconstant +format-text-v1+ 1)
(defconstant +no-symbol+ 0)
(defconstant +key-up+ 0)
(defconstant +key-down+ 1)
(defconstant +state-mods-depressed+ 1)
(defconstant +state-mods-latched+ 2)
(defconstant +state-mods-locked+ 4)
(defconstant +state-layout-effective+ 128)
(defconstant +keysym-case-insensitive+ 1)

;; The masks the rest of the tree writes into binding tables.  They are the
;; standard rules' masks -- Shift 1, Mod1 8, Mod4 64 -- and CHECK-MODIFIER-MASKS
;; compares them with the compiled keymap at load time, so a layout with an
;; unusual modifier order fails there rather than silently mis-dispatching every
;; Alt binding.
(defparameter +modifier-shift+ 1)
(defparameter +modifier-lock+ 2)
(defparameter +modifier-control+ 4)
(defparameter +modifier-mod1+ 8)
(defparameter +modifier-mod4+ 64)

(defparameter +modifier-names+
  '((:shift . "Shift") (:lock . "Lock") (:control . "Control")
    (:mod1 . "Mod1") (:mod2 . "Mod2") (:mod3 . "Mod3") (:mod4 . "Mod4")
    (:mod5 . "Mod5")))

;; Raised when libxkbcommon cannot build a keymap from the names or the text it
;; was given, and when a compiled keymap's modifier masks contradict the
;; +MODIFIER-*+ constants.  DETAIL carries the library's reason, or the
;; mismatch, and is what the condition's report prints.
(define-condition keymap-error (error)
  ((detail :initarg :detail :reader keymap-error-detail))
  (:report (lambda (condition stream)
             (format stream "input: could not compile a keymap~@[: ~A~]"
                     (keymap-error-detail condition)))))

;;; ---------------------------------------------------------------------------
;;; The keymap
;;; ---------------------------------------------------------------------------

(defclass keymap ()
  ((pointer :initarg :pointer :reader keymap-pointer)
   (rules :initarg :rules :initform nil :reader keymap-rules)
   (model :initarg :model :initform nil :reader keymap-model)
   (layout :initarg :layout :initform nil :reader keymap-layout)
   (variant :initarg :variant :initform nil :reader keymap-variant)
   (options :initarg :options :initform nil :reader keymap-options)
   (text :initform nil :accessor %keymap-text)
   (min-keycode :initarg :min-keycode :reader keymap-min-keycode)
   (max-keycode :initarg :max-keycode :reader keymap-max-keycode)
   ;; Keysym -> evdev keycode, filled by CODES-BY-KEYSYM on first use.
   (codes-by-keysym :initform nil :accessor codes-by-keysym-slot)
   (names-by-code :initform (make-hash-table) :accessor %names-by-code)
   (modifier-masks :initform (make-hash-table) :accessor %modifier-masks)
   (modifier-mask-cache :initform (make-hash-table :test #'equal)
                        :accessor %modifier-mask-cache))
  (:documentation
   "A compiled XKB keymap: the system's layout, resolved.

Every question a compositor asks about a keyboard is a question about this
object: what key produces which keysym, what a keysym is called, which bit a
modifier is, and what the keymap looks like serialized for a client.  RULES,
MODEL, LAYOUT, VARIANT and OPTIONS are the names the keymap was compiled from,
kept for inspection.  MIN-KEYCODE and MAX-KEYCODE bound the XKB keycodes it
covers.

The foreign pointer is reference counted and lives as long as the object;
UNREF-KEYMAP is the undo.  The caches -- keycodes by keysym, names by code,
masks by modifier and by key -- are Lisp hash tables filled on first use, so the
answers stay valid after the pointer is freed."))

(defvar *default-keymap* nil
  "The keymap compiled from the environment's layout; DEFAULT-KEYMAP fills it.")

(defun %context ()
  "A fresh xkbcommon context, or a KEYMAP-ERROR.

Contexts carry the include paths and the logging settings; one per keymap is
cheap and keeps them independent, so COMPILE-KEYMAP makes one and frees it."
  (let ((context (%context-new 0)))
    (when (cffi:null-pointer-p context)
      (error 'keymap-error :detail "xkb_context_new returned NULL"))
    context))

(defun compile-keymap (&key rules model layout variant options)
  "Compile the keymap the XKB rules name and return a KEYMAP.

RULES, MODEL, LAYOUT, VARIANT and OPTIONS are names from the XKB rules files
(`\"evdev\"`, `\"pc105\"`, `\"us\"`, `\"intl\"`, ...).  Each may be omitted, and
an omitted one takes the library's default: `XKB_DEFAULT_*` from the
environment, then the system's own choice.  Compiling from rules rather than
writing the map out is what makes a user's `XKB_DEFAULT_LAYOUT` configure this
compositor the way it configures every other one.

Signals KEYMAP-ERROR when libxkbcommon cannot build a keymap from the names,
which is the caller's mistake when the caller supplied them."
  (let ((context (%context)))
    (unwind-protect
         (cffi:with-foreign-object (names '(:struct xkb-rule-names))
           (macrolet ((slot (name value)
                        `(setf (cffi:foreign-slot-value
                                names '(:struct xkb-rule-names) ',name)
                               (if ,value
                                   (cffi:foreign-string-alloc ,value)
                                   (cffi:null-pointer))))
                      (free (name)
                        `(let ((pointer (cffi:foreign-slot-value
                                        names '(:struct xkb-rule-names) ',name)))
                           (unless (cffi:null-pointer-p pointer)
                             (cffi:foreign-string-free pointer)))))
             (slot rules rules)
             (slot model model)
             (slot layout layout)
             (slot variant variant)
             (slot options options)
             (unwind-protect
                  (let ((pointer (%keymap-new-from-names context names 0)))
                    (when (cffi:null-pointer-p pointer)
                      (error 'keymap-error
                             :detail (format nil "no keymap for rules=~S layout=~S variant=~S"
                                             rules layout variant)))
                    (make-instance 'keymap
                                   :pointer pointer
                                   :rules rules :model model :layout layout
                                   :variant variant :options options
                                   :min-keycode (%keymap-min-keycode pointer)
                                   :max-keycode (%keymap-max-keycode pointer)))
               (free rules) (free model) (free layout) (free variant) (free options))))
      (%context-unref context))))

(defun keymap-from-string (text &key (format +format-text-v1+))
  "Compile TEXT, a keymap in XKB text form, and return a KEYMAP.

TEXT is the string `keymap-text` produces for a compiled keymap.  FORMAT is the
xkbcommon text format version and defaults to +FORMAT-TEXT-V1+.

This is not the usual path -- a compositor compiles from rules -- but parsing
the text back is the only honest way to check that the text handed to a client
is the keymap it is believed to be: the same questions can then be asked of it.
It is also how a configuration that carries a keymap of its own would load it.

Signals KEYMAP-ERROR when TEXT does not parse.  The resulting keymap has the
layout name `\"from-string\"` and no rules or model, because it was not compiled
from names."
  (let ((context (%context)))
    (unwind-protect
         (let ((pointer (%keymap-new-from-string context text format 0)))
           (when (cffi:null-pointer-p pointer)
             (error 'keymap-error :detail "the text did not parse as a keymap"))
           (make-instance 'keymap
                          :pointer pointer
                          :layout "from-string"
                          :min-keycode (%keymap-min-keycode pointer)
                          :max-keycode (%keymap-max-keycode pointer)))
      (%context-unref context))))

(defun unref-keymap (keymap)
  "Free KEYMAP's compiled keymap and return T.

KEYMAP's foreign pointer is replaced with the null pointer, so a second call is
a no-op.  Cached answers about the keymap stay in Lisp and stay valid, as do the
names it was compiled from and its keycode bounds."
  (let ((pointer (keymap-pointer keymap)))
    (unless (cffi:null-pointer-p pointer)
      (%keymap-unref pointer)
      (setf (slot-value keymap 'pointer) (cffi:null-pointer)))
    t))

(defun default-keymap ()
  "The keymap for this session: the environment's layout, compiled once.

A compositor has one keyboard layout for its seat, and the layout comes from the
user's environment (`XKB_DEFAULT_LAYOUT`, `_VARIANT`, `_OPTIONS`) rather than
from this build, which is what makes a German user's `us`-named keymap German.

An environment that does not compile -- a typo in `XKB_DEFAULT_LAYOUT`, a
variant the rules do not have -- falls back to `evdev`/`pc105`/`us` with a line
on stderr and does not stop the compositor: a keyboard layout is a preference,
and refusing to start over one is worse than starting with the default one.
COMPILE-KEYMAP still signals for a caller that named the layout itself, because
there the mistake is the caller's.

Returns the KEYMAP, compiling it on the first call and caching it in
*DEFAULT-KEYMAP*."
  (or *default-keymap*
      (setf *default-keymap*
            (handler-case (compile-keymap)
              (keymap-error (condition)
                (format *error-output*
                        "~&input: this session's keymap did not compile (~A); using evdev/pc105/us~%"
                        condition)
                (compile-keymap :rules "evdev" :model "pc105" :layout "us"))))))

(defun keymap-text (keymap)
  "KEYMAP serialized as the XKB text a client parses, cached on KEYMAP.

`xkb_keymap_get_as_string` writes the *merged* map -- every include resolved --
so a client parses it with no access to /usr/share/X11/xkb, which is what the
protocol requires of the compositor.  The C string is copied and freed here: it
lives in the library's allocator.

Returns the text as a Lisp string.  Signals KEYMAP-ERROR when the library
returns NULL."
  (or (%keymap-text keymap)
      (let ((pointer (%keymap-get-as-string (keymap-pointer keymap) +format-text-v1+)))
        (when (cffi:null-pointer-p pointer)
          (error 'keymap-error :detail "get_as_string returned NULL"))
        (unwind-protect
             (setf (%keymap-text keymap) (cffi:foreign-string-to-lisp pointer))
          (cffi:foreign-funcall "free" :pointer pointer :void)))))

(defun make-keymap (&optional (keymap (default-keymap)))
  "The serialized keymap text clients are handed, for KEYMAP.

KEYMAP defaults to `default-keymap`.  Returns what `keymap-text` returns; the
name is the one the seat's keymap path asks for."
  (keymap-text keymap))

;;; ---------------------------------------------------------------------------
;;; Names and codes
;;; ---------------------------------------------------------------------------
;;
;; wl_keyboard.key carries an evdev code (the number a device reports), the
;; keymap carries XKB keycodes (evdev + 8), and a binding is written with a
;; keysym name.  Two conversions are needed: code <-> XKB keycode is arithmetic,
;; and keysym <-> name is the library's.  The reverse index -- the one a binding
;; needs -- is built once by walking the keymap, because xkbcommon has no "which
;; key is Tab?" call.

(defun keysym-name (keysym)
  "The name of KEYSYM, such as \"F2\", \"a\" or \"Shift_L\".

Returns the name as a string, or NIL for NoSymbol (0) or a keysym the library
has no name for."
  (if (zerop keysym)
      nil
      (cffi:with-foreign-object (buffer :char 128)
        (let ((length (%keysym-get-name keysym buffer 128)))
          (when (plusp length)
            (cffi:foreign-string-to-lisp buffer :count length))))))

(defun keysym (name)
  "The numeric keysym the binding name NAME means, or NIL.

NAME is a keysym name, and the lookup is case-insensitive, so \"f2\" and \"F2\"
are the same key.  Returns NIL when no keysym has that name."
  (let ((value (%keysym-from-name name +keysym-case-insensitive+)))
    (unless (zerop value) value)))

(defun keycode (name &optional (keymap (default-keymap)))
  "The evdev keycode wl_keyboard.key carries for the key called NAME.

NAME is a keysym name (`\"Tab\"`, `\"F2\"`, `\"Shift_L\"`), which is what a
binding table and `inject-key` use.  KEYMAP defaults to `default-keymap`, and
the lookup goes through it: name to keysym, then keysym to keycode.  A shifted
keysym such as `\"asciitilde\"` finds the key that types it.

Returns the evdev code.  Signals an error when no keysym has that name, or when
no key in KEYMAP produces it."
  (let ((sym (keysym name)))
    (unless sym
      (error "no keysym is named ~S" name))
    (or (gethash sym (codes-by-keysym keymap))
        (error "no key produces the keysym named ~S in this keymap" name))))

(defun xkb-keycode (name &optional (keymap (default-keymap)))
  "The XKB keycode KEYMAP uses for NAME, which is NAME's evdev code plus 8.

NAME is a keysym name, and KEYMAP defaults to `default-keymap`.  The 8 is the
fixed offset between Linux evdev codes and XKB keycodes; the result is what
xkbcommon's key functions take.  Signals the same errors as `keycode`."
  (+ 8 (keycode name keymap)))

(defun key-name-for-code (code &optional (keymap (default-keymap)))
  "The keysym name CODE produces at level 0, or NIL.

CODE is an evdev code, the direction a real keyboard arrives in: libinput
reports evdev codes and the seat speaks keysym names (INJECT-KEY's argument).
KEYMAP defaults to `default-keymap`.  The name comes from the keymap's
*unshifted* level, because a binding names a key and not a key-plus-shift.  A
code the keymap has nothing for -- a multimedia key, say -- is NIL, which is a
fact worth reporting rather than an error.

The answer is cached per code on KEYMAP."
  (when (and (integerp code) (plusp code))
    (multiple-value-bind (cached present-p) (gethash code (%names-by-code keymap))
      (if present-p
          cached
          (setf (gethash code (%names-by-code keymap))
                (let ((syms (keymap-syms keymap (+ 8 code) 0 0)))
                  (and syms (keysym-name (first syms)))))))))

(defun keymap-syms (keymap xkb-code layout level)
  "The keysyms XKB-CODE produces in LAYOUT at LEVEL, as a list, or NIL.

XKB-CODE is an XKB keycode (evdev + 8), LAYOUT a zero-based layout index, and
LEVEL a zero-based shift level.  Returns NIL when the key has no keysyms there."
  (cffi:with-foreign-object (syms-out :pointer)
    (let ((count (%key-syms-by-level (keymap-pointer keymap)
                                     xkb-code layout level syms-out)))
      (when (plusp count)
        (let ((pointer (cffi:mem-ref syms-out :pointer)))
          (loop for index below count
                collect (cffi:mem-aref pointer :uint32 index)))))))

(defun codes-by-keysym (keymap)
  "A table mapping each keysym KEYMAP produces to its evdev keycode.

The table is built on the first call and cached on KEYMAP, so later calls are a
hash lookup.  Keys are keysyms rather than names, because a name is the
library's spelling and would have to be parsed back.  Levels are walked outside
the keycodes so that a key's unshifted keysym wins over its shifted one: `a' and
`A' both come from evdev 30 and either finds it, but only the unshifted one is
what `key-name-for-code' reports for that code.

The walk covers layout 0 and levels 0 to 3 across the keymap's whole keycode
range, which on a current keymap is wider than the evdev codes a device reports.
The extra keys are HID usages a Wayland client cannot be told about; letting
them into the index costs nothing and surprises nobody, because a binding names
a keysym and not a code.

Returns the table."
  (or (codes-by-keysym-slot keymap)
      (let ((table (make-hash-table)))
        (loop for level from 0 below 4
              do (loop for xkb-code from (keymap-min-keycode keymap)
                         to (keymap-max-keycode keymap)
                       do (dolist (sym (keymap-syms keymap xkb-code 0 level))
                            (when (and (plusp sym) (not (gethash sym table)))
                              (setf (gethash sym table) (- xkb-code 8))))))
        (setf (codes-by-keysym-slot keymap) table))))

(defun key-repeats-p (code &optional (keymap (default-keymap)))
  "Whether KEYMAP says CODE repeats while held.

CODE is an evdev code and KEYMAP defaults to `default-keymap`.  The answer is
the keymap's per-key repeat flag, a boolean."
  (plusp (%key-repeats (keymap-pointer keymap) (+ 8 code))))

;;; ---------------------------------------------------------------------------
;;; Modifiers
;;; ---------------------------------------------------------------------------
;;
;; A modifier is a name, a bit in the keymap's mask, and -- for a key --
;; whatever pressing it sets.  MODIFIER-MASK answers the first two for the
;; default keymap, and KEY-MODIFIER-MASK answers the third by pressing the key
;; in a throwaway state, because the keymap and not this file decides what Shift
;; or AltGr does.

(defun keymap-modifier-mask (keymap modifier)
  "The mask MODIFIER (:shift, :lock, :control, :mod1 ... :mod5) has in KEYMAP.

The mask is a property of the keymap, not of the protocol: the standard rules
put Shift on bit 0 and Mod1 on bit 3, and a keymap that reordered them would
change what every Alt binding matches.  The answer is cached per modifier on
KEYMAP.

Signals an error for a MODIFIER that is not one of the eight names."
  (or (gethash modifier (%modifier-masks keymap))
      (setf (gethash modifier (%modifier-masks keymap))
            (let ((name (cdr (assoc modifier +modifier-names+))))
              (unless name
                (error "unknown modifier ~S" modifier))
              (%mod-get-mask (keymap-pointer keymap) name)))))

(defun modifier-mask (modifier &optional (keymap (default-keymap)))
  "The mask MODIFIER has in KEYMAP, which defaults to `default-keymap`.

MODIFIER is one of :shift, :lock, :control, :mod1 ... :mod5.  Returns the mask
as an integer."
  (keymap-modifier-mask keymap modifier))

(defun key-modifier-mask (name &optional (keymap (default-keymap)))
  "The mask pressing the key called NAME sets, or 0 when it sets none.

The keymap is asked rather than a list of modifier keys: the key is pressed in a
throwaway state and the state's active mask is read afterwards.  That is the
only answer that survives a layout with a Compose key where another has AltGr.
KEYMAP defaults to `default-keymap`, and the answer is cached per key name
because the switcher asks it on every key event.

Returns the mask as an integer."
  (multiple-value-bind (cached present-p) (gethash name (%modifier-mask-cache keymap))
    (if present-p
        cached
        (setf (gethash name (%modifier-mask-cache keymap))
              (let* ((sym (keysym name))
                     (code (and sym (gethash sym (codes-by-keysym keymap)))))
                ;; A name this keymap does not produce sets no modifier, and the
                ;; cache remembers that rather than asking again.
                (if (null code)
                    0
                    (handler-case
                        (let ((state (%state-new (keymap-pointer keymap))))
                          (unwind-protect
                               (progn
                                 (%state-update-key state (+ 8 code) +key-down+)
                                 (%state-serialize-mods
                                  state (logior +state-mods-depressed+
                                                +state-mods-latched+
                                                +state-mods-locked+)))
                            (%state-unref state)))
                      (error () 0))))))))

;;; ---------------------------------------------------------------------------
;;; Modifier state, as the seat reports it
;;; ---------------------------------------------------------------------------
;;
;; wl_keyboard.modifiers carries three masks and a group.  All four are
;; xkb_state's answers: the compositor updates the state with each key event and
;; serializes the component the protocol asks for.  Locked modifiers (Caps Lock)
;; and latching fall out of the keymap's compatibility rules, so there is
;; nothing to special-case here.

;; The seat's modifier state: the xkb_state and the keymap it was made from,
;; kept together so that the masks can be serialized and keysyms named.
(defstruct (modifiers (:constructor %make-modifiers (state keymap)))
  (state nil)
  (keymap nil))

(defun make-modifiers (&optional (keymap (default-keymap)))
  "A fresh modifier state for KEYMAP, which defaults to `default-keymap`.

Returns a MODIFIERS struct holding a new xkb_state; UNREF-MODIFIERS frees it."
  (%make-modifiers (%state-new (keymap-pointer keymap)) keymap))

(defun unref-modifiers (modifiers)
  "Free MODIFIERS' xkb_state and return T.

The struct stays usable for reading its masks, which then read as 0; a second
call is a no-op."
  (when (modifiers-state modifiers)
    (%state-unref (modifiers-state modifiers))
    (setf (modifiers-state modifiers) nil))
  t)

(defun update-modifiers (modifiers name pressed-p)
  "Apply NAME's press or release to MODIFIERS' xkb_state and return MODIFIERS.

NAME is a keysym name, resolved to a keycode through XKB-KEYCODE, and PRESSED-P
says whether the key went down or up.  The keymap decides what the key does:
Shift sets a mask, Caps Lock locks one, AltGr latches a layout.  That behaviour
is the keymap's compatibility section, which is what a client's own xkbcommon
applies to the same codes.

A MODIFIERS whose state has been freed is left alone."
  (when (modifiers-state modifiers)
    (%state-update-key (modifiers-state modifiers)
                       (xkb-keycode name)
                       (if pressed-p +key-down+ +key-up+)))
  modifiers)

;; The three masks wl_keyboard.modifiers carries: depressed is what is held now,
;; latched what a one-shot modifier left behind, and locked what a modifier such
;; as Caps Lock turned on.  A freed state reads as 0.
(defun modifiers-depressed (modifiers)
  (if (modifiers-state modifiers)
      (%state-serialize-mods (modifiers-state modifiers) +state-mods-depressed+)
      0))

(defun modifiers-latched (modifiers)
  (if (modifiers-state modifiers)
      (%state-serialize-mods (modifiers-state modifiers) +state-mods-latched+)
      0))

(defun modifiers-locked (modifiers)
  (if (modifiers-state modifiers)
      (%state-serialize-mods (modifiers-state modifiers) +state-mods-locked+)
      0))

(defun modifiers-group (modifiers)
  "The effective layout group: which layout a key is currently typed in.

Returns 0 when MODIFIERS' state has been freed."
  (if (modifiers-state modifiers)
      (%state-serialize-layout (modifiers-state modifiers) +state-layout-effective+)
      0))

(defun modifiers-keysym (modifiers code)
  "The keysym CODE produces in MODIFIERS' current state, or NIL.

CODE is an evdev code.  This is the other half of key naming: KEY-NAME-FOR-CODE
answers the unshifted name a binding is written with, and this answers what the
key types *now*, which is what a client would see and what a text-input path
needs.  MODIFIERS must still have a live state."
  (let ((sym (%state-key-get-one-sym (modifiers-state modifiers) (+ 8 code))))
    (unless (zerop sym) sym)))

(defun modifiers-keysym-name (modifiers code)
  "The name of the keysym CODE produces in MODIFIERS' current state, or NIL."
  (keysym-name (modifiers-keysym modifiers code)))

;;; ---------------------------------------------------------------------------
;;; The load-time check of the modifier masks
;;; ---------------------------------------------------------------------------
;;
;; There is no foreign struct to check here, so what is checked instead is the
;; assumption the rest of the tree makes: that the standard rules' masks are the
;; ones the binding constants name.  A keymap compiled from a rules file that
;; ordered its modifiers differently would mis-dispatch every Alt binding, and a
;; wrong constant is much harder to find than a failed load.

;; Signal KEYMAP-ERROR unless KEYMAP gives Shift, Control, Mod1 and Mod4 the
;; masks the +MODIFIER-*+ constants claim, and return KEYMAP.
(defun check-modifier-masks (&optional (keymap (default-keymap)))
  (dolist (pair `((:shift . ,+modifier-shift+) (:control . ,+modifier-control+)
                  (:mod1 . ,+modifier-mod1+) (:mod4 . ,+modifier-mod4+)))
    (let ((actual (keymap-modifier-mask keymap (car pair))))
      (unless (= actual (cdr pair))
        (error 'keymap-error
               :detail (format nil "~A is mask #x~X in this keymap, not #x~X"
                               (car pair) actual (cdr pair))))))
  keymap)

(eval-when (:load-toplevel :execute)
  (check-modifier-masks))
