;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Schema to Lisp source: write a WL-PROTOCOL out as a Lisp file.
;;;;
;;;; The protocol usually arrives parsed from XML, but the emitter never looks
;;;; at XML.  It walks the schema objects and prints one DEFINE-INTERFACE,
;;;; DEFINE-ENUM, DEFINE-REQUEST or DEFINE-EVENT form per node, plus the names
;;;; code wants to mention: a package per protocol, a version constant, an
;;;; opcode constant and a generic function per message, and a constant per
;;;; enum entry.
;;;;
;;;; Two properties are load-bearing:
;;;;
;;;;   1. Loading the generated file yields metadata identical to the schema it
;;;;      came from, so generation is a re-spelling of the schema and never a
;;;;      second opinion about its meaning.
;;;;   2. The generated text is a function of the schema and the arguments alone
;;;;      -- no timestamps, no paths in the body -- so a rebuild is
;;;;      reproducible and a diff means a schema change.
;;;;
;;;; docs/protocol-layer.md §4 has the schema-to-code picture.

(in-package #:wayland.codegen)

(defparameter *generated-by* "cl-wayland-asdf"
  "The generator name written into the header comment of every generated file.")

;;; ---------------------------------------------------------------------------
;;; Naming
;;; ---------------------------------------------------------------------------

(defun protocol-package-name (protocol)
  "Return the name of the package that PROTOCOL's symbols live in.

PROTOCOL is a WL-PROTOCOL.  The name is the protocol's Lisp name upcased, so
\"wayland\" gives \"WAYLAND\" and \"xdg_shell\" gives \"XDG-SHELL\".  The name
comes back as a string."
  (string-upcase (lisp-name-of (protocol-name protocol))))

(defun interface-lisp-name (interface)
  (lisp-name-of (interface-name interface)))

(defun message-lisp-name (message)
  (lisp-name-of (message-name message)))

(defun message-symbol-name (interface message)
  "Return the name of MESSAGE's generic function, e.g. \"wl-surface.attach\"."
  (format nil "~A.~A" (interface-lisp-name interface) (message-lisp-name message)))

(defun enum-symbol-name (interface enum)
  (format nil "~A.~A" (interface-lisp-name interface) (lisp-name-of (enum-name enum))))

;;; ---------------------------------------------------------------------------
;;; Emitting
;;; ---------------------------------------------------------------------------

(defun write-lisp-string (string stream)
  "Write STRING to STREAM as a Lisp string literal, escapes and all.

Descriptions and summaries in the protocol XML contain newlines and quotes; the
printer spells them out so the generated file reads back as the same text."
  (write string :stream stream :escape t :readably t))

(defparameter +plain-token-characters+
  "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-_.+=*/<>!?%&@$")

(defun plain-token-p (name)
  "Return true when NAME can be written as a bare symbol token and read back as
one.

Enum entries named \"90\" are why this exists: an unescaped 90 reads back as the
number ninety, and the generated file then fails in a confusing place."
  (and (plusp (length name))
       (not (member name '("." "..") :test #'string=))
       (not (digit-char-p (char name 0)))
       (not (char= (char name 0) #\.))
       (every (lambda (character)
                (find character +plain-token-characters+ :test #'char=))
              name)
       (not (find #\| name))
       (not (find #\\ name))))

(defun write-symbol-name (name stream)
  "Write NAME to STREAM as a symbol token, bar-quoting it when it must be.

A name that PLAIN-TOKEN-P rejects goes inside vertical bars, so the reader
recovers one symbol instead of a number, a dot form or two tokens."
  (if (plain-token-p name)
      (write-string name stream)
      (progn
        (write-string "|" stream)
        (write-string name stream)
        (write-string "|" stream))))

(defun write-keyword (keyword stream)
  "Write KEYWORD to STREAM as a keyword literal, colon included.

~A prints a keyword by its name alone, and the generated file needs the colon."
  (write-string ":" stream)
  (write-string (string-downcase (symbol-name keyword)) stream))

(defun write-argument-spec (argument stream)
  "Write ARGUMENT to STREAM in the DEFINE-REQUEST argument spelling.

An object argument comes out as
(buffer :object :interface \"wl_buffer\" :allow-null t).  The :interface,
:allow-null, :enum and :summary options appear only when ARGUMENT carries them,
so the generated form stays as short as the schema allows."
  (write-string "(" stream)
  (write-symbol-name (lisp-name-of (arg-name argument)) stream)
  (write-string " " stream)
  (write-keyword (arg-type argument) stream)
  (when (arg-interface argument)
    (format stream " :interface ")
    (write-lisp-string (arg-interface argument) stream))
  (when (arg-allow-null argument)
    (write-string " :allow-null t" stream))
  (when (arg-enum argument)
    (format stream " :enum ")
    (write-lisp-string (arg-enum argument) stream))
  (when (arg-summary argument)
    (write-string " :summary " stream)
    (write-lisp-string (arg-summary argument) stream))
  (write-string ")" stream))

(defun write-documentation-option (documentation stream indent)
  (when documentation
    (format stream "~&~A(:documentation " indent)
    (write-lisp-string documentation stream)
    (write-string ")" stream)))

(defun emit-interface (interface stream)
  (format stream "~&;;; ~A~%~%" (interface-name interface))
  (format stream "(define-interface ")
  (write-symbol-name (interface-lisp-name interface) stream)
  (terpri stream)
  (format stream "    (:version ~D)~%" (interface-version interface))
  (format stream "    (:wire-name ")
  (write-lisp-string (interface-name interface) stream)
  (write-string ")" stream)
  (write-documentation-option (interface-description interface) stream "    ")
  (format stream ")~%"))

(defun emit-enum (interface enum stream)
  (format stream "~&(define-enum ")
  (write-symbol-name (enum-symbol-name interface enum) stream)
  (format stream " ~A~%" (if (enum-bitfield-p enum) "(:bitfield t)" "()"))
  (dolist (entry (enum-entries enum))
    (write-string "  (" stream)
    (write-symbol-name (lisp-name-of (entry-name entry)) stream)
    (format stream " ~D" (entry-value entry))
    (when (> (entry-since entry) 1)
      (format stream " :since ~D" (entry-since entry)))
    (when (entry-summary entry)
      (write-string " :summary " stream)
      (write-lisp-string (entry-summary entry) stream))
    (format stream ")~%"))
  (format stream ")~%~%"))

(defun emit-message (interface message stream)
  (format stream "(~A ("
          (if (eq (message-kind message) :request)
              "define-request"
              "define-event"))
  (write-symbol-name (message-symbol-name interface message) stream)
  (write-string " " stream)
  (write-symbol-name (interface-lisp-name interface) stream)
  (format stream " ~D)~%" (message-opcode message))
  (let ((arguments (message-args message)))
    (if (null arguments)
        (write-string "    ()" stream)
        (progn
          (write-string "    (" stream)
          (loop for argument in arguments
                for tail on arguments
                do (write-argument-spec argument stream)
                   (when (rest tail)
                     (terpri stream)
                     (write-string "     " stream)))
          (write-string ")" stream))))
  (when (> (message-since message) 1)
    (format stream "~&  (:since ~D)" (message-since message)))
  (write-documentation-option (message-description message) stream "  ")
  (format stream ")~%~%"))

;;; ---------------------------------------------------------------------------
;;; The file
;;; ---------------------------------------------------------------------------

(defun protocol-export-names (protocol)
  "Return the names that PROTOCOL's generated package exports, as strings.

PROTOCOL is a WL-PROTOCOL.  For every interface the list holds the interface
symbol, its version constant, one constant per enum entry, and for every
request and event the message symbol with its opcode constant, in the order the
generated file defines them.  Constant names come back lowercase, the way
EMIT-PACKAGE writes them in the DEFPACKAGE :export clause."
  (let ((names '()))
    (dolist (interface (protocol-interfaces protocol))
      (push (interface-lisp-name interface) names)
      (push (string-downcase (version-constant-name (interface-lisp-name interface)))
            names)
      (dolist (enum (interface-enums interface))
        (dolist (entry (enum-entries enum))
          (push (string-downcase
                 (enum-constant-name (interface-lisp-name interface)
                                     (lisp-name-of (enum-name enum))
                                     (lisp-name-of (entry-name entry))))
                names)))
      (dolist (message (append (interface-requests interface)
                               (interface-events interface)))
        (push (message-symbol-name interface message) names)
        (push (string-downcase
               (opcode-constant-name (interface-lisp-name interface)
                                     (message-lisp-name message)))
              names)))
    (nreverse names)))

(defun emit-header (protocol stream)
  (format stream ";;;; Generated from ~A by ~A.  Do not edit.~%"
          (or (protocol-source protocol) "(no source)")
          *generated-by*)
  (format stream ";;;; SPDX-License-Identifier: GPL-3.0-or-later~%")
  (format stream ";;;; Protocol ~S, ~D interface~:P.~%~%"
          (protocol-name protocol)
          (length (protocol-interfaces protocol))))

(defun emit-package (protocol package export stream)
  (format stream "(defpackage #:")
  (write-symbol-name package stream)
  (format stream "~%  (:use #:cl)~%")
  (format stream "  (:import-from #:wayland.protocol~%")
  (format stream "                #:define-interface #:define-enum~%")
  (format stream "                #:define-request #:define-event)~%")
  (when export
    (format stream "  (:export~%")
    (dolist (name (protocol-export-names protocol))
      (format stream "   #:")
      (write-symbol-name name stream)
      (terpri stream))
    (format stream "   )~%"))
  (format stream ")~%~%(in-package #:")
  (write-symbol-name package stream)
  (format stream ")~%~%"))

(defun generate-protocol-text (protocol &key (export t) (package nil))
  "Return the Lisp source text for PROTOCOL as a string.

The text is a complete file: a header comment, a DEFPACKAGE form, then the
DEFINE-* forms for every interface, enum, request and event of PROTOCOL, in
schema order.  PROTOCOL is a WL-PROTOCOL.  When EXPORT is true the package form
carries an :export clause listing every name the file defines.  PACKAGE names
the package the file is read in; when it is NIL the name comes from
PROTOCOL-PACKAGE-NAME.

The result depends on PROTOCOL and these arguments alone, so identical input
gives identical text."
  (let ((package (or package (protocol-package-name protocol))))
    (with-output-to-string (stream)
      (emit-header protocol stream)
      (emit-package protocol package export stream)
      (dolist (interface (protocol-interfaces protocol))
        (emit-interface interface stream)
        (dolist (enum (interface-enums interface))
          (emit-enum interface enum stream))
        (dolist (request (interface-requests interface))
          (emit-message interface request stream))
        (dolist (event (interface-events interface))
          (emit-message interface event stream))))))

(defun generate-protocol-file (protocol path &key (export t) (package nil))
  "Write the Lisp source for PROTOCOL to PATH and return PATH.

Creates any missing directories above PATH and replaces an existing file, whose
contents are the text GENERATE-PROTOCOL-TEXT builds.  PROTOCOL is a
WL-PROTOCOL and PATH a pathname designator; the file is written as UTF-8.
EXPORT and PACKAGE are passed straight through and mean what they mean there.

Returns PATH.  Signals an error if the file cannot be created or opened."
  (ensure-directories-exist path)
  (with-open-file (stream path :direction :output :if-exists :supersede
                               :external-format :utf-8)
    (write-string (generate-protocol-text protocol :export export :package package)
                  stream))
  (finish-output)
  path)
