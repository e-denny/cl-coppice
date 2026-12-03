;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The ASDF component type :WAYLAND-PROTOCOL.  A defsystem component
;;;;
;;;;   (:wayland-protocol "wayland/wayland")
;;;;
;;;; turns wayland/wayland.xml into Lisp source and compiles it the way a
;;;; normal source file is compiled.
;;;;
;;;; The component is a CL-SOURCE-FILE whose source is XML:
;;;;
;;;;   - SOURCE-FILE-TYPE returns "xml", so the component's pathname is
;;;;     <parent>/<name>.xml;
;;;;   - PERFORM on COMPILE-OP parses the XML, writes <name>.lisp into the ASDF
;;;;     output cache, and compiles that file to the fasl ASDF expects.  The
;;;;     XML and the generated Lisp map to the same <name>.fasl through
;;;;     COMPILE-FILE-PATHNAME, so no OUTPUT-FILES method is needed;
;;;;   - LOAD-OP is inherited and loads that fasl.
;;;;
;;;; A component is rebuilt when its XML changes and when the schema parser or
;;;; the code generator changes; INPUT-FILES lists all three.

(in-package #:cl-user)

(defpackage #:wayland.asdf
  (:use #:cl)
  (:documentation "The ASDF component type for protocol XML.")
  (:export #:wayland-protocol
           #:component-export
           #:component-package))

(in-package #:wayland.asdf)

(defclass wayland-protocol (asdf:cl-source-file)
  ((export :initarg :export :initform t :accessor component-export)
   (package :initarg :package :initform nil :accessor component-package))
  (:documentation
   "A protocol XML file that is generated into Lisp and compiled.

The source is <name>.xml; COMPILE-OP writes <name>.lisp from it and compiles
that file into the component's fasl.

EXPORT (initarg :EXPORT, default true, accessor COMPONENT-EXPORT) controls
whether the generated package form exports the names the file defines.  PACKAGE
(initarg :PACKAGE, default NIL, accessor COMPONENT-PACKAGE) names the package
the generated file is read in; NIL takes the name from the protocol itself."))

(defmethod asdf:source-file-type ((component wayland-protocol) (module asdf:module))
  "xml")

(defun generator-input-files ()
  "Return the files whose contents determine the generated text.

These are the sources of the schema parser and the code generator, as absolute
pathnames, and INPUT-FILES adds them to every protocol component.  Without them
ASDF would consider a protocol fasl up to date whenever the XML had not changed,
so an edit to the parser or the generator would silently leave the old generated
code in place, and a downstream system would be compiled against a generic
function lambda list that no longer exists.  A file or system that cannot be
found is skipped."
  (loop for (system . path) in '(("cl-wayland-core" . "src/schema.lisp")
                                 ("cl-wayland-core" . "src/codegen.lisp"))
        for file = (ignore-errors (asdf:system-relative-pathname system path))
        when (and file (probe-file file))
          collect file))

(defmethod asdf:input-files ((operation asdf:compile-op) (component wayland-protocol))
  (append (call-next-method) (generator-input-files)))

;; ASDF resolves a component type to a class by the type's symbol name, looking
;; first in the ASDF package and then in *PACKAGE*.  Register the class under
;; two names: the keyword itself, and the name interned in ASDF (a nickname of
;; ASDF/INTERFACE), which is where cffi-grovel registers its own component
;; types.
(setf (find-class :wayland-protocol) (find-class 'wayland-protocol))
(eval-when (:load-toplevel :execute)
  (setf (find-class (intern "WAYLAND-PROTOCOL" :asdf))
        (find-class 'wayland-protocol)))

(defun generated-source-path (component)
  "Return the pathname of the generated Lisp file for COMPONENT.

The name is the component's XML pathname with type \"lisp\", passed through the
ASDF output translations, so the generated file lands in the cache beside the
fasl compiled from it."
  (asdf:apply-output-translations
   (make-pathname :type "lisp" :defaults (asdf:component-pathname component))))

(defmethod asdf:perform ((operation asdf:compile-op) (component wayland-protocol))
  (let* ((source (asdf:component-pathname component))
         (generated (generated-source-path component))
         (fasl (first (asdf:output-files operation component)))
         ;; cl-wayland-asdf depends on nothing, so the protocol package exists
         ;; only once the consuming system's dependencies have loaded; UIOP
         ;; resolves the function by name for that reason.  Parsing with
         ;; :REGISTER NIL leaves the registry to the generated DEFINE-* forms,
         ;; which run when the fasl is loaded.
         (protocol (uiop:symbol-call "WAYLAND.PROTOCOL" "PARSE-PROTOCOL-FILE"
                                     source :register nil)))
    ;; The generated file goes into the output cache, whose subdirectories may
    ;; not exist yet.
    (ensure-directories-exist fasl)
    (uiop:symbol-call "WAYLAND.CODEGEN" "GENERATE-PROTOCOL-FILE"
                      protocol generated
                      :export (and (component-export component) t)
                      :package (component-package component))
    (compile-file generated :output-file fasl)
    fasl))
