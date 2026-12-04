;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The configuration file: reading it as data, checking it, and applying it.
;;;;
;;;; The file is a sequence of s-expressions in a small declarative dialect:
;;;;
;;;;   (layout :default :master :master-count 1 :master-ratio 0.6 :gaps 8)
;;;;   (workspace-layout "3" :master :master-count 2)
;;;;   (bind "Super+Return" (quit))
;;;;
;;;; Reading is deliberately not evaluation.  *READ-EVAL* is NIL, the readtable has no
;;;; # dispatch macros at all, the symbols land in COPPICE.CONFIG, the file is capped
;;;; in size and nesting depth, and every form is checked against a schema with named
;;;; keys and types before anything is applied.  A binding's action is a command form
;;;; naming an exported function, not Lisp to run: a config file pasted from a stranger
;;;; cannot execute code.
;;;;
;;;; Checking never has side effects.  Parsing produces a CONFIG describing what the
;;;; file asks for; APPLY-CONFIG is the only function that touches the compositor, and
;;;; it runs once the whole file has been validated.

(in-package #:cl-user)

(in-package #:coppice)

;;; ---------------------------------------------------------------------------
;;; Conditions
;;; ---------------------------------------------------------------------------

(define-condition config-error (error)
  ((file :initarg :file :initform nil :reader config-error-file)
   (line :initarg :line :initform nil :reader config-error-line)
   (form :initarg :form :initform nil :reader config-error-form)
   (expected :initarg :expected :initform nil :reader config-error-expected)
   (got :initarg :got :initform nil :reader config-error-got)
   (hint :initarg :hint :initform nil :reader config-error-hint)
   (detail :initarg :detail :initform "invalid configuration"
           :reader config-error-detail))
  (:report (lambda (condition stream)
             (format stream "~A~@[~D~]: ~A"
                     (or (config-error-file condition) "config")
                     (config-error-line condition)
                     (config-error-detail condition))
             (when (config-error-hint condition)
               (format stream " (~A)" (config-error-hint condition)))))
  (:documentation
   "A configuration file that cannot be used.

FILE and LINE say where; FORM is the offending form; EXPECTED and GOT are the schema's
answer and the file's; HINT is a suggestion a person can act on; DETAIL is the sentence
the report prints."))

(defun config-fail (detail &key file line form expected got hint)
  "Signal a CONFIG-ERROR with the given context."
  (error 'config-error :file file :line line :form form
                       :expected expected :got got :hint hint :detail detail))

;;; ---------------------------------------------------------------------------
;;; The readtable and the reader
;;; ---------------------------------------------------------------------------
;;
;; The reader runs in a readtable with every # dispatch macro removed.  That covers
;; #. (reader evaluation) and also #', #x, #\ and the rest: a configuration file is
;; data, and there is no data a config needs that # spells.

(in-package #:coppice.config)

(defun fail (detail &rest arguments)
  "Signal a COPPICE:CONFIG-ERROR with DETAIL and the given initargs."
  (apply #'error 'coppice:config-error :detail detail arguments))

(defparameter +max-file-size+ (* 512 1024)
  "Largest configuration file that is read, in octets.")

(defparameter +max-form-depth+ 32
  "Deepest nesting a configuration form may have.")

(defparameter +max-form-count+ 4096
  "Largest number of top-level forms a configuration file may hold.")

(defun forbidden-reader-macro (stream sub-character argument)
  "Refuse the # dispatch macro named by SUB-CHARACTER."
  (declare (ignore stream argument))
  (error 'coppice:config-error
         :detail (format nil "the #~C reader macro is not allowed in a configuration file"
                         sub-character)))

(defun make-config-readtable ()
  "A readtable in which every # dispatch macro signals a CONFIG-ERROR.

Returns the readtable.  The standard syntax for lists, symbols, strings and numbers is
kept, because a configuration file is made of those."
  (let ((readtable (copy-readtable nil)))
    (loop for code from 0 below 256
          for character = (code-char code)
          when (and character (get-dispatch-macro-character #\# character readtable))
            do (set-dispatch-macro-character #\# character
                                             #'forbidden-reader-macro readtable))
    readtable))

(defparameter *config-readtable* (make-config-readtable)
  "The readtable READ-CONFIG-FILE binds.")

(defun form-depth (form)
  "How deeply FORM nests, a list of atoms being depth 1.

A dotted form is refused by the caller, so every FORM here is a proper list."
  (if (consp form)
      (1+ (loop for item in form maximize (form-depth item)))
      0))

(defun proper-list-p (thing)
  "True when THING is a proper list."
  (and (listp thing)
       (loop for tail = thing then (cdr tail)
             while (consp tail)
             finally (return (null tail)))))

(defun skip-space-and-comments (stream)
  "Advance STREAM past whitespace and ; comments, and return nothing.

This is what lets READ-CONFIG-FILE report the line a form *starts* on: the position
after this call is the form's first character, not the tail of the previous line."
  (loop for character = (peek-char nil stream nil nil)
        while character
        do (cond
             ((member character '(#\Space #\Tab #\Newline #\Return #\Page))
              (read-char stream))
             ((char= character #\;)
              (read-line stream nil nil))
             (t (return)))))

(defun line-number (source position)
  "The one-based line number of POSITION in SOURCE."
  (1+ (count #\Newline source :end (min position (length source)))))

(defun read-config-file (path)
  "Read PATH as configuration data and return its forms and their line numbers.

PATH is a pathname or a string.  *READ-EVAL* is NIL, every # dispatch macro is refused,
the symbols are read into COPPICE.CONFIG, and a file larger than +MAX-FILE-SIZE+ or a
form deeper than +MAX-FORM-DEPTH+ or a file with more than +MAX-FORM-COUNT+ forms is a
CONFIG-ERROR.  Returns two values, the forms and the one-based line each starts on.
Signals CONFIG-ERROR for a missing file and for any reader error."
  (let ((path (pathname path)))
    (when (> (or (ignore-errors
                   (with-open-file (stream path :direction :input
                                                :element-type '(unsigned-byte 8)
                                                :if-does-not-exist nil)
                     (and stream (file-length stream))))
                 0)
             +max-file-size+)
      (fail (format nil "the file is larger than ~D octets" +max-file-size+)
                   :file (namestring path)))
    (handler-case
        (let ((source (uiop:read-file-string path)))
          (with-input-from-string (stream source)
            (let ((*read-eval* nil)
                  (*package* (find-package "COPPICE.CONFIG"))
                  (*readtable* *config-readtable*)
                  (forms '())
                  (lines '()))
              (loop for count from 0
                    do (skip-space-and-comments stream)
                       (let ((start (file-position stream)))
                         (when (eq (peek-char nil stream nil :eof) :eof)
                           (return))
                         (let ((form (read stream nil :eof)))
                           (when (eq form :eof) (return))
                           (when (>= count +max-form-count+)
                             (fail
                              (format nil "the file has more than ~D forms" +max-form-count+)
                              :file (namestring path)
                              :line (line-number source start)))
                           (unless (proper-list-p form)
                             (fail "a configuration form must be a proper list"
                                   :file (namestring path)
                                   :line (line-number source start)
                                   :form form))
                           (when (> (form-depth form) +max-form-depth+)
                             (fail
                              (format nil "the form nests deeper than ~D levels"
                                      +max-form-depth+)
                              :file (namestring path)
                              :line (line-number source start)
                              :form form))
                           (push form forms)
                           (push (line-number source start) lines))))
              (values (nreverse forms) (nreverse lines)))))
      (coppice:config-error (condition) (error condition))
      (error (condition)
        (fail (format nil "~A" condition)
                     :file (namestring path))))))

(in-package #:coppice)

;;; ---------------------------------------------------------------------------
;;; The schema
;;; ---------------------------------------------------------------------------

(defun layout-type-p (value)
  "True when VALUE names a layout this image has registered.

The registry is the answer rather than a list in this file: each policy registers itself
when its source loads (LAYOUT.lisp and src/layouts/), and a policy a user defines with
DEFINE-LAYOUT is therefore nameable in a configuration with no change here."
  (and (keywordp value) (member value (layout-types)) t))

(defparameter *layout-keys*
  '((:master-count . positive-integer)
    (:master-ratio . ratio)
    (:gaps . non-negative-integer)
    (:margin . non-negative-integer)
    (:column-width . positive-integer)
    (:step . non-negative-integer))
  "The options a layout section accepts, and the type each value must have.

The list is shared by every policy, and a policy reads the keys it knows: :MASTER-COUNT
and :MASTER-RATIO for master and stack, :COLUMN-WIDTH for scrolling, :STEP for stacking,
:GAPS and :MARGIN for all of them.  A key a policy does not read is accepted and
forgotten, because a schema that grew a key per policy would refuse a file that names a
key its chosen layout does not use -- and a user switching between two policies would
have to edit the file rather than the type.")

(defparameter *schema*
  `((:layout
     :positional ((:name . layout-name) (:type . layout-type))
     :keys ,*layout-keys*)
    (:workspace-layout
     :positional ((:workspace . workspace-name) (:type . layout-type))
     :keys ,*layout-keys*)
    (:bind
     :positional ((:key . key-spec) (:action . command-form))
     :keys ()))
  "The configuration dialect: every section, its positional arguments and its keys.

A section is a proper list whose head names it, followed by exactly the positional
arguments its entry lists, followed by a keyword/value plist whose keys are all in its
:KEYS.  An unknown section, an unknown key or a wrong type is an error naming what was
expected and, where possible, what was probably meant.")

(defparameter *modifier-names*
  `(("ALT" . ,input:+modifier-mod1+)
    ("META" . ,input:+modifier-mod1+)
    ("MOD1" . ,input:+modifier-mod1+)
    ("SUPER" . ,input:+modifier-mod4+)
    ("LOGO" . ,input:+modifier-mod4+)
    ("MOD4" . ,input:+modifier-mod4+)
    ("CTRL" . ,input:+modifier-control+)
    ("CONTROL" . ,input:+modifier-control+)
    ("SHIFT" . ,input:+modifier-shift+))
  "Modifier names a binding key may use, and the mask each sets.

Matching in the compositor is exact on the modifier mask, so the order names appear in
does not matter; the last name in a key specification is the key itself.")

(defparameter *command-schema*
  '(("QUIT" :function coppice:quit :arguments ())
    ("SWITCH-WORKSPACE" :function coppice:switch-workspace
     :arguments (workspace))
    ("FOCUS-NEXT-WINDOW" :function coppice:focus-next-window :arguments ())
    ("FOCUS-PREVIOUS-WINDOW" :function coppice:focus-previous-window :arguments ()))
  "The commands a binding action may call.

An action is `(COMMAND ARGUMENT...)`, and the command must be one of these with the
argument count its entry lists.  A command form is data until APPLY-CONFIG turns it
into a closure, which is what keeps a config file from being code.")

;;; ---------------------------------------------------------------------------
;;; Suggestions and small checks
;;; ---------------------------------------------------------------------------

(defun levenshtein (a b)
  "The edit distance between strings A and B."
  (let* ((la (length a))
         (lb (length b))
         (previous (make-array (1+ lb) :initial-contents (loop for j to lb collect j)))
         (current (make-array (1+ lb))))
    (loop for i from 1 to la
          do (setf (aref current 0) i)
             (loop for j from 1 to lb
                   for cost = (if (char-equal (char a (1- i)) (char b (1- j))) 0 1)
                   do (setf (aref current j)
                            (min (1+ (aref current (1- j)))
                                 (1+ (aref previous j))
                                 (+ cost (aref previous (1- j))))))
             (rotatef previous current))
    (aref previous lb)))

(defun closest-name (name candidates)
  "The candidate closest to NAME, or NIL when none is close enough.

NAMES and CANDIDATES are compared case-insensitively.  A candidate wins when the edit
distance is at most 2 or when it starts with NAME, which covers both a typo
(:master-cont) and a truncation (:master)."
  (let* ((name (string-upcase name))
         (best nil)
         (best-distance 3))
    (dolist (candidate candidates)
      (let* ((candidate (string-upcase candidate))
             (distance (levenshtein name candidate)))
        (when (or (<= distance 2)
                  (and (<= (length name) (length candidate))
                       (string= name candidate :end2 (length name))))
          (when (< distance best-distance)
            (setf best candidate best-distance distance)))))
    best))

(defun check-key-spec (spec file line)
  "Parse SPEC, a key specification such as \"Super+Shift+1\".

Returns two values, the modifier mask and the key name.  A name that is not a string,
an unknown modifier, a repeated modifier and an empty key name are CONFIG-ERRORS."
  (unless (and (stringp spec) (plusp (length spec)))
    (config-fail "a binding key must be a non-empty string"
                 :file file :line line :expected "a key such as \"Super+Return\"" :got spec))
  (let* ((parts (uiop:split-string spec :separator "+"))
         (key (string-trim " " (first (last parts))))
         (modifiers (butlast parts))
         (mask 0)
         (seen '()))
    (when (zerop (length key))
      (config-fail "a binding key cannot be empty" :file file :line line :got spec))
    (dolist (name modifiers)
      (let* ((name (string-upcase (string-trim " " name)))
             (entry (assoc name *modifier-names* :test #'string=)))
        (unless entry
          (config-fail (format nil "unknown modifier ~S in ~S" name spec)
                       :file file :line line :expected "a modifier name" :got name
                       :hint (let ((close (closest-name name (mapcar #'car *modifier-names*))))
                               (and close (format nil "did you mean ~A?" close)))))
        (when (member name seen :test #'string=)
          (config-fail (format nil "the modifier ~S appears twice in ~S" name spec)
                       :file file :line line :got spec))
        (push name seen)
        (setf mask (logior mask (cdr entry)))))
    (values mask key)))

(defun check-value (type value section key file line)
  "Check VALUE against TYPE and return it, or signal a CONFIG-ERROR.

TYPE is one of the type names the schema uses.  SECTION and KEY name where the value
was found, and FILE and LINE locate it for the report."
  (flet ((wrong (expected)
           (config-fail (format nil "~A ~A must be ~A, not ~S" key section expected value)
                        :file file :line line :expected expected :got value)))
    (ecase type
      (layout-name
       (unless (eq value :default)
         (config-fail "only the layout named :default can be configured"
                      :file file :line line :expected :default :got value
                      :hint "write (layout :default :master ...)"))
       value)
      (layout-type
       (unless (layout-type-p value)
         (config-fail (format nil "unknown layout type ~S" value)
                      :file file :line line
                      :expected (format nil "one of ~{~S~^, ~}" (layout-types))
                      :got value
                      :hint (let ((close (closest-name (string value)
                                                       (mapcar #'string (layout-types)))))
                              (and close (format nil "did you mean :~A?"
                                                 (string-downcase close))))))
       value)
      (workspace-name
       (unless (and (stringp value) (plusp (length value)))
         (wrong "a non-empty workspace name"))
       value)
      (positive-integer
       (unless (and (integerp value) (plusp value)) (wrong "a positive integer"))
       value)
      (non-negative-integer
       (unless (and (integerp value) (not (minusp value)))
         (wrong "a non-negative integer"))
       value)
      (ratio
       (unless (and (realp value) (<= 0.1 value 0.9)) (wrong "a number from 0.1 to 0.9"))
       (coerce value 'single-float))
      (key-spec (progn (check-key-spec value file line) value))
      (command-form value))))

(defun check-command (form known-workspaces file line)
  "Check that FORM is an allowed command form and return its function and arguments.

KNOWN-WORKSPACES, when non-NIL, is the list of workspace names that exist, so that a
:SWITCH-WORKSPACE argument can be checked against them.  Returns two values, the
function designator and the argument list."
  (unless (and (config:proper-list-p form) (consp form) (symbolp (first form)))
    (config-fail "a binding action must be a command form such as (quit)"
                 :file file :line line :expected "a command form" :got form))
  (let* ((name (symbol-name (first form)))
         (entry (assoc name *command-schema* :test #'string=)))
    (unless entry
      (config-fail (format nil "unknown command ~S" (first form))
                   :file file :line line
                   :expected "a command from the configuration dialect"
                   :got (first form)
                   :hint (let ((close (closest-name name (mapcar #'first *command-schema*))))
                           (and close (format nil "did you mean ~A?" close)))))
    (let ((arguments (rest form))
          (validators (getf (rest entry) :arguments)))
      (unless (= (length arguments) (length validators))
        (config-fail (format nil "~A takes ~D argument~:P, not ~D"
                             name (length validators) (length arguments))
                     :file file :line line :expected validators :got arguments))
      (loop for argument in arguments
            for validator in validators
            do (ecase validator
                 (workspace
                  (cond
                    ((stringp argument)
                     (when (and known-workspaces
                                (not (member argument known-workspaces :test #'string=)))
                       (config-fail (format nil "there is no workspace named ~S" argument)
                                    :file file :line line
                                    :expected (format nil "one of ~{~S~^, ~}" known-workspaces)
                                    :got argument)))
                    ((integerp argument)
                     (when (and known-workspaces
                                (not (<= 0 argument (1- (length known-workspaces)))))
                       (config-fail (format nil "there is no workspace at index ~D" argument)
                                    :file file :line line
                                    :expected (format nil "an index from 0 to ~D"
                                                      (1- (length known-workspaces)))
                                    :got argument)))
                    (t (config-fail "a workspace argument is a name or an index"
                                    :file file :line line
                                    :expected "a string or an integer" :got argument))))))
      (values (getf (rest entry) :function) arguments))))

;;; ---------------------------------------------------------------------------
;;; Parsing
;;; ---------------------------------------------------------------------------

(defun find-section (name)
  "The schema entry whose section name is NAME, compared case-insensitively."
  (find (string-upcase (string name)) *schema*
        :key (lambda (entry) (string-upcase (string (first entry))))
        :test #'string=))

(defun section-keys (entry)
  "The option keys ENTRY allows, as keywords."
  (mapcar #'car (getf (rest entry) :keys)))

(defun check-options (options entry file line section-name)
  "Check OPTIONS, a keyword/value list, against ENTRY's allowed keys and types.

Returns the plist of checked options.  An odd list, a non-keyword key, an unknown key
and a repeated key are CONFIG-ERRORS; an unknown key names the closest known one."
  (unless (evenp (length options))
    (config-fail (format nil "~A has a key with no value" section-name)
                 :file file :line line :form options
                 :expected "keyword/value pairs" :got options))
  (loop for (key value) on options by #'cddr
        do (unless (keywordp key)
             (config-fail (format nil "~A's options are keywords, and ~S is not one"
                                  section-name key)
                          :file file :line line :expected "a keyword" :got key))
           (let ((type (cdr (assoc key (getf (rest entry) :keys)))))
             (unless type
               (config-fail (format nil "unknown option ~S for ~A" key section-name)
                            :file file :line line
                            :expected (section-keys entry) :got key
                            :hint (let ((close (closest-name (symbol-name key)
                                                             (mapcar #'symbol-name
                                                                     (section-keys entry)))))
                                    (and close (format nil "did you mean :~A?"
                                                       (string-downcase close))))))
             (check-value type value section-name key file line)))
  options)

(defun layout-spec (type options)
  "The plist a layout section describes: its TYPE and the options the file gave.

:GAPS and :MARGIN are always present (0 when the file was silent) because every policy
reads them; the rest are passed through as written, so a policy reads :MASTER-COUNT or
:COLUMN-WIDTH or :STEP and ignores what it does not use.  LAYOUT-FROM-SPEC hands the
plist to the registry, which is why adding a policy needs no change here."
  (let ((spec (copy-list options)))
    (unless (member :gaps spec)
      (setf spec (append spec (list :gaps 0))))
    (unless (member :margin spec)
      (setf spec (append spec (list :margin 0))))
    (list* :type type spec)))

(defun validate-form (form line file known-workspaces)
  "Check one configuration FORM and return the section it describes.

The result is a plist whose :KIND is :LAYOUT, :WORKSPACE-LAYOUT or :BIND, with the
validated values under keys of their own.  Signals CONFIG-ERROR for anything the schema
does not allow."
  (unless (and (config:proper-list-p form) (consp form) (symbolp (first form)))
    (config-fail "a configuration form must start with a section name"
                 :file file :line line :form form))
  (let* ((section-name (string-downcase (symbol-name (first form))))
         (entry (find-section section-name)))
    (unless entry
      (config-fail (format nil "unknown configuration section ~S" (first form))
                   :file file :line line :form form
                   :expected (mapcar #'first *schema*)
                   :hint (let ((close (closest-name (symbol-name (first form))
                                                    (mapcar (lambda (e)
                                                              (symbol-name (first e)))
                                                            *schema*))))
                           (and close (format nil "did you mean (~A ...)?" close)))))
    (let* ((positionals (getf (rest entry) :positional))
           (given (rest form)))
      (when (< (length given) (length positionals))
        (config-fail (format nil "~A needs ~D argument~:P" section-name (length positionals))
                     :file file :line line :form form))
      (let* ((arguments (subseq given 0 (length positionals)))
             (options (nthcdr (length positionals) given))
             (argument-values (loop for argument in arguments
                                    for (name . type) in positionals
                                    collect (check-value type argument section-name name file line)))
             (options (check-options options entry file line section-name)))
        (ecase (intern (string-upcase section-name) :keyword)
          (:layout
           (list :kind :layout :line line
                 :spec (layout-spec (second argument-values) options)))
          (:workspace-layout
           (let ((workspace (first argument-values)))
             (when (and known-workspaces
                        (not (member workspace known-workspaces :test #'string=)))
               (config-fail (format nil "there is no workspace named ~S" workspace)
                            :file file :line line
                            :expected (format nil "one of ~{~S~^, ~}" known-workspaces)
                            :got workspace))
             (list :kind :workspace-layout :line line
                 :workspace workspace
                 :spec (layout-spec (second argument-values) options))))
          (:bind
           (multiple-value-bind (modifiers key-name)
               (check-key-spec (first argument-values) file line)
             (multiple-value-bind (function arguments)
                 (check-command (second argument-values) known-workspaces file line)
               (list :kind :bind :line line
                     :key key-name :modifiers modifiers
                     :function function :arguments arguments
                     :description (string-downcase
                                   (symbol-name (first (second argument-values)))))))))))))

(defclass config ()
  ((path :initarg :path :reader config-path)
   (default-layout :initarg :default-layout :initform nil :reader config-default-layout)
   (workspace-layouts :initarg :workspace-layouts :initform nil
                      :reader config-workspace-layouts)
   (bindings :initarg :bindings :initform nil :reader config-bindings)
   (section-count :initarg :section-count :initform 0 :reader config-section-count))
  (:documentation
   "A configuration file that has been read and checked.

PATH is where it came from.  DEFAULT-LAYOUT is a layout specification plist, or NIL
for the built-in default.  WORKSPACE-LAYOUTS is an alist from workspace name to a
layout specification.  BINDINGS is a list of checked binding objects, in file order.
Nothing here has touched a compositor: APPLY-CONFIG is the step that does."))

(defstruct (config-binding (:constructor make-config-binding
                              (key modifiers function description)))
  "One checked binding: KEY with MODIFIERS runs FUNCTION, described by DESCRIPTION."
  key modifiers function description)

(defun workspace-names (count)
  "The default names of COUNT workspaces, as strings: \"1\" through \"N\"."
  (loop for index below count collect (format nil "~D" (1+ index))))

(defun parse-config (path &key known-workspaces)
  "Read and check the configuration at PATH and return a CONFIG.

KNOWN-WORKSPACES, when non-NIL, is the list of workspace names that will exist; a
workspace named by the file must be one of them.  Nothing is applied.  Signals
CONFIG-ERROR for a missing file or any invalid form."
  (multiple-value-bind (forms lines) (config:read-config-file path)
    (let ((file (namestring (pathname path)))
          (default-layout nil)
          (workspace-layouts '())
          (bindings '())
          (count 0))
      (loop for form in forms
            for line in lines
            for section = (validate-form form line file known-workspaces)
            do (incf count)
               (ecase (getf section :kind)
                 (:layout
                  (when default-layout
                    (config-fail "the default layout is configured more than once"
                                 :file file :line line :form form))
                  (setf default-layout (getf section :spec)))
                 (:workspace-layout
                  (let ((workspace (getf section :workspace)))
                    (when (assoc workspace workspace-layouts :test #'string=)
                      (config-fail (format nil "workspace ~S has two layouts" workspace)
                                   :file file :line line :form form))
                    (push (cons workspace (getf section :spec)) workspace-layouts)))
                 (:bind
                  (let ((key (getf section :key))
                        (modifiers (getf section :modifiers)))
                    (when (find-if (lambda (binding)
                                     (and (string-equal key (config-binding-key binding))
                                          (= modifiers (config-binding-modifiers binding))))
                                   bindings)
                      (config-fail (format nil "~S is bound more than once" key)
                                   :file file :line line :form form))
                    (let ((function (getf section :function))
                          (arguments (copy-list (getf section :arguments))))
                      (push (make-config-binding key modifiers
                                                 (lambda () (apply function arguments))
                                                 (getf section :description))
                            bindings))))))
      (make-instance 'config
                     :path (pathname path)
                     :default-layout default-layout
                     :workspace-layouts (nreverse workspace-layouts)
                     :bindings (nreverse bindings)
                     :section-count count))))

(defun default-config-file (&key (config-home (uiop:getenv "XDG_CONFIG_HOME")))
  "The configuration file to use when none is named.

CONFIG-HOME defaults to $XDG_CONFIG_HOME and falls back to ~/.config, as the XDG base
directory specification says.  Returns a pathname."
  (merge-pathnames
   "coppice/init.lisp"
   (uiop:ensure-directory-pathname
    (or (and config-home (plusp (length config-home)) config-home)
        (merge-pathnames ".config/" (user-homedir-pathname))))))

(defun load-config-for-start (path workspace-count)
  "The CONFIG a session should start with, or NIL for the built-in defaults.

PATH is a pathname, a string, :DEFAULT or NIL.  :DEFAULT reads DEFAULT-CONFIG-FILE and
answers NIL when it does not exist, so a session without a config file starts on the
defaults; NIL means no file at all; any other path must exist and be valid.  WORKSPACE-COUNT is how many
workspaces the session will create, for the referential check."
  (cond
    ((eq path :default)
     (let ((default (default-config-file)))
       (when (probe-file default)
         (parse-config default :known-workspaces (workspace-names workspace-count)))))
    ((null path) nil)
    (t (parse-config path :known-workspaces (workspace-names workspace-count)))))

;;; ---------------------------------------------------------------------------
;;; Applying
;;; ---------------------------------------------------------------------------

(defun layout-from-spec (spec)
  "The layout SPEC describes, as an object.

SPEC is a plist whose :TYPE a policy registered itself under and whose other keys are
that policy's options.  There is no case analysis here: the registry constructs the
layout, so a built-in policy and a user's are built by the same call."
  (make-layout (or (getf spec :type) :master) spec))

(defun apply-config (compositor config)
  "Apply CONFIG to COMPOSITOR and return COMPOSITOR.

The compositor's default bindings are reinstalled first, then the configuration's
bindings are added on top, so removing a configuration binding restores the default it
overrode.  Every workspace gets the configured default layout, and a workspace named by
the file gets its own; the windows are laid out again and a frame is requested.  CONFIG
may be NIL, which restores the built-in defaults.  The bindings this function installed
are remembered on the compositor, which is what lets a later application remove exactly
them."
  (dolist (binding (compositor-config-bindings compositor))
    (cf:remove-keybinding compositor (car binding) :modifiers (cdr binding)))
  (setf (compositor-config-bindings compositor) nil)
  (install-keybindings compositor)
  (let ((default (and config (config-default-layout config))))
    (dolist (output (compositor-outputs compositor))
      (dolist (workspace (coerce (output-workspaces output) 'list))
        (let ((spec (and config
                         (cdr (assoc (workspace-name workspace)
                                     (config-workspace-layouts config)
                                     :test #'string=)))))
          (setf (workspace-layout workspace)
                (layout-from-spec (or spec default)))))))
  (when config
    (dolist (binding (config-bindings config))
      (cf:add-keybinding compositor (config-binding-key binding)
                         (config-binding-function binding)
                         :modifiers (config-binding-modifiers binding)
                         :description (config-binding-description binding))
      (push (cons (config-binding-key binding) (config-binding-modifiers binding))
            (compositor-config-bindings compositor))))
  (setf (compositor-config compositor) config)
  (apply-layout compositor)
  compositor)

;;; ---------------------------------------------------------------------------
;;; Queries and the command line's check
;;; ---------------------------------------------------------------------------

(defun current-config (&optional (compositor *compositor*))
  "The configuration COMPOSITOR is running, or NIL for the built-in defaults.

COMPOSITOR defaults to *COMPOSITOR*, so (CURRENT-CONFIG) answers for the running
session.  The result is a CONFIG, whose PATH and slot readers describe what was
applied."
  (and compositor (compositor-config compositor)))

(defun config-schema ()
  "The configuration dialect, as data.

Returns the schema every section is checked against: each entry names the section, its
positional arguments and their types, and the keys it accepts and their types.  The
list is the source of truth for the documentation and for the checker."
  *schema*)

(defun check-config (path &key known-workspaces)
  "Check the configuration at PATH without applying it.

Returns two values: true and the CONFIG when the file is valid, or NIL and the
CONFIG-ERROR when it is not.  KNOWN-WORKSPACES has the same meaning as in
PARSE-CONFIG."
  (handler-case
      (values t (parse-config path :known-workspaces known-workspaces))
    (config-error (condition)
      (values nil condition))))

(defun report-config-check (path)
  "Check PATH and write the verdict, returning 0 for valid and 1 for invalid.

A missing default file is not a failure: it means the built-in defaults apply.  An
explicitly named file that is missing is a failure, because a misspelled path should
not read as a valid empty configuration."
  (let* ((default-p (null path))
         (path (or path (default-config-file))))
    (if (and default-p (not (probe-file path)))
        (progn
          (format t "config: no file at ~A; the built-in defaults apply~%" path)
          0)
        (multiple-value-bind (valid result) (check-config path)
          (if valid
              (progn
                (format t "config: ~A: ~D section~:P~%" path
                        (config-section-count result))
                0)
              (progn
                (format *error-output* "~A~%" result)
                1))))))
