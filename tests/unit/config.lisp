;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Configuration: reading it as data, checking it, and applying it.
;;;;
;;;; The reader is tested on a file, because the thing that matters about it is what it
;;;; refuses (#. and the rest of the dispatch macros, a file that is too big, a form
;;;; that nests too deep) and where it says so (the line a form starts on).  The schema
;;;; is tested on forms, because every error has to name what was wrong and what was
;;;; probably meant.  Applying is tested on a headless compositor, because the claim is
;;;; about the running model: the layouts the workspaces carry and the bindings the
;;;; table answers with.

(in-package #:cl-user)

(defpackage #:wayland.test.config
  (:use #:cl #:rove)
  (:local-nicknames (#:srv #:wayland.server)
                    (#:scene #:cf.scene)
                    (#:kb #:cf.keybindings)
                    (#:input #:cf.input)
                    (#:reactor #:wayland.reactor)
                    (#:cfg #:coppice.config))
  (:documentation "Tests for coppice's configuration reader, schema and application."))

(in-package #:wayland.test.config)

;;; ---------------------------------------------------------------------------
;;; Fixtures
;;; ---------------------------------------------------------------------------

(defvar *directory-counter* 0)

(defun make-test-directory ()
  (let ((path (format nil "/tmp/cl-wayland-config-test-~D-~D/"
                      (get-universal-time) (incf *directory-counter*))))
    (ensure-directories-exist path)
    (wayland.ffi:chmod-path (string-right-trim "/" path) #o700)
    path))

(defmacro with-directory ((directory) &body body)
  `(let ((,directory (make-test-directory)))
     (unwind-protect (locally ,@body)
       (ignore-errors (uiop:delete-directory-tree (pathname ,directory)
                                                  :validate t)))))

(defun write-config (directory text &key (name "init.lisp"))
  "Write TEXT as a configuration file in DIRECTORY and return its pathname."
  (let ((path (merge-pathnames name directory)))
    (with-open-file (stream path :direction :output :if-exists :supersede
                                 :if-does-not-exist :create)
      (write-string text stream))
    path))

(defun check-fails (text &key (known-workspaces nil) (hint nil))
  "Parse TEXT and return the CONFIG-ERROR it signals, asserting it signals one.

When HINT is given, the condition's hint must contain it."
  (with-directory (directory)
    (let ((path (write-config directory text)))
      (handler-case
          (progn (coppice:parse-config path :known-workspaces known-workspaces)
                 (error "expected ~S to be refused" text))
        (coppice:config-error (condition)
          (when hint
            (ok (search hint (or (coppice:config-error-hint condition) "") :test #'char-equal)
                (format nil "the error names ~S, got ~S" hint
                        (coppice:config-error-hint condition))))
          condition)))))

(defun parse-text (text &key (known-workspaces '("1" "2" "3")))
  (with-directory (directory)
    (coppice:parse-config (write-config directory text)
                          :known-workspaces known-workspaces)))

(defmacro with-compositor ((compositor) &body body)
  "A headless coppice session with no state and no config file."
  (let ((directory (gensym "DIRECTORY"))
        (session (gensym "SESSION")))
    `(let ((,directory (make-test-directory))
           (srv:*log-level* :warn))
       (unwind-protect
            (let* ((,session (coppice:start :mode :headless
                                            :width 800 :height 600
                                            :workspace-count 3
                                            :display-name "coppice-config-test"
                                            :runtime-dir ,directory
                                            :state-file nil
                                            :config-path nil))
                   (,compositor (coppice:session-compositor ,session)))
              (unwind-protect (locally ,@body)
                (coppice:stop ,session)))
         (ignore-errors (uiop:delete-directory-tree (pathname ,directory)
                                                    :validate t))))))

;;; ---------------------------------------------------------------------------
;;; The reader
;;; ---------------------------------------------------------------------------

(deftest the-reader-returns-forms-and-their-lines
  (with-directory (directory)
    (let ((path (write-config directory
                              ";; a comment
(layout :default :master)

(workspace-layout \"2\" :master :gaps 4)
")))
      (multiple-value-bind (forms lines) (cfg:read-config-file path)
        (ok (= 2 (length forms)) "two forms are read")
        (ok (equal '(2 4) lines)
            (format nil "the lines are the forms' own, got ~S" lines))
        (ok (string= "LAYOUT" (symbol-name (first (first forms))))
            "a form is data with its section name")))))

(deftest the-reader-refuses-reader-evaluation
  (check-fails "(layout :default :master :master-count #.(+ 1 2))"))

(deftest the-reader-refuses-the-other-dispatch-macros
  (check-fails "(layout :default :master :master-count #'foo)")
  (with-directory (directory)
    (let ((path (write-config directory "(layout :default :master :master-count 1)")))
      (multiple-value-bind (forms) (cfg:read-config-file path)
        (ok (= 1 (length forms)) "a plain file still reads")))))

(deftest the-reader-refuses-a-file-that-is-too-large
  (with-directory (directory)
    (let ((path (merge-pathnames "big.lisp" directory)))
      (with-open-file (stream path :direction :output :if-exists :supersede
                                   :if-does-not-exist :create)
        (dotimes (index (1+ (* 512 1024)))
          (declare (ignore index))
          (write-char #\Space stream)))
      (ok (signals (cfg:read-config-file path) 'coppice:config-error)
          "a file over the size cap is refused before it is read"))))

(deftest the-reader-refuses-a-form-that-nests-too-deep
  (with-directory (directory)
    (let ((path (write-config
                 directory
                 (concatenate 'string
                              (make-string 40 :initial-element #\()
                              (make-string 40 :initial-element #\))))))
      (ok (signals (cfg:read-config-file path) 'coppice:config-error)
          "forty levels of nesting is more than a configuration needs"))))

(deftest a-missing-file-is-a-configuration-error
  (ok (signals (cfg:read-config-file "/nonexistent/coppice/init.lisp")
               'coppice:config-error)
      "a path that does not exist is reported as such"))

;;; ---------------------------------------------------------------------------
;;; The schema
;;; ---------------------------------------------------------------------------

(deftest a-valid-file-becomes-a-config
  (let ((config (parse-text "(layout :default :master :master-count 2
                                    :master-ratio 0.5 :gaps 4)
(workspace-layout \"2\" :master :master-count 1)
(bind \"Super+Shift+1\" (switch-workspace \"1\"))")))
    (ok (equal '(:type :master :master-count 2 :master-ratio 0.5 :gaps 4 :margin 0)
               (coppice:config-default-layout config))
        "the default layout keeps the type and the values the file gave")
    (ok (equal '(("2" :type :master :master-count 1 :master-ratio 0.55 :gaps 0 :margin 0))
               (coppice:config-workspace-layouts config))
        "the workspace layout is keyed by the workspace's name")
    (ok (= 1 (length (coppice:config-bindings config)))
        "one binding was read")
    (let ((binding (first (coppice:config-bindings config))))
      (ok (string= "1" (coppice:config-binding-key binding))
          "the binding keeps the key name")
      (ok (= (logior input:+modifier-mod4+ input:+modifier-shift+)
             (coppice:config-binding-modifiers binding))
          "Super is mod4 and Shift is shift"))))

(deftest an-unknown-section-names-the-ones-that-exist
  (let ((condition (check-fails "(layuot :default :master)")))
    (ok (search "LAYOUT" (or (coppice:config-error-hint condition) "") :test #'char-equal)
        (format nil "the hint suggests layout, got ~S" (coppice:config-error-hint condition)))
    (ok (= 1 (coppice:config-error-line condition))
        "the error carries the line")))

(deftest an-unknown-key-suggests-the-right-one
  (check-fails "(layout :default :master :master-cont 2)"
               :hint "MASTER-COUNT"))

(deftest a-wrong-type-is-refused-with-the-expected-type
  (let ((condition (check-fails "(layout :default :master :master-count two)")))
    (ok (search "positive integer" (coppice:config-error-detail condition)
                :test #'char-equal)
        "the message says what was expected")))

(deftest a-key-with-no-value-is-refused
  (check-fails "(layout :default :master :master-count)"))

(deftest an-unknown-modifier-is-refused
  (let ((condition (check-fails "(bind \"Hyper+a\" (quit))")))
    (ok (search "HYPER" (coppice:config-error-detail condition) :test #'char-equal)
        "the message names the modifier")))

(deftest an-unknown-command-is-refused
  (check-fails "(bind \"Super+a\" (explode))"))

(deftest a-command-with-the-wrong-arity-is-refused
  (check-fails "(bind \"Super+a\" (quit 1))"))

(deftest a-workspace-reference-is-checked-when-the-workspaces-are-known
  (check-fails "(workspace-layout \"9\" :master)" :known-workspaces '("1" "2"))
  (check-fails "(bind \"Super+a\" (switch-workspace \"9\"))"
               :known-workspaces '("1" "2"))
  (ok (parse-text "(workspace-layout \"9\" :master)" :known-workspaces nil)
      "without a session there are no workspace names to check against"))

(deftest the-same-binding-twice-is-refused
  (check-fails "(bind \"Super+a\" (quit))
(bind \"Super+A\" (focus-next-window))"))

(deftest the-default-layout-twice-is-refused
  (check-fails "(layout :default :master)
(layout :default :master :gaps 2)"))

(deftest the-schema-is-available-to-the-repl
  (let ((schema (coppice:config-schema)))
    (ok (find :layout schema :key #'first)
        "the layout section is in the schema")
    (ok (find :bind schema :key #'first)
        "and so is bind")))

;;; ---------------------------------------------------------------------------
;;; Applying
;;; ---------------------------------------------------------------------------

(deftest applying-a-config-sets-layouts-and-bindings
  (with-compositor (compositor)
    (with-directory (directory)
    (let* ((path (write-config directory
                               "(layout :default :master :master-count 2 :master-ratio 0.5)
(workspace-layout \"2\" :master :master-count 1 :gaps 4)
(bind \"Alt+j\" (quit))"))
           (config (coppice:parse-config path
                                         :known-workspaces '("1" "2" "3"))))
      (coppice:apply-config compositor config)
      (let ((layout (coppice:workspace-layout (coppice:workspace-named "1" compositor))))
        (ok (= 2 (coppice:master-count layout))
            "workspace 1 gets the default layout")
        (ok (= 0 (coppice:layout-gap layout))
            "and its gap"))
      (let ((layout (coppice:workspace-layout (coppice:workspace-named "2" compositor))))
        (ok (= 1 (coppice:master-count layout))
            "workspace 2 gets its own master count")
        (ok (= 4 (coppice:layout-gap layout))
            "and its own gap"))
      (ok (eq config (coppice:current-config compositor))
          "the compositor reports the configuration it is running")
      (let ((binding (kb:binding-for (cf:compositor-keybindings compositor)
                                     "j" input:+modifier-mod1+)))
        (ok (and binding (string= "quit" (kb:keybinding-description binding)))
            "the config binding replaces the default Alt+j"))
      (coppice:apply-config compositor nil)
      (ok (= 1 (coppice:master-count
                (coppice:workspace-layout (coppice:workspace-named "1" compositor))))
          "applying no config restores the default layout")
      (let ((binding (kb:binding-for (cf:compositor-keybindings compositor)
                                     "j" input:+modifier-mod1+)))
        (ok (and binding (string= "focus next window"
                                  (kb:keybinding-description binding)))
            "and restores the default binding it had replaced"))))))

(deftest a-session-starts-with-its-config-applied
  (with-directory (directory)
    (let* ((path (write-config directory
                               "(layout :default :master :master-count 3)"))
           (srv:*log-level* :warn)
           (session (coppice:start :mode :headless
                                   :width 400 :height 300
                                   :display-name "coppice-config-start"
                                   :runtime-dir directory
                                   :state-file nil
                                   :config-path path)))
      (unwind-protect
           (ok (= 3 (coppice:master-count
                     (coppice:workspace-layout
                      (coppice:current-workspace
                       (coppice:session-compositor session)))))
               "the session's workspaces carry the configured layout")
        (coppice:stop session)))))

(deftest a-bad-config-does-not-start-a-session
  (with-directory (directory)
    (let* ((path (write-config directory "(layout :default :master :master-count 0)"))
           (srv:*log-level* :warn))
      (ok (signals (coppice:start :mode :headless
                                  :width 400 :height 300
                                  :display-name "coppice-config-bad"
                                  :runtime-dir directory
                                  :state-file nil
                                  :config-path path)
                   'coppice:config-error)
          "an invalid file is refused before a session exists")
      (ok (null coppice:*session*) "and no session was left behind"))))

(deftest check-config-reports-without-starting
  (with-directory (directory)
    (let ((good (write-config directory "(layout :default :master)" :name "good.lisp"))
          (bad (write-config directory "(layout :default :nope)" :name "bad.lisp")))
      (ok (= 0 (coppice:main (list "--check-config" (namestring good))))
          "a valid file checks clean")
      (ok (= 1 (coppice:main (list "--check-config" (namestring bad))))
          "an invalid file fails the check")
      (ok (= 1 (coppice:main (list "--check-config"
                                    "/nonexistent/coppice/init.lisp")))
          "an explicitly named file that does not exist fails the check")
      (ok (null coppice:*session*) "and checking started no session"))))


(deftest quit-asks-the-loop-to-stop
  (with-compositor (compositor)
    (ok (coppice:quit compositor) "quit answers true")
    (ok (reactor:stopped-p (srv:display-reactor
                            (cf:compositor-display compositor)))
        "and the reactor has been asked to stop")))
