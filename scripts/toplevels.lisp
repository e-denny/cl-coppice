;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A taskbar-shaped client: list the session's windows, activate one, close one.
;;;;
;;;; This is the consumer wlr-foreign-toplevel-management exists for, and the
;;;; second half of the activation work: a bar sees which windows exist and asks
;;;; for one to come forward or go away.  It is deliberately small -- list,
;;;; activate, close -- because everything else a bar does (drawing, a click on a
;;;; button, a title changing) is the bar's business and not this protocol's.
;;;;
;;;; Run it through scripts/toplevels.sh, which sets up the Lisp image:
;;;;
;;;;   toplevels.sh                       list the windows, one per line
;;;;   toplevels.sh activate 2            bring the second window forward
;;;;   toplevels.sh activate --app-id editor
;;;;   toplevels.sh close 1
;;;;
;;;; The listing is the index the other verbs take, in the order the compositor
;;;; announced the windows, which is stable for a session.

(asdf:load-system "cl-wayland-client")

(defpackage #:coppice-toplevels
  (:use #:cl)
  (:local-nicknames (#:wc #:wayland.client))
  (:export #:main
           #:list-toplevels))

(in-package #:coppice-toplevels)

(defparameter +answer-timeout+ 5
  "How long to wait for a compositor's answers, in seconds.")

(defstruct toplevel
  "What one handle has told us, and the verb targets we keep for it."
  handle
  (title "")
  (app-id "")
  (states '())
  (closed-p nil))

(defun pump (display predicate description)
  "Dispatch DISPLAY until PREDICATE is true, or signal an error naming DESCRIPTION."
  (let ((deadline (+ (get-internal-real-time)
                     (* +answer-timeout+ internal-time-units-per-second))))
    (loop
      (when (funcall predicate) (return t))
      (when (> (get-internal-real-time) deadline)
        (error "the compositor did not answer ~A within ~D seconds"
               description +answer-timeout+))
      (wc:dispatch display :timeout 0.05))))

(defvar *globals* nil
  "Registry proxy -> the (NAME INTERFACE VERSION) entries it announced.")

(defun sync-and-pump (display description)
  "A roundtrip, so everything the compositor queued before it has arrived.

A sync's done event is the barrier the protocol provides: the manager's handles
for windows that already exist are created during the bind, so they are queued
before the callback and cannot arrive after it."
  (let ((callback (wc:wl-display.sync display))
        (done nil))
    (push (lambda (event &rest arguments)
            (declare (ignore arguments))
            (when (eq event :done)
              (setf done t)))
          (wc:proxy-hooks callback))
    (wc:flush display)
    (pump display (lambda () done) description)))

(defun bind-interface (registry interface version)
  "Bind INTERFACE at VERSION from REGISTRY; signals when it is not offered.

GLOBALS, filled by the registry hook the caller installed, says what the
compositor announced and at which version."
  (let ((global (find interface (gethash registry *globals*) :key #'second
                      :test #'string=)))
    (unless global
      (error "the compositor does not offer ~A" interface))
    (wc:wl-registry.bind registry (first global) interface
                         (min version (third global)))))

(defun collect-toplevels (display)
  "Bind the manager and the seat, wait for the initial handles.

Returns two values: the windows in announcement order, each a TOPLEVEL with the
properties that arrived before its done event, and the wl_seat the verbs need."
  (let* ((registry (wc:wl-display.get-registry display))
         (toplevels '()))
    (setf *globals* (make-hash-table :test #'eq)
          (gethash registry *globals*) '())
    (push (lambda (event &rest arguments)
            (when (eq event :global)
              (push arguments (gethash registry *globals*))))
          (wc:proxy-hooks registry))
    (wc:flush display)
    (pump display (lambda () (find "zwlr_foreign_toplevel_manager_v1"
                                   (gethash registry *globals*)
                                   :key #'second :test #'string=))
          "the global list")
    (let ((manager (bind-interface registry
                                   "zwlr_foreign_toplevel_manager_v1" 3))
          (seat (bind-interface registry "wl_seat" 4)))
      (push (lambda (event &rest arguments)
              (case event
                (:toplevel
                 (let* ((handle (first arguments))
                        (toplevel (make-toplevel :handle handle)))
                   (push toplevel toplevels)
                   (push (lambda (event &rest arguments)
                           (case event
                             (:title
                              (setf (toplevel-title toplevel)
                                    (or (first arguments) "")))
                             (:app-id
                              (setf (toplevel-app-id toplevel)
                                    (or (first arguments) "")))
                             (:state
                              (setf (toplevel-states toplevel)
                                    (wc:decode-toplevel-states
                                     (first arguments))))
                             (:closed
                              (setf (toplevel-closed-p toplevel) t))))
                         (wc:proxy-hooks handle))))
                (:finished nil)))
            (wc:proxy-hooks manager))
      (sync-and-pump display "the initial window list")
      (values (nreverse toplevels) seat))))

(defun find-toplevel (toplevels specification)
  "The TOPLEVEL SPECIFICATION names, an index string or an application id.

An index is the number the listing prints, counting from one; --app-id matches
the application id exactly and --title matches a substring of the title."
  (cond
    ((getf specification :app-id)
     (or (find (getf specification :app-id) toplevels
               :key #'toplevel-app-id :test #'string=)
         (error "no window has application id ~S" (getf specification :app-id))))
    ((getf specification :title)
     (or (find (getf specification :title) toplevels
               :key #'toplevel-title :test (lambda (needle title)
                                            (search needle title :test #'char-equal)))
         (error "no window's title contains ~S" (getf specification :title))))
    (t
     (let ((text (getf specification :index)))
       (unless text
         (error "give a window number, --app-id or --title"))
       (let ((index (parse-integer text :junk-allowed t)))
         (unless (and index (<= 1 index (length toplevels)))
           (error "~S is not a window number; there are ~D"
                  text (length toplevels)))
         (nth (1- index) toplevels))))))

(defun list-toplevels (toplevels)
  "Print one line per window: its number, application id, title and state."
  (loop for toplevel in toplevels
        for index from 1
        do (format t "~D~C~A~C~A~C~A~%"
                   index #\Tab
                   (toplevel-app-id toplevel) #\Tab
                   (toplevel-title toplevel) #\Tab
                   (if (member wc:+state-activated+ (toplevel-states toplevel))
                       "active" "-")))
  (length toplevels))

(defun parse-arguments (arguments)
  "The command as a plist: :verb, then an index or a matcher.

Returns (:HELP) for --help and signals an error for anything unknown."
  (let ((verb "list")
        (index nil)
        (app-id nil)
        (title nil))
    (loop while arguments
          do (let ((argument (pop arguments)))
               (cond
                 ((string= argument "--help") (return-from parse-arguments :help))
                 ((string= argument "--app-id")
                  (setf app-id (or (pop arguments)
                                   (error "--app-id needs a value"))))
                 ((string= argument "--title")
                  (setf title (or (pop arguments)
                                  (error "--title needs a value"))))
                 ((member argument '("list" "activate" "close")
                          :test #'string=)
                  (setf verb argument))
                 ((and (plusp (length argument))
                       (digit-char-p (char argument 0)))
                  (setf index argument))
                 (t (error "~S is not a command, a window number or an option"
                           argument)))))
    (list :verb verb :index index :app-id app-id :title title)))

(defun script-arguments ()
  "The words after -- on the command line, which is where scripts/toplevels.sh
puts this tool's own arguments: everything before them belongs to SBCL."
  (let ((arguments (uiop:command-line-arguments)))
    (or (cdr (member "--" arguments :test #'string=)) '())))

(defun main (&optional (arguments (script-arguments)))
  "The command line; returns an exit status.

ARGUMENTS are the strings after the script name.  list prints the windows,
activate asks for one to be brought forward, close asks its client to close it.
A failure prints the reason and returns 1."
  (handler-case
      (let ((command (parse-arguments arguments)))
        (if (eq command :help)
            (progn
              (format t "usage: toplevels [list]~%       ~
                         toplevels (activate|close) NUMBER|--app-id ID|--title TEXT~%")
              0)
            (let ((display (wc:connect)))
              (unwind-protect
                   (multiple-value-bind (toplevels seat)
                       (collect-toplevels display)
                     (cond
                       ((string= "list" (getf command :verb))
                        (list-toplevels toplevels)
                        0)
                       (t
                        (let ((toplevel (find-toplevel toplevels command)))
                          (cond
                            ((string= "activate" (getf command :verb))
                             (wc:zwlr-foreign-toplevel-handle-v1.activate
                              (toplevel-handle toplevel) seat)
                             (format t "toplevels: activated ~A~%"
                                     (toplevel-title toplevel)))
                            (t
                             (wc:zwlr-foreign-toplevel-handle-v1.close
                              (toplevel-handle toplevel))
                             (format t "toplevels: asked ~A to close~%"
                                     (toplevel-title toplevel))))
                          (wc:flush display)
                          0))))
                (ignore-errors (wc:disconnect display))))))
    (error (condition)
      (format *error-output* "toplevels: ~A~%" condition)
      1)))
