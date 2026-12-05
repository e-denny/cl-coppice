;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; viewporter: crop and scale state, the commit-time errors, and the pixels.
;;;;
;;;; A headless compositor and a two-colour buffer make the geometry visible: the
;;;; left half is red, the right half blue, so a source rectangle that keeps the
;;;; right half is blue at the surface origin and a destination that stretches it
;;;; covers the larger size the scene reports.

(in-package #:cl-user)

(defpackage #:wayland.test.viewporter
  (:use #:cl #:rove)
  (:local-nicknames (#:srv #:wayland.server)
                    (#:cf #:cf)
                    (#:scene #:cf.scene)
                    (#:wire #:wayland.wire)
                    (#:ffi #:wayland.ffi))
  (:import-from #:wayland.test.server
                #:run-server
                #:raw-connect
                #:send-message
                #:send-bind
                #:send-get-registry
                #:read-events
                #:error-reply
                #:server-object
                #:make-client-pool)
  (:documentation
   "Tests for viewporter: state, validation, layout size and rendered pixels."))

(in-package #:wayland.test.viewporter)

;;; ---------------------------------------------------------------------------
;;; Fixtures
;;; ---------------------------------------------------------------------------

(defvar *directory-counter* 0)

(defun make-test-directory ()
  "A private runtime directory for a compositor fixture."
  (let ((path (format nil "/tmp/cl-wayland-viewporter-test-~D-~D/"
                      (get-universal-time) (incf *directory-counter*))))
    (ensure-directories-exist path)
    (ffi:chmod-path (string-right-trim "/" path) #o700)
    path))

(defmacro with-viewporter-compositor ((compositor &key (width 200) (height 150))
                                      &body body)
  "A headless compositor on a private socket, and a quiet server."
  (let ((directory (gensym "DIRECTORY")))
    `(let ((,directory (make-test-directory))
           (srv:*log-level* :warn))
       (unwind-protect
            (let ((,compositor (cf:make-headless-compositor
                                :width ,width :height ,height
                                :display-name "viewporter-test-0"
                                :runtime-dir ,directory)))
              ;; The viewport tests read pixels at the origin; the scene's
              ;; pointer arrow lives there, so the pointer is hidden.
              (setf (cf:compositor-cursor-visible-p ,compositor) nil)
              (unwind-protect (locally ,@body)
                (srv:close-display (cf:compositor-display ,compositor))))
         (ignore-errors (uiop:delete-directory-tree (pathname ,directory)
                                                    :validate t))))))

(defun global-named (display interface)
  "The GLOBAL DISPLAY advertises for INTERFACE, or NIL."
  (find interface (srv:display-globals display)
        :key #'srv:global-interface :test #'string=))

(defun bind-viewporter (display socket &key (compositor-id 30) (shm-id 33)
                                             (viewporter-id 7) (surface-id 31)
                                             (viewport-id 40))
  "Bind the fixture's globals, make a surface and one viewport for it."
  (send-get-registry socket 2)
  (run-server display)
  (read-events socket)                          ; the global announcements
  (send-bind socket 2 (srv:global-name (global-named display "wl_compositor"))
             "wl_compositor" 1 compositor-id)
  (send-bind socket 2 (srv:global-name (global-named display "wl_shm"))
             "wl_shm" 1 shm-id)
  (send-bind socket 2 (srv:global-name (global-named display "wp_viewporter"))
             "wp_viewporter" 1 viewporter-id)
  (send-message socket compositor-id 0
                (lambda (buffer) (wire:put-new-id buffer surface-id)))
  (send-message socket viewporter-id 1
                (lambda (buffer)
                  (wire:put-new-id buffer viewport-id)
                  (wire:put-object buffer surface-id)))
  (run-server display)
  (read-events socket))

(defun make-pattern-pool (width height left-colour right-colour)
  "A memfd holding WIDTH x HEIGHT ARGB8888: LEFT-COLOUR then RIGHT-COLOUR.

Returns (values FD SIZE).  The split is at the middle column, so a source
rectangle can be chosen from either half by its x coordinate."
  (let* ((stride (* width 4))
         (size (* stride height))
         (split (floor width 2))
         (octets (make-array size :element-type '(unsigned-byte 8)))
         (fd (ffi:memfd-create "cl-wayland-viewporter-test")))
    (dotimes (row height)
      (dotimes (column width)
        (let* ((colour (if (< column split) left-colour right-colour))
               (offset (+ (* row stride) (* column 4))))
          (setf (aref octets offset)       (ldb (byte 8 0) colour)
                (aref octets (+ offset 1))  (ldb (byte 8 8) colour)
                (aref octets (+ offset 2))  (ldb (byte 8 16) colour)
                (aref octets (+ offset 3))  (ldb (byte 8 24) colour)))))
    (ffi:set-file-size fd size)
    (let ((mapping (ffi:map-file fd size
                                 :protection (logior ffi:+prot-read+
                                                     ffi:+prot-write+))))
      (unwind-protect
           (ffi:write-mapped-octets mapping 0 octets)
        (ffi:unmap-file mapping size)))
    (values fd size)))

(defun map-pattern-surface (display socket &key (shm-id 33) (surface-id 31)
                                          (pool-id 20) (buffer-id 21)
                                          (width 8) (height 4))
  "Map an 8x4 two-colour buffer on the fixture's surface."
  (multiple-value-bind (fd size) (make-pattern-pool width height
                                                    #xFFFF0000 #xFF0000FF)
    (unwind-protect
         (progn
           (send-message socket shm-id 0
                         (lambda (buffer)
                           (wire:put-new-id buffer pool-id)
                           (wire:put-fd buffer fd)
                           (wire:put-int buffer size)))
           (run-server display)
           (send-message socket pool-id 0
                         (lambda (buffer)
                           (wire:put-new-id buffer buffer-id)
                           (wire:put-int buffer 0)
                           (wire:put-int buffer width)
                           (wire:put-int buffer height)
                           (wire:put-int buffer (* 4 width))
                           (wire:put-uint buffer srv:+wl-shm-format-argb8888+)))
           (run-server display))
      (ffi:close-fd fd)))
  (send-message socket surface-id 1
                (lambda (buffer)
                  (wire:put-object buffer buffer-id)
                  (wire:put-int buffer 0)
                  (wire:put-int buffer 0)))
  (send-message socket surface-id 6 nil)
  (run-server display))

(defun set-viewport-source (display socket x y width height
                            &key (viewport-id 40))
  "wp_viewport.set_source (opcode 1), with fixed-point arguments."
  (send-message socket viewport-id 1
                (lambda (buffer)
                  (wire:put-fixed buffer x)
                  (wire:put-fixed buffer y)
                  (wire:put-fixed buffer width)
                  (wire:put-fixed buffer height)))
  (run-server display))

(defun set-viewport-destination (display socket width height
                                 &key (viewport-id 40))
  "wp_viewport.set_destination (opcode 2)."
  (send-message socket viewport-id 2
                (lambda (buffer)
                  (wire:put-int buffer width)
                  (wire:put-int buffer height)))
  (run-server display))

(defun commit-surface (display socket &optional (surface-id 31))
  "wl_surface.commit (opcode 6)."
  (send-message socket surface-id 6 nil)
  (run-server display))

(defun layout-size (display)
  "The fixture surface's layout size, as (WIDTH HEIGHT)."
  (multiple-value-list (scene:surface-layout-size (server-object display 31))))

;;; ---------------------------------------------------------------------------
;;; Geometry
;;; ---------------------------------------------------------------------------

(deftest a-viewport-changes-the-layout-size-and-the-pixels
  (with-viewporter-compositor (compositor)
    (let* ((display (cf:compositor-display compositor))
           (socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-viewporter display socket)
             (map-pattern-surface display socket)
             (ok (equal '(8 4) (layout-size display))
                 "the buffer's own size is the surface size before a viewport")
             (cf:render-frame compositor)
             (ok (= #xFFFF0000 (cf:frame-pixel compositor 1 1)) "left half is red")
             (ok (= #xFF0000FF (cf:frame-pixel compositor 6 1)) "right half is blue")
             (set-viewport-destination display socket 16 8)
             (commit-surface display socket)
             (ok (equal '(16 8) (layout-size display))
                 "the destination becomes the surface size")
             (cf:render-frame compositor)
             (ok (= #xFFFF0000 (cf:frame-pixel compositor 1 1))
                 "the whole buffer is scaled into the destination")
             (ok (= #xFF0000FF (cf:frame-pixel compositor 12 4))))
        (ffi:close-fd socket)))))

(deftest a-source-rectangle-crops-without-scaling
  (with-viewporter-compositor (compositor)
    (let* ((display (cf:compositor-display compositor))
           (socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-viewporter display socket)
             (map-pattern-surface display socket)
             (set-viewport-source display socket 4 0 4 4)
             (commit-surface display socket)
             (ok (equal '(4 4) (layout-size display))
                 "an integral source makes the surface its size")
             (cf:render-frame compositor)
             (ok (= #xFF0000FF (cf:frame-pixel compositor 1 1))
                 "the right half is what the source kept")
             (ok (= #xFF0000FF (cf:frame-pixel compositor 3 3)))
             (set-viewport-destination display socket 8 8)
             (commit-surface display socket)
             (ok (equal '(8 8) (layout-size display)))
             (cf:render-frame compositor)
             (ok (= #xFF0000FF (cf:frame-pixel compositor 1 1))
                 "the cropped half is scaled to the destination")
             (ok (= #xFF0000FF (cf:frame-pixel compositor 7 7))))
        (ffi:close-fd socket)))))

(deftest unsetting-both-sides-returns-the-buffer-size
  (with-viewporter-compositor (compositor)
    (let* ((display (cf:compositor-display compositor))
           (socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-viewporter display socket)
             (map-pattern-surface display socket)
             (set-viewport-source display socket 4 0 4 4)
             (set-viewport-destination display socket 8 8)
             (commit-surface display socket)
             (ok (equal '(8 8) (layout-size display)))
             (set-viewport-source display socket -1 -1 -1 -1)
             (set-viewport-destination display socket -1 -1)
             (commit-surface display socket)
             (ok (equal '(8 4) (layout-size display))
                 "-1 on both sides unsets the viewport state")
             (cf:render-frame compositor)
             (ok (= #xFFFF0000 (cf:frame-pixel compositor 1 1)))
             (ok (= #xFF0000FF (cf:frame-pixel compositor 6 1))))
        (ffi:close-fd socket)))))

(deftest destroying-the-viewport-restores-the-buffer-at-the-next-commit
  (with-viewporter-compositor (compositor)
    (let* ((display (cf:compositor-display compositor))
           (socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-viewporter display socket)
             (map-pattern-surface display socket)
             (set-viewport-destination display socket 16 8)
             (commit-surface display socket)
             (ok (equal '(16 8) (layout-size display)))
             (send-message socket 40 0 nil)     ; wp_viewport.destroy
             (run-server display)
             (ok (equal '(16 8) (layout-size display))
                 "the old state applies until the next commit")
             (commit-surface display socket)
             (ok (equal '(8 4) (layout-size display))
                 "and is removed by that commit"))
        (ffi:close-fd socket)))))

(deftest destroying-the-manager-leaves-the-viewport-working
  (with-viewporter-compositor (compositor)
    (let* ((display (cf:compositor-display compositor))
           (socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-viewporter display socket)
             (map-pattern-surface display socket)
             (send-message socket 7 0 nil)      ; wp_viewporter.destroy
             (run-server display)
             (ok (null (server-object display 7)))
             (set-viewport-destination display socket 16 8)
             (commit-surface display socket)
             (ok (equal '(16 8) (layout-size display))))
        (ffi:close-fd socket)))))

;;; ---------------------------------------------------------------------------
;;; Errors
;;; ---------------------------------------------------------------------------

(deftest a-non-positive-source-is-bad-value
  (with-viewporter-compositor (compositor)
    (let* ((display (cf:compositor-display compositor))
           (socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-viewporter display socket)
             (set-viewport-source display socket 0 0 0 4)
             (destructuring-bind (object-id code message)
                 (error-reply (read-events socket))
               (ok (= 40 object-id))
               (ok (= 0 code) "bad_value")
               (ok (search "positive" message))))
        (ffi:close-fd socket)))))

(deftest a-non-positive-destination-is-bad-value
  (with-viewporter-compositor (compositor)
    (let* ((display (cf:compositor-display compositor))
           (socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-viewporter display socket)
             (set-viewport-destination display socket -1 4)
             (destructuring-bind (object-id code message)
                 (error-reply (read-events socket))
               (ok (= 40 object-id))
               (ok (= 0 code) "bad_value")
               (ok (search "positive" message))))
        (ffi:close-fd socket)))))

(deftest a-fractional-source-with-no-destination-is-bad-size
  (with-viewporter-compositor (compositor)
    (let* ((display (cf:compositor-display compositor))
           (socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-viewporter display socket)
             (map-pattern-surface display socket)
             (read-events socket)               ; the wl_buffer.release, if any
             (set-viewport-source display socket 0 0 9/2 4)
             (commit-surface display socket)
             (destructuring-bind (object-id code message)
                 (error-reply (read-events socket))
               (ok (= 40 object-id))
               (ok (= 1 code) "bad_size")
               (ok (search "integral" message))))
        (ffi:close-fd socket)))))

(deftest a-source-outside-the-buffer-is-out-of-buffer
  (with-viewporter-compositor (compositor)
    (let* ((display (cf:compositor-display compositor))
           (socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-viewporter display socket)
             (map-pattern-surface display socket)
             (read-events socket)               ; the wl_buffer.release, if any
             (set-viewport-source display socket 6 0 4 4)
             (commit-surface display socket)
             (destructuring-bind (object-id code message)
                 (error-reply (read-events socket))
               (ok (= 40 object-id))
               (ok (= 2 code) "out_of_buffer")
               (ok (search "outside" message))))
        (ffi:close-fd socket)))))

(deftest a-viewport-for-another-surface-is-viewport-exists
  (with-viewporter-compositor (compositor)
    (let* ((display (cf:compositor-display compositor))
           (socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-viewporter display socket)
             (send-message socket 7 1
                           (lambda (buffer)
                             (wire:put-new-id buffer 41)
                             (wire:put-object buffer 31)))
             (run-server display)
             (destructuring-bind (object-id code message)
                 (error-reply (read-events socket))
               (ok (= 7 object-id))
               (ok (= 0 code) "viewport_exists")
               (ok (search "already has" message))))
        (ffi:close-fd socket)))))

(deftest a-destroyed-surface-makes-the-viewport-inert
  (with-viewporter-compositor (compositor)
    (let* ((display (cf:compositor-display compositor))
           (socket (raw-connect display)))
      (unwind-protect
           (progn
             (bind-viewporter display socket)
             (send-message socket 31 0 nil)     ; wl_surface.destroy
             (run-server display)
             (read-events socket)               ; wl_display.delete_id
             (set-viewport-source display socket 0 0 4 4)
             (destructuring-bind (object-id code message)
                 (error-reply (read-events socket))
               (ok (= 40 object-id))
               (ok (= 3 code) "no_surface")
               (ok (search "no longer exists" message))))
        (ffi:close-fd socket)))))
