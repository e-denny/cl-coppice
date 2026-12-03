;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The TINYWL package, which is the API of the reference compositor: tinywl
;;;; ported onto CF and kept as the framework's conformance target.
;;;;
;;;; It exports what TINYWL.LISP and MAIN.LISP define, in four parts: the
;;;; compositor class and the policy hung off it (placement, focus, hit testing,
;;;; the move and resize grabs, the keys a VT session needs, the launcher, the
;;;; screenshot), the frame log a flicker report reads, SESSION with the four
;;;; calls that drive it, and MAIN.
;;;;
;;;; A session is the unit a caller drives: one compositor plus the backend
;;;; behind it -- memory with injected input (:headless), a window inside the
;;;; parent compositor (:nested), or a VT with a seat (:drm).  Hiding the
;;;; backend is the point, so MAIN and the parity script start, advance, run and
;;;; stop a session the same way whatever is behind it.
;;;;
;;;; What the package adds is policy, not machinery: the framework already owns
;;;; xdg-shell state, the seat, the keymap, the scene, the renderers and the
;;;; event loop, so what is left here is where a window goes, what a press
;;;; means, which keys belong to the compositor, and how a session starts and
;;;; stops.

(in-package #:cl-user)

(defpackage #:tinywl
  (:use #:cl)
  (:local-nicknames (#:srv #:wayland.server)
                    (#:reactor #:wayland.reactor)
                    (#:scene #:cf.scene)
                    (#:grab #:cf.grab)
                    (#:kb #:cf.keybindings)
                    (#:input #:cf.input)
                    (#:nested #:cf.backend.nested)
                    (#:headless #:cf.backend.headless)
                    (#:vt #:cf.backend.vt)
                    (#:drm #:cf.backend.drm)
                    (#:seat #:cf.session)
                    (#:ffi #:wayland.ffi))
  (:documentation
   "The API of the reference compositor: tinywl ported onto CF, and the
framework's conformance target.

The framework owns the machinery -- xdg-shell state, the seat, the keymap, the
scene, the renderers, the event loop -- so what this package adds is policy:
where a new window goes, what a pointer press means, which edges a drag resizes
from, which keys belong to the compositor, and how a session starts and stops.
A running compositor is a TINYWL-COMPOSITOR, a CF headless compositor whose CF
hook methods are that policy; MAKE-TINYWL builds one.

A SESSION pairs a compositor with the backend behind it and is the unit a
caller drives: START, ADVANCE, RUN and STOP, plus the SESSION-* readers that
expose the parts one backend has and the others do not.  MAIN is the command
line.

The code sits on CF's public contracts, and directly on CL-WAYLAND-SERVER,
CL-WAYLAND-REACTOR and CL-WAYLAND-FFI where CF offers no accessor: the socket
path, the global list, log messages, the reactor and its signal handlers, a
monotonic clock, and the signal numbers.  Client processes go through SBCL's
process interface.")
  (:export
   ;; The compositor, and the policy it adds to the framework: keys, clients,
   ;; drags and screenshots.
   #:tinywl-compositor
   #:make-tinywl
   #:session-dmabuf-version
   #:format-renderer-line
   #:command-line-string
   #:focus-toplevel
   #:write-screenshot
   #:desktop-toplevel-at
   #:begin-interactive
   #:edges-at
   #:pointer-reach
   #:install-keybindings
   #:install-vt-bindings
   #:tinywl-vt-seat
   #:close-toplevels
   #:parent-socket-path
   #:launch
   #:stop-clients
   #:*terminal-command*
   #:*clients*
   ;; The frame log (TINYWL_FRAME_LOG): one line per frame, the instrument for a
   ;; flicker report.
   #:frame-log-stream-from-environment
   #:close-frame-log
   ;; A session: headless, nested inside another compositor, or on a VT.  The
   ;; four calls drive it, and the SESSION-* readers reach the parts it owns.
   #:session
   #:session-mode
   #:session-compositor
   #:session-nested
   #:session-vt-output
   #:session-seat
   #:session-input
   #:start
   #:advance
   #:run
   #:stop
   ;; The command line, and the entry point a saved image calls.
   #:main))
