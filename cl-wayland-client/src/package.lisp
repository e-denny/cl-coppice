;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The WAYLAND.CLIENT package: what it imports, what it exports and how a
;;;; caller gets at it.
;;;;
;;;; Implementation detail comes from the sibling layers: the schema and the
;;;; generated request generic functions from WAYLAND.PROTOCOL and the protocol
;;;; packages, ids and the object table from WAYLAND.OBJECT, the wire codec from
;;;; WAYLAND.WIRE, buffered I/O from WAYLAND.IO, the event loop from
;;;; WAYLAND.REACTOR, and syscalls from WAYLAND.FFI.  Nearly all of those
;;;; imports stay internal; the client id limits and the request generic
;;;; functions are re-exported so that a caller reaches the whole client API
;;;; through one package.

(in-package #:cl-user)

(defpackage #:wayland.client
  (:use #:cl)
  (:nicknames #:wl.client)
  (:documentation
   "The client side of the Wayland protocol: display connection, proxies,
registry, event dispatch, shm buffers, seats, dmabuf and xdg-shell.

The client half of the protocol layer (docs/protocol-layer.md §6).  A
connection is a DISPLAY: one Unix socket, one reactor and one object table
holding every object the server knows, keyed by the id the client chose; id 1
is the wl_display itself.

Requests are generic functions generated from the protocol XML, specialised
here for DISPLAY and for each proxy class, so that

  (wl-display.get-registry display)

sends wl_display.get_registry and returns the wl_registry proxy.  Connection
setup and the display, proxy and registry requests live in DISPLAY, PROXY and
REGISTRY; surfaces, shared memory, seats, dmabuf and xdg-shell each have their
own file.

An event for an object runs the hooks attached to that proxy (the
wayflan-shaped API) and then calls a method specialised on the generated event
generic function, if one applies.  Hooks let a caller watch events without
defining classes; methods let it put behaviour on the interfaces it cares
about.")
  (:import-from #:wayland.protocol
                #:find-interface
                #:resolve-interface
                #:wl-interface
                #:interface-name
                #:interface-version
                #:interface-requests
                #:interface-events
                #:message-name
                #:message-opcode
                #:message-args
                #:message-symbol
                #:message-kind
                #:arg-name
                #:arg-type
                #:arg-interface
                #:arg-allow-null)
  (:import-from #:wayland.object
                #:+first-client-id+
                #:+client-id-max+
                #:make-object-table
                #:object-table-ref
                #:object-table-set
                #:object-table-remove
                #:allocate-client-id
                #:release-client-id)
  (:import-from #:wayland.wire
                #:message-buffer
                #:make-message-buffer
                #:buffer-size
                #:begin-message
                #:end-message
                #:put-int
                #:put-uint
                #:put-fixed
                #:put-string
                #:put-object
                #:put-new-id
                #:put-array
                #:put-fd
                #:load-u32
                #:load-u64
                #:reader
                #:read-int
                #:read-uint
                #:read-fixed
                #:read-string
                #:read-object
                #:read-array
                #:read-fd
                #:reader-done-p
                #:reader-remaining)
  (:import-from #:wayland.io
                #:flush-buffer
                #:input-buffer
                #:make-input-buffer
                #:pump)
  (:import-from #:wayland.reactor
                #:make-reactor
                #:close-reactor
                #:run-once
                #:add-source
                #:remove-source
                #:set-source-interest
                #:monotonic-now)
  (:import-from #:wayland.ffi
                #:close-fd
                #:connect-unix-socket
                #:make-socket-pair
                #:fd-open-p
                #:io-error
                #:memfd-create
                #:set-file-size
                #:map-file
                #:unmap-file
                #:pointer+
                #:mapped-octets
                #:+prot-read+
                #:+prot-write+)
  ;; The request generic functions this package implements a client side for.
  ;; Each one is generated into a package named after its protocol
  ;; (docs/protocol-layer.md §4.2).
  (:import-from #:wayland
                #:wl-display.get-registry
                #:wl-display.sync
                #:wl-registry.bind
                #:wl-compositor.create-surface
                #:wl-compositor.create-region
                #:wl-surface.attach
                #:wl-surface.damage
                #:wl-surface.frame
                #:wl-surface.damage-buffer
                #:wl-surface.set-opaque-region
                #:wl-surface.set-input-region
                #:wl-surface.commit
                #:wl-subcompositor.destroy
                #:wl-subcompositor.get-subsurface
                #:wl-subsurface.destroy
                #:wl-subsurface.set-position
                #:wl-subsurface.place-above
                #:wl-subsurface.place-below
                #:wl-subsurface.set-sync
                #:wl-subsurface.set-desync
                #:wl-surface.set-buffer-transform
                #:wl-surface.set-buffer-scale
                #:wl-surface.destroy
                #:wl-region.add
                #:wl-region.subtract
                #:wl-region.destroy
                #:wl-buffer.destroy
                #:wl-shm.create-pool
                #:wl-shm-pool.create-buffer
                #:wl-shm-pool.resize
                #:wl-shm-pool.destroy
                #:wl-seat.get-pointer
                #:wl-seat.get-keyboard
                #:wl-seat.get-touch
                #:wl-seat.release
                #:wl-pointer.set-cursor
                #:wl-pointer.release
                #:wl-keyboard.release
                #:wl-touch.release)
  ;; xdg-shell comes from its own protocol XML, so its requests live in a
  ;; generated package of their own.
  (:import-from #:xdg-shell
                #:xdg-wm-base.get-xdg-surface
                #:xdg-wm-base.pong
                #:xdg-wm-base.ping
                #:xdg-wm-base.destroy
                #:xdg-surface.get-toplevel
                #:xdg-surface.set-window-geometry
                #:xdg-surface.ack-configure
                #:xdg-surface.destroy
                #:xdg-toplevel.set-title
                #:xdg-toplevel.set-app-id
                #:xdg-toplevel.destroy)
  ;; linux-dmabuf likewise, from stable/linux-dmabuf.
  (:import-from #:linux-dmabuf-v1
                #:zwp-linux-dmabuf-v1.create-params
                #:zwp-linux-dmabuf-v1.destroy
                #:zwp-linux-dmabuf-v1.get-default-feedback
                #:zwp-linux-dmabuf-v1.get-surface-feedback
                #:zwp-linux-dmabuf-v1.format
                #:zwp-linux-dmabuf-v1.modifier
                #:zwp-linux-dmabuf-feedback-v1.destroy
                #:zwp-linux-dmabuf-feedback-v1.done
                #:zwp-linux-dmabuf-feedback-v1.format-table
                #:zwp-linux-dmabuf-feedback-v1.main-device
                #:zwp-linux-dmabuf-feedback-v1.tranche-done
                #:zwp-linux-dmabuf-feedback-v1.tranche-target-device
                #:zwp-linux-dmabuf-feedback-v1.tranche-formats
                #:zwp-linux-dmabuf-feedback-v1.tranche-flags
                #:zwp-linux-buffer-params-v1.add
                #:zwp-linux-buffer-params-v1.create
                #:zwp-linux-buffer-params-v1.create-immed
                #:zwp-linux-buffer-params-v1.destroy
                #:zwp-linux-buffer-params-v1.created
                #:zwp-linux-buffer-params-v1.failed)
  ;; xdg-activation, from wayland-protocols/staging.
  (:import-from #:xdg-activation-v1
                #:xdg-activation-v1.destroy
                #:xdg-activation-v1.get-activation-token
                #:xdg-activation-v1.activate
                #:xdg-activation-token-v1.set-serial
                #:xdg-activation-token-v1.set-app-id
                #:xdg-activation-token-v1.set-surface
                #:xdg-activation-token-v1.commit
                #:xdg-activation-token-v1.destroy)
  ;; wlr-foreign-toplevel-management, from wlr-protocols/unstable.
  (:import-from #:wlr-foreign-toplevel-management-unstable-v1
                #:zwlr-foreign-toplevel-manager-v1.stop
                #:zwlr-foreign-toplevel-handle-v1.title
                #:zwlr-foreign-toplevel-handle-v1.app-id
                #:zwlr-foreign-toplevel-handle-v1.output-enter
                #:zwlr-foreign-toplevel-handle-v1.output-leave
                #:zwlr-foreign-toplevel-handle-v1.state
                #:zwlr-foreign-toplevel-handle-v1.done
                #:zwlr-foreign-toplevel-handle-v1.closed
                #:zwlr-foreign-toplevel-handle-v1.parent
                #:zwlr-foreign-toplevel-handle-v1.set-maximized
                #:zwlr-foreign-toplevel-handle-v1.unset-maximized
                #:zwlr-foreign-toplevel-handle-v1.set-minimized
                #:zwlr-foreign-toplevel-handle-v1.unset-minimized
                #:zwlr-foreign-toplevel-handle-v1.activate
                #:zwlr-foreign-toplevel-handle-v1.close
                #:zwlr-foreign-toplevel-handle-v1.set-rectangle
                #:zwlr-foreign-toplevel-handle-v1.destroy
                #:zwlr-foreign-toplevel-handle-v1.set-fullscreen
                #:zwlr-foreign-toplevel-handle-v1.unset-fullscreen)
  ;; ext-session-lock, from wayland-protocols/staging.
  (:import-from #:ext-session-lock-v1
                #:ext-session-lock-manager-v1.destroy
                #:ext-session-lock-manager-v1.lock
                #:ext-session-lock-v1.destroy
                #:ext-session-lock-v1.get-lock-surface
                #:ext-session-lock-v1.unlock-and-destroy
                #:ext-session-lock-surface-v1.ack-configure
                #:ext-session-lock-surface-v1.destroy)
  ;; wlr-screencopy, from wlr-protocols/unstable.
  (:import-from #:wlr-screencopy-unstable-v1
                #:zwlr-screencopy-manager-v1.capture-output
                #:zwlr-screencopy-manager-v1.capture-output-region
                #:zwlr-screencopy-manager-v1.destroy
                #:zwlr-screencopy-frame-v1.copy
                #:zwlr-screencopy-frame-v1.copy-with-damage
                #:zwlr-screencopy-frame-v1.destroy)
  (:export
   ;; Conditions; every error this package signals is a CLIENT-ERROR.
   #:client-error
   #:client-error-detail
   #:connection-failed
   #:connection-failed-path
   #:protocol-error
   #:protocol-error-interface
   #:protocol-error-message
   #:display-error
   #:display-error-object-id
   #:display-error-code
   #:display-error-message
   #:unknown-object
   #:unknown-object-id
   #:unknown-message
   #:id-exhausted
   #:destroyed-proxy
   #:roundtrip-timeout
   #:roundtrip-timeout-seconds
   ;; The client id range, shared with the server side (WAYLAND.OBJECT).
   #:+first-client-id+
   #:+client-id-max+
   ;; Connecting, disconnecting, and the DISPLAY's accessors.
   #:connect
   #:disconnect
   #:socket-path
   #:with-open-display
   #:display
   #:display-socket
   #:display-reactor
   #:display-input
   #:display-output
   #:display-objects
   #:display-source
   #:display-closed-p
   #:make-display-from-fd
   ;; Proxies, and the id and object bookkeeping behind every request.
   #:proxy
   #:registry
   #:proxy-id
   #:proxy-interface
   #:proxy-version
   #:proxy-display
   ;; linux-dmabuf: a descriptor, a plane and a wl_buffer.
   #:dmabuf
   #:buffer-params
   #:dmabuf-feedback
   #:dmabuf-formats
   #:buffer-params-created-buffer
   #:buffer-params-failed-p
   #:feedback-table
   #:feedback-table-size
   #:feedback-main-device
   #:feedback-tranches
   #:feedback-pending
   #:feedback-done-p
   #:feedback-done-count
   #:zwp-linux-dmabuf-v1.create-params
   #:zwp-linux-dmabuf-v1.destroy
   #:zwp-linux-dmabuf-v1.get-default-feedback
   #:zwp-linux-dmabuf-v1.get-surface-feedback
   #:zwp-linux-dmabuf-v1.format
   #:zwp-linux-dmabuf-v1.modifier
   #:zwp-linux-dmabuf-feedback-v1.destroy
   #:zwp-linux-dmabuf-feedback-v1.done
   #:zwp-linux-dmabuf-feedback-v1.format-table
   #:zwp-linux-dmabuf-feedback-v1.main-device
   #:zwp-linux-dmabuf-feedback-v1.tranche-done
   #:zwp-linux-dmabuf-feedback-v1.tranche-target-device
   #:zwp-linux-dmabuf-feedback-v1.tranche-formats
   #:zwp-linux-dmabuf-feedback-v1.tranche-flags
   #:zwp-linux-buffer-params-v1.add
   #:zwp-linux-buffer-params-v1.create
   #:zwp-linux-buffer-params-v1.create-immed
   #:zwp-linux-buffer-params-v1.destroy
   #:zwp-linux-buffer-params-v1.created
   #:zwp-linux-buffer-params-v1.failed
   ;; wlr-screencopy: one frame of an output into a client's own buffer.
   #:screencopy-manager
   #:screencopy-frame
   #:zwlr-screencopy-manager-v1.capture-output
   #:zwlr-screencopy-manager-v1.capture-output-region
   #:zwlr-screencopy-manager-v1.destroy
   #:zwlr-screencopy-frame-v1.copy
   #:zwlr-screencopy-frame-v1.copy-with-damage
   #:zwlr-screencopy-frame-v1.destroy
   ;; xdg-activation: a token passed between clients.
   #:activation
   #:activation-token
   #:xdg-activation-v1.destroy
   #:xdg-activation-v1.get-activation-token
   #:xdg-activation-v1.activate
   #:xdg-activation-token-v1.set-serial
   #:xdg-activation-token-v1.set-app-id
   #:xdg-activation-token-v1.set-surface
   #:xdg-activation-token-v1.commit
   #:xdg-activation-token-v1.destroy
   ;; wlr-foreign-toplevel-management: a taskbar's list of windows.
   #:foreign-toplevel-manager
   #:foreign-toplevel-handle
   #:decode-toplevel-states
   #:+state-maximized+
   #:+state-minimized+
   #:+state-activated+
   #:+state-fullscreen+
   #:zwlr-foreign-toplevel-manager-v1.stop
   #:zwlr-foreign-toplevel-handle-v1.title
   #:zwlr-foreign-toplevel-handle-v1.app-id
   #:zwlr-foreign-toplevel-handle-v1.output-enter
   #:zwlr-foreign-toplevel-handle-v1.output-leave
   #:zwlr-foreign-toplevel-handle-v1.state
   #:zwlr-foreign-toplevel-handle-v1.done
   #:zwlr-foreign-toplevel-handle-v1.closed
   #:zwlr-foreign-toplevel-handle-v1.parent
   #:zwlr-foreign-toplevel-handle-v1.set-maximized
   #:zwlr-foreign-toplevel-handle-v1.unset-maximized
   #:zwlr-foreign-toplevel-handle-v1.set-minimized
   #:zwlr-foreign-toplevel-handle-v1.unset-minimized
   #:zwlr-foreign-toplevel-handle-v1.activate
   #:zwlr-foreign-toplevel-handle-v1.close
   #:zwlr-foreign-toplevel-handle-v1.set-rectangle
   #:zwlr-foreign-toplevel-handle-v1.destroy
   #:zwlr-foreign-toplevel-handle-v1.set-fullscreen
   #:zwlr-foreign-toplevel-handle-v1.unset-fullscreen
   ;; ext-session-lock: the session the client takes over.
   #:session-lock-manager
   #:session-lock
   #:session-lock-surface
   #:ext-session-lock-manager-v1.destroy
   #:ext-session-lock-manager-v1.lock
   #:ext-session-lock-v1.destroy
   #:ext-session-lock-v1.get-lock-surface
   #:ext-session-lock-v1.unlock-and-destroy
   #:ext-session-lock-surface-v1.ack-configure
   #:ext-session-lock-surface-v1.destroy
   #:proxy-hooks
   #:proxy-destroyed-p
   #:check-live
   #:allocate-proxy
   #:register-proxy
   #:register-proxy-class
   #:proxy-class-for
   #:release-object
   #:object-for-id
   #:interface-request
   #:interface-event
   #:object-id-of
   ;; Surfaces, regions, buffers and frame callbacks.
   #:compositor
   #:surface
   #:region
   #:buffer
   #:callback
   ;; Shared memory: a memfd pool and the buffers cut from it.
   #:shm
   #:shm-pool
   #:client-pool
   #:make-client-pool
   #:client-pool-proxy
   #:client-pool-fd
   #:client-pool-pointer
   #:client-pool-size
   #:client-buffer
   #:allocate-client-buffer
   #:client-buffer-proxy
   #:client-buffer-pool
   #:client-buffer-width
   #:client-buffer-height
   #:client-buffer-stride
   #:client-buffer-format
   #:client-buffer-pointer
   #:client-buffer-pixel
   #:client-buffer-fill
   #:client-buffer-fill-rect
   #:destroy-client-buffer
   #:destroy-client-pool
   ;; Seats, and the pointer, keyboard and touch their factories return.
   #:seat
   #:pointer
   #:keyboard
   #:touch
   ;; xdg-shell: the window-manager base, the xdg_surface and the toplevel.
   #:xdg-wm-base
   #:xdg-surface
   #:xdg-toplevel
   ;; Sending requests, flushing, dispatching events and round trips.
   #:send-request
   #:flush
   #:dispatch
   #:roundtrip
   ;; Request generic functions re-exported from the generated protocol
   ;; packages.
   #:wl-display.get-registry
   #:wl-display.sync
   #:wl-registry.bind
   #:wl-compositor.create-surface
   #:wl-compositor.create-region
   #:wl-surface.attach
   #:wl-surface.damage
   #:wl-surface.frame
   #:wl-surface.damage-buffer
   #:wl-surface.set-opaque-region
   #:wl-surface.set-input-region
   #:wl-surface.commit
   #:wl-subcompositor.destroy
   #:wl-subcompositor.get-subsurface
   #:wl-subsurface.destroy
   #:wl-subsurface.set-position
   #:wl-subsurface.place-above
   #:wl-subsurface.place-below
   #:wl-subsurface.set-sync
   #:wl-subsurface.set-desync
   #:wl-surface.set-buffer-transform
   #:wl-surface.set-buffer-scale
   #:wl-surface.destroy
   #:wl-region.add
   #:wl-region.subtract
   #:wl-region.destroy
   #:wl-buffer.destroy
   #:wl-shm.create-pool
   #:wl-shm-pool.create-buffer
   #:wl-shm-pool.resize
   #:wl-shm-pool.destroy
   #:wl-seat.get-pointer
   #:wl-seat.get-keyboard
   #:wl-seat.get-touch
   #:wl-seat.release
   #:wl-pointer.set-cursor
   #:wl-pointer.release
   #:wl-keyboard.release
   #:wl-touch.release
   #:xdg-wm-base.get-xdg-surface
   #:xdg-wm-base.pong
   #:xdg-wm-base.ping
   #:xdg-wm-base.destroy
   #:xdg-surface.get-toplevel
   #:xdg-surface.set-window-geometry
   #:xdg-surface.ack-configure
   #:xdg-surface.destroy
   #:xdg-toplevel.set-title
   #:xdg-toplevel.set-app-id
   #:xdg-toplevel.destroy))
