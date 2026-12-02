;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package #:cl-user)

(defpackage #:wayland.client
  (:use #:cl)
  (:nicknames #:wl.client)
  (:documentation
   "Wayland client: display connection, proxies, registry, event dispatch.

The client half of the protocol layer (docs/protocol-layer.md §6).  It owns
one socket, one reactor and one table of objects the server knows by id; it
turns Lisp calls into messages and messages back into calls.

Requests are generic functions generated from the XML: this package
specialises them for a display or a proxy, so

  (wl-display.get-registry display)

sends wl_display.get_registry and returns the wl_registry proxy.  Events reach
either hooks attached to a proxy (the wayflan-shaped API) or methods on the
generated event generic functions, whichever the caller prefers.")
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
  ;; The package is named after the protocol (docs/protocol-layer.md §4.1).
  (:import-from #:wayland
                #:wl-display.get-registry
                #:wl-display.sync
                #:wl-registry.bind
                #:wl-compositor.create-surface
                #:wl-compositor.create-region
                #:wl-surface.attach
                #:wl-surface.damage
                #:wl-surface.frame
                #:wl-surface.set-opaque-region
                #:wl-surface.set-input-region
                #:wl-surface.commit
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
  ;; xdg-shell is its own generated package (it is its own protocol XML).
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
  ;; linux-dmabuf is its own generated package too (stable/linux-dmabuf).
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
  (:export
   ;; conditions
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
   ;; limits
   #:+first-client-id+
   #:+client-id-max+
   ;; connection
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
   ;; proxies
   #:proxy
   #:registry
   #:proxy-id
   #:proxy-interface
   #:proxy-version
   #:proxy-display
   ;; linux-dmabuf: a descriptor, a plane, a wl_buffer (D72)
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
   ;; surfaces, regions and buffers
   #:compositor
   #:surface
   #:region
   #:buffer
   #:callback
   ;; shared memory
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
   ;; seats and devices
   #:seat
   #:pointer
   #:keyboard
   #:touch
   ;; xdg-shell
   #:xdg-wm-base
   #:xdg-surface
   #:xdg-toplevel
   ;; transport and dispatch
   #:send-request
   #:flush
   #:dispatch
   #:roundtrip
   ;; re-exported request generic functions
   #:wl-display.get-registry
   #:wl-display.sync
   #:wl-registry.bind
   #:wl-compositor.create-surface
   #:wl-compositor.create-region
   #:wl-surface.attach
   #:wl-surface.damage
   #:wl-surface.frame
   #:wl-surface.set-opaque-region
   #:wl-surface.set-input-region
   #:wl-surface.commit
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
