;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; wl_shm on the client side: a memfd, its mapping, and the buffers cut out of it.
;;;;
;;;; The client side of shm mirrors the compositor's (docs/protocol-layer.md §2): the
;;;; client names a size, writes the pixels itself, and sends the descriptor once.
;;;; After wl_shm.create_pool the descriptor belongs to the compositor too, so the
;;;; client keeps its own copy only because its mapping was made from it.
;;;;
;;;; A pool is a CLIENT-POOL (proxy, fd, mapping and size); a buffer is a
;;;; CLIENT-BUFFER (pool, offset, geometry and format) plus the wl_buffer proxy.
;;;; Code touches the structs and the wire touches the proxies, so
;;;; DESTROY-CLIENT-BUFFER and DESTROY-CLIENT-POOL release the two halves
;;;; separately.  Their lifetimes differ: the compositor keeps a buffer's memory
;;;; alive after the pool is destroyed, so a pool can be torn down while buffers
;;;; cut from it live on.
;;;;
;;;; Pixel access (CLIENT-BUFFER-PIXEL and the fill helpers) serves tests and tiny
;;;; clients.  It is not an API to build a toolkit on: the nested backend renders
;;;; into the mapping through pixman and never calls CLIENT-BUFFER-PIXEL once per
;;;; frame.

(in-package #:wayland.client)

;;; ---------------------------------------------------------------------------
;;; The objects
;;; ---------------------------------------------------------------------------

(defclass shm (proxy) ()
  (:documentation "A wl_shm proxy: the factory that turns a descriptor into a pool.

The format event on this object lists the pixel formats the compositor accepts, and
those are the codes a wl_shm_pool.create_buffer may ask for."))

(defclass shm-pool (proxy) ()
  (:documentation "A wl_shm_pool proxy: one descriptor, mapped once, cut into buffers.

All buffers created through a pool share the memory behind it, which is what makes
pool reuse cheaper than one mapping per buffer."))

(register-proxy-class "wl_shm" 'shm)
(register-proxy-class "wl_shm_pool" 'shm-pool)

;;; ---------------------------------------------------------------------------
;;; A pool: descriptor, mapping, size
;;; ---------------------------------------------------------------------------

(defstruct (client-pool (:constructor %make-client-pool))
  (proxy nil)
  (fd -1 :type fixnum)
  (pointer (cffi:null-pointer) :type cffi:foreign-pointer)
  (size 0 :type fixnum))

(defmethod wl-shm.create-pool ((shm shm) fd size)
  "Announce FD, a descriptor holding SIZE octets, as a pool and return the
wl_shm_pool proxy.

FD travels as ancillary data and occupies no octets of the message body; the
compositor maps the file through the copy of the descriptor it receives.  SIZE is
the pool's length in octets and must be positive.  SHM must not have been
destroyed."
  (check-live shm)
  (let ((pool (allocate-child shm "wl_shm_pool" :class 'shm-pool)))
    (send-request shm (interface-request (proxy-interface shm) 0)
                  (proxy-id pool) fd size)
    pool))

(defmethod wl-shm-pool.create-buffer ((pool shm-pool) offset width height stride format)
  "Cut a buffer of WIDTH x HEIGHT out of POOL and return the wl_buffer proxy.

OFFSET is measured from the start of the pool, STRIDE is the distance in octets
from the start of one row to the start of the next, and FORMAT is one of the wl_shm
format codes advertised on the wl_shm object.  The pixels are already in the pool,
so only the geometry and the format code are sent.  POOL must not have been
destroyed."
  (check-live pool)
  (let ((buffer (allocate-child pool "wl_buffer" :class 'buffer)))
    (send-request pool (interface-request (proxy-interface pool) 0)
                  (proxy-id buffer) offset width height stride format)
    buffer))

(defmethod wl-shm-pool.resize ((pool shm-pool) size)
  "Tell the compositor that POOL now maps SIZE octets.

The protocol only allows this request to grow a pool, and the file itself is the
client's to enlarge: the request changes how much the compositor maps and nothing
else.  Buffers already cut from the pool keep their offsets.  POOL must not have
been destroyed."
  (check-live pool)
  (send-request pool (interface-request (proxy-interface pool) 2) size))

(defmethod print-object ((pool client-pool) stream)
  (print-unreadable-object (pool stream :type t)
    (format stream "~D octets, fd ~D" (client-pool-size pool) (client-pool-fd pool))))

(defun make-client-pool (shm size)
  "Make a memfd of SIZE octets, map it read-write and announce it as a pool.

SIZE must be a positive integer; anything else signals CLIENT-ERROR.  Returns the
new CLIENT-POOL, whose proxy is a wl_shm_pool on SHM.  A failure while mapping or
announcing unmaps and closes whatever was already set up, then resignals.

The descriptor stays open.  The mapping is what the client reads, and growing the
pool later means enlarging the file with SET-FILE-SIZE, which needs the descriptor;
one fd per pool costs little."
  (unless (and (integerp size) (plusp size))
    (error 'client-error
           :detail (format nil "a pool needs a positive size, got ~S" size)))
  (let ((fd (memfd-create "cl-wayland-pool"))
        (pointer (cffi:null-pointer)))
    (handler-case
        (progn
          (set-file-size fd size)
          (setf pointer (map-file fd size
                                  :protection (logior +prot-read+ +prot-write+)))
          (let ((proxy (wl-shm.create-pool shm fd size)))
            (%make-client-pool :proxy proxy :fd fd :pointer pointer :size size)))
      (error (condition)
        (when (and pointer (not (cffi:null-pointer-p pointer)))
          (ignore-errors (unmap-file pointer size)))
        (when (fd-open-p fd)
          (ignore-errors (close-fd fd)))
        (error condition)))))

(defun destroy-client-pool (pool)
  "Release both halves of POOL: destroy the wl_shm_pool proxy, unmap the file and
close the descriptor.  Returns NIL.

Buffers cut from POOL keep their proxies, and the compositor keeps their memory
alive until they too are destroyed.  The client's mapping goes away here, though, so
CLIENT-BUFFER-POINTER and CLIENT-BUFFER-PIXEL must not be used on those buffers
afterwards."
  (let ((proxy (client-pool-proxy pool)))
    (when (and proxy (not (proxy-destroyed-p proxy)))
      (ignore-errors (wl-shm-pool.destroy proxy)))
    (when (plusp (client-pool-size pool))
      (unmap-file (client-pool-pointer pool) (client-pool-size pool))
      (setf (client-pool-pointer pool) (cffi:null-pointer)
            (client-pool-size pool) 0))
    (when (fd-open-p (client-pool-fd pool))
      (close-fd (client-pool-fd pool))
      (setf (client-pool-fd pool) -1)))
  nil)

;;; ---------------------------------------------------------------------------
;;; A buffer: a rectangle of a pool
;;; ---------------------------------------------------------------------------

(defstruct (client-buffer (:constructor %make-client-buffer))
  (proxy nil)
  (pool nil)
  (offset 0 :type fixnum)
  (width 0 :type fixnum)
  (height 0 :type fixnum)
  (stride 0 :type fixnum)
  (format 0 :type integer))

(defmethod print-object ((buffer client-buffer) stream)
  (print-unreadable-object (buffer stream :type t)
    (format stream "~Dx~D stride ~D format ~D"
            (client-buffer-width buffer) (client-buffer-height buffer)
            (client-buffer-stride buffer) (client-buffer-format buffer))))

(defun allocate-client-buffer (pool &key (offset 0)
                                         width height
                                         (stride (and width (* width 4)))
                                         (format 0))
  "Cut a buffer of WIDTH x HEIGHT at OFFSET out of POOL and announce it.

POOL is a CLIENT-POOL.  OFFSET is the byte offset of the buffer's first row and
defaults to 0.  WIDTH and HEIGHT are in pixels and are required.  STRIDE is the
distance between the starts of consecutive rows in octets and defaults to WIDTH * 4,
which suits the 32-bit formats.  FORMAT is the wl_shm format code and defaults to 0,
ARGB8888 with premultiplied alpha; 1 is XRGB8888.  Returns the new CLIENT-BUFFER.

The geometry is checked here because a buffer is a promise about the file's size, and
the compositor's refusal would arrive as a protocol error after the pixels were
already written.  Signals CLIENT-ERROR if WIDTH, HEIGHT or STRIDE is not positive,
if STRIDE is smaller than WIDTH * 4 or not a multiple of 4, or if OFFSET is negative
or the buffer's octets fall outside the pool."
  (unless (and (integerp width) (plusp width)
               (integerp height) (plusp height)
               (integerp stride) (plusp stride)
               (>= stride (* width 4))
               (zerop (mod stride 4)))
    (error 'client-error
           :detail (format nil "bad buffer geometry ~Sx~S stride ~S"
                           width height stride)))
  (let ((required (+ offset (* stride height))))
    (unless (and (>= offset 0) (<= required (client-pool-size pool)))
      (error 'client-error
             :detail (format nil "a ~Dx~D buffer at ~D needs ~D octets; the pool has ~D"
                             width height offset required (client-pool-size pool))))
    (let ((proxy (wl-shm-pool.create-buffer (client-pool-proxy pool)
                                            offset width height stride format)))
      (%make-client-buffer :proxy proxy :pool pool
                           :offset offset :width width :height height
                           :stride stride :format format))))

(defmethod object-id-of ((buffer client-buffer))
  "Return the wl_buffer id of BUFFER.

A client buffer goes on the wire as its proxy's id, and this method is what lets
WL-SURFACE.ATTACH take the struct instead of a bare proxy."
  (proxy-id (client-buffer-proxy buffer)))

(defun destroy-client-buffer (buffer)
  "Destroy BUFFER's wl_buffer proxy and return NIL.

The pixels belong to the pool, not to the buffer, so nothing is unmapped here.  A
compositor that is still reading the buffer finishes that frame first."
  (let ((proxy (client-buffer-proxy buffer)))
    (when (and proxy (not (proxy-destroyed-p proxy)))
      (ignore-errors (wl-buffer.destroy proxy)))
    nil))

;;; ---------------------------------------------------------------------------
;;; Pixels, for tests and small clients
;;; ---------------------------------------------------------------------------

(defun client-buffer-pointer (buffer)
  "Return a pointer to the first pixel of BUFFER, inside its pool's mapping.

The pointer is valid only while the pool lives; DESTROY-CLIENT-POOL unmaps the whole
mapping, BUFFER included."
  (pointer+ (client-pool-pointer (client-buffer-pool buffer))
            (client-buffer-offset buffer)))

(defun buffer-offset-for (buffer x y)
  (unless (and (<= 0 x) (< x (client-buffer-width buffer))
               (<= 0 y) (< y (client-buffer-height buffer)))
    (error 'client-error
           :detail (format nil "(~D, ~D) is outside a ~Dx~D buffer"
                           x y (client-buffer-width buffer) (client-buffer-height buffer))))
  (+ (* y (client-buffer-stride buffer)) (* x 4)))

(defun client-buffer-pixel (buffer x y)
  "Return the 0xAARRGGBB pixel at X, Y of BUFFER, read straight from the mapping.

X and Y are buffer-local pixel coordinates; a point outside the buffer signals
CLIENT-ERROR.  A setf of this place writes the pixel back."
  ;; MEM-AREF indexes in *elements*, not octets: a :UINT32 at octet offset OFF is
  ;; element (OFF / 4), and getting that wrong addresses 4x past the pool.
  (cffi:mem-aref (client-buffer-pointer buffer) :uint32
                 (ash (buffer-offset-for buffer x y) -2)))

(defun (setf client-buffer-pixel) (argb buffer x y)
  (setf (cffi:mem-aref (client-buffer-pointer buffer) :uint32
                       (ash (buffer-offset-for buffer x y) -2))
        argb)
  argb)

(defun client-buffer-fill (buffer argb)
  "Set every pixel of BUFFER to ARGB, a 0xAARRGGBB colour, and return BUFFER."
  (client-buffer-fill-rect buffer 0 0 (client-buffer-width buffer)
                           (client-buffer-height buffer) argb))

(defun client-buffer-fill-rect (buffer x y width height argb)
  "Fill the WIDTH x HEIGHT rectangle at X, Y of BUFFER with ARGB and return BUFFER.

X and Y are buffer-local pixel coordinates and ARGB is a 0xAARRGGBB colour.  The
rectangle is clipped to the buffer, so parts of it that fall outside are ignored
rather than an error."
  (let ((x1 (max 0 x))
        (y1 (max 0 y))
        (x2 (min (client-buffer-width buffer) (+ x width)))
        (y2 (min (client-buffer-height buffer) (+ y height))))
    (loop for row from y1 below y2
          do (loop for column from x1 below x2
                   do (setf (client-buffer-pixel buffer column row) argb))))
  buffer)
