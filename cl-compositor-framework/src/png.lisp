;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; PNG writing for readback and golden tests.
;;;;
;;;; The encoder is as small as a correct PNG can be: RGBA8 colour, filter 0 on
;;;; every scanline, and deflate "stored" blocks.  That needs no compression
;;;; library and no external dependency, and the result is a file any viewer and
;;;; any test can read.  A screenshot is a debugging artifact, so its size is
;;;; not worth a compressor; if size ever matters, a real deflate is a
;;;; one-function change.
;;;;
;;;; The checksums are the real ones.  PNG checks each chunk with a CRC-32 and
;;;; the zlib wrapper around the pixel data carries an Adler-32, so a viewer
;;;; rejects a file that gets either wrong.  Both are big-endian on the wire.

(in-package #:cf.backend.headless.png)

;;; ---------------------------------------------------------------------------
;;; Checksums
;;; ---------------------------------------------------------------------------

;; The reflected CRC-32 polynomial, #xEDB88320, tabulated once at load time, so
;; CRC32 costs one table lookup per octet, not eight shift-and-test rounds.
(defparameter +crc-table+
  (let ((table (make-array 256 :element-type '(unsigned-byte 32))))
    (dotimes (index 256 table)
      (let ((value index))
        (dotimes (bit 8)
          (setf value (if (logtest value 1)
                          (logxor #xEDB88320 (ash value -1))
                          (ash value -1))))
        (setf (aref table index) (ldb (byte 32 0) value))))))

(defun crc32 (octets &key (start 0) (end (length octets)))
  "Return the CRC-32 of OCTETS between START and END.

START defaults to 0 and END to the length of OCTETS.  PNG stores one per chunk,
computed over the chunk type and its data.  The result is a 32-bit non-negative
integer, the form PNG writes."
  (let ((crc #xFFFFFFFF))
    (loop for index from start below end
          do (setf crc (logxor (aref +crc-table+
                                     (logand #xFF (logxor crc (aref octets index))))
                               (ash crc -8))))
    (logand #xFFFFFFFF (logxor crc #xFFFFFFFF))))

(defun adler32 (octets)
  "Return the Adler-32 of OCTETS, the checksum zlib ends a stream with.

The two running sums are reduced modulo 65521, the largest prime below 2^16, so
each fits in 16 bits; the result is the second sum in the high half and the
first in the low."
  (let ((a 1) (b 0))
    (loop for octet across octets
          do (setf a (mod (+ a octet) 65521)
                   b (mod (+ b a) 65521)))
    (logior (ash b 16) a)))

;;; ---------------------------------------------------------------------------
;;; Byte plumbing
;;; ---------------------------------------------------------------------------

(defun u32-octets (value)
  "Return VALUE as four big-endian octets.

This is the order PNG writes chunk lengths and CRCs in, and the order zlib
writes its Adler-32 in, unlike the little-endian Wayland messages next door."
  (let ((octets (make-array 4 :element-type '(unsigned-byte 8))))
    (dotimes (index 4 octets)
      (setf (aref octets index) (ldb (byte 8 (* 8 (- 3 index))) value)))))

(defun chunk (type-octets data)
  "Return one PNG chunk built from TYPE-OCTETS and DATA.

A chunk is the length of DATA, the four type octets, the data itself, and a
CRC-32 taken over the type and the data but not over the length."
  (let* ((type-and-data (concatenate '(vector (unsigned-byte 8)) type-octets data))
         (out (concatenate '(vector (unsigned-byte 8))
                           (u32-octets (length data))
                           type-and-data
                           (u32-octets (crc32 type-and-data)))))
    out))

(defun octets-of (string)
  (let ((octets (make-array (length string) :element-type '(unsigned-byte 8))))
    (dotimes (index (length string) octets)
      (setf (aref octets index) (char-code (char string index))))))

(defun zlib-stored (data)
  "Return DATA wrapped in a zlib stream of uncompressed deflate blocks.

The stream is a two-octet header, DATA split into stored blocks of at most 65535
octets (the most a stored block's length field can hold), and a trailing
Adler-32 over DATA.  A stored block is a five-octet header -- a final-block
flag, the length, and the one's complement of the length -- followed by the
octets themselves, so the output is DATA plus a small, fixed overhead."
  (let* ((blocks (ceiling (max 1 (length data)) 65535))
         (out (make-array (+ 2 (* blocks 5) (length data) 4)
                          :element-type '(unsigned-byte 8)))
         (position 2))
    ;; CMF and FLG: deflate with a 32 KiB window, then a header value that is a
    ;; multiple of 31, the check zlib performs on these two octets together.
    (setf (aref out 0) #x78 (aref out 1) #x01)
    ;; Empty DATA still needs one empty final block, hence the MAX 1 in both the
    ;; block count above and the loop bound here.  Every block is stored: BTYPE
    ;; 00 in the low bits of the first octet, BFINAL set on the last block.
    (loop for offset from 0 below (max 1 (length data)) by 65535
          for length = (min 65535 (- (length data) offset))
          do (setf (aref out position) (if (= length (- (length data) offset)) 1 0)
                   (aref out (+ position 1)) (ldb (byte 8 0) length)
                   (aref out (+ position 2)) (ldb (byte 8 8) length)
                   (aref out (+ position 3)) (ldb (byte 8 0) (logxor length #xFFFF))
                   (aref out (+ position 4)) (ldb (byte 8 8) (logxor length #xFFFF)))
             (replace out data :start1 (+ position 5) :start2 offset
                           :end2 (+ offset length))
             (incf position (+ 5 length)))
    (let ((adler (u32-octets (adler32 data))))
      (replace out adler :start1 position))
    out))

;;; ---------------------------------------------------------------------------
;;; The encoder
;;; ---------------------------------------------------------------------------

(defun write-png (path octets width height &key (stride (* width 4)))
  "Write OCTETS as an RGBA8 PNG file at PATH and return PATH.

OCTETS holds a WIDTH by HEIGHT image in premultiplied ARGB8888, in little-endian
memory order (bytes B, G, R, A), as a pixman target produces it.  WIDTH and
HEIGHT are in pixels.  STRIDE is the distance in octets from the first pixel of
one row to the first pixel of the next and defaults to WIDTH times four; a row
is read at ROW times STRIDE, so a mapping of a larger surface can be passed as
it stands.

The alpha channel is written as it arrives: premultiplied ARGB is what pixman
produced, and a screenshot shows exactly that.  Scanlines use filter 0 and the
pixel data is deflated in stored blocks.  An existing file at PATH is replaced."
  (let* ((raw (make-array (* height (1+ (* width 4)))
                          :element-type '(unsigned-byte 8)))
         (position 0))
    ;; Each scanline starts with filter byte 0, then the pixels in PNG order
    ;; (R, G, B, A); the source memory holds B, G, R, A.
    (dotimes (row height)
      (setf (aref raw position) 0)
      (incf position)
      (loop for column below width
            for source = (+ (* row stride) (* column 4))
            do (setf (aref raw position) (aref octets (+ source 2))
                     (aref raw (+ position 1)) (aref octets (+ source 1))
                     (aref raw (+ position 2)) (aref octets source)
                     (aref raw (+ position 3)) (aref octets (+ source 3)))
               (incf position 4)))
    ;; The IHDR body: 8-bit samples, colour type 6 (truecolour with alpha),
    ;; deflate, filter method 0, and no interlace.
    (let* ((ihdr (concatenate '(vector (unsigned-byte 8))
                              (u32-octets width)
                              (u32-octets height)
                              #(8 6 0 0 0)))
           (png (concatenate '(vector (unsigned-byte 8))
                             #(137 80 78 71 13 10 26 10)  ; PNG signature
                             (chunk (octets-of "IHDR") ihdr)
                             (chunk (octets-of "IDAT") (zlib-stored raw))
                             (chunk (octets-of "IEND") #()))))
      (with-open-file (stream path :direction :output
                                   :element-type '(unsigned-byte 8)
                                   :if-exists :supersede
                                   :if-does-not-exist :create)
        (write-sequence png stream))
      path)))
