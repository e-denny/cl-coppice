;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The phase-5 gate, second half (clause 27): the GPU draws the same frame pixman
;;;; draws (D70).
;;;;
;;;; Run by scripts/render-equivalence.sh, which compiles the scale client and sets
;;;; XDG_RUNTIME_DIR plus CL_EQUIV_CLIENT.  The shape of the check is the reason the
;;;; renderer interface exists (D69): the same scene, the same calls, two renderers,
;;;; and the pixels compared.  Nothing here knows which renderer it is driving --
;;;; that is the whole claim.
;;;;
;;;; Six cases, chosen because each one is a different way for a GPU renderer to be
;;;; wrong: a client's buffer at 1:1 (texture upload and premultiplied blending), the
;;;; same buffer magnified (sampling), a buffer-scale-2 client on a scale-2 output (the
;;;; filter must not fire at all), two quarter turns (the transform table), and a
;;;; scene with an opaque stack, a translucent veil and the software cursor (solid
;;;; fills, clipping, and the bitmap path).
;;;;
;;;; Every comparison is exact: byte for byte, including the alpha channel.  A GPU
;;;; whose blending rounds differently would fail, and that is deliberate -- a
;;;; tolerance is a decision for whoever finds the first case that needs one, and
;;;; `differs by one LSB on a blended edge' should be argued, not assumed.  The first
;;;; differing byte and its neighbourhood are printed for exactly that argument.

(asdf:load-system "cl-compositor-framework")

(in-package #:cl-user)

(defparameter *client* (uiop:getenv "CL_EQUIV_CLIENT"))
(defparameter *directory* nil)
(defparameter *compositor* nil)
(defparameter *gl* nil)
(defparameter *failures* 0)
(defparameter *checks* 0)

(defparameter *background* #xFF000000)
(defparameter *red* #xFFFF0000)
(defparameter *green* #xFF00FF00)
(defparameter *blue* #xFF0000FF)
(defparameter *white* #xFFFFFFFF)

(defun record-check (ok description &optional detail)
  (incf *checks*)
  (if ok
      (format t "  ok   ~A~@[ — ~A~]~%" description detail)
      (progn
        (incf *failures*)
        (format t "  FAIL ~A~@[ — ~A~]~%" description detail))))

;;; ---------------------------------------------------------------------------
;;; Running one scene on one renderer
;;; ---------------------------------------------------------------------------

(defmacro with-compositor ((renderer width height &key (scale 1)) &body body)
  "A fresh headless compositor using RENDERER, for BODY to fill with a scene."
  `(let ((*compositor*
           (cf:make-headless-compositor
            :width ,width :height ,height :scale ,scale
            :display-name "wayland-0"
            :runtime-dir *directory*
            :background *background*
            :renderer ,renderer)))
     (unwind-protect (locally ,@body)
       (wayland.server:close-display (cf:compositor-display *compositor*)))))

(defun pump-for (seconds)
  (let ((deadline (+ (get-internal-real-time)
                     (* seconds internal-time-units-per-second)))
        (display (cf:compositor-display *compositor*)))
    (loop until (> (get-internal-real-time) deadline)
          do (wayland.server:run-once display :timeout 0.01))))

(defun wait-for-mapped-surface (&key (seconds 20))
  "Pump until a client's buffer is committed and mapped, or give up.  Returns true.

The frame has to be rendered *while the client is on screen*.  The first version of this
gate ran the client to completion and then rendered, so every one of the five client
cases compared a frame with no client in it -- 40,000 pixels of background against
40,000 pixels of background -- and passed for four slices while the GPU drew red and
blue the wrong way round (D76)."
  (let ((deadline (+ (get-internal-real-time)
                     (* seconds internal-time-units-per-second)))
        (display (cf:compositor-display *compositor*)))
    (loop
      (when (some (lambda (surface)
                    (and (wayland.server:surface-mapped-p surface)
                         (wayland.server:surface-current-buffer surface)))
                  (cf:compositor-surfaces *compositor*))
        (return t))
      (when (> (get-internal-real-time) deadline)
        (return nil))
      (wayland.server:run-once display :timeout 0.01))))

(defun finish-client (process &key (status nil))
  "Let PROCESS exit after the frame it was waiting for, then insist that it did."
  (let ((deadline (+ (get-internal-real-time)
                     (* 10 internal-time-units-per-second))))
    (loop
      (unless (sb-ext:process-alive-p process)
        (return (or status (sb-ext:process-exit-code process))))
      (when (> (get-internal-real-time) deadline)
        (sb-ext:process-kill process 15)
        (return nil))
      (wayland.server:run-once (cf:compositor-display *compositor*) :timeout 0.01))))

(defun frame-from (renderer width height body &key (scale 1))
  "Run BODY against a compositor with RENDERER, and return the frame's pixels."
  (with-compositor (renderer width height :scale scale)
    (funcall body)
    (cf:invalidate-output *compositor*)
    (cf:render-frame *compositor*)
    (cf:frame-octets *compositor*)))

(defun client-frame-from (renderer width height arguments &key (scale 1))
  "The frame RENDERER draws while the scale client's buffer is on screen.

The client is left running until the frame is drawn: it commits one buffer and waits for
its frame callback, which the render sends, and only then exits -- so the pixels this
returns are the client's, and a case that quietly photographed an empty screen cannot
pass as a comparison."
  (with-compositor (renderer width height :scale scale)
    (setf (cf:compositor-cursor-visible-p *compositor*) nil)
    (let ((process (sb-ext:run-program *client* arguments :wait nil :output t :error t)))
      (unwind-protect
           (progn
             (unless (wait-for-mapped-surface)
               (error "the scale client never mapped a surface"))
             (cf:invalidate-output *compositor*)
             (cf:render-frame *compositor*)
             (let ((octets (cf:frame-octets *compositor*))
                   (status (finish-client process)))
               (unless (and status (zerop status))
                 (error "the scale client did not present a frame (exit ~A)" status))
               octets))
        (when (sb-ext:process-alive-p process)
          (sb-ext:process-kill process 15))))))

;;; ---------------------------------------------------------------------------
;;; Comparing two frames
;;; ---------------------------------------------------------------------------

(defun first-difference (a b)
  "The first index at which A and B differ, or NIL."
  (loop for index below (min (length a) (length b))
        when (/= (aref a index) (aref b index))
          return index))

(defun describe-difference (a b index)
  "The differing byte, its pixel's two words, and how many bytes differ in total."
  (let* ((pixel-start (- index (mod index 4)))
         (word-a (loop for offset below 4
                       for byte = (aref a (+ pixel-start offset))
                       for shift = (* 8 offset)
                       sum (ash byte shift)))
         (word-b (loop for offset below 4
                       for byte = (aref b (+ pixel-start offset))
                       for shift = (* 8 offset)
                       sum (ash byte shift)))
         (total (loop for i below (min (length a) (length b))
                      count (/= (aref a i) (aref b i)))))
    (format nil "first at byte ~D (pixel ~D): pixman #x~8,'0X, gl #x~8,'0X; ~D of ~D bytes differ~%         around it: pixman ~S~%                    gl     ~S"
            index (floor pixel-start 4) word-a word-b total (length a)
            (subseq a (max 0 (- pixel-start 4)) (min (length a) (+ pixel-start 16)))
            (subseq b (max 0 (- pixel-start 4)) (min (length b) (+ pixel-start 16))))))

(defun compare-frames (name reference gpu)
  "Compare two frames of the same size, byte for byte."
  (let ((index (first-difference reference gpu)))
    (record-check (and (null index) (= (length reference) (length gpu)))
                  (format nil "~A: the GPU's frame equals pixman's" name)
                  (if index
                      (describe-difference reference gpu index)
                      (format nil "~D bytes, all equal" (length reference))))))

(defun compare (name width height body &key (scale 1))
  "Draw the same thing on both renderers and compare the frames, byte for byte."
  (compare-frames name
                  (frame-from nil width height body :scale scale)
                  (frame-from *gl* width height body :scale scale)))

;;; ---------------------------------------------------------------------------
;;; The cases
;;; ---------------------------------------------------------------------------

(defun count-word (octets word)
  "How many pixels of OCTETS hold WORD (a premultiplied 0xAARRGGBB)."
  (loop for index below (length octets) by 4
        count (= word (logior (aref octets index)
                              (ash (aref octets (1+ index)) 8)
                              (ash (aref octets (+ index 2)) 16)
                              (ash (aref octets (+ index 3)) 24)))))

(defun client-case (name width height &key (scale 1) arguments)
  "The scale client's buffer, drawn by both renderers, compared -- and shown to be there.

The client's own quadrants are red and blue, so a frame that contains neither is a frame
without the client in it, and a comparison of two such frames proves nothing.  That is
checked first, every time, because it is exactly how this gate passed while the colours
were wrong (D76)."
  (let ((reference (client-frame-from nil width height arguments :scale scale)))
    (record-check (and (plusp (count-word reference #xFFFF0000))
                       (plusp (count-word reference #xFF0000FF)))
                  (format nil "~A: the client's red and blue are in the frame" name)
                  (format nil "red ~D px, blue ~D px"
                          (count-word reference #xFFFF0000)
                          (count-word reference #xFF0000FF)))
    (compare-frames name reference
                    (client-frame-from *gl* width height arguments :scale scale))))

(defun the-client-cases ()
  (format t "~%1. a client buffer at 1:1 (texture upload, premultiplied blending)~%")
  (client-case "client at scale 1" 200 200 :arguments (list "--attach" "0,0"))

  (format t "~%2. the same buffer magnified on a scale-2 output (sampling)~%")
  (client-case "client magnified 2x" 200 200 :scale 2 :arguments (list "--attach" "0,0"))

  (format t "~%3. a buffer-scale-2 client on a scale-2 output (1:1, no filter)~%")
  (client-case "client at buffer scale 2" 200 200 :scale 2
               :arguments (list "--scale" "2" "--attach" "0,0"))

  (format t "~%4. transform 90 (the transform table)~%")
  (client-case "client turned 90" 200 200
               :arguments (list "--transform" "1" "--attach" "0,0"))

  (format t "~%5. transform 180~%")
  (client-case "client turned 180" 200 200
               :arguments (list "--transform" "2" "--attach" "0,0")))

(defun the-scene-case ()
  (format t "~%6. a scene: opaque stack, translucent veil, and the software cursor~%")
  (compare "scene with a veil and a cursor" 120 90
           (lambda ()
             (let ((scene (cf:compositor-scene *compositor*)))
               (cf.scene:scene-add-node scene
                                        (cf.scene:make-rect-node 100 70 #xFF00FF00)
                                        :x 10 :y 10)
               (cf.scene:scene-add-node scene
                                        (cf.scene:make-rect-node 40 30 #xFF0000FF)
                                        :x 40 :y 40)
               (cf.scene:scene-add-node scene
                                        (cf.scene:make-rect-node 20 20 #x80808080)
                                        :x 70 :y 5)
               ;; The cursor is a bitmap rather than a buffer: the other drawing
               ;; path, and the one where premultiplied alpha has to survive.
               (setf (cf:compositor-cursor-visible-p *compositor*) t)
               (cf.scene:set-node-position
                (cf.scene:scene-cursor (cf:compositor-scene *compositor*)) 33 22)))))

;;; ---------------------------------------------------------------------------
;;; The debt repair (D74)
;;; ---------------------------------------------------------------------------
;;
;; Two buffers alternate, so the second one is repaired by copying the first.  The
;; claim to pin is that the copy is *exactly* the frame it stands for: a copy that
;; flipped a row, or sampled the wrong corner, would produce a frame that no
;; comparison of full repaints would ever catch, because nothing else draws that way.
(defun repaired-and-painted (renderer width height)
  "Two octet vectors: a frame repaired by copying, and the same frame painted whole.

Neither renderer draws a scene here -- this is about the copy itself -- so the frames
are a background and two rectangles, with a translucent veil painted *over the copied
pixels*, because blending over a copied frame is the one thing a wrong copy would turn
into a subtly wrong colour rather than a visibly wrong corner."
  (let* ((renderer (or renderer (cf.render:reference-renderer)))
         (a (cf.render:make-target width height :renderer renderer))
         (b (cf.render:make-target width height :renderer renderer))
         (c (cf.render:make-target width height :renderer renderer))
        (whole (cf.render:make-region :width width :height height)))
    (unwind-protect
         (progn
           (flet ((paint (target)
                    (cf.render:fill-target target *background*)
                    (cf.render:fill-rect target 8 8 60 40 #xFF00FF00)
                    (cf.render:fill-rect target 40 30 40 30 #xFF0000FF))
                  (veil (target)
                    (cf.render:fill-rect target 20 20 50 50 #x80808080)))
             (paint a)
             (cf.render:copy-target-region a b whole)
             (veil b)
             (paint c)
             (veil c))
           (values (cf.render:target-octets-copy b)
                   (cf.render:target-octets-copy c)))
      (cf.render:destroy-target a)
      (cf.render:destroy-target b)
      (cf.render:destroy-target c)
      (cf.render:destroy-region whole))))

(defun the-copy-case ()
  (format t "~%7. a buffer repaired by copying the other, against a full repaint (D74)~%")
  (let ((width 120) (height 90))
    (multiple-value-bind (pixman-copied pixman-painted)
        (repaired-and-painted nil width height)
      (multiple-value-bind (gpu-copied gpu-painted)
          (repaired-and-painted *gl* width height)
        (let ((index (first-difference pixman-copied pixman-painted)))
          (record-check (null index)
                        "pixman: a copied frame equals the same frame painted whole"
                        (if index
                            (describe-difference pixman-copied pixman-painted index)
                            (format nil "~D bytes, all equal" (length pixman-copied)))))
        (let ((index (first-difference gpu-copied gpu-painted)))
          (record-check (null index)
                        "the GPU: a copied frame equals the same frame painted whole"
                        (if index
                            (describe-difference gpu-copied gpu-painted index)
                            (format nil "~D bytes, all equal" (length gpu-copied)))))
        (let ((index (first-difference pixman-copied gpu-copied)))
          (record-check (null index)
                        "and the GPU's copied frame equals pixman's"
                        (if index
                            (describe-difference pixman-copied gpu-copied index)
                            (format nil "~D bytes, all equal" (length pixman-copied)))))))))

(defun main ()
  ;; The socket goes where the client will look for it: the driver script's
  ;; XDG_RUNTIME_DIR, which it also hands to the child.
  (setf *directory* (uiop:getenv "XDG_RUNTIME_DIR"))
  (unless (and *directory* (plusp (length *directory*)))
    (format t "  FAIL no XDG_RUNTIME_DIR; the driver script provides one~%")
    (uiop:quit 1))
  (format t "render-equivalence: the GPU's frame against pixman's (phase 5, D70)~%")
  (handler-case (setf *gl* (cf.render.gles2:make-gles2-renderer))
    (cf.render.gles2:gles2-error (condition)
      (format t "  SKIP no GPU renderer on this machine: ~A~%"
              (cf.render.gles2:gles2-error-detail condition))
      (uiop:quit 77))
    (error (condition)
      (format t "  FAIL opening the GPU renderer signalled ~A: ~A~%"
              (type-of condition) condition)
      (uiop:quit 1)))
  (unwind-protect
       (handler-case
           (progn (the-client-cases)
                  (the-scene-case)
                  (the-copy-case))
         (error (condition)
           (format t "  FAIL the comparison itself failed: ~A~%" condition)
           (incf *failures*)))
    (cf.render.gles2:close-gles2-renderer *gl*))
  (format t "  ---- ~D checks, ~D failed~%" *checks* *failures*)
  (uiop:quit (if (and (zerop *failures*) (plusp *checks*)) 0 1)))

(main)
