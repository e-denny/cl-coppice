;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What the pointer looks like: the shapes coppice draws itself, and when.
;;;;
;;;; The framework draws a client's cursor image when the client installed one and its own
;;;; arrow otherwise.  It has no opinion about the pointer over something a *compositor*
;;;; offers rather than a client -- a boundary line, a floating window's edge -- and that is
;;;; where a resize arrow is the honest picture: it says what a press here would do.
;;;;
;;;; The shapes are 16 x 16 ASCII tables, the same convention the framework's arrow uses
;;;; (X is an opaque black outline, W opaque white, anything else transparent), and each
;;;; one is turned into premultiplied ARGB8888 octets once and kept.  A resize arrow is
;;;; centred on the pointer, so its hotspot is the middle of the box; the arrow points with
;;;; its corner, which is the framework's image and hotspot.
;;;;
;;;; Whether a shape is shown is the pointer policy's answer, and it lives with the drag
;;;; that it announces (DRAG.lisp): the gesture needs Super, so a shape is shown while the
;;;; modifier is held, and while a grab is in flight whoever owns the pointer keeps saying
;;;; what it is doing.

(in-package #:cl-user)

(in-package #:coppice)

(defparameter +cursor-size+ 16
  "The side of a cursor image coppice draws, in layout pixels.

The framework's arrow is the same size and is drawn at the output scale, so a shape here
grows with the output like every other part of a window.")

(defparameter +cursor-shape-tables+
  '((:ew . ("................"
            "................"
            "................"
            ".....X.....X...."
            "....XWX...XWX..."
            "...XWWX...XWWX.."
            "..XWWWX...XWWWX."
            ".XWWWWXWWWWWWWWX"
            "..XWWWX...XWWWX."
            "...XWWX...XWWX.."
            "....XWX...XWX..."
            ".....X.....X...."
            "................"
            "................"
            "................"
            "................"))
    (:ns . ("......X..X......"
            ".....XWXXWX....."
            "....XWWXXWWX...."
            "...XWWWXXWWWX..."
            "..XWWWWXXWWWWX.."
            ".XWWWWWXXWWWWWX."
            ".XXXXXX..XXXXXX."
            "................"
            "................"
            ".XXXXXX..XXXXXX."
            ".XWWWWWXXWWWWWX."
            "..XWWWWXXWWWWX.."
            "...XWWWXXWWWX..."
            "....XWWXXWWX...."
            ".....XWXXWX....."
            "......X..X......"))
    (:nwse . ("................"
              ".XXXXXXX........"
              ".XWWWWX........."
              ".XWWWX.........."
              ".XWWWX.........."
              ".XWXXWX........."
              ".XX..XWX........"
              ".X....XWX....X.."
              ".......XWX..XX.."
              "........XWXXWX.."
              ".........XWWWX.."
              ".........XWWWX.."
              "........XWWWWX.."
              ".......XXXXXXX.."
              "................"
              "................"))
    (:nesw . ("................"
              ".......XXXXXXX.."
              "........XWWWWX.."
              ".........XWWWX.."
              "..........XWWX.."
              ".........XWXWX.."
              "........XWX.XX.."
              ".X.....XWX...X.."
              ".XX...XWX......."
              ".XWX.XWX........"
              ".XWWXWX........."
              ".XWWWX.........."
              ".XWWWWX........."
              ".XXXXXXX........"
              "................"
              "................"))
    (:move . ("................"
              ".......X........"
              "......XWX......."
              ".....XWWWX......"
              "....XWWWWWX....."
              "...XWWXWWWWX...."
              "..XWWX.XWWWWX..."
              ".XWWWWXWWWWWWX.."
              "..XWWWWWWWWWX..."
              "...XWWWWWWWX...."
              "....XWWWWWX....."
              ".....XWWWX......"
              "......XWX......."
              ".......X........"
              "................"
              "................"))
    )
  "The shapes coppice draws, as ASCII tables, 16 rows of 16 characters.

:EW and :NS are the two axis arrows a boundary line asks for; :NWSE and :NESW are a
floating window's corners; :MOVE is a floating window's body, where a drag moves the
window rather than resizing it.  The arrow itself is the framework's, because it is also
what a scene with no policy draws.")

(defvar *cursor-images* (make-hash-table :test #'eq)
  "The octets each shape was turned into, so a shape is built once per image.")

(defun cursor-table-octets (rows)
  "The premultiplied ARGB8888 octets ROWS describes, row-major.

Both colours are opaque, so premultiplied and straight are the same numbers; an
unrecognised character is transparent."
  (unless (= (length rows) +cursor-size+)
    (error "a cursor shape has ~D rows, not ~D" (length rows) +cursor-size+))
  (let ((octets (make-array (* 4 +cursor-size+ +cursor-size+)
                            :element-type '(unsigned-byte 8)
                            :initial-element 0)))
    (loop for row in rows
          for y from 0
          do (unless (= (length row) +cursor-size+)
               (error "a cursor row is ~D characters long, not ~D"
                      (length row) +cursor-size+))
             (loop for character across row
                   for x from 0
                   for argb = (case character
                                (#\X #xFF000000)
                                (#\W #xFFFFFFFF)
                                (t 0))
                   when (plusp argb)
                     do (let ((offset (* 4 (+ x (* +cursor-size+ y)))))
                          (setf (aref octets offset)       (ldb (byte 8 0) argb)
                                (aref octets (+ offset 1))  (ldb (byte 8 8) argb)
                                (aref octets (+ offset 2))  (ldb (byte 8 16) argb)
                                (aref octets (+ offset 3))  (ldb (byte 8 24) argb)))))
    octets))

(defun cursor-image (shape)
  "The octets, size and hotspot of SHAPE.

Returns five values: the premultiplied ARGB8888 octets, the width, the height and the
hotspot's X and Y.  :ARROW is the framework's own picture, pointing with its corner; every
other shape is centred on the pointer, because a double arrow that pointed with its corner
would be eight pixels away from the edge it is about.  Built once per shape and kept."
  (if (eq shape :arrow)
      (values (cf.scene:make-cursor-image) +cursor-size+ +cursor-size+ 0 0)
      (let ((cached (gethash shape *cursor-images*)))
        (unless cached
          (let ((rows (cdr (assoc shape +cursor-shape-tables+))))
            (unless rows
              (error "no cursor shape named ~S; the shapes are ~{~S~^, ~} and :ARROW"
                     shape (mapcar #'car +cursor-shape-tables+)))
            (setf cached (cursor-table-octets rows)
                  (gethash shape *cursor-images*) cached)))
        (values cached +cursor-size+ +cursor-size+
                (floor +cursor-size+ 2) (floor +cursor-size+ 2)))))

(defun set-cursor-shape (shape &optional (compositor *compositor*))
  "Make SHAPE the picture COMPOSITOR draws as the pointer, and return SHAPE.

The image is the compositor's own, so the scene's override flag is on for every shape but
:ARROW: over a client that installed its own cursor -- an I-beam over text -- the picture
the compositor is choosing is the answer to a question the client cannot answer, namely
what a press under this modifier would do.  The flag is off for the arrow, so a client's
cursor is drawn again as soon as the compositor has nothing to say.  A change asks for a
frame, because the pointer is part of the next one and no client damaged anything.

A shape that is already the current one is left alone: a motion across a boundary is many
events and one picture."
  (when compositor
    (unless (eq shape (compositor-cursor-shape compositor))
      (multiple-value-bind (octets width height hotspot-x hotspot-y) (cursor-image shape)
        (let ((scene (cf:compositor-scene compositor)))
          (scene:set-scene-cursor-image scene octets width height
                                        :hotspot-x hotspot-x :hotspot-y hotspot-y)
          (setf (scene:scene-cursor-override-p scene) (not (eq shape :arrow)))))
      (setf (compositor-cursor-shape compositor) shape)
      (cf:request-frame compositor))
    shape))

(defun cursor-shape-for-axis (axis)
  "The resize arrow for a line whose AXIS is :X or :Y: :EW or :NS."
  (ecase axis
    (:x :ew)
    (:y :ns)))

(defun cursor-shape-for-edges (edges)
  "The shape a press on EDGES of a floating window would use.

EDGES is FLOATING-EDGES' answer.  A corner is a diagonal arrow whose direction is the one
the drag would grow the window in; one edge is its axis; no edge at all is the body of the
window, where the drag moves it."
  (let ((left (and (member :left edges) t))
        (right (and (member :right edges) t))
        (top (and (member :top edges) t))
        (bottom (and (member :bottom edges) t)))
    (cond
      ;; A corner arrow runs along the diagonal the drag grows the window on: the
      ;; top-left and bottom-right corners run one way, the other two the other.
      ((and (or left right) (or top bottom))
       (if (or (and left top) (and right bottom)) :nwse :nesw))
      ((or left right) :ew)
      ((or top bottom) :ns)
      (t :move))))
