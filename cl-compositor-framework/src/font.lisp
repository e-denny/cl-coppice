;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; cf.font: a 5x7 bitmap font and the rasteriser that draws it into
;;;; premultiplied ARGB8888 (docs/framework.md §4).
;;;;
;;;; The font is a table of ninety-five glyphs, one string each, seven rows of
;;;; five cells, covering printable ASCII from space to tilde.  That is enough
;;;; for the first text a compositor draws, the window titles in an Alt+Tab
;;;; switcher, and it needs no font library, no configuration and no files.  A
;;;; glyph is readable and diffable by hand, and the table is checked twice on
;;;; the way in: PARSE-GLYPH-ROWS refuses a glyph that is not exactly seven rows
;;;; of five '#' and '.' cells, and BUILD-FONT refuses a table of the wrong
;;;; length, so a typo is a load-time error rather than a strange picture later.
;;;;
;;;; The font is not a text renderer: no shaping, no kerning, no combining
;;;; marks, no BiDi, one size, no hinting.  A character outside the table draws
;;;; as the fallback glyph, a question mark, because dropping it would silently
;;;; shorten a title.
;;;;
;;;; The contract is one font cell per layout pixel.  TEXT-WIDTH and TEXT-HEIGHT
;;;; answer in layout pixels, and RASTERIZE-TEXT takes the output's scale and
;;;; draws each cell as SCALE x SCALE device pixels -- so a glyph at scale 2 is
;;;; drawn bigger, not upscaled from a small picture.

(in-package #:cf.font)

;;; ---------------------------------------------------------------------------
;;; Metrics
;;; ---------------------------------------------------------------------------

(defconstant +glyph-width+ 5 "The width of one glyph in cells, five.")
(defconstant +glyph-height+ 7 "The height of one glyph in cells, seven.")
(defconstant +glyph-advance+ 6
  "The distance from one glyph's left edge to the next, in cells: five plus a
blank spacing column.

That column is the only spacing the font has -- no kerning and no per-glyph
widths -- which makes TEXT-WIDTH a multiplication instead of a loop.")
(defconstant +first-char-code+ 32
  "The character code of the first glyph in the table: space, 32.")
(defconstant +last-char-code+ 126
  "The character code of the last glyph in the table: tilde, 126.

Together with +FIRST-CHAR-CODE+ this range is printable ASCII, inclusive at both
ends.")
(defconstant +fallback-character+ #\?
  "The character drawn for a code the table does not cover: a question mark.

Dropping an unknown character would silently shorten a title; a question mark
says the text was not understood.")

(defun glyph-count ()
  "The number of glyphs the table holds: 95, one per printable ASCII character.

Returns an integer."
  (1+ (- +last-char-code+ +first-char-code+)))

;;; ---------------------------------------------------------------------------
;;; The table
;;; ---------------------------------------------------------------------------
;;
;; One string per glyph, in character-code order from 32 (space) to 126 (tilde).
;; A string is seven rows of five cells, '#' for a lit cell and '.' for a clear
;; one, with a slash between rows.
;;
;; Written by hand and read by hand: a glyph is recognisable at a glance and a
;; change to one is a diff to one.  PARSE-GLYPH-ROWS refuses any string that is
;; not exactly 7 x 5 of '#' and '.', so a typo in the table fails at load time
;; rather than showing up as a strange picture a week later.

(defparameter +glyph-rows+
  '(
    ;; 32 space through 47 slash
    "...../...../...../...../...../...../....."      ; 32
    "..#../..#../..#../..#../..#../...../..#.."      ; 33 !
    ".#.#./.#.#./...../...../...../...../....."      ; 34 "
    ".#.#./.#.#./#####/.#.#./#####/.#.#./.#.#."      ; 35 #
    "..#../.####/#.#../.###./..#.#/####./..#.."      ; 36 $
    "##..#/##.#./...#./..#../.#.../#.##./#.##."      ; 37 %
    ".##../#..#./#.#../.#.../#.#.#/#..#./.##.#"      ; 38 &
    "..#../..#../...../...../...../...../....."      ; 39 '
    "...#./..#../.#.../.#.../.#.../..#../...#."      ; 40 (
    ".#.../..#../...#./...#./...#./..#../.#..."      ; 41 )
    "...../..#../#.#.#/.###./#.#.#/..#../....."      ; 42 *
    "...../..#../..#../#####/..#../..#../....."      ; 43 +
    "...../...../...../...../...../..#../.#..."      ; 44 ,
    "...../...../...../#####/...../...../....."      ; 45 -
    "...../...../...../...../...../...../..#.."      ; 46 .
    "....#/...#./...#./..#../.#.../.#.../#...."      ; 47 /
    ;; 48 zero through 57 nine
    ".###./#...#/#..##/#.#.#/##..#/#...#/.###."      ; 48 0
    "..#../.##../..#../..#../..#../..#../.###."      ; 49 1
    ".###./#...#/....#/...#./..#../.#.../#####"      ; 50 2
    "####./....#/....#/.###./....#/....#/####."      ; 51 3
    "...#./..##./.#.#./#..#./#####/...#./...#."      ; 52 4
    "#####/#..../####./....#/....#/#...#/.###."      ; 53 5
    "..##./.#.../#..../####./#...#/#...#/.###."      ; 54 6
    "#####/....#/...#./..#../.#.../.#.../.#..."      ; 55 7
    ".###./#...#/#...#/.###./#...#/#...#/.###."      ; 56 8
    ".###./#...#/#...#/.####/....#/...#./.##.."      ; 57 9
    ;; 58 colon through 64 at
    "...../...../..#../...../..#../...../....."      ; 58 :
    "...../...../..#../...../..#../.#.../....."      ; 59 ;
    "...../...#./..#../.#.../..#../...#./....."      ; 60 <
    "...../...../#####/...../#####/...../....."      ; 61 =
    "...../.#.../..#../...#./..#../.#.../....."      ; 62 >
    ".###./#...#/....#/...#./..#../...../..#.."      ; 63 ?
    ".###./#...#/#.###/#.#.#/#.###/#..../.###."      ; 64 @
    ;; 65 A through 90 Z
    "..#../.#.#./#...#/#...#/#####/#...#/#...#"      ; 65 A
    "####./#...#/#...#/####./#...#/#...#/####."      ; 66 B
    ".###./#...#/#..../#..../#..../#...#/.###."      ; 67 C
    "###../#..#./#...#/#...#/#...#/#..#./###.."      ; 68 D
    "#####/#..../#..../####./#..../#..../#####"      ; 69 E
    "#####/#..../#..../####./#..../#..../#...."      ; 70 F
    ".###./#...#/#..../#.###/#...#/#...#/.###."      ; 71 G
    "#...#/#...#/#...#/#####/#...#/#...#/#...#"      ; 72 H
    ".###./..#../..#../..#../..#../..#../.###."      ; 73 I
    "..###/...#./...#./...#./...#./#..#./.##.."      ; 74 J
    "#...#/#..#./#.#../##.../#.#../#..#./#...#"      ; 75 K
    "#..../#..../#..../#..../#..../#..../#####"      ; 76 L
    "#...#/##.##/#.#.#/#.#.#/#...#/#...#/#...#"      ; 77 M
    "#...#/##..#/#.#.#/#..##/#...#/#...#/#...#"      ; 78 N
    ".###./#...#/#...#/#...#/#...#/#...#/.###."      ; 79 O
    "####./#...#/#...#/####./#..../#..../#...."      ; 80 P
    ".###./#...#/#...#/#...#/#.#.#/#..#./.##.#"      ; 81 Q
    "####./#...#/#...#/####./#.#../#..#./#...#"      ; 82 R
    ".####/#..../#..../.###./....#/....#/####."      ; 83 S
    "#####/..#../..#../..#../..#../..#../..#.."      ; 84 T
    "#...#/#...#/#...#/#...#/#...#/#...#/.###."      ; 85 U
    "#...#/#...#/#...#/#...#/#...#/.#.#./..#.."      ; 86 V
    "#...#/#...#/#...#/#.#.#/#.#.#/##.##/#...#"      ; 87 W
    "#...#/#...#/.#.#./..#../.#.#./#...#/#...#"      ; 88 X
    "#...#/#...#/.#.#./..#../..#../..#../..#.."      ; 89 Y
    "#####/....#/...#./..#../.#.../#..../#####"      ; 90 Z
    ;; 91 bracket through 96 backtick
    ".###./.#.../.#.../.#.../.#.../.#.../.###."      ; 91 [
    "#..../.#.../.#.../..#../...#./...#./....#"      ; 92 backslash
    ".###./...#./...#./...#./...#./...#./.###."      ; 93 ]
    "..#../.#.#./#...#/...../...../...../....."      ; 94 ^
    "...../...../...../...../...../...../#####"      ; 95 _
    ".#.../..#../...../...../...../...../....."      ; 96 `
    ;; 97 a through 122 z
    "...../...../.###./....#/.####/#...#/.####"      ; 97 a
    "#..../#..../####./#...#/#...#/#...#/####."      ; 98 b
    "...../...../.###./#..../#..../#...#/.###."      ; 99 c
    "....#/....#/.####/#...#/#...#/#...#/.####"      ; 100 d
    "...../...../.###./#...#/#####/#..../.###."      ; 101 e
    "..##./.#..#/.#.../####./.#.../.#.../.#..."      ; 102 f
    "...../.####/#...#/#...#/.####/....#/.###."      ; 103 g
    "#..../#..../####./#...#/#...#/#...#/#...#"      ; 104 h
    "..#../...../.##../..#../..#../..#../.###."      ; 105 i
    "...#./...../..##./...#./...#./#..#./.##.."      ; 106 j
    "#..../#..../#..#./#.#../##.../#.#../#..#."      ; 107 k
    ".##../..#../..#../..#../..#../..#../.###."      ; 108 l
    "...../...../##.#./#.#.#/#.#.#/#.#.#/#...#"      ; 109 m
    "...../...../####./#...#/#...#/#...#/#...#"      ; 110 n
    "...../...../.###./#...#/#...#/#...#/.###."      ; 111 o
    "...../...../####./#...#/####./#..../#...."      ; 112 p
    "...../...../.####/#...#/.####/....#/....#"      ; 113 q
    "...../...../#.##./##..#/#..../#..../#...."      ; 114 r
    "...../...../.####/#..../.###./....#/####."      ; 115 s
    ".#.../.#.../####./.#.../.#.../.#..#/..##."      ; 116 t
    "...../...../#...#/#...#/#...#/#..##/.##.#"      ; 117 u
    "...../...../#...#/#...#/#...#/.#.#./..#.."      ; 118 v
    "...../...../#...#/#.#.#/#.#.#/#.#.#/.#.#."      ; 119 w
    "...../...../#...#/.#.#./..#../.#.#./#...#"      ; 120 x
    "...../...../#...#/#...#/.####/....#/.###."      ; 121 y
    "...../...../#####/...#./..#../.#.../#####"      ; 122 z
    ;; 123 brace through 126 tilde
    "...##/..#../..#../.#.../..#../..#../...##"      ; 123 {
    "..#../..#../..#../..#../..#../..#../..#.."      ; 124 |
    "##.../..#../..#../...#./..#../..#../##..."      ; 125 }
    "...../...../.#..#/#.#.#/#..#./...../.....")    ; 126 ~
  "The glyph table: printable ASCII from space (32) to tilde (126) in
character-code order, one seven-row string per glyph.")

;;; ---------------------------------------------------------------------------
;;; Loading the table
;;; ---------------------------------------------------------------------------

(defun parse-glyph-rows (string)
  "STRING's seven row masks, five bits each, most significant bit leftmost.

STRING is one row of the glyph table: seven rows of five cells, '#' for a lit
cell and '.' for a clear one, joined by slashes.  Signals an error unless it has
exactly that shape, which is what turns a typo in the table into a load-time
failure instead of a strange picture.

Returns an octet vector of seven masks."
  (let ((expected (1- (* +glyph-height+ (1+ +glyph-width+)))))
    (unless (= (length string) expected)
      (error "~S is ~D characters long; a glyph is ~D (seven rows of five, six slashes)"
             string (length string) expected)))
  (let ((rows (make-array +glyph-height+ :element-type '(unsigned-byte 8))))
    (loop for row from 0 below +glyph-height+
          for start = (* row (1+ +glyph-width+))
          do (let ((mask 0))
               (loop for column from 0 below +glyph-width+
                     for index = (+ start column)
                     do (case (char string index)
                          (#\# (setf (ldb (byte 1 (- +glyph-width+ 1 column)) mask) 1))
                          (#\. nil)
                          (t (error "glyph ~S: ~S at ~D is neither '#' nor '.'"
                                    string (char string index) index))))
               (setf (aref rows row) mask))
             (when (< row (1- +glyph-height+))
               (unless (char= #\/ (char string (+ start +glyph-width+)))
                 (error "glyph ~S: row ~D is not terminated by '/'" string row))))
    rows))

(defun build-font (glyphs)
  "GLYPHS as one flat row-major octet array: glyph g, row r at (+ (* g 7) r).

GLYPHS is a list of slashed 7x5 strings in character-code order.  The length is
checked rather than assumed: a font that is quietly missing its last six glyphs
draws a title with the wrong letters in it and looks like a rendering bug, so a
table of the wrong length signals an error.

Returns an (UNSIGNED-BYTE 8) vector of (* (GLYPH-COUNT) 7) masks."
  (unless (= (length glyphs) (glyph-count))
    (error "the font has ~D glyphs; printable ASCII is ~D"
           (length glyphs) (glyph-count)))
  (let ((font (make-array (* (glyph-count) +glyph-height+)
                          :element-type '(unsigned-byte 8))))
    (loop for string in glyphs
          for glyph from 0
          do (replace font (parse-glyph-rows string)
                      :start1 (* glyph +glyph-height+)))
    font))

(defparameter +font+ (build-font +glyph-rows+)
  "The glyph table compiled to one flat array: ninety-five glyphs of seven
five-bit rows each, in character-code order, glyph g's row r at (+ (* g 7) r).")

(defun glyph-index (character)
  "CHARACTER's glyph number in the flat font.

The table covers printable ASCII, so a character in that range maps to its own
glyph and every other character maps to the fallback glyph's.  Returns an index
into +FONT+."
  (let ((code (char-code character)))
    (if (<= +first-char-code+ code +last-char-code+)
        (- code +first-char-code+)
        (- (char-code +fallback-character+) +first-char-code+))))

(defun glyph-row-mask (character row)
  "The five-bit mask of ROW of CHARACTER's glyph.

CHARACTER is any character; one outside the table draws as the fallback glyph.
ROW counts from 0 at the top of the glyph to 6 at the bottom.  Returns an
integer whose bit 4 is the leftmost cell of the row and bit 0 the rightmost, a
zero bit meaning a clear cell."
  (aref +font+ (+ (* (glyph-index character) +glyph-height+) row)))

(defun glyph-cell-p (character column row)
  "Is the cell at COLUMN and ROW of CHARACTER's glyph lit?

CHARACTER is any character; one outside the table draws as the fallback glyph.
COLUMN is 0 for the leftmost cell and 4 for the rightmost, ROW 0 for the top row
and 6 for the bottom.  Returns true when the cell is lit and NIL when it is
clear."
  (logbitp (- +glyph-width+ 1 column) (glyph-row-mask character row)))

;;; ---------------------------------------------------------------------------
;;; Measuring
;;; ---------------------------------------------------------------------------

(defun text-width (text)
  "The width of TEXT in layout pixels, before any scaling.

TEXT is a string.  Each glyph is five cells wide plus a one-cell gap, so n
glyphs measure 6n-1 cells and the last glyph ends where its pixels end rather
than a cell early.  Returns the width as a non-negative integer; an empty TEXT
is zero cells wide."
  (if (plusp (length text))
      (1- (* (length text) +glyph-advance+))
      0))

(defun text-height ()
  "The height of a line of text in layout pixels, before any scaling.

The font has one size, so every line is one glyph tall: seven cells.  Returns an
integer."
  +glyph-height+)

(defun truncate-text (text maximum-width)
  "TEXT shortened to fit MAXIMUM-WIDTH layout pixels, ending in an ellipsis when
it is cut.

TEXT is the string and MAXIMUM-WIDTH a bound in layout pixels, before scaling.
Cutting is what keeps a stranger's 300-character title from widening the
switcher past the output.  A TEXT that already fits is returned as it is,
unchanged and not copied.  The ellipsis is three dots and counts toward the
bound, so the result measures 6(n+3)-1 cells for n kept characters; when
MAXIMUM-WIDTH leaves room for no character of TEXT before it, the result is the
empty string rather than a lone ellipsis.

Returns a string."
  (if (<= (text-width text) maximum-width)
      text
      ;; The longest prefix whose width plus the ellipsis still fits: n glyphs
      ;; and three dots measure 6(n+3)-1 cells, so n is (MAXIMUM-WIDTH-17)/6.
      (let ((characters (max 0 (min (length text) (floor (- maximum-width 17) 6)))))
        (if (plusp characters)
            (concatenate 'string (subseq text 0 characters) "...")
            ""))))

;;; ---------------------------------------------------------------------------
;;; Rasterising
;;; ---------------------------------------------------------------------------
;;
;; Rasters are premultiplied ARGB8888, and one font cell is SCALE x SCALE
;; device pixels.  The colour is written as it is given, so it must already be
;; premultiplied, exactly like a rectangle's; an opaque colour is the same
;; number either way, which is what a text colour should be.  Text that is not
;; opaque is text that has to be blended, and nothing here needs it.

(defun write-pixel (octets offset argb)
  "Store ARGB at OFFSET of OCTETS as four little-endian bytes: blue, green, red,
alpha.

OFFSET is a byte index into OCTETS, four times the pixel number."
  (setf (aref octets offset) (ldb (byte 8 0) argb)
        (aref octets (+ offset 1)) (ldb (byte 8 8) argb)
        (aref octets (+ offset 2)) (ldb (byte 8 16) argb)
        (aref octets (+ offset 3)) (ldb (byte 8 24) argb)))

(defun rasterize-text (text colour scale)
  "TEXT as premultiplied ARGB8888 octets at SCALE device pixels per cell.

TEXT is the string to draw.  COLOUR is the ARGB8888 value of a lit pixel; it is
written as given, so it must already be premultiplied and opaque, exactly like
a rectangle's colour.  SCALE is the number of device pixels per cell, rounded to
the nearest integer and clamped to at least 1.  Every lit cell becomes a SCALE x
SCALE block, so a glyph at scale 2 is 10x14 device pixels drawn 1:1: bigger, not
upscaled.

Returns three values: the octets, WIDTH and HEIGHT in *device* pixels.  The
octets are 4 * WIDTH * HEIGHT bytes in little-endian B, G, R, A order, zero
wherever the glyph is clear; WIDTH is (6n-1) * SCALE for n characters and
HEIGHT is 7 * SCALE.  An empty TEXT gives WIDTH zero and an empty octet vector,
which draws nothing; the caller checks."
  (let* ((scale (max 1 (round scale)))
         (width (* (text-width text) scale))
         (height (* (text-height) scale))
         (octets (make-array (* 4 width height)
                             :element-type '(unsigned-byte 8) :initial-element 0)))
    (when (and (plusp width) (plusp height))
      (loop for character across text
            for glyph from 0
            do (loop for row from 0 below +glyph-height+
                     do (loop for column from 0 below +glyph-width+
                              when (glyph-cell-p character column row)
                                do (loop for dy from 0 below scale
                                         for y = (+ (* row scale) dy)
                                         do (loop for dx from 0 below scale
                                                  for x = (+ (* (+ (* glyph
                                                                     +glyph-advance+)
                                                                   column)
                                                                scale)
                                                             dx)
                                                  do (write-pixel octets
                                                                  (* 4 (+ x (* width y)))
                                                                  colour)))))))
    (values octets width height)))
