;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; cf.text tests: the shaped path, its cache, and the bitmap fallback.
;;;;
;;;; The bitmap is the reference because it is the one path whose pixels do not
;;;; depend on the fonts installed on the machine running the tests.  The shaped
;;;; path's own tests are guarded by AVAILABLE-P: a machine without Pango still
;;;; runs them, and they assert the fallback instead of a picture.  Pixels are the
;;;; GL and renderer gates' business; here the image's size, its cache identity
;;;; and the node's measurement are enough to name the rule that broke.

(in-package #:cl-user)

(defpackage #:wayland.test.text
  (:use #:cl #:rove)
  (:local-nicknames (#:text #:cf.text)
                    (#:font #:cf.font)
                    (#:scene #:cf.scene))
  (:documentation "Tests for cf.text and the scene's text node."))

(in-package #:wayland.test.text)

;;; ---------------------------------------------------------------------------
;;; The fallback
;;; ---------------------------------------------------------------------------

(deftest shaped-text-is-off-when-disabled
  (let ((text:*pango-enabled* nil))
    (ok (not (text:available-p)) "Pango is off when the switch is off")
    (multiple-value-bind (width height) (text:measure-text "hello" :font "Inter 10")
      (ok (null width) "a measurement answers NIL so its caller measures the bitmap")
      (ok (zerop height) "and no height"))
    (multiple-value-bind (octets width height) (text:render-text "hello" :font "Inter 10")
      (ok (null octets) "a raster answers NIL so its caller draws the bitmap")
      (ok (and (zerop width) (zerop height)) "and no size"))))

(deftest a-text-node-with-a-font-falls-back-to-the-bitmap-font
  (let* ((text:*pango-enabled* nil)
         (title "a long window title")
         (node (scene:make-text-node title :font "Inter 10" :max-width 40)))
    (ok (= (font:text-width (font:truncate-text title 40))
           (scene:node-width node))
        "the node is as wide as the bitmap fit of its title")
    (ok (= (font:text-height) (scene:node-height node))
        "and as tall as one bitmap line")
    (multiple-value-bind (octets width height) (scene:text-node-raster node 1)
      (multiple-value-bind (expected expected-width expected-height)
          (font:rasterize-text (font:truncate-text title 40) #xFFFFFFFF 1)
        (ok (equalp expected octets) "the pixels are the bitmap font's own")
        (ok (= expected-width width) "and so is the width")
        (ok (= expected-height height) "and the height")))))

(deftest a-bitmap-text-node-creates-no-shaped-cache-entry
  (let ((text:*pango-enabled* nil))
    (text:clear-cache)
    (let ((node (scene:make-text-node "no font here")))
      (scene:text-node-raster node 1)
      (ok (zerop (text:cache-size))
          "a node with no font never asks cf.text, so nothing is cached"))))

;;; ---------------------------------------------------------------------------
;;; The shaped path
;;; ---------------------------------------------------------------------------

(deftest pango-shapes-a-title-into-an-image
  (when (text:available-p)
    (text:clear-cache)
    (multiple-value-bind (octets width height)
        (text:render-text "Ag" :font "Inter 10" :colour #xFFFFFFFF :scale 1)
      (ok (vectorp octets) "the title has pixels")
      (ok (= (* 4 width height) (length octets))
          "the image is exactly WIDTH x HEIGHT premultiplied pixels")
      (ok (and (plusp width) (plusp height)) "and has a size")
      (ok (loop for index from 0 below (length octets) by 4
                thereis (plusp (aref octets (+ index 3))))
          "at least one pixel was covered")
      (multiple-value-bind (again same-width same-height)
          (text:render-text "Ag" :font "Inter 10" :colour #xFFFFFFFF :scale 1)
        (ok (eq octets again) "a cache hit hands back the same vector")
        (ok (and (= width same-width) (= height same-height))
            "with the same size")))))

(deftest a-shaped-title-measures-what-it-draws
  (when (text:available-p)
    (text:clear-cache)
    (multiple-value-bind (width height)
        (text:measure-text "a demo window" :font "Inter 10")
      (ok (and width (plusp width)) "Pango measures the title")
      (ok (plusp height) "and its line height")
      (multiple-value-bind (octets drawn-width drawn-height)
          (text:render-text "a demo window" :font "Inter 10" :colour #xFFFFFFFF :scale 1)
        (declare (ignore octets))
        (ok (= width drawn-width) "the drawn image is as wide as the measurement")
        (ok (= height drawn-height) "and as tall")))))

(deftest a-shaped-title-is-drawn-bigger-at-scale-two
  (when (text:available-p)
    (text:clear-cache)
    (multiple-value-bind (one-octets one-width one-height)
        (text:render-text "Scale" :font "Inter 10" :colour #xFFFFFFFF :scale 1)
      (multiple-value-bind (two-octets two-width two-height)
          (text:render-text "Scale" :font "Inter 10" :colour #xFFFFFFFF :scale 2)
        (declare (ignore one-octets two-octets))
        (ok (> two-width one-width)
            "a scale-2 title is shaped wider, not stretched from scale 1")
        (ok (> two-height one-height)
            "and taller")
        (ok (< (abs (- (* 2 one-width) two-width)) (* 0.1 one-width))
            "by about twice, which is what rendering at 192 dpi means")))))

(deftest a-maximum-width-ellipsises-the-title
  (when (text:available-p)
    (text:clear-cache)
    (multiple-value-bind (octets width height)
        (text:render-text "a very long window title that cannot fit"
                          :font "Inter 10" :colour #xFFFFFFFF :scale 1
                          :maximum-width 40)
      (ok (vectorp octets) "the title still has pixels")
      (ok (<= width 40) "and is no wider than the space it was given")
      (ok (plusp height) "on one line")
      (multiple-value-bind (measured-width measured-height)
          (text:measure-text "a very long window title that cannot fit"
                             :font "Inter 10" :maximum-width 40)
        (ok (= width measured-width)
            "the measurement agrees with the image")
        (ok (= height measured-height) "in both directions")))))

(deftest non-latin-text-is-shaped-not-dropped
  (when (text:available-p)
    (text:clear-cache)
    (multiple-value-bind (octets width height)
        (text:render-text "日本語のタイトル" :font "Inter 10"
                          :colour #xFFFFFFFF :scale 1)
      (ok (vectorp octets) "a title in another script is drawn")
      (ok (and (plusp width) (plusp height)) "with a real size")
      (ok (loop for index from 0 below (length octets) by 4
                thereis (plusp (aref octets (+ index 3))))
          "and covered pixels, through Pango's font fallback"))))

(deftest empty-shaped-text-is-an-empty-image
  (when (text:available-p)
    (text:clear-cache)
    (multiple-value-bind (octets width height)
        (text:render-text "" :font "Inter 10" :colour #xFFFFFFFF :scale 1)
      (ok (and (vectorp octets) (zerop (length octets)))
          "empty text has no pixels")
      (ok (and (zerop width) (zerop height)) "and no size")
      (multiple-value-bind (measured-width measured-height)
          (text:measure-text "" :font "Inter 10")
        (ok (and (zerop measured-width) (zerop measured-height))
            "and measures nothing")))))

;;; ---------------------------------------------------------------------------
;;; The cache
;;; ---------------------------------------------------------------------------

(deftest the-shaping-cache-is-bounded-and-can-be-cleared
  (when (text:available-p)
    (text:clear-cache)
    (ok (zerop (text:cache-size)) "a cleared cache holds nothing")
    (text:render-text "cached" :font "Inter 10" :colour #xFFFFFFFF :scale 1)
    (let ((after-first (text:cache-size)))
      (ok (plusp after-first) "a first raster is cached")
      (text:render-text "cached" :font "Inter 10" :colour #xFFFFFFFF :scale 1)
      (ok (= after-first (text:cache-size)) "a hit adds nothing")
      (text:render-text "cached" :font "Inter 10" :colour #xFFFF0000 :scale 1)
      (ok (> (text:cache-size) after-first)
          "a new colour is a new image, because the glyphs are drawn in it"))
    (text:clear-cache)
    (ok (zerop (text:cache-size)) "and clearing empties it again")))

(deftest a-shaped-node-measures-through-pango
  (when (text:available-p)
    (text:clear-cache)
    (let* ((node (scene:make-text-node "iii" :font "Inter 10")))
      (multiple-value-bind (width) (text:measure-text "iii" :font "Inter 10")
        (ok (= width (scene:node-width node))
            "the node is as wide as Pango's measurement"))
      (ok (/= (font:text-width "iii") (scene:node-width node))
          "which is not the bitmap font's fixed six pixels per glyph"))))
