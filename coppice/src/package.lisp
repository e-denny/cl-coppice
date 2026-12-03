;;;; SPDX-FileCopyrightText: 2026 Edgar Denny
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;;;; The package of the compositor itself, `coppice`.
;;;;
;;;; This file defines that package and its export list.  The export list is the
;;;; compositor's control surface: a REPL attached to the running image calls the
;;;; exported functions directly, so control travels as Lisp forms and needs no IPC
;;;; message layer, command registry or wire protocol (docs/config-and-control.md).
;;;;
;;;; The exports are ordinary functions with lambda lists and docstrings rather than
;;;; a command table.  That shape is what lets a caller find and inspect the surface
;;;; with LIST-EXTERNAL-SYMBOLS, DESCRIBE and APROPOS instead of reading a protocol
;;;; specification.
;;;;
;;;; Keep the exports narrow.  Each one is a promise that its calling convention
;;;; stays stable, and this package is the whole public boundary of the compositor.

(in-package #:cl-user)

(defpackage #:coppice
  (:use #:cl)
  (:documentation
   "The compositor's own package and its public interface.

The symbols exported from this package are the compositor's control surface.  A REPL
attached to the running image calls them directly, so there is no IPC message layer:
the running image is already addressable from outside, and a Lisp form is the message
(docs/config-and-control.md).

The exports live here rather than in a separate interface package so that the boundary
is one list in one file.  Each export commits the maintainer to keeping that symbol's
calling convention stable."))
