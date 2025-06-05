;; -*- mode: scheme; coding: utf-8 -*-
;; SPDX-License-Identifier: EUPL-1.2+
;; This file is a part of Loko Scheme, an R6RS Scheme system
;; Copyright © 2025 Vadym Kochan
#!r6rs

;; Some abstraction for the font management

(library (loko valand font)
  (export
    vl_font?
    vl_font-name
    vl_font-width
    vl_font-height
    vl_font-draw

    current-font
    current-font-width
    current-font-height

    font-fixed-medium-6x13
    font-fixed-medium-8x13)
  (import
    (rnrs (6))
    (srfi :39 parameters)
    (rename (loko font font-6x13) (font loko:font-6x13))
    (rename (loko font font-8x13) (font loko:font-8x13)))

(define font-fixed-medium-6x13
  (make-vl_font "-Misc-Fixed-Medium-R-SemiCondensed--13-120-75-75-C-60-ISO10646-1" 6 13 loko:font-6x13))

(define font-fixed-medium-8x13
  (make-vl_font "-Misc-Fixed-Medium-R-Normal--13-120-75-75-C-80-ISO10646-1" 8 13 loko:font-8x13))

(define current-font (make-parameter font-fixed-medium-6x13))

(define (current-font-width)
  (vl_font-width (current-font)))

(define (current-font-height)
  (vl_font-height (current-font)))

(define-record-type vl_font
  (fields name width height bitmap))

;; TODO: in the future the draw logic should depend on different font types (true-type, monospace)
(define (vl_font-draw font ch)
  (let* ((i (char->integer ch))
         (page-num (fxarithmetic-shift-right i 8)))
    (and (fx<? page-num (vector-length (vl_font-bitmap font)))
         (let* ((page (vector-ref (vl_font-bitmap font) page-num))
                (bitmap (and (vector? page) (vector-ref page (fxand i #xff)))))
           (and (bytevector? bitmap) bitmap)))))

)
