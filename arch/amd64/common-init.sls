;; -*- mode: scheme; coding: utf-8 -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; This file is a part of Loko Scheme, an R6RS Scheme system
;; Copyright © 2021 Göran Weinholt

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.
#!r6rs

;;; Initialization helpers common to several amd64 targets

(library (loko arch amd64 common-init)
  (export
    amd64-init-memory-map)
  (import
    (rnrs (6))
    (loko runtime mmap)
    (loko arch amd64 memory)
    (loko system $primitives))

;; Add all memory addresses that are part of the initial process
;; image.
(define (amd64-init-memory-map memory-map)
  ;; .text
  (mmap-mark! memory-map ($linker-address 'image-address-zero)
              (- ($linker-address 'text-end) ($linker-address 'image-address-zero))
              (fxior prot-read prot-exec)
              'text #f)
  ;; .data
  (mmap-mark! memory-map ($linker-address 'data)
              (- ($linker-address 'data-end) ($linker-address 'data))
              (fxior prot-read)
              'data #f)
  ;; .bss
  (mmap-mark! memory-map ($linker-address 'bss)
              (- ($linker-address 'bss-end) ($linker-address 'bss))
              (fxior prot-read prot-write)
              'bss #f)
  ;; stack 0
  (mmap-mark! memory-map (+ STACK-0-START PAGE-SIZE) (- STACK-0-SIZE PAGE-SIZE)
              (fxior prot-read prot-write)
              'stack-0 #f)
  ;; heap 0
  (mmap-mark! memory-map HEAP-0-START HEAP-0-SIZE
              (fxior prot-read prot-write)
              'heap-0 #f)))
