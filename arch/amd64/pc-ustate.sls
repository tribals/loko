;; -*- mode: scheme; coding: utf-8 -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Loko Scheme - an R6RS Scheme compiler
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

;;; Usermode process state

(library (loko arch amd64 pc-ustate)
  (export
    USTATE-SIZE
    USTATE-ALIGN
    USTATE:CR3
    USTATE:FSBASE
    USTATE:GSBASE
    USTATE:RSP
    USTATE:RBP
    USTATE:RAX
    USTATE:RDI
    USTATE:RSI
    USTATE:IRET-SP
    USTATE:FXSAVE
    )
  (import
    (rnrs (6)))

(define-syntax define-const
  (syntax-rules ()
    ((_ name v)
     (define-syntax name (identifier-syntax v)))))

(define-const USTATE-SIZE   4096)
(define-const USTATE-ALIGN  (fxnot (fx- 16 1)))
(define-const USTATE:CR3    (* 8 0))
(define-const USTATE:FSBASE (* 8 1))
(define-const USTATE:GSBASE (* 8 2))
(define-const USTATE:RSP    (* 8 3))
(define-const USTATE:RBP    (* 8 4))
(define-const USTATE:RAX    (* 8 5))
(define-const USTATE:RDI    (* 8 6))
(define-const USTATE:RSI    (* 8 7))

;; FIXME: just define all of them instead of doing the stack thing
;; rax
;; rbx
;; rcx
;; rdx
;; rsi
;; rdi
;; rsp
;; rbp
;; r8
;; r9
;; r10
;; r11
;; r12
;; r13
;; r14
;; r15

(define-const USTATE:IRET-SP (* 8 128)) ;top of stack for iretq data (5 quads)
(define-const USTATE:FXSAVE (* 8 128))  ;512-byte area, 16 byte alignment

)
