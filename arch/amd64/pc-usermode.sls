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

;;; Usermode process support

(library (loko arch amd64 pc-usermode)
  (export
    $make-ustate
    make-usermode-page-table
    page-table-map!)
  (import
    (rnrs)
    (loko system unsafe)
    (only (loko system $host) dma-allocate dma-free)
    (only (loko system $primitives) $linker-address)
    (loko arch amd64 pc-ustate)
    (prefix (loko arch amd64 pc-segments) pc-segments:)
    (loko arch amd64 registers))

(define (make-usermode-page-table)
  (let ((&pt (dma-allocate 4096 (fxnot 4095)))
        (&pml4 ($linker-address 'pml4)))
    ;; Copy the entry for the last part of the address space. This is
    ;; used for supervisor mode (supervisor-addr).
    (let ((dw0 (get-mem-u32 (fx+ &pml4 (- 4096 8))))
          (dw1 (get-mem-u32 (fx+ &pml4 (- 4096 4)))))
      (put-mem-u32 (fx+ &pt (- 4096 8)) dw0)
      (put-mem-u32 (fx+ &pt (- 4096 4)) dw1))
    &pt))

;; FIXME: There is essentially another copy of this procedure in pc-init.

;; Create a virtual memory mapping from vaddr to paddr.
(define (page-table-map! pt vaddr paddr rwx get-4K-zero-page)
  ;; XXX: the {put,get}-mem-s61 procedures can't be used fully
  ;; correctly because the NX flag is bit 63.
  (define (get-mem-u64 a)
    (bitwise-ior (get-mem-u32 a)
                 (bitwise-arithmetic-shift-left (get-mem-u32 (fx+ a 4)) 32)))
  (define (put-mem-u64 a v)
    (put-mem-u32 a (bitwise-and v #xffffffff))
    (put-mem-u32 (fx+ a 4) (bitwise-arithmetic-shift-right v 32)))

  (define (get-pml4t)
    (fxand pt (fxnot (- (expt 2 12) 2))))

  ;; Flags available in all levels of the page table hierarchy
  (define page-P   0)                 ;present
  (define page-R/W 1)                 ;read/write
  (define page-U/S 2)                 ;user/supervisor
  (define page-PWT 4)                 ;page-level writethrough(*)
  (define page-PCD 4)                 ;page-level cache disable(*)
  (define page-A   5)                 ;accessed
  (define page-NX  63)                ;no-execute
  ;; Flags available only in the lowest level of the page table
  (define page-D       6)             ;dirty
  (define pte-PAT      7)             ;page-attribute table(*)
  (define pte-G        8)             ;global
  (define pde/pdpe-PAT 12)            ;page-attribute table(*)
  ;; Flags available only at the PDE level, and the PDPE level if
  ;; support for 1GB pages is available.
  (define page-PS 7)       ;page size
  ;; Bit field offsets in virtual addresses
  (define PHYSICAL-SIGN 52)           ;XXX:
  (define VIRTUAL-SIGN 48)            ;XXX:
  (define VIRTUAL-PML4 39)
  (define VIRTUAL-PDP 30)
  (define VIRTUAL-PD 21)
  (define VIRTUAL-PT 12)
  ;; Helpers.
  (define (entry-present? x) (bitwise-bit-set? x page-P))
  (define (entry-r/w? x) (bitwise-bit-set? x page-R/W))
  (define (entry-u/s? x) (bitwise-bit-set? x page-U/S))
  (define (entry-nx? x) (bitwise-bit-set? x page-NX))
  (define (pml4e-address x)
    (bitwise-and x (bitwise-and (fxnot (- (expt 2 12) 1))
                                (- (expt 2 52) 1))))
  (define (pdpe-1G? x) (bitwise-bit-set? x page-PS))
  (define (pdpe-1G-address x)
    (bitwise-and x (bitwise-and (fxnot (- (expt 2 30) 1))
                                (- (expt 2 52) 1))))
  (define pdpe-address pml4e-address)
  (define pde-2M? pdpe-1G?)
  (define pde-4K-address pml4e-address)
  (define (pde-2M-address x)
    (bitwise-and x (bitwise-and (fxnot (- (expt 2 20) 1))
                                (- (expt 2 52) 1))))
  (define (pde-2M-pat x)
    (fxior (if (bitwise-bit-set? x pde/pdpe-PAT) #b100 0)
           (if (bitwise-bit-set? x page-PCD) #b10 0)
           (if (bitwise-bit-set? x page-PWT) #b1 0)))
  (define pte-address pml4e-address)
  (define (pte-pat x)
    (fxior (if (bitwise-bit-set? x pte-PAT) #b100 0)
           (if (bitwise-bit-set? x page-PCD) #b10 0)
           (if (bitwise-bit-set? x page-PWT) #b1 0)))
  (define (pflags e . fs)
    (let lp ((fs fs))
      (if (null? fs)
          '()
          (let ((bit (car fs)) (name (cadr fs)) (fs (cddr fs)))
            (if (bitwise-bit-set? e bit)
                (cons name (lp fs))
                (lp fs))))))
  (define (pte-flags e)
    (cons (list 'PAT (pte-pat e))
          (pflags e page-P 'P page-R/W 'R/W page-U/S 'U/S page-A 'A
                  page-D 'D pte-G 'G page-NX 'NX)))
  (define (pde-2M-flags e)
    (cons (list 'PAT (pde-2M-pat e))
          (pflags e page-P 'P page-R/W 'R/W page-U/S 'U/S page-A 'A
                  page-D 'D pte-G 'G page-NX 'NX)))
  (define (pde-4K-flags e)
    (pflags e page-P 'P page-R/W 'R/W page-U/S 'U/S page-A 'A
            page-NX 'NX))
  (define pdpe-flags pde-4K-flags)
  (define pml4e-flags pde-4K-flags)
  (define (vaddr-pml4 addr)
    (fxand (bitwise-arithmetic-shift-right addr VIRTUAL-PML4)
           (- (expt 2 (- 64 VIRTUAL-SIGN)) 1)))
  (define (vaddr-pdp addr)
    (fxbit-field addr VIRTUAL-PDP VIRTUAL-PML4))
  (define (vaddr-pd addr)
    (fxbit-field addr VIRTUAL-PD VIRTUAL-PDP))
  (define (vaddr-pt addr)
    (fxbit-field addr VIRTUAL-PT VIRTUAL-PD))
  (define (table-for-each proc table-base)
    ;; Run proc on each of the entries in a descriptor table.
    (do ((i 0 (fx+ i 8)))
        ((fx=? i 4096))
      (let ((e (get-mem-u64 (fx+ table-base i))))
        (when (entry-present? e)
          (proc e (fxarithmetic-shift-right i 3))))))
  (define (print-full-table)
    (print "Full page table follows.")
    (print "PML4: #x" (fmt-addr pt))
    (print "Page-Map Level-4 Table:")
    (table-for-each
     (lambda (pml4e i)
       ;; TODO: sign-extension
       (print-pml4e pml4e (fxarithmetic-shift-left i VIRTUAL-PML4)))
     (get-pml4t)))
  (define (print-pml4e e base)
    (print " PML4E table base #x" (fmt-addr base) " entry at #x"
           (fmt-addr (pml4e-address e)) #\tab (pml4e-flags e))
    (table-for-each
     (lambda (pdpe i)
       (print-pdpe pdpe (fxior base (fxarithmetic-shift-left i VIRTUAL-PDP))))
     (pml4e-address e)))
  (define (print-pdpe e base)
    (cond ((pdpe-1G? e)
           (print "  PDPE 1G page #x" (fmt-addr base) " => #x"
                  (fmt-addr (pdpe-1G-address e))))
          (else
           (print "  PDPE table base #x" (fmt-addr base)
                  " entry at #x" (fmt-addr (pdpe-address e))
                  #\tab (pdpe-flags e))
           (table-for-each
            (lambda (pde i)
              (print-pde pde (fxior base (fxarithmetic-shift-left i VIRTUAL-PD))))
            (pdpe-address e))
           (newline))))
  (define (print-pde e base)
    (cond ((pde-2M? e)
           (display #\.)
           #;(print "   PDE 2M page #x" (fmt-addr base) " => #x"
                    (fmt-addr (pde-2M-address e)) #\tab (pde-2M-flags e)))
          (else
           (print "   PDE 4K table base #x" (fmt-addr base) " entry at #x"
                  (fmt-addr (pde-4K-address e)) #\tab (pde-4K-flags e))
           (table-for-each
            (lambda (pte i)
              (print-pte pte (fxior base (fxarithmetic-shift-left i VIRTUAL-PT))))
            (pde-4K-address e))
           (newline))))
  (define (fmt-addr x) (and x (number->string x 16)))
  (define (print-pte e base)
    (print "    PTE page #x" (fmt-addr base) " => #x"
           (fmt-addr (pte-address e)) #\tab (pte-flags e)))

  ;; (define (print . x) (for-each display x) (newline))
  (define-syntax print
    (lambda (x)
      (syntax-case x ()
        [(_ . x) #'(values)])))
  (define (page-align-down x) (fxand x -4096))
  (define (page-align-up x) (fxand (fx+ x 4095) -4096))

  (define attributes (fxior (expt 2 page-P)
                            (expt 2 page-R/W)
                            (expt 2 page-U/S)))
  (assert (fx=? vaddr (page-align-down vaddr)))
  (assert (fx=? paddr (page-align-down paddr)))

  (let ((pml4 (vaddr-pml4 vaddr))
        (rest (bitwise-and vaddr (- (expt 2 VIRTUAL-SIGN) 1))))
    (let ((pdp (vaddr-pdp rest)) (pd (vaddr-pd rest)) (pt (vaddr-pt rest)))
      ;; Populate the table.
      (print "Populate: " (list pml4 pdp pd pt))
      (let ((&pml4e (fx+ (get-pml4t)
                         (fx* pml4 8))))
        ;; Add a PML4E
        (when (not (entry-present? (get-mem-u32 &pml4e)))
          (print "Adding a page to PML4T")
          (put-mem-u64 &pml4e (bitwise-ior (get-4K-zero-page) attributes)))
        (let ((&pdpe (fx+ (pml4e-address (get-mem-u64 &pml4e))
                          (fx* pdp 8))))
          ;; Add a PDPE
          (when (not (entry-present? (get-mem-u32 &pdpe)))
            (print "Adding a page to PDPT")
            (put-mem-u64 &pdpe (bitwise-ior (get-4K-zero-page) attributes)))
          (let ((pdpe (get-mem-u64 &pdpe)))
            (unless (pdpe-1G? pdpe)
              (let ((&pde (fx+ (pdpe-address pdpe)
                               (fx* pd 8))))
                ;; Add a PDE
                (when (not (entry-present? (get-mem-u32 &pde)))
                  (print "Adding a page to PDT")
                  (put-mem-u64 &pde (bitwise-ior (get-4K-zero-page)
                                                 attributes)))
                (let ((pde (get-mem-u64 &pde)))
                  (unless (pde-2M? pde)
                    (let ((&pte (fx+ (pde-4K-address pde)
                                     (fx* pt 8))))
                      ;; Add a PTE
                      (when (not (entry-present? (get-mem-u32 &pte)))
                        (print "Adding a PTE")
                        (put-mem-u64 &pte (bitwise-ior paddr attributes)))))))))))))
  #;
  (print-full-table))

(define ($make-ustate pt entry rsp)
  (let ((&ustate (dma-allocate USTATE-SIZE USTATE-ALIGN))
        (cs pc-segments:code-PL3)
        (ss pc-segments:data-PL3)
        (rflags (bitwise-ior (RFLAGS AC IF)))
        (rax 0)
        (rbx 0)
        (rcx 0)
        (rdx 0)
        (rsi 0)
        (rdi 0)
        (rbp 0)
        (r8 0)
        (r9 0)
        (r10 0)
        (r11 0)
        (r12 0)
        (r13 0)
        (r14 0)
        (r15 0))
    (put-mem-s61 (fx+ &ustate USTATE:CR3) pt)

    ;; Initialize the FXSAVE area
    (put-mem-u32 (fx+ &ustate (fx+ USTATE:FXSAVE #x18))
                 (MXCSR PM UM OM ZM DM IM))

    ;; Create a stack for syscall-usermode-run
    (let* ((sp (fx+ &ustate USTATE:IRET-SP))
           (sp (fx- sp 8)) (_ (put-mem-s61 sp ss))
           (sp (fx- sp 8)) (_ (put-mem-s61 sp rsp))
           (sp (fx- sp 8)) (_ (put-mem-s61 sp rflags))
           (sp (fx- sp 8)) (_ (put-mem-s61 sp cs))
           (sp (fx- sp 8)) (_ (put-mem-s61 sp entry))

           (sp (fx- sp 8)) (_ (put-mem-s61 sp rax))
           (sp (fx- sp 8)) (_ (put-mem-s61 sp rbx))
           (sp (fx- sp 8)) (_ (put-mem-s61 sp rcx))
           (sp (fx- sp 8)) (_ (put-mem-s61 sp rdx))
           (sp (fx- sp 8)) (_ (put-mem-s61 sp rsi))
           (sp (fx- sp 8)) (_ (put-mem-s61 sp rdi))
           (sp (fx- sp 8)) (_ (put-mem-s61 sp rbp))
           (sp (fx- sp 8)) (_ (put-mem-s61 sp r8))
           (sp (fx- sp 8)) (_ (put-mem-s61 sp r9))
           (sp (fx- sp 8)) (_ (put-mem-s61 sp r10))
           (sp (fx- sp 8)) (_ (put-mem-s61 sp r11))
           (sp (fx- sp 8)) (_ (put-mem-s61 sp r12))
           (sp (fx- sp 8)) (_ (put-mem-s61 sp r13))
           (sp (fx- sp 8)) (_ (put-mem-s61 sp r14))
           (sp (fx- sp 8)) (_ (put-mem-s61 sp r15))
           )
      (put-mem-s61 (fx+ &ustate USTATE:RSP) sp)
      &ustate))))
