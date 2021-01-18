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

;;; ELF binary format loader

(library (loko runtime binfmt-elf)
  (export
    binfmt-elf-load)
  (import
    (rnrs (6))
    (machine-code format elf)
    (loko config)
    (loko system logging)
    (loko system unsafe)
    (only (loko system $host) dma-allocate dma-free
          $make-ustate
          make-usermode-page-table
          page-table-map!))

(define (log/x severity x*)
  (send-log severity
            (call-with-string-output-port
              (lambda (p)
                (for-each (lambda (x) (display x p)) x*)))))

(define (log/debug . x*) (log/x DEBUG x*))
(define (hex x) (number->string x 16))

;; Load an ELF executable into a new usermode process state.
(define (binfmt-elf-load filename)
  ;; TODO: Using only 2M pages would be better.
  ;; TODO: Respect the alignment requirement on segments.
  (define (get-4K-zero-page)
    (dma-allocate 4096 (fxnot 4095)))
  (define page-size 4096)
  (call-with-port (open-file-input-port filename)
    (lambda (p)
      (unless (is-elf-image? p)
        (assertion-violation 'binfmt-elf-load
                             "Wrong file format" filename))
      (let ((elf (open-elf-image p)))
        (unless (fx=? (elf-image-type elf) ET-EXEC)
          (assertion-violation 'binfmt-elf
                               "Expected an executable ELF image" filename))
        (unless (fx=? (elf-image-machine elf)
                      (case (config-target-cpu)
                        ((amd64) EM-X86-64)
                        (else -1)))
          (assertion-violation 'binfmt-elf-load
                               "Wrong architecture" filename))
        (let ((pt (make-usermode-page-table)))
          (for-each
           (lambda (seg)
             (cond
               ((eqv? (elf-segment-type seg) PT-LOAD)
                (log/debug seg)
                (log/debug "VADDR: " (hex (elf-segment-vaddr seg))
                           " PADDR: " (hex (elf-segment-paddr seg))
                           " Offset: " (hex (elf-segment-offset seg))
                           " Filesz: " (hex (elf-segment-filesz seg))
                           " Memsz: " (hex (elf-segment-memsz seg))
                           " Align: " (hex (elf-segment-align seg)))
                (let* ((vstart (fxand (elf-segment-vaddr seg) (fxnot (fx- page-size 1))))
                       (vend (fxand (fx+ (fx+ (elf-segment-vaddr seg)
                                              (elf-segment-memsz seg))
                                         (fx- page-size 1))
                                    (fxnot (fx- page-size 1))))
                       (page-offset (fx- (elf-segment-vaddr seg) vstart))
                       (rwx (fxand (elf-segment-flags seg) (fxior PF-R PF-W PF-X))))
                  (log/debug "vstart: " (hex vstart) " vend: " (hex vend))
                  (set-port-position! p (fx- (elf-segment-offset seg)
                                             page-offset))
                  (do ((temp (make-bytevector page-size))
                       (vaddr vstart (fx+ vaddr page-size))
                       (remaining (fx+ page-offset (elf-segment-filesz seg))
                                  (fx- remaining page-size)))
                      ((fx=? vaddr vend))
                    (let ((&paddr (dma-allocate page-size (fxnot (fx- page-size 1)))))
                      (page-table-map! pt vaddr &paddr rwx get-4K-zero-page)
                      (when (fx>? remaining 0)
                        (let ((n (get-bytevector-n! p temp 0 (fxmin remaining page-size))))
                          (log/debug "Copy " n " bytes to #x" (hex &paddr)
                                     " vaddr #x" (hex vaddr))
                          (unless (eof-object? n)
                            (do ((i 0 (fx+ i 1)))
                                ((fx=? i n))
                              (put-mem-u8 (fx+ &paddr i) (bytevector-u8-ref temp i))))))))))))
           (elf-image-segments elf))
          (let* ((stack-phys (get-4K-zero-page))
                 (stack-virt #x7ffffffff000)
                 (sp (+ #x7ffffffff000 4096)))
            ;; FIXME: place argv etc on this stack
            (page-table-map! pt stack-virt stack-phys (fxior PF-R PF-W) get-4K-zero-page)
            ;; Initial program counter
            (let ((entry (elf-image-entry elf)))
              (log/debug "ELF entry: " (hex entry)  " stack: " (hex sp))
              (values pt ($make-ustate pt entry sp))))))))))
