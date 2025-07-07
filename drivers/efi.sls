;; -*- mode: scheme; coding: utf-8 -*-
;; SPDX-License-Identifier: EUPL-1.2+
;; Copyright © 2025 Vadym Kochan
#!r6rs

(library (loko drivers efi)
  (export
    efi-present?
    efi-config-table
    efi-parse-tables

    EFI-GUID

    EFI-CONFIG-TABLE-SMBIOS
    EFI-CONFIG-TABLE-SMBIOS3)
  (import
    (rnrs (6))
    (loko system unsafe))

(define (get-mem-u64 a)
  ;; Read a u64 from memory
  (bitwise-ior (get-mem-u32 a)
               (bitwise-arithmetic-shift-left (get-mem-u32 (fx+ a 4)) 32)))

(define (get-mem-bytevector addr size)
  (let ((bv (make-bytevector size)))
    (do ((i 0 (fx+ i 1))) ((fx=? i size))
      (bytevector-u8-set! bv i (get-mem-u8 (fx+ addr i))))
    bv))

(define info #f)

(define-record-type efi-info
  (fields config-tables))

(define (EFI-GUID lst)
  (let ((guid (make-bytevector 16)))
    (bytevector-u32-set! guid 0 (list-ref lst 0) (endianness little))
    (bytevector-u16-set! guid 4 (list-ref lst 1) (endianness little))
    (bytevector-u16-set! guid 6 (list-ref lst 2) (endianness little))
    (bytevector-copy! (u8-list->bytevector (list-ref lst 3)) 0 guid 8 8)
    guid))

(define EFI-CONFIG-TABLE-SMBIOS (EFI-GUID '(#xeb9d2d31 #x2d88 #x11d3
                                           (#x9a #x16 #x00 #x90 #x27 #x3f #xc1 #x4d))))
(define EFI-CONFIG-TABLE-SMBIOS3 (EFI-GUID '(#xf2fd1544 #x9794 #x4a2c
                                            (#x99 #x2e #xe5 #xbb #xcf #x20 #xe3 #x94))))

(define (efi-config-table tbl-id)
  (and info
       (hashtable-ref (efi-info-config-tables info) tbl-id #f)))

(define (efi-present?)
  (efi-info? info))

(define EFI-SYSTEM-TABLE-SIGNATURE #x5453595320494249)

(define (efi-parse-tables addr size)
  (assert (eqv? EFI-SYSTEM-TABLE-SIGNATURE (get-mem-u64 addr)))
  (let ((conf-tbl-num (get-mem-u64 (fx+ addr 104)))
        (ht (make-hashtable equal-hash equal?))
        (tbls (get-mem-u64 (+ addr 104 8))))
    (do ((tbl tbls (+ tbl 16 8))
         (i 0 (fx+ i 1)))
        ((fx=? i conf-tbl-num))
      (let ((guid (get-mem-bytevector tbl 16))
            (addr (get-mem-u64 (fx+ tbl 16))))
        (hashtable-set! ht guid addr)))
    (set! info (make-efi-info ht))))

)
