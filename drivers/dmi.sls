;; -*- mode: scheme; coding: utf-8 -*-
;; SPDX-License-Identifier: EUPL-1.2+
;; Copyright © 2025 Vadym Kochan
#!r6rs

(library (loko drivers dmi)
  (export
    dmi-scan
    dmi-get

    dmi-version-major
    dmi-version-minor
    dmi-name

    DMI-Chassis-Type
    DMI-Chassis-Type-Name)

  (import
    (rnrs (6))
    (loko system unsafe))

(define DMI-Chassis-Type      (DMI-Id 3 #x05))
(define DMI-Chassis-Type-Name (DMI-Id/Ext 3 #x05 1))

(define ascii-encoder (make-transcoder (latin-1-codec)))

(define info #f)

(define (DMI-Id tbl key) (fxior (fxarithmetic-shift-left key 8)
                                tbl))
(define (DMI-Id/Ext tbl key ext) (fxior (fxarithmetic-shift-left ext 16)
                                        (fxarithmetic-shift-left key 8)
                                        tbl))

(define (hash-dmi-key id)
  (fxand #xffff (fxarithmetic-shift-right id 8)))

(define (hash-dmi-tbl&key id)
  (values (fxand #xff id)
          (fxand #xffff (fxarithmetic-shift-right id 8))))

(define (dmi-get id)
  (let-values (((tbl key) (hash-dmi-tbl&key id)))
    (and info
         (let ((tbl (hashtable-ref (dmi-info-tables info) tbl #f)))
           (and tbl
                (hashtable-ref tbl key #f))))))

(define (name-match? name bv)
  (let* ((name-bv (string->bytevector name ascii-encoder)))
    (let loop ((i 0))
      (if (fx<? i (bytevector-length name-bv))
          (if (eqv? (bytevector-u8-ref bv i) (bytevector-u8-ref name-bv i))
              (loop (fx+ i 1))
            #f)
        #t))))

(define (get-word inp)
  (bytevector-u16-ref (get-bytevector-n inp 2) 0 (endianness little)))

(define (get-dword inp)
  (bytevector-u32-ref (get-bytevector-n inp 4) 0 (endianness little)))

(define (get-qword inp)
  (bytevector-u64-ref (get-bytevector-n inp 8) 0 (endianness little)))

(define-record-type dmi-info
  (fields name version-major version-minor tables))

(define (dmi-version-major)
  (and info (dmi-info-version-major info)))

(define (dmi-version-minor)
  (and info (dmi-info-version-minor info)))

(define (dmi-name)
  (and info (dmi-info-name info)))

(define (checksum-valid? bv)
  (do ((i 0 (fx+ i 1))
       (sum 0))
      ((fx=? i (bytevector-length bv))
       (fx=? sum 0))
    (set! sum (fxand #xff (fx+ sum (bytevector-u8-ref bv i))))))

;; returns (type, len)
(define (read-header inp)
  (let ((hdr (get-bytevector-n inp 2)))
    (set-port-position! inp (fx- (port-position inp) 2))
    (cond ((eof-object? hdr)
           (values #f #f))
          (else
           (let ((type (bytevector-u8-ref hdr 0))
                 (len (bytevector-u8-ref hdr 1)))
             (values type len))))))

(define (skip-strings inp)
  (let loop ((c (get-u8 inp)))
    (when (not (eof-object? c))
      (cond ((and (eqv? c 0) (eqv? (lookahead-u8 inp) 0))
             (get-u8 inp))
            ((eof-object? (lookahead-u8 inp)))
            (else (loop (get-u8 inp)))))))

(define (skip-data&strings inp len)
  (set-port-position! inp (+ (port-position inp) len))
  (skip-strings inp))

(define (chassis-type->name type)
  (case type
    ((#x1) 'Other)
    ((#x3) 'Desktop)
    ((#x4) 'Low-Profile-Desktop)
    ((#x5) 'Pizza-Box)
    ((#x6) 'Mini-Tower)
    ((#x7) 'Tower)
    ((#x8) 'Portable)
    ((#x9) 'Laptop)
    ((#xA) 'Notebook)
    ((#xB) 'Hand-Held)
    ((#xC) 'Docking-Station)
    ((#xE) 'Sub-Notebook)
    ((#x1E) 'Tablet)
    ((#x1F) 'Convertible)
    ((#x20) 'Detachable)
    ((#x21) 'IoT-Gateway)
    ((#x22) 'Embedded-PC)
    ((#x23) 'Mini-PC)
    ((#x24) 'Stick-PC)
    (else 'Unknown)))

(define (decode-chassis-table inp len)
  (let ((data (get-bytevector-n inp len))
        (ht (make-eq-hashtable)))
    (let ((type (fxand #b1111111 (bytevector-u8-ref data #x05))))
      (hashtable-set! ht (hash-dmi-key DMI-Chassis-Type) type)
      (hashtable-set! ht (hash-dmi-key DMI-Chassis-Type-Name) (chassis-type->name type)))
    (skip-strings inp)
    ht))

(define (decode-table inp ht type len)
  (case type
    ;; Chassis
    ((3)
     (hashtable-set! ht type (decode-chassis-table inp len)))
    (else
     (skip-data&strings inp len))))

(define (make-smbios3-decoder eps)
  (when (not (checksum-valid? eps))
    (assertion-violation 'smbios3-decoder "Invalid checksum"))

  (let ((maj (bytevector-u8-ref eps #x07))
        (min (bytevector-u8-ref eps #x08)))
    (lambda (inp)
      (let loop ((ht (make-eq-hashtable)))
        (let-values (((type len) (read-header inp)))
          ;; also check if we did not meet End-of-Table
          (if (and type (not (eqv? type 127)))
              (begin
                (decode-table inp ht type len)
                (loop ht))
            (set! info (make-dmi-info "SMBIOS3" maj min ht))))))))

(define (make-smbios-decoder eps)
  (when (not (checksum-valid? eps))
    (assertion-violation 'smbios-decoder "Invalid checksum"))

  (let ((maj (bytevector-u8-ref eps #x06))
        (min (bytevector-u8-ref eps #x07))
        (num (bytevector-u16-ref eps #x1C (endianness little))))
    (lambda (inp)
      (let loop ((i 0) (ht (make-eq-hashtable)))
        (let-values (((type len) (read-header inp)))
          (if (and (fx<? i num) type)
              (begin
                (decode-table inp ht type len)
                (loop (fx+ i 1) ht))
            (set! info (make-dmi-info "SMBIOS" maj min ht))))))))

;; returns 'Structure Table Adress' (addr size decoder) or (#f #f #f)
(define (dmi-scan inp)
  (let loop ((bv (get-bytevector-n inp 5)))
    (if (not (eof-object? bv))
        (cond
          ((name-match? "_SM3_" bv)
           ;; skip checksum field
           (set-port-position! inp (fx+ (port-position inp) 1))
           (let ((eps-size (get-u8 inp)))
             (set-port-position! inp (fx- (port-position inp) 7))
             (let* ((eps (get-bytevector-n inp eps-size))
                    (size (bytevector-u16-ref eps #x0C (endianness little)))
                    (addr (bytevector-u64-ref eps #x10 (endianness little))))
               (values addr size (make-smbios3-decoder eps)))))

          ((name-match? "_SM_" bv)
           ;; checksum field already skipped by reading 5 bytes in the (loop)
           (let ((eps-size (get-u8 inp)))
             (set-port-position! inp (fx- (port-position inp) 6))
             (let* ((eps (get-bytevector-n inp eps-size))
                    (size (bytevector-u16-ref eps #x16 (endianness little)))
                    (addr (bytevector-u32-ref eps #x18 (endianness little))))
               (values addr size (make-smbios-decoder eps)))))
          (else
            ;; SMBIOS/DMI entry point is 16-byte aligned
            (set-port-position! inp (fx+ (port-position inp) (fx- 16 5)))
            (loop (get-bytevector-n inp 5))))
      (values #f #f #f))))

)
