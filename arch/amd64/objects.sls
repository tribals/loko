;; -*- mode: scheme; coding: utf-8 -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Loko Scheme - an R6RS Scheme compiler
;; Copyright © 2019, 2020, 2021 Göran Weinholt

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

;;; amd64 object serialization, tagging, data layout, etc.

;; There's a lot going on with the constants. See tools/typetags.py
;; for a proof of the assumed properties.

(library (loko arch amd64 objects)
  (export
    car-offset cdr-offset
    string-bytes-offset
    tag mask shift btag box-header-type-eq-mask box-header
    immediate
    encode-object
    amd64-fixnum-width
    amd64-least-fixnum
    amd64-greatest-fixnum)
  (import
    (rnrs (6))
    (only (loko runtime utils) map-in-order string-hash* string-index)
    (only (loko compiler recordize) const?
          const-value const-ref set-const-ref!

          artd? artd-name artd-parent artd-uid artd-sealed? artd-opaque? artd-fields
          arcd? arcd-rtd arcd-parent-rcd arcd-protocol)
    (only (loko compiler compat) gensym? gensym->unique-string gensym-prefix))

(define-syntax define-const
  (syntax-rules ()
    ((_ (name) . body)
     (define-syntax name
       (identifier-syntax (lambda () . body))))))

(define-const (car-offset) 0)

(define-const (cdr-offset) 8)

(define-const (string-bytes-offset)
  ;; The slots are: length, high bytevector, seek mark
  24)

(define rtd:parents-start 7)            ;base offset of any parent rtds
(define rtd:min-parents 4)              ;always store at least four parents

(define number:exact?   #b00000001)
(define number:real?    #b00000010)
(define number:polar?   #b00000100)
(define number:compnum? #b00001000)

(define-const (amd64-fixnum-width)
  (- 64 (shift 'fixnum)))

(define-const (amd64-least-fixnum)
  (- (bitwise-arithmetic-shift-left 1 (- (amd64-fixnum-width) 1))))

(define-const (amd64-greatest-fixnum)
  (- (bitwise-arithmetic-shift-left 1 (- (amd64-fixnum-width) 1)) 1))

;; bignum
(define-const (amd64-int-width) 30)
(define-const (amd64-int^-width)
  ;; must not be larger than (- (fixnum-width) 1)
  (fx+ (fx* (amd64-int-width) 2) 1))
(define-const (amd64-int-mask)
  (define (amd64-int-radix)
    (fxarithmetic-shift-left 1 (amd64-int-width)))
  (fx- (amd64-int-radix) 1))

(define-syntax tag
  (lambda (x)
    (syntax-case x ()
      ((_ (q type))
       (eq? (syntax->datum #'q) 'quote)
       (case (syntax->datum #'type)
         ((fixnum)         #b000)
         ((box)            #b001)
         ((pair)           #b010)
         ((procedure)      #b011)
         ((string)         #b100)
         ((vector)         #b110)
         ((bytevector)     #b101)
         ((immsym)        #b0111)
         ;; Objects with 8-bit tags
         ((char)       #b00011111)
         ((boolean)    #b10001111)
         ((flonum)     #b01001111)
         ((null)
          #'(bitwise-ior #b00101111 (* 0 (expt 2 (shift 'singular)))))
         ((eof-object)
          #'(bitwise-ior #b00101111 (* 1 (expt 2 (shift 'singular)))))
         ((moved-mark)
          #'(bitwise-ior #b00101111 (* 2 (expt 2 (shift 'singular)))))
         ;; 12-bit tags
         ((kill-mark)  #b100000001111)
         ;; 16-bit tags
         ((void)       #b0000000000001111)
         ((seek-mark)
          ;; XXX: This is handled specially because of the high bit. The
          ;; bit is set so that no canonical address (in particular a
          ;; return address) can be mistaken for a seek-mark.
          #'(bitwise-ior #b1000000000001111 (bitwise-arithmetic-shift-left 1 63)))
         ((box-header) #b0100000000001111)
         (else (syntax-violation 'tag "Unknown type for amd64" x)))))))

(define-syntax mask
  (lambda (x)
    (syntax-case x ()
      ((_ (q type))
       (eq? (syntax->datum #'q) 'quote)
       (case (syntax->datum #'type)
         ((fixnum box pair procedure string vector bytevector)
          #b111)
         ((immsym)
          #b1111)
         ((char boolean flonum)
          #b11111111)
         ((kill-mark void)
          #xfff)
         ((seek-mark)
          (bitwise-ior #xffff (bitwise-arithmetic-shift-left 1 63)))
         ((null eof-object moved-mark box-header)
          #xffff)
         ;; These are different from the ones above. A box may start with a
         ;; box header. The length field is the length of the rest of the
         ;; box, in qwords.
         ((box-header:length) #xffffffff)
         ((box-header:refs?) #b1)
         ((box-header:type) #x7f)
         ((box-header:type-number?) #x1)
         ((box-header:value) #xff)
         (else (syntax-violation 'mask "Unknown type for amd64" x)))))))

(define-syntax shift
  (lambda (x)
    (syntax-case x ()
      ((_ (q type))
       (eq? (syntax->datum #'q) 'quote)
       (case (syntax->datum #'type)
         ((fixnum) 3)
         ((immsym) 4)
         ((char boolean) 8)
         ((void) 16)
         ((flonum) 32)
         ((kill-mark) 12)
         ((seek-mark) 16)
         ((singular) 8)
         ((box-header:length) 32)
         ((box-header:refs?) 31)
         ((box-header:type-number?) 30)
         ((box-header:type) 24)
         ((box-header:value) 16)
         (else
          (syntax-violation 'shift "Unknown type for amd64" x)))))))

(define (btag type)
  (case type
    ((symbol)   #x01)
    ((port)     #x02)
    ((rtd)      #x04)
    ((bignum)   #x40)
    ((ratnum)   #x43)
    ((dflonum)  #x45)
    ((pcompnum) #x46)
    ((rcompnum) #x49)
    (else
     (error 'btag "Unknown type for box header type on amd64" type))))

(define (box-header type refs? value length)
  (assert (= length (bitwise-and length (mask 'box-header:length))))
  (assert (boolean? refs?))
  (assert (= value (bitwise-and value (mask 'box-header:value))))
  (bitwise-ior (bitwise-arithmetic-shift-left length (shift 'box-header:length))
               (if refs? (bitwise-arithmetic-shift-left 1 (shift 'box-header:refs?)) 0)
               (bitwise-arithmetic-shift-left value (shift 'box-header:value))
               (bitwise-arithmetic-shift-left (btag type) (shift 'box-header:type))
               (tag 'box-header)))

(define (seek-mark bytes)
  (define (fxalign i alignment)
    (fxand (fx+ i (fx- alignment 1))
           (fx- alignment)))
  ;; The mark is used like this: shift it to the right, then add the
  ;; result to the scan pointer. The scan pointer is pointing at the
  ;; seek mark, so the mark is included in the length.
  (let ((a (fxalign (fx+ bytes 8) 8)))
    (bitwise-ior (tag 'seek-mark)
                 (fxarithmetic-shift-left a (shift 'seek-mark)))))

;; Returns m and t suitable for (x&m)==t, optionally including a test
;; for the embedded value.
(define (box-header-type-eq-mask type value-mask value-test)
  (values (fxior (if (eq? type 'number)
                     (fxarithmetic-shift-left (mask 'box-header:type-number?)
                                              (shift 'box-header:type-number?))
                     (fxarithmetic-shift-left (mask 'box-header:type)
                                              (shift 'box-header:type)))
                 (fxarithmetic-shift-left (fxand (mask 'box-header:value)
                                                 value-mask)
                                          (shift 'box-header:value))
                 (mask 'box-header))
          (fxior (if (eq? type 'number)
                     (fxarithmetic-shift-left (mask 'box-header:type-number?)
                                              (shift 'box-header:type-number?))
                     (fxarithmetic-shift-left (btag type)
                                              (shift 'box-header:type)))
                 (fxarithmetic-shift-left (fxand (mask 'box-header:value)
                                                 value-test)
                                          (shift 'box-header:value))
                 (tag 'box-header))))

(define-record-type rcd
  (sealed #t)
  (nongenerative loko-rcd-3ca6464b-5f42-47e1-87e6-19a970f345aa)
  (fields rtd parent-rcd protocol))

;;; Object serialization.

(define-syntax immediate
  (make-variable-transformer
   (lambda (x)
     (syntax-case x ()
       ((_ v)
        (let ((v (syntax->datum #'v)))
          (and (number? v) (exact? v) (integer? v)
               (<= (amd64-least-fixnum) v (amd64-greatest-fixnum))))
        #'(bitwise-arithmetic-shift-left v (shift 'fixnum)))
       ((_ v)
        (char? (syntax->datum #'v))
        #'(bitwise-ior (tag 'char)
                       (bitwise-arithmetic-shift-left (char->integer v)
                                                      (shift 'char))))
       ((_ v)
        (boolean? (syntax->datum #'v))
        #'(bitwise-ior (tag 'boolean)
                       (bitwise-arithmetic-shift-left (if v 1 0)
                                                      (shift 'boolean))))
       ((_ (q v))
        (and (eq? 'quote (syntax->datum #'q))
             (null? (syntax->datum #'v)))
        #'(tag 'null))

       ((_ . rest) #'(immediate* . rest))
       (_ #'immediate*)))))

;; This encodes an immediate object as a bitpattern that can be
;; stored in a register or in memory. It is also OK to use this as
;; an immediate operand in an assembler instruction, but beware that
;; it might need to be loaded with mov if it's large.
(define (immediate* x)
  (cond ((number? x)
         (cond ((and (exact? x) (integer? x)
                     (<= (amd64-least-fixnum) x (amd64-greatest-fixnum)))
                (bitwise-arithmetic-shift-left x (shift 'fixnum)))
               ((and (inexact? x) (real? x))
                (let ((bv (make-bytevector 4)))
                  (bytevector-ieee-single-set! bv 0 x (endianness little))
                  (let ((b (bytevector-u32-ref bv 0 (endianness little))))
                    (bitwise-ior (tag 'flonum)
                                 (bitwise-arithmetic-shift-left b (shift 'flonum))))))
               (else #f)))
        ((and (symbol? x) (not (gensym? x)))
         (let ((str (symbol->string x)))
           (encode-immsym str)))
        ((char? x)
         (bitwise-ior (tag 'char)
                      (bitwise-arithmetic-shift-left (char->integer x)
                                                     (shift 'char))))
        ((boolean? x)
         (bitwise-ior (tag 'boolean)
                      (bitwise-arithmetic-shift-left (if x 1 0)
                                                     (shift 'boolean))))
        ((null? x) (tag 'null))
        ((eof-object? x) (tag 'eof-object))
        ((eqv? x (if #f #f)) (tag 'void))
        (else #f)))

(define (encode-object x objs strings symbols gensyms bytevectors rtds
                       gensym-idx-locations emit)
  (define-syntax with-interning-table
    (lambda (x)
      (syntax-case x ()
        ((_ (table value) body ...)
         #'(cond ((hashtable-ref table value #f))
                 (else
                  (let ((ref (begin body ...)))
                    (hashtable-set! table value ref)
                    ref)))))))
  (define (genref v type-tag)
    `(+ #(const ,v) ,type-tag))
  (define (generate type-tag v . xs)      ;generate assembler
    (define (wrap f)
      (if (bytevector? f)
          (emit `(%vu8 ,f))
          (emit `(%u64 ,f))))
    (let ((ref (genref v type-tag)))
      (emit `(%align 16 0))
      (emit `(%label ,(cadr ref)))
      (for-each wrap xs)
      ref))

  (define (encode v)
    (cond
      ((immediate v))

      ((pair? v)
       (with-interning-table (objs v)
         (if (< (car-offset) (cdr-offset))
             (let* ((head (encode (car v)))
                    (tail (encode (cdr v))))
               (generate (tag 'pair) v head tail))
             (let* ((tail (encode (cdr v)))
                    (head (encode (car v))))
               (generate (tag 'pair) v tail head)))))

      ((vector? v)
       (with-interning-table (objs v)
         (apply generate (tag 'vector) v (immediate (vector-length v))
                (map-in-order encode (vector->list v)))))

      ((and (bytevector? v) (< (bytevector-length v) (expt 2 32))) ;conservative
       (with-interning-table (bytevectors v)
         ;; TODO: Can the seek-mark be replaced by a box header?
         (generate (tag 'bytevector) v (immediate (bytevector-length v))
                   (seek-mark (bytevector-length v))
                   v)))
      ((string? v)
       (with-interning-table (strings v)
         (let ((only-lows
                (let lp ((i 0))
                  (cond ((fx=? i (string-length v)) #t)
                        ((fx>? (char->integer (string-ref v i)) #xff) #f)
                        (else (lp (fx+ i 1)))))))
           (cond (only-lows
                  (generate (tag 'string) v (immediate (string-length v))
                            (immediate #f)
                            (seek-mark (string-length v))
                            (u8-list->bytevector (map char->integer (string->list v)))))
                 (else
                  (generate (tag 'string) v (immediate (string-length v))
                            (encode
                             (uint-list->bytevector
                              (map (lambda (c) (fxarithmetic-shift-right (char->integer c) 8))
                                   (string->list v))
                              (endianness little) 2))
                            (seek-mark (string-length v))
                            (u8-list->bytevector
                             (map (lambda (c) (fxand (char->integer c) #xff))
                                  (string->list v)))))))))

      ((gensym? v)
       ;; Gensyms retain their identity and their unique string.
       (with-interning-table (gensyms v)
         (let* ((name (symbol->string v))
                (unique (gensym->unique-string v))
                (hash (string-hash* unique))
                (ret (generate (tag 'box) v (box-header 'symbol #t #b111 4)
                               (encode name)
                               (immediate hash)
                               (encode (string->utf8 unique)))))
           ;; This makes the assembler line for the gensym index
           ;; fields available. It is mutated by the code generator!
           (let ((gensym-env-index (list '%u64 (immediate #f))))
             (hashtable-set! gensym-idx-locations v gensym-env-index)
             (emit gensym-env-index))
           ret)))

      ((symbol? v)
       (with-interning-table (symbols v)
         (let* ((name (symbol->string v))
                (hash (string-hash* name)))
           (generate (tag 'box) v (box-header 'symbol #t #b100 2)
                     (encode name)
                     (immediate hash)))))

      ((and (integer? v) (exact? v)
            ;; XXX: is this just too large?
            (< (bitwise-length v) (fxarithmetic-shift-left 1 20)))
       (with-interning-table (objs v)
         (do ((sign (if (negative? v) -1 1))
              (v (abs v) (bitwise-arithmetic-shift-right v (amd64-int-width)))
              (digits '() (cons (bitwise-and v (amd64-int-mask)) digits)))
             ((eqv? v 0)
              (generate (tag 'box) v (box-header 'bignum #t (fxior number:exact? number:real?) 3)
                        (immediate (length digits))
                        (immediate sign)
                        (encode (list->vector (reverse digits))))))))

      ((and (real? v) (inexact? v))
       (with-interning-table (objs v)
         (let ((bv (make-bytevector 8)))
           (bytevector-ieee-double-set! bv 0 v (endianness little))
           (generate (tag 'box) v (box-header 'dflonum #f number:real? 1)
                     (bytevector-u64-ref bv 0 (endianness little))))))

      ((and (rational? v) (exact? v))
       (with-interning-table (objs v)
         ;; workaround for Ikarus bug #831582
         (let ((v (/ (+ v v) 2)))
           (cond ((= (denominator v) 1)
                  (encode (numerator v)))
                 ((and (rational? v) (exact? v))
                  (generate (tag 'box) v
                            (box-header 'ratnum #t (fxior number:real? number:exact?) 2)
                            (encode (numerator v))
                            (encode (denominator v))))
                 (else
                  (encode v))))))

      ((complex? v)
       (with-interning-table (objs v)
         ;; TODO: when under self-hosting, make it check for complex
         ;; numbers in polar representation.
         (generate (tag 'box) v
                   (box-header 'rcompnum #t
                               (if (exact? v)
                                   (fxior number:compnum? number:exact?)
                                   number:compnum?)
                               2)
                   (encode (real-part v))
                   (encode (imag-part v)))))

      ;; This fallthrough can serialize any non-opaque record.
      ;; Everything that needs special handling goes above this point.

      ((record-type-descriptor? v)
       (let ((rtd v))
         (define (rtd-parents parent-rtd)
           (let lp ((rtd parent-rtd) (ret '()))
             (if (not rtd)
                 ret
                 (lp (record-type-parent rtd) (cons rtd ret)))))
         (with-interning-table (rtds rtd)
           ;; XXX: Two different sizes are encoded: the size of the
           ;; rtd itself and the size of the records.
           (let* ((parents (rtd-parents (record-type-parent rtd)))
                  (flags (fxior (if (record-type-opaque? rtd)     #b001 0)
                                (if (record-type-sealed? rtd)     #b010 0)
                                (if (record-type-generative? rtd) #b100 0)))
                  (padded-len (fx+ rtd:parents-start
                                   (fxmax rtd:min-parents (length parents))))
                  (record-size (let lp ((t rtd))
                                 (if (not t)
                                     0
                                     (fx+ (lp (record-type-parent t))
                                          (vector-length (record-type-field-names t))))))
                  (mutable (do ((fields (record-type-field-names rtd))
                                (i 0 (fx+ i 1))
                                (mask 0 (if (record-field-mutable? rtd i)
                                            (bitwise-ior mask (bitwise-arithmetic-shift-left 1 i))
                                            mask)))
                               ((fx=? i (vector-length fields))
                                mask))))
             (apply generate (tag 'box) rtd
                    (box-header 'rtd #t flags padded-len)
                    (encode (record-type-name rtd))
                    (immediate record-size)
                    (encode (record-type-parent rtd))
                    (encode (record-type-uid rtd))
                    (encode (record-type-field-names rtd))
                    (encode mutable)
                    (immediate 'immutable)
                    (append (map encode parents)
                            (vector->list
                             (make-vector (fxmax 0 (fx- rtd:min-parents (length parents)))
                                          (immediate 0)))))))))

      ((record? v)
       (with-interning-table (objs v)
         (let* ((v (cond ((hashtable? v)
                          (vector-for-each
                           (lambda (k)
                             ;; XXX: hashtable's keys must be
                             ;; unaffected by giving them a new
                             ;; address in the image.
                             (unless (or (symbol? k) (fixnum? k))
                               (assertion-violation 'encode-object
                                                    "Refusing to encode this hashtable"
                                                    v)))
                           (hashtable-keys v))
                          (hashtable-copy v))
                         (else v)))
                ;; XXX: gives an &assertion if it's an opaque record
                (rtd (record-rtd v)))
           (apply generate (tag 'box) v
                  (encode rtd)
                  (let lp ((t rtd))
                    (if (not t)
                        '()
                        (append (lp (record-type-parent t))
                                (do ((i 0 (fx+ i 1))
                                     (fields (record-type-field-names t))
                                     (vals '() (cons (encode ((record-accessor t i) v)) vals)))
                                    ((fx=? i (vector-length fields))
                                     (reverse vals))))))))))

      (else
       (error 'encode-object
              "This object cannot be encoded on amd64" v))))

  (cond ((const-ref x))
        (else
         (let ((ref (encode (const-value x))))
           (set-const-ref! x ref)
           ref))))

;;; 5-bit immediate symbols

(define alphabet     "abcdefghijklmnopqrstuvwxyz-/<=>")
(define end-alphabet "acdefghklmnopqrstvxy!*+-/08<=>?")

(define (encode-immsym s)
  (define (list->immsym l)
    ;; Takes a list of up to 12 5-bit integers and encodes it as a
    ;; 64-bit integer. The lower four bits are left as zero. If the list
    ;; is shorter than 12 it is padded with zeros.
    (do ((l (reverse l) (cdr l))
         (c 0 (bitwise-ior (car l) (bitwise-arithmetic-shift-left c 5))))
        ((null? l)
         (bitwise-ior (tag 'immsym)
                      (bitwise-and #xffffffffffffffff
                                   (bitwise-arithmetic-shift-left c (shift 'immsym)))))))
  (let ((l (reverse (string->list s))))
    (and (<= 1 (string-length s) 12)
         (string-index end-alphabet (car l))
         (for-all (lambda (c) (string-index alphabet c))
                  (cdr l))
         (list->immsym
          (reverse
           (cons 0 (cons (+ 1 (string-index end-alphabet (car l)))
                         (map (lambda (c) (+ 1 (string-index alphabet c)))
                              (cdr l)))))))))

#;(define (decode-immsym i)
    (define (immsym->list c)
      (do ((c (bitwise-arithmetic-shift-right c (shift 'immsym))
              (bitwise-arithmetic-shift-right c 5))
           (l '() (cons (bitwise-and c 31) l)))
          ((zero? c) (reverse l))))
    (define (symbol x)
      (let ((points (if (memv 0 x) (cdr (memv 0 x)) x)))
        (list->string
         (reverse
          (cons (string-ref end-alphabet (- (car points) 1))
                (map (lambda (p) (string-ref alphabet (- p 1)))
                     (cdr points)))))))
    (define (gensym id)
      (string-append "$gensym$" (string-reverse (number->string id 16))))
    (let ((x (immsym->list i)))
      (display x) (newline)
      (if (zero? (car x))
          (gensym (bitwise-arithmetic-shift-right i (+ 5 (shift 'immsym))))
          (symbol (reverse x)))))

;; (immsym->list (list->immsym '(1 2 3 4 5 6 7 8 0 2)))
;; => (1 2 3 4 5 6 7 8 0 2)
;; (immsym->list (list->immsym '(1 2 3 4 5 6 7 8 9 10 11 12 13 14)))
;; => (1 2 3 4 5 6 7 8 9 10 11 12)

#;(define (encode-gensym id)
    ;; This is an immsym of length zero.
    (assert (<= 0 id (- (bitwise-arithmetic-shift-left 1 (- 64 (shift 'immsym) 5)) 1)))
    (bitwise-and #xffffffffffffffff
                 (bitwise-ior (tag 'immsym)
                              (bitwise-arithmetic-shift-left id (+ 5 (shift 'immsym))))))

;; (decode-immsym (encode-gensym #xffffffffffff))
;; (decode-immsym (encode-gensym #x3ffffffffffff))
;; (decode-immsym (encode-gensym #x7fffffffffffff))
;; (decode-immsym (encode-gensym #xCBA))
;; (decode-immsym (encode-immsym "abc?"))

)
