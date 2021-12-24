;; -*- mode: scheme; coding: utf-8 -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; This file is a part of Loko Scheme, an R6RS Scheme system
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

;;; Stop-and-copy garbage collector

(library (loko arch amd64 lib-gc)
  (export
    lib-gc:text lib-gc:data)
  (import
    (loko arch amd64 objects)
    (only (loko arch amd64 memory) HEAP-MARGIN)
    (loko runtime context)
    (rnrs (6)))

(define (pvec i) `(,(+ 8 (* 8 i) (- (tag 'vector)))))
(define %heap-rem 'r13)
(define %alloc 'r14)
(define %closure 'r15)

;; Register usage in this file:

;; r12 - scan pointer
;; r13 - heap remaining
;; r14 - allocation pointer
;; r15 - current closure

(define (lib-gc-stop-and-copy)
  (define gc-stack '#(gc stack))
  (define gc-raise '#(gc raise))
  (define gc-margin '#(gc margin))
  `((%align 8)
    (%label stop-and-copy relocate)

    ;; Must preserve rsp and relocate r15, rbx and rbp. Must update
    ;; r13 and r14. The stack is split in one area that only contains
    ;; live references and another area where the NOPs after the
    ;; return addresses determine what parts of the stack frame are
    ;; live. Everything else which may be of interest must have been
    ;; saved on the stack. The stuff which is preserved here must
    ;; match what analyzer.scm has.
    (push ,%closure)
    (push rbx)
    (push rbp)

    ;; Remove anything on the stack that isn't live. The caller sets
    ;; rdi to point right after the first return address where the
    ;; stack tracing mechanism will work.
    (mov r8 (mem64+ fs ,(* 8 CPU-VECTOR:PROCESS-VECTOR)))
    (lea rbx (mem+ rdi -8))
    (mov rbp (mem64+ r8 ,@(pvec PROCESS-VECTOR:STACK-TOP)))
    (call cleanup-stack)

    ;; (mov rdi ,(char->integer #\G))
    ;; (call (mem64+ *debug-put-u8))

    ;; Swap the heaps.
    ;; (mov r8 (mem64+ fs ,(* 8 CPU-VECTOR:PROCESS-VECTOR)))
    (mov rax (mem64+ r8 ,@(pvec PROCESS-VECTOR:START-CURRENT-HEAP)))
    (mov rbx (mem64+ r8 ,@(pvec PROCESS-VECTOR:SIZE-CURRENT-HEAP)))
    (mov rcx (mem64+ r8 ,@(pvec PROCESS-VECTOR:START-OTHER-HEAP)))
    (mov rdx (mem64+ r8 ,@(pvec PROCESS-VECTOR:SIZE-OTHER-HEAP)))
    (mov (mem64+ r8 ,@(pvec PROCESS-VECTOR:START-CURRENT-HEAP)) rcx)
    (mov (mem64+ r8 ,@(pvec PROCESS-VECTOR:SIZE-CURRENT-HEAP)) rdx)
    (mov (mem64+ r8 ,@(pvec PROCESS-VECTOR:START-OTHER-HEAP)) rax)
    (mov (mem64+ r8 ,@(pvec PROCESS-VECTOR:SIZE-OTHER-HEAP)) rbx)

    ;; Increment the garbage collection counter.
    (add (mem64+ r8 ,@(pvec PROCESS-VECTOR:GARBAGE-COLLECTION-COUNT))
         ,(immediate 1))

    ;; The scan pointer moves from the start of the new heap and
    ;; tries to catch up with the free pointer.
    (mov r12 (mem64+ r8 ,@(pvec PROCESS-VECTOR:START-CURRENT-HEAP)))

    ;; Set the remaining heap space to be the top of the heap
    ;; minus the requested memory amount. Later on this is
    ;; adjusted to be exactly the amount of space remaining in
    ;; the new heap.
    (mov rdx (mem64+ r8 ,@(pvec PROCESS-VECTOR:START-OTHER-HEAP)))
    (add rdx (mem64+ r8 ,@(pvec PROCESS-VECTOR:SIZE-OTHER-HEAP)))
    (sub rdx ,%alloc)               ;rdx = space remaining in old heap
    (add ,%heap-rem r12)
    (add ,%heap-rem (mem64+ r8 ,@(pvec PROCESS-VECTOR:SIZE-CURRENT-HEAP)))
    (sub ,%heap-rem rdx)

    ;; Allocate stuff at the start of the new heap.
    (mov ,%alloc r12)

    ;; Relocate all locals on the stack.
    (mov r9 rsp)
    (mov r10 (mem64+ r8 ,@(pvec PROCESS-VECTOR:STACK-TOP)))
    (%align 16)
    (%label ,gc-stack)
    (mov rax (mem+ r9))
    (call relocate)                     ;relocate a local
    (mov (mem+ r9) rax)
    (add r9 8)
    (call gc-loop)
    (cmp r9 r10)
    (jb ,gc-stack)

    ;; Relocate the processor vector.
    (mov rax (mem+ fs ,(* 8 CPU-VECTOR:PROCESS-VECTOR)))
    (call relocate)
    (mov (mem+ fs ,(* 8 CPU-VECTOR:PROCESS-VECTOR)) rax)
    (mov r8 rax)

    (call gc-loop)

    ;; Clear the old heap. TODO: if all constructors were very
    ;; careful it wouldn't be necessary to clear the old heap.
    ;; This would mean that the space between objects (the
    ;; alignment padding) would need to be filled in.
    (mov rdi (mem64+ r8 ,@(pvec PROCESS-VECTOR:START-OTHER-HEAP)))
    (mov rcx (mem64+ r8 ,@(pvec PROCESS-VECTOR:SIZE-OTHER-HEAP)))
    (sar rcx 3)                         ;quads
    (xor eax eax)
    (rep.stos (mem64+ rdi) rax)

    ;; If the heap margin was temporarily lifted, i.e. it was possible
    ;; to briefly allocate things in that memory, then %heap-rem
    ;; should have the margin deducted.
    (cmp (mem64+ r8 ,@(pvec PROCESS-VECTOR:HEAP-MARGIN-LIFTED?)) ,(immediate #t))
    (jne ,gc-margin)
    (mov (mem64+ r8 ,@(pvec PROCESS-VECTOR:HEAP-MARGIN-LIFTED?)) ,(immediate #f))
    (sub ,%heap-rem ,HEAP-MARGIN)
    (%label ,gc-margin)

    ;; Tell the program how much is left and check that there's enough
    ;; space in the new heap for the object that was being allocated.
    (sub ,%heap-rem ,%alloc)
    (js ,gc-raise)

    (pop rbp)
    (pop rbx)
    (pop ,%closure)
    (ret)

    ;; The amount of free memory is less than HEAP-MARGIN.
    (%label ,gc-raise)
    (mov rdi ,%heap-rem)
    (sal rdi ,(shift 'fixnum))
    (mov ,%heap-rem (mem64+ r8 ,@(pvec PROCESS-VECTOR:START-CURRENT-HEAP)))
    (add ,%heap-rem (mem64+ r8 ,@(pvec PROCESS-VECTOR:SIZE-CURRENT-HEAP)))
    (sub ,%heap-rem ,%alloc)
    (mov (mem64+ r8 ,@(pvec PROCESS-VECTOR:HEAP-MARGIN-LIFTED?)) ,(immediate #t))
    ;; Invoke heap-overflow as if the program invoked it directly.
    (pop rbp)
    (pop rbx)
    (pop ,%closure)
    (jmp heap-overflow)))

(define (lib-gc-relocate)
  (define relocate-copy '#(gc relocate copy))
  (define relocate-ret '#(gc relocate ret))
  `((%align 8)
    (%label relocate gc-loop)
    ;; rax is an object which will be relocated and returned
    ;; in rax. If it was found on the stack it might also be a
    ;; return address. No return address can be located inside
    ;; the stop-and-copy areas, so these addresses are never
    ;; dereferenced here.
    (mov ebx eax)
    (and ebx #b111)
    (dec ebx)                           ;rbx = tag minus one
    (cmp ebx 5)
    (ja ,relocate-ret)                  ;return if tag is outside the
                                        ;range #b001-#b110
    (mov rsi rax)
    (sub rsi (mem64+ r8 ,@(pvec PROCESS-VECTOR:START-OTHER-HEAP)))
    (cmp rsi (mem64+ r8 ,@(pvec PROCESS-VECTOR:SIZE-OTHER-HEAP)))
    (ja ,relocate-ret)                  ;return if object outside heap
    (mov rsi rax)                       ;source = old object
    (and rsi ,(fxnot #b111))            ;unmask tag
    (cmp (mem64+ rsi) ,(tag 'moved-mark)) ;object already moved?
    (jne ,relocate-copy)
    (mov rax (mem+ rsi 8))              ;return new location
    (ret)
    (%label ,relocate-copy)             ;move the object
    (call gc-object-size)               ;rcx is aligned size of rax
    (mov rdi ,%alloc)                   ;copy into the free memory
    (rep.movs (mem64+ rdi) (mem64+ rsi))
    (mov rcx rax)
    (and rcx ,(fxnot #b111))
    (mov (mem64+ rcx) ,(tag 'moved-mark)) ;mark as moved
    (lea rax (mem+ ,%alloc rbx 1))
    (mov (mem64+ rcx 8) rax)            ;store forwarding pointer
    (mov ,%alloc rdi)
    (%label ,relocate-ret)
    (ret)))

(define (lib-gc-gc-loop)
  (define seek '#(gc loop seek))
  (define boxseek '#(gc loop boxseek))
  (define exit '#(gc loop exit))
  (define ignore '#(gc loop ignore))
  (define panic '#(gc loop panic))
  (assert (eqv? (bitwise-bit-field (mask 'seek-mark) 0 60) #xffff))
  (assert (eqv? (mask 'box-header) #xffff))
  (assert (eqv? (shift 'box-header:refs?) 31))
  (assert (eqv? (mask 'box-header:length) #xffffffff))
  `((%align 16)
    (%label gc-loop gc-object-size)
    ;; This routine treats the new heap as a queue. scan points to the
    ;; start of the queue. Its job is to relocate each cell in every
    ;; object which has already been relocated.
    (cmp r12 ,%alloc)
    (je ,exit)
    (mov rax (mem+ r12))
    (cmp ax ,(bitwise-and (tag 'seek-mark) #xffffffff))
    (je ,seek)                          ;seek mark?
    ;; FIXME: Enable, after making these distinguishable from return addresses
    ;;(cmp ax ,(tag 'box-header))
    ;;(je ,boxseek)                       ;box header?
    (call relocate)
    (mov (mem+ r12) rax)
    (add r12 8)
    (jmp gc-loop)

    (%label ,seek)
    ;; The object under the scan pointer looks like a seek mark. It
    ;; could be a return address from a stack copied to the heap, so
    ;; seek marks are also tagged with high bits so that they are
    ;; non-canonical.
    (shl rax 1)
    (jnc ,ignore)
    (shr rax ,(+ (shift 'seek-mark) 1))

    (add r12 rax)                 ;seek over non-references
    (cmp r12 ,%alloc)
    (ja ,panic)                   ;scan > free?
    (jne gc-loop)

    (%label ,exit)
    (ret)

    ;; Box headers might have refs?=0, which lets the object contain
    ;; random bits.
    ;; FIXME: what about return addresses that look like this?                  move refs? bit
    (%label ,boxseek)
    (test eax eax)
    (js ,ignore)                        ;box-header:refs?
    (shr rax ,(shift 'box-header:length))
    (lea r12 (mem+ r12 (* 8 rax) 8))
    (cmp r12 ,%alloc)
    (ja ,panic)                         ;scan > free?
    (jmp gc-loop)

    (%label ,ignore)
    ;; It can't be a real seek mark, so ignore it.
    (add r12 8)
    (jmp gc-loop)

    (%label ,panic)
    ;; The scan pointer is above the free pointer. Caused by an
    ;; invalid seek mark.
    (mov rdi ,(immediate 'bad-seek))
    (call (mem64+ *panic))))

;; These functions set rcx to the number of 8-byte words occupied by
;; the object in rax.

(define (lib-gc-object-sizer)
  (define high-tag '#(gc sizer high-tag))
  (define boxhdr '#(gc sizer boxhdr))
  (define bignum '#(gc sizer bignum))
  (define record '#(gc sizer record))
  (define fixup '#(gc sizer fixup))
  (define fixup-done '#(gc sizer fixup-done))
  ;; These are in the order of the type tags.
  (define sizers
    '#(box-sizer
       pair-sizer
       procedure-sizer
       string-sizer
       bytevector-sizer
       vector-sizer))
  `((%label gc-object-size box-sizer)
    (cmp ebx 3)
    (jge ,high-tag)
    (cmp ebx 1)
    (je ,(vector-ref sizers 1))
    (jl ,(vector-ref sizers 0))
    (jmp ,(vector-ref sizers 2))
    (%align 16)
    (%label ,high-tag)
    (cmp ebx 4)
    (je ,(vector-ref sizers 4))
    (jl ,(vector-ref sizers 3))
    (jmp ,(vector-ref sizers 5))

    (%align 8)
    (%label box-sizer pair-sizer)
    ;; Boxes are either built-in types (the first field is an
    ;; immediate symbol), in which case the second field is a length
    ;; field (except for bignums which have a fixed size), or record
    ;; types. Record types have an rtd (boxed value) as their first
    ;; field. The rtd contains a field that gives the number of fields
    ;; in the record itself. Most recently a new box header type was
    ;; created that contains an explicit length field, counted in
    ;; multiple of eight.
    (mov rcx (mem+ rax ,(fx- (tag 'box))))
    (cmp cx ,(tag 'box-header))
    (je ,boxhdr)                        ;box header

    (mov rcx (mem+ rax ,(fx- (tag 'box))))
    (and ecx ,(mask 'box))
    (cmp ecx ,(tag 'box))
    (je ,record)                       ;records have the length in rtd

    ;; TODO: Remove all need for this case. $box-type returns
    ;; something other then a box.
    (mov rcx (mem+ rax 8 ,(fx- (tag 'box))))
    (shr rcx ,(shift 'fixnum))
    (add rcx 3)                         ;type + length + alignment trick
    (and rcx -2)                        ;aligned to 16 bytes
    (ret)

    (%label ,record)
    (mov rcx (mem+ rax ,(fx- (tag 'box)))) ;get rtd
    ;; XXX: the code for moved-mark is not needed as long as the
    ;; record size is not one of the first two words.
    ;; (and rcx ,(fxnot #b111)) ;unmask the box tag
    ;; (cmp (mem64+ rcx) ,(tag 'moved-mark)) ;rtd relocated?
    ;; (je ,fixup)
    ;; (%label ,fixup-done)
    (mov rcx (mem+ rcx 8 8 ,(fx- (tag 'box))))   ;rtd:record-size
    (shr rcx ,(shift 'fixnum))
    (add ecx 2)                           ;32-bit mask, and type field, + alignment trick
    (and rcx -2)                          ;aligned to 16 bytes
    (ret)

    ;; Box header
    (%label ,boxhdr)
    (shr rcx ,(shift 'box-header:length))
    (add rcx 2)                           ;+ box header + alignment trick
    (and rcx -2)                          ;aligned to 16 bytes
    (ret)

    ;; (%label ,fixup)
    ;; (mov rcx (mem64+ rcx 8))            ;get the forwarding pointer for the rtd
    ;; (dec rcx)
    ;; (jmp ,fixup-done)
    ))

(define (lib-gc-pair-sizer)
  '((%align 8)
    (%label pair-sizer procedure-sizer)
    (mov ecx 2)
    (ret)))

(define (lib-gc-procedure-sizer)
  `((%align 8)
    (%label procedure-sizer string-sizer)
    ;; info contains the closure size
    (mov rcx (mem+ rax 8 ,(fx- (tag 'procedure)))) ;get "info"
    (mov rcx (mem+ rcx 16 ,(fx- (tag 'box))))      ;free vars
    (shr rcx ,(shift 'fixnum))
    (add rcx 3)                        ;label and info field + alignment trick
    (and rcx -2)                        ;aligned to 16 bytes
    (ret)))

(define (lib-gc-string-sizer)
  `((%align 8)
    (%label string-sizer bytevector-sizer)
    (mov rcx (mem+ rax ,(fx- (tag 'string))))
    (shr rcx ,(shift 'fixnum))          ;rcx = number of u32s
    (add rcx 1)                         ;even number of u32s
    ;; (and rcx -2)                     ;rcx = even number of u32s (not needed)
    (shr rcx 1)                         ;number of u64s
    (add rcx 2)                         ;+ length field + alignment trick
    (and rcx -2)                        ;aligned to 16 bytes
    (ret)))

(define (lib-gc-bytevector-sizer)
  `((%align 8)
    (%label bytevector-sizer vector-sizer)
    (mov rcx (mem+ rax ,(fx- (tag 'bytevector))))
    (shr rcx ,(shift 'fixnum))          ;rcx = number of u8s
    (add rcx 7)
    ;;(and rcx -8)                        ;rcx aligned to u64s (not needed)
    (shr rcx 3)                         ;number of u64s
    (add rcx 3)                         ;length field + seek mark + alignment trick
    (and rcx -2)                        ;aligned to 16 bytes
    (ret)))

(define (lib-gc-vector-sizer)
  `((%align 8)
    (%label vector-sizer invoke-trap)
    (mov rcx (mem+ rax ,(fx- (tag 'vector))))
    (shr rcx ,(shift 'fixnum))
    (add rcx 2)                         ;length field + alignment trick
    (and rcx -2)                        ;aligned to 16 bytes
    (ret)))

(define (lib-gc:text)
  `(,@(lib-gc-stop-and-copy)
    ,@(lib-gc-relocate)
    ,@(lib-gc-gc-loop)
    ,@(lib-gc-object-sizer)
    ,@(lib-gc-pair-sizer)
    ,@(lib-gc-procedure-sizer)
    ,@(lib-gc-string-sizer)
    ,@(lib-gc-bytevector-sizer)
    ,@(lib-gc-vector-sizer)))

(define (lib-gc:data)
  '()))
