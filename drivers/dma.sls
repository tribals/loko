;; -*- mode: scheme; coding: utf-8 -*-
;; SPDX-License-Identifier: EUPL-1.2+
;; Copyright © 2026 Vadym Kochan
#!r6rs

(library (loko drivers dma)
  (export
    DMA-MASK-32-BIT
    DMA-MASK-64-BIT

    dma-allocate
    dma-free

    make-dma-pool
    free-dma-pool
    dma-pool?
    allocate-dma-entry
    free-dma-entry)
  (import
    (rnrs)
    (loko system unsafe)
    (only (loko system $host)
          page-size dma-allocate dma-free))

(define DMA-MASK-32-BIT #xFFFFFFFF)
(define DMA-MASK-64-BIT (fxnot 0))

(define (fxalign i alignment)
  (fxand (fx+ i (fx- alignment 1)) (fx- alignment)))

(define-record-type dma-pool
  (fields mask entry-size entry-alignment
          block-size
          (mutable next-entry)
          (mutable blocks))
  (protocol
    (lambda (new)
      (case-lambda
        [(size)
         (new DMA-MASK-64-BIT size 1 (page-size) 0 '()) ]

        [(mask size align)
         (let* ((align (if (fx=? align 0) 1 align))
                (entry-size (fxalign size align))
                (block-size (max entry-size (page-size))) )
           (new mask entry-size align block-size 0 '())) ] ))))

(define (set-next-entry! &addr val)
  (put-mem-s61 &addr val))

(define (get-next-entry &addr)
  (get-mem-s61 &addr))

(define (allocate-dma-entry p)
  (define entry-size (dma-pool-entry-size p))
  (define entry-align (dma-pool-entry-alignment p))
  (define block-size (dma-pool-block-size p))
  (define dma-mask (dma-pool-mask p))
  
  (define (alloc-entry)
    (and (fx>? (dma-pool-next-entry p) 0)
         (let ((&entry (dma-pool-next-entry p)))
           (dma-pool-next-entry-set! p (get-next-entry &entry))
           &entry)))

  (define (extend-pool)
    (let ((blk (dma-allocate block-size (fxand dma-mask (fxnot (fx- block-size 1))))))
      (let loop ((offset 0) (&first 0) (&last #f))
        (cond ((fx<=? (fx+ offset entry-size) block-size)
               (let ((&entry (fx+ blk offset)))
                 (cond (&last
                        (set-next-entry! &last &entry))
                       (else
                        (set-next-entry! &entry 0)
                        (set! &first &entry)))
                 (loop (fx+ offset entry-size) &first &entry)))
              (else
                (set-next-entry! &last (dma-pool-next-entry p))
                (dma-pool-next-entry-set! p &first)
                (dma-pool-blocks-set! p (append (dma-pool-blocks p) (list blk)))
                )))))

  (cond ((alloc-entry) =>
         (lambda (&entry) &entry))
        (else
         (extend-pool)
         (alloc-entry))) )

(define (free-dma-entry p &entry)
  (set-next-entry! &entry (dma-pool-next-entry p))
  (dma-pool-next-entry-set! p &entry))

(define (free-dma-pool p)
  (dma-pool-next-entry-set! p 0)
  (for-each dma-free (dma-pool-blocks p))
  (dma-pool-blocks-set! p '()))

)
