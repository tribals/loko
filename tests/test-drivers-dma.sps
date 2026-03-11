#!/usr/bin/env -S loko --program
;; -*- mode: scheme; coding: utf-8 -*-
;; SPDX-License-Identifier: EUPL-1.2+
;; This file is a part of Loko Scheme, an R6RS Scheme system
;; Copyright © 2026 Vadym Kochan
#!r6rs

;;; Test suite for the (drivers dma)

(import
  (rnrs (6))
  (loko drivers dma))

(define (test-assert expect)
  (unless expect
    (error 'test-assert "Expected" expect)))

(define (test-equal expect actual)
  (unless (equal? expect actual)
    (error 'test-equal "Nope, not equal" expect actual)))

(let* ((p (make-dma-pool DMA-MASK-64-BIT 20 8))
       (e0 (allocate-dma-entry p))
       (e1 (allocate-dma-entry p))
       (e2 (allocate-dma-entry p))
       (e3 (allocate-dma-entry p)) )
  (test-assert (not (equal? e0 e1)))
  (test-equal (fx+ e0 24) e1)
  (test-equal (fx+ e1 24) e2)
  (test-equal (fx+ e2 24) e3)
  (free-dma-pool p))

(let* ((p (make-dma-pool 32))
       (e0 (allocate-dma-entry p))
       (e1 (allocate-dma-entry p)) )
  (test-assert (not (equal? e0 e1)))
  (test-equal (fx+ e0 32) e1)
  (free-dma-pool p))

(let* ((p (make-dma-pool 32))
       (e0 (allocate-dma-entry p))
       (_ (free-dma-entry p e0))
       (e1 (allocate-dma-entry p)) )
  (test-equal e0 e1)
  (free-dma-pool p))

(let* ((p (make-dma-pool 64))
       (e0 (allocate-dma-entry p))
       (e1 (allocate-dma-entry p))
       (e2 (allocate-dma-entry p))
       (e3 (allocate-dma-entry p)) )
  (test-equal (fx+ e0 64) e1)
  (test-equal (fx+ e1 64) e2)
  (test-equal (fx+ e2 64) e3)
  (test-assert (not (memv e0 (list e1 e2 e3))))
  (test-assert (not (memv e1 (list e0 e2 e3))))
  (test-assert (not (memv e2 (list e0 e1 e3))))
  (test-assert (not (memv e3 (list e0 e1 e2))))
  (free-dma-pool p))

(display "dma tests passed\n")
