#!/usr/bin/env -S loko --program
;; -*- mode: scheme; coding: utf-8 -*-
;; SPDX-License-Identifier: EUPL-1.2+
;; This file is a part of Loko Scheme, an R6RS Scheme system
;; Copyright © 2026 Vadym Kochan
#!r6rs

;;; Test suite for ACPI testing
(import
  (rnrs (6))
  (loko drivers acpi aml))

(define (string-contains? text pattern)
  (let lp ((i 0))
    (if (<= (string-length pattern) (- (string-length text) i))
        (if (string=? pattern (substring text i (+ i (string-length pattern))))
            #t
            (lp (+ i 1)))
        #f)))

;; Empty AML
(let ()
  (define dsdt-port (open-file-input-port "empty.aml"))
  (define root (aml-load-ports (list dsdt-port)))
  #;(display (string-append "Default empty AML tree:\n"
                          (call-with-string-output-port
                            (lambda (p)
                              (print-aml-tree p root)))))

  (let ((_GL (var-find-child root "_GL")))
    (assert _GL))

  (let ((_OS (var-find-child root "_OS")))
    (assert (string-contains? (Name-Object _OS) "Loko Scheme"))
    (assert _OS))
)

;; PCI Config
(let ()
  (define dsdt-port (open-file-input-port "pci_config.aml"))
  (define root (aml-load-ports (list dsdt-port)))
  #;(display (string-append "PCI Config AML tree:\n"
                          (call-with-string-output-port
                            (lambda (p)
                              (print-aml-tree p root)))))

  (let ((_SB (var-find-child root "_SB")))
    (assert _SB)
    (let ((PCI0 (var-find-child _SB "PCI0")))
      (assert PCI0)
      (assert (Device? PCI0)))
    (let ((PRQ0 (var-find-child _SB "PRQ0"))
          (PRQ1 (var-find-child _SB "PRQ1"))
          (PRQ2 (var-find-child _SB "PRQ2"))
          (PRQ3 (var-find-child _SB "PRQ3")) )

      (assert PRQ0)
      (assert PRQ1)
      (assert PRQ2)
      (assert PRQ3)

      (aml-os-handler-set!
        (make-aml-os-handler
          ;;pci-conf-access
          (lambda (bus dev func reg numbits)
            (assert (eqv? bus 0))
            (assert (eqv? dev 1))
            (assert (eqv? func 0))
            (assert (eqv? numbits 8))
            (case reg
              ((#x60) 100)
              ((#x61) 101)
              ((#x62) 102)
              ((#x63) 103)
              (else #f)))))

      (assert (eqv? (->integer PRQ0) 100))
      (assert (eqv? (->integer PRQ1) 101))
      (assert (eqv? (->integer PRQ2) 102))
      (assert (eqv? (->integer PRQ3) 103))
    )))
