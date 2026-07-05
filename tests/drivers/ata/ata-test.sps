;; -*- mode: scheme; coding: utf-8 -*-
;; SPDX-License-Identifier: EUPL-1.2+
;; Copyright © 2019, 2020, 2026 Gwen Weinholt
#!r6rs

;;; DESTRUCTIVE test for the ATA drivers

(import
  (rnrs (6))
  (loko match)
  (only (loko) parameterize)
  (loko system fibers)
  (loko system logging)
  (loko drivers ata ahci)
  (loko drivers ata core)
  (loko drivers ata drive)
  (loko drivers ata ide)
  (loko drivers ata identify)
  (loko drivers pci)
  (loko drivers storage)
  (loko kernel storage)
  (loko runtime random)
  (only (loko system unsafe) put-i/o-u8))

(define devs (pci-scan-bus #f))

(define logch (make-channel))

(define (isa-debug-exit status)
  (put-i/o-u8 #xf4 status))

(current-log-callback
 (lambda (e)
   (put-message logch e)))

(spawn-fiber
 (lambda ()
   (let lp ()
     (let ((e (get-message logch)))
       (define p (current-error-port))
       (define severity (cdr (assq 'SEVERITY e)))
       (define subsys (cond ((assq 'SUBSYSTEM e) => cdr) (else #f)))
       (define storage (cond ((assq 'STORAGE e) => cdr) (else #f)))
       (display "<" p)
       (display severity p)
       (display ">" p)
       (when subsys
         (display "[" p)
         (display subsys p)
         (display "] " p))
       (when storage
         (display "{" p)
         (display storage p)
         (display "} " p))
       (cond ((eqv? severity ERROR)
              (display "\x1b;[1;41;33m" p))
             ((eqv? severity INFO)
              (display "\x1b;[1;44;33m" p)))
       (display (cdr (assq 'MESSAGE e)) p)
       (cond ((assq 'EXCEPTION e) =>
              (lambda (e)
                (newline p)
                (display (cdr e) p))))
       (display "\x1b;[m" p)
       (newline p)
       (lp)))))

(define (log/x severity x*)
  (send-log severity
            (call-with-string-output-port
              (lambda (p)
                (for-each (lambda (x) (display x p)) x*)))))

(define (log/debug . x*) (log/x DEBUG x*))
(define (log/info . x*) (log/x INFO x*))
(define (log/warn . x*) (log/x WARNING x*))
(define (log/error . x*) (log/x ERROR x*))

(define (log-device-info identify-block)
  (let-values ([(logical physical) (ata-identify:ata-sector-size identify-block)])
    (log/info (cond ((ata-identify:ata-device? identify-block) "ATA")
                    ((ata-identify:atapi-device? identify-block) "ATAPI")
                    (else "Unknown"))
              " drive detected")
    (log/info "Supported commands: " (ata-identify:supported-command-set identify-block))
    (log/info "Major revision: " (ata-identify:major-revision identify-block))
    (log/info "Sector sizes: " (if (ata-identify:ata-device? identify-block)
                                   (list 'logical-sector-size: logical
                                         'physical-sector-size: physical)
                                   (list)))
    (log/info "Total sectors: " (ata-identify:ata-total-sectors identify-block))))

(define (read-sectors storage lba count)
  (let ((resp-ch (make-channel)))
    (put-message (storage-device-request-channel storage)
                 (list resp-ch 'read lba count))
    (match (get-message resp-ch)
      [('ok data)
       data]
      [('error . x)
       (log/error "Error reading from medium: " lba x)
       (eof-object)])))

(define (write-sectors storage lba data)
  (let ((resp-ch (make-channel)))
    (put-message (storage-device-request-channel storage)
                 (list resp-ch 'write lba data))
    (match (get-message resp-ch)
      [('ok)
       #t]
      [('error . x)
       (log/error "Error writing to medium: " lba x)
       #f])))

(define (make-xorshift32 seed)
  ;; http://www.jstatsoft.org/v08/i14/paper
  (let ((state seed))
    (lambda ()
      (let* ((y state)
             (y (fxxor y (fxarithmetic-shift y 13)))
             (y (fxxor y (fxarithmetic-shift y -17)))
             (y (fxxor y (fxarithmetic-shift y 5)))
             (y (fxand y #xffffffff)))
        (set! state y)
        y))))

(define (make-rand48 seed)
  (let ((x 0))
    (lambda ()
      (set! x (+ x (* 1024 1024)))
      x))

  (let ((rand32 (make-xorshift32 seed)))
    (lambda ()
      (let* ((a (rand32))
             (b (rand32)))
        (bitwise-bit-field (bitwise-ior (bitwise-arithmetic-shift-left a 32) b)
                           0 48)))))

(define (random-sector total-sectors stride rand48)
  (let ((x (rand48))
        (last-allowed (- total-sectors stride)))
    (mod x last-allowed)))

(define (ata-manager controller)
  (do () (#f)
    (match (get-message (ata-controller-notify-channel controller))
      [('new-device . ch)
       ;; Probe the device and start a driver
       (match (probe·ata ch)
         [('ata . identify-block)
          (let-values ([(sector-size _) (ata-identify:ata-sector-size identify-block)]
                       [(total-sectors) (ata-identify:ata-total-sectors identify-block)]
                       [(model) (ata-identify:model-number identify-block)]
                       [(serial) (ata-identify:serial-number identify-block)])
            (let* ((atadev (make-ata-device controller ch identify-block))
                   (storage (make-storage-device (string-append "ATA," model "," serial)
                                                 sector-size)))
              (spawn-fiber
               (lambda ()
                 (driver·ata·drive atadev storage)))
              (spawn-fiber
               (lambda ()
                 (parameterize ([current-log-fields
                                 (append `(STORAGE ,(storage-device-name storage))
                                         (current-log-fields))])
                   (define stride 1)
                   (define seed 2463534242)
                   (define number-of-sectors 100000)
                   (log-device-info identify-block)
                   ;; Write random sectors
                   (log/info "Destructive write test")
                   (letrec ((rand48 (make-rand48 seed)))
                     (do ((n 0 (+ n 1))
                          (bytes 0 (+ bytes (* sector-size stride))))
                         ((= n number-of-sectors))
                       (let ((sector (random-sector total-sectors stride rand48)))
                         (let ((data (make-bytevector (* sector-size stride) 0)))
                           ;; FIXME: fill it with more fun values
                           (bytevector-u64-native-set! data 0 sector)
                           (let ((x (write-sectors storage sector data)))
                             (when (not x)
                               (sleep 5)
                               (isa-debug-exit 2)))))))

                   ;; Read them back
                   (log/info "Readback")
                   (letrec ((rand48 (make-rand48 seed)))
                     (do ((n 0 (+ n 1))
                          (bytes 0 (+ bytes (* sector-size stride))))
                         ((= n number-of-sectors))
                       (let ((sector (random-sector total-sectors stride rand48)))
                         (let ((x (read-sectors storage sector stride)))
                           (cond
                             ((eof-object? x)
                              (sleep 5)
                              (isa-debug-exit 2))
                             (else
                              (unless (= (* sector-size stride) (bytevector-length x))
                                (log/error "Wrong size of data returned: " (bytevector-length x)
                                           " instead of " (* sector-size stride))
                                (isa-debug-exit 3))
                              (let ((x (bytevector-u64-native-ref x 0)))
                                (unless (= x sector)
                                  (log/error "Mismatched data in sector " sector ": " x)
                                  (sleep 5)
                                  (isa-debug-exit 3)))))))))

                   ;; Sequential read
                   ;; TOOD: maybe do more fun stuff
                   (let* ((read-size 4096) ;TODO: how to get more?
                          (stride (/ read-size sector-size)))
                     (log/info "Reading " stride " sectors at a time")
                     (do ((sector 0 (+ sector stride))
                          (bytes 0 (+ bytes (* sector-size stride))))
                         ((>= sector (min (div (* 100 1024 1024) sector-size)
                                          total-sectors)))
                       (let ((x (read-sectors storage sector stride)))
                         (cond
                           ((eof-object? x)
                            (sleep 5)
                            (isa-debug-exit 2))
                           (else
                            (unless (= read-size (bytevector-length x))
                              (log/error "Wrong size of data returned: " (bytevector-length x)
                                         " instead of " read-size)
                              (isa-debug-exit 3))
                            (when (zero? (mod bytes (* 10 1024 1024)))
                              (log/info "Read " (/ (* sector sector-size) (* 1024 1024.0))
                                        " MB")))))))

                   (log/info "Tests ran okay")
                   (sleep 2)
                   (isa-debug-exit 0))))))]

         [(or 'no-device ('atapi . _))
          #f]

         [x
          (log/warn "No driver:" x)])])))

(log/info "Destructive ATA test starting in 3 red seconds...")
(sleep 3)

(log/info "Scanning for IDE/AHCI devices...")
(for-each (lambda (dev)
            (cond
              ((probe·pci·ide? dev)
               (log/info "IDE: " dev)
               (let ((controller (make-ata-controller)))
                 (spawn-fiber (lambda () (ata-manager controller)))
                 (spawn-fiber (lambda () (driver·pci·ide dev controller)))))
              ((probe·pci·ahci? dev)
               (log/info "AHCI: " dev)
               (let ((controller (make-ata-controller)))
                 (spawn-fiber (lambda () (ata-manager controller)))
                 (spawn-fiber (lambda () (driver·pci·ahci dev controller)))))))
          devs)

(sleep (* 60 5))
(log/error "TIMEOUT!!!")
(sleep 1)
(isa-debug-exit 1)
