;; -*- mode: scheme; coding: utf-8 -*-
;; Copyright © 2019, 2020 Göran Weinholt <goran@weinholt.se>
;; SPDX-License-Identifier: MIT
#!r6rs

;;; Initialize USB controllers and list devices as they appear

(import
  (rnrs (6))
  (loko match)
  (loko system fibers)
  (loko system logging)
  (loko drivers pci)
  ;;(loko drivers storage)
  (loko drivers usb core)
  (loko drivers usb hid)
  ;;(loko drivers usb mass-storage)
  (loko drivers usb uhci))

(define logch (make-channel))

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
       (display "<" p)
       (display severity p)
       (display ">" p)
       (when subsys
         (display "[" p)
         (display subsys p)
         (display "] " p))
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

(define (logprint severity . x*)
  (send-log severity
            (call-with-string-output-port
              (lambda (p)
                (for-each (lambda (x) (display x p)) x*)))))

(define (manage-usb-hci controller)
  (let lp ()
    (match (get-message (usb-controller-notify-channel controller))
      [('new-device . usbdev)
       (logprint DEBUG "Fetching descriptors...")
       ;; Fetch all descriptors from the hardware and cache them
       ;; on the usb-device record
       ;;(usb-fetch-descriptors usbdev)

       ;; At this point we should find a driver for the device and
       ;; spawn a fiber to handle it.
       (logprint INFO
                 (call-with-string-output-port
                   (lambda (p)
                     (print-usb-descriptor (usb-get-device-descriptor usbdev) p)
                     (for-each (lambda (cfgdesc*)
                                 (for-each (lambda (desc)
                                             (print-usb-descriptor desc p))
                                           cfgdesc*))
                               (usb-device-$configurations usbdev))
                     (write usbdev p))))
       (cond
         #;
         ((probe·usb·mass-storage? usbdev)
          (let ((storage (make-storage-device "usb" 512)))
            (spawn-fiber
             (lambda ()
               (driver·usb·mass-storage usbdev storage)))))

         ((probe·usb·hid? usbdev)
          (spawn-fiber
           (lambda ()
             (driver·usb·hid usbdev))))
         )])
    (lp)))

(send-log INFO "Scanning the PCI bus")
(for-each
 (lambda (dev)
   (when (probe·pci·uhci? dev)
     (logprint INFO "Found UHCI controller: " dev)
     (spawn-fiber
      (lambda ()
        (let ((controller (make-usb-controller)))
          (spawn-fiber (lambda () (manage-usb-hci controller)))
          (driver·pci·uhci dev controller))))))
 (pci-scan-bus #f))

(send-log INFO "Waiting for USB devices")

;; Keep the process alive
(let lp ()
  (sleep 60)
  (lp))
