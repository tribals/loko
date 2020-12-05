;; -*- mode: scheme; coding: utf-8 -*-
;; Copyright © 2019, 2020 Göran Weinholt <goran@weinholt.se>
;; SPDX-License-Identifier: AGPL-3.0-or-later
#!r6rs

;;; USB Human Interface Device (HID) driver

(library (loko drivers usb hid)
  (export
    probe·usb·hid?
    driver·usb·hid)
  (import
    (rnrs (6))
    (loko system fibers)
    (loko system logging)
    (loko drivers usb core)
    (loko drivers usb hid-parser))

(define (log/x severity x*)
  (send-log severity
            (call-with-string-output-port
              (lambda (p)
                (for-each (lambda (x) (display x p)) x*)))
            'SUBSYSTEM 'usb-hid))

(define (log/debug . x*)
  (log/x DEBUG x*))

;; bRequest values
(define GET_REPORT   #x01)
(define GET_IDLE     #x02)
(define GET_PROTOCOL #x03)
(define SET_REPORT   #x09)
(define SET_IDLE     #x0A)
(define SET_PROTOCOL #x0B)

;; Report types (wValue). Set the low byte to the report ID, or 0 if
;; unused.
(define report-type-input #x0100)
(define report-type-output #x0200)
(define report-type-feature #x0300)

(define (intdesc? desc)
  (eqv? (desc-bDescriptorType desc) desctype-INTERFACE))

(define (conf-usb-hid? conf)
  (exists (lambda (desc)
            (and (intdesc? desc)
                 (eqv? #x03 (intdesc-bInterfaceClass desc))))
          conf))

(define (probe·usb·hid? dev)
  (find conf-usb-hid? (usb-device-$configurations dev)))

(define (driver·usb·hid dev)
  (cond
    ((find conf-usb-hid? (usb-device-$configurations dev)) =>
     (lambda (conf)
       (usb-set-configuration dev (cfgdesc-bConfigurationValue (car conf)))
       (usb-hid-driver dev conf)))
    (else #f)))

(define (scan-hid-interfaces dev conf)
  (let lp ((desc* conf)
           (interface #f))
    (if (null? desc*)
        #f
        (let ((desc (car desc*)))
          (cond
            ((eqv? (desc-bDescriptorType desc) desctype-INTERFACE)
             (lp (cdr desc*) desc))

            ((and interface (eqv? (desc-bDescriptorType desc) desctype-HID))
             (let ((interface-number (intdesc-bInterfaceNumber interface)))
               (log/debug "Fetching descriptors for interface " interface-number)
               (do ((i 0 (fx+ i 1)))
                   ((fx=? i (hiddesc-bNumDescriptors desc)))
                 (let ((bv (make-bytevector (hiddesc-wDescriptorLength desc i)))
                       (type (hiddesc-bDescriptorType desc i)))
                   (log/debug "Getting descriptor " i " of type " type)
                   (usb-control-transfer dev #x81 6 #x2200 interface-number bv 100)
                   (log/debug "Descriptor " i ": " bv)
                   (when (eqv? type #x22) ;report descriptor
                     (log/debug (call-with-string-output-port
                                  (lambda (p)
                                    (print-hid-record (parse-hid-report-descriptor bv) p))))))))
             (lp (cdr desc*) #f))

            (else
             (lp (cdr desc*) interface)))))))

(define (usb-hid-driver dev conf)

  (log/debug "USB HID driver started")

  ;; XXX: should return int-desc report-desc ep-desc

  ;; Each interface offers
  (scan-hid-interfaces dev conf)

  ;; FIXME: send Change Protocol
  ;; FIXME: setup an interrupt descriptor

  (do ((i 0 (fx+ i 1)))
      ((fx=? i 50))
    (let ((report-id 0)
          (interface-number 0)
          (bv (make-bytevector 8)))
      (usb-control-transfer dev #b10100001 GET_REPORT
                            (fxior report-type-input report-id)
                            interface-number bv 100)
      (log/debug "HID report: " bv)
      (sleep 1)))

  (log/debug "USB HID driver stopped")

  ))
