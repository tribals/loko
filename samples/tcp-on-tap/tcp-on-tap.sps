;; -*- mode: scheme; coding: utf-8 -*-
;; SPDX-License-Identifier: EUPL-1.2+
;; Copyright © 2019-2026 Gwen Weinholt
#!r6rs

;;; TCP/IP stack on Linux

(import
  (rnrs (6))
  (only (loko) parameterize)
  (loko drivers net)
  (loko drivers net tun)
  (loko net internet)
  (loko net tcp)
  (loko system logging)
  (loko system fibers))

(define (start-networking iface)
  (let* ((ether (make-ether iface))
         (tcp (make-tcp ether)))
    (spawn-fiber (lambda () (net·ethernet·internet-stack ether)))
    (spawn-fiber (lambda () (net·tcp/ip tcp)))
    ;; Add 10.20.30.2/24 as a static address
    (ether-add-address ether #x0a141e02 24)
    ;; Echo server
    (spawn-fiber
     (lambda ()
       (let* ((local-addr (ether-default-ipv4-source ether))
              (local-port 7)
              (telnet-server (tcp-open tcp local-addr local-port '* '* 'passive)))
         (display "You may now connect to 10.20.30.2:7 to access the echo server\n")
         (do () (#f)
           (let-values ([(conn addresses) (tcp-accept telnet-server)])
             (display "Accepting echo server connection from ")
             (write addresses)
             (newline)
             (spawn-fiber
              (lambda ()
                (let ((pi (tcp-conn-input-port conn addresses))
                      (po (tcp-conn-output-port conn addresses #f)))
                  (let lp ()
                    (let ((x (get-bytevector-some pi)))
                      (unless (eof-object? x)
                        (put-bytevector po x)
                        (flush-output-port po)
                        (lp))))
                  (close-port pi)
                  (close-port po)))))))))
    ;; Chargen server
    (spawn-fiber
     (lambda ()
       (let* ((local-addr (ether-default-ipv4-source ether))
              (local-port 19)
              (telnet-server (tcp-open tcp local-addr local-port '* '* 'passive)))
         (display "You may now connect to 10.20.30.2:19 to access the chargen server\n")
         (do () (#f)
           (let-values ([(conn addresses) (tcp-accept telnet-server)])
             (display "Accepting chargen server connection from ")
             (write addresses)
             (newline)
             (spawn-fiber
              (lambda ()
                (let ((po (tcp-conn-output-port conn addresses #f)))
                  (let lp ((start 0))
                    (do ((i 0 (fx+ i 1)))
                        ((eqv? i 72)
                         (put-u8 po (char->integer #\linefeed)))
                      (put-u8 po (fx+ 32 (fxmod (fx+ start i) 95))))
                    (lp (fxmod (+ start 1) 95)))
                  (close-port po)))))))))))

(let ((iface (make-iface 'ethernet))
      (devname (if (null? (cdr (command-line)))
                   "tap0"
                   (cadr (command-line)))))
  (display "Opening the TAP interface ")
  (display devname)
  (newline)
  (spawn-fiber (lambda ()
                 (start-networking iface)))
  (spawn-fiber (lambda ()
                 (driver·kernel·tun devname iface))))

(current-log-callback
 (lambda (e)
   (display "[")
   (display (cdr (assq 'SEVERITY e)))
   (display "] ")
   (display (cdr (assq 'MESSAGE e)))
   (newline)))

(let lp ()
  (sleep 0.1)
  (lp))
