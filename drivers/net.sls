;; -*- mode: scheme; coding: utf-8 -*-
;; Copyright © 2020 Göran Weinholt <goran@weinholt.se>
;; SPDX-License-Identifier: AGPL-3.0-or-later
#!r6rs

;;; Network interface abstraction

(library (loko drivers net)
  (export
    make-iface
    iface-type
    iface-rx-ch
    iface-tx-ch
    iface-ctrl-ch
    iface-notify-ch

    make-netpkt netpkt?
    netpkt-header
    netpkt-addrs
    netpkt-bufs
    netpkt-length
    netpkt-free!)
  (import
    (rnrs (6))
    (loko system fibers)
    (only (loko system $host) dma-free))

;; A network interface's with its channels.
(define-record-type iface
  (sealed #t)
  (fields type
          rx-ch                         ;receive netpkts
          tx-ch                         ;transmit netpkts
          ctrl-ch                       ;control to the device
          notify-ch)                    ;info from the device
  (protocol
   (lambda (p)
     (lambda (type)
       (p type (make-channel) (make-channel)
          (make-channel) (make-channel))))))

;; Represents a packet as a chain of buffers in physical memory. The
;; first buffer should be the start of the link-layer header.
(define-record-type netpkt
  (sealed #t)
  (fields header                        ;offloading stuff
          addrs                         ;addresses for dma-free
          bufs)                         ;((addr . len) ...)
  (protocol
   (lambda (p)
     (lambda (header addrs bufs)
       (assert (for-all fixnum? addrs))
       (assert (for-all (lambda (x)
                          (and (pair? x)
                               (fixnum? (car x))
                               (fixnum? (cdr x))
                               (fx<=? 0 (cdr x) 65535)))
                        bufs))
       (p header addrs bufs)))))

(define (netpkt-length pkt)
  (let lp ((bufs (netpkt-bufs pkt))
           (len 0))
    (if (null? bufs)
        len
        (lp (cdr bufs) (fx+ (cdar bufs) len)))))

;; Free a netpkt. If you get a packet from an rx-ch then you're
;; responsible for freeing it. If you put a packet on a tx-ch then the
;; driver is reponsible for freeing it.
(define (netpkt-free! pkt)
  (for-each dma-free (netpkt-addrs pkt))))
