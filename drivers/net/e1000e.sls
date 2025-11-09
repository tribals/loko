;; -*- mode: scheme; coding: utf-8 -*-
;; SPDX-License-Identifier: EUPL-1.2+
;; Copyright © 2025 Vadym Kochan
#!r6rs

;;; Intel 8257XXX Gigabit Ethernet Controller driver

(library (loko drivers net e1000e)
  (export
    probe·pci·e1000e?
    driver·pci·e1000e)
  (import
    (rnrs (6))
    (loko match)
    (loko drivers net)
    (loko drivers pci)
    (loko drivers utils)
    (loko system fibers)
    (loko system unsafe)
    (loko system unsafe cache)
    (loko system logging)
    (only (loko system $host) enable-irq wait-irq-operation
          dma-allocate dma-free))

(define (µsleep µs) (sleep (/ µs 1e6)))

(define (msleep ms) (sleep (/ ms 1e3)))

(define (fxtest n1 n2)
  (not (eqv? 0 (fxand n1 n2))))

(define (log/x severity x*)
  (send-log severity
            (call-with-string-output-port
              (lambda (p)
                (for-each (lambda (x) (display x p)) x*)))
            'SUBSYSTEM 'usb-ehci))

(define (log/info . x*)
  (log/x INFO x*))

(define (log/debug . x*)
  (log/x DEBUG x*))

(define CTRL-LRST            #x00000008) ;; Link reset
(define CTRL-ASDE            #x00000020) ;; Auto-speed detection
(define CTRL-SLU             #x00000040) ;; Set link up
(define CTRL-FRCSPD          #x00000800) ;; Force speed
(define CTRL-FRCDPLX         #x00001000) ;; Force duplex
(define CTRL-RST             #x04000000) ;; Device reset
(define CTRL-PHY-RST         #x80000000) ;; PHY reset

(define RESET-DELAY-MS 20)

(define (CTRL-ref regs)
  (get-mem-u32 regs))

(define (CTRL-set! regs val)
  (put-mem-u32 regs val))

(define (IMC-set! regs val)
  (put-mem-u32 (fx+ regs #xD8) val))

(define STATUS-LU #x00000002)  ;; Link up

(define (STATUS-ref regs)
  (get-mem-u32 (fx+ regs #x8)))

(define (RAH-n-offset n)
  (cond ((fx<=? n 15) (fx+ #x05404 (fx* n 8)))
        (else         (fx+ #x054E4 (fx* (fx- n 16) 8)))))

(define (RAH-n-ref regs n)
  (get-mem-u32 (fx+ regs (RAH-n-offset n))))

(define (RAL-n-offset n)
  (cond ((fx<=? n 15) (fx+ #x05400 (fx* n 8)))
        (else         (fx+ #x054E0 (fx* (fx- n 16) 8)))))

(define (RAL-n-ref regs n)
  (get-mem-u32 (fx+ regs (RAL-n-offset n))))

(define (ICR-ref regs)
  (get-mem-u32 (fx+ regs #xC0)))

(define (ICR-set! regs val)
  (put-mem-u32 (fx+ regs #xC0) val))

(define IRQ-TXDW		#x00000001)      ;; Transmit descriptor done
(define IRQ-TXQE		#x00000002)      ;; Transmit queue empty
(define IRQ-LSC                 #x00000004)      ;; Link status change
(define IRQ-RXDMT0              #x00000010)      ;; Receive queue low
(define IRQ-RXO                 #x00000040)      ;; Receive overrun
(define IRQ-RXT0		#x00000080)      ;; Receive timer

(define (IMS-ref regs)
  (get-mem-u32 (fx+ regs #xD0)))

(define (IMS-set! regs val)
  (put-mem-u32 (fx+ regs #xD0) val))

(define (RCTL-ref regs)
  (get-mem-u32 (fx+ regs #x00100)))

(define (RCTL-set! regs val)
  (put-mem-u32 (fx+ regs #x00100) val))

(define RCTL-EN                 #x00000002)     ;; Receive enable
(define RCTL-UPE                #x00000008)     ;; Unicast promiscuous mode
(define RCTL-MPE                #x00000010)     ;; Multicast promiscuous
(define RCTL-BAM                #x00008000)     ;; Broadcast accept mode
(define RCTL-SECRC              #x04000000)     ;; Strip CRC

(define (RCTL-BSIZE ext size)
  (fxior (fxarithmetic-shift-left size 16) (fxarithmetic-shift-left ext 25)))

(define RCTL-BSIZE-2048	(RCTL-BSIZE 0 0))
(define RCTL-BSIZE-MASK (RCTL-BSIZE 1 3))

(define (TCTL-ref regs)
  (get-mem-u32 (fx+ regs #x00400)))

(define (TCTL-set! regs val)
  (put-mem-u32 (fx+ regs #x00400) val))

(define TCTL-EN                 #x00000002)        ;; Transmit enable
(define TCTL-PSP		#x00000008)        ;; Pad short packets
(define (TCTL-CT x)             (fxarithmetic-shift-left x 4)) ;; Collision threshold
(define TCTL-CT-DEFAULT         (TCTL-CT #x0f))
(define TCTL-CT-MASK            (TCTL-CT #xff))
(define (TCTL-COLD x)           (fxarithmetic-shift-left x 12)) ;; Collision distance
(define TCTL-COLD-DEFAULT       (TCTL-COLD #x040))
(define TCTL-COLD-MASK          (TCTL-COLD #x3ff))

;; Packet Buffer Allocation
(define PBA #x01000)

;; Packet Buffer Size
(define PBS #x01008)

;; Receive packet buffer size
(define RXPBS #x02404)
(define RXPBS-I210       #x000000a2)    ;; I210 power-up default

;; Receive Descriptor register block
(define RD #x02800)

;; Future Extended NVM register 11
(define FEXTNVM11       #x05bbc)
(define FEXTNVM11-DISABLE-MULR-FIX   #x00002000)

(define (FEXTNVM11-ref regs)
  (get-mem-u32 (fx+ regs FEXTNVM11)))

(define (FEXTNVM11-set! regs val)
  (put-mem-u32 (fx+ regs FEXTNVM11) val))

;; Number of receive descriptors
;;
;; Minimum value is 8, since the descriptor ring length must be a
;; multiple of 128.
(define NUM-RX-DESC 16)

;; Receive descriptor ring fill level
(define RX-FILL 8)

;; Receive buffer length
(define RX-MAX-LEN 2048)

;; Transmit packet buffer size
(define TXPBS #x03404)
(define TXPBS-I210      #x04000014)     ;; I210 power-up default

;; Transmit Descriptor register block
(define TD #x03800)

;; Number of transmit descriptors
;;
;; Descriptor ring length must be a multiple of 16.  ICH8/9/10
;; requires a minimum of 16 TX descriptors.
;;
(define NUM-TX-DESC 16)

;; Transmit descriptor ring maximum fill level
(define TX-FILL (fx- NUM-TX-DESC 1))

(define-mem Packet-descriptor (endianness little)
  (u32 DESC-base-address-low-ref DESC-base-address-low-set!)
  (u32 DESC-base-address-high-ref DESC-base-address-high-set!)
  (u16 DESC-length-ref DESC-length-set!)
  (u8  DESC-flags-ref DESC-flags-set!)
  (u8  DESC-command-ref DESC-command-set!)
  (u32 DESC-status-ref DESC-status-set!))

;; Descriptor type
(define (DESC-FL-DTYP dtyp) (fxarithmetic-shift-left dtyp 4))
(define DESC-FL-DTYP-DATA (DESC-FL-DTYP #x03))

;; Descriptor extension
(define DESC-CMD-DEXT #x20)

;; Report status
(define DESC-CMD-RS #x08)

;; Insert frame checksum (CRC)
(define DESC-CMD-IFCS #x02)

;; End of packet
(define DESC-CMD-EOP #x01)

;; Descriptor done
(define DESC-STATUS-DD #x00000001)

;; Receive error
(define DESC-STATUS-RXE #x00000100)

;; Payload length
(define (DESC-STATUS-PAYLEN len) (fxarithmetic-shift-left len 14))

(define-mem Ring-descriptor (endianness little)
  (u32 RING-base-address-low-ref RING-base-address-low-set!)
  (u32 RING-base-address-high-ref RING-base-address-high-set!)
  (u32 RING-length-ref RING-length-set!)
  (u32)
  (u32 RING-head-ref RING-head-set!)
  (u32)
  (u32 RING-tail-ref RING-tail-set!)
  (u32)
  (u32)
  (u32)
  (u32 RING-control-ref RING-control-set!))

(define xDCTL-ENABLE    #x02000000)      ;; Queue enable

;; Maximum time to wait for queue disable, in milliseconds
(define DISABLE-MAX-WAIT-MS 100)

(define (disable-interrupts regs)
  (IMC-set! regs #xFFFFFFFF)
  (STATUS-ref regs))

(define (enable-interrupts regs)
  (IMS-set! regs (fxior IRQ-TXDW IRQ-LSC IRQ-RXT0)))

(define (get-mac-address regs)
  (let ((mac (make-bytevector 6))
        (hi (RAH-n-ref regs 0))
        (lo (RAL-n-ref regs 0)))
    (do ((i 0 (fx+ i 1))) ((fx=? i 4))
      (bytevector-u8-set! mac i (fxand #xFF (fxarithmetic-shift-right lo (fx* i 8)))))
    (do ((i 0 (fx+ i 1))) ((fx=? i 2))
      (bytevector-u8-set! mac (fx+ i 4) (fxand #xFF (fxarithmetic-shift-right hi (fx* i 8)))))
    mac))

(define-record-type ring
  (fields regs descs length (mutable produced) (mutable consumed) (mutable pending)))

(define (ring-init ring)
  (let ((regs (ring-regs ring)))
    (RING-base-address-low-set! regs (fxand #xFFFFFFFF (ring-descs ring)))
    (RING-base-address-high-set! regs (fxarithmetic-shift-right (ring-descs ring) 32))
    (RING-length-set! regs (ring-length ring))
    (RING-head-set! regs 0)
    (RING-tail-set! regs 0)
    (let ((dctl (RING-control-ref regs)))
      (memory-fence)
      (RING-control-set! regs (fxior dctl xDCTL-ENABLE)))))

(define (make-tx-ring regs num)
  (let* ((dsize (Packet-descriptor 'get-size))
         (len (fx* num dsize))
         (descs (dma-allocate len #xFFFFFFF0)))
    (do ((i 0 (fx+ i 1))) ((fx=? i num))
      (let ([addr (fx+ descs (fx* i dsize))])
        (DESC-base-address-low-set! addr 0)
        (DESC-base-address-high-set! addr 0)
        (DESC-length-set! addr 0)
        (DESC-flags-set! addr 0)
        (DESC-command-set! addr 0)
        (DESC-status-set! addr 0)))
    (make-ring (fx+ regs TD) descs len 0 0 '())))

(define (ring-get-next-rx-desc! ring)
  (let ([rxi (mod (ring-produced ring) NUM-RX-DESC)])
    (ring-produced-set! ring (fx+ (ring-produced ring) 1))
    (values rxi (ring-desc-ref ring rxi)) ))

(define (ring-rx-tail ring)
  (mod (ring-produced ring) NUM-RX-DESC) )

(define (ring-rx-refill! ring)
  (define MTU 1900)
  (let loop ([refill? (fx<? (fx- (ring-produced ring) (ring-consumed ring)) RX-FILL)])
    (cond [refill?
           (let* ([&buf (dma-allocate MTU #xFFFFFFF0)])
             (let-values ([(rxi rxd) (ring-get-next-rx-desc! ring)])
               (vector-set! (ring-pending ring) rxi &buf)
               (DESC-base-address-low-set! rxd (fxand #xFFFFFFFF &buf))
               (DESC-base-address-high-set! rxd (fxarithmetic-shift-right &buf 32))
               (DESC-status-set! rxd 0))
             (loop (fx<? (fx- (ring-produced ring) (ring-consumed ring)) RX-FILL))) ]
          [else
           (store-fence)
           (RING-tail-set! (ring-regs ring) (ring-rx-tail ring)) ])))

(define (make-rx-ring regs num)
  (let* ((dsize (Packet-descriptor 'get-size))
         (len (fx* num dsize))
         (descs (dma-allocate len #xFFFFFFF0)))
    (do ((i 0 (fx+ i 1))) ((fx=? i num))
      (let ([addr (fx+ descs (fx* i dsize))])
        (DESC-base-address-low-set! addr 0)
        (DESC-base-address-high-set! addr 0)
        (DESC-length-set! addr 0)
        (DESC-flags-set! addr 0)
        (DESC-command-set! addr 0)
        (DESC-status-set! addr 0)))
    (make-ring (fx+ regs RD) descs len 0 0 (make-vector num))))

(define (reset-hw regs flags)
  (disable-interrupts regs)

  (let* ((ctrl (CTRL-ref regs))
         (status (STATUS-ref regs)))
    ;; reset MAC
    (CTRL-set! regs (fxior ctrl CTRL-RST))
    (msleep RESET-DELAY-MS)

    (set! ctrl (fxior ctrl CTRL-ASDE))
    (set! ctrl (fxior ctrl CTRL-SLU))
    (set! ctrl (fxand ctrl (fxnot (fxior CTRL-LRST CTRL-FRCSPD CTRL-FRCDPLX))))
    (CTRL-set! regs ctrl)
    (msleep RESET-DELAY-MS)

    (let ([status (STATUS-ref regs)])
      ;; do not reset PHY if:
      ;;   1) Link is UP
      ;;   2) Phy reset is not broken
      (when (and (not (fxtest status STATUS-LU))
                 (not (memv 'no-phy-reset flags)))
        (CTRL-set! regs (fxior ctrl CTRL-RST CTRL-PHY-RST))
        (msleep RESET-DELAY-MS)
        (CTRL-set! regs ctrl)
        (STATUS-ref regs)))))

(define (open-hw regs tx-ring rx-ring flags)
  (when (memv 'reset-may-hang flags)
    (let* ([fextnvm11 (FEXTNVM11-ref regs)]
           [fextnvm11 (fxior fextnvm11 FEXTNVM11-DISABLE-MULR-FIX)])
      (FEXTNVM11-set! regs fextnvm11)))

  (ring-init tx-ring)
  (ring-init rx-ring)
  ;; enable transmitter
  (let* ((tctl (TCTL-ref regs))
         (tctl (fxand tctl (fxnot (fxior TCTL-CT-MASK TCTL-COLD-MASK))))
         (tctl (fxior tctl TCTL-EN TCTL-PSP TCTL-CT-DEFAULT TCTL-COLD-DEFAULT)))
    (TCTL-set! regs tctl))
  ;; enable receiver
  (let* ([rctl (RCTL-ref regs)]
         [rctl (fxand rctl (fxnot RCTL-BSIZE-MASK))]
         [rctl (fxior rctl RCTL-EN RCTL-UPE RCTL-MPE RCTL-BAM RCTL-BSIZE-2048 RCTL-SECRC)])
    (RCTL-set! regs rctl))
  (ring-rx-refill! rx-ring)
  (enable-interrupts regs))

(define (netpkt-ok? pkt)
  (and (fx<=? (length (netpkt-bufs pkt)) NUM-TX-DESC)
       (fx<=? (netpkt-length pkt) #x3fff)
       (for-all (lambda (buf)
                  (let ((addr (car buf)) (len (cdr buf)))
                    ;; Completely within 32-bit address space and not
                    ;; too long.
                    (and (fx=? addr (fxbit-field addr 0 32))
                         (fx=? (fx+ addr len) (fxbit-field (fx+ addr len) 0 32))
                         (fx=? len (bitwise-bit-field len 0 14)))))
                (netpkt-bufs pkt))))

;; Check if the netpkt follows our rules. If it doesn't then we need
;; to allocate a new netpkt and copy the data into it. The caller must
;; then use the return value and not the value given as an argument.
(define (netpkt-fixup! pkt)
  (if (netpkt-ok? pkt)
      pkt
      (let ((new-pkt (netpkt-copy pkt #xFFFFFFF0)))
        (netpkt-free! pkt)
        new-pkt)))

(define (ring-pkt-enqueue! ring pkt)
  (ring-pending-set! ring (append (ring-pending ring) (list pkt))) )

(define (ring-pkt-dequeue! ring)
  (let ([pkt (car (ring-pending ring))])
    (ring-pending-set! ring (cdr (ring-pending ring)))
    pkt))

(define (ring-desc-ref ring i)
  (fx+ (ring-descs ring) (fx* i (Packet-descriptor 'get-size))) )

(define (ring-has-free-tx-desc? ring)
  (fx<? (fx- (ring-produced ring) (ring-consumed ring))
         TX-FILL))

(define (ring-get-next-tx-desc! ring)
  (let ([txi (mod (ring-produced ring) NUM-TX-DESC)])
    (ring-produced-set! ring (fx+ (ring-produced ring) 1))
    (ring-desc-ref ring txi) ))

(define (ring-tx-tail ring)
  (mod (ring-produced ring) NUM-TX-DESC) )

(define (ring-clean-tx-descs ring)
  (let loop ([done? (fx=? (ring-consumed ring) (ring-produced ring))])
    (when (not done?)
      (let* ([txi (mod (ring-consumed ring) NUM-TX-DESC)]
             [txd (ring-desc-ref ring txi)])
        (cond [(fxtest (DESC-status-ref txd) DESC-STATUS-DD)
               (ring-consumed-set! ring (fx+ (ring-consumed ring) 1))
               (when (fxtest (DESC-command-ref txd) DESC-CMD-EOP)
                 (netpkt-free! (ring-pkt-dequeue! ring))) ]
              [else (loop 'done)]))
      (loop (fx=? (ring-consumed ring) (ring-produced ring))))))

(define (send-pkt! pkt ring)
  (let ([pkt (netpkt-fixup! pkt)])
    (do ([bufs (netpkt-bufs pkt) (cdr bufs)])
        ((null? bufs))
      (let ([txd (ring-get-next-tx-desc! ring)]
            [cmd (fxior DESC-CMD-RS DESC-CMD-IFCS (if (fx=? (length bufs) 1)
                                                      DESC-CMD-EOP
                                                      0))]
            [buf (car bufs)])
        (DESC-base-address-low-set! txd (fxand #xFFFFFFFF (car buf)))
        (DESC-base-address-high-set! txd (fxarithmetic-shift-right (car buf) 32))
        (DESC-length-set! txd (cdr buf))
        (DESC-flags-set! txd 0)
        (DESC-command-set! txd cmd)
        (DESC-status-set! txd 0) ))
    (store-fence)
    (RING-tail-set! (ring-regs ring) (ring-tx-tail ring))
    (ring-pkt-enqueue! ring pkt) ))

(define (receive-pkt! ring)
  (cond [(not (fx=? (ring-consumed ring) (ring-produced ring)))
         (let* ([rxi (mod (ring-consumed ring) NUM-RX-DESC)]
                [rxd (ring-desc-ref ring rxi)])
           (cond [(fxtest (DESC-status-ref rxd) DESC-STATUS-DD)
                  (let ([&buf (vector-ref (ring-pending ring) rxi)]
                        [len (DESC-length-ref rxd)])
                    (ring-consumed-set! ring (fx+ (ring-consumed ring) 1))
                    (vector-set! (ring-pending ring) rxi #f)
                    (make-netpkt #f (list &buf) (list (cons &buf len)))) ]
                 [else #f])) ]
        [else #f]))

(define (driver·e1000e regs size irq iface flags)
  (disable-interrupts regs)
  (reset-hw regs flags)
  (let ((mac (get-mac-address regs)))
    (spawn-fiber
      (lambda ()
        (let loop ()
          (match (get-message (iface-ctrl-ch iface))
            [('hwaddr? . (? channel? resp-ch))
             (put-message resp-ch (bytevector-copy mac))])
          (loop))))
  (let ([tx-ring (make-tx-ring regs NUM-TX-DESC)]
        [rx-ring (make-rx-ring regs NUM-RX-DESC)])
    (define irq-token (enable-irq irq))
    (open-hw regs tx-ring rx-ring flags)
    ;;(log/info "XXX e1000e: status=#b" (number->string (STATUS-ref regs) 2))
    (let loop ([rx-pkt #f])
      (let ((has-free-tx? (ring-has-free-tx-desc? tx-ring)))
        (match (perform-operation
                (choice-operation
                 (wrap-operation (wait-irq-operation irq-token) (lambda _ 'irq))
                 (if (not rx-pkt)
                     (choice-operation)
                     (wrap-operation (put-operation (iface-rx-ch iface) rx-pkt)
                                     (lambda _ 'rx-ack)))
                 ;; If we have a free tx descriptor then we can accept
                 ;; a packet to transmit
                 (if has-free-tx?
                     (wrap-operation (get-operation (iface-tx-ch iface))
                                     (lambda (x) (cons 'tx x)))
                     (choice-operation))))

          ['irq
           (let ([icr (ICR-ref regs)]
                 [rx-pkt #f])
             (when (not (fx=? icr 0))
               (when (fxtest icr IRQ-TXDW)
                 (ring-clean-tx-descs tx-ring))
               (when (fxtest icr (fxior IRQ-RXT0 IRQ-RXO))
                 (set! rx-pkt (receive-pkt! rx-ring))
               (ring-rx-refill! rx-ring) ))
             (loop rx-pkt)) ]

          ['rx-ack
           (let ([rx-pkt (receive-pkt! rx-ring)])
             (loop rx-pkt))]

          [('tx . pkt)
           (send-pkt! pkt tx-ring)
           (loop rx-pkt) ]))))))

(define (probe·pci·e1000e? dev)
  (and (eqv? (pcidev-vendor-id dev) #x8086)
       (memv (pcidev-device-id dev) '(#x10D3 ;; 82574L
                                      #x1502 ;; 82579LM
                                      #x15D6 ;; I219-V
                                     ))))

(define (e1000e-dev-flags dev)
  (case (pcidev-device-id dev)
    ((#x1502) '(no-phy-reset))
    ((#x15D6) '(no-phy-reset reset-may-hang))
    (else '())))

(define (driver·pci·e1000e dev iface)
  (let ([bar (vector-ref (pcidev-BARs dev) 0)])
    (assert (pcibar-mem? bar))
    (pci-put-u8 dev PCI-CFG-COMMAND
                (fxand (fxior (fxior PCI-CMD-MEM-SPACE
                                     PCI-CMD-BUS-MASTER)
                              (pci-get-u8 dev PCI-CFG-COMMAND))
                       (fxnot (fxior PCI-CMD-INTERRUPT-DISABLE
                                     PCI-CMD-I/O-SPACE))))
    (driver·e1000e (pcibar-base bar)
                   (pcibar-size bar)
                   (pcidev-irq dev)
                   iface
                   (e1000e-dev-flags dev) )))

)
