;; -*- mode: scheme; coding: utf-8 -*-
;; SPDX-License-Identifier: EUPL-1.2+
;; Copyright © 2019, 2020 Gwen Weinholt
;; Copyright © 2025 Vadym Kochan
#!r6rs

;;; Enhanced Host Controller Interface (EHCI)
;;;
;;; TODO: Companion HCs support
;;; TODO: Support delayed QH deletion (needed for dma-pool)

(library (loko drivers usb ehci)
  (export
    probe·pci·ehci?
    driver·pci·ehci
    driver·ehci)
  (import
    (rnrs (6))
    (loko match)
    (loko dlists)
    (loko system fibers)
    (loko system logging)
    (loko system unsafe)
    (loko system unsafe cache)
    (only (loko system $host)
          page-size
          enable-irq wait-irq-operation)
    (loko drivers dma)
    (loko drivers pci)
    (loko drivers utils)
    (loko drivers usb core)
    (loko drivers usb hub)
    (struct pack))

(define (log/x severity x*)
  (send-log severity
            (call-with-string-output-port
              (lambda (p)
                (for-each (lambda (x) (display x p)) x*)))
            'SUBSYSTEM 'usb-ehci))

(define (log/debug . x*)
  (log/x DEBUG x*))

(define (log/error . x*)
  (log/x ERROR x*))

(define (log/warn . x*)
  (log/x WARNING x*))

(define (log/info . x*)
  (log/x INFO x*))

(define (fxtest a b) (not (eqv? 0 (fxand a b))))

(define (millisleep ms)
  (sleep (/ ms 1000)))

(define (driver·ehci dev cap-regs regs-size irq controller)
  (define td-pool (make-dma-pool DMA-MASK-32-BIT TD-size 32))
  (define shutdown-cvar (make-cvar))

  ;; Host controller capability registers
  (define-mem ehci-cap-regs (endianness little)
    (u8 CAPLENGTH-ref)
    (u8)
    (u16 HCIVERSION-ref)
    (u32 HCSPARAMS-ref)
    (u32 HCCPARAMS-ref)
    (s61 HCSP-PORTROUTE-ref))

  ;; Host controller operational registers.
  ;; Located at BAR + CAPLENGTH.
  (define-mem ehci-op-regs (endianness little)
    (u32 USBCMD-ref USBCMD-set!)
    (u32 USBSTS-ref USBSTS-set!)
    (u32 USBINTR-ref USBINTR-set!)
    (u32 FRINDEX-ref FRINDEX-set!)
    (u32 CTRLDSSEGMENT-ref CTRLDSSEGMENT-set!)
    (u32 PERIODICLISTBASE-ref PERIODICLISTBASE-set!)
    (u32 ASYNCLISTADDR-ref ASYNCLISTADDR-set!))

  (define USBCMD-Run      #x00000001)
  (define USBCMD-HCReset  #x00000002)
  (define USBCMD-Periodic #x00000010)
  (define USBCMD-Async    #x00000020)

  (define USBSTS-Intr         #x00000001)
  (define USBSTS-IntrErr      #x00000002)
  (define USBSTS-Port         #x00000004)
  (define USBSTS-Rollover     #x00000008)
  (define USBSTS-SysErr       #x00000010)
  (define USBSTS-AsyncAdvance #x00000020)
  (define USBSTS-Halted       #x00001000)
  (define USBSTS-Periodic     #x00004000)
  (define USBSTS-Async        #x00008000)

  (define STS-all-bits #b111111)

  (define (USBSTS-clear! regs)          ;clear all status bits
    (USBSTS-set! regs STS-all-bits))

  (define USBINTR-Enable      #x00000001)

  (define regs (fx+ cap-regs (CAPLENGTH-ref cap-regs)))
  (define ports-num (fxand (HCSPARAMS-ref cap-regs) #x0f))
  (define hccparams (HCCPARAMS-ref cap-regs))
  (define addr64? (fxtest hccparams 1))
  (define power-ctrl? (fxtest hccparams (fxarithmetic-shift-left 1 4)))
  (define ctrl-ds-segment 0)
  (define frame-size (cond [(fxtest (fxarithmetic-shift-right hccparams 1) 1) 2]
                           [else 0]))
  (define frames-num (fxarithmetic-shift-right 1024 frame-size))
  (define &frames #f)
  (define vqueues #f)

  ;; Indices into the vqueues vector
  (define idx-Q1 0)
  (define idx-Q2 1)
  (define idx-Q4 2)
  (define idx-Q8 3)
  (define idx-Q16 4)
  (define idx-Q32 5)
  (define idx-Q64 6)
  (define idx-Q128 7)
  (define idx-Q256 8)
  (define idx-Q512 9)
  (define idx-Q1024 10)
  (define idx-Q2048 11)
  (define idx-Q4096 12)
  (define idx-Qend 13)

  (define &async-qh #f)

  ;; extended capabilities
  (define eecp (fxand (fxarithmetic-shift-right hccparams 8) #xff))

  (define (ConfigFlag-ref)
    (get-mem-u32 (fx+ regs #x40)))

  (define (ConfigFlag-set! v)
    (put-mem-u32 (fx+ regs #x40) v))

  (define ConfigFlag-CF #x00000001)

  (define (PortSCn-ref n)
    (get-mem-u32 (fx+ (fx+ regs #x44) (fx* n 4))))

  (define (PortSCn-set! n v)
    (put-mem-u32 (fx+ (fx+ regs #x44) (fx* n 4)) v))

  ;; Port status and control register
  (define PortSC-Power          #b1000000000000) ;Port power
  (define PortSC-Suspend        #b0000010000000) ;Port suspend
  (define PortSC-Reset          #b0000100000000) ;Port reset
  (define PortSC-Low-Speed      #b0010000000000) ;Low speed device attached
  (define PortSC-Enable-Change  #b0000000001000) ;Enable/disable change
  (define PortSC-Enable         #b0000000000100) ;Enable/disable
  (define PortSC-Connect-Change #b0000000000010) ;Connect status change
  (define PortSC-Connect        #b0000000000001) ;Current connect status
  (define PortSC-R/WC-mask      #b0000000101010) ;Cleared when written as 1

;;; PCI Configuration Registers
  ;; EECP-based
  (define USBLEGSUP      #x00) ;USB Legacy Support Extended Capability
  (define USBLEGCTLSTS   #x04) ;USB Legacy Support Control/Status

  ;; USB Legacy Support Register
  (define USBLEGSUP-HC-OS       #x01000000)  ;HC OS Owned Semaphore
  (define USBLEGSUP-HC-BIOS     #x00010000)  ;HC BIOS Owned Semaphore
  (define USBLEGSUP-NCP-MASK    #x0000ff00)  ;Next EHCI Extended Capability Pointer
  (define USBLEGSUP-CAPID       #x000000ff)  ;Capability ID

  ;;; Hardware (DMA) data structures

  (define Link-Terminate 1)

  ;; Queue Head. 32-byte alignment.
  (define QH-size 68)
  (define QH-address-mask #xFFFFFFE0)
  (define QH-HEAD-mask #xFFFFFFE0)    ;address of next object
  (define QH-HEAD-Q #b10)             ;1=QH, 0=TD
  (define QH-HEAD-T #b01)             ;1=Terminate (address not valid)

  (define (QH-HEAD-terminate! &addr)
    (put-mem-u32 &addr QH-HEAD-T))

  (define (QH-HEAD-link-queue! &addr &queue-physaddr)
    (store-fence)
    (put-mem-u32 &addr (fxior &queue-physaddr QH-HEAD-Q)))
  (define (QH-HEAD-link-queue &addr)
    (let ((x (get-mem-u32 &addr)))
      (and (not (fxzero? (fxand x QH-HEAD-Q)))
           (fxand x QH-HEAD-mask))))

  (define QH-chars/Head #b1000000000000000)

  (define (QH-chars &addr)
    (get-mem-u32 (fx+ &addr 4)))

  (define (QH-chars/Head-set! &addr)
    (put-mem-u32 (fx+ &addr 4) QH-chars/Head))

  (define (QH-chars-set! &addr Address EndPt MaxLen Speed Type)
    (let* ((speed (case Speed ((low) 1) ((high) 2) (else 0)))
           (control? (eqv? Type 'control))
           (chrs Address)
           (chrs (fxior chrs (fxarithmetic-shift-left (fxand EndPt #xF) 8)))
           (chrs (fxior chrs (fxarithmetic-shift-left MaxLen 16)))
           (chrs (fxior chrs (fxarithmetic-shift-left speed 12)))
           (chrs (fxior chrs (if control? #x4000 0)
                             (if (and (fx<? speed 2) control?) #x08000000 0))))
      (put-mem-u32 (fx+ &addr 4) chrs)))

  (define (QH-caps &addr)
    (get-mem-u32 (fx+ &addr 8)))

  (define (QH-caps-set! &addr MaxLen Type Interval tt port)
    (define (split-sched uf)
      (fxarithmetic-shift-left 1 (fx+ uf 8)))

    (define default-split-sched (fxior (split-sched 2)
                                       (split-sched 3)
                                       (split-sched 4)
                                       (split-sched 5)
                                       (split-sched 6)
                                       (split-sched 7)))

    (let* ((intr? (eqv? Type 'interrupt))
           (interval (cond ((and intr? (not (fx=? Interval 0)))
                            (do ((i 0 (fx+ i Interval)) (cap 0))
                                ((fx>=? i 8) cap)
                              (set! cap (fxior cap (fxarithmetic-shift-left 1 i)))))
                           (else 0)))
           (caps (fxarithmetic-shift-left 1 30))
           (caps (fxior caps (if intr? 1 0)))
           (caps (fxior caps interval))
           ;; hub address
           (caps (fxior caps (if tt
                                 (let ((hub (usb-device-address tt)))
                                   (fxarithmetic-shift-left hub 16))
                                 0)))
           ;; device port
           (caps (fxior caps (if tt
                                 (fxarithmetic-shift-left port 23)
                                 0)))
           (caps (fxior caps (if (and tt intr?)
                                 default-split-sched
                                 0))) )
      (put-mem-u32 (fx+ &addr 8) caps)))

  (define QH-ELEMENT-mask #xFFFFFFE0)   ;valid address bits
  (define QH-ELEMENT-T #b01)            ;1=Terminate (no valid queue entries)
  (define (QH-ELEMENT-terminate! &addr)
    (put-mem-u32 (fx+ &addr #x10) QH-ELEMENT-T))
  (define (QH-ELEMENT-link-td! &addr &td-physaddr)
    (store-fence)
    (put-mem-u32 (fx+ &addr #x10) &td-physaddr))
  (define (QH-ELEMENT-td &addr)
    (let ((x (get-mem-u32 (fx+ &addr #x10))))
      (and (fxzero? (fxand x (fxior QH-ELEMENT-T)))
           (bitwise-and x QH-ELEMENT-mask))))
  (define (QH-ELEMENT-done? &addr)
    (fxtest (get-mem-u32 (fx+ &addr #x10)) QH-ELEMENT-T))

  (define QH-status/Halted #b1000000)

  (define (QH-ELEMENT-status &addr)
    (get-mem-u8 (fx+ &addr #x18)))

  (define (QH-ELEMENT-status-set! &addr st)
    (put-mem-u8 (fx+ &addr #x18) st))

  (define (QH-allocate)
    (let ((&qh (dma-allocate QH-size QH-address-mask)))
      (QH-HEAD-terminate! &qh)
      (QH-ELEMENT-terminate! &qh)
      &qh))

  (define (QH-free &qh)
    (dma-free &qh))

  (define (FRAME-ref n)
    (fx+ &frames (fx* n 4)))

  (define (FRAME-terminate! &addr)
    (put-mem-u32 &addr Link-Terminate))

  (define (FRAME-link-queue! n &qh)
    (put-mem-u32 (FRAME-ref n) (fxior &qh QH-HEAD-Q)))

  (define (FRAME-for-each fn)
    (do ((i 0 (fx+ i 1))) ((fx=? i frames-num))
      (fn (FRAME-ref i))))

  (define PID-SETUP #x2D)
  (define PID-OUT   #xE1)
  (define PID-IN    #x69)

  ;; Transfer descriptor. 32-byte alignment.
  (define TD-size 52)
  (define TD-address-mask #xFFFFFFE0)
  (define TD-LINK-T            #b001)         ;1=Terminate (address not valid)
  (define TD-Active            #b10000000)
  (define TD-Halt              #b1000000)
  (define TD-Data-Buffer-Error #b100000)
  (define TD-Transaction-Error #b1000)

  (define (TD-link-td! &addr &next-td)
    (put-mem-u32 &addr &next-td))

  (define (TD-link-terminate! &addr)
    (put-mem-u32 &addr TD-LINK-T)
    (put-mem-u32 (fx+ &addr 4) TD-LINK-T))

  (define (TD-link-td &addr)
    (let ((x (get-mem-u32 &addr)))
      (and (fxzero? (fxand x TD-LINK-T))
           (fxand x TD-address-mask))))

  (define TD-pid-shift 8)

  (define (TD-buffer/low-set! &addr n &ptr)
    (let ((&buf0 (fx+ &addr 12)))
      (put-mem-u32 (fx+ &buf0 (fx* n 4)) &ptr)))

  (define (TD-buffer/high-set! &addr n &ptr)
    (let ((&buf0 (fx+ &addr (fx+ 12 (fx* 4 5)))))
      (put-mem-u32 (fx+ &buf0 (fx* n 4)) &ptr)))

  (define (TD-token-set! &addr active? toggle intr? PID len)
    (let* ((pid (cond ((fx=? PID PID-OUT) 0)
                      ((fx=? PID PID-IN) 1)
                      ((fx=? PID PID-SETUP) 2)
                      (else 0)))
           (tok (fxarithmetic-shift-left (if active? 1 0) 7))
           (intr (if intr? 1 0))
           (tok (fxior tok (fxarithmetic-shift-left toggle 31)))
           (tok (fxior tok (fxarithmetic-shift-left len 16)))
           (tok (fxior tok (fxarithmetic-shift-left intr 15)))
           (tok (fxior tok (fxarithmetic-shift-left 3 10)))
           (tok (fxior tok (fxarithmetic-shift-left pid 8))))
      (put-mem-u32 (fx+ &addr 8) tok)))

  (define (TD-toggle &addr)
    (let ((&tok (fx+ &addr 8)))
      (fxand 1 (fxarithmetic-shift-right (get-mem-u32 &tok) 31))))

  (define (TD-active? &addr)
    (fxtest (get-mem-u32 (fx+ &addr 8)) (fxarithmetic-shift-left 1 7)))

  (define (TD-stalled? &addr)
    (fxtest (get-mem-u32 (fx+ &addr 8)) (fxarithmetic-shift-left 1 6)))

  (define (TD-status-error? &addr)
    (let ((&tok (fx+ &addr 8)))
      (fxtest (get-mem-u32 &tok)
              (fxior TD-Halt TD-Data-Buffer-Error TD-Transaction-Error))))

  (define (TD-transfer-left &addr)
    (let ((&tok (fx+ &addr 8)))
      (fxand (get-mem-u16 (fx+ &tok 2)) #x7FFF)))

  (define (TD-setup! &addr &prev toggle PID len &data)
    (when (fxpositive? &prev) (TD-link-td! &prev &addr))
    (TD-link-terminate! &addr)
    (TD-token-set! &addr 'active toggle 'intr PID len)
    (let loop ((i 0) (&data &data) (len len))
      (when (not (fx=? len 0))
        (let* ((offs (fxand &data (fx- (page-size) 1)))
               (frag-len (fx- (page-size) offs))
               (frag-len (if (fx>? frag-len len) len frag-len)))
          (TD-buffer/low-set! &addr i &data)
          (TD-buffer/high-set! &addr i (fxarithmetic-shift-right &data 32))
          (loop (fx+ i 1) (fx+ &data frag-len) (fx- len frag-len)))))
  )

  (define (TD-allocate)
    (let ((&td (allocate-dma-entry td-pool)))
      (TD-link-terminate! &td)
      &td))

  (define (TD-free &td)
    (free-dma-entry td-pool &td))

  (define (check-addr &addr)
    (let ((seg (fxarithmetic-shift-right &addr 32)))
      (when (not (eqv? seg ctrl-ds-segment))
        (error 'check-addr "Address is not reachable" &addr))))

  (define (stop-controller)
    (let* ((cmd (USBCMD-ref regs))
           (cmd (fxand cmd (fxnot (fxior USBCMD-Run USBCMD-Periodic USBCMD-Async)))) )
      (USBCMD-set! regs cmd))
    (do ((status (USBSTS-ref regs) (USBSTS-ref regs))
         (i 0 (fx+ i 1)) )
        ((or (fx=? i 100) (fxtest status USBSTS-Halted))
         (fxtest status USBSTS-Halted))
      (sleep 0.001)))

  (define (reset-controller)
    (log/debug "Resetting EHCI controller...")

    (USBINTR-set! regs 0)

    ;; Reset and wait for it to complete
    (USBCMD-set! regs USBCMD-HCReset)
    (do ((i 0 (fx+ i 1)))
        ((or (fx=? i 50)
             (fxzero? (fxand USBCMD-HCReset (USBCMD-ref regs)))))
      (sleep 0.001)))

  (define (allocate-frame-list!)
    ;; Allocate addresses for the queue heads pointed to from the
    ;; frame list.
    (set! &frames (dma-allocate (fx* 4 frames-num) (fxand #xFFFFFFFF (fxnot (fx- (page-size) 1)))))
    (check-addr &frames)
    (let ((Q1 (QH-allocate)) ;every 1 uframe
          (Q2 (QH-allocate)) ;every 2 uframe
          (Q4 (QH-allocate)) ;etc
          (Q8 (QH-allocate))
          (Q16 (QH-allocate))
          (Q32 (QH-allocate))
          (Q64 (QH-allocate))
          (Q128 (QH-allocate))
          (Q256 (QH-allocate))
          (Q512 (QH-allocate))
          (Q1024 (QH-allocate))
          (Q2048 (QH-allocate))
          (Q4096 (QH-allocate))
          (Qend (QH-allocate))
          (&td (TD-allocate)))
      (set! vqueues (vector Q1 Q2 Q4 Q8 Q16 Q32 Q64 Q128 Q256 Q512 Q1024 Q2048 Q4096 Qend))

      ;; Set up links between the queues.
      (QH-HEAD-link-queue! Q1 Qend)
      (QH-HEAD-link-queue! Q2 Q1)
      (QH-HEAD-link-queue! Q4 Q2)
      (QH-HEAD-link-queue! Q8 Q4)
      (QH-HEAD-link-queue! Q16 Q8)
      (QH-HEAD-link-queue! Q32 Q16)
      (QH-HEAD-link-queue! Q64 Q32)
      (QH-HEAD-link-queue! Q128 Q64)
      (QH-HEAD-link-queue! Q256 Q128)
      (QH-HEAD-link-queue! Q512 Q256)
      (QH-HEAD-link-queue! Q1024 Q512)
      (QH-HEAD-link-queue! Q2048 Q1024)
      (QH-HEAD-link-queue! Q4096 Q2048)

      (TD-link-terminate! &td)
      (TD-token-set! &td #f 0 'intr 0 0)
      (QH-ELEMENT-link-td! Qend &td)

      (do ((i 0 (fx+ i 1)))
          ((fx=? i frames-num))
        (FRAME-link-queue! i
                         (cond ((fx=? 0 (fxmod i 2)) Q1)
                               ((fx=? 1 (fxmod i 4)) Q2)
                               ((fx=? 3 (fxmod i 8)) Q4)
                               ((fx=? 7 (fxmod i 16)) Q8)
                               ((fx=? 15 (fxmod i 32)) Q16)
                               ((fx=? 31 (fxmod i 64)) Q32)
                               ((fx=? 63 (fxmod i 128)) Q64)
                               ((fx=? 127 (fxmod i 256)) Q128)
                               ((fx=? 255 (fxmod i 512)) Q256)
                               ((fx=? 511 (fxmod i 1024)) Q512)
                               ((fx=? 1023 (fxmod i 2048)) Q1024)
                               ((fx=? 2047 (fxmod i 4096)) Q2048)
                               (else Q4096))))))

  (define (free-frame-list!)
    (when &frames
      (dma-free &frames)
      (set! &frames #f)))

  (define (init-controller)
    (let ((qh (QH-allocate)))
      (QH-chars/Head-set! qh)
      (QH-ELEMENT-status-set! qh QH-status/Halted)
      (QH-HEAD-link-queue! qh qh)
      (ASYNCLISTADDR-set! regs qh)
      (set! ctrl-ds-segment (fxarithmetic-shift-right qh 32))
      (when addr64? (CTRLDSSEGMENT-set! regs ctrl-ds-segment))
      (set! &async-qh qh))
    (allocate-frame-list!)
    (PERIODICLISTBASE-set! regs &frames)

    (USBSTS-clear! regs)

    ;; Run EHCI controller
    (let* ((cmd (USBCMD-ref regs))
           (flmask (fxarithmetic-shift-left 3 2))
           (cmd (fxand cmd (fxnot flmask)))
           (cmd (fxior cmd USBCMD-Run USBCMD-Periodic USBCMD-Async
                       (fxarithmetic-shift-left frame-size 2))))
      (USBCMD-set! regs cmd))
    (ConfigFlag-set! ConfigFlag-CF)
    (USBINTR-set! regs USBINTR-Enable))


  (define (uninit-controller)
    (log/debug "Stopping EHCI controller...")

    (USBCMD-set! regs 0))

  (define (cleanup)
    (uninit-controller)
    (sleep 0.001)
    (free-frame-list!)
    (free-dma-pool td-pool))

  ;;; Pipes

  (define (schedule-async-qh &qh)
    (QH-HEAD-link-queue! &qh (QH-HEAD-link-queue &async-qh))
    (QH-HEAD-link-queue! &async-qh &qh))

  (define (delete-async-qh &qh)
    (let loop ((&prev &async-qh))
      (cond ((fx=? (QH-HEAD-link-queue &prev) &qh)
             (QH-HEAD-link-queue! &prev (QH-HEAD-link-queue &qh)))
            (else
             (loop (QH-HEAD-link-queue &prev))))))

  (define (schedule-periodic-qh &new-qh interval)
    (define (qh-by-interval)
      (let loop ((i 0))
        (cond ((fx=? i (vector-length vqueues)) idx-Q4096)
              ((fx<? interval (fxarithmetic-shift-left 1 i)) (if (fxpositive? i) (fx- i 1) 0))
              (else (loop (fx+ i 1))))))

    ;; Queue heads before are:  &A       -> &C
    ;; Afterwards they are:     &A -> &B -> &C
    (let* ((&A (vector-ref vqueues (qh-by-interval)))
           (&B &new-qh)
           (&C (QH-HEAD-link-queue &A)))
      (assert &C)
      (QH-HEAD-link-queue! &B &C)
      (QH-HEAD-link-queue! &A &B)))

  (define (delete-periodic-qh &qh)
    ;; Scan the schedule and remove &qh.
    ;; Queue heads before are:  &A -> &B -> &C
    ;; Afterwards they are:     &A       -> &C
    (assert (not (QH-ELEMENT-td &qh)))
    (let lp ((&A (vector-ref vqueues idx-Q4096)))
      (cond ((QH-HEAD-link-queue &A) =>
             (lambda (&B)
               (if (fx=? &B &qh)
                   (cond ((QH-HEAD-link-queue &B) =>
                          (lambda (&C)
                            (QH-HEAD-link-queue! &A &C)))
                         (else
                          (QH-HEAD-terminate! &A)))
                   (lp &B))))
            (else
             (assertion-violation 'schedule-delete-qh
                                  "Queue head not in schedule" &qh)))))

  (define *interrupt-cvar* (make-cvar))

  ;; Each pipe gets a queue head inserted in the schedule. They manage
  ;; the element pointer of the queue head and insert transfer
  ;; descriptors there.

  (define (interrupt-in-pipe-task dev speed pipe &qh)
    (define epdesc (usb-pipe-descriptor pipe))
    (define pipe-ch (usb-pipe-channel pipe))
    (define endpoint (epdesc-bEndpointAddress epdesc))
    (define interval (let* ((interval (epdesc-bInterval epdesc))
                            (interval (min (max 1 interval) 16)))
                       (case speed
                         ((low full) (fxarithmetic-shift-left interval 3))
                         (else (fxarithmetic-shift-left 1 (fx- interval 1))))))
    (define max-packet-size (epdesc-wMaxPacketSize epdesc))
    (define num-tds 16)
    (log/debug "Starting interrupt IN pipe task for endpoint " endpoint)
    (assert (even? num-tds))
    (let-values ([(&tdv &datav toggle)
                  (let lp ((i 0) (&td* '()) (&data* '()) (toggle 0))
                    (cond ((fx=? i num-tds)
                           (values (list->vector &td*) (list->vector &data*) toggle))
                          (else
                           ;; FIXME: use a better allocator for the buffers
                           (let* ((&td (TD-allocate))
                                  (len max-packet-size)
                                  (&data (dma-allocate len #xFFFFFFE0)))
                             (TD-setup! &td 0 toggle PID-IN len &data)
                             (when (not (null? &td*))
                               (TD-link-td! &td (car &td*)))
                             (lp (fx+ i 1) (cons &td &td*) (cons &data &data*) (fxxor toggle 1) )))))])

      (define (cleanup)
        ;; Remove the queue head from the schedule and
        ;; deallocate everything.
        (QH-ELEMENT-terminate! &qh)
        (delete-periodic-qh &qh)
        (store-fence)
        (sleep 0.002)
        (QH-free &qh)
        (vector-for-each TD-free &tdv)
        (vector-for-each dma-free &datav))

      (guard (exn ((serious-condition? exn) (cleanup) (raise exn)))
        (schedule-periodic-qh &qh interval)
        (let lp ((i 0) (toggle toggle))
          (define &td (vector-ref &tdv i))
          (define &data (vector-ref &datav i))
          (define close? #f)
          (when (and (not (QH-ELEMENT-td &qh)) (TD-active? &td))
            (QH-ELEMENT-link-td! &qh &td))
          (let poll ()
            (match (perform-operation
                     (choice-operation
                       (wrap-operation (wait-operation *interrupt-cvar*) (lambda _ 'irq))
                       (wrap-operation (usb-pipe-close-operation pipe) (lambda _ 'close))))
              ['irq (when (TD-active? &td) (poll))]
              ['close (set! close? #t)]))
          (cond (close? (cleanup))
                (else
                 ;; Parse the TD status and forward it to whoever is
                 ;; interested.
                 (let ((msg (let ((len (fx- max-packet-size (TD-transfer-left &td))))
                              (if (or (TD-status-error? &td)
                                      (fx>? len max-packet-size))
                                  (begin
                                    ;; FIXME: Do something better than just shutting down
                                    ;; (error 'interrupt-in-pipe-task "Transfer error" dev epdesc)
                                    'error)     ;FIXME: better report
                                  (let ((bv (make-bytevector len)))
                                    (copy-memory-to-bytevector &data bv)
                                    ;; XXX: Should include metadata about the transfer!
                                    bv)))))
                   (put-message pipe-ch msg))
                 ;; The HCI will have popped the TD from the QH. Reactivate
                 ;; the TD and link it onto the end of the ring buffer.
                 (when (eqv? &td (QH-ELEMENT-td &qh))
                   (sleep 0.002))
                 ;;(when (eqv? &td (QH-ELEMENT-td &qh))
                 ;;  (error 'interrupt-in-pipe-task "Controller stuck"))
                 (TD-link-terminate! &td)
                 (store-fence)
                 (let ((&prev-td (vector-ref &tdv (fxmod (fx- i 1) num-tds))))
                   (TD-setup! &td &prev-td toggle PID-IN max-packet-size (vector-ref &datav i)))
                 (when (not (QH-ELEMENT-td &qh))
                   ;; The pipe was not drained fast enough to keep up with
                   ;; the device. If you run into this you should fix your
                   ;; driver's or program's latency.
                   (log/debug "Overflow on EP " (number->string endpoint 16)))
                 (lp (fxmod (fx+ i 1) num-tds) (fxxor toggle 1)))) )))
  )

  (define (control-pipe-task dev _speed pipe &qh)
    (define epdesc (usb-pipe-descriptor pipe))
    (define pipe-ch (usb-pipe-channel pipe))

    (define (make-TD-list devreq &devreq bv &data)
      (let* ((max-packet-size (epdesc-wMaxPacketSize epdesc))
             (total-length (devreq-wLength devreq))
             (&end (fx+ &data total-length))
             (PID (if (request-type:host->device? (devreq-bmRequestType devreq))
                      PID-OUT PID-IN))
             (td0 (TD-allocate))
             (td-status (TD-allocate))
             (td* '())
             (&head td0)
             (&prev 0))
        (copy-bytevector-to-memory devreq &devreq)
        (when (eqv? PID PID-OUT)
          (copy-bytevector-to-memory bv &data))
        ;; Setup packet
        (TD-setup! td0 &prev 0 PID-SETUP (bytevector-length devreq) &devreq)
        (set! &prev td0)
        ;; Data packets
        (let loop-data ((&it &data) (toggle 1))
          (when (fx<? &it &end)
            (let ((td (TD-allocate))
                  (len (fxmin (fx- &end &it) max-packet-size)))
              (TD-setup! td &prev toggle PID len &it)
              (set! td* (append td* (list td)))
              (set! &prev td)
              (loop-data (fx+ &it len) (fxxor toggle 1)))))
        (TD-setup! td-status &prev 1
                   (if (or (eqv? 0 total-length) (eqv? PID PID-OUT))
                       PID-IN PID-OUT)
                   0 0)
        (append (list td0 td-status) td*) ))

    ;; Control transfers have three stages: setup, data and status.
    ;; The data stage is either in, out or absent.
    (define (cleanup)
      ;; Remove the queue head from the schedule and
      ;; deallocate everything.
      (QH-ELEMENT-terminate! &qh)
      (delete-async-qh &qh)
      (store-fence)
      (sleep 0.002)
      (QH-free &qh))

    (guard (exn ((serious-condition? exn) (cleanup) (raise exn)))
      (schedule-async-qh &qh)
      (let loop ()
        (match (perform-operation
                 (choice-operation
                   (wrap-operation (usb-pipe-close-operation pipe) (lambda _ 'close))
                   (get-operation pipe-ch)))
          ['close (cleanup)]

          [(resp-ch speed devreq bv timeout)
           (log/debug "Control transfer: " (list devreq bv))
           (let* ((endpoint (epdesc-bEndpointAddress epdesc))
                  (total-length (devreq-wLength devreq))
                  (&devreq (dma-allocate (fx+ total-length 8) #xFFFFFFE0))
                  (&data (fx+ &devreq 8))
                  (PID (if (request-type:host->device? (devreq-bmRequestType devreq))
                           PID-OUT PID-IN))
                  (td* (make-TD-list devreq &devreq bv &data))
                  (&td0 (car td*))
                  (&td-status (cadr td*)))
             (store-fence)
             (QH-ELEMENT-link-td! &qh &td0)
             (sleep 0.001)
             ;; Wait for the transfer to complete.
             (let poll ()
               (when (TD-active? &td-status)
                 (match (perform-operation
                         (choice-operation
                          (wrap-operation (wait-operation *interrupt-cvar*)
                                          (lambda _ 'irq))
                          ;; XXX: this doesn't actually count down properly
                          (wrap-operation (sleep-operation (/ timeout 1000))
                                          (lambda _ 'timeout))))
                   ['irq (poll)]
                   ['timeout
                    (log/error "Missing IRQ " (number->string irq) " on EP " (number->string endpoint))] )))
             (QH-ELEMENT-terminate! &qh)
             (store-fence)
             (cond
               ((TD-active? &td-status)
                (QH-ELEMENT-status-set! &qh 0)
                (store-fence)
                (put-message resp-ch 'error)
                (sleep 0.001))
               ((TD-status-error? &td-status)
                (cond ((TD-stalled? &td-status)
                       ;; Endpoints can stall to show they
                       ;; don't support an operation.
                       (put-message resp-ch 'stalled))
                      (else
                       (log/error "Transfer error")
                       (QH-ELEMENT-status-set! &qh 0)
                       (store-fence)
                       (put-message resp-ch 'error))))
               (else
                (when (eqv? PID PID-IN)
                  (copy-memory-to-bytevector &data bv))
                ;; FIXME: find the actual length
                (put-message resp-ch total-length)))
             (for-each TD-free td*)
             (dma-free &devreq)
           )
          (loop)])
      )))

  (define (bulk-pipe-task dev speed pipe &qh)
    (define epdesc (usb-pipe-descriptor pipe))
    (define endpoint (epdesc-bEndpointAddress epdesc))
    (define pipe-ch (usb-pipe-channel pipe))
    (define max-packet-size (epdesc-wMaxPacketSize epdesc))
    (define toggle 0)

    (define (make-TD-list bv &data)
      (let* ((total-length (bytevector-length bv))
             (&end (fx+ &data total-length))
             (PID (if (endpoint:host->device? endpoint) PID-OUT PID-IN))
             (td* '())
             (&prev 0))
        (when (eqv? PID PID-OUT)
          (copy-bytevector-to-memory bv &data))
        (let loop ((&it &data) (&prev 0) (toggle toggle))
          (when (fx<? &it &end)
            (let ((td (TD-allocate))
                  (len (fxmin (fx- &end &it) max-packet-size)))
              (TD-setup! td &prev toggle PID len &it)
              (set! td* (append td* (list td)))
              (loop (fx+ &it len) td (fxxor toggle 1)))))
        td*))

    (define (TD-list-status td*)
      (let loop ((td* td*))
        (cond ((not (null? td*))
               (cond ((TD-active? (car td*)) 'active)
                     ((TD-stalled? (car td*)) 'stalled)
                     ((TD-status-error? (car td*)) 'error)
                     (else (loop (cdr td*)))) )
              (else 'complete))))

    (define (cleanup)
      ;; Remove the queue head from the schedule and
      ;; deallocate everything.
      (QH-ELEMENT-terminate! &qh)
      (delete-async-qh &qh)
      (store-fence)
      (sleep 0.002)
      (QH-free &qh))

    (log/debug "Started bulk-pipe-task")

    (guard (exn ((serious-condition? exn) (cleanup) (raise exn)))
      (schedule-async-qh &qh)
      (let loop ()
        (match (perform-operation
                 (choice-operation
                   (wrap-operation (usb-pipe-close-operation pipe) (lambda _ 'close))
                   (get-operation pipe-ch)))
          ['close (cleanup)]

          [(resp-ch bv timeout)
           (let* ((endpoint (epdesc-bEndpointAddress epdesc))
                  (total-length (bytevector-length bv))
                  (&data (dma-allocate (fx+ total-length max-packet-size) #xFFFFFFE0))
                  (PID (if (endpoint:host->device? endpoint) PID-OUT PID-IN))
                  (td* (make-TD-list bv &data)) )
             (store-fence)
             (QH-ELEMENT-link-td! &qh (car td*))
             (sleep 0.001)
             ;; Wait for the transfer to complete.
             (let poll ((timeout-passed? #f))
               (let ((status (TD-list-status td*)))
                 (case (if (and (eq? status 'active) timeout-passed?) 'timeout status)
                   ((active)
                    (match (perform-operation
                            (choice-operation
                             (wrap-operation (wait-operation *interrupt-cvar*)
                                             (lambda _ 'irq))
                             ;; FIXME: this doesn't actually count down properly
                             (wrap-operation (sleep-operation (/ timeout 1000))
                                             (lambda _ 'timeout))))
                      ['irq (poll #f)]
                      ['timeout (poll #t)]))
                   ((complete)
                    (when timeout-passed?
                      (log/warn "a missing IRQ" irq
                                " delayed a bulk transfer to EP "
                                (number->string endpoint 16)))
                    (when (eqv? PID PID-IN)
                      (copy-memory-to-bytevector &data bv))
                    (put-message resp-ch (bytevector-length bv))
                    (let ((&last-td (list-ref td* (fx- (length td*) 1))))
                      (set! toggle (fxxor (TD-toggle &last-td) 1))) )
                   (else
                    (when (eq? status 'active)
                      ;; The transfer is still ongoing, but
                      ;; it timed out. Carefully remove it
                      ;; from the queue.
                      (QH-ELEMENT-terminate! &qh)
                      (sleep 0.002))
                    (case status
                      ((stalled) (put-message resp-ch 'stalled))
                      (else (put-message resp-ch 'error)))))))
             (QH-ELEMENT-terminate! &qh)
             (store-fence)
             (dma-free &data)
             (for-each TD-free td*))
           (loop)]))))

  (define (pipe-task dev speed pipe &qh)
    (define epdesc (usb-pipe-descriptor pipe))
    (case (epdesc-transfer-type epdesc)
      ((control)
       (control-pipe-task dev speed pipe &qh))
      ((interrupt)
       (if (endpoint:device->host? (epdesc-bEndpointAddress epdesc))
           (interrupt-in-pipe-task dev speed pipe &qh)
           (error 'ehci "TODO: interrupt-out-pipe-task" dev epdesc speed pipe &qh)))
      ((bulk)
       (bulk-pipe-task dev speed pipe &qh))
      #; ((isochronous))
      (else
       (error 'ehci "Internal error: invalid transfer type"
              (epdesc-transfer-type epdesc)))))

  ;; HCI loop

  (define ep0-dev0-pipe #f)
  (define ep0-dev0-&qh #f)

  (define (handle-hci-request req)
    (match req

      [('setup-pipe ch dev pipe speed)
       (define epdesc (usb-pipe-descriptor pipe))

       ;; Called from usb-setup-pipes. Should create a queue for the
       ;; endpoint, spawn a fiber to handle it and return the pipe.
       (let ((ep0-dev0 (and (eqv? 0 (usb-device-address dev))
                            (eqv? 0 (epdesc-bEndpointAddress epdesc))))
             (endpoint (epdesc-bEndpointAddress epdesc))
             (tt (usb-transaction-translator dev))
             (port (usb-device-port dev))
             (interval (epdesc-bInterval epdesc))
             (type (epdesc-transfer-type epdesc))
             (address (usb-device-address dev))
             (max-len (epdesc-wMaxPacketSize epdesc)))
         (cond
           ((and ep0-dev0 ep0-dev0-pipe)
            ;; Endpoint 0 on device address 0 is used when setting up
            ;; devices. It makes sense to only have a single instance
            ;; of this task and never take it down.
            (QH-chars-set! ep0-dev0-&qh address endpoint max-len speed type)
            (QH-caps-set! ep0-dev0-&qh max-len type interval tt port)
            (put-message ch 'ok))
           (else
            (log/debug "Configuring pipe for endpoint #x"
                       (number->string (epdesc-bEndpointAddress epdesc) 16)
                       " on dev " dev)
            (let ((&qh (QH-allocate)))
              (QH-chars-set! &qh address endpoint max-len speed type)
              (QH-caps-set! &qh max-len type interval tt port)
              ;; Each endpoint gets its own queue head in the schedule. The
              ;; fiber manages the queue head and removes it when finished.
              (let ()
                (spawn-fiber (lambda () (pipe-task dev speed pipe &qh))))
              (when ep0-dev0
                (set! ep0-dev0-pipe pipe)
                (set! ep0-dev0-&qh &qh))
              (put-message ch 'ok)))))]

      [(req-type ch . _)
       (log/error "Unknown HCI request: " req-type)
       (put-message ch (cons 'fail 'unknown-req))]))

  ;;; Interrupt handling

  (define (interrupt-task irq-token)
    (let loop ()
      (match (perform-operation
              (choice-operation
               (wrap-operation (wait-operation shutdown-cvar) (lambda _ 'shutdown))
               (wrap-operation (wait-irq-operation irq-token) (lambda _ 'irq))))
        ['irq
         (let ((status (USBSTS-ref regs)))
           ;; (log/debug "IRQ: #b" (number->string status 2) "  " (FRNUM-ref regs))
           ;; Check for serious errors
           ;; FIXME: For some reason the process error appears each time after plugging a full-speed device
           #;(when (fxtest status USBSTS-IntrErr)
             (signal-cvar! shutdown-cvar)
             (error 'driver·ehci "Host controller process error" controller status))
           (when (fxtest status USBSTS-SysErr)
             (signal-cvar! shutdown-cvar)
             (error 'driver·ehci "Host system error" controller status))

           (when (fxtest status USBSTS-Intr)
             ;; IOC or short packet detection -- wake all pipe tasks.
             (let ((old-cvar *interrupt-cvar*))
               (set! *interrupt-cvar* (make-cvar))
               (signal-cvar! old-cvar)))

           (unless (eqv? status 0)
             (USBSTS-clear! regs))

           (loop))]

        ['shutdown #f])))

  ;;; Main loop

  ;; Driver state
  (define root-hub (usb-controller-root-hub controller))
  (define request-ch (usb-controller-request-channel controller))
  (define notify-ch (usb-controller-notify-channel controller))

  (define (disable-bios-ownership)
    (let loop ([ext-cap-offs eecp]
               [count (fxdiv 256 4)]
               [owned? #f])
      (let ([ext-cap (pci-get-u32 dev ext-cap-offs)])
        (cond [(and (fxtest ext-cap USBLEGSUP-HC-BIOS)
                    (fx=? (fxand ext-cap #xFF) 1)
                    (fxpositive? count)
                    (not owned?))
               (pci-put-u8 dev (fx+ eecp 3) 1)
               (set! owned? (do ([i 0 (fx+ i 1)]
                                 [owned? #f])
                                ((fx=? i 10) owned?)         
                              (millisleep 10)
                              (set! ext-cap (pci-get-u32 dev ext-cap-offs))
                              (set! owned? (and (fxtest (fxnot ext-cap) USBLEGSUP-HC-BIOS)
                                                (fxtest ext-cap USBLEGSUP-HC-OS)))))
                (loop (fxand (fxarithmetic-shift-right ext-cap 8) #xFF)
                      (fx- count 1)
                      owned?)]
              [else
               (if owned?
                   (log/info "Successfully taken ownership from the BIOS")
                   (log/warn "Could not take ownership from the BIOS"))] ))))

  (define (reg-flush-writes)
    ;; So... should read something. Only on some busses/archs, where
    ;; writes need to be posted. And it's not needed if a write is
    ;; followed by a read.
    #f)

;;; EHCI Root hub
  (define (fxtest-set-bit x PortSC-mask bit)
    (if (fxtest x PortSC-mask) (fxarithmetic-shift-left 1 bit) 0))

  (define (PortSC->Line-Status x)
    (fxand 3 (fxarithmetic-shift-right x 10)))

  (define (PortSC->wPortStatus/Speed x)
    (let ((line (PortSC->Line-Status x)))
      (cond ((fxtest line 1) (fxarithmetic-shift-left 1 9))
            ((fxtest x PortSC-Power) (fxarithmetic-shift-left 1 10))
            (else 0))))

  (define (PortSCn->wPortStatus x)
    ;; Bit positions
    (define PORT_CONNECTION   0)
    (define PORT_ENABLE       1)
    (define PORT_SUSPEND      2)
    (define PORT_OVER_CURRENT 3)
    (define PORT_RESET        4)
    (define PORT_POWER        8)
    (define PORT_LOW_SPEED    9)
    (define PORT_HIGH_SPEED  10)
    (fxior (fxtest-set-bit x PortSC-Connect PORT_CONNECTION)
           (fxtest-set-bit x PortSC-Enable PORT_ENABLE)
           (fxtest-set-bit x PortSC-Suspend PORT_SUSPEND)
           (fxtest-set-bit x PortSC-Reset PORT_RESET)
           (fxtest-set-bit x PortSC-Power PORT_POWER)
           (PortSC->wPortStatus/Speed x)))

  (define (PortSCn->wChangeStatus x)
    ;; Bit positions
    (define C_PORT_CONNECTION   0)
    (define C_PORT_ENABLE       1)
    (define C_PORT_SUSPEND      2)
    (define C_PORT_OVER_CURRENT 3)
    (define C_PORT_RESET        4)
    (fxior (fxtest-set-bit x PortSC-Connect-Change C_PORT_CONNECTION)
           (fxtest-set-bit x PortSC-Enable-Change C_PORT_ENABLE)
           ;; TODO: Implement these two properly
           #;C_PORT_SUSPEND
           (fxarithmetic-shift-left 1 C_PORT_RESET)))

  (define (reset-and-enable-port port)
    (log/debug "Resetting port " port)
    (let* ((st (PortSCn-ref port))
           (st (fxior st PortSC-Reset))
           (st (fxand st (fxnot (fxior PortSC-Enable PortSC-R/WC-mask)))))
      (PortSCn-set! port st))
    (millisleep 50)
    (let* ((st (PortSCn-ref port))
           (st (fxand st (fxnot PortSC-Reset))))
      (PortSCn-set! port st))
    (reg-flush-writes)
    (let lp ((i 0))
      (millisleep 10)
      (let ((x (PortSCn-ref port)))
        (cond
          ((eqv? i 10)
           (log/debug "Timed out trying to enable port " port " (" (number->string x 2) ")")
           #f)
          ((eqv? 0 (fxand x PortSC-Connect))
           (log/debug "Nothing attached to port " port)
           #f)
          ((not (eqv? 0 (fxand x (fxior PortSC-Connect-Change PortSC-Enable-Change))))
           (lp (fx+ i 1)))
          ((not (eqv? 0 (fxand x PortSC-Enable)))
           (log/debug "Port " port " enabled!")
           #t)
          (else
           (lp (fx+ i 1)))))))

  (define (handle-hub-request ch req)
    (match req
      ;; [('ClearHubFeature port) #f]
      ;; [('ClearPortFeature port) #f]
      ;; [('GetBusState port) #f]
      [#('GetHubDescriptor)
       ;; Create a hub descriptor for EHCI
       (let ((x (pack "<uCCCSCC CC" (format-size "<uCCCSCC CC")
                      #x29 ports-num
                      ;; Ganged port power switching; not a compound
                      ;; device; global over-current protection
                      0
                      ;; Wait 10 ms for good power after power on
                      10/2 0 #xff #xff)))
         (put-message ch (cons 'ok x)))]

      ;; TODO: check low-power state and re-attach it to the companion controller
      [#('GetPortStatus port)
       (if (not (fx<=? 1 port ports-num))
           (put-message ch (cons 'fail 'bad-port))
           (let* ((port (fx- port 1))
                  (x (PortSCn-ref port)))
             (let ((wPortStatus (PortSCn->wPortStatus x))
                   (wChangeStatus (PortSCn->wChangeStatus x)))
               (put-message ch (cons 'ok (pack "<SS" wPortStatus wChangeStatus))))))]

      [#('SetPortFeature feature port)
       (if (not (fx<=? 1 port ports-num))
           (put-message ch (cons 'fail 'bad-port))
           (let* ((port (fx- port 1))
                  (x (PortSCn-ref port))
                  (ok (case feature
                        [(PORT_RESET)
                         ;; TODO: keep track of "reset change" and do
                         ;; the reset in the background so the root
                         ;; hub is not blocked here
                         (reset-and-enable-port port)
                         #t]
                        [(PORT_SUSPEND)
                         (PortSCn-set! port (fxior PortSC-Suspend (fxand x (fxnot PortSC-R/WC-mask))))
                         (reg-flush-writes)
                         #t]
                        [(PORT_POWER)
                         (when power-ctrl?
                           (PortSCn-set! port (fxior PortSC-Power (fxand x (fxnot PortSC-R/WC-mask))))
                           (reg-flush-writes))
                         #t]
                        [else #f])))
             (put-message ch (if ok '(ok . #vu8()) '(fail . bad-request)))))]
      [#('ClearPortFeature feature port)
       (if (not (fx<=? 1 port ports-num))
           (put-message ch (cons 'fail 'bad-port))
           (let* ((port (fx- port 1))
                  (x (PortSCn-ref port))
                  (ok (case feature
                        [(C_PORT_RESET)
                         ;; FIXME: See PORT_RESET above
                         #t]
                       [(PORT_SUSPEND)
                        (PortSCn-set! port (fxand x (fxnot (fxior PortSC-Suspend PortSC-R/WC-mask))))
                        #t]
                       [(PORT_ENABLE)
                        (PortSCn-set! port (fxand x (fxnot (fxior PortSC-Enable PortSC-R/WC-mask))))
                        #t]
                       [(C_PORT_CONNECTION)
                        (PortSCn-set! port (fxior PortSC-Connect-Change
                                                       (fxand x (fxnot PortSC-R/WC-mask))))
                        #t]
                       [(C_PORT_ENABLE)
                        (PortSCn-set! port (fxior PortSC-Enable-Change
                                                       (fxand x (fxnot PortSC-R/WC-mask))))
                        #t]
                       [else #f])))
             (reg-flush-writes)
             (put-message ch (if ok '(ok . #vu8()) '(fail . bad-request)))))]
  ))

  (define (root-hub-task)
    (define (change-report)
      ;; Build a byte like the one sent in a hub interrupt endpoint
      (let lp ((port 0)
               (change-report 0))
        (if (fx=? port ports-num)
            change-report
            (lp (fx+ port 1)
                (if (fxzero? (fxand (PortSCn-ref port) PortSC-Connect-Change))
                    change-report
                    (fxior change-report (fxarithmetic-shift-left 1 (fx+ port 1))))))))

    (define request-ch (usb-hub-request-channel root-hub))
    (define notify-ch (usb-hub-notify-channel root-hub))

    (let loop ((sleep-op (sleep-operation 1))
               (notify-op #f))
      (match (perform-operation
              (choice-operation
               (wrap-operation (wait-operation shutdown-cvar) (lambda _ 'shutdown))
               (wrap-operation (get-operation request-ch) (lambda (req) (cons 'req req)))
               (if notify-op
                   (wrap-operation notify-op (lambda _ 'notified))
                   (wrap-operation sleep-op (lambda _ 'sleep)))))
        ['sleep
         ;; Every interval we probe the ports for change indications
         ;; and prepare to send them. This is like the interrupt
         ;; endpoint on regular USB hubs.
         (let ((changes (change-report)))
           (log/debug "Changes: #b" (number->string changes 2))
           (loop (sleep-operation 1) (put-operation notify-ch changes)))]
        ['notified
         ;; Someone received our notification
         (loop sleep-op #f)]
        [('req ch . req)
         ;;(log/debug "Hub req: " req)
         (handle-hub-request ch req)
         (loop sleep-op notify-op)]
        ['shutdown #f])))

  (disable-bios-ownership)
  (stop-controller)
  (reset-controller)
  (init-controller)

  (let ((irq-token (enable-irq irq)))
    (guard (exn
            (else
             (log/error "EHCI driver crashed: " exn)
             (signal-cvar! shutdown-cvar)
             (cleanup)
             (raise exn)))
      (spawn-fiber root-hub-task)
      (spawn-fiber (lambda () (usb-enumerator controller shutdown-cvar)))
      (spawn-fiber (lambda () (interrupt-task irq-token)))
      (let loop ()
        (match (perform-operation
                (choice-operation
                 ;; (wrap-operation TIMEOUT (lambda _ '(stop)))
                 (wrap-operation (wait-operation shutdown-cvar)
                                 (lambda _ 'shutdown))
                 (wrap-operation (get-operation request-ch)
                                 (lambda (req) (cons 'req req)))))
          [('req . req)
           (handle-hci-request req)
           (loop)]
          ['shutdown #f]))
    ))
  (cleanup))

;; Check that this is a device the driver supports
(define (probe·pci·ehci? dev)
  (and (eqv? (pcidev-base-class dev) #x0c)
       (eqv? (pcidev-sub-class dev) #x03)
       (eqv? (pcidev-interface dev) #x20)))

;; Main procedure for EHCI devices connected by PCI
(define (driver·pci·ehci dev controller)
  (let ((bar (vector-ref (pcidev-BARs dev) 0)))
    (assert (pcibar-mem? bar))
    ;; Enable memory-mapped registers (BAR0), bus mastering and unmask
    ;; interrupts.
    (pci-put-u8 dev PCI-CFG-COMMAND
                (fxand (fxior (fxior PCI-CMD-MEM-SPACE
                                     PCI-CMD-BUS-MASTER)
                              (pci-get-u8 dev PCI-CFG-COMMAND))
                       (fxnot (fxior PCI-CMD-INTERRUPT-DISABLE
                                     PCI-CMD-I/O-SPACE))))

    (driver·ehci dev
                 (pcibar-base bar)
                 (pcibar-size bar)
                 (pcidev-irq dev)
                 controller))))
