;; -*- mode: scheme; coding: utf-8 -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Loko Scheme - an R6RS Scheme compiler
;; Copyright © 2019, 2020 Göran Weinholt

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.
#!r6rs

;;; Linux-specific initialization

;; At this point the standard library has been loaded and should be
;; available.

;; This code runs in pid 0. Fibers are not available here.

(library (loko arch amd64 netbsd-init)
  (export)
  (import
    (rnrs (6))
    (only (loko runtime init) init-set!)
    (loko system unsafe)
    (loko runtime buddy)
    (loko runtime elf)
    (loko arch amd64 netbsd-numbers)
    (loko arch amd64 netbsd-syscalls)
    (loko arch amd64 processes)
    (only (loko runtime io) $init-standard-ports)
    (loko system $host)
    (loko system $primitives)
    (only (loko runtime context)
          CPU-VECTOR:ALTSIGSTK-BASE
          CPU-VECTOR:ALTSIGSTK-SIZE
          CPU-VECTOR:SCHEDULER-SP)
    (srfi :98 os-environment-variables))

;; ;; Less general than the libc counterpart
;; (define (timer-create clock-id signal)
;;   (let ((evp (make-bytevector sizeof-sigevent))
;;         (timer-id (make-bytevector 8 0)))
;;     (bytevector-u32-native-set! evp offsetof-sigevent-sigev_signo signal)
;;     (bytevector-u32-native-set! evp offsetof-sigevent-sigev_notify SIGEV_SIGNAL)
;;     (let nuts ()
;;       (unless (sys_timer_create clock-id
;;                                 (bytevector-address evp)
;;                                 (bytevector-address timer-id)
;;                                 (lambda (errno)
;;                                   (if (or (eqv? errno EAGAIN)
;;                                           (eqv? errno EINTR))
;;                                       #f
;;                                       (raise
;;                                         (make-syscall-error 'timer_create errno)))))
;;         (nuts)))
;;     (bytevector-u64-native-ref timer-id 0)))

;; ;; Less general than the libc counterpart
;; (define (timer-settime timer seconds nanoseconds)
;;   (let ((itimerspec (make-bytevector sizeof-itimerspec))
;;         (flags 0)
;;         (NULL 0))
;;     ;; FIXME: better code for the offsets
;;     (bytevector-u64-native-set! itimerspec #x00 seconds)
;;     (bytevector-u64-native-set! itimerspec #x08 nanoseconds)
;;     (bytevector-u64-native-set! itimerspec #x10 seconds)
;;     (bytevector-u64-native-set! itimerspec #x18 nanoseconds)
;;     (sys_timer_settime timer flags (bytevector-address itimerspec)
;;                        NULL)))


(define (netbsd-init-signal-handlers)
  (define NULL 0)

  (define (sigaction signal sa_sigaction sa_mask sa_flags)
    ;; __sigaction_sigtramp signum *nsa *osa *tramp vers
    (let ((buf (make-bytevector sizeof-sigaction)))
      (bytevector-u64-native-set! buf offsetof-sigaction-sa_sigaction sa_sigaction)
      (bytevector-uint-set! buf offsetof-sigaction-sa_mask sa_mask (native-endianness)
                            sizeof-sigset_t)
      (bytevector-s32-native-set! buf offsetof-sigaction-sa_flags sa_flags)
      (sys___sigaction_sigtramp signal (bytevector-address buf) NULL
                                ($linker-address '__sigtramp_siginfo_2) 2)))

  (define (sigprocmask how set)
    (let ((buf (make-bytevector sizeof-sigset_t)))
      (bytevector-u64-native-set! buf 0 set)
      (sys___sigprocmask14 how (bytevector-address buf) NULL)))

  ;; Tells the kernel what stack to use for signals that use SA_ONSTACK
  (define (sigaltstack ss_sp ss_size ss_flags)
    (let ((buf (make-bytevector sizeof-sigaltstack)))
      (bytevector-s64-native-set! buf offsetof-sigaltstack-ss_sp ss_sp)
      (bytevector-u64-native-set! buf offsetof-sigaltstack-ss_size ss_size)
      (bytevector-s32-native-set! buf offsetof-sigaltstack-ss_flags ss_flags)
      (sys___sigaltstack14 (bytevector-address buf) NULL)))

  ;; SIGPIPE is not needed because the syscalls that would raise it
  ;; will instead get errors that are handled properly.
  (sigaltstack ($processor-data-ref CPU-VECTOR:ALTSIGSTK-BASE)
               ($processor-data-ref CPU-VECTOR:ALTSIGSTK-SIZE)
               0)
  (sigprocmask SIG_BLOCK (fxarithmetic-shift-left 1 (- SIGPIPE 1)))
  (sigaction SIGBUS ($linker-address 'netbsd:signal-handler) 0 (bitwise-ior SA_SIGINFO SA_NODEFER))
  ;; TODO: SIGSEGV should have the alternate stack, too (for stack overflow)
  (sigaction SIGSEGV ($linker-address 'netbsd:signal-handler) 0 (bitwise-ior SA_SIGINFO SA_NODEFER))
  (sigaction SIGFPE ($linker-address 'netbsd:signal-handler) 0 (bitwise-ior SA_SIGINFO SA_NODEFER))
  (sigaction SIGILL ($linker-address 'netbsd:signal-handler) 0 (bitwise-ior SA_SIGINFO SA_NODEFER))
  (sigaction SIGURG ($linker-address 'netbsd:preempt) 0 (bitwise-ior SA_SIGINFO SA_RESTART SA_ONSTACK)))

;; Initialize the terminal (just for the scheduler)
(define (netbsd-init-terminal)
  ($init-standard-ports (lambda (bv start count)
                          (assert (fx<=? (fx+ start count) (bytevector-length bv)))
                          (sys_read STDIN_FILENO (fx+ (bytevector-address bv) start) count))
                        (lambda (bv start count)
                          (assert (fx<=? (fx+ start count)
                                         (bytevector-length bv)))
                          (sys_write STDOUT_FILENO (fx+ (bytevector-address bv) start) count))
                        (lambda (bv start count)
                          (assert (fx<=? (fx+ start count)
                                         (bytevector-length bv)))
                          (sys_write STDERR_FILENO (fx+ (bytevector-address bv) start) count))
                        (buffer-mode line)
                        (eol-style lf)))

;; Verify that #AC is working and triggers SIGBUS
(define (netbsd-init-check-alignment)
  (guard (exn (else #f))
    (get-mem-u32 #x200001)              ;safe way to trigger #AC
    (cond
      ((eqv? (valgrind #x1001) 0)
       (display "Fatal: Loko can't run because the system does not support #AC.\n"
                (current-error-port))
       (exit 70))
      (else
       (display "Warning: Valgrind does not emulate #AC, expect trouble!\n"
                (current-error-port))))))

(define (elf-init-process-data)
  (let-values ([(command-line environment-variables auxiliary-vector)
                (elf-parse-stack-data ($boot-loader-data))])
    (init-set! 'command-line command-line)
    (init-set! 'environment-variables environment-variables)
    (init-set! 'auxiliary-vector auxiliary-vector)))

;; ;; Preemption timer
;; (define (linux-init-preemption-timer)
;;   ;; Create a timer that sends a SIGURG to the current thread at a
;;   ;; frequency of 50 Hz, but only counts up while the thread is
;;   ;; running.
;;   (let ((freq 1/50)
;;         (timer (timer-create CLOCK_THREAD_CPUTIME_ID SIGURG)))
;;     ;; The frequency of the SIGURG signals is at most once per
;;     ;; second.
;;     (let ((freq (if (>= freq 1) 999/1000 freq)))
;;       (let ((seconds 0)
;;             (nanoseconds (* freq (expt 10 9))))
;;         (timer-settime timer seconds nanoseconds)))))

(define (netbsd-init-heap)
  ;; Just a modest little heap for use with dma-allocate/dma-free.
  ;; FIXME: Bake this into the image
  (define tiny-heap
    (let ((base (* 4 1024 1024 1024))
          (size (* 2 1024 1024)))
      (sys_mmap base size (fxior PROT_READ PROT_WRITE)
                (fxior MAP_PRIVATE MAP_FIXED MAP_ANONYMOUS)
                -1 0 0)
      (make-buddy base size 12)))
  (list tiny-heap))

;; Pid 0 for Loko on NetBSD

(define (run-scheduler boot-loader-name buddies)
  (let ((sp* ($process-start 1))
        (m* #f)
        (pid* 1)
        (will-unmask?* #f)
        (URG-masked #f))
    (define-syntax print
      (syntax-rules ()
        #;
        ((_ args ...) (begin (display args) ... (newline)))
        ((_ . args) (begin 'dummy))))
    (let lp ((sp* sp*))
      (print "In scheduler! SP=" (number->string sp* 16))
      ;; Switch back to the process
      (let ((msg ($switch-stack sp* m*)))
        (print "Message: " msg)
        (cond ((eq? msg 'preempted)
               ;; The SIGURG signal handler preempted the process,
               ;; so SIGURG is now masked.
               (set! URG-masked #t)
               (set! will-unmask?* #t))
              (else
               ;; The process yielded, which means SIGURG is
               ;; unmasked.
               (set! URG-masked #f)
               (set! will-unmask?* #f)))
        (when (pair? msg)
          (case (car msg)
            ((exit)
             (let ((target (cadr msg))
                   (reason (caddr msg)))
               ;; XXX: Can't use conditions as reason because they are
               ;; generative.
               (exit (if (fixnum? reason) reason (eqv? reason #t)))))
            ((new-process)
             ;; TODO:
             (set! m* 'ok))
            ((boot-loader)
             (set! m* boot-loader-name))
            ((command-line)
             ;; XXX: command-line and environment are extremely iffy.
             ;; Process must immediately copy the variables to its own
             ;; storage, before we do a GC here.
             (set! m* (command-line)))
            ((environment)
             (set! m* (get-environment-variables)))
            ((get-pid)
             (set! m* pid*))))
        (when (vector? msg)
          (case (vector-ref msg 0)
            ((allocate)
             (let ((size (vector-ref msg 1))
                   (mask (vector-ref msg 2)))
               ;; Allocate a consecutive memory region.
               (cond ((buddies-allocate! buddies size mask) =>
                      (lambda (addr)
                        (vector-set! msg 3 addr)
                        (set! m* 'ok)))
                     (else
                      (set! m* #f)))))
            ((free)
             (let ((addr (vector-ref msg 1)))
               ;; Deallocate a previously allocated region.
               (cond ((buddies-free! buddies addr) =>
                      (lambda (addr)
                        (set! m* 'ok)))
                     (else
                      (set! m* #f))))))))
      (let ((sp ($processor-data-ref CPU-VECTOR:SCHEDULER-SP)))
        ($processor-data-set! CPU-VECTOR:SCHEDULER-SP 0)  ;indicate scheduler is running
        (lp sp)))))

(define (netbsd-init)
  (define (netbsd-mmap start length type)
    (sys_mmap start length
              (case type
                ((stack heap) (fxior PROT_READ PROT_WRITE))
                #;((trap) (mmap-protection 'PROT_NONE))
                ((text) (fxior PROT_READ PROT_WRITE PROT_EXEC))
                (else (error 'mmap "Unsupported type" type)))
              (case type
                ((stack) (fxior MAP_PRIVATE MAP_FIXED MAP_ANONYMOUS))
                ((heap text) (fxior MAP_PRIVATE MAP_FIXED MAP_ANONYMOUS))
                (else (error 'mmap "Unsupported type" type)))
              -1 0 0)
    (if #f #f))

  (init-set! 'machine-type '#(amd64 netbsd))
  (init-set! '$mmap netbsd-mmap)
  (init-set! 'exit (lambda (status)
                     ;; XXX: status must be a byte?
                     (let lp ()
                       (sys_exit (if (fixnum? status)
                                     status
                                     (if (not status) 1 0)))
                       (lp))))
  (netbsd-init-signal-handlers)
  (netbsd-init-terminal)
  (netbsd-init-check-alignment)
  (elf-init-process-data)
  ;; (linux-init-preemption-timer)
  (let ((buddies (netbsd-init-heap)))
    (run-scheduler 'netbsd buddies))

  )

(when (eq? ($boot-loader-type) 'netbsd)
  (init-set! 'init netbsd-init)))
