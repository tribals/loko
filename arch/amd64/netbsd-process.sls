;; -*- mode: scheme; coding: utf-8 -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Loko Scheme - an R6RS Scheme compiler
;; Copyright © 2019-2020 Göran Weinholt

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

;;; Process-specific initialization for NetBSD

;; This library is responsible for initializing processes on NetBSD
;; (except schedulers). These are preemptible Loko processes. It
;; communicates with other processes (and its scheduler) by using
;; $process-yield.

;; TODO: Longer syscalls should be put on worker threads.

(library (loko arch amd64 netbsd-process)
  (export)
  (import
    (rnrs)
    (srfi :98 os-environment-variables)
    (only (loko) include/resolve)
    (loko match)
    (loko system unsafe)
    (loko runtime fibers)
    (loko runtime scheduler)
    (only (loko runtime init) init-set! install-vfs)
    (loko arch amd64 processes)
    (only (loko runtime io) $init-standard-ports $port-buffer-mode-set!
          port-file-descriptor-set! add-fdes-finalizer!)
    (only (loko runtime time) time-init-set!)
    (loko system $primitives)
    (loko arch amd64 netbsd-numbers)
    (loko arch amd64 netbsd-syscalls))

(define (netbsd-open-i/o-poller)
  (define NULL 0)
  (let* ((fds (make-eqv-hashtable))
         (num-waiting 0)
         (who 'netbsd-i/o-poller))
    (define epoller
      (case-lambda
        (()
         num-waiting)
        ((wakeup)            ;wakeup = no-wait / forever / <timeout>
         ;; TODO: kqueue
         '())
        ((cmd fd poll-type user-value)
         (case cmd
           ((add)
            #f)
           ((close)
            #f)
           (else
            (error who "Unhandled command" cmd))))))
    epoller))

(define (netbsd-current-ticks)
  0
  #;
  (let* ((x (make-bytevector sizeof-timespec))
         (_ (sys_clock_gettime CLOCK_BOOTTIME (bytevector-address x)))
         (seconds (bytevector-u64-native-ref x offsetof-timespec-tv_sec))
         (nanoseconds (bytevector-u64-native-ref x offsetof-timespec-tv_nsec)))
    (fx+ (fx* seconds 1000)
         (fxdiv nanoseconds #e1e+6))))

;; (define (netbsd-get-time clock)
;;   (let* ((x (make-bytevector sizeof-timespec))
;;          (_ (sys_clock_gettime clock (bytevector-address x)))
;;          (seconds (bytevector-u64-native-ref x offsetof-timespec-tv_sec))
;;          (nanoseconds (bytevector-u64-native-ref x offsetof-timespec-tv_nsec)))
;;     (values seconds nanoseconds)))

;; (define (netbsd-get-time-resolution clock)
;;   (let* ((x (make-bytevector sizeof-timespec))
;;          (_ (sys_clock_getres clock (bytevector-address x)))
;;          (seconds (bytevector-u64-native-ref x offsetof-timespec-tv_sec))
;;          (nanoseconds (bytevector-u64-native-ref x offsetof-timespec-tv_nsec)))
;;     (values seconds nanoseconds)))

(define (netbsd-process-setup)
  ;; XXX: Potential trouble here: https://cr.yp.to/unix/nonblock.html
  ;; (define (set-fd-nonblocking fd)
  ;;   (let ((prev (sys_fcntl fd F_GETFL 0)))
  ;;     (when (eqv? 0 (fxand O_NONBLOCK prev))
  ;;       (sys_fcntl fd F_SETFL (fxior O_NONBLOCK prev)))))
  ;; (define (terminal? fd)
  ;;   (let ((buf (make-bytevector sizeof-termios)))
  ;;     (and
  ;;       (let retry ()
  ;;         (sys_ioctl fd TCGETS (bytevector-address buf)
  ;;                    (lambda (errno)
  ;;                      (cond ((eqv? errno EINTR)
  ;;                             (retry))
  ;;                            ((eqv? errno ENOTTY)
  ;;                             #f)
  ;;                            (else
  ;;                             (raise
  ;;                               (condition
  ;;                                (make-who-condition 'terminal?)
  ;;                                (make-syscall-error 'ioctl fd 'TCGETS)
  ;;                                (make-irritants-condition (list fd)))))))))
  ;;       #t)))
  ;; (set-fd-nonblocking STDIN_FILENO)
  ;; (set-fd-nonblocking STDOUT_FILENO)
  ;; (set-fd-nonblocking STDERR_FILENO)

  (include/resolve ("loko" "runtime") "posixlib.scm")

  ($init-standard-ports (lambda (bv start count)
                          (posix-read STDIN_FILENO bv start count))
                        (lambda (bv start count)
                          (posix-write STDOUT_FILENO bv start count))
                        (lambda (bv start count)
                          (posix-write STDERR_FILENO bv start count))
                        (if #t ;; (terminal? STDOUT_FILENO)
                            (buffer-mode line)
                            (buffer-mode block))
                        (eol-style lf))
  (port-file-descriptor-set! (current-input-port) STDIN_FILENO)
  (port-file-descriptor-set! (current-output-port) STDOUT_FILENO)
  (port-file-descriptor-set! (current-error-port) STDERR_FILENO)
  (init-set! 'open-i/o-poller netbsd-open-i/o-poller)
  (install-vfs 'delete-file posix-delete-file
               'file-exists? posix-file-exists?
               'open-file posix-open-file
               'set-file-mode posix-set-file-mode)
  ;; (time-init-set! 'cumulative-process-time
  ;;                 (lambda () (netbsd-get-time CLOCK_THREAD_CPUTIME_ID)))
  ;; (time-init-set! 'cumulative-process-time-resolution
  ;;                 (lambda () (netbsd-get-time-resolution CLOCK_THREAD_CPUTIME_ID)))
  ;; (time-init-set! 'current-time (lambda () (netbsd-get-time CLOCK_REALTIME)))
  ;; (time-init-set! 'current-time-resolution (lambda () (netbsd-get-time-resolution CLOCK_REALTIME)))
  (time-init-set! 'current-ticks netbsd-current-ticks)
  )

(define (netbsd-process-init)
  (init-set! 'exit process-exit)
  (init-set! 'command-line (get-command-line))
  (init-set! 'environment-variables (get-environment))
  (init-set! 'machine-type '#(amd64 netbsd))
  (let ((pid (get-pid)))
    (case (pid-value pid)
      ((1)
       (netbsd-process-setup))
      (else
       (error '$init-process "Internal error: no code for this pid" pid)))))

(when (and (eq? ($boot-loader-type) 'scheme)
           (eq? (get-boot-loader) 'netbsd))
  (init-set! 'init netbsd-process-init)))
