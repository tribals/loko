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

;;; Process-specific initialization for Linux

;; This library is responsible for initializing processes on Linux
;; (except schedulers). These are preemptible Loko processes. It
;; communicates with other processes (and its scheduler) by using
;; $process-yield.

;; TODO: Longer syscalls should be put on worker threads.

(library (loko arch amd64 linux-process)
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
    (loko arch amd64 linux-numbers)
    (loko arch amd64 linux-syscalls))

(define (linux-open-i/o-poller)
  (define NULL 0)
  (define (poll-type->events poll-type)
    ;; TODO: EPOLLPRI     ;out of band data
    (fxior (case poll-type
             ((read) EPOLLIN)
             ((write) EPOLLOUT)
             (else 0))
           (fxior EPOLLRDHUP           ;peer closed
                  EPOLLERR EPOLLHUP    ;can't be unset
                  EPOLLET              ;event-triggered
                  EPOLLONESHOT)))      ;one event only
  (define (epoll_ctl epfd op fd events user-data)
    (if (eqv? op EPOLL_CTL_DEL)
        (sys_epoll_ctl epfd EPOLL_CTL_DEL fd NULL)
        (let ((event (make-bytevector sizeof-epoll_event)))
          (bytevector-u32-native-set! event 0 events)
          (bytevector-u32-native-set! event 4 user-data)
          (sys_epoll_ctl epfd op fd (bytevector-address event)))))
  (let* ((epfd (sys_epoll_create1 EPOLL_CLOEXEC))
         (maxevents 10)
         (events (make-bytevector (* maxevents sizeof-epoll_event)))
         (fds (make-eqv-hashtable))
         (num-waiting 0)
         (who 'linux-i/o-poller))
    (define epoller
      (case-lambda
        (()
         num-waiting)
        ((wakeup)            ;wakeup = no-wait / forever / <timeout>
         (let ((n (if (and (eqv? (hashtable-size fds) 0)
                           (eq? wakeup 'no-wait))
                      0               ;nothing to do
                      (let ((timeout
                             (cond ((eq? wakeup 'no-wait) 0)
                                   ((eq? wakeup 'forever) -1)
                                   (else
                                    ;; Let's wait until the wakeup
                                    ;; time. It doesn't matter if we
                                    ;; wait shorter.
                                    (max 0 (min (- wakeup (linux-current-ticks))
                                                60000))))))
                        (if (and (eqv? (hashtable-size fds) 0)
                                 (not (fx>=? timeout 0)))
                            0  ;even more nothing to do
                            ;; TODO: Ask pid 0 to do the polling.
                            ;; Pid 0 can have its own epoll that we
                            ;; put this epoll inside.
                            (sys_epoll_pwait epfd (bytevector-address events) maxevents
                                             timeout NULL 0))))))
           (do ((i 0 (fx+ i 1))
                (offset 0 (fx+ offset sizeof-epoll_event))
                (ret '()
                     (let ((events (bytevector-u32-native-ref events (fx+ offset offsetof-epoll_event-events)))
                           (fd (bytevector-u32-native-ref events (fx+ offset offsetof-epoll_event-data))))
                       (match (hashtable-ref fds fd #f)
                         [(and #(readers writers) fd-data)
                          ;; XXX: This never deletes fds from the
                          ;; epoll set.
                          (let ((wakeup
                                 (cond ((not (eqv? 0 (fxand events (fxior EPOLLRDHUP EPOLLERR EPOLLHUP))))
                                        ;; Notify everyone about errors
                                        (vector-set! fd-data 0 '())
                                        (vector-set! fd-data 1 '())
                                        (append readers writers))
                                       ((not (eqv? 0 (fxand events (fxior EPOLLIN EPOLLPRI))))
                                        (vector-set! fd-data 0 '())
                                        readers)
                                       ((not (eqv? 0 (fxand events EPOLLOUT)))
                                        (vector-set! fd-data 1 '())
                                        writers)
                                       (else
                                        (error who "Unknown event on fd" epfd fd events)))))
                            (cond ((and (null? (vector-ref fd-data 0))
                                        (null? (vector-ref fd-data 1)))
                                   #f)
                                  ((pair? (vector-ref fd-data 1))
                                   (epoll_ctl epfd EPOLL_CTL_MOD fd (poll-type->events 'write) fd))
                                  ((pair? (vector-ref fd-data 0))
                                   (epoll_ctl epfd EPOLL_CTL_MOD fd (poll-type->events 'read) fd)))
                            (append wakeup ret))]
                         [else
                          (error who "Event on unknown fd" epfd fd)]))))
               ((fx=? i n)
                (set! num-waiting (fx- num-waiting (length ret)))
                ret))))
        ((cmd fd poll-type user-value)
         (case cmd
           ((add)
            ;; Add a file descriptor to the epoll set. Need to be
            ;; careful if the fd is already in there. Two fibers can
            ;; be waiting for the same fd.
            (let ((old-fd-data (hashtable-ref fds fd #f)))
              (match (or old-fd-data (vector '() '()))
                [(and #(readers writers) fd-data)
                 (set! num-waiting (fx+ num-waiting 1))
                 (if (eq? poll-type 'read)
                     (vector-set! fd-data 0 (cons user-value readers))
                     (vector-set! fd-data 1 (cons user-value writers)))
                 (let* ((read-events (if (null? (vector-ref fd-data 0))
                                         0
                                         (poll-type->events 'read)))
                        (write-events (if (null? (vector-ref fd-data 1))
                                          0
                                          (poll-type->events 'write)))
                        (events (fxior read-events write-events)))
                   (cond ((not old-fd-data)
                          ;; XXX: closed fds are automatically
                          ;; removed from the epoll set.
                          (add-fdes-finalizer! fd (lambda (fd)
                                                    (hashtable-delete! fds fd)))
                          (hashtable-set! fds fd fd-data)
                          (epoll_ctl epfd EPOLL_CTL_ADD fd events fd))
                         ((or (not (boolean=? (null? readers) (null? (vector-ref fd-data 0))))
                              (not (boolean=? (null? writers) (null? (vector-ref fd-data 1)))))
                          ;; The events mask has changed
                          (epoll_ctl epfd EPOLL_CTL_MOD fd events fd))))])))
           ((close)
            (sys_close epfd))
           (else
            (error who "Unhandled command" cmd))))))
    epoller))

(define (linux-current-ticks)
  ;; TODO: See if CLOCK_MONOTONIC_COARSE and the vDSO is better for this
  (let* ((x (make-bytevector sizeof-timespec))
         (_ (sys_clock_gettime CLOCK_BOOTTIME (bytevector-address x)))
         (seconds (bytevector-u64-native-ref x offsetof-timespec-tv_sec))
         (nanoseconds (bytevector-u64-native-ref x offsetof-timespec-tv_nsec)))
    (fx+ (fx* seconds 1000)
         (fxdiv nanoseconds #e1e+6))))

(define (linux-get-time clock)
  (let* ((x (make-bytevector sizeof-timespec))
         (_ (sys_clock_gettime clock (bytevector-address x)))
         (seconds (bytevector-u64-native-ref x offsetof-timespec-tv_sec))
         (nanoseconds (bytevector-u64-native-ref x offsetof-timespec-tv_nsec)))
    (values seconds nanoseconds)))

(define (linux-get-time-resolution clock)
  (let* ((x (make-bytevector sizeof-timespec))
         (_ (sys_clock_getres clock (bytevector-address x)))
         (seconds (bytevector-u64-native-ref x offsetof-timespec-tv_sec))
         (nanoseconds (bytevector-u64-native-ref x offsetof-timespec-tv_nsec)))
    (values seconds nanoseconds)))

(define (linux-process-setup)
  ;; XXX: Potential trouble here: https://cr.yp.to/unix/nonblock.html
  (define (set-fd-nonblocking fd)
    (let ((prev (sys_fcntl fd F_GETFL 0)))
      (when (eqv? 0 (fxand O_NONBLOCK prev))
        (sys_fcntl fd F_SETFL (fxior O_NONBLOCK prev)))))
  (define (terminal? fd)
    (let ((buf (make-bytevector sizeof-termios)))
      (and
        (let retry ()
          (sys_ioctl fd TCGETS (bytevector-address buf)
                     (lambda (errno)
                       (cond ((eqv? errno EINTR)
                              (retry))
                             ((eqv? errno ENOTTY)
                              #f)
                             (else
                              (raise
                                (condition
                                 (make-who-condition 'terminal?)
                                 (make-syscall-error 'ioctl fd 'TCGETS)
                                 (make-irritants-condition (list fd)))))))))
        #t)))
  (include/resolve ("loko" "runtime") "posixlib.scm")
  (set-fd-nonblocking STDIN_FILENO)
  (set-fd-nonblocking STDOUT_FILENO)
  (set-fd-nonblocking STDERR_FILENO)
  ($init-standard-ports (lambda (bv start count)
                          (posix-read STDIN_FILENO bv start count))
                        (lambda (bv start count)
                          (posix-write STDOUT_FILENO bv start count))
                        (lambda (bv start count)
                          (posix-write STDERR_FILENO bv start count))
                        (if (terminal? STDOUT_FILENO)
                            (buffer-mode line)
                            (buffer-mode block))
                        (eol-style lf))
  (port-file-descriptor-set! (current-input-port) STDIN_FILENO)
  (port-file-descriptor-set! (current-output-port) STDOUT_FILENO)
  (port-file-descriptor-set! (current-error-port) STDERR_FILENO)
  (init-set! 'open-i/o-poller linux-open-i/o-poller)
  (install-vfs 'delete-file posix-delete-file
               'file-exists? posix-file-exists?
               'open-file posix-open-file
               'set-file-mode posix-set-file-mode)
  (time-init-set! 'cumulative-process-time
                  (lambda () (linux-get-time CLOCK_THREAD_CPUTIME_ID)))
  (time-init-set! 'cumulative-process-time-resolution
                  (lambda () (linux-get-time-resolution CLOCK_THREAD_CPUTIME_ID)))
  (time-init-set! 'current-time (lambda () (linux-get-time CLOCK_REALTIME)))
  (time-init-set! 'current-time-resolution (lambda () (linux-get-time-resolution CLOCK_REALTIME)))
  (time-init-set! 'current-ticks linux-current-ticks))

(define (linux-process-init)
  (init-set! 'exit process-exit)
  (init-set! 'command-line (get-command-line))
  (init-set! 'environment-variables (get-environment))
  (init-set! 'machine-type '#(amd64 linux))
  (let ((pid (get-pid)))
    (case (pid-value pid)
      ((1)
       (linux-process-setup))
      (else
       (error '$init-process "Internal error: no code for this pid" pid)))))

(when (and (eq? ($boot-loader-type) 'scheme)
           (eq? (get-boot-loader) 'linux))
  (init-set! 'init linux-process-init)))
