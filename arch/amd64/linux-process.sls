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

;; Blocking syscalls should be kept out of here.

(library (loko arch amd64 linux-process)
  (export)
  (import
    (rnrs)
    (srfi :98 os-environment-variables)
    (loko match)
    (loko system unsafe)
    (loko runtime fibers)
    (loko runtime scheduler)
    (only (loko runtime init) init-set!)
    (loko arch amd64 processes)
    (only (loko runtime io) $init-standard-ports $port-buffer-mode-set!
          port-file-descriptor-set! add-fdes-finalizer!)
    (only (loko runtime time) time-init-set!)
    (loko system $primitives)
    (loko arch amd64 linux-numbers)
    (loko arch amd64 linux-syscalls))

(define (linux-process-setup)
  ;; TODO: The syscalls that never return EAGAIN should be put on a
  ;; worker thread.
  (define NULL 0)
  (define (filename->c-string who fn)
    (string-for-each
     (lambda (c)
       (when (eqv? c #\nul)
         ;; The filename is not representable on Linux
         (raise (condition
                 (make-who-condition who)
                 (make-i/o-filename-error fn)))))
     fn)
    (string->utf8 (string-append fn "\x0;")))
  (define (make-syscall-i/o-error errno filename attempted-write?)
    (let ((filename (string-copy filename)))
      (cond ((or (eqv? errno ENOENT) (eqv? errno ENOTDIR))
             (make-i/o-file-does-not-exist-error filename))
            ((or (eqv? errno EROFS) (eqv? errno ETXTBSY))
             (make-i/o-file-is-read-only-error filename))
            ((eqv? errno EACCES)
             (if attempted-write?
                 (make-i/o-file-is-read-only-error filename)
                 (make-i/o-file-protection-error filename)))
            ((eqv? errno EEXIST)
             (make-i/o-file-already-exists-error filename))
            (else
             (make-i/o-filename-error filename)))))
  (define (linux-delete-file filename)
    (let ((fn (filename->c-string 'delete-file filename)))
      (let retry ()
        (sys_unlinkat AT_FDCWD (bytevector-address fn) 0
                      (lambda (errno)
                        (if (eqv? errno EINTR)
                            (retry)
                            (raise (condition
                                    (make-who-condition 'delete-file)
                                    (make-message-condition "Failed to delete the file")
                                    (make-irritants-condition (list filename))
                                    (make-syscall-i/o-error errno filename #f)
                                    (make-syscall-error 'delete-file errno))))))
        (values))))
  (define (linux-file-exists? filename)
    ;; XXX: This follows symlinks.
    (define F_OK 0)
    (let* ((fn (filename->c-string 'file-exists? filename))
           (status
            (let retry ()
              (sys_faccessat AT_FDCWD
                             (bytevector-address fn) F_OK
                             (lambda (errno)
                               (cond ((eqv? errno ENOENT) #f)
                                     ;; These are arguable. They hide errors in
                                     ;; some way.
                                     ((eqv? errno EACCES) #f)
                                     ((eqv? errno ENOTDIR) #f)
                                     ((eqv? errno EINTR) (retry))
                                     (else
                                      (raise
                                        (condition
                                         (make-who-condition 'file-exists?)
                                         (make-message-condition "Failed to check if the file exists")
                                         (make-irritants-condition (list filename))
                                         (make-syscall-i/o-error errno filename #f)
                                         (make-syscall-error 'faccessat errno))))))))))
      (eqv? 0 status)))
  (define (linux-open-file filename file-options buffer-mode who)
    (define no-create (enum-set-member? 'no-create file-options))
    (define no-fail (enum-set-member? 'no-fail file-options))
    (define no-truncate (enum-set-member? 'no-truncate file-options))
    (define create (not no-create))
    (define fail (not no-fail))
    (define truncate (not no-truncate))
    (let* ((fn (filename->c-string 'open-file-input-port filename))
           (flags (case who
                    ((open-file-output-port open-file-input/output-port)
                     (if (and fail create)
                         (fxior O_CREAT O_EXCL)
                         (if truncate
                             (if (and no-fail create)
                                 (fxior O_TRUNC O_CREAT)
                                 O_TRUNC)
                             (if (and no-fail create)
                                 O_CREAT
                                 0))))
                    (else 0)))
           (access-mode (case who
                          ((open-file-output-port) O_WRONLY)
                          ((open-file-input-port) O_RDONLY)
                          ((open-file-input/output-port) O_RDWR)))
           (fd (let retry ()
                 (sys_open (bytevector-address fn)
                           (fxior flags access-mode (fxior O_NOCTTY O_LARGEFILE O_NONBLOCK))
                           #o644
                           (lambda (errno)
                             (if (eqv? errno EINTR)
                                 (retry)
                                 (raise (condition
                                         (make-who-condition who)
                                         (make-message-condition "Failed to open the file")
                                         (make-irritants-condition (list filename))
                                         (make-syscall-i/o-error errno filename #f)
                                         (make-syscall-error 'open errno))))))))
           (position 0))
      (define (handle-read-error errno)
        (raise
          (condition
           (make-syscall-i/o-error errno filename #f)
           (make-syscall-error 'read errno))))
      (define (read! bv start count)
        (assert (fx<=? (fx+ start count) (bytevector-length bv)))
        (let ((status (let retry ()
                        (sys_read fd (fx+ (bytevector-address bv) start) count
                                  (lambda (errno)
                                    (cond ((eqv? errno EAGAIN)
                                           (wait-for-readable fd)
                                           (retry))
                                          ((eqv? errno EINTR)
                                           (retry))
                                          (else
                                           (handle-read-error errno))))))))
          (set! position (+ position status))
          status))
      (define (handle-write-error errno)
        (raise
          (condition
           (make-syscall-i/o-error errno filename #f)
           (make-syscall-error 'write errno))))
      ;; TODO! pwrite/pread
      (define (write! bv start count)
        (assert (fx<=? (fx+ start count) (bytevector-length bv)))
        (let ((status
               (let retry ()
                 (sys_write fd (fx+ (bytevector-address bv) start) count
                            (lambda (errno)
                              (cond ((eqv? errno EAGAIN)
                                     (wait-for-writable fd)
                                     (retry))
                                    ((eqv? errno EINTR)
                                     (retry))
                                    (else
                                     (handle-write-error errno))))))))
          (set! position (+ position status))
          status))
      (define (get-position)
        position)
      (define (set-position! off)
        (sys_lseek fd off SEEK_SET)
        (set! position off))
      (define (close)
        ;; TODO: Obviously closing should be done in some automated
        ;; manner as well. And closing can block, so it should be done
        ;; in another thread. XXX: Linux always closes the fd even if
        ;; this fails with EINTR.
        (sys_close fd (lambda (errno)
                        (unless (eqv? errno EINTR)
                          (raise
                            (make-who-condition 'close-port)
                            (make-message-condition "Error while closing the file")
                            (make-syscall-i/o-error errno filename #f)
                            (make-syscall-error 'close errno))))))
      (let ((p (case who
                 ((open-file-input-port)
                  (make-custom-binary-input-port filename read!
                                                 get-position set-position! close))
                 ((open-file-output-port)
                  (make-custom-binary-output-port filename write!
                                                  get-position set-position! close))
                 (else
                  (make-custom-binary-input/output-port filename read! write!
                                                        get-position set-position! close)))))
        ($port-buffer-mode-set! p buffer-mode)
        (port-file-descriptor-set! p fd)
        p)))
  (define (linux-open-i/o-poller)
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
                   (set! num-waiting (+ num-waiting 1))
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
  (define (sys$read fd bv start count)
    (assert (fx<=? (fx+ start count) (bytevector-length bv)))
    (let retry ()
      ;; TODO: For Linux 4.14+, use preadv2() with RWF_NOWAIT.
      (sys_read fd (fx+ (bytevector-address bv) start) count
                (lambda (errno)
                  (cond ((eqv? errno EAGAIN)
                         (wait-for-readable fd)
                         (retry))
                        ((eqv? errno EINTR)
                         (retry))
                        (else
                         (raise
                           (condition (make-syscall-error 'read errno)
                                      (make-irritants-condition
                                       (list fd 'bv start count))))))))))
  (define (sys$write fd bv start count)
    (assert (fx<=? (fx+ start count) (bytevector-length bv)))
    (let retry ()
      (sys_write fd (fx+ (bytevector-address bv) start) count
                 (lambda (errno)
                   (cond ((eqv? errno EAGAIN)
                          (wait-for-writable fd)
                          (retry))
                         ((eqv? errno EINTR)
                          (retry))
                         (else
                          (raise
                            (condition (make-syscall-error 'write errno)
                                       (make-irritants-condition
                                        (list fd 'bv start count))))))))))
  (define (linux-set-file-mode fn mode)
    (let ((path (filename->c-string 'set-file-mode fn)))
      (sys_fchmodat AT_FDCWD (bytevector-address path) mode)))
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
  (set-fd-nonblocking STDIN_FILENO)
  (set-fd-nonblocking STDOUT_FILENO)
  (set-fd-nonblocking STDERR_FILENO)
  ($init-standard-ports (lambda (bv start count)
                          (sys$read STDIN_FILENO bv start count))
                        (lambda (bv start count)
                          (sys$write STDOUT_FILENO bv start count))
                        (lambda (bv start count)
                          (sys$write STDERR_FILENO bv start count))
                        (if (terminal? STDOUT_FILENO)
                            (buffer-mode line)
                            (buffer-mode block))
                        (eol-style lf))
  (port-file-descriptor-set! (current-input-port) STDIN_FILENO)
  (port-file-descriptor-set! (current-output-port) STDOUT_FILENO)
  (port-file-descriptor-set! (current-error-port) STDERR_FILENO)
  (init-set! 'delete-file linux-delete-file)
  (init-set! 'file-exists? linux-file-exists?)
  (init-set! 'open-file linux-open-file)
  (init-set! 'open-i/o-poller linux-open-i/o-poller)
  (init-set! 'set-file-mode linux-set-file-mode)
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
