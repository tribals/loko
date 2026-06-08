;; -*- mode: scheme; coding: utf-8 -*-
;; SPDX-License-Identifier: EUPL-1.2+
;; Copyright © 2019 Gwen Weinholt
#!r6rs

;;; Mouse abstraction

;; This library contains a basic mouse abstraction that handles the
;; channels for a mouse driver.

;; There is also a mouse manager. It can tie together multiple
;; mice (if so desired) and process the events.

(library (loko drivers mouse)
  (export
    make-mouse
    mouse-event-channel
    mouse-command-channel

    make-mouse-press-event
    mouse-press-event?
    ;; the value is from the USB HID Page Button (0x9)
    mouse-press-event-button-id
    ;; symbolic name: ButtonLeft, ButtonRight, ButtonMiddle or Button{N}
    mouse-press-event-button
    mouse-press-event-released?
    mouse-press-event-pressed?

    mouse-button-id->name

    make-mouse-motion-event
    mouse-motion-event?
    mouse-motion-event-x
    mouse-motion-event-y
    mouse-motion-event-z
    mouse-motion-event-relative?
    mouse-motion-event-absolute?

    make-mouse-manager
    make-managed-mouse
    mouse-manager-remove-mouse)
  (import
    (rnrs (6))
    (loko match)
    (loko system fibers))

(define-record-type mouse-motion-event
  (fields x y z relative?))

(define (mouse-motion-event-absolute? ev)
  (not (mouse-motion-event-relative? ev)))

(define-record-type mouse-press-event
  (fields button-id button released?))

(define (mouse-press-event-pressed? ev)
  (not (mouse-press-event-released? ev)))

(define-record-type mouse
  (fields event-channel
          command-channel)
  (protocol
   (lambda (p)
     (case-lambda
       (()
        (p (make-channel) (make-channel)))
       ((event-channel)
        (p event-channel (make-channel)))))))

(define-record-type mouse-manager
  (parent mouse)
  (fields mux-event-channel
          (mutable number-mice))
  (protocol
   (lambda (p)
     (lambda ()
       (let ((manager-mouse ((p) (make-channel) 0)))
         (spawn-fiber (lambda () (manager·mouse manager-mouse)))
         manager-mouse)))))

;; TODO: Make it possible to remap the buttons
(define (mouse-button-id->name id)
  (case id
    ((1) 'ButtonLeft)
    ((2) 'ButtonRight)
    ((3) 'ButtonMiddle)
    (else (string->symbol (string-append "Button" (number->string id))))))

;; Proxy mouse driver that adds keymap lookup, tracks and updates
;; caps lock, etc., and can bind multiple mice together.
(define (manager·mouse manager-mouse)
  (define (broadcast cmd mice)
    (for-each (lambda (mouse)
                (put-message (mouse-command-channel mouse) cmd))
              mice))
  (let lp ((real* '()) (leds 0) (mods 0) (prev-buttons 0))
    (match (perform-operation
            (choice-operation (wrap-operation
                               (get-operation
                                (mouse-command-channel manager-mouse))
                               (lambda (x) (cons 'cmd x)))
                              (wrap-operation
                               (get-operation
                                (mouse-manager-mux-event-channel manager-mouse))
                               (lambda (x) (cons 'event x)))))
      [('cmd . cmd)
       (match cmd
         ;; This handler adds two commands for adding and removing
         ;; mice from the handler. Everything else is broadcast
         ;; to all real mice.
         [('new-mouse . new-mouse)
          (let ((real* (cons new-mouse (remq new-mouse real*))))
            (mouse-manager-number-mice-set! manager-mouse (length real*))
            (lp real* leds mods prev-buttons))]
         [('remove-mouse . old-mouse)
          (let ((real* (remq old-mouse real*)))
            (mouse-manager-number-mice-set! manager-mouse (length real*))
            (lp real* leds mods prev-buttons))]
         [else
          (broadcast cmd real*)
          (lp real* leds mods prev-buttons)])]
      [('event . event)
       ;; TODO: Detect click, double click and keep track of the position
       (let ((xd (vector-ref event 0))
             (yd (vector-ref event 1))
             (zd (vector-ref event 2))
             (buttons (vector-ref event 3)))
         (let ((button-changes (bitwise-xor prev-buttons buttons)))
           (cond
             ((eqv? 0 button-changes)     ;only motion
              (put-message (mouse-event-channel manager-mouse) (make-mouse-motion-event xd yd zd #t)))
             (else
              (let lp ((button-changes button-changes))
                (unless (eqv? button-changes 0)
                  (let* ((button (bitwise-first-bit-set button-changes))
                         (released? (if (bitwise-bit-set? buttons button) #f #t))
                         (button-id (fx+ button 1))
                         (button-name (mouse-button-id->name button-id)))
                    (put-message (mouse-event-channel manager-mouse) (make-mouse-press-event button-id button-name released?))
                    (lp (bitwise-and button-changes
                                     (bitwise-not
                                      (bitwise-arithmetic-shift-left 1 button))))))))))
         (lp real* leds mods buttons))])))

;; Make a new mouse that is managed by the given manager. The event
;; channel of the new mouse is directed to the manager's event
;; channel, so all managed mice appear to be the same.
(define (make-managed-mouse manager)
  (let ((mouse (make-mouse (mouse-manager-mux-event-channel manager))))
    (put-message (mouse-command-channel manager) `(new-mouse . ,mouse))
    mouse))

;; Remove a mouse from a mouse manager
(define (mouse-manager-remove-mouse manager-mouse mouse)
  (put-message (mouse-command-channel manager-mouse) `(remove-mouse . ,mouse))))
