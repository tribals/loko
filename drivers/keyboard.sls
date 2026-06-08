;; -*- mode: scheme; coding: utf-8 -*-
;; SPDX-License-Identifier: EUPL-1.2+
;; Copyright © 2019 Gwen Weinholt
#!r6rs

;;; Keyboard abstraction based on USB HID

;; This library contains a basic keyboard abstraction that handles the
;; channels for a keyboard driver.

;; There is also a keyboard manager. It can tie together multiple
;; keyboards (if so desired) and handles keymaps and LEDs.

(library (loko drivers keyboard)
  (export
    make-keyboard-press-event
    keyboard-press-event?
    keyboard-press-event-released?
    keyboard-press-event-pressed?
    keyboard-press-event-raw
    keyboard-press-event-hid-page
    keyboard-press-event-hid-usage
    keyboard-press-event-key
    keyboard-press-event-mods
    keyboard-press-event-char

    make-keyboard
    keyboard-event-channel
    keyboard-command-channel

    make-keyboard-manager
    make-managed-keyboard
    keyboard-manager-remove-keyboard)
  (import
    (rnrs (6))
    (rnrs mutable-pairs (6))
    (loko match)
    (loko system fibers)
    (loko drivers keymaps)
    (loko drivers usb hid-numbers))

(define-record-type keyboard-press-event
  (fields released? raw hid-page hid-usage
          key mods char))

(define (keyboard-press-event-pressed? ev)
  (not (keyboard-press-event-released? ev)))

(define-record-type keyboard
  (fields event-channel
          command-channel)
  (protocol
   (lambda (p)
     (case-lambda
       (()
        (p (make-channel) (make-channel)))
       ((event-channel)
        (p event-channel (make-channel)))))))

(define-record-type keyboard-manager
  (parent keyboard)
  (fields mux-event-channel
          (mutable number-keyboards))
  (protocol
   (lambda (p)
     (lambda ()
       ;; The manager's mux event channel is the one that the managed
       ;; keyboards send their events on. These are processed and
       ;; forwarded to the regular event channel.
       (let ((manager-kbd ((p) (make-channel) 0)))
         (spawn-fiber (lambda () (manager·keyboard manager-kbd)))
         manager-kbd)))))

;; Proxy keyboard driver that adds keymap lookup, tracks and updates
;; caps lock, etc., and can bind multiple keyboards together.
(define (manager·keyboard manager-kbd)
  (define (hid->key-symbol page usage)
    ;; FIXME: recover the key location
    (case page
      ((#x07)
       (cond ((assv usage
                    '((#x28 . KeyEnter)
                      (#x29 . KeyEscape)
                      (#x2a . KeyBackspace)
                      (#x2b . KeyTab)
                      (#x2c . KeySpace)
                      (#x2d . KeyMinus)
                      (#x2e . KeyEqual)
                      (#x2f . KeyLeftBrace)
                      (#x30 . KeyRightBrace)
                      (#x31 . KeyBackSlash)
                      (#x32 . KeyHashTilde)
                      (#x33 . KeySemicolon)
                      (#x34 . KeyApostrophe)
                      (#x35 . KeyGrave)
                      (#x36 . KeyComma)
                      (#x37 . KeyDot)
                      (#x38 . KeySlash)
                      (#x39 . KeyCapsLock)
                      (#x4a . KeyHome)
                      (#x4b . KeyPageUp)
                      (#x4c . KeyDelete)
                      (#x4d . KeyEnd)
                      (#x4e . KeyPageDown)
                      (#x4f . KeyArrowRight)
                      (#x50 . KeyArrowLeft)
                      (#x51 . KeyArrowDown)
                      (#x52 . KeyArrowUp)
                      (#x04 . KeyA)
                      (#x05 . KeyB)
                      (#x06 . KeyC)
                      (#x07 . KeyD)
                      (#x08 . KeyE)
                      (#x09 . KeyF)
                      (#x0a . KeyG)
                      (#x0b . KeyH)
                      (#x0c . KeyI)
                      (#x0d . KeyJ)
                      (#x0e . KeyK)
                      (#x0f . KeyL)
                      (#x10 . KeyM)
                      (#x11 . KeyN)
                      (#x12 . KeyO)
                      (#x13 . KeyP)
                      (#x14 . KeyQ)
                      (#x15 . KeyR)
                      (#x16 . KeyS)
                      (#x17 . KeyT)
                      (#x18 . KeyU)
                      (#x19 . KeyV)
                      (#x1a . KeyW)
                      (#x1b . KeyX)
                      (#x1c . KeyY)
                      (#x1d . KeyZ)
                      (#x1e . Key1)
                      (#x1f . Key2)
                      (#x20 . Key3)
                      (#x21 . Key4)
                      (#x22 . Key5)
                      (#x23 . Key6)
                      (#x24 . Key7)
                      (#x25 . Key8)
                      (#x26 . Key9)
                      (#x27 . Key0)
                      (#x3a . KeyF1)
                      (#x3b . KeyF2)
                      (#x3c . KeyF3)
                      (#x3d . KeyF4)
                      (#x3e . KeyF5)
                      (#x3f . KeyF6)
                      (#x40 . KeyF7)
                      (#x41 . KeyF8)
                      (#x42 . KeyF9)
                      (#x43 . KeyF10)
                      (#x44 . KeyF11)
                      (#x45 . KeyF12)
))
              => cdr)
             (else #f)))
      (else #F)))

  (define (leds/mods->list leds mods)
    (define (fxtest? mods mask)
      (not (eqv? 0 (fxand mods mask))))
    (filter values
            (list
              (and (fxtest? mods HID-modifiers-Control) 'KeyModCtrl)
              (and (fxtest? mods HID-modifiers-Shift) 'KeyModShift)
              (and (fxtest? mods HID-modifiers-Alt) 'KeyModAlt)
              (and (fxtest? mods HID-modifiers-GUI) 'KeyModMeta)
              #;(and (fxtest? mods HID-modifiers-AltGr) 'KeyModAltGraph)
              #;(and (fxbit-set? leds HID-LED-Caps-Lock) 'KeyModCapsLock)
              #;(and (fxbit-set? leds HID-LED-Num-Lock) 'KeyModNumLock)
              #;(and (fxbit-set? leds HID-LED-Scroll-Lock) 'KeyModScrollLock))))

  (define (broadcast cmd keyboards)
    (for-each (lambda (kbd+state)
                (put-message (keyboard-command-channel (car kbd+state)) cmd))
              keyboards))
  ;; All managed keyboards have their own state (kbd* is an alist of
  ;; keyboard to state). They all share LEDs and modifier states. This
  ;; allows a user to have e.g. a foot pedal for their shift key.
  (let loop ((kbd* '()) (leds 0) (mods 0))
    (let lp-kbd ((kbd* kbd*))
      (match (perform-operation
              (choice-operation (wrap-operation
                                 (get-operation
                                  (keyboard-command-channel manager-kbd))
                                 (lambda (x) (cons 'cmd x)))
                                (wrap-operation
                                 (get-operation
                                  (keyboard-manager-mux-event-channel manager-kbd))
                                 (lambda (x) (cons 'event x)))))
        [('cmd . cmd)
         (match cmd
           ;; This handler adds two commands for adding and removing
           ;; keyboards from the handler. Everything else is broadcast
           ;; to all real keyboards.
           [('new-keyboard . new-kbd)
            (let ((kbd* (cons (cons new-kbd (make-keymap-state current-keymap))
                               (remp (lambda (x) (eq? (car x) new-kbd)) kbd*))))
              (keyboard-manager-number-keyboards-set! manager-kbd (length kbd*))
              (lp-kbd kbd*))]
           [('remove-keyboard . old-kbd)
            (let ((kbd* (remp (lambda (x) (eq? (car x) old-kbd)) kbd*)))
              (keyboard-manager-number-keyboards-set! manager-kbd (length kbd*))
              (lp-kbd kbd*))]
           [else
            (broadcast cmd kbd*)
            (lp-kbd kbd*)])]
        [('event . event)
         (match event
           [(kbd . kbd-event)
            (cond ((assq kbd kbd*) =>
                   (lambda (kbd+state)
                     ;; We received an event from one of the managed
                     ;; keyboards. Let the keymap process it and
                     ;; record the new state. The keymap will fill in
                     ;; an interpretation of the key event, such as
                     ;; which character the press corresponds to.
                     (let-values ([(state^ leds^ mods^ mapping)
                                   (map-key (cdr kbd+state) leds mods kbd-event)])
                       (match kbd-event
                         [#(make/break raw page usage _)
                          (let ((event^ (make-keyboard-press-event
                                          (eq? make/break 'break) raw page usage
                                          (hid->key-symbol page usage) (leds/mods->list leds^ mods^) mapping)))
                            (put-message (keyboard-event-channel manager-kbd) event^))])
                       (set-cdr! kbd+state state^)
                       (unless (fx=? leds leds^)
                         (broadcast `(set-leds ,leds^) kbd*))
                       (loop kbd* leds^ mods^))))
                  (else
                   ;; Unknown keyboard... should not happen.
                   (put-message (keyboard-event-channel manager-kbd) event)
                   (loop kbd* leds mods)))]
           [else
            (put-message (keyboard-event-channel manager-kbd) event)
            (loop kbd* leds mods)])]))))

;; Make a new keyboard that is managed by the given manager. The event
;; channel of the new keyboard is directed to the manager's event
;; channel, so all managed keyboards appear to be the same.
(define (make-managed-keyboard manager)
  (let ((kbd (make-keyboard (keyboard-manager-mux-event-channel manager))))
    (put-message (keyboard-command-channel manager) `(new-keyboard . ,kbd))
    kbd))

;; Remove a keyboard from a keyboard manager
(define (keyboard-manager-remove-keyboard manager-kbd kbd)
  (put-message (keyboard-command-channel manager-kbd) `(remove-keyboard . ,kbd))))
