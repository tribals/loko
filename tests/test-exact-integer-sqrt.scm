; R7RS program
;
; timings in the same Linux-VM (x86_64):
;   * 63.9s Chibi 0.11.0
;   * 11.2s Gauche 0.9.15
;   *  3.7s Guile 3.0.10 (from cache)
;   *  2.5s Kawa 3.1
;   *  1.7s Loko 0.12.2+ (compiled binary)
;
;; SPDX-License-Identifier: EUPL-1.2+
;; This file is a part of Loko Scheme, an R6RS Scheme system
;; Copyright © 2025 Gwen Weinholt

(import
  (scheme base)
  (scheme write)
  (only (rnrs arithmetic fixnums (6)) greatest-fixnum)
)

(define MAX-EXPONENT 24) ; <---- test all [-2, 2^MAX-EXPONENT]


(define falsify-test-exact-integer-sqrt (lambda (iX)
  ; returns either #f (if test test succeeds) or a symbol describing the error cause
  (let ( (fnSquare   (lambda (iN) (* iN iN)))
         (fnWrapSqrt (lambda (iN) (guard (anycondition (#t (values #f #f)))
                                         (exact-integer-sqrt iN))))  )
    (let-values ( ((iSqrt iRest) (fnWrapSqrt iX))  )
      (cond
        ( (not (integer? iSqrt))
          (if (< iX 0)
            #f           ; both R6RS and R7RS do NOT require to return complex number for negative input (as Chibi does)
            'error-0  )) ; some other error was caught, report as failed
        ( (or (< iSqrt 0) (< iRest 0))
          ; '(exact-integer-sqrt k)' does not return "two non-negative exact integers s and r ..."
          'error-1 )
        ( (not (= iX (+ (fnSquare iSqrt) iRest)))
          ; violates required "... where k = s^2 + r ..."
          'error-2 )
        ( (<= (fnSquare (+ 1 iSqrt)) iX)
          ; violates "... k < (s + 1)^2"
          'error-3 )
        ( else
          #f )))) ))

(define pow (lambda (iBase iExponent)  ; calculate 2^iExponent
  ; for better compatibility with R7RS-only Schemes we do not use (fxarithmetic-shift-left) for 2^x special case
  ; note: we do not handle the pathological iExponent<0 case!
  (let loop ( (iCur 0)
              (iRes 1) )
    (if (>= iCur iExponent)
      iRes
      (loop (+ 1 iCur) (* iBase iRes)) )) ))


; main program
(let ( (sError (falsify-test-exact-integer-sqrt (greatest-fixnum))) )
  (when sError 
    (display "failed for (greatest-fixnum), reason=")
    (display (symbol->string sError))
    (newline) ))

(display 
  (let ( (iMax (pow 2 MAX-EXPONENT)) )
    (do ( (iCur -2 (+ 1 iCur)) )         ; start by testing some negative numbers!
        ( (> iCur iMax) 'testCompleted)
      (let ( (sError (falsify-test-exact-integer-sqrt iCur)) )
        (when sError 
          (display "failed for iCur=")  
          (display (number->string iCur))
          (display ", reason=")
          (display (symbol->string sError))
          (newline) )))))

(newline)
