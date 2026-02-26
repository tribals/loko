;; -*-scheme-*-
;; Copyright © 2026 Vadym Kochan
;; SPDX-License-Identifier: EUPL-1.2+
(import
  (scheme base)
  (scheme write)
  (include-decl-relative foo))

(define result abc)
(define expect 123)

(write expect)
(display "\n")
(write result)
(display "\n")

(unless (equal? expect result)
  (error #f "test failure\n"))

(display "test ok\n")
