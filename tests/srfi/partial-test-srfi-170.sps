#!r6rs

(import
  (rnrs base (6))
  (only (rnrs io simple (6)) display newline)
  (only (srfi :170)          posix-time)
)

(display (posix-time))
(newline)
