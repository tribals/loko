; r7rs

(import
  (scheme base)
  (only (scheme write) display)
  (only (srfi :170)          posix-time)
)

(display (posix-time))
(newline)
