#!kernel
(import (test))

(define (doubled-slash? s)
  (let loop ([i 1])
    (and (< i (string-length s))
         (or (and (char=? #\/ (string-ref s i)) (char=? #\/ (string-ref s (- i 1))))
             (loop (+ i 1))))))

(test "the home a run made has no doubled slash"
  (check (not (doubled-slash? (getenv "HOME")))))
