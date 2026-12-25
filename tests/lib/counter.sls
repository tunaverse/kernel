#!kernel
(plugin counter)
(define %count 0)
(define (%spell n) "none")
(define (next!)
  (set! %count (+ %count 1))
  (list %count (%spell %count)))
(set! %spell (lambda (n) "one"))
