#!kernel
(plugin (replaced unsafe))
(define (past-end) (vector-ref (vector 1 2 3) 10))

(define (call f) (f))
