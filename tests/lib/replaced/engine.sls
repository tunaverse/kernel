#!kernel
(plugin (replaced engine))
(define (run thunk) ((make-engine thunk) 1000 list list))
