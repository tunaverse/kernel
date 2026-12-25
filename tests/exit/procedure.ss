#!kernel
(import (kernel) (exit log) (exit keeper) (exit user))

(on-exit (lambda () (exit/log:note! "configuration exiting")))

(define (leave) (dynamic-wind void (lambda () (exit)) (lambda () (car '()))))
(leave)
(exit/log:note! "never")
