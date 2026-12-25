#!kernel
(plugin (exit user))
(import (exit log) (exit keeper))
(define (say-leaving) (exit/log:note! "leaving the task"))
(on-exit (lambda () (exit/log:note! "user exiting")))
