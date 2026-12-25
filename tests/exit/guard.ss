#!kernel
(import (kernel) (exit log) (exit keeper) (exit user))

(on-exit (lambda () (exit/log:note! "configuration exiting")))

(guard (c [#t (exit/log:note! "handler ran")])
  (dynamic-wind
    void
    (lambda () (dynamic-wind void (lambda () (exit)) (lambda () (car '()))))
    (lambda () (exit/user:say-leaving))))
(exit/log:note! "never")
