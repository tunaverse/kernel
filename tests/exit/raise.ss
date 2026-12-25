#!kernel
(import (kernel) (exit log) (exit keeper) (exit user))

(on-exit (lambda () (exit/log:note! "configuration exiting")))

(dynamic-wind void (lambda () (exit)) (lambda () (car '())))
(exit/log:note! "never")
