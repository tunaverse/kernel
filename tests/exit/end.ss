#!kernel
(import (kernel) (exit log) (exit keeper) (exit user))

(on-exit (lambda () (exit/log:note! "configuration exiting")))

(exit)
