#!kernel
(import (kernel) (exit log) (exit keeper) (exit user))

(on-exit (lambda () (exit/log:note! "configuration exiting")))

(define changed (box "before"))

(advice-add! batch-ended (lambda (next) (exit/log:note! (format "batch ended: ~a" (unbox changed))) (next)))

(set-box! changed "changed in the exiting batch")
(exit)
