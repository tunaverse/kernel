#!kernel
(import (kernel) (exit log) (exit keeper) (exit user))

(on-exit (lambda () (exit/log:note! "configuration exiting")))

(advice-add! batch-ended
  (lambda (next)
    (exit/log:note! "batch-ended waits")
    (suspend (lambda (resume) (void)))))

(exit)
