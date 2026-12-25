#!kernel
(import (kernel) (exit log) (exit keeper) (exit user))

(on-exit (lambda () (exit/log:note! "configuration exiting")))

;; As a watchdog would cancel a batch-ended that runs too long.
(advice-add! batch-ended
  (lambda (next)
    (exit/log:note! "batch-ended cancels itself")
    (cancel-task (current-task) 'watchdog)
    (suspend (lambda (resume) (void)))))

(exit)
