#!kernel
(import (kernel) (exit log) (exit keeper) (exit user))

(on-exit (lambda () (exit/log:note! "configuration exiting")))

(import (prefix (only (chezscheme) dynamic-wind) chez:))
(guard (c [#t (exit/log:note! "handler ran")])
  (chez:dynamic-wind void (lambda () (exit)) (lambda () (car '()))))
(exit/log:note! "the task goes on")
(suspend (lambda (resume) (fork-task (lambda (restore) (sleep (make-time 'time-duration 50000000 0)) (resume void)))))
(exit/log:note! "after a pause")
