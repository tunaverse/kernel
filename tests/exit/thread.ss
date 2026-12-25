#!kernel
(import (kernel) (exit log) (exit keeper) (exit user))

(on-exit (lambda () (exit/log:note! "configuration exiting")))

(import (exit place))
(fork-task (lambda (restore) (exit) (exit/log:note! "never")))
;; The main thread exits only when it next yields, and a join of a task
;; already done does not yield.
(suspend (lambda (resume) (void)))
(exit/log:note! "never")
