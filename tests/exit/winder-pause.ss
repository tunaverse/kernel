#!kernel
(import (kernel) (exit log) (exit keeper) (exit user))

(on-exit (lambda () (exit/log:note! "configuration exiting")))

(dynamic-wind
  void
  (lambda () (exit))
  (lambda ()
    (suspend (lambda (resume) (fork-task (lambda (restore) (sleep (make-time 'time-duration 100000000 0)) (resume void)))))
    (exit/user:say-leaving)))
(exit/log:note! "never")
