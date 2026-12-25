#!kernel
(import (kernel) (exit log) (exit keeper) (exit user))

(on-exit (lambda () (exit/log:note! "configuration exiting")))

(define wait-in-c
  (begin (load-shared-object #f) (foreign-procedure __collect_safe "sleep" (unsigned) unsigned)))
(suspend (lambda (resume) (fork-task (lambda (restore) (resume void) (wait-in-c 60)))))
(exit)
