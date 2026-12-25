#!kernel
(import (kernel) (test-runner) (exit log) (exit keeper) (exit user))

(on-exit (lambda () (exit/log:note! "configuration exiting")))

(define exiting? #f)
(define paused
  (spawn-task
    (lambda (restore)
      (guard (c [#t (exit/log:note! "handler ran") (spawn-task (lambda (restore) (exit/log:note! "new work")))])
        (dynamic-wind
          void
          (lambda () (suspend (lambda (resume) (void))))
          (lambda () (when exiting? (exit/user:say-leaving))))))))
(test-runner:wait-until (lambda () (eq? (task-state paused) 'paused)))
(set! exiting? #t)
(exit)
