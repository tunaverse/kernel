#!kernel
(import (kernel) (test-runner) (exit log) (exit keeper) (exit user))

(on-exit (lambda () (exit/log:note! "configuration exiting")))

(define exiting? #f)
(define paused
  (spawn-task
    (lambda (restore)
      (dynamic-wind
        void
        (lambda () (suspend (lambda (resume) (void))))
        (lambda () (when exiting? (exit/user:say-leaving) (exit 9)))))))
(test-runner:wait-until (lambda () (eq? (task-state paused) 'paused)))
(set! exiting? #t)
(exit)
