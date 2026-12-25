#!kernel
(import (kernel) (exit log) (exit keeper) (exit user))

(on-exit (lambda () (exit/log:note! "configuration exiting")))

;; The thread's task is in its body before exit begins, so exit's
;; stop lands there and its after-thunk runs.
(suspend
  (lambda (resume)
    (fork-task
      (lambda (restore)
        (dynamic-wind
          void
          (lambda () (resume void) (suspend (lambda (resume) (void))))
          (lambda ()
            (exit/log:note! "thread's after-thunk waits")
            (suspend (lambda (resume) (void)))))))))
(exit)
