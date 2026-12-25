#!kernel
(import (kernel) (test-runner) (exit log) (exit keeper) (exit user))

(on-exit (lambda () (exit/log:note! "configuration exiting")))

(import (rename (only (chezscheme) fork-thread) (fork-thread chez:fork-thread)))
(define returned? #f)
;; The thread may not yet have gone on from exit when the main thread
;; runs this.
(on-exit
  (lambda ()
    (exit/log:note!
      (guard (c [(error? c) "exit did not return"])
        (test-runner:wait-until (lambda () returned?))
        "exit returned"))))
(chez:fork-thread (lambda () (exit) (set! returned? #t)))
;; The main thread exits only when it next yields.
(suspend (lambda (resume) (void)))
(exit/log:note! "never")
