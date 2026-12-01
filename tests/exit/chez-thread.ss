(import (tuna) (timers) (exit log) (exit keeper) (exit user))

(on-exit (lambda () (exit/log:note! "configuration exiting")))

(import (rename (only (chezscheme) fork-thread) (fork-thread chez:fork-thread)))
(define returned? #f)
(on-exit (lambda () (exit/log:note! (if returned? "exit returned" "exit did not return"))))
(chez:fork-thread (lambda () (exit) (set! returned? #t)))
(timers:sleep 5)
(exit/log:note! "never")
