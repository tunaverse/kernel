(import (tuna) (timers) (exit log) (exit keeper) (exit user))

(on-exit (lambda () (exit/log:note! "configuration exiting")))

(import (exit place))
(join-task (fork-task (lambda (restore) (exit) (exit/log:note! "never"))))
(exit/log:note! "never")
