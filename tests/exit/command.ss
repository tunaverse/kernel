(import (tuna) (timers) (exit log) (exit keeper) (exit user))

(on-exit (lambda () (exit/log:note! "configuration exiting")))

(import (commands))
(commands:define-command (leave) "Exits." (dynamic-wind void (lambda () (exit)) (lambda () (car '()))))
(commands:run leave)
(exit/log:note! "never")
