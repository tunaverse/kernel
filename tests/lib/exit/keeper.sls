#!kernel
(plugin (exit keeper))
(import (exit log))
(on-exit (lambda () (exit/log:note! "keeper exiting")))
