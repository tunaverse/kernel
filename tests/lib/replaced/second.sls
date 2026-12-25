#!kernel
(plugin (replaced second))
(import (rename (only (chezscheme) exit) (exit chez:exit)))
(import (only (chezscheme) sleep car))
(define x 1)
