#!kernel
(plugin (groucho words))
(import (spell))
(override-set! spell:language (lambda () "groucho"))
