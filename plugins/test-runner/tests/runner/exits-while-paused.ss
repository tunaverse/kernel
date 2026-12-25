#!kernel
(import (kernel))

(spawn-task (lambda (restore) (exit)))
(suspend (lambda (resume) (void)))
