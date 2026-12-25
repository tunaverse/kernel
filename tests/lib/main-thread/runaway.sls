#!kernel
(plugin (main-thread runaway))
(define (f) 1)
(cancel-task (current-task))
(let loop () (loop))
