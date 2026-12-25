#!kernel
(plugin (main-thread pauser))
(define x (suspend (lambda (resume) (resume (lambda () 1)))))
