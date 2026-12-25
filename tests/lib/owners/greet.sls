#!kernel
(plugin (owners greet))
(define (text name) (string-append "Hello, " name "!"))

(define (module-name) (this-module))
