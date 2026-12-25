#!kernel
(plugin (hooks-test helper))
(define (mark calls) (set-box! calls (cons 'helper (unbox calls))))
