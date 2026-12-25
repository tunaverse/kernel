#!kernel
(import (kernel) (test) (test-runner))

(define (raised thunk) (guard (c [#t c]) (thunk) #f))

(test "a wait that does not hold within 30 s raises with what it last saw"
  (let* ([reads 0]
         [until (spawn-task
                  (lambda (restore)
                    (raised (lambda () (test-runner:wait-until (lambda () #f) (lambda () 'last-seen))))))]
         [value (spawn-task
                  (lambda (restore)
                    (raised (lambda () (test-runner:wait-for-value 'never (lambda () (set! reads (+ reads 1)) reads))))))])
    (let ([c (test-runner:join until)])
      (check-equal? 'test-runner:wait-until (condition-who c))
      (check-equal? 'last-seen (cadr (condition-irritants c))))
    (let ([c (test-runner:join value)])
      (check-equal? 'test-runner:wait-for-value (condition-who c))
      (check-equal? (list 'never reads) (condition-irritants c)))))
