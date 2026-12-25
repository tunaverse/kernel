#!kernel
(import (kernel) (test) (plugins) (plugins-test))

;; Each try asks for a second cancel while the first is reported, after a
;; random number of calls, so that it lands anywhere in the report and in
;; what follows it.
(define asked? #f)
(define (burn n) (if (fx= n 0) 0 (fx+ 1 (burn (fx- n 1)))))
(define (take-cancel) (guard (c [(cancelled? c) #f]) (burn 3000)))
(define (pauses?) (guard (c [#t #f]) (suspend (lambda (resume) (resume (lambda () #t))))))
(define runaway '((define (f) 2) (cancel-task (current-task)) (let loop () (loop))))

(test "a cancel while a module's failed first load is reported never leaves the module's body counted as running"
  (define (cancel-again report c)
    (cond
      [(not (cancelled? c)) (report c)]
      [(not asked?)
       (set! asked? #t)
       (cancel-task (current-task))
       (guard (q [(cancelled? q) #f]) (burn (random 1500)))]))
  (define left-running 0)
  ;; A module whose body failed stays failed, so each try loads one of its
  ;; own.
  (define (try name)
    (set! asked? #f)
    (guard (c [(cancelled? c) #f])
      (call/cc
        (lambda (k)
          (with-exception-handler
            (lambda (c) (report c) (k #f))
            (lambda () (load-module! name))))))
    (take-cancel)
    (unless (pauses?) (set! left-running (+ left-running 1))))
  (let ([names (map (lambda (i) (list (string->symbol (format "looper~a" i)))) (iota 200))])
    (for-each (lambda (name) (plugins-test:write-lib-module! name runaway)) names)
    (advice-add! report cancel-again)
    (for-each (lambda (name) (guard (c [(cancelled? c) #f]) (try name))) names))
  (advice-remove! report cancel-again)
  (check-equal? 0 left-running))

