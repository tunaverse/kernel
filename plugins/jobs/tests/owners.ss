#!kernel
(import (kernel) (test) (test-runner) (timers) (jobs) (jobs-test) (jobs-test client) (jobs-test searcher))

(define notes '())

(define (note! x) (set! notes (cons x notes)))

(define (taken!) (let ([l (reverse notes)]) (set! notes '()) l))

(define (home-file name) (string-append (getenv "HOME") "/" name))

(test "a job started while a module's body runs belongs to the module"
  (test-runner:wait-until (lambda () (pair? (jobs-test/client:from-the-body))))
  (check-equal? '(started-in-the-body) (jobs-test/client:from-the-body)))

(test "a raise is reported as the owner that started the job"
  (let ([owner-of-report (lambda (thunk)
                           (let ([owner #f])
                             (let ([keep (lambda (next c) (set! owner (task-owner (current-task))))])
                               (advice-add! report keep)
                               (thunk)
                               (test-runner:wait-until (lambda () owner))
                               (advice-remove! report keep)
                               owner)))])
    (check-equal? (current-owner) (owner-of-report (lambda () (jobs-test:finished jobs-test/client:fails 1))))
    (let ([client '(jobs-test client)])
      (check-equal? client
        (owner-of-report (lambda () (call-as-owner client (lambda () (jobs-test:finished jobs-test/client:fails 1)))))))))

(define (start-searching! path)
  (call-as-owner '(jobs-test searcher)
    (lambda () (jobs:start jobs-test/searcher:count-slowly path note! (lambda (ended) (note! (list 'ended ended)))))))

