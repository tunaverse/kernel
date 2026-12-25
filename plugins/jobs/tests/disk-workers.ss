#!kernel
(import (kernel) (test) (test-runner) (jobs) (tables))

(jobs:define-disk-worker (names-of name input emit)
  (may-run-late)
  (emit (list name input)))

(jobs:define-disk-worker (echo name input emit receive)
  (emit (receive)))

(jobs:define-disk-worker (counted name input emit)
  (import (only (chezscheme) iota))
  (for-each emit (iota input)))

(jobs:define-disk-worker (opened name input emit)
  (call-with-input-file name get-line))

(jobs:define-disk-worker (collected name input emit receive)
  (let loop () (emit (receive)) (loop)))

(jobs:define-worker (plain input emit) (emit input))

(define (raised thunk)
  (guard (c [(message-condition? c) (list (condition-who c) (condition-message c))]) (thunk)))

(define (finished worker path input)
  (let ([values '()])
    (suspend
      (lambda (resume)
        (jobs:start worker path input
          (lambda (v) (set! values (cons (list v (current-owner)) values)))
          (lambda (ended) (resume (lambda () (cons ended (reverse values))))))))))

(test "a disk worker is given the names of a path or of several"
  (check-equal? '("/src/a.c" 1) (jobs:call names-of "/src/a.c" 1))
  (check-equal? '(("/a" "/b") 1) (jobs:call names-of '("/a" "/b") 1)))

(test "its values come in order, as the owner that started it, then its end"
  (let ([me (current-owner)])
    (check-equal? (cons #f (map (lambda (i) (list i me)) (iota 200))) (finished counted "/" 200))))

(test "it is sent values, and a stop ends it"
  (let* ([told '()] [note! (lambda (v) (set! told (cons v told)))]
         [first (jobs:start echo "/" #f note! note!)] [second (jobs:start echo "/" #f note! note!)])
    (check-equal? '(#t "#<job echo>") (list (jobs:job? first) (format "~s" first)))
    (jobs:send! first 'hello)
    (test-runner:wait-until (lambda () (= 2 (length told))))
    (check-equal? '(#f hello) told)
    (jobs:stop! second)
    (test-runner:wait-until (lambda () (= 3 (length told))))
    (check-equal? 'stopped (car told))
    (jobs:send! second 'late)
    (jobs:stop! second)))

(test "a value ten seconds old is lost, which its sender hears, and so is what follows it until jobs:go-on!; one that may be dropped goes alone, and one sent once the job has ended is lost too"
  (let* ([taken '()] [lost '()] [ended #f] [job (jobs:start collected "/" #f (lambda (v) (set! taken (append taken (list v)))) (lambda (e) (set! ended #t)))])
    (define (send! name age) (jobs:send-in-time! job name age (lambda (how) (set! lost (append lost (list (cons name how)))))))
    (send! 'a 9)
    (jobs:send-or-drop! job 'b 10)
    (send! 'c 0)
    (send! 'd 10)
    (send! 'e 0)
    (jobs:send-or-drop! job 'f 0)
    (jobs:send! job 'g)
    (jobs:go-on! job)
    (send! 'h 0)
    (test-runner:wait-until (lambda () (memq 'h taken)))
    (jobs:stop! job)
    (check-equal? '((a c f g h) ((d . not-done) (e . not-done))) (list taken lost))
    (test-runner:wait-until (lambda () ended))
    (send! 'i 0)
    (test-runner:wait-until (lambda () (= 3 (length lost))))
    (check-equal? '(i . not-done) (car (reverse lost)))))

(test "what it raises is reported and raised again in the task that waits"
  (let* ([caught #f]
         [reports (test-runner:reports-during
                    (lambda () (guard (c [(i/o-file-does-not-exist-error? c) (set! caught c)]) (jobs:call opened "/no/such" #f))))])
    (check-equal? (list caught) reports)
    (check-equal? "failed for ~a: ~(~a~)" (condition-message caught))
    (check-equal? "/no/such" (car (condition-irritants caught)))))

(test "the table of computers gets a job as plain data"
  (let ([job #f])
    (tables:set! jobs:computers "pretend"
      (lambda (name j on-value on-end)
        (set! job (cons name (vector->list j)))
        (spawn-task (lambda (restore) (on-value 'there) (on-end #f)))
        (values (lambda (v age on-lost) (void)) void void)))
    (check-equal? 'there (jobs:call names-of "/pretend:box:/src/a.c" 1))
    (check-equal? '("box" () (lambda (name input emit) (emit (list name input))) "/src/a.c" 1 #t) job)
    (jobs:call counted "/pretend:box:" 0)
    (check-equal? '("box" ((only (chezscheme) iota)) (lambda (name input emit) (for-each emit (iota input))) "/" 0 #f) job)
    (tables:remove! jobs:computers "pretend")))

(test "a missing path, a needless one, what is no path, two computers and one no plugin reaches raise"
  (check-equal? '(jobs:call "a worker for a disk takes a path, then its input") (raised (lambda () (jobs:call names-of 1))))
  (check-equal? '(jobs:start "a worker for a disk takes a path, then its input") (raised (lambda () (jobs:start names-of 1 void))))
  (check-equal? '(jobs:call "a worker made with jobs:define-worker takes no path") (raised (lambda () (jobs:call plain "/a" 1))))
  (check-equal? '(jobs:start "a worker made with jobs:define-worker takes no path") (raised (lambda () (jobs:start plain "/a" 1 void void))))
  (check-equal? '(jobs:call "not a path or a list of paths") (raised (lambda () (jobs:call names-of "a.c" 1))))
  (check-equal? '(jobs:call "not a path or a list of paths") (raised (lambda () (jobs:call names-of '() 1))))
  (check-equal? '(jobs:call "paths on several computers") (raised (lambda () (jobs:call names-of '("/a" "/none:x:/b") 1))))
  (check-equal? '(jobs:call "no plugin reaches this computer") (raised (lambda () (jobs:call names-of "/no:box:/b" 1)))))

(test "a computer's state is what its kind says of it, and there is none here or for a kind that says nothing"
  (tables:set! jobs:computer-states "pretend" (lambda (name) (string-append name " waiting")))
  (check-equal? '("box waiting" #f #f) (map jobs:computer-state '("/pretend:box:/a/b" "/a/b" "/none:x:/a")))
  (tables:remove! jobs:computer-states "pretend"))
