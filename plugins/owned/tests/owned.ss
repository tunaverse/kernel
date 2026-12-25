#!kernel
(import (kernel) (test) (test-runner) (owned))

(define numbers (owned:make 'owned-test-numbers))

(define (values-of key) (map owned:entry-value (owned:key-entries numbers key)))

(test "owned:make gives the same set for a name"
  (check (owned:set? numbers))
  (check (not (owned:set? 'numbers)))
  (check-equal? numbers (owned:make 'owned-test-numbers)))

(test "each owner has one entry per key, keys compare with equal?, and entries are listed lowest-ranked first"
  (let* ([low '(owned low)] [high '(owned high)])
    (call-as-owner low (lambda () (owned:add! numbers "one" 1) (owned:add! numbers "one" 11)))
    (call-as-owner high (lambda () (owned:add! numbers (string-copy "one") 2)))
    (check-equal? '(11 2) (values-of "one"))
    (let ([entry (car (owned:key-entries numbers "one"))])
      (check (owned:entry? entry))
      (check-equal? low (owned:entry-owner entry))
      (check-equal? "one" (owned:entry-key entry)))))

(test "a removal hides the entries of owners ranked below it, made before or after, until its owner withdraws it"
  (let* ([low '(owned hidden low)] [mid '(owned hidden mid)] [high '(owned hidden high)])
    (call-as-owner low (lambda () (owned:add! numbers 'k 'low)))
    (call-as-owner mid (lambda () (owned:remove! numbers 'k)))
    (call-as-owner high (lambda () (owned:add! numbers 'k 'high)))
    (check-equal? '(high) (values-of 'k))
    (call-as-owner mid (lambda () (owned:withdraw! numbers 'k)))
    (check-equal? '(low high) (values-of 'k))))

(test "owned:entries lists every entry in effect, by owner rank, then each owner's order"
  (let* ([low '(owned all low)] [high '(owned all high)] [set (owned:make 'owned-test-all)])
    (call-as-owner low void)
    (call-as-owner high (lambda () (owned:add! set 'a 'high-a)))
    (call-as-owner low (lambda () (owned:add! set 'b 'low-b) (owned:add! set 'c 'low-c)))
    (check-equal? '(low-b low-c high-a) (map owned:entry-value (owned:entries set)))))

(test "a removal of a key compared by eq? is held weakly"
  (let ([o '(owned weak)] [probe (weak-cons #f #f)])
    (call-as-owner o
      (lambda ()
        (let ([key (let ([n (random 10)]) (lambda () n))])
          (set-car! probe key)
          (owned:remove! numbers key))))
    (test-runner:collect-garbage)
    (check (bwp-object? (car probe)))))

(test "sets change only on the main thread, as an owner that is not the kernel"
  (let ([o '(owned threaded)])
    (check-raises assertion-violation?
      (let ([raised #f])
        (join-task (fork-task (lambda (restore) (guard (c [#t (set! raised c)]) (call-as-owner o (lambda () (owned:add! numbers 't 1)))))))
        (raise raised)))
    (check-raises assertion-violation? (call-as-owner '(kernel) (lambda () (owned:add! numbers 't 1))))))
