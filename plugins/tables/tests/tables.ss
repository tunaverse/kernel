#!kernel
(import (kernel) (test) (tables) (jobs) (rename (only (chezscheme) sleep) (sleep chez:sleep)))

(define (sleep-ms ms)
  (chez:sleep (make-time 'time-duration (* (mod ms 1000) 1000000) (quotient ms 1000))))

(define (raised-message thunk)
  (guard (c [#t (if (message-condition? c) (condition-message c) c)]) (thunk) #f))

(define (in-thread thunk)
  (let ([result #f])
    (join-task (fork-task (lambda (restore) (set! result (thunk)))))
    result))

;; The REPL's owner first acts after the configuration's, so it ranks
;; above it, as in a program.
(define init '(tables init))
(define repl '(tables repl))
(call-as-owner init void)
(call-as-owner repl void)

(tables:define-table keymap "Keys and what they do.")
(tables:define-table symbols-only)
(tables:define-table keymap-1 "Keys and what they do.")
(tables:define-table symbols-only-1)
(tables:define-table keymap-2 "Keys and what they do.")
(tables:define-table keymap-3 "Keys and what they do.")
(tables:define-table keymap-4 "Keys and what they do.")
(tables:define-table symbols-only-5)
(tables:define-table keymap-6 "Keys and what they do.")
(tables:define-table keymap-7 "Keys and what they do.")
(tables:define-table keymap-8 "Keys and what they do.")
(tables:define-table keymap-9 "Keys and what they do.")
(tables:define-table keymap-10 "Keys and what they do.")
(tables:define-table keymap-11 "Keys and what they do.")
(tables:define-table keymap-12 "Keys and what they do.")

(define table-set!
  (case-lambda
    [(t k) (call-as-owner repl (lambda () (tables:set! t k)))]
    [(t k v) (call-as-owner repl (lambda () (tables:set! t k v)))]))
(define (init-set! t k v) (call-as-owner init (lambda () (tables:set! t k v))))
(define (table-remove! t k) (call-as-owner repl (lambda () (tables:remove! t k))))
(define (init-remove! t k) (call-as-owner init (lambda () (tables:remove! t k))))
(define table-ref (case-lambda [(t k) (tables:ref t k)] [(t k d) (tables:ref t k d)]))
(define (table-owner t k)
  (let ([o (tables:owner t k)])
    (cond [(eq? o repl) 'repl] [(eq? o init) 'init] [o o] [else #f])))

(define-record-type point (fields x))

(define-record-type pair-point (fields x))

(record-type-equal-procedure (record-type-descriptor pair-point)
  (lambda (a b equal?) (equal? (pair-point-x a) (pair-point-x b))))

(record-type-hash-procedure (record-type-descriptor pair-point)
  (lambda (p hash) (hash (pair-point-x p))))

(test "a table is a table, with its documentation"
  (check (tables:table? keymap-1))
  (check (not (tables:table? car)))
  (check-equal? "Keys and what they do." (tables:documentation keymap-1))
  (check-equal? #f (tables:documentation symbols-only-1)))

(test "a table's name is its full name: its module's name and its own"
  (check-equal? 'jobs:computers (tables:name jobs:computers))
  (check-raises assertion-violation? (tables:name car)))

(test "tables:set! with no value sets #t, and tables:ref gives the default for a key with none"
  (table-set! keymap-2 'flag)
  (check-equal? #t (table-ref keymap-2 'flag))
  (check-equal? #f (table-ref keymap-2 'missing))
  (check-equal? 'none (table-ref keymap-2 'missing 'none)))

(test "the highest-ranked owner's entry is in effect, and a removal by a lower-ranked owner hides nothing"
  (init-set! keymap-3 'k 'init)
  (table-set! keymap-3 'k 'repl)
  (check-equal? 'repl (table-ref keymap-3 'k))
  (init-remove! keymap-3 'k)
  (check-equal? 'repl (table-ref keymap-3 'k)))

(test "evaluating tables:define-table again keeps the entries"
  (table-set! keymap-4 'kept 1)
  (eval '(tables:define-table keymap-4 "Keys and what they do.") (interaction-environment))
  (check-equal? 1 (table-ref keymap-4 'kept)))

(test "a table's version grows at each change to its entries and at its definition evaluated again, not at a read"
  (let ([v (tables:version keymap-12)])
    (table-set! keymap-12 'k 1)
    (check (> (tables:version keymap-12) v))
    (let ([v (tables:version keymap-12)])
      (table-ref keymap-12 'k)
      (tables:entries keymap-12)
      (check-equal? v (tables:version keymap-12))
      (table-remove! keymap-12 'k)
      (check (> (tables:version keymap-12) v)))
    (let ([v (tables:version keymap-12)])
      (eval '(tables:define-table keymap-12 "Keys and what they do.") (interaction-environment))
      (check (> (tables:version keymap-12) v))))
  (check-raises assertion-violation? (tables:version car)))

(test "a key of a kind the table has never held is not found, on any thread"
  (table-set! symbols-only-5 'a 1)
  (for-each
    (lambda (key)
      (check-equal? 'none (table-ref symbols-only-5 key 'none))
      (check-equal? 'none (in-thread (lambda () (table-ref symbols-only-5 key 'none)))))
    (list "a" #\a 1 '(a)))
  (check-equal? '((a . 1)) (tables:entries symbols-only-5)))

(test "keys of every kind are found by equal?"
  (let ([keys (list 'sym "str" #\c 42 #t #f '() (list 'C-c #\l 3) 1.5 (expt 10 30) (vector 1 "v") 1 1.0)])
    (for-each (lambda (k i) (table-set! keymap-6 k i)) keys (iota (length keys)))
    (for-each
      (lambda (k i)
        (check-equal? i (table-ref keymap-6 (if (string? k) (string-copy k) k)))
        (check-equal? 'repl (table-owner keymap-6 k)))
      keys (iota (length keys)))
    (check-equal? 'none (table-ref keymap-6 'other 'none))
    (check-equal? 'none (table-ref keymap-6 "other" 'none))
    (check-equal? 'none (table-ref keymap-6 2 'none))
    (check-equal? (map cons keys (iota (length keys))) (tables:entries keymap-6))
    (init-set! keymap-6 (string-copy "str") 'init)
    (check-equal? 1 (table-ref keymap-6 "str"))))

(test "procedures and records are keys by eq?, unless their type compares them otherwise"
  (let* ([f (lambda () 'f)] [g (lambda () 'g)] [a (make-point 1)] [b (make-point 1)]
         [c (make-pair-point 1)] [keys (list f a g keymap-7 b c)])
    (for-each (lambda (k i) (table-set! keymap-7 k i)) keys (iota (length keys)))
    (check-equal? (map cons keys (iota (length keys))) (tables:entries keymap-7))
    (check-equal? '(0 1 2 3 4 5) (map (lambda (k) (table-ref keymap-7 k)) keys))
    (check-equal? 5 (table-ref keymap-7 (make-pair-point 1)))
    (check-equal? 'none (table-ref keymap-7 (lambda () 'f) 'none))
    (check-equal? 'none (table-ref keymap-7 (make-point 1) 'none))
    (check-equal? '(0 4) (in-thread (lambda () (list (table-ref keymap-7 f) (table-ref keymap-7 b)))))
    (check-equal? 'repl (table-owner keymap-7 g))
    (table-remove! keymap-7 a)
    (table-remove! keymap-7 (make-pair-point 1))
    (check-equal? (list (cons f 0) (cons g 2) (cons keymap-7 3) (cons b 4)) (tables:entries keymap-7))))

(test "other threads read a table while the main thread adds keys"
  (table-set! keymap-8 'first 1)
  (let ([stop? #f] [bad 0] [reads 0] [reading 0] [mutex (make-mutex)])
    (define (reader)
      (fork-task
        (lambda (restore)
          (let loop ([n 0] [wrong 0] [last 0])
            (when (= n 1) (with-mutex mutex (set! reading (+ reading 1))))
            (if stop?
                (with-mutex mutex (set! bad (+ bad wrong)) (set! reads (+ reads n)))
                (let ([count (length (tables:entries keymap-8))])
                  (loop (+ n 1)
                        (if (and (eqv? 1 (table-ref keymap-8 'first)) (>= count last)) wrong (+ wrong 1))
                        count)))))))
    (let ([readers (list (reader) (reader) (reader))])
      ;; A busy machine may run no reader while the first keys are added,
      ;; so keys go on until every reader has read.
      (do ([i 0 (+ i 1)]) ((and (>= i 5000) (= 3 (with-mutex mutex reading))))
        (table-set! keymap-8 i (- i)))
      (set! stop? #t)
      (for-each join-task readers))
    (check-equal? 0 bad)
    (check (> reads 0))
    (check-equal? -4999 (in-thread (lambda () (table-ref keymap-8 4999))))))

(test "other threads read a table while the main thread re-sets and removes keys"
  (do ([k 0 (+ k 1)]) ((= k 10)) (table-set! keymap-9 k 0))
  (let ([stop? #f] [raised 0] [unbound 0] [reads 0] [reading 0] [mutex (make-mutex)])
    (define (reader)
      (fork-task
        (lambda (restore)
          (let loop ([n 0] [r 0] [u 0])
            (when (= n 1) (with-mutex mutex (set! reading (+ reading 1))))
            (if stop?
                (with-mutex mutex
                  (set! raised (+ raised r))
                  (set! unbound (+ unbound u))
                  (set! reads (+ reads n)))
                (case (guard (c [#t 'raised])
                        (let ([k (random 10)])
                          (do ([j 0 (fx+ j 1)]) ((fx= j 20))
                            (table-ref keymap-9 'removed)
                            (tables:owner keymap-9 'removed))
                          (and (table-ref keymap-9 k) (tables:owner keymap-9 k)
                               (<= 10 (length (tables:entries keymap-9)) 11))))
                  [(raised) (loop (+ n 1) (+ r 1) u)]
                  [(#f) (loop (+ n 1) r (+ u 1))]
                  [else (loop (+ n 1) r u)]))))))
    (let ([readers (list (reader) (reader) (reader) (reader))])
      (do ([i 1 (+ i 1)]) ((and (>= i 20000) (= 4 (with-mutex mutex reading))))
        (table-set! keymap-9 (fxmod i 10) i)
        (if (fxeven? i) (table-set! keymap-9 'removed i) (table-remove! keymap-9 'removed)))
      (set! stop? #t)
      (for-each join-task readers))
    (check-equal? 0 raised)
    (check-equal? 0 unbound)
    (check (> reads 0))))

(test "only the main thread changes tables"
  (for-each
    (lambda (thunk) (check-equal? "only the main thread makes changes" (in-thread (lambda () (raised-message thunk)))))
    (list (lambda () (table-set! keymap-10 'k 1))
          (lambda () (table-remove! keymap-10 'k))))
  (check-equal? '() (tables:entries keymap-10)))

(test "a cancel never leaves a table entry half made"
  (let ([cancelled 0])
    (do ([i 0 (+ i 1)]) ((= i 300))
      (let ([t (spawn-task
                 (lambda (restore)
                   (let loop ()
                     (do ([j 0 (fx+ j 1)]) ((fx= j 10))
                       (table-set! keymap-11 j j)
                       (init-set! keymap-11 j (- j))
                       (table-remove! keymap-11 j))
                     (loop))))])
        (fork-task (lambda (restore) (sleep-ms (random 3)) (cancel-task t)))
        (let-values ([(how detail) (join-task t)])
          (when (eq? how 'cancelled) (set! cancelled (+ cancelled 1))))))
    (check (> cancelled 250))
    (check (for-all (lambda (e) (memv (cdr e) (list (car e) (- (car e))))) (tables:entries keymap-11)))))

