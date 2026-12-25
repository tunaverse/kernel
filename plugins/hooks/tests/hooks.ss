#!kernel
(import (kernel) (test) (test-runner) (hooks) (scopes) (rename (only (chezscheme) sleep) (sleep chez:sleep)))

(define (sleep-ms ms)
  (chez:sleep (make-time 'time-duration (* (mod ms 1000) 1000000) (quotient ms 1000))))

(define (in-thread thunk)
  (let ([result #f])
    (join-task (fork-task (lambda (restore) (set! result (thunk)))))
    result))

(define (raised-message thunk)
  (guard (c [#t (if (message-condition? c) (condition-message c) c)]) (thunk) #f))

(define (marker n) (lambda (calls) (set-box! calls (cons n (unbox calls)))))

(define markers (map marker (iota 6)))

(define (calls hook . arguments)
  (let ([seen (box '())])
    (apply hook seen arguments)
    (reverse (unbox seen))))

(define (as-test-owner thunk) (call-as-owner '(test) thunk))

(hooks:define-hook changed "Called with a box of calls.")
(hooks:define-hook changed-1 "Called with a box of calls.")
(hooks:define-hook changed-2 "Called with a box of calls.")
(hooks:define-hook changed-3 "Called with a box of calls.")
(hooks:define-hook changed-4 "Called with a box of calls.")
(hooks:define-hook changed-5 "Called with a box of calls.")
(hooks:define-hook changed-6 "Called with a box of calls.")
(hooks:define-hook changed-7 "Called with a box of calls.")
(hooks:define-hook changed-8 "Called with a box of calls.")
(hooks:define-hook changed-9 "Called with a box of calls.")
(hooks:define-hook changed-10 "Called with a box of calls.")
(hooks:define-hook changed-11 "Called with a box of calls.")
(hooks:define-hook changed-12 "Called with a box of calls.")
(hooks:define-hook changed-13 "Called with a box of calls.")
(hooks:define-hook changed-14 "Called with a box of calls.")
(hooks:define-hook undocumented)
(hooks:define-hook warned)


(test "a call runs entries by depth, then owner rank, then the order each owner added them"
  (let* ([low '(order low)] [high '(order high)])
    (call-as-owner low void)
    (call-as-owner high (lambda () (hooks:add! changed-1 (marker 'high-1)) (hooks:add! changed-1 (marker 'high-deep) -1)))
    (call-as-owner low (lambda () (hooks:add! changed-1 (marker 'low-1)) (hooks:add! changed-1 (marker 'low-2))))
    (call-as-owner low (lambda () (hooks:add! changed-1 (marker 'low-shallow) 1)))
    (check-equal? '(high-deep low-1 low-2 high-1 low-shallow) (calls changed-1))))

(test "hooks:add! of a procedure already added replaces the owner's entry for it"
  (let ([o '(replacing)] [twice (marker 'twice)])
    (call-as-owner o
      (lambda ()
        (hooks:add! changed-2 (marker 'other))
        (hooks:add! changed-2 twice -1)
        (hooks:add! changed-2 twice 1)))
    (check-equal? '(other twice) (calls changed-2))))

(test "an entry runs as the owner that added it"
  (let ([o '(entry owner)] [seen #f])
    (call-as-owner o (lambda () (hooks:add! changed-3 (lambda (calls) (set! seen (current-owner))))))
    (calls changed-3)
    (check-equal? o seen)))

(test "a hook is a hook, with its documentation"
  (check (hooks:hook? changed-4))
  (check (not (hooks:hook? car)))
  (check-equal? "Called with a box of calls." (hooks:documentation changed-4))
  (check-equal? #f (hooks:documentation undocumented)))

(test "local entries run in the current scope only, and local changes need a scope"
  (let ([s '(local)] [scope (scopes:make)])
    (call-as-owner s
      (lambda ()
        (hooks:add! changed-5 (marker 'global))
        (parameterize ([scopes:current scope]) (hooks:add-local! changed-5 (marker 'local) 1))
        (check-raises assertion-violation? (hooks:add-local! changed-5 (marker 'nowhere)))
        (check-raises assertion-violation? (hooks:remove-local! changed-5 (marker 'nowhere)))))
    (check-equal? '(global) (calls changed-5))
    (check-equal? '(global local) (parameterize ([scopes:current scope]) (calls changed-5)))))

(test "hooks:entries calls each entry as its owner, in call order, and an entry's raise reaches the caller"
  (let ([o '(listed)] [seen '()])
    (call-as-owner o
      (lambda ()
        (hooks:add! changed-6 (lambda (calls) (set! seen (cons (current-owner) seen)) 'first))
        (hooks:add! changed-6 (lambda (calls) (error 'entry "raised")) 1)))
    (let ([entries (hooks:entries changed-6)])
      (check-equal? 2 (length entries))
      (check-equal? 'first ((car entries) (box '())))
      (check-equal? (list o) seen)
      (check-raises error? ((cadr entries) (box '()))))))

(test "hooks:entry-procedure gives the procedure an entry was added as"
  (let ([procedures (list (lambda (calls) 1) (lambda (calls) 2))])
    (for-each (lambda (p) (call-as-owner '(named) (lambda () (hooks:add! changed-6 p 5)))) procedures)
    (check-equal? procedures (map hooks:entry-procedure (list-tail (hooks:entries changed-6) 2)))
    (check-raises assertion-violation? (hooks:entry-procedure (car procedures)))))

(test "an entry added under another owner's advice on hooks:add! is the caller's"
  (let ([adviser '(hook adviser)] [caller '(hook caller)] [p (lambda (calls) (set-box! calls (cons (current-owner) (unbox calls))))]
        [through (lambda (next . arguments) (apply next arguments))])
    (call-as-owner adviser (lambda () (advice-add! hooks:add! through)))
    (call-as-owner caller (lambda () (hooks:add! changed-7 p 0)))
    (call-as-owner adviser (lambda () (advice-remove! hooks:add! through)))
    (check-equal? (list caller) (calls changed-7))))

(test "a call on another thread runs each entry once, in order, while the main thread changes them"
  (let ([stop? #f] [bad '()] [count 0] [mutex (make-mutex)])
    (define (caller)
      (fork-task
        (lambda (restore)
          (let loop ([n 0])
            (if stop?
                (with-mutex mutex (set! count (+ count n)))
                (let ([ran (calls changed-8)])
                  (unless (equal? ran (list-sort < ran))
                    (with-mutex mutex (set! bad (cons ran bad))))
                  (loop (+ n 1))))))))
    (let ([callers (list (caller) (caller) (caller))])
      (as-test-owner
        (lambda ()
          (do ([i 0 (+ i 1)]) ((= i 3000))
            (for-each (lambda (m n) (hooks:add! changed-8 m n)) markers (iota 6))
            (for-each (lambda (m) (hooks:remove! changed-8 m)) (list-head markers (fxmod i 6))))))
      (set! stop? #t)
      (for-each join-task callers))
    (as-test-owner (lambda () (for-each (lambda (m) (hooks:remove! changed-8 m)) markers)))
    (check-equal? '() bad)
    (check (> count 0))))

(test "only the main thread changes hooks"
  (let ([s (scopes:make)] [o '(threaded)])
    (for-each
      (lambda (thunk)
        (check-equal? "only the main thread makes changes"
          (in-thread (lambda () (raised-message (lambda () (call-as-owner o thunk)))))))
      (list (lambda () (hooks:add! changed-9 car))
            (lambda () (hooks:remove! changed-9 car))))
    (check (string? (in-thread (lambda () (raised-message (lambda () (call-as-owner o (lambda () (parameterize ([scopes:current s]) (hooks:add-local! changed-9 car))))))))))))

(test "a collected scope's local entries go with it"
  (let ([kept (scopes:make)])
    (as-test-owner
      (lambda ()
        (let ([dropped (map (lambda (i) (scopes:make)) (iota 100))])
          (for-each (lambda (s i) (parameterize ([scopes:current s]) (hooks:add-local! changed-10 (marker i))))
                    dropped (iota 100))
          (parameterize ([scopes:current kept]) (hooks:add-local! changed-10 (car markers)))
          (keep-live dropped))
        (do ([i 0 (+ i 1)]) ((= i 3)) (test-runner:collect-garbage))
        (parameterize ([scopes:current kept]) (hooks:add-local! changed-10 (cadr markers) 1))
        (check-equal? '(0 1) (parameterize ([scopes:current kept]) (calls changed-10)))))))

(test "hooks:entries gives the same procedures on every thread"
  (let ([procedures (map (lambda (i) (lambda (calls) i)) (iota 2000))])
    (as-test-owner (lambda () (for-each (lambda (p) (hooks:add! changed-11 p)) procedures)))
    (let* ([results (map (lambda (i) (box #f)) (iota 4))]
           [threads (map (lambda (b) (fork-task (lambda (restore) (set-box! b (hooks:entries changed-11))))) results)])
      (for-each join-task threads)
      (let ([es (hooks:entries changed-11)])
        (check (>= (length es) 2000))
        (for-each (lambda (b) (check (for-all eq? es (unbox b)))) results)))))

(test "a cancel never leaves a hook entry half made"
  (let ([s (scopes:make)] [owner '(hook stress)] [cancelled 0])
    (do ([i 0 (+ i 1)]) ((= i 300))
      (let ([t (spawn-task
                 (lambda (restore)
                   (call-as-owner owner
                     (lambda ()
                       (let loop ()
                         (hooks:add! changed-12 (car markers))
                         (hooks:remove! changed-12 (car markers))
                         (parameterize ([scopes:current s])
                           (hooks:add-local! changed-12 (caddr markers))
                           (hooks:remove-local! changed-12 (caddr markers)))
                         (loop))))))])
        (fork-task (lambda (restore) (sleep-ms (random 3)) (cancel-task t)))
        (let-values ([(how detail) (join-task t)])
          (when (eq? how 'cancelled) (set! cancelled (+ cancelled 1))))))
    (check (> cancelled 250))
    (check (member (calls changed-12) '(() (0))))
    (check (member (parameterize ([scopes:current s]) (calls changed-12)) '(() (0) (2) (0 2))))))

(test "a raise in an entry is reported and the next entry runs; a cancel meant for the task ends the task"
  (let ([reported 0])
    (define (quiet report c) (set! reported (+ reported 1)))
    (define (raiser calls) (error 'entry "failed"))
    (as-test-owner
      (lambda ()
        (advice-add! report quiet)
        (hooks:add! changed-13 raiser)
        (hooks:add! changed-13 (marker 7) 1)))
    (check-equal? '(7) (calls changed-13))
    (check-equal? 1 reported)
    (let* ([inside (box #f)] [t (spawn-task (lambda (restore) (calls changed-13) 'went-on))])
      (as-test-owner (lambda () (hooks:add! changed-13 (lambda (calls) (set-box! inside #t) (suspend (lambda (resume) (void)))) 2)))
      (test-runner:wait-until (lambda () (unbox inside)))
      (cancel-task t 'stop)
      (let-values ([(how detail) (join-task t)])
        (check-equal? 'cancelled how)))))

(test "a warning in an entry is reported once and the entry goes on; after a raise the next entry runs as its own owner"
  (let ([a '(hook warns)] [b '(hook after)] [reports '()] [owner-seen #f])
    (define (quiet report c) (set! reports (cons (if (warning? c) 'warning 'error) reports)))
    (as-test-owner (lambda () (advice-add! report quiet)))
    (call-as-owner a
      (lambda ()
        (hooks:add! warned (lambda (calls) (warning 'entry "careful") (set-box! calls (cons 'went-on (unbox calls)))) 0)
        (hooks:add! warned (lambda (calls) (error 'entry "failed")) 1)))
    (call-as-owner b (lambda () (hooks:add! warned (lambda (calls) (set! owner-seen (current-owner))) 2)))
    (check-equal? '(went-on) (calls warned))
    (check-equal? '(error warning) reports)
    (check-equal? b owner-seen)))

;; The procedure counts its calls, so the compiler cannot make it a
;; constant that is never collected.
(test "a procedure taken out of a hook is collected"
  (let ([g (make-guardian)])
    (let ([p (let ([n 0]) (lambda (calls) (set! n (+ n 1))))])
      (g p)
      (as-test-owner
        (lambda ()
          (hooks:add! changed-14 p)
          (hooks:entries changed-14)
          (hooks:remove! changed-14 p))))
    (do ([i 0 (+ i 1)]) ((= i 3)) (test-runner:collect-garbage))
    (check (procedure? (g)))))

