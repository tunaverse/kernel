#!kernel
(import (kernel) (test) (test-runner) (timers) (rename (only (chezscheme) sleep fork-thread thread-join) (sleep chez:sleep) (fork-thread chez:fork-thread) (thread-join chez:thread-join)))

(define (sleep-ms ms)
  (chez:sleep (make-time 'time-duration (* (mod ms 1000) 1000000) (quotient ms 1000))))

(define (seconds-now)
  (let ([t (current-time 'time-monotonic)])
    (+ (time-second t) (/ (time-nanosecond t) 1e9))))

;; Chez's sleep, not timers:sleep, so the main thread stays busy, as a long
;; computation would keep it.
(define (block seconds)
  (chez:sleep (make-time 'time-duration (exact (round (* seconds 1e9))) 0)))

(define (wait-for-done receive-done)
  (let ([called (box #f)])
    (receive-done (lambda () (set-box! called #t)))
    (test-runner:wait-until (lambda () (unbox called)))))

(define (on-thread thunk)
  (let ([result #f])
    (join-task (fork-task (lambda (restore) (set! result (guard (c [#t (condition-message c)]) (thunk))))))
    result))

;; Each test that holds the clock releases it, so the tests after it run
;; on the real one.
(define (with-held-clock thunk)
  (timers:hold-clock!)
  (thunk)
  (timers:release-clock!))

(test "a timer runs its procedure once, in a task of its own, as the owner that made it, and then ends"
  (let* ([o '(timer maker)] [seen #f] [made #f])
    (wait-for-done
      (lambda (done)
        (set! made (call-as-owner o (lambda () (timers:run-after 0.01 (lambda () (set! seen (list (current-owner) (task? (current-task)))) (done))))))
        (check (timers:timer? made))
        (check-equal? (list made) (timers:live))))
    (check-equal? (list o #t) seen)
    (test-runner:wait-until (lambda () (null? (timers:live))))))

(test "timers:procedure gives the procedure a timer runs"
  (let* ([ring (lambda () 'ring)] [t (timers:run-after 60 ring)])
    (check-equal? ring (timers:procedure t))
    (check (not (timers:timer? ring)))
    (timers:cancel! t)))

(test "a repeating timer runs every repeat seconds until it is cancelled"
  (let ([times '()] [t #f] [start (seconds-now)])
    (wait-for-done
      (lambda (done)
        (set! t (timers:run-after 0.05 (lambda () (set! times (cons (seconds-now) times)) (when (= (length times) 3) (done))) 0.05))))
    (timers:cancel! t)
    (let ([runs (length times)])
      (timers:sleep 0.15)
      (check-equal? runs (length times)))
    (check (>= (car times) (+ start 0.15)))
    (check-equal? '() (timers:live))))

(test "a timer cancelled before it is due never runs"
  (let ([ran #f])
    (timers:cancel! (timers:run-after 0.05 (lambda () (set! ran #t))))
    (timers:sleep 0.1)
    (check-equal? #f ran)))

(test "a cancel while the procedure runs lets it run to its end"
  (let ([log '()] [t #f])
    (wait-for-done
      (lambda (done)
        (set! t (timers:run-after 0
                  (lambda ()
                    (set! log (cons 'started log))
                    (timers:cancel! t)
                    (timers:sleep 0.01)
                    (set! log (cons 'ended log))
                    (done))))))
    (check-equal? '(started ended) (reverse log))))

(test "a timer's raise is reported, and the next timer runs"
  (let ([ran #f])
    (check-equal? 1
      (length
        (test-runner:reports-during
          (lambda ()
            (wait-for-done
              (lambda (done)
                (timers:run-after 0.01 (lambda () (error 'timer "failed")))
                (timers:run-after 0.05 (lambda () (set! ran #t) (done)))))))))
    (check ran)))

(test "timers:sleep pauses only the current task"
  (with-held-clock
    (lambda ()
      (let ([napping (spawn-task (lambda (restore) (timers:sleep 0.3) 'rested))])
        (timers:advance! 0.05)
        (check (not (eq? (task-state napping) 'done)))
        (timers:advance! 0.25)
        (check-equal? 'rested (test-runner:join napping))))))

(test "a task that sleeps can raise when it wakes, and a cancel reaches it while it sleeps"
  (let ([failing (spawn-task (lambda (restore) (timers:sleep 0.05) (error 'nap "woke badly")))])
    (check-equal? 1 (length (test-runner:reports-during (lambda () (check-raises error? (test-runner:join failing)))))))
  (let ([waiting (spawn-task (lambda (restore) (timers:sleep 100)))])
    (test-runner:wait-until (lambda () (eq? (task-state waiting) 'paused)))
    (cancel-task waiting 'stop)
    (check-equal? 'stop (guard (c [(cancelled? c) (cancelled-reason c)]) (test-runner:join waiting)))))

(test "only a task sleeps, for a number of seconds that is not negative"
  (let ([r #f])
    (chez:thread-join (chez:fork-thread (lambda () (set! r (guard (c [#t (condition-message c)]) (timers:sleep 1))))))
    (check-equal? "not in a task" r))
  (check-raises assertion-violation? (timers:sleep -1))
  (timers:sleep 0))

(test "an idle timer runs once in each idle period, after the program has been idle for its seconds"
  (let* ([runs 0] [next #f]
         [idler (timers:run-when-idle 0.05 (lambda () (set! runs (+ runs 1)) (when next (next))))])
    (timers:set-idle! #f)
    (check-equal? #f (timers:idle-seconds))
    (timers:sleep 0.1)
    (check-equal? 0 runs)
    (wait-for-done (lambda (done) (set! next done) (timers:set-idle! #t)))
    (check-equal? 1 runs)
    (check (>= (timers:idle-seconds) 0.05))
    (timers:set-idle! #t)
    (timers:sleep 0.1)
    (check-equal? 1 runs)
    (timers:set-idle! #f)
    (wait-for-done (lambda (done) (set! next done) (timers:set-idle! #t)))
    (check-equal? 2 runs)
    (on-thread (lambda () (timers:set-idle! #f)))
    (check-equal? #f (timers:idle-seconds))
    (timers:cancel! idler)
    (timers:set-idle! #t)
    (timers:sleep 0.1)
    (check-equal? 2 runs)
    (timers:set-idle! #f)
    (check-raises assertion-violation? (timers:set-idle! 'yes))))

(test "arguments are checked, and a timer is made and cancelled on any thread"
  (check-raises assertion-violation? (timers:run-after -1 void))
  (check-raises assertion-violation? (timers:run-after 1 void 0))
  (check-raises assertion-violation? (timers:run-after 1 'ring))
  (check-raises assertion-violation? (timers:cancel! void))
  (let ([t (on-thread (lambda () (timers:run-after 60 void)))])
    (check (timers:timer? t))
    (on-thread (lambda () (timers:cancel! t)))
    (test-runner:wait-until (lambda () (null? (timers:live))))))

(test "a timer cancelled after its run was posted never runs"
  (let ([ran 0])
    (do ([i 0 (+ i 1)]) ((= i 300))
      (let ([t (timers:run-after 0 (lambda () (set! ran (+ ran 1))))])
        (block (/ (random 1000) 1e6))
        (timers:cancel! t)))
    (timers:sleep 0.05)
    (check-equal? 0 ran)
    (check-equal? '() (timers:live))))

(test "set-idle! from many threads while an idle timer runs"
  (let* ([runs 0] [t (timers:run-when-idle 0 (lambda () (set! runs (+ runs 1))))])
    (for-each join-task
      (map (lambda (i)
             (fork-task
               (lambda (restore)
                 (do ([n 0 (+ n 1)]) ((= n 2000))
                   (timers:set-idle! (odd? n))
                   (timers:idle-seconds)))))
           (iota 4)))
    (timers:set-idle! #f)
    (check-equal? #f (timers:idle-seconds))
    (timers:sleep 0.02)
    (let ([before runs])
      (timers:set-idle! #t)
      (timers:sleep 0.05)
      (check-equal? (+ before 1) runs))
    (timers:set-idle! #f)
    (timers:cancel! t)))

(test "a cancel never leaves a timer half added or half cancelled"
  (let ([cancelled 0])
    (do ([i 0 (+ i 1)]) ((= i 300))
      (let ([t (spawn-task
                 (lambda (restore)
                   (let loop ()
                     (let ([once (timers:run-after 0 void)] [repeating (timers:run-after 0 void 1)])
                       (timers:cancel! once)
                       (timers:cancel! repeating))
                     (loop))))])
        (fork-task (lambda (restore) (sleep-ms (random 3)) (cancel-task t)))
        (let-values ([(how detail) (join-task t)])
          (when (eq? how 'cancelled) (set! cancelled (+ cancelled 1))))))
    (check (> cancelled 250))
    (for-each timers:cancel! (timers:live))
    (timers:sleep 0.05)
    (check-equal? '() (timers:live))))

(test "a held clock moves only by advance!, which runs the timers then due in the order of their times before it returns"
  (with-held-clock
    (lambda ()
      (let* ([ran '()] [note (lambda (name) (lambda () (set! ran (cons name ran))))]
             [late (timers:run-after 1 (note 'late))])
        (for-each (lambda (name delay) (timers:run-after delay (note name))) '(c a b) '(0.3 0.1 0.2))
        (timers:advance! 0)
        (check-equal? '() ran)
        (timers:advance! 0.25)
        (check-equal? '(a b) (reverse ran))
        (timers:advance! 0.05)
        (check-equal? '(a b c) (reverse ran))
        (timers:cancel! late)
        (check-equal? '(a b c) (reverse ran))))))

(test "on a held clock, timers run at the first advance that reaches their time, in the order of their times"
  (with-held-clock
    (lambda ()
      (let* ([steps 160] [ran '()] [step 0]
             [delays (map (lambda (i) (/ (+ 1 (random 150)) 1000)) (iota 80))])
        (for-each (lambda (delay) (timers:run-after delay (lambda () (set! ran (cons (cons delay step) ran))))) delays)
        (do ([k 1 (+ k 1)]) ((> k steps))
          (set! step k)
          (timers:advance! 1/1000))
        (let ([ran (reverse ran)])
          (check-equal? (length delays) (length ran))
          (check-equal? (list-sort < delays) (map car ran))
          (check-equal? '() (filter (lambda (r) (not (= (cdr r) (* 1000 (car r))))) ran)))
        (check-equal? '() (timers:live))))))

(test "on a held clock, sleeping tasks wake at the first advance that reaches their time, in the order of their times"
  (with-held-clock
    (lambda ()
      (let* ([woke '()] [step 0]
             [delays (map (lambda (i) (/ (+ 1 (random 100)) 1000)) (iota 100))]
             [tasks (map (lambda (delay) (spawn-task (lambda (restore) (timers:sleep delay) (set! woke (cons (cons delay step) woke)))))
                         delays)])
        (test-runner:wait-until (lambda () (for-all (lambda (t) (eq? (task-state t) 'paused)) tasks)))
        (do ([k 1 (+ k 1)]) ((> k 110))
          (set! step k)
          (timers:advance! 1/1000))
        (for-each join-task tasks)
        (let ([woke (reverse woke)])
          (check-equal? (list-sort < delays) (map car woke))
          (check-equal? '() (filter (lambda (w) (not (= (cdr w) (* 1000 (car w))))) woke)))))))

(test "a repeating timer runs at each of its times in a span, and one a timer makes runs within the span too"
  (with-held-clock
    (lambda ()
      (let* ([runs 0] [later #f]
             [t (timers:run-after 0.1 (lambda () (set! runs (+ runs 1))) 0.1)])
        (timers:run-after 0.1 (lambda () (timers:run-after 0.1 (lambda () (set! later #t)))))
        (timers:advance! 1)
        (check-equal? '(10 #t) (list runs later))
        (timers:cancel! t)))))

;; The first run holds its task until the test lets it go, as a long
;; computation would.
(test "a repeating timer that falls behind runs once, then keeps its rhythm"
  (with-held-clock
    (lambda ()
      (let* ([runs 0] [busy #f]
             [t (timers:run-after 0.1
                  (lambda ()
                    (set! runs (+ runs 1))
                    (when (= runs 1) (suspend (lambda (resume) (set! busy resume)))))
                  0.1)])
        (timers:advance! 0.1)
        (timers:advance! 0.35)
        (check-equal? 1 runs)
        (busy void)
        (timers:advance! 0.04)
        (check-equal? 1 runs)
        (timers:advance! 0.01)
        (check-equal? 2 runs)
        (timers:cancel! t)))))

(test "an idle timer on a held clock runs once advance! has passed its seconds of idleness"
  (with-held-clock
    (lambda ()
      (let* ([runs 0] [t (timers:run-when-idle 0.5 (lambda () (set! runs (+ runs 1))))])
        (timers:set-idle! #t)
        (timers:advance! 0.4)
        (check-equal? '(0 0.4) (list runs (timers:idle-seconds)))
        (timers:advance! 0.1)
        (check-equal? 1 runs)
        (timers:set-idle! #f)
        (timers:cancel! t)))))

(define (batches-during thunk)
  (let* ([batches 0] [count! (lambda (next) (set! batches (+ batches 1)) (next))])
    (advice-add! batch-ended count!)
    (thunk)
    (advice-remove! batch-ended count!)
    batches))

;; Waiting first, so the cancel finds an entry to leave behind.
(define (cancel-waiting! t)
  (timers:advance! 0)
  (timers:cancel! t)
  (test-runner:wait-until (lambda () (null? (timers:live)))))

;; A stale wake resumes a task that has ended, which runs nothing but
;; still makes a batch.
(test "a cancelled timer, waiting for a time or for idleness, leaves nothing for the clock to wake"
  (with-held-clock
    (lambda ()
      (timers:set-idle! #t)
      (cancel-waiting! (timers:run-after 0.5 void))
      (let ([after-sleeper (batches-during (lambda () (timers:advance! 1)))])
        (timers:set-idle! #f)
        (timers:set-idle! #t)
        (cancel-waiting! (timers:run-when-idle 0.5 void))
        (let* ([after-idler (batches-during (lambda () (timers:advance! 1)))]
               [quiet (batches-during (lambda () (timers:advance! 1)))])
          (check-equal? (list quiet quiet) (list after-sleeper after-idler))))
      (timers:set-idle! #f))))

(test "a released clock goes on from the time it was held at, so a timer made while it was held keeps its delay"
  (let ([ran #f])
    (timers:hold-clock!)
    (timers:run-after 0.05 (lambda () (set! ran #t)))
    (timers:advance! 0.01)
    (timers:release-clock!)
    (check-equal? #f ran)
    (test-runner:wait-until (lambda () ran))))

(test "advance! needs a held clock, a task and a number of seconds that is not negative"
  (check-raises (test-runner:raised-with 'timers:advance! "the clock is not held") (timers:advance! 1))
  (timers:hold-clock!)
  (check-raises assertion-violation? (timers:advance! -1))
  (check-equal? "not in a task"
    (let ([r #f])
      (chez:thread-join (chez:fork-thread (lambda () (set! r (guard (c [#t (condition-message c)]) (timers:advance! 1))))))
      r))
  (timers:release-clock!))
