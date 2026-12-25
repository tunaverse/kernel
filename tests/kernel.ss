#!kernel
(import (kernel) (test) (test-runner)
        (rename (only (chezscheme) sleep fork-thread) (sleep chez:sleep) (fork-thread chez:fork-thread))
        (only (kernel tasks) kernel-register-signal-handler call-reporting))

(define (sleep-ms ms)
  (chez:sleep (make-time 'time-duration (* (mod ms 1000) 1000000) (quotient ms 1000))))

;; The main thread's sleep would block every task; a thread's sleep pauses
;; only the task that waits for it.
(define (pause-ms ms)
  (suspend (lambda (resume) (fork-task (lambda (restore) (sleep-ms ms) (resume void))))))

;; Chez finds a module stale when its source is newer than its object, and
;; file times step with the kernel's clock tick, 1 to 10 ms, so a rewrite
;; in the tick of the last compile would look unchanged.
(define (next-file-tick) (pause-ms 10))

;; The main thread is busy on purpose while a thread waits for it, so the
;; thread keeps the deadline: on a miss it cancels the busy task with the
;; reason missed, which its test then sees instead of hanging.
(define (wait-on-thread done? busy)
  (let ([deadline (add-duration (current-time 'time-monotonic) (make-time 'time-duration 0 30))])
    (let loop ()
      (cond
        [(done?) #t]
        [(time>? (current-time 'time-monotonic) deadline) (cancel-task busy 'missed) #f]
        [else (sleep-ms 1) (loop)]))))

(define (done? t) (eq? (task-state t) 'done))

(define (ended t) (call-with-values (lambda () (join-task t)) list))

(define (spin) (let loop () (loop)))

(define (spin-for n) (let loop ([i 0]) (when (fx< i n) (loop (fx+ i 1)))))

(define (load-named name) (load-module! name))

(define (write-module! name text)
  (let ([path (string-append (getenv "HOME") "/.config/example/lib/" name ".sls")])
    (when (file-exists? path) (delete-file path))
    (call-with-output-file path (lambda (p) (put-string p text)))))

;; A test changes things as an owner of its own, so its changes are told
;; from those of the modules it loads.
(define (as-test-owner thunk) (call-as-owner '(test) thunk))

(define (test-owner) (as-test-owner current-owner))

(define main-thread (get-thread-id))

(define (on-main) (eqv? (get-thread-id) main-thread))

(define (bump! b) (let retry () (let ([n (unbox b)]) (unless (box-cas! b n (+ n 1)) (retry)))))

(test "a cancel reaches the task it names and no other"
  (let* ([a (spawn-task (lambda (restore) (spin)))]
         [b-ran 0]
         [b (spawn-task (lambda (restore) (let loop () (set! b-ran (+ b-ran 1)) (pause-ms 1) (loop))))])
    (fork-task (lambda (restore) (sleep-ms 20) (cancel-task a 'mine)))
    (check-equal? '(cancelled mine) (ended a))
    (let ([before b-ran])
      (pause-ms 20)
      (check (not (done? b)))
      (check (> b-ran before)))
    (stop-task b)
    (check-equal? '(stopped #f) (ended b))))

(test "a cancel to a paused task raises at its pause, and to a queued one ends it unstarted"
  (let* ([paused (spawn-task (lambda (restore) (guard (c [(cancelled? c) (list 'caught (cancelled-reason c))]) (suspend (lambda (resume) (void))))))]
         [queued (spawn-task (lambda (restore) 'ran))])
    (cancel-task queued 'early)
    (pause-ms 5)
    (cancel-task paused 'late)
    (check-equal? '(returned ((caught late))) (ended paused))
    (check-equal? '(cancelled early) (ended queued))))

(test "a mask holds a cancel off, and restore or the mask's end lets it in"
  (let* ([log '()]
         [phase (box 0)]
         [t (spawn-task
              (lambda (restore)
                (call-with-cancellation-masked
                  (lambda (restore)
                    (set-box! phase 1)
                    (spin-for 50000000)
                    (set! log (cons 'masked-work-done log))
                    (guard (c [(cancelled? c) (set! log (cons 'restore-let-it-in log))])
                      (restore void))
                    (set-box! phase 2)
                    (spin-for 50000000)
                    (set! log (cons 'second-masked-work-done log))))
                (set! log (cons 'after-mask log))
                (spin)))])
    (fork-task
      (lambda (restore)
        (when (wait-on-thread (lambda () (= (unbox phase) 1)) t)
          (cancel-task t 'one)
          (when (wait-on-thread (lambda () (= (unbox phase) 2)) t)
            (cancel-task t 'two)))))
    (check-equal? '(cancelled two) (ended t))
    (check-equal? '(masked-work-done restore-let-it-in second-masked-work-done after-mask) (reverse log))))

;; A cancel or a stop that comes while a task is still queued ends it
;; unstarted, so the tests of what lands in a running task wait until the
;; task is inside the code they are about.
(test "code that holds no restore of its caller's mask never unmasks the caller"
  (let* ([inside (box #f)] [cancelled (box #f)]
         [t (spawn-task
              (lambda (restore)
                (call-with-cancellation-masked
                  (lambda (outer)
                    (call-with-cancellation-masked
                      (lambda (inner)
                        (inner (lambda () (set-box! inside #t) (let loop () (unless (unbox cancelled) (loop)))))))
                    'masked-to-the-end))))])
    (fork-task
      (lambda (restore)
        (when (wait-on-thread (lambda () (unbox inside)) t)
          (cancel-task t)
          (set-box! cancelled #t))))
    (check-equal? '(returned (masked-to-the-end)) (ended t))))

(test "a task spawned from masked code starts masked, and its restore unmasks it"
  (let* ([started (call-with-cancellation-masked
                    (lambda (restore)
                      (spawn-task
                        (lambda (restore)
                          (spin-for 20000000)
                          (restore (lambda () (spin)))))))])
    (fork-task (lambda (restore) (sleep-ms 1) (cancel-task started 'x)))
    (check-equal? '(cancelled x) (ended started))))

(test "a stop lands through masks and handlers, and its winders run masked"
  (let* ([log '()] [inside (box #f)]
         [t (spawn-task
              (lambda (restore)
                (call-with-cancellation-masked
                  (lambda (restore)
                    (dynamic-wind
                      void
                      (lambda () (guard (c [#t (set! log (cons 'caught log))]) (set-box! inside #t) (spin)))
                      (lambda () (set! log (cons 'winder log))))))))])
    (fork-task (lambda (restore) (when (wait-on-thread (lambda () (unbox inside)) t) (stop-task t))))
    (check-equal? '(stopped #f) (ended t))
    (check-equal? '(winder) log)))

(test "a stop drops a cancel still waiting, so it cuts no winder the stop runs"
  (let* ([log (box '())] [spinning (box #f)]
         [t (fork-task
              (lambda (restore)
                (call-with-cancellation-masked
                  (lambda (restore)
                    (dynamic-wind
                      void
                      (lambda () (set-box! spinning #t) (spin))
                      (lambda () (sleep (make-time 'time-duration 5000000 0)) (set-box! log '(winder))))))))])
    (test-runner:wait-until (lambda () (unbox spinning)))
    (cancel-task t 'first)
    (stop-task t)
    (check-equal? '(stopped #f) (ended t))
    (check-equal? '(winder) (unbox log))))

(test "task-request tells whether a cancel or a stop still waits in a task"
  (let ([t (spawn-task (lambda (restore) 'ran))])
    (check-equal? #f (task-request t))
    (cancel-task t 'first)
    (check-equal? 'cancel (task-request t))
    (stop-task t)
    (cancel-task t 'second)
    (check-equal? 'stop (task-request t))
    (check-equal? '(stopped #f) (ended t))
    (check-equal? #f (task-request t)))
  (let* ([masked (box #f)] [release (box #f)] [caught (box #f)]
         [t (fork-task
              (lambda (restore)
                (call-with-cancellation-masked
                  (lambda (restore)
                    (set-box! masked #t)
                    (let wait () (unless (unbox release) (wait)))
                    (guard (c [(cancelled? c) (set-box! caught #t)]) (restore void))
                    (spin)))))])
    (test-runner:wait-until (lambda () (unbox masked)))
    (cancel-task t 'held)
    (check-equal? 'cancel (task-request t))
    (set-box! release #t)
    (test-runner:wait-until (lambda () (unbox caught)))
    (check-equal? #f (task-request t))
    (stop-task t)
    (check-equal? '(stopped #f) (ended t))))

(test "a paused task is woken from its resume or a request until it continues"
  (let* ([resume #f]
         [t (spawn-task
              (lambda (restore)
                (suspend (lambda (r) (set! resume r)))
                (suspend (lambda (r) (set! resume r)))))])
    (test-runner:wait-until (lambda () (eq? (task-state t) 'paused)))
    (resume void)
    (check-equal? 'woken (task-state t))
    (test-runner:wait-until (lambda () (eq? (task-state t) 'paused)))
    (cancel-task t 'woken)
    (check-equal? 'woken (task-state t))
    (check-equal? '(cancelled woken) (ended t))))

(test "a cancel and a stop reach a thread's task"
  (let ([c (fork-task (lambda (restore) (spin)))]
        [s (fork-task (lambda (restore) (call-with-cancellation-masked (lambda (restore) (spin)))))])
    (cancel-task c 'thread)
    (stop-task s)
    (check-equal? '(cancelled thread) (ended c))
    (check-equal? '(stopped #f) (ended s))))

;; The join comes the moment the state reads done, when the thread may
;; still be ending the task.
(test "a join of a thread's task that has just ended gives how it ended and its values"
  (let loop ([i 0] [wrong '()])
    (if (= i 20000)
        (check-equal? '() wrong)
        (let ([t (fork-task (lambda (restore) 'v))])
          (let wait () (unless (done? t) (wait)))
          (let ([e (ended t)])
            (loop (+ i 1) (if (equal? e '(returned (v))) wrong (cons e wrong))))))))

(test "when threads race to resume a task, one resumes it and the rest raise"
  (do ([trial 0 (+ trial 1)]) ((= trial 30))
    (let* ([resume #f]
           [task (spawn-task (lambda (restore) (suspend (lambda (r) (set! resume r)))))]
           [refused (box 0)])
      (pause-ms 1)
      (for-each (lambda (t) (join-task t))
        (map (lambda (i)
               (fork-task
                 (lambda (restore)
                   (guard (c [(and (assertion-violation? c) (eq? (condition-who c) 'resume))
                              (let retry () (let ([n (unbox refused)]) (unless (box-cas! refused n (+ n 1)) (retry))))])
                     (resume (lambda () i))))))
             (iota 6)))
      (check-equal? 5 (unbox refused))
      (let ([e (ended task)])
        (check (and (eq? (car e) 'returned) (memv (caadr e) (iota 6))))))))

(test "a raise on another thread is reported on the main thread"
  (letrec ([seen #f] [quiet (lambda (next c) (set! seen (on-main)))])
    (as-test-owner (lambda () (advice-add! report quiet)))
    (let ([t (as-test-owner (lambda () (fork-task (lambda (restore) (error 'thread "from a thread")))))])
      (check-equal? 'raised (car (ended t)))
      (test-runner:wait-until (lambda () seen))
      (check-equal? #t seen))
    (as-test-owner (lambda () (advice-remove! report quiet)))))

(test "an override replaces the definition until it is removed"
  (write-module! "defines" "#!kernel\n(plugin defines)\n(define (g) 'defined)\n")
  (load-named '(defines))
  (let ([g (eval 'defines:g (environment '(defines)))])
    (write-module! "overrides" "#!kernel\n(plugin overrides)\n(import (defines))\n(override-set! defines:g (lambda () 'overridden))\n")
    (load-named '(overrides))
    (check-equal? 'overridden (g))
    (as-test-owner (lambda () (override-remove! g)))
    (check-equal? 'defined (g))))

(test "under advice, the definition and every advice see the procedure's caller"
  (write-module! "recorder" "#!kernel\n(plugin recorder)\n(define (who) (current-owner))\n")
  (load-named '(recorder))
  (let ([who (eval 'recorder:who (environment '(recorder)))]
        [first '(advice first)] [second '(advice second)] [caller '(caller)]
        [seen '()])
    (define (noting name) (lambda (next) (set! seen (cons (list name (current-owner)) seen)) (next)))
    (call-as-owner first (lambda () (advice-add! who (noting 'first))))
    (call-as-owner second (lambda () (advice-add! who (noting 'second))))
    (check-equal? caller (call-as-owner caller who))
    (check-equal? '((second (caller)) (first (caller))) (reverse seen))))

(test "a cancel never leaves a change to a definition half made"
  (write-module! "racer" "#!kernel\n(plugin racer)\n(define (f x) (+ x 1))\n")
  (load-named '(racer))
  (let ([f (eval 'racer:f (environment '(racer)))] [cancelled 0] [o '(racer changer)])
    (define (double f x) (* 2 (f x)))
    (define (plus-10 x) (+ x 10))
    (do ([i 0 (+ i 1)]) ((= i 300))
      (let ([t (spawn-task
                 (lambda (restore)
                   (call-as-owner o
                     (lambda ()
                       (let loop ()
                         (advice-add! f double)
                         (override-set! f plus-10)
                         (advice-remove! f double)
                         (override-remove! f)
                         (loop))))))])
        (fork-task (lambda (restore) (sleep-ms (random 3)) (cancel-task t)))
        (let-values ([(how detail) (join-task t)])
          (when (eq? how 'cancelled) (set! cancelled (+ cancelled 1))))))
    (check (> cancelled 250))
    (call-as-owner o (lambda () (advice-remove! f double) (override-remove! f)))
    (check-equal? '(define) (map cadr (definition-changes f)))
    (check-equal? 2 (f 1))))

(test "a module whose body raised stays failed, and so does a module that imports it, until Example restarts"
  (write-module! "fuse" "#!kernel\n(plugin fuse)\n(define (x) 1)\n(car '())\n")
  (write-module! "lit" "#!kernel\n(plugin lit)\n(import (fuse))\n(define (y) (fuse:x))\n")
  (check-raises serious-condition? (load-named '(lit)))
  (next-file-tick)
  (write-module! "fuse" "#!kernel\n(plugin fuse)\n(define (x) 2)\n")
  (check-equal? "module ~s failed to load; fix it, then restart Example"
    (guard (c [(message-condition? c) (condition-message c)]) (load-named '(lit))))
  (check-equal? "module ~s failed to load; fix it, then restart Example"
    (guard (c [(message-condition? c) (condition-message c)]) (load-named '(fuse))))
  (check (not (member '(lit) (loaded-modules)))))

(test "a module whose first load failed to compile loads once its file is fixed"
  (write-module! "typo" "#!kernel\n(plugin typo)\n(define (x) 1)\n(define)\n")
  (check-raises syntax-violation? (load-named '(typo)))
  (next-file-tick)
  (write-module! "typo" "#!kernel\n(plugin typo)\n(define (x) 2)\n")
  (load-named '(typo))
  (check-equal? 2 ((eval 'typo:x (environment '(typo))))))

(test "tasks spawned from many threads all run on the main thread, each thread's in order"
  (let ([seen '()] [threads 4] [spawns 500] [m (make-mutex)])
    (for-each join-task
      (map (lambda (i)
             (as-test-owner
               (lambda ()
                 (fork-task
                   (lambda (restore)
                     (do ([n 0 (+ n 1)]) ((= n spawns))
                       (spawn-task (lambda (restore) (set! seen (cons (list i n (on-main)) seen))))))))))
           (iota threads)))
    (test-runner:wait-until (lambda () (= (length seen) (* threads spawns))))
    (check (for-all caddr seen))
    (check (for-all (lambda (i)
                      (equal? (iota spawns) (map cadr (filter (lambda (s) (= (car s) i)) (reverse seen)))))
                    (iota threads)))))

(test "batch-ended runs in a task of its own once the loop has run what it took at once"
  (let ([log '()])
    (define (ended next) (set! log (cons (list 'ended (and (current-task) #t)) log)) (next))
    (as-test-owner (lambda () (advice-add! batch-ended ended)))
    (pause-ms 5)
    (check (pair? log))
    (check (for-all cadr log))
    (as-test-owner (lambda () (advice-remove! batch-ended ended)))))

(test "a cancel wins over a resume from another thread"
  (do ([trial 0 (+ trial 1)]) ((= trial 30))
    (let* ([resume #f]
           [task (spawn-task
                   (lambda (restore)
                     (guard (c [(cancelled? c) 'cancelled])
                       (suspend (lambda (r) (set! resume r))))))])
      (pause-ms 1)
      (cancel-task task)
      (join-task (fork-task (lambda (restore) (resume (lambda () 'resumed)))))
      (check-equal? '(returned (cancelled)) (ended task)))))

(test "tick runs only on the main thread, masked, and advice that raises is reported"
  (let ([ticks 0] [off-main 0] [reported 0])
    (define (count next)
      (if (on-main) (set! ticks (+ ticks 1)) (set! off-main (+ off-main 1)))
      (next))
    (define (fail next) (error 'tick "advice failed"))
    (define (quiet next c) (set! reported (+ reported 1)))
    (as-test-owner (lambda () (advice-add! tick count) (advice-add! report quiet)))
    (join-task (fork-task (lambda (restore) (spin-for 10000000))))
    (spin-for 10000000)
    (check (> ticks 0))
    (check-equal? 0 off-main)
    (as-test-owner (lambda () (advice-add! tick fail)))
    (spin-for 1000000)
    (as-test-owner (lambda () (advice-remove! tick fail) (advice-remove! tick count) (advice-remove! report quiet)))
    (check (> reported 0))))

(test "a forked thread acts as its forker; a thread Chez forked acts for no owner and can neither change nor spawn"
  (let ([forker-owner (as-test-owner current-owner)])
    (check-equal? forker-owner (as-test-owner (lambda () (let ([o #f]) (join-task (fork-task (lambda (restore) (set! o (current-owner))))) o))))
    (let ([outcome #f] [m (make-mutex)] [c (make-condition)] [done #f])
      (chez:fork-thread
        (lambda ()
          (let ([r (list (current-owner)
                         (guard (e [(assertion-violation? e) 'refused]) (spawn-task (lambda (restore) 1)))
                         (guard (e [(assertion-violation? e) 'refused]) (on-exit void)))])
            (with-mutex m (set! outcome r) (set! done #t) (condition-signal c)))))
      (test-runner:wait-until (lambda () (with-mutex m done)))
      (check-equal? '(#f refused refused) outcome))))

(test "an escape or a raise out of code run as an owner puts back the caller's owner"
  (let ([o '(frames)] [before (current-owner)])
    (call/cc (lambda (k) (call-as-owner o (lambda () (k 'escaped)))))
    (check-equal? before (current-owner))
    (guard (c [#t (void)]) (call-as-owner o (lambda () (error 'frames "raised"))))
    (check-equal? before (current-owner))
    (check-equal? o (call-as-owner o current-owner))))

(test "changes made on another thread raise and change nothing"
  (write-module! "ledger" "#!kernel\n(plugin ledger)\n(define (g) 'g)\n")
  (load-named '(ledger))
  (let ([f (eval 'ledger:g (environment '(ledger)))])
    (check-equal? "only the main thread changes owners and modules"
      (let ([o #f])
        (join-task (as-test-owner (lambda () (fork-task (lambda (restore) (set! o (guard (e [#t (condition-message e)]) (advice-add! f (lambda (next) (next))))))))))
        o))
    (check-equal? '(define) (map cadr (definition-changes f)))
    (check-equal? f (let ([g #f]) (join-task (fork-task (lambda (restore) (set! g (eval 'ledger:g (environment '(ledger))))))) g))))

(test "a body that raises when Chez invokes it, outside a load, leaves its module failed and the task acting as before"
  (write-module! "evalboom" "#!kernel\n(plugin evalboom)\n(define (x) 1)\n(call-as-owner '(evalboom inner) (lambda () (car '())))\n")
  (let ([before (current-owner)])
    (check-raises serious-condition? (eval '(evalboom:x) (environment '(evalboom))))
    (check-equal? before (current-owner))
    (check-raises error? (load-named '(evalboom)))
    (check-equal? before (current-owner))))

(test "task-frames gives a paused thread task's frames as data"
  (let ([t (as-test-owner (lambda () (fork-task (lambda (restore) (suspend (lambda (resume) (void)))))))])
    (test-runner:wait-until (lambda () (eq? 'paused (task-state t))))
    (let ([frames (task-frames t)])
      (check (pair? frames))
      (check (for-all pair? frames)))
    (stop-task t)
    (join-task t)))

(test "a restore called after its mask was left by a raise raises"
  (let ([kept #f])
    (guard (c [(error? c) (void)])
      (call-with-cancellation-masked
        (lambda (restore)
          (set! kept restore)
          (error 'mask "leaving"))))
    (check-raises assertion-violation? (kept void))))

(test "a cancel that lands in report's advice ends the task cancelled"
  (let* ([in-report (box #f)]
         [slow (lambda (next c) (set-box! in-report #t) (spin-for 100000000))]
         [t (spawn-task (lambda (restore) (call-reporting (lambda () (error 'reported "boom"))) 'went-on))])
    (as-test-owner (lambda () (advice-add! report slow)))
    (fork-task (lambda (restore) (when (wait-on-thread (lambda () (unbox in-report)) t) (cancel-task t 'mine))))
    (check-equal? '(cancelled mine) (ended t))
    (as-test-owner (lambda () (advice-remove! report slow)))))

(test "while a stop unwinds a task, each winder runs as the owner of its own code"
  (let* ([o '(stopped inside)] [seen #f] [before (current-owner)] [inside (box #f)]
         [t (spawn-task
              (lambda (restore)
                (dynamic-wind
                  void
                  (lambda () (call-as-owner o (lambda () (set-box! inside #t) (spin))))
                  (lambda () (set! seen (current-owner))))))])
    (fork-task (lambda (restore) (when (wait-on-thread (lambda () (unbox inside)) t) (stop-task t))))
    (join-task t)
    (check-equal? before seen)))

(test "a module's % procedures are not exported, so no import reaches them, and the top level binds them"
  (write-module! "hidden" "#!kernel\n(plugin hidden)\n(define (%helper) 'helped)\n(define (shown) (%helper))\n")
  (write-module! "peeker" "#!kernel\n(plugin peeker)\n(import (hidden))\n(define (peek) (hidden:%helper))\n")
  (load-named '(hidden))
  (check (memq 'hidden:shown (library-exports '(hidden))))
  (check (not (memq 'hidden:%helper (library-exports '(hidden)))))
  (check-raises syntax-violation? (load-named '(peeker)))
  (check-equal? 'helped (eval '(hidden:%helper) (interaction-environment))))

(test "a first stop that lands in with-mutex's winders still releases the mutex"
  (write-module! "locker"
    (string-append
      "#!kernel\n(plugin locker)\n"
      "(define (hammer m) (fork-task (lambda (restore) (let loop () (with-mutex m (void)) (loop)))))\n"
      "(define (escape m) (fork-task (lambda (restore) (let loop () (call/cc (lambda (k) (with-mutex m (k #f)))) (loop)))))\n"))
  (load-named '(locker))
  (let ([env (environment '(locker))])
    (for-each
      (lambda (start)
        (let ([held 0])
          (do ([trial 0 (+ trial 1)]) ((= trial 200))
            (let* ([m (make-mutex)] [t (as-test-owner (lambda () (start m)))])
              (sleep-ms (+ 1 (mod trial 3)))
              (stop-task t)
              (join-task t)
              (if (mutex-acquire m #f) (mutex-release m) (set! held (+ held 1)))))
          (check-equal? 0 held)))
      (list (eval 'locker:hammer env) (eval 'locker:escape env)))))

(test "a batch ends before a resume queued while its task paused"
  (let* ([log '()]
         [count (lambda (next) (set! log (cons 'ended log)) (next))])
    (as-test-owner (lambda () (advice-add! batch-ended count)))
    (join-task
      (spawn-task
        (lambda (restore)
          (do ([i 0 (+ i 1)]) ((= i 6))
            (set! log (cons 'step log))
            (dynamic-wind
              void
              (lambda ()
                (suspend
                  (lambda (resume)
                    (fork-task (lambda (restore) (sleep-ms (if (odd? i) 1 30)) (resume void))))))
              (lambda () (spin-for 20000000)))))))
    (as-test-owner (lambda () (advice-remove! batch-ended count)))
    (let ([log (reverse log)])
      (check-equal? 6 (length (filter (lambda (x) (eq? x 'step)) log)))
      (check (not (exists (lambda (a b) (and (eq? a 'step) (eq? b 'step)))
                          (list-head log (- (length log) 1)) (cdr log)))))))

(test "a cancel that lands in spawn-task or fork-task leaves no task that never runs"
  (let* ([o '(spawner)]
         [made (lambda (spawn)
                 (call-as-owner o
                   (lambda ()
                     (spawn-task
                       (lambda (restore)
                         (let ([until (+ (real-time) 100)])
                           (let again ()
                             (guard (c [(cancelled? c) (again)])
                               (let loop ()
                                 (when (< (real-time) until)
                                   (spawn (lambda (restore) (void)))
                                   (loop)))))))))))])
    (for-each
      (lambda (spawn)
        (let* ([t (made spawn)]
               [asker (fork-task (lambda (restore) (let loop () (unless (done? t) (cancel-task t) (loop)))))])
          (join-task t)
          (join-task asker)
          (test-runner:wait-until (lambda () (null? (filter (lambda (t) (equal? (task-owner t) o)) (live-tasks)))))))
      (list spawn-task fork-task))))

(test "a stop lets the winder it lands in finish, and a further stop skips it"
  (write-module! "winders"
    (string-append
      "#!kernel\n(plugin winders)\n"
      "(define (slow-in log sent) (fork-task (lambda (restore) (dynamic-wind (lambda () (set-box! log 'entering) (let loop () (unless (unbox sent) (loop))) (set-box! log '(in))) (lambda () (let loop () (loop))) (lambda () (set-box! log (cons 'out (unbox log))))))))\n"
      "(define (stuck log) (fork-task (lambda (restore) (dynamic-wind (lambda () (set-box! log 'in) (let loop () (loop))) void void))))\n"))
  (load-named '(winders))
  (let ([env (environment '(winders))] [log (box #f)] [sent (box #f)])
    (let ([t (as-test-owner (lambda () ((eval 'winders:slow-in env) log sent)))])
      (test-runner:wait-until (lambda () (eq? 'entering (unbox log))))
      (stop-task t)
      (set-box! sent #t)
      (check-equal? '(stopped #f) (ended t))
      (check-equal? '(out in) (unbox log)))
    (let ([t (as-test-owner (lambda () ((eval 'winders:stuck env) log)))])
      (test-runner:wait-until (lambda () (eq? 'in (unbox log))))
      (stop-task t)
      (test-runner:wait-until (lambda () (not (task-request t))))
      (check-equal? 'running (task-state t))
      (stop-task t)
      (check-equal? '(stopped #f) (ended t)))))

(test "removing one advice from the middle keeps the others and their order"
  (write-module! "middle" "#!kernel\n(plugin middle)\n(define (g) '())\n")
  (load-named '(middle))
  (let ([g (eval 'middle:g (environment '(middle)))] [o '(middle owner)])
    (define (layer name) (lambda (next) (cons name (next))))
    (let ([a (layer 'a)] [b (layer 'b)] [c (layer 'c)])
      (call-as-owner o (lambda () (advice-add! g a) (advice-add! g b) (advice-add! g c)))
      (check-equal? '(c b a) (g))
      (call-as-owner o (lambda () (advice-remove! g b)))
      (check-equal? '(c a) (g))
      (check-equal? (list c a) (map caddr (filter (lambda (change) (eq? 'advice (cadr change))) (definition-changes g)))))))

(test "an owner's second override replaces its first"
  (write-module! "overridden" "#!kernel\n(plugin overridden)\n(define (g) 'defined)\n")
  (load-named '(overridden))
  (let ([g (eval 'overridden:g (environment '(overridden)))] [o '(overrider)])
    (call-as-owner o (lambda () (override-set! g (lambda () 'first)) (override-set! g (lambda () 'second))))
    (check-equal? 'second (g))
    (check-equal? '(override define) (map cadr (definition-changes g)))
    (call-as-owner o (lambda () (override-remove! g)))
    (check-equal? 'defined (g))))

(test "directory-list raises an i/o error for a folder that is not there, as the module lookup relies on"
  (check-equal? 'i/o (guard (c [(i/o-error? c) 'i/o]) (directory-list (string-append (getenv "HOME") "/not-there")))))

(test "a thread's raise is reported in a task of the owner the thread acted for"
  (let* ([o '(raising thread)] [reporter #f]
         [quiet (lambda (next c) (set! reporter (task-owner (current-task))))])
    (as-test-owner (lambda () (advice-add! report quiet)))
    (ended (call-as-owner o (lambda () (fork-task (lambda (restore) (error 'thread "from a thread"))))))
    (test-runner:wait-until (lambda () reporter))
    (check-equal? o reporter)
    (as-test-owner (lambda () (advice-remove! report quiet)))))

(test "a library is first looked up on the main thread, and a thread's look-up raises and is reported"
  (write-module! "plainlib" "(library (plainlib) (export x) (import (chezscheme)) (define x 'plain))\n")
  (let* ([reported #f]
         [keep (lambda (next c) (set! reported c))]
         [t (as-test-owner
              (lambda ()
                (advice-add! report keep)
                (fork-task (lambda (restore) (eval 'x (environment '(plainlib)))))))])
    (let ([e (ended t)])
      (check-equal? 'raised (car e))
      (check-equal? "a library is first loaded on the main thread" (condition-message (cadr e)))
      (test-runner:wait-until (lambda () reported))
      (check-equal? (cadr e) reported))
    (as-test-owner (lambda () (advice-remove! report keep))))
  (check-equal? 'plain (eval 'x (environment '(plainlib))))
  (let ([t (as-test-owner (lambda () (fork-task (lambda (restore) (eval 'x (environment '(plainlib)))))))])
    (check-equal? '(returned (plain)) (ended t))))

(test "a cancel that arrives while a task pauses lands at the pause, in the task's own handler"
  (let* ([log '()]
         [t (spawn-task
              (lambda (restore)
                (guard (c [(cancelled? c) (set! log (cons 'caught log)) (cancelled-reason c)])
                  (dynamic-wind
                    void
                    (lambda () (suspend (lambda (resume) (void))))
                    (lambda () (set! log (cons 'out log)) (spin-for 20000000) (set! log (cons 'out-done log)))))))])
    (fork-task (lambda (restore) (when (wait-on-thread (lambda () (memq 'out log)) t) (cancel-task t 'mine))))
    (check-equal? '(returned (mine)) (ended t))
    (check-equal? '(out out-done out out-done caught) (reverse log))))

(test "a cancel that lands while a cancel is reported ends the task cancelled and escapes nowhere"
  (let* ([in-report (box #f)]
         [slow (lambda (next c) (set-box! in-report #t) (spin-for 100000000))]
         [t (spawn-task (lambda (restore) (spin)))])
    (as-test-owner (lambda () (advice-add! report slow)))
    (cancel-task t 'first)
    (fork-task (lambda (restore) (when (wait-on-thread (lambda () (unbox in-report)) t) (cancel-task t 'second))))
    (check-equal? 'cancelled (car (ended t)))
    (as-test-owner (lambda () (advice-remove! report slow)))
    (check-equal? '(returned (went-on)) (ended (spawn-task (lambda (restore) 'went-on))))))

(test "a task paused in advice goes on as the owner it acted for when resumed"
  (write-module! "pausing" "#!kernel\n(plugin pausing)\n(define (g) (current-owner))\n")
  (load-named '(pausing))
  (let ([g (eval 'pausing:g (environment '(pausing)))] [o '(pausing adviser)] [caller '(pausing caller)] [seen #f])
    (call-as-owner o
      (lambda ()
        (advice-add! g (lambda (next)
                         (call-as-owner o
                           (lambda ()
                             (suspend (lambda (resume) (fork-task (lambda (restore) (sleep-ms 5) (resume void)))))
                             (set! seen (current-owner))))
                         (next)))))
    (check-equal? caller (call-as-owner caller g))
    (check-equal? o seen)))

(test "task-frames gives a paused task's frames as data"
  (let ([t (spawn-task (lambda (restore) (suspend (lambda (resume) (void)))))])
    (pause-ms 1)
    (let ([frames (task-frames t)])
      (check (list? frames))
      (check (for-all pair? frames)))
    (stop-task t)
    (join-task t)
    (check-equal? '() (task-frames t))))

(test "module-file names the file the kernel's lookup gives a module name, which import then loads"
  (let* ([earlier (string-append (getenv "HOME") "/roots/earlier")]
         [later (string-append (getenv "HOME") "/roots/later")]
         [outer (library-directories)]
         [write! (lambda (folder text)
                   (call-with-output-file (string-append folder "/rootsmade.sls") (lambda (p) (put-string p text))))])
    (for-each mkdir (list (path-parent earlier) earlier later))
    (write! later "#!kernel\n(plugin rootsmade)\n(define (where) 'later)\n")
    (library-directories (cons* (cons earlier (string-append earlier "-objects"))
                                (cons later (string-append later "-objects"))
                                outer))
    (check-equal? (string-append later "/rootsmade.sls") (module-file '(rootsmade)))
    (write! earlier "#!kernel\n(plugin rootsmade)\n(define (where) 'earlier)\n")
    (check-equal? (string-append later "/rootsmade.sls") (module-file '(rootsmade)))
    (load-module! '(rootsmade))
    (check-equal? 'later ((eval 'rootsmade:where (interaction-environment))))
    (check-equal? #f (module-file '(rootsmade nothing)))
    (check-equal? #f (module-file '(r6rs)))
    (check-raises assertion-violation? (module-file "rootsmade"))
    (library-directories outer)))
