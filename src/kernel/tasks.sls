(library (kernel tasks)
  (export
    on-main-thread?
    check-main-thread

    owner<?
    kernel-owner
    rank-module!
    module-owner?
    current-owner
    call-as-owner
    on-exit

    task?
    (rename (task-state* task-state) (task-owner* task-owner) (task-frames* task-frames))
    task-request
    live-tasks
    current-task
    spawn-task
    spawn-kernel-task
    fork-task
    suspend
    join-task
    cancel-task
    stop-task
    call-with-cancellation-masked
    begin-body!
    running-body-name
    finish-body!
    drop-bodies-since!
    body-running
    running-body-records
    forget-raised-in-body!
    kernel-dynamic-wind
    kernel-condition-wait
    kernel-sleep
    kernel-register-signal-handler
    exit
    restart
    enqueue!
    run-main-loop

    definition-wrapper
    changeable?
    changeable-definer
    make-changeable-wrapper
    define-changeable!
    kernel-define!
    advice-add!
    advice-remove!
    override-set!
    override-remove!
    definition-changes
    definition-documentation
    module-definitions

    report
    report-owner
    report-safely
    report-warning
    report-warning-once
    call-reporting
    tick
    batch-ended
    module-loaded
    exit-anyway?)
  (import (except (chezscheme) exit) (prefix (only (chezscheme) exit) chez:) (kernel conditions))

  ;;; Threads

  ;; The thread's record is written once per thread, so reading the
  ;; running task costs one thread-parameter read. A thread Chez forked
  ;; outside the kernel holds its parent's record until it needs its own,
  ;; and acts for no owner.
  (define-record-type thread-state
    (nongenerative)
    (sealed #t)
    (fields id main? (mutable task) (mutable acting) (mutable kernel-depth)))

  (define kernel-owner '(kernel))

  (define main-thread-id (get-thread-id))
  (define main-state (make-thread-state main-thread-id #t #f kernel-owner 0))
  (define current-thread-state (make-thread-parameter main-state))

  (define (this-thread)
    (let ([s (current-thread-state)])
      (if (fx= (thread-state-id s) (get-thread-id))
          s
          (own-thread-state!))))

  (define (own-thread-state!)
    (let ([s (make-thread-state (get-thread-id) #f #f #f 0)])
      (current-thread-state s)
      s))

  (define (on-main-thread?) (fx= (get-thread-id) main-thread-id))

  (define (check-main-thread who)
    (unless (on-main-thread?)
      (assertion-violation who "only the main thread changes owners and modules")))

  ;; Bookkeeping that another task must not see half done runs with
  ;; requests deferred, not with interrupts disabled, so it may wait for a
  ;; mutex and a collection may run meanwhile. Nothing in it raises.
  (define-syntax kernel-section
    (syntax-rules ()
      [(_ s e1 e2 ...)
       (let ([ts s])
         (thread-state-kernel-depth-set! ts (fx+ (thread-state-kernel-depth ts) 1))
         (let ([v (begin e1 e2 ...)])
           (thread-state-kernel-depth-set! ts (fx- (thread-state-kernel-depth ts) 1))
           v))]))

  (define-syntax with-kernel-mutex
    (syntax-rules ()
      [(_ m e1 e2 ...)
       (kernel-section (this-thread)
         (mutex-acquire m)
         (let ([v (begin e1 e2 ...)])
           (mutex-release m)
           v))]))

  ;;; Owners

  ;; Modules rank in the order they first loaded, which puts a
  ;; module above its imports; other names rank above every module, in the
  ;; order they were first used. Any thread may intern a name, so the table
  ;; is replaced whole under the mutex and never changed in place.
  (define made-band (expt 2 50))
  (define owners-mutex (make-mutex))
  (define owners
    (let ([t (make-hashtable equal-hash equal?)])
      (hashtable-set! t kernel-owner (cons kernel-owner 0))
      (hashtable-copy t #f)))
  ;; The interned names themselves, so the names the kernel gave out, which
  ;; rank compares on every hook change, are found without hashing them.
  (define interned
    (let ([t (make-eq-hashtable)])
      (hashtable-set! t kernel-owner (hashtable-ref owners kernel-owner #f))
      (hashtable-copy t #f)))
  (define next-module-rank 1)
  (define next-made-rank made-band)

  (define (owner-name? x)
    (and (pair? x) (list? x) (for-all symbol? x)))

  (define (owner-entry who name)
    (or (eq-hashtable-ref interned name #f)
        (hashtable-ref owners name #f)
        (begin
          (unless (owner-name? name)
            (assertion-violation who "not an owner name, a list of symbols" name))
          (with-kernel-mutex owners-mutex
            (or (hashtable-ref owners name #f)
                (let ([e (cons name next-made-rank)]
                      [table (hashtable-copy owners #t)] [eqs (hashtable-copy interned #t)])
                  (set! next-made-rank (+ next-made-rank 1))
                  (hashtable-set! table name e)
                  (hashtable-set! eqs name e)
                  (set! owners (hashtable-copy table #f))
                  (set! interned (hashtable-copy eqs #f))
                  e))))))

  (define (module-rank? rank) (< 0 rank made-band))

  (define (rank-module! name)
    (let ([e (owner-entry 'rank-module! name)])
      (unless (module-rank? (cdr e))
        (set-cdr! e next-module-rank)
        (set! next-module-rank (+ next-module-rank 1)))
      (car e)))

  (define (module-owner? name)
    (let ([e (hashtable-ref owners name #f)])
      (and e (module-rank? (cdr e)))))

  (define (owner<? a b)
    (and (not (eq? a b))
         (< (cdr (owner-entry 'owner<? a)) (cdr (owner-entry 'owner<? b)))))

  (define (changing-owner who)
    (or (current-owner)
        (assertion-violation who "this code acts for no owner; name one with call-as-owner")))

  (define exit-actions (make-eq-hashtable))

  (define (on-exit thunk)
    (unless (procedure? thunk) (assertion-violation 'on-exit "not a procedure" thunk))
    (check-main-thread 'on-exit)
    (let ([owner (changing-owner 'on-exit)])
      (hashtable-update! exit-actions owner (lambda (actions) (cons thunk actions)) '()))
    (void))

  ;;; Tasks

  ;; pause holds a token so a resume continues only its own pause.
  (define-record-type task
    (nongenerative)
    (sealed #t)
    (fields proc owner thread kind lock
            (mutable state) (mutable how) (mutable detail) (mutable joiners)
            (mutable mask) (mutable cancel) (mutable stop?) (mutable acting)
            (mutable switching?) (mutable continuation) (mutable pause) (mutable resumed)
            (mutable waiting-on) (mutable escape) (mutable stopping?) (mutable winding)
            (mutable stop-deferred?))
    (protocol
      (lambda (new)
        (lambda (proc owner thread kind mask)
          (new proc owner thread kind (box #f) 'queued #f #f '() mask #f #f owner
               #f #f #f #f #f #f #f 0 #f)))))

  (define-record-type thread-record
    (nongenerative)
    (sealed #t)
    (fields mutex condition)
    (protocol (lambda (new) (lambda () (new (make-mutex) (make-condition))))))

  ;; Held for a few field writes, never while waiting, so a spin with
  ;; interrupts disabled costs less than a mutex and lets no request land
  ;; half way.
  (define-syntax with-task-lock
    (syntax-rules ()
      [(_ t e1 e2 ...) (with-interrupts-disabled (holding-task-lock t e1 e2 ...))]))

  (define-syntax holding-task-lock
    (syntax-rules ()
      [(_ t e1 e2 ...)
       (let ([b (task-lock t)])
         (let spin () (unless (box-cas! b #f #t) (spin)))
         (memory-order-acquire)
         (let ([v (begin e1 e2 ...)])
           (memory-order-release)
           (set-box! b #f)
           v))]))

  (define (check-task who v)
    (unless (task? v) (assertion-violation who "not a task" v)))

  (define (task-state* t)
    (check-task 'task-state t)
    (let ([state (task-state t)])
      (if (eq? state 'paused)
          (with-task-lock t
            (let ([state (task-state t)] [r (task-resumed t)])
              (if (and (eq? state 'paused) (or (and r (eq? (car r) (task-pause t))) (pending-request? t)))
                  'woken
                  state)))
          state)))

  (define (task-owner* t)
    (check-task 'task-owner t)
    (task-owner t))

  (define (task-request t)
    (check-task 'task-request t)
    (with-task-lock t
      (cond
        [(eq? (task-state t) 'done) #f]
        [(task-stop? t) 'stop]
        [(task-cancel t) 'cancel]
        [else #f])))

  (define live-mutex (make-mutex))
  (define live (make-eq-hashtable))

  (define (register-live! t)
    (with-kernel-mutex live-mutex (hashtable-set! live t #t)))

  (define (live-tasks)
    (with-kernel-mutex live-mutex (vector->list (hashtable-keys live))))

  (define (current-task)
    (thread-state-task (this-thread)))

  (define (current-owner)
    (let* ([s (this-thread)] [t (thread-state-task s)])
      (if t (task-acting t) (thread-state-acting s))))

  ;; Code left and re-entered by a continuation, as a pause does, acts
  ;; again for the name. A module body that raised has given back the name
  ;; it was loaded as already, which leaving code it called must keep. The
  ;; winders make no call, so no request lands between a wind's push or pop
  ;; and its change.
  (define (call-as-owner name thunk)
    (unless (procedure? thunk) (assertion-violation 'call-as-owner "not a procedure" thunk))
    (let* ([name (car (owner-entry 'call-as-owner name))] [outer #f] [s (this-thread)] [t (thread-state-task s)])
      (if t
          (dynamic-wind
            (lambda () (set! outer (task-acting t)) (task-acting-set! t name))
            thunk
            (lambda () (when (eq? (task-acting t) name) (task-acting-set! t outer))))
          (dynamic-wind
            (lambda () (set! outer (thread-state-acting s)) (thread-state-acting-set! s name))
            thunk
            (lambda () (when (eq? (thread-state-acting s) name) (thread-state-acting-set! s outer)))))))

  (define (masked-now? s)
    (let ([t (thread-state-task s)])
      (and t (fx> (task-mask t) 0))))

  ;; A task is live once made, so it is queued, forked or started before a
  ;; request can land: one landing in between would leave a task that
  ;; never runs, which exit then waits for.
  (define (new-task proc owner thread kind masked?)
    (let ([t (make-task proc owner thread kind (if masked? 1 0))])
      (register-live! t)
      t))

  ;;; The main loop

  (define queue-mutex (make-mutex))
  (define queue-ready (make-condition))
  (define queue-head '())
  (define queue-tail '())

  ;; Taking all the waiting items at once takes the mutex once per burst.
  (define taken '())

  ;; Only the main thread waits for the queue, so what it queues itself
  ;; wakes no one.
  (define (enqueue! item)
    (with-kernel-mutex queue-mutex
      (let ([cell (list item)])
        (if (null? queue-head)
            (set! queue-head cell)
            (set-cdr! queue-tail cell))
        (set! queue-tail cell))
      (unless (on-main-thread?) (condition-signal queue-ready))))

  (define (dequeue! wait?)
    (when (null? taken)
      (with-kernel-mutex queue-mutex
        (let loop ()
          (cond
            [(pair? queue-head)
             (set! taken queue-head)
             (set! queue-head '())]
            [wait? (condition-wait queue-ready queue-mutex) (loop)]))))
    (and (pair? taken)
         (let ([item (car taken)])
           (set! taken (cdr taken))
           item)))

  ;; Code leaving for the loop passes a thunk, since what follows, such as
  ;; finishing a task, must run outside the task's dynamic context.
  (define return-to-loop #f)

  ;; What a batch's items queue, and what batch-ended's advice queues, waits
  ;; for the next batch, so a flood of work is cut into batches. The task
  ;; that runs batch-ended is no batch of its own, or an idle loop would
  ;; never wait. It starts at once rather than queued, since another thread
  ;; may have queued work meanwhile, such as the resume of the task that
  ;; just paused.
  (define batch-ran? #f)

  ;; switching? is #t while a pause switches the task out or in, and while
  ;; the task unwinds to end; a request does not land then.
  (define (switch-to-loop! t thunk)
    (when t (task-switching?-set! t #t))
    (return-to-loop thunk))

  (define end-to-loop! switch-to-loop!)

  ;; Most items return normally, so the loop takes its continuation once,
  ;; not per item. A raise no item handles reaches unhandled-raise, so the
  ;; loop runs under that handler alone.
  (define (run-items! wait?)
    (let ([outer-return return-to-loop] [outer-task (thread-state-task main-state)])
      (call-with-only-handler unhandled-raise
        (lambda ()
          ;; A task left by a stop, or by a raise that a module body's
          ;; handler saw, comes back with its handlers still current.
          (let* ([loop-state (current-exception-state)]
                 [after (call/cc (lambda (k) (set! return-to-loop k) void))])
            (current-exception-state loop-state)
            (let ([t (thread-state-task main-state)])
              (when t (task-switching?-set! t #f)))
            (thread-state-task-set! main-state #f)
            (after))
          (let loop ()
            (when (and exiting-task (eq? (task-state exiting-task) 'done))
              (exit-left!))
            (when (and exit-batch (eq? (task-state (car exit-batch)) 'done))
              (exit-batch-ended!))
            (when (and batch-ran? (null? taken))
              (set! batch-ran? #f)
              (unless (or exiting? (eq? (wrapper-procedure-procedure batch-ended) do-nothing))
                (set! warned '())
                (start! (new-task (lambda (restore) (batch-ended)) kernel-owner #f 'kernel #f))))
            (let ([item (dequeue! wait?)])
              (when item
                (set! batch-ran? #t)
                (set! warned '())
                (if (task? item) (start! item) (item))
                (loop))))))
      (set! return-to-loop outer-return)
      (thread-state-task-set! main-state outer-task)))

  (define (run-main-loop)
    (timer-interrupt-handler timer-handler)
    (base-exception-handler unhandled-raise)
    (watch-signals!)
    (reset-handler
      (lambda ()
        (let ([t (thread-state-task main-state)])
          (end-to-loop! t (if t (lambda () (finish! t 'returned '())) void)))))
    (set-timer timer-ticks)
    (run-items! #t))

  (define (startable? t)
    (or (not (eq? (task-kind t) 'normal)) (not exiting?)))

  (define (start! t)
    (when (eq? (task-state t) 'queued)
      (cond
        [(task-stop? t) (finish! t 'stopped #f)]
        [(task-cancel t) => (lambda (b) (finish! t 'cancelled (unbox b)))]
        [(not (startable? t)) (finish! t 'unstarted #f)]
        [else (run-main-task! t)])))

  (define (task-restore t)
    (lambda (thunk)
      (unless (procedure? thunk) (assertion-violation 'restore "not a procedure" thunk))
      (with-mask-depth t 0 thunk)))

  ;; A task that has paused runs on the stack it paused on, whose loop may
  ;; have returned, so it ends through the running loop.
  (define (run-main-task! t)
    (task-state-set! t 'running)
    (thread-state-task-set! main-state t)
    (let ([results (call-with-values (lambda () ((task-proc t) (task-restore t))) list)])
      (thread-state-task-set! main-state #f)
      (if (task-continuation t)
          (end-to-loop! t (lambda () (finish! t 'returned results)))
          (finish! t 'returned results))))

  (define (finish! t how detail)
    (let ([joiners (with-task-lock t
                     (task-state-set! t 'done)
                     (task-how-set! t how)
                     (task-detail-set! t detail)
                     (let ([js (task-joiners t)]) (task-joiners-set! t '()) js))])
      (task-continuation-set! t #f)
      (unless (task-thread t)
        (drop-bodies-of! t)
        (forget-raised-in-body!))
      (with-kernel-mutex live-mutex (hashtable-delete! live t))
      (for-each (lambda (join) (join)) joiners)
      ;; Always, since without the mutex a task that ends on another thread
      ;; could miss a waiter that is being added and has not seen it end.
      (notify-end-waiters!)))

  ;; A compile cannot pause, so a warning raised twice comes within one
  ;; item.
  (define warned '())

  ;; A raise is reported before the stack unwinds, so advice on report sees
  ;; where it was raised.
  (define (unhandled-raise c)
    (let* ([s (this-thread)] [t (thread-state-task s)])
      (cond
        [(warning-only? c)
         (if (thread-state-main? s)
             (set! warned (report-warning-once c warned))
             (report-from-thread c))]
        [(not (thread-state-main? s))
         (if t
             (thread-task-raised t c)
             (begin (report-from-thread c) (reset)))]
        [(not t) (report-safely c) (reset)]
        [(task-stopping? t) (task-ended! t 'stopped #f)]
        [(cancelled? c) (task-ended! t 'cancelled (cancelled-reason c))]
        [else
         (report-safely c)
         (task-ended! t 'raised c)])))

  (define exiting-task-leaving? #f)

  (define (task-ended! t how detail)
    (end-to-loop! t (lambda () (finish! t how detail))))

  ;;; Requests

  (define timer-ticks 1000)
  (define ticking? #f)

  (define (pending-request? t)
    (if (task-stop-deferred? t)
        (or (task-stop? t) (fx= (task-winding t) 0))
        (or (task-stop? t) (task-cancel t))))

  ;; The main thread's handler also calls tick. A request lands only in a
  ;; task's own code, never in kernel bookkeeping or while the loop
  ;; switches the task out or in; a stop also lands while a stop unwinds
  ;; the task, skipping the winder it lands in. A request that finds
  ;; bookkeeping is looked at again at the next trap check, not a timer
  ;; period later: code that loops in step with the timer could meet
  ;; bookkeeping at every period.
  (define (timer-handler)
    (set-timer timer-ticks)
    (let* ([s (this-thread)] [t (thread-state-task s)])
      (when (and t (eq? (task-state t) 'running))
        (cond
          [(fx> (thread-state-kernel-depth s) 0)
           (when (or (task-stop? t) (and (task-cancel t) (fx= (task-mask t) 0)))
             (set-timer 1))]
          [(task-switching? t)
           (when (and (task-stopping? t) (task-stop? t)) (stop-now! t))]
          [ticking? (when (task-stop? t) (land-stop! t))]
          [else
           (when (and (thread-state-main? s) (not (eq? (wrapper-procedure-procedure tick) do-nothing)))
             (fluid-let ([ticking? #t])
               (with-mask-depth t (fx+ (task-mask t) 1)
                 (lambda () (guard (c [(not (serious-condition? c)) (void)] [#t (report-safely c)]) (tick))))))
           (deliver-running! t)]))))

  (define (deliver-running! t)
    (cond
      [(task-stop? t) (land-stop! t)]
      [(task-stop-deferred? t) (when (fx= (task-winding t) 0) (stop-now! t))]
      [(and (task-cancel t) (fx= (task-mask t) 0)) (raise-cancel-now! t)]))

  (define (deliver-at-pause! t)
    (cond
      [(task-stop? t) (land-stop! t) 'none]
      [(task-stop-deferred? t) (if (fx= (task-winding t) 0) (stop-now! t) 'none)]
      [(task-cancel t) (raise-cancel-now! t)]
      [else 'none]))

  ;; Escaping from a winder's before or after thunk would skip the rest of
  ;; it, and a with-mutex would keep its mutex for ever, so a first stop
  ;; that lands in one starts the unwinding once the thunk has run; a
  ;; further stop skips it.
  (define (land-stop! t)
    (if (and (fx> (task-winding t) 0) (not (task-stopping? t)))
        (begin
          (with-task-lock t (task-stop?-set! t #f))
          (task-stopping?-set! t #t)
          (task-stop-deferred?-set! t #t))
        (stop-now! t)))

  (define (poll! t)
    (when (fx= (thread-state-kernel-depth (this-thread)) 0)
      (deliver-running! t)))

  (define (stop-now! t)
    (with-task-lock t (task-stop?-set! t #f))
    (task-stopping?-set! t #t)
    (task-stop-deferred?-set! t #f)
    (if (task-thread t)
        ((task-escape t) (list 'stopped #f))
        (end-to-loop! t (lambda () (finish! t 'stopped #f)))))

  (define (raise-cancel-now! t)
    (let ([reason (with-task-lock t
                    (let ([b (task-cancel t)]) (task-cancel-set! t #f) (and b (unbox b))))])
      (raise-continuable (make-cancelled reason))))

  (define (wake-for-request! t)
    (let* ([seen (with-task-lock t (list (task-state t) (task-pause t) (task-waiting-on t)))]
           [state (car seen)] [token (cadr seen)] [waiting (caddr seen)])
      (when (eq? state 'paused)
        (if (task-thread t)
            (signal-thread-task! t)
            (enqueue! (lambda () (continue! t token wake-marker)))))
      (when waiting (wake-condition! (car waiting) (cdr waiting)))))

  ;; The waiter holds the mutex between its check and its wait, so the
  ;; broadcast takes it; a waiter that holds it for long is woken from a
  ;; thread of its own rather than holding up the canceller.
  (define (wake-condition! c m)
    (if (mutex-acquire m #f)
        (begin (condition-broadcast c) (mutex-release m))
        (fork-thread (lambda () (with-mutex m (condition-broadcast c))))))

  (define cancel-task
    (case-lambda
      [(t) (cancel-task t #f)]
      [(t reason)
       (check-task 'cancel-task t)
       (when (with-task-lock t
               (and (not (eq? (task-state t) 'done))
                    (begin (unless (or (task-cancel t) (task-stop? t)) (task-cancel-set! t (box reason))) #t)))
         (wake-for-request! t))
       (void)]))

  (define (stop-task t)
    (check-task 'stop-task t)
    (when (with-task-lock t
            (and (not (eq? (task-state t) 'done))
                 (begin (task-stop?-set! t #t) (task-cancel-set! t #f) #t)))
      (wake-for-request! t))
    (void))

  ;;; Masks

  ;; Requests land only at Chez's trap checks, which come at the entry of a
  ;; procedure that makes a call (CSUG 12.2), so a winder that makes none
  ;; changes the depth in one step with its wind's push or pop. A critical
  ;; wind would too, but each time it enables interrupts it runs the
  ;; timer's event handler.
  ;;
  ;; A swap, as parameterize's winders do, so code left and re-entered by a
  ;; continuation gets back the depth it had.
  (define-syntax swap-mask!
    (syntax-rules ()
      [(_ t other) (let ([d (task-mask t)]) (task-mask-set! t other) (set! other d))]))

  (define (with-mask-depth t depth thunk)
    (let ([other depth])
      (dynamic-wind
        (lambda () (swap-mask! t other))
        (lambda ()
          (when (and (fx= (task-mask t) 0) (pending-request? t)) (poll! t))
          (thunk))
        (lambda () (swap-mask! t other)))))

  (define (call-with-cancellation-masked proc)
    (unless (procedure? proc)
      (assertion-violation 'call-with-cancellation-masked "not a procedure" proc))
    (let ([t (current-task)])
      (if t
          (let* ([outer (task-mask t)] [open? #f] [other (fx+ outer 1)]
                 [restore (lambda (thunk)
                            (unless (procedure? thunk) (assertion-violation 'restore "not a procedure" thunk))
                            (unless open? (assertion-violation 'restore "its mask has returned"))
                            (with-mask-depth t outer thunk))])
            (dynamic-wind
              (lambda () (swap-mask! t other) (set! open? #t))
              (lambda () (proc restore))
              (lambda () (set! open? #f) (swap-mask! t other))))
          (proc (lambda (thunk) (thunk))))))

  ;; Winders run masked, while in and out run with interrupts on, so they
  ;; may wait for a mutex and a collection may run.
  (define (kernel-dynamic-wind in body out)
    (let ([t (current-task)])
      (if t
          (let ()
            (define (mask!)
              (task-mask-set! t (fx+ (task-mask t) 1))
              (task-winding-set! t (fx+ (task-winding t) 1)))
            ;; Code that is mostly winders may be in one at every tick, so a
            ;; stop held off by one lands at the first tick out of it.
            (define (unmask!)
              (task-mask-set! t (fx- (task-mask t) 1))
              (task-winding-set! t (fx- (task-winding t) 1))
              (when (and (task-stop-deferred? t) (fx= (task-winding t) 0)) (set-timer 1)))
            (dynamic-wind #t mask!
              (lambda ()
                (dynamic-wind in
                  (lambda () (dynamic-wind unmask! body mask!))
                  (lambda () (call-after-thunk t out))))
              unmask!))
          (dynamic-wind in body out))))

  ;;; Pauses

  (define wake-marker (string->uninterned-symbol "wake"))

  (define (make-resume t token)
    (let ([used? #f] [used-mutex (make-mutex)])
      (lambda (thunk)
        (unless (procedure? thunk) (assertion-violation 'resume "not a procedure" thunk))
        (when (with-kernel-mutex used-mutex (let ([u used?]) (set! used? #t) u))
          (assertion-violation 'resume "the task was resumed already"))
        (if (task-thread t)
            (resume-thread-task! t token thunk)
            (begin
              (with-task-lock t
                (when (eq? (task-pause t) token)
                  (task-resumed-set! t (cons token thunk))))
              (enqueue! (lambda () (continue! t token thunk))))))))

  ;; A wake that delivers nothing pauses again at the same pause, where a
  ;; resume queued before it still continues the task.
  (define (continue! t token thunk)
    (when (with-task-lock t
            (and (eq? (task-state t) 'paused) (eq? (task-pause t) token)
                 (begin
                   (task-state-set! t 'running)
                   (unless (eq? thunk wake-marker) (task-resumed-set! t #f))
                   #t)))
      (task-switching?-set! t #t)
      (thread-state-task-set! main-state t)
      ((task-continuation t) thunk)))

  ;; The receiver runs in the task, before it pauses, so a resume it calls
  ;; at once is queued and taken once the task has paused. A request that
  ;; arrives while the task pauses keeps it from pausing.
  (define (suspend receiver)
    (unless (procedure? receiver) (assertion-violation 'suspend "not a procedure" receiver))
    (let* ([s (this-thread)] [t (thread-state-task s)])
      (unless t (assertion-violation 'suspend "not in a task"))
      (let ([body (and (thread-state-main? s) (body-running))])
        (when body (assertion-violationf 'suspend "the body of module ~s is running" body)))
      (let ([r (deliver-at-pause! t)])
        (if (not (eq? r 'none))
            r
            (let ([token (string->uninterned-symbol "pause")])
              (task-pause-set! t token)
              (receiver (make-resume t token))
              (let wait ()
                (let ([thunk (if (thread-state-main? s) (pause-main! t token) (pause-thread! t token))])
                  (if (eq? thunk wake-marker)
                      (let ([r (deliver-at-pause! t)])
                        (if (eq? r 'none)
                            (begin (task-pause-set! t token) (wait))
                            (begin (task-pause-set! t #f) r)))
                      (begin (task-pause-set! t #f) (thunk))))))))))

  (define (pause-main! t token)
    (let ([thunk (call/cc
                   (lambda (k)
                     (if (with-task-lock t
                           (and (not (pending-request? t))
                                (begin
                                  (task-continuation-set! t k)
                                  (task-state-set! t 'paused)
                                  #t)))
                         (switch-to-loop! t void)
                         wake-marker)))])
      (task-switching?-set! t #f)
      thunk))

  ;; The continuation is kept only so task-frames can read a paused
  ;; thread task's frames.
  (define (pause-thread! t token)
    (let ([th (task-thread t)])
      (call/cc
        (lambda (k)
          (task-continuation-set! t k)
          (let ([thunk (kernel-section (this-thread) (with-mutex (thread-record-mutex th)
                         (with-task-lock t (task-state-set! t 'paused))
                         (let wait ()
                           (let ([thunk (with-task-lock t
                                          (let ([r (task-resumed t)])
                                            (cond
                                              [(and r (eq? (car r) token)) (task-resumed-set! t #f) (cdr r)]
                                              [(pending-request? t) wake-marker]
                                              [else #f])))])
                             (cond
                               [thunk (with-task-lock t (task-state-set! t 'running)) thunk]
                               [else (condition-wait (thread-record-condition th) (thread-record-mutex th)) (wait)])))))])
            (task-continuation-set! t #f)
            thunk)))))

  (define (resume-thread-task! t token thunk)
    (let ([th (task-thread t)])
      (with-mutex (thread-record-mutex th)
        (with-task-lock t
          (when (eq? (task-pause t) token)
            (task-resumed-set! t (cons token thunk))))
        (condition-signal (thread-record-condition th)))))

  (define (signal-thread-task! t)
    (let ([th (task-thread t)])
      (with-mutex (thread-record-mutex th)
        (condition-signal (thread-record-condition th)))))

  (define (join-task t)
    (check-task 'join-task t)
    (when (eq? t (current-task))
      (assertion-violation 'join-task "a task cannot wait for itself" t))
    (unless (eq? (task-state t) 'done)
      (suspend
        (lambda (resume)
          (unless (with-task-lock t
                    (and (not (eq? (task-state t) 'done))
                         (begin (task-joiners-set! t (cons (lambda () (resume void)) (task-joiners t))) #t)))
            (resume void)))))
    ;; finish! sets the state before how and detail, so a join that read
    ;; done outside the lock reads them under it.
    (let ([end (with-task-lock t (cons (task-how t) (task-detail t)))])
      (values (car end) (cdr end))))

  ;; The waiter records the condition it waits on, so a request can wake
  ;; it; a pending request lands when it wakes, as at a pause.
  (define kernel-condition-wait
    (case-lambda
      [(c m) (kernel-condition-wait c m #f)]
      [(c m timeout)
       (let ([t (current-task)])
         (if (not t)
             (condition-wait c m timeout)
             (if (eq? (deliver-at-pause! t) 'none)
                 (begin
                   (with-task-lock t (task-waiting-on-set! t (cons c m)))
                   (let ([woken (or (and (pending-request? t) #t) (condition-wait c m timeout))])
                     (with-task-lock t (task-waiting-on-set! t #f))
                     (deliver-at-pause! t)
                     woken))
                 #t)))]))

  ;; The main thread would block every task.
  (define (kernel-sleep duration)
    (cond
      [(on-main-thread?)
       (assertion-violation 'sleep "would block the main thread; pause a task instead")]
      [(current-task)
       (let ([m (make-mutex)] [c (make-condition)]
             [deadline (add-duration (current-time 'time-monotonic) duration)])
         (with-mutex m
           (let wait ()
             (let ([left (time-difference deadline (current-time 'time-monotonic))])
               (when (time>? left (make-time 'time-duration 0 0))
                 (kernel-condition-wait c m left)
                 (wait))))))]
      [else (sleep duration)]))

  ;;; Threads that are tasks

  (define (fork-task proc)
    (unless (procedure? proc) (assertion-violation 'fork-task "not a procedure" proc))
    (let* ([s (this-thread)] [owner (current-owner)])
      (unless owner (assertion-violation 'fork-task "this thread acts for no owner; name one with call-as-owner"))
      (kernel-section s
        (let ([t (new-task proc owner (make-thread-record) 'normal (masked-now? s))])
          (with-task-lock t (task-state-set! t 'running))
          (fork-thread (lambda () (run-thread-task! t)))
          t))))

  ;; A stop escapes to the thread's base; a further stop escapes again,
  ;; skipping the winder it lands in.
  (define (run-thread-task! t)
    (current-thread-state (make-thread-state (get-thread-id) #f t #f 0))
    (timer-interrupt-handler timer-handler)
    (set-timer timer-ticks)
    (let ([outcome (call/cc
                     (lambda (k)
                       (task-escape-set! t k)
                       (call-with-values
                         (lambda () ((task-proc t) (task-restore t)))
                         (lambda results (list 'returned results)))))])
      (set-timer 0)
      (finish! t (car outcome) (cadr outcome))))

  (define (thread-task-raised t c)
    (cond
      [(task-stopping? t) ((task-escape t) (list 'stopped #f))]
      [(cancelled? c) ((task-escape t) (list 'cancelled (cancelled-reason c)))]
      [else
       (report-from-thread c)
       ((task-escape t) (list 'raised c))]))

  ;; Advice on report may change state only the main thread may change, so
  ;; a raise on another thread is reported there, as the owner the raising
  ;; code acted for.
  (define (report-from-thread c)
    (spawn-task* (lambda (restore) (report-safely c)) (or (current-owner) kernel-owner) 'kernel #f))

  ;;; Module bodies

  ;; A module's body runs in the loading task as its module. Its code is
  ;; Chez's library body, which no winder can wrap, so the load that ran it
  ;; drops a body left without reaching its end, as finish! does for a task
  ;; that ended inside one.
  (define-record-type running-body
    (nongenerative)
    (sealed #t)
    (fields name task outer-acting outer-state drop guarded?))

  (define running-bodies '())

  (define (body-running)
    (and (pair? running-bodies) (running-body-name (car running-bodies))))

  (define (running-body-records) running-bodies)

  (define (acting-set! t name)
    (if t (task-acting-set! t name) (thread-state-acting-set! main-state name)))

  ;; The body's handler is the last its own code reaches, so it sees only a
  ;; raise that leaves the body. guarded?: the load that runs the body
  ;; drops it if it is left; Chez also runs a body when code refers to the
  ;; variable of a module not yet loaded, outside any load. There the body
  ;; is dropped where it raises, before the code it called is left.
  (define (begin-body! name drop guarded?)
    (let* ([t (thread-state-task main-state)]
           [outer-state (current-exception-state)]
           [b #f]
           [state (with-exception-handler (lambda (c) (body-raised b c)) current-exception-state)])
      (set! b (make-running-body name t (if t (task-acting t) (thread-state-acting main-state)) outer-state drop guarded?))
      (kernel-section main-state
        (set! running-bodies (cons b running-bodies))
        (acting-set! t name))
      (current-exception-state state)
      b))

  ;; Chez's invoke unwinds out of a failed body before it raises again, so
  ;; the raise is reported outside the body. The body notes the module it
  ;; was raised in, the innermost first, until the load that ran it is
  ;; left; a handler may report the raise with more conditions added.
  (define raised-in-body (make-thread-parameter #f))

  ;; Setting a thread parameter takes Chez's global thread mutex, and every
  ;; task's end forgets.
  (define (forget-raised-in-body!)
    (when (raised-in-body) (raised-in-body #f)))

  (define (raised-in c)
    (let ([r (raised-in-body)])
      (and r
           (let ([parts (lambda (x) (if (condition? x) (simple-conditions x) (list x)))])
             (exists (lambda (part) (memq part (parts c))) (parts (car r))))
           (cdr r))))

  (define (body-raised b c)
    (cond
      [(and (not (warning-only? c)) (memq b running-bodies))
       (unless (raised-in c) (raised-in-body (cons c (running-body-name b))))
       (unless (running-body-guarded? b) (drop-body! b))
       (raise c)]
      [else (raise-continuable c)]))

  (define (end-body! b)
    (kernel-section main-state
      (set! running-bodies (remq b running-bodies))
      (acting-set! (running-body-task b) (running-body-outer-acting b))))

  (define (finish-body! b)
    (end-body! b)
    (current-exception-state (running-body-outer-state b)))

  ;; Requests wait, so a stop cannot leave the body ended and its module
  ;; not marked.
  (define (drop-body! b)
    (kernel-section main-state
      (when (memq b running-bodies)
        (end-body! b)
        ((running-body-drop b) (running-body-name b)))))

  (define (drop-bodies-since! outer)
    (for-each (lambda (b) (unless (memq b outer) (drop-body! b))) running-bodies))

  (define (drop-bodies-of! t)
    (for-each (lambda (b) (when (eq? (running-body-task b) t) (drop-body! b))) running-bodies))

  ;; A resume may be called once, so whoever takes a waiter off the list,
  ;; under the mutex, is the one to call it.
  (define waiters-mutex (make-mutex))
  (define end-waiters '())

  (define (add-end-waiter! resume)
    (with-kernel-mutex waiters-mutex (set! end-waiters (cons resume end-waiters))))

  (define (notify-end-waiters!)
    (let ([ws (with-kernel-mutex waiters-mutex (let ([ws end-waiters]) (set! end-waiters '()) ws))])
      (for-each (lambda (resume) (resume void)) ws)))

  ;;; Spawning

  (define (spawn-task* proc owner kind masked?)
    (kernel-section (this-thread)
      (let ([t (new-task proc owner #f kind masked?)])
        (enqueue! t)
        t)))

  (define (spawn-task proc)
    (unless (procedure? proc) (assertion-violation 'spawn-task "not a procedure" proc))
    (let* ([s (this-thread)] [owner (current-owner)])
      (unless owner (assertion-violation 'spawn-task "this thread acts for no owner; name one with call-as-owner"))
      (spawn-task* proc owner 'normal (masked-now? s))))

  (define (spawn-kernel-task proc)
    (spawn-task* proc kernel-owner 'kernel #f))

  ;;; Frames of a paused task, as data

  (define (task-frames* t)
    (check-task 'task-frames t)
    (case (task-state t)
      [(done) '()]
      [(running) #f]
      [(queued) '()]
      [else
       (let ([k (task-continuation t)])
         (if k
             (let loop ([o (inspect/object k)] [frames '()])
               (if (and o (eq? (o 'type) 'continuation))
                   (let* ([code (o 'code)]
                          [name (and code (code 'name))]
                          [source (let ([s (o 'source-object)]) (if (procedure? s) (s 'value) s))]
                          [frames (cons (cons name source) frames)])
                     (if (fx> (o 'depth) 1) (loop (o 'link) frames) (reverse frames)))
                   (reverse frames)))
             '()))]))

  ;;; Exit

  (define leaving-to-exit #f)
  (define exiting-task #f)
  (define raised-leaving '())
  (define exiting? #f)

  (define (exit . arguments)
    (let* ([s (this-thread)] [t (thread-state-task s)])
      (cond
        [(not (thread-state-main? s))
         (enqueue! (lambda () (apply exit arguments)))
         (when t ((task-escape t) (list 'returned '())))]
        [exiting?
         (when t (task-ended! t 'returned '()))]
        [t
         (unless leaving-to-exit
           (set! leaving-to-exit arguments)
           (set! exiting-task t)
           (set! exiting-task-leaving? #t))
         (task-ended! t 'returned '())]
        [else (start-exit! arguments '())])))

  (define (exit-left!)
    (let ([arguments leaving-to-exit] [raised (reverse raised-leaving)])
      (set! leaving-to-exit #f)
      (set! exiting-task #f)
      (set! exiting-task-leaving? #f)
      (set! raised-leaving '())
      (start-exit! arguments raised)))

  ;; exit-anyway? is asked in a task, so that its advice can wait for the
  ;; user's answer. Then the batch exit was called in ends before anything
  ;; stops or runs an exit action, so batch-ended's advice sees what the
  ;; batch changed.
  ;; The loop, not that task, goes on with the exit once the task has ended,
  ;; so a cancel or a stop that ends it cannot drop the exit.
  (define exit-batch #f)

  (define (start-exit! arguments raised)
    (cond
      [exiting? (void)]
      [exit-batch (stop-task (car exit-batch))]
      [(null? raised)
       (set! batch-ran? #f)
       (let ([t (new-task end-exiting-batch kernel-owner #f 'kernel #f)])
         (set! exit-batch (cons t arguments))
         (start! t))]
      [else
       (spawn-kernel-task
         (lambda (restore)
           (when (and (for-all (lambda (c) (exit-anyway? c)) raised)
                      (not (or exiting? exit-batch)))
             (set! exit-batch (cons (spawn-kernel-task end-exiting-batch) arguments)))))]))

  (define (end-exiting-batch restore) (batch-ended))

  (define (exit-batch-ended!)
    (let ([arguments (cdr exit-batch)])
      (set! exit-batch #f)
      (set! exiting? #t)
      (stop-main-tasks!)
      (spawn-kernel-task (lambda (restore) (run-exit-actions! arguments)))))

  (define (wait-until done?)
    (let loop ()
      (unless (done?)
        (suspend
          (lambda (resume)
            (add-end-waiter! resume)
            (when (done?) (notify-end-waiters!))))
        (loop))))

  ;; Once the stopped tasks have ended, the exit actions run, the highest
  ;; ranked owner's first, so a module's run before those of its imports;
  ;; each runs in a task of its own, which may pause. Tasks on threads
  ;; of their own stop last, since an exit action may wait on one.
  (define (run-exit-actions! arguments)
    (wait-until
      (lambda ()
        (not (exists (lambda (t) (and (eq? (task-kind t) 'normal) (not (task-thread t)))) (live-tasks)))))
    (for-each
      (lambda (owner)
        (for-each (lambda (action) (run-cleanup! owner action)) (hashtable-ref exit-actions owner '())))
      (list-sort (lambda (a b) (owner<? b a)) (vector->list (hashtable-keys exit-actions))))
    (let ([threads (filter task-thread (live-tasks))])
      (for-each stop-task threads)
      (join-in-time threads))
    (finish-exit! arguments))

  ;; No stop reaches a thread that waits in C, so an exit that waited for it
  ;; could take for ever, and so could the restart that is to be rid of it.
  (define most-exit-seconds 5)

  (define (join-in-time threads)
    (define (done?) (for-all (lambda (t) (eq? (task-state t) 'done)) threads))
    (unless (done?)
      (let ([overdue? #f])
        (fork-thread
          (lambda ()
            (sleep (make-time 'time-duration 0 most-exit-seconds))
            (set! overdue? #t)
            (notify-end-waiters!)))
        (wait-until (lambda () (or overdue? (done?)))))))

  (define (run-cleanup! owner thunk)
    (let ([t (spawn-task* (lambda (restore) (thunk)) owner 'cleanup #f)])
      (set! running-cleanup t)
      (join-task t)
      (set! running-cleanup #f)))

  ;; While a stop or exit unwinds a task, each winder's raise is taken
  ;; where it happens, as Emacs catches the error of each kill-emacs-hook
  ;; function, and the unwinding goes on: no handler of the task may catch
  ;; it and carry on. A cancel is no fault, so it is not reported, but one
  ;; that cut a winder of the exiting task still makes exit ask.
  (define (call-after-thunk t out)
    (if (or (task-stopping? t) (and exiting-task-leaving? (eq? t exiting-task)))
        (call/cc
          (lambda (k)
            (call-with-only-handler
              (lambda (c)
                (cond
                  [(warning-only? c) (set! warned (report-warning-once c warned))]
                  [else
                   (unless (cancelled? c) (report-safely c))
                   (when (eq? t exiting-task) (set! raised-leaving (cons c raised-leaving)))
                   (k (void))]))
              out)))
        (out)))

  (define (stop-main-tasks!)
    (for-each
      (lambda (t)
        (unless (or (task-thread t) (not (eq? (task-kind t) 'normal)) (eq? (task-state t) 'done))
          (stop-task t)))
      (live-tasks)))

  ;; The program starts again only once Chez has ended, since only then
  ;; has every exit action run and every port been flushed.
  (define restart-marker (string->uninterned-symbol "restart"))

  (define (restart) (exit restart-marker))

  ;; A caller that sees status 0 takes the output for whole.
  (define (finish-exit! arguments)
    (flush-output! #f)
    (cond
      [(and (pair? arguments) (eq? (car arguments) restart-marker))
       ((foreign-procedure "host_request_restart" () void))
       (chez:exit 0)]
      [(and (standard-output-lost?)
            (or (null? arguments) (eqv? (car arguments) 0) (eq? (car arguments) (void))))
       (chez:exit 1)]
      [else (apply chez:exit arguments)]))

  (define running-cleanup #f)

  (define (take-signal! sig)
    ((foreign-procedure "host_take_signal" (int) int) sig))

  ;; A blocked foreign call would hold up every thread at the next
  ;; collection, so the wait lets collections run. Once exit is under way
  ;; the thread answers SIGINT itself, since what holds the exit up may
  ;; hold the main thread and the loop for ever. A thread that ended on a
  ;; raise would lose every later signal, Ctrl-C included.
  (define (watch-signals!)
    (let ([wait-signal (foreign-procedure __collect_safe "host_wait_signal" () int)])
      (fork-thread
        (lambda ()
          (let loop ()
            (let ([sig (wait-signal)])
              (when (fx> sig 0)
                (guard (c [#t (report-from-thread c)])
                  (unless (and (fx= sig 2) (interrupt-exit!))
                    (enqueue! (lambda () (handle-signal! sig)))))
                (loop))))))
      (take-signal! 2)))

  ;; A further stop skips the winder a first stop left running.
  (define (interrupt-exit!)
    (cond
      [exiting?
       (let ([t running-cleanup]) (when t (stop-task t)))
       (for-each stop-task (filter task-stopping? (live-tasks)))
       #t]
      [exit-batch => (lambda (b) (stop-task (car b)) #t)]
      [else #f]))

  (define signal-handlers (make-eqv-hashtable))

  (define (handle-signal! sig)
    (cond
      [(and (fx= sig 2) (interrupt-exit!)) (void)]
      [(hashtable-ref signal-handlers sig #f)
       => (lambda (entry) (spawn-task* (lambda (restore) ((cdr entry) sig)) (car entry) 'normal #f))]
      [(fx= sig 2) (exit)]))

  (define (kernel-register-signal-handler sig handler)
    (unless (fixnum? sig) (assertion-violation 'register-signal-handler "not a signal number" sig))
    (unless (procedure? handler) (assertion-violation 'register-signal-handler "not a procedure" handler))
    (check-main-thread 'register-signal-handler)
    (let ([owner (changing-owner 'register-signal-handler)])
      (kernel-section (this-thread)
        (unless (or (fx= sig 2) (hashtable-contains? signal-handlers sig))
          (take-signal! sig))
        (hashtable-set! signal-handlers sig (cons owner handler)))
      (void)))

  ;;; Changeable definitions

  ;; The value a name exports is one wrapper procedure, made at its first
  ;; definition and kept for the life of the process, so a value held
  ;; elsewhere follows every change. advice: (owner . procedure), the
  ;; newest first and outermost, as Emacs's nadvice orders it.
  (define-record-type definition
    (nongenerative)
    (sealed #t)
    (fields symbol (mutable definer) (mutable procedure) (mutable doc) (mutable override) (mutable advice) gate)
    (protocol
      (lambda (new)
        (lambda (symbol gate) (new symbol #f #f #f #f '() gate)))))

  (define definitions (make-eq-hashtable))

  (define module-definition-table (make-eq-hashtable))

  (define (changeable? v)
    (and (wrapper-procedure? v) (definition? (wrapper-procedure-data v))))

  (define (definition-of who v)
    (unless (changeable? v)
      (assertion-violation who "not a changeable procedure" v))
    (wrapper-procedure-data v))

  (define (changeable-definer v) (definition-definer (definition-of 'changeable-definer v)))

  (define (definition-wrapper symbol) (hashtable-ref definitions symbol #f))

  ;; One argument is the common case, so advice makes no list for it.
  (define (advised advice inner)
    (case-lambda
      [(a) (advice inner a)]
      [arguments (apply advice inner arguments)]))

  (define (retarget! w)
    (let* ([d (wrapper-procedure-data w)]
           [override (definition-override d)]
           [chain (fold-right (lambda (a inner) (advised (cdr a) inner))
                    (if override (cdr override) (definition-procedure d))
                    (definition-advice d))])
      (set-wrapper-procedure-procedure! w (if (definition-gate d) ((definition-gate d) chain) chain))))

  ;; Chez names a procedure after the variable it is first bound to, so the
  ;; wrapper's own name is the definition's symbol, for errors and samples.
  ;; Mask -1: an arity-checking wrapper would refuse calls after a
  ;; redefinition that changes the arity.
  (define (make-changeable-wrapper symbol)
    (make-wrapper-procedure void -1 (make-definition symbol #f)))

  (define (new-wrapper symbol gate)
    (let ([w (make-wrapper-procedure void -1 (make-definition symbol gate))])
      (hashtable-set! definitions symbol w)
      w))

  ;; made: a wrapper from make-changeable-wrapper, for a name not yet
  ;; defined, which code evaluated before the definition may already hold.
  (define define-changeable!
    (case-lambda
      [(owner symbol procedure doc) (define-changeable! owner symbol procedure doc #f)]
      [(owner symbol procedure doc made)
       (kernel-section (this-thread)
         (let* ([w (or (hashtable-ref definitions symbol #f)
                       (and made (begin (hashtable-set! definitions symbol made) made))
                       (new-wrapper symbol #f))]
                [d (wrapper-procedure-data w)])
           (unless (eq? (definition-definer d) owner)
             (definition-definer-set! d owner)
             (hashtable-update! module-definition-table owner (lambda (ds) (cons (cons symbol w) ds)) '()))
           (definition-procedure-set! d procedure)
           (definition-doc-set! d doc)
           (retarget! w)
           w))]))

  (define (kernel-define! symbol procedure gate)
    (let* ([w (new-wrapper symbol gate)] [d (wrapper-procedure-data w)])
      (definition-definer-set! d kernel-owner)
      (definition-procedure-set! d procedure)
      (retarget! w)
      w))

  (define (module-definitions name)
    (unless (owner-name? name) (assertion-violation 'module-definitions "not a module name" name))
    (let ([e (hashtable-ref owners name #f)])
      (if e (reverse (hashtable-ref module-definition-table (car e) '())) '())))

  (define-syntax changing-definition
    (syntax-rules ()
      [(_ who p d e1 e2 ...)
       (let ([d (definition-of who p)])
         (check-main-thread who)
         (kernel-section (this-thread) e1 e2 ... (retarget! p))
         (void))]))

  ;; Adding advice again moves it outermost, as nadvice does.
  (define (advice-add! p advice)
    (unless (procedure? advice) (assertion-violation 'advice-add! "not a procedure" advice))
    (let ([owner (changing-owner 'advice-add!)])
      (changing-definition 'advice-add! p d
        (definition-advice-set! d
          (cons (cons owner advice) (remp (lambda (a) (eq? (cdr a) advice)) (definition-advice d)))))))

  (define (advice-remove! p advice)
    (unless (procedure? advice) (assertion-violation 'advice-remove! "not a procedure" advice))
    (changing-definition 'advice-remove! p d
      (definition-advice-set! d (remp (lambda (a) (eq? (cdr a) advice)) (definition-advice d)))))

  (define (override-set! p replacement)
    (unless (procedure? replacement) (assertion-violation 'override-set! "not a procedure" replacement))
    (let ([owner (changing-owner 'override-set!)])
      (changing-definition 'override-set! p d
        (definition-override-set! d (cons owner replacement)))))

  (define (override-remove! p)
    (changing-definition 'override-remove! p d
      (definition-override-set! d #f)))

  (define (definition-changes p)
    (let* ([d (definition-of 'definition-changes p)] [override (definition-override d)])
      (append
        (map (lambda (a) (list (car a) 'advice (cdr a))) (definition-advice d))
        (if override (list (list (car override) 'override #f)) '())
        (list (list (definition-definer d) 'define #f)))))

  (define (definition-documentation p)
    (definition-doc (definition-of 'definition-documentation p)))

  ;;; The kernel's own changeable procedures

  (define (do-nothing) (void))

  ;; A report names the owner the raising code acted for, which advice on
  ;; report that acts as its own owner would otherwise stand in for.
  (define reporting-owner (make-thread-parameter #f))

  (define (write-report c)
    (let ([o (or (reporting-owner) (current-owner))])
      (write-condition c (and o (module-owner? o) o))))

  (define (report-owner) (reporting-owner))

  (define (as-reported chain)
    (lambda (c)
      (parameterize ([reporting-owner (or (raised-in c) (current-owner))])
        (chain c))))

  (define report (kernel-define! 'report write-report as-reported))
  (define tick (kernel-define! 'tick do-nothing #f))
  (define batch-ended (kernel-define! 'batch-ended do-nothing #f))
  (define module-loaded (kernel-define! 'module-loaded (lambda (name) (void)) #f))
  (define exit-anyway? (kernel-define! 'exit-anyway? (lambda (c) #t) #f))

  ;; A cancel that lands in report's advice is the task's, not a failure
  ;; to report.
  (define (report-safely c)
    (guard (e [(not (cancelled? e)) (write-report c) (write-report e)])
      (report c)))

  (define (report-warning who message . irritants)
    (unless (or (not who) (symbol? who) (string? who))
      (assertion-violation 'report-warning "not a symbol, a string or #f" who))
    (unless (string? message)
      (assertion-violation 'report-warning "not a string" message))
    (report-safely
      (condition (make-warning) (if who (make-who-condition who) (condition)) (make-format-condition)
                 (make-message-condition message) (make-irritants-condition irritants))))

  ;; Chez runs its source optimizer twice, so one compile warning can be
  ;; raised twice; a warning whose text was reported already is not
  ;; reported again.
  (define (report-warning-once c reported)
    (let ([text (condition-text c)])
      (if (member text reported)
          reported
          (begin (report-safely c) (cons text reported)))))

  ;; A raise is reported in its own dynamic context, before anything
  ;; unwinds, so that advice on report can inspect it there.
  (define (call-reporting thunk)
    (call/cc
      (lambda (k)
        (with-exception-handler
          (lambda (c)
            (cond
              [(warning-only? c) (set! warned (report-warning-once c warned))]
              [(cancelled? c) (raise-continuable c)]
              [else (report-safely c) (k (void))]))
          thunk))))

  (record-writer (record-type-descriptor task)
    (lambda (t p wr) (display "#<task>" p)))

)
