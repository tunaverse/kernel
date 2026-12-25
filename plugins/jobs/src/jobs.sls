#!kernel
(plugin jobs)
(import (kernel program) (paths) (tables) (prefix (paths text) text:))
(import (rename (only (chezscheme) enable-interrupts) (enable-interrupts chez:enable-interrupts)))

;; The internals are in a module form, so that they stay private and a
;; job's thread runs no changeable definition, which advice could change
;; under it.
(module ((define-worker make-worker) (define-disk-worker make-worker) start-job send-to-job! send-to-job-in-time! job-goes-on! stop-job! freeze-vector
         job-record? worker-record? worker-name worker-imports worker-source worker-disk? worker-may-run-late?
         check-start check-sendable without-cancels)

  (define main-thread (get-thread-id))

  (define result-limit 64)

  (define-record-type (worker make-worker worker-record?)
    (sealed #t)
    (fields name imports source disk? may-run-late? (mutable procedure))
    (protocol
      (lambda (new)
        (case-lambda
          [(name imports source) (new name imports source #f #f #f)]
          [(name imports source may-run-late?) (new name imports source #t may-run-late? #f)]))))

  ;; A cancel can land in a delivery before it counts its value, so
  ;; delivered is the number of the newest value delivered, not a count: a
  ;; later delivery makes up for a lost one. task is the job's thread.
  (define-record-type (job make-job job-record?)
    (sealed #t)
    (fields worker owner on-result on-end mutex wake
            (mutable inputs-front) (mutable inputs-back) (mutable sent) (mutable delivered)
            (mutable stop?) (mutable ended?) (mutable task) (mutable refuses?))
    (protocol
      (lambda (new)
        (lambda (worker owner on-result on-end)
          (new worker owner on-result on-end (make-mutex) (make-condition)
               '() '() 0 0 #f #f #f #f)))))

  ;; A change to a job and its condition-signal must not be split by a
  ;; cancel, which would lose the wake-up.
  (define-syntax with-job-mutex
    (syntax-rules ()
      [(_ j e1 e2 ...)
       (call-with-cancellation-masked
         (lambda (restore) (with-mutex (job-mutex j) e1 e2 ...)))]))

  (define-syntax define-worker
    (lambda (x)
      (define (head? ids)
        (and (for-all identifier? ids) (fx<= (length ids) 4)))
      ;; import is matched by name: at the top level it is the program's own.
      (syntax-case x ()
        [(_ (id input emit receive ...) (import spec ...) body1 body2 ...)
         (and (head? #'(id input emit receive ...)) (identifier? #'import) (eq? (syntax->datum #'import) 'import))
         #'(define-public id
             (make-worker 'id '(spec ...) '(lambda (input emit receive ...) body1 body2 ...)))]
        [(_ (id input emit receive ...) body1 body2 ...)
         (head? #'(id input emit receive ...))
         #'(define-public id
             (make-worker 'id '() '(lambda (input emit receive ...) body1 body2 ...)))])))

  (define-syntax define-disk-worker
    (lambda (x)
      (define (named? id name) (and (identifier? id) (eq? (syntax->datum id) name)))
      (define (definition head late? specs body)
        (syntax-case head ()
          [(id name input emit receive ...)
           (and (for-all identifier? #'(id name input emit receive ...)) (fx<= (length #'(receive ...)) 1))
           (with-syntax ([late? late?] [specs specs] [body body])
             #'(define-public id
                 (make-worker 'id 'specs '(lambda (name input emit receive ...) . body) late?)))]
          [_ (syntax-violation 'jobs:define-disk-worker "expected (id name input emit [receive])" x head)]))
      (syntax-case x ()
        [(_ head (late) (import spec ...) body1 body2 ...)
         (and (named? #'late 'may-run-late) (named? #'import 'import))
         (definition #'head #'#t #'(spec ...) #'(body1 body2 ...))]
        [(_ head (late) body1 body2 ...)
         (named? #'late 'may-run-late)
         (definition #'head #'#t #'() #'(body1 body2 ...))]
        [(_ head (import spec ...) body1 body2 ...)
         (named? #'import 'import)
         (definition #'head #'#f #'(spec ...) #'(body1 body2 ...))]
        [(_ head body1 body2 ...)
         (definition #'head #'#f #'() #'(body1 body2 ...))])))

  (define (plain-atom? v)
    (or (number? v) (char? v) (string? v) (symbol? v) (boolean? v) (bytevector? v) (null? v)))

  (define frozen-mutex (make-mutex))
  (define frozen-vectors (make-weak-eq-hashtable))

  (define (registered? v) (eq-hashtable-contains? frozen-vectors v))

  (define (frozen? v) (with-mutex frozen-mutex (registered? v)))

  (define (plain-walk? v skip?)
    (if (or (pair? v) (vector? v))
        (let ([marks (make-eq-hashtable)])
          (define (walk v)
            (cond
              [(pair? v) (walk-list v '())]
              [(vector? v)
               (case (eq-hashtable-ref marks v #f)
                 [(done) #t]
                 [(walking) #f]
                 [else
                  (or (and (immutable-vector? v) (skip? v))
                      (begin
                        (eq-hashtable-set! marks v 'walking)
                        (let ([n (vector-length v)])
                          (let loop ([i 0])
                            (cond
                              [(fx= i n) (eq-hashtable-set! marks v 'done) #t]
                              [(walk (vector-ref v i)) (loop (fx+ i 1))]
                              [else #f])))))])]
              [else (plain-atom? v)]))
          (define (walk-list p spine)
            (cond
              [(pair? p)
               (case (eq-hashtable-ref marks p #f)
                 [(done) (finish spine)]
                 [(walking) #f]
                 [else
                  (eq-hashtable-set! marks p 'walking)
                  (and (walk (car p)) (walk-list (cdr p) (cons p spine)))])]
              [else (and (walk p) (finish spine))]))
          (define (finish spine)
            (for-each (lambda (p) (eq-hashtable-set! marks p 'done)) spine)
            #t)
          (walk v))
        (plain-atom? v)))

  ;; plain-data:plain-data? would walk a frozen vector every time; here it counts as
  ;; walked. The first walk sets each immutable vector aside and looks
  ;; them all up at once, so a check takes the mutex once rather than once
  ;; per frozen vector, and holds it during no walk. A vector set aside is
  ;; not walked for cycles, so when one is not frozen the check walks
  ;; again and looks each up as it reaches it.
  (define (sendable? v)
    (let ([held '()])
      (and (plain-walk? v (lambda (v) (set! held (cons v held)) #t))
           (or (null? held)
               (with-mutex frozen-mutex (for-all registered? held))
               (plain-walk? v frozen?)))))

  (define (check-sendable who v)
    (unless (sendable? v)
      (assertion-violation who "not plain data" v)))

  (define (freeze-vector v)
    (unless (vector? v)
      (assertion-violation 'jobs:freeze "not a vector" v))
    (check-sendable 'jobs:freeze v)
    (let ([frozen (vector->immutable-vector v)])
      (with-mutex frozen-mutex (eq-hashtable-set! frozen-vectors frozen #t))
      frozen))

  (define (import-spec-library spec)
    (if (and (pair? spec) (memq (car spec) '(only except prefix rename add-prefix drop-prefix alias for library)))
        (import-spec-library (cadr spec))
        spec))

  (define (uses-kernel? name)
    (let ([seen (make-hashtable equal-hash equal?)])
      (let walk ([name name])
        (cond
          [(memq (car name) (list 'kernel (string->symbol program-name))) #t]
          [(hashtable-contains? seen name) #f]
          [else
           (hashtable-set! seen name #t)
           (exists walk (library-requirements name))]))))

  (define (without-cancels thunk)
    (call-with-cancellation-masked (lambda (restore) (thunk))))

  ;; A local import in Chez's own environment, because Chez never frees an
  ;; environment made by environment. Evaluating the import loads and
  ;; invokes the libraries here, on the main thread, the only thread that
  ;; loads libraries. A body must be safe, whatever settings code on the
  ;; main thread has left. Chez's compiler drops any condition raised while
  ;; it folds constants, a cancel included, so the compile holds cancels
  ;; off.
  (define (worker-procedure! w)
    (or (worker-procedure w)
        (let* ([specs (worker-imports w)]
               [p (without-cancels
                    (lambda ()
                      (parameterize ([optimize-level 2]
                                     [enable-unsafe-application #f]
                                     [enable-unsafe-variable-reference #f])
                        (eval (if (null? specs)
                                  (worker-source w)
                                  `(let () (import ,@specs) ,(worker-source w)))
                              (scheme-environment)))))])
          (for-each
            (lambda (spec)
              (let ([name (import-spec-library spec)])
                (when (uses-kernel? name)
                  (assertion-violation (worker-name w) "a worker cannot import a library that uses the kernel" name))))
            specs)
          (let ([p (cond
                     [(worker-disk? w)
                      (if (fx= (procedure-arity-mask p) 8)
                          (lambda (input emit receive) (p (car input) (cdr input) emit))
                          (lambda (input emit receive) (p (car input) (cdr input) emit receive)))]
                     [(fx= (procedure-arity-mask p) 4) (lambda (input emit receive) (p input emit))]
                     [else p])])
            (worker-procedure-set! w p)
            p))))

  ;; A cancel landing in on-result or on-end would lose a value or the end,
  ;; and leave a task waiting for them paused forever, so they run with the
  ;; count and with cancels held off, as Emacs runs process filters and
  ;; sentinels with inhibit-quit bound.
  (define (deliver! j n v)
    (without-cancels
      (lambda ()
        (with-job-mutex j
          (let ([half (fxsrl result-limit 1)] [before (fx- (job-sent j) (job-delivered j))])
            (job-delivered-set! j (fxmax n (job-delivered j)))
            (when (and (fx> before half) (fx<= (fx- (job-sent j) (job-delivered j)) half))
              (condition-signal (job-wake j)))))
        ((job-on-result j) v))))

  ;; What the body raised comes tagged, since it may be #f or stopped.
  (define (finish! j ended)
    (without-cancels
      (lambda ()
        ((job-on-end j)
         (if (pair? ended)
             (let ([raised (cdr ended)]) (report raised) raised)
             ended)))))

  ;; A stopped job's value is still sent, since a stop does not undo the
  ;; work the value reports; the job ends after it.
  (define (queue-result! j v)
    (let-values ([(n stopped?)
                  (with-job-mutex j
                    (let wait ()
                      (when (and (fx>= (fx- (job-sent j) (job-delivered j)) result-limit) (not (job-stop? j)))
                        (condition-wait (job-wake j) (job-mutex j))
                        (wait)))
                    (let ([n (fx+ (job-sent j) 1)])
                      (job-sent-set! j n)
                      (values n (job-stop? j))))])
      (spawn-task (lambda (restore) (deliver! j n v)))
      (not stopped?)))

  (define (seconds->time-utc seconds)
    (let ([ns (exact (round (* seconds 1000000000)))])
      (add-duration (current-time 'time-utc)
        (make-time 'time-duration (remainder ns 1000000000) (quotient ns 1000000000)))))

  (define stop-mark (list 'stopped))

  (define (take-input! j until)
    (with-job-mutex j
      (let wait ()
        (cond
          [(job-stop? j) stop-mark]
          [(pair? (job-inputs-front j))
           (let ([v (car (job-inputs-front j))])
             (job-inputs-front-set! j (cdr (job-inputs-front j)))
             v)]
          [(pair? (job-inputs-back j))
           (job-inputs-front-set! j (reverse (job-inputs-back j)))
           (job-inputs-back-set! j '())
           (wait)]
          [(condition-wait (job-wake j) (job-mutex j) until) (wait)]
          [(job-stop? j) stop-mark]
          [else (eof-object)]))))

  ;; A stop is a stop of the job's thread, which no handler of the body
  ;; catches and which ends the thread past the body; the job's end is
  ;; recorded as the thread unwinds. The body sees Chez's exit, reset and
  ;; abort, which end only the job. An emit or receive after a stop
  ;; escapes from wherever it is, a critical wind of a library the body
  ;; uses included, so the job may end with interrupts disabled.
  (define (run-job j p input restore)
    (define ended 'stopped)
    (dynamic-wind
      void
      (lambda () (set! ended (run-body j p input restore)))
      (lambda ()
        (let enable () (unless (fx= (chez:enable-interrupts) 0) (enable)))
        (with-job-mutex j (job-ended?-set! j #t))
        (spawn-task (lambda (restore) (finish! j ended))))))

  (define (run-body j p input restore)
    (call/cc
      (lambda (end)
        (define (end-raised c) (end (cons 'raised c)))
        (define (emit v)
          (cond
            [(not (sendable? v)) (assertion-violation 'emit "not plain data" v)]
            [(queue-result! j v) (void)]
            [else (end 'stopped)]))
        (define (receive-until until)
          (let ([v (take-input! j until)])
            (if (eq? v stop-mark) (end 'stopped) v)))
        (define receive
          (case-lambda
            [() (receive-until #f)]
            [(seconds)
             (unless (and (real? seconds) (>= seconds 0))
               (assertion-violation 'receive "not a number of seconds" seconds))
             (receive-until (and (finite? seconds) (seconds->time-utc seconds)))]))
        (parameterize ([exit-handler (lambda arguments (end #f))]
                       [reset-handler (lambda () (end #f))]
                       [abort-handler (case-lambda [() (end #f)] [(x) (end #f)])])
          ;; The outer handler takes the error raised when the inner
          ;; one returns from a warning raised with raise, which
          ;; cannot go on.
          (with-exception-handler end-raised
            (lambda ()
              (with-exception-handler
                (lambda (c)
                  (cond
                    [(warning-only? c)
                     (spawn-task (lambda (restore) (report c)))]
                    [else (end-raised c)]))
                (lambda ()
                  (restore (lambda () (p input emit receive)))
                  (end #f)))))))))

  (define (check-start who input on-result on-end)
    (unless (procedure? on-result)
      (assertion-violation who "not a procedure" on-result))
    (unless (procedure? on-end)
      (assertion-violation who "not a procedure" on-end))
    (unless (eqv? (get-thread-id) main-thread)
      (assertion-violation who "not on the main thread"))
    (check-sendable who input))

  (define (start-job who w input on-result on-end)
    (check-start who input on-result on-end)
    (let ([p (worker-procedure! w)] [j (make-job w (current-owner) on-result on-end)])
      (job-task-set! j (fork-task (lambda (restore) (run-job j p input restore))))
      j))

  (define (send-to-job! j v)
    (unless (job-record? j)
      (assertion-violation 'jobs:send! "not a job" j))
    (check-sendable 'jobs:send! v)
    (with-job-mutex j
      (unless (job-ended? j)
        (job-inputs-back-set! j (cons v (job-inputs-back j)))
        (condition-signal (job-wake j)))))

  ;; Returns whether the job was sent it.
  (define (send-to-job-in-time! j v late?)
    (when late? (job-refuses?-set! j #t))
    (and (not (job-refuses? j)) (not (with-job-mutex j (job-ended? j))) (begin (send-to-job! j v) #t)))

  (define (job-goes-on! j) (job-refuses?-set! j #f))

  (define (stop-job! j)
    (unless (job-record? j)
      (assertion-violation 'jobs:stop! "not a job" j))
    (with-job-mutex j
      (job-stop?-set! j #t)
      (condition-signal (job-wake j)))
    (let ([t (job-task j)])
      (when t (stop-task t))))

  (record-writer (record-type-descriptor worker)
    (lambda (w p wr) (fprintf p "#<worker ~a>" (worker-name w))))

  (record-writer (record-type-descriptor job)
    (lambda (j p wr) (fprintf p "#<job ~a>" (worker-name (job-worker j))))))

;; How long after it was asked for a value may still reach a job that must
;; not get it late, and a job that must not run late may still begin.
(define late-after 10)

(define-enumeration loss (not-done not-known) %losses)

;; Of a condition that a job on another computer ended with when that
;; computer never said how the job went, so its work may have been done.
(define-condition-type &unanswered &error make-unanswered unanswered?)

;; The job's message calls a file by its name there, which the user would
;; look for here.
(define (%naming-computer computer c)
  (if (message-condition? c)
      (apply condition
        (map (lambda (part)
               (if (message-condition? part)
                   (make-message-condition
                     (string-append "on " (substring computer 1 (fx- (string-length computer) 2)) ": " (condition-message part)))
                   part))
             (simple-conditions c)))
      c))

(tables:define-table computers
  "The kinds of computers a path may name beside this one: a kind, such as \"ssh\" for /ssh:NAME:, and a procedure that starts a job there. It is called on the main thread with NAME, the job, and two procedures to call on the main thread, one with each value the job emits and then one with its end, which is #f, stopped or what the job raised, or a condition of jobs:make-unanswered when the computer did not say how it went. A job that may not run late begins within ten seconds of its start or never, and ends with not done. It returns three procedures. The first sends the job a value, and is called with the value, how many seconds ago the user asked for it, or #f for one that may come at any time, and a procedure to call on the main thread with a jobs:loss when a value with an age does not reach the job within ten seconds of being asked for, or #f. After such a call it sends the job no other value of its kind until the third procedure, of nothing, is called; a value with an age and no procedure is dropped when it is late, and no more. The second, of nothing, stops the job. The job is #(IMPORTS SOURCE NAMES INPUT MAY-RUN-LATE?), plain data: SOURCE is a lambda of NAMES, INPUT, an emit and, when it takes four arguments, a receive.")

(tables:define-table computer-names
  "Maps a kind of jobs:computers to a procedure that returns the names of the computers of that kind the user may mean, which a prompt offers. It is called in a task, may wait, and connects to none of them.")

(tables:define-table computer-states
  "Maps a kind of jobs:computers to a procedure of a computer's NAME that returns what to tell the user of it while it gives no answers, such as \"box waiting\", or #f.")

(tables:define-table computer-consents
  "Maps a kind of jobs:computers to a procedure of a computer's NAME that returns #f once the user has said yes to jobs there, or else a pair of what a yes does, such as \"logs in to box\", and a procedure that asks him in the calling task and returns whether he said yes.")

(define-record-type (%job-there %make-job-there %job-there?)
  (sealed #t)
  (fields worker (mutable send) (mutable stop) (mutable go-on) (mutable ended?)))

(define (%check-worker who w)
  (unless (worker-record? w)
    (assertion-violation who "not a worker" w)))

(define (%computer-of who paths)
  (cond
    [(text:path? paths) (paths:computer paths)]
    [(and (pair? paths) (list? paths) (for-all text:path? paths))
     (let ([computer (paths:computer (car paths))])
       (unless (for-all (lambda (p) (string=? (paths:computer p) computer)) (cdr paths))
         (assertion-violation who "paths on several computers" paths))
       computer)]
    [else (assertion-violation who "not a path or a list of paths" paths)]))

(define (%names paths) (if (string? paths) (paths:path->name paths) (map paths:path->name paths)))

(define (%kind-and-name computer)
  (let ([colon (let loop ([i 1]) (if (char=? (string-ref computer i) #\:) i (loop (fx+ i 1))))])
    (values (substring computer 1 colon) (substring computer (fx+ colon 1) (fx- (string-length computer) 2)))))

(define (%answer-of table path)
  (let ([computer (paths:computer path)])
    (and (not (string=? computer "/"))
         (let-values ([(kind name) (%kind-and-name computer)])
           (let ([answer (tables:ref table kind #f)]) (and answer (answer name)))))))

(define (computer-state path) (%answer-of computer-states path))

(define (needed-consent path) (%answer-of computer-consents path))

(define (%start-there who computer w names input on-result on-end)
  (let*-values ([(kind name) (%kind-and-name computer)]
                [(start-there) (or (tables:ref computers kind #f)
                                   (assertion-violation who "no plugin reaches this computer" computer))]
                [(j) (%make-job-there w #f #f #f #f)] [(owner) (current-owner)])
    (define (as-starter procedure)
      (lambda (v) (without-cancels (lambda () (call-as-owner owner (lambda () (procedure v)))))))
    (let-values ([(send stop go-on)
                  (start-there name
                    (vector (worker-imports w) (worker-source w) names input (worker-may-run-late? w))
                    (as-starter on-result)
                    (as-starter
                      (lambda (ended)
                        (%job-there-ended?-set! j #t)
                        (on-end (cond
                                  [(or (not ended) (eq? ended 'stopped)) ended]
                                  [else (let ([c (%naming-computer computer ended)]) (report c) c)])))))])
      (%job-there-send-set! j send)
      (%job-there-stop-set! j stop)
      (%job-there-go-on-set! j go-on)
      j)))

(define (%start who w paths input on-result on-end)
  (let ([computer (%computer-of who paths)])
    (check-start who input on-result on-end)
    (if (string=? computer "/")
        (start-job who w (cons (%names paths) input) on-result on-end)
        (%start-there who computer w (%names paths) input on-result on-end))))

(define (%ignore-end ended) (void))

(define start
  (case-lambda
    [(w input on-result)
     (%check-worker 'jobs:start w)
     (when (worker-disk? w)
       (assertion-violation 'jobs:start "a worker for a disk takes a path, then its input" w))
     (start-job 'jobs:start w input on-result %ignore-end)]
    [(w a b c)
     (%check-worker 'jobs:start w)
     (if (worker-disk? w)
         (%start 'jobs:start w a b c %ignore-end)
         (start-job 'jobs:start w a b c))]
    [(w path input on-result on-end)
     (%check-worker 'jobs:start w)
     (unless (worker-disk? w)
       (assertion-violation 'jobs:start "a worker made with jobs:define-worker takes no path" w))
     (%start 'jobs:start w path input on-result on-end)]))

(define call
  (case-lambda
    [(w input)
     (%check-worker 'jobs:call w)
     (when (worker-disk? w)
       (assertion-violation 'jobs:call "a worker for a disk takes a path, then its input" w))
     (%call w (lambda (on-result on-end) (start-job 'jobs:call w input on-result on-end)))]
    [(w path input)
     (%check-worker 'jobs:call w)
     (unless (worker-disk? w)
       (assertion-violation 'jobs:call "a worker made with jobs:define-worker takes no path" w))
     (%call w (lambda (on-result on-end) (%start 'jobs:call w path input on-result on-end)))]))

;; The job's raise is reported as it ends, and raised again here, in the
;; task that waits for it.
(define (%call w start)
  (unless (current-task)
    (assertion-violation 'jobs:call "not in a task"))
  (let ([result #f] [given? #f])
    (suspend
      (lambda (resume)
        (start
          (lambda (v) (set! result v) (set! given? #t))
          (lambda (ended)
            (resume
              (lambda ()
                (cond
                  [(condition? ended) (raise ended)]
                  [given? result]
                  [else (error 'jobs:call "the job ended with no result" w)])))))))))

(define (send! j v)
  (cond
    [(%job-there? j)
     (check-sendable 'jobs:send! v)
     (unless (%job-there-ended? j) ((%job-there-send j) v #f #f))]
    [else (send-to-job! j v)]))

(define (%check-in-time who j v age)
  (unless (job? j)
    (assertion-violation who "not a job" j))
  (check-sendable who v)
  (unless (and (real? age) (>= age 0))
    (assertion-violation who "not a number of seconds" age)))

;; What was sent after a value that was lost was meant to come after it.
(define (send-in-time! j v age on-lost)
  (%check-in-time 'jobs:send-in-time! j v age)
  (unless (procedure? on-lost)
    (assertion-violation 'jobs:send-in-time! "not a procedure" on-lost))
  (let* ([owner (current-owner)] [on-lost (lambda (how) (without-cancels (lambda () (call-as-owner owner (lambda () (on-lost how))))))])
    (cond
      [(and (%job-there? j) (not (%job-there-ended? j))) ((%job-there-send j) v age on-lost)]
      [(or (%job-there? j) (not (send-to-job-in-time! j v (>= age late-after)))) (spawn-task (lambda (restore) (on-lost (loss not-done))))])))

;; For what the user did not ask for himself, whose loss nobody need hear
;; of.
(define (send-or-drop! j v age)
  (%check-in-time 'jobs:send-or-drop! j v age)
  (cond
    [(%job-there? j) (unless (%job-there-ended? j) ((%job-there-send j) v age #f))]
    [(< age late-after) (send-to-job! j v)]))

;; Once the user knows that a value of jobs:send-in-time! was lost.
(define (go-on! j)
  (unless (job? j)
    (assertion-violation 'jobs:go-on! "not a job" j))
  (if (%job-there? j)
      (unless (%job-there-ended? j) ((%job-there-go-on j)))
      (job-goes-on! j)))

(define (stop! j)
  (if (%job-there? j)
      (unless (%job-there-ended? j) ((%job-there-stop j)))
      (stop-job! j)))

(define (freeze v) (freeze-vector v))

(define (job? v) (or (%job-there? v) (job-record? v)))

(define (worker? v) (worker-record? v))

(record-writer (record-type-descriptor %job-there)
  (lambda (j p wr) (fprintf p "#<job ~a>" (worker-name (%job-there-worker j)))))
