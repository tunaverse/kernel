#!kernel
(import (kernel) (test) (test-runner))

(define (home name) (string-append (getenv "HOME") "/" name))

(define (contains? s part)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i n) (string-length s))
           (or (string=? part (substring s i (+ i n))) (loop (+ i 1)))))))

(test "a file that runs to its last form exits 0 and writes nothing to standard error"
  (let-values ([(status errors) (test-runner:run-file "runner/passes.ss" (home "passes"))])
    (check-equal? 0 status)
    (check-equal? "" errors)))

(test "a failing check is written to standard error, naming the file and line, and the file goes on"
  (let-values ([(status errors) (test-runner:run-file "runner/fails-a-check.ss" (home "check"))])
    (check-equal? 0 status)
    (check (contains? errors "runner/fails-a-check.ss:5:3: FAIL in one is two"))))

(test "a raise outside a test is reported and ends the file with status 1"
  (let-values ([(status errors) (test-runner:run-file "runner/raises.ss" (home "raises"))])
    (check-equal? 1 status)
    (check (contains? errors "car"))))

(test "a file that cannot be read is reported and ends with status 1 before any form runs"
  (let-values ([(status errors) (test-runner:run-file "runner/unreadable.ss" (home "unreadable"))])
    (check-equal? 1 status)
    (check (contains? errors "unexpected close parenthesis"))))

(test "an exit before the last form is reported with the form it came at"
  (let-values ([(status errors) (test-runner:run-file "runner/exits.ss" (home "exits"))])
    (check (contains? errors "runner/exits.ss ended by exit at form 2"))))

(test "an exit made elsewhere while the file waits is reported"
  (let-values ([(status errors) (test-runner:run-file "runner/exits-while-paused.ss" (home "paused"))])
    (check (contains? errors "runner/exits-while-paused.ss ended by exit at form 3"))))

(test "files run on one home see what the earlier ones left"
  (for-each
    (lambda (file)
      (let-values ([(status errors) (test-runner:run-file file (home "shared"))])
        (check-equal? 0 status)
        (check-equal? "" errors)))
    '("runner/writes.ss" "runner/reads.ss")))

;; The kernel reports a task's raise and its cancel when the task ends.
(test "join gives a task's values, raises its raise again, and raises a cancel with its reason"
  (check-equal? '(1 2) (call-with-values (lambda () (test-runner:join (spawn-task (lambda (restore) (values 1 2))))) list))
  (check-equal? 1
    (length
      (test-runner:reports-during
        (lambda ()
          (check-raises error? (test-runner:join (spawn-task (lambda (restore) (error 'here "raised")))))))))
  (let ([t (spawn-task (lambda (restore) 'never-runs))])
    (cancel-task t 'mine)
    (check-equal? 'mine (guard (c [(cancelled? c) (cancelled-reason c)]) (test-runner:join t)))))

(define (message-of c) (condition-message c))

(test "reports-during gives the reports made while its thunk runs, in order, a warning's too, after which the thunk goes on, and with a count waits for that many"
  (check-equal? '("one" "two")
    (map message-of (test-runner:reports-during (lambda () (report (make-message-condition "one")) (report (make-message-condition "two"))))))
  (check-equal? '("later")
    (map message-of
      (test-runner:reports-during
        (lambda () (fork-task (lambda (restore) (report (make-message-condition "later")))))
        1)))
  (check-equal? '() (test-runner:reports-during void))
  (let ([went-on? #f])
    (check-equal? '("careful")
      (map message-of (test-runner:reports-during (lambda () (warning 'here "careful") (set! went-on? #t)))))
    (check went-on?)))

(test "reports-during's advice is its caller's, outside the advice on report made before, and goes when the thunk raises"
  (let ([outermost #f] [seen-inside '()])
    (define (inside next c) (set! seen-inside (cons c seen-inside)) (next c))
    (advice-add! report inside)
    (test-runner:reports-during
      (lambda ()
        (set! outermost (car (definition-changes report)))
        (report (make-message-condition "caught"))))
    (advice-remove! report inside)
    (check-equal? (list (current-owner) 'advice) (list-head outermost 2))
    (check-equal? '() seen-inside))
  (check-equal? '("after")
    (map message-of
      (test-runner:reports-during
        (lambda ()
          (check-raises error? (test-runner:reports-during (lambda () (error 'here "raised"))))
          (report (make-message-condition "after")))))))

(test "reports-during's advice goes when the thunk raises a warning that is also an error"
  (check-equal? '("after")
    (map message-of
      (test-runner:reports-during
        (lambda ()
          (check-raises error? (test-runner:reports-during (lambda () (raise (condition (make-warning) (make-error))))))
          (report (make-message-condition "after")))))))

(test "reports-during checks its arguments"
  (check-raises assertion-violation? (test-runner:reports-during 'thunk))
  (check-raises assertion-violation? (test-runner:reports-during void -1)))

(test "raised-with is a predicate on conditions with that who and message, whatever their irritants"
  (check-raises (test-runner:raised-with 'here "refused") (error 'here "refused"))
  (check-raises (test-runner:raised-with 'here "refused") (assertion-violation 'here "refused" 1 2))
  (check (not ((test-runner:raised-with 'here "refused") (make-message-condition "refused"))))
  (check (not ((test-runner:raised-with 'here "refused") (condition (make-who-condition 'there) (make-message-condition "refused")))))
  (check (not ((test-runner:raised-with 'here "refused") 'refused)))
  (check-raises assertion-violation? (test-runner:raised-with "here" "refused"))
  (check-raises assertion-violation? (test-runner:raised-with 'here 'refused)))

(test "shown-reports-during gives each report as the echo area shows it: its who, its message, then its irritants"
  (check-equal? '((here "refused") (there "refused" 1 2) (#f "no who"))
    (test-runner:shown-reports-during
      (lambda ()
        (report (guard (c [#t c]) (error 'here "refused")))
        (report (guard (c [#t c]) (assertion-violation 'there "refused" 1 2)))
        (report (make-message-condition "no who"))))))

(test "wait-for-batch returns once the tasks queued before it have run"
  (let ([ran #f])
    (spawn-task (lambda (restore) (set! ran #t)))
    (test-runner:wait-for-batch)
    (check ran)))

(test "wait-until returns once another thread makes its condition hold"
  (let ([set (box #f)])
    (fork-task (lambda (restore) (set-box! set #t)))
    (test-runner:wait-until (lambda () (unbox set)))
    (check (unbox set))))

(test "wait-until with a description returns once its condition holds, without asking for the description"
  (let ([set (box #f)])
    (fork-task (lambda (restore) (set-box! set #t)))
    (test-runner:wait-until (lambda () (unbox set)) (lambda () (assertion-violation 'describe "asked")))
    (check (unbox set))))

(test "wait-for-value returns once the thunk gives a value equal to the one expected"
  (let ([value (box '())])
    (fork-task (lambda (restore) (set-box! value (list 1 2))))
    (test-runner:wait-for-value (list 1 2) (lambda () (unbox value)))
    (check-equal? '(1 2) (unbox value))))

(test "wait-until and wait-for-value check their arguments"
  (check-raises assertion-violation? (test-runner:wait-until 'done))
  (check-raises assertion-violation? (test-runner:wait-until (lambda () #t) 'describe))
  (check-raises assertion-violation? (test-runner:wait-for-value 1 'thunk)))

(test "collect-garbage collects every generation while another thread runs, where collect refuses"
  (let* ([started (box #f)] [running (box #t)]
         [spinner (fork-task (lambda (restore) (set-box! started #t) (let loop () (when (unbox running) (loop)))))]
         [held (weak-cons (string #\x) '())])
    (test-runner:wait-until (lambda () (unbox started)))
    (check-raises (test-runner:raised-with 'collect "cannot collect when multiple threads are active")
                  (collect (collect-maximum-generation)))
    (test-runner:collect-garbage)
    (set-box! running #f)
    (test-runner:join spinner)
    (check (bwp-object? (car held)))))

(test "a running-task canceller cancels, from another thread, the task the main thread is running, unless it is the task spared, and returns the task it cancelled"
  (let ([cancel! (test-runner:running-task-canceller)] [me (current-task)] [spared-cancels 0] [stopped #f] [cancelled #f]
        [canceller #f])
    (fork-task
      (lambda (restore)
        (let ([until (+ (real-time) 200)])
          (let loop ()
            (when (< (real-time) until)
              (when (cancel! me) (set! spared-cancels (+ spared-cancels 1)))
              (loop))))
        (set! stopped #t)))
    (let spin () (unless stopped (spin)))
    (check-equal? 0 spared-cancels)
    (check-equal? 'cancelled
      (guard (c [(cancelled? c) 'cancelled])
        (set! canceller (fork-task (lambda (restore) (let loop () (set! cancelled (cancel!)) (unless cancelled (loop))))))
        (let spin () (spin))))
    (join-task canceller)
    (check-equal? me cancelled)))

;; A raise on another thread is reported by a task it queues on the main
;; thread, which may run after the join returns.
(test "a running-task canceller is made on the main thread"
  (check-equal? 1
    (length
      (test-runner:reports-during
        (lambda ()
          (check-raises assertion-violation?
            (test-runner:join (fork-task (lambda (restore) (test-runner:running-task-canceller))))))
        1))))

(test "run-paths is #t only when every file it names passes"
  (check-equal? #t (test-runner:run-paths '("runner/tests/passes.ss")))
  (check-equal? #f (test-runner:run-paths '("runner")))
  (check-equal? #f (test-runner:run-paths '("runner/tests/passes.ss" "runner/tests/fails.ss")))
  (check-equal? #f (test-runner:run-paths '("runner/tests/reports.ss"))))

(test "run-paths makes its homes in a TMPDIR that ends with a slash, as macOS's does, with no doubled slash"
  (let ([tmpdir (getenv "TMPDIR")] [slashed (home "slashed-tmp/")])
    (mkdir (home "slashed-tmp"))
    (putenv "TMPDIR" slashed)
    (let ([passed? (test-runner:run-paths '("runner/slashed/tests/home.ss"))])
      (putenv "TMPDIR" tmpdir)
      (check-equal? #t passed?))))

(test "run-paths runs test files at once, so two that each wait for the other both pass"
  (mkdir (home "together"))
  (putenv "TOGETHER" (home "together"))
  (check-equal? #t (test-runner:run-paths '("runner/together"))))

(test "run-paths fails a path that is missing or is not a .ss file directly in a tests folder"
  (check-equal? #f (test-runner:run-paths '("runner/tests/missing.ss")))
  (check-equal? #f (test-runner:run-paths '("runner/passes.ss"))))

(test "a test of a checkout of Example in a folder named example finds the modules in the checkout's tests/lib"
  (let ([tree (home "checkout/example")])
    (for-each
      (lambda (entry)
        (system (format "mkdir -p '~a'" (path-parent (string-append tree "/" (car entry)))))
        (call-with-output-file (string-append tree "/" (car entry)) (lambda (p) (put-string p (cdr entry)))))
      '(("src/kernel.sls" . "")
        ("plugins/.keep" . "")
        ("tests/lib/probe.sls" . "#!kernel\n(plugin probe)\n(define (answer) 42)\n")
        ("tests/probe.ss" . "(import (kernel) (probe))\n(unless (= 42 (probe:answer)) (exit 2))\n")))
    (let-values ([(status errors) (test-runner:run-file (string-append tree "/tests/probe.ss") (home "probe"))])
      (check-equal? "" errors)
      (check-equal? 0 status))))

(test "run-file and evaluate-file refuse a file outside a tests folder"
  (let ([loose (string-append (getenv "HOME") "/loose.ss")])
    (call-with-output-file loose (lambda (p) (put-string p "(display 1)\n")))
    (check-raises assertion-violation? (test-runner:run-file loose (home "loose")))))

(define (limited command seconds)
  (let ([marker (home "timed-out")])
    (delete-file marker #f)
    (let ([status (system (string-append "exec 2>/dev/null\n" (test-runner:time-limited-script command seconds marker)))])
      (values status (file-exists? marker)))))

(define (running? pattern)
  (= 0 (system (format "ps -A -o args= | grep -q '^~a$'" pattern))))

(test "a command past its time limit is ended with everything it started, and the marker says so"
  (let-values ([(status timed-out?) (limited "sh -c 'sleep 3417 & wait'" 1)])
    (check timed-out?)
    (check (not (= 0 status)))
    (check (not (running? "sleep 3417")))))

(test "a command that ends in time keeps its status, and the script ends with it, not at the limit"
  (let* ([start (real-time)]
         [status (call-with-values (lambda () (limited "sh -c 'exit 3'" 4321)) (lambda (status timed-out?) (check (not timed-out?)) status))])
    (check-equal? 3 status)
    (check (< (- (real-time) start) 5000))))

(define (runner-tests file) (string-append (test-runner:plugins-folder) "/test-runner/tests/runner/tests/" file))

;; example --test in a home of its own, so its output is the run's alone.
(define (test-run name files)
  (let* ([h (home name)] [output (string-append h "/output")])
    (test-runner:make-home! h)
    (let* ([environment (test-runner:home-environment h)]
           [status (system (format "cd '~a' && env~{ -u ~a~}~{ '~a'~} '~a' --test~{ '~a'~} > '~a' 2>&1" h
                             (map car (filter (lambda (entry) (not (cdr entry))) environment))
                             (map (lambda (entry) (format "~a=~a" (car entry) (cdr entry))) (filter cdr environment))
                             (car (command-line)) files output))])
      (values status (call-with-input-file output get-string-all)))))

(define (last-lines text n)
  (let ([lines (let loop ([p (open-string-input-port text)])
                 (let ([line (get-line p)]) (if (eof-object? line) '() (cons line (loop p)))))])
    (list-tail lines (max 0 (- (length lines) n)))))

(test "a run ends with the counts and time, then each failed file again with why"
  (let-values ([(status output) (test-run "summary" (list (runner-tests "passes.ss") (runner-tests "fails.ss")))])
    (check-equal? 1 (fxmin status 1))
    (let ([tail (last-lines output 2)])
      (check (contains? (car tail) "2 files, 1 passed, 1 failed, "))
      (check-equal? (format "FAIL ~a: wrote to standard error" (runner-tests "fails.ss")) (cadr tail)))))

(test "a skipped test, and a file skipped whole, pass and are counted and named apart in the summary"
  (let-values ([(status output) (test-run "skipping" (list (string-append (test-runner:plugins-folder) "/test-runner/tests/runner/skipping")))])
    (check-equal? 0 status)
    (let ([tail (last-lines output 3)]
          [folder (string-append (test-runner:plugins-folder) "/test-runner/tests/runner/skipping/tests/")])
      (check (contains? (car tail) "2 files, 1 passed, 0 failed, 2 skipped, "))
      (check-equal? (list (format "SKIP ~askips-whole.ss: no-such-program not installed" folder)
                          (format "SKIP ~askips.ss: a test this machine cannot run: it lacks what the test needs" folder))
        (list-sort string<? (cdr tail))))))
