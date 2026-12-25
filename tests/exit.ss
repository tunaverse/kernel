#!kernel
(import (kernel) (test) (test-runner) (start-test))

(define (read-lines file)
  (if (file-exists? file)
      (call-with-input-file file
        (lambda (p) (let loop () (let ([line (get-line p)]) (if (eof-object? line) '() (cons line (loop)))))))
      '()))

;; Each configuration in exit/ exits its own process. It notes its exit actions and
;; reports in the home's events file, so what the exit did is that file
;; and the program's status, and anything else Example reports fails the test
;; through standard error.
(define (exit-run name)
  (let ([home (string-append (getenv "HOME") "/" name)])
    (test-runner:make-home! home (string-append "exit/" name ".ss"))
    (let-values ([(status output errors) (start-test:run home '())])
      (check-equal? "" errors)
      (values status (read-lines (string-append home "/events"))))))

(define actions '("configuration exiting" "user exiting" "keeper exiting"))

(test "exit runs every exit action, the highest-ranked owner's first: the configuration's, then each module's before its imports'"
  (let-values ([(status events) (exit-run "end")])
    (check-equal? 0 status)
    (check-equal? actions events)))

(test "exit in a task leaves the task before any exit action runs, so its winders can still use a module"
  (let-values ([(status events) (exit-run "winder")])
    (check-equal? 0 status)
    (check-equal? (cons "leaving the task" actions) events)))

(test "an after-thunk that pauses while exit leaves its task runs to its end before any exit action runs"
  (let-values ([(status events) (exit-run "winder-pause")])
    (check-equal? 0 status)
    (check-equal? (cons "leaving the task" actions) events)))

(test "an after-thunk's raise while exit leaves its task is reported, and Example still exits"
  (let-values ([(status events) (exit-run "raise")])
    (check-equal? 0 status)
    (check-equal? (cons "reported car" actions) events)))

(test "that raise is taken where it happens, so the task's handler never sees it and the other after-thunks run"
  (let-values ([(status events) (exit-run "guard")])
    (check-equal? 0 status)
    (check-equal? (append '("reported car" "leaving the task") actions) events)))

(test "in a procedure the configuration calls, that raise is reported once and Example exits"
  (let-values ([(status events) (exit-run "procedure")])
    (check-equal? 0 status)
    (check-equal? (cons "reported car" actions) events)))

(test "an exit called while another leaves its task keeps the first exit's status"
  (let-values ([(status events) (exit-run "status")])
    (check-equal? 0 status)
    (check-equal? actions events)))

(test "at exit a paused task is left before any exit action runs, and its handlers do not run"
  (let-values ([(status events) (exit-run "paused")])
    (check-equal? 0 status)
    (check-equal? (cons "leaving the task" actions) events)))

(test "a paused task whose after-thunk exits only ends, and the exit under way keeps its status"
  (let-values ([(status events) (exit-run "paused-exit")])
    (check-equal? 0 status)
    (check-equal? (cons "leaving the task" actions) events)))

(test "a quit asked for while exit leaves its task does not cut an exit action short"
  (let-values ([(status events) (exit-run "quit")])
    (check-equal? 0 status)
    (check-equal? (cons "busy exit action ended" actions) events)))

(test "on another thread's task, exit asks the main thread to exit, and exit actions run in tasks"
  (let-values ([(status events) (exit-run "thread")])
    (check-equal? 0 status)
    (check-equal? '("configuration exiting" "exiting in a task" "user exiting" "keeper exiting") events)))

(test "on a thread Chez forked, exit asks the main thread to exit and returns"
  (let-values ([(status events) (exit-run "chez-thread")])
    (check-equal? 0 status)
    (check-equal? (cons "exit returned" actions) events)))

(test "a raise from an after-thunk of Chez's own dynamic-wind can be handled, and Example exits once the task ends"
  (let-values ([(status events) (exit-run "chez-winder")])
    (check-equal? 0 status)
    (check-equal? (append '("handler ran" "the task goes on" "after a pause") actions) events)))

(test "a cancel that cuts an after-thunk while exit leaves its task is not reported, and exit still asks about it"
  (let-values ([(status events) (exit-run "cancel-winder")])
    (check-equal? 0 status)
    (check-equal? (cons "asked about a cancel" actions) events)))

(test "exit ends the batch it is called in before anything stops or an exit action runs, so batch-ended sees the batch's changes"
  (let-values ([(status events) (exit-run "batch")])
    (check-equal? 0 status)
    (check-equal? (cons "batch ended: changed in the exiting batch" actions) events)))

(test "exit goes on when a cancel ends its batch-ended task"
  (let-values ([(status events) (exit-run "batch-cancelled")])
    (check-equal? 0 status)
    (check-equal? (cons "batch-ended cancels itself" actions) events)))

(test "restart runs the exit actions, then starts the same program with the same arguments and none of the old one's open files"
  (let ([home (string-append (getenv "HOME") "/restart")])
    (test-runner:make-home! home "exit/restart.ss")
    (let-values ([(status output errors) (start-test:run home '("--plain"))])
      (check-equal? "" errors)
      (check-equal? 3 status)
      (check-equal? '("started with (\"--plain\")" "held file open" "exit action"
                      "started again with (\"--plain\")" "held file closed" "exit action")
                    (read-lines (string-append home "/events"))))))

;; The configuration notes the first event once exit is held up; one
;; SIGINT must then free it.
(define (interrupted-run name held)
  (let ([home (string-append (getenv "HOME") "/" name)])
    (test-runner:make-home! home (string-append "exit/" name ".ss"))
    (let ([r (start-test:start (start-test:example) home '() '())])
      (test-runner:wait-until (lambda () (member held (read-lines (string-append home "/events")))))
      (start-test:signal! r 'int)
      (let-values ([(status output errors) (start-test:wait r)])
        (check-equal? "" errors)
        (values status (read-lines (string-append home "/events")))))))

(test "a Ctrl-C stops a batch-ended that holds the exit up in a pause, and Example exits"
  (let-values ([(status events) (interrupted-run "batch-stuck" "batch-ended waits")])
    (check-equal? 0 status)
    (check-equal? (cons "batch-ended waits" actions) events)))

(test "a Ctrl-C stops a batch-ended that holds the exit up on the main thread, and Example exits"
  (let-values ([(status events) (interrupted-run "batch-spin" "batch-ended spins")])
    (check-equal? 0 status)
    (check-equal? (cons "batch-ended spins" actions) events)))

(test "a Ctrl-C stops again a stopped task whose after-thunk holds the exit up, and Example exits"
  (let-values ([(status events) (interrupted-run "winder-stuck" "after-thunk waits")])
    (check-equal? 0 status)
    (check-equal? (cons "after-thunk waits" actions) events)))

(test "a Ctrl-C stops again a thread's task that exit stopped and whose after-thunk holds the exit up, and Example exits"
  (let-values ([(status events) (interrupted-run "thread-winder-stuck" "thread's after-thunk waits")])
    (check-equal? 0 status)
    (check-equal? (append actions '("thread's after-thunk waits")) events)))

(test "a thread that waits in C, where no stop reaches it, holds exit up for 5 s at most"
  (let*-values ([(started) (current-time 'time-monotonic)] [(status events) (exit-run "thread-in-c")]
                [(took) (time-second (time-difference (current-time 'time-monotonic) started))])
    (check-equal? 0 status)
    (check-equal? actions events)
    (check (<= 5 took 30))))
