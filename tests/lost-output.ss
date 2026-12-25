#!kernel
(import (kernel) (test) (test-runner) (start-test) (only (plugins process) shell-quote))

(define (file home name) (string-append home "/" name))

(define (read-text path)
  (let ([text (if (file-exists? path) (call-with-input-file path get-string-all) "")])
    (if (eof-object? text) "" text)))

(define (home name . forms)
  (let ([home (string-append (getenv "HOME") "/" name)])
    (test-runner:make-home! home)
    (call-with-output-file (file home ".config/example/init.ss")
      (lambda (p) (for-each (lambda (form) (write form p) (newline p)) (cons '(import (kernel)) forms)))
      'replace)
    home))

;; The reader closes the pipe before Example starts, so no write is taken.
(define (to-closed-pipe command)
  (string-append "{ while [ ! -e closed ]; do sleep 0.1; done; " command "; echo $? > status; } | { exec <&-; : > closed; }"))

(define (redirected redirection)
  (lambda (command) (string-append command " " redirection "; echo $? > status")))

;; A process that never ends is one of the script's descendants, so the
;; script's own limit ends it.
(define (start-with home script arguments)
  (start-test:start "/bin/sh" home
    (list "-c"
      (test-runner:time-limited-script
        (string-append "sh -c "
          (shell-quote (string-append "cd " (shell-quote home) "; "
                         (script (apply string-append (shell-quote (start-test:example))
                                   (map (lambda (a) (string-append " " (shell-quote a))) arguments))))))
        20 (file home "timed-out")))
    '()))

(define (finish home run)
  (let-values ([(shell-status output errors) (start-test:wait run)])
    (check (not (file-exists? (file home "timed-out"))))
    (list (guard (c [(i/o-error? c) #f]) (call-with-input-file (file home "status") read)) errors)))

(define (run-with home script arguments) (finish home (start-with home script arguments)))

(define (one-failure? errors)
  (let ([lines (length (filter (lambda (c) (char=? c #\newline)) (string->list errors)))])
    (and (= lines 1) (start-with? "! " errors) (contains? "failed on" errors))))

(define (start-with? prefix s)
  (and (<= (string-length prefix) (string-length s)) (string=? prefix (substring s 0 (string-length prefix)))))

(define (contains? part s)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length s))
         (or (string=? part (substring s i (+ i (string-length part)))) (loop (+ i 1))))))

(define unwritable
  (append
    (list (cons "a closed pipe" to-closed-pipe) (cons "a closed standard output" (redirected ">&-")))
    (if (file-exists? "/dev/full") (list (cons "a full disk" (redirected "> /dev/full"))) '())))

(unless (file-exists? "/dev/full") (test-runner:skip-test "a full disk" "the system has no /dev/full"))

(for-each
  (lambda (kind)
    (define name (list->string (map (lambda (c) (if (char=? c #\space) #\- c)) (string->list (car kind)))))

    (test (string-append "with " (car kind) ", output left for the exit to write ends Example with status 1 and one report")
      (let ([result (run-with (home name '(display "text") '(exit)) (cdr kind) '())])
        (check-equal? 1 (car result))
        (check (one-failure? (cadr result)))))

    (test (string-append "with " (car kind) ", a command's printing ends it with status 1 and one report")
      (let* ([home (home (string-append name "-help"))]
             [result (run-with home (cdr kind) '("--help"))])
        (check-equal? 1 (car result))
        (check (one-failure? (cadr result)))))

    (test (string-append "with " (car kind) ", an exit keeps the status it was given")
      (check-equal? 3 (car (run-with (home (string-append name "-status") '(display "text") '(exit 3)) (cdr kind) '()))))

    (test (string-append "with " (car kind) ", a report of something else is written, after the failure's")
      (let ([errors (cadr (run-with (home (string-append name "-report") '(display "text") '(car 5) '(exit)) (cdr kind) '()))])
        (check (contains? "failed on" errors))
        (check (contains? "5 is not a pair" errors)))))
  unwritable)

(test "with standard error closed, Example ends with the status it was given, and standard output is whole"
  (let ([home (home "no-error" '(car 5) '(display "text") '(exit))])
    (check-equal? '(0 "") (run-with home (redirected "2>&- > output") '()))
    (check-equal? "text\n" (read-text (file home "output")))))

(test "with both closed, Example ends at once and quietly, with status 1"
  (check-equal? '(1 "") (run-with (home "neither" '(display "text") '(car 5) '(exit)) (redirected ">&- 2>&-") '())))

(test "a restart with a closed pipe starts again"
  (let ([home (home "restarting"
                '(define marker (string-append (getenv "HOME") "/restarted"))
                '(display "text")
                '(if (file-exists? marker) (exit 4) (begin (call-with-output-file marker (lambda (p) (void))) (restart))))])
    (check-equal? 4 (car (run-with home to-closed-pipe '())))))

(test "a process whose reader has gone goes on reporting from tasks and threads, and SIGTERM ends it"
  (let* ([home (home "running"
                 '(define (note! name value)
                    (call-with-output-file (string-append (getenv "HOME") "/" name) (lambda (p) (write value p)) 'replace))
                 '(define (fail restore) (display "text") (car 5))
                 '(for-each (lambda (i) (join-task (spawn-task fail)) (join-task (fork-task fail))) (iota 20))
                 '(note! "reported" (get-process-id)))]
         [run (start-with home to-closed-pipe '())])
    (test-runner:wait-until (lambda () (> (string-length (read-text (file home "reported"))) 0)))
    (system (format "kill -TERM ~a" (read-text (file home "reported"))))
    (let ([result (finish home run)])
      (check-equal? 1 (car result))
      (check (contains? "5 is not a pair" (cadr result))))))
