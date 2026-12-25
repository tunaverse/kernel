#!kernel
(import (kernel) (test) (test-runner) (start-test) (plugins process) (kernel program))

(define (home name)
  (let ([folder (string-append (getenv "HOME") "/" name)])
    (test-runner:make-home! folder)
    folder))

;; A home's configuration keeps the test run's sources, after the text,
;; so the plugins it imports are found.
(define (write-file! path text)
  (let ([sources (if (file-exists? path)
                     (filter (lambda (form) (and (pair? form) (eq? (car form) 'source)))
                             (call-with-input-file path (lambda (p) (let loop () (let ([x (read p)]) (if (eof-object? x) '() (cons x (loop))))))))
                     '())])
    (call-with-output-file path
      (lambda (p) (put-string p text) (for-each (lambda (form) (newline p) (write form p)) sources))
      'replace)))

(define (read-datum path) (and (file-exists? path) (call-with-input-file path read)))

(define (pause-seconds seconds)
  (suspend
    (lambda (resume)
      (fork-task (lambda (restore) (sleep (make-time 'time-duration (exact (round (* (mod seconds 1) 1e9))) (exact (floor seconds)))) (resume void))))))

(test "--version prints the version and exits"
  (let-values ([(status output errors) (start-test:run (home "version") '("--version"))])
    (check-equal? 0 status)
    (check-equal? (format "example ~a\n" program-version) output)))

(test "without HOME, example says so and exits with status 1"
  (let-values ([(status output errors) (start-test:run (home "no-home") '() '(("HOME" . #f)))])
    (check-equal? 1 status)
    (check-equal? "example: HOME is not set\n" errors)))

(test "Example's own options are read only at the start of the command line; the rest reach the configuration"
  (let ([folder (home "arguments")])
    (write-file! (string-append folder "/.config/example/init.ss")
      "(call-with-output-file (string-append (getenv \"HOME\") \"/seen\")\n  (lambda (p) (write (list (command-line-arguments) (cdr (command-line)) (string? (car (command-line)))) p))\n  'replace)\n(exit)\n")
    (for-each
      (lambda (arguments)
        (let-values ([(status output errors) (start-test:run folder arguments)])
          (check-equal? 0 status)
          (check-equal? "" errors)
          (check-equal? (list arguments arguments #t) (read-datum (string-append folder "/seen")))))
      '(("notes.org" "+12") ("--version" "x") ("--script") ("x" "--script" "y")))))

(test "--script runs a Chez script as scheme --script does, reading no configuration, and exits with its status"
  (let ([folder (home "script")])
    (write-file! (string-append folder "/.config/example/init.ss") "(exit 9)\n")
    (write-file! (string-append folder "/script.ss")
      (string-append
        "(call-with-output-file \"seen\" (lambda (p) (write (list (command-line) (command-line-arguments)) p)) 'replace)\n"
        "(when (equal? (command-line-arguments) '(\"exit\")) (exit 3))\n"
        "(when (equal? (command-line-arguments) '(\"raise\")) (car '()))\n"))
    (let-values ([(status output errors) (start-test:run folder '("--script" "script.ss" "a" "b c"))])
      (check-equal? 0 status)
      (check-equal? '(("script.ss" "a" "b c") ("a" "b c")) (read-datum (string-append folder "/seen"))))
    (let-values ([(status output errors) (start-test:run folder '("--script" "script.ss" "exit"))])
      (check-equal? 3 status))
    (let-values ([(status output errors) (start-test:run folder '("--script" "script.ss" "raise"))])
      (check-equal? 255 status))))

(test "Example's own plugins are those beside the program, however it is started"
  (let* ([folder (home "copied")] [bin (string-append folder "/bin")] [installed (path-parent (start-test:example))])
    (define (shell program . arguments)
      (let-values ([(status output) (run-program program arguments)])
        (check-equal? 0 status)))
    (shell "mkdir" "-p" bin)
    (shell "cp" (start-test:example) (string-append bin "/example"))
    (shell "cp" "-R" (string-append installed "/plugins") bin)
    (shell "ln" "-s" (string-append installed "/libraries") (string-append bin "/libraries"))
    (shell "mkdir" "-p" (string-append bin "/plugins/own/src"))
    (write-file! (string-append bin "/plugins/own/src/own.sls") "#!kernel\n(plugin own)\n(define (where) \"beside the program\")\n")
    (shell "ln" "-s" (string-append bin "/example") (string-append folder "/linked-example"))
    (write-file! (string-append folder "/.config/example/init.ss")
      "(import (own))\n(call-with-output-file (string-append (getenv \"HOME\") \"/seen\") (lambda (p) (write (own:where) p)) 'replace)\n(exit)\n")
    (for-each
      (lambda (program)
        (let-values ([(status output errors) (start-test:run program folder '() '())])
          (check-equal? 0 status)
          (check-equal? "" errors)
          (check-equal? "beside the program" (read-datum (string-append folder "/seen")))))
      (list (string-append bin "/example") (string-append folder "/linked-example")))))

(test "start is the install's plugins/start, as every shipped plugin is found in plugins/"
  (let ([folder (home "shipped-start")])
    (write-file! (string-append folder "/.config/example/init.ss")
      "(import (kernel))\n(call-with-output-file (string-append (getenv \"HOME\") \"/seen\") (lambda (p) (write (list (module-file '(start)) (module-file '(plugins))) p)) 'replace)\n(exit)\n")
    (let-values ([(status output errors) (start-test:run folder '())])
      (check-equal? 0 status)
      (check-equal? "" errors)
      (let ([installed (path-parent (start-test:example))])
        (check-equal? (list (string-append installed "/plugins/start/src/start.sls")
                            (string-append installed "/plugins/plugins/src/plugins.sls"))
          (read-datum (string-append folder "/seen")))))))

(test "--start=FOLDER loads start from FOLDER, the install gives what FOLDER does not hold, and the next run without it loads the install's start"
  (let* ([folder (home "own-start")] [own (string-append folder "/own")])
    (mkdir own)
    (write-file! (string-append own "/start.sls")
      (string-append
        "#!kernel\n(plugin start)\n(import (plugins))\n"
        "(call-with-output-file (string-append (getenv \"HOME\") \"/seen\")\n"
        "  (lambda (p) (write (list 'own (command-line-arguments) (module-file '(plugins))) p)) 'replace)\n"
        "(spawn-task (lambda (restore) (exit 0)))\n"))
    (write-file! (string-append folder "/.config/example/init.ss")
      "(call-with-output-file (string-append (getenv \"HOME\") \"/seen\") (lambda (p) (write 'configuration p)) 'replace)\n(exit)\n")
    (let-values ([(status output errors) (start-test:run folder (list (string-append "--start=" own) "notes.org"))])
      (check-equal? 0 status)
      (check-equal? "" errors)
      (check-equal? (list 'own '("notes.org") (string-append (path-parent (start-test:example)) "/plugins/plugins/src/plugins.sls"))
        (read-datum (string-append folder "/seen"))))
    (let-values ([(status output errors) (start-test:run folder '())])
      (check-equal? 0 status)
      (check-equal? "" errors)
      (check-equal? 'configuration (read-datum (string-append folder "/seen"))))))

(test "a start that never calls plugins/starting:run! ends the program, saying so, rather than waiting for ever"
  (let* ([folder (home "idle-start")] [own (string-append folder "/own")])
    (mkdir own)
    (write-file! (string-append own "/start.sls") "#!example\n(plugin start)\n(import (plugins starting))\n")
    (let-values ([(status output errors) (start-test:run folder (list (string-append "--start=" own)))])
      (check-equal? 1 status)
      (check-equal? "! start: left nothing to run, so Example would wait for ever; it must call plugins/starting:run!\n" errors))))

(test "Example's own names are never looked for in the working folder"
  (let ([folder (home "working")])
    (mkdir (string-append folder "/example"))
    (write-file! (string-append folder "/example/extra.sls")
      "(library (kernel extra) (export where) (import (chezscheme)) (define where \"work\"))\n")
    (write-file! (string-append folder "/.config/example/init.ss")
      (string-append
        "(call-with-output-file (string-append (getenv \"HOME\") \"/seen\")\n"
        "  (lambda (p) (write (guard (c [#t 'refused]) (eval '(import (kernel extra)) (interaction-environment)) 'found) p))\n"
        "  'replace)\n(exit)\n"))
    (let-values ([(status output errors) (start-test:run folder '())])
      (check-equal? 0 status)
      (check-equal? 'refused (read-datum (string-append folder "/seen")))
      (check (not (file-exists? (string-append folder "/example/extra.so")))))))

(test "exit's status is the process's, whichever thread calls it, while exit actions run"
  (for-each
    (lambda (name form)
      (let ([folder (home name)])
        (write-file! (string-append folder "/.config/example/init.ss")
          (string-append
            "(import (kernel))\n(import (rename (only (chezscheme) sleep) (sleep chez:sleep)))\n"
            "(on-exit (lambda () (chez:sleep (make-time 'time-duration 100000000 0))))\n" form))
        (let-values ([(status output errors) (start-test:run folder '())])
          (check-equal? 4 status))))
    '("slow-main" "slow-thread") '("(exit 4)\n" "(join-task (fork-task (lambda (restore) (exit 4))))\n")))

(test "Example reads no standard input: with no configuration it runs until a signal ends it, SIGTERM as exit does"
  (let* ([folder (home "empty")] [r (start-test:start (start-test:example) folder '() '())])
    (start-test:send! r "(exit 6)\n")
    (pause-seconds 0.5)
    (check (not (start-test:ended? r)))
    (start-test:signal! r 'term)
    (let-values ([(status output errors) (start-test:wait r)])
      (check-equal? 0 status)
      (check-equal? "" output)
      (check-equal? "" errors))))

(test "Example reads no standard input: a configuration without the console ends with its own exit"
  (let ([folder (home "batch")])
    (write-file! (string-append folder "/.config/example/init.ss") "(exit 7)\n")
    (let ([r (start-test:start (start-test:example) folder '() '())])
      (start-test:send! r "(exit 6)\n")
      (start-test:close-input! r)
      (let-values ([(status output errors) (start-test:wait r)])
        (check-equal? 7 status)))))

;; The main thread of an idle Example waits for work, so the process reads as
;; sleeping.
(define (sleeping? pid)
  (let-values ([(status output) (run-program "ps" (list "-o" "stat=" "-p" (number->string pid)))])
    (eqv? #\S (find char-alphabetic? (string->list output)))))

(test "with no init.ss, or an empty one, Example starts, reports nothing and runs until a signal ends it"
  (for-each
    (lambda (name text)
      (let* ([folder (home name)] [init (string-append folder "/.config/example/init.ss")])
        (delete-file init)
        (when text (call-with-output-file init (lambda (p) (put-string p text))))
        (let ([r (start-test:start (start-test:example) folder '() '())])
          (test-runner:wait-until (lambda () (sleeping? (start-test:pid r))))
          (check (not (start-test:ended? r)))
          (start-test:signal! r 'term)
          (let-values ([(status output errors) (start-test:wait r)])
            (check-equal? 0 status)
            (check-equal? "" output)
            (check-equal? "" errors)))))
    '("no-init" "empty-init") '(#f "")))

(define (note-file-form name)
  (format "(call-with-output-file (string-append (getenv \"HOME\") \"/~a\") (lambda (p) (write '~a p)) 'replace)" name name))

(test "Ctrl-C exits an idle Example, which runs its exit actions first"
  (let ([folder (home "interrupted-idle")])
    (write-file! (string-append folder "/.config/example/init.ss")
      (string-append "(import (kernel))\n(on-exit (lambda () " (note-file-form "exited") "))\n" (note-file-form "ready") "\n"))
    (let ([r (start-test:start (start-test:example) folder '() '())])
      (test-runner:wait-until (lambda () (file-exists? (string-append folder "/ready"))))
      (test-runner:wait-until (lambda () (sleeping? (start-test:pid r))))
      (start-test:signal! r 'int)
      (let-values ([(status output errors) (start-test:wait r)])
        (check-equal? 0 status)
        (check-equal? "" errors)
        (check-equal? 'exited (read-datum (string-append folder "/exited")))))))

(test "a second Ctrl-C stops the clean-up that holds an exit up, and Example exits"
  (let ([folder (home "interrupted-twice")])
    (write-file! (string-append folder "/.config/example/init.ss")
      (string-append "(import (kernel))\n(on-exit (lambda () " (note-file-form "exiting") " (let spin () (spin))))\n" (note-file-form "ready") "\n"))
    (let ([r (start-test:start (start-test:example) folder '() '())])
      (test-runner:wait-until (lambda () (file-exists? (string-append folder "/ready"))))
      (test-runner:wait-until (lambda () (sleeping? (start-test:pid r))))
      (start-test:signal! r 'int)
      (test-runner:wait-until (lambda () (file-exists? (string-append folder "/exiting"))))
      (start-test:signal! r 'int)
      (let-values ([(status output errors) (start-test:wait r)])
        (check-equal? 0 status)
        (check-equal? "" errors)))))
