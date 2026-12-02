#!tuna
(import (plugins) (plugins files))

;; The flags start owns are read from (command-line), which it leaves as it
;; is; the plugins see the rest in (command-line-arguments).
(define (%flag-value prefix arguments)
  (let ([found (find (lambda (a) (string-prefix? prefix a)) arguments)])
    (and found (substring found (string-length prefix) (string-length found)))))

(define (%folder variable fallback)
  (let ([value (getenv variable)])
    (if (and value (> (string-length value) 0)) (normal-path value) fallback)))

;; The paths after --test and the arguments after --remote are theirs, not
;; files for a plugin to open.
(define (%before-test arguments)
  (cond
    [(null? arguments) '()]
    [(member (car arguments) '("--test" "--remote")) '()]
    [else (cons (car arguments) (%before-test (cdr arguments)))]))

;; Loaded only by a test run, so an ordinary start loads nothing that only
;; tests use.
(define (%test-runner name)
  (load-module! '(test-runner))
  (eval name (environment '(test-runner))))

;; Loaded only by tuna --remote, which reads no configuration, so an
;; ordinary start loads no client.
(define (%remote arguments)
  (plugins:resolve-libraries!)
  (load-module! '(server client))
  ((eval 'server/client:run (environment '(server client))) arguments))

;; A Tuna started by a program of another Tuna would pass the other's
;; address on to its own children, which must reach this one or none.
(define (%forget-inherited-address!)
  ((begin (load-shared-object #f) (foreign-procedure "unsetenv" (string) int)) "TUNA_SOCKET"))

;; A test run that raises has nothing left to do, and nothing else would
;; end the process.
(define (%spawn-exiting thunk)
  (spawn-task (lambda (restore) (guard (c [#t (report c) (exit 1)]) (thunk)))))

(define %usage
  "Usage: tuna [FLAG]... [ARGUMENT]...

  --config=FILE         read FILE as the configuration, not ~/.config/tuna/init.ss
  --install             install the libraries Tuna's own plugins name, compile every plugin, and exit
  --test PATH...        run test files, or the tests of plugin folders, each in a Tuna of its own, and exit
  --test-file=FILE      run one test file in this Tuna
  --remote [FLAG]... [EXPR]...
                        evaluate EXPR, or standard input, in the running Tuna that TUNA_SOCKET or --to=PID
                        or --to=PATH names, print its output and values, and exit; --list lists the running
                        Tunas, --module=NAME evaluates inside a module, --wait waits for the Tuna to accept,
                        and --mcp serves the tools tuna_eval and tuna_list over MCP on standard input
  --version             print the version and exit, if it is the only argument
  --script FILE ARG...  run a Chez Scheme script as scheme --script does, if it comes first
  --start=FOLDER        load start from FOLDER before the install's, if it comes first
  -h, --help            print this and exit

The plugins the configuration loads read the other arguments, and may take flags of their own.
")

(define (%help-asked? arguments)
  (let ([own (%before-test arguments)])
    (or (member "--help" own) (member "-h" own))))

;; A service manager's stop or restart, and a closed terminal, end Tuna as
;; exit does, so its exit actions save what they keep, as Emacs runs
;; kill-emacs on SIGTERM and SIGHUP.
(register-signal-handler 15 (lambda (signal) (exit)))
(register-signal-handler 1 (lambda (signal) (exit)))

;; The configuration may rewrite the user's saved data, so asking for the
;; usage must not load it.
(if (%help-asked? (cdr (command-line)))
    (begin
      (put-string (current-output-port) %usage)
      (flush-output-port (current-output-port))
      (spawn-task (lambda (restore) (exit 0))))
    ;; Installs pause for git and builds, and a module's body cannot pause, so
    ;; the configuration is read in a task of its own.
    (let* ([program (normal-path (car (command-line)))]
           [arguments (cdr (command-line))]
           [home (normal-path (or (getenv "HOME") (errorf 'start "HOME is not set")))]
           [config (%folder "XDG_CONFIG_HOME" (string-append home "/.config"))]
           [data (%folder "XDG_DATA_HOME" (string-append home "/.local/share"))]
           [cache (%folder "XDG_CACHE_HOME" (string-append home "/.cache"))]
           [init (let ([given (%flag-value "--config=" arguments)])
                   (if given (normal-path given) (string-append config "/tuna/init.ss")))])
      (command-line-arguments
        (remp (lambda (a) (or (string-prefix? "--config=" a) (string-prefix? "--test-file=" a) (string=? a "--install")))
              (%before-test arguments)))
      (unless (member "--remote" arguments)
        (%forget-inherited-address!))
      (if (member "--install" arguments)
          (plugins:start-install! program home init (string-append data "/tuna") (string-append cache "/tuna"))
          (plugins:start! program home init (string-append data "/tuna") (string-append cache "/tuna")))
      (cond
        [(member "--remote" arguments)
         => (lambda (tail) (%spawn-exiting (lambda () (exit (%remote (cdr tail))))))]
        [(member "--install" arguments) (spawn-task (lambda (restore) (exit (if (plugins:install-all!) 0 1))))]
        [(member "--test" arguments)
         => (lambda (tail) (%spawn-exiting (lambda () (exit (if ((%test-runner 'test-runner:run-paths) (cdr tail)) 0 1)))))]
        [(%flag-value "--test-file=" arguments)
         => (lambda (file)
              (%spawn-exiting
                (lambda ()
                  (plugins:load-configuration!)
                  ((%test-runner 'test-runner:evaluate-file) file))))]
        [else (spawn-task (lambda (restore) (plugins:load-configuration!)))])))
