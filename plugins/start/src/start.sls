#!tuna
(plugin start)
(import (plugins) (plugins files) (only (start script)))

;; The flags start owns are read from (command-line), which it leaves as it
;; is; the plugins see the rest in (command-line-arguments).
(define (%flag-value prefix arguments)
  (let ([found (find (lambda (a) (string-prefix? prefix a)) arguments)])
    (and found (substring found (string-length prefix) (string-length found)))))

(define (%folder variable fallback)
  (let ([value (getenv variable)])
    (if (and value (> (string-length value) 0)) (normal-path value) fallback)))

;; The paths after --test and --install and the arguments after
;; --remote are theirs, not files for a plugin to open.
(define (%before-test arguments)
  (cond
    [(null? arguments) '()]
    [(member (car arguments) '("--test" "--remote" "--install")) '()]
    [else (cons (car arguments) (%before-test (cdr arguments)))]))

(define (%after flag arguments)
  (let ([tail (member flag arguments)])
    (if tail (remp (lambda (a) (string-prefix? "--" a)) (cdr tail)) '())))

;; Loaded only by a test run, so an ordinary start loads nothing that only
;; tests use.
(define (%test-runner name)
  (load-module! '(test-runner))
  (eval name (environment '(test-runner))))

;; Loaded only by tuna --remote, which evaluates no configuration, so an
;; ordinary start loads no client; the configuration's sources give the
;; server plugin.
(define (%remote arguments)
  (plugins:reach! '((server client)))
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
  --install [FILE]...   install what the configuration reaches, and what each test FILE imports, compile it
                        without running it, and exit
  --update              move every plugin and source that is not pinned to its branch's newest commit, check the
                        result as --install does, write it into the configuration, and exit
  --library-directories print the library folders of the plugins in the working folder, for a tool that reads their
                        source, as a Scheme list, and exit; what is not installed is left out, and named
  --test PATH...        run test files, or the tests of plugin folders, each in a Tuna of its own, and exit
  --affected=BASE       with --test, skip each plugin's test file that reaches no plugin changed since the merge
                        base of BASE and HEAD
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

TUNA_STORE and TUNA_COMPILED, when set, name the folder of fetched plugins and libraries, by default
~/.local/share/tuna, and the folder of compiled code, by default one per configuration under
~/.cache/tuna/compiled, so that test runs share them. TUNA_TESTS, when set, gives each plugin's test
modules and the libraries its tests name, as a test run does, to a Tuna a test starts.
")

(define (%help-asked? arguments)
  (let ([own (%before-test arguments)])
    (or (member "--help" own) (member "-h" own))))

;; A service manager's stop or restart, and a closed terminal, end Tuna as
;; exit does, so its exit actions save what they keep, as Emacs runs
;; kill-emacs on SIGTERM and SIGHUP.
(register-signal-handler 15 (lambda (signal) (exit)))
(register-signal-handler 1 (lambda (signal) (exit)))

;; What a #!tuna script finds bound with no import of its own. A tool that
;; expands a script takes load for Chez's, which is called the same way.
(eval '(import (start script)) (interaction-environment))
(define-top-level-value 'load plugins:load (interaction-environment))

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
                   (if given (normal-path given) (string-append config "/tuna/init.ss")))]
           [store (let ([given (getenv "TUNA_STORE")]) (and given (> (string-length given) 0) (normal-path given)))]
           [compiled (let ([given (getenv "TUNA_COMPILED")]) (and given (> (string-length given) 0) (normal-path given)))]
           [install-files (map normal-path (%after "--install" arguments))]
           [list-folders? (and (member "--library-directories" arguments) #t)]
           [test? (or list-folders? (and (member "--test" arguments) #t) (and (%flag-value "--test-file=" arguments) #t)
                      (pair? install-files) (let ([given (getenv "TUNA_TESTS")]) (and given (> (string-length given) 0))))])
      (command-line-arguments
        (remp (lambda (a) (or (string-prefix? "--config=" a) (string-prefix? "--test-file=" a) (string=? a "--install")))
              (%before-test arguments)))
      (unless (member "--remote" arguments)
        (%forget-inherited-address!))
      (plugins:start! program home init (string-append data "/tuna") (string-append cache "/tuna") store compiled test?)
      (cond
        [list-folders?
         (%spawn-exiting
           (lambda ()
             (printf "(library-directories~{\n  ~s~})\n" (plugins:library-folders (current-directory)))
             (exit 0)))]
        [(member "--remote" arguments)
         => (lambda (tail) (%spawn-exiting (lambda () (exit (%remote (cdr tail))))))]
        [(member "--install" arguments)
         (%spawn-exiting (lambda () (exit (if (plugins:install-all! install-files) 0 1))))]
        [(member "--update" arguments)
         (%spawn-exiting (lambda () (exit (if (plugins:update-all!) 0 1))))]
        [(member "--test" arguments)
         => (lambda (tail)
              (let ([paths (remp (lambda (a) (string-prefix? "--affected=" a)) (cdr tail))]
                    [base (%flag-value "--affected=" arguments)])
                (%spawn-exiting
                  (lambda () (exit (if ((%test-runner 'test-runner:run-paths) paths base) 0 1))))))]
        [(%flag-value "--test-file=" arguments)
         => (lambda (file)
              (%spawn-exiting
                (lambda ()
                  (plugins:load-configuration!)
                  ((%test-runner 'test-runner:evaluate-file) file))))]
        [else (spawn-task (lambda (restore) (plugins:load-configuration!)))])))
