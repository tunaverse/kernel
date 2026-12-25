#!tuna
(plugin plugins-test)
(import (plugins) (plugins process) (test-runner))

(define (home-path . parts)
  (apply string-append (getenv "HOME") (map (lambda (part) (string-append "/" part)) parts)))

(define (configuration-path) (home-path ".config" "tuna" "init.ss"))

(define (pause nanoseconds)
  (suspend
    (lambda (resume)
      (fork-task
        (lambda (restore)
          (sleep (make-time 'time-duration nanoseconds 0))
          (resume void))))))

;; Chez finds a module stale when its source is newer than its object, and
;; file times step with the kernel's clock tick, 1 to 10 ms, so a rewrite
;; in the tick of the last compile would look unchanged.
(define (next-file-tick)
  (suspend
    (lambda (resume)
      (fork-task
        (lambda (restore)
          (sleep (make-time 'time-duration 10000000 0))
          (resume void))))))

(define (write-file! path text)
  (let make ([folder (path-parent path)])
    (unless (or (string=? folder "") (file-directory? folder))
      (make (path-parent folder))
      (mkdir folder)))
  (next-file-tick)
  (call-with-output-file path (lambda (p) (put-string p text)) 'replace))

(define (read-file path) (call-with-input-file path get-string-all))

(define (forms-text forms)
  (call-with-string-output-port
    (lambda (p) (for-each (lambda (form) (write form p) (newline p)) forms))))

;; One form per line, after the two lines that make the file the plugin.
(define (module-text name forms) (format "#!tuna\n(plugin ~a)\n~a" name (forms-text forms)))

(define (write-module! root name forms)
  (write-file! (format "~a/~a~{/~a~}.sls" root (car name) (cdr name)) (module-text name forms)))

(define (write-lib-module! name forms) (write-module! (home-path ".config" "tuna" "lib") name forms))

;; The test run's source gives the plugins a configuration's imports
;; reach, wherever it stands, so it goes after the forms and their line
;; numbers stay.
(define %run-sources
  (let ([file (configuration-path)])
    (if (file-exists? file)
        (filter (lambda (form) (and (pair? form) (eq? (car form) 'source)))
                (call-with-input-file file (lambda (p) (let loop () (let ([x (read p)]) (if (eof-object? x) '() (cons x (loop))))))))
        '())))

(define (run-sources) %run-sources)

(define (write-configuration! forms) (write-file! (configuration-path) (forms-text (append forms %run-sources))))

(define (load-configuration! forms)
  (write-configuration! forms)
  (plugins:load-configuration!))

(define (reported-position c)
  (let ([form (cond
                [(source-condition? c) (source-condition-form c)]
                [(syntax-violation? c) (syntax-violation-form c)]
                [else #f])])
    (and form
         (let ([a (syntax->annotation form)])
           (and a
                (call-with-values
                  (lambda () (locate-source-object-source (annotation-source a) #t #t))
                  (case-lambda
                    [(path line char) (list path line char)]
                    [() #f])))))))

(define (reported-line c)
  (let ([position (reported-position c)])
    (and position (cadr position))))

(define (message c)
  (and (message-condition? c)
       (if (and (format-condition? c) (irritants-condition? c))
           (apply format (condition-message c) (condition-irritants c))
           (condition-message c))))

;; Modules under test cannot see a test file's definitions, so they tell
;; what they did here.
(define %notes '())

(define (note! x) (set! %notes (cons x %notes)))

(define (take-notes!)
  (let ([notes (reverse %notes)])
    (set! %notes '())
    notes))

(define (changes-of definition)
  (map (lambda (change) (list (car change) (cadr change))) (definition-changes definition)))

(define (at-repl form) (call-as-owner (plugins:repl-owner) (lambda () (plugins:eval-form form))))

(define (as-configuration form)
  (call-as-owner (plugins:configuration-owner) (lambda () (plugins:eval-form form))))

(define (raised-message thunk)
  (guard (c [(message-condition? c) (message c)]) (thunk) #f))

(define (git! folder . arguments)
  (let-values ([(status output)
                (run-program "git"
                  (append (list "-C" folder "-c" "user.name=Tuna" "-c" "user.email=tuna@example.org"
                                "-c" "commit.gpgsign=false" "-c" "protocol.file.allow=always")
                          arguments))])
    (unless (zero? status) (errorf 'plugins-test:git! "git ~s failed in ~a: ~a" arguments folder output))
    (string-trim output)))

(define (remote-folder name) (home-path "remotes" name))

(define (remote-url name) (string-append "file://" (remote-folder name)))

;; Each file is a path in the repository and its text, or #f to delete it.
(define commit!
  (case-lambda
    [(name files) (commit! name files "main")]
    [(name files branch)
     (let ([folder (remote-folder name)])
       (unless (file-directory? (string-append folder "/.git"))
         (write-file! (string-append folder "/.keep") "")
         (git! folder "init" "-q" "-b" "main"))
       (unless (string=? branch (git! folder "symbolic-ref" "--short" "HEAD"))
         (if (zero? (let-values ([(status output) (run-program "git" (list "-C" folder "show-ref" "-q" "--verify" (string-append "refs/heads/" branch)))]) status))
             (git! folder "checkout" "-q" branch)
             (git! folder "checkout" "-q" "-b" branch)))
       (for-each
         (lambda (file)
           (let ([path (string-append folder "/" (car file))])
             (if (cdr file)
                 (write-file! path (cdr file))
                 (when (file-exists? path) (delete-file path)))))
         files)
       (git! folder "add" "-A")
       (git! folder "commit" "-q" "--allow-empty" "-m" "commit")
       (git! folder "rev-parse" "HEAD"))]))

(define (commits! name file-lists)
  (let loop ([file-lists file-lists])
    (if (null? file-lists)
        '()
        (let ([commit (commit! name (car file-lists))])
          (cons commit (loop (cdr file-lists)))))))

(define (string-trim s)
  (let loop ([end (string-length s)])
    (if (and (> end 0) (char-whitespace? (string-ref s (- end 1))))
        (loop (- end 1))
        (substring s 0 end))))

(define (short commit) (substring commit 0 7))

;; A remote over file:// cannot be fetched shallow by every client, and a
;; server is stalled or refuses a commit only when it runs on its own.
;; thunk is given a procedure of a remote's name giving its address.
;; environment is the server's, as a list of NAME=VALUE.
(define call-with-git-daemon
  (case-lambda
    [(thunk) (call-with-git-daemon '() thunk)]
    [(environment thunk)
     (let ([pid-file (home-path "git-daemon.pid")] [probe (remote-folder "probe")])
       (unless (file-directory? probe) (commit! "probe" '()))
       (let start ([tries 5])
         (let* ([port (+ 20000 (mod (+ (get-process-id) (time-nanosecond (current-time)) (* tries 997)) 20000))]
                [url (lambda (name) (format "git://127.0.0.1:~a/~a" port name))]
                ;; Only the daemon started here is killed. A pause leaves a
                ;; dynamic-wind, so it is stopped by hand.
                [stop (lambda ()
                        (system (format "p=$(cat ~a 2>/dev/null); case \"$(ps -o args= -p \"$p\" 2>/dev/null)\" in *--port=~a*) kill $p;; esac"
                                  (shell-quote pid-file) port)))])
           (when (file-exists? pid-file) (delete-file pid-file))
           (system (format "env~{ ~a~} git daemon --listen=127.0.0.1 --port=~a --base-path=~a --export-all --pid-file=~a ~a </dev/null >/dev/null 2>&1 &"
                     (map shell-quote environment) port (shell-quote (remote-folder "")) (shell-quote pid-file)
                     (shell-quote (remote-folder ""))))
           (guard (c [#t (stop) (raise c)])
             (cond
               [(let wait ([left 50])
                  (and (> left 0)
                       (or (and (file-exists? pid-file)
                                (let-values ([(status output) (run-program "git" (list "ls-remote" (url "probe")))])
                                  (zero? status)))
                           (begin (pause 100000000) (wait (- left 1))))))
                (thunk url)
                (stop)]
               [(> tries 1) (stop) (start (- tries 1))]
               [else (errorf 'plugins-test:call-with-git-daemon "git daemon did not start")])))))]))

;;; Scenarios: a Tuna of its own, in a home of its own

(define (scenario name)
  (let ([home (home-path "scenarios" name)])
    (write-file! (string-append home "/tmp/.keep") "")
    home))

(define (scenario-file home . parts)
  (apply string-append home (map (lambda (part) (string-append "/" part)) parts)))

(define (scenario-init home) (scenario-file home ".config" "tuna" "init.ss"))

(define (write-scenario-init! home forms) (write-file! (scenario-init home) (forms-text forms)))

(define (scenario-forms home)
  (let ([file (scenario-init home)])
    (if (file-exists? file)
        (call-with-input-file file (lambda (p) (let loop () (let ([x (read p)]) (if (eof-object? x) '() (cons x (loop)))))))
        '())))

(define program-runs-git? (not (foreign-entry? "tg_init")))

;; A program that runs no git is given one that fails, so none of its
;; Tunas passes by running the test machine's.
(define (%no-git)
  (let ([folder (home-path "no-git")])
    (unless (file-directory? folder)
      (mkdir folder)
      (call-with-output-file (string-append folder "/git")
        (lambda (p) (put-string p "#!/bin/sh\necho \"git: run by a Tuna that is to run none: $*\" >&2\nexit 127\n")))
      (chmod (string-append folder "/git") #o755))
    (list (cons "PATH" (string-append folder ":" (getenv "PATH"))))))

;; A repository on this machine may name one as a library's submodule only
;; where git's configuration allows it.
(define (allow-file-protocol! home)
  (write-file! (string-append home "/.gitconfig") "[protocol \"file\"]\n\tallow = always\n"))

(define (scenario-environment home store extra)
  `(,@(if program-runs-git? '() (%no-git))
    ("HOME" . ,home) ("TMPDIR" . ,(string-append home "/tmp")) ("GIT_CONFIG_NOSYSTEM" . "1")
    ("XDG_CONFIG_HOME" . #f) ("XDG_DATA_HOME" . #f) ("XDG_CACHE_HOME" . #f)
    ("TUNA_STORE" . ,(if (eq? store 'shared) (getenv "TUNA_STORE") store)) ("TUNA_COMPILED" . #f) ("TUNA_TESTS" . #f)
    ,@extra))

(define (scenario-command home arguments store extra) (program-command (car (command-line)) home arguments store extra))

(define (program-command program home arguments store extra)
  (let ([environment (scenario-environment home store extra)])
    (string-append
      (format "cd ~a && exec </dev/null >~a 2>~a\n"
        (shell-quote home) (shell-quote (string-append home "/tmp/output")) (shell-quote (string-append home "/tmp/errors")))
      (test-runner:time-limited-script
        (format "env~{ -u ~a~}~{ ~a~} ~a~{ ~a~}"
          (map car (filter (lambda (entry) (not (cdr entry))) environment))
          (map (lambda (entry) (shell-quote (format "~a=~a" (car entry) (cdr entry)))) (filter cdr environment))
          (shell-quote program) (map shell-quote arguments))
        100 (string-append home "/tmp/timed-out")))))

;; The plugin manager is under test, so this module loads no plugin to
;; run the program.
(define run-scenario
  (case-lambda
    [(home arguments) (run-scenario home arguments #f)]
    [(home arguments store) (run-scenario home arguments store '())]
    [(home arguments store extra)
     (let ([status (system (scenario-command home arguments store extra))])
       (values status (%text-of (string-append home "/tmp/output")) (%text-of (string-append home "/tmp/errors"))))]))

(define run-scenarios-at-once
  (case-lambda
    [(homes store) (run-scenarios-at-once homes store '())]
    [(homes store extra)
     (system (format "~{(~a) & ~}wait" (map (lambda (home) (scenario-command home '() store extra)) homes)))
     (map (lambda (home) (%text-of (string-append home "/tmp/errors"))) homes)]))

;; A program of the test's own, in the folder bin; what one start leaves in
;; its home is there for the next.
(define (start-program bin home forms results extra)
  (let ([result (scenario-file home "result")])
    (when (file-exists? result) (delete-file result))
    (write-scenario-init! home
      `(,@forms (call-with-output-file ,result (lambda (p) (write (list ,@results) p)) 'replace) (exit)))
    (let ([status (system (program-command (string-append bin "/tuna") home '() #f extra))])
      (values status
              (and (file-exists? result) (call-with-input-file result read))
              (%text-of (string-append home "/tmp/errors"))))))

(define (start-program-in-background bin home arguments)
  (system (format "(~a) &" (program-command (string-append bin "/tuna") home arguments #f '()))))

;; What a Tuna started in the home prints at a terminal. script is given
;; its command in a different way on each system.
(define (terminal-text home arguments)
  (let* ([file (scenario-file home "tmp" "terminal")] [environment (scenario-environment home #f '())]
         [command (format "env~{ -u ~a~}~{ ~a~} ~a~{ ~a~}"
                    (map car (filter (lambda (entry) (not (cdr entry))) environment))
                    (map (lambda (entry) (shell-quote (format "~a=~a" (car entry) (cdr entry)))) (filter cdr environment))
                    (shell-quote (car (command-line))) (map shell-quote arguments))])
    (system (format "cd ~a && ~a </dev/null >~a 2>&1" (shell-quote home)
              (if (eq? plugins:system 'macos)
                  (format "script -q /dev/null sh -c ~a" (shell-quote command))
                  (format "script -qec ~a /dev/null" (shell-quote command)))
              (shell-quote file)))
    (%text-of file)))

;; Starts Tuna in the home without waiting for it.
(define (start-scenario-in-background home store)
  (system (format "(~a) &" (scenario-command home '() store '()))))

(define (%text-of path)
  (let ([text (if (file-exists? path) (read-file path) "")])
    (if (eof-object? text) "" text)))

;; A configuration's forms, then forms that write what they find to the
;; home's result file, then an exit; the Tuna's status, its result and
;; its standard error.
(define start-scenario
  (case-lambda
    [(home forms results) (start-scenario home forms results #f)]
    [(home forms results store) (%start-scenario home forms results store '())]
    [(home forms results store extra) (%start-scenario home forms results store extra)]))

(define (%start-scenario home forms results store extra)
  (let ([result (scenario-file home "result")])
    (when (file-exists? result) (delete-file result))
    (write-scenario-init! home
      (append forms
        `((call-with-output-file ,result (lambda (p) (write (list ,@results) p)) 'replace)
          (exit))))
    (let-values ([(status output errors) (run-scenario home '() store extra)])
      (values status
              (and (file-exists? result) (call-with-input-file result read))
              errors))))

(define (store-path home . parts)
  (apply scenario-file home ".local" "share" "tuna" "store" parts))

(define (folders-in path)
  (if (file-directory? path)
      (sort string<? (filter (lambda (entry) (file-directory? (string-append path "/" entry))) (directory-list path)))
      '()))

(define (plugin-file name forms)
  (cons (format "plugins/~a/src/~a.sls" name name) (module-text name forms)))

(define (contains? text part)
  (let ([n (string-length text)] [m (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i m) n)
           (or (string=? (substring text i (+ i m)) part) (loop (+ i 1)))))))

(define (files-under path)
  (if (file-directory? path)
      (apply append (map (lambda (entry) (files-under (string-append path "/" entry))) (directory-list path)))
      (list path)))

(define (git-path)
  (let-values ([(status output) (run-program "sh" '("-c" "command -v git"))])
    output))

(define (logging-git folder)
  (let ([real (string-trim (git-path))])
    (write-file! (string-append folder "/git")
      (format "#!/bin/sh\necho \"$*\" >> ~a/log\nexec ~a \"$@\"\n" folder real))
    (chmod (string-append folder "/git") #o755)
    folder))
