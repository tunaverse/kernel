(import (tuna) (test) (plugins-test) (plugins process)
        (only (process) open-pty pty-input-port pty-close! spawn-process process-options process-wait))

;; A remote's submodule over file:// is refused unless allowed; the same
;; variables can make git speak protocol version 0, in which a remote
;; gives only a commit a branch or tag ends at.
(define (git-settings . settings)
  (cons (cons "GIT_CONFIG_COUNT" (number->string (length settings)))
        (apply append
          (let loop ([settings settings] [i 0])
            (if (null? settings)
                '()
                (cons (list (cons (format "GIT_CONFIG_KEY_~a" i) (caar settings))
                            (cons (format "GIT_CONFIG_VALUE_~a" i) (cdar settings)))
                      (loop (cdr settings) (+ i 1))))))))

(define file-allowed (git-settings '("protocol.file.allow" . "always")))

(define version-0 (git-settings '("protocol.file.allow" . "always") '("protocol.version" . "0")))

;; A library with a build and a submodule pinned at a commit that no
;; branch ends at, and a plugin whose manifest names the library; the
;; library's commit and the submodule's.
(define (library-with-submodule! name build-forms)
  (let* ([sub (string-append name "-sub")]
         [pinned (plugins-test:commit! sub (list (cons "file" "pinned\n")))])
    (plugins-test:commit! sub (list (cons "file" "later\n")))
    (plugins-test:commit! name (list (cons "build.ss" (plugins-test:forms-text build-forms))))
    (let ([folder (plugins-test:remote-folder name)])
      (plugins-test:git! folder "submodule" "add" "-q" (plugins-test:remote-url sub) "sub")
      (plugins-test:git! (string-append folder "/sub") "checkout" "-q" pinned)
      (let ([commit (plugins-test:commit! name '())])
        (plugins-test:commit! (string-append name "-user")
          (list (cons "tuna.manifest"
                      (plugins-test:forms-text
                        `((library ,(string->symbol name) (git ,(plugins-test:remote-url name)) (commit ,commit)))))
                (cons (format "src/~a-user.sls" name) (plugins-test:module-text '((define (who) "user"))))))
        (values commit pinned)))))

(define (scenario-using! name)
  (let ([home (plugins-test:scenario name)])
    (plugins-test:write-scenario-init! home
      `((import (tuna)) (use-plugin ,(string->symbol (string-append name "-user")) (git ,(plugins-test:remote-url (string-append name "-user"))))))
    home))

(define (submodule-folder home name commit)
  (plugins-test:store-path home "libraries" name commit "sub"))

(define (git-in folder . arguments)
  (let-values ([(status output) (run-program "git" (cons* "-C" folder arguments))])
    (plugins-test:string-trim output)))

(test "tuna --install shows each step as a plain line where standard error is no terminal, fetches a library's submodule at its pinned commit alone, and ends with a summary"
  (let-values ([(commit pinned) (library-with-submodule! "steps-plain" '((display "compiling part one\n")))])
    (let ([home (scenario-using! "steps-plain")])
      (let-values ([(status output errors) (plugins-test:run-scenario home '("--install") #f file-allowed)])
        (check-equal? 0 status)
        (for-each
          (lambda (line) (check (plugins-test:contains? errors line)))
          '("  Installing plugins and libraries\n"
            "    Fetching steps-plain-user\n"
            "     Fetched steps-plain-user  "
            "   Unpacking steps-plain-user\n"
            "    Unpacked steps-plain-user  "
            "    Fetching steps-plain\n"
            "     Fetched steps-plain  "
            "    Fetching steps-plain submodules\n"
            "     Fetched steps-plain submodules  "
            "    Building steps-plain\n"
            "       Built steps-plain  "
            "   Installed plugins and libraries  "
            "   Compiling "
            "    Compiled "
            "    Finished 1 plugin and 1 library  "))
        (check (not (plugins-test:contains? errors "\x1b;"))))
      (check-equal? "true" (git-in (submodule-folder home "steps-plain" commit) "rev-parse" "--is-shallow-repository"))
      (check-equal? pinned (git-in (submodule-folder home "steps-plain" commit) "rev-parse" "HEAD")))))

(test "a submodule whose remote refuses its pinned commit alone takes its full history, and its step line says so"
  (let-values ([(commit pinned) (library-with-submodule! "steps-full" '((display "compiling part one\n")))])
    (let ([home (scenario-using! "steps-full")])
      (let-values ([(status output errors) (plugins-test:run-scenario home '("--install") #f version-0)])
        (check-equal? 0 status)
        (check (plugins-test:contains? errors "     Fetched steps-full sub with its full history, as its remote refused a shallow fetch  "))
        (check (plugins-test:contains? errors "     Fetched steps-full submodules  ")))
      (check-equal? "false" (git-in (submodule-folder home "steps-full" commit) "rev-parse" "--is-shallow-repository"))
      (check-equal? pinned (git-in (submodule-folder home "steps-full" commit) "rev-parse" "HEAD")))))

(test "a failed build shows its last lines and the path of the log that holds its whole output, and fails the install"
  (library-with-submodule! "steps-failing" '((display "compiling part one\n") (display "error: part two is broken\n") (exit 3)))
  (let ([home (scenario-using! "steps-failing")])
    (let-values ([(status output errors) (plugins-test:run-scenario home '("--install") #f file-allowed)])
      (check-equal? 1 status)
      (let ([log (plugins-test:scenario-file home ".cache" "tuna" "builds" "libraries" "steps-failing.log")])
        (check (plugins-test:contains? errors "      Failed steps-failing  "))
        (check (plugins-test:contains? errors "compiling part one\nerror: part two is broken\n"))
        (check (plugins-test:contains? errors (string-append "         Log " log "\n")))
        (check (plugins-test:contains? (plugins-test:read-file log) "error: part two is broken")))
      (check (plugins-test:contains? output "plugin steps-failing-user cannot be installed"))
      (check (plugins-test:contains? errors ", 1 failed  ")))))

(test "on a terminal tuna --install draws a live region with a count and a timer, then leaves the finished steps' lines"
  (library-with-submodule! "steps-live" '((sleep (make-time 'time-duration 0 2))))
  (let* ([home (scenario-using! "steps-live")]
         [environment (plugins-test:scenario-environment home #f
                        (append file-allowed '(("CI" . #f) ("NO_COLOR" . #f) ("TERM" . "xterm-256color"))))]
         [pty (open-pty 24 120)]
         [p (spawn-process "sh"
              (list "-c"
                (format "cd ~a && exec env~{ -u ~a~}~{ ~a~} ~a --install"
                  (shell-quote home)
                  (map car (filter (lambda (entry) (not (cdr entry))) environment))
                  (map (lambda (entry) (shell-quote (format "~a=~a" (car entry) (cdr entry)))) (filter cdr environment))
                  (shell-quote (car (command-line)))))
              (process-options [pty pty]))]
         [text (let ([bytes (get-bytevector-all (pty-input-port pty))])
                 (if (eof-object? bytes) "" (utf8->string bytes)))])
    (process-wait p)
    (pty-close! pty)
    (check (plugins-test:contains? text "plugins and libraries 1/2 "))
    (check (plugins-test:contains? text "steps-live "))
    (check (plugins-test:contains? text "\x1b;[J"))
    (check (plugins-test:contains? text "Built\x1b;[0m steps-live  "))
    (check (plugins-test:contains? text "Finished\x1b;[0m 1 plugin and 1 library  "))))
