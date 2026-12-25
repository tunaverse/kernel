#!tuna
(import (tuna) (test) (plugins-test) (plugins process)
        (only (process) open-pty pty-input-port pty-close! spawn-process process-options process-wait process-signal!))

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

(define library-with-submodule!
  (case-lambda
    [(name build-forms) (library-with-submodule! name build-forms plugins-test:remote-url)]
    [(name build-forms sub-url)
  (let* ([sub (string-append name "-sub")]
         [pinned (plugins-test:commit! sub (list (cons "file" "pinned\n")))])
    (plugins-test:commit! sub (list (cons "file" "later\n")))
    (plugins-test:commit! name (list (cons "build.ss" (plugins-test:forms-text build-forms))))
    (let ([folder (plugins-test:remote-folder name)])
      ;; libgit2 asks for a commit no branch ends at only where told it may.
      (plugins-test:git! (plugins-test:remote-folder sub) "config" "uploadpack.allowReachableSHA1InWant" "true")
      (plugins-test:git! folder "submodule" "add" "-q" (sub-url sub) "sub")
      (plugins-test:git! (string-append folder "/sub") "checkout" "-q" pinned)
      (let ([commit (plugins-test:commit! name '())])
        (plugins-test:commit! (string-append name "-user")
          (list (cons "tuna.manifest"
                      (plugins-test:forms-text
                        `((library ,(string->symbol name) (git ,(plugins-test:remote-url name)) (commit ,commit)))))
                (cons (format "src/~a-user.sls" name) (plugins-test:module-text (string->symbol (format "~a-user" name)) '((define (who) "user"))))))
        (values commit pinned))))]))

(define (scenario-using! name)
  (let ([home (plugins-test:scenario name)])
    (plugins-test:allow-file-protocol! home)
    (plugins-test:write-scenario-init! home
      `((import (tuna)) (use-plugin ,(string->symbol (string-append name "-user")) (git ,(plugins-test:remote-url (string-append name "-user"))))))
    home))

(define (submodule-folder home name commit)
  (plugins-test:store-path home "libraries" name commit "sub"))

(define (git-in folder . arguments)
  (let-values ([(status output) (run-program "git" (cons* "-C" folder arguments))])
    (plugins-test:string-trim output)))

(test "tuna --install shows each step as a plain line where standard error is no terminal, fetches a library's submodule at its pinned commit alone, and ends with a summary"
  (plugins-test:call-with-git-daemon
   (lambda (served)
  (let-values ([(commit pinned) (library-with-submodule! "steps-plain" '((display "compiling part one\n")) served)])
    (let ([home (scenario-using! "steps-plain")])
      (let-values ([(status output errors) (plugins-test:run-scenario home '("--install") #f file-allowed)])
        (check-equal? 0 status)
        (for-each
          (lambda (line) (check (plugins-test:contains? errors line)))
          '("  Installing plugins and libraries\n"
            "    Fetching steps-plain-user\n"
            "     Fetched steps-plain-user  "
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
        (check (not (plugins-test:contains? errors "Unpacking")))
        (check (not (plugins-test:contains? errors "\x1b;"))))
      (check-equal? "true" (git-in (submodule-folder home "steps-plain" commit) "rev-parse" "--is-shallow-repository"))
      (check-equal? pinned (git-in (submodule-folder home "steps-plain" commit) "rev-parse" "HEAD")))))))

(test "a submodule whose remote refuses its pinned commit alone takes its full history, and its step line says so"
  (plugins-test:call-with-git-daemon
   (lambda (served)
  (let-values ([(commit pinned) (library-with-submodule! "steps-full" '((display "compiling part one\n")) served)])
    (plugins-test:git! (plugins-test:remote-folder "steps-full-sub") "config" "uploadpack.allowReachableSHA1InWant" "false")
    (let ([home (scenario-using! "steps-full")])
      (let-values ([(status output errors) (plugins-test:run-scenario home '("--install") #f version-0)])
        (check-equal? 0 status)
        ;; libgit2 does not tell a refusal from another failure.
        (check (plugins-test:contains? errors
                 (format "     Fetched steps-full sub with its full history, as ~a  "
                   (if plugins-test:program-runs-git? "its remote refused a shallow fetch" "a shallow fetch failed"))))
        (check (plugins-test:contains? errors "     Fetched steps-full submodules  ")))
      (check-equal? "false" (git-in (submodule-folder home "steps-full" commit) "rev-parse" "--is-shallow-repository"))
      (check-equal? pinned (git-in (submodule-folder home "steps-full" commit) "rev-parse" "HEAD")))))))

(test "a library's submodule at a local path is refused unless git's configuration allows it"
  (let-values ([(commit pinned) (library-with-submodule! "steps-local" '((display "compiling part one\n")))])
    (let ([home (scenario-using! "steps-local")])
    (delete-file (plugins-test:scenario-file home ".gitconfig"))
      (let-values ([(status output errors) (plugins-test:run-scenario home '("--install"))])
        (check-equal? 1 status)
        (check (plugins-test:contains? output "git failed for"))
        (check (not (file-exists? (string-append (submodule-folder home "steps-local" commit) "/file"))))))))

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
      (check (plugins-test:contains? output "library steps-failing cannot be installed: the build of library steps-failing failed"))
      (check (plugins-test:contains? output "; not loaded: steps-failing-user\n"))
      (check (plugins-test:contains? errors ", 1 failed  ")))))

(define (terminal-install home)
  (let ([environment (plugins-test:scenario-environment home #f
                       (append file-allowed '(("CI" . #f) ("NO_COLOR" . #f) ("TERM" . "xterm-256color"))))]
        [pty (open-pty 24 120)])
    (values
      (spawn-process "sh"
        (list "-c"
          (format "cd ~a && exec env~{ -u ~a~}~{ ~a~} ~a --install"
            (shell-quote home)
            (map car (filter (lambda (entry) (not (cdr entry))) environment))
            (map (lambda (entry) (shell-quote (format "~a=~a" (car entry) (cdr entry)))) (filter cdr environment))
            (shell-quote (car (command-line)))))
        (process-options [pty pty]))
      pty)))

(define (rest-of-pty pty)
  (let ([bytes (get-bytevector-all (pty-input-port pty))])
    (if (eof-object? bytes) "" (utf8->string bytes))))

(define (last-index text part)
  (let loop ([i (- (string-length text) (string-length part))])
    (cond
      [(< i 0) #f]
      [(string=? part (substring text i (+ i (string-length part)))) i]
      [else (loop (- i 1))])))

(test "on a terminal tuna --install draws a live region with a count and a timer, then leaves the finished steps' lines"
  (library-with-submodule! "steps-live" '((sleep (make-time 'time-duration 0 2))))
  (let-values ([(p pty) (terminal-install (scenario-using! "steps-live"))])
    (let ([text (rest-of-pty pty)])
      (process-wait p)
      (pty-close! pty)
      (check (plugins-test:contains? text "plugins and libraries 1/2 "))
    (check (plugins-test:contains? text "steps-live "))
    (check (plugins-test:contains? text "\x1b;[J"))
    (check (plugins-test:contains? text "Built\x1b;[0m steps-live  "))
      (check (plugins-test:contains? text "Finished\x1b;[0m 1 plugin and 1 library  ")))))

;; The build runs on, holding the terminal, until its sleep ends.
(test "SIGTERM during tuna --install on a terminal erases the live region before Tuna ends"
  (library-with-submodule! "steps-term" '((sleep (make-time 'time-duration 0 4))))
  (let-values ([(p pty) (terminal-install (scenario-using! "steps-term"))])
    (let ([region-row "Installing\x1b;[0m plugins and libraries "])
      (let read-until-drawn ([text ""])
        (if (plugins-test:contains? text "Building\x1b;[0m steps-term ")
            (begin
              (process-signal! p 'term)
              (let ([text (string-append text (rest-of-pty pty))])
                (process-wait p)
                (pty-close! pty)
                (check (< (last-index text region-row) (last-index text "\x1b;[J")))))
            (let ([bytes (get-bytevector-some (pty-input-port pty))])
              (check (not (eof-object? bytes)))
              (unless (eof-object? bytes)
                (read-until-drawn (string-append text (utf8->string bytes))))))))))

(define (plugin-repository! name forms)
  (plugins-test:commit! name (list (cons (format "src/~a.sls" name) (plugins-test:module-text name forms)))))

(define (installed-scenario! name)
  (plugin-repository! name '((define (who) "first")))
  (let ([home (plugins-test:scenario name)])
    (plugins-test:write-scenario-init! home
      `((import (tuna)) (use-plugin ,(string->symbol name) (git ,(plugins-test:remote-url name)))))
    (let-values ([(status output errors) (plugins-test:run-scenario home '("--install") #f file-allowed)])
      (check-equal? 0 status))
    home))

(define (line-commit home name)
  (let ([line (find (lambda (form) (and (pair? form) (eq? (car form) 'use-plugin) (eq? (cadr form) name)))
                    (plugins-test:scenario-forms home))])
    (cadr (assq 'commit (cddr line)))))

(test "tuna --update shows its check as plain lines: the check for updates, the changes, the new configuration's install, and what it wrote"
  (let* ([home (installed-scenario! "steps-update")]
         [tip (plugin-repository! "steps-update" '((define (who) "second")))])
    (let-values ([(status output errors) (plugins-test:run-scenario home '("--update") #f file-allowed)])
      (check-equal? 0 status)
      (check (plugins-test:contains? output (format "plugin steps-update: ~a\n" (substring tip 0 8))))
      (let ([positions (map (lambda (line) (last-index errors line))
                            '("    Checking for updates\n"
                              "     Checked for updates  "
                              "  Installing plugins and libraries\n"
                              "    Finished 1 plugin and 0 libraries  "
                              "     Updated init.ss, 1 line changed  "))])
        (check (and (for-all values positions) (apply < positions))))
      (check-equal? tip (line-commit home 'steps-update)))))

(test "a tuna --update whose new configuration does not compile shows the check's report and changes nothing"
  (let* ([home (installed-scenario! "steps-broken")]
         [installed (line-commit home 'steps-broken)])
    (plugin-repository! "steps-broken" '((define)))
    (let-values ([(status output errors) (plugins-test:run-scenario home '("--update") #f file-allowed)])
      (check-equal? 1 status)
      (check (plugins-test:contains? errors "     Checked for updates  "))
      (check (plugins-test:contains? errors "module (steps-broken) does not compile"))
      (check (plugins-test:contains? errors "the new configuration does not compile"))
      (check (not (plugins-test:contains? errors "Updated init.ss")))
      (check-equal? installed (line-commit home 'steps-broken)))))
