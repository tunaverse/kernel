#!kernel
(import (kernel) (test) (test-runner) (plugins) (plugins-test) (plugins locks))

(define (who-plugin name who) (plugins-test:plugin-file name `((define (who) ,who))))

(define building-plugin
  (list (plugins-test:plugin-file "built" '((define (who) "built")))
        (cons "plugins/built/build.ss"
              (plugins-test:forms-text
                '((call-with-output-file "builds.txt"
                    (lambda (p) (write (list (command-line-arguments) (get-line (current-input-port))) p) (newline p))
                    'append))))
        (plugins-test:plugin-file "failing" '((define (who) "failing")))
        (cons "plugins/failing/build.ss" (plugins-test:forms-text '((display "the build is broken\n") (exit 3))))))

(define c1 (plugins-test:commit! "set" (append (list (who-plugin "alpha" "a1") (who-plugin "beta" "b1")) building-plugin)))
(define url (plugins-test:remote-url "set"))

(define (configuration-forms)
  (call-with-input-file (plugins-test:configuration-path)
    (lambda (p) (let loop () (let ([x (read p)]) (if (eof-object? x) '() (cons x (loop))))))))

(define (configuration-lines)
  (filter (lambda (form) (and (pair? form) (eq? (car form) 'use-plugin))) (configuration-forms)))

(define first-reports
  (test-runner:reports-during
    (lambda ()
      (plugins-test:load-configuration!
        `((import (kernel)) (source set (git ,url) (commit ,c1)) (use-plugin alpha) (use-plugin alpha (source set)))))))

(test "lines are read before the configuration runs, and a second line for a name is reported, the first being the one known"
  (check-equal? '("a second line for alpha") (map plugins-test:message first-reports))
  (check-equal? "a1" (plugins-test:at-repl '(alpha:who))))

(test "install! of a name writes (use-plugin NAME) after the last line, keeps the rest of the file, and loads the plugin at once"
  (let ([others (lambda () (remp (lambda (form) (eq? (car form) 'use-plugin)) (configuration-forms)))])
    (let ([before (others)])
      (plugins:install! 'beta)
      (check (member '(beta) (loaded-modules)))
      (check-equal? '((use-plugin alpha) (use-plugin alpha (source set)) (use-plugin beta)) (configuration-lines))
      (check-equal? before (others)))))

(test "install! of a git line with no commit writes the commit it installed"
  (let ([single (plugins-test:commit! "single" (list (cons "src/gamma.sls" (plugins-test:module-text 'gamma '((define (who) "gamma"))))))])
    (plugins:install! `(use-plugin gamma (git ,(plugins-test:remote-url "single"))))
    (check-equal? `(use-plugin gamma (git ,(plugins-test:remote-url "single")) (commit ,single)) (car (last-pair (configuration-lines))))
    (check-equal? "gamma" (plugins-test:at-repl '(gamma:who)))))

(test "install! refuses a name a line names, a name no source holds, and start and plugins, which load before any line"
  (check-equal? "the configuration has a line for the plugin" (plugins-test:raised-message (lambda () (plugins:install! 'alpha))))
  (check-equal? "no source holds nowhere" (plugins-test:raised-message (lambda () (plugins:install! 'nowhere))))
  (for-each
    (lambda (id)
      (check-equal? (format "~a loads before any line is read, so only example --start=FOLDER replaces it" id)
        (plugins-test:raised-message (lambda () (plugins:install! id))))
      (check-equal? (format "~a loads before any line is read, so only example --start=FOLDER replaces it" id)
        (plugins-test:raised-message (lambda () (plugins-test:at-repl `(use-plugin ,id (source set)))))))
    '(start plugins)))

(test "a plugin's build.ss runs once, in its folder in the store, with example --script, no arguments and empty input"
  (plugins:install! 'built)
  (plugins-test:load-configuration! `((import (kernel)) (source set (git ,url) (commit ,c1)) (use-plugin built)))
  (let ([folders (plugins-test:folders-in (string-append (plugins:store) "/plugins/built"))])
    (check-equal? 1 (length folders))
    (check-equal? '((() #!eof))
      (call-with-input-file (format "~a/plugins/built/~a/builds.txt" (plugins:store) (car folders))
        (lambda (p) (let loop () (let ([x (read p)]) (if (eof-object? x) '() (cons x (loop))))))))))

(test "a failed build installs nothing, leaves no folder, and names its log"
  (let ([message (plugins-test:raised-message (lambda () (plugins:install! 'failing)))])
    (check (plugins-test:contains? message "the build of plugin failing failed with status 3: the build is broken (output in "))
    (check (not (memq 'failing (map cadr (configuration-lines)))))
    (check-equal? '() (filter (lambda (f) (file-exists? (string-append f ".built")))
                              (map (lambda (tree) (format "~a/plugins/failing/~a" (plugins:store) tree))
                                   (plugins-test:folders-in (string-append (plugins:store) "/plugins/failing")))))))

(test "the commands make changes, so only the main thread runs them"
  (let ([outcome #f])
    (join-task
      (fork-task
        (lambda (restore)
          (set! outcome
            (list (plugins-test:raised-message (lambda () (plugins:install! 'beta)))
                  (plugins-test:raised-message (lambda () (plugins:plan-update-all)))
                  (plugins-test:raised-message (lambda () (plugins:remove! 'alpha)))
                  (plugins-test:raised-message plugins:remove-unused!))))))
    (check-equal? (make-list 4 "only the main thread installs and removes plugins") outcome)))

(test "an install pauses its task while git runs, so the main thread goes on"
  (let* ([other (plugins-test:commit! "other" (list (cons "src/delta.sls" (plugins-test:module-text 'delta '((define (who) "delta"))))))]
         [meanwhile #f]
         [t (spawn-task (lambda (restore) (plugins:install! `(use-plugin delta (git ,(plugins-test:remote-url "other"))))))])
    (spawn-task (lambda (restore) (set! meanwhile (task-state t))))
    (join-task t)
    (check-equal? 'paused meanwhile)
    (check-equal? "delta" (plugins-test:at-repl '(delta:who)))))

(test "git and the ssh it runs are told to ask nothing, so neither waits for an answer on Example's terminal"
  (let ([report-file (plugins-test:home-path "ssh-report")] [script (plugins-test:home-path "ssh")])
    (plugins-test:write-file! script
      (string-append
        "#!/bin/sh\n"
        "echo \"$GIT_TERMINAL_PROMPT $SSH_ASKPASS $SSH_ASKPASS_REQUIRE\" > '" report-file "'\n"
        "exit 1\n"))
    (chmod script #o755)
    (putenv "GIT_SSH_COMMAND" script)
    (check (plugins-test:raised-message
             (lambda () (plugins:install! '(use-plugin sessioned (git "ssh://example.invalid/sessioned"))))))
    (check-equal? "0 false force" (call-with-input-file report-file get-line))))

(test "a local plugin is its author's working tree, built only by example --install"
  (let ([home (plugins-test:scenario "local-build")] [folder (plugins-test:home-path "work" "epsilon")])
    (plugins-test:write-file! (string-append folder "/src/epsilon.sls") (plugins-test:module-text 'epsilon '((define (who) "epsilon"))))
    (plugins-test:write-file! (string-append folder "/build.ss") (plugins-test:forms-text '((call-with-output-file "built" (lambda (p) (write 'built p)) 'replace))))
    (let-values ([(status result errors)
                  (plugins-test:start-scenario home `((import (kernel)) (use-plugin epsilon (local ,folder))) '((epsilon:who)))])
      (check-equal? '("epsilon") result)
      (check (not (file-exists? (string-append folder "/built")))))
    (let-values ([(status output errors) (plugins-test:run-scenario home '("--install"))])
      (check-equal? 0 status)
      (check (file-exists? (string-append folder "/built"))))))

(define (files-named folder name)
  (if (file-directory? folder)
      (apply append
        (map (lambda (entry)
               (let ([path (string-append folder "/" entry)])
                 (cond
                   [(file-directory? path) (files-named path name)]
                   [(string=? entry name) (list path)]
                   [else '()])))
             (directory-list folder)))
      '()))

(test "example --install compiles the libraries a body kept as data imports, as a job's worker is, which load only when the body first runs, so no process compiles them later"
  (let ([home (plugins-test:scenario "worker-imports")] [folder (plugins-test:home-path "work" "zeta")])
    (plugins-test:write-file! (string-append folder "/src/zeta.sls")
      (plugins-test:module-text 'zeta '((define-syntax define-later
                                    (syntax-rules () [(_ (name) body ...) (define (name) (eval '(let () body ...)))]))
                                  (define-later (inner) (import (zeta inner)) (inner-answer)))))
    (plugins-test:write-file! (string-append folder "/src/zeta/inner.sls")
      "(library (zeta inner) (export inner-answer) (import (chezscheme)) (define (inner-answer) 42))\n")
    (plugins-test:write-scenario-init! home `((import (kernel)) (use-plugin zeta (local ,folder))))
    (let-values ([(status output errors) (plugins-test:run-scenario home '("--install"))])
      (check-equal? 0 status))
    (check-equal? 1 (length (files-named (plugins-test:scenario-file home ".cache") "inner.so")))))

(test "an edit of init.ss cancelled while it waits for another Example's edit leaves later edits free to go"
  (let* ([key (path-last (plugins:compiled-folder (plugins:configuration-file)))]
         [held (lock-file! (format "~a/configurations/~a.lock" (plugins:store) key) 'exclusive)]
         [first (spawn-task (lambda (restore) (plugins:remove! 'built)))])
    (plugins-test:pause 300000000)
    (cancel-task first)
    (join-task first)
    (unlock-file! held)
    (let ([second (spawn-task (lambda (restore) (plugins:remove! 'delta)))])
      (test-runner:wait-until (lambda () (eq? (task-state second) 'done)))
      (test-runner:join second)
      (check (plugins-test:contains? (plugins-test:read-file (plugins-test:configuration-path)) "#;(use-plugin delta")))))

(test "an edit of init.ss writes through a link to the file it names, and the link stays"
  (let* ([file (plugins-test:configuration-path)] [target (plugins-test:home-path "dotfiles" "init.ss")])
    (plugins-test:write-file! target (plugins-test:read-file file))
    (delete-file file)
    (system (format "ln -s ~a ~a" target file))
    (plugins:install! 'beta)
    (check (file-symbolic-link? file))
    (check (plugins-test:contains? (plugins-test:read-file target) "(use-plugin beta)"))))

(test "install! in an init.ss with neither a source nor a plugin line writes below its first line, and the file is read at the next start"
  (let* ([home (plugins-test:scenario "first-line")] [folder (plugins-test:scenario-file home "src" "notes")] [init (plugins-test:scenario-init home)])
    (plugins-test:write-file! (string-append folder "/src/notes.sls") (plugins-test:module-text 'notes '((define (who) 'notes))))
    (plugins-test:write-file! init
      (string-append "#!example\n;; Settings.\n(define asked 1)\n"
        (format "(let () (import (plugins)) (unless (member '(notes) (loaded-modules)) (plugins:install! '(use-plugin notes (local ~s)))))\n(exit)\n" folder)))
    (let ([before (plugins-test:read-file init)])
      (let-values ([(status output errors) (plugins-test:run-scenario home '())])
        (check-equal? '(0 "") (list status errors)))
      (check-equal? (string-append "#!example\n" (format "~s\n" `(use-plugin notes (local ,folder))) (substring before 10 (string-length before)))
        (plugins-test:read-file init))
      (let-values ([(status output errors) (plugins-test:run-scenario home '())])
        (check-equal? '(0 "") (list status errors))))))
