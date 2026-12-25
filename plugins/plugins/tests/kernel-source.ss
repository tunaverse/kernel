#!kernel
(import (kernel) (kernel program) (test) (plugins) (plugins process) (only (plugins files) normal-path) (plugins-test))

(define checkout (path-parent (path-parent (path-parent (normal-path (car (command-line)))))))

(define needs-one (plugins-test:home-path "needs-one"))
(define (write-plugin! name imports)
  (plugins-test:write-file! (format "~a/plugins/~a/src/~a.sls" needs-one name name)
    (plugins-test:module-text name `(,@(if (null? imports) '() `((import ,@imports))) (define (who) ',name)))))
(define many (map (lambda (i) (string->symbol (format "user~a" i))) (iota 30)))
(for-each (lambda (name) (write-plugin! name '((timers) (tables)))) many)
(write-plugin! 'alone '())

(define source `(source here (local ,needs-one)))
(define (lines text) (let ([p (open-string-input-port text)]) (let loop ([kept '()]) (let ([line (get-line p)]) (if (eof-object? line) (reverse kept) (loop (cons line kept)))))))
;; What a program that stays up says, for a second after its first report.
(define (errors-while-up home)
  (let ([environment (plugins-test:scenario-environment home #f '())] [errors (string-append home "/tmp/errors")])
    (run-program "/bin/sh"
      (append (list "-c" "cd \"$1\" && errors=$2 && shift 2 && { env \"$@\" < /dev/null > /dev/null 2> \"$errors\" & }; pid=$!; n=0; while [ $n -lt 300 ] && ! grep -q '^!' \"$errors\"; do sleep 0.1; n=$((n + 1)); done; sleep 1; kill -TERM $pid; wait $pid" "sh" home errors)
        (apply append (map (lambda (entry) (list "-u" (car entry))) (remp cdr environment)))
        (map (lambda (entry) (format "~a=~a" (car entry) (cdr entry))) (filter cdr environment))
        (list (car (command-line)))))
    (plugins-test:read-file errors)))

(define (check-told-once home errors)
  (let ([reports (filter (lambda (line) (and (> (string-length line) 1) (string=? "! " (substring line 0 2)))) errors)])
    (check-equal? 1 (length reports))
    ;; An install says who reports, (start).
    (check
      (plugins-test:contains? (car reports)
        (format "source: tables, timers are plugins of the kernel's, and no source in init.ss holds them; add this line: ~a"
              (if kernel-address
                  (format "~s" `(source kernel (git ,kernel-address) (commit ,kernel-commit)))
                  "(source kernel (git \"the address of the kernel's repository\"))"))))))

(test "a configuration with no source of the kernel's plugins is told the line to add, once, at a start and at an install"
  (let ([home (plugins-test:scenario "no-kernel-source")])
    (plugins-test:write-scenario-init! home `(,source (import (kernel)) ,@(map (lambda (name) `(use-plugin ,name)) many)))
    (check-told-once home (lines (errors-while-up home)))
    (let-values ([(status output errors) (plugins-test:run-scenario home '("--install"))])
      (check-equal? 1 status)
      (check-told-once home (lines errors)))))

(test "a configuration that reaches none of them needs no such line"
  (let-values ([(status result errors) (plugins-test:start-scenario (plugins-test:scenario "none-needed") `(,source (import (kernel)) (use-plugin alone)) '((alone:who)))])
    (check-equal? '(0 (alone) "") (list status result errors))))

(test "with the line they are a source's plugins as any others, while a source's plugins and test-runner replace neither of the program's, unasked"
  (let ([home (plugins-test:scenario "kernel-source")])
    (let-values ([(status result errors)
                  (plugins-test:start-scenario home
                    `((source kernel (local ,checkout)) ,source (import (kernel) (plugins) (test-runner)) (use-plugin user1))
                    '((user1:who) (sort (lambda (a b) (string<? (symbol->string a) (symbol->string b))) (plugins:installed))
                      (plugins:module-source '(timers)) (plugins:module-source '(test-runner))
                      (and (assq 'timers (plugins:available)) #t) (assq 'test-runner (plugins:available)) (assq 'plugins (plugins:available))))])
      (check-equal? `(0 (user1 (owned tables timers user1) ,checkout example #t #f #f) "") (list status result errors)))))

(test "a line that names a source for test-runner replaces the program's"
  (let-values ([(status result errors)
                (plugins-test:start-scenario (plugins-test:scenario "named-test-runner")
                  `((source kernel (local ,checkout)) (import (kernel) (plugins)) (use-plugin test-runner (source kernel)))
                  '((plugins:module-source '(test-runner))))])
    (check-equal? `(0 (,checkout) "") (list status result errors))))

(test "the source of this program's kernel is the checkout it runs in"
  (check-equal? `(source kernel (local ,checkout)) (plugins:kernel-source)))

(define outside (plugins-test:home-path "outside"))
(run-program "cp" (list "-RL" (string-append checkout "/build/bin") outside))

(test "outside its checkout a program asks for its kernel's commit, and a test run that cannot have it says why, then which plugin is missing"
  (let ([home (plugins-test:scenario "outside")] [file (string-append needs-one "/plugins/user1/tests/user1.ss")])
    (plugins-test:write-file! file "#!kernel\n(import (kernel) (test) (user1))\n(test \"runs\" (check-equal? 'user1 (user1:who)))\n")
    (plugins-test:write-scenario-init! home '((import (kernel))))
    ;; Any address becomes one that is not there.
    (plugins-test:write-file! (plugins-test:scenario-file home ".gitconfig")
      (format "[url \"file:///nowhere/\"]\n~{\tinsteadOf = ~a\n~}" '("https://" "git@github.com:" "ssh://")))
    (let-values ([(status) (system (plugins-test:program-command (string-append outside "/" program-name) home (list "--test" file) 'shared '()))])
      (let ([said (plugins-test:read-file (string-append home "/tmp/output"))])
        (check (not (= 0 status)))
        (check (plugins-test:contains? said "the kernel's own plugins are not given to these tests: "))
        (check (plugins-test:contains? said "runs outside the checkout it was built in"))
        (check (plugins-test:contains? said "tables, timers are plugins of the kernel's"))))))
