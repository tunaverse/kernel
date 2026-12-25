#!kernel
(import (kernel) (test) (test-runner) (plugins) (plugins-test) (only (plugins scripts) form-reader) (plugins files) (plugins process) (plugins lines))

(define macros '(import (plugins use-plugin)))

(define plugin-message
  "expected a name and clauses (git url) with (dir path), (branch name), (commit hex) and (pin), (local folder) with (dir path), or (source name), (commit hex) and (pin), then (config form ...) only in a top-level line")
(define source-message
  "expected a name and (git url) with (branch name), (commit hex) and (pin), or (local folder)")

(define mistakes
  `(((use-plugin) ,plugin-message)
    ((use-plugin "alpha") ,plugin-message)
    ((use-plugin alpha (colour "red")) ,plugin-message)
    ((use-plugin alpha (config) (local "~/src/alpha")) ,plugin-message)
    ((begin (use-plugin alpha (local "~/src/alpha"))) ,plugin-message)
    ((let () (use-plugin alpha) 1) ,plugin-message)
    ((source set (git 5)) ,source-message)
    ((begin (source set (git "file:///nowhere"))) ,source-message)))

(define (check-mistakes)
  (for-each
    (lambda (mistake)
      (check-equal? (cadr mistake)
        (guard (c [(syntax-violation? c) (condition-message c)]) (plugins-test:at-repl (car mistake)) #f)))
    mistakes))

(test "without the macros' import, a mistaken line is named with what a line holds"
  (plugins-test:load-configuration! '((import (kernel))))
  (check-mistakes))

(plugins-test:write-module! (plugins-test:home-path "src" "alpha" "src") '(alpha) '((define (level) 1)))

(test "with the macros' import first, each form still runs alone: one that fails is reported with its line, and the rest run"
  (plugins-test:write-file! (plugins-test:configuration-path)
    (string-append (plugins-test:forms-text (list macros '(import (kernel) (plugins-test))))
      "(use-plugin nothere (local \"~/src/nothere\") (config (plugins-test:note! 'nothere)))\n"
      "(use-plugin alpha (local \"~/src/alpha\")\n"
      "  (config\n"
      "    (car '())\n"
      "    (define next (alpha:level))))\n"
      "(use-plugin alpha (colour \"red\"))\n"
      "(plugins-test:note! next)\n"))
  (check-equal? '(3 6 8) (map plugins-test:reported-line (test-runner:reports-during plugins:load-configuration!)))
  (check-equal? '(1) (plugins-test:take-notes!)))

(test "with the macros' import, a mistaken line is named the same"
  (check-mistakes))

(define first-commit (plugins-test:commit! "set" (list (plugins-test:plugin-file "beta" '((define (who) "b1"))) (plugins-test:plugin-file "gamma" '((define (who) "c1"))))))
(define second-commit (plugins-test:commit! "set" (list (plugins-test:plugin-file "beta" '((define (who) "b2"))))))
(define set-address (plugins-test:remote-url "set"))

(define (start home forms results)
  (let-values ([(status result errors) (plugins-test:start-scenario home forms results)])
    (check-equal? '(0 "") (list status errors))
    result))

(test "the manager installs from the lines, and its commands edit them, with the macros' import kept first"
  (let ([home (plugins-test:scenario "edited")]
        [set `(source set (git ,set-address) (commit ,first-commit))])
    (check-equal? '("b1" "c1")
      (start home
        `(,macros ,set (import (kernel)) (use-plugin beta (config (define who (beta:who)))) (define plan (plugins:plan-update 'beta))
          (plugins:check! plan) (plugins:write-plan! plan) (plugins:install! 'gamma))
        '(who (gamma:who))))
    (check-equal? `(,macros ,set (import (kernel)) (use-plugin beta (commit ,second-commit) (config (define who (beta:who)))) (use-plugin gamma))
      (list-head (plugins-test:scenario-forms home) 5))
    (start home `(,macros (source set (git ,set-address)) (use-plugin beta) (import (kernel)) (plugins:remove! 'beta)) '((beta:who)))
    (check-equal? `(,macros (source set (git ,set-address) (commit ,second-commit)) (import (kernel)))
      (list-head (plugins-test:scenario-forms home) 3))))

(test "a first plugin's line goes after the macros' import"
  (let ([home (plugins-test:scenario "first")])
    (start home `(,macros (plugins:install! '(use-plugin beta (git ,set-address) (dir "plugins/beta")))) '((beta:who)))
    (check-equal? `(,macros (use-plugin beta (git ,set-address) (dir "plugins/beta") (commit ,second-commit)))
      (list-head (plugins-test:scenario-forms home) 2))))

(define (forms-of text)
  (let ([next (form-reader text "init.ss")])
    (let loop () (let ([form (next)]) (if (eof-object? form) '() (cons form (loop)))))))

(test "a first plugin's line goes after the first import of (kernel), with or without the macros' import"
  (for-each
    (lambda (before)
      (let ([text (plugins-test:forms-text `(,@before (import (kernel)) (import (kernel) (plugins))))])
        (check-equal? (plugins-test:forms-text `(,@before (import (kernel)) (use-plugin beta) (import (kernel) (plugins))))
          (text-with-new-line text (top-level-spans (forms-of text)) '(use-plugin beta) '(plugin source) '((kernel) (plugins use-plugin))))))
    `(() (,macros))))

(define (print . form) `(begin (write ,@form) (newline)))

(test "in a Chez with only the folders example --library-directories prints, the import needs nothing of Example but the lines' grammar, and a line expands to its plugin's import and config forms"
  (let* ([home (plugins-test:scenario "plain")]
         [file (lambda (name) (plugins-test:scenario-file home name))]
         [program (car (command-line))]
         [in-home (lambda (command) (run-program-apart "/bin/sh" (list "-c" "cd \"$1\" && HOME=\"$1\" exec env -u XDG_CONFIG_HOME -u EXAMPLE_COMPILED \"$2\" $3" "sh" home program command)))])
    (plugins-test:write-file! (plugins-test:scenario-file home ".config" "example" "lib" "delta.sls")
      "(library (delta) (export delta:x) (import (chezscheme)) (define delta:x 5))\n")
    (plugins-test:write-file! (file "init.ss") "")
    (plugins-test:write-scenario-init! home '((import (kernel))))
    (let-values ([(status output errors) (in-home "--library-directories")])
      (check-equal? '(0 "") (list status errors))
      (plugins-test:write-file! (file "folders") output))
    (plugins-test:write-file! (file "script.ss")
      (plugins-test:forms-text
        `((library-directories (cdr (call-with-input-file "folders" read)))
          ,macros
          ,(print '(map library-requirements '((plugins use-plugin) (plugins lines))))
          (source set (git "file:///nowhere"))
          (use-plugin delta (git "file:///nowhere") (config (define (twice) (* 2 delta:x)) (define ten (twice))))
          ,(print 'ten))))
    (let-values ([(status output errors) (in-home "--script script.ss")])
      (check-equal? '(0 "" ((((chezscheme) (plugins lines)) ((chezscheme))) 10))
        (list status errors (let ([p (open-string-input-port output)]) (let* ([a (read p)] [b (read p)]) (list a b))))))))
