(import (tuna) (test) (test-runner) (plugins-test))

(define (start home forms results)
  (let-values ([(status result errors) (plugins-test:start-scenario home forms results)])
    (check-equal? 0 status)
    (check-equal? "" errors)
    result))

;; Plugins that import one another, in a folder a local source names.
(define folder (plugins-test:home-path "imports"))

(for-each
  (lambda (plugin)
    (plugins-test:write-module! (format "~a/plugins/~a/src" folder (car plugin)) (list (car plugin)) (cdr plugin)))
  '((first (import (second)) (define (who) 'first))
    (second (import (third)) (define (who) 'second))
    (third (define (who) 'third))
    (lone (define (who) 'lone))
    (top (import (first)) (define (who) 'top))))

(test "at start, plugins only imported, by the configuration or by one another, come from the sources with no line"
  (check-equal? '((first second third) #f)
    (start (plugins-test:scenario "imported") `((source imports (local ,folder)) (import (tuna) (first)))
      '((filter (lambda (name) (memq name (plugins:installed))) '(first second third)) (and (memq 'lone (plugins:installed)) #t)))))

(test "a module typed at the REPL installs the plugins its import reaches, and loads them"
  (plugins-test:at-repl `(source imports (local ,folder)))
  (check (not (member '(top) (loaded-modules))))
  (plugins-test:at-repl '(import (top)))
  (check (member '(top) (loaded-modules)))
  (check (member '(third) (loaded-modules)))
  (check (memq 'top (plugins:installed))))

(define (library-at version)
  (plugins-test:commit! "chez-pinned"
    (list (cons "src/pinned.sls" (format "(library (pinned) (export version) (import (chezscheme)) (define (version) ~a))\n" version)))))

(define l1 (library-at 1))
(define l2 (library-at 2))

(define (manifest commit)
  (plugins-test:forms-text
    `((library chez-pinned (git ,(plugins-test:remote-url "chez-pinned")) (commit ,commit) (library-directories ("src" . "build/obj/src")) (build)))))

(plugins-test:commit! "pins"
  (list (cons "plugins/early/tuna.manifest" (manifest l1))
        (plugins-test:plugin-file "early" '((import (pinned)) (define (seen) (version))))
        (cons "plugins/late/tuna.manifest" (manifest l2))
        (plugins-test:plugin-file "late" '((import (pinned)) (define (seen) (version))))))

(test "the whole configuration is walked before its first form runs, so a later form's imported plugin's newer library pin wins, with no warning"
  (check-equal? '(2 2)
    (start (plugins-test:scenario "pins")
      `((source pins (git ,(plugins-test:remote-url "pins"))) (import (tuna)) (use-plugin early) (import (late)))
      '((early:seen) (late:seen)))))
