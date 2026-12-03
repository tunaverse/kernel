(import (tuna) (test) (test-runner) (plugins-test))

(define tree (path-parent (test-runner:plugins-folder)))

(define (start home forms results)
  (let-values ([(status result errors) (plugins-test:start-scenario home forms results)])
    (check-equal? 0 status)
    (check-equal? "" errors)
    result))

(test "at start, plugins only imported, by the configuration or by one another, come from the sources with no line"
  (check-equal? '(#t)
    (start (plugins-test:scenario "imported") `((source tuna (local ,tree)) (import (tuna) (hooks) (options) (tables)))
      '((for-all (lambda (name) (and (memq name (plugins:installed)) #t)) '(hooks options tables scopes owned))))))

(test "a module typed at the REPL installs the plugins its import reaches, and loads them"
  (check (not (member '(which-key) (loaded-modules))))
  (plugins-test:at-repl '(import (which-key)))
  (check (member '(which-key) (loaded-modules)))
  (check (memq 'which-key (plugins:installed))))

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
