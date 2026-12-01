(import (tuna) (test) (test-runner) (plugins) (plugins-test) (plugins-test remotes))

(define no-source "the line for ~a has no source: give it a git or local clause, or use an index that names it")

(define (local-plugin! id files)
  (for-each (lambda (file) (plugins-test:write-file! (plugins-test:home-path "src" (symbol->string id) "src" (car file)) (cdr file)))
            files))

(test "an index's line comes before the lines that rely on it: a line read before it has no source and installs nothing"
  (let ([reports (test-runner:reports-during
                   (lambda ()
                     (plugins-test:load-configuration!
                       `((import (tuna))
                         (use-plugin consult)
                         (use-plugin sources (git ,(plugins-test/remotes:url "sources")))))))])
    (check-equal? '(2) (map plugins-test:reported-line reports))
    (check-equal? (list (format no-source 'consult)) (map plugins-test:message reports))
    (check-equal? '(sources) (plugins:installed))))

(test "a line typed at the REPL with no source and no index naming it raises"
  (check-equal? (format no-source 'magit) (plugins-test:raised-message (lambda () (plugins-test:at-repl '(use-plugin magit))))))

(test "once the index is installed its lines give sources, and a plugin a line's plugin imports needs a line of its own"
  (plugins-test:at-repl '(use-plugin compat))
  (plugins-test:at-repl '(use-plugin consult))
  (check-equal? "compat buffer" (plugins-test:at-repl '(consult:buffer))))

(test "an install whose plugin holds no main module, or whose commit is missing, installs nothing"
  (let ([line `(use-plugin empty (git ,(plugins-test/remotes:url "empty")))])
    (check-equal? '(install-plugin! "plugin empty holds no module (empty)")
      (guard (c [#t (list (condition-who c) (plugins-test:message c))]) (plugins:install! line)))
    (check-equal? '(use-plugin "plugin empty holds no module (empty)")
      (guard (c [#t (list (condition-who c) (plugins-test:message c))]) (plugins-test:at-repl line))))
  (check-equal? (format "commit 0000000 not found in ~a" (plugins-test/remotes:url "vertico"))
    (plugins-test:raised-message (lambda () (plugins-test:at-repl `(use-plugin vertico (git ,(plugins-test/remotes:url "vertico")) (commit "0000000"))))))
  (check-equal? '(consult sources compat) (plugins:installed)))
