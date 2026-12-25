#!kernel
(import (kernel) (test) (test-runner) (plugins) (plugins-test) (plugins-test remotes))

(define loaded-calls 0)
(define (count-loaded next) (set! loaded-calls (+ loaded-calls 1)) (next))

(plugins-test:write-lib-module! '(greet) '((define (text name) (string-append "Hello, " name "!"))))
(advice-add! plugins:configuration-loaded count-loaded)
(plugins-test:load-configuration! '((import (kernel) (greet)) (define configured 'yes)))

(test "configuration-loaded is called once the configuration has been evaluated, and configuration-file names it"
  (check-equal? 1 loaded-calls)
  (check-equal? (plugins-test:configuration-path) (plugins:configuration-file)))

(test "call-reporting reports a raise with the form's position and returns after-report's value, and reports a warning and goes on"
  (let ([form (car (plugins:file-forms (plugins-test:configuration-path)))])
    (let* ([value #f]
           [reports (test-runner:reports-during
                      (lambda () (set! value (plugins:call-reporting form (lambda () (car '())) (lambda () 'after)))))])
      (check-equal? 'after value)
      (check-equal? '(1) (map plugins-test:reported-line reports)))
    (let* ([value #f]
           [reports (test-runner:reports-during
                      (lambda () (set! value (plugins:call-reporting form (lambda () (warning 'here "careful") 'went-on) (lambda () 'after)))))])
      (check-equal? 'went-on value)
      (check-equal? '("careful") (map plugins-test:message reports)))))

(test "module-source names a module's plugin by the address of its repository or local folder, a source's included, user for lib/, and example for the program's own"
  (plugins-test:at-repl `(use-plugin vertico (git ,(plugins-test/remotes:url "vertico"))))
  (check-equal? (plugins-test/remotes:url "vertico") (plugins:module-source '(vertico)))
  (check-equal? 'user (plugins:module-source '(greet)))
  (check-equal? (cadr (assq 'local (cddr (car (plugins-test:run-sources))))) (plugins:module-source '(hooks)))
  (check-equal? 'example (plugins:module-source '(plugins))))

(test "install! refuses a name no source holds, and a local plugin is never updated"
  (check-equal? "no source holds nowhere" (plugins-test:raised-message (lambda () (plugins:install! 'nowhere))))
  (plugins-test:write-file! (plugins-test:home-path "src" "notes" "src" "notes.sls") (plugins-test:module-text 'notes '((define (where) "notes"))))
  (plugins:install! '(use-plugin notes (local "~/src/notes")))
  (check-equal? "notes is not from a git repository, so it is never updated" (plugins-test:raised-message (lambda () (plugins:plan-update 'notes))))
  (check-equal? #f (plugins:commit 'notes)))

(test "module-source raises what finding the module's plugin raises, rather than file its saved data elsewhere"
  (guard (c [#t #f]) (plugins-test:at-repl '(use-plugin stray (source nowhere))))
  (check-equal? "no source is named nowhere" (plugins-test:raised-message (lambda () (plugins:module-source '(stray))))))
