#!kernel
(import (kernel) (test) (test-runner) (plugins-test))

(define c1 (plugins-test:commit! "checked" (list (plugins-test:plugin-file "alpha" '((define (who) "a1"))))))
(define url (plugins-test:remote-url "checked"))

(test "example --install compiles what the configuration reaches without running it"
  (let ([home (plugins-test:scenario "compiled")] [folder (plugins-test:home-path "runs")])
    (plugins-test:write-module! (string-append folder "/src") '(runs)
      '((call-with-output-file (string-append (getenv "HOME") "/ran") (lambda (p) (write 'ran p)))))
    (plugins-test:write-scenario-init! home `((import (kernel)) (use-plugin runs (local ,folder))))
    (let-values ([(status output errors) (plugins-test:run-scenario home '("--install") 'shared)])
      (check-equal? 0 status)
      (check (not (plugins-test:contains? (string-append "\n" errors) "\n!")))
      (check (plugins-test:contains? errors "    Finished "))
      (check (not (file-exists? (plugins-test:scenario-file home "ran"))))
      (check (pair? (filter (lambda (f) (plugins-test:contains? f "/runs.so"))
                            (plugins-test:files-under (plugins-test:scenario-file home ".cache" "example" "compiled"))))))))

(test "the check of an update runs in a process of its own from one copy of the configuration per configuration, and a module that does not compile writes nothing and is named"
  (let ([home (plugins-test:scenario "broken")])
    (let-values ([(status result errors)
                  (plugins-test:start-scenario home `((source checked (git ,url) (commit ,c1)) (import (kernel) (alpha))) '((alpha:who)))])
      (check-equal? '("a1") result))
    (plugins-test:commit! "checked" (list (plugins-test:plugin-file "alpha" '((define (who) (let ((x)) x))))))
    (let ([before (plugins-test:read-file (plugins-test:scenario-init home))])
      (let-values ([(status result errors)
                    (plugins-test:start-scenario home `((source checked (git ,url) (commit ,c1)) (import (kernel) (alpha)))
                      '((guard (c [#t (apply format (condition-message c) (condition-irritants c))]) (plugins:check! (plugins:plan-update-all)) 'checked)))])
        (check (plugins-test:contains? (car result) "the new configuration does not compile"))
        (check (plugins-test:contains? (car result) "module (alpha) does not compile")))
      (check (plugins-test:contains? (plugins-test:read-file (plugins-test:scenario-init home)) (format "(commit ~s)" c1)))
      (let ([copies (filter (lambda (f) (plugins-test:contains? f "/check/"))
                            (plugins-test:files-under (plugins-test:scenario-file home ".cache" "example" "check")))])
        (check-equal? 1 (length (filter (lambda (f) (string=? (path-last f) "init.ss")) copies)))))))

(test "example --install fails, naming each, on a line no source holds and an import nothing provides"
  (let ([home (plugins-test:scenario "unresolved")])
    (plugins-test:write-scenario-init! home `((source checked (git ,url) (commit ,c1)) (import (kernel)) (use-plugin zeta) (import (omega))))
    (let-values ([(status output errors) (plugins-test:run-scenario home '("--install"))])
      (check-equal? 1 status)
      (check (plugins-test:contains? output "plugin zeta cannot be installed: no source holds zeta"))
      (check (plugins-test:contains? output "module (omega) does not compile")))))

(test "the check of an update after which a plugin the configuration imports has no source fails, and writes nothing"
  (let ([home (plugins-test:scenario "gone")]
        [r1 (plugins-test:commit! "moving-out" (list (plugins-test:plugin-file "eta" '((define (who) "e1")))))])
    (let ([moving (plugins-test:remote-url "moving-out")])
      (let-values ([(status result errors)
                    (plugins-test:start-scenario home `((source moving (git ,moving) (commit ,r1)) (import (kernel) (eta))) '((eta:who)))])
        (check-equal? '("e1") result))
      (plugins-test:commit! "moving-out" (list (cons "plugins/eta/src/eta.sls" #f) (plugins-test:plugin-file "other" '((define (who) "o")))))
      (let-values ([(status result errors)
                    (plugins-test:start-scenario home `((source moving (git ,moving) (commit ,r1)) (import (kernel) (eta)))
                      '((guard (c [#t 'refused]) (plugins:check! (plugins:plan-update-all)) 'checked)))])
        (check-equal? '(refused) result))
      (check (plugins-test:contains? (plugins-test:read-file (plugins-test:scenario-init home)) (format "(commit ~s)" r1))))))
