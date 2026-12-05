(import (tuna) (test) (test-runner) (plugins-test) (plugins process))

;; A copy of the repository the program was built from, whose plugins
;; commit follows a commit that changes the program's own files: no update
;; or start compares a source with the program that runs it.
(define program
  (let-values ([(status output) (run-program (car (command-line)) '("--version"))])
    (let* ([version (plugins-test:string-trim (substring output 5 (string-length output)))]
           [n (string-length version)])
      (if (and (> n 6) (string=? (substring version (- n 6) n) "-dirty")) (substring version 0 (- n 6)) version))))

(define tree (path-parent (test-runner:plugins-folder)))

(plugins-test:git! (plugins-test:home-path) "clone" "--quiet" "--no-checkout" tree (plugins-test:remote-folder "prog"))
(plugins-test:git! (plugins-test:remote-folder "prog") "checkout" "--quiet" "-B" "main" program)

(define change (plugins-test:commit! "prog" '(("src/tuna/extra.ss" . ";; a change to the program\n"))))
(define after-change (plugins-test:commit! "prog" '(("plugins/zeta/src/zeta.sls" . "#!tuna\n(define (who) 2)\n"))))

(define url (plugins-test:remote-url "prog"))

(test "an update moves a source from the program's own commit past a commit that changes the program, and a start there reports nothing"
  (let ([home (plugins-test:scenario "moved")])
    (plugins-test:write-scenario-init! home `((source prog (git ,url) (commit ,program)) (import (tuna))))
    (let-values ([(status output errors) (plugins-test:run-scenario home '("--update"))])
      (check-equal? 0 status))
    (check (member `(source prog (git ,url) (commit ,after-change)) (plugins-test:scenario-forms home)))
    (let-values ([(status result errors) (plugins-test:start-scenario home `((source prog (git ,url) (commit ,after-change)) (import (tuna) (zeta))) '((zeta:who)))])
      (check-equal? 0 status)
      (check-equal? "" errors)
      (check-equal? '(2) result))))
