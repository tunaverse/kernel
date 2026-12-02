(import (tuna) (test) (test-runner) (plugins-test) (plugins process))

;; tuna --version names the commit the program was built from, which the
;; working tree's repository holds; a copy of that repository gains a
;; plugin commit, then one that changes the program's own files, then
;; another plugin commit.
(define program
  (let-values ([(status output) (run-program (car (command-line)) '("--version"))])
    (let* ([version (plugins-test:string-trim (substring output 5 (string-length output)))]
           [n (string-length version)])
      (if (and (> n 6) (string=? (substring version (- n 6) n) "-dirty")) (substring version 0 (- n 6)) version))))

(define tree (path-parent (test-runner:plugins-folder)))

(plugins-test:git! (plugins-test:home-path) "clone" "--quiet" "--no-checkout" tree (plugins-test:remote-folder "prog"))
(plugins-test:git! (plugins-test:remote-folder "prog") "checkout" "--quiet" "-b" "main" program)

(define before-change (plugins-test:commit! "prog" '(("plugins/zeta/src/zeta.sls" . "#!tuna\n(define (who) 1)\n"))))
(define change (plugins-test:commit! "prog" '(("src/tuna/extra.ss" . ";; a change to the program\n"))))
(define after-change (plugins-test:commit! "prog" '(("plugins/zeta/src/zeta.sls" . "#!tuna\n(define (who) 2)\n"))))

(define url (plugins-test:remote-url "prog"))

(test "update all stops a line of the program's repository at the commit before the first that changes the program's own files, and lists it"
  (let ([home (plugins-test:scenario "bounded")])
    (let-values ([(status result errors)
                  (plugins-test:start-scenario home
                    `((source prog (git ,url) (commit ,program)) (import (tuna))
                      (define plan (plugins:plan-update-all)))
                    '((plugins:plan-changes plan) (plugins:plan-held plan)))])
      (check-equal? 0 status)
      (check-equal? "" errors)
      (check-equal? `((,(format "source prog: ~a" (substring before-change 0 8))) (prog)) result))))

(test "a line of the program's repository at a commit whose program files differ from the program's is reported at start"
  (let ([home (plugins-test:scenario "ahead")])
    (let-values ([(status result errors)
                  (plugins-test:start-scenario home `((source prog (git ,url) (commit ,after-change)) (import (tuna))) '())])
      (check-equal? 0 status)
      (check (plugins-test:contains? errors (format "source prog is at ~a, where the program's own files differ from this Tuna's" (substring after-change 0 8))))
      (check (plugins-test:contains? errors "run install.sh")))
    (let-values ([(status result errors)
                  (plugins-test:start-scenario home `((source prog (git ,url) (commit ,before-change)) (import (tuna))) '())])
      (check-equal? "" errors))))

(test "tuna --update moves every line of the program's repository to the program's commit, keeping its (pin), and names no source"
  (let ([home (plugins-test:scenario "moved")]
        [earlier (plugins-test:git! (plugins-test:remote-folder "prog") "rev-parse" (string-append program "^"))])
    (plugins-test:write-scenario-init! home
      `((source mine (git ,url) (commit ,earlier) (pin)) (import (tuna)) (use-plugin zeta (commit ,before-change))))
    (let-values ([(status output errors) (plugins-test:run-scenario home '("--update"))])
      (check-equal? 0 status))
    (let ([forms (plugins-test:scenario-forms home)])
      (check (member `(source mine (git ,url) (commit ,(plugins-test:git! (plugins-test:remote-folder "prog") "rev-parse" program)) (pin)) forms))
      (check (member `(use-plugin zeta (commit ,before-change)) forms)))))
