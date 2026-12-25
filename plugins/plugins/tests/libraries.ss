#!kernel
(import (kernel) (test) (test-runner) (plugins) (plugins-test) (plugins-test remotes))

(define adder-commits (plugins-test/remotes:commits "chez-adder"))
(define libraries-folder (string-append (plugins:store) "/libraries"))
(define (warnings-during thunk) (map plugins-test:message (test-runner:reports-during thunk)))

(define first-reports
  (test-runner:reports-during
    (lambda ()
      (plugins-test:load-configuration!
        `((import (kernel))
          (use-plugin sum (git ,(plugins-test/remotes:url "sum")))
          (use-plugin total (git ,(plugins-test/remotes:url "total"))))))))

(test "plugins asking for one library at commits on one line of history get the one that descends from the others, built before the configuration runs and found in its own folders"
  (check-equal? '() first-reports)
  (check-equal? 3 (plugins-test:at-repl '(sum:total 1 2)))
  (check-equal? "3" (plugins-test:at-repl '(total:version)))
  (check-equal? 5 (plugins-test:at-repl '(begin (import (adder)) (adder-sum 2 3))))
  (check (file-exists? (string-append libraries-folder "/chez-adder/" (caddr adder-commits) ".built"))))

(test "a library's build runs in its folder with SCHEME set to Example's own Chez, and Chez compiles it into the configuration's compiled folder, never into the library's"
  (check-equal? (scheme-version) (plugins-test:at-repl 'adder-built-with))
  (check-equal? '() (filter (lambda (f) (plugins-test:contains? f ".so")) (plugins-test:files-under (string-append libraries-folder "/chez-adder/" (caddr adder-commits)))))
  (check (exists (lambda (f) (plugins-test:contains? f (format "/libraries/chez-adder/~a/build/obj/src/adder.so" (caddr adder-commits))))
                 (plugins-test:files-under (getenv "EXAMPLE_COMPILED")))))

(test "when no commit asked for descends from all the others the library is refused, naming the line to add, and the loaded library stays"
  (check-equal?
    (apply format "plugin odd needs library chez-adder: plugin sum asks for chez-adder at commit ~a, plugin total at commit ~a and plugin odd at commit ~a, and none descends from all the others; add (library chez-adder (commit \"...\")) to init.ss"
      (map plugins-test:short (list (car adder-commits) (caddr adder-commits) (cadr adder-commits))))
    (plugins-test:raised-message (lambda () (plugins-test:at-repl `(use-plugin odd (git ,(plugins-test/remotes:url "odd")))))))
  (check-equal? "3" (plugins-test:at-repl '(adder-version))))

(test "a line typed at the REPL wins over every plugin's, each it replaces reported, and a loaded library's new line waits for the next start"
  (check-equal? '("the REPL's line for library chez-adder replaces that of plugin sum"
                  "the REPL's line for library chez-adder replaces that of plugin total"
                  "library chez-adder is loaded, so its new line takes effect when Example starts again")
    (warnings-during (lambda () (plugins-test:at-repl `(library chez-adder (commit ,(plugins-test:short (cadr adder-commits))))))))
  (check-equal? "3" (plugins-test:at-repl '(adder-version))))

(test "a library line is data, never Chez's library form"
  (check-equal? '(library "expected an id and clauses (git url) with (commit hex), (local folder), (library-directories root ...) or (build program argument ...)")
    (guard (c [(syntax-violation? c) (list (condition-who c) (condition-message c))])
      (plugins-test:at-repl '(library chez-adder (local))))))
