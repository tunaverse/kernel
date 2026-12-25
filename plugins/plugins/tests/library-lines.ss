#!kernel
(import (kernel) (test) (test-runner) (plugins) (plugins-test) (plugins-test remotes))

(define adder-commits (plugins-test/remotes:commits "chez-adder"))
(define libraries-folder (string-append (plugins:store) "/libraries"))
(define (warnings-during thunk) (map plugins-test:message (test-runner:reports-during thunk)))
(define expected-library-line
  '(library "expected an id and clauses (git url) with (commit hex), (local folder), (library-directories root ...) or (build program argument ...)"))
(define (raised-syntax form)
  (guard (c [(syntax-violation? c) (list (condition-who c) (condition-message c))]) (plugins-test:at-repl form) #f))

(define (library-text name body)
  (plugins-test:forms-text `((library ,name (export ,(car body)) (import (chezscheme)) (define (,(car body)) ,(cadr body))))))

(plugins-test:write-file! (plugins-test:home-path ".config" "example" "lib" "mine" "thing.sls") (library-text '(mine thing) '(mine-thing "from lib/")))
(plugins-test:write-file! (plugins-test:home-path "src" "mine" "mine" "thing.sls") (library-text '(mine thing) '(mine-thing "from ~/src/mine")))
(plugins-test:write-file! (plugins-test:home-path "src" "mine" "mine" "other.sls") (library-text '(mine other) '(mine-other "from ~/src/mine")))

(define first-warnings
  (warnings-during
    (lambda ()
      (plugins-test:load-configuration!
        `((import (kernel))
          (library chez-adder (commit ,(plugins-test:short (cadr adder-commits))))
          (use-plugin sum (git ,(plugins-test/remotes:url "sum")))
          (use-plugin odd (git ,(plugins-test/remotes:url "odd"))))))))

(test "the configuration's line for a library may give only a commit, taking the rest from the plugins' lines, and wins over theirs, each it replaces reported"
  (check-equal? '("the configuration's line for library chez-adder replaces that of plugin sum") first-warnings)
  (check-equal? "2" (plugins-test:at-repl '(odd:version)))
  (check-equal? 4 (plugins-test:at-repl '(sum:total 2 2))))

(test "a library from a local folder with no library-directories has the folder as its root and its objects in the configuration's compiled folder"
  (check-equal? (list (format "(mine thing) in lib/ replaces ~a" (plugins-test:home-path "src" "mine" "mine" "thing.sls")))
    (warnings-during (lambda () (plugins-test:at-repl '(library mine (local "~/src/mine"))))))
  (check-equal? "from ~/src/mine" (plugins-test:at-repl '(begin (import (mine other)) (mine-other))))
  (check (exists (lambda (f) (and (plugins-test:contains? f "/libraries/mine/local-") (plugins-test:contains? f "/mine/other.so")))
                 (plugins-test:files-under (getenv "EXAMPLE_COMPILED")))))

(test "a module in lib/ wins over a library's of the same name"
  (check-equal? "from lib/" (plugins-test:at-repl '(begin (import (mine thing)) (mine-thing)))))

(test "a library holding a module is refused, since a module's plugin is known only by a use-plugin line"
  (check-equal? "library chez-modular holds the module (modular); install it with a use-plugin line"
    (plugins-test:raised-message
      (lambda ()
        (plugins-test:at-repl `(library chez-modular (git ,(plugins-test/remotes:url "chez-modular"))
                             (commit ,(plugins-test:short (car (plugins-test/remotes:commits "chez-modular")))) (library-directories "src")))))))

(test "a library holding a library another provider holds is refused"
  (check-equal? "library chez-twin and library chez-adder both hold the library (adder)"
    (plugins-test:raised-message
      (lambda ()
        (plugins-test:at-repl `(library chez-twin (git ,(plugins-test/remotes:url "chez-twin"))
                             (commit ,(plugins-test:short (car (plugins-test/remotes:commits "chez-twin")))) (library-directories "src")))))))

(test "a refused library gives no root"
  (check (not (exists (lambda (root) (or (plugins-test:contains? (car root) "chez-twin") (plugins-test:contains? (car root) "chez-modular")))
                      (library-directories)))))

(test "a plugin's kernel.manifest holds only library lines with a git source and a commit"
  (let ([message (plugins-test:raised-message (lambda () (plugins-test:at-repl `(use-plugin broken-manifest (git ,(plugins-test/remotes:url "broken-manifest"))))))])
    (check (plugins-test:contains? message (format "~a/plugins/broken-manifest/" (plugins:store))))
    (check (plugins-test:contains? message "/kernel.manifest holds (library chez-adder (local \"/tmp\")), which is not a library line with a git source and a commit"))))

(test "a library's own kernel.manifest is never read: only a plugin's names libraries"
  (check-equal? '()
    (warnings-during
      (lambda () (plugins-test:at-repl `(use-plugin uses-manifested (git ,(plugins-test/remotes:url "uses-manifested")))))))
  (check-equal? "manifested" (plugins-test:at-repl '(uses-manifested:name))))

(test "a library line with a git source needs a commit, and one with a local folder takes none"
  (check-equal? expected-library-line (raised-syntax `(library chez-adder (git ,(plugins-test/remotes:url "chez-adder")))))
  (check-equal? expected-library-line (raised-syntax '(library mine (local "~/src/mine") (commit "98df19e")))))

;; The test run's store is shared by every test, so pruning is tested on
;; a store of its own, in store.ss.
(test "a library a removed plugin still running uses stays with it until Example restarts"
  (plugins:install! `(use-plugin uses-extra (git ,(plugins-test/remotes:url "uses-extra"))))
  (let ([extra (lambda () (filter (lambda (root) (plugins-test:contains? (car root) "/libraries/chez-extra/")) (library-directories)))])
    (check-equal? 1 (length (extra)))
    (plugins:remove! 'uses-extra)
    (check-equal? 1 (length (extra)))
    (check (file-directory? (car (car (extra)))))))

(test "a library line typed at the REPL replaces the configuration's for the session"
  (check-equal? '("the REPL's line for library chez-adder replaces that of the configuration"
                  "the REPL's line for library chez-adder replaces that of plugin sum"
                  "the REPL's line for library chez-adder replaces that of plugin odd"
                  "library chez-adder is loaded, so its new line takes effect when Example starts again")
    (warnings-during (lambda () (plugins-test:at-repl `(library chez-adder (commit ,(plugins-test:short (caddr adder-commits)))))))))

(test "library lines go only at the top level, since they are read before anything runs"
  (check-equal? '((library "a library line goes at the top level of the configuration or the REPL"))
    (map (lambda (c) (list (condition-who c) (plugins-test:message c)))
         (test-runner:reports-during
           (lambda ()
             (plugins-test:at-repl `(use-plugin sum (git ,(plugins-test/remotes:url "sum"))
                                  (config (library chez-other (commit ,(plugins-test:short (caddr adder-commits))))))))))))
