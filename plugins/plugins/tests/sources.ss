#!kernel
(import (kernel) (test) (plugins-test))

(define (who-plugin name who) (plugins-test:plugin-file name `((define (who) ,who))))

(define first-commit
  (plugins-test:commit! "first" (list (who-plugin "alpha" "first's alpha") (who-plugin "beta" "first's beta"))))
(define second-commit
  (plugins-test:commit! "second" (list (who-plugin "alpha" "second's alpha") (who-plugin "gamma" "second's gamma"))))
(define third-commit
  (plugins-test:commit! "third" (list (who-plugin "alpha" "third's alpha"))))
(define single-commit
  (plugins-test:commit! "single" (list (cons "src/delta.sls" (plugins-test:module-text 'delta '((define (who) "single's delta")))))))
(define nested-commit
  (plugins-test:commit! "nested" (list (cons "tools/epsilon/src/epsilon.sls" (plugins-test:module-text 'epsilon '((define (who) "nested epsilon")))))))

(define first (plugins-test:remote-url "first"))
(define second (plugins-test:remote-url "second"))

(define (string-split text)
  (let loop ([chars (string->list text)] [line '()] [lines '()])
    (cond
      [(null? chars) (reverse (if (null? line) lines (cons (list->string (reverse line)) lines)))]
      [(char=? (car chars) #\newline) (loop (cdr chars) '() (cons (list->string (reverse line)) lines))]
      [else (loop (cdr chars) (cons (car chars) line) lines)])))

(define (all-folders path)
  (apply append
    (map (lambda (entry)
           (let ([full (string-append path "/" entry)])
             (cons full (if (plugins-test:contains? entry ".git") '() (all-folders full)))))
         (plugins-test:folders-in path))))

(define sources `((source first (git ,first)) (source second (git ,second))))

(test "a source line counts wherever it stands, is read as data, and defines nothing"
  (let ([home (plugins-test:scenario "anywhere")])
    (let-values ([(status result errors)
                  (plugins-test:start-scenario home
                    `((import (kernel) (beta)) ,@sources)
                    '((beta:who) (top-level-bound? 'source)))])
      (check-equal? 0 status)
      (check-equal? '("first's beta" #f) result)
      (check-equal? "" errors))))

(test "a plugin is the folder plugins/NAME of a source, the top of a one-plugin repository, or the folder dir names"
  (let ([home (plugins-test:scenario "layouts")])
    (let-values ([(status result errors)
                  (plugins-test:start-scenario home
                    `(,@sources
                      (import (kernel))
                      (use-plugin beta)
                      (use-plugin delta (git ,(plugins-test:remote-url "single")))
                      (use-plugin epsilon (git ,(plugins-test:remote-url "nested")) (dir "tools/epsilon")))
                    '((beta:who) (delta:who) (epsilon:who)))])
      (check-equal? 0 status)
      (check-equal? '("first's beta" "single's delta" "nested epsilon") result)
      (check-equal? "" errors))))

(test "a plugin comes from its line's own git, else the source its line names, else the first source holding it, with one warning naming every other source holding it"
  (let ([run (lambda (name line)
               (let-values ([(status result errors)
                             (plugins-test:start-scenario (plugins-test:scenario name) `(,@sources (import (kernel)) ,line)
                               '((alpha:who) (plugins:module-source '(alpha))))])
                 (check-equal? 0 status)
                 (list result errors)))])
    (let ([found (run "first-holder" '(use-plugin alpha))])
      (check-equal? `("first's alpha" ,first) (car found))
      (check (plugins-test:contains? (cadr found) "alpha from first, also in second"))
      (check-equal? 1 (length (filter (lambda (line) (plugins-test:contains? line "also in")) (string-split (cadr found))))))
    (check-equal? `(("second's alpha" ,second) "") (run "named-source" '(use-plugin alpha (source second))))
    (let ([third (plugins-test:remote-url "third")])
      (check-equal? `(("third's alpha" ,third) "") (run "own-git" `(use-plugin alpha (git ,third) (dir "plugins/alpha")))))))

(test "a plugin only imported comes from the first source holding it, and each repository is cloned once"
  (let ([home (plugins-test:scenario "imported")])
    (let-values ([(status result errors)
                  (plugins-test:start-scenario home `(,@sources (import (kernel) (gamma) (beta))) '((gamma:who) (beta:who)))])
      (check-equal? 0 status)
      (check-equal? '("second's gamma" "first's beta") result)
      (check-equal? "" errors)
      (check-equal? '("first.git" "second.git")
        (sort string<? (map path-last (filter (lambda (path) (plugins-test:contains? (path-last path) ".git"))
                                              (all-folders (plugins-test:store-path home "repositories")))))))))

(test "a line no source holds fails at start, naming the plugin, and the rest of the configuration runs"
  (let ([home (plugins-test:scenario "missing")])
    (let-values ([(status result errors)
                  (plugins-test:start-scenario home `(,@sources (import (kernel)) (use-plugin zeta) (use-plugin beta)) '((beta:who)))])
      (check-equal? 0 status)
      (check-equal? '("first's beta") result)
      (check (plugins-test:contains? errors "no source holds zeta")))))

(test "a git source with no commit gets the commit it was installed at, which holds until a commit is written by hand"
  (let ([home (plugins-test:scenario "commits")]
        [repository (plugins-test:commit! "moving" (list (who-plugin "eta" "eta 1")))])
    (let ([url (plugins-test:remote-url "moving")])
      (let-values ([(status result errors) (plugins-test:start-scenario home `((source moving (git ,url)) (import (kernel) (eta))) '((eta:who)))])
        (check-equal? '("eta 1") result)
        (check-equal? `(source moving (git ,url) (commit ,repository)) (car (plugins-test:scenario-forms home))))
      (let ([newer (plugins-test:commit! "moving" (list (who-plugin "eta" "eta 2")))])
        (let-values ([(status result errors)
                      (plugins-test:start-scenario home `((source moving (git ,url) (commit ,repository)) (import (kernel) (eta))) '((eta:who)))])
          (check-equal? '("eta 1") result))
        (let-values ([(status result errors)
                      (plugins-test:start-scenario home `((source moving (git ,url) (commit ,(plugins-test:short newer))) (import (kernel) (eta))) '((eta:who)))])
          (check-equal? '("eta 2") result)
          (check-equal? "" errors))))))

(test "a local source is used in place, as it is on disk at each start"
  (let ([home (plugins-test:scenario "local")] [folder (plugins-test:home-path "working-tree")])
    (plugins-test:write-file! (string-append folder "/plugins/theta/src/theta.sls") (plugins-test:module-text 'theta '((define (who) "theta 1"))))
    (let-values ([(status result errors) (plugins-test:start-scenario home `((source mine (local ,folder)) (import (kernel) (theta))) '((theta:who)))])
      (check-equal? '("theta 1") result)
      (check-equal? "" errors))
    (plugins-test:write-file! (string-append folder "/plugins/theta/src/theta.sls") (plugins-test:module-text 'theta '((define (who) "theta 2"))))
    (let-values ([(status result errors) (plugins-test:start-scenario home `((source mine (local ,folder)) (import (kernel) (theta))) '((theta:who)))])
      (check-equal? '("theta 2") result)
      (check-equal? '() (plugins-test:folders-in (plugins-test:store-path home "plugins"))))))

(test "a plugin whose src/ holds a module another plugin is named for, or whose tests/lib/ holds one not named after its tests, is refused, and the other plugin loads its own"
  (let ([home (plugins-test:scenario "foreign")]
        [c (plugins-test:commit! "foreign"
             (list (who-plugin "kappa" "kappa")
                   (cons "plugins/kappa/src/lambda.sls" (plugins-test:module-text 'lambda '((define (who) "kappa's copy of lambda"))))
                   (who-plugin "lambda" "lambda's own")
                   (who-plugin "mu" "mu")
                   (cons "plugins/mu/tests/lib/lambda-test.sls" (plugins-test:module-text 'lambda-test '((define (x) 1))))))])
    (let-values ([(status result errors)
                  (plugins-test:start-scenario home
                    `((source foreign (git ,(plugins-test:remote-url "foreign")) (commit ,c)) (import (kernel) (kappa)) (import (lambda)) (import (mu)))
                    '((lambda:who) (top-level-bound? 'kappa:who) (top-level-bound? 'mu:who)))])
      (check-equal? 0 status)
      (check-equal? '("lambda's own" #f #f) result)
      (check (plugins-test:contains? errors "plugin kappa holds the module (lambda), which only plugin lambda may hold"))
      (check (plugins-test:contains? errors "plugin mu holds the module (lambda-test), which only the tests of plugin lambda may hold")))))

(test "a fork of the whole set is the source's address changed: every plugin comes from the fork, whose address its saved data is filed by"
  (let ([home (plugins-test:scenario "fork")] [fork (plugins-test:remote-folder "first-fork")])
    (plugins-test:git! (plugins-test:home-path) "clone" "--quiet" (plugins-test:remote-folder "first") fork)
    (let ([forked (plugins-test:commit! "first-fork" (list (who-plugin "beta" "the fork's beta")))])
      (let-values ([(status result errors)
                    (plugins-test:start-scenario home
                      `((source first (git ,(plugins-test:remote-url "first-fork")) (commit ,forked)) (import (kernel) (alpha) (beta)))
                      '((alpha:who) (beta:who) (plugins:module-source '(alpha))))])
        (check-equal? "" errors)
        (check-equal? `("first's alpha" "the fork's beta" ,(plugins-test:remote-url "first-fork")) result)))))
