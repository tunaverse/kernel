#!kernel
(import (kernel) (test) (plugins-test))

(define (who-module folder name)
  (plugins-test:write-module! (string-append folder "/plugins/" (symbol->string name) "/src") (list name) '((define (who) 'here))))

(define outside (plugins-test:home-path "outside"))
(who-module outside 'beyond)

(define (home name) (plugins-test:scenario name))

(define sources
  `((source inside (local "~/work"))
    (source outside (local ,outside))
    (use-plugin cloned (git "~/repository"))
    (import (kernel) (plugins) (within) (beyond) (cloned) (mine))))

(define asked
  '((map plugins:module-source '((within) (beyond) (cloned) (mine) (plugins)))))

(define (ask home)
  (let-values ([(status result errors) (plugins-test:start-scenario home sources asked)])
    (check-equal? 0 status)
    (check-equal? "" errors)
    (car result)))

(test "what names a module's source, under which its saved data is filed, stays when the home folder moves"
  (let ([before (home "before")] [after (plugins-test:home-path "scenarios" "after")])
    (who-module (string-append before "/work") 'within)
    (plugins-test:write-module! (plugins-test:scenario-file before ".config" "example" "lib") '(mine) '((define (who) 'here)))
    (plugins-test:write-module! (string-append before "/repository/src") '(cloned) '((define (who) 'here)))
    (plugins-test:git! (string-append before "/repository") "init" "-q" "-b" "main")
    (plugins-test:git! (string-append before "/repository") "add" "-A")
    (plugins-test:git! (string-append before "/repository") "commit" "-q" "-m" "commit")
    (let ([names (ask before)])
      (check-equal? (list "~/work" outside "~/repository" 'user 'example) names)
      (rename-file before after)
      (check-equal? names (ask after)))))

(test "in a home reached through a symbolic link, a source is named with ~ whichever way its folder is written, as files:portable-path names it"
  (let ([true (home "true")] [linked (plugins-test:home-path "scenarios" "linked")])
    (who-module (string-append true "/work") 'within)
    (who-module (string-append true "/other") 'beyond)
    (system (format "ln -s ~a ~a" true linked))
    (let-values ([(status result errors)
                  (plugins-test:start-scenario linked
                    `((source given (local "~/work")) (source resolved (local ,(string-append true "/other"))) (import (kernel) (plugins) (within) (beyond)))
                    '((map plugins:module-source '((within) (beyond)))))])
      (check-equal? "" errors)
      (check-equal? '(("~/work" "~/other")) result))))

(test "Example writes under the folders the XDG variables name, and nothing under HOME"
  (let* ([home (home "elsewhere")] [given (plugins-test:home-path "given")]
         [commit (plugins-test:commit! "set" (list (plugins-test:plugin-file "alpha" '((define (who) "a1")))))])
    (define (in name) (string-append given "/" name))
    (plugins-test:write-file! (in "config/example/init.ss")
      (plugins-test:forms-text
        `((source set (git ,(plugins-test:remote-url "set")) (commit ,commit)) (import (kernel) (alpha))
          (call-with-output-file ,(in "result") (lambda (p) (write (alpha:who) p)))
          (exit))))
    (let-values ([(status output errors)
                  (plugins-test:run-scenario home '() #f
                    (list (cons "XDG_CONFIG_HOME" (in "config")) (cons "XDG_DATA_HOME" (in "data")) (cons "XDG_CACHE_HOME" (in "cache"))))])
      (check-equal? 0 status)
      (check-equal? "" errors))
    (check-equal? "a1" (call-with-input-file (in "result") read))
    (check-equal? '("tmp") (list-sort string<? (directory-list home)))))
