(import (tuna) (test) (test-runner) (plugins) (plugins-test) (plugins library-lines))

(define tree (path-parent (test-runner:plugins-folder)))

;; A system that is not this one, so the same plugins are skipped here
;; whichever system runs the test.
(define other (if (eq? plugins:system 'linux) 'macos 'linux))

(define failing
  (plugins-test:commit! "chez-failing"
    (list (cons "src/failing.sls" "(library (failing) (export failing) (import (chezscheme)) (define (failing) 'failing))\n"))))

(define systems-commit
  (plugins-test:commit! "systems"
    (list (cons "plugins/elsewhere/tuna.manifest"
                (plugins-test:forms-text
                  `((system ,other)
                    (library chez-failing (git ,(plugins-test:remote-url "chez-failing")) (commit ,failing)
                      (library-directories ("src" . "build/obj/src")) (build "false")))))
          (plugins-test:plugin-file "elsewhere" '((import (failing)) (define (setting) 'elsewhere)))
          (plugins-test:plugin-file "uses-elsewhere" '((import (elsewhere)) (call-with-output-file "uses-elsewhere-ran" (lambda (p) (write 'ran p)))))
          (cons "plugins/uses-elsewhere/tests/uses-elsewhere.ss" "(import (elsewhere))\n")
          (cons "plugins/here/tuna.manifest" (plugins-test:forms-text `((system ,plugins:system))))
          (plugins-test:plugin-file "here" '((define (who) 'here)))
          (cons "plugins/here/tests/uses-here.ss" "(import (here))\n"))))

(define (systems-source) `(source systems (git ,(plugins-test:remote-url "systems"))))

(define test-file (string-append (plugins-test:remote-folder "systems") "/plugins/uses-elsewhere/tests/uses-elsewhere.ss"))

(define home (plugins-test:scenario "systems"))

(plugins-test:write-file! (plugins-test:scenario-file home ".config" "tuna" "lib" "x.sls")
  (plugins-test:module-text '((import (elsewhere)) (define (y) 'x))))

(define configuration
  `((source tuna (local ,tree))
    ,(systems-source)
    (import (tuna))
    (define clause-ran #f)
    (use-plugin elsewhere (config (set! clause-ran #t)))
    (use-plugin uses-elsewhere)
    (use-plugin here)
    (import (x))
    (elsewhere:setting)))

(define-values (status result errors)
  (plugins-test:start-scenario home configuration '(clause-ran (here:who))))

(test "a plugin for another system, and what imports it, is not loaded, and a plugin for this one is"
  (check-equal? 0 status)
  (check-equal? '(#f here) result)
  (check (not (file-exists? (plugins-test:scenario-file home "uses-elsewhere-ran")))))

(test "a plugin for another system is never built, nor its libraries fetched"
  (check (not (file-exists? (plugins-test:store-path home "libraries" "chez-failing"))))
  (check (not (file-directory? (plugins-test:store-path home "plugins" "elsewhere")))))

(test "the start reports in one line the plugins for other systems, and counts what imports them"
  (check (plugins-test:contains? errors
           (format "plugins that do not work on ~a are not loaded: elsewhere; nor what imports them: 1 plugin and 1 module of lib/" plugins:system))))

(test "an import of a skipped module raises naming the plugin and the system it works on, and a form using a skipped plugin's names raises as any broken form"
  (check (plugins-test:contains? errors (format "elsewhere is not loaded on ~a: it works on ~a only" plugins:system other)))
  (check (plugins-test:contains? errors "variable elsewhere:setting is not bound")))

(test "an install for test files counts the test files skipped"
  (let-values ([(status output errors) (plugins-test:run-scenario home (list "--install" test-file))])
    (check-equal? 0 status)
    (check (plugins-test:contains? errors "nor what imports them: 1 plugin, 1 test file and 1 module of lib/"))))

(plugins-test:at-repl (systems-source))

(test "a use-plugin line at the REPL for a plugin for another system reports it and raises nothing"
  (check-equal? (list (format "elsewhere is not loaded on ~a: it works on ~a only" plugins:system other))
    (map plugins-test:message (test-runner:reports-during (lambda () (plugins-test:at-repl '(use-plugin elsewhere (config (error 'elsewhere "ran")))))))))

(test "an import of a plugin that imports a plugin for another system raises naming both"
  (check-equal? (format "uses-elsewhere is not loaded on ~a: it imports elsewhere, which works on ~a only" plugins:system other)
    (plugins-test:raised-message (lambda () (plugins-test:at-repl '(import (uses-elsewhere)))))))

(test "installing a plugin for another system raises and leaves init.ss alone"
  (let ([before (plugins-test:read-file (plugins-test:configuration-path))])
    (check-equal? (format "elsewhere is not loaded on ~a: it works on ~a only" plugins:system other)
      (plugins-test:raised-message (lambda () (plugins:install! 'elsewhere))))
    (check-equal? before (plugins-test:read-file (plugins-test:configuration-path)))))

(test "the test runner learns which plugin keeps a test file from running"
  (check-equal? 'elsewhere (plugins:skipped-by test-file #f))
  (check-equal? #f (plugins:skipped-by (string-append (plugins-test:remote-folder "systems") "/plugins/here/tests/uses-here.ss") #f)))

(test "a test file's lib/ modules are found in the lib/ folder its Tuna will have, and not in another"
  (let* ([folder (string-append (getenv "HOME") "/own-lib")]
         [lib (string-append folder "/lib")]
         [file (string-append folder "/tests/uses-own.ss")])
    (plugins-test:write-file! (string-append lib "/own/outer.sls") (plugins-test:module-text '((import (own inner)))))
    (plugins-test:write-file! (string-append lib "/own/inner.sls") (plugins-test:module-text '((import (elsewhere)))))
    (plugins-test:write-file! file "(import (own outer))\n")
    (check-equal? 'elsewhere (plugins:skipped-by file lib))
    (check-equal? #f (plugins:skipped-by file #f))
    (check-equal? #f (plugins:skipped-by file (string-append folder "/elsewhere"))))
  (check-equal? 'elsewhere (plugins:skipped-by test-file #f)))

(test "a tuna.manifest's system line names known systems, at least one, once"
  (let ([refused (lambda (text) (plugins-test:raised-message (lambda () (read-manifest "m" text))))])
    (check-equal? "m holds (system linx); a plugin's one system line names one or more of linux, macos" (refused "(system linx)\n"))
    (check-equal? "m holds (system); a plugin's one system line names one or more of linux, macos" (refused "(system)\n"))
    (check-equal? "m holds (system macos); a plugin's one system line names one or more of linux, macos"
      (refused "(system linux)\n(system macos)\n")))
  (let-values ([(lines systems) (read-manifest "m" "(system linux macos)\n")])
    (check-equal? '() lines)
    (check-equal? '(linux macos) systems))
  (let-values ([(lines systems) (read-manifest "m" #f)])
    (check-equal? '(() #f) (list lines systems))))

(test "a plugin with no system line runs everywhere, and one with a line only where it names"
  (check (runs-on? #f 'macos))
  (check (runs-on? '(linux macos) 'macos))
  (check (not (runs-on? '(linux) 'macos))))

(test "the plugins whose own code works on Linux only say so, and no other plugin names a system"
  (let ([plugins (string-append tree "/plugins")])
    (check-equal? '(ansi-colors file-watch files machine markdown processes search sensors server system-processes terminal treesit voice)
      (sort (lambda (a b) (string<? (symbol->string a) (symbol->string b)))
        (filter (lambda (name)
                  (let ([file (format "~a/~a/tuna.manifest" plugins name)])
                    (let-values ([(lines systems) (read-manifest file (and (file-exists? file) (plugins-test:read-file file)))])
                      (not (runs-on? systems 'macos)))))
                (map string->symbol (filter (lambda (entry) (file-directory? (string-append plugins "/" entry)))
                                            (directory-list plugins))))))))

(test "the test runner runs no test file that imports a plugin for another system, and counts them at the end"
  (let ([remote (plugins-test:remote-folder "systems")])
    (let-values ([(status output errors)
                  (plugins-test:run-scenario (plugins-test:scenario "systems-runner")
                    (list "--test" (string-append remote "/plugins/uses-elsewhere") (string-append remote "/plugins/here")))])
      (check-equal? 0 status)
      (check (plugins-test:contains? output "/plugins/here/tests/uses-here.ss"))
      (check (not (plugins-test:contains? output "uses-elsewhere.ss")))
      (check (plugins-test:contains? output (format "1 test file not run: it imports plugins that do not work on ~a" plugins:system))))))

(test "a start reads a built plugin's system line from its folder, so it runs no git for it"
  (let ([home (plugins-test:scenario "systems-warm")] [bin (plugins-test:logging-git (plugins-test:home-path "systems-git"))]
        [forms `((source systems (git ,(plugins-test:remote-url "systems")) (commit ,systems-commit)) (import (tuna)) (use-plugin here))])
    (let-values ([(status result errors) (plugins-test:start-scenario home forms '((here:who)))])
      (check-equal? '(here) result))
    (let-values ([(status result errors)
                  (plugins-test:start-scenario home forms '((here:who)) #f (list (cons "PATH" (string-append bin ":" (getenv "PATH")))))])
      (check-equal? '(here) result)
      (check-equal? '()
        (filter (lambda (line) (plugins-test:contains? line "cat-file"))
                (if (file-exists? (string-append bin "/log"))
                    (let ([p (open-input-string (plugins-test:read-file (string-append bin "/log")))])
                      (let loop () (let ([l (get-line p)]) (if (eof-object? l) '() (cons l (loop))))))
                    '()))))))
