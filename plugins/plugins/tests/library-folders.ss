#!kernel
(import (kernel) (test) (plugins) (plugins-test) (plugins files) (plugins process))

(define beside (path-parent (normal-path (car (command-line)))))

(define (string-suffix? suffix s)
  (let ([n (string-length suffix)] [m (string-length s)])
    (and (<= n m) (string=? suffix (substring s (- m n) m)))))

(define (module name . forms) (plugins-test:module-text name forms))
(define (write-tree! folder . files)
  (for-each (lambda (file) (plugins-test:write-file! (string-append folder "/" (car file)) (cdr file))) files)
  folder)
(define (tree name . files) (apply write-tree! (plugins-test:home-path "trees" name) files))

(define (store home) (plugins-test:scenario-file home "store"))

(define (run-in folder home extra . arguments)
  (let ([environment (plugins-test:scenario-environment home (store home) extra)])
    (run-program-apart "/bin/sh"
      (append (list "-c" "cd \"$1\" && shift && exec env \"$@\"" "sh" folder)
        (apply append (map (lambda (entry) (list "-u" (car entry))) (remp cdr environment)))
        (map (lambda (entry) (format "~a=~a" (car entry) (cdr entry))) (filter cdr environment))
        (cons* (car (command-line)) "--library-directories" arguments)))))

(define (folders output)
  (let ([p (open-string-input-port output)])
    (let* ([form (read p)] [end (read p)])
      (check (eof-object? end))
      (check-equal? 'library-directories (car form))
      (cdr form))))

(define (listed folder home . arguments)
  (let-values ([(status output errors) (apply run-in folder home '() arguments)])
    (check-equal? '(0 "") (list status errors))
    (folders output)))

(define (check-in-order expected listed)
  (check-equal? expected (filter (lambda (folder) (member folder expected)) listed)))

(define sums (plugins-test:commit! "chez-sums" (list (cons "src/sums.sls" "(library (sums) (export x) (import (chezscheme)) (define x 1))\n"))))
(define sums-line `(library chez-sums (git ,(plugins-test:remote-url "chez-sums")) (commit ,sums) (library-directories "src")))
(define distant
  (plugins-test:commit! "distant"
    (list (plugins-test:plugin-file "gamma" '((import (sums))))
          (cons "plugins/gamma/kernel.manifest" (plugins-test:forms-text (list sums-line)))
          (cons "plugins/gamma/tests/lib/gamma-test.sls" (module 'gamma-test '(define x 1)))
          (plugins-test:plugin-file "alpha" '((define x 'distant))))))
(define distant-url (plugins-test:remote-url "distant"))
(define distant-source `(source distant (git ,distant-url) (commit ,distant)))

(define checkout
  (tree "checkout"
    (cons "plugins/alpha/src/alpha.sls" (module 'alpha '(import (gamma))))
    (cons "plugins/alpha/tests/lib/alpha-test.sls" (module 'alpha-test '(define x 1)))
    (cons "plugins/beta/src/beta.sls" (module 'beta '(define x 1)))))

;; Copied from the run's store, so nothing is fetched from outside.
(define home
  (let ([home (plugins-test:scenario "installed")])
    (make-folders! (string-append (store home) "/libraries"))
    (for-each
      (lambda (library) (run-program "cp" (list "-R" (format "~a/libraries/~a" (plugins:store) library) (string-append (store home) "/libraries/"))))
      '("chez-test" "chez-property" "chez-process"))
    home))
;; The kernel's source, as a test run and a listing add it.
(define configuration `((source checkout (local ,checkout)) ,distant-source ,(plugins:kernel-source) (import (kernel)) (use-plugin alpha (source checkout)) (use-plugin beta)))
(define-values (status running errors)
  (plugins-test:start-scenario home configuration '((map car (library-directories))) (store home) '(("EXAMPLE_TESTS" . "1"))))

(test "a folder of plugins prints the folders a process that runs its tests uses, in the same order, after the kernel's source"
  (check-equal? '(0 "") (list status errors))
  (let ([listed (listed checkout home)])
    (check-equal? (string-append beside "/source") (car listed))
    (check-in-order (car running) listed)))

(test "a folder's plugins win over a source, and over a use-plugin line naming a commit or another folder"
  (let ([elsewhere (tree "elsewhere" (cons "src/alpha.sls" (module 'alpha '(define x 1))))])
    (for-each
      (lambda (line)
        (plugins-test:write-scenario-init! home `(,distant-source (import (kernel)) ,line))
        (check-equal? (list (string-append checkout "/plugins/alpha/src"))
          (filter (lambda (folder) (or (string-suffix? "/alpha/src" folder) (plugins-test:contains? folder "/plugins/alpha/") (string-prefix? elsewhere folder)))
            (remp (lambda (folder) (string-suffix? "/tests/lib" folder)) (listed checkout home)))))
      `((use-plugin alpha) (use-plugin alpha (commit ,distant)) (use-plugin alpha (source distant))
        (use-plugin alpha (git ,distant-url) (commit ,distant) (dir "plugins/alpha"))
        (use-plugin alpha (local ,elsewhere))))))

(test "start in the folder replaces the program's, with its tests, and the folder's own tests/lib comes last"
  (let ([folder (tree "whole"
                  (cons "plugins/start/src/start.sls" (module 'start '(define x 1)))
                  (cons "plugins/start/tests/lib/start-test.sls" (module 'start-test '(define x 1)))
                  (cons "plugins/zeta/src/zeta.sls" (module 'zeta '(define x 1)))
                  (cons "tests/lib/own.sls" (module 'own '(define x 1))))])
    (plugins-test:write-scenario-init! home '((import (kernel))))
    (let ([listed (listed folder home)])
      (check-in-order
        (list (string-append folder "/plugins/start/src") (plugins-test:scenario-file home ".config" "example" "lib")
              (string-append folder "/plugins/zeta/src") (string-append folder "/plugins/start/tests/lib"))
        listed)
      (check-equal? (string-append folder "/tests/lib") (car (last-pair listed)))
      (check-equal? '() (filter (lambda (path) (string-prefix? (string-append beside "/plugins/start/") path)) listed)))))

(test "a single plugin's folder, whatever its name, prints it with a local plugin of the configuration in its place"
  (let ([folder (tree "my-fork-of-eta" (cons "src/eta.sls" (module 'eta '(import (theta)))))]
        [theta (tree "theta" (cons "src/theta.sls" (module 'theta '(define x 1))))])
    (plugins-test:write-scenario-init! home `((import (kernel)) (use-plugin theta (local ,theta))))
    (check-in-order (list (string-append theta "/src") (string-append folder "/src")) (listed folder home))))

(test "--config=FILE gives the configuration read, and its folder prints what it reaches"
  (let* ([folder (tree "other-configuration" (cons "lib/mine.sls" (module 'mine '(import (beta)))))]
         [file (string-append folder "/work.ss")])
    (plugins-test:write-file! file (plugins-test:forms-text `((source checkout (local ,checkout)) (import (kernel) (mine)))))
    (let ([listed (listed folder home (string-append "--config=" file))])
      (check-in-order (list (string-append folder "/lib") (string-append checkout "/plugins/beta/src")) listed)
      (check-equal? #f (member (string-append checkout "/plugins/alpha/src") listed)))))

(test "any other folder prints one line on standard error and nothing else, with status 1"
  (let ([folder (tree "chez-thing" (cons "src/thing.sls" "(library (thing) (export) (import (chezscheme)))\n") (cons "plugins/none/README.md" ""))])
    (let-values ([(status output errors) (run-in folder home '())])
      (check-equal? '(1 "") (list status output))
      (check (plugins-test:contains? errors (string-append folder " holds no plugin and no init.ss\n")))
      (check-equal? 1 (length (filter (lambda (c) (char=? c #\newline)) (string->list errors)))))))

(define (writes-when-run name) `(call-with-output-file ,(plugins-test:home-path "ran" name) (lambda (p) (write 'ran p))))

(test "nothing is fetched, built, run, locked or written outside the cache, and what is not installed is named"
  (let* ([home (plugins-test:scenario "bare")]
         [bin (plugins-test:logging-git (plugins-test:home-path "read-git"))]
         [clone (string-append (store home) "/repositories/file" (substring distant-url 7 (string-length distant-url)) ".git")]
         [folder (tree "unbuilt"
                   (cons "plugins/iota/src/iota.sls" (module 'iota '(import (gamma)) (writes-when-run "body")))
                   (cons "plugins/iota/build.ss" (plugins-test:forms-text (list (writes-when-run "build"))))
                   (cons "plugins/iota/kernel.manifest" (plugins-test:forms-text (list sums-line)))
                   (cons "plugins/kappa/src/kappa.sls" (module 'kappa '(define x 1)))
                   (cons "plugins/kappa/kernel.manifest" "(library"))]
         [kept (lambda ()
                 (map (lambda (file) (cons file (call-with-port (open-file-input-port file) get-bytevector-all)))
                   (sort string<?
                     (append (plugins-test:files-under folder)
                             (remp (lambda (file) (plugins-test:contains? file "/.cache/")) (plugins-test:files-under home))))))])
    (make-folders! (plugins-test:home-path "ran"))
    (make-folders! (path-parent clone))
    (run-program "git" (list "clone" "-q" "--bare" distant-url clone))
    (plugins-test:write-scenario-init! home
      `(,distant-source (import (kernel)) ,(writes-when-run "configuration")
        (use-plugin mu (git "file:///nowhere"))
        (use-plugin iota (git "file:///nowhere"))
        (use-plugin nu (commit ,(make-string 40 #\a)))))
    (let ([before (kept)])
      (let-values ([(status output errors)
                    (run-in folder home (list (cons "PATH" (string-append bin ":" (getenv "PATH")))))])
        (check-equal? 0 status)
        (check-equal? before (kept))
        (check-equal? '() (directory-list (plugins-test:home-path "ran")))
        (check-equal? #f (plugins-test:contains? (plugins-test:read-file (string-append bin "/log")) "fetch"))
        (check-equal? #f (plugins-test:contains? (plugins-test:read-file (string-append bin "/log")) "clone"))
        (check (member (string-append folder "/plugins/iota/src") (folders output)))
        (for-each (lambda (text) (check (plugins-test:contains? errors (string-append "left out: " text "\n"))))
          (list "file:///nowhere is not installed; example --install installs it"
                (format "commit ~a is not installed; example --install installs it" (make-string 40 #\a))
                "plugin gamma is not installed; example --install installs it"
                (format "~a at ~a is not installed; example --install installs it" (plugins-test:remote-url "chez-sums") sums)
                (format "~a/plugins/kappa/kernel.manifest cannot be read" folder)))))))

(test "with no folder, the folders are the kernel's source and those this process searches"
  (check-equal? (cons (string-append beside "/source") (map car (library-directories))) (plugins:library-folders)))

(test "a process that has read a configuration lists no folders"
  (check (plugins-test:contains? (plugins-test:raised-message (lambda () (plugins:library-folders checkout))) "a configuration has been read")))
