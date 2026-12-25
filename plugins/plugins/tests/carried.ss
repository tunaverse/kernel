#!kernel
(import (kernel) (test) (test-runner) (plugins-test) (plugins process) (plugins files))

;; Installations of this program that carry plugins of their own, made as
;; any program's folder is, by boot/build-plugins.sh.
(define installed (path-parent (car (command-line))))
(define tree (path-parent (test-runner:plugins-folder)))

(define (shell program . arguments)
  (let-values ([(status output) (run-program program arguments)])
    (unless (eqv? status 0) (errorf 'shell "~a ~s: ~a" program arguments output))
    output))

(define counted-commit
  (plugins-test:commit! "chez-counted"
    (list (cons "src/counted.sls" "(library (counted) (export counted) (import (chezscheme) (counted words)) (include \"built.ss\") (define (counted) (word built)))\n")
          (cons "src/counted/words.sls" "(library (counted words) (export word) (import (chezscheme)) (define (word x) (list 'library x)))\n")
          (cons "build.sh" "echo '(define built 1)' > src/built.ss\n"))))

(define manifest
  (plugins-test:forms-text
    `((library chez-counted (git ,(plugins-test:remote-url "chez-counted")) (commit ,counted-commit)
        (library-directories ("src" . "build/obj/src")) (build "sh" "build.sh")))))

(define (carrying! name version)
  (let ([bin (plugins-test:home-path "programs" name)])
    (define (plugin! id forms) (plugins-test:write-module! (format "~a/plugins/~a/src" bin id) (list id) forms))
    (make-folders! (path-parent bin))
    (shell "cp" "-Rp" installed bin)
    (plugin! 'base '((define (who) "carried") (define-syntax base-macro (syntax-rules () [(_) "carried macro"]))))
    (plugin! 'top `((import (base)) (define (who) (list ,version (base:who) (base:base-macro)))))
    (plugin! 'side '((define (who) "side")))
    (plugin! 'counting '((import (counted) (side)) (define (who) (cons (side:who) (counted)))))
    (plugins-test:write-file! (string-append bin "/plugins/counting/kernel.manifest") manifest)
    (shell "sh" (string-append tree "/boot/build-plugins.sh") (string-append bin "/example"))
    bin))

(define first (carrying! "first" "first"))
(define second (carrying! "second" "second"))

(define (tree-times folder)
  (map (lambda (file) (let ([t (file-modification-time file)]) (list file (time-second t) (time-nanosecond t))))
       (list-sort string<? (plugins-test:files-under folder))))

(define (compiled home)
  (filter (lambda (file) (string=? (path-extension file) "so"))
          (plugins-test:files-under (plugins-test:scenario-file home ".cache"))))

(define (compiled-names home) (list-sort string<? (map path-last (compiled home))))

(define no-programs (list (cons "PATH" (plugins-test:home-path "empty"))))
(make-folders! (plugins-test:home-path "empty"))

(define start-with
  (case-lambda
    [(bin home forms results) (start-with bin home forms results "")]
    [(bin home forms results reported) (start-with bin home forms results reported no-programs)]
    [(bin home forms results reported environment)
     (let-values ([(status result errors) (plugins-test:start-program bin home forms results environment)])
       (check-equal? 0 status)
       (check-equal? reported errors)
       result)]))

(define mine (plugins-test:home-path "mine"))
(plugins-test:write-module! (string-append mine "/plugins/base/src") '(base)
  '((define (who) "mine") (define-syntax base-macro (syntax-rules () [(_) "my macro"]))))

(define carried '((import (kernel) (top) (counting))))
(define replaced `((source mine (local ,mine)) ,@carried))
(define results '((top:who) (counting:who)))

(shell "chmod" "-R" "a-w" first)

(test "a program that cannot be written to, with no git and no other program on PATH, loads the plugins it carries and their libraries, and compiles nothing"
  (let ([home (plugins-test:scenario "carried")] [before (tree-times first)])
    (check-equal? '(("first" "carried" "carried macro") ("side" library 1)) (start-with first home carried results))
    (check-equal? '() (compiled home))
    (check-equal? before (tree-times first))
    (check-equal? #f (file-exists? (plugins-test:store-path home "libraries")))))

(test "a user's copy of a carried plugin is used by the carried plugins that import it, compiled once in the user's folder, and the program's objects serve again when it goes"
  (let ([home (plugins-test:scenario "replaced")] [before (tree-times first)])
    (check-equal? '(("first" "mine" "my macro") ("side" library 1)) (start-with first home replaced results))
    (check-equal? '("base.so" "top.so") (compiled-names home))
    (let ([times (map file-modification-time (compiled home))])
      (check-equal? '("mine" "my macro") (cdar (start-with first home replaced results)))
      (check (for-all time=? times (map file-modification-time (compiled home))))
      (check-equal? '("carried" "carried macro") (cdar (start-with first home carried results)))
      (check (for-all time=? times (map file-modification-time (compiled home)))))
    (check-equal? before (tree-times first))))

(test "a library the user replaces is compiled in the user's folder with what imports it, and the program's libraries stay as they are"
  (let ([home (plugins-test:scenario "library-replaced")] [folder (plugins-test:home-path "work" "counted")] [before (tree-times first)])
    (plugins-test:write-file! (string-append folder "/src/counted.sls")
      "(library (counted) (export counted) (import (chezscheme)) (define (counted) '(mine)))\n")
    (check-equal? '(("first" "carried" "carried macro") ("side" mine))
      (start-with first home (cons `(library chez-counted (local ,folder) (library-directories ("src" . "obj"))) carried) results
        "! library: the configuration's line for library chez-counted replaces that of plugin counting\n"))
    (check-equal? '("counted.so" "counting.so") (compiled-names home))
    (check-equal? before (tree-times first))))

(test "a copy whose files got their times in another order starts and compiles nothing"
  (let ([home (plugins-test:scenario "copied")] [copy (plugins-test:home-path "programs" "copy")])
    (shell "cp" "-Rp" first copy)
    (shell "chmod" "-R" "u+w" copy)
    (shell "find" (string-append copy "/plugins") (string-append copy "/libraries") "-type" "f" "-exec" "touch" "{}" "+")
    (shell "chmod" "-R" "a-w" copy)
    (check-equal? '(("first" "carried" "carried macro") ("side" library 1)) (start-with copy home carried results))
    (check-equal? '() (compiled home))
    (test "and a module of it that imports the user's gets the user's as it now is"
      (let ([home (plugins-test:scenario "edited")] [edited (plugins-test:home-path "edited")])
        (define (write! who)
          (plugins-test:write-module! (string-append edited "/plugins/base/src") '(base)
            `((define (who) ,who) (define-syntax base-macro (syntax-rules () [(_) ,who])))))
        (define (forms . names) `((source edited (local ,edited)) (import (kernel) ,@names)))
        (write! "old")
        (check-equal? '("old") (start-with copy home (forms '(base)) '((base:who))))
        (write! "new")
        (check-equal? '(("first" "new" "new")) (start-with copy home (forms '(top)) '((top:who))))))
    (shell "chmod" "-R" "u+w" copy)))

(test "after an update at one path, and going back, no object compiled for the other program is loaded, though its source is the older file"
  (let ([home (plugins-test:scenario "updated")] [path (plugins-test:home-path "programs" "current")])
    (define (become! bin)
      (shell "rm" "-rf" path)
      (shell "cp" "-Rp" bin path)
      (shell "chmod" "-R" "u+w" path))
    (define (who) (caar (start-with path home replaced results)))
    (become! first)
    (check-equal? "first" (who))
    (become! second)
    (check-equal? "second" (who))
    (become! first)
    (check-equal? "first" (who))))

(test "a program put at the path of a running process leaves nothing behind for the first one, once that is back"
  (let ([home (plugins-test:scenario "under")] [path (plugins-test:home-path "programs" "running")]
        [go (plugins-test:home-path "replaced")] [seen (plugins-test:home-path "seen-under")])
    (define (become! bin)
      (shell "rm" "-rf" path)
      (shell "cp" "-Rp" bin path)
      (shell "chmod" "-R" "u+w" path))
    (become! first)
    (plugins-test:write-scenario-init! home
      `((source mine (local ,mine)) (import (kernel) (base))
        (define (see! x) (call-with-output-file ,seen (lambda (p) (write x p)) 'replace))
        (see! 'started)
        (let wait ()
          (unless (file-exists? ,go)
            (suspend (lambda (resume) (fork-task (lambda (restore) (sleep (make-time 'time-duration 50000000 0)) (resume void)))))
            (wait)))
        (import (top))
        (see! (car (top:who)))
        (exit)))
    (plugins-test:start-program-in-background path home '())
    (test-runner:wait-until (lambda () (and (file-exists? seen) (string? (plugins-test:read-file seen)))))
    (become! second)
    (call-with-output-file go (lambda (p) (void)))
    (test-runner:wait-until (lambda () (equal? "\"second\"" (plugins-test:read-file seen))))
    (become! first)
    (check-equal? "first" (caar (start-with path home replaced results)))))

(test "a start with a home that cannot be written to says nothing with nothing to compile, and else once that compiled code is not kept"
  (let ([home (plugins-test:scenario "read-only")] [cache (list (cons "XDG_CACHE_HOME" "/dev/null/cache"))])
    (check-equal? '(0 (("first" "carried" "carried macro") ("side" library 1)) "")
      (call-with-values (lambda () (plugins-test:start-program first home carried results cache)) list))
    (let-values ([(status result errors) (plugins-test:start-program first home replaced results cache)])
      (check-equal? '(("first" "mine" "my macro") ("side" library 1)) result)
      (check (string-prefix? "example: compiled code cannot be kept in /dev/null/cache/example/compiled/" errors))
      (check-equal? 1 (length (filter (lambda (c) (char=? c #\newline)) (string->list errors)))))))

(test "two programs given one folder for compiled code each run their own"
  (let* ([home (plugins-test:scenario "shared")] [folder (plugins-test:home-path "shared-compiled")]
         [who (lambda (bin) (caar (start-with bin home replaced results "" (cons (cons "EXAMPLE_COMPILED" folder) no-programs))))])
    (check-equal? '("first" "second") (list (who first) (who second)))
    (check-equal? '("first" "second") (list (who first) (who second)))))

(test "example --library-directories names the folder of a library the program carries"
  (let ([home (plugins-test:scenario "listed")] [folder (plugins-test:home-path "work" "listed")])
    (plugins-test:write-module! (string-append folder "/plugins/listed/src") '(listed) '((import (counted)) (define (who) (counted))))
    (plugins-test:write-file! (string-append folder "/plugins/listed/kernel.manifest") manifest)
    (let* ([out (string-append home "/listing")]
           [status (system (format "cd ~a && env -i HOME=~a PATH=/usr/bin:/bin ~a/example --library-directories > ~a 2>/dev/null" folder home first out))]
           [listing (call-with-input-file out read)])
      (check-equal? 0 status)
      (check (member (format "~a/libraries/chez-counted/~a/src" first counted-commit) listing))
      (check (member (string-append folder "/plugins/listed/src") listing))
      (check-equal? '() (compiled home)))))

(shell "chmod" "-R" "u+w" first)
