#!tuna
(import (tuna) (test) (test-runner) (plugins-test))

(define root (plugins-test:remote-folder "affected"))

(define main
  (plugins-test:commit! "affected"
    (list (plugins-test:plugin-file "low" '((define (v) 1)))
          (cons "plugins/low/tests/low.ss" "(import (low))\n")
          (cons "plugins/low/tests/lib/low-test.sls" (plugins-test:module-text 'low-test '((define (helper) 1))))
          (plugins-test:plugin-file "mid" '((import (low)) (define (v) (low:v))))
          (cons "plugins/mid/tests/mid.ss" "(import (mid))\n")
          (plugins-test:plugin-file "top" '((import (mid)) (define (v) (mid:v))))
          (cons "plugins/top/tests/top.ss" "(import (top))\n")
          (plugins-test:plugin-file "helped" '((define (v) 1)))
          (cons "plugins/helped/tests/helped.ss" "(import (low-test))\n")
          (plugins-test:plugin-file "launcher" '((define (v) 1)))
          (cons "plugins/launcher/tests/launcher.ss" "(import (launcher))\n")
          (cons "plugins/launcher/tests/restart/init.ss" "(use-plugin top)\n")
          (plugins-test:plugin-file "aside" '((define (v) 1)))
          (cons "plugins/aside/tests/aside.ss" "(import (aside))\n")
          (cons "plugins/aside/notes.txt" "notes\n")
          (cons "tests/kernel.ss" "(import (tuna))\n")
          (cons "README.md" "affected\n"))))

(define plugin-paths (map (lambda (name) (string-append root "/plugins/" name)) '("aside" "helped" "launcher" "low" "mid" "top")))

(define every-path (cons (string-append root "/tests") plugin-paths))

;; Each case is a branch from main, so each change is measured alone.
(define (branch! name files)
  (plugins-test:git! root "checkout" "-q" "-f" "main")
  (plugins-test:git! root "clean" "-q" "-f" "-d")
  (plugins-test:commit! "affected" files name))

(define home (plugins-test:scenario "affected"))

;; A test file needs the test library, which the run's own store
;; already holds, so the nested run takes that store and need not fetch
;; it.
(define (run-affected base paths)
  ;; --affected runs git, whatever the plugin manager uses.
  (plugins-test:run-scenario home (cons* "--test" (string-append "--affected=" base) paths) 'shared
    (list (cons "PATH" (getenv "PATH")))))

(define (ran output)
  (let ([p (open-string-input-port output)])
    (let loop ([files '()])
      (let ([line (get-line p)])
        (cond
          [(eof-object? line) (sort string<? files)]
          [(and (> (string-length line) 3) (string=? "ok " (substring line 0 3)))
           (let find-end ([end 3])
             (if (or (= end (string-length line)) (char=? (string-ref line end) #\space))
                 (loop (cons (path-last (substring line 3 end)) files))
                 (find-end (+ end 1))))]
          [else (loop files)])))))

(define (summary selected total)
  (format "~a of ~a test files affected by main (merge base ~a)" selected total main))

(test "a change to a plugin runs the tests that reach it, through imports, NAME-test modules and the files a test launches, and every test in no plugin"
  (branch! "low-changed" (list (plugins-test:plugin-file "low" '((define (v) 2)))))
  (let-values ([(status output errors) (run-affected "main" every-path)])
    (check-equal? 0 status)
    (check-equal? '("helped.ss" "kernel.ss" "launcher.ss" "low.ss" "mid.ss" "top.ss") (ran output))
    (check (plugins-test:contains? output (string-append (summary 6 7) "\n")))))

(test "an uncommitted change counts, and runs only the tests that reach its plugin"
  (branch! "top-uncommitted" '())
  (plugins-test:write-file! (string-append root "/plugins/top/src/top.sls") (plugins-test:module-text 'top '((import (mid)) (define (v) 3))))
  (let-values ([(status output errors) (run-affected "main" every-path)])
    (check-equal? 0 status)
    (check-equal? '("kernel.ss" "launcher.ss" "top.ss") (ran output))))

(test "a file moved from one plugin to another changes both"
  (branch! "renamed" (list (cons "plugins/aside/notes.txt" #f) (cons "plugins/mid/notes.txt" "notes\n")))
  (let-values ([(status output errors) (run-affected "main" every-path)])
    (check-equal? 0 status)
    (check-equal? '("aside.ss" "kernel.ss" "launcher.ss" "mid.ss" "top.ss") (ran output))))

(test "an untracked file counts, and a changed path in no plugin runs nothing and is counted"
  (branch! "readme" (list (cons "README.md" "changed\n")))
  (plugins-test:write-file! (string-append root "/plugins/helped/new.txt") "new\n")
  (let-values ([(status output errors) (run-affected "main" every-path)])
    (check-equal? 0 status)
    (check-equal? '("helped.ss" "kernel.ss") (ran output))
    (check (plugins-test:contains? output (string-append (summary 2 7) "; 1 changed path is in no plugin\n")))))

(test "a run that selects nothing passes, having run nothing"
  (branch! "readme-only" (list (cons "README.md" "changed\n")))
  (let-values ([(status output errors) (run-affected "main" plugin-paths)])
    (check-equal? 0 status)
    (check-equal? "" errors)
    (check-equal? '() (ran output))
    (check (plugins-test:contains? output (string-append (summary 0 6) "; 1 changed path is in no plugin\n")))
    (check (plugins-test:contains? output "0 files, 0 passed, 0 failed"))))

(test "a base git cannot find fails the run with git's message, and runs nothing"
  (let-values ([(status output errors) (run-affected "no-such-base" every-path)])
    (check-equal? 1 status)
    (check-equal? '() (ran output))
    (check (plugins-test:contains? errors "git merge-base no-such-base HEAD exited with status 128"))
    (check (plugins-test:contains? errors "no-such-base"))))
