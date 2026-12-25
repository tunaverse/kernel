#!tuna
(import (tuna) (test) (test-runner) (start-test) (plugins process) (plugins files))

(define (home-path name) (string-append (getenv "HOME") "/" name))

(define (empty-home name)
  (let ([home (home-path name)])
    (mkdir home)
    home))

(define installed (path-parent (start-test:tuna)))

(define (shell . arguments)
  (let-values ([(status output) (run-program (car arguments) (cdr arguments))])
    (check-equal? 0 status)))

(define (copy-program! name)
  (let ([bin (home-path name)])
    (shell "cp" "-Rp" installed bin)
    bin))

(define (write-file! path text)
  (call-with-output-file path (lambda (p) (put-string p text)) 'replace))

(define (ends-with-so? path)
  (let ([n (string-length path)])
    (and (fx>= n 3) (string=? (substring path (fx- n 3) n) ".so"))))

(define (find-files folder predicate)
  (if (file-directory? folder)
      (let walk ([folder folder] [found '()])
        (fold-left (lambda (found name)
                     (let ([path (string-append folder "/" name)])
                       (if (file-directory? path)
                           (walk path found)
                           (if (predicate path) (cons path found) found))))
                   found (directory-list folder)))
      '()))

(define (sample-objects root)
  (find-files root (lambda (path) (and (ends-with-so? path) (string=? (path-last path) "sample.so")))))

(define sample-text
  (string-append
    "(library (sample) (export sample-value)\n"
    "  (import (chezscheme))\n"
    "  (include \"part.ss\")\n"
    "  (define sample-value (+ 41 part)))\n"))

(define part-text "(define part 1)\n")

(define (write-sample! src-dir text part)
  (make-folders! src-dir)
  (write-file! (string-append src-dir "/sample.sls") text)
  (write-file! (string-append src-dir "/part.ss") part))

(define (program-with-sample!)
  (let* ([bin (copy-program! "with-sample")]
         [src-dir (string-append bin "/plugins/sample/src")]
         [build-home (home-path "build-sample")])
    (write-sample! src-dir sample-text part-text)
    (make-folders! (string-append build-home "/.config/tuna"))
    (write-file! (string-append build-home "/.config/tuna/init.ss") "(import (sample))\n")
    (let-values ([(status output errors)
                  (start-test:run (string-append bin "/tuna") build-home '("--install")
                    '(("TUNA_COMPILED" . #f)))])
      (check-equal? 0 status))
    (let ([cache-dir (string-append bin "/plugins-cache/sample")])
      (make-folders! cache-dir)
      (for-each
        (lambda (obj) (shell "cp" obj (string-append cache-dir "/sample.so")))
        (sample-objects build-home)))
    (shell "rm" "-rf" build-home)
    bin))

(define program (program-with-sample!))

(define compiled-root
  (or (getenv "TUNA_COMPILED")
      (string-append (getenv "HOME") "/.cache/tuna/compiled")))

(define (run-with-source! home source-folder)
  (make-folders! (string-append home "/.config/tuna"))
  (write-file! (string-append home "/.config/tuna/init.ss")
    (format "(source carried (local ~s))\n(import (sample))\n" source-folder))
  (let ([before (sample-objects compiled-root)])
    (let-values ([(status output errors)
                  (start-test:run (string-append program "/tuna") home '("--install") '())])
      (check-equal? 0 status))
    (let ([after (sample-objects compiled-root)])
      (- (length after) (length before)))))

(define (objects-compiled name text part)
  (let ([home (empty-home name)] [source (home-path (string-append name "-source"))])
    (write-sample! (string-append source "/plugins/sample/src") text part)
    (run-with-source! home source)))

(test "a plugin from a local source with the same text loads from the program's carried object"
  (check-equal? 0 (objects-compiled "same-text" sample-text part-text)))

(test "a plugin from a local source with different text is compiled"
  (check (> (objects-compiled "changed" (string-append sample-text ";; changed\n") part-text) 0)))

(test "a plugin from a local source that differs only in a file it includes is compiled"
  (check (> (objects-compiled "changed-include" sample-text "(define part 2)\n") 0)))
