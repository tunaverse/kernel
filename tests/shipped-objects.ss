#!kernel
(import (kernel) (test) (test-runner) (start-test) (plugins process) (plugins files))

(define (home-path name) (string-append (getenv "HOME") "/" name))

(define (empty-home name)
  (let ([home (home-path name)])
    (mkdir home)
    home))

(define installed (path-parent (start-test:example)))

(define (shell . arguments)
  (let-values ([(status output) (run-program (car arguments) (cdr arguments))])
    (check-equal? 0 status)))

(define (copy-program! name)
  (let ([bin (home-path name)])
    (shell "cp" "-Rp" installed bin)
    bin))

(define (files-under folder)
  (let walk ([folder folder])
    (apply append
      (map (lambda (name)
             (let ([path (string-append folder "/" name)])
               (if (file-directory? path) (walk path) (list path))))
           (directory-list folder)))))

(define (files-with-times folder)
  (map (lambda (file)
         (let ([time (file-modification-time file)])
           (list file (time-second time) (time-nanosecond time))))
       (files-under folder)))

(define (objects bin) (files-with-times (string-append bin "/plugins-cache")))

(define help-output
  (case-lambda
    [(bin home) (help-output bin home '())]
    [(bin home flags)
     (let-values ([(status output errors)
                   (start-test:run (string-append bin "/example") home (append flags '("--help")) '())])
       (check-equal? 0 status)
       (check-equal? "" errors)
       output)]))

(define (write-file! path text)
  (call-with-output-file path (lambda (p) (put-string p text)) 'replace))

(define (string-contains? s part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length s))
         (or (string-prefix? part (substring s i (string-length s))) (loop (+ i 1))))))

(define (printing text source)
  (let* ([imports (if (string-contains? source "(import (chezscheme) (kernel program))\n") "(import (chezscheme) (kernel program))\n" "(import (chezscheme))\n")] [n (string-length imports)])
    (let find ([i 0])
      (if (string-prefix? imports (substring source i (string-length source)))
          (string-append (substring source 0 (+ i n))
            (format "(define shown (begin (display ~s) #t))\n" text)
            (substring source (+ i n) (string-length source)))
          (find (+ i 1))))))

(test "processes started at once in an empty home all start, and compile nothing"
  (let* ([home (empty-home "at-once")] [before (objects installed)]
         [runs (map (lambda (i) (start-test:start (start-test:example) home '("--help") '())) (iota 4))])
    (for-each start-test:close-input! runs)
    (for-each
      (lambda (r)
        (let-values ([(status output errors) (start-test:wait r)])
          (check-equal? 0 status)
          (check-equal? "" errors)))
      runs)
    (check-equal? '() (files-under home))
    (check-equal? before (objects installed))))

(test "an object that a killed Example left half written in the cache is not loaded"
  (let* ([home (empty-home "half-written")] [folder (string-append home "/.cache/example/library/plugins/plugins")])
    (make-folders! folder)
    (let ([whole (call-with-port (open-file-input-port (string-append installed "/plugins-cache/test-runner/test-runner.so"))
                   get-bytevector-all)])
      (call-with-port (open-file-output-port (string-append folder "/files.so"))
        (lambda (p) (put-bytevector p whole 0 (div (bytevector-length whole) 2)))))
    (help-output installed home)))

(test "a program whose folder was moved and is read-only starts, and compiles nothing"
  (let ([home (empty-home "read-only")] [bin (copy-program! "moved")])
    (shell "chmod" "-R" "a-w" bin)
    (let ([before (objects bin)])
      (help-output bin home)
      (shell "chmod" "-R" "u+w" bin)
      (check-equal? before (objects bin))
      (check-equal? '() (files-under home)))))

(test "a program whose files got their times in another order, and that cannot be written to, starts and compiles nothing"
  (let ([home (empty-home "times")] [bin (copy-program! "untimed")])
    (shell "find" (string-append bin "/plugins") "-type" "f" "-exec" "touch" "{}" "+")
    (shell "chmod" "-R" "a-w" bin)
    (let ([before (objects bin)])
      (help-output bin home)
      (check-equal? before (objects bin))
      (check-equal? '() (files-under home)))
    (shell "chmod" "-R" "u+w" bin)))

(test "start and the plugin manager are in the program: whatever its folder holds of them, it starts, and compiles and writes nothing"
  (let ([home (empty-home "whatever")] [bin (copy-program! "changed")])
    (define (starts-unchanged!)
      (shell "chmod" "-R" "a-w" bin)
      (let ([before (files-with-times bin)])
        (help-output bin home)
        (check-equal? before (files-with-times bin))
        (check-equal? '() (files-under home)))
      (shell "chmod" "-R" "u+w" bin))
    (for-each
      (lambda (file)
        (make-folders! (path-parent (string-append bin file)))
        (write-file! (string-append bin file) "another program's"))
      '("/plugins/start/src/start.sls" "/plugins/plugins/src/plugins.sls" "/plugins-cache/start/start.so" "/plugins-cache/plugins/plugins.so"))
    (starts-unchanged!)
    (shell "rm" "-r" (string-append bin "/plugins-cache"))
    (starts-unchanged!)))

(test "with no start beside the program, as in the middle of an update, it says so, ends with status 1 and makes no folder"
  (let ([home (empty-home "gone")] [bin (copy-program! "without")])
    (shell "rm" "-r" (string-append bin "/plugins") (string-append bin "/plugins-cache"))
    (let-values ([(status output errors) (start-test:run (string-append bin "/example") home '("--help") '())])
      (check-equal? 1 status)
      (check-equal? "" output)
      (check-equal? "! load-module!: not a module with irritant (start)\n" errors))
    (check-equal? '() (filter (lambda (name) (member name '("plugins" "plugins-cache"))) (directory-list bin)))
    (check-equal? '() (files-under home))))

(test "--start=FOLDER with a module that shipped plugins import leaves the program's objects alone, and two programs given it each run their own plugins and recompile nothing at a switch"
  (let* ([home (empty-home "given")] [folder (home-path "folder")] [flags (list (string-append "--start=" folder))]
         [first (copy-program! "first")] [second (copy-program! "second")] [programs (list first second)]
         [second-source (string-append second "/plugins/plugins/src/plugins/system.sls")])
    (define (prints? text output) (string-contains? output (string-append text "\n")))
    (define (program-objects) (map objects programs))
    (define (start-each!)
      (for-each
        (lambda (bin)
          (let ([output (help-output bin home flags)])
            (check (prints? "given" output))
            (check-equal? (eq? bin second) (prints? "second" output))))
        programs))
    (make-folders! (string-append folder "/plugins"))
    (write-file! (string-append folder "/plugins/files.sls")
      (printing "given\n" (read-text-file (string-append installed "/plugins/plugins/src/plugins/files.sls"))))
    (write-file! second-source (printing "second\n" (read-text-file second-source)))
    (for-each (lambda (bin) (shell "chmod" "-R" "a-w" bin)) programs)
    (let ([before (program-objects)])
      (start-each!)
      (let ([compiled (files-with-times home)])
        (start-each!)
        (check-equal? compiled (files-with-times home)))
      (check (not (prints? "given" (help-output first home))))
      (check-equal? before (program-objects)))
    (for-each (lambda (bin) (shell "chmod" "-R" "u+w" bin)) programs)))
