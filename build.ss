(define object-root "build/obj")
(load "boot/library-roots.ss")
(define source-roots (cons "src" library-roots))
(library-directories
  (map (lambda (root) (cons root (string-append object-root "/" root)))
       source-roots))
(compile-imported-libraries #t)
(optimize-level 2)
;; Keeps the frame of a failing call, so a backtrace points at the call.
(debug-level 2)
;; Without inspector information a procedure that the program's libraries make,
;; such as the one a changeable definition's name gives, prints with no
;; position in the program's source; a module's procedures keep their own.
(generate-inspector-information #f)
(compile-file-message #f)

(define compiled 0)
(define problems 0)

(define (report c)
  (set! problems (+ problems 1))
  (display-condition c (console-error-port))
  (newline (console-error-port)))

;; Chez runs its source optimizer twice by default, so one warning can be
;; raised twice; report each distinct message once.
(define seen-warnings (make-hashtable string-hash string=?))

;; An object compiled with a warning is still written; deleting it makes
;; the next build compile it again and fail again until the source is fixed.
(define (compiling src obj compile)
  (set! compiled (+ compiled 1))
  (printf "compiling ~a\n" src)
  (let ([problems-before problems] [finished? #f])
    (dynamic-wind
      void
      (lambda () (compile src obj) (set! finished? #t))
      (lambda ()
        (unless (and finished? (= problems problems-before))
          (when (file-exists? obj) (delete-file obj)))))))

(compile-library-handler (lambda (src obj) (compiling src obj compile-library)))
(compile-program-handler (lambda (src obj) (compiling src obj compile-program)))

;; Chez reports wrong argument counts only as warnings, so warnings fail
;; the build. A guard would stop the compile at the first warning;
;; returning from the handler lets it continue and report every warning.
(define (with-warnings-as-errors thunk)
  (guard (c [#t (report c)])
    (with-exception-handler
      (lambda (c)
        (if (warning? c)
            (let ([text (call-with-string-output-port
                          (lambda (p) (display-condition c p)))])
              (unless (hashtable-ref seen-warnings text #f)
                (hashtable-set! seen-warnings text #t)
                (report c)))
            (raise-continuable c)))
      thunk)))

(define (ensure-parent-directory file)
  (let loop ([d (path-parent file)])
    (unless (or (string=? d "") (file-directory? d))
      (loop (path-parent d))
      (mkdir d))))

(define (find-files dir extension)
  (if (file-directory? dir)
      (let walk ([dir dir])
        (apply append
          (map (lambda (f)
                 (let ([p (string-append dir "/" f)])
                   (cond
                     [(file-directory? p) (walk p)]
                     [(equal? (path-extension p) extension) (list p)]
                     [else '()])))
               (sort string<? (directory-list dir)))))
      '()))

(define (object-file src)
  (string-append object-root "/" (path-root src) ".so"))

;; An import adds a library's own directory to source-directories, so its
;; included files resolve; a library compiled here directly needs the same.
(define (build-each maybe-compile sources)
  (for-each
    (lambda (src)
      (let ([obj (object-file src)])
        (ensure-parent-directory obj)
        (parameterize ([source-directories (cons (path-parent src) (source-directories))])
          (with-warnings-as-errors (lambda () (maybe-compile src obj))))))
    sources))

;; Written only when it changes: a newer include makes Chez compile the
;; library again, and everything that imports it. Tags are left out, so
;; the version is always a commit, whatever a release is named.
(define (write-fact! file datum)
  (unless (and (file-exists? file) (equal? datum (call-with-input-file file read)))
    (call-with-output-file file (lambda (p) (write datum p) (newline p)) 'replace)))

;; The first line git prints and what it says instead, each #f for none.
(define (git arguments)
  (let-values ([(to from errors pid)
                (open-process-ports (string-append "git " arguments) (buffer-mode block) (native-transcoder))])
    (close-port to)
    (let* ([line (get-line from)] [said (get-string-all errors)])
      (close-port from)
      (close-port errors)
      (values (and (string? line) (not (string=? line "")) line) (and (string? said) said)))))

(define (program-commit)
  (let-values ([(line said) (git (string-append "-C '" (getenv "PROGRAM") "' describe --always --dirty --exclude='*'"))])
    (or line (errorf 'build "git describe gave no version: ~a" (or said "")))))

;; The kernel's address and commit, and the plugins it holds, for a program
;; whose configuration has no source with them: only here is it known where
;; this kernel came from.
(define (kernel-facts)
  (define (first-of arguments) (let-values ([(line said) (git arguments)]) line))
  (define (without-git address)
    (let ([n (and address (string-length address))])
      (if (and n (> n 4) (string=? ".git" (substring address (- n 4) n))) (substring address 0 (- n 4)) address)))
  (list (without-git (first-of "config --get remote.origin.url")) (first-of "rev-parse HEAD")
    (map string->symbol
      (filter (lambda (name) (file-exists? (format "plugins/~a/src/~a.sls" name name))) (sort string<? (directory-list "plugins"))))))

(write-fact! "src/kernel/program.txt" (list 'quote (list (getenv "NAME") (getenv "TITLE"))))
(write-fact! "src/kernel/origin.txt" (list 'quote (kernel-facts)))
;; Not version.ss: Chez looks for a library in a .ss file before a .sls,
;; so it would take that file for (kernel version).
(write-fact! "src/kernel/version.txt" (program-commit))

(build-each maybe-compile-library
  (apply append (map (lambda (root) (find-files root "sls")) source-roots)))

(printf "build: ~a compiled, ~a problems\n" compiled problems)
(exit (if (= problems 0) 0 1))
