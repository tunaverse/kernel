(import (tuna) (test) (test-runner) (processes) (fixtures))

(define tuna (car (command-line)))

(define (run-tuna home arguments)
  (let-values ([(status output errors)
                (processes:run "timeout" (cons* "60" tuna arguments) #f
                  (processes:options [directory home] [environment (test-runner:home-environment home)]
                                     [separate-stderr #t]))])
    (values status (utf8->string output) (utf8->string errors))))

(define (files-under folder)
  (let walk ([folder folder])
    (apply append
      (map (lambda (name)
             (let ([path (string-append folder "/" name)])
               (if (file-directory? path) (cons path (walk path)) (list path))))
           (directory-list folder)))))

(define (string-prefix? prefix s)
  (let ([n (string-length prefix)])
    (and (<= n (string-length s)) (string=? prefix (substring s 0 n)))))

(define (usage? text) (string-prefix? "Usage: tuna " text))

(test "--help and -h print the usage and exit, reading no configuration and writing nothing"
  (let ([home (fixtures:home-path "help")])
    (test-runner:make-home! home)
    (fixtures:write-file! (string-append home "/.config/tuna/init.ss")
      "(call-with-output-file (string-append (getenv \"HOME\") \"/seen\") (lambda (p) (write 'seen p)))\n(exit 7)\n")
    (let ([before (files-under home)])
      (for-each
        (lambda (arguments)
          (let-values ([(status output errors) (run-tuna home arguments)])
            (check-equal? 0 status)
            (check (usage? output))
            (check-equal? "" errors)
            (check-equal? before (files-under home))))
        '(("--help") ("-h") ("notes.org" "--help") ("--config=other.ss" "-h"))))))

(test "in an empty home, --help writes nothing but start's own compiled modules"
  (let ([home (fixtures:home-path "empty")])
    (mkdir home)
    (let-values ([(status output errors) (run-tuna home '("--help"))])
      (check-equal? 0 status)
      (check (usage? output))
      (check-equal? '()
        (remp (lambda (path)
                (or (member path (map (lambda (p) (string-append home p)) '("/.cache" "/.cache/tuna" "/.cache/tuna/start")))
                    (string-prefix? (string-append home "/.cache/tuna/start/") path)))
              (files-under home))))))

(test "--help after --test is a path for the runner, not a request for the usage"
  (let ([home (fixtures:home-path "help-after-test")])
    (test-runner:make-home! home)
    (let-values ([(status output errors) (run-tuna home '("--test" "--help"))])
      (check (not (usage? output)))
      (check (not (= 0 status))))))
