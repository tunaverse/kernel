#!kernel
(import (kernel) (test) (test-runner) (start-test))

(define (home-path name) (string-append (getenv "HOME") "/" name))

(define (write-file! path text)
  (call-with-output-file path (lambda (p) (put-string p text)) 'replace))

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

(define (contains? text part)
  (let ([n (string-length text)] [m (string-length part)])
    (let loop ([i 0]) (and (<= (+ i m) n) (or (string=? (substring text i (+ i m)) part) (loop (+ i 1)))))))

(define (usage? text) (string-prefix? "Usage: example " text))

(test "--help and -h print the usage and exit, reading no configuration and writing nothing"
  (let ([home (home-path "help")])
    (test-runner:make-home! home)
    (write-file! (string-append home "/.config/example/init.ss")
      "(call-with-output-file (string-append (getenv \"HOME\") \"/seen\") (lambda (p) (write 'seen p)))\n(exit 7)\n")
    (let ([before (files-under home)])
      (for-each
        (lambda (arguments)
          (let-values ([(status output errors) (start-test:run home arguments)])
            (check-equal? 0 status)
            (check (usage? output))
            (check (contains? output "not ~/.config/example/init.ss\n"))
            (check (contains? output "EXAMPLE_STORE and EXAMPLE_COMPILED, when set"))
            (check-equal? "" errors)
            (check-equal? before (files-under home))))
        '(("--help") ("-h") ("notes.org" "--help") ("--config=other.ss" "-h"))))))

(test "in an empty home, --help writes nothing"
  (let ([home (home-path "empty")])
    (mkdir home)
    (let-values ([(status output errors) (start-test:run home '("--help"))])
      (check-equal? 0 status)
      (check (usage? output))
      (check-equal? '() (files-under home)))))

(test "--help after --test is a path for the runner, not a request for the usage"
  (let ([home (home-path "help-after-test")])
    (test-runner:make-home! home)
    (let-values ([(status output errors) (start-test:run home '("--test" "--help"))])
      (check (not (usage? output)))
      (check (not (= 0 status))))))
