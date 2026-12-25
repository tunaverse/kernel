#!kernel
(import (test) (plugins process) (kernel program))

(define (string-suffix? suffix s)
  (let ([n (string-length suffix)] [m (string-length s)])
    (and (<= n m) (string=? suffix (substring s (- m n) m)))))

(define (hex-digit? c) (or (char<=? #\0 c #\9) (char<=? #\a c #\f)))

(define commit
  (if (string-suffix? "-dirty" program-version)
      (substring program-version 0 (- (string-length program-version) (string-length "-dirty")))
      program-version))

(test "the version is a commit, marked dirty when the tree had changes"
  (check (>= (string-length commit) 7))
  (check (for-all hex-digit? (string->list commit))))

(test "the version names a commit of the repository Example was built in"
  (let-values ([(status output)
                (run-program "git" (list "-C" (path-parent (car (command-line))) "cat-file" "-e" (string-append commit "^{commit}")))])
    (check-equal? 0 status)))
