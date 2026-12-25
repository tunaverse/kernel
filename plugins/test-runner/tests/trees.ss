#!kernel
(import (kernel) (test) (test-runner) (plugins process))

(define (copy! from to)
  (let-values ([(status output) (run-program "cp" (list "-R" from to))])
    (unless (eqv? status 0) (errorf 'copy! "~a" output))))

(test "a working tree checked out in a folder named plugins is still the tree for its own tests/"
  (let* ([tree (string-append (getenv "HOME") "/checkouts/plugins")] [seen (string-append (getenv "HOME") "/seen-tree")])
    (mkdir (string-append (getenv "HOME") "/checkouts"))
    (mkdir tree)
    (copy! (string-append (path-parent (test-runner:plugins-folder)) "/plugins/test-runner/tests/runner/named/tests") tree)
    (mkdir (string-append tree "/plugins"))
    (putenv "SEEN_TREE" seen)
    (check-equal? #t (test-runner:run-paths (list (string-append tree "/tests"))))
    (check-equal? (string-append tree "/plugins") (call-with-input-file seen read))))
