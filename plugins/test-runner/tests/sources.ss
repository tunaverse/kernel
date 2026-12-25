#!kernel
(import (kernel) (test) (test-runner) (plugins) (hooks))

(define (forms file)
  (map (lambda (form) (if (annotation? form) (annotation-stripped form) form)) (plugins:file-forms file)))

(test "a test file's Example takes every plugin from the working tree the file is in, through a local source"
  (check (member `(source working-tree (local ,(path-parent (test-runner:plugins-folder)))) (forms (plugins:configuration-file))))
  (check-equal? (path-parent (test-runner:plugins-folder)) (plugins:module-source '(hooks)))
  (check-equal? 'example (plugins:module-source '(test-runner))))

(test "every test file's process, and every process a test starts, shares the run's store and compiled folder and finds test modules"
  (check-equal? (getenv "EXAMPLE_STORE") (plugins:store))
  (check (string? (getenv "EXAMPLE_COMPILED")))
  (let ([environment (test-runner:home-environment (string-append (getenv "HOME") "/child"))])
    (check-equal? (getenv "EXAMPLE_STORE") (cdr (assoc "EXAMPLE_STORE" environment)))
    (check-equal? (getenv "EXAMPLE_COMPILED") (cdr (assoc "EXAMPLE_COMPILED" environment)))
    (check-equal? "1" (cdr (assoc "EXAMPLE_TESTS" environment)))))

(test "in a test run each plugin gives its tests/lib for its test modules, and its tests/kernel.manifest for the libraries its tests name"
  (check (exists (lambda (root) (string=? (car root) (string-append (test-runner:plugins-folder) "/test-runner/tests/lib")))
                 (library-directories)))
  (check (exists (lambda (root) (let ([s (car root)]) (and (>= (string-length s) 4) (string=? "/src" (substring s (- (string-length s) 4) (string-length s)))
                                                          (exists (lambda (i) (string=? (substring s i (+ i 10)) "chez-test/")) (iota (- (string-length s) 10))))))
                 (library-directories))))
