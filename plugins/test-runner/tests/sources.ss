#!tuna
(import (tuna) (test) (test-runner) (plugins))

(define (forms file)
  (map (lambda (form) (if (annotation? form) (annotation-stripped form) form)) (plugins:file-forms file)))

(test "a test file's Tuna takes every plugin from the working tree the file is in, through a local source"
  (check (member `(source working-tree (local ,(path-parent (test-runner:plugins-folder)))) (forms (plugins:configuration-file))))
  (check-equal? (path-parent (test-runner:plugins-folder)) (plugins:module-source '(test-runner))))

(test "every test file's Tuna, and every Tuna a test starts, shares the run's store and compiled folder and finds test modules"
  (check-equal? (getenv "TUNA_STORE") (plugins:store))
  (check (string? (getenv "TUNA_COMPILED")))
  (let ([environment (test-runner:home-environment (string-append (getenv "HOME") "/child"))])
    (check-equal? (getenv "TUNA_STORE") (cdr (assoc "TUNA_STORE" environment)))
    (check-equal? (getenv "TUNA_COMPILED") (cdr (assoc "TUNA_COMPILED" environment)))
    (check-equal? "1" (cdr (assoc "TUNA_TESTS" environment)))))

(test "in a test run each plugin gives its tests/lib for its test modules, and its tests/tuna.manifest for the libraries its tests name"
  (check (exists (lambda (root) (string=? (car root) (string-append (test-runner:plugins-folder) "/test-runner/tests/lib")))
                 (library-directories)))
  (check (exists (lambda (root) (let ([s (car root)]) (and (>= (string-length s) 4) (string=? "/src" (substring s (- (string-length s) 4) (string-length s)))
                                                          (exists (lambda (i) (string=? (substring s i (+ i 10)) "chez-test/")) (iota (- (string-length s) 10))))))
                 (library-directories))))
