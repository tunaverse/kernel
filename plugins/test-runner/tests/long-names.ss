#!kernel
(import (kernel) (test) (plugins) (plugins-test) (test-runner))

(unless (eq? plugins:system 'linux) (test-runner:skip-file "only Linux limits the length of one argument"))

(define (repeated n s) (if (= n 0) "" (string-append s (repeated (- n 1) s))))

(define tree (string-append (plugins-test:home-path "tree") (repeated 14 (string-append "/" (make-string 200 #\d)))))

(define count 48)

(define (name i) (format "~a/plugins/many/tests/t~a.ss" tree i))

(plugins-test:write-file! (string-append tree "/plugins/many/src/many.sls") (plugins-test:module-text 'many '((define (one) 1))))
(for-each (lambda (i) (plugins-test:write-file! (name i) "(import (many) (test))\n(check-equal? 1 (many:one))\n")) (iota count))

(test "files whose names together are longer than one argument of a program may be are compiled first, then run"
  (check (> (apply + (map (lambda (i) (string-length (name i))) (iota count))) 131072))
  (let-values ([(status output errors)
                (plugins-test:run-scenario (plugins-test:scenario "long-names") (list "--test" (string-append tree "/plugins/many")) 'shared)])
    (check-equal? #f (plugins-test:contains? output "FAIL"))
    (check (plugins-test:contains? output (format "~a files, ~a passed, 0 failed" count count)))
    (check-equal? 0 status)))
