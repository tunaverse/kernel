#!tuna
(import (test))

(test "a #!lang/chez library in lib/ is compiled into the configuration's compiled folder with the language from Tuna's boot file"
  (check-equal? "tuna" (library-object-filename '(lang chez lang)))
  (check-equal? "Hello, Harpo!" ((eval 'greeting (environment '(hello))) "Harpo"))
  (let ([compiled (getenv "TUNA_COMPILED")])
    (check (exists (lambda (program) (file-exists? (format "~a/~a/lib/hello.so" compiled program))) (directory-list compiled)))))
