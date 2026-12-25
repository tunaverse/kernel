#!kernel
(import (kernel) (test) (plugins) (plugins-test))

(define (lib-file name) (plugins-test:home-path ".config" "example" "lib" (string-append name ".sls")))

(define (write-shared! name . lines)
  (plugins-test:write-file! (lib-file name) (format "#!kernel\n(plugin ~a)\n~{~a\n~}" name lines)))

(define (import-refusal name)
  (plugins-test:raised-message (lambda () (plugins-test:at-repl `(import (,name))))))

(plugins-test:write-lib-module! '(alone) '((define (who) 'alone)))
(plugins-test:write-file! (lib-file "between")
  "(library (between) (export between) (import (chezscheme) (prefix (alone) a:)) (define between a:alone:who))\n")
(plugins-test:write-file! (lib-file "outer")
  "(library (outer) (export outer) (import (chezscheme) (between)) (define outer between))\n")
(plugins-test:write-file! (lib-file "importing")
  "(library (importing) (export import-alone) (import (chezscheme))
     (define-syntax import-alone (lambda (x) (syntax-case x () [(k) (datum->syntax #'k '(import (alone)))]))))\n")

(define why
  (format "only Example has it, since ~a starts #!example; a plugin that takes a shared one's name must start #!kernel" (lib-file "alone")))

(define (check-refused name between)
  (let ([message (import-refusal name)])
    (check message)
    (check (plugins-test:contains? message "cannot import (alone)"))
    (check (plugins-test:contains? message (if between (format "through the library (~a): ~a" between why) (format "cannot import (alone): ~a" why))))
    (check (not (member (list name) (loaded-modules))))))

(test "a #!kernel file that imports a plugin of the program's own does not load, however it writes the import, and the error says why"
  (write-shared! "plain" "(import (alone))")
  (write-shared! "only-one" "(import (only (alone) alone:who))")
  (write-shared! "prefixed" "(import (prefix (alone) a:))")
  (write-shared! "in-begin" "(begin (import (alone)))")
  (write-shared! "in-body" "(define (f) (import (alone)) (alone:who))")
  (write-shared! "in-macro" "(import (importing))" "(import-alone)")
  (for-each (lambda (name) (check-refused name #f)) '(plain only-one prefixed in-begin in-body in-macro)))

(test "a #!kernel file is judged through ordinary libraries, by the first that leads to a program's plugin"
  (write-shared! "library-between" "(import (between))")
  (write-shared! "two-between" "(define (f) (import (outer)) (outer))")
  (check-refused 'library-between 'between)
  (check-refused 'two-between 'between))

(test "a #!kernel file cannot import the program's own library"
  (write-shared! "names-program" "(import (example))")
  (write-shared! "names-program-inside" "(define (f) (import (example)) 1)")
  (for-each
    (lambda (name) (check (plugins-test:contains? (import-refusal name) "cannot import (example): only Example has it")))
    '(names-program names-program-inside)))

(test "a #!kernel file refused once is refused again, though Chez has compiled it"
  (write-shared! "twice" "(begin (import (alone)))" "(define (f) 1)")
  (check-refused 'twice #f)
  (check (import-refusal 'twice))
  (check (not (member '(twice) (loaded-modules)))))

(test "a #!kernel file imports the kernel, the plugin manager, other #!kernel plugins and ordinary libraries, and a program's own file imports them all"
  (write-shared! "leaf" "(define (who) 'leaf)")
  (plugins-test:write-file! (lib-file "ordinary")
    "(library (ordinary) (export ordinary) (import (chezscheme) (leaf)) (define (ordinary) (leaf:who)))\n")
  (write-shared! "sharing" "(import (kernel) (plugins) (leaf) (ordinary) (rnrs lists))" "(define (who) (list (leaf:who) (ordinary)))")
  (plugins-test:write-lib-module! '(own) '((import (example) (sharing) (alone)) (define (who) (cons (alone:who) (sharing:who)))))
  (plugins-test:at-repl '(import (own)))
  (check-equal? '(alone leaf leaf) (plugins-test:at-repl '(own:who))))
