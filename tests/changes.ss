(import (tuna) (test) (plugins))

(define (write-file! path text)
  (let make ([folder (path-parent path)])
    (unless (file-directory? folder) (make (path-parent folder)) (mkdir folder)))
  (call-with-output-file path (lambda (p) (put-string p text)) 'replace))

(define (install-local! name text)
  (let ([folder (format "~a/plugins/~a" (getenv "HOME") name)])
    (write-file! (format "~a/src/~a.sls" folder name) text)
    (plugins:install! `(use-plugin ,(string->symbol name) (local ,folder)))))

(install-local! "spell"
  "#!tuna\n(define (language) \"en\")\n(define (dictionary-path) (string-append \"/usr/share/dict/\" (language)))\n")
(install-local! "prog" "#!tuna\n(import (spell))\n(override-set! spell:language (lambda () \"prog\"))\n")
(install-local! "prog2" "#!tuna\n(import (spell) (groucho words))\n(override-set! spell:language (lambda () \"prog2\"))\n")

(import (spell) (saver))

(define first '(changes first))
(define second '(changes second))

(define (changes-of p) (map (lambda (c) (list (car c) (cadr c))) (definition-changes p)))

(define (announce save! path) (string-append "<" (save! path) ">"))

(test "a top-level definition of a module's name overrides it, and a later override replaces it, whoever set either"
  (call-as-owner first (lambda () (eval '(define spell:dictionary-path (lambda () "/home/groucho/words")) (interaction-environment))))
  (check-equal? '(((changes first) override) ((spell) define)) (changes-of spell:dictionary-path))
  (check-equal? "/home/groucho/words" (spell:dictionary-path))
  (call-as-owner second (lambda () (eval '(define spell:dictionary-path (lambda () "/usr/share/dict/words")) (interaction-environment))))
  (check-equal? "/usr/share/dict/words" (spell:dictionary-path))
  (check-equal? '(((changes second) override) ((spell) define)) (changes-of spell:dictionary-path)))

(test "module-definitions lists the procedures a module defines, with the procedures that stand for them"
  (check-equal? '(spell:language spell:dictionary-path) (map car (module-definitions '(spell))))
  (check-equal? spell:language (cdr (assq 'spell:language (module-definitions '(spell)))))
  (check-equal? '() (module-definitions '(changes nothing)))
  (check-raises assertion-violation? (module-definitions 'spell)))

(test "a module's override is its own, and a module loaded later replaces it"
  (import (groucho words))
  (load-module! '(prog))
  (check-equal? "prog" (spell:language))
  (check-equal? '(((prog) override) ((spell) define)) (changes-of spell:language)))

(test "advice wraps the definition in effect, the newest outermost, and changes are listed newest first"
  (define (bracket save! path) (string-append "[" (save! path) "]"))
  (call-as-owner first (lambda () (advice-add! saver:save! announce)))
  (call-as-owner '(spell) (lambda () (advice-add! saver:save! bracket)))
  (check-equal? "[<a>]" (saver:save! "a"))
  (check-equal? '(((spell) advice) ((changes first) advice) ((saver) define)) (changes-of saver:save!)))

(test "in code run as a module, a top-level definition of its own name is its override"
  (call-as-owner '(spell) (lambda () (eval '(define spell:language (lambda () "assigned")) (interaction-environment))))
  (check-equal? '(((spell) override) ((spell) define)) (changes-of spell:language))
  (check-equal? "assigned" (spell:language)))

(test "call-as-owner refuses what is not an owner name"
  (check-raises assertion-violation? (call-as-owner "spell" (lambda () 1)))
  (check-raises assertion-violation? (call-as-owner '(spell 1) (lambda () 1)))
  (check-equal? 1 (call-as-owner '(nothere) (lambda () 1))))

(test "only the main thread makes changes"
  (define (on-thread thunk)
    (let ([result #f])
      (join-task (fork-task (lambda (restore) (set! result (guard (c [#t (condition-message c)]) (thunk))))))
      result))
  (for-each
    (lambda (thunk) (check-equal? "only the main thread changes owners and modules" (on-thread thunk)))
    (list (lambda () (call-as-owner second (lambda () (eval '(define spell:language (lambda () "thread")) (interaction-environment)))))
          (lambda () (call-as-owner second (lambda () (advice-add! saver:save! announce))))
          (lambda () (call-as-owner second (lambda () (advice-remove! saver:save! announce))))))
  (check-equal? "assigned" (spell:language)))

(test "a plugin loaded later overrides with its own"
  (load-module! '(prog2))
  (check-equal? "prog2" (spell:language))
  (check-equal? '((prog2) (spell)) (map car (changes-of spell:language))))

(test "changeable? tells a changeable procedure from any other value"
  (check-equal? '(#t #t #f #f #f) (map changeable? (list spell:language report car (lambda () 1) 'spell:language))))
