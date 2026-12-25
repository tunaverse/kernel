#!kernel
(import (kernel) (test) (plugins))

(define (write-file! path text)
  (let make ([folder (path-parent path)])
    (unless (file-directory? folder) (make (path-parent folder)) (mkdir folder)))
  (call-with-output-file path (lambda (p) (put-string p text)) 'replace))

(define (at-repl form) (call-as-owner (plugins:repl-owner) (lambda () (plugins:eval-form form))))

;; A source's plugins load only when imported.
(define (install-local! name text)
  (write-file! (format "~a/mine/plugins/~a/src/~a.sls" (getenv "HOME") name name) text))

(install-local! "spell"
  "#!kernel\n(plugin spell)\n(define (language) \"en\")\n(define (dictionary-path) (string-append \"/usr/share/dict/\" (language)))\n")
(install-local! "proofing" "#!kernel\n(plugin proofing)\n(import (spell))\n(override-set! spell:language (lambda () \"proofing\"))\n")
(install-local! "proofing2" "#!kernel\n(plugin proofing2)\n(import (spell) (groucho words))\n(override-set! spell:language (lambda () \"proofing2\"))\n")

(at-repl `(source mine (local ,(string-append (getenv "HOME") "/mine"))))

(import (spell) (saver) (counter))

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
  (at-repl '(import (proofing)))
  (check-equal? "proofing" (spell:language))
  (check-equal? '(((proofing) override) ((spell) define)) (changes-of spell:language)))

(test "a module's docstring is its definition's documentation, and a redefinition brings its own and keeps the advice"
  (check-equal? "Saves the file at a path." (definition-documentation saver:save!))
  (advice-add! saver:save! announce)
  (eval-in-module '(define (save! path) "Saves quietly." (string-append path "!")) '(saver))
  (check-equal? "Saves quietly." (definition-documentation saver:save!))
  (check-equal? "<a!>" (saver:save! "a"))
  (eval-in-module '(define (save! path) path) '(saver))
  (check-equal? #f (definition-documentation saver:save!))
  (advice-remove! saver:save! announce)
  (check-equal? '(((saver) define)) (changes-of saver:save!)))

(test "a procedure that reads or assigns its module's private state is redefined, and the state stays"
  (check-equal? '(1 "one") (counter:next!))
  (eval-in-module '(define (next!) (set! %count (+ %count 10)) (list %count (%spell %count))) '(counter))
  (check-equal? '(11 "one") (counter:next!))
  (eval-in-module '(define (count) %count) '(counter))
  (check-equal? 11 (eval-in-module '(count) '(counter)))
  (eval-in-module '(set! %spell number->string) '(counter))
  (check-equal? '(21 "21") (counter:next!)))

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
  (at-repl '(import (proofing2)))
  (check-equal? "proofing2" (spell:language))
  (check-equal? '((proofing2) (spell)) (map car (changes-of spell:language))))

(test "changeable? tells a changeable procedure from any other value"
  (check-equal? '(#t #t #f #f #f) (map changeable? (list spell:language report car (lambda () 1) 'spell:language))))
