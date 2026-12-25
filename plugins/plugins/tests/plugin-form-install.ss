#!kernel
(import (test) (plugins) (plugins-test))

(define (who-plugin name who) (plugins-test:plugin-file name `((define (who) ,who))))
(define c1 (plugins-test:commit! "set" (list (who-plugin "alpha" "a1") (plugins-test:plugin-file "relies" '((import (made)) (define (ask) (made:twice (made:who))))))))
(define c2 (plugins-test:commit! "set" (list (who-plugin "alpha" "a2"))))
(define url (plugins-test:remote-url "set"))

(define (ran home) (plugins-test:scenario-file home "ran"))

;; Its body leaves a file, so a body that ran is seen.
(define (made-form home)
  `(plugin made
     (import (alpha))
     (define-syntax twice (syntax-rules () [(_ e) (list e e)]))
     (define (who) (alpha:who))
     (call-with-output-file ,(ran home) (lambda (p) (put-string p "ran")) 'append)))

(define (configuration home . more)
  `((source set (git ,url) (commit ,c1))
    ,(made-form home)
    (plugin again (import (made)) (define (ask) (made:who)))
    (use-plugin made (config (plugin inner (import (again)) (define (ask) (again:ask)))))
    (import (kernel) (relies) (again) (inner))
    ,@more))

(define (install home)
  (plugins-test:run-scenario home '("--install")))

(test "an install compiles the configuration's own plugin forms, before what imports them, and runs none"
  (let ([home (plugins-test:scenario "install")])
    (plugins-test:write-scenario-init! home (configuration home))
    (let-values ([(status output errors) (install home)])
      (check-equal? 0 status)
      (check (not (plugins-test:contains? output "does not compile")))
      (check (not (file-exists? (ran home)))))))

(test "a plugin form that does not compile fails the install, which names it and its place"
  (let ([home (plugins-test:scenario "broken")])
    (plugins-test:write-scenario-init! home '((import (kernel)) (plugin broken (define (f) (nowhere)))))
    (let-values ([(status output errors) (install home)])
      (check-equal? 1 status)
      (check (plugins-test:contains? output "plugin (broken) does not compile: attempt to reference unbound identifier nowhere at line 2")))))

(test "an update of a source goes through with a plugin form in the configuration"
  (let ([home (plugins-test:scenario "update")])
    (let-values ([(status result errors)
                  (plugins-test:start-scenario home
                    (configuration home '(define plan (plugins:plan-update-source 'set)) '(plugins:check! plan) '(plugins:write-plan! plan))
                    '((relies:ask) (inner:ask)))])
      (check-equal? '(0 "" (("a1" "a1") "a1")) (list status errors result)))
    (check-equal? `(source set (git ,url) (commit ,c2)) (car (plugins-test:scenario-forms home)))
    (delete-file (ran home))
    (let-values ([(status result errors)
                  (plugins-test:start-scenario home
                    `((source set (git ,url) (commit ,c2)) ,@(cdr (configuration home))) '((relies:ask) (inner:ask)))])
      (check-equal? '(0 "" (("a2" "a2") "a2")) (list status errors result)))))

;; What it makes, no install can see.
(define (hidden-forms home)
  (plugins-test:write-file! (string-append home "/habits.ss") "#!kernel\n(plugin habits)\n(define (who) 'habits)\n")
  `((source set (git ,url) (commit ,c1))
    (import (kernel) (alpha))
    (load ,(string-append home "/habits.ss"))
    (define-syntax make (syntax-rules () [(_ name) (plugin name (define (who) 'made-by-a-macro))]))
    (make hidden)
    (import (habits) (hidden))))

(define (checked plan)
  `(guard (c [#t (apply format (condition-message c) (condition-irritants c))]) (plugins:check! ,plan) 'checked))

(test "an update goes through where the configuration imports what a script or a macro of its own makes"
  (let ([home (plugins-test:scenario "hidden")])
    (let-values ([(status result errors)
                  (plugins-test:start-scenario home (hidden-forms home)
                    `((habits:who) (hidden:who) ,(checked '(plugins:plan-update-source 'set))))])
      (check-equal? '(0 "" (habits made-by-a-macro checked)) (list status errors result)))))

(test "an update is refused for what it breaks, and the refusal names nothing that fails without it"
  (let ([home (plugins-test:scenario "caused")]
        [broken (plugins-test:commit! "set" (list (plugins-test:plugin-file "alpha" '((define (who) (nowhere))))))])
    (let-values ([(status result errors)
                  (plugins-test:start-scenario home (hidden-forms home) (list (checked '(plugins:plan-update-source 'set))))])
      (check (plugins-test:contains? (car result) "module (alpha) does not compile"))
      (check (not (plugins-test:contains? (car result) "habits")))
      (check (not (plugins-test:contains? (car result) "hidden"))))))

(define (dying status) `((define-syntax die (lambda (x) (exit ,status))) (define (who) (die))))

(define (start-checking name source-commits forms)
  (let ([url (plugins-test:remote-url name)] [home (plugins-test:scenario name)])
    (let-values ([(status result errors)
                  (plugins-test:start-scenario home (forms home url (car source-commits)) (list (checked '(plugins:plan-update-source 'fatal))))])
      (check-equal? 0 status)
      (car result))))

(test "an update is refused when its check ends early, with whatever status, though all it printed fails without the update too"
  (for-each
    (lambda (name status)
      (let ([commits (plugins-test:commits! name (list (list (who-plugin "omega" "o1")) (list (plugins-test:plugin-file "omega" (dying status)))))])
        (check (plugins-test:contains?
                 (start-checking name commits
                   (lambda (home url commit)
                     (append (hidden-forms home) `((source fatal (git ,url) (commit ,commit)) (import (omega))))))
                 (format "the check of the new configuration ended early, with status ~a" status)))))
    '("dies" "ends" "raises-status") '(7 0 1)))

(test "an update that mends what ends the present configuration's check goes through"
  (let* ([commits (plugins-test:commits! "mended" (list (list (plugins-test:plugin-file "omega" (dying 7))) (list (who-plugin "omega" "o2"))))]
         [home (plugins-test:scenario "mended")])
    (plugins-test:write-scenario-init! home
      `((source fatal (git ,(plugins-test:remote-url "mended")) (commit ,(car commits))) (import (kernel) (omega))))
    (let-values ([(status output errors) (plugins-test:run-scenario home '("--update"))])
      (check-equal? 0 status))
    (check-equal? (cadr commits) (cadr (assq 'commit (cddr (car (plugins-test:scenario-forms home))))))))
