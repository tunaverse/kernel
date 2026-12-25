#!tuna
(import (tuna) (test) (plugins-test))

(define (who-plugin name who) (plugins-test:plugin-file name `((define (who) ,who))))

(define c1 (plugins-test:commit! "set" (list (who-plugin "alpha" "a1") (who-plugin "beta" "b1"))))
(define c2 (plugins-test:commit! "set" (list (who-plugin "alpha" "a2"))))
(define url (plugins-test:remote-url "set"))

(define (short commit) (substring commit 0 8))

;; The plan's changes and pinned lines, after it is checked and written.
(define (update expression)
  `((define update-result
      (let ([plan ,expression])
        (plugins:check! plan)
        (plugins:write-plan! plan)
        (list (plugins:plan-changes plan) (plugins:plan-pinned plan))))))

(define (start home forms results)
  (let-values ([(status result errors) (plugins-test:start-scenario home forms results)])
    (check-equal? 0 status)
    (check-equal? "" errors)
    result))

(define (lines home) (plugins-test:scenario-forms home))

(define (line-of home kind name)
  (find (lambda (form) (and (pair? form) (eq? (car form) kind) (eq? (cadr form) name))) (lines home)))

;; The configuration as the file holds it, less the forms the scenario
;; adds to record and exit.
(define (configuration home)
  (filter (lambda (form) (and (pair? form) (memq (car form) '(source use-plugin import)))) (lines home)))

(test "updating one plugin writes its source's newest commit on its line, adding the line, and the rest of the source stays; updating the source then makes the line follow it again"
  (let ([home (plugins-test:scenario "one")])
    (check-equal? '("a1" "b1") (start home `((source set (git ,url) (commit ,c1)) (import (tuna) (alpha) (beta))) '((alpha:who) (beta:who))))
    (let ([result (start home `(,@(configuration home) ,@(update '(plugins:plan-update 'alpha))) '(update-result))])
      (check-equal? `(((,(format "plugin alpha: ~a" (short c2))) ())) result))
    (check-equal? `(use-plugin alpha (commit ,c2)) (line-of home 'use-plugin 'alpha))
    (check-equal? `(source set (git ,url) (commit ,c1)) (line-of home 'source 'set))
    (check-equal? '("a2" "b1") (start home (configuration home) '((alpha:who) (beta:who))))
    (let ([result (start home `(,@(configuration home) ,@(update '(plugins:plan-update-source 'set))) '(update-result))])
      (check-equal? `(((,(format "source set: ~a" (short c2)) "plugin alpha: follows its source again") ())) result))
    (check-equal? '(use-plugin alpha) (line-of home 'use-plugin 'alpha))
    (check-equal? `(source set (git ,url) (commit ,c2)) (line-of home 'source 'set))
    (check-equal? '("a2" "b1") (start home (configuration home) '((alpha:who) (beta:who))))))

(define (compiled-objects home name)
  (let ([root (plugins-test:scenario-file home ".cache" "tuna" "compiled")])
    (apply append
      (map (lambda (program)
             (apply append
               (map (lambda (configuration)
                      (let ([folder (format "~a/~a/~a/plugins/~a" root program configuration name)])
                        (map (lambda (tree)
                               (let ([object (format "~a/~a/~a.so" folder tree name)])
                                 (let ([t (file-modification-time object)]) (list object (time-second t) (time-nanosecond t)))))
                             (plugins-test:folders-in folder))))
                    (plugins-test:folders-in (string-append root "/" program)))))
           (plugins-test:folders-in root)))))

(test "going back writes the commit and (pin), and the old folder and its compiled code are used again, nothing built or compiled; update all leaves the pinned line and lists it"
  (let ([home (plugins-test:scenario "back")])
    (check-equal? '("a1") (start home `((source set (git ,url) (commit ,c1)) (import (tuna) (alpha))) '((alpha:who))))
    (let ([first-folders (plugins-test:folders-in (plugins-test:store-path home "plugins" "alpha"))]
          [first-objects (compiled-objects home "alpha")])
      (start home `(,@(configuration home) ,@(update '(plugins:plan-update 'alpha))) '(update-result))
      (check-equal? '("a2") (start home (configuration home) '((alpha:who))))
      (start home `(,@(configuration home) ,@(update `(plugins:plan-go-back 'alpha ,c1))) '(update-result))
      (check-equal? `(use-plugin alpha (commit ,c1) (pin)) (line-of home 'use-plugin 'alpha))
      (check-equal? '("a1") (start home (configuration home) '((alpha:who))))
      (check-equal? 2 (length (plugins-test:folders-in (plugins-test:store-path home "plugins" "alpha"))))
      (check (for-all (lambda (f) (member f (plugins-test:folders-in (plugins-test:store-path home "plugins" "alpha")))) first-folders))
      (check (for-all (lambda (object) (member object (compiled-objects home "alpha"))) first-objects)))
    (let ([c3 (plugins-test:commit! "set" (list (who-plugin "alpha" "a3") (who-plugin "beta" "b3")))])
      (let ([result (start home `(,@(configuration home) ,@(update '(plugins:plan-update-all))) '(update-result))])
        (check-equal? `(((,(format "source set: ~a" (short c3))) (alpha))) result))
      (check-equal? '("a1" "b3") (start home `(,@(configuration home) (import (beta))) '((alpha:who) (beta:who)))))))

(test "when a source moves, a line whose commit the new commit does not contain keeps its commit while one it contains follows the source again"
  (let* ([home (plugins-test:scenario "ahead")]
         [base (plugins-test:commit! "set" (list (who-plugin "beta" "b4")))]
         [side (plugins-test:commit! "set" (list (who-plugin "alpha" "a-side")) "side")]
         [tip (plugins-test:commit! "set" (list (who-plugin "beta" "b5")) "main")])
    (start home `((source set (git ,url) (commit ,c1)) (use-plugin alpha (commit ,side)) (use-plugin beta (commit ,base)) (import (tuna))) '((alpha:who)))
    (start home `(,@(configuration home) ,@(update '(plugins:plan-update-source 'set))) '(update-result))
    (check-equal? `(source set (git ,url) (commit ,tip)) (line-of home 'source 'set))
    (check-equal? `(use-plugin alpha (commit ,side)) (line-of home 'use-plugin 'alpha))
    (check-equal? '(use-plugin beta) (line-of home 'use-plugin 'beta))))

(test "a plan is written only into the text it was made from"
  (let ([home (plugins-test:scenario "changed")]
        [c5 (plugins-test:commit! "set" (list (who-plugin "alpha" "a5")))])
    (start home `((source set (git ,url) (commit ,c1)) (import (tuna) (alpha))) '((alpha:who)))
    (let-values ([(status result errors)
                  (plugins-test:start-scenario home
                    `(,@(configuration home)
                      (define plan (plugins:plan-update-all))
                      (call-with-output-file (plugins:configuration-file) (lambda (p) (put-string p "\n")) 'append))
                    '((guard (c [#t (condition-message c)]) (plugins:write-plan! plan) 'written)))])
      (check-equal? '("init.ss changed since the update was planned; run it again") result))))

(test "with its repositories out of reach, Tuna starts from what is on disk, and an update fails and writes nothing"
  (let ([home (plugins-test:scenario "offline")] [moved (plugins-test:home-path "remotes" "set-away")])
    (start home `((source set (git ,url) (commit ,c1)) (import (tuna) (alpha))) '((alpha:who)))
    (rename-file (plugins-test:remote-folder "set") moved)
    (let ([before (lines home)])
      (check-equal? '("a1") (start home (configuration home) '((alpha:who))))
      (let-values ([(status result errors)
                    (plugins-test:start-scenario home `(,@(configuration home))
                      '((guard (c [#t 'failed]) (plugins:plan-update-all))))])
        (check-equal? '(failed) result))
      (check-equal? (configuration home) (filter (lambda (form) (and (pair? form) (memq (car form) '(source use-plugin import)))) before)))
    (rename-file moved (plugins-test:remote-folder "set"))))

(test "an update that would change where a loaded plugin comes from names it"
  (let ([home (plugins-test:scenario "switch")]
        [m1 (plugins-test:commit! "minad" (list (who-plugin "consult" "minad's consult")))])
    (let ([minad (plugins-test:remote-url "minad")])
      (start home `((source set (git ,url) (commit ,c1)) (source minad (git ,minad) (commit ,m1)) (import (tuna) (consult))) '((consult:who)))
      (plugins-test:commit! "set" (list (who-plugin "consult" "set's consult")))
      (check-equal? '(((consult minad set)))
        (start home (configuration home)
          '((map (lambda (s) (list (plugins:switch-name s) (plugins:switch-from s) (plugins:switch-to s)))
                 (plugins:plan-switches (plugins:plan-update-source 'set)))))))))

(test "updating or going back with a plugin of a source after the first writes a line the next start runs, offline too, fetching nothing"
  (let* ([home (plugins-test:scenario "second-source")]
         [g1 (plugins-test:commit! "other" (list (who-plugin "gamma" "g1")))]
         [other (plugins-test:remote-url "other")])
    (start home `((source set (git ,url) (commit ,c1)) (source other (git ,other) (commit ,g1)) (import (tuna) (gamma))) '((gamma:who)))
    (let ([g2 (plugins-test:commit! "other" (list (who-plugin "gamma" "g2")))])
      (start home `(,@(configuration home) ,@(update '(plugins:plan-update 'gamma))) '(update-result))
      (check-equal? `(use-plugin gamma (commit ,g2)) (line-of home 'use-plugin 'gamma))
      (check-equal? '("g2") (start home (configuration home) '((gamma:who))))
      (start home `(,@(configuration home) ,@(update `(plugins:plan-go-back 'gamma ,g1))) '(update-result))
      (check-equal? `(use-plugin gamma (commit ,g1) (pin)) (line-of home 'use-plugin 'gamma))
      (let ([moved (plugins-test:home-path "remotes" "set-gone")])
        (rename-file (plugins-test:remote-folder "set") moved)
        (check-equal? '("g1") (start home (configuration home) '((gamma:who))))
        (rename-file moved (plugins-test:remote-folder "set"))))))

(define (lines-holding text part)
  (filter (lambda (line) (plugins-test:contains? line part))
    (let ([p (open-input-string text)])
      (let loop () (let ([l (get-line p)]) (if (eof-object? l) '() (cons l (loop))))))))

(test "update all fetches each repository once, however many lines come from it"
  (let ([home (plugins-test:scenario "fetch-once")] [bin (plugins-test:logging-git (plugins-test:home-path "logging-git"))])
    (start home `((source set (git ,url) (commit ,c1)) (use-plugin alpha (commit ,c1))
                  (use-plugin beta (git ,url) (dir "plugins/beta") (commit ,c1)) (import (tuna)))
           '())
    (plugins-test:commit! "set" (list (who-plugin "alpha" "a6")))
    (let-values ([(status output errors)
                  (plugins-test:run-scenario home '("--update") #f
                    (if plugins-test:program-runs-git? (list (cons "PATH" (string-append bin ":" (getenv "PATH")))) '()))])
      (check-equal? 0 status)
      (if plugins-test:program-runs-git?
          (check-equal? 1 (length (lines-holding (plugins-test:read-file (string-append bin "/log")) " fetch ")))
          (check-equal? 1 (length (lines-holding errors "Updated set ")))))))

(test "deleting a line's (pin) lets the next update move it again"
  (let ([home (plugins-test:scenario "follow-again")])
    (start home `((source set (git ,url) (commit ,c1) (pin)) (use-plugin alpha (commit ,c1) (pin)) (import (tuna))) '())
    (let ([tip (plugins-test:commit! "set" (list (who-plugin "alpha" "a7")))])
      (check-equal? '((() (set alpha))) (start home `(,@(configuration home) ,@(update '(plugins:plan-update-all))) '(update-result)))
      (check-equal? `(use-plugin alpha (commit ,c1) (pin)) (line-of home 'use-plugin 'alpha))
      (let ([unpinned (map (lambda (form) (if (eq? (car form) 'use-plugin) (remove '(pin) form) form)) (configuration home))])
        (start home `(,@unpinned ,@(update '(plugins:plan-update-all))) '(update-result)))
      (check-equal? `(use-plugin alpha (commit ,tip)) (line-of home 'use-plugin 'alpha))
      (check-equal? '("a7") (start home (configuration home) '((alpha:who)))))))

(test "an update changes only the commit's text, so the line's comments and its config code stay as written"
  (let* ([home (plugins-test:scenario "text")]
         [head (format "(source set (git ~s) (commit ~s))\n(import (tuna))\n;; my alpha\n(use-plugin alpha ; keep me\n  (commit ~s)\n  (config (define x 1) ; inside\n    ))\n" url c1 c1)]
         [tip (plugins-test:commit! "set" (list (who-plugin "alpha" "a8")))]
         [file (plugins-test:scenario-init home)])
    (plugins-test:write-file! file
      (string-append head
        (plugins-test:forms-text
          `(,@(update '(plugins:plan-update 'alpha))
            (call-with-output-file ,(plugins-test:scenario-file home "result") (lambda (p) (write 'done p)) 'replace)
            (exit)))))
    (plugins-test:run-scenario home '())
    (let ([expected (format "(source set (git ~s) (commit ~s))\n(import (tuna))\n;; my alpha\n(use-plugin alpha ; keep me\n  (commit ~s)\n  (config (define x 1) ; inside\n    ))\n" url c1 tip)]
          [text (plugins-test:read-file file)])
      (check-equal? expected (substring text 0 (min (string-length text) (string-length expected)))))))
