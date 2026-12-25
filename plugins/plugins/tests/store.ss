#!kernel
(import (kernel) (test) (plugins-test))

(define (who-plugin name who) (plugins-test:plugin-file name `((define (who) ,who))))

(define c1 (plugins-test:commit! "store" (list (who-plugin "alpha" "a1") (who-plugin "beta" "b1"))))
(define c2 (plugins-test:commit! "store" (list (who-plugin "alpha" "a2"))))
(define url (plugins-test:remote-url "store"))

(define library-commit
  (plugins-test:commit! "chez-counted"
    (list (cons "src/counted.sls" "(library (counted) (export counted) (import (chezscheme)) (define (counted) 'counted))\n"))))

(define library-line
  `(library chez-counted (git ,(plugins-test:remote-url "chez-counted")) (commit ,library-commit)
     (library-directories ("src" . "build/obj/src")) (build)))

(define lib-commit
  (plugins-test:commit! "with-library"
    (list (cons "kernel.manifest" (plugins-test:forms-text (list library-line)))
          (cons "src/counting.sls" (plugins-test:module-text 'counting '((import (counted)) (define (who) (counted))))))))

(define (start home forms results . store)
  (let-values ([(status result errors) (apply plugins-test:start-scenario home forms results store)])
    (check-equal? 0 status)
    (check-equal? "" errors)
    result))

(define (repositories store)
  (let walk ([path (string-append store "/repositories")])
    (apply append
      (map (lambda (entry)
             (if (and (> (string-length entry) 4) (string=? (substring entry (- (string-length entry) 4) (string-length entry)) ".git"))
                 (list entry)
                 (walk (string-append path "/" entry))))
           (plugins-test:folders-in path)))))

(define (bytes file) (call-with-port (open-file-input-port file) get-bytevector-all))

(test "two processes starting at once on one store clone each repository once, under the clone's lock, and both run"
  (let* ([store (plugins-test:home-path "shared-store")]
         [homes (map plugins-test:scenario '("together-1" "together-2"))]
         [bin (plugins-test:home-path "slow-git")]
         [log (string-append bin "/clones")]
         [real (plugins-test:string-trim (plugins-test:git-path))])
    ;; A clone that takes two seconds, so the second Example's clone would
    ;; start while the first's runs.
    (plugins-test:write-file! (string-append bin "/git")
      (format "#!/bin/sh\nif [ \"$1\" = clone ] && [ \"$3\" = --bare ]; then\n  echo start >> ~a; sleep 2; ~a \"$@\"; s=$?; echo end >> ~a; exit $s\nfi\nexec ~a \"$@\"\n"
        log real log real))
    (chmod (string-append bin "/git") #o755)
    (for-each (lambda (home)
                (plugins-test:write-scenario-init! home
                  `((source store (git ,url) (commit ,c1)) (use-plugin alpha (git ,url) (dir "plugins/alpha") (commit ,c1))
                    (import (kernel) (alpha) (beta))
                    (call-with-output-file ,(plugins-test:scenario-file home "result") (lambda (p) (write (list (alpha:who) (beta:who)) p)) 'replace)
                    (exit))))
              homes)
    (check-equal? '("" "")
      (plugins-test:run-scenarios-at-once homes store (list (cons "PATH" (string-append bin ":" (getenv "PATH"))))))
    (for-each (lambda (home) (check-equal? '("a1" "b1") (call-with-input-file (plugins-test:scenario-file home "result") read))) homes)
    (check-equal? "start\nend\n" (plugins-test:read-file log))
    (check-equal? '("store.git") (repositories store))))

(test "a plugin's folder is kept by its content: one unchanged across commits keeps its path, one changed gets another"
  (let ([home (plugins-test:scenario "content")])
    (start home `((source store (git ,url) (commit ,c1)) (import (kernel) (alpha) (beta))) '((alpha:who)))
    (let ([alpha (plugins-test:folders-in (plugins-test:store-path home "plugins" "alpha"))]
          [beta (plugins-test:folders-in (plugins-test:store-path home "plugins" "beta"))])
      (check-equal? '("a2" "b1") (start home `((source store (git ,url) (commit ,c2)) (import (kernel) (alpha) (beta))) '((alpha:who) (beta:who))))
      (check-equal? beta (plugins-test:folders-in (plugins-test:store-path home "plugins" "beta")))
      (check-equal? 2 (length (plugins-test:folders-in (plugins-test:store-path home "plugins" "alpha"))))
      (check (file-exists? (plugins-test:store-path home "plugins" "beta" (string-append (car beta) ".built")))))))

(test "a library is kept by commit, and its compiled code goes to the configuration's compiled folder, not into the library's"
  (let ([home (plugins-test:scenario "library")])
    (check-equal? '(counted) (start home `((import (kernel)) (use-plugin counting (git ,(plugins-test:remote-url "with-library")))) '((counting:who))))
    (let ([folder (plugins-test:store-path home "libraries" "chez-counted" library-commit)])
      (check (file-directory? folder))
      (check (file-exists? (string-append folder ".built")))
      (check-equal? '() (filter (lambda (f) (plugins-test:contains? f ".so")) (plugins-test:files-under folder)))
      (check-equal? 1 (length (filter (lambda (f) (and (plugins-test:contains? f (string-append "/libraries/chez-counted/" library-commit "/build/obj/src/counted.so"))))
                                      (plugins-test:files-under (plugins-test:scenario-file home ".cache" "example" "compiled"))))))))

(test "compiled code goes to the configuration's folder for the plugin's content"
  (let ([home (plugins-test:scenario "objects")])
    (start home `((source store (git ,url) (commit ,c2)) (import (kernel) (alpha))) '((alpha:who)))
    (let ([tree (car (plugins-test:folders-in (plugins-test:store-path home "plugins" "alpha")))])
      (check-equal? 1 (length (filter (lambda (f) (plugins-test:contains? f (format "/plugins/alpha/~a/alpha.so" tree)))
                                      (plugins-test:files-under (plugins-test:scenario-file home ".cache" "example" "compiled"))))))))

(test "while a module compiles again, its object's path holds the old object until the new one is complete"
  (let* ([home (plugins-test:scenario "atomic")]
         [folder (plugins-test:home-path "work" "waiter")]
         [source (string-append folder "/src/waiter.sls")]
         [waiting (plugins-test:home-path "waiting")]
         [go (plugins-test:home-path "go")]
         [forms `((use-plugin waiter (local ,folder)) (import (kernel)))])
    (plugins-test:write-file! source (plugins-test:module-text 'waiter '((define (who) "w1"))))
    (check-equal? '("w1") (start home forms '((waiter:who))))
    (let* ([object (find (lambda (f) (plugins-test:contains? f "/waiter.so"))
                         (plugins-test:files-under (plugins-test:scenario-file home ".cache" "example" "compiled")))]
           [old (bytes object)]
           [result (plugins-test:scenario-file home "result")])
      (plugins-test:write-file! source
        (plugins-test:module-text 'waiter
          `((define-syntax wait-for-go
              (lambda (x)
                (call-with-output-file ,waiting (lambda (p) (write 'waiting p)) 'replace)
                (let loop () (unless (file-exists? ,go) (loop)))
                #'"w2"))
            (define (who) (wait-for-go)))))
      (delete-file result)
      (plugins-test:write-scenario-init! home
        `(,@forms (call-with-output-file ,result (lambda (p) (write (waiter:who) p)) 'replace) (exit)))
      (plugins-test:start-scenario-in-background home #f)
      (let wait ([n 0]) (unless (or (file-exists? waiting) (> n 600)) (plugins-test:pause 50000000) (wait (+ n 1))))
      (check (file-exists? waiting))
      (check-equal? old (and (file-exists? object) (bytes object)))
      (call-with-output-file go (lambda (p) (write 'go p)))
      (let wait ([n 0]) (unless (or (file-exists? result) (> n 600)) (plugins-test:pause 50000000) (wait (+ n 1))))
      (check-equal? "w2" (call-with-input-file result read))
      (check (not (equal? old (bytes object)))))))

(test "remove! comments out the line and deletes nothing, and remove-unused! deletes only what no running process holds"
  (let* ([store (plugins-test:home-path "pruned-store")]
         [holder (plugins-test:scenario "holder")]
         [pruner (plugins-test:scenario "pruner")]
         [stop (plugins-test:scenario-file holder "stop")]
         [held (plugins-test:scenario-file holder "held")]
         [done (plugins-test:scenario-file holder "done")])
    (plugins-test:write-scenario-init! holder
      `((source store (git ,url) (commit ,c1)) (import (kernel) (alpha))
        (call-with-output-file ,held (lambda (p) (write (alpha:who) p)))
        (let wait ()
          (unless (file-exists? ,stop)
            (suspend (lambda (resume) (fork-task (lambda (restore) (sleep (make-time 'time-duration 50000000 0)) (resume void)))))
            (wait)))
        (call-with-output-file ,done (lambda (p) (write 'done p)))
        (exit)))
    (plugins-test:start-scenario-in-background holder store)
    (let wait ([n 0]) (unless (or (file-exists? held) (> n 400)) (plugins-test:pause 50000000) (wait (+ n 1))))
    (check (file-exists? held))
    (let ([alpha (lambda () (plugins-test:folders-in (string-append store "/plugins/alpha")))])
      (check-equal? 1 (length (alpha)))
      (check-equal? '("b1") (start pruner `((source store (git ,url) (commit ,c2)) (use-plugin beta) (import (kernel))
                                             (plugins:remove! 'beta) (plugins:remove-unused!))
                                   '((beta:who))
                                   store))
      (check (member `(source store (git ,url) (commit ,c2)) (plugins-test:scenario-forms pruner)))
      (check (plugins-test:contains? (plugins-test:read-file (plugins-test:scenario-init pruner)) "#;(use-plugin beta)"))
      (check-equal? 1 (length (alpha)))
      (check (file-directory? (string-append store "/plugins/beta")))
      (call-with-output-file stop (lambda (p) (write 'stop p)))
      (let wait ([n 0]) (unless (or (file-exists? done) (> n 400)) (plugins-test:pause 50000000) (wait (+ n 1))))
      (plugins-test:pause 500000000)
      (start pruner `((source store (git ,url) (commit ,c2)) (import (kernel)) (plugins:remove-unused!)) '() store)
      (check-equal? '() (alpha)))))

(test "remove-unused! deletes the compiled code of other programs, keeps this program's, and leaves a plugin's data folder of the store's names alone"
  (let ([home (plugins-test:scenario "pruning")])
    (start home `((source store (git ,url) (commit ,c2)) (import (kernel) (alpha))) '((alpha:who)))
    (let ([old (plugins-test:scenario-file home ".cache" "example" "compiled" "0000000-old" "x" "y.so")]
          [kept (plugins-test:scenario-file home ".local" "share" "example" "plugins" "keepme" "notes" "n.txt")])
      (plugins-test:write-file! old "")
      (plugins-test:write-file! kept "notes")
      (start home `((source store (git ,url) (commit ,c2)) (import (kernel) (alpha)) (plugins:remove-unused!)) '((alpha:who)))
      (check (not (file-exists? (plugins-test:scenario-file home ".cache" "example" "compiled" "0000000-old"))))
      (check (file-exists? kept))
      (check (exists (lambda (f) (plugins-test:contains? f "/alpha.so"))
                     (plugins-test:files-under (plugins-test:scenario-file home ".cache" "example" "compiled")))))))

(test "a start runs no git for a library whose line names a full commit and whose folder is finished"
  (let ([home (plugins-test:scenario "library-no-git")] [bin (plugins-test:logging-git (plugins-test:home-path "library-git"))])
    (check-equal? '(counted) (start home `((import (kernel)) (use-plugin counting (git ,(plugins-test:remote-url "with-library")) (commit ,lib-commit))) '((counting:who))))
    (let-values ([(status result errors)
                  (plugins-test:start-scenario home `((import (kernel)) (use-plugin counting (git ,(plugins-test:remote-url "with-library")) (commit ,lib-commit)))
                    '((counting:who)) #f (list (cons "PATH" (string-append bin ":" (getenv "PATH")))))])
      (check-equal? '(counted) result)
      (check-equal? '() (filter (lambda (line) (plugins-test:contains? line "chez-counted"))
                                (if (file-exists? (string-append bin "/log"))
                                    (let ([p (open-input-string (plugins-test:read-file (string-append bin "/log")))])
                                      (let loop () (let ([l (get-line p)]) (if (eof-object? l) '() (cons l (loop))))))
                                    '()))))))
