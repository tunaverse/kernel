#!kernel
(import (kernel) (test) (plugins-test))

(define (other-plugin name) (cons (format "plugins/~a/src/~a.sls" name name) (format "#!other\n(plugin ~a)\n(define (who) \"another program's\")\n" name)))

(define (who-plugin name who) (plugins-test:plugin-file name `((define (who) ,who))))

(define mixed (list (other-plugin "alpha") (other-plugin "gamma") (who-plugin "beta" "mixed's beta")))

(define mixed-commit (plugins-test:commit! "mixed" mixed))
(define own-commit (plugins-test:commit! "own" (list (who-plugin "alpha" "own's alpha"))))

(define local-mixed (plugins-test:home-path "local-mixed"))
(for-each (lambda (file) (plugins-test:write-file! (string-append local-mixed "/" (car file)) (cdr file))) mixed)

(define own-source `(source own (git ,(plugins-test:remote-url "own"))))

(define (start name source forms results)
  (let-values ([(status result errors)
                (plugins-test:start-scenario (plugins-test:scenario name) `((import (kernel)) ,source ,own-source ,@forms) results)])
    (list status result errors)))

(define sources
  `(("git" (source mixed (git ,(plugins-test:remote-url "mixed"))))
    ("local" (source mixed (local ,local-mixed)))))

(for-each
  (lambda (entry)
    (let ([kind (car entry)] [source (cadr entry)])
      (test (format "a ~a source's plugin whose first line is another program's is passed over for the next source's, and neither listed nor warned of" kind)
        (check-equal? '(0 ("own's alpha" "mixed's beta" ((alpha . own) (beta . mixed))) "")
          (start (string-append kind "-passes-over") source '((use-plugin alpha) (import (beta)))
            '((alpha:who) (beta:who) (plugins:available)))))
      (test (format "asked for by a line, a plugin a ~a source has only for another program is an error naming its first line" kind)
        (let ([run (lambda (name line text)
                     (let ([found (start (string-append kind name) source (list line) '('ran))])
                       (check (plugins-test:contains? (caddr found) text))))])
          (run "-any" '(use-plugin gamma) "no source holds gamma for Example, only one that starts #!other")
          (run "-named" '(use-plugin alpha (source mixed)) "source mixed holds no plugin alpha for Example, only one that starts #!other")))))
  sources)

(define manifest-of-nothing "")

(define (manifests name line files)
  (let ([folder (plugins-test:home-path "manifests" name)])
    (plugins-test:write-file! (string-append folder "/src/kept.sls") (format "~a\n(plugin kept)\n(define (who) 'kept)\n" line))
    (for-each (lambda (file) (plugins-test:write-file! (string-append folder "/" file) manifest-of-nothing)) files)
    (cddr (start (string-append "manifests-" name) `(source none (local ,folder)) `((use-plugin kept (local ,folder))) '((kept:who))))))

(test "one manifest, the program's or the kernel's, is read; both beside one plugin are an error that says which to keep"
  (check-equal? '("") (manifests "program" "#!example" '("example.manifest")))
  (check-equal? '("") (manifests "shared" "#!kernel" '("kernel.manifest")))
  (check (plugins-test:contains? (car (manifests "both-program" "#!example" '("example.manifest" "kernel.manifest")))
           "holds both example.manifest and kernel.manifest; keep example.manifest, since the plugin does not start #!kernel"))
  (check (plugins-test:contains? (car (manifests "both-shared" "#!kernel" '("example.manifest" "kernel.manifest")))
           "holds both example.manifest and kernel.manifest; keep kernel.manifest, since the plugin starts #!kernel")))

(test "in a git source too"
  (let ([commit (plugins-test:commit! "both" (append (list (who-plugin "both" "both")) '(("plugins/both/example.manifest" . "") ("plugins/both/kernel.manifest" . ""))))])
    (check (plugins-test:contains?
             (caddr (start "git-both" `(source both (git ,(plugins-test:remote-url "both")) (commit ,commit)) '((use-plugin both)) '((both:who))))
             "keep example.manifest"))))

(define (language-forms) "(library (mylang lang) (export language) (import (chezscheme) (rename (example lang) (language example:language))) (define language example:language))\n")

(test "a plugin in a language of this program's own, from lib/, is no other program's"
  (let* ([home (plugins-test:scenario "own-language")] [folder (plugins-test:home-path "own-language")])
    (plugins-test:write-file! (plugins-test:scenario-file home ".config" "example" "lib" "mylang" "lang.sls") (language-forms))
    (plugins-test:write-file! (string-append folder "/plugins/alang/src/alang.sls") "#!mylang\n(plugin alang)\n(define (who) 'alang)\n")
    (let-values ([(status result errors)
                  (plugins-test:start-scenario home `((import (kernel)) (source here (local ,folder)) (use-plugin alang)) '((alang:who)))])
      (check-equal? '(0 (alang) "") (list status result errors)))))

(test "an import with no line of a plugin only another program has gives the reason, at a start and at an install"
  (let ([source (cadr (assoc "local" sources))] [reason "no source holds gamma for Example, only one that starts #!other"])
    (check (plugins-test:contains? (caddr (start "plain-import" source '((import (gamma))) '('ran))) reason))
    (let ([home (plugins-test:scenario "plain-import-install")])
      (plugins-test:write-scenario-init! home (list source '(import (gamma))))
      (let-values ([(status output errors) (plugins-test:run-scenario home '("--install"))])
        (check-equal? 1 status)
        (check (plugins-test:contains? (string-append output errors) reason))))))

(test "a local #!kernel plugin with the program's manifest alone is warned of, for its libraries are lost elsewhere"
  (check (plugins-test:contains? (car (manifests "shared-named-for-program" "#!kernel" '("example.manifest"))) "kept starts #!kernel, so other programs load it without what"))
  (check (plugins-test:contains? (car (manifests "shared-named-for-program-2" "#!kernel" '("example.manifest"))) "call that file kernel.manifest")))
