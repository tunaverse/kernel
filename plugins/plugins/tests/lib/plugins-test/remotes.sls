#!tuna
(import (plugins-test))

(define %made '())

(define (commits name)
  (let ([found (assoc name %made)])
    (if found
        (cdr found)
        (let ([made (%make! name)])
          (set! %made (cons (cons name made) %made))
          made))))

(define (url name) (commits name) (plugins-test:remote-url name))

(define (main name forms) (list (cons (format "src/~a.sls" name) (plugins-test:module-text forms))))

(define (%make! name)
  (case name
    [("compat")
     (list (plugins-test:commit! name (main "compat" '((define (who) "upstream compat") (define (buffer) "compat buffer")))))]
    [("compat-fork")
     (list (plugins-test:commit! name (main "compat" '((define (who) "bob's compat") (define (buffer) "bob's compat buffer")))))]
    [("consult")
     (list (plugins-test:commit! name (main "consult" '((import (compat)) (define (buffer) (compat:buffer))))))]
    [("embark")
     (plugins-test:commits! name
       (map (lambda (version)
              (append
                (main "embark" '((import (options)) (define (act) "embark act") (options:define-option integrated #f boolean?)))
                (list (cons "embark-consult/src/embark-consult.sls"
                            (plugins-test:module-text
                              `((import (embark) (consult) (options))
                                (define (version) ,version)
                                (options:set! embark:integrated #t)))))))
            '("first" "newest")))]
    [("sources")
     (list (plugins-test:commit! name
             (main "sources"
               `((import)
                 (plugin compat (git ,(url "compat")))
                 (plugin consult (git ,(url "consult")))
                 (plugin embark (git ,(url "embark")))
                 (plugin embark-consult (git ,(url "embark")) (dir "embark-consult"))))))]
    [("vertico")
     (let* ([main-commit (plugins-test:commit! name (main "vertico" '((import (options)) (options:define-option count 10 fixnum?))))]
            [dev-commit (plugins-test:commit! name (main "vertico" '((import (options)) (options:define-option count 20 fixnum?))) "dev")])
       ;; A clone checks out the branch the repository has checked out.
       (plugins-test:git! (plugins-test:remote-folder name) "checkout" "-q" "main")
       (list main-commit dev-commit))]
    [("spell")
     (plugins-test:commits! name
       (map (lambda (folder)
              (main "spell"
                `((import (hooks) (options))
                  (options:define-option language "en" string? "Dictionary used for checking.")
                  (hooks:define-hook checked)
                  (define (dictionary-path) (string-append ,folder (language)))
                  (define (check path) (checked path) (list path (dictionary-path))))))
            '("/usr/share/dict/" "/usr/share/hunspell/")))]
    [("empty")
     (list (plugins-test:commit! name (list (cons "src/other.sls" (plugins-test:module-text '((define (where) "not the main module")))))))]
    [("flaky")
     (plugins-test:commits! name
       (list (main "flaky" '((define (version) 1)))
             (main "flaky" '((define (version) 2) (error 'flaky "broken")))))]
    [("chez-adder")
     (let* ([files (lambda (version)
                     (list (cons "Makefile" "native:\n\t$(SCHEME) -q --script build.ss\n")
                           (cons "build.ss"
                                 (plugins-test:forms-text
                                   '((unless (file-directory? "src/adder") (mkdir "src/adder"))
                                     (with-output-to-file "src/adder/built.ss"
                                       (lambda () (write `(define adder-built-with ,(scheme-version))))
                                       'replace))))
                           (cons "src/adder.sls"
                                 (plugins-test:forms-text
                                   `((library (adder)
                                       (export adder-sum adder-version adder-built-with)
                                       (import (chezscheme))
                                       (include "adder/built.ss")
                                       (define (adder-sum a b) (+ a b))
                                       (define (adder-version) ,version)))))))]
            [first (plugins-test:commit! name (files "1"))]
            [side (plugins-test:commit! name (files "2") "side")]
            [third (plugins-test:commit! name (files "3") "main")])
       (list first side third))]
    [("chez-twin")
     (list (plugins-test:commit! name
             (list (cons "src/adder.sls"
                         (plugins-test:forms-text
                           '((library (adder) (export adder-twin) (import (chezscheme)) (define (adder-twin) "twin"))))))))]
    [("chez-extra")
     (list (plugins-test:commit! name
             (list (cons "src/extra.sls"
                         (plugins-test:forms-text
                           '((library (extra) (export extra) (import (chezscheme)) (define (extra) "extra"))))))))]
    [("chez-manifested")
     (list (plugins-test:commit! name
             (list (cons "tuna.manifest" "(library chez-adder (local \"/tmp\"))\n")
                   (cons "src/manifested.sls"
                         (plugins-test:forms-text
                           '((library (manifested) (export manifested) (import (chezscheme)) (define (manifested) "manifested"))))))))]
    [("chez-modular")
     (list (plugins-test:commit! name (main "modular" '((define (name) 'modular)))))]
    [("sum") (list (plugins-test:commit! name (adder-user "sum" 0 '((define (total a b) (adder-sum a b))))))]
    [("total") (list (plugins-test:commit! name (adder-user "total" 2 '((define (version) (adder-version))))))]
    [("odd") (list (plugins-test:commit! name (adder-user "odd" 1 '((define (version) (adder-version))))))]
    [("broken-manifest")
     (list (plugins-test:commit! name
             (cons (cons "tuna.manifest" "(library chez-adder (local \"/tmp\"))\n")
                   (main "broken-manifest" '((define (name) 'broken-manifest))))))]
    [("uses-extra")
     (list (plugins-test:commit! name
             (cons (cons "tuna.manifest"
                         (plugins-test:forms-text
                           `((library chez-extra (git ,(url "chez-extra")) (commit ,(plugins-test:short (car (commits "chez-extra"))))
                               (library-directories ("src" . "build/obj/src")) (build)))))
                   (main "uses-extra" '((define (name) 'uses-extra))))))]
    [("uses-manifested")
     (list (plugins-test:commit! name
             (cons (cons "tuna.manifest"
                         (plugins-test:forms-text
                           `((library chez-manifested (git ,(url "chez-manifested")) (commit ,(plugins-test:short (car (commits "chez-manifested"))))
                               (library-directories ("src" . "build/obj/src")) (build)))))
                   (main "uses-manifested" '((import (manifested)) (define (name) (manifested)))))))]
    [else (assertion-violation 'plugins-test/remotes:commits "no such remote" name)]))

(define (adder-line commit)
  `(library chez-adder (git ,(url "chez-adder")) (commit ,(plugins-test:short commit))
     (library-directories ("src" . "build/obj/src")) (build "make" "native")))

(define (adder-user name index forms)
  (cons (cons "tuna.manifest" (plugins-test:forms-text (list (adder-line (list-ref (commits "chez-adder") index)))))
        (main name (cons '(import (adder)) forms))))
