#!kernel
(import (kernel) (test) (plugins-test))

(define library
  (plugins-test:commit! "chez-loud"
    (list (cons "src/loud.sls" "(library (loud) (export loud) (import (chezscheme)) (define (loud) 'loud))\n"))))

(define tree (plugins-test:home-path "tree"))

(plugins-test:write-file! (string-append tree "/plugins/loud/kernel.manifest")
  (plugins-test:forms-text
    `((library chez-loud (git ,(plugins-test:remote-url "chez-loud")) (commit ,library)
        (library-directories ("src" . "build/obj/src")) (build "sh" "-c" "echo the-build-said-this; exit 1")))))
(plugins-test:write-file! (string-append tree "/plugins/loud/src/loud.sls") (plugins-test:module-text 'loud '((import (loud)) (define (name) (loud)))))
(plugins-test:write-file! (string-append tree "/plugins/loud/tests/uses.ss") "(import (loud))\n")

(test "an install that fails prints the log of each build that failed, which goes with the run's folder"
  (let-values ([(status output errors)
                (plugins-test:run-scenario (plugins-test:scenario "build-logs") (list "--test" (string-append tree "/plugins/loud")) 'shared)])
    (check (not (= 0 status)))
    (check (plugins-test:contains? output "FAIL install"))
    (check (plugins-test:contains? output "/builds/libraries/chez-loud.log\nbuild of "))
    (check (plugins-test:contains? output "the-build-said-this"))))
