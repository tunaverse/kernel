#!kernel
(import (kernel) (test) (test-runner) (plugins) (plugins-test))

(define library-commit
  (plugins-test:commit! "chez-compiled"
    (list (cons "Makefile" "compiled:\n\tprintf '%s' '$(CC)' > compiler.txt\n\t$(CC) -o hello hello.c\n")
          (cons "hello.c" "int main(void) { return 0; }\n")
          (cons "src/compiled.sls" "(library (compiled) (export compiled) (import (chezscheme)) (define (compiled) 'compiled))\n"))))

(plugins-test:commit! "uses-compiled"
  (list (cons "kernel.manifest"
              (plugins-test:forms-text
                `((library chez-compiled (git ,(plugins-test:remote-url "chez-compiled")) (commit ,library-commit)
                    (library-directories ("src" . "build/obj/src")) (build "make" "compiled")))))
        (cons "src/uses-compiled.sls" (plugins-test:module-text 'uses-compiled '((import (compiled)) (define (name) (compiled)))))))

(define forms `((import (kernel)) (use-plugin uses-compiled (git ,(plugins-test:remote-url "uses-compiled"))) (uses-compiled:name)))

(define built-with
  (plugins-test:string-trim (plugins-test:read-file (string-append (path-parent (car (command-line))) "/c-compiler"))))

(define (built home file)
  (plugins-test:store-path home "libraries" "chez-compiled" library-commit file))

;; As Nix's GCC on macOS, which does not search the macOS SDK.
(define other (plugins-test:home-path "other"))
(plugins-test:write-file! (string-append other "/cc") "#!/bin/sh\necho \"ld: library not found\" >&2\nexit 1\n")
(chmod (string-append other "/cc") #o755)

(test "plugins:c-compiler is the compiler CC names, else the one make exe built Example with"
  (let ([before (or (getenv "CC") "")])
    (putenv "CC" "")
    (check-equal? built-with (plugins:c-compiler))
    (putenv "CC" "/given/cc")
    (check-equal? "/given/cc" (plugins:c-compiler))
    (putenv "CC" before)))

(test "with CC unset, a library's build is given as CC the compiler Example was built with"
  (let ([home (plugins-test:scenario "c-compiler-unset")])
    (let-values ([(status result errors) (plugins-test:start-scenario home forms '((uses-compiled:name)) #f '(("CC" . #f)))])
      (check-equal? '(compiled) result)
      (check-equal? built-with (plugins-test:read-file (built home "compiler.txt")))
      (check (file-exists? (built home "hello"))))))

(test "with CC set, a library's build is given it, and not a cc first on PATH"
  (let ([home (plugins-test:scenario "c-compiler-given")] [given (plugins-test:home-path "given-cc")])
    (plugins-test:write-file! given
      (format "#!/bin/sh\nPATH='~a'\nexport PATH\nexec ~a \"$@\"\n" (getenv "PATH") built-with))
    (chmod given #o755)
    (let-values ([(status result errors)
                  (plugins-test:start-scenario home forms '((uses-compiled:name)) #f
                    (list (cons "CC" given) (cons "PATH" (string-append other ":" (getenv "PATH")))))])
      (check-equal? '(compiled) result)
      (check-equal? given (plugins-test:read-file (built home "compiler.txt")))
      (check (file-exists? (built home "hello"))))))
