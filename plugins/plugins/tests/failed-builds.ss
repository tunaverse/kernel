#!tuna
(import (tuna) (test) (plugins) (plugins-test) (plugins process))

(define (lines text)
  (let ([p (open-string-input-port text)])
    (let loop () (let ([line (get-line p)]) (if (eof-object? line) '() (cons line (loop)))))))

(define (reports errors)
  (filter (lambda (line) (and (> (string-length line) 2) (string=? "! " (substring line 0 2)))) (lines errors)))

;; A build notes each try outside its folder, then does what forms say.
(define (noting forms)
  (cons '(call-with-output-file (string-append (getenv "HOME") "/attempts") (lambda (p) (put-string p "tried\n")) 'append)
    forms))

(define failing '((display "no compiler\n") (exit 3)))

;; A library with a submodule, as one with C code has.
(define (library! name build-forms)
  (let ([sub (string-append name "-sub")])
    (plugins-test:commit! sub (list (cons "file" "pinned\n")))
    (plugins-test:commit! name
      (list (cons "build.ss" (plugins-test:forms-text (noting build-forms)))
            (cons (string-append name ".sls")
              (format "(library (~a) (export value) (import (chezscheme)) (define value 'built))\n" name))
            (cons "tracked" "clean\n")
            (cons ".gitignore" "*.o\n")))
    (plugins-test:git! (plugins-test:remote-folder name) "submodule" "add" "-q" (plugins-test:remote-url sub) "sub")
    (plugins-test:commit! name '())))

(define (library-line name commit . clauses)
  `(library ,(string->symbol name) (git ,(plugins-test:remote-url name)) (commit ,commit) ,@clauses))

;; A set of the plugins, each asking for the library, and of those extra
;; gives.
(define (set! name library commit plugins extra . clauses)
  (plugins-test:commit! name
    (append
      (apply append
        (map (lambda (plugin)
               (list (plugins-test:plugin-file plugin `((import (,(string->symbol library))) (define (who) value)))
                     (cons (format "plugins/~a/tuna.manifest" plugin)
                       (plugins-test:forms-text (list (apply library-line library commit clauses))))))
             plugins))
        extra)))

(define (set-line name commit) `(source set (git ,(plugins-test:remote-url name)) (commit ,commit)))

(define (home name)
  (let ([home (plugins-test:scenario name)])
    (plugins-test:allow-file-protocol! home)
    home))

(define (start home forms results . extra)
  (let-values ([(status result errors)
                (plugins-test:start-scenario home forms results #f (if (null? extra) '() (car extra)))])
    (check-equal? 0 status)
    (values result errors)))

(define (attempts home)
  (let ([file (plugins-test:scenario-file home "attempts")])
    (if (file-exists? file) (length (lines (plugins-test:read-file file))) 0)))

(define (gone! . names)
  (for-each (lambda (name)
              (rename-file (plugins-test:remote-folder name) (plugins-test:remote-folder (string-append name "-gone"))))
            names))

(define (back! name)
  (rename-file (plugins-test:remote-folder (string-append name "-gone")) (plugins-test:remote-folder name)))

(test "a library whose build fails is fetched once, built again at each start with no network, and tried anew with a new build line"
  (let* ([commit (library! "chez-kept" failing)]
         [set (set! "kept-set" "chez-kept" commit '("keeper") '())]
         [forms `(,(set-line "kept-set" set) (import (tuna)) (use-plugin keeper))]
         [home (home "kept")]
         [why "! use-plugin: plugin keeper needs library chez-kept: the build of library chez-kept failed with status 3: no compiler"])
    (define (failed-as-expected errors)
      (check-equal? 1 (length (reports errors)))
      (check (plugins-test:contains? errors why)))
    (let-values ([(result errors) (start home forms '())])
      (failed-as-expected errors))
    (gone! "chez-kept" "chez-kept-sub" "kept-set")
    (let-values ([(result errors) (start home forms '())])
      (failed-as-expected errors)
      (check (not (plugins-test:contains? errors "Fetching"))))
    (check-equal? 2 (attempts home))
    (let-values ([(result errors)
                  (start home `(,(set-line "kept-set" set) ,(library-line "chez-kept" commit '(build "true"))
                                (import (tuna)) (use-plugin keeper))
                    '((keeper:who)))])
      (check-equal? '(built) result)
      (check (not (plugins-test:contains? errors "Fetching"))))))

;; The build fails with status 9 on a tree a try before it touched.
(define spoiling
  '((define (line file) (and (file-exists? file) (call-with-input-file file get-line)))
    (unless (and (equal? "clean" (line "tracked")) (equal? "pinned" (line "sub/file"))
                 (not (exists file-exists? '("rubbish" "made" "stale.o" "sub/rubbish" "sub/stale.o"))))
      (display "spoiled\n")
      (exit 9))
    (define (scribble file) (call-with-output-file file (lambda (p) (put-string p "half made\n")) 'replace))
    (mkdir "made")
    (for-each scribble '("rubbish" "made/part" "stale.o" "sub/rubbish" "tracked"))
    (delete-file "sub/file")
    (display "no compiler\n")
    (exit 3)))

(test "what a failed build left is cleared before the next try, its submodules' too"
  (let* ([commit (library! "chez-spoiled" spoiling)]
         [set (set! "spoiled-set" "chez-spoiled" commit '("spoiler") '())]
         [forms `(,(set-line "spoiled-set" set) (import (tuna)) (use-plugin spoiler))]
         [home (home "spoiled")])
    (do ([i 0 (+ i 1)]) ((= i 3))
      (let-values ([(result errors) (start home forms '())])
        (check (plugins-test:contains? errors "failed with status 3: no compiler"))))
    (check-equal? 3 (attempts home))))

(test "a library only half fetched is thrown away and fetched whole"
  (let* ([commit (library! "chez-half" '())]
         [set (set! "half-set" "chez-half" commit '("halved") '())]
         [forms `(,(set-line "half-set" set) (import (tuna)) (use-plugin halved))]
         [home (home "half")])
    (gone! "chez-half-sub")
    (let-values ([(result errors) (start home forms '())])
      (check (plugins-test:contains? errors "needs library chez-half: git failed for")))
    (check-equal? 0 (attempts home))
    (back! "chez-half-sub")
    (let-values ([(result errors) (start home forms '((halved:who)))])
      (check-equal? '(built) result))))

(test "remove-unused! keeps what was fetched of a library the configuration asks for and cannot build, and deletes it once nothing asks"
  (let* ([commit (library! "chez-pruned" failing)]
         [set (set! "pruned-set" "chez-pruned" commit '("pruned") '())]
         [home (home "prune")]
         [folder (plugins-test:store-path home "libraries" "chez-pruned" commit)]
         [asking `(,(set-line "pruned-set" set) (import (tuna) (plugins)) (use-plugin pruned) (plugins:remove-unused!))])
    (let-values ([(result errors) (start home asking '())])
      (check (file-exists? (string-append folder "/sub/file"))))
    (gone! "chez-pruned" "chez-pruned-sub" "pruned-set")
    (let-values ([(result errors) (start home asking '())])
      (check (plugins-test:contains? errors "failed with status 3"))
      (check (not (plugins-test:contains? errors "Fetching"))))
    (let-values ([(result errors) (start home `((import (tuna) (plugins)) (plugins:remove-unused!)) '())])
      (check-equal? #f (file-exists? folder)))))

(define five '("one" "two" "three" "four" "five"))

(test "a library five plugins ask for is tried once, and told once with every plugin that goes without"
  (let* ([commit (library! "chez-five" failing)]
         [set (set! "five-set" "chez-five" commit five
                (list (plugins-test:plugin-file "after" '((import (one)) (define (who) "after")))
                      (plugins-test:plugin-file "apart" '((define (who) "apart")))))]
         [forms `(,(set-line "five-set" set)
                  (import (tuna) (plugins))
                  ,@(map (lambda (name) `(use-plugin ,(string->symbol name))) five)
                  (use-plugin after)
                  ;; A plugin reached only now resolves the libraries again.
                  (plugins:eval-form '(import (apart))))]
         [home (home "five")])
    (let-values ([(result errors) (start home forms '((apart:who)))])
      (check-equal? '("apart") result)
      (check-equal? 1 (length (reports errors)))
      (check (plugins-test:contains? errors
               "! use-plugin: plugins one, two, three, four, five need library chez-five: the build of library chez-five failed with status 3: no compiler"))
      (check (plugins-test:contains? errors "; nor what imports them: after")))
    (check-equal? 1 (attempts home))
    (plugins-test:write-scenario-init! home forms)
    (let-values ([(status output errors) (plugins-test:run-scenario home '("--install"))])
      (check-equal? 1 status)
      (let ([told (filter (lambda (line) (plugins-test:contains? line "cannot be installed"))
                    (append (lines output) (lines errors)))])
        (check-equal? 1 (length told))
        (check (plugins-test:contains? (car told) "library chez-five cannot be installed: the build"))
        (check (plugins-test:contains? (car told) "not loaded: one, two, three, four, five"))))))

;; A system() that runs git and its tar and nothing else: as where no process can be
;; made, or, with NO_SHELL set, as where there is no shell.
(define refusing-system
  "#define _GNU_SOURCE
#include <dlfcn.h>
#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
/* Apple's git, an arm64e program, cannot start with this library inserted. */
__attribute__((constructor)) static void uninherited(void) {
  unsetenv(\"DYLD_INSERT_LIBRARIES\");
  unsetenv(\"LD_PRELOAD\");
}
static int refusing(const char *command) {
  if (strstr(command, \"'git'\") || strstr(command, \"'tar'\")) {
#ifdef __APPLE__
    return system(command);
#else
    return ((int (*)(const char *))dlsym(RTLD_NEXT, \"system\"))(command);
#endif
  }
  if (getenv(\"NO_SHELL\")) return 127 << 8;
  if (getenv(\"ASKED\") && !strcmp(command, \"exit 0\")) {
    FILE *asked = fopen(getenv(\"ASKED\"), \"a\");
    fputs(\"asked\\n\", asked);
    fclose(asked);
  }
  errno = 0;
  return -1;
}
#ifdef __APPLE__
__attribute__((used, section(\"__DATA,__interpose\")))
static struct { const void *with, *replaced; } interposed[] = {{(const void *)refusing, (const void *)system}};
#else
int system(const char *command) { return refusing(command); }
#endif
")

(define (refusing-library)
  (let ([source (plugins-test:home-path "refusing.c")] [library (plugins-test:home-path "refusing.so")])
    (plugins-test:write-file! source refusing-system)
    (let-values ([(status output)
                  (run-program (plugins:c-compiler)
                    (append (list "-shared" "-fPIC" "-o" library source)
                      (if (eq? plugins:system 'macos) '() '("-ldl"))))])
      (unless (eqv? status 0) (errorf 'refusing-library "~a" output)))
    library))

(test "where no program can be started, the plugin that goes without is told so in the same words whatever the system answers, and nothing is built or fetched again"
  (let* ([commit (library! "chez-refused" failing)]
         [set (set! "refused-set" "chez-refused" commit '("refused") '())]
         [forms `(,(set-line "refused-set" set) (import (tuna)) (use-plugin refused))]
         [preload (list (cons (if (eq? plugins:system 'macos) "DYLD_INSERT_LIBRARIES" "LD_PRELOAD") (refusing-library)))])
    (for-each
      (lambda (name extra)
        (let ([home (home name)])
          (define (refused)
            (let-values ([(result errors) (start home forms '() extra)])
              (check-equal?
                '("! use-plugin: plugin refused needs library chez-refused: no program can be started to build library chez-refused")
                (reports errors))
              (check (not (plugins-test:contains? errors "Building")))
              errors))
          (refused)
          (check (not (plugins-test:contains? (refused) "Fetching")))
          (check-equal? 0 (attempts home))))
      '("no-process" "no-shell")
      (list preload (cons '("NO_SHELL" . "1") preload)))))

(define (preload)
  (list (cons (if (eq? plugins:system 'macos) "DYLD_INSERT_LIBRARIES" "LD_PRELOAD") (refusing-library))))

(test "a library with a build clause and nothing built is not fetched where no program can be started, which is asked once, and one built serves there"
  (let* ([first (library! "chez-unbuilt" '())]
         [second (library! "chez-unasked" '())]
         [set (set! "unbuilt-set" "chez-unbuilt" first '("unbuilt") '() '(build "true"))]
         [also (set! "unasked-set" "chez-unasked" second '("unasked") '() '(build "true"))]
         [forms `(,(set-line "unbuilt-set" set) (source also (git ,(plugins-test:remote-url "unasked-set")) (commit ,also))
                  (import (tuna)) (use-plugin unbuilt) (use-plugin unasked))]
         [home (home "unbuilt")]
         [asked (plugins-test:scenario-file home "asked")])
    (let-values ([(result errors) (start home forms '() (cons (cons "ASKED" asked) (preload)))])
      (check-equal?
        '("! use-plugin: plugin unasked needs library chez-unasked: no program can be started to build library chez-unasked"
          "! use-plugin: plugin unbuilt needs library chez-unbuilt: no program can be started to build library chez-unbuilt")
        (reports errors)))
    (check-equal? 1 (length (lines (plugins-test:read-file asked))))
    (check-equal? '()
      (filter (lambda (file) (or (plugins-test:contains? file "chez-unbuilt") (plugins-test:contains? file "chez-unasked")))
        (append (plugins-test:files-under (plugins-test:store-path home "repositories"))
                (plugins-test:files-under (plugins-test:store-path home "libraries")))))
    (let-values ([(result errors) (start home forms '((unbuilt:who)))])
      (check-equal? '(built) result))
    (let-values ([(result errors)
                  (start home `(,(library-line "chez-unbuilt" (substring first 0 10) '(build "true")) ,@forms)
                    '((unbuilt:who) (unasked:who)) (preload))])
      (check-equal? '() (reports errors))
      (check-equal? '(built built) result))))

(test "a line evaluated again after the start tells again why its plugin is not there"
  (let* ([commit (library! "chez-again" failing)]
         [set (set! "again-set" "chez-again" commit '("again") '())]
         [home (home "again")])
    (plugins-test:write-scenario-init! home
      `(,(set-line "again-set" set)
        (import (tuna) (plugins))
        (use-plugin again)
        (advice-add! plugins:configuration-loaded
          (lambda (next)
            (next)
            (call-as-owner '(init)
              (lambda ()
                (guard (c [#t (display "told again\n")]) (plugins:eval-form '(use-plugin again)))))
            (exit)))))
    (let-values ([(status output errors) (plugins-test:run-scenario home '())])
      (check (plugins-test:contains? output "told again"))
      (check-equal? 1 (length (reports errors))))))
