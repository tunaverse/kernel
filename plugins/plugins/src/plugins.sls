#!kernel
(plugin plugins)
(import (plugins files) (plugins installs) (plugins library-lines) (plugins conditions) (plugins lines)
        (plugins store) (plugins locks) (plugins process) (plugins system) (plugins steps) (plugins objects) (plugins use-plugin)
        (kernel program) (only (lang language) call-with-library-lock lang-file? lang-text? language-library-name) (only (ansi) tty?)
        (plugins scripts) (only (plugins plugin-forms) eval-plugin-form compile-plugin-form call-placing-errors) (only (kernel modules) made-plugin?) (rename (only (chezscheme) load) (load chez:load)))

(define %kernel-module-file module-file)

(module %manager (start-plugins! read-configuration! configuration-line read-repl-form! raise-line-failure
                  reach-names! reach-failure configuration-file module-file-of module-plugin-source
                  install-plugin! remove-plugin! remove-unused-plugins! reached-plugins plugin-commit
                  available-plugins plugin-entries plugin-history
                  make-update-all-plan make-source-update-plan make-plugin-update-plan make-go-back-plan
                  check-plan! check-plan-showing-steps! apply-plan! install-everything! failure-text seconds-since count-text
                  update-plan? update-plan-changes update-plan-switches update-plan-pinned
                  plugin-entry? plugin-entry-name plugin-entry-source plugin-entry-commit plugin-entry-reason plugin-entry-also-in
                  source-switch? source-switch-name source-switch-from source-switch-to
                  store-folder own-c-compiler compiled-folder-of source-names-in-order skip-text passed-over-reason skip-condition file-skip-cause! file-reached-plugins folder-path-plugin
                  matching-kernel-source list-folders! running-folders stop-telling-of-compiles! form-imports forget-origin!)
  (define main-thread (get-thread-id))

  (define (check-main-thread who)
    (unless (eqv? (get-thread-id) main-thread)
      (assertion-violation who "only the main thread installs and removes plugins")))

  ;; Every resolution meets the same warnings again, so each is reported
  ;; once per process.
  (define reported-texts (make-hashtable string-hash string=?))

  (define (report-warning-once who message . irritants)
    (let ([text (apply format message irritants)])
      (unless (hashtable-contains? reported-texts text)
        (hashtable-set! reported-texts text #t)
        (apply report-warning who message irritants))))

  (define (failure-text c)
    (if (condition? c)
        (condition-text (apply condition (remp who-condition? (simple-conditions c))))
        (condition-text c)))

  (define (wrapped-failure who text c)
    (condition (make-error) (make-who-condition who)
      (make-message-condition (format "~a: ~a" text (failure-text c)))))

  (define (symbol<? a b) (string<? (symbol->string a) (symbol->string b)))

  ;;; Where things are

  (define program #f)
  (define home #f)
  (define homes '())
  (define configuration-file* #f)
  (define lib-root #f)
  (define store-root #f)
  (define cache-root #f)
  (define compiled-root #f)
  (define test-run? #f)
  (define kernel-directories '())

  (define (configuration-file) configuration-file*)

  ;; A key made from a path, so a name that must hold for every run with
  ;; one configuration, as its compiled folder's, is made from the path.
  (define (path-key path)
    (let ([hash (fold-left (lambda (hash byte) (bitwise-and (* (bitwise-xor hash byte) #x100000001b3) #xffffffffffffffff))
                           #xcbf29ce484222325 (bytevector->u8-list (string->utf8 path)))])
      (let ([digits (string-downcase (number->string hash 16))])
        (string-append (make-string (fx- 16 (string-length digits)) #\0) digits))))

  ;; Every program compiles this module once, with the rest of what it
  ;; carries, so the text made then names the program: two builds of one
  ;; commit, and one path holding another program after an update, differ
  ;; in it. What the user's modules compile to for one is of no use to
  ;; another, and in one folder each start would compile them again for
  ;; its own.
  (define-syntax name-made-when-compiled
    (lambda (x) (gensym->unique-string (gensym))))

  (define program-identity (name-made-when-compiled))

  (define (start-plugins! program* home* configuration data cache store compiled test?)
    (set! program program*)
    (set! home home*)
    (set! homes (home-folders home))
    (set! configuration-file* configuration)
    (set! lib-root (string-append (path-parent configuration) "/lib"))
    ;; A folder of its own, since plugins keep their data beside it and
    ;; pruning deletes what it does not know.
    (set! store-root (or store (string-append data "/store")))
    (set! cache-root cache)
    (set! compiled-root (if compiled (format "~a/~a" compiled program-identity) (compiled-folder-of configuration)))
    (set! test-run? test?)
    (set! kernel-directories (library-directories))
    (set-output-folder! cache)
    (when (file-directory? compiled-root) (hold-compiled-folder!))
    (manage-objects! (path-parent program) program-identity (string-append compiled-root "/program") new-object-file!))

  (define (store-folder) store-root)

  (define (own-c-compiler) (program-c-compiler program))

  (define (compiled-folder-of configuration)
    (format "~a/compiled/~a/~a" cache-root program-identity (path-key configuration)))

  ;; Held shared while this process runs, so no other prunes the folder under
  ;; it: the lock, #f, or #t where the system has none to give. The lock is
  ;; the folder's own, so a start writes no file for it.
  (define held-compiled-folder #f)

  (define (unlock-compiled-folder!)
    (when (fixnum? held-compiled-folder) (unlock-file! held-compiled-folder))
    (set! held-compiled-folder #f))

  (define (hold-compiled-folder!)
    (unlock-compiled-folder!)
    (set! held-compiled-folder (guard (c [(error? c) #t]) (try-lock-folder! compiled-root 'shared))))

  ;; A process that prunes takes the lock before it deletes, so it may have
  ;; deleted the folder between its making here and its locking.
  (define (make-compiled-folder!)
    (let retry ([tries 1000])
      (unless (guard (c [(and (i/o-error? c) (> tries 0)) #f])
                (make-folders! (string-append compiled-root "/new"))
                (hold-compiled-folder!)
                (and held-compiled-folder (file-directory? (string-append compiled-root "/new"))))
        (when (> tries 0) (retry (- tries 1)))))
    (let ([file (string-append compiled-root "/configuration")])
      (unless (file-exists? file) (write-file-atomically! file (format "~s\n" configuration-file*)))))

  (define keeping? #t)

  ;; The compiled folder is made by the first compile, so a start that
  ;; compiles nothing writes nothing.
  (define (new-object-file!)
    (define (file folder) (format "~a/~a.new" folder (gensym->unique-string (gensym))))
    (tell-of-long-compile!)
    (let ([kept (file (string-append compiled-root "/new"))])
      (when keeping?
        (guard (c [(i/o-error? c)
                   (set! keeping? #f)
                   (tell (format "compiled code cannot be kept in ~a, so each start compiles it again" compiled-root))])
          (unless (and held-compiled-folder (file-directory? (path-parent kept))) (make-compiled-folder!))
          (close-port (open-file-output-port kept))))
      (values (if keeping? kept (file (or (getenv "TMPDIR") "/tmp"))) keeping?)))

  (define compiling-since #f)
  (define told-of-compile? #f)

  ;; Only a start that is held up says why: a running process compiles what
  ;; its user imports, now and then.
  (define (stop-telling-of-compiles!) (set! told-of-compile? #t))

  ;; For a person who waits at a terminal, not for a program that reads
  ;; what the program prints; an install shows its own steps.
  (define (tell-of-long-compile!)
    (unless compiling-since (set! compiling-since (current-time 'time-monotonic)))
    (unless (or told-of-compile? (showing-steps?) (not (tty? 2)) (< (seconds-since compiling-since) 2))
      (stop-telling-of-compiles!)
      (tell "compiling modules that are new or changed, which is done once")))

  ;; Said in the middle of an import, where a report's advice could not
  ;; run.
  (define (tell text)
    (fprintf (console-error-port) "~a: ~a\n" program-name text)
    (flush-output-port (console-error-port)))

  ;; start and plugins load before any line is read, and test-runner may
  ;; load before one too, so the program carries them; the kernel lists
  ;; each shipped plugin's root. No line replaces the first two, and a
  ;; source that merely holds one of the three replaces none: the kernel's
  ;; repository, a source like any other, holds two of them.
  (define fixed-ids '(start plugins))
  (define carried-ids '(start plugins test-runner))

  (define (kernel-root-id root)
    (let ([source (car root)])
      (and (string=? (path-last source) "src")
           (string->symbol (path-last (path-parent source))))))

  (define (shipped-folder id)
    (let ([root (find (lambda (root) (eq? (kernel-root-id root) id)) kernel-directories)])
      (and root (path-parent (car root)))))

  ;;; Listing folders

  ;; A listing chooses folders as a start does, from what is installed
  ;; alone. The process exits after it, since what it chose is not what it runs.
  (define listing? #f)

  (define (check-installing! who what)
    (when listing? (errorf who "~a is not installed; ~a --install installs it" what program-name)))

  (define (report-left-out! c)
    (when listing? (report-warning-once 'plugins "left out: ~a" (failure-text c))))

  ;;; Lines

  (define (local-folder folder) (normal-path (expand-home folder home)))

  (define (git-address url) (expand-home url home))

  (define (module-file root name)
    (let ([base (format "~a/~a~{/~a~}" root (car name) (cdr name))])
      (find file-exists? (map (lambda (extension) (string-append base extension)) (source-extensions)))))

  (define (module-name? x) (and (list? x) (pair? x) (for-all symbol? x)))

  (define (configuration-text)
    (if (file-exists? configuration-file*) (read-text-file configuration-file*) ""))

  ;; A read error ends the configuration where it stands, as when it runs.
  (define (text-forms text) (map stripped (annotated-text-forms text configuration-file*)))

  (define (stripped form) (if (annotation? form) (annotation-stripped form) form))

  (define (annotated-text-forms text path)
    (let ([next (form-reader text path)])
      (let loop ([forms '()])
        (let ([form (guard (c [(lexical-violation? c) (eof-object)]) (next))])
          (if (eof-object? form)
              (reverse forms)
              (loop (cons form forms)))))))

  (define (first-lines forms line? id who)
    (let loop ([forms forms] [lines '()])
      (cond
        [(null? forms) (reverse lines)]
        [(not (line? (car forms))) (loop (cdr forms) lines)]
        [(find (lambda (line) (eq? (id line) (id (car forms)))) lines)
         (report
           (condition (make-error) (make-who-condition who)
             (make-message-condition (format "a second line for ~a" (id (car forms))))))
         (loop (cdr forms) lines)]
        [else (loop (cdr forms) (cons (car forms) lines))])))

  ;; Lines are read as data before anything runs, so every name the
  ;; configuration reaches is installed, and every library chosen, before
  ;; its first form.
  (define configuration-forms '())
  (define configuration-plugin-forms '())
  (define configuration-sources '())
  (define configuration-lines '())
  (define configuration-library-lines '())
  (define repl-sources '())
  (define repl-lines '())
  (define repl-library-lines '())

  (define (configuration-line id)
    (find (lambda (line) (eq? (line-name line) id)) configuration-lines))

  (define (plugin-line id)
    (or (find (lambda (line) (eq? (line-name line) id)) repl-lines)
        (configuration-line id)))

  ;; A source typed at the REPL counts until the program exits, after the
  ;; configuration's.
  (define (all-sources)
    (append (remp (lambda (s) (find (lambda (r) (eq? (line-name r) (line-name s))) repl-sources)) configuration-sources)
            repl-sources))

  (define (find-source name) (find (lambda (s) (eq? (line-name s) name)) (all-sources)))

  (define (replaced-line line lines)
    (append (remp (lambda (known) (eq? (cadr known) (cadr line))) lines) (list line)))

  (define (read-repl-form! form)
    (cond
      [(source-line? form) (set! repl-sources (replaced-line form repl-sources)) (forget-origins!) #t]
      [(plugin-line? form) (set! repl-lines (replaced-line form repl-lines)) (forget-origin! (line-name form)) #t]
      [(library-line? form)
       (set! repl-library-lines (replaced-line form repl-library-lines))
       (call-resolving 'library (lambda () (resolve-libraries!) (set-roots!)))
       #t]
      [else #f]))

  ;; A line that could not be resolved raises where it is evaluated, so
  ;; the report names the line and its place.
  (define line-failures (make-hashtable equal-hash equal?))

  ;; Chez's library form names its library with a list, so a symbol there
  ;; is always a library line.
  (define (raise-line-failure form)
    (let ([failure (cond
                     [(plugin-line? form) (reach-failure (list (line-name form)))]
                     [(library-line? form) (hashtable-ref line-failures (cons 'library (library-line-id form)) #f)]
                     [(and (pair? form) (eq? (car form) 'library) (pair? (cdr form)) (symbol? (cadr form)))
                      (condition (make-syntax-violation form #f) (make-who-condition 'library)
                        (make-message-condition
                          "expected an id and clauses (git url) with (commit hex), (local folder), (library-directories root ...) or (build program argument ...)"))]
                     [else #f])])
      (when failure (raise failure))))

  ;;; Sources and origins

  ;; One operation, such as a start or an update, fetches each repository
  ;; at most once.
  (define fetched (make-hashtable string-hash string=?))

  (define (begin-operation!) (hashtable-clear! fetched))

  (define (repository-revision! who url commit branch)
    (call-off-main
      (lambda ()
        (let* ([present? (repository-present? store-root url)]
               [known (and present? commit (repository-commit store-root url commit))])
          (unless known (check-installing! who (format "~a~@[ at ~a~]" url commit)))
          (or known
              (let ([fetch? (and present? (not (hashtable-contains? fetched url)))])
                (update-repository! who store-root url fetch? void)
                (hashtable-set! fetched url #t)
                (or (if commit (repository-commit store-root url commit) (branch-commit store-root url branch))
                    (if commit
                        (errorf who "commit ~a not found in ~a" commit url)
                        (errorf who "~a has no branch ~a" url (or branch "by default"))))))))))

  ;; A line's own commit names the source that holds it: a source whose
  ;; clone lacks the commit does not hold the plugin, so the next is tried.
  (define (commit-on-disk url commit)
    (call-off-main (lambda () (and (repository-present? store-root url) (repository-commit store-root url commit)))))

  (define (commit-after-fetch url commit)
    (check-installing! 'use-plugin (format "commit ~a" commit))
    (call-off-main
      (lambda ()
        (unless (hashtable-contains? fetched url)
          (update-repository! 'use-plugin store-root url (repository-present? store-root url) void)
          (hashtable-set! fetched url #t))
        (repository-commit store-root url commit))))

  (define (commit-named url commit) (repository-revision! 'use-plugin url commit #f))

  (define source-commits (make-eq-hashtable))

  (define (source-commit! s)
    (let ([known (hashtable-ref source-commits (line-name s) #f)])
      (cond
        [(not known)
         (let ([found (guard (c [#t (cons 'failed (wrapped-failure 'source (format "source ~a" (line-name s)) c))])
                        (repository-revision! 'source (git-address (line-clause s 'git)) (line-clause s 'commit)
                          (line-clause s 'branch)))])
           (hashtable-set! source-commits (line-name s) found)
           (source-commit! s))]
        [(pair? known) (raise (cdr known))]
        [else known])))

  (define listings (make-hashtable equal-hash equal?))

  (define (whole-listing url commit)
    (let ([key (cons url commit)])
      (or (hashtable-ref listings key #f)
          (let ([found (call-off-main (lambda () (repository-listing 'source store-root url commit (source-extensions))))])
            (hashtable-set! listings key found)
            found))))

  ;; A source may hold the plugins of several programs, and two programs may
  ;; each have a plugin of one name. A language this program has, from lib/, a
  ;; plugin with a line or a library, is not another program.
  (define (other-line? line)
    (and (string? line) (lang-text? line) (not (own-line? line))
         (let* ([name (let loop ([i 2])
                        (if (or (fx= i (string-length line)) (char-whitespace? (string-ref line i)))
                            (substring line 2 i)
                            (loop (fx+ i 1))))]
                [library (guard (c [(violation? c) #f]) (language-library-name name))])
           (not (and library
                     (or (module-file lib-root library) (plugin-line (car library)) (member library (library-list)) (source-on-disk library)))))))

  (define (source-listing url commit)
    (remp (lambda (entry) (other-line? (caddr entry))) (whole-listing url commit)))

  (define-record-type origin
    (nongenerative)
    (sealed #t)
    (fields name kind address dir commit tree source folder))

  (define (origin-root o) (string-append (origin-folder o) "/src"))
  (define (origin-tests-root o) (string-append (origin-folder o) "/tests/lib"))

  (define (origin-compiled o)
    (case (origin-kind o)
      [(git) (format "~a/plugins/~a/~a" compiled-root (origin-name o) (origin-tree o))]
      [else (format "~a/local/~a-~a" compiled-root (origin-name o) (path-key (origin-folder o)))]))

  (define (store-plugin-folder name tree) (format "~a/plugins/~a/~a" store-root name tree))

  (define (local-first-line folder name)
    (let ([file (module-file (string-append folder "/src") (list name))]) (and file (line-of file))))

  (define (holds-locally? folder name)
    (let ([line (local-first-line folder name)]) (and line (not (other-line? line)))))

  ;; Agrees with repository-listing, which finds a git source's plugins by
  ;; the same rule.
  (define (folder-path-plugin folder path)
    (and (string=? (path-first path) "plugins")
         (let* ([rest (path-rest path)]
                [name (if (string=? (path-first rest) "") rest (path-first rest))])
           (and (not (string=? name ""))
                (holds-locally? (format "~a/plugins/~a" folder name) (string->symbol name))
                (string->symbol name)))))

  ;; Whether a source holds a plugin is read at the commit the plugin
  ;; would run at, its line's own, else the source's, so a line can take a
  ;; plugin a later commit adds.
  (define (source-origin name s line find-commit)
    (let ([local (line-clause s 'local)])
      (if local
          (let ([folder (format "~a/plugins/~a" (local-folder local) name)])
            (and (holds-locally? folder name)
                 (make-origin name 'local (local-folder local) (format "plugins/~a" name) #f #f (line-name s) folder)))
          (let* ([url (git-address (line-clause s 'git))]
                 [commit (let ([own (and line (line-clause line 'commit))])
                           (if own (find-commit url own) (source-commit! s)))]
                 [tree (and commit (let ([entry (assq name (source-listing url commit))]) (and entry (cadr entry))))])
            (and tree
                 (make-origin name 'git url (format "plugins/~a" name) commit tree (line-name s)
                   (store-plugin-folder name tree)))))))

  ;; The first line of another program's plugin of the name, or #f.
  (define (passed-over-line name s)
    (guard (c [(not (cancelled? c)) #f])
      (let* ([local (line-clause s 'local)]
             [line (if local
                       (local-first-line (format "~a/plugins/~a" (local-folder local) name) name)
                       (let ([entry (assq name (whole-listing (git-address (line-clause s 'git)) (source-commit! s)))])
                         (and entry (caddr entry))))])
        (and (other-line? line) line))))

  (define (passed-over-text name sources)
    (let ([line (exists (lambda (s) (passed-over-line name s)) sources)])
      (if line (format " for ~a, only one that starts ~a" program-title line) "")))

  ;; Chez would say only that there is no library of the name.
  (define (passed-over-reason name)
    (and (eq? (hashtable-ref origins (car name) #f) 'none)
         (not (made-plugin? name)) (not (module-file-of name)) (not (member name (library-list)))
         (let ([text (passed-over-text (car name) (all-sources))])
           (and (not (string=? text "")) (format "no source holds ~a~a" (car name) text)))))

  (define (line-origin line)
    (let ([name (line-name line)] [dir (line-clause line 'dir)])
      (cond
        [(line-clause line 'local)
         => (lambda (local)
              (let ([folder (if dir (string-append (local-folder local) "/" dir) (local-folder local))])
                (make-origin name 'local (local-folder local) dir #f #f #f folder)))]
        [else
         (let* ([url (git-address (line-clause line 'git))]
                [commit (repository-revision! 'use-plugin url (line-clause line 'commit) (line-clause line 'branch))]
                [tree (or (call-off-main (lambda () (repository-tree store-root url commit dir)))
                          (errorf 'use-plugin "~a has no folder ~a at ~a" url dir commit))])
           (make-origin name 'git url dir commit tree #f (store-plugin-folder name tree)))])))

  ;; The form that makes the plugin may not have run yet.
  (define (made-by-configuration? id)
    (member (list id) (map (lambda (form) (plugin-form-name (stripped form))) configuration-plugin-forms)))

  ;;; The kernel's own plugins

  ;; Nearly every plugin imports one of them, so a configuration that names
  ;; no source of theirs is told so once, before any form runs.
  (define unsourced '())

  ;; An update checks a copy of the configuration, so the path is not the
  ;; user's, though the name is.
  (define (unsourced-text names)
    (format "~{~a~^, ~} ~a, and no source in ~a holds ~a; add this line: ~a" names
      (if (null? (cdr names)) "is a plugin of the kernel's" "are plugins of the kernel's") (path-last configuration-file*)
      (if (null? (cdr names)) "it" "them")
      (if kernel-address
          (format "~s" `(source kernel (git ,kernel-address) (commit ,kernel-commit)))
          "(source kernel (git \"the address of the kernel's repository\"))")))

  ;; The checkout the program was built in and runs from, or #f.
  (define (kernel-checkout)
    (let ([tree (path-parent (path-parent (path-parent program)))])
      (and (module-file (string-append tree "/plugins/plugins/src") '(plugins)) tree)))

  ;; A source of the kernel's plugins as this program's kernel has them, for
  ;; what runs with no configuration of the user's, such as tests. Pinned, so
  ;; that a test of an update does not move it.
  (define (matching-kernel-source)
    (cond
      [(kernel-checkout) => (lambda (tree) `(source kernel (local ,tree)))]
      [(not kernel-address)
       (errorf 'plugins:kernel-source "~a runs outside the checkout it was built in, whose kernel has no address" program-title)]
      [else
       (guard (c [(not (cancelled? c))
                  (errorf 'plugins:kernel-source "~a runs outside the checkout it was built in, and commit ~a of its kernel cannot be fetched from ~a: ~a"
                    program-title kernel-commit kernel-address (failure-text c))])
         (repository-revision! 'plugins:kernel-source kernel-address kernel-commit #f))
       `(source kernel (git ,kernel-address) (commit ,kernel-commit) (pin))]))

  (define (find-origin name)
    (let ([line (plugin-line name)])
      (cond
        [(memq name fixed-ids)
         (and line (errorf 'use-plugin "~a loads before any line is read, so only ~a --start=FOLDER replaces it" name program-name))]
        [(and line (or (line-clause line 'git) (line-clause line 'local))) (line-origin line)]
        [(and line (line-clause line 'source))
         => (lambda (s)
              (let ([source (or (find-source s) (errorf 'use-plugin "no source is named ~a" s))])
                (or (source-origin name source line commit-named)
                    (errorf 'use-plugin "source ~a holds no plugin ~a~a" s name (passed-over-text name (list source))))))]
        [(and (memq name carried-ids) (not (and line (line-clause line 'commit))) (shipped-folder name))
         => (lambda (folder) (make-origin name 'shipped #f #f #f #f #f folder))]
        [(exists (lambda (s) (source-origin name s line commit-on-disk)) (all-sources))]
        [(and line (line-clause line 'commit) (exists (lambda (s) (source-origin name s line commit-after-fetch)) (all-sources)))]
        [(shipped-folder name)
         => (lambda (folder) (make-origin name 'shipped #f #f #f #f #f folder))]
        [(and (memq name kernel-plugins) (not (made-by-configuration? name)))
         (set! unsourced (cons name unsourced))
         (errorf 'use-plugin "~a" (unsourced-text (list name)))]
        [(and line (not (made-by-configuration? name))) (errorf 'use-plugin "no source holds ~a~a" name (passed-over-text name (all-sources)))]
        [else #f])))

  ;;; Installing what the walk reaches

  (define (build-log-folder) (string-append cache-root "/builds"))

  ;; A build may write the plugin's main module, so it is looked for after
  ;; the build.
  (define (check-main-module who name root)
    (unless (module-file root (list name))
      (errorf who "plugin ~a holds no module (~a)" name name)))

  ;; The kernel's lookup tries, in order, every root holding a name's
  ;; first part, so a plugin holding a module another plugin is named for
  ;; would replace that plugin's module unseen.
  (define (check-own-names! who name folder)
    (define extensions (sort (lambda (a b) (fx> (string-length a) (string-length b))) (source-extensions)))
    (define (check root owner)
      (when (file-directory? root)
        (for-each
          (lambda (entry)
            (let ([path (string-append root "/" entry)] [part (or (strip-extension entry extensions) entry)])
              (unless (or (string-prefix? "." entry) (string=? part owner)
                          (not (if (file-directory? path) (pair? (library-files path)) (library-file? path))))
                (let ([plugin (test-base (string->symbol part))])
                  (errorf who "plugin ~a holds the module ~s, which only ~a may hold" name
                    (list (string->symbol part))
                    (if plugin (format "the tests of plugin ~a" plugin) (format "plugin ~a" part)))))))
          (directory-list root))))
    (check (string-append folder "/src") (symbol->string name))
    (check (string-append folder "/tests/lib") (format "~a-test" name)))

  ;; Each folder's shared lock is held while this process runs, so no other
  ;; process prunes the folder under it.
  (define held (make-hashtable string-hash string=?))

  (define (usable? folder)
    (or (hashtable-contains? held folder) (and listing? (entry-built? folder))))

  (define (install-origin! who o)
    (case (origin-kind o)
      [(git)
       (unless (usable? (origin-folder o))
        (check-installing! who (format "plugin ~a" (origin-name o)))
        (note-phase! (symbol->string (origin-name o)))
        (let ([fd (call-off-main
                   (lambda ()
                     (use-entry! who (origin-folder o)
                       (lambda (folder)
                         (update-repository! who store-root (origin-address o) #f
                           (lambda ()
                             (fill-plugin-folder! who store-root (origin-address o) (origin-commit o) (origin-dir o) folder)))
                         (run-build! who 'plugin (origin-name o) folder #f program
                           (format "~a/~a.log" (build-log-folder) (origin-name o)))
                         (check-main-module who (origin-name o) (string-append folder "/src"))))))])
          (guard (c [#t (unlock-file! fd) (raise c)])
            (check-own-names! who (origin-name o) (origin-folder o)))
          (hashtable-set! held (origin-folder o) fd)))]
      [(local)
       (check-main-module who (origin-name o) (origin-root o))
       (check-own-names! who (origin-name o) (origin-folder o))]
      [else (void)]))

  ;; A local folder is its author's working tree, so it is built only by
  ;; --install and test runs, never at start.
  (define (build-local! o)
    (when (eq? (origin-kind o) 'local)
      (call-off-main
        (lambda ()
          (run-build! 'install 'plugin (origin-name o) (origin-folder o) #f program
            (format "~a/~a.log" (build-log-folder) (origin-name o)))))))

  (define origins (make-eq-hashtable))
  (define reached-order '())
  (define reasons (make-eq-hashtable))
  (define visited (make-hashtable equal-hash equal?))

  ;; A loaded plugin keeps its code until the program starts again, so the origin
  ;; it loaded from stays.
  (define (loaded-origin? o)
    (and (origin? o)
         ;; Not module-file-of: a module put in lib/ since the kernel listed
         ;; the roots must be seen here.
         (exists (lambda (name) (and (eq? (car name) (origin-name o)) (under? (origin-folder o) (source-on-disk name))))
                 (loaded-modules))))

  (define (forget-origin! name)
    (let ([o (hashtable-ref origins name #f)])
      (unless (loaded-origin? o)
        (hashtable-delete! origins name)
        (hashtable-clear! skip-causes)
        (let-values ([(names imports) (hashtable-entries visited)])
          (vector-for-each (lambda (n) (when (eq? (car n) name) (hashtable-delete! visited n))) names)))))

  (define (forget-origins!)
    (hashtable-clear! source-commits)
    (hashtable-clear! visited)
    (hashtable-clear! skip-causes)
    (for-each forget-origin! (vector->list (hashtable-keys origins)))
    (set! unsourced '())
    (set! reached-order (filter (lambda (name) (hashtable-contains? origins name)) reached-order)))

  (define (under? folder path)
    (and path (string-prefix? (string-append folder "/") path)))

  (define (plugin-origin! name why)
    (let ([known (hashtable-ref origins name #f)])
      (cond
        [(made-plugin? (list name)) #f]
        [(origin? known) known]
        [(pair? known) #f]
        [(skipped-plugin? known) #f]
        [(eq? known 'none) #f]
        [else
         (guard (c [(not (cancelled? c))
                    (report-left-out! c)
                    (hashtable-set! origins name (cons 'failed c))
                    (note-reached! name why)
                    #f])
           (let ([o (find-origin name)])
             (cond
               [(not o) (hashtable-set! origins name 'none) #f]
               [(origin-systems o)
                => (lambda (systems)
                     (if (runs-on? systems host-system)
                         (reach-origin! name why o)
                         (begin
                           (hashtable-set! origins name (make-skipped-plugin o systems))
                           (note-reached! name why)
                           #f)))]
               [else (reach-origin! name why o)])))])))

  (define (reach-origin! name why o)
    (install-origin! 'use-plugin o)
    (hashtable-set! origins name o)
    (note-reached! name why)
    o)

  ;;; Plugins for other systems

  (define-record-type skipped-plugin
    (nongenerative)
    (sealed #t)
    (fields origin systems))

  (define manifest-names (list (string-append program-name ".manifest") "kernel.manifest"))

  ;; The path and text of the manifest beside an origin's plugin, or of its
  ;; tests. A plugin for another system is never taken out of its clone, so
  ;; its line is read there; a built folder is read instead, since a git
  ;; process per plugin would cost every start.
  (define (manifest o tests?)
    (let* ([in-clone? (and (eq? (origin-kind o) 'git) (not (entry-built? (origin-folder o))))]
           [text-of (lambda (path)
                      (if in-clone?
                          (call-off-main (lambda () (repository-file store-root (origin-address o) (origin-tree o) path)))
                          (let ([file (format "~a/~a" (origin-folder o) path)]) (and (file-exists? file) (read-text-file file)))))]
           [folder (if tests? "tests/" "")]
           [found (filter cdr (map (lambda (name) (cons name (text-of (string-append folder name)))) manifest-names))])
      (cond
        [(null? found) (values #f #f)]
        [(null? (cdr found))
         ;; Whoever has the plugin's folder can mend it; a user of its
         ;; repository could not.
         (when (and (eq? (origin-kind o) 'local) (string=? (caar found) (car manifest-names))
                    (shared-line? (local-first-line (origin-folder o) (origin-name o))))
           (report-warning-once 'use-plugin "~a starts #!kernel, so other programs load it without what ~a/~a~a names; call that file kernel.manifest"
             (origin-name o) (origin-folder o) folder (caar found)))
         (values (format "~a/~a~a" (origin-folder o) folder (caar found)) (cdar found))]
        [else
         (let ([main (exists (lambda (extension) (text-of (format "src/~a~a" (origin-name o) extension))) (source-extensions))]
               [names (map car found)])
           (errorf 'use-plugin "~a/~a holds both ~a and ~a; keep ~a" (origin-folder o) folder (car names) (cadr names)
             (if (and main (shared-line? (get-line (open-input-string main))))
                 (format "~a, since the plugin starts #!kernel" (cadr names))
                 (format "~a, since the plugin does not start #!kernel" (car names)))))])))

  (define (origin-systems o)
    (let*-values ([(file text) (manifest o #f)] [(lines systems) (read-manifest file text)])
      systems))

  (define (declared-skip part)
    (and (skipped-plugin? (hashtable-ref origins part #f)) part))

  (define skip-causes (make-hashtable equal-hash equal?))

  ;; A module counts as loading while it is asked about, so an import
  ;; cycle, which only broken code has, ends.
  (define (skip-cause name)
    (or (declared-skip (car name))
        (if (hashtable-contains? skip-causes name)
            (hashtable-ref skip-causes name #f)
            (begin
              (hashtable-set! skip-causes name #f)
              (let ([cause (exists skip-cause (hashtable-ref visited name '()))])
                (hashtable-set! skip-causes name cause)
                cause)))))

  ;; A refusal names the module's own plugin, else the first skipped
  ;; plugin its imports reach, as a lib/ module is not one.
  (define (skipped-plugin-of name)
    (let ([known (hashtable-ref origins (car name) #f)])
      (if (or (origin? known) (skipped-plugin? known))
          (car name)
          (exists (lambda (i) (and (skip-cause i) (skipped-plugin-of i))) (hashtable-ref visited name '())))))

  (define (skip-text name)
    (let ([declared (skip-cause name)])
      (and declared
           (let ([plugin (or (skipped-plugin-of name) declared)]
                 [systems (skipped-plugin-systems (hashtable-ref origins declared #f))])
             (if (eq? plugin declared)
                 (format "~a is not loaded on ~a: it works on ~{~a~^ and ~} only" plugin host-system systems)
                 (format "~a is not loaded on ~a: it imports ~a, which works on ~{~a~^ and ~} only"
                   plugin host-system declared systems))))))

  (define (skip-condition who text)
    (condition (make-error) (make-who-condition who) (make-message-condition text)))

  ;; A plugin every reached module of which is skipped loads nothing, so
  ;; its libraries are not fetched either.
  (define (skipped-origin-predicate)
    (if (not (exists declared-skip reached-order))
        (lambda (o) #f)
        (let ([seen (make-eq-hashtable)] [kept (make-eq-hashtable)])
          (vector-for-each
            (lambda (name)
              (let ([part (or (and test-run? (test-base (car name))) (car name))])
                (hashtable-set! seen part #t)
                (unless (skip-cause name) (hashtable-set! kept part #t))))
            (hashtable-keys visited))
          (lambda (o)
            (and (hashtable-contains? seen (origin-name o)) (not (hashtable-contains? kept (origin-name o))))))))

  (define (count-text n singular plural)
    (format "~a ~a" n (if (= n 1) singular plural)))

  (define (report-skips! file-imports)
    (let ([declared (sort symbol<? (filter declared-skip reached-order))])
      (unless (null? declared)
        (let* ([skipped? (skipped-origin-predicate)]
               [counts (filter values
                         (list (let ([n (length (filter skipped? (reached-origins)))])
                                 (and (> n 0) (count-text n "plugin" "plugins")))
                               (let ([n (length (filter (lambda (names) (exists skip-cause names)) file-imports))])
                                 (and (> n 0) (count-text n "test file" "test files")))
                               (let ([n (length (filter (lambda (name) (and (module-file lib-root name) (skip-cause name)))
                                                        (vector->list (hashtable-keys visited))))])
                                 (and (> n 0) (count-text n "module of lib/" "modules of lib/")))))])
          (report-warning-once 'plugins "plugins that do not work on ~a are not loaded: ~{~a~^, ~}~a"
            host-system declared
            (if (null? counts)
                ""
                (format "; nor what imports them: ~a"
                  (if (null? (cdr counts))
                      (car counts)
                      (format "~{~a~^, ~} and ~a" (list-head counts (- (length counts) 1)) (car (last-pair counts)))))))))))

  ;; A test file's runner asks before it installs anything for the file,
  ;; so only the walk is made, and the libraries are resolved by the next
  ;; walk that loads.
  (define roots-stale? #f)

  (define (file-form-imports file) (apply append (map form-imports (text-forms (read-text-file file)))))

  ;; The file's own process finds its lib/ modules in lib, not in this one's
  ;; lib/, so they are walked apart and never enter the shared walk.
  (define (file-skip-cause! file lib)
    (let ([names (file-form-imports file)]
          [lib-imports (make-hashtable equal-hash equal?)])
      (let gather ([queue names])
        (unless (null? queue)
          (let* ([name (car queue)]
                 [path (and lib (module-name? name) (not (hashtable-contains? lib-imports name)) (module-file lib name))])
            (if path
                (let ([imports (file-imports path)])
                  (hashtable-set! lib-imports name imports)
                  (gather (append (cdr queue) imports)))
                (gather (cdr queue))))))
      (let ([outside (remp (lambda (name) (hashtable-contains? lib-imports name))
                           (apply append names (vector->list (hashtable-values lib-imports))))]
            [seen (make-hashtable equal-hash equal?)])
        (define (cause name)
          (if (hashtable-contains? lib-imports name)
              (and (not (hashtable-contains? seen name))
                   (begin
                     (hashtable-set! seen name #t)
                     (exists cause (hashtable-ref lib-imports name '()))))
              (skip-cause name)))
        (call-resolving 'plugins:skipped-by
          (lambda ()
            (when (walk! outside 'test-file) (set! roots-stale? #t))
            (exists cause names))))))

  ;; The walk's names are shared by every file asked about, and hold
  ;; libraries, Chez's parts and test modules too, so only the plugins
  ;; this file's own imports lead to count. A plugin that failed to
  ;; install, as one a change broke, is still one.
  (define (file-reached-plugins file)
    (let ([names (filter module-name? (file-form-imports file))])
      (call-resolving 'plugins:reached-by
        (lambda ()
          (when (walk! names 'test-file) (set! roots-stale? #t))
          (let ([seen (make-hashtable equal-hash equal?)] [found (make-eq-hashtable)])
            (let loop ([queue names])
              (cond
                [(null? queue) (void)]
                [(hashtable-contains? seen (car queue)) (loop (cdr queue))]
                [else
                 (let ([name (car queue)])
                   (hashtable-set! seen name #t)
                   (when (or (memq (car name) fixed-ids)
                             (let ([known (hashtable-ref origins (car name) #f)]) (and known (not (eq? known 'none)))))
                     (hashtable-set! found (car name) #t))
                   (loop (append (hashtable-ref visited name '()) (cdr queue))))]))
            (sort symbol<? (vector->list (hashtable-keys found))))))))

  (define (note-reached! name why)
    (unless (memq name reached-order)
      (set! reached-order (append reached-order (list name)))
      (hashtable-set! reasons name why)
      (count-work!)))

  ;; What the walk will reach is known only as it goes, so the count of
  ;; work is of the configuration's plugin lines, the plugins reached, and
  ;; the libraries once their lines are read.
  (define libraries-placed 0)
  (define libraries-requested 0)

  (define (count-work!)
    (let ([plugins (length reached-order)])
      (count-phase! (+ plugins libraries-placed)
                    (+ (max plugins (length configuration-lines)) libraries-requested))))

  (define (reached-origins)
    (filter origin? (map (lambda (name) (hashtable-ref origins name #f)) reached-order)))

  (define (plugin-failure name)
    (let ([known (hashtable-ref origins name #f)])
      (or (and (pair? known) (cdr known)) (hashtable-ref line-failures (cons 'plugin name) #f))))

  (define chez-parts `(kernel ,(string->symbol program-name) lang chezscheme scheme rnrs csv7 r6rs))

  (define (test-base name)
    (let ([s (symbol->string name)])
      (and (fx> (string-length s) 5) (string=? (substring s (fx- (string-length s) 5) (string-length s)) "-test")
           (string->symbol (substring s 0 (fx- (string-length s) 5))))))

  (define (reach-file name why)
    (let ([part (car name)])
      (cond
        [(or (memq part chez-parts) (made-plugin? name)) #f]
        [(module-file lib-root name)]
        [(memq part fixed-ids) (when (plugin-line part) (plugin-origin! part why)) #f]
        [(plugin-origin! part why) => (lambda (o) (module-file (origin-root o) name))]
        [(and test-run? (test-base part))
         => (lambda (base)
              (let ([o (or (and (not (plugin-line base)) (carried-tests-origin! base)) (plugin-origin! base why))])
                (and o (module-file (origin-tests-root o) name))))]
        [else #f])))

  ;; The carried plugins run as the program carries them, but their
  ;; tests are a source's, as every other plugin's are, so a test run of a
  ;; working tree tests the tree's.
  (define carried-tests (make-eq-hashtable))

  (define (carried-tests-origin! id)
    (and (memq id carried-ids)
         (or (hashtable-ref carried-tests id #f)
             (let ([o (or (guard (c [#t #f])
                            (let ([o (exists (lambda (s) (source-origin id s #f commit-on-disk)) (all-sources))])
                              (and o (begin (install-origin! 'use-plugin o) o))))
                          (and (shipped-folder id) (make-origin id 'shipped #f #f #f #f #f (shipped-folder id))))])
               (when o (hashtable-set! carried-tests id o))
               o))))

  ;; Read as data, so what a module imports is known before it loads.
  (define (file-imports file)
    (guard (c [(not (cancelled? c)) '()])
      (call-with-input-file file
        (lambda (p)
          (if (own-line? (get-line p))
              (if (plugin-heading? (read p))
                  (let loop ([imports '()])
                    (let ([form (read p)])
                      (if (and (pair? form) (eq? (car form) 'import))
                          (loop (append imports (filter values (map import-spec-library (cdr form)))))
                          imports)))
                  '())
              (call-with-input-file file
                (lambda (p)
                (let skip ()
                  (let ([form (guard (c [(lexical-violation? c) (eof-object)]) (read p))])
                    (cond
                      [(and (pair? form) (eq? (car form) 'library) (list? form))
                       (let ([import (find (lambda (x) (and (pair? x) (eq? (car x) 'import))) (cddr form))])
                         (if import (filter values (map import-spec-library (cdr import))) '()))]
                      [(eof-object? form) '()]
                      [else (skip)]))))))))))

  (define (walk! names why)
    (let ([before (+ (length reached-order) (hashtable-size carried-tests))])
      (let loop ([queue (map (lambda (name) (cons name why)) (filter module-name? names))])
        (unless (null? queue)
          (let ([name (caar queue)] [why (cdar queue)])
            (if (hashtable-contains? visited name)
                (loop (cdr queue))
                (begin
                  (hashtable-set! visited name '())
                  ;; A plugin's test modules test the plugin, so reaching one
                  ;; reaches the plugin's own modules too.
                  (let* ([file (reach-file name why)]
                         [base (and test-run? (test-base (car name)))]
                         [imports (append (if file (file-imports file) '()) (if base (list (list base)) '()))])
                    (hashtable-set! visited name imports)
                    (loop (append (cdr queue) (map (lambda (i) (cons i `(imported-by ,name))) imports)))))))))
      (hashtable-clear! skip-causes)
      (fx> (+ (length reached-order) (hashtable-size carried-tests)) before)))

  (define (reach-failure name)
    (let ([seen (make-hashtable equal-hash equal?)])
      (let find-in ([name name])
        (and (not (hashtable-contains? seen name))
             (begin
               (hashtable-set! seen name #t)
               (or (plugin-failure (car name))
                   (let ([base (and test-run? (test-base (car name)))]) (and base (plugin-failure base)))
                   (exists find-in (hashtable-ref visited name '()))))))))

  ;;; Libraries

  (define-record-type location
    (nongenerative)
    (sealed #t)
    (fields folder line roots))

  (define library-locations (make-eq-hashtable))

  (define (located-libraries)
    (sort symbol<? (vector->list (hashtable-keys library-locations))))

  ;; Nothing is compiled into a library's folder, which other processes share:
  ;; the object half of each root is in this configuration's compiled
  ;; folder.
  (define (make-library-location id folder line compiled)
    (make-location folder line
      (let ([roots (library-line-roots line)])
        (if roots
            (map (lambda (root) (cons (string-append folder "/" (car root)) (string-append compiled "/" (cdr root))))
                 roots)
            (list (cons folder compiled))))))

  (define (library-build-log id) (format "~a/libraries/~a.log" (build-log-folder) id))

  (define (check-library-folder! who id line folder)
    (for-each
      (lambda (root)
        (for-each
          (lambda (file)
            (when (reserved-library-name? (car file))
              (errorf who "library ~a holds the library ~s, a name the program keeps for itself" id (car file)))
            (when (kernel-file? (cdr file))
              (errorf who "library ~a holds the module ~s; install it with a use-plugin line" id (car file))))
          (library-files (car root))))
      (location-roots (make-library-location id folder line folder))))

  (define (descendant who id)
    (lambda (url commits)
      (and url
           (let* ([url (git-address url)]
                  [full (map (lambda (c) (repository-revision! who url c #f)) commits)])
             (call-off-main
               (lambda ()
                 (let ([found (find (lambda (commit)
                                      (for-all (lambda (other) (or (string=? other commit) (commit-contains? store-root url other commit)))
                                               full))
                                    full)])
                   (and found (list-ref commits (let loop ([i 0] [fs full]) (if (eq? (car fs) found) i (loop (fx+ i 1) (cdr fs)))))))))))))

  (define (program-library-folder id commit)
    (let ([folder (format "~a/libraries/~a/~a" (path-parent program) id commit)])
      (and (file-directory? folder) folder)))

  (define (place-library! id line)
    (cond
      [(library-line-clause line 'local)
       => (lambda (folder)
            (let ([folder (local-folder folder)])
              (check-library-folder! 'library id line folder)
              (make-library-location id folder line (format "~a/libraries/~a/local-~a" compiled-root id (path-key folder)))))]
      ;; The program's copy was checked by its build, and nothing prunes it.
      [(program-library-folder id (library-line-clause line 'commit))
       => (lambda (folder)
            (make-library-location id folder line
              (format "~a/libraries-cache/~a/~a" (path-parent program) id (library-line-clause line 'commit))))]
      [else
       (let* ([url (git-address (library-line-clause line 'git))]
              [given (library-line-clause line 'commit)]
              ;; A full commit whose folder is finished needs no git, which
              ;; would cost every start a process per library.
              [commit (if (and (full-commit? given) (entry-built? (format "~a/libraries/~a/~a" store-root id given)))
                          given
                          (repository-revision! 'library url given #f))]
              [folder (format "~a/libraries/~a/~a" store-root id commit)])
         (unless (usable? folder)
          (check-installing! 'library (format "library ~a" id))
          (let ([fd (call-off-main
                     (lambda ()
                       (use-entry! 'library folder
                         (lambda (target)
                           (update-repository! 'library store-root url #f
                             (lambda () (fill-library-folder! 'library store-root url commit target id)))
                           (run-build! 'library 'library id target (library-line-build line) program
                             (library-build-log id))
                           (check-library-folder! 'library id line target)))))])
           (hashtable-set! held folder fd)))
         (make-library-location id folder line (format "~a/libraries/~a/~a" compiled-root id commit)))]))

  (define (loaded-location? location)
    (and location
         (exists (lambda (name)
                   (let ([source (source-on-disk name)])
                     (under? (location-folder location) source)))
                 (library-list))))

  (define (source-on-disk name)
    (let-values ([(source object found?)
                  (default-library-search-handler 'import name (library-directories) (library-extensions))])
      source))

  ;; Chez loads a library once per process, so a library whose libraries
  ;; are loaded keeps its folder until the next start.
  (define (locate-library! id requests)
    (let-values ([(line overridden) (choose-library-line 'library id requests (descendant 'library id))])
      (for-each
        (lambda (requester)
          (report-warning-once 'library "~a line for library ~a replaces that of ~a"
            (if (find (lambda (r) (eq? (cdr r) 'repl)) requests) "the REPL's" "the configuration's")
            id (describe-requester requester)))
        overridden)
      (let ([current (hashtable-ref library-locations id #f)])
        (cond
          [(and current (library-lines-equal? (location-line current) line)) (void)]
          [(and current (loaded-location? current))
           (report-warning-once 'library "library ~a is loaded, so its new line takes effect when ~a starts again" id program-title)]
          [else
           (let ([location (place-library! id line)])
             (check-library-clash! id location)
             (hashtable-set! library-locations id location))]))))

  ;; Chez's lookup takes the first root that holds a name, so a second
  ;; library holding it would be passed over without a word.
  (define (check-library-clash! id location)
    (let ([owners (make-hashtable equal-hash equal?)])
      (for-each
        (lambda (other)
          (unless (eq? other id)
            (for-each (lambda (name) (hashtable-set! owners name other))
                      (location-names (hashtable-ref library-locations other #f)))))
        (located-libraries))
      (for-each
        (lambda (name)
          (let ([other (hashtable-ref owners name #f)])
            (when other
              (errorf 'library "library ~a and library ~a both hold the library ~s" id other name))))
        (location-names location))))

  ;; A library's folder is read once per process: walking a large one,
  ;; such as chez-h2o's with H2O's build inside it, for every library
  ;; placed would cost each start more than everything else it reads.
  (define location-names-read (make-hashtable equal-hash equal?))

  (define (location-names location)
    (let ([key (location-roots location)])
      (or (hashtable-ref location-names-read key #f)
          (let ([names (map car (apply append (map (lambda (root) (library-files (car root))) key)))])
            (hashtable-set! location-names-read key names)
            names))))

  (define (full-commit? commit)
    (and (string? commit) (fx= (string-length commit) 40)
         (for-all (lambda (c) (memv c (string->list "0123456789abcdef"))) (string->list commit))))

  (define (fail-library! id requests c)
    (report-left-out! c)
    (for-each
      (lambda (requester)
        (cond
          [(memq requester '(configuration repl))
           (hashtable-set! line-failures (cons 'library id) c)]
          [else
           (unless (hashtable-contains? line-failures (cons 'plugin (cdr requester)))
             (hashtable-set! line-failures (cons 'plugin (cdr requester))
               (wrapped-failure 'use-plugin (format "plugin ~a needs library ~a" (cdr requester) id) c)))]))
      (fold-right (lambda (r kept) (if (member r kept) kept (cons r kept))) '() (map cdr requests))))

  ;; A plugin's systems are its own, so its tests' manifest names none.
  (define (requests-of o tests?)
    (guard (c [(not (cancelled? c))
               (report-left-out! c)
               (hashtable-set! line-failures (cons 'plugin (origin-name o)) c)
               '()])
      (let*-values ([(file text) (manifest o tests?)] [(lines systems) (read-manifest file text)])
        (when (and systems tests?)
          (errorf 'use-plugin "~a holds a system line, which only the plugin's own manifest may" file))
        (map (lambda (line) (cons* line (if tests? 'test-files 'plugin) (origin-name o))) lines))))

  (define (base-requests)
    (append
      (map (lambda (line) (cons line 'configuration)) configuration-library-lines)
      (map (lambda (line) (cons line 'repl)) repl-library-lines)
      (apply append
        (map (lambda (o)
               (append (requests-of o #f) (if (and test-run? (not (hashtable-contains? carried-tests (origin-name o)))) (requests-of o #t) '())))
             (remp (skipped-origin-predicate) (reached-origins))))
      ;; A carried plugin's tests come from a source, as other plugins' do,
      ;; though the plugin itself is the program's.
      (apply append
        (map (lambda (o) (requests-of o #t))
             (filter values (map (lambda (id) (hashtable-ref carried-tests id #f)) carried-ids))))))

  (define (request-ids requests)
    (fold-left (lambda (ids r) (if (memq (library-line-id (car r)) ids) ids (append ids (list (library-line-id (car r))))))
               '() requests))

  (define library-requesters (make-eq-hashtable))

  (define (resolve-libraries!)
    (let ([requests (base-requests)])
      (hashtable-clear! library-requesters)
      (set! libraries-placed 0)
      (set! libraries-requested (length (request-ids requests)))
      (count-work!)
      (for-each
        (lambda (id)
          (hashtable-delete! line-failures (cons 'library id))
          (let ([mine (filter (lambda (r) (eq? (library-line-id (car r)) id)) requests)])
            (hashtable-set! library-requesters id (map cdr mine))
            (guard (c [(not (cancelled? c)) (fail-library! id mine c)])
              (locate-library! id mine)))
          (set! libraries-placed (+ libraries-placed 1))
          (count-work!))
        (request-ids requests))
      (for-each
        (lambda (id)
          (unless (or (memq id (request-ids requests))
                      (loaded-location? (hashtable-ref library-locations id #f)))
            (hashtable-delete! library-locations id)))
        (located-libraries))))

  ;; No plugin's import reaches a library its tests name, so an install
  ;; for a test run compiles each of them before tests run.
  (define (test-library-names)
    (apply append
      (map (lambda (id)
             (if (exists (lambda (r) (and (pair? r) (eq? (car r) 'test-files)))
                         (hashtable-ref library-requesters id '()))
                 (apply append
                   (map (lambda (root) (map car (library-files (car root))))
                        (location-roots (hashtable-ref library-locations id #f))))
                 '()))
           (located-libraries))))

  ;;; Roots

  ;; start and plugins come first, since nothing replaces them; the
  ;; program's other plugins come last, for a name no source holds.
  (define (set-roots!)
    (let-values ([(fixed others) (partition (lambda (root) (or (memq (kernel-root-id root) fixed-ids)
                                                                (not (kernel-root-id root))))
                                            kernel-directories)])
      (let ([plugin-roots (map (lambda (o) (cons (origin-root o) (origin-compiled o)))
                               (remp (lambda (o) (eq? (origin-kind o) 'shipped)) (reached-origins)))]
            [test-roots (if test-run?
                            (filter (lambda (root) (file-directory? (car root)))
                              (map (lambda (o) (cons (origin-tests-root o) (string-append (origin-compiled o) "-tests")))
                                   (remp (lambda (o) (hashtable-contains? carried-tests (origin-name o))) (reached-origins))))
                            '())]
            [library-roots (apply append (map (lambda (id) (location-roots (hashtable-ref library-locations id #f)))
                                              (located-libraries)))]
            [shipped-tests (if test-run?
                               (filter (lambda (root) (file-directory? (car root)))
                                 (map (lambda (o) (cons (origin-tests-root o)
                                                        (if (eq? (origin-kind o) 'shipped)
                                                            (format "~a/shipped/~a-tests" compiled-root (origin-name o))
                                                            (string-append (origin-compiled o) "-tests"))))
                                      (filter values (map (lambda (id) (hashtable-ref carried-tests id #f)) carried-ids))))
                               '())])
        (library-directories
          (append fixed (list (cons lib-root (string-append compiled-root "/lib")))
                  plugin-roots test-roots shipped-tests library-roots others))
        (report-lib-overrides! (append plugin-roots library-roots)))))

  ;; The user's own module wins over a plugin's or a library's of the same
  ;; name; one that replaces a module of the program is the usual stand-in
  ;; and goes unreported.
  (define (report-lib-overrides! roots)
    (for-each
      (lambda (file)
        (let-values ([(source object found?)
                      (default-library-search-handler 'import (car file) roots (library-extensions))])
          (when source
            (report-warning-once 'import "~a in lib/ replaces ~a" (car file) source))))
      (library-files lib-root)))

  ;; The kernel's module-file lists each root once, so it costs no file
  ;; lookup per root. It has no file for the program's names or Chez's, though one
  ;; in a root must be found, so that its import is refused as a module's.
  (define (module-file-of name)
    (if (memq (car name) `(kernel ,(string->symbol program-name) lang csv7 r6rs))
        (source-on-disk name)
        (%kernel-module-file name)))

  ;;; Taking turns

  ;; Installs wait their turn, since each reads and changes what the
  ;; others do. A task leaves its dynamic extent each time it pauses, so
  ;; the turn ends on return or raise, not in a dynamic-wind.
  (define resolving? #f)
  (define waiting '())

  (define (call-resolving who thunk)
    (define (end-turn!)
      (set! resolving? #f)
      (let ([resumes waiting])
        (set! waiting '())
        (for-each (lambda (resume) (resume void)) resumes)))
    (let wait ()
      (when resolving?
        (if (current-task)
            (suspend (lambda (resume) (set! waiting (cons resume waiting))))
            (assertion-violation who "plugins and libraries are being installed"))
        (wait)))
    (set! resolving? #t)
    (let ([results (guard (c [#t (end-turn!) (raise c)]) (call-with-values thunk list))])
      (end-turn!)
      (apply values results)))

  (define (reach-names! names why)
    (call-resolving 'import
      (lambda ()
        (when (or (walk! names why) roots-stale?)
          (set! roots-stale? #f)
          (resolve-libraries!)
          (set-roots!)))))

  ;;; Reading the configuration

  (define (form-imports form)
    (cond
      [(and (pair? form) (eq? (car form) 'import) (list? form)) (filter values (map import-spec-library (cdr form)))]
      [(and (pair? form) (eq? (car form) 'begin) (list? form)) (apply append (map form-imports (cdr form)))]
      [(plugin-form? form) (apply append (map form-imports (cddr form)))]
      [(plugin-line? form)
       (cons (list (line-name form))
             (let ([config (line-config form)])
               (if (and config (not (skip-cause (list (line-name form)))))
                   (apply append (map form-imports (cdr config)))
                   '())))]
      [else '()]))

  (define (read-configuration! extra-names file-imports)
    (let* ([text (configuration-text)] [forms (text-forms text)])
      (set! configuration-forms forms)
      (set! configuration-plugin-forms (plugin-forms-of text))
      (set! configuration-sources (first-lines forms source-line? line-name 'source))
      (set! configuration-lines (first-lines forms plugin-line? line-name 'use-plugin))
      (set! configuration-library-lines (first-lines forms library-line? library-line-id 'library))
      (call-resolving 'use-plugin
        (lambda ()
          (begin-operation!)
          (forget-origins!)
          (when listing? (add-kernel-source!))
          ;; Every git source gets its commit, so a source no plugin is
          ;; taken from yet is recorded too.
          (for-each (lambda (s) (when (line-clause s 'git) (guard (c [(not (cancelled? c)) (void)]) (source-commit! s))))
                    configuration-sources)
          ;; A line's plugin is installed even where lib/ replaces its
          ;; modules, so the replacement is reported.
          (for-each (lambda (line) (plugin-origin! (line-name line) 'configuration)) configuration-lines)
          ;; A line's clause goes with its plugin, so the lines are walked
          ;; first. A test run loads test-runner, whose tests name the test
          ;; library every test file imports.
          (walk! (map (lambda (line) (list (line-name line))) configuration-lines) 'configuration)
          (when (and test-run? (not (plugin-line 'test-runner))) (carried-tests-origin! 'test-runner))
          (walk! (append (apply append (map form-imports forms)) extra-names (apply append file-imports)
                         (if test-run? '((test-runner)) '()))
                 'configuration)
          (unless (or listing? (null? unsourced)) (errorf 'source "~a" (unsourced-text (sort symbol<? unsourced))))
          (set! roots-stale? #f)
          (resolve-libraries!)
          (set-roots!)))
      (unless listing? (write-missing-commits!))
      (report-sources!)
      (report-skips! file-imports)))

  ;; A git line with no commit follows its branch, and gets the commit it
  ;; was installed at, so that init.ss names what runs. Only a commit still
  ;; missing is written, in the text as it is now.
  (define (write-missing-commits!)
    (let ([edits (append
                   (filter values
                     (map (lambda (s)
                            (and (line-clause s 'git) (not (line-clause s 'commit))
                                 (let ([c (hashtable-ref source-commits (line-name s) #f)])
                                   (and (string? c) (list 'source (line-name s) c)))))
                          configuration-sources))
                   (filter values
                     (map (lambda (line)
                            (and (line-clause line 'git) (not (line-clause line 'commit))
                                 (let ([o (hashtable-ref origins (line-name line) #f)])
                                   (and (origin? o) (list 'plugin (line-name line) (origin-commit o))))))
                          configuration-lines)))])
      (unless (null? edits)
        (edit-configuration!
          (lambda (text)
            (fold-left
              (lambda (text edit)
                (let ([span (line-span (car edit) (cadr edit) (top-level-spans (annotated-text-forms text configuration-file*)))])
                  (if (and span (not (line-clause (span-datum span) 'commit)))
                      (text-with-clause text span 'commit (caddr edit))
                      text)))
              text edits))))))

  ;; Edits of init.ss wait for one another, across every process on the
  ;; machine, so no process writes over a change it has not read.
  ;; The lock is taken and released on the thread that edits, so a cancel
  ;; of the waiting task cannot leave it held. change is a procedure of the
  ;; text alone, since it runs off the main thread.
  (define (edit-configuration! change)
    (call-off-main
      (lambda ()
        (make-folders! (string-append store-root "/configurations"))
        (let ([lock (lock-file! (format "~a/configurations/~a.lock" store-root (path-key configuration-file*)) 'exclusive)])
          (guard (c [#t (unlock-file! lock) (raise c)])
            (let* ([text (configuration-text)] [new (change text)])
              (unless (string=? new text)
                (make-folders! (path-parent configuration-file*))
                (write-file-atomically! configuration-file* new))
              (unlock-file! lock)
              new))))))

  ;;; Reports at start

  (define (sources-after name)
    (let ([tail (memp (lambda (s) (eq? (line-name s) name)) (all-sources))])
      (if tail (cdr tail) '())))

  (define (report-sources!)
    (let ([shadowed
           (filter values
             (map (lambda (o)
                    (and (origin-source o)
                         (let ([line (plugin-line (origin-name o))])
                           (not (and line (line-clause line 'source))))
                         (let* ([later (sources-after (origin-source o))]
                                [holders (filter (lambda (s)
                                                   (guard (c [#t #f]) (source-origin (origin-name o) s #f commit-on-disk)))
                                                 later)])
                           (and (pair? holders)
                                (format "~a from ~a, also in ~{~a~^, ~}" (origin-name o) (origin-source o)
                                  (map line-name holders))))))
                  (reached-origins)))])
      (unless (null? shadowed)
        (report-warning 'source
          "plugins held by more than one source come from the first: ~{~a~^; ~}. A line naming the source, such as (use-plugin NAME (source S)), chooses one"
          shadowed))))

  ;;; Questions about plugins

  (define (source-names-in-order) (map line-name (all-sources)))

  (define (reached-plugins) (map origin-name (remp (lambda (o) (eq? (origin-kind o) 'shipped)) (reached-origins))))

  (define (plugin-commit id)
    (let ([o (hashtable-ref origins id #f)])
      (and (origin? o) (origin-commit o))))

  ;; Saved data is filed by the address a plugin comes from, so a fork, or
  ;; a working tree, starts with data of its own. An address in the home
  ;; folder starts with ~, so the data is found again when home has moved.
  (define (module-plugin-source name)
    (if (module-file lib-root name)
        'user
        (let* ([known (lambda (part)
                        (let ([o (hashtable-ref origins part #f)])
                          (if (origin? o) o (find-origin part))))]
               [o (or (known (car name)) (let ([base (and test-run? (test-base (car name)))]) (and base (known base))))])
          (cond
            [(and (origin? o) (origin-address o)) => (lambda (address) (abbreviate-home address homes))]
            [(module-file-of name) (string->symbol program-name)]
            [else 'user]))))

  (define (source-names s)
    (guard (c [#t '()])
      (let ([local (line-clause s 'local)])
        (if local
            (let ([folder (string-append (local-folder local) "/plugins")])
              (if (file-directory? folder)
                  (filter (lambda (name) (holds-locally? (format "~a/~a" folder name) name))
                          (map string->symbol (directory-list folder)))
                  '()))
            (map car (source-listing (git-address (line-clause s 'git)) (source-commit! s)))))))

  (define (available-plugins)
    (let ([seen (make-eq-hashtable)])
      (sort (lambda (a b) (symbol<? (car a) (car b)))
        (apply append
          (map (lambda (s)
                 (filter values
                   (map (lambda (name)
                          (and (not (memq name carried-ids)) (not (hashtable-contains? seen name))
                               (begin (hashtable-set! seen name #t) (cons name (line-name s)))))
                        (source-names s))))
               (all-sources))))))

  (define (reason-text why)
    (cond
      [(and (pair? why) (eq? (car why) 'imported-by)) (format "imported by ~s" (cadr why))]
      [else (format "~a" why)]))

  (define-record-type plugin-entry
    (nongenerative)
    (sealed #t)
    (fields name source commit reason also-in))

  (define (plugin-entries)
    (map (lambda (o)
           (let ([line (plugin-line (origin-name o))])
             (make-plugin-entry (origin-name o)
                   (cond
                     [(origin-source o) (format "source ~a" (origin-source o))]
                     [(eq? (origin-kind o) 'git) (origin-address o)]
                     [(eq? (origin-kind o) 'local) (format "local ~a" (origin-folder o))]
                     [else "the program"])
                   (origin-commit o)
                   (if (and line (memq line configuration-lines)) "a line in init.ss" (reason-text (hashtable-ref reasons (origin-name o) 'configuration)))
                   (if (and (origin-source o) (not (and line (line-clause line 'source))))
                       (let ([later (sources-after (origin-source o))])
                         (map line-name (filter (lambda (s) (memq (origin-name o) (source-names s))) later)))
                       '()))))
         (reached-origins)))

  (define (plugin-history id)
    (let ([o (hashtable-ref origins id #f)])
      (unless (and (origin? o) (eq? (origin-kind o) 'git))
        (errorf 'plugins:history "~a does not come from a git repository" id))
      (let ([branch-tip (let ([s (and (origin-source o) (find-source (origin-source o)))])
                          (repository-revision! 'plugins:history (origin-address o) #f
                            (if s (line-clause s 'branch) (line-clause (plugin-line id) 'branch))))])
        (call-off-main
          (lambda () (folder-commits 'plugins:history store-root (origin-address o) branch-tip (origin-dir o)))))))

  ;;; Changing init.ss: install, remove, update, go back

  (define (configuration-with-line text spans line)
    (text-with-new-line text spans line '(plugin source) `((,(string->symbol program-name)) (kernel) (plugins use-plugin))))

  (define (install-plugin! line)
    (check-main-thread 'install-plugin!)
    (let ([id (line-name line)])
      (when (memq id fixed-ids)
        (errorf 'install-plugin! "~a loads before any line is read, so only ~a --start=FOLDER replaces it" id program-name))
      (when (configuration-line id)
        (assertion-violation 'install-plugin! "the configuration has a line for the plugin" id))
      (let ([previous configuration-lines])
        (set! configuration-lines (append configuration-lines (list line)))
        (forget-origin! id)
        (guard (c [#t (set! configuration-lines previous) (forget-origin! id) (raise c)])
          (call-resolving 'install-plugin!
            (lambda ()
              (begin-operation!)
              (walk! (list (list id)) 'configuration)
              (let ([failure (reach-failure (list id))])
                (when failure (raise failure)))
              (unless (hashtable-ref origins id #f) (errorf 'install-plugin! "no source holds ~a~a" id (passed-over-text id (all-sources))))
              (let ([text (skip-text (list id))])
                (when text (raise (skip-condition 'plugins:install! text))))
              (resolve-libraries!)
              (set-roots!)
              (let ([failure (reach-failure (list id))])
                (when failure (raise failure)))))
          (let* ([o (hashtable-ref origins id #f)]
                 [written (if (and (line-clause line 'git) (not (line-clause line 'commit)))
                              (append (list 'use-plugin id) (cddr line) `((commit ,(origin-commit o))))
                              line)])
            (edit-configuration!
              (lambda (text)
                (configuration-with-line text (top-level-spans (annotated-text-forms text configuration-file*)) written)))
            (set! configuration-lines (append previous (list written)))))))
    (load-module! (list (line-name line))))

  (define (remove-plugin! id)
    (check-main-thread 'remove-plugin!)
    (unless (configuration-line id)
      (assertion-violation 'remove-plugin! "the configuration has no line for the plugin" id))
    (edit-configuration!
      (lambda (text)
        (let ([span (line-span 'plugin id (top-level-spans (annotated-text-forms text configuration-file*)))])
          (if span (text-commented-out text span) text))))
    (set! configuration-lines (remp (lambda (line) (eq? (line-name line) id)) configuration-lines)))

  (define (remove-unused-plugins!)
    (check-main-thread 'remove-unused-plugins!)
    (call-resolving 'remove-unused-plugins!
      (lambda ()
        (let ([kept (append (map origin-folder (filter (lambda (o) (eq? (origin-kind o) 'git)) (reached-origins)))
                            (map (lambda (id) (location-folder (hashtable-ref library-locations id #f))) (located-libraries)))]
              [addresses (map url-key
                           (append (map (lambda (s) (git-address (line-clause s 'git))) (filter (lambda (s) (line-clause s 'git)) (all-sources)))
                                   (filter values (map origin-address (filter (lambda (o) (eq? (origin-kind o) 'git)) (reached-origins))))
                                   (filter values (map (lambda (name) (origin-address (skipped-plugin-origin (hashtable-ref origins name #f))))
                                                       (filter declared-skip reached-order)))
                                   (filter values (map (lambda (id) (library-line-clause (location-line (hashtable-ref library-locations id #f)) 'git))
                                                       (located-libraries)))))]
              [removed 0])
          (define (entries folder)
            (if (file-directory? folder)
                (apply append
                  (map (lambda (name)
                         (let ([group (string-append folder "/" name)])
                           (if (file-directory? group)
                               (filter file-directory? (map (lambda (entry) (string-append group "/" entry)) (directory-list group)))
                               '())))
                       (directory-list folder)))
                '()))
          (call-off-main
            (lambda ()
              (for-each
                (lambda (folder)
                  (unless (member folder kept)
                    (when (prune-entry! folder) (set! removed (fx+ removed 1)))))
                (append (entries (string-append store-root "/plugins")) (entries (string-append store-root "/libraries"))))
              (let ([repositories (string-append store-root "/repositories")])
                (when (file-directory? repositories)
                  (let walk ([folder repositories] [key '()])
                    (for-each
                      (lambda (entry)
                        (let ([path (string-append folder "/" entry)])
                          (cond
                            [(and (file-directory? path) (> (string-length entry) 4)
                                  (string=? (substring entry (- (string-length entry) 4) (string-length entry)) ".git"))
                             (let ([k (fold-left (lambda (a b) (if (string=? a "") b (string-append a "/" b))) ""
                                                 (append key (list (substring entry 0 (- (string-length entry) 4)))))])
                               (unless (member k addresses)
                                 (let ([lock (try-lock-file! (string-append path ".lock") 'exclusive)])
                                   (when lock
                                     (delete-tree path)
                                     (set! removed (fx+ removed 1))
                                     (unlock-file! lock)))))]
                            [(file-directory? path) (walk path (append key (list entry)))])))
                      (directory-list folder)))))
              (unlock-compiled-folder!)
              (for-each
                (lambda (folder)
                  (let ([lock (guard (c [(error? c) #f]) (try-lock-folder! folder 'exclusive))]
                        [file (string-append folder "/configuration")] [program (path-parent folder)])
                    (when lock
                      (if (and (string=? (path-last program) program-identity)
                               (file-exists? (guard (c [(error? c) ""]) (call-with-input-file file read))))
                          ;; What a process that was killed left half made.
                          (delete-tree (string-append folder "/new"))
                          (begin (delete-tree folder) (set! removed (fx+ removed 1))))
                      (unlock-file! lock))
                    (delete-directory program #f)))
                (entries (string-append cache-root "/compiled")))
              (when (file-directory? compiled-root) (hold-compiled-folder!))))
          removed))))

  (define-record-type (update-plan make-update-plan* update-plan?)
    (nongenerative)
    (sealed #t)
    (fields text new-text changes switches pinned))

  (define (short commit) (substring commit 0 (min 8 (string-length commit))))

  (define (newest! who url branch)
    (repository-revision! who url #f branch))

  (define (current-lines text)
    (let ([forms (text-forms text)])
      (values (first-lines forms source-line? line-name 'source)
              (first-lines forms plugin-line? line-name 'use-plugin))))

  ;; A line whose commit the source's new commit contains follows the
  ;; source again; the line itself stays, since init.ss keeps no mark of
  ;; who wrote it.
  (define (rejoin edits sources lines source-name new-commit)
    (let ([s (find (lambda (s) (eq? (line-name s) source-name)) sources)])
      (if (not (and s (line-clause s 'git)))
          edits
          (let ([url (git-address (line-clause s 'git))])
            (fold-left
              (lambda (edits line)
                (let ([own (edited-commit edits line)])
                  (if (and own (not (line-pinned? line))
                           (not (line-clause line 'git)) (not (line-clause line 'local))
                           (eq? (line-origin-source line sources) source-name)
                           (let ([full (call-off-main (lambda () (repository-commit store-root url own)))])
                             (and full (call-off-main (lambda () (commit-contains? store-root url full new-commit))))))
                      (cons (list 'plugin (line-name line) 'commit #f) edits)
                      edits)))
              edits lines)))))

  (define (edited-commit edits line)
    (let ([edit (find (lambda (e) (and (eq? (car e) 'plugin) (eq? (cadr e) (line-name line)) (eq? (caddr e) 'commit))) edits)])
      (if edit (cadddr edit) (line-clause line 'commit))))

  (define (line-origin-source line sources)
    (or (line-clause line 'source)
        (let ([o (hashtable-ref origins (line-name line) #f)])
          (and (origin? o) (origin-source o)))
        (let ([s (find (lambda (s) (guard (c [#t #f]) (memq (line-name line) (source-names s)))) sources)])
          (and s (line-name s)))))

  (define (apply-edits text edits)
    (fold-left
      (lambda (text edit)
        (let* ([kind (car edit)] [name (cadr edit)] [spans (top-level-spans (annotated-text-forms text configuration-file*))]
               [span (line-span kind name spans)])
          (case (caddr edit)
            [(commit)
             (cond
               [span (text-with-clause text span 'commit (cadddr edit))]
               [(cadddr edit) (configuration-with-line text spans `(use-plugin ,name (commit ,(cadddr edit))))]
               [else text])]
            [(pin)
             (let ([text (if span text (configuration-with-line text spans `(use-plugin ,name)))])
               (text-with-pin text (line-span kind name (top-level-spans (annotated-text-forms text configuration-file*)))))]
            [else text])))
      text (reverse edits)))

  (define-record-type source-switch
    (nongenerative)
    (sealed #t)
    (fields name from to))

  (define (switches sources edits)
    (let ([commit-of (lambda (s)
                       (let ([edit (find (lambda (e) (and (eq? (car e) 'source) (eq? (cadr e) (line-name s)))) edits)])
                         (if edit (cadddr edit) (guard (c [#t #f]) (source-commit! s)))))])
      (filter values
        (map (lambda (o)
               (and (origin-source o)
                    (let ([line (plugin-line (origin-name o))])
                      (not (and line (or (line-clause line 'source) (line-clause line 'git) (line-clause line 'local)))))
                    (let ([first (find (lambda (s)
                                         (if (line-clause s 'local)
                                             (holds-locally? (format "~a/plugins/~a" (local-folder (line-clause s 'local)) (origin-name o)) (origin-name o))
                                             (let ([commit (commit-of s)])
                                               (and commit
                                                    (assq (origin-name o)
                                                          (source-listing (git-address (line-clause s 'git)) commit))))))
                                       sources)])
                      (and first (not (eq? (line-name first) (origin-source o)))
                           (make-source-switch (origin-name o) (origin-source o) (line-name first))))))
             (reached-origins)))))

  (define (plan-of who text edits pinned)
    (let-values ([(sources lines) (current-lines text)])
      (make-update-plan* text (apply-edits text edits)
        (map (lambda (e)
               (cond
                 [(eq? (caddr e) 'pin) (format "~a ~a: pinned" (car e) (cadr e))]
                 [(cadddr e) (format "~a ~a: ~a" (car e) (cadr e) (short (cadddr e)))]
                 [else (format "~a ~a: follows its source again" (car e) (cadr e))]))
             (reverse edits))
        (switches sources edits)
        pinned)))

  (define (plan-moves who text only)
    (begin-operation!)
    (let-values ([(sources lines) (current-lines text)])
      (let loop ([sources* sources] [edits '()] [pinned '()])
        (if (pair? sources*)
            (let* ([s (car sources*)] [name (line-name s)])
              (cond
                [(or (line-clause s 'local) (and only (not (memq name only)))) (loop (cdr sources*) edits pinned)]
                [(line-pinned? s) (loop (cdr sources*) edits (cons name pinned))]
                [else
                 (let* ([url (git-address (line-clause s 'git))]
                        [current (and (line-clause s 'commit) (repository-revision! who url (line-clause s 'commit) #f))]
                        [target (newest! who url (line-clause s 'branch))])
                   (let ([edits (if (and current (string=? target current))
                                    edits
                                    (rejoin (cons (list 'source name 'commit target) edits) sources lines name target))])
                     (loop (cdr sources*) edits pinned)))]))
            (values sources lines edits pinned)))))

  (define (make-update-all-plan)
    (check-main-thread 'plugins:plan-update-all)
    (let ([text (configuration-text)])
      (let-values ([(sources lines edits pinned) (plan-moves 'plugins:update-all text #f)])
        (let loop ([lines* lines] [edits edits] [pinned pinned])
          (if (null? lines*)
              (plan-of 'plugins:update-all text edits (reverse pinned))
              (let ([line (car lines*)])
                (cond
                  [(line-clause line 'local) (loop (cdr lines*) edits pinned)]
                  [(line-pinned? line) (loop (cdr lines*) edits (cons (line-name line) pinned))]
                  [(line-clause line 'git)
                   (let* ([url (git-address (line-clause line 'git))]
                          [current (and (line-clause line 'commit) (repository-revision! 'plugins:update-all url (line-clause line 'commit) #f))]
                          [target (newest! 'plugins:update-all url (line-clause line 'branch))])
                     (loop (cdr lines*)
                           (if (and current (string=? current target)) edits (cons (list 'plugin (line-name line) 'commit target) edits))
                           pinned))]
                  [(and (edited-commit edits line) (line-origin-source line sources))
                   => (lambda (source-name)
                        (let ([s (find (lambda (s) (eq? (line-name s) source-name)) sources)])
                          (if (and s (line-clause s 'git))
                              (let* ([url (git-address (line-clause s 'git))]
                                     [current (repository-revision! 'plugins:update-all url (edited-commit edits line) #f)]
                                     [target (newest! 'plugins:update-all url (line-clause s 'branch))])
                                (loop (cdr lines*)
                                      (let ([edits (if (string=? current target) edits (cons (list 'plugin (line-name line) 'commit target) edits))]
                                            [source-now (let ([e (find (lambda (e) (and (eq? (car e) 'source) (eq? (cadr e) source-name))) edits)])
                                                          (if e (cadddr e) (source-commit! s)))])
                                        (if (call-off-main (lambda () (commit-contains? store-root url target source-now)))
                                            (cons (list 'plugin (line-name line) 'commit #f) edits)
                                            edits))
                                      pinned))
                              (loop (cdr lines*) edits pinned))))]
                  [else (loop (cdr lines*) edits pinned)])))))))

  (define (make-source-update-plan name)
    (check-main-thread 'plugins:plan-update-source)
    (let ([text (configuration-text)])
      (let-values ([(sources lines) (current-lines text)])
        (let ([s (or (find (lambda (s) (eq? (line-name s) name)) sources) (errorf 'plugins:update "no source is named ~a" name))])
          (when (line-clause s 'local) (errorf 'plugins:update "source ~a is a local folder, which is never updated" name))
          (when (line-pinned? s) (errorf 'plugins:update "source ~a is pinned; delete its (pin) to update it" name))
          (let-values ([(sources lines edits pinned) (plan-moves 'plugins:update text (list name))])
            (plan-of 'plugins:update text edits '()))))))

  (define (make-plugin-update-plan name)
    (check-main-thread 'plugins:plan-update)
    (begin-operation!)
    (let* ([text (configuration-text)] [line (let-values ([(sources lines) (current-lines text)]) (find (lambda (l) (eq? (line-name l) name)) lines))]
           [o (hashtable-ref origins name #f)])
      (unless (origin? o) (errorf 'plugins:update "~a is not loaded" name))
      (when (and line (line-pinned? line)) (errorf 'plugins:update "~a is pinned; delete its (pin) to update it" name))
      (case (origin-kind o)
        [(local shipped) (errorf 'plugins:update "~a is not from a git repository, so it is never updated" name)]
        [else
         (let* ([url (origin-address o)]
                [branch (if (origin-source o)
                            (let ([s (find-source (origin-source o))]) (and s (line-clause s 'branch)))
                            (line-clause line 'branch))])
           (let ([target (newest! 'plugins:update url branch)])
             (plan-of 'plugins:update text
               (if (string=? target (origin-commit o)) '() (list (list 'plugin name 'commit target)))
               '())))])))

  (define (make-go-back-plan name commit)
    (check-main-thread 'plugins:plan-go-back)
    (begin-operation!)
    (let ([o (hashtable-ref origins name #f)] [text (configuration-text)])
      (unless (and (origin? o) (eq? (origin-kind o) 'git)) (errorf 'plugins:go-back "~a does not come from a git repository" name))
      (let ([full (repository-revision! 'plugins:go-back (origin-address o) commit #f)])
        (plan-of 'plugins:go-back text
          (list (list 'plugin name 'pin #t) (list 'plugin name 'commit full))
          '()))))

  (define (check-folder) (format "~a/check/~a" cache-root (path-key configuration-file*)))

  ;; A process of its own walks the new configuration and compiles every
  ;; module it reaches without running one, so no plugin starts a server
  ;; or a process; it shares the store and keeps a compiled folder of its
  ;; own. lib/ is linked beside the copy, so its imports find the user's
  ;; modules.
  (define (check-plan! p) (run-check! p check-quietly))

  (define (check-quietly arguments)
    (let-values ([(status output errors) (run-program-apart "env" arguments)])
      (values status (string-append output (report-lines errors)))))

  (define (check-plan-showing-steps! p)
    (run-check! p (lambda (arguments) (run-program-showing-errors "env" arguments))))

  ;; An install runs nothing, so it cannot see a plugin that a script or a
  ;; macro of the configuration makes, and fails where such a one is
  ;; imported. What fails the same way for the configuration as it stands
  ;; is no reason against the update.
  (define (run-check! p run)
    (let-values ([(failures died) (check-failures (update-plan-new-text p) run)])
      (when died
        (errorf 'plugins:check "the check of the new configuration ended early, with status ~a~{; ~a~}" died failures))
      (unless (null? failures)
        (let*-values ([(present died) (check-failures (update-plan-text p) check-quietly)]
                      [(subjects) (map failure-subject present)]
                      [(caused) (remp (lambda (failure) (member (failure-subject failure) subjects)) failures)])
          (unless (null? caused)
            (errorf 'plugins:check
              "the new configuration does not compile: ~{~a~^; ~}~@[; the check of the present one ended early, with status ~a, so it may fail the same way~]"
              caused died))))))

  (define (failure-subject failure)
    (let ([n (string-length failure)])
      (let loop ([i 0])
        (cond
          [(fx= i n) failure]
          [(exists (lambda (phrase) (string-prefix? phrase (substring failure i n))) '(" does not compile: " " cannot be installed: "))
           (substring failure 0 i)]
          [else (loop (fx+ i 1))]))))

  ;; What failed, and the status of a check that ended before it was done.
  ;; Code that a module runs as it compiles can end the process with any
  ;; status, so only the file an install writes last tells.
  (define (check-failures text run)
    (let* ([folder (check-folder)] [copy (string-append folder "/init.ss")] [lib (string-append folder "/lib")]
           [done (string-append folder "/done")])
      (make-folders! folder)
      (delete-file done #f)
      (write-file-atomically! copy text)
      (unless (file-exists? lib #f)
        (when (file-directory? lib-root)
          (let-values ([(status output) (run-program "ln" (list "-s" lib-root lib))]) (void))))
      (let-values ([(status output)
                    (call-off-main
                      (lambda ()
                        (run (list "-u" (program-variable "COMPILED") (string-append (program-variable "STORE") "=" store-root) (string-append (program-variable "INSTALL_DONE") "=" done)
                                   program "--install" (string-append "--config=" copy)))))])
        (let ([died (and (not (file-exists? done)) status)])
          (values (if (eqv? status 0) '() (lines-of output)) died)))))

  ;; A check's standard error holds its steps too; the program's reports, which
  ;; start with "! ", are what name a failure there.
  (define (report-lines text)
    (let loop ([p (open-string-input-port text)] [kept '()])
      (let ([line (get-line p)])
        (if (eof-object? line)
            (apply string-append (reverse kept))
            (loop p (if (string-prefix? "! " line) (cons (string-append line "\n") kept) kept))))))

  (define (lines-of output)
    (let loop ([p (open-string-input-port output)])
      (let ([line (get-line p)])
        (cond
          [(eof-object? line) '()]
          [(string=? line "") (loop p)]
          [else (cons line (loop p))]))))

  (define (apply-plan! p)
    (edit-configuration!
      (lambda (text)
        (unless (string=? text (update-plan-text p))
          (errorf 'plugins:update "init.ss changed since the update was planned; run it again"))
        (update-plan-new-text p))))

  ;;; Listing a folder's library folders

  ;; A listing fetches nothing, and one source that is not on disk would
  ;; leave out every name no other source holds.
  (define (add-kernel-source!)
    (unless (exists (lambda (s) (exists (lambda (name) (memq name kernel-plugins)) (remp (lambda (name) (memq name carried-ids)) (source-names s))))
                    (all-sources))
      (let ([line (cond
                    [(kernel-checkout) => (lambda (tree) `(source kernel (local ,tree)))]
                    [(and kernel-address (commit-on-disk kernel-address kernel-commit))
                     `(source kernel (git ,kernel-address) (commit ,kernel-commit))]
                    [else #f])])
        (when line (set! repl-sources (replaced-line line repl-sources))))))

  (define (folder-plugins folder)
    (append
      (map (lambda (name) (cons name (format "~a/plugins/~a" folder name)))
           (sort symbol<? (source-names `(source folder (local ,folder)))))
      (let ([main (find (lambda (file) (and (null? (cdar file)) (kernel-file? (cdr file))))
                        (library-files (string-append folder "/src")))])
        (if main (list (cons (caar main) folder)) '()))))

  ;; The folder's plugins are the ones being edited, so a line for each
  ;; wins over the configuration's, as one typed at the REPL does. No line
  ;; replaces start or plugins, so their folders are changed in place.
  (define (take-from-folder! name folder)
    (if (memq name fixed-ids)
        (begin
          (hashtable-set! carried-tests name (make-origin name 'local folder #f #f #f #f folder))
          (set! kernel-directories
            (map (lambda (root) (if (eq? (kernel-root-id root) name) (cons (string-append folder "/src") (cdr root)) root))
                 kernel-directories)))
        (set! repl-lines (cons `(use-plugin ,name (local ,folder)) repl-lines))))

  (define (list-folders! folder)
    (let ([plugins (folder-plugins folder)] [tests (string-append folder "/tests/lib")])
      (unless (or (pair? plugins) (file-exists? (string-append folder "/" (path-last configuration-file*))))
        (errorf 'plugins:library-folders "~a holds no plugin and no ~a" folder (path-last configuration-file*)))
      (set! listing? #t)
      (for-each (lambda (plugin) (take-from-folder! (car plugin) (cdr plugin))) plugins)
      ;; Other plugins' tests may import those of start and plugins, which
      ;; no plugin's own modules reach.
      (read-configuration! (append (map (lambda (plugin) (list (car plugin))) plugins) '((start-test) (plugins-test))) '())
      (append (running-folders) (if (file-directory? tests) (list tests) '()))))

  (define (running-folders) (cons (string-append (path-parent program) "/source") (map car (library-directories))))

  ;;; Installing everything

  ;; Each module the configuration reaches is compiled, and its
  ;; compile-time code run, but no body runs.
  (define (compile-module name)
    (call-with-library-lock
      (lambda ()
        (parameterize ([generate-inspector-information #f])
          (eval `(let () (import (only ,name)) #f) (scheme-environment))))))

  ;; A body's own imports, as a job worker's are, would be compiled when the
  ;; body first runs, in the middle of the user's work, and those of a
  ;; plugin the program carries in each user's folder; so the install
  ;; compiles these too. Quoted forms and syntax templates name no import.
  (define (local-imports file)
    (define (scan x acc)
      (cond
        [(not (pair? x)) acc]
        [(memq (car x) '(quote quasiquote syntax quasisyntax)) acc]
        [(and (eq? (car x) 'import) (list? x))
         (append (filter values (map import-spec-library (cdr x))) acc)]
        [else (let loop ([x x] [acc acc])
                (cond
                  [(pair? x) (loop (cdr x) (scan (car x) acc))]
                  [else acc]))]))
    (guard (c [(not (cancelled? c)) '()])
      (fold-left (lambda (acc form) (scan form acc)) '() (text-forms (read-text-file file)))))

  ;; A plugin the configuration makes with a form has no file to compile, and
  ;; an install runs no form, so what imports it would not compile either.
  (define (plugin-forms-of text)
    (define (parts form) (if (annotation? form) (annotation-expression form) form))
    (define (forms-in form)
      (let ([datum (stripped form)])
        (cond
          [(plugin-form? datum) (list form)]
          [(and (pair? datum) (eq? (car datum) 'begin) (list? datum)) (apply append (map forms-in (cdr (parts form))))]
          [(and (plugin-line? datum) (line-config datum))
           (apply append (map forms-in (cdr (parts (car (last-pair (parts form)))))))]
          [else '()])))
    (apply append (map forms-in (annotated-text-forms text configuration-file*))))

  ;; Every name the configuration imports is compiled, file or no file,
  ;; so an import nothing provides fails here as it would at start. A test
  ;; file's imports may be modules the test writes, so only those found
  ;; are.
  (define (install-everything! files)
    (let ([file-imports (map (lambda (file) (apply append (map form-imports (text-forms (read-text-file file))))) files)]
          [start (current-time 'time-monotonic)])
      (call-with-phase "Installing" "Installed" "plugins and libraries"
        (lambda ()
          (read-configuration! '() file-imports)
          (for-each build-local! (reached-origins))))
      (let ([failed 0])
        (for-each
          (lambda (name)
            (let ([failure (plugin-failure name)])
              (when failure
                (set! failed (+ failed 1))
                (install-line! (format "plugin ~a cannot be installed: ~a" name (failure-text failure))))))
          reached-order)
        (let ([modules (fold-left
                         (lambda (kept name) (if (member name kept) kept (append kept (list name))))
                         '()
                         (remp skip-cause
                           (append (map list carried-ids)
                                   (filter (lambda (name) (not (memq (car name) chez-parts)))
                                           (apply append (map form-imports configuration-forms)))
                                   (filter (lambda (name)
                                             (and (not (memq (car name) chez-parts))
                                                  (let ([source (module-file-of name)]) (and source (kernel-file? source)))))
                                           (vector->list (hashtable-keys visited)))
                                   (filter (lambda (name) (and (not (memq (car name) chez-parts)) (module-file-of name)))
                                           (apply append
                                             (map (lambda (name)
                                                    (let ([source (module-file-of name)])
                                                      (if (and source (kernel-file? source)) (local-imports source) '())))
                                                  (remp skip-cause (vector->list (hashtable-keys visited))))))
                                   (if test-run? (test-library-names) '()))))])
          (call-with-phase "Compiling" "Compiled" (count-text (length modules) "module" "modules")
            (lambda ()
              (for-each
                (lambda (form)
                  (let ([names (form-imports (stripped form))])
                    (unless (exists (lambda (name) (or (reach-failure name) (skip-cause name))) names)
                      (guard (c [(not (cancelled? c))
                                 (set! failed (+ failed 1))
                                 (install-line! (format "plugin ~s does not compile: ~a" (plugin-form-name (stripped form)) (failure-text c)))])
                        (compile-plugin-form form)))))
                configuration-plugin-forms)
              (let loop ([names modules] [done 0])
                (unless (null? names)
                  (let ([name (car names)])
                    (count-phase! done (length modules))
                    (note-phase! (format "~s" name))
                    (unless (reach-failure name)
                      (guard (c [(not (cancelled? c))
                                 (set! failed (+ failed 1))
                                 (install-line! (format "module ~s does not compile: ~a" name (failure-text c)))])
                        (let ([reason (passed-over-reason name)]) (when reason (errorf 'import "~a" reason)))
                        (compile-module name)))
                    (loop (cdr names) (+ done 1))))))))
        (install-summary! "Finished"
          (string-append
            (count-text (length (reached-plugins)) "plugin" "plugins") " and "
            (count-text (length (located-libraries)) "library" "libraries")
            (if (= failed 0) "" (format ", ~a failed" failed)))
          (seconds-since start))
        (let ([done (getenv (program-variable "INSTALL_DONE"))]) (when done (write-file-atomically! done "")))
        (= failed 0))))

  (define (seconds-since start)
    (let ([d (time-difference (current-time 'time-monotonic) start)])
      (+ (time-second d) (/ (time-nanosecond d) 1e9)))))

(import (rename %manager (configuration-file %configuration-file)))

(define (configuration-file) (%configuration-file))

(define %data-folder #f)

(define (data-folder) %data-folder)

;; Each run of the program with one data folder is the same instance, at another
;; time, so a name that must reach the next run, such as a socket's, is
;; made from the folder.
(define (instance-key)
  (let ([hash (fold-left (lambda (hash byte) (bitwise-and (* (bitwise-xor hash byte) #x100000001b3) #xffffffffffffffff))
                         #xcbf29ce484222325 (bytevector->u8-list (string->utf8 %data-folder)))])
    (let ([digits (string-downcase (number->string hash 16))])
      (string-append (make-string (fx- 16 (string-length digits)) #\0) digits))))

;; store and compiled, when given, replace the folders made from data and
;; cache, so that test runs share one store and one compiled folder.
(define (start! program home configuration data cache store compiled test?)
  (set! %data-folder data)
  (start-plugins! program home configuration data cache store compiled test?))

;; A process that reads no configuration, as one that only talks to another, still finds the
;; plugins the names given reach through the configuration's sources.
(define (reach! names)
  (unless (and (list? names) (for-all (lambda (name) (and (list? name) (for-all symbol? name))) names))
    (assertion-violation 'plugins:reach! "not a list of module names" names))
  (read-configuration! names '()))

(define library-folders
  (case-lambda
    [() (running-folders)]
    [(folder)
     (unless (string? folder) (assertion-violation 'plugins:library-folders "not a string" folder))
     (when %configuration (assertion-violation 'plugins:library-folders "a configuration has been read"))
     (list-folders! (normal-path folder))]))

(define (install-all! files)
  (unless (and (list? files) (for-all string? files))
    (assertion-violation 'plugins:install-all! "not a list of strings" files))
  (call-as-owner '(install) (lambda () (call-showing-steps (lambda () (install-everything! files))))))

(define (configuration-owner)
  (or %configuration (assertion-violation 'plugins:configuration-owner "the configuration has not been read")))

(define (installed) (reached-plugins))

;; One configuration serves every system, so a form outside a plugin's
;; config clause can ask which this is.
(define system host-system)

(define (skipped-by file lib)
  (unless (string? file) (assertion-violation 'plugins:skipped-by "not a string" file))
  (unless (or (not lib) (string? lib)) (assertion-violation 'plugins:skipped-by "neither a string nor #f" lib))
  (file-skip-cause! (normal-path file) (and lib (normal-path lib))))

(define (path-plugin folder path)
  (unless (string? folder) (assertion-violation 'plugins:path-plugin "not a string" folder))
  (unless (and (string? path) (not (path-absolute? path)))
    (assertion-violation 'plugins:path-plugin "not a relative path" path))
  (folder-path-plugin (normal-path folder) path))

(define (reached-by file)
  (unless (string? file) (assertion-violation 'plugins:reached-by "not a string" file))
  (file-reached-plugins (normal-path file)))

(define (store) (store-folder))

(define (c-compiler) (own-c-compiler))

(define (compiled-folder configuration)
  (unless (string? configuration) (assertion-violation 'plugins:compiled-folder "not a string" configuration))
  (compiled-folder-of configuration))

(define (commit id)
  (unless (symbol? id) (assertion-violation 'plugins:commit "not a plugin name" id))
  (plugin-commit id))

(define (module-source name) (module-plugin-source name))

(define (install! name-or-line)
  (let ([line (if (symbol? name-or-line) `(use-plugin ,name-or-line) name-or-line)])
    (unless (plugin-line? line) (assertion-violation 'plugins:install! "not a plugin name or a use-plugin line" name-or-line))
    (install-plugin! line)))

(define (remove! id)
  (unless (symbol? id) (assertion-violation 'plugins:remove! "not a plugin name" id))
  (remove-plugin! id))

(define (remove-unused!) (remove-unused-plugins!))

(define (available) (available-plugins))

(define (sources) (source-names-in-order))

(define (kernel-source) (matching-kernel-source))

(define (entries) (plugin-entries))

(define (entry? x) (plugin-entry? x))

(define (entry-name e)
  (unless (plugin-entry? e) (assertion-violation 'plugins:entry-name "not an entry" e))
  (plugin-entry-name e))

(define (entry-source e)
  (unless (plugin-entry? e) (assertion-violation 'plugins:entry-source "not an entry" e))
  (plugin-entry-source e))

(define (entry-commit e)
  (unless (plugin-entry? e) (assertion-violation 'plugins:entry-commit "not an entry" e))
  (plugin-entry-commit e))

(define (entry-reason e)
  (unless (plugin-entry? e) (assertion-violation 'plugins:entry-reason "not an entry" e))
  (plugin-entry-reason e))

(define (entry-also-in e)
  (unless (plugin-entry? e) (assertion-violation 'plugins:entry-also-in "not an entry" e))
  (plugin-entry-also-in e))

(define (history id)
  (unless (symbol? id) (assertion-violation 'plugins:history "not a plugin name" id))
  (plugin-history id))

(define (plan-update-all) (make-update-all-plan))

(define (plan-update name)
  (unless (symbol? name) (assertion-violation 'plugins:plan-update "not a name" name))
  (make-plugin-update-plan name))

(define (plan-update-source name)
  (unless (symbol? name) (assertion-violation 'plugins:plan-update-source "not a name" name))
  (make-source-update-plan name))

(define (plan-go-back name commit)
  (unless (symbol? name) (assertion-violation 'plugins:plan-go-back "not a name" name))
  (unless (string? commit) (assertion-violation 'plugins:plan-go-back "not a commit" commit))
  (make-go-back-plan name commit))

(define (plan? x) (update-plan? x))

(define (plan-changes plan) (update-plan-changes plan))

(define (plan-switches plan) (update-plan-switches plan))

(define (switch? x) (source-switch? x))

(define (switch-name s)
  (unless (source-switch? s) (assertion-violation 'plugins:switch-name "not a switch" s))
  (source-switch-name s))

(define (switch-from s)
  (unless (source-switch? s) (assertion-violation 'plugins:switch-from "not a switch" s))
  (source-switch-from s))

(define (switch-to s)
  (unless (source-switch? s) (assertion-violation 'plugins:switch-to "not a switch" s))
  (source-switch-to s))

(define (plan-pinned plan) (update-plan-pinned plan))

(define (check! plan)
  (unless (update-plan? plan) (assertion-violation 'plugins:check! "not a plan" plan))
  (check-plan! plan))

(define (write-plan! plan)
  (unless (update-plan? plan) (assertion-violation 'plugins:write-plan! "not a plan" plan))
  (apply-plan! plan))

(define (update-all!)
  (call-as-owner '(install)
    (lambda ()
      (call-showing-steps
        (lambda ()
          (let* ([start (current-time 'time-monotonic)]
                 [plan (call-with-phase "Checking" "Checked" "for updates"
                         (lambda ()
                           (read-configuration! '() '())
                           (make-update-all-plan)))])
            (for-each install-line! (update-plan-changes plan))
            (for-each (lambda (s) (install-line! (format "~a comes from ~a, not ~a" (source-switch-name s) (source-switch-to s) (source-switch-from s))))
                      (update-plan-switches plan))
            (for-each (lambda (name) (install-line! (format "~a is pinned, so it was left" name))) (update-plan-pinned plan))
            (check-plan-showing-steps! plan)
            (apply-plan! plan)
            (install-summary! "Updated"
              (format "~a, ~a" (path-last (configuration-file))
                (count-text (length (update-plan-changes plan)) "line changed" "lines changed"))
              (seconds-since start))
            #t))))))

;;; Evaluating top-level forms

(define (%unwrap x) (if (annotation? x) (annotation-stripped x) x))
(define (%parts x) (if (annotation? x) (annotation-expression x) x))

(define (%top-level-imports form)
  (let ([form (%unwrap form)])
    (cond
      [(and (pair? form) (eq? (car form) 'import) (list? form))
       (filter values (map import-spec-library (cdr form)))]
      [(and (pair? form) (eq? (car form) 'begin) (list? form))
       (apply append (map %top-level-imports (cdr form)))]
      [else '()])))

;; A library built into Chez, such as (scheme), wins over a file of the
;; same name.
(define (%kernel-module? name)
  (or (made-plugin? name)
      (let ([source (module-file-of name)])
        (and source (kernel-file? source)
             (not (and (member name (library-list)) (not (library-object-filename name))))))))

;; Imports are read from source, so a form that would load a plugin that
;; cannot be installed fails before anything loads, naming the plugin and
;; why.
(define (%reach-imports! names)
  (reach-names! names 'repl)
  (for-each (lambda (name) (let ([failure (reach-failure name)]) (when failure (raise failure)))) names)
  (for-each (lambda (name) (let ([text (or (skip-text name) (passed-over-reason name))]) (when text (raise (skip-condition 'import text))))) names))

(define (%evaluate form)
  (let ([names (%top-level-imports form)])
    (%reach-imports! names)
    (for-each load-module! (filter %kernel-module? names))
    (parameterize ([generate-inspector-information #f])
      (call-placing-errors (lambda () (eval form (interaction-environment)))))))

;; What an import of the name found before the form made the plugin is
;; forgotten.
(define (%evaluate-plugin form)
  (let ([datum (%unwrap form)])
    (%reach-imports! (form-imports datum))
    (eval-plugin-form form)
    (forget-origin! (car (plugin-form-name datum)))))

(define %configuration #f)

(define (eval-form form)
  (let* ([datum (%unwrap form)]
         [read-already? (and (equal? (current-owner) %configuration)
                             (or (and (plugin-line? datum) (configuration-line (cadr datum))) (source-line? datum) (library-line? datum)))])
    ;; The configuration's file was read as data before it ran; a line
    ;; evaluated as the configuration's from elsewhere, or at the REPL, is
    ;; read here.
    (unless read-already? (read-repl-form! datum))
    (raise-line-failure datum)
    (cond
      [(or (library-line? datum) (source-line? datum)) (void)]
      [(plugin-line? datum)
       (let ([name (list (cadr datum))])
         (reach-names! (list name) 'repl)
         (cond
           ;; The configuration's start reported every plugin it skips, once.
           [(skip-text name) => (lambda (text) (unless read-already? (report-warning 'use-plugin text)))]
           [else
            (%evaluate `(import ,name))
            (let ([config (assq 'config (cddr datum))])
              (when config
                (for-each (lambda (f) (call-reporting f (lambda () (%eval-config-form f)) void))
                          (cdr (%parts (car (last-pair (%parts form))))))))
            (void)]))]
      [(plugin-form? datum) (%evaluate-plugin form)]
      [else (%evaluate form)])))

(define (%eval-config-form form)
  (let ([datum (%unwrap form)])
    (cond
      [(library-line? datum)
       (errorf 'library "a library line goes at the top level of the configuration or the REPL")]
      [(plugin-line? datum)
       (errorf 'use-plugin "a use-plugin line goes at the top level of the configuration or the REPL")]
      [(source-line? datum)
       (errorf 'source "a source line goes at the top level of the configuration or the REPL")]
      [else (eval-form form)])))

;; A raise at run time carries no form, so the report of one from a form
;; read from a file names the form and its position. A cancel is the
;; task's, so it goes on.
(define (call-reporting form thunk after-report)
  (unless (procedure? thunk) (assertion-violation 'plugins:call-reporting "not a procedure" thunk))
  (unless (procedure? after-report) (assertion-violation 'plugins:call-reporting "not a procedure" after-report))
  (let ([warned '()])
    (call/cc
      (lambda (k)
        (with-exception-handler
          (lambda (c)
            (cond
              [(cancelled? c) (raise-continuable c)]
              ;; Compiling a library compiles its body twice, so one warning
              ;; can be raised twice; report each message once.
              [(warning-only? c)
               (let ([text (condition-text c)])
                 (unless (member text warned)
                   (set! warned (cons text warned))
                   (report c)))]
              [else
               (report
                 (if (or (not form) (not (condition? c)) (source-condition? c) (syntax-violation? c)
                         (not (syntax->annotation form)))
                     c
                     (condition c (make-source-condition form))))
               (k (after-report))]))
          thunk)))))

(define (%for-each-form consume next)
  (let loop ()
    (let ([form (next)])
      (unless (eof-object? form)
        (consume form)
        (loop)))))

(define (file-forms path)
  (unless (string? path) (assertion-violation 'plugins:file-forms "not a string" path))
  (let ([forms '()])
    (%for-each-form (lambda (form) (set! forms (cons form forms))) (script-reader (read-text-file path) path))
    (reverse forms)))

;; Chez's load, but it reads a file that starts with a language line or
;; (plugin name), and
;; each form means what it does at the REPL, a use-plugin line included.
(define load
  (case-lambda
    [(path) (load path eval-form)]
    [(path evaluate)
     (with-source-path 'load path
       (lambda (path)
         (if (or (lang-file? path)
                 (guard (c [(or (lexical-violation? c) (i/o-error? c)) #f])
                   (plugin-heading? (call-with-input-file path read))))
             (%for-each-form evaluate (script-reader (read-text-file path) path))
             (chez:load path evaluate))))]))

(define-public (configuration-loaded)
  "Called once the configuration has been evaluated."
  (void))

;; Every form is read as data first, so every plugin the configuration
;; reaches is installed and every library chosen before the first form
;; runs. A read error ends the configuration: after it, where the next
;; form starts is unknown. Read again, as when the user evaluates the
;; file, the configuration adds to what it did before, as Emacs's
;; eval-buffer does.
(define (load-configuration!)
  (set! %configuration '(init))
  (call-as-owner %configuration
    (lambda ()
      (call-reporting #f
        (lambda ()
          (read-configuration! '() '())
          (let ([file (%configuration-file)])
            (when (file-exists? file)
              (%for-each-form
                (lambda (form) (call-reporting form (lambda () (eval-form form)) void))
                (form-reader (read-text-file file) file)))))
        void)))
  (stop-telling-of-compiles!)
  (configuration-loaded))

(define (repl-owner) '(repl))

(lines-expand? #f)

(on-exit stop-showing-steps!)
