(library (plugins store)
  (export
    url-key
    repository-path
    repository-present?
    update-repository!
    repository-commit
    branch-commit
    repository-tree
    repository-file
    repository-listing
    commit-contains?
    folder-commits
    use-entry!
    try-use-entry
    entry-built?
    prune-entry!
    fill-plugin-folder!
    fill-library-folder!)
  (import (chezscheme) (plugins files) (plugins installs) (plugins locks) (plugins process) (plugins steps))

  (define (string-split s c)
    (let loop ([chars (string->list s)] [part '()] [parts '()])
      (cond
        [(null? chars) (reverse (cons (list->string (reverse part)) parts))]
        [(char=? (car chars) c) (loop (cdr chars) '() (cons (list->string (reverse part)) parts))]
        [else (loop (cdr chars) (cons (car chars) part) parts)])))

  (define (string-suffix? suffix s)
    (let ([n (string-length suffix)] [m (string-length s)])
      (and (fx<= n m) (string=? suffix (substring s (fx- m n) m)))))

  (define (without-prefix prefix s)
    (and (string-prefix? prefix s) (substring s (string-length prefix) (string-length s))))

  (define (lines text)
    (filter (lambda (line) (not (string=? line ""))) (string-split text #\newline)))

  ;; One clone per address, so two spellings of an address that git
  ;; treats alike share it: the scheme, a user, a trailing slash and .git
  ;; name no other repository. A part that would climb out of the store is
  ;; kept as a name.
  (define (url-key url)
    (let* ([rest (or (exists (lambda (scheme) (without-prefix scheme url))
                             '("https://" "http://" "git://" "ssh://" "git+ssh://"))
                     (let ([file (without-prefix "file://" url)])
                       (and file (string-append "file" file)))
                     (and (path-absolute? url) (string-append "file" url))
                     (let ([colon (memv #\: (string->list url))])
                       (and colon (string-append (list->string (list-head (string->list url) (fx- (string-length url) (length colon))))
                                                 "/" (list->string (cdr colon)))))
                     url)]
           [rest (let ([at (let loop ([i 0])
                             (cond
                               [(fx= i (string-length rest)) #f]
                               [(char=? (string-ref rest i) #\/) #f]
                               [(char=? (string-ref rest i) #\@) i]
                               [else (loop (fx+ i 1))]))])
                   (if at (substring rest (fx+ at 1) (string-length rest)) rest))]
           [parts (filter (lambda (part) (not (string=? part ""))) (string-split rest #\/))]
           [parts (map (lambda (part) (cond [(string=? part ".") "%2E"] [(string=? part "..") "%2E%2E"] [else part]))
                       parts)]
           [joined (if (null? parts) "repository" (fold-left (lambda (a b) (string-append a "/" b)) (car parts) (cdr parts)))])
      (if (string-suffix? ".git" joined)
          (substring joined 0 (fx- (string-length joined) 4))
          joined)))

  (define (repository-path store url) (format "~a/repositories/~a.git" store (url-key url)))

  (define (repository-present? store url) (file-exists? (string-append (repository-path store url) "/HEAD")))

  (define (git-output who url . arguments)
    (let-values ([(status output) (run-git arguments)])
      (unless (eqv? status 0)
        (errorf who "git failed for ~a: ~a" url (let ([all (lines output)]) (if (null? all) "" (car (last-pair all))))))
      output))

  (define (git-succeeds? . arguments)
    (let-values ([(status output) (run-git arguments)]) (eqv? status 0)))

  (define (trimmed s)
    (let loop ([end (string-length s)])
      (if (and (fx> end 0) (char-whitespace? (string-ref s (fx- end 1))))
          (loop (fx- end 1))
          (substring s 0 end))))

  ;; A bare clone fetches no branch by default, so its branches are made
  ;; to follow the remote's. It is cloned beside its place and renamed, so
  ;; a clone cut short is never taken for one.
  (define (clone-repository! who store url)
    (let* ([path (repository-path store url)] [temporary (format "~a.new-~a" path (gensym->unique-string (gensym)))])
      (make-folders! (path-parent path))
      (guard (c [#t (delete-tree temporary) (raise c)])
        (git who url "clone" "--quiet" "--bare" url temporary)
        (git who url "-C" temporary "config" "remote.origin.fetch" "+refs/heads/*:refs/heads/*")
        (rename-file temporary path))))

  ;; A fetch and a copy from the clone both hold its lock, so pruning
  ;; never deletes a clone being read.
  (define (update-repository! who store url fetch? thunk)
    (let ([path (repository-path store url)])
      (make-folders! (path-parent path))
      (let ([lock (lock-file! (string-append path ".lock") 'exclusive)])
        (guard (c [#t (unlock-file! lock) (raise c)])
          (cond
            [(not (repository-present? store url))
             (call-with-install-step "Fetching" "Fetched" (path-last (url-key url))
               (lambda (step) (clone-repository! who store url)))]
            [fetch?
             (call-with-install-step "Updating" "Updated" (path-last (url-key url))
               (lambda (step) (git who url "-C" path "fetch" "--quiet" "--prune" "--tags" "origin")))])
          (let ([result (thunk)])
            (unlock-file! lock)
            result)))))

  (define (repository-commit store url revision)
    (let-values ([(status output)
                  (run-git (list "-C" (repository-path store url) "rev-parse" "--quiet" "--verify"
                                 (string-append revision "^{commit}")))])
      (and (eqv? status 0) (trimmed output))))

  ;; A bare clone's HEAD names the default branch the remote had when it
  ;; was cloned.
  (define (branch-commit store url branch)
    (repository-commit store url (if branch (string-append "refs/heads/" branch) "HEAD")))

  (define (repository-tree store url commit dir)
    (let-values ([(status output)
                  (run-git (list "-C" (repository-path store url) "rev-parse" "--quiet" "--verify"
                                 (if dir (format "~a:~a" commit dir) (format "~a^{tree}" commit))))])
      (and (eqv? status 0)
           (let ([id (trimmed output)])
             (and (git-succeeds? "-C" (repository-path store url) "cat-file" "-e" (string-append id "^{tree}")) id)))))

  ;; A file read from the clone, so a plugin skipped on this system is
  ;; never taken out and built.
  (define (repository-file store url tree path)
    (let ([bare (repository-path store url)] [object (format "~a:~a" tree path)])
      (and (git-succeeds? "-C" bare "cat-file" "-e" object)
           (git-output 'use-plugin url "-C" bare "cat-file" "blob" object))))

  ;; The first line of each file a commit's plugins/*/src holds, where it
  ;; starts with #!: one git process reads them all.
  (define (repository-first-lines who store url commit)
    (let ([found (make-hashtable string-hash string=?)])
      (let-values ([(status output)
                    ;; Settings, since an older git refuses a flag it does not know.
                    (run-git (list "-C" (repository-path store url) "-c" "grep.column=false" "-c" "grep.fullName=true"
                                   "grep" "--no-color" "-n" "-I" "-e" "^#!" commit "--" ":(glob)plugins/*/src/*"))])
        ;; 1 is no match.
        (unless (memv status '(0 1)) (errorf who "git failed for ~a: ~a" url (trimmed output)))
        (for-each
          (lambda (line)
            ;; COMMIT:PATH:NUMBER:TEXT
            (let ([parts (string-split line #\:)])
              (when (string=? (caddr parts) "1") (hashtable-set! found (cadr parts) (cadddr parts)))))
          (lines output)))
      found))

  (define (repository-listing who store url commit extensions)
    (let ([trees (make-hashtable string-hash string=?)] [mains (make-hashtable string-hash string=?)]
          [first-lines (repository-first-lines who store url commit)])
      (for-each
        (lambda (line)
          (let* ([tab (let loop ([i 0]) (if (char=? (string-ref line i) #\tab) i (loop (fx+ i 1))))]
                 [fields (string-split (substring line 0 tab) #\space)]
                 [path (substring line (fx+ tab 1) (string-length line))]
                 [parts (string-split path #\/)])
            (cond
              [(and (fx= (length parts) 2) (string=? (cadr fields) "tree"))
               (hashtable-set! trees (cadr parts) (caddr fields))]
              [(and (fx= (length parts) 4) (string=? (caddr parts) "src")
                    (member (cadddr parts) (map (lambda (extension) (string-append (cadr parts) extension)) extensions)))
               (hashtable-set! mains (cadr parts) (hashtable-ref first-lines path #f))])))
        (lines (git-output who url "-C" (repository-path store url) "ls-tree" "-r" "-t" "--full-tree" commit "--" "plugins")))
      (filter values
        (map (lambda (name)
               (and (hashtable-contains? mains name)
                    (list (string->symbol name) (hashtable-ref trees name #f) (hashtable-ref mains name #f))))
             (vector->list (hashtable-keys trees))))))

  (define (commit-contains? store url ancestor commit)
    (git-succeeds? "-C" (repository-path store url) "merge-base" "--is-ancestor" ancestor commit))

  (define (folder-commits who store url commit dir)
    (map (lambda (line)
           (let ([space (let loop ([i 0]) (if (or (fx= i (string-length line)) (char=? (string-ref line i) #\space)) i (loop (fx+ i 1))))])
             (cons (substring line 0 space)
                   (if (fx< space (string-length line)) (substring line (fx+ space 1) (string-length line)) ""))))
         (lines (apply git-output who url "-C" (repository-path store url) "log" "--format=%H %s" commit
                  (if dir (list "--" dir) '())))))

  ;;; Folders in the store

  ;; Each folder has two lock files and a mark: FOLDER.build.lock is held
  ;; exclusive by the one process filling it, FOLDER.lock shared by every
  ;; process running from it, and FOLDER.built says it is complete. With one
  ;; lock for both, a builder would wait for every process running from the
  ;; folder to exit. The mark is looked at again after each lock is taken,
  ;; since another process may have built or pruned the folder meanwhile.
  (define (built-mark folder) (string-append folder ".built"))

  (define (entry-built? folder) (file-exists? (built-mark folder)))

  (define (use-entry! who folder fill!)
    (make-folders! (path-parent folder))
    (let loop ()
      (let ([use (lock-file! (string-append folder ".lock") 'shared)])
        (if (entry-built? folder)
            use
            (begin
              (unlock-file! use)
              (let ([build (lock-file! (string-append folder ".build.lock") 'exclusive)])
                (guard (c [#t (delete-tree folder) (unlock-file! build) (raise c)])
                  (unless (entry-built? folder)
                    (delete-tree folder)
                    (fill! folder)
                    (write-file-atomically! (built-mark folder) "")))
                (unlock-file! build))
              (loop))))))

  (define (try-use-entry folder)
    (and (entry-built? folder)
         (let ([use (try-lock-file! (string-append folder ".lock") 'shared)])
           (and use
                (if (entry-built? folder)
                    use
                    (begin (unlock-file! use) #f))))))

  ;; Only a folder no process runs from or builds is deleted; the lock files
  ;; stay, since a process that opened one before its deletion would lock a
  ;; file no other process sees. clean! deletes what belongs with the folder
  ;; outside it, under both locks, so no filling process is using it.
  (define prune-entry!
    (case-lambda
      [(folder) (prune-entry! folder (lambda (folder) (void)))]
      [(folder clean!)
       (let ([build (try-lock-file! (string-append folder ".build.lock") 'exclusive)])
         (and build
              (let ([use (try-lock-file! (string-append folder ".lock") 'exclusive)])
                (if use
                    (begin
                      (delete-file (built-mark folder) #f)
                      (delete-tree folder)
                      (clean! folder)
                      (unlock-file! use)
                      (unlock-file! build)
                      #t)
                    (begin (unlock-file! build) #f)))))]))

  ;;; Filling a folder

  ;; A relative submodule address is relative to the address of the
  ;; repository that names it.
  (define (submodule-url url relative)
    (if (or (string-prefix? "./" relative) (string-prefix? "../" relative))
        (let loop ([base (let strip ([u url]) (if (string-suffix? "/" u) (strip (substring u 0 (fx- (string-length u) 1))) u))]
                   [rest relative])
          (cond
            [(string-prefix? "./" rest) (loop base (substring rest 2 (string-length rest)))]
            [(string-prefix? "../" rest)
             (loop (let up ([i (fx- (string-length base) 1)])
                     (cond
                       [(fx< i 0) base]
                       [(memv (string-ref base i) '(#\/ #\:)) (substring base 0 i)]
                       [else (up (fx- i 1))]))
                   (substring rest 3 (string-length rest)))]
            [else (string-append base "/" rest)]))
        relative))

  (define (submodules who store url commit)
    (let ([bare (repository-path store url)])
      (if (git-succeeds? "-C" bare "cat-file" "-e" (string-append commit ":.gitmodules"))
          (let ([entries (map (lambda (line)
                                (let ([space (let loop ([i 0]) (if (char=? (string-ref line i) #\space) i (loop (fx+ i 1))))])
                                  (cons (substring line 0 space) (substring line (fx+ space 1) (string-length line)))))
                              (lines (git-output who url "-C" bare "config" "--blob" (string-append commit ":.gitmodules")
                                       "--get-regexp" "^submodule\\..*\\.(path|url)$")))])
            (filter values
              (map (lambda (entry)
                     (let ([key (car entry)])
                       (and (string-suffix? ".path" key)
                            (let ([address (assoc (string-append (substring key 0 (fx- (string-length key) 5)) ".url") entries)])
                              (and address (list (cdr entry) (submodule-url url (cdr address))))))))
                   entries)))
          '())))

  ;; Only the plugin's folder is taken, with the submodules inside it and
  ;; no others; git archive leaves submodules out, so each is taken from
  ;; its own clone at the commit the folder names.
  (define (fill-plugin-folder! who store url commit dir target)
    (let ([bare (repository-path store url)] [archive (string-append target ".tar")])
      (make-folders! target)
      (guard (c [#t (delete-file archive #f) (raise c)])
        (git who url "-C" bare "archive" "--format=tar" "-o" archive (if dir (format "~a:~a" commit dir) commit))
        (let-values ([(status output) (run-program "tar" (list "-xf" archive "-C" target))])
          (unless (eqv? status 0) (errorf who "tar failed for ~a: ~a" url output))))
      (delete-file archive #f)
      (for-each
        (lambda (submodule)
          (let* ([path (car submodule)] [sub-url (cadr submodule)]
                 [inside (if dir (without-prefix (string-append dir "/") path) path)])
            (when inside
              (let ([sub-commit (trimmed (git-output who url "-C" bare "rev-parse" (format "~a:~a" commit path)))])
                (update-repository! who store sub-url
                  (not (and (repository-present? store sub-url) (repository-commit store sub-url sub-commit)))
                  (lambda ()
                    (unless (repository-commit store sub-url sub-commit)
                      (errorf who "commit ~a not found in ~a" sub-commit sub-url))
                    (fill-plugin-folder! who store sub-url sub-commit #f (string-append target "/" inside))))))))
        (submodules who store url commit))))

  ;; A library keeps its own clone, since its build may run git, and takes
  ;; every submodule, since its C code comes in as submodules.
  (define (fill-library-folder! who store url commit target id)
    (git who url "clone" "--quiet" "--no-checkout" (repository-path store url) target)
    (git who url "-C" target "remote" "set-url" "origin" url)
    (git who url "-C" target "checkout" "--quiet" "--detach" commit)
    (unless (null? (submodule-paths who url target))
      (call-with-install-step "Fetching" "Fetched" (format "~a submodules" id)
        (lambda (step) (fill-submodules! who url target id "" step)))))

  ;; The checkout's gitlinks, not .gitmodules, as git's own update takes,
  ;; so a stale entry there is passed over.
  (define (submodule-paths who url folder)
    (if (file-exists? (string-append folder "/.gitmodules"))
        (filter values
          (map (lambda (line)
                 (and (string-prefix? "160000 " line)
                      (let ([tab (let loop ([i 0]) (if (char=? (string-ref line i) #\tab) i (loop (fx+ i 1))))])
                        (substring line (fx+ tab 1) (string-length line)))))
               (lines (git-output who url "-C" folder "ls-files" "--stage"))))
        '()))

  ;; Each submodule is fetched at its pinned commit alone, since a vendored
  ;; project's history can take minutes. A remote may refuse a commit that
  ;; no branch or tag ends at, as git's protocol lets it, so that submodule
  ;; takes its full history instead; when nothing was cloned, the shallow
  ;; fetch's own failure is the one to report. A clone can also fail after
  ;; it began, so the remote is blamed only on git's message that the
  ;; direct fetch of the commit failed; translated, that message is taken
  ;; for any other failure.
  (define (fill-submodules! who url folder id prefix step)
    (for-each
      (lambda (path)
        (let ([name (string-append prefix path)] [inside (string-append folder "/" path)])
          (install-step-note! step name)
          (let-values ([(status output)
                        (run-git (list "-C" folder "submodule" "--quiet" "update" "--init" "--depth" "1" "--" path))])
            (unless (eqv? status 0)
              (unless (file-exists? (string-append inside "/.git"))
                (errorf who "git failed for ~a: ~a" url (let ([all (lines output)]) (if (null? all) "" (car (last-pair all))))))
              (call-with-install-step "Fetching" "Fetched"
                (format "~a ~a with its full history, as ~a" id name
                  (if (exists (lambda (line) (string-suffix? "Direct fetching of that commit failed." line)) (lines output))
                      "its remote refused a shallow fetch"
                      "a shallow fetch failed"))
                (lambda (full)
                  (git who url "-C" inside "fetch" "--quiet" "--unshallow" "--tags" "origin" "+refs/heads/*:refs/remotes/origin/*")
                  (git who url "-C" folder "submodule" "--quiet" "update" "--" path)))))
          (fill-submodules! who url inside id (string-append name "/") step)))
      (submodule-paths who url folder))))
