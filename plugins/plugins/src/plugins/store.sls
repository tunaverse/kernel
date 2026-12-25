(library (plugins store)
  (export
    url-key
    repository-path
    repository-present?
    program-repositories
    seed-repository!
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
    fill-library-folder!
    restore-library-folder!)
  (import (chezscheme) (plugins files) (plugins installs) (plugins git-operations) (plugins locks) (plugins steps))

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

  (define (ops) (current-git-operations))

  ;; An operation's failure is reported as the line that asked for it, and
  ;; names the repository.
  (define (operate who url operation . arguments)
    (guard (c [(error? c)
               (errorf who "git failed for ~a: ~a" url
                 (if (irritants-condition? c)
                     (apply format (condition-message c) (condition-irritants c))
                     (condition-message c)))])
      (apply (operation (ops)) arguments)))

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

  ;; A clone made for one commit has no branches and little history, so it
  ;; is never where a full clone of its address is looked for. Both are under
  ;; repositories, so what a program carries of that folder holds both.
  (define (full-clone url) (string-append (url-key url) ".git"))
  (define (commit-clone url) (string-append ".pins/" (full-clone url)))

  (define (clone-path store clone) (format "~a/repositories/~a" store clone))

  (define (repository-path store url) (clone-path store (full-clone url)))

  (define (cloned? path) (file-exists? (string-append path "/HEAD")))

  ;; commit #f asks for the clone alone.
  (define (holds? path commit)
    (and (cloned? path)
         (or (not commit) (and ((git-operations-resolve (ops)) path (string-append commit "^{commit}")) #t))))

  (define (repository-present? store url) (cloned? (repository-path store url)))

  ;; A program may carry clones, so that what they hold needs no network.
  ;; Fetches go to the store's copy alone.
  (define program-repositories (make-parameter #f))

  (define (carried clone)
    (and (program-repositories)
         (let ([path (string-append (program-repositories) "/" clone)])
           (and (cloned? path) path))))

  (define (copy-tree! from to)
    (if (file-directory? from #f)
        (begin
          (mkdir to)
          (for-each (lambda (entry) (copy-tree! (string-append from "/" entry) (string-append to "/" entry)))
                    (directory-list from)))
        (call-with-port (open-file-input-port from)
          (lambda (in)
            (call-with-port (open-file-output-port to)
              (lambda (out)
                (let ([buffer (make-bytevector 65536)])
                  (let loop ()
                    (let ([n (get-bytevector-n! in buffer 0 65536)])
                      (unless (eof-object? n)
                        (put-bytevector out buffer 0 n)
                        (loop)))))))))))

  ;; A repository is made beside its place and renamed, so one cut short is
  ;; never taken for one. Its lock is held, so what an ended Tuna left
  ;; beside it is deleted first.
  (define (make-repository! path make!)
    (let ([folder (path-parent path)] [left (string-append (path-last path) ".new-")])
      (for-each (lambda (entry)
                  (when (string-prefix? left entry) (delete-tree (string-append folder "/" entry))))
                (directory-list folder)))
    (let ([temporary (format "~a.new-~a" path (gensym->unique-string (gensym)))])
      (guard (c [#t (delete-tree temporary) (raise c)])
        (make! temporary)
        (rename-file temporary path))))

  (define (lines-of path)
    (if (file-exists? path)
        (filter (lambda (line) (not (string=? line "")))
          (string-split (call-with-port (open-input-file path)
                          (lambda (p) (let ([text (get-string-all p)]) (if (eof-object? text) "" text))))
                        #\newline))
        '()))

  ;; The store's clone keeps what it has and gains what the carried one has,
  ;; so a commit fetched since stays. Objects are named by what they hold, so
  ;; none is overwritten. Each file is copied beside its place and renamed,
  ;; and a pack goes before the index that names it, so a Tuna ended in the
  ;; middle leaves nothing half there.
  (define (add-carried! from to)
    (let add! ([name "objects"])
      (let ([source (string-append from "/" name)] [target (string-append to "/" name)])
        (cond
          [(file-directory? source #f)
           (make-folders! target)
           (let-values ([(indexes others) (partition (lambda (entry) (string-suffix? ".idx" entry)) (directory-list source))])
             (for-each (lambda (entry) (unless (string=? entry "info") (add! (string-append name "/" entry))))
               (append others indexes)))]
          [(not (file-exists? target))
           (let ([temporary (format "~a.new-~a" target (gensym->unique-string (gensym)))])
             (copy-tree! source temporary)
             (rename-file temporary target))])))
    ;; A commit whose parents the carried clone lacks is marked so here too,
    ;; or it would be taken for damaged.
    (let ([theirs (lines-of (string-append from "/shallow"))])
      (unless (null? theirs)
        (let* ([file (string-append to "/shallow")] [ours (lines-of file)])
          (write-file-atomically! file
            (apply string-append
              (map (lambda (line) (string-append line "\n"))
                (append ours (remp (lambda (line) (member line ours)) theirs)))))))))

  (define (take-carried! path clone commit)
    (let ([seed (carried clone)])
      (when seed
        (cond
          [(not (cloned? path)) (make-repository! path (lambda (temporary) (copy-tree! seed temporary)))]
          [(and (not (holds? path commit)) (holds? seed commit)) (add-carried! seed path)]))))

  ;; A fetch and a copy from the clone both hold its lock, so pruning
  ;; never deletes a clone being read.
  (define (call-with-clone store clone commit thunk)
    (let ([path (clone-path store clone)])
      (make-folders! (path-parent path))
      (let ([lock (lock-file! (string-append path ".lock") 'exclusive)])
        (guard (c [#t (unlock-file! lock) (raise c)])
          (take-carried! path clone commit)
          (let ([result (thunk path)])
            (unlock-file! lock)
            result)))))

  (define (seed-repository! store url commit)
    (when (and (carried (full-clone url)) (not (holds? (repository-path store url) commit)))
      (call-with-clone store (full-clone url) commit (lambda (path) (void)))))

  (define (update-repository! who store url fetch? thunk)
    (call-with-clone store (full-clone url) #f
      (lambda (path)
        (cond
          [(not (repository-present? store url))
           (call-with-install-step "Fetching" "Fetched" (path-last (url-key url))
             (lambda (step)
               (make-repository! path (lambda (temporary) (operate who url git-operations-clone! url temporary)))))]
          [fetch?
           (call-with-install-step "Updating" "Updated" (path-last (url-key url))
             (lambda (step) (operate who url git-operations-fetch! path)))])
        (thunk))))

  ;; A submodule is wanted at one commit, so where no full clone has it, its
  ;; history is not fetched: a vendored project's can take minutes.
  (define (call-with-commit who store url commit thunk)
    (unless (and (or (repository-present? store url) (carried (full-clone url)))
                 (call-with-clone store (full-clone url) commit
                   (lambda (path) (and (holds? path commit) (begin (thunk path) #t)))))
      (call-with-clone store (commit-clone url) commit
        (lambda (path)
          (unless (holds? path commit)
            (call-with-install-step "Fetching" "Fetched" (path-last (url-key url))
              (lambda (step)
                (let ([fetch! (lambda (path) (operate who url git-operations-fetch-commit! url path commit))])
                  (if (cloned? path)
                      (fetch! path)
                      (make-repository! path fetch!)))))
            (unless (holds? path commit)
              (errorf who "commit ~a not found in ~a" commit url)))
          (thunk path)))))

  (define (repository-commit store url revision)
    ((git-operations-resolve (ops)) (repository-path store url)
      (string-append revision "^{commit}")))

  ;; A bare clone's HEAD names the default branch the remote had when it
  ;; was cloned.
  (define (branch-commit store url branch)
    (repository-commit store url (if branch (string-append "refs/heads/" branch) "HEAD")))

  (define (repository-tree store url commit dir)
    (let* ([resolve (git-operations-resolve (ops))]
           [bare (repository-path store url)]
           [id (resolve bare (if dir (format "~a:~a" commit dir) (format "~a^{tree}" commit)))])
      (and id (resolve bare (string-append id "^{tree}")) id)))

  ;; A file read from the clone, so a plugin skipped on this system is
  ;; never taken out and built.
  (define (repository-file store url tree path)
    (operate 'use-plugin url git-operations-blob (repository-path store url) (format "~a:~a" tree path)))

  (define (repository-listing who store url commit extensions)
    (let ([trees (make-hashtable string-hash string=?)] [mains (make-hashtable string-hash string=?)])
      (for-each
        (lambda (entry)
          (let* ([type (car entry)] [hash (cadr entry)]
                 [parts (string-split (caddr entry) #\/)])
            (cond
              [(and (fx= (length parts) 2) (eq? type 'tree))
               (hashtable-set! trees (cadr parts) hash)]
              [(and (fx= (length parts) 4) (string=? (caddr parts) "src")
                    (member (cadddr parts) (map (lambda (extension) (string-append (cadr parts) extension)) extensions)))
               (hashtable-set! mains (cadr parts) #t)])))
        (operate who url git-operations-list-tree (repository-path store url) commit "plugins"))
      (filter values
        (map (lambda (name) (and (hashtable-contains? mains name) (cons (string->symbol name) (hashtable-ref trees name #f))))
             (vector->list (hashtable-keys trees))))))

  (define (commit-contains? store url ancestor commit)
    ((git-operations-ancestor? (ops)) (repository-path store url) ancestor commit))

  (define (folder-commits who store url commit dir)
    (operate who url git-operations-log (repository-path store url) commit dir))

  ;;; Folders in the store

  ;; Each folder has two lock files and a mark: FOLDER.build.lock is held
  ;; exclusive by the one Tuna filling it, FOLDER.lock shared by every
  ;; Tuna running from it, and FOLDER.built says it is complete. With one
  ;; lock for both, a builder would wait for every Tuna running from the
  ;; folder to exit. The mark is looked at again after each lock is taken,
  ;; since another Tuna may have built or pruned the folder meanwhile.
  (define (built-mark folder) (string-append folder ".built"))

  (define (fetched-mark folder) (string-append folder ".fetched"))

  (define (entry-built? folder) (file-exists? (built-mark folder)))

  ;; With build!, what fill! got whole is kept while build! fails, so that
  ;; the next try fetches nothing; build! is told whether it is such a try,
  ;; in which the folder holds what the last one left.
  (define use-entry!
    (case-lambda
      [(who folder fill!) (use-entry! who folder fill! #f)]
      [(who folder fill! build!)
       (make-folders! (path-parent folder))
       (let loop ()
         (let ([use (lock-file! (string-append folder ".lock") 'shared)])
           (if (entry-built? folder)
               use
               (begin
                 (unlock-file! use)
                 (let ([build (lock-file! (string-append folder ".build.lock") 'exclusive)])
                   (guard (c [#t (unlock-file! build) (raise c)])
                     (unless (entry-built? folder)
                       (let ([kept? (and build! (file-exists? (fetched-mark folder)) (file-directory? folder))])
                         (unless kept?
                           (delete-tree folder)
                           (guard (c [#t (delete-tree folder) (raise c)])
                             (fill! folder))
                           (when build! (write-file-atomically! (fetched-mark folder) "")))
                         (when build! (build! folder kept?))
                         (write-file-atomically! (built-mark folder) "")
                         (delete-file (fetched-mark folder) #f))))
                   (unlock-file! build))
                 (loop)))))]))

  (define (try-use-entry folder)
    (and (entry-built? folder)
         (let ([use (try-lock-file! (string-append folder ".lock") 'shared)])
           (and use
                (if (entry-built? folder)
                    use
                    (begin (unlock-file! use) #f))))))

  ;; Only a folder no Tuna runs from or builds is deleted; the lock files
  ;; stay, since a Tuna that opened one before its deletion would lock a
  ;; file no other Tuna sees. clean! deletes what belongs with the folder
  ;; outside it, under both locks, so no filling Tuna is using it.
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
                      (delete-file (fetched-mark folder) #f)
                      (delete-tree folder)
                      (clean! folder)
                      (unlock-file! use)
                      (unlock-file! build)
                      #t)
                    (begin (unlock-file! build) #f)))))]))

  ;;; Filling a folder

  (define (submodules who bare url commit)
    (map (lambda (entry) (list (car entry) (submodule-url url (cadr entry))))
         (operate who url git-operations-submodules bare commit)))

  ;; A submodule's files go where the .gitmodules says, which a repository
  ;; may point anywhere: out of the folder by .., or through a link of the
  ;; tree's own.
  (define (folder-inside who url target inside)
    (let loop ([folder target] [parts (string-split inside #\/)])
      (if (null? parts)
          folder
          (let ([next (string-append folder "/" (car parts))])
            (when (or (member (car parts) '("" "." "..")) (file-symbolic-link? next))
              (errorf who "~a has a submodule at ~a, which leads out of its folder" url inside))
            (loop next (cdr parts))))))

  ;; Only the plugin's folder is taken, with the submodules inside it and
  ;; no others; an extract leaves submodules out, so each is taken from
  ;; its own clone at the commit the folder names.
  (define (fill-from! who store bare url commit dir target)
    (make-folders! target)
    (operate who url git-operations-extract! bare (if dir (format "~a:~a" commit dir) commit) target)
    (for-each
      (lambda (submodule)
        (let* ([path (car submodule)] [sub-url (cadr submodule)]
               [inside (if dir (without-prefix (string-append dir "/") path) path)])
          (when inside
            (let ([folder (folder-inside who url target inside)]
                  [sub-commit ((git-operations-resolve (ops)) bare (format "~a:~a" commit path))])
              (unless sub-commit
                (errorf who "~a has no submodule at ~a, which its .gitmodules names" url path))
              (call-with-commit who store sub-url sub-commit
                (lambda (sub-bare) (fill-from! who store sub-bare sub-url sub-commit #f folder)))))))
      (submodules who bare url commit)))

  (define (fill-plugin-folder! who store url commit dir target)
    (fill-from! who store (repository-path store url) url commit dir target))

  ;; A library keeps its own clone, since its build may run git, and takes
  ;; every submodule, since its C code comes in as submodules.
  (define (fill-library-folder! who store url commit target id)
    (operate who url git-operations-checkout! (repository-path store url) target url commit)
    (unless (null? (submodule-paths who url target))
      (call-with-install-step "Fetching" "Fetched" (format "~a submodules" id)
        (lambda (step) (fill-submodules! who url target id "" step)))))

  ;; One that cannot be put back is fetched anew by the next try.
  (define (restore-library-folder! who url folder commit)
    (guard (c [#t (delete-file (fetched-mark folder) #f) (raise c)])
      (operate who url git-operations-restore! folder commit)))

  ;; The checkout's gitlinks, not .gitmodules, as git's own update takes,
  ;; so a stale entry there is passed over.
  (define (submodule-paths who url folder)
    (if (file-exists? (string-append folder "/.gitmodules"))
        (operate who url git-operations-gitlinks folder)
        '()))

  (define (fill-submodules! who url folder id prefix step)
    (for-each
      (lambda (path)
        (let ([name (string-append prefix path)])
          (install-step-note! step name)
          (operate who url git-operations-submodule-update! folder path
            (lambda (why fetch!)
              (call-with-install-step "Fetching" "Fetched" (format "~a ~a with its full history, as ~a" id name why)
                (lambda (full) (fetch!)))))
          (fill-submodules! who url (string-append folder "/" path) id (string-append name "/") step)))
      (submodule-paths who url folder))))
