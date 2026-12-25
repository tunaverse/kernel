(library (plugins git-libgit2)
  (export make-git-libgit2-operations)
  (import (chezscheme) (plugins git-operations))

  ;; The C is part of the program, whose symbols are looked for first.
  (define program-symbols (load-shared-object #f))

  (define c-message (foreign-procedure "tg_message" () string))
  (define c-free (foreign-procedure "free" (uptr) void))
  (define c-copy (foreign-procedure "memcpy" (u8* uptr size_t) void))

  ;; Every call that reads a repository or the network lets other threads
  ;; collect, so none is given a Scheme object, which a collection moves.
  (define c-init (foreign-procedure __collect_safe "tg_init" () int))
  (define c-clone (foreign-procedure __collect_safe "tg_clone" (uptr uptr) int))
  (define c-init-repository (foreign-procedure __collect_safe "tg_init_repository" (uptr uptr int) int))
  (define c-fetch (foreign-procedure __collect_safe "tg_fetch" (uptr uptr int int) int))
  (define c-is-shallow (foreign-procedure __collect_safe "tg_is_shallow" (uptr) int))
  (define c-resolve (foreign-procedure __collect_safe "tg_resolve" (uptr uptr uptr) int))
  (define c-blob (foreign-procedure __collect_safe "tg_blob" (uptr uptr uptr uptr) int))
  (define c-list-tree (foreign-procedure __collect_safe "tg_list_tree" (uptr uptr uptr uptr uptr) int))
  (define c-is-ancestor (foreign-procedure __collect_safe "tg_is_ancestor" (uptr uptr uptr) int))
  (define c-log (foreign-procedure __collect_safe "tg_log" (uptr uptr uptr uptr uptr) int))
  (define c-extract (foreign-procedure __collect_safe "tg_extract" (uptr uptr uptr) int))
  (define c-clone-checkout (foreign-procedure __collect_safe "tg_clone_checkout" (uptr uptr uptr uptr) int))
  (define c-checkout (foreign-procedure __collect_safe "tg_checkout" (uptr uptr) int))
  (define c-restore (foreign-procedure __collect_safe "tg_restore" (uptr uptr) int))
  (define c-submodules (foreign-procedure __collect_safe "tg_submodules" (uptr uptr uptr uptr) int))
  (define c-gitlinks (foreign-procedure __collect_safe "tg_gitlinks" (uptr uptr uptr) int))
  (define c-origin (foreign-procedure __collect_safe "tg_origin" (uptr uptr uptr) int))
  (define c-file-allowed (foreign-procedure __collect_safe "tg_file_allowed" () int))

  (define (c-string s)
    (let* ([bytes (string->utf8 s)] [n (bytevector-length bytes)] [p (foreign-alloc (fx+ n 1))])
      (do ([i 0 (fx+ i 1)]) ((fx= i n))
        (foreign-set! 'unsigned-8 p i (bytevector-u8-ref bytes i)))
      (foreign-set! 'unsigned-8 p n 0)
      p))

  (define (call procedure . arguments)
    (let* ([passed (map (lambda (a) (if (string? a) (c-string a) a)) arguments)]
           [result (apply procedure passed)])
      (for-each (lambda (a p) (when (string? a) (foreign-free p))) arguments passed)
      result))

  (define (checked status)
    (when (fx< status 0) (errorf 'git "~a" (c-message)))
    status)

  (define (call-for-bytes procedure . arguments)
    (let* ([word (foreign-sizeof 'void*)] [out (foreign-alloc (fx* 2 word))])
      (foreign-set! 'uptr out 0 0)
      (foreign-set! 'size_t out word 0)
      (let* ([status (apply call procedure (append arguments (list out (+ out word))))]
             [data (foreign-ref 'uptr out 0)]
             [bytes (make-bytevector (if (eqv? data 0) 0 (foreign-ref 'size_t out word)))])
        (unless (eqv? data 0)
          (c-copy bytes data (bytevector-length bytes))
          (c-free data))
        (foreign-free out)
        (values bytes (checked status)))))

  (define (records procedure . arguments)
    (let-values ([(bytes status) (apply call-for-bytes procedure arguments)])
      (define (text start end)
        (let ([part (make-bytevector (fx- end start))])
          (bytevector-copy! bytes start part 0 (fx- end start))
          (utf8->string part)))
      (let loop ([i 0] [start 0] [found '()])
        (cond
          [(fx= i (bytevector-length bytes)) (reverse found)]
          [(fx= (bytevector-u8-ref bytes i) 0) (loop (fx+ i 1) (fx+ i 1) (cons (text start i) found))]
          [else (loop (fx+ i 1) start found)]))))

  (define (pairs items)
    (if (null? items)
        '()
        (cons (cons (car items) (cadr items)) (pairs (cddr items)))))

  (define (space-after text from)
    (let loop ([i from])
      (if (char=? (string-ref text i) #\space) i (loop (fx+ i 1)))))

  ;; git's ref and ref-like locks of a writer that ended. Writers of this
  ;; program end with it and hold the repository's lock in the store, so one
  ;; found under that lock holds nothing.
  (define (clear-locks! path)
    (when (file-directory? path #f)
      (for-each
        (lambda (entry)
          (let ([file (string-append path "/" entry)] [n (string-length entry)])
            (cond
              [(file-directory? file #f) (clear-locks! file)]
              [(and (fx> n 5) (string=? (substring entry (fx- n 5) n) ".lock")) (delete-file file)])))
        (directory-list path))))

  (define (clone! url path)
    (checked (call c-clone url path)))

  (define (fetch! path)
    (clear-locks! path)
    (checked (call c-fetch path 0 0 0)))

  (define (shallow? path)
    (fx= 1 (checked (call c-is-shallow path))))

  (define (pin-refspec commit) (format "+~a:refs/pins/~a" commit commit))

  ;; A depth would cut the history of a clone that holds it.
  (define (fetch-commit! url path commit)
    (clear-locks! path)
    (let ([new? (not (file-exists? (string-append path "/HEAD")))])
      (when new? (checked (call c-init-repository path url 1)))
      (unless (fx= 0 (call c-fetch path (pin-refspec commit) (if (or new? (shallow? path)) 1 0) 0))
        (checked (call c-fetch path 0 0 1)))))

  (define (resolve path revision)
    (let* ([hex (foreign-alloc 41)] [status (call c-resolve path revision hex)])
      (let ([found (and (fx= status 0)
                        (let ([text (make-string 40)])
                          (do ([i 0 (fx+ i 1)]) ((fx= i 40) text)
                            (string-set! text i (integer->char (foreign-ref 'unsigned-8 hex i))))))])
        (foreign-free hex)
        found)))

  (define (blob path revision)
    (let-values ([(bytes status) (call-for-bytes c-blob path revision)])
      (and (fx= status 0)
           (let ([text (bytevector->string bytes (make-transcoder (utf-8-codec) (eol-style lf) (error-handling-mode replace)))])
             (if (eof-object? text) "" text)))))

  (define (list-tree path commit folder)
    (map (lambda (record)
           (let* ([type-end (space-after record 0)] [hash-end (space-after record (fx+ type-end 1))])
             (list (string->symbol (substring record 0 type-end))
                   (substring record (fx+ type-end 1) hash-end)
                   (substring record (fx+ hash-end 1) (string-length record)))))
         (records c-list-tree path commit folder)))

  (define (ancestor? path ancestor commit)
    (fx= 1 (checked (call c-is-ancestor path ancestor commit))))

  (define (commit-log path commit folder)
    (map (lambda (record)
           (let ([end (space-after record 0)])
             (cons (substring record 0 end) (substring record (fx+ end 1) (string-length record)))))
         (records c-log path commit (or folder 0))))

  (define (extract! path revision folder)
    (checked (call c-extract path revision folder)))

  (define (submodules path commit)
    (map (lambda (pair) (list (car pair) (cdr pair)))
         (pairs (records c-submodules path commit))))

  (define (checkout! path folder url commit)
    (checked (call c-clone-checkout path folder url commit)))

  (define (links folder)
    (map (lambda (pair) (cons (cdr pair) (car pair)))
         (pairs (records c-gitlinks folder))))

  (define (gitlinks folder) (map car (links folder)))

  (define (local-url? url)
    (let loop ([i 0])
      (cond
        [(fx= i (string-length url)) #t]
        [(char=? (string-ref url i) #\/) #t]
        [(char=? (string-ref url i) #\:) (string=? "file:" (substring url 0 (fx+ i 1)))]
        [else (loop (fx+ i 1))])))

  (define (submodule-update! folder path full-history)
    (let* ([commit (cdr (assoc path (links folder)))]
           [named (or (assoc path (submodules folder "HEAD"))
                      (errorf 'submodule-update! ".gitmodules names no url for ~a" path))]
           [url (submodule-url (car (records c-origin folder)) (cadr named))]
           [inside (string-append folder "/" path)])
      ;; As git, lest a remote repository take a folder of this machine for
      ;; its own.
      (when (and (local-url? url) (not (fx= 1 (checked (call c-file-allowed)))))
        (errorf 'submodule-update! "transport 'file' not allowed"))
      (unless (file-exists? (string-append inside "/.git"))
        (checked (call c-init-repository inside url 0)))
      (unless (fx= 0 (call c-fetch inside (pin-refspec commit) 1 0))
        (full-history "a shallow fetch failed"
          (lambda ()
            (checked (call c-fetch inside "+refs/heads/*:refs/remotes/origin/*" 0 1)))))
      (checked (call c-checkout inside commit))))

  (define (restore! folder commit)
    (checked (call c-restore folder commit))
    (for-each
      (lambda (link)
        (let ([inside (string-append folder "/" (car link))])
          (when (file-exists? (string-append inside "/.git"))
            (restore! inside (cdr link)))))
      (links folder)))

  (define (make-git-libgit2-operations)
    (checked (c-init))
    (make-git-operations
      clone! fetch! fetch-commit! resolve blob list-tree ancestor? commit-log extract! submodules checkout! gitlinks
      submodule-update! restore!)))
