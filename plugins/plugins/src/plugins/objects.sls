#!chezscheme
(library (plugins objects)
  (export manage-objects!)
  (import (chezscheme) (plugins files) (only (kernel program) shared-line? own-line? line-of)
          (only (kernel modules) module-file unshared-reason refuse-module!))

  ;; No procedure of Chez's says which files a compile included, when one of
  ;; them holds no form, or what a file imported outside its libraries. Chez
  ;; writes both in a record at the start of the object. It is read when the
  ;; object is made and at no other time, and a Chez that wrote it otherwise
  ;; would fail each compile here, so the program's build too.
  (define (imports-and-includes compiled)
    (define (field name record) ((csv7:record-field-accessor (record-rtd record) name) record))
    (let ([record (fasl-read (open-bytevector-input-port compiled))])
      (values (map (lambda (import) (field 'path import)) (field 'import-req* record)) (field 'include-req* record))))

  (define (file-bytes path)
    (let ([bytes (call-with-port (open-file-input-port path) get-bytevector-all)])
      (if (eof-object? bytes) (bytevector) bytes)))

  (define (hash-of texts)
    (fxlogand (most-positive-fixnum)
      (fold-left
        (lambda (hash text)
          (let ([n (bytevector-length text)])
            (let loop ([i 0] [hash (fxlogxor hash n)])
              (if (fx= i n)
                  hash
                  (loop (fx+ i 1) (fx*/wraparound (fxlogxor hash (bytevector-u8-ref text i)) #x100000001b3))))))
        #x0bf29ce484222325
        texts)))

  ;; What the program says of an object, in a line before what Chez wrote. Chez
  ;; takes a first line that starts so for a script's, and passes over it
  ;; when it strips an object or converts one. A user who sets print-length
  ;; for what he reads does not mean this.
  (define (stamp hash identity includes imports)
    (parameterize ([print-length #f] [print-level #f])
      (string->utf8 (format "#! ~s\n" (list hash identity includes imports)))))

  (define (read-stamp object)
    (let loop ([end 0])
      (if (fx= (bytevector-u8-ref object end) 10)
          (let ([line (make-bytevector (fx- end 3))])
            (bytevector-copy! object 3 line 0 (fx- end 3))
            (apply values (fx+ end 1) (read (open-input-string (utf8->string line)))))
          (loop (fx+ end 1)))))

  (define (failure? c) (or (error? c) (violation? c)))

  (define (name-without-version name) (filter symbol? name))

  ;; Whether an object is good is the program's to say, not Chez's, which compares
  ;; times: a file saved while it compiles is older than its object, and so
  ;; is one put back from a backup. An object starts with a hash of the
  ;; text it was compiled from, and is loaded only while its files hold
  ;; that text and its imports are those it was compiled against.
  ;;
  ;; An object is read whole, once. Chez would open it three times, and
  ;; find another process's there, of another identity, at the second.
  ;;
  ;; The program's folder is only read. A module of the program that
  ;; imports one the user replaced is compiled into own, a folder of the
  ;; user's laid out as the program's is, where it is looked for first;
  ;; when the replacement is gone, the program's own object is good again.
  (define (manage-objects! program-folder program-identity own new-file!)
    (define compile (compile-library-handler))
    (define make-source (current-make-source-object))

    (define (inside-program path)
      (let ([prefix (string-append program-folder "/")])
        (and (string-prefix? prefix path) (substring path (string-length program-folder) (string-length path)))))

    (define (own-object object)
      (let ([inside (inside-program object)]) (and inside (string-append own inside))))

    ;; Each compile has an identity, since what imports a library works with
    ;; no other compile of it. library-object-filename tells which one is
    ;; loaded: a compile's file has a name no other has, and a library
    ;; loaded from an object takes the name its port is given. One defined
    ;; in any other way, as at the top level, has no identity, and what
    ;; imports it is not kept, which is also all that would follow if Chez
    ;; took no name from a port.
    (define identities (make-hashtable equal-hash equal?))

    ;; The program's name stands for the identity of every library the
    ;; program holds. It is made when plugins compiles, so with --start=,
    ;; where plugins may be older than the program and the folder's modules
    ;; newer than plugins, it stands for no more than plugins imports.
    (define program-files
      (let ([files (make-hashtable equal-hash equal?)] [manager (library-object-filename '(plugins))])
        (define (add! name) (hashtable-set! files name (library-object-filename name)))
        (if (and (path-absolute? manager) (not (inside-program manager)))
            (begin
              (for-each (lambda (name) (unless (library-object-filename name) (add! name))) (library-list))
              (let add-required! ([name '(plugins)])
                (unless (hashtable-contains? files name)
                  (add! name)
                  (for-each add-required! (map name-without-version (library-requirements name))))))
            (for-each add! (library-list)))
        files))

    (define (identity-of name)
      (let ([file (library-object-filename name)])
        (if (equal? file (hashtable-ref program-files name 'none))
            program-identity
            (hashtable-ref identities file #f))))

    (define loaded (make-hashtable equal-hash equal?))

    ;; An import costs time also when the library is there.
    (define (load-library! name)
      (unless (or (hashtable-contains? loaded name) (hashtable-contains? program-files name))
        (interpret `(let () (import (only (library ,name))) #f) (scheme-environment))
        (hashtable-set! loaded name #t)))

    ;; Chez has put the source's folder in source-directories.
    (define (files-read source includes)
      (cons source (map (lambda (name) (with-source-path 'include name values)) includes)))

    ;; A wrong identity would otherwise stop the module at every start: Chez
    ;; refuses a library compiled against another compile of an import, but
    ;; only once the library is imported, which is too late to compile it.
    ;; A file may define no library of the name it is looked for by.
    (define (load-good! name source object)
      (guard (c [(failure? c) #f])
        (let*-values ([(bytes) (file-bytes object)] [(start hash identity includes imports) (read-stamp bytes)])
          (and (eqv? hash (hash-of (map file-bytes (files-read source includes))))
               (for-all
                 (lambda (import)
                   (let ([name (car import)])
                     (guard (c [(failure? c) (hashtable-set! (failures) name c) #f])
                       (load-library! name)
                       (equal? (identity-of name) (cdr import)))))
                 imports)
               (let ([port (open-bytevector-input-port bytes)] [file (string-append object "/" identity)])
                 (set-port-position! port start)
                 (set-port-name! port file)
                 (hashtable-set! identities file identity)
                 (load-compiled-from-port port)
                 (when (member name (library-list)) (load-library! name))
                 #t)))))

    ;; An object is kept with the hash of the texts read here, so a file
    ;; saved while it compiles differs from it at the next start. The
    ;; reader names each file at the first form it finds there, and the
    ;; file is read then. One that changed since the compile began may have
    ;; done so between the reader's opening it and that, so the object is
    ;; not kept; nor is it when the checksum the reader made on opening
    ;; differs, which needs no clock. The module's own file is read before
    ;; the compile too, since a language may give its forms no place.
    (define (compile-and-keep! name source object placed)
      (let-values ([(temporary keep?) (new-file!)])
        (let ([texts (list (cons source (file-bytes source)))] [descriptors '()] [begun (time-placed temporary)])
          (define (note! descriptor)
            (unless (memq descriptor descriptors)
              (set! descriptors (cons descriptor descriptors))
              (set! texts (cons (cons (source-file-descriptor-path descriptor) (text-of descriptor begun)) texts))))
          (define (text-compiled file)
            (let ([found (filter (lambda (entry) (equal? (car entry) file)) texts)])
              (if (null? found)
                  (let ([text (file-bytes file)]) (and (formless? text) text))
                  (and (for-all (lambda (entry) (equal? (cdr entry) (cdar found))) found) (cdar found)))))
          (define compiled
            (guard (c [(serious-condition? c) (delete-file temporary #f) (raise c)])
              (hashtable-set! identities temporary (path-last temporary))
              (parameterize ([current-make-source-object (lambda (file . position) (note! file) (apply make-source file position))])
                (compile source temporary))
              (file-bytes temporary)))
          (define-values (imported included) (imports-and-includes compiled))
          (define refusal (and (shared-line? (line-of source)) (unshared-import source imported)))
          (unless (eqv? placed (time-placed object)) (set! passed? #t))
          (when (and keep? (not passed?) (not refusal))
            (guard (c [(failure? c) (void)])
              (let ([texts (map text-compiled (files-read source included))] [imports (map (lambda (name) (cons name (identity-of name))) imported)])
                (when (and (for-all values texts) (for-all cdr imports))
                  (call-with-port (open-file-output-port temporary (file-options no-fail))
                    (lambda (port)
                      (put-bytevector port (stamp (hash-of texts) (path-last temporary) included imports))
                      (put-bytevector port compiled)))
                  (make-folders! (path-parent object))
                  (rename-file temporary object)))))
          (delete-file temporary #f)
          (for-each raise-failure imported)
          (when refusal
            (refuse-module! name)
            (raise refusal)))))

    ;; The text of a #!kernel file need not show what it imports: a macro may
    ;; write the import, or a library between make it.
    (define (unshared-import source imported)
      (let ([seen (make-hashtable equal-hash equal?)])
        (let refusal ([names imported] [between #f])
          (exists
            (lambda (name)
              (and (not (hashtable-contains? seen name))
                   (let ([reason (unshared-reason name)] [file (module-file name)])
                     (hashtable-set! seen name #t)
                     (cond
                       [reason
                        (condition (make-error) (make-who-condition 'import)
                          (make-message-condition
                            (format "~a starts #!kernel, so it cannot import ~s~@[ through the library ~s~]: ~a" source name between reason)))]
                       [(and file (not (own-line? (line-of file))))
                        (refusal (map name-without-version (library-requirements name (library-requirements-options import))) name)]
                       [else #f]))))
            names))))

    (define (text-of descriptor begun)
      (guard (c [(failure? c) #f])
        (let* ([path (source-file-descriptor-path descriptor)] [text (file-bytes path)])
          (and begun (< (time-placed path) begun)
               (= (source-file-descriptor-checksum descriptor)
                  (source-file-descriptor-checksum (make-source-file-descriptor path (open-bytevector-input-port text))))
               text))))

    ;; The reader does not name a file it finds no form in.
    (define (formless? text)
      (eof-object? (read (transcoded-port (open-bytevector-input-port text) (current-transcoder)))))

    ;; Of processes that compile the same modules at once, the first to place
    ;; one goes on keeping what it makes, and the others keep nothing more:
    ;; objects of several, each made against its own compiler's imports,
    ;; would not fit together, and the next start would compile them again.
    (define passed? #f)

    (define (time-placed object)
      (guard (c [(i/o-error? c) #f])
        (let ([time (file-change-time object)]) (+ (* (time-second time) 1000000000) (time-nanosecond time)))))

    ;; An import recorded in an object may be one that nothing imports any
    ;; more, so its failure is not yet the module's: the module is
    ;; compiled, and fails if it needs it still. A library may be defined
    ;; before the rest of its file fails, and Chez then takes it for
    ;; loaded, so the failure is raised after the compile. What failed is
    ;; not tried a second time in one import, or a failure under n modules
    ;; would be met 2^n times.
    (define failures (make-thread-parameter #f))

    (define (raise-failure key) (cond [(hashtable-ref (failures) key #f) => raise]))

    (define (provide! name source object)
      (parameterize ([failures (or (failures) (make-hashtable equal-hash equal?))])
        (raise-failure object)
        (guard (c [(serious-condition? c) (hashtable-set! (failures) object c) (raise c)])
          (let* ([own (own-object object)] [kept (or own object)] [placed (time-placed kept)])
            (or (and own (load-good! name source own))
                (load-good! name source object)
                (compile-and-keep! name source kept placed))))))

    ;; Chez is told of no object, and so asks its compile handler, which it
    ;; reads next, for every module. It makes the object's folder itself,
    ;; and fails if another process just has, or if it may not, so it is given
    ;; a name without one. Nor is it told of the object of a module whose
    ;; source is gone, which it would load.
    (library-search-handler
      (let ([search (library-search-handler)])
        ;; A name with no file, such as (plugins nosuch), is looked for as a
        ;; part of the module above it. The loader tells a part from the
        ;; module by the two objects' names, which it gets from this search:
        ;; told "object", as Chez is, it would compile the whole module
        ;; again and replace the one that is loaded.
        (define (part-of-module? who name source directories extensions)
          (and (pair? (cdr name))
               (let-values ([(above object found?) (search who (list-head name (fx- (length name) 1)) directories extensions)])
                 (equal? above source))))
        (lambda (who name directories extensions)
          (let-values ([(source object found?) (search who name directories extensions)])
            (if source
                (begin
                  (compile-library-handler
                    (lambda (given given-object)
                      (cond
                        [(not (eq? given source)) (compile given given-object)]
                        [(part-of-module? who name source directories extensions)
                         (make-folders! (path-parent object))
                         (parameterize ([library-search-handler search]) (compile source object))]
                        [else (provide! name source object)])))
                  (values source "object" #f))
                (values #f #f #f))))))))
