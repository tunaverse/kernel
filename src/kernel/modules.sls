(library (kernel modules)
  (export
    kernel-module-body
    kernel-file-body
    import-spec-library
    unshared-reason
    refuse-module!
    made-plugin?
    note-made-plugin!
    library-of-name
    define-public
    this-module-name
    check-import
    install-module-lookup!
    module-file
    module-name?
    prefixed-symbol
    loaded-modules
    load-module!
    eval-in-module
    start-top-level!)
  (import (except (chezscheme) exit) (kernel tasks) (kernel conditions) (kernel names) (kernel program)
          (prefix (only (chezscheme) exit fork-thread dynamic-wind with-mutex sleep set-timer
                        timer-interrupt-handler make-engine collect-request-handler
                        keyboard-interrupt-handler condition-wait register-signal-handler
                        with-interrupts-disabled critical-section disable-interrupts enable-interrupts
                        $primitive generate-interrupt-trap library-search-handler)
                  chez:)
          (prefix (only (rnrs) exit dynamic-wind) rnrs:)
          (only (lang body) form-defined-names unbound-identifier?)
          (only (lang language) call-with-library-lock))

  ;;; Modules

  ;; A module loads once. One whose body raised stays failed: Chez would run
  ;; the body again at the module's next reference, which could only repeat
  ;; the registrations it made before it raised. Chez never frees an
  ;; environment, so each module makes one, for eval-in-module, when first
  ;; needed. added: the procedures eval-in-module defined under new names,
  ;; (name . wrapper).
  (define-record-type module-state
    (nongenerative)
    (sealed #t)
    (fields name (mutable loaded?) (mutable failed?) (mutable environment) (mutable added))
    (protocol
      (lambda (new)
        (lambda (name) (new name #f #f #f '())))))

  (define found-libraries (make-hashtable equal-hash equal?))
  (define modules (make-hashtable equal-hash equal?))
  (define load-order '())

  (define (module-of name)
    (or (hashtable-ref modules name #f)
        (let ([m (make-module-state name)])
          (hashtable-set! modules name m)
          m)))

  (define (module-loaded? name)
    (let ([m (hashtable-ref modules name #f)])
      (and m (module-state-loaded? m))))

  (define (loaded-modules) (reverse load-order))

  (define (import-spec-library spec)
    (cond
      [(not (and (pair? spec) (list? spec))) #f]
      [(memq (car spec) '(only except prefix rename add-prefix drop-prefix alias for library))
       (and (pair? (cdr spec)) (import-spec-library (cadr spec)))]
      [(for-all symbol? spec) spec]
      [(and (pair? (cdr spec)) (for-all symbol? (list-head spec (fx- (length spec) 1))))
       (list-head spec (fx- (length spec) 1))]
      [else #f]))

  ;;; Lookup

  (define (refused-module-name? name)
    (memq (car name) '(csv7 r6rs)))

  (define (kernel-file? path)
    (own-line? (line-of path)))

  ;; The start roots come first, then library-directories as the plugin
  ;; manager sets them. The program's own names resolve only to the program's libraries, so
  ;; no file in a root or the working folder replaces the kernel. With many
  ;; roots, trying each for every lookup costs more than the rest of
  ;; start-up, so each root's top entries are listed once per list of roots
  ;; and a lookup tries first the roots that hold the name's first part.
  (define (install-module-lookup! own-directories start-roots)
    (let ([search-own (library-search-handler)] [index (cons #f #f)])
      (define (entry-parts entry extensions)
        (let ([n (string-length entry)])
          (fold-left
            (lambda (parts extension)
              (let ([m (string-length extension)])
                (if (and (fx> n m) (string=? (substring entry (fx- n m) n) extension))
                    (cons (substring entry 0 (fx- n m)) parts)
                    parts)))
            (list entry)
            extensions)))
      (define (first-parts root extensions)
        (let ([parts (make-hashtable string-hash string=?)])
          (for-each (lambda (entry)
                      (for-each (lambda (part) (hashtable-set! parts part #t)) (entry-parts entry extensions)))
                    (guard (c [(i/o-error? c) '()]) (directory-list (car root))))
          (hashtable-keys parts)))
      (define (part-roots roots)
        (let ([table (make-hashtable string-hash string=?)] [extensions (map car (library-extensions))])
          (for-each
            (lambda (root)
              (vector-for-each
                (lambda (part) (hashtable-update! table part (lambda (holders) (cons root holders)) '()))
                (first-parts root extensions)))
            (reverse roots))
          table))
      ;; Any thread may search, so a new index replaces the old whole, in
      ;; one assignment, and is never changed after.
      (define (roots)
        (let ([directories (library-directories)] [current index])
          (if (eq? (car current) directories)
              (cdr current)
              (let* ([all (remp (lambda (root) (member root own-directories)) directories)]
                     [indexed (cons all (part-roots all))])
                (set! index (cons directories indexed))
                indexed))))
      (define (search who name extensions)
        (let ([indexed (roots)])
          (let-values ([(source object found?)
                        (default-library-search-handler who name
                          (hashtable-ref (cdr indexed) (symbol->string (car name)) '()) extensions)])
            (if (or source found?)
                (values source object found?)
                (default-library-search-handler who name (car indexed) extensions)))))
      (define (refuse-lookup who name extensions)
        (let-values ([(source object found?) (search who name extensions)])
          (if (and source (not (kernel-file? source)))
              (assertion-violation who "a library is first loaded on the main thread" name)
              (values source object found?))))
      (library-directories (append own-directories start-roots))
      (set! module-search
        (lambda (who name extensions)
          (if (memq (car name) kernel-parts)
              (search-own who name own-directories extensions)
              (search who name extensions))))
      (library-search-handler
        (lambda (who name directories extensions)
          (cond
            [(memq (car name) kernel-parts) (module-search who name extensions)]
            [(refused-module-name? name) (errorf who "a module cannot be named ~s" name)]
            [(on-main-thread?)
             (let-values ([(source object found?) (module-search who name extensions)])
               (when source (hashtable-set! found-libraries name source))
               (values source object found?))]
            [(hashtable-ref found-libraries name #f) (module-search who name extensions)]
            [else (refuse-lookup who name extensions)])))))

  (define module-search #f)
  (define kernel-parts (list 'kernel 'lang (string->symbol program-name)))

  (define (module-file name)
    (unless (module-name? name) (assertion-violation 'module-file "not a module name" name))
    (and (not (refused-module-name? name))
         (let-values ([(source object found?) (module-search 'module-file name (library-extensions))])
           source)))

  (define (search-library who name)
    ((library-search-handler) who name (library-directories) (library-extensions)))

  ;;; Module bodies

  (define module-property)
  (define assigned-property)

  (meta define (site-module id lookup)
    (let ([probe (datum->syntax id 'this-module)])
      (and (not (unbound-identifier? probe))
           (lookup probe #'module-property))))

  ;; The imports' bodies run first, so the module ranks above them.
  (define (module-started! name specs)
    (check-main-thread 'import)
    (let ([m (hashtable-ref modules name #f)])
      (when (and m (module-state-failed? m))
        (errorf 'import (string-append "module ~s failed to load; fix it, then " (remedy name)) name)))
    (run-modules! (filter (lambda (import) (and import (hashtable-contains? found-libraries import)))
                          (map import-spec-library specs)))
    (let ([m (module-of (rank-module! name))])
      (module-state-loaded?-set! m #t)
      (begin-body! (module-state-name m) failed-body! (fx> loads-running 0))))

  ;; A raise from module-loaded's advice must not fail the body: Chez would
  ;; run the body of a library whose invocation failed again on its next
  ;; reference.
  (define (module-finished! running)
    (let ([name (running-body-name running)])
      (unless (member name load-order) (set! load-order (cons name load-order)))
      (set! top-level-behind (cons name top-level-behind))
      (call-reporting (lambda () (module-loaded name)))
      (finish-body! running)))

  (define (failed-body! name)
    (let ([m (module-of name)])
      (module-state-loaded?-set! m #f)
      (module-state-failed?-set! m #t)))

  ;; Chez runs the bodies of the imports a library refers to before its
  ;; own, so a body that raises may leave others under way; each is
  ;; dropped once the load is left.
  (define loads-running 0)

  (define (run-module! name)
    (unless (module-loaded? name)
      (let ([invoked? #f] [outer (running-body-records)])
        (dynamic-wind
          (lambda () (set! loads-running (fx+ loads-running 1)))
          (lambda () (invoke-module! name) (set! invoked? #t))
          (lambda ()
            (set! loads-running (fx- loads-running 1))
            (unless invoked?
              (drop-bodies-since! outer)
              (forget-raised-in-body!))))
        (when (null? outer) (sync-top-level!)))))

  ;; Visited as well as invoked: a library invoked from its object file
  ;; without its compile-time information cannot be imported at the top
  ;; level after.
  (define (invoke-module! name)
    (call-with-library-lock
      (lambda ()
        (eval `(let () (import (only ,name)) #f) (scheme-environment))
        (invoke-library name))))

  (define (run-modules! names)
    (for-each run-module! (filter (lambda (name) (hashtable-contains? found-libraries name)) names)))

  (define (load-module! name)
    (unless (module-name? name) (assertion-violation 'load-module! "not a module name" name))
    (check-main-thread 'load-module!)
    (unless (module-loaded? name)
      (unless (made-plugin? name)
        (let-values ([(source object found?) (search-library 'load-module! name)])
          (unless source (assertion-violation 'load-module! "not a module" name))))
      (run-module! name)
      (unless (module-loaded? name) (assertion-violation 'load-module! "not a module" name))))

  ;;; Plugins a form makes

  (define (made-plugin? name) (eq? (hashtable-ref found-libraries name #f) 'made))

  (define (remedy name) (if (made-plugin? name) "evaluate its whole plugin form again" (string-append "restart " program-title)))

  ;; Chez makes a library that is entered again another instance, which the
  ;; code that imported the first does not see. A plugin's procedures are the
  ;; same changeable ones in each instance, so running the last gives every
  ;; caller its procedures.
  (define (note-made-plugin! name)
    (check-main-thread 'plugin)
    (hashtable-set! found-libraries name 'made)
    (let ([m (hashtable-ref modules name #f)])
      (when m
        (hashtable-set! modules name (make-module-state (module-state-name m)))
        (run-module! name))))

  ;; A form that took the name of a file or of a loaded library would leave
  ;; that library's importers with the old one. A process with no lookup,
  ;; such as a tool that only expands the code, has none to protect.
  (define (library-of-name name)
    (and module-search (not (made-plugin? name))
         (or (module-file name) (and (member name (library-list)) "a loaded library"))))

  (meta define (import-specs forms)
    (let loop ([forms forms] [specs '()])
      (syntax-case forms ()
        [() (reverse specs)]
        [((b form ...) rest ...)
         (and (identifier? #'b) (free-identifier=? #'b #'begin))
         (loop #'(form ... rest ...) specs)]
        [((i spec ...) rest ...)
         (and (identifier? #'i) (free-identifier=? #'i #'import))
         (loop #'(rest ...) (append (reverse (syntax->datum #'(spec ...))) specs))]
        [(form rest ...) (loop #'(rest ...) specs)])))

  ;; A macro, so that a module's top level, at expansion, and the top level,
  ;; at run time, take one list.
  (define-syntax chez-definition-keywords
    (syntax-rules ()
      [(_) (list #'define-syntax #'define-values #'define-record-type #'define-record #'define-enumeration
                 #'define-condition-type #'define-ftype #'define-structure #'module #'alias
                 #'trace-define #'trace-define-syntax)]))

  ;; Only Chez's own definition forms written at a module's top level are
  ;; exported here; define-public exports its own names, so a macro built on
  ;; it needs nothing, and a name a macro defines with Chez's forms stays
  ;; private, as in a Chez module.
  (meta define module-definition-keywords (cons #'meta (chez-definition-keywords)))

  (meta define (chez-definition? form)
    (syntax-case form ()
      [(head . rest)
       (and (identifier? #'head)
            (exists (lambda (keyword) (free-identifier=? #'head keyword)) module-definition-keywords))]
      [_ #f]))

  (meta define (import-form? form)
    (syntax-case form ()
      [(i . specs) (and (identifier? #'i) (free-identifier=? #'i #'import))]
      [_ #f]))

  (meta define (assigned-names forms)
    (let walk ([x forms] [found '()])
      (cond
        [(and (pair? x) (eq? (car x) 'set!) (pair? (cdr x)) (symbol? (cadr x)) (not (memq (cadr x) found)))
         (walk (cddr x) (cons (cadr x) found))]
        [(pair? x) (walk (cdr x) (walk (car x) found))]
        [(vector? x) (walk (vector->list x) found)]
        [else found])))

  (meta define (private-name? id)
    (let ([s (symbol->string (syntax->datum id))])
      (and (fx> (string-length s) 0) (char=? (string-ref s 0) #\%))))

  (meta define (assigned? id lookup)
    (let ([probe (datum->syntax id 'this-module)])
      (and (not (unbound-identifier? probe))
           (let ([assigned (lookup probe #'assigned-property)])
             (and assigned (memq (syntax->datum id) assigned) #t)))))

  ;; (rnrs)'s exit and dynamic-wind are bindings distinct from Chez's, and
  ;; an import of (rnrs) gives them back too.
  (meta define replaced-chez-bindings
    (list (list 'exit #'chez:exit #'rnrs:exit)
          (list 'fork-thread #'chez:fork-thread)
          (list 'dynamic-wind #'chez:dynamic-wind #'rnrs:dynamic-wind)
          (list 'with-mutex #'chez:with-mutex)
          (list 'sleep #'chez:sleep)
          (list 'condition-wait #'chez:condition-wait)
          (list 'register-signal-handler #'chez:register-signal-handler)
          (list 'set-timer #'chez:set-timer)
          (list 'timer-interrupt-handler #'chez:timer-interrupt-handler)
          (list 'make-engine #'chez:make-engine)
          (list 'collect-request-handler #'chez:collect-request-handler)
          (list 'keyboard-interrupt-handler #'chez:keyboard-interrupt-handler)
          (list 'with-interrupts-disabled #'chez:with-interrupts-disabled)
          (list 'critical-section #'chez:critical-section)
          (list 'disable-interrupts #'chez:disable-interrupts)
          (list 'enable-interrupts #'chez:enable-interrupts)
          (list '$primitive #'chez:$primitive)
          (list 'generate-interrupt-trap #'chez:generate-interrupt-trap)
          (list 'library-search-handler #'chez:library-search-handler)))

  ;; Follows an import, where the names it gave are bound in its context.
  ;; A habitual (import (chezscheme)) would otherwise silently undo what
  ;; the program replaces.
  (define-syntax check-import
    (lambda (x)
      (syntax-case x ()
        [(_ form)
         (let ([back (map car
                          (filter
                            (lambda (entry)
                              (let ([id (syntax-case #'form () [(i . specs) (datum->syntax #'i (car entry))])])
                                (exists (lambda (chez) (free-identifier=? id chez)) (cdr entry))))
                            replaced-chez-bindings))])
           (unless (null? back)
             (syntax-violation 'import
               (format "gives back Chez's ~{~a~^, ~}, which the kernel replaces or withholds; import ~a under another name"
                 back (if (null? (cdr back)) "it" "them"))
               #'form))
           #'(begin))])))

  (define (define-value module symbol value doc)
    (if (procedure? value)
        (define-changeable! (module-state-name (module-of module)) symbol value doc)
        value))

  ;; Chez lets no code outside a library name a variable the library assigns,
  ;; and what eval-in-module compiles is outside, so a private name's value is
  ;; in a box, and its place is (box). Nor does Chez export a variable that is
  ;; assigned, so a public name's place is one that never is.
  (define place)

  (define assigned-name
    (make-variable-transformer
      (lambda (x)
        (lambda (lookup)
          (define (value id) (syntax-case (lookup id #'place) () [(state) #'(unbox state)] [variable #'variable]))
          (syntax-case x (set!)
            [(set! id new)
             (syntax-case (lookup #'id #'place) ()
               [(state) #'(set-box! state new)]
               [_ (syntax-violation 'set! (format "a public name cannot be assigned; call it %~a, not" (syntax->datum #'id)) #'id)])]
            [(id . arguments) (identifier? #'id) #`(#,(value #'id) . arguments)]
            [id (identifier? #'id) (value #'id)])))))

  ;; Chez names a procedure after the variable it is first bound to, so the
  ;; value is bound first to a variable named with the exported name: an
  ;; error or a stack sample then says which module's definition it is.
  (define-syntax define-public
    (lambda (x)
      (lambda (lookup)
        (define (parts form)
          (syntax-case form ()
            [(_ (name . formals) doc body1 body2 ...)
             (and (identifier? #'name) (string? (syntax->datum #'doc)))
             (values #'name #'(lambda formals body1 body2 ...) #'doc)]
            [(_ (name . formals) body1 body2 ...)
             (identifier? #'name)
             (values #'name #'(lambda formals body1 body2 ...) #f)]
            [(_ name expr) (identifier? #'name) (values #'name #'expr #f)]
            [(_ name) (identifier? #'name) (values #'name #'(void) #f)]
            [_ (syntax-violation 'define-public "invalid syntax" form)]))
        (syntax-case x ()
          [(_ head body ...)
           (let-values ([(name expr doc) (parts x)])
             (let ([module (site-module name lookup)])
               (if module
                   (let ([symbol (datum->syntax name (prefixed-symbol module (syntax->datum name)))])
                     (with-syntax ([name name] [symbol symbol]
                                   [value #`(define-value '#,(datum->syntax name module) '#,symbol (let ([#,symbol #,expr]) #,symbol) #,doc)]
                                   ;; A name written in this template would bring the template's
                                   ;; whole scope into the module's object, 33 KB.
                                   [(state) (generate-temporaries #'(name))])
                       (cond
                         [(not (assigned? #'name lookup))
                          (if (private-name? #'name)
                              #'(define name value)
                              #'(begin (define name value) (export (rename (name symbol)))))]
                         [(private-name? #'name)
                          #'(begin (define state (box value)) (define-syntax name assigned-name) (define-property name place #'(state)))]
                         [else
                          #'(begin
                              (define state value) (define-syntax name assigned-name) (define-property name place #'state)
                              (export (rename (state symbol))))])))
                   #'(define head body ...))))]))))

  (define-syntax module-forms
    (lambda (x)
      (lambda (lookup)
        (syntax-case x ()
          [(_ name running) #'(module-finished! running)]
          [(k name running (b form ...) rest ...)
           (and (identifier? #'b) (free-identifier=? #'b #'begin))
           #'(k name running form ... rest ...)]
          [(k name running form rest ...)
           (import-form? #'form)
           #'(begin form (check-import form) (k name running rest ...))]
          [(k name running (d . definition) rest ...)
           (and (identifier? #'d) (free-identifier=? #'d #'define))
           #'(begin (define-public . definition) (k name running rest ...))]
          [(k name running form rest ...)
           (chez-definition? #'form)
           (let ([module (syntax->datum #'name)])
             (with-syntax ([(defined ...) (remp private-name? (form-defined-names #'form lookup))])
               (with-syntax ([(symbol ...)
                              (map (lambda (id) (datum->syntax id (prefixed-symbol module (syntax->datum id))))
                                   #'(defined ...))])
                 #'(begin form (export (rename (defined symbol) ...)) (k name running rest ...)))))]
          [(k name running (p . parts) rest ...)
           (and (identifier? #'p) (eq? (syntax->datum #'p) 'plugin) (unbound-identifier? #'p))
           (syntax-violation 'plugin "a plugin is made at the top level, or by its file's first form, not here" #'(p . parts) #'p)]
          [(k name running form rest ...)
           #'(begin form (k name running rest ...))]))))

  (define (module-name-transformer x)
    (lambda (lookup)
      (syntax-case x ()
        [(k) #`'#,(datum->syntax #'k (lookup #'k #'module-property))])))

  (define-syntax this-module-name
    (lambda (x) (syntax-violation 'this-module "only in a module's code" x)))

  ;; this-module and %scope are captured on purpose, in the context of an
  ;; identifier of the module's own, author. A form given to %scope takes
  ;; that context, so it sees what the module's top-level code sees; that is
  ;; how eval-in-module works. The author's forms go in a module nested
  ;; inside the import of the names the program replaces, so that they may define
  ;; those names too.
  (define-syntax kernel-module-body
    (lambda (x)
      (syntax-case x ()
        [(_ author name form ...)
         (with-syntax ([this-module (datum->syntax #'author 'this-module)]
                       [%scope (datum->syntax #'author '%scope)]
                       [scope-symbol (datum->syntax #'author (prefixed-symbol (syntax->datum #'name) '%scope))]
                       [replaced (datum->syntax #'author '(kernel replaced))]
                       [specs (datum->syntax #'author (import-specs #'(form ...)))]
                       [assigned (datum->syntax #'author (assigned-names (syntax->datum #'(form ...))))])
           #'(begin
               (implicit-exports #t)
               (import replaced)
               (module body ()
                 (implicit-exports #t)
                 (define-syntax this-module module-name-transformer)
                 (define-property this-module module-property 'name)
                 (define-property this-module assigned-property 'assigned)
                 (define-syntax %scope
                   (lambda (y)
                     (syntax-case y ()
                       [(_ e) (datum->syntax #'%scope (syntax->datum #'e))])))
                 (export (rename (%scope scope-symbol)))
                 (define running (module-started! 'name 'specs))
                 (module-forms name running form ...))
               (export (import body))))])))

  (define-syntax kernel-file-body
    (lambda (x)
      (syntax-case x ()
        [(k name first form ...)
         (equal? (heading-name (syntax->datum #'first)) (syntax->datum #'name))
         #'(kernel-module-body k name form ...)]
        [(_ name . forms)
         ;; An empty file's error has no place, and no who, for which the
         ;; report puts the file.
         (syntax-violation (and (pair? (syntax->datum #'forms)) 'plugin)
           (let ([name (syntax->datum #'name)])
             (format "a file imported as ~s starts with (plugin ~s), not" name (if (null? (cdr name)) (car name) name)))
           (syntax-case #'forms ()
             [((p given) . rest) (heading-name (syntax->datum #'(p given))) #'given]
             [(first . rest) #'first]
             [_ #'forms]))])))

  ;; A tool that only reads files expands them with no program running, and
  ;; so with Chez's own lookup.
  (define (source-file name)
    (if module-search
        (module-file name)
        (let-values ([(source object found?)
                      ((library-search-handler) 'import name (library-directories) (library-extensions))])
          source)))

  ;; Every program loads a #!kernel file, so what it imports must be there in
  ;; all of them. Why the library named is not, or #f.
  (define (unshared-reason name)
    (cond
      [(eq? (car name) (string->symbol program-name)) (format "only ~a has it" program-title)]
      [(or (memq (car name) kernel-parts) (made-plugin? name)) #f]
      [(source-file name)
       => (lambda (file)
            (and (program-line? (line-of file))
                 (format "only ~a has it, since ~a starts #!~a; a plugin that takes a shared one's name must start #!kernel"
                   program-title file program-name)))]
      [else #f]))

  ;; Chez has a library defined once it is compiled, so one refused then
  ;; would run when next imported.
  (define (refuse-module! name) (module-state-failed?-set! (module-of name) #t))

  ;;; Evaluating in a module

  (define (scope-environment m scope)
    (or (module-state-environment m)
        (let ([env (call-with-library-lock (lambda () (environment `(only ,(module-state-name m) ,scope))))])
          (module-state-environment-set! m env)
          env)))

  ;; The module's compiled code cannot see a name eval-in-module added, so
  ;; each form evaluated in the module gets those names bound around it.
  (define (in-scope m form added proc)
    (let* ([name (module-state-name m)] [scope (prefixed-symbol name '%scope)])
      (call-as-owner name
        (lambda ()
          (proc (list scope (if (null? added) form `(let ,(map (lambda (a) `[,(car a) ',(cdr a)]) added) ,form)))
                (scope-environment m scope))))))

  (define (evaluate-in m form added) (in-scope m form added eval))

  (define (expands-in? m form added)
    (guard (c [(syntax-violation? c) #f])
      (in-scope m form added expand)
      #t))

  (define (own-procedure? name symbol)
    (let ([w (definition-wrapper symbol)])
      (and w (eq? (changeable-definer w) name))))

  (define (bound-probe x)
    (syntax-case x ()
      [(_ id) (if (unbound-identifier? #'id) #'#f #'#t)]))

  (define (bound-in-module? m id)
    (evaluate-in m `(let-syntax ([probe ',bound-probe]) (probe ,id)) '()))

  (define (documentation-string body)
    (and (pair? body) (string? (car body)) (pair? (cdr body)) (car body)))

  (define (restart-needed m message . irritants)
    (apply errorf 'eval-in-module (string-append message "; " (remedy (module-state-name m)) " to apply it") irritants))

  ;; A value is an immutable variable the module's compiled code may have
  ;; folded in, and a macro or record type was used when that code
  ;; compiled, so changing one needs a restart. A new value is refused too:
  ;; procedures evaluated before a later redefinition of it would keep the
  ;; value they saw.
  (define (eval-in-module form name)
    (unless (module-name? name) (assertion-violation 'eval-in-module "not a module name" name))
    (check-main-thread 'eval-in-module)
    (let ([m (hashtable-ref modules name #f)])
      (unless (and m (module-state-loaded? m))
        (assertion-violation 'eval-in-module "not a loaded module" name))
      (let-values ([(defined expr doc) (definition-parts form)])
        (cond
          [defined (define-in-module! m defined expr doc)]
          [(and (pair? form) (eq? (car form) 'begin) (list? form))
           (let loop ([forms (cdr form)])
             (cond
               [(null? forms) (void)]
               [(null? (cdr forms)) (eval-in-module (car forms) name)]
               [else (eval-in-module (car forms) name) (loop (cdr forms))]))]
          [(and (pair? form) (memq (car form) chez-definition-symbols))
           (restart-needed m "~s defines syntax, a record type or values" (car form))]
          [else (evaluate-form-in-module! m form)]))))

  (define (define-in-module! m defined expr doc)
    (let* ([name (module-state-name m)] [symbol (prefixed-symbol name defined)] [added (module-state-added m)])
      (cond
        [(own-procedure? name symbol)
         (let ([v (evaluate-in m expr added)])
           (unless (procedure? v) (restart-needed m "the new value of ~s is not a procedure" defined))
           (define-changeable! name symbol v doc)
           (void))]
        [(bound-in-module? m defined)
         (restart-needed m "~s is a value, syntax or import of module ~s" defined name)]
        [else
         (let* ([w (make-changeable-wrapper symbol)]
                [v (evaluate-in m expr (cons (cons defined w) added))])
           (unless (procedure? v) (restart-needed m "~s is a new value, not a procedure" defined))
           (define-changeable! name symbol v doc w)
           (note-added! m (list (cons symbol w)))
           (void))])))

  ;; A form that does not expand as an expression, such as a use of a
  ;; macro that defines with define-public, is evaluated as definitions;
  ;; define-public's export is allowed only in a module, so they go in one.
  ;; Only expanding tells the two apart: a form may raise a syntax
  ;; violation as it runs, and running it again would repeat what it did.
  (define (evaluate-form-in-module! m form)
    (let ([added (module-state-added m)])
      (if (expands-in? m `(let () ,form) added)
          (evaluate-in m `(let () ,form) added)
          (let ([before (module-definitions (module-state-name m))])
            (evaluate-in m `(let () (module () ,form) (void)) added)
            (note-added! m (remp (lambda (d) (assq (car d) before))
                                 (module-definitions (module-state-name m))))))))

  (define (note-added! m definitions)
    (let ([prefix (string-length (symbol->string (prefixed-symbol (module-state-name m) (string->symbol ""))))])
      (for-each
        (lambda (d)
          (let ([s (symbol->string (car d))])
            (module-state-added-set! m
              (cons (cons (string->symbol (substring s prefix (string-length s))) (cdr d)) (module-state-added m))))
          (when top-level (define-top-level-value (car d) (cdr d) top-level)))
        definitions)))

  (define chez-definition-symbols
    (cons 'meta (map syntax->datum (chez-definition-keywords))))

  ;; Chez names a procedure after the variable it is first bound to, so a
  ;; redefinition keeps its exported name only through this let.
  (define (definition-parts form)
    (if (and (pair? form) (eq? (car form) 'define) (pair? (cdr form)))
        (let ([head (cadr form)])
          (cond
            [(pair? head)
             (values (car head) `(lambda ,(cdr head) ,@(cddr form)) (documentation-string (cddr form)))]
            [(and (symbol? head) (pair? (cddr form)) (null? (cdddr form)))
             (values head (caddr form) #f)]
            [else (values #f #f #f)]))
        (values #f #f #f)))

  ;;; The top level

  ;; The configuration, REPLs and the plugin manager evaluate in Chez's
  ;; interaction environment on the main thread; it gets the names modules
  ;; get, a define that overrides a module's changeable procedure, and an
  ;; import that refuses Chez's replaced names and runs the bodies of the
  ;; modules it imports.
  (define top-level #f)
  (define exporters (make-eq-hashtable))

  (define (start-top-level!)
    (set! top-level (copy-environment (scheme-environment) #t))
    (eval '(import (kernel replaced)) top-level)
    (define-top-level-syntax 'define top-level-define top-level)
    (for-each
      (lambda (keyword) (define-top-level-syntax (syntax->datum keyword) (top-level-definer keyword) top-level))
      top-level-definers)
    (define-top-level-syntax 'import top-level-import top-level)
    (interaction-environment top-level))

  (define (exported-name? symbol) (hashtable-contains? exporters symbol))

  (define (top-level-define-value symbol current value)
    (cond
      [(changeable? current) (override-set! current value)]
      [else (error 'define (refusal-message symbol))]))

  (define (changeable-name? symbol)
    (and (top-level-bound? symbol top-level) (changeable? (top-level-value symbol top-level))))

  (define (refusal-message symbol)
    (format (if (changeable-name? symbol)
                "~s is ~s's changeable procedure; override it with define"
                "~s is ~s's definition and cannot be defined again")
            symbol (hashtable-ref exporters symbol #f)))

  ;; Only a define written at the top level overrides: one in a body expands
  ;; through this macro too, and would change the procedure for every caller.
  ;; Chez's own define-record-type asks $syntax-top-level? the same way.
  (define (top-level-define x)
    (syntax-case x ()
      [(k (name . formals) body1 body2 ...)
       (identifier? #'name)
       #'(k name (lambda formals body1 body2 ...))]
      [(k name expr)
       (and (identifier? #'name) (exported-name? (syntax->datum #'name)))
       (let ([symbol (syntax->datum #'name)])
         (unless (($primitive $syntax-top-level?))
           (syntax-violation 'define
             (if (changeable-name? symbol)
                 (format "~s is ~s's changeable procedure; only a define at the top level overrides it"
                         symbol (hashtable-ref exporters symbol #f))
                 (refusal-message symbol))
             x #'name))
         #'(top-level-define-value 'name name expr))]
      [(k . rest) #'(define . rest)]))

  ;; meta needs no keyword of its own: the definition it wraps expands
  ;; through these, and form-defined-names would not take the top level's
  ;; define for Chez's.
  (define top-level-definers (chez-definition-keywords))

  (define (top-level-definer keyword)
    (lambda (x)
      (lambda (lookup)
        (syntax-case x ()
          [(_ . rest)
           (let ([form #`(#,keyword . rest)])
             (for-each
               (lambda (id)
                 (let ([symbol (syntax->datum id)])
                   (when (exported-name? symbol)
                     (syntax-violation (syntax->datum keyword) (refusal-message symbol) x id))))
               (form-defined-names form lookup))
             form)]))))

  (define (top-level-import x)
    (syntax-case x ()
      [(k spec ...)
       (let ([names (filter values (map import-spec-library (syntax->datum #'(spec ...))))])
         (with-syntax ([names (datum->syntax #'k names)] [form x])
           (if (exists renaming-spec? (syntax->datum #'(spec ...)))
               (with-syntax ([checker (datum->syntax #'k (module-names-checker #'k x))])
                 #'(begin
                     (module () (import spec ...) (define-syntax check 'checker) (check k))
                     (import spec ...) (check-import form) (run-imported! 'names)))
               #'(begin (import spec ...) (check-import form) (run-imported! 'names)))))]))

  (define (renaming-spec? spec)
    (and (pair? spec) (list? spec)
         (or (memq (car spec) '(rename prefix alias add-prefix drop-prefix))
             (and (memq (car spec) '(only except for)) (pair? (cdr spec)) (renaming-spec? (cadr spec))))))

  ;; The import is tried first inside a module, so a refusal comes before
  ;; it binds anything at the top level. Inside, a name the import left
  ;; alone refers to what it refers to outside, and a module's own name
  ;; imported again refers to the same export.
  (define (module-names-checker outer form)
    (lambda (x)
      (syntax-case x ()
        [(_ inner)
         (begin
           (vector-for-each
             (lambda (symbol)
               (unless (free-identifier=? (datum->syntax #'inner symbol) (datum->syntax outer symbol))
                 (syntax-violation 'import (refusal-message symbol) form)))
             (hashtable-keys exporters))
           #'(begin))])))

  (define (run-imported! names)
    (run-modules! (filter (lambda (name) (hashtable-contains? found-libraries name)) names)))

  ;; A module's % procedures are not exported, so no import reaches them,
  ;; but the top level binds them, so the user can call and redefine any
  ;; helper.
  (define (private-definitions name)
    (let ([prefix (string-length (symbol->string (prefixed-symbol name (string->symbol ""))))])
      (filter (lambda (d)
                (let ([s (symbol->string (car d))])
                  (and (fx> (string-length s) prefix) (char=? (string-ref s prefix) #\%))))
              (module-definitions name))))

  ;; The modules loaded since the top level last caught up, newest first: a
  ;; start that loads many modules would otherwise look at every loaded
  ;; module after each load.
  (define top-level-behind '())

  (define (sync-top-level!)
    (when (and top-level (pair? top-level-behind))
      (let ([names (reverse top-level-behind)])
        (set! top-level-behind '())
        (for-each sync-module! names))))

  ;; An import here only binds names, so it is interpreted, not compiled.
  (define (sync-module! name)
    ;; A made plugin's procedures are bound by value, as a % procedure is, so
    ;; that new code can name one the plugin's last form has dropped.
    (let ([privates (if (made-plugin? name) (module-definitions name) (private-definitions name))])
      (call-with-library-lock (lambda () (interpret `(import ,name) top-level)))
      (for-each (lambda (d) (define-top-level-value (car d) (cdr d) top-level)) privates)
      (for-each (lambda (symbol) (hashtable-set! exporters symbol name))
                (append (call-with-library-lock (lambda () (library-exports name))) (map car privates))))))
