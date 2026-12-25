(library (plugins plugin-forms)
  (export plugin eval-plugin-form compile-plugin-form call-placing-errors)
  (import (chezscheme) (plugins scripts) (only (kernel) module-definitions) (kernel names) (kernel settings)
          (only (kernel modules) kernel-module-body made-plugin? note-made-plugin! library-of-name)
          (only (lang language) call-with-library-lock))

  ;; A name a macro writes in its template is its own, and no importer sees
  ;; it, so every form is put in the context of the plugin's name, whoever
  ;; wrote it, as Racket does with a module form a macro makes.
  (meta define (without-context x)
    (or (syntax->annotation x)
        (syntax-case x ()
          [(first . rest) (cons (without-context #'first) (without-context #'rest))]
          [_ (syntax->datum x)])))

  (meta define (check-plugin name renamed form)
    (let ([holder (library-of-name name)] [setting (changed-safe-setting)])
      (when holder
        (syntax-violation 'plugin (format "the name is taken by ~a" holder) form))
      (when setting
        (syntax-violation 'plugin (format "~a is set, and a plugin compiled so could corrupt memory or not be stopped" setting) form))
      ;; Chez drops a library as it starts on its new text, so a mistake would
      ;; leave the code that runs with no plugin of the name. The new text is
      ;; expanded first as a library of another name.
      (when (made-plugin? name)
        (expand renamed (interaction-environment)))))

  (define (plugin-made! name)
    (let ([ran? #f])
      (dynamic-wind
        void
        (lambda () (note-made-plugin! name) (set! ran? #t))
        (lambda () (unless ran? (disown-values! name)))))
    ;; What a macro calls a plugin by a name of its own no importer sees
    ;; either; only the exports tell.
    (unless (memq (prefixed-symbol name '%scope) (library-exports name))
      (assertion-violation 'plugin "a macro wrote this plugin's name itself, so nothing can import it; let the macro take the name" name)))

  (define-syntax plugin
    (lambda (x)
      (syntax-case x ()
        [(plugin given form1 form2 ...)
         (heading-name (syntax->datum #'(plugin given)))
         (with-syntax ([author (syntax-case #'given () [(part ... last) #'last] [_ #'given])])
           (with-syntax ([name (datum->syntax #'author (heading-name (syntax->datum #'(plugin given))))]
                         [(form ...) (datum->syntax #'author (without-context #'(form1 form2 ...)))]
                         [(spec ...) (datum->syntax #'author `(,@plugin-imports (only (kernel modules) kernel-module-body)))])
             (with-syntax ([(part ...)
                            #'((export)
                               (import spec ...)
                               (module contents () (kernel-module-body author name form ...))
                               (export (import contents)))])
               (check-plugin (syntax->datum #'name) (without-context #'(library (plugin checked) part ...)) x)
               #'(begin (library name part ...) (plugin-made! 'name)))))]
        [_ (syntax-violation 'plugin
             "expected (plugin name form ...), or (plugin name) as the first form of a file that is a plugin" x)])))

  ;;; Evaluating a plugin form

  (define (stripped form) (if (annotation? form) (annotation-stripped form) form))

  ;; An error in what a macro made of the author's form has no place; the
  ;; first part of it that he wrote has one.
  (define (syntax-place x)
    (or (syntax->annotation x)
        (syntax-case x ()
          [(first . rest) (or (syntax-place #'first) (syntax-place #'rest))]
          [_ #f])))

  (define (call-placing-errors thunk)
    (with-exception-handler
      (lambda (c)
        (raise-continuable
          (cond
            [(and (syntax-violation? c) (not (source-condition? c))
                  (not (syntax->annotation (syntax-violation-form c)))
                  (syntax-place (syntax-violation-form c)))
             => (lambda (place) (condition (make-source-condition place) c))]
            [else c])))
      thunk))

  ;; When the body of a plugin that ran before raises, its names are bound to
  ;; the instance the form replaced, which Chez refuses new code without
  ;; saying what to do. Its procedures are of no instance, so they go on.
  (define (disown-values! name)
    (let ([procedures (module-definitions name)])
      (for-each
        (lambda (symbol)
          (cond
            [(assq symbol procedures) => (lambda (d) (define-top-level-value symbol (cdr d)))]
            [(top-level-bound? symbol)
             (define-top-level-syntax symbol
               (lambda (x)
                 (syntax-violation #f (format "the plugin ~s failed as it ran again; mend its form and evaluate it, to use" name) x)))]))
        (library-exports name))))

  (define (eval-plugin-form form)
    (call-placing-errors
      (lambda () (call-with-module-settings (lambda () (eval form (interaction-environment)))))))

  ;; Compiled as it would be when evaluated, and entered for the modules that
  ;; import it, but not run.
  (define (compile-plugin-form form)
    (let-values ([(port contents) (open-bytevector-output-port)])
      (call-placing-errors
        (lambda ()
          (call-with-library-lock
            (lambda ()
              (call-with-module-settings (lambda () (compile-to-port (list form) port))))))))
    (note-made-plugin! (plugin-form-name (stripped form)))))
