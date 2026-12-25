(library (kernel conditions)
  (export
    condition-text write-condition flush-output! standard-output-lost? warning-only? call-with-only-handler
    &cancelled make-cancelled cancelled? cancelled-reason)
  (import (chezscheme))

  ;; Raised into a task from outside, so a handler must be able to tell it
  ;; from an error.
  (define-condition-type &cancelled &serious make-cancelled cancelled? (reason cancelled-reason))

  ;; with-exception-handler runs its handler with the handlers outside it,
  ;; so a cancel landing while the handler reports a raise would escape to
  ;; them. The only handler of a fresh exception state takes the raises in
  ;; itself too.
  (define (call-with-only-handler handler thunk)
    (let ([state (create-exception-state handler)])
      (define (swap!)
        (let ([outer (current-exception-state)])
          (current-exception-state state)
          (set! state outer)))
      (dynamic-wind #t swap! thunk swap!)))

  (define (warning-only? c)
    (and (warning? c) (not (serious-condition? c))))

  (define (message-text c)
    (let ([message (condition-message c)]
          [irritants (if (irritants-condition? c) (condition-irritants c) '())])
      (or (and (format-condition? c)
               (guard (e [#t #f]) (apply format message irritants)))
          (case (and (list? irritants) (length irritants))
            [(0) (format "~a" message)]
            [(1) (format "~a with irritant ~s" message (car irritants))]
            [else (format "~a with irritants ~s" message irritants)]))))

  ;; A form can be a whole library body; Chez's own report cuts it short the
  ;; same way.
  (define (form-text form)
    (parameterize ([print-level 3] [print-length 6])
      (format " ~s" (syntax->datum form))))

  (define (position-text form)
    (let ([a (syntax->annotation form)])
      (and a
           (let ([src (annotation-source a)])
             (call-with-values
               (lambda () (locate-source-object-source src #t #t))
               (case-lambda
                 [(path line char) (format " at line ~a, char ~a of ~a" line char path)]
                 [() (format " at char ~a of ~a" (source-object-bfp src)
                       (source-file-descriptor-path (source-object-sfd src)))]))))))

  (define (source-text c)
    (cond
      [(source-condition? c)
       (let ([form (source-condition-form c)])
         (string-append (form-text form) (or (position-text form) "")))]
      [(syntax-violation? c)
       (let ([form (syntax-violation-form c)] [subform (syntax-violation-subform c)])
         (string-append
           (if subform
               (string-append (form-text subform) " in" (form-text form))
               (form-text form))
           (or (and subform (position-text subform)) (position-text form) "")))]
      [else ""]))

  ;; Chez's display-condition lists a condition without a message over
  ;; several lines; a report is one line, so the types stand in for it.
  (define (types-text c)
    (format "~{~a~^ ~}"
      (append
        (map (lambda (simple) (record-type-name (record-rtd simple)))
             (remp (lambda (simple)
                     (or (who-condition? simple) (irritants-condition? simple) (source-condition? simple)))
                   (simple-conditions c)))
        (if (irritants-condition? c)
            (list (format "with irritants ~s" (condition-irritants c)))
            '()))))

  (define (raw-condition-text c)
    (cond
      [(not (condition? c)) (format "non-condition value ~s" c)]
      [else
       (string-append
         (if (who-condition? c) (format "~a: " (condition-who c)) "")
         (if (message-condition? c) (message-text c) (types-text c))
         (source-text c))]))

  ;; A condition's irritants or a record's writer can raise, and the caller
  ;; is often the code that reports a raise.
  ;; Printed with labels, so a cyclic irritant does not make the whole
  ;; report unprintable.
  (define (condition-text c)
    (guard (e [#t "condition that cannot be printed"])
      (parameterize ([print-graph #t])
        (raw-condition-text c))))

  ;; A port whose reader has gone, or whose disk is full, keeps the text it
  ;; could not write, so every later flush would fail on it again, that of
  ;; the failure's own report and of the exit included.
  (define (call-dropping-unwritten port write)
    (guard (c [(i/o-error? c) (clear-output-port port) c])
      (write)
      #f))

  (define output-lost? #f)

  (define (standard-output-lost?) output-lost?)

  ;; reported is what is about to be reported, or #f. Standard output's
  ;; failure is told once, since after a failed write each later fresh-line
  ;; can write again.
  (define (flush-output! reported)
    (let* ([out (current-output-port)] [standard? (eq? out (console-output-port))]
           [failure (call-dropping-unwritten out (lambda () (fresh-line out) (flush-output-port out)))])
      (when failure
        (unless (or (and standard? output-lost?) (same-port-failure? failure reported))
          (write-error-line failure #f))
        (when standard? (set! output-lost? #t)))))

  (define (same-port-failure? failure c)
    (and (i/o-port-error? failure) (i/o-port-error? c)
         (eq? (i/o-error-port failure) (i/o-error-port c))))

  (define (write-error-line c module)
    (let ([err (console-error-port)])
      (call-dropping-unwritten err
        (lambda ()
          (if module
              (fprintf err "! ~s ~a\n" module (condition-text c))
              (fprintf err "! ~a\n" (condition-text c)))
          (flush-output-port err)))))

  ;; Standard output is flushed first, so that text written before the raise
  ;; comes before the report when both streams go to one file.
  (define (write-condition c module)
    (flush-output! c)
    (write-error-line c module)))
