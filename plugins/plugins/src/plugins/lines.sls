(library (plugins lines)
  (export
    install-id?
    lines-expand?
    source-line?
    plugin-line?
    line-name
    line-clause
    line-pinned?
    line-config
    make-span
    span?
    span-start
    span-end
    span-datum
    top-level-spans
    line-span
    text-with
    text-with-clause
    text-with-pin
    text-commented-out
    text-with-new-line)
  (import (chezscheme))

  (define (install-id? x)
    (and (symbol? x)
         (let ([s (symbol->string x)])
           (and (fx> (string-length s) 0)
                (not (char=? (string-ref s 0) #\.))
                (not (memv #\/ (string->list s)))))))

  ;; The program takes a top-level line as data, so a line its expander meets is
  ;; malformed or inside another form, where its clauses would be ignored.
  (define lines-expand? (make-parameter #t))

  (define (string-clause? c keys)
    (and (list? c) (fx= (length c) 2) (memq (car c) keys) (string? (cadr c))))

  (define (pin-clause? c) (equal? c '(pin)))

  (define (config-clause? c) (and (list? c) (pair? c) (eq? (car c) 'config)))

  (define (source-clause? c) (and (list? c) (fx= (length c) 2) (eq? (car c) 'source) (install-id? (cadr c))))

  (define (distinct-keys? clauses)
    (let loop ([keys (map car clauses)])
      (or (null? keys) (and (not (memq (car keys) (cdr keys))) (loop (cdr keys))))))

  (define (has? clauses key) (and (assq key clauses) #t))

  (define (source-line? x)
    (and (list? x) (fx>= (length x) 3) (eq? (car x) 'source) (install-id? (cadr x))
         (let ([clauses (cddr x)])
           (and (for-all (lambda (c) (or (string-clause? c '(git local branch commit)) (pin-clause? c))) clauses)
                (distinct-keys? clauses)
                (if (has? clauses 'local)
                    (fx= (length clauses) 1)
                    (has? clauses 'git))))))

  (define (plugin-line? x)
    (and (list? x) (fx>= (length x) 2) (eq? (car x) 'use-plugin) (install-id? (cadr x))
         (let* ([all (cddr x)]
                [clauses (if (and (pair? all) (config-clause? (car (last-pair all))))
                             (list-head all (fx- (length all) 1))
                             all)])
           (and (for-all (lambda (c)
                           (or (string-clause? c '(git local dir branch commit)) (pin-clause? c) (source-clause? c)))
                         clauses)
                (distinct-keys? clauses)
                (cond
                  [(has? clauses 'git) (not (has? clauses 'source))]
                  [(has? clauses 'local) (for-all (lambda (c) (memq (car c) '(local dir))) clauses)]
                  [else (not (or (has? clauses 'dir) (has? clauses 'branch)))])))))

  (define (line-name line) (cadr line))

  (define (line-clause line key)
    (let ([c (find (lambda (c) (and (pair? c) (eq? (car c) key))) (cddr line))])
      (and c (pair? (cdr c)) (cadr c))))

  (define (line-pinned? line) (and (member '(pin) (cddr line)) #t))

  (define (line-config line)
    (let ([c (and (pair? (cddr line)) (car (last-pair (cddr line))))])
      (and (config-clause? c) c)))

  ;;; Editing the text of a configuration

  ;; Positions are in characters, so they index the text as read.
  (define-record-type span
    (nongenerative)
    (sealed #t)
    (fields start end datum annotation))

  (define (top-level-spans forms)
    (map (lambda (form)
           (let ([source (annotation-source form)])
             (make-span (source-object-bfp source) (source-object-efp source) (annotation-stripped form) form)))
         (filter annotation? forms)))

  (define (line-span kind name spans)
    (find (lambda (s)
            (let ([d (span-datum s)])
              (and (if (eq? kind 'source) (source-line? d) (plugin-line? d)) (eq? (line-name d) name))))
          spans))

  (define (text-with text start end new)
    (string-append (substring text 0 start) new (substring text end (string-length text))))

  (define (bounds a)
    (let ([s (annotation-source a)]) (values (source-object-bfp s) (source-object-efp s))))

  (define (clause-parts span)
    (cddr (annotation-expression (span-annotation span))))

  (define (clause-key a)
    (let ([d (annotation-stripped a)]) (and (pair? d) (car d))))

  ;; Only the clause's text changes, so the rest of the line, its comments
  ;; and its config clause's code stay as written. A new clause goes after
  ;; the last clause before config.
  (define (text-with-clause text span key value)
    (let* ([parts (clause-parts span)]
           [old (find (lambda (a) (eq? (clause-key a) key)) parts)])
      (cond
        [(and old value)
         (let-values ([(start end) (bounds (cadr (annotation-expression old)))])
           (text-with text start end (format "~s" value)))]
        [old
         (let-values ([(start end) (bounds old)])
           (let back ([start start])
             (if (and (fx> start 0) (char-whitespace? (string-ref text (fx- start 1))))
                 (back (fx- start 1))
                 (text-with text start end ""))))]
        [value (insert-clause text span (format " (~a ~s)" key value))]
        [else text])))

  (define (insert-clause text span clause-text)
    (let* ([parts (clause-parts span)]
           [before (remp (lambda (a) (eq? (clause-key a) 'config)) parts)]
           [at (if (null? before)
                   (let-values ([(start end) (bounds (cadr (annotation-expression (span-annotation span))))]) end)
                   (let-values ([(start end) (bounds (car (last-pair before)))]) end))])
      (text-with text at at clause-text)))

  (define (text-with-pin text span)
    (if (line-pinned? (span-datum span)) text (insert-clause text span " (pin)")))

  ;; Commented out rather than deleted, so that a config clause's code is
  ;; kept for the user.
  (define (text-commented-out text span)
    (text-with text (span-start span) (span-start span) "#;"))

  ;; After the last line of the first of kinds that has one, else after an
  ;; import of one of the libraries.
  (define (text-with-new-line text spans line kinds libraries)
    (let* ([of-kind (lambda (kind)
                      (filter (lambda (s)
                                (let ([d (span-datum s)])
                                  (if (eq? kind 'source) (source-line? d) (plugin-line? d))))
                              spans))]
           [last-of (exists (lambda (kind) (let ([found (of-kind kind)]) (and (pair? found) (car (last-pair found)))))
                            kinds)]
           [import (exists (lambda (name)
                             (find (lambda (s)
                                     (let ([d (span-datum s)])
                                       (and (list? d) (pair? d) (eq? (car d) 'import) (member name (cdr d)))))
                                   spans))
                           libraries)]
           [at (cond [last-of (span-end last-of)] [import (span-end import)] [else #f])])
      (cond
        [at (text-with text at at (format "\n~s" line))]
        ;; Its first line says what language the rest is in.
        [(and (fx> (string-length text) 1) (string=? (substring text 0 2) "#!"))
         (let* ([first (get-line (open-input-string text))] [end (string-length first)])
           (string-append first (format "\n~s" line) (if (fx= end (string-length text)) "\n" (substring text end (string-length text)))))]
        [else (string-append (format "~s\n" line) text)]))))
