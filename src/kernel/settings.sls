(library (kernel settings)
  (export call-with-module-settings changed-safe-setting)
  (import (chezscheme))

  ;; The compile settings are thread parameters that code on the main thread
  ;; may set; a module compiled unsafe could read past a vector's end, and
  ;; one compiled without traps could not be stopped.
  (define safe-settings
    (list (list 'optimize-level optimize-level 2)
          (list 'enable-unsafe-application enable-unsafe-application #f)
          (list 'enable-unsafe-variable-reference enable-unsafe-variable-reference #f)
          (list 'generate-interrupt-trap generate-interrupt-trap #t)))

  ;; Modules keep each procedure's source for backtraces but not the rest of
  ;; inspector information, which makes every module object slower to load.
  (define (call-with-module-settings thunk)
    (parameterize ([generate-inspector-information #f]
                   [generate-procedure-source-information #t])
      (let loop ([settings safe-settings])
        (if (null? settings)
            (thunk)
            (parameterize ([(cadar settings) (caddar settings)])
              (loop (cdr settings)))))))

  (define (changed-safe-setting)
    (cond
      [(find (lambda (setting) (not (eqv? ((cadr setting)) (caddr setting)))) safe-settings) => car]
      [else #f])))
