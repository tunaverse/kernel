(library (tuna lang)
  (export language)
  (import (chezscheme) (lang reader) (lang language) (only (tuna names) plugin-imports heading-name))

  (define language
    (language-with-scripts
      (make-s-exp-language default-readtable (read-mode chez)
        `(,@plugin-imports (only (tuna modules) tuna-file-body))
        'tuna-file-body)
      ;; The configuration and other scripts are run by the start plugin, so
      ;; it says what names they find.
      '((start script))
      (lambda (forms) (and (pair? forms) (heading-name (car forms)))))))
