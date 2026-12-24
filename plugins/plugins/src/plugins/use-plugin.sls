(library (plugins use-plugin)
  (export use-plugin source)
  (import (chezscheme) (plugins lines))

  (define-syntax use-plugin
    (lambda (x)
      (unless (and (lines-expand?) (plugin-line? (syntax->datum x)))
        (syntax-violation 'use-plugin
          "expected a name and clauses (git url) with (dir path), (branch name), (commit hex) and (pin), (local folder) with (dir path), or (source name), (commit hex) and (pin), then (config form ...) only in a top-level line"
          x))
      (syntax-case x ()
        [(_ name clause ... (config form ...))
         (eq? (syntax->datum #'config) 'config)
         #'(begin (import (name)) form ...)]
        [(_ name clause ...) #'(import (name))])))

  (define-syntax source
    (lambda (x)
      (unless (and (lines-expand?) (source-line? (syntax->datum x)))
        (syntax-violation 'source
          "expected a name and (git url) with (branch name), (commit hex) and (pin), or (local folder)"
          x))
      #'(begin))))
