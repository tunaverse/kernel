#!kernel
(plugin (report uses-dict))
(import (report dict))
(define (count) (length report/dict:words))
