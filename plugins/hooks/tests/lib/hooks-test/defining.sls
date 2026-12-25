#!kernel
(plugin (hooks-test defining))
(import (hooks))

(hooks:define-hook greeted "Called with a box of calls.")
