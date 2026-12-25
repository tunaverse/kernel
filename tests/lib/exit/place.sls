#!kernel
(plugin (exit place))
(import (exit log) (exit keeper))
(on-exit (lambda () (exit/log:note! (if (current-task) "exiting in a task" "exiting outside any task"))))
