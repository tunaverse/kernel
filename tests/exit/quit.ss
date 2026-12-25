#!kernel
(import (kernel) (exit log) (exit keeper) (exit user))

(on-exit (lambda () (exit/log:note! "configuration exiting")))

(on-exit (lambda () (let loop ([i 0]) (when (< i 1000000) (loop (+ i 1)))) (exit/log:note! "busy exit action ended")))

;; A user's quit cancels the main thread's task only while it runs.
(dynamic-wind
  void
  (lambda () (exit))
  (lambda ()
    (let ([me (current-task)])
      (join-task (fork-task (lambda (restore) (when (eq? (task-state me) 'running) (cancel-task me))))))))
