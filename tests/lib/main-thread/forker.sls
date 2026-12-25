#!kernel
(plugin (main-thread forker))
(define go (box #f))
(define posted (box #f))
(define seen (box #f))
(fork-task
  (lambda (restore)
    (let loop () (unless (unbox go) (loop)))
    (spawn-task (lambda (restore) (set-box! seen (current-owner))))
    (set-box! posted #t)))
