(library (kernel)
  (export
    spawn-task fork-task suspend current-task task? task-state join-task live-tasks task-owner task-frames
    cancel-task stop-task task-request call-with-cancellation-masked
    &cancelled make-cancelled cancelled? cancelled-reason
    current-owner call-as-owner owner<? on-exit module-definitions loaded-modules
    define-public advice-add! advice-remove! override-set! override-remove!
    changeable? definition-changes definition-documentation
    load-module! eval-in-module module-file restart
    report report-owner report-warning warning-only? tick batch-ended module-loaded exit-anyway?)
  (import (kernel conditions) (kernel tasks) (kernel modules)))
