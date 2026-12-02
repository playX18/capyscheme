;; Scheduler control: worker indices, pinning and thread priorities, kept out of
;; (capy concurrency) because most programs never need them. E.g. to run a GUI library on the
;; main thread: (pin (main-worker))
(library (capy scheduler)
  (export
    main-worker
    current-worker
    pinned-worker
    worker-count
    pin
    unpin
    go-pinned
    go/priority
    priority-levels
    thread-priority
    set-thread-priority!)
  (import (core thread)))
