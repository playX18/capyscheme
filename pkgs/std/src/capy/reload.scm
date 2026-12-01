;;; Hot reloading, see `(core reload)` and `(core reload watch)`.

(library (capy reload)
  (export reload reload-point start-watching stop-watching reloading? reload-staging?
    define-persistent add-reload-hook! set-record-migration!)
  (import (core reload) (core reload watch)))
