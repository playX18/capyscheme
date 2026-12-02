;;; SRFI 212: Aliases. `(alias id1 id2)` defines id1 as an `identifier-syntax` for id2, so both
;;; names reach one location. The alias is an expand-time binding: later rebinding of id2 does
;;; not change it. Aliasing auxiliary syntax and SRFI 213 properties is not tested.
(library (srfi 212)
  (export alias)
  (import (rnrs))

  (define-syntax alias
    (syntax-rules ()
      ((_ id1 id2)
       (define-syntax id1
         (identifier-syntax
           (tmp id2)
           ((set! tmp v) (set! id2 v))))))))
