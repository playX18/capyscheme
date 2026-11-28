;;; SRFI 212: Aliases.
;;;
;;; `(alias id1 id2)` binds id1 to the same location as id2 by defining id1 as an
;;; `identifier-syntax` whose assignments go to id2. Reads and writes through either name
;;; reach one location. The alias is an expand-time binding, so later rebinding of id2 does
;;; not change it.
;;;
;;; Deviations from the specification: none known. Aliasing auxiliary syntax and the SRFI 213
;;; properties are not tested.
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
