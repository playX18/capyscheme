;;; SRFI 43: Vector library.
;;;
;;; SRFI 133 is the later, more complete revision of this vector library, and every procedure
;;; SRFI 43 defines has the same name, argument order and result there. So this library
;;; re-exports the (srfi 133) bindings, which are the JIT-friendly ones, and adds nothing.
;;;
;;; Deviations from the specification: none known.
(library (srfi 43)
  (export
    make-vector vector
    vector-unfold vector-unfold-right
    vector-copy vector-reverse-copy
    vector-append vector-concatenate
    vector? vector-empty? vector=
    vector-ref vector-length
    vector-fold vector-fold-right
    vector-map vector-map!
    vector-for-each vector-count
    vector-index vector-skip
    vector-index-right vector-skip-right
    vector-binary-search
    vector-any vector-every
    vector-set!
    vector-swap!
    vector-fill!
    vector-reverse!
    vector-copy! vector-reverse-copy!
    vector->list reverse-vector->list
    list->vector reverse-list->vector)
  (import (srfi 133)))
