;;; SRFI 241: Match: simple pattern-matching syntax to express catamorphisms on Scheme data.
;;;
;;; `(srfi 241)` re-exports `match` and its auxiliary syntax from `(srfi 241 match)`, which
;;; holds the implementation (a port of the reference implementation). The ellipsis-aware
;;; quasiquote is in `(srfi 241 match quasiquote)`.
;;;
;;; Deviations from the specification: none known.
(library (srfi 241)
  (export match unquote unquote-splicing ... _ -> guard)
  (import (srfi 241 match)))
