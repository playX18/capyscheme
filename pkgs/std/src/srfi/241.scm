;;; SRFI 241: Match: simple pattern-matching syntax to express catamorphisms on Scheme data.
;;; The implementation is in (srfi 241 match), the ellipsis-aware quasiquote in
;;; (srfi 241 match quasiquote).
(library (srfi 241)
  (export match unquote unquote-splicing ... _ -> guard)
  (import (srfi 241 match)))
