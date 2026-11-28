;;; SRFI 129: Titlecase procedures.
;;;
;;; `char-titlecase` and `string-titlecase` are Capy's R6RS procedures, which already follow the
;;; Unicode titlecase mappings (including the multi-character ones, such as "fl" to "Fl").
;;; `char-title-case?` checks the 28 Unicode titlecase letters (category Lt) against a fixed table.
;;;
;;; Deviations from the specification: none known.
(library (srfi 129)
  (export char-title-case? char-titlecase string-titlecase)
  (import (rnrs))
  (define (lt-code? n)
    (or (= n #x1C5) (= n #x1C8) (= n #x1CB) (= n #x1F2)
        (and (>= n #x1F88) (<= n #x1F8F))
        (and (>= n #x1F98) (<= n #x1F9F))
        (and (>= n #x1FA8) (<= n #x1FAF))))
  (define (char-title-case? ch)
    (lt-code? (char->integer ch))))
