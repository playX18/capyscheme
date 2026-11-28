;;; SRFI 176: Version flag.
;;;
;;; Only the Scheme-level part of the specification is provided: `version-alist` returns the
;;; version properties as an association list, each element a list whose car is the property
;;; name. The -V command-line flag belongs to the implementation's executable, not to a library.
;;;
;;; Deviations from the specification:
;;; - The -V flag, the -:version runtime option and the LOSE output format are not provided.
;;; - Only the properties command, scheme.id, languages and release are reported.
(library (srfi 176)
  (export version-alist)
  (import (rnrs) (only (capy) implementation-version))

  (define (version-alist)
    (list (list 'command "capy")
          (list 'scheme.id 'capy)
          (list 'languages 'scheme 'r6rs 'r7rs)
          (list 'release (implementation-version)))))
