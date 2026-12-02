;;; SRFI 176: Version flag, Scheme-level part: `version-alist` lists the version properties.
;;; Deviations: no -V flag, -:version runtime option or LOSE output; only command, scheme.id,
;;; languages and release are reported.
(library (srfi 176)
  (export version-alist)
  (import (rnrs) (only (capy) implementation-version))

  (define (version-alist)
    (list (list 'command "capy")
          (list 'scheme.id 'capy)
          (list 'languages 'scheme 'r6rs 'r7rs)
          (list 'release (implementation-version)))))
