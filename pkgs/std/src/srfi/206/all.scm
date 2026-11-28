;;; The magic library of SRFI 206. It exports nothing: `(only (srfi 206 all) id ...)` is an import
;;; set that binds each ID as `(define-auxiliary-syntax id id)`. The expander handles it
;;; (`resolve-r6rs-interface*` in boot/psyntax.scm); this library is there so that the import
;;; names a library that exists.
(library (srfi 206 all)
  (export)
  (import (rnrs)))
