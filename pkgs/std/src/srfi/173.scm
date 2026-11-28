;;; SRFI 173: Hooks.
;;;
;;; A hook is a record holding an arity and a list of procedures. The list is kept in
;;; the order the procedures were added; hook-run calls each one with the same arguments.
;;;
;;; Deviations from the specification: none known.
(library (srfi 173)
  (export make-hook hook? list->hook list->hook!
          hook-add! hook-delete! hook-reset! hook->list hook-run)
  (import (rnrs) (only (core primitives) list-copy))

  (define-record-type (hook-record make-hook-record hook-record?)
    (fields (immutable arity hook-arity)
            (mutable procs hook-procs set-hook-procs!)))

  (define (check-hook who h)
    (unless (hook-record? h)
      (assertion-violation who "not a hook" h)))

  (define (make-hook arity)
    (unless (and (integer? arity) (exact? arity) (>= arity 0))
      (assertion-violation 'make-hook "arity must be a nonnegative exact integer" arity))
    (make-hook-record arity '()))

  (define (hook? obj) (hook-record? obj))

  (define (list->hook arity lst)
    (let ([h (make-hook arity)])
      (list->hook! h lst)
      h))

  (define (list->hook! h lst)
    (check-hook 'list->hook! h)
    (set-hook-procs! h (list-copy lst)))

  (define (hook-add! h proc)
    (check-hook 'hook-add! h)
    (unless (procedure? proc)
      (assertion-violation 'hook-add! "not a procedure" proc))
    (set-hook-procs! h (append (hook-procs h) (list proc))))

  (define (hook-delete! h proc)
    (check-hook 'hook-delete! h)
    (set-hook-procs!
     h
     (let loop ([ps (hook-procs h)])
       (cond [(null? ps) '()]
             [(eq? (car ps) proc) (cdr ps)]
             [else (cons (car ps) (loop (cdr ps)))]))))

  (define (hook-reset! h)
    (check-hook 'hook-reset! h)
    (set-hook-procs! h '()))

  (define (hook->list h)
    (check-hook 'hook->list h)
    (list-copy (hook-procs h)))

  (define (hook-run h . args)
    (check-hook 'hook-run h)
    (unless (= (length args) (hook-arity h))
      (assertion-violation 'hook-run "wrong number of arguments" args))
    (for-each (lambda (proc) (apply proc args)) (hook-procs h))))
