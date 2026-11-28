;;; Cases from the SRFI 206 text, in SRFI 64 form.
(import (rnrs)
        (rnrs eval)
        (srfi 64)
        (srfi 139)
        (srfi 206)
        (srfi 213)
        (only (srfi 206 all) alpha beta)
        (rename (only (srfi 206 all) gamma delta) (delta delta2)))

(test-begin "srfi 206")

(define-auxiliary-syntax foo)
(define-auxiliary-syntax bar baz)
(define-auxiliary-syntax foo2 foo)
(define-auxiliary-syntax baz2 baz)

(define-syntax is-foo?
  (syntax-rules (foo)
    ((_ foo) #t)
    ((_ _) #f)))

(define-syntax is-bar?
  (syntax-rules (bar)
    ((_ bar) #t)
    ((_ _) #f)))

(define-syntax is-baz?
  (syntax-rules (baz2)
    ((_ baz2) #t)
    ((_ _) #f)))

(test-group "literal matching"
  (test-equal #t (is-foo? foo))
  (test-equal #f (is-foo? 42))
  (test-equal #f (is-foo? bar))
  (test-equal #t (is-bar? bar))
  (test-equal #f (is-bar? foo)))

(test-group "same name, different keyword"
  ;; foo2 is bound to the name foo, as foo is
  (test-equal #t (is-foo? foo2))
  (test-equal #f (is-bar? foo2))
  ;; bar and baz2 are bound to the name baz
  (test-equal #t (is-baz? bar))
  (test-equal #t (is-bar? baz2))
  (test-equal #f (is-baz? foo))
  (test-equal #t (free-identifier=? #'foo #'foo2))
  (test-equal #t (free-identifier=? #'bar #'baz2))
  (test-equal #f (free-identifier=? #'foo #'bar)))

(test-group "local definitions"
  (test-equal #t
    (let ()
      (define-auxiliary-syntax foo foo)
      (let ((x 1))
        (is-foo? foo))))
  (test-equal #t
    (let ()
      (define-auxiliary-syntax local foo)
      (is-foo? local)))
  (test-equal #t
    (let ()
      (define-auxiliary-syntax local foo)
      (define-syntax is-local?
        (syntax-rules (local)
          ((_ local) #t)
          ((_ _) #f)))
      (is-local? foo2))))

(test-group "shadowing"
  (test-equal #f
    (let* ()
      (define-auxiliary-syntax foo foo)
      (define-syntax is-foo?
        (syntax-rules (foo)
          ((_ foo) #t)
          ((_ _) #f)))
      (let ()
        (define-syntax foo (syntax-rules ()))
        (is-foo? foo))))
  (test-equal #f
    (let-syntax ((foo (syntax-rules () ((_) 1))))
      (is-foo? foo)))
  (test-equal #f
    (let ((foo 1))
      (is-foo? foo))))

(define-auxiliary-syntax my-else else)
(define-auxiliary-syntax my-arrow =>)
(define-auxiliary-syntax my-unquote unquote)
(define-auxiliary-syntax my-unquote-splicing unquote-splicing)
(define-auxiliary-syntax my-under _)
(define-auxiliary-syntax my-dots ...)
(define-syntax is-else?
  (syntax-rules (else)
    ((_ else) #t)
    ((_ _) #f)))
(define-syntax is-under?
  (syntax-rules ::: (_)
    ((_ _) #t)
    ((_ x) #f)))
(define-syntax is-dots?
  (syntax-rules ::: (...)
    ((_ ...) #t)
    ((_ x) #f)))

(test-group "predefined keywords"
  (test-equal #t (is-else? else))
  (test-equal #t (is-else? my-else))
  (test-equal #f (is-else? foo))
  (test-equal #f (is-else? my-arrow))
  (test-equal 2 (cond (#f 1) (my-else 2)))
  (test-equal 'b (case 2 ((1) 'a) (my-else 'b)))
  (test-equal 'x (cond ((assv 2 '((2 . x))) my-arrow cdr) (else 'none)))
  (test-equal '(1 2) `(1 ,(+ 1 1)))
  (test-equal '(1 2) `(1 (my-unquote (+ 1 1))))
  (test-equal '(1 2 3) `(1 (my-unquote-splicing (list 2 3))))
  (test-equal #t (is-under? _))
  (test-equal #t (is-under? my-under))
  (test-equal #f (is-under? foo))
  (test-equal #t (is-dots? ...))
  (test-equal #t (is-dots? my-dots))
  (test-equal #f (is-dots? foo)))

(test-group "predefined keywords are keywords"
  (test-equal #t (free-identifier=? #'else #'else))
  (test-equal #f (free-identifier=? #'else #'=>))
  (test-equal #f (free-identifier=? #'else #'foo))
  (test-equal #f
    (let ((else #f))
      (is-else? else))))

(define-syntax is-alpha?
  (syntax-rules (alpha)
    ((_ alpha) #t)
    ((_ _) #f)))
(define-syntax is-delta?
  (syntax-rules (delta2)
    ((_ delta2) #t)
    ((_ _) #f)))
(define-auxiliary-syntax alpha-again alpha)
(define-auxiliary-syntax delta-again delta)

(test-group "(srfi 206 all)"
  (test-equal #t (is-alpha? alpha))
  (test-equal #f (is-alpha? beta))
  (test-equal #t (is-alpha? alpha-again))
  (test-equal #f (is-alpha? gamma))
  ;; the renamed keyword keeps the name delta, so it matches what is bound to that name
  (test-equal #t (is-delta? delta2))
  (test-equal #t (is-delta? delta-again))
  (test-equal #f (is-delta? gamma))
  (test-equal #t (free-identifier=? #'alpha #'alpha-again))
  (test-equal #t (free-identifier=? #'delta2 #'delta-again)))

(define-syntax aux-name
  (lambda (stx)
    (syntax-case stx ()
      ((_ id)
        (capture-lookup
          (lambda (lookup)
            (with-syntax ((name (datum->syntax #'id (lookup #'id #'auxiliary-syntax-name))))
              #''name)))))))

(test-group "auxiliary-syntax-name property"
  (test-equal 'foo (aux-name foo))
  (test-equal 'baz (aux-name bar))
  (test-equal 'foo (aux-name foo2))
  (test-equal 'else (aux-name else))
  (test-equal '=> (aux-name =>))
  (test-equal 'unquote-splicing (aux-name unquote-splicing))
  (test-equal '_ (aux-name _))
  (test-equal '... (aux-name ...))
  (test-equal 'alpha (aux-name alpha))
  (test-equal 'delta (aux-name delta2))
  (test-equal 'auxiliary-syntax-name (aux-name auxiliary-syntax-name))
  (test-equal 'local (let () (define-auxiliary-syntax x local) (aux-name x)))
  (test-equal #f (aux-name car))
  (test-equal #f (let-syntax ((foo (syntax-rules ()))) (aux-name foo))))

(define-auxiliary-syntax param)
(define-syntax is-param?
  (syntax-rules (param)
    ((_ param) #t)
    ((_ _) #f)))

(test-group "syntax parameters"
  (test-equal #t (is-param? param))
  ;; the identity of the keyword does not change inside syntax-parameterize
  (test-equal #t
    (syntax-parameterize ((param (syntax-rules () ((_ x) x))))
      (is-param? param)))
  (test-equal 7
    (syntax-parameterize ((param (syntax-rules () ((_ x) x))))
      (param 7)))
  (test-equal 'param (aux-name param))
  (test-equal #t
    (let ()
      (define-auxiliary-syntax lparam)
      (define-syntax is-lparam?
        (syntax-rules (lparam)
          ((_ lparam) #t)
          ((_ _) #f)))
      (syntax-parameterize ((lparam (syntax-rules () ((_) 1))))
        (is-lparam? lparam)))))

(test-group "use as an expression"
  (test-equal #t
    (guard (e (#t (syntax-violation? e)))
      (eval 'auxiliary-syntax-name (environment '(rnrs) '(srfi 206)))
      #f))
  (test-equal #t
    (guard (e (#t (syntax-violation? e)))
      (eval '(auxiliary-syntax-name 1) (environment '(rnrs) '(srfi 206)))
      #f))
  (test-equal #t
    (guard (e (#t (syntax-violation? e)))
      (eval 'else (environment '(rnrs)))
      #f)))

(test-end "srfi 206")
