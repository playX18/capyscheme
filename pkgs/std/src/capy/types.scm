;; Type annotations. They are checked when the code is compiled with
;; types on, and the code they annotate is the same without them.

(library (capy types)
  (export : define-type ann cast typing)
  (import (capy))

  (define-syntax :
    (syntax-rules ()
      [(_ . rest) (declare-type declaration . rest)]))

  (define-syntax define-type
    (lambda (x)
      (syntax-case x ()
        [(_ (name param ...) body)
          (identifier? #'name)
          #'(begin
             (define-syntax name
               (make-type-alias-transformer 'name #'(param ...) #'body))
             (declare-type alias (name param ...) body))]
        [(_ name body)
          (identifier? #'name)
          #'(begin
             (define-syntax name
               (make-type-alias-transformer 'name #'() #'body))
             (declare-type alias name body))]
        [(_ . rest) #'(declare-type alias . rest)])))

  (define-syntax ann
    (syntax-rules ()
      [(_ . rest) (annotate-type ann . rest)]))

  (define-syntax cast
    (syntax-rules ()
      [(_ . rest) (annotate-type cast . rest)]))

  (define-syntax typing
    (syntax-rules ()
      [(_ . rest) (declare-type typing . rest)])))
