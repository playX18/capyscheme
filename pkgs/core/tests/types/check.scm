;; The diagnostics of the checker: what they carry, and when there are none.
(import (rnrs) (srfi 64) (core analysis) (core diagnostics))

(test-begin "types check")

(define (diagnostics text) (analysis-diagnostics (expand-for-analysis "check.scm" text)))

(define (codes ds) (map diagnostic-code ds))

(define (line-of span) (and span (span-line span)))

(define declared
  (string-append
    "(import (rnrs) (capy types))\n"
    "(: f fixnum -> string)\n"
    "(define (f x) \"s\")\n"
    "(define y (f \"a\"))\n"))

(let ([ds (diagnostics declared)])
  (test-equal "one mismatch" '(type/mismatch) (codes ds))
  (let ([d (car ds)])
    (test-equal "the message says what was expected and what was found"
      "expected fixnum, got \"a\" in argument 1 of `f`" (diagnostic-message d))
    (test-equal "the primary span is the argument" '(4 . 13)
      (cons (line-of (diagnostic-primary d)) (span-col (diagnostic-primary d))))
    (test-equal "the declaration is the secondary label" '((2 secondary "declared here"))
      (map (lambda (l) (list (line-of (label-span l)) (label-style l) (label-text l)))
        (filter (lambda (l) (eq? (label-style l) 'secondary)) (diagnostic-labels d))))
    (test-assert "the primary label says the type found"
      (exists (lambda (l) (and (eq? (label-style l) 'primary) (string=? (label-text l) "this has type \"a\"")))
        (diagnostic-labels d)))
    (test-equal "an error" 'error (diagnostic-severity d))))

(let ([ds (diagnostics (string-append "(import (rnrs) (capy types))\n"
                         "(: g fixnum -> fixnum)\n(define (g n) (string-length n))\n"))])
  (test-equal "a call of a runtime procedure in a declared body" '(type/mismatch) (codes ds))
  (test-assert "the note gives its signature"
    (equal? '("the signature of `string-length` is (string -> fixnum)") (diagnostic-notes (car ds)))))

(let ([ds (diagnostics (string-append "(import (rnrs) (capy types))\n"
                         "(: g fixnum -> fixnum)\n(define (g n) n)\n(define (h) (g))\n(define (k) (g 1 2))\n"))])
  (test-equal "arity replaces the lint of the same call" '(type/arity type/arity) (codes ds))
  (test-equal "at the calls" '(4 5) (map (lambda (d) (line-of (diagnostic-primary d))) ds)))

(let ([ds (diagnostics (string-append "(import (rnrs))\n(define (g n) (string-length n))\n"
                         "(define (h) (g 1 2))\n"))])
  (test-equal "undeclared code has no type diagnostics, only the lint" '(call/arity) (codes ds)))

(let ([ds (diagnostics (string-append "(import (rnrs) (capy types))\n"
                         "(define-syntax twice (syntax-rules () [(_ e) (begin e e)]))\n"
                         "(: g -> string)\n(define (g) (twice 1))\n"))])
  (test-equal "the primary span of a macro's code is its use" '(4)
    (map (lambda (d) (line-of (diagnostic-primary d))) ds)))

(test-end "types check")
