;;; Tests for SRFI 108. Ported from the old smoke test; each case is one test-equal.
(import (rnrs) (srfi 64) (srfi 108) (rnrs eval) (scheme repl))

(define (check name got want)
  (test-equal name want got))

(test-begin "srfi 108")

;; Smoke test for SRFI 108 (named quasi-literal constructors).
;; Run: capy -L . -s test-108.scm
(define (read-form s)
  (named-literal-read (open-string-input-port s)))

(check "plain"
       (read-form "&URI{http://example.com/}")
       '($construct$:URI "http://example.com/"))
(check "enclosed-shape"
       (read-form "&URI{http://&[host]/}")
       '($construct$:URI "http://" $<<$ host $>>$ "/"))
(check "brackets"
       (read-form "&list[1 2]{a}")
       '($construct$:list 1 2 $>>$ "a"))
(check "braceless"
       (read-form "&list[1 2]")
       '($construct$:list 1 2))
(check "nested"
       (read-form "&outer{a &inner{b} c}")
       '($construct$:outer "a " ($construct$:inner "b") " c"))
(check "entity"
       (read-form "&t{a&lt;b}")
       '($construct$:t "a" $entity$:lt "b"))

(define env (environment '(rnrs) '(srfi 108)))
;; The constructor and the host variable are bound with letrec* around each form.
(define construct-bindings
  '(($-> (lambda (s)
           (cond ((or (eq? s $<<$) (eq? s $>>$)) "")
                 ((string? s) s)
                 ((number? s) (number->string s))
                 (else "?"))))
    ($construct$:URI (lambda args
                       (let loop ((xs args) (acc ""))
                         (if (null? xs) acc
                             (loop (cdr xs) (string-append acc ($-> (car xs))))))))
    (host "example.com")))
(define (eval-in form) (eval `(letrec* ,construct-bindings ,form) env))
(check "eval-plain"
       (eval-in (read-form "&URI{http://example.com/}"))
       "http://example.com/")
(check "eval-enclosed"
       (eval-in (read-form "&URI{http://&[host]/}"))
       "http://example.com/")

(newline)

(test-end "srfi 108")
