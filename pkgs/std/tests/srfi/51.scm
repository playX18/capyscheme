;;; Ported from the old smoke test for SRFI 51 (rest-values and the checking conditionals).
(import (rnrs) (srfi 64) (srfi 51))

(test-begin "srfi 51")

(define (rv . args) (call-with-values (lambda () (apply rest-values args)) list))

(define str "string")
(define num 2)

(test-group "rest-values"
  (test-equal "plain" '(x 1) (rv '(x 1)))
  (test-equal "caller+rest" '(x 1) (rv 'caller '(x 1)))
  (test-equal "empty" '() (rv '()))
  (test-equal "mode1-exact" '(x 1) (rv '(x 1) 2))
  (test-equal "mode1-check" '(x 1) (rv '(x 1) 2 '(x y z) (cons 100 number?)))
  (test-equal "mode1-fill" '(x 100) (rv '(x) 2 '(x y z) (cons 100 number?)))
  (test-equal "mode1-plus" '(x 1 "str")
    (rv '(x 1) '+ '(x y z) (cons 100 number?) (cons "str" string?)))
  (test-error "mode1-too-many" (rv 'c '(x 1) 1 '(x y z)))
  (test-error "mode1-unmatched" (rv '(x 1) 2 '(y z) (cons 100 number?)))
  (test-error "mode1-bad-pred" (rv 'c '(x 1) 2 '(x y) (cons "s" string?)))
  (test-equal "mode2-dash" '(x 1 "str") (rv '(x 1) '- 'y 100 "str"))
  (test-equal "mode2-neg" '(x 1) (rv 'caller '(x 1) -3))
  (test-error "mode2-too-many-defaults" (rv '(x 1) -2 'y 3 1))
  (test-equal "mode3-true" '(x 1 "str")
    (rv '(x 1) #t '(x y z) (cons 100 number?) (cons "str" string?)))
  (test-equal "mode3-reorder" '(1 "str" x)
    (rv '(x 1) #t (cons 100 number?) (cons "str" string?) '(x y z)))
  (test-equal "mode3-false" '(1 "str" y x)
    (rv '(x 1) #f (cons 100 number?) (cons "str" string?) '(y z)))
  (test-error "mode3-true-leftover"
    (rv '(x 1) #t (cons 100 number?) (cons "str" string?) '(y z)))
  (test-error "mode3-bad-limit" (rv '(x) "bogus")))

(test-group "checking conditionals"
  (test-equal "arg-and-ok" #t (arg-and 'c num (number? num) (< num 5)))
  (test-error "arg-and-fail" (arg-and "c" num (number? num) (< num 2)))
  (test-equal "arg-and-nocaller" #t (arg-and str (string? str) (< (string-length str) 7)))
  (test-equal "err-and-ok" #t (err-and 'c (number? num) (< num 5)))
  (test-error "err-and-fail" (err-and 'c (number? num) (< num 2)))
  (test-equal "arg-or-ok" #t (arg-or 'c num #f (< num 5)))
  (test-error "arg-or-fail" (arg-or 'c num #f #f))
  (test-equal "err-or-ok" 3 (err-or 'c #f 3))
  (test-error "err-or-fail" (err-or 'c #f #f))
  (test-equal "arg-ands-ok" #t
    (arg-ands (str (string? str) (< (string-length str) 7))
              (num (number? num) (< num 5))))
  (test-error "arg-ands-fail"
    (arg-ands common 'caller
              (str (string? str) (< (string-length str) 7))
              (num (number? num) (< num 2))))
  (test-equal "err-ands-ok" #t
    (err-ands ('c (number? num) (< num 5)) ('d (string? str))))
  (test-error "err-ands-fail"
    (err-ands ('caller (string? str)) ("num failed" (number? num) (< num 2))))
  (test-equal "arg-ors-ok" #t
    (arg-ors (str (string? str) #f) (num #f (number? num))))
  (test-error "arg-ors-fail"
    (arg-ors (str (string? str) #f) (num #f (< num 2))))
  (test-equal "err-ors-ok" 7 (err-ors ('c #f 7)))
  (test-error "err-ors-fail" (err-ors ('c #f #f))))

(test-end "srfi 51")
