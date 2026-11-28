;;; Adapted from the SRFI 42 smoke test (old Capy port), with the old `(srfi 6)` import
;;; dropped because string ports come from (scheme base).
(import (scheme base) (scheme write)
  (srfi 64)
  (srfi 42))

(test-begin "srfi 42")

;; (check name got want), with the SRFI 64 argument order.
(define-syntax check
  (syntax-rules ()
    ((_ name got want) (test-equal name want got))))

(define (check-raises name thunk)
  (test-equal name 'raised (guard (e (#t 'raised)) (thunk))))

;; do-ec: nesting, filters, begin, custom :do.
(check "do"
       (let ((r '()))
         (do-ec (: i 3) (set! r (cons i r)))
         (reverse r))
       '(0 1 2))
(check "do-nested"
       (let ((r '()))
         (do-ec (: n 1 4) (: i n) (set! r (cons (list n i) r)))
         (reverse r))
       '((1 0) (2 0) (2 1) (3 0) (3 1) (3 2)))
(check "do-nested-qual"
       (let ((r '()))
         (do-ec (nested (: n 1 3) (: i n)) (set! r (cons (list n i) r)))
         (reverse r))
       '((1 0) (2 0) (2 1)))
(check "do-if"
       (let ((r '()))
         (do-ec (: i 6) (if (even? i)) (set! r (cons i r)))
         (reverse r))
       '(0 2 4))
(check "do-not"
       (let ((r '()))
         (do-ec (: i 4) (not (= i 2)) (set! r (cons i r)))
         (reverse r))
       '(0 1 3))
(check "do-and-or"
       (list (let ((r '()))
               (do-ec (: i 6) (and (even? i) (> i 2)) (set! r (cons i r)))
               (reverse r))
             (let ((r '()))
               (do-ec (: i 4) (or (= i 0) (= i 3)) (set! r (cons i r)))
               (reverse r)))
       '((4) (0 3)))
(check "do-begin"
       (let ((log '()) (res '()))
         (do-ec (: i 3) (begin (set! log (cons i log))) (set! res (cons i res)))
         (list (reverse res) log))
       '((0 1 2) (2 1 0)))
(check "do-custom"
       (let ((r '()))
         (do-ec (:do (let ()) ((i 0)) (< i 3) (let ()) #t ((+ i 1)))
                (set! r (cons i r)))
         (reverse r))
       '(0 1 2))
(check "do-let"
       (let ((r '()))
         (do-ec (:let x 5) (: i x) (set! r (cons i r)))
         (reverse r))
       '(0 1 2 3 4))

;; list-ec and friends.
(check "list" (list-ec (: i 5) i) '(0 1 2 3 4))
(check "list-nested"
       (list-ec (: n 1 4) (: i n) (list n i))
       '((1 0) (2 0) (2 1) (3 0) (3 1) (3 2)))
(check "append" (append-ec (: x '((1 2) (3) (4 5))) x) '(1 2 3 4 5))
(check "string" (string-ec (: c "ab") c) "ab")
(check "string-append" (string-append-ec (: s '("a" "bc")) s) "abc")
(check "vector" (vector-ec (: i 4) (* i i)) '#(0 1 4 9))
(check "vector-of-length"
       (vector-of-length-ec 3 (: i 3) (* i i)) '#(0 1 4))
(check-raises "vector-too-short"
              (lambda () (vector-of-length-ec 2 (: i 3) i)))
(check-raises "vector-too-long"
              (lambda () (vector-of-length-ec 4 (: i 3) i)))

;; Numeric reductions.
(check "sum" (sum-ec (: i 5) i) 10)
(check "sum-empty" (sum-ec (: i 0) i) 0)
(check "product" (product-ec (: i 1 5) i) 24)
(check "min" (min-ec (: i 3) (- i)) -2)
(check "max" (max-ec (: i 3) (- i)) 0)
(check-raises "min-empty" (lambda () (min-ec (: i 0) i)))
(check-raises "max-empty" (lambda () (max-ec (: i 0) i)))
(check "first" (first-ec 'none (: i 5) i) 0)
(check "first-default" (first-ec 'none (: i 0) i) 'none)
(check "first-infinite" (first-ec #f (:integers n) (if (= n 100000)) n) 100000)
(check "last" (last-ec 'none (: i 5) i) 4)
(check "last-default" (last-ec 'none (: i 0) i) 'none)
(check "fold" (fold-ec 0 (: i 5) i +) 10)
(check "fold3" (fold3-ec #f (: i 5) i (lambda (x) (* x 10)) +) 10)
(check "any" (any?-ec (: i 5) (= i 3)) #t)
(check "any-false" (any?-ec (: i 5) (= i 9)) #f)
(check "any-bare" (any?-ec #t) #t)
(check "every" (every?-ec (: i 5) (< i 5)) #t)
(check "every-false" (every?-ec (: i 5) (< i 4)) #f)
(check "every-bare" (every?-ec #f) #f)

;; Typed generators.
(check "gen-list" (list-ec (: x '(a b c)) x) '(a b c))
(check "gen-list-multi" (list-ec (: x '(1) '(2 3)) x) '(1 2 3))
(check "gen-list-index"
       (list-ec (: x '(a b) (index i)) (list i x)) '((0 a) (1 b)))
(check "gen-string" (list-ec (: c "hey") c) '(#\h #\e #\y))
(check "gen-string-index"
       (list-ec (: c "ab" (index i)) (list i c)) '((0 #\a) (1 #\b)))
(check "gen-vector" (list-ec (: x #(1 2)) x) '(1 2))
(check "gen-vector-multi" (list-ec (: x #(1) #(2 3)) x) '(1 2 3))
(check "gen-vector-index"
       (list-ec (: x #(7 8) (index i)) (list i x)) '((0 7) (1 8)))
(check "gen-integers-pair"
       (list-ec (:parallel (:integers n) (: i 3)) (list n i))
       '((0 0) (1 1) (2 2)))
(check "gen-range" (list-ec (: i 2 8 3) i) '(2 5))
(check "gen-range-down" (list-ec (: i 3 0 -1) i) '(3 2 1))
(check "gen-real-range" (list-ec (: x 0.0 1.0 0.5) x) '(0.0 0.5))
(check "gen-char-range" (list-ec (: c #\a #\c) c) '(#\a #\b #\c))
(check "gen-port"
       (list-ec (: c (open-input-string "hi")) c) '(hi))
(check "gen-port-read"
       (list-ec (: c (open-input-string "ab") read-char) c) '(#\a #\b))
(check-raises "gen-range-noninteger"
              (lambda () (list-ec (:range i 1.5) i)))

;; Parallel, while, until, let, dispatch.
(check "parallel"
       (list-ec (:parallel (: i 3) (: j 10 13)) (list i j))
       '((0 10) (1 11) (2 12)))
(check "parallel-shortest"
       (list-ec (:parallel (: i 5) (: j 10 12)) (list i j))
       '((0 10) (1 11)))
(check "parallel-index"
       (list-ec (: x '(a b c) (index i)) (list i x)) '((0 a) (1 b) (2 c)))
(check "while" (list-ec (:while (: i 10) (< i 3)) i) '(0 1 2))
(check "until" (list-ec (:until (: i 10) (= i 3)) i) '(0 1 2 3))
(check "gen-let" (list-ec (:let x 5) (: i x) i) '(0 1 2 3 4))
(check "dispatch-list" (list-ec (: x '(1 2)) x) '(1 2))
(check "dispatch-string" (list-ec (: x "ab") x) '(#\a #\b))
(check "dispatch-vector" (list-ec (: x #(1 2)) x) '(1 2))
(check "dispatch-range" (list-ec (: n 3) n) '(0 1 2))
(check "dispatch-range2" (list-ec (: n 1 3) n) '(1 2))
(check "dispatch-step" (list-ec (: i 0 10 3) i) '(0 3 6 9))

;; Application-specific dispatcher extension (restored afterwards).
(define saved-dispatch (:-dispatch-ref))
(:-dispatch-set!
 (dispatch-union
  (lambda (args)
    (and (= (length args) 1)
         (symbol? (car args))
         (:generator-proc (:list (list (car args))))))
  saved-dispatch))
(check "dispatch-extend" (list-ec (: s 'sym) s) '(sym))
(:-dispatch-set! saved-dispatch)
(check "dispatch-restored" (list-ec (: n 2) n) '(0 1))


(test-end "srfi 42")
