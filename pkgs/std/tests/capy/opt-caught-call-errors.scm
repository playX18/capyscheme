(import (rnrs) (srfi 64))
(test-begin "opt caught call errors")

(define (plain x) x)
(define table (vector #f 5 '(1 2) "s" 'sym plain))
(define (pick i) (vector-ref table i))

(define (caught-calls n i)
  (let loop ([k 0] [errs 0])
    (if (= k n)
        errs
        (loop (+ k 1)
              (guard (e [(assertion-violation? e) (+ errs 1)])
                ((pick i) 'x 5)
                errs)))))

(define (caught-tail-calls n i)
  (let loop ([k 0] [errs 0])
    (if (= k n)
        errs
        (loop (+ k 1)
              (guard (e [(assertion-violation? e) (+ errs 1)])
                (let ([f (pick i)]) (f 1)))))))

(define (caught-arity n)
  (let loop ([k 0] [errs 0])
    (if (= k n)
        errs
        (loop (+ k 1)
              (guard (e [(assertion-violation? e) (+ errs 1)])
                (plain 1 2)
                errs)))))

(define (caught-raise n)
  (let loop ([k 0] [errs 0])
    (if (= k n)
        errs
        (loop (+ k 1)
              (guard (e [(symbol? e) (+ errs 1)])
                (raise 'boom)
                errs)))))

(test-equal "false called in a hot loop" 200000 (caught-calls 200000 0))
(test-equal "number called in a hot loop" 200000 (caught-calls 200000 1))
(test-equal "pair called in a hot loop" 200000 (caught-calls 200000 2))
(test-equal "string called in a hot loop" 200000 (caught-calls 200000 3))
(test-equal "symbol called in a hot loop" 200000 (caught-calls 200000 4))
(test-equal "false tail called in a hot loop" 200000 (caught-tail-calls 200000 0))
(test-equal "wrong arity in a hot loop" 200000 (caught-arity 200000))
(test-equal "raise of a non-condition in a hot loop" 200000 (caught-raise 200000))
(test-equal "a procedure after the failures" 5 ((pick 5) 5))

(test-end "opt caught call errors")
