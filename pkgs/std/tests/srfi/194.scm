(import (rnrs) (except (scheme base) apply assoc bytevector-copy bytevector-copy! define define-record-type error expt for-each lambda let-syntax letrec-syntax map member string->list string->utf8 string-copy utf8->string vector->list vector-map) (srfi 64) (srfi 194) (srfi 158))

(test-begin "srfi 194")

(define (sample gen n)
  (let loop ((i 0) (acc '()))
    (if (= i n) (reverse acc) (loop (+ i 1) (cons (gen) acc)))))

(define (all? pred xs)
  (or (null? xs) (and (pred (car xs)) (all? pred (cdr xs)))))

(define (with-seed s ss thunk)
  (let ((g (make-random-source-generator s)))
    (let loop ((i 0) (src #f))
      (if (> i ss)
          (with-random-source src thunk)
          (loop (+ i 1) (g))))))

(test-group "clamp-real-number"
  (test-equal 0.0 (clamp-real-number 0.0 1.0 -5.0))
  (test-equal 1.0 (clamp-real-number 0.0 1.0 5.0))
  (test-equal 0.5 (clamp-real-number 0.0 1.0 0.5)))

(test-group "reproducibility"
  (test-equal
    (with-seed 7 0 (lambda () (sample (make-random-integer-generator 0 1000) 5)))
    (with-seed 7 0 (lambda () (sample (make-random-integer-generator 0 1000) 5))))
  (test-assert
    (pair? (with-seed 7 1 (lambda () (sample (make-random-integer-generator 0 1000) 3))))))

(test-group "integer generators"
  (test-assert
    (let ((xs (with-seed 1 0 (lambda () (sample (make-random-integer-generator 0 100) 200)))))
      (and (= (length xs) 200) (all? (lambda (x) (and (exact-integer? x) (<= 0 x) (< x 100))) xs))))
  (test-assert
    (all? (lambda (x) (memv x '(0 1)))
          (with-seed 2 0 (lambda () (sample (make-random-u1-generator) 50)))))
  (test-assert
    (all? (lambda (x) (<= -128 x 127))
          (with-seed 2 0 (lambda () (sample (make-random-s8-generator) 200)))))
  (test-assert
    (all? (lambda (x) (<= 0 x (- (expt 2 64) 1)))
          (with-seed 2 0 (lambda () (sample (make-random-u64-generator) 20)))))
  (test-error (make-random-integer-generator 5 5))
  (test-error (make-random-integer-generator 0.5 3)))

(test-group "real and character generators"
  (test-assert
    (all? (lambda (x) (and (real? x) (<= 0 x 100)))
          (with-seed 3 0 (lambda () (sample (make-random-real-generator 0 100) 100)))))
  (test-assert
    (all? (lambda (c) (memv c '(#\a #\b)))
          (with-seed 3 0 (lambda () (sample (make-random-char-generator "ab") 40)))))
  (test-assert
    (all? (lambda (str) (and (<= 0 (string-length str)) (< (string-length str) 3)))
          (with-seed 3 0 (lambda () (sample (make-random-string-generator 3 "xyz") 20)))))
  (test-error (make-random-char-generator "")))

(test-group "nonuniform generators"
  (test-assert
    (all? (lambda (x) (memv x '(0 1)))
          (with-seed 4 0 (lambda () (sample (make-bernoulli-generator 0.5) 50)))))
  (test-assert
    (all? (lambda (x) (<= 0 x 10))
          (with-seed 4 0 (lambda () (sample (make-binomial-generator 10 0.3) 100)))))
  (test-assert
    (all? (lambda (x) (memv x '(0 1 2)))
          (with-seed 4 0 (lambda () (sample (make-categorical-generator #(1 1 1)) 100)))))
  (test-assert
    (all? exact-integer?
          (with-seed 4 0 (lambda () (sample (make-poisson-generator 4) 50)))))
  (test-assert
    (all? (lambda (v) (= (vector-length v) 3))
          (with-seed 4 0 (lambda () (sample (make-sphere-generator 2) 10))))))

(test-group "generator combinators"
  (test-equal '(1 2 3)
    (generator->list (gsampling (generator 1 2 3))))
  (test-equal '()
    (generator->list (gsampling))))

(test-end "srfi 194")
