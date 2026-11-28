;;; Tests for SRFI 190 (coroutine generators).
(import (rnrs)
  (srfi 64)
  (srfi 190))

(test-begin "srfi 190")

(test-group "coroutine-generator"
  (let ((g (coroutine-generator (yield 1) (yield 2) (yield 3))))
    (test-equal 1 (g))
    (test-equal 2 (g))
    (test-equal 3 (g))
    (test-assert (eof-object? (g)))
    (test-assert (eof-object? (g))))
  (test-assert (eof-object? ((coroutine-generator 42))))
  (test-equal '(0 1 2)
    (let* ((g (coroutine-generator (let loop ((i 0)) (yield i) (loop (+ i 1)))))
           (a (g)) (b (g)) (c (g)))
      (list a b c))))

(test-group "state is kept between calls"
  (let ((g (coroutine-generator
            (let loop ((i 0) (acc '()))
              (if (= i 3)
                  'done
                  (begin (yield (cons i acc))
                         (loop (+ i 1) (cons i acc))))))))
    (test-equal '(0) (g))
    (test-equal '(1 0) (g))
    (test-equal '(2 1 0) (g))
    (test-assert (eof-object? (g)))))

(define-coroutine-generator counter
  (let loop ((i 0))
    (yield i)
    (loop (+ i 1))))

(define-coroutine-generator (n-averager n)
  (let loop ((i 0))
    (yield (* i n))
    (loop (+ i 1))))

(test-group "define-coroutine-generator"
  (test-equal '(0 1 2) (list (counter) (counter) (counter)))
  (let ((g (n-averager 10)))
    (test-equal '(0 10 20) (list (g) (g) (g))))
  (let ((g1 (n-averager 1)) (g2 (n-averager 5)))
    (test-equal '(0 1 0 5) (list (g1) (g1) (g2) (g2)))))

(test-group "generators of a sequence"
  (define-coroutine-generator (tree-walker tree)
    (let walk ((t tree))
      (cond ((null? t) #f)
            ((pair? t) (walk (car t)) (walk (cdr t)))
            (else (yield t)))))
  (let ((g (tree-walker '((a b) (c (d))))))
    (test-equal '(a b c d)
      (let loop ((acc '()))
        (let ((x (g)))
          (if (eof-object? x) (reverse acc) (loop (cons x acc))))))))

(test-end "srfi 190")
