(library (erasure)
  (export add maybe-first origin-x run count-to)
  (import (rnrs) (capy types))

  (typing strict)

  (define-type (maybe 'a) (or 'a #f))
  (define-type index fixnum)
  (define-type tree (or null (pair fixnum (listof tree))))

  (: add fixnum fixnum -> fixnum)
  (define (add a b) (fx+ a b))

  (: maybe-first (listof fixnum) -> (maybe fixnum))
  (define (maybe-first l) (if (null? l) #f (car l)))

  (: origin-x index)
  (define origin-x (ann 0 fixnum))

  (: run fixnum -> fixnum)
  (define (run n)
    (: acc fixnum)
    (define acc (cast n fixnum))
    (define-type counter fixnum)
    (: seen counter)
    (define seen 0)
    (let loop ([i 0] [acc acc])
      (if (< i n) (loop (+ i 1) (add acc i)) acc)))

  (: count-to fixnum #:opt fixnum -> (values fixnum fixnum))
  (define (count-to n . rest)
    (values n (if (null? rest) 0 (car rest)))))
