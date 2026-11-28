;;; Tests for SRFI 167 (ordered key-value store): pack and unpack round trips, the order
;;; of packed integers, the engine interface, and range queries.
(import (scheme base) (srfi 64) (srfi 167))

(define (bytes<? a b)
  (let ((na (bytevector-length a)) (nb (bytevector-length b)))
    (let loop ((i 0))
      (cond ((= i (min na nb)) (< na nb))
            ((< (bytevector-u8-ref a i) (bytevector-u8-ref b i)) #t)
            ((> (bytevector-u8-ref a i) (bytevector-u8-ref b i)) #f)
            (else (loop (+ i 1)))))))

(test-begin "srfi 167")

(test-group "pack and unpack"
  (test-equal '(1 2 3) (unpack (pack 1 2 3)))
  (test-equal '(0) (unpack (pack 0)))
  (test-equal '(#t #f) (unpack (pack #t #f)))
  (test-equal '(hello "world") (unpack (pack 'hello "world")))
  (test-equal '(#u8(1 0 2)) (unpack (pack (bytevector 1 0 2))))
  (test-equal '(-1 -255 -256 -65536) (unpack (pack -1 -255 -256 -65536)))
  (test-equal '(-300 -2 0 1 300) (unpack (pack -300 -2 0 1 300)))
  (test-equal '(1000000000000000000000000 -1000000000000000000000000)
    (unpack (pack 1000000000000000000000000 -1000000000000000000000000)))
  (test-error (pack 1.5)))

(test-group "order of packed values"
  (test-assert (bytes<? (pack 1) (pack 2)))
  (test-assert (bytes<? (pack -2) (pack -1)))
  (test-assert (bytes<? (pack -1) (pack 0)))
  (test-assert (bytes<? (pack 0) (pack 1)))
  (test-assert (bytes<? (pack 255) (pack 256)))
  (test-assert (bytes<? (pack -256) (pack -255))))

(test-group "engine interface"
  (let* ((engine (make-default-engine))
         (db (engine-open engine #f))
         (key (engine-pack engine 'k 1)))
    (test-assert (engine? engine))
    (engine-in-transaction engine db
      (lambda (txn) (engine-set! engine txn key 'v)))
    (test-equal 'v
      (engine-in-transaction engine db
        (lambda (txn) (engine-ref engine txn key))))
    (engine-in-transaction engine db
      (lambda (txn) (engine-delete! engine txn key)))
    (test-equal #f
      (engine-in-transaction engine db
        (lambda (txn) (engine-ref engine txn key))))))

(define (collect gen)
  (let loop ((acc '()))
    (let ((x (gen)))
      (if (eof-object? x)
          (reverse acc)
          (loop (cons (unpack (car x)) acc))))))

(test-group "ranges"
  (let* ((engine (make-default-engine))
         (db (engine-open engine #f)))
    (engine-in-transaction engine db
      (lambda (txn)
        (for-each (lambda (i) (engine-set! engine txn (pack i) i)) '(1 2 3 4))))
    (define (range-keys start start-in end end-in . config)
      (engine-in-transaction engine db
        (lambda (txn)
          (collect (apply engine-range engine txn (pack start) start-in (pack end) end-in config)))))
    (test-equal '((2) (3)) (range-keys 2 #t 3 #t))
    (test-equal '((2)) (range-keys 2 #t 3 #f))
    (test-equal '((2) (3) (4)) (range-keys 2 #t 4 #t))
    (test-equal '((4) (3)) (range-keys 3 #t 4 #t '((reverse? . #t))))
    (test-equal '((2)) (range-keys 1 #t 4 #t '((offset . 1) (limit . 1))))
    (test-equal '((1) (2) (3) (4))
      (engine-in-transaction engine db
        (lambda (txn)
          (collect (engine-prefix-range engine txn (bytevector) '())))))))

(test-end "srfi 167")
