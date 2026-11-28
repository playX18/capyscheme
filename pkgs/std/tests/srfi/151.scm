;;; SRFI 151 tests: bitwise operations, from the specification's examples and the old port.
(import (rnrs) (srfi 64) (srfi 151))

(test-begin "srfi 151")

(test-group "logical operations"
  (test-equal -6 (bitwise-not 5))
  (test-equal #b1000 (bitwise-and #b1100 #b1010))
  (test-equal #b1000 (bitwise-and #b1111 #b1100 #b1010))
  (test-equal -1 (bitwise-and))
  (test-equal #b1110 (bitwise-ior #b1100 #b1010))
  (test-equal #b0110 (bitwise-xor #b1100 #b1010))
  (test-equal -7 (bitwise-eqv #b1100 #b1010))
  (test-equal -9 (bitwise-nand #b1100 #b1010))
  (test-equal -15 (bitwise-nor #b1100 #b1010))
  (test-equal #b0010 (bitwise-andc1 #b1100 #b1010))
  (test-equal #b0100 (bitwise-andc2 #b1100 #b1010))
  (test-equal -5 (bitwise-orc1 #b1100 #b1010))
  (test-equal -3 (bitwise-orc2 #b1100 #b1010)))

(test-group "shifts and counts"
  (test-equal 12 (arithmetic-shift 3 2))
  (test-equal 3 (arithmetic-shift 12 -2))
  (test-equal -3 (arithmetic-shift -12 -2))
  (test-equal 4 (bit-count #b101101))
  (test-equal 2 (bit-count -6))
  (test-equal 4 (integer-length 8))
  (test-equal 9 (bitwise-if #b1100 #b1010 #b0101))
  (test-equal #t (bit-set? 1 #b10))
  (test-equal 1 (copy-bit 0 0 #t))
  (test-equal 0 (bit-swap 1 0 0))
  (test-equal #t (any-bit-set? #b100 #b110))
  (test-equal #t (every-bit-set? #b110 #b110))
  (test-equal 3 (first-set-bit #b1000)))

(test-group "bit fields"
  (test-equal #b101 (bit-field #b11010 1 4))
  (test-equal #f (bit-field-any? #b1000 0 3))
  (test-equal #t (bit-field-every? #b1110 1 4))
  (test-equal #b1001 (bit-field-clear #b1111 1 3))
  (test-equal #b1111 (bit-field-set #b1001 1 3))
  (test-equal #b0110 (bit-field-replace #b0000 #b11 1 3))
  (test-equal #b0110 (bit-field-replace-same #b0000 #b1111 1 3))
  (test-equal #b011 (bit-field-rotate #b101 1 0 3))
  (test-equal #b101 (bit-field-reverse #b101 0 3)))

(test-group "bits and lists"
  (test-equal '(#f #t #t #f) (bits->list 6 4))
  (test-equal 5 (list->bits '(#t #f #t)))
  (test-equal 5 (bits #t #f #t))
  (test-equal '#(#f #t #t) (bits->vector 6))
  (test-equal 1 (vector->bits '#(#t #f))))

(test-group "folds and generators"
  (test-equal 2 (bitwise-fold (lambda (b r) (+ (if b 1 0) r)) 0 6))
  (test-equal '(#t #t #f)
    (let ((acc '()))
      (bitwise-for-each (lambda (b) (set! acc (cons b acc))) 6)
      acc))
  (test-equal #b010
    (bitwise-unfold (lambda (s) (= s 3)) (lambda (s) (odd? s)) (lambda (s) (+ s 1)) 0))
  (test-equal '(#f #t #t)
    (let ((g (make-bitwise-generator #b110)))
      (list (g) (g) (g)))))

(test-end "srfi 151")
