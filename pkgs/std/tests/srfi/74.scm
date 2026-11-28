;;; Ported from the SRFI 74 smoke test.
(import (scheme base) (srfi 64) (srfi 74))

(test-begin "srfi 74")

(test-group "endianness"
  (test-assert (not (eq? (endianness big) (endianness little))))
  (test-assert (or (eq? (endianness native) (endianness big))
                   (eq? (endianness native) (endianness little)))))

(test-group "construction and bytes"
  (test-assert (blob? (make-blob 4)))
  (test-assert (not (blob? '(1 2))))
  (test-equal 4 (blob-length (make-blob 4)))
  (test-equal '(0 0 0) (blob->u8-list (make-blob 3)))
  (define b (make-blob 8))
  (blob-u8-set! b 0 255)
  (test-equal 255 (blob-u8-ref b 0))
  (test-equal -1 (blob-s8-ref b 0))
  (blob-s8-set! b 1 -2)
  (test-equal -2 (blob-s8-ref b 1))
  (test-equal 254 (blob-u8-ref b 1)))

(test-group "integers of arbitrary size"
  (define b (make-blob 8))
  (blob-uint-set! 2 (endianness big) b 2 258)
  (test-equal 258 (blob-uint-ref 2 (endianness big) b 2))
  (blob-sint-set! 2 (endianness little) b 4 -2)
  (test-equal -2 (blob-sint-ref 2 (endianness little) b 4))
  (test-equal 1 (blob-u8-ref b 2))
  (test-equal 2 (blob-u8-ref b 3)))

(test-group "fixed-width integers"
  (define b (make-blob 8))
  (blob-u16-set! (endianness big) b 6 43981)
  (test-equal 43981 (blob-u16-ref (endianness big) b 6))
  (test-equal -21555 (blob-s16-ref (endianness big) b 6))
  (blob-u32-set! (endianness little) b 0 16909060)
  (test-equal 16909060 (blob-u32-ref (endianness little) b 0))
  (blob-u64-set! (endianness big) b 0 42)
  (test-equal 42 (blob-u64-ref (endianness big) b 0))
  (test-equal 42 (blob-s64-ref (endianness big) b 0))
  (test-equal 1 (blob-u8-ref (let ((x (make-blob 2))) (blob-u16-set! (endianness big) x 0 1) x) 1)))

(test-group "native-endian integers"
  (define nb (make-blob 8))
  (blob-u16-native-set! nb 0 43981)
  (test-equal 43981 (blob-u16-native-ref nb 0))
  (test-equal -21555 (blob-s16-native-ref nb 0))
  (blob-u32-native-set! nb 0 16909060)
  (test-equal 16909060 (blob-u32-native-ref nb 0))
  (test-equal 16909060 (blob-s32-native-ref nb 0))
  (blob-u64-native-set! nb 0 1234567890123456789)
  (test-equal 1234567890123456789 (blob-u64-native-ref nb 0))
  (test-equal 1234567890123456789 (blob-s64-native-ref nb 0))
  (blob-u64-native-set! nb 0 11)
  (test-equal 11 (blob-u64-native-ref nb 0)))

(test-group "copying and comparison"
  (define b (make-blob 8))
  (blob-u8-set! b 0 255)
  (test-assert (blob=? (make-blob 2) (make-blob 2)))
  (test-assert (not (blob=? b (make-blob 8))))
  (define c (blob-copy b))
  (test-assert (blob=? b c))
  (blob-u8-set! c 0 99)
  (test-equal 255 (blob-u8-ref b 0))
  (test-equal 99 (blob-u8-ref c 0))
  (blob-copy! c 1 b 1 3)
  (test-equal (blob->u8-list c) (blob->u8-list (blob-copy c))))

(test-group "lists"
  (test-equal '(11 0) (blob->u8-list (u8-list->blob '(11 0))))
  (test-equal '(-1 127 -128) (blob->s8-list (s8-list->blob '(-1 127 -128))))
  (test-equal '(1 258)
              (blob->uint-list 2 (endianness big) (uint-list->blob 2 (endianness big) '(1 258))))
  (test-equal '(-1 -258)
              (blob->sint-list 2 (endianness big) (sint-list->blob 2 (endianness big) '(-1 -258)))))

(test-end "srfi 74")
