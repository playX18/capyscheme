;;; SRFI 4 tests: every type round-trips, rejects out-of-range values and is disjoint from
;;; the others.
(import (rnrs) (srfi 64) (srfi 4))

(test-begin "srfi 4")

(test-group "u8 is bytevector"
  (test-assert (u8vector? #u8(1 2 3)))
  (test-assert (bytevector? (make-u8vector 3 7)))
  (test-equal '(7 7 7) (u8vector->list (make-u8vector 3 7)))
  (test-equal #u8(1 2 255) (u8vector 1 2 255))
  (test-equal 255 (u8vector-ref (list->u8vector '(0 255)) 1))
  (test-error (u8vector 256))
  (test-error (u8vector -1))
  (test-error (u8vector-ref (u8vector 1) 1)))

(define-syntax test-type
  (syntax-rules ()
    [(_ name pred make ctor len ref set ->list list-> lo hi zero)
     (test-group name
       (test-assert (pred (make 0)))
       (test-equal 4 (len (make 4)))
       (test-equal (list zero zero) (->list (make 2)))
       (test-equal (list hi hi hi) (->list (make 3 hi)))
       (test-equal (list lo zero hi) (->list (ctor lo zero hi)))
       (test-equal (list lo hi) (->list (list-> (list lo hi))))
       (test-equal hi (ref (ctor lo hi) 1))
       (let ([v (make 2)])
         (set v 1 lo)
         (test-equal lo (ref v 1))
         (test-equal zero (ref v 0)))
       (test-error (ref (make 2) 2))
       (test-error (ref (make 2) -1))
       (test-error (set (make 2) 0 'x))
       (test-assert (not (pred (vector 1 2))))
       (test-assert (not (pred #u8(1 2)))))]))

(test-type "s8" s8vector? make-s8vector s8vector s8vector-length s8vector-ref s8vector-set!
  s8vector->list list->s8vector -128 127 0)
(test-type "u16" u16vector? make-u16vector u16vector u16vector-length u16vector-ref
  u16vector-set! u16vector->list list->u16vector 0 65535 0)
(test-type "s16" s16vector? make-s16vector s16vector s16vector-length s16vector-ref
  s16vector-set! s16vector->list list->s16vector -32768 32767 0)
(test-type "u32" u32vector? make-u32vector u32vector u32vector-length u32vector-ref
  u32vector-set! u32vector->list list->u32vector 0 4294967295 0)
(test-type "s32" s32vector? make-s32vector s32vector s32vector-length s32vector-ref
  s32vector-set! s32vector->list list->s32vector -2147483648 2147483647 0)
(test-type "u64" u64vector? make-u64vector u64vector u64vector-length u64vector-ref
  u64vector-set! u64vector->list list->u64vector 0 18446744073709551615 0)
(test-type "s64" s64vector? make-s64vector s64vector s64vector-length s64vector-ref
  s64vector-set! s64vector->list list->s64vector
  -9223372036854775808 9223372036854775807 0)
(test-type "f32" f32vector? make-f32vector f32vector f32vector-length f32vector-ref
  f32vector-set! f32vector->list list->f32vector -1.5 2.25 0.0)
(test-type "f64" f64vector? make-f64vector f64vector f64vector-length f64vector-ref
  f64vector-set! f64vector->list list->f64vector -1e300 1e300 0.0)

(test-group "range"
  (test-error (s8vector 128))
  (test-error (s8vector -129))
  (test-error (u16vector 65536))
  (test-error (s16vector -32769))
  (test-error (u32vector -1))
  (test-error (s32vector 2147483648))
  (test-error (u64vector 18446744073709551616))
  (test-error (s64vector -9223372036854775809))
  (test-error (s8vector 1.0))
  (test-error (make-s16vector -1))
  (test-error (make-u16vector 2 70000)))

(test-group "floats"
  (test-equal 1.0 (f64vector-ref (f64vector 1) 0))
  (test-equal 0.5 (f32vector-ref (f32vector 1/2) 0))
  (test-equal 0.1 (f64vector-ref (f64vector 0.1) 0))
  (test-assert (not (= 0.1 (f32vector-ref (f32vector 0.1) 0)))))

(test-group "disjoint"
  (test-assert (not (s16vector? (u16vector 1))))
  (test-assert (not (f32vector? (f64vector 1.0))))
  (test-assert (not (u8vector? (s8vector 1))))
  (test-error (s16vector-ref (u16vector 1) 0))
  (test-error (f64vector-length (f32vector 1.0))))

(test-group "printing"
  (define (show x)
    (call-with-string-output-port (lambda (p) (write x p))))
  (test-equal "#s16(1 -2 3)" (show (s16vector 1 -2 3)))
  (test-equal "#f64(1.5)" (show (f64vector 1.5)))
  (test-equal "#u64()" (show (u64vector))))

(test-end "srfi 4")
