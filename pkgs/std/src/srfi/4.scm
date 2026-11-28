;;; SRFI 4: Homogeneous numeric vector datatypes.
;;;
;;; Each vector is a bytevector holding the elements in native byte order, so the element
;;; accessors are a bounds check and one `bytevector-*-native-ref`. `u8vector` is the R6RS/R7RS
;;; bytevector itself, as in most R7RS implementations, so `#u8(...)` literals, `bytevector?`
;;; and every bytevector procedure work on it. The other nine types are sealed records around a
;;; bytevector, disjoint from each other and from bytevectors; `hvector-bytevector` (exported
;;; by `(srfi 4 internal)`) gives the storage to code that wants to pass it to C or to SRFI 160.
;;;
;;; Deviations from the specification:
;;; - The reader does not accept the `#s8(...)`, `#f64(...)` etc. literals. The printer writes
;;;   that syntax, so values print as the SRFI shows them but cannot be read back.
;;; - `equal?` compares the non-u8 vectors by identity, as for any record.
;;; - Storing an exact rational or integer in an f32/f64 vector converts it with `inexact`.
(library (srfi 4)
  (export
    u8vector? make-u8vector u8vector u8vector-length u8vector-ref u8vector-set!
    u8vector->list list->u8vector
    s8vector? make-s8vector s8vector s8vector-length s8vector-ref s8vector-set!
    s8vector->list list->s8vector
    u16vector? make-u16vector u16vector u16vector-length u16vector-ref u16vector-set!
    u16vector->list list->u16vector
    s16vector? make-s16vector s16vector s16vector-length s16vector-ref s16vector-set!
    s16vector->list list->s16vector
    u32vector? make-u32vector u32vector u32vector-length u32vector-ref u32vector-set!
    u32vector->list list->u32vector
    s32vector? make-s32vector s32vector s32vector-length s32vector-ref s32vector-set!
    s32vector->list list->s32vector
    u64vector? make-u64vector u64vector u64vector-length u64vector-ref u64vector-set!
    u64vector->list list->u64vector
    s64vector? make-s64vector s64vector s64vector-length s64vector-ref s64vector-set!
    s64vector->list list->s64vector
    f32vector? make-f32vector f32vector f32vector-length f32vector-ref f32vector-set!
    f32vector->list list->f32vector
    f64vector? make-f64vector f64vector f64vector-length f64vector-ref f64vector-set!
    f64vector->list list->f64vector)
  (import (srfi 4 internal)))
