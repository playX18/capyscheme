;;; SRFI 74: Octet-Addressed Binary Blocks.
;;;
;;; A blob is an R6RS bytevector. Procedures whose argument order matches the bytevector
;;; procedure are re-exported as the same procedure, so the compiler sees the builtin. Only the
;;; procedures whose SRFI argument order differs (the endianness and size come first in SRFI 74)
;;; are wrappers with fixed arity.
;;;
;;; Deviations from the specification:
;;; - `endianness` is a macro that yields the symbols big, little, or the host order. It is
;;;   the only SRFI 74 name not re-exported, because R6RS `endianness` is a different syntax.
(library (srfi 74)
  (export endianness
          blob? make-blob blob-length
          blob-u8-ref blob-s8-ref blob-u8-set! blob-s8-set!
          blob-uint-ref blob-sint-ref blob-uint-set! blob-sint-set!
          blob-u16-ref blob-s16-ref blob-u16-native-ref
          blob-s16-native-ref blob-u16-set! blob-s16-set!
          blob-u16-native-set! blob-s16-native-set!
          blob-u32-ref blob-s32-ref blob-u32-native-ref
          blob-s32-native-ref blob-u32-set! blob-s32-set!
          blob-u32-native-set! blob-s32-native-set!
          blob-u64-ref blob-s64-ref blob-u64-native-ref
          blob-s64-native-ref blob-u64-set! blob-s64-set!
          blob-u64-native-set! blob-s64-native-set!
          blob=? blob-copy! blob-copy
          blob->u8-list u8-list->blob blob->s8-list s8-list->blob
          blob->uint-list blob->sint-list
          uint-list->blob sint-list->blob)
  (import (rename (except (rnrs) endianness)
                  (bytevector? blob?) (bytevector-length blob-length)
                  (bytevector-u8-ref blob-u8-ref) (bytevector-s8-ref blob-s8-ref)
                  (bytevector-u8-set! blob-u8-set!) (bytevector-s8-set! blob-s8-set!)
                  (bytevector-u16-native-ref blob-u16-native-ref)
                  (bytevector-s16-native-ref blob-s16-native-ref)
                  (bytevector-u16-native-set! blob-u16-native-set!)
                  (bytevector-s16-native-set! blob-s16-native-set!)
                  (bytevector-u32-native-ref blob-u32-native-ref)
                  (bytevector-s32-native-ref blob-s32-native-ref)
                  (bytevector-u32-native-set! blob-u32-native-set!)
                  (bytevector-s32-native-set! blob-s32-native-set!)
                  (bytevector-u64-native-ref blob-u64-native-ref)
                  (bytevector-s64-native-ref blob-s64-native-ref)
                  (bytevector-u64-native-set! blob-u64-native-set!)
                  (bytevector-s64-native-set! blob-s64-native-set!)
                  (bytevector=? blob=?) (bytevector-copy! blob-copy!)
                  (bytevector-copy blob-copy) (bytevector->u8-list blob->u8-list)
                  (u8-list->bytevector u8-list->blob)))
  (begin
    (define (make-blob k) (make-bytevector k 0))

    (define-syntax endianness
      (syntax-rules (big little native)
        ((_ big) 'big)
        ((_ little) 'little)
        ((_ native) (native-endianness))))


    ;; Argument order differs from the bytevector procedure: the endianness or size comes first.
    (define (blob-uint-ref size endianness blob k)
      (bytevector-uint-ref blob k endianness size))
    (define (blob-sint-ref size endianness blob k)
      (bytevector-sint-ref blob k endianness size))
    (define (blob-uint-set! size endianness blob k n)
      (bytevector-uint-set! blob k n endianness size))
    (define (blob-sint-set! size endianness blob k n)
      (bytevector-sint-set! blob k n endianness size))
    (define (blob-u16-ref endianness blob k) (bytevector-u16-ref blob k endianness))
    (define (blob-s16-ref endianness blob k) (bytevector-s16-ref blob k endianness))
    (define (blob-u16-set! endianness blob k n) (bytevector-u16-set! blob k n endianness))
    (define (blob-s16-set! endianness blob k n) (bytevector-s16-set! blob k n endianness))
    (define (blob-u32-ref endianness blob k) (bytevector-u32-ref blob k endianness))
    (define (blob-s32-ref endianness blob k) (bytevector-s32-ref blob k endianness))
    (define (blob-u32-set! endianness blob k n) (bytevector-u32-set! blob k n endianness))
    (define (blob-s32-set! endianness blob k n) (bytevector-s32-set! blob k n endianness))
    (define (blob-u64-ref endianness blob k) (bytevector-u64-ref blob k endianness))
    (define (blob-s64-ref endianness blob k) (bytevector-s64-ref blob k endianness))
    (define (blob-u64-set! endianness blob k n) (bytevector-u64-set! blob k n endianness))
    (define (blob-s64-set! endianness blob k n) (bytevector-s64-set! blob k n endianness))

    ;; Lists of signed octets, and the size-first list conversions.
    (define (blob->s8-list blob)
      (let loop ((i (fx- (bytevector-length blob) 1)) (acc '()))
        (if (fx<? i 0)
            acc
            (loop (fx- i 1) (cons (bytevector-s8-ref blob i) acc)))))
    (define (s8-list->blob octets)
      (let ((blob (make-bytevector (length octets) 0)))
        (let loop ((i 0) (rest octets))
          (if (null? rest)
              blob
              (begin (bytevector-s8-set! blob i (car rest))
                     (loop (fx+ i 1) (cdr rest)))))))
    (define (blob->uint-list size endianness blob)
      (bytevector->uint-list blob endianness size))
    (define (blob->sint-list size endianness blob)
      (bytevector->sint-list blob endianness size))
    (define (uint-list->blob size endianness lst)
      (uint-list->bytevector lst endianness size))
    (define (sint-list->blob size endianness lst)
      (sint-list->bytevector lst endianness size))))
