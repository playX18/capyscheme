;; 32-bit words on fixnums. Fixnums are 32-bit signed, so a word is held as its signed two's
;; complement value; `fx+/wraparound`, `fxsrl` and `fxrotr32` work on the bit pattern, and the
;; JIT inlines each to one instruction when the shift count is a literal.

(library (capy crypto u32)
  (export u32+ u32-rotl u32-rotr u32-shr u32->signed zero-fill!)
  (import (rnrs)
    (only (capy) fx+/wraparound fxsrl fxrotr32))

  ;; Unsigned 32-bit constant -> stored signed word.
  (define (u32->signed k)
    (if (>= k #x80000000) (- k #x100000000) k))

  (define (zero-fill! bv start end)
    (do ([i start (fx+ i 1)])
        ((fx>=? i end))
      (bytevector-u8-set! bv i 0)))

  ;; Two or more words, modulo 2^32.
  (define-syntax u32+
    (syntax-rules ()
      [(_ a b) (fx+/wraparound a b)]
      [(_ a b c ...) (u32+ (fx+/wraparound a b) c ...)]))

  ;; Logical shift, 0 < n < 32.
  (define-syntax u32-shr
    (syntax-rules ()
      [(_ x n) (fxsrl x n)]))

  ;; 0 < n < 32.
  (define-syntax u32-rotr
    (syntax-rules ()
      [(_ x n) (fxrotr32 x n)]))

  ;; 0 < n < 32.
  (define-syntax u32-rotl
    (lambda (stx)
      (syntax-case stx ()
        [(k x n)
          (with-syntax ([m (datum->syntax #'k (- 32 (syntax->datum #'n)))])
            #'(fxrotr32 x m))])))
  )
