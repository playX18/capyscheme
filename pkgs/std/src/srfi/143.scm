;;; SRFI 143: Fixnums.
;;;
;;; Most of the SRFI's procedures are Capy's R6RS fixnum builtins, re-exported under the SRFI's
;;; name where the names differ. The R6RS `fxbit-set?`, `fxcopy-bit` and `fxrotate-bit-field`
;;; take their arguments in a different order, so they are wrapped. `fxquotient` and
;;; `fxremainder` are the truncating operators, which `quotient` and `remainder` are, while
;;; R6RS `fxdiv` and `fxmod` round towards negative infinity, so they are not re-exported.
;;;
;;; Deviations from the specification: none known.
(library (srfi 143)
  (export
    fixnum? fx=? fx<? fx>? fx<=? fx>=?
    fxzero? fxpositive? fxnegative? fxodd? fxeven?
    fxmax fxmin
    fx+ fx- fx* fxneg fxsquare fxsqrt fxquotient fxremainder
    (rename (abs fxabs))
    fx+/carry fx-/carry fx*/carry
    fxnot fxand fxior fxxor fxif
    fxbit-count fxlength fxbit-set? fxcopy-bit
    (rename (fxfirst-bit-set fxfirst-set-bit))
    fxbit-field fxbit-field-rotate
    (rename (fxreverse-bit-field fxbit-field-reverse))
    fxarithmetic-shift fxarithmetic-shift-left fxarithmetic-shift-right
    fx-width fx-greatest fx-least)
  (import
    (except (rnrs) fxbit-set? fxcopy-bit fxrotate-bit-field)
    (prefix (only (rnrs) fxbit-set? fxcopy-bit fxrotate-bit-field) r6:))

  (define fx-width (fixnum-width))
  (define fx-greatest (greatest-fixnum))
  (define fx-least (least-fixnum))

  ;; SRFI order: (fxbit-set? index i); R6RS order: (fxbit-set? i index).
  (define (fxbit-set? index i) (r6:fxbit-set? i index))

  ;; SRFI order: (fxcopy-bit index i bit); R6RS order: (fxcopy-bit i index bit).
  (define (fxcopy-bit index i bit) (r6:fxcopy-bit i index bit))

  ;; SRFI order: (fxbit-field-rotate i count start end); R6RS: (fxrotate-bit-field i start end count).
  (define (fxbit-field-rotate i count start end) (r6:fxrotate-bit-field i start end count))

  (define (fxneg i) (fx- 0 i))
  (define (fxsquare i) (fx* i i))
  (define (fxquotient i j) (quotient i j))
  (define (fxremainder i j) (remainder i j))

  (define (fxsqrt i)
    (let-values (((s r) (exact-integer-sqrt i)))
      s)))
