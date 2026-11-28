;;; SRFI 60: Integers as Bits.
;;;
;;; Most procedures are the R6RS bitwise builtins under their SRFI names, so they are the same
;;; procedures the JIT inlines: logand, logior, logxor, lognot, integer-length, first-set-bit,
;;; bit-field, reverse-bit-field and arithmetic-shift (ash). logcount differs from the R6RS
;;; bitwise-bit-count only for negative integers, so it wraps that builtin. The rest are short
;;; definitions in terms of the builtins, for the cases where the argument order differs
;;; (logbit?, copy-bit) or where no R6RS builtin exists (copy-bit-field, rotate-bit-field,
;;; the list conversions).
;;;
;;; Deviations from the specification: none known.
(library (srfi 60)
  (export logand bitwise-and
          logior bitwise-ior
          logxor bitwise-xor
          lognot bitwise-not
          bitwise-if bitwise-merge
          logtest any-bits-set?
          logcount bit-count
          integer-length
          log2-binary-factors first-set-bit
          logbit? bit-set?
          copy-bit
          bit-field
          copy-bit-field
          ash arithmetic-shift
          rotate-bit-field
          reverse-bit-field
          integer->list
          list->integer
          booleans->integer)
  (import
    (rnrs)
    (rename (rnrs)
      (bitwise-and logand)
      (bitwise-ior logior)
      (bitwise-xor logxor)
      (bitwise-not lognot)
      (bitwise-length integer-length)
      (bitwise-first-bit-set log2-binary-factors)
      (bitwise-first-bit-set first-set-bit)
      (bitwise-bit-field bit-field)
      (bitwise-reverse-bit-field reverse-bit-field)
      (bitwise-arithmetic-shift arithmetic-shift)
      (bitwise-arithmetic-shift ash)))

  ;; R6RS counts the bits of a negative integer negatively; SRFI 60 counts the 0 bits of it.
  (define (logcount n)
    (if (negative? n) (bitwise-bit-count (bitwise-not n)) (bitwise-bit-count n)))
  (define bit-count logcount)
  (define bitwise-merge bitwise-if)

  (define (logtest a b) (not (eqv? 0 (bitwise-and a b))))
  (define any-bits-set? logtest)

  ;; SRFI argument order is (index n); the R6RS builtin takes (n index).
  (define (logbit? index n) (bitwise-bit-set? n index))
  (define bit-set? logbit?)

  (define (copy-bit index to bool)
    (let ((mask (bitwise-arithmetic-shift-left 1 index)))
      (if bool
          (bitwise-ior to mask)
          (bitwise-and to (bitwise-not mask)))))

  (define (copy-bit-field to from start end)
    (bitwise-if (bitwise-arithmetic-shift-left
                 (bitwise-not (bitwise-arithmetic-shift-left -1 (- end start)))
                 start)
                (bitwise-arithmetic-shift-left from start)
                to))

  (define (rotate-bit-field n count start end)
    (let* ((width (- end start))
           (count (modulo count width))
           (mask (bitwise-not (bitwise-arithmetic-shift-left -1 width)))
           (zn (bitwise-and mask (bitwise-arithmetic-shift-right n start))))
      (bitwise-ior
       (bitwise-arithmetic-shift-left
        (bitwise-ior (bitwise-and mask (bitwise-arithmetic-shift-left zn count))
                     (bitwise-arithmetic-shift-right zn (- width count)))
        start)
       (bitwise-and (bitwise-not (bitwise-arithmetic-shift-left mask start)) n))))

  (define (integer->list k . len)
    (if (null? len)
        (let loop ((k k) (lst '()))
          (if (<= k 0)
              lst
              (loop (bitwise-arithmetic-shift-right k 1) (cons (odd? k) lst))))
        (let loop ((idx (- (car len) 1)) (k k) (lst '()))
          (if (negative? idx)
              lst
              (loop (- idx 1) (bitwise-arithmetic-shift-right k 1) (cons (odd? k) lst))))))

  (define (list->integer bools)
    (let loop ((bs bools) (acc 0))
      (if (null? bs)
          acc
          (loop (cdr bs) (+ (* acc 2) (if (car bs) 1 0))))))

  (define (booleans->integer . bools) (list->integer bools)))
