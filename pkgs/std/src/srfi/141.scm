;;; SRFI 141: Integer division.
;;;
;;; The floor and truncate operators are Capy's `(scheme base)` builtins and are re-exported
;;; unchanged. The Euclidean operators are R6RS `div`, `mod` and `div-and-mod`, which have the
;;; same contract. The ceiling, round and balanced operators have no builtin, so they are
;;; defined here from the floor operators.
;;;
;;; Deviations from the specification: none known.

(define-library (srfi 141)
  (export floor/ floor-quotient floor-remainder
          ceiling/ ceiling-quotient ceiling-remainder
          truncate/ truncate-quotient truncate-remainder
          round/ round-quotient round-remainder
          euclidean/ euclidean-quotient euclidean-remainder
          balanced/ balanced-quotient balanced-remainder)
  (import (scheme base)
          (rename (only (rnrs) div mod div-and-mod)
                  (div euclidean-quotient) (mod euclidean-remainder)
                  (div-and-mod euclidean/)))
  (begin
    (define (ceiling-quotient n d)
      (- (floor-quotient (- n) d)))
    (define (ceiling-remainder n d)
      (- n (* d (ceiling-quotient n d))))
    (define (ceiling/ n d)
      (values (ceiling-quotient n d) (ceiling-remainder n d)))
    ;; Round-half-to-even quotient.
    (define (round-quotient n d)
      (let ((q (floor-quotient n d)) (r (floor-remainder n d)))
        (let ((twice-r (* 2 (abs r))) (ad (abs d)))
          (cond ((< twice-r ad) q)
                ((> twice-r ad) (+ q (if (negative? d) -1 1)))
                ;; exactly half: pick even quotient
                ((even? q) q)
                (else (+ q (if (negative? d) -1 1)))))))
    (define (round-remainder n d)
      (- n (* d (round-quotient n d))))
    (define (round/ n d)
      (values (round-quotient n d) (round-remainder n d)))
    ;; Balanced: satisfies -|d|/2 <= r < |d|/2 per the spec, so an
    ;; exact tie (2|r| = |d|) resolves to the negative remainder.
    (define (balanced-quotient n d)
      (let ((ad (abs d)))
        (let ((qf (floor-quotient n ad)) (rf (floor-remainder n ad)))
          (let ((q (if (< (* 2 rf) ad) qf (+ qf 1))))
            (if (negative? d) (- q) q)))))
    (define (balanced-remainder n d)
      (- n (* d (balanced-quotient n d))))
    (define (balanced/ n d)
      (values (balanced-quotient n d) (balanced-remainder n d)))))
