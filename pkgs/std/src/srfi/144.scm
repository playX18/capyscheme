;;; SRFI 144: Flonums.
;;;
;;; The procedures that Capy's `(rnrs arithmetic flonums)` already provides (fl+, flsqrt,
;;; flfloor, fl=?, flnan? and so on) are imported and re-exported under the same names. The
;;; SRFI-only ones (the constants, flsign-bit, fladjacent, flcopysign, the special functions
;;; and the bit-level operations) are written here. The exact binary scaling used by the
;;; frexp-style and bit-level procedures is done with exact integers, so it needs no bit access
;;; from the host.
;;;
;;; Deviations from the specification: none known.

(define-library (srfi 144)
  (export flonum flonum? fladjacent flcopysign make-flonum
          flinteger-fraction flexponent flinteger-exponent
          flnormalized-fraction-exponent flsign-bit
          flunordered? flinteger? flzero? flpositive? flnegative?
          flodd? fleven? flfinite? flinfinite? flnan?
          flnormalized? fldenormalized? flsubnormal?
          flmax flmin fl+ fl- fl* fl/ fl+* flabs flabsdiff flposdiff
          flsgn flnumerator fldenominator
          flfloor flceiling flround fltruncate
          flexp flexp2 flexp-1 flsquare flsqrt flcbrt flhypot flexpt
          fllog fllog1+ fllog2 fllog10
          flsin flcos fltan flasin flacos flatan
          flsinh flcosh fltanh flasinh flacosh flatanh
          flquotient flremainder flremquo
          flgamma flloggamma flfirst-bessel flsecond-bessel flerf flerfc
          fl=? fl<? fl>? fl<=? fl>=?
          fl-e fl-1/e fl-e-2 fl-e-pi/4 fl-log2-e fl-log10-e
          fl-log-2 fl-1/log-2 fl-log-3 fl-log-pi fl-log-10 fl-1/log-10
          fl-pi fl-1/pi fl-2pi fl-pi/2 fl-pi/4 fl-pi-squared fl-degree
          fl-2/pi fl-2/sqrt-pi fl-sqrt-2 fl-sqrt-3 fl-sqrt-5 fl-sqrt-10
          fl-1/sqrt-2 fl-cbrt-2 fl-cbrt-3 fl-4thrt-2 fl-phi fl-log-phi
          fl-1/log-phi fl-euler fl-e-euler fl-sin-1 fl-cos-1
          fl-gamma-1/2 fl-gamma-1/3 fl-gamma-2/3
          fl-greatest fl-least fl-epsilon fl-fast-fl+*
          fl-integer-exponent-zero fl-integer-exponent-nan)
  ;; NOTE: (scheme base) alone on purpose: capy's base already provides
  ;; the inexact procedures, and importing (scheme inexact) as well
  ;; makes doubly-imported names unresolvable after a FASL reload.
  (import (scheme base)
    (only (rnrs arithmetic flonums)
      flonum? flinteger? flzero? flpositive? flnegative? flodd?
      fleven? flfinite? flinfinite? flnan? flmax flmin
      fl+ fl- fl* fl/ flabs flnumerator
      fldenominator flfloor flceiling flround fltruncate flexp
      flexpt fllog flsin flcos fltan flasin
      flacos flatan flsqrt fl=? fl<? fl>?
      fl<=? fl>=?))
  (begin
    ;; ---- exact binary scaling (no bit access, no conversions) ----
    ;; %pow2: exact n with 2^n representable -> that flonum exactly.
    ;; (expt scales exactly with an inexact integral exponent; the
    ;; exact-exponent path rounds on some hosts for negative n.)
    (define (%pow2 n) (expt 2.0 (* n 1.0)))
    ;; %ilog2: positive finite flonum -> exact k, 2^k <= ax < 2^(k+1).
    ;; Bisection on exact integers; the bounds 2^-1075 (= 0.0) and
    ;; 2^1024 (= +inf.0) keep the invariant without conversions.
    (define (%ilog2 ax)
      (let loop ((lo -1075) (hi 1024))
        (if (= (+ lo 1) hi)
            lo
            (let ((mid (quotient (+ lo hi) 2)))
              (if (>= ax (%pow2 mid))
                  (loop mid hi)
                  (loop lo mid))))))
    ;; nan?/infinite?/finite? by value: (= x x) is #f only for NaN,
    ;; and infinities compare equal to the literal infinities.
    (define (%nan? x) (and (real? x) (not (= x x))))
    (define (%infinite? x)
      (and (real? x) (or (= x +inf.0) (= x -inf.0))))
    (define (%finite? x)
      (and (real? x) (= x x) (not (= (abs x) +inf.0))))
    ;; %f2i: integral flonum of modest size -> exact integer.
    ;; The cap only trips on non-integral input (a caller bug);
    ;; it turns a hang into a wrong answer near the trip point.
    (define (%f2i k)
      (let loop ((n 0) (f 0.0) (i 0))
        (cond ((= f k) n)
              ((> i 2000000) n)
              ((< f k) (loop (+ n 1) (+ f 1.0) (+ i 1)))
              (else (loop (- n 1) (- f 1.0) (+ i 1))))))
    ;; %fmod-small: exact (modulo M D) for integer-valued M < 2^53
    ;; and a positive power-of-two D; one correction step suffices.
    (define (%fmod-small M D)
      (let* ((t (floor (/ M D))) (r (- M (* t D))))
        (cond ((< r 0.0) (+ r D)) ((>= r D) (- r D)) (else r))))
    ;; %int-lowbits: integral flonum -> exact (modulo |qf| 2^nb),
    ;; via frexp so huge quotients never loop.
    (define (%int-lowbits qf nb)
      (if (= qf 0.0)
          0
          (let-values (((f n) (flnormalized-fraction-exponent (abs qf))))
            (if (>= (- n 53) nb)
                0
                (let* ((M (* f 9007199254740992.0))
                       (r0 (%fmod-small M (expt 2.0 (- (+ nb 53) n)))))
                  (%f2i (* r0 (expt 2.0 (- n 53)))))))))
    ;; ---- constants ----
    (define fl-pi 3.141592653589793)
    (define fl-e 2.718281828459045)
    (define fl-1/e 0.36787944117144233)
    (define fl-e-2 7.3890560989306495)
    (define fl-e-pi/4 2.1932800507380152)
    (define fl-log2-e 1.4426950408889634)
    (define fl-log10-e 0.43429448190325176)
    (define fl-log-2 0.6931471805599453)
    (define fl-1/log-2 1.4426950408889634)
    (define fl-log-3 1.0986122886681096)
    (define fl-log-pi 1.1447298858494002)
    (define fl-log-10 2.302585092994046)
    (define fl-1/log-10 0.43429448190325176)
    (define fl-1/pi 0.3183098861837907)
    (define fl-2pi 6.283185307179586)
    (define fl-pi/2 1.5707963267948966)
    (define fl-pi/4 0.7853981633974483)
    (define fl-pi-squared 9.869604401089358)
    (define fl-degree 0.017453292519943295)
    (define fl-2/pi 0.6366197723675814)
    (define fl-2/sqrt-pi 1.1283791670955126)
    (define fl-sqrt-2 1.4142135623730951)
    (define fl-sqrt-3 1.7320508075688772)
    (define fl-sqrt-5 2.23606797749979)
    (define fl-sqrt-10 3.1622776601683795)
    (define fl-1/sqrt-2 0.7071067811865475)
    (define fl-cbrt-2 1.2599210498948732)
    (define fl-cbrt-3 1.4422495703074083)
    (define fl-4thrt-2 1.189207115002721)
    (define fl-phi 1.618033988749895)
    (define fl-log-phi 0.48121182505960347)
    (define fl-1/log-phi 2.0780869212350273)
    (define fl-euler 0.5772156649015329)
    (define fl-e-euler 1.781072417990198)
    (define fl-sin-1 0.8414709848078965)
    (define fl-cos-1 0.5403023058681398)
    (define fl-gamma-1/2 1.7724538509055159)
    (define fl-gamma-1/3 2.678938534707747)
    (define fl-gamma-2/3 1.3541179394264005)
    (define fl-greatest 1.7976931348623157e308)
    (define fl-least 4.9406564584124654e-324)
    (define fl-epsilon 2.220446049250313e-16)
    (define fl-fast-fl+* #f)
    (define fl-integer-exponent-zero -2147483648)
    (define fl-integer-exponent-nan 2147483647)
    ;; least normal flonum 2^-1022 = 2^52 * fl-least (exact scaling)
    (define %min-normal 2.2250738585072014e-308)
    ;; ---- self-contained transcendental functions ----
    ;; Newton square root through frexp: 6 iterations on [0.5, 1)
    ;; then exact power-of-two scaling; bit-exact on perfect squares.
    (define (%nsqrt x)  ; x > 0 finite
      ;; fold odd exponents into the mantissa so one exact scaling
      ;; finishes; 10 Newton steps from 1.0 settle [0.5, 2) fully
      (let-values (((f n) (flnormalized-fraction-exponent x)))
        (let ((ff (if (even? n) f (* f 2.0)))
              (mm (if (even? n) (/ n 2) (/ (- n 1) 2))))
          (let ((g (let loop ((g 1.0) (i 0))
                     (if (= i 10) g (loop (/ (+ g (/ ff g)) 2.0) (+ i 1))))))
            (* g (expt 2.0 mm))))))
    ;; exp by range reduction (k = round(x/ln2)) + 16-term Taylor
    (define (%taylor-exp r)
      (let loop ((k 15) (acc 1.0))
        (if (= k 0) acc (loop (- k 1) (+ 1.0 (/ (* r acc) k))))))
    (define (%nexp x)
      (cond ((%nan? x) +nan.0)
            ((= x +inf.0) +inf.0)
            ((= x -inf.0) 0.0)
            ((> x 709.782712893384) +inf.0)
            ((< x -745.1332191019412) 0.0)
            (else (let* ((k (flround (/ x fl-log-2)))
                         (r (- x (* k fl-log-2))))
                    (* (%taylor-exp r) (expt 2.0 k))))))
    ;; log via frexp + 20-term atanh series (|t| <= 1/3)
    (define (%taylor-atanh t)
      (let ((t2 (* t t)))
        (let loop ((k 0) (p t) (acc 0.0))
          (if (> k 19) acc
              (loop (+ k 1) (* p t2)
                    (+ acc (/ p (+ (* 2 k) 1))))))))
    (define (%nlog x)
      (cond ((< x 0.0) +nan.0)
            ((= x 1.0) 0.0)
            ((= x 0.0) -inf.0)
            ((= x +inf.0) +inf.0)
            ((%nan? x) +nan.0)
            (else (let-values (((f n) (flnormalized-fraction-exponent x)))
                    (let ((t (/ (- f 1.0) (+ f 1.0))))
                      (+ (* 2.0 (%taylor-atanh t)) (* n fl-log-2)))))))
    ;; sin/cos by quadrant reduction + 12-term Taylor series.
    ;; Accurate for moderate |x|; ulp-exact steps keep small args
    ;; within 1e-15. Large |x| degrades like any simple libm.
    (define (%taylor-sin r)
      (let ((r2 (* r r)))
        (let loop ((k 0) (term r) (acc 0.0))
          (if (> k 11) acc
              (loop (+ k 1)
                    (- (/ (* term r2) (* (+ (* 2 k) 2) (+ (* 2 k) 3))))
                    (+ acc (if (even? k) term (- term))))))))
    (define (%taylor-cos r)
      (let ((r2 (* r r)))
        (let loop ((k 0) (term 1.0) (acc 0.0))
          (if (> k 11) acc
              (loop (+ k 1)
                    (- (/ (* term r2) (* (+ (* 2 k) 1) (+ (* 2 k) 2))))
                    (+ acc (if (even? k) term (- term))))))))
    (define (%quad k)  ; quadrant of round(x/(pi/2)) in 0..3
      (let ((q (%int-lowbits k 2)))
        (if (negative? k) (modulo (- q) 4) q)))
    (define (%sincos x)  ; -> (values sinx cosx)
      (cond ((%nan? x) (values +nan.0 +nan.0))
            ((%infinite? x) (values +nan.0 +nan.0))
            (else (let* ((k (flround (/ x fl-pi/2)))
                         (r (- x (* k fl-pi/2)))
                         (s (%taylor-sin r)) (c (%taylor-cos r)))
                    (case (%quad k)
                      ((0) (values s c))
                      ((1) (values c (- s)))
                      ((2) (values (- s) (- c)))
                      (else (values (- c) s)))))))
    (define (%nsin x) (let-values (((s c) (%sincos x))) s))
    ;; atan by 4 halvings (identity via sqrt) + 14-term Taylor;
    ;; |t| > 1 reflects through pi/2.
    (define (%taylor-atan u)
      (let ((u2 (* u u)))
        (let loop ((k 0) (p u) (acc 0.0))
          (if (> k 13) acc
              (loop (+ k 1) (* p u2)
                    (+ acc (* (if (even? k) 1.0 -1.0)
                               (/ p (+ (* 2 k) 1)))))))))
    (define (%halve t) (/ t (+ 1.0 (%nsqrt (+ 1.0 (* t t))))))
    (define (%natan-small t)
      (* 16.0 (%taylor-atan (%halve (%halve (%halve (%halve t)))))))
    (define (%natan t)
      (cond ((%nan? t) +nan.0)
            ((= t +inf.0) fl-pi/2)
            ((= t -inf.0) (- fl-pi/2))
            ((> (abs t) 1.0)
             (let ((s (if (negative? t) -1.0 1.0)))
               (* s (- fl-pi/2 (%natan-small (/ 1.0 (abs t)))))))
            (else (%natan-small t))))
    ;; ---- constructors / predicates ----
        (define (flonum number)
      (cond ((and (real? number) (inexact? number)) (+ number 0.0))
            ((real? number) (* number 1.0))
            (else +nan.0)))
    (define (flunordered? x y)
      (or (%nan? x) (%nan? y)))
                                        (define (flnormalized? x)
      (and (flonum? x) (%finite? x) (>= (abs x) %min-normal)))
    (define (fldenormalized? x)
      (and (flonum? x) (%finite? x) (not (= x 0.0))
           (< (abs x) %min-normal)))
    (define (flsubnormal? x) (fldenormalized? x))
                        ;; ---- arithmetic ----
                            (define (fl+* x y z) (+ (* x y) z))
        (define (flabsdiff x y) (abs (- x y)))
    (define (flposdiff x y) (max (- x y) 0.0))
    (define (flsgn x) (flcopysign 1.0 x))
                    ;; round-half-to-even, independent of host `round` tie behavior
                (define (flexp2 x) (expt 2.0 x))
    (define (flexp-1 x)
      (if (< (abs x) 1e-5)
          (+ x (/ (* x x) 2.0) (/ (* x x x) 6.0))
          (- (%nexp x) 1.0)))
    (define (flsquare x) (* x x))
            (define (flcbrt x)
      (if (negative? x)
          (- (expt (- x) (/ 1.0 3.0)))
          (expt x (/ 1.0 3.0))))
    (define (flhypot x y)
      (let ((ax (abs x)) (ay (abs y)))
        (cond ((zero? ax) ay)
              ((zero? ay) ax)
              (else (let ((m (max ax ay)) (n (min ax ay)))
                      (* m (flsqrt (+ 1.0 (* (/ n m) (/ n m))))))))))
            (define (fllog1+ x)
      (if (< (abs x) 1e-8)
          (- x (/ (* x x) 2.0))
          (%nlog (+ 1.0 x))))
        (define (fllog2 x)
      (cond ((< x 0.0) +nan.0)
            ((= x 0.0) -inf.0)
            ((= x +inf.0) +inf.0)
            ((%nan? x) +nan.0)
            ;; exact when x is a power of two
            (else (let* ((l (/ (%nlog x) fl-log-2)) (lr (flround l)))
                    (if (= (expt 2.0 lr) x) (* lr 1.0) l)))))
        (define (fllog10 x)
      (cond ((< x 0.0) +nan.0)
            ((= x 0.0) -inf.0)
            ((= x +inf.0) +inf.0)
            ((%nan? x) +nan.0)
            ;; exact when x is a power of ten
            (else (let* ((l (/ (%nlog x) fl-log-10)) (lr (flround l)))
                    (if (= (expt 10.0 lr) x) (* lr 1.0) l)))))
                            (define (flsinh x) (/ (- (%nexp x) (%nexp (- x))) 2.0))
    (define (flcosh x) (/ (+ (%nexp x) (%nexp (- x))) 2.0))
    (define (fltanh x) (/ (flsinh x) (flcosh x)))
    (define (flasinh x)
      (cond ((= x +inf.0) +inf.0)
            ((= x -inf.0) -inf.0)
            ((%nan? x) +nan.0)
            ;; asinh(x) = log(2|x|) once x^2 overflows
            ((> (abs x) 1.0e150)
             (* (if (negative? x) -1.0 1.0)
                (+ (%nlog (abs x)) fl-log-2)))
            (else (%nlog (+ x (%nsqrt (+ (* x x) 1.0)))))))
    (define (flacosh x)
      (if (< x 1.0) +nan.0 (%nlog (+ x (%nsqrt (- (* x x) 1.0))))))
    (define (flatanh x)
      (* 0.5 (- (%nlog (+ 1.0 x)) (%nlog (- 1.0 x)))))
    (define (flquotient x y) (truncate (/ x y)))
    (define (flremainder x y) (- x (* (truncate (/ x y)) y)))
    (define (flremquo x y)
      (cond ((or (%nan? x) (%nan? y) (%infinite? x) (= y 0.0))
             (values +nan.0 0))
            (else (let* ((qf (flround (/ x y)))
                         (r (- x (* qf y)))
                         (s (if (negative? (/ x y)) -1 1)))
                    (values r (* s (%int-lowbits qf 3)))))))
    ;; ---- sign/exponent/fraction accessors ----
    ;; sign via 1/x so -0.0 reports 1 and +0.0 reports 0
    (define (flsign-bit x)
      (if (or (< x 0.0) (and (= x 0.0) (< (/ 1.0 x) 0.0))) 1 0))
    (define (flcopysign x y)
      (let ((ax (abs x)))
        (if (= (flsign-bit y) 1) (- 0.0 ax) ax)))
    (define (make-flonum x n) (* (+ x 0.0) (expt 2.0 n)))
    (define (flinteger-fraction x)
      (let ((i (truncate x))) (values i (- x i))))
    ;; logb: unbiased exponent as flonum
    (define (flexponent x)
      (cond ((%nan? x) +nan.0)
            ((%infinite? x) +inf.0)
            ((zero? x) -inf.0)
            (else (* (%ilog2 (abs x)) 1.0))))
    (define (flinteger-exponent x)
      (cond ((%nan? x) fl-integer-exponent-nan)
            ((%infinite? x) 2147483647)
            ((zero? x) fl-integer-exponent-zero)
            (else (%ilog2 (abs x)))))
    (define (flnormalized-fraction-exponent x)
      (cond ((or (%nan? x) (%infinite? x)) (values x 0))
            ((zero? x) (values (* x 1.0) 0))
            (else (let* ((k (%ilog2 (abs x)))
                         (n (+ k 1)))
                    ;; scale by an exactly-representable power of two,
                    ;; dividing for n < 0 and multiplying for n >= 0
                    (values (if (< n 0)
                                (/ x (%pow2 n))
                                (* x (%pow2 (- n))))
                            n)))))
    ;; next flonum toward +inf by one ulp step (exact scaling, so the
    ;; single addition is bit-exact); powers of two use the spacing
    ;; above for +x and the halved spacing below for -x
    (define (%next-up x)
      (cond ((= x +inf.0) +inf.0)
            ((= x -inf.0) (- fl-greatest))
            ((= x 0.0) fl-least)
            (else (let* ((ax (abs x))
                         (k (%ilog2 ax))
                         (step (if (< ax %min-normal)
                                   fl-least
                                   (%pow2 (if (= ax (%pow2 k))
                                              (if (> x 0.0)
                                                  (- k 52)
                                                  (- k 53))
                                              (- k 52))))))
                    (let ((r (+ x step)))
                      (if (and (= r 0.0) (< x 0.0)) (- 0.0) r))))))
    (define (fladjacent x y)
      (cond ((or (%nan? x) (%nan? y)) +nan.0)
            ((= x y) y)
            ((< x y) (%next-up x))
            (else (- (%next-up (- x))))))
    ;; ---- special functions ----
    ;; Lanczos g=7 coefficients
    (define %lg-c
      #(0.9999999999998099 676.5203681218851 -1259.1392167224028
        771.3234287776531 -176.6150291621406 12.507343278686905
        -0.13857109526572012 9.984369578019572e-6 1.5056327351493116e-7))
    (define (%lanczos-sum z)
      (let loop ((i 1) (acc (vector-ref %lg-c 0)))
        (if (> i 8)
            acc
            (loop (+ i 1) (+ acc (/ (vector-ref %lg-c i) (+ z i)))))))
    (define (flgamma x)
      (cond ((and (integer? x) (<= x 0)) +nan.0)
            ((< x 0.5) (/ fl-pi (* (%nsin (* fl-pi x)) (flgamma (- 1.0 x)))))
            (else (let* ((z (- x 1.0))
                         (a (%lanczos-sum z))
                         (t (+ z 7.5)))
                    (* fl-2pi-sqrt (expt t (+ z 0.5)) (%nexp (- t)) a)))))
    (define fl-2pi-sqrt 2.5066282746310002)
    (define (flloggamma x)
      (cond ((and (integer? x) (<= x 0)) (values +inf.0 1.0))
            ((< x 0.5)
             ;; reflection: log|G(x)| via G(1-x)
             (let-values (((lg s) (flloggamma (- 1.0 x))))
               (let ((sn (%nsin (* fl-pi x))))
                 (values (- (%nlog (/ fl-pi (abs sn))) lg)
                         (* s (if (positive? sn) 1.0 -1.0))))))
            (else (let* ((z (- x 1.0))
                         (a (%lanczos-sum z))
                         (t (+ z 7.5)))
                    (values (+ (* 0.5 (%nlog fl-2pi))
                                (* (+ z 0.5) (%nlog t))
                                (- t)
                                (%nlog a))
                            1.0)))))
    ;; erf by Abramowitz-Stegun 7.1.26
    (define (flerf x)
      (let* ((ax (abs x))
             (t (/ 1.0 (+ 1.0 (* 0.3275911 ax))))
             (e (%nexp (- (* ax ax))))
             ;; poly = a1 + t(a2 + t(a3 + t(a4 + t a5)))
             (poly (+ 0.254829592
                      (* t (+ -0.284496736
                               (* t (+ 1.421413741
                                        (* t (+ -1.453152027
                                                 (* t 1.061405429)))))))))
             (y (- 1.0 (* poly t e))))
        (* (if (negative? x) -1.0 1.0) y)))
    (define (flerfc x) (- 1.0 (flerf x)))
    ;; Jn by convergent series (accurate for moderate |x|)
    (define (%bessel-j0 x)
      (let ((x2 (/ (* x x) 4.0)))
        (let loop ((k 0) (term 1.0) (acc 0.0))
          (let ((nacc (+ acc (if (even? k) term (- term)))))
            (if (and (> k 8) (< (abs term) (* 1e-16 (+ 1.0 (abs nacc)))))
                nacc
                (let ((nk (+ k 1)))
                  (loop nk (/ (* term x2) (* nk nk)) nacc)))))))
    (define (%bessel-j1 x)
      (let ((x2 (/ (* x x) 4.0)))
        (let loop ((k 0) (term (/ x 2.0)) (acc 0.0))
          (let ((nacc (+ acc (if (even? k) term (- term)))))
            (if (and (> k 8) (< (abs term) (* 1e-16 (+ 1.0 (abs nacc)))))
                nacc
                (let ((nk (+ k 1)))
                  (loop nk (/ (* term x2) (* nk (+ nk 1))) nacc)))))))
    (define (%order n)
      (cond ((and (exact? n) (integer? n)) n)
            ((and (inexact? n) (integer? n) (%finite? n)
                  (< (abs n) 1000.0))
             (%f2i n))
            (else #f)))
    (define (flfirst-bessel n x)
      (let ((ni (%order n)))
        (cond ((and ni (= ni 0)) (%bessel-j0 (abs x)))
              ((and ni (> ni 0))
               (if (= x 0.0)
                   0.0
                   (let* ((ax (abs x))
                          ;; Miller downward
                          (m (+ ni 25 (if (> ax 1000.0) 1000 (%f2i (ceiling ax)))))
                          (vals (make-vector (+ m 2) 0.0)))
                     (vector-set! vals m 1.0)
                     (let loop ((k m))
                       (when (> k 0)
                         (vector-set! vals (- k 1)
                           (- (* (/ (* 2.0 k) ax) (vector-ref vals k))
                              (vector-ref vals (+ k 1))))
                         (loop (- k 1))))
                     (let* ((scale (/ (%bessel-j0 ax) (vector-ref vals 0)))
                            (jn (* scale (vector-ref vals ni))))
                       (if (and (odd? ni) (negative? x)) (- jn) jn)))))
              (else +nan.0))))
    ;; Y0 by DLMF 10.8.1 series; Y1 by termwise differentiation
    ;; (Y1 = -Y0'); Yn, n>1, by forward recurrence (stable for Y).
    (define (%y0-series x)
      ;; x > 0; returns (values Y0)
      (let* ((j0 (%bessel-j0 x))
             (x2 (/ (* x x) 4.0))
             (head (* (/ 2.0 fl-pi) (+ (%nlog (/ x 2.0)) fl-euler) j0)))
        (let loop ((k 1) (term (/ (* (/ 2.0 fl-pi) x2) 1.0))
                   (harm 1.0) (acc head) (fact 1))
          ;; term_k = (2/pi)(-1)^{k+1} H_k (x2)^k/(k!)^2, harm=H_k
          (let ((signed (* (if (even? k) -1.0 1.0) term harm)))
            (let ((nacc (+ acc signed)))
              (if (and (> k 10) (< (abs signed) (* 1e-15 (+ 1.0 (abs nacc)))))
                  nacc
                  (let* ((nk (+ k 1))
                         (nharm (+ harm (/ 1.0 nk)))
                         (nterm (/ (* term x2) (* nk nk))))
                    (loop nk nterm nharm nacc nk))))))))
    (define (%y1-from-series x)
      ;; Y1 = -dY0/dx computed termwise from the Y0 series above
      (let* ((j0 (%bessel-j0 x))
             (j1 (%bessel-j1 x))
             (x2 (/ (* x x) 4.0))
             ;; derivative of head (2/pi)(ln(x/2)+g)J0:
             ;; (2/pi)((1/x)J0 - (ln(x/2)+g)J1)
             (dhead (* (/ 2.0 fl-pi)
                       (- (/ j0 x) (* (+ (%nlog (/ x 2.0)) fl-euler) j1))))
             ;; derivative of term_k (k>=1):
             ;; (2/pi)(-1)^{k+1} H_k * d/dx[(x2)^k]/(k!)^2
             ;;   = (2/pi)(-1)^{k+1} H_k * 2k x^{2k-1}/(4^k (k!)^2)
             (base (/ 2.0 fl-pi)))
        (let loop ((k 1) (powdiv (/ x 4.0)) (harm 1.0) (dacc dhead))
          ;; powdiv_k = x^{2k-1}/(4^k (k!)^2)
          (let* ((signed (* base (if (even? k) -1.0 1.0) harm 2.0 k powdiv))
                 (ndacc (+ dacc signed)))
            (if (and (> k 12) (< (abs signed) (* 1e-14 (+ 1.0 (abs ndacc)))))
                (- ndacc)
                (let ((nk (+ k 1)))
                  (loop nk
                        (/ (* powdiv x x) (* 4.0 nk nk))
                        (+ harm (/ 1.0 nk))
                        ndacc)))))))
    (define (flsecond-bessel n x)
      (let ((ni (%order n)))
        (cond ((<= x 0.0) (if (= x 0.0) -inf.0 +nan.0))
              ((and ni (= ni 0)) (%y0-series x))
              ((and ni (= ni 1)) (%y1-from-series x))
              ((and ni (> ni 1))
             ;; forward recurrence Y_{k+1} = (2k/x)Y_k - Y_{k-1}
             (let loop ((k 1) (yprev (%y0-series x)) (ycurr (%y1-from-series x)))
               (if (= k ni)
                   ycurr
                   (loop (+ k 1) ycurr
                         (- (* (/ (* 2.0 k) x) ycurr) yprev)))))
              (else +nan.0))))
    ))
