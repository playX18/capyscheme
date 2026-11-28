;;; SRFI 54: Formatting (CAT).
;;;
;;; cat takes the object followed by its formatting options in any order, classifies each
;;; option by its shape, and applies them in a fixed order: number formatting or writer,
;;; take/pipe, padding, then the optional port. The number code does its own decimal
;;; rounding on exact expansions; it is not built on the host's number->string formatting.
;;;
;;; Deviations from the specification:
;;; - Errors are raised as a list whose car is the symbol srfi-54-error.
;;; - Rounding of inexact numbers uses the exact decimal expansion with a half-to-even tie
;;;   rule, which the SRFI examples require. Other details of the number formats follow the
;;;   reference examples and may differ in corner cases.
(library (srfi 54)
  (export cat)
  (import (rnrs) (only (scheme base) open-output-string get-output-string))

    (define (%fail . args) (raise (cons 'srfi-54-error args)))

    (define (cat obj . args)
      (let ((exactness #f) (radix 'decimal) (sign? #f) (precision #f)
            (separator #f) (writer #f) (pipe '()) (take #f)
            (converter #f) (width 0) (padchar #\space)
            (port #f) (strings '()))
        ;; classify
        (for-each
         (lambda (a)
           (cond ((and (symbol? a) (memq a '(exact inexact)))
                  (set! exactness a))
                 ((and (symbol? a) (memq a '(binary octal decimal hexadecimal)))
                  (set! radix a))
                 ((and (symbol? a) (eq? a 'sign))
                  (set! sign? #t))
                 ((and (number? a) (inexact? a))
                  (set! precision a))
                 ((and (pair? a) (char? (car a)))
                  (set! separator a))
                 ((and (pair? a) (procedure? (car a)) (procedure? (cdr a)))
                  (set! converter a))
                 ((and (pair? a) (procedure? (car a))
                       (or (null? (cdr a))
                           (and (pair? (cdr a)) (procedure? (cadr a)))))
                  (set! pipe a))
                 ((and (pair? a) (integer? (car a)) (exact? (car a)))
                  (set! take a))
                 ((and (integer? a) (exact? a))
                  (set! width a))
                 ((char? a)
                  (set! padchar a))
                 ((or (eq? a #t) (eq? a #f) (output-port? a))
                  (set! port a))
                 ((string? a)
                  (set! strings (cons a strings)))
                 ((procedure? a)
                  (set! writer a))
                 (else (%fail 'bad-argument a))))
         args)
        (set! strings (reverse strings))
        (let ((hit (and converter ((car converter) obj))))
          (let ((core (if hit
                          ((cdr converter) obj)
                          (if (number? obj)
                              (%format-number obj precision radix exactness
                                              sign? separator)
                              (%format-default obj writer pipe take)))))
            (let ((padded ((if (and (number? obj) (not hit))
                               %apply-width-num
                               %apply-width)
                           core width padchar)))
              (let ((result (apply string-append padded strings)))
                (cond ((eq? port #t)
                       (display result (current-output-port))
                       result)
                      ((output-port? port)
                       (display result port)
                       result)
                      (else result))))))))

    ;; Default (non-number or converter-miss) path.
    (define (%format-default obj writer pipe take)
      (let ((s (let ((out (open-output-string)))
                 ((or writer
                      (if (or (string? obj) (char? obj) (boolean? obj)
                              (symbol? obj) (number? obj))
                          display
                          write))
                  obj out)
                 (get-output-string out))))
        (%apply-take-pipe s take pipe)))

    (define (%apply-take-pipe s take pipe)
      (let ((s2 (if take (%take s (car take) (if (pair? (cdr take))
                                                (cadr take) 0))
                    s)))
        (let loop ((ps pipe) (s s2))
          (if (null? ps) s
              (loop (cdr ps) ((car ps) s))))))

    ;; take: left n chars (or drop first N if negative), then right
    ;; m chars (or drop last M if negative); concatenate.
    (define (%take s n m)
      (let ((len (string-length s)))
        (let ((left (if (>= n 0)
                        (substring s 0 (min n len))
                        (substring s (min (- n) len) len)))
              (right (if (>= m 0)
                         (substring s (max 0 (- len m)) len)
                         (substring s 0 (max 0 (- len (- m)))))))
          (string-append left right))))

    (define (%apply-width s width padchar)
      (let ((n (abs width)))
        (if (<= (string-length s) n)
            (let ((pad (make-string (- n (string-length s)) padchar)))
              (if (>= width 0)
                  (string-append pad s)
                  (string-append s pad)))
            s)))

    ;; For numbers, zero padding goes after any #e/#i/radix/sign
    ;; prefix (printf style); other padding applies outside.
    (define (%apply-width-num s width padchar)
      (if (and (eq? padchar #\0) (> width 0))
          (let ((pre (%number-prefix s)))
            (string-append
             pre
             (%apply-width (substring s (string-length pre)
                                      (string-length s))
                           (- width (string-length pre))
                           padchar)))
          (%apply-width s width padchar)))

    (define (%number-prefix s)
      (let ((len (string-length s)))
        (let loop ((i 0))
          (if (or (>= i len)
                  (not (memv (string-ref s i)
                             '(#\# #\e #\i #\b #\o #\x #\+ #\-))))
              (substring s 0 i)
              (loop (+ i 1))))))

    ;; ---- number formatting ----

    ;; Pipe/take/writer apply only to non-numbers: the number path
    ;; formats and returns directly.
    (define (%format-number obj precision radix exactness sign? separator)
      (if (or (eq? radix 'decimal)
              (and (complex? obj) (not (real? obj))))
          (%format-decimal obj precision exactness sign? separator)
          (%format-radix obj radix exactness sign?)))

    (define (%radix-prefix radix)
      (cond ((eq? radix 'binary) "#b")
            ((eq? radix 'octal) "#o")
            ((eq? radix 'hexadecimal) "#x")
            (else "")))

    ;; exactness marker rules, derived from the SRFI examples:
    ;; negative precision suppresses the marker; otherwise a marker
    ;; appears for non-decimal inexact input, and for exact input
    ;; when a (non-negative) precision is given.  Explicit 'exact /
    ;; 'inexact override the input's exactness.
    (define (%exact-marker obj precision exactness radix)
      (let ((inex? (cond ((eq? exactness 'exact) #f)
                         ((eq? exactness 'inexact) #t)
                         (else (inexact? obj)))))
        (cond ((and precision (< precision 0)) "")
              (precision (if inex? "" "#e"))
              ((not (eq? radix 'decimal)) (if inex? "#i" ""))
              (else ""))))

    (define (%format-radix obj radix exactness sign?)
      (let* ((neg? (negative? (real-part obj)))
             (mag (if neg? (- obj) obj))
             (digits (if (and (exact? mag) (integer? mag))
                         (number->string mag (%radix-number radix))
                         (let ((r (exact mag)))
                           (if (integer? r)
                               (number->string r (%radix-number radix))
                               (string-append
                                (number->string (numerator r)
                                                (%radix-number radix))
                                "/"
                                (number->string (denominator r)
                                                (%radix-number radix)))))))
             (sgn (cond (neg? "-") (sign? "+") (else ""))))
        (string-append (%exact-marker obj #f exactness radix)
                       (%radix-prefix radix) sgn digits)))

    (define (%radix-number radix)
      (cond ((eq? radix 'binary) 2)
            ((eq? radix 'octal) 8)
            ((eq? radix 'hexadecimal) 16)
            (else 10)))

    (define (%format-decimal obj precision exactness sign? separator)
      (if (and (complex? obj) (not (real? obj)))
          (%format-complex obj precision sign? separator)
          (let* ((neg? (negative? obj))
                 (mag (if neg? (- obj) obj))
                 (p (and precision (exact (truncate (abs precision)))))
                 (digits (%decimal-digits mag p (and separator #t)))
                 (grouped (if separator
                              (%group-separator digits separator)
                              digits))
                 (sgn (cond (neg? "-") (sign? "+") (else "")))
                 (marker (%exact-marker obj precision exactness 'decimal)))
            (string-append marker sgn grouped))))

    ;; Decimal digit string for non-negative mag (no sign, no marker).
    ;; Long inexact integers switch to scientific notation (their
    ;; low-order digits are noise); exact integers keep all digits.
    (define (%decimal-digits mag p separator?)
      (if (and (exact? mag) (not (integer? mag)))
          (if p (%ratio-decimal mag p) (number->string mag))
          (let ((parts (%decimal-parts mag)))
            (if p
                (%decimal-rounded parts p (and separator? #t)
                                  (and (inexact? mag) (not (caddr parts))))
                (%canon-decimal parts)))))

    ;; Round parts to p fractional digits (half to even), switching
    ;; to scientific notation for long inexact integers when SCI? is
    ;; set.  With NOSEP? (separator present) digits are kept as-is,
    ;; padding a short fraction out to p digits.
    (define (%decimal-rounded parts p nosep? sci?)
      (let ((intp (car parts)) (frac (cadr parts)) (exp (caddr parts)))
        (if nosep?
            (%join-dec intp
                       (cond ((and (string=? frac "") (> p 0))
                              (make-string p #\0))
                             ((< (string-length frac) p)
                              (%pad-right frac p #\0))
                             ((= p 0) #f)
                             (else frac))
                       exp)
            (let ((triple (%round-parts-triple parts p sci?)))
              (%join-dec (car triple) (cadr triple) (caddr triple))))))

    (define (%join-dec intp frac exp)
      (string-append intp
                     (if frac (string-append "." frac) "")
                     (if exp (string-append "e" (number->string exp)) "")))

    (define (%round-parts-triple parts p sci?)
      (let ((triple (%round-parts parts p)))
        (if (and sci?
                 (not (caddr triple))
                 (%big-int? (car triple) (or (cadr triple) "") p))
            (%scientific (car triple) (or (cadr triple) "") p)
            triple)))

    ;; Round, returning an (int frac exp) triple; frac is #f when p=0.
    (define (%round-parts parts p)
      (let ((intp (car parts)) (frac (cadr parts)) (exp (caddr parts)))
        (if exp
            (let ((r (%round-frac frac p)))
              (if (car r)
                  (let ((i2 (%str-add1 intp)))
                    (if (> (string-length i2) (string-length intp))
                        (list "1"
                              (and (> p 0) (make-string p #\0))
                              (+ exp 1))
                        (list i2 (cadr r) exp)))
                  (list intp (cadr r) exp)))
            (let ((r (%round-frac frac p)))
              (if (car r)
                  (list (%str-add1 intp) (cadr r) #f)
                  (list intp (cadr r) #f))))))

    ;; True for a nonzero integer part with more than 15 digits (and
    ;; more than the p+1 significant digits kept): low-order inexact
    ;; digits are noise, so scientific notation is clearer.
    (define (%big-int? intp frac p)
      (let ((stripped (%strip0 intp)))
        (and (> (string-length stripped) 15)
             (> (string-length stripped) (+ p 1))
             (not (%all-zero? (string-append intp frac))))))

    (define (%strip0 s)
      (let ((len (string-length s)))
        (let loop ((i 0))
          (cond ((>= i len) "")
                ((char=? (string-ref s i) #\0) (loop (+ i 1)))
                (else (substring s i len))))))

    (define (%all-zero? s) (string=? (%strip0 s) ""))

    ;; Convert to scientific triple with p+1 significant digits.
    (define (%scientific intp frac p)
      (let* ((all (string-append intp frac))
             (flen (string-length all))
             (f (let loop ((i 0))
                  (cond ((>= i flen) #f)
                        ((char=? (string-ref all i) #\0) (loop (+ i 1)))
                        (else i)))))
        (if (not f)
            (list "0" (and (> p 0) (make-string p #\0)) 0)
            (let* ((sig (substring all f flen))
                   (siglen (string-length sig))
                   (exp10 (- (- (string-length intp) f) 1))
                   (need (+ p 1))
                   (keep (string-append (substring sig 0 (min need siglen))
                                        (make-string (- need
                                                        (min need siglen))
                                                     #\0)))
                   (guard (if (> siglen need)
                              (string-ref sig need)
                              #\0))
                   (tail (if (> siglen (+ need 1))
                             (substring sig (+ need 1) siglen)
                             "")))
              (let ((r (%round-sig keep guard tail)))
                (if (car r)
                    (list "1"
                          (and (> p 0) (make-string p #\0))
                          (+ exp10 1))
                    (list (substring (cadr r) 0 1)
                          (and (> p 0) (substring (cadr r) 1 (+ 1 p)))
                          exp10)))))))

    ;; Split |n| into (int-digits frac-digits exponent-or-#f), all exact.
    (define (%decimal-parts n)
      (let ((s (number->string n)))
        (let ((epos (or (%str-index s #\e) (%str-index s #\E)
                        (%str-index s #\s) (%str-index s #\S)
                        (%str-index s #\f) (%str-index s #\F)
                        (%str-index s #\d) (%str-index s #\D)
                        (%str-index s #\l) (%str-index s #\L))))
          (let ((mant (if epos (substring s 0 epos) s))
                (exp (and epos (string->number (substring s (+ epos 1)
                                                          (string-length s))))))
            (let ((dpos (%str-index mant #\.)))
              (if dpos
                  (list (substring mant 0 dpos)
                        (substring mant (+ dpos 1) (string-length mant))
                        exp)
                  (list mant "" exp)))))))

    (define (%str-index s ch)
      (let ((len (string-length s)))
        (let loop ((i 0))
          (cond ((>= i len) #f)
                ((char=? (string-ref s i) ch) i)
                (else (loop (+ i 1)))))))

    ;; Reassemble canonical (unrounded) decimal from parts.
    (define (%canon-decimal parts)
      (let ((intp (car parts)) (frac (cadr parts)) (exp (caddr parts)))
        (if exp
            (string-append intp
                           (if (string=? frac "") "" (string-append "." frac))
                           "e" (number->string exp))
            (if (string=? frac "")
                intp
                (string-append intp "." frac)))))

    ;; Round fraction string to p digits, half to even on an exact
    ;; tie (matching the SRFI examples).  Returns (carry? new-frac)
    ;; where new-frac has exactly p digits (#f when p is 0).
    (define (%round-frac frac p)
      (let* ((flen (string-length frac))
             (keep (string-append (substring frac 0 (min p flen))
                                  (make-string (- p (min p flen)) #\0)))
             (guard (if (> flen p) (string-ref frac p) #\0))
             (tail (if (> flen (+ p 1))
                       (substring frac (+ p 1) flen)
                       "")))
        (if (%round-up? keep guard tail)
            (let ((inc (%str-add1-n keep)))
              (if (= (string-length inc) (+ p 1))
                  ;; overflow like 999 -> 1000: carry
                  (list #t (and (> p 0) (make-string p #\0)))
                  (list #f inc)))
            (list #f (and (> p 0) keep)))))

    ;; Half up, except an exact tie (guard 5 followed by all zeros)
    ;; rounds to even.
    (define (%round-up? keep guard tail)
      (cond ((char>? guard #\5) #t)
            ((char<? guard #\5) #f)
            ((not (%all-zero? tail)) #t)
            ((string=? keep "") #f)
            (else (odd? (- (char->integer
                            (string-ref keep (- (string-length keep) 1)))
                          (char->integer #\0))))))

    ;; Round kept significant digits; returns (carry? new-keep) where
    ;; overflow reports carry #t and new-keep #f.
    (define (%round-sig keep guard tail)
      (if (%round-up? keep guard tail)
          (let ((inc (%str-add1-n keep)))
            (if (= (string-length inc) (+ (string-length keep) 1))
                (list #t #f)
                (list #f inc)))
          (list #f keep)))

    ;; Add one to a digit string; the result may grow by one digit.
    (define (%str-add1-n s)
      (list->string
       (let ((len (string-length s)))
         (let loop ((i (- len 1)) (acc '()) (carry #t))
           (cond ((< i 0) (if carry (cons #\1 acc) acc))
                 (else
                  (let ((d (char->integer (string-ref s i))))
                    (if carry
                        (if (= d (char->integer #\9))
                            (loop (- i 1) (cons #\0 acc) #t)
                            (loop (- i 1)
                                  (cons (integer->char (+ d 1)) acc) #f))
                        (loop (- i 1)
                              (cons (string-ref s i) acc) #f)))))))))

    (define (%str-add1 s)
      (if (string=? s "") "1" (%str-add1-n s)))

    (define (%pad-right s n ch)
      (let ((len (string-length s)))
        (if (>= len n) (substring s 0 n)
            (string-append s (make-string (- n len) ch)))))

    ;; Exact decimal expansion of a non-integer exact rational,
    ;; rounded half to even at p digits (r is non-negative).
    (define (%ratio-decimal r p)
      (let* ((scale (expt 10 p))
             (num (* (numerator r) scale))
             (den (denominator r))
             (q0 (quotient num den))
             (rem (remainder num den))
             (up? (or (> (* 2 rem) den)
                      (and (= (* 2 rem) den) (odd? q0))))
             (q (+ q0 (if up? 1 0)))
             (intp (quotient q scale)))
        (if (= p 0)
            (number->string intp)
            (string-append (number->string intp) "."
                           (%pad-left (number->string (remainder q scale))
                                      p #\0)))))

    (define (%pad-left s n ch)
      (let ((len (string-length s)))
        (if (>= len n) s
            (string-append (make-string (- n len) ch) s))))

    ;; Insert separator every k digits: integer part from the right,
    ;; fraction part from the left.
    (define (%group-separator digits sep)
      (let ((ch (car sep))
            (k (if (and (pair? (cdr sep))
                        (integer? (cadr sep)) (exact? (cadr sep)))
                   (cadr sep) 3)))
        (let ((dpos (%str-index digits #\.)))
          (if dpos
              (string-append (%group-right (substring digits 0 dpos) ch k)
                             "."
                             (%group-left (substring digits (+ dpos 1)
                                                     (string-length digits))
                                          ch k))
              (%group-right digits ch k)))))

    (define (%group-right s ch k)
      (let ((len (string-length s)))
        (let loop ((i len) (acc '()) (first? #t))
          (if (<= i 0)
              (list->string acc)
              (let ((start (max 0 (- i k))))
                (loop start
                      (append (string->list (substring s start i))
                              (if first? acc (cons ch acc)))
                      #f))))))

    (define (%group-left s ch k)
      (let ((len (string-length s)))
        (let loop ((i 0) (acc '()))
          (if (>= i len)
              (list->string acc)
              (let ((end (min len (+ i k))))
                (loop end
                      (append acc
                              (string->list (substring s i end))
                              (if (< end len) (list ch) '()))))))))

    (define (%format-complex obj precision sign? separator)
      (let* ((rp (real-part obj)) (ip (imag-part obj))
             (p (and precision (exact (truncate (abs precision)))))
             (fmt (lambda (x)
                    (let* ((neg? (negative? x))
                           (mag (if neg? (- x) x))
                           (digits (%decimal-digits mag p (and separator #t))))
                      (if separator
                          (%group-separator digits separator)
                          digits))))
             (rs (fmt rp))
             (is (fmt ip))
             (rneg? (negative? rp))
             (ineg? (negative? ip)))
        (string-append (if rneg? "-" (if sign? "+" ""))
                       rs
                       (if ineg? "-" "+")
                       is "i"))))
