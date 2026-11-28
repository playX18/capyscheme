;;; SRFI 175: ASCII character library.
;;;
;;; Every procedure takes a character or an exact integer codepoint. A character is turned into
;;; its codepoint with `char->integer` and all class tests are `fx` comparisons on fixnums, so
;;; no generic arithmetic is used. Procedures that return a character or codepoint keep the
;;; argument's type. The library has no rest-argument or closure-allocating hot paths.
;;;
;;; Deviations from the specification: none known.
(library (srfi 175)
  (export ascii-codepoint? ascii-bytevector? ascii-char? ascii-string?
          ascii-control? ascii-non-control? ascii-space-or-tab?
          ascii-other-graphic? ascii-alphanumeric? ascii-alphabetic?
          ascii-numeric? ascii-whitespace? ascii-upper-case? ascii-lower-case?
          ascii-ci=? ascii-ci<? ascii-ci>? ascii-ci<=? ascii-ci>=?
          ascii-string-ci=? ascii-string-ci<? ascii-string-ci>?
          ascii-string-ci<=? ascii-string-ci>=?
          ascii-upcase ascii-downcase
          ascii-control->graphic ascii-graphic->control ascii-mirror-bracket
          ascii-nth-digit ascii-nth-upper-case ascii-nth-lower-case
          ascii-digit-value ascii-upper-case-value ascii-lower-case-value)
  (import (rnrs))

  ;; The codepoint of a character or fixnum argument, or #f for anything else.
  (define (codepoint x)
    (cond ((char? x) (char->integer x))
          ((fixnum? x) x)
          (else #f)))

  ;; Rebuilds an object of the same type as X (a character or an integer) from codepoint C.
  (define (same-type x c)
    (if (char? x) (integer->char c) c))

  (define (ascii-codepoint? obj)
    (and (fixnum? obj) (fx<=? 0 obj) (fx<=? obj 127)))

  (define (ascii-bytevector? obj)
    (and (bytevector? obj)
         (let ((n (bytevector-length obj)))
           (let loop ((i 0))
             (or (fx=? i n)
                 (and (fx<=? (bytevector-u8-ref obj i) 127)
                      (loop (fx+ i 1))))))))

  (define (ascii-char? obj)
    (and (char? obj) (fx<=? (char->integer obj) 127)))

  (define (ascii-string? obj)
    (and (string? obj)
         (let ((n (string-length obj)))
           (let loop ((i 0))
             (or (fx=? i n)
                 (and (fx<=? (char->integer (string-ref obj i)) 127)
                      (loop (fx+ i 1))))))))

  ;; Class tests on a codepoint C in [0, 127]; X is the argument, either form.
  (define-syntax define-class
    (syntax-rules ()
      ((_ name (c) test)
       (define (name x)
         (let ((c (codepoint x)))
           (and c (fx<=? 0 c) (fx<=? c 127) test #t))))))

  (define-class ascii-control? (c) (or (fx<=? c 31) (fx=? c 127)))
  (define-class ascii-non-control? (c) (and (fx<=? 32 c) (fx<=? c 126)))
  (define-class ascii-space-or-tab? (c) (or (fx=? c 9) (fx=? c 32)))
  (define-class ascii-other-graphic? (c)
    (or (and (fx<=? 33 c) (fx<=? c 47))
        (and (fx<=? 58 c) (fx<=? c 64))
        (and (fx<=? 91 c) (fx<=? c 96))
        (and (fx<=? 123 c) (fx<=? c 126))))
  (define-class ascii-alphanumeric? (c)
    (or (and (fx<=? 48 c) (fx<=? c 57))
        (and (fx<=? 65 c) (fx<=? c 90))
        (and (fx<=? 97 c) (fx<=? c 122))))
  (define-class ascii-alphabetic? (c)
    (or (and (fx<=? 65 c) (fx<=? c 90))
        (and (fx<=? 97 c) (fx<=? c 122))))
  (define-class ascii-numeric? (c) (and (fx<=? 48 c) (fx<=? c 57)))
  (define-class ascii-whitespace? (c) (or (fx=? c 32) (and (fx<=? 9 c) (fx<=? c 13))))
  (define-class ascii-upper-case? (c) (and (fx<=? 65 c) (fx<=? c 90)))
  (define-class ascii-lower-case? (c) (and (fx<=? 97 c) (fx<=? c 122)))

  ;; Case folding: upper-case ASCII letters map to lower case, nothing else changes.
  (define (fold c)
    (if (and (fx<=? 65 c) (fx<=? c 90)) (fx+ c 32) c))

  (define (ci-code x) (fold (codepoint x)))

  (define (ascii-ci=? a b) (fx=? (ci-code a) (ci-code b)))
  (define (ascii-ci<? a b) (fx<? (ci-code a) (ci-code b)))
  (define (ascii-ci>? a b) (fx>? (ci-code a) (ci-code b)))
  (define (ascii-ci<=? a b) (fx<=? (ci-code a) (ci-code b)))
  (define (ascii-ci>=? a b) (fx>=? (ci-code a) (ci-code b)))

  ;; Three-way comparison of two strings, case-folded: -1, 0 or 1.
  (define (string-ci-compare s1 s2)
    (let ((n1 (string-length s1)) (n2 (string-length s2)))
      (let loop ((i 0))
        (cond ((and (fx=? i n1) (fx=? i n2)) 0)
              ((fx=? i n1) -1)
              ((fx=? i n2) 1)
              (else
               (let ((c1 (fold (char->integer (string-ref s1 i))))
                     (c2 (fold (char->integer (string-ref s2 i)))))
                 (cond ((fx<? c1 c2) -1)
                       ((fx<? c2 c1) 1)
                       (else (loop (fx+ i 1))))))))))

  (define (ascii-string-ci=? s1 s2) (fx=? (string-ci-compare s1 s2) 0))
  (define (ascii-string-ci<? s1 s2) (fx<? (string-ci-compare s1 s2) 0))
  (define (ascii-string-ci>? s1 s2) (fx>? (string-ci-compare s1 s2) 0))
  (define (ascii-string-ci<=? s1 s2) (fx<=? (string-ci-compare s1 s2) 0))
  (define (ascii-string-ci>=? s1 s2) (fx>=? (string-ci-compare s1 s2) 0))

  (define (ascii-upcase x)
    (let ((c (codepoint x)))
      (if (and c (fx<=? 97 c) (fx<=? c 122))
          (same-type x (fx- c 32))
          x)))

  (define (ascii-downcase x)
    (let ((c (codepoint x)))
      (if (and c (fx<=? 65 c) (fx<=? c 90))
          (same-type x (fx+ c 32))
          x)))

  (define (ascii-control->graphic x)
    (let ((c (codepoint x)))
      (cond ((not c) #f)
            ((and (fx<=? 0 c) (fx<=? c 31)) (same-type x (fx+ c 64)))
            ((fx=? c 127) (same-type x 63))
            (else #f))))

  (define (ascii-graphic->control x)
    (let ((c (codepoint x)))
      (cond ((not c) #f)
            ((and (fx<=? 64 c) (fx<=? c 95)) (same-type x (fx- c 64)))
            ((fx=? c 63) (same-type x 127))
            (else #f))))

  (define (ascii-mirror-bracket x)
    (let ((c (codepoint x)))
      (cond ((not c) #f)
            ((fx=? c 40) (same-type x 41))
            ((fx=? c 41) (same-type x 40))
            ((fx=? c 91) (same-type x 93))
            ((fx=? c 93) (same-type x 91))
            ((fx=? c 123) (same-type x 125))
            ((fx=? c 125) (same-type x 123))
            ((fx=? c 60) (same-type x 62))
            ((fx=? c 62) (same-type x 60))
            (else #f))))

  (define (ascii-nth-digit n)
    (and (fixnum? n) (fx<=? 0 n) (fx<=? n 9) (integer->char (fx+ n 48))))

  ;; Index N counts from zero and wraps modulo 26.
  (define (ascii-nth-upper-case n)
    (and (exact-integer? n) (integer->char (fx+ (mod n 26) 65))))

  (define (ascii-nth-lower-case n)
    (and (exact-integer? n) (integer->char (fx+ (mod n 26) 97))))

  (define (ascii-digit-value x limit)
    (let ((c (codepoint x)))
      (and c (fx<=? 48 c) (fx<=? c 57) (fx<? (fx- c 48) limit) (fx- c 48))))

  (define (ascii-upper-case-value x offset limit)
    (let ((c (codepoint x)))
      (and c (fx<=? 65 c) (fx<=? c 90) (fx<? (fx- c 65) limit) (fx+ (fx- c 65) offset))))

  (define (ascii-lower-case-value x offset limit)
    (let ((c (codepoint x)))
      (and c (fx<=? 97 c) (fx<=? c 122) (fx<? (fx- c 97) limit) (fx+ (fx- c 97) offset)))))
