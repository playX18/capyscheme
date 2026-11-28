;;; SRFI 51: Handling rest list.
;;;
;;; rest-values is a plain procedure that spreads a rest list (with an optional caller and
;;; limit/default list) into multiple values. The arg-and/err-and families are macros that
;;; raise a condition-like value when a test fails. Errors are raised as (srfi-51-error ...)
;;; lists, not as R6RS conditions.
;;;
;;; Deviations from the specification:
;;; - Errors are raised as a list whose car is the symbol srfi-51-error, not as a condition.
;;; - Argument-checking failures are reported through that same list; the SRFI leaves the
;;;   error object unspecified.
(library (srfi 51)
  (export rest-values
          arg-and arg-ands err-and err-ands
          arg-or arg-ors err-or err-ors)
  (import (rnrs))

    (define (%fail51 . args) (raise (cons 'srfi-51-error args)))

    ;; (rest-values [caller] rest-list [limit default ...])
    ;; The caller is omitted when the first argument is a list; with
    ;; exactly two arguments a limit-like second argument selects the
    ;; (rest-list limit) form, otherwise (caller rest-list).
    (define rest-values
      (lambda args
        (cond ((null? args)
               (%fail51 'too-few-arguments))
              ((null? (cdr args))
               (if (list? (car args))
                   (apply values (car args))
                   (%fail51 'bad-rest-list (car args))))
              ((null? (cddr args))
               (let ((a (car args)) (b (cadr args)))
                 (cond ((and (list? a) (%limit-like? b))
                        (%dispatch #f a b '()))
                       ((list? b)
                        (apply values b))
                       (else (%fail51 'bad-arguments a b)))))
              ((list? (car args))
               (%dispatch #f (car args) (cadr args) (cddr args)))
              (else
               (%dispatch (car args)
                          (car (cdr args))
                          (car (cdr (cdr args)))
                          (cdr (cdr (cdr args))))))))

    (define (%limit-like? x)
      (or (eq? x '+) (eq? x '-) (boolean? x)
          (and (integer? x) (exact? x))))

    (define (%dispatch caller rest-list limit defaults)
      (if (not (list? rest-list))
          (%fail51 'bad-rest-list rest-list caller)
          (apply values
                 (cond ((and (integer? limit) (exact? limit) (>= limit 0))
                        (%mode1 caller rest-list limit defaults))
                       ((eq? limit '+)
                        (%mode1 caller rest-list #f defaults))
                       ((or (eq? limit '-)
                            (and (integer? limit) (exact? limit) (< limit 0)))
                        (%mode2 caller rest-list
                                (if (eq? limit '-) #f (abs limit))
                                defaults))
                       ((boolean? limit)
                        (%mode3 caller rest-list limit defaults))
                       (else
                        (%fail51 'bad-optional-argument limit caller))))))

    ;; Mode 1: check each rest element against the corresponding default.
    ;; A default is a list of acceptable values or a pair whose cdr is
    ;; a predicate.  Missing elements are filled with the car of the
    ;; remaining defaults.  Extra rest elements are kept when there is
    ;; no limit or the whole rest list fits in the limit.
    (define (%mode1 caller rest-list maxlen defaults)
      (let ((total (length rest-list)))
        (when (and maxlen (> total maxlen))
          (%fail51 'too-many-arguments rest-list caller))
        (let loop ((rs rest-list) (ds defaults) (out '()))
          (cond ((null? rs)
                 (append (reverse out)
                         (map (lambda (d)
                                (if (pair? d)
                                    (car d)
                                    (%fail51 'bad-default d caller)))
                              ds)))
                ((null? ds)
                 (append (reverse out) rs))
                (else
                 (let ((r (car rs)) (d (car ds)))
                   (cond ((and (pair? d) (not (list? d)))
                          (if ((cdr d) r)
                              (loop (cdr rs) (cdr ds) (cons r out))
                              (%fail51 'incorrect-argument r caller)))
                         ((list? d)
                          (if (member r d)
                              (loop (cdr rs) (cdr ds) (cons r out))
                              (%fail51 'unmatched-argument r caller)))
                         (else
                          (%fail51 'bad-default d caller)))))))))

    ;; Mode 2: no checking; missing elements are filled with the
    ;; default values themselves.
    (define (%mode2 caller rest-list maxlen defaults)
      (let ((total (length rest-list)))
        (when (and maxlen (> total maxlen))
          (%fail51 'too-many-arguments rest-list caller))
        (when (and maxlen (> (length defaults) maxlen))
          (%fail51 'too-many-defaults defaults caller))
        (let loop ((rs rest-list) (ds defaults) (out '()) (n 0))
          (cond ((null? rs)
                 (append (reverse out)
                         (let fill ((ds (%drop n ds)) (n n) (acc '()))
                           (cond ((null? ds) (reverse acc))
                                 ((and maxlen (>= n maxlen)) (reverse acc))
                                 (else (fill (cdr ds) (+ n 1)
                                             (cons (car ds) acc)))))))
                (else (loop (cdr rs) ds (cons (car rs) out) (+ n 1)))))))

    ;; Drop the first n elements of list xs (at most its length).
    (define (%drop n xs)
      (if (or (<= n 0) (null? xs))
          xs
          (%drop (- n 1) (cdr xs))))

    ;; Mode 3: for each default, take the first matching rest element
    ;; (removed from the remaining list); otherwise the default's car.
    ;; Leftover rest elements are an error for #t, kept for #f.
    (define (%mode3 caller rest-list keep? defaults)
      (let loop ((ds defaults) (rs rest-list) (out '()))
        (if (null? ds)
            (append (reverse out)
                    (cond ((null? rs) '())
                          (keep? (%fail51 'bad-argument rs caller))
                          (else rs)))
            (let ((d (car ds)))
              (cond ((and (pair? d) (not (list? d)))
                     (let find ((xs rs) (before '()))
                       (cond ((null? xs)
                              (loop (cdr ds) rs (cons (car d) out)))
                             (((cdr d) (car xs))
                              (loop (cdr ds)
                                    (append (reverse before) (cdr xs))
                                    (cons (car xs) out)))
                             (else (find (cdr xs)
                                         (cons (car xs) before))))))
                    ((not (list? d))
                     (%fail51 'bad-default d caller))
                    (else
                     (let find ((elems d))
                       (cond ((null? elems)
                              (loop (cdr ds) rs (cons (car d) out)))
                             ((member (car elems) rs)
                              (loop (cdr ds)
                                    (%remove-one (car elems) rs)
                                    (cons (car elems) out)))
                             (else (find (cdr elems)))))))))))

    ;; Remove the first occurrence of x from list rs (x is present).
    (define (%remove-one x rs)
      (cond ((null? rs) '())
            ((equal? (car rs) x) (cdr rs))
            (else (cons (car rs) (%remove-one x (cdr rs))))))

    ;; Checking conditionals.  A form whose second element is a list
    ;; is caller-less (variable followed by expressions); otherwise
    ;; the first element is the caller.  A two-element form is always
    ;; caller-less.
    (define-syntax arg-and
      (syntax-rules ()
        ((arg-and var e) (arg-and #f var e))
        ((arg-and var (e1 ...) e2 ...)
         (%arg-and-chain #f var ((e1 ...) e2 ...)))
        ((arg-and caller var e ...)
         (%arg-and-chain caller var (e ...)))))

    (define-syntax %arg-and-chain
      (syntax-rules ()
        ((%arg-and-chain caller var ())
         #t)
        ((%arg-and-chain caller var (e1 e2 ...))
         (let ((t e1))
           (if t
               (%arg-and-chain caller var (e2 ...))
               (%fail51 'incorrect-argument t 'var 'e1 caller))))))

    (define-syntax arg-ands
      (syntax-rules (common)
        ((arg-ands (v e ...) ...)
         (begin (arg-and v e ...) ...))
        ((arg-ands common caller (v e ...) ...)
         (begin (arg-and caller v e ...) ...))
        ((arg-ands (c v e ...) ...)
         (begin (arg-and c v e ...) ...))
        ((arg-ands common caller (c v e ...) ...)
         (begin (arg-and (or c caller) v e ...) ...))))

    (define-syntax err-and
      (syntax-rules ()
        ((err-and caller) #t)
        ((err-and caller e1)
         (let ((t e1))
           (if t t (%fail51 'false-expression 'e1 caller))))
        ((err-and caller e1 e2 e3 ...)
         (let ((t e1))
           (if t
               (err-and caller e2 e3 ...)
               (%fail51 'false-expression 'e1 caller))))))

    (define-syntax err-ands
      (syntax-rules ()
        ((err-ands (caller e ...) ...)
         (begin (err-and caller e ...) ...))))

    (define-syntax arg-or
      (syntax-rules ()
        ((arg-or var e) (arg-or #f var e))
        ((arg-or var (e1 ...) e2 ...)
         (%arg-or-chain #f var ((e1 ...) e2 ...)))
        ((arg-or caller var e ...)
         (%arg-or-chain caller var (e ...)))))

    (define-syntax %arg-or-chain
      (syntax-rules ()
        ((%arg-or-chain caller var ())
         (%fail51 'incorrect-argument #f 'var '(or) caller))
        ((%arg-or-chain caller var (e1 e2 ...))
         (let ((t e1))
           (if t t (%arg-or-chain caller var (e2 ...)))))))

    (define-syntax arg-ors
      (syntax-rules (common)
        ((arg-ors (v e ...) ...)
         (begin (arg-or v e ...) ...))
        ((arg-ors common caller (v e ...) ...)
         (begin (arg-or caller v e ...) ...))
        ((arg-ors (c v e ...) ...)
         (begin (arg-or c v e ...) ...))
        ((arg-ors common caller (c v e ...) ...)
         (begin (arg-or (or c caller) v e ...) ...))))

    (define-syntax err-or
      (syntax-rules ()
        ((err-or caller) (%fail51 'false-expression '(or) caller))
        ((err-or caller e1)
         (let ((t e1))
           (if t t (%fail51 'false-expression 'e1 caller))))
        ((err-or caller e1 e2 e3 ...)
         (let ((t e1))
           (if t t (err-or caller e2 e3 ...))))))

    (define-syntax err-ors
      (syntax-rules ()
        ((err-ors (caller e ...) ...)
         (begin (err-or caller e ...) ...)))))
