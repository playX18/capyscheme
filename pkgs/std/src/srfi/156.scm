;;; SRFI 156: Syntactic combiners for binary predicates.
;;;
;;; `is` and `isnt` are macros that rewrite the infix form into a call of the predicate. A
;;; chain such as `(is a < b <= c)` binds each interior operand to a temporary, so it is
;;; evaluated once. `_` is recognised by name: it is not exported, because exporting a binding
;;; for it would break programs that use `_` as an ordinary variable.
;;;
;;; Deviations from the specification:
;;; - `_` is not exported, so programs that expect `_` to be importable from this library
;;;   will not find it there.
(library (srfi 156)
  (export is isnt)
  (import (rnrs))
    (define (%uscore? s)
      (and (identifier? s) (eq? (syntax->datum s) '_)))

    (define (gentemp) (car (generate-temporaries '(t))))

    (define (stx-list->list s)
      (syntax-case s ()
        (() '())
        ((h . t) (cons #'h (stx-list->list #'t)))))

    ;; Substitute each top-level _ with a fresh variable.
    ;; Returns (values new-args vars), both lists of syntax objects.
    (define (%subst-underscores args)
      (let loop ((as args) (vars '()) (out '()))
        (cond ((null? as)
               (values (reverse out) (reverse vars)))
              ((%uscore? (car as))
               (let ((g (gentemp)))
                 (loop (cdr as) (cons g vars) (cons g out))))
              (else
               (loop (cdr as) vars (cons (car as) out))))))

    ;; Operands O[0..m-1], predicates P[0..k-1] (all syntax objects),
    ;; k = m or k = m-1. Builds the chained test with hygienic lets.
    (define (%take-n lst n)
      (if (or (zero? n) (null? lst))
          '()
          (cons (car lst) (%take-n (cdr lst) (- n 1)))))

    (define (%chain-syntax operands preds)
      (let ((m (length operands))
            (k (length preds)))
        (if (= k 1)
            ;; single predicate: (P O0 [O1])
            (if (= m 2)
                (with-syntax ((p (car preds))
                              (o0 (car operands))
                              (o1 (car (cdr operands))))
                  #'(p o0 o1))
                (with-syntax ((p (car preds))
                              (o0 (car operands)))
                  #'(p o0)))
            ;; k >= 2: bind the first k-1 of O[1..] to temps.
            (let* ((bound-operands (%take-n (cdr operands) (- k 1)))
                   (rest-operand (if (= m (+ k 1))
                                     (list-tail operands k)
                                     '()))
                   (temps (generate-temporaries bound-operands))
                   (tseq (cons (car operands) temps))
                   (tests
                    (let loop ((ps preds)
                               (ts tseq)
                               (acc '()))
                      (cond ((null? (cdr ps))
                             ;; last predicate
                             (reverse
                              (cons (if (null? rest-operand)
                                        (with-syntax ((p (car ps))
                                                      (t (car ts)))
                                          #'(p t))
                                        (with-syntax ((p (car ps))
                                                      (t (car ts))
                                                      (o (car rest-operand)))
                                          #'(p t o)))
                                    acc)))
                            (else
                             (loop (cdr ps)
                                   (cdr ts)
                                   (cons (with-syntax ((p (car ps))
                                                       (t1 (car ts))
                                                       (t2 (car (cdr ts))))
                                           #'(p t1 t2))
                                         acc)))))))
              (let build ((ts tests) (bs temps) (os bound-operands))
                (if (null? bs)
                    (car ts)
                    (with-syntax ((t (car ts))
                                  (b (car bs))
                                  (o (car os))
                                  (rest (build (cdr ts) (cdr bs) (cdr os))))
                      #'(let ((b o)) (and t rest)))))))))

    (define (%is-expand args-stx err-name wrap)
      (let ((args (stx-list->list args-stx)))
        (when (< (length args) 2)
          (syntax-violation err-name "need at least two arguments" args-stx))
        (let-values (((substituted vars) (%subst-underscores args)))
          (let ((ops2 '())
                (prs2 '()))
            (let loop ((os substituted) (i 0))
              (cond ((null? os))
                    ((even? i)
                     (set! ops2 (append ops2 (list (car os))))
                     (loop (cdr os) (+ i 1)))
                    (else
                     (set! prs2 (append prs2 (list (car os))))
                     (loop (cdr os) (+ i 1)))))
            (let ((core (wrap (%chain-syntax ops2 prs2))))
              (if (null? vars)
                  core
                  (with-syntax (((v ...) vars) (c core))
                    #'(lambda (v ...) c))))))))

    (define-syntax is
      (lambda (stx)
        (syntax-case stx ()
          ((_ . args)
           (%is-expand #'args 'is (lambda (c) c))))))

    (define-syntax isnt
      (lambda (stx)
        (syntax-case stx ()
          ((_ . args)
           (%is-expand #'args 'isnt
                       (lambda (c)
                         (with-syntax ((cc c))
                           #'(not cc)))))))))
