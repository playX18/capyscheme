;;; SRFI 89: Optional positional and named parameters.
;;;
;;; lambda* and define* take required and optional positional parameters, named (keyword)
;;; parameters, and a rest parameter. The transformer parses the formals at expansion time and
;;; builds self-contained code: only (scheme base) procedures appear in the expansion, and the
;;; temporaries are uninterned symbols. A keyword is a symbol ending in a colon, which is how
;;; Capy reads it. Keyword arguments are matched by name against the declared keywords.
;;;
;;; Deviations from the specification:
;;; - Keywords are the trailing-colon symbols of Capy's reader, not SRFI 88 keyword objects.

(define-library (srfi 89)
  (export lambda* define*)
  (import (scheme base))
  (begin
    (define-syntax lambda*
      (lambda (form)
        (define src (syntax->datum form))
        (define (%colon-keyword? x)
          (and (symbol? x)
               (let ((s (symbol->string x)))
                 (and (> (string-length s) 1)
                      (char=? (string-ref s (- (string-length s) 1)) #\:)))))
        (define (fail . args)
            (apply error 'lambda* args))
          (define (raise-datum . args)
            (list 'raise
                  (list 'cons (list 'quote 'srfi-89-error)
                        (cons 'list args))))
          ;; Parse entries: (req v), (opt v default),
          ;; (named kw v required? default).
          (define (parse entries named?)
            (cond ((null? entries)
                   '())
                  (else
                   (let ((e (car entries)) (more (cdr entries)))
                     (cond ((and (symbol? e)
                                 (not (%colon-keyword? e)))
                            (cons (list 'req e) (parse more named?)))
                           ((and (pair? e)
                                 (%colon-keyword? (car e))
                                 (pair? (cdr e))
                                 (symbol? (cadr e))
                                 (or (null? (cddr e))
                                     (and (pair? (cddr e))
                                          (null? (cdddr e)))))
                            (cons (list 'named (car e) (cadr e)
                                        (null? (cddr e))
                                        (if (null? (cddr e)) #f (caddr e)))
                                  (parse more #t)))
                           ((and (pair? e)
                                 (symbol? (car e))
                                 (not (%colon-keyword? (car e)))
                                 (pair? (cdr e))
                                 (null? (cddr e)))
                            (cons (list 'opt (car e) (cadr e))
                                  (parse more named?)))
                           (else (fail "bad formal" e)))))))
          ;; Split a formals datum into entries + rest variable.
          (define (split formals)
            (let loop ((fs formals) (acc '()))
              (cond ((null? fs) (list (reverse acc) #f))
                    ((symbol? fs) (list (reverse acc) fs))
                    ((not (pair? fs)) (fail "bad formals" formals))
                    (else (loop (cdr fs) (cons (car fs) acc))))))
          ;; Distinctness of variables and keywords.
          (define (check-distinct entries)
            (let ((vars (map (lambda (e)
                               (if (eq? (car e) 'named) (caddr e) (cadr e)))
                             entries))
                  (kws (map cadr
                            (let f ((es entries))
                              (cond ((null? es) '())
                                    ((eq? (caar es) 'named)
                                     (cons (car es) (f (cdr es))))
                                    (else (f (cdr es))))))))
              (let d ((xs vars))
                (if (not (null? xs))
                    (begin (if (memq (car xs) (cdr xs))
                               (fail "duplicate variable" (car xs)))
                           (d (cdr xs)))))
              (let d ((xs kws))
                (if (not (null? xs))
                    (begin (if (memq (car xs) (cdr xs))
                               (fail "duplicate keyword" (car xs)))
                           (d (cdr xs)))))))
          (define (select kind entries)
            (let f ((es entries))
              (cond ((null? es) '())
                    ((eq? (caar es) kind) (cons (car es) (f (cdr es))))
                    (else (f (cdr es))))))
          ;; --- datum builders (A... are datum expressions) ---
          (define (rest-tail rest-var body A)
            (cond (rest-var
                   (list 'let (list (list rest-var A))
                         (cons 'begin body)))
                  (else
                   (list 'if (list 'null? A)
                         (cons 'begin body)
                         (raise-datum "too many arguments" A)))))
          (define (scan-datum A keywords found-tmp rem-tmp scan-name)
            (list 'let scan-name
                  (list (list 'a A) (list 'f (list 'quote '())))
                  (list 'if (list 'null? 'a)
                        (list 'values 'f 'a)
                        (list 'let (list (list 'k (list 'car 'a)))
                              (list 'if
                                    (list 'let
                                          (list (list 's
                                                      (list 'and
                                                            (list 'symbol? 'k)
                                                            (list 'symbol->string 'k))))
                                          (list 'and 's
                                                (list '> (list 'string-length 's) 1)
                                                (list 'char=?
                                                      (list 'string-ref 's
                                                            (list '- (list 'string-length 's) 1))
                                                      #\:)))
                                    (list 'begin
                                          (list 'if (list 'null? (list 'cdr 'a))
                                                (raise-datum "keyword without value" 'k))
                                          (list 'if
                                                (list 'not
                                                      (cons 'memq
                                                            (cons 'k
                                                                  (cons (cons 'quote (cons keywords '()))
                                                                        '()))))
                                                (raise-datum "unknown keyword" 'k))
                                          (list 'if (list 'assq 'k 'f)
                                                (raise-datum "duplicate keyword" 'k))
                                          (list scan-name
                                                (list 'cddr 'a)
                                                (list 'cons
                                                      (list 'cons 'k (list 'cadr 'a))
                                                      'f)))
                                    (list 'values 'f 'a))))))
          (define (named-datum A nameds rest-var body tail-fn
                               found-tmp rem-tmp scan-name)
            (list 'call-with-values
                  (list 'lambda '() (scan-datum A (map cadr nameds)
                                                found-tmp rem-tmp scan-name))
                  (list 'lambda (list found-tmp rem-tmp)
                        (let loop ((ns nameds))
                          (cond ((null? ns)
                                 (tail-fn rem-tmp))
                                (else
                                 (let ((kw (cadr (car ns)))
                                       (v (car (cdr (cdr (car ns)))))
                                       (req? (car (cdr (cdr (cdr (car ns))))))
                                       (dflt (car (cdr (cdr (cdr (cdr (car ns))))))))
                                   (list 'let
                                         (list (list v
                                                     (list 'cond
                                                           (list (list 'assq
                                                                       (list 'quote kw)
                                                                       found-tmp)
                                                                 '=> 'cdr)
                                                           (list 'else
                                                                 (cond (req?
                                                                        (raise-datum "missing required argument"
                                                                                     (list 'quote kw)))
                                                                       (else dflt))))))
                                         (loop (cdr ns))))))))))
          (define (pos-datum reqs opts A tail-fn)
            (cond ((null? reqs)
                   (cond ((null? opts)
                          (tail-fn A))
                         (else
                          (let ((o (car opts)))
                            (list 'if (list 'null? A)
                                  (list 'let (list (list (cadr o) (caddr o)))
                                        (pos-datum '() (cdr opts) A tail-fn))
                                  (list 'let (list (list (cadr o) (list 'car A)))
                                        (pos-datum '() (cdr opts) (list 'cdr A)
                                                   tail-fn)))))))
                  (else
                   (let ((v (cadar reqs)))
                     (list 'if (list 'null? A)
                           (raise-datum "too few arguments" (list 'quote v))
                           (list 'let (list (list v (list 'car A)))
                                 (pos-datum (cdr reqs) opts (list 'cdr A)
                                            tail-fn)))))))
          ;; --- main ---
          (if (or (not (list? src)) (< (length src) 2))
              (fail "bad lambda* form" src))
          (let ((formals (cadr src)) (body (cddr src)))
            (if (null? body)
                (fail "missing body" src))
            (if (symbol? formals)
                (datum->syntax form (cons 'lambda (cdr src)))
                (let ((sp (split formals)))
                  (let ((raw (car sp)) (rest-var (cadr sp)))
                    (let ((entries (parse raw #f)))
                      (check-distinct entries)
                      (let ((named-first?
                             (and (pair? entries)
                                  (eq? (caar entries) 'named))))
                        (let ((reqs (select 'req entries))
                              (opts (select 'opt entries))
                              (nameds (select 'named entries))
                              (args-tmp (string->symbol "lambda*-args"))
                              (found-tmp (string->symbol "lambda*-found"))
                              (rem-tmp (string->symbol "lambda*-rest"))
                              (scan-name (string->symbol "lambda*-scan")))
                          (define (my-tail A)
                            (rest-tail rest-var body A))
                          (datum->syntax
                           form
                           (list 'lambda args-tmp
                                 (if (null? nameds)
                                     (pos-datum reqs opts args-tmp my-tail)
                                     (if named-first?
                                         (named-datum args-tmp nameds rest-var body
                                                      (lambda (A2)
                                                        (pos-datum reqs opts A2 my-tail))
                                                      found-tmp rem-tmp scan-name)
                                         (pos-datum reqs opts args-tmp
                                                    (lambda (A2)
                                                      (named-datum A2 nameds rest-var body
                                                                   my-tail
                                                                   found-tmp rem-tmp scan-name))
                                                    ))))))))))))))

    (define-syntax define*
      (syntax-rules ()
        ((define* (f . formals) body1 body2 ...)
         (define f (lambda* formals body1 body2 ...)))))))
