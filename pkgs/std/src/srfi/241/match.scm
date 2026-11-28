;;; SRFI 241: Match: simple pattern-matching syntax to express catamorphisms on Scheme data.
;;;
;;; A port of the reference implementation by Marc Nieper-Wißkirchen (MIT license). `match`
;;; is a syntax-case transformer that compiles each clause into nested tests in continuation
;;; style: every subpattern yields a matcher, the pattern variables it binds (each with its
;;; ellipsis depth) and its catamorphisms. A subpattern followed by an ellipsis is matched by a
;;; loop over the list elements that accumulates one list per pattern variable, so compound
;;; and nested subpatterns under ellipses bind lists of lists. The whole `match` expression is a
;;; named `let`, and a catamorphism without an operator calls that loop, so it re-runs the same
;;; match on the subpart. Catamorphisms under ellipses are mapped at their depth. Bodies and
;;; guards see `quasiquote` rebound to the ellipsis-aware one of `(srfi 241 match quasiquote)`.
;;;
;;; A pattern variable that appears twice in a pattern is accepted, as in the reference
;;; implementation, and both occurrences must match `equal?` values.
;;;
;;; Deviations from the specification: none known.
(library (srfi 241 match)
  (export match unquote unquote-splicing ... _ -> guard)
  (import (rnrs)
          (rename (only (srfi 241 match quasiquote) quasiquote)
                  (quasiquote %ellipsis-quasiquote)))

  (define-syntax ->
    (lambda (x)
      (syntax-violation '-> "misplaced auxiliary keyword" x)))

  ;; Runtime helpers referenced by the expansion of `match`.

  ;; Number of pairs in the chain OBJ, or #f when it is circular.
  (define (%length+ x)
    (let f ((x x) (y x) (n 0))
      (if (pair? x)
          (let ((x (cdr x)) (n (fx+ n 1)))
            (if (pair? x)
                (let ((x (cdr x)) (y (cdr y)) (n (fx+ n 1)))
                  (and (not (eq? x y)) (f x y n)))
                n))
          n)))

  ;; The first K elements of LS as a fresh list, and the rest of LS.
  (define (%split-at ls k)
    (let f ((ls ls) (k k))
      (if (fxzero? k)
          (values '() ls)
          (let-values (((ls1 ls2) (f (cdr ls) (fx- k 1))))
            (values (cons (car ls) ls1) ls2)))))

  ;; Calls SUCC with the list of all but the last K pairs of OBJ and the remaining tail, or
  ;; calls FAIL when OBJ has fewer than K pairs or is circular.
  (define (%split obj k succ fail)
    (let ((n (%length+ obj)))
      (if (and n (fx<=? k n))
          (call-with-values (lambda () (%split-at obj (fx- n k))) succ)
          (fail))))

  (define-syntax match
    (lambda (stx)
      (define who 'match)
      ;; Pattern variable: #(identifier expression level). Cata binding:
      ;; #(operator-expression value-identifiers identifier).
      (define (make-pattern-variable id expr level) (vector id expr level))
      (define (pattern-variable-identifier p) (vector-ref p 0))
      (define (pattern-variable-identifier-set! p id) (vector-set! p 0 id))
      (define (pattern-variable-expression p) (vector-ref p 1))
      (define (pattern-variable-level p) (vector-ref p 2))
      (define (make-cata-binding proc ids id) (vector proc ids id))
      (define (cata-binding-proc-expr c) (vector-ref c 0))
      (define (cata-binding-value-id* c) (vector-ref c 1))
      (define (cata-binding-identifier c) (vector-ref c 2))
      (define (ellipsis? x)
        (and (identifier? x) (free-identifier=? x #'(... ...))))
      (define (make-identifier-hashtable)
        (make-hashtable (lambda (id) (symbol-hash (syntax->datum id))) bound-identifier=?))
      ;; Renames repeated pattern variables and returns equality tests between the copies.
      (define (pattern-variable-guards pvars)
        (define ht (make-identifier-hashtable))
        (fold-left
         (lambda (guards pvar)
           (let ((id (pattern-variable-identifier pvar)))
             (cond
              ((hashtable-ref ht id #f)
               (with-syntax ((id id)
                             ((new-id) (generate-temporaries '(id)))
                             (guards guards))
                 (pattern-variable-identifier-set! pvar #'new-id)
                 #'((equal? id new-id) . guards)))
              (else
               (hashtable-set! ht id #t)
               guards))))
         '() pvars))
      (define (check-cata-bindings pvars catas)
        (define ht (make-identifier-hashtable))
        (for-each (lambda (pvar) (hashtable-set! ht (pattern-variable-identifier pvar) 'pvar))
                  pvars)
        (for-each
         (lambda (cata)
           (for-each
            (lambda (id)
              (when (hashtable-ref ht id #f)
                (syntax-violation who "repeated cata variable in match clause" stx id))
              (hashtable-set! ht id 'cata))
            (cata-binding-value-id* cata)))
         catas))
      (define (parse-clause cl)
        (syntax-case cl (guard)
          ((pat (guard guard-expr ...) e1 e2 ...)
           (values #'pat #'(and guard-expr ...) #'(e1 e2 ...)))
          ((pat e1 e2 ...)
           (values #'pat #'#t #'(e1 e2 ...)))
          (_ (syntax-violation who "ill-formed match clause" stx cl))))
      ;; Returns a matcher (a procedure from a success-continuation generator to an
      ;; expression), the pattern variables, and the cata bindings of PAT matched against the
      ;; value of the identifier EXPR. A failing test calls `fail`.
      (define (gen-matcher expr pat)
        (syntax-case pat (-> unquote)
          ((unquote (f -> y ...))
           (for-all identifier? #'(y ...))
           (with-syntax (((x) (generate-temporaries '(x))))
             (values (lambda (k) (k))
                     (list (make-pattern-variable #'x expr 0))
                     (list (make-cata-binding #'f #'(y ...) #'x)))))
          ((unquote (y ...))
           (for-all identifier? #'(y ...))
           (with-syntax (((x) (generate-temporaries '(x))))
             (values (lambda (k) (k))
                     (list (make-pattern-variable #'x expr 0))
                     (list (make-cata-binding #'loop #'(y ...) #'x)))))
          ((pat1 ell pat2 ... unquote e)
           (ellipsis? #'ell)
           (gen-ellipsis-matcher expr #'pat1 #'(pat2 ...) #'(unquote e)))
          ((pat1 ell pat2 ... . pat3)
           (ellipsis? #'ell)
           (gen-ellipsis-matcher expr #'pat1 #'(pat2 ...) #'pat3))
          (#(x ...)
           (with-syntax (((e) (generate-temporaries '(e))))
             (let-values (((mat pvars catas) (gen-matcher #'e #'(x ...))))
               (values
                (lambda (k)
                  #`(if (vector? #,expr)
                        (let ((e (vector->list #,expr)))
                          #,(mat k))
                        (fail)))
                pvars catas))))
          ((unquote x)
           (identifier? #'x)
           (cond
            ((free-identifier=? #'x #'_)
             (values (lambda (k) (k)) '() '()))
            ((or (ellipsis? #'x) (free-identifier=? #'x #'unquote))
             (syntax-violation who "invalid pattern variable" stx #'x))
            (else
             (values (lambda (k) (k)) (list (make-pattern-variable #'x expr 0)) '()))))
          (unquote
           (syntax-violation who "ill-formed match pattern" stx pat))
          ((unquote . _)
           (syntax-violation who "ill-formed match pattern" stx pat))
          ((ell . _)
           (ellipsis? #'ell)
           (syntax-violation who "misplaced ellipsis in match pattern" stx pat))
          ((pat1 . pat2)
           (with-syntax (((e1 e2) (generate-temporaries '(e1 e2))))
             (let*-values (((mat1 pvars1 catas1) (gen-matcher #'e1 #'pat1))
                           ((mat2 pvars2 catas2) (gen-matcher #'e2 #'pat2)))
               (values
                (lambda (k)
                  #`(if (pair? #,expr)
                        (let ((e1 (car #,expr))
                              (e2 (cdr #,expr)))
                          #,(mat1 (lambda () (mat2 k))))
                        (fail)))
                (append pvars1 pvars2)
                (append catas1 catas2)))))
          (ell
           (ellipsis? #'ell)
           (syntax-violation who "misplaced ellipsis in match pattern" stx pat))
          (_
           (values
            (lambda (k)
              #`(if (equal? #,expr '#,pat)
                    #,(k)
                    (fail)))
            '() '()))))
      ;; (pat1 <ellipsis> pat2 ... . pat3): split off the last (length pat2*) elements, map
      ;; pat1 over the front and match the rest against (pat2 ... . pat3).
      (define (gen-ellipsis-matcher expr pat1 pat2* pat3)
        (with-syntax (((e1 e2) (generate-temporaries '(e1 e2))))
          (let*-values (((mat1 pvars1 catas1) (gen-map #'e1 pat1))
                        ((mat2 pvars2 catas2) (gen-matcher* #'e2 (append pat2* pat3))))
            (values
             (lambda (k)
               #`(%split #,expr
                         #,(length pat2*)
                         (lambda (e1 e2)
                           #,(mat1 (lambda () (mat2 k))))
                         fail))
             (append pvars1 pvars2)
             (append catas1 catas2)))))
      ;; Matches the elements after an ellipsis; the list is known to be long enough.
      (define (gen-matcher* expr pat*)
        (syntax-case pat* (unquote)
          (()
           (values (lambda (k) #`(if (null? #,expr) #,(k) (fail))) '() '()))
          ((unquote x)
           (gen-matcher expr pat*))
          ((pat . pat*)
           (with-syntax (((e1 e2) (generate-temporaries '(e1 e2))))
             (let*-values (((mat1 pvars1 catas1) (gen-matcher #'e1 #'pat))
                           ((mat2 pvars2 catas2) (gen-matcher* #'e2 #'pat*)))
               (values
                (lambda (k)
                  #`(let ((e1 (car #,expr))
                          (e2 (cdr #,expr)))
                      #,(mat1 (lambda () (mat2 k)))))
                (append pvars1 pvars2)
                (append catas1 catas2)))))
          (_ (gen-matcher expr pat*))))
      ;; Matches PAT against each element of the proper list EXPR, collecting one list per
      ;; pattern variable; each variable's depth goes up by one.
      (define (gen-map expr pat)
        (with-syntax (((e1 e2 f) (generate-temporaries '(e1 e2 f))))
          (let-values (((mat ipvars catas) (gen-matcher #'e1 pat)))
            (with-syntax (((u ...) (generate-temporaries ipvars))
                          ((v ...) (map pattern-variable-expression ipvars)))
              (values
               (lambda (k)
                 #`(let f ((e2 (reverse #,expr)) (u '()) ...)
                     (if (null? e2)
                         #,(k)
                         (let ((e1 (car e2)))
                           #,(mat (lambda () #'(f (cdr e2) (cons v u) ...)))))))
               (map (lambda (id pvar)
                      (make-pattern-variable (pattern-variable-identifier pvar)
                                             id
                                             (fx+ (pattern-variable-level pvar) 1)))
                    #'(u ...) ipvars)
               catas)))))
      ;; Applies the cata procedure PROC-EXPR to the value of E, mapping it N levels deep, and
      ;; returns the values for the identifiers Y* (lists of the results when N > 0).
      (define (gen-map-values proc-expr y* e n)
        (let f ((n n))
          (if (fxzero? n)
              #`(#,proc-expr #,e)
              (with-syntax (((tmps ...) (generate-temporaries y*))
                            ((tmp ...) (generate-temporaries y*))
                            (e e))
                #`(let f ((e* (reverse e)) (tmps '()) ...)
                    (if (null? e*)
                        (values tmps ...)
                        (let ((e (car e*)) (e* (cdr e*)))
                          (let-values (((tmp ...) #,(f (fx- n 1))))
                            (f e* (cons tmp tmps) ...)))))))))
      ;; Wraps BODY* so that `quasiquote`, as written by the user, is the ellipsis-aware one.
      (define (extend-backquote k body*)
        (with-syntax ((qq (datum->syntax k 'quasiquote))
                      ((body ...) body*))
          #'(letrec-syntax ((qq (syntax-rules ()
                                  ((_ tmpl) (%ellipsis-quasiquote tmpl qq)))))
              body ...)))
      (define (gen-clause k cl)
        (let*-values (((pat guard-expr body) (parse-clause cl))
                      ((matcher pvars catas) (gen-matcher #'e pat)))
          (define pvar-guards (pattern-variable-guards pvars))
          (check-cata-bindings pvars catas)
          (with-syntax (((x ...) (map pattern-variable-identifier pvars))
                        ((u ...) (map pattern-variable-expression pvars))
                        ((f ...) (map cata-binding-proc-expr catas))
                        (((y ...) ...) (map cata-binding-value-id* catas))
                        ((z ...) (map cata-binding-identifier catas))
                        ((tmp ...) (generate-temporaries catas)))
            (with-syntax (((e ...)
                           (map (lambda (tmp y* z)
                                  (let ((n (exists
                                            (lambda (pvar)
                                              (and (bound-identifier=? (pattern-variable-identifier pvar) z)
                                                   (pattern-variable-level pvar)))
                                            pvars)))
                                    (gen-map-values tmp y* z n)))
                                #'(tmp ...) #'((y ...) ...) #'(z ...)))
                          (guard-expr (extend-backquote k (list guard-expr)))
                          (body (extend-backquote k body)))
              (matcher
               (lambda ()
                 #`(let ((x u) ...)
                     (if (and #,@pvar-guards guard-expr)
                         (let ((tmp f) ...)
                           (let-values (((y ...) e) ...)
                             body))
                         (fail)))))))))
      (define (gen-match k cl*)
        (fold-right
         (lambda (cl rest)
           #`(let ((fail (lambda () #,rest)))
               #,(gen-clause k cl)))
         #'(assertion-violation 'match "expression does not match" e)
         cl*))
      (syntax-case stx ()
        ((k expr cl ...)
         #`(let loop ((e expr))
             #,(gen-match #'k #'(cl ...))))))))
