;; What a type declaration says: the expander passes type forms as data and gets back the types
;; they denote, or the wrong part. ALIASES is a list of #(symbol name parameters body); BOUND lists
;; names bound to something else, taken as nominal. Results are (ok kind type details) or (error code message at).

(library (core types declarations)
  (export check-declaration check-alias check-annotation)
  (import (core) (capy) (core types lattice) (core types syntax))

  (define (attempt body)
    (call/cc
      (lambda (return)
        (cons 'ok (body (lambda (code message at) (return (list 'error code message at))))))))

  (define (alias-ref aliases sym)
    (let loop ([as aliases])
      (and (pair? as) (if (eq? (vector-ref (car as) 0) sym) (car as) (loop (cdr as))))))

  (define (alias-name entry) (vector-ref entry 1))
  (define (alias-parameters entry) (vector-ref entry 2))
  (define (alias-body entry) (vector-ref entry 3))

  ;; Aliases are replaced before the forms are parsed. STACK lists the aliases being replaced with the
  ;; DEPTH of the constructors they were met at: an alias inside itself is recursive and must be under
  ;; a constructor other than `or` and `and`. ENV maps the alias parameters to forms, #f outside an alias.
  (define (replace-forms forms aliases fail env stack)
    (define (walk d env depth stack)
      (cond
        [(symbol? d)
          (let ([entry (alias-ref aliases d)])
            (if entry (apply-alias entry '() d env depth stack) d))]
        [(pair? d)
          (let ([head (car d)])
            (cond
              [(eq? head 'quote) (variable d env)]
              [(eq? head 'singleton) d]
              [(and (symbol? head) (not (arrow-form? d)) (alias-ref aliases head))
                => (lambda (entry) (apply-alias entry (cdr d) d env depth stack))]
              [else
                (let ([depth (if (memq head '(or and not)) depth (+ depth 1))])
                  (walk-list d env depth stack))]))]
        [else d]))
    (define (walk-list d env depth stack)
      (cond
        [(pair? d)
          (let ([head (walk (car d) env depth stack)] [tail (walk-list (cdr d) env depth stack)])
            (if (and (eq? head (car d)) (eq? tail (cdr d))) d (cons head tail)))]
        [else d]))
    (define (variable d env)
      (cond
        [(not env) d]
        [(and (pair? (cdr d)) (assq (cadr d) env)) => cdr]
        [else (fail 'type/malformed "a type variable that is not a parameter of its alias" d)]))
    (define (apply-alias entry args use env depth stack)
      (cond
        [(not (alias-parameters entry))
          (fail 'type/malformed "an alias that has malformed parameters" use)]
        [(not (= (length args) (length (alias-parameters entry))))
          (fail 'type/malformed
            (string-append "the alias `" (symbol->string (alias-name entry)) "` takes "
              (number->string (length (alias-parameters entry))) " arguments")
            use)]
        [(assq entry stack)
          => (lambda (open)
              (if (> depth (cdr open))
                (vector-ref entry 0)
                (fail 'type/recursive "an alias that stands for itself without a constructor" use)))]
        [else
          (let ([args (map (lambda (a) (walk a env depth stack)) args)])
            (walk (alias-body entry) (map cons (alias-parameters entry) args) depth
              (cons (cons entry depth) stack)))]))
    (walk-list forms env 0 stack))

  (define (arrow-form? d)
    (let loop ([d d])
      (and (pair? d) (or (eq? (car d) '->) (loop (cdr d))))))

  (define (resolver aliases bound)
    (lambda (name args)
      (cond
        [(alias-ref aliases name)
          => (lambda (entry) (nominal-type (make-nominal (alias-name entry) #f #f #f)))]
        [(memq name bound) (nominal-type (make-nominal name #f #f #f))]
        [else #f])))

  (define (parse forms aliases bound fail)
    (parse-replaced (replace-forms forms aliases fail #f '()) aliases bound fail))

  (define (parse-replaced forms aliases bound fail)
    (let ([t (parse-type-forms forms (resolver aliases bound))])
      (if (type-error? t)
        (let ([message (type-error-message t)] [at (type-error-form t)])
          (if (string=? message "unknown type")
            (fail 'type/unknown (string-append "unknown type `" (symbol->string at) "`") at)
            (fail 'type/malformed message at)))
        t)))

  (define (parse-one form aliases bound fail)
    (parse (list form) aliases bound fail))

  ;; The name of a field or slot, which the expander may have taken for an alias.
  (define (member-name name aliases)
    (let ([entry (and (symbol? name) (alias-ref aliases name))])
      (if entry (alias-name entry) name)))

  (define (members members aliases bound fail)
    (map (lambda (m)
           (if (and (list? m) (= (length m) 2) (symbol? (car m)))
             (cons (member-name (car m) aliases) (parse-one (cadr m) aliases bound fail))
             (fail 'type/malformed "a member is (name type)" m)))
      members))

  (define (refinement-position forms)
    (let loop ([fs forms] [i 0])
      (cond
        [(null? fs) #f]
        [(and (pair? fs) (memq (car fs) '(#:is #:implies))) i]
        [else (loop (cdr fs) (+ i 1))])))

  (define (check-declaration forms aliases bound)
    (attempt
      (lambda (fail)
        (cond
          [(and (pair? forms) (memq (car forms) '(#:fields #:slots)))
            (list (if (eq? (car forms) '#:fields) 'fields 'slots) #f
              (members (cdr forms) aliases bound fail))]
          [(refinement-position forms)
            => (lambda (i)
                (let ([rest (list-tail forms i)])
                  (unless (and (= (length rest) 2) (pair? (cdr rest)))
                    (fail 'type/malformed "a refinement is #:is or #:implies and one type" rest))
                  (list 'declaration (parse (list-head forms i) aliases bound fail)
                    (list (cons (if (eq? (car rest) '#:is) 'is 'implies)
                            (parse-one (cadr rest) aliases bound fail))))))]
          [else (list 'declaration (parse forms aliases bound fail) '())]))))

  (define (check-annotation forms aliases bound)
    (attempt
      (lambda (fail)
        (list 'annotation (parse forms aliases bound fail) '()))))

  ;; The alias SYM stands for the type of its body, in which its parameters are type variables.
  (define (check-alias sym aliases bound)
    (attempt
      (lambda (fail)
        (let* ([entry (alias-ref aliases sym)]
               [params (alias-parameters entry)])
          (unless params
            (fail 'type/malformed "an alias that has malformed parameters" (alias-name entry)))
          (let loop ([ps params])
            (when (pair? ps)
              (when (memq (car ps) (cdr ps))
                (fail 'type/malformed "a parameter that is declared twice" (list 'quote (car ps))))
              (loop (cdr ps))))
          (let ([env (map (lambda (p) (cons p (list 'quote p))) params)])
            (list 'alias
              (parse-replaced
                (replace-forms (list (alias-body entry)) aliases fail env (list (cons entry 0)))
                aliases bound fail)
              (list (cons 'params params))))))))
)
