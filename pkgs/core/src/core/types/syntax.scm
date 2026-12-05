;; Surface syntax of types: parse into lattice values and print
;; back in the canonical form.

(library (core types syntax)
  (export
    parse-type parse-type-forms
    type-error? type-error-message type-error-form
    type->datum type->forms type->string)
  (import (core) (only (capy)
      exact-integer? keyword? print) (core types lattice))

  (define-record-type (type-error make-type-error type-error?)
    (fields message form))

  ;; `resolve` maps a name and its parsed arguments to a type, or #f when it is unknown.
  ;; Both entry points return a type or a type-error.

  (define (parse-type form resolve)
    (call/cc
      (lambda (return)
        (parse form (lambda (msg at) (return (make-type-error msg at))) resolve))))

  (define (parse-type-forms forms resolve)
    (call/cc
      (lambda (return)
        (let ([fail (lambda (msg at) (return (make-type-error msg at)))])
          (cond
            [(memq '-> forms) (parse-arrow forms fail resolve)]
            [(and (pair? forms) (null? (cdr forms))) (parse (car forms) fail resolve)]
            [else (fail "expected one type" forms)])))))

  (define (parse form fail resolve)
    (cond
      [(boolean? form) (base-type form)]
      [(or (exact-integer? form) (char? form) (string? form) (keyword? form))
        (literal-type form)]
      [(symbol? form) (parse-name form '() fail resolve)]
      [(and (pair? form) (list? form)) (parse-compound form fail resolve)]
      [else (fail "not a type" form)]))

  (define (parse-name name args fail resolve)
    (or (and (null? args) (base-type name))
      (and resolve (resolve name args))
      (fail "unknown type" name)))

  (define (parse-all forms fail resolve)
    (map (lambda (f) (parse f fail resolve)) forms))

  (define (parse-compound form fail resolve)
    (let ([head (car form)] [args (cdr form)])
      (define (arity n)
        (unless (= (length args) n) (fail "wrong number of arguments" form)))
      (define (shaped name n)
        (arity n)
        (shape-type name (parse-all args fail resolve)))
      (cond
        [(memq '-> form) (parse-arrow form fail resolve)]
        [else
          (case head
            [(or) (join-all (parse-all args fail resolve))]
            [(and) (meet-all (parse-all args fail resolve))]
            [(not) (arity 1) (parse-complement (parse (car args) fail resolve) form fail)]
            [(quote) (arity 1)
              (if (symbol? (car args)) (var-type (car args)) (fail "bad type variable" form))]
            [(singleton) (arity 1)
              (or (literal-type (car args)) (fail "not a literal" (car args)))]
            [(pair) (arity 2)
              (apply pair-type (parse-all args fail resolve))]
            [(listof) (arity 1) (listof-type (parse (car args) fail resolve))]
            [(list) (let loop ([ts (parse-all args fail resolve)])
                      (if (null? ts)
                        (base-type 'null)
                        (pair-type (car ts) (loop (cdr ts)))))]
            [(vectorof) (shaped 'vector 1)]
            [(boxof) (shaped 'box 1)]
            [(hashtable) (shaped 'hashtable 2)]
            [(promise) (shaped 'promise 1)]
            [(stream) (shaped 'stream 1)]
            [(parameter) (shaped 'parameter 1)]
            [(thread) (shaped 'thread 1)]
            [(prompt-tag) (shaped 'prompt-tag 2)]
            [(continuation) (continuation-type (parse-seq args fail resolve))]
            [(values) (values-type (parse-seq args fail resolve))]
            [else
              (if (symbol? head)
                (parse-name head (parse-all args fail resolve) fail resolve)
                (fail "not a type" form))])])))

  (define (parse-complement t form fail)
    (if (and (null? (type-lits t)) (null? (type-shapes t)) (null? (type-nominals t))
          (null? (type-vars t)) (not (type-any? t)))
      (type-diff top-type t)
      (fail "not only applies to kinds taken whole" form)))

  (define (parse-arrow forms fail resolve)
    (let* ([n (length forms)]
           [last-arrow (let loop ([i (- n 1)])
                         (if (eq? (list-ref forms i) '->) i (loop (- i 1))))])
      (unless (= last-arrow (- n 2)) (fail "an arrow needs exactly one result" forms))
      (procedure-type
        (parse-seq (filter (lambda (f) (not (eq? f '->))) (list-head forms last-arrow))
          fail resolve)
        (parse (list-ref forms (- n 1)) fail resolve))))

  (define (required-kw? t)
    (and (pair? t) (eq? (car t) 'required) (list? t) (= (length t) 3) (keyword? (cadr t))))

  (define (parse-seq tokens fail resolve)
    (let loop ([ts tokens] [mode 'req] [req '()] [opt '()] [rest #f] [kws '()])
      (define (done) (make-seq (reverse req) (reverse opt) rest kws))
      (cond
        [(null? ts) (done)]
        [(eq? (car ts) '#:opt)
          (if (eq? mode 'req)
            (loop (cdr ts) 'opt req opt rest kws)
            (fail "misplaced #:opt" tokens))]
        [(keyword? (car ts))
          (if (pair? (cdr ts))
            (loop (cddr ts) 'kw req opt rest
              (cons (make-kw (car ts) (parse (cadr ts) fail resolve) #f) kws))
            (fail "keyword without a type" (car ts)))]
        [(required-kw? (car ts))
          (loop (cdr ts) 'kw req opt rest
            (cons (make-kw (cadr (car ts)) (parse (caddr (car ts)) fail resolve) #t) kws))]
        [(or (eq? mode 'kw) rest) (fail "parameter after the rest or a keyword" (car ts))]
        [else
          (let ([t (parse (car ts) fail resolve)])
            (cond
              [(and (pair? (cdr ts)) (eq? (cadr ts) '...))
                (loop (cddr ts) mode req opt t kws)]
              [(eq? mode 'req) (loop (cdr ts) mode (cons t req) opt rest kws)]
              [else (loop (cdr ts) mode req (cons t opt) rest kws)]))])))


  (define (type->datum t)
    (cond
      [(type-any? t) 'any]
      [(type-empty? t) 'nothing]
      [(type-top? t) 'top]
      [else
        (let ([members (type-members t)])
          (if (null? (cdr members)) (car members) (cons 'or members)))]))

  (define (type-members t)
    (let*-values ([(kinds shapes members) (list-members t)]
                  [(kind-members) (kind-datums kinds)])
      (append kind-members members
        (map shape->datum shapes)
        (map nominal-name (type-nominals t))
        (map (lambda (v) (list 'quote v)) (type-vars t)))))

  ;; Literals are printed with the kinds; a `(listof T)` takes the null kind and its nelist.
  (define (list-members t)
    (let* ([kinds (type-kinds t)]
           [lists (filter (lambda (s) (eq? (shape-head s) 'nelist)) (type-shapes t))]
           [grouped (and (pair? lists) (null? (cdr lists))
                      (not (eqv? 0 (bitwise-and kinds (cdr (assq 'null kind-printing-order))))))])
      (if grouped
        (values (bitwise-and kinds (bitwise-not (cdr (assq 'null kind-printing-order))))
          (remq (car lists) (type-shapes t))
          (cons (list 'listof (type->datum (car (shape-args (car lists)))))
            (map literal->datum (type-lits t))))
        (values kinds (type-shapes t) (map literal->datum (type-lits t))))))

  (define (literal->datum l)
    (if (or (symbol? l) (keyword? l)) (list 'singleton l) l))

  (define (kind-datums kinds)
    (let loop ([order kind-printing-order] [kinds kinds] [acc '()])
      (cond
        [(null? order) (reverse acc)]
        [(eqv? (bitwise-and kinds (cdar order)) (cdar order))
          (loop (cdr order) (bitwise-and kinds (bitwise-not (cdar order)))
            (cons (caar order) acc))]
        [else (loop (cdr order) kinds acc)])))

  (define (seq->forms seq)
    (append
      (map type->datum (seq-req seq))
      (if (null? (seq-opt seq)) '() (cons '#:opt (map type->datum (seq-opt seq))))
      (if (seq-rest seq) (list (type->datum (seq-rest seq)) '...) '())
      (apply append
        (map (lambda (k)
               (if (kw-required? k)
                 (list (list 'required (kw-name k) (type->datum (kw-type k))))
                 (list (kw-name k) (type->datum (kw-type k)))))
          (seq-kws seq)))))

  (define (exact-list-elements t)
    (cond
      [(and (eqv? (type-kinds t) (cdr (assq 'null kind-printing-order)))
          (null? (type-shapes t)) (null? (type-lits t)) (null? (type-nominals t))
          (null? (type-vars t)))
        '()]
      [(and (eqv? (type-kinds t) 0) (null? (type-lits t)) (null? (type-nominals t))
          (null? (type-vars t)) (pair? (type-shapes t)) (null? (cdr (type-shapes t)))
          (eq? (shape-head (car (type-shapes t))) 'pair))
        (let* ([args (shape-args (car (type-shapes t)))]
               [rest (exact-list-elements (cadr args))])
          (and rest (cons (car args) rest)))]
      [else #f]))

  (define (shape->datum s)
    (let ([args (map type->datum (shape-args s))])
      (case (shape-head s)
        [(pair)
          (let ([elems (exact-list-elements (cadr (shape-args s)))])
            (if elems
              (cons 'list (map type->datum (cons (car (shape-args s)) elems)))
              (cons 'pair args)))]
        [(nelist) (list 'pair (car args) (list 'listof (car args)))]
        [(vector) (cons 'vectorof args)]
        [(box) (cons 'boxof args)]
        [(procedure) (append (seq->forms (shape-seq s)) (list '-> (car args)))]
        [(continuation values) (cons (shape-head s) (seq->forms (shape-seq s)))]
        [else (cons (shape-head s) args)])))

  (define (type->forms t)
    (let ([ss (type-shapes t)])
      (if (and (eqv? (type-kinds t) 0) (null? (type-lits t)) (null? (type-nominals t))
            (null? (type-vars t)) (pair? ss) (null? (cdr ss))
            (eq? (shape-head (car ss)) 'procedure))
        (shape->datum (car ss))
        (list (type->datum t)))))

  (define (type->string t)
    (call-with-string-output-port (lambda (port) (write (type->datum t) port)))))
