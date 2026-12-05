(library (core compiler tree-il primitives)
  (export interesting-primitive-names
    resolve-primitives
    expand-primitives)
  (import (only (capy)
      $set-attachments! $winders &proc acons application-operands application-operator
      application? ash constant-value constant? core-hash-put! current-continuation-marks do*
      exact-integer? expand fluid-ref fluid-set! fx*/ovf? fx+/ovf? fx-/ovf? fxlogand fxlogior
      fxlogxor global-ref-key global-ref-name global-ref-slot global-ref? hash identity inf?
      instance-variable library-instance logbit? logtest lref? make-application make-constant
      make-if make-let make-lref make-primcall make-primref make-receive make-sequence
      make-syntax make-values make-variable nil? pointer-ref/f32 pointer-ref/f64
      pointer-ref/s16 pointer-ref/s32 pointer-ref/s64 pointer-ref/s8 pointer-ref/u16
      pointer-ref/u32 pointer-ref/u64 pointer-ref/u8 pointer-set!/f32 pointer-set!/f64
      pointer-set!/s16 pointer-set!/s32 pointer-set!/s64 pointer-set!/s8 pointer-set!/u16
      pointer-set!/u32 pointer-set!/u64 pointer-set!/u8 primcall-args primcall-prim primcall?
      primref-prim primref? proc-args proc-body proc-ids proc? receive root-library-registry
      self-evaluating? term-src tuple-size variable-bound? variable-ref variable-set!
      variable?)
    (core match)
    (core)
    (core compiler tree-il fold)
    (core compiler tree-il terms))

  ;; Fresh variable names are numbered from 0 in every run of the pass, not by the process-wide
  ;; `gensym` counter. What the compiler writes must not depend on what the process did before.
  (define fresh-counter 0)
  (define (fresh-symbol prefix)
    (set! fresh-counter (+ fresh-counter 1))
    (string->uninterned-symbol (string-append prefix (number->string fresh-counter))))

  (define interesting-primitive-names
    '(
      apply
      call-with-values
      current-continuation-marks
      $set-attachments!
      values
      eq?
      eqv?
      equal?
      memq
      memv
      =
      <
      <=
      >
      >=
      +
      -
      *
      /
      quotient
      remainder
      modulo
      exact->inexact
      inexact->exact
      inexact
      exact
      expt
      ash
      logtest
      logbit?
      sqrt
      abs
      floor
      ceiling
      sin
      cos
      tan
      asin
      acos
      atan
      fx+
      fx-
      fx*
      fx+/ovf?
      fx-/ovf?
      fx*/ovf?
      fx<?
      fx<=?
      fx>?
      fx>=?
      fx=?
      fxand
      fxior
      fxxor
      fxnot
      fxlogand
      fxlogior
      fxlogxor
      fxarithmetic-shift-left
      fxarithmetic-shift-right
      fxzero?
      fxpositive?
      fxnegative?
      fxodd?
      fxeven?
      fxmin
      fxmax
      fl+
      fl-
      fl*
      fl/
      fl<?
      fl<=?
      fl>?
      fl>=?
      fl=?
      flzero?
      flpositive?
      flnegative?
      flnan?
      flinfinite?
      flfinite?
      flmin
      flmax
      flabs
      flfloor
      flceiling
      fltruncate
      flround
      flsin
      flcos
      fltan
      flexp
      fllog
      flasin
      flacos
      flsqrt
      flatan
      not
      fixnum?
      flonum?
      pair?
      null?
      list?
      symbol?
      vector?
      string?
      number?
      char?
      boolean?
      nil?
      eof-object?
      tuple?
      bytevector?
      symbol->string
      string->symbol
      procedure?
      complex?
      real?
      rational?
      inf?
      nan?
      integer?
      exact?
      inexact?
      even?
      odd?
      zero?
      positive?
      negative?
      exact-integer?
      char<?
      char<=?
      char>?
      char>=?
      char=?
      integer->char
      char->integer
      acons
      cons
      cons*
      make-syntax
      list
      vector
      tuple
      car
      cdr
      set-car!
      set-cdr!
      caar
      cadr
      cdar
      cddr
      caaar
      caadr
      cadar
      caddr
      cdaar
      cdadr
      cddar
      cdddr
      caaaar
      caaadr
      caadar
      caaddr
      cadaar
      cadadr
      caddar
      cadddr
      cdaaar
      cdaadr
      cdadar
      cdaddr
      cddaar
      cddadr
      cdddar
      cddddr
      length
      reverse
      make-vector
      vector-length
      vector-ref
      vector-set!
      make-tuple
      tuple-size
      tuple-ref
      tuple-set!
      variable?
      variable-ref
      variable-set!
      make-variable
      variable-bound?
      slot-ref
      slot-set!
      string-length
      string-ref
      string-set!
      bytevector-length
      bytevector-u8-ref
      bytevector-u8-set!
      bytevector-s8-ref
      bytevector-s8-set!
      bytevector-u16-ref
      bytevector-u16-set!
      bytevector-s16-ref
      bytevector-s16-set!
      bytevector-u16-native-ref
      bytevector-u16-native-set!
      bytevector-s16-native-ref
      bytevector-s16-native-set!
      bytevector-u32-ref
      bytevector-u32-set!
      bytevector-s32-ref
      bytevector-s32-set!
      bytevector-u32-native-ref
      bytevector-u32-native-set!
      bytevector-s32-native-ref
      bytevector-s32-native-set!
      bytevector-u64-ref
      bytevector-u64-set!
      bytevector-s64-ref
      bytevector-s64-set!
      bytevector-u64-native-ref
      bytevector-u64-native-set!
      bytevector-s64-native-ref
      bytevector-s64-native-set!
      bytevector-ieee-single-native-ref
      bytevector-ieee-single-native-set!
      bytevector-ieee-double-native-ref
      bytevector-ieee-double-native-set!
      pointer-ref/u8
      pointer-set!/u8
      pointer-ref/s8
      pointer-set!/s8
      pointer-ref/u16
      pointer-set!/u16
      pointer-ref/s16
      pointer-set!/s16
      pointer-ref/u32
      pointer-set!/u32
      pointer-ref/s32
      pointer-set!/s32
      pointer-ref/u64
      pointer-set!/u64
      pointer-ref/s64
      pointer-set!/s64
      pointer-ref/f32
      pointer-set!/f32
      pointer-ref/f64
      pointer-set!/f64
      $winders
      call/cc
      call-with-current-continuation
      call/1cc
      unspecified
      unspecified?
      core-hash-ref
      core-hash-contains?
      core-hash-put!
      core-hash-set!
      fluid-ref
      fluid-set!))
  (define *primitive-name->variable*
    (let ([inst (library-instance (root-library-registry) '(|#%capy|))]
          [table (make-eq-hashtable)])
      (for-each
        (lambda (name)
          (let ([var (instance-variable inst name)])
            (when var
              (hashtable-set! table name var))))
        interesting-primitive-names)
      table))

  (define (resolve-primitives x m)
    (post-order
      (lambda (x)
        (define src (term-src x))
        (cond
          [(global-ref? x)
            (define key (global-ref-key x))
            (define name (global-ref-name x))
            (define slot (global-ref-slot x))
            (define (interesting-global? var)
              (and var
                (cond
                  [(symbol? slot) (equal? key '(|#%capy|))]
                  [else (eq? slot var)])))
            (define prim-var (hashtable-ref *primitive-name->variable* name #f))
            (cond
              [(interesting-global? prim-var) (make-primref src name)]
              [else x])]
          [(application? x)
            (if (primref? (application-operator x))
              (make-primcall src (primref-prim (application-operator x)) (application-operands x))
              x)]
          [else x]))
      x))
  (define *primitive-expanders* (make-eq-hashtable))

  (define-syntax define-primitive-expansion!
    (syntax-rules ()
      [(_ sym proc)
        (hashtable-set! *primitive-expanders* sym proc)]))

  (define-syntax clause-driven-expander
    (lambda (stx)
      (define (expand-args args)
        (syntax-case args ()
          (() #''())
          ((a . b) #`(cons #,(expand-expr #'a) #,(expand-args #'b)))
          (a (expand-expr #'a))))
      (define (expand-expr body)
        (syntax-case body (quote)
          (id (identifier? #'id) #'id)
          ((quote x) #'(make-constant src 'x))
          ((op . args) #`(make-primcall src 'op #,(expand-args #'args)))
          (x (self-evaluating? (syntax->datum #'x)) #'(make-constant src x))))
      (define (match-clauses args+body)
        (syntax-case args+body (if)
          (() '())
          ((args body . args+body)
            (cons #`(args #,(expand-expr #'body))
              (match-clauses #'args+body)))))
      (syntax-case stx ()
        ((_ args+body ...)
          #`(lambda (src . args)
             (match args
              #,@(match-clauses #'(args+body ...))
              (_ #f)))))))

  (define-syntax define-primitive-expansion
    (syntax-rules ()
      [(_ sym . clauses)
        (define-primitive-expansion! 'sym (clause-driven-expander . clauses))]))

  (define-syntax declare-unexpandable-primitive
    (syntax-rules ()
      [(_ sym)
        (define-primitive-expansion! 'sym (lambda (src . args) #f))]))

  (define-syntax define-primitive-expansion*
    (syntax-rules ()
      [(_ sym (src args) . body)
        (define-primitive-expansion! 'sym (lambda (src . args) . body))]))

  (define-primitive-expansion identity (x) x)
  (define-primitive-expansion zero? (x)
    (= x 0))

  (define-primitive-expansion current-continuation-marks
    ()
    (current-continuation-marks))

  (define-primitive-expansion $set-attachments!
    (attachments)
    ($set-attachments! attachments))

  ;; TODO: Lower into function call
  (declare-unexpandable-primitive apply)
  (define-primitive-expansion* values (src args)
    (make-values src args))
  (define-primitive-expansion* call-with-values (src args)
    (cond
      ;; (call-with-values (lambda () ...) (lambda (x ...) ...)) => (receive (x ...) ...)
      [(and
          (= (length args) 2)
          (proc? (car args))
          (proc? (cadr args))
          (null? (proc-args (car args))))
        (define producer (car args))
        (define consumer (cadr args))

        (make-receive src
          (proc-ids consumer)
          (proc-args consumer)
          (proc-body producer)
          (proc-body consumer))]
      [else #f]))

  (define-primitive-expansion eq? (x y) (eq? x y))

  ;; Constants whose identity is their bit pattern: `eqv?` against them is `eq?`.
  (define (eq-immediate? v)
    (or (char? v) (boolean? v) (null? v) (symbol? v) (fixnum? v)))

  (define (eq-immediate-constant? term)
    (and (constant? term) (eq-immediate? (constant-value term))))

  (define-primitive-expansion* eqv? (src args)
    (match args
      [(x y)
        (make-primcall src
          (if (or (eq-immediate-constant? x) (eq-immediate-constant? y)) 'eq? 'eqv?)
          (list x y))]
      [_ #f]))
  (define-primitive-expansion equal? (x y) (equal? x y))

  ;; (memv KEY '(a b c)) becomes a chain of comparisons of KEY with each datum. KEY appears in
  ;; every one of them, so unless it is a variable or a constant it is bound first, because it must be
  ;; evaluated once, as in a call of memv.
  (define (expand-list-search src args op)
    (cond
      [(and (= (length args) 2)
          (constant? (cadr args))
          (list? (constant-value (cadr args)))
          (< (length (constant-value (cadr args))) 6))
        (define ls (constant-value (cadr args)))
        (define (search key)
          (case (length ls)
            [(1) (make-if src (make-primcall src
                               (if (and (eq? op 'eqv?) (eq-immediate? (car ls))) 'eq? op)
                               (list (key) (make-constant src (car ls))))
                  (make-constant src ls)
                  (make-constant src #f))]
            [else
              ;; Built from the last tail outward, so the first datum is tested first and a
              ;; repeated datum answers with its first tail.
              (let loop ([tails (reverse (let tails ([l ls]) (if (null? l) '() (cons l (tails (cdr l))))))]
                         [result (make-constant src #f)])
                (cond
                  [(null? tails)
                    result]
                  [else
                    (let ([val (caar tails)])
                      (loop
                        (cdr tails)
                        (make-if src
                          (make-primcall src
                            (if (and (eq? op 'eqv?) (eq-immediate? val)) 'eq? op)
                            (list (key) (make-constant src val)))
                          (make-constant src (car tails))
                          result)))]))]))
        (define key (car args))
        (if (or (lref? key) (constant? key) (null? (cdr ls)))
          (search (lambda () key))
          (let ([tmp (fresh-symbol " key")])
            (make-let src 'let (list tmp) (list tmp) (list key)
              (search (lambda () (make-lref src tmp tmp))))))]
      [else #f]))

  (define-primitive-expansion* memv (src args)
    (expand-list-search src args 'eqv?))

  (define-primitive-expansion* memq (src args)
    (expand-list-search src args 'eq?))

  (define-primitive-expansion* member (src args)
    (expand-list-search src args 'equal?))

  (define (expand-chain-comparison src predicate args not accept-zero?)
    (cond
      [(and (null? args) (not accept-zero?))
        #f]
      [(and (null? args) accept-zero?)
        (make-constant src #t)]
      [(null? (cdr args))
        (make-sequence src (car args) (make-constant src #t))]
      [(null? (cddr args))
        (define lhs (car args))
        (define rhs (cadr args))
        (if not
          (make-if src
            (make-primcall src predicate (list lhs rhs))
            (make-constant src #f)
            (make-constant src #t))
          (make-primcall src predicate (list lhs rhs)))]
      [else
        (define nargs (length args))

        (do* ((i (- nargs 1) (- i 1))
              (last #f current)
              (current (fresh-symbol " g") (fresh-symbol " g"))
              (vars (list current) (cons current vars))
              (result (make-constant src #t)
                (if not
                  (make-if src
                    (make-primcall src
                      predicate
                      (list (make-lref src current current)
                        (make-lref src last last)))
                    (make-constant src #f)
                    result)
                  (make-if src
                    (make-primcall src
                      predicate
                      (list (make-lref src current current)
                        (make-lref src last last)))
                    result
                    (make-constant src #f)))))
          ((zero? i)
            (make-let src
              'let
              vars
              vars
              args
              result)))]))

  (define-primitive-expansion* = (src args)
    (expand-chain-comparison src '= args #f #f))

  (define-primitive-expansion* < (src args)
    (expand-chain-comparison src '< args #f #f))

  (define-primitive-expansion* > (src args)
    (expand-chain-comparison src '> args #f #f))

  (define-primitive-expansion* <= (src args)
    (expand-chain-comparison src '<= args #f #f))

  (define-primitive-expansion* >= (src args)
    (expand-chain-comparison src '>= args #f #f))

  (define (fold-nary-call src op args identity one? prefix?)
    (cond
      [(null? args)
        (and identity (make-constant src identity))]
      [(and (null? (cdr args)) one?)
        (or (and prefix? (prefix? src (car args)))
          (car args))]
      [(and (null? (cdr args)) (not one?))
        #f]
      [(null? (cddr args))
        (make-primcall src op args)]
      [else
        (fold-call-args
          src
          op
          (car args)
          (cdr args))]))

  (define (fold-call-args src op first-arg args)
    (define next (cdr args))
    (define arg (car args))
    (cond
      [(null? next)
        (make-primcall src op (list first-arg arg))]
      [else
        (fold-call-args src op (make-primcall src op (list first-arg arg)) next)]))

  (define-primitive-expansion* + (src args)
    (fold-nary-call src '+ args 0 #t #f))

  (define-primitive-expansion* * (src args)
    (fold-nary-call src '* args 1 #t #f))

  (define-primitive-expansion* - (src args)
    (fold-nary-call src
      '-
      args
      #f
      #f
      (lambda (src arg)
        (make-primcall
          src
          '-
          (list (make-constant src 0) arg)))))

  (define-primitive-expansion* / (src args)
    (fold-nary-call src '/ args #f #f (lambda (src arg) (make-primcall src '/ (list (make-constant src 1) arg)))))

  (define-primitive-expansion quotient
    (x y)
    (quotient x y))

  (define-primitive-expansion remainder
    (x y)
    (remainder x y))

  (define-primitive-expansion modulo
    (x y)
    (modulo x y))

  (define-primitive-expansion exact->inexact
    (x)
    (exact->inexact x))

  (define-primitive-expansion inexact->exact
    (x)
    (inexact->exact x))

  ;; The R7RS-preferred names compile to the same primitives.
  (define-primitive-expansion inexact
    (x)
    (exact->inexact x))

  (define-primitive-expansion exact
    (x)
    (inexact->exact x))

  (define-primitive-expansion expt
    (x y)
    (expt x y))

  (define-primitive-expansion ash
    (x y)
    (ash x y))

  (define-primitive-expansion bitwise-arithmetic-shift
    (x y)
    (ash x y))

  (define-primitive-expansion logtest
    (x y)
    (logtest x y))

  (define-primitive-expansion logbit?
    (x y)
    (logbit? x y))

  (define-primitive-expansion sqrt
    (x)
    (sqrt x))

  (define-primitive-expansion abs
    (x)
    (abs x))

  (define-primitive-expansion floor
    (x)
    (floor x))

  (define-primitive-expansion ceiling
    (x)
    (ceiling x))

  (define-primitive-expansion sin (x) (sin x))
  (define-primitive-expansion cos (x) (cos x))
  (define-primitive-expansion tan (x) (tan x))
  (define-primitive-expansion asin (x) (asin x))
  (define-primitive-expansion acos (x) (acos x))
  (define-primitive-expansion atan (x) (atan x))
  (define-primitive-expansion not (x) (not x))
  (define-primitive-expansion fixnum? (x) (fixnum? x))
  (define-primitive-expansion flonum? (x) (flonum? x))
  (define-primitive-expansion pair? (x) (pair? x))
  (define-primitive-expansion null? (x) (null? x))
  (define-primitive-expansion list? (x) (list? x))
  (define-primitive-expansion symbol? (x) (symbol? x))
  (define-primitive-expansion vector? (x) (vector? x))
  (define-primitive-expansion string? (x) (string? x))
  (define-primitive-expansion number? (x) (number? x))
  (define-primitive-expansion char? (x) (char? x))
  (define-primitive-expansion boolean? (x) (boolean? x))
  (define-primitive-expansion eof-object? (x) (eof-object? x))
  (define-primitive-expansion tuple? (x) (tuple? x))
  (define-primitive-expansion bytevector? (x) (bytevector? x))
  (define-primitive-expansion symbol->string (x) (symbol->string x))
  (define-primitive-expansion string->symbol (x) (string->symbol x))
  (define-primitive-expansion procedure? (x) (procedure? x))
  (define-primitive-expansion complex? (x) (complex? x))
  (define-primitive-expansion real? (x) (real? x))
  (define-primitive-expansion rational? (x) (rational? x))
  (define-primitive-expansion inf? (x) (inf? x))
  (define-primitive-expansion nan? (x) (nan? x))
  (define-primitive-expansion integer? (x) (integer? x))
  (define-primitive-expansion exact? (x) (exact? x))
  (define-primitive-expansion inexact? (x) (inexact? x))
  (define-primitive-expansion even? (x) (even? x))
  (define-primitive-expansion odd? (x) (odd? x))
  (define-primitive-expansion zero? (x) (= x 0))
  (define-primitive-expansion positive? (x) (> x 0))
  (define-primitive-expansion negative? (x) (< x 0))
  (define-primitive-expansion exact-integer? (x) (exact-integer? x))

  ;; (char=? x y ...)
  ;; =>
  ;; (= (char->integer x) (char->integer y) ...)

  (define (expand-char-comparison src args op)
    (define nargs (length args))
    (cond
      [(< nargs 2) #f]
      [else
        (let lp ([ints '()] [ls args])
          (cond
            [(null? ls)
              (expand-single-primcall
                (make-primcall src op (reverse ints)))]
            [else
              (lp (cons
                   (make-primcall src 'char->integer (list (car ls)))
                   ints)
                (cdr ls))]))]))

  (define-primitive-expansion* char=? (src args)
    (expand-char-comparison src args '=))

  (define-primitive-expansion* char<? (src args)
    (expand-char-comparison src args '<))

  (define-primitive-expansion* char>? (src args)
    (expand-char-comparison src args '>))

  (define-primitive-expansion* char<=? (src args)
    (expand-char-comparison src args '<=))

  (define-primitive-expansion* char>=? (src args)
    (expand-char-comparison src args '>=))

  (define-primitive-expansion char->integer (x) (char->integer x))
  (define-primitive-expansion integer->char (x) (integer->char x))

  (define-primitive-expansion cons (x y) (cons x y))
  (define-primitive-expansion* cons* (src args)
    (cond
      [(null? args) #f]
      [(null? (cdr args)) (car args)]
      [(null? (cddr args)) (make-primcall src 'cons args)]
      [else
        (make-primcall
          src
          'cons
          (list
            (car args)
            (expand-single-primcall (make-primcall src 'cons* (cdr args)))))]))

  (define-primitive-expansion acons (x y z)
    (cons (cons x y) z))

  (define-primitive-expansion set-car! (pair val)
    (set-car! pair val))

  (define-primitive-expansion set-cdr! (pair val)
    (set-cdr! pair val))

  (define-primitive-expansion car (x) (car x))
  (define-primitive-expansion cdr (x) (cdr x))

  ;; Only a literal slot name stays a primcall (and later a `get_slot`/
  ;; `put_slot`); anything else falls back to a call to `(capy)`.
  (define-primitive-expansion* slot-ref (src args)
    (if (and (= (length args) 2)
             (constant? (cadr args))
             (symbol? (constant-value (cadr args))))
        (make-primcall src 'slot-ref args)
        #f))
  (define-primitive-expansion* slot-set! (src args)
    (if (and (= (length args) 3)
             (constant? (cadr args))
             (symbol? (constant-value (cadr args))))
        (make-primcall src 'slot-set! args)
        #f))

  (define-primitive-expansion caar (x) (car (car x)))
  (define-primitive-expansion cadr (x) (car (cdr x)))
  (define-primitive-expansion cdar (x) (cdr (car x)))
  (define-primitive-expansion cddr (x) (cdr (cdr x)))
  (define-primitive-expansion caaar (x) (car (car (car x))))
  (define-primitive-expansion caadr (x) (car (car (cdr x))))
  (define-primitive-expansion cadar (x) (car (cdr (car x))))
  (define-primitive-expansion caddr (x) (car (cdr (cdr x))))
  (define-primitive-expansion cdaar (x) (cdr (car (car x))))
  (define-primitive-expansion cdadr (x) (cdr (car (cdr x))))
  (define-primitive-expansion cddar (x) (cdr (cdr (car x))))
  (define-primitive-expansion cdddr (x) (cdr (cdr (cdr x))))
  (define-primitive-expansion caaaar (x) (car (car (car (car x)))))
  (define-primitive-expansion caaadr (x) (car (car (car (cdr x)))))
  (define-primitive-expansion caadar (x) (car (car (cdr (car x)))))
  (define-primitive-expansion caaddr (x) (car (car (cdr (cdr x)))))
  (define-primitive-expansion cadaar (x) (car (cdr (car (car x)))))
  (define-primitive-expansion cadadr (x) (car (cdr (car (cdr x)))))
  (define-primitive-expansion caddar (x) (car (cdr (cdr (car x)))))
  (define-primitive-expansion cadddr (x) (car (cdr (cdr (cdr x)))))
  (define-primitive-expansion cdaaar (x) (cdr (car (car (car x)))))
  (define-primitive-expansion cdaadr (x) (cdr (car (car (cdr x)))))
  (define-primitive-expansion cdadar (x) (cdr (car (cdr (car x)))))
  (define-primitive-expansion cdaddr (x) (cdr (car (cdr (cdr x)))))
  (define-primitive-expansion cddaar (x) (cdr (cdr (car (car x)))))
  (define-primitive-expansion cddadr (x) (cdr (cdr (car (cdr x)))))
  (define-primitive-expansion cdddar (x) (cdr (cdr (cdr (car x)))))
  (define-primitive-expansion cddddr (x) (cdr (cdr (cdr (cdr x)))))
  (define-primitive-expansion length (x) (length x))
  (define-primitive-expansion reverse (x) (reverse x))
  (define-primitive-expansion* list (src args)
    (cond
      [(null? args) (make-constant src '())]
      [(null? (cdr args)) (make-primcall src 'cons (list (car args) (make-constant src '())))]
      [else
        (make-primcall
          src
          'cons
          (list
            (car args)
            (expand-single-primcall (make-primcall src 'list (cdr args)))))]))

  (define-primitive-expansion* vector (src args)
    (define tmp (fresh-symbol "vec-alloc"))
    (define len (length args))
    (define init (make-primcall src 'make-vector (list (make-constant src len))))
    (let loop ([i 0] [args args] [result (make-lref src tmp tmp)])
      (cond
        [(null? args)
          (if (lref? result)
            init
            (make-let src
              'let
              (list tmp)
              (list tmp)
              (list init)
              result))]
        [else
          (loop
            (+ i 1)
            (cdr args)
            (make-sequence
              src
              (make-primcall
                src
                'vector-set!
                (list (make-lref src tmp tmp) (make-constant src i) (car args)))
              result))])))

  (define-primitive-expansion* tuple (src args)
    (define tmp (fresh-symbol "tuple-alloc"))
    (define len (length args))
    (define init (make-primcall src 'make-tuple (list (make-constant src len))))
    (let loop ([i 0] [args args] [result (make-lref src tmp tmp)])
      (cond
        [(null? args)
          (if (lref? result)
            init
            (make-let src
              'let
              (list tmp)
              (list tmp)
              (list init)
              result))]
        [else
          (loop
            (+ i 1)
            (cdr args)
            (make-sequence
              src
              (make-primcall
                src
                'tuple-set!
                (list (make-lref src tmp tmp) (make-constant src i) (car args)))
              result))])))

  (define-primitive-expansion make-tuple
    (len)
    (make-tuple len (unspecified))
    (len init)
    (make-tuple len init))

  (define-primitive-expansion make-vector
    (len)
    (make-vector len (unspecified))
    (len init)
    (make-vector len init))

  (define-primitive-expansion vector? (x) (vector? x))
  (define-primitive-expansion vector-length (x) (vector-length x))
  (define-primitive-expansion vector-ref (x i) (vector-ref x i))
  (define-primitive-expansion vector-set! (x i v) (vector-set! x i v))
  (define-primitive-expansion string-length (x) (string-length x))
  (define-primitive-expansion string-ref (x i) (string-ref x i))
  (define-primitive-expansion string-set! (x i c) (string-set! x i c))
  (define-primitive-expansion vector-set! (x i v) (vector-set! x i v))

  (define-primitive-expansion tuple-size (x) (tuple-size x))
  (define-primitive-expansion tuple-ref (x i) (tuple-ref x i))
  (define-primitive-expansion tuple-set! (x i v) (tuple-set! x i v))
  (define-primitive-expansion bytevector-length (x) (bytevector-length x))
  (define-primitive-expansion bytevector-u8-ref (x i) (bytevector-u8-ref x i))
  (define-primitive-expansion bytevector-u8-set! (x i v) (bytevector-u8-set! x i v))
  (define-primitive-expansion bytevector-s8-ref (x i) (bytevector-s8-ref x i))
  (define-primitive-expansion bytevector-s8-set! (x i v) (bytevector-s8-set! x i v))
  (define-primitive-expansion bytevector-u16-native-ref (x i) (bytevector-u16-native-ref x i))
  (define-primitive-expansion bytevector-u16-native-set! (x i v) (bytevector-u16-native-set! x i v))
  (define-primitive-expansion bytevector-s16-native-ref (x i) (bytevector-s16-native-ref x i))
  (define-primitive-expansion bytevector-s16-native-set! (x i v) (bytevector-s16-native-set! x i v))
  (define-primitive-expansion bytevector-u32-native-ref (x i) (bytevector-u32-native-ref x i))
  (define-primitive-expansion bytevector-u32-native-set! (x i v) (bytevector-u32-native-set! x i v))
  (define-primitive-expansion bytevector-s32-native-ref (x i) (bytevector-s32-native-ref x i))
  (define-primitive-expansion bytevector-s32-native-set! (x i v) (bytevector-s32-native-set! x i v))
  (define-primitive-expansion bytevector-u64-native-ref (x i) (bytevector-u64-native-ref x i))
  (define-primitive-expansion bytevector-u64-native-set! (x i v) (bytevector-u64-native-set! x i v))
  (define-primitive-expansion bytevector-s64-native-ref (x i) (bytevector-s64-native-ref x i))
  (define-primitive-expansion bytevector-s64-native-set! (x i v) (bytevector-s64-native-set! x i v))
  (define-primitive-expansion bytevector-ieee-single-native-ref (x i) (bytevector-ieee-single-native-ref x i))
  (define-primitive-expansion bytevector-ieee-single-native-set! (x i v) (bytevector-ieee-single-native-set! x i v))
  (define-primitive-expansion bytevector-ieee-double-native-ref (x i) (bytevector-ieee-double-native-ref x i))
  (define-primitive-expansion bytevector-ieee-double-native-set! (x i v) (bytevector-ieee-double-native-set! x i v))
  (define-primitive-expansion pointer-ref/u8 (x i) (pointer-ref/u8 x i))
  (define-primitive-expansion pointer-set!/u8 (x i v) (pointer-set!/u8 x i v))
  (define-primitive-expansion pointer-ref/s8 (x i) (pointer-ref/s8 x i))
  (define-primitive-expansion pointer-set!/s8 (x i v) (pointer-set!/s8 x i v))
  (define-primitive-expansion pointer-ref/u16 (x i) (pointer-ref/u16 x i))
  (define-primitive-expansion pointer-set!/u16 (x i v) (pointer-set!/u16 x i v))
  (define-primitive-expansion pointer-ref/s16 (x i) (pointer-ref/s16 x i))
  (define-primitive-expansion pointer-set!/s16 (x i v) (pointer-set!/s16 x i v))
  (define-primitive-expansion pointer-ref/u32 (x i) (pointer-ref/u32 x i))
  (define-primitive-expansion pointer-set!/u32 (x i v) (pointer-set!/u32 x i v))
  (define-primitive-expansion pointer-ref/s32 (x i) (pointer-ref/s32 x i))
  (define-primitive-expansion pointer-set!/s32 (x i v) (pointer-set!/s32 x i v))
  (define-primitive-expansion pointer-ref/u64 (x i) (pointer-ref/u64 x i))
  (define-primitive-expansion pointer-set!/u64 (x i v) (pointer-set!/u64 x i v))
  (define-primitive-expansion pointer-ref/s64 (x i) (pointer-ref/s64 x i))
  (define-primitive-expansion pointer-set!/s64 (x i v) (pointer-set!/s64 x i v))
  (define-primitive-expansion pointer-ref/f32 (x i) (pointer-ref/f32 x i))
  (define-primitive-expansion pointer-set!/f32 (x i v) (pointer-set!/f32 x i v))
  (define-primitive-expansion pointer-ref/f64 (x i) (pointer-ref/f64 x i))
  (define-primitive-expansion pointer-set!/f64 (x i v) (pointer-set!/f64 x i v))
  (define-primitive-expansion make-syntax
    (x y z w)
    (make-syntax x y z w '())
    (x y z w props)
    (make-syntax x y z w props))
  (define-primitive-expansion $winders
    ()
    ($winders)
    (x)
    ($winders x))


  ;; Fixed-arity uses of the fixnum and flonum operations compile to primitives that the JIT
  ;; inlines. Other arities stay calls to the (capy) procedure.
  (define-primitive-expansion fx+ (x y) (fx+ x y))
  (define-primitive-expansion fx- (x y) (fx- x y))
  (define-primitive-expansion fx* (x y) (fx* x y))
  (define-primitive-expansion fx+/ovf? (x y) (fx+/ovf? x y))
  (define-primitive-expansion fx-/ovf? (x y) (fx-/ovf? x y))
  (define-primitive-expansion fx*/ovf? (x y) (fx*/ovf? x y))
  (define-primitive-expansion fx<? (x y) (fx<? x y))
  (define-primitive-expansion fx<=? (x y) (fx<=? x y))
  (define-primitive-expansion fx>? (x y) (fx>? x y))
  (define-primitive-expansion fx>=? (x y) (fx>=? x y))
  (define-primitive-expansion fx=? (x y) (fx=? x y))
  (define-primitive-expansion fxand (x y) (fxand x y))
  (define-primitive-expansion fxior (x y) (fxior x y))
  (define-primitive-expansion fxxor (x y) (fxxor x y))
  (define-primitive-expansion fxnot (x) (fxnot x))
  (define-primitive-expansion fxlogand (x y) (fxlogand x y))
  (define-primitive-expansion fxlogior (x y) (fxlogior x y))
  (define-primitive-expansion fxlogxor (x y) (fxlogxor x y))
  (define-primitive-expansion fxarithmetic-shift-left (x y) (fxarithmetic-shift-left x y))
  (define-primitive-expansion fxarithmetic-shift-right (x y) (fxarithmetic-shift-right x y))
  (define-primitive-expansion fxzero? (x) (fxzero? x))
  (define-primitive-expansion fxpositive? (x) (fxpositive? x))
  (define-primitive-expansion fxnegative? (x) (fxnegative? x))
  (define-primitive-expansion fxodd? (x) (fxodd? x))
  (define-primitive-expansion fxeven? (x) (fxeven? x))
  (define-primitive-expansion fxmin (x y) (fxmin x y))
  (define-primitive-expansion fxmax (x y) (fxmax x y))
  (define-primitive-expansion fl+ (x y) (fl+ x y))
  (define-primitive-expansion fl- (x y) (fl- x y))
  (define-primitive-expansion fl* (x y) (fl* x y))
  (define-primitive-expansion fl/ (x y) (fl/ x y))
  (define-primitive-expansion fl<? (x y) (fl<? x y))
  (define-primitive-expansion fl<=? (x y) (fl<=? x y))
  (define-primitive-expansion fl>? (x y) (fl>? x y))
  (define-primitive-expansion fl>=? (x y) (fl>=? x y))
  (define-primitive-expansion fl=? (x y) (fl=? x y))
  (define-primitive-expansion flzero? (x) (flzero? x))
  (define-primitive-expansion flpositive? (x) (flpositive? x))
  (define-primitive-expansion flnegative? (x) (flnegative? x))
  (define-primitive-expansion flnan? (x) (flnan? x))
  (define-primitive-expansion flinfinite? (x) (flinfinite? x))
  (define-primitive-expansion flfinite? (x) (flfinite? x))
  (define-primitive-expansion flmin (x y) (flmin x y))
  (define-primitive-expansion flmax (x y) (flmax x y))
  (define-primitive-expansion flabs (x) (flabs x))
  (define-primitive-expansion flfloor (x) (flfloor x))
  (define-primitive-expansion flceiling (x) (flceiling x))
  (define-primitive-expansion fltruncate (x) (fltruncate x))
  (define-primitive-expansion flround (x) (flround x))
  (define-primitive-expansion flsin (x) (flsin x))
  (define-primitive-expansion flcos (x) (flcos x))
  (define-primitive-expansion fltan (x) (fltan x))
  (define-primitive-expansion flexp (x) (flexp x))
  (define-primitive-expansion fllog (x) (fllog x))
  (define-primitive-expansion flasin (x) (flasin x))
  (define-primitive-expansion flacos (x) (flacos x))
  (define-primitive-expansion flsqrt (x) (flsqrt x))
  (define-primitive-expansion flatan (x) (flatan x))

  (define-primitive-expansion unspecified () (unspecified))
  (define-primitive-expansion unspecified? (x) (unspecified? x))

  ;; Hash table and fluid natives become primitives that run no Scheme. A table they cannot
  ;; handle (generic, a string table given a non-string key, a non-table) goes to the
  ;; procedure: (if (%core-hash-plain? t k) (%prim t k ...) (procedure t k ...))
  (define (expand-guarded-hash-lookup src procedure prim args)
    (let* ([vars (map (lambda (a) (fresh-symbol " hash")) args)]
           [uses (lambda () (map (lambda (v) (make-lref src v v)) vars))])
      (make-let src 'let vars vars args
        (make-if src
          (make-primcall src '%core-hash-plain? (list (car (uses)) (cadr (uses))))
          (make-primcall src prim (uses))
          (make-application src (make-primref src procedure) (uses))))))

  (define-primitive-expansion* core-hash-ref (src args)
    (case (length args)
      [(2) (expand-guarded-hash-lookup src 'core-hash-ref '%core-hash-ref/2 args)]
      [(3) (expand-guarded-hash-lookup src 'core-hash-ref '%core-hash-ref/3 args)]
      [else #f]))

  (define-primitive-expansion* core-hash-contains? (src args)
    (and (= (length args) 2)
      (expand-guarded-hash-lookup src 'core-hash-contains? '%core-hash-contains? args)))

  ;; `%core-hash-try-set!' stores into the plain tables and answers #f for the rest, which
  ;; the procedure handles (generic tables run Scheme handlers, bad arguments raise).
  (define-primitive-expansion* core-hash-set! (src args)
    (and (= (length args) 3)
      (let* ([vars (map (lambda (a) (fresh-symbol " hash")) args)]
             [uses (lambda () (map (lambda (v) (make-lref src v v)) vars))])
        (make-let src 'let vars vars args
          (make-if src
            (make-primcall src '%core-hash-try-set! (uses))
            (make-primcall src 'unspecified '())
            (make-application src (make-primref src 'core-hash-set!) (uses)))))))

  (define-primitive-expansion core-hash-put! (t k v) (%core-hash-put! t k v))
  (define-primitive-expansion fluid-ref (f) (%fluid-ref f))
  (define-primitive-expansion fluid-set! (f v) (%fluid-set! f v))

  (define-primitive-expansion %core-hash-ref/2 (t k) (%core-hash-ref/2 t k))
  (define-primitive-expansion %core-hash-ref/3 (t k d) (%core-hash-ref/3 t k d))
  (define-primitive-expansion %core-hash-contains? (t k) (%core-hash-contains? t k))
  (define-primitive-expansion %core-hash-put! (t k v) (%core-hash-put! t k v))
  (define-primitive-expansion %core-hash-try-set! (t k v) (%core-hash-try-set! t k v))
  (define-primitive-expansion %core-hash-plain? (t k) (%core-hash-plain? t k))
  (define-primitive-expansion %fluid-ref (f) (%fluid-ref f))
  (define-primitive-expansion %fluid-set! (f v) (%fluid-set! f v))

  (define (expand-single-primcall x)
    (cond
      [(primref? x)
        (define src (term-src x))
        x]
      [(primcall? x)
        (let ([src (term-src x)]
              [args (primcall-args x)]
              [expand (hashtable-ref *primitive-expanders* (primcall-prim x) #f)])
          (cond
            ;; The lowering needs the clause `&proc` terms of the case-lambda marker intact.
            [(eq? (primcall-prim x) '%case-lambda) x]
            [(and expand (apply expand src args))
              =>
              (lambda (term) term)]
            [else (make-application src
                   (make-primref src (primcall-prim x))
                   args)]))]
      [else x]))

  (define (expand-primitives x)
    (set! fresh-counter 0)
    (pre-order expand-single-primcall x)))
