;; Every Tree-IL term has the span of the form it was built from, every binder that of its identifier,
;; checked as source text. Terms built by compiler passes (`&receive`, `&fix`, `&primref`, `&primcall`)
;; and the synthesized `void` of a one-armed `if` have none.
(import (scheme base)
  (scheme write)
  (srfi 64)
  (core compiler tree-il terms)
  (only (capy) current-namespace read-syntax current-library-registry library-instance
    instance-ref syntax? syntax-sourcev)
  (only (core conditions) condition-diagnostic-code)
  (only (srfi 1) filter cons*))

(define (boot-ref library name)
  (instance-ref (library-instance (current-library-registry) library) name))
(define expand-forms-to-terms (boot-ref '(boot eval) 'expand-forms-to-terms))
(define make-diagnostic-sink (boot-ref '(boot units) 'make-diagnostic-sink))
(define sink-entries (boot-ref '(boot units) 'sink-entries))

(test-begin "boot term spans")

;; The text of SOURCE that the source vector SRC covers, by byte offsets; #f without a span, and
;; `elsewhere` for a span in another file than FILE (the definition of a macro).
(define (span-text file source src)
  (let ([src (if (syntax? src) (syntax-sourcev src) src)])
    (cond
      [(not (and (vector? src) (>= (vector-length src) 7) (vector-ref src 5))) #f]
      [(not (equal? (vector-ref src 0) file)) 'elsewhere]
      [else (utf8->string source (vector-ref src 5) (vector-ref src 6))])))

;; Every term of the expansion of TEXT as (kind term-text binder-text ...), outermost first.
;; A binder is the identifier of a `lambda`, `let` or global definition.
(define (term-entries text)
  (define bytes (string->utf8 text))
  (define sink (make-diagnostic-sink))
  (define stx (read-syntax (open-input-string text)))
  (define file (vector-ref (syntax-sourcev stx) 0))
  (define out '())
  (define (entry! kind t . binders)
    (set! out (cons (cons* kind (span-text file bytes (term-src t))
                      (map (lambda (b) (span-text file bytes b)) binders))
                out)))
  (define (walk t)
    (cond
      [(lref? t) (entry! 'lref t)]
      [(lset? t) (entry! 'lset t) (walk (lset-value t))]
      [(if? t) (entry! 'if t) (walk (if-test t)) (walk (if-then t)) (walk (if-else t))]
      [(let? t)
        (apply entry! (let-style t) t (let-ids t))
        (for-each walk (let-rhs t))
        (walk (let-body t))]
      [(application? t)
        (entry! 'application t)
        (walk (application-operator t))
        (for-each walk (application-operands t))]
      [(primcall? t) (entry! 'primcall t) (for-each walk (primcall-args t))]
      [(primref? t) (entry! 'primref t)]
      [(constant? t) (entry! 'constant t)]
      [(void? t) (entry! 'void t)]
      [(values? t) (entry! 'values t) (for-each walk (values-values t))]
      [(sequence? t) (entry! 'sequence t) (walk (sequence-head t)) (walk (sequence-tail t))]
      [(proc? t) (apply entry! 'proc t (proc-ids t)) (walk (proc-body t))]
      [(wcm? t) (entry! 'wcm t) (walk (wcm-key t)) (walk (wcm-mark t)) (walk (wcm-result t))]
      [(global-ref? t) (entry! 'global-ref t)]
      [(global-set? t)
        (if (global-set-id t) (entry! 'global-set t (global-set-id t)) (entry! 'global-set t))
        (walk (global-set-value t))]
      [(linklet-term? t) (walk (linklet-term-body t))]
      [(unbound-variable-term? t) (entry! 'unbound-variable t)]
      [(syntax-error-term? t) (entry! 'syntax-error t) (for-each walk (syntax-error-term-children t))]
      [else (error 'term-entries "unknown term" t)]))
  (let ([terms (expand-forms-to-terms (list stx) (current-namespace) "fixture.scm" 'collect sink)])
    (for-each walk (if (list? terms) terms (list terms)))
    (values (reverse out)
      (map (lambda (e) (condition-diagnostic-code (cdr e)))
        (filter (lambda (e) (cdr e)) (sink-entries sink))))))

(define (has? text entry)
  (let-values ([(entries codes) (term-entries text)])
    (test-assert (string-append text " / " (symbol->string (car entry)))
      (and (member entry entries) #t))))

(has? "42" '(constant "42"))
(has? "(lambda (x) x)" '(lref "x"))
(has? "(lambda (x) (set! x 1))" '(lset "(set! x 1)"))
(has? "(lambda (x) (if x 1 2))" '(if "(if x 1 2)"))
(has? "(lambda (x) (if x 1))" '(void #f))
(has? "(lambda (x y) x)" '(proc "(lambda (x y) x)" "x" "y"))
(has? "(lambda (x . rest) x)" '(proc "(lambda (x . rest) x)" "x" "rest"))
(has? "(let ((a 1) (b 2)) a)" '(let "(let ((a 1) (b 2)) a)" "a" "b"))
(has? "(letrec ((f (lambda () f))) f)" '(letrec "(letrec ((f (lambda () f))) f)" "f"))
(has? "(letrec* ((a 1) (b a)) b)" '(letrec* "(letrec* ((a 1) (b a)) b)" "a" "b"))
(has? "(let lp ((i 0)) (lp i))" '(letrec "(let lp ((i 0)) (lp i))" "lp"))
(has? "(let lp ((i 0)) (lp i))" '(proc "(let lp ((i 0)) (lp i))" "i"))
(has? "(lambda (f) (f 1 2))" '(application "(f 1 2)"))
(has? "(lambda (x) (if x (begin 1 2) 3))" '(sequence "(begin 1 2)"))
(has? "(lambda () (with-continuation-mark 'k 1 2))" '(wcm "(with-continuation-mark 'k 1 2)"))
(has? "(lambda () g)" '(global-ref "g"))
(has? "(define x 1)" '(global-set "(define x 1)" "x"))
(has? "(define (f a b) a)" '(global-set "(define (f a b) a)" "f"))
(has? "(define (f a b) a)" '(proc "(define (f a b) a)" "a" "b"))
(has? "(set! g 1)" '(global-set "(set! g 1)"))
(has? "(define-values (p q) (values 1 2))" '(global-set "(define-values (p q) (values 1 2))" "p"))
(has? "(define-values (p q) (values 1 2))" '(global-set "(define-values (p q) (values 1 2))" "q"))
(has? "(define-values (p q) (values 1 2))" '(proc "(define-values (p q) (values 1 2))" "p" "q"))
(has? "(let* ((a 1) (b a)) b)" '(let "(let* ((a 1) (b a)) b)" "a"))
(has? "(do ((i 0 (+ i 1))) ((= i 3) i))" '(proc "(do ((i 0 (+ i 1))) ((= i 3) i))" "i"))

(let-values ([(entries codes) (term-entries "(lambda (x x) x)")])
  (test-equal "duplicate formals are reported" '(binding/duplicate-formal) codes)
  (test-assert "duplicate formals keep both binders"
    (and (member '(proc "(lambda (x x) x)" "x" "x") entries) #t)))

(let-values ([(entries codes) (term-entries "(let ((a 1) (a 2)) a)")])
  (test-equal "duplicate let variables are reported" '(binding/duplicate-variable) codes))

(test-end "boot term spans")
