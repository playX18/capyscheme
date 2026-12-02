;;; Effect tables for the whole-program shaker, (capy compiler static shake). Primitive tables come
;;; from `(primitive-effects)` (crates/capy/src/runtime/linklet/effects.rs), keyed by `(#%capy)`
;;; variable name; a primitive not listed is impure. Library tables are keyed by binding name, which
;;; user code may reuse: consult them only via `system-ref`/`system-binding?`, which check the owner.

(library (capy compiler static effects)
  (export pure-prims
    mutator-prims
    fresh-prims
    expander-state-prims
    library-mutators
    constructor-procs
    raising-procs
    formatter-procs
    parameter-makers
    record-factories
    system-owner?
    system-ref
    system-binding?
    effect-table-names)
  (import (rnrs)
    (rnrs hashtables)
    (only (capy) primitive-effects))

  ;; Heads of the keys of the runtime's linklets; a program is `(%program <file>)` and any other
  ;; library is the user's.
  (define system-owner-heads '(boot core rnrs scheme))

  (define (system-owner? owner)
    (and (pair? owner) (memq (car owner) system-owner-heads) #t))

  ;; TABLE's entry for ID, #f when there is none or OWNER is not the runtime's.
  (define (system-ref table owner id)
    (and (system-owner? owner) (hashtable-ref table id #f)))

  (define (system-binding? names owner id)
    (and (system-owner? owner) (memq id names) #t))

  (define (symbol-table syms)
    (let ([t (make-eq-hashtable)])
      (for-each (lambda (s) (hashtable-set! t s #t)) syms)
      t))

  ;; Entries are `(name . effect)`: `pure`, `fresh`, `(mutates . index)` or `expander-state`.
  (define primitive-entries (primitive-effects))

  (define (entries-named pred)
    (let loop ([entries primitive-entries] [out '()])
      (cond
        [(null? entries) (reverse out)]
        [(pred (cdr (car entries))) (loop (cdr entries) (cons (car (car entries)) out))]
        [else (loop (cdr entries) out)])))

  (define (entries-where pick)
    (let ([t (make-eq-hashtable)])
      (for-each
        (lambda (entry)
          (let ([v (pick (cdr entry))])
            (if v (hashtable-set! t (car entry) v))))
        primitive-entries)
      t))

  ;; No effect when the result is unused.
  (define pure-prims
    (entries-where (lambda (e) (and (memq e '(pure fresh)) #t))))

  (define mutator-prims
    (entries-where (lambda (e) (and (pair? e) (eq? (car e) 'mutates) (cdr e)))))

  ;; The new object is referred to by nothing else.
  (define fresh-prims
    (entries-where (lambda (e) (eq? e 'fresh))))

  ;; Only the loader and the expander observe the effect.
  (define expander-state-prims
    (entries-named (lambda (e) (eq? e 'expander-state))))

  ;; (name . index of the mutated argument).
  (define library-mutators
    (let ([t (make-eq-hashtable)])
      (for-each (lambda (p) (hashtable-set! t (car p) (cdr p)))
        '((hashtable-set! . 0) (hashtable-update! . 0) (hashtable-update!/default . 0)
          (hashtable-delete! . 0) (hashtable-clear! . 0) (hashtable-copy! . 0)
          (add-method! . 0) (set-record-printer! . 0)
          (add-hook! . 0) (remove-hook! . 0)
          (env-add! . 0) (env-define! . 0) (env-export! . 0) (set-setter! . 0)))
      t))

  ;; Only make a new object, so have no effect. `record-type-rtd` and `%record-field-offset` only read
  ;; a type: `define-record-type` binds them to hidden "%rec" variables, which must not keep it alive.
  (define constructor-procs
    (symbol-table
      '(record-constructor record-predicate record-accessor record-mutator
        make-record-type record-type-rtd %record-field-offset
        make-enumeration enum-set-constructor enum-set-universe make-parameter
        make-eq-hashtable make-eqv-hashtable make-equal-hashtable make-hashtable
        make-string-hashtable make-condition-type make-list list-copy)))

  ;; Signal an error, so an unused call counts as no effect, like a primitive given wrong arguments.
  (define raising-procs
    (symbol-table '(assertion-violation error raise syntax-violation)))

  ;; Format into a string when the first argument is #f.
  (define formatter-procs '(format $format))

  ;; Calling the parameter with no argument reads it.
  (define parameter-makers '(make-parameter))

  ;; Record constructors, predicates and accessors have no effect; mutators change argument one.
  (define record-factories
    (let ([t (make-eq-hashtable)])
      (for-each (lambda (p) (hashtable-set! t (car p) (cdr p)))
        '((record-constructor . pure) (record-predicate . pure) (record-accessor . pure)
          (record-mutator . mutator)))
      t))

  ;; For the check of the table names against the system.
  (define (effect-table-names)
    (define (keys t) (vector->list (hashtable-keys t)))
    (list
      (cons 'primitive
        (append (keys pure-prims) (keys mutator-prims) (keys fresh-prims) expander-state-prims))
      (cons 'exported
        (append (keys library-mutators) (keys constructor-procs) (keys raising-procs)
          formatter-procs parameter-makers (keys record-factories))))))
