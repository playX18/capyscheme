;;;; -*-scheme-*-
;;;; Copyright (c) 2006, 2007 Abdulaziz Ghuloum and Kent Dybvig
;;;;
;;;; Permission is hereby granted, free of charge, to any person
;;;; obtaining a copy of this software and associated documentation files
;;;; (the "Software"), to deal in the Software without restriction,
;;;; including without limitation the rights to use, copy, modify, merge,
;;;; publish, distribute, sublicense, and/or sell copies of the Software,
;;;; and to permit persons to whom the Software is furnished to do so,
;;;; subject to the following conditions:
;;;;
;;;; The above copyright notice and this permission notice shall be
;;;; included in all copies or substantial portions of the Software.
;;;;
;;;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
;;;; EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
;;;; MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
;;;; NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS
;;;; BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN
;;;; ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN
;;;; CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
;;;; SOFTWARE.
;;;;
;;;; The expansion algorithm originates from Chez Scheme's psyntax.ss,
;;;; written by R. Kent Dybvig, Oscar Waddell, Bob Hieb, and Carl
;;;; Bruggeman; see "Syntax Abstraction in Scheme" by R. Kent Dybvig,
;;;; Robert Hieb, and Carl Bruggeman, Lisp and Symbolic Computation 5:4,
;;;; 295-326, 1992.  The Cadence Research Systems notice below is
;;;; retained in accordance with its terms:
;;;;
;;;; Copyright (c) 1992-1997 Cadence Research Systems
;;;; Permission to copy this software, in whole or in part, to use this
;;;; software for any lawful purpose, and to redistribute this software
;;;; is granted subject to the restriction that all copies made of this
;;;; software must include this copyright notice in full.  This software
;;;; is provided AS IS, with NO WARRANTY, EITHER EXPRESS OR IMPLIED,
;;;; INCLUDING BUT NOT LIMITED TO IMPLIED WARRANTIES OF MERCHANTABILITY
;;;; OR FITNESS FOR ANY PARTICULAR PURPOSE.  IN NO EVENT SHALL THE
;;;; AUTHORS BE LIABLE FOR CONSEQUENTIAL OR INCIDENTAL DAMAGES OF ANY
;;;; NATURE WHATSOEVER.
;;;;
;;;; This file defines Capy's syntax expander together with the
;;;; syntactic forms and procedures built on it.  It implements the
;;;; syntax-case macro system: syntax objects with hygienic marks and
;;;; substitutions, pattern matching ($sc-dispatch), define-property,
;;;; implicit #%app keyword, and expansion to
;;;; Capy's tree IL.  The expander is integrated with Capy's expansion
;;;; environments: it resolves R6RS/R7RS imports and re-exports, expands
;;;; library and define-library forms into a library body, and routes
;;;; every application through the implicit #%app keyword.
;;;; For background on syntax-case, see The Scheme Programming Language,
;;;; Fourth Edition (R. Kent Dybvig, MIT Press, 2009), or the R6RS.
;;;;
;;;; This file is shipped alongside an expanded version of itself,
;;;; psyntax-exp.scm, which is loaded when psyntax.scm has not yet been
;;;; compiled.  The expander thus bootstraps from a previously expanded
;;;; copy of its own source.
;;;;
;;;; Implementation notes:
;;;;
;;;; Quoted data may contain objects with no standard printed
;;;; representation, including cyclic structures and syntax objects, as
;;;; long as they occur inside a syntax form or were produced by
;;;; datum->syntax.  Such objects are never copied during expansion.
;;;;
;;;; An identifier that is neither a macro nor bound lexically is treated
;;;; as a reference to a global (library or namespace level) variable.
;;;;
;;;; Top-level definitions of macro-introduced identifiers are allowed.
;;;;
;;;; When the representation of syntax objects changes, id-var-name must
;;;; keep recognizing older representations and treat them as not
;;;; lexically bound.
;;;;



(define syntax->datum #f)
(define datum->syntax #f)
(define identifier? #f)
(define generate-identifier #f)
(define generate-temporaries #f)
(define free-identifier=? #f)
(define bound-identifier=? #f)
(define $sc-dispatch #f)
(define macroexpand #f)
(define :ellipsis? #f)
(define identifier-binding #f)
(define resolve-r6rs-interface #f)
(define $sc-define-property! #f)
(define expand-unit #f)
(define top-level-library-form? #f)
(define top-level-definition? #f)
(define form-calls? #f)
(define read-unit-header #f)
(define observe-inactive! #f)

;; The top of a source file, read without expanding or loading anything. KIND is `boot` (starts
;; with `|#%require|`), `libraries`, `program` (starts with `import`) or `other`. REQUIRES and
;; IMPORTS are `import-ref`s of a boot file, LIBRARIES its `library-header`s.
(define <unit-header>
  (let* ((rtd (make-record-type-descriptor '<unit-header> #f #f #f #f
                '#((immutable kind) (immutable requires) (immutable libraries) (immutable imports))))
         (rcd (make-record-constructor-descriptor rtd #f #f)))
    (make-record-type '<unit-header> rtd rcd)))
(define make-unit-header (record-constructor (record-type-rcd <unit-header>)))
(define unit-header-kind (record-accessor (record-type-rtd <unit-header>) 0))
(define unit-header-requires (record-accessor (record-type-rtd <unit-header>) 1))
(define unit-header-libraries (record-accessor (record-type-rtd <unit-header>) 2))
(define unit-header-imports (record-accessor (record-type-rtd <unit-header>) 3))

;; A library the code declares: its NAME without the version, the span of the name, the
;; `import-ref`s of its import sets and its `cond-expand` branches, and the names it EXPORTS.
(define <library-header>
  (let* ((rtd (make-record-type-descriptor '<library-header> #f #f #f #f
                '#((immutable name) (immutable span) (immutable imports) (immutable exports))))
         (rcd (make-record-constructor-descriptor rtd #f #f)))
    (make-record-type '<library-header> rtd rcd)))
(define make-library-header (record-constructor (record-type-rcd <library-header>)))
(define library-header-name (record-accessor (record-type-rtd <library-header>) 0))
(define library-header-span (record-accessor (record-type-rtd <library-header>) 1))
(define library-header-imports (record-accessor (record-type-rtd <library-header>) 2))
(define library-header-exports (record-accessor (record-type-rtd <library-header>) 3))

;; The library an import set names, without version, and the span of that name.
(define <import-ref>
  (let* ((rtd (make-record-type-descriptor '<import-ref> #f #f #f #f
                '#((immutable name) (immutable span))))
         (rcd (make-record-constructor-descriptor rtd #f #f)))
    (make-record-type '<import-ref> rtd rcd)))
(define make-import-ref (record-constructor (record-type-rcd <import-ref>)))
(define import-ref-name (record-accessor (record-type-rtd <import-ref>) 0))
(define import-ref-span (record-accessor (record-type-rtd <import-ref>) 1))

;; What expanding the top-level forms of a file made: KIND is `program` (the forms are the body
;; of the program of the file, whose imports are its own), `libraries` (the file defines libraries) or
;; `forms` (neither: forms of a namespace). LIBRARIES are the keys of the libraries the terms define.
(define <expanded-unit>
  (let* ((rtd (make-record-type-descriptor '<expanded-unit> #f #f #f #f
                '#((immutable kind) (immutable libraries) (immutable terms))))
         (rcd (make-record-constructor-descriptor rtd #f #f)))
    (make-record-type '<expanded-unit> rtd rcd)))
(define make-expanded-unit (record-constructor (record-type-rcd <expanded-unit>)))
(define expanded-unit? (record-predicate (record-type-rtd <expanded-unit>)))
(define expanded-unit-kind (record-accessor (record-type-rtd <expanded-unit>) 0))
(define expanded-unit-libraries (record-accessor (record-type-rtd <expanded-unit>) 1))
(define expanded-unit-terms (record-accessor (record-type-rtd <expanded-unit>) 2))
(define <variable-transformer>
  (let* ((rtd (make-record-type-descriptor '<variable-transformer> #f #f #f #f '#((immutable proc))))
         (rcd (make-record-constructor-descriptor rtd #f #f)))
    (make-record-type '<variable-transformer> rtd rcd)))

(define make-variable-transformer (record-constructor (record-type-rcd <variable-transformer>)))
(define variable-transformer? (record-predicate (record-type-rtd <variable-transformer>)))
(define variable-transformer-procedure (record-accessor (record-type-rtd <variable-transformer>) 0))

;; SRFI 206: the transformer of an auxiliary syntax keyword. It carries the symbol that names the
;; keyword, and any use of it as an expression is a syntax error. `free-id=?` compares two
;; auxiliary keywords by that name, whatever library they are bound in.
(define <auxiliary-transformer>
  (let* ((rtd (make-record-type-descriptor '<auxiliary-transformer> #f #f #f #f '#((immutable name))))
         (rcd (make-record-constructor-descriptor rtd #f #f)))
    (make-record-type '<auxiliary-transformer> rtd rcd)))

(define make-auxiliary-transformer (record-constructor (record-type-rcd <auxiliary-transformer>)))
(define auxiliary-transformer? (record-predicate (record-type-rtd <auxiliary-transformer>)))
(define auxiliary-transformer-name (record-accessor (record-type-rtd <auxiliary-transformer>) 0))

;; The transformer `define-type` binds the name of a type alias to. PARAMS is a syntax object that
;; lists the `'a` forms of its parameters and BODY the syntax object of the type it stands for. Any use
;; of the name as an expression is a syntax error.
(define <type-alias-transformer>
  (let* ((rtd (make-record-type-descriptor '<type-alias-transformer> #f #f #f #f
                '#((immutable name) (immutable params) (immutable body))))
         (rcd (make-record-constructor-descriptor rtd #f #f)))
    (make-record-type '<type-alias-transformer> rtd rcd)))

(define make-type-alias-transformer (record-constructor (record-type-rcd <type-alias-transformer>)))
(define type-alias-transformer? (record-predicate (record-type-rtd <type-alias-transformer>)))
(define type-alias-transformer-name (record-accessor (record-type-rtd <type-alias-transformer>) 0))
(define type-alias-transformer-params (record-accessor (record-type-rtd <type-alias-transformer>) 1))
(define type-alias-transformer-body (record-accessor (record-type-rtd <type-alias-transformer>) 2))

;; The labels of local auxiliary syntax keywords, mapped to their names. A label is a unique
;; vector, so a keyword is told apart by its label after the environment is gone.
(define auxiliary-labels (make-core-hash-eq))
(define (note-auxiliary-label! label transformer)
  (if (auxiliary-transformer? transformer)
    (core-hash-put! auxiliary-labels label (auxiliary-transformer-name transformer))))

;; The magic library `(srfi 206 all)`: `(only (srfi 206 all) id ...)` binds each ID as an auxiliary
;; syntax keyword named ID, as `(define-auxiliary-syntax id id)` does. The library itself exports
;; nothing; these are the variables that its `only` import sets bind.
(define srfi-206-all-key '(srfi 206 all))
(define srfi-206-all-variables (make-core-hash-eq))
(define (srfi-206-all-variable sym)
  (or (core-hash-ref srfi-206-all-variables sym)
    (let ((var (make-variable
                (make-syntax-transformer sym 'syntax-parameter
                  (cons (make-auxiliary-transformer sym) #f)))))
      (core-hash-put! srfi-206-all-variables sym var)
      var)))

;; The keywords `(capy)` defines that behave as if `define-auxiliary-syntax` defined them.
(define predefined-auxiliary-names '(else => unquote unquote-splicing _ ...))

(define syntax-error #f)

;;; Used by `include` and `define-library`, which read files while expanding.
;; TODO: Make this a proper implementation: right now basically expects `stx` object
;; to have valid source property which is not always the case. Maybe add `include` directly
;; to psyntax?
(define call-with-include-port
  (let ([syntax-dirname
          (lambda (stx)
            (define src (syntax-source stx))
            (define filename (if (vector? src) (vector-ref src 0) (and src (assq-ref src 'filename))))
            (if filename
              (dirname filename)
              #f))])
    (lambda (filename proc)
      (define dir (syntax-dirname filename))
      (define file (syntax->datum filename))
      (define path
        (cond
          [(absolute-path-string? file) file]
          [(string? dir) (string-append dir "/" file)]
          [else file]))
      ;; the file is read while the library expands: a change of it recompiles the library
      (note-compile-dependency! path)
      (let ((obs (current-expansion-observer)))
        (if obs (obs 'include (syntax-sourcev filename) path)))
      (call-with-input-file
        path
        proc))))

;;; The features `cond-expand` tests
(define %cond-expand-features
  ;; This should contain only features that are present in core Guile,
  ;; before loading any modules.
  '(capy
    r5rs
    r6rs
    r7rs
    exact-closed ;; R7RS features.
    ieee-float
    full-unicode
    ratios
    srfi-0 ;; cond-expand itself
    srfi-6 ;; string ports
    srfi-8 ;; `receive` syntax
    srfi-9 ;; define-record-type
    srfi-11 ;; Syntax for receiving multiple values
    srfi-13 ;; string library
    srfi-14 ;; character sets
    srfi-16 ;; case-lambda
    srfi-23 ;; `error` procedure
    srif-26 ;; Notation for Specializing Parameters without Currying
    srfi-24 ;; define-syntax in local lexical scope
    srfi-27 ;; random sources
    srfi-28 ;; basic format strings
    srfi-30 ;; nested multi-line comments
    srfi-34 ;; exception handling for programs
    srfi-36 ;; I/O conditions
    srfi-39 ;; parameterize
    srfi-46 ;; basic syntax-rules extensions
    srfi-48 ;; Intermediate format strings
    srfi-55 ;; require-extension
    srfi-61 ;; general cond clause
    srfi-62 ;; s-expression comments
    srfi-64 ;; A Scheme API for test suites
    srfi-87 ;; => in case clauses
    srfi-98 ;; environment variables
    srfi-105 ;; curly infix expressions
    srfi-124 ;; ephemerons
    srfi-126 ;; R6RS hashtables
    srfi-125 ;; intermediate hashtables
    srfi-128 ;; comparators (reduced)
    srfi-130 ;; Cursor-based string library
    srfi-132 ;; sorting
    srfi-145 ;; assumptions
    srfi-157 ;; Continuation marks
    srfi-180 ;; JSON
    srfi-213 ;; Identifier properties
    srfi-214 ;; Flexvectors
    srfi-257 ;; Simple extendable pattern matcher with backtracking
    srfi-259 ;; Tagged procedures with type safety
    capy-mop)) ;; AMOP-compatible metaobject protocol, see (capy mop)

(set! %cond-expand-features
  (cons (string->symbol (host-os)) %cond-expand-features))
(set! %cond-expand-features
  (cons (string->symbol (host-family)) %cond-expand-features))
(set! %cond-expand-features
  (cons (string->symbol (host-arch)) %cond-expand-features))

(let ((syntax? (env-ref (expansion-env) 'syntax?))
      (make-syntax (env-ref (expansion-env) 'make-syntax))
      (syntax-expression (env-ref (expansion-env) 'syntax-expression))
      (syntax-wrap (env-ref (expansion-env) 'syntax-wrap))
      (syntax-module (env-ref (expansion-env) 'syntax-module))
      (syntax-sourcev (env-ref (expansion-env) 'syntax-sourcev)))

  (define (syntax-pair? x)
    (cond 
      [(syntax? x) (pair? (syntax-expression x))]
      [else (pair? x)]))
  
  (define (modname? n)
    (cond 
      [(syntax? n) (modname? (syntax-expression n))]
      [(symbol? n) #t]
      [(number? n) (exact-nonnegative-integer? n)]
      [else #f]))

  ;; A lightweight pattern matcher in the style of Oleg Kiselyov's pmatch.
  (define-syntax-rule (simple-match e cs ...)
    (let ((v e)) (simple-match-1 v cs ...)))

  (define-syntax simple-match-1
    (syntax-rules ()
      ((_ v) (error "value failed to match" v))
      ((_ v (pat e0 e ...) cs ...)
        (let ((fk (lambda () (simple-match-1 v cs ...))))
          (simple-match-pat v pat (let () e0 e ...) (fk))))))

  (define-syntax simple-match-patv
    (syntax-rules ()
      ((_ v idx () kt kf) kt)
      ((_ v idx (x . y) kt kf)
        (simple-match-pat (vector-ref v idx) x
          (simple-match-patv v (1+ idx) y kt kf)
          kf))))

  (define-syntax simple-match-pat
    (syntax-rules (_ quote unquote ? and or not)
      ((_ v _ kt kf) kt)
      ((_ v () kt kf) (if (null? v) kt kf))
      ((_ v #t kt kf) (if (eq? v #t) kt kf))
      ((_ v #f kt kf) (if (eq? v #f) kt kf))
      ((_ v (and) kt kf) kt)
      ((_ v (and x . y) kt kf)
        (simple-match-pat v x (simple-match-pat v (and . y) kt kf) kf))
      ((_ v (or) kt kf) kf)
      ((_ v (or x . y) kt kf)
        (let ((tk (lambda () kt)))
          (simple-match-pat v x (tk) (simple-match-pat v (or . y) (tk) kf))))
      ((_ v (not pat) kt kf) (simple-match-pat v pat kf kt))
      ((_ v (quote lit) kt kf)
        (if (eq? v (quote lit)) kt kf))
      ((_ v (? proc) kt kf) (simple-match-pat v (? proc _) kt kf))
      ((_ v (? proc pat) kt kf)
        (if (proc v) (simple-match-pat v pat kt kf) kf))
      ((_ v (x . y) kt kf)
        (if (pair? v)
          (let ((vx (car v)) (vy (cdr v)))
            (simple-match-pat vx x (simple-match-pat vy y kt kf) kf))
          kf))
      ((_ v #(x ...) kt kf)
        (if (and (vector? v)
             (eq? (vector-length v) (length '(x ...))))
          (simple-match-patv v 0 (x ...) kt kf)
          kf))
      ((_ v var kt kf) (let ((var v)) kt))))

  (define-syntax-rule (match e cs ...) (simple-match e cs ...))

  ;; In `expansion-error-mode` collect, a form that fails records its diagnostic and expands to a
  ;; `&syntax-error` term so expansion goes on; in `raise` mode the guards only call their code.
  (define <error-form>
    (let* ((rtd (make-record-type-descriptor '<error-form> #f #f #f #f '#((immutable diagnostic))))
           (rcd (make-record-constructor-descriptor rtd #f #f)))
      (make-record-type '<error-form> rtd rcd)))
  ;; What the expansion of a macro use that failed is: `syntax-type` takes it for a form of type
  ;; `error-form`, which `expand-expr` turns into a `&syntax-error` term. DIAGNOSTIC is #f for
  ;; the uses of a macro whose definition failed (the error was reported there).
  (define make-error-form (record-constructor (record-type-rcd <error-form>)))
  (define error-form? (record-predicate (record-type-rtd <error-form>)))
  (define error-form-diagnostic (record-accessor (record-type-rtd <error-form>) 0))

  ;; The transformer a macro whose definition failed is bound to.
  (define (error-transformer x) (make-error-form #f))

  (define (recoverable-condition? c)
    (and (not (compilation-errors-condition? c))
      (or (not (condition? c)) (serious-condition? c))))

  (define (expansion-limit-condition? c)
    (and (condition? c) (diagnostic-info-condition? c)
      (eq? (condition-diagnostic-code c) 'expansion-limit)))

  ;; Calls THUNK, which is expected to return one value. If it raises an object for which
  ;; (CATCH? object) is true, returns the value of (ON-ERROR object) instead, called after the
  ;; stack is unwound. What else is raised goes on to the handlers around.
  (define (call-recovering thunk catch? on-error)
    ((call/1cc
       (lambda (k)
         (with-exception-handler
           (lambda (c)
             (if (catch? c)
               (k (lambda () (on-error c)))
               (raise-continuable c)))
           (lambda ()
             (let ((v (thunk)))
               (lambda () v))))))))

  ;; Calls THUNK, which is expected to return one value. If it raises a condition the expander
  ;; can recover from, records its diagnostic in the sink and returns the value of
  ;; (RECOVER diagnostic) instead, called after the stack is unwound. AT-TOP? is true for the
  ;; recovery point that takes `expansion-limit` errors, the others let them go to it.
  (define (recover-with thunk recover at-top?)
    (let ((sink (collecting-sink)))
      (if sink
        (begin
          (call-recovering thunk
            (lambda (c)
              (and (recoverable-condition? c) (or at-top? (not (expansion-limit-condition? c)))))
            (lambda (c)
              (recover (sink-add-condition! sink c)))))
        (thunk))))

    ;; Records the error of the condition made by `psyntax-violation-condition` (or raises it
  ;; when errors are not collected) and returns its diagnostic, so that the code goes on.
  (define (report-violation! code who msg form sub . options)
    (let ((sink (collecting-sink))
          (c (apply psyntax-violation-condition code who msg form sub options)))
      (if sink
        (sink-add-condition! sink c)
        (raise c))))

  ;; A `&syntax-error` term for the form that failed, with the expansion of some of its subforms
  ;; as far as it is known: CHILDREN is a procedure that returns them (see `expand-children`).
  ;; When errors are not collected this raises, like `psyntax-violation`.
  (define (syntax-error-term/report s children code who msg form sub . options)
    (if (collecting-sink)
      (let ((d (apply report-violation! code who msg form sub options)))
        (make-syntax-error-term s d (children)))
      (apply psyntax-violation code who msg form sub options)))

  (define (no-children) '())

  ;;; The definition that did not expand
  ;;;
  ;;; A top-level form that fails is recovered as a stub when `syntax-type` knows what it defines:
  ;;; it classified it as a `define` or `define-syntax` form (whatever the head is called, a macro
  ;;; may have produced it) and only its shape was wrong. `parse1` watches for that while it
  ;;; classifies a form: the state holds `watch` then, and the definer (kind id . mod) once
  ;;; `syntax-type` has seen it. Nothing is noted for the forms of a body.
  (define (watch-failed-definer!)
    (set-expansion-state-failed-definer! (expansion-state) 'watch))
  (define (stop-watching-failed-definer!)
    (set-expansion-state-failed-definer! (expansion-state) #f))
  ;; The definer noted, (kind id . mod), or #f; the state is cleared.
  (define (take-failed-definer!)
    (let* ((state (expansion-state))
           (d (expansion-state-failed-definer state)))
      (set-expansion-state-failed-definer! state #f)
      (and (pair? d) d)))
  (define (note-failed-definer! kind e w mod)
    (let ((state (expansion-state)))
      (if (expansion-state-failed-definer state)
        (let ((target (definer-target e w mod)))
          (if target
            (set-expansion-state-failed-definer! state (cons kind (cons target mod))))))))
  ;; The identifier a `define` or `define-syntax` form E names, `(define (f . args) ...)` and
  ;; curried forms included, or #f.
  (define (definer-target e w mod)
    (syntax-case (wrap e w mod) ()
      [(_ target . _)
        (let lp ([t #'target])
          (syntax-case t ()
            [(a . _) (lp #'a)]
            [_ (and (id? t) t)]))]
      [_ #f]))

  ;; The subforms of the syntax object E after its first, in the part that is a list.
  (define (rest-forms e)
    (syntax-case e ()
      [(_ . rest)
        (let lp ([x #'rest])
          (syntax-case x ()
            [(a . d) (cons #'a (lp #'d))]
            [_ '()]))]
      [_ '()]))

  ;; The expansion of the forms among FORMS that are lists or identifiers, in an expression
  ;; context, leaving out what cannot be expanded (it is reported).
  (define (expand-children forms r w mod)
    (let lp ((forms forms) (out '()))
      (cond
        ((null? forms) (reverse out))
        (else
          (let* ((f (car forms))
                 (d (if (syntax? f) (syntax-expression f) f)))
            (if (or (pair? d) (symbol? d))
              (let ((t (recover-with (lambda () (expand f r w mod)) (lambda (d) #f) #f)))
                (lp (cdr forms) (if t (cons t out) out)))
              (lp (cdr forms) out)))))))

  ;; The expansion of the expression E, or a `&syntax-error` term at the span S when it cannot be
  ;; expanded.
  (define (expand/recover e r w mod s)
    (if (collecting-sink)
      (recover-with
        (lambda () (expand e r w mod))
        (lambda (d) (make-syntax-error-term s d '()))
        #t)
      (expand e r w mod)))

  ;; R8: the macro uses one top-level form may have, and the macro uses that expand into a macro
  ;; use, one after the other
  ;; (the limits are in units.scm)
  (define (refill-expansion-fuel!)
    (set-expansion-state-fuel! (expansion-state) expansion-fuel-limit))
  (define (charge-expansion-fuel! e)
    (let* ((state (expansion-state))
           (left (- (expansion-state-fuel state) 1)))
      (set-expansion-state-fuel! state left)
      (if (or (< left 0) (> (macro-expansion-depth) macro-chain-limit))
      (begin
        (refill-expansion-fuel!)
        (psyntax-violation 'expansion-limit #f
          "macro expansion does not end: too many expansions of macros"
          e #f
          'notes '("a macro that expands into a use of itself never ends"))))))

  (define (top-level-eval exp env)
    (if (and (collecting-sink) (term-contains-errors? exp))
      #f
      (primitive-eval exp)))
  (define (local-eval exp env) (primitive-eval exp))

  (define nil (list "nil"))

  (define (global-extend type sym val)
    (env-define! (expansion-env) sym (make-syntax-transformer sym type val)))
  ;; Generated scaffolding (`regen`, `gen-clause` dispatchers) is sourceless
  ;; BY POLICY, not by accident: stamping it with a use-site span would
  ;; mis-attribute it (Chez `d->s` precedent). P1 teaches lookups to report
  ;; such spans as generated instead of inheriting a neighbor.
  (define no-source #f)
  (define macro-expansion-stack-key '|macro-expansion-stack 5ddbd8ce-0ba4-4715-a609-daf4271c8a61|)
  ;; how many frames the stack has, kept beside it so that it is not counted
  (define macro-expansion-depth-key '|macro-expansion-depth 5ddbd8ce-0ba4-4715-a609-daf4271c8a62|)
  (define (sourcev-ref s index default)
    (if (and (vector? s) (< index (vector-length s)))
      (vector-ref s index)
      default))
  (define (sourcev-filename s) (sourcev-ref s 0 #f))
  (define (sourcev-line s) (sourcev-ref s 1 #f))
  (define (sourcev-column s) (sourcev-ref s 2 #f))
  (define (sourcev-end-line s) (sourcev-ref s 3 #f))
  (define (sourcev-end-column s) (sourcev-ref s 4 #f))
  (define (sourcev-start-byte s) (sourcev-ref s 5 #f))
  (define (sourcev-end-byte s) (sourcev-ref s 6 #f))
  (define (sourcev-origin s) (sourcev-ref s 7 #f))
  (define (sourcev-related-spans s) (sourcev-ref s 8 #f))
  (define sourcev->alist
    (lambda (sourcev)
      (letrec* ((maybe-acons (lambda (k v tail) (if v (acons k v tail) tail))))
        (and sourcev
          (maybe-acons 'related-spans
            (let ((spans (sourcev-related-spans sourcev)))
              (and (not (null? spans)) spans))
            (maybe-acons 'origin (sourcev-origin sourcev)
              (maybe-acons 'end-byte (sourcev-end-byte sourcev)
                (maybe-acons 'start-byte (sourcev-start-byte sourcev)
                  (maybe-acons 'end-column (sourcev-end-column sourcev)
                    (maybe-acons 'end-line (sourcev-end-line sourcev)
                      (maybe-acons
                        'filename
                        (sourcev-filename sourcev)
                        (list (cons 'line (sourcev-line sourcev)) (cons 'column (sourcev-column sourcev))))))))))))))
  (define (current-macro-expansion-stack)
    (continuation-mark-set-first
      (current-continuation-marks)
      macro-expansion-stack-key
      '()))
  (define (macro-expansion-depth)
    (continuation-mark-set-first (current-continuation-marks) macro-expansion-depth-key 0))
  (define (with-macro-expansion-frame frame thunk)
    (call-with-continuation-mark macro-expansion-stack-key
      (cons frame (current-macro-expansion-stack))
      (lambda ()
        (call-with-continuation-mark macro-expansion-depth-key (+ 1 (macro-expansion-depth))
          thunk))))
  ;; NAME is the identifier a value is bound to (a syntax object for the binders of `let`,
  ;; `letrec`, `letrec*` and bodies, which keep their identifiers in the term) or its symbol.
  (define maybe-name-value
    (lambda (name val)
      (if (proc? val)
        (let ((meta (proc-meta val)))
          (if (assq 'name meta)
            val
            (make-proc (term-src val) (proc-args val) (proc-body val)
              (acons 'name (if (syntax? name) (syntax->datum name) name) meta) (proc-ids val))))
        val)))
  ;;; The expansion observer, `current-expansion-observer`: #f, or a procedure called as
  ;;; (obs EVENT arg ...) at each event site (scope, bind, ref, literal, macro-step, data, role,
  ;;; import-*, ...). A site reads it once and does nothing more when it is #f.
  ;;;
  ;;; The scope that is current is a continuation mark, so it ends with the expansion of its form.
  (define scope-mark-key '|expansion-scope 5ddbd8ce-0ba4-4715-a609-daf4271c8a63|)

  (define (current-scope obs)
    (or (continuation-mark-set-first (current-continuation-marks) scope-mark-key #f)
      (obs 'unit (unit-key (current-unit)) #f 'program)))

  (define (call-with-scope obs kind extent thunk)
    (let ((id (obs 'scope (current-scope obs) extent kind)))
      (call-with-continuation-mark scope-mark-key id thunk)))

  ;; The map of F over LIST with the scope ID current, when it is not #f: the right-hand sides of a
  ;; `let` are not in the scope of its variables.
  (define (map-in-scope id f list)
    (if id
      (map (lambda (x) (call-with-continuation-mark scope-mark-key id (lambda () (f x)))) list)
      (map f list)))

  ;; BODY in a scope of KIND over the span EXTENT; OBS is the observer, or #f.
  (define-syntax-rule (in-scope (obs kind extent) body ...)
    (let ((obs (current-expansion-observer)))
      (if obs
        (call-with-scope obs kind extent (lambda () body ...))
        (let () body ...))))

  ;; The mark of a macro expansion is a vector, the unique name of the expansion; `top` and the
  ;; anti-mark are not. An identifier with such a mark was written by a macro.
  (define (macro-marks? marks)
    (and (pair? marks) (or (vector? (car marks)) (macro-marks? (cdr marks)))))
  (define (id-introduced? id w)
    (call-with-values
      (lambda () (id-sym-name&marks id w))
      (lambda (name marks) (macro-marks? marks))))

  (define (observe-binder! obs id var form w)
    (obs 'bind var (id-sym-name id) 'lexical (source-annotation id) form (current-scope obs)
      (id-introduced? id w)))
  (define (observe-binders! obs ids vars form w)
    (let lp ((ids ids) (vars vars))
      (if (and (pair? ids) (pair? vars))
        (begin
          (observe-binder! obs (car ids) (car vars) form w)
          (lp (cdr ids) (cdr vars))))))
  (define (observe-pattern-binders! obs ids vars pat)
    (let ((form (source-annotation pat)))
      (let lp ((ids ids) (vars vars))
        (if (pair? ids)
          (begin
            (obs 'bind (car vars) (id-sym-name (car ids)) 'pattern-variable
              (source-annotation (car ids)) form (current-scope obs)
              (id-introduced? (car ids) empty-wrap))
            (lp (cdr ids) (cdr vars)))))))
  (define (observe-macro-binder! obs id label form w)
    (obs 'bind label (id-sym-name id) 'macro (source-annotation id) form (current-scope obs)
      (id-introduced? id w)))
  (define (observe-lexical-ref! obs span var write? introduced? . operator?)
    (obs 'ref span 'lexical var write? introduced? #f #f #f (pair? operator?)))
  ;; VALUE and MOD are what the global was built from: the name it was written as, and the module
  ;; it is looked up in.
  (define (observe-global-ref! obs span key name write? introduced? value mod . operator?)
    (let ((kind (if (equal? key (unit-key (current-unit))) 'global 'import)))
      (obs 'ref span kind (cons key name) write? introduced?
        (and (eq? kind 'import) (own-environment? mod)
          (observed-via obs (if (syntax? value) (syntax-expression value) value)))
        #f
        (and (eq? kind 'global) (current-scope obs))
        (pair? operator?))))

  ;; The KIND and TARGET of a `ref` for the identifier ID in the wrap W, as `resolve-identifier`
  ;; finds its binding: `lexical` and the label or variable, or `global` or `import` and `(key . name)`.
  (define (observed-binding id w mod)
    (define (global mod sym)
      (let ((origin (or (cond
                          ((not mod) (env-origin (expansion-env) sym))
                          ((equal? mod '(primitive)) #f)
                          (else (env-origin (resolve-env (cdr mod) #t #t) sym)))
                        (cons (unit-key (current-unit)) sym))))
        (let ((kind (if (equal? (car origin) (unit-key (current-unit))) 'global 'import)))
          (values kind origin (and (eq? kind 'import) (own-environment? mod) sym)))))
    (let ((n (id-var-name id w mod)))
      (cond
        ((global-property-label? n)
          (global (global-property-label-module n) (global-property-label-symbol n)))
        ((syntax? n)
          (if (eq? n id)
            (observed-binding (syntax-expression n) (syntax-wrap n) (or (syntax-module n) mod))
            (observed-binding n w mod)))
        ((symbol? n) (global (or (and (syntax? id) (syntax-module id)) mod) n))
        (else (values 'lexical n #f)))))
  ;; Whether MOD, the module an identifier is looked up in, is the environment being expanded.
  (define (own-environment? mod)
    (or (not mod)
      (and (pair? mod) (not (eq? (car mod) 'primitive)) (equal? (cdr mod) (unit-key (current-unit))))))
  ;; The ids of the import sites of the unit that provide the name SYM, or #f.
  (define (observed-via obs sym)
    (and (symbol? sym) (obs 'via (unit-key (current-unit)) sym)))
  ;; Tells OBS that the identifier ID, at SPAN, is a use of the keyword, literal or pattern literal
  ;; it resolves to, by EVENT (`ref` or `literal`).
  (define (observe-keyword! obs event span id w mod)
    (if (vector? span)
      (call-with-values
        (lambda () (observed-binding id w mod))
        (lambda (kind target sym)
          (if (eq? event 'ref)
            (obs 'ref span kind target #f (id-introduced? id w) (observed-via obs sym) #t
              (and (eq? kind 'global) (current-scope obs)))
            (obs 'literal span kind target (id-introduced? id w) (observed-via obs sym)))))))
  ;; The keywords `syntax-type` classifies a form by that nothing else of the expansion reads again.
  (define (observe-special-keyword! type e w mod)
    (if (and (current-expansion-observer)
          (memq type '(local-syntax begin export re-export export! export-syntax re-export-syntax
                       import require provide library library-unit define-library
                       include-library-declarations define-property declare-role declare-type define-syntax
                       define-syntax-parameter define)))
      (observe-keyword-head! e w mod)))
  ;; SPAN when it is that of text the user wrote, else #f: a form a macro made has the span of the
  ;; use it came from.
  (define (written-span span)
    (and (vector? span) (not (eq? (vector-ref span 7) 'macro)) span))
  ;; Tells OBS the datum D, which a `quote` or a `quote-syntax` under the wrap W consumes unexpanded,
  ;; as data of KIND. A datum that has its own span is one region; one a macro built is told by what
  ;; it was built from, since the span it has is the macro's.
  (define (observe-datum! obs d kind w)
    (let* ((span (written-span (source-annotation d)))
           (introduced? (id-introduced? d w))
           (x (if (syntax? d) (syntax-expression d) d)))
      (cond
        ((and span (not (and introduced? (or (pair? x) (vector? x)))))
          (obs 'data span kind introduced? '()))
        ((pair? x)
          (let lp ((x x))
            (cond
              ((pair? x) (observe-datum! obs (car x) kind w) (lp (cdr x)))
              ((null? x) #f)
              (else (observe-datum! obs x kind w)))))
        ((vector? x) (observe-datum! obs (vector->list x) kind w)))))
  (define (quasiquote-holes template)
    (let walk ((x template) (level 0) (out '()))
      (let ((x (if (syntax? x) (syntax-expression x) x)))
        (cond
          ((pair? x)
            (let ((head (let ((h (car x))) (and (id? h) (id-sym-name h)))))
              (cond
                ((and (memq head '(unquote unquote-splicing)) (pair? (cdr x)))
                  (if (= level 0)
                    (cons (source-annotation (cadr x)) out)
                    (walk (cdr x) (- level 1) out)))
                ((and (eq? head 'quasiquote) (pair? (cdr x)))
                  (walk (cdr x) (+ level 1) out))
                (else (walk (cdr x) level (walk (car x) level out))))))
          ((vector? x) (walk (vector->list x) level out))
          (else out)))))
  (define (syntax-template-holes template r mod)
    (let walk ((x template) (out '()))
      (syntax-case x ()
        ((a . d) (walk #'d (walk #'a out)))
        (#(v ...) (walk #'(v ...) out))
        (id
          (id? #'id)
          (call-with-values
            (lambda () (resolve-identifier #'id empty-wrap r mod #f))
            (lambda (type value mod)
              (if (eq? type 'syntax) (cons (source-annotation #'id) out) out))))
        (_ out))))
  ;; Tells the observer what `(declare-role id role detail ...)`, the form E under the wrap W, says,
  ;; unless a macro wrote ID: nothing the user sees is named by it. LABEL->VAR gives the variable
  ;; of the local binding that has a label.
  (define (observe-role! e w mod label->var)
    (let ((obs (current-expansion-observer)))
      (if obs
        (syntax-case e ()
          [(_ id role detail ...)
            (and (id? #'id) (id? #'role) (not (id-introduced? #'id w)))
            (let lp ((details (syntax->list* #'(detail ...))) (out '()) (derivation #f))
              (if (null? details)
                (obs 'role (role-target #'id w mod label->var) (id-sym-name #'role)
                  (reverse out) derivation (source-annotation #'id))
                (syntax-case (car details) ()
                  [(key value ...)
                    (id? #'key)
                    (let ((values* (syntax->list* #'(value ...))))
                      (if (eq? (id-sym-name #'key) 'derivation)
                        (lp (cdr details) out (map role-part values*))
                        (lp (cdr details)
                          (cons (cons (id-sym-name #'key)
                                  (map (lambda (v) (role-value v w mod label->var)) values*))
                            out)
                          derivation)))]
                  [_ (lp (cdr details) out derivation)])))]
          [_ #f]))))
  (define (role-target id w mod label->var)
    (call-with-values
      (lambda () (observed-binding id w mod))
      (lambda (kind target sym) (if (eq? kind 'lexical) (label->var target) target))))
  (define (role-value v w mod label->var)
    (syntax-case v ()
      [(q x)
        (and (id? #'q) (eq? (id-sym-name #'q) 'quote))
        (if (id? #'x)
          (list 'name (id-sym-name #'x) (source-annotation #'x))
          (list 'datum (strip #'x)))]
      [id
        (id? #'id)
        (call-with-values
          (lambda () (observed-binding #'id w mod))
          (lambda (kind target sym)
            (list 'binding kind (if (eq? kind 'lexical) (label->var target) target))))]
      [_ (list 'datum (strip v))]))
  ;; A part of the name a definer derived: a string, or the identifier whose name it took.
  (define (role-part v)
    (if (id? v)
      (list 'name (id-sym-name v) (source-annotation v))
      (strip v)))
  (define (label->var-in labels bindings r)
    (lambda (label)
      (let lp ((labels labels) (bindings bindings))
        (cond
          ((pair? labels)
            (if (eq? (car labels) label)
              (if (eq? (binding-type (car bindings)) 'lexical) (binding-value (car bindings)) label)
              (lp (cdr labels) (cdr bindings))))
          (else
            (let ((b (assq-ref r label)))
              (if (and b (eq? (binding-type b) 'lexical)) (binding-value b) label)))))))
  ;;; Type declarations
  ;;;
;;; `(declare-type KIND operand ...)` is what the forms of `(capy types)` expand to; it expands to
;;; nothing. The forms stay syntax objects until their body is parsed, then `(core types declarations)`
;;; checks them. `(annotate-type KIND expr form)` is the same for `ann` and `cast`, and expands to EXPR.

  (define (type-library-procedure name)
    (env-ref (global-environment '(core types declarations)) name))

  ;; Tells OBS the use of the name ID in a type declaration, as a keyword when KEYWORD?.
  (define (observe-name-ref! obs id mod keyword?)
    (let ((span (and obs (written-span (source-annotation id)))))
      (if span
        (call-with-values
          (lambda () (observed-binding id empty-wrap mod))
          (lambda (kind target sym)
            (obs 'ref span kind target #f (id-introduced? id empty-wrap) (observed-via obs sym) keyword?
              (and (eq? kind 'global) (current-scope obs))))))))

  ;; The span of the declaration WHOLE, whose span is S: the text the user wrote when a macro made
  ;; the form.
  (define (declaration-span whole s)
    (let ((span (source-annotation whole)))
      (or (written-span span)
        (and (vector? span) (> (vector-length span) 8) (pair? (vector-ref span 8))
          (car (vector-ref span 8)))
        s)))

  ;; Adds the annotation of ID, of KIND, with the TYPE and DETAILS at SPAN, to the table of UNIT
  ;; and tells the observer.
  (define (record-type-annotation! unit id kind type details span)
    (if unit
      (begin
        (unit-add-type! unit (vector id kind type details span))
        (let ((obs (current-expansion-observer)))
          (if obs (obs 'annotation (unit-key unit) id kind type details span))))))

  ;; Whether a name that resolved to TYPE and VALUE in MOD is bound to something a type can be named
  ;; after.
  (define (type-name-bound? type value mod)
    (case type
      ((global)
        (let ((sym (if (syntax? value) (syntax-expression value) value)))
          (if (and (pair? mod) (eq? (car mod) 'primitive))
            #t
            (if (env-binding
                  (if (own-environment? mod) (expansion-env) (resolve-env (cdr mod) #t #t))
                  sym)
              #t
              #f))))
      ((displaced-lexical) #f)
      (else #t)))

  ;; The symbols of the parameters of an alias, or #f when PARAMS is not a list of `'a` forms.
  (define (type-alias-parameters params)
    (let lp ((params params) (out '()))
      (syntax-case params ()
        (() (reverse out))
        (((q p) . rest)
          (and (id? #'q) (eq? (id-sym-name #'q) 'quote) (id? #'p))
          (lp #'rest (cons (id-sym-name #'p) out)))
        (_ #f))))

  ;; The type syntax FORMS as the datum `(core types declarations)` takes, in the scope R and
  ;; module MOD.
  ;; A name that is a type alias is replaced by a symbol of its own that stands for an entry of the
  ;; second value, a list of #(symbol name parameters body). The third value lists the names bound
  ;; to something else, the fourth the pairs (datum . syntax) of the parts of the datum.
  (define (convert-type-forms forms r mod)
    (let ((aliases '()) (bound '()) (origins '()) (obs (current-expansion-observer)))
      (define (note! datum syntax)
        (set! origins (cons (cons datum syntax) origins))
        datum)
      (define (alias-entry transformer)
        (cond
          ((assq transformer aliases) => cdr)
          (else
            (let ((entry (vector (gensym "alias") (type-alias-transformer-name transformer)
                          (type-alias-parameters (type-alias-transformer-params transformer)) #f)))
              (set! aliases (cons (cons transformer entry) aliases))
              (vector-set! entry 3 (convert (type-alias-transformer-body transformer)))
              entry))))
      (define (convert-id id)
        (call-with-values
          (lambda () (resolve-identifier id empty-wrap r mod #f))
          (lambda (type value id-mod)
            (cond
              ((and (eq? type 'macro) (type-alias-transformer? (car value)))
                (observe-name-ref! obs id mod #t)
                (note! (vector-ref (alias-entry (car value)) 0) id))
              (else
                (if (type-name-bound? type value id-mod)
                  (begin
                    (observe-name-ref! obs id mod #f)
                    (set! bound (cons (id-sym-name id) bound))))
                (note! (id-sym-name id) id))))))
      (define (convert x)
        (syntax-case x ()
          ((head . rest)
            (and (id? #'head) (memq (id-sym-name #'head) '(quote singleton)))
            (note! (strip x) x))
          ((a . d) (note! (cons (convert #'a) (convert #'d)) x))
          (() '())
          (id (id? #'id) (convert-id #'id))
          (_ (note! (strip x) x))))
      (let ((datum (convert forms)))
        (values datum (map cdr aliases) bound (reverse origins)))))

  ;; What the checker says of the type syntax FORMS in the scope R and module MOD, from its procedure
  ;; PROC: the list (kind type details) it returns, or a violation of the form WHOLE, at the part of
  ;; FORMS that is wrong.
  (define (check-type-forms who whole forms r mod proc)
    (call-with-values
      (lambda () (convert-type-forms forms r mod))
      (lambda (datum aliases bound origins)
        (let ((result ((type-library-procedure proc) datum aliases bound)))
          (if (eq? (car result) 'ok)
            (cdr result)
            (let* ((at (let lp ((origins origins))
                         (and (pair? origins)
                           (if (eqv? (caar origins) (cadddr result)) (cdar origins) (lp (cdr origins))))))
                   (at (and at (written-span (source-annotation at)) at)))
              (psyntax-violation (cadr result) who (caddr result) whole (or at whole))))))))

;; Checks the declarations PENDING, `declare-type` forms as #(form wrap span module env unit) in the
;; order met, once their code is parsed. DEFINES? tells whether an identifier is defined by that
;; code, LABEL->VAR gives the variable of a body binding, TOP? is true at the top level.
  (define (check-type-declarations! pending defines? label->var top?)
    (for-each
      (lambda (d)
        (recover-with
          (lambda () (check-type-declaration! d defines? label->var top?))
          (lambda (diagnostic) #f)
          top?))
      pending))

  ;; Adds what the declaration D says to the table of its unit, or raises a violation for what is
  ;; wrong with it.
  (define (check-type-declaration! d defines? label->var top?)
    (let* ((e (vector-ref d 0)) (w (vector-ref d 1)) (s (vector-ref d 2)) (mod (vector-ref d 3))
           (r (vector-ref d 4)) (unit (vector-ref d 5))
           (whole (source-wrap e w s mod))
           (span (declaration-span whole s)))
      (define (violation code who message sub . options)
        (apply psyntax-violation code who message whole sub options))
      (define (record! id kind type details)
        (record-type-annotation! unit id kind type details span))
      (syntax-case whole ()
        ((_ kind . operands)
          (id? #'kind)
          (case (id-sym-name #'kind)
            ((declaration)
              (syntax-case #'operands ()
                ((id)
                  (id? #'id)
                  (violation 'type/malformed ': "a declaration needs a type" #'id))
                ((id form ...)
                  (id? #'id)
                  (let ((target (role-target #'id empty-wrap mod label->var)))
                    (if (not (defines? #'id mod))
                      (violation 'type/orphan ': "declaration of a name that is not defined here" #'id))
                    (let ((previous (and unit (unit-declaration unit target))))
                      (if previous
                        (violation 'type/duplicate ': "name declared twice" #'id
                          'labels (list (list (vector-ref previous 4) 'secondary "first declared here")))))
                    (observe-name-ref! (current-expansion-observer) #'id mod #f)
                    (let ((result (check-type-forms ': whole #'(form ...) r mod 'check-declaration)))
                      (record! target (car result) (cadr result) (caddr result)))))
                (_ (violation 'type/malformed ': "a declaration needs a name" whole))))
            ((alias)
              (syntax-case #'operands ()
                ((spec body)
                  (let-values (((id params)
                                (syntax-case #'spec ()
                                  (id (id? #'id) (values #'id '()))
                                  ((id . params)
                                    (and (id? #'id) (type-alias-parameters #'params))
                                    (values #'id (type-alias-parameters #'params)))
                                  (_ (violation 'type/malformed 'define-type
                                       "an alias is a name, or a name and parameters written 'a" #'spec)))))
                    (call-with-values
                      (lambda () (resolve-identifier id empty-wrap r mod #f))
                      (lambda (type value id-mod)
                        (if (and (eq? type 'macro) (type-alias-transformer? (car value)))
                          (let ((result (check-type-forms 'define-type whole id r mod 'check-alias)))
                            (record! (role-target id empty-wrap mod label->var) 'alias (cadr result)
                              (caddr result))))))))
                (_ (violation 'type/malformed 'define-type "an alias is a name and a type" whole))))
            ((typing)
              (syntax-case #'operands ()
                ((level)
                  (id? #'level)
                  (begin
                    (if (not top?)
                      (violation 'type/malformed 'typing "typing is declared for a library or program" whole))
                    (if (not (memq (id-sym-name #'level) '(off check infer strict)))
                      (violation 'type/malformed 'typing "the typing level is off, check, infer or strict"
                        #'level))
                    (if (and unit (unit-typing unit))
                      (violation 'type/duplicate 'typing "typing declared twice" whole))
                    (record! #f 'typing (id-sym-name #'level) '())))
                (_ (violation 'type/malformed 'typing "typing takes a level" whole))))
            (else (violation 'type/malformed 'declare-type "bad type declaration" whole))))
        (_ (violation 'type/malformed 'declare-type "bad type declaration" whole)))))

  ;; `(annotate-type KIND expr form)`: the static assertion `ann` or the checked `cast`. Both are
  ;; the expression EXPR for the compiler.
  (define (expand-annotate-type e r w s mod)
    (let* ((whole (source-wrap e w s mod))
           (span (declaration-span whole s)))
      (syntax-case whole ()
        ((_ kind expr form)
          (and (id? #'kind) (memq (id-sym-name #'kind) '(ann cast)))
          (let ((result (check-type-forms (id-sym-name #'kind) whole #'(form) r mod 'check-annotation)))
            (record-type-annotation! (current-unit) #f (id-sym-name #'kind) (cadr result) '() span)
            (expand #'expr r empty-wrap mod)))
        (_ (psyntax-violation 'type/malformed 'ann "an annotation is an expression and a type" whole)))))

  ;; Whether the identifier ID, in the module MOD, is defined by the top-level code whose ribcage is
  ;; RIBCAGE.
  (define (ribcage-defines? ribcage id mod)
    (let ((n (id-var-name id empty-wrap mod)))
      (let lp ((labels (ribcage-labels ribcage)))
        (and (pair? labels)
          (let ((entry (label/pl->label (car labels))))
            (or (eq? entry n) (and (pair? entry) (eq? (cdr entry) n)) (lp (cdr labels))))))))

  ;; Tells OBS the `cond-expand` CLAUSES not taken; REASON is `condition` (requirement false) or
  ;; `unreached` (after the taken clause).
  (define (observe-inactive-clauses! clauses reason)
    (let ((obs (current-expansion-observer)))
      (if obs
        (for-each
          (lambda (clause)
            (let ((span (source-annotation clause)))
              (if (vector? span) (obs 'inactive span reason))))
          (syntax->list* clauses)))))
  (define (observe-keyword-head! e w mod)
    (let ((obs (current-expansion-observer)))
      (if obs
        (let ((head (if (pair? e) (car e) e)))
          (if (id? head)
            (observe-keyword! obs 'ref (source-annotation head) head w mod))))))

  (define (build-primref src name) (make-primref src name))
  (define (build-void s) (make-void s))
  (define (analyze-variable mod var modref-cont bare-cont)
    (match mod
      [#f (bare-cont #f var)]
      [('public . mod) (modref-cont mod var #t)]
      [((or 'private 'hygiene) . mod)
        (if (equal? mod (env-key (expansion-env)))
          (bare-cont mod var)
          (modref-cont mod var #f))]
      [('primitive . _)
        (psyntax-violation 'scope/primitive-operand #f "primitive not in operator position" var)]))

  ;; Globals are built as `global-ref` and `global-set` terms on the slots of the unit
  ;; being expanded (see lib/boot/units.scm). The unit gives the slot of a variable from
  ;; the owner of its binding in the environment, `(key . sym)`; the term names the
  ;; same owner, which is how code that runs while the unit is expanded finds the
  ;; variable.
  (define (build-global-definition src mod var id exp)
    (let* ((exp (maybe-name-value var exp))
           (unit (current-unit))
           (env (unit-env unit)))
      (if (and (namespace? env) (env-frozen? env))
        (psyntax-violation 'scope/immutable-environment #f "cannot define in an immutable environment" var))
      (let ((slot (unit-definition-slot! unit var)))
        (make-global-set src (car slot) (cadr slot) (caddr slot) exp id))))
  (define (build-global-reference src var mod)
    (analyze-variable
      mod
      var
      (lambda (key var public?)
        (build-global-ref src key var public?))
      (lambda (key var)
        (build-global-ref src #f var #f))))
  (define (build-global-ref src key var public?)
    (let ((slot (unit-binding-slot (current-unit) key var public? src)))
      (make-global-ref src (car slot) (cadr slot) (caddr slot))))
  (define (build-global-assignment src var val mod)
    (let ((exp (maybe-name-value var val)))
      (analyze-variable
        mod
        var
        (lambda (key var public?)
          (build-global-set* src key var public? exp))
        (lambda (key var)
          (build-global-set* src #f var #f exp)))))
  (define (build-global-set* src key var public? exp)
    (let ((slot (unit-assignment-slot (current-unit) key var public? src)))
      (make-global-set src (car slot) (cadr slot) (caddr slot) exp)))
  (define (build-primcall src name args)
    (make-primcall src name args))
  (define (build-simple-lambda src ids vars meta exp)
    (make-proc src vars exp meta ids))
  (define (expand-simple-lambda e r w s mod req rest meta body)
    (define ids (if rest (append req (list rest)) req))
    (define req-vars (map gen-var req))
    (define rest-var (if rest (gen-var rest) '()))
    (define vars (append req-vars (list rest-var)))
    (define labels (gen-labels ids))

    (in-scope (obs 'lambda s)
      (if obs
        (observe-binders! obs ids (if rest (append req-vars (list rest-var)) req-vars) s w))
      (build-simple-lambda
        s
        ids
        (if (null? req-vars) rest-var (append req-vars rest-var))
        meta
        (expand-body
          body
          (source-wrap e w s mod)
          (extend-var-env labels vars r)
          (make-binding-wrap ids labels w)
          mod))))
  (define (build-sequence src exps)
    (match exps
      ((tail) tail)
      ((head . tail)
        (make-sequence src head (build-sequence #f tail)))))
  (define (build-let src ids vars val-exps body-exp)
    (match (map maybe-name-value ids val-exps)
      (() body-exp)
      (val-exps
        (make-let src 'let ids vars val-exps body-exp))))

  (define (build-let* src ids vars val-exps body-exp)
    (let* ((v (map maybe-name-value ids val-exps)))
      (cond
        ((null? v) body-exp)
        (else
          (make-let src 'let* ids vars v body-exp)))))
  (define (build-letrec src ids vars val-exps body-exp)
    (let* ((v (map maybe-name-value ids val-exps)))
      (cond
        ((null? v) body-exp)
        (else
          (make-let src 'letrec ids vars v body-exp)))))
  (define (build-letrec* src ids vars val-exps body-exp)
    (let* ((v (map maybe-name-value ids val-exps)))
      (cond
        ((null? v) body-exp)
        (else
          (make-let src 'letrec* ids vars v body-exp)))))
  (define (build-lexical-reference src name sym)
    (make-lref src name sym))
  (define (build-lexical-assignment src name sym value)
    (make-lset src name sym value))
  (define (build-call src rator rands)
    (make-application src rator rands))
  (define (build-conditional src test-exp then-exp else-exp)
    (make-if src test-exp then-exp else-exp))
  (define (build-data src val)
    (make-constant src val))

  (define (build-named-let src ids vars val-exps body-exp)
    (match vars
      ((f . vars)
        (match ids
          ((f-name . ids)
            (let ((proc (build-simple-lambda src ids vars '() body-exp)))
              (make-let
                src
                'letrec
                (list f-name)
                (list f)
                (list (maybe-name-value f-name proc))
                (build-call
                  src
                  (build-lexical-reference src f-name f)
                  (map maybe-name-value ids val-exps)))))))))
  (define (gen-lexical id) (unit-gensym (current-unit) (symbol->string id)))
  (define (source-annotation x) (if (syntax? x) (syntax-sourcev x) (datum-sourcev x)))

  (define-syntax make-binding
    (syntax-rules (quote)
      ((_ type value) (cons type value))
      ((_ 'type) '(type))
      ((_ type) (cons type '()))))

  (define (binding-type x) (car x))
  (define (binding-value x) (cdr x))
  (define null-env '())
  (define (extend-env labels bindings r)
    (cond
      ((null? labels) r)
      ((pair? labels)
        (let ((label (car labels)) (labels (cdr labels)))
          (let ((binding (car bindings)) (bindings (cdr bindings)))
            (extend-env labels bindings (acons label binding r)))))))
  (define (extend-var-env labels vars r)
    (cond
      ((null? labels) r)
      ((pair? labels)
        (let ((label (car labels)) (labels (cdr labels)))
          (let ((var (car vars)) (vars (cdr vars)))
            (extend-var-env labels vars (acons label (cons 'lexical var) r)))))))
  ;; Local macro definitions are expanded in a "macros only" environment:
  ;; they may refer to other local macros, but not to ordinary lexical
  ;; identifiers from the surrounding scope.
  (define (macros-only-env r)
    (match r
      (() '())
      ((a . r)
       (match a
         ((k . ((or 'macro 'syntax-parameter 'ellipsis) . _))
          (cons a (macros-only-env r)))
         (_
          (macros-only-env r))))))

  (define (nonsymbol-id? x) (and (syntax? x) (symbol? (syntax-expression x))))
  (define (id? x)
    (cond
      ((symbol? x) #t)
      ((syntax? x) (symbol? (syntax-expression x)))
      (else #f)))
  (define (syntax-car x)
    (if (syntax? x)
      (let ((e (syntax-expression x))
            (w (syntax-wrap x))
            (m (syntax-module x))
            (s (syntax-sourcev x)))
        (make-syntax (car e) w m s))
      (car x)))
  (define (syntax-cdr x)
    (if (syntax? x)
      (let ((e (syntax-expression x))
            (w (syntax-wrap x))
            (m (syntax-module x))
            (s (syntax-sourcev x)))
        (make-syntax (cdr e) w m s))
      (cdr x)))
  (define (id-sym-name x) (if (syntax? x) (syntax-expression x) x))
  (define (id-sym-name&marks x w)
    (if (syntax? x)
      (values (syntax-expression x) (join-marks (wrap-marks w) (wrap-marks (syntax-wrap x))))
      (values x (wrap-marks w))))
  (define (make-wrap marks subst) (cons marks subst))
  (define (wrap-marks w) (car w))
  (define (wrap-subst w) (cdr w))

  ;; The unique names of marks and labels count in the unit being expanded, so they do
  ;; not depend on what else the process expanded before.
  (define (gen-unique) (unit-unique (current-unit)))

  (define (gen-label) (gen-unique))
  (define (gen-labels ls)
    (cond
      ((null? ls) '())
      (else (cons (gen-label) (gen-labels (cdr ls))))))
  (define (make-ribcage symnames marks labels) (vector 'ribcage symnames marks labels))
  (define (ribcage-symnames r) (vector-ref r 1))
  (define (ribcage-marks r) (vector-ref r 2))
  (define (ribcage-labels r) (vector-ref r 3))
  (define (set-ribcage-symnames! r v) (vector-set! r 1 v))
  (define (set-ribcage-marks! r v) (vector-set! r 2 v))
  (define (set-ribcage-labels! r v) (vector-set! r 3 v))

  (define empty-wrap '(()))
  (define top-mark '(top))
  (define top-wrap '((top)))
  (define top-wrap-v '#((top)))
  (define the-anti-mark #f)
  (define (anti-mark w) (make-wrap (cons the-anti-mark (wrap-marks w)) (cons 'shift (wrap-subst w))))
  (define (new-mark) (gen-unique))
  (define (make-empty-ribcage) (make-ribcage '() '() '()))
  (define (extend-ribcage! ribcage id label)
    (set-ribcage-symnames! ribcage (cons (syntax-expression id) (ribcage-symnames ribcage)))
    (set-ribcage-marks! ribcage (cons (wrap-marks (syntax-wrap id)) (ribcage-marks ribcage)))
    (set-ribcage-labels! ribcage (cons label (ribcage-labels ribcage))))

  ;; A ribcage entry normally maps an identifier to one label.  A
  ;; define-property form needs to keep that binding identity unchanged
  ;; while attaching compile-time metadata keyed by another visible
  ;; binding.  label/pl is a tagged wrapper around the original label plus
  ;; an alist of (key-label . property-value).  It is a vector, rather than
  ;; Chez's pair representation, because Capy's top-level ribcage labels
  ;; already use pairs to carry module-qualified labels.
  (define (label/pl? x)
    (and (vector? x)
      (= (vector-length x) 3)
      (eq? (vector-ref x 0) 'label/pl)))
  (define (make-label/pl label pl)
    (if (null? pl)
      label
      (vector 'label/pl label pl)))
  (define (label/pl->label label/pl)
    (if (label/pl? label/pl)
      (vector-ref label/pl 1)
      label/pl))
  (define (label/pl->pl label/pl)
    (if (label/pl? label/pl)
      (vector-ref label/pl 2)
      '()))
  (define (property-label=? x y) (equal? x y))
  (define (property-assoc label pl)
    (let lp ((pl pl))
      (cond
        ((null? pl) #f)
        ((property-label=? label (caar pl)) (car pl))
        (else (lp (cdr pl))))))
  (define (remove-property label pl)
    (cond
      ((null? pl) '())
      ((property-label=? label (caar pl)) (remove-property label (cdr pl)))
      (else (cons (car pl) (remove-property label (cdr pl))))))
  (define (make-property-entry origin value)
    (vector 'property-entry origin value))
  (define (property-entry? x)
    (and (vector? x)
      (= (vector-length x) 3)
      (eq? (vector-ref x 0) 'property-entry)))
  (define (property-entry-origin x)
    (if (property-entry? x)
      (vector-ref x 1)
      #f))
  (define (property-entry-value x)
    (if (property-entry? x)
      (vector-ref x 2)
      x))
  (define (label/pl-with-property label/pl key-label propval)
    (make-label/pl
      (label/pl->label label/pl)
      (cons (cons key-label propval)
        (remove-property key-label (label/pl->pl label/pl)))))

  ;; Top-level bindings in ribcages may be encoded as (module . label).
  ;; When such a label carries properties, select the module-specific
  ;; underlying label but preserve the property list attached to it.
  (define (select-label/pl label/pl mod no-match)
    (let ((label (label/pl->label label/pl))
          (pl (label/pl->pl label/pl)))
      (if (pair? label)
        (let ((mod* (car label))
              (lbl (cdr label)))
          (if (equal? mod* mod)
            (make-label/pl lbl pl)
            (no-match)))
        label/pl)))
  (define (make-binding-wrap ids labels w)
    (cond
      ((null? ids) w)
      (else
        (make-wrap
          (wrap-marks w)
          (cons (let* ((labelvec (list->vector labels))
                       (n (vector-length labelvec))
                       (symnamevec (make-vector n))
                       (marksvec (make-vector n)))
                 (let f ((ids ids) (i 0))
                   (cond
                     ((null? ids) (make-ribcage symnamevec marksvec labelvec))
                     (else
                       (let ((id (car ids)) (ids (cdr ids)))
                         (call-with-values
                           (lambda () (id-sym-name&marks id w))
                           (lambda (symname marks)
                             (vector-set! symnamevec i symname)
                             (vector-set! marksvec i marks)
                             (f ids (+ i 1)))))))))
            (wrap-subst w))))))
  (define (smart-append m1 m2) (if (null? m2) m1 (append m1 m2)))
  (define (join-wraps w1 w2)
    (let ((m1 (wrap-marks w1)) (s1 (wrap-subst w1)))
      (if (null? m1)
        (if (null? s1)
          w2
          (make-wrap
            (wrap-marks w2)
            (smart-append s1 (wrap-subst w2))))
        (make-wrap
          (smart-append m1 (wrap-marks w2))
          (smart-append s1 (wrap-subst w2))))))

  (define (join-marks m1 m2) (smart-append m1 m2))
  (define (same-marks? x y)
    (or (eq? x y)
      (and (not (null? x))
        (not (null? y))
        (eq? (car x) (car y))
        (same-marks? (cdr x) (cdr y)))))

;; Past `rib-scan-limit` entries a top-level rib is looked up through an index kept apart from it,
;; since the rib's layout is serialized. The index maps a name to its (marks . label) entries, latest
;; first. A rib that grew is indexed from its new entries; one that is not an extension, again.
  (define rib-scan-limit 256)
  (define rib-indexes (make-weak-core-hashtable))
  (define (rib-index! ribcage rsymnames rmarks rlabels)
    (let* ((index (or (core-hash-ref rib-indexes ribcage #f)
                    (let ((fresh (vector '() (make-core-hash-eq))))
                      (core-hash-set! rib-indexes ribcage fresh)
                      fresh)))
           (table (vector-ref index 1))
           (indexed (vector-ref index 0)))
      (unless (eq? indexed rsymnames)
        (let walk ((syms rsymnames) (marks rmarks) (labels rlabels))
          (cond
            ((eq? syms indexed) #f)
            ((null? syms) (core-hash-clear! table))
            (else
              (walk (cdr syms) (cdr marks) (cdr labels))
              (core-hash-put! table (car syms)
                (cons (cons (car marks) (car labels))
                  (core-hash-ref table (car syms) '()))))))
        (vector-set! index 0 rsymnames))
      table))

  (define (id-var-name/pl id w mod)
    ;; Returns the label, possibly with attached define-property metadata,
    ;; for an identifier given its wrap and module.

    ;; `equal?` on mark lists. A mark is the vector `#(unit-key counter)`, and the counters of two
    ;; marks differ far more often than their keys, so it compares from the end.
    (define (mark=? a b)
      (or (eq? a b)
        (if (vector? a)
          (and (vector? b)
            (let ((n (vector-length a)))
              (and (= n (vector-length b))
                (let loop ((i (- n 1)))
                  (or (< i 0)
                    (and (equal? (vector-ref a i) (vector-ref b i))
                      (loop (- i 1))))))))
          (and (not (vector? b)) (equal? a b)))))
    (define (same-marks? m1 m2)
      (or (eq? m1 m2)
        (and (pair? m1) (pair? m2)
          (mark=? (car m1) (car m2))
          (same-marks? (cdr m1) (cdr m2)))))

    (define (search-vector-rib sym marks rsymnames rmarks rlabels subst)
      (let ((n (vector-length rsymnames)))
        (let loop ((i 0))
          (cond
            ((= i n) (search sym subst marks))
            ((and (eq? (vector-ref rsymnames i) sym)
                (same-marks? marks (vector-ref rmarks i)))
              (select-label/pl
                (vector-ref rlabels i)
                mod
                (lambda () (loop (+ i 1)))))
            (else (loop (+ i 1)))))))

    (define (search-list-rib ribcage sym marks rsymnames rmarks rlabels subst)
      (let loop ((rsyms rsymnames)
                 (rms rmarks)
                 (rlbls rlabels)
                 (scanned 0))
        (cond
          ((null? rsyms) (search sym subst marks))
          ((= scanned rib-scan-limit)
            (search-indexed-rib ribcage sym marks rsymnames rmarks rlabels subst))
          ((and (eq? sym (car rsyms))
              (same-marks? marks (car rms)))
            (select-label/pl
              (car rlbls)
              mod
              (lambda () (loop (cdr rsyms) (cdr rms) (cdr rlbls) (+ scanned 1)))))
          (else (loop (cdr rsyms) (cdr rms) (cdr rlbls) (+ scanned 1))))))

    (define (search-indexed-rib ribcage sym marks rsymnames rmarks rlabels subst)
      (let loop ((entries (core-hash-ref (rib-index! ribcage rsymnames rmarks rlabels) sym '())))
        (cond
          ((null? entries) (search sym subst marks))
          ((same-marks? marks (car (car entries)))
            (select-label/pl
              (cdr (car entries))
              mod
              (lambda () (loop (cdr entries)))))
          (else (loop (cdr entries))))))

    (define (search sym subst marks)
      (cond
        ((null? subst) #f)

        ;; Ribcage entry
        ((and (pair? subst)
            (vector? (car subst))
            (= (vector-length (car subst)) 4)
            (eq? (vector-ref (car subst) 0) 'ribcage))
          (let ((ribcage (car subst))
                (rest (cdr subst)))
            (let ((rsymnames (vector-ref ribcage 1))
                  (rmarks (vector-ref ribcage 2))
                  (rlabels (vector-ref ribcage 3)))
              (if (vector? rsymnames)
                (search-vector-rib sym marks rsymnames rmarks rlabels rest)
                (search-list-rib ribcage sym marks rsymnames rmarks rlabels rest)))))

        ;; Shift entry
        ((and (pair? subst)
            (eq? (car subst) 'shift))
          (search sym (cdr subst) (cdr marks)))

        ;; Continue searching
        (else #f)))

    (cond
      ((symbol? id)
        (search id (wrap-subst w) (wrap-marks w)))

      ((syntax? id)
        (let* ((expr (syntax-expression id))
               (w1 (syntax-wrap id))
               (marks (join-marks (wrap-marks w) (wrap-marks w1))))
          (or (search expr (wrap-subst w) marks)
            (search expr (wrap-subst w1) marks))))

      (else
        (psyntax-violation 'internal 'id-var-name/pl "invalid id" id))))
  (define (id-var-name id w mod)
    ;; Returns the name/label for an identifier given its wrap and module.
    ;; Returns: symbol, syntax object, or lexical label.
    (let ((label/pl (id-var-name/pl id w mod)))
      (if label/pl
        (label/pl->label label/pl)
        (cond
          ((symbol? id) id)
          ((syntax? id) (syntax-expression id))
          (else (psyntax-violation 'internal 'id-var-name "invalid id" id))))))
  (define (primitive-module? mod)
    (and (pair? mod) (eq? (car mod) 'primitive)))
  (define (current-hygiene-module)
    (cons 'hygiene (env-key (expansion-env))))
  (define (make-global-property-label mod sym)
    (vector 'global-property-label (or mod (current-hygiene-module)) sym))
  (define (global-property-label? x)
    (and (vector? x)
      (= (vector-length x) 3)
      (eq? (vector-ref x 0) 'global-property-label)))
  (define (global-property-label-module label)
    (vector-ref label 1))
  (define (global-property-label-symbol label)
    (vector-ref label 2))
  (define (identifier-canonical-global-label id w mod)
    (let* ((id (wrap id w mod))
           (sym (id-sym-name id))
           (mod (or (and (syntax? id) (syntax-module id)) mod (current-hygiene-module))))
      (and (not (primitive-module? mod))
        (make-global-property-label mod sym))))
  (define (identifier-visible-global-variable id w mod)
    (let* ((id (wrap id w mod))
           (sym (id-sym-name id))
           (mod (or (and (syntax? id) (syntax-module id)) mod (current-hygiene-module))))
      (and (not (primitive-module? mod))
        (let ((var (env-variable (resolve-env (cdr mod) #t #t) sym)))
          var))))

  ;; Capy treats unresolved identifiers as global references, so property
  ;; lookup uses stable module+symbol labels for visible globals.  The
  ;; /bound helpers below additionally require the global variable to
  ;; exist, which is the SRFI-213 behavior for define-property operands and
  ;; lookup keys.
  (define (visible-property-label/pl id w mod)
    (let ((label/pl (id-var-name/pl id w mod)))
      (or label/pl
        (let ((label (identifier-canonical-global-label id w mod)))
          (and label (make-label/pl label '()))))))
  (define (visible-bound-property-label/pl id w mod)
    (let ((label/pl (id-var-name/pl id w mod)))
      (or label/pl
        (let ((label (identifier-canonical-global-label id w mod)))
          (and label
            (identifier-visible-global-variable id w mod)
            (make-label/pl label '()))))))
  (define (visible-property-label id w mod)
    (let ((label/pl (visible-property-label/pl id w mod)))
      (and label/pl (label/pl->label label/pl))))
  (define (visible-bound-property-label id w mod)
    (let ((label/pl (visible-bound-property-label/pl id w mod)))
      (and label/pl (label/pl->label label/pl))))

  (define (global-property-visible-label? label)
    (or (global-property-label? label)
      (syntax? label)
      (symbol? label)))

  (define (adjoin-property-label label labels)
    (cond
      ((not label) labels)
      ((let lp ((labels labels))
         (and (pair? labels)
           (or (property-label=? label (car labels))
             (lp (cdr labels)))))
        labels)
      (else (cons label labels))))
  (define (append-property-labels a b)
    (let lp ((a (reverse a)) (b b))
      (if (null? a)
        b
        (lp (cdr a) (adjoin-property-label (car a) b)))))
  (define (module-local-symbols-for-variable module var)
    (let ((out '()))
      (env-for-each
        (lambda (sym var*)
          (if (eq? var var*)
            (set! out (cons sym out))))
        module)
      out))
  (define (module-export-symbols-for-variable module var)
    (let ((iface (env-public-interface module)))
      (if iface
        (module-local-symbols-for-variable iface var)
        '())))
  (define (module-hygiene-label module sym)
    (make-global-property-label
      (cons 'hygiene (env-key module))
      sym))

  ;; Top-level properties live outside lexical ribcages so they can be
  ;; reinstalled by expanded code and found by later top-level expansions.
  ;; Local properties stay on label/pl entries in the local ribcage.
  (define top-level-properties '())
  (define top-level-property-labels '())
  (define (global-property-label->variable label)
    (and (global-property-label? label)
      (let ((mod (global-property-label-module label)))
        (and (not (primitive-module? mod))
          (let ((var (env-variable
                       (resolve-env (cdr mod) #t #t)
                       (global-property-label-symbol label))))
            var)))))
  (define (record-top-level-property-label! label)
    (let ((var (global-property-label->variable label)))
      (if var
        (let ((a (assq var top-level-property-labels)))
          (if a
            (set-cdr! a (adjoin-property-label label (cdr a)))
            (set! top-level-property-labels
              (cons (cons var (list label)) top-level-property-labels)))))))
  (define (top-level-property-labels-for-variable var)
    (let ((a (assq var top-level-property-labels)))
      (if a (cdr a) '())))
  (define (source-module-for-interface iface)
    (let ((name (env-key iface)))
      (resolve-env name #t #f)))
  (define (visible-interface-property-labels* iface var seen include-fallback?)
    (let ((src (source-module-for-interface iface))
          (fallback-syms (module-local-symbols-for-variable iface var)))
      (if src
        (let ((syms (module-export-symbols-for-variable src var)))
          (if (null? syms)
            (let lp ((syms fallback-syms) (labels '()))
              (if (null? syms)
                labels
                (lp (cdr syms)
                  (adjoin-property-label
                    (module-hygiene-label iface (car syms))
                    labels))))
            (let lp ((syms syms) (labels '()))
              (if (null? syms)
                labels
                (lp (cdr syms)
                  (append-property-labels
                    (visible-module-property-labels* src (car syms) var seen include-fallback?)
                    labels))))))
        (let lp ((syms fallback-syms) (labels '()))
          (if (null? syms)
            labels
            (lp (cdr syms)
              (adjoin-property-label
                (module-hygiene-label iface (car syms))
                labels)))))))
  (define (visible-interface-property-labels iface var seen)
    (visible-interface-property-labels* iface var seen #t))
  (define (visible-import-property-labels* module var seen include-fallback?)
    (let lp ((uses (env-imports module)) (labels '()))
      (if (null? uses)
        labels
        (lp (cdr uses)
          (append-property-labels
            (visible-interface-property-labels* (car uses) var seen include-fallback?)
            labels)))))
  (define (visible-import-property-labels module var seen)
    (visible-import-property-labels* module var seen #t))
  (define (visible-direct-import-property-label-groups module sym var)
    (let lp ((uses (env-imports module)) (groups '()))
      (if (null? uses)
        (reverse groups)
        (let* ((iface (car uses))
               (iface-var (env-local-variable iface sym)))
          (lp (cdr uses)
            (if (eq? iface-var var)
              (let ((labels (visible-interface-property-labels* iface var (list module) #f)))
                (if (null? labels) groups (cons labels groups)))
              groups))))))
  (define (visible-module-property-labels* module sym var seen include-fallback?)
    (if (memq module seen)
      '()
      (let ((seen (cons module seen)))
        (append-property-labels
          (list (module-hygiene-label module sym))
          (append-property-labels
            (visible-import-property-labels* module var seen include-fallback?)
            (if include-fallback?
              (top-level-property-labels-for-variable var)
              '()))))))
  (define (visible-module-property-labels module sym var seen)
    (visible-module-property-labels* module sym var seen #t))
  (define (visible-global-property-labels id w mod)
    (let* ((id (wrap id w mod))
           (sym (id-sym-name id))
           (mod (or (and (syntax? id) (syntax-module id)) mod (current-hygiene-module))))
      (and (not (primitive-module? mod))
        (let* ((module (resolve-env (cdr mod) #t #t))
               (var (env-variable module sym)))
          (and var (visible-module-property-labels module sym var '()))))))
  (define (top-level-property-entry-ref id-label key-label)
    (let ((a (property-assoc id-label top-level-properties)))
      (and a
        (let ((p (property-assoc key-label (cdr a))))
          (and p (cdr p))))))
  (define (top-level-property-ref id-label key-label)
    (let ((entry (top-level-property-entry-ref id-label key-label)))
      (and entry (property-entry-value entry))))
  (define (top-level-property-entries id-labels key-labels)
    (let lp-id ((id-labels id-labels) (entries '()))
      (if (null? id-labels)
        entries
        (lp-id (cdr id-labels)
          (let lp-key ((key-labels key-labels) (entries entries))
            (if (null? key-labels)
              entries
              (let ((entry (top-level-property-entry-ref (car id-labels) (car key-labels))))
                (lp-key (cdr key-labels)
                  (if entry (cons entry entries) entries)))))))))
  (define (top-level-property-entries-for-id id-label key-labels)
    (let lp ((key-labels key-labels) (entries '()))
      (if (null? key-labels)
        entries
        (let ((entry (top-level-property-entry-ref id-label (car key-labels))))
          (lp (cdr key-labels)
            (if entry (cons entry entries) entries))))))
  (define (lookup-ordered-top-level-property-entry id-labels key-labels id key-id)
    (let lp ((id-labels id-labels))
      (cond
        ((null? id-labels) #f)
        (else
          (let ((entries (top-level-property-entries-for-id (car id-labels) key-labels)))
            (if (null? entries)
              (lp (cdr id-labels))
              (merge-top-level-property-entry entries id key-id)))))))
  (define (lookup-ordered-top-level-property id-labels key-labels id key-id)
    (let ((entry (lookup-ordered-top-level-property-entry id-labels key-labels id key-id)))
      (and entry (property-entry-value entry))))
  (define (merge-top-level-property-entry entries id key-id)
    (cond
      ((null? entries) #f)
      (else
        (let ((first (car entries)))
          (let lp ((entries (cdr entries))
                   (origin (property-entry-origin first))
                   (value (property-entry-value first)))
            (cond
              ((null? entries) first)
              ((equal? origin (property-entry-origin (car entries)))
                (if (equal? value (property-entry-value (car entries)))
                  (lp (cdr entries) origin value)
                  (psyntax-violation
                    'property/conflict
                    'define-property
                    "conflicting imported identifier properties"
                    id
                    key-id)))
              (else
                (psyntax-violation
                  'property/conflict
                  'define-property
                  "conflicting imported identifier properties"
                  id
                  key-id))))))))
  (define (merge-top-level-property-entries entries id key-id)
    (let ((entry (merge-top-level-property-entry entries id key-id)))
      (and entry (property-entry-value entry))))
  (define (direct-import-property-entries id-module id-sym id-var key-module key-sym key-var id key-id)
    (let ((id-groups (visible-direct-import-property-label-groups id-module id-sym id-var))
          (key-groups (visible-direct-import-property-label-groups key-module key-sym key-var)))
      (let lp-id ((id-groups id-groups) (entries '()))
        (if (null? id-groups)
          entries
          (lp-id (cdr id-groups)
            (let lp-key ((key-groups key-groups) (entries entries))
              (if (null? key-groups)
                entries
                (let* ((id-labels (car id-groups))
                       (key-labels (car key-groups))
                       (entry
                         (or (and (pair? id-labels)
                               (pair? key-labels)
                               (top-level-property-entry-ref (car id-labels) (car key-labels)))
                           (lookup-ordered-top-level-property-entry
                             id-labels
                             key-labels
                             id
                             key-id))))
                  (lp-key (cdr key-groups)
                    (if entry (cons entry entries) entries))))))))))
  (define (lookup-top-level-property id key-id mod)
    (let* ((wrapped-id (wrap id empty-wrap mod))
           (id-sym (id-sym-name wrapped-id))
           (id-mod (or (and (syntax? wrapped-id) (syntax-module wrapped-id)) mod (current-hygiene-module)))
           (id-module (and (not (primitive-module? id-mod)) (resolve-env (cdr id-mod) #t #t)))
           (id-var (and id-module (env-variable id-module id-sym)))
           (wrapped-key-id (wrap key-id empty-wrap mod))
           (key-sym (id-sym-name wrapped-key-id))
           (key-mod (or (and (syntax? wrapped-key-id) (syntax-module wrapped-key-id)) mod (current-hygiene-module)))
           (key-module (and (not (primitive-module? key-mod)) (resolve-env (cdr key-mod) #t #t)))
           (key-var (and key-module (env-variable key-module key-sym)))
           (id-labels (and id-var (visible-module-property-labels id-module id-sym id-var '())))
           (key-labels (and key-var (visible-module-property-labels key-module key-sym key-var '())))
           (use-mod (or mod (current-hygiene-module)))
           (use-module (and (not (primitive-module? use-mod)) (resolve-env (cdr use-mod) #t #t)))
           (use-id-var (and use-module (env-variable use-module id-sym)))
           (use-key-var (and use-module (env-variable use-module key-sym))))
      (unless id-var
        (psyntax-violation 'property/no-id #f "no visible binding for property id" id))
      (unless key-var
        (psyntax-violation 'property/no-key #f "no visible binding for property key" key-id))
      (let ((direct-entry
              (merge-top-level-property-entry
                (if (and (eq? use-id-var id-var) (eq? use-key-var key-var))
                  (direct-import-property-entries
                    use-module
                    id-sym
                    id-var
                    use-module
                    key-sym
                    key-var
                    id
                    key-id)
                  '())
                id
                key-id)))
        (if direct-entry
          (property-entry-value direct-entry)
          (lookup-ordered-top-level-property
            id-labels
            key-labels
            id
            key-id)))))
  (set! $sc-define-property!
    (lambda args
      (let* ((id-label (car args))
            (key-label (cadr args))
            (propval (caddr args))
            (origin (if (null? (cdddr args))
                      (list 'legacy id-label key-label)
                      (cadddr args))))
        (record-top-level-property-label! id-label)
        (record-top-level-property-label! key-label)
        (let ((a (property-assoc id-label top-level-properties)))
          (if a
            (set-cdr! a
              (cons (cons key-label (make-property-entry origin propval))
                (remove-property key-label (cdr a))))
            (set! top-level-properties
              (cons (cons id-label (list (cons key-label (make-property-entry origin propval))))
                top-level-properties))))
        propval)))
  (define (locally-bound-identifiers w mod)
    (define (scan subst results)
      (cond
        ((null? subst) results)
        ((and (pair? subst) (eq? (car subst) 'shift))
          (scan (cdr subst) results))
        ((and (pair? subst)
            (vector? (car subst))
            (eq? (vector-ref (car subst) 0) 'ribcage))
          (let* ((ribcage (car subst))
                 (symnames (ribcage-symnames ribcage))
                 (marks (ribcage-marks ribcage))
                 (labels (ribcage-labels ribcage))
                 (subst* (cdr subst)))
            (define (scan-list-rib)
              (let lp ((symnames symnames) (marks marks) (results results))
                (cond
                  ((null? symnames) (scan subst* results))
                  (else
                    (let ((sym (car symnames))
                          (symnames (cdr symnames))
                          (m (car marks))
                          (marks (cdr marks)))
                      (lp symnames marks
                        (cons (wrap sym (anti-mark (make-wrap m subst)) mod) results)))))))
            (define (scan-vector-rib)
              (let ((n (vector-length symnames)))
                (let lp ((i 0) (results results))
                  (cond
                    ((= i n) (scan subst* results))
                    (else
                      (let ((sym (vector-ref symnames i))
                            (m (vector-ref marks i)))
                        (lp (+ i 1)
                          (cons (wrap sym (anti-mark (make-wrap m subst)) mod) results))))))))
            (if (vector? symnames) (scan-vector-rib) (scan-list-rib))))))
    (scan (wrap-subst w) '()))
  (define (resolve-global-variable mod var)
    (and (not (equal? mod '(primitive)))
      (env-variable
        (if mod (resolve-env (cdr mod) #t #t) (expansion-env))
        var)))
  (define (resolve-identifier id w r mod resolve-syntax-parameters?)
    (define (resolve-global var mod)
      (let ((v (resolve-global-variable mod var)))
        (if (and v (variable-bound? v) (macro? (variable-ref v)))
          (let* ((m (variable-ref v))
                 (type (macro-type m))
                 (trans (macro-binding m)))
            (if (eq? type 'syntax-parameter)
              (if resolve-syntax-parameters?
                (let ((lexical (assq-ref r v)))
                  (values 'macro
                    (if lexical
                      (binding-value lexical)
                      trans)
                    mod))
                (values type v mod))
              (values type trans mod)))
          (values 'global var mod))))
    (define (resolve-lexical label mod)
      (let ((b (assq-ref r label)))
        (if b
          (let ((type (binding-type b))
                (value (binding-value b)))
            (if (eq? type 'syntax-parameter)
              (if resolve-syntax-parameters?
                (values 'macro value mod)
                (values type label mod))
              (values type value mod)))
          (values 'displaced-lexical #f #f))))
    ;; A syntax object resolves in its own module, as in `syntax-type`: a top-level definition
    ;; records its label under the module of the defined identifier (`expand-top-sequence`), so
    ;; looking the identifier up under the module of the surrounding form (`set!` of a name
    ;; `generate-temporaries` made, say) misses the definition.
    (let ((n (id-var-name id w (or (and (syntax? id) (syntax-module id)) mod))))
      (cond
        ((global-property-label? n)
          (resolve-global
            (global-property-label-symbol n)
            (global-property-label-module n)))
        ((syntax? n)
          (cond
            ((not (eq? n id))
              (resolve-identifier n w r mod resolve-syntax-parameters?))
            (else
              (resolve-identifier (syntax-expression n) (syntax-wrap n) r (or (syntax-module n) mod) resolve-syntax-parameters?))))
        ((symbol? n)
          (resolve-global n (or (and (syntax? id) (syntax-module id)) mod)))
        (else
          (resolve-lexical n (or (and (syntax? id) (syntax-module id)) mod))))))
  (define transformer-environment
    (make-fluid
      (lambda (k)
        (assertion-violation 'transformer-environment "called outside the dynamic extent of a syntax transformer"))))
  (define (with-transformer-environment k)
    ((fluid-ref transformer-environment) k))

  ;; The name of the auxiliary syntax keyword that the global variable VAR is bound to, or #f. A
  ;; keyword is auxiliary when `define-auxiliary-syntax` bound it, or when it is one of the
  ;; keywords that `(capy)` defines and that behave as if it had.
  (define (global-auxiliary-name var)
    (and var
      (variable-bound? var)
      (let ((v (variable-ref var)))
        (and (macro? v)
          (let ((b (macro-binding v)))
            (if (and (pair? b) (auxiliary-transformer? (car b)))
              (auxiliary-transformer-name (car b))
              (let ((capy (resolve-env '(capy) #t #t)))
                (let lp ((names predefined-auxiliary-names))
                  (cond
                    ((null? names) #f)
                    ((eq? var (env-variable capy (car names))) (car names))
                    (else (lp (cdr names))))))))))))

  (define (free-id=? i j)
    (let* ((mi (and (syntax? i) (syntax-module i)))
           (mj (and (syntax? j) (syntax-module j)))
           (ni (id-var-name i empty-wrap mi))
           (nj (id-var-name j empty-wrap mj)))
      (define (id-module-binding id mod)
        (env-variable
          (if mod (resolve-env (cdr mod) #t #t) (expansion-env))
          (id-sym-name id)))
      ;; The name of the auxiliary syntax keyword that ID is bound to, N being the name it resolved to.
      (define (auxiliary-name id n mod)
        (if (symbol? n)
          (global-auxiliary-name (id-module-binding id mod))
          (core-hash-ref auxiliary-labels n)))

      (cond
        ((syntax? ni) (free-id=? ni j))
        ((syntax? nj) (free-id=? i nj))
        (else
          (let* ((bi (and (symbol? ni) (id-module-binding i mi)))
                 (ai (if (symbol? ni) (global-auxiliary-name bi) (core-hash-ref auxiliary-labels ni))))
            (if ai
              ;; SRFI 206: auxiliary syntax keywords are free-identifier=? iff they have the same name
              (let ((aj (auxiliary-name j nj mj)))
                (and aj (eq? ai aj)))
              ;; I is no auxiliary keyword, so J must not be one either. That is asked last: most
              ;; identifiers are told apart before.
              (and (if (symbol? ni)
                    (and (eq? nj (id-sym-name j))
                      (or bi (eq? ni nj))
                      (eq? bi (id-module-binding j mj)))
                    (equal? ni nj))
                (not (auxiliary-name j nj mj)))))))))

  ;; The name of the auxiliary syntax keyword that the identifier ID is bound to, or #f.
  (define (identifier-auxiliary-name id)
    (let* ((mod (and (syntax? id) (syntax-module id)))
           (n (id-var-name id empty-wrap mod)))
      (cond
        ((syntax? n) (identifier-auxiliary-name n))
        ((symbol? n)
          (global-auxiliary-name
            (env-variable
              (if mod (resolve-env (cdr mod) #t #t) (expansion-env))
              (id-sym-name id))))
        (else (core-hash-ref auxiliary-labels n)))))

  (define (bound-id=? i j)
    (if (and (syntax? i) (syntax? j))
      (and (eq? (syntax-expression i) (syntax-expression j))
        (same-marks? (wrap-marks (syntax-wrap i)) (wrap-marks (syntax-wrap j))))
      (eq? i j)))

  (define (valid-bound-ids? ids)
    (and (let all-ids? ((ids ids))
          (cond
            ((null? ids) #t)
            ((pair? ids)
              (let ((id (car ids)) (ids (cdr ids)))
                (and (id? id) (all-ids? ids))))
            (else #f)))
         (distinct-bound-ids? ids)))
  (define (distinct-bound-ids? ids)
    (let distinct? ((ids ids))
      (cond
        ((null? ids) #t)
        ((pair? ids)
          (let ((id (car ids)) (ids (cdr ids)))
            (and (not (bound-id-member? id ids)) (distinct? ids)))))))

  ;; The second occurrence of a name in IDS (the one that makes them not distinct), or #f.
  (define (duplicate-id ids)
    (let loop ([ids ids] [seen '()])
      (cond
        [(not (pair? ids)) #f]
        [(bound-id-member? (car ids) seen) (car ids)]
        [else (loop (cdr ids) (cons (car ids) seen))])))

  ;; The labels of a diagnostic about the names IDS bind twice: where each name was bound first,
  ;; for the identifiers that have a place in a file (the primary span is the second binder).
  (define (duplicate-id-labels ids)
    (let loop ([ids ids] [seen '()] [out '()])
      (if (not (pair? ids))
        (reverse out)
        (let* ([id (car ids)]
               [first (let find ([xs (reverse seen)])
                        (cond [(null? xs) #f] [(bound-id=? (car xs) id) (car xs)] [else (find (cdr xs))]))]
               [s1 (and first (syntax? first) (syntax-sourcev first))]
               [s2 (and first (syntax? id) (syntax-sourcev id))]
               [name (symbol->string (syntax->datum id))])
          (loop (cdr ids) (cons id seen)
            (if (and s1 s2)
              (cons (list s1 'secondary (string-append "`" name "` is first bound here")) out)
              out))))))

  (define (bound-id-member? x ids)
    (if (null? ids)
      #f
      (or (bound-id=? x (car ids))
        (bound-id-member? x (cdr ids)))))

  (define (wrap x w defmod) (source-wrap x w #f defmod))
  (define (wrap-syntax x w defmod)
    (make-syntax (syntax-expression x) w (or (syntax-module x) defmod) (syntax-sourcev x)))
  (define (source-wrap x w s defmod)
    (cond
      ((and (null? (wrap-marks w))
          (null? (wrap-subst w))
          (not defmod)
          (not s))
        x)
      ((syntax? x)
        (let ((xw (join-wraps w (syntax-wrap x))))
          ;; A syntax object keeps its own span - unless it has none, in
          ;; which case the caller's span wins over silence.
          (if (and s (not (syntax-sourcev x)))
            (make-syntax (syntax-expression x) xw (or (syntax-module x) defmod) s)
            (wrap-syntax x xw defmod))))
      ((null? x) x)
      (else (make-syntax x w defmod s))))
  (define (expand-sequence body r w s mod)
    (build-sequence s
      (let lp ((body body))
        (if (null? body) '()
          (let ((head (car body)) (tail (cdr body)))
            (let ((expr (expand head r w mod)))
              (cons expr (lp tail))))))))

  (define (r6rs-import-sym? stx)
    (symbol? (syntax->datum stx)))
  (define (exact-nonnegative-integer? x)
    (and (exact-integer? x)
      (not (negative? x))))
  (define (r6rs-import-n? stx)
    (exact-nonnegative-integer? (syntax->datum stx)))
  (define (r7rs-mode?)
    (eq? (capy:execution-mode) 'r7rs))
  (define (r6rs-mode?)
    (eq? (capy:execution-mode) 'r6rs))
  (define (compat-mode?)
    (eq? (capy:execution-mode) 'compat))
  (define (module-name-part? stx)
    (let ((part (syntax->datum stx)))
      (cond
        ((symbol? part) #t)
        ((and (exact-nonnegative-integer? part)
              (or (r7rs-mode?) (compat-mode?))) #t)
        ((number? part)
          ;; R6: when errors are collected the library is imported all the same
          (let ((violation (lambda ()
                             (psyntax-violation
                               'import/numeric-component
                               #f
                               "numeric module name components are not valid in R6RS mode"
                               stx))))
            (if (collecting-sink)
              (begin (recover-with violation (lambda (d) #f) #f) #t)
              (violation))))
        (else #f))))
  ;; `(srfi N rest ...)` with an integer N names a SRFI in every mode, though numeric
  ;; components are not valid in R6RS library names. How the several spellings of a SRFI
  ;; (`(srfi 1)`, `(srfi :1)`, `(srfi :1 lists)`) find their library is up to the linker (see
  ;; `linker-canonical-key`), the names are passed on as they are written.
  (define (srfi-number-name? stx)
    (syntax-case stx (srfi)
      ((srfi n rest ...)
        (and (and-map r6rs-import-sym? #'(rest ...))
          (r6rs-import-n? #'n)))
      (_ #f)))
  (define (module-name? stx)
    (syntax-case stx ()
      ((name name* ...)
        (or (srfi-number-name? stx)
          (and-map module-name-part? #'(name name* ...))))
      (_ #f)))

  ;;; R6: import sets
  ;;
  ;; When errors are collected a bad import set does not stop the file. Each problem is recorded and
  ;; the import goes on without what is wrong with it:
  ;;
  ;;   a library that cannot be loaded  its exports from its compiled file, as stubs (a decl-backed
  ;;                                    interface), or else an empty interface that stands for it
  ;;   a version that does not match    the library is imported all the same
  ;;   a name `only`, `except` or       the name is left out, the others are kept
  ;;   `rename` cannot find
  ;;   a name `rename` binds twice      the first is kept
  ;;
  ;; The condition raise mode raises for the same problem is the one the sink keeps with the
  ;; diagnostic, so that `guard`s around `load` see what they do in raise mode.

  ;; The text of the condition C without its irritants.
  (define (condition-message-text c)
    (let ((m (and (condition? c) (message-condition? c) (condition-message c))))
      (if (string? m) m "import failed")))

  ;; Calls THUNK. If it raises a condition the expander can recover from while errors are collected,
  ;; returns the value of (ON-ERROR condition), called after the stack is unwound.
  (define (import-attempt thunk on-error)
    (if (collecting-sink)
      (call-recovering thunk recoverable-condition? on-error)
      (thunk)))

    ;; Records the problem of an import in the sink: the diagnostic has the code CODE, the message MSG
  ;; and its primary span is the syntax object FORM; OPTIONS are those of `psyntax-violation`. C is
  ;; the condition raise mode raises for it, or #f when it would raise a plain error with MSG.
  (define (report-import-problem! c code msg form . options)
    (let ((sink (collecting-sink)))
      (sink-add! sink
        (diagnose-condition (apply psyntax-violation-condition code #f msg form #f options))
        (or c (condition (make-error) (make-who-condition 'import) (make-message-condition msg))))))

  ;; The empty interface an import of the library NAME (a list) that does not exist stands for.
  ;; The unit remembers it: the names it cannot find may come from there.
  (define (placeholder-interface key name)
    (let ((iface (make-env key 'interface)))
      (let ((u (current-unit)))
        (if u (unit-note-unresolved! u iface (library-key->string name))))
      iface))
  (define (placeholder-interface? iface)
    (let ((u (current-unit)))
      (and u (unit-unresolved-interface? u iface))))

  ;; An interface for the library KEY from its DECL: it binds the names the library exports, to
  ;; variables nothing gives a value to (macros are bound to the error transformer, whose uses
  ;; are an error term that says nothing).
  (define (decl-stub-interface key decl)
    (let ((iface (make-env key 'interface)))
      (for-each
        (lambda (entry)
          (let ((external (export-entry-external entry))
                (internal (export-entry-internal entry)))
            (env-add! iface external
              (if (eq? (export-entry-kind entry) 'macro)
                (make-variable (make-syntax-transformer external 'macro (cons error-transformer #f)))
                (make-variable))
              (cons key internal))))
        (library-decl-exports decl))
      iface))

  ;; Tells the observer the library an import set names: KEY, or NAME when the view sees none, and
  ;; the file the linker chose for it.
  (define (observe-import-library! form name key)
    (let ((obs (current-expansion-observer)))
      (if obs
        (obs 'import-library (source-annotation form) (or key name)
          (and key (library-source-path key))))))
  ;; Tells the observer a name an import set lists, with the ids of the identifiers that wrote it.
  (define (observe-import-entry! how external external-id internal internal-id origin)
    (let ((obs (current-expansion-observer)))
      (if obs
        (obs 'import-entry how external (and external-id (source-annotation external-id))
          internal (and internal-id (source-annotation internal-id)) origin))))
  (define (observe-import-site! set-stx iface)
    (let ((obs (current-expansion-observer)))
      (if obs
        (obs 'import-site (source-annotation set-stx)
          (lambda (sym) (and (env-local-variable iface sym) #t))
          (unit-key (current-unit))
          (lambda (proc)
            (env-for-each
              (lambda (sym var)
                (let ((origin (env-origin iface sym)))
                  (proc sym (car origin) (cdr origin)
                    (and (variable-bound? var)
                      (let ((value (variable-ref var)))
                        (cond ((macro? value) 'macro) ((procedure? value) 'procedure) (else 'variable)))))))
              iface))))))

  ;; The interface of the library NAME (a list), version reference VERSION (a list, maybe empty)
  ;; for an import written as the syntax object FORM.
  (define (resolve-library-import name version form)
    (if (not (collecting-sink))
      (let* ((key (library-view-key name))
             (iface (resolve-env-interface key #f '() #f version)))
        (observe-import-library! form name key)
        iface)
      (let ((key (import-attempt
                   (lambda () (library-view-key name))
                   (lambda (c)
                     (report-import-problem! c 'import/unknown-library (condition-message-text c) form)
                     #f)))
            (loaded? #t))
        (if (not key)
          (begin
            (observe-import-library! form name #f)
            (placeholder-interface name name))
          (let ((iface (import-attempt
                         (lambda () (resolve-env-interface key #f '() #f))
                         (lambda (c)
                           (set! loaded? #f)
                           (let ((decl (library-decl-without-loading key)))
                             (report-import-problem! c (if decl 'import/library-failed 'import/unknown-library)
                               (condition-message-text c) form
                               'notes (if decl
                                        (list (string-append "the names of " (library-key->string key)
                                                " are those of its last compiled version, and the rest of this file is checked against them"))
                                        '()))
                             (if decl
                               (decl-stub-interface key decl)
                               (placeholder-interface key name)))))))
            (if (and loaded? (pair? version))
              (import-attempt
                (lambda () (check-library-version! key version))
                (lambda (c)
                  (report-import-problem! c 'import/version-mismatch
                    (string-append "the version of the library " (library-key->string key)
                      " does not satisfy the version reference " (format #f "~a" version))
                    form
                    'notes (list (string-append "the library has version "
                                   (format #f "~a" (library-version key))
                                   "; it is imported all the same"))))))
            (observe-import-library! form name key)
            iface)))))

  ;; The problem of the import of the name SYM, written as the syntax object ID, which the library
  ;; interface MOD does not export. WHO and BACKTICK? are what raise mode says.
  (define (no-binding-problem! who backtick? mod sym id)
    (let ((hint (import-suggestion-string 'binding sym mod)))
      (if (collecting-sink)
        (report-import-problem! #f 'import/no-binding
          (format #f "no binding `~a` in library ~a" sym (library-key->string (env-key mod)))
          id
          'helps (if hint (list hint) '()))
        (error who
          (format #f (if backtick? "no binding `~a` in module ~a~a" "no binding '~a' in module ~a~a")
            sym mod
            (if hint (string-append "; " hint) ""))))))

  (define (resolve-r6rs-interface* import-spec)
    (define (make-custom-interface mod)
      (make-env (env-key mod) 'interface))
    (define (module-for-each/nonlocal f mod)
      (define (module-and-uses mod)
        (let lp ((in (list mod)) (out '()))
          (cond
            ((null? in) (reverse out))
            ((memq (car in) out) (lp (cdr in) out))
            (else (lp (append (env-imports (car in)) (cdr in))
                   (cons (car in) out))))))
      (for-each (lambda (mod)
                 (env-for-each
                   (lambda (sym var) (f sym var (env-origin mod sym)))
                   mod))
        (module-and-uses mod)))
    ;; Whether MOD stands for a library that does not exist, and so has no names to find
    ;; problems with.
    (define (unknown-names? mod)
      (and (collecting-sink) (placeholder-interface? mod)))
    (syntax-case import-spec (library only except prefix rename)
      ((library (name name* ... (version ...)))
        (module-name? #'(name name* ...))
        (resolve-library-import (syntax->datum #'(name name* ...)) (syntax->datum #'(version ...))
          (cadr (syntax->list* import-spec))))

      ((library (name name* ...))
        (module-name? #'(name name* ...))
        (resolve-library-import (syntax->datum #'(name name* ...)) '()
          (cadr (syntax->list* import-spec))))

      ((only import-set identifier ...)
        (and-map r6rs-import-sym? #'(identifier ...))
        (let ((mod (resolve-r6rs-interface* #'import-set)))
          (if (unknown-names? mod)
            mod
            (let ((iface (make-custom-interface mod)))
              (for-each (lambda (id)
                         (let* ((sym (syntax->datum id))
                                (all? (and (not (env-variable mod sym))
                                        (equal? (env-key mod) srfi-206-all-key)))
                                (var (if all? (srfi-206-all-variable sym) (env-variable mod sym))))
                           (if var
                             (begin
                               (observe-import-entry! 'listed sym id sym id
                                 (if all? (cons srfi-206-all-key sym) (env-origin mod sym)))
                               (env-add! iface sym var (if all? (cons srfi-206-all-key sym) (env-origin mod sym)))
                               (if (core-hash-ref (env-replacements mod) sym)
                                 (core-hash-put! (env-replacements iface) sym #t)))
                             (no-binding-problem! 'import #f mod sym id))))
                (syntax->list* #'(identifier ...)))
              iface))))

      ((except import-set identifier ...)
        (and-map r6rs-import-sym? #'(identifier ...))
        (let ((mod (resolve-r6rs-interface* #'import-set)))
          (if (unknown-names? mod)
            mod
            (let ((iface (make-custom-interface mod)))
              (module-for-each/nonlocal (lambda (sym var origin)
                                         (env-add! iface sym var origin))
                mod)
              (for-each (lambda (id)
                         (let ((sym (syntax->datum id)))
                           (if (env-local-variable iface sym)
                             (begin
                               (observe-import-entry! 'hidden sym id #f #f (env-origin mod sym))
                               (env-remove! iface sym))
                             (no-binding-problem! 'import #f mod sym id))))
                (syntax->list* #'(identifier ...)))
              iface))))

      ((prefix import-set identifier)
        (r6rs-import-sym? #'identifier)
        (let ((mod (resolve-r6rs-interface* #'import-set)))
          (if (unknown-names? mod)
            mod
            (let ((iface (make-custom-interface mod))
                  (pre (syntax->datum #'identifier)))
              (observe-import-entry! 'prefixed #f #f pre #'identifier #f)
              (module-for-each/nonlocal
                (lambda (sym var origin)
                  (let ((sym* (symbol-append pre sym)))
                    (env-add! iface sym* var origin)
                    (if (core-hash-ref (env-replacements mod) sym)
                      (core-hash-put! (env-replacements iface) sym* #t))))
                mod)
              iface))))

      ((rename import-set (from to) ...)
        (and (and-map r6rs-import-sym? #'(from ...)) (and-map r6rs-import-sym? #'(to ...)))
        (let ((mod (resolve-r6rs-interface* #'import-set)))
          (if (unknown-names? mod)
            mod
            (let* ((replacements (env-replacements mod))
                   (iface (make-custom-interface mod)))
              (module-for-each/nonlocal
                (lambda (sym var origin) (env-add! iface sym var origin))
                mod)
              (let lp ((in (map cons (syntax->list* #'(from ...)) (syntax->list* #'(to ...))))
                       (out '()))
                (cond
                  ((null? in)
                    ;; every rename is applied after all the old names are removed, so that
                    ;; names can be swapped
                    (let add ((out (reverse out)) (added '()))
                      (if (pair? out)
                        (let* ((v (car out))
                               (to (vector-ref v 0))
                               (replace? (vector-ref v 1))
                               (var (vector-ref v 2))
                               (origin (vector-ref v 3)))
                          (cond
                            ((not (or (env-local-variable iface to) (memq to added)))
                              (env-add! iface to var origin)
                              (if replace?
                                (core-hash-put! replacements to #t))
                              (add (cdr out) (cons to added)))
                            ((collecting-sink)
                              ;; two renames to the name, or one to a name the import has
                              (report-import-problem! #f 'import/duplicate-binding
                                (format #f "duplicate binding for `~a` in library ~a"
                                  to (library-key->string (env-key mod)))
                                (vector-ref v 4)
                                'notes '("the first binding of the name is kept"))
                              (add (cdr out) added))
                            (else
                              (error 'import (format
                                              #f
                                              "duplicate binding for '~a' in module ~a (rename uses ~a)"
                                              to
                                              mod
                                              (env-imports mod))))))))
                    iface)
                  (else
                    (let* ((from-id (caar in))
                           (to-id (cdar in))
                           (from (syntax->datum from-id))
                           (to (syntax->datum to-id))
                           (var (env-variable mod from))
                           (replace? (core-hash-ref replacements from)))
                      (cond
                        (var
                          (observe-import-entry! 'renamed from from-id to to-id (env-origin mod from))
                          (env-remove! iface from)
                          (core-hash-remove! replacements from)
                          (lp (cdr in) (cons (vector to replace? var (env-origin mod from) to-id) out)))
                        (else
                          (no-binding-problem! 'resolve-r6rs-interface #t mod from from-id)
                          (lp (cdr in) out)))))))))))

      ((name name* ... (version ...))
        (module-name? #'(name name* ...))
        (resolve-library-import (syntax->datum #'(name name* ...)) (syntax->datum #'(version ...))
          import-spec))

      ((name name* ...)
        (module-name? #'(name name* ...))
        (resolve-library-import (syntax->datum #'(name name* ...)) '()
          import-spec))))

;; The interfaces the import forms of each unit have applied so far. What the environment imports
  ;; before the unit does (the default imports of a script) may be shadowed by its imports.
  (define unit-import-interfaces (make-weak-core-hashtable))

  ;; R6RS 7.1: a name can be imported twice only when both imports bind the same thing. Reports
  ;; each name the interface IFACE of the import set SET-STX binds differently from an earlier
  ;; import of the unit being expanded, and records IFACE.
  (define (check-import-conflicts! set-stx iface)
    (let ((unit (current-unit)))
      (if unit
        (let ((earlier (core-hash-ref unit-import-interfaces unit '())))
          (env-for-each
            (lambda (sym var)
              (if (not (core-hash-ref (env-replacements iface) sym))
                (let scan ((imports earlier))
                  (if (pair? imports)
                    (let ((binding (env-binding (car imports) sym)))
                      (cond
                        ((not binding) (scan (cdr imports)))
                        ((or (eq? (car binding) var)
                             (equal? (cdr binding) (env-origin iface sym))
                             (core-hash-ref (env-replacements (car imports)) sym))
                          #f)
                        (else
                          (report-violation! 'import/conflict #f
                            (format #f "identifier `~a` is imported from both ~a and ~a, with different bindings"
                              sym (library-key->string (env-key (car imports)))
                              (library-key->string (env-key iface)))
                            set-stx #f
                            'notes '("an identifier can be imported with the same name only if the bindings are the same")
                            'helps '("hide one of them with `only`, `except` or `rename`")))))))))
            iface)
          (core-hash-set! unit-import-interfaces unit (cons iface earlier))))))

  ;; Applies the import form STX to the environment being expanded in and records it
  ;; there. The compiled unit carries the recorded import sets in its meta (see
  ;; lib/boot/environments.scm), so nothing of the import is in its body.
  (define (apply-import-form! stx src)
    (define (strip-for import-set)
      (syntax-case import-set (for)
        ((for import-set import-level ...)
          #'import-set)
        (import-set
          #'import-set)))
    (syntax-case stx ()
      ((_ import-set ...)
        (for-each
          (lambda (import-set)
            (let* ((set-stx (strip-for import-set))
                   (spec (syntax->datum set-stx)))
              ;; R6: an import set that cannot be made sense of is left out; the ones of the
              ;; form that can are applied
              (recover-with
                (lambda ()
                  (let ((obs (current-expansion-observer)))
                    (if obs (obs 'import-begin)))
                  (let ((iface (resolve-r6rs-interface set-stx)))
                    (check-import-conflicts! set-stx iface)
                    (env-use-interfaces! (expansion-env) (list iface))
                    (observe-import-site! set-stx iface))
                  (env-record-import! (expansion-env) spec))
                (lambda (d) #f)
                #f)))
          #'(import-set ...)))))

  (define (expand-library-form stx form-src)
    (define (body-definition-names body)
      (define (form-definition-names form)
        (syntax-case form (begin define define-syntax define-syntax-parameter)
          ((begin form ...)
            (body-definition-names #'(form ...)))
          ((define name . _)
            (identifier? #'name)
            (list (syntax->datum #'name)))
          ((define (name . _) . _)
            (identifier? #'name)
            (list (syntax->datum #'name)))
          ((define-syntax name . _)
            (identifier? #'name)
            (list (syntax->datum #'name)))
          ((define-syntax-parameter name . _)
            (identifier? #'name)
            (list (syntax->datum #'name)))
          (_ '())))
      (let lp ((body body) (names '()))
        (syntax-case body ()
          (() names)
          ((form . rest)
            (lp #'rest (append (form-definition-names #'form) names))))))

    ;; Sorts the export specs SPECS of a library into the names it exports as its own (E), the
    ;; names it re-exports from an import (R) and the names it exports as replacements (X).
    ;;
    ;; What the specs become depends on the library form and on the interfaces it imports and
    ;; on nothing else: not on what the process that compiles the library has loaded, since
    ;; the decl of a library, and so its interface hash, has to be the same in every process.
    ;; A name is
    ;; - exported as the library's own when the body defines it,
    ;; - re-exported when an imported interface binds it,
    ;; - otherwise exported as the library's own (its definition is not visible to the scan
    ;;   of the body, a macro made it).
    ;; A replacement is a name the library declares with a `(replace name ...)` spec: it
    ;; says that the export stands for a binding that importers may already have, and the decl
    ;; lists it. Nothing is made a replacement because of a binding of the environment the
    ;; library is compiled in.
    (define (compute-exports key ifaces specs local-definitions)
      (define (local-definition? sym)
        (memq sym local-definitions))
      (define (re-export? sym)
        (or-map (lambda (iface)
                 (env-variable iface sym))
          ifaces))
      ;; Tells the observer the export of the name written as FROM, under the name TO.
      (define (observe-export! from to kind)
        (let ((obs (current-expansion-observer)))
          (if obs
            (let ((sym (syntax->datum from)))
              (obs 'export-site (source-annotation from) (source-annotation to) sym
                (syntax->datum to)
                (if (eq? kind 're-export)
                  (let find ((ifaces ifaces))
                    (and (pair? ifaces)
                      (or (and (env-variable (car ifaces) sym) (env-origin (car ifaces) sym))
                        (find (cdr ifaces)))))
                  (cons key sym))
                kind)))))

      (let lp ((specs specs) (e '()) (r '()) (x '()))
        (syntax-case specs (rename replace)
          (() (values e r x))
          (((replace id ...) . rest)
            (and-map identifier? #'(id ...))
            (begin
              (for-each (lambda (id) (observe-export! id id 'replace)) (syntax->list* #'(id ...)))
              (lp #'rest e r (append (reverse (syntax->list* #'(id ...))) x))))
          (((rename from to) . rest)
            (and (identifier? #'from)
              (identifier? #'to))
            (cond
              ((local-definition? (syntax->datum #'from))
                (observe-export! #'from #'to 'own)
                (lp #'rest (cons #'(from . to) e) r x))
              ((re-export? (syntax->datum #'from))
                (observe-export! #'from #'to 're-export)
                (lp #'rest e (cons #'(from . to) r) x))
              (else
                (observe-export! #'from #'to 'own)
                (lp #'rest (cons #'(from . to) e) r x))))
          (((rename (from to) ...) . rest)
            (and (and-map identifier? #'(from ...))
              (and-map identifier? #'(to ...)))
            (let lp2 ((in #'((from . to) ...)) (e e) (r r) (x x))
              (syntax-case in ()
                (() (lp #'rest e r x))
                (((from . to) . in)
                  (cond
                    ((local-definition? (syntax->datum #'from))
                      (observe-export! #'from #'to 'own)
                      (lp2 #'in (cons #'(from . to) e) r x))
                    ((re-export? (syntax->datum #'from))
                      (observe-export! #'from #'to 're-export)
                      (lp2 #'in e (cons #'(from . to) r) x))
                    (else
                      (observe-export! #'from #'to 'own)
                      (lp2 #'in (cons #'(from . to) e) r x)))))))
          ((id . rest)
            (identifier? #'id)
            (let ((sym (syntax->datum #'id)))
              (cond
                ((local-definition? sym)
                  (observe-export! #'id #'id 'own)
                  (lp #'rest (cons #'id e) r x))
                ((re-export? sym)
                  (observe-export! #'id #'id 're-export)
                  (lp #'rest e (cons #'id r) x))
                (else
                  (observe-export! #'id #'id 'own)
                  (lp #'rest (cons #'id e) r x)))))
          ;; a spec that is none of these (an `(export (rename a))` being typed): reported, and
          ;; the other specs and the body go on
          ((bad . rest)
            (begin
              (report-violation! 'syntax/invalid-export #f "invalid export spec" #'bad #f)
              (lp #'rest e r x))))))
    ;; Tells the observer the library STX, the form at FORM-SRC, written with the NAME and the VERSION
    ;; reference, declares. A form a macro or `define-library` made has no span of its name and is
    ;; not told.
    (define (observe-library! stx form-src name version)
      (let ((obs (current-expansion-observer)))
        (if obs
          (let ((span (source-annotation (cadr (syntax->list* stx)))))
            (if (vector? span)
              (obs 'library-site (library-view-key name) span version form-src))))))
    (syntax-case stx (export import)
      [(_ (name name* ...)
          (export espec ...)
          (import ispec ...)
          body
          ...)
        (module-name? #'(name name* ...))
        (begin
          (observe-library! stx form-src (syntax->datum #'(name name* ...)) '())
          #`(library (name name* ... ())
             (export espec ...)
             (import ispec ...)
             body
             ...))]

      ((_ (name name* ... (version ...))
          (export espec ...)
          (import ispec ...)
          body
          ...)
        (module-name? #'(name name* ...))
        (let* ((written-name (syntax->datum #'(name name* ...)))
               ;; The key of the library: what the view of the current package makes of the name.
               (library-name (library-view-key written-name))
               (observed (observe-library! stx form-src written-name (syntax->datum #'(version ...))))
               (library-id (if (equal? library-name written-name)
                             #'(name name* ...)
                             (datum->syntax #'name library-name)))
               (auto-prelims (if (or (equal? library-name '(capy prelims))
                                  (equal? library-name '(core))
                                  ; a program sees what it imports and nothing else
                                  (eq? (car library-name) '%program))
                              #'()
                              #'((capy prelims)))))
          (call-with-values
            (lambda ()
              (compute-exports
                library-name
                (map (lambda (im)
                      (syntax-case im (for)
                        ((for import-set import-level ...)
                          (resolve-r6rs-interface #'import-set))
                        (import-set (resolve-r6rs-interface #'import-set))))
                  #'(ispec ...))
                #'(espec ...)
                (body-definition-names #'(body ...))))
            (lambda (exports re-exports replacements)
              (with-syntax (((prelim-import ...) auto-prelims)
                            ((e ...) exports)
                            ((r ...) re-exports)
                            ((x ...) replacements)
                            (id library-id))
                #'(%library-unit id (version ...)
                   (export e ...)
                   (export! x ...)
                   (import ispec)
                   ...
                   (re-export r ...)
                   (%library-body id body)
                   ...))))))))

  ;; Opens the unit of the library NAME: the unit that is current is closed (it is the
  ;; unit of the file, or of the library before), and the forms after the library form up
  ;; to the next one are expanded in the new unit, like the FORMS of the library form.
  (define (expand-library-unit name version parse-forms)
    (finish-current-unit!)
    ; A program is closed: the core environment is not behind its imports.
    (let* ((env (define-env* name (eq? (car name) '%program) version))
           (unit (make-unit 'library name env)))
      (current-unit unit)
      (current-expansion-env env)
      (let ((obs (current-expansion-observer)))
        (if obs
          (begin
            (obs 'unit (unit-key unit) #f (if (eq? (car name) '%program) 'program 'library))
            (if (eq? (car name) '%program) (obs 'library-site (unit-key unit) #f '() #f)))))
      (parse-forms (cons 'hygiene (env-key env)))))
  (define (syntax->list* x)
    (syntax-case x ()
      (() '())
      ((a . d) (cons #'a (syntax->list* #'d)))))

  ;; Expands code that is run right away while its unit is expanded in a scratch unit, and
  ;; runs it.
  (define (eval-in-scratch-unit thunk mod)
    (call-with-scratch-unit
      (lambda ()
        (top-level-eval (thunk) mod))))

  (define (expand-define-library-form stx form-src)
    (define (handle-includes filenames)
      (syntax-case filenames ()
        (() #'())
        ((filename . filenames)
          (append (call-with-include-port
                   #'filename
                   (lambda (p)
                     (let lp ()
                       (let ((x (read-syntax p)))
                         (if (eof-object? x)
                           #'()
                           (cons (datum->syntax #'filename x) (lp)))))))
            (handle-includes #'filenames)))))
    (define (handle-cond-expand clauses)
      (define (has-req? req)
        (syntax-case req (and or not library)
          ((and req ...)
            (and-map has-req? #'(req ...)))
          ((or req ...)
            (or-map has-req? #'(req ...)))
          ((not req)
            (not (has-req? #'req)))
          ((library lib-name)
            (->bool
              (false-if-exception
                (resolve-r6rs-interface
                  (syntax->datum #'lib-name)))))
          (id
            (identifier? #'id)
            (memq (syntax->datum #'id) %cond-expand-features))))
      (syntax-case clauses (else)
        (() #'())
        (((else decl ...))
          #'(decl ...))
        ((clause . clauses)
          (syntax-case #'clause ()
            ((test decl ...)
              (if (has-req? #'test)
                (begin
                  (observe-inactive-clauses! #'clauses 'unreached)
                  #'(decl ...))
                (begin
                  (observe-inactive-clauses! #'(clause) 'condition)
                  (handle-cond-expand #'clauses))))))))
    (define (prepend-reversed-syntax-list items out)
      (syntax-case items ()
        (() out)
        ((item . rest)
          (prepend-reversed-syntax-list #'rest (cons #'item out)))))
    (define (partition-decls decls-all exports imports code doc)
      (syntax-case decls-all (export import begin include include-ci
                          include-library-declarations
                          cond-expand)
        (() (values exports imports (reverse code) doc))
        (((export clause ...) . decls)
          (partition-decls #'decls (append exports #'(clause ...)) imports code doc))
        (((import clause ...) . decls)
          (partition-decls #'decls exports (append imports #'(clause ...)) code doc))
        (((begin expr ...) . decls)
          (partition-decls #'decls exports imports
            (prepend-reversed-syntax-list #'(expr ...) code) doc))
        (((include filename ...) . decls)
          (partition-decls #'decls exports imports
            (cons #'(begin (include filename) ...) code) doc))
        (((include-ci filename ...) . decls)
          (partition-decls #'decls exports imports
            (cons #'(begin (include-ci filename) ...) code) doc))
        (((include-library-declarations filename ...) . decls)
          (syntax-case (handle-includes #'(filename ...)) ()
            ((decl ...)
              (partition-decls #'(decl ... . decls) exports imports code doc))))
        (((cond-expand clause ...) . decls)
          (syntax-case (handle-cond-expand #'(clause ...)) ()
            ((decl ...)
              (partition-decls #'(decl ... . decls) exports imports code doc))))
        ;; A bare string declaration is the library's documentation; it is
        ;; collected (first one wins) and dropped from the code.
        ((str . decls)
          (string? (syntax->datum #'str))
          (partition-decls #'decls exports imports code
            (or doc (syntax->datum #'str))))))

    (syntax-case stx ()
      ((_ name decl ...)
        (call-with-values (lambda ()
                           (let ((obs (current-expansion-observer)))
                             (if obs (obs 'r7rs-library (source-annotation #'name) form-src)))
                           (partition-decls #'(decl ...) '() '() '() #f))
          (lambda (exports imports code doc)
            #`(library name
               (export . #,exports)
               (import . #,imports)
               .
               #,code))))))

;; Reads the `definition` event of the form X, which counts only if it is a `define` or
;; `define-syntax` the code wrote, not a macro's. KIND is `procedure`, `macro` or `variable`. A
;; definition made by the expansion of a `define` (keyword arguments) is told by that `define`.
  (define (definition-shape kind x w mod name)
    (define (binding-of id)
      (call-with-values
        (lambda () (resolve-identifier id w null-env mod #f))
        (lambda (type value mod*) (cons type value))))
    (define (reference-binding library name)
      (call-with-values
        (lambda ()
          (resolve-identifier (make-syntax name top-wrap (list 'hygiene library)) empty-wrap null-env mod #f))
        (lambda (type value mod*) (cons type value))))
    (define (keyword? id type name)
      (and (id? id)
        (let ((binding (binding-of id)))
          (or (and type (eq? (car binding) type))
            (equal? binding (reference-binding 'capy name))
            (equal? binding (reference-binding 'core name))))))
    (define (docstring body)
      (syntax-case body ()
        ((str _ . _) (string? (strip #'str)) (strip #'str))
        (_ #f)))
    (define (clause-patterns clauses)
      (let lp ((clauses clauses) (out '()))
        (syntax-case clauses ()
          (() (reverse out))
          ((clause . rest)
            (lp #'rest
              (syntax-case #'clause ()
                (((_ . pattern) _) (cons (strip #'pattern) out))
                (_ out)))))))
    (define (value-shape val)
      (syntax-case val ()
        ((head formals . body)
          (keyword? #'head #f 'lambda)
          (list 'procedure (list (strip #'formals)) '() (docstring #'body)))
        ((head clause ...)
          (keyword? #'head #f 'case-lambda)
          (list 'procedure
            (map (lambda (clause)
                   (syntax-case clause ()
                     ((formals . _) (strip #'formals))
                     (_ '())))
              #'(clause ...))
            '() #f))
        (_ (list 'variable '() '() #f))))
    (define (macro-shape val)
      (syntax-case val ()
        ((head dots (_ ...) . clauses)
          (and (keyword? #'head #f 'syntax-rules) (id? #'dots))
          (list 'macro '() (clause-patterns #'clauses) #f))
        ((head (_ ...) . clauses)
          (keyword? #'head #f 'syntax-rules)
          (list 'macro '() (clause-patterns #'clauses) #f))
        (_ (list 'macro '() '() #f))))
    (define (named? id)
      (or (not name) (not (id? id)) (eq? (id-sym-name id) name)))
    (define (body-form x)
      (syntax-case x ()
        ((head _ body)
          (and (id? #'head) (eq? (car (binding-of #'head)) 'library-body))
          #'body)
        (_ x)))
    (syntax-case (body-form x) ()
      ((head . rest)
        (and (id? #'head) (not (id-introduced? #'head w)))
        (cond
          ((keyword? #'head 'define 'define)
            (syntax-case #'rest ()
              (((n . formals) . body)
                (named? #'n)
                (list 'procedure (list (strip #'formals)) '() (docstring #'body)))
              ((n val) (named? #'n) (value-shape #'val))
              (_ (list 'variable '() '() #f))))
          ((keyword? #'head 'define-syntax 'define-syntax)
            (syntax-case #'rest ()
              ((_ val) (macro-shape #'val))
              (_ (list 'macro '() '() #f))))
          (else #f)))
      (_ #f)))

  (define (observe-definition! kind id x w mod s origin)
    (let ((obs (current-expansion-observer)))
      (if obs
        (let ((shape (or (definition-shape kind x w mod #f)
                       (and origin
                         (let ((shape (definition-shape kind (car origin) (cdr origin) mod
                                        (id-sym-name id))))
                           (and shape (eq? (car shape) 'procedure) shape)))
                       (list (if (eq? kind 'macro) 'macro 'variable) '() '() #f))))
          (obs 'definition (unit-key (current-unit)) (id-sym-name id) (car shape) (cadr shape)
            (caddr shape) (cadddr shape) s
            (id-introduced? id empty-wrap))))))

  (define (expand-top-sequence body r w s m essew mod)
    (let* ((r (cons '("placeholder" . (placeholder)) r))
           (ribcage (make-empty-ribcage))
           (w (make-wrap (wrap-marks w) (cons ribcage (wrap-subst w)))))
      (define (record-definition! id var kind form value)
        (let ((obs (current-expansion-observer)))
          (if obs
            (obs 'bind (cons (unit-key (current-unit)) var) (id-sym-name id)
              (if (eq? kind 'global-define) 'global 'macro)
              (source-annotation id) form (current-scope obs) (id-introduced? id empty-wrap))))
        (let ((mod (cons 'hygiene (env-key (expansion-env)))))
          (extend-ribcage! ribcage id
            (cons (or (syntax-module id) mod)
              (wrap var top-wrap mod)))))
      (define (top-level-ribcage-has-var? var)
        (let lp ((labels (ribcage-labels ribcage)))
          (and (pair? labels)
            (let ((entry (label/pl->label (car labels))))
              (or (and (pair? entry)
                   (syntax? (cdr entry))
                   (eq? (syntax-expression (cdr entry)) var))
                (lp (cdr labels)))))))
      (define (macro-introduced-identifier? id)
        (not (equal? (wrap-marks (syntax-wrap id)) top-mark)))
      (define (ensure-fresh-name var)
        (define (ribcage-has-var? var)
          ;; check if ribcage contains var.
          ;; Each label is (_ . wrapped) where wrapped is syntax-object
          ;; with expression being the variable.
          (let lp ((labels (ribcage-labels ribcage)))
            (and (pair? labels)
              (let ((entry (label/pl->label (car labels))))
                (or (and (pair? entry)
                     (eq? (syntax-expression (cdr entry)) var))
                  (lp (cdr labels)))))))

        (let lp ((unique var) (n 1))
          (if (ribcage-has-var? unique)
            (let ((tail (string->symbol (number->string n))))
              (lp (symbol-append var '- tail) (+ 1 n)))
            unique)))
      (define (fresh-derived-name id orig-form)
        (ensure-fresh-name
          (symbol-append
            (syntax-expression id)
            '-
            (string->symbol
              (number->string
                (hash (syntax->datum orig-form)))))))

      (define origin #f)
      (define pending-types '())

      (define (parse body r w s m esew mod)
        (let loop ((body body))
          (cond
            ((null? body) '())
            (else
              (let ((head (car body)) (tail (cdr body)))
                (let ((thunks (parse1/recover head r w s m essew mod)))
                  (append thunks (loop tail))))))))

      ;; R1: a top-level form that cannot be expanded is reported, and its place in the output
      ;; is taken by a `&syntax-error` term. A definition of it that has a name still defines the
      ;; name, so that the uses of the name are not errors of their own.
      (define (parse1/recover x r w s m esew mod)
        (if (collecting-sink)
          (begin
            (refill-expansion-fuel!)
            (map
              (lambda (thunk)
                (lambda ()
                  (refill-expansion-fuel!)
                  (recover-with thunk (lambda (d) (make-syntax-error-term s d '())) #t)))
              (recover-with
                (lambda () (parse1 x r w s m esew mod))
                (lambda (d) (recover-top-level-form x d r w s mod m esew))
                #t)))
          (parse1 x r w s m esew mod)))

      (define (recover-top-level-form x d r w s mod0 m esew)
        (let* ((def (take-failed-definer!))
               (mod (if def (cddr def) mod0)))
          (cond
            ((not def) (list (lambda () (make-syntax-error-term s d '()))))
            (else
              (let* ((id (cadr def))
                     (var (if (macro-introduced-identifier? id)
                           (fresh-derived-name id x)
                           (syntax-expression id))))
                (record-definition! id var (if (eq? (car def) 'define) 'global-define 'macro) s #f)
                (cond
                  ((eq? (car def) 'define)
                    (unless (primitive-module? mod)
                      (env-own-variable! (expansion-env) var (unit-key (current-unit)))
                      (env-note-variable! (expansion-env) var))
                    (list (lambda ()
                           (build-global-definition s mod var id (make-syntax-error-term s d '())))))
                  (else
                    (env-note-macro! (expansion-env) var)
                    (let ((term (expand-install-global mod var 'define-syntax-form
                                  (make-constant #f error-transformer) id)))
                      (when (or (eq? m 'e) (memq 'compile esew))
                        (top-level-eval term mod))
                      (if (or (eq? m 'e) (memq 'load esew))
                        (list (lambda () term))
                        '())))))))))

      (define (parse1 x r w s m esew mod)
        (define input-wrap w)
        (define (current-env-for-expansion mod)
          (cond
            ((and (pair? mod) (eq? (car mod) 'hygiene))
              (cons 'hygiene (env-key (expansion-env))))
            (else mod)))

        (call-with-values
          (lambda ()
            (let ((mod (current-env-for-expansion mod)))
              (watch-failed-definer!)
              (syntax-type x r w (source-annotation x) ribcage mod #f)))
          (lambda (type value form e w s mod)
            (stop-watching-failed-definer!)
            (case type
              ((define-form)
                (let* ((id (wrap value w mod))
                       (var (if (macro-introduced-identifier? id)
                             (fresh-derived-name id x)
                             (syntax-expression id))))
                  (unless (primitive-module? mod)
                    (env-own-variable! (expansion-env) var (unit-key (current-unit)))
                    (env-note-variable! (expansion-env) var))
                  (record-definition! id var 'global-define s e)
                  (observe-definition! 'global-define id x input-wrap mod s origin)
                  (list (if (eq? m 'c&e)
                         (let ((x (build-global-definition s mod var id (expand/recover e r w mod s))))
                           (top-level-eval x mod)
                           (lambda () x))
                         (call-with-values
                           (lambda () (resolve-identifier id empty-wrap r mod #t))
                           (lambda (type* value* mod*)
                             (if (eq? type* 'macro)
                               (top-level-eval
                                 (build-global-definition s mod var id (build-void s))
                                 mod))
                             (lambda ()
                               (build-global-definition s mod var id (expand/recover e r w mod s)))))))))
              ((begin-form)
                (syntax-case e ()
                  ((_ exp ...)
                    (let ((outer origin))
                      (unless outer (set! origin (cons x input-wrap)))
                      (let ((thunks (parse #'(exp ...) r w s m essew mod)))
                        (set! origin outer)
                        thunks)))))
              ((eval-when-form)
                (syntax-case e () 
                  [(_ (x ...) e1 e2 ...)
                    (let* ([when-list (parse-when-list e #'(x ...))]
                           [body #'(e1 e2 ...)])
                      (define (recurse m essew)
                        (parse body r w s m essew mod))
                      (cond
                        ((eq? m 'e)
                          (if (memq 'eval when-list)
                            (recurse
                              (if (memq 'expand when-list) 'c&e 'e)
                              '(eval))
                            (begin
                              (if (memq 'expand when-list)
                                (eval-in-scratch-unit
                                  (lambda ()
                                    (expand-top-sequence body r w s 'e '(eval) mod))
                                  mod))
                              '())))
                        ((memq 'load when-list)
                          (cond
                            ((or (memq 'compile when-list)
                                (memq 'expand when-list)
                                (and (eq? m 'c&e) (memq 'eval when-list)))
                              (recurse 'c&e '(compile load)))
                            ((memq m '(c c&e)) (recurse 'c '(load)))
                            (else '())))
                        ((or (memq 'compile when-list)
                            (memq 'expand when-list)
                            (and (eq? m 'c&e) (memq 'eval when-list)))
                          (eval-in-scratch-unit
                            (lambda ()
                              (expand-top-sequence body r w s 'e '(eval) mod))
                            mod)
                          '())
                        (else '())))]))

              ((export-form)
                (syntax-case e ()
                  [(_ name ...)
                    (begin
                      (env-export! (expansion-env) (syntax->datum #'(name ...)))
                      '())]))

              ((re-export-form)
                (syntax-case e ()
                  [(_ name ...)
                    (begin
                      (env-re-export! (expansion-env) (syntax->datum #'(name ...)))
                      '())]))

              ((export!-form)
                (syntax-case e ()
                  [(_ name ...)
                    (begin
                      (env-replace! (expansion-env) (syntax->datum #'(name ...)))
                      '())]))

              ((export-syntax-form)
                (syntax-case e ()
                  [(_ name ...)
                    (parse #'((export name ...)) r w s m essew mod)]))

              ((re-export-syntax-form)
                (syntax-case e ()
                  [(_ name ...)
                    (parse #'((re-export name ...)) r w s m essew mod)]))

              ((import-form)
                (apply-import-form! e s)
                '())

              ((require-form)
                ;; Each library the header of a boot file requires is an import group of its
                ;; linklet, also when nothing in the file refers to it: the linker instantiates
                ;; the groups before the body, as the loader of a boot source requires them.
                (syntax-case e ()
                  [(_ spec ...)
                    (begin
                      (for-each
                        (lambda (spec)
                          (unit-group! (current-unit)
                            (if (and (pair? spec) (eq? (car spec) 'only)) (cadr spec) spec)))
                        (syntax->datum #'(spec ...)))
                      '())]))

              ((provide-form)
                (syntax-case e ()
                  [(_ spec ...)
                    (begin
                      (unit-provide! (current-unit) (syntax->datum #'(spec ...)))
                      '())]))

              ((library-form)
                (parse (list (expand-library-form e s)) r w s m essew mod))

              ((library-unit-form)
                (syntax-case e ()
                  [(_ name version form ...)
                    (expand-library-unit
                      (syntax->datum #'name) (syntax->datum #'version)
                      (lambda (mod)
                        (parse (syntax->list* #'(form ...)) r w s m essew mod)))]))

              ((define-library-form)
                (parse (list (expand-define-library-form e s)) r w s m essew mod))

              ((include-library-declarations-form)
                (psyntax-violation
                  'syntax/include-library-declarations
                  'include-library-declarations
                  "use of 'include-library-declarations' outside define-library"
                  (source-wrap e w s mod)
                  (source-wrap e w s mod)))

              ((declare-role-form)
                (observe-role! e w mod (lambda (label) label))
                '())

              ((declare-type-form)
                (set! pending-types (cons (vector e w s mod r (current-unit)) pending-types))
                '())

              ((define-property-form)
                (call-with-values
                  (lambda () (parse-define-property e w s mod))
                  (lambda (id key-id expr prop-w prop-mod)
                    ;; At top level, the property value must be available
                    ;; while later forms in the same expansion are being
                    ;; expanded, and it must also be emitted so loading the
                    ;; compiled file reinstalls the property.  install-now!
                    ;; handles the expander-side store; install-exp is the
                    ;; runtime/top-level expression preserved in the output
                    ;; when the active eval-when mode requires it.
                    (let* ((wrapped-id (wrap id prop-w prop-mod))
                           (wrapped-key-id (wrap key-id prop-w prop-mod))
                           (id-label/pl
                             (or (visible-bound-property-label/pl wrapped-id empty-wrap prop-mod)
                               (and (top-level-ribcage-has-var? (id-sym-name wrapped-id))
                                 (visible-property-label/pl wrapped-id empty-wrap prop-mod))))
                           (key-label
                             (or (visible-bound-property-label wrapped-key-id empty-wrap prop-mod)
                               (and (top-level-ribcage-has-var? (id-sym-name wrapped-key-id))
                                 (visible-property-label wrapped-key-id empty-wrap prop-mod)))))
                      (unless id-label/pl
                        (psyntax-violation 'property/no-id 'define-property "no visible binding for define-property id" wrapped-id))
                      (unless key-label
                        (psyntax-violation 'property/no-key 'define-property "no visible binding for define-property key" wrapped-key-id))
                      (let* ((id-label (label/pl->label id-label/pl))
                             (global-id-label
                               (or (and (not (primitive-module? prop-mod))
                                     (make-global-property-label prop-mod (id-sym-name wrapped-id)))
                                 id-label))
                             (global-key-label
                               (or (and (not (primitive-module? prop-mod))
                                     (make-global-property-label prop-mod (id-sym-name wrapped-key-id)))
                                 key-label))
                             (property-origin (gen-unique))
                             (expanded (expand expr (macros-only-env r) prop-w prop-mod))
                             (install-exp (expand-install-property global-id-label global-key-label property-origin expanded)))
                        (define (record-property! propval)
                          (extend-ribcage! ribcage wrapped-id
                            (label/pl-with-property id-label/pl key-label propval)))
                        (define (install-now!)
                          (let ((propval (top-level-eval install-exp prop-mod)))
                            (record-property! propval)
                            propval))
                        (let ((key m))
                          (cond
                            ((memv key '(c))
                              (cond
                                ((memq 'compile esew)
                                  (install-now!)
                                  (if (memq 'load esew) (list (lambda () install-exp)) '()))
                                ((memq 'load esew)
                                  (list (lambda () install-exp)))
                                (else '())))
                            ((memv key '(c&e))
                              (install-now!)
                              (list (lambda () install-exp)))
                            (else
                              (if (memq 'eval esew) (install-now!))
                              '()))))))))

              ((define-syntax-form define-syntax-parameter-form)
                (let* ((id (wrap value w mod))
                       (var (if (macro-introduced-identifier? id)
                             (fresh-derived-name id x)
                             (syntax-expression id))))
                  (record-definition! id var 'macro s e)
                  (observe-definition! 'macro id x input-wrap mod s origin)
                  (env-note-macro! (expansion-env) var)
                  (let ((key m))
                    (cond
                      ((memv key '(c))
                        (cond
                          ((memq 'compile esew)
                            (let ((e (expand-and-install-macro mod var type e r w id #t)))
                              (if (and e (memq 'load esew)) (list (lambda () e)) '())))
                          ((memq 'load esew)
                            (list (lambda ()
                                   (expand-and-install-macro mod var type e r w id #f))))
                          (else '())))
                      ((memv key '(c&e))
                        (let ((e (expand-and-install-macro mod var type e r w id #t)))
                          (if e (list (lambda () e)) '())))
                      (else (if (memq 'eval esew)
                             (expand-and-install-macro mod var type e r w id #t))
                        '())))))
              (else
                (list
                  (if (eq? m 'c&e)
                    (let ((x (expand-expr type value form e r w s mod)))
                      (top-level-eval x mod)
                      (lambda () x))
                    (lambda ()
                      (expand-expr type value form e r w s mod)))))))))
      (let* ((thunks (parse body r w s m essew mod))
             (res (begin
                    (check-type-declarations! (reverse pending-types)
                      (lambda (id mod)
                        (or (eq? (unit-kind (current-unit)) 'namespace) (ribcage-defines? ribcage id mod)))
                      (lambda (label) label)
                      #t)
                    (let lp ((thunks thunks))
                      (if (null? thunks)
                        '()
                        (cons ((car thunks)) (lp (cdr thunks))))))))
        (if (null? res) (build-void s) (build-sequence s res)))))

  (define (parse-define-property e w s mod)
    (syntax-case e () 
      [(_ name prop expr)
        (and (id? #'name) (id? #'prop))
        (values #'name #'prop #'expr w mod)]
      [_ (psyntax-violation 'syntax/define-property 'define-property "bad form" (source-wrap e w s mod))]))

  (define (macro-frame-name transformer-stx use-site)
    (cond
      ((identifier? transformer-stx) (syntax->datum transformer-stx))
      ((symbol? transformer-stx) transformer-stx)
      ((and (syntax? use-site) (pair? (syntax-expression use-site)))
        (let ((head (car (syntax-expression use-site))))
          (cond
            ((identifier? head) (syntax->datum head))
            ((syntax? head) (syntax->datum head))
            ((symbol? head) head)
            (else #f))))
      ((identifier? use-site) (syntax->datum use-site))
      ((symbol? use-site) use-site)
      (else #f)))
  (define (macro-expansion-frame transformer-stx use-site)
    (let ((name (macro-frame-name transformer-stx use-site))
          (use-source (source-annotation use-site))
          (transformer-source (source-annotation transformer-stx)))
      (filter
        values
        (list
          (and name (cons 'macro name))
          (and use-source (cons 'use-site use-source))
          (and transformer-source (cons 'transformer-site transformer-source))
          (and use-site (syntax? use-site) (pair? (syntax-expression use-site))
            (cons 'use-form (syntax->datum use-site)))))))

  (define (expand-macro p e r w s rib mod)
    (define transformer (car p))
    (define (macro-use-source use)
      ;; The use-site span, stamped macro-introduced with the use site
      ;; chained for provenance (Gauche `original`-link style).
      (if (vector? use)
        (vector (sourcev-filename use) (sourcev-line use) (sourcev-column use)
          (sourcev-end-line use) (sourcev-end-column use)
          (sourcev-start-byte use) (sourcev-end-byte use)
          'macro (list use))
        use))
    (define (decorate-source x)
      (source-wrap x empty-wrap (macro-use-source s) #f))
    (define (map* f x)
      (match x
        [() '()]
        [(x . x*) (cons (f x) (map* f x*))]
        [x (f x)]))

    (define (rebuild-macro-output x m)
      (cond
        ((pair? x) (decorate-source (map* (lambda (x) (rebuild-macro-output x m)) x)))
        ((syntax? x)
          (let ((w (syntax-wrap x)))
            (let ((ms (wrap-marks w)) (ss (wrap-subst w)))
              (let ((xw (if (and (pair? ms) (eq? (car ms) the-anti-mark))
                          (make-wrap (cdr ms) (if rib (cons rib (cdr ss)) (cdr ss)))
                          (make-wrap (cons m ms) (if rib (cons rib (cons 'shift ss)) (cons 'shift ss))))))
                ;; Carried code keeps its input span; introduced spine with
                ;; no span of its own adopts the use-site span instead of
                ;; staying silent (same rule as `source-wrap`).
                (if (syntax-sourcev x)
                  (wrap-syntax x xw mod)
                  (make-syntax (syntax-expression x) xw (or (syntax-module x) mod) (macro-use-source s)))))))
        ((vector? x)
          (let* ((n (vector-length x)) (v (make-vector n)))
            (let loop ((i 0))
              (if (= i n)
                (begin (if #f #f) v)
                (begin
                  (vector-set! v i (rebuild-macro-output (vector-ref x i) m))
                  (loop (+ i 1)))))
            (decorate-source v)))
        ((symbol? x)
          (psyntax-violation
            'macro/raw-symbol #f
            (format "encountered raw symbol '~a' in macro output" x)
            e
            x))
        (else (decorate-source x))))
    (define (make-property-lookup)
      (lambda args
        (cond
          ((= (length args) 1)
            #f)
          ((= (length args) 2)
            ;; Chez-style property transformers return a procedure.  The
            ;; expander calls that procedure with this lookup closure, which
            ;; accepts (id key-id) and returns the compile-time property value
            ;; for the visible binding pair, or #f if no property is present.
            (let ((id (car args))
                  (key-id (cadr args)))
              (unless (id? id)
                (psyntax-violation 'macro-api/property-lookup #f "first argument to lookup procedure is not an identifier" id))
              (unless (id? key-id)
                (psyntax-violation 'macro-api/property-lookup #f "second argument to lookup procedure is not an identifier" key-id))
              (let ((id-label/pl (visible-bound-property-label/pl id empty-wrap mod))
                    (key-label (visible-bound-property-label key-id empty-wrap mod)))
                (unless id-label/pl
                  (psyntax-violation 'property/no-id #f "no visible binding for property id" id))
                (unless key-label
                  (psyntax-violation 'property/no-key #f "no visible binding for property key" key-id))
                (let* ((p (property-assoc key-label (label/pl->pl id-label/pl)))
                       (value
                         (if p
                           (cdr p)
                           (let ((id-label (label/pl->label id-label/pl)))
                             ;; Only global/top-level identifiers fall through to
                             ;; the top-level store.  A lexical id or key with no
                             ;; local property must not inherit a property from a
                             ;; shadowed global with the same symbol.
                             (if (and (global-property-visible-label? id-label)
                                   (global-property-visible-label? key-label))
                               (lookup-top-level-property id key-id mod)
                               #f)))))
                  ;; SRFI 206: an auxiliary syntax keyword has the property `auxiliary-syntax-name`,
                  ;; whose value is its name. The key is itself an auxiliary syntax keyword.
                  (or value
                    (and (eq? (identifier-auxiliary-name key-id) 'auxiliary-syntax-name)
                      (identifier-auxiliary-name id)))))))
          (else
            (psyntax-violation 'macro-api/property-lookup #f "lookup procedure expects one or two arguments" args)))))
    (define use-form e)
    (define (observe-step! obs mark result)
      (let ((head (if (pair? use-form) (car use-form) use-form))
            (trace? (obs 'trace?)))
        (call-with-values
          (lambda () (id-sym-name&marks head w))
          (lambda (name marks)
            (call-with-values
              (lambda ()
                (if (id? head) (observed-binding head w mod) (values #f #f #f)))
              (lambda (kind target sym)
                (obs 'macro-step mark marks kind target
                  (if (pair? use-form) (source-annotation head) s) s (source-annotation (cdr p))
                  (and trace? (strip use-form))
                  (and trace? (strip result))
                  (and trace? (syntax-identifiers result)))
                (if (and (pair? use-form) (written-span s)
                      (equal? target '((boot base) . quasiquote)))
                  (obs 'data s 'quasiquoted #f
                    (reverse (quasiquote-holes (cdr use-form)))))))))))
    (define (apply-transformer transform e)
      (let* ((out (let ((out (transform e)))
                    (if (procedure? out)
                      (out (make-property-lookup))
                      out)))
             (mark (new-mark))
             (result (rebuild-macro-output out mark))
             (obs (current-expansion-observer)))
        (if obs (observe-step! obs mark result))
        result))

    (let ((old (fluid-ref transformer-environment)))
      (dynamic-wind
        (lambda () (fluid-set! transformer-environment (lambda (k) (k e r w s rib mod))))
        (lambda ()
          (cond
            ((eq? transformer error-transformer) (error-transformer e))
            ((procedure? transformer) (apply-transformer transformer (source-wrap e (anti-mark w) s mod)))
            ((variable-transformer? transformer) (apply-transformer (variable-transformer-procedure transformer) (source-wrap e (anti-mark w) s mod)))
            ((auxiliary-transformer? transformer)
              (psyntax-violation 'syntax/auxiliary-syntax (auxiliary-transformer-name transformer)
                "invalid use of auxiliary syntax" (source-wrap e w s mod)))
            ((type-alias-transformer? transformer)
              (psyntax-violation 'type/alias-use 'define-type "a type alias is not an expression"
                (source-wrap e w s mod)))
            (else (psyntax-violation 'macro/invalid-transformer #f "invalid transformer" p #f))))
        (lambda () (fluid-set! transformer-environment old)))))

  (define (expand-macro-with-frame p e r w s rib mod k)
    ;; p = (transformer . transformer-stx)
    (let ((obs (current-expansion-observer)))
      (if obs
        (let ((head (if (pair? e) (car e) e)))
          (if (id? head)
            (observe-keyword! obs 'ref (if (pair? e) (source-annotation head) s) head w mod)))))
    (with-macro-expansion-frame
      (macro-expansion-frame (cdr p) (source-wrap e (anti-mark w) s mod))
      (lambda ()
        (k (if (collecting-sink)
            ;; R4: a macro use that fails is an `error-form`; the arguments of the macro have no
            ;; known meaning, so it has no children
            (recover-with
              (lambda ()
                (charge-expansion-fuel! e)
                (expand-macro p e r w s rib mod))
              make-error-form
              #f)
            (expand-macro p e r w s rib mod))))))

  ;; R5: a transformer that cannot be expanded or evaluated is the error transformer, after its error
  ;; was reported, so that the uses of the macro are not errors of their own
  (define (eval-local-transformer expanded mod)
    (define (eval-it)
      (let ((p (local-eval expanded mod)))
        (if (not (or (procedure? p) (variable-transformer? p) (auxiliary-transformer? p)
                   (type-alias-transformer? p)))
          (psyntax-violation 'macro/nonprocedure-transformer #f "nonprocedure transformer" p #f))
        p))
    (cond
      ((not (collecting-sink)) (eval-it))
      ((term-contains-errors? expanded) error-transformer)
      (else (recover-with eval-it (lambda (d) error-transformer) #f))))
  (define (eval-local-transformer/expand x r w mod)
    (define (expand-and-eval)
      (eval-local-transformer (expand/recover x r w mod #f) mod))
    (if (type-alias-form? x w mod)
      (call-with-scratch-unit expand-and-eval)
      (expand-and-eval)))
  (define (expand-local-syntax rec? e r w s mod k)
    (syntax-case e () 
      [(_ ((id val) ...) body ...)
        (let ((ids #'(id ...)))
          (unless (valid-bound-ids? ids)
            (report-violation! 'binding/duplicate-keyword #f "duplicate bound keyword" e (duplicate-id ids)))
          (define labels (gen-labels ids))
          (define new-w (make-binding-wrap ids labels w))
          (let ((obs (current-expansion-observer)))
            (if obs
              (for-each (lambda (id label) (observe-macro-binder! obs id label s w)) ids labels)))
          (k #'(body ...)
            (extend-env 
              labels 
              (let ([w (if rec? new-w w)] [trans-r (macros-only-env r)])
                (map (lambda (x)
                    (cons 'macro (cons (eval-local-transformer/expand x trans-r w mod) (wrap x w '(hygiene capy)))))
                  #'(val ...)))
              r)
            new-w
            s mod))]
      [_ (psyntax-violation 'syntax/local-syntax #f "invalid local-syntax form" e #f)]))

  (define (parse-when-list e when-list)
    (let ((result (strip when-list)))
      (let lp ((l result))
        (match l
          (() result)
          ((x . l)
           (match x
             ((or 'compile 'load 'eval 'expand) (lp l))
             (_ (psyntax-violation 'syntax/eval-when 'eval-when "invalid situation" e x))))))))

  (define (lambda-var-list vars)
    (let lvl ((vars vars) (ls '()) (w empty-wrap))
      (cond
        ((pair? vars) (lvl (cdr vars) (cons (wrap (car vars) w #f) ls) w))
        ((id? vars) (cons (wrap vars w #f) ls))
        ((null? vars) ls)
        ((syntax? vars) (lvl (syntax-expression vars) ls (join-wraps w (syntax-wrap vars))))
        (else (cons vars ls)))))
  ;; `syntax-type` of a form of a body, R2: a form that fails is an `error-form`
  (define (syntax-type/recover e r w s rib mod)
    (if (collecting-sink)
      (apply values
        (recover-with
          (lambda () (call-with-values (lambda () (syntax-type e r w s rib mod #f)) list))
          (lambda (d) (let ((m (make-error-form d))) (list 'error-form #f m m w s mod)))
          #t))
      (syntax-type e r w s rib mod #f)))
  (define (syntax-type e r w s rib mod for-car?)
    (cond
      ((error-form? e) (values 'error-form #f e e w s mod))
      ((symbol? e)
        (receive (type value mod*)
          (resolve-identifier e w r mod #t)
          (case type 
            ((macro)
              (if for-car? 
                (values type value e e w s mod)
                (expand-macro-with-frame
                  value e r w s rib mod
                  (lambda (expanded)
                    (syntax-type expanded r empty-wrap s rib mod #f)))))
            ((global)
              (values type value e value w s mod*))
            (else (values type value e e w s mod)))))
      ((pair? e)
        (define first (car e))
        (receive (ftype fval fform fe fw fs fmod) (syntax-type first r w s rib mod #t)
          (observe-special-keyword! ftype e w mod)
          (case ftype
            ((lexical) (values 'call #f e e w s mod))
            ((global) (values 'call #f e e w s mod))
            ((macro)
              (expand-macro-with-frame
                fval e r w s rib mod
                (lambda (expanded)
                  (syntax-type expanded r empty-wrap s rib mod for-car?))))
            ((library-body)
              (call-with-values (lambda () (fval e r w mod))
                (lambda (e r w s mod) (syntax-type e r w s rib mod for-car?))))
            ((core) (values 'core-form fval e e w s mod))
            ((local-syntax) (values 'local-syntax-form fval e e w s mod))
            ((begin) (values 'begin-form #f e e w s mod))
            ((eval-when) (values 'eval-when-form #f e e w s mod))
            ((export) (values 'export-form #f e e w s mod))
            ((re-export) (values 're-export-form #f e e w s mod))
            ((export!) (values 'export!-form #f e e w s mod))
            ((export-syntax) (values 'export-syntax-form #f e e w s mod))
            ((re-export-syntax) (values 're-export-syntax-form #f e e w s mod))
            ((import) (values 'import-form #f e e w s mod))
            ((require) (values 'require-form #f e e w s mod))
            ((provide) (values 'provide-form #f e e w s mod))
            ((library) (values 'library-form #f e e w s mod))
            ((library-unit) (values 'library-unit-form #f e e w s mod))
            ((define-library) (values 'define-library-form #f e e w s mod))
            ((include-library-declarations)
              (values 'include-library-declarations-form #f e e w s mod))
            ((define-property)
              (values 'define-property-form #f e e w s mod))
            ((declare-role)
              (values 'declare-role-form #f e e w s mod))
            ((declare-type)
              (values 'declare-type-form #f e e w s mod))
            ((define-syntax)
              (syntax-case e () 
                [(_ name val)
                  (id? #'name)
                  (values 'define-syntax-form #'name e #'val w s mod)]
                [_ (begin
                     (note-failed-definer! 'define-syntax e w mod)
                     (psyntax-violation 'syntax/define-syntax 'define-syntax "bad define-syntax form"
                       (source-wrap e w s mod)))]))
            ((define-syntax-parameter)
              (syntax-case e () 
                [(_ name val)
                  (id? #'name)
                  (values 'define-syntax-parameter-form #'name e #'val w s mod)]
                [_ (psyntax-violation 'syntax/define-syntax-parameter 'define-syntax-parameter
                     "bad define-syntax-parameter form" (source-wrap e w s mod))]))
            ((define)
              (syntax-case e () 
                [(_ name val)
                  (id? #'name)
                  (values 'define-form #'name e #'val w s mod)]
                [(_ (name . args) e1 e2 ...)
                  (id? #'name)
                  (values 
                    'define-form
                    (wrap #'name w mod)
                    (wrap e w mod)
                    (source-wrap
                        (cons #'lambda (wrap #'(args e1 e2 ...) w mod))
                        empty-wrap s #f)
                    empty-wrap
                    s
                    mod)]
                [(_ name)
                  (id? #'name)
                  (values 
                    'define-form
                    (wrap #'name w mod)
                    (wrap e w mod)
                    (list (make-syntax 'if top-wrap '(hygiene capy)) #f #f)
                    empty-wrap
                    s
                    mod)]
                [_ (begin
                     (note-failed-definer! 'define e w mod)
                     (psyntax-violation 'syntax/define 'define "bad define form"
                       (source-wrap e w s mod)))]))
            (else (values 'call #f e e w s mod)))))
      ((syntax? e)
        (syntax-type (syntax-expression e)
          r
          (join-wraps w (syntax-wrap e))
          (or (source-annotation e) s)
          rib
          (or (syntax-module e) mod)
          for-car?))
      ((self-evaluating? e) (values 'constant #f e e w s mod))
      (else (values 'other #f e e w s mod))))

  (define (expand-install-global mod name type e id)
    (build-global-definition
      #f
      mod
      name
      id
      (build-primcall
        #f
        'make-syntax-transformer
        (list (make-constant #f name)
          (make-constant #f
            (case type 
              ((define-syntax-parameter-form) 'syntax-parameter)
              ((define-property-form) 'property)
              (else 'macro)))
          (build-primcall #f 'cons (list e (make-constant #f id)))))))
  ;; R5: the install expression of the macro NAME, whose transformer is the expression E. A
  ;; transformer that cannot be expanded or evaluated is bound to the error transformer, after
  ;; its error was reported. EVAL? is true when the macro is defined now, not only in the output.
  ;; A type alias that the library does not export is for the expander only: it leaves nothing in the
  ;; output, so a program is the same with its annotations and without. The value is #f then.
  (define (type-alias-form? e w mod)
    (syntax-case (wrap e w mod) ()
      ((operator . _) (and (id? #'operator) (eq? (id-sym-name #'operator) 'make-type-alias-transformer)))
      (_ #f)))
  (define (private-type-alias? name e w mod)
    (and (type-alias-form? e w mod)
      (not (memq name (env-export-internals (expansion-env))))))
  (define (install-private-type-alias! name e r w mod id eval?)
    (define (install)
      (call-with-scratch-unit
        (lambda ()
          (let ((term (expand e r w mod)))
            (env-note-variable! (expansion-env) name)
            (global-extend 'macro name (cons (local-eval term mod) id))))))
    (when eval?
      (if (collecting-sink)
        (recover-with install (lambda (d) #f) #f)
        (install)))
    #f)
  (define (expand-and-install-macro mod name type e r w id eval?)
    (define (install transformer-term)
      (expand-install-global mod name type transformer-term id))
    (define (error-install) (install (make-constant #f error-transformer)))
    (cond
      ((private-type-alias? name e w mod)
        (install-private-type-alias! name e r w mod id eval?))
      ((not (collecting-sink))
        (let* ((expanded (expand e r w mod))
               (x (install expanded)))
          (if eval? (top-level-eval x mod))
          x))
      (else
        (let ((expanded (recover-with
                          (lambda () (expand e r w mod))
                          (lambda (d) (make-syntax-error-term #f d '()))
                          #f)))
          (cond
            ((term-contains-errors? expanded)
              (let ((x (error-install)))
                (if eval? (top-level-eval x mod))
                x))
            (else
              (let ((x (install expanded)))
                (if eval?
                  (recover-with
                    (lambda () (top-level-eval x mod) x)
                    (lambda (d)
                      (let ((x (error-install)))
                        (top-level-eval x mod)
                        x))
                    #f)
                  x))))))))
  (define (expand-install-property id-label key-label origin e)
    (build-call
      #f
      (build-global-reference #f '$sc-define-property! '(hygiene capy))
      (list
        (make-constant #f id-label)
        (make-constant #f key-label)
        e
        (make-constant #f origin))))
  (define (expand e r w mod)

    (receive (type value form e w s mod)
      (syntax-type e r w (source-annotation e) #f mod #f)
      (expand-expr type value form e r w s mod)))


  (define (make-explicit sym e r w s mod)
    (make-syntax (cons sym e) w mod s))

  (define (expand-default-implicit-application e r w s mod)
    (syntax-case e ()
      [(rator rand ...)
        (expand-default-application s #'rator #'(rand ...) r w mod)]
      [()
        (psyntax-violation 'app/missing-operator '|#%app|
          "bad application form: missing operator"
          (source-wrap e w s mod))]
      [_ (psyntax-violation 'app/bad-form '|#%app|
           "bad application form"
           (source-wrap e w s mod))]))

  (define (expand-implicit-app e r w s mod)
    (receive (app-type app-value app-form app-e app-w app-s app-mod)
      (syntax-type (source-wrap '|#%app| w s mod) r empty-wrap s #f mod #t)
      (case app-type
        ((macro core core-form)
          (let ((explicit (make-explicit '|#%app| e r w s mod)))
            (receive (type value form e* w* s* mod*)
              (syntax-type explicit r empty-wrap s #f mod #f)
              (expand-expr type value form e* r w* s* mod*))))
        ((global)
          (let ((var (resolve-global-variable app-mod app-value)))
            (if (and var (variable-bound? var))
              (psyntax-violation 'app/not-syntax '|#%app|
                "#%app binding for application is not syntax"
                (source-wrap e w s mod))
              (expand-default-implicit-application e r w s mod))))
        (else
          (psyntax-violation 'app/missing-binding '|#%app|
            "missing #%app binding for application"
            (source-wrap e w s mod))))))

  (define (expand-expr type value form e r w s mod)
    (cond
      ((eq? type 'declare-role-form)
        (observe-role! e w mod (label->var-in '() '() r))
        (build-void s))
      ((eq? type 'declare-type-form)
        (syntax-error-term/report s no-children
          'type/misplaced #f "a type declaration is not an expression" (source-wrap e w s mod) #f))
      ((eq? type 'define-property-form)
        (parse-define-property e w s mod)
        (syntax-error-term/report s no-children
          'context/definition #f "invalid context for definition" (source-wrap e w s mod) #f))
      ((eq? type 'lexical)
        (let ((obs (current-expansion-observer)))
          (if obs (observe-lexical-ref! obs s value #f (macro-marks? (wrap-marks w)))))
        (build-lexical-reference s e value))
      ((or (eq? type 'core) (eq? type 'core-form))
        (observe-keyword-head! e w mod)
        (if (collecting-sink)
          (recover-with
            (lambda () (value e r w s mod))
            (lambda (d) (make-syntax-error-term s d '()))
            #f)
          (value e r w s mod)))
      ((eq? type 'error-form)
        (make-syntax-error-term s (error-form-diagnostic e) '()))
      ((eq? type 'library-body)
        (call-with-values (lambda () (value e r w mod))
          (lambda (e r w s mod)
            (expand e r w mod))))
      ((eq? type 'lexical-call)
        (expand-call
          (let ((id (car e)))
            (build-lexical-reference (source-annotation id)
              (if (syntax? id) (syntax->datum id) id)
              value))
          e
          r
          w
          s
          mod))
      ((eq? type 'global-call)
        (expand-call
          (build-global-reference (or (source-annotation (car e)) s)
            (if (syntax? value)
              (syntax-expression value)
              value)
            (or (and (syntax? value)
                 (syntax-module value))
              mod))
          e
          r
          w
          s
          mod))
      ((eq? type 'primitive-call)
        (build-primcall s
          value
          (map (lambda (e) (expand e r w mod)) (cdr e))))
      ((eq? type 'global)
        (let ((term (build-global-reference s value mod))
              (obs (current-expansion-observer)))
          (if obs
            (observe-global-ref! obs s (global-ref-key term) (global-ref-name term) #f
              (macro-marks? (wrap-marks w)) value mod))
          term))
      ((eq? type 'constant) (make-constant s (strip e)))
      ((eq? type 'call) (expand-implicit-app e r w s mod))
      ((eq? type 'eval-when-form)
        (observe-keyword-head! e w mod)
        (syntax-case e () 
          [(_ (x ...) e1 e2 ...)
            (let ((when-list (parse-when-list e #'(x ...))))
              (case when-list 
                ((eval) (expand-sequence #'(e1 e2 ...) r w s mod))
                (else (make-void #f))))]))
      ((eq? type 'begin-form)
        (syntax-case e () 
          [(_ e1 e2 ...)
            (expand-sequence #'(e1 e2 ...) r w s mod)]
          [(_) (syntax-error-term/report s no-children
                 'body/empty-begin #f "sequence with no expressions" (source-wrap e w s mod) #f)]))
      ((memq type '(define-form define-syntax-form define-syntax-parameter-form define-property-form))
        ;; the right-hand side of a definition is an expression, whatever the context
        (syntax-error-term/report s
          (lambda ()
            (if (eq? type 'define-form)
              (expand-children (list e) r w mod)
              '()))
          'context/definition #f "definition in expression context, where definitions are not allowed"
          (source-wrap (if (eq? type 'define-form) form e) w s mod) #f))
      ((eq? type 'local-syntax-form)
        (in-scope (obs 'let s)
          (expand-local-syntax value e r w s mod expand-sequence)))
      ((eq? type 'syntax)
        (syntax-error-term/report s no-children
          'scope/pattern-variable #f "reference to pattern variable outside syntax form" (source-wrap e w s mod) #f))
      ((eq? type 'displaced-lexical)
        (syntax-error-term/report s no-children
          'scope/displaced-lexical #f "reference to identifier outside its scope" (source-wrap e w s mod) #f))
      (else (syntax-error-term/report s no-children
              'syntax/unexpected #f "unexpected syntax" (source-wrap e w s mod) #f))))
      
  (define (expand-call x e r w s mod)
    (syntax-case e () 
      [(e0 e1 ...)
        (build-call s x (map (lambda (e) (expand e r w mod)) #'(e1 ...)))]))

  (define (expand-application-operands rands r w mod)
    (map (lambda (e) (expand e r w mod)) rands))

  (define (expand-default-application src rator rands r w mod)
    (if (id? rator)
      (receive (type value form e w* s* mod*)
        (syntax-type rator r w (source-annotation rator) #f mod #t)
        (cond
          ((eq? type 'lexical)
            (let ((obs (current-expansion-observer)))
              (if obs (observe-lexical-ref! obs s* value #f (macro-marks? (wrap-marks w*)) #t)))
            (build-call
              src
              (build-lexical-reference s*
                (if (syntax? e) (syntax->datum e) e)
                value)
              (expand-application-operands rands r w mod)))
          ((eq? type 'global)
            (if (equal? mod* '(primitive))
              (build-primcall
                src
                value
                (expand-application-operands rands r w mod))
              (let ((rator (build-global-reference s* value mod*))
                    (obs (current-expansion-observer)))
                (if obs
                  (observe-global-ref! obs s* (global-ref-key rator) (global-ref-name rator) #f
                    (macro-marks? (wrap-marks w*)) value mod* #t))
                (build-call
                  src
                  rator
                  (expand-application-operands rands r w mod)))))
          ((or (eq? type 'macro)
               (eq? type 'core)
               (eq? type 'core-form)
               (eq? type 'begin-form)
               (eq? type 'eval-when-form)
               (eq? type 'define-form)
               (eq? type 'define-syntax-form)
               (eq? type 'define-syntax-parameter-form)
               (eq? type 'define-property-form)
               (eq? type 'declare-role-form)
               (eq? type 'declare-type-form)
               (eq? type 'local-syntax-form))
            (syntax-error-term/report src
              (lambda () (expand-children rands r w mod))
              'app/keyword-as-expression '|#%app|
              "syntactic keyword cannot be used as an expression"
              (source-wrap rator w s* mod) #f))
          (else
            (build-call
              src
              (expand rator r w mod)
              (expand-application-operands rands r w mod)))))
      (build-call
        src
        (expand rator r w mod)
        (expand-application-operands rands r w mod))))

 

  (define (expand-body body outer-form r w mod)
    (in-scope (obs 'body (source-annotation outer-form))
      (expand-body-forms obs body outer-form r w mod)))

  (define (expand-body-forms obs body outer-form r w mod)

    (let* ((r (cons '("placeholder" . (placeholder)) r))
           (ribcage (make-empty-ribcage))
           (pending-types (list '()))
           (w (make-wrap (wrap-marks w) (cons ribcage (wrap-subst w)))))
      (let parse ((body (map (lambda (x) (cons r (wrap x w mod))) body))
                  (ids '())
                  (labels '())
                  (var-ids '())
                  (vars '())
                  (vals '())
                  (bindings '())
                  (expand-tail-expr #f))
        (cond
          ((null? body)
            (if (not (valid-bound-ids? ids))
              (report-violation! 'binding/duplicate-definition #f
                "invalid or duplicate identifier in definition" outer-form (duplicate-id (reverse ids))
                'helps '("the first definition is the one that is kept")))
            (set-cdr! r (extend-env labels bindings (cdr r)))
            (check-type-declarations! (reverse (car pending-types))
              (lambda (id mod)
                (call-with-values (lambda () (observed-binding id empty-wrap mod))
                  (lambda (kind target sym) (eq? kind 'lexical))))
              (label->var-in labels bindings r)
              #f)
            (let ((src (source-annotation outer-form))
                  (expand-tail-expr
                    (or expand-tail-expr
                      (begin
                        (if (null? ids)
                          (report-violation! 'body/empty #f "empty body" outer-form #f)
                          (report-violation! 'body/no-expression #f
                            "body should end with an expression" outer-form #f))
                        (lambda () (make-void #f))))))
              (let lp ((var-ids var-ids) (vars vars) (vals vals) (tail (expand-tail-expr)))
                (cond
                  ((null? var-ids) tail)
                  ((not (car var-ids))
                    (lp (cdr var-ids) (cdr vars) (cdr vals) (make-sequence src ((car vals)) tail)))
                  (else
                    (let ((var-ids (map (lambda (id) (or id '_)) (reverse var-ids)))
                          (vars (map (lambda (var) (or var (gen-lexical '_))) (reverse vars)))
                          (vals (map (lambda (expand-expr id)
                                      (if id
                                        (expand-expr)
                                        (make-sequence
                                          src
                                          (expand-expr)
                                          (make-void #f))))
                                 (reverse vals)
                                 (reverse var-ids))))

                      (build-letrec* src var-ids vars vals tail)))))))
          (expand-tail-expr
            (parse body ids labels (cons #f var-ids) (cons #f vars) (cons expand-tail-expr vals) bindings #f))
          (else
            (let ((e (cdar body)) (er (caar body)) (body (cdr body)))
              (call-with-values
                (lambda () (syntax-type/recover e er empty-wrap (source-annotation e) ribcage mod))
                (lambda (type value form e w s mod)
                  (cond
                    ((eq? type 'define-form)
                      (define id (wrap value w mod))
                      (define label (gen-label))
                      (define var (gen-var id))

                      (if obs (observe-binder! obs id var s empty-wrap))
                      (extend-ribcage! ribcage id label)
                      (parse body
                        (cons id ids)
                        (cons label labels)
                        (cons id var-ids)
                        (cons var vars)
                        (cons (let ((wrapped (source-wrap e w s mod)))
                               (lambda () (expand/recover wrapped er empty-wrap mod s)))
                          vals)
                        (cons (cons 'lexical var) bindings)
                        #f))
                    ((eq? type 'begin-form)
                      (syntax-case e () 
                        [(_ es ...)
                          (parse (let f ((forms #'(es ...)))
                                    (if (null? forms)
                                      body 
                                      (cons (cons er (wrap (car forms) w mod))
                                        (f (cdr forms)))))
                                 ids 
                                 labels
                                 var-ids
                                 vars
                                 vals
                                 bindings 
                                 #f)]))
                    ((eq? type 'declare-role-form)
                      (observe-role! e w mod (label->var-in labels bindings er))
                      (parse body ids labels var-ids vars vals bindings expand-tail-expr))
                    ((eq? type 'declare-type-form)
                      (set-car! pending-types
                        (cons (vector e w s mod er (current-unit)) (car pending-types)))
                      (parse body ids labels var-ids vars vals bindings expand-tail-expr))
                    ((eq? type 'define-syntax-form)
                      (define id (wrap value w mod))
                      (define label (gen-label))
                      (define trans-r (macros-only-env er))
                      (define transformer (eval-local-transformer/expand e trans-r w mod))
                      (note-auxiliary-label! label transformer)
                      (if obs (observe-macro-binder! obs id label s empty-wrap))
                      (extend-ribcage! ribcage id label)
                      (set-cdr!
                        r
                        (extend-env
                          (list label)
                          (list (cons 'macro (cons transformer id)))
                          (cdr r)))
                      (parse body (cons id ids) labels var-ids vars vals bindings #f))
                    ((eq? type 'define-syntax-parameter-form)
                      (define id (wrap value w mod))
                      (define label (gen-label))
                      (define trans-r (macros-only-env er))
                      (define transformer (eval-local-transformer/expand e trans-r w mod))
                      (note-auxiliary-label! label transformer)
                      (if obs (observe-macro-binder! obs id label s empty-wrap))
                      (extend-ribcage! ribcage id label)
                      (set-cdr!
                        r
                        (extend-env
                          (list label)
                          (list (cons 'syntax-parameter (cons transformer id)))
                          (cdr r)))
                      (parse body (cons id ids) labels var-ids vars vals bindings #f))
                    ((eq? type 'define-property-form)
                      (call-with-values
                        (lambda () (parse-define-property e w s mod))
                        (lambda (id key-id expr prop-w prop-mod)
                          ;; Internal define-property is purely compile-time:
                          ;; evaluate the property expression now, attach it to
                          ;; the current body's ribcage, and continue parsing
                          ;; definitions without adding a run-time binding.
                          (let* ((wrapped-id (wrap id prop-w prop-mod))
                                 (wrapped-key-id (wrap key-id prop-w prop-mod))
                                 (id-label/pl (visible-bound-property-label/pl wrapped-id empty-wrap prop-mod))
                                 (key-label (visible-bound-property-label wrapped-key-id empty-wrap prop-mod)))
                            (unless id-label/pl
                              (psyntax-violation 'property/no-id 'define-property "no visible binding for define-property id" wrapped-id))
                            (unless key-label
                              (psyntax-violation 'property/no-key 'define-property "no visible binding for define-property key" wrapped-key-id))
                            (let ((propval (local-eval (expand expr (macros-only-env er) prop-w prop-mod) prop-mod)))
                              (extend-ribcage! ribcage wrapped-id
                                (label/pl-with-property id-label/pl key-label propval))
                              (parse body ids labels var-ids vars vals bindings #f))))))
                    ((eq? type 'local-syntax-form)
                      (expand-local-syntax
                        value
                        e
                        er
                        w
                        s
                        mod
                        (lambda (forms er w s mod)
                          (parse (let f ((forms forms))
                                  (if (null? forms)
                                    body
                                    (cons (cons er (wrap (car forms) w mod)) (f (cdr forms)))))
                            ids
                            labels
                            var-ids
                            vars
                            vals
                            bindings
                            #f))))
                    
                    (else
                      (let ((wrapped (source-wrap e w s mod)))
                        (parse body ids labels var-ids vars vals bindings
                          (lambda ()
                            (expand/recover wrapped er empty-wrap mod s))))))))))))))
  (define (gen-var id)
    (let ((id (if (syntax? id) (syntax-expression id) id)))
      (gen-lexical id)))
  ;; The symbols of X, in the order `strip` leaves them, as (symbol . marks) with the marks the
  ;; identifier resolves with.
  (define (syntax-identifiers x)
    (define (walk x marks out)
      (cond
        ((syntax? x)
          (walk (syntax-expression x) (join-marks marks (wrap-marks (syntax-wrap x))) out))
        ((pair? x) (walk (cdr x) marks (walk (car x) marks out)))
        ((vector? x)
          (let loop ((i 0) (out out))
            (if (= i (vector-length x))
              out
              (loop (+ i 1) (walk (vector-ref x i) marks out)))))
        ((symbol? x) (cons (cons x marks) out))
        (else out)))
    (reverse (walk x '() '())))
  (define (strip x)
    (cond
      ((syntax? x) (strip (syntax-expression x)))
      ((pair? x) (cons (strip (car x)) (strip (cdr x))))
      ((vector? x) (list->vector (strip (vector->list x))))
      (else x)))

  ;; Set once a custom ellipsis is bound, by `with-ellipsis`. Until then no lexical environment has an
  ;; ellipsis binding, and an identifier is the ellipsis iff it is free-identifier=? to `...`.
  (define custom-ellipsis-bound? #f)
  (define ellipsis-keyword (make-syntax '... top-wrap '(hygiene capy)))
  (define (ellipsis? e r mod)
    (and (nonsymbol-id? e)
      (if custom-ellipsis-bound?
        (call-with-values
          (lambda ()
            (resolve-identifier
              (make-syntax '$sc-ellipsis (syntax-wrap e) (or (syntax-module e) mod) #f)
              empty-wrap
              r
              mod
              #f))
          (lambda (type value mod)
            (if (eq? type 'ellipsis)
              (bound-id=? e value)
              (free-id=? e ellipsis-keyword))))
        (free-id=? e ellipsis-keyword))))

  (define (lambda-formals orig-args)
    (define (req args rreq)
      (syntax-case args ()
        [() (check (reverse rreq) #f)]
        [(a . b) (id? #'a)
          (req #'b (cons #'a rreq))]
        [r (id? #'r)
          (check (reverse rreq) #'r)]
        [else
          (psyntax-violation 'syntax/lambda-formals 'lambda "invalid argument list" orig-args args)]))
    (define (check req rest)
      (cond
        [(distinct-bound-ids? (if rest (cons rest req) req))
          (values req #f rest #f)]
        [else
          (begin
            (let ([ids (append req (if rest (list rest) '()))])
              (report-violation! 'binding/duplicate-formal 'lambda "duplicate argument names" orig-args
                (duplicate-id ids)
                'labels (duplicate-id-labels ids)
                'helps '("each argument of a lambda needs its own name")))
            (values req #f rest #f))]))
    (req orig-args '()))

  ;; (%library-body (name ...) form): FORM, with every identifier of it taken to be
  ;; in the library NAME. The body of a library comes straight from the reader, with
  ;; no module, and is expanded under the environment of the library.
  (define (expand-library-body e r w mod)
    (letrec* ((remodulate
                (lambda (x mod)
                  (cond
                    ((pair? x) (cons (remodulate (car x) mod) (remodulate (cdr x) mod)))
                    ((syntax? x)
                      (make-syntax
                        (remodulate (syntax-expression x) mod)
                        (syntax-wrap x)
                        mod
                        (syntax-sourcev x)))
                    ((vector? x)
                      (let* ((n (vector-length x)) (v (make-vector n)))
                        (let loop ((i 0))
                          (if (= i n)
                            (begin (if #f #f) v)
                            (begin (vector-set! v i (remodulate (vector-ref x i) mod)) (loop (+ 1 i)))))))
                    (else x)))))
      (syntax-case e ()
        ((_ mod exp)
          (module-name? #'mod)
          (let ((mod (cons 'private (syntax->datum #'mod))))
            (values (remodulate #'exp mod) r w (source-annotation #'exp) mod)))
        (_ (psyntax-violation 'syntax/no-match #f "source expression failed to match any pattern" e)))))

  (define expand-syntax
    (letrec* ((gen-syntax
                (lambda (src e r maps ellipsis? mod)
                  (if (id? e)
                    (call-with-values
                      (lambda () (resolve-identifier e empty-wrap r mod #f))
                      (lambda (type value mod)
                        (let ((key type))
                          (cond
                            ((memv key '(syntax))
                              (let ((obs (current-expansion-observer)))
                                (if obs
                                  (observe-lexical-ref! obs (source-annotation e) (car value) #f
                                    (id-introduced? e empty-wrap))))
                              (call-with-values
                                (lambda () (gen-ref src (car value) (cdr value) maps))
                                (lambda (var maps) (values (list 'ref var) maps))))
                            ((ellipsis? e r mod) (psyntax-violation 'macro/misplaced-ellipsis 'syntax "misplaced ellipsis" src))
                            (else
                              (values (list 'quote e) maps))))))
                    (let* ((tmp e) (tmp-1 ($sc-dispatch tmp '(any any))))
                      (if (and tmp-1 (apply (lambda (dots e) (ellipsis? dots r mod)) tmp-1))
                        (apply (lambda (dots e) (gen-syntax src e r maps (lambda (e r mod) #f) mod)) tmp-1)
                        (let ((tmp-1 ($sc-dispatch tmp '(any any . any))))
                          (if (and tmp-1 (apply (lambda (x dots y) (ellipsis? dots r mod)) tmp-1))
                            (apply (lambda (x dots y)
                                    (let f ((y y)
                                            (k (lambda (maps)
                                                (call-with-values
                                                  (lambda ()
                                                    (gen-syntax src x r (cons '() maps) ellipsis? mod))
                                                  (lambda (x maps)
                                                    (if (null? (car maps))
                                                      (psyntax-violation 'macro/extra-ellipsis 'syntax "extra ellipsis" src)
                                                      (values (gen-map x (car maps)) (cdr maps))))))))
                                      (let* ((tmp y) (tmp ($sc-dispatch tmp '(any . any))))
                                        (if (and tmp
                                             (apply (lambda (dots y) (ellipsis? dots r mod)) tmp))
                                          (apply (lambda (dots y)
                                                  (f y
                                                    (lambda (maps)
                                                      (call-with-values
                                                        (lambda () (k (cons '() maps)))
                                                        (lambda (x maps)
                                                          (if (null? (car maps))
                                                            (psyntax-violation
                                                              'macro/extra-ellipsis
                                                              'syntax
                                                              "extra ellipsis"
                                                              src)
                                                            (values
                                                              (gen-mappend x (car maps))
                                                              (cdr maps))))))))
                                            tmp)
                                          (call-with-values
                                            (lambda () (gen-syntax src y r maps ellipsis? mod))
                                            (lambda (y maps)
                                              (call-with-values
                                                (lambda () (k maps))
                                                (lambda (x maps) (values (gen-append x y) maps)))))))))
                              tmp-1)
                            (let ((tmp-1 ($sc-dispatch tmp '(any . any))))
                              (if tmp-1
                                (apply (lambda (x y)
                                        (call-with-values
                                          (lambda () (gen-syntax src x r maps ellipsis? mod))
                                          (lambda (x maps)
                                            (call-with-values
                                              (lambda () (gen-syntax src y r maps ellipsis? mod))
                                              (lambda (y maps) (values (gen-cons x y) maps))))))
                                  tmp-1)
                                (let ((tmp-1 ($sc-dispatch tmp '#(vector (any . each-any)))))
                                  (if tmp-1
                                    (apply (lambda (e1 e2)
                                            (call-with-values
                                              (lambda ()
                                                (gen-syntax src (cons e1 e2) r maps ellipsis? mod))
                                              (lambda (e maps) (values (gen-vector e) maps))))
                                      tmp-1)
                                    (let ((tmp-1 (list tmp)))
                                      (if (and tmp-1
                                           (apply (lambda (x) (eq? (syntax->datum x) nil)) tmp-1))
                                        (apply (lambda (x) (values nil maps)) tmp-1)
                                        (let ((tmp ($sc-dispatch tmp '())))
                                          (if tmp
                                            (apply (lambda () (values ''() maps)) tmp)
                                            (values (list 'quote e) maps))))))))))))))))
              (gen-ref
                (lambda (src var level maps)
                  (cond
                    ((= level 0) (values var maps))
                    ((null? maps) (psyntax-violation 'macro/missing-ellipsis 'syntax "missing ellipsis" src))
                    (else (call-with-values
                           (lambda () (gen-ref src var (- level 1) (cdr maps)))
                           (lambda (outer-var outer-maps)
                             (let ((b (assq outer-var (car maps))))
                               (if b
                                 (values (cdr b) maps)
                                 (let ((inner-var (gen-var 'tmp)))
                                   (values
                                     inner-var
                                     (cons (cons (cons outer-var inner-var) (car maps)) outer-maps)))))))))))
              (gen-mappend (lambda (e map-env) (list 'apply '(boot-prim append) (gen-map e map-env))))
              (gen-map
                (lambda (e map-env)
                  (let ((formals (map cdr map-env)) (actuals (map (lambda (x) (list 'ref (car x))) map-env)))
                    (cond
                      ((eq? (car e) 'ref) (car actuals))
                      ((and-map (lambda (x) (and (eq? (car x) 'ref) (memq (cadr x) formals))) (cdr e))
                        (cons 'map
                          (cons (list 'primitive (car e))
                            (map (let ((r (map cons formals actuals)))
                                  (lambda (x) (cdr (assq (cadr x) r))))
                              (cdr e)))))
                      (else (cons 'map (cons (list 'lambda formals e) actuals)))))))
              (gen-cons
                (lambda (x y)
                  (let ((key (car y)))
                    (cond
                      ((memv key '(quote))
                        (cond
                          ((eq? (car x) 'quote) (list 'quote (cons (cadr x) (cadr y))))
                          ((eq? (cadr y) '()) (list 'list x))
                          (else (list 'cons x y))))
                      ((memv key '(list)) (cons 'list (cons x (cdr y))))
                      (else (list 'cons x y))))))
              (gen-append (lambda (x y) (if (equal? y ''()) x (list 'append x y))))
              (gen-vector
                (lambda (x)
                  (cond
                    ((eq? (car x) 'list) (cons 'vector (cdr x)))
                    ((eq? (car x) 'quote) (list 'quote (list->vector (cadr x))))
                    (else (list 'list->vector x)))))
              (regen (lambda (x)
                      (let ((key (car x)))
                        (cond
                          ((memv key '(ref)) (build-lexical-reference no-source (cadr x) (cadr x)))
                          ((memv key '(primitive)) (build-primref no-source (cadr x)))
                          ((memv key '(quote)) (build-data no-source (cadr x)))
                          ((memv key '(lambda))
                            (if (list? (cadr x))
                              (build-simple-lambda no-source (cadr x) (cadr x) '() (regen (caddr x)))
                              (error #f "how did we get here" x)))
                          ((memv key '(map))
                            (build-call no-source
                              (build-global-reference no-source 'map '(hygiene boot prim))
                              (map regen (cdr x))))
                          ((memv key '(append))
                            (build-call no-source
                              (build-global-reference no-source 'append '(hygiene boot prim))
                              (map regen (cdr x))))
                          ((memv key '(boot-prim))
                            (build-global-reference no-source (cadr x) '(hygiene boot prim)))
                          (else (build-primcall no-source (car x) (map regen (cdr x)))))))))
      (lambda (e r w s mod)
        (let* ((e (source-wrap e w s mod)) (tmp e) (tmp ($sc-dispatch tmp '(_ any))))
          (if tmp
            (apply (lambda (x)
                    (let ((obs (current-expansion-observer)) (span (written-span (source-annotation x))))
                      (if (and obs span)
                        (obs 'data span 'template (id-introduced? x empty-wrap)
                          (reverse (syntax-template-holes x r mod)))))
                    (call-with-values
                      (lambda ()
                        (gen-syntax e x r '() ellipsis? mod))
                      (lambda (e maps) (regen e))))
              tmp)
            (psyntax-violation 'syntax/syntax 'syntax "bad `syntax' form" e))))))
  (define expand-syntax-case
    (letrec* ((convert-pattern
                (lambda (pattern keys ellipsis? mod)
                  (letrec* ((cvt* (lambda (p* n ids)
                                   (let* ((tmp p*) (tmp ($sc-dispatch tmp '(any . any))))
                                     (if tmp
                                       (apply (lambda (x y)
                                               (call-with-values
                                                 (lambda () (cvt* y n ids))
                                                 (lambda (y ids)
                                                   (call-with-values
                                                     (lambda () (cvt x n ids))
                                                     (lambda (x ids) (values (cons x y) ids))))))
                                         tmp)
                                       (cvt p* n ids)))))
                            (v-reverse
                              (lambda (x)
                                (let loop ((r '()) (x x))
                                  (if (not (pair? x)) (values r x) (loop (cons (car x) r) (cdr x))))))
                            (cvt (lambda (p n ids)
                                  (if (id? p)
                                    (cond
                                      ((bound-id-member? p keys)
                                        (let ((obs (current-expansion-observer)))
                                          (if obs
                                            (observe-keyword! obs 'ref (source-annotation p) p empty-wrap mod)))
                                        (values (vector 'free-id p) ids))
                                      ((free-id=? p (make-syntax '_ top-wrap '(hygiene capy)))

                                        (values '_ ids))
                                      (else (values 'any (cons (cons p n) ids))))
                                    (let* ((tmp p) (tmp-1 ($sc-dispatch tmp '(any any))))
                                      (if (and tmp-1 (apply (lambda (x dots) (ellipsis? dots)) tmp-1))
                                        (apply (lambda (x dots)
                                                (call-with-values
                                                  (lambda () (cvt x (+ 1 n) ids))
                                                  (lambda (p ids)
                                                    (values
                                                      (if (eq? p 'any) 'each-any (vector 'each p))
                                                      ids))))
                                          tmp-1)
                                        (let ((tmp-1 ($sc-dispatch tmp '(any any . any))))
                                          (if (and tmp-1
                                               (apply (lambda (x dots ys) (ellipsis? dots)) tmp-1))
                                            (apply (lambda (x dots ys)
                                                    (call-with-values
                                                      (lambda () (cvt* ys n ids))
                                                      (lambda (ys ids)
                                                        (call-with-values
                                                          (lambda () (cvt x (+ n 1) ids))
                                                          (lambda (x ids)
                                                            (call-with-values
                                                              (lambda () (v-reverse ys))
                                                              (lambda (ys e)
                                                                (values (vector 'each+ x ys e) ids))))))))
                                              tmp-1)
                                            (let ((tmp-1 ($sc-dispatch tmp '(any . any))))
                                              (if tmp-1
                                                (apply (lambda (x y)
                                                        (call-with-values
                                                          (lambda () (cvt y n ids))
                                                          (lambda (y ids)
                                                            (call-with-values
                                                              (lambda () (cvt x n ids))
                                                              (lambda (x ids) (values (cons x y) ids))))))
                                                  tmp-1)
                                                (let ((tmp-1 ($sc-dispatch tmp '())))
                                                  (if tmp-1
                                                    (apply (lambda () (values '() ids)) tmp-1)
                                                    (let ((tmp-1 ($sc-dispatch
                                                                  tmp
                                                                  '#(vector each-any))))
                                                      (if tmp-1
                                                        (apply (lambda (x)
                                                                (call-with-values
                                                                  (lambda () (cvt x n ids))
                                                                  (lambda (p ids)
                                                                    (values (vector 'vector p) ids))))
                                                          tmp-1)
                                                        (let ((x tmp))
                                                          (values (vector 'atom (strip p)) ids))))))))))))))))
                    (cvt pattern 0 '()))))
              (build-dispatch-call
                (lambda (pvars exp y r mod pat)
                  (let ((ids (map car pvars)) (levels (map cdr pvars)))
                    ;; `let*`: the order the names and labels are made in is part of the output.
                    (let* ((new-vars (map gen-var ids)) (labels (gen-labels ids)))
                      (if pat
                        (let ((obs (current-expansion-observer)))
                          (if obs (observe-pattern-binders! obs ids new-vars pat))))
                      (build-primcall
                        no-source
                        'apply
                        (list (build-simple-lambda
                               no-source
                               (map syntax->datum ids)
                               new-vars
                               '()
                               (expand
                                 exp
                                 (extend-env
                                   labels
                                   (map (lambda (var level) (cons 'syntax (cons var level)))
                                     new-vars
                                     (map cdr pvars))
                                   r)
                                 (make-binding-wrap ids labels empty-wrap)
                                 mod))
                          y))))))
              (gen-clause
                (lambda (x keys clauses r pat fender exp mod)
                  (call-with-values
                    (lambda () (convert-pattern pat keys (lambda (e) (ellipsis? e r mod)) mod))
                    (lambda (p pvars)
                      (cond
                        ((not (and-map (lambda (x) (not (ellipsis? (car x) r mod))) pvars))
                          (psyntax-violation 'macro/misplaced-ellipsis 'syntax-case "misplaced ellipsis" pat))
                        ((not (distinct-bound-ids? (map car pvars)))
                          (psyntax-violation 'macro/duplicate-pattern-variable 'syntax-case "duplicate pattern variable" pat))
                        (else (let ((y (gen-var 'tmp)))
                               (build-call
                                 no-source
                                 (build-simple-lambda
                                   no-source
                                   (list 'tmp)
                                   (list y)
                                   '()
                                   (let ((y (build-lexical-reference no-source 'tmp y)))
                                     (build-conditional
                                       no-source
                                       (let* ((tmp fender) (tmp ($sc-dispatch tmp '#(atom #t))))
                                         (if tmp
                                           (apply (lambda () y) tmp)
                                           (build-conditional
                                             no-source
                                             y
                                             (build-dispatch-call pvars fender y r mod #f)
                                             (build-data no-source #f))))
                                       (build-dispatch-call pvars exp y r mod pat)
                                       (gen-syntax-case x keys clauses r mod))))
                                 (list (if (eq? p 'any)
                                        (build-primcall no-source 'list (list x))
                                        (build-call
                                          no-source
                                          (build-global-reference no-source '$sc-dispatch
                                            '(hygiene boot psyntax-exp))
                                          (list x (build-data no-source p)))))))))))))
              (gen-syntax-case
                (lambda (x keys clauses r mod)
                  (if (null? clauses)
                    (build-call
                      no-source
                      (build-global-reference no-source 'psyntax-violation '(hygiene boot raise))
                      (list (build-data no-source 'syntax/no-match)
                        (build-data no-source #f)
                        (build-data no-source "source expression failed to match any pattern")
                        x))
                    (let* ((tmp-1 (car clauses)) (tmp ($sc-dispatch tmp-1 '(any any))))
                      (if tmp
                        (apply (lambda (pat exp)
                                (if (and (id? pat)
                                     (and-map
                                       (lambda (x) (not (free-id=? pat x)))
                                       (cons (make-syntax '... top-wrap '(hygiene capy)) keys)))
                                  (if (free-id=? pat (make-syntax '_ top-wrap '(hygiene capy)))
                                    (expand exp r empty-wrap mod)
                                    (let* ((var (gen-var pat)) (labels (list (gen-label))))
                                      (let ((obs (current-expansion-observer)))
                                        (if obs (observe-pattern-binders! obs (list pat) (list var) pat)))
                                      (build-call
                                        no-source
                                        (build-simple-lambda
                                          no-source
                                          (list (syntax->datum pat))
                                          (list var)
                                          '()
                                          (expand
                                            exp
                                            (extend-env labels (list (cons 'syntax (cons var 0))) r)
                                            (make-binding-wrap (list pat) labels empty-wrap)
                                            mod))
                                        (list x))))
                                  (gen-clause x keys (cdr clauses) r pat #t exp mod)))
                          tmp)
                        (let ((tmp ($sc-dispatch tmp-1 '(any any any))))
                          (if tmp
                            (apply (lambda (pat fender exp)
                                    (gen-clause x keys (cdr clauses) r pat fender exp mod))
                              tmp)
                            (psyntax-violation 'syntax/syntax-case 'syntax-case "invalid clause" (car clauses))))))))))
      (lambda (e r w s mod)
        (let* ((e (source-wrap e w s mod)) (tmp-1 e) (tmp ($sc-dispatch tmp-1 '(_ any each-any . each-any))))
          (if tmp
            (apply (lambda (val key m)
                    (if (and-map (lambda (x) (and (id? x) (not (ellipsis? x r mod)))) key)
                      (let ((x (gen-var 'tmp)))
                        (let ((obs (current-expansion-observer)))
                          (if obs
                            (for-each (lambda (k) (observe-keyword! obs 'ref (source-annotation k) k empty-wrap mod))
                              key)))
                        (build-call
                          s
                          (build-simple-lambda
                            no-source
                            (list 'tmp)
                            (list x)
                            '()
                            (gen-syntax-case (build-lexical-reference no-source 'tmp x) key m r mod))
                          (list (expand val r empty-wrap mod))))
                      (psyntax-violation 'syntax/syntax-case 'syntax-case "invalid literals list" e)))
              tmp)
            (psyntax-violation 'syntax/no-match #f "source expression failed to match any pattern" tmp-1))))))

  (define expand-with-ellipsis
    (lambda (e r w s mod)
      (syntax-case e ()
        [(_ dots e1 e2 ...)
          (let ((id (if (symbol? #'dots)
                     '$sc-ellipsis
                     (make-syntax
                       '$sc-ellipsis
                       (syntax-wrap #'dots)
                       (syntax-module #'dots)
                       (syntax-sourcev #'dots)))))
            (let ((ids (list id))
                  (labels (list (gen-label)))
                  (bindings (list (cons 'ellipsis (source-wrap #'dots w s mod)))))
              (set! custom-ellipsis-bound? #t)
              (let ((nw (make-binding-wrap ids labels w)) (nr (extend-env labels bindings r)))
                (expand-body #'(e1 e2 ...) (source-wrap e nw s mod) nr nw mod))))])))


  (define (expand-syntax-parameterize e r w s mod)
    (syntax-case e ()
      ((_ ((var val) ...) e1 e2 ...)
       (valid-bound-ids? #'(var ...))
       (let ((names
              (map (lambda (x)
                     (call-with-values
                         (lambda () (resolve-identifier x w r mod #f))
                       (lambda (type value mod)
                         (case type
                           ((displaced-lexical)
                            (psyntax-violation 'scope/out-of-context 'syntax-parameterize
                                              "identifier out of context"
                                              e
                                              (source-wrap x w s mod)))
                           ((syntax-parameter)
                            value)
                           (else
                            (psyntax-violation 'syntax/syntax-parameterize 'syntax-parameterize
                                              "invalid syntax parameter"
                                              e
                                              (source-wrap x w s mod)))))))
                   #'(var ...)))
             (bindings
              (let ((trans-r (macros-only-env r)))
                (map (lambda (x)
                       (make-binding
                        'syntax-parameter
                        (cons (eval-local-transformer/expand x trans-r w mod) #f)))
                     #'(val ...)))))
         (expand-body #'(e1 e2 ...)
                      (source-wrap e w s mod)
                      (extend-env names bindings r)
                      w
                      mod)))
      (_ (psyntax-violation 'syntax/syntax-parameterize 'syntax-parameterize "bad syntax"
                           (source-wrap e w s mod)))))

  (set! syntax->datum (lambda (x) (strip x)))
  (set! $sc-dispatch (lambda (e p)
                      ;; $sc-dispatch matches an expression against a pattern.  On success
                      ;; it returns the list of expressions bound to each "any" in the
                      ;; pattern; otherwise it returns #f.

                      ;; The pattern language is:

                      ;; pattern:                           matches:
                      ;;   ()                                 empty list
                      ;;   any                                anything
                      ;;   (<pattern>1 . <pattern>2)          (<pattern>1 . <pattern>2)
                      ;;   each-any                           (any*)
                      ;;   #(free-id <key>)                   <key> with free-identifier=?
                      ;;   #(each <pattern>)                  (<pattern>*)
                      ;;   #(each+ p1 (p2_1 ... p2_n) p3)      (p1* (p2_n ... p2_1) . p3)
                      ;;   #(vector <pattern>)                (list->vector <pattern>)
                      ;;   #(atom <object>)                   <object> with "equal?"

                      ;; Vectors are matched by converting them to pairs, on the
                      ;; assumption that they are rare.  If that assumption stops
                      ;; holding, the conversion should give way to a native vector
                      ;; pattern:
                      ;;   #(vector <pattern>*)               #(<pattern>*)

                      (define (match-each e p w mod)
                        (cond
                          ((pair? e)
                            (let ((first (match (car e) p w '() mod)))
                              (and first
                                (let ((rest (match-each (cdr e) p w mod)))
                                  (and rest (cons first rest))))))
                          ((null? e) '())
                          ((syntax? e)
                            (match-each (syntax-expression e)
                              p
                              (join-wraps w (syntax-wrap e))
                              (or (syntax-module e) mod)))
                          (else #f)))

                      (define (match-each+ e x-pat y-pat z-pat w r mod)
                        (let f ((e e) (w w))
                          (cond
                            ((pair? e)
                              (call-with-values (lambda () (f (cdr e) w))
                                (lambda (xr* y-pat r)
                                  (if r
                                    (if (null? y-pat)
                                      (let ((xr (match (car e) x-pat w '() mod)))
                                        (if xr
                                          (values (cons xr xr*) y-pat r)
                                          (values #f #f #f)))
                                      (values
                                        '()
                                        (cdr y-pat)
                                        (match (car e) (car y-pat) w r mod)))
                                    (values #f #f #f)))))
                            ((syntax? e)
                              (f (syntax-expression e)
                                (join-wraps w (syntax-wrap e))))
                            (else
                              (values '() y-pat (match e z-pat w r mod))))))

                      (define (match-each-any e w mod)
                        (cond
                          ((pair? e)
                            (let ((l (match-each-any (cdr e) w mod)))
                              (and l (cons (wrap (car e) w mod) l))))
                          ((null? e) '())
                          ((syntax? e)
                            (match-each-any (syntax-expression e)
                              (join-wraps w (syntax-wrap e))
                              mod))
                          (else #f)))

                      (define (match-empty p r)
                        (cond
                          ((null? p) r)
                          ((eq? p '_) r)
                          ((eq? p 'any) (cons '() r))
                          ((pair? p) (match-empty (car p) (match-empty (cdr p) r)))
                          ((eq? p 'each-any) (cons '() r))
                          (else
                            (case (vector-ref p 0)
                              ((each) (match-empty (vector-ref p 1) r))
                              ((each+) (match-empty (vector-ref p 1)
                                        (match-empty
                                          (reverse (vector-ref p 2))
                                          (match-empty (vector-ref p 3) r))))
                              ((free-id atom) r)
                              ((vector) (match-empty (vector-ref p 1) r))))))

                      (define (combine r* r)
                        (if (null? (car r*))
                          r
                          (cons (map car r*) (combine (map cdr r*) r))))

                      (define (match* e p w r mod src)
                        (cond
                          ((null? p) (and (null? e) r))
                          ((pair? p)
                            (and (pair? e) (match (car e) (car p) w
                                            (match (cdr e) (cdr p) w r mod)
                                            mod)))
                          ((eq? p 'each-any)
                            (let ((l (match-each-any e w mod))) (and l (cons l r))))
                          (else
                            (case (vector-ref p 0)
                              ((each)
                                (if (null? e)
                                  (match-empty (vector-ref p 1) r)
                                  (let ((l (match-each e (vector-ref p 1) w mod)))
                                    (and l
                                      (let collect ((l l))
                                        (if (null? (car l))
                                          r
                                          (cons (map car l) (collect (map cdr l)))))))))
                              ((each+)
                                (call-with-values
                                  (lambda ()
                                    (match-each+ e (vector-ref p 1) (vector-ref p 2) (vector-ref p 3) w r mod))
                                  (lambda (xr* y-pat r)
                                    (and r
                                      (null? y-pat)
                                      (if (null? xr*)
                                        (match-empty (vector-ref p 1) r)
                                        (combine xr* r))))))
                              ((free-id)
                                (and (id? e)
                                  (free-id=? (wrap e w mod) (vector-ref p 1))
                                  (let ((obs (current-expansion-observer)))
                                    (if obs
                                      (observe-keyword! obs 'literal (and src (source-annotation src))
                                        (wrap e w mod) empty-wrap mod))
                                    r)))
                              ((atom) (and (equal? (vector-ref p 1) (strip e)) r))
                              ((vector)
                                (and (vector? e)
                                  (match (vector->list e) (vector-ref p 1) w r mod)))))))

                      (define (match e p w r mod)
                        (cond
                          ((not r) #f)
                          ((eq? p '_) r)
                          ((eq? p 'any) (cons (wrap e w mod) r))
                          ((syntax? e)
                            (match*
                              (syntax-expression e)
                              p
                              (join-wraps w (syntax-wrap e))
                              r
                              (or (syntax-module e) mod)
                              e))
                          (else (match* e p w r mod #f))))

                      (cond
                        ((eq? p 'any) (list e))
                        ((eq? p '_) '())
                        ((syntax? e)
                          (match* (syntax-expression e)
                            p
                            (syntax-wrap e)
                            '()
                            (syntax-module e)
                            e))
                        (else (match* e p empty-wrap '() #f #f)))))

  (set! identifier? (lambda (x) (nonsymbol-id? x)))
  ;; Re-stamp hatch for macros that build code from tracked pieces:
  ;; `opt-source` is a 9-vector sourcev, a source alist, or a syntax
  ;; object donating its span; without it the identifier's span wins,
  ;; else the datum's source properties.
  (set! datum->syntax (lambda (id datum . opt-source)
                       (define source (if (null? opt-source) #f (car opt-source)))
                       (define (props->sourcev props)
                         (cond
                           ((and (vector? props) (>= (vector-length props) 3)) props)
                           ((pair? props)
                             (vector (assq-ref props 'filename)
                               (assq-ref props 'line)
                               (assq-ref props 'column)
                               (assq-ref props 'end-line)
                               (assq-ref props 'end-column)
                               (assq-ref props 'start-byte)
                               (assq-ref props 'end-byte)
                               (assq-ref props 'origin)
                               (assq-ref props 'related-spans)))
                           (else #f)))

                       (define (wrap e)
                         (make-syntax
                           datum
                           (if id (syntax-wrap id) empty-wrap)
                           (if id (syntax-module id) #f)
                           (cond
                             ((and (not source) id (syntax-sourcev id)) (syntax-sourcev id))
                             ((not source) (props->sourcev (source-properties datum)))
                             ((and (alist? source)) (props->sourcev source))
                             ((and (vector? source) (>= (vector-length source) 3)) source)
                             (else (if (not (vector? (syntax-sourcev source)))
                                    (assertion-violation 'datum->syntax "invalid source vector" datum))
                               (syntax-sourcev source)))))
                       (cond
                         ((syntax? datum) (wrap datum))
                         (else (wrap datum)))))

  (set! free-identifier=? (lambda (x y)
                           (if (not (nonsymbol-id? x))
                             (assertion-violation 'free-identifier=? "Expected syntax identifier" x))
                           (if (not (nonsymbol-id? y))
                             (assertion-violation 'free-identifier=? "Expected syntax identifier" y))
                           (free-id=? x y)))
  (set! bound-identifier=? (lambda (x y)
                            (if (not (nonsymbol-id? x))
                              (assertion-violation 'bound-identifier=? "Expected syntax identifier" x))
                            (if (not (nonsymbol-id? y))
                              (assertion-violation 'bound-identifier=? "Expected syntax identifier" y))
                            (bound-id=? x y)))

  (set! generate-identifier
    (lambda args
      (define sym (if (null? args) 'tmp (car args)))
      (unless (symbol? sym)
        (error 'generate-identifier "Expected symbol" sym))
      (wrap (gen-var sym) top-wrap (cons 'hygiene (env-key (expansion-env))))))

  (set! generate-temporaries
    (lambda (ls)
      (let ((x ls)) (if (not (list? x)) (psyntax-violation 'macro-api/generate-temporaries 'generate-temporaries "invalid argument" x)))
      (let ((mod (cons 'hygiene (env-key (expansion-env)))))
        (map (lambda (x) (wrap (gen-var 't) top-wrap mod)) ls))))
  (set! :ellipsis? ellipsis?)
  (set! resolve-r6rs-interface resolve-r6rs-interface*)
  (set! observe-inactive! observe-inactive-clauses!)

  (set! macroexpand (lambda (x . rest)
                     "Expands expression `x` in the context of module `m` or (expansion-env) if `m` is not given."
                     (define (unstrip x)
                       (define (annotate result)
                         (let ((props (source-properties x)))
                           (if (pair? props)
                             (datum->syntax #f result props)
                             (datum->syntax #f result))))

                       (cond
                         ((pair? x) (annotate (cons (unstrip (car x)) (unstrip (cdr x)))))
                         ((vector? x)
                           (annotate (list->vector (map unstrip (vector->list x)))))
                         ((syntax? x) x)
                         (else (annotate x))))

                     (let ((m (if (null? rest) 'e (car rest)))
                           (essew (if (= (length rest) 2) (car (cdr rest)) '(eval))))
                       (*log-time*
                         (lambda ()
                           (define (expand-it)
                             (expand-top-sequence (list (unstrip x)) null-env top-wrap #f m essew
                               (cons 'hygiene (env-key (expansion-env)))))
                           ;; Outside of a file, the form is expanded in a unit of its own.
                           (if (current-unit)
                             (expand-it)
                             (call-with-unit (make-file-unit (expansion-env) #f m) expand-it)))
                         log:trace
                         "psyntax"
                         #f
                         "macroexpand"))))

  ;; The forms of the top level of a file, as the elements of the list they make, or #f.
  (define (form-elements form)
    (let loop ((x form) (out '()))
      (cond
        ((syntax? x) (loop (syntax-expression x) out))
        ((pair? x) (loop (cdr x) (cons (car x) out)))
        ((null? x) (reverse out))
        (else #f))))

  ;; The type of the syntactic binding the identifier H has in the current expansion environment
  ;; (`library`, `import`, `define`, `macro`, ...), or #f when H is not an identifier.
  (define (keyword-type h)
    (and (or (symbol? h) (nonsymbol-id? h))
      (call-with-values
        (lambda () (resolve-identifier h top-wrap null-env #f #f))
        (lambda (type value mod) type))))

  (define (top-form-type form)
    (let ((elements (form-elements form)))
      (and elements (pair? elements) (keyword-type (car elements)))))

  (define (library-keys terms)
    (let loop ((terms terms) (out '()))
      (if (null? terms)
        (reverse out)
        (let ((meta (and (linklet-term? (car terms)) (linklet-term-meta (car terms)))))
          (loop (cdr terms) (if (and meta (library-decl? meta)) (cons (library-decl-key meta) out) out))))))

  (define (library-type? type) (and (memq type '(library define-library)) #t))

  ;; The `define-values` of `(capy)`.
  (define (define-values-keyword? h)
    (and (or (symbol? h) (nonsymbol-id? h))
      (free-id=? (if (symbol? h) (make-syntax h top-wrap #f) h)
        (make-syntax 'define-values top-wrap '(hygiene capy)))))

  ;; A namespace unit declares the variables its forms define before expanding any, so that the
  ;; first form can refer to the last.
  (define (predeclare-unit! unit forms)
    (define (declare! x)
      (let ((d (syntax->datum x)))
        (if (symbol? d) (env-own-variable! (unit-env unit) d (unit-key unit)))))
    (define (formals! f)
      (let ((e (if (syntax? f) (syntax-expression f) f)))
        (if (pair? e)
          (begin (declare! (car e)) (formals! (cdr e)))
          (declare! f))))
    (define (target! t)
      (let ((e (if (syntax? t) (syntax-expression t) t)))
        (if (pair? e) (target! (car e)) (declare! t))))
    (define (scan form)
      (let ((elements (form-elements form)))
        (if (and elements (pair? elements))
          (let ((type (keyword-type (car elements))))
            (cond
              ((and (eq? type 'define) (pair? (cdr elements))) (target! (cadr elements)))
              ((and (pair? (cdr elements)) (define-values-keyword? (car elements)))
                (formals! (cadr elements)))
              ((eq? type 'begin) (for-each scan (cdr elements))))))))
    (if (unit-namespace? unit)
      (let loop ((forms forms))
        (if (and (pair? forms) (not (library-type? (top-form-type (car forms)))))
          (begin (scan (car forms)) (loop (cdr forms)))))))

  ;; The `import` forms of a program stand for the imports of the library the whole file is made
  ;; into. SPECS of one import form are its elements after the keyword.
  (define (import-specs form)
    (let ((elements (form-elements form)))
      (if elements (cdr elements) (cdr (syntax->datum form)))))

  (define (without-version name)
    (if (and (pair? name) (let last? ((l name)) (if (null? (cdr l)) (or (null? (car l)) (pair? (car l))) (last? (cdr l)))))
      (let drop-last ((l name)) (if (null? (cdr l)) '() (cons (car l) (drop-last (cdr l)))))
      name))

  ;; The library the import set SET names, or #f when it names none.
  (define (import-set-ref set)
    (syntax-case set (library only except prefix rename for)
      ((library name) (import-set-ref #'name))
      ((only s . _) (import-set-ref #'s))
      ((except s . _) (import-set-ref #'s))
      ((prefix s . _) (import-set-ref #'s))
      ((rename s . _) (import-set-ref #'s))
      ((for s . _) (import-set-ref #'s))
      ((name . _)
        (let ((datum (syntax->datum set)))
          (and (list? datum)
            (make-import-ref (without-version datum) (source-annotation set)))))
      (_ #f)))

  (define (cond-expand-keyword? h)
    (and (or (symbol? h) (nonsymbol-id? h))
      (free-id=? (if (symbol? h) (make-syntax h top-wrap #f) h)
        (make-syntax 'cond-expand top-wrap #f))))

  ;; The libraries imported by CLAUSE, a declaration of a library or a form of a body: an
  ;; `import`, or the `import`s in all branches of a `cond-expand`, whatever its tests say.
  (define (clause-import-refs clause)
    (let ((elements (form-elements clause)))
      (cond
        ((not (and elements (pair? elements))) '())
        ((eq? (keyword-type (car elements)) 'import)
          (let lp ((sets (cdr elements)) (out '()))
            (if (null? sets)
              (reverse out)
              (lp (cdr sets) (let ((ref (import-set-ref (car sets)))) (if ref (cons ref out) out))))))
        ((cond-expand-keyword? (car elements))
          (apply append
            (map (lambda (branch)
                   (let ((e (form-elements branch)))
                     (if (and e (pair? e)) (apply append (map clause-import-refs (cdr e))) '())))
              (cdr elements))))
        (else '()))))

  ;; The names the `export` clauses among CLAUSES export, as importers see them.
  (define (clause-export-names clauses)
    (define (spec-names spec)
      (syntax-case spec (rename)
        ((rename (internal external) ...) (syntax->datum #'(external ...)))
        ((rename internal external) (list (syntax->datum #'external)))
        (name (if (symbol? (syntax->datum #'name)) (list (syntax->datum #'name)) '()))))
    (apply append
      (map (lambda (clause)
             (syntax-case clause (export)
               ((export spec ...) (apply append (map spec-names #'(spec ...))))
               (_ '())))
        clauses)))

  ;; The `library-header` of a library or define-library form, or #f when it has no name.
  (define (form-library-header form)
    (let ((elements (form-elements form)))
      (and elements (pair? elements) (pair? (cdr elements))
        (let ((name (syntax->datum (cadr elements))))
          (and (pair? name) (list? name)
            (make-library-header (without-version name) (source-annotation (cadr elements))
              (apply append (map clause-import-refs (cddr elements)))
              (clause-export-names (cddr elements))))))))

  (set! read-unit-header
    (lambda (next-form)
      (call-with-expansion-env the-core-env
        (lambda ()
          (let ((first (next-form)))
            (cond
              ((and (not (eof-object? first)) (eq? (top-form-type first) 'require))
                (let ((requires (apply append (map (lambda (spec) (let ((ref (import-set-ref spec))) (if ref (list ref) '())))
                                                    (cdr (form-elements first))))))
                  (let lp ((libraries '()) (imports '()))
                    (let ((form (next-form)))
                      (cond
                        ((eof-object? form)
                          (make-unit-header 'boot requires (reverse libraries) imports))
                        ((and (library-type? (top-form-type form)) (form-library-header form))
                          => (lambda (header) (lp (cons header libraries) imports)))
                        (else
                          (lp libraries (append imports (clause-import-refs form)))))))))
              ((and (not (eof-object? first)) (eq? (top-form-type first) 'import))
                (let lp ((form first) (imports '()))
                  (if (and (not (eof-object? form)) (eq? (top-form-type form) 'import))
                    (lp (next-form) (append imports (clause-import-refs form)))
                    (make-unit-header 'program '() '() imports))))
              (else
                (let lp ((form first) (libraries '()))
                  (cond
                    ((and (not (eof-object? form)) (library-type? (top-form-type form))
                       (form-library-header form))
                      => (lambda (header) (lp (next-form) (cons header libraries))))
                    ((null? libraries) (make-unit-header 'other '() '() '()))
                    (else (make-unit-header 'libraries '() (reverse libraries) '())))))))))))

  ;; Whether FORM only defines or imports, in ENV: its expansion to the core form says so, and a
  ;; form of a `begin` is looked at by itself.
  (set! top-level-definition?
    (lambda (form env)
      (call-with-expansion-env env
        (lambda ()
          (let definition? ((form form))
            (call-with-values
              (lambda () (syntax-type form null-env top-wrap (source-annotation form) #f #f #f))
              (lambda (type value form e w s mod)
                (case type
                  ((define-form define-syntax-form define-syntax-parameter-form define-property-form
                     declare-role-form declare-type-form import-form)
                    #t)
                  ((begin-form)
                    (syntax-case e ()
                      ((_ e1 ...)
                        (and-map (lambda (x) (definition? (wrap x w mod))) #'(e1 ...)))
                      (_ #f)))
                  (else #f)))))))))

  ;; Whether FORM, a top-level form, is a call of the procedure NAME of the library KEY.
  (set! form-calls?
    (lambda (form env key name)
      (call-with-expansion-env env
        (lambda ()
          (let ((elements (form-elements form)))
            (and elements (pair? elements)
              (let ((h (car elements)))
                (and (or (symbol? h) (nonsymbol-id? h))
                  (free-id=? (if (symbol? h) (make-syntax h top-wrap #f) h)
                    (make-syntax name top-wrap (cons 'hygiene key)))))))))))

  (set! top-level-library-form?
    (lambda (form env)
      (call-with-expansion-env env (lambda () (library-type? (top-form-type form))))))

;; Expands FORMS, the top-level forms of FILENAME (or #f) with unit key KEY, in ENV. With PROGRAM?, a
;; file with imports (or SPS?) and no library is the program of a library `(%program FILENAME)`.
;; TIMED is called with a thunk that does the expander's work on a form, for statistics.
  (set! expand-unit
    (lambda (forms env key filename program? sps? timed)
      (call-with-expansion-env env
        (lambda ()
          (let* ((libraries? (or-map (lambda (f) (library-type? (top-form-type f))) forms))
                 (imports? (lambda (f) (eq? (top-form-type f) 'import)))
                 (imports (if (and program? filename (not libraries?)) (filter imports? forms) '()))
                 (program? (and program? filename (not libraries?) (or (pair? imports) sps?)))
                 (x (if program?
                      (list
                        (cons 'library
                          (cons (list '%program (string->symbol filename))
                            (cons '(export)
                              (cons (cons 'import (apply append (map import-specs imports)))
                                (filter (lambda (f) (not (imports? f))) forms))))))
                      forms))
                 (declared? #f)
                 (terms (expand-file-units x env key
                          (lambda (exp)
                            (if (not declared?)
                              (begin
                                (set! declared? #t)
                                (predeclare-unit! (current-unit) x)))
                            (timed (lambda () (macroexpand exp 'c '(compile load eval))))))))
            (make-expanded-unit
              (cond (program? 'program) (libraries? 'libraries) (else 'forms))
              (if libraries? (library-keys terms) '())
              terms))))))

  (global-extend 'define 'define '())
  (global-extend 'begin 'begin '())
  (global-extend 'eval-when 'eval-when '())
  (global-extend 'export 'export '())
  (global-extend 're-export 're-export '())
  (global-extend 'export! 'export! '())
  (global-extend 'export-syntax 'export-syntax '())
  (global-extend 're-export-syntax 're-export-syntax '())
  (global-extend 'import 'import '())
  (global-extend 'require '|#%require| '())
  (global-extend 'provide '|#%provide| '())
  (global-extend 'library 'library '())
  (global-extend 'library-unit '%library-unit '())
  (global-extend 'define-library 'define-library '())
  (global-extend 'include-library-declarations 'include-library-declarations '())

  (global-extend 'core 'with-continuation-mark
    (lambda (e r w s mod)
      (syntax-case e ()
        [(_ key value e1 e2 ...)
          (make-wcm
            s
            (expand #'key r w mod)
            (expand #'value r w mod)
            (expand-body #'(e1 e2 ...) (source-wrap e w s mod) r w mod))])))

  (global-extend 'core 'if
    (lambda (e r w s mod)
      (syntax-case e ()
        [(_ test then)
          (build-conditional
            s
            (expand #'test r w mod)
            (expand #'then r w mod)
            (build-void no-source))]
        [(_ test then else)
          (build-conditional
            s
            (expand #'test r w mod)
            (expand #'then r w mod)
            (expand #'else r w mod))]
        [_ (syntax-error-term/report s
             (lambda () (expand-children (rest-forms e) r w mod))
             'syntax/if 'if "bad if form" (source-wrap e w s mod) #f)])))

  (global-extend 'core 'quote
    (lambda (e r w s mod)
      (syntax-case e ()
        [(_ datum)
          (let ((obs (current-expansion-observer)))
            (if obs (observe-datum! obs #'datum 'quoted w))
            (build-data s (strip #'datum)))]
        [_ (psyntax-violation 'syntax/quote 'quote "bad quote form" (source-wrap e w s mod))])))

  ;; (|#%primitive| name): the primitive NAME of the `(#%capy)` instance, whatever a boot
  ;; file defines under that name. A primitive the compiler knows
  ;; (`*interesting-primitive-vars*`) is a primref, which compiles to the operation itself;
  ;; any other is a reference to its `(#%capy)` variable. This is what the Rust boot expander
  ;; does. The primref matters in a boot file such as `boot/prim.scm`, where
  ;; `(define (null? x) ((|#%primitive| null?) x))` assigns the variable of `null?`: through
  ;; the variable, the definition would call itself.
  (global-extend 'core '|#%primitive|
    (lambda (e r w s mod)
      (syntax-case e ()
        [(_ name)
          (identifier? #'name)
          (let ([sym (syntax->datum #'name)])
            (if (core-hash-ref *interesting-primitive-vars* sym #f)
              (build-primref s sym)
              (make-global-ref s '(|#%capy|) sym
                (unit-import-slot! (current-unit) '(|#%capy|) sym))))]
        [_ (psyntax-violation 'syntax/primitive '|#%primitive| "bad primitive reference" (source-wrap e w s mod))])))

  (global-extend 'core 'quote-syntax
    (lambda (e r w s mod)
      (syntax-case (source-wrap e w s mod) ()
        [(_ datum)
          (let ((obs (current-expansion-observer)))
            (if obs (observe-datum! obs #'datum 'template empty-wrap))
            (build-data s #'datum))]
        [_ (psyntax-violation 'syntax/quote-syntax 'quote-syntax "bad quote form" (source-wrap e w s mod))])))

  (global-extend 'core '|#%app|
    (lambda (e r w s mod)
      (syntax-case e ()
        [(_ rator rand ...)
          (expand-default-application s #'rator #'(rand ...) r w mod)]
        [(_)
          (psyntax-violation 'app/missing-operator '|#%app|
            "bad application form: missing operator"
            (source-wrap e w s mod))]
        [_ (psyntax-violation 'app/bad-form '|#%app|
             "bad application form"
             (source-wrap e w s mod))])))

  (global-extend 'core 'lambda
    (lambda (e r w s mod)
      (syntax-case e ()
        [(_ args e1 e2 ...)
          (receive (req opt rest kw) (lambda-formals #'args)
            (let lp ([body #'(e1 e2 ...)] [meta '()])
              (syntax-case body ()
                [(docstring e1 e2 ...)
                  (string? (syntax->datum #'docstring))
                  (lp #'(e1 e2 ...)
                    (append meta
                      `((documentation . ,(syntax->datum #'docstring)))))]
                [(#((k . v) ...) e1 e2 ...)
                  (lp #'(e1 e2 ...)
                    (append meta (syntax->datum #'((k . v) ...))))]
                [_ (expand-simple-lambda e r w s mod req rest meta body)])))])))

  (global-extend 'core 'with-ellipsis expand-with-ellipsis)

  ;; One clause of a multi-entry `case-lambda`: a lambda term whose body is
  ;; expanded in its own variable environment. Docstrings and leading meta
  ;; alists are handled like `lambda`.
  (define (expand-case-lambda-clause e r w s mod)
    (syntax-case e ()
      [(_ args e1 e2 ...)
        (receive (req opt rest kw) (lambda-formals #'args)
          (let lp ([body #'(e1 e2 ...)] [meta '()])
            (syntax-case body ()
              [(docstring e1 e2 ...)
                (string? (syntax->datum #'docstring))
                (lp #'(e1 e2 ...)
                  (append meta
                    `((documentation . ,(syntax->datum #'docstring)))))]
              [(#((k . v) ...) e1 e2 ...)
                (lp #'(e1 e2 ...)
                  (append meta (syntax->datum #'((k . v) ...))))]
              [_ (expand-simple-lambda e r w s mod req rest meta body)])))]))

  ;; `(|#%case-lambda| clause ...)`: the clause expressions are `&proc`
  ;; terms; the Rust lowering recognises the primcall and builds one
  ;; multi-entry code block from them. The user-facing `case-lambda` macro
  ;; emits this form only when every clause is fixed arity.
  (global-extend 'core '|#%case-lambda|
    (lambda (e r w s mod)
      (syntax-case e ()
        [(_ clause ...)
          (let lp ([cs #'(clause ...)] [acc '()])
            (syntax-case cs ()
              [() (make-primcall s '%case-lambda (reverse acc))]
              [(clause . rest)
                (lp #'rest
                  (cons (expand-case-lambda-clause #'clause r w s mod) acc))]))]
        [_ (psyntax-violation 'syntax/case-lambda 'case-lambda "bad case-lambda form"
             (source-wrap e w s mod))])))

  (global-extend 'core 'let
    (let ()
      (define (expand-let e r w s mod constructor ids vals exps)
        (begin
          (if (not (valid-bound-ids? ids))
            (report-violation! 'binding/duplicate-variable 'let "duplicate bound variable" e (duplicate-id ids)))
          (let* ((new-vars (map gen-var ids))
                 (labels (gen-labels ids)))
            ;; a named let binds its name to a procedure of the formals that follow it
            (let ((nw (make-binding-wrap ids labels w))
                  (nr (extend-var-env labels new-vars r))
                  (outer (let ((obs (current-expansion-observer))) (and obs (current-scope obs)))))
              (in-scope (obs 'let s)
                (if obs (observe-binders! obs ids new-vars s w))
                ;; the identifiers, not their symbols: a tool finds the binder of each variable of
                ;; the term by the source of its identifier, as for the formals of a `lambda`
                (constructor s
                  ids
                  new-vars
                  (map-in-scope outer (lambda (x) (expand x r w mod)) vals)
                  (expand-body exps (source-wrap e nw s mod)
                    nr
                    nw
                    mod)))))))
      (lambda (e r w s mod)
        (syntax-case e () 
          [(_ ((id val) ...) e1 e2 ...)
            (and-map id? #'(id ...))
            (expand-let 
              e r w s mod
              build-let
              #'(id ...)
              #'(val ...)
              #'(e1 e2 ...))]
          [(_ f ((id val) ...) e1 e2 ...)
            (and (id? #'f) (and-map id? #'(id ...)))
            (expand-let 
              e r w s mod 
              build-named-let 
              #'(f id ...)
              #'(val ...)
              #'(e1 e2 ...))]
          [_ (psyntax-violation 'syntax/let 'let "bad let" (source-wrap e w s mod))]))))
  (global-extend 'core 'letrec
    (lambda (e r w s mod)
      (syntax-case e () 
        [(_ ((id val) ...) e1 e2 ...)
          (and-map id? #'(id ...))
          (begin
            (if (not (valid-bound-ids? #'(id ...)))
              (report-violation! 'binding/duplicate-variable 'letrec "duplicate bound variable" e (duplicate-id #'(id ...))))
            (let* ([labels (gen-labels #'(id ...))]
                   [new-vars (map gen-var #'(id ...))]
                   [outer-w w]
                   [w (make-binding-wrap #'(id ...) labels w)]
                   [r (extend-var-env labels new-vars r)])
              (in-scope (obs 'let s)
                (if obs (observe-binders! obs #'(id ...) new-vars s outer-w))
                (build-letrec 
                  s 
                  #'(id ...)
                  new-vars 
                  (map (lambda (x) (expand x r w mod)) #'(val ...))
                  (expand-body #'(e1 e2 ...)
                               (source-wrap e w s mod)
                               r w mod)))))])))
      
   (global-extend 'core 'letrec*
    (lambda (e r w s mod)
      (syntax-case e () 
        [(_ ((id val) ...) e1 e2 ...)
          (and-map id? #'(id ...))
          (begin
            (if (not (valid-bound-ids? #'(id ...)))
              (report-violation! 'binding/duplicate-variable 'letrec* "duplicate bound variable" e (duplicate-id #'(id ...))))
            (let* ([labels (gen-labels #'(id ...))]
                   [new-vars (map gen-var #'(id ...))]
                   [outer-w w]
                   [w (make-binding-wrap #'(id ...) labels w)]
                   [r (extend-var-env labels new-vars r)])
              (in-scope (obs 'let s)
                (if obs (observe-binders! obs #'(id ...) new-vars s outer-w))
                (build-letrec*
                  s 
                  #'(id ...)
                  new-vars 
                  (map (lambda (x) (expand x r w mod)) #'(val ...))
                  (expand-body #'(e1 e2 ...)
                               (source-wrap e w s mod)
                               r w mod)))))])))
      
  ;; Whether TERM, the `global-set` of an identifier resolved in ID-MOD, assigns a variable
  ;; that the library or program being expanded imported (R6RS 7.1: imported variables are
  ;; immutable). The library that defines a variable may assign it, also in the expansion of its
  ;; macros in another unit, where ID-MOD is that library. Scripts and the REPL, which expand in
  ;; namespaces, and boot files may assign any variable.
  (define (imported-assignment? term id-mod)
    (let ((u (current-unit)))
      (and u
        (memq (unit-kind u) '(library program))
        (not (unit-namespace? u))
        (not (equal? (global-set-key term) '(|#%capy|)))
        (not (let ((key (unit-key u))) (and (pair? key) (eq? (car key) 'boot))))
        (let ((home (if (and (pair? id-mod) (memq (car id-mod) '(hygiene private public)))
                      (cdr id-mod)
                      (env-key (expansion-env)))))
          (not (equal? (global-set-key term) home))))))

  (global-extend 'core 'set!
    (lambda (e r w s mod)
      (syntax-case e () 
        [(_ id val)
          (id? #'id)
          (receive (type value id-mod) (resolve-identifier #'id w r mod #t)
            (case type 
              [(lexical)
                (let ((obs (current-expansion-observer)))
                  (if obs
                    (observe-lexical-ref! obs (source-annotation #'id) value #t (id-introduced? #'id w))))
                (build-lexical-assignment s (syntax->datum #'id) value (expand #'val r w mod))]
              [(global)
                (let ((term (build-global-assignment s value (expand #'val r w mod) id-mod))
                      (obs (current-expansion-observer)))
                  (if (imported-assignment? term id-mod)
                    (psyntax-violation 'scope/assign-imported 'set!
                      "cannot assign an imported variable" (source-wrap e w s mod) (wrap #'id w mod)))
                  (if obs
                    (observe-global-ref! obs (source-annotation #'id) (global-set-key term)
                      (global-set-name term) #t (id-introduced? #'id w) value id-mod))
                  term)]
              [(macro)
                (if (variable-transformer? (car value))
                  (expand-macro-with-frame
                    value e r w s #f mod
                    (lambda (expanded)
                      (expand expanded r empty-wrap mod)))
                  (psyntax-violation
                    'syntax/set!
                    'set!
                    "not a variable transformer"
                    (wrap e w mod)
                    (wrap #'id w id-mod)))]
              [(displaced-lexical)
                (psyntax-violation 'scope/out-of-context 'set! "identifier out of context" (wrap #'id w mod))]
              [else (psyntax-violation 'syntax/set! 'set! "bad set!" (source-wrap e w s mod))]))]
        [(_ (head tail ...) val)
          (build-call
            s
            (expand #'(setter head) r w mod)
            (map (lambda (e) (expand e r w mod)) #'(tail ... val)))])))

  (global-extend 'local-syntax 'letrec-syntax #t)
  (global-extend 'local-syntax 'let-syntax #f)
  (global-extend 'core 'syntax-case expand-syntax-case)
  (global-extend 'core 'syntax expand-syntax)
  (global-extend 'define-syntax 'define-syntax '())
  (global-extend 'define-syntax-parameter 'define-syntax-parameter '())
  (global-extend 'define-property 'define-property '())
  (global-extend 'declare-role 'declare-role '())
  (global-extend 'declare-type 'declare-type '())
  (global-extend 'core 'annotate-type expand-annotate-type)
  (global-extend 'library-body '%library-body expand-library-body)
  (global-extend 'core 'syntax-parameterize expand-syntax-parameterize)

  (set! identifier-binding 
    (lambda (id)
      (unless (id? id)
        (psyntax-violation 'macro-api/identifier-binding 'identifier-binding "not an identifier" id))
      (let* ([name (syntax-expression id)]
             [wrap (syntax-wrap id)]
             [mod (syntax-module id)]
             [result (id-var-name name wrap mod)])
        (cond 
          [(eq? result name) #f] ;; global
          [(global-property-label? result) #f]
          [(or (pair? result) (vector? result)) 'lexical]
          [else #f])))))

(define with-syntax
  (let ((make-syntax make-syntax))
    (make-syntax-transformer
      'with-syntax
      'macro
      (cons (lambda (x)
             (let ((tmp x))
               (let ((tmp-1 ($sc-dispatch tmp '(_ () any . each-any))))
                 (if tmp-1
                   (apply (lambda (e1 e2) (cons (make-syntax 'let '((top)) '(hygiene capy)) (cons '() (cons e1 e2))))
                     tmp-1)
                   (let ((tmp-1 ($sc-dispatch tmp '(_ ((any any)) any . each-any))))
                     (if tmp-1
                       (apply (lambda (out in e1 e2)
                               (list (make-syntax 'syntax-case '((top)) '(hygiene capy))
                                 in
                                 '()
                                 (list out
                                   (cons (make-syntax 'let '((top)) '(hygiene capy)) (cons '() (cons e1 e2))))))
                         tmp-1)
                       (let ((tmp-1 ($sc-dispatch tmp '(_ #(each (any any)) any . each-any))))
                         (if tmp-1
                           (apply (lambda (out in e1 e2)
                                   (list (make-syntax 'syntax-case '((top)) '(hygiene capy))
                                     (cons (make-syntax 'list '((top)) '(hygiene capy)) in)
                                     '()
                                     (list out
                                       (cons (make-syntax 'let '((top)) '(hygiene capy))
                                         (cons '() (cons e1 e2))))))
                             tmp-1)
                           (psyntax-violation 'syntax/no-match #f "source expression failed to match any pattern" tmp)))))))))
        (make-syntax #f '((top)) '(hygiene capy))))))



(define syntax-error
  (let ((make-syntax make-syntax))
    (define (string-join args)
      (define result (open-output-string))
      (define len (length args))
      (let loop ((i 0) (args args))
        (if (null? args)
          (get-output-string result)
          (begin
            (when (> i 0)
              (write-string " " result))
            (write-string (car args) result)
            (loop (+ i 1) (cdr args))))))

    (make-syntax-transformer
      'syntax-error
      'macro
      (cons (lambda (x)
             (let ((tmp-1 x))
               (let ((tmp ($sc-dispatch tmp-1 '(_ (any . any) any . each-any))))
                 (if (if tmp (apply (lambda (keyword operands message arg) (string? (syntax->datum message))) tmp) #f)
                   (apply (lambda (keyword operands message arg)
                           (psyntax-violation
                             'macro/syntax-error
                             (syntax->datum keyword)
                             (string-join
                               (cons (syntax->datum message) (map (lambda (x) (format "~a" (syntax->datum x))) arg)))
                             (if (syntax->datum keyword) (cons keyword operands) #f)))
                     tmp)
                   (let ((tmp ($sc-dispatch tmp-1 '(_ any . each-any))))
                     (if (if tmp (apply (lambda (message arg) (string? (syntax->datum message))) tmp) #f)
                       (apply (lambda (message arg)
                               (cons (make-syntax
                                      'syntax-error
                                      (list '(top)
                                        (vector
                                          'ribcage
                                          '#(syntax-error)
                                          '#((top))
                                          (vector
                                            (cons '(hygiene capy)
                                              (make-syntax 'syntax-error '((top)) '(hygiene capy))))))
                                      '(hygiene capy))
                                 (cons '(#f) (cons message arg))))
                         tmp)
                       (psyntax-violation 'syntax/no-match #f "source expression failed to match any pattern" tmp-1)))))))
        (make-syntax #f '((top)) '(hygiene capy))))))

(define let*
  (let ((make-syntax make-syntax))
    (make-syntax-transformer
      'let*
      'macro
      (cons (lambda (x)
             (let ((tmp-1 x))
               (let ((tmp ($sc-dispatch tmp-1 '(any #(each (any any)) any . each-any))))
                 (if (if tmp (apply (lambda (let* x v e1 e2) (and-map identifier? x)) tmp) #f)
                   (apply (lambda (let* x v e1 e2)
                           (let f ((bindings (map list x v)))
                             (if (null? bindings)
                               (cons (make-syntax 'let '((top)) '(hygiene capy)) (cons '() (cons e1 e2)))
                               (let ((tmp-1 (list (f (cdr bindings)) (car bindings))))
                                 (let ((tmp ($sc-dispatch tmp-1 '(any any))))
                                   (if tmp
                                     (apply (lambda (body binding)
                                             (list (make-syntax 'let '((top)) '(hygiene capy)) (list binding) body))
                                       tmp)
                                     (psyntax-violation 'syntax/no-match #f "source expression failed to match any pattern" tmp-1)))))))
                     tmp)
                   (psyntax-violation 'syntax/no-match #f "source expression failed to match any pattern" tmp-1)))))
        (make-syntax #f '((top)) '(hygiene capy))))))

($set-reader-datum->syntax! datum->syntax)
($set-identifier-predicate! identifier?)
($set-resolve-r6rs-interface-hook! resolve-r6rs-interface)
