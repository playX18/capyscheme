;; The expansion record of (core analysis), compared as data. An event is shown as
;; `text@line:column` of its span. Events whose span is in another file are left out.
(import (scheme base)
  (srfi 64)
  (only (scheme cxr) caddr cadddr)
  (only (rnrs sorting) list-sort)
  (only (rnrs lists) filter find)
  (core analysis)
  (only (core diagnostics) diagnostic-code)
  (only (core types lattice) type?)
  (only (core types syntax) type->string))

(test-begin "analysis")

(define (span-label bytes span)
  (and span (vector-ref span 5)
    (equal? (vector-ref span 0) "fixture.scm")
    (string-append (utf8->string bytes (vector-ref span 5) (vector-ref span 6)) "@"
      (number->string (vector-ref span 1)) ":" (number->string (vector-ref span 2)))))

(define (scope-kind-of record id)
  (scope-kind (vector-ref (expansion-record-scopes record) id)))

;; (key . event) sorted by key, the start of the span.
(define (sorted entries)
  (map cdr (list-sort (lambda (a b) (< (car a) (car b))) entries)))

(define (compact items)
  (let loop ([items items] [out '()])
    (cond [(null? items) (reverse out)]
          [(car items) (loop (cdr items) (cons (car items) out))]
          [else (loop (cdr items) out)])))

(define (flags . names) (compact names))
(define (filter-map f items) (compact (map f items)))

;; The bindings of TEXT as (bind label kind scope-kind [introduced]), the references as
;; (ref label kind target [write] [introduced]), the regions as (region label kind).
(define (events text)
  (define bytes (string->utf8 text))
  (define record (analysis-record (expand-for-analysis "fixture.scm" text)))
  (define labels
    (map (lambda (b) (cons (binding-id b) (span-label bytes (binding-binder b))))
      (vector->list (expansion-record-bindings record))))
  (define (start span) (vector-ref span 5))
  (define bindings
    (filter-map
      (lambda (b)
        (let ([label (span-label bytes (binding-binder b))])
          (and label
            (cons (start (binding-binder b))
              (append (list 'bind label (binding-kind b) (scope-kind-of record (binding-scope b)))
                (flags (and (binding-introduced? b) 'introduced)))))))
      (vector->list (expansion-record-bindings record))))
  (define references
    (filter-map
      (lambda (r)
        (let ([label (span-label bytes (reference-span r))])
          (and label
            (cons (start (reference-span r))
              (append (list 'ref label (reference-kind r)
                        (case (reference-kind r)
                          [(lexical global) (cdr (assoc (reference-target r) labels))]
                          [else (reference-target r)]))
                (flags (and (reference-write? r) 'write)
                  (and (reference-introduced? r) 'introduced)))))))
      (vector->list (expansion-record-references record))))
  (define regions
    (filter-map
      (lambda (r)
        (let ([label (span-label bytes (region-span r))])
          (and label (cons (start (region-span r)) (list 'region label (region-kind r))))))
      (vector->list (expansion-record-regions record))))
  (sorted (append bindings references regions)))

(define (check name text expected)
  (test-equal name expected (events text)))

(check "lexical and global bindings, references"
  "(define (f a) (g a))\n(define (g b) b)"
  '((ref "define@1:1" import ((capy) . define))
    (bind "f@1:9" global program)
    (bind "a@1:11" lexical lambda)
    (ref "g@1:15" global "g@2:9")
    (ref "a@1:17" lexical "a@1:11")
    (ref "define@2:1" import ((capy) . define))
    (bind "g@2:9" global program)
    (bind "b@2:11" lexical lambda)
    (ref "b@2:14" lexical "b@2:11")))

(check "a shadowed `if` is a variable"
  "(define (f if) (if 1 2))"
  '((ref "define@1:1" import ((capy) . define))
    (bind "f@1:9" global program)
    (bind "if@1:11" lexical lambda)
    (ref "if@1:16" lexical "if@1:11")))

(check "a shadowed `define` is a variable"
  "(define (g) (let ((define 1)) define))"
  '((ref "define@1:1" import ((capy) . define))
    (bind "g@1:9" global program)
    (ref "let@1:13" import ((capy) . let))
    (bind "define@1:19" lexical let)
    (ref "define@1:30" lexical "define@1:19")))

(check "set! is a write"
  "(define x 1)\n(define (f y) (set! x y) (set! y 2))"
  '((ref "define@1:1" import ((capy) . define))
    (bind "x@1:8" global program)
    (ref "define@2:1" import ((capy) . define))
    (bind "f@2:9" global program)
    (bind "y@2:11" lexical lambda)
    (ref "set!@2:15" import ((capy) . set!))
    (ref "x@2:20" global "x@1:8" write)
    (ref "y@2:22" lexical "y@2:11")
    (ref "set!@2:26" import ((capy) . set!))
    (ref "y@2:31" lexical "y@2:11" write)))

(check "an imported name and an unbound one"
  "(define (k) (car undefined-thing))"
  '((ref "define@1:1" import ((capy) . define))
    (bind "k@1:9" global program)
    (ref "car@1:13" import ((|#%capy|) . car))
    (ref "undefined-thing@1:17" unbound undefined-thing)))

(check "a body, a named let and internal definitions"
  "(define (m n) (define a 1) (let lp ((i 0)) (if (< i n) (lp (+ i a)) i)))"
  '((ref "define@1:1" import ((capy) . define))
    (bind "m@1:9" global program)
    (bind "n@1:11" lexical lambda)
    (ref "define@1:15" import ((capy) . define))
    (bind "a@1:22" lexical body)
    (ref "let@1:28" import ((capy) . let))
    (bind "lp@1:32" lexical let)
    (bind "i@1:37" lexical let)
    (ref "if@1:44" import ((capy) . if))
    (ref "<@1:48" import ((|#%capy|) . <))
    (ref "i@1:50" lexical "i@1:37")
    (ref "n@1:52" lexical "n@1:11")
    (ref "lp@1:56" lexical "lp@1:32")
    (ref "+@1:60" import ((|#%capy|) . +))
    (ref "i@1:62" lexical "i@1:37")
    (ref "a@1:64" lexical "a@1:22")
    (ref "i@1:68" lexical "i@1:37")))

(check "letrec and letrec* binders see each other"
  "(define (r) (letrec ((ev? (lambda (n) (od? n))) (od? (lambda (n) (ev? n)))) ev?))"
  '((ref "define@1:1" import ((capy) . define))
    (bind "r@1:9" global program)
    (ref "letrec@1:13" import ((capy) . letrec))
    (bind "ev?@1:22" lexical let)
    (ref "lambda@1:27" import ((capy) . lambda))
    (bind "n@1:35" lexical lambda)
    (ref "od?@1:39" lexical "od?@1:49")
    (ref "n@1:43" lexical "n@1:35")
    (bind "od?@1:49" lexical let)
    (ref "lambda@1:54" import ((capy) . lambda))
    (bind "n@1:62" lexical lambda)
    (ref "ev?@1:66" lexical "ev?@1:22")
    (ref "n@1:70" lexical "n@1:62")
    (ref "ev?@1:76" lexical "ev?@1:22")))

(check "a macro that introduces a binder"
  (string-append
    "(define-syntax my-let1\n"
    "  (syntax-rules () ((_ v e body) (let ((tmp e) (v 1)) (list tmp body)))))\n"
    "(define (h) (my-let1 a 2 a))")
  '((ref "define-syntax@1:1" import ((capy) . define-syntax))
    (bind "my-let1@1:15" macro program)
    (ref "(syntax-rules () ((_ v e body) (let ((tmp e) (v 1)) (list tmp body))))@2:2"
      import ((capy) . syntax) introduced)
    (ref "syntax-rules@2:3" import ((boot base) . syntax-rules))
    (bind "v@2:23" pattern-variable body)
    (bind "e@2:25" pattern-variable body)
    (bind "body@2:27" pattern-variable body)
    (region "(let ((tmp e) (v 1)) (list tmp body))@2:33" template)
    (ref "let@2:34" import ((capy) . let) introduced)
    (bind "tmp@2:40" lexical let introduced)
    (ref "e@2:44" lexical "e@2:25")
    (ref "v@2:48" lexical "v@2:23")
    (ref "list@2:55" import ((|#%capy|) . list) introduced)
    (ref "tmp@2:60" lexical "tmp@2:40" introduced)
    (ref "body@2:64" lexical "body@2:27")
    (ref "define@3:1" import ((capy) . define))
    (bind "h@3:9" global program)
    (ref "my-let1@3:13" global "my-let1@1:15")
    (bind "a@3:21" lexical let)
    (ref "a@3:25" lexical "a@3:21")))

(check "else in cond is the else binding"
  "(define (f x) (cond ((= x 1) 1) (else 2)))"
  '((ref "define@1:1" import ((capy) . define))
    (bind "f@1:9" global program)
    (bind "x@1:11" lexical lambda)
    (ref "cond@1:15" import ((boot base) . cond))
    (ref "=@1:22" import ((|#%capy|) . =))
    (ref "x@1:24" lexical "x@1:11")
    (ref "else@1:33" import ((boot base) . else))))

(check "a pattern variable in a template is a reference to its binder"
  "(define-syntax swap!\n  (syntax-rules ()\n    ((_ a b) (let ((tmp a)) (set! a b) (set! b tmp)))))"
  '((ref "define-syntax@1:1" import ((capy) . define-syntax))
    (bind "swap!@1:15" macro program)
    (ref "(syntax-rules ()\n    ((_ a b) (let ((tmp a)) (set! a b) (set! b tmp))))@2:2"
      import ((capy) . syntax) introduced)
    (ref "syntax-rules@2:3" import ((boot base) . syntax-rules))
    (bind "a@3:8" pattern-variable body)
    (bind "b@3:10" pattern-variable body)
    (region "(let ((tmp a)) (set! a b) (set! b tmp))@3:13" template)
    (ref "a@3:24" lexical "a@3:8")
    (ref "a@3:34" lexical "a@3:8")
    (ref "b@3:36" lexical "b@3:10")
    (ref "b@3:45" lexical "b@3:10")))

(check "define-syntax, let-syntax and letrec-syntax bind macros"
  (string-append
    "(define (g) (define-syntax k (syntax-rules () ((_) 1)))"
    " (let-syntax ((m (syntax-rules () ((_) 2))))"
    " (letrec-syntax ((n (syntax-rules () ((_) (m))))) (+ (k) (n)))))")
  '((ref "define@1:1" import ((capy) . define))
    (bind "g@1:9" global program)
    (ref "define-syntax@1:13" import ((capy) . define-syntax))
    (bind "k@1:27" macro body)
    (ref "(syntax-rules () ((_) 1))@1:29" import ((capy) . syntax) introduced)
    (ref "syntax-rules@1:30" import ((boot base) . syntax-rules))
    (region "1@1:51" template)
    (ref "let-syntax@1:57" import ((capy) . let-syntax))
    (bind "m@1:70" macro body)
    (ref "(syntax-rules () ((_) 2))@1:72" import ((capy) . syntax) introduced)
    (ref "syntax-rules@1:73" import ((boot base) . syntax-rules))
    (region "2@1:94" template)
    (ref "letrec-syntax@1:101" import ((capy) . letrec-syntax))
    (bind "n@1:117" macro body)
    (ref "(syntax-rules () ((_) (m)))@1:119" import ((capy) . syntax) introduced)
    (ref "syntax-rules@1:120" import ((boot base) . syntax-rules))
    (region "(m)@1:141" template)
    (ref "m@1:142" lexical "m@1:70" introduced)
    (ref "+@1:150" import ((|#%capy|) . +))
    (ref "k@1:153" lexical "k@1:27")
    (ref "n@1:157" lexical "n@1:117")))

(check "a literal of a macro and the identifier that matches it"
  "(define-syntax lit (syntax-rules (to) ((_ a to b) (list a b))))\n(define x (lit 1 to 2))"
  '((ref "define-syntax@1:1" import ((capy) . define-syntax))
    (bind "lit@1:15" macro program)
    (ref "(syntax-rules (to) ((_ a to b) (list a b)))@1:19" import ((capy) . syntax) introduced)
    (ref "syntax-rules@1:20" import ((boot base) . syntax-rules))
    (ref "to@1:34" unbound to)
    (bind "a@1:42" pattern-variable body)
    (ref "to@1:44" unbound to)
    (bind "b@1:47" pattern-variable body)
    (region "(list a b)@1:50" template)
    (ref "list@1:51" import ((|#%capy|) . list) introduced)
    (ref "a@1:56" lexical "a@1:42")
    (ref "b@1:58" lexical "b@1:47")
    (ref "define@2:1" import ((capy) . define))
    (bind "x@2:8" global program)
    (ref "lit@2:11" global "lit@1:15")
    (ref "to@2:17" unbound to)))

(check "quoted data is a region and its symbols are not references"
  "(define (e) '(a b) (quote c))"
  '((ref "define@1:1" import ((capy) . define))
    (bind "e@1:9" global program)
    (region "(a b)@1:13" quoted)
    (ref "quote@1:20" import ((capy) . quote))
    (region "c@1:26" quoted)))

(check "a library binds its definitions in a scope of its own"
  "(library (analysis-fixture) (export p) (import (capy)) (define (p x) x))"
  '((ref "library@1:1" import ((capy) . library))
    (ref "export@1:29" import ((capy) . export))
    (ref "import@1:40" import ((capy) . import))
    (ref "define@1:56" import ((capy) . define))
    (bind "p@1:64" global library)
    (bind "x@1:66" lexical lambda)
    (ref "x@1:69" lexical "x@1:66")))

(let* ([text "(define (m n) (define a 1) (let lp ((i 0)) (if (< i n) (lp (+ i a)) i)))"]
       [record (analysis-record (expand-for-analysis "fixture.scm" text))]
       [scopes (vector->list (expansion-record-scopes record))])
  (test-equal "scopes nest as the forms do"
    '((0 #f program) (1 0 lambda) (2 1 body) (3 2 let) (4 3 body))
    (map (lambda (s) (list (scope-id s) (scope-parent s) (scope-kind s))) scopes)))

(define while-text
  (string-append
    "(define-syntax while\n"
    "  (syntax-rules () ((_ c body ...) (repeat c body ...))))\n"
    "(define-syntax repeat\n"
    "  (syntax-rules () ((_ c body ...) (let lp () (when c body ... (lp))))))\n"
    "(define (f n) (while (> n 0) (set! n (- n 1))))\n"
    "(define (g) (when #t 1))\n"))

(define (steps-of record)
  (map (lambda (s) (list (step-id s) (step-parent s) (cdr (step-target s))))
    (vector->list (expansion-record-steps record))))

(define (offset-of text part)
  (let loop ([i 0])
    (if (string=? (substring text i (+ i (string-length part))) part) i (loop (+ i 1)))))

(let ([record (analysis-record (expand-for-trace "fixture.scm" while-text (offset-of while-text "(define (f n)")))])
  (test-equal "the trace of one form has the steps of that form in order"
    '((0 #f while) (1 0 repeat) (2 1 when))
    (steps-of record))
  (test-equal "with the form each step was given"
    '((while (> n 0) (set! n (- n 1)))
      (repeat (> n 0) (set! n (- n 1)))
      (when (> n 0) (set! n (- n 1)) (lp)))
    (map step-input (vector->list (expansion-record-steps record))))
  (test-equal "and the form it made"
    '(repeat let if)
    (map (lambda (s) (car (step-output s))) (vector->list (expansion-record-steps record)))))

(test-equal "another form of the text has its own trace"
  '((0 #f when))
  (steps-of (analysis-record
              (expand-for-trace "fixture.scm" while-text (offset-of while-text "(define (g)")))))

(let* ([text (string-append
               (substring while-text 0 (offset-of while-text "(define (f n)"))
               "(define (h lp) (while (> lp 0) (set! lp (- lp 1))))\n")]
       [steps (vector->list
                (expansion-record-steps
                  (analysis-record (expand-for-trace "fixture.scm" text (offset-of text "(define (h lp)")))))]
       [shape (lambda (i) (list (step-identifier-name i) (step-identifier-introduced? i)
                            (step-identifier-steps i)))]
       [of (lambda (step name)
             (map shape (filter (lambda (i) (eq? (step-identifier-name i) name))
                          (step-identifiers (list-ref steps step)))))])
  (test-equal "the identifiers of a step's output are in print order"
    '(repeat > lp set! lp - lp)
    (map step-identifier-name (step-identifiers (car steps))))
  (test-equal "what the use wrote is not introduced, what the macro wrote is"
    '((repeat #t (0)) (> #f ()) (set! #f ()) (- #f ()))
    (map shape (filter (lambda (i) (not (eq? (step-identifier-name i) 'lp)))
                 (step-identifiers (car steps)))))
  (test-equal "a user variable named lp has no marks"
    '((lp #f ()) (lp #f ()) (lp #f ()))
    (of 0 'lp))
  (test-equal "the lp the named let introduces carries the step that wrote it, the user's does not"
    '((lp #t (1)) (lp #f ()) (lp #f ()) (lp #f ()) (lp #t (1)))
    (of 1 'lp))
  (test-equal "an identifier keeps the steps it came through when a later step passes it on"
    '((lp #f ()) (lp #f ()) (lp #f ()) (lp #f (1)))
    (of 2 'lp)))

(test-assert "a step without a trace has no forms"
  (let ([steps (expansion-record-steps (analysis-record (expand-for-analysis "fixture.scm" while-text)))])
    (and (> (vector-length steps) 4) (not (step-input (vector-ref steps 0))))))

(let ([a (expand-for-analysis "fixture.scm" "(define (f x) (lambda (x x) x))")])
  (test-equal "diagnostics are returned with the record"
    1 (length (analysis-diagnostics a)))
  (test-assert "the terms are returned" (pair? (analysis-terms a))))

(define (unit-of text)
  (let ([a (expand-for-analysis "fixture.scm" text)])
    (list (analysis-kind a) (analysis-libraries a) (and (analysis-failure a) #t))))

(test-equal "forms with an import are a program"
  '(program () #f)
  (unit-of "(import (scheme base))\n(define x 1)"))
(test-equal "forms without an import are forms of a namespace"
  '(forms () #f)
  (unit-of "(define x 1)"))
(test-equal "a file of two libraries"
  '(libraries ((unit-a) (unit-b)) #f)
  (unit-of (string-append "(library (unit-a) (export a) (import (capy)) (define a 1))\n"
             "(library (unit-b) (export b) (import (capy) (unit-a)) (define b a))")))
(test-equal "a define-library file"
  '(libraries ((unit-c)) #f)
  (unit-of "(define-library (unit-c) (export c) (import (capy)) (begin (define c 1)))"))
(test-equal "text that cannot be read is a failure with the forms before it"
  '(forms () #t)
  (unit-of "(define x 1)\n(define y"))

;; What the definitions of a library say: (name kind signatures patterns docstring line introduced?).
(define (definitions-of text)
  (map (lambda (d)
         (list (definition-name d) (definition-kind d) (definition-signatures d)
           (definition-patterns d) (definition-docstring d) (definition-line d)
           (definition-introduced? d)))
    (vector->list
      (expansion-record-definitions (analysis-record (expand-for-analysis "fixture.scm" text))))))

(define library-text
  (string-append
    "(library (unit-d) (export f g h m v) (import (capy))\n"
    "  (define (f x . rest) \"Doc.\" x)\n"
    "  (define g (case-lambda [(a) a] [(a b) b]))\n"
    "  (define h (lambda args args))\n"
    "  (define-syntax m (syntax-rules (k) [(_ a) a] [(_ a b ...) b]))\n"
    "  (define v 1))"))

(test-equal "the definitions of a library"
  '((f procedure ((x . rest)) () "Doc." 2 #f)
    (g procedure ((a) (a b)) () #f 3 #f)
    (h procedure (args) () #f 4 #f)
    (m macro () ((a) (a b ...)) #f 5 #f)
    (v variable () () #f 6 #f))
  (definitions-of library-text))

(test-equal "a definition keeps its meaning when the keyword is renamed"
  '((f procedure ((x)) () #f 2 #f))
  (definitions-of
    (string-append "(library (unit-e) (export f) (import (rename (capy) (define def) (lambda fn)))\n"
      "  (def f (fn (x) x)))")))

(test-equal "a definition made by a macro tells no more than its name and line"
  '((make-cube variable () () #f 2 #f))
  (filter (lambda (d) (eq? (car d) 'make-cube))
    (definitions-of
      (string-append "(library (unit-f) (export make-cube) (import (rnrs))\n"
        "  (define-record-type (cube make-cube cube?) (fields (immutable x cube-x))))"))))

(test-equal "a definition with keyword arguments is told as written"
  '((k procedure ((x #:y [y 1])) () "Doc." 2 #f))
  (filter (lambda (d) (eq? (car d) 'k))
    (definitions-of
      (string-append "(library (unit-g) (export k) (import (core))\n"
        "  (define (k x #:y [y 1]) \"Doc.\" x))"))))

;; Imports, exports, libraries, includes and inactive clauses are told by the events alone.
(define imports-text
  (string-append
    "(library (unit-a) (export x y (rename y z)) (import (capy)) (define x 1) (define y 2))\n"
    "(library (unit-b) (export out) (import (capy) (only (unit-a) x) (rename (unit-a) (y yy))\n"
    "    (prefix (unit-a) p:) (except (unit-a) x) (only (rnrs) car))\n"
    "  (cond-expand [no-such-feature (define lost 1)] [else (define out (list x yy p:x p:y))]))\n"))

(define (text-of text span)
  (and (vector? span) (equal? (vector-ref span 0) "fixture.scm") (utf8->string (string->utf8 text) (vector-ref span 5) (vector-ref span 6))))

(define (imports-record) (analysis-record (expand-for-analysis "fixture.scm" imports-text)))

(define (site-of record text)
  (find (lambda (s) (equal? (text-of imports-text (import-site-span s)) text))
    (vector->list (expansion-record-imports record))))

(test-equal "the libraries of a file, with the span of their names"
  '(((unit-a) r6rs "(unit-a)") ((unit-b) r6rs "(unit-b)"))
  (map (lambda (l) (list (library-site-key l) (library-site-kind l) (text-of imports-text (library-site-span l))))
    (vector->list (expansion-record-libraries (imports-record)))))

(test-equal "a library name in an import set has its span and the key of the library"
  '("(unit-a)" (unit-a))
  (let ([site (site-of (imports-record) "(only (unit-a) x)")])
    (list (text-of imports-text (import-site-library-span site)) (import-site-library-key site))))

(test-equal "the linker's choice of file is told for a library that has one"
  #t
  (let ([site (site-of (imports-record) "(only (rnrs) car)")])
    (and (string? (import-site-path site)) #t)))

(test-equal "the names a set lists, as written, with the binding each is for"
  '((listed "x" "x" ((unit-a) . x))
    (renamed "y" "yy" ((unit-a) . y))
    (prefixed #f "p:" #f)
    (hidden "x" #f ((unit-a) . x)))
  (map (lambda (spec)
         (let ([e (car (import-site-entries (site-of (imports-record) spec)))])
           (list (import-entry-how e) (text-of imports-text (import-entry-external-span e))
             (text-of imports-text (import-entry-internal-span e)) (import-entry-origin e))))
    '("(only (unit-a) x)" "(rename (unit-a) (y yy))" "(prefix (unit-a) p:)" "(except (unit-a) x)")))

(test-equal "every site of the binding x of (unit-a) is found from the events"
  '(("(only (unit-a) x)" "x") ("(except (unit-a) x)" "x") use "x" use "p:x")
  (let* ([record (imports-record)]
         [target '((unit-a) . x)]
         [entries (apply append
                    (map (lambda (s)
                           (map (lambda (e) (list (text-of imports-text (import-site-span s))
                                              (text-of imports-text (import-entry-external-span e)) e))
                                (filter (lambda (e) (equal? (import-entry-origin e) target))
                                  (import-site-entries s))))
                      (vector->list (expansion-record-imports record))))]
         [uses (filter (lambda (r) (equal? (reference-target r) target))
                 (vector->list (expansion-record-references record)))])
    (append (map (lambda (e) (list (car e) (cadr e))) entries)
      (apply append
        (map (lambda (r) (list 'use (text-of imports-text (reference-span r)))) uses)))))

(test-equal "a reference says which import sets provide the name"
  '(("x" ("(only (unit-a) x)" "(rename (unit-a) (y yy))"))
    ("yy" ("(rename (unit-a) (y yy))"))
    ("p:x" ("(prefix (unit-a) p:)")))
  (let ([record (imports-record)])
    (filter-map
      (lambda (name)
        (let ([r (find (lambda (r) (and (reference-via r)
                                 (equal? (text-of imports-text (reference-span r)) name)))
                   (vector->list (expansion-record-references record)))])
          (and r (list name
                   (map (lambda (id)
                          (text-of imports-text
                            (import-site-span (vector-ref (expansion-record-imports record) id))))
                     (reference-via r))))))
      '("x" "yy" "p:x"))))

(test-equal "an import set nothing is used from has no reference through it"
  '("(only (rnrs) car)")
  (let* ([record (imports-record)]
         [used (apply append (map (lambda (r) (or (reference-via r) '()))
                               (vector->list (expansion-record-references record))))])
    (map (lambda (s) (text-of imports-text (import-site-span s)))
      (filter (lambda (s) (and (not (memv (import-site-id s) used))
                            (equal? (import-site-unit s) '(unit-b))
                            (import-site-path s)))
        (vector->list (expansion-record-imports record))))))

(test-equal "export specs, the binding each exports and the name it exports it as"
  '((x x ((unit-a) . x) own) (y y ((unit-a) . y) own) (y z ((unit-a) . y) own)
    (out out ((unit-b) . out) own))
  (map (lambda (e) (list (export-site-internal e) (export-site-external e) (export-site-target e)
                     (export-site-kind e)))
    (vector->list (expansion-record-exports (imports-record)))))

(test-equal "a clause cond-expand did not take is inactive, with the reason"
  '(("[no-such-feature (define lost 1)]" condition))
  (map (lambda (i) (list (text-of imports-text (inactive-region-span i)) (inactive-region-reason i)))
    (vector->list (expansion-record-inactive (imports-record)))))

(test-equal "a define-library is told as such"
  '(r7rs)
  (map library-site-kind
    (vector->list
      (expansion-record-libraries
        (analysis-record
          (expand-for-analysis "fixture.scm"
            "(define-library (unit-c) (export c) (import (capy)) (begin (define c 1)))"))))))

(test-equal "a keyword is told as one"
  '(("define" #t) ("x" #f))
  (let* ([text "(import (capy))\n(define x 1)\nx"]
         [record (analysis-record (expand-for-analysis "fixture.scm" text))])
    (filter-map
      (lambda (r)
        (let ([label (text-of text (reference-span r))])
          (and (member label '("define" "x")) (list label (reference-keyword? r)))))
      (vector->list (expansion-record-references record)))))


;; Environment at a point. The offset of the first PART in TEXT, and the unbound reference
;; written as NAME, with the names visible from it.
(define (offset-in text part)
  (let loop ([i 0])
    (cond
      [(> (+ i (string-length part)) (string-length text)) (error 'offset-in "no such text" part)]
      [(string=? (substring text i (+ i (string-length part))) part) i]
      [else (loop (+ i 1))])))

(define (unbound-named record text name)
  (find (lambda (r) (and (eq? (reference-kind r) 'unbound) (equal? (text-of text (reference-span r)) name)))
    (vector->list (expansion-record-references record))))

(define (visible-names record text name)
  (let ([r (unbound-named record text name)])
    (map (lambda (b) (symbol->string (binding-name b)))
      (visible-bindings record "fixture.scm" (vector-ref (reference-span r) 5) (reference-scope r)))))

(define hygiene-text
  (string-append
    "(import (capy))\n"
    "(define-syntax while\n"
    "  (syntax-rules () ((_ c body ...) (let lp () (when c body ... (lp))))))\n"
    "(define (f n) (while (> n 0) macro-here))\n"
    "(define (g) (let lp ((i 0)) (while (< i 3) user-here)))\n"))

(let ([record (analysis-record (expand-for-analysis "fixture.scm" hygiene-text))])
  (test-equal "a binder a macro wrote is not visible to the code of its body argument"
    '("f" "g" "n" "while")
    (list-sort string<?
      (filter (lambda (n) (member n '("lp" "n" "f" "g" "while" "i")))
        (visible-names record hygiene-text "macro-here"))))
  (test-assert "a binder the user wrote in the same position is"
    (and (member "lp" (visible-names record hygiene-text "user-here")) #t))
  (test-assert "and so is the variable of its loop"
    (and (member "i" (visible-names record hygiene-text "user-here")) #t))
  (test-assert "an unbound reference says the scope it is in"
    (integer? (reference-scope (unbound-named record hygiene-text "macro-here"))))
  (test-assert "a bound reference does not"
    (not (reference-scope
           (find (lambda (r) (eq? (reference-kind r) 'lexical))
             (vector->list (expansion-record-references record)))))))

(define scope-text
  (string-append
    "(import (capy))\n"
    "(define top 1)\n"
    "(define (h a)\n"
    "  (define inner 2)\n"
    "  (let ((b a) (c later-b))\n"
    "    (list b c inside-let)))\n"))

(let ([record (analysis-record (expand-for-analysis "fixture.scm" scope-text))])
  (test-equal "a body sees its definitions, the formals and the definitions of the unit"
    '("a" "h" "inner" "top")
    (list-sort string<?
      (filter (lambda (n) (member n '("a" "h" "inner" "top" "b" "c")))
        (visible-names record scope-text "later-b"))))
  (test-equal "the body of a let sees what it binds"
    '("a" "b" "c" "h" "inner" "top")
    (list-sort string<?
      (filter (lambda (n) (member n '("a" "h" "inner" "top" "b" "c")))
        (visible-names record scope-text "inside-let"))))
  (test-equal "the innermost scope around a position is the one its forms are in"
    '("a" "h" "inner" "top")
    (list-sort string<?
      (map (lambda (b) (symbol->string (binding-name b)))
        (visible-bindings record "fixture.scm" (offset-in scope-text "(let ((b")))))
  (test-equal "an unbound operator is told as the operator of an application"
    '(("later-b" #f) ("inside-let" #f))
    (map (lambda (name) (list name (reference-operator? (unbound-named record scope-text name))))
      '("later-b" "inside-let"))))

(let* ([text "(import (capy))\n(define (p) (nowhere 1 elsewhere))\n"]
       [record (analysis-record (expand-for-analysis "fixture.scm" text))])
  (test-equal "the operator of an application is told, its operands are not"
    '(("nowhere" #t) ("elsewhere" #f))
    (map (lambda (name) (list name (reference-operator? (unbound-named record text name))))
      '("nowhere" "elsewhere"))))

(define units-text
  (string-append
    "(library (unit-a) (export a) (import (rnrs)) (define a 1))\n"
    "(library (unit-b) (export b) (import (only (rnrs) list)) (define b unit-b-here))\n"))

(let ([record (analysis-record (expand-for-analysis "fixture.scm" units-text))])
  (test-equal "each library has a scope with its form as extent"
    '((library "(library (unit-a)" 0) (library "(library (unit-b)" 0))
    (map (lambda (s)
           (list (scope-kind s)
             (substring units-text (vector-ref (scope-extent s) 5)
               (+ (vector-ref (scope-extent s) 5) 17))
             (or (scope-parent s) 0)))
      (filter (lambda (s) (scope-unit s)) (vector->list (expansion-record-scopes record)))))
  (test-equal "the imports visible at a position are those of its library"
    '("(only (rnrs) list)")
    (map (lambda (s) (text-of units-text (import-site-span s)))
      (visible-imports record "fixture.scm" (offset-in units-text "unit-b-here")))))

(let* ([text "(import (only (rnrs) car cdr))\n(define x here)\n"]
       [record (analysis-record (expand-for-analysis "fixture.scm" text))]
       [site (car (vector->list (expansion-record-imports record)))])
  (test-equal "an import set tells the names it binds, with the library that defines each"
    '(("car" (|#%capy|) procedure) ("cdr" (|#%capy|) procedure))
    (list-sort (lambda (a b) (string<? (car a) (car b)))
      (let ([out '()])
        ((import-site-names site)
          (lambda (name key origin kind)
            (set! out (cons (list (symbol->string name) key kind) out))))
        out))))

;; The roles of TEXT as (name role (detail-key ...) derivation-text-or-#f), in the order declared;
;; a derived name carries the source text of the identifier it came from.
(define (roles-of text)
  (define bytes (string->utf8 text))
  (define record (analysis-record (expand-for-analysis "fixture.scm" text)))
  (define names
    (map (lambda (b) (cons (binding-id b) (binding-name b)))
      (vector->list (expansion-record-bindings record))))
  (define (part-text p)
    (if (string? p) p (span-label bytes (caddr p))))
  (map
    (lambda (r)
      (list (cdr (assoc (role-id r) names)) (role-kind r) (map car (role-details r))
        (and (role-derivation r) (map part-text (role-derivation r)))))
    (vector->list (expansion-record-roles record))))

(define record-text
  "(import (rnrs))\n(define-record-type point (fields (mutable x) y))")

(test-equal "an R6RS record declares its type, constructor, predicate, accessors and mutators"
  '((point record (fields) #f)
    (make-point constructor (record) #f)
    (point? predicate (record) #f)
    (point-x accessor (record field) ("point@2:20" "-" "x@2:43"))
    (point-x-set! mutator (record field) ("point@2:20" "-" "x@2:43" "-set!"))
    (point-y accessor (record field) ("point@2:20" "-" "y@2:46"))
    (make-point constructor (record) ("make-" "point@2:20"))
    (point? predicate (record) ("point@2:20" "?")))
  (roles-of record-text))

(test-equal "the names a field's role was derived from are the identifiers in the form"
  '((point-x accessor) (point-x-set! mutator) (point-y accessor) (make-point constructor) (point? predicate))
  (map (lambda (r) (list (car r) (cadr r))) (filter cadddr (roles-of record-text))))

(test-equal "an R7RS record declares its roles by the names written"
  '((pare? predicate) (kar accessor) (set-kar! mutator) (kdr accessor) (<pare> record) (kons constructor))
  (map (lambda (r) (list (car r) (cadr r)))
    (roles-of "(import (scheme base))\n(define-record-type <pare> (kons x y) pare? (x kar set-kar!) (y kdr))")))

(test-equal "define-enumeration declares the type and its constructor"
  '((color enumeration) (color-set enumeration-constructor))
  (map (lambda (r) (list (car r) (cadr r)))
    (roles-of "(import (rnrs))\n(define-enumeration color (red green) color-set)")))

(test-equal "define-condition-type declares the condition type, predicate and accessor"
  '(condition-type predicate accessor)
  (map cadr (filter (lambda (r) (memq (cadr r) '(condition-type predicate accessor)))
    (roles-of "(import (rnrs))\n(define-condition-type &oops &error make-oops oops? (reason oops-reason))"))))

(test-equal "case keys are data and the bodies are code"
  '((region "a@1:24" quoted) (region "b@1:26" quoted))
  (filter (lambda (e) (eq? (car e) 'region))
    (events "(define (f x) (case x ((a b) (list x)) (else x)))")))

(test-equal "a declare-role produces no code and one role"
  '((f procedure-like))
  (map (lambda (r) (list (car r) (cadr r)))
    (roles-of "(import (capy))\n(define (f) 1)\n(declare-role f procedure-like)")))

(test-equal "a quasiquote is data whose unquoted expressions are references"
  '((ref "x@1:19" lexical "x@1:11"))
  (filter (lambda (e) (and (eq? (car e) 'ref) (equal? (cadr e) "x@1:19")))
    (events "(define (f x) `(a ,x))")))

(test-equal "the holes of a quasiquote and of a template are the code inside them"
  '(("x@1:19") ("e@2:62"))
  (let* ([text "(define (f x) `(a ,x))\n(define-syntax m (lambda (s) (syntax-case s () ((_ e) #'(list e)))))"]
         [bytes (string->utf8 text)]
         [record (analysis-record (expand-for-analysis "fixture.scm" text))])
    (filter pair?
      (map (lambda (r) (filter-map (lambda (h) (span-label bytes h)) (region-holes r)))
        (filter (lambda (r) (memq (region-kind r) '(quasiquoted template)))
          (vector->list (expansion-record-regions record)))))))

;; The annotations of TEXT as (name kind type details span-text), in the order checked; a type is
;; shown by its canonical form.
(define (annotations-of text)
  (define bytes (string->utf8 text))
  (define record (analysis-record (expand-for-analysis "fixture.scm" text)))
  (define names
    (map (lambda (b) (cons (binding-id b) (binding-name b)))
      (vector->list (expansion-record-bindings record))))
  (define (shown x) (if (type? x) (type->string x) x))
  (map
    (lambda (a)
      (list (and (annotation-id a) (cdr (assoc (annotation-id a) names)))
        (annotation-kind a)
        (shown (annotation-type a))
        (map (lambda (d) (cons (car d) (if (pair? (cdr d)) (cdr d) (shown (cdr d)))))
          (annotation-details a))
        (span-label bytes (annotation-span a))))
    (vector->list (expansion-record-annotations record))))

(define annotation-text
  (string-append
    "(import (rnrs) (capy types))\n"
    "(typing check)\n"
    "(define-type (maybe 'a) (or 'a #f))\n"
    "(: f fixnum -> (maybe fixnum))\n"
    "(define (f n) #f)\n"
    "(: small? any -> boolean #:is fixnum)\n"
    "(define (small? x) (fixnum? x))\n"
    "(define-record-type point (fields x y))\n"
    "(: point #:fields (x flonum) (y flonum))\n"
    "(define n (ann 1 fixnum))\n"))

(test-equal "the type table has a binding id, the parsed type and the span of each declaration"
  '((#f typing check () "(typing check)@2:0")
    (maybe alias "(or #f 'a)" ((params a)) "(define-type (maybe 'a) (or 'a #f))@3:0")
    (f declaration "(fixnum -> (or fixnum #f))" () "(: f fixnum -> (maybe fixnum))@4:0")
    (small? declaration "(any -> boolean)" ((is . "fixnum"))
      "(: small? any -> boolean #:is fixnum)@6:0")
    (point fields #f ((x . "flonum") (y . "flonum")) "(: point #:fields (x flonum) (y flonum))@9:0")
    (#f ann "fixnum" () "(ann 1 fixnum)@10:10"))
  (annotations-of annotation-text))

(test-equal "a declaration that is wrong is in the diagnostics and not in the table"
  '((type/orphan) ())
  (let* ([text "(import (rnrs) (capy types))\n(: g fixnum)\n"]
         [analysis (expand-for-analysis "fixture.scm" text)])
    (list (map diagnostic-code (analysis-diagnostics analysis))
      (vector->list (expansion-record-annotations (analysis-record analysis))))))

(test-end "analysis")
