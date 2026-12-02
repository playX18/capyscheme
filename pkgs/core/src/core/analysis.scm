;;; Analysis: expands a library or program the way the compiler does, with errors collected,
;;; and keeps what the expander reports as an expansion record: bindings, references, scopes,
;;; data regions, roles, annotations and macro steps. Spans are reader source vectors; ids are
;;; the expander's own. Libraries the text defines go to a private registry; imports are shared.

(library (core analysis)
  (export expand-for-analysis
    expand-for-check
    call-without-expansion-observer
    analysis? analysis-path analysis-terms analysis-record analysis-diagnostics analysis-decls
    analysis-kind analysis-libraries analysis-failure analysis-read-failed? analysis-form-count
    expansion-record? expansion-record-bindings expansion-record-references
    expansion-record-scopes expansion-record-regions expansion-record-definitions
    expansion-record-steps expansion-record-libraries expansion-record-imports
    expansion-record-exports expansion-record-includes expansion-record-inactive
    expansion-record-roles expansion-record-annotations
    expand-for-trace
    step? step-id step-parent step-kind step-target step-head step-use step-transformer step-input
    step-output step-identifiers
    step-identifier? step-identifier-name step-identifier-introduced? step-identifier-steps
    binding? binding-id binding-name binding-kind binding-binder binding-form binding-scope
    binding-introduced?
    reference? reference-span reference-kind reference-target reference-write?
    reference-introduced? reference-via reference-keyword? reference-scope reference-operator?
    visible-bindings visible-imports
    library-site? library-site-key library-site-span library-site-version library-site-form
    library-site-kind
    import-site? import-site-id import-site-unit import-site-span import-site-library-span
    import-site-library-key import-site-path import-site-entries import-site-names
    import-entry? import-entry-how import-entry-external import-entry-external-span
    import-entry-internal import-entry-internal-span import-entry-origin
    export-site? export-site-internal-span export-site-external-span export-site-internal
    export-site-external export-site-target export-site-kind
    include-site? include-site-span include-site-path
    inactive-region? inactive-region-span inactive-region-reason
    scope? scope-id scope-parent scope-extent scope-kind scope-unit
    region? region-span region-kind region-introduced? region-holes
    role? role-id role-kind role-details role-derivation role-span
    annotation? annotation-unit annotation-id annotation-kind annotation-type annotation-details
    annotation-span
    definition? definition-key definition-name definition-kind definition-signatures
    definition-patterns definition-docstring definition-line definition-introduced?)
  (import (capy)
    (core records)
    (core hashtables)
    (only (core control) case-lambda)
    (only (core lists) find)
    (only (core exceptions) guard)
    (only (core compiler tree-il terms) linklet-term? linklet-term-meta))

  ;; BINDING: ID is a gensym (lexical), a label (local macro) or `(library-key . name)` (global).
  ;; KIND is `lexical`, `global`, `macro` or `pattern-variable`. BINDER and FORM are spans, #f
  ;; for an identifier a macro made without one. SCOPE is the id of the scope it is visible in.
  (define-record-type (binding make-binding binding?)
    (fields
      (immutable id binding-id)
      (immutable name binding-name)
      (immutable kind binding-kind)
      (immutable binder binding-binder)
      (immutable form binding-form)
      (immutable scope binding-scope)
      (immutable flags binding-flags)))

  ;; REFERENCE: KIND is `lexical`, `global`, `import` or `unbound`; TARGET is the binding id,
  ;; `(library-key . name)` of an import, or the name when unbound. VIA lists the ids of the
  ;; import sites that provide an imported name, else #f. SCOPE is set only for unbound
  ;; references, to find the bindings they could have meant.
  (define-record-type (reference make-reference reference?)
    (fields
      (immutable span reference-span)
      (immutable kind reference-kind)
      (immutable target reference-target)
      (immutable flags reference-flags)
      (immutable via reference-via)
      (immutable scope reference-scope)))

  ;; LIBRARY-SITE: a library the code declares: its KEY, the span of its name (#f for the program
  ;; of a file), the VERSION reference as written, the span of the whole FORM and its KIND:
  ;; `r6rs` for a `library` form, `r7rs` for a `define-library` and `program`.
  (define-record-type (library-site make-library-site library-site?)
    (fields
      (immutable key library-site-key)
      (immutable span library-site-span)
      (immutable version library-site-version)
      (immutable form library-site-form)
      (immutable kind library-site-kind)))

  ;; IMPORT-SITE: an import set of the unit UNIT. ID numbers the sites; a reference's `via`
  ;; names them. PATH is the file the linker chose for the library, #f if none. A set that
  ;; lists no ENTRIES imports everything the library exports.
  (define-record-type (import-site make-import-site import-site?)
    (fields
      (immutable id import-site-id)
      (immutable unit import-site-unit)
      (immutable span import-site-span)
      (immutable library-span import-site-library-span)
      (immutable library-key import-site-library-key)
      (immutable path import-site-path)
      (immutable entries import-site-entries)
      (immutable provides? import-site-provides?)
      (immutable names import-site-names)))

  ;; The NAMES of an import set are given by calling the procedure with a procedure that is called
  ;; with each name the unit sees, the key of the library that defines it, the name there and what
  ;; it is: `macro`, `procedure`, `variable`, or #f when the library is not loaded.

  ;; IMPORT-ENTRY: HOW is `listed`, `hidden`, `renamed` or `prefixed`. EXTERNAL is the name in
  ;; the library (#f for a prefix), INTERNAL the name in the unit (#f for `hidden`). ORIGIN is
  ;; `(library-key . name)` of the binding, #f for a prefix.
  (define-record-type (import-entry make-import-entry import-entry?)
    (fields
      (immutable how import-entry-how)
      (immutable external import-entry-external)
      (immutable external-span import-entry-external-span)
      (immutable internal import-entry-internal)
      (immutable internal-span import-entry-internal-span)
      (immutable origin import-entry-origin)))

  ;; EXPORT-SITE: an export spec of a library. The binding `(library-key . name)` TARGET is
  ;; exported as EXTERNAL, which the spec writes as INTERNAL at INTERNAL-SPAN and as EXTERNAL at EXTERNAL-SPAN
  ;; (the same span unless the spec renames). KIND is `own`, `re-export` or `replace`.
  (define-record-type (export-site make-export-site export-site?)
    (fields
      (immutable internal-span export-site-internal-span)
      (immutable external-span export-site-external-span)
      (immutable internal export-site-internal)
      (immutable external export-site-external)
      (immutable target export-site-target)
      (immutable kind export-site-kind)))

  ;; INCLUDE-SITE: the file PATH the form at SPAN includes.
  (define-record-type (include-site make-include-site include-site?)
    (fields
      (immutable span include-site-span)
      (immutable path include-site-path)))

  ;; INACTIVE-REGION: a clause of `cond-expand` that was not taken. REASON is `condition` when its
  ;; requirement does not hold and `unreached` when a clause before it was taken.
  (define-record-type (inactive-region make-inactive-region inactive-region?)
    (fields
      (immutable span inactive-region-span)
      (immutable reason inactive-region-reason)))

  ;; SCOPE: PARENT is a scope id or #f for the scope of a unit, KIND `body`, `lambda`, `let`,
  ;; `library` or `program`. EXTENT is the span of the form, or #f for the program of a file. UNIT is
  ;; the key of the unit a `library` or `program` scope is the scope of, and #f for any other.
  (define-record-type (scope make-scope scope?)
    (fields
      (immutable id scope-id)
      (immutable parent scope-parent)
      (immutable extent scope-extent)
      (immutable kind scope-kind)
      (immutable unit scope-unit)))

  ;; REGION: code consumed as data, KIND `quoted`, `quasiquoted` or `template`. HOLES are the spans
  ;; inside it that are code after all: what a quasiquote unquotes, the pattern variables a syntax
  ;; template uses.
  (define-record-type (region make-region region?)
    (fields
      (immutable span region-span)
      (immutable kind region-kind)
      (immutable flags region-flags)
      (immutable holes region-holes)))

  ;; ROLE: what a definition form declares of the binding ID, such as `record`, `accessor` or
  ;; `class`; definer macros may declare others. DETAILS is a list of (key value ...). DERIVATION
  ;; is #f for a name the user wrote, else the parts the definer made up from the user's names.
  ;; Roles of one binding are in the order told, each told once however often the form is seen.
  (define-record-type (role make-role role?)
    (fields
      (immutable id role-id)
      (immutable kind role-kind)
      (immutable details role-details)
      (immutable derivation role-derivation)
      (immutable span role-span)))

  ;; ANNOTATION: what a type declaration of the unit UNIT says, in the order checked. KIND is
  ;; `declaration`, `fields`, `slots`, `alias`, `ann`, `cast` or `typing`. TYPE is a value of
  ;; `(core types lattice)`; ID is #f for an expression. SPAN is that of the declaration.
  (define-record-type (annotation make-annotation annotation?)
    (fields
      (immutable unit annotation-unit)
      (immutable id annotation-id)
      (immutable kind annotation-kind)
      (immutable type annotation-type)
      (immutable details annotation-details)
      (immutable span annotation-span)))

  ;; DEFINITION: what a definition of the unit KEY says. LINE is #f when the form comes from
  ;; another file. SIGNATURES, PATTERNS and DOCSTRING are set only for definitions the code
  ;; writes, not for ones a macro made; INTRODUCED? is true when a macro wrote the name.
  (define-record-type (definition make-definition definition?)
    (fields
      (immutable key definition-key)
      (immutable name definition-name)
      (immutable kind definition-kind)
      (immutable signatures definition-signatures)
      (immutable patterns definition-patterns)
      (immutable docstring definition-docstring)
      (immutable line definition-line)
      (immutable introduced? definition-introduced?)))

  ;; STEP: the expansion of a macro use. PARENT is the step that wrote the use, #f if the code
  ;; did. INPUT, OUTPUT and IDENTIFIERS are kept only by `expand-for-trace`.
  ;; STEPS of an identifier are the ids of the steps whose marks it carries, latest first. Two
  ;; identifiers of one name with different STEPS are different bindings.
  (define-record-type (step-identifier make-step-identifier step-identifier?)
    (fields
      (immutable name step-identifier-name)
      (immutable introduced? step-identifier-introduced?)
      (immutable steps step-identifier-steps)))

  (define-record-type (step make-step step?)
    (fields
      (immutable id step-id)
      (immutable parent step-parent)
      (immutable kind step-kind)
      (immutable target step-target)
      (immutable head step-head)
      (immutable use step-use)
      (immutable transformer step-transformer)
      (immutable input step-input)
      (immutable output step-output)
      (immutable identifiers step-identifiers)))

  (define-record-type (expansion-record make-expansion-record expansion-record?)
    (fields
      (immutable bindings expansion-record-bindings)
      (immutable references expansion-record-references)
      (immutable scopes expansion-record-scopes)
      (immutable regions expansion-record-regions)
      (immutable definitions expansion-record-definitions)
      (immutable steps expansion-record-steps)
      (immutable libraries expansion-record-libraries)
      (immutable imports expansion-record-imports)
      (immutable exports expansion-record-exports)
      (immutable includes expansion-record-includes)
      (immutable inactive expansion-record-inactive)
      (immutable roles expansion-record-roles)
      (immutable annotations expansion-record-annotations)))

  (define-record-type (analysis make-analysis analysis?)
    (fields
      (immutable path analysis-path)
      (immutable terms analysis-terms)
      (immutable record analysis-record)
      (immutable diagnostics analysis-diagnostics)
      (immutable decls analysis-decls)
      (immutable kind analysis-kind)
      (immutable libraries analysis-libraries)
      (immutable failure analysis-failure)
      (immutable read-failed? analysis-read-failed?)
      (immutable form-count analysis-form-count)))

  (define write-flag 1)
  (define introduced-flag 2)
  (define keyword-flag 4)
  (define operator-flag 8)
  (define (flags write? introduced? . more)
    (+ (if write? write-flag 0) (if introduced? introduced-flag 0)
      (if (and (pair? more) (car more)) keyword-flag 0)
      (if (and (pair? more) (pair? (cdr more)) (cadr more)) operator-flag 0)))
  (define (flag? flags flag) (odd? (quotient flags flag)))

  (define (binding-introduced? b) (flag? (binding-flags b) introduced-flag))
  (define (reference-write? r) (flag? (reference-flags r) write-flag))
  (define (reference-introduced? r) (flag? (reference-flags r) introduced-flag))
  (define (reference-keyword? r) (flag? (reference-flags r) keyword-flag))
  (define (reference-operator? r) (flag? (reference-flags r) operator-flag))
  (define (region-introduced? r) (flag? (region-flags r) introduced-flag))

  ;; Returns the observer for one expansion and a thunk that returns its record. TRACE is #f,
  ;; or the start and end byte of the form of PATH to trace; only its steps are kept.
  (define (make-recorder path trace)
    (let ([bindings '()] [references '()] [scopes '()] [regions '()] [definitions '()] [roles '()] [annotations '()]
          [scope-count 0]
          [units '()] [steps '()] [step-count 0]
          [libraries '()] [imports '()] [exports '()] [includes '()] [inactive '()]
          [import-count 0] [importing? #f] [pending-library #f] [pending-entries '()]
          [define-libraries (make-hashtable equal-hash equal?)]
          [via-cache (make-hashtable equal-hash equal?)]
          [step-of-mark (make-hashtable equal-hash equal?)]
          [written (make-hashtable equal-hash equal?)])
      (define (traced? use)
        (or (not trace)
          (and (vector? use) (equal? (vector-ref use 0) path) (vector-ref use 5)
            (<= (car trace) (vector-ref use 5))
            (<= (vector-ref use 5) (cdr trace)))))
      ;; The expander tells a use of a name more than once when it looks at a form to see what it
      ;; is, and again when it expands it, so a token the code wrote has one reference.
      ;; A use told as a keyword wins over the same use told as a literal that a macro matched.
      (define (add-reference! span kind target write? introduced? . extra)
        (let* ([key (and (vector? span) (not introduced?) (list (vector-ref span 0) (vector-ref span 5) target))]
               [extra (append extra '(#f #f #f #f))]
               [keyword? (cadr extra)]
               [operator? (cadddr extra)]
               [made (make-reference span kind target (flags write? introduced? keyword? operator?)
                       (car extra) (caddr extra))]
               [told (and key (hashtable-ref written key #f))])
          (cond
            [(not told)
              (let ([cell (vector made)])
                (when key (hashtable-set! written key cell))
                (set! references (cons cell references)))]
            [(and keyword? (not (reference-keyword? (vector-ref told 0))))
              (vector-set! told 0 (merge-reference made (vector-ref told 0)))]
            [else (vector-set! told 0 (merge-reference (vector-ref told 0) made))])))
      ;; BASE with the scope and the operator mark OTHER, a second telling of the same use, adds.
      (define (merge-reference base other)
        (let ([scope (or (reference-scope base) (reference-scope other))]
              [operator? (and (reference-operator? other) (not (reference-operator? base)))])
          (if (and (eq? scope (reference-scope base)) (not operator?))
            base
            (make-reference (reference-span base) (reference-kind base) (reference-target base)
              (+ (reference-flags base) (if operator? operator-flag 0))
              (reference-via base) scope))))
      ;; Whether the event TAG at SPAN was told before: the expander may look at a form twice.
      (define (told? tag span . more)
        (and (vector? span)
          (let ([key (cons tag (cons (vector-ref span 0) (cons (vector-ref span 5) more)))])
            (or (hashtable-ref written key #f)
              (begin (hashtable-set! written key #t) #f)))))
      (define (add-library! key span version form)
        (unless (told? 'library-site span)
          (let ([written (and span (hashtable-contains? define-libraries
                                       (list (vector-ref span 0) (vector-ref span 5))))])
              (set! libraries
                (cons (make-library-site key span version
                        (or form (and written
                                   (hashtable-ref define-libraries
                                     (list (vector-ref span 0) (vector-ref span 5)) #f)))
                        (cond
                          [(not span) 'program]
                          [written 'r7rs]
                          [else 'r6rs]))
                  libraries)))))
      (define (add-import-site! span provides? unit names)
        (when (and importing? (not (told? 'import-set span)))
          (let ([library (or pending-library (list #f #f #f))])
            (hashtable-clear! via-cache)
            (set! imports
              (cons (make-import-site import-count unit span (car library) (cadr library)
                      (caddr library) (reverse pending-entries) provides? names)
                imports))
            (set! import-count (+ import-count 1))))
        (set! importing? #f))
      ;; The ids of the sites of the unit UNIT that provide NAME, or #f.
      (define (via unit name)
        (let* ([key (cons unit name)]
               [known (hashtable-ref via-cache key 'none)])
          (if (eq? known 'none)
            (let* ([ids (let loop ([sites imports] [ids '()])
                          (cond
                            [(null? sites) ids]
                            [(and (equal? (import-site-unit (car sites)) unit)
                                ((import-site-provides? (car sites)) name))
                              (loop (cdr sites) (cons (import-site-id (car sites)) ids))]
                            [else (loop (cdr sites) ids)]))]
                   [ids (and (pair? ids) ids)])
              (hashtable-set! via-cache key ids)
              ids)
            known)))
      (define (step-identifiers-of id identifiers)
        (and identifiers
          (map (lambda (identifier)
                 (let ([ids (let loop ([marks (cdr identifier)])
                              (cond
                                [(null? marks) '()]
                                [(hashtable-ref step-of-mark (car marks) #f)
                                  => (lambda (found) (cons found (loop (cdr marks))))]
                                [else (loop (cdr marks))]))])
                   (make-step-identifier (car identifier) (and (memv id ids) #t) ids)))
            identifiers)))
      (define (add-step! mark marks kind target head use transformer input output identifiers)
        (when (traced? use)
          (let ([id step-count])
            (set! step-count (+ id 1))
            (hashtable-set! step-of-mark mark id)
            (set! steps
              (cons (make-step id
                      (let find ([marks marks])
                        (and (pair? marks)
                          (or (hashtable-ref step-of-mark (car marks) #f) (find (cdr marks)))))
                      kind target head use transformer input output
                      (step-identifiers-of id identifiers))
                steps)))))
      (define (add-scope! parent extent kind . unit)
        (let ([id scope-count])
          (set! scope-count (+ id 1))
          (set! scopes (cons (make-scope id parent extent kind (and (pair? unit) (car unit))) scopes))
          id))
      (define (unit-scope! key extent kind)
        (let ([known (assoc key units)])
          (if known
            (cdr known)
            (let ([id (add-scope! #f extent kind key)])
              (set! units (cons (cons key id) units))
              id))))
      ;; The scopes, those of the units a library form declares with the extent of the form.
      (define (unit-scopes)
        (map (lambda (s)
               (let ([site (and (scope-unit s)
                             (find (lambda (l) (and (equal? (library-site-key l) (scope-unit s))
                                                 (library-site-form l)))
                               libraries))])
                 (if site
                   (make-scope (scope-id s) (scope-parent s) (library-site-form site) (scope-kind s)
                     (scope-unit s))
                   s)))
          (reverse scopes)))
      (define (finish)
        (let ([defined (make-hashtable equal-hash equal?)])
          (for-each (lambda (b) (hashtable-set! defined (binding-id b) #t)) bindings)
          (make-expansion-record
            (list->vector (reverse bindings))
            (list->vector
              (reverse-map
                (lambda (cell)
                  (define r (vector-ref cell 0))
                  (if (and (eq? (reference-kind r) 'global)
                        (not (hashtable-ref defined (reference-target r) #f)))
                    (make-reference (reference-span r) 'unbound (cdr (reference-target r))
                      (reference-flags r) #f (reference-scope r))
                    (if (reference-scope r)
                      (make-reference (reference-span r) (reference-kind r) (reference-target r)
                        (reference-flags r) (reference-via r) #f)
                      r)))
                references))
            (list->vector (unit-scopes))
            (list->vector (reverse regions))
            (list->vector (reverse definitions))
            (list->vector (reverse steps))
            (list->vector (reverse libraries))
            (list->vector (reverse imports))
            (list->vector (reverse exports))
            (list->vector (reverse includes))
            (list->vector (reverse inactive))
            (list->vector (reverse roles))
            (list->vector (reverse annotations)))))
      (values
        (lambda (event . arguments)
          (case event
            [(scope) (apply add-scope! arguments)]
            [(unit) (apply unit-scope! arguments)]
            [(trace?) (and trace #t)]
            [(macro-step) (apply add-step! arguments)]
            [(literal)
              (apply (lambda (span kind target introduced? . via)
                       (apply add-reference! span kind target #f introduced? via))
                arguments)]
            [(r7rs-library)
              (let ([span (car arguments)])
                (when (vector? span)
                  (hashtable-set! define-libraries (list (vector-ref span 0) (vector-ref span 5))
                    (cadr arguments))))]
            [(library-site) (apply add-library! arguments)]
            [(import-begin)
              (set! importing? #t)
              (set! pending-library #f)
              (set! pending-entries '())]
            [(import-library)
              (when importing? (set! pending-library arguments))]
            [(import-entry)
              (when importing?
                (set! pending-entries (cons (apply make-import-entry arguments) pending-entries)))]
            [(import-site) (apply add-import-site! arguments)]
            [(via) (apply via arguments)]
            [(export-site)
              (let-values ([(internal-span external-span internal external target kind)
                            (apply values arguments)])
                (unless (told? 'export-spec internal-span external)
                  (set! exports
                    (cons (make-export-site internal-span external-span internal external target kind)
                      exports))))]
            [(include)
              (unless (told? 'include (car arguments))
                (set! includes (cons (apply make-include-site arguments) includes)))]
            [(inactive)
              (unless (told? 'inactive (car arguments))
                (set! inactive (cons (apply make-inactive-region arguments) inactive)))]
            [(data)
              (let-values ([(span kind introduced? holes) (apply values arguments)])
                (unless (told? 'data span kind)
                  (set! regions (cons (make-region span kind (flags #f introduced?) holes) regions))))]
            [(role)
              (let ([key (cons 'role arguments)])
                (unless (hashtable-ref written key #f)
                  (hashtable-set! written key #t)
                  (set! roles (cons (apply make-role arguments) roles))))]
            [(annotation)
              (let ([key (list 'annotation (car arguments) (cadr arguments) (caddr arguments)
                           (list-ref arguments 5))])
                (unless (hashtable-ref written key #f)
                  (hashtable-set! written key #t)
                  (set! annotations (cons (apply make-annotation arguments) annotations))))]
            [(ref)
              (apply add-reference! arguments)]
            [(bind)
              (let-values ([(id name kind binder form scope introduced?) (apply values arguments)])
                (set! bindings
                  (cons (make-binding id name kind binder form scope (flags #f introduced?))
                    bindings)))]
            [(definition)
              (let-values ([(key name kind signatures patterns docstring span introduced?)
                            (apply values arguments)])
                (set! definitions
                  (cons (make-definition key name kind signatures patterns docstring
                          (and (vector? span) (equal? (vector-ref span 0) path) (vector-ref span 1))
                          introduced?)
                    definitions)))]))
        finish)))

  (define (reverse-map f list)
    (let loop ([list list] [out '()])
      (if (null? list) out (loop (cdr list) (cons (f (car list)) out)))))

  ;; The id of the innermost scope of the file PATH that has the byte POSITION inside its form, or
  ;; #f. The scope of a program has no form and holds every position.
  (define (scope-at record path position)
    (let loop ([scopes (vector->list (expansion-record-scopes record))] [best #f] [width #f])
      (if (null? scopes)
        best
        (let* ([s (car scopes)]
               [extent (scope-extent s)]
               [inside? (and (vector? extent) (equal? (vector-ref extent 0) path)
                          (< (vector-ref extent 5) position) (< position (vector-ref extent 6)))]
               [w (and inside? (- (vector-ref extent 6) (vector-ref extent 5)))])
          (cond
            [(and w (or (not width) (<= w width))) (loop (cdr scopes) (scope-id s) w)]
            [(and (not extent) (not best)) (loop (cdr scopes) (scope-id s) #f)]
            [else (loop (cdr scopes) best width)])))))

  ;; The ids of SCOPE and of the scopes around it, innermost first.
  (define (scope-chain record scope)
    (let ([scopes (expansion-record-scopes record)])
      (let loop ([id scope] [out '()])
        (if id
          (loop (scope-parent (vector-ref scopes id)) (cons id out))
          (reverse out)))))

  ;; The bindings an identifier with no macro mark at the byte POSITION of the file PATH can
  ;; mean, innermost scope first. The scope is SCOPE (carried by an unbound reference) or the
  ;; innermost one around POSITION. Imported names are not bindings; see `visible-imports`.
  (define (visible-bindings record path position . scope)
    (let* ([start (if (pair? scope) (car scope) (scope-at record path position))]
           [chain (if start (scope-chain record start) '())])
      (let loop ([chain chain] [out '()])
        (if (null? chain)
          (reverse out)
          (loop (cdr chain)
            (append (reverse (filter (lambda (b) (and (eqv? (binding-scope b) (car chain))
                                                    (not (binding-introduced? b))))
                               (vector->list (expansion-record-bindings record))))
              out))))))

  ;; The import sites of the unit that has the byte POSITION of the file PATH, or the scope SCOPE
  ;; when it is given.
  (define (visible-imports record path position . scope)
    (let* ([start (if (pair? scope) (car scope) (scope-at record path position))]
           [chain (if start (scope-chain record start) '())]
           [unit (and (pair? chain) (scope-unit (vector-ref (expansion-record-scopes record) (car (reverse chain)))))])
      (filter (lambda (site) (equal? (import-site-unit site) unit))
        (vector->list (expansion-record-imports record)))))

  ;; The syntax objects of the forms of TEXT, the spans of which name PATH, and the condition that
  ;; stopped the reading, or #f. The forms read before the error are kept.
  (define (read-forms path text)
    (let ([port (open-input-string text)])
      (get-port-reader port path)
      (let loop ([forms '()])
        (let ([form (guard (c [#t c]) (read-syntax port))])
          (cond
            [(eof-object? form) (values (reverse forms) #f)]
            [(condition? form) (values (reverse forms) form)]
            [else (loop (cons form forms))])))))

  (define (terms-decls terms)
    (let loop ([terms terms] [out '()])
      (if (null? terms)
        (reverse out)
        (let ([meta (and (linklet-term? (car terms)) (linklet-term-meta (car terms)))])
          (loop (cdr terms) (if (and meta (library-decl? meta)) (cons meta out) out))))))

  ;; Loads the library KEY in the namespace PARENT unless it has it, and shares it and the
  ;; libraries it imports with the namespace CHILD.
  (define (share-library! parent child key)
    (let ([registry (namespace-registry parent)])
      (unless (library-instance registry key)
        (call-with-current-namespace parent (lambda () (default-library-resolver key))))
      (when (library-instance registry key)
        (namespace-attach-library! parent key child))))

  ;; THUNK with the call-site lints and the type checker on, as `capy check` runs the compiler,
  ;; and no call of an imported procedure replaced by its body, so that the terms keep the
  ;; calls the code wrote.
  (define (call-with-lints thunk)
    (let ([saved #f] [saved-depth #f] [saved-types #f])
      (dynamic-wind
        (lambda ()
          (set! saved (lint-calls?))
          (set! saved-depth (inline-known-depth))
          (set! saved-types (check-types?))
          (lint-calls? #t)
          (check-types? #t)
          (inline-known-depth 0))
        thunk
        (lambda ()
          (lint-calls? saved)
          (check-types? saved-types)
          (inline-known-depth saved-depth)))))

  ;; THUNK with no observer: the libraries a unit imports are expanded while it is, and their
  ;; events are not the unit's.
  (define (call-without-expansion-observer thunk)
    (call-with-expansion-observer #f thunk))

  ;; The diagnostics of one condition, as the compiler reports it when it stops there.
  (define (condition-diagnostics c)
    (let ([sink (make-diagnostic-sink)])
      (sink-add-condition! sink c)
      (sink-diagnostics sink)))

  ;; The start and end byte of the form of FORMS that has the byte OFFSET, or the one before it
  ;; when it is between two forms; #f when there is none.
  (define (form-range forms offset)
    (let loop ([forms forms] [found #f])
      (if (null? forms)
        found
        (let ([span (syntax-sourcev (car forms))])
          (cond
            [(not (vector? span)) (loop (cdr forms) found)]
            [(> (vector-ref span 5) offset) found]
            [else (loop (cdr forms) (cons (vector-ref span 5) (vector-ref span 6)))])))))

  (define (analyze path text namespace-maker program? trace-offset)
    (let ([sink (make-diagnostic-sink)])
      (let*-values ([(forms read-failure) (read-forms path text)]
                    [(observer finish)
                      (make-recorder path (and trace-offset (form-range forms trace-offset)))])
        (let* ([namespace (namespace-maker)]
               [unit (guard (c [#t (sink-add-condition! sink c) c])
                       (call-with-current-namespace namespace
                         (lambda ()
                           (call-with-lints
                             (lambda ()
                               (call-with-expansion-observer observer
                                 (lambda ()
                                   (call-with-program-load program?
                                     (lambda ()
                                       (expand-forms-to-unit forms namespace path 'collect
                                         sink))))))))))]
               [failed? (condition? unit)]
               [terms (if failed? '() (expanded-unit-terms unit))])
          (make-analysis path terms (finish)
            (cond
              [read-failure (condition-diagnostics read-failure)]
              [failed? (condition-diagnostics unit)]
              [else (sink-diagnostics sink)])
            (terms-decls terms)
            (and (not failed?) (expanded-unit-kind unit))
            (if failed? '() (expanded-unit-libraries unit))
            (if failed? unit read-failure)
            (and read-failure #t)
            (length forms))))))

  ;; Expands the forms in TEXT, the contents of the file PATH, and returns an `analysis`. A
  ;; failed expansion has empty terms, `analysis-kind` #f and the cause in `analysis-failure`.
  ;; The diagnostics are the compiler's with call lints on; a read error is the only one
  ;; reported, but the forms read before it are still expanded.
  (define (expand-for-analysis path text)
    (expand-in-child path text #f))

  (define (expand-in-child path text trace-offset)
    (analyze path text
      (lambda ()
        (let* ([parent (current-namespace)]
               [child #f]
               [registry (make-child-library-registry (list 'analysis path)
                           (current-library-registry)
                           (if parent
                             (lambda (key) (share-library! parent child key))
                             default-library-resolver))])
          (set! child (make-namespace #f default-namespace-imports registry))
          child))
      #t trace-offset))

  ;; The same as `expand-for-analysis`, keeping the steps, with input and output, of the
  ;; top-level form at the byte OFFSET only. That form is expanded again after the rest.
  ;; Steps are in expansion order, a step before those of the macro uses it wrote.
  (define (expand-for-trace path text offset)
    (expand-in-child path text offset))

  ;; The same for the file PATH as `capy check` compiles it, in NAMESPACE, which the caller made
  ;; with the resolver of its libraries and the language and library view of the file current.
  ;; A file with imports and no library is not made a program, as the file compiler does not.
  (define (expand-for-check path text namespace)
    (analyze path text (lambda () namespace) #f #f))
)
