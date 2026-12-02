;;; -*- mode: scheme; coding: utf-8; -*-
;;; Expansion environments: the compile-time bindings of a library, an interface, or a
;;; namespace. Each library registry maps library keys to environments.

(|#%require| (boot prim) (boot control) (boot records) (boot raise) (boot linker))
(|#%provide| all-defined)

;;; The library manager and the expander, built on the environments, install these hooks
;;; when instantiated.

(define $execution-mode-hook #f)
(define $load-library-hook #f)
(define $library-not-found-message-hook #f)
(define ($set-library-manager-hooks! execution-mode load-library not-found-message)
  (set! $execution-mode-hook execution-mode)
  (set! $load-library-hook load-library)
  (set! $library-not-found-message-hook not-found-message))
(define ($execution-mode . args) (apply $execution-mode-hook args))

(define $resolve-r6rs-interface-hook #f)
(define ($set-resolve-r6rs-interface-hook! proc) (set! $resolve-r6rs-interface-hook proc))

;; origins: sym -> (key . sym), the linklet and name defining a local (imports carry theirs).
;; pending/applied: import entries. source: the interface a trimmed copy came from. Fields
;; version..decl describe the library being compiled and are reset by `env-begin-unit!`.

(define &env
  (let* ([rtd (make-record-type-descriptor '&env #f #f #f #f
                '#((immutable key) (immutable kind) (immutable locals) (mutable imports)
                   (immutable cache) (mutable public) (immutable replacements)
                   (mutable unique-id) (mutable instance) (mutable frozen)
                   (mutable pending) (mutable applied) (immutable origins) (mutable registry)
                   (mutable version) (mutable language) (mutable export-log)
                   (mutable import-log) (mutable macros) (mutable deps) (mutable decl)
                   (mutable source)))]
         [rcd (make-record-constructor-descriptor rtd #f #f)])
    (make-record-type '&env rtd rcd)))

(define %make-env (record-constructor (record-type-rcd &env)))
(define env? (record-predicate (record-type-rtd &env)))

(define %env-key (record-accessor (record-type-rtd &env) 0))
(define %env-kind (record-accessor (record-type-rtd &env) 1))
(define %env-locals (record-accessor (record-type-rtd &env) 2))
(define %env-raw-imports (record-accessor (record-type-rtd &env) 3))
(define %env-set-imports! (record-mutator (record-type-rtd &env) 3))
(define %env-cache (record-accessor (record-type-rtd &env) 4))
(define %env-public (record-accessor (record-type-rtd &env) 5))
(define %env-set-public! (record-mutator (record-type-rtd &env) 5))
(define %env-replacements (record-accessor (record-type-rtd &env) 6))
(define %env-unique-id (record-accessor (record-type-rtd &env) 7))
(define %env-set-unique-id! (record-mutator (record-type-rtd &env) 7))
(define env-instance (record-accessor (record-type-rtd &env) 8))
(define env-set-instance! (record-mutator (record-type-rtd &env) 8))
(define env-frozen? (record-accessor (record-type-rtd &env) 9))
(define env-set-frozen! (record-mutator (record-type-rtd &env) 9))
(define %env-pending (record-accessor (record-type-rtd &env) 10))
(define %env-set-pending! (record-mutator (record-type-rtd &env) 10))
(define %env-applied (record-accessor (record-type-rtd &env) 11))
(define %env-set-applied! (record-mutator (record-type-rtd &env) 11))
(define %env-origins (record-accessor (record-type-rtd &env) 12))
(define env-library-registry (record-accessor (record-type-rtd &env) 13))
(define env-set-library-registry! (record-mutator (record-type-rtd &env) 13))
(define %env-version (record-accessor (record-type-rtd &env) 14))
(define %env-set-version! (record-mutator (record-type-rtd &env) 14))
(define %env-language (record-accessor (record-type-rtd &env) 15))
(define %env-set-language! (record-mutator (record-type-rtd &env) 15))
(define %env-export-log (record-accessor (record-type-rtd &env) 16))
(define %env-set-export-log! (record-mutator (record-type-rtd &env) 16))
(define %env-import-log (record-accessor (record-type-rtd &env) 17))
(define %env-set-import-log! (record-mutator (record-type-rtd &env) 17))
(define %env-macros (record-accessor (record-type-rtd &env) 18))
(define %env-deps (record-accessor (record-type-rtd &env) 19))
(define %env-set-deps! (record-mutator (record-type-rtd &env) 19))
(define %env-decl (record-accessor (record-type-rtd &env) 20))
(define %env-set-decl! (record-mutator (record-type-rtd &env) 20))
(define %env-source (record-accessor (record-type-rtd &env) 21))
(define %env-set-source! (record-mutator (record-type-rtd &env) 21))

;; Imports a loaded script left (see `env-add-pending-imports!`) are applied on first access.
(define (%env-imports env)
  (if (pair? (%env-pending env))
    (env-force-pending-imports! env))
  (%env-raw-imports env))

(define env-kinds '(library interface namespace))

(define (namespace? x)
  (and (env? x) (eq? (%env-kind x) 'namespace)))

;; Interfaces keep bindings in `locals`, so `env-add!` on one fills its exports.
(define (make-env key kind)
  (if (not (memq kind env-kinds))
    (assertion-violation 'make-env "invalid environment kind" kind))
  (%make-env key kind (make-core-hash-eq) '() (make-core-hash-eq) #f (make-core-hash-eq) 0
    #f #f '() '() (make-core-hash-eq) #f
    '() 'compat '() '() (make-core-hash-eq) '() #f #f))

;; The tables are copied; imports and the public interface are shared.
(define (env-clone env)
  (let ([new (%make-env (%env-key env) (%env-kind env)
               (core-hash-copy (%env-locals env)) (%env-raw-imports env)
               (core-hash-copy (%env-cache env)) (%env-public env)
               (core-hash-copy (%env-replacements env)) (%env-unique-id env)
               (env-instance env) (env-frozen? env) (%env-pending env) (%env-applied env)
               (core-hash-copy (%env-origins env)) (env-library-registry env)
               (%env-version env) (%env-language env) (%env-export-log env)
               (%env-import-log env) (core-hash-copy (%env-macros env))
               (%env-deps env) (%env-decl env) (%env-source env))])
    new))

(define (env-key env) (%env-key env))
(define (env-kind env) (%env-kind env))
;; Set by `compile-tree-il` and `eval` for the expansion; unset means the core environment
;; (boot files expand in it).
(define current-expansion-env (make-parameter #f))

;; The namespace of the REPL, `eval`, and `load` of non-library scripts.
(define current-namespace (make-parameter #f))

;; Early boot, and namespaces without their own registry, use the root registry.
(define (current-library-registry)
  (let ([ns (current-namespace)])
    (or (and ns (env-library-registry ns))
      (root-library-registry))))

(define (expansion-env)
  (or (current-expansion-env) the-core-env))

(define (call-with-expansion-env env thunk)
  (let ([saved #f])
    (dynamic-wind
      (lambda ()
        (set! saved (current-expansion-env))
        (current-expansion-env env))
      thunk
      (lambda ()
        (current-expansion-env saved)))))

;; Libraries are looked up in the current namespace's registry, so THUNK runs in NS's.
(define (call-with-current-namespace ns thunk)
  (let ([saved #f])
    (dynamic-wind
      (lambda ()
        (set! saved (current-namespace))
        (current-namespace ns))
      thunk
      (lambda ()
        (current-namespace saved)))))

(define (env-local-variable env sym)
  (core-hash-ref (%env-locals env) sym #f))

;; Creates an unbound variable, owned by ENV under SYM, when absent.
(define (env-ensure-local-variable! env sym)
  (or (env-local-variable env sym)
    (let ([var (make-variable)])
      (core-hash-put! (%env-locals env) sym var)
      (core-hash-remove! (%env-cache env) sym)
      var)))

;; A unit keeps the variable it already defines (a namespace redefinition); otherwise it makes
;; its own, replacing an earlier unit's binding or a forward reference.
(define (env-own-variable! env sym key)
  (let ([var (env-local-variable env sym)])
    (if (and var
         (let ([origin (%env-origin-of env sym)])
           (and (eq? (cdr origin) sym) (equal? (car origin) key))))
      (begin
        ; a forward reference that the unit now defines becomes a definition
        (if (not (core-hash-ref (%env-origins env) sym #f))
          (begin
            (core-hash-put! (%env-origins env) sym (cons key sym))
            (core-hash-remove! (%env-cache env) sym)))
        var)
      (let ([fresh (make-variable)])
        (env-add! env sym fresh (cons key sym))
        fresh))))

(define (%env-local-visible? env local sym)
  (and local
    (or (variable-bound? local)
      (not (namespace? env))
      (and (core-hash-ref (%env-origins env) sym #f) #t))))

;; `(variable . origin)` or #f; imported results are cached until the imports change.
(define (env-binding env sym)
  (let ([local (env-local-variable env sym)])
    (if (%env-local-visible? env local sym)
      (cons local (%env-origin-of env sym))
      (or (core-hash-ref (%env-cache env) sym #f)
        (let scan ([imports (%env-imports env)])
          (if (null? imports)
            #f
            (let ([binding (env-binding (car imports) sym)])
              (if binding
                (begin
                  (core-hash-put! (%env-cache env) sym binding)
                  binding)
                (scan (cdr imports))))))))))

(define (%env-origin-of env sym)
  (or (core-hash-ref (%env-origins env) sym #f)
    (cons (%env-key env) sym)))

(define (env-variable env sym)
  (let ([local (env-local-variable env sym)])
    (if (%env-local-visible? env local sym)
      local
      (let ([binding (env-binding env sym)])
        (and binding (car binding))))))

;; `(key . sym)` of the owning linklet variable, or #f; expansion refers to it by that slot.
(define (env-origin env sym)
  (let ([binding (env-binding env sym)])
    (and binding (cdr binding))))

(define (env-ref env sym . default)
  (let ([var (env-variable env sym)])
    (if (and var (variable-bound? var))
      (variable-ref var)
      (if (null? default)
        (assertion-violation 'env-ref "unbound variable" (%env-key env) sym)
        (car default)))))

;; KEY #f is the environment being expanded in; unloaded libraries are loaded.
(define (global-environment key)
  (let ([cur (expansion-env)])
    (if (or (not key) (equal? key (%env-key cur)))
      cur
      (resolve-env key #t #t))))

(define (env-define! env sym val)
  (let ([var (env-local-variable env sym)])
    (if var
      (variable-set! var val)
      (env-add! env sym (make-variable val)))))

;; Drops the import cache entry for SYM, which the local now shadows. Without ORIGIN
;; the variable is taken to be defined by ENV.
(define (env-add! env sym var . origin)
  (core-hash-put! (%env-locals env) sym var)
  (core-hash-put! (%env-origins env) sym
    (if (pair? origin) (car origin) (cons (%env-key env) sym)))
  (core-hash-remove! (%env-cache env) sym))

(define (env-remove! env sym)
  (core-hash-remove! (%env-locals env) sym)
  (core-hash-remove! (%env-origins env) sym)
  (core-hash-remove! (%env-cache env) sym))

(define (env-for-each proc env)
  (for-each (lambda (kv) (proc (car kv) (cdr kv)))
    (core-hash->list (%env-locals env))))

(define (env-imports env) (%env-imports env))

;; Skips interfaces already used or adding no new binding, so a later import cannot
;; silently shadow an earlier one.
(define (env-use-interfaces! env ifaces)
  (define (find-provider ifaces sym)
    (let scan ([rest ifaces])
      (cond
        [(null? rest) #f]
        [(env-local-variable (car rest) sym)]
        [else (scan (cdr rest))])))

  ;; Only the bindings PRIOR lacks; #f when IFACE contributes nothing new.
  (define (trim-against iface prior)
    (let ([trimmed #f]
          [overlapped? #f]
          [fresh? #t])
      (define (ensure-trimmed!)
        (or trimmed
          (let ([copy (make-env (%env-key iface) 'interface)])
            (%env-set-source! copy iface)
            (set! trimmed copy)
            copy)))
      (env-for-each
        (lambda (sym var)
          (let ([existing (find-provider prior sym)])
            (cond
              [(not existing)
                (set! fresh? #f)
                (env-add! (ensure-trimmed!) sym var (env-origin iface sym))]
              [(eq? existing var)
                (set! overlapped? #t)]
              [else
                (set! fresh? #f)
                (env-add! (ensure-trimmed!) sym var (env-origin iface sym))])))
        iface)
      (cond
        [fresh? #f]
        [overlapped? trimmed]
        [else iface])))

  (let* ([cur (%env-imports env)]
         [new (let collect ([in ifaces]
                            [accepted cur]
                            [accepted-explicit cur]
                            [out '()])
               (if (null? in)
                 (reverse out)
                 (let ([iface (car in)])
                   (if (or (memq iface accepted) (memq iface out))
                     (collect (cdr in) accepted accepted-explicit out)
                     (let ([trimmed (trim-against iface accepted-explicit)])
                       (if trimmed
                         (collect (cdr in)
                           (cons trimmed accepted)
                           (cons trimmed accepted-explicit)
                           (cons trimmed out))
                         (collect (cdr in) accepted accepted-explicit out)))))))])
    (%env-set-imports! env (append new cur))
    (core-hash-clear! (%env-cache env))))

;; Created on first use; an interface is its own public interface.
(define (env-public-interface env)
  (cond
    [(eq? (%env-kind env) 'interface) env]
    [(%env-public env)]
    [else
      (let ([public (make-env (%env-key env) 'interface)])
        (%env-set-public! env public)
        public)]))

;; A name is SYM or (internal . external). REPLACE? exports override used interfaces.
(define (env-export! env names . replace?)
  (let ([replace? (and (pair? replace?) (car replace?))])
    (for-each
      (lambda (name)
        (let* ([internal (if (pair? name) (car name) name)]
               [external (if (pair? name) (cdr name) name)]
               [var (env-ensure-local-variable! env internal)]
               [public (env-public-interface env)])
          (if replace?
            (core-hash-put! (%env-replacements public) external #t))
          (env-note-export! env external internal replace?)
          (env-add! public external var (env-origin env internal))))
      names)))

(define (env-replace! env names)
  (env-export! env names #t))

;; Names that are not local are exported as the variable they refer to.
(define (env-re-export! env names . replace?)
  (let ([replace? (and (pair? replace?) (car replace?))])
    (let ([public (env-public-interface env)])
      (for-each
        (lambda (name)
          (let* ([internal (if (pair? name) (car name) name)]
                 [external (if (pair? name) (cdr name) name)]
                 [var (env-variable env internal)])
            (cond
              [(not var)
                (env-export! env (list name) replace?)]
              [(eq? var (env-local-variable env internal))
                (env-export! env (list name) replace?)]
              [else
                (if replace?
                  (core-hash-put! (%env-replacements public) external #t))
                (env-note-export! env external internal replace? (%binding-kind var))
                (env-add! public external var (env-origin env internal))])))
        names))))

(define (env-replacements env) (%env-replacements env))

(define (env-generate-unique-id! . env)
  (let* ([e (if (null? env) (expansion-env) (car env))]
         [id (%env-unique-id e)])
    (%env-set-unique-id! e (+ id 1))
    id))

;; `<id>-<hash>-<n>`, HASH being `equal-hash` of ENV's key.
(define (env-gensym . args)
  (let* ([id (if (and (pair? args) (car args)) (car args) " mg")]
         [env (if (and (pair? args) (pair? (cdr args)))
                (cadr args)
                (expansion-env))]
         [hash (equal-hash (%env-key env))]
         [unique (env-generate-unique-id! env)])
    (string->symbol
      (string-append id "-" (number->string hash) "-" (number->string unique)))))

(define (env-and-imports env)
  (let lp ([in (list env)] [out '()])
    (cond
      [(null? in) (reverse out)]
      [(memq (car in) out) (lp (cdr in) out)]
      [else (lp (append (%env-imports (car in)) (cdr in))
              (cons (car in) out))])))

(define (env-registry) (registry-envs (current-library-registry)))

;; Libraries loaded from compiled code get an environment only when something expands against
;; them: key -> (meta . instance).
(define (lazy-envs) (registry-lazy-envs (current-library-registry)))


(define (lookup-env key)
  (or (core-hash-ref (env-registry) key #f)
    (env-force-lazy! key)))

;; Never builds a lazy environment.
(define (lookup-env-registered key)
  (core-hash-ref (env-registry) key #f))

(define (register-env! key env)
  (core-hash-put! (env-registry) key env)
  env)

;; Libraries every registry shares: `(capy)`, `(#%capy)`, the boot libraries, and the core
;; ones from boot/libraries.scm. They are immutable and cannot be loaded from a file.
(define (core-library-key? key)
  (and (pair? key)
    (or (memq (car key) '(boot |#%capy|))
      (equal? key '(capy))
      (member key '((core intrinsics) (core primitives) (core syntax-case))))
    #t))

;; Shares the parent's INHERIT?-accepted libraries (default `core-library-key?`), so they must
;; not be redefined later. Others load with RESOLVER; #f seals the registry.
(define (make-child-library-registry name parent resolver . maybe-inherit?)
  (let* ([inherit? (if (pair? maybe-inherit?) (car maybe-inherit?) core-library-key?)]
         [reg (make-library-registry name parent resolver)])
    (for-each
      (lambda (key)
        (if (and (inherit? key) (not (library-instance reg key)))
          (register-library-instance! reg key (library-instance parent key))))
      (registered-library-keys parent))
    (for-each
      (lambda (entry)
        (if (inherit? (car entry))
          (core-hash-put! (registry-envs reg) (car entry) (cdr entry))))
      (core-hash->alist (registry-envs parent)))
    (for-each
      (lambda (entry)
        (if (inherit? (car entry))
          (core-hash-put! (registry-lazy-envs reg) (car entry) (cdr entry))))
      (core-hash->alist (registry-lazy-envs parent)))
    reg))

;; there is none.
(define (ensure-env key)
  (or (lookup-env key)
    (register-env! key (make-env key 'library))))

;; Every library autoload goes through here.
(define (env-autoload! key)
  (if (not (env-registered-defined? key)) ($load-library-hook key)))

;; Called when `resolve-env-interface` finds no environment, to load the library; the
;; registry is consulted afterwards. #f disables autoloading.
(define env-autoload-hook
  (make-parameter env-autoload!))

;; An environment that exists only because something looked it up is not defined.
(define (env-defined? env)
  (or (%env-public env)
    (> (core-hash-size (%env-locals env)) 0)))

(define (env-for-key key)
  (let ([env (lookup-env key)])
    (if (not (and env (env-defined? env)))
      (let ([hook (env-autoload-hook)])
        (if hook (hook key))))
    (let ([env (ensure-env key)])
      env)))

;;; A package names libraries with its dependencies' prefixes (see "Library keys of packages"
;;; in linker.scm); the current view maps names to keys. With no view a name is its own key.

(define current-library-view (make-parameter #f))

;; It is an error when the view sees no such library.
(define (library-view-key name)
  (let ([view (current-library-view)])
    (or (linker-view-key view name)
      (error-without-irritants ($library-not-found-message-hook name)))))

;; The source file the linker chose for the library KEY, or #f.
(define (library-source-path key)
  (linker-find-library-file (linker-canonical-key key)))

;; SELECT lists symbols or (orig . seen); VERSION-REFERENCE is the import's R6RS reference,
;; checked against the library. KEY is canonicalized (see `linker-canonical-key`).
(define (resolve-env-interface key select hide prefix . version-reference)
  (let* ([key (linker-canonical-key key)]
         [env (env-for-key key)]
         [public (begin (env-note-dep! key) (%env-public env))]
         [renamer (if prefix
                    (lambda (sym) (symbol-append prefix sym))
                    (lambda (sym) sym))])
    (if (and public (pair? version-reference) (pair? (car version-reference)))
      (check-import-version! key (%env-version env) (car version-reference)))
    ;; The error returns, so an empty interface stands in for the missing library.
    (cond
      [(not public)
        (error-without-irritants ($library-not-found-message-hook key))
        (make-env key 'interface)]
      [(and (not select) (null? hide) (not prefix)) public]
      [else
      (let ([custom (make-env key 'interface)])
        (define (export-binding! src dst var)
          (if (not (memq src hide))
            (let ([renamed (renamer dst)])
              (if (core-hash-ref (%env-replacements public) src #f)
                (core-hash-put! (%env-replacements custom) renamed #t))
              (env-add! custom renamed var (env-origin public src)))))

        (for-each (lambda (binding)
                   (if (not (env-local-variable public binding))
                     (assertion-violation #f "no binding to hide in module" key binding)))
          hide)

        (cond
          [select
            (for-each (lambda (bspec)
                       (let* ([direct? (symbol? bspec)]
                              [orig (if direct? bspec (car bspec))]
                              [seen (if direct? bspec (cdr bspec))]
                              [var (env-local-variable public orig)])
                         (if (not var)
                           (assertion-violation 'unbound-variable
                             "no binding to select in module"
                             orig key))
                         (export-binding! orig seen var)))
              select)]
          [else
            (env-for-each (lambda (sym var)
                            (export-binding! sym sym var))
              public)])
        custom)])))

;;; Library decls: a library linklet's meta holds one, so the environment can be rebuilt
;;; without running the body (`fasl-read-directory`). Only the accessors know this layout.
;;;   #(#%library key version exports imports language replacements
;;;     source-hash interface-hash deps compiler-id knowns compile-deps)
;;;   key             list of symbols and integers
;;;   version         list of integers, maybe empty
;;;   exports         ((external internal kind) ...) by external name; kind: `variable` or `macro`
;;;   imports         ((mode . import-set) ...) in import order; mode: r7rs, r6rs or compat
;;;   language        execution mode of the declaration
;;;   replacements    external names of `(replace name ...)` exports, only as the library says
;;;   source-hash     of the whole source file, or #f
;;;   interface-hash  see `library-interface-hash`
;;;   deps            ((key . interface-hash) ...) of the imports at compile time
;;;   compiler-id     `%compiler-id`: bytecode/primitive format hash and capy version
;;;   knowns          ((internal . known) ...), known = (constant datum) | (procedure arity-mask)
;;;                   (bit N: takes N args; negative: any number from some N on) for variables
;;;                   defined once and never assigned. None of its own if it defines syntax;
;;;                   re-exports carry their origin's.
;;;   compile-deps    ((path . hash) ...) or (native-key . identity), sorted by path: includes,
;;;                   `c-include` headers, extensions. Hash #f: the file did not exist.
;;; A compiled library is recompiled when its compiler, source, a compile-dep, or an imported
;;; interface hash or known (importers fold knowns) changes; a body-only change elsewhere does not.
;;; Namespace linklet meta: `(#%namespace key . imports)`; boot linklet: `(#%boot key)`.

(define library-decl-length 13)

(define (make-library-decl key version exports imports language replacements
          source-hash interface-hash deps compiler-id knowns compile-deps)
  (vector '|#%library| key version exports imports language replacements
    source-hash interface-hash deps compiler-id knowns compile-deps))

(define (library-decl? x)
  (and (vector? x)
    (= (vector-length x) library-decl-length)
    (eq? (vector-ref x 0) '|#%library|)))

(define (library-decl-key decl) (vector-ref decl 1))
(define (library-decl-version decl) (vector-ref decl 2))
(define (library-decl-exports decl) (vector-ref decl 3))
(define (library-decl-imports decl) (vector-ref decl 4))
(define (library-decl-language decl) (vector-ref decl 5))
(define (library-decl-replacements decl) (vector-ref decl 6))
(define (library-decl-source-hash decl) (vector-ref decl 7))
(define (library-decl-interface-hash decl) (vector-ref decl 8))
(define (library-decl-deps decl) (vector-ref decl 9))
(define (library-decl-compiler-id decl) (vector-ref decl 10))
(define (library-decl-knowns decl) (vector-ref decl 11))
(define (library-decl-compile-deps decl) (vector-ref decl 12))

(define (export-entry-external entry) (car entry))
(define (export-entry-internal entry) (cadr entry))
(define (export-entry-kind entry) (caddr entry))

(define (env-begin-unit! env version)
  (%env-set-version! env version)
  (%env-set-language! env (if $execution-mode-hook ($execution-mode) 'compat))
  (%env-set-export-log! env '())
  (%env-set-import-log! env '())
  (%env-set-deps! env '())
  (core-hash-clear! (%env-macros env)))

(define (%binding-kind var)
  (if (and var (variable-bound? var) (macro? (variable-ref var)))
    'macro
    'variable))

;; KIND is given for re-exports (from the re-exported binding); for the library's own
;; definitions the decl takes the noted one (`env-note-macro!`).
(define (env-note-export! env public internal replace? . kind)
  (%env-set-export-log! env
    (cons (list public internal replace? (and (pair? kind) (car kind)))
      (%env-export-log env))))

;; Called for `define-syntax`, and again for a `define` of the name.
(define (env-note-macro! env internal)
  (core-hash-put! (%env-macros env) internal #t))

(define (env-note-variable! env internal)
  (core-hash-remove! (%env-macros env) internal))

(define (env-defines-macros? env)
  (> (core-hash-size (%env-macros env)) 0))

(define (env-record-import! env spec)
  (let ([entry (cons ($execution-mode) spec)])
    (%env-set-import-log! env (cons entry (%env-import-log env)))
    (%env-set-applied! env (cons entry (%env-applied env)))))

;; Oldest first.
(define (env-take-unit-imports! env)
  (let ([imports (let loop ([in (reverse (%env-import-log env))] [out '()])
                   (cond
                     [(null? in) (reverse out)]
                     [(member (car in) out) (loop (cdr in) out)]
                     [else (loop (cdr in) (cons (car in) out))]))])
    (%env-set-import-log! env '())
    imports))

(define (env-unit-imports? env)
  (pair? (%env-import-log env)))

;; Imports made earlier (`-c '(import ...)'`) belong to the user's unit; a compiled file must
;; not hold them, or it would depend on what was imported before it.
(define (call-with-own-imports env thunk)
  (if (and env (env? env))
    (let ([pending #f])
      (dynamic-wind
        (lambda ()
          (set! pending (%env-import-log env))
          (%env-set-import-log! env '()))
        thunk
        (lambda ()
          (%env-set-import-log! env pending))))
    (thunk)))

(define (env-export-internals env)
  (map cadr (%env-export-log env)))

;; `(external internal replace? kind)` in note order; the newest note of a name wins.
(define (env-export-entries env)
  (let ([seen (make-core-hash-eq)])
    ; newest first, so the first entry of a name stays
    (let loop ([log (%env-export-log env)] [out '()])
      (cond
        [(null? log) out]
        [(core-hash-ref seen (car (car log)) #f) (loop (cdr log) out)]
        [else
          (core-hash-put! seen (car (car log)) #t)
          (loop (cdr log) (cons (car log) out))]))))

;; Asks the imports, since an exported import also has a local in ENV. Runtime libraries yield
;; #f: their bindings depend on what the process loaded, and the decl must not. A trimmed
;; import is read as its source interface for the same reason.
(define (env-imported-origin env sym)
  (let scan ([imports (%env-imports env)])
    (and (pair? imports)
      (let* ([iface (or (%env-source (car imports)) (car imports))]
             [binding (and (not (core-library-key? (%env-key iface)))
                        (env-binding iface sym))])
        (if binding
          (let ([origin (cdr binding)])
            (and (not (equal? (car origin) (%env-key env))) origin))
          (scan (cdr imports)))))))

;; `(external internal kind origin)` sorted by external name, so the decl ignores spec order.
;; ORIGIN is #f for own definitions, else the re-export's `(key . name)`, part of the interface.
(define (env-library-exports env . defined)
  (define defined-set (and (pair? defined) (env-symbol-set (car defined))))
  (sort-by-string
    (map (lambda (entry)
          (list (car entry) (cadr entry)
            (or (cadddr entry)
              (if (core-hash-ref (%env-macros env) (cadr entry) #f) 'macro 'variable))
            (and defined-set
              (not (core-hash-ref defined-set (cadr entry) #f))
              (not (core-hash-ref (%env-macros env) (cadr entry) #f))
              (env-imported-origin env (cadr entry)))))
      (env-export-entries env))
    (lambda (entry) (symbol-key (car entry)))))

(define (env-library-replacements env)
  (sort-by-string
    (let loop ([es (env-export-entries env)] [out '()])
      (cond
        [(null? es) (reverse out)]
        [(caddr (car es)) (loop (cdr es) (cons (car (car es)) out))]
        [else (loop (cdr es) out)]))
    symbol-key))

;; Set before the file is read, so a file changed during compilation has the older hash
;; and is recompiled next time.
(define current-source-hash (make-parameter #f))

(define (call-with-source-hash hash source thunk)
  (let ([saved #f] [saved-deps '()] [saved-directory #f])
    (dynamic-wind
      (lambda ()
        (set! saved (current-source-hash))
        (set! saved-deps compile-dependencies)
        (set! saved-directory compile-dependency-directory)
        (set! compile-dependencies '())
        (set! compile-dependency-directory (source-directory source))
        (current-source-hash hash))
      thunk
      (lambda ()
        (set! compile-dependencies saved-deps)
        (set! compile-dependency-directory saved-directory)
        (current-source-hash saved)))))

(define (source-file-hash path) (%file-hash path))

;;; `c-include` writes generated libraries to `(compile-output-directory)`, one per package
;;; under `capy build`. Files read during expansion are compile dependencies of the decl; those
;;; under the source directory are recorded relative to it, so output is location independent.

(define (default-compile-output-directory)
  (let ([xdg (getenv "XDG_CACHE_HOME")] [home (getenv "HOME")])
    (cond
      [(and xdg (not (equal? xdg ""))) (string-append xdg "/capy/out")]
      [else (string-append (if (and home (not (equal? home ""))) home ".") "/.cache/capy/out")])))

(define compile-output-directory (make-parameter (default-compile-output-directory)))

(linker-set-output-directory-hook! (lambda () (compile-output-directory)))

;; Newest first, for the file being compiled.
(define compile-dependencies '())

;; Canonical, ending in `/`, or #f.
(define compile-dependency-directory #f)

;; Ends in `/`; #f when SOURCE is not a file.
(define (source-directory source)
  (and (string? source) (file-exists? source)
    (let ([directory (linker-path-directory (canonicalize-path-string source))])
      (and (not (string=? directory "")) directory))))

(define (compile-dependency-name path directory)
  (let ([n (and directory (string-length directory))])
    (if (and n (> (string-length path) n) (string=? (substring path 0 n) directory))
      (substring path n (string-length path))
      path)))

;; Relative names resolve against SOURCE's directory; #f when it has none.
(define (compile-dependency-file name source)
  (if (and (> (string-length name) 0) (char=? (string-ref name 0) #\/))
    name
    (let ([directory (source-directory source)])
      (and directory (string-append directory name)))))

;; Does nothing when no file is being compiled.
(define (note-compile-dependency! path)
  (if (and (string? path) (current-source-hash))
    (let* ([file (if (file-exists? path) (canonicalize-path-string path) path)]
           [name (compile-dependency-name file compile-dependency-directory)])
      (let loop ([deps compile-dependencies])
        (cond
          [(null? deps)
            (set! compile-dependencies (cons (cons name (%file-hash file)) compile-dependencies))]
          [(equal? (car (car deps)) name) #f]
          [else (loop (cdr deps))])))))

;; Registers a generated library with this process's loader under the current package; the
;; libmap lists it only once compiled, and a listed library keeps its entry.
(define (register-generated-library! name source)
  (linker-libmap-register-source! (library-view-key name)
    (if (file-exists? source) (canonicalize-path-string source) source)))

;; Records `(KEY . IDENTITY)` for an extension (`(#%native <package-id> <name>)`), treated like
;; a header read, not an imported library. Called by `load-native-extension` while compiling.
(define (note-native-dependency! key identity)
  (if (current-source-hash)
    (let loop ([deps compile-dependencies])
      (cond
        [(null? deps)
          (set! compile-dependencies (cons (cons key identity) compile-dependencies))]
        [(equal? (car (car deps)) key) #f]
        [else (loop (cdr deps))]))))

(linker-set-native-hook! note-native-dependency!)

(define (compile-dependency-sort-key dep)
  (let ([key (car dep)])
    (if (string? key)
      key
      (string-append "#native " (symbol->string (car (cdr key))) " " (symbol->string (car (cdr (cdr key))))))))

;; Also forgets them.
(define (take-compile-dependencies!)
  (let ([deps compile-dependencies])
    (set! compile-dependencies '())
    (sort-by-string deps compile-dependency-sort-key)))

(define (installed-native-identity key)
  (let ([entry (linker-native-entry key)])
    (and entry (car (cdr (cdr entry))))))

;; NATIVE-IDENTITY gives a key's current identity. Without SOURCE (library installed without
;; it) relative files are not checked, as the source hash is not.
(define (compile-dependencies-current?/native deps native-identity source)
  (let loop ([deps deps])
    (or (null? deps)
      (and (if (string? (car (car deps)))
            (let ([file (compile-dependency-file (car (car deps)) source)])
              (or (not file) (equal? (%file-hash file) (cdr (car deps)))))
            (equal? (native-identity (car (car deps))) (cdr (car deps))))
        (loop (cdr deps))))))

;; Uses the identities of the installed libmap.
(define (compile-dependencies-current? deps source)
  (compile-dependencies-current?/native deps installed-native-identity source))

;; Stable, calls KEY-OF once per item; a merge sort, since a library can export thousands.
(define (sort-by-string items key-of)
  ;; on equal keys the items of A come first
  (define (merge a b)
    (let loop ([a a] [b b] [out '()])
      (cond
        [(null? a) (append-reverse out b)]
        [(null? b) (append-reverse out a)]
        [(string<? (car (car b)) (car (car a))) (loop a (cdr b) (cons (car b) out))]
        [else (loop (cdr a) b (cons (car a) out))])))
  (define (append-reverse rev tail)
    (if (null? rev) tail (append-reverse (cdr rev) (cons (car rev) tail))))
  (define (merge-pairs runs)
    (cond
      [(null? runs) '()]
      [(null? (cdr runs)) runs]
      [else (cons (merge (car runs) (cadr runs)) (merge-pairs (cddr runs)))]))
  (let loop ([runs (map (lambda (item) (list (cons (key-of item) item))) items)])
    (cond
      [(null? runs) '()]
      [(null? (cdr runs)) (map cdr (car runs))]
      [else (loop (merge-pairs runs))])))

(define (env-symbol-set syms)
  (let ([table (make-core-hash-eq)])
    (for-each (lambda (sym) (core-hash-put! table sym #t)) syms)
    table))

(define (symbol-key sym) (symbol->string sym))

;; So the decl records the interface hash it was compiled against.
(define (env-note-dep! key)
  (let ([env (expansion-env)])
    (if (and (eq? (%env-kind env) 'library) (not (equal? key (%env-key env))))
      (%env-set-deps! env (cons key (%env-deps env))))))

;; Runtime libraries cannot be recompiled alone, so they are not hashed.
(define (hashed-dependency-key? key)
  (not (or (not (pair? key))
        (memq (car key) '(boot |#%capy|))
        (equal? key '(capy)))))

(define (library-decl-of key)
  (let ([env (lookup-env key)])
    (and env (%env-decl env))))

;; `((name . knowns) ...)` from each `(#%boot key knowns)` meta (see `boot-unit-knowns`).
(define %boot-knowns '())

(define (env-boot-knowns! name knowns)
  (if (pair? knowns)
    (set! %boot-knowns (cons (cons name knowns) %boot-knowns))))

(define (env-boot-knowns name)
  (let ([entry (assoc name %boot-knowns)])
    (if entry (cdr entry) '())))

;; Skips duplicates, SELF and libraries without a hash.
(define (library-dependency-hashes self keys)
  (let loop ([keys keys] [seen '()] [out '()])
    (cond
      [(null? keys) (reverse out)]
      [(or (member (car keys) seen) (equal? (car keys) self) (not (hashed-dependency-key? (car keys))))
        (loop (cdr keys) seen out)]
      [else
        (let* ([decl (library-decl-of (car keys))]
               [hash (and decl (library-decl-interface-hash decl))])
          (loop (cdr keys) (cons (car keys) seen)
            (if (string? hash) (cons (cons (car keys) hash) out) out)))])))

;; Covers what importers depend on: version, exports and kinds, replacements, re-export
;; origins, knowns. Macros may reference anything, so with syntax it also covers the source
;; hash (#f if none) and dependency hashes. Body-only changes otherwise leave it alone.
(define (library-interface-hash version exports replacements knowns
          defines-syntax? source-hash deps)
  (let* ([macro-export? (let loop ([es exports])
                          (and (pair? es) (or (eq? (caddr (car es)) 'macro) (loop (cdr es)))))]
         [syntax? (or defines-syntax? macro-export?)]
         [sorted-exports (sort-by-string
                          (map (lambda (e) (list (car e) (caddr e) (cadddr e))) exports)
                          (lambda (e) (symbol-key (car e))))])
    (if (and defines-syntax? (not source-hash))
      #f
      (%datum-hash
        (list 'interface 1
          version
          sorted-exports
          (sort-by-string replacements symbol-key)
          (sort-by-string knowns (lambda (k) (symbol-key (car k))))
          (and defines-syntax? source-hash)
          (and syntax?
            (sort-by-string deps (lambda (d) (%datum-hash (car d))))))))))

;; Re-exports get their origin's known (runtime variables: the procedure's arity), for tools
;; reading the decl. The compiler ignores them: references go to the origin.
(define (env-reexport-knowns env exports defined)
  (define defined-set (env-symbol-set defined))
  (define known-set (make-core-hash-eq))
  (let loop ([es exports] [out '()])
    (if (null? es)
      (reverse out)
      (let* ([entry (car es)]
             [internal (cadr entry)]
             [origin (cadddr entry)]
             [known
               (and (eq? (caddr entry) 'variable)
                 (not (core-hash-ref defined-set internal #f))
                 (let ([decl (and origin (library-decl-of (car origin)))])
                   (if decl
                     (let ([found (assq (cdr origin) (library-decl-knowns decl))])
                       (and found (cdr found)))
                     ;; no decl: the runtime's own variable, in ORIGIN's environment
                     (let* ([oenv (or (and origin (lookup-env (car origin))) env)]
                            [var (or (env-variable oenv (if origin (cdr origin) internal))
                                   (env-variable env internal))]
                            [value (and var (variable-bound? var) (variable-ref var))]
                            [mask (and (procedure? value) (procedure-arity-mask value))])
                       ;; -1 is omitted so the decl does not depend on the building compiler: the seed gives
                       ;; `case-lambda` -1, the Scheme compiler #f.
                       (and mask (not (eqv? mask -1)) (list 'procedure mask))))))])
        (loop (cdr es)
          (if (and known (not (core-hash-ref known-set internal #f)))
            (begin
              (core-hash-put! known-set internal #t)
              (cons (cons internal known) out))
            out))))))

;; IMPORT-KEYS are linklets the body refers to, counted as imports too; DEFINED are the
;; names it defines as variables.
;; The loader replaces this to tell compilation modes apart (`tracked-library?`, units.scm).
(define env-compiler-id-hook (lambda (key) (%compiler-id)))
(define (env-set-compiler-id-hook! hook) (set! env-compiler-id-hook hook))

(define (env-library-decl env knowns import-keys defined)
  (let* ([exports (env-library-exports env defined)]
         [replacements (env-library-replacements env)]
         [source-hash (current-source-hash)]
         [deps (library-dependency-hashes (%env-key env)
                (append (reverse (%env-deps env)) import-keys))]
         [knowns (append (if (env-defines-macros? env) '() knowns)
                   (env-reexport-knowns env exports defined))]
         [decl (make-library-decl
                (%env-key env)
                (%env-version env)
                exports
                (reverse (%env-import-log env))
                (%env-language env)
                replacements
                source-hash
                (library-interface-hash (%env-version env) exports replacements knowns
                  (env-defines-macros? env) source-hash deps)
                deps
                (env-compiler-id-hook (%env-key env))
                knowns
                (take-compile-dependencies!))])
    (%env-set-decl! env decl)
    decl))

;; Reads the directory header without running code; #f if unreadable, of another format,
;; or without a directory.
(define (fasl-library-decls path)
  (let ([directory (%fasl-directory path)])
    (and directory
      (let loop ([entries directory] [out '()])
        (if (null? entries)
          (reverse out)
          (let ([meta (and (list? (car entries)) (= (length (car entries)) 4)
                        (cadddr (car entries)))])
            (loop (cdr entries)
              (if (and (vector? meta) (> (vector-length meta) 0)
                   (eq? (vector-ref meta 0) '|#%library|))
                (cons meta out)
                out))))))))

;; Hashes source, compiler id and imported interface hashes. A `.wpo` with another id than
;; its compiled file is ignored (see `wpo-linklets` in eval.scm).
(define (library-compile-id decls)
  (%datum-hash
    (list 'compile 1
      (map (lambda (decl)
            (list (library-decl-key decl) (library-decl-source-hash decl)
              (library-decl-compiler-id decl) (library-decl-deps decl)))
        decls))))

(define (find-library-decl decls key)
  (let loop ([decls decls])
    (cond
      [(null? decls) #f]
      [(and (library-decl? (car decls)) (equal? (library-decl-key (car decls)) key)) (car decls)]
      [else (loop (cdr decls))])))

;; Stale if unreadable or compiler, source, compile-dep or imported interface hash differ;
;; files without a library compare mtimes. RESOLVER maps a key to a current compiled file's
;; path (compiling if needed) or #f.
(define (fasl-needs-recompile? fasl-path source-path resolver)
  (let ([decls (fasl-library-decls fasl-path)])
    (cond
      [(not decls) #t]
      [(null? decls) (%file-newer? source-path fasl-path)]
      [else
        (let ([source-hash (source-file-hash source-path)])
          (or (not source-hash)
            (let loop ([ds decls])
              (cond
                [(null? ds) #f]
                [(not (library-decl? (car ds))) #t]
                [(not (equal? (library-decl-compiler-id (car ds))
                        (env-compiler-id-hook (library-decl-key (car ds)))))
                  #t]
                [(not (equal? (library-decl-source-hash (car ds)) source-hash)) #t]
                [(not (compile-dependencies-current? (library-decl-compile-deps (car ds)) source-path)) #t]
                [(library-dependencies-changed? (car ds) decls resolver) #t]
                [else (loop (cdr ds))]))))])))

;; Libraries the same file defines are compiled together with it.
(define (library-dependencies-changed? decl decls resolver)
  (let loop ([deps (library-decl-deps decl)])
    (cond
      [(null? deps) #f]
      [(find-library-decl decls (car (car deps))) (loop (cdr deps))]
      [else
        (let* ([path (resolver (car (car deps)))]
               [current (and path (fasl-library-decls path))]
               [dep-decl (and current (find-library-decl current (car (car deps))))])
          (if (and dep-decl
               (library-decl-interface-hash dep-decl)
               (equal? (library-decl-interface-hash dep-decl) (cdr (car deps))))
            (loop (cdr deps))
            #t))])))

(define (namespace-meta env)
  (cons '|#%namespace| (cons (env-key env) (env-take-unit-imports! env))))

;;; R6RS 7.1 version references on imports. A list of sub-version references matches the
;;; leading sub-versions; the rest of the version is ignored.

(define (sub-version-reference-matches? ref v)
  (cond
    [(exact-integer? ref) (= ref v)]
    [(and (pair? ref) (list? ref))
      (case (car ref)
        [(>=) (and (= (length ref) 2) (>= v (cadr ref)))]
        [(<=) (and (= (length ref) 2) (<= v (cadr ref)))]
        [(and) (let loop ([r (cdr ref)])
                 (or (null? r) (and (sub-version-reference-matches? (car r) v) (loop (cdr r)))))]
        [(or) (let loop ([r (cdr ref)])
                (and (pair? r) (or (sub-version-reference-matches? (car r) v) (loop (cdr r)))))]
        [(not) (and (= (length ref) 2) (not (sub-version-reference-matches? (cadr ref) v)))]
        [else (assertion-violation 'import "invalid sub-version reference" ref)])]
    [else (assertion-violation 'import "invalid sub-version reference" ref)]))

(define (version-reference-matches? ref version)
  (cond
    [(null? ref) #t]
    [(not (list? ref)) (assertion-violation 'import "invalid version reference" ref)]
    [(memq (car ref) '(and or not))
      (case (car ref)
        [(and) (let loop ([r (cdr ref)])
                 (or (null? r) (and (version-reference-matches? (car r) version) (loop (cdr r)))))]
        [(or) (let loop ([r (cdr ref)])
                (and (pair? r) (or (version-reference-matches? (car r) version) (loop (cdr r)))))]
        [else (and (= (length ref) 2) (not (version-reference-matches? (cadr ref) version)))])]
    [else
      (let loop ([r ref] [v version])
        (cond
          [(null? r) #t]
          [(null? v) #f]
          [else (and (sub-version-reference-matches? (car r) (car v)) (loop (cdr r) (cdr v)))]))]))

(define (check-import-version! key version ref)
  (if (not (version-reference-matches? ref version))
    (assertion-violation 'import
      "the version of the library does not satisfy the version reference of the import"
      key version ref)))

(define (env-version env) (%env-version env))

(define (library-version key)
  (%env-version (env-for-key (linker-canonical-key key))))

;; For the expander when collecting errors: it reports a mismatch but keeps the import.
(define (check-library-version! key ref)
  (let ([key (linker-canonical-key key)])
    (check-import-version! key (%env-version (env-for-key key)) ref)))

;; A library's imports resolve in its own package's view, not the importer's. Plain-key
;; toolchain libraries use none; namespaces and programs keep the current view.
(define (call-with-library-view env thunk)
  (let* ([key (%env-key env)]
         [view (cond
                 [(linker-package-key? key)
                   (or (linker-libmap-view (linker-key-package key)) (current-library-view))]
                 [(and (eq? (%env-kind env) 'library)
                       (not (and (pair? key) (eq? (car key) '%program))))
                   #f]
                 [else (current-library-view)])])
    (if (eq? view (current-library-view))
      (thunk)
      (let ([saved (current-library-view)])
        (dynamic-wind
          (lambda () (current-library-view view))
          thunk
          (lambda () (current-library-view saved)))))))

(define (env-apply-import-entry! env entry)
  (let ([saved ($execution-mode)]
        [mode (car entry)])
    (define (use)
      (call-with-library-view env
        (lambda ()
          (call-with-expansion-env env
            (lambda ()
              (env-use-interfaces! env (list ($resolve-r6rs-interface-hook (cdr entry)))))))))
    (if (eq? mode saved)
      (use)
      (dynamic-wind
        (lambda () ($execution-mode mode))
        use
        (lambda () ($execution-mode saved))))))

(define (env-add-pending-imports! env entries)
  (for-each
    (lambda (entry)
      (if (not (or (member entry (%env-applied env))
                (member entry (%env-pending env))))
        (%env-set-pending! env (append (%env-pending env) (list entry)))))
    entries))

(define (env-force-pending-imports! env)
  (let ([entries (%env-pending env)])
    (%env-set-pending! env '())
    (for-each
      (lambda (entry)
        (env-apply-import-entry! env entry)
        (%env-set-applied! env (cons entry (%env-applied env))))
      entries)))

(define (env-register-lazy! key meta inst)
  (core-hash-put! (lazy-envs) key (cons meta inst)))

(define (env-lazy-pending? key)
  (and (core-hash-ref (lazy-envs) key #f) #t))

(define (env-force-lazy! key)
  (let ([entry (core-hash-ref (lazy-envs) key #f)])
    (and entry
      (begin
        (core-hash-remove! (lazy-envs) key)
        (env-fill-from-meta! (register-env! key (make-env key 'library))
          (car entry) (cdr entry))))))

;; Binds the instance's variables (or the listed ones), replays imports and publishes the
;; export table, the only public part.
(define (env-fill-from-meta! env decl inst . maybe-syms)
  (let ([public (env-public-interface env)])
    (env-begin-unit! env (library-decl-version decl))
    (%env-set-decl! env decl)
    (%env-set-language! env (library-decl-language decl))
    (for-each
      (lambda (entry)
        (if (eq? (export-entry-kind entry) 'macro)
          (env-note-macro! env (export-entry-internal entry))))
      (library-decl-exports decl))
    (for-each
      (lambda (sym) (env-add! env sym (instance-variable inst sym)))
      (if (pair? maybe-syms) (car maybe-syms) (instance-symbols inst)))
    (for-each
      (lambda (entry) (env-apply-import-entry! env entry))
      (library-decl-imports decl))
    (env-refresh-exports! env decl)
    env))

;; Rebinds the public interface to the current variables of ENV.
(define (env-refresh-exports! env decl)
  (let ([public (env-public-interface env)]
        [replacements (library-decl-replacements decl)])
    (for-each
      (lambda (entry)
        (let ([var (env-variable env (export-entry-internal entry))])
          (if var
            (begin
              (if (memq (export-entry-external entry) replacements)
                (core-hash-put! (%env-replacements public) (export-entry-external entry) #t))
              (env-add! public (export-entry-external entry) var
                (env-origin env (export-entry-internal entry)))))))
      (library-decl-exports decl))))

(define (env-registered-defined? key)
  (or (env-lazy-pending? key)
    (let ([env (lookup-env-registered key)])
      (and env (env-defined? env)))))

;; Runs before the body: an environment psyntax built gets the instance's variables, else it
;; is built on demand. Returns the body's environment or #f.
(define (env-library-instantiated! meta inst exports)
  (let* ([key (library-decl-key meta)]
         [env (lookup-env-registered key)])
    (cond
      [(and env (env-defined? env))
        (env-mirror-exports! env inst exports)
        (env-refresh-exports! env meta)
        (%env-set-decl! env meta)
        env]
      [env
        (env-fill-from-meta! env meta inst)
        env]
      [else
        (env-register-lazy! key meta inst)
        #f])))

;;; `reload` (core reload) changes the instance and environment in place, since importers
;;; hold them.

;; Does not build a lazy environment.
(define (library-registered-decl key)
  (let ([env (lookup-env-registered key)])
    (if env
      (%env-decl env)
      (let ([entry (core-hash-ref (lazy-envs) key #f)])
        (and entry (library-decl? (car entry)) (car entry))))))

(define (%table-restore! table entries)
  (core-hash-clear! table)
  (for-each (lambda (kv) (core-hash-put! table (car kv) (cdr kv))) entries))

(define (%env-tables env)
  (list (%env-locals env) (%env-origins env) (%env-cache env) (%env-macros env)
    (%env-replacements env)))

;; Returns a thunk that restores the state.
(define (env-snapshot env)
  (let* ([envs (if (%env-public env) (list env (%env-public env)) (list env))]
         [tables (apply append (map %env-tables envs))]
         [contents (map core-hash->list tables)]
         [imports (%env-raw-imports env)]
         [pending (%env-pending env)]
         [applied (%env-applied env)]
         [version (%env-version env)]
         [language (%env-language env)]
         [export-log (%env-export-log env)]
         [import-log (%env-import-log env)]
         [deps (%env-deps env)]
         [decl (%env-decl env)])
    (lambda ()
      (for-each %table-restore! tables contents)
      (%env-set-imports! env imports)
      (%env-set-pending! env pending)
      (%env-set-applied! env applied)
      (%env-set-version! env version)
      (%env-set-language! env language)
      (%env-set-export-log! env export-log)
      (%env-set-import-log! env import-log)
      (%env-set-deps! env deps)
      (%env-set-decl! env decl))))

;; Forgets what the old body bound or imported.
(define (env-reload-library! env meta inst exports)
  (for-each core-hash-clear! (%env-tables env))
  (let ([public (%env-public env)])
    (if public
      (for-each core-hash-clear! (%env-tables public))))
  (%env-set-imports! env '())
  (%env-set-pending! env '())
  (%env-set-applied! env '())
  (env-fill-from-meta! env meta inst exports))

(define (env-clear-import-caches!)
  (for-each
    (lambda (entry) (core-hash-clear! (%env-cache (cdr entry))))
    (core-hash->alist (env-registry))))

;; Autoloads; creates the environment even when the library cannot be found.
(define (resolve-env key . _)
  (let ([env (lookup-env key)])
    (if (and env (env-defined? env))
      env
      (begin
        (env-autoload! key)
        (ensure-env key)))))

(define the-core-env
  (let ([env (ensure-env '(capy))]
        [prims (library-instance (current-library-registry) '(|#%capy|))])
    (for-each
      (lambda (sym)
        (env-add! env sym (instance-variable prims sym) (cons (instance-name prims) sym)))
      (instance-symbols prims))
    ; The public interface of `(capy)` is the core itself: it shares the tables.
    (let ([iface (%make-env '(capy) 'interface (%env-locals env) '() (make-core-hash-eq) #f
                   (make-core-hash-eq) 0 #f #f '() '() (%env-origins env) #f
                   '() 'compat '() '() (make-core-hash-eq) '() #f #f)])
      (%env-set-public! env iface))
    env))

;; PURE? leaves the core out of the imports (`define-pure-module`).
(define (define-env* name . args)
  (let* ([pure? (and (pair? args) (car args))]
         [version (if (and (pair? args) (pair? (cdr args))) (cadr args) '())]
         [env (ensure-env name)])
    (env-begin-unit! env version)
    (env-public-interface env)
    (if pure?
      (env-remove-import! env the-core-env)
      (if (not (or (eq? env the-core-env) (memq the-core-env (%env-imports env))))
        (%env-set-imports! env (append (%env-imports env) (list the-core-env)))))
    (core-hash-clear! (%env-cache env))
    env))

(define (env-remove-import! env iface)
  (%env-set-imports! env
    (let keep ([imports (%env-imports env)])
      (cond
        [(null? imports) '()]
        [(eq? (car imports) iface) (keep (cdr imports))]
        [else (cons (car imports) (keep (cdr imports)))])))
  (core-hash-clear! (%env-cache env)))


(define (env-mirror-exports! env inst exports)
  (for-each
    (lambda (sym)
      (env-add! env sym
        (or (instance-variable inst sym)
          (instance-ensure-variable! inst sym))
        (cons (instance-name inst) sym)))
    exports))

(linker-install-environments! error
  current-library-registry current-expansion-env expansion-env current-namespace
  ensure-env env-instance env-library-instantiated! env-mirror-exports!
  env-add-pending-imports! library-decl? env-boot-knowns! the-core-env)
