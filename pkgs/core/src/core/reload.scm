;;; Hot reloading: redefines loaded libraries whose sources changed, in the running program.
;;;
;;; `(reload)` finds the libraries whose source (or a file their expansion read) differs from
;;; what they were compiled from, and every library that depends on one of them. It then works
;;; in two steps:
;;;
;;;   prepare  compiles all of them in a staging registry, which shares the libraries that
;;;            stay as they are. An error here leaves the program as it was. The staging
;;;            registry runs the body of a library only when it exports macros (or a library
;;;            that does imports it), since expanding its importers needs them.
;;;   commit   runs the new bodies in dependency order, each in the instance the library has,
;;;            so that whoever holds a variable of the library sees the new value. When a body
;;;            raises, the libraries committed so far are put back.
;;;
;;; Every definition of a reloaded library is evaluated again, except the ones made with
;;; `define-persistent`. A record type keeps its identity while its definition is the same.
;;; When the definition changed, the live records of the old type are replaced by records of
;;; the new one, with the values of the fields both have (see `set-record-migration!`).
;;;
;;; Generics and classes are not state either. A generic keeps its identity, and with it the
;;; methods that code outside the reload added, while its definition is the same. A class is
;;; redefined in place. The methods a library added the last time and not this one are removed.

(library (core reload)
  (export reload reloading? reload-staging? define-persistent add-reload-hook!
    set-record-migration! reload-watched-files reload-stale?
    call-redefining-program-records finish-program-records!)

  (import (capy) (core control) (core exceptions) (core lists) (core parameters) (core records))

  (define reloading? (make-parameter #f))
  (define reload-staging? (make-parameter #f))

  ;; `linker-reinstantiate!`, which leaves the expansion environment of the caller in place
  ;; also when the body it runs raises.
  (define (reinstantiate! linklet prepare)
    (let ([env (linker-current-expansion-env)])
      (dynamic-wind
        (lambda () #f)
        (lambda () (linker-reinstantiate! linklet prepare))
        (lambda () (linker-current-expansion-env env)))))

  ;;; Persistent definitions

  ;; (library . name) -> a thunk of the current value of the variable
  (define persistent-values (make-core-hash-equal))

  ;; The key of the library whose body is running, or #f.
  (define (current-library-key)
    (let ([keys (linker-requiring)])
      (and (pair? keys) (car keys))))

  (define (%persistent-value name thunk)
    (let ([getter (core-hash-ref persistent-values (cons (current-library-key) name) #f)])
      (if getter (getter) (thunk))))

  (define (%persistent-register! name getter)
    ; The variables of a staging registry are thrown away with it.
    (unless (reload-staging?)
      (core-hash-put! persistent-values (cons (current-library-key) name) getter)))

  ;; `(define-persistent name expr)` defines NAME as the value of EXPR the first time, and as
  ;; the value NAME has whenever the definition is evaluated again.
  (define-syntax define-persistent
    (syntax-rules ()
      [(_ name expr)
        (begin
          (define name (%persistent-value 'name (lambda () expr)))
          (define registered (%persistent-register! 'name (lambda () name))))]))

  ;;; What is loaded

  ;; The source file of the library KEY, or #f when the library cannot be reloaded because it
  ;; is part of the runtime, comes from the libmap and is not watched, is a program, or has an
  ;; unknown source.
  (define (reloadable-source key)
    (and (pair? key)
      (not (core-library-key? key))
      (not (eq? (car key) '%program))
      (not (linker-libmap-pinned? key))
      (let ([found (try-load-thunk-in-vicinity (linker-library-source key) #t)])
        (and (pair? found) (list-ref found 1)))))

  ;; ((key . decl) ...) for the libraries of the current registry that have a decl
  (define (loaded-libraries)
    (let loop ([keys (registered-library-keys (current-library-registry))] [out '()])
      (if (null? keys)
        out
        (let ([decl (library-registered-decl (car keys))])
          (loop (cdr keys) (if decl (cons (cons (car keys) decl) out) out))))))

  (define (changed? decl source)
    (not (and (equal? (source-file-hash source) (library-decl-source-hash decl))
           (compile-dependencies-current? (library-decl-compile-deps decl) source))))

  ;; The keys ROOTS and those of every library of LIBRARIES that depends on one of them.
  (define (with-dependents roots libraries)
    (let loop ([found roots])
      (let ([more (filter
                    (lambda (entry)
                      (and (not (member (car entry) found))
                        (exists (lambda (dep) (member (car dep) found))
                          (library-decl-deps (cdr entry)))))
                    libraries)])
        (if (null? more)
          found
          (loop (append found (map car more)))))))

  (define (dedupe keys)
    (let loop ([keys keys] [out '()])
      (cond
        [(null? keys) (reverse out)]
        [(member (car keys) out) (loop (cdr keys) out)]
        [else (loop (cdr keys) (cons (car keys) out))])))

  ;; The keys to reload: the libraries that changed and the ones named by FORCED, with
  ;; their dependents.
  (define (reload-set forced)
    (let* ([libraries (loaded-libraries)]
           [changed (filter
                      (lambda (entry)
                        (let ([source (reloadable-source (car entry))])
                          (and source (changed? (cdr entry) source))))
                      libraries)])
      (for-each
        (lambda (key)
          (unless (reloadable-source key)
            (assertion-violation 'reload "the library cannot be reloaded" key)))
        forced)
      (let ([keys (with-dependents (append forced (map car changed)) libraries)])
        (for-each
          (lambda (key)
            (unless (reloadable-source key)
              (assertion-violation 'reload
                "a library that depends on a changed one cannot be reloaded" key)))
          keys)
        (dedupe keys))))

  ;;; Compiled files

  ;; The `(name imports exports meta)` entry of the library KEY in the compiled file PATH.
  (define (fasl-entry path key)
    (or (assoc key (%fasl-directory path))
      (assertion-violation 'reload "the library is no longer in its file" key)))

  (define (entry-import-keys entry) (map car (cadr entry)))
  (define (entry-exports entry) (caddr entry))
  (define (entry-decl entry) (cadddr entry))

  ;; The linklet of the library KEY in the compiled file PATH, which is loaded but not run.
  (define (fasl-linklet path key)
    (receive vals ((load-thunk-in-vicinity path #t))
      (let* ([unit (car vals)]
             [linklets (if (linklet-directory? unit)
                         (linklet-directory->list unit)
                         (list unit))])
        (or (find (lambda (lk) (equal? (linklet-name lk) key)) linklets)
          (assertion-violation 'reload "the library is no longer in its file" key)))))

  ;;; Prepare

  (define (exports-macro? decl)
    (exists (lambda (export) (eq? (caddr export) 'macro)) (library-decl-exports decl)))

  ;; Compiles the libraries KEYS in a new staging registry, and returns ((key . path) ...) of
  ;; their compiled files.
  (define (prepare keys)
    (let ([live (current-library-registry)]
          [staged (make-core-hash-equal)]
          [ran (make-core-hash-equal)])
      ;; Compiles KEY and declares it in the staging registry. Its variables are unbound.
      (define (stage! key)
        (or (core-hash-ref staged key #f)
          (let ([path (or (library-fasl-resolver key)
                        (assertion-violation 'reload "the library has no source" key))])
            ; compiling it left the environment the expander built, which has no instance
            (core-hash-remove! (registry-envs (current-library-registry)) key)
            (let* ([entry (fasl-entry path key)]
                   [reg (current-library-registry)]
                   [inst (make-linklet-instance key #f)])
              (for-each (lambda (sym) (instance-ensure-variable! inst sym)) (entry-exports entry))
              (register-library-instance! reg key inst)
              (env-library-instantiated! (entry-decl entry) inst (entry-exports entry))
              (core-hash-put! staged key path)
              (when (exports-macro? (entry-decl entry))
                (run! key))
              path))))
      ;; Runs the body of KEY in the staging registry, after the ones it imports.
      (define (run! key)
        (unless (core-hash-ref ran key #f)
          (core-hash-put! ran key #t)
          (let ([path (stage! key)])
            (for-each
              (lambda (import) (when (member import keys) (run! import)))
              (entry-import-keys (fasl-entry path key)))
            (reinstantiate! (fasl-linklet path key)
              (lambda (inst exports meta)
                (let ([env (ensure-env key)])
                  (env-reload-library! env meta inst exports)
                  env))))))
      (define (resolve key)
        (if (member key keys)
          (stage! key)
          (default-library-resolver key)))
      (let* ([staging (make-child-library-registry '(%reload) live resolve
                        (lambda (key) (not (member key keys))))]
             ; library files are compiled in a namespace, which needs the syntax of `(capy)`
             [ns (make-namespace #f '((capy)) staging)])
        (parameterize ([reload-staging? #t]
                       [reloading? #t]
                       [staged-generics (make-core-hash-eq)])
          (call-with-current-namespace ns
            (lambda ()
              (call-with-expansion-errors 'raise #f
                (lambda ()
                  (for-each stage! keys))))))
        (map (lambda (key) (cons key (core-hash-ref staged key #f))) keys))))

  ;;; Record types
  ;;;
  ;;; A type is not state: a definition that did not change keeps the type the library had, so
  ;;; that the records the program holds stay what they were. A definition that did change
  ;;; makes a new type, and the records of the old one are migrated to it.

  ;; Optimized code compiled from now on allows for its records being replaced.
  (%record-migration-enable!)

  ;; library key -> the types its body defined the last time it ran
  (define library-record-types (make-core-hash-equal))

  ;; #f, or #(key old new) while definitions are evaluated again, those of the body of the
  ;; library KEY, or with KEY #f those of the script: OLD are the types they made last time,
  ;; NEW collects the ones they make now, the latest first.
  (define redefining (make-parameter #f))

  ;; `((uid . type) ...)`: the nongenerative types whose uid this reload gave away, so that a
  ;; type of another layout could be declared with it.
  (define freed-uids '())

  (define (record-variable? sym)
    (let ([s (symbol->string sym)])
      (and (> (string-length s) 9) (string=? (substring s 0 9) "%rec rtd "))))

  ;; The types of the variables of INST, for a library that was not reloaded before.
  (define (instance-record-types inst)
    (let loop ([syms (instance-symbols inst)] [out '()])
      (cond
        [(null? syms) out]
        [(and (record-variable? (car syms))
              (variable-bound? (instance-variable inst (car syms))))
          (loop (cdr syms) (cons (variable-ref (instance-variable inst (car syms))) out))]
        [else (loop (cdr syms) out)])))

  (define (same-definition? rtd parent uid made-up-uid? sealed opaque fields)
    (and (eq? (record-type-parent rtd) parent)
      (if made-up-uid?
        ; it names the place of the definition, which edits move
        (not (record-type-generative? rtd))
        (eq? (record-type-uid rtd) uid))
      (eq? (record-type-sealed? rtd) (and sealed #t))
      (eq? (record-type-opaque? rtd)
        (and (or opaque (and parent (record-type-opaque? parent))) #t))
      (let ([names (record-type-field-names rtd)])
        (and (= (vector-length names) (vector-length fields))
          (let loop ([i 0])
            (or (= i (vector-length fields))
              (let ([field (vector-ref fields i)])
                (and (eq? (vector-ref names i) (cadr field))
                  (eq? (record-field-mutable? rtd i) (eq? (car field) 'mutable))
                  (loop (+ i 1))))))))))

  (define (resolve-record-type name parent uid made-up-uid? sealed opaque fields)
    (let ([state (redefining)])
      (cond
        ; the types of a staging registry are thrown away, and must not claim a uid
        [(reload-staging?)
          (and uid (make-record-type-descriptor name parent #f sealed opaque fields))]
        [(and state (equal? (vector-ref state 0) (current-library-key)))
          (let* ([old (find (lambda (rtd)
                              (and (eq? (record-type-name rtd) name)
                                ; one definition evaluated twice makes two types
                                (not (memq rtd (vector-ref state 2)))
                                (same-definition? rtd parent uid made-up-uid? sealed opaque
                                  fields)))
                        (vector-ref state 1))]
                 [rtd (or old
                        (begin
                          (free-uid! uid (vector-ref state 1))
                          (make-record-type-descriptor name parent uid sealed opaque fields)))])
            (vector-set! state 2 (cons rtd (vector-ref state 2)))
            rtd)]
        [else #f])))

  (define (free-uid! uid old)
    (when uid
      (let ([owner (find (lambda (rtd) (eq? (record-type-uid rtd) uid)) old)])
        (when owner
          (set! freed-uids (cons (cons uid owner) freed-uids))
          (%record-type-set-uid-owner! uid #f)))))

  (define (restore-uids!)
    (for-each
      (lambda (entry) (%record-type-set-uid-owner! (car entry) (cdr entry)))
      freed-uids)
    (set! freed-uids '()))

  (%set-record-type-resolver! resolve-record-type)

  ;;; Migration

  ;; owner -> `((name . proc) ...)`, what `set-record-migration!` was given. The owner is the
  ;; key of the library whose body called it, `(%script)` for the definitions of the script,
  ;; and `()` for any other caller. What a library or the script registered is forgotten when
  ;; it is evaluated again.
  (define migrations (make-core-hash-equal))

  (define script-owner '(%script))

  (define (registration-owner)
    (or (current-library-key)
      (let ([state (redefining)])
        (if (and state (not (vector-ref state 0))) script-owner '()))))

  ;; Has PROC give values to the fields a reload adds to the records of the type NAME. PROC is
  ;; called for each record of the type and of its descendants, with a procedure that returns
  ;; the value the record had in the field whose name it is given. It returns
  ;; `((field . value) ...)` for the new fields. The ones it leaves out are #f. A procedure registered by the body of a library or by the
  ;; script applies to its types; one registered elsewhere applies to those that have none of
  ;; their own. PROC #f removes it.
  (define (set-record-migration! name proc)
    (unless (symbol? name)
      (assertion-violation 'set-record-migration! "expected the name of a record type" name))
    (unless (or (not proc) (procedure? proc))
      (assertion-violation 'set-record-migration! "expected a procedure or #f" proc))
    (unless (reload-staging?)
      (let* ([owner (registration-owner)]
             [others (filter (lambda (entry) (not (eq? (car entry) name)))
                       (core-hash-ref migrations owner '()))])
        (core-hash-put! migrations owner (cons (cons name proc) others)))))

  ;; The procedure that migrates the records of the type NAME of the library KEY, or of the
  ;; script when KEY is #f.
  (define (migration-for key name)
    (define (registered-by owner)
      (let ([entry (assq name (core-hash-ref migrations owner '()))])
        (and entry (cdr entry))))
    (or (registered-by (or key script-owner))
      (registered-by '())))

  ;; `((key old . new) ...)` for the types of OLD that are not in NEW and have a successor: a
  ;; type of NEW, not in OLD, of the same name. Types of one name are paired in order.
  (define (replaced-types key old new)
    (let loop ([new (filter (lambda (rtd) (not (memq rtd old))) new)]
               [old (filter (lambda (rtd) (not (memq rtd new))) old)]
               [out '()])
      (if (null? new)
        (reverse out)
        (let ([before (find (lambda (rtd)
                              (eq? (record-type-name rtd) (record-type-name (car new))))
                        old)])
          (if before
            (loop (cdr new) (remq before old) (cons (cons key (cons before (car new))) out))
            (loop (cdr new) old out))))))

  ;; The names of the fields of the records of RTD, those of its parents first.
  (define (all-field-names rtd)
    (if rtd
      (append (all-field-names (record-type-parent rtd))
        (vector->list (record-type-field-names rtd)))
      '()))

  ;; The index in the tuple of a record of RTD of its field NAME, or #f. A type's own field
  ;; hides the one of that name of a parent.
  (define (field-index rtd name)
    (let loop ([names (all-field-names rtd)] [index 1] [found #f])
      (if (null? names)
        found
        (loop (cdr names) (+ index 1) (if (eq? (car names) name) index found)))))

  (define (warn . parts)
    (let ([port (current-error-port)])
      (display ";; reload: " port)
      (for-each (lambda (part) (display part port)) parts)
      (newline port)
      (flush-output-port port)))

  ;; Says which fields PAIR adds to its type itself that no procedure gives a value.
  (define (warn-unfilled pair)
    (let* ([new (cddr pair)]
           [before (all-field-names (cadr pair))]
           [added (filter (lambda (name) (not (memq name before)))
                    (vector->list (record-type-field-names new)))])
      (unless (null? added)
        (warn "the fields " added " of the records of " (record-type-name new)
          " are #f, see set-record-migration!"))))

  ;; RTD and its parents, the root first.
  (define (lineage rtd)
    (if rtd
      (append (lineage (record-type-parent rtd)) (list rtd))
      '()))

  ;; Gives REPLACEMENT the values HOOK computes from RECORD, reading the fields the type OLD
  ;; had. NEW is the type of the replacement.
  (define (fill! hook record replacement old new)
    (define (value-of name)
      (let ([index (field-index old name)])
        (unless index
          (assertion-violation 'set-record-migration! "the record had no such field" name))
        (tuple-ref record index)))
    (for-each
      (lambda (entry)
        (unless (%record-migration-set! record replacement (car entry) (cdr entry))
          (assertion-violation 'set-record-migration! "not a new field of the record type"
            (record-type-name new) (car entry))))
      (hook value-of)))

  ;; Replaces the live records of the old types of PAIRS, `((key old . new) ...)`, by records
  ;; of the new ones. Raises, with the records as they were, when that cannot be done.
  ;;
  ;; Code that runs while this does can still make records of an old type. Those made between
  ;; the two pauses of a round are replaced by a further one. Code that goes on using an old
  ;; constructor after the last round makes records that keep the old type; a program that
  ;; reloads at a `reload-point` has none running in the reloading thread.
  (define (migrate-records! pairs)
    (let ([pairs (filter
                   (lambda (pair)
                     (or (%record-migratable? (cadr pair))
                       (begin
                         (warn "the records of " (record-type-name (cadr pair))
                           " keep their old type: code optimized before reloading was enabled"
                           " relies on it")
                         #f)))
                   pairs)])
      (unless (null? pairs)
        (let ([warned (list '())])
          (migrate-round! pairs warned)
          ; the records are replaced by now, so a failure here cannot undo the reload
          (guard (c [else
                      (warn "some records made during the reload keep their old type")])
            (let loop ([rounds 3])
              (when (and (> rounds 0) (> (migrate-round! pairs warned) 0))
                (loop (- rounds 1)))))))))

  ;; Replaces the records of the old types of PAIRS that are live now, and returns how many
  ;; there were. WARNED holds the list of the pairs whose unfilled fields were reported.
  (define (migrate-round! pairs warned)
    (let* ([rtds (list->vector (map cadr pairs))]
           [records (%record-migration-census rtds)])
      (unless records
        (%record-migration-abort! rtds)
        (assertion-violation 'reload "the live records could not be found"))
      (guard (c [else
                  (%record-migration-abort! rtds)
                  (raise c)])
        (let ([replacements (make-vector (vector-length records) #f)]
              [plans '()])
          ; `((procedure . old) ...)` for the records of the type PAIR replaces: those of
          ; the types in its lineage that changed, the parents first
          (define (plan pair)
            (cond
              [(assq pair plans) => cdr]
              [else
                (let loop ([types (lineage (cddr pair))] [out '()])
                  (if (null? types)
                    (let ([out (reverse out)])
                      (set! plans (cons (cons pair out) plans))
                      out)
                    (let* ([level (find (lambda (p) (eq? (cddr p) (car types))) pairs)]
                           [hook (and level
                                   (migration-for (car level)
                                     (record-type-name (car types))))])
                      (when (and level (not hook) (not (memq level (car warned))))
                        (set-car! warned (cons level (car warned)))
                        (warn-unfilled level))
                      (loop (cdr types)
                        (if hook (cons (cons hook (cadr level)) out) out)))))]))
          (do ([i 0 (+ i 1)])
            ((= i (vector-length records)))
            (let* ([record (vector-ref records i)]
                   [pair (find (lambda (pair) (eq? (cadr pair) (tuple-ref record 0)))
                           pairs)]
                   [new (cddr pair)]
                   [replacement (%record-migration-allocate record new)])
              (unless replacement
                (assertion-violation 'reload "a record could not be replaced" record))
              (for-each
                (lambda (step) (fill! (car step) record replacement (cdr step) new))
                (plan pair))
              (vector-set! replacements i replacement)))
          (unless (%record-migration-commit records replacements rtds)
            (assertion-violation 'reload "the live records could not be replaced"))
          (vector-length records)))))

  ;;; The types of a script

  ;; The types the definitions of the script made.
  (define program-types '())
  ;; The state of the evaluation of the script whose records are not migrated yet, or #f.
  (define program-state #f)

  ;; Calls THUNK, which evaluates definitions of the script, again or for the first time.
  (define (call-redefining-program-records thunk)
    (let ([state (vector #f program-types '())])
      (set! program-state state)
      (core-hash-put! migrations script-owner '())
      (supersede-program-definitions!)
      (call-with-values
        (lambda ()
          (parameterize ([redefining state])
            (thunk)))
        (lambda results
          ; another thread may be evaluating the script anew by now
          (when (eq? program-state state)
            (finish-program-records!))
          (apply values results)))))

  ;; Migrates the records of the types of the script whose definitions changed. Called once
  ;; the definitions are evaluated, which is before the script returns.
  (define (finish-program-records!)
    (let ([state program-state])
      (when state
        (set! program-state #f)
        (let* ([old (vector-ref state 1)]
               [new (reverse (vector-ref state 2))]
               [pairs (replaced-types #f old new)])
          ; what is made from now on is not a definition
          (vector-set! state 0 '(%reload finished))
          (set! freed-uids '())
          (set! program-types
            (append new
              (filter
                (lambda (rtd)
                  (not (or (memq rtd new)
                         (exists (lambda (pair) (eq? (cadr pair) rtd)) pairs))))
                old)))
          (linker-call-locked (lambda () (migrate-records! pairs)))))))

  ;;; Generics, classes and methods
  ;;;
  ;;; An entry says what an evaluation of a definition made:
  ;;;   (generic name signature object)
  ;;;   (class name object redefine in-place?)
  ;;;     `(redefine class)` evaluates the definition again on CLASS; IN-PLACE? says that it
  ;;;     redefined the class there was
  ;;;   (method generic object add new? locked?)

  ;; owner -> the entries of the last evaluation of a library or the script, the latest first
  (define definitions (make-core-hash-equal))
  ;; owner -> the entries of the evaluation before it, while it is evaluated again
  (define superseded (make-core-hash-equal))
  ;; In a staging registry, the generics made there.
  (define staged-generics (make-parameter #f))

  (define (definition-owner)
    (or (current-library-key)
      (let ([state (redefining)])
        (and state (not (vector-ref state 0)) script-owner))))

  (define (entry-kind entry) (car entry))
  (define (entry-object entry)
    (case (entry-kind entry)
      [(generic) (cadddr entry)]
      [else (caddr entry)]))

  (define (entries-of kind entries)
    (filter (lambda (entry) (eq? (entry-kind entry) kind)) entries))

  (define (made? object kind entries)
    (exists (lambda (entry) (eq? (entry-object entry) object)) (entries-of kind entries)))

  (define (note! owner entry)
    (core-hash-put! definitions owner (cons entry (core-hash-ref definitions owner '()))))

  (define (definitions-of name kind entries)
    (filter (lambda (entry) (eq? (cadr entry) name)) (entries-of kind entries)))

  ;; The entry of the evaluation before for this definition of NAME, or #f. A name defined
  ;; several times is paired in order.
  (define (previous-definition owner kind name)
    (let ([done (length (definitions-of name kind (core-hash-ref definitions owner '())))]
          [before (reverse
                    (definitions-of name kind (core-hash-ref superseded owner '())))])
      (and (< done (length before)) (list-ref before done))))

  (define (observe-generic name signature make)
    (let ([owner (definition-owner)])
      (cond
        [(reload-staging?)
          (let ([generic (make)])
            (core-hash-put! (staged-generics) generic #t)
            generic)]
        [(not owner) (make)]
        [else
          (let* ([old (previous-definition owner 'generic name)]
                 [generic (if (and old
                                (equal? (caddr old) signature)
                                (not (generic-sealed? (cadddr old))))
                            (cadddr old)
                            (make))])
            (note! owner (list 'generic name signature generic))
            generic)])))

  ;; Whether the class OLD can be redefined as one of this kind.
  (define (redefinable? old applicable? metaclass)
    (or (eq? (class-of old) <forward-referenced-class>)
      (and (class-malleable? old)
        (eq? (and (class-applicable? old) #t) applicable?)
        (or (not metaclass) (eq? (class-of old) metaclass)))))

  (define (observe-class name applicable? metaclass default-old make)
    (let ([owner (definition-owner)])
      (cond
        [(reload-staging?) (make #f)]
        [(not owner) (make (default-old))]
        [else
          (let* ([before (previous-definition owner 'class name)]
                 [old (if before (caddr before) (default-old))]
                 [old (if (and old (reloading?)
                            (not (redefinable? old applicable? metaclass)))
                        #f
                        old)]
                 [class (make old)])
            (note! owner (list 'class name class make (and old #t)))
            class)])))

  (define (observe-method generic locked? add)
    (let ([owner (definition-owner)])
      (cond
        [(reload-staging?)
          ; a generic of the running program keeps the methods it has
          (and (core-hash-ref (staged-generics) generic #f) (add))]
        ; of the script, only the locked methods are remembered, to be unlocked
        [(or (not owner) (not (generic? generic))
           (and (equal? owner script-owner) (not locked?)))
          (add)]
        [else
          (let* ([before (generic-methods generic)]
                 [method (add)])
            (note! owner
              (list 'method generic method add (not (memq method before)) (and locked? #t)))
            method)])))

  (%set-definition-observer!
    (lambda (kind . args)
      (apply (case kind
               [(generic) observe-generic]
               [(class) observe-class]
               [else observe-method])
        args)))

  ;; Called before the body of the library OWNER runs again.
  (define (supersede-definitions! owner)
    (let ([before (core-hash-ref definitions owner '())])
      (core-hash-put! superseded owner before)
      (core-hash-put! definitions owner '())
      (unlock-methods! before)))

  ;; A locked method would refuse its new definition.
  (define (unlock-methods! entries)
    (for-each
      (lambda (entry)
        (when (list-ref entry 5)
          (%unlock-method! (caddr entry))))
      (entries-of 'method entries)))

  ;; Removes the methods that the libraries OWNERS added the last time and not this one.
  (define (retire-definitions! owners)
    (define (all table kind)
      (apply append
        (map (lambda (owner) (entries-of kind (core-hash-ref table owner '()))) owners)))
    (let* ([methods (all definitions 'method)]
           [generics (all definitions 'generic)]
           ; whoever still holds a generic that was replaced finds it as it was
           [replaced (filter
                       (lambda (entry) (not (made? (entry-object entry) 'generic generics)))
                       (all superseded 'generic))])
      (for-each
        (lambda (entry)
          (unless (or (made? (caddr entry) 'method methods)
                    (made? (cadr entry) 'generic replaced)
                    (generic-sealed? (cadr entry)))
            (remove-method! (cadr entry) (caddr entry))))
        (all superseded 'method))))

  ;; Undoes what the evaluation of the library OWNER did to classes and generics. Returns
  ;; `((class . restored) ...)`: redefining a class makes a new object for it.
  (define (restore-definitions! owner)
    (let* ([current (core-hash-ref definitions owner '())]
           [before (core-hash-ref superseded owner '())])
      (for-each
        (lambda (entry)
          (when (and (list-ref entry 4) (not (made? (caddr entry) 'method before)))
            (remove-method! (cadr entry) (caddr entry))))
        (entries-of 'method current))
      (define restored
        (let loop ([entries (reverse (entries-of 'class before))] [out '()])
          (if (null? entries)
            out
            (let* ([entry (car entries)]
                   [now (find (lambda (now) (list-ref now 4))
                          (definitions-of (cadr entry) 'class current))])
              (loop (cdr entries)
                (if now
                  (cons (cons (caddr entry) ((cadddr entry) (caddr now))) out)
                  out))))))
      ; the latest first, which is the order of the table
      (core-hash-put! definitions owner
        (let loop ([entries (reverse before)] [out '()])
          (cond
            [(null? entries) out]
            [(eq? (entry-kind (car entries)) 'method)
              (let* ([entry (car entries)]
                     [generic (cadr entry)]
                     [method (caddr entry)]
                     [method (if (or (list-ref entry 5)
                                   (made? method 'method current)
                                   (not (memq method (generic-methods generic))))
                               ((cadddr entry))
                               method)])
                (loop (cdr entries)
                  (cons (list 'method generic method (cadddr entry) (list-ref entry 4)
                          (list-ref entry 5))
                    out)))]
            [(and (eq? (entry-kind (car entries)) 'class)
               (assq (caddr (car entries)) restored))
              => (lambda (found)
                   (let ([entry (car entries)])
                     (loop (cdr entries)
                       (cons (list 'class (cadr entry) (cdr found) (cadddr entry)
                               (list-ref entry 4))
                         out))))]
            [else (loop (cdr entries) (cons (car entries) out))])))
      (core-hash-put! superseded owner '())
      restored))

  ;; The definitions of the script are evaluated again. It does not run all of them each
  ;; time, so those it has not made again are remembered.
  (define (supersede-program-definitions!)
    (let* ([current (core-hash-ref definitions script-owner '())]
           [kept (filter
                   (lambda (old)
                     (not (exists (lambda (entry)
                                    (and (eq? (entry-kind entry) (entry-kind old))
                                      (eq? (cadr entry) (cadr old))))
                            current)))
                   (core-hash-ref superseded script-owner '()))])
      (unlock-methods! current)
      (core-hash-put! superseded script-owner (append current kept))
      (core-hash-put! definitions script-owner '())))

  ;;; Commit

  ;; PREPARED, `((key . path) ...)`, with every library after the ones it imports.
  (define (dependency-order prepared)
    (let ([done '()])
      (define (visit! entry)
        (unless (memq entry done)
          (for-each
            (lambda (import)
              (let ([dep (assoc import prepared)])
                (when dep (visit! dep))))
            (entry-import-keys (fasl-entry (cdr entry) (car entry))))
          (set! done (cons entry done))))
      (for-each visit! prepared)
      (reverse done)))

  ;; `((variable . value) ...)` for the bound variables of INST.
  (define (instance-values inst)
    (let loop ([syms (instance-symbols inst)] [out '()])
      (if (null? syms)
        out
        (let ([var (instance-variable inst (car syms))])
          (loop (cdr syms)
            (if (variable-bound? var)
              (cons (cons var (variable-ref var)) out)
              out))))))

  ;; Redefines the library KEY with its compiled file PATH. First calls REMEMBER! with its
  ;; instance, the values its variables have and a thunk that undoes what follows. Returns the
  ;; record types the new body replaced, see `replaced-types`.
  (define (commit! key path remember!)
    (let* ([env (resolve-library key)]
           [restore-env (env-snapshot env)]
           [inst (library-instance (current-library-registry) key)]
           [saved (instance-values inst)])
      (define before (core-hash-ref library-record-types key #f))
      (define hooks-before (core-hash-ref migrations key '()))
      (remember! inst saved
        (lambda ()
          (let ([classes (restore-definitions! key)])
            (for-each
              (lambda (entry)
                (let ([found (assq (cdr entry) classes)])
                  (variable-set! (car entry) (if found (cdr found) (cdr entry)))))
              saved))
          (core-hash-put! library-record-types key before)
          (core-hash-put! migrations key hooks-before)
          (restore-env)))
      (core-hash-put! migrations key '())
      (supersede-definitions! key)
      (let ([types (vector key (or before (instance-record-types inst)) '())])
        (parameterize ([redefining types])
          (reinstantiate! (fasl-linklet path key)
            (lambda (inst exports meta)
              (env-reload-library! env meta inst exports)
              env)))
        (let ([new (reverse (vector-ref types 2))])
          (core-hash-put! library-record-types key new)
          (replaced-types key (vector-ref types 1) new)))))

  ;; Tells the compiler that a reload of the instances of COMMITTED, a list of
  ;; `(instance . values-before)`, has ended. The variables a reload writes are not ones the
  ;; program mutates, and when it SUCCEEDED? the code that was replaced is not coming back.
  (define (settle! committed succeeded?)
    ;; advance on both sides of the retiring, so that a build claimed while
    ;; code is being retired is out of date as well
    (%reload-advance-epoch!)
    (for-each
      (lambda (entry)
        (when succeeded?
          (for-each
            (lambda (saved)
              (unless (eq? (variable-ref (car saved)) (cdr saved))
                (%retire-code! (cdr saved) (variable-ref (car saved)))))
            (cdr entry)))
        (for-each
          (lambda (sym) (%variable-reset-heat! (instance-variable (car entry) sym)))
          (instance-symbols (car entry))))
      committed)
    (%reload-advance-epoch!))

  (define (commit-all! prepared)
    (let ([committed '()]
          [undo '()]
          [done? #f])
      (set! freed-uids '())
      ; puts back what was committed when the commit is left by an error, which a handler of
      ; a continuable one that returns does not do
      (dynamic-wind
        (lambda () #f)
        (lambda ()
          (let loop ([entries prepared] [replaced '()])
            (if (null? entries)
              (begin
                (retire-definitions! (map car prepared))
                ; last, since nothing can undo it
                (migrate-records! replaced)
                (for-each (lambda (entry) (core-hash-put! superseded (car entry) '()))
                  prepared))
              (loop (cdr entries)
                (append replaced
                  (commit! (car (car entries)) (cdr (car entries))
                    (lambda (inst saved restore)
                      (set! committed (cons (cons inst saved) committed))
                      (set! undo (cons restore undo))))))))
          (set! done? #t))
        (lambda ()
          (unless done?
            (for-each (lambda (restore) (restore)) undo)
            (restore-uids!)
            (settle! committed #f)
            (env-clear-import-caches!))))
      (set! freed-uids '())
      (settle! committed #t)
      (env-clear-import-caches!)))

  ;;; Watched files

  ;; key -> (decl . files), since finding the source of a library searches the load path
  (define source-files (make-core-hash-equal))

  (define (library-files key decl source)
    (cons source
      (let loop ([deps (library-decl-compile-deps decl)])
        (if (null? deps)
          '()
          (let ([file (and (string? (car (car deps)))
                        (compile-dependency-file (car (car deps)) source))])
            (if file
              (cons file (loop (cdr deps)))
              (loop (cdr deps))))))))

  ;; `((key file ...) ...)`: for each loaded library that can be reloaded, the files a
  ;; change of which `reload` notices, the source first.
  (define (reload-watched-files)
    (linker-call-locked
      (lambda ()
        (let loop ([libraries (loaded-libraries)] [out '()])
          (if (null? libraries)
            out
            (let* ([key (car (car libraries))]
                   [decl (cdr (car libraries))]
                   [cached (core-hash-ref source-files key #f)]
                   [files (if (and cached (eq? (car cached) decl))
                            (cdr cached)
                            (let* ([source (reloadable-source key)]
                                   [files (if source (library-files key decl source) '())])
                              (core-hash-put! source-files key (cons decl files))
                              files))])
              (loop (cdr libraries)
                (if (null? files) out (cons (cons key files) out)))))))))

  ;;; Reload

  ;; Whether a loaded library differs from its sources.
  (define (reload-stale?)
    (linker-call-locked
      (lambda ()
        (call-with-new-fasl-epoch
          (lambda ()
            (exists
              (lambda (entry)
                (let ([source (reloadable-source (car entry))])
                  (and source (changed? (cdr entry) source))))
              (loaded-libraries)))))))

  (define hooks '())

  ;; Calls PROC after every reload that changed something, with the keys of the libraries
  ;; that were reloaded.
  (define (add-reload-hook! proc)
    (unless (procedure? proc)
      (assertion-violation 'add-reload-hook! "expected a procedure" proc))
    (set! hooks (append hooks (list proc))))

  ;; Reloads the libraries whose sources changed since they were loaded, those named by the
  ;; arguments whether they changed or not, and the libraries that depend on any of them.
  ;; Returns the keys of the libraries reloaded, in the order they were.
  (define (reload . names)
    (let ([reloaded
            (linker-call-locked
              (lambda ()
                (call-with-new-fasl-epoch
                  (lambda ()
                    (let ([keys (reload-set (map linker-canonical-key names))])
                      (if (null? keys)
                        '()
                        (let ([prepared (begin
                                          (for-each linker-libmap-use-source! keys)
                                          (dependency-order (prepare keys)))])
                          (parameterize ([reloading? #t])
                            (commit-all! prepared))
                          (map car prepared))))))))])
      (unless (null? reloaded)
        (for-each (lambda (hook) (hook reloaded)) hooks))
      reloaded)))
