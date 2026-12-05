;;; Hot reloading: `(core reload)` redefines libraries whose sources changed.

(import (srfi 64) (rnrs) (rnrs eval) (except (capy) filter for-all fxmod partition |#%app|) (core parameters) (core reload))

(define dir
  (string-append (or (getenv "TMPDIR") "/tmp") "/capy-reload-"
    (number->string (random 1000000000))))

(create-directory dir)

;; Writes the file of the library NAME, a list of one symbol: `(library NAME . body)`.
(define (put! name . body)
  (let ([path (string-append dir "/" (symbol->string (car name)) ".sls")])
    (when (file-exists? path) (delete-file path))
    (call-with-output-file path
      (lambda (port) (write (cons* 'library name body) port)))))

;; EXPR evaluated where LIBRARIES are imported.
(define (in libraries expr)
  (eval expr (apply environment '(rnrs) libraries)))

;; base <- mid <- top. `mid` passes `f` on and uses a macro of `base`.
(define (base f factor . extra)
  (apply put! '(rt-base)
    `(export f bump! pcount! scale ,@(map car extra))
    '(import (rnrs) (core reload))
    `(define (f) ,f)
    '(define n 0)
    '(define (bump!) (set! n (+ n 1)) n)
    '(define-persistent p 0)
    '(define (pcount!) (set! p (+ p 1)) p)
    `(define-syntax scale (syntax-rules () [(_ e) (* ,factor e)]))
    (map (lambda (entry) (cons 'define entry)) extra)))

(define (mid)
  (put! '(rt-mid)
    '(export f g twice)
    '(import (rnrs) (rt-base))
    '(define (g) (+ (f) 1))
    '(define (twice) (scale (f)))))

(define (top)
  (put! '(rt-top)
    '(export report)
    '(import (rnrs) (rt-mid))
    '(define (report) (list (f) (g) (twice)))))

(base 1 10)
(mid)
(top)

;; A procedure to reload, and a library that stays and calls what it is given.
(define (leaf k)
  (put! '(rt-leaf) '(export v) '(import (rnrs)) `(define (v) ,k)))

(put! '(rt-hof)
  '(export call others)
  '(import (rnrs))
  '(define (call g) (+ (g) 0))
  `(define others
     (list ,@(map (lambda (i) `(lambda () ,i)) '(1 2 3 4 5 6 7 8)))))

(leaf 0)

;; Records: a child type in an importer of the library of its parent.
(define (shapes version . fields)
  (put! '(rt-shapes)
    '(export point make-point point? point-x point-getter version)
    '(import (rnrs))
    `(define-record-type point (fields ,@fields))
    '(define (point-getter) point-x)
    `(define (version) ,version)))

(define (shapes-child)
  (put! '(rt-shapes-child)
    '(export make-tagged tagged-label tagged-x)
    '(import (rnrs) (rt-shapes))
    '(define-record-type tagged (parent point) (fields label))
    '(define (tagged-x t) (point-x t))))

(shapes 1 '(immutable x) '(immutable y))
(shapes-child)

(parameterize ([compile-output-directory dir])
  (test-group "reload.scm"
    (define libraries '((rt-base) (rt-mid) (rt-top)))
    (define environment-before (apply environment '(rnrs) libraries))
    (define (report) (in libraries '(report)))
    (define (state) (in libraries '(let* ([n (bump!)] [p (pcount!)]) (list n p))))

    (test-equal "before any change" '(1 2 10) (report))
    (test-equal "state" '(1 1) (state))
    (test-equal "nothing changed, nothing reloaded" '() (reload))
    (test-equal "state is untouched" '(2 2) (state))

    (test-group "a changed body"
      (base 2 10)
      (test-equal "the library and its dependents, in dependency order"
        libraries (reload))
      (test-equal "callers in other libraries see it" '(2 3 20) (report))
      (test-equal "so does an environment made before"
        '(2 3 20) (eval '(report) environment-before))
      (test-equal "definitions run again, persistent ones keep their value"
        '(1 3) (state)))

    (test-group "a changed macro"
      (base 3 1000)
      (reload)
      (test-equal "the importers are expanded again" '(3 4 3000) (report)))

    (test-group "exports"
      (base 3 10 '(extra 'one))
      (reload)
      (test-equal "an added export is visible" 'one (in '((rt-base)) 'extra))

      (base 3 10)
      (reload)
      (test-error "a removed export is not" (in '((rt-base)) 'extra))

      (base 3 10 '(extra 'two))
      (reload)
      (test-equal "and one that comes back is" 'two (in '((rt-base)) 'extra)))

    (test-group "a compile error changes nothing"
      (state)
      (let ([before (state)])
        (put! '(rt-base)
          '(export f bump! pcount! scale)
          '(import (rnrs))
          '(define (f) (nothing-here)))
        (test-error (reload))
        (test-equal "old code" '(3 4 30) (report))
        (test-equal "old state"
          (map (lambda (n) (+ n 1)) before) (state))))

    (test-group "an error in a body rolls back"
      (let ([before (state)])
        (put! '(rt-base)
          '(export f bump! pcount! scale added)
          '(import (rnrs))
          '(define (f) 4)
          '(define (bump!) 0)
          '(define (pcount!) 0)
          '(define added 1)
          '(define boom (car '()))
          '(define-syntax scale (syntax-rules () [(_ e) e])))
        (test-error (reload))
        (test-equal "old code" '(3 4 30) (report))
        (test-equal "old state"
          (map (lambda (n) (+ n 1)) before) (state))
        (test-error "no new export" (in '((rt-base)) 'added))))

    (test-group "after a failure, a good source loads"
      (base 5 10)
      (test-equal libraries (reload))
      (test-equal '(5 6 50) (report)))

    (test-group "forced reload"
      (test-equal "the named library and its dependents"
        '((rt-mid) (rt-top)) (reload '(rt-mid)))
      (test-equal '(5 6 50) (report))
      (test-error "the runtime cannot be reloaded" (reload '(rnrs base))))

    (test-group "a namespace that imported a library"
      (let ([namespace (make-namespace #f '((capy)))])
        (eval '(import (rt-base)) namespace)
        (put! '(rt-extra) '(export extra) '(import (rnrs)) '(define extra 'new-library))
        (put! '(rt-base)
          '(export f bump! pcount! scale added)
          '(import (rnrs) (rt-extra))
          '(define (f) 6)
          '(define (bump!) 0)
          '(define (pcount!) 0)
          '(define added extra)
          '(define-syntax scale (syntax-rules () [(_ e) e])))
        (test-equal "a library imported for the first time is loaded"
          libraries (reload))
        (test-equal "changed and added exports are visible"
          '(6 new-library) (eval '(list (f) added) namespace))
        (test-equal "the new library can be reloaded too"
          '((rt-extra) (rt-base) (rt-mid) (rt-top))
          (begin
            (put! '(rt-extra) '(export extra) '(import (rnrs)) '(define extra 'changed))
            (reload)))
        (test-equal 'changed (eval 'added namespace))
        (base 7 10)
        (reload)
        (test-error "a removed export is gone" (eval 'added namespace))))

    (test-group "a call site of surviving code does not fill up with replaced code"
      (define libraries '((rt-leaf) (rt-hof)))
      (define (call-v) (in libraries '(call v)))
      (define (capy name expr)
        (in (cons `(only (capy) ,name) libraries) expr))
      (define (sites)
        (capy '%megamorphic-site-count '(%megamorphic-site-count call)))
      ;; only compiled code keeps the cases of a call site
      (define compiled?
        (and (not (equal? (getenv "CAPY_JIT") "0"))
             (capy '%jit-compile! '(%jit-compile! call))))
      (test-equal 0 (call-v))
      (do ([k 1 (+ k 1)])
          ((> k 12))
        (leaf k)
        (reload)
        (call-v))
      (test-equal "the newest code is called" 12 (call-v))
      ;; an optimized `call` keeps no cases, so the count only means something in baseline code
      (when (and compiled? (not (getenv "CAPY_JIT_OPT_THRESHOLD")))
        (test-equal 0 (sites))
        ;; the control, where as many procedures that are all current do fill it
        (in libraries '(for-each call others))
        (test-equal 1 (sites))))

    (test-group "records"
      (define libraries '((rt-shapes) (rt-shapes-child)))
      (define (here expr) (in libraries expr))
      (define point ((here 'make-point) 1 2))
      (define tagged ((here 'make-tagged) 3 4 'a))
      (define old-getter ((here 'point-getter)))
      (define (current-x record) ((here 'point-x) record))
      (define (current-point? record) ((here 'point?) record))

      (shapes 2 '(immutable x) '(immutable y))
      (reload)
      (test-equal 2 (here '(version)))
      (test-assert "an unchanged definition keeps its type" (current-point? point))
      (test-equal "so do its records" 1 (current-x point))
      (test-equal "and those of a child type in another library"
        '(3 a) (list ((here 'tagged-x) tagged) ((here 'tagged-label) tagged)))

      (shapes 3 '(immutable x) '(immutable y))
      (reload)
      (test-assert "through more than one reload" (current-point? point))

      (shapes 4 '(immutable y) '(immutable x))
      (reload)
      (test-assert "a changed definition moves the records to the new type"
        (current-point? point))
      (test-equal "with their fields under the same names" 1 (current-x point))
      (test-error "code that outlived the reload refuses a migrated record"
        (old-getter point))
      (test-error "and never reads a new record at an old index"
        (old-getter ((here 'make-point) 1 2))))))
