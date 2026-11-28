;;; SRFI 165: The Environment Monad.
;;;
;;; A computation is a procedure of an environment, or a value that `execute` coerces to one.
;;; An environment is a vector holding a global association list, a local association list,
;;; and one cell per predefined variable. Variables are compared with eq?. Each binding holds
;;; a box, from the builtin SRFI 111 procedures.
;;;
;;; Deviations from the specification:
;;; - The immutable flag of a predefined variable is recorded but not enforced: an update of
;;;   an immutable variable succeeds.
(define-library (srfi 165)
  (import (scheme base) (only (core primitives) box unbox set-box!))
  (export make-computation-environment-variable
          make-computation-environment computation-environment-ref
          computation-environment-update
          computation-environment-update! computation-environment-copy
          make-computation computation-each computation-each-in-list
          computation-pure computation-bind computation-sequence
          computation-run computation-ask computation-local
          computation-fn computation-with computation-with!
          computation-forked computation-bind/forked
          default-computation
          define-computation-type)
  (begin
    (define (%fold-right kons knil lst)
      (if (null? lst)
          knil
          (kons (car lst) (%fold-right kons knil (cdr lst)))))

    (define-record-type <computation-environment-variable>
      (make-environment-variable name default immutable? id)
      environment-variable?
      (name environment-variable-name)
      (default environment-variable-default)
      (immutable? environment-variable-immutable?)
      (id environment-variable-id))

    (define make-computation-environment-variable
      (let ((count 0))
        (lambda (name default immutable?)
          (set! count (+ count 1))
          (make-environment-variable name default immutable? (- count)))))

    (define (predefined? var)
      (not (negative? (environment-variable-id var))))

    (define default-computation
      (make-computation-environment-variable 'default-computation #f #f))

    ;; An environment is a vector #(global-alist local-alist cell ...),
    ;; where the alists map variables (compared with eq?) to boxes and
    ;; the cells hold the boxes of predefined variables, if any.
    (define (environment-global env) (vector-ref env 0))
    (define (environment-local env) (vector-ref env 1))
    (define (environment-set-global! env global) (vector-set! env 0 global))
    (define (environment-set-local! env local) (vector-set! env 1 local))
    (define (environment-cell-set! env var b)
      (vector-set! env (+ 2 (environment-variable-id var)) b))
    (define (environment-cell env var)
      (vector-ref env (+ 2 (environment-variable-id var))))

    (define-syntax define-computation-type
      (syntax-rules ()
        ((define-computation-type make-environment run var ...)
         (%define-computation-type make-environment run (var ...) 0 ()))))

    (define-syntax %define-computation-type
      (syntax-rules ()
        ((_ make-environment run () n ((var default immutable i) ...))
         (begin
           (define var (make-environment-variable 'var default immutable i))
           ...
           (define (make-environment)
             (let ((env (make-vector (+ n 2))))
               (environment-set-global! env '())
               (environment-set-local! env '())
               (vector-set! env (+ i 2)
                            (box (environment-variable-default var)))
               ...
               env))
           (define (run computation)
             (execute computation (make-environment)))))
        ((_ make-environment run ((v d) . v*) n (p ...))
         (%define-computation-type make-environment run v* (+ n 1)
                                   (p ... (v d #f n))))
        ((_ make-environment run ((v d "immutable") . v*) n (p ...))
         (%define-computation-type make-environment run v* (+ n 1)
                                   (p ... (v d #t n))))
        ((_ make-environment run (v . v*) n (p ...))
         (%define-computation-type make-environment run v* (+ n 1)
                                   (p ... (v #f #f n))))))

    (define-computation-type make-computation-environment computation-run)

    (define (computation-environment-ref env var)
      (if (predefined? var)
          (unbox (environment-cell env var))
          (let ((cell (assq var (environment-local env))))
            (if cell
                (unbox (cdr cell))
                (let ((gcell (assq var (environment-global env))))
                  (if gcell
                      (unbox (cdr gcell))
                      (environment-variable-default var)))))))

    (define (computation-environment-update env . arg*)
      (let ((new-env (vector-copy env)))
        (let loop ((arg* arg*) (local (environment-local env)))
          (if (null? arg*)
              (begin
                (environment-set-local! new-env local)
                new-env)
              (let ((var (car arg*)) (val (cadr arg*)))
                (if (predefined? var)
                    (begin
                      (environment-cell-set! new-env var (box val))
                      (loop (cddr arg*) local))
                    (loop (cddr arg*)
                          (cons (cons var (box val)) local))))))))

    (define (computation-environment-update! env var val)
      (if (predefined? var)
          (set-box! (environment-cell env var) val)
          (let ((cell (assq var (environment-local env))))
            (if cell
                (set-box! (cdr cell) val)
                (let ((gcell (assq var (environment-global env))))
                  (if gcell
                      (set-box! (cdr gcell) val)
                      (environment-set-global!
                       env
                       (cons (cons var (box val))
                             (environment-global env)))))))))

    (define (computation-environment-copy env)
      (let ((new-env (make-vector (vector-length env))))
        (environment-set-global!
         new-env
         (append (map (lambda (p) (cons (car p) (box (unbox (cdr p)))))
                      (environment-local env))
                 (map (lambda (p) (cons (car p) (box (unbox (cdr p)))))
                      (environment-global env))))
        (environment-set-local! new-env '())
        (let loop ((i 2))
          (unless (>= i (vector-length env))
            (vector-set! new-env i (box (unbox (vector-ref env i))))
            (loop (+ i 1))))
        new-env))

    (define (execute computation env)
      (let ((coerce (if (procedure? computation)
                        values
                        (or (computation-environment-ref env default-computation)
                            (error "not a computation" computation)))))
        ((coerce computation) env)))

    (define (make-computation proc)
      (lambda (env)
        (proc (lambda (c) (execute c env)))))

    (define (computation-pure . args)
      (make-computation
       (lambda (compute)
         (apply values args))))

    (define (computation-each a . a*)
      (computation-each-in-list (cons a a*)))

    (define (computation-each-in-list a*)
      (make-computation
       (lambda (compute)
         (let loop ((a (car a*)) (a* (cdr a*)))
           (if (null? a*)
               (compute a)
               (begin
                 (compute a)
                 (loop (car a*) (cdr a*))))))))

    (define (computation-bind a . f*)
      (make-computation
       (lambda (compute)
         (let loop ((a a) (f* f*))
           (if (null? f*)
               (compute a)
               (loop (call-with-values
                         (lambda () (compute a))
                       (car f*))
                     (cdr f*)))))))

    (define (computation-ask)
      (lambda (env)
        env))

    (define (computation-local updater computation)
      (lambda (env)
        (computation (updater env))))

    (define-syntax computation-fn
      (syntax-rules ()
        ((_ (clause ...) body ...)
         (%fn-normalize () (clause ...) body ...))))

    (define-syntax %fn-normalize
      (syntax-rules ()
        ((_ ((lex init) ...) () body ...)
         (%fn-build ((lex init) ...) body ...))
        ((_ (norm ...) ((lex init) . rest) body ...)
         (%fn-normalize (norm ... (lex init)) rest body ...))
        ((_ (norm ...) (id . rest) body ...)
         (%fn-normalize (norm ... (id id)) rest body ...))))

    (define-syntax %fn-build
      (syntax-rules ()
        ((_ ((lex init) ...) body ...)
         (let ((vars (list init ...)))
           (computation-bind (computation-ask)
             (lambda (env)
               (apply (lambda (lex ...) body ...)
                      (map (lambda (v)
                             (computation-environment-ref env v))
                           vars))))))))

    (define (%interleave xs ys)
      (if (null? xs)
          '()
          (cons (car xs) (cons (car ys) (%interleave (cdr xs) (cdr ys))))))

    (define-syntax computation-with
      (syntax-rules ()
        ((_ ((var val) ...) comp ...)
         (let ((vars (list var ...))
               (vals (list val ...))
               (comps (list comp ...)))
           (computation-local
            (lambda (env)
              (apply computation-environment-update env
                     (%interleave vars vals)))
            (computation-each-in-list comps))))))

    (define-syntax computation-with!
      (syntax-rules ()
        ((_ (var val) ...)
         (let ((vars (list var ...)) (vals (list val ...)))
           (computation-bind (computation-ask)
             (lambda (env)
               (for-each (lambda (v x)
                           (computation-environment-update! env v x))
                         vars vals)
               (computation-pure (if #f #f))))))))

    (define (computation-forked a . a*)
      (make-computation
       (lambda (compute)
         (let loop ((a a) (a* a*))
           (if (null? a*)
               (compute a)
               (begin
                 (compute (computation-local
                           (lambda (env)
                             (computation-environment-copy env))
                           a))
                 (loop (car a*) (cdr a*))))))))

    (define (computation-bind/forked computation . proc*)
      (apply computation-bind
             (computation-local computation-environment-copy computation)
             proc*))

    (define (computation-sequence fmt*)
      (%fold-right (lambda (fmt res)
                     (computation-bind res
                       (lambda (vals)
                         (computation-bind fmt
                           (lambda (val)
                             (computation-pure (cons val vals)))))))
                   (computation-pure '())
                   fmt*))))
