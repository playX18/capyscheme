(|#%require| (boot prim) (boot control) (boot records) (boot conditions) (boot violations) (boot exceptions))
(|#%provide| all-defined)

;; `identifier?` is defined by the expander (psyntax-exp.scm), which depends on this file. The
;; expander's file installs the predicate when it is instantiated.
(define $identifier?-hook #f)
(define ($set-identifier-predicate! proc) (set! $identifier?-hook proc))
(define ($identifier? obj) ($identifier?-hook obj))

(define (assertion-violation who message . irritants)
  (if (or (not who) (string? who) (symbol? who))
    (if (string? message)
      (raise
        (apply
          condition
          (filter
            values
            (list
              (make-assertion-violation)
              (and who (make-who-condition who))
              (make-current-expansion-trace-condition)
              (make-message-condition message)
              (make-irritants-condition irritants)
              (make-marks-condition (current-continuation-marks))))))
      (raise message))
    (raise who)))

(define (unwrap-syntax expr)
  (let loop ([lst expr])
    (cond
      [(pair? lst)
        (let ([a (loop (car lst))] [d (loop (cdr lst))])
          (cond
            [(and (eq? a (car lst)) (eq? d (cdr lst))) lst]
            [else (cons a d)]))]
      [($identifier? lst) lst]
      [(syntax? lst) (loop (syntax-expression lst))]
      [(vector? lst) (list->vector (map loop (vector->list lst)))]
      [else lst])))

(define macro-expansion-stack-key '|macro-expansion-stack 5ddbd8ce-0ba4-4715-a609-daf4271c8a61|)

(define (current-macro-expansion-trace)
  (continuation-mark-set-first
    (current-continuation-marks)
    macro-expansion-stack-key
    '()))

(define (make-current-expansion-trace-condition)
  (let ((trace (current-macro-expansion-trace)))
    (and (pair? trace)
      (make-expansion-trace-condition trace))))

(define (syntax-violation-conditions who message form sub)
  (define (get-who-from-form form)
    (define obj (if (syntax? form) (unwrap-syntax form) form))
    (cond
      [($identifier? obj) (make-who-condition (syntax-expression obj))]
      [(and (pair? obj) ($identifier? (car obj))) (make-who-condition (syntax-expression (car obj)))]
      [else #f]))
  (filter
    values
    (list
      (make-syntax-violation form sub)
      (if who
        (make-who-condition who)
        (get-who-from-form form))
      (make-current-expansion-trace-condition)
      (make-message-condition message)
      (sourcev->source-condition
        (or (and sub (syntax? sub) (syntax-sourcev sub))
          (and (syntax? form) (syntax-sourcev form))))
      (if sub (make-irritants-condition (list sub)) #f))))

(define (syntax-violation who message form . subform)
  (if (or (not who) (string? who) (symbol? who) ($identifier? who))
    (if (string? message)
      (let ([sub (if (pair? subform) (car subform) #f)])
        (raise (apply condition (syntax-violation-conditions who message form sub))))
      (assertion-violation 'syntax-violation "expected string as message" message))
    (assertion-violation 'syntax-violation "expected string or symbol or #f as who" who)))

;; The condition `(psyntax-violation CODE WHO MESSAGE FORM [SUB . OPTIONS])` raises: the one
;; `syntax-violation` raises, so that existing handlers keep working, plus `&diagnostic-info`.
;; CODE is the symbolic code of the diagnostic (`syntax/if`, `app/operator`, ...), SUB is a
;; subform or #f, and OPTIONS is a property list with the keys
;;
;;   labels        list of (span style text), the extra labels of the diagnostic
;;   notes, helps  lists of strings
;;   suggestions   list of (message span replacement applicability)
(define (psyntax-violation-condition code who message form . rest)
  (define sub (if (pair? rest) (car rest) #f))
  (define options (if (pair? rest) (cdr rest) '()))
  (define (option key)
    (let loop ([o options])
      (cond
        [(or (null? o) (null? (cdr o))) '()]
        [(eq? (car o) key) (cadr o)]
        [else (loop (cddr o))])))
  (apply condition
    (append
      (syntax-violation-conditions who message form sub)
      (list (make-diagnostic-info-condition code (option 'labels) (option 'notes)
              (option 'helps) (option 'suggestions))))))

(define (psyntax-violation code who message form . rest)
  (if (and (symbol? code) (or (not who) (string? who) (symbol? who) ($identifier? who)) (string? message))
    (raise (apply psyntax-violation-condition code who message form rest))
    (assertion-violation 'psyntax-violation "bad arguments" code who message)))

(define (error-without-irritants message)
  (raise (condition (make-error) (make-message-condition message))))

(define (error who message . irritants)
  (define marks (current-continuation-marks))
  (if (or (not who) (string? who) (symbol? who))
    (if (string? message)
      (raise
        (apply
          condition
          (filter
            values
            (list
              (make-error)
              (and who (make-who-condition who))
              (make-current-expansion-trace-condition)
              (make-message-condition message)
              (make-irritants-condition irritants)
              (make-marks-condition marks)))))
      (assertion-violation 'error "the message must be a string" message))
    (assertion-violation 'error "who must be #f, a string or a symbol" who)))
(define (implementation-restriction-violation who message . irritants)
  (define marks (current-continuation-marks))
  (if (or (not who) (string? who) (symbol? who))
    (if (string? message)
      (raise
        (apply
          condition
          (filter
            values
            (list
              (make-implementation-restriction-violation)
              (and who (make-who-condition who))
              (make-current-expansion-trace-condition)
              (make-message-condition message)
              (make-irritants-condition irritants)
              (make-marks-condition marks)))))
      (assertion-violation 'implementation-restriction-violation "the message must be a string" message))
    (assertion-violation 'implementation-restriction-violation "who must be #f, a string or a symbol" who)))

(define (undefined-violation who . message)
  (define marks (current-continuation-marks))
  (raise
    (apply
      condition
      (filter
        values
        (list
          (make-undefined-violation)
          (make-marks-condition marks)
          (make-current-expansion-trace-condition)
          (and who (make-who-condition who))
          (and (pair? message) (make-message-condition (car message))))))))

(define (%make-undefined-violation who . message)
  (define marks (current-continuation-marks))
  (if (or (not who) (string? who) (symbol? who))
    (apply
      condition
      (filter
        values
        (list
          (make-undefined-violation)
          (make-marks-condition marks)
          (and who (make-who-condition who))
          (and (pair? message) (make-message-condition (car message))))))
    #f))

(define raise-i/o-filename-error
  (lambda (who message filename . irritants)
    (define marks (current-continuation-marks))
    (raise
      (apply
        condition
        (filter
          values
          (list
            (make-i/o-filename-error filename)
            (and who (make-who-condition who))
            (make-message-condition message)
            (and (pair? irritants) (make-irritants-condition irritants))
            (make-marks-condition marks)))))))

(define raise-i/o-error
  (lambda (who message . irritants)
    (define marks (current-continuation-marks))
    (raise
      (apply
        condition
        (filter
          values
          (list
            (make-i/o-error)
            (and who (make-who-condition who))
            (make-message-condition message)
            (and (pair? irritants) (make-irritants-condition irritants))
            (make-marks-condition marks)))))))

(define raise-misc-i/o-error-with-port
  (lambda (constructor who message port . options)
    (define marks (current-continuation-marks))
    (raise
      (apply
        condition
        (filter
          values
          (list
            (apply constructor options)
            (and who (make-who-condition who))
            (make-message-condition message)
            (and port (make-i/o-port-error port))
            (make-irritants-condition (cons* port options))
            (make-marks-condition marks)))))))

(define raise-misc-i/o-error
  (lambda (constructor who message . options)
    (define marks (current-continuation-marks))
    (raise
      (apply
        condition
        (filter
          values
          (list
            (apply constructor options)
            (and who (make-who-condition who))
            (make-message-condition message)
            (and (pair? options) (make-irritants-condition options))
            (make-marks-condition marks)))))))

(define raise-i/o-read-error
  (lambda (who message port)
    (raise-misc-i/o-error-with-port make-i/o-read-error who message port)))

(define raise-i/o-write-error
  (lambda (who message port)
    (raise-misc-i/o-error-with-port make-i/o-write-error who message port)))

(define raise-i/o-file-protection-error
  (lambda (who message filename)
    (raise-misc-i/o-error make-i/o-file-protection-error who message filename)))

(define raise-i/o-file-is-read-only-error
  (lambda (who message port)
    (raise-misc-i/o-error-with-port make-i/o-file-is-read-only-error who message port)))

(define raise-i/o-file-already-exists-error
  (lambda (who message filename)
    (raise-misc-i/o-error make-i/o-file-already-exists-error who message filename)))

(define raise-i/o-file-does-not-exist-error
  (lambda (who message filename)
    (raise-misc-i/o-error make-i/o-file-does-not-exist-error who message filename)))

(define raise-i/o-invalid-position-error
  (lambda (who message port position)
    (raise-misc-i/o-error-with-port make-i/o-invalid-position-error who message port position)))

(define raise-i/o-decoding-error
  (lambda (who message port)
    (raise-misc-i/o-error make-i/o-decoding-error who message port)))

(define raise-i/o-encoding-error
  (lambda (who message port char)
    (raise-misc-i/o-error make-i/o-encoding-error who message port char)))
(define %make-io-error
  (lambda (who message . irritants)
    (define marks (current-continuation-marks))
    (if (or (not who) (string? who) (symbol? who))
      (if (string? message)
        (apply
          condition
          (filter
            values
            (list
              (make-i/o-error)
              (and who (make-who-condition who))
              (make-message-condition message)
              (and (pair? irritants) (make-irritants-condition irritants))
              (make-marks-condition marks))))
        #f)
      #f)))

(define (%make-assertion-violation who message . irritants)
  (define marks (current-continuation-marks))
  (if (or (not who) (string? who) (symbol? who))
    (if (string? message)
      (apply
        condition
        (filter
          values
          (list
            (make-assertion-violation)
            (and who (make-who-condition who))
            (make-message-condition message)
            (make-irritants-condition irritants)
            (make-marks-condition marks))))
      #f)
    #f))

(define (%make-error who message . irritants)
  (define marks (current-continuation-marks))
  (if (or (not who) (string? who) (symbol? who))
    (if (string? message)
      (apply
        condition
        (filter
          values
          (list
            (make-error)
            (and who (make-who-condition who))
            (make-message-condition message)
            (make-irritants-condition irritants)
            (make-marks-condition marks))))
      #f)
    #f))

(define (%make-implementation-restriction-violation who message . irritants)
  (define marks (current-continuation-marks))
  (if (or (not who) (string? who) (symbol? who))
    (if (string? message)
      (apply
        condition
        (filter
          values
          (list
            (make-implementation-restriction-violation)
            (and who (make-who-condition who))
            (make-message-condition message)
            (make-irritants-condition irritants)
            (make-marks-condition marks))))
      #f)
    #f))

(define (lexical-violation who . message)
  (raise
    (apply
      condition
      (filter
        values
        (list
          (make-lexical-violation)
          (and who (make-who-condition who))
          (and (pair? message) (make-message-condition (car message))))))))

(define %make-lexical-violation
  (lambda (who . message)
    (if (or (not who) (string? who) (symbol? who))
      (apply
        condition
        (filter
          values
          (list
            (make-lexical-violation)
            (and who (make-who-condition who))
            (and (pair? message) (make-message-condition (car message))))))
      #f)))

;; Runtime hooks for Rust, see `install-runtime-hook!`.
(install-runtime-hook! 'assertion-violation assertion-violation)
(install-runtime-hook! 'undefined-violation undefined-violation)
(install-runtime-hook! 'implementation-restriction-violation implementation-restriction-violation)
(install-runtime-hook! 'error error)
(install-runtime-hook! 'raise-i/o-error raise-i/o-error)
(install-runtime-hook! 'raise-i/o-file-does-not-exist-error raise-i/o-file-does-not-exist-error)
(install-runtime-hook! 'raise-i/o-file-already-exists-error raise-i/o-file-already-exists-error)
(install-runtime-hook! 'raise-i/o-file-is-read-only-error raise-i/o-file-is-read-only-error)
(install-runtime-hook! 'raise-i/o-file-protection-error raise-i/o-file-protection-error)
(install-runtime-hook! 'raise-i/o-read-error raise-i/o-read-error)
(install-runtime-hook! 'raise-i/o-write-error raise-i/o-write-error)
(install-runtime-hook! '%make-assertion-violation %make-assertion-violation)
(install-runtime-hook! '%make-undefined-violation %make-undefined-violation)
(install-runtime-hook! '%make-error %make-error)
(install-runtime-hook! '%make-io-error %make-io-error)
(install-runtime-hook! '%make-lexical-violation %make-lexical-violation)

;; `error` is a hook of the files that come before this one, see prim.scm.
($set-error-hook! error)
