(|#%require| (boot prim))
(|#%provide| all-defined)

;; The lexical mode of a new port reader: the loader binds it to the file's language, so that
;; .sls/.sps read as R6RS and .sld as R7RS even without a directive.
(define %source-reader-mode (make-parameter 'capy))


(define (->bool x) (not (not x)))

(define (identity x) x)

;; Hook from `(core suggest)`: (hook 'module name) or (hook 'binding sym mod) returns a
;; "did you mean" string or #f.
(define %import-suggestion-hook (make-parameter #f))

(define (import-suggestion-string kind . args)
  (let ([hook (%import-suggestion-hook)])
    (if hook (apply hook kind args) #f)))

;; The %-prefixed parameter is awkward to reference across libraries.
(define (install-import-suggestion-hook! hook)
  (%import-suggestion-hook hook))

(define (current-continuation-marks)
  ((|#%primitive| current-continuation-marks)))

(define current-exception-handler
  (let ([f (make-thread-local-fluid #f)])
    (lambda args
      (if (null? args)
        (fluid-ref f)
        (let ([old (fluid-ref f)])
          (fluid-set! f (car args))
          old)))))

(define (dynamic-wind in body out)
  (unless (procedure? in)
    (assertion-violation 'dynamic-wind "not a procedure" in))
  (unless (procedure? body)
    (assertion-violation 'dynamic-wind "not a procedure" body))
  (unless (procedure? out)
    (assertion-violation 'dynamic-wind "not a procedure" out))
  (let ((old-winders ($winders)))
    (in)
        ;; A winder is `(in out marks)`; in/out observe the marks snapshot when crossed.
    ($winders (cons (list in out ($continuation-marks-markss (current-continuation-marks)))
                    old-winders))
    (call-with-values
      body
      (lambda ans
        ($winders old-winders)
        (out)
        (apply values ans)))))

(define (call/cc f)
  (%call/cc f))

(define call-with-current-continuation call/cc)

;; The continuation traps if invoked twice, and must be invoked before returning past
;; the capture.
(define (call/1cc f)
  (%call/1cc f))

(define (continuation? x)
  (%continuation? x))

(define (continuation-next-marks k)
  (unless (continuation? k)
    (assertion-violation 'continuation-marks "expected a continuation" k))
  (%continuation-next-marks k))

(define (call-in-continuation c proc . args)
  (unless (continuation? c)
    ($boot-error 'call-in-continuation "not a continuation" c))

  (cond
    [(null? args)
      (unless (procedure? proc)
        ($boot-error 'call-in-continuation "not a procedure" proc))
      ($do-wind ($continuation-winders c))
      (%set-continuation-marks! c)
      (receive vals (proc)
        (apply c vals))]
    [else
      (let ([set proc]
            [proc (car args)])
        (unless (null? (cdr args))
          ($boot-error 'call-in-continuation "wrong number of arguments" (cons c (cons set args))))
        (unless (procedure? proc)
          ($boot-error 'call-in-continuation "not a procedure" proc))
        (unless (continuation-marks? set)
          ($boot-error 'call-in-continuation
            "expected continuation-marks object"
            set))
                ;; Must be the continuation's marks or a one-frame extension of them.
        (let ([markss ($continuation-marks-markss set)]
              [c-markss ($continuation-marks-markss (%continuation-next-marks c))])
          (unless (or (eq? markss c-markss)
                      (and (pair? markss) (eq? (cdr markss) c-markss)))
            ($boot-error 'call-in-continuation
              "not an extension of the continuation's marks"
              set)))
        ($do-wind ($continuation-winders c))
        ($set-attachments! set)
        (receive vals (proc)
          (apply c vals)))]))
