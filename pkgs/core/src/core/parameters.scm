(library (core parameters)

  (export make-parameter parameterize current-input-port
    current-output-port
    current-error-port)

  (import (core intrinsics)
    (only (core primitives) make-parameter procedure? current-input-port
      current-output-port
      current-error-port))

  ;;; SRFI-39 and R7RS require bypassing the conversion procedure, done by passing the
  ;;; no-conversion symbol as an extra argument that only real parameters recognize.

  (define-syntax parameterize
    (syntax-rules ()
      ((parameterize ((p1 e1) ...) b1 b2 ...)
        (letrec-syntax
          ((parameterize-aux
              (... (syntax-rules ()
                    ((parameterize-aux (t ...) ((p0 e0) x ...) body1 body2 ...)
                      (let ((tempE e0)
                            (tempP p0)
                            (first-time? #t))
                        (parameterize-aux ((tempE tempP first-time?) t ...)
                          (x ...)
                          body1
                          body2
                          ...)))
                    ((parameterize-aux ((tE tP first-time?) ...) ()
                        body1
                        body2
                        ...)
                      (let-syntax ((swap!
                                     (syntax-rules ()
                                       ((swap! var param)
                                         (let ((tmp var))
                                           (set! var (param))
                                           (param tmp)))
                                       ((swap! var param flag)
                                         (let ((tmp var))
                                           (set! var (param))
                                           (param tmp flag))))))
                        (dynamic-wind
                          (lambda ()
                            (begin
                              (if first-time?
                                (swap! tE tP)
                                (swap! tE tP 'no-conversion))
                              (set! first-time? #f))
                            ...)
                          (lambda ()
                            body1
                            body2
                            ...)
                          (lambda ()
                            (swap! tE tP 'no-conversion)
                            ...))))))))
          (parameterize-aux () ((p1 e1) ...) b1 b2 ...))))))
