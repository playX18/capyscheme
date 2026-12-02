(library (capy intrusive slist)
  (export define-intrusive-slist)
  (import (scheme base)
    (rnrs syntax-case))

  (define-syntax define-intrusive-slist
    (lambda (x)
      (syntax-case x ()
        ((_ prefix get-next set-next!)
          (with-syntax
            ((make-list (datum->syntax #'prefix
                         (string->symbol (string-append (symbol->string (syntax->datum #'prefix)) "-make"))))
              (push-front! (datum->syntax #'prefix
                            (string->symbol (string-append (symbol->string (syntax->datum #'prefix)) "-push-front!"))))
              (pop-front! (datum->syntax #'prefix
                           (string->symbol (string-append (symbol->string (syntax->datum #'prefix)) "-pop-front!"))))
              (front (datum->syntax #'prefix
                      (string->symbol (string-append (symbol->string (syntax->datum #'prefix)) "-front"))))
              (empty? (datum->syntax #'prefix
                       (string->symbol (string-append (symbol->string (syntax->datum #'prefix)) "-empty?"))))
              (iterate (datum->syntax #'prefix
                        (string->symbol (string-append (symbol->string (syntax->datum #'prefix)) "-iterate"))))
              (iter-type (datum->syntax #'prefix
                          (string->symbol (string-append (symbol->string (syntax->datum #'prefix)) "-head")))))
            #'(begin
               (define-record-type iter-type
                (make-list-internal head)
                list-head?
                (head list-head-ref list-head-set!))

               (define (make-list)
                (make-list-internal #f))

               (define (empty? lst)
                (not (list-head-ref lst)))

               (define (front lst)
                (list-head-ref lst))

               (define (push-front! lst node)
                (set-next! node (list-head-ref lst))
                (list-head-set! lst node))

               (define (pop-front! lst)
                (let ((first-node (list-head-ref lst)))
                 (when first-node
                  (let ((second-node (get-next first-node)))
                   (set-next! first-node #f)
                   (list-head-set! lst second-node)))
                 first-node))

               (define (iterate lst proc)
                (let loop ((current (list-head-ref lst)))
                 (when current
                  (let ((next-node (get-next current)))  ;; Save next in case proc mutates/removes
                   (proc current)
                   (loop next-node))))))))))))
