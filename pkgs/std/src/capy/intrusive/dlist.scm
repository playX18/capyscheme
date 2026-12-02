(library (capy intrusive dlist)
  (export define-intrusive-dlist)
  (import (scheme base)
    (rnrs syntax-case))

  (define-syntax define-intrusive-dlist
    (lambda (x)
      (syntax-case x ()
        ((_ prefix get-next set-next! get-prev set-prev!)
          (with-syntax
            ((make-list (datum->syntax #'prefix (string->symbol (string-append (symbol->string (syntax->datum #'prefix)) "-make"))))
              (push-front! (datum->syntax #'prefix (string->symbol (string-append (symbol->string (syntax->datum #'prefix)) "-push-front!"))))
              (push-back! (datum->syntax #'prefix (string->symbol (string-append (symbol->string (syntax->datum #'prefix)) "-push-back!"))))
              (pop-front! (datum->syntax #'prefix (string->symbol (string-append (symbol->string (syntax->datum #'prefix)) "-pop-front!"))))
              (pop-back! (datum->syntax #'prefix (string->symbol (string-append (symbol->string (syntax->datum #'prefix)) "-pop-back!"))))
              (remove! (datum->syntax #'prefix (string->symbol (string-append (symbol->string (syntax->datum #'prefix)) "-remove!"))))
              (front (datum->syntax #'prefix (string->symbol (string-append (symbol->string (syntax->datum #'prefix)) "-front"))))
              (back (datum->syntax #'prefix (string->symbol (string-append (symbol->string (syntax->datum #'prefix)) "-back"))))
              (empty? (datum->syntax #'prefix (string->symbol (string-append (symbol->string (syntax->datum #'prefix)) "-empty?"))))
              (iterate (datum->syntax #'prefix (string->symbol (string-append (symbol->string (syntax->datum #'prefix)) "-iterate"))))
              (list-type (datum->syntax #'prefix (string->symbol (string-append (symbol->string (syntax->datum #'prefix)) "-container")))))
            #'(begin
               (define-record-type list-type
                (make-list-internal head tail)
                list-container?
                (head list-head list-head-set!)
                (tail list-tail list-tail-set!))

               (define (make-list)
                (make-list-internal #f #f))

               (define (empty? lst)
                (not (list-head lst)))

               (define (front lst) (list-head lst))
               (define (back lst) (list-tail lst))

               (define (push-front! lst node)
                (let ((old-head (list-head lst)))
                 (set-next! node old-head)
                 (set-prev! node #f)
                 (if old-head
                  (set-prev! old-head node)
                  (list-tail-set! lst node))
                 (list-head-set! lst node)))

               (define (push-back! lst node)
                (let ((old-tail (list-tail lst)))
                 (set-prev! node old-tail)
                 (set-next! node #f)
                 (if old-tail
                  (set-next! old-tail node)
                  (list-head-set! lst node))
                 (list-tail-set! lst node)))

               ;; O(1) removal given only the node and the list.
               (define (remove! lst node)
                (let ((prev-node (get-prev node))
                      (next-node (get-next node)))

                 (if prev-node
                  (set-next! prev-node next-node)
                  (list-head-set! lst next-node))

                 (if next-node
                  (set-prev! next-node prev-node)
                  (list-tail-set! lst prev-node))

                 (set-next! node #f)
                 (set-prev! node #f)))

               (define (pop-front! lst)
                (let ((h (list-head lst)))
                 (when h (remove! lst h))
                 h))

               (define (pop-back! lst)
                (let ((t (list-tail lst)))
                 (when t (remove! lst t))
                 t))

               (define (iterate lst proc)
                (let loop ((current (list-head lst)))
                 (when current
                  (let ((next-node (get-next current)))
                   (proc current)
                   (loop next-node))))))))))))
