;; TreeIL traversal combinators.
;;
;; `make-tree-il-folder' visits every sub-term in pre-order, threading seeds through `down'
;; and `up'. `pre-order' and friends rebuild a term; when no child changed they return the
;; original node, so callers can detect a no-op pass with eq?.

(library (core compiler tree-il fold)
  (export
    pre-order
    post-order
    pre-post-order
    make-tree-il-folder
    tree-il-fold)
  (import (core)
    (only (capy)
      application-operands application-operator application? constant? fix-body fix-ids
      fix-lhs fix-rhs fix? global-ref? global-set-id global-set-key global-set-name
      global-set-slot global-set-value global-set? if-else if-test if-then if? let-body
      let-ids let-lhs let-rhs let-style let? linklet-term-body linklet-term-exports
      linklet-term-imports linklet-term-meta linklet-term-name linklet-term-slots
      linklet-term? lref? lset-name lset-sym lset-value lset? make-application make-fix
      make-global-set make-if make-let make-linklet-term make-lset make-primcall make-proc
      make-receive make-sequence make-values make-wcm primcall-args primcall-prim primcall?
      primref? proc-args proc-body proc-ids proc-meta proc? receive-consumer receive-ids
      receive-producer receive-vars receive? sequence-head sequence-tail sequence? term-src
      values-values values? void? wcm-key wcm-mark wcm-result wcm?)
    (core compiler tree-il terms)
    (core pattern-match))

  ;; (folder tree down up seed ...) calls (down node seed ...) before a node's children and
  ;; (up node seed ...) after them; the result is that of `up'. Children are visited in
  ;; evaluation order.
  (define-syntax make-tree-il-folder
    (syntax-rules ()
      [(_ seed ...)
        (lambda (tree down up seed ...)
          (define (sweep-children visit exps seed ...)
            (if (null? exps)
              (values seed ...)
              (let-values ([(seed ...) (visit (car exps) seed ...)])
                (sweep-children visit (cdr exps) seed ...))))

          (let recur ([node tree] [seed seed] ...)
            (let*-values
              (([seed ...] (down node seed ...))
                ([seed ...]
                  (match node
                    [(~or
                        (~lset _ _ _ exp)
                        (~global-set _ _ _ _ exp))
                      (recur exp seed ...)]
                    [(~or
                        (~let _ _ _ _ init body)
                        (~fix _ _ _ init body))
                      (let*-values (([seed ...] (sweep-children recur init seed ...)))
                        (recur body seed ...))]
                    [(~receive _ _ _ producer consumer)
                      (let*-values (([seed ...] (recur producer seed ...)))
                        (recur consumer seed ...))]
                    [(~application _ operator operands)
                      (let*-values (([seed ...] (recur operator seed ...)))
                        (sweep-children recur operands seed ...))]
                    [(~primcall _ _ args)
                      (sweep-children recur args seed ...)]
                    [(~or
                        (~proc _ _ body _ _)
                        (~linklet _ _ _ _ _ body _))
                      (recur body seed ...)]
                    [(~values _ vals)
                      (sweep-children recur vals seed ...)]
                    [(~sequence _ head tail)
                      (let*-values (([seed ...] (recur head seed ...)))
                        (recur tail seed ...))]
                    [(~wcm _ key mark result)
                      (let*-values (([seed ...] (recur key seed ...))
                                    ([seed ...] (recur mark seed ...)))
                        (recur result seed ...))]
                    [(~if _ test then els)
                      (let*-values (([seed ...] (recur test seed ...))
                                    ([seed ...] (recur then seed ...)))
                        (recur els seed ...))]
                    [_ (values seed ...)])))
              (up node seed ...))))]))

  (define (tree-il-fold down up seed tree)
    ;; Traverse TREE, calling DOWN on the way in and UP on the way out of
    ;; each sub-term, threading SEED through both as extra values.  Returns
    ;; the values produced by the outermost UP call.
    ((make-tree-il-folder seed) tree down up seed))

  (define (pre-post-order pre post term)
    ;; Are two child lists elementwise eq??  Used to detect whether any
    ;; child was rebuilt during the walk.
    (define (same-contents? a b)
      (or (null? a)
        (and (eq? (car a) (car b))
          (same-contents? (cdr a) (cdr b)))))

    (let walk ([node term])
      (post
        (let ([node (pre node)])
          (cond
            [(or (void? node)
                (constant? node)
                (lref? node)
                (primref? node)
                (global-ref? node))
              node]
            [(lset? node)
              (let ([value* (walk (lset-value node))])
                (if (not (eq? value* (lset-value node)))
                  (make-lset (term-src node) (lset-name node) (lset-sym node) value*)
                  node))]
            [(global-set? node)
              (let ([value* (walk (global-set-value node))])
                (if (not (eq? value* (global-set-value node)))
                  (make-global-set (term-src node)
                    (global-set-key node)
                    (global-set-name node)
                    (global-set-slot node)
                    value*
                    (global-set-id node))
                  node))]
            [(if? node)
              (let* ([test* (walk (if-test node))]
                    [then* (walk (if-then node))]
                    [else* (walk (if-else node))])
                (if (not (and (eq? test* (if-test node))
                         (eq? then* (if-then node))
                         (eq? else* (if-else node))))
                  (make-if (term-src node) test* then* else*)
                  node))]
            [(let? node)
              (unless (list? (let-rhs node))
                (assertion-violation 'fold "malformed let" (let-rhs node) (let-ids node) (let-lhs node) (term-src node)))
              (let* ([rhs* (map walk (let-rhs node))]
                    [body* (walk (let-body node))])
                (if (not (and (same-contents? rhs* (let-rhs node))
                         (eq? body* (let-body node))))
                  (make-let (term-src node)
                    (let-style node)
                    (let-ids node)
                    (let-lhs node)
                    rhs*
                    body*)
                  node))]
            [(fix? node)
              (unless (list? (fix-rhs node))
                (assertion-violation 'fold "malformed fix" (fix-rhs node) (term-src node)))
              (let* ([rhs* (map walk (fix-rhs node))]
                    [body* (walk (fix-body node))])
                (if (not (and (same-contents? rhs* (fix-rhs node))
                         (eq? body* (fix-body node))))
                  (make-fix (term-src node)
                    (fix-ids node)
                    (fix-lhs node)
                    rhs*
                    body*)
                  node))]
            [(receive? node)
              (let* ([producer* (walk (receive-producer node))]
                    [consumer* (walk (receive-consumer node))])
                (if (not (and (eq? producer* (receive-producer node))
                         (eq? consumer* (receive-consumer node))))
                  (make-receive (term-src node)
                    (receive-ids node)
                    (receive-vars node)
                    producer*
                    consumer*)
                  node))]
            [(application? node)
              (let ([operator* (walk (application-operator node))])
                (unless (list? (application-operands node))
                  (assertion-violation 'fold "malformed application" (application-operands node) (term-src node)))
                (let* ([operands* (map walk (application-operands node))])
                  (if (not (and (eq? operator* (application-operator node))
                           (same-contents? operands* (application-operands node))))
                    (make-application (term-src node)
                      operator*
                      operands*)
                    node)))]
            [(primcall? node)
              (unless (list? (primcall-args node))
                (assertion-violation 'fold "malformed primcall" (primcall-prim node) (primcall-args node) (term-src node)))
              (let ([args* (map walk (primcall-args node))])
                (if (not (same-contents? args* (primcall-args node)))
                  (make-primcall (term-src node)
                    (primcall-prim node)
                    args*)
                  node))]
            [(proc? node)
              (let ([body* (walk (proc-body node))])
                (if (not (eq? body* (proc-body node)))
                  (make-proc (term-src node)
                    (proc-args node)
                    body*
                    (proc-meta node)
                    (proc-ids node))
                  node))]
            [(linklet-term? node)
              (let ([body* (walk (linklet-term-body node))])
                (if (not (eq? body* (linklet-term-body node)))
                  (make-linklet-term (term-src node)
                    (linklet-term-name node)
                    (linklet-term-imports node)
                    (linklet-term-exports node)
                    (linklet-term-slots node)
                    body*
                    (linklet-term-meta node))
                  node))]
            [(values? node)
              (unless (list? (values-values node))
                (assertion-violation 'fold "malformed values" (values-values node) (term-src node)))
              (let ([vals* (map walk (values-values node))])
                (if (not (same-contents? vals* (values-values node)))
                  (make-values (term-src node)
                    vals*)
                  node))]
            [(sequence? node)
              (let* ([head* (walk (sequence-head node))]
                    [tail* (walk (sequence-tail node))])
                (if (not (and (eq? head* (sequence-head node))
                         (eq? tail* (sequence-tail node))))
                  (make-sequence (term-src node)
                    head*
                    tail*)
                  node))]
            [(wcm? node)
              (let* ([key* (walk (wcm-key node))]
                    [mark* (walk (wcm-mark node))]
                    [result* (walk (wcm-result node))])
                (if (not (and (eq? key* (wcm-key node))
                         (eq? mark* (wcm-mark node))
                         (eq? result* (wcm-result node))))
                  (make-wcm (term-src node)
                    key*
                    mark*
                    result*)
                  node))]
            [else (error 'pre-post-order "unknown TreeIL term" node)])))))

  (define (post-order f x)
    (pre-post-order (lambda (x) x) f x))
  (define (pre-order f x)
    (pre-post-order f (lambda (x) x) x)))