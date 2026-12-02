;; Where inlined code came from, for backtraces and debuggers.
;;
;; In a debug build a source vector of inlined code has a tenth field, the link
;; `#(name call-source definition-source)`: the code ran in the procedure `name`,
;; which was called at `call-source` and inlined there. `call-source` has a link
;; of its own when the caller was inlined too. Passes that copy source vectors
;; keep the chain, and so does the compiled file.
;;
;; Only the debug levels that inline, 2 and 3, record chains. The instructions
;; are those of a build without debug information.
(library (core compiler cps inline-chain)
  (export record-inlining!)
  (import (core) (capy) (core compiler cps graph))

  (define source-fields 9)

  (define (record-chains?)
    (let ([level (compile-debug-level)])
      (and level (>= level 2))))

  (define (source-vector? x)
    (and (vector? x) (>= (vector-length x) source-fields)))

  ;; SOURCE with the link `#(NAME CALL DEF)` at the outer end of its chain.
  (define (extend-chain source name call def)
    (let ([extended (make-vector (+ source-fields 1) #f)])
      (do ([i 0 (+ i 1)]) ((= i source-fields))
        (vector-set! extended i (vector-ref source i)))
      (vector-set! extended source-fields
        (if (> (vector-length source) source-fields)
          (let ([link (vector-ref source source-fields)])
            (vector (vector-ref link 0)
              (let ([outer (vector-ref link 1)])
                (if (source-vector? outer)
                  (extend-chain outer name call def)
                  outer))
              (vector-ref link 2)))
          (vector name call def)))
      extended))

  ;; Records that the terms under LINK are the body of the procedure NAME,
  ;; defined at DEF, inlined at the call whose source is CALL. Continuations
  ;; are part of that body. Procedures bound inside it are not: their frames
  ;; are their own.
  (define (record-inlining! g link name call def)
    (when (and name (record-chains?))
      (let ([relocated (make-eq-hashtable)])
        (define (relocate source)
          (if (source-vector? source)
            (or (hashtable-ref relocated source #f)
              (let ([new (extend-chain source name call def)])
                (hashtable-set! relocated source new)
                new))
            source))
        (define (walk link)
          (let ([term (read-term-link g link)])
            (when term
              (let* ([data (graph-term g term)]
                     [kind (term-kind data)])
                (term-source-set! data (relocate (term-source data)))
                (cond
                  [(k-let-val? kind)
                    (let ([expr (read-expr-link g (k-let-val-expr kind))])
                      (when expr
                        (let ([data (graph-expr g expr)])
                          (expr-source-set! data (relocate (expr-source data))))))
                    (walk (k-let-val-body kind))]
                  [(k-fix? kind) (walk (k-fix-body kind))]
                  [(k-letk? kind)
                    (for-each
                      (lambda (function-link)
                        (let ([function (read-function-link g function-link)])
                          (when function
                            (walk (function-body (graph-function g function))))))
                      (function-links-slice g (k-letk-functions kind)))
                    (walk (k-letk-body kind))]
                  [(k-if? kind)
                    (walk (k-if-then kind))
                    (walk (k-if-else kind))]
                  [else #f])))))
        (walk link))))
)
