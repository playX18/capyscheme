;; The self-hosted compiler: preprocessed Tree IL -> GCPS ->
;; optimized GCPS -> CFG/SSA -> bytecode -> program datum / FASL.

(library (core compiler pipeline)
  (export preprocess-il compile-preprocessed-il compile-il-to-program compile-il-to-file
          compile-il-to-bytevector compile-il-to-thunk)
  (import (core) 
    (core compiler listing)
    (core compiler tree-il primitives)
    (core compiler tree-il fix-letrec)
    (core compiler tree-il well-known-procs)
    (core compiler tree-il assignment-elimination)
    (core compiler cps convert)
    (core compiler cps graph)
    (except (core compiler cps pretty) render-value)
    (core compiler cps optimize)
    (core compiler cfg pretty)
    (core compiler bytecode lower)
    (core compiler object))

  (define (profile-phase name thunk)
    (let ([flag (getenv "CAPY_PROFILE_PASSES")])
      (if (and flag (not (equal? flag "")))
        (let ([t0 (microsecond)])
          (call-with-values thunk
            (lambda results
              (let ([t1 (microsecond)])
                (display
                  (string-append ";; PERF (capy) phase=" name " elapsed_ms="
                    (number->string (quotient (- t1 t0) 1000)) "\n")
                  (current-error-port))
                (apply values results)))))
        (thunk))))

  (define (preprocess-il il)
    (eliminate-assignments
      (expand-well-known-procs
        (fix-letrec
          (expand-primitives
            (resolve-primitives il #f))))))

  ;; => (values compiled-program gcps-sections gcps-opt-sections ssa-sections); the sections are #f
  ;; unless DUMP?
  (define (lower il dump?)
    (let* ([gp (profile-phase "scheme.gcps.convert" (lambda () (cps-toplevel il)))]
           [gcps (and dump?
                   (let ([g (graph-function-program-graph gp)])
                     (render-graph-sections g (read-term-link g (graph-function-program-root gp)))))]
           [opt (profile-phase "scheme.gcps.optimize"
                  (lambda () (optimize-graph-func-to-ssa gp dump?)))]
           [ssa (optimized-program-ssa opt)]
           [ssa-sections (and dump? (render-program-sections ssa))]
           [program (profile-phase "scheme.bytecode" (lambda () (compile-program ssa)))])
      (values program gcps (optimized-program-graph-cps opt) ssa-sections)))

  (define (compile-il-to-program il)
    (let-values ([(program gcps gcps-opt ssa) (lower il #f)]) program))

  ;; The compiled program as a datum, and with DUMP? the stages as text and as sections: `gcps`,
  ;; `gcps-opt` and `ssa` (the CFG) and their `-sections`.
  (define (compile-preprocessed-il il dump?)
    (let-values ([(program gcps gcps-opt ssa) (lower il dump?)])
      (define (text sections)
        (and sections (sections->string sections)))
      (list (cons 'gcps (text gcps))
            (cons 'gcps-opt (text gcps-opt))
            (cons 'ssa (and ssa (string-append (text ssa) "\n")))
            (cons 'gcps-sections gcps)
            (cons 'gcps-opt-sections gcps-opt)
            (cons 'ssa-sections ssa)
            (cons 'program (program->datum program))
            (cons 'directory (directory-header il)))))

  (define (compile-il-to-file il output-file)
    (write-compiled-program (compile-il-to-program il) il output-file))

  (define (compile-il-to-bytevector il)
    (compiled-program->bytevector (compile-il-to-program il) il))

  (define (compile-il-to-thunk il)
    (load-compiled-program (compile-il-to-program il) il))
)
