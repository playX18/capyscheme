;; Records shared by the Scheme bytecode lowering and the encoder.
;;
;; compiled-program    procedures (non-clause ones in program order, then one per case
;;                     group), entry (index into procedures)
;; compiled-procedure  insns: symbolic instructions, input of `encode-procedure!`
;;   code-id           (gf . n) / (cg . n) as in the CFG IR
;;   constants         in pool index order: (value . v) a Scheme value, (code . id) another
;;                     procedure's code block, (cell . key) the shared cache cell of key
;;   pool              u32 words: liveness masks and switch / case tables, displacement
;;                     words patched after encoding
;;   arity             raw CodeArity: n, -(required+1) variadic, i32 minimum for case-lambda
;;   spans             deduplicated span values referenced by srcmap
;;   srcmap            `src-run`s in increasing offset order
;;   code atom-offsets metadata-counts  set by `encode-procedure!`; atom-offsets has one
;;                     byte offset per insn (a label: that of the next insn), then code length
;;   metadata-counts   u32 per metadata kind: link count of its opcode
;; src-run             byte range [start, start+len) of the code; flags: 1 = synthetic;
;;                     span: 1-based index into `spans` (0 = none)

(library (core compiler bytecode types)
  (export
    make-compiled-program compiled-program? compiled-program-procedures
    compiled-program-entry
    make-compiled-procedure compiled-procedure?
    compiled-procedure-code-id compiled-procedure-insns compiled-procedure-constants
    compiled-procedure-pool compiled-procedure-arity compiled-procedure-frame-size
    compiled-procedure-name compiled-procedure-meta compiled-procedure-meta-set!
    compiled-procedure-source
    compiled-procedure-spans compiled-procedure-spans-set! compiled-procedure-srcmap compiled-procedure-srcmap-set!
    compiled-procedure-code compiled-procedure-code-set!
    compiled-procedure-atom-offsets compiled-procedure-atom-offsets-set!
    compiled-procedure-metadata-counts compiled-procedure-metadata-counts-set!
    make-src-run src-run? src-run-start src-run-len src-run-flags src-run-span
    src-run-len-set!
    src-flag-synthetic src-flag-hidden)
  (import (core) (capy))

  (define src-flag-synthetic 1)
  (define src-flag-hidden 2)

  (define-record-type compiled-program (fields procedures entry))

  (define-record-type compiled-procedure
    (fields code-id insns constants pool arity frame-size name (mutable meta) source
      (mutable spans) (mutable srcmap) (mutable code) (mutable atom-offsets) (mutable metadata-counts)))

  (define-record-type src-run
    (fields start (mutable len) flags span))
)
