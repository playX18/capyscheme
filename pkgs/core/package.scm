;; The runtime's own libraries. core imports nothing outside of itself (`no-std`), see
;; scripts/check-layering.scm.
(package
  (name core)
  (version "4.0.0")
  (edition r6rs)
  (provides (core) (core *) (boot *) (capy) (|#%capy|))
  (source "src")
  (dependencies)
  (no-std #t)
    ;; Compiled by the Rust expander (psyntax is not there yet): the boot driver, the linker and
    ;; the boot files `init` requires. The other boot files are psyntax's.
  (boot-expander "boot/linker.scm" "boot/init.scm" "boot/main.scm"))
