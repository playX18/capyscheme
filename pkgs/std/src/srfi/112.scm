;;; SRFI 112: Environment inquiry.
;;;
;;; Every procedure is a runtime primitive: the implementation name and version, the
;;; architecture the runtime was built for (`aarch64`, `x86_64`), and the kernel name and
;;; release from `uname`. `machine-name` is the host name.
;;;
;;; Deviations from the specification: none known.
(library (srfi 112)
  (export implementation-name implementation-version cpu-architecture machine-name
    os-name os-version)
  (import
    (only (capy) implementation-name implementation-version cpu-architecture os-name
      os-version)
    (rename (only (capy) gethostname) (gethostname machine-name))))
