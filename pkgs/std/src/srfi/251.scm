;;; SRFI 251: Mixing groups of definitions with expressions within bodies.
;;;
;;; The SRFI adds no bindings. It allows definitions to follow expressions in a body, which
;;; Capy's body expander already accepts, so this library exports nothing. The tests in
;;; pkgs/std/tests/srfi/251.scm exercise the rule.
;;;
;;; Deviations from the specification: none known.
(library (srfi 251)
  (export)
  (import (rnrs)))
