;;; What the expander tells about code without the caller reading a form: `read-unit-header`,
;;; `top-level-definition?` and `form-calls?`. They are psyntax's, found when called, since a program
;;; linked without the expander lacks them. (capy headers) reads headers for such a program.

(library (core expander)
  (export read-unit-header
    unit-header-kind unit-header-requires unit-header-libraries unit-header-imports
    library-header-name library-header-span library-header-imports library-header-exports
    import-ref-name import-ref-span
    top-level-definition? form-calls?)
  (import (capy))

  (define-syntax-rule (define-psyntax-procedure name ...)
    (begin
      (define (name . arguments)
        (apply (instance-ref (library-instance (root-library-registry) '(boot psyntax-exp)) 'name)
          arguments))
      ...))

  (define-psyntax-procedure read-unit-header
    unit-header-kind unit-header-requires unit-header-libraries unit-header-imports
    library-header-name library-header-span library-header-imports library-header-exports
    import-ref-name import-ref-span
    top-level-definition? form-calls?)
)
