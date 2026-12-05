(library (core conditions)

  (export define-condition-type
    condition
    simple-conditions
    condition?
    condition-predicate
    condition-accessor
    &condition
    &message
    make-message-condition
    message-condition?
    condition-message
    &warning
    make-warning
    warning?
    &serious
    make-serious-condition
    serious-condition?
    &error
    make-error
    error?
    &violation
    make-violation
    violation?
    &assertion
    make-assertion-violation
    assertion-violation?
    &irritants
    make-irritants-condition
    irritants-condition?
    condition-irritants
    &who
    make-who-condition
    who-condition?
    condition-who
    &non-continuable
    make-non-continuable-violation
    non-continuable-violation?
    &implementation-restriction
    make-implementation-restriction-violation
    implementation-restriction-violation?
    &source
    make-source-condition
    source-condition?
    condition-source-file
    condition-source-line
    condition-source-column
    condition-sourcev
    &lexical
    make-lexical-violation
    lexical-violation?
    &syntax
    make-syntax-violation
    syntax-violation?
    syntax-violation-form
    syntax-violation-subform
    &diagnostic-info
    make-diagnostic-info-condition
    diagnostic-info-condition?
    condition-diagnostic-code
    condition-diagnostic-labels
    condition-diagnostic-notes
    condition-diagnostic-helps
    condition-diagnostic-suggestions
    &compilation-errors
    make-compilation-errors-condition
    compilation-errors-condition?
    condition-compilation-diagnostics
    &expansion-trace
    make-expansion-trace-condition
    expansion-trace?
    condition-expansion-trace
    &undefined
    make-undefined-violation
    undefined-violation?
    &marks
    make-marks-condition
    marks-condition?
    condition-marks)

  (import (core primitives)
    (core syntax-case)
    (core records))

  (define-syntax define-condition-type
    (lambda (x)
      (syntax-case x ()
        ((_ type-name supertype
            make-name
            pred-name
            (cond-fields cond-accessors)
            ...)
          (with-syntax (((rec-accessors ...) (generate-temporaries (syntax (cond-fields ...)))))
            (syntax (begin
                     (define-record-type (type-name make-name temp)
                       (parent supertype)
                       (nongenerative)
                       (fields (immutable cond-fields rec-accessors) ...))
                     (define pred-name
                       (condition-predicate (record-type-descriptor type-name)))
                     (define cond-accessors
                       (condition-accessor (record-type-descriptor type-name) rec-accessors))
                     ...
                     (declare-role type-name condition-type (parent supertype))
                     (declare-role pred-name predicate (record type-name))
                     (declare-role cond-accessors accessor (record type-name) (field 'cond-fields))
                     ...))))))))
