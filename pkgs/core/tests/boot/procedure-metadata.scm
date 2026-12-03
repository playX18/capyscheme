(import (core) (only (capy)
      procedure-documentation procedure-name procedure-sourcev) (except (srfi 13) string->list string-copy string-downcase string-fill! string-for-each string-hash string-titlecase string-upcase) (srfi 64))

(test-begin "procedure-metadata")

(test-group "native metadata"
  (test-assert "native metadata keys are symbols"
    (symbol? (caar (procedure-properties car))))
  (test-assert "native documentation reachable"
    (string? (procedure-documentation car)))
  (test-assert "native property lookup by symbol"
    (string? (procedure-property car 'documentation)))
  (test-assert "native documentation keeps user docs"
    (string-contains (procedure-documentation procedure-property) "procedure-property"))
  (test-assert "native source reachable"
    (vector? (procedure-sourcev car))))

(test-group "scheme metadata"
  (define (documented x)
    "Adds one."
    (+ x 1))
  (define (undocumented x)
    (+ x 1))
  (test-equal "scheme documentation"
    (procedure-documentation documented) "Adds one.")
  (test-equal "scheme name"
    (procedure-name documented) 'documented)
  (test-equal "missing scheme documentation is #f"
    (procedure-documentation undocumented) #f))

(test-end "procedure-metadata")
