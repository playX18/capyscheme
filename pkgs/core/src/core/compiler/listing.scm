;; The text of a compiler stage as rows, each with the source it stands for, so a view can link
;; a line of the listing to the code it came from without reading the text again. A section is
;; the rows of one procedure, with its source; a stage is a list of sections.

(library (core compiler listing)
  (export make-row row? row-text row-source
          make-section section? section-source section-rows
          rows->string sections->rows sections->string datum->rows)
  (import (core))

  (define-record-type row (fields text source))
  (define-record-type section (fields source rows))

  (define (rows->string rows)
    (apply string-append (map (lambda (r) (string-append (row-text r) "\n")) rows)))

  (define (sections->rows sections)
    (apply append (map section-rows sections)))

  (define (sections->string sections)
    (rows->string (sections->rows sections)))

  (define (join strings separator)
    (if (null? strings)
      ""
      (fold-left (lambda (acc s) (string-append acc separator s)) (car strings) (cdr strings))))

  (define (quoted? datum)
    (and (pair? datum) (eq? (car datum) 'quote) (pair? (cdr datum)) (null? (cddr datum))))

  (define (atom-text datum)
    (cond
      [(symbol? datum) (symbol->string datum)]
      [else (call-with-string-output-port (lambda (port) (write datum port)))]))

  ;; DATUM as rows, one per list that SOURCE-OF gives a source and per atom among its siblings.
  ;; A list that has no source and holds only atoms stays on the row of its parent, as does a
  ;; quotation; the first element of a list is on the row of its opening parenthesis.
  (define (datum->rows datum source-of)
    (define (atomic? d)
      (or (not (pair? d))
        (quoted? d)
        (and (list? d) (not (source-of d)) (for-all atomic? d))))

    (define (text-of d)
      (cond
        [(and (pair? d) (not (quoted? d)))
          (string-append "(" (join (map text-of d) " ") ")")]
        [else (atom-text d)]))

    (define (append-to-last rows suffix)
      (let ([last-row (car (reverse rows))])
        (append (reverse (cdr (reverse rows)))
          (list (make-row (string-append (row-text last-row) suffix) (row-source last-row))))))

    (define (indent n text) (string-append (make-string n #\space) text))

    (define (layout d depth lead inherited)
      (cond
        [(atomic? d) (list (make-row (indent depth (string-append lead (text-of d))) inherited))]
        [(not (list? d)) (list (make-row (indent depth (string-append lead (atom-text d))) inherited))]
        [else
          (let* ([source (or (source-of d) inherited)]
                 [atoms (let take ([items d] [out '()])
                          (if (and (pair? items) (atomic? (car items)))
                            (take (cdr items) (cons (car items) out))
                            (reverse out)))]
                 [rest (list-tail d (length atoms))])
            (if (null? atoms)
              (let ([first-rows (layout (car d) depth (string-append lead "(") source)])
                (append-to-last
                  (append first-rows
                    (apply append (map (lambda (e) (layout e (+ depth 1) "" source)) (cdr d))))
                  ")"))
              (append-to-last
                (cons (make-row (indent depth (string-append lead "(" (join (map text-of atoms) " "))) source)
                  (apply append (map (lambda (e) (layout e (+ depth 2) "" source)) rest)))
                ")")))]))

    (layout datum 0 "" #f))
)
