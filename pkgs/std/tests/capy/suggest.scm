;; The help for an unbound name gives the same close names as comparing the name with every
;; visible one.
(import (rnrs) (srfi 64) (core suggest))

(test-begin "suggest")

(define (symbol-length s) (string-length (symbol->string s)))

;; The first three close names by (distance, name), found by comparing against every name.
(define (reference name candidates)
  (let* ([len (string-length name)]
         [limit (max 1 (div len 3))]
         [found (filter values
                  (map (lambda (c)
                         (let ([cand (symbol->string c)])
                           (and (<= (abs (- (string-length cand) len)) limit)
                             (not (string=? cand name))
                             (let ([d (levenshtein name cand)])
                               (and (<= d limit) (cons d cand))))))
                    candidates))]
         [sorted (list-sort (lambda (a b)
                              (or (< (car a) (car b))
                                (and (= (car a) (car b)) (string<? (cdr a) (cdr b)))))
                   found)])
    (map cdr (if (> (length sorted) 3) (list-head sorted 3) sorted))))

(define (list-head l n) (if (or (null? l) (zero? n)) '() (cons (car l) (list-head (cdr l) (- n 1)))))

(define (similar-line helps)
  (find (lambda (h) (or (string-prefix? "a binding with a similar" h) (string-prefix? "bindings with similar" h))) helps))

(define (string-prefix? prefix s)
  (and (>= (string-length s) (string-length prefix)) (string=? (substring s 0 (string-length prefix)) prefix)))

(define (expected-line names)
  (cond
    [(null? names) #f]
    [(null? (cdr names)) (string-append "a binding with a similar name exists: `" (car names) "`")]
    [else
      (string-append "bindings with similar names exist: "
        (let loop ([names names] [out ""])
          (if (null? names)
            out
            (loop (cdr names) (string-append out (if (string=? out "") "" ", ") "`" (car names) "`")))))]))

(define words
  '(length lengths list-length vector-length string-length list-tail list-ref list-copy append append! reverse
    hashtable-ref hashtable-set! hashtable-update! hashtable-delete! make-hashtable assoc assq assv
    string-append string-copy string-copy! substring string-upcase string-downcase char-upcase
    call-with-output-file call-with-input-file with-output-to-file open-input-file open-output-file
    display displayln write newline lenght a ab abc abcd x y xs ys map for-each filter fold-left fold-right
    vector-map vector-for-each vector-fill! vector-grow))

(define names
  '(lenght lengthh strng-append hashtable-rf vectr-map appnd rever foo a abd call-with-output-fil dispaly
    list-lenth stringlength vector-fil! hashtble-set!))

(test-group "the same names as the full comparison"
  (for-each
    (lambda (name)
      (test-equal (symbol->string name)
        (expected-line (reference (symbol->string name) words))
        (similar-line (suggest-unbound name words))))
    names))

(test-group "a unit's names"
  (let ([visible (list 'string-append 'string-copy 'vector)])
    (test-equal "the answer for a name does not change when it is asked again"
      (suggest-unbound 'strng-append visible)
      (suggest-unbound 'strng-append visible))
    (test-equal "a name with no close one"
      #f
      (similar-line (suggest-unbound 'zzzzzzzz visible)))
    (test-equal "a new list of names is indexed again"
      "a binding with a similar name exists: `string-append`"
      (similar-line (suggest-unbound 'strng-append (list 'string-append))))
    (test-equal "the name itself is not offered"
      #f
      (similar-line (suggest-unbound 'vector visible)))))

(test-group "bounded distance"
  (test-equal "the distance" 3 (levenshtein "kitten" "sitting"))
  (test-equal "of empty strings" 3 (levenshtein "" "abc"))
  (test-equal "equal" 0 (levenshtein "same" "same")))

(test-end "suggest")
