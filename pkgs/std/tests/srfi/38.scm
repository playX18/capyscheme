;;; Adapted from the SRFI 38 smoke test (old Capy port).
(import (scheme base) (scheme write)
  (srfi 64)
  (srfi 38))

(test-begin "srfi 38")

(define (->string x)
  (let ((out (open-output-string)))
    (write-with-shared-structure x out)
    (get-output-string out)))
(define (from-string s)
  (read-with-shared-structure (open-input-string s)))

(test-group "plain data"
  (test-equal "(1 (2 . 3) \"s\" #(4))" (->string '(1 (2 . 3) "s" #(4))))
  (test-equal '(1 (2 . 3) "s" #(4)) (from-string "(1 (2 . 3) \"s\" #(4))")))

(test-group "shared structure"
  (define shared (list 'a 'b))
  (define with-shared (list shared shared 'c))
  (define wout (->string with-shared))
  (test-equal "(#0=(a b) #0# c)" wout)
  (define back (from-string wout))
  (test-equal '((a b) (a b) c) back)
  (test-assert (eq? (car back) (cadr back))))

(test-group "cycles"
  (define cyc (list 1 2))
  (set-cdr! (cdr cyc) cyc)
  (test-equal "#0=(1 2 . #0#)" (->string cyc))
  (let ((r (from-string "#0=(1 2 . #0#)")))
    (test-assert (and (equal? (car r) 1) (equal? (cadr r) 2) (eq? (cdr (cdr r)) r)))))

(test-group "shared vectors"
  (define sv (vector 1 2))
  (test-equal "(#0=#(1 2) #0#)" (->string (list sv sv)))
  (test-assert (let ((r (from-string "(#0=#(1 2) #0#)"))) (eq? (car r) (cadr r))))
  (test-assert (let* ((r (from-string "#0=#(1 #0#)")))
                 (and (= (vector-ref r 0) 1) (eq? (vector-ref r 1) r)))))

(test-group "bytevectors, characters and quoting"
  (test-equal "#u8(1 2 255)" (->string #u8(1 2 255)))
  (test-equal #u8(1 2 255) (from-string "#u8(1 2 255)"))
  (test-equal '(#\a #\space #\newline) (from-string "(#\\a #\\space #\\newline)"))
  (test-equal '(quote a) (from-string "'a"))
  (test-equal '(quasiquote (b (unquote c) (unquote-splicing d)))
    (from-string "`(b ,c ,@d)"))
  (test-equal '(1 . 2) (from-string "(1 . 2)"))
  (test-equal '(#t #f) (from-string "(#t #f)")))

(test-group "errors"
  (test-error (from-string "#9#")))

(test-end "srfi 38")
