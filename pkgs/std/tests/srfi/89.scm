;;; Ported from the SRFI 89 smoke test, with cases from the SRFI document.
(import (scheme base) (srfi 64) (srfi 89))

(test-begin "srfi 89")

(test-group "optional positional parameters"
  (define* (f a (b #f)) (list a b))
  (test-equal '(1 #f) (f 1))
  (test-equal '(1 2) (f 1 2))
  (test-error "too many arguments" #t (f 1 2 3)))

(test-group "named parameters"
  (define* (g a (b a) (key: k (* a b))) (list a b k))
  (test-equal '(3 3 9) (g 3))
  (test-equal '(3 4 12) (g 3 4))
  (test-equal '(3 4 5) (g 3 4 'key: 5))
  (test-error "dangling keyword" #t (g 3 4 'key:))
  (test-error "unknown keyword" #t (g 3 4 'zoo: 5))
  (test-error "duplicate keyword" #t (g 3 4 'key: 5 'key: 6)))

(test-group "rest parameters"
  (define* (h1 a (key: k #f) . r) (list a k r))
  (test-equal '(7 #f ()) (h1 7))
  (test-equal '(7 #f (8 9 10)) (h1 7 8 9 10))
  (test-equal '(7 8 (9 10)) (h1 7 'key: 8 9 10))
  (test-error "unknown keyword with rest" #t (h1 7 'key: 8 'zoo: 9))
  (define* (h2 (key: k #f) a . r) (list a k r))
  (test-equal '(7 #f ()) (h2 7))
  (test-equal '(7 #f (8 9 10)) (h2 7 8 9 10))
  (test-equal '(9 8 (10)) (h2 'key: 8 9 10))
  (test-error "unknown keyword before positional" #t (h2 'key: 8 'zoo: 9)))

(test-group "SRFI document example: styled HTML"
  (define absent (list 'absent))
  (define (element tag content . attributes)
    (list "<" tag attributes ">" content "</" tag ">"))
  (define (attribute name value)
    (if (eq? value absent) '() (list " " name "=" value)))
  (define (make-html-styler tag)
    (lambda* ((id: id absent)
              (class: class absent)
              . content)
      (element tag content
               (attribute "id" id)
               (attribute "class" class))))
  (define html-i (make-html-styler "i"))
  (test-equal '("<" "i" ((" " "id" "=" water) (" " "class" "=" molecule))
                ">" ("H2O") "</" "i" ">")
              (html-i 'id: 'water 'class: 'molecule "H2O")))

(test-group "required named parameters and plain lambda*"
  (define* (req-named (key: k) a) (list a k))
  (test-equal '(1 2) (req-named 'key: 2 1))
  (test-error "missing required keyword" #t (req-named 1))
  (test-equal '(1 2 (3)) ((lambda* (a b . r) (list a b r)) 1 2 3))
  (test-equal '(9) ((lambda* args args) 9)))

(test-end "srfi 89")
