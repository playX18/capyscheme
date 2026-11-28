;;; Cases from the SRFI 212 text, in SRFI 64 form.
(import (rnrs) (srfi 64) (srfi 212))

(test-begin "srfi 212")

(define *important-global-variable* '())

(define (setup!)
  (alias ls *important-global-variable*)
  (set! ls (cons 1 ls))
  (set! ls (cons 2 ls)))

(test-group "global alias"
  (setup!)
  (test-equal '(2 1) *important-global-variable*))

(define glob 1)
(alias aglob glob)

(test-group "reads and writes share a location"
  (test-equal 1 aglob)
  (set! aglob 7)
  (test-equal 7 glob)
  (test-equal 7 aglob))

(test-group "local alias"
  (let ((y 10))
    (alias x y)
    (set! x 20)
    (test-equal '(20 20) (list x y))))

(test-group "alias of an identifier that is later rebound"
  (let ((y +))
    (alias x y)
    (let ((y *))
      (test-equal 3 (x 1 2)))))

(test-group "injected binding"
  (test-equal 3
    (let ((y 1))
      (let-syntax ((inject-y
                    (syntax-rules ()
                      ((inject-y x) (alias x y)))))
        (let ((y 2))
          (inject-y x)
          (set! x (* 3 x)))
        y))))

(test-end "srfi 212")
