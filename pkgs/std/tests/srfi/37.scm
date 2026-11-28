;;; Adapted from the SRFI 37 smoke test (old Capy port). The old option-ref cases are dropped
;;; because option-ref is not part of the SRFI.
(import (scheme base) (scheme cxr)
  (srfi 64)
  (srfi 37))

(test-begin "srfi 37")

(define options
  (list (option '(#\a "all") #f #f
                (lambda (opt name arg opts)
                  (values (cons (list 'all name arg) opts))))
        (option '(#\o "output") #t #f
                (lambda (opt name arg opts)
                  (values (cons (list 'output name arg) opts))))
        (option '(#\v) #f #t
                (lambda (opt name arg opts)
                  (values (cons (list 'verbose name arg) opts))))))

(define (unrecognized opt name arg opts)
  (values (cons (list 'unknown name arg) opts)))
(define (operand op opts)
  (values (cons (list 'operand op) opts)))

(test-group "mixed short, long, operands and --"
  (define-values (seen)
    (args-fold '("-a" "-oout" "file1" "--output" "f2" "--" "-a" "-z" "file3")
               options unrecognized operand '()))
  (test-equal '((all #\a #f) (output #\o "out") (operand "file1")
                (output "output" "f2") (operand "-a") (operand "-z")
                (operand "file3"))
    (reverse seen)))

(test-group "grouped shorts and long with ="
  (define-values (seen2)
    (args-fold '("-va" "-a" "x" "--output=o2" "y") options unrecognized operand '()))
  (test-equal '((verbose #\v "a") (all #\a #f) (operand "x")
                (output "output" "o2") (operand "y"))
    (reverse seen2)))

(test-group "optional argument and unknown long option"
  (define-values (seen3)
    (args-fold '("-vhigh" "--bogus" "plain") options unrecognized operand '()))
  (test-equal '((verbose #\v "high") (unknown "bogus" #f) (operand "plain"))
    (reverse seen3))
  (define-values (seen4)
    (args-fold '("-v" "x") options unrecognized operand '()))
  (test-equal '((verbose #\v #f) (operand "x")) (reverse seen4)))

(test-group "a lone dash is an operand"
  (define-values (seen5)
    (args-fold '("-") options unrecognized operand '()))
  (test-equal '((operand "-")) (reverse seen5)))

(test-group "seeds"
  (test-equal 2 (args-fold '("p" "q") options unrecognized (lambda (op n) (+ n 1)) 0))
  (test-equal 0 (args-fold '() options unrecognized operand 0)))

(test-group "errors"
  (test-error (args-fold '("-o") options unrecognized operand '()))
  (test-error (args-fold '(1) options unrecognized operand '())))

(test-group "accessors"
  (test-equal '(#\a "all") (option-names (car options)))
  (test-equal #t (option-required-arg? (cadr options)))
  (test-equal #t (option-optional-arg? (caddr options)))
  (test-equal #f (option-required-arg? (car options))))

(test-end "srfi 37")
