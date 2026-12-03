;;; Classes, generics and methods across a reload.

(import (srfi 64) (rnrs) (rnrs eval) (except (capy) filter for-all fxmod partition |#%app|) (core parameters) (core reload))

(define dir
  (string-append (or (getenv "TMPDIR") "/tmp") "/capy-reload-classes-"
    (number->string (random 1000000000))))

(create-directory dir)

(define (put! name form)
  (let ([path (string-append dir "/" name ".sls")])
    (when (file-exists? path) (delete-file path))
    (call-with-output-file path
      (lambda (port) (write form port)))))

;; The library `(rc-shapes)`: the class `<crate>` with the slot specs SLOTS, and the forms
;; METHODS.
(define (put-shapes! generic slots . methods)
  (put! "rc-shapes"
    `(library (rc-shapes)
       (export <crate> area describe crate-side)
       (import (rnrs)
         (only (capy) define-class define-generic define-method make slot-ref <fixnum> <char>
           <string>))
       ,generic
       (define-generic describe)
       (define-class <crate> () ,slots)
       ,@methods)))

;; A library that adds methods to the generics it imports.
(define (put-user! . methods)
  (put! "rc-user"
    `(library (rc-user)
       (export user)
       (import (rnrs) (rc-shapes) (only (capy) define-method <bool>))
       (define user 'user)
       ,@methods)))

(define (env) (environment '(rnrs) '(rc-shapes) '(rc-user)))
(define (ref name) (eval name (env)))
(define (call name . args) (apply (ref name) args))

(define (raises? thunk)
  (guard (c [#t #t])
    (thunk)
    #f))

(define area-generic '(define-generic area))
(define side-slot '(side #:init-keyword #:side #:accessor crate-side))
(define color-slot '(color #:init-value 'red))

(define area-1 '(define-method (area (b <crate>)) (* (crate-side b) (crate-side b))))
(define area-2 '(define-method (area (b <crate>)) (* 2 (crate-side b) (crate-side b))))
(define describe-box '(define-method (describe (b <crate>)) #:locked "box"))
(define describe-integer '(define-method (describe (n <fixnum>)) "integer"))
(define describe-boolean '(define-method (describe (b <bool>)) "boolean"))

(put-shapes! area-generic (list side-slot) area-1 describe-box describe-integer)
(put-user! describe-boolean)

(parameterize ([compile-output-directory dir])
  (test-group "reload-classes.scm"
    (define crate-class (ref '<crate>))
    (define area0 (ref 'area))
    (define describe0 (ref 'describe))
    (define box (make crate-class #:side 3))

    ; added by code that no reload evaluates again
    (define-method (describe0 (s <string>)) "string")

    (test-equal 9 (area0 box))
    (test-equal "box" (describe0 box))
    (test-equal "integer" (describe0 1))
    (test-equal "boolean" (describe0 #t))

    (test-group "a method changes, one is removed, a slot is added"
      (put-shapes! area-generic (list side-slot color-slot) area-2 describe-box)
      (reload)
      (test-assert "the same generic" (eq? area0 (ref 'area)))
      (test-assert "the instance is of the redefined class"
        (eq? (class-of box) (ref '<crate>)))
      (test-assert "which replaces the old one" (%class-redefined? crate-class))
      (test-equal 18 (area0 box))
      (test-equal "the instance has the new slot" 'red (slot-ref box 'color))
      (test-equal "and kept the old one" 3 (slot-ref box 'side))
      (test-assert "the removed method is gone" (raises? (lambda () (describe0 1))))
      (test-equal "a locked method is defined again" "box" (describe0 box))
      (test-equal "a method added from outside stays" "string" (describe0 "s"))
      (test-equal "a dependent's method stays" "boolean" (describe0 #t)))

    (test-group "a dependent removes its method"
      (put-user!)
      (reload)
      (test-assert (raises? (lambda () (describe0 #t))))
      (test-equal 18 (area0 box)))

    (test-group "a reload that fails"
      (define methods-before (length (generic-methods describe0)))
      (put-shapes! area-generic (list side-slot '(extra #:init-value 1)) area-1
        '(define-method (describe (c <char>)) "char")
        '(define-method (describe (b <crate>)) "changed")
        '(error 'rc-shapes "no"))
      (test-assert (raises? reload))
      (test-equal 18 (area0 box))
      (test-equal 'red (slot-ref box 'color))
      (test-assert "no slot of the failed definition"
        (raises? (lambda () (slot-ref box 'extra))))
      (test-assert "no method it added" (raises? (lambda () (describe0 #\a))))
      (test-assert (eq? (class-of box) (ref '<crate>)))
      (test-equal "box" (describe0 box))
      (test-equal "string" (describe0 "s"))
      (test-equal methods-before (length (generic-methods describe0))))

    (test-group "reloading many times"
      (put-shapes! area-generic (list side-slot color-slot) area-2 describe-box)
      (reload)
      (let ([count (length (generic-methods describe0))])
        (do ([i 0 (+ i 1)])
          ((= i 8))
          (put-shapes! area-generic (list side-slot color-slot)
            (if (odd? i) area-1 area-2)
            describe-box)
          (reload)
          (area0 box))
        (test-equal 9 (area0 box))
        (test-equal count (length (generic-methods describe0)))
        (test-assert (eq? (class-of box) (ref '<crate>)))
        (test-equal 3 (slot-ref box 'side))))

    (test-group "a changed generic definition makes a new generic"
      (put-shapes! '(define-generic area 1) (list side-slot color-slot) area-1 describe-box)
      (reload)
      (test-assert (not (eq? area0 (ref 'area))))
      (test-equal 9 (call 'area box))
      (test-equal "whoever holds the old one can still call it" 9 (area0 box)))))
