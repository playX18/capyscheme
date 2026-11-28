;;; Tests for SRFI 10 (#,() external constructors). Based on the old smoke test and the SRFI text.
(import (rnrs) (srfi 64) (srfi 10))

(define (read-string s)
  (read-tagged-datum (open-string-input-port s)))

(test-begin "srfi 10")

(test-group "registry"
  (define-reader-ctor 'point (lambda (x y) (vector x y)))
  (test-equal '(point) (reader-ctor-names))
  (test-equal '#(3 4) (expand-reader-ctors '(point 3 4)))
  (test-equal '(pair #(1 2) #(3 4))
    (expand-reader-ctors '(pair (point 1 2) (point 3 4))))
  (test-equal '(unknown 1 #(2 3))
    (expand-reader-ctors '(unknown 1 (point 2 3))))
  (test-equal '(point 1 2)
    (begin (unregister-reader-ctor! 'point)
           (expand-reader-ctors '(point 1 2))))
  (test-equal '() (reader-ctor-names)))

(test-group "procedure shape"
  (define-reader-ctor 'circle (lambda (r) (list 'circle r)))
  (test-equal '(circle 5) (expand-reader-ctors '(circle 5)))
  (test-error (define-reader-ctor "point" car))
  (test-error (define-reader-ctor 'bad 5))
  (unregister-reader-ctor! 'circle))

(test-group "reading #, forms"
  (define-reader-ctor 'point (lambda (x y) (vector x y)))
  (define-reader-ctor 'make-pair cons)
  (test-equal '#(1 2) (read-string "#,(point 1 2)"))
  (test-equal '(a #(1 2) "s" #\x 12)
    (read-string "(a #,(point 1 2) \"s\" #\\x 12)"))
  (test-equal '(1 . #(3 4))
    (read-string "(1 . #,(point 3 4))"))
  (test-equal '#(1 #(0 0)) (read-string "#(1 #,(point 0 0))"))
  (test-equal '(1 . 2) (read-string "#,(make-pair 1 2)"))
  (test-equal '(#(1 2) #(3 4))
    (let ([p (open-string-input-port "#,(point 1 2) #,(point 3 4)")])
      (list (read-tagged-datum p) (read-tagged-datum p))))
  (test-equal 'done (let ([p (open-string-input-port "")])
                      (if (eof-object? (read-tagged-datum p)) 'done 'not-done)))
  (test-equal '(quote #(1 2)) (read-string "'#,(point 1 2)"))
  (test-equal 42 (read-string "42"))
  (test-equal "text" (read-string "\"text\""))
  (test-error (read-string "#,(unregistered 1 2)"))
  (unregister-reader-ctor! 'point)
  (unregister-reader-ctor! 'make-pair))

(test-end "srfi 10")
