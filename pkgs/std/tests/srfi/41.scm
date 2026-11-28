;;; Adapted from the SRFI 41 smoke test (old Capy port). The old `(srfi 6)` import is dropped
;;; because string ports come from (scheme base).
(import (scheme base) (scheme write) (scheme char)
  (srfi 64)
  (srfi 41))

(test-begin "srfi 41")

;; (check name got want), with the SRFI 64 argument order.
(define-syntax check
  (syntax-rules ()
    ((_ name got want) (test-equal name want got))))

;; Primitives.
(check "null?" (stream-null? stream-null) #t)
(check "stream?" (stream? stream-null) #t)
(check "not-stream?" (stream? '(1 2)) #f)
(check "pair?" (stream-pair? (stream-cons 1 stream-null)) #t)
(check "null-not-pair?" (stream-pair? stream-null) #f)
(check "car/cdr"
       (let ((s (stream-cons 1 (stream-cons 2 stream-null))))
         (list (stream-car s) (stream-car (stream-cdr s))))
       '(1 2))
(check "stream-syntax" (stream->list (stream 9 3)) '(9 3))
(check "stream-syntax-empty" (stream->list (stream)) '())
(check "head-memoized"
       (let ((n 0))
         (define s (stream-cons (begin (set! n (+ n 1)) 'h) stream-null))
         (list (stream-car s) (stream-car s) n))
       '(h h 1))
(check "head-is-lazy"
       (let ((n 0))
         (define s (stream-cons (begin (set! n (+ n 1)) 'h)
                                (stream-cons 't stream-null)))
         (list (stream-pair? (stream-cdr s)) n (stream-car s) n))
       '(#t 0 h 1))
(check "length-ignores-elements"
       (let ((n 0))
         (define s (stream-map (lambda (x) (begin (set! n (+ n 1)) x))
                               (list->stream '(1 2 3))))
         (list (stream-length s) n))
       '(3 0))
(check "car-null-raises" (guard (e (#t 'raised)) (stream-car stream-null) 'x) 'raised)
(check "match-non-stream-raises"
       (guard (e (#t 'raised)) (stream-match 42 (_ 'x)) 'x) 'raised)

;; Basic derived operations.
(check "list round trip" (stream->list (list->stream '(1 2 3))) '(1 2 3))
(check "list-count" (stream->list 2 (list->stream '(1 2 3))) '(1 2))
(check "list-non-list-raises"
       (guard (e (#t 'raised)) (list->stream 42) 'x) 'raised)
(check "nats" (stream->list (stream-take 5 (stream-from 0))) '(0 1 2 3 4))
(check "from-step" (stream->list (stream-take 4 (stream-from 1 2))) '(1 3 5 7))
(check "from-non-number-raises"
       (guard (e (#t 'raised)) (stream-from 'a) 'x) 'raised)
(check "range" (stream->list (stream-range 0 10 3)) '(0 3 6 9))
(check "range-down-default" (stream->list (stream-range 3 0)) '(3 2 1))
(check "range-non-number-raises"
       (guard (e (#t 'raised)) (stream-range 0 'a) 'x) 'raised)
(check "map" (stream->list (stream-map (lambda (x) (* x x))
                                       (stream-take 4 (stream-from 1))))
       '(1 4 9 16))
(check "map-two" (stream->list (stream-map + (list->stream '(1 2))
                                            (list->stream '(10 20))))
       '(11 22))
(check "map-no-streams-raises"
       (guard (e (#t 'raised)) (stream-map +) 'x) 'raised)
(check "filter" (stream->list (stream-take 4 (stream-filter even?
                                                            (stream-from 0))))
       '(0 2 4 6))
(check "fold-order" (stream-fold (lambda (b x) (cons x b)) '() (list->stream '(1 2 3))) '(3 2 1))
(check "append" (stream->list (stream-append (list->stream '(1 2))
                                             (list->stream '(3 4))))
       '(1 2 3 4))
(check "append-single" (stream->list (stream-append (list->stream '(1 2)))) '(1 2))
(check "append-empty" (stream->list (stream-append)) '())
(check "append-non-stream-raises"
       (guard (e (#t 'raised)) (stream-append '(1)) 'x) 'raised)
(check "concat" (stream->list (stream-take 5 (stream-concat
                                              (list->stream (list (list->stream '(1 2))
                                                                  (list->stream '(3 4 5)))))))
       '(1 2 3 4 5))
(check "concat-skips-null"
       (stream->list (stream-concat (list->stream (list stream-null
                                                        (list->stream '(7))))))
       '(7))
(check "concat-non-stream-raises"
       (guard (e (#t 'raised)) (stream-concat '(1)) 'x) 'raised)
(check "zip" (stream->list (stream-take 3 (stream-zip (stream-from 0)
                                                      (stream-from 10))))
       '((0 10) (1 11) (2 12)))
(check "zip-no-streams-raises"
       (guard (e (#t 'raised)) (stream-zip) 'x) 'raised)
(check "ref" (stream-ref (stream-from 0) 10) 10)
(check "ref-past-end-raises"
       (guard (e (#t 'raised)) (stream-ref (list->stream '(1)) 5) 'x) 'raised)
(check "drop" (stream->list (stream-take 3 (stream-drop 5 (stream-from 0))))
       '(5 6 7))
(check "drop-negative-raises"
       (guard (e (#t 'raised)) (stream-drop -1 (stream-from 0)) 'x) 'raised)
(check "take-negative-raises"
       (guard (e (#t 'raised)) (stream-take -1 (stream-from 0)) 'x) 'raised)
(check "take-while" (stream->list (stream-take-while (lambda (x) (< x 4))
                                                     (stream-from 0)))
       '(0 1 2 3))
(check "drop-while" (stream->list (stream-take 3 (stream-drop-while
                                                  (lambda (x) (< x 4))
                                                  (stream-from 0))))
       '(4 5 6))
(check "iterate" (stream->list (stream-take 5 (stream-iterate (lambda (x) (* x 2)) 1)))
       '(1 2 4 8 16))
(check "unfold" (stream->list (stream-take 5 (stream-unfold (lambda (x) (* x x))
                                                           (lambda (x) (<= x 5))
                                                           (lambda (x) (+ x 1)) 1)))
       '(1 4 9 16 25))
(check "unfolds"
       (stream->list (stream-unfolds (lambda (s)
                                      (if (> s 2)
                                          (values (+ s 1) '())
                                          (values (+ s 1) (list (* s s)))))
                                    0))
       '(0 1 4))
(check "scan" (stream->list (stream-take 4 (stream-scan (lambda (b x) (+ (* b 10) x))
                                                       0 (list->stream '(1 2 3)))))
       '(0 1 12 123))
(check "reverse" (stream->list (stream-reverse (list->stream '(1 2 3)))) '(3 2 1))
(check "length" (stream-length (list->stream '(1 2 3))) 3)
(check "length-non-stream-raises"
       (guard (e (#t 'raised)) (stream-length '(1)) 'x) 'raised)
(check "constant" (stream->list (stream-take 3 (stream-constant 'a))) '(a a a))
(check "constant-cycle" (stream->list (stream-take 4 (stream-constant 1 2))) '(1 2 1 2))
(define seen '())
(stream-for-each (lambda (x) (set! seen (cons x seen))) (list->stream '(1 2)))
(check "for-each" (reverse seen) '(1 2))
(define seen2 '())
(stream-for-each (lambda (x y) (set! seen2 (cons (list x y) seen2)))
                 (list->stream '(1 2)) (list->stream '(3 4)))
(check "for-each-two" (reverse seen2) '((1 3) (2 4)))
(check "for-each-no-streams-raises"
       (guard (e (#t 'raised)) (stream-for-each display) 'x) 'raised)
(check "port"
       (stream->list (port->stream (open-input-string "hi!")))
       '(#\h #\i #\!))

;; Macros.
(define-stream test-ones (stream-cons 1 test-ones))
(check "define-stream-bare"
       (stream->list (stream-take 3 test-ones))
       '(1 1 1))
(check "define-stream"
       (stream->list (stream-take 4 (let ()
                                      (define-stream (evens-from n)
                                        (stream-cons n (evens-from (+ n 2))))
                                      (evens-from 0))))
       '(0 2 4 6))
(check "match pair"
       (stream-match (list->stream '(1 2)) ((a . d) (list a (stream->list d))) (_ 'other))
       '(1 (2)))
(check "match null"
       (stream-match stream-null (() 'empty) (_ 'other))
       'empty)
(check "match wildcard"
       (stream-match (list->stream '(9)) (_ 'wild))
       'wild)
(check "of-filter"
       (stream->list (stream-take 3 (stream-of (* x x) (x in (stream-from 1)) (even? x))))
       '(4 16 36))
(check "of-is"
       (stream->list (stream-take 3 (stream-of (+ x y)
                                              (x in (stream-from 1))
                                              (y is (* x 10)))))
       '(11 22 33))
(check "stream-let"
       (stream->list (stream-take 4 (stream-let loop ((n 0)) (stream-cons n (loop (+ n 1))))))
       '(0 1 2 3))


(test-end "srfi 41")
