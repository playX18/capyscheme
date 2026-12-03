(import (srfi 64)
        (rnrs)
        (except (capy) filter for-all fxmod partition |#%app|)
        (only (capy concurrency) go))

(test-begin "boot class ic stress")


(define-class <st-a> () ())
(define-generic st-f)
(define-method (st-f (o <st-a>)) 0)

(define rounds 300)
(define done 0)
(define lock (make-mutex))

(define (bump-done!)
  (mutex-acquire lock)
  (set! done (+ done 1))
  (mutex-release lock))

(define (done-count)
  (mutex-acquire lock)
  (let ([n done])
    (mutex-release lock)
    n))

(define writer-finished #f)
(define failures '())

(define (locked thunk)
  (mutex-acquire lock)
  (let ([v (thunk)]) (mutex-release lock) v))

(define (writer-finished?) (locked (lambda () writer-finished)))

(define (note-failure! what)
  (mutex-acquire lock)
  (set! failures (cons what failures))
  (mutex-release lock))

(define (reader)
  (let ([o (make <st-a>)])
    (let loop ([last 0])
      (let ([v (st-f o)])
        (when (< v last) (note-failure! (list 'backwards last v)))
        (if (writer-finished?)
            (let ([final (st-f o)])
              (unless (= final rounds) (note-failure! (list 'stale final))))
            (loop v))))
    (bump-done!)))

(define (writer)
  (do ([i 1 (+ i 1)]) ((> i rounds))
    (let ([k i])
      (define-method (st-f (o <st-a>)) k)))
  (locked (lambda () (set! writer-finished #t)))
  (bump-done!))

(test-group "readers vs. method replacement"
  (go reader)
  (go reader)
  (go writer)
  (let wait ([n 0])
    (when (and (< (done-count) 3) (< n 20000))
      (usleep 1000)
      (wait (+ n 1))))
  (test-equal 3 (done-count))
  (test-equal '() (locked (lambda () failures)))
  (test-equal rounds (st-f (make <st-a>))))


(define-values (redef-reader-done redef-writer-done) (values #f #f))
(define redef-failures 0)

(test-group "slot reads vs. class redefinition"
  (define cls (make-class 'st-redef '(kept)))
  (define inst (make-instance cls #:kept 42))
  (define stop #f)
  (define reads 0)
  (define (reader-loop)
    (let loop ([n 0])
      (if (locked (lambda () stop))
          (locked (lambda () (set! reads n) (set! redef-reader-done #t)))
          (begin
            (guard (e [#t #f])
              (unless (eqv? (slot-ref inst 'kept) 42)
                (locked (lambda () (set! redef-failures (+ redef-failures 1))))))
            (loop (+ n 1))))))
  (go reader-loop)
  (do ([i 0 (+ i 1)]) ((= i 400))
    (set! cls
      (redefine-class! cls 'st-redef
        (if (even? i) '(pad kept) '(kept)))))
  (locked (lambda () (set! stop #t)))
  (let wait ([n 0])
    (when (and (not (locked (lambda () redef-reader-done))) (< n 20000))
      (usleep 1000)
      (wait (+ n 1))))
  (test-assert (locked (lambda () redef-reader-done)))
  (test-equal 0 (locked (lambda () redef-failures)))
  (test-equal 42 (slot-ref inst 'kept)))

(test-end "boot class ic stress")
