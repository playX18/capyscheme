;;; Disabled (the leading _ makes `capy test` skip it): its 51 tests take 8-12 minutes.

;;; Redefining a record type while the program holds its records: `(core reload)` replaces
;;; them by records of the new type.

(import (srfi 64) (rnrs) (rnrs eval) (except (capy) filter for-all fxmod partition |#%app|) (core parameters) (core reload)
  (only (core hashtables) make-weak-hashtable))

(define dir
  (string-append (or (getenv "TMPDIR") "/tmp") "/capy-record-migration-"
    (number->string (random 1000000000))))

(create-directory dir)

(define (put! name form)
  (let ([path (string-append dir "/" name ".sls")])
    (when (file-exists? path) (delete-file path))
    (call-with-output-file path
      (lambda (port) (write form port)))))

;; The library `(rt-mig)`, with the record type `point` of the field specs FIELDS and the
;; constructor arguments in their order. MORE are forms at the end of the body.
(define (put-point! fields . more)
  (let ([accessors (map (lambda (spec)
                          (string->symbol
                            (string-append "point-" (symbol->string (cadr spec)))))
                     fields)]
        [setters (let loop ([specs fields])
                   (cond
                     [(null? specs) '()]
                     [(eq? (car (car specs)) 'mutable)
                       (cons (string->symbol
                               (string-append "point-" (symbol->string (cadr (car specs)))
                                 "-set!"))
                         (loop (cdr specs)))]
                     [else (loop (cdr specs))]))])
    (put! "rt-mig"
      `(library (rt-mig)
         (export point make-point point? ,@accessors ,@setters)
         (import (rnrs) (only (core reload) set-record-migration!))
         (define-record-type point (fields ,@fields))
         ,@more))))

;; A library that uses the accessors, which are inlined into it, in a loop.
(define (put-user!)
  (put! "rt-mig-user"
    '(library (rt-mig-user)
       (export total bump!)
       (import (rnrs) (rt-mig))
       (define (total points)
         (let loop ([i 0] [sum 0])
           (if (= i (vector-length points))
             sum
             (let ([p (vector-ref points i)])
               (loop (+ i 1) (+ sum (point-x p) (point-y p)))))))
       (define (bump! points)
         (vector-for-each (lambda (p) (point-x-set! p (+ (point-x p) 1))) points)))))

;; A library with a type whose parent is `point`.
(define (put-child!)
  (put! "rt-mig-child"
    '(library (rt-mig-child)
       (export make-pixel pixel? pixel-color)
       (import (rnrs) (rt-mig))
       (define-record-type pixel (parent point) (fields color)))))

(define (env) (environment '(rnrs) '(rt-mig) '(rt-mig-user) '(rt-mig-child)))
(define (ref name) (eval name (env)))
(define (call name . args) (apply (ref name) args))

(define (raises? thunk)
  (guard (c [#t #t])
    (thunk)
    #f))

(define xy '((mutable x) (mutable y)))

(put-point! xy)
(put-user!)
(put-child!)

(parameterize ([compile-output-directory dir])
  (test-group "record-migration.scm"
    (define first (call 'make-point 1 2))
    (define second (call 'make-point 30 40))
    (define pixel (call 'make-pixel 5 6 'red))
    (define points (vector first second pixel))
    (define holder (list first (cons second pixel)))
    (define table (make-eq-hashtable))
    (define weak (make-weak-hashtable))
    (define old-x (ref 'point-x))
    (define old-make (ref 'make-point))

    (hashtable-set! table first 'first)
    (hashtable-set! table pixel 'pixel)
    (hashtable-set! weak second 'second)

    (do ([i 0 (+ i 1)]) ((= i 20000)) (call 'total points))
    (test-equal "before any change" 84 (call 'total points))

    (test-group "a field is added"
      (put-point! '((mutable x) (mutable y) (mutable z)))
      (reload)
      (test-assert "the records are of the new type" (call 'point? first))
      (test-equal 1 (call 'point-x first))
      (test-equal #f (call 'point-z first))
      (test-equal "importers see the new layout" 84 (call 'total points))
      (test-assert "the same object everywhere" (eq? first (car holder)))
      (test-assert (eq? first (vector-ref points 0)))
      (test-equal "an eq hashtable finds it" 'first (hashtable-ref table first #f))
      (test-equal "a weak table finds it" 'second (hashtable-ref weak second #f))
      (test-assert "a record of a child type follows its parent" (call 'pixel? pixel))
      (test-assert (call 'point? pixel))
      (test-equal 'red (call 'pixel-color pixel))
      (test-equal 'pixel (hashtable-ref table pixel #f))
      (test-assert "the old accessor refuses" (raises? (lambda () (old-x first))))
      (test-assert "the old constructor makes records of the old type"
        (not (call 'point? (old-make 1 2)))))

    (test-group "fields are reordered, with a hook"
      (put-point! '((mutable y) (mutable sum) (mutable x))
        '(set-record-migration! 'point
           (lambda (old) (list (cons 'sum (+ (old 'x) (old 'y)))))))
      (reload)
      (test-equal 1 (call 'point-x first))
      (test-equal 2 (call 'point-y first))
      (test-equal "the hook reads the old record" 3 (call 'point-sum first))
      (test-equal 70 (call 'point-sum second))
      (test-equal "a parent's hook fills the records of its children"
        11 (call 'point-sum pixel))
      (test-equal 84 (call 'total points))
      (test-equal 'red (call 'pixel-color pixel)))

    (test-group "a field is removed"
      (put-point! xy)
      (reload)
      (test-equal 84 (call 'total points))
      (call 'bump! points)
      (test-equal 87 (call 'total points))
      (test-equal 'red (call 'pixel-color pixel))
      (test-equal 'first (hashtable-ref table first #f)))

    (test-group "a body that raises leaves the records"
      (define accessor (ref 'point-x))
      (put-point! '((mutable x) (mutable y) (mutable w))
        '(define boom (car 5)))
      (test-assert (raises? reload))
      (test-equal 2 (accessor first))
      (test-equal 87 (call 'total points)))

    (test-group "a hook that raises leaves the records"
      (define accessor (ref 'point-x))
      (put-point! '((mutable x) (mutable y) (mutable v))
        '(set-record-migration! 'point (lambda (old) (error 'hook "no"))))
      (test-assert (raises? reload))
      (test-equal 2 (accessor first))
      (test-equal 87 (call 'total points)))

    (test-group "a hook that names a retained field"
      (put-point! '((mutable x) (mutable y) (mutable u))
        '(set-record-migration! 'point (lambda (old) (list (cons 'x 0)))))
      (test-assert (raises? reload))
      (test-equal 87 (call 'total points)))

    (test-group "again and again, between runs of hot code"
      (do ([round 0 (+ round 1)])
        ((= round 12))
        (put-point!
          (if (even? round)
            `((mutable x) (mutable y) (mutable ,(string->symbol
                                                  (string-append "f" (number->string round)))))
            xy))
        (reload)
        (do ([i 0 (+ i 1)]) ((= i 5000)) (call 'total points))
        (test-equal 87 (call 'total points)))
      (test-equal 'first (hashtable-ref table first #f))
      (test-equal 'second (hashtable-ref weak second #f)))

    (test-group "many records"
      (define many
        (let ([make (ref 'make-point)])
          (let ([v (make-vector 100000)])
            (do ([i 0 (+ i 1)])
              ((= i (vector-length v)) v)
              (vector-set! v i (make i 1))))))
      (define before (call 'total many))
      (put-point! '((mutable pad) (mutable x) (mutable y)))
      (reload)
      (test-equal before (call 'total many))
      (collect-garbage)
      (test-equal before (call 'total many)))

    (test-group "a nongenerative type with a named uid"
      (put-point! xy
        '(define-record-type tag (nongenerative rt-mig-tag) (fields name))
        '(define (nothing) #f))
      (reload)
      (put! "rt-mig-tags"
        '(library (rt-mig-tags)
           (export make-tag tag-name)
           (import (rnrs))
           (define-record-type tag (nongenerative rt-mig-tags-tag) (fields name))))
      (let* ([tags (lambda () (environment '(rnrs) '(rt-mig-tags)))]
             [t (eval '(make-tag 'a) (tags))])
        (put! "rt-mig-tags"
          '(library (rt-mig-tags)
             (export make-tag tag-name)
             (import (rnrs))
             (define-record-type tag (nongenerative rt-mig-tags-tag) (fields id name))))
        (reload)
        (test-equal 'a ((eval 'tag-name (tags)) t))))))
