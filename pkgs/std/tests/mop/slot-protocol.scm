(import (srfi 64)
        (capy)
        (capy mop))

(test-begin "mop feature slot protocol")

(define-class sp-point () ((x #:init-keyword #:x) (y #:init-value 0)))
(define-class sp-shared () ((count #:allocation #:class #:init-value 1)))

(test-group "slot references"
  (test-equal "slot-ref-using-class reads through the class"
    3
    (slot-ref-using-class sp-point (make sp-point #:x 3) 'x))
  (test-equal "slot-set-using-class! writes through the class"
    9
    (let ([p (make sp-point #:x 3)])
      (slot-set-using-class! sp-point p 'x 9)
      (slot-ref p 'x)))
  (test-assert "slot-bound-using-class? sees a bound slot"
    (slot-bound-using-class? sp-point (make sp-point #:x 3) 'x)))

(test-group "unbinding"
  (test-assert "slot-unbind-using-class! unbinds"
    (let ([p (make sp-point #:x 3)])
      (slot-unbind-using-class! sp-point p 'x)
      (not (slot-bound-using-class? sp-point p 'x))))
  (test-equal "standard-instance-access reads the raw index"
    3
    (standard-instance-access (make sp-point #:x 3) 0)))

(test-group "class allocation"
  (test-equal "a class slot is shared by instances"
    1
    (slot-ref (make sp-shared) 'count))
  (test-equal "a class slot write is seen by every instance"
    7
    (let ([a (make sp-shared)] [b (make sp-shared)])
      (slot-set! a 'count 7)
      (slot-ref b 'count))))

(define-class sp-c1 () ((v #:init-value 1)))
(define-class sp-c2 () ((v #:init-value 2)))
(define-class sp-c3 () ((v #:init-value 3)))
(define-class sp-c4 () ((v #:init-value 4)))
(define-class sp-c5 () ((v #:init-value 5)))
(define-class sp-c6 () ((v #:init-value 6)))
(define-class sp-c7 () ((v #:init-value 7)))
(define-class sp-c8 () ((v #:init-value 8)))
(define-class sp-c9 () ((v #:init-value 9)))
(define-generic sp-read)
(define-method (sp-read (o sp-c1)) (slot-ref o 'v))
(define-method (sp-read (o sp-c2)) (slot-ref o 'v))
(define-method (sp-read (o sp-c3)) (slot-ref o 'v))
(define-method (sp-read (o sp-c4)) (slot-ref o 'v))
(define-method (sp-read (o sp-c5)) (slot-ref o 'v))
(define-method (sp-read (o sp-c6)) (slot-ref o 'v))
(define-method (sp-read (o sp-c7)) (slot-ref o 'v))
(define-method (sp-read (o sp-c8)) (slot-ref o 'v))
(define-method (sp-read (o sp-c9)) (slot-ref o 'v))

(test-group "many classes"
  (test-equal "nine classes through one accessor site"
    '(1 2 3 4 5 6 7 8 9)
    (map sp-read (list (make sp-c1) (make sp-c2) (make sp-c3) (make sp-c4)
                       (make sp-c5) (make sp-c6) (make sp-c7) (make sp-c8)
                       (make sp-c9)))))

(define-class sp-over () ((v #:init-value 1 #:accessor sp-over-v)))
(define sp-log '())
(define (sp-note! x) (set! sp-log (cons x sp-log)))

(define (sp-read-hot o)
  (let loop ([i 0] [last #f])
    (if (= i 20000)
        last
        (loop (+ i 1) (sp-over-v o)))))

(define sp-object (make sp-over))

(test-group "overrides after caching"
  (test-equal "plain read" 1 (sp-read-hot sp-object))
  (define-method (slot-ref-using-class (class <class>) (o sp-over) slot . fallback)
    (list 'first (standard-instance-access o 0)))
  (test-equal "an added override is seen" '(first 1) (sp-read-hot sp-object))
  (define-method (slot-ref-using-class (class <class>) (o sp-over) slot . fallback)
    (list 'second (slot-definition-name slot) (slot-definition-location slot)))
  (test-equal "a replaced override is seen" '(second v 0) (sp-read-hot sp-object))
  (test-equal "slot-ref takes the override too" '(second v 0) (slot-ref sp-object 'v))
  (define-method (slot-ref-using-class (class <class>) (o sp-over) slot . fallback)
    (list 'chained (next-method)))
  (test-equal "an override calling next-method" '(chained 1) (sp-read-hot sp-object)))

(define-class sp-writes () ((v #:init-value 1 #:accessor sp-writes-v)))

(test-group "write, bound and unbind overrides"
  (define o (make sp-writes))
  (define-method (slot-set-using-class! (class <class>) (obj sp-writes) slot value)
    (sp-note! (list 'set value))
    (next-method))
  (define-method (slot-bound-using-class? (class <class>) (obj sp-writes) slot)
    (sp-note! 'bound?)
    #t)
  (define-method (slot-unbind-using-class! (class <class>) (obj sp-writes) slot)
    (sp-note! 'unbind))
  (set! sp-log '())
  (set! (sp-writes-v o) 5)
  (slot-set! o 'v 6)
  (slot-bound? o 'v)
  (slot-unbind! o 'v)
  (test-equal "each operation ran its override"
    '((set 5) (set 6) bound? unbind)
    (reverse sp-log))
  (test-equal "the chained write stored" 6 (sp-writes-v o)))

(define-class sp-live () ((a #:init-value 1 #:accessor sp-live-a)))
(define-method (slot-ref-using-class (class <class>) (o sp-live) slot . fallback)
  (list 'one (next-method)))

(define (sp-live-loop o)
  (let loop ([i 0] [last #f])
    (if (= i 200000)
        last
        (loop (+ i 1) (sp-live-a o)))))

(define sp-old (make sp-live))

(test-equal "hot override" '(one 1) (sp-live-loop sp-old))

(define-method (slot-ref-using-class (class <class>) (o sp-live) slot . fallback)
  (list 'two (next-method)))

(test-equal "a replaced method reaches compiled code" '(two 1) (sp-live-loop sp-old))

(define-class sp-live () ((b #:init-value 9) (a #:init-value 2 #:accessor sp-live-a)))

(define (sp-unwrap v) (if (pair? v) (cadr v) v))

(test-equal "an obsolete instance is migrated" 1 (sp-unwrap (sp-live-loop sp-old)))
(test-equal "a new instance reads its own slot" 2 (sp-unwrap (sp-live-loop (make sp-live))))

(define-class sp-sink () ((v #:init-value 0 #:accessor sp-sink-v)))
(define-class sp-sink2 (sp-sink) ())
(define sp-seen 0)

(define-method (slot-set-using-class! (class <class>) (o sp-sink) slot value)
  (set! sp-seen (+ sp-seen 1))
  (next-method))

(define (sp-fill! o n)
  (do ([i 0 (+ i 1)]) ((= i n))
    (set! (sp-sink-v o) i))
  (sp-sink-v o))

(define sp-target (make sp-sink))

(test-equal "hot setter override" '(199999 200000)
  (let ([v (sp-fill! sp-target 200000)]) (list v sp-seen)))

(set! sp-seen 0)
(test-equal "a subclass receiver at a compiled setter site" '(199999 200000)
  (let ([v (sp-fill! (make sp-sink2) 200000)]) (list v sp-seen)))

(define-method (slot-set-using-class! (class <class>) (o sp-sink) slot value)
  (next-method class o slot (- value)))

(test-equal "a replaced setter override reaches compiled code" -199999
  (sp-fill! sp-target 200000))

(test-end "mop feature slot protocol")
