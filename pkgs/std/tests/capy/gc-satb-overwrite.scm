(import (rnrs)
        (srfi 64))
;; While the collector marks concurrently, the mutator takes values out of old
;; vectors, clears their slots with #f and keeps the values only in new vectors.
;; The SATB barrier must record each value the store of #f overwrites, in the
;; optimizing tier too, or the collector frees values that are still reachable.
;; The marker must also skip a slot that held a pointer when the vector was
;; scanned and holds #f when the marker reads it.
(test-begin "gc satb overwrite")

(define (take! blocks i j)
  (let* ([at (vector-ref blocks i)] [old (vector-ref at j)])
    (vector-set! at j #f)
    old))

(define (make-table n)
  (let ([blocks (make-vector n #f)])
    (do ([i 0 (+ i 1)]) ((= i n) blocks)
      (let ([b (make-vector 256 #f)])
        (do ([j 0 (+ j 1)]) ((= j 256))
          (vector-set! b j (list (+ (* i 256) j) (make-vector 4 j))))
        (vector-set! blocks i b)))))

(define (move-all src n)
  (let ([dst (make-vector n #f)])
    (do ([i 0 (+ i 1)]) ((= i n) dst)
      (let ([b (make-vector 256 #f)])
        (vector-set! dst i b)
        (do ([j 0 (+ j 1)]) ((= j 256))
          ;; Garbage, so that collections start while values move.
          (make-vector 8 j)
          (make-vector 8 j)
          (vector-set! b j (take! src i j)))))))

(define (intact? dst n)
  (let loop ([i 0])
    (or (= i n)
        (let ([b (vector-ref dst i)])
          (and (let inner ([j 0])
                 (or (= j 256)
                     (let ([e (vector-ref b j)])
                       (and (pair? e)
                            (eqv? (car e) (+ (* i 256) j))
                            (vector? (cadr e))
                            (eqv? (vector-ref (cadr e) 3) j)
                            (inner (+ j 1))))))
               (loop (+ i 1)))))))

(test-assert "values moved out of cleared slots survive"
  (let ([n 2000])
    (let round ([k 0])
      (or (= k 40)
          (let* ([src (make-table n)] [dst (move-all src n)])
            (and (intact? dst n) (round (+ k 1))))))))

(test-end "gc satb overwrite")
