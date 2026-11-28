;;; SRFI 117: Queues based on lists.
;;;
;;; A queue is a record holding the list of its elements and the last pair of that list (or
;;; '() when the queue is empty). Adding at the back and removing from the front are O(1), since
;;; the back is a mutable pointer into the list. Removing from the back walks the list, as the
;;; list has no back link.
;;;
;;; Deviations from the specification: none known.
(library (srfi 117)
  (export make-list-queue list-queue list-queue-copy
          list-queue-unfold list-queue-unfold-right
          list-queue? list-queue-empty?
          list-queue-front list-queue-back list-queue-first-last
          list-queue-list
          list-queue-add-front! list-queue-add-back!
          list-queue-remove-front! list-queue-remove-back!
          list-queue-remove-all! list-queue-set-list!
          list-queue-append list-queue-append!
          list-queue-concatenate
          list-queue-map list-queue-map! list-queue-for-each)
  (import (rnrs))

  (define-record-type (lq make-lq lq?)
    (fields (mutable first lq-first lq-first-set!)
            (mutable last lq-last lq-last-set!)))

  ;; The last pair of LST, or '() for the empty list.
  (define (last-pair-of lst)
    (if (null? lst)
        '()
        (let loop ([p lst])
          (if (null? (cdr p)) p (loop (cdr p))))))

  (define (make-list-queue elements . maybe-last)
    (if (null? maybe-last)
        (let ([copy (list-copy elements)])
          (make-lq copy (last-pair-of copy)))
        (make-lq elements (car maybe-last))))


  (define (list-queue . elements) (make-list-queue elements))

  (define (set-list! q lst last)
    (lq-first-set! q lst)
    (lq-last-set! q last))

  (define (list-queue? x) (lq? x))

  (define (check-queue who q)
    (unless (lq? q) (assertion-violation who "not a list queue" q)))

  (define (list-queue-empty? q) (check-queue 'list-queue-empty? q) (null? (lq-first q)))

  (define (list-queue-list q) (check-queue 'list-queue-list q) (lq-first q))

  (define (list-queue-copy q)
    (check-queue 'list-queue-copy q)
    (make-list-queue (list-copy (lq-first q))))

  (define (list-queue-front q)
    (check-queue 'list-queue-front q)
    (when (null? (lq-first q)) (assertion-violation 'list-queue-front "empty list queue" q))
    (car (lq-first q)))

  (define (list-queue-back q)
    (check-queue 'list-queue-back q)
    (when (null? (lq-last q)) (assertion-violation 'list-queue-back "empty list queue" q))
    (car (lq-last q)))

  (define (list-queue-first-last q)
    (check-queue 'list-queue-first-last q)
    (values (lq-first q) (lq-last q)))

  (define (list-queue-add-front! q x)
    (check-queue 'list-queue-add-front! q)
    (let ([p (cons x (lq-first q))])
      (lq-first-set! q p)
      (when (null? (lq-last q)) (lq-last-set! q p))))

  (define (list-queue-add-back! q x)
    (check-queue 'list-queue-add-back! q)
    (let ([p (list x)])
      (if (null? (lq-first q))
          (begin (lq-first-set! q p) (lq-last-set! q p))
          (begin (set-cdr! (lq-last q) p) (lq-last-set! q p)))))

  (define (list-queue-remove-front! q)
    (check-queue 'list-queue-remove-front! q)
    (when (null? (lq-first q)) (assertion-violation 'list-queue-remove-front! "empty list queue" q))
    (let ([x (car (lq-first q))])
      (lq-first-set! q (cdr (lq-first q)))
      (when (null? (lq-first q)) (lq-last-set! q '()))
      x))

  (define (list-queue-remove-back! q)
    (check-queue 'list-queue-remove-back! q)
    (when (null? (lq-last q)) (assertion-violation 'list-queue-remove-back! "empty list queue" q))
    (let ([x (car (lq-last q))])
      (if (eq? (lq-first q) (lq-last q))
          (set-list! q '() '())
          (let loop ([p (lq-first q)])
            (if (eq? (cdr p) (lq-last q))
                (begin (set-cdr! p '()) (lq-last-set! q p))
                (loop (cdr p)))))
      x))

  (define (list-queue-remove-all! q)
    (check-queue 'list-queue-remove-all! q)
    (let ([lst (lq-first q)])
      (set-list! q '() '())
      lst))

  (define (list-queue-set-list! q lst . maybe-last)
    (check-queue 'list-queue-set-list! q)
    (set-list! q lst (if (null? maybe-last) (last-pair-of lst) (car maybe-last))))

  ;; Elements of the queues, in order, copied into a new queue.
  (define (list-queue-append . qs)
    (make-list-queue (apply append (map (lambda (q) (list-copy (lq-first q))) qs))))

  (define (list-queue-concatenate qs) (apply list-queue-append qs))

  ;; Links the storage of the queues together. The first queue is the result.
  (define (list-queue-append! . qs)
    (if (null? qs)
        (make-lq (quote ()) (quote ()))
        (let ([result (car qs)])
          (for-each
            (lambda (q)
              (unless (or (eq? q result) (null? (lq-first q)))
                (if (null? (lq-first result))
                    (set-list! result (lq-first q) (lq-last q))
                    (begin (set-cdr! (lq-last result) (lq-first q))
                           (lq-last-set! result (lq-last q))))
                (set-list! q '() '())))
            (cdr qs))
          result)))

  (define (list-queue-map proc q)
    (check-queue 'list-queue-map q)
    (make-list-queue (map proc (lq-first q))))

  (define (list-queue-map! proc q)
    (check-queue 'list-queue-map! q)
    (let loop ([p (lq-first q)])
      (unless (null? p)
        (set-car! p (proc (car p)))
        (loop (cdr p)))))

  (define (list-queue-for-each proc q)
    (check-queue 'list-queue-for-each q)
    (for-each proc (lq-first q)))

  (define list-queue-unfold
    (case-lambda
      [(stop? mapper successor seed)
       (list-queue-unfold stop? mapper successor seed (make-lq (quote ()) (quote ())))]
      [(stop? mapper successor seed queue)
       (let loop ([s seed])
         (if (stop? s)
             queue
             (begin (list-queue-add-back! queue (mapper s))
                    (loop (successor s)))))]))

  (define list-queue-unfold-right
    (case-lambda
      [(stop? mapper successor seed)
       (list-queue-unfold-right stop? mapper successor seed (make-lq (quote ()) (quote ())))]
      [(stop? mapper successor seed queue)
       (let loop ([s seed])
         (if (stop? s)
             queue
             (begin (list-queue-add-front! queue (mapper s))
                    (loop (successor s)))))])))
