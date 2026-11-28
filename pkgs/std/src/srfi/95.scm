;;; SRFI 95: Sorting and Merging.
;;;
;;; sorted?, merge, merge!, sort and sort! over lists, vectors and strings, with an optional key
;;; procedure called once per element. The sorts are stable merge sorts written in Scheme,
;;; because the R6RS sorting procedures take the arguments in the other order and do not
;;; promise stability. sort! on lists reuses the input pairs; on vectors and strings it writes
;;; the sorted elements back in place.
;;;
;;; Deviations from the specification:
;;; - The SRFI 63 array sorts are not provided: only lists, vectors and strings.
;;; - Errors are raised as (cons (quote srfi-95-error) irritants), not as SRFI 34 conditions.

(define-library (srfi 95)
  (export sorted? merge merge! sort sort!)
  (import (scheme base))
  (begin
    (define (%fail . args) (raise (cons 'srfi-95-error args)))

    (define (%key-of key args)
      (if (null? args)
          (lambda (x) x)
          (begin
            (if (not (null? (cdr args)))
                (%fail "at most one key argument" args))
            (if (procedure? (car args))
                (car args)
                (%fail "key is not a procedure" (car args))))))

    (define (%seq->list who seq)
      (cond ((list? seq) seq)
            ((vector? seq) (vector->list seq))
            ((string? seq) (string->list seq))
            (else (%fail who "not a list, vector or string" seq))))

    ;; Decorate each element with its key (key called once per element).
    (define (%decorate key lst)
      (map (lambda (x) (cons (key x) x)) lst))

    (define (%less? less? a b) (less? (car a) (car b)))

    ;; Stable merge of two decorated lists.  Reuse pairs when REUSE?.
    (define (%merge less? a b reuse?)
      (cond ((null? a) b)
            ((null? b) a)
            ((%less? less? (car b) (car a))
             (if reuse?
                 (begin (set-cdr! b (%merge less? a (cdr b) #t)) b)
                 (cons (car b) (%merge less? a (cdr b) #f))))
            (else
             (if reuse?
                 (begin (set-cdr! a (%merge less? (cdr a) b #t)) a)
                 (cons (car a) (%merge less? (cdr a) b #f))))))

    (define (%merge-sort less? lst reuse?)
      (if (or (null? lst) (null? (cdr lst)))
          lst
          (let split ((fast lst) (slow lst) (acc '()))
            (if (or (null? fast) (null? (cdr fast)))
                (let ((left (reverse acc)) (right slow))
                  (if reuse?
                      (%merge less? (%merge-sort less? left #t)
                              (%merge-sort less? right #t) #t)
                      (%merge less? (%merge-sort less? left #f)
                              (%merge-sort less? right #f) #f)))
                (split (cdr (cdr fast)) (cdr slow)
                       (cons (car slow) acc))))))

    (define (sorted? seq less? . opt-key)
      (let ((key (%key-of 'sorted? opt-key)))
        (let ((lst (%decorate key (%seq->list 'sorted? seq))))
          (or (null? lst)
              (let loop ((prev (car lst)) (rest (cdr lst)))
                (or (null? rest)
                    (and (not (%less? less? (car rest) prev))
                         (loop (car rest) (cdr rest)))))))))

    (define (merge list1 list2 less? . opt-key)
      (let ((key (%key-of 'merge opt-key)))
        (if (or (not (list? list1)) (not (list? list2)))
            (%fail "merge: arguments must be lists" list1 list2))
        (map cdr (%merge less? (%decorate key list1)
                         (%decorate key list2) #f))))

    (define (merge! list1 list2 less? . opt-key)
      (let ((key (%key-of 'merge! opt-key)))
        (if (or (not (list? list1)) (not (list? list2)))
            (%fail "merge!: arguments must be lists" list1 list2))
        (map cdr (%merge less? (%decorate key list1)
                         (%decorate key list2) #t))))

    (define (%sorted-list->seq seq sorted-decorated)
      (let ((vals (map cdr sorted-decorated)))
        (cond ((list? seq) vals)
              ((vector? seq) (list->vector vals))
              (else (list->string vals)))))

    (define (sort seq less? . opt-key)
      (let ((key (%key-of 'sort opt-key)))
        (%sorted-list->seq
         seq (%merge-sort less? (%decorate key (%seq->list 'sort seq)) #f))))

    (define (sort! seq less? . opt-key)
      (let ((key (%key-of 'sort! opt-key)))
        (cond ((list? seq)
               (%sorted-list->seq
                seq (%merge-sort less? (%decorate key seq) #t)))
              ((vector? seq)
               (let ((sorted (map cdr (%merge-sort
                                       less? (%decorate key (vector->list seq))
                                       #f))))
                 (let loop ((i 0) (rest sorted))
                   (if (null? rest)
                       seq
                       (begin (vector-set! seq i (car rest))
                              (loop (+ i 1) (cdr rest)))))))
              ((string? seq)
               (let ((sorted (map cdr (%merge-sort
                                       less? (%decorate key (string->list seq))
                                       #f))))
                 (let loop ((i 0) (rest sorted))
                   (if (null? rest)
                       seq
                       (begin (string-set! seq i (car rest))
                              (loop (+ i 1) (cdr rest)))))))
              (else (%fail "sort!: not a list, vector or string" seq)))))))
