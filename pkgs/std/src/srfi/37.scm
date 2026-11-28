;;; SRFI 37: args-fold, a program argument processor.
;;;
;;; The parser walks the argument list once, keeping the seeds in the loop state. A group of
;;; short options is split character by character, and a required or optional argument is taken
;;; from the rest of the same string, or from the next string for a required one. Long options
;;; accept the `=` form. `--` ends option parsing, and a lone `-` is an operand.
;;;
;;; Deviations from the specification:
;;; - An option that needs an argument but gets none signals an error rather than calling the
;;;   unrecognized-option procedure.
;;; - The old option-ref helper is not exported, since it is not part of the SRFI.
(define-library (srfi 37)
  (import (scheme base) (scheme cxr))
  (export option option-names option-required-arg? option-optional-arg?
          option-processor args-fold)
  (begin
    (define-record-type <option>
      (%make-option names required-arg? optional-arg? processor)
      option?
      (names option-names)
      (required-arg? option-required-arg?)
      (optional-arg? option-optional-arg?)
      (processor option-processor))

    (define (option names required-arg? optional-arg? processor)
      (if (not (and (list? names)
                    (pair? names)
                    (let loop ((ns names))
                      (or (null? ns)
                          (and (or (char? (car ns)) (string? (car ns)))
                               (loop (cdr ns)))))))
          (error "srfi-37: names must be a non-empty list of chars/strings" names)
          (if (not (procedure? processor))
              (error "srfi-37: processor must be a procedure" processor)
              (%make-option names (and required-arg? #t) (and optional-arg? #t)
                            processor))))

    (define (%name-matches? n name)
      (if (char? name)
          (and (char? n) (char=? n name))
          (and (string? n) (string? name) (string=? n name))))

    (define (find-option options name)
      (let loop ((os options))
        (cond ((null? os) #f)
              ((let nameloop ((ns (option-names (car os))))
                 (and (pair? ns)
                      (or (%name-matches? (car ns) name)
                          (nameloop (cdr ns)))))
               (car os))
              (else (loop (cdr os))))))

    (define (%call-seeds proc fixed-args seeds)
      (call-with-values
        (lambda () (apply proc (append fixed-args seeds)))
        list))

    (define (args-fold args options unrecognized-option-proc operand-proc . seeds)
      (if (not (list? args))
          (error "srfi-37: args must be a list of strings" args)
          (let loop ((as args) (seeds seeds))
            (if (null? as)
                (apply values seeds)
                (let ((arg (car as)))
                  (if (not (string? arg))
                      (error "srfi-37: args must be strings" arg)
                      (cond ((string=? arg "--")
                             (let rest ((rs (cdr as)) (ss seeds))
                               (if (null? rs)
                                   (apply values ss)
                                   (rest (cdr rs)
                                         (%call-seeds operand-proc
                                                      (list (car rs)) ss)))))
                            ((or (< (string-length arg) 2)
                                 (not (char=? (string-ref arg 0) #\-))
                                 (and (= (string-length arg) 2)
                                      (char=? (string-ref arg 1) #\-)))
                             (loop (cdr as)
                                   (%call-seeds operand-proc (list arg) seeds)))
                            ((char=? (string-ref arg 1) #\-)
                             (let ((eq (let scan ((i 2))
                                         (if (>= i (string-length arg))
                                             #f
                                             (if (char=? (string-ref arg i) #\=)
                                                 i
                                                 (scan (+ i 1)))))))
                               (let ((name (if eq
                                               (substring arg 2 eq)
                                               (substring arg 2 (string-length arg))))
                                     (given (if eq
                                                (substring arg (+ eq 1)
                                                           (string-length arg))
                                                #f)))
                                 (let ((opt (find-option options name)))
                                   (if (not opt)
                                       (loop (cdr as)
                                             (%call-seeds unrecognized-option-proc
                                                          (list (%make-option
                                                                 (list name) #f #f
                                                                 unrecognized-option-proc)
                                                                name given)
                                                          seeds))
                                       (cond ((option-required-arg? opt)
                                              (if given
                                                  (loop (cdr as)
                                                        (%call-seeds (option-processor opt)
                                                                     (list opt name given)
                                                                     seeds))
                                                  (if (pair? (cdr as))
                                                      (loop (cddr as)
                                                            (%call-seeds (option-processor opt)
                                                                         (list opt name (cadr as))
                                                                         seeds))
                                                      (error "srfi-37: option requires an argument"
                                                             name))))
                                             ((option-optional-arg? opt)
                                              (loop (cdr as)
                                                    (%call-seeds (option-processor opt)
                                                                 (list opt name given)
                                                                 seeds)))
                                             (else
                                              (if given
                                                  (loop (cdr as)
                                                        (%call-seeds unrecognized-option-proc
                                                                     (list opt name given)
                                                                     seeds))
                                                  (loop (cdr as)
                                                        (%call-seeds (option-processor opt)
                                                                     (list opt name #f)
                                                                     seeds))))))))))
                            (else
                             (let chars ((i 1) (rest (cdr as)) (ss seeds))
                               (if (>= i (string-length arg))
                                   (loop rest ss)
                                   (let ((c (string-ref arg i)))
                                     (let ((opt (find-option options c)))
                                       (if (not opt)
                                           (chars (+ i 1) rest
                                                  (%call-seeds unrecognized-option-proc
                                                               (list (%make-option
                                                                      (list c) #f #f
                                                                      unrecognized-option-proc)
                                                                     c #f)
                                                               ss))
                                           (cond ((option-required-arg? opt)
                                                  (if (< (+ i 1) (string-length arg))
                                                      (loop rest
                                                            (%call-seeds (option-processor opt)
                                                                         (list opt c (substring arg (+ i 1)
                                                                                               (string-length arg)))
                                                                         ss))
                                                      (if (pair? rest)
                                                          (loop (cdr rest)
                                                                (%call-seeds (option-processor opt)
                                                                             (list opt c (car rest))
                                                                             ss))
                                                          (error "srfi-37: option requires an argument"
                                                                 c))))
                                                 ((option-optional-arg? opt)
                                                  (if (< (+ i 1) (string-length arg))
                                                      (loop rest
                                                            (%call-seeds (option-processor opt)
                                                                         (list opt c (substring arg (+ i 1)
                                                                                               (string-length arg)))
                                                                         ss))
                                                      (chars (+ i 1) rest
                                                             (%call-seeds (option-processor opt)
                                                                          (list opt c #f)
                                                                          ss))))
                                                 (else
                                                  (chars (+ i 1) rest
                                                         (%call-seeds (option-processor opt)
                                                                      (list opt c #f)
                                                                      ss)))))))))))))))))))
