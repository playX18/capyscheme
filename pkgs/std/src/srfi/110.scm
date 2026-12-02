;;; SRFI 110: Sweet-expressions, portable subset. (sweet-read [port]) reads one line plus its block;
;;; eof at end. Deviations: no readtable, so call it explicitly; `!` and tab each count as one indent
;;; unit (do not mix with spaces); bare [...] is a plain list; <* ... *> must close on its logical
;;; line; H $ r... splices the rest as trailing arguments, nesting right; \\ and $ do not combine (a
;;; line with \\ splits first, any $ stays literal); keep a #; comment on one logical line; `.` is
;;; not special.

(define-library (srfi 110)
  (export sweet-read)
  (import (scheme base) (srfi private reader) (srfi private indent-reader))
  (begin
    ;; ! counts as indent
    (define (%split-indent text)
      (let loop ((i 0))
        (cond ((= i (string-length text)) #f)
              ((memv (string-ref text i) '(#\space #\tab #\!))
               (loop (+ i 1)))
              (else (%code-line text i)))))
    (define (%split-all items s)
      (let loop ((xs items) (acc '()) (segs '()))
        (cond ((null? xs)
               (reverse (cons (reverse acc) segs)))
              ((%named-symbol? (car xs) s)
               (loop (cdr xs) '() (cons (reverse acc) segs)))
              (else (loop (cdr xs) (cons (car xs) acc) segs)))))
    (define (%collect-stars items)
      (let loop ((xs items) (acc '()))
        (cond ((null? xs) (reverse acc))
              ((%named-symbol? (car xs) "<*")
               (let collect ((ys (cdr xs)) (inner '()))
                 (cond ((null? ys)
                        (%read-error "unclosed <*"))
                       ((%named-symbol? (car ys) "*>")
                        (loop (cdr ys)
                              (cons (reverse inner) acc)))
                       (else (collect (cdr ys)
                                      (cons (car ys) inner))))))
              ((%named-symbol? (car xs) "*>")
               (%read-error "stray *>"))
              (else (loop (cdr xs) (cons (car xs) acc))))))
    ;; $ folds right: the rest of the line becomes trailing arguments, so a $ b is (a b) and
    ;; f $ g $ h(x) is (f (g (h x))).
    (define (%fold-dollar segs)
      (let rec ((ss segs))
        (if (null? (cdr ss))
            (car ss)
            (let ((h (car ss)) (t (rec (cdr ss))))
              (list (cons (car h) (append (cdr h) t)))))))
    ;; Returns a node: (plain items prefixes) (group prefixes) (split before after prefixes)
    ;; (dollar elem prefixes).
    (define (%parse-items datums prefixes)
      (let* ((items (%collect-stars datums))
             (bs (%split-at items "\\\\")))
        (if bs
            (let ((before (car bs)) (after (cdr bs)))
              (if (and (null? before) (null? after))
                  (list 'group prefixes)
                  (list 'split
                        (cond ((null? before) #f)
                              ((null? (cdr before)) (car before))
                              (else before))
                        after prefixes)))
            (let ((segs (%split-all items "$")))
              (if (and (pair? segs) (pair? (cdr segs)))
                  (if (memv '() segs)
                      (%read-error "dangling $")
                      (list 'dollar
                            (car (%fold-dollar segs))
                            prefixes))
                  (list 'plain items prefixes))))))
    ;; returns the list of values the node contributes
    (define (%node-values node cvs)
      (let ((kind (car node)))
        (cond ((eq? kind 'group)
               (list cvs))
              ((eq? kind 'dollar)
               (let ((e (car (cdr node)))
                     (prefs (car (cdr (cdr node)))))
                 (list (%apply-prefixes
                        prefs
                        (if (pair? e) (append e cvs) (cons e cvs))))))
              ((eq? kind 'split)
               (let ((before (car (cdr node)))
                     (after (car (cdr (cdr node))))
                     (prefs (car (cdr (cdr (cdr node))))))
                 (if (pair? prefs)
                     (%read-error "prefix on \\\\ split")
                     (let ((vals (if before (cons before after) after)))
                       (%attach-children vals cvs)))))
              ((eq? kind 'plain)
               (let ((items (car (cdr node)))
                     (prefs (car (cdr (cdr node)))))
                 (list (%apply-prefixes
                        prefs
                        (cond ((null? cvs)
                               (if (null? (cdr items))
                                   (car items) items))
                              ((null? (cdr items))
                               (cons (car items) cvs))
                              (else (append items cvs)))))))
              (else (%read-error "bad node" kind)))))
    (define %read-sweet
      (%make-indent-reader %split-indent %parse-items %node-values))
    (define (sweet-read . maybe)
      (let ((port (if (pair? maybe) (car maybe) (current-input-port))))
        (parameterize ((%error-prefix "srfi-110: "))
          (%read-sweet port))))
))
