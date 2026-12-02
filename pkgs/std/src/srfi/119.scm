;;; SRFI 119: wisp. The reader cannot be extended, so call `wisp-read` on a port to get one form;
;;; each line is a call and its indented block continues the list. Deviations: `read` ignores wisp;
;;; indent with spaces, tabs or underscores, unmixed; only the first inline colon is special; keep a
;;; `#;` comment on one logical line; dotted pairs need explicit parentheses; neoteric and
;;; curly-infix forms follow the specification's examples and only tested forms are checked.
(define-library (srfi 119)
  (export wisp-read)
  (import (scheme base) (srfi private reader) (srfi private indent-reader))
  (begin
    ;; Spaces, tabs and runs of _ followed by whitespace count as indent
    (define (%split-indent text)
      (let ((n (string-length text)))
        (let loop ((i 0))
          (if (= i n)
              #f
              (let ((c (string-ref text i)))
                (cond ((%intraline-ws? c) (loop (+ i 1)))
                      ((char=? c #\_)
                       (let ((j (let run ((k i))
                                  (if (and (< k n)
                                           (char=? (string-ref text k)
                                                   #\_))
                                      (run (+ k 1))
                                      k))))
                         (if (and (< j n)
                                  (%intraline-ws? (string-ref text j)))
                             (loop j)
                             (cons i (substring text i n)))))
                      (else (%code-line text i))))))))
    ;; \\: reads as the symbol "\\:"; it becomes a colon after splitting, so it never opens a paren
    (define (%unesc-colons items)
      (let loop ((xs items) (acc '()))
        (if (null? xs)
            (reverse acc)
            (loop (cdr xs)
                  (cons (if (%named-symbol? (car xs) "\\:")
                            (string->symbol ":")
                            (car xs))
                        acc)))))
    ;; Returns a node: (plain items prefixes) (cont items prefixes) (cfirst rest prefixes)
    ;; (cmid head rest prefixes).
    (define (%parse-items items prefixes)
      (if (%named-symbol? (car items) ".")
          (if (null? (cdr items))
              (%read-error "lone dot")
              (list 'cont
                    (%unesc-colons (cdr items))
                    prefixes))
          (let ((cs (%split-at items ":")))
            (if (not cs)
                (list 'plain
                      (%unesc-colons items)
                      prefixes)
                (if (null? (car cs))
                    (list 'cfirst
                          (%unesc-colons (cdr cs))
                          prefixes)
                    (list 'cmid
                          (%unesc-colons (car cs))
                          (%unesc-colons (cdr cs))
                          prefixes))))))
    ;; returns the list of values the node contributes
    (define (%node-values node cvs)
      (let ((kind (car node)))
        (cond ((eq? kind 'cont)
               (let ((items (car (cdr node)))
                     (prefs (car (cdr (cdr node)))))
                 (if (pair? prefs)
                     (%read-error "prefix on dot continuation")
                     (%attach-children items cvs))))
              ((eq? kind 'cfirst)
               (let ((rest (car (cdr node)))
                     (prefs (car (cdr (cdr node)))))
                 (list (%apply-prefixes
                        prefs
                        (if (null? rest) cvs (cons rest cvs))))))
              ((eq? kind 'cmid)
               (let ((head (car (cdr node)))
                     (rest (car (cdr (cdr node))))
                     (prefs (car (cdr (cdr (cdr node))))))
                 (list (%apply-prefixes
                        prefs
                        (append head (cons rest cvs))))))
              ((eq? kind 'plain)
               (let ((items (car (cdr node)))
                     (prefs (car (cdr (cdr node)))))
                 (list (%apply-prefixes
                        prefs
                        (append items cvs)))))
              (else (%read-error "bad node" kind)))))
    (define %read-wisp
      (%make-indent-reader %split-indent %parse-items %node-values))
    (define (wisp-read . maybe)
      (let ((port (if (pair? maybe) (car maybe) (current-input-port))))
        (parameterize ((%error-prefix "srfi-119: "))
          (%read-wisp port))))
))
