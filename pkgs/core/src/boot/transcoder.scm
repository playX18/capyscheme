;;; R6RS transcoders (rnrs io ports, 8.2.4), immutable records of a codec ('latin-1, 'utf-8,
;;; 'utf-16), an eol style ('lf 'cr 'crlf 'nel 'crnel 'ls 'none) and an error-handling mode
;;; ('ignore 'raise 'replace).

(|#%require| (boot prim) (boot control) (boot records) (boot conditions) (boot violations) (boot raise) (boot exceptions) (boot expand) (boot interpreter) (boot enums) (boot sys) (boot osdep) (boot ports-core))
(|#%provide| all-defined)

(define (latin-1-codec) 'latin-1)
(define (utf-8-codec) 'utf-8)
(define (utf-16-codec) 'utf-16)

(define lf 'lf)
(define cr 'cr)
(define crlf 'crlf)
(define nel 'nel)
(define crnel 'crnel)
(define ls 'ls)

(define (eol-style style)
  (case style
    ((lf cr crlf nel crnel ls none) style)
    (else
      (assertion-violation 'eol-style "invalid eol style" style))))


(define (native-eol-style) 'none)

(define (make-transcoder codec . rest)
  (define (valid-codec? c)
    (memq c '(latin-1 utf-8 utf-16)))
  (define (valid-eol? s)
    (memq s '(lf cr crlf nel crnel ls none)))
  (define (valid-mode? m)
    (memq m '(ignore raise replace)))
  (if (and (valid-codec? codec)
       (valid-eol? (if (null? rest) 'none (car rest)))
       (valid-mode? (if (or (null? rest) (null? (cdr rest))) 'replace (cadr rest))))
    (%make-transcoder
      codec
      (if (null? rest) (native-eol-style) (car rest))
      (if (or (null? rest) (null? (cdr rest))) 'replace (cadr rest)))
    (assertion-violation 'make-transcoder "invalid transcoder argument(s)" (cons codec rest))))

(define (native-transcoder)
  (default-transcoder))

(define default-transcoder
  (make-parameter (%make-transcoder 'utf-8 'none 'replace)))

(define (transcoder-codec t)
  (if (%transcoder? t)
    (%transcoder-codec t)
    (assertion-violation 'transcoder-codec "not a transcoder" t)))

(define (transcoder-eol-style t)
  (if (%transcoder? t)
    (%transcoder-eol-style t)
    (assertion-violation 'transcoder-eol-style "not a transcoder" t)))

(define (transcoder-error-handling-mode t)
  (if (%transcoder? t)
    (%transcoder-error-handling-mode t)
    (assertion-violation 'transcoder-error-handling-mode "not a transcoder" t)))
