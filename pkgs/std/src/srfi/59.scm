;;; SRFI 59: Vicinity.
;;;
;;; A vicinity is a directory path string. program-vicinity is the directory of the running
;;; program, taken from (command-line). The other vicinities are the empty string (the current
;;; directory) or the home directory, read from the HOME environment variable.
;;;
;;; Deviations from the specification:
;;; - Path separators are both / and \, as the SRFI allows; the host's own separator is not
;;;   consulted.
;;; - Errors are raised as a list whose car is the symbol srfi-59-error.
(library (srfi 59)
  (export program-vicinity library-vicinity implementation-vicinity
          user-vicinity home-vicinity
          make-vicinity pathname->vicinity vicinity:suffix?
          in-vicinity sub-vicinity)
  (import (rnrs)
          (only (scheme process-context) get-environment-variable))

  (define (%fail . args) (raise (cons 'srfi-59-error args)))

  ;; The directory part of path, through its last / or \, or "" if there is none.
  (define (%dirname path)
    (let loop ((i (- (string-length path) 1)))
      (cond ((< i 0) "")
            ((let ((c (string-ref path i)))
               (or (char=? c #\/) (char=? c #\\)))
             (substring path 0 (+ i 1)))
            (else (loop (- i 1))))))

  (define (program-vicinity)
    (let ((cl (command-line)))
      (if (and (pair? cl) (pair? (cdr cl)) (string? (cadr cl)))
          (%dirname (cadr cl))
          "")))

  (define (library-vicinity) "")
  (define (implementation-vicinity) "")
  (define (user-vicinity) "")

  (define (home-vicinity)
    (let ((h (get-environment-variable "HOME")))
      (if (string? h)
          (if (vicinity:suffix? #\/) (string-append h "/") h)
          "")))

  (define (make-vicinity dirpath)
    (if (string? dirpath)
        dirpath
        (%fail 'make-vicinity 'not-a-string dirpath)))

  (define (pathname->vicinity path) (%dirname path))

  (define (vicinity:suffix? chr)
    (and (char? chr) (or (char=? chr #\/) (char=? chr #\\))))

  (define (in-vicinity vicinity filename)
    (if (and (string? vicinity) (string? filename))
        (string-append vicinity filename)
        (%fail 'in-vicinity vicinity filename)))

  (define (sub-vicinity vicinity name)
    (if (and (string? vicinity) (string? name))
        (string-append vicinity name "/")
        (%fail 'sub-vicinity vicinity name))))
