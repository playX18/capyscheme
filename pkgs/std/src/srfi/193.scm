;;; SRFI 193: Command line.
;;;
;;; Capy's R6RS `command-line` depends on how the program was started: `capy FILE.scm ARG ...`
;;; gives ("capy" FILE ARG ...), while `capy-rt -s FILE` and `capy test` give (FILE ARG ...).
;;; This library finds the script as the first or second element that names an existing file;
;;; the command line is then the file name and the arguments that follow it, as the
;;; specification's examples show. With no script it is ("") and there are no arguments.
;;; A relative script path is made absolute against the current directory, with "." and ".."
;;; segments removed; the directory part keeps its trailing slash.
;;;
;;; Deviations from the specification:
;;; - command-name removes only the directory part and a trailing ".scm" extension.
;;; - script-file is computed from the current directory when the script was given as a
;;;   relative path; symbolic links are not resolved, but ".." segments are removed lexically.
(library (srfi 193)
  (export command-line command-name command-args script-file script-directory)
  (import (except (rnrs) command-line)
          (rename (only (rnrs) command-line) (command-line runtime-command-line))
          (only (rnrs files) file-exists?)
          (only (core files) current-directory))

  ;; The runtime command line from the script on, or #f when there is no script.
  (define (script-tail)
    (let ((raw (runtime-command-line)))
      (define (script? x) (and (string? x) (> (string-length x) 0) (file-exists? x)))
      (cond ((and (pair? raw) (script? (car raw))) raw)
            ((and (pair? raw) (pair? (cdr raw)) (script? (cadr raw))) (cdr raw))
            (else #f))))

  (define (command-line)
    (or (script-tail) '("")))

  (define (has-directory-prefix? s)
    (and (> (string-length s) 0) (char=? (string-ref s 0) #\/)))

  (define (last-slash s)
    (let loop ((i (- (string-length s) 1)))
      (cond ((< i 0) #f)
            ((char=? (string-ref s i) #\/) i)
            (else (loop (- i 1))))))

  (define (command-name)
    (let ((name (car (command-line))))
      (if (string=? name "")
          #f
          (let* ((start (let ((i (last-slash name))) (if i (+ i 1) 0)))
                 (base (substring name start (string-length name)))
                 (n (string-length base)))
            (if (and (> n 4) (string=? (substring base (- n 4) n) ".scm"))
                (substring base 0 (- n 4))
                base)))))

  (define (command-args)
    (cdr (command-line)))

  ;; Resolves "." and ".." segments in an absolute path, keeping a trailing slash if present.
  (define (normalize-absolute path)
    (let* ((segments (let split ((chars (string->list path)) (cur '()) (acc '()))
                       (cond ((null? chars)
                              (reverse (if (null? cur) acc (cons (list->string (reverse cur)) acc))))
                             ((char=? (car chars) #\/)
                              (split (cdr chars) '() (cons (list->string (reverse cur)) acc)))
                             (else (split (cdr chars) (cons (car chars) cur) acc)))))
           (resolved (let walk ((segs segments) (out '()))
                       (cond ((null? segs) (reverse out))
                             ((or (string=? (car segs) "") (string=? (car segs) "."))
                              (walk (cdr segs) out))
                             ((string=? (car segs) "..")
                              (walk (cdr segs) (if (null? out) out (cdr out))))
                             (else (walk (cdr segs) (cons (car segs) out))))))
           (joined (let join ((segs resolved))
                     (if (null? segs) "" (string-append "/" (car segs) (join (cdr segs)))))))
      (if (string=? joined "") "/" joined)))

  (define (script-file)
    (let ((tail (script-tail)))
      (and tail
           (let ((path (car tail)))
             (if (has-directory-prefix? path)
                 (normalize-absolute path)
                 (normalize-absolute
                  (string-append (current-directory) "/" path)))))))

  (define (script-directory)
    (let ((file (script-file)))
      (and file
           (let ((i (last-slash file)))
             (substring file 0 (+ i 1))))))
)
