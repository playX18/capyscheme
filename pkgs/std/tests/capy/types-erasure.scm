;; Annotations are erased: a library compiled with them gives the same code as the library with the
;; annotations blanked out (_types/plain). The fasl embeds the source hash, so the code is compared
;; as the compiler dumps it, with the hashes left out.
(import (rnrs) (srfi 64) (capy process) (capy path)
  (only (capy) executable-path delete-file delete-directory*))

(test-begin "types erasure")

(define capyc (path-join (path-directory (executable-path)) "capyc"))

(define (hex? c)
  (or (char<=? #\0 c #\9) (char<=? #\a c #\f)))

(define (without-hashes text)
  (let ([n (string-length text)])
    (let loop ([i 0] [out '()])
      (cond
        [(= i n) (apply string-append (reverse out))]
        [(hex? (string-ref text i))
          (let run ([j i])
            (if (and (< j n) (hex? (string-ref text j)))
              (run (+ j 1))
              (loop j
                (cons (if (= (- j i) 32) "#" (substring text i j)) out))))]
        [else (loop (+ i 1) (cons (string (string-ref text i)) out))]))))

(define (read-text path)
  (call-with-input-file path get-string-all))

(define (compile directory)
  (let* ([p (spawn capyc '("--dump-graph" "-o" "erasure.fasl" "erasure.scm")
              #:cwd directory #:stdin 'null #:stdout 'string #:stderr 'stdout)]
         [status (process-wait p)])
    (unless (eqv? status 0)
      (error 'compile "capyc failed" directory (process-stdout-string p)))
    (let* ([dumps (path-join directory "capy-dumps")]
           [dump (lambda (name) (without-hashes (read-text (path-join dumps name))))]
           [result (list (dump "erasure.fasl.gcps.txt") (dump "erasure.fasl.gcps.opt.txt"))])
      (delete-file (path-join directory "erasure.fasl"))
      (delete-directory* dumps)
      result)))

(define (lines directory)
  (call-with-input-file (path-join directory "erasure.scm")
    (lambda (port)
      (let loop ([out '()])
        (let ([line (get-line port)])
          (if (eof-object? line) (reverse out) (loop (cons line out))))))))

(test-equal "the plain library has every line the annotated one has, as long"
  (map string-length (lines "tests/capy/_types/annotated"))
  (map string-length (lines "tests/capy/_types/plain")))

(test-assert "the code is the same with and without the annotations"
  (equal? (compile "tests/capy/_types/annotated") (compile "tests/capy/_types/plain")))

(test-end "types erasure")
