;;; Watching sources: `(core reload watch)` reloads what changes by itself.

(import (srfi 64) (rnrs) (rnrs eval) (except (capy) filter for-all fxmod partition |#%app|) (core parameters) (core reload)
  (core reload watch) (only (core thread) thread-sleep))

(define dir
  (string-append (or (getenv "TMPDIR") "/tmp") "/capy-watch-"
    (number->string (random 1000000000))))

(create-directory dir)

;; Writes the file of the library `(rt-watch)`, whose `v` is the value of BODY.
(define (put! body)
  (let ([path (string-append dir "/rt-watch.sls")])
    (when (file-exists? path) (delete-file path))
    (call-with-output-file path
      (lambda (port)
        (write `(library (rt-watch) (export v) (import (rnrs)) (define (v) ,body)) port)))))

(define (value) (eval '(v) (environment '(rnrs) '(rt-watch))))

;; Waits until `(v)` is EXPECTED, for ten seconds at most, and returns what it is then.
(define (eventually expected)
  (let loop ([left 200])
    (let ([now (value)])
      (if (or (equal? now expected) (zero? left))
        now
        (begin
          (thread-sleep 0.05)
          (loop (- left 1)))))))

;; Calls `reload-point` until it applies a change, for ten seconds at most. The watcher may
;; not have seen the change yet when it is slow.
(define (reload-point-eventually)
  (let loop ([left 200] [keys (reload-point)])
    (if (or (pair? keys) (zero? left))
      keys
      (begin
        (thread-sleep 0.05)
        (loop (- left 1) (reload-point))))))

;; Long enough for the watcher to have applied a change.
(define (settle) (thread-sleep 1))

(put! 1)

(parameterize ([compile-output-directory dir])
  (test-group "watch.scm"
    (define reloads '())
    (add-reload-hook! (lambda (keys) (set! reloads (cons keys reloads))))

    (test-equal "before any change" 1 (value))
    ; written between being loaded and the watcher's first look
    (put! 2)
    (start-watching dir)
    (test-equal "a change made before watching is applied" 2 (eventually 2))

    (put! 33)
    (test-equal "a change is applied" 33 (eventually 33))
    (test-equal "hooks hear of it" '((rt-watch)) (car reloads))

    (put! '(unbound-in-rt-watch))
    (settle)
    (test-equal "a change that does not compile leaves the code" 33 (value))
    (put! 444)
    (test-equal "and the next one is applied" 444 (eventually 444))

    (stop-watching)
    (put! 5555)
    (settle)
    (test-equal "nothing is applied once watching stops" 444 (value))
    (start-watching dir)
    (test-equal "until it starts again" 5555 (eventually 5555))

    ; from the first reload point on, changes wait for one
    (reload-point)
    (put! 66666)
    (settle)
    (test-equal "a change waits for the reload point" 5555 (value))
    (test-equal "which applies it" '((rt-watch)) (reload-point-eventually))
    (test-equal 66666 (value))
    (test-equal "and does nothing without a change" '() (reload-point))
    (stop-watching)))
