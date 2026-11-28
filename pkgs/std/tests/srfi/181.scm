;;; Tests for SRFI 181 (custom ports, transcoders and codecs).
(import (rnrs)
  (only (scheme base) string-set! file-error?)
  (srfi 64)
  (srfi 181))

(test-begin "srfi 181")

(test-group "custom textual input port"
  (let* ((data "hi")
         (pos 0)
         (p (make-custom-textual-input-port
             "test-port"
             (lambda (s start n)
               (if (>= pos (string-length data))
                   0
                   (let ((k (min n (- (string-length data) pos))))
                     (do ((i 0 (+ i 1)))
                         ((= i k))
                       (string-set! s (+ start i) (string-ref data (+ pos i))))
                     (set! pos (+ pos k))
                     k)))
             #f #f #f)))
    (test-equal "hi" (get-string-n p 2))
    (test-assert (eof-object? (get-char p)))))

(test-group "custom binary output port"
  (let-values (((out get) (open-bytevector-output-port)))
    (let ((p (make-custom-binary-output-port
              "sink"
              (lambda (bv start n)
                (put-bytevector out bv start n)
                n)
              #f #f #f)))
      (put-u8 p 65)
      (flush-output-port p)
      (close-port p)
      (test-equal (u8-list->bytevector '(65)) (get)))))

(test-group "custom binary output port with flush"
  ;; Capy bug: the builtin make-custom-binary-output-port takes only the five required
  ;; arguments, not SRFI 181's optional flush procedure, so this call raises an arity error.
  ;; The test is marked as an expected failure until the builtin accepts the sixth argument.
  (define written 0)
  (test-expect-fail 1)
  (test-equal 1
    (guard (e (#t 'arity-error))
      (let ((p (make-custom-binary-output-port
                "counter"
                (lambda (bv start n) (set! written (+ written n)) n)
                #f #f #f
                (lambda () #t))))
        (put-u8 p 1)
        (flush-output-port p)
        written))))

(test-group "codecs and transcoders"
  (test-assert (eq? (utf-8-codec) (make-codec "UTF-8")))
  (test-assert (eq? (latin-1-codec) (make-codec "iso-8859-1")))
  (test-assert (eq? (utf-16-codec) (make-codec "utf-16")))
  (test-equal "hi"
    (bytevector->string (u8-list->bytevector '(104 105)) (make-transcoder (utf-8-codec))))
  (test-equal (u8-list->bytevector '(104 105))
    (string->bytevector "hi" (make-transcoder (utf-8-codec))))
  (test-assert (memq (native-eol-style) '(lf crlf cr none)))
  (test-assert (not (eq? (native-eol-style) 'none))))

(test-group "errors"
  (test-assert (unknown-encoding-error? (guard (e (#t e)) (make-codec "no-such-encoding"))))
  (test-equal "no-such-encoding"
    (guard (e ((unknown-encoding-error? e) (unknown-encoding-error-name e)))
      (make-codec "no-such-encoding")))
  (test-assert (file-error? (make-file-error "x")))
  (test-assert (i/o-decoding-error? (guard (e (#t e))
                                      (get-string-all
                                       (transcoded-port
                                        (open-bytevector-input-port
                                         (u8-list->bytevector '(255 254 0)))
                                        (make-transcoder (utf-8-codec)
                                                         'lf 'raise)))))))

(test-end "srfi 181")
