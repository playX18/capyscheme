;;; SRFI 181: Custom ports and transcoders, mostly the R6RS builtins under the SRFI's names.
;;; Deviations: no `make-custom-textual-input/output-port` (SRFI 181 removes it) or output `flush`
;;; argument (the builtin takes five); `make-codec` knows only latin-1, utf-8, utf-16 and aliases;
;;; `make-file-error` ignores its arguments; the unknown-encoding error is a record, not a condition;
;;; `native-eol-style` returns `lf` where the builtin reports `none`.
(library (srfi 181)
  (export make-custom-binary-input-port make-custom-textual-input-port
          make-custom-binary-output-port make-custom-textual-output-port
          make-custom-binary-input/output-port
          make-codec latin-1-codec utf-8-codec utf-16-codec
          unknown-encoding-error? unknown-encoding-error-name
          make-transcoder native-transcoder native-eol-style transcoded-port
          bytevector->string string->bytevector
          i/o-decoding-error? i/o-encoding-error? i/o-encoding-error-char
          make-file-error)
  (import (except (rnrs) native-eol-style)
          (rename (only (rnrs) native-eol-style) (native-eol-style builtin-native-eol-style)))

  (define-record-type (%unknown-encoding make-unknown-encoding unknown-encoding-error?)
    (fields (immutable name unknown-encoding-error-name)))

  (define (make-codec name)
    (let ((n (string-downcase name)))
      (cond ((member n '("latin-1" "latin1" "iso-8859-1" "iso8859-1" "l1"))
             (latin-1-codec))
            ((member n '("utf-8" "utf8"))
             (utf-8-codec))
            ((member n '("utf-16" "utf16"))
             (utf-16-codec))
            (else (raise (make-unknown-encoding name))))))

  (define (native-eol-style)
    (let ((style (builtin-native-eol-style)))
      (if (eq? style 'none) 'lf style)))

  (define (make-file-error . objs)
    (make-i/o-filename-error (if (pair? objs) (car objs) ""))))
