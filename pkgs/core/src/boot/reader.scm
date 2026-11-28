(|#%require| (boot prim) (boot control) (boot records) (boot conditions) (boot violations) (boot raise) (boot exceptions) (boot expand) (boot interpreter) (boot enums) (boot sys) (boot osdep) (boot ports-core) (boot transcoder) (boot binary-ports) (boot textual-ports) (boot custom-ports) (boot file-ports) (boot console-ports) (boot port-api) (boot print) (boot format) (boot str2num) (boot num2str))
(|#%provide| all-defined)

;; Based on https://github.com/lassik/laesare with some minimal modifications
;; to run without macro and module system.

(define <reader>
  (let* ([rtd (make-record-type-descriptor '<reader> #f #f #f #f '#(
                                                                    (immutable port)
                                                                    (immutable file)
                                                                    (mutable line)
                                                                    (mutable column)
                                                                    (mutable saved-line)
                                                                    (mutable saved-column)
                                                                    (mutable fold-case?)
                                                                    (mutable mode)
                                                                    (mutable tolerant?)
                                                                    (mutable nobacktrace?)
                                                                    (mutable byte)
                                                                    (mutable saved-byte)))]
         [rcd (make-record-constructor-descriptor rtd #f #f)])
    (make-record-type '<reader> rtd rcd)))

(define reader? (record-predicate (record-type-rtd <reader>)))
(define %make-reader (record-constructor (record-type-rcd <reader>)))
(define reader-port (record-accessor (record-type-rtd <reader>) 0))
(define reader-file (record-accessor (record-type-rtd <reader>) 1))
(define reader-line (record-accessor (record-type-rtd <reader>) 2))
(define reader-column (record-accessor (record-type-rtd <reader>) 3))
(define reader-saved-line (record-accessor (record-type-rtd <reader>) 4))
(define reader-saved-column (record-accessor (record-type-rtd <reader>) 5))
(define reader-fold-case? (record-accessor (record-type-rtd <reader>) 6))
(define reader-mode (record-accessor (record-type-rtd <reader>) 7))
(define reader-tolerant? (record-accessor (record-type-rtd <reader>) 8))
(define reader-nobacktrace? (record-accessor (record-type-rtd <reader>) 9))
(define reader-byte (record-accessor (record-type-rtd <reader>) 10))
(define reader-saved-byte (record-accessor (record-type-rtd <reader>) 11))

(define reader-line-set! (record-mutator (record-type-rtd <reader>) 2))
(define reader-column-set! (record-mutator (record-type-rtd <reader>) 3))
(define reader-saved-line-set! (record-mutator (record-type-rtd <reader>) 4))
(define reader-saved-column-set! (record-mutator (record-type-rtd <reader>) 5))
(define reader-fold-case-set! (record-mutator (record-type-rtd <reader>) 6))
(define reader-mode-set! (record-mutator (record-type-rtd <reader>) 7))
(define reader-tolerant-set! (record-mutator (record-type-rtd <reader>) 8))
(define reader-nobacktrace-set! (record-mutator (record-type-rtd <reader>) 9))
(define reader-byte-set! (record-mutator (record-type-rtd <reader>) 10))
(define reader-saved-byte-set! (record-mutator (record-type-rtd <reader>) 11))

(define <annotation>
  (let* ([rtd (make-record-type-descriptor '<annotation> #f #f #f #f '#(
                                                                        (immutable expression)
                                                                        (immutable source)
                                                                        (immutable stripped)))]
         [rcd (make-record-constructor-descriptor rtd #f #f)])
    (make-record-type '<annotation> rtd rcd)))

(define annotation? (record-predicate (record-type-rtd <annotation>)))
(define %make-annotation (record-constructor (record-type-rcd <annotation>)))
(define annotation-expression (record-accessor (record-type-rtd <annotation>) 0))
(define annotation-source (record-accessor (record-type-rtd <annotation>) 1))
(define annotation-stripped (record-accessor (record-type-rtd <annotation>) 2))

(define (annotation-source->condition x)
  (if (vector? x)
    (apply make-source-condition (vector->list x))
    (condition)))

(define (source-ref source index default)
  (if (and (vector? source) (< index (vector-length source)))
    (vector-ref source index)
    default))

(define (reader-source r)
  (vector (reader-file r) (reader-saved-line r) (reader-saved-column r)
    #f
    #f
    (reader-saved-byte r)
    #f
    'read
    '()))

(define (finish-source reader source)
  (if (and (vector? source) (>= (vector-length source) 3))
    (vector (vector-ref source 0)
      (vector-ref source 1)
      (vector-ref source 2)
      (reader-line reader)
      (reader-column reader)
      (source-ref source 5 #f)
      (reader-byte reader)
      (source-ref source 7 'read)
      (source-ref source 8 '()))
    source))

;; `datum->syntax` is defined by the expander, which comes after the reader and installs it.
(define $reader-datum->syntax #f)
(define ($set-reader-datum->syntax! proc) (set! $reader-datum->syntax proc))

(define (annotate source stripped datum)
  ($reader-datum->syntax #f datum source))

(define (make-reader port file)
  (%make-reader port file 1 0 1 0 #f 'capy #f #f 0 0))

(define (lexical-condition reader msg irritants . maybe-src)
  (define src (if (pair? maybe-src) (car maybe-src) #f))
  (condition
    (make-lexical-violation)
    (make-message-condition msg)
    (if (vector? src)
      (make-source-condition (vector-ref src 0) (vector-ref src 1) (vector-ref src 2))
      (make-source-condition (reader-file reader) (reader-saved-line reader) (reader-saved-column reader)))
    (make-irritants-condition irritants)))

(define (reader-error reader msg . irritants)
  (raise
    (lexical-condition reader msg irritants)))

;; Like reader-error, but reports the location from source vector SRC (e.g. the
;; opening delimiter of an unclosed compound) instead of the current lexeme.
(define (reader-error-at reader msg src . irritants)
  (raise
    (lexical-condition reader msg irritants src)))

(define (reader-warning reader msg . irritants)
  (if (reader-tolerant? reader)
    (raise-continuable
      (condition
        (make-warning)
        (lexical-condition reader msg irritants)))
    (reader-error reader msg irritants)))
(define (assert-mode p msg modes)
  (unless (memq (reader-mode p) modes)
    (reader-warning p (string-append msg " is not allowed in this mode")
      (reader-mode p))))
(define (eof-warning reader)
  (reader-warning reader "unexpected end of file"))

(define read-datum #f)
(define read-annotated #f)
(define get-token #f)

(let ([rnrs:lookahead-char lookahead-char]
      [rnrs:get-char get-char]
      [rnrs:call-with-string-output-port call-with-string-output-port]
      [rnrs:put-char put-char])

  (define (reader-mark reader)
    (reader-saved-line-set! reader (reader-line reader))
    (reader-saved-column-set! reader (reader-column reader))
    (reader-saved-byte-set! reader (reader-byte reader)))

  ;; Number of bytes of the UTF-8 encoding of C (0 for the eof object).
  (define (utf8-length c)
    (if (char? c)
      (let ([n (char->integer c)])
        (cond [(< n #x80) 1] [(< n #x800) 2] [(< n #x10000) 3] [else 4]))
      0))

  (define (lookahead-char reader) (rnrs:lookahead-char (reader-port reader)))
  (define (get-char reader)
    (let ([c (rnrs:get-char (reader-port reader))])
      ;; a line feed ends a line, and so does a carriage return that no line feed follows
      (if (or (eqv? c #\newline)
              (and (eqv? c #\return) (not (eqv? (lookahead-char reader) #\newline))))
        (begin
          (reader-line-set! reader (+ 1 (reader-line reader)))
          (reader-column-set! reader -1)))
      (reader-column-set! reader (+ 1 (reader-column reader)))
      (reader-byte-set! reader (+ (utf8-length c) (reader-byte reader)))
      c))

  (define (unicode-scalar-value? sv)
    (and (fixnum? sv)
      (<= 0 sv #x10FFFF)
      (not (<= #xD800 sv #xDFFF))))

  (define (char-delimiter? reader c)
    ;; Treats the eof-object as a delimiter
    (or (eof-object? c)
      (char-whitespace? c)
      (case (reader-mode reader)
        ((r6rs capy)
          (memv c '(#\( #\) #\[ #\] #\" #\; #\#)))
        ((r7rs)
          (memv c '(#\( #\) #\" #\; #\|)))
        (else
          (memv c '(#\( #\) #\[ #\] #\" #\; #\# #\|))))))
  (define (get-line reader)
    (rnrs:call-with-string-output-port
      (lambda (out)
        (do ((c (get-char reader) (get-char reader)))
          ((or (eqv? c #\linefeed) (eof-object? c)))
          (rnrs:put-char out c)))))
  (define (get-whitespace reader char)
    (rnrs:call-with-string-output-port
      (lambda (out)
        (let lp ((char char))
          (rnrs:put-char out char)
          (let ((char (lookahead-char reader)))
            (if (and (char? char) (char-whitespace? char))
              (lp (get-char reader))))))))

  ;; Get an inline hex escape (escaped character inside an identifier).
  (define (get-inline-hex-escape p)
    (reader-mark p)
    (let lp ((digits '()))
      (let ((c (get-char p)))
        (cond
          ((eof-object? c)
            (eof-warning p)
            #\xFFFD)
          ((or (char<=? #\0 c #\9)
              (char<=? #\a c #\f)
              (char<=? #\A c #\F))
            (lp (cons c digits)))
          ((and (char=? c #\;) (pair? digits))
            (let ((sv (string->number (list->string (reverse digits)) 16)))
              (cond
                ((unicode-scalar-value? sv)
                  (integer->char sv))
                (else
                  (reader-warning p "Inline hex escape outside valid range" sv)
                  #\xFFFD))))
          (else
            (reader-warning p "Invalid inline hex escape" c)
            #\xFFFD)))))
  (define (special-initial? c)
    (case c
      ((#\! #\$ #\% #\& #\* #\/ #\: #\< #\= #\> #\? #\^ #\_ #\~) #t)
      (else #f)))
  (define (special-subsequent? c)
    (case c
      ((#\! #\$ #\% #\& #\* #\/ #\: #\< #\= #\> #\? #\^ #\_ #\~
          #\+
          #\-
          #\.
          #\@)
        #t)
      (else #f)))
  (define (get-identifier p initial-char pipe-quoted?)
    (let lp ((chars (if initial-char (list initial-char) '())))
      (let ((c (lookahead-char p)))
        (cond
          ((and (char? c)
              (or (char<=? #\a c #\z)
                (char<=? #\A c #\Z)
                (char<=? #\0 c #\9)
                (special-subsequent? c)
                (and (> (char->integer c) 127)
                  (memq (char-general-category c) ;XXX: could be done faster
                    '(Lu Ll Lt Lm Lo Mn Nl No Pd Pc Po Sc Sm Sk So Co Nd Mc Me)))
                (and (memv (reader-mode p) '(rnrs r7rs))
                  (memv c '(#\x200C #\x200D)))))

            (lp (cons (get-char p) chars)))
          ((and pipe-quoted? (char? c) (not (memv c '(#\| #\\))))
            (lp (cons (get-char p) chars)))
          ((or (char-delimiter? p c) (and pipe-quoted? (eqv? c #\|)))
            (if (eqv? c #\|)
              (get-char p))

            (let ((id (list->string (reverse chars))))
              (if (reader-fold-case? p)
                (values 'identifier (string->symbol (string-foldcase id)))
                (values 'identifier (string->symbol id)))))
          ((char=? c #\\) ;\xUUUU;
            (get-char p) ;consume #\\
            (let ((c (get-char p))) ;should be #\x
              (cond ((eqv? c #\x)
                     (lp (cons (get-inline-hex-escape p) chars)))

                (else
                  (if (eof-object? c)
                    (eof-warning p)
                    (reader-warning p "Invalid character following \\"))
                  (lp chars)))))
          (else
            (reader-warning p "Invalid character in identifier" c)
            (get-char p)
            (lp chars))))))
  ;; Get a number from the reader.
  (define (fast-decimal-integer str)
    (let ([len (string-length str)])
      (cond
        [(= len 0) #f]
        [else
          (let* ([c0 (string-ref str 0)]
                 [neg? (char=? c0 #\-)]
                 [pos? (char=? c0 #\+)]
                 [start (if (or neg? pos?) 1 0)]
                 [digit-count (- len start)])
            (if (or (= digit-count 0) (> digit-count 15))
              #f
              (let lp ([i start] [n 0])
                (cond
                  [(= i len) (if neg? (- n) n)]
                  [else
                    (let ([c (string-ref str i)])
                      (if (char<=? #\0 c #\9)
                        (lp (+ i 1)
                          (+ (* n 10) (- (char->integer c) (char->integer #\0))))
                        #f))]))))])))

  ;; SRFI 169: a numeric token may have single underscores between digits of its radix
  ;; (`1_000_000`, `#xdead_beef`, `3.141_592`). Returns STR without them, or #f when an
  ;; underscore is anywhere else (then the token is not a number).
  (define (strip-digit-underscores str)
    (let* ([len (string-length str)]
           [radix (let lp ([i 0] [radix 10])
                    (if (and (< (+ i 1) len) (char=? (string-ref str i) #\#))
                      (lp (+ i 2)
                        (case (char-downcase (string-ref str (+ i 1)))
                          [(#\x) 16] [(#\o) 8] [(#\b) 2] [(#\d) 10] [else radix]))
                      radix))]
           [digit? (lambda (i)
                     (and (< -1 i len)
                       (let ([c (char-downcase (string-ref str i))])
                         (case radix
                           [(16) (or (char<=? #\0 c #\9) (char<=? #\a c #\f))]
                           [(8) (char<=? #\0 c #\7)]
                           [(2) (or (char=? c #\0) (char=? c #\1))]
                           [else (char<=? #\0 c #\9)]))))])
      (let lp ([i 0] [acc '()])
        (cond
          [(= i len) (list->string (reverse acc))]
          [(char=? (string-ref str i) #\_)
           (and (digit? (- i 1)) (digit? (+ i 1)) (lp (+ i 1) acc))]
          [else (lp (+ i 1) (cons (string-ref str i) acc))]))))

  (define (get-number p initial-chars)
    (let lp ((chars initial-chars))
      (let ((c (lookahead-char p)))
        (cond ((and (not (eqv? c #\#)) (char-delimiter? p c))
               ;; The token is classified by `string->number` (boot/str2num.scm), the one number
               ;; parser, so the reader accepts exactly the numeric syntax it accepts. There is
               ;; no separate number lexer.
               (let* ((str (list->string (reverse chars)))
                      (num (or (fast-decimal-integer str)
                            (string->number str)
                            (and (memv #\_ chars)
                              (let ([plain (strip-digit-underscores str)])
                                (and plain (string->number plain)))))))
                 (cond (num
                        (values 'value num))
                   ((and (memq (reader-mode p) '(rnrs r7rs))
                       ;; In rnrs and r7rs modes a token that starts with a digit but is not a
                       ;; number is still read as an identifier (`1+`); nothing rejects it.
                       (not (and (pair? initial-chars)
                             (char<=? #\0 (car initial-chars) #\9))))
                     (values 'identifier (string->symbol str)))
                   (else
                     (values 'identifier (string->symbol str))))))
          (else
            (lp (cons (get-char p) chars)))))))
  ;; Get a string datum from the reader.
  (define (get-string p)
    (let lp ((chars '()))
      (let ((c (lookahead-char p)))
        (cond ((eof-object? c)
               (eof-warning p)
               c)
          ((char=? c #\")
            (get-char p)
            (list->string (reverse chars)))
          ((char=? c #\\) ;escapes
            (get-char p) ;consume #\\
            (let ((c (lookahead-char p)))
              (cond ((eof-object? c)
                     (eof-warning p)
                     c)
                ((or (memv c '(#\tab #\linefeed #\x85 #\x2028))
                    (eq? (char-general-category c) 'Zs))
                  ;; \<intraline whitespace>*<line ending>
                  ;; <intraline whitespace>*
                  (letrec ((skip-intraline-whitespace*
                             (lambda ()
                               (let ((c (lookahead-char p)))
                                 (cond ((eof-object? c)
                                        (eof-warning p)
                                        c)
                                   ((or (char=? c '#\tab)
                                       (eq? (char-general-category c) 'Zs))
                                     (get-char p)
                                     (skip-intraline-whitespace*))))))
                           (skip-newline
                             (lambda ()
                               (let ((c (get-char p)))
                                 ;; XXX: it appears that the port
                                 ;; transcoder is meant to
                                 ;; replace all these linefeeds
                                 ;; with #\linefeed.
                                 (cond ((eof-object? c) c)
                                   ((memv c '(#\linefeed #\x85 #\x2028)))
                                   ((char=? c #\return)
                                     (if (memv (lookahead-char p)
                                          '(#\linefeed #\x85))
                                       (get-char p)))
                                   (else
                                     (reader-warning p "Expected a line ending" c)))))))
                    (skip-intraline-whitespace*)
                    (skip-newline)
                    (skip-intraline-whitespace*)
                    (lp chars)))
                (else
                  (lp (cons
                       (case (get-char p)
                         ((#\") #\")
                         ((#\\) #\\)
                         ((#\a) #\alarm)
                         ((#\b) #\backspace)
                         ((#\t) #\tab)
                         ((#\n) #\linefeed)
                         ((#\v) (assert-mode p "\\v" '(rnrs r6rs capy)) #\vtab)
                         ((#\f) (assert-mode p "\\f" '(rnrs r6rs capy)) #\page)
                         ((#\r) #\return)
                         ((#\|) (assert-mode p "\\|" '(rnrs r7rs capy)) #\|)
                         ((#\x) (get-inline-hex-escape p))
                         (else
                           (reader-warning p "Invalid escape in string" c)
                           #\xFFFD))
                       chars))))))
          (else
            (lp (cons (get-char p) chars)))))))

  ;; Gets a nested comment from the reader.
  (define (get-nested-comment reader)
    ;; The reader is immediately after "#|".
    (rnrs:call-with-string-output-port
      (lambda (out)
        (let lp ((levels 1) (c0 (get-char reader)))
          (let ((c1 (get-char reader)))
            (cond ((eof-object? c0)
                   (eof-warning reader))
              ((and (eqv? c0 #\|) (eqv? c1 #\#))
                (if (not (eqv? levels 1)) (begin
                                           (rnrs:put-char out c0)
                                           (rnrs:put-char out c1)
                                           (lp (- levels 1) (get-char reader)))))
              ((and (eqv? c0 #\#) (eqv? c1 #\|))
                (rnrs:put-char out c0)
                (rnrs:put-char out c1)
                (lp (+ levels 1) (get-char reader)))
              (else
                (rnrs:put-char out c0)
                (lp levels c1))))))))

  ;; Gets a #! !# comment from the reader.
  (define (get-!-comment reader)
    ;; The reader is immediately after "#!".
    (rnrs:call-with-string-output-port
      (lambda (out)
        (let lp ((c0 (get-char reader)))
          (let ((c1 (get-char reader)))
            (cond ((eof-object? c0)
                   (eof-warning reader))
              ((and (eqv? c0 #\!) (eqv? c1 #\#))
                #f)
              (else
                (rnrs:put-char out c0)
                (lp c1))))))))

  ;; Get a comment from the reader (including the terminating whitespace).
  (define (get-comment reader)
    ;; The reader is immediately after #\;.
    (rnrs:call-with-string-output-port
      (lambda (out)
        (let lp ()
          (let ((c (get-char reader)))
            (if (not (eof-object? c)) (begin
                                       (rnrs:put-char out c)
                                       (cond ((memv c '(#\linefeed #\x85 #\x2028 #\x2029)))
                                         ((char=? c #\return)
                                           ;; Weird line ending. This lookahead is what forces
                                           ;; the procedure to include the terminator.
                                           (if (memv (lookahead-char reader) '(#\linefeed #\x85))
                                             (rnrs:put-char out (get-char reader))))
                                         (else
                                           (lp))))))))))

  (define (skip-whitespace reader first)
    (let lp ((char first))
      (let ((char (lookahead-char reader)))
        (if (and (char? char) (char-whitespace? char))
          (lp (get-char reader))))))

  (define (skip-comment reader)
    (let lp ()
      (let ((c (get-char reader)))
        (if (not (eof-object? c))
          (cond ((memv c '(#\linefeed #\x85 #\x2028 #\x2029)))
            ((char=? c #\return)
              (if (memv (lookahead-char reader) '(#\linefeed #\x85))
                (get-char reader)))
            (else
              (lp)))))))

  (define (skip-nested-comment reader)
    ;; The reader is immediately after "#|".
    (let lp ((levels 1) (c0 (get-char reader)))
      (let ((c1 (get-char reader)))
        (cond ((eof-object? c0)
               (eof-warning reader))
          ((and (eqv? c0 #\|) (eqv? c1 #\#))
            (if (not (eqv? levels 1))
              (lp (- levels 1) (get-char reader))))
          ((and (eqv? c0 #\#) (eqv? c1 #\|))
            (lp (+ levels 1) (get-char reader)))
          (else
            (lp levels c1))))))

  ;; Whitespace and comments can appear anywhere.
  (define (atmosphere? type)
    (memq type '(directive whitespace comment inline-comment nested-comment)))

  (define (get-lexeme p)
    (reader:get-token* p #f))

  (define (reader:get-token* p keep-atmosphere?)
    (assert (reader? p))
    (reader-mark p)
    (let ((c (get-char p)))
      (cond
        ((eof-object? c)
          (values 'eof c))
        ((char-whitespace? c)
          (if keep-atmosphere?
            (values 'whitespace (get-whitespace p c))
            (begin
              (skip-whitespace p c)
              (reader:get-token* p keep-atmosphere?))))
        ((char=? c #\;) ;a comment like this one
          (if keep-atmosphere?
            (values 'comment (get-comment p))
            (begin
              (skip-comment p)
              (reader:get-token* p keep-atmosphere?))))
        ((char=? c #\#) ;the mighty octothorpe
          (let ((c (get-char p)))
            (case c
              ((#\:) ; keyword
                (receive (type id) (get-identifier p (get-char p) #f)
                  (values 'value (symbol->keyword id))))
              ((#\() (values 'vector #f))
              ((#\') (values 'abbrev 'syntax))
              ((#\`) (values 'abbrev 'quasisyntax))
              ((#\,)
                (case (lookahead-char p)
                  ((#\@)
                    (get-char p)
                    (values 'abbrev 'unsyntax-splicing))
                  (else (values 'abbrev 'unsyntax))))
              ((#\v) ;r6rs
                (let* ((c1 (and (eqv? (lookahead-char p) #\u) (get-char p)))
                       (c2 (and (eqv? c1 #\u) (eqv? (lookahead-char p) #\8) (get-char p)))
                       (c3 (and (eqv? c2 #\8) (eqv? (lookahead-char p) #\() (get-char p))))
                  (cond ((and (eqv? c1 #\u) (eqv? c2 #\8) (eqv? c3 #\())
                         (assert-mode p "#vu8(" '(rnrs r6rs capy))
                         (values 'bytevector #f))
                    (else
                      (reader-warning p "Expected #vu8(")
                      (get-token p)))))
              ((#\u #\U) ;r7rs
                (let* ((c1 (and (eqv? (lookahead-char p) #\8) (get-char p)))
                       (c2 (and (eqv? c1 #\8) (eqv? (lookahead-char p) #\() (get-char p))))
                  (cond ((and (eqv? c1 #\8) (eqv? c2 #\())
                         (assert-mode p "#u8(" '(rnrs r7rs capy))
                         (values 'bytevector #f))
                    (else
                      (reader-warning p "Expected #u8(")
                      (get-token p)))))
              ((#\;) ;s-expr/datum comment
                (let lp ((atmosphere '()))
                  (receive (type token) (get-token p)
                    (cond ((eq? type 'eof)
                           (eof-warning p)
                           (if keep-atmosphere?
                             (values 'inline-comment (cons (reverse atmosphere) p))
                             (reader:get-token* p keep-atmosphere?)))
                      ((atmosphere? type)
                        (lp (cons (cons type token) atmosphere)))
                      (else
                        (receive (d _) (handle-lexeme p type token #f #t #f)
                          (if keep-atmosphere?
                            (values 'inline-comment (cons (reverse atmosphere) d))
                            (reader:get-token* p keep-atmosphere?))))))))
              ((#\|) ;nested comment
                (if keep-atmosphere?
                  (values 'nested-comment (get-nested-comment p))
                  (begin
                    (skip-nested-comment p)
                    (reader:get-token* p keep-atmosphere?))))
              ((#\!) ;#!r6rs etc
                (let ((next-char (lookahead-char p)))
                  (cond ((and (= (reader-saved-line p) 1) (memv next-char '(#\/ #\space)))
                         (let ((line (reader-saved-line p))
                               (column (reader-saved-column p))
                               (text (get-line p)))
                           (if keep-atmosphere?
                             (values 'shebang (list line column text))
                             (reader:get-token* p keep-atmosphere?))))
                    ((and (char? next-char) (char-alphabetic? next-char))
                      (receive (type id) (get-token p)
                        (cond
                          ((eq? type 'identifier)
                            (case id
                              ;((capyscheme)
                              ;  (assert-mode p '#!capyscheme '(rnrs r6rs capy))
                              ;  (reader-mode-set! p 'capy))
                              ((r6rs) ;r6rs.pdf
                                (assert-mode p "#!r6rs" '(rnrs r6rs capy))
                                (reader-mode-set! p 'r6rs))
                              ((fold-case) ;r6rs-app.pdf
                                (assert-mode p "#!fold-case" '(rnrs r6rs r7rs capy))
                                (reader-fold-case-set! p #t))
                              ((no-fold-case) ;r6rs-app.pdf
                                (assert-mode p "#!no-fold-case" '(rnrs r6rs r7rs capy))
                                (reader-fold-case-set! p #f))
                              ((r7rs) ;oddly missing in r7rs
                                (assert-mode p "#!r7rs" '(rnrs capy))
                                (reader-mode-set! p 'r7rs))
                              ((false) ;r2rs
                                (assert-mode p "#!false" '(rnrs r2rs capy)))
                              ((true) ;r2rs
                                (assert-mode p "#!true" '(rnrs r2rs capy)))
                              ((nobacktrace)
                                (format (current-error-port)
                                  "warning: #!nobacktrace is deprecated; debug is controlled when FASL is loaded~%"))

                              (else
                                (reader-warning p "Invalid directive" type id)))
                            (cond ((assq id '((false . #f) (true . #t)))
                                   =>
                                   (lambda (x) (values 'value (cdr x))))
                              (else
                                (if keep-atmosphere?
                                  (values 'directive id)
                                  (reader:get-token* p keep-atmosphere?)))))
                          (else
                            (reader-warning p "Expected an identifier after #!")
                            (get-token p)))))
                    ((memq (reader-mode p) '(rnrs capy))
                      ;; Guile compat.
                      (get-token p)
                      (values 'comment (get-!-comment p)))
                    (else
                      (reader-warning p "Expected an identifier after #!")
                      (get-token p)))))
              ((#\b #\B #\o #\O #\d #\D #\x #\X #\i #\I #\e #\E)
                (get-number p (list c #\#)))
              ((#\t #\T)
                (unless (char-delimiter? p (lookahead-char p))
                  (if (memq (reader-mode p) '(rnrs r7rs))
                    (let* ((c1 (and (memv (lookahead-char p) '(#\r #\R)) (get-char p)))
                           (c2 (and c1 (memv (lookahead-char p) '(#\u #\U)) (get-char p)))
                           (c3 (and c2 (memv (lookahead-char p) '(#\e #\E)) (get-char p))))
                      (unless (and c1 c2 c3 (char-delimiter? p (lookahead-char p)))
                        (reader-warning p "Expected #true")))
                    (reader-warning p "A delimiter is expected after #t")))
                (values 'value #t))
              ((#\f #\F)
                (unless (char-delimiter? p (lookahead-char p))
                  (if (memq (reader-mode p) '(rnrs r7rs))
                    (let* ((c1 (and (memv (lookahead-char p) '(#\a #\A)) (get-char p)))
                           (c2 (and c1 (memv (lookahead-char p) '(#\l #\L)) (get-char p)))
                           (c3 (and c2 (memv (lookahead-char p) '(#\s #\S)) (get-char p)))
                           (c4 (and c3 (memv (lookahead-char p) '(#\e #\E)) (get-char p))))
                      (unless (and c1 c2 c3 c4 (char-delimiter? p (lookahead-char p)))
                        (reader-warning p "Expected #false" c1 c2 c3 c4)))
                    (reader-warning p "A delimiter is expected after #f")))
                (values 'value #f))
              ((#\\)
                (let lp ((char* '()))
                  (let ((c (lookahead-char p)))
                    (cond ((and (pair? char*) (char-delimiter? p c))
                           (let ((char* (reverse char*)))
                             (cond ((null? char*)
                                    (reader-warning p "Empty character name")
                                    (values 'value #\xFFFD))
                               ((null? (cdr char*)) (values 'value (car char*)))
                               ((char=? (car char*) #\x)
                                 (cond ((for-all (lambda (c)
                                                  (or (char<=? #\0 c #\9)
                                                    (char<=? #\a c #\f)
                                                    (char<=? #\A c #\F)))
                                          (cdr char*))
                                        (let ((sv (string->number (list->string (cdr char*)) 16)))
                                          (cond ((unicode-scalar-value? sv)
                                                 (values 'value (integer->char sv)))
                                            (else
                                              (reader-warning p "Hex-escaped character outside valid range" sv)
                                              (values 'value #\xFFFD)))))
                                   (else
                                     (reader-warning p "Invalid character in hex-escaped character"
                                       (list->string (cdr char*)))
                                     (values 'value #\xFFFD))))
                               (else
                                 (let ((char-name (list->string char*))
                                       (char-names '(("nul" #\null r6rs capy)
                                                     ("null" #\null r7rs capy)
                                                     ("alarm" #\alarm r6rs r7rs capy)
                                                     ("backspace" #\backspace r6rs r7rs capy)
                                                     ("tab" #\tab r6rs r7rs capy)
                                                     ("linefeed" #\linefeed r6rs capy)
                                                     ("newline" #\linefeed r5rs r6rs r7rs capy)
                                                     ("vtab" #\vtab r6rs capy)
                                                     ("page" #\page r6rs capy)
                                                     ("return" #\return r6rs r7rs capy)
                                                     ("esc" #\esc r6rs capy)
                                                     ("escape" #\esc r7rs capy)
                                                     ("space" #\space r5rs r6rs r7rs capy)
                                                     ("delete" #\delete r6rs r7rs capy))))
                                   (cond
                                     ((or (assoc char-name char-names)
                                         (and (reader-fold-case? p)
                                           (assoc (string-foldcase char-name)
                                             char-names)))
                                       =>
                                       (lambda (char-data)
                                         (assert-mode p char-name (cons 'rnrs (cddr char-data)))
                                         (values 'value (cadr char-data))))
                                     (else
                                       (reader-warning p "Invalid character name" char-name)
                                       (values 'value #\xFFFD))))))))
                      ((and (null? char*) (eof-object? c))
                        (eof-warning p)
                        (values 'value #\xFFFD))
                      (else
                        (lp (cons (get-char p) char*)))))))
              ((#\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9)
                (assert-mode p "#<n>=<datum> and #<n>#" '(rnrs r7rs capy))
                (let lp ((char* (list c)))
                  (let ((next (lookahead-char p)))
                    (cond
                      ((eof-object? next)
                        (eof-warning p)
                        (get-char p))
                      ((char<=? #\0 next #\9)
                        (lp (cons (get-char p) char*)))
                      ((char=? next #\=)
                        (get-char p)
                        (values 'label (string->number (list->string (reverse char*)) 10)))
                      ((char=? next #\#)
                        (get-char p)
                        (values 'reference (string->number (list->string (reverse char*)) 10)))
                      (else
                        (reader-warning p "Expected #<n>=<datum> or #<n>#" next)

                        (get-token p))))))
              (else
                (reader-warning p "Invalid #-syntax" c)
                (get-token p)))))
        ((char=? c #\")
          (values 'value (get-string p)))
        ((memv c '(#\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9))
          (get-number p (list c)))
        ((memv c '(#\- #\+)) ;peculiar identifier
          (cond ((and (char=? c #\-) (eqv? #\> (lookahead-char p))) ;->
                 (get-identifier p c #f))
            ((char-delimiter? p (lookahead-char p))
              (values 'identifier (if (eqv? c #\-) '- '+)))
            (else
              (get-number p (list c)))))
        ((char=? c #\.) ;peculiar identifier
          (cond ((char-delimiter? p (lookahead-char p))
                 (values 'dot #f))
            ((and (memq (reader-mode p) '(r6rs capy))
                (eqv? #\. (lookahead-char p)))
              (get-char p) ;consume second dot
              (unless (eqv? #\. (get-char p)) ;consume third dot
                (reader-warning p "Expected the ... identifier"))
              (unless (char-delimiter? p (lookahead-char p))
                (reader-warning p "Expected the ... identifier"))
              (values 'identifier '...))
            (else
              (get-number p (list c)))))
        ((or (char<=? #\a c #\z) (char<=? #\A c #\Z) ;<constituent> and <special initial>
            (special-initial? c)
            (and (memv (reader-mode p) '(rnrs r7rs))
              (or (eqv? c #\@) (memv c '(#\x200C #\x200D))))
            (and (> (char->integer c) 127)
              (memq (char-general-category c)
                '(Lu Ll Lt Lm Lo Mn Nl No Pd Pc Po Sc Sm Sk So Co))))
          (get-identifier p c #f))
        ((char=? c #\@)
          (get-identifier p c #f))
        ((char=? c #\\) ;<inline hex escape>
          (let ((c (get-char p)))
            (cond ((eqv? c #\x)
                   (get-identifier p (get-inline-hex-escape p) #f))
              (else
                (cond ((eof-object? c)
                       (eof-warning p))
                  (else
                    (reader-warning p "Invalid character following \\")))
                (get-token p)))))
        (else
          (case c
            ((#\() (values 'openp #f))
            ((#\)) (values 'closep #f))
            ((#\[) (values 'openb #f))
            ((#\]) (values 'closeb #f))
            ((#\') (values 'abbrev 'quote))
            ((#\`) (values 'abbrev 'quasiquote))
            ((#\,)
              (case (lookahead-char p)
                ((#\@)
                  (get-char p)
                  (values 'abbrev 'unquote-splicing))
                (else (values 'abbrev 'unquote))))
            ((#\|)
              ;(assert-mode p "Quoted identifiers" '(rnrs r7rs))
              (get-identifier p #f 'pipe))
            (else
              (reader-warning p "Invalid leading character" c)
              (get-token p)))))))

  (define (reader:get-token p)
    (reader:get-token* p #t))

  (define (get-compound-datum p src terminator type labels build-annotated?)
    (define vec #f)
    (define vec^ #f)
    (let lp ((head '()) (head^ '()) (prev #f) (prev^ #f) (len 0))
      (call-with-values
        (lambda () (get-lexeme p))
        (lambda (lextype x)
          (case lextype
            [(closep closeb eof)
              (unless (eq? lextype terminator)
                (if (eof-object? x)
                  (reader-error-at p "unexpected end of file: unclosed list" src)
                  (reader-error p "Mismatched parenthesis/bracket" src lextype x terminator)))
              (case type
                [(vector)
                  (let ([s (list->vector head)]
                        [s^ (if build-annotated? (list->vector head^) #f)])
                    (set! vec s)
                    (set! vec^ (if build-annotated? (annotate (finish-source p src) s s^) s))
                    (values vec vec^))]
                [(list)
                  (values head (if build-annotated? (annotate (finish-source p src) head head^) head))]
                [(bytevector)
                  (let ([s (u8-list->bytevector head)])
                    (values s (if build-annotated? (annotate (finish-source p src) s s) s)))]
                [else (reader-error p "internal error in get-compound-datum" type)])]
            [(dot)
              (cond
                [(eq? type 'list)
                  (receive (lextype x) (get-lexeme p)
                    (receive (d d^) (handle-lexeme p lextype x labels #t build-annotated?)
                      (begin
                        (receive (termtype _) (get-lexeme p)
                          (cond
                            [(eq? termtype terminator)]
                            [(eq? termtype 'eof) (eof-warning p)]
                            [else (reader-warning p "Improperly terminated dot list")]))
                        (cond
                          [(pair? prev)
                            (set-cdr! prev d)
                            (when build-annotated? (set-cdr! prev^ d^))]
                          [else (reader-warning p "unexpected dot")])
                        (values head (if build-annotated? (annotate (finish-source p src) head head^) head)))))]
                [else
                  (reader-warning p "Dot used in non-list datum")
                  (lp head head^ prev prev^ len)])]
            [else
              (receive (d d^) (handle-lexeme p lextype x labels #t build-annotated?)
                (cond
                  [(and (eq? type 'bytevector)
                      (not (and (fixnum? d) (<= 0 d 255))))
                    (reader-warning p "Non-byte in bytevector" d)
                    (lp head head^ prev prev^ len)]
                  [else
                    (let ([new-prev (cons d '())]
                          [new-prev^ (if build-annotated? (cons d^ '()) #f)])
                      (when (pair? prev)
                        (set-cdr! prev new-prev))
                      (when (and build-annotated? (pair? prev^))
                        (set-cdr! prev^ new-prev^))

                      (if (pair? head)
                        (lp head head^ new-prev new-prev^ (+ 1 len))
                        (lp new-prev (if build-annotated? new-prev^ '()) new-prev new-prev^ (+ 1 len))))]))])))))

  (define (handle-lexeme p lextype x labels allow-refs? build-annotated?)
    (let ([src (if build-annotated? (reader-source p) #f)])
      (case lextype
        [(openp)
          (get-compound-datum p src 'closep 'list labels build-annotated?)]
        [(openb)
          (get-compound-datum p src 'closeb 'list labels build-annotated?)]
        [(vector)
          (get-compound-datum p src 'closep 'vector labels build-annotated?)]
        [(bytevector)
          (get-compound-datum p src 'closep 'bytevector labels build-annotated?)]
        [(value eof identifier)
          (values x (if build-annotated? (annotate (finish-source p src) x x) x))]
        [(abbrev)
          (receive (type lex) (get-lexeme p)
            (cond
              [(eq? type 'eof)
                (eof-warning p)
                (values lex lex)]
              [else
                (receive (d d^) (handle-lexeme p type lex labels #t build-annotated?)
                  (let ([s (list x d)])
                    (values s (if build-annotated? (annotate (finish-source p src) s (list x d^)) s))))]))]
        [else (reader-warning p "unexpected lexeme" lextype x)])))

  (set! read-datum (lambda (reader)
                    (let ([labels #f])
                      (receive (type x) (get-lexeme reader)
                        (receive (d _) (handle-lexeme reader type x labels #f #f)
                          d)))))
  (set! read-annotated (lambda (reader)
                        (if (not (reader? reader))
                          (assertion-violation 'read-annotated "not a reader" reader))
                        (receive (type x) (get-lexeme reader)
                          (receive (_ d^) (handle-lexeme reader type x #f #f #t)
                            d^))))

  (set! get-token reader:get-token))

(define (get-port-reader port fn)
  (let ([r (%ports/port-reader port)])
    (if r
      r
      (begin
        (let ([reader (make-reader port (or fn (port-name port)))])
          (reader-mode-set! reader (%source-reader-mode))
          (%ports/port-reader-set! port reader)
          reader)))))

(define (get-datum p)
  (read-datum (get-port-reader p #f)))

(define (read . rest)
  (let ([p (if (null? rest) (current-input-port) (car rest))])
    (get-datum p)))

(define (read-syntax . rest)
  "Read a datum with source annotations. Produces #<syntax> objects."
  (define port (if (null? rest) (current-input-port) (car rest)))
  (define exp (read-annotated (get-port-reader port #f)))
  (cond
    [(and (syntax? exp) (eof-object? (syntax-expression exp)))
      (eof-object)]
    [else exp]))
