;;; Immutable line index: offset/byte/(line, character) conversions, character counted in 'utf-8,
;;; 'utf-16 or 'utf-32 (LSP encodings). Lines count from 0 and end at `\n`, `\r\n` or `\r`.
;;; Out-of-range positions clamp; one inside a character rounds down to its start.
;;; `line-index-update` rescans only the lines a replacement touches.
;;;   (line-index-offset->position (make-line-index "a\r\nb😀c") 5 'utf-16) => 1, 3

(library (capy text line-index)
  (export make-line-index
    line-index?
    line-index-text
    line-index-length
    line-index-byte-length
    line-index-line-count
    line-index-line-start
    line-index-line-end
    line-index-offset->line
    line-index-offset->position
    line-index-position->offset
    line-index-offset->byte
    line-index-byte->offset
    line-index-update
    position-encoding?)
  (import (rnrs))

  (define-record-type (<line-index> %make-line-index line-index?)
    (fields
      (immutable text line-index-text)
      (immutable starts %starts) ; char offset of every line start
      (immutable bstarts %bstarts) ; byte offset of every line start
      (immutable bytes line-index-byte-length)))

  (define (position-encoding? x)
    (and (memq x '(utf-8 utf-16 utf-32)) #t))

  (define (check-encoding who enc)
    (unless (position-encoding? enc)
      (assertion-violation who "not a position encoding (utf-8, utf-16 or utf-32)" enc)))

  (define (utf8-units ch)
    (let ([n (char->integer ch)])
      (cond [(<= n #x7F) 1] [(<= n #x7FF) 2] [(<= n #xFFFF) 3] [else 4])))

  (define (char-units ch enc)
    (case enc
      [(utf-8) (utf8-units ch)]
      [(utf-16) (if (> (char->integer ch) #xFFFF) 2 1)]
      [else 1]))

  ;; Returns the char and byte offsets of line starts p, FROM < p <= LIMIT; BYTES is FROM's byte
  ;; offset. A start follows `\n`, or a `\r` not followed by `\n`.
  (define (scan-starts text from bytes limit)
    (let ([len (string-length text)])
      (let loop ([i from] [b bytes] [cs '()] [bs '()])
        (if (>= i limit)
          (values (reverse cs) (reverse bs))
          (let* ([c (string-ref text i)]
                 [b (+ b (utf8-units c))])
            (if (or (char=? c #\newline)
                  (and (char=? c #\return)
                    (or (= (+ i 1) len) (not (char=? (string-ref text (+ i 1)) #\newline)))))
              (loop (+ i 1) b (cons (+ i 1) cs) (cons b bs))
              (loop (+ i 1) b cs bs)))))))

  (define (utf8-length-of text from to)
    (let loop ([i from] [b 0])
      (if (>= i to) b (loop (+ i 1) (+ b (utf8-units (string-ref text i)))))))

  (define (make-line-index text)
    (let ([len (string-length text)])
      (let-values ([(cs bs) (scan-starts text 0 0 len)])
        (%make-line-index text
          (list->vector (cons 0 cs))
          (list->vector (cons 0 bs))
          (utf8-length-of text 0 len)))))

  (define (line-index-length idx) (string-length (line-index-text idx)))

  (define (line-index-line-count idx) (vector-length (%starts idx)))

  ;; Last index of sorted V holding a value <= X (V starts with 0, X >= 0).
  (define (floor-search v x)
    (let loop ([lo 0] [hi (- (vector-length v) 1)])
      (if (>= lo hi)
        lo
        (let ([mid (quotient (+ lo hi 1) 2)])
          (if (<= (vector-ref v mid) x) (loop mid hi) (loop lo (- mid 1)))))))

  (define (clamp-line idx line)
    (max 0 (min line (- (line-index-line-count idx) 1))))

  ;; The last line's for LINE past the end.
  (define (line-index-line-start idx line)
    (vector-ref (%starts idx) (clamp-line idx line)))

  ;; Before the terminator.
  (define (line-index-line-end idx line)
    (let* ([line (clamp-line idx line)]
           [text (line-index-text idx)]
           [start (vector-ref (%starts idx) line)])
      (if (= (+ line 1) (line-index-line-count idx))
        (string-length text)
        (let* ([next (vector-ref (%starts idx) (+ line 1))]
               [last (string-ref text (- next 1))])
          (cond
            [(and (char=? last #\newline) (> (- next 1) start)
               (char=? (string-ref text (- next 2)) #\return))
              (- next 2)]
            [(or (char=? last #\newline) (char=? last #\return)) (- next 1)]
            [else next])))))

  (define (clamp-offset idx off)
    (max 0 (min off (line-index-length idx))))

  ;; OFF is clamped to the text.
  (define (line-index-offset->line idx off)
    (floor-search (%starts idx) (clamp-offset idx off)))

  ;; ASCII only, so a column counts the same in every encoding.
  (define (ascii-line? idx line)
    (let ([starts (%starts idx)] [bstarts (%bstarts idx)])
      (if (= (+ line 1) (vector-length starts))
        (= (- (line-index-byte-length idx) (vector-ref bstarts line))
           (- (string-length (line-index-text idx)) (vector-ref starts line)))
        (= (- (vector-ref bstarts (+ line 1)) (vector-ref bstarts line))
           (- (vector-ref starts (+ line 1)) (vector-ref starts line))))))

  ;; Two values: line and character (in ENC units).
  (define (line-index-offset->position idx off enc)
    (check-encoding 'line-index-offset->position enc)
    (let* ([off (clamp-offset idx off)]
           [line (floor-search (%starts idx) off)]
           [start (vector-ref (%starts idx) line)])
      (values line
        (if (or (eq? enc 'utf-32) (ascii-line? idx line))
          (- off start)
          (let ([text (line-index-text idx)])
            (let loop ([i start] [n 0])
              (if (>= i off) n (loop (+ i 1) (+ n (char-units (string-ref text i) enc))))))))))

  ;; Clamped as in the file header.
  (define (line-index-position->offset idx line character enc)
    (check-encoding 'line-index-position->offset enc)
    (let* ([line (clamp-line idx line)]
           [start (vector-ref (%starts idx) line)]
           [end (line-index-line-end idx line)]
           [character (max 0 character)])
      (if (or (eq? enc 'utf-32) (ascii-line? idx line))
        (min end (+ start character))
        (let ([text (line-index-text idx)])
          (let loop ([i start] [n 0])
            (if (>= i end)
              end
              (let ([n (+ n (char-units (string-ref text i) enc))])
                (if (> n character) i (loop (+ i 1) n)))))))))

  ;; UTF-8 byte offset of character offset OFF.
  (define (line-index-offset->byte idx off)
    (let* ([off (clamp-offset idx off)]
           [line (floor-search (%starts idx) off)]
           [start (vector-ref (%starts idx) line)])
      (+ (vector-ref (%bstarts idx) line)
        (utf8-length-of (line-index-text idx) start off))))

  ;; Inside a multi-byte character, its start.
  (define (line-index-byte->offset idx byte)
    (let* ([byte (max 0 (min byte (line-index-byte-length idx)))]
           [line (floor-search (%bstarts idx) byte)]
           [text (line-index-text idx)]
           [len (string-length text)])
      (let loop ([i (vector-ref (%starts idx) line)] [b (vector-ref (%bstarts idx) line)])
        (if (>= i len)
          len
          (let ([b (+ b (utf8-units (string-ref text i)))])
            (if (> b byte) i (loop (+ i 1) b)))))))

  ;; [START, END) replaced by NEW-TEXT; only nearby lines are rescanned, later tables shifted.
  (define (line-index-update idx start end new-text)
    (let* ([old (line-index-text idx)]
           [start (clamp-offset idx start)]
           [end (max start (clamp-offset idx end))]
           [text (string-append (substring old 0 start) new-text
                  (substring old end (string-length old)))]
           [new-end (+ start (string-length new-text))]
           [delta (- (string-length new-text) (- end start))]
           [bdelta (- (utf8-length-of new-text 0 (string-length new-text))
                    (utf8-length-of old start end))]
           [starts (%starts idx)]
           [bstarts (%bstarts idx)]
           ;; A `\r` just before START may now pair with a `\n`, so rescan from its line.
           [first (floor-search starts (max 0 (- start 1)))]
           [after (+ (floor-search starts end) 1)]
           [count (vector-length starts)])
      (let-values ([(cs bs) (scan-starts text (vector-ref starts first)
                             (vector-ref bstarts first) new-end)])
        (let* ([middle (length cs)]
               [n (+ first 1 middle (- count after))]
               [new-starts (make-vector n 0)]
               [new-bstarts (make-vector n 0)])
          (do ([i 0 (+ i 1)]) ((> i first))
            (vector-set! new-starts i (vector-ref starts i))
            (vector-set! new-bstarts i (vector-ref bstarts i)))
          (let loop ([i (+ first 1)] [cs cs] [bs bs])
            (unless (null? cs)
              (vector-set! new-starts i (car cs))
              (vector-set! new-bstarts i (car bs))
              (loop (+ i 1) (cdr cs) (cdr bs))))
          (do ([i after (+ i 1)] [j (+ first 1 middle) (+ j 1)]) ((>= i count))
            (vector-set! new-starts j (+ (vector-ref starts i) delta))
            (vector-set! new-bstarts j (+ (vector-ref bstarts i) bdelta)))
          (%make-line-index text new-starts new-bstarts
            (+ (line-index-byte-length idx) bdelta))))))
  )
