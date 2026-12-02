;;; SRFI 108: Named quasi-literals, portable subset. (named-literal-read [port]) parses &tag{...}
;;; and &tag[expr ...]{...} into ($construct$:tag ...) forms, with SRFI 109 content syntax; the
;;; constructor is user-supplied.
;;; Deviations: `&tag[args]` without braces is accepted; no &~ or &% format specifiers; tag names
;;; are ASCII letters, digits, hyphen, underscore and period.

(define-library (srfi 108)
  (export $<<$ $>>$
          $entity$:lt $entity$:gt $entity$:amp $entity$:quot $entity$:apos
          $entity$:null $entity$:alarm $entity$:backspace $entity$:tab
          $entity$:newline $entity$:return $entity$:escape $entity$:space
          $entity$:delete
          named-literal-read)
  (import (scheme base) (srfi private reader) (srfi private content-reader))
  (begin
    (define (%amp-tag port box pieces c)
      (if (%letter? c)
          (%amp-tag-or-entity port box pieces (list c))
          (%read-error "bad & escape" c)))
    ;; & + tag name: `;` makes an entity, `{` or `[` a nested body
    (define (%amp-tag-or-entity port box pieces acc)
      (let ((c (read-char port)))
        (cond ((eof-object? c)
               (%read-error "unterminated tag"))
              ((char=? c #\;) (%push-entity box pieces acc))
              ((or (char=? c #\{) (char=? c #\[))
               (%read-nested-body port box pieces
                                  (list->string (reverse acc)) c))
              ((%tag-subsequent? c)
               (%amp-tag-or-entity port box pieces (cons c acc)))
              (else (%read-error "bad tag" c)))))
    ;; &tag is consumed and C is { or [; returns the updated reversed pieces
    (define (%read-nested-body port box pieces tag c)
      (let ((ctor (string->symbol (string-append "$construct$:" tag))))
        (if (char=? c #\{)
            (%push-pieces! box (list (cons ctor (%read-parts port))) pieces)
            (let ((args (%read-bracket-args port)))
              (%skip-ws-comments port)
              (if (%peek? port #\{)
                  (begin (read-char port)
                         (let ((parts (%read-parts port)))
                           (%push-pieces! box
                                          (list (append (cons ctor args)
                                                        (cons '$>>$ parts)))
                                          pieces)))
                  (%push-pieces! box
                                 (list (cons ctor args))
                                 pieces))))))
    ;; the content up to the closing }, in order
    (define (%read-parts port)
      (reverse (%read-content port (list '()) '() 0 %amp-tag)))
    (define (%read-bracket-args port)
      (read-char port)
      (%read-bracket-items port "unterminated bracket args"))
    (define (%read-tagname port first)
      (let loop ((acc (list first)))
        (let ((c (peek-char port)))
          (if (and (char? c) (%tag-subsequent? c))
              (begin (read-char port) (loop (cons c acc)))
              (list->string (reverse acc))))))
    (define (named-literal-read . maybe)
      (let ((port (if (pair? maybe) (car maybe) (current-input-port))))
        (parameterize ((%error-prefix "srfi-108: "))
          (if (not (char=? (read-char port) #\&))
              (%read-error "named literal must start with &")
              (let ((c (read-char port)))
                (if (or (eof-object? c) (not (%letter? c)))
                    (%read-error "named literal needs a tag" c)
                    (let ((tag (%read-tagname port c)))
                      (named-literal-read-tag port tag))))))))
    ;; &tag is already consumed
    (define (named-literal-read-tag port tag)
      (let ((ctor (string->symbol (string-append "$construct$:" tag))))
        (%skip-ws-comments port)
        (let ((c (peek-char port)))
          (cond ((eof-object? c)
                 (%read-error "unterminated named literal"))
                ((char=? c #\[)
                 (let ((args (%read-bracket-args port)))
                   (%skip-ws-comments port)
                   (if (%peek? port #\{)
                       (begin (read-char port)
                              (let ((parts (%read-parts port)))
                                (append (cons ctor args) (cons '$>>$ parts))))
                       (cons ctor args))))
                ((char=? c #\{)
                 (read-char port)
                 (cons ctor (%read-literal-body port %amp-tag)))
                (else (%read-error "named literal needs { or [" c))))))
))
