;;; `capy doc`: the API documentation of a package, as HTML or Markdown, in `target/doc/`.

(library (capy pkg doc)
  (export generate-docs!)
  (import (rnrs)
    (rnrs arithmetic bitwise)
    (rnrs hashtables)
    (only (capy) file-exists? file-directory? create-directory* delete-directory* canonicalize-path-string string-prefix? string-split)
    (capy libmap)
    (capy headers)
    (capy path)
    (capy pkg graph)
    (capy pkg manifest)
    (capy pkg ui)
    (only (capy pkg util) string-join string-trim-left string-trim written))

  (define (read-text path)
    (guard (e [#t ""])
      (call-with-input-file path get-string-all)))

    ;; Each field is a string or #f, except SIGNATURES, a list of strings.
  (define-record-type entry (fields comment signatures docstring))

  (define (comment-text line)
    (let loop ([i 0])
      (cond
        [(and (< i (string-length line)) (char=? (string-ref line i) #\;)) (loop (+ i 1))]
        [(and (< i (string-length line)) (char=? (string-ref line i) #\space))
          (substring line (+ i 1) (string-length line))]
        [else (substring line i (string-length line))])))

  (define (comment-line? line)
    (let ([line (string-trim-left line)])
      (and (> (string-length line) 0) (char=? (string-ref line 0) #\;))))

    ;; A comment followed by a blank line is not about what comes after it.
  (define (comment-above lines i)
    (let loop ([j (- i 1)] [out '()])
      (if (and (>= j 0) (comment-line? (vector-ref lines j)))
        (loop (- j 1) (cons (comment-text (string-trim-left (vector-ref lines j))) out))
        (and (pair? out) (string-trim (string-join out "\n"))))))

  (define (head-comment lines)
    (let loop ([j 0] [out '()])
      (cond
        [(and (< j (vector-length lines)) (comment-line? (vector-ref lines j)))
          (loop (+ j 1) (cons (comment-text (string-trim-left (vector-ref lines j))) out))]
        [(and (< j (vector-length lines)) (string=? (string-trim (vector-ref lines j)) "") (null? out))
          (loop (+ j 1) out)]
        [else (and (pair? out) (string-trim (string-join (reverse out) "\n")))])))

  (define (definition-entry definition comment)
    (let ([name (definition-name definition)])
      (make-entry comment
        (if (eq? (definition-kind definition) 'macro)
          (map (lambda (pattern) (written (cons name pattern))) (definition-patterns definition))
          (map (lambda (formals) (written (cons name formals))) (definition-signatures definition)))
        (definition-docstring definition))))

    ;; The comment above a form is about the first name it defines that its code wrote. The first
    ;; definition of a name wins, unless it has no comment and a later one has.
  (define (definition-table definitions lines)
    (let ([table (make-eq-hashtable)] [commented (make-eqv-hashtable)])
      (for-each
        (lambda (definition)
          (let* ([line (definition-line definition)]
                 [comment (and line (not (definition-introduced? definition))
                            (not (hashtable-ref commented line #f))
                            (begin (hashtable-set! commented line #t) #t)
                            (comment-above lines (- line 1)))]
                 [entry (definition-entry definition comment)]
                 [old (hashtable-ref table (definition-name definition) #f)])
            (when (or (not old) (and (not (entry-comment old)) (entry-comment entry)))
              (hashtable-set! table (definition-name definition) entry))))
        definitions)
      table))

    ;; A library the file starts with is described by the comment at the head of the file too.
  (define (library-comment header lines first?)
    (or (comment-above lines (- (library-header-line header) 1))
      (and first? (head-comment lines))))

  (define-record-type doc-library (fields name key exports comment))

  (define (key-name key)
    (if (and (pair? key) (eq? (car key) '|#%pkg|)) (cddr key) key))

  (define (key-package key)
    (and (pair? key) (eq? (car key) '|#%pkg|) (cadr key)))

    ;; A decl's knowns cover only what the compiler could prove, so a `(define (f x) ...)` head
    ;; makes a procedure too.
  (define (kind-of export knowns entry)
    (let ([known (assq (car export) knowns)])
      (cond
        [(eq? (caddr export) 'macro) "syntax"]
        [(and known (eq? (cadr known) 'procedure)) "procedure"]
        [(and entry (pair? (entry-signatures entry))) "procedure"]
        [(and known (eq? (cadr known) 'constant)) "constant"]
        [else "variable"])))

  (define (arity-text mask)
    (define (arguments n) (string-append (number->string n) (if (= n 1) " argument" " arguments")))
    (let ([first (let loop ([i 0]) (if (bitwise-bit-set? mask i) i (loop (+ i 1))))])
      (if (< mask 0)
        (string-append (number->string first) " or more arguments")
        (let ([last (let loop ([i first]) (if (bitwise-bit-set? mask (+ i 1)) (loop (+ i 1)) i))])
          (cond [(= first last) (arguments first)]
            [(= (bitwise-arithmetic-shift-right mask (+ last 1)) 0)
              (string-append (number->string first) " to " (number->string last) " arguments")]
            [else (string-append "between " (number->string first) " and "
                    (number->string (let top ([i last]) (if (= (bitwise-arithmetic-shift-right mask (+ i 1)) 0) i (top (+ i 1)))))
                    " arguments")])))))

  (define (origin-text origin)
    (let ([key (car origin)])
      (string-append "re-exported from " (written (key-name key))
        (if (key-package key) (string-append " (package " (symbol->string (key-package key)) ")") ""))))

    ;; ENTRIES are libmap `(key source fasl ...)` entries with absolute paths. Package builds key
    ;; libraries `(#%pkg NAME . lib)`; toolchain keys are plain, told apart by source path. LIBMAP is
    ;; the path of the libmap of the package build, or #f for the toolchain's.
  (define (package-libraries manifest entries libmap)
    (let* ([name (manifest-name manifest)]
           [source-root (string-append (canonicalize-path-string (manifest-source-directory manifest)) "/")]
           [mine (filter
                  (lambda (e)
                    (and (memq (key-package (car e)) (list name #f))
                      (cadr e) (caddr e)
                      (string-prefix? source-root (cadr e))))
                  entries)]
           [sources (list-sort string<? (fold-left (lambda (seen source) (if (member source seen) seen (cons source seen)))
                                          '() (map cadr mine)))]
           [files (map (lambda (source headers definitions)
                        (list source (list->vector (string-split (read-text source) #\newline))
                          (file-header-libraries headers) (file-definitions-definitions definitions)))
                    sources (read-file-headers sources) (read-file-definitions sources libmap name))])
      (list-sort
        (lambda (a b) (string<? (written (doc-library-name a)) (written (doc-library-name b))))
        (filter values
          (map
            (lambda (e)
              (let* ([lib (find (lambda (lib) (equal? (car lib) (car e))) (fasl-libraries (caddr e)))]
                     [decl (and lib (caddr lib))])
                (and decl
                  (let* ([file (assoc (cadr e) files)]
                         [lines (cadr file)]
                         [headers (caddr file)]
                         [name (key-name (car e))]
                         [header (find (lambda (h) (equal? (library-header-name h) name)) headers)]
                         [definitions (definition-table
                                       (filter (lambda (d) (equal? (definition-key d) (car e))) (cadddr file))
                                       lines)]
                         [knowns (decl-knowns decl)])
                    (make-doc-library name (car e)
                      (list-sort (lambda (a b) (string<? (symbol->string (car a)) (symbol->string (car b))))
                        (map
                          (lambda (export)
                            (list (car export)
                              (kind-of export knowns (hashtable-ref definitions (cadr export) #f))
                              (cadddr export)
                              (hashtable-ref definitions (cadr export) #f)
                              (let ([known (assq (car export) knowns)])
                                (and known (eq? (cadr known) 'procedure) (caddr known)))))
                          (decl-exports decl)))
                      (and header (library-comment header lines (eq? header (car headers)))))))))
            mine)))))

  (define (html-escape s)
    (apply string-append
      (map (lambda (c)
            (case c
              [(#\&) "&amp;"] [(#\<) "&lt;"] [(#\>) "&gt;"] [(#\") "&quot;"]
              [else (string c)]))
        (string->list s))))

  (define (file-stem name)
    (string-join (map (lambda (part)
                (list->string
                  (map (lambda (c) (if (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\- #\_))) c #\_))
                    (string->list (if (symbol? part) (symbol->string part) (number->string part)))))) name)
      "."))

  (define (first-line text)
    (let ([lines (string-split text #\newline)])
      (if (null? lines) "" (car lines))))

  (define style
    (string-append
      ":root{--bg:#fff;--fg:#1c1c1c;--dim:#666;--rule:#ddd;--code:#f4f4f2;--link:#0b5cad}\n"
      "@media(prefers-color-scheme:dark){:root{--bg:#161616;--fg:#e6e6e6;--dim:#999;--rule:#333;--code:#222;--link:#7ab4f5}}\n"
      "body{background:var(--bg);color:var(--fg);font:16px/1.5 system-ui,sans-serif;max-width:50rem;margin:0 auto;padding:1.5rem 1rem}\n"
      "a{color:var(--link)}code,pre{font-family:ui-monospace,Menlo,monospace;font-size:.92em}\n"
      "pre{background:var(--code);padding:.5rem .75rem;border-radius:4px;white-space:pre-wrap;overflow-wrap:anywhere}\n"
      "h1{font-size:1.6rem}h2{border-bottom:1px solid var(--rule);padding-bottom:.2rem;margin-top:2rem}\n"
      "dt{margin-top:1.1rem}dd{margin-left:1rem}.kind{color:var(--dim);font-size:.85em;margin-left:.5rem}\n"
      ".note{color:var(--dim);font-size:.9em}\n"))

  (define (html-page title body)
    (string-append "<!doctype html>\n<html lang=\"en\"><head><meta charset=\"utf-8\">\n"
      "<meta name=\"viewport\" content=\"width=device-width,initial-scale=1\">\n"
      "<title>" (html-escape title) "</title>\n<style>\n" style "</style></head>\n<body>\n"
      body "</body></html>\n"))

  (define (entry-lines export)
    (let ([entry (cadddr export)])
      (if (and entry (pair? (entry-signatures entry)))
        (entry-signatures entry)
        (list (symbol->string (car export))))))

  (define (export-notes export)
    (let ([arity (list-ref export 4)] [entry (cadddr export)])
      (append
        (if (list-ref export 2) (list (origin-text (list-ref export 2))) '())
        (if (and arity (not (and entry (pair? (entry-signatures entry)))))
          (list (string-append "takes " (arity-text arity)))
          '()))))

  (define (export-text export)
    (let ([entry (cadddr export)])
      (append
        (if (and entry (entry-comment entry)) (list (entry-comment entry)) '())
        (if (and entry (entry-docstring entry)) (list (entry-docstring entry)) '()))))

  (define (html-library lib pkg-text)
    (string-append
      "<p class=\"note\"><a href=\"index.html\">" (html-escape pkg-text) "</a></p>\n"
      "<h1><code>" (html-escape (written (doc-library-name lib))) "</code></h1>\n"
      (if (doc-library-comment lib)
        (string-append "<pre>" (html-escape (doc-library-comment lib)) "</pre>\n")
        "")
      "<h2>Exports</h2>\n"
      (if (null? (doc-library-exports lib))
        "<p class=\"note\">The library exports nothing.</p>\n"
        (string-append "<dl>\n"
          (apply string-append
            (map
              (lambda (export)
                (string-append
                  "<dt id=\"" (html-escape (symbol->string (car export))) "\">"
                  (apply string-append
                    (map (lambda (line) (string-append "<code>" (html-escape line) "</code> ")) (entry-lines export)))
                  "<span class=\"kind\">" (cadr export) "</span></dt>\n<dd>"
                  (apply string-append
                    (map (lambda (text) (string-append "<pre>" (html-escape text) "</pre>")) (export-text export)))
                  (apply string-append
                    (map (lambda (note) (string-append "<p class=\"note\">" (html-escape note) "</p>")) (export-notes export)))
                  "</dd>\n"))
              (doc-library-exports lib)))
          "</dl>\n"))))

  (define (html-index pkg-name pkg-version libs)
    (string-append
      "<h1>" (html-escape pkg-name) " <span class=\"note\">" (html-escape pkg-version) "</span></h1>\n"
      "<h2>Libraries</h2>\n<ul>\n"
      (apply string-append
        (map
          (lambda (lib)
            (string-append "<li><a href=\"" (file-stem (doc-library-name lib)) ".html\"><code>"
              (html-escape (written (doc-library-name lib))) "</code></a>"
              (if (doc-library-comment lib)
                (string-append " &mdash; " (html-escape (first-line (doc-library-comment lib))))
                "")
              "</li>\n"))
          libs))
      "</ul>\n"))

  (define (markdown-library lib pkg-text)
    (string-append
      "[" pkg-text "](index.md)\n\n"
      "# `" (written (doc-library-name lib)) "`\n\n"
      (if (doc-library-comment lib) (string-append (doc-library-comment lib) "\n\n") "")
      "## Exports\n\n"
      (if (null? (doc-library-exports lib))
        "The library exports nothing.\n"
        (apply string-append
          (map
            (lambda (export)
              (string-append
                "### `" (symbol->string (car export)) "` (" (cadr export) ")\n\n"
                (apply string-append
                  (map (lambda (line) (string-append "    " line "\n")) (entry-lines export)))
                "\n"
                (apply string-append (map (lambda (text) (string-append text "\n\n")) (export-text export)))
                (apply string-append (map (lambda (note) (string-append "*" note "*\n\n")) (export-notes export)))))
            (doc-library-exports lib))))))

  (define (markdown-index pkg-name pkg-version libs)
    (string-append
      "# " pkg-name " " pkg-version "\n\n## Libraries\n\n"
      (apply string-append
        (map
          (lambda (lib)
            (string-append "- [`" (written (doc-library-name lib)) "`](" (file-stem (doc-library-name lib)) ".md)"
              (if (doc-library-comment lib)
                (string-append " - " (first-line (doc-library-comment lib)))
                "")
              "\n"))
          libs))))

  (define (write-text! path text)
    (call-with-output-file path (lambda (port) (put-string port text))))

    ;; Returns how many libraries it documented.
  (define (generate-docs! manifest entries directory format libmap)
    (let* ([pkg-name (symbol->string (manifest-name manifest))]
           [pkg-version (string-append "v" (manifest-version manifest))]
           [pkg-text (string-append pkg-name " " pkg-version)]
           [libs (package-libraries manifest entries libmap)]
           [html? (string=? format "html")]
           [extension (if html? ".html" ".md")])
      (when (null? libs)
        (fail "the package has no libraries to document: there are none in" (manifest-source manifest)))
      (when (file-exists? directory) (delete-directory* directory))
      (create-directory* directory)
      (write-text! (path-join directory (string-append "index" extension))
        (if html?
          (html-page pkg-text (html-index pkg-name pkg-version libs))
          (markdown-index pkg-name pkg-version libs)))
      (for-each
        (lambda (lib)
          (write-text! (path-join directory (string-append (file-stem (doc-library-name lib)) extension))
            (if html?
              (html-page (written (doc-library-name lib)) (html-library lib pkg-text))
              (markdown-library lib pkg-text))))
        libs)
      (length libs))))
