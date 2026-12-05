(library (core foreign-library)
  (export
    load-foreign-library
    foreign-library?
    foreign-library-pointer
    foreign-library-function
    foreign-library-handle
    ->foreign-library)
  (import (except (capy) file-name-separator? define)
    (except (core primitives) define)
    (rename (only (core kw) new-define) (new-define define))
    (core foreign)
    (core records)
    (core optargs)
    (core files)
    (core match))

  (define-record-type
    (<foreign-library> make-foreign-library foreign-library?)
    (fields
      filename
      (mutable handle
        foreign-library-handle
        set-foreign-library-handle!)))

  (define system-library-extensions (list (dll-suffix)))

  (define (has-extension? head exts)
    (match exts
      (() #f)
      ((ext . exts)
        (or (string-contains head ext)
          (has-extension? head exts)))))

  (define (file-exists-with-extension head extensions)
    (if (has-extension? head extensions)
      (and (file-exists? head) head)
      (let lp ((exts extensions))
        (match exts
          (() #f)
          ((ext . exts)
            (let ((head (string-append head ext)))
              (if (file-exists? head)
                head
                (lp exts))))))))

  (define (file-exists-in-path-with-extension basename path exts)
    (match path
      (() #f)
      ((dir . path)
        (or (file-exists-with-extension (in-vicinity dir basename) exts)
          (file-exists-in-path-with-extension basename path exts)))))

  (define (default-search-path)
    '("./"))

  (define (load-foreign-library . opts)

    (let-optionals opts ((filename #f)
                         (extensions system-library-extensions)
                         (search-path (default-search-path))
                         (search-system-paths? #t)
                         (lazy? #t)
                         (global? #f))
      (when filename
        (check-c-string 'load-foreign-library filename))
      (define (error-not-found)
        (error 'load-foreign-library
          (format #f "Could not find foreign library '~a'" filename)))
      (define flags
        (logior (if lazy? RTLD_LAZY RTLD_NOW)
          (if global? RTLD_GLOBAL RTLD_LOCAL)))
      (define (dlopen* name)
        (dlopen name flags))
      (make-foreign-library
        filename
        (cond
          ((not filename)
            (dlopen* #f))
          ((or (absolute-file-name? filename)
              (string-any file-name-separator? filename))
            (cond
              ((file-exists-with-extension filename extensions)
                =>
                dlopen*)
              (else (error-not-found))))
          ((file-exists? filename) => dlopen*)
          ((file-exists-in-path-with-extension filename search-path extensions)
            =>
            dlopen*)
          (search-system-paths?
            (if (or (null? extensions) (has-extension? filename extensions))
              (dlopen* filename)
              (let lp ((extensions extensions))
                (match extensions
                  ((extension)
                    (dlopen* (string-append filename extension)))
                  ((extension . extensions)
                    (or (with-exception-handler
                         (lambda (exn) #f)
                         (lambda () (dlopen* (string-append filename extension))))
                      (lp extensions)))))))
          (else (error-not-found))))))
  (define (->foreign-library lib)
    (if (foreign-library? lib)
      lib
      (load-foreign-library lib)))
      
  (define (check-c-string who s)
    (unless (string? s)
      (assertion-violation who "expected a string" s))
    (when (string-contains s (string (integer->char 0)))
      (assertion-violation who "string contains a NUL character" s)))

  (define (foreign-library-pointer lib name)
    (check-c-string 'foreign-library-pointer name)
    (let ([handle (foreign-library-handle (->foreign-library lib))])
      (dlsym handle name)))
  (define (foreign-library-function lib name #:return [return void] #:arguments [arguments '()]
            #:variadic? [variadic? #f] #:blocking? [blocking? #t])
    (let ([ptr (foreign-library-pointer lib name)])
      (pointer->procedure return ptr arguments variadic? blocking?))))
