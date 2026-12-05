;;; Native extensions: (require-native-extension NAME) loads, at run time, the manifest's `native`
;;; extension NAME (or key `(|#%native| <package-id> <name>)` if ambiguous). It is looked up in
;;; the libmap at compile time (missing is a compile error), its identity is a compile-time
;;; dependency (see `(capy pkg native)`), and the constant key lets `capyc --static --exe` ship it.
;;; The extension registers procedures in a module; take them with `native-extension-ref`.

(library (capy native)
  (export require-native-extension native-extension-ref)
  (import (rnrs) (except (capy) filter for-all fxmod partition |#%app|))

  ;; NAME in MODULE (a library name), as registered by a loaded extension.
  (define (native-extension-ref module name)
    (instance-ref (library-instance (root-library-registry) module) name))

  (define-syntax require-native-extension
    (lambda (stx)
      (syntax-case stx ()
        [(_ spec)
          (let ([key (linker-require-native! (syntax->datum #'spec))])
            (with-syntax ([key (datum->syntax #'spec key)])
              #'(load-native-extension 'key)))]))))
