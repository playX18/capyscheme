;; What psyntax says about code without expanding it: the header of a file and whether a form
;; defines. The forms are read as syntax objects and not looked at here.
(import (scheme base)
  (srfi 64)
  (only (capy) read-syntax)
  (core expander))

(test-begin "expander")

(define (header text)
  (let ([port (open-input-string text)])
    (read-unit-header (lambda () (read-syntax port)))))

(define (names refs) (map import-ref-name refs))

(define (shape h)
  (list (unit-header-kind h)
    (names (unit-header-requires h))
    (map (lambda (l) (list (library-header-name l) (names (library-header-imports l))
                       (library-header-exports l)))
      (unit-header-libraries h))
    (names (unit-header-imports h))))

(test-equal "a file of libraries, with versions dropped and renames resolved"
  '(libraries () (((a b) (((c)) ((d e))) (x y)) ((f) () ())) ())
  (let ([h (header (string-append
                     "(library (a b (1)) (export x (rename p y)) (import (c) (only (d e) q)))\n"
                     "(define-library (f) (begin 1))"))])
    (list (unit-header-kind h)
      (names (unit-header-requires h))
      (map (lambda (l) (list (library-header-name l)
                         (map (lambda (r) (list r)) (names (library-header-imports l)))
                         (library-header-exports l)))
        (unit-header-libraries h))
      (names (unit-header-imports h)))))

(test-equal "imports under cond-expand count in every branch"
  '((c) (d))
  (names (library-header-imports
           (car (unit-header-libraries
                  (header "(library (a) (export) (cond-expand (foo (import (c))) (else (import (d)))))"))))))

(test-equal "a boot file requires boot libraries and imports others in its forms"
  '(boot ((boot prim) (boot control)) () ((core x)))
  (let ([h (header "(|#%require| (boot prim) (boot control))\n(import (core x))\n(define y 1)")])
    (list (unit-header-kind h) (names (unit-header-requires h))
      (unit-header-libraries h) (names (unit-header-imports h)))))

(test-equal "forms that start with imports are a program"
  '(program (((scheme base)) ((srfi 1))))
  (let ([h (header "(import (scheme base))\n(import (srfi 1))\n(display 1)")])
    (list (unit-header-kind h)
      (list (names (list (car (unit-header-imports h))))
        (names (list (cadr (unit-header-imports h))))))))

(test-equal "forms without a header are another kind"
  'other
  (unit-header-kind (header "(define x 1)")))

(test-equal "a name shadowing `import` is not an import"
  'other
  (unit-header-kind (header "(define (import x) x)\n(import 1)")))

(test-end "expander")
