;;; Adapted from the SRFI 29 smoke test (old Capy port). The old test formatted templates with
;;; SRFI 28 `format`, which this batch does not provide, so those cases check the template
;;; strings directly.
(import (rnrs)
  (srfi 64)
  (srfi 29))

(test-begin "srfi 29")

(test-group "lookup by locale"
  (declare-bundle! '(hello) '((greet . "Hello, ~a!")))
  (declare-bundle! '(hello es) '((greet . "Hola, ~a!")))
  (declare-bundle! '(hello es mx) '((greet . "Que tal, ~a!")))
  (test-equal "Hello, ~a!" (localized-template 'hello 'greet))
  (current-language 'es)
  (test-equal "Hola, ~a!" (localized-template 'hello 'greet))
  (current-country 'mx)
  (test-equal "Que tal, ~a!" (localized-template 'hello 'greet))
  (current-country 'ar)
  (test-equal "Hola, ~a!" (localized-template 'hello 'greet))
  (current-language 'fr)
  (test-equal "Hello, ~a!" (localized-template 'hello 'greet))
  (test-equal #f (localized-template 'hello 'nope))
  (test-equal #f (localized-template 'nope 'greet))
  (current-language 'en)
  (current-country #f))

(test-group "locale details"
  (declare-bundle! '(units) '((len . "metres")))
  (declare-bundle! '(units en us) '((len . "feet")))
  (current-country 'us)
  (test-equal "feet" (localized-template 'units 'len))
  (test-equal '() (current-locale-details))
  (current-locale-details '(x))
  (test-equal '(x) (current-locale-details))
  (current-locale-details '())
  (current-country #f)
  (test-equal "metres" (localized-template 'units 'len)))

(test-group "store and load"
  (declare-bundle! '(app) '((msg . "v1")))
  (test-assert (store-bundle '(app)))
  (test-equal #f (store-bundle '(ghost)))
  (test-equal #f (load-bundle! '(ghost)))
  (declare-bundle! '(app) '((msg . "v2")))
  (test-equal "v2" (localized-template 'app 'msg))
  (test-assert (load-bundle! '(app)))
  (test-equal "v1" (localized-template 'app 'msg)))

(test-group "argument checks"
  (test-error (declare-bundle! '() '()))
  (test-error (declare-bundle! '(a "b") '()))
  (test-error (declare-bundle! '(a) 'not-a-list))
  (test-error (localized-template "pkg" 'greet))
  (test-error (localized-template 'pkg "greet")))

(test-end "srfi 29")
