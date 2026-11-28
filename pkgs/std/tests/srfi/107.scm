;;; Tests for SRFI 107. Ported from the old smoke test; each case is one test-equal.
(import (rnrs) (srfi 64) (srfi 107) (rnrs eval) (scheme repl))

(define (check name got want)
  (test-equal name want got))

(test-begin "srfi 107")

;; Smoke test for SRFI 107 (XML reader syntax).
;; Run: capy -L . -s test-107.scm
(define (read-form s)
  (xml-literal-read (open-string-input-port s)))

(check "empty"
       (read-form "#<br/>")
       '($xml-element$ () ($resolve-qname$ br)))
(check "text"
       (read-form "#<p>hi</p>")
       '($xml-element$ () ($resolve-qname$ p) "hi"))
(check "spec-example"
       (read-form "#<a class=\"title\">Result: &{sum}.</a>")
       '($xml-element$ () ($resolve-qname$ a)
           ($xml-attribute$ 'class "title")
           "Result: " sum "."))
(check "nested"
       (read-form "#<ul><li>a</li><li>b</li></ul>")
       '($xml-element$ () ($resolve-qname$ ul)
           ($xml-element$ () ($resolve-qname$ li) "a")
           ($xml-element$ () ($resolve-qname$ li) "b")))
(check "nested-hash-ignored"
       (read-form "#<ul><li>a</li>tail</ul>")
       '($xml-element$ () ($resolve-qname$ ul)
           ($xml-element$ () ($resolve-qname$ li) "a") "tail"))
(check "entities"
       (read-form "#<p>&lt;&gt;&amp;</p>")
       '($xml-element$ () ($resolve-qname$ p)
           $entity$:lt $entity$:gt $entity$:amp))
(check "cdata"
       (read-form "#<p><![CDATA[<raw>&]]></p>")
       '($xml-element$ () ($resolve-qname$ p) "<raw>&"))
(check "comment-dropped"
       (read-form "#<p>a<!-- hush -->b</p>")
       '($xml-element$ () ($resolve-qname$ p) "ab"))
(check "close-slash"
       (read-form "#<p>a</>")
       '($xml-element$ () ($resolve-qname$ p) "a"))
(check "single-attr"
       (read-form "#<p id='x'>t</p>")
       '($xml-element$ () ($resolve-qname$ p)
           ($xml-attribute$ 'id "x") "t"))
(check "namespaces"
       (read-form "#<p2:a xmlns:p1=\"U1\" xmlns=\"D\">x</p2:a>")
       '($xml-element$ ((p1 "U1") (|| "D"))
           ($resolve-qname$ a p2) "x"))

(define env (environment '(rnrs) '(srfi 107)))
(check "eval"
       (eval `(let ((sum 42)) ,(read-form "#<a class=\"t\">v=&{sum}.</a>")) env)
       '($xml-element () a
           (($xml-attribute class "t"))
           ("v=" 42 ".")))

(newline)

(test-end "srfi 107")
