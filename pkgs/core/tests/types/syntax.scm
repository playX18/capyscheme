;; Examples for the type syntax and the subtyping rules.
(import (core) (capy) (srfi 64) (core types lattice) (core types syntax))

(test-begin "types syntax")

(define (resolve name args) #f)

(define (ty . forms)
  (let ([t (parse-type-forms forms resolve)])
    (if (type-error? t) (error 'ty (type-error-message t) forms) t)))

(define (printed . forms) (type->string (apply ty forms)))
(define (leq . pair) (type-leq? (apply ty (car pair)) (apply ty (cadr pair))))

(test-equal "arrow rule: uncurried" (printed 'fixnum 'fixnum '-> 'fixnum)
  (printed 'fixnum '-> 'fixnum '-> 'fixnum))
(test-equal "no parameters" "(-> flonum)" (printed '-> 'flonum))
(test-equal "parentheses return a procedure" "(fixnum -> (fixnum -> fixnum))"
  (printed 'fixnum '-> '(fixnum -> fixnum)))
(test-equal "declaration forms" '(fixnum -> (fixnum -> fixnum))
  (type->forms (ty 'fixnum '-> '(fixnum -> fixnum))))
(test-assert "value is not a procedure"
  (not (type-leq? (ty 'flonum) (ty 'procedure))))
(test-equal "homogeneous rest" "(number ... -> number)" (printed 'number '... '-> 'number))
(test-equal "minimum arity" "(fixnum fixnum fixnum ... -> boolean)"
  (printed 'fixnum 'fixnum 'fixnum '... '-> 'boolean))
(test-equal "optional positional" "(number #:opt number -> number)"
  (printed 'number '#:opt 'number '-> 'number))
(test-equal "keywords sort by name"
  "(string #:greeting string #:punct string -> string)"
  (printed 'string '#:punct 'string '#:greeting 'string '-> 'string))
(test-equal "required keyword" "(string (required #:mode symbol) -> port)"
  (printed 'string '(required #:mode symbol) '-> 'port))
(test-equal "values" "(integer integer -> (values integer integer))"
  (printed 'integer 'integer '-> '(values integer integer)))
(test-eq "values of one" (base-type 'fixnum) (ty '(values fixnum)))
(test-equal "type variable" "('a -> 'b)" (printed '(quote a) '-> '(quote b)))

(test-equal "named unions" "number" (printed '(or fixnum bignum ratnum flonum compnum)))
(test-equal "named union integer" "integer" (printed '(or bignum fixnum)))
(test-equal "exact-integer is integer" "integer" (printed 'exact-integer))
(test-equal "boolean" "boolean" (printed '(or #t #f)))
(test-equal "literal absorbed" "fixnum" (printed '(or fixnum 42)))
(test-equal "literals sorted" "(or 1 2 (singleton a))" (printed '(or (singleton a) 2 1)))
(test-equal "list" "(list fixnum string)" (printed '(list fixnum string)))
(test-equal "listof" "(listof fixnum)" (printed '(or null (pair fixnum (listof fixnum)))))
(test-equal "nonempty list" "(pair fixnum (listof fixnum))" (printed '(pair fixnum (listof fixnum))))
(test-equal "or flattens and sorts" "(or fixnum string null)" (printed '(or null string fixnum)))
(test-equal "not over kinds"
  "(or number boolean string char symbol keyword eof unspecified bytevector port pair vector box hashtable promise stream parameter thread continuation prompt-tag procedure values object)"
  (printed '(not null)))
(test-equal "empty or and and" '("nothing" "top") (list (printed '(or)) (printed '(and))))

(test-assert "number is above fixnum" (leq '(fixnum) '(number)))
(test-assert "fixnum is not above number" (not (leq '(number) '(fixnum))))
(test-assert "literal below kind" (leq '(42) '(fixnum)))
(test-assert "flonum is not an integer" (not (leq '(flonum) '(integer))))
(test-assert "pair is covariant" (leq '((pair fixnum string)) '((pair number string))))
(test-assert "vector is invariant" (not (leq '((vectorof fixnum)) '((vectorof number)))))
(test-assert "vector of the same type" (leq '((vectorof fixnum)) '((vectorof fixnum))))
(test-assert "any is not top below" (not (leq '(any) '(fixnum))))
(test-assert "any is below top" (leq '(any) '(top)))
(test-assert "any matches in consistent leq"
  (type-consistent-leq? (ty 'any) (ty 'fixnum)))
(test-equal "consistent leq reports each place" 2
  (let ([n 0])
    (type-consistent-leq? (ty '(pair any fixnum)) (ty '(pair string any))
      (lambda (a b) (set! n (+ n 1))))
    n))
(test-assert "result is covariant"
  (leq '(fixnum -> fixnum) '(fixnum -> number)))
(test-assert "parameter is contravariant"
  (leq '(number -> fixnum) '(fixnum -> fixnum)))
(test-assert "parameter is not covariant"
  (not (leq '(fixnum -> fixnum) '(number -> fixnum))))
(test-assert "fewer required parameters is a subtype"
  (leq '(fixnum #:opt fixnum -> fixnum) '(fixnum -> fixnum)))
(test-assert "more required parameters is not"
  (not (leq '(fixnum fixnum -> fixnum) '(fixnum -> fixnum))))
(test-assert "rest accepts positions"
  (leq '(number ... -> number) '(fixnum fixnum -> number)))
(test-assert "positions do not accept a rest"
  (not (leq '(fixnum fixnum -> number) '(number ... -> number))))
(test-assert "required keyword must be supplied"
  (not (leq '((required #:k fixnum) -> fixnum) '(-> fixnum))))
(test-assert "optional keyword is accepted"
  (leq '(#:k fixnum -> fixnum) '(-> fixnum)))
(test-assert "list below listof" (leq '((list fixnum fixnum)) '((listof fixnum))))
(test-assert "listof below pair-or-null"
  (leq '((listof fixnum)) '((or null (pair fixnum (listof fixnum))))))
(test-assert "nonempty list below pair" (leq '((pair fixnum (listof fixnum))) '(pair)))
(test-assert "procedure below procedure" (leq '(fixnum -> fixnum) '(procedure)))

(test-assert "fixnum and flonum are disjoint" (type-disjoint? (ty 'fixnum) (ty 'flonum)))
(test-assert "number and fixnum overlap" (not (type-disjoint? (ty 'number) (ty 'fixnum))))
(test-assert "any is never disjoint" (not (type-disjoint? (ty 'any) (ty 'fixnum))))
(test-assert "variables are never disjoint" (not (type-disjoint? (ty '(quote a)) (ty 'fixnum))))
(test-assert "pairs of disjoint cars are disjoint"
  (type-disjoint? (ty '(pair fixnum top)) (ty '(pair string top))))
(test-assert "records of different lineages are disjoint"
  (type-disjoint? (nominal-type (make-nominal 'a #f #f #f)) (nominal-type (make-nominal 'b #f #f #f))))
(test-assert "unsealed classes may overlap"
  (not (type-disjoint? (nominal-type (make-nominal 'a #f #f #t))
        (nominal-type (make-nominal 'b #f #f #t)))))
(test-assert "sealed classes are disjoint"
  (type-disjoint? (nominal-type (make-nominal 'a #f #t #t))
    (nominal-type (make-nominal 'b #f #f #t))))

(test-equal "join widens beyond four shapes" "(pair (or fixnum string char symbol keyword) top)"
  (type->string
    (join-all (map (lambda (t) (pair-type (base-type t) top-type))
               '(fixnum string char symbol keyword)))))
(test-equal "diff of atoms" "(or fixnum ratnum)"
  (type->string (type-diff (ty 'rational) (ty 'bignum))))
(test-equal "integer? narrowing" "flonum"
  (type->string (type-meet (ty '(or integer flonum)) (ty 'flonum))))
(test-eq "base types are shared" (base-type 'fixnum) (ty 'fixnum))

(define (error-of form)
  (let ([r (parse-type form resolve)]) (and (type-error? r) (type-error-message r))))

(test-equal "unknown name" "unknown type" (error-of 'gizmo))
(test-equal "arity of a constructor" "wrong number of arguments" (error-of '(pair fixnum)))
(test-equal "two results" "an arrow needs exactly one result" (error-of '(fixnum -> fixnum fixnum)))
(test-equal "parameter after rest" "parameter after the rest or a keyword"
  (error-of '(fixnum ... fixnum -> fixnum)))
(test-equal "not over a literal" "not only applies to kinds taken whole" (error-of '(not 42)))
(test-assert "an improper form is an error value" (type-error? (parse-type '(fixnum . string) resolve)))
(test-assert "resolve is consulted"
  (let ([point (nominal-type (make-nominal 'point #f #f #f))])
    (eq? point (parse-type 'point (lambda (name args) (and (eq? name 'point) point))))))

(test-end "types syntax")
