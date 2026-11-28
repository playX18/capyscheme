;;; SRFI 241 tests: the old smoke-test cases, every example of the specification, the tests of
;;; the reference implementation, and extra cases for ellipses, catamorphisms and quasiquote.
(import (rnrs) (rnrs mutable-pairs) (srfi 64) (srfi 241)
        (prefix (only (srfi 241 match quasiquote) quasiquote) ext:)
        (prefix (srfi 241 match) m:))

(test-begin "srfi 241")

;; Each old check (name actual expected) is a test-equal with the same arguments.
(define-syntax check
  (syntax-rules ()
    ((_ name actual expected) (test-equal name expected actual))))

(check "symbol literal" (match 'a [a 1] [b 2]) 1)
(check "symbol miss" (match 'b [a 1] [b 2]) 2)
(check "number" (match 3 [3 'three] [,x 'other]) 'three)
(check "number miss" (match 4 [3 'three] [,x 'other]) 'other)
(check "string" (match "hi" ["hi" 1] [,x 2]) 1)
(check "bool" (match #f [#t 1] [#f 2]) 2)
(check "variable" (match 42 [,x x]) 42)
(check "wildcard" (match 42 [,_ 'wild]) 'wild)
(check "empty" (match '() [() 'empty] [,x 'no]) 'empty)
(check "pair" (match '(1 . 2) [(,a . ,d) (list a d)]) '(1 2))
(check "proper list" (match '(1 2 3) [(,a ,b ,c) (list a b c)]) '(1 2 3))
(check "list miss" (match '(1 2) [(,a ,b ,c) 'yes] [,x 'no]) 'no)
(check "ellipsis tail" (match '(a 17 37) [(a ,x ...) x]) '(17 37))
(check "ellipsis struct"
       (match '(begin (1 5) (2 6)) [(begin (,x ,y) ...) (list x y)])
       '((1 2) (5 6)))
(check "nested ellipsis"
       (match '((a b c d) (e f g) (h i) (j))
         [((,x ,y ...) ...) (list x y)])
       '((a e h j) ((b c d) (f g) (i) ())))
(check "guard pass"
       (match 5 [,n (guard (odd? n)) 'odd] [,m 'even])
       'odd)
(check "guard fail"
       (match 6 [,n (guard (odd? n)) 'odd] [,m 'even])
       'even)
(check "vector" (match '#(1 2) [#(,a ,b) (list a b)]) '(1 2))
(check "vector miss" (match '#(1 2 3) [(#(,a ,b)) 'yes] [,x 'no]) 'no)
(check "vector ellipsis"
       (match '#(0 1 2) [#(,h ,t ...) (list h t)])
       '(0 (1 2)))

(define (fold-right kons knil lis)
  (match lis
    [(,x . ,[x*]) (kons x x*)]
    [() knil]))
(check "fold-right" (fold-right cons '() '(1 2 3)) '(1 2 3))

(check "cata len"
       (let ((len (lambda (lst)
                    (match lst
                      [() 0]
                      [(,x . ,[y]) (+ 1 y)]))))
         (len '(a b c d)))
       4)

(define (split lis)
  (match lis
    [() (values '() '())]
    [(,x) (values `(,x) '())]
    [(,x ,y . ,[odds evens])
      (values `(,x . ,odds) `(,y . ,evens))]))
(check "split multi cata"
       (call-with-values (lambda () (split '(a b c d e f))) list)
       '((a c e) (b d f)))

(define (split2 lis)
  (match lis
    [() (values '() '())]
    [(,x) (values `(,x) '())]
    [(,x ,y . ,[split2 -> odds evens])
      (values `(,x . ,odds) `(,y . ,evens))]))
(check "explicit op cata"
       (call-with-values (lambda () (split2 '(a b c d))) list)
       '((a c) (b d)))

(define simple-eval
  (lambda (x)
    (match x
      [,i (guard (integer? i)) i]
      [(+ ,[x*] ...) (apply + x*)]
      [(* ,[x*] ...) (apply * x*)]
      [(- ,[x] ,[y]) (- x y)]
      [(/ ,[x] ,[y]) (/ x y)]
      [,x (error 'simple-eval "invalid" x)])))
(check "simple-eval" (simple-eval '(+ (- 0 1) (+ 2 3))) 4)

(check "no match raises"
       (guard (c (else 'raised)) (match 1 [2 'two]))
       'raised)
;;; Examples from the specification.

(test-equal "spec: clause selection" 3
  (match '(a 17 37)
    [(a ,x) 1]
    [(b ,x ,y) 2]
    [(a ,x ,y) 3]))
(test-equal "spec: bindings" 629
  (match '(a 17 37)
    [(a ,x) (- x)]
    [(b ,x ,y) (+ x y)]
    [(a ,x ,y) (* x y)]))
(test-equal "spec: ellipsis" '(17 37) (match '(a 17 37) [(a ,x* ...) x*]))
(test-equal "spec: ellipsis over structure" '(1 2 3 4 5 6 7 8)
  (match '(begin (1 5) (2 6) (3 7) (4 8))
    [(begin (,x* ,y*) ...) (append x* y*)]))
(test-equal "spec: nested ellipses" '((a e h j) ((b c d) (f g) (i) ()))
  (match '((a b c d) (e f g) (h i) (j))
    [((,x* ,y** ...) ...) (list x* y**)]))
(test-equal "spec: len with letrec" 4
  (letrec ([len (lambda (lst)
                  (match lst
                    [() 0]
                    [(,x ,x* ...) (+ 1 (len x*))]))])
    (len '(a b c d))))
(test-equal "spec: len with cata" 4
  (let ([len (lambda (lst)
               (match lst
                 [() 0]
                 [(,x . ,[y]) (+ 1 y)]))])
    (len '(a b c d))))
(test-equal "spec: split" '((a c e) (b d f))
  (let ([split (lambda (lis)
                 (match lis
                   [() (values '() '())]
                   [(,x) (values `(,x) '())]
                   [(,x ,y . ,[odds evens])
                    (values `(,x . ,odds) `(,y . ,evens))]))])
    (call-with-values (lambda () (split '(a b c d e f))) list)))
(test-equal "spec: split with operator" '((a c e) (b d f))
  (let ([split (lambda (lis)
                 (match lis
                   [() (values '() '())]
                   [(,x) (values `(,x) '())]
                   [(,x ,y . ,[split -> odds evens])
                    (values `(,x . ,odds) `(,y . ,evens))]))])
    (call-with-values (lambda () (split '(a b c d e f))) list)))
(test-equal "spec: simple-eval" 4
  (let ([simple-eval
         (lambda (x)
           (match x
             [,i (guard (integer? i)) i]
             [(+ ,[x*] ...) (apply + x*)]
             [(* ,[x*] ...) (apply * x*)]
             [(- ,[x] ,[y]) (- x y)]
             [(/ ,[x] ,[y]) (/ x y)]
             [,x (assertion-violation 'simple-eval "invalid expression" x)]))])
    (simple-eval '(+ (- 0 1) (+ 2 3)))))

(define (translate-splicing x)
  (match x
    [(let ([,var* ,expr*] ...) ,body ,body* ...)
     `((lambda ,var* ,body ,@body*) ,@expr*)]
    [,x (assertion-violation 'translate "invalid expression" x)]))
(define (translate x)
  (match x
    [(let ((,var* ,expr*) ...) ,body ,body* ...)
     `((lambda ,var* ,body ,body* ...) ,expr* ...)]
    [,x (assertion-violation 'translate "invalid expression" x)]))
(test-equal "spec: translate with ,@" '((lambda (x y) (+ x y) (* x y)) 3 4)
  (translate-splicing '(let ((x 3) (y 4)) (+ x y) (* x y))))
(test-equal "spec: translate with ellipses" '((lambda (x y) (+ x y) (* x y)) 3 4)
  (translate '(let ((x 3) (y 4)) (+ x y) (* x y))))
(test-assert "spec: translate rejects"
  (guard (c [(assertion-violation? c) #t]) (translate '(foo))))

(define (let->lambda x)
  (match x
    [(let ([,x ,e1 ...] ...) ,b1 ,b2 ...)
     `((lambda (,x ...) ,b1 ,b2 ...)
       (begin ,e1 ...) ...)]))
(test-equal "spec: nested ellipses in template"
  '((lambda (x y) (list x y)) (begin (write 'one) 3) (begin (write 'two) 4))
  (let->lambda '(let ((x (write 'one) 3) (y (write 'two) 4)) (list x y))))

;;; Ellipsis-aware quasiquote examples from the specification, through the library export.

(test-equal "qq: plain" '(list 3 4) (ext:quasiquote (list ,(+ 1 2) 4)))
(test-equal "qq: splicing" '(a 3 4 5 6 b)
  (ext:quasiquote (a ,(+ 1 2) ,@(map abs '(4 -5 6)) b)))
(test-equal "qq: ellipsis for splicing" '(a 3 4 5 6 b)
  (ext:quasiquote (a ,(+ 1 2) ,(map abs '(4 -5 6)) ... b)))
(test-equal "qq: parallel lists" '((1 . a) (2 . b) (3 . c))
  (ext:quasiquote ((,'(1 2 3) . ,'(a b c)) ...)))
(test-equal "qq: nested ellipses" '(((a x) (a 1)) ((a x) (a 2)) ((a x) (a 3)))
  (ext:quasiquote (((a ,'((x 1) (x 2) (x 3))) ...) ...)))
(test-equal "qq: double ellipsis flattens" '((a x) (a 1) (a x) (a 2) (a x) (a 3))
  (ext:quasiquote ((a ,'((x 1) (x 2) (x 3))) ... ...)))
(test-equal "qq: ,@ under ellipsis" '((a x 1) (a x 2) (a x 3))
  (ext:quasiquote ((a ,@'((x 1) (x 2) (x 3))) ...)))
(test-equal "qq: escaped ellipsis" '((1 2 3) ...)
  (ext:quasiquote (... (,'(1 2 3) ...))))
(test-equal "qq: nested quasiquote"
  '(a `(b ,(list 1 2) ... ,(foo 1 3 d) e) f)
  (ext:quasiquote (a (ext:quasiquote (b ,(list 1 2) ... ,(foo ,(list 1 3) ... d) e)) f)))
(test-equal "qq: multi-argument unquote" '(a 3) (ext:quasiquote ((unquote 'a (+ 1 2)))))
(test-equal "qq: multi-argument unquote-splicing" '(a b c d e f)
  (ext:quasiquote ((unquote-splicing '(a b c) '(d e f)))))
(test-equal "qq: inner ellipsis" '((a x 1) (a x 2) (a x 3))
  (ext:quasiquote ((a ,'((x 1) (x 2) (x 3)) ...) ...)))
(test-equal "qq: multi-argument unquote under ellipsis" '(1 2 3 4 5 6)
  (ext:quasiquote ((unquote (list 1 2 3) (list 4 5 6)) ...)))
(test-equal "qq: ,@ followed by ellipsis" '(x 1 x 2 x 3)
  (ext:quasiquote (,@'((x 1) (x 2) (x 3)) ...)))
(test-equal "qq: vector with ellipsis" '#(0 1 2 3)
  (ext:quasiquote #(0 ,'(1 2 3) ...)))
(test-equal "qq: unequal lengths raise" 'av
  (guard (c [(assertion-violation? c) 'av])
    (ext:quasiquote ((,'(1 2 3) . ,'(a b)) ...))))
(test-equal "qq: non-list raises" 'av
  (guard (c [(assertion-violation? c) 'av])
    (ext:quasiquote (,5 ...))))

;;; Quasiquote inside match bodies and guards.

(test-equal "body qq: nested quasiquote"
  '(a `(b ,(list 1 2) ... ,(foo 1 3 d) e) f)
  (match 0 [,_ `(a `(b ,(list 1 2) ... ,(foo ,(list 1 3) ... d) e) f)]))
(test-equal "body qq: double ellipsis" '(list (car a) (car b) (car c) (car d) (car e) (car f) (car g))
  (match '(foo (a) (b c d e) () (f g))
    [(foo (,x ...) ...) `(list (car ,x) ... ...)]))
(test-equal "body qq: zip" '((1 . a) (2 . b) (3 . c))
  (match '((1 2 3) (a b c)) [((,a ...) (,b ...)) `((,a . ,b) ...)]))
(test-equal "body qq: zip of unequal lists raises" 'av
  (guard (c [(assertion-violation? c) 'av])
    (match '((1 2 3) (a b)) [((,a ...) (,b ...)) `((,a . ,b) ...)])))
(test-equal "body qq: non-list under ellipsis raises" 'av
  (guard (c [(assertion-violation? c) 'av])
    (match '(1 2 3 4) [(,a ,b ...) `((,a ,b) ...)])))
(test-equal "guard qq" 'yes
  (match '(1 2) [(,x ...) (guard (equal? `(0 ,x ...) '(0 1 2))) 'yes] [,_ 'no]))
(test-equal "body with definitions" 3
  (match '(1 2) [(,a ,b) (define s (+ a b)) s]))

;;; Ellipses.

(test-equal "ellipsis over compound subpattern" '((1 3 5) (2 4 6))
  (match '((1 2) (3 4) (5 6)) [((,x ,y) ...) (list x y)]))
(test-equal "ellipsis over compound subpattern, empty" '(() ())
  (match '() [((,x ,y) ...) (list x y)]))
(test-equal "ellipsis over compound subpattern, mismatch" 'no
  (match '((1 2) (3)) [((,x ,y) ...) (list x y)] [,_ 'no]))
(test-equal "ellipsis with three variables and a literal" '((1 4) (2 5) (3 6))
  (match '((k 1 2 3) (k 4 5 6)) [((k ,a ,b ,c) ...) (list a b c)]))
(test-equal "nested ellipses with heads" '((a e h j) ((b c d) (f g) (i) ()))
  (match '((a b c d) (e f g) (h i) (j)) [((,x ,y ...) ...) (list x y)]))
(test-equal "triple nesting" '(((1 2) (3)) ((4) ()))
  (match '(((1 2) (3)) ((4) ())) [(((,x ...) ...) ...) x]))
(test-equal "ellipsis followed by tail patterns" '((1 2 3) 4 5)
  (match '(1 2 3 4 5) [(,x ... ,y ,z) (list x y z)]))
(test-equal "ellipsis followed by literal" '(1 2)
  (match '(1 2 end) [(,x ... end) x]))
(test-equal "ellipsis followed by literal, mismatch" 'no
  (match '(1 2 stop) [(,x ... end) x] [,_ 'no]))
(test-equal "ellipsis with too few elements for tail" 'no
  (match '(1) [(,x ... ,y ,z) 'yes] [,_ 'no]))
(test-equal "ellipsis with dotted tail" '((1 2) 3)
  (match '(1 2 . 3) [(,x ... . ,r) (list x r)]))
(test-equal "ellipsis with element and dotted tail" '((1) 2 3)
  (match '(1 2 . 3) [(,x ... ,y . ,r) (list x y r)]))
(test-equal "ellipsis tail on proper list" '((1 2) ())
  (match '(1 2) [(,x ... . ,r) (list x r)]))
(test-equal "prefix, ellipsis, suffix" '(a (b c) d)
  (match '(a b c d) [(,h ,m ... ,l) (list h m l)]))
(test-equal "ellipsis on improper element" 'no
  (match '(1 . 2) [(,x ...) x] [,_ 'no]))
(test-equal "ellipsis on circular list" 'no
  (let ([l (list 1 2)])
    (set-cdr! (cdr l) l)
    (match l [(,x ...) x] [,_ 'no])))
(test-equal "wildcard under ellipsis" '(1 2)
  (match '((1 a) (2 b)) [((,x ,_) ...) x]))

;;; Vectors.

(test-equal "vector exact" '(1 2 3) (match '#(1 2 3) [#(,a ,b ,c) (list a b c)]))
(test-equal "vector length mismatch" 'no (match '#(1 2) [#(,a ,b ,c) 'yes] [,_ 'no]))
(test-equal "vector vs list" 'no (match '(1 2) [#(,a ,b) 'yes] [,_ 'no]))
(test-equal "vector ellipsis in the middle" '(0 (1 2) 3)
  (match '#(0 1 2 3) [#(,a ,b ... ,c) (list a b c)]))
(test-equal "vector ellipsis over compound" '((a b) (1 2))
  (match '#((a . 1) (b . 2)) [#((,k . ,v) ...) (list k v)]))
(test-equal "vector ellipsis empty middle" '(0 () 3)
  (match '#(0 3) [#(,a ,b ... ,c) (list a b c)]))
(test-equal "vector nested" '(1 (2 3))
  (match '(#(1 #(2 3))) [(#(,a #(,b ...))) (list a b)]))

;;; Catamorphisms.

(define (sum-tree t)
  (match t
    [(,[l] . ,[r]) (+ l r)]
    [() 0]
    [,n n]))
(test-equal "cata without operator recurses on the match" 15 (sum-tree '((1 2) (3 (4 5)))))
(test-equal "cata in an anonymous match" 6
  (match '(1 2 3) [(,x . ,[y]) (+ x y)] [() 0]))
(test-equal "cata with operator" '(2 3 4)
  (match '(1 2 3) [(,[(lambda (n) (+ n 1)) -> x] ...) x]))
(test-equal "cata operator is an expression in the clause scope" '(11 12)
  (match '(10 1 2) [(,k ,[(lambda (n) (+ n k)) -> x] ...) x]))
(test-equal "cata with multiple values" '((1 3) (2 4))
  (match '((1 . 2) (3 . 4))
    [(,[(lambda (p) (values (car p) (cdr p))) -> a b] ...) (list a b)]))
(test-equal "cata with zero values" 'done
  (match '(1 2) [(,[(lambda (x) (values)) ->] ...) 'done]))
(test-equal "default cata with multiple values" '(6 12)
  (call-with-values
      (lambda ()
        (match '(1 2 3)
          [() (values 0 0)]
          [(,x . ,[s d]) (values (+ x s) (+ (* 2 x) d))]))
    list))
(test-equal "default cata under nested ellipses" '(6 15)
  (match '(+ (1 2 3) (4 5 6))
    [,n (guard (number? n)) n]
    [(,a ,b ...) (guard (number? a)) (apply + a b)]
    [(+ ,[x] ...) x]))
(test-equal "default cata at depth two" '((1 4) (9))
  (match '(sq (1 2) (3))
    [,n (guard (number? n)) (* n n)]
    [(sq (,[x] ...) ...) x]))
(test-equal "cata sees the original input" '(a 1 2)
  (let ([f (lambda (x)
             (match x
               [(,a ,[b] ...) (cons a b)]
               [,n (guard (number? n)) n]))])
    (f '(a 1 2))))
(test-equal "default cata calls the innermost match" '(inner inner)
  (match '(x (y z))
    [(,_ ,v)
     (match v
       [(,[w] ...) w]
       [,s 'inner])]))
(test-equal "cata in tail with guard" 'ok
  (match '(1 2) [(,[x] ,[y]) (guard #t) 'ok] [,n n]))
(test-equal "guard does not run catas" '(1 1)
  (let ([count 0])
    (let ([r (match '(5)
               [(,[(lambda (x) (set! count (+ count 1)) x) -> y]) (guard #f) 'no]
               [(,[(lambda (x) (set! count (+ count 1)) x) -> y]) y])])
      (list (if (= r 5) 1 0) count))))

;;; Guards.

(test-equal "guard with several expressions" 'small-odd
  (match 3 [,n (guard (odd? n) (< n 10)) 'small-odd] [,_ 'other]))
(test-equal "guard with several expressions, second false" 'other
  (match 13 [,n (guard (odd? n) (< n 10)) 'small-odd] [,_ 'other]))
(test-equal "empty guard" 'yes (match 1 [,_ (guard) 'yes]))
(test-equal "guard falls through to later clauses" '(b 2)
  (match '(2) [(,x) (guard (odd? x)) (list 'a x)] [(,x) (list 'b x)]))

;;; Literals and errors.

(test-assert "atom vs singleton" (match 'a [(,x) #f] [,_ #t]))
(test-assert "else is a symbol" (match 'else [else #t]))
(test-assert "else does not match other symbols"
  (guard (c [(assertion-violation? c) #t]) (match 'whatever [else #f])))
(test-equal "character literal" 'c (match #\a [#\a 'c] [,_ 'no]))
(test-equal "nested literal list" 'ok (match '(1 (2 "x")) [(1 (2 "x")) 'ok] [,_ 'no]))
(test-equal "no match is an assertion violation" 'av
  (guard (c [(assertion-violation? c) 'av]) (match 1 [2 'two])))
(test-equal "no clauses" 'av (guard (c [(assertion-violation? c) 'av]) (match 1)))
(test-equal "repeated pattern variable must be equal" '(same different)
  (list (match '(1 1) [(,x ,x) 'same] [,_ 'different])
        (match '(1 2) [(,x ,x) 'same] [,_ 'different])))
(test-equal "match in tail position" 'done
  (let loop ([n 100000])
    (match n [0 'done] [,k (loop (- k 1))])))
(test-equal "the input expression is evaluated once" 1
  (let ([count 0])
    (match (begin (set! count (+ count 1)) '(1 2)) [(3) 'no] [(,a ,b) 'yes])
    count))
(test-equal "(srfi 241 match) exports match" 2 (m:match '(1 2) [(,_ ,x) x]))

;;; Tests from the reference implementation.

(define parse1
  (lambda (x)
    (define Prog
      (lambda (x)
        (match x
          [(program ,[Stmt -> s*] ... ,[Expr -> e]) `(begin ,s* ... ,e)]
          [,x (assertion-violation 'parse "invalid program" x)])))
    (define Stmt
      (lambda (x)
        (match x
          [(if ,[Expr -> e] ,[Stmt -> s1] ,[Stmt -> s2]) `(if ,e ,s1 ,s2)]
          [(set! ,v ,[Expr -> e]) (guard (symbol? v)) `(set! ,v ,e)]
          [,x (assertion-violation 'parse "invalid statement" x)])))
    (define Expr
      (lambda (x)
        (match x
          [,v (guard (symbol? v)) v]
          [,n (guard (integer? n)) n]
          [(if ,[e1] ,[e2] ,[e3]) `(if ,e1 ,e2 ,e3)]
          [(,[rator] ,[rand*] ...) `(,rator ,rand* ...)]
          [,x (assertion-violation 'parse "invalid expression" x)])))
    (Prog x)))
(test-equal "reference: parse1" '(begin (set! x 3) (+ x 4))
  (parse1 '(program (set! x 3) (+ x 4))))

(define parse2
  (lambda (x)
    (define Prog
      (lambda (x)
        (match x
          [(program ,[Stmt -> s*] ... ,[(Expr '()) -> e]) `(begin ,s* ... ,e)]
          [,x (assertion-violation 'parse "invalid program" x)])))
    (define Stmt
      (lambda (x)
        (match x
          [(if ,[(Expr '()) -> e] ,[Stmt -> s1] ,[Stmt -> s2]) `(if ,e ,s1 ,s2)]
          [(set! ,v ,[(Expr '()) -> e]) (guard (symbol? v)) `(set! ,v ,e)]
          [,x (assertion-violation 'parse "invalid statement" x)])))
    (define Expr
      (lambda (env)
        (lambda (x)
          (match x
            [,v (guard (symbol? v)) v]
            [,n (guard (integer? n)) n]
            [(if ,[e1] ,[e2] ,[e3]) (guard (not (memq 'if env))) `(if ,e1 ,e2 ,e3)]
            [(let ([,v ,[e]]) ,[(Expr (cons v env)) -> body])
             (guard (not (memq 'let env)) (symbol? v))
             `(let ([,v ,e]) ,body)]
            [(,[rator] ,[rand*] ...) `(call ,rator ,rand* ...)]
            [,x (assertion-violation 'parse "invalid expression" x)]))))
    (Prog x)))
(test-equal "reference: parse2"
  '(begin (let ([if (if x list values)]) (call if 1 2 3)))
  (parse2 '(program (let ([if (if x list values)]) (if 1 2 3)))))
(test-equal "reference: simple-eval sum" 6 (simple-eval '(+ 1 2 3)))
(test-assert "reference: simple-eval rejects"
  (guard (c [(assertion-violation? c) #t] [(error? c) #t]) (simple-eval '(- 1 2 3))))
(test-end "srfi 241")
