;;; SRFI 148: Eager syntax-rules.
;;;
;;; `em-syntax-rules` is an explicit matcher and expander over syntax objects. The
;;; `(template => pattern)` binding specs work for data templates, and custom ellipses are
;;; honoured.
;;;
;;; Deviations from the specification:
;;; - Input elements in pattern position are not expanded before matching. Doing so needs
;;;   expander access that a portable program does not have.
;;; - Macro output is expanded normally, so a quoted template does not suppress expansion.
;;; - In patterns, 'identifier is treated as a plain pattern variable.
(library (srfi 148)
  (export em-syntax-rules)
  (import (scheme base) (rnrs syntax-case (6)))

    ;; ---------- datum utilities ----------
    (define (%ellipsis? x) (and (symbol? x) (string=? (symbol->string x) "...")))
    ;; replace custom ellipsis symbol E with ... in datum X
    (define (%norm-ellipsis x e)
      (cond ((eq? x e) (string->symbol "..."))
            ((pair? x)
             (cons (%norm-ellipsis (car x) e)
                   (%norm-ellipsis (cdr x) e)))
            ((vector? x)
             (list->vector
              (map (lambda (y) (%norm-ellipsis y e)) (vector->list x))))
            (else x)))
    ;; strip 'identifier in patterns (eager marker => plain variable)
    (define (%strip-eager x)
      (cond ((and (pair? x) (eq? (car x) 'quote)
                  (pair? (cdr x)) (symbol? (car (cdr x)))
                  (null? (cdr (cdr x))))
             (car (cdr x)))
            ((pair? x)
             (cons (%strip-eager (car x)) (%strip-eager (cdr x))))
            ((vector? x)
             (list->vector (map %strip-eager (vector->list x))))
            (else x)))
    ;; ---------- environments ----------
    ;; env: alist of (symbol kind . payload); kind = scalar/ellipsis
    (define (%env-lookup env sym)
      (let loop ((xs env))
        (cond ((null? xs) #f)
              ((eq? (car (car xs)) sym) (car xs))
              (else (loop (cdr xs))))))
    ;; same-ish comparison for duplicate bindings
    (define (%same-syntax? a b)
      (cond ((and (identifier? a) (identifier? b))
             (free-identifier=? a b))
            ((or (identifier? a) (identifier? b)) #f)
            (else (equal? (syntax->datum a) (syntax->datum b)))))

    ;; portable syntax list -> list of syntax objects
    (define (%syntax-list stx)
      (syntax-case stx ()
        (() '())
        ((a . b) (cons #'a (%syntax-list #'b)))))
    ;; merge ENV2 into ENV1; #f on conflicting duplicate binding
    (define (%env-merge env1 env2)
      (let loop ((xs env2) (acc env1))
        (if (null? xs)
            acc
            (let ((e (car xs)))
              (let ((old (%env-lookup acc (car e))))
                (cond ((not old) (loop (cdr xs) (cons e acc)))
                      ((and (eq? (car (cdr e)) 'scalar)
                            (eq? (car (cdr old)) 'scalar)
                            (%same-syntax? (cdr (cdr e)) (cdr (cdr old))))
                       (loop (cdr xs) acc))
                      ((and (eq? (car (cdr e)) 'ellipsis)
                            (eq? (car (cdr old)) 'ellipsis)
                            (equal? (syntax->datum (cdr (cdr e)))
                                    (syntax->datum (cdr (cdr old)))))
                       (loop (cdr xs) acc))
                      (else #f)))))))
    ;; match PAT (datum) against IN (syntax); LITS = literal syntax list.
    ;; returns env or #f. ELLIPSIS? marks collection mode.
    (define (%match pat in lits ellipsis?)
      (cond ((and (symbol? pat) (string=? (symbol->string pat) "_"))
             '())
            ((symbol? pat)
             (if (%literal? pat lits)
                 (if (and (identifier? in) (%free-of? in pat lits))
                     '()
                     #f)
                 (list (cons pat
                             (cons (if ellipsis? 'ellipsis 'scalar) in)))))
            ((null? pat)
             (if (and (not (identifier? in))
                      (null? (syntax->datum in)))
                 '()
                 #f))
            ((vector? pat)
             (if (vector? (syntax->datum in))
                 (%match-list (vector->list pat)
                              (%syntax-list in) lits ellipsis?)
                 #f))
            ((pair? pat)
             (if (or (not (list? pat))
                     (not (list? (syntax->datum in))))
                 #f
                 (%match-list pat (%syntax-list in) lits ellipsis?)))
            (else
             ;; literal datum: compare datum values
             (if (equal? pat (syntax->datum in)) '() #f))))
    ;; literals are matched by name (portable subset)
    (define (%literal? sym lits)
      (let loop ((xs lits))
        (cond ((null? xs) #f)
              ((and (symbol? (car xs))
                    (string=? (symbol->string (car xs))
                              (symbol->string sym)))
               #t)
              (else (loop (cdr xs))))))
    (define (%free-of? in sym lits)
      (and (identifier? in) (%literal? sym lits)))
    (define (%has-ellipsis? pat)
      (cond ((%ellipsis? pat) #t)
            ((pair? pat)
             (or (%has-ellipsis? (car pat)) (%has-ellipsis? (cdr pat))))
            ((vector? pat)
             (let loop ((xs (vector->list pat)))
               (and (pair? xs)
                    (or (%has-ellipsis? (car xs)) (loop (cdr xs))))))
            (else #f)))
    ;; match a proper pattern list against input syntax list
    ;; handles one ... group: (pre ... post)
    (define (%match-list pats inps lits ellipsis?)
      (let ((pos (%ellipsis-pos pats)))
        (if (not pos)
            ;; 1:1 matching
            (if (not (= (length pats) (length inps)))
                #f
                (let loop ((ps pats) (is inps) (acc '()))
                  (if (null? ps)
                      acc
                      (let ((e (%match (car ps) (car is) lits ellipsis?)))
                        (if (not e)
                            #f
                            (let ((m (%env-merge acc e)))
                              (if (not m) #f (loop (cdr ps) (cdr is) m))))))))
            ;; (pre rep ... post)
            (let ((pre (car pos)) (rep (car (cdr pos)))
                  (post (car (cdr (cdr pos)))))
              (if (< (length inps) (+ (length pre) (length post)))
                  #f
                  (let ((pre-env (%match-list pre
                                              (%take inps (length pre))
                                              lits ellipsis?)))
                    (if (not pre-env)
                        #f
                        (let ((post-env
                               (%match-list
                                post
                                (%drop inps
                                       (- (length inps) (length post)))
                                lits ellipsis?)))
                          (if (not post-env)
                              #f
                              (let ((mid (%drop (%take
                                                 inps
                                                 (- (length inps)
                                                    (length post)))
                                                (length pre))))
                                (let ((mid-env (%match-each rep mid lits)))
                                  (if (not mid-env)
                                      #f
                                      (let ((m (%env-merge pre-env mid-env)))
                                        (if (not m)
                                            #f
                                            (%env-merge m post-env)))))))))))))))
    (define (%ellipsis-pos pats)
      (let loop ((xs pats) (pre '()))
        (cond ((null? xs) #f)
              ((%ellipsis? (car xs))
               (if (null? pre)
                   #f
                   (list (reverse (cdr pre)) (car pre) (cdr xs))))
              (else (loop (cdr xs) (cons (car xs) pre))))))
    ;; all non-literal pattern variables in datum (except ... and _)
    (define (%pattern-vars p lits)
      (cond ((symbol? p)
             (if (or (%ellipsis? p)
                     (string=? (symbol->string p) "_")
                     (%literal? p lits))
                 '()
                 (list p)))
            ((pair? p)
             (%union-syms (%pattern-vars (car p) lits)
                          (%pattern-vars (cdr p) lits)))
            ((vector? p)
             (let loop ((xs (vector->list p)) (acc '()))
               (if (null? xs) acc
                   (loop (cdr xs)
                         (%union-syms acc
                                      (%pattern-vars (car xs) lits))))))
            (else '())))
    ;; match REP against each input; collect ellipsis bindings.
    ;; vars with zero matches bind to empty lists.
    (define (%match-each rep inps lits)
      (let ((seed (map (lambda (v) (cons v (cons 'ellipsis '())))
                       (%pattern-vars rep lits))))
        (let loop ((xs inps) (acc seed))
          (if (null? xs)
              acc
              (let ((e (%match rep (car xs) lits #t)))
                (if (not e)
                    #f
                    (let ((m (%merge-collect acc e)))
                      (if (not m) #f (loop (cdr xs) m)))))))))
    ;; merge collection envs: same var appends payloads
    (define (%merge-collect acc e)
      (let loop ((xs e) (a acc))
        (if (null? xs)
            a
            (let ((old (%env-lookup a (car (car xs)))))
              (if (not old)
                  (loop (cdr xs)
                        (cons (cons (car (car xs))
                                    (cons 'ellipsis
                                          (list (cdr (cdr (car xs))))))
                              a))
                  (if (eq? (car (cdr old)) 'ellipsis)
                      (loop (cdr xs)
                            (cons (cons (car (car xs))
                                        (cons 'ellipsis
                                              (append (cdr (cdr old))
                                                      (list (cdr (cdr
                                                                  (car xs)))))))
                                  (%env-remove a (car (car xs)))))
                      #f))))))
    (define (%env-remove env sym)
      (cond ((null? env) '())
            ((eq? (car (car env)) sym) (cdr env))
            (else (cons (car env) (%env-remove (cdr env) sym)))))
    (define (%take xs n)
      (if (or (= n 0) (null? xs)) '()
          (cons (car xs) (%take (cdr xs) (- n 1)))))
    (define (%drop xs n)
      (if (or (= n 0) (null? xs)) xs
          (%drop (cdr xs) (- n 1))))
    ;; ---------- template expander ----------
    ;; vars bound with kind ellipsis map to lists; replicate (t ...)
    (define (%ellipsis-vars t env)
      (cond ((symbol? t)
             (let ((b (%env-lookup env t)))
               (if (and b (eq? (car (cdr b)) 'ellipsis)) (list t) '())))
            ((pair? t)
             (%union-syms (%ellipsis-vars (car t) env)
                          (%ellipsis-vars (cdr t) env)))
            ((vector? t)
             (let loop ((xs (vector->list t)) (acc '()))
               (if (null? xs) acc
                   (loop (cdr xs)
                         (%union-syms acc
                                      (%ellipsis-vars (car xs) env))))))
            (else '())))
    (define (%union-syms a b)
      (cond ((null? a) b)
            ((memq (car a) b) (%union-syms (cdr a) b))
            (else (cons (car a) (%union-syms (cdr a) b)))))
    ;; substitute template datum with ENV, yielding DATUM (identifiers
    ;; from input are unwrapped to datum; use site context applies).
    (define (%subst t env)
      (cond ((symbol? t)
             (let ((b (%env-lookup env t)))
               (if b
                   (if (eq? (car (cdr b)) 'scalar)
                       (syntax->datum (cdr (cdr b)))
                       (%subst-error "ellipsis var without ..." t))
                   t)))
            ((pair? t)
             (if (and (pair? (cdr t)) (%ellipsis? (car (cdr t))))
                 (%subst-repeat (car t) (cdr (cdr t)) env)
                 (cons (%subst (car t) env)
                       (%subst (cdr t) env))))
            ((vector? t)
             (list->vector
              (map (lambda (y) (%subst y env))
                   (vector->list t))))
            (else t)))
    (define (%subst-error msg . args)
      (error (string-append "srfi-148: " msg)
             (if (pair? args) (car args) "?")))
    ;; (rep ... . rest): replicate rep over ellipsis bindings
    (define (%subst-repeat rep rest env)
      (let ((vs (%ellipsis-vars rep env)))
        (if (null? vs)
            ;; no ellipsis vars: single copy (lenient)
            (cons (%subst rep env) (%subst rest env))
            (let ((n (%binding-length env (car vs))))
              (let loop ((i 0) (acc '()))
                (if (= i n)
                    (append (reverse acc) (%subst rest env))
                    (loop (+ i 1)
                          (cons (%subst rep (%env-index env i))
                                acc))))))))
    (define (%binding-length env sym)
      (let ((b (%env-lookup env sym)))
        (if (and b (eq? (car (cdr b)) 'ellipsis))
            (length (cdr (cdr b)))
            1)))
    ;; env with each ellipsis binding replaced by its I-th element;
    ;; a list element stays an ellipsis binding (nesting)
    (define (%env-index env i)
      (map (lambda (e)
             (if (eq? (car (cdr e)) 'ellipsis)
                 (let ((xs (cdr (cdr e))))
                   (if (< i (length xs))
                       (let ((v (list-ref xs i)))
                         (if (list? v)
                             (cons (car e) (cons 'ellipsis v))
                             (cons (car e) (cons 'scalar v))))
                       e))
                 e))
           env))
    ;; ---------- rule application ----------
    ;; RULE: (pattern specs template) all datum; IN: arg syntax list.
    ;; returns output syntax or #f.
    (define (%apply-rule rule in lits ctx)
      (let ((env (if (list? (car rule))
                     (%match-list (car rule) in lits #f)
                     #f)))
        (if (not env)
            #f
            (let loop ((specs (car (cdr rule))) (e env))
              (if (null? specs)
                  (datum->syntax ctx (%subst (car (cdr (cdr rule))) e))
                  (let ((t (car (car specs))) (p (cdr (car specs))))
                    (let ((computed
                           (datum->syntax ctx (%subst t e))))
                      (let ((ne (%match p computed lits #f)))
                        (if (not ne)
                            #f
                            (let ((m (%env-merge e ne)))
                              (if (not m) #f (loop (cdr specs) m))))))))))))
    ;; ---------- transformer maker ----------
    ;; RULES: list of (pattern specs template), all datum.
    ;; LITS: literal identifier syntax list.
    (define (em-transformer-maker rules lits)
      (lambda (use)
        (let ((forms (%syntax-list use)))
          (if (or (null? forms) (not (identifier? (car forms))))
              (syntax-violation 'em-syntax-rules "bad use" use)
              (let ((args (cdr forms)))
                (let loop ((rs rules))
                  (if (null? rs)
                      (syntax-violation 'em-syntax-rules "no match" use)
                      (let ((out (%apply-rule (car rs) args lits use)))
                        (if out out (loop (cdr rs)))))))))))
    (define-syntax em-syntax-rules
      (lambda (stx)
        (syntax-case stx ()
          ((_ . rest)
           (%em-build-rest #'rest)))))
    ;; REST-SYN: ((lit ...) rule ...) or (ell (lit ...) rule ...)
    (define (%em-build-rest rest-syn)
      (let ((items (%syntax-list rest-syn)))
        (if (null? items)
            (syntax-violation 'em-syntax-rules "bad form" rest-syn)
            (let ((first (car items)))
              (if (identifier? first)
                  (if (or (null? (cdr items)) (null? (cdr (cdr items))))
                      (syntax-violation 'em-syntax-rules "bad form"
                                        rest-syn)
                      (%em-build (cdr (cdr items)) first
                                 (car (cdr items)) rest-syn))
                  (if (null? (cdr items))
                      (syntax-violation 'em-syntax-rules "no rules"
                                        rest-syn)
                      (%em-build (cdr items) #f first rest-syn)))))))
    ;; build the transformer expression; RULES-SYN is a syntax list,
    ;; LITS-SYN one syntax object, CTX anchors new identifiers.
    ;; literals travel as a quoted name list (matched by name).
    (define (%em-build rules-syn custom-ell lits-syn ctx)
      (let ((rules-datum
             (%parse-rules (map syntax->datum rules-syn)
                           (if custom-ell
                               (syntax->datum custom-ell)
                               #f)))
            (lit-names (%lit-names (syntax->datum lits-syn))))
        (with-syntax ((rules-d (datum->syntax ctx rules-datum))
                      (lits-d (datum->syntax ctx lit-names)))
          (syntax (em-transformer-maker 'rules-d 'lits-d)))))
    (define (%lit-names dat)
      (if (not (list? dat))
          (%subst-error "bad literals" dat)
          (map (lambda (x)
                 (if (symbol? x) x
                     (%subst-error "bad literal" x)))
               dat)))
    (define (%parse-rules rules custom)
      (map (lambda (r) (%parse-rule r custom)) rules))
    ;; rule datum: ((k . pats) spec ... tmpl); spec = (t => p).
    ;; stored pattern drops the keyword; eager quotes stripped in
    ;; patterns only (templates keep theirs).
    (define (%parse-rule r custom)
      (let ((norm (if custom (%norm-ellipsis r custom) r)))
        (if (not (pair? (car norm)))
            (%subst-error "bad rule pattern" r)
            (let ((pat (%strip-eager (cdr (car norm))))
                  (rest (cdr norm)))
              (let loop ((xs rest) (specs '()))
                (cond ((null? xs)
                       (%subst-error "rule without template" r))
                      ((null? (cdr xs))
                       (if (and (pair? (car xs)) (list? (car xs))
                                (= (length (car xs)) 3)
                                (eq? (car (cdr (car xs))) '=>))
                           (%subst-error "rule without template" r)
                           (list pat (reverse specs) (car xs))))
                      ((and (pair? (car xs)) (list? (car xs))
                            (= (length (car xs)) 3)
                            (eq? (car (cdr (car xs))) '=>))
                       (loop (cdr xs)
                             (cons (cons (car (car xs))
                                         (%strip-eager
                                          (car (cdr (cdr (car xs))))))
                                   specs)))
                      (else
                       (%subst-error "bad rule shape" r)))))))))
