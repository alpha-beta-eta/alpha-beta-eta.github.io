#lang racket
(provide (rename-out [rule-set-rule* rule-set-list]) define-rules use-rules! find-rule rule rule? rule-name rule-param* rule-label rule-concl rule-prem* rule-instance
         Pf norm same? context-variable? stack side-by-side)
(require (except-in SMathML match S) "sublog_term.rkt")
;===== rules =====
;a rule is a function from the values of its parameters to an instance: label, conclusion, premises
;(define-rules linear
;  ((⊗R Δ_1 Δ_2 A B) (⊢ (Δ_1 Δ_2) (⊗ A B)) (⊢ (Δ_1) A) (⊢ (Δ_2) B))
;  ((cut_A Δ Δ^ A C) #:label (_ cut A) (⊢ (Δ Δ^) C) (⊢ (Δ) A) (⊢ (Δ^ A) C)))
;first the conclusion, then the premises; the label is the name of the rule unless given.
;Parameters are metavariables, possibly decorated ones like (^ Δ -). Those named Γ Δ Ω Σ .. stand for
;sequences of antecedents: the argument is a list, which is spliced in, or one symbol
(struct rule (name param* label concl prem*) #:transparent)
(struct rule-set (name rule*))
(define-syntax define-rules
  (syntax-rules ()
    ((_ id (head . body) ...)
     (define id (rule-set 'id (list (make-rule 'head 'body) ...))))))
(define (make-rule head body)
  (match body
    (`(#:label ,l ,concl . ,prem*) (rule (car head) (cdr head) l concl prem*))
    (`(,concl . ,prem*) (rule (car head) (cdr head) (car head) concl prem*))))
;the rule sets in use; every lecture starts with (use-rules! set ...), earlier sets have precedence,
;a rule hidden by an earlier one is still available as set.name
(define current-sets (make-parameter '()))
(define (use-rules! . set*) (current-sets set*))
(define (find-rule name)
  (define (in-set s) (findf (lambda (r) (eq? (rule-name r) name)) (rule-set-rule* s)))
  (or (ormap in-set (current-sets))
      (match (regexp-match #px"^([a-z-]+)\\.(.+)$" (symbol->string name))
        (`(,_ ,s ,n)
         (define set (findf (lambda (x) (eq? (rule-set-name x) (string->symbol s))) (current-sets)))
         (and set (findf (lambda (r) (eq? (rule-name r) (string->symbol n))) (rule-set-rule* set))))
        (_ #f))))
(define (context-variable? x)
  (match x
    ((? symbol?) (and (memv (string-ref (symbol->string x) 0) '(#\Γ #\Δ #\Ω #\Σ #\Ψ)) #t))
    (`(,(or '^ '_ '_^) ,y . ,_) (context-variable? y))
    (_ #f)))
(define (rule-instance r arg*)
  (unless (= (length arg*) (length (rule-param* r)))
    (error 'rule-instance "~a expects the arguments ~s, given ~s" (rule-name r) (rule-param* r) arg*))
  (define env
    (map (lambda (p a) (cons p (if (and (context-variable? p) (symbol? a)) (list a) a))) (rule-param* r) arg*))
  (define (lookup t) (assoc t env))
  (define (sub t)
    (cond ((lookup t)
           => (lambda (e)
                (cond ((not (context-variable? t)) (cdr e))
                      ((= (length (cdr e)) 1) (cadr e))
                      (else `(cm . ,(cdr e))))))
          ((pair? t)
           (define h (car t))
           (cond ((turnstile? h)
                  `(,h ,@(map (lambda (c) (if (list? c) (sub* c) (sub c))) (drop-right (cdr t) 1)) ,(sub (last t))))
                 ((eq? h 'paren) (cons h (sub* (cdr t))))
                 (else (map sub t))))
          (else t)))
  (define (sub* c)
    (append-map (lambda (t) (if (and (context-variable? t) (lookup t)) (cdr (lookup t)) (list (sub t)))) c))
  (values (sub (rule-label r)) (sub (rule-concl r)) (map sub (rule-prem* r))))
;===== equality of judgements: up to parentheses, colours and the order of antecedents separated by commas =====
(define (norm t)
  (match t
    (`(,(or 'paren 'blue 'red) ,x) (norm x))
    (`(ord) '())
    ;A ⊗ B ⊗ C associates to the right
    (`(,(and h (or '⊗ '⊕ '& '• '∧ '∨)) ,x ,y ,z . ,r) (norm `(,h ,x (,h ,y ,z . ,r))))
    (`(ord ,x) (list (norm x)))
    ((? symbol?)
     (match (regexp-match #px"^(id|cut|Id|Cut|multicut)_(.+)$" (symbol->string t))
       (`(,_ ,a ,b) `(_ ,(string->symbol a) ,(string->symbol b)))
       (_ t)))
    ((? list?)
     (if (and (pair? t) (turnstile? (car t)))
         `(,(car t) ,@(map (lambda (c) (norm-context c)) (drop-right (cdr t) 1)) ,(norm (last t)))
         (map norm t)))
    (_ t)))
(define (norm-context c)
  (match c
    (`(ord ,_ ,_ . ,_) (map norm c))
    ((? list?) (sort (append-map (lambda (x) (match (norm x) (`(cm . ,y) y) (y (list y)))) (if (and (pair? c) (eq? (car c) 'ord)) (cdr c) c))
                     string<? #:key (lambda (x) (format "~s" x))))
    (_ (norm c))))
(define (same? a b) (equal? (norm a) (norm b)))
;===== derivations =====
;<deriv> ::= <term>                          a judgement
;         |  <mathml>
;         |  _                              the premise required by the rule below
;         |  <instance>                     (⊗R Δ Δ^ A B): an instance of a rule with its premises
;         |  (<== <instance> <deriv>*)      an instance with derivations of its premises
;         |  (<-- <instance> <deriv>*)      the same with a dotted line: the rule is admissible
;         |  (as <term> <deriv>)            the conclusion written differently, e.g. in another order
;         |  (infer <label> <term> <deriv>*)  a rule written out: its statement in the text, or a wrong step
;         |  (infer-- <label> <term> <deriv>*)  the same with a dotted line, label: <term> or #f
;         |  (over <term> <deriv>)          the name of a derivation above its conclusion
;         |  (dots <deriv>)  |  (dots <deriv> <deriv>)   vertical dots above (below the second one)
;         |  (many <term> <deriv>)          several steps at once: a double line
;         |  (note <deriv> <term>)          a remark to the right of the conclusion
;in <== and <-- the conclusions of the derivations are compared with the premises of the instance
;(Pf '(<== (⊗R (A) (B) A B) (id A) _))
;premises on one line are set in a row, others are aligned at the bottom
(define (flat? x)
  (or (not (pair? x))
      (and (not (memq (car x) '(mfrac mtable mpadded))) (andmap flat? (cddr x)))))
(define (stack align . x*)
  `(mtable ((columnalign ,align) (rowspacing "0") (displaystyle "true"))
           . ,(map (lambda (x) `(mtr () (mtd ((style "padding: 0")) ,x))) x*)))
(define (side-by-side x* sep)
  (keyword-apply
   Mtable '(#:attr*)
   `(((displaystyle "true") (rowalign "bottom") (columnspacing ,sep) (rowspacing "0")))
   (list `(mtr ((rowalign "bottom"))
               . ,(for/list ((x x*) (i (in-naturals)))
                    `(mtd ((style ,(if (= i 0) "padding: 0" (format "padding: 0 0 0 ~a" sep)))) ,x))))))
(define (line-frac border top bottom)
  (Mpadded #:attr* '((voffset "0.25em"))
           `(mtable ((displaystyle "true") (align "bottom 1") (rowspacing "0"))
                    (mtr () (mtd ((style ,(format "padding: 0 0 0.15em 0; border-bottom: ~a" border))) ,top))
                    (mtr () (mtd ((style "padding: 0.15em 0 0 0")) ,bottom)))))
(define (draw dotted? label concl prem*)
  (define top
    (cond ((null? prem*) (Mspace #:attr* '((width "2em") (height "0.2em"))))
          ((andmap flat? prem*) (apply (&split 4) prem*))
          ((null? (cdr prem*)) (car prem*))
          (else (side-by-side prem* "1.2em"))))
  (define body
    (if dotted?
        (line-frac "1.5px dotted" top concl)
        (~ #:attr* '((displaystyle "true")) top concl)))
  (if label
      (: body (Mspace #:attr* `((width ,(if dotted? "0.8em" "0.3em"))))
         (Mstyle #:attr* '((displaystyle "false") (mathsize "90%")) (S label)))
      body))
(define (instance-of x)
  (define r (and (pair? x) (symbol? (car x)) (find-rule (car x))))
  (or r (error 'Pf "unknown rule ~s" x)))
;(interp d goal) returns the picture and the conclusion of d; goal is the premise it has to prove or #f,
;as? overrides the way the conclusion is written; the conclusion of a mathml derivation is not checked
(define (interp d goal (as #f))
  (define (check concl)
    (when (and goal concl (not (same? concl goal)))
      (error 'Pf "invalid composition: the premise is ~s, the derivation proves ~s" goal concl)))
  (define (leaf t) (check t) (values (S (or as t)) t))
  (define (inference dotted? label concl goal* d*)
    (check concl)
    (when (and as (not (same? as concl)))
      (error 'Pf "~s is not another way to write ~s" as concl))
    (unless (= (length goal*) (length d*))
      (error 'Pf "~s has ~a premises, given ~s" label (length goal*) d*))
    (values (draw dotted? label (S (or as concl))
                  (map (lambda (d g) (let-values (((p _) (interp d g))) p)) d* goal*))
            concl))
  (define (instance dotted? i d*)
    (define-values (label concl prem*) (rule-instance (instance-of i) (cdr i)))
    (inference dotted? label concl prem* (if (null? d*) (map (lambda (_) '_) prem*) d*)))
  (match d
    ('_ (leaf (or goal (error 'Pf "_ outside of a rule"))))
    (`(<== ,i . ,d*) (instance #f i d*))
    (`(<-- ,i . ,d*) (instance #t i d*))
    (`(infer ,l ,c . ,d*) (inference #f l c (map (lambda (_) #f) d*) d*))
    (`(infer-- ,l ,c . ,d*) (inference #t l c (map (lambda (_) #f) d*) d*))
    (`(as ,t ,d) (interp d goal t))
    (`(over ,t ,d) (let-values (((p c) (interp d goal))) (values (stack "center" (S t) p) c)))
    (`(dots ,d) (let-values (((p c) (interp d goal))) (values (stack "center" (Mo "&vellip;") p) c)))
    (`(dots ,d ,t) (let-values (((p c) (interp d goal)) ((q _) (interp t #f)))
                     (values (stack "center" q (Mo "&vellip;") p) c)))
    (`(many ,t ,d)
     (check t)
     (define-values (p _) (interp d #f))
     (values (: (line-frac "3px double" p (S t)) (Mspace #:attr* '((width "0.5em"))) (S '...)) t))
    (`(note ,d ,t) (let-values (((p c) (interp d goal)))
                     (values (: p (Mspace #:attr* '((width "1em"))) (S t)) c)))
    ((? mathml?) (values d #f))
    (`(,(? symbol? h) . ,_) #:when (find-rule h) (instance #f d '()))
    (_ (leaf d))))
(define (Pf d) (let-values (((p _) (interp d #f))) p))
