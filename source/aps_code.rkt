#lang racket
(provide C CB Prog Aligned TypeDef code* item prog-lines aligned typedef keyword-mi)
(require (except-in SMathML match))
;S-expression notation for SPARC code and for mathematics
;(C x ...) quasiquotes its arguments and gives one inline formula, (Prog (indent x ...) ...) a listing
;<item> ::= <number>
;        |  <string>                 upright text
;        |  <symbol>                 keyword, operator, constant or variable, see the tables below
;        |  <mathml>                 inserted with unquote
;        |  (<item>*)                group without parentheses
;        |  (@ f <item>*)            f(x, y), each argument is one item; use groups: (@ f (i - 1) x)
;        |  (@par <item>*)           parenthesised juxtaposition
;        |  (@tup <item>*)           (x, y)
;        |  (@seq <item>*)           angle brackets with commas
;        |  (@ang <item>*)           angle brackets, juxtaposed: (@ang x ^2 : x in a \| x > 0)
;        |  (@set <item>*) (@cur <item>*)     braces with commas / juxtaposed
;        |  (@lis <item>*) (@bra <item>*)     brackets with commas / juxtaposed
;        |  (@ix a <item>*)          a[i]
;        |  (@abs <item>*) (@floor <item>*) (@ceil <item>*) (@sqrt <item>*)
;        |  (@frac a b) (@sb x i) (@sp x k) (@sbp x i k)
;        |  (@sum lo hi) (@prod lo hi) (@max lo) (@min lo)  big operators, hi may be #f; the body follows
;        |  (@E <item>*) (@P <item>*) (@Var <item>*)        E[...] P[...] with bold letters
;        |  (@tt "s") (@rm "s") (@it "s") (@bf "s") (@scr "s")  letters in a given font
;variables: x_1 is x with subscript 1, x^ is x prime, several letters make one italic name
(define keywords
  '(let in end if then else case of lambda type val return fun true false not and or
        while do for to foreach parfor print raise mod begin repeat until struct sig datatype structure))
(define romans
  (hash 'lg "lg" 'log "log" 'ln "ln" 'max "max" 'min "min" 'argmax "argmax" 'argmin "argmin"
        'exp "exp" 'lim "lim" 'mod% "mod" 'Pr "Pr"))
(define greeks
  (hash 'alpha "&alpha;" 'beta "&beta;" 'gamma "&gamma;" 'delta "&delta;" 'epsilon "&epsilon;"
        'tau "&tau;" 'sigma "&sigma;" 'pi "&pi;" 'phi "&phi;" 'mu "&mu;" 'theta "&theta;"
        'lambda% "&lambda;" 'rho "&rho;" 'omega "&omega;" 'eta "&eta;" 'ell "&ell;" 'inf "&infin;"))
(define uprights
  (hash 'Sigma "&Sigma;" 'Delta "&Delta;" 'Theta "&Theta;" 'Omega "&Omega;" 'Gamma "&Gamma;"
        'Phi "&Phi;" 'empty "&empty;" 'bot "&perp;" '_ "_"))
;double letters are blackboard bold
(define blackboard
  (hash 'NN "&Nopf;" 'ZZ "&Zopf;" 'BB "&Bopf;" 'TT "&Topf;" 'KK "&Kopf;" 'RR "&Ropf;" 'SS "&Sopf;"
        'VV "&Vopf;" 'UU "&Uopf;" 'QQ "&Qopf;" 'EE "&Eopf;" 'PP "&Popf;" 'GG "&Gopf;" 'FF "&Fopf;"))
(define operators
  (hash '+ "+" '- "&minus;" '* "&lowast;" '/ "/" '= "=" '< "&lt;" '> "&gt;" '<= "&le;" '>= "&ge;" '!= "&ne;"
        ':= ":=" '-> "&rarr;" '<- "&larr;" '=> "&rArr;" '<=> "&hArr;" '\|-> "&mapsto;"
        'elem "&isin;" 'notin "&notin;" 'union "&cup;" 'cap "&cap;" 'subset "&sub;" 'subseteq "&sube;"
        'setminus "&setminus;" '\\ "&setminus;" '~ "&sim;" 'approx "&asymp;" 'equiv "&equiv;"
        '// "&Verbar;" '\| "|" ': ":" 'cm "," 'semi ";" 'dot "." '... "&hellip;" '..h "&ctdot;" '..v "&vellip;"
        'cdot "&middot;" 'times "&times;" 'i* "&it;" 'compose "&compfn;" 'oplus "&oplus;" 'otimes "&otimes;"
        'forall "&forall;" 'exists "&exist;" '++ "++" '! "!" '? "?" '^^ "&and;" 'vv "&or;" '<< "&#8810;" '>> "&#8811;"
        'lp% "(" 'rp% ")" 'la% "&lang;" 'ra% "&rang;" 'lb% "[" 'rb% "]" 'lc% "{" 'rc% "}" '|#| "#" 'per "%" 'neg "&not;"
        'preceq "&preceq;" 'at "@"))
(define tag-names
  '(mi mo mn mtext mrow msub msup msubsup munder mover munderover mfrac msqrt mroot mtable mspace menclose mstyle mpadded))
(define (element? x)
  (and (pair? x) (memq (car x) tag-names) (pair? (cdr x)) (list? (cadr x)) #t))
(define (font s v) (Mi s #:attr* `((mathvariant ,v))))
(define (keyword-mi s) (font s "monospace"))
(define fences '(lp% rp% la% ra% lb% rb% lc% rc% \| //))
;an item that carries its own spacing
(define (op-item? x)
  (or (and (symbol? x) (hash-has-key? operators x) (not (memq x '(empty bot))))
      (and (pair? x) (memq (car x) '(@sum @prod @max @min)) #t)
      (and (element? x) (memq (car x) '(mo mspace)) #t)))
(define (name->math str)
  (cond ((string->number str) (Mn str))
        ((= (string-length str) 1) (Mi str))
        (else (font str "italic"))))
(define (one x)
  (cond ((hash-ref greeks x #f) => Mi)
        ((hash-ref uprights x #f) => (lambda (s) (font s "normal")))
        ((hash-ref blackboard x #f) => Mi)
        (else (name->math (symbol->string x)))))
(define (symbol->math x)
  (define str (symbol->string x))
  (cond ((memq x keywords) (keyword-mi str))
        ((hash-ref romans x #f) => (lambda (s) (font s "normal")))
        ((hash-ref operators x #f)
         => (lambda (s)
              (cond ((memq x fences) (Mo s #:attr* '((stretchy "false"))))
                    ((memq x '(oplus otimes)) (Mo s #:attr* '((largeop "false"))))
                    ((eq? x '/) (Mo s #:attr* '((lspace "0") (rspace "0"))))
                    (else (Mo s)))))
        ((regexp-match #px"^([^_^]+)(\\^*)(?:_([^_^]+))?(\\^*)$" str)
         => (lambda (m)
              (define base (one (string->symbol (cadr m))))
              (define sub (and (cadddr m) (one (string->symbol (cadddr m)))))
              (define n (+ (string-length (caddr m)) (string-length (list-ref m 4))))
              (define pr (case n ((0) #f) ((1) $prime) (else (Mo "&Prime;"))))
              (cond ((and sub pr) (Msubsup base sub pr))
                    (sub (Msub base sub))
                    (pr (Msup base pr))
                    (else base))))
        (else (one x))))
(define thin (Mspace #:attr* '((width "0.28em"))))
(define (join x*)
  (let iter ((x* x*) (prev #f) (acc '()))
    (cond ((null? x*) (reverse acc))
          ((or (not prev) (op-item? prev) (op-item? (car x*)))
           (iter (cdr x*) (car x*) (cons (item (car x*)) acc)))
          (else (iter (cdr x*) (car x*) (list* (item (car x*)) thin acc))))))
(define (group x*)
  (define y* (join x*))
  (if (and (pair? y*) (null? (cdr y*))) (car y*) (apply Mrow y*)))
(define (commas x*)
  (if (null? x*) (Mrow) (apply &cm (map item x*))))
;fences grow only around tall content
(define (tall? x)
  (and (pair? x)
       (or (and (memq (car x) '(@frac @sum @prod @max @min mfrac mtable munderover munder)) #t)
           (ormap tall? (if (element? x) (cddr x) x)))))
(define (fence l r x* body)
  (define a* (if (tall? x*) '() '((stretchy "false"))))
  (Mrow (Mo l #:attr* `((form "prefix") . ,a*)) body (Mo r #:attr* `((form "postfix") . ,a*))))
(define (big op)
  (lambda (lo [hi #f])
    (if hi (Munderover op (item lo) (item hi)) (Munder op (item lo)))))
(define (item x)
  (match x
    ((? number?) (if (and (real? x) (negative? x)) (Mrow (Mo "&minus;") (Mn (~a (- x)))) (Mn (~a x))))
    ((? string?) (Mtext (regexp-replace* #rx"^ | $" x "\\&nbsp;")))
    ((? symbol?) (symbol->math x))
    ((? element?) x)
    ((cons '@ (cons f x*)) (Mrow (item f) $af (fence "(" ")" x* (commas x*))))
    ((cons '@par x*) (fence "(" ")" x* (group x*)))
    ((cons '@tup x*) (fence "(" ")" x* (commas x*)))
    ((cons '@seq x*) (fence "&lang;" "&rang;" x* (commas x*)))
    ((cons '@ang x*) (fence "&lang;" "&rang;" x* (group x*)))
    ((cons '@set x*) (fence "{" "}" x* (commas x*)))
    ((cons '@cur x*) (fence "{" "}" x* (group x*)))
    ((cons '@lis x*) (fence "[" "]" x* (commas x*)))
    ((cons '@bra x*) (fence "[" "]" x* (group x*)))
    ((cons '@ix (cons a x*)) (Mrow (item a) (fence "[" "]" x* (group x*))))
    ((cons '@abs x*) (fence "|" "|" x* (group x*)))
    ((cons '@floor x*) (fence "&lfloor;" "&rfloor;" x* (group x*)))
    ((cons '@ceil x*) (fence "&lceil;" "&rceil;" x* (group x*)))
    ((cons '@sqrt x*) (Msqrt (group x*)))
    ((list '@frac a b) (Mfrac (item a) (item b)))
    ((list '@sb a b) (Msub (item a) (item b)))
    ((list '@sp a b) (Msup (item a) (item b)))
    ((list '@sbp a b c) (Msubsup (item a) (item b) (item c)))
    ((cons '@sum x*) (apply (big (Mo "&sum;")) x*))
    ((cons '@prod x*) (apply (big (Mo "&prod;")) x*))
    ((cons '@max x*) (apply (big (Mo "max" #:attr* '((movablelimits "true") (rspace "0.17em")))) x*))
    ((cons '@min x*) (apply (big (Mo "min" #:attr* '((movablelimits "true") (rspace "0.17em")))) x*))
    ((cons '@E x*) (Mrow (font "E" "bold") $af (fence "[" "]" x* (group x*))))
    ((cons '@P x*) (Mrow (font "P" "bold") $af (fence "[" "]" x* (group x*))))
    ((cons '@Var x*) (Mrow (font "Var" "bold") $af (fence "[" "]" x* (group x*))))
    ((list '@tt s) (font s "monospace"))
    ((list '@rm s) (font s "normal"))
    ((list '@it s) (font s "italic"))
    ((list '@bf s) (font s "bold"))
    ((list '@scr s) (font s "script"))
    ((? list?)
     (when (and (pair? x) (symbol? (car x)) (regexp-match? #rx"^@" (symbol->string (car x))))
       (error 'item "bad form ~s" x))
     (group x))
    (_ (error 'item "bad item ~s" x))))
(define (code* x*) (group x*))
;inline formula, also usable inside MB and other MathML constructors
(define-syntax-rule (C x ...) (code* `(x ...)))
;listing: every line is (indent item ...), an empty line is (); one unit of indentation is 1em
;#:n #t numbers the lines (blank lines are not counted), #:n k starts at k
(define (prog-lines line* n)
  (define cell-attr '((style "padding-top: 0.08em; padding-bottom: 0.08em")))
  (define start (cond ((not n) #f) ((number? n) n) (else 1)))
  (define row*
    (let iter ((l* line*) (k start) (acc '()))
      (cond ((null? l*) (reverse acc))
            ((null? (car l*))
             (define blank (Mtd (Mspace #:attr* '((height "0.6em") (width "0")))))
             (iter (cdr l*) k (cons (if k (Mtr (Mtd) blank) (Mtr blank)) acc)))
            (else
             (define l (car l*))
             (define body
               (Mtd #:attr* cell-attr
                    (Mspace #:attr* `((width ,(format "~aem" (car l)))))
                    ;a bar at the start of a line is set apart from its pattern
                    (if (and (pair? (cdr l)) (eq? (cadr l) '\|) (pair? (cddr l)))
                        (Mrow (item '\|) thin (code* (cddr l)))
                        (code* (cdr l)))))
             (iter (cdr l*) (and k (add1 k))
                   (cons (if k (Mtr (Mtd #:attr* cell-attr (Mn (~a k))) body) (Mtr body)) acc))))))
  (Div #:attr* '((style "margin: 0.8em 0 0.8em 2em; overflow-x: auto; overflow-y: hidden"))
       (Math (keyword-apply
              Mtable '(#:attr*)
              (list `((columnalign ,(if n "right left" "left")) (columnspacing "1em") (rowspacing "0")))
              row*))))
(define-syntax Prog
  (syntax-rules ()
    ((_ #:n n (x ...) ...) (prog-lines (list `(x ...) ...) n))
    ((_ (x ...) ...) (prog-lines (list `(x ...) ...) #f))))
;aligned rows: (Aligned "right center left" ((x ...) (x ...) ...) ...), every cell is a list of items
(define (aligned align row*)
  (Div #:attr* '((style "margin: 0.8em 0 0.8em 2em; overflow-x: auto; overflow-y: hidden"))
       (Math (keyword-apply
              Mtable '(#:attr*)
              (list `((columnalign ,align) (columnspacing "0.4em") (rowspacing "0.35em") (displaystyle "true")))
              (map (lambda (r) (apply Mtr (map (lambda (c) (Mtd (code* c))) r))) row*)))))
(define-syntax-rule (Aligned align ((x ...) ...) ...)
  (aligned align (list (list `(x ...) ...) ...)))
;(TypeDef (type TT) (Leaf) (Node of ...)) is type T = Leaf | Node of ...
(define (typedef lhs alt*)
  (aligned "left center left"
           (cons (list lhs '(=) (car alt*))
                 (map (lambda (a) (list '() '(\|) a)) (cdr alt*)))))
(define-syntax-rule (TypeDef (l ...) (x ...) ...)
  (typedef `(l ...) (list `(x ...) ...)))
;displayed formula on one line
(define-syntax-rule (CB x ...) (MB (code* `(x ...))))
