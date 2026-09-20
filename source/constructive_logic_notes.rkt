#lang racket
(provide constructive_logic_notes.html)
(require SMathML)
(define Γ^ (&prime Γ))
(define $IH (Mi "IH"))
(define (&IH x) (app $IH x))
(define (&rule:dotted #:space [n 8] . j*)
  (let-values (((j* j1) (split-at-right j* 1)))
    (Mtable #:attr* '((class "admissible") (displaystyle "true"))
            (Mtr (Mtd (apply (&split n) j*)))
            (Mtr (Mtd (car j1))))))
(define (&rull:dotted label . x*)
  (if label
      (: (apply &rule:dotted x*) label)
      (apply &rule:dotted x*)))
(define <<
  (case-lambda
    ((x f) (f x))
    ((x f . g*) (apply << (f x) g*))))
(define (attach x* x)
  (append x* (list x)))
(struct goal (sequent) #:transparent)
(struct step
  (rule conclusion premise*)
  #:transparent)
(struct state
  (table goal* next)
  #:transparent)
(define (initialize sequent)
  (state (hash 0 (goal sequent)) '(0) 1))
(define (sequent-render seq)
  (match-define (sequent ante* succ) seq)
  (Mrow (apply &cm (map reify-type ante*))
        $==> (reify-type succ)))
(define (goal-render goal)
  (define seq (goal-sequent goal))
  (walk $..v (sequent-render seq)))
(define (step-render step0 t)
  (match-define
    (step rule conclusion premise*)
    step0)
  (: (~ #:attr* '((displaystyle "true"))
        (apply split8 (map (table-render t) premise*))
        (sequent-render conclusion))
     rule))
(define (state-render s)
  ((table-render (state-table s)) 0))
(define ((table-render t) n)
  (define node (hash-ref t n))
  (if (goal? node)
      (goal-render node)
      (step-render node t)))
(define (enumerate start i)
  (if (= i 0)
      '()
      (cons start
            (enumerate (+ start 1) (- i 1)))))
(define (split-insert lst i x*)
  (define-values (left right) (split-at lst i))
  (append left x* (cdr right)))
(define (((refine rule rid) gid) s)
  (match-define (state table goal* next) s)
  (define loc (list-ref goal* gid))
  (define goal0 (hash-ref table loc))
  (define seq (goal-sequent goal0))
  (define premise*
    (map goal (rule seq)))
  (define num (length premise*))
  (define id* (enumerate next num))
  (define table0
    (let iter ((t (hash-set table loc
                            (step rid seq id*)))
               (id* id*)
               (premise* premise*))
      (if (null? id*)
          t
          (iter (hash-set t (car id*) (car premise*))
                (cdr id*) (cdr premise*)))))
  (state table0
         (split-insert goal* gid id*)
         (+ next num)))
(struct sequent
  (ante* succ)
  #:transparent)
;command = sequent -> sequent*
;ImplR : command
(define (ImplR conclusion)
  (match-define (sequent ante* succ) conclusion)
  (match succ
    ((-> ,A ,B)
     (list (sequent (attach ante* A) B)))
    (,else
     (error 'ImplR "the succedent ~s is not an implication"
            succ))))
;IdRule : command
(define (IdRule conclusion)
  (match-define (sequent ante* succ) conclusion)
  (if (member succ ante*)
      '()
      (error 'IdRule "invalid application of the identity rule")))
;DisjR1 : command
(define (DisjR1 conclusion)
  (match-define (sequent ante* succ) conclusion)
  (match succ
    ((disj ,A ,B)
     (list (sequent ante* A)))
    (,else
     (error 'DisjR1 "the succedent ~s is not a disjunction"
            succ))))
;DisjR2 : command
(define (DisjR2 conclusion)
  (match-define (sequent ante* succ) conclusion)
  (match succ
    ((disj ,A ,B)
     (list (sequent ante* B)))
    (,else
     (error 'DisjR2 "the succedent ~s is not a disjunction"
            succ))))
;DisjL : int -> command
(define ((DisjL i) conclusion)
  (match-define (sequent ante* succ) conclusion)
  (define prop (list-ref ante* i))
  (match prop
    ((disj ,A ,B)
     (list (sequent (attach ante* A) succ)
           (sequent (attach ante* B) succ)))
    (,else
     (error 'DisjL "the antecedent ~s you choose is not a disjunction"
            prop))))
;DisjL^ : int -> command
(define (removei i lst)
  (if (= i 0)
      (cdr lst)
      (cons (car lst)
            (removei (- i 1) (cdr lst)))))
(define ((DisjL^ i) conclusion)
  (match-define (sequent ante* succ) conclusion)
  (define prop (list-ref ante* i))
  (match prop
    ((disj ,A ,B)
     (define ante*^ (removei i ante*))
     (list (sequent (attach ante*^ A) succ)
           (sequent (attach ante*^ B) succ)))
    (,else
     (error 'DisjL^ "the antecedent ~s you choose is not a disjunction"
            prop))))
;ImplL : int -> command
(define ((ImplL i) conclusion)
  (match-define (sequent ante* succ) conclusion)
  (define prop (list-ref ante* i))
  (match prop
    ((-> ,A ,B)
     (list (sequent ante* A)
           (sequent (attach ante* B) succ)))
    (,else
     (error 'ImplL "the antecedent ~s you choose is not an implication"
            prop))))
;ConjR : command
(define (ConjR conclusion)
  (match-define (sequent ante* succ) conclusion)
  (match succ
    ((conj ,A ,B)
     (list (sequent ante* A)
           (sequent ante* B)))
    (,else
     (error 'ConjR "the succedent ~s is not a conjunction"
            succ))))
;ConjL1 : int -> command
(define ((ConjL1 i) conclusion)
  (match-define (sequent ante* succ) conclusion)
  (define prop (list-ref ante* i))
  (match prop
    ((conj ,A ,B)
     (list (sequent (attach ante* A) succ)))
    (,else
     (error 'ConjL1 "the antecedent ~s you choose is not a conjunction"
            prop))))
;ConjL2 : int -> command
(define ((ConjL2 i) conclusion)
  (match-define (sequent ante* succ) conclusion)
  (define prop (list-ref ante* i))
  (match prop
    ((conj ,A ,B)
     (list (sequent (attach ante* B) succ)))
    (,else
     (error 'ConjL2 "the antecedent ~s you choose is not a conjunction"
            prop))))
;FalsehoodL : int -> command
(define ((FalsehoodL i) conclusion)
  (match-define (sequent ante* succ) conclusion)
  (define prop (list-ref ante* i))
  (if (eq? prop 'bot)
      '()
      (error 'FalsehoodL "the antecedent ~s you choose is not a falsehood"
             prop)))
(define Γ_1 (_ Γ $1))
(define Γ_2 (_ Γ $2))
(define $~> (Mo "&zigrarr;"))
(define $duarr (Mi "&duarr;"))
(define $Hypotheses (% "Hypotheses"))
(define $Eliminations (% "Eliminations"))
(define $Introductions (% "Introductions"))
(define $Identities (% "Identities"))
(define $Left-Rules (% "Left Rules"))
(define $Right-Rules (% "Right Rules"))
(define $Elims (% "Elims"))
(define $Intros (% "Intros"))
(define (&~ x) (par0 (: $~ (&space 0.4) x)))
(define (:FO position #:width [width 240] #:height [height 44] . x*)
  (keyword-apply
   ForeignObject
   '(#:attr*)
   `(((x ,(n2s (pt-x position)))
      (y ,(n2s (pt-y position)))
      (width ,(n2s width))
      (height ,(n2s height))))
   x*))
(define (:FO-right position #:width [width 240] . x*)
  (:FO (pt+ position (vec (- width) 0)) #:width width
       (Div #:attr* '((style "text-align: right;"))
            (apply : x*))))
(define (bar x1 x2 y)
  (:line (pt x1 y) (pt x2 y)))
(define (vert x y1 y2)
  (:arrow (pt x y1) (pt x y2)))
(define sequent-rules.svg
  (Svg
   #:attr* '((width "720")
             (height "260")
             (viewBox "0 0 1080 390")
             (font-size "28")
             (style "display: block; margin: auto;"))
   (Defs arrow-head)
   (parameterize ((stroke-width "1.5"))
     (G #:attr* '((stroke "black"))
        (bar 60 115 40)
        (vert 90 40 208)
        (bar 75 135 212)
        (vert 105 384 216)
        (bar 640 890 212)
        (vert 675 384 216)
        (vert 855 384 216)))
   (:FO (pt 135 18) $Hypotheses)
   (:FO (pt 105 108) $Eliminations)
   (:FO (pt 145 190) $duarr)
   (:FO (pt 120 278) $Introductions)
   (:FO (pt 380 190) $~>)
   (:FO (pt 900 190) $Identities)
   (:FO-right (pt 655 268) $Left-Rules)
   (:FO-right (pt 655 305) (&~ (inv $Elims)))
   (:FO (pt 870 268) $Right-Rules)
   (:FO (pt 870 305) (&~ $Intros))))
(define $unit (tupa0))
(define $? (Mo "?"))
(define $udarr (Mi "&udarr;"))
(define (&? x) (: x $?))
(define $udarr? (&? $udarr))
(define $duarr* (&* $duarr))
(define (Check M A)
  (&lArr M A))
(define (Infer M A)
  (&=> M A))
(define (make-monospace str)
  (Mi str #:attr* '((mathvariant "monospace"))))
(define $?- (make-monospace "?-"))
(define (&?- x) (App $?- x))
(define $p0
  (make-monospace "p0"))
(define $ps
  (make-monospace "ps"))
(define $plus
  (make-monospace "plus"))
(define (&plus x y z)
  (App $plus x y z))
(define (&s x)
  (App $s:monospace x))
(define $cut
  (make-monospace "cut"))
(define $==>^^cut (^^ $==> $cut))
(define $weaken
  (make-monospace "weaken"))
(define $contract
  (make-monospace "contract"))
(define $left
  (make-monospace "left"))
(define $right
  (make-monospace "right"))
(define $id:rule
  (make-monospace "id"))
(define $id:rule* (&* $id:rule))
(define $succ
  (make-monospace "succ"))
(define (&succ A)
  (split2 A $succ))
(define $ante
  (make-monospace "ante"))
(define (&ante A)
  (split2 A $ante))
(define $zero
  (make-monospace "zero"))
(define $one
  (make-monospace "one"))
(define $two
  (make-monospace "two"))
(define $option (make-monospace "option"))
(define (&option τ) (split2 τ $option))
(define $emptyCtx (Mi "&sdot;"))
(define $code (Mi "code"))
(define (&code M) (ap $code M))
(define $cogen (Mi "cogen"))
(define $let (Mi "let"))
(define $in (Mi "in"))
(define (LetCogen u M N)
  (split2 $let (&= (App $cogen u) M) $in N))
(define $nat (Mi "nat"))
(define $vec (Mi "vec"))
(define (type-of var env)
  (cond ((assoc var env) => cdr)
        (else (error 'type-of "unknown variable ~s" var))))
(define (extend-env var type env)
  (cons (cons var type) env))
(define (reify-type t)
  (define (reify t)
    (match t
      ((-> ,t1 ,t2)
       (if (eq? t2 'bot)
           (&neg (@reify t1))
           (&impl (@reify t1) (@reify t2))))
      ((conj ,t1 ,t2) (&conj (@reify t1) (@reify t2)))
      ((disj ,t1 ,t2) (&disj (@reify t1) (@reify t2)))
      (bot $bottom)
      (top $top)
      (,else t)))
  (define (@reify t)
    (match t
      ((-> ,t1 ,t2)
       (if (eq? t2 'bot)
           (&neg (@reify t1))
           (@impl (@reify t1) (@reify t2))))
      ((conj ,t1 ,t2) (@conj (@reify t1) (@reify t2)))
      ((disj ,t1 ,t2) (@disj (@reify t1) (@reify t2)))
      (bot $bottom)
      (top $top)
      (,else t)))
  (reify t))
(define (reify-term t)
  (define (r t)
    (match t
      ((cons ,t1 ,t2) (tupa0 (r t1) (r t2)))
      ((car ,t) (&fst (@r t)))
      ((cdr ,t) (&snd (@r t)))
      ((lam ,x ,body) (Lam x (r body)))
      ((app ,t1 ,t2) (App (@r t1) (@r t2)))
      (,else t)))
  (define (@r t)
    (match t
      ((cons ,t1 ,t2) (tupa0 (r t1) (r t2)))
      ((car ,t) (@fst (r t)))
      ((cdr ,t) (@snd (r t)))
      ((lam ,x ,body) (@Lam x (r body)))
      ((app ,t1 ,t2) (@App (@r t1) (@r t2)))
      (,else t)))
  (r t))
(struct result (t c) #:transparent)
(struct result0
  (term type construction)
  #:transparent)
(define (VAR u)
  (lambda (env)
    (define t (type-of u env))
    (result t (assume u (&true (reify-type t))))))
(define (VAR0 u)
  (lambda (env)
    (define type (type-of u env))
    (result0 u type
             (assume u (&: u (reify-type type))))))
(define (GIVEN l t)
  (lambda (env)
    (result t (label l (&true (reify-type t))))))
(define (HYP l t u t^)
  (lambda (env)
    (result t (walk (assume u (&true (reify-type t^)))
                    (label l (&true (reify-type t)))))))
(define (HYP0 l t l^ u t^)
  (lambda (env)
    (result t (walk (label l^ (assume u (&true (reify-type t^))))
                    (label l (&true (reify-type t)))))))
(define (CONS a b)
  (lambda (env)
    (match-define (result ta ca) (a env))
    (match-define (result tb cb) (b env))
    (define type `(conj ,ta ,tb))
    (result type
            (&rull $conjI ca cb
                   (&true (reify-type type))))))
(define (CONS0 a b)
  (lambda (env)
    (match-define (result0 terma typea ca) (a env))
    (match-define (result0 termb typeb cb) (b env))
    (define term `(cons ,terma ,termb))
    (define type `(conj ,typea ,typeb))
    (result0 term type
             (&rull $conjI ca cb
                    (&: (reify-term term)
                        (reify-type type))))))
(define (CAR a)
  (lambda (env)
    (match-define (result ta ca) (a env))
    (match ta
      ((conj ,t1 ,t2)
       (result t1 (&rull $conjE1 ca
                         (&true (reify-type t1))))))))
(define (CAR0 a)
  (lambda (env)
    (match-define (result0 terma typea ca) (a env))
    (define term `(car ,terma))
    (match typea
      ((conj ,t1 ,t2)
       (result0 term t1
                (&rull $conjE1 ca
                       (&: (reify-term term)
                           (reify-type t1))))))))
(define (CDR a)
  (lambda (env)
    (match-define (result ta ca) (a env))
    (match ta
      ((conj ,t1 ,t2)
       (result t2 (&rull $conjE2 ca
                         (&true (reify-type t2))))))))
(define (CDR0 a)
  (lambda (env)
    (match-define (result0 terma typea ca) (a env))
    (define term `(cdr ,terma))
    (match typea
      ((conj ,t1 ,t2)
       (result0 term t2
                (&rull $conjE2 ca
                       (&: (reify-term term)
                           (reify-type t2))))))))
(define (LAM u t body)
  (lambda (env)
    (match-define (result tbody cbody)
      (body (extend-env u t env)))
    (define type `(-> ,t ,tbody))
    (result type
            (&rull (&implI u) cbody
                   (&true (reify-type type))))))
(define (LAM0 u t body)
  (lambda (env)
    (match-define (result0 termbody typebody cbody)
      (body (extend-env u t env)))
    (define term `(lam ,u ,termbody))
    (define type `(-> ,t ,typebody))
    (result0 term type
             (&rull (&implI u) cbody
                    (&: (reify-term term)
                        (reify-type type))))))
(define (APP a b)
  (lambda (env)
    (match-define (result ta ca) (a env))
    (match-define (result tb cb) (b env))
    (match ta
      ((-> ,t1 ,t2)
       (unless (equal? t1 tb)
         (error 'APP "type mismatch"))
       (result t2 (&rull $implE ca cb
                         (&true (reify-type t2))))))))
(define (APP0 a b)
  (lambda (env)
    (match-define (result0 terma typea ca) (a env))
    (match-define (result0 termb typeb cb) (b env))
    (match typea
      ((-> ,t1 ,t2)
       (unless (equal? t1 typeb)
         (error 'APP "type mismatch"))
       (define term `(app ,terma ,termb))
       (result0 term t2
                (&rull $implE ca cb
                       (&: (reify-term term)
                           (reify-type t2))))))))
(define (INL tb a)
  (lambda (env)
    (match-define (result ta ca) (a env))
    (define type `(disj ,ta ,tb))
    (result type (&rull $disjI1 ca
                        (&true (reify-type type))))))
(define (INR ta b)
  (lambda (env)
    (match-define (result tb cb) (b env))
    (define type `(disj ,ta ,tb))
    (result type (&rull $disjI2 cb
                        (&true (reify-type type))))))
(define (CASE a u1 b1 u2 b2)
  (lambda (env)
    (match-define (result ta ca) (a env))
    (match ta
      ((disj ,t1 ,t2)
       (match-define (result tb1 cb1)
         (b1 (extend-env u1 t1 env)))
       (match-define (result tb2 cb2)
         (b2 (extend-env u2 t2 env)))
       (unless (equal? tb1 tb2)
         (error 'CASE "branch type mismatch"))
       (result tb1 (&rull (&disjE u1 u2) ca cb1 cb2
                          (&true (reify-type tb1))))))))
(define (ND proof)
  (result-c (proof '())))
(define (ND0 proof)
  (result0-construction
   (proof '())))
(define $id (Mi "id"))
(define $D:script^
  (&prime $D:script))
(define $D:script_1 (_ $D:script $1))
(define $D:script_2 (_ $D:script $2))
(define (assume u t)
  (&rull u t))
(define $ver (Mi "&uarr;"))
(define (&ver A) (: A $ver))
(define $use (Mi "&darr;"))
(define (&use A) (: A $use))
(define (!- . x*)
  (let-values (((a* b*) (split-at-right x* 1)))
    (let ((b (car b*)))
      (: (apply &cm a*) $vdash b))))
(define (Sequent . x*)
  (let-values (((a* b*) (split-at-right x* 1)))
    (let ((b (car b*)))
      (: (apply &cm a*) $==> b))))
(define (SequentCut . x*)
  (let-values (((a* b*) (split-at-right x* 1)))
    (let ((b (car b*)))
      (: (apply &cm a*) $==>^^cut b))))
(define (label l d)
  (Mtable (Mtr (Mtd l)) (Mtr (Mtd d))))
(define (walk . x*)
  (&table (map list x*)))
(define (parallel . x*)
  (&table (list x*)))
(define (&rule #:space [n 8] . j*)
  (let-values (((j* j1) (split-at-right j* 1)))
    (~ #:attr* '((displaystyle "true"))
       (apply (&split n) j*) (car j1))))
(define split16 (&split 16))
(define split8 (&split 8))
(define (&rull label . x*)
  (if label
      (: (apply &rule x*) label)
      (apply &rule x*)))
(define $box (Mo "&square;"))
(define (&box x)
  (ap $box x))
(define √2 (Msqrt $2))
(define √2^√2 (^ √2 √2))
(define $neg:id (Mi "&not;"))
(define (&negI u)
  (: $neg:id (^ $I u)))
(define $negE (: $neg:id $E))
(define $falsehood $bottom)
(define $falsehoodI (: $falsehood $I))
(define $falsehoodR (: $falsehood $R))
(define $falsehoodE (: $falsehood $E))
(define $falsehoodL (: $falsehood $L))
(define $truth $top)
(define $truthI (: $truth $I))
(define $truthR (: $truth $R))
(define $truthE (: $truth $E))
(define $truthL (: $truth $L))
(define $disj:id (Mi "&or;"))
(define $conj:id (Mi "&and;"))
(define $impl:id (Mi "&sup;"))
(define $disjI1 (: $disj:id $I_1))
(define $disjR1 (: $disj:id $R_1))
(define $disjI2 (: $disj:id $I_2))
(define $disjR2 (: $disj:id $R_2))
(define $disjE1? (: $disj:id $E_1 $?))
(define $disjL (: $disj:id $L))
(define $conjI (: $conj:id $I))
(define $conjE1 (: $conj:id $E_1))
(define $conjE2 (: $conj:id $E_2))
(define $conjL (: $conj:id $L))
(define $conjL1 (: $conj:id $L_1))
(define $conjL2 (: $conj:id $L_2))
(define $conjR (: $conj:id $R))
(define $conjR^ (: $conj:id $R^))
(define $implI (: $impl:id $I))
(define $implR (: $impl:id $R))
(define (&implI u)
  (: $impl:id (^ $I u)))
(define $implE
  (: $impl:id $E))
(define $implL
  (: $impl:id $L))
(define $implE?
  (: $impl:id $E $?))
(define (&disjE u w)
  (: $disj:id (^ $E (&cm u w))))
(define $disjE?
  (: $disj:id $E $?))
(define (make-sans str)
  (Mi str #:attr* '((mathvariant "sans-serif"))))
(define (make-italic str)
  (Mi str #:attr* '((mathvariant "italic"))))
(define (make-bold str)
  (Mi str #:attr* '((mathvariant "bold"))))
(define $fst (make-bold "fst"))
(define (&fst p)
  (ap $fst p))
(define $snd (make-bold "snd"))
(define (&snd p)
  (ap $snd p))
(define $inl (make-bold "inl"))
(define (&inl M)
  (ap $inl M))
(define $inr (make-bold "inr"))
(define (&inr M)
  (ap $inr M))
(define $case (make-bold "case"))
(define (&case M u N w P)
  (appl $case M (bind u N) (bind w P)))
(define $.:compact
  (Mo "." #:attr* '((lspace "0") (rspace "0"))))
(define $abort (make-bold "abort"))
(define (&abort M)
  (ap $abort M))
(define $Void (make-bold "0"))
(define $Unit (make-bold "1"))
(define $name (make-italic "name"))
(define $true (make-italic "true"))
(define $false (make-italic "false"))
(define split2 (&split 2))
(define App split2)
(define (&true A)
  (split2 A $true))
(define (&false A)
  (split2 A $false))
(define $not_type (make-sans "not_type"))
(define (&not_type e t)
  (appl $not_type e t))
(define $type (make-sans "type"))
(define (&type e t)
  (appl $type e t))
(define $path (make-sans "path"))
(define (&path p u v)
  (appl $path p u v))
(define $lfloor (Mo "&lfloor;"))
(define $rfloor (Mo "&rfloor;"))
(define (&floor x)
  (: $lfloor x $rfloor))
(define $even (make-sans "even"))
(define $odd (make-sans "odd"))
(define (&even x) (app $even x))
(define (&odd x) (app $odd x))
(define $def= (^^ $= $Delta:normal))
(define (subst d x A)
  (ap (bra0 (&/ d x)) A))
(define $impl $sup)
(define $==>R (_ $==> $R))
(define $==>E (_ $==> $E))
(define-infix*
  (bind $.:compact)
  (&==>R $==>R)
  (&==>E $==>E)
  (&def= $def=)
  (&impl $impl)
  (&<-> $<->))
(define (Lam x M)
  (: $lambda x $. M))
(define (∀ x A)
  (: $forall x $. A))
(define (∃ x A)
  (: $exists x $. A))
(define-@lized-op*
  (@s &s)
  (@Check Check)
  (@Infer Infer)
  (@fst &fst)
  (@snd &snd)
  (@App App)
  (@Lam Lam)
  (@impl &impl)
  (@∃ ∃))
(define &impl*
  (case-lambda
    ((x y) (&impl x y))
    ((x y . z*) (&impl x (@ (apply &impl* y z*))))))
(define IMPLR
  (refine ImplR $implR))
(define IDRULE (refine IdRule $id:rule))
(define DISJR1 (refine DisjR1 $disjR1))
(define DISJR2 (refine DisjR2 $disjR2))
(define (DISJL n) (refine (DisjL n) $disjL))
(define (DISJL^ n) (refine (DisjL^ n) $disjL))
(define (IMPLL n) (refine (ImplL n) $implL))
(define CONJR (refine ConjR $conjR))
(define (CONJL1 n) (refine (ConjL1 n) $conjL1))
(define (CONJL2 n) (refine (ConjL2 n) $conjL2))
(define (FALSEHOODL n)
  (refine (FalsehoodL n) $falsehoodL))
(define constructive_logic_notes.html
  (TnTmPrelude
   #:title "构造性逻辑讲义"
   #:css "styles.css"
   (H1. "构造性逻辑讲义")
   (P "这基本上是对于Frank Pfenning的构造性逻辑课程的讲义的翻译.")
   (H2. "何为(构造性)逻辑?")
   (H3. "引论")
   (P "根据维基百科, 逻辑学是研究有效推理和论证的学科. "
      "从这个定义的广度可以立即看出, "
      "逻辑学在哲学和数学领域构成了一个重要的研究方向. "
      "逻辑工具和方法在计算机硬件和软件的设计, "
      "描述和验证中也发挥着至关重要的作用. "
      "本课程将重点关注逻辑学在计算机科学中的这些应用. "
      "为了正确理解逻辑学及其与计算机科学的相关性, "
      "我们需要大量借鉴哲学和数学中更为古老的逻辑学传统. "
      "我们将在这些讲义中讨论逻辑学的一些相关历史, "
      "并提供进一步阅读的指引. "
      "在这次的介绍里, 我们只是给出了一个简要的引论. "
      "至于深入的一般性阅读材料, "
      "我们推荐Troelstra and van Dalen [1988]的引论部分, "
      "以及斯坦福哲学百科全书 (Stanford Encyclopedia of Philosophy) 中的"
      (A "直觉主义逻辑"
         #:attr* '((href "https://plato.stanford.edu/entries/logic-intuitionistic/")))
      "和"
      (A "数学哲学中的直觉主义"
         #:attr* '((href "https://plato.stanford.edu/entries/intuitionism/")))
      "词条.")
   (H3. "Russell悖论")
   (P "在19世纪末期和20世纪初期, "
      "数学处于一种可以称之为基础危机的状态, "
      "这场危机是由日益抽象的数学所引发的. "
      "逻辑悖论的发现加深了这场危机. "
      "Russell悖论 (发现于1901年) 尤其沉重打击了Frege试图"
      "发展一种可以用来进行所有数学推理的通用逻辑的努力 [Frege, 1879]. "
      "以现代语言, Russell悖论或许最容易通过集合来理解. "
      "Russell将" $R "定义为由所有不包含自身的集合构成的集合."
      (MB (&= $R (setI $x (&!in $x $x))))
      "那么, " $R "是" $R "的一个元素吗? "
      "如果是的话, 那么根据" $R "的定义必然有" (&!in $R $R)
      ". 如果不是的话, 那么又一次根据" $R "的定义必然有"
      (&in $R $R) ". 于是, 我们发现"
      (MB (&<-> (&in $R $R) (&!in $R $R)))
      "因而我们有了一个悖论性的命题, "
      "这个命题为真当且仅当其为假. "
      "Russell的解决方案是引入" (Em "类型")
      "以使得集合" $R "因为一个集合不能是其自身的元素"
      "而不能被构造出来. Whitehead和Russell的分歧类型论 "
      "(ramified type theory) Whitehead and Russell [1910–13]"
      ", 之后由Church [1940]演化成为他的" (Em "简单类型论")
      ", 解决了这个特定的问题. "
      "{译注: 从历史上来看, "
      "英年早逝的Frank Ramsey也对于简单类型论有重要的贡献.} "
      "其他的解决方案存在于集合论之中.")
   (H3. "直觉主义")
   (P "除了对于某个特定的系统中的某个问题进行提问, "
      "我们还可以进行更为一般的提问: "
      "当我们做数学的时候, 我们是在做什么呢? "
      "从柏拉图主义的角度来看, "
      "诸如整数, 有理数, 或者实数这样的数学对象具有客观的存在, "
      "而数学家只是试图理解这种真实性 (reality). "
      "Brouwer [1907], 作为直觉主义的创立者, "
      "转而将数学考虑为施行心智中的构造. "
      "由此数学更多与构造和知识有关, "
      "而非(一些难以捉摸的)绝对真性 (truth). "
      "从Brouwer的观念来看, 仅当我们知道"
      $A "为真或者" $B "为真的时候才能断言" (&disj $A $B)
      ". 特别地, 在一般情况下我们不能必然断言"
      (Em "排中律") (&disj $A (&neg $A))
      ", 因为我们可能既不知道" $A "的一个证明, "
      "也不知道" $A "的一个反驳. "
      "一个例子是哥德巴赫猜想 (让我们称其为" $G
      "), 即每个大于二的偶数都是两个素数之和. "
      "既然哥德巴赫猜想已经悬而未决将近三百年了, "
      "我们并不知道其一个证明, 也不知道其一个反例. "
      "因此, 我们无法言称" (&disj $G (&neg $G))
      "为真. 但是, 我们也不能排除之后或许我们就可以知道的可能性. "
      "{译注: 这句话让人想到Kripke语义.}")
   (P "我们将不会纠结于Brouwer关于直觉主义的特定形式的细节, "
      "但是我们可以从中提取出以下直觉主义的真性定义 "
      "(这个定义有些刻意地非形式化) "
      "[Troelstra and van Dalen, 1988]:"
      (Ul (Li "一个对于" (&conj $A $B)
              "的证明是通过呈现一个对于" $A
              "的证明和一个对于" $B
              "的证明而给出的.")
          (Li "一个对于" (&disj $A $B)
              "的证明是通过呈现一个对于" $A
              "的证明或一个对于" $B
              "的证明而给出的.")
          (Li "一个对于" (&impl $A $B)
              "的证明是一个构造, 其允许我们将一个对于"
              $A "的证明转换为一个对于" $B "的证明.")
          (Li "不存在对于" $falsehood
              "的证明. 另外, 一个对于" (&neg $A)
              "的证明是一个构造, 其将一个(假想的)对于"
              $A "的证明转换为一个矛盾.")
          (Li "一个对于" (∃ $x $A)
              "的证明是通过提供一个量化的论域里的见证者 (witness) "
              $d "和一个对于" (subst $d $x $A)
              "的证明给出的.")
          (Li "一个对于" (∀ $x $A)
              "的证明是一个构造, "
              "其取量化的论域里的任意一个元素"
              $d ", 然后给出对于" (subst $d $x $A)
              "的一个证明. {译注: 也就是说, "
              "对于论域的每个元素都需要给出证明. "
              "这其实和对于推出" (&-> $A $B) "的证明有些类似, "
              "在类型论中这将会更加明显.}"))
      "这个定义里提及" (Em "构造")
      "的地方, 我们可以将定义向计算机科学倾斜, 将其想成是"
      (Em "函数") ", 其必须是有效可计算的 "
      "(于是构造可以被实际施行). "
      "在这样一种解释下, 直觉主义证明对应于函数, "
      "而特定的直觉主义推理系统则会导致特定的编程语言.")
   (H3. "第一个例子")
   (P "我们称一个接受排中律的逻辑为" (Em "古典的(classical)")
      ". 作为古典证明和直觉主义证明的区别的例子, "
      "我们考虑下列定理和证明.")
   ((theorem #:n "1")
    "存在两个无理数" $a "和" $b "使得" $a^b "是有理数.")
   ((proof)
    "考虑" √2^√2 ", 存在两种情形." (Br)
    (B "情形: " √2^√2 "是有理数. ")
    "那么, " (&= $a $b √2) "就满足声明." (Br)
    (B "情形: " √2^√2 "是无理数. ")
    "那么, " (&= $a √2^√2) "和" (&= $b √2) "满足声明, 因为"
    (&= $a^b (^ (@ √2^√2) √2) (^ √2 $2) $2) ".")
   (P "在这个点, 古典数学家相当 (profoundly) 高兴, "
      "因为这是对于一个看起来非平凡的定理的"
      "一个极其简短而优雅的证明. "
      "直觉主义者相当不高兴, "
      "因为它并没有实际披露满足" $a^b
      "为有理数的无理数见证者" $a "和" $b
      ". 这样的见证者可能是" (&= $a $b √2)
      ", 也可能是" (&= $a √2^√2) "和" (&= $b √2)
      ". 因此, 直觉主义者拒斥这个证明.")
   (P "这里实际上并不正确的步骤是假定存在两种情形 "
      "(要么" √2^√2 "是有理数, 要么" √2^√2
      "不是有理数) 而不知道哪一种情形成立, "
      "这是(被直觉主义者拒斥的)排中律的一个实例.")
   (P "然而, 并无所失! 作为一个直觉主义者, "
      "我看了看上面的证明, 然后说"
      (Blockquote
       "啊, 我理解了你的证明, 但是它所证明的是另外一个不同的定理! "
       "实际上你证明的是:"
       ((theorem)
        "如果" √2^√2 "是有理数或者不是有理数, "
        "那么存在两个无理数" $a "和" $b
        "使得" $a^b "是有理数."))
      "令人惊讶的是, 只要我们坚持于纯粹逻辑, 或者或许是自然数的理论, "
      "任何古典证明都可以被重新解释为对于某个不同的定理的直觉主义证明! "
      "这暗示了, 一旦我们接受了直觉主义实际上可以被形式化的事实, "
      "那么直觉主义逻辑和古典逻辑就不再冲突了. "
      "转而, 直觉主义逻辑是古典逻辑的一种" (Em "泛化")
      ", 意即直觉主义逻辑拥有一个构造性的存在量化子和一个构造性的析取, "
      "而这在古典逻辑中是缺失的. 与此同时, "
      "所有的古典定理和证明都可以一致地在某种转换下导入直觉主义逻辑. "
      "{译注: 也就是所谓的双重否定转换 (double negation translation).}")
   (H3. "另一个悖论")
   (P "或许超越了直觉主义, 我们称某个逻辑是" (Em "构造性的")
      ", 如果其证明描述了有效的构造. 这里所强调的是" (Em "有效")
      ", 其是在说由证明所传达的构造可以实际被机械化地执行. "
      "换言之, 构造性证明描述了算法. "
      "第一眼看上去似乎所有描述了构造的证明都具有这种形式, "
      "而从历史来说很长一段时间的确如此. "
      "在19世纪的某个时间点似乎我们失去了这种数学和计算的直接联系, "
      "这导致了直觉主义和其他更为严格的数学推理形式的诞生. "
      "尽管如此, 时至今日绝大多数数学家仍然接受排中律, "
      "是计算机科学复兴了人们对于构造性逻辑和数学的兴趣.")
   (P "为了更好地理解这种区分, 我们考虑以下所谓的"
      (Em "Banach-Tarski悖论") ".")
   ((theorem #:n "2")
    "给定三维空间中的一个实心球, "
    "存在一种将球分解为有限数目的不相交子集的方法, "
    "然后其可以重新组装产生两个与原本的球等同的复制. "
    "而且, 重新组装的过程只牵涉移动和旋转碎片, "
    "不需要改变它们的形状. "
    "这种重构仅需要与五块碎片打交道, 但不能更少了.")
   (P "这被认为是悖论性的, 因为显然我们不能施行这种分解. "
      "中间的碎片实际上是不可测的点的无限散落. "
      "这种分解依赖于集合论中的选择公理, "
      "其是高度非构造性的.")
   (H3. "关于证明和程序之间的联系")
   (P "现在我们给出一个关于算术中的直觉主义证明和程序"
      "之间的联系的具体例子. 我们定义"
      (eqn*
       ((&even $x) $def= (∃ $y (&= $x (&i* $2 $y))))
       ((&odd $x)  $def= (∃ $y (&= $x (&+ (&i* $2 $y) $1))))))
   ((theorem #:n "3")
    (∀ $x (&disj (&even $x) (&odd $x))))
   ((proof)
    "根据" $x "上的归纳." (Br)
    (B "情形: " (&= $x $0) ". ")
    "那么" (&even $x) ", 鉴于对于" (&= $y $0)
    "我们有" (&= $x (&i* $2 $y)) "." (Br)
    (B "情形: " (&= $x (&+ $x^ $1)) ". ")
    "那么根据" $x^ "上的归纳假设有"
    (&disj (&even $x^) (&odd $x^))
    ". 我们分情形处理."
    (Ul (Li (B "子情形: " (&even $x^) ". ")
            "那么对于某个" $y^ "有"
            (&= $x^ (&i* $2 $y^)) ". 然后"
            (&= $x (&+ $x^ $1) (&+ (&i* $2 $y^) $1))
            ", 于是" (&odd $x) ".")
        (Li (B "子情形: " (&odd $x^) ". ")
            "那么对于某个" $y^ "有"
            (&= $x^ (&+ (&i* $2 $y^) $1)) ". 然后"
            (&= $x (&+ $x^ $1)
                (&+ (@+ (&i* $2 $y^) $1) $1)
                (&i* $2 (@+ $y^ $1)))
            ", 于是" (&even $x) ".")))
   (P "现在让我们从这个证明中提取出一个函数. "
      "根据真性的直觉主义解释, "
      "这应该是一个从自然数到该数字为奇为偶的指示的函数. "
      "我们可以使用布尔值, 不过为了清晰起见, "
      "我们为此定义了一个特定的类型. "
      "我们在ML中编写我们的函数, "
      "但是当前其可以转写为任意的函数式语言. "
      "鉴于ML内置的只有整数, "
      "让我们像Peano一样由零和后继函数定义自然数 (类型"
      (Code "nat") ")."
      (CodeB "datatype nat = zero | succ of nat
datatype eo = ev | od

(* even_or_odd : nat -> eo *)
fun even_or_odd x = case x of
    zero => ev
  | succ(x') => case even_or_odd x'
                  of ev => od
                   | od => ev")
      "我们看到一个诉诸于归纳假设对应于一个递归调用. "
      "情形区分转换为了" (Code "case") "构造.")
   (P "直觉主义者应该将归纳接纳为有效的推理原则吗? "
      "或者说, 另一个相关的问题是, 直觉主义者应该接纳"
      (Code "even_or_odd")
      "函数为一个有效的构造吗? 答案是肯定的, "
      "因为显然这个函数对于每个自然数都是良定的, 因为 "
      "(a) 其对于" $0 "提供了一个情形, 且 (b) "
      "其在递归调用中将参数从" (&+ $x^ $1)
      "归约为了" $x^ ". 这是自然数上的"
      (Em "原始递归") "的一般模式的一个例子. "
      "我们称一个函数" $f "由原始递归定义, "
      "如果其定义具有形式"
      (eqn*
       ((app $f $0) $= $c)
       ((app $f (&+ $x^ $1))
        $=
        (appl $g $x^ (app $f $x^))))
      "这意味着任何" $f "的递归调用都必然在" $x^
      "上. 一般而言, 由使用归纳的直觉主义证明所提取出来的函数"
      "都会具有原始递归的形式.")
   (P "回看原本的证明, 我们发现我们沿途丢失了一些信息. "
      "如果我们展开" $even "和" $odd
      "的定义, 我们会看到一个存在量化子. "
      "并且, 原本的证明给出了关于存在量化的见证者的信息. 在"
      $x^ "为偶数的情形 (见证者为" $y^
      "), 对于" (&+ $x^ $1) "为奇数这一事实的见证者是相同的"
      $y^ ". 在" $x^ "为奇数的情形 (见证者为" $y^
      "), 对于" (&+ $x^ $1) "为偶数这一事实的见证者是"
      (&+ $y^ $1) ". 为了将这样的信息容纳于函数之中, "
      "我们需要修改" (Code "eo") "数据类型来携带见证者."
      (CodeB "datatype nat = zero | succ of nat
datatype eo = ev of nat | od of nat")
      "然后这个信息可以按照原本证明所描述的方式携带进函数里."
      (CodeB "(* even_or_odd : nat -> eo *)
fun even_or_odd x = case x of
    zero => ev(zero)
  | succ(x') => case even_or_odd x'
                  of ev(y') => od(y')
                   | od(y') => ev(succ(y'))")
      "现在函数不仅实际会计算参数" $x
      "是奇是偶的指示, 还会返回"
      (&= $y (&floor (&/ $x $2))) ".")
   (P "我们想要强调一下, 我们并不是写了一个程序然后证明了其正确性 "
      "(虽然当然我们也可以这么做), 而是提供了一个构造性证明, "
      "然后从中提取出了一个程序. "
      "实际上也可以按照相反方向进行: "
      "给定一个程序, 我们或许可以从中读出其所表示的证明. "
      "这种证明和程序之间的联系还会在本课程的第一阶段"
      "占据相当长的时间.")
   (H3. "隐藏计算性内容")
   (P "通常 (尽管并不绝对必要, 这我们会在之后的作业里进行探索) "
      "我们通过推出和谬 (falsehood) 来定义否定:"
      (MB (&def= (&neg $A) (&impl $A $falsehood)))
      "现在从直觉主义来说, 一个对于" (&impl $A $falsehood)
      "的证明是一个函数, 其接受一个对于" $A
      "的证明, 返回一个对于" $falsehood
      "的证明. 然而, 既然我们有了对于" $A
      "的一个反驳, 并不存在对于" $A
      "的证明, 所以说这样的一个函数永远也不可能应用. "
      "非正式的结论是对于" (&neg $A)
      "的证明没有计算性内容. 这意味着我们可以通过将"
      $A "替换为" (&neg (&neg $A)) "来"
      (Q "隐藏") "计算性内容. 例如, "
      "如果我们并不想要见证者而只是想要知道某个数字"
      $x "是奇是偶, 我们或许可以描述:"
      (MB (∀ $x (&disj (&neg (&neg (&even $x)))
                       (&neg (&neg (&odd $x))))))
      "但是我们不得不非常小心, "
      "因为这可能从根本上改变证明的结构. "
      "特别地, 如果我们试图直接通过归纳来证明这个陈述, "
      "归纳假设立即就会变得弱得多.")
   (P "以下是两个类似的(非正式的)例子, "
      "这个课程之后我们还要回到这些例子上来."
      (MB (∀ (&cm $u $v)
             (&disj
              (@∃ $p (&path $p $u $v))
              (&neg (∃ $p (&path $p $u $v))))))
      "假如量化的论域得当, 并且图中路径" $p
      "连接的" $u "和" $v "时谓词"
      (&path $p $u $v)
      "为真, 那么这个命题可以充当对于图可达性的刻画. "
      "我们的意思是对于这个命题的一个" (Em "构造性证明")
      "必然包含一个算法, 其确定了给定的顶点" $u "和"
      $v "之间是否存在一条路径, "
      "并且若是存在则要返回某条路径. "
      "我们可以使用诸多方式证明这个命题, "
      "这将会导致诸多不同的算法 "
      "(通过路径长度上的归纳, "
      "通过未访问结点集合上的归纳, "
      "通过路径的边集上的归纳, 等等). "
      "如果我们不想要路径本身, "
      "只需要对于路径是否存在的指示, "
      "那么我们可以在第一个存在量化子"
      "之前加上一个双重否定.")
   (P "另一个角度是, " (Em "从古典逻辑来说")
      ", 这是一个全然平凡的陈述, 因为其有着"
      (∀ (&cm $u $v)
         (&disj (appl $A $u $v)
                (&neg (appl $A $u $v))))
      "的形式, 故其是排中律的一个实例.")
   (P "最后, 在编程语言领域我们可以将一个类型检查器描述为"
      (MB (∀ (&cm $e $tau)
             (&disj (&type $e $tau)
                    (&neg (&type $e $tau)))))
      "其中若表达式" $e "具有类型" $tau
      "则谓词" (&type $e $tau)
      "成立. 这个主题的一个变种是" (Em "类型推导") ":"
      (MB (∀ $e
             (&disj (@∃ $tau (&type $e $tau))
                    (&neg (∃ $tau (&type $e $tau))))))
      "从实现的角度来说, 这两个刻画都不那么尽如人意, "
      "因为当程序并非良类型时我们不能获得任何信息. "
      "为了解决这个问题, 我们可以定义另外一个谓词"
      (&not_type $e $tau) "使得其证明携带了所需的信息. "
      "这有点类似于我们的奇数/偶数例子的逆, "
      "因为我们本可以说"
      (∀ $x (&disj (&even $x) (&neg (&even $x))))
      ", 但是我们转而选择了使用" $odd "的一个显式定义.")
   (H3. "一些命题的地位 (status)")
   (P "讲座里有一些关于特定的命题是否拥有直觉主义逻辑中的证明的讨论. "
      "在下次讲座之后, 我们会有些工具来证明其中一些命题, "
      "但是直到数次讲座之后我们才能证明其中一些命题不是直觉主义可证的. "
      "以下是一些我所能回忆起来的命题:")
   (P "我们有" (&impl $A (&neg (&neg $A)))
      ": 如果" $A "为真, 那么" $A "一定不为假. "
      "从另一个方向来说, " (&neg (&neg $A))
      "在一般情况下不能推出" $A ", 因为在" (&neg (&neg $A))
      "的证明中我们或许没有足够的信息. 不过, 我们有"
      (&<-> (&neg $A) (&neg (&neg (&neg $A))))
      ", 对于更深的否定迭代也是类似的. "
      "从直觉上来说, 这是因为对于" (&neg $A)
      "的证明没有计算性内容.")
   (P "正如我们之前所言, 直觉主义者并不接受排中律"
      (&disj $A (&neg $A)) ", 但是我们可以证明其并不为假: "
      (&neg (&neg (@disj $A (&neg $A))))
      "是直觉主义为真的.")
   (P "排中律和非直接证明的规则有些联系, 后者也是直觉主义所拒斥的. "
      "非直接证明允许通过假定" (&neg $A) "然后推导出一个矛盾来证明"
      $A ". 但是, 我们要小心! 通过假定" $A "然后推导出一个矛盾来证明"
      (&neg $A) "本质上是直觉主义的. 从古典逻辑的角度来说, "
      "这两种形式的证明在某种意义上是不可区分的, "
      "但是从直觉主义来说它们是截然不同的 (一个有效, 另一个无效).")
   (P "这是一种常见的现象: 在进行构造性推理时, "
      "我们不得不对于留心于对于定理进行精确的表述, "
      "因为许多古典等价的命题并非直觉主义等价的.")
   (H3 "参考文献")
   
   (H2. "自然演绎")
   (H3. "引论")
   (P "这一章的目的在于建立逻辑学的两种概念, 即" (Em "命题")
      "和" (Em "证明") ". 关于这些概念的正确基础并无统一的意见. "
      "其中一种在计算机科学应用中取得巨大成功的方法, "
      "在于藉由命题的证明来理解命题的意义. "
      "用Martin-Löf [1983, 第27页]的话来说:"
      (Blockquote
       "命题的意义是由[...]什么算作对其的验证而确定的."))
   (P "一个" (Em "验证") "或许可以理解为一种特定的证明, "
      "其只会检视一个命题的组成部分. "
      "这在Dummett [1991]中得到了远为细致的分析, "
      "尽管其和计算机科学的联系更不那么直接了. "
      "这种观念所导致的推理规则系统是" (Em "自然演绎")
      ", 其由Gentzen [1935]提出而由"
      "Prawitz [1965]深入研究.")
   (P "本章我们将会应用Martin-Löf的方法来解释基本的命题联结词, "
      "这种方法遵循着丰富的哲学传统. "
      "之后我们将会看到, 全称和存在量化子与"
      "诸如自然数, 列表, 或者树这样的类型"
      "能够自然地融入相同的框架之中.")
   (P "我们将会藉由规则来定义命题逻辑的通常联结词 (合取, 推出, 析取) 的意义, "
      "这些规则允许我们推理它们何时应该为真, 即所谓的" (Em "引入规则")
      ". 根据这些规则, 我们可以推导出使用这些命题的规则, 即所谓的"
      (Em "消去规则") ". 我们所得到的系统是" (Em "自然演绎")
      ", 其是直觉主义逻辑的基础, 与函数式编程和逻辑编程有着直接的联系.")
   (H3. "判断和命题")
   (P "逻辑的Martin-Löf基础的基石是对于判断和命题的清晰区分. 一个"
      (Em "判断") "是某种我们或许知道的东西, 也就是某种知识对象. "
      "如果我们实际知道某个判断, 那么这个判断是"
      (Em "显然的(evident)") ".")
   (P "我们之所以作出诸如" (Q "天正在下雨")
      "的判断, 是因为我们有其证据. "
      "在日常生活中, 这样的证据往往是直接的: "
      "我们可以向窗外看看, 发现的确正在下雨. "
      "在逻辑学中, 我们关心的是证据间接的情况: "
      "我们根据其他显然的判断通过作出正确推理"
      "来推演出这判断.")
   (P "逻辑学中最重要的判断形式是" (Q $A "为真")
      ", 其中" $A "是一个命题. "
      "当然也有其他许多得到仔细研究的判断形式, 例如"
      (Q $A "为假") ", " (Q $A "于时刻" $t "为真")
      " (来源于时态逻辑), " (Q $A "必然为真")
      " (来源于模态逻辑), " (Q "程序" $M "具有类型" $tau)
      " (来源于编程语言), 等等.")
   (P "回到(前一段的)最后一个判断上来, "
      "让我们试着解释合取的含义. 对于判断"
      (Q $A "为真") " (预设" $A "为一个命题) 我们记"
      (&true $A) ". 对于命题" $A "和" $B
      ", 我们可以构成复合命题" (Q $A "且" $B)
      ", 更形式化地记作" (&conj $A $B)
      ". 但是, 我们尚未刻画合取的" (Em "含义")
      ", 也就是什么算作对于" (&conj $A $B)
      "的一个验证. 这是由以下的推理规则所完成的:"
      (MB (&rull
           $conjI
           (&true $A) (&true $B)
           (&true (&conj $A $B))))
      "这里的名字" $conjI "代表"
      (Q "合取引入 (conjunction introduction)")
      ", 鉴于合取的确在结论里被引入了.")
   (P "这条规则规则允许我们在已经知道" (&true $A)
      "和" (&true $B) "的情况下断言"
      (&true (&conj $A $B))
      ". 在这条推理规则之中, " $A "和" $B
      "是" (Em "模式变量(schematic variable)")
      ", 而" $conjI "是规则的名字.")
   (P "从直觉上来说, " $conjI "规则是说对于"
      (&true (&conj $A $B))
      "的一个证明由对于" (&true $A)
      "的一个证明连带着对于" (&true $B)
      "的一个证明构成. 这恰是我们在将第一次讲座里"
      "所提及的合取的直觉主义意义.")
   (P "推理规则的一般形式为"
      (MB (&rull
           $name
           $J_1 $..h $J_n
           $J))
      "其中判断" (&cm $J_1 $..h $J_n)
      "被称为" (Em "前提(premise)")
      ", 判断" $J "被称为"
      (Em "结论(conclusion)")
      ". 一般而言, 我们将会使用字母" $J
      "代表判断, 而" (&cm $A $B $C)
      "留给命题使用.")
   (P "我们将合取引入视为完整地描述了" (&conj $A $B)
      "的意义. 那么, 如果我们知道" (&conj $A $B)
      "为真, 什么可以推演 (deduce) 呢? "
      "根据以上的规则, 拥有对于" (&conj $A $B)
      "的一个验证意味着拥有对于" $A "和" $B
      "的验证. 因此, 以下两条规则得到了澄清:"
      (MB (split16
           (&rull
            $conjE1
            (&true (&conj $A $B))
            (&true $A))
           (&rull
            $conjE2
            (&true (&conj $A $B))
            (&true $B))))
      "名字" $conjE1 "代表"
      (Q "第一合取消去 (first conjunction elimination)")
      ", 因为前提中的合取在结论中已被消去. "
      "类似地, " $conjE2 "代表" (Q "第二合取消去") ".")
   (P "之后我们将会看到为了保证一个联结词的构成, 引入, 消去"
      "能够正确适配到一起所必要的精确条件. "
      "暂时我们将只能非形式化地论述消去规则的正确性, "
      "如我们刚才对于合取消去规则所做的.")
   (P "作为第二个例子, 我们考虑记作" $truth "的命题"
      (Q "真 (truth)") ". 命题真应该永远为真, "
      "这意味着其引入规则没有前提."
      (MB (&rull
           $truthI
           (&true $truth)))
      "因此, 当我们知道" (&true $truth)
      "时, 我们并不拥有什么信息, "
      "所以这里没有消去规则.")
   (P "两个命题的合取是由带有两个前提的引入规则和"
      "两条相对应的消去规则所刻画的. "
      "我们可以将(命题)真想成是零个命题的合取. "
      "根据类比, 它应该具有一条带有零个前提的引入规则, "
      "以及零条消去规则. 这恰是我们上面所写下的内容.")
   (H3. "假言判断")
   (P "考虑以下演绎, 对于任意的命题" (&cm $A $B $C) ":"
      (MB (&rull
           $conjE1
           (&rull
            $conjE2
            (&true (&conj $A (@conj $B $C)))
            (&true (&conj $B $C)))
           (&true $B)))
      "这里我们实际证明了任何东西吗? "
      "乍看上去似乎不是这么回事: "
      $B "是一个任意的命题; "
      "显然我们不应该能够证明其为真. "
      "再仔细检视一遍我们发现所有的推理都是正确的, "
      "但是第一个判断" (&true (&conj $A (@conj $B $C)))
      "没有得到澄清. 我们可以从这个演绎中提取出如下知识:"
      (Blockquote
       "根据" (&conj $A (@conj $B $C)) "为真的假设, "
       "我们可以推演出" $B "必然为真."))
   (P "这是" (Em "假言判断(hypothetical judgment)")
      "的一个例子, 而以上的图形是一个"
      (Em "假言演绎(hypothetical deduction)")
      ". 一般而言, 我们可以拥有多于一个假设, "
      "所以一个假言演绎具有形式"
      (MB (walk (parallel $J_1 $..c $J_n)
                $..v $J))
      "其中判断" (&cm $J_1 $..h $J_n)
      "是未经证明的判断, 而判断" $J
      "是结论. 推理规则的所有实例也都是假言判断, "
      "即便在推理规则没有前提的情况下可能只有"
      $0 "个假设. {译注: 译者的一个疑问是, "
      "推理规则本身算作假言判断吗? "
      "尽管推理规则总是模式性的, 或者说含有元变量, "
      "但是实际上推理规则的实例也总是含有元变量. "
      "译者认为显然应该是算的.}")
   (P "推理的许多错误都是由于忽略了对某些隐藏假设的依赖而导致的. "
      "当我们需要显式化时, 我们会将其上由假言演绎所建立的假言判断写成"
      (!- $J_1 $..h $J_n $J) ". 我们可以将" (&cm $J_1 $..h $J_n)
      "称为假言判断的前件, 而" $J "称为假言判断的后件. 例如, 假言判断"
      (!- (&true (&conj $A (@conj $B $C))) (&true $B))
      "是由之前的假言演绎所证明的, 即" (&true $B)
      "的确可由假设" (&true (&conj $A (@conj $B $C)))
      "通过推理规则推出.")
   (P "假言判断的关键性质, 或者说"
      (Em "定义性质(defining property)")
      ", 是我们总是可以将对于某个假设" (&true $A)
      "的所有使用替换为对于" $A "的一个证明. "
      "形式化证明替换这个概念并不全然是直接的, "
      "但是它应该是相当直觉性的, "
      "以至于现在我们将其作为一种原始概念. "
      "{译注: 这里所称证明是元层次上的, "
      "Martin-Löf称之为demonstration. "
      "换言之, 这里所说的对于" $A
      "的一个证明, 其实是对于判断" (&true $A)
      "的一个推导, 而非命题" $A "的" (Q "证明对象") ".}")
   (P "根据假言判断, 我们现在可以解释推出 (implication) "
      (Q $A "推出" $B) "或者" (Q "如果" $A "那么" $B)
      " (更形式化地, " (&impl $A $B)
      ") 的意义了. 其引入规则读作: " (&impl $A $B)
      "为真, 如果在" $A "为真的假设下" $B "为真."
      (MB (&rull
           (&implI $u)
           (walk
            (&rull $u (&true $A))
            $..v
            (&true $B))
           (&true (&impl $A $B))))
      "这条规则的微妙之处在于标签" $u "和那条横杠. "
      "如果我们省略这个注解 (annotation), "
      "那么这个规则将会变成"
      (MB (&rull
           $implI
           (walk (&true $A) $..v (&true $B))
           (&true (&impl $A $B))))
      "这是不正确的: 这看起来像是根据"
      (&true $A) "的假设对于" (&true (&impl $A $B))
      "的推导. 但是, 假设" (&true $A) "是在证明"
      (&true (&impl $A $B)) "的过程之中引入的, "
      "结论不应该依赖于它! {译注: 也就是不依赖于"
      (&true $A) "这个假设.}")
   (P "推出" (&impl $A $B) "是否为真当然是独立于"
      $A "自身是否实际为真的问题的. 因此, "
      "我们以一个新的名字" $u "标记了假设的使用, "
      "并且对于将这个假设引入推导的推理, "
      "我们标记以相同的名字" $u ".")
   (P "我们应该注意到证明中以" $u
      "标记的假设只在推理" (&implI $u) "的"
      (Em "上方") "可用. 我们很快就会发现, "
      "如果我们允许违反标签" $u
      "的作用域, 那么自然演绎会变成" (Em "不一致的")
      ". 另外, 一个证明中的标签应该是不同的, "
      "这是为了我们能够毫无歧义地指出一个假设引入的位置. "
      "{译注: 实际上译者认为其实标签是可以重复的, "
      "但是终归标签的目的是为了无误指明哪些假设要解除 (discharge).}")
   (P "在我们施行一些示例证明之前, "
      "我们考虑一下推出的消去规则应该要说什么. "
      "根据其唯一的引入规则, 拥有对于" (&true (&impl $A $B))
      "的一个证明意味着我们根据" (&true $A)
      "有了一个对于" (&true $B) "的假言性证明. "
      "通过替换原理, 如果我们有了对于" (&true $A)
      "的一个证明, 那么我们就得到了对于" (&true $B)
      "的一个证明."
      (MB (&rull
           $implE
           (&true (&impl $A $B))
           (&true $A)
           (&true $B)))
      "这就完成了和推出相关的规则. "
      "{译注: 这里所谓的替换原理本质上来说"
      "就是第一次讲座的对于推出的直觉主义解释, "
      "虽然假言判断是外部性的, 推出是内部性的.} "
      "{译注: 这里我不是想进行什么循环论证, "
      "我只是想说它们的确是一致的.}")
   (H3. "构造证明")
   (P "在移至其他联结词之前, "
      "让我们构造一些(直觉主义)自然演绎中的示例证明. "
      "和通常数学一样, 往往是证明构造的过程"
      "而非最终产物提供了更多的洞察. "
      "尽管在纸面上很难呈现这种传达直觉的随时间变化方面, "
      "但我们会尽力为之.")
   (P "我们从对于推出的最简单使用开始, 即" (&true (&impl $A $A))
      ". 在呈现里, 我们用竖着的点来指出我们正在试图填充一个缺失的证明. "
      "假设 (若是存在的话) 则在更之上出现."
      (MB (walk $..v (&true (&impl $A $A))))
      "既然我们没有可用的假设, 我们从一个推出引入开始."
      (MB (&rull
           (&implI $u)
           (walk
            (&rull $u (&true $A))
            $..v
            (&true $A))
           (&true (&impl $A $A))))
      "在这个时间点我们看到我们唯一的假设和我们试图证明的东西是匹配的, "
      "所以说我们就将gap闭合了."
      (MB (&rull
           (&implI $u)
           (&rull
            $u
            (&true $A))
           (&true (&impl $A $A))))
      "合法性检查: " $u "只在" (&implI $u)
      "推理(线)的上方用到, 所以作用域是正确的.")
   (P "接着, 我们试着证明稍微复杂一些的东西, 即"
      (&true (&impl* $A $B $A))
      ". 从直觉上来说, 这之所以是真的是因为我们可以从第一个假设"
      $A "就可以得到结论" $A ", 而并不需要第二个假设" $B
      ". 以下是怎么将证明写出来的过程."
      (MB (walk $..v (&true (&impl* $A $B $A))))
      "我们又一次从推出引入开始."
      (MB (&rull
           (&implI $u)
           (walk
            (&rull $u (&true $A))
            $..v
            (&true (&impl $B $A)))
           (&true (&impl* $A $B $A))))
      "我们再一次使用推出引入, 以一个新的标签" $w "."
      (MB (&rull
           (&implI $u)
           (&rull
            (&implI $w)
            (walk
             (parallel
              (&rull $u (&true $A))
              (&rull $w (&true $B)))
             $..v
             (&true $A))
            (&true (&impl $B $A)))
           (&true (&impl* $A $B $A))))
      "这里我们有两个可用的假设, 但是我们只需要用第一个以"
      $u "标记的假设来闭合gap和完成证明."
      (MB (&rull
           (&implI $u)
           (&rull
            (&implI $w)
            (&rull $u (&true $A))
            (&true (&impl $B $A)))
           (&true (&impl* $A $B $A))))
      "这是对于我们并不一定需要使用假设这个事实的刻画, "
      "如果一个假设并不需要, 那么其就不用出现在最终证明里. "
      "{译注: " (&implI $w)
      "这一步是所谓的vacuous discharge, "
      "曾令译者相当困惑. 不过, 如果我们将其理解为"
      $lambda "绑定了变量" $w ", 似乎就容易接受了. "
      "discharge均可以理解为绑定, 只不过不一定是"
      $lambda "绑定, 还可能是其他的, "
      "例如后文的析取消去就相当于一种"
      "case distinction式的绑定.}")
   (P "然后, 让我们展示一个需要使用假设不止一次的例子, "
      "并且其也需要使用消去规则进行推理."
      (MB (walk $..v
                (&true
                 (&impl
                  (@conj $A $B)
                  (@conj $B $A)))))
      "和之前一样, 我们从推出引入开始."
      (MB (&rull
           (&implI $u)
           (walk
            (&rull $u (&true (&conj $A $B)))
            $..v
            (&true (&conj $B $A)))
           (&true
            (&impl
             (@conj $A $B)
             (@conj $B $A)))))
      "鉴于我们要证明一个合取, "
      "所以说我们可以将其归约为证明其两个合取分量 (conjunct)."
      (MB (&rull
           (&implI $u)
           (&rull
            $conjI
            (walk
             (&rull $u (&true (&conj $A $B)))
             $..v
             (&true $B))
            (walk
             (&rull $u (&true (&conj $A $B)))
             $..v
             (&true $A))
            (&true (&conj $B $A)))
           (&true
            (&impl
             (@conj $A $B)
             (@conj $B $A)))))
      "这里我们将假设" $u "写了两次, "
      "因为其在两个子证明中都是可用的. "
      "在讲座里我们使用了稍微不同的形式, "
      "其中我们有一块" (Q "草稿区域")
      "用于记录假设, 所以那时记录一次就够了.")
   (P "让我们来看第一个子目标, 即由" (&true (&conj $A $B))
      "证明" (&true $B) ". 这里我们无法使用引入规则来处理 "
      "(因为" $B "是任意的), 但是我们通过消去规则以利用"
      (&true (&conj $A $B)) "这个知识."
      (MB (&rull
           (&implI $u)
           (&rull
            $conjI
            (walk
             (&rull
              $conjE2
              (&rull $u (&true (&conj $A $B)))
              (&true $B))
             $..v
             (&true $B))
            (walk
             (&rull $u (&true (&conj $A $B)))
             $..v
             (&true $A))
            (&true (&conj $B $A)))
           (&true
            (&impl
             (@conj $A $B)
             (@conj $B $A)))))
      "现在我们可以闭合这gap, 因为我们有了一个对于"
      (&true $B) "的证明, 由消去规则所构造."
      (MB (&rull
           (&implI $u)
           (&rull
            $conjI
            (&rull
             $conjE2
             (&rull $u (&true (&conj $A $B)))
             (&true $B))
            (walk
             (&rull $u (&true (&conj $A $B)))
             $..v
             (&true $A))
            (&true (&conj $B $A)))
           (&true
            (&impl
             (@conj $A $B)
             (@conj $B $A)))))
      "对于" $conjI "的第二个前提的证明完全是对称的, "
      "所以说我们不必细致写下每一个单独步骤."
      (MB (&rull
           (&implI $u)
           (&rull
            $conjI
            (&rull
             $conjE2
             (&rull $u (&true (&conj $A $B)))
             (&true $B))
            (&rull
             $conjE1
             (&rull $u (&true (&conj $A $B)))
             (&true $A))
            (&true (&conj $B $A)))
           (&true
            (&impl
             (@conj $A $B)
             (@conj $B $A)))))
      "这完成了证明. 让我们确保"
      $u "的所有使用都在引入"
      $u "的规则 (" (&implI $u)
      ") 之上, 事实也确实如此. "
      "因此不存在作用域的违反, 证明是有效的.")
   (P "最后, 对于本节, 我们构造一个" (Q "反例")
      ", 它显示了作用域限制的必要性. "
      )
   (H3. "析取和谬")
   (P "到目前为止, 我们已经解释了合取, (命题)真, 推出的意义. 析取"
      (Q $A "或" $B) " (记作" (&disj $A $B)
      ") 更为复杂, 但并不需要新的判断形式. "
      "析取是由两条引入规则刻画的: " (&disj $A $B)
      "为真, 如果" $A "或者" $B "为真."
      (MB (split16
           (&rull
            $disjI1
            (&true $A)
            (&true (&disj $A $B)))
           (&rull
            $disjI2
            (&true $B)
            (&true (&disj $A $B)))))
      "诸如以下的消去规则是不正确的"
      (MB (&rull
           $disjE1?
           (&true (&disj $A $B))
           (&true $A)))
      "因为即便我们知道" (&disj $A $B)
      "为真, 我们也不知道到底" $A "和"
      $B "哪一个析取分量 (disjunct) 为真. "
      "从具体方面来说, "
      "使用这一规则按照以下方式推导出任意的命题"
      $A "为真:"
      (MB (&rull
           $disjE1?
           (&rull
            $disjI2
            (&rull
             (&implI $u)
             (&rull $u (&true $B))
             (&true (&impl $B $B)))
            (&true (&disj $A (@impl $B $B))))
           (&true $A))))
   (P "因此, 我们需要换种不同的方法. 如果我们知道"
      (&disj $A $B) "为真, 我们必须要考虑两种情形: "
      (&true $A) "和" (&true $B)
      ". 如果我们可以在两种情形下都证明结论"
      (&true $C) ", 那么" $C "必然为真! "
      "我们将其写成一条推理规则:"
      (MB (&rull
           (&disjE $u $w)
           (&true (&disj $A $B))
           (walk (&rull $u (&true $A))
                 $..v
                 (&true $C))
           (walk (&rull $w (&true $B))
                 $..v
                 (&true $C))
           (&true $C)))
      "如果在" (&true (&disj $A $B)) "是因为" $A "为真和"
      (&true (&disj $A $B)) "是因为" $B
      "为真这两种情形下我们都能推出" (&true $C)
      ", 那么若我们知道了" (&true (&disj $A $B))
      "也就知道了" (&true $C)
      ". 注意到我们又使用了假言判断的机制. "
      "在第二个前提的证明里我们可以使用标记了"
      $u "的假设" (&true $A)
      ", 在第三个前提的证明里我们可以使用标记了"
      $w "的假设" (&true $B)
      ". 这两个假设都在析取消去时被解除了.")
   (P "让我们更为显式地澄清这条规则的结论. "
      "根据第一个前提我们知道" (&true (&disj $A $B))
      ". 其两个引入规则的前提分别是" (&true $A)
      "和" (&true $B) ". 在" (&true $A)
      "情形下我们根据替换原理和第二个前提作出了结论"
      (&true $C) ": 我们将假言推导中对于标记了"
      $u "的假设的所有使用替换为了对于" (&true $A)
      "的证明. " (&true $B) "的情形是对称的, "
      "使用的是第三个前提的假言推导.")
   (P "在讲座里我们原本所提出的是如下规则:"
      (MB (&rull
           $disjE?
           (&true (&disj $A $B))
           (&true (&impl $A $C))
           (&true (&impl $B $C))
           (&true $C)))
      "这与我们所选择的规则紧密关联, 并且实际上是"
      (Em "可推导的(derivable)")
      ", 因而是正确的. 但是它有着一个缺陷: "
      "在我们的验证主义纲领中, "
      "我们希望完全彼此独立地解释各个联结词的意义. "
      "也就是说, " (&disj $A $B)
      "的意义应当只依赖于" $A "和" $B
      "的意义, 而不依赖于任何其他联结词. "
      "上面这条规则不满足这一原则, "
      "因为它在前提中使用了推出 (implication). "
      "虽然这看起来像是一个吹毛求疵的小问题, "
      "但一旦我们开始研究证明构造的原理, "
      "允许这样一条规则作为消去规则将会带来严重的负面后果. "
      "幸运的是, 这并不要紧: 任何想使用" $disjE?
      "的人都可以放心地使用它, 因为它是可以被导出的.")
   (P "课上我们证明了"
      (MB (&true
           (&impl (@impl (@disj $A $B) $C)
                  (@conj (@impl $A $C)
                         (@impl $B $C)))))
      "我们逐步再走一遍."
      (MB (walk $..v
                (&true
                 (&impl (@impl (@disj $A $B) $C)
                        (@conj (@impl $A $C)
                               (@impl $B $C))))))
      "我们将最初的两个步骤合并, "
      "其是推出引入后面跟着合取引入."
      (MB (&rull (&implI $u)
                 (&rull $conjI
                        (walk
                         (assume $u (&true (&impl (@disj $A $B) $C)))
                         $..v
                         (&true (&impl $A $C)))
                        (walk
                         (assume $u (&true (&impl (@disj $A $B) $C)))
                         $..v
                         (&true (&impl $B $C)))
                        (&true (&conj (@impl $A $C)
                                      (@impl $B $C))))
                 (&true
                  (&impl (@impl (@disj $A $B) $C)
                         (@conj (@impl $A $C)
                                (@impl $B $C))))))
      "我们处理第一个未完成的子目标, 再一次应用推出引入."
      (MB (&rull (&implI $u)
                 (&rull $conjI
                        (&rull
                         (&implI $w)
                         (walk
                          (parallel
                           (assume $u (&true (&impl (@disj $A $B) $C)))
                           (assume $w (&true $A)))
                          $..v
                          (&true $C))
                         (&true (&impl $A $C)))
                        (walk
                         (assume $u (&true (&impl (@disj $A $B) $C)))
                         $..v
                         (&true (&impl $B $C)))
                        (&true (&conj (@impl $A $C)
                                      (@impl $B $C))))
                 (&true
                  (&impl (@impl (@disj $A $B) $C)
                         (@conj (@impl $A $C)
                                (@impl $B $C))))))
      "此时我们在第一个子目标中无法再用引入规则向上推进了, "
      "因为结论" (&true $C) "是一般性的. 但我们有一个标签为"
      $u "的假设, 它是一个推出, 所以可以尝试推出消去."
      (MB (&rull (&implI $u)
                 (&rull $conjI
                        (&rull
                         (&implI $w)
                         (&rull
                          $implE
                          (assume $u (&true (&impl (@disj $A $B) $C)))
                          (walk
                           (parallel
                            (assume $u (&true (&impl (@disj $A $B) $C)))
                            (assume $w (&true $A)))
                           $..v
                           (&true (&disj $A $B)))
                          (&true $C))
                         (&true (&impl $A $C)))
                        (walk
                         (assume $u (&true (&impl (@disj $A $B) $C)))
                         $..v
                         (&true (&impl $B $C)))
                        (&true (&conj (@impl $A $C)
                                      (@impl $B $C))))
                 (&true
                  (&impl (@impl (@disj $A $B) $C)
                         (@conj (@impl $A $C)
                                (@impl $B $C))))))
      "在剩下的第一个子目标中, 我们不再需要标签为" $u
      "的假设了, 因为假设" (&true $A) " (标签为" $w
      ") 已足以用两条析取引入规则之一来完成证明的这一部分."
      (MB (&rull (&implI $u)
                 (&rull $conjI
                        (&rull
                         (&implI $w)
                         (&rull
                          $implE
                          (assume $u (&true (&impl (@disj $A $B) $C)))
                          (&rull
                           $disjI1
                           (assume $w (&true $A))
                           (&true (&disj $A $B)))
                          (&true $C))
                         (&true (&impl $A $C)))
                        (walk
                         (assume $u (&true (&impl (@disj $A $B) $C)))
                         $..v
                         (&true (&impl $B $C)))
                        (&true (&conj (@impl $A $C)
                                      (@impl $B $C))))
                 (&true
                  (&impl (@impl (@disj $A $B) $C)
                         (@conj (@impl $A $C)
                                (@impl $B $C))))))
      "唯一剩下的子目标与我们已经证明过的那个是对称的, "
      "所以我们直接把它补上."
      (MB (&rull (&implI $u)
                 (&rull $conjI
                        (&rull
                         (&implI $w)
                         (&rull
                          $implE
                          (assume $u (&true (&impl (@disj $A $B) $C)))
                          (&rull
                           $disjI1
                           (assume $w (&true $A))
                           (&true (&disj $A $B)))
                          (&true $C))
                         (&true (&impl $A $C)))
                        (&rull
                         (&implI $x)
                         (&rull
                          $implE
                          (assume $u (&true (&impl (@disj $A $B) $C)))
                          (&rull
                           $disjI2
                           (assume $x (&true $B))
                           (&true (&disj $A $B)))
                          (&true $C))
                         (&true (&impl $B $C)))
                        (&true (&conj (@impl $A $C)
                                      (@impl $B $C))))
                 (&true
                  (&impl (@impl (@disj $A $B) $C)
                         (@conj (@impl $A $C)
                                (@impl $B $C))))))
      "我们应当把这个证明再检查一遍, "
      "以确保没有作用域方面的违反; 可以看到, 的确"
      (&cm $u $w $x) "都只出现在把它引入证明的那条推理之上.")
   ((tcomment)
    "这个证明约相当于"
    (CodeB "(λ (u)
  (cons (λ (w) (u (inl w)))
        (λ (x) (u (inr x)))))"))
   (P "关于析取的讨论到此结束. falsehood (写作"
      $falsehood ", 有时称为absurdity) "
      "是一个不应有任何证明的命题! 因此它没有引入规则.")
   (P "既然不可能存在" (&true $falsehood)
      "的证明, 那么如果我们知道" (&true $falsehood)
      ", 推出任意命题为真就是可靠的. "
      "这就澄清了以下的消去规则:"
      (MB (&rull
           $falsehoodE
           (&true $falsehood)
           (&true $C)))
      "我们也可以把falsehood看作是在零个选择项之间的析取. "
      "与二元析取类比, 我们因而有零条引入规则, "
      "以及一条需要考虑零种情形的消去规则. "
      "这恰好就是上面的" $falsehoodE "规则.")
   (P "由此看来, falsehood似乎毫无用处: "
      "我们永远无法证明它. 这是对的, "
      "只不过我们可能会从相互矛盾的假设出发进行推理! "
      "在讨论否定时我们会看到一些例子, "
      "因为我们可以把命题" (Q "not " $A)
      " (写作" (&neg $A) ") 理解为"
      (&impl $A $falsehood)
      ". 换句话说, " (&neg $A)
      "为真, 恰恰意味着假设" (&true $A)
      "是矛盾的, 因为由它我们能导出"
      (&true $falsehood) ".")
   (P "让我们定义"
      (MB (&def= (&neg $A)
                 (&impl $A $falsehood)))
      "并证明" $A "与" (&neg $A) "不可能同时为真."
      (MB (walk $..v
                (&true (&impl (@conj $A (&neg $A))
                              $falsehood))))
      "照例我们从推出引入开始."
      (MB (&rull
           (&implI $u)
           (walk (assume $u (&true (&conj $A (&neg $A))))
                 $..v
                 (&true $falsehood))
           (&true (&impl (@conj $A (&neg $A))
                         $falsehood))))
      "现在我们从假设出发, 用消去规则来推理. "
      "我们先把合取的两个分量都取出来."
      (MB (&rull
           (&implI $u)
           (walk (parallel
                  (&rull $conjE2
                         (assume $u (&true (&conj $A (&neg $A))))
                         (&true (&neg $A)))
                  (&rull $conjE1
                         (assume $u (&true (&conj $A (&neg $A))))
                         (&true $A)))
                 $..v
                 (&true $falsehood))
           (&true (&impl (@conj $A (&neg $A))
                         $falsehood))))
      "但我们在我们的语言中做了一个定义, 所以"
      (&neg $A) "实际上等同于"
      (&impl $A $falsehood)
      ". 因此下面我们得到完全相同的不完整证明, "
      "只不过是以等价的方式书写."
      (MB (&rull
           (&implI $u)
           (walk (parallel
                  (&rull $conjE2
                         (assume $u (&true (&conj $A (&neg $A))))
                         (&true (&impl $A $falsehood)))
                  (&rull $conjE1
                         (assume $u (&true (&conj $A (&neg $A))))
                         (&true $A)))
                 $..v
                 (&true $falsehood))
           (&true (&impl (@conj $A (&neg $A))
                         $falsehood))))
      "现在很容易看出, 我们可以用推出消去规则来完成这个证明."
      (MB (&rull
           (&implI $u)
           (&rull $implE
                  (&rull $conjE2
                         (assume $u (&true (&conj $A (&neg $A))))
                         (&true (&impl $A $falsehood)))
                  (&rull $conjE1
                         (assume $u (&true (&conj $A (&neg $A))))
                         (&true $A))
                  (&true $falsehood))
           (&true (&impl (@conj $A (&neg $A))
                         $falsehood))))
      $u "的所有使用都在作用域内, 因此这是一个有效的证明. "
      "它说明了即便" $falsehood
      "永远不为真, 我们仍然可以从矛盾的假设中证明它.")
   (H3. "总结: 自然演绎")
   (P "我们到目前为止定义的判断, "
      "命题和推理规则共同构成了一个自然演绎系统. "
      "它是由Gentzen [1935] 引入并由"
      "Prawitz [1965] 深入研究的系统的一个小变体. "
      "Gentzen的主要动机之一是设计尽可能直接地建模数学推理的规则, "
      "尽管显然比典型的数学论证要详细得多.")
   (P "对于这些规则潜在的真性判断的特定解释是直觉主义的或者说构造性的. "
      "这与真性的经典或者说布尔解释不同. 例如, 经典逻辑接受命题"
      (&disj $A (@impl $A $B)) "对任意" $A "和" $B
      "为真, 尽管在我们目前介绍的系统中这没有证明. "
      "经典逻辑基于每个命题必须为真或为假的原则. "
      "如果我们接受这种区分 (为真为假), 就会看到"
      (&disj $A (@impl $A $B))
      "应当被接受, 因为当" $A
      "为真时左析取支成立; 当" $A
      "为假时右析取支成立. 相比之下, "
      "直觉主义逻辑基于显式证据, "
      "析取的证据要求提供其中一个析取支的证据. "
      "我们将在后面回到经典逻辑及其与直觉主义逻辑的关系; "
      "目前我们的推理保持直觉主义的, 因为正如我们将看到的, "
      "它与函数式计算有直接的联系, 而经典逻辑则缺少这种联系.")
   (P "我们将到目前为止引入的真性判断的推理规则总结在图1中.")
   (H3. "记号性定义")
   (P "到目前为止, 我们通过引入规则来定义逻辑联结词的意义, "
      "这就是所谓的验证主义方法. "
      "另一种定义逻辑联结词的常见方式是通过记号定义. "
      "记号性定义用另一个已经定义了意义的命题"
      "来给出一个命题的一般形式的含义. "
      "例如, 我们可以定义逻辑等价为"
      (&conj (@impl $A $B) (@impl $B $A))
      ", 记作" (&<-> $A $B)
      ". 这个定义是合理的, 因为我们已经理解了推出和合取.")
   (P "如前所述, 直觉主义逻辑中另一个常见的记号性定义是"
      (&def= (&neg $A) (&impl $A $falsehood))
      ". 对于直觉主义否定的其他一些更为直接的定义也是存在的, "
      "本课程之后我们将会见到其中一些. "
      "或许其中最为直觉性的定义是说"
      (&true (&neg $A)) "若" (&false $A)
      ", 但是这需要新的关于falsehood的判断.")
   (P "记号定义可以很方便, 但有时也可能有些繁琐. "
      "我们有时会给出一个记号性定义, "
      "然后为该联结词推导出引入规则和消去规则. "
      "我们应当理解, 这些规则即便可能被称为引入规则或消去规则, "
      "也与那些定义了联结词的规则具有不同的地位. "
      "在这一特定的情形, 我们得到如下导出规则:"
      (MB (split16
           (&rull
            (&negI $u)
            (walk
             (assume $u (&true $A))
             $..v
             (&true $falsehood))
            (&true (&neg $A)))
           (&rull
            $negE
            (&true (&neg $A))
            (&true $A)
            (&true $falsehood))))
      "你应当说服自己, 在" (&neg $A)
      "的记号性定义下, 这些确实是导出规则. "
      "它们几乎具有引入规则和消去规则的形式, "
      "只不过我们使用了" $falsehood "来定义" (&neg $A)
      ", 而此前我们避免在定义一个联结词时使用其他联结词.")
   (H3. "更多的例子")
   (P "我们再展示几个证明的例子, 从"
      (&impl $A (@impl $B (@conj $A $B))) "开始."
      (MB (&rull
           (&implI $u)
           (&rull
            (&implI $w)
            (&rull
             $conjI
             (assume $u (&true $A))
             (assume $w (&true $B))
             (&true (&conj $A $B)))
            (&true (&impl $B (@conj $A $B))))
           (&true (&impl $A (@impl $B (@conj $A $B))))))
      "注意这个推导不是假言性的 (它不依赖于任何假设). 标记为"
      $u "的假设" (&true $A)
      "在最后一步推理中被discharge, 标记为"
      $w "的假设" (&true $B)
      "在倒数第二步推理中被discharge. "
      "关键的一点是, 被discharge的假设不再可用于推理, "
      "并且推导中引入的所有标签必须互不相同. "
      "{译注: 标签相当于变量, 相同的标签相当于相同的变量, "
      "当然这也要考虑作用域问题就是了.}")
   ((tcomment)
    "我厌倦了无聊乏味手工拼装自然演绎的过程, "
    "做了一个无聊的EDSL原型, 以下是一些例子."
    (CodeB "(MB (ND (LAM $u $A
             (LAM $w $B
                  (CONS (VAR $u) (VAR $w))))))")
    (MB (ND (LAM $u $A
                 (LAM $w $B
                      (CONS (VAR $u) (VAR $w))))))
    (CodeB "(MB (ND (LAM $u `(conj ,$A ,$B)
             (CONS (CDR (VAR $u))
                   (CAR (VAR $u))))))")
    (MB (ND (LAM $u `(conj ,$A ,$B)
                 (CONS (CDR (VAR $u))
                       (CAR (VAR $u))))))
    (CodeB "(MB (ND (LAM $u `(-> (disj ,$A ,$B) ,$C)
             (CONS (LAM $w $A
                        (APP (VAR $u)
                             (INL $B (VAR $w))))
                   (LAM $x $B
                        (APP (VAR $u)
                             (INR $A (VAR $x))))))))")
    (MB (ND (LAM $u `(-> (disj ,$A ,$B) ,$C)
                 (CONS (LAM $w $A
                            (APP (VAR $u)
                                 (INL $B (VAR $w))))
                       (LAM $x $B
                            (APP (VAR $u)
                                 (INR $A (VAR $x))))))))
    (CodeB "(MB (ND (LAM $u `(conj (-> ,$A ,$C) (-> ,$B ,$C))
             (LAM $w `(disj ,$A ,$B)
                  (CASE (VAR $w)
                        $x (APP (CAR (VAR $u)) (VAR $x))
                        $y (APP (CDR (VAR $u)) (VAR $y)))))))")
    (MB (ND (LAM $u `(conj (-> ,$A ,$C) (-> ,$B ,$C))
                 (LAM $w `(disj ,$A ,$B)
                      (CASE (VAR $w)
                            $x (APP (CAR (VAR $u)) (VAR $x))
                            $y (APP (CDR (VAR $u)) (VAR $y)))))))
    (CodeB "(let ((Neg (lambda (A) `(-> ,A bot))))
  (MB (ND (LAM $u (Neg `(disj ,$A ,(Neg $A)))
               (APP (LAM $v (Neg $A)
                         (APP (VAR $u)
                              (INR $A (VAR $v))))
                    (LAM $w $A
                         (APP (VAR $u)
                              (INL (Neg $A) (VAR $w)))))))))")
    (let ((Neg (lambda (A) `(-> ,A bot))))
      (MB (ND (LAM $u (Neg `(disj ,$A ,(Neg $A)))
                   (APP (LAM $v (Neg $A)
                             (APP (VAR $u)
                                  (INR $A (VAR $v))))
                        (LAM $w $A
                             (APP (VAR $u)
                                  (INL (Neg $A) (VAR $w)))))))))
    "译注结束.")
   (P "当我们构造这样的推导时, "
      "通常采用自底向上和自顶向下相结合的方式. "
      "下一个例子是一个分配律, "
      "它允许我们将推出移入合取之中. "
      "这一次, 我们在每一步中展示部分证明. "
      "当然, 其他的证明构造步骤顺序也是可行的."
      (MB (walk $..v
                (&true (&impl (@impl $A (@conj $B $C))
                              (@conj (@impl $A $B)
                                     (@impl $A $C)))))))
   (P (MB (ND (LAM $u `(-> ,$A (conj ,$B ,$C))
                   (CONS (LAM $v $A
                              (CAR (APP (VAR $u) (VAR $v))))
                         (LAM $w $A
                              (CDR (APP (VAR $u) (VAR $w)))))))))
   (P (MB (ND (LAM $u `(disj ,$A ,$B)
                   (CASE (VAR $u)
                         $v (INR $B (VAR $v))
                         $w (INL $A (VAR $w)))))))
   (H3 "参考文献")
   
   (H2. "和谐")
   (H3. "引论")
   (P "在通过引入规则对逻辑联结词进行验证主义定义时, "
      "我们曾简要地论证了消去规则的合理性. 在本讲中, "
      "我们将更深入地研究引入规则与消去规则之间的平衡关系. "
      "关于这一问题, Dummett [1991] 的讲义是一份很好的参考资料.")
   (P "我们将详细阐述验证主义的观点, "
      "即逻辑联结词是由其引入规则所定义的. "
      "我们将证明, 对于目前所介绍的直觉主义逻辑而言, "
      "消去规则与引入规则是和谐的, 即消去规则既不过强也不过弱. "
      "我们将分别通过局部归约和局部扩展来展示这一点.")
   (H3. "局部可靠性和局部完备性")
   (P "为了证明引入规则与消去规则是和谐的, "
      "我们需要建立两个性质: 局部可靠性和局部完备性.")
   (P "局部可靠性表明消去规则不会过强: "
      "无论我们如何对引入规则的结果施加消去规则, "
      "都不会获得任何新信息. "
      "我们通过以下方式来证明这一点: 对于消去规则的结论, "
      "我们总能找到一个比先引入再消去相关联结词更为直接的证明. "
      "这一点由对给定引入及其后续消去的局部归约所见证.")
   (P "局部完备性表明消去规则不会过弱: "
      "我们总能找到一种施加消去规则的方式, "
      "使得从其结果出发, 通过应用引入规则, "
      "可以重新构造出原命题的证明. "
      "这一点由将任意给定推导扩展为引入主联结词的推导的局部扩展所见证.")
   (P "从验证主义的视角来看, "
      "引入规则与消去规则在局部可靠且完备的意义上和谐的联结词, 才是被正当定义的. "
      "否则, 所提议的联结词就应当受到质疑. "
      "我们还希望统一适用的另一个准则是, "
      "引入规则和消去规则都不应涉及其他命题常项或联结词 (除了我们正在定义的那个), "
      "因为这可能在各个联结词之间产生危险的相互依赖. "
      "在给出正确定义的同时, 我们偶尔也会举一些反例, "
      "以说明违反有效推理模式背后原则所带来的后果.")
   (P "在下面对各个联结词的讨论中, 我们用记号"
      (MB (&==>R (label $D:script (&true $A))
                 (label $D:script^ (&true $A))))
      "表示把推导" $D:script
      "局部归约为关于同一判断" (&true $A)
      "的另一个推导" $D:script^
      ". 事实上, " $==>R
      "本身可以看作关联两个证明"
      $D:script "与" $D:script^
      "的更高层次的判断, "
      "不过我们不会直接利用这一观点. 类似地,"
      (MB (&==>E (label $D:script (&true $A))
                 (label $D:script^ (&true $A))))
      "是把" $D:script "局部展开为"
      $D:script^ "的记号.")
   (P (B "合取. ")
      "我们从局部可靠性开始, "
      "也就是对一个刚刚被引入的合取施加消去并作局部归约. "
      "由于存在两条消去规则和一条引入规则, "
      "我们需要考虑两种情形, 因为在" $conjI
      "引入规则之后可以跟着两条不同的消去规则"
      $conjE1 "与" $conjE2
      ". 在两种情形下我们都可以轻易地归约."
      (let ((A (GIVEN $D:script $A))
            (B (GIVEN $E:script $B)))
        (MB (&==>R (ND (CAR (CONS A B)))
                   (ND A))))
      (let ((A (GIVEN $D:script $A))
            (B (GIVEN $E:script $B)))
        (MB (&==>R (ND (CDR (CONS A B)))
                   (ND B))))
      "这两个归约说明: 当我们刚刚由" (&true $A)
      "的证明" $D:script "和" (&true $B)
      "的证明" $E:script "经引入规则" $conjI
      "证明了合取" (&conj $A $B)
      "为真之后, 借助消去规则所能取回的, "
      "只能是我们放进" (&true (&conj $A $B))
      "的证明中的东西. 这使得"
      $conjE1 "与" $conjE2
      "是局部可靠的, 因为我们取出来的只有"
      (&true $A) " (它已有直接证明" $D:script
      ") 以及" (&true $B)
      " (它已有直接证明" $E:script
      "). 上述两个归约使"
      $conjE1 "与" $conjE2
      "成为局部可靠的.")
   (P "局部完备性则确认我们不会因消去规则而损失信息. "
      "局部完备性要求我们对" (&true (&conj $A $B))
      "的任意一个证明施加消去规则, "
      "并使得我们能由其结果重新构造出"
      (&conj $A $B) "的证明."
      (let ((PAIR (GIVEN $D:script `(conj ,$A ,$B))))
        (MB (&==>E (ND PAIR)
                   (ND (CONS (CAR PAIR)
                             (CDR PAIR))))))
      "这个局部展开表明: 消去规则"
      $conjE1 "与" $conjE2
      "合在一起, 从判断" (&true (&conj $A $B))
      "中抽取出了用引入规则" $conjI
      "重新证明" (&true (&conj $A $B))
      "所需的全部信息. 请记住, 假设"
      (&true (&conj $A $B))
      "一旦可用, 就可以被多次使用, "
      "这一点在局部展开中体现得非常明显: "
      (&true (&conj $A $B))
      "的证明" $D:script
      "可以在左前提和右前提上分别重复使用.")
   (P "作为局部完备性失效的一个例子, 考虑我们"
      (Q "忘记") "了合取的第二条 (右) 消去规则"
      $conjE2 "的情形. 剩下的那条规则仍然是局部可靠的, "
      "因为它所证明的东西正是被放进"
      (&true (&conj $A $B))
      "的证明之中的; 但它不是局部完备的, "
      "因为我们无法从假设" (&conj $A $B)
      "中抽取出" $B "的证明. 于是, 举例来说, "
      "我们将无法证明"
      (&impl (@conj $A $B) (@conj $B $A))
      ", 尽管这显然应当为真.")
   (P (B "替换原理. ")
      "在能够讨论推出 (implication) 之前, 我们需要假言判断的定义性质. "
      "从直觉上来说, 我们总是可以将" (&true $A)
      "的一个演绎替换进对于假设" (&true $A)
      "的任意使用. 为了避免歧义, 我们确保假设都已附上标签, "
      "而我们对于具有某个给定标签的假设的所有使用都要进行替换. "
      "注意到我们只应该替换那些没有被我们正在考虑的子证明discharge的假设. "
      "{译注: 这是因为, 那些被discharge的假设相当于绑定变量, "
      "而我们要去替换的是自由变量.} "
      "那么, 替换原理应该理解如下:"
      (Blockquote
       "如果"
       (MB (ND (HYP $E:script $B $u $A)))
       "是一个对于" (&true $B) "的假言证明, 其在标记了"
       $u "的(未discharge)假设" (&true $A)
       "之下, 并且"
       (MB (ND (GIVEN $D:script $A)))
       "是对于" (&true $A) "的一个证明, 那么"
       (MB (ND (HYP0 $E:script $B
                     $D:script $u $A)))
       "是我们对于将" $D:script "替换进"
       $E:script "中所有对于标记为" $u
       "的假设的所有使用的记号. "
       "这个演绎, 有时也记为"
       (subst $D:script $u $E:script)
       ", 不再依赖于" $u "."))
   (P (B "推出. ")
      "为了见证局部可靠性, "
      "我们使用替换操作来归约推出引入后面跟着推出消去的情形."
      (MB (&==>R
           (ND (APP (LAM $u $A
                         (HYP $E:script $B $u $A))
                    (GIVEN $D:script $A)))
           (ND (HYP0 $E:script $B
                     $D:script $u $A))))
      "替换操作的条件是满足的, 因为" $u
      "是在" (&implI $u) "这个推理引入的, 因而在"
      $E:script "中没有被discharge. "
      "{译注: 这里的引入大概只是为了避免和discharge重复才这样说, "
      "另外那个假言子证明里甚至都可以不出现" $u ".}")
   (P "局部完备性由以下扩展见证."
      (let ((FUN (GIVEN $D:script `(-> ,$A ,$B))))
        (MB (&==>E
             (ND FUN)
             (ND (LAM $u $A
                      (APP FUN (VAR $u)))))))
      "这里的" $u "必须要选择成fresh的: "
      "其只会标记新的假设" (&true $A)
      ", 这个假设仅仅使用了一次. "
      "{译注: 我有一个奇怪的疑问, "
      "这里的证明" $D:script
      "应该是封闭的, 否则的话应该进行标记, "
      "那么在封闭的情况下说明没有被"
      (&implI $u) "处的推理绑定有什么意义呢? "
      "当然, 或许这里的确可以有自由变量, "
      "那么可以类比于" $eta "扩展.}")
   (P (B "析取. ")
      "对于析取, 我们也采用替换原理, "
      "因为对于消去规则我们所考虑的两种情形, "
      "其都引入了假设. 另外, "
      "为了表明局部可靠性, "
      "引入规则存在两种可能性, "
      "不过这两种情况下跟着的都是唯一的那条消去规则."
      (MB (&==>R
           (ND (CASE (INL $B (GIVEN $D:script $A))
                     $u (HYP $E:script $C $u $A)
                     $w (HYP $F:script $C $w $B)))
           (ND (HYP0 $E:script $C $D:script $u $A))))
      (MB (&==>R
           (ND (CASE (INL $A (GIVEN $D:script $B))
                     $u (HYP $E:script $C $u $A)
                     $w (HYP $F:script $C $w $B)))
           (ND (HYP0 $F:script $C $D:script $w $B)))))
   (P "并不局部可靠的规则的一个例子是"
      
      )
   (H3. "应用证明归约")
   (P "如我们之前所提到的, 证明归约对应于编程语言中的计算. "
      "在我们在下一次讲座里详细阐明这一点之前, "
      "让我们在这里先以一个简单的例子刻画些许概念.")
   (P "考虑我们关于"
      (&true (&impl $A (@impl $B $A)))
      "的证明:"
      (MB (ND (LAM $x $A
                   (LAM $y $B
                        (VAR $x)))))
      "我们也想要证明"
      (&impl $B (@impl $C $C))
      ". 一种方法是直接证明, "
      "但是为了应用证明归约, "
      "我们想要使用"
      (&impl $A (@impl $B $A))
      "作为引理. 但是怎么做呢? "
      "似乎很困难.")
   (P "作为最初的一步, 我们作如下的观察: "
      "如果我们有了一个带有模式变量 (例如这里的"
      $A "或" $B ") 的命题的证明, "
      "那么我们可以将这样的模式变量替换为任意的命题, "
      "仍然得到一个正确的证明. 这是因为, "
      "例如判断" (&true (&impl $A (@impl $B $A)))
      "表达了这个嵌套的推出对于任意的"
      $A "和" $B "都为真.")
   (P "根据将" $A "机械替换为" (&impl $C $C)
      ", 我们可以得到以下证明:"
      (MB (ND (LAM $x `(-> ,$C ,$C)
                   (LAM $y $B
                        (VAR $x)))))
      "现在我们可以用外部的对于" (&impl $C $C)
      "的证明来使用推出消去:"
      (MB (ND (APP (LAM $x `(-> ,$C ,$C)
                        (LAM $y $B
                             (VAR $x)))
                   (LAM $z $C (VAR $z)))))
      "现在我们有了一个经典的引入后跟着消去的例子: "
      (&implI $x) "引入了一个推出, 而就在下一步其由"
      $implE "消去.")
   (P "为了归约这个证明 (消去" (Q "迂回")
      "), 我们将" (&true (&impl $C $C))
      "的证明替换进" (&implI $x)
      "之上对于标记为" $x "的假设的使用."
      (MB (ND (LAM $y $B
                   (LAM $z $C (VAR $z)))))
      "当然我们本也可以直接构造这个证明, "
      "但是这里我们使用了一个引理来得到它. "
      "这里似乎有些多余, "
      "但是在数学推理中这是非常常见的, "
      "即便并不严格必要的时候我们也会使用引理.")
   (H3. "证明归约作为计算")
   (P "在课上, 我们现在已经预告了这样一个想法: "
      "直觉主义证明对应于构造, "
      "而证明的归约对应于计算. "
      "由于我们会在下一讲中更详细地再次讲到这一点, "
      "因此本讲的讲义中将其略去. "
      "下面附上了一些额外的补充材料, "
      "演示如何在又一个联结词上逐步"
      "检验局部可靠性与局部完备性.")
   (H3. "逻辑等价作为联结词")
   (P "作为另外一个例子, 现在我们想要定义一个新的联结词, "
      "建立引入和消去规则, 检查其局部可靠性和局部完备性 "
      "(如果的确成立的话). "
      "首先, 提出的引入规则定义了该联结词:"
      
      )
   (H3 "参考文献")
   (P "Michael Dummett. The Logical Basis of Metaphysics. "
      "Harvard University Press, Cambridge, "
      "Massachusetts, 1991. "
      "The William James Lectures, 1976. "
      "(形而上学的逻辑基础)")
   (H2 "Rec 1: Dcheck与和谐")
   (H2. "证明作为程序")
   (H3. "引论")
   (P "在本次讲座中, 我们将检视构造性证明的一种计算解释, "
      "并将其与函数式编程联系起来. "
      "在命题逻辑的层面上, "
      "这被称为Curry-Howard同构 [Howard, 1969]. "
      "从构造性逻辑与构造性数学发展的最初阶段起, "
      "一个核心思想就是: 证明应当表示构造. "
      "Curry-Howard同构只是这一思想的一个尤为深刻而优美的实现. "
      "在后来一篇极具影响力的论文中, "
      "Martin-Löf [1980] "
      "将其进一步发展为一种表达力更强的演算, 称为"
      (Em "直觉主义类型论") ".")
   (H3. "命题作为类型")
   (P "为了阐明证明与程序之间的关系, 我们引入一个新的判断:"
      (Blockquote
       (&: $M $A) ", " $M "是命题" $A "的一个证明项")
      "当我们写下这个判断时, 我们预设" $A
      "是一个命题. 我们也将" (&: $M $A)
      "解读为" (Q $M "是类型为" $A "的一个程序")
      ". 对同一判断的这两种对偶解读正是Curry-Howard同构的核心. "
      "我们既可以将" $M "视为表示" (&true $A)
      "的证明的一个句法项, 也可以将" $A "视为程序" $M
      "的类型. 在讨论每个逻辑联结词时, "
      "我们给出规则的两种解读, 以强调这种类比.")
   (P "我们期望: 若" (&: $M $A) ", 则" (&true $A)
      ". 反过来, 若" (&true $A)
      ", 则存在某个适当的证明项" $M
      "使得" (&: $M $A)
      ". 但我们还想要更多: " (&: $M $A)
      "的每一个推导都应当与" (&true $A)
      "的一个具有相同结构的推导相对应, 反之亦然. "
      "换言之, 我们用证明项来标注自然演绎的推理规则. "
      "这样一来, 上述性质就应当是显然的. 如此, "
      (&: $M $A) "中的证明项" $M "将直接对应于"
      (&true $A) "的相应证明.")
   (P "在术语上, 我们将" (&true $A)
      "称为综合判断 (synthetic judgment), "
      "因为我们需要以自然演绎的形式为其提供外部证据. 另一方面, "
      (&: $M $A) "是一个分析判断 (analytic judgment), "
      "因为它自身包含了证据, 我们可以有效地验证它. "
      "Martin-Löf [1994] 进一步详细阐述了这一重要区分.")
   (P (B "合取. ")
      "从构造性的角度, 我们将" (&true (&conj $A $B))
      "的证明看作一对证明: 一个用于" (&true $A)
      ", 一个用于" (&true $B)
      ". 因此, 若" $M "是" $A "的证明且"
      $N "是" $B "的证明, 则序对" (tupa0 $M $N)
      "是" (&conj $A $B) "的证明."
      (MB (&rull $conjI
                 (&: $M $A) (&: $N $B)
                 (&: (tupa0 $M $N)
                     (&conj $A $B)))))
   (P "消去规则对应于从序对到其第一个和第二个分量的投影, 即从序对"
      $M "中取回各个独立的证明."
      (MB (split16
           (&rull $conjE1
                  (&: $M (&conj $A $B))
                  (&: (&fst $M) $A))
           (&rull $conjE2
                  (&: $M (&conj $A $B))
                  (&: (&snd $M) $B))))
      "因此, 合取" (&conj $A $B)
      "作为命题, 对应于积类型" (&c* $A $B)
      ". 而且, 函数式编程语言中的积类型确实具有与合取"
      (&conj $A $B) "相同的性质. 构造一个类型为"
      (&c* $A $B) "的序对" (tupa0 $M $N)
      "需要一个类型为" $A "的程序" $M
      "和一个类型为" $B "的程序" $N
      " (如" $conjI "所示). 给定一个类型为"
      (&c* $A $B) "的序对" $M ", 其类型为"
      $A "的第一个分量可以通过投影" (&fst $M)
      "获得 (如" $conjE1 "所示), 其类型为" $B
      "的第二个分量可以通过投影" (&snd $M)
      "获得 (如" $conjE2 "所示).")
   (P "一般而言, 一个逻辑联结词的引入规则"
      "对应于相应类型的构造子 (constructor). "
      "反之, 消去规则对应于解构子 (destructor).")
   (P (B "Truth. ")
      "从构造性的角度, 我们将" (&true $truth)
      "的证明看作一个不携带任何信息的单位元素."
      (MB (&rull $truthI
                 (&: $unit $truth)))
      "因此, " $truth
      "对应于只有一个元素的单位类型" $Unit
      ". 它没有消去规则, "
      "因而也没有进一步的证明项构造用于truth. "
      "{译注: 指用于解构的构造.} "
      "事实上, 我们在通过" $truthI "构造" $unit
      "时没有放入任何信息, "
      "所以也不能指望通过消去规则从中取出任何信息.")
   (P (B "推出. ")
      "从构造性的角度, 我们将" (&true (&impl $A $B))
      "的证明看作一个将" (&true $A) "的证明变换为"
      (&true $B) "的证明的函数.")
   (P "在数学和许多编程语言中, 我们通过写"
      (&= (app $f $x) $..h)
      "来定义一个关于变量" $x "的函数" $f
      ", 其中右端的" (Q $..h) "依赖于" $x
      ". 例如, 我们可以写"
      (&= (app $f $x) (&- (&+ $x^2 $x) $1))
      ". 在函数式编程中, 我们可以改写为"
      (&= $f (Lam $x (&- (&+ $x^2 $x) $1)))
      ", 也就是说, 我们通过对一个变量 (在此例中为"
      $x ") 进行" $lambda
      "-抽象来显式地构成一个函数对象.")
   (P "在Standard ML语言的具体句法中, "
      (Lam $x $M) "写作" (Code "fn x => M")
      ", 但我们将使用Church and Rosser [1936] "
      "提出的通用且原始的记法. "
      "一般而言, 我们用一个点号 (" (Q $.)
      ") 将所谓的绑定变量与其作用域分隔开来. "
      "这与自然演绎中假设的辖域概念完全相同.")
   (P "现在我们以" $lambda
      "抽象为推出引入规则注解证明项."
      (MB (&rull
           (&implI $u)
           (walk (assume $u (&: $u $A))
                 $..v
                 (&: $M $B))
           (&: (Lam $u $M)
               (&impl $A $B))))
      "假设标签" $u "的行为如同变量, 而"
      $B "的证明中任何对于标记为" $u
      "的假设的使用都对应于" $M
      "里一次" $u "的出现.")
   (P "我们应该注意为了建立"
      (&true (&impl $A $B))
      ", 根据额外假设" (&true $A)
      "而来的对于" (&true $B)
      "的构造性证明, 是如何也描述了从"
      (&true $A) "的证明到"
      (&true $B) "的证明的变换的. "
      "但是, 证明项" (Lam $u $M)
      "显式地将这个变换句法地表示为一个函数, "
      "而不是将这种构造保留为隐式的, "
      "需要检视证明做了什么.")
   (P "作为一个具体例子, 考虑"
      (&true (&impl $A $A))
      "的简单证明:"
      (MB (ND (LAM $u $A (VAR $u))))
      "如果我们以证明项对于这个演绎进行注解, "
      "我们就得到了"
      (MB (&rull
           (&implI $u)
           (assume $u (&: $u $A))
           (&: (@Lam $u $u)
               (&impl $A $A))))
      "所以说我们的证明对应于类型"
      $A "处的恒等函数" $id
      ", 其直接返回它的参数.")
   (P "从构造主义角度而言, "
      (&true (&impl $A $B))
      "的一个证明是一个函数, 其将"
      (&true $A) "的一个证明转换为"
      (&true $B) "的一个证明. "
      "因此, 根据消去规则" $implE
      "使用" (&true (&impl $A $B))
      ", 对应于提供"
      (&true (&impl $A $B))
      "所等待的" (&true $A)
      "的证明以得到" (&true $B)
      "的一个证明. 推出消去规则对应于函数应用. "
      "根据函数式编程的惯例, 对于函数"
      $M "应用于参数" $N ", 我们记"
      (App $M $N) "而非" (app $M $N) "."
      (MB (&rull
           $implE
           (&: $M (&impl $A $B))
           (&: $N $A)
           (&: (App $M $N) $B)))
      (&impl $A $B) "作为类型的意义是什么呢? "
      "从之前的讨论可以看出, 其显然可以解释为函数类型"
      (&-> $A $B) ". 推出的引入和消去规则也可以视为"
      "函数抽象" (Lam $u $M) "和应用" (App $M $N)
      "的定型规则. 构成一个函数" (Lam $u $M)
      "对应于一个接受类型为" $A "的参数" $u
      "产生类型为" $B "的" $M "的函数, 如"
      $implI "所言. 使用一个函数"
      (&: $M (&-> $A $B))
      "对应于将其应用于具有类型" $A "的参数"
      $N "以获得具有类型" $B "的输出"
      (App $M $N) ".")
   (P "注意到如果我们将证明项擦除就得到了"
      "通常的推出的引入和消去规则. "
      "对于本节剩余的所有规则也是如此, "
      "并且这是证明项演算 (proof term calculus) "
      "的可靠性的直接证据. 也就是说, 如果"
      (&: $M $A) ", 那么" (&true $A) ".")
   (P (B "析取. ")
      "从构造主义的角度, 我们将"
      (&true (&disj $A $B))
      "的一个证明想成是要么有对于" (&true $A)
      "的一个证明, 要么有对于" (&true $B)
      "的一个证明. 因此, 析取对应于"
      (Em "无交和") "类型" (&+ $A $B)
      ", 其值要么具有类型" $A "要么具有类型"
      $B ". 为了保证我们能够分辨出究竟是哪个类型, "
      "这样的值会被打上标记, 要么是"
      $inl " (如果其具有类型" $A
      "), 要么是" $inr
      " (如果其具有类型" $B "). 我们称"
      $inl "和" $inr "分别" (Em "注入")
      "了一个类型为" $A "或" $B
      "的值进入和类型" (&+ $A $B) "."
      (MB (split16
           (&rull $disjI1
                  (&: $M $A)
                  (&: (&inl $M) (&disj $A $B)))
           (&rull $disjI2
                  (&: $N $B)
                  (&: (&inr $N) (&disj $A $B)))))
      "当在一个证明中使用一个析取"
      (&true (&disj $A $B))
      "时, 我们需要既需要准备处理"
      (&true $A) "也需要准备处理" (&true $B)
      ", 因为我们并不知道其是用"
      $disjI1 "还是" $disjI2
      "证明的. 消去规则对应于一个分情况讨论的结构, "
      "其区分注入和类型的是左还是右."
      (MB (&rull
           (&disjE $u $w)
           (&: $M (&disj $A $B))
           (walk (assume $u (&: $u $A))
                 $..v
                 (&: $N $C))
           (walk (assume $w (&: $w $B))
                 $..v
                 (&: $P $C))
           (&: (&case $M $u $N $w $P) $C)))
      "回忆一下标记为" $u
      "的假设只在证明的第二个假设里能用, 标记为"
      $w "的假设只在证明的第三个假设里能用. "
      "这意味着变量" $u "的作用域是" $N
      ", 变量" $w "的作用域是" $P
      ". 通过写下" (bind $u $N) "和"
      (bind $w $P) ", 我们指明了"
      $u "和" $w "在其相应的作用域"
      $N "和" $P "中被绑定.")
   (P (B "谬. ")
      "谬" $falsehood "不存在引入规则. "
      "因此, 我们可以将其视为空类型"
      $Void ". 相应的消去规则允许具有类型"
      $falsehood "的项在以" $abort
      "包裹时代表具有任意类型的表达式. "
      "然而, 其并不存在计算规则, "
      "也就是说在合法程序计算时"
      "我们永远也不会试图对于具有形式"
      (&abort $M) "的项进行求值."
      (MB (&rull
           $falsehoodE
           (&: $M $falsehood)
           (&: (&abort $M) $C))))
   (H3. "一些例子")
   (P "考虑"
      (&true (&impl (@conj $A (@impl $A $B)) $B))
      ". 让我们首先写下一个自然演绎."
      (MB (ND (LAM $x `(conj ,$A (-> ,$A ,$B))
                   (APP (CDR (VAR $x))
                        (CAR (VAR $x))))))
      "尽管我们在构造这个自然演绎的时候"
      "结合了自底而上和自顶而下的步骤, "
      "将其以证明项注解时最好是自顶而下的. "
      "我们从假设开始." (Br)
      "{译注: 省略原文的中间过程, 最后得到以下结果.}"
      (MB (ND0 (LAM0 $x `(conj ,$A (-> ,$A ,$B))
                     (APP0 (CDR0 (VAR0 $x))
                           (CAR0 (VAR0 $x)))))))
   (P "我们也可以走别的路, "
      "先写下程序然后再将其扩展为自然演绎. "
      "例如, 考虑写下具有类型"
      (&-> (@c* $A $B) (@c* $B $A))
      "的程序这一任务. 这常被写成"
      (&-> (@c* $alpha $beta)
           (@c* $beta $alpha))
      ", 或者更具体地可以写为"
      (Code "'a * 'b -> 'b * 'a")
      ". 这样一个函数很容易构造: "
      "它应该交换序对的元素."
      (MB (&: (Lam $x (tupa0 (&snd $x) (&fst $x)))
              (&impl (@conj $A $B)
                     (@conj $B $A))))
      "现在我们可以将其" (Q "展开 (unwind)")
      "为自然演绎. 对于这个方向, 我们自底而上运作."
      (Br) "{译注: 省略原文的中间过程.}"
      (MB (ND0 (LAM0 $x `(conj ,$A ,$B)
                     (CONS0 (CDR0 (VAR0 $x))
                            (CAR0 (VAR0 $x))))))
      "构造性命题逻辑中的程序有些乏味, "
      "因为它们并不操作诸如自然数, "
      "整数, 列表, 树等基本数据类型. "
      "我们将在本课程的后续部分引入这些数据类型, "
      "所采用的方法与我们发展逻辑时所用的方法相同.")
   (P (B "总结. ")
      "作为本节的结尾, 我们回顾一下这一对应关系背后的指导原则:"
      (Ol (Li "每个命题都对应一个类型, 反之亦然.")
          (Li "引入规则对应于值的构造子 (value constructors).")
          (Li "消去规则对应于值的解构子 (value destructors).")
          (Li "对于" (&true $A)
              "的每个推导, 都存在一个证明项" $M
              "以及" (&: $M $A) "的一个推导. "
              "我们可以自顶向下地有效地构造出它.")
          (Li "对于" (&: $M $A) "的每个推导, 都存在"
              (&true $A) "的一个推导. "
              "我们可以自底向上地有效地构造出它.")))
   (P "我们还可以注意到, 一个给定的项可以对应于不止一个证明. "
      "例如, " (Lam $x $x) "可以是" (&impl $A $A)
      "的一个证明, 也可以是"
      (&impl (@impl $A $B) (@impl $A $B))
      "的一个证明. 由编程语言理论Milner [1978] 我们知道, "
      "对于一个(良类型的)项, "
      "总存在一个最一般类型 (most general type), "
      "它对应于给定证明项所证明的最一般的命题. "
      "具体而言, 这意味着我们可以通过用"
      "其他命题实例化其中的模式变量 (如" (&cm $A $B)
      "等), 从最一般的自然演绎得到所有其他的自然演绎, "
      "而不影响该推导的结构.")
   (P "我们也可以通过添加类型信息来消除项的歧义. 例如"
      (Lam (&: $x (&impl $A $A)) $x) "就必定是"
      (&impl (@impl $A $A) (@impl $A $A))
      "的证明. 我们将在以后的某一讲 (也许就在下一讲) "
      "中进一步发展这一想法.")
   (H3. "归约")
   (P "在前一节中, 我们介绍了如何为自然演绎指派证明项. "
      "如果证明就是程序, 那么我们就需要解释证明该如何被执行, "
      "以及一次计算可以返回哪些结果.")
   (P "我们分两步来解释证明的操作性解读. "
      "第一步, 我们引入一个归约判断, 写作"
      (&==>R $M $M^) ", 读作"
      (Q $M "归约至" $M^)
      ". 第二步, 计算则按照一个固定的策略, "
      "通过一系列归约"
      (&==>R $M $M_1 $M_2 $..c)
      ", 直到我们到达一个值, 它就是该计算的结果. "
      "本节我们讨论归约; "
      "归约策略可能会在以后的某一讲中再回过头来讨论.")
   (P "正如在命题逻辑的展开过程中那样, "
      "我们分别讨论每一个联结词, "
      "并小心地确保这些解释彼此独立. "
      "这意味着我们可以考察各种子语言, "
      "并且日后可以扩展我们的逻辑或编程语言, "
      "而不会使本节的结论失效. 此外, "
      "这也极大地简化了对归约规则各种性质的分析.")
   (P "如前所述, 我们把对应于引入规则的证明项看作构造子, "
      "把对应于消去规则的证明项看作析构子. 关键的指导原则是:"
      (Blockquote
       "当一个析构子被作用于一个构造子时, 就产生归约.")
      "事实表明, 这恰恰等同于:"
      (Blockquote
       "当我们把一条消去规则应用于某条引入规则的结果时, "
       "就产生一个证明归约.")
      "因此, 局部证明归约 "
      "(即我们用以说明消去规则局部可靠性的依据) "
      "恰好对应于项的归约.")
   (P (B "合取. ")
      "回顾合取的两个局部归约之一:"
      (let ((A (GIVEN $D:script $A))
            (B (GIVEN $E:script $B)))
        (MB (&==>R (ND (CAR (CONS A B)))
                   (ND A))))
      
      )
   (H2. "验证")
   (H3. "引论")
   (P "验证主义 (verificationist) 的观点在本课程前面已经介绍过, 它主张: "
      "一个逻辑联结词的意义应当由它的引入规则来确定. "
      "从这一意义出发, 我们推导出消去规则, 并检验其可靠性与完备性. 这些"
      (Q "局部") "的检查每次只涉及单个联结词.")
   (P "在这一观点下, 一个由多个逻辑联结词构成的命题, 其意义又是什么呢? "
      "我们说, 一个命题的意义由它的诸多验证所确定 [Martin-Löf, 1983]. "
      "为了与对联结词的解释保持一致, 一个验证因此应当通过引入规则来进行. "
      "然而, 我们同样需要把消去规则考虑在内, "
      "因为它们不可避免地会出现在命题的证明之中.")
   (P "从直觉上来说, 一个验证应当是这样一种证明: 它只分析命题自身的构成成分. "
      "这种对全部可能证明所构成之空间的限制是必要的, 它使得该定义是良基的. "
      "例如, 如果我们允许所有的证明, 那么为了理解" $A
      "的意义, 我们就不得不去理解" (&impl $B $A) "与" $B
      "的意义, 于是整个验证主义进路便岌岌可危, 因为"
      $B "可能是一个包含" $A "的命题. 而这样一来, "
      $A "的意义反过来又依赖于" $A "的意义, 从而造成恶性循环.")
   (P "在本节中, 我们将使验证的结构更加明确. 我们用"
      (&ver $A) "表示判断" (Q $A "有一个验证")
      ". 自然地, 这应当意味着" $A
      "为真, 并且其证据具有某种特殊的形式. "
      "最终我们还将确立其逆命题: 若" $A "为真, 则" $A
      "有一个验证. 验证在证明搜索中也起着有益的作用, 因为"
      (&ver $A) "限制了" $A "的证明可以被如何构造.")
   (P "从证明搜索的角度看, "
      "验证这一概念被称为插入 "
      "(intercalation) [Sieg and Byrnes, 1998]. "
      "这个名称暗示了: 在构造一个推导时, 我们只从下方使用引入规则, "
      "只从上方使用消去规则, 从而向中间靠拢.")
   (P "除了理解命题的意义和刻画一种搜索策略之外, "
      "研究验证还有第三个重要理由: "
      "从程序设计语言的角度看, 它们催生了重要的双向类型检查 "
      "(bidirectional typechecking) 算法 "
      "[Dunfield and Krishnaswami, 2022].")
   (P "实际上, 以上这三者" --
      "验证, 插入, 以及双向定型" --
      "是同一回事!")
   (H3. "验证主义者的验证")
   (P "合取容易理解. " (&conj $A $B)
      "的一个验证应当由" $A "的一个验证和"
      $B "的一个验证组成."
      (MB (&rull $conjI
                 (&ver $A) (&ver $B)
                 (&ver (&conj $A $B))))
      "我们在此沿用引入规则的名称, "
      "因为这条规则与合取为真的引入规则是严格类似的.")
   (P "然而, 推出 (implication) 引入了一个新的假设, "
      "该假设并非由某条引入规则显式地证成, "
      "而仅仅是一个新的标签. 例如, 在如下证明中"
      (MB (ND (LAM $u `(conj ,$A ,$B)
                   (CAR (VAR $u)))))
      "合取" (&conj $A $B) "并不由某个引入所澄清.")
   (P "早先对证明搜索策略的非形式化讨论, "
      "即自底向上使用引入规则, 自顶向下使用消去规则, 已经包含了答案. "
      "我们引入第二个判断" (&use $A)
      ", 其含义为" (Q $A "可以被使用")
      ". 当" (&true $A) "是一个假设, 或者" $A
      "是通过消去规则从某个假设推导出来的时候, "
      (&use $A) "应当成立. "
      "我们的局部可靠性论证提供了一些证据, "
      "表明我们不会以这种方式推导出任何错误的结论.")
   (P "现在我们依次考察各个联结词, "
      "定义它们的验证 (verification) 和使用 (use).")
   (P (B "合取. ")
      "总结上述的讨论, 我们就得到:"
      (MB (split16
           (&rull $conjI
                  (&ver $A) (&ver $B)
                  (&ver (&conj $A $B)))
           (&rull $conjE1
                  (&use (&conj $A $B))
                  (&use $A))
           (&rull $conjE2
                  (&use (&conj $A $B))
                  (&use $B))))
      "第一条/左消去规则可以读作: "
      (Q "如果我们可以使用" (&conj $A $B)
         ", 那么我们可以使用" $A)
      ", 右消去规则与之类似. "
      "验证与使用中箭头的方向, "
      "恰好与我们最终应用这些证明规则的方向相吻合. "
      "带有全部验证的" $conjI
      "规则是朝顶部方向应用的: 对" (&conj $A $B)
      "的一个验证" (&ver (&conj $A $B))
      ", 会继续寻找" $A "的一个验证" (&ver $A)
      "以及" $B "的一个验证" (&ver $B)
      ". 与之相反, 带有全部使用的消去规则"
      $conjE1 "是朝底部方向应用的: 如果我们拥有使用"
      (&conj $A $B) "的许可" (&use (&conj $A $B))
      ", 那么我们也拥有使用" $A
      "的许可" (&use $A) ".")
   (P (B "推出. ")
      "引入规则会创造一个新的假设, "
      "这我们可以在证明中使用. 因此, "
      "假设具有判断" (&use $A) ":"
      (MB (&rull (&implI $u)
                 (walk (assume $u (&use $A))
                       $..v
                       (&ver $B))
                 (&ver (&impl $A $B)))))
   (P "为了使用一个推出" (&impl $A $B)
      ", 我们首先要求" $A "的一个验证. "
      "仅是要求" $A "可以使用太弱了, "
      "这可以从尝试证明"
      (&ver (&impl (@impl (@impl $A $A) $B) $B))
      "的过程中看出来 (见第3节). "
      "这一点也应当从以下事实中看得很清楚, 我们并没有从"
      $A "中消去一个联结词."
      (MB (&rull $implE
                 (&use (&impl $A $B))
                 (&ver $A)
                 (&use $B)))
      "由于推出的方向性, 验证与使用在" (&implI $u)
      "和" $implE "中相遇. 对" (&impl $A $B) "的一个验证"
      (&ver (&impl $A $B)) ", 由" $B "的一个验证" (&ver $B)
      "构成, 该验证拥有使用额外假设" $A "的许可" (&use $A)
      ". 对" (&impl $A $B) "的一个使用" (&use (&impl $A $B))
      "给予了使用" (&use $B)
      "的许可, 但前提是先发起一个验证"
      (&ver $A) "来证实" $A "确实成立.")
   (P (B "析取. ")
      "析取的验证立即由其引入规则得到."
      (MB (split16
           (&rull $disjI1
                  (&ver $A)
                  (&ver (&disj $A $B)))
           (&rull $disjI2
                  (&ver $B)
                  (&ver (&disj $A $B))))))
   (P "析取在分情形证明中被使用, 即" (&disjE $u $w)
      ". 这条规则引入两个新的假设, "
      "每个假设都可以在相应的子证明中使用. "
      "每当我们建立一个假言判断时, "
      "我们都是在试图找到结论的一个验证, "
      "其中可能会用到假设. 因此"
      (&disjE $u $w)
      "的结论应当是一个验证."
      
      )
   (P (B "truth. ")
      "truth仅有的验证规则是平凡的."
      (MB (&rull $truthI
                 (&ver $truth)))
      "假设" (&use $truth) "无法被使用, 因为"
      $truth "没有消去规则.")
   (P (B "falsehood. ")
      "falsehood没有验证, 因为我们没有它的引入规则. "
      "我们可以使用falsehood (它表示当前假设之间存在矛盾) 来验证任意结论. "
      "这是析取的零元情形."
      (MB (&rull $falsehoodE
                 (&use $falsehood)
                 (&ver $C)))
      "有人可能会认为, 使用" $falsehood
      "的许可应当给予我们使用任意其他" $C
      "的许可. 但" $falsehoodE
      "规则对此加以限制, 使得" (&use $falsehood)
      "只能用于证明我们实际想要验证的那个"
      $C ", 正如" (&disjE $u $w) "的结论"
      (&ver $C) "那样.")
   (P (B "命题变元. ")
      "我们如何为像" $A "这样的模式变元 "
      "(schematic variable) 构造一个验证? "
      "我们无法拆解" $A
      "的结构, 因为它根本没有结构, "
      "所以只有当我们已经知道" $A
      "为真时才能继续. "
      "这一知识只能来自某个假设, "
      "因此我们有一条规则, "
      "允许我们利用对命题变元的使用来构造一个验证."
      (MB (&rull $duarr*
                 (&use $A)
                 (&ver $A)))
      "我们在这里给规则加上标注, 以提醒自己"
      $A "必须是一个命题变元, 而不是任意命题. "
      "这条规则具有特殊的地位, 因为它表示的是判断的转换, "
      "而不与某个特定的联结词绑定. "
      "我们称之为判断性规则 (judgmental rule), "
      "以区别于刻画各联结词的通常的引入规则和消去规则.")
   (P "这也是我们第一次限制一条规则只能应用于模式变元. "
      "在课堂上我们没有明确指出这一点" --
      "事实上, 即便" $A "可能具有某种命题结构, "
      "这条规则也不会让你推导出任何不为真的东西. "
      "但人们可能会质疑, 在那种情况下它是否仍然算作"
      $A "的一个验证, 因为我们并没有"
      "通过引入规则尽最大可能地拆解它的结构.")
   (P (B "全局可靠性. ")
      "局部可靠性是每个联结词的内在性质, 它断言: "
      "在给定引入规则的前提下, 该联结词的消去规则不会过强. "
      "全局可靠性则是它在整个推理规则系统层面上的对应物. "
      "它说的是: 如果任意命题" $A
      "有一个验证, 那么我们使用" $A
      "时不会获得任何额外的信息. "
      "也就是说, 对于任意命题"
      $A "和" $C ":"
      (Blockquote
       "如果" (&ver $A) "且"
       (walk (&use $A) $..v (&ver $C))
       ", 那么" (&ver $C) ".")
      "我们希望用替换原理来证明这一点, "
      "但问题在于判断" (&ver $A) "与" (&use $A)
      "并不匹配. 最终, 局部可靠性的论证"
      "将帮助我们在本课程后面讲到相继式演算"
      "时完成这一证明.")
   (P (B "全局完备性. ")
      "局部完备性同样是每个联结词的内在性质. "
      "它断言: 相对于引入规则, 消去规则不会过弱. "
      "全局完备性是它在整个推理规则系统上的对应. "
      "它说的是: 如果我们可以使用" $A
      ", 那么就能由此构造出" $A
      "的一个验证. 也就是说, 对任意命题" $A ":"
      (Blockquote
       (walk (&use $A) $..v (&ver $A)))
      "全局完备性可以相当直接地由局部完备性通过对"
      $A "的结构归纳得到. 注意, "
      "为了能清晰地陈述全局完备性的目标, "
      "区分验证判断" (&ver $A) "与使用判断"
      (&use $A) "是何等关键.")
   (P "全局可靠性和全局完备性是整个演绎系统的性质. "
      "它们的证明必须在数学元语言中进行, "
      "这使它们与我们迄今为止在自然演绎内部完成的形式证明有所不同. "
      "当然, 我们也希望这些证明是正确的, "
      "这意味着它们应当遵循我们目前为止所阐述的有效推理原则.")
   (P "我们还希望有另外两条性质, "
      "它们将真, 验证与使用联系起来. "
      "第一条是: 如果" $A "有一个验证, 或者"
      $A "可以被使用, 那么" $A
      "为真. 这一点相当显然, "
      "因为我们只是把引入规则和消去规则特化了而已, "
      "唯一的例外是判断规则" $duarr
      ". 但在把验证和使用都解释为真的情况下, "
      "这条推理就变得冗余了.")
   (P "困难得多的是另一条性质: 如果"
      $A "为真, 那么" $A "有一个验证. "
      "由于我们是通过验证来为联结词的意义提供依据的, "
      "这条性质一旦不成立, "
      "对验证主义纲领 (verificationist program) "
      "将是毁灭性的打击. 幸运的是, 它确实成立, "
      "并且可以通过给出一个证明规范化 "
      "(proof normalization) 过程来证明: "
      "该过程接受任意一个" (&true $A)
      "的证明, 并构造出" $A "的一个验证.")
   (P "所有这些性质共同表明, "
      "我们的规则无论在局部还是全局上都构造得当. "
      "大量其他逻辑系统的经验表明, 这并非孤立现象: "
      "我们不仅可以运用验证主义观点为构造性逻辑"
      "给出一套融贯的规则, 也可以为经典逻辑, "
      "时序逻辑, 空间逻辑, 模态逻辑以及"
      "计算机科学中许多其他有意义的逻辑做到这一点. "
      "综合来看, 这些都构成了强有力的证据, "
      "表明将判断与命题分离, "
      "并在定义逻辑联结词时采用验证主义观点, "
      "确实是逻辑的一个恰当而有用的基础.")
   (P "最后, 请注意验证如何通过"
      "缩小证明搜索空间来指导证明搜索. "
      "箭头的方向指明了在证明搜索中判断应当朝哪个方向展开. "
      "验证" (&ver $A)
      "需要通过应用其相应的引入规则向上验证. "
      "使用许可" (&use $A)
      "则可以通过应用其相应的消去规则向下使用. "
      "验证与使用在判断规则" $duarr "处相遇. 事实上, "
      "如果仔细检查我们迄今为止进行过的演绎示例, "
      "你会发现它们最终都遵循了验证与使用所规定的"
      "证明搜索顺序 (唯一的例外是我们在"
      (&impl $A (@impl $B $B))
      "的证明中为演示局部归约而构造的那个). "
      "到目前为止, 证明搜索中需要我们发挥创造力的地方"
      "变得系统化了, 这要归功于区分" $A
      "是需要被验证, 还是可以被假定成立.")
   (H3. "一个反例")
   (P "本节说明如果我们没有正确地定义验证这一概念, "
      "事情会如何出错.")
   (P "如果" $implE "消去规则修改了第二个前提, "
      "选择了使用" (&use $A)
      "而非验证" (&ver $A) ":"
      (MB (&rull $implE?
                 (&use (&impl $A $B))
                 (&use $A)
                 (&use $B)))
      "那么"
      (&ver (&impl (@impl (@impl $A $A) $B) $B))
      "的验证就会卡住:"
      (MB (&rull
           (&implI $u)
           (&rull
            $duarr
            (&rull
             $implE?
             (assume
              $u (&use (&impl (@impl $A $A) $B)))
             (&use (&impl $A $A))
             (&use $B))
            (&ver $B))
           (&ver (&impl (@impl (@impl $A $A) $B) $B))))
      "因为我们没法根据我们仅有的假设提取出"
      (&use (&impl $A $A))
      ". 与之相对的是, 以下是正确的验证:"
      (MB (&rull
           (&implI $u)
           (&rull
            $duarr
            (&rull
             $implE
             (assume
              $u (&use (&impl (@impl $A $A) $B)))
             (&rull
              (&implI $w)
              (&rull
               $duarr
               (assume $w (&use $A))
               (&ver $A))
              (&ver (&impl $A $A)))
             (&use $B))
            (&ver $B))
           (&ver (&impl (@impl (@impl $A $A) $B) $B)))))
   (H3. "重访证明项")
   (P "任何验证都是一个证明. 这一点很容易看出, "
      "因为我们可以遍历一个验证, 把其中的"
      (&ver $A) "和" (&use $A) "都替换为"
      (&true $A) ", 从而得到一个证明. "
      "所需的极少的改动是把规则"
      (MB (&rull $duarr
                 (&use $A)
                 (&ver $A)))
      "直接变成" (&true $A)
      ", 不然的话该规则的前提和结论将完全相同.")
   (P "这些观察表明, 我们不必为证明项设计新的记法, "
      "只需复用它们, 并区分出那些构成验证的证明项即可. "
      "事实上, 我们只需用通常的证明项来标注规则, "
      "就能得到一个系统, 可以写成" (&ver (&: $M $A))
      " (" $M "是" $A "的一个验证) 和"
      (&use (&: $M $A)) " (" $M
      "是使用" $A "的一个依据).")
   (P "在编程语言中, 流行的是一种略有不同的记法, "
      "因此我们在这里引入它. 我们记"
      (MB (set-attr*
           (&Table
            ((Check $M $A)
             (: $M "&nbsp;checks against&nbsp;" $A))
            ((Infer $M $A)
             (: $M "&nbsp;synthesizes&nbsp;" $A)))
           'columnalign "left"))
      "你应当建立这样一种直觉 (尚待检验): 判断"
      (Check $M $A) "体现了一个检查项"
      $M "是否具有类型" $A
      "的算法. 与之相对, 判断"
      (Infer $M $A)
      "体现了一个算法, 它在给定"
      $M "时能够综合出一个" $A
      " (当然, 前提是该项确实是良类型的).")
   (P "此外, 由于我们保留了证明项, 命题, "
      "乃至推理规则本身不变, "
      "只是限制了它们的用法, 所以"
      (Check $M $A) "和" (Infer $M $A)
      "都可以推出" (&: $M $A)
      "这一事实应当是显而易见的.")
   (P "下面我们用证明项重写验证的规则, 并检验这一直觉.")
   (P (B "合取. ")
      "照例我们从合取开始."
      (MB (&rull $conjI
                 (Check $M $A)
                 (Check $N $B)
                 (Check (tupa0 $M $N) (&conj $A $B))))
      "设想我们的任务是检查"
      (Check (tupa0 $M $N) (&conj $A $B))
      "是否成立. 我们把这个任务归约为检查"
      $M "是否对照" $A "通过检查, 以及"
      $N "是否对照" $B "通过检查. 幸运的是, "
      "我们拥有提出这些问题所需的全部信息, "
      "推导的构造得以继续进行.")
   (P "反过来, 假设要求我们为" (&fst $M)
      "综合一个类型, 即:"
      (MB (Infer (&fst $M) $?))
      "如果我们能询问" $M
      "所综合出的类型, 就能完成这一任务. 由于"
      $fst "试图取出一个序对的第一个分量, "
      $M "最好能综合出一个合取 "
      "(等于积类型) 以使用" $conjE1 "规则."
      (MB (&rull $conjE1
                 (Infer $M (&conj $A $B))
                 (Infer (&fst $M) $?)))
      "现在我们可以通过取出前提中的"
      "第一个合取分量来填上" $? "."
      (MB (&rull $conjE1
                 (Infer $M (&conj $A $B))
                 (Infer (&fst $M) $A)))
      "对称的推理引出规则"
      (MB (&rull $conjE2
                 (Infer $M (&conj $A $B))
                 (Infer (&snd $M) $B))))
   (P (B "推出. ")
      "推出稍微有点更加复杂了. "
      "引入规则创建了一个新的假设, "
      "这是我们可以" (Em "使用")
      "的东西, 所以说它是合成一个类型."
      (MB (&rull
           (&implI $x)
           (walk
            (assume $x (Infer $x $A))
            $..v
            (Check $M $B))
           (Check (Lam $x $M)
                  (&impl $A $B))))
      "以这种方式进行类型检查make sense吗? "
      "是的! We are given " (Lam $x $M)
      " to check against " (&impl $A $B)
      ". 这意味着我们知道" $A
      ", 于是" $x (Em "合成") "类型" $A
      "是合理的. 而且, check " $M
      " against " $B "也是合理的, "
      "因为我们二者皆知.")
   (P "至于消去规则:"
      (MB (&rull $implE
                 (Infer $M (&impl $A $B))
                 (Check $N $A)
                 (Infer (App $M $N) $B)))
      "开始时, 给定了" (App $M $N)
      ", 我们要合成" $B ". 既然我们知道" $M
      ", 询问" $M "所合成的类型是可以的. "
      "在构造推导的这个节点, 它看起来像是:"
      (MB (&rull $implE
                 (Infer $M $?)
                 (Check $N $?)
                 (Infer (App $M $N) $B)))
      "{译注: 原文写的是"
      (Infer (App $M $N) $?)
      ", 个人感觉是笔误.} 为"
      $M "合成一个类型要么失败, "
      "要么它会给出一个不是推出 "
      "(等价于函数类型) 的东西 "
      "(此时我们还是失败了), "
      "要么它会给我们一个推出."
      (MB (&rull $implE
                 (Infer $M (&impl $A $B))
                 (Check $N $?)
                 (Infer (App $M $N) $B)))
      "但是到了这个阶段我们知道了" $A
      ", 所以我们可以检查" $A
      ", 我们当然也知道" $B
      ", 这是由" (App $M $N)
      "合成的类型."
      (MB (&rull $implE
                 (Infer $M (&impl $A $B))
                 (Check $N $A)
                 (Infer (App $M $N) $B)))
      "因此, 一切都能推导出来, "
      "取决于我们如何将规则视为证明构造的算法.")
   (P (B "析取. ")
      "现在我们走得快一点, 只贴出结果, "
      "让读者自行检查规则是否遵循我们的算法解释. "
      "首先是检查"
      (MB (split16
           (&rull
            $disjI1
            (Check $M $A)
            (Check (&inl $M) (&disj $A $B)))
           (&rull
            $disjI2
            (Check $N $B)
            (Check (&inr $N) (&disj $A $B)))))
      "{译注: 原文这里似乎存在笔误.} "
      "然后是合成规则"
      (MB (&rull
           (&disjE $u $w)
           (Infer $M (&disj $A $B))
           (walk
            (assume $u (Infer $u $A))
            $..v
            (Check $N $C))
           (walk
            (assume $w (Infer $w $B))
            $..v
            (Check $P $C))
           (Check
            (&case $M $u $N $w $P) $C))))
   (P (B "falsehood. ")
      "这里只有一条规则, 作为析取消去的零元版本."
      (MB (&rull
           $falsehoodE
           (Infer $M $falsehood)
           (Check (&abort $M) $C))))
   (P (B "truth. ")
      "对称地, truth仅有一条检查规则."
      (MB (&rull
           $truthI
           (Check $unit $truth))))
   (P (B "判断性规则. ")
      "这里仅有一条规则操纵判断, 即"
      (MB (&rull
           $duarr
           (&use $A)
           (&ver $A)))
      "这条规则并不实际改变证明项, "
      "但是这里仍然存在有趣的事情. "
      "现在开始, 根据结论, 我们想要让"
      $M " against " $A "."
      (MB (&rull
           $duarr
           (Infer $M $?)
           (Check $M $A)))
      "既然我们知道" $M
      ", 那么在前提了要求"
      $M "的某个类型的合成是合理的. "
      "于是, 我们需要将合成出来的东西与"
      $A "进行比较."
      (MB (&rull
           $duarr
           (Infer $M $A^)
           (&= $A^ $A)
           (Check $M $A)))
      "这里的" (&= $A^ $A)
      "不过就是两个命题的通常相等. "
      "如果我们想要扩展我们的语言以允许子定型, "
      "那么这就是我们需要改变的地方, 检查"
      $A^ "是" $A "的一个子类型.")
   (P "不过在下一节我们将看到, "
      "这里存在着限制 (caveat).")
   (H3. "规范演绎")
   (P "我们称一个演绎是规范的, "
      "如果不存在一个子演绎屈服于局部归约. "
      "换言之, 引入后直接跟着消去的话直接引入就好了.")
   (P "我们可以检视所有可能的归约, "
      "然后我们意识到所有的验证都是规范的. "
      "让我们来看一个实际的推导可以被归约的例子:"
      (MB (ND (CAR
               (CONS
                (GIVEN $D:script $A)
                (GIVEN $E:script $B)))))
      "以方向对于规则进行注解:"
      (MB (&rull
           $conjE1
           (&rull
            $conjI
            (label $D:script (&ver $A))
            (label $E:script (&ver $B))
            (&? (&conj $A $B)))
           (&use $A)))
      "我们看到这里存在冲突: "
      "引入规则强制" (&ver (&conj $A $B))
      ", 而消去规则强制" (&use (&conj $A $B))
      ". 问题在于我们没有以下规则:"
      (MB (&rull
           $udarr?
           (&ver $A)
           (&use $A)))
      "因为这种规则连带着" $duarr
      "会导致我们可以自由上下, "
      "那么就会让我们陷入任何证明都允许的境地, "
      "而不仅仅是验证.")
   (P "我们也看到, 至关重要的子公式性质 "
      "(subformula property) 在这里失效了, 因为"
      (&ver $A) "的证明绕道经过了" (&conj $A $B)
      ", 而" (&conj $A $B)
      "既不是结论的子公式, "
      "也不是任一前提的子公式.")
   (P "事实证明, 我们并没有足够的归约来保证其逆命题, 即"
      (Q "每个不能被归约的证明都是一个验证")
      ". 我们可能会在以后的讲座中回到这一点.")
   (H3. "验证的计数")
   (P "回忆一下, 在验证主义的观点下, "
      "命题的意义由它的验证决定.")
   (P "首先, 我们观察到" $falsehood
      "没有引入规则, 因此" $falsehood
      "没有验证. 换言之, 并非每个命题都有一个验证. "
      "如果我们假设全局可靠性 (尚待证明), "
      "那么这就推出了该逻辑的一致性.")
   (P "作为第二个例子, 对于一个命题变元" $A ", "
      (&impl $A $A) "有多少个验证? "
      "涂画一分钟就会告诉你只可能有一个, 即:"
      (MB (&rull
           (&implI $u)
           (&rull
            $duarr
            (assume $u (&use $A))
            (&ver $A))
           (&ver (&impl $A $A))))
      "这也意味着恰好有一个类型为" (&impl $A $A)
      "的规范项 (normal term):"
      (MB (Check (Lam $u $u) (&impl $A $A)))
      "类似地, 正如我们在讲座中检查过的, "
      (&impl $A (@impl $A $A))
      "恰好有两个验证, "
      "因此也只有两个规范证明项:"
      (MB (Lam $u (Lam $w $u)))
      (MB (Lam $u (Lam $w $w)))
      "再进一步, 我们看到类型为"
      (&impl (@impl $A $A) (@impl $A $A))
      "的规范证明与自然数之间存在双射:"
      (eqn*
       ($zero $= (Lam $s (Lam $z $z)))
       ($one $= (Lam $s (Lam $z (app $s $z))))
       ($two $= (Lam $s (Lam $z (app* $s $s $z))))
       ($ $..v $))
      "{译注: 原文存在笔误, 写反了, 例如将" $zero
      "写成了" (Lam $z (Lam $s $z)) ".}")
   (H3 "参考文献")
   (Ul (Li "Jana Dunfield and Neel Krishnaswami. "
           "Bidirectional typing. "
           "ACM Computing Surveys, 98 (5):1–38, 2022.")
       (Li "Per Martin-L&ouml;f. "
           "On the meanings of the logical constants and "
           "the justifications of the logical laws. "
           "Notes for three lectures given in Siena, Italy. "
           "Published in Nordic Journal of Philosophical Logic, "
           "1(1):11-60, 1996, April 1983.")
       (Li "Wilfried Sieg and John Byrnes. "
           "Normal natural deduction proofs (in classical logic). "
           "Studia Logica, 60(1):67–106, January 1998."))
   (H2 "Rec 2: 验证和证明项")
   (H2. "规则作为算法")
   (H3. "引论")
   (P "到目前为止, 我们主要使用推理规则来定义逻辑中的基本概念, "
      "例如(直觉主义)truth " (&true $A)
      "的概念或验证" (&ver $A)
      "的概念. 推理规则还有另一个非常重要的作用, "
      "即在非常高的抽象层次上描述算法. 事实上, "
      "将推理规则解释为定义某些算法的方式不止一种, "
      "我们将在课程后续部分进一步研究这一点. "
      "其中一种特定的方式是将规则视为描述如何自底向上地构造推导.")
   (P "这一观点的一个重要应用是双向类型检查, "
      "它以一种完全有原则的方式从验证的概念中自然产生. "
      "但它究竟如何与类型检查的算法联系起来呢? "
      "这就是今天这节课的主题. 不过, "
      "让我们先来看看我们的基本判断, "
      "并确定可以围绕它们提出哪些问题."
      (Ul (Li (&: $M $A) ", 其中" $A
              "已给定. 这是" (Em "定理证明")
              ". 换言之, 我们需要找到"
              (MB (∀ $A (&disj (@∃ $M (&: $M $A))
                               (&neg (@∃ $M (&: $M $A))))))
              "的一个构造性证明. 这里, 我们将判断" (&: $M $A)
              "实际上当作我们数学元语言中的一个命题来使用, "
              "在这个元语言中我们讨论判断的各种性质, "
              "例如局部可靠性或完备性. "
              "在经典数学中, 这个陈述是平凡的; "
              "而在直觉主义数学中, 一个证明需要包含一个算法, "
              "该算法能判定任意命题" $A
              "是否有证明 (若有则返回该证明), "
              "或者是否不存在这样的证明 (若不存在则给出相应的证据). "
              "一个提取出的函数可能具有如下类型:"
              (CodeB "decide_true : prop -> term option")
              "其中" (Code "prop") "是命题的类型, "
              (Code "term") "是证明项的类型. "
              "我们使用类型" (&option $tau)
              "来对于表示" $A "的证明的" $M
              "返回" (Code "SOME(M)")
              ", 而若不存在这样的证明则为" (Code "NONE")
              ". 回忆一下, 在SML之中, 我们定义"
              (Code "datatype 'a option = NONE | SOME of 'a")
              ".")
          (Li (&: $M $A) ", 其中" $M "和" $A
              "已给定. 这是" (Em "证明检查")
              ". 换言之, 我们需要找到"
              (MB (∀ $M (∀ $A (&disj (@: $M $A)
                                     (&neg (@: $M $A))))))
              "的一个构造性证明. "
              "对应于这样一个构造性证明的函数或许具有类型"
              (CodeB "type_check : term -> prop -> bool")
              "这里我们想象如果" (&: $M $A)
              "就返回" (Code "true") ", 否则的话就返回"
              (Code "false") ". 类型" (Code "bool")
              "只是作为具有两个可能值的类型顶替, "
              "这就是一种方便的选择而言, "
              "正如我们对于定理证明问题使用option类型.")
          (Li (&: $M $A) ", 其中" $M "已给定. 这是"
              (Em "类型推导") ". 换言之, 我们需要找到"
              (MB (∀ $M (&disj (@∃ $A (&: $M $A))
                               (&neg (@∃ $A (&: $M $A))))))
              "一个被提取的函数可能具有类型"
              (CodeB "type_infer : term -> prop option")
              "其要么就给定项对于某个命题" $A
              " (这里视为类型) 返回" (Code "SOME(A)")
              ", 要么如果没有命题" $A "能够满足"
              (&: $M $A) "就返回" (Code "NONE") ".")))
   (P "对于所有这些例子, 元理论性质的证明都是相当困难的. "
      "对于判断" (&: $M $A) "拥有推理规则无疑是重要的, "
      "但这并不能立即给出这样的算法.")
   (H3. "双向定型的一个算法")
   (MB (set-attr*
        (&Table
         ($ (&rull
             $duarr*
             (Infer $M $P^)
             (&= $P^ $P)
             (Check $M $P)) $)
         ((&rull
           $conjI
           (Check $M $A)
           (Check $N $B)
           (Check (tupa0 $M $N) (&conj $A $B)))
          $ (split8
             (&rull
              $conjE1
              (Infer $M (&conj $A $B))
              (Infer (&fst $M) $A))
             (&rull
              $conjE2
              (Infer $M (&conj $A $B))
              (Infer (&snd $M) $B))))
         ((&rull
           (&implI $x)
           (walk
            (assume $x (Infer $x $A))
            $..v
            (Check $M $B))
           (Check (Lam $x $M)
                  (&impl $A $B)))
          $ (&rull
             $implE
             (Infer $M (&impl $A $B))
             (Check $N $A)
             (Infer (App $M $N) $B)))
         ((split8
           (&rull
            $disjI1
            (Check $M $A)
            (Check (&inl $M) (&disj $A $B)))
           (&rull
            $disjI2
            (Check $N $B)
            (Check (&inr $N) (&disj $A $B))))
          $ (&rull
             (&disjE $u $w)
             (Infer $M (&disj $A $B))
             (walk
              (assume $u (Infer $u $A))
              $..v
              (Check $N $C))
             (walk
              (assume $w (Infer $w $B))
              $..v
              (Check $P $C))
             (Check
              (&case $M $u $N $w $P) $C)))
         ((&rull $truthI
                 (Check $unit $truth))
          $ (: "(没有" $truthE "规则)"))
         ((: "(没有" $falsehoodI "规则)")
          $ (&rull
             $falsehoodE
             (Infer $M $falsehood)
             (Check (&abort $M) $C))))
        'columnalign "right center left"
        'rowspacing "6ex"))
   (P "双向定型规则具有特定的目标导向形式, "
      "这允许我们算法性地阅读它们. "
      "请参考图1以阅读这些规则.")
   (P "我们看到存在两种断言: " (Check $M $A) "和"
      (Infer $M $A) ". 记号暗示了其具有以下解释:"
      (Ol (Li (Check $M $A) ": " $M "和" $A
              "均已给定, 我们相对于类型" $A
              (Em "检查") $M ". 这是一种方向.")
          (Li (Infer $M $A) ": 只有" $M
              "给定, 我们合成一个类型" $A
              " (如果这样的类型存在的话). "
              "这是另一种方向."))
      "注意到我们在类型和命题的概念之间自由穿梭, "
      "鉴于我们已然知道它们相互对应.")
   (P "这种对于判断的解释是否正确将会"
      "随着将判断规则转换为实现的过程"
      "自然而然浮出水面.")
   (P "对于这样的解释, 我们将试图构造"
      "下列陈述的构造性证明的计算性解释."
      (Ol (Li (∀ $M (∀ $A (&disj (@Check $M $A)
                                 (&neg (@Check $M $A))))) ";")
          (Li (∀ $M (&disj (@∃ $A (Infer $M $A))
                           (&neg (@∃ $A (Infer $M $A))))) "."))
      "实际上这些对于我们的目的而言还不足够, 但相当接近了. "
      "我们将会在未来的讲座里回到这个地方.")
   (P "由此我们可以抽取出两个函数:"
      (CodeB "check : term -> prop -> bool
synth : term -> prop option")
      "我们将其直接写下, 对于规则进行解释, "
      "而非编写(元理论的)证明.")
   (P "作为一种一般性的开发方法论, "
      "我发现最好先让一个片段运转正常, 然后对其进行扩展. "
      "这里的话自然的方式是逐联结词划分, "
      "而且这尤其适合于当前的情况, "
      "因为我们是独立构造每个联结词的引入和消去规则的.")
   (P (B "合取. ")
      "让我们首先定义合取的命题与项的数据类型."
      (CodeB "datatype prop =
         And of prop * prop
datatype term =
         Pair of term * term (* &lt;M,N> *)
       | Fst of term (* fst M *)
       | Snd of term (* snd M *)")
      "这里只有一条规则用于检查序对, "
      "还有对于每种投影都有一条规则用于合成其类型."
      (MB (&rull $conjI
                 (Check $M $A)
                 (Check $N $B)
                 (Check (tupa0 $M $N) (&conj $A $B))))
      (MB (split16
           (&rull $conjE1
                  (Infer $M (&conj $A $B))
                  (Infer (&fst $M) $A))
           (&rull $conjE2
                  (Infer $M (&conj $A $B))
                  (Infer (&snd $M) $B))))
      "这些可以直接转化为以下的代码片段."
      (CodeB "(* check : term -> prop -> bool *)
(* synth : term -> prop option *)
fun check (Pair(M,N)) (And(A,B)) = check M A andalso check N B
  | check M A = false

and synth (Fst(M)) =
    (case synth M
      of SOME(And(A,B)) => SOME(A)
       | _ => NONE)
  | synth (Snd(M)) =
    (case synth M
      of SOME(And(A,B)) => SOME(B)
       | _ => NONE)
  | synth M = NONE")
      "在代码中, 我们利用了ML中模式匹配按顺序进行这一特点. "
      "例如, 只要第一个参数不是序对, 或者第二个参数不是合取, "
      "或者两者都不是, 就会进入" (Code "check M A")
      "这一分支. 类似地, 在当前的语言片段中, "
      "我们只能为第一投影和第二投影综合出类型.")
   (P "我们目前还无法实际运行它, "
      "因为还没有任何基本情形, 比如"
      (Code "prop") "的定义中就没有. "
      "我们先来解决这个问题, "
      "以便尝试一个简单的例子.")
   (P (B "truth. ")
      "这里只有一条引入规则, 没有消去规则."
      (MB (&rull $truthI
                 (Check $unit $truth)))
      "这意味着我们只需添加一种新的命题" (Code "True")
      ", 以及一种新的项" (Code "Unit")
      ", 还有" (Code "check") "函数中的一个分支."
      (CodeB "(* check : term -> prop -> bool *)
(* synth : term -> prop option *)
fun check (Pair(M,N)) (And(A,B)) = check M A andalso check N B
  | check (Unit) (True) = true
  | check M A = false

and synth (Fst(M)) =
    (case synth M
      of SOME(And(A,B)) => SOME(A)
       | _ => NONE)
  | synth (Snd(M)) =
    (case synth M
      of SOME(And(A,B)) => SOME(B)
       | _ => NONE)
  | synth M = NONE"))
   (P "现在我们可以问"
      (Check (tupa0 $unit $unit)
             (&conj $truth $truth))
      ", 当然如此. 我们也该有负面例子, "
      "以避免总是成功的类型检查器也能通过我们的测试. "
      "这里, 我们希望检查"
      (&neg (@Check $unit (&conj $truth $truth)))
      ". 我们作以下安排."
      (CodeB "fun assert true = ()
  | assert false = raise Fail &quot;assert&quot;
fun deny true = raise Fail &quot;deny&quot;
  | deny false = ()

val () = assert (check (Pair(Unit,Unit)) (And(True,True)))
val () = deny (check Unit (And(True,True)))")
      "幸运的是, 的确通过了!")
   (P (B "从合成到验证的桥梁. ") "规则"
      (MB (&rull
           $duarr*
           (Infer $M $P^)
           (&= $P^ $P)
           (Check $M $P)))
      "提供了从合成到验证的桥梁, 其中我们将" $P
      "限制为一个命题变量, "
      "而不是一个任意的命题. "
      "为了刻画这一点, 我们需要在我们的句法中加入变量, "
      "以及一个对照变量进行检查的情形, "
      "我们通过变量的名字 (作为一个字符串) 来识别它们. "
      "项的语言在这里没有改变, 合成函数也没有改变."
      (CodeB "datatype prop =
         And of prop * prop   (* A /\\ B *)
       | True                 (* T *)
       | Var of string        (* P *)

datatype term =
         Pair of term * term  (* &lt;M,N> *)
       | Fst of term          (* fst M *)
       | Snd of term          (* snd M *)
       | Unit                 (* &lt;> *)

(* check : term -> prop -> bool *)
(* synth : term -> prop option *)
fun check (Pair(M,N)) (And(A,B)) = check M A andalso check N B
  | check (Unit) (True) = true
  | check M (Var(P)) =
    (case synth M
      of SOME(Var(P')) => P' = P
       | _ => false)
  | check M A = false

and synth (Fst(M)) =
    (case synth M
      of SOME(And(A,B)) => SOME(A)
       | _ => NONE)
  | synth (Snd(M)) =
    (case synth M
      of SOME(And(A,B)) => SOME(B)
       | _ => NONE)
  | synth M = NONE"))
   (H3. "推出")
   (P "现在我们来到一个有些令人费解的部分. "
      "推出引入的证明项是" $lambda
      "抽象, 它引入一个新的假设."
      (MB (split16
           (&rull
            (&implI $x)
            (walk
             (assume $x (Infer $x $A))
             $..v
             (Check $M $B))
            (Check (Lam $x $M)
                   (&impl $A $B)))
           (&rull
            $implE
            (Infer $M (&impl $A $B))
            (Check $N $A)
            (Infer (App $M $N) $B))))
      "问题是, 我们如何表示新变量" $x
      "及其作用域 (即项" $M ")? 此外, "
      "我们如何表示被引入推导中的假设"
      (Infer $x $A) "?")
   (P "关键的想法是把" $lambda
      "构造子的作用域表示为ML中的一个函数, "
      "这一想法被称为高阶抽象句法 "
      "(higher-order abstract syntax). "
      "一般地, 每当一个新变量 "
      "(= 新假设) 被引入一个推导时, "
      "我们就用一个ML函数来表示这个作用域. "
      "这也意味着绑定变量" $x
      "由一个同名的ML变量表示. 应用" (App $M $N)
      "更简单, 因为其中不涉及绑定或作用域."
      (CodeB "datatype prop =
         And of prop * prop
       | Imp of prop * prop
       | True
       | Var of string

datatype term =
         Pair of term * term  (* &lt;M,N> *)
       | Fst of term          (* fst M *)
       | Snd of term          (* snd M *)
       | Lam of term -> term  (* \\x. M *)
       | App of term * term   (* M N *)
       | Unit                 (* &lt;> *)")
      "注意到构造子的类型"
      (Code "Lam : (term -> term) -> term")
      ". 这不太可能令你感到熟悉, "
      "所以让我们浏览一些例子, "
      "以晓得我们对此表示有何期望."
      (MB (set-attr*
           (&Table
            ("黑板" (: "类型" (Ms "term") "的ML值"))
            ((Lam $x $x)
             (Ms "Lam(fn x => x)"))
            ((Lam $x (Lam $y $x))
             (Ms "Lam(fn x => Lam(fn y => x))"))
            ((Lam $x (tupa0 (&snd $x) (&fst $x)))
             (Ms "Lam(fn x => Pair(Snd(x),Fst(x)))"))
            ((Lam $x (App (@snd $x) (@fst $x)))
             (Ms "Lam(fn x => App(Snd(x),Fst(x)))")))
           'columnalign "left"))
      "我们既已知项之表示, 那么该如何处理类型检查呢? "
      "我们得到了以下情况:"
      (CodeB "(* check : term -> prop -> bool *)
(* synth : term -> prop option *)
fun check (Pair(M,N)) (And(A,B)) = check M A andalso check N B
  | check (Lam(F)) (Imp(A,B)) = check (F ???) B
  ...")
      "在" (Code "Lam")
      "的情形中, 我们想要针对命题" $B "检查"
      $lambda "抽象的体. 为了访问这个体, 我们需要将"
      (Code "F : term -> term")
      "应用于某个类型为" $A
      "的项, 但我们并没有任何这样的项. "
      "从直觉上, 这个项应该代表假设" (Infer $x $A)
      ", 尽管变量" $x "的名字对于这个目的而言是无关紧要的. "
      "因此我们创建一种新的项" (Code "Hyp(A)")
      ", 代表一个类型为" $A
      "的假设 (省略了名字, 因为它无关紧要). 然后我们将"
      (Code "Hyp(A)") "代入绑定变量" $x
      ", 这是通过ML中的函数应用来实现的."
      (CodeB "(* check : term -> prop -> bool *)
(* synth : term -> prop option *)
fun check (Pair(M,N)) (And(A,B)) = check M A andalso check N B
  | check (Lam(F)) (Imp(A,B)) = check (F (Hyp(A))) B
  ...")
      "为了纳入假设" (Infer $x $A)
      "应当合成类型" $A
      "这一事实, 我们在" (Code "synth")
      "函数中添加一个关于假设的情形 "
      "(省略了已经存在的第一投影和第二投影的情形)."
      (CodeB "and synth (Hyp(A)) = SOME(A)
  | synth (Fst(M)) = ...
  | synth (Snd(M)) = ...
  | synth M = NONE")
      "剩下的是添加一个关于推出消去的情形, "
      "也就是证明项的应用. 回忆:"
      (MB (&rull
           $implE
           (Infer $M (&impl $A $B))
           (Check $N $A)
           (Infer (App $M $N) $B)))
      "注意检查和合成的方向, 我们按照如下方式进行: "
      "首先我们合成" $M "的类型, 它必须具有"
      (&impl $A $B) "的形式. 从中我们提取出" $A
      ", 然后针对" $A "检查参数" $N
      ". 如果它返回真, 我们就可以返回" $B
      "作为合成的类型. 如果任何一步失败, 我们就返回"
      (Code "NONE") ". 我们将其转写为以下代码:"
      (CodeB "and synth (Hyp(A)) = SOME(A)
  | synth (Fst(M)) = ...
  | synth (Snd(M)) = ...
  | synth (App(M,N)) =
    (case synth M
      of SOME(Imp(A,B)) => if check N A
                           then SOME(B)
                           else NONE
       | _ => NONE)
  | synth M = NONE")
      "现在我们可以尝试一些稍微更有挑战性的例子, 例如"
      (&impl $A $A) ", "
      (&impl (@conj $A $B) $A) "和"
      (&impl $A (@impl $B $A))
      "的证明项, 以及"
      (&neg (@Check (Lam $x $x)
                    (&impl $A $B)))
      "."
      (CodeB "val A = Var(&quot;A&quot;)
val B = Var(&quot;B&quot;)
val C = Var(&quot;C&quot;)

val () = assert (check (Lam(fn x => x)) (Imp(A,A)))
val () = deny (check (Lam(fn x => x)) (Imp(A,B)))
val () = assert (check (Lam(fn x => Fst(x))) (Imp(And(A,B),A)))
val () = assert (check (Lam(fn x => Lam(fn y => x))) (Imp(A,Imp(B,A))))"))
   (H3. "析取")
   (P "对于析取, 我们只需记住其消去形式 "
      "(a) 引入了两个假设, 因此证明项有两个绑定变量, 以及 "
      "(b) 结论是一个验证. 我们还顺带加入了假 (它更简单), "
      "以便更快地得到我们完整的语言.")
   (MB (split16
        (&rull
         $disjI1
         (Check $M $A)
         (Check (&inl $M) (&disj $A $B)))
        (&rull
         $disjI2
         (Check $N $B)
         (Check (&inr $N) (&disj $A $B)))))
   (MB (&rull
        (&disjE $u $w)
        (Infer $M (&disj $A $B))
        (walk
         (assume $u (Infer $u $A))
         $..v
         (Check $N $C))
        (walk
         (assume $w (Infer $w $B))
         $..v
         (Check $P $C))
        (Check
         (&case $M $u $N $w $P) $C)))
   (MB (&rull
        $falsehoodE
        (Infer $M $falsehood)
        (Check (&abort $M) $C)))
   (P "据此我们扩展命题和证明项."
      (CodeB "datatype prop =
         And of prop * prop
       | Imp of prop * prop
       | Or of prop * prop
       | True
       | False
       | Var of string

fun Not A = Imp(A,False)

datatype term =
         Pair of term * term   (* &lt;M,N> *)
       | Fst of term           (* fst M *)
       | Snd of term           (* snd M *)
       | Lam of term -> term   (* \\x. M *)
       | App of term * term    (* M N *)
       | Inl of term           (* inl M *)
       | Inr of term           (* inr M *)
       | Case of term * (term -> term) * (term -> term)
                               (* case (M, u.N, w.P) *)
       | Unit                  (* &lt;> *)
       | Abort of term         (* abort M *)
       | Hyp of prop           (* _ : A *)")
      "我们注意到两件事: "
      "(1) 我们把否定作为一个记法定义 "
      "(notational definition) 引入, "
      "它在ML中就只是一个定义, 以及 "
      "(2) 我们看到" (Code "case")
      "表达式中的两个分支是如何由ML函数表示的. "
      "幸运的是, 我们不需要更多的东西了. 注意"
      (Code "Case") "构造子出现在"
      (Code "check") "函数中, 因为该规则要求对"
      $C "进行验证. 此外, 在两个分支中, "
      "我们分别用假设" $A "和" $B "将其实例化."
      (CodeB "(* check : term -> prop -> bool *)
(* synth : term -> prop option *)
fun check (Pair(M,N)) (And(A,B)) = check M A andalso check N B
  | check (Lam(F)) (Imp(A,B)) = check (F (Hyp A)) B
  | check (Inl(M)) (Or(A,B)) = check M A
  | check (Inr(M)) (Or(A,B)) = check M B
  | check (Case(M,F,G)) C =
    (case synth M
      of SOME(Or(A,B)) => check (F (Hyp A)) C
                          andalso check (G (Hyp B)) C
       | _ => false)
  | check (Abort(M)) C =
    (case synth M
      of SOME(False) => true
       | _ => false)
  | check (Unit) (True) = true
  | check M (Var(P)) =
    (case synth M
      of SOME(Var(P')) => P' = P
       | _ => false)
  | check M A = false

and synth (Hyp(A)) = SOME(A)
  | synth (Fst(M)) =
    (case synth M
      of SOME(And(A,B)) => SOME(A)
       | _ => NONE)
  | synth (Snd(M)) =
    (case synth M
      of SOME(And(A,B)) => SOME(B)
       | _ => NONE)
  | synth (App(M,N)) =
    (case synth M
      of SOME(Imp(A,B)) => if check N A
                           then SOME(B)
                           else NONE
       | _ => NONE)
  | synth M = NONE"))
   (P "最后一组例子指出了一件有趣的事情: 当从"
      (Infer $M $falsehood)
      " (表示" (&use $falsehood)
      ") 转到" (Check $M $falsehood)
      " (表示" (&ver $falsehood)
      ") 时, 我们必须使用" $falsehoodE
      "规则, 而不是在这两个判断之间悄无声息地转换. "
      "这是因为" $falsehood
      "不是一个命题变量, "
      "尽管它可能看起来是原子的, "
      "在它不能被分解的意义上."
      (CodeB "fun assert true = ()
  | assert false = raise Fail &quot;assert&quot;
fun deny true = raise Fail &quot;deny&quot;
  | deny false = ()

val A = Var(&quot;A&quot;)
val B = Var(&quot;B&quot;)
val C = Var(&quot;C&quot;)

val () = assert (check (Pair(Unit,Unit)) (And(True,True)))
val () = deny (check Unit (And(True,True)))
val () = assert (check (Lam(fn x => x)) (Imp(A,A)))
val () = deny (check (Lam(fn x => x)) (Imp(A,B)))
val () = assert (check (Lam(fn x => Fst(x))) (Imp(And(A,B),A)))
val () = assert (check (Lam(fn x => Lam(fn y => x))) (Imp(A,Imp(B,A))))
val () = assert (check (Lam(fn x => Case(x, fn u => Inr u,
                                            fn w => Inl w)))
                       (Imp(Or(A,B),Or(B,A))))
val () = deny (check (Lam(fn x => Case(x, fn u => Inr u,
                                          fn w => Inl w)))
                     (Imp(Or(A,B),Or(A,B))))
val () = assert (check (Lam(fn x => Abort(App(Snd(x),Fst(x)))))
                       (Not(And(A,Not(A)))))
val () = deny (check (Lam(fn x => Abort(App(Fst(x),Snd(x)))))
                     (Not(And(A,Not(A)))))")
      "最后一个正面的例子是对"
      (&neg (@conj $A (&neg $A)))
      "的一个验证, 用数学的方式写作"
      (Lam $x (&abort (@App (@snd $x) (@fst $x)))) ".")
   (H2. "相继式演算")
   (H3. "引论")
   (P "在本讲中, 我们转向一种不同的证明演算呈现方式. "
      "我们将相继式演算发展为自然演绎中证明搜索的形式系统. "
      "除了能够帮助我们理解证明搜索之外, "
      "相继式演算还使得证明过程中假设作用域的管理更加透明, "
      "并且允许我们进行更多的证明论研究, 即关于证明的性质的证明.")
   (P "相继式演算最初由Gentzen [1935] 引入, "
      "主要作为证明谓词逻辑一致性的技术工具. "
      "我们描述自然演绎证明搜索过程的目标, "
      "使我们倾向于采用Kleene [1952] 提出的一种称为"
      $G_3 "的形式化表述.")
   (P "我们的相继式演算旨在精确捕捉第5讲中引入的验证概念. "
      "回忆一下, 验证是自底向上构造的, 使用引入规则从结论到前提; "
      "而使用是自顶向下构造的, 使用消去规则从假设到结论. "
      "两者在中间交汇, 在那里我们从假设推导出的命题可以被用作验证. "
      "在相继式演算中, 这两个步骤都是自底向上进行的, "
      "这最终使我们能够证明局部可靠性和局部完备性的全局版本.")
   (H3. "相继式")
   (P "在构造一个验证时, 我们一般处于如下形式的状态"
      (MB (walk
           (parallel
            (&use $A_1) $..c (&use $A_n))
           $..v
           (&ver $C)))
      "其中" (&cm $A_1 $..h $A_n)
      "体现了我们可以使用的知识, 而" $C
      "是我们试图验证的结论. 一个相继式 (sequent) "
      "只不过是这样一个部分完成的验证的局部记号. 我们记"
      (MB (Sequent
           (&ante $A_1) $..h (&ante $A_n)
           (&succ $C)))
      "其中判断" (&ante $A)
      " (表示" (Q $A "是一个前件 (antecedent)")
      ") 和" (&succ $C)
      " (表示" (Q $C "是一个后件 (succedent)")
      ") 分别对应于" (&use $A) "和" (&ver $C)
      ". 相继式演算 (sequent calculus) "
      "明确给出可供使用的假设 (前件) 以及要被验证的命题 (后件). "
      "因为它们在相继式中有固定的位置, 我们常常省略判断"
      $ante "和" $succ ".")
   (P "定义" (&ante $A) "和" (&succ $A)
      "判断的规则是从引入规则和消去规则系统地构造出来的, "
      "同时要记住它们在验证和使用方面的方向. "
      "引入规则被翻译为相应的右规则 (right rule). "
      "由于引入规则本来就是从结论向前提进行的, "
      "这一映射是直截了当的. "
      "消去规则是自上而下进行的, "
      "因此它们必须被上下翻转才能作为相继式规则起作用, "
      "并被转化为左规则 (left rule). 图示如下:"
      sequent-rules.svg)
   (P "我们现在逐个联结词地进行, "
      "从引入规则和消去规则构造出右规则和左规则. 一组前件"
      (&cm (&ante $A_1) $..h (&ante $A_n))
      "缩略为" Γ ". 前件的顺序无关紧要, "
      "因此我们允许它们被隐式地重新排序.")
   (P (B "合取. ")
      "我们首先回顾引入规则, 并展示对应的右规则."
      (MB (split16
           (&rull $conjI
                  (&ver $A) (&ver $B)
                  (&ver (&conj $A $B)))
           (&rull $conjR
                  (Sequent Γ $A)
                  (Sequent Γ $B)
                  (Sequent Γ (&conj $A $B)))))
      "唯一的区别在于前件" Γ
      "被显式写出. 两个前提有相同的前件, "
      "因为任何假设都可以在两个子演绎 "
      "(subdeduction) 中使用.")
   (P "正如课上讨论过的, 写出下面的规则是完全合理且正确的:"
      (MB (&rull $conjR^
                 (Sequent Γ_1 $A)
                 (Sequent Γ_2 $B)
                 (Sequent (&union Γ_1 Γ_2)
                          (&conj $A $B))))
      "这条规则最自然的读法是从前提到结论. "
      "确实, 如果我们有一个使用"
      Γ_1 "的" $A "的验证和一个使用" Γ_2
      "的" $B "的验证, 那么我们就可以得到一个使用"
      (&union Γ_1 Γ_2) "的" (&conj $A $B)
      "的验证. 另一方面, 如果我们考虑自底向上的证明构造, "
      "我们希望把所有可用的前件传播到两个子目标, "
      "因此出于这一目的, 原来的规则更为可取.")
   (P "有两条消去规则, 所以我们有两条对应的左规则."
      (MB (split16
           (&rull $conjE1
                  (&use (&conj $A $B))
                  (&use $A))
           (&rull $conjL1
                  (Sequent
                   Γ (&conj $A $B) $A $C)
                  (Sequent
                   Γ (&conj $A $B) $C))))
      (MB (split16
           (&rull $conjE2
                  (&use (&conj $A $B))
                  (&use $B))
           (&rull $conjL2
                  (Sequent
                   Γ (&conj $A $B) $B $C)
                  (Sequent
                   Γ (&conj $A $B) $C))))
      "我们在前提中保留左规则的主公式 (principal formula) "
      (&conj $A $B) ". 这是因为我们试图模拟自然演绎中的证明构造, "
      "在自然演绎中假设可以被多次使用. "
      "如果我们暂时忽略前提中" (&conj $A $B)
      "的复制, 就更容易看出这些规则是如何对应的.")
   (P (B "truth. ")
      "truth只由一条引入规则定义, 并且没有消去规则. "
      "因此, 在相继式演算中只有一条右规则而没有左规则."
      (MB (split16
           (&rull $truthI
                  (&ver $truth))
           (&rull $truthR
                  (Sequent Γ $truth)))))
   (P (B "推出. ")
      "同样, 推出的右规则相当直接, "
      "因为它直接模拟了引入规则."
      (MB (split16
           (&rull
            (&implI $u)
            (walk
             (assume $u (&use $A))
             $..v
             (&ver $B))
            (&ver (&impl $A $B)))
           (&rull
            $implR
            (Sequent Γ $A $B)
            (Sequent Γ (&impl $A $B)))))
      "我们在这里看到相继式演算相对于自然演绎的一个优点: "
      "附加假设的作用域很简单. 新的前件" $A
      "在前提的演绎中的任何地方都可用, "
      "因为在相继式演算中我们只自底向上地工作. "
      "此外, 我们安排所有规则使得前件是持久的 "
      "(persistent): 它们总是从结论传播到所有前提.")
   (P "消去规则更为棘手, 因为它涉及验证与使用的一种更复杂的组合."
      (MB (split16
           (&rull $implE
                  (&use (&impl $A $B))
                  (&ver $A)
                  (&use $B))
           (&rull $implL
                  (Sequent Γ (&impl $A $B) $A)
                  (Sequent Γ (&impl $A $B) $B $C)
                  (Sequent Γ (&impl $A $B) $C))))
      "以文字说明的话, 那就是: 为了使用"
      (&impl $A $B) "以验证" $C
      ", 我们需要产生一个" $A
      "的验证, 在这种情形下我们可以在对于"
      $C "的验证中使用" $B
      ". 前件" (&impl $A $B)
      "两个前提均需转交以维护持久性. "
      "注意到和消去规则相比, "
      "左规则的前提顺序是反过来的, "
      "这是为了指明我们不想作出假设" $B
      ", 除非我们已经建立了" $A ".")
   (P "基于可证明性的话, " $implL
      "规则存在些许冗余. 例如, 一旦我们知道了"
      $B ", 我们就不再需要" (&impl $A $B)
      "了, 因为" $B "是一个更强的假设. "
      "不过正如之前强调过了的, "
      "我们试图维护其与自然演绎之间的对应, "
      "而把这种优化推迟到以后再做.")
   (P (B "析取. ")
      "析取的右规则直接对应于引入规则, 如常."
      (MB (split16
           (&rull
            $disjI1
            (&ver $A)
            (&ver (&disj $A $B)))
           (&rull
            $disjR1
            (Sequent Γ $A)
            (Sequent Γ (&disj $A $B)))))
      (MB (split16
           (&rull
            $disjI2
            (&ver $B)
            (&ver (&disj $A $B)))
           (&rull
            $disjR2
            (Sequent Γ $B)
            (Sequent Γ (&disj $A $B))))))
   (P "析取的消去规则在某种意义上很是奇怪, "
      "因为其引入了两个新的假设, "
      "析取的每种情形一个. "
      "析取的左规则实际上有着一种更为简单的形式, "
      "而这种形式与我们目前所呈现的其他规则更为一致."
      (MB (split16
           (&rull
            (&disjE $u $w)
            (&use (&disj $A $B))
            (walk
             (assume $u (&use $A))
             $..v
             (&ver $C))
            (walk
             (assume $w (&use $B))
             $..v
             (&ver $C))
            (&ver $C))
           (&rull
            $disjL
            (Sequent
             Γ (&disj $A $B) $A $C)
            (Sequent
             Γ (&disj $A $B) $B $C)
            (Sequent
             Γ (&disj $A $B) $C))))
      "和推出的情形差不多, 但是作用域问题更为明确和简化, "
      "因为分别出现在第一个和第二个前提里的新假设"
      $A "和" $B "也(相应)上方的演绎也处处可用. "
      "不过, 假设" $A "只在左前提的演绎里可用, 而"
      $B "只在右前提的演绎里可用. "
      "{译注: 这句话是解释上一句话.} "
      "相继式演算使得这一点显式化. "
      "相继式演算的表述形式也使得"
      "适切的验证/使用标签的赋予更为透明.")
   (P (B "falsehood. ")
      "falsehood没有引入规则, "
      "因而相继式演算里没有其右规则. "
      "为了抵达左规则, 我们需要注意使用和验证的区分. "
      "我们也可以根据之前的结果构建析取的零元情形."
      (MB (split16
           (&rull
            $falsehoodE
            (&use $falsehood)
            (&ver $C))
           (&rull
            $falsehoodL
            (Sequent Γ $falsehood $C)))))
   (P (B "完成验证. ")
      "回想一下, 我们不能使用引入规则来验证原子命题"
      $P ", 因为它们不能被进一步分解. " $P
      "唯一可能的验证是直接通过对" $P
      "的一次使用. 在我们所展示的验证的版本中, 只要" (&use $P)
      "可用, 我们就可以完成一个验证的构造, 得出" (&ver $P)
      ". {原注: 这条规则存在更为宽松的版本, 其中"
      $duarr "规则可以应用于一切命题" $A
      ", 而不仅仅是命题变元. "
      "我们将于下一次讲座回到这里.} "
      "这就变成了所谓的始相继式 (initial sequent), "
      "也称为恒等规则 (identity rule) 的一次应用."
      (MB (split16
           (&rull
            $duarr*
            (&use $P)
            (&ver $P))
           (&rull
            $id:rule
            (Sequent
             Γ $P $P))))
      "这条规则具有特殊的地位, 因为它不分解任何命题, "
      "而是在两个判断之间建立联系. "
      "在自然演绎中, 它是使用与验证之间的联系; "
      "在相继式演算中, 它是"
      $left "判断与" $right "判断之间的联系. "
      "{译注: 个人猜测是笔误, 实际上应该是"
      $ante "和" $succ ".}")
   (P "作为一个简单的例子, 我们考虑"
      (&impl (@disj $A $B)
             (@disj $B $A))
      "的证明. 既然" $A "和" $B
      "均为变元, 我们可以使用恒等规则完成推导."
      (CodeB "(MB (state-render
     (&lt;&lt; (initialize
          (sequent
           (list)
           `(-> (disj ,$A ,$B)
                (disj ,$B ,$A))))
         (IMPLR 0)
         ((DISJL 0) 0)
         (DISJR2 0)
         (DISJR1 1)
         (IDRULE 0)
         (IDRULE 0)
         )))")
      (MB (state-render
           (<< (initialize
                (sequent
                 (list)
                 `(-> (disj ,$A ,$B)
                      (disj ,$B ,$A))))
               (IMPLR 0)
               ((DISJL 0) 0)
               (DISJR2 0)
               (DISJR1 1)
               (IDRULE 0)
               (IDRULE 0)
               )))
      "注意, 相继式演算的证明总是自下而上构造的: "
      "所期望的结论在底部, "
      "然后在前件或后件中分别使用相应的"
      "左证明规则或右证明规则向上进行.")
   (H3. "关于相继式证明的观察")
   (P "我们已经提到过, 相继式证明中的前件是持久的: "
      "一旦做出了一个假设, 它从此在引入它的那个推理之上都是可用的. "
      "相继式证明还遵守重要的子公式性质 (subformula property): "
      "如果我们考察一个相继式之上的完整或部分证明, "
      "我们会观察到所有的相继式都是由该相继式本身的子公式构成的. "
      "这与验证的设计准则是一致的: 一个命题"
      $A "的验证只可以包含" $A
      "的子公式. 这一点从多个角度来看都很重要. "
      "从基础上讲, 我们把验证看作是在定义命题的意义, "
      "因此一个命题的验证应当只依赖于它的组成部分. "
      "对于证明搜索而言, 这意味着我们不必求助于某个未知的公式, "
      "而可以专注于我们证明目标的子公式.")
   (P "如果我们暂且相信一个命题" $A
      "为真当且仅当它在相继式演算中"
      "有一个推导 (作为" (Sequent $A)
      "), 那么我们就可以使用相继式演算来"
      "形式地证明某个命题不可能一般地为真. "
      "例如, 我们可以证明直觉主义逻辑是一致的.")
   ((theorem #:n "1")
    (B "一致性. ")
    "没有" (Sequent $falsehood) ".")
   ((proof)
    "没有左规则可以应用, 因为其没有前件. "
    "{译注: 这个是看结论.} "
    "没有右规则可以应用, 因为falsehood没有右规则. "
    "恒等规则也无法应用. 因此, 不存在"
    (Sequent $falsehood) "的证明.")
   ((theorem #:n "2")
    (B "析取性质. ")
    "如果" (Sequent (&disj $A $B))
    ", 那么有" (Sequent $A) "或"
    (Sequent $B) ".")
   ((proof)
    "没有左规则可以应用, 因为其没有前件. "
    "唯一可以应用的右规则是"
    $disjR1 "和" $disjR2
    ". 对于第一种情形, 我们有"
    (Sequent $A)
    ", 第二种情形则是"
    (Sequent $B) ".")
   ((theorem #:n "3")
    (B "排中律的失败. ")
    "不是对于任意的" $A "都有"
    (Sequent (&disj $A (&neg $A))) ".")
   ((proof)
    "根据析取性质, 我们有"
    (Sequent $A) "或" (Sequent (&neg $A))
    ". 对于第一个相继式, 没有规则可以应用. "
    "{译注: 因为我们不知道" $A
    "具体是什么东西.} "
    "对于第二个相继式, 只有" $implR
    "可以应用, 那么我们就不得不具有"
    (Sequent $A $falsehood)
    "的一个演绎. 但是对于这条相继式, "
    "也没有规则能够应用.")
   ((tcomment)
    "更严谨地, 这个证明其实是将" $A
    "取为一个原子命题, 然后才能顺理成章.")
   (P "当然了, 仍然存在特定的公式" $A
      "可以使得"
      (Sequent (&disj $A (&neg $A)))
      "是可证明的, 例如"
      (Sequent (&disj $truth (&neg $truth)))
      "或者"
      (Sequent (&disj $falsehood
                      (&neg $falsehood)))
      ", 但这并不一般地对于任意的" $A "成立.")
   (H3. "可证明性和不可证明性")
   (P "我们已经看到" $falsehood "和" (&disj $A (&neg $A))
      "在相继式演算中均无法根据空的前件集合证明出来.")
   (P "让我们检视推出是否相对于析取分配. "
      "存在两个需要验证的命题, "
      "当然我们也可以拒绝 (deny) 一个验证:"
      (MB (&ver (&impl (@disj (@impl $A $B)
                              (@impl $A $C))
                       (@impl $A (@disj $B $C)))))
      (MB (&ver (&impl (@impl $A (@disj $B $C))
                       (@disj (@impl $A $B)
                              (@impl $A $C)))))
      "第一个从直觉上而言应该为真: "
      "如果我们假定" $A "可以推出" $B "或者"
      $A "可以推出" $C ", 那么根据分类讨论, "
      "可以产生" $A "能够推出" $B "或" $C
      ". 我们将完全自底而上地构建一个相继式推导."
      (CodeB "(MB (state-render
     (initialize
      (sequent
       (list)
       `(-> (disj (-> ,$A ,$B)
                  (-> ,$A ,$C))
            (-> ,$A (disj ,$B ,$C)))))))")
      (MB (state-render
           (initialize
            (sequent
             (list)
             `(-> (disj (-> ,$A ,$B)
                        (-> ,$A ,$C))
                  (-> ,$A (disj ,$B ,$C)))))))
      "这里我们别无选择: 我们只能应用推出的右规则."
      (CodeB "(MB (state-render
     (&lt;&lt; (initialize
          (sequent
           (list)
           `(-> (disj (-> ,$A ,$B)
                      (-> ,$A ,$C))
                (-> ,$A (disj ,$B ,$C)))))
         (IMPLR 0)
         )))")
      (MB (state-render
           (<< (initialize
                (sequent
                 (list)
                 `(-> (disj (-> ,$A ,$B)
                            (-> ,$A ,$C))
                      (-> ,$A (disj ,$B ,$C)))))
               (IMPLR 0)
               )))
      "现在我们在" $disjL "和" $implR
      "之间有了选择. 让我们使用后者:"
      (CodeB "(MB (state-render
     (&lt;&lt; (initialize
          (sequent
           (list)
           `(-> (disj (-> ,$A ,$B)
                      (-> ,$A ,$C))
                (-> ,$A (disj ,$B ,$C)))))
         (IMPLR 0)
         (IMPLR 0)
         )))")
      (MB (state-render
           (<< (initialize
                (sequent
                 (list)
                 `(-> (disj (-> ,$A ,$B)
                            (-> ,$A ,$C))
                      (-> ,$A (disj ,$B ,$C)))))
               (IMPLR 0)
               (IMPLR 0)
               )))
      "此时我们有了三条可应用的规则: "
      $disjR1 ", " $disjR2 ", 以及" $disjL
      ". 这两条右规则都不能将我们引向可证明的子目标, 因为"
      $B "或" $C "都不是能够直接推得的. "
      "转而, 我们首先需要应用" $disjL
      "规则以对于情形进行区分."
      ;it is obvious that we have to
      ;mechanize sequent calculus.
      (CodeB "(MB (state-render
     (&lt;&lt; (initialize
          (sequent
           (list)
           `(-> (disj (-> ,$A ,$B)
                      (-> ,$A ,$C))
                (-> ,$A (disj ,$B ,$C)))))
         (IMPLR 0)
         (IMPLR 0)
         ((DISJL 0) 0)
         )))")
      (MB (state-render
           (<< (initialize
                (sequent
                 (list)
                 `(-> (disj (-> ,$A ,$B)
                            (-> ,$A ,$C))
                      (-> ,$A (disj ,$B ,$C)))))
               (IMPLR 0)
               (IMPLR 0)
               ((DISJL 0) 0)
               )))
      "{译注: 本来这一段是对于他们用的"
      "证明检查和排版工具Dcheck"
      "的使用细节的描述, "
      "其在应用析取左规则时需要指出"
      "到底是应用在前件中的哪一个析取之上.}")
   (P "现在或许是再作一个观察的好时机: "
      "一旦我们区分了这两种情形, "
      "我们就不再真正需要那个析取了. "
      "规则说它仍然可以在那里, "
      "但是我们写下推导的方式允许我们悄无声息地丢掉它, "
      "因为它是完全冗余的. 于是事态就变成了:"
      (CodeB "(MB (state-render
     (&lt;&lt; (initialize
          (sequent
           (list)
           `(-> (disj (-> ,$A ,$B)
                      (-> ,$A ,$C))
                (-> ,$A (disj ,$B ,$C)))))
         (IMPLR 0)
         (IMPLR 0)
         ((DISJL^ 0) 0)
         )))")
      (MB (state-render
           (<< (initialize
                (sequent
                 (list)
                 `(-> (disj (-> ,$A ,$B)
                            (-> ,$A ,$C))
                      (-> ,$A (disj ,$B ,$C)))))
               (IMPLR 0)
               (IMPLR 0)
               ((DISJL^ 0) 0)
               )))
      "观察第一个子目标, 我们看出现在我们知道到底是"
      $B "还是" $C "在给定的前件下为真了. "
      "因此, 我们可以使用析取的第一条右规则."
      (CodeB "(MB (state-render
     (&lt;&lt; (initialize
          (sequent
           (list)
           `(-> (disj (-> ,$A ,$B)
                      (-> ,$A ,$C))
                (-> ,$A (disj ,$B ,$C)))))
         (IMPLR 0)
         (IMPLR 0)
         ((DISJL^ 0) 0)
         (DISJR1 0)
         )))")
      (MB (state-render
           (<< (initialize
                (sequent
                 (list)
                 `(-> (disj (-> ,$A ,$B)
                            (-> ,$A ,$C))
                      (-> ,$A (disj ,$B ,$C)))))
               (IMPLR 0)
               (IMPLR 0)
               ((DISJL^ 0) 0)
               (DISJR1 0)
               )))
      "接下来我们可以应用推出的左规则."
      (CodeB "(MB (state-render
     (&lt;&lt; (initialize
          (sequent
           (list)
           `(-> (disj (-> ,$A ,$B)
                      (-> ,$A ,$C))
                (-> ,$A (disj ,$B ,$C)))))
         (IMPLR 0)
         (IMPLR 0)
         ((DISJL^ 0) 0)
         (DISJR1 0)
         ((IMPLL 1) 0)
         )))")
      (MB (state-render
           (<< (initialize
                (sequent
                 (list)
                 `(-> (disj (-> ,$A ,$B)
                            (-> ,$A ,$C))
                      (-> ,$A (disj ,$B ,$C)))))
               (IMPLR 0)
               (IMPLR 0)
               ((DISJL^ 0) 0)
               (DISJR1 0)
               ((IMPLL 1) 0)
               )))
      "{译注: 个人认为这里有地方写的不对, "
      "不过我已修正. 原作者在推出左规则的"
      "第二个前提上写的相继式为"
      (Sequent (&impl $A $B) $B $B)
      ", 但是实际上应该是"
      (Sequent $A (&impl $A $B) $B $B)
      ". 并且, 这里面可以丢掉的是"
      (&impl $A $B) ", 即可以写成"
      (Sequent $A $B $B)
      ", 但原文的写法肯定是不对的.} "
      "两个分支的推出均是冗余的, "
      "所以我们可以丢弃它们, "
      "然后以恒等规则的应用结束这些分支. "
      "{译注: 因为前文是错的, "
      "所以这里说的也是错的.}"
      (CodeB "(MB (state-render
     (&lt;&lt; (initialize
          (sequent
           (list)
           `(-> (disj (-> ,$A ,$B)
                      (-> ,$A ,$C))
                (-> ,$A (disj ,$B ,$C)))))
         (IMPLR 0)
         (IMPLR 0)
         ((DISJL^ 0) 0)
         (DISJR1 0)
         ((IMPLL 1) 0)
         (IDRULE 0)
         (IDRULE 0)
         )))")
      (MB (state-render
           (<< (initialize
                (sequent
                 (list)
                 `(-> (disj (-> ,$A ,$B)
                            (-> ,$A ,$C))
                      (-> ,$A (disj ,$B ,$C)))))
               (IMPLR 0)
               (IMPLR 0)
               ((DISJL^ 0) 0)
               (DISJR1 0)
               ((IMPLL 1) 0)
               (IDRULE 0)
               (IDRULE 0)
               )))
      "{译注: 这里我和原文的写法也不尽相同. "
      "我是按照前文的字面来的, "
      "而它的恒等规则没有" Γ
      "这种陪伴上下文. 然后, "
      "原文还省略了弱化规则的应用. "
      "个人认为目前我的写法更容易阅读, "
      "尽管原文的写法也不算错.} "
      "{译注: 这里的原文也说的不太对, "
      "我们就省略了. 不过, "
      "大致上意思就是剩余要证明的和之前的是对称的, "
      "然后就直接完成所有的证明.}"
      (CodeB "(MB (state-render
     (&lt;&lt; (initialize
          (sequent
           (list)
           `(-> (disj (-> ,$A ,$B)
                      (-> ,$A ,$C))
                (-> ,$A (disj ,$B ,$C)))))
         (IMPLR 0)
         (IMPLR 0)
         ((DISJL^ 0) 0)
         (DISJR1 0)
         ((IMPLL 1) 0)
         (IDRULE 0)
         (IDRULE 0)
         (DISJR2 0)
         ((IMPLL 1) 0)
         (IDRULE 0)
         (IDRULE 0)
         )))")
      (MB (state-render
           (<< (initialize
                (sequent
                 (list)
                 `(-> (disj (-> ,$A ,$B)
                            (-> ,$A ,$C))
                      (-> ,$A (disj ,$B ,$C)))))
               (IMPLR 0)
               (IMPLR 0)
               ((DISJL^ 0) 0)
               (DISJR1 0)
               ((IMPLL 1) 0)
               (IDRULE 0)
               (IDRULE 0)
               (DISJR2 0)
               ((IMPLL 1) 0)
               (IDRULE 0)
               (IDRULE 0)
               ))))
   (P "现在让我们来看另外一个方向."
      (MB (walk $..v
                (Sequent
                 (&impl (@impl $A (@disj $B $C))
                        (@disj (@impl $A $B)
                               (@impl $A $C))))))
      "在我们尝试证明它之前, 我们可以做一个快速的检验: "
      "它是经典地为真的吗? 由于经典逻辑"
      "只多了一条额外的公理 (排中律), "
      "每个直觉主义地为真的命题也是经典地为真的. "
      "因此, 如果该命题是经典地为假的, "
      "它就不可能是直觉主义地为真的. "
      "这里如果" $B "或" $C
      "为真, 那么整个命题(再次强调)" (Em "经典地")
      "为真. 如果它们均为假, 那么这个命题就会变成"
      (&impl (&neg $A) (@disj (&neg $A) (&neg $A)))
      " {译注: 原文又有笔误}, 这当然为真.")
   (P "但是这个命题直觉主义为真吗? "
      "首先, 第一步是强制性的, "
      "因为只有一条规则可能应用: " $implR "."
      (CodeB "(MB (state-render
     (&lt;&lt; (initialize
          (sequent
           (list)
           `(-> (-> ,$A (disj ,$B ,$C))
                (disj (-> ,$A ,$B)
                      (-> ,$A ,$C)))))
         (IMPLR 0)
         )))")
      (MB (state-render
           (<< (initialize
                (sequent
                 (list)
                 `(-> (-> ,$A (disj ,$B ,$C))
                      (disj (-> ,$A ,$B)
                            (-> ,$A ,$C)))))
               (IMPLR 0)
               )))
      "现在这里存在三种可能性: "
      $disjR1 ", " $disjR2 ", 以及" $implL
      ". 尝试" $disjR1 "会产生以下不完整的证明:"
      (CodeB "(MB (state-render
     (&lt;&lt; (initialize
          (sequent
           (list)
           `(-> (-> ,$A (disj ,$B ,$C))
                (disj (-> ,$A ,$B)
                      (-> ,$A ,$C)))))
         (IMPLR 0)
         (DISJR1 0)
         )))")
      (MB (state-render
           (<< (initialize
                (sequent
                 (list)
                 `(-> (-> ,$A (disj ,$B ,$C))
                      (disj (-> ,$A ,$B)
                            (-> ,$A ,$C)))))
               (IMPLR 0)
               (DISJR1 0)
               )))
      "但是这个子目标甚至在经典意义下都不为真: 取"
      $A "和" $C "为真而" $B
      "为假, 那么前件为真, 但是后件为假.")
   (P "出于对称的理由, " $disjR2
      "也不能将我们引向一个证明. "
      "如果我们尝试" $implL ", 我们会得到"
      (CodeB "(MB (state-render
     (&lt;&lt; (initialize
          (sequent
           (list)
           `(-> (-> ,$A (disj ,$B ,$C))
                (disj (-> ,$A ,$B)
                      (-> ,$A ,$C)))))
         (IMPLR 0)
         ((IMPLL 0) 0)
         )))")
      (MB (state-render
           (<< (initialize
                (sequent
                 (list)
                 `(-> (-> ,$A (disj ,$B ,$C))
                      (disj (-> ,$A ,$B)
                            (-> ,$A ,$C)))))
               (IMPLR 0)
               ((IMPLL 0) 0)
               )))
      "实际上我们可以通过" (&disj $B $C)
      "上的分类讨论来证明右边的子目标, "
      "但是左边的子目标甚至不是经典为真的 (取"
      $A "为假).")
   (P "既然我们已经穷尽了所有的可能性, "
      "我们知道这个推出并不存在直觉主义证明. "
      "换言之, 推出并不相对于析取分配. "
      "你可以尝试构造一个具有相对应类型的函数, "
      "然后看看为什么这样的尝试也会失败. "
      "证明这种构造实际上不可能极其困难, "
      "除了藉由获知其直觉主义不可证明.")
   (H3. "优化")
   (P "未来的讲座里我们将致力于花更多时间对于相继式演算进行"
      (Q "优化") ", 即在保持相同的定理集的同时消除冗余. "
      "一种冗余的形式在于规则的前提里的某个前件"
      "在一般情况下对于证明后件也并非必要. "
      "例如, 在以下规则之中"
      (MB (&rull
           $disjL
           (Sequent
            Γ (&disj $A $B) $A $C)
           (Sequent
            Γ (&disj $A $B) $B $C)
           (Sequent
            Γ (&disj $A $B) $C)))
      "两个前提里的前件" (&disj $A $B)
      "都是冗余的. 例如, 在第一个前提里, "
      "我们也有" $A ", 而" $A "是强于"
      (&disj $A $B) "的 (即"
      (&impl $A (@disj $A $B))
      "). 在第二个前提里, " $B
      "是强于" (&disj $A $B) "的.")
   (P "在以下对于相继式演算的总结之中, "
      "对于我们认为在优化之后冗余的前件, "
      "我们会打上[括号].")
   (MB (set-attr*
        (&Table
         ($ (&rull
             $id:rule
             (Sequent
              Γ $A $A)) $)
         ((&rull
           $conjR
           (Sequent Γ $A)
           (Sequent Γ $B)
           (Sequent Γ (&conj $A $B)))
          $ (split8
             (&rull
              $conjL1
              (Sequent Γ (&conj $A $B) $A $C)
              (Sequent Γ (&conj $A $B) $C))
             (&rull
              $conjL2
              (Sequent Γ (&conj $A $B) $B $C)
              (Sequent Γ (&conj $A $B) $C))))
         ((&rull
           $implR
           (Sequent Γ $A $B)
           (Sequent Γ (&impl $A $B)))
          $ (&rull
             $implL
             (Sequent
              Γ (&impl $A $B) $A)
             (Sequent
              Γ (bra0 (&impl $A $B))
              $B $C)
             (Sequent
              Γ (&impl $A $B) $C)))
         ((split8
           (&rull
            $disjR1
            (Sequent Γ $A)
            (Sequent Γ (&disj $A $B)))
           (&rull
            $disjR2
            (Sequent Γ $B)
            (Sequent Γ (&disj $A $B))))
          $ (&rull
             $disjL
             (Sequent
              Γ (bra0 (&disj $A $B))
              $A $C)
             (Sequent
              Γ (bra0 (&disj $A $B))
              $B $C)
             (Sequent
              Γ (&disj $A $B) $C)))
         ((&rull $truthR
                 (Sequent Γ $truth))
          $ (: "(没有" $truthL "规则)"))
         ((: "(没有" $falsehoodR "规则)")
          $ (&rull
             $falsehoodL
             (Sequent
              Γ $falsehood $C))))
        'columnalign "right center left"
        'rowspacing "6ex"))
   ((tcomment)
    "似乎" $id:rule "写的有点问题, 至少这里应该是"
    (MB (&rull
         $id:rule
         (Sequent
          Γ $P $P)))
    "这里的" $P "代表命题变元而不是一般命题.")
   (P "我们也可以将合取的两条左规则替换为"
      (MB (&rull
           $conjL
           (Sequent
            Γ (bra0 (&conj $A $B))
            $A $B $C)
           (Sequent
            Γ (&conj $A $B) $C)))
      "这样一条规则仍然是sound的, "
      "但是并不直接对应于自然演绎中的合取消去规则.")
   (P "这里的要义在于联结词的消去规则"
      "并不由其引入规则唯一确定. "
      "因此, 相继式演算中的左规则也有"
      "一些回旋余地 (leeway).")
   (H3 "参考文献")
   (Ul (Li "Gerhard Gentzen. Untersuchungen ̈uber das logische Schließen. "
           "Mathematische Zeitschrift, 39:176–210, 405–431, 1935. "
           "English translation in M. E. Szabo, editor, "
           "The Collected Papers of Gerhard Gentzen, "
           "pages 68–131, North-Holland, 1969.")
       (Li "Stephen Cole Kleene. Introduction to Metamathematics. "
           "North-Holland, 1952."))
   (H2 "Rec 3: 相继式演算")
   (H2. "切消")
   (H3. "引论")
   (P "相继式演算的恒等规则 (identity rule) 展示了判断" (&ante $A)
      "与" (&succ $A) "之间的一种联系: 如果我们假设"
      $A "为前件, 我们就能证明" $A
      "为后件. 因为我们设计相继式演算是为了建模验证, "
      "所以这条规则只适用于命题变元" $P
      " (也称为原子命题), 因为这些是" $duarr
      "规则所允许的命题. 恒等定理 (identity theorem) 于是说, "
      "我们可以安全地将恒等规则推广到所有命题"
      $A ". 正如我们将在第2节中看到的, "
      "这相当于消去规则的局部完备性的一个全局版本.")
   (P "相继式演算的切定理表达的是相反的内容: "
      "如果我们有" (&succ $A)
      "的一个证明, 我们就被允许假设" (&ante $A)
      ". 这可以解释为在说左规则并不过强: "
      "我们用前件" $A "所能做的任何事情, "
      "如果我们知道" $A
      "为真, 也都可以在没有它的情况下推导出来. 因为"
      (&succ $A) "只作为后件出现, 而" (&ante $A)
      "只作为前件出现, 我们必须以一种"
      "有些迂回的方式来表述这一点: 如果"
      (Sequent Γ (&succ $A)) "且"
      (Sequent Γ (&ante $A) (&succ $C))
      ", 那么" (Sequent Γ (&succ $C)) ".")
   (P "因为在" (&succ $A) "的相继式演算推导与"
      (&ver $A) "的验证之间来回转换非常容易, "
      "我们可以使用切定理来证明每一个真命题都有一个验证, "
      "这确立了真与验证之间的一种基本的全局的联系. "
      "虽然相继式演算是一个方便的中介 "
      "(而且Gentzen [1935]也正是如此构想它的), "
      "这一定理也可以直接使用验证来建立.")
   (H3. "identity")
   (P "在今天的讲座中, 我们完全置身于哲学基础之外, "
      "并用数学手段研究相继式证明的结构. "
      "具体来说, 我们将使用各种形式的数学归纳法, "
      "进行关于相继式演算推导的结构与存在性的证明. "
      "尽管如此, 我们的证明即使在元层面上也仍然是构造性的, "
      "并且对于我们所证明的定理, 我们将简要讨论它们的计算内容.")
   (P "我们将我们的相继式演算中的恒等规则限制于原子命题" $P "."
      (MB (&rull
           $id:rule
           (Sequent Γ $P $P)))
      "我们的规则是否足够强以使得我们能够对于任意的命题"
      $A "证明" (Sequent Γ $A $A) "呢? 是的!")
   ((theorem #:n "1")
    (B "identity定理. ")
    "对于任意的命题" $A ", 我们有"
    (Sequent Γ $A $A) ".")
   (P "我们该如何证明? 我们的诸多元理论证明都是推导结构上施行的归纳, "
      "因为这是建立判断的方式. 但是这里, 我们所拥有的仅是命题"
      $A ". 于是, 我们转而考虑对于" $A "的结构进行归纳. "
      "这给出了三种基本情形 (原子命题" $P ", " $truth
      ", " $falsehood ") 以及三种归纳情形"
      (&conj $A_1 $A_2) ", " (&impl $A_1 $A_2)
      ", 以及" (&disj $A_1 $A_2) ".")
   ((proof)
    "对于" $A "的结构施行归纳. "
    "我们展示了一些代表性情形, 然后将剩余的留给读者."
    (Ul (Li (&= $A $P) ", 对于某个原子命题" $P ", 那么"
            (MB (&rull
                 $id:rule
                 (Sequent Γ $P $P))))
        (Li (&= $A $falsehood) ", 那么"
            (MB (&rull
                 $falsehoodL
                 (Sequent
                  Γ $falsehood $falsehood))))
        (Li (&= $A (&conj $A_1 $A_2)) ", 那么"
            (MB (state-render
                 (<< (initialize
                      (sequent
                       (list Γ `(conj ,$A_1 ,$A_2))
                       `(conj ,$A_1 ,$A_2)))
                     (CONJR 0)
                     ((CONJL1 1) 0)
                     ((CONJL2 1) 1)
                     )))
            "左边的省略号可以依照" $A_1 "上的归纳假设补完, "
            "右边的省略号可以依照" $A_2 "上的归纳假设补完.")
        (Li (&= $A (&disj $A_1 $A_2)) ", 那么"
            (MB (state-render
                 (<< (initialize
                      (sequent
                       (list Γ `(disj ,$A_1 ,$A_2))
                       `(disj ,$A_1 ,$A_2)))
                     ((DISJL 1) 0)
                     (DISJR1 0)
                     (DISJR2 1)
                     )))
            "左边的省略号可以依照" $A_1 "上的归纳假设补完, "
            "右边的省略号可以依照" $A_2 "上的归纳假设补完.")))
   (P "上述最后两种情形中的有趣一点在于"
      "我们应用了归纳假设于更多的前件, "
      "例如在合取的情形下是"
      (&cm Γ (&conj $A_1 $A_2))
      ". {译注: 它指的是" (Q "周遭前件上下文")
      "的扩大.} 作为另一条路, "
      "我们也可以只以" Γ "应用归纳假设, 得到"
      (Sequent Γ $A_1 $A_1) ", 然后应用"
      (Em "弱化") ", 添加前件" (&conj $A_1 $A_2)
      ". 让我们将此观察分离为相继式演算的另一重要性质.")
   ((theorem #:n "2")
    (B "弱化. ")
    "如果" (Sequent Γ $C) ", 那么"
    (Sequent Γ $A $C) ".")
   ((proof)
    "我们为给定的对于" (Sequent Γ $C)
    "的推导中的每个相继式都添加这未使用的前件. "
    "从形式化的角度而言, 这会是给定的推导的结构上的归纳. "
    "一个重要的观察在于推导的结构并没有改变.")
   ((tcomment)
    "这里作者想要证明的是, 如果" $D_1
    "是" (Sequent Γ $C) "的一个推导, "
    "那么给该推导的每个相继式的前件添加"
    $A "的推导" (&= $D_2 (app $D_1 (&+ $A)))
    "也是相继式演算里的一个合法推导, "
    "且显然这个推导树的根是"
    (Sequent Γ $A $C) ".")
   (P "以此定理, 刚才所说的合取情形的另一条路即"
      (let* (($i.h. (Mi "i.h."))
             (i.h. (λ (A) (app $i.h. A)))
             (i.h.A1 (&rull:dotted
                      (i.h. $A_1)
                      (Sequent Γ $A_1 $A_1)))
             (i.h.A2 (&rull:dotted
                      (i.h. $A_2)
                      (Sequent Γ $A_2 $A_2)))
             (weaken1 (&rull:dotted
                       $weaken
                       i.h.A1
                       (Sequent
                        Γ (&conj $A_1 $A_2) $A_1 $A_1)))
             (weaken2 (&rull:dotted
                       $weaken
                       i.h.A2
                       (Sequent
                        Γ (&conj $A_1 $A_2) $A_2 $A_2))))
        (Ul (Li (&= $A (&conj $A_1 $A_2)) ", 那么"
                (MB (state-render
                     (<< (initialize
                          (sequent
                           (list Γ `(conj ,$A_1 ,$A_2))
                           `(conj ,$A_1 ,$A_2)))
                         (CONJR 0)
                         ((CONJL1 1) 0)
                         ((CONJL2 1) 1)
                         )))
                "其中左侧省略号我们可以使用"
                (MB weaken1)
                "补完, 右侧省略号可以使用"
                (MB weaken2)
                "补完. {译注: 原文写的是错的, "
                "整个结构都乱了.}"))))
   (P "identity定理是每个单独联结词的局部完备性质的全局版本. "
      "局部完备性表明一个联结词可以被重新验证, "
      "根据一个给予我们使用它的许可的证明, "
      "这直接对应于" (Sequent $A $A)
      ". 我们可以辨认出局部扩展其实体现在了"
      "identity定理的归纳证明的每个情形之中.")
   (H3. "可推导性与可容许性的对比")
   (P "我们称一个规则是" (Em "可推导的 (derivable)")
      ", 如果其在演算之中拥有一个封闭形式的推导. "
      "例如, 以下规则"
      (MB (&rule
           (Sequent Γ $A)
           (Sequent Γ $B)
           (Sequent
            Γ (&neg (@conj $A $B)) $C)))
      "是可推导的, 因为其有如下推导"
      (let* ((Ld (&rull
                  $conjR
                  (Sequent Γ $A)
                  (Sequent Γ $B)
                  (Sequent Γ (&conj $A $B))))
             (Rd (&rull
                  $falsehoodL
                  (Sequent Γ $falsehood $C))))
        (MB (&rull $implL
                   Ld Rd
                   (Sequent
                    Γ (&neg (@conj $A $B)) $C))))
      "其中我们省略了一些我们并不打算使用的前件. "
      "可推导规则的良好性质在于其在我们的语言"
      "或者逻辑的任意扩展之中也会是可推导的, "
      "只要既存的联结词的意义并不改变 "
      "(因而联结词的规则不会改变)."
      (Blockquote
       (Em "可推导规则: 一旦有效, 总是有效.")))
   ((tcomment)
    "其实严格来说以上的不是可推导规则, "
    "因为如果我们试图进行推导, 会得到"
    (MB (state-render
         (<< (initialize
              (sequent
               (list Γ `(-> (conj ,$A ,$B) bot))
               $C))
             ((IMPLL 1) 0)
             ((FALSEHOODL 2) 1)
             (CONJR 0)
             )))
    "然后我们发现我们需要弱化, "
    "但是弱化只是可容许的, 不是可推导的. "
    "所以, 严格来说, 以下才是可推导规则:"
    (MB (&rule
         (Sequent
          Γ (&neg (@conj $A $B)) $A)
         (Sequent
          Γ (&neg (@conj $A $B)) $B)
         (Sequent
          Γ (&neg (@conj $A $B)) $C)))
    "不过, 或许作者只是懒得写了.")
   (P "另一方面, identity定理体现了一个(没有前提的)"
      (Em "可容许规则 (admissible rule)") "."
      (MB (&rull:dotted
           $id:rule
           (Sequent Γ $A $A)))
      "区别在于, 可容许规则的每个实例都有一个推导, "
      "但对于不同的实例, 这个推导可能并不相同. "
      "可容许规则是通过元理论推理确立的, "
      "这意味着每当我们扩展语言时, 都必须重新考虑它."
      (Blockquote
       (Em "可容许规则: 一证再证.")))
   (P "除了弱化 (它表达的是我们不必使用某个前件) 之外, 还有"
      (Em "收缩 (contraction)")
      ", 它表达的是我们可以多次使用某个前件. "
      "这意味着一个前件只要有一份就足够了.")
   ((tcomment)
    "恒等规则, 弱化规则, 收缩规则都是可容许规则, 但不是可推导规则.")
   ((theorem #:n "3")
    (B "收缩. ")
    "如果" (Sequent Γ $A $A $C) ", 那么"
    (Sequent Γ $A $C) ". 简而言之, 即"
    (MB (&rull:dotted
         $contract
         (Sequent Γ $A $A $C)
         (Sequent Γ $A $C)))
    "是可容许的.")
   ((proof)
    "每当" $A "的两份复制的其中一份在给定的推导中用到, "
    "我们就只是使用另一份. 形式化地, "
    "这是对于推导的结构施行归纳. "
    "就和弱化的证明一样, 我们注意到推导的结构"
    "在这一过程中不会发生改变.")
   ((tcomment)
    "这里说的其中一份和另一份是固定的. "
    "另外, 这个证明也依赖于自底而上时, "
    "前件列表是单调递增的.")
   (H3. "切的可容许性")
   (P "切定理 (cut theorem) 是逻辑最基本的性质之一. "
      "由于它的核心地位, 我们将花一些时间来讨论它的证明. "
      "在课上, 我们是逐步建立起这个证明及其所需的归纳原理的; "
      "这里我们按照数学中的惯例, 直接给出最终结果. "
      "这个证明适合在逻辑框架中形式化; "
      "细节可参见授课教师的一篇论文Pfenning [2000].")
   ((theorem #:n "4")
    (B "切的可容许性. ")
    "如果" (Sequent Γ $A) "且" (Sequent Γ $A $C)
    ", 那么" (Sequent Γ $C) ". 换言之, 即"
    (MB (&rull:dotted
         $cut
         (Sequent Γ $A)
         (Sequent Γ $A $C)
         (Sequent Γ $C)))
    "是可容许的.")
   ((proof)
    "根据" $A ", " (Sequent Γ $A)
    "的推导" $D:script ", 以及"
    (Sequent Γ $A $C)
    "的推导" $E:script
    "的结构上的嵌套归纳. "
    
    )
   (H3. "切消")
   (P "Gentzen对于相继式演算的原始呈现包括了cut的推理规则, "
      "并且identity允许对于任意的命题施行. "
      "{译注: 根据后文来看, Frank Pfenning"
      "心中当然是知道这个演算还要带上弱化和收缩作为原始规则. "
      "至于交换规则, 它融入了我们对相继式的表示之中.} "
      "对于这个系统我们记" (SequentCut Γ $A)
      ", 其就像" (Sequent Γ $A) ", 但是具有额外规则"
      (MB (&rull $cut
                 (SequentCut Γ $A)
                 (SequentCut Γ $A $C)
                 (SequentCut Γ $C)))
      "这种演算的优点在于其更直接地"
      "对应于完全一般的自然演绎, 而非验证. "
      "这是因为和在自然演绎一样, "
      "切规则使我们可以从现有的假设" Γ
      "出发证明任意另一个命题" $A
      " (左前提), 然后在证明的其余部分把这个"
      $A "当作额外的假设来使用 (右前提). "
      "它的缺点是, 很难把它看作是用推理规则刻画联结词的意义, "
      "因为有了切规则, " $C
      "的意义可能依赖于任意其他命题"
      $A "的意义 (" $A "甚至可能以" $C
      "为子公式). 为了清楚地区分这两种演算, "
      "我们给出的那种演算有时称为无切相继式演算, "
      "而Gentzen的演算则称为带切的相继式演算. "
      "连接两者的定理称为切消 (cut elimination): "
      "对于带切相继式演算中的任何推导, "
      "都存在同一相继式的无切推导. "
      "证明是对推导结构的直接归纳, "
      "只在一个关键的地方要用到切定理.")
   ((theorem #:n "5")
    (B "切消. ")
    "如果" $D:script "是" (SequentCut Γ $C)
    "的一个演绎, 其可能用到了" $cut
    "规则, 那么存在一个对于" (Sequent Γ $C)
    "的无切演绎" $D:script^ ".")
   ((proof)
    "对于" $D:script "的结构进行归纳. "
    "对于每一种情形, 我们诉诸于所有前提上的归纳假设, "
    "然后应用相同的规则于结果. 唯一有趣的情形是遇到"
    $cut "规则的情形."
    (MB (&= $D:script
            (&rull
             $cut
             (label $D:script_1
                    (SequentCut Γ $A))
             (label $D:script_2
                    (SequentCut Γ $A $C))
             (SequentCut Γ $C))))
    (MB (set-attr*
         (&Table
          ((: "无切的" (Sequent Γ $A))
           (: "根据" $D:script_1 "上的归纳假设"))
          ((: "无切的" (Sequent Γ $A $C))
           (: "根据" $D:script_2 "上的归纳假设"))
          ((Sequent Γ $C)
           "根据定理4, 即切的可容许性"))
         'columnalign "left right"
         'width "100%")))
   ((tcomment)
    "这里有一些需要注意的地方. "
    "首先, 原文定理的表述其实是"
    (Q "存在一个对于" (SequentCut Γ $C)
       "的无切演绎" $D:script^)
    ". 但是, 斟酌再三之后, "
    "译者认为这是Frank Pfenning的笔误, "
    "而其心中所想正是目前译者修正的版本. "
    "(希望读者意识到这并非空穴来风.) "
    "另外, 作者证明里一笔带过的部分, "
    "需要用到之前证明的诸可容许性质.")
   (H3. "总结")
   (P "我们来总结一下相继式演算的规则, 其中可容许规则用虚线标出. "
      "在演算的某些版本中, 比如Gentzen [1935] 最初的版本, 这些规则是原始规则. "
      "它们在不含这些规则的演算中是可容许的, "
      "这一事实是一个例子, 说明蛋糕可以既留着, 又吃掉 {译注: 英语谚语"
      (Q "you can't have your cake and eat it, too")
      "的反用, 意即鱼与熊掌可以兼得.}.")
   (P (B "留着蛋糕: ")
      "如果你想在相继式演算之中, 或者关于相继式演算, "
      "推导一个定理, 你可以自由地使用切和恒等. "
      "这是因为这些规则是可容许的: "
      "结论的推导是存在的, "
      "尽管它可能比使用切的那个推导长得多.")
   (P (B "吃掉蛋糕: ")
      "如果你想在相继式演算之中, 或者关于相继式演算, "
      "推导一个定理, 你并不需要考虑切规则或一般的恒等规则. "
      "这是因为每个可推导的相继式都可以不用二者中的任何一个而推导出来. "
      "如果你想设计甚至实现系统的搜索过程, 这一点尤其有用, "
      "因为切作为一条规则, 会引入一个任意的命题" $A
      ", 因而产生的分支极多. 如前所述, 除了这条规则之外, "
      "其他所有规则都满足子公式性质, "
      "只是把你试图证明的相继式中的命题分解开来.")
   (MB (set-attr*
        (&Table
         ((&rull:dotted
           $cut
           (Sequent Γ $A) (Sequent Γ $A $C)
           (Sequent Γ $C))
          $ (&rull:dotted
             $id:rule
             (Sequent Γ $A $A)))
         ((&rull:dotted
           $weaken
           (Sequent Γ $C)
           (Sequent Γ $A $C))
          $ (&rull:dotted
             $contract
             (Sequent Γ $A $A $C)
             (Sequent Γ $A $C)))
         ($ (&rull
             $id:rule*
             (Sequent
              Γ $P $P)) $)
         ((&rull
           $conjR
           (Sequent Γ $A)
           (Sequent Γ $B)
           (Sequent Γ (&conj $A $B)))
          $ (split8
             (&rull
              $conjL1
              (Sequent Γ (&conj $A $B) $A $C)
              (Sequent Γ (&conj $A $B) $C))
             (&rull
              $conjL2
              (Sequent Γ (&conj $A $B) $B $C)
              (Sequent Γ (&conj $A $B) $C))))
         ((&rull
           $implR
           (Sequent Γ $A $B)
           (Sequent Γ (&impl $A $B)))
          $ (&rull
             $implL
             (Sequent
              Γ (&impl $A $B) $A)
             (Sequent
              Γ (bra0 (&impl $A $B))
              $B $C)
             (Sequent
              Γ (&impl $A $B) $C)))
         ((split8
           (&rull
            $disjR1
            (Sequent Γ $A)
            (Sequent Γ (&disj $A $B)))
           (&rull
            $disjR2
            (Sequent Γ $B)
            (Sequent Γ (&disj $A $B))))
          $ (&rull
             $disjL
             (Sequent
              Γ (bra0 (&disj $A $B))
              $A $C)
             (Sequent
              Γ (bra0 (&disj $A $B))
              $B $C)
             (Sequent
              Γ (&disj $A $B) $C)))
         ((&rull $truthR
                 (Sequent Γ $truth))
          $ (: "(没有" $truthL "规则)"))
         ((: "(没有" $falsehoodR "规则)")
          $ (&rull
             $falsehoodL
             (Sequent
              Γ $falsehood $C))))
        'columnalign "right center left"
        'rowspacing "6ex"))
   (P "和上一讲一样, 我们给一些冗余的前件加了[括号], "
      "但如果去掉它们, 就会破坏与验证之间的紧密联系.")
   (H3 "参考文献")
   
   (H2. "证明和验证")
   (H3. "引论")
   (P "逻辑基础的验证主义进路用各个联结词的引入规则来解释其意义, "
      "再由引入规则为消去规则提供辩护. "
      "那么, 一个命题的意义又是什么呢? 它由该命题的验证给出, "
      "而验证本质上是把各个联结词的意义复合起来, "
      "因为一个验证仅由引入 (自底向上阅读) "
      "和经过辩护的消去 (自顶向下阅读) 构建而成. "
      "验证的重要之处在于, 它只由我们试图证明的命题的子公式组成.")
   (P "一般的证明没有这一性质, 因为通过证明"
      (&true $A) "和" (&true (&impl $A $C))
      "来证明" (&true $C)
      "是完全合法的, 在这种情况下" $A "在" $C
      "的证明中充当了某种引理.")
   (P "但是, 是否每个真命题都有一个验证, 反之亦然? "
      "如果不是, 我会说验证主义进路就失败了, 或者至少岌岌可危. "
      "我们已经用局部性质试过水, 并为每个联结词确立了和谐性, "
      "但这并不自动蕴涵这一全局性质.")
   (P "对验证主义者 (包括我自己) 来说幸运的是, 这一性质确实成立, "
      "而且我们现在已经有了在数学上证明它的工具. "
      "核心技术是对推导结构的归纳 (也称为规则归纳), "
      "而我们所利用的核心性质是上一讲证明的切的可容许性.")
   (P "我们依次证明以下定理:"
      (Ol (Li "如果" (&true $A) ", 那么"
              (Sequent (&succ $A)) ".")
          (Li "如果" (Sequent (&succ $A))
              ", 那么" (&ver $A) ".")
          (Li "如果" (&ver $A) ", 那么"
              (&true $A) "."))
      "这些定理合在一起表明, 从可证明性的角度来看, "
      "自然演绎, 相继式演算和验证这三个系统是完全一致的. "
      "当然, 证明的结构 (我们非常关心它, 因为它们与程序相关) "
      "在这三个系统中是大不相同的.")
   (P "由" (&true $A) "走到" (&ver $A)
      "的这一性质常被称为" (Em "规范化")
      ", 因为我们可以把"
      (&ver $A) "的推导看作" (&true $A)
      "的证明的一种规范形式. "
      "这在一定程度上指的是这样一个观察: "
      "一个验证不能被(局部地)归约.")
   (H3. "从自然演绎到相继式演算")
   (P "我们来说明如何把任意一个自然演绎翻译到相继式演算. "
      "这有时被称为"
      (Em "相继式演算相对于自然演绎的完全性")
      ". 如果我们把自然演绎理解为定义了(直觉主义的!)真, "
      "那么就可以把它简称为"
      (Em "相继式演算的完全性") ".")
   (P "提醒一下, 这个相继式演算不包含切规则, "
      "并且只包含对于原子命题而言的恒等规则. "
      "作为弥补, 我们已经证明了以下性质的可容许性:"
      (MB (split16
           (&rull:dotted
            $cut
            (Sequent Γ $A)
            (Sequent Γ $A $C)
            (Sequent Γ $C))
           (&rull:dotted
            $id:rule
            (Sequent Γ $A $A))))
      (MB (split16
           (&rull:dotted
            $weaken
            (Sequent Γ $C)
            (Sequent Γ $A $C))
           (&rull:dotted
            $contract
            (Sequent Γ $A $A $C)
            (Sequent Γ $A $C))))
      "正因为已知它们是可容许的, "
      "当我们想构造一个相继式推导时就可以自由地使用它们.")
   (P "在自然演绎和相继式演算中, "
      "我们都从假定出发进行推理: "
      "在自然演绎中是" (Em "假设")
      ", 在相继式中是" (Em "前件")
      ". 我们需要在定理的陈述中把它们考虑进来, "
      "上面无条件的版本则作为特例由此得出. "
      "在今天的各个定理的陈述中, 我们把"
      (&cm (&true $A_1) $..h (&true $A_n))
      "简写为" (&true Γ) ", 其他判断也类似. "
      "对于相继式, 我们一般省略显式的"
      (Q "前件") "和" (Q "后件") "判断.")
   ((theorem #:n "1")
    (B "从自然演绎到相继式演算. ")
    "如果" (walk (&true Γ) (label $D:script (&true $A)))
    ", 那么" (Sequent Γ $A) ".")
   ((proof)
    "根据" $D:script "上的规则归纳. "
    "我们会呈现一些具有代表性的情形; "
    "而剩下的情形则具有类似的模式."
    (Ul (Li (MB (&= $D:script
                    (&rull
                     $conjI
                     (walk (&true Γ)
                           (label $D:script_1 (&true $A_1)))
                     (walk (&true Γ)
                           (label $D:script_2 (&true $A_2)))
                     (&true (&conj $A_1 $A_2)))))
            "其中" (&= $A (&conj $A_1 $A_2))
            ". 在这种情形下, 我们仅需将归纳假设应用于"
            $D:script_1 "和" $D:script_2
            ", 然后以合取的右规则模拟合取引入."
            (MB (&rull
                 $conjR
                 (label (&IH $D:script_1)
                        (Sequent Γ $A_1))
                 (label (&IH $D:script_2)
                        (Sequent Γ $A_2))
                 (Sequent Γ (&conj $A_1 $A_2)))))
        (Li (MB (&= $D:script
                    (&rull
                     $conjE1
                     (walk (&true Γ)
                           (label $D:script^
                                  (&true (&conj $A $B))))
                     (&true $A))))
            "又一次, 我们应用归纳假设以构造一个相继式证明."
            (MB (walk (label (&IH $D:script^)
                             (Sequent Γ (&conj $A $B)))
                      $..v
                      (Sequent Γ $A)))
            "我们注意到我们现在还没有一条规则用以完成这个证明! "
            "这应该并不令人意外, "
            "因为在我们构造相继式演算时, "
            "我们将自然演绎的消去规则翻译为了"
            "相继式演算中的左规则. "
            "但是, 这里的" (&conj $A $B)
            "出现在相继式的右侧." (Br)
            "幸运的是, 我们拥有一些强大的原理, "
            "而这里有用的是切的可容许性, "
            "这能够让合取出现在相继式的左侧."
            (MB (&rull:dotted
                 $cut
                 (label (&IH $D:script^)
                        (Sequent Γ (&conj $A $B)))
                 (walk $..v
                       (Sequent Γ (&conj $A $B) $A))
                 (Sequent Γ $A)))
            "现在我们可以完成这个(推导的)构造, "
            "左规则后面跟着(可容许的)identity规则."
            (MB (&rull:dotted
                 $cut
                 (label (&IH $D:script^)
                        (Sequent Γ (&conj $A $B)))
                 (&rull
                  $conjL1
                  (&rull:dotted
                   $id:rule
                   (Sequent Γ (&conj $A $B) $A $A))
                  (Sequent Γ (&conj $A $B) $A))
                 (Sequent Γ $A))))
        (Li $D:script "继续处理标记以" $u "的假设" $A
            "的使用. 二维的记号在这里有些令人尴尬, "
            "但是在这种情形之下该假设是" Γ "的一部分."
            (MB (&= $D:script (assume $u (&true $A))))
            "其中" (&= Γ (tu0 Γ^ (assume $u (&true $A))))
            ". 然后, 我们可以构造"
            (MB (&rull:dotted
                 $id:rule
                 (Sequent Γ^ $A $A)))
            "{译注: 尚且不是很明白, 先记着吧.}")
        (Li (MB (&= $D:script
                    (&rull
                     $falsehoodE
                     (walk Γ (label $D:script^
                                    (&true $falsehood)))
                     (&true $A))))
            "然后我们可以构造以下推导, 这和"
            $conjE1 "的情形是类似的:"
            (MB (&rull:dotted
                 $cut
                 (label (&IH $D:script^)
                        (Sequent Γ $falsehood))
                 (&rull
                  $falsehoodL
                  (Sequent Γ $falsehood $A))
                 (Sequent Γ $A))))))
   (H3. "从相继式演算到验证")
   (P "当我们把相继式演算的推导翻译成验证时, "
      "又一次需要应对这一事实: "
      "左规则是消去规则的逆转. "
      "不过, 一旦理解了这一点, "
      "证明中的各个情形并不太难. "
      "关键在于, 我们不必考虑切或一般的恒等规则 "
      "(也不必考虑弱化或收缩规则), 因为它们都"
      (Q "只不过") "是可容许的.")
   ((theorem #:n "2")
    (B "从相继式演算到验证. ")
    "如果"
    (label $D:script
           (Sequent Γ $A))
    ", 那么"
    (walk (&use Γ)
          (label $E:script
                 (&ver $A))) ".")
   ((proof)
    "根据" $D:script "上的归纳. 又一次, "
    "我们仅仅是展示了一些具有代表性的情形."
    (Ul (Li (MB (&= $D:script
                    (&rull
                     $conjR
                     (label $D:script_1
                            (Sequent Γ $A_1))
                     (label $D:script_2
                            (Sequent Γ $A_2))
                     (Sequent Γ (&conj $A_1 $A_2)))))
            "其中" (&= $A (&conj $A_1 $A_2))
            ". 然后, 我们可以诉诸于归纳假设两次, 并以"
            $conjI "构造一个验证."
            (MB (&rull
                 $conjI
                 (walk (&use Γ)
                       (label (&IH $D:script_1)
                              (&ver $A_1)))
                 (walk (&use Γ)
                       (label (&IH $D:script_2)
                              (&ver $A_2)))
                 (&ver (&conj $A_1 $A_2)))))
        (Li (MB (&= $D:script
                    (&rull
                     $conjL1
                     (label $D:script_1
                            (Sequent
                             Γ^ (&conj $B_1 $B_2) $B_1 $A))
                     (Sequent
                      Γ^ (&conj $B_1 $B_2) $A))))
            "其中" (&= Γ (tu0 Γ^ (&conj $B_1 $B_2)))
            ". "
            )
        )
    )
   (H3. "从验证到证明")
   
   (H3. "经典相继式演算")
   
   (H3. "结论")
   
   (H3 "参考文献")
   
   (H2 "Rec4: 规则归纳")
   (H2. "从证明系统到编程语言")
   (H3. "引论")
   (P "我们已经看到逻辑与计算之间"
      "存在很强的对应关系, 如下表所示:"
      (MB (&Table
           ("直觉主义逻辑" "计算")
           ("命题" "类型")
           ("引入规则" "构造子")
           ("消去规则" "解构子")
           ("证明" "程序")
           ("证明归约" "计算步骤")))
      "这让我们很有信心: 我们设计逻辑规则和"
      "计算规则的方式有坚实的哲学基础. 这种影响是双向的. "
      "例如, Prawitz [1965] "
      "那本重要的自然演绎著作固然有种种优点, "
      "但在Howard [1969] 发现两者的对应之后, "
      "本可以借用Church [1936] 的" $lambda
      "演算的记号和概念, 改写得更加优雅.")
   (P "尽管有这种很强的对应和相互影响, 我们也必须注意到一些差异. "
      "今天我们研究三个差异中的两个, 另一个留到下一讲."
      (Ol (Li "证明归约, 尤其是我们迄今只用局部归约来看待它的方式, "
              "只要某个联结词的引入后面紧跟着它的消去, 就可以使用. "
              "用编程语言的话说, 这对应于把解构子直接作用于构造子. "
              "但编程语言需要更多: 我们还需要规定一种归约的"
              (Q "策略") "或" (Q "纪律")
              ", 让计算以可预测的方式进行. "
              "这是因为我们非常关心计算的代价, "
              "比如时间或空间上的代价, "
              "而在直觉主义数学的早期, 这并不怎么受关注.")
          (Li "对于编程语言, 我们必须决定计算的哪些结果可以直接观察, 哪些不可以. "
              "几乎所有语言, 包括ML或Haskell这样的函数式语言, "
              "都对于函数采取外延观点, "
              "也就是说我们不能直接观察函数的结构. "
              "我们只能应用函数, 再观察其结果. "
              "另一方面, 布尔值或自然数这类具体类型的值"
              "是可以直接观察的, 因而本质上是内涵的. "
              "证明论中也有相应的概念, "
              "我们会在课程后面再回到它们. "
              "{译注: 我感觉这里的叙述和我的直觉是截然相反的.}")
          (Li "类型和程序都会用到递归, "
              "而我们还没有从证明论的角度考虑过递归. "
              "我们把对它们的研究推迟到下一讲, "
              "不过在本讲结尾会朝这个方向迈出最初的几步.")))
   (H3. "归约")
   (P "回忆一下局部归约的步骤, "
      "我们于证明项上将其写成"
      (&--> $M $M^) "."
      (MB (&Table
           ($ "归约" $ "类型" "命题")
           ((App (@Lam $x $M) $N)
            $-->
            (subst $N $x $M)
            (&-> $A $B) (&impl $A $B))
           ((&fst (tupa0 $M $N))
            $--> $M
            (&c* $A $B) (&conj $A $B))
           ((&snd (tupa0 $M $N))
            $--> $N $ $)
           ((&case (&inl $M) $x $N $y $P)
            $--> (subst $M $x $N)
            (&+ $A $B) (&disj $A $B))
           ((&case (&inr $M) $x $N $y $P)
            $--> (subst $M $y $P) $ $)
           ($unit $ "没有归约"
            $Unit $truth)
           ((&abort $M) $ "没有归约"
            $Void $falsehood)))
      "{译注: 其实最后两行我也不太明白, "
      "我理解其义, 但是不觉得放在这里很合适.} "
      $unit "之所以没有归约, 是因为类型"
      $Unit "没有解构子. " (&abort $M)
      "之所以没有归约, 是因为类型"
      $Void "没有构造子.")
   (P "如果将归约想成是项上的二元判断, "
      "那么以上表格中的规则就都是公理, "
      "意即其为没有前提的规则. "
      "这些公理本身还不足以定义计算. "
      "例如, 在定义"
      
      )
   (H3. "观察")
   
   (H3. "归约和值")
   
   (H3. "自然数")
   
   (H3 "参考文献")
   
   (H2. "自然数")
   (H3. "引论")
   (H3. "归纳")
   (H3. "自然数的相等")
   (H3. "相等是自反的")
   (H3. "相等的可判定性")
   (H3. "局部证明归约")
   (H3. "原始递归")
   (H3. "归纳的证明项")
   
   (H2 "Rec 5: 编程语言的动态语义")
   (H2. "延续")
   (H2. "谓词演算")
   (H2 "期中考试")
   (H2. "命题定理证明")
   (H3. "引论")
   (P "到目前为止我们介绍的相继式演算与自然演绎, "
      "或者更具体地说, 与验证, 保持着紧密的对应关系. "
      "由此带来的一个后果是前件的持久性: "
      "一个假设一旦在推导过程中被引入, "
      "它在这一点之上的任何相继式中都始终可用. "
      "这在一个基础性的演算中是合适的, "
      "但对证明搜索来说并不理想, "
      "因为规则可以一遍又一遍地被应用, 却未必取得进展. "
      "因此, 我们先构造第二个相继式演算, 再构造第三个, "
      "以便通过减少证明搜索中不必要的选择, "
      "使自底向上搜索证明的过程更加高效. "
      "借助先前建立的相继式演算与验证式自然演绎之间的联系, "
      "本讲因而也将给出一种更高效地构造自然演绎证明的方法.")
   (P "本讲标志着我们开始偏离此前各讲的路线. "
      "宽泛地说, 此前各讲关注的是理解什么是构造性证明, "
      "以及有了这样一个证明之后能从中读出什么或用它做什么. "
      "现在我们开始转向这样一个问题: "
      "一开始要如何找到这样一个证明.")
   (P "更有野心地说, 我们要找的是直觉主义命题逻辑的一个判定过程. "
      "具体来说, 我们想证明对于每个命题" $A
      ", 要么" (Sequent $A)
      ", 要么并非" (Sequent $A)
      ". 凭经验, 我们猜想这可以通过对" $A
      "归纳来证明, 但这会因为种种原因失败. "
      "我们需要以某种方式把它推广, "
      "去证明对于每个相继式, 要么" (Sequent Γ $A)
      ", 要么并非如此. 然而这也有它自己的问题, "
      "因为规则的前提可能比结论更大, "
      "所以不清楚该怎样应用归纳假设.")
   (P "有几种可能的出路. 一种是自底向上地构造推导, "
      "一旦某个证明目标 (即某个相继式) 重复出现就宣告失败. "
      "在这种情况下, 继续这次尝试已没有意义, 我们可以回溯. "
      "这种技术称为循环检测. 这里还有更多需要考虑的东西, "
      "我们将在下一讲中讨论.")
   (P "另一种途径是写出一组新的规则, 使得 "
      "(a) 我们(在新演算中)能推导出的一切也都能"
      "在相继式演算中推导出来 (它是可靠的), "
      "(b) 能在相继式演算中推导出的一切"
      "也都能在新演算中推导出来 (它是完全的), 以及 "
      "(c) (新演算中)所有规则的前提都比结论更小, "
      "从而对证明的搜索会终止. 这里的"
      (Q "更小") "是指按照某种良基度量, "
      "所谓良基度量, 我们指的是这样一种度量: "
      "其中任何严格递减的元素链最终都必然到达一个极小元.")
   (P "这一途径由Dyckhoff "
      "{译注: 原文此处为" (Q "by ?")
      ", 是一个未解析的引用; "
      "据下文, 指的是Dyckhoff的工作.} "
      "针对命题演算提出, 它就是本讲的主题. "
      "我们分两步来做: 第一步, "
      "把几乎所有规则改写成前提比结论更小的形式, "
      "从而把证明搜索可能不终止的原因单独分离出来; "
      "第二步, 进一步细化规则以避开这个问题. "
      "结果是一个优美的演算, Dyckhoff称之为无收缩的, "
      "因为其中没有收缩规则, 而且, "
      "每条左规则的主公式都在规则应用中被消耗掉, "
      "而不是被复制到任何前提中, "
      "所以我们永远不会重复推理 "
      "(如果有收缩规则, 就可能会重复推理).")
   (P "在这个过程中, 我们必须接受我们能找到的推导的集合受到了限制. "
      "这又意味着, 如果我们用定理证明来合成给定类型的程序, "
      "就会错过一些可能的程序. 作为交换, "
      "我们能够判定一个公式是否为真 (当然是在直觉主义的意义下).")
   (H3. "一种更加受限的相继式演算")
   
   (H2 "Rec6: 古典逻辑和谓词演算")
   (H2. "逆转")
   (H3. "引论")
   (P "无收缩相继式演算可以被视为描述了"
      "直觉主义命题逻辑的一个判定过程. "
      "这很好! 但一旦我们有一个包含许多前件的相继式, "
      "就会面临许多可以应用的规则选择. "
      "除非我们以某种方式进行" (Q "优化")
      ", 否则对于每一个试图证明的相继式, "
      "我们都不得不尝试所有的选择. 事实证明, "
      "除了非常小的例子之外, 这样做是不可行的.")
   (P "幸运的是, 有些规则具有这样的性质: "
      "我们可以始终应用它们而无需考虑其他替代方案. "
      "粗略地说, 这是因为只要结论是可证的, 所有前提也都是可证的. "
      "由于规则可以有许多不同的表述形式, "
      "我们不将此视为规则的性质, 而是联结词的性质. "
      "我们说一个联结词在右侧是可逆的, "
      "如果我们总是可以对该联结词应用右规则而无需考虑其他替代方案, "
      "并且在搜索过程中仍然保持完备性. 对称地, "
      "如果我们总是可以应用一个联结词的左规则并从相继式中移除主公式, "
      "则称该联结词在左侧是可逆的.")
   (P "因此, 策略是以确定性的方式分解相继式右侧和左侧所有可逆的联结词, "
      "直到我们遇到一个最终必须做出选择的情况. "
      "当存在多个选择时, 我们可能需要按某种顺序逐一尝试, 并在必要时进行回溯.")
   (P "正如我们在本课程中大多数时候所做的那样, "
      "我们通过一组限制性规则来捕捉这一策略. "
      "当尝试自底向上地用这些规则构造推导时, "
      "我们应当被迫遵循这一策略.")
   (P "我们将逐步发展这一内容, "
      "以便了解判断的各个组成部分从何而来. "
      "为简单起见, 我们不使用无收缩相继式演算, "
      "而是使用不含蕴涵 (implication) 精化的限制性相继式演算.")
   (H3. "限制性相继式演算")
   
   (H2. "certification")
   (H3. "引论")
   (P "我们在本讲开始时实现了一个"
      "基于第15讲中开发的带循环检测的逆转演算的判定过程. "
      "相应的实时代码可以在loop.sml中找到. "
      "这里没有本质上的新概念, "
      "只是一些关于将规则转化为代码这一过程的即兴思考, "
      "这些内容很难在讲义中传达.")
   (P "本讲的概念部分涉及认证. 在过去几十年中, "
      "谓词演算及更丰富的类型论的可证明性判定过程和定理证明器, "
      "采用了越来越有效和高效的实现方法. "
      "因此, 它们变得越来越难以证明其正确性, "
      "相应地也越来越不值得信赖. "
      "尤其在定理证明领域, 这是一个不可容忍的局面, "
      "因为我们依赖逻辑恰恰是为了获得保证!")
   (P "解决这一困境的途径是认证. "
      "我们设计定理证明器, 使其不仅返回是或否的答案, "
      "还返回一个可以独立检验的证书. "
      "在最简单的情况下, 这个证书是一个证明, "
      "我们可以为其编写一个直截了当的证明检查器, "
      "希望它比证明器本身简单得多. "
      "如果证明器返回" (Q "否")
      ", 情况就更加复杂了, "
      "因为证明不存在证明比展示一个证明要困难得多. "
      "对于广泛使用的系统, 如SAT求解器, "
      "这已经成为一个丰富而有趣的研究方向. "
      "在更一般的系统中, "
      "这一问题已在逻辑框架中得到研究 [Pfenning, 2001]. "
      "事实上, ML (即元语言) 的类型系统的起源, "
      "正是为了为定理证明器提供一个小型的可信核心 "
      "[Gordon et al., 1978].")
   (P "在本讲中, 我们考察如何对相继式演算进行增强, "
      "使其能够计算自然演绎的证明项, "
      "我们将自然演绎作为" (Q "金标准")
      ", 并且这些证明项可以由一个"
      "小型且简单的双向类型检查器来检验. "
      "各种改进 (如逆转演算, 聚焦演算, "
      "无收缩相继式演算, 以及它们的组合和进一步的改进) "
      "都可以基于相同的思想产生证明对象. "
      "你将在未来的作业中探索这一内容.")
   
   (H2 "Rec 7: 逆转")
   (H2. "聚焦")
   (H2. "逻辑编程")
   (H3. "引论")
   (P "判断及其定义性推理规则扮演着多重角色. "
      "其一, 我们用它们来定义真性和验证等基本概念. "
      "其二, 我们用它们来表达基本的算法思想, "
      "例如双向类型检查或直觉主义命题逻辑的判定过程. "
      "在后一种情形中, 我们通常自底向上地解读规则, "
      "并从中提取出函数式实现. 更形式化地说, "
      "这种函数式实现就是关于该判断及其规则的直觉主义证明的计算内容.")
   (P "现在我们将第二个角色进一步推进: 我们定义一种编程语言, "
      "其中按照推理规则构造推导即为计算的基本概念. "
      "证明的构造必须遵循一种固定的策略, 否则程序的计算行为将不可预测. "
      "这与证明归约和计算步骤之间的关系相呼应: "
      "后者同样必须遵循固定的策略才能产生可预测的结果.")
   (P "通过证明搜索来运行的这类语言被称为逻辑编程语言. "
      "它们大致可分为反向链接 "
      "(如Prolog [Kowalski, 1988, Colmerauer and Roussel, 1993]) "
      "和正向链接 (如Datalog [Maier et al., 2018]) 两类. "
      "这两者具有相当不同的特征, 我们将依次加以考察. "
      "在本讲中, 我们讨论反向链接与Prolog.")
   (P "现在我们来考察如何将一组推理规则解释为程序, "
      "其中涉及的各种设计决策.")
   (H3. "目标导向的证明构造")
   (P "我们将用一些非常简单的程序来刻画证明构造"
      "在反向链接逻辑编程语言中是如何进行的, "
      "以及其所涉及的基本概念. "
      "让我们考虑判断" (&plus $x $y $z)
      ", 其表达了" (&= (&+ $x $y) $z)
      ", 对于自然数的unary表示而言. "
      "unary自然数由" $0 "和对于自然数" $x
      "的后继" (&s $x) "定义而来."
      (MB (split16
           (&rull $p0 (&plus $0 $y $y))
           (&rull $ps (&plus $x $y $z)
                  (&plus (@s $x) $y (@s $z)))))
      "我们可以从提出以下问题开始."
      (MB (&?- (&plus (@s $0) (@s (@s $0))
                      (@s (@s (@s $0))))))
      "其会将这个" (Em "查询 (query)")
      "按照规则给出的次序去匹配规则的结论. "
      "这个查询不会是" (&plus $0 $y $y)
      "的一个实例, 因为" (&!= $0 (&s $0))
      ", 于是" $p0 "立即就会失败, "
      "然后我们就会开始尝试" $ps
      ". 这个结论在" (Em "替换")
      (enum (&= $x $0) (&= $y (&s (@s $0)))
            (&= $z (&s (@s $0))))
      "下可以匹配我们的目标. "
      "{译注: 原文这里的" $z "写错了.} "
      "因此, 我们的部分推导看起来会是"
      (MB (walk $..v
                (&rull $ps
                       (&plus $0 (@s (@s $0)) (@s (@s $0)))
                       (&plus (@s $0) (@s (@s $0))
                              (@s (@s (@s $0)))))))
      
      )
   (H2 "Rec8: Prolog")
   (H2. "一个元循环解释器")
   (H2. "目标栈")
   (H3. "引论")
   (P "我们已经强调了高层规则描述的核心作用: "
      "一方面, 它们足够抽象, 可以支持正确性的形式化证明; "
      "另一方面, 它们又足够具体, 可以支持实现 "
      "(无论是直接用逻辑编程还是间接用函数式编程). "
      "今天, 我们将遇到这方面的另一个例子, "
      "同时也会练习规则归纳.")
   (P "当我们把证明归约作为计算的基本机制来研究时, "
      "我们从证明论所提供的局部归约出发, "
      "仔细地发展了一套小步归约的概念, "
      "使其满足保持性, 进展性和确定性. "
      "第19讲中的元循环解释器并不完全满足这些性质, "
      "因为对象逻辑中证明构造的细节"
      "仍然依赖于元逻辑中证明构造的细节. "
      "而两者都是Horn子句! 剩下的选择有:"
      (Ol (Li "子目标排序: 我们以什么顺序求解"
              (&conj $G_1 $G_2)
              "? 非形式化的策略是先推导"
              $G_1 ", 再推导" $G_2 ".")
          (Li "回溯: 我们以什么顺序尝试程序子句? "
              "非形式化的策略是按照它们给出的顺序依次尝试.")
          (Li "合一: 当量词被实例化时, 我们如何避免猜测项? "
              "非形式化的策略是找到由原子命题匹配所施加的等式的最一般解."))
      "在本讲中, 我们处理子目标排序的问题; "
      "在下一讲中, 我们来研究合一.")
   (H3. "延续作为目标栈")
   
   (H2 "Rec9: 无收缩相继式演算")
   (H2. "合一 (unification)")
   (H2. "逆方法")
   (H3. "引论")
   (P "我们通常解释推理规则的标准方式是自底向上的, "
      "即从结论读到前提. "
      "这对于目标导向的搜索以及命题情形下的判定过程 "
      "(如循环检测或无收缩相继式演算) 来说是很自然的. "
      "目标导向搜索中一个采用固定策略的重要例子是"
      "基于Horn子句的逻辑编程 (即Prolog风格的). "
      "前向链接则沿相反方向工作, "
      "但我们能否将其作为一般证明搜索或判定过程的基础呢? "
      "并且, 我们能否将其用作一种编程语言的基础?")
   (P "在今天的课程中, 我们来看第一个问题: "
      "如果我们关心的是一般性的定理证明 "
      "(以及可能的命题情形下的判定过程), "
      "我们能否以一种实用的方式使用前向推理和饱和? 答案是"
      (Q "可以") ", 这一洞见最初归功于Maslov [1964]. "
      "我们今天针对命题情形来展开这一方法, "
      "它同样完全适用于谓词演算. Maslov将他的方法称为"
      (Q "逆方法") ", 因为它与我们通常进行证明搜索的方向相反. "
      "这与作为减少证明搜索中非确定性的"
      "一般技术的逆转 (inversion) 无关.")
   (H3. "相继式演算的问题")
   (P "与归结 [Robinson, 1965] 相比, "
      "逆方法的一个巨大优势在于它是一种适用于"
      "(无切)相继式演算的通用技术, "
      "而归结法在其最初的构想中是相当特化于经典逻辑的. "
      "但是, 当我们审视相继式演算的规则时, "
      "它们从根本上是按照从结论到前提的方向来分解命题的. "
      "这似乎完全不适合自底向上的证明构造, "
      "因为我们可能会无限地应用诸如以下的规则"
      (MB (&rull $conjR
                 (Sequent Γ $A)
                 (Sequent Γ $B)
                 (Sequent Γ (&conj $A $B))))
      "从而推导出越来越大的合取式. 证明搜索将永远无法达到饱和.")
   (P "Maslov利用了Gentzen的洞见, 即在相继式演算的推导中, "
      "推导中出现的任何命题都是我们总目标相继式的子公式. "
      "于是, 我们只有在" (&conj $A $B)
      "是目标的子公式时才应用诸如" $conjR
      "之类的规则! 如果任何相继式都只允许由子公式组成, "
      "那么在命题情形下 (没有量化), "
      "当我们将前件视为集合 "
      "(即隐式地或显式地应用收缩) 时, "
      "相继式的数量是有限的. 这样, "
      "前向搜索在命题情形下必然达到饱和. "
      "在谓词逻辑的情形下, 如果我们有一个形如"
      (∀ $x (app $P $x))
      
      )
   (H2 "Rec 10: 逆转方法的例子")
   (H2. "运行时代码生成")
   (P "这次没有现成的讲义, 但是有推荐的阅读材料. "
      "第一个阅读材料是作者的论文"
      "Modal Types as Staging Specifications for Run-time Code Generation "
      "(模态类型作为运行时代码生成的阶段化描述). "
      "这篇论文探索和讨论了模态逻辑和多阶段编程之间的联系. "
      "其引入了一个叫做lambda-box的语言, "
      "通过Curry-Howard同构其对应于S4模态逻辑. "
      (&box $A) "的意思是"
      (Q $A "必然为真") ".")
   (MB (split16
        (&rule (∈ (&: $x $A) Γ)
               (!- (&\; Δ Γ) (&: $x $A)))
        (&rule (!- (&\; Δ Γ) (&: $M (&-> $A $B)))
               (!- (&\; Δ Γ) (&: $N $A))
               (!- (&\; Δ Γ) (&: (App $M $N) $B)))))
   (MB (split16
        (&rule (!- (&\; Δ $emptyCtx) (&: $M $A))
               (!- (&\; Δ Γ) (&: (&code $M) (&box $A))))
        (&rule (!- (&\; Δ (@cm Γ (&: $x $A)))
                   (&: $M $B))
               (!- (&\; Δ Γ)
                   (&: (Lam $x $M) (&-> $A $B))))))
   (MB (split16
        (&rule (∈ (&: $u $A) Δ)
               (!- (&\; Δ Γ) (&: $u $A)))
        (&rule (!- (&\; Δ Γ) (&: $M (&box $A)))
               (!- (&\; (@cm Δ (&: $u $A)) Γ)
                   (&: $N $B))
               (!- (&\; Δ Γ)
                   (&: (LetCogen $u $M $N) $B)))))
   (P "这里的" Γ "是普通的上下文, 而"
      Δ "是所谓的模态上下文. " Γ
      "表达了当前世界的事实, 而"
      Δ "表达了所有可达世界的事实.")
   
   (H2 "Rec11: lambda盒子")
   (P "本次习题课的目标是进一步练习lambda-box语言. "
      "我们先从一个计算两个向量内积的函数开始, "
      "然后再编写一个利用引用 (quotation) 的新函数.")
   (P "原本的函数:"
      (CodeB "ip := λn.λv.λw.case n
       | 0    → 0
       | s n' → (v[n] × w[n]) + ip n' v w"))
   (P "解答: 该函数的类型应该为"
      (MB (&-> $nat (&box (@-> $vec (&box (@-> $vec $nat))))))
      (CodeB "ip' := λn.case n
        | 0    → quote(λv.quote(λw.0))
        | s n' → let n_□' = lift n' in
                   unquote(n_□', n_v'.
                   unquote(ip' n_v', f.quote(λv.
                   unquote(f v, f'.quote(λw.(f' w) +
                   (v[s n_v'] × w[s n_v']))))))"))
   (P "例子精读: 我们首先定义以下函数:"
      (CodeB "eval x := unquote(x, u.u)")
      
      )
   (H2. "线性逻辑")
   (H2. "同步消息传递")
   (H3. "引论")
   (P "在上一讲中, 我们引入了直觉主义线性逻辑, "
      "作为一种刻画资源推理的方式. "
      "我们以相继式演算而非自然演绎的形式来呈现该逻辑, "
      "因为资源的管理 (从逻辑角度看, 即前件的管理) "
      "在相继式演算中更加显式, 也更易于推理. "
      "我们没有使用局部归约和局部扩展, "
      "而是使用切割归约和恒等扩展来检验所有连接词的右规则和左规则是否具有和谐性. "
      "这直接关联到切割可容许性和恒等可容许性这两个全局性质, "
      "我们曾提及但未正式陈述或证明它们.")
   (P "自然演绎通过Curry-Howard对应为我们提供了函数式计算. "
      "在本讲中, 我们探讨线性相继式演算在计算层面带给我们什么. "
      "结果表明, 它对应的是同步消息传递. "
      "这一观察最为明确地出现在Caires和Pfenning [2010] "
      "以及Caires等人 [2016] 的工作中.")
   (H3. "证明作为进程")
   
   (H2 "Rec12: 线性逻辑")
   ))