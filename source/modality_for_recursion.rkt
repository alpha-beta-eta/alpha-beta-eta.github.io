#lang racket
(provide thunk:modality_for_recursion.html)
(require SMathML)
(define-Entry*
  (FigEntry "图" "figure"))
;html helpers
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (CTable
      (Tr (Td x) ...)
      ...))))
(define (Cites . n*)
  (define (link n)
    (keyword-apply A '(#:attr*) `(((href ,(format "#ref~a" n)))) (list (number->string n))))
  (apply Span `("[" ,@(add-between (map link n*) ", ") "]")))
(define (Bib . bib*)
  (apply Ol
         (for/list ((bib (in-list bib*))
                    (i (in-naturals 1)))
           (keyword-apply Li '(#:attr*) `(((id ,(format "ref~a" i)))) bib))))
;items labelled (1), (2), ...
(define (PList . item*)
  (keyword-apply
   Ul '(#:attr*) '(((style "list-style: none")))
   (for/list ((item (in-list item*))
              (i (in-naturals 1)))
     (apply Li (format "(~a) " i) item))))
;layout
(define (Txt . x*)
  (apply : (map (lambda (x) (if (string? x) (Mtext x) x)) x*)))
(define (Tab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define (Lines . x*)
  (apply Tab "left" (map list x*)))
(define (Gram . row*)
  (apply Tab "right center left left" row*))
(define (Cases . row*)
  (: $lc (apply Tab "left left" row*)))
(define $quad (Mspace #:attr* '((width "1em"))))
(define (Side . x*) (: $quad (apply Txt x*)))
(define split2 (&split 2))
(define split4 (&split 4))
(define split16 (&split 16))
(define (Alt . x*)
  (apply split2 (add-between x* $\|)))
;names
(define (Bf s) (Mi s #:attr* '((mathvariant "bold"))))
(define (It s) (Mi s #:attr* '((mathvariant "italic"))))
(define (Num n) (Mn (number->string n)))
(define $lm (It "&lambda;&mu;"))
(define $lbm (It "&lambda;&bull;&mu;"))
(define $Exp (Bf "Exp"))
(define $Var (Bf "Var"))
(define $Const (Bf "Const"))
(define $TConst (Bf "TConst"))
(define $TVar (Bf "TVar"))
(define $TExp (Bf "TExp"))
(define $PTExp (Bf "PTExp"))
(define $CTExp (Bf "CTExp"))
(define $TExp_lm (_ $TExp $lm))
(define $TF (Bf "TF"))
(define $PF (Bf "PF"))
(define $NF (Bf "NF"))
(define $Nat (Bf "Nat"))
(define $nat (Bf "nat"))
(define $add (Bf "add"))
(define $add^ (&prime $add))
(define $succ^ (&prime $s:bold))
(define $zero (Bf "0"))
(define (Inj i) (_ (Bf "i") i))
(define (Prj i) (_ (Bf "p") i))
(define (NAT x) (app $Nat x))
(define (nat x) (app $nat x))
(define $FV (It "FV"))
(define $FTV (It "FTV"))
(define $ETV (It "ETV"))
(define $Dom (It "Dom"))
(define $ETV+ (^ $ETV $+))
(define $ETV- (^ $ETV $-))
(define $ETV+- (^ $ETV $+-))
(define $ETV-+ (^ $ETV $-+))
;operators
(define $sime (Mo "&sime;"))
(define $nsime (Mo "&nsime;"))
(define $sime_lm (_ $sime $lm))
(define $pre (Mo "&pre;"))
(define $npre (Mo "&npre;"))
(define $monus (Mo "&minusd;"))
(define $->b (_ $-> $beta))
(define $star (Mi "*"))
(define $->*b (_^ $-> $beta $star))
(define $<->b (_ $<-> $beta))
(define $=b (_ $= $beta))
(define-infix*
  (&sime $sime)
  (&nsime $nsime)
  (&sime_lm $sime_lm)
  (&pre $pre)
  (&npre $npre)
  (&monus $monus)
  (&->b $->b)
  (&->*b $->*b)
  (&=b $=b))
(define $bl
  (Mo "&bull;" #:attr* '((form "prefix") (lspace "0") (rspace "0"))))
(define $box
  (Mo "&square;" #:attr* '((form "prefix") (lspace "0") (rspace "0"))))
(define (Bl x) (: $bl x))
(define (Bl^ n x) (: (^ $bl n) x))
(define (BBl x) (: $bl $bl x))
(define (Bx x) (: $box x))
(define (@Bl^ n x) (Bl^ n (@ x)))
;operators used as identifiers
(define $bl:id (Mi "&bull;"))
(define $box:id (Mi "&square;"))
(define $->:id (Mi "&rarr;"))
(define $pre:id (Mi "&pre;"))
(define $sime:id (Mi "&sime;"))
(define $c*:id (Mi "&times;"))
(define $d*:id (Mi "&sdot;"))
(define $-:id (Mi "&minus;"))
(define $sub:id (Mi "&sub;"))
(define $sqsube:id (Mi "&sqsube;"))
;terms and types
(define (Ap f . x*) (apply split2 f x*))
(define (Lam x M) (: $lambda x $. M))
(define (Mu x A) (: $mu x $. A))
(define (Fa x A) (: $forall x $. A))
(define (Pair M N) (ang0 (&cm M N)))
(define (Sb A . s*) (: A (apply li0 s*)))
(define $x:x (Ap $x $x))
(define $fxx (Ap $f (@ $x:x)))
(define $Lxx (Lam $x $x:x))
(define $Lfxx (Lam $x $fxx))
(define $L:L (Ap $L $L))
(define $muXA (Mu $X $A))
(define $muXA/X (Sb $A (&/ $muXA $X)))
(define $A->B (&-> $A $B))
(define $bA->bB (&-> (Bl $A) (Bl $B)))
(define $b_A->B (Bl (@ $A->B)))
(define $bX->X (&-> (Bl $X) $X))
(define $Γ^ (&prime Γ))
(define $Γ_1 (_ Γ $1))
(define $Γ_2 (_ Γ $2))
(define $n-1 (&- $n $1))
(define $n+1 (&+ $n $1))
(define $k+1 (&+ $k $1))
(define $k-1 (&- $k $1))
(define $n+m (&+ $n $m))
(define $S_n+1 (_ $S $n+1))
(define $T_n+1 (_ $T $n+1))
(define $F^n: (app (^ $F $n) $bottom))
(define $n<w (&< $n $omega))
(define $none (: $lc0 $rc0))
;judgements
(define (Vd ctx j) (: ctx $vdash j))
(define (Vd0 j) (: $vdash j))
(define $vdash_lm (_ $vdash $lm))
(define (VdL ctx j) (: ctx $vdash_lm j))
(define (VdL0 j) (: $vdash_lm j))
(define (Ctx n) (en0 (&: $x_1 $A_1) $..h (&: (_ $x n) (_ $A n))))
(define $Γx (&cup Γ (en0 (&: $x $A))))
(define (Rz x k S) (split2 x (_ (Bf "r") k) S))
;models
(define $db:empty (&db0 (Mspace #:attr* '((width "0.3em")))))
(define $db:V (^ $db:empty $V:script))
(define $db:T (^ $db:empty $T:script))
(define (Model . x*)
  (ang0 (apply &cm $V:script $d*:id $sigma $db:V x*)))
(define (DnV M r) (_^ (&db0 M) r $V:script))
(define (DnT A r) (_^ (&db0 A) r $T:script))
(define (In A k) (_^ (app $I:script A) k $xi))
(define (In^ A) (^ (app $I:script A) $xi))
(define $AKV
  (appl $A:script
        (setI $S (&sub $K:script $S $V:script))
        $sub:id))
(define $rvx (Sb $rho (&/ $v $x)))
;rules
(define (Roman s) (Mi s #:attr* '((mathvariant "normal"))))
(define (Lb . x*) (par0 (apply : x*)))
(define $var (Lb (Roman "var")))
(define $const (Lb (Roman "const")))
(define $->I (Lb $->:id (Roman "I")))
(define $->E (Lb $->:id (Roman "E")))
(define $->I_lm (Lb $->:id (_ (Roman "I") $lm)))
(define $->E_lm (Lb $->:id (_ (Roman "E") $lm)))
(define $eq_lm (Lb (_ $sime:id $lm)))
(define $eqL (Lb $sime:id))
(define $blL (Lb $bl:id))
(define $boxL (Lb $box:id))
(define $topL (Lb $top))
(define $preL (Lb $pre:id))
(define (PreL . x*) (apply Lb $pre:id (Mtext "-") x*))
(define $pre-assump (PreL (Roman "assump")))
(define $pre-top (PreL $top))
(define $pre-reflex (PreL (Roman "reflex")))
(define $pre-trans (PreL (Roman "trans")))
(define $pre-bl (PreL $bl:id))
(define $pre--> (PreL $->:id))
(define $pre-approx (PreL (Roman "approx")))
(define $pre-->bl (PreL $->:id $bl:id))
(define $pre-bl-> (PreL $bl:id $->:id))
(define $pre-mu (PreL $mu))
(define (Prems p*)
  (cond ((null? p*) $)
        ((null? (cdr p*)) (car p*))
        (else
         (Tab #:attr* '((rowalign "bottom")
                        (columnspacing "1.5em")
                        (displaystyle "true"))
              "center" p*))))
(define (Rl label . j*)
  (let-values (((p* c) (split-at-right j* 1)))
    (: (~ #:attr* '((displaystyle "true")) (Prems p*) (car c))
       label)))
;a derivation d ending in the judgement j
(define (Dv d j)
  (Mfrac #:attr* '((linethickness "0") (displaystyle "true"))
         (: $..v d) j))
(define (Rules . r*)
  (MB (apply Tab #:attr* '((rowspacing "1.5em") (displaystyle "true"))
             "center" (map list r*))))
;the 91-function
(define $n100 (Num 100))
(define $n101 (Num 101))
(define $n91 (Num 91))
(define $n90 (Num 90))
(define $n10 (Num 10))
(define $n11 (Num 11))
(define $x+11 (&+ $x $n11))
(define $x-10 (&- $x $n10))
(define $fx+11 (Ap $f (@ $x+11)))
(define $ffx+11 (Ap $f (@ $fx+11)))
(define (g x) (app $g x))
(define $101-n (&monus $n101 $n))
(define $91body
  (split2 $if (@ (&> $x $n100)) $then $x-10 $else $ffx+11))
(define $91type
  (Fa $n (&-> (nat $n) (Bl^ $101-n (nat (g $n))))))
(define $91type0
  (Fa $n (&-> (nat $n) (nat (g $n)))))
;object-oriented naturals
(define (NatDef b)
  (MB (&equiv
       (NAT $n)
       (&c* (@ (&+ (@ (&= $n $0))
                   (@ (&conj (&> $n $0) (b (NAT $n-1))))))
            (@ (Fa $m (&-> (b (NAT $m)) (b (NAT $n+m)))))))
      "."))
(define $sbody
  (Pair (Ap (Inj $2) $x) (Lam $y (Ap $add $x (@ (Ap $s:bold $y))))))
(define $sbody^
  (Pair (Ap (Inj $2) $x) (Lam $y (Ap $add^ $x (@ (Ap $succ^ $y))))))
(define $stype (Fa $n (&-> (NAT $n) (NAT $n+1))))
(define (thunk:modality_for_recursion.html)
  (parameterize ([local-entry? #f]
                 [separate-class? #t])
  (TnTmPrelude
   #:title "用于递归的模态"
   #:css "styles.css"
   (H1. "用于递归的模态")
   (P "中野浩 (Hiroshi Nakano, 龙谷大学). 原文标题为" (Q "A Modality for Recursion")
      ", 载于第15届IEEE计算机科学逻辑年会 (LICS 2000) 论文集, 第255-266页, 2000年6月. "
      "{原注: 本研究部分受龙谷大学1999年度海外研究员计划资助.}")
   (H2 "翻译术语对照")
   (SimpleTable
    ("英文" "中文")
    ("modality / modal logic" "模态 / 模态逻辑")
    ("approximation modality / approximative type" "近似模态 / 近似类型")
    ("self-reference / self-referential" "自指 / 自指的")
    ("specification" "规约")
    ("reduction" "归约")
    ("formulae-as-types / proofs-as-programs" "公式即类型 / 证明即程序")
    ("typing system / typing judgment / typing context" "定型系统 / 定型判断 / 定型上下文")
    ("realizability interpretation / realizer" "可实现性解释 / 实现子")
    ("soundness" "可靠性")
    ("convergence / divergence" "收敛 / 发散")
    ("compositionality" "组合性")
    ("binary method" "二元方法")
    ("chain closed" "链封闭的")
    ("possible world / accessibility relation / frame" "可能世界 / 可及关系 / 框架")
    ("hereditary" "遗传的")
    ("subsumption / subtyping" "归入 / 子类型")
    ("pseudo type expression" "伪类型表达式")
    ((Span $top "-variant") (Span $top "-变体"))
    ("proper" "恰当的")
    ("rank" "秩")
    ("canonical type" "典范类型")
    ("contractive" "收缩性的")
    ("subject reduction / substitution lemma" "主体归约 / 代换引理")
    ("(weak) head normal form / head normalizable" "(弱)头范式 / 可头范式化的")
    ("maximal" "极大的")
    ("tail finite / positively (negatively) finite" "尾有限的 / 正(负)有限的")
    ("typability / inhabitation" "可类型化性 / 居留性")
    ("logic of provability" "可证性逻辑"))
   (H2 "摘要")
   (P "我们提出一种模态逻辑, 它使我们能够处理自指的公式, 包括带有负自指的公式. "
      "这样的公式一方面在通常的设定下会引入逻辑矛盾, 即Russell悖论, "
      "另一方面对于刻画某一类程序又是必要的, 例如不动点组合子, "
      "以及面向对象编程中带有所谓二元方法的对象. "
      "我们的逻辑为这类范围更广的程序的公理语义提供了基础, "
      "也为在证明即程序的范式下自然地构造递归程序提供了一个新的框架.")
   (H2. "引言" #:id "introduction")
   (P "尽管递归, 或者说自指, 在程序及其规约中都是不可或缺的概念, "
      "但是如何在诸如公式即类型的构造概念 " (Cites 17) " 这样的公理语义中刻画它, 仍然远非显然. "
      "沿着这个方向, 只有相当受限的一类递归程序 (和规约) 得到了刻画, "
      "即作为(余)归纳数据结构上的(余)归纳证明 (例如见 " (Cites 9 14 23 19 26) "). "
      "而诸如负自指这样的东西仍然处于范围之外, 可是要处理某些程序, 例如不动点组合子, "
      "以及面向对象编程中带有所谓二元方法的对象, 负自指会是必要的.")
   (P "在本文中, 我们提出一种模态逻辑, 它为在证明即程序的范式下刻画这类范围更广的程序提供了基础. "
      "为了便于呈现, 我们将这个逻辑表述为一个带有递归类型的模态定型系统, "
      "并证明其相对于一个可实现性解释的可靠性, "
      "而这蕴涵了良类型的程序会按照其类型收敛.")
   (P (B "二元方法的困难.") " 例如, 考虑对象的规约" (NAT $n) ", 其对象表示自然数" $n
      ", 并带有一个" (Em "方法") ", 当给定" (NAT $m) "的一个对象时, 该方法返回" (NAT $n+m)
      "的一个对象. 它可以由如下的自指规约表示:"
      (NatDef values)
      "{译注: 原文将整个右端括在一对括号之中, 而没有将直和" $+ "的部分单独括起来. "
      "从下文" $zero "的定义来看, " (NAT $n) "的对象是序对, 故这里调整了括号. "
      (Ref "logic-of-programs") "中的修订版同此.} "
      "这里我们假定" $n "和" $m "取遍自然数集; " $+ ", " $c* "和" $-> "分别是直和, 直积和函数空间的类型构造子; "
      $conj "和" $forall "具有标准的逻辑 (标注性的) 含义. "
      "尽管这个自指规约在某种数学意义上是否有意义并不显然, "
      "但它可以是我们想要的规约的一个初步近似, 因为它可以被视为递归类型的一个精化版本, "
      "而递归类型已被广泛采纳为面向对象类型系统的基础 " (Cites 1 6)
      ". 不管怎样, 如果我们将对象" $zero "定义为"
      (MB (&equiv $zero (Pair (Ap (Inj $1) $star) (Lam $x $x))) ",")
      "那么它会满足" (NAT $0) ", 其中" (Inj $1) "是到直和第一个被加项的注入, 而" $star
      "是一个常量. 我们假定, 只要诸如" (&= $n $0) "这样的标注性公式为真, 任何程序就都满足它们. "
      "我们可以轻易定义一个满足"
      (Fa $n (Fa $m (&-> (NAT $n) (NAT $m) (NAT $n+m)))) "的函数:"
      (MB (&equiv (Ap $add $x $y) (Ap (Prj $2) $x $y)) ",")
      "或者"
      (MB (&equiv (Ap $add^ $x $y) (Ap (Prj $2) $y $x)) ",")
      "其中" (Prj $2) "从序对中提取第二个分量, 在这个特定的情形下就是加法的方法. "
      "我们还可以将后继函数定义为一个递归程序:"
      (MB (&equiv (Ap $s:bold $x) $sbody))
      "或者"
      (MB (&equiv (Ap $succ^ $x) $sbody^) ".")
      "尽管" $add "和" $add^ "之间有着明显的对称性, 并且两者都应该满足相同的规约, 但是"
      $s:bold "和" $succ^ "的计算行为却完全不同. 我们可以观察到" $s:bold "如预期那样工作, 而" $succ^
      "则不然. 例如, " (Ap (Prj $2) (@ (Ap $s:bold $zero)) $zero) "会如下求值:"
      (eqn*
       ((Ap (Prj $2) (@ (Ap $s:bold $zero)) $zero)
        $-> (Ap (@ (Lam $y (Ap $add $zero (@ (Ap $s:bold $y))))) $zero))
       ($ $-> (Ap $add $zero (@ (Ap $s:bold $zero))))
       ($ $-> (Ap (Prj $2) $zero (@ (Ap $s:bold $zero))))
       ($ $-> (Ap (@ (Lam $x $x)) (@ (Ap $s:bold $zero))))
       ($ $-> (Ap $s:bold $zero)))
      "然而"
      (eqn*
       ((Ap (Prj $2) (@ (Ap $succ^ $zero)) $zero)
        $-> (Ap (@ (Lam $y (Ap $add^ $zero (@ (Ap $succ^ $y))))) $zero))
       ($ $-> (Ap $add^ $zero (@ (Ap $succ^ $zero))))
       ($ $-> (Ap (Prj $2) (@ (Ap $succ^ $zero)) $zero))
       ($ $-> $..h))
      "更一般地, 对于 (某个" $n "的) " (NAT $n) "的任意对象" $x "和" $y ", 有"
      (MB (&-> (Ap (Prj $2) (@ (Ap $succ^ $x)) $y) $..h
               (Ap (Prj $2) (@ (Ap $succ^ $y)) $x) $..h
               (Ap (Prj $2) (@ (Ap $succ^ $x)) $y) $..h)
          "."))
   (P "应该注意到, 即便我们不必处理像" (NAT $n) "这样的面向对象规约, "
      "这种发散在程序的 (粗心的) 递归定义中也会相当常见. "
      "这里的特别之处在于, 发散是由程序" $add^ "引起的, 而它本应和" $add "满足相同的规约. "
      "这个例子表明, 相对于那些蕴涵了程序的终止或者说收敛的规约, 程序的组合性就这样丧失了. "
      "它还暗示着, 要克服这个困难, " $add "和" $add^ "应该具有不同的规约, 相应地, "
      (NAT $n) "的定义也应该以某种方式加以修订, 以便强制做到这一点.")
   (P (B $lm "及其逻辑不一致性.") " 定型系统" $lm " (见 " (Cites 4) ", 本文的"
      (Ref "review") "给出了一个概要) 是带有递归类型的简单类型" $lambda
      "演算, 其中允许任何形式的自指, 包括负自指. "
      "MacQueen, Plotkin和Sethi " (Cites 22) " 为这种不受限制的递归类型建立了一个非平凡的模型, "
      "它已被广泛采纳为面向对象类型系统的理论基础 " (Cites 1 6) ".")
   (P "另一方面, 众所周知, 带有这种不受限制的自指的逻辑公式会引入矛盾 (Russell悖论的变体). "
      "因此, 为了保持自身的可靠, 逻辑系统必须对自指的形式施加某些限制 (如果还允许自指的话); "
      "例如, " $mu "演算 " (Cites 24 20) " 不允许负自指 (亦见 " (Cites 13) ").")
   (P "通过公式即类型的概念, 这个悖论对应于这样一个事实: " $lm
      "的每个类型都有一个不产生任何信息的发散程序作为居留元; 例如, " $lambda "项"
      (Ap (@ $Lxx) (@ $Lxx)) "可以具有" $lm "中的每个类型. 因此, 即便有了上面提到的模型, "
      "类型也只能被视为程序的部分规约, 这被认为是我们在" (NAT $n)
      "的情形下丧失了程序的组合性的原因, 因为在那里我们把程序的收敛视为其规约的一部分. "
      "这与" $lm "作为面向对象编程语言类型系统的基础所取得的成功形成了对比, "
      "在那里, 类型, 即粗略的规约, 其主要目的在于防止运行时的类型错误, 而程序的终止则不在考虑范围之内.")
   (P $lm "的逻辑不一致性还意味着, 无论类型或者说规约被如何精化, "
      "程序的收敛都不能由它们来表达, 而必须通过赋予定型系统某些讨论程序计算性质的设施来处理. "
      "例如, Constable等人在他们将递归定义和部分对象纳入构造性类型论的开创性工作 "
      (Cites 10 11) " 中就采取了这种方法. 然而, 在本文中, 我们将探求另一种方法, "
      "使得类型本身就能够表达程序的收敛.")
   (P (B "走向近似模态.") " 设我们有一个由"
      (MB (&equiv $f (app $F $f)))
      "定义的递归程序" $f ", 并且想要证明" $f "满足某个规约" $S ". 既然" $f "的指称含义由" $F
      "的最小不动点给出, 即" (&= $f (: (_ (Mi "sup") $n<w) $F^n:))
      ", 那么一种可能的做法是应用Scott的不动点归纳 " (Cites 25) ", 证明:"
      (Ul (Li $bottom "满足" $S ",")
          (Li "如果" $x "满足" $S ", 那么" (app $F $x) "满足" $S ", 并且")
          (Li $S "是链封闭的."))
      "然而, 如果" $S "包含了关于" $f "的收敛的某种要求, 那么这对于我们的目的来说是不够的, 因为显然"
      $bottom ", 甚至" $F^n: ", 都不能满足这个要求. 所以我们需要更加精细的方法. "
      "上述朴素的不动点归纳的失败暗示着, 每个" $F^n: "所要满足的规约本质上依赖于" $n
      ", 并且当" $n "增大时, 关于其收敛的要求必须变得更强. "
      "这将我们引向如下的分层版本的不动点归纳模式: 为了证明" $f "满足" $S
      ", 只需找到性质, 或者说 (虚拟的) 规约的一个无穷序列" (&cm $S_0 $S_1 $S_2 $..h) ", 使得"
      (PList
       (list (&= $S (Cap $n<w $S_n)) ",")
       (list (&sub $S_n+1 $S_n) ",")
       (list $bottom "满足" $S_0 ",")
       (list "如果" $x "满足" $S_n ", 那么" (app $F $x) "满足" $S_n+1 ", 并且")
       (list $S_n "是链封闭的."))
      "因为, 根据(3)和(4), 对于每个" $n "都有" (&in $F^n: $S_n) ", 于是根据(2), 对于每个" (&>= $k $n)
      "都有" (&in (app (^ $F $k) $bottom) $S_n) ". 由此和(5)可知对于每个" $n "都有" (&in $f $S_n)
      ", 从而根据(1)有" (&in $f $S) ".")
   (P "在这个模式之中, 序列" (&cm $S_0 $S_1 $S_2 $..h) "可以被视为对" $S "的逐次近似, 而" $F
      "可以被视为一个(高阶)程序, 它从满足" $S_n "的程序构造出满足" $S_n+1 "的程序. 还应该注意到, " $F
      "的运作独立于" $n ". " $F "在" $n "上的这种一致性引导我们考虑在一种模态逻辑中形式化这个模式, "
      "其中可能世界 (Kripke语义意义下的) 的集合由所有非负整数构成, 而上述归纳模式中的" $S_n
      "对应于" $S "在世界" $n "中的解释. 我们现在用" (Rz $x $k $S) "来表示" $x "满足" $S "在世界" $k
      "中的解释这一事实, 并如下定义一个模态, 记作" $bl:id ":"
      (MB (Rz $x $k (Bl $S)) (Side "当且仅当") $quad (&= $k $0) (Side "或者") $quad
          (Rz $x $k-1 $S) ".")
      "归纳模式的条件(2)是说, " (Rz $x $k $S) "蕴涵对于每个" (&<= $l $k) "都有" (Rz $x $l $S)
      "; 换言之, 规约的解释应该相对于可及关系" $> "是" (Em "遗传的")
      ". 在这样的模态框架之中, " $F "所要满足的规约可以由" (&-> (Bl $S) $S)
      "表示, 只要连接词" $-> "在每个世界中都以标准的方式解释, 而我们的归纳模式可以重写为:"
      (Blockquote
       "如果" (Rz $bottom $0 $S) ", 并且对于每个" (&> $k $0) "都有" (Rz $F $k (&-> (Bl $S) $S))
       ", 那么对于每个" $k "都有" (Rz $f $k $S) ".")
      "此外, 如果我们假定" $S_0 "是一个平凡的规约, 可以被任何程序满足, "
      "那么将可能世界向下平移一位, 就可以将其简化为:"
      (Blockquote
       "(*) 如果对于每个" $k "都有" (Rz $F $k (&-> (Bl $S) $S))
       ", 那么对于每个" $k "都有" (Rz $f $k $S) ".")
      "尽管关于" $S_0 "的这个假定在一定程度上限制了我们对序列" (&cm $S_0 $S_1 $S_2 $..h)
      "的选择, 但可以认为它是相当合理的, 因为不管怎样, " $S_0 "必须是一个几乎平凡的规约, 连"
      $bottom "都可以满足它. 注意, 归纳中出现的" $S_n+1 "现在对应于" $S "在世界" $n "中的解释, 而" $S_0
      "对应于" (Bl $S) "在世界" $0 "中的解释.")
   (P "从这种解释中, 我们可以提取出关于" $bl:id "模态的一些基本性质, "
      "它们在我们的模态框架中引入了规约之上的归入关系, 或者说子类型关系. "
      "首先, 规约的遗传性解释蕴涵了以下性质:"
      (Ul (Li (Rz $x $k $S) "蕴涵" (Rz $x $k (Bl $S)) "."))
      "其次, 这条性质和" $-> "的标准解释蕴涵了以下两条性质:"
      (Ul (Li (Rz $x $k (&-> $S $T)) "蕴涵" (Rz $x $k (&-> (Bl $S) (Bl $T))) ", 并且")
          (Li (Rz $x $k (&-> (Bl $S) (Bl $T))) "蕴涵" (Rz $x $k (Bl (@-> $S $T))) "."))
      "此外, 如果对于每个" $x "和" $k "都有" (Rz $x $k (&-> $top $top)) ", 其中" $top
      "是可以被任何程序满足的平凡规约, 即程序(的含义)的全域, 那么上面第二条性质的逆命题也成立, 也就是说:"
      (Ul (Li (Rz $x $k (Bl (@-> $S $T))) "蕴涵" (Rz $x $k (&-> (Bl $S) (Bl $T))) "."))
      "注意, 情况并不总是如此, 因为我们可以考虑非外延的解释, 例如F-语义 " (Cites 15) ", 其中"
      (Rz (Lam $x $bottom) $k (&-> $top $top)) "成立, 而" (Rz $bottom $k (&-> $top $top)) "不成立.")
   (P (B "规约层面的自指.") " 这个为程序层面的自指而引入的模态框架, 也为规约层面的自指提供了基础. "
      "设我们有一个自指的规约, 例如:"
      (MB (&= $S (app $phi $S)) ".")
      "正如我们在" (NAT $n) "的情形下所看到的, " $phi "中对于" $S "的负引用在通常的设定下可能引入矛盾, "
      "这在我们的模态框架中仍然如此. 然而, 在世界" $n "中, 我们现在可以引用" $S "在任意世界" (&< $k $n)
      "中的解释而不必担心矛盾. 也就是说, 只要" $S "在" $phi "中仅出现于模态算子" $bl:id "的辖域之内, "
      $S "的解释就是良定义的, 并由" $phi "的一个不动点给出, 而且事实上可以证明这个不动点是唯一的. "
      "例如, 如果" $S "由" (&= $S (&-> (Bl $S) $T)) "定义, 那么" $S "在每个世界中可以如下解释:"
      (eqn*
       ($S_0 $= (&-> $top $T_0))
       ($S_1 $= (&cap $S_0 (@-> (@-> $top $T_0) $T_1)))
       ($S_2 $= (&cap $S_1 (@-> (@ (&cap $S_0 (@-> (@-> $top $T_0) $T_1))) $T_2)))
       ($ $..v $)
       ($S_n+1 $= (&cap $S_n (@-> $S_n $T_n+1)))
       ($ $..v $))
      "其中" $S_k "和" $T_k "分别是" $S "和" $T "在世界" $k "中的解释, 而诸如" $top "和" $->
      "这样的记号也被滥用来表示它们预期的解释. 注意, 这种自指为我们提供了一种方法, "
      "用以在推导递归程序的性质时为精细的归纳模式定义序列" (&cm $S_0 $S_1 $S_2 $..h)
      ". 要是没有这样的方法, 这个归纳模式就会毫无用处.")
   (P "在接下来的各章之中, 我们将看到这种形式的规约层面的自指是相当强大的, 它刻画了范围广泛的规约, "
      "包括那些在通常的设定下不可表示的规约, 例如" (NAT $n) "情形下" $add "和" $add^
      "的规约. 此外, 归纳模式的模态版本(*)原来可以从" $bl:id "模态的其他性质以及这种自指规约推导出来, "
      "其中的推导对应于不动点组合子, 例如Curry的" $Y:bold
      ". 这也给了我们一种基于证明即程序的概念来构造递归程序的方式.")
   (H2. $lm "的简要回顾" #:id "review")
   (P "为了固定记号, 我们从" $lm "的简要回顾开始, 它是带有递归类型的简单类型" $lambda
      "演算. 我们首先假定无类型" $lambda "项的一个集合" $Exp ", 其中的项可能包含"
      (Em "个体常量") " (" (&cm $c $d $..h) "). 我们用" (&cm $M $N $K $L $..h) "表示" $lambda
      "项. 个体变量的自由出现和约束出现, 以及" $alpha "可转换性的概念, 都以标准的方式定义. "
      "此后, 我们将" $alpha "可转换的" $lambda "项视为相同. 我们用" (app $FV $M) "表示在" $M
      "中自由出现的个体变量的集合, 并用"
      (Sb $M (&/ $N_1 $x_1) $..h (&/ $N_n $x_n)) "表示将" $lambda "项" $M "中个体变量"
      (&cm $x_1 $..h $x_n) "的每个自由出现分别替换为" (&cm $N_1 $..h $N_n) "所得到的" $lambda
      "项, 其中进行了必要的" $alpha "转换以避免自由变量的意外捕获.")
   (P $beta "归约也以标准的方式定义, 并被当作" $Exp "上的一个二元关系" $->b
      ". 我们将" $->b "的传递自反闭包记作" $->*b ", 将" $->b "的对称闭包记作" $<->b
      ". 我们将等价关系" $=b "定义为" $<->b "的传递自反闭包. 我们对于无类型" $lambda
      "项所预期的语义总结如下, 其中我们并不要求项的解释具有外延性.")
   ((Definition #:id "beta-model")
    (B "[" $beta "-模型]") " " $Exp "的一个" $beta "-模型是一个满足以下条件的元组" (Model) ":"
    (Ol (Li $V:script ": 一个非空集合.")
        (Li (&: $sigma (&-> $Const $V:script)) ".")
        (Li (&: (&d* $-:id $-:id) (&-> (&c* $V:script $V:script) $V:script)) ".")
        (Li (&: (DnV $-:id $-:id) (&-> $Exp (@-> $Var $V:script) $V:script)) ".")
        (Li (&= (DnV $x $rho) (app $rho $x)) ".")
        (Li (&= (DnV $c $rho) (app $sigma $c)) ".")
        (Li (&= (DnV (Ap $M $N) $rho) (&d* (DnV $M $rho) (DnV $N $rho))) ".")
        (Li (&= (&d* (DnV (Lam $x $M) $rho) $v) (DnV $M $rvx)) ", 其中"
            (&= (app $rvx $x) $v) ", 并且当" (&!= $y $x) "时" (&= (app $rvx $y) (app $rho $y)) ".")
        (Li "如果" (&=b $M $N) ", 那么" (&= (DnV $M $rho) (DnV $N $rho)) ".")))
   ((Definition #:id "texp-lm")
    (B "[" $lm "的类型表达式]") " " $lm "的类型表达式的句法是相对于以下两个集合定义的: "
    (Em "类型常量") " (" (&cm $P $Q $R $..h) ") 的集合" $TConst ", 以及可数无穷多个"
    (Em "类型变量") " (" (&cm $X $Y $Z $..h) ") 的集合" $TVar ". " $lm "的"
    (Em "类型表达式") "的集合" $TExp_lm "定义如下:"
    (MB (Gram
         (list $TExp_lm $::= $TConst (Side "(类型常量)"))
         (list $ $\| $TVar (Side "(类型变量)"))
         (list $ $\| (&-> $TExp_lm $TExp_lm) (Side "(函数类型)"))
         (list $ $\| (Mu $TVar $TExp_lm) (Side "(递归类型)")))))
   (P "我们用" (&cm $A $B $C $D $..h) "表示" $lm "的类型表达式. 我们认为类型变量" $X "在" $muXA
      "中是被约束的. 我们用" (Sb $A (&/ $B_1 $X_1) $..h (&/ $B_n $X_n)) "表示将" $A "中"
      (&cm $X_1 $..h $X_n) "的每个自由出现分别替换为" (&cm $B_1 $..h $B_n)
      "所得到的类型表达式. 我们将在" $A "中自由出现的类型变量的集合记作" (app $FTV $A)
      ". 我们将" $alpha "可转换的类型表达式视为相同; 例如, "
      (&= (Mu $X (&-> $X $Y)) (Mu $Z (&-> $Z $Y))) ". 我们如下定义" $TExp_lm "上的等价关系"
      $sime_lm ": 如果将两个类型表达式中出现的递归类型" $muXA "无限地展开为" $muXA/X
      "之后, 得到的是相同的 (可能无穷的) 类型表达式, 那么就认为" $lm "的这两个类型表达式在模"
      $sime_lm "的意义下等价. 已知这个等价关系是可判定的 (见 " (Cites 8) " 和 " (Cites 3) ").")
   ((Definition #:id "context-lm")
    (B "[定型上下文]") " " $lm "的一个" (Em "定型上下文") ", 或者简称" (Em "上下文")
    ", 是一个有限映射, 它为其定义域中的每个个体变量指派" $lm "的一个类型表达式. 我们用"
    (&cm Γ $Γ^ $..h) "表示上下文, 并用" (Ctx $m) "表示将" $A_i "指派给" $x_i
    "的上下文 (" (&= $i (&cm $1 $..h $m)) ").")
   ((Definition #:id "lm")
    (B "[" $lm "]") " 令" $tau "是一个映射, 它为每个个体常量" $c "指派一个类型常量" (app $tau $c)
    ". 定型系统" $lm "是相对于这个" $tau "由" (Ref "fig-lm") "所示的推导规则定义的.")
   ((FigEntry #:id "fig-lm")
    "定型系统" $lm
    (Rules
     (split16
      (Rl $var (VdL $Γx (&: $x $A)))
      (Rl $const (VdL Γ (&: $c (app $tau $c))))
      (: (Rl $eq_lm (VdL Γ (&: $M $A)) (VdL Γ (&: $M $A^)))
         (Side (@ (&sime_lm $A $A^)))))
     (split16
      (Rl $->I_lm (VdL $Γx (&: $M $B)) (VdL Γ (&: (Lam $x $M) $A->B)))
      (Rl $->E_lm (VdL $Γ_1 (&: $M $A->B)) (VdL $Γ_2 (&: $N $A))
          (VdL (&cup $Γ_1 $Γ_2) (&: (Ap $M $N) $B))))))
   ((Definition #:id "model-lm")
    (B "[" $lm "的可实现性模型]") " " $lm "的一个可实现性模型是一个满足以下条件的元组"
    (Model $T:script $delta $db:T) ":"
    (Ol (Li (Model) "是" $Exp "的一个" $beta "-模型.")
        (Li (&sub $T:script (app $P:script $V:script)) ", 其中"
            (&= (app $P:script $V:script) (setI $S (&sub $S $V:script))) ".")
        (Li (&: $delta (&-> $TConst $T:script)) ".")
        (Li (&in (app $sigma $c) (app $delta (app $tau $c))) ".")
        (Li (&: (DnT $-:id $-:id) (&-> $TExp_lm (@-> $TVar $T:script) $T:script)) ".")
        (Li (&= (DnT $X $eta) (app $eta $X)) ".")
        (Li (&= (DnT $P $eta) (app $delta $P)) ".")
        (Li (&= (DnT $A->B $eta)
                (setI $v (Txt "对于每个&nbsp;" (&in $u (DnT $A $eta)) "&nbsp;都有&nbsp;"
                              (&in (&d* $v $u) (DnT $B $eta))))) ".")
        (Li "如果" (&sime_lm $A $B) ", 那么" (&= (DnT $A $eta) (DnT $B $eta)) ".")))
   (P "构造" $lm "的一个非平凡的可实现性模型并不是直接的. 第一个非平凡的模型是由MacQueen, Plotkin和Sethi "
      (Cites 22) " 建立的, 其方法是构造类型的一个完备度量空间, "
      "并将递归类型解释为收缩性的类型构造子的不动点 (亦见 " (Cites 2 8) ").")
   ((Proposition #:id "soundness-lm")
    (B "[" $lm "的可靠性]") " 令" (Model $T:script $delta $db:T) "是" $lm "的一个可实现性模型. 如果"
    (VdL (Ctx $n) (&: $M $B)) "是可推导的, 那么对于每个" $eta "和" $rho ", 只要"
    (&in (app $rho $x_i) (DnT $A_i $eta)) " (" (&= $i (&cm $1 $2 $..h $n)) "), 就有"
    (&in (DnV $M $rho) (DnT $B $eta)) ".")
   (P "然而, 正如引言中所提到的, " $lm "中所允许的不受限制的自指会如下引起逻辑矛盾 (Curry悖论):")
   ((Proposition #:id "curry-paradox")
    "对于任何类型表达式" $A ", " (VdL0 (&: (Ap (@ $Lxx) (@ $Lxx)) $A)) "都是可推导的.")
   ((proof)
    "令" (&= $C (Mu $X (&-> $X $A))) ", 并令" Π "如下:"
    (MB (&= Π
            (Rl $->I
                (Rl $->E
                    (Rl $eq_lm
                        (VdL (&: $x $C) (&: $x $C))
                        (VdL (&: $x $C) (&: $x (&-> $C $A))))
                    (VdL (&: $x $C) (&: $x $C))
                    (VdL (&: $x $C) (&: $x:x $A)))
                (VdL0 (&: $Lxx (&-> $C $A))))))
    "那么, 我们可以如下推导:"
    (MB (Rl $->E
            (Dv Π (VdL0 (&: $Lxx (&-> $C $A))))
            (Rl $eq_lm
                (Dv Π (VdL0 (&: $Lxx (&-> $C $A))))
                (VdL0 (&: $Lxx $C)))
            (VdL0 (&: (Ap (@ $Lxx) (@ $Lxx)) $A)))))
   (H2. "定型系统" $lbm #:id "system")
   (P "我们现在基于引言中讨论的想法定义一个模态定型系统, 记作" $lbm
      ". 首先, 作为引入类型表达式的句法的准备, 我们给出伪类型表达式的句法, 它是通过向" $TExp_lm
      "的句法添加一个一元类型构造子" $bl:id "得到的.")
   ((Definition #:id "ptexp")
    "我们如下定义" (Em "伪类型表达式") "的集合" $PTExp ":"
    (MB (Gram
         (list $PTExp $::= $TConst (Side "(类型常量)"))
         (list $ $\| $TVar (Side "(类型变量)"))
         (list $ $\| (&-> $PTExp $PTExp) (Side "(函数类型)"))
         (list $ $\| (Bl $PTExp) (Side "(近似类型)"))
         (list $ $\| (Mu $TVar $PTExp) (Side "(递归类型)")))))
   (P "我们假定" $-> "照常向右结合, 并且每个(伪)类型构造子按照以下优先级结合:"
      (MB (split4 (Txt "(低)") (&< (: $mu $X $.) $->:id $bl:id) (Txt "(高)")) ".")
      "例如, " (Bl (Mu $X (&-> (Bl $X) $Y $Z))) "与"
      (Bl (@ (Mu $X (@-> (@ (Bl $X)) (@-> $Y $Z))))) "相同. 我们用" $top "作为"
      (Mu $X (Bl $X)) "的缩写, 并用" (Bl^ $n $A) "表示(伪)类型表达式"
      (: (__ (__ (: $bl:id $..h $bl:id) (Mo "&UnderBrace;")) (Txt $n "个")) $A)
      ", 其中" (&>= $n $0) ".")
   ((Definition #:id "top-variant")
    (B "[" $top "-变体]") " 类型表达式" $A "是一个" $top (Em "-变体") "当且仅当对于某些"
    (&cm $n $m_0 $m_1 $m_2 $..h $m_n) ", " (&cm $X_1 $X_2 $..h $X_n) "和" $i "有"
    (MB (&= $A
            (Bl^ $m_0 (Mu $X_1 (Bl^ $m_1 (Mu $X_2 (Bl^ $m_2 (: $..h (Mu $X_n (Bl^ $m_n $X_i)))))))))
        ",")
    "并且" (&<= $1 $i $n) ", "
    (&>= (&+ $m_i (_ $m (&+ $i $1)) (_ $m (&+ $i $2)) $..h $m_n) $1) ".")
   ((Definition #:id "proper")
    (B "[恰当性]") " 伪类型表达式" $A "在" $X "上是" (Em "恰当的") "当且仅当" $X
    "仅自由出现于 (a) " $A "中" $bl:id "算子的辖域之内, 或者 (b) " $A "的某个子表达式" (&-> $B $C)
    "之中, 其中" $C "是一个" $top "-变体.")
   (P "例如, " $P ", " (Bl $X) ", " (Bl (@-> $X $Y)) ", " (&-> $X (Bl (Mu $Y (Bl $Y)))) "和"
      (Mu $Y (Bl (@-> $X $Y))) "在" $X "上都是恰当的, 而" $X ", " (&-> $X $Y) "和"
      (Mu $Y (Mu $Z (&-> $X $Y))) "在" $X "上都不是恰当的.")
   ((Definition #:id "texp")
    (B "[" $lbm "的类型表达式]") " " (Em "类型表达式") "是这样的伪类型表达式, 对于其任何形如" $muXA
    "的子表达式, " $A "在" $X "上都是恰当的. 我们将" $lbm "的类型表达式的集合记作" $TExp ".")
   (P "例如, " $P ", " $X ", " (&-> $X $Y) ", " (Mu $X (&-> (Bl $X) $Y)) ", " (Mu $X (&-> $X $top)) "和"
      (Mu $X (Bl (Mu $Y (&-> $X $Z)))) "都是" $lbm "的类型表达式, 而" (Mu $X (&-> $X $Y)) "和"
      (Mu $X (Mu $Y (&-> $X $Y))) "都不是" $lbm "的类型表达式. 我们也用" (&cm $A $B $C $D $..h)
      "表示" $lbm "的类型表达式, 并以类似于" $lm "的情形定义其他记号, 例如" (app $FTV $A) "和"
      (Sb $A (&/ $B_1 $X_1) $..h (&/ $B_n $X_n)) ".")
   ((Definition #:id "rank")
    "我们如下定义" $A "的" (Em "秩") (app $r $A) ":"
    (eqn*
     ((: (app $r $P)) $= (&= (app $r $X) (app $r (Bl $A)) $0))
     ((app $r $A->B) $=
      (Cases (list $0 (Side "(" $B "是一个" $top "-变体)"))
             (list (&+ (appl $max (app $r $A) (app $r $B)) $1) (Side "(否则)"))))
     ((app $r $muXA) $= (&+ (app $r $A) $1))))
   (P "观察到, 如果" $A "在" $X "上是恰当的, 那么对于每个" $B "都有"
      (&< (app $r (Sb $A (&/ $B $X))) (app $r $muXA)) ".")
   ((Definition #:id "equiv")
    (B "[" $sime:id "]") " " $TExp "上的等价关系" $sime "定义为满足以下条件的最小二元关系:"
    (Ul (Li (&sime $A $A) ".")
        (Li "如果" (&sime $A $B) ", 那么" (&sime $B $A) ".")
        (Li "如果" (&sime $A $B) "且" (&sime $B $C) ", 那么" (&sime $A $C) ".")
        (Li "如果" (&sime $A $B) ", 那么" (&sime (Bl $A) (Bl $B)) ".")
        (Li "如果" (&sime $A $C) "且" (&sime $B $D) ", 那么" (&sime $A->B (&-> $C $D)) ".")
        (Li (&sime (&-> $A $top) (&-> $B $top)) ".")
        (Li (&sime $muXA $muXA/X) ".")
        (Li "如果" (&sime $A (Sb $C (&/ $A $X))) "且" $C "在" $X "上是恰当的, 那么"
            (&sime $A (Mu $X $C)) ".")))
   (P "如果将" $lbm "的两个类型表达式中出现的递归类型无限地展开所得到的 (可能无穷的) 类型表达式, 在模规则"
      (&sime (&-> $A $top) (&-> $B $top)) "的意义下相同, 那么这两个类型表达式在模" $sime "的意义下等价.")
   ((Proposition #:id "top-variant-equiv")
    "类型表达式" $A "是一个" $top "-变体当且仅当" (&sime $A $top) ".")
   ((Definition #:id "canonical")
    (B "[典范类型]") " 我们如下定义" (Em "典范") "类型表达式的集合" $CTExp ":"
    (MB (Gram
         (list $CTExp $::= (Alt $top (Bl^ $n $TConst) (Bl^ $n $TVar)) $)
         (list $ $\| (@Bl^ $n (&-> $TExp $TExp)) $)))
    "其中" $n "是任意的非负整数.")
   ((Proposition #:id "canonical-effective")
    "存在一个能行的过程, 可以从" $lbm "的给定类型表达式" $A "计算出满足" (&sime $A^c $A)
    "的典范类型表达式" $A^c ".")
   (P (B "子类型.") " 正如引言中所提到的, 我们对于" $bl:id "模态所预期的解释向" $TExp
      "中引入了一个子类型关系. 我们现在像 " (Cites 3) " 中那样通过一集推理规则来定义这个子类型关系.")
   ((Definition #:id "subtyping-assumption")
    (Em "子类型假设") "是类型变量的序对的一个有限集合, 其中任何类型变量都至多出现一次. 我们用"
    (en0 (&pre $X_1 $Y_1) (&pre $X_2 $Y_2) $..h (&pre $X_n $Y_n)) "表示子类型假设"
    (setI (Pair $X_i $Y_i) (&= $i (&cm $1 $2 $..h $n))) ". 我们用"
    (&cm $gamma (&prime $gamma) $gamma_1 $gamma_2 $..h) "表示子类型假设, 并用" (app $FTV $gamma) "表示在" $gamma
    "中出现的类型变量的集合.")
   ((Definition #:id "subtyping")
    (B "[" $pre:id "]") " 我们通过" (Ref "fig-subtyping") "所示的推导规则来定义"
    (Em "子类型判断") (Vd $gamma (&pre $A $B)) "的可推导性. 注意, 规则中的"
    (&cup $gamma (en0 (&pre $X $Y))) "和" (&cup $gamma_1 $gamma_2)
    "必须是 (有效的) 子类型假设, 也就是说, 任何类型变量在其中都不能有多于一次的出现. 我们还如下定义"
    $TExp "上的一个二元关系" $pre ": " (&pre $A $B) "当且仅当" (Vd $none (&pre $A $B)) "是可推导的.")
   ((FigEntry #:id "fig-subtyping")
    $lbm "的子类型规则"
    (Rules
     (split16
      (Rl $pre-assump (Vd (&cup $gamma (en0 (&pre $X $Y))) (&pre $X $Y)))
      (Rl $pre-top (Vd $gamma (&pre $A $top))))
     (split16
      (: (Rl $pre-reflex (Vd $gamma (&pre $A $A^)))
         (Side (@ (&sime $A $A^))))
      (Rl $pre-trans (Vd $gamma_1 (&pre $A $B)) (Vd $gamma_2 (&pre $B $C))
          (Vd (&cup $gamma_1 $gamma_2) (&pre $A $C))))
     (split16
      (Rl $pre-bl (Vd $gamma (&pre $A $B)) (Vd $gamma (&pre (Bl $A) (Bl $B))))
      (Rl $pre--> (Vd $gamma_1 (&pre $A^ $A)) (Vd $gamma_2 (&pre $B $B^))
          (Vd (&cup $gamma_1 $gamma_2) (&pre $A->B (&-> $A^ $B^)))))
     (split16
      (Rl $pre-approx (Vd $gamma (&pre $A (Bl $A))))
      (Rl $pre-->bl (Vd $gamma (&pre $A->B $bA->bB)))
      (Rl $pre-bl-> (Vd $gamma (&pre $bA->bB $b_A->B))))
     (split4
      (Rl $pre-mu (Vd (&cup $gamma (en0 (&pre $X $Y))) (&pre $A $B))
          (Vd $gamma (&pre $muXA (Mu $Y $B))))
      (pare (Lines
             (&cm (&!in $X (&cup (app $FTV $gamma) (app $FTV $B)))
                  (&!in $Y (&cup (app $FTV $gamma) (app $FTV $A))))
             (Txt "且" $A "和" $B "分别在" $X "和" $Y "上是恰当的"))))))
   (P "大多数子类型规则都是标准的. 规则" $pre-mu "对应于" (Q "Amber规则") " " (Cites 7) ". 规则"
      $pre-top ", " $pre-bl ", " $pre-approx ", " $pre-->bl "和" $pre-bl->
      "反映了引言中讨论的我们对于" $bl:id "模态所预期的含义.")
   ((Proposition #:id "subtyping-basic")
    (B "[" $pre:id "的基本性质]")
    (Ol (Li (&pre $top $A) "当且仅当" (&sime $A $top) ".")
        (Li (&pre (Bl $A) (Bl $B)) "当且仅当" (&pre $A $B) ".")
        (Li (&npre (Bl $A) $X) ", " (&npre (Bl $A) $P) ", 并且" (&npre (Bl $A) (&-> $B $C)) ".")))
   (P (B "定型规则.") " 我们现在定义" $lbm "的定型规则. 按照" $bl:id "所预期的含义, 我们添加了两条新的定型规则"
      $blL "和" $preL ", 并且将规则" $->E_lm "加以推广以处理带有" $bl:id "模态的类型.")
   ((Definition #:id "typing")
    (B "[定型规则]") " " $lbm "的定型上下文的定义类似于" $lm "的情形. 令" $tau
    "是一个映射, 它为每个个体常量" $c "指派一个类型常量" (app $tau $c) ". 定型系统" $lbm "是相对于" $tau
    "由" (Ref "fig-typing") "所示的推导规则定义的, 其中当"
    (&= Γ (en0 (&: $x_1 $A_1) (&: $x_2 $A_2) $..h (&: $x_n $A_n))) "时, " (Bl Γ) "表示定型上下文"
    (en0 (&: $x_1 (Bl $A_1)) (&: $x_2 (Bl $A_2)) $..h (&: $x_n (Bl $A_n))) ".")
   ((FigEntry #:id "fig-typing")
    $lbm "的定型规则"
    (Rules
     (split16
      (Rl $var (Vd $Γx (&: $x $A)))
      (Rl $const (Vd Γ (&: $c (app $tau $c)))))
     (split16
      (Rl $topL (Vd Γ (&: $M $top)))
      (Rl $blL (Vd (Bl Γ) (&: $M (Bl $A))) (Vd Γ (&: $M $A)))
      (Rl $preL (Vd Γ (&: $M $A)) (Vd0 (&pre $A $B)) (Vd Γ (&: $M $B))))
     (split16
      (Rl $->I (Vd $Γx (&: $M $B)) (Vd Γ (&: (Lam $x $M) $A->B)))
      (Rl $->E (Vd $Γ_1 (&: $M (@Bl^ $n $A->B))) (Vd $Γ_2 (&: $N (Bl^ $n $A)))
          (Vd (&cup $Γ_1 $Γ_2) (&: (Ap $M $N) (Bl^ $n $B)))))))
   (P "规则" $blL "表示了每个可能世界" $n "都有其后继" $n+1 "这一事实. 既然" (Vd Γ (&: $M $A)) "在世界" $n
      "中的解释与" (Vd (Bl Γ) (&: $M (Bl $A))) "在世界" $n+1 "中的解释相同, 那么只要"
      (Vd (Bl Γ) (&: $M (Bl $A))) "是有效的, " (Vd Γ (&: $M $A)) "就是有效的. 规则" $->E
      "允许我们对于每个" $A "和" $B "推导出"
      (Vd0 (&: (Lam $x (Lam $y (Ap $x $y))) (&-> $b_A->B (Bl $A) (Bl $B)))) ". 因此, " $b_A->B "和"
      $bA->bB "在" (Em "逻辑上") "是等价的, 尽管作为" $lambda "项的集合并不等价. 注意, "
      (&pre $bA->bB $b_A->B) ", 但是" (&npre $b_A->B $bA->bB) ".")
   ((Example #:id "curry-y")
    "我们可以在" $lbm "中推导出Curry的不动点组合子" $Y:bold "; 更准确地说, 以下判断是可推导的."
    (MB (Vd0 (&: (Lam $f (Ap (@ $Lfxx) (@ $Lfxx))) (&-> (@ $bX->X) $X))))
    "令公式" (&= $A (Mu $Y (&-> (Bl $Y) $X))) ", 并令推导" Π "如下:"
    (MB (&= Π
            (Rl $->I
                (Rl $->E
                    (Rl $var (Vd (&: $f $bX->X) (&: $f $bX->X)))
                    (Rl $->E
                        (Rl $eqL
                            (Rl $var (Vd (&: $x (Bl $A)) (&: $x (Bl $A))))
                            (Vd (&: $x (Bl $A)) (&: $x (Bl (@-> (Bl $A) $X)))))
                        (Rl $preL
                            (Rl $var (Vd (&: $x (Bl $A)) (&: $x (Bl $A))))
                            (Vd (&: $x (Bl $A)) (&: $x (BBl $A))))
                        (Vd (&: $x (Bl $A)) (&: $x:x (Bl $X))))
                    (Vd (&cm (&: $f $bX->X) (&: $x (Bl $A))) (&: $fxx $X)))
                (Vd (&: $f $bX->X) (&: $Lfxx (&-> (Bl $A) $X))))))
    "然后, 令" (&= Γ (en0 (&: $f $bX->X))) ", " (&= $L $Lfxx) ". 我们可以如下推导出" $Y:bold ":"
    (MB (Rl $->I
            (Rl $->E
                (Dv Π (Vd Γ (&: $L (&-> (Bl $A) $X))))
                (Rl $preL
                    (Dv Π (Vd Γ (&: $L (&-> (Bl $A) $X))))
                    (Vd Γ (&: $L (Bl $A))))
                (Vd Γ (&: $L:L $X)))
            (Vd0 (&: (Lam $f $L:L) (&-> (@ $bX->X) $X))))))
   (P "我们还可以观察到, Turing的不动点组合子"
      (let ((half (Lam $x (Lam $f (Ap $f (@ (Ap $x $x $f)))))))
        (Ap (@ half) (@ half)))
      "具有相同的类型. 类型" (&-> (@ $bX->X) $X)
      "为不动点组合子赋予了一个简明的公理含义; 它是说, 给定一个充当从" (Bl $X) "到" $X
      "的信息泵的函数, 不动点组合子可以产生" $X "的一个元素; 换言之, 它们提供了引言中讨论的归纳模式. "
      "因此, 这个类型使得我们能够使用不动点组合子来构造递归程序, 而无需分析它们的计算行为. 我们将在"
      (Ref "logic-of-programs") "中看到这种递归程序的一些例子.")
   (P (B $lbm "的基本性质.") " 定型系统" $lbm "享有一些基本性质, 例如主体归约性质.")
   ((Lemma #:id "lemma-bullet")
    "令" $Γ_1 "和" $Γ_2 "是满足" (&= (&cap (app $Dom $Γ_1) (app $Dom $Γ_2)) $none)
    "的定型上下文. 如果" (Vd (&cup $Γ_1 $Γ_2) (&: $M $A)) "是可推导的, 那么"
    (Vd (&cup (Bl $Γ_1) $Γ_2) (&: $M (Bl $A))) "也是可推导的.")
   ((Lemma #:id "substitution")
    (B "[代换引理]") " 如果" (Vd $Γx (&: $M $B)) "和" (Vd Γ (&: $N $A)) "是可推导的, 那么"
    (Vd Γ (&: (Sb $M (&/ $N $x)) $B)) "也是可推导的.")
   ((Theorem #:id "subject-reduction")
    (B "[主体归约]") " 如果" (Vd Γ (&: $M $A)) "是可推导的, 并且" (&->b $M $M^) ", 那么"
    (Vd Γ (&: $M^ $A)) "是可推导的.")
   ((proof) "对" $M "的结构进行归纳. 使用" (Ref "lemma-bullet") "和" (Ref "substitution") ".")
   (H2. "一种可实现性解释" #:id "realizability")
   (P "在本章中, 我们给出" $lbm "的一种可实现性解释, 并证明" $lbm "相对于这种解释的可靠性.")
   ((Definition #:id "sequences")
    "令" (Pair $T:script $sqsube:id) "是一个偏序集. 我们如下定义" $T:script "的元素的无穷序列的一个集合"
    (appl $A:script $T:script $sqsube:id) ":"
    (MB (&= (appl $A:script $T:script $sqsube:id)
            (setI (ang0 (&cm $t_0 $t_1 $t_2 $..h $t_k $..h))
                  (Txt "对于每个&nbsp;" $k "&nbsp;都有&nbsp;" (&sqsube (_ $t $k+1) $t_k))))
        ".")
    "我们将" (&in $t (appl $A:script $T:script $sqsube:id)) "的第" $k "个元素记作" $t_k ". 注意, " $t
    "从它的第" $0 "个元素" $t_0 "开始.")
   ((Definition #:id "interpretation")
    $lbm "的一个" (Em "可实现性解释") "是一个满足以下条件的元组" (Model $K:script $theta) ":"
    (Ol (Li (Model) "是" $Exp "的一个" $beta "-模型.")
        (Li (&sub $K:script $V:script) ".")
        (Li "对于每个" (&in $u $K:script) "和" (&in $v $V:script) "都有" (&in (&d* $u $v) $K:script) ".")
        (Li (&: $theta (&-> $TConst $AKV)) ".")
        (Li "对于每个" $c "和" $k "都有" (&in (app $sigma $c) (_ (app $theta (app $tau $c)) $k)) ".")))
   (P "我们称映射" (&: $xi (&-> $TVar $AKV)) "是一个" (Em "类型环境") ".")
   ((Definition #:id "type-semantics")
    (B "[类型的语义]") " 令" (Model $K:script $theta) "是" $lbm "的一个可实现性解释, " $xi
    "是一个类型环境. 我们如下为每个类型表达式" $A "指派" $AKV "的一个元素" (In^ $A) ":"
    (eqn*
     ((In $P $k) $= (_ (app $theta $P) $k))
     ((In $X $k) $= (_ (app $xi $X) $k))
     ((In (Bl $A) $k) $=
      (setI $u (Txt "对于每个&nbsp;" (&< $l $k) "&nbsp;都有&nbsp;" (&in $u (In $A $l)))))
     ((In $A->B $k) $=
      (curb
       (: $u (Mo "|" #:attr* '((stretchy "true") (symmetric "true")))
          (Tab "right left"
               (list (Txt "1.")
                     (Txt "对于每个&nbsp;" (&< $l $k) "&nbsp;都有&nbsp;" (&in $u (In $A->B $l)) "."))
               (list (Txt "2.")
                     (Txt "如果&nbsp;" $B "&nbsp;不是&nbsp;" $top "-变体, 那么对于每个&nbsp;"
                          (&in $v (In $A $k)) "&nbsp;都有&nbsp;" (&in (&d* $u $v) (In $B $k)) "."))
               (list (Txt "3.")
                     (Txt (&in $u $K:script) ", 或者对于某些&nbsp;" (&cm $x $rho) "&nbsp;和&nbsp;" $M
                          "&nbsp;有&nbsp;" (&= $u (DnV (Lam $x $M) $rho)) "."))))))
     ((In $muXA $k) $= (In $muXA/X $k))))
   (P "注意, " (In $A $k) "是通过对" (Pair $k (app $r $A)) "的字典序进行归纳定义的. 我们可以轻易验证, 对于每个"
      $k "都有" (&sub $K:script (In $A $k+1) (In $A $k)) ". 还应该注意到, 只要" $A "是一个" $top "-变体, 就有"
      (&= (In $A $k) $V:script) "; 因此, 对于" (app $I:script $A->B) "的定义的第2条来说, 条件"
      (Q "如果" $B "不是" $top "-变体") "是多余的. 集合" $K:script "在这个语义中扮演着一个颇为技术性的角色 (参见 "
      (Cites 21) "), 它仅用于在" (Ref "convergence") "的(2)和(3)的证明中证明某些类型的" $lambda
      "项是可头范式化的. 通常可以认为它是一个空集. " (&in $u (In $A->B $k)) "的第三个条件意味着, 除非对于某些"
      $y "和" $N "有" (&=b $M (Lam $y $N)) ", 否则我们会区分" (Lam $x (Ap $M $x)) "和" $M ", 即便" $M
      "具有函数类型. 注意, 对于每个" (&> $k $0) "都有" (&= (In $b_A->B $k) (In $bA->bB $k))
      ", 但是根据这个条件, " (&= (In $b_A->B $0) $V:script) "而" (&!= (In $bA->bB $0) $V:script) ". 因而, "
      (&sime $b_A->B $bA->bB) "在这个解释中不是有效的. 我们也可以考虑带有这个等式的" $lbm
      "的一个变体系统, 在那里为了得到其可靠性, 我们必须从" (&in $u (In $A->B $k))
      "中去掉第三个条件. 不过, 本文略去其细节.")
   (P "定型系统" $lbm "相对于这个语义是可靠的.")
   ((Lemma #:id "lemma-semantics")
    (Ol (Li "如果" (&sime $A $B) ", 那么" (&= (In^ $A) (In^ $B)) ".")
        (Li "如果" (&pre $A $B) ", 那么对于每个" $k "都有" (&sub (In $A $k) (In $B $k)) ".")))
   ((Theorem #:id "soundness")
    (B "[可靠性]") " 令元组" (Model $K:script $theta) "是" $lbm "的一个可实现性解释, " $xi
    "是一个类型环境. 如果" (Vd (Ctx $n) (&: $M $B)) "在" $lbm "中是可推导的, 那么对于每个"
    (&cm $k $xi) "和" $rho ", 只要对于每个" $i " (" (&= $i (&cm $1 $2 $..h $n)) ") 都有"
    (&in (app $rho $x_i) (In $A_i $k)) ", 就有" (&in (DnV $M $rho) (In $B $k)) ".")
   ((proof)
    "对推导进行归纳, 并按照推导中使用的最后一条规则分情况讨论. 大多数情况都是直接的. 对于" $preL
    "的情况, 使用" (Ref "lemma-semantics") ". 在" $->I "的情况下, 通过对" $k "进行归纳来证明.")
   (H2. "良类型的项的收敛" #:id "convergence-section")
   (P "可靠性定理保证了良类型的" $lambda "项会按照其类型收敛. 在本章中, 我们给出这类结果的一个总结.")
   ((Definition #:id "hnf")
    $lambda "项" $M "是一个" (Em "弱头范式") ", 如果" $M "具有以下形式之一: (1) " $c ", (2) " (Lam $x $N)
    ", 或者 (3) " (Ap $x $N_1 $N_2 $..h $N_n) " (" (&>= $n $0) "); " $M "是一个" (Em "头范式") ", 如果" $M
    "具有以下形式之一: (1) " $c ", 或者 (2) "
    (Lam $x_1 (Lam $x_2 (: $..h (Lam $x_m (Ap $y $N_1 $N_2 $..h $N_n))))) " ("
    (&>= (&cm $m $n) $0) ").")
   (P "如果对于某个(弱)头范式" $M^ "有" (&->*b $M $M^) ", 我们就说" $M (Em "具有(弱)头范式") ", 或者说"
      $M "是" (Em "可(弱)头范式化的") ". 注意, 如果" $M "是可(弱)头范式化的, 并且" (&=b $M $M^) ", 那么"
      $M^ "也是可(弱)头范式化的. 我们还按照头范式的这个定义, 以标准的方式定义" $lambda
      "项的Böhm树, 其中没有头范式的" $lambda "项由" $bottom "表示. 如果一个" $lambda "项的Böhm树中没有"
      $bottom "的出现, 我们就说这个" $lambda "项是" (Em "极大的") ".")
   ((Definition #:id "tail-finite")
    (B "[尾有限类型]") " 类型表达式" $A "是" (Em "尾有限的") "当且仅当对于某些"
    (&cm $n $m_1 $m_2 $..h $m_n) ", " (&cm $B_1 $B_2 $..h $B_n) "和" $C "有"
    (MB (&sime $A
               (@Bl^ $m_1
                     (&-> $B_1
                          (@Bl^ $m_2
                                (&-> $B_2
                                     (@Bl^ $m_3
                                           (&-> $B_3 $..h
                                                (: (@Bl^ $m_n (&-> $B_n $C)) $..h))))))))
        ",")
    "并且" (&nsime $C $top) ", 而且对于每个" (&cm $k $D) "和" $E "都有"
    (&nsime $C (@Bl^ $k (&-> $D $E)))
    ". {译注: 原文列举这些数时还包括了" $m_0 ", 但它并未在式子中出现.}")
   ((Definition #:id "etv")
    "令" $A "是一个类型表达式. 我们如下定义类型变量的集合" (app $ETV+ $A) "和" (app $ETV- $A) ":"
    (eqn*
     ((app $ETV+- $P) $= $none)
     ((app $ETV+ $X) $= (en0 $X))
     ((app $ETV- $X) $= $none)
     ((app $ETV+- (Bl $A)) $= (app $ETV+- $A))
     ((app $ETV+- $A->B) $=
      (Cases (list $none (Side "(" $B "是一个" $top "-变体)"))
             (list (&cup (app $ETV-+ $A) (app $ETV+- $B)) (Side "(否则)"))))
     ((app $ETV+- $muXA) $=
      (&cup (@ (&- (app $ETV+- $A) (en0 $X)))
            (Cases (list (&- (app $ETV-+ $A) (en0 $X)) (Side (@ (&in $X (app $ETV- $A)))))
                   (list $none (Side "(否则)")))))))
   (P "集合" (app $ETV+ $A) " (" (app $ETV- $A) ") 由在" $A
      "中有自由的正(负)出现的类型变量构成, 其中只要" $C "是一个" $top "-变体, 我们就忽略" $A "的任何子表达式"
      (&-> $B $C) ". 还要注意" (&sub (app $ETV+- $A) (app $FTV $A)) ".")
   ((Definition #:id "pn-finite")
    (B "[正有限类型和负有限类型]") " 类型表达式" $A "是" (Em "正(负)有限的") "当且仅当, 只要对于某些"
    $B "和" $X "有" (&sime $A (Sb $B (&/ $C $X))) ", 并且" (&in $X (app $ETV+ $B)) " ("
    (&in $X (app $ETV- $B)) ") 而" (&!in $X (app $ETV- $B)) " (" (&!in $X (app $ETV+ $B)) "), " $C
    "就是尾有限的.")
   (P "注意, 每个正有限的类型表达式都是尾有限的.")
   ((Proposition #:id "decidable")
    "给定类型表达式" $A "的以下三条性质是可判定的."
    (PList (list (&sime $A $top) ".")
           (list $A "是尾有限的.")
           (list $A "是正(负)有限的.")))
   ((proof #:n "(概要)")
    "由" (Ref "top-variant-equiv") "可以直接得到(1)的可判定性. 对于性质(2), 令" $V
    "是类型变量的一个集合, 并如下定义" (^ $TF $V) ":"
    (MB (Gram
         (list (^ $TF $V) $::= (Alt $TConst $X) (Side (@ (&in $X (&- $TVar $V)))))
         (list $ $\| (Alt (Bl (^ $TF $V)) (&-> $TExp (^ $TF $V))) $)
         (list $ $\| (Mu $X (^ $TF (&cup $V (en0 $X)))) (Side (@ (&in $X $TVar))))))
    "只需证明" $A "是尾有限的当且仅当" (&in $A (^ $TF $none)) ". 对于(3), 证明" $A
    "是正(负)有限的当且仅当" (&in $A $PF) " (" $NF "), 其中" $PF "和" $NF "定义如下:"
    (MB (Gram
         (list $PF $::= (Alt $TConst $TVar (Bl $PF) (&-> $NF $PF)) $)
         (list $ $\| $muXA
               (: $quad
                  (pare (Lines
                         (Txt (&in $muXA (^ $TF $none)) ",&nbsp;" (&in $A $PF) ", 并且")
                         (Txt "(a)&nbsp;" (&in $A $NF) "&nbsp;或者 (b)&nbsp;"
                              (&!in $X (app $ETV- $A)))))))))
    (MB (Gram
         (list $NF $::= (Alt $TConst $TVar (Bl $NF) (&-> $PF $NF)) $)
         (list $ $\| (&-> $TExp $A) (Side "(" $A "是一个" $top "-变体)"))
         (list $ $\| $muXA
               (: $quad
                  (pare (Lines
                         (Txt (&in $A $NF) ", 并且")
                         (Txt "(a)&nbsp;" (&in $muXA $PF) "&nbsp;或者 (b)&nbsp;"
                              (&!in $X (app $ETV- $A))))))))))
   ((Theorem #:id "convergence")
    (B "[收敛]") " 令" (Vd Γ (&: $M $A)) "是" $lbm "的一个可推导的定型判断."
    (PList (list "如果" (&nsime $A $top) ", 那么" $M "具有弱头范式.")
           (list "如果" $A "是尾有限的, 那么" $M "具有头范式.")
           (list "如果" $A "是正有限的, 并且对于每个" (&in $x (app $Dom Γ)) ", " (app Γ $x)
                 "都是负有限的, 那么" $M "是极大的.")))
   ((proof #:n "(概要)")
    "我们考虑" $Exp "的以下" $beta "-模型 (项模型) " (Model) ": {译注: 原文此处写作" $TExp
    ", 应为笔误.} "
    (Ul (Li (&= $V:script (&/ $Exp $=b)))
        (Li (&= (&d* $M $N) (Ap $M $N)))
        (Li (&= (app $sigma $c) $c))
        (Li (&= (DnV $x $rho) (app $rho $x)))
        (Li (&= (DnV $c $rho) $c))
        (Li (&= (DnV (Ap $M $N) $rho) (Ap (DnV $M $rho) (DnV $N $rho))))
        (Li (&= (DnV (Lam $x $M) $rho) (Lam $x (DnV $M (Sb $rho (&/ $x $x)))))))
    "令"
    (MB (&= (_ $K:script $0)
            (setI (Ap $x $N_1 $N_2 $..h $N_n)
                  (&cm (&in $x $Var) (&>= $n $0)
                       (Txt (&in $N_i $V:script) "&nbsp;" (@ (&= $i (&cm $1 $2 $..h $n)))))))
        ",")
    "并且对于每个" $k "和" (&in $P $TConst) ", 令"
    (MB (&= (_ (app $theta $P) $k)
            (&cup (_ $K:script $0)
                  (setI $M (Txt "对于某个&nbsp;" (&in $c $Const) "&nbsp;有&nbsp;" (&=b $M $c)))))
        ".")
    "我们可以轻易证明" (Model (_ $K:script $0) $theta) "是" $lbm "的一个可实现性解释. 将" $rho "和" $xi
    "分别固定为: 对于每个" $x ", " (&= (app $rho $x) $x) "; 对于每个" $k "和" $X ", "
    (&= (_ (app $xi $X) $k) (_ $K:script $0)) ". 于是, 根据" (Ref "soundness") ", 对于每个" $k "我们都有"
    (&in $M (In $A $k)) ", 因为" (&= (DnV $M $rho) $M) ", 并且对于每个" (&in $x (app $Dom Γ)) "都有"
    (: (&= (app $rho $x) $x) $in (&sub (_ $K:script $0) (In (app Γ $x) $k)))
    ". 我们可以通过对" $A "的形式分情况讨论来轻易证明(1), 因为我们可以假定" $A
    "是一个典范类型表达式. 对于(2), 证明是通过对" $A
    "的结构进行归纳来进行的. 至于(3), 则通过对Böhm树结点的深度进行归纳, 其中我们使用了(2)的结果; "
    "不过, 这个证明还需要一些技术性的引理.")
   (H2. $lbm "作为程序逻辑的基础" #:id "logic-of-programs")
   (P "定型系统" $lbm "及其解释可以轻易扩展以涵盖完整的命题类型和二阶类型. 例如, 我们可以为积类型添加以下规则."
      (Rules
       (Rl (Lb $c*:id (Roman "I")) (Vd Γ (&: $M $A_1)) (Vd Γ (&: $N $A_2))
           (Vd Γ (&: (Pair $M $N) (&c* $A_1 $A_2))))
       (: (Rl (Lb $c*:id (Roman "E")) (Vd Γ (&: $M (@Bl^ $n (&c* $A_1 $A_2))))
              (Vd Γ (&: (Ap (Prj $i) $M) (Bl^ $n $A_i))))
          (Side (@ (&= $i (&cm $1 $2))))))
      "借助于这样的扩展, " $lbm "可以成为范围广泛的程序的逻辑的基础. 在本章中, 我们给出一些例子.")
   (P (B "流.") " 类型" $X "的数据的流, 或者说无穷序列, 可以由类型" (Mu $Y (&c* $X (Bl $Y)))
      "表示. 既然这个类型是正有限的, 其元素就都是极大的. 我们可以使用诸如" $Y:bold
      "这样的不动点组合子来推导流上的递归程序; 例如, 程序"
      (Lam $x (Ap $Y:bold (@ (Lam $y (Pair $x $y))))) "生成由类型" $X "的给定值构成的常量流, 其类型为"
      (&-> $X $A) ", 而程序"
      (Ap $Y:bold (@ (Lam $f (Lam $x (Lam $y (Pair (Ap (Prj $1) $x)
                                                (Ap $f $y (@ (Ap (Prj $2) $x)))))))))
      "合并两个流, 其类型为" (&-> $A $A $A)
      ", 其中" (&= $A (Mu $Y (&c* $X (Bl $Y)))) ". 流上的更复杂的程序, 例如基于Eratosthenes筛法的素数生成器, 也是可推导的, "
      "只要将我们的逻辑扩展为一种谓词逻辑, 赋予其用于标注的算术 (强大到足以处理例如原始递归函数), "
      "并且允许诸如" (Bl^ $t $A) "这样的类型表达式作为合式的类型表达式, 其中" $t "是一个数值表达式.")
   (P (B "McCarthy的91函数.") " 有了这样一种向谓词逻辑的扩展, 我们就可以用不动点组合子构造范围广泛的递归程序, "
      "并保证它们的终止. 考虑以下递归程序, 它表示McCarthy的91函数:"
      (MB (&equiv (Ap $f $x) $91body) ".")
      "我们可以证明" $f "具有类型, 或者说满足规约, " $91type ", 其中" $n "取遍非负整数, 而" (nat $n)
      "表示非负整数" $n "的实现; " $monus "和" $g "是在算术中如下定义的原始递归函数:"
      (eqn*
       ((&monus $x $y) $equiv
        (Cases (list (&- $x $y) (Side "(如果" (&>= $x $y) ")"))
               (list $0 (Side "(否则)"))))
       ((g $x) $equiv
        (Cases (list $x-10 (Side "(如果" (&> $x $n100) ")"))
               (list $n91 (Side "(否则)")))))
      "并且" (Fa $n (app $A $n)) "解释为:"
      (MB (&= (In (Fa $n (app $A $n)) $k)
              (setI $u (Txt "对于所有&nbsp;" $n "&nbsp;都有&nbsp;" (&in $u (In (app $A $n) $k)))))
          ".")
      "设" (&: $f (Bl $91type)) ", 并且" (&: $x (nat $n)) ". " $Y:bold "的类型保证了只需证明:"
      (MB (&: $91body $91type) ".")
      "我们假定" $- "和" $+ "分别满足"
      (Fa $m (Fa $n (&-> (nat $m) (nat $n) (nat (&monus $m $n))))) "和"
      (Fa $m (Fa $n (&-> (nat $m) (nat $n) (nat $n+m))))
      ". {译注: 原文将前者的结果写作" (nat (&monus $n $m)) ", 应为笔误, 因为下文需要" $x-10 "具有类型"
      (nat (&monus $n $n10)) ".} 首先, 我们得到:"
      (MB (&: $fx+11 (: $bl (Bl^ (&monus $n101 (@ (&+ $n $n11))) (nat (g (&+ $n $n11)))))) ".")
      "如果" (&<= $n $n90) ", 那么根据" $monus "和" $g "的定义, 我们得到"
      (&: $fx+11 (Bl^ (&monus $n91 $n) (nat $n91))) "; 因此, "
      (&: $ffx+11 (Bl^ (&monus $n91 $n) (Bl^ (&monus $n101 $n91) (nat (g $n91)))))
      ", 这等价于" (Bl^ $101-n (nat $n91)) ". 另一方面, 如果" (: (&< $n90 $n) $<= $n100)
      ", 那么我们类似地得到" (&: $fx+11 (Bl (nat $n+1))) "; 因此, "
      (&: $ffx+11 (: $bl (Bl^ (&monus $n101 (@ $n+1)) (nat (g $n+1)))))
      ", 这也等价于" (Bl^ $101-n (nat $n91)) ". 否则, 即如果" (&< $n100 $n) ", 显然有"
      (&: $x-10 (nat (g $n))) ".")
   (P "在这个推导之中, 不动点组合子充当了引言中讨论的归纳模式, 其中的序列" (&cm $S_0 $S_1 $S_2 $..h $S_n)
      "如下:"
      (eqn*
       ($S_0 $= $V:script)
       ((_ $S $k+1) $=
        (setI $f (Fa (&>= $n (&monus $n101 $k)) (&= (app $f $n) (g $n))))))
      "还要注意, 如果" (In (nat $n) $k) "不依赖于" $k ", 那么" (Vd0 (&: $f $91type))
      "的解释蕴涵对于每个" $k "都有" (&in $f (In $91type0 $k))
      ". 因此, 类型表达式表面上的复杂性并不是本质的, 并且可以观察到, 如果我们引入另一个模态, 记作" $box:id
      ", 那么" (Vd0 (&: $f $91type0)) "就可以从" (Vd0 (&: $f $91type)) "形式地推导出来. 这个模态解释为"
      (MB (&= (In (Bx $A) $k)
              (setI $u (Txt "对于每个&nbsp;" $l "&nbsp;都有&nbsp;" (&in $u (In $A $l)))))
          ",")
      "并且相应地享有以下子类型关系和定型规则:"
      (Ul (Li (&pre $A $B) "蕴涵" (&pre (Bx $A) (Bx $B)))
          (Li (&pre (Bx (@ $A->B)) (&-> (Bx $A) (Bx $B))))
          (Li (&pre (Bx $A) $A))
          (Li (&pre (Bx $A) (Bx (Bx $A))))
          (Li (&pre (Bx (Bl^ $t $A)) (Bx $A)))
          (Li (&pre (nat $n) (Bx (nat $n)))))
      (Rules
       (split16
        (Rl $boxL (Vd Γ (&: $M $A)) (Vd (Bx Γ) (&: $M (Bx $A))))
        (Rl $blL (Vd (&cup (Bx $Γ_1) (Bl $Γ_2)) (&: $M (Bl $A)))
            (Vd (&cup (Bx $Γ_1) $Γ_2) (&: $M $A)))))
      "这里的规则" $blL "取代了" (Ref "fig-typing") "中原来的规则. 递归类型变量不允许出现于" $box:id
      "算子的辖域之内, 并且" (In $A $k) "现在通过对" (ang0 (&cm (app $b $A) $k (app $r $A)))
      "的字典序进行归纳来定义, 其中" (app $b $A) "是" $A "中" $box:id "的嵌套出现的深度.")
   (P (B (NAT $n) "的例子.") " 我们现在重新考虑带有加法方法的面向对象自然数的例子. 我们将" (NAT $n)
      "的定义修订如下:"
      (NatDef Bl)
      "于是, " $add "和" $add^ "的规约现在就不同了:"
      (eqn*
       ($add $: (Fa $n (Fa $m (&-> (NAT $n) (Bl (NAT $m)) (Bl (NAT $n+m))))))
       ($add^ $: (Fa $n (Fa $m (&-> (Bl (NAT $n)) (NAT $m) (Bl (NAT $n+m)))))))
      "我们可以证明" (&: $s:bold $stype) ", 方法是从" (&: $s:bold (Bl $stype)) "和" (&: $x (NAT $n)) "推导出"
      (&: $sbody (NAT $n+1)) ". 显然, "
      (MB (&: (Ap (Inj $2) $x)
              (&+ (@ (&= $n+1 $0))
                  (@ (&conj (&> $n+1 $0) (Bl (NAT (&- $n+1 $1)))))))
          ".")
      "如果" (&: $y (Bl (NAT $m))) ", 我们就得到" (&: (Ap $s:bold $y) (Bl (NAT (&+ $m $1)))) ", 从而"
      (MB (&: (Ap $add $x (@ (Ap $s:bold $y))) (Bl (NAT (&+ $n $1 $m)))) ".")
      "因而我们得到" (&: $sbody (NAT $n+1)) ". 注意, 另一方面, 在类似的假设之下, 我们只能得到"
      (MB (&: (Ap $add^ $x (@ (Ap $succ^ $y))) (BBl (NAT (&+ $n $1 $m)))) ",")
      "而无法推导出" (&: $succ^ $stype) ".")
   (H2. "结语" #:id "conclusion")
   (P "我们呈现了一个带有递归类型的模态定型系统, 并证明了其相对于一个可实现性解释的可靠性, "
      "以及良类型的项会按照其类型收敛. " $lbm
      "类型的类型检查, 可类型化性和居留性的可判定性问题仍然是开放的. "
      "尽管我们将其呈现为一个定型系统, 但我们并不打算将它直接应用于编程语言的类型系统. "
      "既然我们的框架断言了推导出来的程序的收敛, 那么为一般的递归程序定型自然就需要某种 (经典的) 算术, "
      "正如91函数的情形所示, 而这会使得机械的类型检查成为不可能. "
      "我们的目标是在证明即程序的范式下刻画范围更广的程序, 并赋予它们一种保持程序组合性的公理语义. "
      "我们已经看到, 我们的方法适用于一些有趣的程序, 例如不动点组合子和带有二元方法的对象, "
      "它们在通常的框架中尚未得到刻画.")
   (P "关于恰当的类型表达式的不动点的存在性 (在我们的情形下是" (Ref "lemma-semantics")
      "的第1条 {译注: 原文写作Lemma 3.1}), 类似的结果在历史上可以追溯到可证性逻辑的不动点定理 (见 " (Cites 5 18)
      "). 不同之处在于, 我们的逻辑是直觉主义的, 并且不动点被当作实现子的集合. "
      "有趣的是, 通过对不动点组合子的类型" (&-> (@ $bX->X) $X) "应用" $preL ", 我们还可以推导出"
      (&-> (Bl (@ $bX->X)) (Bl $X)) ", 即表示(经典)Kripke框架的良基性的Löb公理模式"
      (&-> (Bx (@-> (Bx $phi) $phi)) (Bx $phi)) ". 应该观察到, 基于直觉主义框架 (在其中"
      (&-> $phi (Bx $phi)) "是有效的), " (&-> (@-> (Bx $phi) $phi) $phi)
      "是有效的当且仅当框架是良基的.")
   (P "我们对于" $lbm "所预期的语义暗示着, 我们的模态逻辑可能与某种具有有限过去和无限未来的离散线性时间的时态逻辑有关, "
      "其中模态算子" $bl:id "对应于" (Q "前一时刻") "或者说" (Q "昨天") "模态. Gabbay和Hodkinson讨论过这样一种时态逻辑及其不动点算子 "
      (Cites 12 16) "; 不过, 它与" $lbm "的关系并不显然, 因为他们的时态逻辑是基于经典逻辑的.")
   (H2 "致谢")
   (P "作者非常感激Solomon Feferman教授所提供的机会, 使得本研究的主要部分能够在Stanford大学富有启发性的环境中展开. "
      "也感谢匿名审稿人对本文初稿提出的有益意见.")
   (H2 "参考文献")
   (Bib
    (list "M. Abadi and L. Cardelli. " (I "A theory of objects") ". Springer-Verlag, 1996.")
    (list "R. M. Amadio. Recursion over realizability structure. "
          (I "Information and Computation") ", 91(1):55-85, 1991.")
    (list "R. M. Amadio and L. Cardelli. Subtyping recursive types. "
          (I "ACM Transactions on Programming Languages and Systems") ", 15(4):575-631, 1993.")
    (list "H. P. Barendregt. Lambda calculi with types. In S. Abramsky, D. M. Gabbay, and T. S. E. Maibaum, editors, "
          (I "Handbook of Logic in Computer Science")
          ", volume 2, pages 118-309. Oxford University Press, 1992.")
    (list "G. Boolos. " (I "The logic of provability") ". Cambridge University Press, 1993.")
    (list "K. B. Bruce, L. Cardelli, and B. C. Pierce. Comparing object encodings. "
          (I "Information and Computation") ", 155:108-133, 1999.")
    (list "L. Cardelli. Amber. In G. Cousineau, P.-L. Curien, and B. Robinet, editors, "
          (I "Combinators and functional programming languages") ", volume 242 of "
          (I "Lecture Notes in Computer Science") ", pages 21-47. Springer-Verlag, 1986.")
    (list "F. Cardone and M. Coppo. Type inference with recursive types: syntax and semantics. "
          (I "Information and Computation") ", 92(1):48-80, 1991.")
    (list "R. L. Constable, S. Allen, H. Bromely, W. Cleveland, et al. "
          (I "Implementing Mathematics with the Nuprl Proof Development System")
          ". Prentice-Hall, 1986.")
    (list "R. L. Constable and N. P. Mendler. Recursive definitions in type theory. In "
          (I "Logics of Programs") ", volume 193 of " (I "Lecture Notes in Computer Science")
          ", pages 61-78. Springer-Verlag, 1985.")
    (list "R. L. Constable and S. F. Smith. Partial objects in constructive type theory. In "
          (I "Proceedings of the 2nd IEEE Symposium on Logic in Computer Science")
          ", pages 183-193. IEEE Computer Society Press, 1987.")
    (list "D. M. Gabbay. The declarative past and imperative future. In "
          (I "Temporal logic in specification") ", volume 398 of "
          (I "Lecture Notes in Computer Science") ", pages 409-448. Springer-Verlag, 1989.")
    (list "Y. Gurevich and S. Shelah. Fixed-point extensions of first-order logic. "
          (I "Annals of Pure and Applied Logic") ", 32(3):265-280, 1986.")
    (list "S. Hayashi and H. Nakano. " (I "PX: A Computational Logic") ". The MIT Press, 1988.")
    (list "R. Hindley. The completeness theorem for typing " $lambda "-terms. "
          (I "Theoretical Computer Science") ", 22:1-17, 1983.")
    (list "I. M. Hodkinson. On Gabbay's temporal fixed point operator. "
          (I "Theoretical Computer Science") ", 139:1-25, 1995.")
    (list "W. A. Howard. The formulae-as-types notion of construction. In R. J. Hindley and J. P. Seldin, editors, "
          (I "To H.B. Curry: Essays on Combinatory Logic, Lambda Calculus and Formalism")
          ", pages 480-490. Academic Press, 1980.")
    (list "G. Japaridze and D. de Jongh. The logic of provability. In "
          (I "Handbook of proof theory") ", pages 475-546. North Holland, 1998.")
    (list "S. Kobayashi and M. Tatsuta. Realizability interpretation of generalized inductive definitions. "
          (I "Theoretical Computer Science") ", 131(1):121-138, 1994.")
    (list "D. C. Kozen. Results on the propositional " $mu "-calculus. "
          (I "Theoretical Computer Science") ", 27(3):333-354, 1983.")
    (list "D. Leivant. Typing and computational properties of lambda expressions. "
          (I "Theoretical Computer Science") ", 44(1):51-68, 1986.")
    (list "D. B. MacQueen, G. D. Plotkin, and R. Sethi. An ideal model for recursive polymorphic types. "
          (I "Information and Computation") ", 71:95-130, 1986.")
    (list "C. Paulin-Mohring. Extracting " (_ $F $omega)
          "'s programs from proofs in the calculus of constructions. In "
          (I "Proceedings of the 16th ACM Symposium on Principles of Programming Languages")
          ", pages 89-104, 1989.")
    (list "V. R. Pratt. A decidable " $mu "-calculus (preliminary report). In "
          (I "Proceedings of the 22nd IEEE Symposium on Foundation of Computer Science")
          ", pages 421-427, 1981.")
    (list "D. S. Scott. A type-theoretical alternative to ISWIM, CUCH, OWHY. "
          (I "Theoretical Computer Science") ", 121:411-440, 1993.")
    (list "M. Tatsuta. Realizability interpretation of coinductive definitions and program synthesis with streams. "
          (I "Theoretical Computer Science") ", 122:119-136, 1994."))
   )))
