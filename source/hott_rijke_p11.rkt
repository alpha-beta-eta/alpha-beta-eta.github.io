#lang racket
(provide hott_rijke_p11)
(require SMathML "hott_rijke_defs.rkt")
;local notation
(define-sf*
  ($Prop "Prop")
  ($Set:sf "Set")
  ($Eq-Rel "Eq-Rel")
  ($is-eq-class "is-equivalence-class")
  ($is-small "is-small")
  ($is-locally-small "is-locally-small")
  ($is-partition "is-partition")
  ($Partition "Partition")
  ($is-choice-of-reps "is-choice-of-reps")
  ($gcd:sf "gcd")
  ($is-conn "is-conn")
  ($PreOrd "PreOrd")
  ($Pos "Pos")
  ($op:sf "op")
  ($Retr "Retr")
  ($decomp "-decomp")
  ($is-wpc "is-weakly-path-constant")
  ($prime:sf "prime")
  ($d:sf "d")
  ($c:sf "c"))
(define $im:rm (Rm "im"))
(define (ImOf f) (app $im:rm f))
(define $BS (It "BS"))
(define $Vu $V:script)
(define $Prop_U (_ $Prop $Universe))
(define $Prop_V (_ $Prop $Vu))
(define $Prop^A_U (_^ $Prop $Universe $A))
(define $Set_U (_ $Set:sf $Universe))
(define $U+ (^ $Universe $+))
(define (EqRel A) (app (_ $Eq-Rel $Universe) A))
(define (IsSmall X) (app (_ $is-small $Universe) X))
(define (Partition A) (app (_ $Partition (&cm $Universe $Vu)) A))
(define (P+ A) (app (_^ $P:script $Universe $+) A))
(define $q^* (^ $q (Mo "*")))
(define $R~ (Mover #:attr* '((accent "true")) $R (Mo "~")))
(define $Qs_A (_ $Q:script $A))
(define $Ks_A (_ $K:script $A))
(define $Fin_k (_ $Fin $k))
(define $Fin_k+1 (_ $Fin (&+ $k $1)))
(define $blank (Mi "&ndash;"))
(define $dot (Mo "."))
(define $comma (Mo ","))
(define (Cls x [R $R]) (_ (bra0 x) R))
(define (R2 x y) (appl $R x y))
(define (Exists b . body) (: (_ $exists (@ b)) (apply : body)))
(define (Forall b . body) (: (_ $forall (@ b)) (apply : body)))
(define (appB f x) (: f $af (pare x)))
;truncations
(define $Vb0 (Mo "&Verbar;" #:attr* '((stretchy "false") (lspace "0") (rspace "0"))))
(define $Vb (Mo "&Verbar;" #:attr* '((stretchy "true") (fence "true") (lspace "0") (rspace "0"))))
(define (Trunc x) (: $Vb0 x $Vb0))
(define (TruncB x) (: $Vb x $Vb))
(define (Trunc0 x) (_ (Trunc x) $0))
(define (Fib f y) (app (_ $fib f) y))
(define (Mod a b k) (: (&equiv a b) (Mo "mod" #:attr* '((lspace "0.8em") (rspace "0.3em"))) k))
(define (Binom a b) (pare (Mfrac #:attr* '((linethickness "0")) a b)))
(define (Stirling a b) (curb (Mfrac #:attr* '((linethickness "0")) a b)))
(define (xto l) (Mover $--> l))
(define (simP a b) (: a (_ $htpy $P) b))
;diagrams
(define (TriRight a b c ab ac bc #:dashed? [dashed? #f] #:tail? [tail? #f] #:wc [wc 50])
  (CD 250 130
      `((a . ,(N 45 25 a))
        (b . ,(N 205 25 b))
        (c . ,(N 125 105 c #:w wc)))
      (E 'a 'b (sm ab))
      (E 'a 'c (sm ac) #:side 1)
      (E 'b 'c (if bc (sm bc) #f) #:dashed? dashed? #:tail? tail?)))
(define (TriDown a b x ab ax bx #:wb [wb 50] #:wx [wx 50])
  (CD 250 130
      `((a . ,(N 45 25 a))
        (b . ,(N 45 105 b #:w wb))
        (x . ,(N 195 105 x #:w wx)))
      (E 'a 'b (sm ab) #:side 1)
      (E 'a 'x (sm ax))
      (E 'b 'x (if bx (sm bx) #f) #:side 1 #:dashed? #t)))
(define (TriApex a l r al ar lr #:wl [wl 50] #:wr [wr 50])
  (CD 250 130
      `((a . ,(N 125 25 a))
        (l . ,(N 45 105 l #:w wl))
        (r . ,(N 205 105 r #:w wr)))
      (E 'a 'l (sm al) #:side 1)
      (E 'a 'r (sm ar))
      (E 'l 'r (if lr (sm lr) #f) #:side 1)))
(define (TriUp a p b ap ab #:wb [wb 50])
  (CD 250 130
      `((a . ,(N 45 25 a))
        (p . ,(N 195 25 p))
        (b . ,(N 45 105 b #:w wb)))
      (E 'a 'p (sm ap))
      (E 'a 'b (sm ab) #:side 1)
      (E 'b 'p #f #:dashed? #t)))
(define hott_rijke_p11
  (list
   (H2. "集合商" #:id "ch-18")
   (P "在本章中, 我们构造一个类型关于一个等价关系的商. "
      "所谓等价关系, 我们指的是一个自反的, 对称的, 传递的二元关系" $R
      ", 并且我们还要求联系" $x "和" $y "的类型" (R2 $x $y)
      "是一个命题. 因此, 如果" $Universe "是一个对每个" (Ty (&cm $x $y) $A)
      "都包含" (R2 $x $y) "的宇宙, 那么我们可以把" $R "看作一个映射"
      (MB (Ty $R (&-> $A (@ (&-> $A $Prop_U)))) ".")
      "商" (&/ $A $R) "被构造为等价类的类型, 而它不过是映射"
      (Ty $R (&-> $A (@ (&-> $A $Prop_U)))) "的像. "
      "这一关于等价关系的商的构造与经典集合论中商集的构造非常相像. "
      "集合商的例子在数学中比比皆是. 我们在本章中讨论其中两个: "
      "有理数的类型和类型的集合截断.")
   (P "然而, 我们把集合商构造为映射" (Ty $R (&-> $A (@ (&-> $A $Prop_U))))
      "的像, 这一做法有一个微妙的问题. 商" (&/ $A $R) "在哪个宇宙中? "
      "注意, " $Prop_U "是后继宇宙" $U+ "中的一个类型, 后继宇宙是在"
      (Ref "e-6.2.3") "中构造的. 因此函数类型" (&-> $A $Prop_U) "以及商"
      (&/ $A $R) "也都是" $U+ "中的类型. 这似乎令人遗憾, "
      "因为在Zermelo-Fraenkel集合论中, 一个集合关于一个等价关系的商是一个普通的集合, "
      "而不是一个更一般的类.")
   (P "为了处理集合商的大小问题, 我们将引入类型论的替换公理. "
      "这条公理类似于Zermelo-Fraenkel集合论中的替换公理, "
      "后者断言一个集合在任意函数下的像仍是一个集合. "
      "类型论的替换性质断言, 对于任意从" $Universe "中的类型" $A
      "到类型" $B "的映射" (Ty $f (&-> $A $B)) ", 只要" $B "的相等类型都等价于"
      $Universe "中的类型, " $f "的像也就等价于" $Universe "中的一个类型. "
      "替换公理既可以直接假定, 也可以从宇宙对某些" (Em "高阶归纳类型")
      "封闭这一假定中证明出来, 因此它被认为是一个非常温和的假定.")
   (H3. "等价关系与替换公理" #:id "sec-18.1")
   ((Definition #:id "e-18.1.1")
    "考虑一个类型" $A "和一个宇宙" $Universe ". 设"
    (Ty $R (&-> $A (@ (&-> $A $Prop_U)))) "是" $A "上一个取值于"
    $Universe "中的命题的二元关系. 如果" $R "配备了"
    (MB (Tab "right center left"
             (list $rho $: (Pi (Ty $x $A) (R2 $x $x)))
             (list $sigma $: (Pi (Ty (&cm $x $y) $A) (&-> (R2 $x $y) (R2 $y $x))))
             (list $tau $: (Pi (Ty (&cm $x $y $z) $A)
                               (&-> (R2 $x $y) (@ (&-> (R2 $y $z) (R2 $x $z))))))))
    "作为" $R "是自反的, 对称的和传递的见证, 我们就说" $R "是一个"
    (B "等价关系") ". 我们把" $A "上所有取值于" $Universe
    "中的命题的等价关系构成的类型记作" (EqRel $A) ".")
   ((Definition #:id "e-18.1.2")
    "设" (Ty $R (&-> $A (@ (&-> $A $Prop_U)))) "是一个等价关系. 如果一个子类型"
    (Ty $P (&-> $A $Prop_U)) "满足条件"
    (MB (&:= (app $is-eq-class $P)
             (Exists (Ty $x $A) (Forall (Ty $y $A) (&<-> (app $P $y) (R2 $x $y))))) ",")
    "就说它是一个" (B "等价类") ". 我们把" (&/ $A $R)
    "定义为等价类的类型, 即我们定义"
    (MB (&:= (&/ $A $R) (Sigma (Ty $P (&-> $A $Prop_U)) (app $is-eq-class $P))) ".")
    "此外, 我们把" (Ty $x $A) "的" (B "等价类") "定义为"
    (MB (&:= (Cls $x) (app $R $x)) ",")
    "它确实是一个等价类. 有时我们把映射" (&\|-> $x (Cls $x)) "记作"
    (Ty $q_R (&-> $A (&/ $A $R))) ".")
   (P "换言之, " (&/ $A $R) "是映射" (Ty $R (&-> $A (@ (&-> $A $Prop_U))))
      "的像. 在下面的命题中, 我们刻画" (&/ $A $R)
      "的相等类型. 作为推论, 我们得到等价"
      (MB (&simeq (@ (&= (Cls $x) (Cls $y))) (R2 $x $y)) ",")
      "这说明了把商" (&/ $A $R) "定义为等价类的类型是合理的. "
      "注意, 在刻画" (&/ $A $R) "的相等类型时, 我们用到了命题外延性.")
   ((Proposition #:id "e-18.1.3")
    "设" (Ty $R (&-> $A (@ (&-> $A $Prop_U)))) "是一个等价关系. 此外, 考虑"
    (Ty $x $A) "和一个等价类" $P ". 那么典范映射"
    (MB (&-> (@ (&= (Cls $x) $P)) (app $P $x)))
    "是一个等价.")
   ((proof)
    "由" (Ref "e-11.2.2") ", 只需证明全空间"
    (MB (Sigma (Ty $P (&/ $A $R)) (app $P $x)))
    "是可缩的. 收缩中心当然是" (Cls $x) ", 由" $R "的自反性, 它满足"
    (app (Cls $x) $x) ". 剩下要构造一个收缩. 由于"
    (Sigma (Ty $P (&/ $A $R)) (app $P $x)) "是" (&/ $A $R)
    "的一个子类型, 我们通过证明只要" (app $P $x) "成立就有"
    (MB (&= (Cls $x) $P))
    "来构造收缩. 由于" $P "是一个等价类, 存在一个元素" (Ty $y $A)
    "使得" (&= $P (Cls $y)) ". 注意我们的目标是一个命题, 所以可以假定我们有这样一个"
    $y ". 由" (app $P $x) "成立的假定可知" (R2 $x $y)
    "成立. 因此, 为了完成证明, 只需在假定" (R2 $x $y) "成立的条件下证明"
    (MB (&= (Cls $x) (Cls $y)) ".")
    "由函数外延性和命题外延性, 这等价于证明"
    (MB (Pi (Ty $z $A) (&<-> (R2 $x $z) (R2 $y $z))) ",")
    "而这可以由" $R "是一个等价关系的假定直接得出.")
   ((Corollary #:id "e-18.1.4")
    "考虑类型" $A "上的一个等价关系" $R ", 并设" (Ty (&cm $x $y) $A)
    ". 那么有一个等价"
    (MB (&simeq (@ (&= (Cls $x) (Cls $y))) (R2 $x $y)) "."))
   ((Remark #:id "e-18.1.5")
    "注意, " $Universe "中的一个等价关系的等价类的类型是宇宙" $U+
    "中的一个类型, " $U+ "包含" $Universe "以及" $Universe
    "中的每个类型; 事实上, 它是任何包含" $Universe "以及" $Universe
    "中每个类型的宇宙" $Vu "中的一个类型. 确实, " $Universe "中的命题的类型"
    (MB (&jeq $Prop_U (Sigma (Ty $X $Universe) (app $is-prop $X))))
    "是" $Vu "中的一个类型. 由此可知类型" (&-> $A $Prop_U) "是" $Vu
    "中的一个类型. " $Universe "中" $A "上的一个等价关系" $R
    "的等价类的类型是" $Universe "中" (&-> $A $Prop_U)
    "的一个子类型, 所以我们得出结论: " (&/ $A $R) "是" $Vu "中的一个类型.")
   (P "另一方面, 在经典数学中, 我们认为一个等价关系的等价类所构成的类是一个(小的)集合. "
      "我们将引入替换公理, 以确保类型论中的集合商是小的. "
      "回忆一下, 在集合论中, 替换公理断言, 对于任意以集合" $I
      "为指标的集合族" (_ (cur0 $X_i) (&in $i $I)) ", 都有一个集合"
      (: $X (bra0 $I)) ", 它恰好由这样的集合" $x "组成: 存在某个"
      (&in $i $I) "使得" (&in $x $X_i) ". 换言之: "
      "一个以集合为指标的集合族的像仍是一个集合. 没有替换公理的话, "
      (: $X (bra0 $I)) "将是一个类.")
   (P "在类型论中, 我们可以类似地问, 假定" $I "是" $Universe
      "-小的, 映射" (Ty $X (&-> $I $Universe)) "的像是否是" $Universe
      "-小的. 替换公理解决了这个问题的一个更一般的变体. "
      "关键的观察是, 由泛等公理, " $Universe "的相等类型是" $Universe
      "-小的. 换言之, 泛等宇宙在如下意义上是局部小的.")
   ((Definition #:id "e-18.1.6")
    "考虑一个宇宙" $Universe ". 如果对于每个" (Ty (&cm $x $y) $A)
    ", 相等类型" (&= $x $y) "都是" $Universe "-小的, 就说类型" $A "是"
    (B "局部" $Universe "-小的") ". 我们记"
    (MB (&:= (app (_ $is-locally-small $Universe) $A)
             (Pi (Ty (&cm $x $y) $A) (IsSmall (&= $x $y)))) ".")
    "类似地, 如果映射" (Ty $f (&-> $A $B)) "的所有纤维都是局部" $Universe
    "-小的, 就说它是" (B "局部" $Universe "-小的") ".")
   ((Example #:id "e-18.1.7")
    (Enum "i"
          (Li "任何" $Universe "-小的类型也都是局部" $Universe "-小的.")
          (Li "任何命题关于任何宇宙" $Universe "都是局部小的.")
          (Li "任何泛等宇宙" $Universe "都是局部" $Universe
              "-小的, 因为由泛等公理, 对每个" (Ty (&cm $A $B) $Universe) ", 我们都有一个等价"
              (MB (&simeq (@ (&= $A $B)) (@ (&simeq $A $B))) ",")
              "而类型" (&simeq $A $B) "在" $Universe "中.")
          (Li "对于" $Universe "-小的类型" $A "上的任意一族局部" $Universe
              "-小的类型" $B ", 依赖积" (Pi (Ty $x $A) (app $B $x)) "是局部"
              $Universe "-小的.")))
   (P "现在我们准备好假定替换公理了.")
   ((Axiom #:id "e-18.1.8")
    (B "[替换公理]") " 对于任意宇宙" $Universe
    ", 我们假定, 对于任意从一个" $Universe "-小的类型" $A "到一个局部"
    $Universe "-小的类型" $B "的映射" (Ty $f (&-> $A $B)) ", " $f "的像是"
    $Universe "-小的.")
   ((Example #:id "e-18.1.9")
    "对于任意类型" (Ty $A $Universe) ", 由" $Universe "中所有仅仅等价于" $A
    "的类型构成的类型" (_ $Universe $A) "等价于常值映射"
    (Ty (_ $const $A) (&-> $unit $Universe)) "的像. 由于" $unit "是小的, 且"
    $Universe "是局部" $Universe "-小的, 由替换公理可知" (_ $Universe $A)
    "是" $Universe "-小的.")
   ((Example #:id "e-18.1.10")
    $Universe "中所有有限类型构成的类型" $FF "等价于映射"
    (MB (Ty $Fin (&-> $NN $Universe)))
    "的像. 由于" $NN "是" $Universe "-小的, 且" $Universe "是局部" $Universe
    "-小的, 由替换公理可知" $FF "是" $Universe "-小的.")
   ((Example #:id "e-18.1.11")
    "考虑" $Universe "中的一个类型" $A "以及" $A "上" $Universe
    "中的一个等价关系" $R ". 那么类型" (&/ $A $R) "是" $Universe
    "-小的, 因为它等价于映射"
    (MB (Ty $R (&-> $A (@ (&-> $A $Prop_U)))))
    "的像, 而这个映射把" $Universe "-小的类型" $A "映到局部" $Universe
    "-小的类型" (&-> $A $Prop_U) "中.")
   (H3. "集合商的泛性质" #:id "sec-18.2")
   (P "商" (&/ $A $R) "被构造为" $R "的像, 所以我们得到一个交换三角形"
      (TriRight $A (&/ $A $R) (: $Prop^A_U $comma) $q_R $R $i_R #:tail? #t #:wc 60)
      "而嵌入" (Ty $i_R (&-> (&/ $A $R) $Prop^A_U)) "满足" $R
      "的像的泛性质. 然而, 这个泛性质并不是通常的商的泛性质.")
   ((Definition #:id "e-18.2.1")
    "考虑一个到集合" $B "中的映射" (Ty $q (&-> $A $B)) ", 它满足性质: 对所有"
    (Ty (&cm $x $y) $A) "都有"
    (MB (&-> (R2 $x $y) (@ (&= (app $q $x) (app $q $y)))) ".")
    "我们说" (Ty $q (&-> $A $B)) (B "是" $R "的一个集合商")
    ", 或者说" $q "满足" (B "关于" $R "的集合商的泛性质") ", 是指: 对于每个到集合"
    $X "中的映射" (Ty $f (&-> $A $X)) ", 只要" (R2 $x $y) "成立就有"
    (&= (app $f $x) (app $f $y)) ", 就存在唯一的扩张"
    (TriDown $A $B (: $X $dot) $q $f #f))
   ((Remark #:id "e-18.2.2")
    "形式地, 我们如下表达关于" $R "的商的泛性质. 考虑一个映射"
    (Ty $q (&-> $A $B)) ", 它满足性质"
    (MB (Ty $H (Pi (Ty (&cm $x $y) $A) (&-> (R2 $x $y) (@ (&= (app $q $x) (app $q $y)))))) ".")
    "{译注: 原文此处写作" (&= (app $f $x) (app $f $y)) ", 应为" (&= (app $q $x) (app $q $y))
    ", 是笔误.} 那么对于任意集合" $X ", 都有一个映射"
    (MB (Ty $q^* (&-> (@ (&-> $B $X))
                      (pare (Sigma (Ty $f (&-> $A $X))
                                   (Pi (Ty (&cm $x $y) $A)
                                       (&-> (R2 $x $y) (@ (&= (app $f $x) (app $f $y))))))))) ".")
    "这个映射把函数" (Ty $h (&-> $B $X)) "映到序对"
    (MB (&:= (app $q^* $h)
             (tu0 (&circ $h $q)
                  (Lam $x (Lam $y (Lam $r (app (_ $ap $h) (app (_ $H (&cm $x $y)) $r))))))) ".")
    $R "的集合商的泛性质断言, 映射" $q^* "对每个集合" $X
    "都是一个等价. 要特别注意, 集合商的泛性质是相对于集合表述的.")
   ((Theorem #:id "e-18.2.3")
    "考虑一个类型" $A "和一个包含" $A "的宇宙" $Universe ". 此外, 设"
    (Ty $R (&-> $A (@ (&-> $A $Prop_U)))) "是一个等价关系, 并考虑一个到集合"
    $B "中的映射" (Ty $q (&-> $A $B)) ", " $B "不一定在" $Universe
    "中. 那么以下几条是等价的."
    (Enum "i"
          (Li "映射" $q "满足性质: 对于每个使" (R2 $x $y) "成立的" (Ty (&cm $x $y) $A) ", 都有"
              (MB (&= (app $q $x) (app $q $y)) ",")
              "并且" $q "满足" $R "的集合商的泛性质.")
          (Li "映射" $q "是满射的并且是" (B "有效的") ", 后者的意思是, 对于每个"
              (Ty (&cm $x $y) $A) ", 我们都有一个等价"
              (MB (&simeq (@ (&= (app $q $x) (app $q $y))) (R2 $x $y)) "."))
          (Li "映射" (Ty $R (&-> $A (@ (&-> $A $Prop_U)))) "沿着" $q "扩张为一个嵌入"
              (TriRight $A $B $Prop^A_U $q $R $i #:dashed? #t #:wc 60)
              "并且嵌入" $i "满足" $R "的像包含的泛性质.")))
   (P "在" (Ref "e-18.2.3") "中, 我们不假定" $B "与" $A "和" $R
      "在同一个宇宙中, 因为我们想把它应用于" (&:= $B (ImOf $R))
      ". 我们将在下面看到, 这一额外的一般性只影响 (ii) 蕴涵 (iii) 的证明.")
   ((proof)
    "我们先证明 (ii) 等价于 (iii), 因为这是最容易的部分. 之后, 我们再证明 (i) 等价于 (ii)."
    (Br)
    "假定 (iii) 成立. 那么由" (Ref "e-15.2.5") ", " $q "是满射的. 此外, 我们有"
    (MB (Tab "right center left"
             (list (R2 $x $y) $simeq (&= (app $R $x) (app $R $y)))
             (list "" $simeq (&= (app $i (app $q $x)) (app $i (app $q $y))))
             (list "" $simeq (&= (app $q $x) (app $q $y)))))
    "在这个计算中, 第一个等价由" (Ref "e-18.1.4") "成立; 第二个等价成立是因为我们有一个同伦"
    (&htpy $R (&circ $i $q)) "; 第三个等价成立是因为" $i
    "是一个嵌入. 这就完成了 (iii) 蕴涵 (ii) 的证明."
    (Br)
    "接下来, 我们证明 (ii) 蕴涵 (iii). 首先, 我们要定义一个映射"
    (MB (Ty $i (&-> $B $Prop^A_U)) ".")
    "我们想定义" (&:= (appl $i $b $a) (@ (&= $b (app $q $a))))
    ". 然而, 这个直接的定义行不通, 因为并没有假定类型" $B "在" $Universe
    "中. 尽管如此, 注意由" $q "是满射的且是有效的这一假定, 类型" $B "是局部"
    $Universe "-小的. 要看出这一点, 首先注意由" (Ref "e-17.1.5")
    ", 对任意类型" $X ", " (IsSmall $X) "都是一个命题. 利用" $q
    "是满射的这一假定, 由" (Ref "e-15.2.3") "可知, 只需证明对每个"
    (Ty (&cm $a $a^) $A) ", " (&= (app $q $a) (app $q $a^)) "都是" $Universe
    "-小的. 这由" $q "是有效的这一假定得出. 特别地, 对于每个" (Ty $b $B)
    "和" (Ty $a $A) ", 相等类型" (&= $b (app $q $a)) "是一个" $Universe
    "-小的命题. 我们把类型" (IsSmall (&= $b (app $q $a))) "的那个元素记作"
    (appl $s $b $a) "."
    (Br)
    "现在考虑一个包含" $B "的宇宙" $Vu ". 那么我们可以通过"
    (&:= (appl $j $b $a) (tu0 (&= $b (app $q $a)) (appl $s $b $a)))
    "定义一个映射"
    (MB (Ty $j (&-> $B (pare (&-> $A (Sigma (Ty $P $Prop_V) (IsSmall $P)))))) ",")
    "然后通过定义"
    (MB (&:= (appl $i $b $a) (app $pr_1 (appl $s $b $a))))
    "从" $j "得到" $i ". 注意, 对于每个" (Ty $b $B) "和" (Ty $a $A)
    ", 我们有一个等价" (&simeq (appl $i $b $a) (@ (&= $b (app $q $a))))
    ". 于是三角形"
    (TriRight $A $B $Prop^A_U $q $R $i #:wc 60)
    "是交换的, 因为对于每个" (Ty (&cm $a $a^) $A) ", 我们有一个等价"
    (MB (&simeq (appl $i (app $q $a) $a^) (@ (&= (app $q $a) (app $q $a^))) (appl $R $a $a^)) ".")
    "为了证明" $i "是一个嵌入, 回忆" (ExRef "12.3" "(a)") ": 由于根据"
    (Ref "e-17.2.3") ", " $i "的陪域是一个集合, 只需证明" $i "是单射的, 即"
    (MB (Pi (Ty (&cm $b $b^) $B) (&-> (@ (&= (app $i $b) (app $i $b^))) (@ (&= $b $b^)))) ".")
    "注意, 到集合中的映射的单射性是一个性质, 而" $q "被假定为满射的. 因此由"
    (Ref "e-15.2.3") ", 只需证明"
    (MB (Pi (Ty (&cm $a $a^) $A) (&-> (@ (&= (app $i (app $q $a)) (app $i (app $q $a^))))
                                      (@ (&= (app $q $a) (app $q $a^))))) ".")
    "由于" (&htpy $R (&circ $i $q)) ", 且" (&= (app $q $a) (app $q $a^))
    "被假定为等价于" (appl $R $a $a^) ", 只需证明"
    (MB (Pi (Ty (&cm $a $a^) $A) (&-> (@ (&= (app $R $a) (app $R $a^))) (appl $R $a $a^))) ",")
    "而这直接由" (Ref "e-18.1.4") "得出. 这样我们就证明了分解"
    (&htpy $R (&circ $i $q)) "把" $R "分解为一个满射映射后接一个嵌入. 由"
    (Ref "e-15.2.5") "我们得出结论: 嵌入" $i "满足" $R
    "的像分解的泛性质, 这就完成了 (ii) 蕴涵 (iii) 的证明."
    (Br)
    "现在我们证明 (i) 蕴涵 (ii). 为了看出若" $q "满足 (i) 中的假定则它是满射的, 考虑像分解"
    (TriRight $A (ImOf $q) (: $B $dot) $q_q $q $i_q)
    "我们断言映射" $i_q "有一个截面. 要看出这一点, 我们首先注意, 对于任意满足"
    (R2 $x $y) "的" (Ty (&cm $x $y) $A) ", 我们有"
    (MB (&= (app $q_q $x) (app $q_q $y)) ",")
    "因为如果" (R2 $x $y) "成立, 那么" (&= (app $q $x) (app $q $y))
    ", 因而" (&= (app $i_q (app $q_q $x)) (app $i_q (app $q_q $y)))
    "成立, 而" $i_q "是一个嵌入. 由于" (ImOf $q) "是一个集合, 我们可以应用"
    $q "的泛性质, 得到" $q_q "沿着" $q "的唯一扩张"
    (TriDown $A $B (: (ImOf $q) $dot) $q $q_q $h)
    "现在我们观察到, 复合" (&circ $i_q $h) "是" $q "沿着" $q
    "的一个扩张, 所以由唯一性, 它必定是恒等函数. 这样我们就证明了" $h "是"
    $i_q "的一个截面. 由于" $i_q "是一个带有截面的嵌入, 由此可知" $i_q
    "是一个等价. 我们得出结论: " $q "是满射的, 因为" $q "是复合"
    (&circ $i_q $q_q) ", 即一个满射映射后接一个等价."
    (Br)
    "现在我们必须证明映射" $q "是有效的, 即对每个" (Ty (&cm $x $y) $A) ", "
    (&= (app $q $x) (app $q $y)) "都等价于" (R2 $x $y) ". 我们先应用" $q
    "的泛性质, 对每个" (Ty $x $A) "得到" (app $R $x) "沿着" $q "的一个扩张"
    (TriDown $A $B (: $Prop_U $dot) $q (app $R $x) (app $R~ $x) #:wx 60)
    "由于这个三角形是交换的, 对每个" (Ty $x^ $A) ", 我们有一个等价"
    (&simeq (appl $R~ $x (app $q $x^)) (appl $R $x $x^)) ". 现在我们应用"
    (Ref "e-11.2.2") ", 来看出映射的典范族"
    (MB (Pi (Ty $y $B) (&-> (@ (&= (app $q $x) $y)) (appl $R~ $x $y))))
    "是一个等价族. 因此, 我们需要证明类型" (Sigma (Ty $y $B) (appl $R~ $x $y))
    "是可缩的. 对于收缩中心, 注意我们有" (Ty (app $q $x) $B) ", 而类型"
    (appl $R~ $x (app $q $x)) "等价于类型" (R2 $x $x) ", 由" $R
    "的自反性, 后者有居留元. 为了构造收缩, 只需证明"
    (MB (Pi (Ty $y $B) (&-> (appl $R~ $x $y) (@ (&= (app $q $x) $y)))) ".")
    "由于这是一个性质, 并且我们已经证明了" $q "是一个满射映射, 我们可以应用"
    (Ref "e-15.2.3") ", 由它可知只需证明"
    (MB (Pi (Ty $x^ $A) (&-> (appl $R~ $x (app $q $x^)) (@ (&= (app $q $x) (app $q $x^))))) ".")
    "由于" (&simeq (appl $R~ $x (app $q $x^)) (appl $R $x $x^))
    ", 这可以由我们关于" $q "的假定直接得出. 这样我们就得到了收缩, 并得出结论: 对每个"
    (Ty $y $B) ", 我们有一个等价" (&simeq (appl $R~ $x $y) (@ (&= (app $q $x) $y)))
    ". 由此可知, 对每个" (Ty (&cm $x $y) $A) ", 我们有一个等价"
    (MB (&simeq (R2 $x $y) (@ (&= (app $q $x) (app $q $y)))) ",")
    "这就完成了 (i) 蕴涵 (ii) 的证明."
    (Br)
    "剩下要证明 (ii) 蕴涵 (i). 假定 (ii), 并设" (Ty $f (&-> $A $X))
    "是一个到集合" $X "中的映射, 它满足性质"
    (MB (Pi (Ty (&cm $a $a^) $A) (&-> (appl $R $a $a^) (@ (&= (app $f $a) (app $f $a^))))) ".")
    "我们的目标是证明" $f "沿着" $q "的扩张的类型是可缩的. 由" (ExRef "17.5")
    "可知这样的扩张至多只有一个, 所以只需构造一个."
    (Br)
    "为了构造一个扩张, 我们将对每个" (Ty $b $B) "构造一个满足如下性质的项" (Ty $x $X) ":"
    (MB (&:= (app $P $x) (Exists (Ty $a $A) (&w* (@ (&= (app $f $a) $x)) (@ (&= (app $q $a) $b))))) ".")
    "在进行这个构造之前, 我们先观察到这样的" $x "至多只有一个, 即满足" (app $P $x)
    "的" (Ty $x $X) "的类型实际上是一个命题. 要看出这一点, 我们需要证明对于任意满足"
    (app $P $x) "和" (app $P $x^) "的" (Ty (&cm $x $x^) $X) ", 都有"
    (&= $x $x^) ". 由于" $X "被假定为一个集合, 我们要证明的" (&= $x $x^)
    "是一个性质. 因此我们可以假定有满足"
    (MB (Tab #:attr* '((columnspacing "3em")) "left left"
             (list (&= (app $f $a) $x) (&= (app $q $a) $b))
             (list (&= (app $f $a^) $x^) (&= (app $q $a^) $b))))
    "的" (Ty (&cm $a $a^) $A) ". 由这些假定可知" (&= (app $q $a) (app $q $a^))
    ", 因而" (appl $R $a $a^) "成立. 这又推出" (&= (app $f $a) (app $f $a^))
    ", 因而" (&= $x $x^) "."
    (Br)
    "现在设" (Ty $b $B) ". 我们的目标是构造一个满足性质"
    (MB (Exists (Ty $a $A) (&w* (@ (&= (app $f $a) $x)) (@ (&= (app $q $a) $b)))))
    "的" (Ty $x $X) ". 由于" $q "被假定为满射的, 我们有" (Trunc (Fib $q $b))
    ". 此外, 由于我们已经证明了至多只存在一个具有所述性质的" (Ty $x $X)
    ", 我们可以假定有一个满足" (&= (app $q $a) $b) "的" (Ty $a $A)
    ". 现在我们看到" (&:= $x (app $f $a)) "满足所需的性质."
    (Br)
    "这样, 我们就得到一个函数" (Ty $h (&-> $B $X)) ", 它满足性质: 对于所有"
    (Ty $b $B) ", 存在一个" (Ty $a $A) "使得"
    (MB (: (&= (app $f $a) (app $h $b)) (Side "并且") $quad (&= (app $q $a) $b)) ".")
    "特别地, 由此可知对所有" (Ty $a $A) "都有" (&= (app $h (app $q $a)) (app $f $a))
    ", 这就完成了 (ii) 蕴涵 (i) 的证明.")
   ((Corollary #:id "e-18.2.4")
    "考虑类型" $A "上的一个等价关系" $R ". 那么商映射"
    (MB (Ty $q (&-> $A (&/ $A $R))))
    "是满射的并且是有效的, 并且它满足集合商的泛性质.")
   (P (Ref "e-18.2.3") "可以用来证明, 等价关系的类型等价于配备了一个满射映射"
      (&->> $A $X) "的集合" $X "的类型. 如果你还没有做过" (ExRef "17.18")
      ", 这可能出人意料, 因为乍一看, 人们可能认为配备了满射映射"
      (&->> $A $X) "的集合" $X "的类型是一个1-类型, 而" $A
      "上的等价关系的类型是一个集合.")
   ((Theorem #:id "e-18.2.5")
    "对于任意类型" $A "和任意包含" $A "的宇宙" $Universe ", 我们有一个等价"
    (MB (&simeq (EqRel $A) (Sigma (Ty $X $Set_U) (&->> $A $X))) "."))
   ((proof)
    "给定" $A "上的一个等价关系" (Ty $R (&-> $A (@ (&-> $A $Prop_U))))
    ", 我们首先使用替换公理, 由它可知集合商" (&/ $A $R) "是" $Universe
    "-小的, 从而得到一个集合" (Ty (app $Q $R) $Set_U) ", 一个等价"
    (Ty $e (&simeq (app $Q $R) (&/ $A $R))) ", 以及一个满射映射"
    (Ty $f (&-> $A (app $Q $R))) ", 使得三角形"
    (TriApex $A (app $Q $R) (&/ $A $R) $f $q $e #:wl 60)
    "交换. 这就定义了一个映射"
    (MB (Ty $Qs_A (&-> (EqRel $A) (Sigma (Ty $X $Set_U) (&->> $A $X)))) ".")
    "映射" (Ty $Ks_A (&-> (@ (Sigma (Ty $X $Set_U) (&->> $A $X))) (EqRel $A)))
    "由"
    (MB (&:= (appl $Ks_A $X $f $x $y) (appl $K_f $x $y) (@ (&= (app $f $x) (app $f $y)))))
    "给出. 注意, 由于" $X "被假定为一个集合, " $K_f
    "取值于命题, 而且它显然是一个等价关系."
    (Br)
    "为了看出" (&= (app $Ks_A (app $Qs_A $R)) $R)
    ", 注意由函数外延性和命题外延性可知, " $A "上的两个等价关系" $R "和" $S
    "相等当且仅当对所有" (Ty (&cm $x $y) $A) "都有"
    (&<-> (R2 $x $y) (appl $S $x $y)) ". 注意, "
    (&<-> (: (app $Ks_A (app $Qs_A $R)) $af (tu0 $x $y)) (R2 $x $y))
    "对所有" (Ty (&cm $x $y) $A) "成立当且仅当"
    (&<-> (@ (&= (app $q_R $x) (app $q_R $y))) (R2 $x $y))
    "对所有" (Ty (&cm $x $y) $A) "成立. 而这由" (Ref "e-18.1.4") "得出."
    (Br)
    "剩下要证明" (&= (app $Qs_A (appl $Ks_A $X $f)) (tu0 $X $f))
    ". 注意, 由泛等公理, identification " (&= (tu0 $Y $g) (tu0 $X $f))
    "的类型等价于类型"
    (MB (Sigma (Ty $e (&simeq $Y $X)) (&htpy (&circ $e $g) $f)) ".")
    "因此只需构造一个交换三角形"
    (TriApex $A (&/ $A $K_f) (: $X $dot) (_ $q $K_f) $f #f #:wl 60)
    "我们结合" (Ref "e-18.2.3") "和" (Ref "e-15.1.8") "就得到这样一个等价.")
   (H3. "划分" #:id "sec-18.3")
   (P "说明什么是等价关系有许多等价的方式. 我们在" (Ref "e-18.2.5") "中看到, "
      $A "上的等价关系的类型等价于从" $A "到集合中的满射映射的类型. 在这里我们将证明, "
      $A "上的等价关系的类型等价于" $A "的划分的类型. 另一个等价于" $A
      "的等价关系的类型的类型是" $A "的以集合为指标的" Σ "-分解的类型, 即三元组"
      (tu0 $X $Y $e) "的类型, 它由一个集合" $X ", 一族以" $X
      "为指标的有居留元的类型" $Y ", 以及一个等价"
      (Ty $e (&simeq $A (Sigma (Ty $x $X) (app $Y $x)))) "组成. "
      $A "上的等价关系的类型等价于" $A "的以集合为指标的" Σ
      "-分解的类型这一事实, 陈述为" (ExRef "18.4") ".")
   (P "在本节中, 我们证明" $A "上的等价关系就是" $A "的划分. 回忆一下, " $A
      "的有居留元的子类型的类型定义为"
      (MB (&:= (P+ $A) (Sigma (Ty $Q (&-> $A $Prop_U)) (TruncB (Sigma (Ty $a $A) (app $Q $a))))) ".")
      "等价关系与划分的等价在宇宙方面需要一些技巧. "
      "这就是我们以如下方式建立划分的定义的原因.")
   ((Definition #:id "e-18.3.1")
    "设" $A "是一个类型, 并设" $Universe "和" $Vu "是两个宇宙. 类型" $A "的一个"
    (B (tu0 $Universe $Vu) "-划分") "是" $A "的有居留元的子集的类型的一个子集"
    (MB (Ty $P (&-> (P+ $A) $Prop_V)) ",")
    "它使得对于每个" (Ty $x $A) ", 都有" $P "中唯一一个包含" $x "的" $A
    "的有居留元的子集" $Q ", 即它配备了一个类型为"
    (MB (&:= (app $is-partition $P)
             (Pi (Ty $x $A) (appB $is-contr (Sigma (Ty $Q (P+ $A)) (&c* (app $P $Q) (app $Q $x)))))))
    "的元素. " $A "的所有" (tu0 $Universe $Vu) "-划分的类型定义为"
    (MB (&:= (Partition $A) (Sigma (Ty $P (&-> (P+ $A) $Prop_V)) (app $is-partition $P)))))
   ((Theorem #:id "e-18.3.2")
    "考虑一个类型" $A ", 一个宇宙" $Universe ", 并考虑一个既包含" $A
    "又包含" $Universe "中每个类型的宇宙" $Vu ". 那么我们有一个等价"
    (MB (&simeq (EqRel $A) (Partition $A)) "."))
   ((proof)
    "考虑" $A "上的一个等价关系" $R ". 那么我们通过"
    (&:= (app $P $Q) (Exists (Ty $x $A) (Forall (Ty $y $A) (&<-> (app $Q $y) (R2 $x $y)))))
    "定义"
    (MB (Ty $P (&-> (P+ $A) $Prop_V)) ".")
    "换言之, " $P "是" $R "的等价类的子类型, 而这些等价类都有居留元. 为了证明"
    $P "是" $A "的一个划分, 设" (Ty $x $A) ". 类型"
    (MB (Sigma (Ty $Q (P+ $A)) (&c* (app $P $Q) (app $Q $x))))
    "等价于类型"
    (MB (Sigma (Ty $Q (P+ $A)) (Pi (Ty $y $A) (&<-> (app $Q $y) (R2 $x $y)))) ",")
    "因为给定一个元素" (Ty $q (app $Q $x)) ", 命题"
    (Exists (Ty $z $A) (Forall (Ty $y $A) (&<-> (app $Q $y) (R2 $z $y))))
    "等价于类型" (Pi (Ty $y $A) (&<-> (app $Q $y) (R2 $x $y)))
    ". 由泛等可知, 后一个类型等价于" (P+ $A) "中的相等类型"
    (&= $Q (app $R $x)) ", 所以这个全空间是可缩的. 这样我们就得到一个映射"
    (MB (Ty $psi (&-> (EqRel $A) (Partition $A))) ".")
    (Br)
    "对于反方向的映射, 我们首先对" $A "的任意" (tu0 $Universe $Vu) "-划分" $P
    "定义一个二元关系" $R_P ", 使得" (app $R_P $x) "位于类型"
    (MB (Sigma (Ty $Q (P+ $A)) (&c* (app $P $Q) (app $Q $x))))
    "的收缩中心处. 换言之, " (app $R_P $x) "被定义为划分" $P "中使"
    (appl $R_P $x $x) "成立的那个唯一的块. 由它的定义立即可知" (appl $R_P $x $y)
    "是" $Universe "中的一个命题. 为了看出" $R_P "是对称的, 注意如果"
    (appl $R_P $x $y) "成立, 那么" (app $R_P $x) "是类型"
    (MB (Sigma (Ty $Q (P+ $A)) (&c* (app $P $Q) (app $Q $y))))
    "的一个元素. 由可缩性, 这推出" (&= (app $R_P $x) (app $R_P $y))
    ", 由此我们得到" (appl $R_P $y $x) "成立. 为了看出" $R_P
    "是传递的, 我们类似地观察到, 如果" (appl $R_P $x $y) "和" (appl $R_P $y $z)
    "成立, 那么我们有一个identification " (&= (app $R_P $x) (app $R_P $y))
    ", 由此可知" (appl $R_P $x $z) "成立. "
    "{译注: 原文这一段中的" $R_P "有几处漏掉了下标" $P ", 写成了" $R ".} "
    "这样我们就得到一个映射"
    (MB (Ty $phi (&-> (Partition $A) (EqRel $A))) ".")
    (Br)
    "剩下要证明映射" $psi "和" $phi "互为逆. 首先设" $R
    "是一个等价关系. 为了证明" (&= (app $phi (app $psi $R)) $R)
    ", 由泛等, 只需证明由" $R "诱导的划分所得到的等价关系, 即"
    (MB (&:= (appl $R^ $x $y)
             (Sigma (Ty $Q (P+ $A))
                    (&c* (pare (Exists (Ty $u $A) (Forall (Ty $v $A) (&<-> (app $Q $v) (R2 $u $v)))))
                         (app $Q $x) (app $Q $y)))) ",")
    "等价于" $R ". 观察到命题" (appl $R^ $x $y) "等价于" (&c* (R2 $x $x) (R2 $x $y))
    ", 而后者等价于" (R2 $x $y) ". 这说明复合"
    (MB (: (EqRel $A) (xto $psi) (Partition $A) (xto $phi) (EqRel $A)))
    "同伦于恒等函数."
    (Br)
    "最后, 我们必须证明, 对于" $A "的任意划分" $P "和" $A "的任意有居留元的子类型"
    $Q ", 我们有" (&<-> (app (app $psi (app $phi $P)) $Q) (app $P $Q))
    ". 注意这是一个命题, 所以我们可以假定有一个使" (app $Q $x) "成立的元素"
    (Ty $x $A) ". 由泛等可知, " (app (app $psi (app $phi $P)) $Q)
    "成立当且仅当" (&= $Q (app $R_P $x)) ", 其中" $R_P "是在映射" $phi
    "的定义中构造的等价关系. 现在我们看到, " (app $P $Q) "成立当且仅当" $Q
    "在可缩类型"
    (MB (Sigma (Ty $Q^ (P+ $A)) (&c* (app $P $Q^) (app $Q^ $x))))
    "中, 而这当且仅当" (&= $Q (app $R_P $x)) ". 这说明复合"
    (MB (: (Partition $A) (xto $phi) (EqRel $A) (xto $psi) (Partition $A)))
    "同伦于恒等函数.")
   (H3. "等价类的唯一代表元" #:id "sec-18.4")
   (P "构造集合商的一种常见方式是证明一个等价关系的等价类有一个唯一代表元的选取. "
      "在本节中我们证明, 如果有一个唯一代表元的选取, 那么集合商可以构造为这些代表元的类型. "
      "在可能的情况下把集合商定义为典范代表元的类型, 一个重要的理由是, "
      "这样无需诉诸替换公理, 就可以使集合商的宇宙层级保持尽可能低.")
   ((Definition #:id "e-18.4.1")
    "考虑类型" $A "上的一个等价关系" $R ", 并考虑一个以" (Ty $x $A)
    "为指标的类型族" (app $C $x) ". 如果" $C "配备了一个类型为"
    (MB (&:= (app $is-choice-of-reps $C)
             (Pi (Ty $x $A) (appB $is-contr (Sigma (Ty $y $A) (&c* (app $C $y) (R2 $x $y)))))))
    "的元素, 我们就说" $C "是" $R "的等价类的一个" (B "(唯一)代表元的选取") ".")
   ((Theorem #:id "e-18.4.2")
    "考虑类型" $A "上的一个等价关系" $R ", 并设" $C "是" $R
    "的等价类的一个代表元的选取, 其中"
    (tu0 (app $h $x) (app $c $x) (app $r $x)) "位于"
    (Sigma (Ty $y $A) (&c* (app $C $y) (R2 $x $y))) "的收缩中心处. 那么由"
    (&:= (app $q $x) (tu0 (app $h $x) (app $c $x))) "给出的映射"
    (MB (Ty $q (&-> $A (Sigma (Ty $x $A) (app $C $x)))))
    "是一个到集合中的映射, 它使得对于每个使" (R2 $x $y) "成立的" (Ty (&cm $x $y) $A)
    "都有" (&= (app $q $x) (app $q $y)) ", 并且" $q "满足" $A "关于" $R
    "的集合商的泛性质.")
   ((proof)
    "首先, 我们将使用" (Ref "e-12.3.4") "来证明类型" (Sigma (Ty $y $A) (app $C $y))
    "是一个集合, 并且对于" (Sigma (Ty $y $A) (app $C $y)) "中的任意" (tu0 $x $c)
    "和" (tu0 $y $d) ", 都有"
    (MB (&simeq (@ (&= (tu0 $x $c) (tu0 $y $d))) (R2 $x $y)) ".")
    "注意我们有一个函数"
    (MB (&-> (R2 $x $y) (@ (&= (tu0 $x $c) (tu0 $y $d)))) ",")
    "因为对于任意" (Ty $r (R2 $x $y)) ", " (tu0 $x $c $r) "和" (tu0 $y $d $r)
    "都是可缩类型" (Sigma (Ty $y $A) (&c* (app $C $y) (R2 $x $y)))
    "的元素. 由于" $R "是一个取值于命题的自反关系, 断言得证. 特别地, 由此可知对任意"
    (Ty (&cm $x $y) $A) ", 都有"
    (MB (&simeq (@ (&= (app $q $x) (app $q $y))) (R2 $x $y)) ",")
    "即" $q "是有效的."
    (Br)
    "为了证明集合商的泛性质, 注意由" (Ref "e-18.2.3") "中的刻画 (ii), 只需证明"
    $q "是满射的并且是有效的. 上面我们已经证明了" $q "是有效的, 所以剩下要证明"
    $q "是满射的. 事实上, 我们将证明一个更强的断言: 投影映射"
    (MB (Ty $pr_1 (&-> (Sigma (Ty $x $A) (app $C $x)) $A)))
    "是" $q "的一个截面. 设" (Ty $x $A) "以及" (Ty $c (app $C $x)) ". 那么"
    (tu0 $x $c (app $rho $x)) "是类型"
    (MB (Sigma (Ty $y $A) (&c* (app $C $y) (R2 $x $y))))
    "的一个元素, 而这个类型是可缩的, 其收缩中心为"
    (tu0 (app $h $x) (app $c $x) (app $r $x)) ". 因此可知"
    (&= (&jeq (app $q $x) (tu0 (app $h $x) (app $c $x))) (tu0 $x $c))
    ". 特别地, 我们看到" (&= (app $q (appl $pr_1 $x $c)) (tu0 $x $c))
    ", 即" $pr_1 "是" $q "的一个截面.")
   ((Example #:id "e-18.4.3")
    "在" (Ref "e-7.2.4") "中, 我们对每个自然数" $k "构造了自然数上的同余关系"
    (Mod $x $y $k) ", 而在" (Ref "e-7.4.7") "和" (Ref "e-7.4.8") "中, 我们证明了映射"
    (MB (Ty (&\|-> $x (Cls $x (&+ $k $1))) (&-> $NN $Fin_k+1)))
    "是有效的且是分裂满射的. 由" (Ref "e-18.2.3") "可知, 映射"
    (MB (Ty (&\|-> $x (Cls $x (&+ $k $1))) (&-> $NN $Fin_k+1)))
    "满足等价关系" (&\|-> (&cm $x $y) (Mod $x $y (&+ $k $1))) "的集合商的泛性质."
    (Br)
    "我们还断言, 同余关系有一个代表元的选取. 我们把我们的代表元的选取定义为"
    (MB (&:= (app $C $y) (Fib $iota $y)) ",")
    "其中" (Ty $iota (&-> $Fin_k+1 $NN)) "是在" (Ref "e-7.3.4") "中构造的"
    $Fin_k+1 "到" $NN "中的包含映射. 为了看出" $C "是一个代表元的选取, 我们必须证明, 对每个"
    (Ty $x $NN) ", "
    (MB (Sigma (Ty $y $NN) (&c* (app $C $y) (@ (Mod $x $y (&+ $k $1))))))
    "都是可缩的. 在收缩中心处, 我们有三元组"
    (tu0 (app $iota (Cls $x (&+ $k $1))) (tu0 (Cls $x (&+ $k $1)) $refl) $p)
    ", 其中" (Ty $p (Mod $x (app $iota (Cls $x (&+ $k $1))) (&+ $k $1)))
    "是通过" (Ref "e-7.4.7") "和" (Ref "e-7.4.8")
    "得到的证明. 为了构造收缩, 注意对每个" (Ty $y $NN) ", " (app $C $y) "和"
    (Mod $x $y (&+ $k $1)) "都是命题. 因此只需证明, 对于任意使" (app $C $y) "和"
    (Mod $x $y (&+ $k $1)) "成立的" (Ty $y $NN) ", 我们有"
    (MB (&= (app $iota (Cls $x (&+ $k $1))) $y) ".")
    "由于" (app $C $y) "成立, 我们看到" (&= $y (app $iota (Cls $y (&+ $k $1))))
    ". 因此只需证明" (&= (Cls $x (&+ $k $1)) (Cls $y (&+ $k $1)))
    ". 由于我们假定了" (Mod $x $y (&+ $k $1)) ", 这由" (Ref "e-7.4.7") "得出.")
   ((Example #:id "e-18.4.4")
    "考虑" (B "(整数)分数") "的类型"
    (MB (&:= $Q (&c* $ZZ (Sigma (Ty $y $ZZ) (&!= $y $0)))) ".")
    "我们通过"
    (MB (&:= (@ (&htpy (tu0 $x $y) (tu0 $x^ $y^))) (@ (&= (&i* $x $y^) (&i* $x^ $y)))))
    "在" $Q "上定义一个等价关系. 这个等价关系有一个由"
    (MB (&:= (appl $C $x $y) (&w* (@ (&> $y $0)) (@ (&= (appl $gcd:sf $x $y) $1)))))
    "定义的代表元的选取. 换言之, 如果" (&> $y $0) "且" $x "和" $y
    "互素, 我们就说" (tu0 $x $y) "是一个" (B "既约分数") "."
    (Br)
    "为了看出" $C "定义了一个唯一代表元的选取, 我们首先需要构造"
    (MB (Sigma (Ty $q $Q) (&c* (app $C $q) (@ (&htpy (tu0 $x $y) $q)))))
    "的收缩中心. 注意如果" (&< $y $0) ", 那么" (&htpy (tu0 $x $y) (tu0 (&- $x) (&- $y)))
    ", 并且我们有" (&> (&- $y) $0) ". 因此可以放心地假定" (&> $y $0)
    ". 我们断言"
    (MB (Ty (tu0 (&/ $x (appl $gcd:sf $x $y)) (&/ $y (appl $gcd:sf $x $y))) $Q))
    "满足" $C "并且等价于" (tu0 $x $y) ". 显然有" (&> (&/ $y (appl $gcd:sf $x $y)) $0)
    ", 以及" (&htpy (tu0 $x $y) (tu0 (&/ $x (appl $gcd:sf $x $y)) (&/ $y (appl $gcd:sf $x $y))))
    ". " (&/ $x (appl $gcd:sf $x $y)) "和" (&/ $y (appl $gcd:sf $x $y))
    "互素这一事实由以下事实得出: 对于" $x "和" $y "的任意公因数" $d ", 都有"
    (MB (&= (appl $gcd:sf (&/ $x $d) (&/ $y $d)) (&/ (appl $gcd:sf $x $y) $d)) ".")
    (Br)
    "为了构造一个收缩, 设" (Ty (tu0 $x^ $y^) $Q) "使得" (appl $C $x^ $y^) "且"
    (&htpy (tu0 $x $y) (tu0 $x^ $y^)) ". 由于对每个" (Ty $q $Q) ", " (app $C $q)
    "和" (&htpy (tu0 $x $y) $q) "都是命题, 只需证明"
    (MB (: (&= $x^ (&/ $x (appl $gcd:sf $x $y))) (Side "并且") $quad
           (&= $y^ (&/ $y (appl $gcd:sf $x $y)))) ".")
    "由于" $x^ "和" $y^ "被假定为互素, 由等式"
    (MB (&= (&/ (&i* $x^ $y) (appl $gcd:sf $x $y)) (&/ (&i* $x $y^) (appl $gcd:sf $x $y))))
    "可知" $x^ "整除" (&/ $x (appl $gcd:sf $x $y)) ". 类似地, 由于"
    (&/ $x (appl $gcd:sf $x $y)) "和" (&/ $y (appl $gcd:sf $x $y))
    "互素, 由同一个等式可知" (&/ $x (appl $gcd:sf $x $y)) "整除" $x^
    ", 所以我们得出结论: 对某个" (&= $u (: $+- $1)) ", 有"
    (&= (&i* $u $x^) (&/ $x (appl $gcd:sf $x $y)))
    ". 对某个" (&= $v (: $+- $1)) "有" (&= (&i* $v $y^) (&/ $y (appl $gcd:sf $x $y)))
    "这一事实可以类似地证明. 然而, 由于" $y "和" $y^ "都是正的, 而任意两个整数的"
    (appl $gcd:sf $x $y) "都是正的, 由此可知" (&= $v $1) ". 利用假定"
    (&= (&/ (&i* $x^ $y) (appl $gcd:sf $x $y)) (&/ (&i* $x $y^) (appl $gcd:sf $x $y)))
    ", 这使我们能够推出也有" (&= $u $1) "."
    (Br)
    "我们通过"
    (MB (&:= $QQ (Sigma (Ty (tu0 $x $y) $Q) (&w* (@ (&> $y $0)) (&= (appl $gcd:sf $x $y) $1)))))
    "定义" (B "有理数") "的类型, 并把商映射"
    (Ty (&\|-> (tu0 $x $y) (&/ $x $y)) (&-> $Q $QQ)) "定义为" (Ref "e-18.4.2")
    "中的商映射" $q ". 由" (Ref "e-18.4.2") "也可知, " (&\|-> (tu0 $x $y) (&/ $x $y))
    "满足" $Q "上的等价关系" $htpy "的集合商的泛性质.")
   (H3. "集合截断" #:id "sec-18.5")
   (P "在数学的泛等基础中, 集合商的一个重要实例是集合截断的概念. "
      "与命题截断类似, 类型" $A "的集合截断是一个到集合" (Trunc0 $A) "中的映射"
      (Ty $eta (&-> $A (Trunc0 $A))) ", 使得任意到集合" $X "中的映射"
      (Ty $f (&-> $A $X)) "都沿着" $eta "唯一地扩张:"
      (TriDown $A (Trunc0 $A) (: $X $dot) $eta $f #f)
      "换言之, 集合截断" (Ty $eta (&-> $A (Trunc0 $A))) "是把" $A
      "映到一个集合中的泛方式. 我们首先规定一个到集合" $B "中的映射"
      (Ty $f (&-> $A $B)) "是" $A "的集合截断是什么意思.")
   ((Definition #:id "e-18.5.1")
    "如果对每个集合" $X ", 前复合函数"
    (MB (Ty (&circ $blank $f) (&-> (@ (&-> $B $X)) (@ (&-> $A $X)))))
    "都是一个等价, 我们就说到集合" $B "中的映射" (Ty $f (&-> $A $B)) "是一个"
    (B "集合截断") ".")
   (P "在下面的定理中, 我们证明几个与" (Q "是集合截断") "等价的条件.")
   ((Theorem #:id "e-18.5.2")
    "考虑一个到集合" $B "中的映射" (Ty $f (&-> $A $B)) ". 那么以下几条是等价的:"
    (Enum "i"
          (Li "映射" $f "是一个集合截断.")
          (Li "映射" $f "满足集合截断的" (B "依赖泛性质") ": 对于" $B
              "上的每个集合族" $X ", 前复合函数"
              (MB (Ty (&circ $blank $f) (&-> (pare (Pi (Ty $b $B) (app $X $b)))
                                             (pare (Pi (Ty $a $A) (app $X (app $f $a)))))))
              "都是一个等价.")
          (Li "映射" $f "关于等价关系" (&\|-> (&cm $x $y) (Trunc (&= $x $y)))
              "是满射的并且是有效的, 即对于每个" (Ty (&cm $x $y) $A) ", 我们都有等价"
              (MB (&simeq (@ (&= (app $f $x) (app $f $y))) (Trunc (&= $x $y))) "."))))
   ((proof)
    "(ii) 蕴涵 (i) 这一事实是显然的. 此外, (i) 等价于 (iii) 这一事实由以下事实得出: "
    "任意到集合" $X "中的映射" (Ty $h (&-> $A $X)) "都对每个" (Ty (&cm $x $y) $A)
    "配备了一个函数"
    (MB (&-> (Trunc (&= $x $y)) (@ (&= (app $h $x) (app $h $y)))) ".")
    (Br)
    "剩下要证明 (i) 蕴涵 (ii). 考虑" $B "上的一个集合族" $X ", 并考虑交换方块"
    (CD 660 140
        `((tl . ,(N 120 25 (Sigma (Ty $g (&-> $B $B)) (Pi (Ty $b $B) (app $X (app $g $b)))) #:w 190))
          (tr . ,(N 540 25 (Sigma (Ty $h (&-> $A $B)) (Pi (Ty $a $A) (app $X (app $h $a)))) #:w 190))
          (bl . ,(N 120 115 (@ (&-> $B (Sigma (Ty $b $B) (app $X $b)))) #:w 170))
          (br . ,(N 540 115 (@ (&-> $A (Sigma (Ty $b $B) (app $X $b)))) #:w 170)))
        (E 'tl 'tr (sm (&\|-> (tu0 $g $s) (tu0 (&circ $g $f) (&circ $s $f)))) #:lw 150)
        (E 'tl 'bl (sm $simeq) #:side 1)
        (E 'tr 'br (sm $simeq))
        (E 'bl 'br (sm (&circ $blank $f)) #:side 1))
    "两侧的映射由" Π "对" Σ "的分配律是等价, 而底部的映射由" $f
    "是集合截断的假定是一个等价. 因此可知顶部的映射是一个等价. 此外, 注意映射"
    (MB (Ty (&circ $blank $f) (&-> (@ (&-> $B $B)) (@ (&-> $A $B)))))
    "由" $f "是集合截断的假定是一个等价. 因此由" (Ref "e-11.1.6") "可知, 映射"
    (MB (Ty (&circ $blank $f) (&-> (pare (Pi (Ty $b $B) (app $X (app $g $b))))
                                   (pare (Pi (Ty $a $A) (app $X (app $g (app $f $a))))))))
    "对每个" (Ty $g (&-> $B $B)) "都是一个等价. 现在我们取" (&:= $g $id)
    ", 就完成了 (i) 蕴涵 (ii) 的证明.")
   ((Corollary #:id "e-18.5.3")
    "在任意宇宙" $Universe "上, 都有一个运算" (Ty (Trunc0 $blank) (&-> $Universe $Set_U))
    ", 使得" $Universe "中的每个类型" $A "都配备了一个映射"
    (MB (Ty $eta (&-> $A (Trunc0 $A))) ",")
    "它满足集合截断的泛性质. 集合" (Trunc0 $A) "被称为" $A "的" (B "集合截断") ".")
   ((proof)
    "由" (Ref "e-18.5.2") "可知, 一个到集合" $B "中的映射" (Ty $f (&-> $A $B))
    "是一个集合截断当且仅当它是关于等价关系" (&\|-> (&cm $x $y) (Trunc (&= $x $y)))
    "的商映射. 给定" $Universe "中的一个类型" $A ", 由替换公理, " $A "关于"
    (&\|-> (&cm $x $y) (Trunc (&= $x $y))) "的商等价于" $Universe "中的一个类型.")
   ((Corollary #:id "e-18.5.4")
    "集合截断" (Ty $eta (&-> $A (Trunc0 $A))) "关于等价关系"
    (&\|-> (&cm $x $y) (Trunc (&= $x $y))) "是满射的并且是有效的, 即对每个"
    (Ty (&cm $x $y) $A) ", 我们都有一个等价"
    (MB (&simeq (@ (&= (app $eta $x) (app $eta $y))) (Trunc (&= $x $y))) "."))
   (P "由这个推论, 我们可以把" $A "的集合截断" (Trunc0 $A) "看作" $A
      "的连通分支的集合. 事实上, 如果在" $A "中有一个未指定的identification "
      (Trunc (&= $x $y)) ", 那么我们认为" $x "和" $y
      "在同一个连通分支中. 例如, 任何" $k "-元素集合都是一个与类型" $Fin_k
      "处在" $Universe "的同一个连通分支中的类型.")
   ((Definition #:id "e-18.5.5")
    "如果类型" $A "的集合截断" (Trunc0 $A) "是可缩的, 就说" $A "是"
    (B "连通的") ". 我们定义"
    (MB (&:= (app $is-conn $A) (: $is-contr $af (Trunc0 $A))) ".")
    "此外, 如果映射" (Ty $f (&-> $A $B)) "的所有纤维都是连通的, 我们就说它是"
    (B "连通的") ".")
   ((Remark #:id "e-18.5.6")
    "特别地, 每个连通的类型都有居留元, 因为如果" (Trunc0 $A)
    "是可缩的, 那么我们有等价"
    (MB (&simeq (Trunc $A) (@ (&-> (Trunc0 $A) (Trunc $A))) (@ (&-> $A (Trunc $A)))) ",")
    "而后一个类型包含命题截断的单位.")
   (P "利用连通性的概念, 我们可以在" (Ref "e-18.5.2")
      "给出的集合截断的等价刻画的列表中再添加一条性质.")
   ((Theorem #:id "e-18.5.7")
    "考虑一个到集合" $B "中的映射" (Ty $f (&-> $A $B)) ". 那么以下几条是等价的:"
    (Enum "i"
          (Li "映射" $f "是一个集合截断.")
          (Li "映射" $f "是连通的.")))
   ((proof)
    "首先, 假设" $f "是一个集合截断, 并考虑" (Ty $b $B) ". 我们的目标是证明类型"
    (MB (Trunc0 (Fib $f $b)))
    "是可缩的. 由" (Ref "e-18.5.2") ", " $f "是满射的, 所以存在一个元素" (Ty $a $A)
    ", 它配备了一个identification " (&= (app $f $a) $b)
    ". 我们在证明一个命题, 所以只需证明" (Trunc0 (Fib $f (app $f $a)))
    "是可缩的. 在收缩中心处我们有"
    (MB (Ty (appl $eta $a $refl) (Trunc0 (Fib $f (app $f $a)))) ".")
    "为了构造收缩, 我们使用集合截断的依赖泛性质, 由它可知只需构造一个函数"
    (MB (Pi (Ty $x $A) (Pi (Ty $p (&= (app $f $x) (app $f $a)))
                           (&= (appl $eta $a $refl) (appl $eta $x $p)))) ".")
    "回忆由" (Ref "e-18.5.2") ", 映射" $f "是有效的, 所以对每个" (Ty $x $A)
    ", 我们有一个等价" (Ty $e (&simeq (Trunc (&= $x $a)) (@ (&= (app $f $x) (app $f $a)))))
    ". 此外, 集合截断中的相等是命题, 所以我们甚至可以从" (Trunc (&= $x $a))
    "中消去命题截断. 因此只需证明"
    (MB (Pi (Ty $x $A) (Pi (Ty $p (&= $x $a))
                           (&= (appl $eta $a $refl) (appl $eta $x (app $e (app $eta $p)))))) ".")
    "这是显然的, 因为" (&= (app $e (app $eta $refl)) $refl)
    ". 这就完成了 (i) 蕴涵 (ii) 的证明."
    (Br)
    "对于逆命题, 假设" $f "是连通的, 并考虑一个集合" $X ". 注意我们有一个交换方块"
    (CD 700 150
        `((tl . ,(N 220 25 (pare (&-> (Pi (Ty $b $B) (Trunc0 (Fib $f $b))) $X)) #:w 200))
          (tr . ,(N 520 25 (pare (&-> (Pi (Ty $b $B) (Fib $f $b)) $X)) #:w 170))
          (bl . ,(N 220 120 (@ (&-> $B $X)) #:w 60))
          (br . ,(N 520 120 (@ (&-> $A $X)) #:w 60)))
        (E 'tl 'tr (sm (&\|-> $h (Lam $b (Lam $t (appl $h $b (app $eta $t)))))) #:lw 150)
        (E 'bl 'tl (sm (&\|-> $h (Lam $b (Lam $u (app $h $b))))) #:side -1 #:d 70 #:lw 120)
        (E 'tr 'br (sm (&\|-> $h (Lam $a (appl $h (app $f $a) (tu0 $a $refl))))) #:d 90 #:lw 160)
        (E 'bl 'br (sm (&circ $blank $f)) #:side 1))
    "在这个交换方块中, 左边的映射是一个等价, 因为对每个" (Ty $b $B) ", "
    (Trunc0 (Fib $f $b)) "都是可缩的. 顶部的映射是一个等价, 因为" $X
    "是一个集合, 而右边的映射由" (ExRef "13.15" "(a)")
    "是一个等价. 因此可知底部的映射是一个等价, 这就完成了 (ii) 蕴涵 (i) 的证明.")
   ((Remark #:id "e-18.5.8")
    "对每个截断层级都有截断运算. 也就是说, 对每个类型" $A ", 我们都可以定义一个映射"
    (Ty $eta (&-> $A (_ (Trunc $A) $k))) ", 使得映射"
    (MB (Ty (&circ $blank $eta) (&-> (@ (&-> (_ (Trunc $A) $k) $X)) (@ (&-> $A $X)))))
    "对每个" $k "-截断的类型" $X "都是一个等价. 要了解一般的" $k
    "-截断的更多内容, 请参阅 [24] 的第7章.")
   (H3 "习题")
   ((Ex "18.1")
    "考虑一个命题" $P ", 并通过"
    (MB (Tab #:attr* '((columnspacing "3em")) "left left"
             (list (&:= (@ (simP $btrue $btrue)) $unit) (&:= (@ (simP $btrue $bfalse)) $P))
             (list (&:= (@ (simP $bfalse $btrue)) $P) (&:= (@ (simP $bfalse $bfalse)) $unit))))
    "定义" $bool "上的关系" (_ $htpy $P) "."
    (Enum "a"
          (Li "证明" (_ $htpy $P) "是一个等价关系.")
          (Li "考虑一个包含命题" $P "的宇宙" $Universe ". 构造一个嵌入"
              (&@-> (&/ $bool (_ $htpy $P)) $Prop_U) ".")
          (Li "利用商" (&/ $bool (_ $htpy $P)) "证明选择公理蕴涵排中律.")))
   ((Ex "18.2")
    "考虑" $A "上的一个等价关系" (Ty $R (&-> $A (@ (&-> $A $Prop_U))))
    ", 其中" $Universe "是一个包含" $A "的宇宙. 证明类型"
    (MB (Sigma (Ty $X $Universe) (Sigma (Ty $f (&->> $A $X))
                                        (Pi (Ty (&cm $x $y) $A)
                                            (&simeq (@ (&= (app $f $x) (app $f $y))) (R2 $x $y))))))
    "是可缩的.")
   ((Ex "18.3")
    "对于任意类型" $A ", 证明配备了其等价类的一个代表元的选取的等价关系的类型, 等价于"
    $A "的" (B "基于集合的收缩核") "的类型, 即类型"
    (MB (&:= (app (_ $Retr $Set_U) $A)
             (Sigma (Ty $X $Set_U) (Sigma (Ty $i (&-> $X $A)) (Sigma (Ty $q (&-> $A $X))
                                                                      (&htpy (&circ $q $i) $id))))) "."))
   ((Ex "18.4")
    "类型" $A "的一个" (B Σ "-分解") "由一个类型" $X " (该" Σ "-分解的"
    (B "指标类型") "), 一族以" $X "为指标的有居留元的类型" $Y ", 以及一个等价"
    (MB (Ty $e (&simeq $A (Sigma (Ty $x $X) (app $Y $x)))))
    "组成. 换言之, " $A "的所有" Σ "-分解的类型定义为"
    (MB (&:= (app (_ (: Σ $decomp) $Universe) $A)
             (Sigma (Ty $X $Universe)
                    (Sigma (Ty $Y (&-> $X (Sigma (Ty $Z $Universe) (Trunc $Z))))
                           (&simeq $A (Sigma (Ty $x $X) (app $Y $x)))))) ".")
    (Enum "a"
          (Li "构造一个等价"
              (MB (&simeq (app (_ (: Σ $decomp) $Universe) $A)
                          (Sigma (Ty $X $Universe) (&->> $A $X))) "."))
          (Li "如果一个" Σ "-分解的指标类型是一个集合, 就说它是" (B "以集合为指标的")
              ". 我们把" $A "在" $Universe "中的所有以集合为指标的" Σ "-分解的类型记作"
              (app (_ (: Σ $decomp) $Set_U) $A) ". 构造一个等价"
              (MB (&simeq (EqRel $A) (app (_ (: Σ $decomp) $Set_U) $A)) "."))))
   ((Ex "18.5")
    "考虑一个配备了元素" (Ty $a $A) "的类型" $A ". 证明以下几条是等价的:"
    (Enum "i"
          (Li "类型" $A "是连通的.")
          (Li "对任意" (Ty $x $A) ", 都有一个类型为" (Trunc (&= $a $x)) "的元素.")
          (Li "对于" $A "上的任意类型族" $B ", 在" (ExRef "12.13") "中定义的纤维包含"
              (MB (Ty (_ $i $a) (&-> (app $B $a) (Sigma (Ty $x $A) (app $B $x)))))
              "是满射的.")))
   ((Ex "18.6")
    "考虑一个预序" (tu0 $A $<=) ", 并对任意" (Ty $a $A) "通过"
    (&:= (app $y_a $x) (@ (&<= $x $a))) "定义保序映射"
    (MB (Ty $y_a (appl $PreOrd (^ (tu0 $A $<=) $op:sf) (tu0 $Prop_U $->))) ".")
    "此外, 把" (B "偏序集反射") (_ (Trunc $A) $Pos) "定义为映射"
    (MB (Ty (&\|-> $a $y_a) (&-> $A (appl $PreOrd (^ (tu0 $A $<=) $op:sf) (tu0 $Prop_U $->)))))
    "的像."
    (Enum "a"
          (Li "证明映射" (&\|-> $a $y_a) "的像满足等价关系"
              (MB (&\|-> (&cm $x $y) (&w* (@ (&<= $x $y)) (@ (&<= $y $x)))))
              "的集合商的泛性质.")
          (Li "给类型" (_ (Trunc $A) $Pos) "配备一个偏序集的结构, 并构造一个满足如下泛性质的保序映射"
              (Ty $eta (&-> $A (_ (Trunc $A) $Pos))) ": 对于任意偏序集" $P
              ", 任意保序映射" (Ty $f (&-> $A $P)) "都沿着" $eta "唯一地扩张为一个保序映射"
              (Ty $g (&-> (_ (Trunc $A) $Pos) $P)) ", 如下图所示:"
              (TriUp $A (: $P $dot) (_ (Trunc $A) $Pos) $f $eta #:wb 60))))
   ((Ex "18.7")
    "考虑一个映射" (Ty $f (&-> $A $B)) "."
    (Enum "a"
          (Li "证明配备了一个见证方块"
              (CD 250 130
                  `((a . ,(N 50 25 $A))
                    (b . ,(N 200 25 $B))
                    (ta . ,(N 50 105 (Trunc0 $A)))
                    (tb . ,(N 200 105 (Trunc0 $B))))
                  (E 'a 'b (sm $f))
                  (E 'a 'ta (sm $eta) #:side 1)
                  (E 'b 'tb (sm $eta))
                  (E 'ta 'tb (sm (_ (Trunc $f) $0)) #:side 1))
              "交换的同伦的映射" (Ty (_ (Trunc $f) $0) (&-> (Trunc0 $A) (Trunc0 $B)))
              "的类型是可缩的.")
          (Li "证明如果" $f "是单射的, 那么" (Ty (_ (Trunc $f) $0) (&-> (Trunc0 $A) (Trunc0 $B)))
              "是单射的.")
          (Li "证明以下几条是等价的"
              (Enum "i"
                    (Li "映射" $f "是满射的.")
                    (Li "映射" (Ty (_ (Trunc $f) $0) (&-> (Trunc0 $A) (Trunc0 $B))) "是满射的.")))
          (Li "构造一个映射" (Ty $h (&-> (ImOf $f) (: $im:rm $af (_ (Trunc $f) $0))))
              ", 使得方块"
              (CD 440 130
                  `((a . ,(N 50 25 $A))
                    (i . ,(N 220 25 (ImOf $f)))
                    (b . ,(N 390 25 $B))
                    (ta . ,(N 50 105 (Trunc0 $A)))
                    (ti . ,(N 220 105 (: $im:rm $af (_ (Trunc $f) $0)) #:w 75))
                    (tb . ,(N 390 105 (Trunc0 $B))))
                  (E 'a 'i (sm (_ $q $f)))
                  (E 'i 'b (sm (_ $i $f)))
                  (E 'a 'ta (sm $eta) #:side 1)
                  (E 'i 'ti (sm $h) #:side 1)
                  (E 'b 'tb (sm $eta))
                  (E 'ta 'ti (sm (_ $q (_ (Trunc $f) $0))) #:side 1)
                  (E 'ti 'tb (sm (_ $i (_ (Trunc $f) $0))) #:side 1))
              "交换, 并证明" $h "是" (ImOf $f) "的一个集合截断.")))
   ((Ex "18.8")
    "考虑一个类型" $A ", 并假设" (Trunc0 $A) "是一个有" $k
    "个元素的有限类型. 证明存在一个映射" (Ty $f (&-> $Fin_k $A)) ", 使得"
    (&circ $eta $f) "是一个等价, 即证明命题"
    (MB (Exists (Ty $f (&-> $Fin_k $A)) (app $is-equiv (&circ $eta $f))) "."))
   ((Ex "18.9")
    "考虑一个类型" $A "和一个包含" $A "的宇宙" $Universe ". 设"
    (MB (Ty $tau (&-> $A (@ (&-> (@ (&-> $A $Prop_U)) $Prop_U)))))
    "是由" (&:= (app $tau $a) (Lam $f (app $f $a))) "定义的映射. 证明从" $tau
    "的像分解得到的映射"
    (MB (Ty (_ $q $tau) (&-> $A (ImOf $tau))))
    "是" $A "的一个集合截断. {译注: 原文此处写作" (Q "从" $A "的像分解得到")
    ", 应为" $tau "的像分解, 是笔误.}")
   ((Ex "18.10")
    "如果映射" (Ty $f (&-> $A $B)) "配备了一个类型为"
    (MB (&:= (app $is-wpc $f)
             (Pi (Ty (&cm $x $y) $A) (Pi (Ty (&cm $p $q) (&= $x $y))
                                         (&= (app (_ $ap $f) $p) (app (_ $ap $f) $q))))))
    "的元素, 就称它是" (B "弱路径常值的") ". {译注: 原文在这个定义中把" $:= "写成了冒号.} "
    "换言之, 如果对每个" (Ty (&cm $x $y) $A) ", 映射"
    (Ty (_ $ap $f) (&-> (@ (&= $x $y)) (@ (&= (app $f $x) (app $f $y)))))
    "在" (Ref "e-14.4.3") "的意义下是弱常值的, 那么" $f "就是弱路径常值的."
    (Enum "a"
          (Li "证明每个映射" (&-> (Trunc0 $A) $B) "都是弱路径常值的. 用这一点得到一个映射"
              (MB (Ty $alpha (&-> (pare (&-> (Trunc0 $A) $B))
                                  (pare (Sigma (Ty $f (&-> $A $B)) (app $is-wpc $f))))) "."))
          (Li "证明如果" $B "是一个1-类型, 那么映射" $alpha
              "是一个等价. 换言之, 证明每个到1-类型" $B "中的弱路径常值映射"
              (Ty $f (&-> $A $B)) "都有唯一的扩张"
              (TriUp $A (: $B $dot) (Trunc0 $A) $f $eta))))
   ((Ex "18.11")
    "考虑两个宇宙" $Universe "和" $Vu ". 用类型论的替换公理证明, " $Universe
    "中局部" $Vu "-小的类型的类型等价于类型"
    (MB (Sigma (Ty $Y (_ (: (Sf "Locally-") $Vu (Sf "-Small-Set")) $Universe))
               (pare (&-> $Y (Sigma (Ty $Z $Vu) (app $is-conn $Z))))))
    "即" $Universe "中配备了" $Vu "中的一族连通类型的局部" $Vu "-小的集合" $Y
    "的类型.")
   ((Ex "18.12")
    "证明每个有限类型都唯一地是有限多个素数基数的有限类型的积, 其意义是, 对每个有限类型"
    $A ", 类型"
    (MB (Sigma (Ty $X $FF) (Sigma (Ty $Y (&-> $X (Sigma (Ty $p $prime:sf) (_ $BS $p))))
                                  (TruncB (&simeq $A (Pi (Ty $x $X) (app $Y $x)))))))
    "都是连通的.")
   ((Ex "18.13")
    "考虑两个类型" $A "和" $B ". " (B "第二类Stirling类型") "是类型"
    (MB (&:= (Stirling $A $B) (Sigma (Ty $X (_ $Universe $B)) (&->> $A $X))) ".")
    (Enum "a"
          (Li "证明如果" $B "是一个" $k "-类型, 那么类型" (Stirling $A $B) "也是一个"
              $k "-类型.")
          (Li "假设" $B "具有可判定相等. 构造一个等价"
              (MB (&simeq (Stirling (&+ $A $unit) (&+ $B $unit))
                          (&+ (&c* (@ (&+ $B $unit)) (Stirling $A (&+ $B $unit)))
                              (Stirling $A $B)))))
          (Li "假设" $A "和" $B "分别是基数为" $n "和" $k "的有限类型. 证明第二类Stirling类型"
              (Stirling $A $B) "是一个基数为" (Stirling $n $k) "的有限类型, 其中"
              (Stirling $n $k) "是" (B "第二类Stirling数") ".")))
   ((Ex "18.14")
    "在这个练习中, 我们如下把二项类型的定义推广到" (Trunc0 $Universe)
    ": 对于类型" (Ty $X $Universe) "和" (Ty $k (Trunc0 $Universe)) ", 我们定义"
    (MB (&:= (Binom $X $k) (Sigma (Ty $Y (Fib $eta $k)) (: $Y (_ $@-> $d:sf) $X))) ".")
    "此外, 对于" (Ty (tu0 $Y $i) (Binom $X $k)) ", 定义"
    (MB (Tab "right center left"
             (list (: $X (Mo "&setminus;") $Y) $:= (Sigma (Ty $x $X) (&neg (@ (Fib $i $x)))))
             (list (^ $i $c:sf) $:= $pr_1)))
    "现在考虑一个类型" $X "以及" $X "上的两个类型族" $A "和" $B ", 并设" $Universe
    "是一个包含" $X ", " $A "和" $B "的宇宙. 证明类型"
    (Pi (Ty $x $X) (&+ (app $A $x) (app $B $x))) "等价于类型"
    (MB (Sigma (Ty $k (Trunc0 $Universe))
               (Sigma (Ty (tu0 $Y $i) (Binom $X $k))
                      (&c* (pare (Pi (Ty $y $Y) (app $A (app $i $y))))
                           (pare (Pi (Ty $y (: $X (Mo "&setminus;") $Y)) (app $B (app (^ $i $c:sf) $y))))))) "."))
   ))
