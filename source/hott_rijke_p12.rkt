#lang racket
(provide hott_rijke_p12)
(require SMathML "hott_rijke_defs.rkt")
;local notation
(define-sf*
  ($Semigroup "Semigroup")
  ($Group "Group")
  ($Monoid "Monoid")
  ($Set:sf "Set")
  ($Prop:sf "Prop")
  ($is-unital "is-unital")
  ($left-unit "left-unit")
  ($right-unit "right-unit")
  ($left-inv "left-inv")
  ($right-inv "right-inv")
  ($is-group "is-group")
  ($hom "hom")
  ($is-iso "is-iso")
  ($iso-eq "iso-eq")
  ($has-assoc-mul "has-associative-mul")
  ($PC1T "Pointed-Connected-1-Type")
  ($Subgroup "Subgroup")
  ($Concrete-Subgroup "Concrete-Subgroup")
  ($Concrete-Group "Concrete-Group")
  ($is-surj "is-surj")
  ($is-inj "is-inj")
  ($is-conn "is-conn")
  ($equiv-eq "equiv-eq")
  ($ap-binary "ap-binary")
  ($tot "tot")
  ($Pr:sf "Pr")
  ($ev:sf "ev")
  ($Id:sf "Id")
  ($d:sf "d"))
(define $Aut (Rm "Aut"))
(define (Aut x) (app $Aut x))
(define $Semigroup_U (_ $Semigroup $Universe))
(define $Group_U (_ $Group $Universe))
(define $Monoid_U (_ $Monoid $Universe))
(define $Set_U (_ $Set:sf $Universe))
(define $Prop_U (_ $Prop:sf $Universe))
(define $PC1T_U (_ $PC1T $Universe))
(define $is-group^ (&prime $is-group))
(define (Hom a b) (appl $hom a b))
(define $blank (Mi "&ndash;"))
;asterisk: base points and pointed maps
(define $ast (Mi "&lowast;" #:attr* '((mathvariant "normal"))))
(define $U* (_ $Universe $ast))
(define $->* (_ $-> $ast))
(define (&->* a b) (: a $->* b))
(define $simeq* (_ $simeq $ast))
(define (&simeq* a b) (: a $simeq* b))
;truncation, loop spaces, homotopy groups
(define (Trunc0 x) (_ (&norm x) $0))
(define (Om x) (app Ω x))
(define (Om^ n x) (app (^ Ω n) x))
(define (Pi_ n x) (app (_ $pi n) x))
;primes
(define $p^^ (&Prime $p))
(define $q^^ (&Prime $q))
;group operation
(define (Mu . x*) (apply appl $mu x*))
(define (Mu^ . x*) (apply appl $mu^ x*))
(define (MuG a b) (appl $mu_G a b))
(define (MuH a b) (appl $mu_H a b))
(define $x^-1 (Inv $x))
(define $x^-1^ (^ $x (: $-1 $prime)))
(define $h^-1 (Inv $h))
(define $f^-1 (Inv $f))
(define $id_G (_ $id $G))
(define $id_H (_ $id $H))
;horizontal concatenation
(define $hcat (_ $cdot (Mi "h")))
(define (Hc a b) (: a $hcat b))
(define $refl_refl (_ $refl $refl))
(define $refl_a (_ $refl $a))
;classifying types
(define (BB x) (: $B x))
(define $BG (BB $G))
(define $BH (BB $H))
(define $BS_n (BB $S_n))
(define $BS_2 (BB $S_2))
(define $GSet (: $G (Sf "-Set")))
(define $GSet_U (_ $GSet $Universe))
(define $X/G (&/ $X $G))
(define $Z/2 (&/ $ZZ $2))
(define $U_B:cal (_ $Universe $B))
(define $Fin_n (_ $Fin $n))
(define $Fin_2 (_ $Fin $2))
(define $hookd (_ $@-> $d:sf))
(define $Dt_n (_ (^^ $D (Mo "~")) $n))
(define $ntrie (Mo "&trianglelefteq;"))
(define (stirling a b)
  (curb (Mfrac #:attr* '((linethickness "0")) a b)))
;table of exercise 19.13: a rule under the first row, the head column right-aligned
(define (order-row rule? head . n*)
  (define (cell align . x*)
    (keyword-apply
     Td '(#:attr*)
     `(((style ,(string-append "padding: 0.3em 0.6em; text-align: " align
                               (if rule? "; border-bottom: 1px solid" "")))))
     x*))
  (apply Tr (cell "right" (I head)) (map (lambda (n) (cell "center" n)) n*)))
;diagrams: double lines for identifications
(define ((E2 from to label #:side [side -1] #:d [d 13] #:lw [lw 120]) tbl)
  (define a (hash-ref tbl from))
  (define b (hash-ref tbl to))
  (define p (pt (node-x a) (node-y a)))
  (define q (pt (node-x b) (node-y b)))
  (define u (vec-normalize (pt- q p)))
  (define n (vec (- (vec-y u)) (vec-x u)))
  (define start (pt+ p (vec* (box-gap a u) u)))
  (define end (pt+ q (vec* (- (box-gap b u)) u)))
  (define lp (pt+ (pt-lerp start end 1/2) (vec* (* side d) n)))
  (G (:line (pt+ start (vec* 1.5 n)) (pt+ end (vec* 1.5 n)))
     (:line (pt+ start (vec* -1.5 n)) (pt+ end (vec* -1.5 n)))
     (:math (pt-x lp) (pt-y lp) #:w lw #:h 24 label)))
;globular diagrams: (arc x0 x1 y h) is a double curve from x0 to x1 bulging by h
(define (arc x0 x1 y h)
  (define d (format "M ~a ~a Q ~a ~a ~a ~a" x0 y (/ (+ x0 x1) 2) (+ y (* 2 h)) x1 y))
  (G `(path ((d ,d) (fill "none") (stroke "black") (stroke-width "3.4")))
     `(path ((d ,d) (fill "none") (stroke "white") (stroke-width "1.2")))))
(define (lbl x y . x*) (apply :math x y #:w 40 #:h 22 x*))
(define (Darr r) (: r $dArr))
(define hott_rijke_p12
  (list
   (H2. "泛等数学中的群" #:id "ch-19")
   (P "本章我们演示泛等公理的一种非常常见的用法, 即证明同构的群可以被等同起来. "
      "当你在类型论中引入某种结构, 例如群或环时, 你就自动得到了所有这种结构的类型. "
      "换言之, 我们通过定义所有群的类型来定义什么是群, "
      "通过定义所有环的类型来定义什么是环, 等等. "
      "所有群的类型的元素当然是群, 例如整数群, 模" $k
      "的整数群, 自同构群, 等等. 下一个重要的问题是, "
      "群的类型中的两个元素如何被等同起来. 这个问题借助泛等公理得到回答: "
      "同构的群可以被等同起来. 这是" (Em "结构相等原理")
      "的一个实例, 我们在" (Ref "sec-11.6") "中讲过它.")
   (P "将同构的群等同起来是经典数学中一种常见的" (Em "非形式的")
      "做法. 例如, 由第三同构定理, 对于" $G "的任意正规子群序列"
      (: $N $ntrie $K $ntrie $G) ", 我们有同构"
      (MB (&cong (&/ (@ (&/ $G $N)) (@ (&/ $K $N))) (@ (&/ $G $K))))
      "而人们通常干脆写" (&= (&/ (@ (&/ $G $N)) (@ (&/ $K $N))) (&/ $G $K))
      ". 当然, 经典数学家知道这一约定与Zermelo-Fraenkel集合论的公理不相容, "
      "但这并不妨碍他们使用这种有用的记号滥用. "
      "在泛等数学中, 我们让这种非形式的做法变得精确而形式.")
   (H3. "所有群的类型" #:id "sec-19.1")
   (P "为了高效地刻画宇宙" $Universe "中所有群的类型的相等类型, "
      "我们分两个阶段引入群的类型: 首先引入" (Em "半群")
      "的类型, 然后把群作为具有单位元和逆元的半群引入. "
      "由于半群至多有一个单位元, 并且半群的元素至多有一个逆元, "
      "所以群的类型是半群的类型的子类型, "
      "而这将有助于我们刻画所有群的类型的相等类型.")
   ((Remark #:id "e-19.1.1")
    "为了证明同构的(半)群可以被等同起来, (半)群的定义中必须包含其底层类型是集合这一条. "
    "这是一个重要的观察: 在代数的许多分支中, 研究的对象都是" (Em "集合层级的") "结构."
    (P "一个值得注意的例外是范畴, 它们是截断层级为1的对象, 即处于" (Em "群胚") "的层级. "
       "本书不讲范畴. 关于范畴的更多内容, 我们推荐 [24] 的第9章."))
   ((Definition #:id "e-19.1.2")
    "宇宙" $Universe "中的一个" (B "半群") "是一个三元组" (tu0 $G $mu $alpha)
    ", 它由" $Universe "中的一个集合" $G ", " $G "上的一个二元运算"
    (Ty $mu (&-> $G (@ (&-> $G $G)))) ", 以及一个同伦"
    (MB (Ty $alpha (Pi (Ty (&cm $x $y $z) $G)
                       (&= (Mu (Mu $x $y) $z) (Mu $x (Mu $y $z))))))
    "组成, 其中同伦" $alpha "见证了" $mu "是" (B "结合的") ". 我们把" $Universe
    "中所有半群的类型记作" $Semigroup_U ", 即类型"
    (MB (Sigma (Ty $G $Set_U)
               (Sigma (Ty $mu (&-> $G (@ (&-> $G $G))))
                      (Pi (Ty (&cm $x $y $z) $G)
                          (&= (Mu (Mu $x $y) $z) (Mu $x (Mu $y $z)))))) "."))
   ((Definition #:id "e-19.1.3")
    "一个半群" $G "被称为" (B "有单位元的") ", 如果它配备了一个" (B "单位元")
    (Ty $e $G) ", 满足左单位律和右单位律"
    (MB (Tab "right center left"
             (list $left-unit $: (Pi (Ty $y $G) (&= (Mu $e $y) $y)))
             (list $right-unit $: (Pi (Ty $x $G) (&= (Mu $x $e) $x)))))
    "我们把这样的三元组" (tu0 $e $left-unit $right-unit) "的类型记作"
    (app $is-unital $G) ". 有单位元的半群也被称为" (B "幺半群") ", 因此我们定义"
    (MB (&:= $Monoid_U (Sigma (Ty $G $Semigroup_U) (app $is-unital $G))) "."))
   (P "半群的单位元一旦存在, 当然是唯一的. 在泛等数学中, 我们通过断言对每个半群" $G
      ", 类型" (app $is-unital $G) "都是命题来表达这一事实. 换言之, "
      "有单位元是半群的一个" (Em "性质") ", 而不是半群上的" (Em "结构")
      ". 这在泛等数学中是典型的: 我们通过证明一个结构是命题来表达这个结构是一个性质.")
   ((Lemma #:id "e-19.1.4")
    "对于半群" $G ", 类型" (app $is-unital $G) "是命题.")
   ((proof)
    "设" $G "是一个半群. 注意, 由于" $G
    "是集合, 左单位律和右单位律的类型都是命题. 因此只需证明任意两个满足左单位律和右单位律的元素"
    (Ty (&cm $e $e^) $G) "都可以被等同起来. 这很容易:"
    (MB (&= $e (Mu $e $e^) $e^) "."))
   ((Definition #:id "e-19.1.5")
    "设" $G "是一个有单位元的半群. 我们说" $G (B "有逆元")
    ", 如果它配备了一个类型为" (&-> $G $G) "的运算" (&\|-> $x $x^-1)
    ", 满足左逆元律和右逆元律"
    (MB (Tab "right center left"
             (list $left-inv $: (Pi (Ty $x $G) (&= (Mu $x^-1 $x) $e)))
             (list $right-inv $: (Pi (Ty $x $G) (&= (Mu $x $x^-1) $e)))))
    "我们把这样的三元组" (tu0 (Inv (@ $blank)) $left-inv $right-inv) "的类型记作"
    (appl $is-group^ $G $e) ", 并记"
    (MB (&:= (app $is-group $G) (Sigma (Ty $e (app $is-unital $G)) (appl $is-group^ $G $e))) ".")
    "一个" (B "群") "是一个有逆元的有单位元的半群. 我们把" $Universe
    "中所有群的类型记作" $Group ".")
   ((Lemma #:id "e-19.1.6")
    "对于任意半群" $G ", 类型" (app $is-group $G) "是命题.")
   ((proof)
    "我们已经看到类型" (app $is-unital $G) "是命题. 因此只需证明对任意"
    (Ty $e (app $is-unital $G)) ", 类型" (appl $is-group^ $G $e) "是命题."
    (P "由于半群" $G "被假定为集合, 我们注意到逆元律的类型都是命题. "
       "因此只需证明任意两个满足逆元律的取逆运算是同伦的.")
    (P "设" (&\|-> $x $x^-1) "和" (&\|-> $x $x^-1^)
      "是有单位元的半群" $G "上的两个取逆运算, 都满足逆元律. 那么对任意"
      (Ty $x $G) ", 我们有如下的identification"
      (MB (Tab "right center left"
               (list $x^-1 $= (Mu $e $x^-1))
               (list "" $= (Mu (Mu $x^-1^ $x) $x^-1))
               (list "" $= (Mu $x^-1^ (Mu $x $x^-1)))
               (list "" $= (Mu $x^-1^ $e))
               (list "" $= $x^-1^)))
      "因此" $x "的两个逆元相同, 断言得证."))
   ((Example #:id "e-19.1.7")
    "整数的类型" $ZZ "具有群结构, 群运算为加法. " $ZZ "是集合这一事实已在"
    (ExRef "12.4") "中证明, 而群律已在" (ExRef "5.7") "中证明.")
   ((Example #:id "e-19.1.8")
    "给定一个集合" $X ", 我们定义" $X "的" (B "自同构群") "为"
    (MB (&:= (Aut $X) (@ (&simeq $X $X))) ".")
    (Aut $X) "的群运算由等价的复合给出, 群的单位元是恒等函数. "
    "自同构群的一个重要的特殊情形是" (B "对称群")
    (MB (&:= $S_n (Aut $Fin_n)) "."))
   (H3. "群同态" #:id "sec-19.2")
   ((Definition #:id "e-19.2.1")
    "设" $G "和" $H "是(半)群. 从" $G "到" $H "的一个(半)群" (B "同态")
    "是一个序对" (tu0 $f $mu_f) ", 它由它们的底层类型之间的一个函数"
    (Ty $f (&-> $G $H)) "和一个同伦"
    (MB (Ty $mu_f (Pi (Ty (&cm $x $y) $G)
                      (&= (app $f (MuG $x $y)) (MuH (app $f $x) (app $f $y))))))
    "组成, 其中同伦" $mu_f "见证了" $f "保持" $G "的二元运算. 我们把从" $G "到" $H
    "的所有(半)群同态的类型记作"
    (MB (Hom $G $H) "."))
   ((Remark #:id "e-19.2.2")
    "由于函数保持半群的乘法是一个性质, 不难得出半群同态的相等等价于它们的底层函数之间的同伦的类型. "
    "特别地, 半群同态的类型是集合.")
   ((Remark #:id "e-19.2.3")
    "(半)群" $G "上的" (B "恒等同态") "定义为由"
    (MB (Tab "right center left"
             (list $id $: (&-> $G $G))
             (list (Lam $x (Lam $y $refl)) $:
                   (Pi (Ty (&cm $x $y) $G) (&= (MuG $x $y) (MuG $x $y))))))
    "组成的序对.")
   (P "设" (Ty $f (&-> $G $H)) "和" (Ty $g (&-> $H $K))
      "是(半)群同态. 那么复合函数" (Ty (&circ $g $f) (&-> $G $K))
      "也是(半)群同态, 因为我们有identification"
      (MB (&= (app $g (app $f (MuG $x $y)))
              (app $g (MuH (app $f $x) (app $f $y)))
              (appl $mu_K (app $g (app $f $x)) (app $g (app $f $y)))) ".")
      "由于(半)群同态的相等类型等价于(半)群同态之间的同伦的类型, "
      "容易看出(半)群同态满足范畴的定律, 即对任意可复合的(半)群同态"
      $f ", " $g "和" $h ", 我们有identification"
      (MB (Lines (&= (&circ $id $f) $f)
                 (&= (&circ $g $id) $g)
                 (&= (&circ (@ (&circ $h $g)) $f) (&circ $h (@ (&circ $g $f)))))))
   ((Definition #:id "e-19.2.4")
    "设" (Ty $h (Hom $G $H)) "是(半)群的同态. 我们说" $h "是一个" (B "同构")
    ", 如果它配备了类型" (app $is-iso $h) "的一个元素, 该类型由三元组"
    (tu0 $h^-1 $p $q) "组成, 其中" (Ty $h^-1 (Hom $H $G)) "是半群的同态, 而identification"
    (MB ((&split 4)
         (Ty $p (&= (&circ $h^-1 $h) $id_G))
         (Txt "和")
         (Ty $q (&= (&circ $h $h^-1) $id_H))))
    "见证了" $h^-1 "满足逆元律. 我们把从" $G "到" $H "的所有半群同构的类型记作"
    (&cong $G $H) ", 即"
    (MB (&:= (&cong $G $H)
             (Sigma (Ty $h (Hom $G $H))
                    (Sigma (Ty $k (Hom $H $G))
                           (&c* (@ (&= (&circ $k $h) $id_G)) (@ (&= (&circ $h $k) $id_H)))))) "."))
   (P "如果" $f "是同构, 那么它的逆是唯一的. 换言之, 是同构是一个性质.")
   ((Lemma #:id "e-19.2.5")
    "对于任意半群同态" (Ty $h (Hom $G $H)) ", 类型"
    (MB (app $is-iso $h))
    "是命题. 由此可知, 对任意两个半群" $G "和" $H ", 类型" (&cong $G $H) "是集合.")
   ((proof)
    "设" $k "和" $k^ "是" $h "的两个逆. 在" (Ref "e-19.2.2")
    "中我们观察到, 任意两个半群之间的半群同态的类型是集合. 由此可知类型"
    (&= (&circ $h $k) $id) "和" (&= (&circ $k $h) $id) "是命题, 所以只需验证"
    (&= $k $k^) ". 在" (Ref "e-19.2.2") "中我们还观察到, 相等类型" (&= $k $k^)
    "等价于它们的底层函数之间的同伦的类型" (&htpy $k $k^)
    ". 我们用通常的论证构造一个同伦" (&htpy $k $k^) ":"
    (MB (&= (app $k $y) (app $k (app $h (app $k^ $y))) (app $k^ $y)) "."))
   (H3. "同构的群相等" #:id "sec-19.3")
   ((Lemma #:id "e-19.3.1")
    "一个(半)群同态" (Ty $h (Hom $G $H)) "是同构, 当且仅当它的底层映射是等价. 因此, 有一个等价"
    (MB (&simeq (@ (&cong $G $H))
                (Sigma (Ty $e (&simeq $G $H))
                       (Pi (Ty (&cm $x $y) $G)
                           (&= (app $e (MuG $x $y)) (MuH (app $e $x) (app $e $y))))))))
   ((proof)
    "如果" (Ty $h (Hom $G $H)) "是同构, 那么逆半群同态也提供了" $h
    "的底层映射的一个逆. 因此我们得到" $h "是等价. 反过来, 假设"
    (Ty $f (&-> $G $H)) "的底层映射是等价. 那么它的逆也是半群同态, 因为我们有"
    (MB (Tab "right center left"
             (list (app $f^-1 (MuH $x $y)) $=
                   (app $f^-1 (MuH (app $f (app $f^-1 $x)) (app $f (app $f^-1 $y)))))
             (list "" $= (app $f^-1 (app $f (MuG (app $f^-1 $x) (app $f^-1 $y)))))
             (list "" $= (: (MuG (app $f^-1 $x) (app $f^-1 $y)) ".")))))
   ((Definition #:id "e-19.3.2")
    "设" $G "和" $H "是泛等宇宙" $Universe "中的半群. 我们定义以"
    (Ty $H $Semigroup_U) "为指标的映射族"
    (MB (Ty $iso-eq (&-> (@ (&= $G $H)) (@ (&cong $G $H)))))
    "为" (&:= (app $iso-eq $refl) $id_G) ".")
   ((Theorem #:id "e-19.3.3")
    "考虑泛等宇宙" $Universe "中的一个半群" $G ". 那么以" (Ty $H $Semigroup_U)
    "为指标的映射族"
    (MB (Ty $iso-eq (&-> (@ (&= $G $H)) (@ (&cong $G $H)))))
    "是一个等价族.")
   ((proof)
    "由相等类型的基本定理, 即" (Ref "e-11.2.2") ", 只需证明全空间"
    (MB (Sigma (Ty $H $Semigroup_U) (&cong $G $H)))
    "是可缩的. 由于从" $G "到" $H "的同构的类型等价于从" $G "到" $H
    "的等价的类型, 只需证明类型"
    (MB (Sigma (Ty $H $Semigroup_U)
               (Sigma (Ty $e (&simeq $G $H))
                      (Pi (Ty (&cm $x $y) $G)
                          (&= (app $e (MuG $x $y)) (MuH (app $e $x) (app $e $y)))))))
    "是可缩的. 由于" (&jeq $Semigroup_U (Sigma (Ty $H $Set_U) (app $has-assoc-mul $H)))
    ", 我们可以应用" (Ref "e-11.6.2") "中陈述的结构相等原理. 注意"
    (&\|-> $H (&simeq $G $H)) "是" $Set_U "上在集合" $G "处的一个相等系统. 因此由"
    (Ref "e-11.6.2") "的条件 (v), 只需证明类型"
    (MB (Sigma (Ty $mu^ (app $has-assoc-mul $G))
               (Pi (Ty (&cm $x $y) $G) (&= (MuG $x $y) (Mu^ $x $y)))))
    "是可缩的. 这由函数外延性得出, 因为集合上的二元运算的结合性是一个命题.")
   ((Corollary #:id "e-19.3.4")
    "类型" $Semigroup_U "是1-类型.")
   ((proof)
    $Semigroup_U "的相等类型都是集合, 因为它们等价于半群之间的同构的集合.")
   (P "现在我们来证明同构的群相等. 类似于半群的映射" $iso-eq ", 我们有群的映射"
      $iso-eq ". 然而请注意, 这个映射的定义域现在是" (Em "群") $G "和" $H "的相等类型"
      (&= $G $H) ", 所以半群的映射" $iso-eq "和群的映射" $iso-eq "并不完全是同一个映射.")
   ((Definition #:id "e-19.3.5")
    "设" $G "和" $H "是泛等宇宙" $Universe "中的群. 我们定义以"
    (Ty $H $Group_U) "为指标的映射族"
    (MB (Ty $iso-eq (&-> (@ (&= $G $H)) (@ (&cong $G $H)))))
    "为" (&:= (app $iso-eq $refl) $id_G) ".")
   ((Theorem #:id "e-19.3.6")
    "对于泛等宇宙" $Universe "中的任意两个群" $G "和" $H ", 映射"
    (MB (Ty $iso-eq (&-> (@ (&= $G $H)) (@ (&cong $G $H)))))
    "是等价.")
   ((proof)
    "设" $G "和" $H "是" $Universe "中的群, 并把它们的底层半群分别记作"
    (: $U $G) "和" (: $U $H) ". 那么我们有一个交换三角形"
    (CD 340 110
        `((a . ,(N 70 25 (@ (&= $G $H)) #:w 60))
          (b . ,(N 270 25 (@ (&= (: $U $G) (: $U $H))) #:w 90))
          (c . ,(N 170 90 (@ (&cong $G $H)) #:w 60)))
        (E 'a 'b (sm (_ $ap $pr_1)))
        (E 'a 'c (sm $iso-eq) #:side 1)
        (E 'b 'c (sm $iso-eq)))
    "由于是群是半群的一个性质, 忘掉单位元和逆元的投影映射"
    (&-> $Group_U $Semigroup_U) "是嵌入. 因此这个三角形中顶上的映射是等价. 右边的映射由"
    (Ref "e-19.3.3") "是等价, 所以由3-for-2性质, 断言得证.")
   ((Corollary #:id "e-19.3.7")
    "群的类型是1-类型.")
   (H3. "类型的同伦群" #:id "sec-19.4")
   (P "由于相等类型赋予每个类型群胚结构, 对于每个配备了基点" (Ty $a $A) "的类型" $A
      ", 我们都可以构造一个以" (&>= $n $1) "为指标的群序列" (appl (_ $pi $n) $A $a)
      ". 为了构造这个群序列, 我们首先定义" (Em "圈空间")
      "运算, 它把带点类型映为带点类型.")
   ((Definition #:id "e-19.4.1")
    "宇宙" $Universe "中的" (B "带点类型") "的类型定义为"
    (MB (&:= $U* (Sigma (Ty $X $Universe) $X)) "."))
   (P "给定两个带点类型" $A "和" $B ", 基点分别为" $a "和" $b ", 我们定义"
      (B "带点映射") "的类型"
      (MB (&:= (@ (&->* $A $B)) (Sigma (Ty $f (&-> $A $B)) (&= (app $f $a) $b))) "."))
   ((Definition #:id "e-19.4.2")
    "考虑一个宇宙" $Universe ". 我们定义" (B "圈空间") "运算"
    (MB (Ty Ω (&-> $U* $U*)))
    "为" (&:= (appl Ω $A $a) (tu0 (&= $a $a) $refl)) ". 此外, 对每个" (Ty $A $U*)
    ", 我们递归地定义" (B "迭代圈空间") (Om^ $n $A) "为"
    (MB (Tab "right center left"
             (list (Om^ $0 $A) $:= $A)
             (list (Om^ (&+ $n $1) $A) $:= (: (Om (Om^ $n $A)) ".")))))
   ((Example #:id "e-19.4.3")
    "如果" $A "是一个带点的1-类型, 那么圈空间" (Om $A) "是集合. 此外, 它具有群结构. "
    "它的单位元是" $refl ", 群运算由identification的连接给出. 它满足群律, "
    "因为群律只不过是在" (Ref "sec-5.2") "中构造的相等类型的群胚律的特殊情形. "
    "由此我们看到, 带点的1-类型的圈空间是一个群.")
   (P "如果" $A "是带点类型, 但不假定它是1-截断的, 那么我们仍然可以得到"
      " {译注: 原文此句到此中断, 没有写完.}")
   ((Definition #:id "e-19.4.4")
    "考虑一个基点为" (Ty $a $A) "的带点类型" $A ", 并设" (&>= $n $1)
    ". 我们把" $A "在" $a "处的" (B (Span "第" $n "同伦群")) (Pi_ $n $A)
    "定义为底层集合为"
    (MB (&:= (Pi_ $n $A) (Trunc0 (Om^ $n $A))))
    "的群. 群的单位元是" (app $eta $refl) ", 群运算是满足"
    (MB (&= (&i* (app $eta $r) (app $eta $s)) (app $eta (&cdot $r $s))))
    "的唯一二元运算, 其中" (Ty (&cm $r $s) (Om^ $n $A)) "是任意的. 带点类型的群"
    (Pi_ $1 $A) "被称为" $A "在其基点" (Ty $a $A) "处的" (B "基本群") ".")
   ((Remark #:id "e-19.4.5")
    "注意, 对于" (&= $n $0) ", 我们仍然可以定义集合"
    (MB (&:= (Pi_ $0 $A) (Trunc0 $A)) ".")
    "然而, 这个集合不一定配备了群结构.")
   ((Proposition #:id "e-19.4.6")
    "对于任意带点类型" $A "和任意" (&>= $n $1) ", 我们有同构"
    (MB (&cong (Pi_ (&+ $n $1) $A) (Pi_ $n (Om $A))) "."))
   ((proof)
    "首先, 注意到我们有一个带点等价"
    (MB (&simeq* (Om (Om^ $n $A)) (Om^ $n (Om $A))) ".")
    "{译注: 原文此处的符号写作" (_ $equiv $ast) ", 应为带点等价的记号"
    $simeq* ".} 这个等价是通过对" $n "归纳构造的, 并且它还保持连接运算. "
    "利用这个等价, 我们得到一个群同构"
    (MB (: (Pi_ (&+ $n $1) $A) $jeq (Trunc0 (Om (Om^ $n $A))) $cong
           (Trunc0 (Om^ $n (Om $A))) $jeq (Pi_ $n (Om $A))) "."))
   (P "同伦群是类型的重要的代数不变量. 例如, 通过证明两个带点类型" $A "和" $B
      "具有不同构的同伦群, 就可以用它们来证明" $A "和" $B "不等价. "
      "类型的同伦群的研究是一个错综复杂的课题, 类似于代数拓扑. "
      "由于类型的同伦群是以如此典范的方式从相等类型得到的, "
      "而相等类型仅由自反性identification归纳生成, "
      "所以研究类型的同伦群这一课题也被称为" (Em "综合同伦论")
      ". 在本书的最后一章, 我们将证明圆周的基本群是" $ZZ
      ", 圆周是作为一个" (Em "高阶归纳类型") "引入的. 在本章中, "
      "我们将证明等价的类型具有同构的同伦群, 并且当" (&>= $n $2) "时同伦群"
      (Pi_ $n $A) "是Abel群.")
   ((Definition #:id "e-19.4.7")
    "考虑两个带点类型" $A "和" $B "之间的一个带点映射" (Ty $f (&->* $A $B))
    ", 其中" (Ty $p (&= (app $f $a) $b)) ". 我们定义带点映射"
    (MB (Ty (Om $f) (&->* (Om $A) (Om $B))))
    "为" (&:= (app (Om $f) $r) (&cdot (@ (&cdot (Inv $p) (app (_ $ap $f) $r))) $p))
    ". 见证它确实是带点映射的identification由" (&jeq (app (_ $ap $f) $refl) $refl)
    "和" (&= (&cdot (Inv $p) $p) $refl) "这两个事实得到.")
   (P "类似地, 我们递归地定义" (Ty (Om^ $n $f) (&->* (Om^ $n $A) (Om^ $n $B))) "为"
      (MB (Tab "right center left"
               (list (Om^ $0 $f) $:= $f)
               (list (Om^ (&+ $n $1) $f) $:= (: (Om (Om^ $n $f)) "."))))
      (^ Ω $n) "的函子作用和集合截断的函子作用一起, 对每个带点映射"
      (Ty $f (&->* $A $B)) "给出一个函子作用"
      (MB (Ty (Pi_ $n $f) (&-> (Pi_ $n $A) (Pi_ $n $B))) "."))
   ((Remark #:id "e-19.4.8")
    "由于函数在路径上的作用保持路径的连接, 对每个" (&>= $n $1) ", "
    (Om^ $n $f) "都保持路径的连接. 因此, 映射"
    (MB (Ty (Pi_ $n $f) (&-> (Pi_ $n $A) (Pi_ $n $B))))
    "都是群同态.")
   ((Proposition #:id "e-19.4.9")
    "考虑两个带点类型" $A "和" $B "之间的一个带点等价" (Ty $e (&simeq* $A $B))
    ". 那么对所有" (&>= $n $1) ", 我们得到群同构"
    (MB (Ty (Pi_ $n $e) (&cong (Pi_ $n $A) (Pi_ $n $B))) "."))
   ((proof)
    "对于任意带点等价" (Ty $e (&simeq* $A $B)) ", " (Pi_ $n $e) "也是等价. 由"
    (Ref "e-19.3.1") ", 断言随之得证.")
   (H3. "Eckmann-Hilton论证" #:id "sec-19.5")
   (P "Eckmann-Hilton论证用来证明对所有" (&>= $n $2) ", " (Pi_ $n $A)
      "都是Abel群. 这是通过对所有" (Ty (&cm $p $q) (Om^ $2 $A)) "构造一个identification"
      (MB (&= (&cdot $p $q) (&cdot $q $p)))
      "来实现的. 注意, identification消去在这里不能直接应用, 因为" $p "和" $q
      "都是类型" (&= $refl_a $refl_a) "的identification, 两个端点都不是自由的. "
      "因此, 我们必须另想办法.")
   ((Definition #:id "e-19.5.1")
    "考虑一个二元运算" (Ty $f (&-> $A (@ (&-> $B $C)))) ". " $f "的"
    (B "二元路径作用") "是以" (Ty (&cm $x $x^) $A) "和" (Ty (&cm $y $y^) $B)
    "为指标的函数族"
    (MB (Ty (_ $ap-binary $f)
            (&-> (@ (&= $x $x^))
                 (pare (&-> (@ (&= $y $y^)) (@ (&= (appl $f $x $y) (appl $f $x^ $y^))))))))
    "由" (&:= (appl (_ $ap-binary $f) $refl $refl) $refl) "给出.")
   ((Lemma #:id "e-19.5.2")
    (Ty $f (&-> $A (@ (&-> $B $C)))) "的二元路径作用满足如下定律:"
    (MB (Lines (&= (appl (_ $ap-binary $f) $refl $q) (app (_ $ap (app $f $x)) $q))
               (&= (appl (_ $ap-binary $f) $p $refl) (app (_ $ap (appl $f $blank $y)) $p))))
    "并且下图中的两个三角形都交换:"
    (CD 460 170
        `((a . ,(N 120 30 (appl $f $x $y) #:w 50))
          (b . ,(N 340 30 (appl $f $x^ $y) #:w 50))
          (c . ,(N 120 140 (appl $f $x $y^) #:w 50))
          (d . ,(N 340 140 (appl $f $x^ $y^) #:w 50)))
        (E2 'a 'b (sm (app (_ $ap (appl $f $blank $y)) $p)))
        (E2 'a 'c (sm (app (_ $ap (appl $f $x $blank)) $q)) #:side 1 #:d 52)
        (E2 'a 'd (sm (appl (_ $ap-binary $f) $p $q)) #:d 24)
        (E2 'b 'd (sm (app (_ $ap (appl $f $x^ $blank)) $q)) #:d 52)
        (E2 'c 'd (sm (app (_ $ap (appl $f $blank $y^)) $p)) #:side 1)))
   ((proof)
    "在适用的地方对" $p "和" $q "进行identification消去, 证明是直接的.")
   ((Example #:id "e-19.5.3")
    "可以对其应用二元路径作用的一个特别的二元运算是identification的连接"
    (MB (Ty (&cdot $blank $blank)
            (&-> (@ (&= $x $y)) (pare (&-> (@ (&= $y $z)) (@ (&= $x $z)))))))
    "这就得到" (B "水平连接") "运算"
    (MB (Ty (Hc $blank $blank)
            (&-> (@ (&= $p $p^))
                 (pare (&-> (@ (&= $q $q^)) (@ (&= (&cdot $p $q) (&cdot $p^ $q^))))))) ".")
    "换言之, 对于如图"
    (diagram 300 90
             (arc 30 140 45 -16) (arc 30 140 45 16)
             (arc 160 270 45 -16) (arc 160 270 45 16)
             (lbl 18 45 $x) (lbl 150 45 $y) (lbl 286 45 (: $z "."))
             (lbl 85 15 (sm $p)) (lbl 85 77 (sm $p^)) (lbl 85 45 (Darr $r))
             (lbl 215 15 (sm $q)) (lbl 215 77 (sm $q^)) (lbl 215 45 (Darr $s)))
    "所示的任意两个identification " (Ty $r (&= $p $p^)) "和" (Ty $s (&= $q $q^))
    ", 我们得到"
    (&:= (Hc $r $s) (Ty (appl (_ $ap-binary (&cdot $blank $blank)) $r $s)
                        (&= (&cdot $p $q) (&cdot $p^ $q^))))
    ". 如图"
    (diagram 220 130
             (arc 30 190 65 -30) (arc 30 190 65 0) (arc 30 190 65 30)
             (lbl 18 65 $x) (lbl 202 65 $y)
             (lbl 110 22 (sm $p)) (lbl 150 56 (sm $p^)) (lbl 110 108 (sm $p^^))
             (lbl 105 48 (Darr $r)) (lbl 105 82 (Darr $r^)))
    "所示的连接" (Ty $r (&= $p $p^)) "和" (Ty $r^ (&= $p^ $p^^)) "的"
    (B "竖直连接") "运算, 由通常的identification的连接给出.")
   ((Lemma #:id "e-19.5.4")
    "水平连接满足如下的左单位律和右单位律:"
    (MB (Lines (&= (Hc $refl_refl $s) $s)
               (: (&= (Hc $r $refl_refl) $r) "."))))
   ((proof)
    "这由对" $r "和" $s "的identification消去得出, 也可以通过" (Ref "e-19.5.2") "得出.")
   (P "在下面的引理中, 我们建立水平连接与竖直连接的" (B "互换律") ".")
   ((Lemma #:id "e-19.5.5")
    "考虑如下形式的图:"
    (diagram 380 130
             (arc 30 180 65 -30) (arc 30 180 65 0) (arc 30 180 65 30)
             (arc 200 350 65 -30) (arc 200 350 65 0) (arc 200 350 65 30)
             (lbl 18 65 $x) (lbl 190 65 $y) (lbl 366 65 (: $z "."))
             (lbl 105 22 (sm $p)) (lbl 105 108 (sm $p^^))
             (lbl 105 48 (Darr $r)) (lbl 105 82 (Darr $r^))
             (lbl 275 22 (sm $q)) (lbl 275 108 (sm $q^^))
             (lbl 275 48 (Darr $s)) (lbl 275 82 (Darr $s^)))
    "那么有一个identification"
    (MB (&= (Hc (@ (&cdot $r $r^)) (@ (&cdot $s $s^)))
            (&cdot (@ (Hc $r $s)) (@ (Hc $r^ $s^)))) "."))
   ((proof)
    "我们对" $r "和" $s "都使用路径归纳. 那么只需证明"
    (MB (&= (Hc (@ (&cdot $refl $r^)) (@ (&cdot $refl $s^)))
            (&cdot (@ (Hc $refl $refl)) (@ (Hc $r^ $s^)))))
    "利用通常的连接的单位律, 我们看到两边都化归为" (Hc $r^ $s^) ".")
   ((Theorem #:id "e-19.5.6")
    "考虑一个带点类型" $A ", 并设" (Ty (&cm $r $s) (Om^ $2 $A)) ". 那么有一个identification"
    (MB (&= (&cdot $r $s) (&cdot $s $r))))
   ((proof)
    "首先, 我们利用" (Ref "e-19.5.4") "中的单位律和" (Ref "e-19.5.5")
    "中的互换律, 通过如下计算看到" (&= (&cdot $r $s) (Hc $r $s)) ":"
    (MB (Tab "right center left"
             (list (&cdot $r $s) $= (&cdot (@ (Hc $r $refl_refl)) (@ (Hc $refl_refl $s))))
             (list "" $= (Hc (@ (&cdot $r $refl_refl)) (@ (&cdot $refl_refl $s))))
             (list "" $= (Hc $r $s))))
    "类似地, 我们通过如下计算看到" (&= (Hc $r $s) (&cdot $s $r)) ":"
    (MB (Tab "right center left"
             (list (Hc $r $s) $= (Hc (@ (&cdot $refl_refl $r)) (@ (&cdot $s $refl_refl))))
             (list "" $= (&cdot (@ (Hc $refl_refl $s)) (@ (Hc $r $refl_refl))))
             (list "" $= (: (&cdot $s $r) "."))))
    "把这两个计算结合起来就证明了断言.")
   ((Corollary #:id "e-19.5.7")
    "对于" (&>= $n $2) ", 任意带点类型的第" $n "同伦群都是Abel群.")
   ((proof)
    "由" (Ref "e-19.4.6") "可知, 对每个" (&>= $n $2) ", " (Pi_ $n $A)
    "同构于某个带点类型的第二同伦群. 因此只需对每个带点类型" $A "证明关于"
    (Pi_ $2 $A) "的断言."
    (P "我们的目标是证明"
      (MB (: (Pi (Ty (&cm $r $s) (Pi_ $2 $A)) (&= (&i* $r $s) (&i* $s $r))) "."))
      "由于我们是在一个集合中构造identification, 所以可以对" $r "和" $s
      "都使用" (Ref "e-18.5.2") "中陈述的0-截断的依赖泛性质. 因此只需证明"
      (MB (: (Pi (Ty (&cm $r $s) (Om^ $2 $A))
                 (&= (&i* (app $eta $r) (app $eta $s)) (&i* (app $eta $s) (app $eta $r)))) "."))
      "现在断言得证, 因为"
      (MB (: (&= (&i* (app $eta $r) (app $eta $s)) (app $eta (&cdot $r $s))
                 (app $eta (&cdot $s $r)) (&i* (app $eta $s) (app $eta $r))) "."))))
   (H3. "泛等数学中的具体群与抽象群" #:id "sec-19.6")
   (P "在泛等数学中, 对群论还有另一种激动人心的视角. 我们在这里无法深入全部细节, "
      "但可以勾勒出一些关键的想法. 要更多地了解这种关于群论的优美的泛等视角, "
      "我推荐即将出版的" (I "Symmetry") "一书 [4].")
   (P "我们在" (Ref "e-19.4.3") "中看到, 对于每个带点的连通1-类型" $X
      ", 我们都得到一个底层类型为" (Om $X) "的群. 所有的群都可以这样构造出来. 事实上, 对于"
      $Universe "中的每个群" $G ", 由配备了从" $G "到" (Om $B)
      "的群同构的带点连通1-类型" $B "构成的类型"
      (MB (Sigma (Ty $B $PC1T_U) (&cong $G (Om $B))))
      "是可缩的. 我们把圈空间同构于" $G "的那个唯一的带点连通1-类型记作" $BG
      ". 带点类型" $BG "也被称为" $G "的" (B "去圈化") ", 或" $G "的"
      (B "分类类型") ". 上面的类型是可缩的这一事实当然在很大程度上依赖于泛等公理.")
   ((Example #:id "e-19.6.1")
    "我们已经看到"
    (MB (&cong $S_n (Om $BS_n)) ",")
    "即所有基数为" $n "的有限类型的类型的圈空间等价于对称群" $S_n ". 类型" $BS_n
    "当然是带点的连通1-类型, 所以" $BS_n "确实是对称群" $S_n "的分类类型.")
   (P "由于映射"
      (MB (Ty Ω (&-> $PC1T_U $Group_U)))
      "是等价, 我们得到看待所有群的类型的两种视角. 类型" $Group_U
      "的元素是按照传统的群的定义而言的群. 我们把这样的群称为" (B "抽象群")
      ". 另一方面, 带点的连通1-类型" $B "是" (B "具体群") ", 意思是它们包含一个对象"
      (Ty $ast $B) ", 而" $B "所表示的群就是基点" (Ty $ast $B)
      "的自identification (即对称) 所构成的群. 由此我们看到, "
      "当我们把一个群表示为带点的连通1-类型时, 我们就把这个群" (Em "具体地")
      "展现为某个对象的对称所构成的群.")
   (P "我们也可以把群同态加进来: 对于每个群同态" (Ty $f (&-> $G $H))
      ", 由配备了一个同伦的带点映射" (Ty $b (&->* $BG $BH)) "构成的类型是可缩的, 其中同伦见证了"
      (CD 300 120
          `((a . ,(N 70 25 $G #:w 30))
            (b . ,(N 230 25 $H #:w 30))
            (c . ,(N 70 95 (Om $BG) #:w 60))
            (d . ,(N 230 95 (Om $BH) #:w 60)))
          (E 'a 'b (sm $f))
          (E 'a 'c (sm $cong) #:side 1)
          (E 'b 'd (sm $cong))
          (E 'c 'd (sm (Om $b)) #:side 1))
      "交换. 换言之, 每个群同态" (Ty $f (&-> $G $H)) "都有唯一的" (B "去圈化")
      (Ty (: $B $f) (&-> $BG $BH)) ".")
   (P "我们可以用这种方式来做全部的群论. 例如, 传统上一个" (Span $G "-集合")
      "被定义为配备了一个群同态" (&-> $G (Aut $X)) "的集合" $X ". 也就是说, "
      (B (Span "抽象" $G "-集合")) "的类型被定义为"
      (MB (&:= $GSet_U (Sigma (Ty $X $Set_U) (Hom $G (Aut $X)))) ".")
      "然而, 这个定义等价于以分类类型" $BG "为指标的集合族" (Ty $X (&-> $BG $Set_U))
      ". 因此我们把" (B (Span "具体" $G "-集合")) "定义为类型族"
      (Ty $X (&-> $BG $Set_U)) ". 给定一个具体" $G "-集合" (Ty $X (&-> $BG $Set_U))
      ", 被作用的集合是集合" (app $X $ast) ", 而" $G "在" (app $X $ast)
      "上的作用由传送给出, 因为" $G "的元素等价于" $BG "中的圈.")
   (P "于是, 具体" $G "-集合" (Ty $X (&-> $BG $Set_U)) "的" (B "轨道") "的类型可以定义为"
      (MB (&:= $X/G (Sigma (Ty $u $BG) (app $X $u))))
      "而" $X "的" (B "不动点") "的类型可以定义为"
      (MB (&:= $X_G (Pi (Ty $u $BG) (app $X $u))) ".")
      "为了看出这些定义是合理的, 注意纤维包含" (&-> (app $X $ast) $X/G)
      "把" $G "-集合" $X "中的每个元素映到它的轨道. 由" (ExRef "18.5")
      ", 纤维包含是满射的, 并且它把两个元素" (Ty (&cm $x $y) (app $X $ast))
      "映到同一个轨道, 当且仅当存在一个群元素" $g "使得" (&= (&i* $g $x) $y)
      ". 类似地, 对于不动点的类型, 注意每个" (Ty $x $X_G) "都确定一个元素"
      (Ty (_ $x $ast) (app $X $ast)) ", 它配备了一个identification"
      (MB (Ty (app (_ $apd $x) $g) (&= (&i* $g (_ $x $ast)) (_ $x $ast))))
      "因为" $G "在" $X "上的群作用是由传送给出的.")
   (P "此外, 注意" $G "的子群" $H "确定一个包含同态" (Ty $i (&-> $H $G))
      ", 而这个包含函数唯一地对应于一个带点映射" (Ty (: $B $i) (&-> $BH $BG))
      ". {译注: 原文此处写作" (Ty (: $B $i) (&-> $BG $BH)) ", 方向反了, 应为笔误.} 由于"
      (Om (: $B $i)) "是嵌入, 我们注意到" (: $B $i)
      "必定是0-截断的映射. 因此, 具体群" $BG "的一个具体子群被定义为一个具体"
      $G "-集合" $X ", 使得其轨道的类型是连通的. 这样的具体" $G "-集合被称为"
      (B "传递的") ".")
   (P "对偶地, 如果轨道的类型" $X/G "是集合, 我们就说具体" $G "-集合" $X "是"
      (B "自由的") ". 为了看出这个定义是合理的, 我们使用相等类型的基本定理的如下推广:")
   ((Theorem #:id "e-19.6.2")
    "考虑一个配备了元素" (Ty $a $A) "的连通类型" $A ", 并考虑一个以" (Ty $x $A)
    "为指标的类型族" (app $B $x) ". 那么以下各条等价:"
    (Enum "i"
          (Li "每个映射族"
              (MB (Ty $f (Pi (Ty $x $A) (&-> (@ (&= $a $x)) (app $B $x)))))
              "都是" $k "-截断映射族.")
          (Li "全空间"
              (MB (Sigma (Ty $x $A) (app $B $x)))
              "是" (@ (&+ $k $1)) "-截断的.")))
   ((proof)
    "回忆" (ExRef "12.10") ": 全空间" (Sigma (Ty $x $A) (app $B $x)) "是"
    (@ (&+ $k $1)) "-截断的, 当且仅当对每个" (Ty (tu0 $x $y) (Sigma (Ty $x $A) (app $B $x)))
    ", 基点包含"
    (MB (Ty (tu0 $x $y) (&-> $unit (Sigma (Ty $x $A) (app $B $x)))))
    "都是" $k "-截断的. 由于类型" $A "被假定为连通的, 这等价于如下条件: 每个形如"
    (MB (Ty (tu0 $a $y) (&-> $unit (Sigma (Ty $x $A) (app $B $x)))))
    "的基点包含都是" $k "-截断的. 这种形式的基点包含同伦于" (app $tot $f) ", 其中"
    (MB (Ty $f (Pi (Ty $x $A) (&-> (@ (&= $a $x)) (app $B $x)))))
    "由" (&:= (appl $f $a $refl) $y) "给出. 由" (Ref "e-11.1.2") ", "
    (app $tot $f) "是" $k "-截断的这一条件等价于" $f "是" $k
    "-截断映射族这一条件. 此外, 由类型论的Yoneda引理 (" (Ref "e-13.3.3")
    "), 每个映射族" (Ty $f (Pi (Ty $x $A) (&-> (@ (&= $a $x)) (app $B $x))))
    "都具有上述形式, 证明完毕.")
   (P "由前一个定理可知, 如果具体" $G "-集合" $X "的轨道的类型是集合, 那么对每个"
      (Ty $x (app $X $ast)) ", 映射" (&\|-> $g (&i* $g $x)) "必定是嵌入. 换言之, "
      $G "在" $X "上的作用是自由的.")
   ((Remark #:id "e-19.6.3")
    (Ref "e-19.6.2") "还可以进一步推广. 我们把这一推广放在" (ExRef "19.14") "中.")
   ((Example #:id "e-19.6.4")
    "考虑两个集合" $A "和" $B ", 以及一个包含它们二者的宇宙" $Universe
    ". 那么自同构群" (Aut $B) "通过前复合作用在可判定嵌入" (: $B $hookd $A)
    "上. 它的轨道的类型是二项类型"
    (MB (&:= (comb $A $B) (Sigma (Ty $X $U_B:cal) (: $X $hookd $A))) ",")
    "我们在" (Ref "e-17.6.4") "中引入过它. 由" (Ref "e-17.6.6") "可知"
    (comb $A $B) "是集合, 所以" (Aut $B) "在" (: $B $hookd $A)
    "上的作用是自由的. 注意, 我们不需要假定" $A "和" $B "是集合: " (Aut $B) "在"
    (: $B $hookd $A) "上的作用总是自由的.")
   (P "类似地, 我们有自同构群" (Aut $B) "通过后复合在满射映射" (&->> $A $B)
      "上的作用. 它的轨道的类型是第二类Stirling类型"
      (MB (&:= (stirling $A $B) (Sigma (Ty $X $U_B:cal) (&->> $A $X))) ",")
      "我们在" (ExRef "18.13") "中引入过它. 在" (ExRef "18.13") "中已经证明, 假定" $B
      "是集合, 则" (stirling $A $B) "是集合. 换言之, " (Aut $B) "在" (&->> $A $B)
      "上的作用是自由的.")
   ((Example #:id "e-19.6.5")
    "在" (ExRef "17.20") "中我们引入了类型"
    (MB (&:= $Dt_n (Sigma (Ty $X $BS_2)
                          (Sigma (Ty $Y (&-> $X $FF))
                                 (pare (&simeq $Fin_n (Pi (Ty $x $X) (app $Y $x))))))) ".")
    "注意, 这个类型是由"
    (MB (&:= (app $D_n $X) (Sigma (Ty $Y (&-> $X $FF))
                                  (pare (&simeq $Fin_n (Pi (Ty $x $X) (app $Y $x)))))))
    "给出的" (Span $Z/2 "-集合") $D_n "的轨道的类型. 这是一个集合族这一事实是一个不错的练习. "
    "注意, 存在一个从" (app $D_n $Fin_2) "到由" $n "的因数构成的" $Z/2
    "-集合的满射的" $Z/2 "-集合态射, 其中作用由" (&\|-> $d (&/ $n $d))
    "给出. 具体的" $Z/2 "-作用" $D_n "是传递的, 当且仅当" $n "是1或素数; 它是自由的, 当且仅当"
    $n "不是平方数. 把这两个观察结合起来, 我们看到" $n
    "是素数当且仅当这个作用既是传递的又是自由的. 换言之, " $n "是素数当且仅当轨道的类型"
    $Dt_n "是可缩的.")
   (P "既是传递的又是自由的" $G "-集合是非常特殊的. 这样的" $G "-集合被称为"
      (B (Span $G "-挠子")) ". 注意, 一个" $G "-集合" $X "是" $G "-挠子, 当且仅当轨道的类型"
      $X/G "是可缩的. 由相等类型的基本定理, 这意味着映射族"
      (MB (Pi (Ty $v $BG) (&-> (@ (&= $u $v)) (app $X $v))))
      "是一个等价族, 其中" (tu0 $u $x) "是" $X/G "的收缩中心. 由此可知, 具体" $G "-集合"
      (Ty $X (&-> $BG $Set_U)) "是" $G "-挠子, 当且仅当它在"
      (MB (Ty $Id:sf (&-> $BG (@ (&-> $BG $Set_U)))))
      "的像中. 然而, 我们从" (ExRef "17.6") "知道这个映射是嵌入, 由此可知具体" $G
      "-挠子的类型等价于" $BG ". 另一方面, 具体" $G "-挠子的类型等价于抽象" $G
      "-挠子的类型. 这提示我们, 任意群" $G "的分类类型" $BG "可以构造为抽象" $G
      "-挠子的类型, 而这确实是构造群" $G "的分类类型的一种方式.")
   (H3 "习题")
   ((Ex "19.1")
    "考虑一个配备了结合的二元运算" (Ty $mu (&-> $X (@ (&-> $X $X)))) "的集合" $X
    ", 并假设"
    (Enum "i"
          (Li "类型" $X "是有居留元的 (inhabited), 即" (&norm $X) "成立.")
          (Li "对每个" (Ty (&cm $x $y) $X) ", 映射" (Mu $x $blank) "和" (Mu $blank $y)
              "都是等价."))
    "证明" $X "是群.")
   ((Ex "19.2")
    "设" (Ty $f (Hom $G $H)) "是一个群同态. 证明" $f "保持单位元和逆元, 即证明"
    (MB (Lines (&= (app $f $e_G) $e_H)
               (: (&= (app $f $x^-1) (Inv (app $f $x))) "."))))
   ((Ex "19.3")
    "考虑一个群" $G ". 证明函数"
    (MB (Ty $mu_G (&-> $G (@ (&simeq $G $G)))))
    "是单射的群同态.")
   ((Ex "19.4")
    "设" $X "是一个集合. 证明映射"
    (MB (Ty $equiv-eq (&-> (@ (&= $X $X)) (@ (&simeq $X $X)))))
    "是群同构.")
   ((Ex "19.5")
    "考虑一个群" $G ". 证明由" (&\|-> $h (app $h (_ $1 $ZZ))) "给出的映射"
    (MB (&-> (appl $Group $ZZ $G) $G))
    "是等价. 换言之, 群" $ZZ "满足" (B "单个生成元上的自由群") "的泛性质.")
   ((Ex "19.6")
    "对于有单位元的半群之间的所有半群同构都保持单位元这一事实, "
    "分别给出一个直接的证明和一个使用泛等公理的证明. 由此推出同构的幺半群相等.")
   ((Ex "19.7")
    "考虑一个Abel群" $A ", 并设" (&:= $D_A (&+ $A $A)) "是一个集合, 它配备了"
    (&:= $1 (app $inl $0)) ", 二元运算" (Ty (&cdot $blank $blank) (&-> $D_A (@ (&-> $D_A $D_A))))
    "以及一元运算" (Ty (Inv (@ $blank)) (&-> $D_A $D_A)) ", 其中二元运算定义为"
    (MB (Tab "right center left"
             (list (&cdot (app $inl $x) (app $inl $y)) $:= (app $inl (&+ $x $y)))
             (list (&cdot (app $inl $x) (app $inr $y)) $:= (app $inr (&+ (&- $x) $y)))
             (list (&cdot (app $inr $x) (app $inl $y)) $:= (app $inr (&+ $x $y)))
             (list (&cdot (app $inr $x) (app $inr $y)) $:= (app $inl (&+ (&- $x) $y)))))
    "一元运算定义为"
    (MB (Tab "right center left"
             (list (Inv (app $inl $x)) $:= (app $inl (&- $x)))
             (list (Inv (app $inr $x)) $:= (: (app $inr $x) "."))))
    "证明配备了这些运算的"
    $D_A "是群. 群" $D_A "被称为" $A "上的" (B "广义二面体群") ". (通常的)"
    (B "二面体群") (_ $D $k) "定义为" (&:= (_ $D $k) (_ $D (&/ $ZZ $k))) ".")
   ((Ex "19.8")
    "回忆" $Universe "中的群" $G "的一个" (B "子群") "由一个子类型"
    (MB (Ty $P (&-> $G $Prop_U)))
    "组成, 使得" $P "包含单位元, 并且对群运算和取逆封闭."
    (Enum "a"
          (Li "考虑一个命题" $P ", 并设" $N_P "是由"
              (MB (&:= (app $N_P $x) (&disj (@ (&= $x $0)) $P)))
              "给出的" $Z/2 "的子类型. 证明" $N_P "是" $Z/2 "的子群.")
          (Li "证明映射" (&\|-> $P $N_P) "是一个嵌入"
              (MB (&@-> $Prop_U (app (_ $Subgroup $Universe) $Z/2)) "."))))
   ((Ex "19.9")
    "回忆群" $G "的一个" (B "正规子群") $H "是" $G "的一个子群, 使得对每个" (Ty $y $H)
    "和" (Ty $x $G) ", " (&i* $x $y $x^-1) "都在" $H "中. 证明" $Universe "中" $G
    "的正规子群的类型等价于类型"
    (MB (Sigma (Ty $H $Group_U) (Sigma (Ty $f (Hom $G $H)) (app $is-surj $f))) "."))
   ((Ex "19.10")
    "对于任意类型" $A ", 我们把" $A "上的" (B "交换二元运算") "的类型定义为"
    (MB (&-> (pare (Sigma (Ty $X $BS_2) (^ $A $X))) $A) ".")
    "如果" $A "是集合, 证明由" (&\|-> $h (Lam $x (Lam $y (appl $h $Fin_2 (tu0 $x $y)))))
    "给出的映射"
    (MB (&-> (pare (&-> (pare (Sigma (Ty $X $BS_2) (^ $A $X))) $A))
             (pare (Sigma (Ty $f (&-> $A (@ (&-> $A $A))))
                          (Pi (Ty (&cm $x $y) $A) (&= (appl $f $x $y) (appl $f $y $x)))))))
    "是等价. 换言之, 证明每个交换运算" (Ty $f (&-> $A (@ (&-> $A $A))))
    "都沿着映射" (&\|-> $f (tu0 $Fin_2 $f)) "唯一地延拓, 如图"
    (CD 340 125
        `((a . ,(N 90 25 (^ $A $Fin_2) #:w 40))
          (b . ,(N 90 100 (Sigma (Ty $X $BS_2) (^ $A $X)) #:w 90 #:h 34))
          (c . ,(N 280 100 (: $A ".") #:w 20)))
        (E 'a 'b (sm (&\|-> $f (tu0 $Fin_2 $f))) #:side 1 #:d 45)
        (E 'a 'c (sm $mu))
        (E 'b 'c #f #:dashed? #t))
    "所示. 用二元运算的集合" (&-> $A (@ (&-> $A $A))) "上的具体" $Z/2
    "-作用的不动点, 对这一事实给出一个非形式的解释.")
   ((Ex "19.11")
    "考虑一个交换幺半群" $M ". 定义一个运算"
    (MB (Pi (Ty $X $FF) (&-> (^ $M $X) $M)))
    "它把(二元的)幺半群运算延拓到" $M "中元素的有限无序" $n "-元组上.")
   ((Ex "19.12")
    "证明3-元素群的类型等价于2-元素类型的类型.")
   ((Ex "19.13")
    "证明对于" (&<= $n $8) ", 所有" $n "阶群的类型中的连通分支的个数如下:"
    (CTable #:attr* '((cellspacing "0"))
            (order-row #t "阶:" "1" "2" "3" "4" "5" "6" "7" "8")
            (order-row #f "群的个数:" "1" "1" "1" "2" "1" "2" "1" "5")))
   ((Ex "19.14")
    "考虑宇宙" $Universe "的一个子类型"
    (MB (Ty $P (&-> $Universe (_ $Prop:sf $V:script))))
    "如果" (app $P $A) "成立, 我们就说类型" (Ty $A $Universe) "是一个"
    (B (Span $P "-类型")) "; 如果映射" (Ty $f (&-> $A $B)) "的纤维都是" $P
    "-类型, 我们就说它是一个" (B (Span $P "-映射")) "; 如果" $A "的相等类型都是" $P
    "-类型, 我们就说" $A "是" (B (Span $P "-分离的")) "."
    (P "现在考虑一个配备了元素" (Ty $a $A) "的连通类型" (Ty $A $Universe)
      ", 并考虑一个以" (Ty $x $A) "为指标的类型族" (Ty (app $B $x) $Universe)
      ". 证明以下各条等价:"
      (Enum "i"
            (Li "每个映射族"
                (MB (Ty $f (Pi (Ty $x $A) (&-> (@ (&= $a $x)) (app $B $x)))))
                "都是" $P "-映射族.")
            (Li "全空间"
                (MB (Sigma (Ty $x $A) (app $B $x)))
                "是" $P "-分离的."))
      "对于熟悉" $k "-连通性概念的读者: 推出每个"
      (Ty $f (Pi (Ty $x $A) (&-> (@ (&= $a $x)) (app $B $x))))
      "都是" $k "-连通映射族, 当且仅当" (Sigma (Ty $x $A) (app $B $x)) "是"
      (@ (&+ $k $1)) "-连通类型."))
   ((Ex "19.15")
    "考虑宇宙" $Universe "中的一个群" $G "和一个带点的连通1-类型" $B ". 类比于"
    (Ref "e-18.2.3") ", 证明以下各条等价:"
    (Enum "i"
          (Li "带点的连通1-类型" $B "配备了一个群同态"
              (MB (Ty $phi (&-> $G (Om $B))))
              "并且对于每个配备了群同态" (Ty $psi (&-> $G (Om $C))) "的带点连通1-类型"
              $C ", 都有唯一的带点映射" (Ty $f (&->* $B $C))
              ", 它配备了一个同伦, 见证了三角形"
              (CD 260 115
                  `((a . ,(N 130 22 $G #:w 30))
                    (b . ,(N 60 95 (Om $B) #:w 40))
                    (c . ,(N 200 95 (Om $C) #:w 40)))
                  (E 'a 'b (sm $phi) #:side 1)
                  (E 'a 'c (sm $psi))
                  (E 'b 'c (sm (Om $f)) #:side 1))
              "交换.")
          (Li "带点的连通1-类型" $B "配备了一个群同构"
              (MB (Ty $phi (&cong $G (Om $B))) "."))
          (Li "存在一个嵌入" (Ty $i (&@-> $B $GSet_U)) ", 使得三角形"
              (CD 260 115
                  `((a . ,(N 60 22 $unit #:w 30))
                    (b . ,(N 200 22 $B #:w 30))
                    (c . ,(N 130 95 $GSet_U #:w 60)))
                  (E 'a 'b #f)
                  (E 'a 'c (sm (_ $Pr:sf $G)) #:side 1)
                  (E 'b 'c (sm $i)))
              "交换, 其中" (_ $Pr:sf $G) "是" (B (Span "主" $G "-集合"))
              ", 即" $G "从左边作用在它自身上.")))
   ((Ex "19.16")
    "考虑一个群" $G "和一个配备了群同构"
    (MB (Ty $phi (&cong $G (Om $B))))
    "的带点连通1-类型" $B "."
    (Enum "a"
          (Li "证明把具体" $G "-集合送到抽象" $G "-集合的映射"
              (MB (Ty (_ $ev:sf $ast) (&-> (@ (&-> $B $Set_U))
                                          (Sigma (Ty $X $Set_U) (Hom $G (Aut $X))))))
              "是等价, 它定义为"
              (MB (&:= (app (_ $ev:sf $ast) $X)
                       (tu0 (app $X $ast) (&\|-> $g (app (_ $trp $X) (app $phi $g))))) ".")
              "在本练习的其余部分中, 我们把" (appl (_ $trp $X) (app $phi $g) $x) "写成"
              (&i* $g $x) ".")
          (Li "证明" $X "的具体不动点的类型" (&:= $X_G (Pi (Ty $u $BG) (app $X $u)))
              "等价于抽象" $G "-集合" (app (_ $ev:sf $ast) $X) "的" (B "不动点") "的类型"
              (MB (: (Sigma (Ty $x (app $X $ast)) (&= (&i* $g $x) $x)) ".")))
          (Li "证明" $X "的轨道的类型" $X/G "是连通的, 当且仅当抽象" $G "-集合"
              (app (_ $ev:sf $ast) $X) "在如下意义上是传递的:"
              (MB (: (_ $forall (@ (Ty $x (app $X $ast)))) (app $is-surj (&\|-> $g (&i* $g $x))))))
          (Li "证明" $X "的轨道的类型" $X/G "是集合, 当且仅当抽象" $G "-集合"
              (app (_ $ev:sf $ast) $X) "在如下意义上是自由的:"
              (MB (: (_ $forall (@ (Ty $x (app $X $ast)))) (app $is-inj (&\|-> $g (&i* $g $x))) ".")))
          (Li "证明抽象" $G "-挠子的类型等价于全空间可缩的族" (Ty $X (&-> $B $Set_U))
              "的类型.")))
   ((Ex "19.17")
    "(Buchholtz) 考虑一个群" $G ", 它的分类类型" $BG "配备了群同构"
    (MB (Ty $phi (&cong $G (Om $BG))) ".")
    "定义" $G "的" (B "具体子群") "的" $G "-类型"
    (Ty (app (_ $Concrete-Subgroup $Universe) $G) (&-> $BG $Universe)) "为"
    (MB (&:= (appl (_ $Concrete-Subgroup $Universe) $G $u)
             (Sigma (Ty $X (&-> $BG $Set_U))
                    (Sigma (Ty $x (app $X $u)) (app $is-conn $X/G)))) ".")
    (Enum "a"
          (Li "构造一个等价"
              (MB (&simeq (appl (_ $Concrete-Subgroup $Universe) $G $ast)
                          (app (_ $Subgroup $Universe) $G)) "."))
          (Li "证明" $G "通过共轭作用在" (appl (_ $Concrete-Subgroup $Universe) $G $ast)
              "上, 即证明对任意" (Ty $g $G) ", 我们有交换方块"
              (CD 600 130
                  `((a . ,(N 140 25 (appl (_ $Concrete-Subgroup $Universe) $G $ast) #:w 190))
                    (b . ,(N 460 25 (appl (_ $Concrete-Subgroup $Universe) $G $ast) #:w 190))
                    (c . ,(N 140 105 (app (_ $Subgroup $Universe) $G) #:w 110))
                    (d . ,(N 460 105 (app (_ $Subgroup $Universe) $G) #:w 110)))
                  (E 'a 'b (sm $g))
                  (E 'a 'c (sm $simeq) #:side 1)
                  (E 'b 'd (sm $simeq))
                  (E 'c 'd (sm (&\|-> $H (: $lc0 (&\| (&i* $g $h (Inv $g)) (&in $h $H)) $rc0)))
                     #:side 1 #:lw 160)))
          (Li "推出群" $G "的正规子群的类型等价于" (B "具体正规子群") "的类型"
              (MB (Pi (Ty $u $BG) (appl (_ $Concrete-Subgroup $Universe) $G $u)) "."))
          (Li "证明群" $G "的正规子群的类型也等价于类型"
              (MB (Sigma (Ty (: $B $H) (_ $Concrete-Group $Universe))
                         (Sigma (Ty $f (&->* $BG (: $B $H))) (app $is-conn $f)))))))
   ))
