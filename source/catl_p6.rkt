#lang racket
(provide catl_p6)
(require SMathML "catl_defs.rkt")
;prop-categories: Prop_C(X), Cℓ(Th), Kℓ, Cpo
(define $Kl (: $K:script (Mi "&ell;")))
(define $Cpo (: $C:script (It "po")))
(define $Cl (: $C:script (Mi "&ell;")))
(define $ClTh (app $Cl $Th))
(define (PropOf C X) (app (_ $Prop C) X))
(define (PropC X) (PropOf $Cc X))
;pullback f^*, π_1^*, ...
(define $ast (Mo "*" #:attr* '((lspace "0") (rspace "0"))))
(define (St f) (^ f $ast))
(define $pi_1^* (_^ $pi $1 $ast))
(define $pi_2^* (_^ $pi $2 $ast))
;the adjoints ⋀_{I,X}, ⋁_{I,X}
(define $bigwedge (Mo "&bigwedge;" #:attr* '((largeop "false"))))
(define $bigvee (Mo "&bigvee;" #:attr* '((largeop "false"))))
(define (All_ . s*) (_ $bigwedge (apply &cm s*)))
(define (Ex_ . s*) (_ $bigvee (apply &cm s*)))
;lattice operations
(define $Bot (Mi "&perp;"))
(define (Top_ X) (_ $top X))
(define (Bot_ X) (_ $Bot X))
;formulas: φ & ψ, ∀_σ(φ), ∃_σ(φ), (M =_σ M′)
(define $amp (Mo "&amp;"))
(define-infix*
  (&amp $amp))
(define (Fa s phi) (app (_ $forall s) phi))
(define (Ex s phi) (app (_ $exists s) phi))
(define (FaB s x phi) (: (_ $forall s) (par0 x) (par0 phi)))
(define (ExB s x phi) (: (_ $exists s) (par0 x) (par0 phi)))
(define (EqS s M M^) (par0 (: M (_ $= s) M^)))
(define (EqS0 s M M^) (: M (_ $= s) M^))
;sequents Φ ⊢ ψ [Γ]
(define (Seq Phi psi [G #f])
  (if G (split1 (&entailL Phi psi) G) (&entailL Phi psi)))
;equality properties Eq_X
(define $Eq (It "Eq"))
(define (Eq_ X) (_ $Eq X))
;= in rule names, without operator spacing
(define $=:n (Mo "=" #:attr* '((lspace "0") (rspace "0"))))
;rule names such as (∀-Intr), (=-Adj), (Weaken)
(define (RN sym name)
  (par0 (: (if sym (: sym (Mtext "-")) $) (It name))))
(define (NRule name . j*)
  (: (apply &rule (if (null? (cdr j*)) (cons $ j*) j*)) (Txt " ") name))
;bi-directional rules with a double line
(define (DRule name prem concl)
  (: (Mtable #:attr* '((rowspacing "0.2em"))
             (Mtr (Mtd prem))
             (Mtr (Mtd #:attr* '((style "border-top: 3px double; padding-top: 0.2em"))
                       concl)))
     (split1 $ name)))
(define $x_1^^ (Pr $x_1))
(define $x_n^^ (Pr $x_n))
(define $A^^ (Pr $A))
(define $f^^ (Pr $f))
(define $phi^^ (Pr $phi))
(define $x^^ (Pr $x))
(define $epsi (Mi "&epsiv;"))
(define $omega^+ (^ $omega (Mo "+")))
(define $~Th (_ (Mo "&sim;") $Th))
;the context [x : σ]
(define $x:s (Lst (Of $x $sigma)))
(define fig-bc
  (CD 220 150
      `((X . ,(N 50 25 $X))
        (W . ,(N 170 25 $W))
        (Y . ,(N 50 125 $Y))
        (Z . ,(N 170 125 $Z)))
      (E 'X 'W $h) (E 'X 'Y $f #:side 1) (E 'W 'Z $k) (E 'Y 'Z $g #:side 1)))
(define fig-bc2
  (CD 580 150
      `((IX . ,(N 60 25 (&c* $I $X)))
        (X1 . ,(N 200 25 $X))
        (IY . ,(N 60 125 (&c* $I $Y)))
        (Y1 . ,(N 200 125 $Y))
        (X2 . ,(N 320 25 $X))
        (XY . ,(N 490 25 (&c* $X $Y)))
        (Y2 . ,(N 320 125 $Y))
        (YY . ,(N 490 125 (: (&c* $Y $Y) "."))))
      (E 'IX 'X1 $pi_1) (E 'IX 'IY (&c* (Id $I) $f) #:side 1 #:lw 120) (E 'X1 'Y1 $f)
      (E 'IY 'Y1 $pi_1 #:side 1)
      (E 'X2 'XY (tupa0 (Id $X) $f)) (E 'X2 'Y2 $f #:side 1)
      (E 'XY 'YY (&c* $f (Id $Y)) #:lw 120 #:d 30)
      (E 'Y2 'YY (_ Δ $Y) #:side 1)))
(define catl_p6
  (list
   (H3. "量化" #:id "sec-5.5")
   (P "形成量化公式的规则是"
      (MB (split8 (Rule (PropCtx (app $phi $x) $x:s) (split1 (Fa $sigma $phi) $prop))
                  (Rule (PropCtx (app $phi $x) $x:s) (split1 (Ex $sigma $phi) $prop)))
          "."))
   (P "引入和消去量词的通常的自然演绎规则在" (Ref "fig-5")
      "中给出. 在" (Ref "fig-2") "的结构规则的意义下, 这些自然演绎规则与由"
      (Ref "fig-6") "的双向规则给出的" (Q "伴随") "表述是可以相互推导的. "
      "应当注意, 由于在" (EqRef "5.2") "之后提到的良构性条件是相继式定义的一部分, "
      "这些规则中隐含了一些附带条件. 因此在" (RN $forall "Intr") "或"
      (RN $forall "Adj") "中, " $x "不在" Φ "中自由出现; 而在" (RN $exists "Elim")
      "或" (RN $exists "Adj") "中, 它不在" (&cm Φ Φ^ $theta) "中自由出现. "
      "{译注: 原文此处把第一条规则写作" (RN $forall "Intro") ", 而" (Ref "fig-5")
      "中它的名字是" (RN $forall "Intr") ".} ")
   ((Figure* #:id "fig-5")
    "用于量词的自然演绎规则"
    (MB (Tab #:attr* '((columnspacing "3em") (rowspacing "1.5em")) "center"
             (list (NRule (RN $forall "Intr")
                          (Seq Φ (app $psi $x) $x:s)
                          (Seq Φ (Fa $sigma $psi)))
                   (NRule (RN $forall "Elim")
                          (split2 (Seq Φ (Fa $sigma $psi)) (Of $M $sigma))
                          (Seq Φ (app $psi $M))))
             (list (NRule (RN $exists "Intr")
                          (Seq Φ (app $psi $M))
                          (Seq Φ (Ex $sigma $psi)))
                   (NRule (RN $exists "Elim")
                          (split2 (Seq Φ (Ex $sigma $psi))
                                  (Seq (&cm Φ^ (app $psi $x)) $theta $x:s))
                          (Seq (&cm Φ Φ^) $theta))))))
   ((Figure* #:id "fig-6")
    "用于量词的" (Q "伴随") "规则"
    (MB (Tab #:attr* '((rowspacing "1.5em")) "center"
             (list (DRule (RN $forall "Adj")
                          (Seq Φ (app $psi $x) $x:s)
                          (Seq Φ (Fa $sigma $psi))))
             (list (DRule (RN $exists "Adj")
                          (Seq (&cm Φ (app $psi $x)) $theta $x:s)
                          (Seq (&cm Φ (Ex $sigma $psi)) $theta))))))
   (P "要可靠地解释量词, 一个有有限交的prop-范畴" $Cc
      "需要什么样的结构呢? 显然我们需要函数"
      (MB (Of (&cm (All_ $I $X) (Ex_ $I $X)) (&--> (PropC (&c* $I $X)) (PropC $I))))
      "以便定义"
      (MB (Calc #:rel $def=
                (list (Sem (Fa $sigma $phi) (Lst Γ))
                      (app (All_ (Sem Γ) (Sem $sigma)) (Sem (app $phi $x) (Lst Γ (Of $x $sigma)))))
                (list (Sem (Ex $sigma $phi) (Lst Γ))
                      (: (app (Ex_ (Sem Γ) (Sem $sigma)) (Sem (app $phi $x) (Lst Γ (Of $x $sigma))))
                         ".")))))
   (P "为了保持结构规则" (RN #f "Weaken") "和" (RN #f "Subst")
      "的可靠性, 我们必须要求这些运算在" $I "上是自然的, 即对于任意的"
      (Arr $f $I^ $I) ", 我们要求"
      (EqRows
       (list "5.6" (&= (app (St $f) (: (All_ $I $X) $A))
                       (app (All_ $I^ $X) (: (St (@ (&c* $f (Id $X)))) $A))))
       (list "5.7" (: (&= (app (St $f) (: (Ex_ $I $X) $A))
                          (app (Ex_ $I^ $X) (: (St (@ (&c* $f (Id $X)))) $A)))
                      "."))))
   (P "给定" (Ref "e-5.2.6") "中弱化的语义, 为了" (RN $forall "Adj") "的可靠性, 我们需要"
      (EqL "5.8" (split4 (&<= $A (app (All_ $I $X) $B)) $hArr (&<= (app $pi_1^* $A) $B)))
      "对于所有" (&in $A (PropC $I)) "和" (&in $B (PropC (&c* $I $X)))
      "成立. 换言之, " (All_ $I $X) "提供了单调函数"
      (MB (: (Arr $pi_1^* (PropC $I) (PropC (&c* $I $X))) "."))
      "的右伴随. 注意, 这一要求唯一地确定了函数" (All_ $I $X)
      ", 并且特别地蕴涵了它是一个单调函数.")
   (P "给定" (Ref "sec-5.3") "中相继式的满足关系的定义, 为了" (RN $exists "Adj")
      "的可靠性, 我们需要"
      (MB (split4 (&<= (&conj $A (app (Ex_ $I $X) $B)) $C) $hArr
                  (&<= (&conj (app $pi_1^* $A) $B) (app $pi_1^* $C))))
      "对于所有" (&in (&cm $A $C) (PropC $I)) "和" (&in $B (PropC (&c* $I $X)))
      "成立. 我们可以把这一要求拆成两个: 首先, " (Ex_ $I $X) "提供了" $pi_1^*
      "的左伴随; 其次, 这个左伴随满足一个关于交的" (Q "稳定性") "条件:"
      (EqRows
       (list "5.9" (split4 (&<= (app (Ex_ $I $X) $B) $C) $hArr (&<= $B (app $pi_1^* $C))))
       (list "5.10" (: (split4 (&conj $A (app (Ex_ $I $X) $B)) $=
                               (app (Ex_ $I $X) (&conj (app $pi_1^* $A) $B)))
                       "."))))
   ((Definition #:id "e-5.5.1")
    "令" $Cc "是一个有有限交的prop-范畴. 我们说" $Cc (Em "有全称量化")
    ", 如果对于" $Cc "中的每个积投影" (Arr $pi_1 (&c* $I $X) $I) ", 拉回函数"
    $pi_1^* "都有右伴随" (All_ $I $X) " " (EqRef "5.8")
    ", 并且这些右伴随在" $I "上是自然的 " (EqRef "5.6")
    ". {译注: 原文此处把积投影写作" (Arr $pi_1 (&c* $I $X) $X)
    ", 并在右伴随后面引用(5.6); 根据上下文, 应分别为" (Arr $pi_1 (&c* $I $X) $I)
    "和" (EqRef "5.8") ".} ")
   (P "我们说" $Cc (Em "有存在量化") ", 如果每个" $pi_1^* "都有左伴随"
      (Ex_ $I $X) " " (EqRef "5.9") ", 并且这些左伴随既在" $I "上是自然的 "
      (EqRef "5.7") ", 又满足稳定性条件" (EqRef "5.10") ".")
   (P "因此我们已经证明了, "
      (Em "如果" $Cc "是一个有有限交以及全称和存在量化的prop-范畴, 那么" $Cc
          "中的一个结构所满足的相继式在" (Ref "fig-5") "的量词规则下是封闭的."))
   ((Remark #:id "e-5.5.2")
    "条件" (EqRef "5.6") "和" (EqRef "5.7") "是Lawvere [1969] 所称的"
    (Q "Beck-Chevalley条件") "的实例: 见" (Ref "e-5.6.6") ". 条件" (EqRef "5.10")
    "被他称为" (Q "Frobenius互反律") ". 它有点类似于" (Ref "sec-3.1")
    "中为了可靠地解释无交并类型所需要的余积的稳定性条件. "
    "正如我们在那里注意到指数对象的存在使得余积的稳定性自动成立, "
    "这里的情况是, 如果" $Cc "有Heyting蕴涵 (见" (Ref "e-5.4.1") "), 那么条件"
    (EqRef "5.10") "自动成立.")
   ((Example #:id "e-5.5.3")
    (Ref "e-5.2.2") "的prop-范畴" $Set "的所有拉回运算都有伴随, 特别是沿投影的拉回也有. "
    "具体来说, 对于" (&sube $A (&c* $I $X)) ", 我们有"
    (MB (Calc
         (list (app (All_ $I $X) $A)
               (setI (&in $i $I) (: $forall (&in $x $X) $. (&in (tu0 $i $x) $A))))
         (list (app (Ex_ $I $X) $A)
               (: (setI (&in $i $I) (: $exists (&in $x $X) $. (&in (tu0 $i $x) $A))) "."))))
    "很容易看出这些伴随在" $I "上是自然的, 并且由于" $Set
    "有Heyting (实际上是Boolean) 蕴涵, 如上所述, Frobenius互反律条件" (EqRef "5.10")
    "自动成立.")
   (P "因此" $Set "既有全称量化也有存在量化. 给定上面关于伴随的公式, 显然, "
      (Ref "e-5.4.4") "中关于" $Set
      "中的范畴语义与通常的Tarski式公式语义相重合的评论, 在有量化公式的情况下仍然成立.")
   ((Example #:id "e-5.5.4")
    (Ref "e-5.2.4") "的prop-范畴" $Kl "也有全称和存在量化. "
    "{译注: 原文此处写作" (Q "Example 5.2.2") ", 但" $Kl "是在例子5.2.4中定义的.} "
    "给定" (&in $A (PropOf $Kl (&c* $I $X))) ", 假设" $A "由函数"
    (Arr $p (&c* $I $X) (app $P $NN)) "表示. 那么" (app (All_ $I $X) $A) "和"
    (app (Ex_ $I $X) $A) "可以分别由函数"
    (MB (Arr (&cm (app (_ $alpha (&cm $I $X)) $p) (app (_ $epsi (&cm $I $X)) $p))
             $I (app $P $NN)))
    "表示, 其定义为"
    (MB (split4 (&= (app (app (_ $alpha (&cm $I $X)) $p) $i)
                    (: (__ $Cap (&in $x $X)) (appl $p $i $x)))
                (Txt "以及")
                (: (&= (app (app (_ $epsi (&cm $I $X)) $p) $i)
                       (: (__ $Cup (&in $x $X)) (appl $p $i $x)))
                   ".")))
    "一些关于部分递归函数的计算表明, 这些公式确实给出了所需的伴随, 并且它们在" $I
    "上是自然的. 由于我们在" (Ref "e-5.4.6") "中注意到" $Kl
    "有Heyting蕴涵, Frobenius互反律条件" (EqRef "5.10") "自动成立.")
   ((Example #:id "e-5.5.5")
    (Ref "e-5.2.3") "的prop-范畴" $Cpo
    "有沿投影的拉回的自然的右伴随: 它们恰如" $Set "的情况一样由公式(5.11)给出, "
    "因为当" $A "是包含性子集时, 这也是一个包含性子集. " $Cpo
    "也有沿投影的拉回的左伴随: " (app (Ex_ $I $X) $A) "由" $I "中包含集合"
    (setI (&in $i $I) (: $exists (&in $x $X) $. (&in (tu0 $i $x) $A)))
    "的最小包含性子集给出 (即所有包含该集合的包含性子集的交). "
    "然而, 这些左伴随并不满足Beck-Chevalley条件" (EqRef "5.7")
    ". 因为如果这个条件成立的话, 那么对于任意" (&in $i $I) ", 我们可以取" $I^
    "为一个单元素的" $omega "-cpo, " (Arr $f $I^ $I) "为把" $I^ "的唯一元素映射到"
    $i "的函数, 应用这一条件, 就得出" (&in $i (app (Ex_ $I $X) $A))
    "当且仅当对于某个" (&in $x $X) "有" (&in (tu0 $i $x) $A)
    ". 换言之, 当" $A "是包含性子集时, (5.11)中的集合就已经是包含性的了. "
    "但一般情况下绝非如此. (例如, 考虑" $I "是后继序数" $omega^+ ", " $X
    "是有相同元素集的离散" $omega "-cpo的情形. 那么"
    (&= $A (setI (tu0 $m $n) (&<= $m $n))) "是" (&c* $I $X)
    "的包含性子集, 但(5.11)是" $omega ", 它不是" $omega^+ "的包含性子集.) "
    "{译注: 本例中的(5.11)指的应当是" (Ref "e-5.5.3")
    "中的公式; 原文编号为" (EqRef "5.11") "的是下一节中等式公式的解释, 与此处无关.} ")
   (P "因此prop-范畴" $Cpo "有全称量化, 但没有存在量化.")
   (H3. "等词" #:id "sec-5.6")
   (P "我们已经看到, 命题联结词和量词的范畴语义借助各种范畴伴随刻画了这些逻辑运算. "
      "在本节中我们表明, 在一阶逻辑的范围内, 等词谓词也是如此. "
      "(正如范畴逻辑的许多内容一样, 这一观察源自Lawvere [1970].) 等式公式的形成规则是"
      (MB (Rule (split2 (Of $M $sigma) (Of $M^ $sigma)) (split1 (EqS $sigma $M $M^) $prop)) "."))
   ((Figure* #:id "fig-7")
    "用于等词的自然演绎规则"
    (MB (Tab #:attr* '((rowspacing "1.5em")) "center"
             (list (NRule (RN $=:n "Intr")
                          (Of $M $sigma)
                          (Seq Φ (EqS $sigma $M $M))))
             (list (NRule (RN $=:n "Elim")
                          (split2 (Seq Φ (EqS $sigma $M $M^)) (Seq Φ^ (appl $psi $x $x) $x:s))
                          (Seq (&cm Φ Φ^) (appl $psi $M $M^)))))))
   ((Figure* #:id "fig-8")
    "用于等词的" (Q "伴随") "规则"
    (MB (DRule (RN $=:n "Adj")
               (Seq Φ (appl $psi $x $x) $x:s)
               (Seq (&cm Φ (EqS $sigma $x $x^^)) (appl $psi $x $x^^)
                    (Lst (Of $x $sigma) (Of $x^^ $sigma))))))
   (P "引入和消去这类公式的自然演绎规则在" (Ref "fig-7")
      "中给出 (参见 [Nordström et al., 1990, Section 8.1]). "
      "等词的通常性质, 例如自反性, 对称性和传递性, 都可以从这些规则推导出来. "
      "不难看出, 在" (Ref "fig-2") "的结构规则的意义下, 这些自然演绎规则与由"
      (Ref "fig-8") "的双向规则给出的" (Q "伴随") "表述是可以相互推导的.")
   (P "假设" $Cc "是一个有有限交的prop-范畴. 为了在解释等式公式的同时遵守" (Ref "fig-2")
      "的结构规则" (RN #f "Weaken") "和" (RN #f "Subst") ", 对于每个" $Cc "-对象" $X
      ", 我们需要一个" $Cc "-性质"
      (MB (&in (Eq_ $X) (PropC (&c* $X $X))))
      "以便定义"
      (EqL "5.11" (: (&def= (Sem (EqS $sigma $M $M^) (Lst Γ))
                            (app (St (tupa0 (Sem $M (Lst Γ)) (Sem $M^ (Lst Γ))))
                                 (Eq_ (Sem $sigma))))
                     ".")))
   (P "给定" (Ref "sec-5.3") "中相继式的满足关系的定义, 为了" (RN $=:n "Adj")
      "的可靠性, 我们需要"
      (EqL "5.12" (split4 (&<= $A (app (St (@ (&c* (Id $I) (_ Δ $X)))) $B))
                          $hArr
                          (&<= (&conj (app (St (@ (&c* (Id $I) $pi_1))) $A)
                                       (app $pi_2^* (Eq_ $X)))
                               $B)))
      "对于所有" $Cc "-对象" (&cm $I $X) "以及所有" $Cc "-性质"
      (&in $A (PropC (&c* $I $X))) "和" (&in $B (PropC (&c* $I (@ (&c* $X $X)))))
      "成立. 这里" (_ Δ $X) "是对角态射" (Arr (tupa0 (Id $X) (Id $X)) $X (&c* $X $X))
      ", 而" $pi_1 "和" $pi_2 "是积投影" (&--> (&c* $X $X) $X) "以及"
      (&--> (&c* $I (@ (&c* $X $X))) (&c* $X $X)) ".")
   (P "条件" (EqRef "5.12") "是说, 对于每个" (&in $A (PropC (&c* $I $X)))
      ", " (St (@ (&c* (Id $I) (_ Δ $X)))) "的左伴随在" $A "处的值存在, 并且等于"
      (&conj (app (St (@ (&c* (Id $I) $pi_1))) $A) (app $pi_2^* (Eq_ $X)))
      ". 特别地, 取" $I "为" $Cc "中的终对象, 并取" (&= $A (Top_ (&c* $I $X)))
      ", 我们得到, " (Eq_ $X) "是" (St (_ Δ $X)) "的左伴随在顶元素"
      (&in (Top_ $X) (PropC $X)) "处的值, 即"
      (EqL "5.13" (split4 (&<= (Top_ $X) (app (St (_ Δ $X)) $B)) $hArr (&<= (Eq_ $X) $B)))
      "对于所有" (&in $B (PropC (&c* $X $X))) "成立. 注意, " $Cc "-性质" (Eq_ $X)
      "是由这一要求唯一确定的.")
   ((Definition #:id "e-5.6.1")
    "令" $Cc "是一个有有限交的prop-范畴. 我们说" $Cc (Em "有等词")
    ", 如果对于每个" $Cc "对象" $X ", " (St (_ Δ $X)) "的左伴随在顶元素"
    (&in (Top_ $X) (PropC $X)) "处的值" (Eq_ $X) "存在, 并且满足" (EqRef "5.12") ".")
   (P "因此我们已经证明了, "
      (Em "如果" $Cc "是一个有有限交和等词的prop-范畴, 那么" $Cc
          "中的一个结构所满足的相继式在" (Ref "fig-7") "的等词规则下是封闭的."))
   ((Remark #:id "e-5.6.2")
    "事实上, 当" $Cc "也有Heyting蕴涵和全称量化时, 只要存在满足" (EqRef "5.13")
    "的" (Eq_ $X) ", 性质" (EqRef "5.12")
    "就自动成立. 这一观察对应于如下事实: 在有蕴涵和全称量化的情况下, 规则"
    (RN $=:n "Adj") "与一条更简单的, 不带" (Q "参数") "的规则是可以相互推导的:"
    (MB (Rule (Seq $empty (appl $psi $x $x) $x:s)
              (Seq (EqS $sigma $x $x^^) (appl $psi $x $x^^) (Lst (Of $x $sigma) (Of $x^^ $sigma))))
        "."))
   ((Example #:id "e-5.6.3")
    (Ref "e-5.2.2") "的prop-范畴" $Set "有等词. 由于我们在前面几节中已经看到" $Set
    "有蕴涵和全称量化, 根据" (Ref "e-5.6.2") ", 只需建立" (St (_ Δ $X)) "的左伴随在"
    (Top_ $X) "处的存在性即可. 而对此, 显然我们可以取" (&sube (Eq_ $X) (&c* $X $X))
    "为恒等关系" (setI (tu0 $x $x) (&in $x $X)) "."
    (P "类似地, 对于" (Ref "e-5.2.4") "的prop-范畴" $Kl
       ", 由于它有蕴涵和全称量化, 要看出它也有等词, 我们只需验证" (EqRef "5.13")
       ". 这可以通过取" (Eq_ $X) "为由函数" (Arr (_ $delta $X) (&c* $X $X) (app $P $NN))
       "表示的" $Kl "-性质来完成, 其中" (_ $delta $X) "定义为"
       (MB (&def= (appl (_ $delta $X) $x $x^^)
                  (Choice0 ($NN (Txt "若 " (&= $x $x^^)))
                           ($empty (: (Txt "若 " (&!= $x $x^^)) ".")))))))
   ((Example #:id "e-5.6.4")
    "我们在" (Ref "e-5.4.5") "中看到, prop-范畴" $Cpo
    "没有Heyting蕴涵. 因此在这种情况下, 条件" (EqRef "5.12") "不一定由特殊情形"
    (EqRef "5.13") "蕴涵. 尽管如此, 我们可以取每个" (Eq_ $X) "为" $omega "-cpo "
    (&c* $X $X) "的包含性子集" (setI (tu0 $x $x) (&in $x $X)) ", 从而满足"
    (EqRef "5.12") ". 因此" $Cpo "确实有等词.")
   ((Example #:id "e-5.6.5")
    "令" $Cc "是一个有有限极限的范畴, 如同" (Ref "e-5.2.5")
    "那样做成一个(有有限交的)prop-范畴. 那么" $Cc "有等词, 其中" (Eq_ $X) "是"
    (&c* $X $X) "的由对角单态射" (&= (_ Δ $X) (tupa0 (Id $X) (Id $X)))
    "表示的子对象. 注意, 在这种情况下, 定义" (EqRef "5.11")
    "蕴涵了等式公式的解释" (Sem (EqS $sigma $M $M^) (Lst Γ)) "是" (Sem Γ) "的由"
    $Cc "-态射对"
    (MB (: (Of (&cm (Sem $M (Lst Γ)) (Sem $M^ (Lst Γ))) (&--> (Sem Γ) (Sem $sigma))) "."))
    "的等化子表示的子对象.")
   ((Remark #:id "e-5.6.6")
    (B "[广义量词] ")
    "假设" $Cc "是一个有有限交, Heyting蕴涵以及全称和存在量化的prop-范畴. "
    "那么不仅伴随" (&cm (All_ $I $X) (Ex_ $I $X)) "存在, 而且事实上对于任意的" $Cc
    "态射" (Arr $f $X $Y) ", 单调函数" (Arr (St $f) (PropC $Y) (PropC $X))
    "都既有左伴随又有右伴随, 它们将分别记作" (Ex_ $f) "和" (All_ $f)
    ". 实际上, 对于" (&in $A (PropC $X)) ", 我们可以定义"
    (MB (Calc
         (list (app (Ex_ $f) $A)
               (app (Ex_ $X $Y) (&conj (app (St (@ (&c* $f (Id $Y)))) (Eq_ $Y))
                                        (app $pi_1^* $A))))
         (list (app (All_ $f) $A)
               (: (app (All_ $X $Y) (&-> (app (St (@ (&c* $f (Id $Y)))) (Eq_ $Y))
                                         (app $pi_1^* $A)))
                  "."))))
    "{译注: 原文此处写作" (Q "for " (&in $B (app (_ $Prop $Cc) $Y))) ", 而这两个定义作用于"
    (&in $A (PropC $X)) ".} "
    (P "如果我们在prop-范畴" $Cc "的一个合适的" (Em "内语言")
       "中工作, 就更容易看出这些表达式的含义, 并证明它们具有所需的伴随性质. "
       "这样一个内语言的签名与" (Ref "sec-2.3") "中讨论的签名类似, 但是对于每个"
       $Cc "-性质" (&in $R (PropC (&c* $X_1 $..c $X_n))) " (对于每个" $Cc "-对象的元组"
       (&cm $X_1 $..h $X_n) "), 都增加了关系符号" (&sube $R (&c* $X_1 $..c $X_n))
       ". 利用" $Cc "中对于这个签名的显然的结构, 我们可以借助该签名上公式的解释来描述" $Cc
       "-性质; 并且可以通过在谓词演算中证明相继式, 再诉诸我们已经建立的可靠性结果, 来建立这些"
       $Cc "-性质之间的关系.")
    (P "从这个角度看, " (Ex_ $f) "和" (All_ $f) "是一些公式的解释, 这些公式是"
       (Em "伴随于代换的广义量词") ":"
       (MB (Calc
            (list (app (Ex_ $f) $A)
                  (Sem (ExB $sigma $x (&amp (EqS0 $Y (app $f $x) $y) (app $A $x)))))
            (list (app (All_ $f) $A)
                  (: (Sem (FaB $sigma $x (&=> (EqS0 $Y (app $f $x) $y) (app $A $x)))) ".")))))
    (P "伴随性质"
       (MB (split4 (&<= (app (Ex_ $f) $A) $B) $hArr (&<= $A (app (St $f) $B))))
       (MB (split4 (&<= $B (app (All_ $f) $A)) $hArr (&<= (app (St $f) $B) $A)))
       "可以从如下事实推出: 下面的双向规则可以从" (&cm $amp $=> $exists $forall $=)
       "的自然演绎规则推导出来:"
       (MB (Tab #:attr* '((rowspacing "1.5em")) "center"
                (list (DRule $
                             (Seq (ExB $sigma $x (&amp (EqS0 $Y (app $f $x) $y) (app $A $x)))
                                  (app $B $y) (Lst (Of $y $Y)))
                             (Seq (app $A $x) (app $B (app $f $x)) (Lst (Of $x $X)))))
                (list (DRule (Txt ".")
                             (Seq (app $B $y)
                                  (FaB $sigma $x (&=> (EqS0 $Y (app $f $x) $y) (app $A $x)))
                                  (Lst (Of $y $Y)))
                             (Seq (app $B (app $f $x)) (app $A $x) (Lst (Of $x $X))))))))
    (P "我们要求伴随" (: (Ex_ $I $X) (par0 (: $= (_ $bigvee $pi_1)))) "和"
       (: (All_ $I $X) (par0 (: $= (_ $bigwedge $pi_1))))
       "在" $I "上是自然的, 是为了正确地模拟量化与代换之间的相互作用. 更一般地, 伴随"
       (Ex_ $f) "和" (All_ $f)
       "享有一些稳定性性质, 反映了广义量词与对其参数的代换之间的相互作用. "
       "这些稳定性条件都是Lawvere [1969] 所称的Beck-Chevalley条件的实例. 一般地, 如果"
       fig-bc
       "是" $Cc "中的一个交换方块, 那么当"
       (&= (: (St $g) (Ex_ $k)) (: (Ex_ $f) (St $h)))
       "时, 我们说拉回函数的左伴随对于上面的方块满足" (Em "Beck-Chevalley条件") ". 注意, "
       (&= (: (St $h) (St $k)) (: (St $f) (St $g))) " (因为" (&= (: $k $h) (: $g $f))
       "), " (&<= (Id $W) (: (St $k) (Ex_ $k))) " (因为" (Ex_ $k) "左伴随于" (St $k)
       "), 以及" (&<= (: (Ex_ $f) (St $f)) (Id $Y)) " (因为" (Ex_ $f) "左伴随于"
       (St $f) "); 所以"
       (MB (: (&<= (: (Ex_ $f) (St $h)) (: (Ex_ $f) (St $h) (St $k) (Ex_ $k)))
              $= (: (Ex_ $f) (St $f) (St $g) (Ex_ $k))
              $<= (: (St $g) (Ex_ $k))
              "."))
       "所以Beck-Chevalley条件相当于要求另一个不等式: "
       (&<= (: (St $g) (Ex_ $k)) (: (Ex_ $f) (St $h))) ". 对偶地, "
       (&<= (: (St $g) (All_ $k)) (: (All_ $f) (St $h)))
       "自动成立, 而如果反方向的不等式成立, 从而"
       (&= (: (St $g) (All_ $k)) (: (All_ $f) (St $h)))
       ", 我们就说右伴随对于上面的方块满足Beck-Chevalley条件. 用这些术语来说, "
       "在一个有有限交, Heyting蕴涵和量化的prop-范畴中, "
       "拉回运算的左伴随和右伴随对于某些交换方块满足Beck-Chevalley条件, "
       "这些方块 (由于" $Cc "中的有限积) 是拉回方块. 它们是如下形式的方块:"
       fig-bc2
       "如果" $Cc "的底层范畴有所有拉回, 那么显然, 要确保拉回函数的伴随满足这些稳定性条件, "
       "一个充分条件是Beck-Chevalley条件对所有拉回方块成立. "
       "(而且事实上, 这对左伴随成立当且仅当它对右伴随成立.) 对于"
       (Ref "e-5.2.2") "和" (Ref "e-5.2.4") "的prop-范畴" $Set "和" $Kl
       ", 情况正是如此."))
   ((Remark #:id "e-5.6.7")
    "我们在这里描述的谓词逻辑版本有一点不寻常, 因为它既有等式判断 ("
    (EqCtx $M $M^ $sigma (Lst Γ)) ") 又有等式公式 (" (EqS $sigma $M $M^)
    "), 后者作为相继式判断 (" (Seq Φ $psi (Lst Γ)) ") 的组成部分出现. 利用"
    (Ref "fig-2") "中的规则" (RN #f "Subst") "和" (Ref "fig-7") "中的规则"
    (RN $=:n "Intr") ", 我们可以推导出如下连接这两种形式的等式的规则:"
    (MB (Rule (Of (&= $M $M^) $sigma) (Seq $empty (EqS $sigma $M $M^))) ".")
    "然而, 要让这条规则的逆在一个有等词的prop-范畴中被满足, 就必须满足如下条件: "
    "对于任意一对平行的" $Cc "-态射" (Arr (&cm $f $f^^) $I $X) ", 如果"
    (&= (Top_ $I) (app (St (tupa0 $f $f^^)) (Eq_ $X))) ", 那么" (&= $f $f^^)
    ". 这个条件对于本节给出的例子成立, 但一般并不成立. (例如, 考虑一个" (Q "退化")
    "的prop-范畴, 其底层范畴是集合和函数的范畴, "
    "而其在每个集合上的性质的偏序集都是平凡的单元素偏序集.)")
   (H3. "完全性" #:id "sec-5.7")
   (P "令" $Th "是一个理论, 其相继式公理可以牵涉命题联结词, 量词和等词. "
      "这样一个理论的定理是那些可以用" (Ref "fig-2") ", " (Ref "fig-3") ", "
      (Ref "fig-5") "和" (Ref "fig-7") "中的规则, 连同" (Ref "sec-2.1")
      "中给出的等式逻辑规则, 从公理推导出来的判断.")
   (P "给定一个有有限交, 有限并, Heyting蕴涵, 量化和等词的prop-范畴" $Cc ", " $Th
      "在" $Cc "中的一个范畴模型由该理论的签名的一个结构构成, "
      "并且该理论的每条公理都被这个结构满足. "
      "范畴语义的可靠性蕴涵了该理论的每个定理也被这样的模型满足. 反过来, 范畴语义是"
      (Em "完全的") ", 意思是说, 一个给定理论的签名上的判断如果被该理论在有有限交, "
      "有限并, Heyting蕴涵, 量化和等词的prop-范畴中的所有模型满足, 那么它就是一个定理.")
   (P "这种完全性是一个更强的结果的简单推论: 给定" $Th ", 存在一个" (Q "分类")
      "prop-范畴" $ClTh ", 它包含一个" (Q "泛型")
      "模型" $G ", 特别地, 这是一个满足一个相继式 (或一个等式) 当且仅当它是" $Th
      "的定理的结构. 这个分类prop-范畴可以通过扩展" (Ref "sec-4") "中讨论的"
      (Q "项模型") "构造得到. prop-范畴" $ClTh "的底层范畴恰如" (Ref "sec-4.2")
      "那样构造: 它的对象是上下文" Γ "的" $alpha "等价类, 它的态射是上下文态射在" $Th
      "中可证相等之下的等价类.")
   (P "然后对于每个对象" Γ ", 我们如下定义" Γ "的" $ClTh "-性质的偏序集. 它的底层集合是商"
      (MB (&def= (PropOf $ClTh Γ) (: (setI $phi (PropCtx $phi (Lst Γ))) $sl $~Th)))
      "其中等价关系" (: $phi $~Th $phi^^) "成立当且仅当" (Seq $phi $phi^^ (Lst Γ))
      "和" (Seq $phi^^ $phi (Lst Γ)) "都是" $Th "的定理. " (PropOf $ClTh Γ)
      "上的偏序是由" $Th "-可证的蕴涵诱导的: " (&<= $A $A^^)
      "成立当且仅当对于某些 (实际上是任意) 分别代表等价类" $A "和" $A^^ "的公式"
      $phi "和" $phi^^ ", " (Seq $phi $phi^^ (Lst Γ)) "是" $Th "的定理.")
   (P "为了完成prop-范畴结构的定义 (参见" (Ref "e-5.2.1") "), 我们必须定义把一个"
      $ClTh "-性质沿一个态射拉回的作用. 这是由在公式中用项代换变量的运算诱导的. 给定"
      (&in $A (PropOf $ClTh Γ)) "和" (Arr $gamma Γ^ Γ) ", 其中"
      (MB (Calc
           (list $A (Lst $phi))
           (list Γ (Lst (Of $x_1 $sigma_1) $..h (Of $x_n $sigma_n)))
           (list $gamma (Lst $M_1 $..h $M_n))))
      "那么"
      (MB (: (&def= (: (St $gamma) $A)
                    (Lst (: $phi (bra0 (&cm (: $M_1 $sl $x_1) $..h (: $M_n $sl $x_n))))))
             "."))
      (Ref "e-5.2.1") "中" (St (@ $-)) "的单调性和函子性很容易验证 (利用" (Ref "sec-4.2")
      "中给出的" $ClTh "中恒等和复合的定义).")
   ((Proposition #:id "e-5.7.1")
    "分类prop-范畴" $ClTh "有有限交, 有限并, Heyting蕴涵, 全称和存在量化, 以及等词.")
   ((proof)
    "命题运算由相应的逻辑联结词诱导. 因此对于任意对象" Γ "以及" Γ "的" $ClTh "-性质"
    (&= $A (Lst $phi)) "和" (&= $A^^ (Lst $phi^^)) ", 我们有:"
    (MB (Calc
         (list (&conj $A $A^^) (Lst (&amp $phi $phi^^)))
         (list (&disj $A $A^^) (Lst (&disj $phi $phi^^)))
         (list (&-> $A $A^^) (Lst (&=> $phi $phi^^)))
         (list (Top_ Γ) (Lst (It "true")))
         (list (Bot_ Γ) (: (Lst (It "false")) "."))))
    "类似地, 量化由公式上相应的运算诱导. 因此如果"
    (&in (&= $A (Lst $phi)) (PropOf $ClTh (&c* Δ Γ))) ", 从而" (PropCtx $phi (Lst Δ Γ))
    ", 那么"
    (MB (&= (app (All_ Δ Γ) $A)
            (Lst (: (app (_ $forall $sigma_1) $x_1) $..c (app (_ $forall $sigma_n) $x_n) $phi))))
    "这里不妨设" (&= Γ (Lst (Of $x_1 $sigma_1) $..h (Of $x_n $sigma_n))) "."
    (P "最后, 对于每个对象" (&= Γ (Lst (Of $x_1 $sigma_1) $..h (Of $x_n $sigma_n)))
       ", 等词性质" (&in (Eq_ Γ) (app $Prop (&c* Γ Γ^))) "可以由公式"
       (MB (: (EqS $sigma_1 $x_1 $x_1^^) $amp $..c $amp (EqS $sigma_n $x_n $x_n^^)))
       "表示, 其中变量" (&cm $x_1^^ $..h $x_n^^) "选取得与" (&cm $x_1 $..h $x_n)
       " (以及彼此) 都不同."))
   (P "现在转向" $Th "在" $ClTh "中的" (Em "泛型模型") " " $G
      ", 它的底层结构对于" $Th "的类型和函数符号如同" (Ref "sec-4.2")
      "那样定义, 而对于关系符号" (&sube $R (&cm $sigma_1 $..h $sigma_n)) "则定义为"
      (MB (: (&def= (: $G (Sem $R))
                    (&in (Lst (appl $R $x_1 $..h $x_n))
                         (PropOf $ClTh (Lst (Of $x_1 $sigma_1) $..h (Of $x_n $sigma_n)))))
             "."))
      "推广" (Ref "e-4.2.4") "中给出的" $G
      "在类型, 项和等式上的性质, 我们对于公式和相继式也有如下性质.")
   ((Lemma #:id "e-5.7.2")
    "结构" $G "具有如下性质."
    (Ol #:attr* '((type "i"))
        (Li "如果" (PropCtx $phi (Lst Γ)) ", 那么公式" $phi "在结构" $G "中的解释"
            (&in (: $G (Sem $phi (Lst Γ))) (PropOf $ClTh Γ)) "恰好就是由公式" $phi
            "代表的" $ClTh "-性质.")
        (Li (Seq Φ $psi (Lst Γ)) "是" $Th "的定理当且仅当"
            (MB (: (&<= (: (_ $bigwedge (&in $phi Φ)) $G (Sem $phi (Lst Γ)))
                        (: $G (Sem $psi (Lst Γ))))
                   "."))
            "换言之, " $G "满足一个相继式当且仅当它是" $Th "的定理. 特别地, " $G
            "满足" $Th "的公理, 因而是" $Th "的一个模型.")))
   ((Corollary #:id "e-5.7.3")
    (B "[完全性] ")
    "一个给定理论的签名上的判断如果被该理论在有有限交, 有限并, Heyting蕴涵, "
    "量化和等词的prop-范畴中的所有模型满足, 那么它就是一个定理.")
   (P "当" $Th "的模型限制在特定类别的prop-范畴中时, 更强形式的完全性也成立. 例如, "
      "直觉主义谓词逻辑的Kripke完全性定理 (见 [Dummett, 1977, Chp. 5]) "
      "可以用范畴论的语言转述为: " (Ref "e-5.2.5")
      "所给出的那类prop-范畴的全体是完全的, 只是其中的范畴" $Cc
      "被限制为某个偏序集上的集合值预层范畴.")
   ((Remark #:id "e-5.7.4")
    "一个谓词理论的分类prop-范畴" $ClTh "和泛型代数" $G "有一个泛性质, 类似于"
    (Ref "e-4.2.5") "中对代数理论给出的泛性质 (只不过是相对于一个合适的prop-范畴态射概念而言的). "
    "这一泛性质构成了谓词逻辑中的理论 (以及它们之间的翻译) 与具有合适结构的prop-范畴 "
    "(以及它们之间的态射) 之间的等价的基础" -- "参见" (Ref "sec-4.3") ".")))
