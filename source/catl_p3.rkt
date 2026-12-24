#lang racket
(provide catl_p3)
(require SMathML "catl_defs.rkt")
;term formers (sans-serif) and morphism names (italic)
(define-syntax-rule (define-sf-app* (id str) ...)
  (begin
    (define (id . x*) (apply appl (Sf str) x*))
    ...))
(define-sf-app*
  (Ap* "ap")
  (Fst "fst")
  (Snd "snd")
  (Pair "pair")
  (Cons "cons")
  (Listrec "listrec")
  (Listit "listit")
  (Val "val")
  (Let "let"))
(define (Nil s) (_ (Sf "nil") s))
(define (Lam s F) (app (_ $lambda s) F))
;binder notation (x)M, (x, z)M
(define (Bind x* M) (: (apply tu0 x*) M))
(define $unit (It "unit"))
(define (ListT s) (: s (It "list")))
;definitions by cases: rows (lhs rhs) or (#f rhs) for a continuation line
(define (DefTab . row*)
  (apply Tab #:attr* '((columnspacing "0.3em")) "right center left"
         (map (lambda (r) (if (car r) (list (car r) $def= (cadr r)) (list "" "" (cadr r)))) row*)))
(define (FT s) (: $T s))
(define $cur (It "cur"))
(define $ap (It "ap"))
(define $nil (It "nil"))
(define $cons (It "cons"))
(define $listrec (It "listrec"))
(define $lift (It "lift"))
(define (Cur I f) (app (_ $cur I) f))
(define (Lift I f) (app (_ $lift I) f))
(define (LR I f) (app (_ $listrec I) f))
(define $ap_XY (_ $ap (&cm $X $Y)))
(define $nil_X (_ $nil $X))
(define $cons_X (_ $cons $X))
(define $eta_X (_ $eta $X))
(define (LO X) (: $L X))
(define $LX (LO $X))
(define $X^^ (Pr2 $X))
(define $sigma^^ (Pr2 $sigma))
(define $I*X (&c* $I $X))
(define (Comp . x*) (apply &compose x*))
(define (Pa . x*) (apply tupa0 x*))
(define $<> (tupa0))
(define (Fn a b) (&-> a b))
;the context-free judgements M : σ and M = M′ : σ
(define (EqOf M M^ s) (Of (&= M M^) s))
(define (InCtx* M . item*) (: M (apply Lst item*)))
(define (Ctx3 s1 s2) (Lst (Of $x $sigma) (Of $l (ListT $sigma)) (Of $x^ s2)))
(define ctx-xlx (Ctx3 $sigma $sigma^))
(define (Fxlx) (appl $F $x $l $x^))
(define (Fxx) (appl $F $x $x^))
(define ctx-xx (Lst (Of $x $sigma) (Of $x^ $sigma^)))
(define ctx-l (Lst (Of $l (ListT $sigma))))
(define catl_p3
  (list
   (H3. "函数类型" #:id "sec-3.3")
   (P "既然类型" $sigma "被解释为" $Cc "的对象" (&= $X (Sem $sigma))
      ", 为了解释" (Em "函数类型") (Fn $sigma $sigma^) ", 我们需要一个对象上的二元运算"
      (&\|-> (&cm $X $X^) (Fn $X $X^)) ", 并如下定义:"
      (MB (&def= (Sem (Fn $sigma $sigma^)) (Fn (Sem $sigma) (Sem $sigma^)))))
   (P (I "引入. ") "函数类型的引入规则是:"
      (EqL "3.17" (: (Rule (InCtx (app $F $x) $tau (Lst (Of $x $sigma)))
                           (Of (Lam $sigma $F) (Fn $sigma $tau)))
                     (Mo "."))))
   (P "为了在有有限积的范畴" $Cc "中解释这条规则, 我们需要一个hom集上的如下形式的函数"
      (MB (Arr (_ $cur $I) (Hom $Cc $I*X $Y) (Hom $Cc $I (Fn $X $Y))))
      "以便定义"
      (MB (&def= (Sem (InCtx* (Lam $sigma $F) Γ))
                 (app (_ $cur (Sem Γ)) (Sem (InCtx* (app $F $x) Γ (Of $x $sigma))))) "."))
   (P "为了保持语义的基本性质, 即代换由复合来建模, 我们要求上述函数在" $I
      "上是自然的, 这意味着"
      (MB (&= (Cur $I^ (Comp $f (@ (&c* $g $id))))
              (Comp (Cur $I $f) $g)))
      "对于所有" (Arr $f $I*X $Y) "和" (Arr $g $I^ $I) "成立.")
   (P (I "消去. ") "我们将使用涉及应用的那条熟悉的消去规则, "
      "而不是从形成规则和引入规则系统地推导出来的那条规则, "
      "后者涉及带有高阶上下文的判断 (见 [Nordström " (Em "et al.") ", 1990, Section 7.2])."
      (EqL "3.18" (Rule (Of $M (Fn $sigma $tau)) (Of $N $sigma)
                        (Of (Ap* $M $N) $tau))))
   (P "为了解释这条规则, 我们需要一个hom集上的如下形式的函数"
      (MB (&--> (&c* (Hom $Cc $I (Fn $X $Y)) (Hom $Cc $I $X)) (Hom $Cc $I $Y)))
      "它在" $I "上是自然的 (以便尊重代换借助复合的语义). 这些函数在" $I
      "上的自然性蕴涵它们是由一个态射"
      (MB (Arr $ap_XY (&c* (@ (Fn $X $Y)) $X) $Y))
      "诱导的, 于是我们定义"
      (MB (&def= (Sem (InCtx* (Ap* $M $N) Γ))
                 (Comp (_ $ap (&cm (Sem $sigma) (Sem $tau)))
                       (Pa (Sem (InCtx* $M Γ)) (Sem (InCtx* $N Γ))))) ".")
      "{译注: 原文此处的下标写作" (&cm (Sem $sigma) (Sem $sigma^))
      ", 按规则" (EqRef "3.18") "中的类型" (Fn $sigma $tau) "应为"
      (&cm (Sem $sigma) (Sem $tau)) ".}")
   (P (I "等式. ") $beta "转换规则是"
      (EqL "3.19" (Rule (InCtx (app $F $x) $tau (Lst (Of $x $sigma))) (Of $N $sigma)
                        (EqOf (Ap* (Lam $sigma $F) $N) (app $F $N) $tau))))
   (P "我们所描述的" $Cc "中用于解释函数类型的结构对于这条规则是可靠的, 只要"
      (MB (&= (Comp $ap_XY (Pa (Cur $I $f) $n))
              (Comp $f (Pa $id $n))))
      "对于所有" (Arr $f $I*X $Y) "和" (Arr $n $I $X)
      "成立. 为此, 以下等式对于所有" (Arr $f $I*X $Y) "成立是充分的, 并且由于"
      $cur "的自然性, 也是必要的:"
      (EqL "3.20" (&= (Comp $ap_XY (@ (&c* (Cur $I $f) $id))) $f)))
   (P $eta "转换规则是"
      (EqL "3.21" (Rule (Of $M (Fn $sigma $tau))
                        (EqOf (Lam $sigma (Bind (list $x) (Ap* $M $x))) $M (Fn $sigma $tau)))))
   (P "语义对于这条规则是可靠的, 只要对于所有" (Arr $m $I (@ (Fn $X $Y)))
      (EqL "3.22" (: (&= (Cur $I (Comp $ap_XY (@ (&c* $m $id)))) $m) (Mo "."))))
   (P "事实上, " (_ $cur $-) "的自然性蕴涵这成立当且仅当对于每个" $X "和" $Y
      (MB (&= (Cur $I $ap_XY) (_ $id (Fn $X $Y))) "."))
   (P "现在, " (EqRef "3.20") "和" (EqRef "3.22") "恰好是在说, 由"
      (&\|-> $f (Comp $ap_XY (@ (&c* $f $id)))) "给出的自然变换"
      (MB (&--> (Hom $Cc (&c* $- $X) $Y) (Hom $Cc $- (Fn $X $Y))))
      "是一个双射, 其逆为" (_ $cur $-) ". 因此, 按照定义, " (Fn $X $Y) "是范畴" $Cc
      "中" $Y "以" $X "为指数的" (Em "指数对象") ", 求值态射为"
      (Arr $ap_XY (&c* (@ (Fn $X $Y)) $X) $Y)
      ". 回忆一下, 按照定义, 笛卡尔闭范畴拥有所有有限积和指数对象. 因此我们有: "
      (Em "只要" $Cc "是笛卡尔闭的, 满足" $beta "转换和" $eta "转换的函数类型就可以在" $Cc
          "中得到可靠的解释."))
   (H3. "归纳类型" #:id "sec-3.4")
   (P "在本节中, 我们考虑以初始代数对归纳定义的数据类型 (比如自然数, 列表和树) "
      "的范畴解释. 具体起见, 我们将专注于列表类型构造子" (&\|-> $sigma (ListT $sigma))
      "的情形.")
   (P "回忆一下, " (ListT $sigma) "的引入规则和相应的消去规则为:"
      (EqRows
       (list "3.23" (split8 (Rule (Of (Nil $sigma) (ListT $sigma)))
                            (Rule (Of $M $sigma) (Of $L (ListT $sigma))
                                  (Of (Cons $M $L) (ListT $sigma)))))
       (list "3.24" (Rule (InCtx (Fxlx) $sigma^ ctx-xlx)
                          (Of $L (ListT $sigma)) (Of $M^ $sigma^)
                          (Of (Listrec $F $L $M^) $sigma^)))))
   (P "通过一个但愿读者现在已逐渐熟悉的分析过程, 人们发现, "
      "为了解释这些新的句法, 有有限积的范畴" $Cc "上需要如下的结构."
      (Ul (Li "对于每个对象" $X ", 一个对象" $LX ", 配备有态射"
              (Arr $nil_X $1 $LX) "和" (Arr $cons_X (&c* $X $LX) $LX) ".")
          (Li "对于所有对象" (&cm $I $X $X^) ", 一个运算, 它把态射"
              (Arr $f (&c* $I $X $LX $X^) $X^) "送往态射"
              (Arr (LR $I $f) (&c* $I $LX $X^) $X^) ", 并且它在" $I
              "上是自然的 (从而对于所有" (Arr $g $I^ $I) ", "
              (&= (LR $I^ (Comp $f (@ (&c* $g $id $id $id))))
                  (Comp (LR $I $f) (@ (&c* $g $id $id))))
              ").")))
   (P "于是" (ListT $sigma) "及其相关的项在" $Cc "中的语义为:"
      (MB (DefTab
                (list (Sem (ListT $sigma)) (LO (Sem $sigma)))
                (list (Sem (InCtx* (Nil $sigma) Γ))
                      (Comp (_ $nil (Sem $sigma)) (_ $<> (LO (Sem $sigma)))))
                (list (Sem (InCtx* (Cons $M $L) Γ))
                      (Comp (_ $cons (Sem $sigma)) (Pa (Sem (InCtx* $M Γ)) (Sem (InCtx* $L Γ)))))
                (list (Sem (InCtx* (Listrec $F $L $M^) Γ))
                      (app (_ $listrec (Sem Γ))
                           (Sem (InCtx* (Fxlx)
                                        Γ (Of $x $sigma) (Of $l (ListT $sigma)) (Of $x^ $sigma^)))))
                (list #f (: (Comp $ (Pa $id (Sem (InCtx* $L Γ)) (Sem (InCtx* $M^ Γ)))) (Mo ".")))))
      "(在" (Nil $sigma) "的子句中, " (_ $<> (LO (Sem $sigma))) "表示从" (LO (Sem $sigma))
      "到终对象" $one "的唯一态射.) {译注: 按类型, 这里应为从" (Sem Γ) "到" $one "的唯一态射"
      (_ $<> (Sem Γ)) ".}")
   (P "现在考虑" (ListT $sigma) "通常的等式规则:"
      (EqRows
       (list "3.25" (Rule (InCtx (Fxlx) $sigma^ ctx-xlx) (Of $M^ $sigma^)
                          (EqOf (Listrec $F (Nil $sigma) $M^) $M^ $sigma^)))
       (list "3.26" (Rule (InCtx (Fxlx) $sigma^ ctx-xlx)
                          (Of $M $sigma) (Of $L (ListT $sigma)) (Of $M^ $sigma^)
                          (EqOf (Listrec $F (Cons $M $L) $M^)
                                (appl $F $M $L (Listrec $F $L $M^)) $sigma^)))))
   (P "为了让语义对于这两条规则是可靠的, 需要对于" $Cc "中的每个"
      (Arr $f (&c* $I $X $LX $X^) $X^)
      "{译注: 原文此处写作" $F ", 而下文写作" $f ", 今统一为" $f ".} 有"
      (EqL "3.27" (Of (&= (Comp (LR $I $f) (Pa $pi_1 (Comp $nil_X $<>) $pi_2)) $pi_2)
                      (&--> (&c* $I $X^) $X^)))
      (EqRows
       #:align "left"
       (list #f (&= (Comp (LR $I $f) (Pa $pi_1 (Comp $cons_X (Pa $pi_2 $pi_3)) $pi_4)) $))
       (list #f (Ind 2 (Comp $f (Pa $pi_1 $pi_2 $pi_3 (Comp (LR $I $f) (Pa $pi_1 $pi_3 $pi_4))))))
       (list "3.28" (Ind 2 (: $: (&--> (&c* $I $X $LX $X^) $X^))))))
   (P "我们可以更进一步, 坚持要求给定" $f "时, " (LR $I $f) "是满足" (EqRef "3.27") "和"
      (EqRef "3.28") "的" (Em "唯一") "态射. 在这种情况下, " $Cc "上的结构对于规则"
      (EqL "3.29"
           (: (Rule (Tab "center"
                         (list (split8 (InCtx (Fxlx) $sigma^ ctx-xlx)
                                       (split4 (Of $L (ListT $sigma)) (Of $M^ $sigma^))))
                         (list (split8 (InCtx (appl $G $l $x^) $sigma^ (Lst (Of $l (ListT $sigma)) (Of $x^ $sigma^)))
                                       (EqCtx (appl $G (Nil $sigma) $x^) $x^ $sigma^ (Lst (Of $x^ $sigma^)))))
                         (list (EqCtx (appl $G (Cons $x $l) $x^) (appl $F $x $l (appl $G $l $x^)) $sigma^ ctx-xlx)))
                    (EqOf (appl $G $L $M^) (Listrec $F $L $M^) $sigma^))
              (Mo ".")))
      "也是可靠的.")
   (P "有了" (EqRef "3.29") ", 并且在有积类型的情况下, 原始递归的模式变得可以与一个更简单的迭代模式"
      "相互定义, 后者由以下规则给出."
      (EqRows
       (list "3.30" (Rule (InCtx (Fxx) $sigma^ ctx-xx) (Of $M^ $sigma^)
                          (InCtx (Listit $F $M^ $l) $sigma^ ctx-l)))
       (list "3.31" (Rule (InCtx (Fxx) $sigma^ ctx-xx) (Of $M^ $sigma^)
                          (EqOf (Listit $F $M^ (Nil $sigma)) $M^ $sigma^)))
       (list "3.32" (Rule (InCtx (Fxx) $sigma^ ctx-xx) (Of $M^ $sigma^)
                          (EqCtx (Listit $F $M^ (Cons $x $l))
                                 (appl $F $x (Listit $F $M^ $l)) $sigma^
                                 (Lst (Of $x $sigma) (Of $l (ListT $sigma))))))
       (list "3.33"
             (: (Rule (Tab "center"
                           (list (split8 (InCtx (Fxx) $sigma^ ctx-xx) (Of $M^ $sigma^)))
                           (list (split8 (InCtx (app $G $l) $sigma^ ctx-l)
                                         (EqOf (app $G (Nil $sigma)) $M^ $sigma^)))
                           (list (InCtx (&= (app $G (Cons $x $l)) (appl $F $x (app $G $l))) $sigma^
                                        (Lst (Of $x $sigma) (Of $l (ListT $sigma))))))
                      (InCtx (&= (app $G $l) (Listit $F $M^ $l)) $sigma^ ctx-l))
                (Mo ".")))))
   (P "因为迭代显然是原始递归的特例, 而在反方向上, 我们可以定义"
      (MB (Lines
                (: (Listrec $F $L $M^) $def=)
                (Ind 2 (Fst (Listit (Bind (list $x $z)
                                            (Pair (appl $F $x (Snd $z) (Fst $z)) (Cons $x (Snd $z))))
                                      (Pair $M^ (Nil $sigma)) $L)))))
      "并用" (EqRef "3.31") ", " (EqRef "3.32") "和" (EqRef "3.33")
      "来证明它具有正确的性质. 为此, 我们还需要证明"
      (MB (&= (Snd (Listit (Bind (list $x $z)
                                 (Pair (appl $F $x (Snd $z) (Fst $z)) (Cons $x (Snd $z))))
                           (Pair $M^ (Nil $sigma)) $L))
              $L) ",")
      "而这需要唯一性性质" (EqRef "3.33") ". "
      "{译注: 原文这两处的迭代步骤写作"
      (Bind (list $x $z) (Pair (appl $F $x (Fst $z) (Snd $z)) (Snd $z)))
      ", 初值写作" (Pair (Nil $sigma) $M^)
      ". 这样定义的序对的第二个分量在迭代中从不改变, 无法满足所说的性质. "
      "这里给出一种改正: 保留外层的" (Sf "fst") "和引理中的" (Sf "snd") ", 让" (Fst $z) "记录递归的结果, "
      (Snd $z) "记录已经处理过的列表.}")
   (P "在" $Cc "中, 规则" (EqRef "3.30") "至" (EqRef "3.33")
      "对应于配备有态射" (Arr $nil_X $1 $LX) "和" (Arr $cons_X (&c* $X $LX) $LX)
      "的对象" $LX "的如下泛性质: "
      (Em "对于每一对态射" (Arr $f (&c* $I $X $X^) $X^) "和" (Arr $m^ $I $X^)
          ", 存在唯一的态射" (Arr $g (&c* $I $LX) $X^) "使得以下图表交换:")
      (CD 440 150
          `((tl . ,(N 140 25 (&c* $I $1) #:w 40)) (tr . ,(N 300 25 (&c* $I $LX) #:w 50))
            (bl . ,(N 140 125 $I #:w 20)) (br . ,(N 300 125 $X^ #:w 20)))
          (E 'tl 'tr (&c* (_ $id $I) $nil_X)) (E 'tl 'bl $pi_1 #:side 1)
          (E 'tr 'br $g) (E 'bl 'br $m^ #:side 1))
      (CD 560 150
          `((tl . ,(N 180 25 (&c* $I $X $LX) #:w 80)) (tr . ,(N 420 25 (&c* $I $LX) #:w 50))
            (bl . ,(N 180 125 (&c* $I $X $X^) #:w 80)) (br . ,(N 420 125 $X^ #:w 20)))
          (E 'tl 'tr (&c* (_ $id $I) $cons_X) #:lw 120)
          (E 'tl 'bl (Pa $pi_1 $pi_2 (Comp $g (Pa $pi_1 $pi_3))) #:side 1 #:lw 160)
          (E 'tr 'br $g) (E 'bl 'br $f #:side 1))
      "{译注: 原文第一个图的左下角写作" $1 ", 左边的箭头写作" $pi_2
      "; 由于" (Arr $m^ $I $X^) ", 这里改为" $I "和" $pi_1
      ". 原文第二个图上边的箭头写作" (&c* (_ $id $I*X) $cons_X) ", 应为"
      (&c* (_ $id $I) $cons_X) ".}")
   (P $g "的唯一性蕴涵把" $f "送往" $g "的运算在" $I "上是自然的" -- "因此没有必要把这一点"
      "作为单独的要求来陈述. 如果范畴" $Cc "是笛卡尔闭的, 那么还可以做进一步的简化: "
      "只要对于" (&= $I $1) "有上述泛性质, 就足以推出一般的情形. 如果" $Cc
      "还有二元余积, 那么我们可以把" $nil_X "和" $cons_X "合并成单个态射"
      (MB (&def= $i (Of (pare (Lines $nil_X $cons_X)) (&--> (app $T $LX) $LX))))
      "其中" (Arr $T $Cc $Cc) "是函子" (&+ $1 (@ (&c* $X $-))) ". "
      $nil_X "和" $cons_X "所享有的泛性质等价于" $i "的如下性质: "
      (Em "对于每个态射" (Arr $h (app $T $X^) $X^) ", 存在唯一的态射" (Arr $g $LX $X^)
          "使得" (&= (Comp $g $i) (Comp $h (app $T $g))))
      ". 换言之, " (tu0 $LX $i) "是函子" $T "的代数范畴中的始对象. (回忆一下, 一个"
      $T "-代数是" $Cc "的一个对象" $X^ ", 配备有一个" (Q "结构") "态射" (&--> (app $T $X^) $X^)
      "; 一个" $T "-代数态射是代数的底对象之间的一个" $Cc
      "中的态射, 它使得涉及结构态射的那个明显的方块交换.)")
   (P "像通常一样, 这一初始性性质在" $Cc "中在同构的意义下唯一地刻画了" $LX ", "
      $nil_X "和" $cons_X ". 此外, 初始代数的结构态射总是一个同构: 因此" $i "给出了"
      (&+ $1 (@ (&c* $X $LX))) "和" $LX "之间的同构. (" $i "的逆是从初始代数到"
      (tu0 (app $T $LX) (app $T $i)) "的唯一的" $T "-代数态射.)")
   (P "把" (ListT $sigma) "中的类型" $sigma "取为单元素类型" $unit
      ", 就得到了自然数的类型. 在范畴的一侧, 当" $X "是" $Cc "中的终对象" $1 "时, "
      (LO $1) "的上述泛性质就是Lawvere在定义范畴中的" (Em "自然数对象")
      "的概念时所给出的那个. 其他的归纳数据类型 (配备有满足唯一性条件的迭代子) "
      "可以通过要求" $Cc "对于" (Q "严格正") "函子" (Arr $T $Cc $Cc)
      "有初始代数而得到可靠的建模, 严格正函子即那些可以通过常函子, 积, 余积, "
      "以及以固定对象为指数的指数运算的组合来表达的函子.")
   ((Remark #:id "e-3.4.1")
    (B "[弱自然数对象] ")
    "没有唯一性规则" (EqRef "3.29") "或" (EqRef "3.33")
    ", 迭代的模式就比原始递归的模式更弱. (例如, 自然数上的前驱函数所期望的性质无法从一个迭代的定义推导出来"
    -- "见 [Girard, 1989, page 51].) 定义自然数对象" $N
    "这一概念的泛性质中相应的唯一性部分, 使得这个概念是条件等式的, 而不是等式的. "
    "如果去掉这一唯一性要求, 那么" $N "就称为" (Em "弱") "自然数对象. Lambek [1988] "
    "和Román [1989] 研究了弱自然数的代数理论的涉及Mal'cev运算的扩展, "
    "在这些扩展中迭代子的唯一性可以被推导出来.")
   (H3. "计算类型" #:id "sec-3.5")
   (P "Moggi [1991] 引入了一种新的程序设计语言指称语义方法, 它基于" (Em "强单子")
      "这一范畴概念和相应的" (Q "计算类型") "这一类型论概念. 作为对目前为止所发展的方法的"
      "进一步展示, 我们将给出Moggi的" (Q "计算" $lambda "演算")
      "在配备有一个强单子的有有限积的范畴中的语义.")
   (P "计算类型的句法如下. 我们给定一个一元类型构造子" (&\|-> $sigma (FT $sigma))
      ". 应该把" (FT $sigma) "看作类型为" $sigma "的元素的" (Q "计算")
      "的类型. 有两条构建计算类型的项的规则:"
      (EqRows
       (list "3.34" (Rule (Of $M $sigma) (Of (Val $M) (FT $sigma))))
       (list "3.35" (Rule (Of $E (FT $sigma)) (InCtx (app $F $x) (FT $sigma^) (Lst (Of $x $sigma)))
                          (Of (Let $E $F) (FT $sigma^)))))
      "(以及相关的同余规则" -- "参见" (Ref "e-3.0.3") ").")
   (P "直觉上, " (Val $M) "是被视为一个立即求值到自身的平凡计算的值" $M "; 而"
      (Let $E $F) "表示一个顺序的计算, 它首先尝试将" $E "求值到某个值" (Of $M $sigma)
      ", 然后再去求值" (app $F $M) ". 这些预期的含义引出了以下三条等式规则:"
      (EqRows
       (list "3.36" (Rule (Of $M $sigma) (InCtx (app $F $x) (FT $sigma^) (Lst (Of $x $sigma)))
                          (EqOf (Let (Val $M) $F) (app $F $M) (FT $sigma^))))
       (list "3.37" (Rule (Of $E (FT $sigma))
                          (EqOf (Let $E (Bind (list $x) (Val $x))) $E (FT $sigma))))
       (list "3.38" (: (Rule (Of $E (FT $sigma)) (InCtx (app $F $x) (FT $sigma^) (Lst (Of $x $sigma)))
                             (InCtx (app $G $x^) (FT $sigma^^) (Lst (Of $x^ $sigma^)))
                             (EqOf (Let (Let $E $F) $G)
                                   (Let $E (Bind (list $x) (Let (app $F $x) $G))) (FT $sigma^^)))
                       (Mo "."))))
      "{译注: 原文" (EqRef "3.37") "的结论写作" (Of (Let $E (Bind (list $x) (Val $x))) (FT $sigma))
      ", 漏掉了" (Mrow $= $E) ", 这里补上.}")
   (P "为了在有有限积的范畴" $Cc "中可靠地解释这一句法, 我们需要" $Cc "上的如下结构:"
      (Ul (Li "对于每个对象" $X ", 一个对象" (FT $X) ";")
          (Li "对于每个对象" $X ", 一个态射" (Arr $eta_X $X (FT $X)) ";")
          (Li "对于所有对象" (&cm $I $X $X^) ", 一个函数"
              (MB (Arr (_ $lift $I) (Hom $Cc $I*X (app $T $X^))
                       (Hom $Cc (&c* $I (FT $X)) (app $T $X^))))
              "它在" $I "上是自然的 (从而对于所有" (Arr $f $I*X (app $T $X^)) "和"
              (Arr $g $I^ $I) ", "
              (&= (Comp (Lift $I $f) (@ (&c* $g $id)))
                  (Lift $I^ (Comp $f (@ (&c* $g $id)))))
              "成立).")))
   (P "于是计算类型及其相关的项在" $Cc "中的语义是:"
      (MB (DefTab
                (list (Sem (FT $sigma)) (app $T (Sem $sigma)))
                (list (Sem (InCtx* (Val $M) Γ))
                      (Comp (_ $eta (Sem $sigma)) (Sem (InCtx* $M Γ))))
                (list (Sem (InCtx* (Let $E $F) Γ))
                      (Comp (app (_ $lift (Sem Γ)) (Sem (InCtx* (app $F $x) Γ (Of $x $sigma))))
                            (Pa $id (Sem (InCtx* $E Γ))))))))
   (P "满足规则" (EqRef "3.36") ", " (EqRef "3.37") "和" (EqRef "3.38") "要求" $eta_X "和"
      (_ $lift $I) "的如下等式性质对于所有" (Arr $f $I*X (app $T $X^)) "和"
      (Arr $g (&c* $I $X^) (app $T $X^^))
      "成立. (我们利用了" (_ $lift $I) "在" $I "上的自然性, 以最简单的形式来陈述它们.)"
      (MB (Calc
           (list (Comp (Lift $I $f) (@ (&c* $id $eta_X))) $f)
           (list (Lift $I (Comp $eta_X $pi_2)) (Of $pi_2 (&--> (&c* $I (FT $X)) (FT $X))))
           (list (Comp (Lift $I $g) (Pa $pi_1 (Lift $I $f)))
                 (Lift $I (Comp (Lift $I $g) (Pa $pi_1 $f))))))
      "{译注: 原文这里" $g "的类型写作" (&--> (&c* $I (app $T $X^)) (app $T $X^^))
      ", 前两个等式写作" (&= (Lift $I (Comp $f (Pa $id $eta_X))) $f) "和"
      (&= (Lift $I (Comp $eta_X $pi_1)) (Of $pi_1 (&--> $I*X $X)))
      ", 都不合类型, 这里按规则" (EqRef "3.36") ", " (EqRef "3.37") "和" (EqRef "3.38")
      "改正.}")
   (P "指定具有上述性质的结构" (tu0 $T $eta $lift) "事实上等价于指定范畴" $Cc
      "上的一个单子以及该单子的一个" (Q "张量强度")
      ": 更多细节请读者参阅 [Moggi, 1991] 及其中的参考文献. 注意, 与本章中考虑的其他范畴数据类型不同, "
      "对于给定的范畴" $Cc ", 强单子的结构不是在同构的意义下确定的" -- "在" $Cc
      "上可能有许多不同的强单子. (若干具有计算意义的例子见上述文献.)")
   ))
