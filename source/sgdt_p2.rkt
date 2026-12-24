#lang racket
(provide sgdt_p2)
(require SMathML "sgdt_defs.rkt")
(define $Tc $T:script)
(define $Wc $W:script)
(define $Th (Hat $T:script))
(define $Tcc (^ $T:script (Rm "c")))
(define $lambdab (Bar $lambda))
(define $states:it (It "states"))
(define $eval:it (It "eval"))
(define $fix:it (It "fix"))
(define $deref (Mo "!" #:attr* '((form "prefix") (lspace "0") (rspace "0"))))
(define (Deref t) (: $deref t))
(define $eval^ (&prime $eval))
(define $error (Rm "error"))
(define (Ap f . x*) (apply split2 f x*))
(define (Alt . x*)
  (apply split2 (add-between x* $\|)))
(define (Pair a b) (tu0 a b))
(define $ts (Pair $t $s))
(define (Sem* tau . arg*)
  ;⟦τ⟧φ applied to arguments
  (let loop ((x (: (Sem tau) $phi)) (a* arg*))
    (if (null? a*) x (loop (app x (car a*)) (cdr a*)))))
(define (SemE tau . arg*)
  ;⟦τ⟧∅ applied to arguments
  (let loop ((x (: (Sem tau) $empty)) (a* arg*))
    (if (null? a*) x (loop (app x (car a*)) (cdr a*)))))
(define (Upd phi a v) (: phi (bra0 (&\|-> a v))))
(define (App-w l w) (app (app $app (app $w l)) w))
(define $w1>=w (&>= $w_1 $w))
(define sgdt_p2
  (list
   (H2. "对步索引的应用" #:id "sec-3")
   (P "作为一个例子, 我们现在完全在" $Sc
      "的内部逻辑之中构造一个带有高阶存储和递归类型的编程语言的模型. "
      "我们想在这里说明两点. 第一, 尽管这个编程语言的表达力相当强, 这个内部模型看上去却"
      -- "几乎" -- "像一个朴素的集合论模型. 例外之处在于, "
      "守卫递归被用在少数几个精心挑选的地方, 例如定义递归类型的含义, "
      "在这些地方朴素的方法会失败. 第二, 从外部来看, 我们重新得到了一个标准的步索引模型. "
      "因此这个例子说明了, 树topos给出了步索引模型的简单的综合式描述.")
   (P (Ref "sec-3.1") "到" (Ref "sec-3.4") "中的所有定义和结果都是在" $Sc "的内部逻辑之中的. 在"
      (Ref "sec-3.5") "中我们考察这些结果在外部意味着什么.")
   (H3* "语言" #:id "sec-3.1")
   (P $Fmuref "的类型和项如下:"
      (MB (Tab "right center left"
               (list $tau $::= (Alt $1 (&c* $tau_1 $tau_2) (Mu $alpha $tau)
                                    (Forall $alpha $tau) $alpha (&-> $tau_1 $tau_2)
                                    (Ap $ref:sf $tau)))
               (list $t $::= (: (Alt $x $l (tu0) (tu0 $t_1 $t_2) (Ap $fst:sf $t) (Ap $snd:sf $t)
                                     (Ap $fold:sf $t) (Ap $unfold:sf $t))
                                $\|))
               (list "" "" (Alt (: Λ $alpha $dot $t) (: $t (bra0 $tau))
                                (: $lambdab $x $dot $t) (Ap $t_1 $t_2) (Ap $ref:sf $t)
                                (Deref $t) (&:= $t_1 $t_2)))))
      "(完整的项语言还包括和类型, 可以在附录A中找到.) 这里" $l
      "取遍位置常量, 它们被编码为自然数.")
   (P "更明确地说, 可能开放的类型和项的集合" $OType "和" $OTerm
      "是按照上面的文法归纳地定义的 (利用topos模拟了" $W "-类型这一点 " (Cites "28")
      "), 然后再对" $alpha "-等价取商.")
   (P "句法值的集合" $OValue "是" $OTerm "的一个归纳定义的子集:"
      (MB (&::= $v (Alt $x $l (tu0) (tu0 $v_1 $v_2) (Ap $fold:sf $v)
                        (: Λ $alpha $dot $t) (: $lambdab $x $dot $t)))))
   (P "令" $Term "和" $Value "分别是闭项和闭值的子集. 令" $Store
      "是从自然数到闭值的有限映射的集合; 它被编码为由自然数与闭值的序对组成的, "
      "不含重复数字的有限列表的集合. 最后, 令" (&= $Config (&c* $Term $Store)) ".")
   (P "类型判断的形式为" (&: (: Ξ $\| Γ $vdash $t) $tau) ", 其中" Ξ
      "是类型变量的上下文, " Γ "是项变量的上下文. 类型规则是标准的, 可以在附录A中找到. "
      "不过请注意, 这里没有位置变量的上下文, 也没有关于存储的类型判断: "
      "我们只需要对可以出现在程序中的项作类型检查.")
   (H3* "操作语义" #:id "sec-3.2")
   (P "我们假设格局上有一个标准的单步关系"
      (&: $step (app $Pc (&c* $Config $Config)))
      ", 它是按照通常用推理规则表示这种关系的方式归纳定义的 (例如参见 " (Cites "13")
      " 的在线附录). 为简单起见, 分配是确定性的: 在分配一个新的引用单元时, "
      "我们选取尚不在存储中的最小位置. 注意, 单步关系是在无类型的格局上定义的. "
      "出错的格局是" (Q "卡住的") ".")
   (P "到目前为止, 我们定义语言和操作语义的方式与在标准集合论中完全一样. "
      "接下来就是关键的区别了. 我们利用" (Ref "e-2.9") "来定义谓词"
      (&: $eval (app $Pc (&c* $Term $Store (app $Pc (&c* $Value $Store))))) ","
      (MB (Lines (appl $eval $t $s $Q)
                 (: $defiff (@ (&conj (&in $t $Value) (appl $Q $t $s))) $disj)
                 (Ind 1.6 (pare
                           (Lines (: $exist (&: $t_1 $Term) $cm (&: $s_1 $Store) $dot)
                                  (Ind 0.8 (&conj (appl $step $ts (Pair $t_1 $s_1))
                                                  (Lt (appl $eval $t_1 $s_1 $Q))))))))))
   (P "直觉上, 谓词" $Q "是一个后置条件, 而" (appl $eval $t $s $Q) "是Hoare逻辑意义下的一个"
      (Em "部分") "正确性规约, 其含义如下: (1) 格局" $ts
      "是安全的, 即它不会导致错误. (2) " (Em "如果") "格局" $ts "求值到某个序对"
      (Pair $v $s^) ", " (Em "那么") "在那个时间点上" (Pair $v $s^) "满足" $Q
      ". 我们将在下面的" (Ref "sec-3.5") "中论证这一直觉. " $later:id
      "的使用确保了这个谓词是良定义的; 实际上, 我们假定编程语言中的一个求值步骤恰好占用内部逻辑意义下的一个单位时间. "
      "正如我们将在下面看到的, 这种" (Q "时间性的") "语义在逻辑关系基本定理的证明中是必不可少的.")
   (P "注意守卫递归是如何被用来给出部分正确性的一个简单的, 余归纳风格的定义的. "
      "于是Löb规则可以方便地用来对这个定义进行推理. 例如, 这条规则可以非常容易地证明: 如果"
      $ts "是一个在" (appl $step $ts $ts) "成立的意义下归约到自身的格局, 那么对于任意的" $Q ", "
      (appl $eval $t $s $Q) "都成立. Löb规则也能证明下面的结果, 它们被用来证明下面的基本定理.")
   ((Proposition #:id "e-3.1")
    "令" (&in (&cm $Q $Q^) (app $Pc (&c* $Value $Store))) "满足" (&sube $Q $Q^)
    ". 那么对于所有的" $t "和" $s ", " (appl $eval $t $s $Q) "蕴涵" (appl $eval $t $s $Q^) ".")
   ((Proposition #:id "e-3.2")
    "对于所有的存储" $s ", 所有的项" $t ", 所有使得" (: $E (bra0 $t))
    "为闭的求值上下文" $E ", 以及所有的谓词" (&in $Q (app $Pc (&c* $Value $Store)))
    ", 我们有: " (appl $eval (: $E (bra0 $t)) $s $Q) "成立当且仅当"
    (appl $eval $t $s (: $lambda (Pair $v_1 $s_1) $dot (appl $eval (: $E (bra0 $v_1)) $s_1 $Q)))
    "成立.")
   (H3* "Kripke世界的定义" #:id "sec-3.3")
   (P "我们对类型的解释背后的主要思想与 " (Cites "5" "8") " 中的相同: 由于" $Fmuref
      "包括引用类型, 我们使用类型的Kripke模型, 其中一个语义类型被定义为由世界索引的句法值集合的族. "
      "一个世界是从位置到语义类型的映射. 这在语义类型" $Tc "和世界" $Wc
      "之间引入了一种循环, 它可以表达为一对domain方程: "
      (&= $Wc (&finarr $NN0 $Tc)) "和" (&= $Tc (&monarr $Wc (app $Pc $Value))) ".")
   (P "我们并不精确地求解上面所述的domain方程, 而是求解它的一个守卫变体. 更确切地说, 我们定义集合"
      (MB (&= $Th (Mu $X (Later (@ (&monarr (@ (&finarr $NN0 $X)) (app $Pc $Value)))))) "."))
   (P "这里" (&finarr $NN0 $X) "是集合" (sum (&: $A (app $Pfin $NN0)) (^ $X $A)) ", 其中"
      (&= (app $Pfin $NN0)
          (setI (&sub $A $NN0)
                (: $exist $m $forall (&in $n $A) $dot (&< $n $m))))
      ". 集合" (sum (&: $A (app $Pfin $NN0)) (^ $X $A)) "按图的包含关系排序, 而"
      $monarr "是单调函数的集合, 它被实现为函数空间上的一个子集类型.")
   (P "类型" $Th "的良定义性可以看作" (Ref "sec-4") "中的理论, 特别是"
      (Ref "e-4.10") "的一个推论. 另外, 也可以观察到相应的函子具有形式"
      (&= $F (&compose $Later:id $G)) ". 这里" $G
      "是强的, 因为它在态射上的作用可以在内部逻辑中被定义为一个项"
      (&-> (Exp $X $Y) (Exp (: $G $X) (: $G $Y))) ". 现在, 由于" $Later:id
      "是局部压缩的, " $F "也是. 因此根据" (Ref "e-2.14") ", " $F "有唯一的不动点" $Th
      ", 带有一个同构" (&: $i (&-> $Th (app $F $Th))) ". 我们定义"
      (MB (split16 (: (&= $Wc (&finarr $NN0 $Th)) $cm)
                   (: (&= $Tc (&monarr $Wc (app $Pc $Value))) $cm)))
      "以及" (&= $Tcc (&-> $Wc (app $Pc $Term))) ". 注意" $Th "同构于" (Later $Tc)
      ". 现在我们如下定义" (&: $app (&-> $Th $Tc)) "和" (&: $lam (&-> $Tc $Th))
      ". 首先, " $app "是同构" $i "与算子" (&: $d (&-> (Later $Tc) $Tc)) "的复合, 其中" $d "由"
      (MB (&= (app $d $f)
              (: $lambda $w $dot $lambda $v $dot
                 (app $succ (app (app $J (app (app $J $f) (Ap $next $w)))
                                 (Ap $next $v)))))
          ",")
      "给出, 其中" $J "是 (2.1) 中的映射, 而" (&: $succ (&-> (Later Ω) Ω)) "如"
      (Ref "sec-2.3") "中所定义. {译注: 原文写作" (Q "as defined on page 6")
      ", 即原文第6页的" (Ref "sec-2.3") ".} (这是把" $Later:id
      "的代数提升到函数空间的一种一般方法.) 这里需要验证" $d
      "是良定义的, 即它保持单调性. 其次, " (&: $lam (&-> $Tc $Th)) "定义为"
      (&= $lam (&compose (^ $i $-1) (_ $next $Tc))) ".")
   (P "定义" (&: $later:id (&-> $Tc $Tc)) "为" (&: $later:id (&-> Ω Ω))
      "的逐点扩展, 即对于" (&in $nu $Tc) ", " (&in $w $Wc) "和" (&in $v $Value) ", "
      (app (app (@ (Lt $nu)) $w) $v) "成立当且仅当" (Lt (@ (app (app $nu $w) $v))) "成立.")
   ((Lemma #:id "e-3.3")
    (&: (&= (&compose $app $lam) $later:id) (&-> $Tc $Tc)) ".")
   (H3* "类型的解释" #:id "sec-3.4")
   (P "令" $TVar "是类型变量的集合, 并且对于" (&in $tau $OType) ", 令"
      (&= (app $TEnv $tau)
          (setI (&in $phi (&finarr $TVar $Tc)) (&sube (app $FV $tau) (app $dom $phi))))
      ". 编程语言类型的解释是用归纳法定义的, 它是一个函数"
      (MB (&: (Sem (Mi "&middot;")) (prod (&in $tau $OType) (&-> (app $TEnv $tau) $Tc))) "."))
   (P "我们在这里给出定义的一些情形; 完整的定义可以在附录A.2中找到."
      (MB (Eqs
           (list (: (Sem $alpha) $phi) $= (app $phi $alpha))
           (list (: (Sem (&c* $tau_1 $tau_2)) $phi) $=
                 (: $lambda $w $dot
                    (setI (tu0 $v_1 $v_2)
                          (&conj (&in $v_1 (Sem* $tau_1 $w)) (&in $v_2 (Sem* $tau_2 $w))))))
           (list (: (Sem (Ap $ref:sf $tau)) $phi) $=
                 (: $lambda $w $dot
                    (setI $l (&conj (&in $l (app $dom $w))
                                    (: $forall $w1>=w $dot
                                       (&= (App-w $l $w_1)
                                           (app (Lt (@ (: (Sem $tau) $phi))) $w_1)))))))
           (list (: (Sem (Forall $alpha $tau)) $phi) $=
                 (: $lambda $w $dot
                    (setI (: Λ $alpha $dot $t)
                          (: $forall (&in $nu $Tc) $dot $forall $w1>=w $dot
                             (&in $t (app (app $comp (: (Sem $tau) (Upd $phi $alpha $nu))) $w_1))))))
           (list (: (Sem (Mu $alpha $tau)) $phi) $=
                 (app $fix:it
                      (: $lambda $nu $dot $lambda $w $dot
                         (setI (Ap $fold:sf $v)
                               (Lt (@ (&in $v (app (: (Sem $tau) (Upd $phi $alpha $nu)) $w))))))))
           (list (: (Sem (&-> $tau_1 $tau_2)) $phi) $=
                 (: $lambda $w $dot
                    (setI (: $lambdab $x $dot $t)
                          (: $forall $w1>=w $dot $forall (&in $v (Sem* $tau_1 $w_1)) $dot
                             (&in (: $t (bra0 (&/ $v $x)))
                                  (app (app $comp (: (Sem $tau_2) $phi)) $w_1)))))))))
   (P "这里运算" (&: $comp (&-> $Tc $Tcc)) "和" (&: $states:it (&-> $Wc (app $Pc $Store)))
      "由下式给出"
      (MB (Eqs
           (list (app (app $comp $nu) $w) $=
                 (curb
                  (: $t $\| $forall (&in $s (app $states:it $w)) $dot $eval:it
                     (pare
                      (Tab "left"
                           (list (: $t $cm $s $cm
                                    (: $lambda (Pair $v_1 $s_1) $dot $exist $w1>=w $dot)))
                           (list (Ind 2 (&conj (&in $v_1 (app $nu $w_1))
                                               (&in $s_1 (app $states:it $w_1))))))))))
           (list (app $states:it $w) $=
                 (curb
                  (: $s $\|
                     (Tab "left"
                          (list (: (&= (app $dom $s) (app $dom $w)) $conj))
                          (list (Ind 1 $forall (&in $l (app $dom $w)) $dot
                                     (&in (app $s $l) (App-w $l $w)))))))))))
   (P "注意, 这个定义几乎与尝试给出的朴素集合论定义一样简单, 只是显式地用了两次" $later:id
      ". 在" (Sem (Mu $alpha $tau)) "的定义中, " $later:id "的使用确保了不动点根据"
      (Ref "e-2.9") "是良定义的. 至于" (Sem (Ap $ref:sf $tau)) "的定义, 需要" $later:id
      "是因为在" (Ref "e-3.3") "中我们得到的是" $later:id
      "而不是恒等. 在这两种情况下, 直觉都是来自步索引的通常直觉: "
      "由于一个求值步骤要花一个单位时间, 只需某个公式稍后 (later) 成立即可.")
   ((Proposition #:id "e-3.4")
    (B "[基本定理]") " 如果" (&: (: $vdash $t) $tau) ", 那么对于所有的" (&in $w $Wc)
    ", 我们有" (&in $t (app (app $comp (SemE $tau)) $w)) ".")
   ((proof)
    "为了证明这一点, 首先按标准方式推广到开放类型和开放项, 然后证明语言的所有类型规则的语义对应物. "
    "见附录A.3. 为了说明" $later:id "的用法, 我们概述引用读取的情形: "
    (&: (: $vdash (Deref $t)) $tau) ". 这里本质性的证明义务是: "
    (&in $v (SemE (Ap $ref:sf $tau) $w)) "蕴涵" (&in (Deref $v) (app (app $comp (SemE $tau)) $w))
    ". 为了证明这一点, 我们展开" $comp "的定义. 设给定了" (&in $s (app $states:it $w))
    "; 我们必须证明"
    (MBN "3.1"
         (: (appl $eval:it (Deref $v) $s
                  (: $lambda (Pair $v_1 $s_1) $dot $exist $w1>=w $dot
                     (&conj (&in $v_1 (SemE $tau $w_1)) (&in $s_1 (app $states:it $w_1)))))
            "."))
    "根据假设" (&in $v (SemE (Ap $ref:sf $tau) $w)) ", 我们知道对于某个位置" $l "有"
    (&= $v $l) ", 使得" (&in $l (app $dom $w)) ", 并且对于所有的" $w1>=w "有"
    (&= (App-w $l $w_1) (app (Lt (@ (SemE $tau))) $w_1)) ". 由于"
    (&in $s (app $states:it $w)) ", 我们知道" (&in $l (&= (app $dom $s) (app $dom $w))) "且"
    (&in (app $s $l) (App-w $l $w)) ". 因此我们有"
    (appl $step (Pair (Deref $v) $s) (Pair (app $s $l) $s))
    ". 于是, 展开 (3.1) 中" $eval "的定义并利用" (Ref "e-2.7")
    "中的规则 {译注: 原文写作" (Q "Proposition 2.7") ", 应为定理2.7.}"
    ", 剩下需要证明的是"
    (: $exist $w1>=w $dot
       (&conj (Lt (@ (&in (app $s $l) (SemE $tau $w_1))))
              (Lt (@ (&in $s (app $states:it $w_1))))))
    ". 我们选取" (&= $w_1 $w) ". 首先, " (&in $s (app $states:it $w)) ", 因而"
    (Lt (@ (&in $s (app $states:it $w)))) ". 其次, "
    (&in (app $s $l) (&= (App-w $l $w) (app (Lt (@ (SemE $tau))) $w)))
    ", 这恰好意味着" (Lt (@ (&in (app $s $l) (SemE $tau $w)))) ".")
   (H3* "从外部看" #:id "sec-3.5")
   (P "现在我们回到标准的集合宇宙, 对上面的内部结果给出外部解释. "
      "一个基本的要素是: 常预层函子" (&: Δ (&-> $Set $Sc)) "与" $W
      "-类型的构成交换. 这一事实可以通过考察 " (Cites "28")
      " 中给出的预层范畴的" $W "-类型的具体构造来证明.")
   (P "令" (&prime $OType) "和" (&prime $OTerm)
      "分别是按照上面的文法定义的可能开放的类型和项的集合. 类似地, 令"
      (&cm (&prime $Value) (&prime $Store) (&prime $Config)) "和" (&prime $step)
      "是前面各节中定义的外部对应物.")
   ((Proposition #:id "e-3.5")
    (&cong $OType (app Δ (&prime $OType))) ", 对于" (&cm $OTerm $Value $Store) "和"
    $Config "也类似. 此外, 在这些同构下, " $step "对应于作为" (&c* $Config $Config)
    "的子对象的" (: Δ (&prime $step)) ".")
   (P "这个结果实质上是说, 单步关系的外部解释与世界无关, 并且具有预期的含义: 对于所有的"
      $n ", " (Forces $n (appl $step $ts (Pair $t^ $s^)))
      "成立, 当且仅当在标准的操作语义中" $ts "确实单步走到" (Pair $t^ $s^)
      ". {译注: 原文此处写作" (Forces $n (appl $step (Pair $t^ $s^) (Pair $t^ $s^)))
      ", 应为笔误.} 接下来我们考虑"
      $eval "谓词:")
   ((Proposition #:id "e-3.6")
    (Forces $n (appl $eval $t $s $Q)) "当且仅当下面的性质成立: 对于所有的" (&< $m $n)
    ", 如果" $ts "在" $m "步内归约到" (Pair $v $s^) ", 那么"
    (Forces (@ (&- $n $m)) (appl $Q $v $s^)) ".")
   (P "利用这个性质以及" (Ref "sec-2.4")
      "中的力迫语义, 我们得到: 类型解释的外部含义是标准意义下的一个步索引模型. 特别地, 注意"
      (app (app $Pc $Value) $n) "的一个元素可以被看作是由自然数" (&<= $m $n) "与值组成的序对"
      (tu0 $m $v) "的集合, 它在第一个分量上是向下封闭的.")
   (H3* "讨论" #:id "sec-3.6")
   (P "为简单起见, 在这个扩展的例子中我们只考虑了一元模型; "
      "我们相信这种方法可以很好地扩展到关系模型, 以及用于推理局部状态的更复杂的模型 "
      (Cites "2" "7" "12") ". 特别地, 我们已经试验过用内部逻辑来表述 " (Cites "7")
      " 的部分内容, 其中涉及在递归定义的类型上递归定义的关系.")
   (P "如上所述, 为简单起见, 这个例子的操作语义被选为确定性的. "
      "我们预期可以很容易地把这里给出的方法改编到非确定性的语言. "
      "为此, 求值谓词必须改为对计算步骤作全称 (而不是存在) 量化, 并且必须显式地排除错误, 如:"
      (MB (Lines (appl $eval^ $t $s $Q)
                 (: $defiff (@ (&-> (&in $t $Value) (appl $Q $t $s))) $conj
                    (: $neg (appl $error $t $s)) $conj)
                 (Ind 1.6 (pare
                           (Lines (: $forall (&: $t_1 $Term) $cm (&: $s_1 $Store) $dot)
                                  (Ind 0.8 (&-> (appl $step $ts (Pair $t_1 $s_1))
                                                (Lt (appl $eval^ $t_1 $s_1 $Q))))))))))
   (P "如引言中所述, 在 " (Cites "5") " 中, " $Tc "的递归方程是在超度量空间的范畴" $CBUlt
      "中求解的. 然后利用空间" $Tc
      ", 模型以标准的, 显式步索引的风格在通常的集合宇宙中被定义. 而这里我们观察到, "
      $CBUlt "的相关部分是" $Sc "的一个完全子范畴 (" (Ref "sec-5") "), 在" $Sc
      "中求解递归方程, 然后" (Em "停留") "在" $Sc
      "之中, 给出一个不涉及步索引的更简单的模型. 特别地, 在" $Sc
      "中进行时, 基本定理的证明要简单得多.")
   ))
