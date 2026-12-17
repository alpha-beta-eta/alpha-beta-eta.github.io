#lang racket
(provide iris_ln_p7)
(require SMathML "iris_ln_defs.rkt")
(define $setminus (Mo "&setminus;"))
(define $uplus (Mo "&uplus;"))
(define-infix*
  (&setminus $setminus)
  (&uplus $uplus))
(define $E:script_3 (_ $E:script $3))
(define $E:script_f (_ $E:script $f))
(define $Ei (&setminus $E:script (setE $iota)))
(define $InvName (Sf "InvName"))
(define $infinite (Sf "infinite"))
(define $timeless (Sf "timeless"))
(define $sep (Mo ","))
;weakest precondition with a predicate postcondition
(define (wp E) (if E (_ $wp E) $wp))
(define (WpP E e Φ) (split2 (wp E) e (cur0 Φ)))
(define (WpV E e v Q) (split2 (wp E) e (cur0 (Bind v Q))))
(define (WpB E e v Q) (split2 (wp E) e (curb (Bind v Q))))
(define (HtP P e Φ [E #f]) (if E (_ (Ht0 P e Φ) E) (Ht0 P e Φ)))
(define (HtV P e v Q [E #f]) (if E (HtM E P e v Q) (Ht P e v Q)))
;update modalities and view shifts
(define (Upd* P) (: $fupd P))
(define $vs (Mo "&#x21DB;" #:attr* '((lspace "0") (rspace "0"))))
(define (FVS P E1 E2 Q)
  (: P (Mmultiscripts $vs E2 '(none ()) (Mprescripts) E1 '(none ())) Q))
(define (FVS1 P E Q) (: P (_ $vs E) Q))
(define (TL P) (split2 (: $vdash P) $timeless))
(define (TLG G P) (split2 (Jd G P) $timeless))
(define (Inf E) (split2 E $infinite))
(define (Up N) (^ N $uarr))
(define (Ns N s) (: N (Mtext (string-append "." s))))
(define (Ph v) (app Φ v))
(define (Ps v) (app Ψ v))
(define $Bot (Mi "_"))
(define (Just s) (Txt "(" (RLabel s) ")"))
;spin lock
(define (Fn s) (Mi s))
(define $isLock (Fn "isLock"))
(define $locked (Fn "locked"))
(define $newLock (Fn "newLock"))
(define $acquire (Fn "acquire"))
(define $release (Fn "release"))
(define $GhostName (Sf "GhostName"))
(define (IsLock v P γ) (appl $isLock v P γ))
(define (Locked γ) (app $locked γ))
(define $newLock_ (: $newLock $af $unit))
(define (Coq s) (CodeB s))
(define iris_ln_p7
  (list
   (H2. "迈向基础逻辑的第一步" #:id "sec-14")
   (P "到目前为止引入的逻辑是强大的, 可以用来验证许多棘手的并发算法的例子. "
      "然而, 逻辑中有一些构造, 例如Hoare三元组, 负责许多不同的推理原则, "
      "因此带有一些同时涉及许多不同构造的复杂规则, 例如规则"
      (RN "Ht-inv-open") "和" (RN "Ht-frame-atomic")
      ". 在本章中, 我们迈出" (Q "逻辑简化")
      "的第一步, 减少逻辑原语的数目, 并尽可能多地在逻辑本身之中定义各种概念. "
      "当然, 这不仅对于理解和语义建模很重要, "
      "对于在Iris中构建交互式验证的基础工具也很重要. "
      "本章描述的简化足以让我们" (Em "使用") "Iris的Coq实现 ("
      (Ref "sec-15") ").")
   (H3* "最弱前条件" #:id "sec-14.1")
   (P "我们首先把Hoare三元组的概念归约为" (Em "最弱前条件")
      "断言的概念, 后者把程序与前条件解耦. "
      "因此, 最弱前条件是程序的操作语义与其逻辑性质之间的最小联系. "
      "事实将会表明, 特别是在Coq证明助手中使用Iris逻辑时, "
      "使用最弱前条件断言往往比使用(导出的)Hoare三元组更容易也更直接.")
   (P "不再犹豫, 下面就是这个新断言的定型规则."
      (MB (Rule #f (&sube $E:script $InvName) (GJd (&: $e $Expr))
                (GJd (&: Φ (&-> $Val $Prop)))
                (GJd (&: (WpP $E:script $e Φ) $Prop))))
      "正如我们在Hoare三元组的后条件中写" (Bind $v $Q)
      "一样, 我们在" (WpV $E:script $e $v $Q) "中也写" (Bind $v $Q)
      "而不是" (Lam $v $Q) ". 从定型规则中可以看出, 在断言"
      (WpP $E:script $e Φ) "中, " $e "是一个闭项, " Φ "是一个断言, 而"
      $E:script "是不变式名字的集合, 它所起的作用与在Hoare三元组中相同.")
   ((Remark #:id "e-14.1")
    "我们可以把映射" (&\|-> Φ (WpP $E:script $e Φ))
    "看作项的语义, 它刻画了我们所关心的行为的那些方面, 例如安全性. "
    "这样, 它就把编程语言的项嵌入到了逻辑的断言之中.")
   (P "当我们用最弱前条件来定义Hoare三元组时, 最弱前条件的预期含义就更清楚了:"
      (MB (: (HtP $P $e Φ $E:script) $defeq
             (Pers (par0 (&wand $P (WpP $E:script $e Φ))))) ".")
      "因此, " (WpP $E:script $e Φ) "确实是" (Em "最弱的")
      " (即被任何其他前条件所蕴涵的) 前条件, 使得" $e
      "安全地运行, 并且如果它终止于值" $v ", 那么断言" (Ph $v)
      "成立. 此外, " $pers "模态的使用至关重要. 事实上, 如果没有它, "
      "Hoare三元组断言就不是可复制的, 这将意味着我们无法多次使用所证明的方法的规约. "
      "使用" $pers "模态保证了" $e "所需的所有非持续资源都包含在" $P
      "中, 即" $e "安全运行所需的所有独占资源都在" $P "中.")
   (P "这与" (Ref "sec-8.2") "中解释的Hoare三元组的读法是一致的, "
      "在那里我们解释过, 运行" $e "所需的资源要么在前条件" $P
      "中, 要么由不变式所拥有, 而不变式是持续断言.")
   (P "这个新断言的基本规则列于" (Ref "fig-10")
      ". 图的第一部分是基本的结构规则. 规则" (RN "wp-mono")
      "类似于Hoare三元组的推论规则, 规则" (RN "wp-frame")
      "类似于框架规则" (RN "Ht-frame") ", 而规则" (RN "wp-frame-step")
      "类似于规则" (RN "Ht-frame-atomic")
      ". 事实上, 最弱前条件的这些规则正是用来导出Hoare三元组的相应规则的. "
      "接下来是预料之中的规则" (RN "wp-val") ", 以及重要的规则"
      (RN "wp-bind") ", 它与规则" (RN "Ht-bind")
      "类似, 允许我们把项分解为一个求值上下文和一个基本项, "
      "对于后者我们可以使用最弱前条件断言的某条基本规则.")
   (P "关于基本语言构造的规则是以一种类似于程序的延续传递风格的方式陈述的, "
      "带有一个任意的后条件" Φ
      ". 这种风格便于对程序进行符号执行, 并且避免了不断地使用规则"
      (RN "wp-mono") "和" (RN "wp-frame")
      ". 为了看清为什么如此, 让我们看看" (RN "wp-alloc")
      "的另一种表述. 这种表述与Hoare三元组规则" (RN "Ht-alloc")
      "接近得多.")
   ((Example #:id "e-14.2")
    "规则"
    (MB (Rule "wp-load-direct"
              (&vdash (Later (@ (&\|-> $ell $v)))
                      (WpV #f (Deref $ell) $u (&* (&= $u $v) (&\|-> $ell $v))))))
    "与规则" (RN "wp-load") "等价."
    (P "首先我们从" (RN "wp-load-direct") "导出" (RN "wp-load")
       ". 假定" (RN "wp-load-direct") ", 由" (RN "wp-frame-step") "我们有"
       (MB (Tab "right left"
                (list (&* (Later (@ (&\|-> $ell $v)))
                          (Later (@ (&wand (&\|-> $ell $v) (Ph $v)))))
                      (: $vdash (&* (WpV #f (Deref $ell) $u (&* (&= $u $v) (&\|-> $ell $v)))
                                    (Later (@ (&wand (&\|-> $ell $v) (Ph $v)))))))
                (list ""
                      (: $vdash (WpV #f (Deref $ell) $u
                                     (&* (&= $u $v) (&\|-> $ell $v)
                                         (@ (&wand (&\|-> $ell $v) (Ph $v)))))))))
       "再由" (RN "wp-mono") "就得到" (WpP #f (Deref $ell) Φ) ".")
    (P "如你所见, 这个推导需要用到" (RN "wp-frame-step") "和" (RN "wp-mono")
       ". 如果我们在证明中使用规则" (RN "wp-load-direct")
       ", 就不得不不断地使用这两条结构规则, 这很繁琐.")
    (P "反方向的推导是直接的. 假定" (RN "wp-load") ", 我们有"
       (MB (Tab "right left"
                (list (Later (@ (&\|-> $ell $v)))
                      (: $vdash (&* (Later (@ (&\|-> $ell $v)))
                                    (Later (@ (&wand (&\|-> $ell $v)
                                                     (@ (&* (&= $v $v) (&\|-> $ell $v)))))))))
                (list ""
                      (: $vdash (WpV #f (Deref $ell) $u (&* (&= $u $v) (&\|-> $ell $v)))))))
       "其中最后一步我们使用了规则" (RN "wp-load") ", 取" (Ph $u) "为"
       (&* (&= $u $v) (&\|-> $ell $v)) "."))
   ((Exercise #:id "e-14.3")
    "假设逻辑中只有Hoare三元组这一个原语, 而没有最弱前条件断言. "
    "事实证明, 我们可以在逻辑中按如下方式定义一个满足" (Ref "fig-10")
    "中规则的断言" (WpV $E:script $e $v $Q) "."
    (MB (: (WpP $E:script $e Φ) $defeq (∃ $P (&* $P (HtP $P $e Φ $E:script)))) ".")
    (Ul (Li "证明" (&* (HtP $P $e Φ $E:script) $P) "蕴涵"
            (WpP $E:script $e Φ) ", 即如果Hoare三元组"
            (HtP $P $e Φ $E:script) "成立, 那么前条件" $P "蕴涵"
            (WpP $E:script $e Φ) ", 即证明下面的蕴涵"
            (MB (&vdash (HtP $P $e Φ $E:script) (&wand $P (WpP $E:script $e Φ)))))
        (Li "从前面各章描述的Hoare三元组的规则, 证明这里定义的"
            (WpP $E:script $e Φ) "满足" (Ref "fig-10") "中的规则.")))
   (P "这个练习表明, Hoare三元组与最弱前条件这两个概念, "
      "至少就" (Ref "fig-10")
      "中的规则以及Hoare三元组的类似规则而言, 本质上是等价的. "
      "不过, 最弱前条件是两者中更为精简的一个, 因为它把前条件分离了出去. "
      "此外, 我们将在接下来的几节中看到, "
      "与不变式的一些交互对于最弱前条件断言来说可以陈述得更容易. "
      "这会带来更小, 更易于掌握, 也更有原则的规则.")
   ((Figure* #:id "fig-10")
    "最弱前条件断言的规则."
    (P "结构规则.")
    (MB (Rules
         (list (Rule "wp-mono"
                     (&vdash (&* (@ (∀ $v (&wand (Ph $v) (Ps $v)))) (WpP $E:script $e Φ))
                             (WpP $E:script $e Ψ)))
               (Rule "wp-frame"
                     (&vdash (&* $P (WpP $E:script $e Φ))
                             (WpP $E:script $e (&* $P Φ)))))
         (list (Rule "wp-frame-step" (&!in $e $Val)
                     (&vdash (&* (Later $P) (WpP $E:script $e Φ))
                             (WpP $E:script $e (&* $P Φ))))
               (Rule "wp-val" (&vdash (Ph $v) (WpP $E:script $v Φ))))
         (list (Rule "wp-bind"
                     (&vdash (WpB $E:script $e $v (WpP $E:script (Plug $K $v) Φ))
                             (WpP $E:script (Plug $K $e) Φ)))
               "")))
    (P "基本语言构造的规则.")
    (MB (Rules
         (list (Rule "wp-fork"
                     (&vdash (&* (Later (app Φ $)) (Later (WpV $E:script $e $v $True)))
                             (WpP $E:script (Fork $e) Φ)))
               (Rule "wp-alloc"
                     (&vdash (Later (@ (∀ $ell (&wand (&\|-> $ell $v) (Ph $ell)))))
                             (WpP $E:script (Alloc $v) Φ))))
         (list (Rule "wp-load"
                     (&vdash (&* (Later (@ (&\|-> $ell $v))) (Later (@ (&wand (&\|-> $ell $v) (Ph $v)))))
                             (WpP $E:script (Deref $ell) Φ)))
               (Rule "wp-store"
                     (&vdash (&* (Later (@ (&\|-> $ell $v))) (Later (@ (&wand (&\|-> $ell $w) (app Φ $)))))
                             (WpP $E:script (@ (Store $ell $w)) Φ))))
         (list (Rule (RLabel "wp-" (Mtext "CAS") "-suc")
                     (&vdash (&* (Later (@ (&\|-> $ell $v)))
                                 (Later (@ (&wand (&\|-> $ell $w) (Ph $true:k)))))
                             (WpP $E:script (CAS $ell $v $w) Φ)))
               "")
         (list (Rule (RLabel "wp-" (Mtext "CAS") "-fail")
                     (&vdash (&conj (&!= $v $v^)
                                    (&* (Later (@ (&\|-> $ell $v)))
                                        (Later (@ (&wand (&\|-> $ell $v) (Ph $false:k))))))
                             (WpP $E:script (CAS $ell $v^ $w) Φ)))
               "")
         (list (Rule "wp-rec"
                     (&vdash (Later (WpP $E:script (Subst (Subst $e $v $x) (@ (Rec $f $x $e)) $f) Φ))
                             (WpP $E:script (Ap (@ (Rec $f $x $e)) $v) Φ)))
               (Rule "wp-proj"
                     (&vdash (Later (WpP $E:script $v_i Φ))
                             (WpP $E:script (Ap $pi_i (tu0 $v_1 $v_2)) Φ))))
         (list (Rule "wp-if-true"
                     (&vdash (Later (WpP $E:script $e_1 Φ))
                             (WpP $E:script (If $true:k $e_1 $e_2) Φ)))
               (Rule "wp-if-false"
                     (&vdash (Later (WpP $E:script $e_2 Φ))
                             (WpP $E:script (If $false:k $e_1 $e_2) Φ))))
         (list (Rule "wp-match"
                     (&vdash (Later (WpP $E:script (Subst $e_i $u $x_i) Φ))
                             (WpP $E:script (Match (Ap $inj_i $u) $x_1 $e_1 $x_2 $e_2) Φ)))
               ""))))
   (P "最后注意, " (Ref "fig-10") "中的规则并不支持对不变式的操作. "
      "打开和关闭不变式是一种有其独立意义的操作, 例如, "
      "要定义" (Em "逻辑原子三元组")
      " {原注: 逻辑原子三元组允许一些推理原则, 例如打开不变式, "
      "也可以用在" (Q "逻辑上原子") "的程序周围, 例如使用了锁的程序, "
      "尽管它们并不是在一个执行步内求值为一个值那种意义上的原子程序.} "
      "的概念, 就需要能够独立于Hoare三元组来打开和关闭不变式, "
      "因此它不应直接与Hoare三元组或最弱前条件断言绑定在一起. "
      "为了支持这一点, 我们引入一个新的概念, 即" (Em "花式更新模态") ".")
   (H3* "花式更新模态" #:id "sec-14.2")
   (P "花式更新模态使我们能够从" (Q "某个不变式存在") "这一知识中取出资源, 即从"
      (Inv $P $iota) "得到" $P ", 也能够把资源放回不变式中, 即关闭不变式. "
      "正如我们在" (Ref "sec-8.2") "中解释过的, 不变式是持续的, 特别地是可复制的. "
      "因此我们不能简单地以规则" (&vdash (Inv $P $iota) $P) "或"
      (&vdash (Inv $P $iota) (Later $P))
      "的方式从不变式中取出资源; 这会导致不一致. "
      "我们需要记录这样一个事实: 我们被允许打开这个特定的不变式, "
      "并且在关闭它之前不允许再次打开它. 因此, 打开不变式的规则将是"
      (MB (Rule #f (&in $iota $E:script)
                (&vdash (Inv $P $iota) (FUpd $E:script $Ei (Later $P)))))
      "其中" (FUpd $E:script_1 $E:script_2 $) "是" (Em "花式更新模态")
      ", 而" $E:script_1 "和" $E:script_2 "是掩码, 即不变式名字的集合 (参见"
      (Ref "sec-8.2") ").")
   (P "模态" (FUpd $E:script_1 $E:script_2 $P)
      "背后的直觉是: 它包含这样一些资源" $r ", 它们连同名字在" $E:script_1
      "中的不变式里的资源, 可以 (通过保框更新) 更新为这样的资源: "
      "它们可以拆分成满足" $P "的资源和名字在" $E:script_2
      "中的不变式里的资源. 因此, 特别地, 花式更新模态涵盖了" (Ref "sec-8") "中引入的更新模态"
      $fupd ", 意思是" (&vdash (Upd* $P) (FUpd $E:script $E:script $P))
      ", 即在可用的不变式名字的集合不变的情况下. "
      "花式更新模态的规则列于" (Ref "fig-11")
      ". 下面我们描述这些规则, 但规则" (RN "Fup-timeless")
      "除外, 我们将在下一节引入永恒性的概念时再描述它.")
   (P (B "花式更新模态的引入规则与结构规则 ")
      "下面的规则类似于" (Ref "sec-8.2") "中引入的更新模态的规则."
      (MB (split16
           (Rule "Fup-mono" (&vdash $P $Q)
                 (&vdash (FUpd $E:script_1 $E:script_2 $P) (FUpd $E:script_1 $E:script_2 $Q)))
           (Rule "Fup-intro-mask" (&sube $E:script_2 $E:script_1)
                 (&vdash $P (FUpd $E:script_1 $E:script_2 (FUpd $E:script_2 $E:script_1 $P))))
           (Rule "Fup-trans"
                 (&vdash (FUpd $E:script_1 $E:script_2 (FUpd $E:script_2 $E:script_3 $P))
                         (FUpd $E:script_1 $E:script_3 $P)))))
      "规则" (RN "Fup-intro-mask")
      "也许有点出人意料, 因为它引入了两个花式更新模态的实例, 并且掩码是交换过的. "
      "这种一般性是有用的, 因为一般来说我们并没有"
      (&vdash $P (FUpd $E:script_1 $E:script_2 $P)) ". 事实上, 举例来说, 如果"
      (&vdash $P (FUpd $empty (setE $iota) $P))
      "是可证明的, 那就意味着" $P "中的任何资源都可以拆分成一个满足名为"
      $iota "的不变式的资源和一个满足" $P
      "的资源. 这当然一般不成立. 然而, 把" (RN "Fup-trans") "与"
      (RN "Fup-intro-mask") "结合使用, 我们可以导出下面这条掩码相同的引入规则:"
      (MB (Rule "Fup-intro" (&vdash $P (FUpd $E:script $E:script $P))))
      "我们将用" (FUpd1 $E:script $P) "表示" (FUpd $E:script $E:script $P) ".")
   ((Figure* #:id "fig-11")
    "花式更新模态的基本规则."
    (MB (Rules
         (list (Rule "Fup-mono" (&vdash $P $Q)
                     (&vdash (FUpd $E:script_1 $E:script_2 $P) (FUpd $E:script_1 $E:script_2 $Q)))
               (Rule "Fup-intro-mask" (&sube $E:script_2 $E:script_1)
                     (&vdash $P (FUpd $E:script_1 $E:script_2 (FUpd $E:script_2 $E:script_1 $P))))
               (Rule "Fup-trans"
                     (&vdash (FUpd $E:script_1 $E:script_2 (FUpd $E:script_2 $E:script_3 $P))
                             (FUpd $E:script_1 $E:script_3 $P))))
         (list (Rule "Fup-frame"
                     (Txt $E:script_f "与" (&union $E:script_1 $E:script_2) "不相交")
                     (&vdash (&* $Q (FUpd $E:script_1 $E:script_2 $P))
                             (FUpd (&uplus $E:script_1 $E:script_f) (&uplus $E:script_2 $E:script_f)
                                   (@ (&* $Q $P)))))
               (Rule "Fup-upd" (&vdash (Upd* $P) (FUpd $E:script $E:script $P)))
               (Rule "Fup-timeless" (TL $P) (&vdash (Later $P) (FUpd $E:script $E:script $P))))
         (list (Rule "Inv-alloc" (Inf $E:script_1)
                     (&vdash (Later $P) (FUpd $E:script_2 $E:script_2
                                              (: $exists (&in $iota $E:script_1) $. (Inv $P $iota)))))
               (Rule "Inv-open" (&in $iota $E:script)
                     (&vdash (Inv $P $iota)
                             (FUpd $E:script $Ei
                                   (par0 (&* (Later $P)
                                             (par0 (&wand (Later $P)
                                                          (FUpd $Ei $E:script $True))))))))
               ""))))
   (P "接下来是一条把模态与分离合取联系起来的规则, 它类似于"
      (RN "upd-frame") ", 但除了对资源加框架之外, 我们还可以对额外的不变式名字"
      $E:script_f "加框架."
      (MB (Rule "Fup-frame"
                (Txt $E:script_f "与" (&union $E:script_1 $E:script_2) "不相交")
                (&vdash (&* $Q (FUpd $E:script_1 $E:script_2 $P))
                        (FUpd (&uplus $E:script_1 $E:script_f) (&uplus $E:script_2 $E:script_f)
                              (@ (&* $Q $P))))))
      "这条规则看起来也许令人生畏. 下面两条导出规则也许更自然一些, "
      "因为它们一次只操纵一个概念 (要么是框架, 要么是掩码)."
      (MB (split16
           (Rule #f (&vdash (&* $Q (FUpd $E:script_1 $E:script_2 $P))
                            (FUpd $E:script_1 $E:script_2 (@ (&* $Q $P)))))
           (Rule #f (&sube $E:script_1 $E:script_2)
                 (&vdash (FUpd1 $E:script_1 $P) (FUpd1 $E:script_2 $P))))))
   ((Exercise #:id "e-14.4")
    "从" (RN "Fup-frame") "导出上面两条规则.")
   (P "接下来是把花式更新模态与普通更新模态联系起来的规则. "
      "这条规则说明, 花式更新模态在逻辑上弱于更新模态."
      (MB (Rule "Fup-upd" (&vdash (Upd* $P) (FUpd1 $E:script $P))))
      "注意, 结合前面关于" (FUpd $E:script_1 $E:script_2 $) "的规则, 如果把"
      $fupd "替换成" (FUpd1 $E:script $) ", 其中" $E:script "是任意掩码, 那么规则"
      (RN "Ghost-alloc") "和" (RN "Ghost-update") "仍然有效.")
   (P (B "花式更新模态与不变式 ")
      "最后, 我们有分配和打开不变式的规则:"
      (MB (split16
           (Rule "Inv-alloc" (Inf $E:script_1)
                 (&vdash (Later $P) (FUpd $E:script_2 $E:script_2
                                          (: $exists (&in $iota $E:script_1) $. (Inv $P $iota)))))
           (Rule "Inv-open" (&in $iota $E:script)
                 (&vdash (Inv $P $iota)
                         (FUpd $E:script $Ei
                               (par0 (&* (Later $P)
                                         (par0 (&wand (Later $P)
                                                      (FUpd $Ei $E:script $True))))))))))
      "分配规则应该不会令人意外, 也许除了那两个不同的不变式名字集合. "
      "关于为什么不要求不变式名字的两个集合" $E:script_1 "和" $E:script_2
      "相关, 一个直觉性的理由是我们只是分配一个新的不变式 -- 掩码"
      $E:script_2 "与不变式的打开和关闭有关, 这可以从" (RN "Inv-open") "中看出.")
   (P "与" (RN "Inv-alloc") "等价的一条规则如下"
      (MB (Rule "Inv-alloc-empty" (Inf $E:script_1)
                (&vdash (Later $P) (FUpd $empty $empty
                                         (: $exists (&in $iota $E:script_1) $. (Inv $P $iota)))))))
   ((Exercise #:id "e-14.5")
    "从" (RN "Inv-alloc-empty") "导出" (RN "Inv-alloc") ".")
   (P "规则" (RN "Inv-open") "不仅用来打开不变式, 也用来关闭不变式. "
      "它蕴涵下面两条规则"
      (MB (split16
           (Rule #f (&in $iota $E:script)
                 (&vdash (Inv $P $iota) (FUpd $E:script $Ei (Later $P))))
           (Rule #f (&in $iota $E:script)
                 (&vdash (Inv $P $iota)
                         (FUpd $E:script $Ei
                               (par0 (&wand (Later $P) (FUpd $Ei $E:script $True))))))))
      "其中第一条是纯粹的不变式打开规则. 它说明我们可以从不变式中取出资源, 但只能"
      (Em "以后") "取得. 从规则中去掉later将是不可靠的. "
      "第二条规则是不变式关闭规则. 它展示了资源如何能被转移回不变式中. "
      "这条规则中的关键部分是不变式的掩码. 特别地, 断言"
      (FUpd $Ei $E:script $True) (Em "不") "等价于" $True
      ". 它只包含这样一些资源: 它们与名字在" $Ei
      "中的不变式里的资源结合, 就得到名字在" $E:script
      "中的不变式里的资源, 即它包含名为" $iota "的不变式中的资源.")
   ((Exercise #:id "e-14.6")
    "证明花式更新模态的下列性质."
    (MB (&vdash (FUpd $E:script_1 $E:script_2 (@ (&wand $P $Q)))
                (&wand $P (FUpd $E:script_1 $E:script_2 $Q)))))
   (H3* "花式更新模态与最弱前条件" #:id "sec-14.3")
   (P "最后, 我们有把新的更新模态与最弱前条件断言联系起来的规则, "
      "从而也就与Hoare三元组和程序规约联系起来. "
      "这些规则推广了我们之前见过的若干规则. 特别地, "
      (RN "Ht-inv-alloc") ", " (RN "Ht-inv-open") "以及之前的规则"
      (RN "Ht-csq") "都将可以从本节引入的规则导出.")
   (P "花式更新模态与最弱前条件之间关系的规则列于" (Ref "fig-12")
      ". 规则" (RN "wp-vup")
      "说明我们可以去掉最弱前条件断言外面和里面的更新模态. "
      "这很重要, 因为一般来说我们没有" (&vdash (FUpd1 $E:script $P) $P)
      ", 因此证明" (FUpd1 $E:script $P) "比证明" $P
      "要弱. 规则" (RN "wp-vup")
      "说明对于最弱前条件断言情况并非如此. 例如, 我们可以用这条规则"
      "在最弱前条件断言内部进行保框更新.")
   ((Figure* #:id "fig-12")
    "联系花式视图转移与最弱前条件断言的规则."
    (MB (Rules
         (list (Rule "wp-vup"
                     (&vdash (FUpd1 $E:script (WpV $E:script $e $v (FUpd1 $E:script (Ph $v))))
                             (WpP $E:script $e Φ)))
               (Rule "wp-atomic" (Txt $e "是原子表达式")
                     (&vdash (FUpd $E:script_1 $E:script_2
                                   (WpB $E:script_2 $e $v (FUpd $E:script_2 $E:script_1 (Ph $v))))
                             (WpP $E:script_1 $e Φ))))
         (list (Rule "wp-frame-step" (&!in $e $Val) (&sube $E:script_2 $E:script_1)
                     (&vdash (&* (par0 (FUpd $E:script_1 $E:script_2
                                             (Later (FUpd $E:script_2 $E:script_1 $P))))
                                 (WpP $E:script_2 $e Φ))
                             (WpP $E:script_1 $e (&* $P Φ))))
               ""))))
   ((Exercise #:id "e-14.7")
    "导出下面的规则."
    (MB (Rule #f (&~> $a $b)
              (&vdash (WpB $E:script $e $v (&* (Ph $v) (Own $a $gamma)))
                      (WpB #f $e $v (&* (Ph $v) (Own $b $gamma)))))))
   (P "接下来是规则" (RN "wp-atomic") ", 它类似于规则" (RN "Ht-inv-open")
      ". 这里至关重要的是" $e "是一个原子表达式. 如果不是, 那么与规则"
      (RN "Ht-inv-open") "的反例 (在" (Ref "e-8.6")
      "中解释) 类似的反例就会适用, 并且最弱前条件断言对于语言的操作语义而言就不是可靠的. "
      "这条规则非常一般, 所以让我们看看它如何让我们恢复一些操作不变式的规则.")
   ((Example #:id "e-14.8")
    "设" $E:script "是不变式名字的集合, " (&in $iota $E:script) ", 并且"
    $e (Em "是原子表达式") ". 我们用最弱前条件断言导出下面这条访问不变式的规则."
    (MB (Rule "wp-inv-open" (Txt $e "是原子表达式")
              (&vdash (&* (Inv $I $iota)
                          (par0 (&wand (Later $I) (WpV $Ei $e $v (&* (Later $I) (Ph $v))))))
                      (WpP $E:script $e Φ))))
    (P "我们有"
       (MB (Tab #:attr* '((columnspacing "0.3em 1em")) "right left right"
                (list (&* (Inv $I $iota)
                          (par0 (&wand (Later $I) (WpV $Ei $e $v (&* (Later $I) (Ph $v))))))
                      (: $vdash (&* (par0 (FUpd $E:script $Ei
                                                (par0 (&* (Later $I)
                                                          (par0 (&wand (Later $I)
                                                                       (FUpd $Ei $E:script $True)))))))
                                    (par0 (&wand (Later $I) (WpV $Ei $e $v (&* (Later $I) (Ph $v)))))))
                      (Just "Inv-open"))
                (list ""
                      (: $vdash (FUpd $E:script $Ei
                                      (par0 (&* (par0 (&* (Later $I)
                                                          (par0 (&wand (Later $I)
                                                                       (FUpd $Ei $E:script $True)))))
                                                (par0 (&wand (Later $I)
                                                             (WpV $Ei $e $v (&* (Later $I) (Ph $v)))))))))
                      (Just "Fup-frame"))
                (list ""
                      (: $vdash (FUpd $E:script $Ei
                                      (par0 (&* (par0 (&wand (Later $I) (FUpd $Ei $E:script $True)))
                                                (WpV $Ei $e $v (&* (Later $I) (Ph $v)))))))
                      (Txt "(" (RLabel "&minus;&#8270;E") ")"))
                (list ""
                      (: $vdash (FUpd $E:script $Ei
                                      (WpB $Ei $e $v
                                           (&* (par0 (&wand (Later $I) (FUpd $Ei $E:script $True)))
                                               (par0 (&* (Later $I) (Ph $v)))))))
                      (Just "wp-frame"))
                (list ""
                      (: $vdash (FUpd $E:script $Ei
                                      (WpB $Ei $e $v (&* (par0 (FUpd $Ei $E:script $True)) (Ph $v)))))
                      (Txt "(" (RLabel "wp-mono") "和" (RLabel "&minus;&#8270;E") ")"))
                (list ""
                      (: $vdash (FUpd $E:script $Ei
                                      (WpB $Ei $e $v (par0 (FUpd $Ei $E:script (&* $True (Ph $v)))))))
                      (Just "Fup-frame"))
                (list ""
                      (: $vdash (FUpd $E:script $Ei
                                      (WpB $Ei $e $v (par0 (FUpd $Ei $E:script (Ph $v))))))
                      (Just "Fup-mono"))
                (list ""
                      (: $vdash (WpP #f $e Φ))
                      (Just "wp-atomic"))))))
   (P "上面例子中导出的规则可以再加强一些.")
   ((Exercise #:id "e-14.9")
    "导出下列规则."
    (MBL "(56)" (&vdash (&* (par0 (FUpd $E:script $E:script (Inv $I $iota)))
                            (par0 (&wand (Later $I) (WpV $Ei $e $v (&* (Later $I) (Ph $v))))))
                        (WpP $E:script $e Φ)))
    (MBL "(57)" (&vdash (FUpd $E:script $E:script
                               (par0 (&* (Inv $I $iota)
                                         (par0 (&wand (Later $I) (WpV $Ei $e $v (&* (Later $I) (Ph $v))))))))
                        (WpP $E:script $e Φ)))
    (MBL "(58)" (&vdash (&* (Inv $I $iota)
                            (FUpd $E:script $E:script
                                   (par0 (&wand (Later $I) (WpV $Ei $e $v (&* (Later $I) (Ph $v)))))))
                        (WpP $E:script $e Φ)))
    (MBL "(59)" (&vdash (&* (Inv $I $iota)
                            (par0 (&wand (Later $I)
                                         (FUpd $Ei $Ei (WpV $Ei $e $v (&* (Later $I) (Ph $v)))))))
                        (WpP $E:script $e Φ)))
    (P "这些规则看起来也许相当奇怪, 然而它们表明, 只要我们在证明一个最弱前条件, "
       "大多数时候我们就可以通过去掉花式更新模态来加强假设, 只要掩码相符. "
       "因此这些规则在具体证明中相当关键, 并且常常被隐式地使用. "
       "特别地, 当在Coq中通过交互式证明模式 (见" (Ref "sec-15")
       ") 使用Iris时, 这些规则以及相关的规则会被策略在幕后使用."))
   (P "正如上面提到的, 规则" (RN "wp-atomic") "类似于规则" (RN "Ht-inv-open")
      ". 事实上, 后者可以从我们在" (Ref "e-14.8")
      "中导出的规则导出, 下面我们就来演示.")
   ((Example #:id "e-14.10")
    (B "(从" (RN "wp-inv-open") "导出" (RN "Ht-inv-open") ") ")
    "设" $e "是一个原子表达式. 我们要证明"
    (MB (Rule "Ht-inv-open"
              (&vdash (&conj $S (Inv $I $iota))
                      (HtV (&* (Later $I) $P) $e $v (&* (Later $I) (Ph $v)) $Ei))
              (&vdash (&conj $S (Inv $I $iota)) (HtP $P $e Φ $E:script))))
    "回想我们把" (HtP $P $e Φ $E:script) "定义为"
    (Pers (par0 (&wand $P (WpP $E:script $e Φ))))
    ". 我们来证明它. 由于不变式和Hoare三元组是持续的, 我们有"
    (MB (Tab "right left"
             (list (&conj $S (Inv $I $iota))
                   (: $vdash (&conj (@ (&conj $S (Inv $I $iota))) (Inv $I $iota))))
             (list ""
                   (: $vdash (&conj (@ (HtV (&* (Later $I) $P) $e $v (&* (Later $I) (Ph $v)) $Ei))
                                    (Inv $I $iota))))
             (list ""
                   (: $vdash (Pers (par0 (&* (HtV (&* (Later $I) $P) $e $v (&* (Later $I) (Ph $v)) $Ei)
                                             (Inv $I $iota))))))))
    "因此由" (RN "persistently-mono") ", 只需证明"
    (MB (&vdash (&* (HtV (&* (Later $I) $P) $e $v (&* (Later $I) (Ph $v)) $Ei) (Inv $I $iota))
                (&wand $P (WpP $E:script $e Φ))) ".")
    "事实上, 由" (RN "persistently-E") ", 只需证明"
    (MB (&vdash (&* (par0 (&wand (&* (Later $I) $P) (WpV $Ei $e $v (&* (Later $I) (Ph $v)))))
                    (Inv $I $iota))
                (&wand $P (WpP $E:script $e Φ))))
    "由魔杖引入规则, 这等价于证明"
    (MB (&vdash (&* (par0 (&wand (&* (Later $I) $P) (WpV $Ei $e $v (&* (Later $I) (Ph $v)))))
                    (Inv $I $iota) $P)
                (WpP $E:script $e Φ)))
    "现在由魔杖消去规则,"
    (MB (&vdash (&* (par0 (&wand (&* (Later $I) $P) (WpV $Ei $e $v (&* (Later $I) (Ph $v)))))
                    (Inv $I $iota) $P)
                (&* (par0 (&wand (Later $I) (WpV $Ei $e $v (&* (Later $I) (Ph $v)))))
                    (Inv $I $iota))))
    "而这又由" (Ref "e-14.8") "中导出的" (RN "wp-inv-open") "得到"
    (MB (WpP $E:script $e Φ) "."))
   (P "最后一条规则是" (RN "wp-frame-step") ". 它类似于规则"
      (RN "Ht-frame-atomic")
      ", 后者允许我们在项是原子的前提下去掉前条件中框架上的later. "
      "这里并不要求项是原子的, 但重要的是它不是一个值. "
      "规则中包含的花式更新模态在某些情况下是有用的, "
      "因此这条规则以完全一般的形式陈述.")
   ((Exercise #:id "e-14.11")
    "从" (RN "wp-frame-step") "导出下列规则."
    (MB (split16
         (Rule #f (&!in $e $Val)
               (&vdash (&* (Later $P) (WpP $E:script $e Φ))
                       (WpV $E:script $e $v (&* $P (Ph $v)))))
         (Rule #f (&!in $e $Val) (&vdash $S (HtV $P $e $v $Q $E:script))
               (&vdash $S (HtV (&* $P (Later $R)) $e $v (&* $Q $R) $E:script)))))
    "为了导出第一条规则, 回想对于任意" $P "和任意掩码" $E:script "都有"
    (&vdash $P (FUpd $E:script $E:script $P)) ".")
   (P "最后注意, 在最弱前条件方面, 分配不变式不需要特别的规则. "
      "这与Hoare三元组形成对比, 在那里分配一个不变式意味着把资源从"
      (Em "前条件") "转移到不变式中. 对于最弱前条件, "
      "不变式的分配是单独处理的, 而不变式与最弱前条件之间的交互由花式更新模态来掌管.")
   (P (B "花式视图转移 ")
      "最后, 我们从花式更新模态出发定义" (Em "花式视图转移")
      (FVS $P $E:script_1 $E:script_2 $Q) ":"
      (MB (: (FVS $P $E:script_1 $E:script_2 $Q) $defeq
             (Pers (@ (&wand $P (FUpd $E:script_1 $E:script_2 $Q))))) ".")
      "如果" (&= $E:script_1 $E:script_2) ", 我们把"
      (FVS $P $E:script_1 $E:script_1 $Q) "写成" (FVS1 $P $E:script_1 $Q)
      ". 这个概念类似于" (Ref "sec-8")
      "中从更新模态定义视图转移的方式. 这个概念使得陈述一些涉及Hoare三元组的(导出)规则更为容易.")
   ((Exercise #:id "e-14.12")
    "导出下列关于花式视图转移的规则."
    (Ul (Li (MB (split16
                 (Rule "Fvs-refl" (&vdash $d* (FVS1 $P $E:script_1 $P)))
                 (Rule "Fvs-trans"
                       (&vdash $S (FVS $P $E:script_1 $E:script_2 $Q))
                       (&vdash $S (FVS $Q $E:script_2 $E:script_3 $R))
                       (&vdash $S (FVS $P $E:script_1 $E:script_3 $R))))))
        (Li (MB (split16
                 (Rule "Fvs-imp" (&vdash $S (Pers (@ (&=> $P $Q))))
                       (&vdash $S (FVS1 $P $E:script $Q)))
                 (Rule "Fvs-wand" (&vdash $S (Pers (@ (&wand $P $Q))))
                       (&vdash $S (FVS1 $P $E:script $Q))))))
        (Li (MB (split16
                 (Rule "Fvs-frame"
                       (&vdash $S (FVS $P $E:script_1 $E:script_2 $Q))
                       (&vdash $S (FVS (&* $P $R) $E:script_1 $E:script_2 (&* $Q $R))))
                 (Rule "Fvs-mask-frame"
                       (&vdash $S (FVS $P $E:script_1 $E:script_2 $Q))
                       (&= (&cap (@ (&union $E:script_1 $E:script_2)) $E:script_f) $empty)
                       (&vdash $S (FVS (&* $P $R) (&uplus $E:script_1 $E:script_f)
                                       (&uplus $E:script_2 $E:script_f) (&* $Q $R)))))))
        (Li (MB (Rule "Fvs-timeless" (TL $P)
                      (&vdash $d* (FVS1 (Later $P) $E:script $P)))))
        (Li (MB (split16
                 (Rule "Fvs-alloc-I" (Inf $E:script)
                       (&vdash $d* (FVS (Later $P) $empty $empty
                                        (: $exists (&in $iota $E:script) $. (Inv $P $iota)))))
                 (Rule "Fvs-open-I"
                       (&vdash (Inv $P $iota) (FVS $True (setE $iota) $empty (Later $P)))))))))
   (P (B "Hoare三元组与花式视图转移 ")
      "有了这些新概念, 我们就可以给出Hoare三元组规则的最终推广. "
      "我们所考虑的最一般的推论规则如下"
      (MB (Rule "Ht-csq-fvs" (Txt $S "是持续的")
                (&vdash $S (FVS $P $E:script $E:script $P^))
                (&vdash $S (HtV $P^ $e $v $Q^ $E:script))
                (&vdash $S (∀ $u (FVS (Subst $Q^ $u $v) $E:script $E:script (Subst $Q $u $v))))
                (&vdash $S (HtV $P $e $v $Q $E:script))))
      "从现在起, " (RN "Ht-csq") "将指这个实例.")
   ((Exercise #:id "e-14.13")
    "导出上面的推论规则.")
   (P "下一条规则是" (RN "Ht-frame-atomic") "的推广."
      (MB (Rule "Ht-frame-step" (&!in $e $Val)
                (&vdash $S (HtV $P $e $v $Q $E:script_2))
                (&vdash $S (FVS $R_1 $E:script_1 $E:script_2 (Later $R_2)))
                (&vdash $S (FVS $R_2 $E:script_2 $E:script_1 $R_3))
                (&sube $E:script_2 $E:script_1)
                (&vdash $S (HtV (&* $P $R_1) $e $v (&* $Q $R_3) $E:script_1))))
      "它允许我们在项" $e "不是值的情况下, 从框架中去掉later模态. "
      "规则中的附加条件对应于规则" (RN "wp-frame-step") "中的附加条件.")
   ((Exercise #:id "e-14.14")
    "从规则" (RN "wp-frame-step") "导出规则" (RN "Ht-frame-step") ".")
   ((Example #:id "e-14.15")
    (B "(自旋锁的改进规约) ")
    "在这个例子中, 我们将展示如何使用花式更新模态给"
    (Ref "sec-8.6") "中的自旋锁模块一个更好的规约."
    (P "首先, 回忆我们之前为自旋锁模块给出的规约:"
       (MB (Tab "left left"
                (list (: $exists (&: $isLock (&-> $Val $Prop $GhostName $Prop)) $.) "")
                (list (: $exists (&: $locked (&-> $GhostName $Prop)) $.) "")
                (list "" (Pers (@ (∀ $P $v $gamma (&=> (IsLock $v $P $gamma)
                                                          (Pers (IsLock $v $P $gamma)))))))
                (list $conj (∀ $gamma (&=> (&* (Locked $gamma) (Locked $gamma)) $False)))
                (list $conj (∀ $P (Ht $P $newLock_ $v (∃ $gamma (IsLock $v $P $gamma)))))
                (list $conj (∀ $P $v $gamma (Ht (IsLock $v $P $gamma) (Ap $acquire $v) $Bot
                                                 (&* $P (Locked $gamma)))))
                (list $conj (∀ $P $v $gamma (Ht (&* (IsLock $v $P $gamma) $P (Locked $gamma))
                                                 (Ap $release $v) $Bot $True))))))
    (P "注意, 资源不变式, 即谓词" $P ", 位于newLock方法的前条件中. "
       "这意味着锁模块的客户端必须在调用newLock方法" (Em "之前")
       "分配锁将要保护的资源. 例如, 我们无法用上面的规约来验证下面这个简单客户端的安全性, "
       "这里的意图当然是让锁保护引用" $r "."
       (MB (: $C_1 $equiv
              (Let $l $newLock_
                   (Let $r (Alloc $0)
                        (Seq (Ap $acquire $l) (Store $r (&+ (Deref $r) $1)) (Ap $release $l)))))))
    (P "问题在于, 调用newLock时引用" $r
       "还不在作用域中, 因此在试图验证对newLock的调用时, "
       "我们无法用预期的资源不变式" (∃ $n (&\|-> $r $n)) "来实例化" $P
       ". 于是在上面给出的规约下, 我们被迫把客户端代码改写成如下形式:"
       (MB (&= $C_2
               (Let $r (Alloc $0)
                    (Let $l $newLock_
                         (Seq (Ap $acquire $l) (Store $r (&+ (Deref $r) $1)) (Ap $release $l))))))
       "使得资源 (这里是引用" $r ") 在调用newLock之前就已分配. "
       "一般来说这是不可取的, 因为这两个程序完全等价, "
       "因此逻辑不应迫使我们为了验证程序而对它们作平凡的改动.")
    (P "让我们转而考虑newLock方法的如下规约:"
       (MBL "(60)" (Ht $True $newLock_ $v
                       (: $exists $gamma $. $forall $P $. (&wand $P (FUpd1 $empty (IsLock $v $P $gamma))))))
       "这个规约表达的是: 我们总是可以调用newLock (因为前条件是" $True
       "), 并且当newLock返回时, 我们得到断言"
       (MBL "(61)" (: (∀ $P (&wand $P (FUpd1 $empty (IsLock $v $P $gamma)))) "."))
       "其想法是, 当我们知道资源不变式" $P
       "应该如何实例化时, 就可以使用这个断言. 然后, 当我们拥有资源" $P
       "时, 就可以用断言 (61) 得到" (FUpd1 $empty (IsLock $v $P $gamma))
       ", 如果它出现在Hoare三元组的前条件或后条件中, 那么它等价于"
       (IsLock $v $P $gamma) ", 即下面的推理规则是有效的."
       (MB (split16
            (Rule #f (HtV $P $e $v $Q $E:script)
                  (HtV (FUpd1 $empty $P) $e $v $Q $E:script))
            (Rule #f (HtV $P $e $v (FUpd1 $empty $Q) $E:script)
                  (HtV $P $e $v $Q $E:script))))))
   ((Exercise #:id "e-14.16")
    "从推论规则导出前面两条规则.")
   ((Remark #:id "e-14.17")
    "注意, " (&wand $P (FUpd1 $empty (IsLock $v $P $gamma)))
    "几乎就是一个花式视图转移, 只是缺少了" $pers "模态. 带有花式视图转移的规约, 即"
    (MBL "(62)" (Ht $True $newLock_ $v
                    (: $exists $gamma $. $forall $P $.
                       (Pers (@ (&wand $P (FUpd1 $empty (IsLock $v $P $gamma))))))))
    "将是" (Em "不可靠的") ", 意思是" (IsLock $v $P $gamma)
    "将无法像下面的练习所解释的那样保护资源. "
    "它将允许我们变出许多不同的, 相互独立的锁来保护同一个资源, "
    "这意味着没有一个锁真正保护了该资源.")
   ((Exercise #:id "e-14.18")
    "设" $e "是下面的程序."
    (MB (Prog (split2 $let:k (&:= $v $newLock_) $in:k)
              (split2 $let:k (&:= $ell (Alloc $0)) $in:k)
              (: (Ap $acquire $v) $\;)
              (: (Ap $release $v) $\;)
              (: (Ap $acquire $v) $\;)
              (split2 $let:k (&:= $n (Deref $ell)) $in:k (Seq (Ap $release $v) $n))))
    "假定 (62) 是newLock的规约, 证明下面的规约."
    (MB (: (Ht $True $e $v (&= $v (Mn "37"))) ".")))
   (P "acquire和release方法的规约保持不变.")
   ((Exercise #:id "e-14.19")
    (Ol (Li "使用新的锁模块规约验证第一个客户端程序的安全性, 即证明下面的规约:"
            (MB (Ht0 $True $C_1 $True)))
        (Li "证明" (Ref "sec-8.6") "中自旋锁实现的newLock方法满足 (60) 中的规约.")))
   (H3* "永恒命题" #:id "sec-14.4")
   (P "我们在上一节中已经提到了" (Em "永恒") "命题. 花式更新模态的规则之一是规则"
      (RN "Fup-timeless")
      (MB (Rule "Fup-timeless" (TL $P) (&vdash (Later $P) (FUpd $E:script $E:script $P))))
      "它允许我们在命题" $P "是永恒的前提下去掉一个later, 而结论处于花式更新模态之下. "
      "注意, 如果我们希望对永恒命题有" (&vdash (Later $P) $P)
      ", 那么唯一的永恒命题就将是" $True ". 这由Löb归纳原理得出.")
   (P "那么, 永恒命题究竟是什么呢? 回忆later模态背后的直觉. 命题" (Later $P)
      "成立, 如果" $P "在将来成立. 有些命题并不依赖于时间. 例如, 如果"
      $n "和" $m "是自然数, 那么" (&= $n $m)
      "要么总是真的, 要么总是假的. 这些就是我们称为永恒的命题. 技术性的定义如下.")
   ((Definition #:id "e-14.20")
    "命题" $P "是永恒的, 如果下面的蕴涵成立"
    (MB (&vdash (Later $P) (&disj $P (Later $False))))
    "我们写"
    (MB (TL $P))
    "表示陈述" $P "是永恒的判断, 或者当变量上下文" Γ "重要时写"
    (MB (TLG Γ $P)))
   (P "定义中出现的" (Later $False)
      "也许令人好奇. 为了得到强大的Löb归纳规则, 我们必须有: 如果"
      (&vdash (Later $P) $P) ", 那么" $P "必然等价于" $True
      ". 在语义上, 这意味着必须存在一个" (Q "最终时刻")
      ", 在那时不再有将来. 为了使" (Later $P) "是良定义的, " (Later $P)
      "必须在这个最终世界中成立. 命题" (Later $False)
      "就是恰好在这个最终时刻成立, 而在其他时刻都不成立的命题.")
   (P "所有普通的命题都是永恒的. 所谓普通的命题, 我们指的是诸如除" $Prop
      "以外所有基类型上的等式, 自然数上的" $<= "或" $>=
      "这样的基本关系等等. 此外, 正如" (Ref "fig-13")
      "中的规则所述, 几乎所有的逻辑构造都保持永恒性. "
      "从这些规则中我们可以看出一条一般的指导原则: 如果一个谓词不涉及later或更新模态, "
      "也不涉及任意的谓词" $P ", 那么它就是永恒的.")
   ((Figure* #:id "fig-13")
    "永恒命题的规则."
    (MB (Rules
         (list (Rule #f (TL $True))
               (Rule #f (TL $False))
               (Rule #f (TL $P) (TL $Q) (TL (&disj $P $Q))))
         (list (Rule #f (TL $P) (TL $Q) (TL (&conj $P $Q)))
               (Rule #f (TL $P) (TL $Q) (TL (&=> $P $Q)))
               "")
         (list (Rule #f (TL $P) (TL $Q) (TL (&* $P $Q)))
               (Rule #f (TL $P) (TL $Q) (TL (&wand $P $Q)))
               (Rule #f (TLG (&cm Γ (&: $x $tau)) Φ) (TLG Γ (∀ $x Φ))))
         (list (Rule #f (TLG (&cm Γ (&: $x $tau)) Φ) (TLG Γ (∃ $x Φ)))
               (Rule #f (TL $P) (TL (Pers $P)))
               "")))
    (P "此外, 幽灵所有权是永恒的.")
    (MB (Rule "Ghost-RA-timeless" (Txt $M "是资源代数") (&in $a $M)
              (TL (Own $a $gamma)))))
   (P (B "永恒命题的性质 ")
      "在前面几节的例子中我们已经看到, 打开不变式会导致与later模态有关的一些复杂情况. "
      "打开不变式" (Inv $P $iota) "时, 我们在Hoare三元组的前条件中只得到命题"
      (Later $P) ", 而不是" $P ". 我们通过使用" (RN "Ht-frame-atomic")
      "以及" (Ref "sec-6.1") "中Hoare三元组的更强规则绕过了这一点, "
      "但这往往相当不便, 特别是因为我们常常需要从那些直觉上不依赖于时间的命题中去掉"
      $later ".")
   (P "永恒性之所以是一个有用的性质, 其要点由下面的规则体现, "
      "这条规则把永恒命题与Hoare三元组联系起来."
      (MB (Rule "Ht-timeless-pre-post" (TL $P_1) (TL $Q_1)
                (HtV (&* $P_1 $P_2) $e $v (&* (Later $Q_1) $Q_2) $E:script)
                (HtV (&* (Later $P_1) $P_2) $e $v (&* $Q_1 $Q_2) $E:script)))
      "这条规则说明, 只要命题是永恒的, 我们就可以从前条件和后条件中去掉一个"
      $later ". 注意, 这里对表达式" $e "没有原子性的限制, 而"
      (RN "Ht-frame-atomic") "中有. 然而, " (RN "Ht-timeless-pre-post")
      "一般来说与" (RN "Ht-frame-atomic")
      "不可比较, 因为后者适用于任意的框架" $P ", 而不仅仅是永恒的框架.")
   ((Exercise #:id "e-14.21")
    "从上一节引入的涉及花式视图转移的推广的推论规则导出规则"
    (RN "Ht-timeless-pre-post") ".")
   ((Exercise #:id "e-14.22")
    "导出下列关于永恒命题的规则."
    (MB (split16
         (Rule "Ht-timeless-pre" (TL $P_1) (HtV (&* $P_1 $P_2) $e $v $Q $E:script)
               (HtV (&* (Later $P_1) $P_2) $e $v $Q $E:script))
         (Rule "Ht-timeless-post" (TL $Q_1) (HtV $P $e $v (&* (Later $Q_1) $Q_2) $E:script)
               (HtV $P $e $v (&* $Q_1 $Q_2) $E:script)))))
   (P "在我们到目前为止做过的例子中, 这些新规则并不能明显地降低复杂性. "
      "不过, 稍后我们会看到, 对于涉及复杂幽灵状态和不变式的例子, 它是至关重要的. "
      "此外, 在Coq中使用Iris时, 它会显著简化使用, 因为策略可以自动导出命题是永恒的, "
      "从而在许多地方自动去掉later模态. 之所以直到现在才需要它, "
      "是因为我们有很强的Hoare三元组规则, 也就是说, 对于基本的有状态操作, "
      "前条件中有" (Later (@ (&\|-> $ell $v)))
      "就足够了. 通常, 使用不变式时我们会在打开一个不变式之后得到这样的断言. "
      "但当我们使用更复杂的幽灵状态时, 我们就会在前条件中得到形如"
      (Later (Own $a $gamma)) "的命题. 没有永恒性, 使用这样的命题是困难的.")
   (P "永恒性之所以是一个有用且必需的概念, 有一个概念上的原因如下. "
      "Iris支持嵌套的和高阶的不变式. 因此, 正如我们稍后将看到的, "
      "至关重要的是, 当打开一个不变式时, 我们并不是" (Em "现在")
      "就得到对资源的访问, 而只是以后才得到, 即打开一个不变式在前条件中给我们的是"
      (Later $P) ". 然而, 只有当" $P
      "提及其他不变式, 或者是一个高阶谓词时, 才需要这样. "
      "对于不提及其他不变式的一阶谓词, 立即得到资源是安全的. "
      "利用永恒性的概念, 我们可以重新获得那些只支持一阶的, 直谓的不变式的逻辑的一些便利, "
      "同时保留构造和使用高阶不变式的能力.")
   ((Exercise #:id "e-14.23")
    "导出下列关于打开不变式的规则. 我们假定" $E:script "是不变式名字的集合, 并且"
    (&in $iota $E:script) "."
    (MB (Rule "wp-inv-timeless" (Txt $e "是原子表达式") (TL $I) (&in $iota $E:script)
              (&vdash (&* (Inv $I $iota)
                          (par0 (&wand $I (WpV $Ei $e $v (&* $I (Ph $v))))))
                      (WpP $E:script $e Φ))))
    (MB (Rule "Ht-inv-timeless" (Txt $e "是原子表达式") (TL $I) (&in $iota $E:script)
              (&vdash (&conj $S (Inv $I $iota)) (HtV (&* $I $P) $e $v (&* $I $Q) $Ei))
              (&vdash (&conj $S (Inv $I $iota)) (HtV $P $e $v $Q $E:script)))))
   (P "这个练习确立了永恒断言的一些性质, 在Coq证明助手中使用Iris逻辑时, 这些性质会被隐式地使用.")
   ((Exercise #:id "e-14.24")
    "假定" $P "是永恒的, 导出下列规则."
    (MB (split4
         (Rule #f (&vdash (&* $Q $P) (FUpd1 $E:script $R))
               (&vdash (&* $Q (Later $P)) (FUpd1 $E:script $R)))
         (Rule #f (&vdash (&* $Q $P) (WpP $E:script $e Φ))
               (&vdash (&* $Q (Later $P)) (WpP $E:script $e Φ))))))
   (H3* "不变式命名空间" #:id "sec-14.5")
   (P "不变式命名空间是在Coq证明助手中使用Iris逻辑所需的最后一个概念性要素. "
      "当我们需要打开多个不变式时, 它们简化了逻辑的使用. "
      "让我们看看为什么. 假设我们在证明"
      (MB (&vdash (&conj (Inv $P_1 $iota_1) (Inv $P_2 $iota_2))
                  (HtP $P $e Φ $E:script)) ".")
      "那么为了同时使用不变式" $I_1 "和" $I_2 ", 我们需要知道"
      (&in (&cm $iota_1 $iota_2) $E:script) "以及" (&!= $iota_1 $iota_2)
      ". 我们需要知道最后这个不等式, 是因为在打开第一个不变式之后, 我们需要证明"
      (MB (&vdash (&conj (Inv $P_1 $iota_1) (Inv $P_2 $iota_2))
                  (HtV (&* (Later $I_1) $P) $e $v (&* (Later $I_1) (Ph $v))
                       (&setminus $E:script (setE $iota_1)))))
      "因此如果" $iota_1 "和" $iota_2 "相同, 我们就无法再打开它们了. "
      "那么我们怎样才能知道" (&!= $iota_1 $iota_2)
      "呢? 唯一能够保证这一点的办法, 是在分配不变式时使用合适的不变式名字集合. "
      "回忆不变式分配规则(的一个变体)"
      (MB (Rule "Inv-alloc" (Inf $E:script_1)
                (&vdash (Later $P) (FUpd1 $empty
                                          (: $exists (&in $iota $E:script_1) $. (Inv $P $iota))))))
      "我们可以" (Em "选择") "一个无限的不变式名字集合, 让" $iota
      "从中选取. 因此我们可以在证明的不同部分使用不同的集合, 以保证名字之间的不等. "
      "不变式命名空间就是用来表示这些无限的不变式名字集合的.")
   (P "有不同的方式来编码它们, 但一种理解它们的方式是把不变式名字看作字符串. "
      "于是一个不变式命名空间也是一个字符串" $N:script
      ", 但它表示所有以" $N:script "为前缀的字符串的集合. 我们把这个集合写作"
      (Up $N:script) ". 在这种编码下, 如果" $N:script "是一个命名空间, 那么比如说"
      (Ns $N:script "lock") "和" (Ns $N:script "counter")
      "是另外两个命名空间, 并且重要的是, 它们表示不相交的不变式名字集合, 即集合"
      (Up (par0 (Ns $N:script "lock"))) "与" (Up (par0 (Ns $N:script "counter")))
      "不相交. 为了利用命名空间, 我们定义一些缩写. 我们定义"
      " {原注: 注意我们已经隐式地使用过命名空间了, 例如在" (Ref "sec-8")
      "中给带贡献的计数器模块给出规约时. 具体来说是在isCounter谓词的定义 (38) 中.}"
      (MB (: (Inv $P $N:script) $defeq (: $exists (&in $iota (Up $N:script)) $. (Inv $P $iota))) "."))
   (P "有了这个记号, 不变式分配规则看起来更简单:"
      (MB (: (&vdash (Later $P) (FUpd1 $empty (Inv $P $N:script))) "."))
      "其中" $N:script "是任意选定的命名空间. 其他操作不变式的规则需要稍作改变, 以使用"
      (Inv $P $N:script) ". 打开不变式的规则变为"
      (MB (Rule "Inv-open-namespace" (&sube (Up $N:script) $E:script)
                (&vdash (Inv $P $N:script)
                        (FUpd $E:script (&setminus $E:script (Up $N:script))
                              (par0 (&* (Later $P)
                                        (par0 (&wand (Later $P)
                                                     (FUpd (&setminus $E:script (Up $N:script))
                                                           $E:script $True)))))))))
      "而在最弱前条件断言方面打开不变式的规则则是"
      (MB (Rule "wp-inv-open-namespace" (Txt $e "是原子表达式")
                (&sube (Up $N:script) $E:script)
                (&vdash (&* (Inv $I $N:script)
                            (par0 (&wand (Later $I)
                                         (WpV (&setminus $E:script (Up $N:script)) $e $v
                                              (&* (Later $I) (Ph $v))))))
                        (WpP $E:script $e Φ))))
      "{译注: 原文这条规则的结论中不变式写作" (Inv $P $N:script)
      ", 与后面的" (Later $I) "不一致, 应为笔误.} "
      "遗憾的是, 用我们到目前为止介绍的规则, 无法从" (RN "Inv-open") "导出"
      (RN "Inv-open-namespace") ". 一旦我们用其他联结词" (Em "定义")
      "了花式更新模态, 就能够做到这一点. 但现在我们只指出这条规则是可靠的, "
      "并且可以从下面练习中所述的花式更新模态的一条一般性质导出.")
   ((Exercise #:id "e-14.25")
    "假定花式更新模态有下面的性质, 其中掩码" (&cm $E:script_1 $E:script_2) "和"
    $E:script_f "是任意的, 只要" $E:script_1 "与" $E:script_f "不相交."
    (MB (: (&vdash (FUpd $E:script_1 $E:script_2
                         (par0 (&* $P (@ (&wand $Q (FUpd $E:script_2 $E:script_1 $R))))))
                   (FUpd (&union $E:script_1 $E:script_f) $E:script_2
                         (par0 (&* $P (@ (&wand $Q (FUpd $E:script_2
                                                         (&union $E:script_1 $E:script_f) $R)))))))
           "."))
    "用这条性质从" (RN "Inv-open") "导出" (RN "Inv-open-namespace") ".")
   (P "总而言之, 命名空间是处理多个不变式的一种便利特性. "
      "它们明确地记录了我们在分配不变式时所选择的无限不变式名字集合. "
      "于是, 使用不变式的规则可以这样陈述: 它们只提及命名空间, "
      "而不提及不变式所具有的具体名字. 此外, 命名空间具有树状结构, "
      "其子结点互不相交. 这些被称为子命名空间. 例如, 如果" $N:script
      "是一个命名空间, 那么" (Ns $N:script "lock") "和" (Ns $N:script "counter")
      "是两个不相交的子命名空间. 因此如果我们分配不变式"
      (Inv $P_1 (Ns $N:script "lock")) "和" (Inv $P_2 (Ns $N:script "counter"))
      ", 那么立即就清楚我们可以同时打开它们. "
      "我们不需要在上下文的别处记录额外的名字不等式.")
   (P "不变式命名空间在Coq中的Iris证明模式中得到了很好的支持. "
      "因此, 大多数时候, 在使用不变式时, 关于掩码的附加条件会在后台自动解决. "
      "这简化了证明, 使用户能够专注于验证中有意思的部分.")
   (H2. "Coq中的Iris证明模式" #:id "sec-15")
   (P "我们简要介绍如何在Coq证明助手中使用Iris逻辑. 形式化可以在"
      (Href "https://gitlab.mpi-sws.org/FP/iris-coq" "gitlab.mpi-sws.org/FP/iris-coq")
      "获取, 读者在那里也可以找到详细的安装说明. Iris在Coq中的形式化有许多部分. "
      "首先, 逻辑的语义被形式化了, 并且所有基本证明规则都相对于这个语义证明了是可靠的. "
      "这是一项重大的形式化工作. 在这个形式化之上, 定义了许多导出规则和构造. "
      "这个形式化的顶层是" (Em "交互式证明模式")
      " {原注: 描述交互式证明模式的原始论文是Krebbers等人的 " (Cites 11)
      ", 但证明模式自那以后已有了显著的演变, 其中描述的许多策略已被取代.}"
      ". 为了能够证明程序规约, 这个证明模式是形式化中最需要学习的部分, "
      "而形式化的其他大部分都隐藏在这一抽象层之后. "
      "不过, 模型的细节偶尔也会透过这层抽象泄漏出来, "
      "对此我们要么会随时加以解释, 要么读者只能姑且相信, "
      "要么可以参考关于Iris语义的论文 " (Cites 8) ".")
   (P "我们没有在本文档中描述Coq证明和策略, 因为那很难保持更新; "
      "取而代之, 我们提供了两个带有大量注释的文件, "
      "它们通过两个例子解释如何使用交互式证明模式来证明程序规约. 这些文件可以在"
      (Href "https://gitlab.mpi-sws.org/FP/iris-examples/tree/master/theories/lecture_notes" "这里")
      "获取 {原注: gitlab.mpi-sws.org/FP/iris-examples/tree/master/theories/lecture_notes}.")
   (P "作为第一个例子, 我们证明" (Ref "e-8.4")
      "中的规约. 这是最简单的非平凡并发例子. 它使用了不变式, 但没有使用幽灵状态. "
      "作为第二个例子, 我们证明" (Ref "sec-8.7")
      "中的计数器规约, 并使用精确的计数器规约给出" (Ref "e-8.53")
      "中客户端的证明. 这第二个例子展示了如何在Coq中使用Iris的所有主要特性. "
      "特别地, 它展示了如何在Coq中使用不同的资源代数.")
   (P "此外, 在"
      (Href "https://gitlab.mpi-sws.org/FP/iris-examples/" "iris-examples")
      "仓库中还有许多其他例子和案例研究, 该仓库可以在"
      (Href "https://gitlab.mpi-sws.org/FP/iris-examples/" "gitlab.mpi-sws.org/FP/iris-examples/")
      "公开获取.")
   (P (B "交互式证明模式 ")
      "交互式证明模式是一组操纵判断" (&vdash $S:script $Q)
      "的策略. 由于种种原因, 事实证明把上下文" $S:script
      "拆分成三个部分是有用的. 第一部分是纯事实, 例如值的相等, 自然数的比较等等; "
      "第二部分是持续的Iris断言; 最后一部分是一般的Iris断言. "
      "因此更准确地说, 交互式证明模式的策略操纵这样的判断, "
      "并且策略知道, 例如, 持续上下文中的断言是可以复制的. "
      "让我们看看这在一个示例证明中是什么样子. 我们要证明"
      (MB (: (&vdash (&* (Pers $P) $Q) (&* (@ (&* $P $Q)) $P)) "."))
      "初始目标如下所示.")
   (CodeB "Σ : gFunctors
P, Q : iProp Σ
============================
□ P ∗ Q -∗ (P ∗ Q) ∗ P")
   (P "忽略与指定哪些资源代数可用有关的" Σ
      ", 这是一个普通的Coq目标. 假设是" $P "和" $Q
      "为Iris命题, 而目标是证明这个蕴涵. 注意" $vdash "被替换成了" $wand
      ", 其原因并不重要. 它只是同一个东西的不同记号.")
   (P "然后我们进入证明模式, 此时我们的目标如下所示.")
   (CodeB "Σ : gFunctors
P, Q : iProp Σ
============================
\"HP\" : P
--------------------------------------□
\"HQ\" : Q
--------------------------------------∗
(P ∗ Q) ∗ P")
   (P "双线上方的Coq上下文保持不变, 但目标不同了. 它由两个上下文和一个结论组成. "
      "第一个上下文包含一个假设" $P ", 名为" (Code "HP")
      ". 假设被命名, 以便策略可以引用它们, 这与普通Coq证明中假设的命名方式类似, "
      "只是出于工程上的原因, Iris假设的名字需要用引号括起来作为字符串. "
      "这是" (Em "持续假设") "的上下文. 这个上下文中的每个假设都隐式地带有一个"
      $pers "模态.")
   (P "第二个上下文也包含一个假设" $Q ", 该假设的名字是" (Code "HQ")
      ". 这是任意Iris断言的上下文.")
   (P "为了证明这个目标, 如果我们直接使用逻辑的规则, 就会复制假设"
      (Pers $P) ", 然后使用分离合取引入规则. 有一个策略对应于分离合取引入规则"
      " {原注: 实际上有两个, " (Code "iSplitL") "和" (Code "iSplitR") ". {译注: 原文此处写作" (Code "isSplitL") ", 应为笔误.}}"
      ", 并且这个策略知道持续断言可以被复制. 因此使用这个策略, 我们得到下面两个目标.")
   (CodeB "Σ : gFunctors
P, Q : iProp Σ
============================
\"HP\" : P
--------------------------------------□
\"HQ\" : Q
--------------------------------------∗
P ∗ Q


subgoal 2 (ID 147) is:
\"HP\" : P
--------------------------------------□
P")
   (P "注意在第一个目标中我们有断言" $P "和" $Q "可用, 而在第二个目标中我们只有" $P
      "可用, 因为" $Q "不是持续的.")
   (P "在随附的Coq示例文件中, 我们解释了如何使用策略并操纵上下文来实现这一点.")
   (P (B "Iris Coq中的Hoare三元组 ")
      "Coq中的Iris逻辑与本文所介绍的逻辑的一个不同之处在于Hoare三元组的定义. "
      "回忆我们把Hoare三元组定义为"
      (MB (: (HtP $P $e Φ) $defeq (Pers (@ (&wand $P (WpP #f $e Φ))))) ".")
      "在Coq中它们的定义略有不同, 使用的是与带任意后条件的最弱前条件规约类似的使用方式. "
      "具体来说, 它们被定义为"
      (MB (: (HtP $P $e Φ $E:script) $defeq
             (Pers (par0 (: $forall Ψ $sep
                            (&wand $P (Later (@ (: $forall $v $sep (&wand (Ph $v) (Ps $v)))))
                                   (WpP $E:script $e Ψ)))))) ".")
      "如果没有later模态, 这两个定义就会相当平凡地等价. "
      "引入later模态的原因是技术性的, 纯粹是为了方便.")
   ((Exercise #:id "e-15.1")
    "证明对于" (Em "不是值的") "表达式" $e ", 这两个定义在逻辑上是等价的.")
   (P "因此, 它们唯一略有不同的地方是在值上. 但由于这些三元组在实践中从不用于值, "
      "它们只用于顶层的规约, 所以这无关紧要.")
   ))
