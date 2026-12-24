#lang racket
(provide podtt_p4)
(require SMathML "podtt_defs.rkt")
(define (Tilde x) (Mover #:attr* '((accent "true")) x (Mo "~")))
(define $γbar (Mover #:attr* '((accent "true")) $gamma (Mo "&macr;")))
(define $N~ (Tilde $N))
(define $z~ (Tilde $z))
(define $s~ (Tilde $s))
(define (N~ n) (_ $N~ n))
(define $absurd^ (&prime $absurd))
(define (Absd b) (app $absurd b))
(define $bif^ (&prime $bif))
(define $A+B (&+ $A $B))
(define $Γ+ (ext Γ (@+ $A $B)))
(define $c_l (_ $c $l))
(define $c_r (_ $c $r))
(define (inl x) (app $inl x))
(define (inr x) (app $inr x))
(define $pinl (p. (inl q)))
(define $pinr (p. (inr q)))
(define (Case a b c) (appl $case a b c))
(define $Hcl (Of $ΓA $c_l (sb $C $pinl)))
(define $Hcr (Of (ext Γ $B) $c_r (sb $C $pinr)))
(define (Suc n) (app $suc n))
(define (Rec a b c) (appl $rec a b c))
(define $Azero (sb $A (id. $zero)))
(define $psuc (p. (Suc q)))
(define $ΓNatA (ext Γ $Nat $A))
(define $Astep (sb $A (ext (p^ $2) (Suc (sb q p)))))
(define $Haz (Of Γ $a_z $Azero))
(define $Has (Of $ΓNatA $a_s $Astep))
(define $Hn (Of Γ $n $Nat))
(define $NatA (IsT $ΓNat $A))
(define $n+1 (&+ $n $1))
(define $sig (&\|-> $N (&uplus Unit* $N)))
(define $Alg (tu0 $N $z $s))
(define $NatAlg (tu0 $NN $0 (&+ $blank $1)))
(define $NatObj (tu0 $Nat $zero (Suc $blank)))
(define $0:b (Bf "0"))
(define $X/YX (: $X (_ $c* $Y) $X))
(define podtt_p4
  (list
   (H3. "归纳类型: " $Void ", " $Bool ", " $+ ", " $Nat #:id "sec-2.5")
   (P "我们现在把注意力转向" (Em "归纳类型") ", 即具有归纳原理的数据类型. 与" (SecRef "2.4") "中的类型形成子 (它们通常被"
      (Q "硬编码") "进类型论之中 {原注: 这是一种过度简化: 在实践中, " Σ "和" $Unit "通常是作为" (Em "依赖记录类型") " " (Bib "Pol02")
      " 的特例得到的, 即具有命名投影的" $n "元" Σ "-类型.}) 不同, 归纳类型通常被规定为理论的扩展 (数据类型声明), 通过归纳模式 "
      (Bib "Dyb94" "CP90") " 来进行, 或者在理论背景下被编码为称作W-类型的良基树 " (Bib "Mar82" "Mar84b")
      ". 这些模式可以" (Em "无止境地") "扩展, 以处理越来越复杂的归纳定义形式, 包括带索引的归纳 " (Bib "Dyb94") ", 互归纳, 归纳-递归 " (Bib "Dyb00")
      ", 归纳-归纳 " (Bib "NS12") ", 商归纳-归纳 " (Bib "KKA19") ", 诸如此类.")
   (P "为简单起见, 我们将注意力限制于四个具体的类型" -- "空类型, 布尔类型, 余积和自然数" -- "它们说明了在类型论中规定归纳类型时出现的基本问题. 不幸的是, 我们将立即需要改良"
      (ERef "2.4.4") ".")
   (H4* "空类型" #:id "sec-2.5.1")
   (P "我们从空类型" $Void "开始, 它是一个" (Q "没有元素的类型") ". 在逻辑上, 这个类型对应于假命题, 所以除了从局部假设推导出矛盾之外, 应该没有任何方法构造"
      $Void "的元素 (假的一个证明).")
   (P "类型形成子是直接的: 在" Γ "中自然的一个常量" (&in (_ $Void Γ) (TyS Γ)) ", 或者"
      (MB (Rules (Rule (Ctx Γ) (IsT Γ $Void))
                 (Rule $subst (EqT Δ (sγ $Void) $Void)))))
   (P "至于" $Void "的元素, 一个显而易见的猜测是说空类型在每个上下文中的元素是空集, 即在" Γ "中自然地,"
      (MB (split8 (&: (_ $iota Γ) (&cong (TmS Γ $Void) $empty)) (Txt "(!?)")))
      "然而, 这不可能是对的, 因为" $Void "在某些上下文中" (Em "确实") "具有元素" -- "单是变量规则就迫使" (&in q (TmS $ΓVoid $Void))
      ", 而其他类型形成子可以进一步为" $Void "增添居留元, 例如"
      (&in (appl $app q $unit) (TmS (ext Γ (PiT $Unit $Void)) $Void)) ".")
   (P (B "插曲: 映入, 映出") " 为了看出如何继续, 让我们到集合论中作一次短暂的逗留. 有几种方式来定义两个集合的积" (&c* $A $B)
      ", 例如将其构造为有序对的集合" (SetOf (tu0 $a $b) (&conj (&in $a $A) (&in $b $B))) ", 或者甚至更明确地构造为集合"
      (SetOf (setE (setE $a) (setE $a $b)) (&conj (&in $a $A) (&in $b $B)))
      ". 然而, 除了这些显式的构造之外, 也可以在同构的意义下" (Em "刻画") "集合" (&c* $A $B) ": 它是这样的集合, 使得每个函数"
      (&-> $X (&c* $A $B)) "由一对函数" (&-> $X $A) "和" (&-> $X $B) "确定, 反之亦然.")
   (P "类似地, 我们可以将单元素集" $one "刻画为这样的集合, 使得对于所有集合" $X ", 恰有一个函数" (&-> $X $one)
      ". 事实上, 这两种刻画都是" (ERef "2.4.4") "的集合论类似物, 其中" $X "扮演了上下文" Γ "的角色.")
   (P "经过一番思考, 我们意识到对零元素集 (空集) " $0:b "的类似刻画要别扭得多: 当" $X "为空时恰有一个函数" (&-> $X $0:b)
      ", 而当" $X "非空时没有函数" (&-> $X $0:b) ". 原来, 在这种情况下考虑" (Em "从") $0:b (Em "出发") "的函数比考虑" (Em "进入") "它的函数更为优雅: 对于所有集合"
      $X ", 零元素集" $0:b "恰有一个函数" (&-> $0:b $X) ".")
   ((Ex "2.18")
    "假设" $Z "是一个集合, 使得对于所有集合" $X "恰有一个函数" (&-> $Z $X) ". 证明" $Z "同构于空集.")
   (P (B (Span "重新审视" $Void)) " 回忆一下" (SecRef "2.3") "中所说的项对应于" (Q "从" Γ "到" $A "的依赖函数") ". 在" (SecRef "2.4")
      "中, 我们只考虑了那些容易用从任意上下文" Γ (Em "进入") "该类型形成子的映射来刻画的类型形成子" $T ": 在每种情况下, 我们都将映射/项" (TmS Γ $T)
      "定义为自然同构于" $T "的引入规则的数据.")
   (P "为了刻画从" $Void (Em "映出") "到任意类型" $A "的映射, 我们不能让上下文完全不受约束; 作为替代, 我们对于所有" (Ctx Γ) "和" (IsT $ΓVoid $A)
      "来刻画映射/项" (TmS $ΓVoid $A) ", 回忆一下" -- "根据" Π "-类型的规则" -- "它们等价地是上下文" Γ "中从" $Void "出发的依赖函数, 即"
      (Of Γ $f (PiT $Void $A)) ".")
   ((AdvRemark #:id "e-2.5.1")
    "将上下文和代换的范畴写作" $C:script ", 根据" (ERef "2.3.4") ", 项" (TmS Γ $A) "是从" Γ "到" $A "的" (Q "依赖态射")
    ", 其意义在于它们是切片范畴" (&/ $C:script Γ) "中的通常态射" (&-> Γ $ΓA) ". 因此, 对于" (Em "右伴随") "的类型操作" $G
     -- "即" (SecRef "2.4") "中的那些" -- "直接描述" (TmS Γ (app $G $A)) "是容易的."
    (P "对于" (Em "左伴随") "的类型操作" $F ", 情况则更加棘手. 类型论从根本上是" (Q "偏右")
       "的, 因为它的判断关心的是从任意上下文到固定类型的映射, 而非反过来. 因此, 为了讨论依赖态射" (&-> (app $F $X) $A)
       ", 我们必须谈论" (TmS (ext Γ (app $F $X)) $A) "的元素, 不仅对环境上下文/切片" Γ "进行量化, 而且也对我们映射进入的类型" $A "进行量化.")
    (P "令人困惑的是, 尽管依赖和是拉回的左伴随, 但是我们在定义" Σ "-类型时并没有遇到问题. 这是因为" Σ "也是将" $A "发送到" (_ id $A)
       "的函子" (&-> $C:script (^ $C:script $->)) "的右伴随, 而我们公理化的正是后一视角. 左伴随的公理化出现在某些系统之中, 特别是在带有存在类型的编程语言中, 其措辞为"
       (split1 (Bf "let") (&= (tu0 $a $b) $p) (Bf "in") $x) "."))
   (P "将所有这些想法组合在一起, 我们将" $Void "定义为这样的类型: 在" Γ "中自然地, 对于任意的依赖类型" $A ", 从" $Void "到" $A
      "恰有一个依赖函数:"
      (MB (&: (rho Γ $A) (&cong (TmS $ΓVoid $A) Unit*))))
   (P "概括一下不正确的定义" (&cong (TmS Γ $Void) $empty) "与上述正确的定义之间的区别: 前者陈述" (TmS Γ $Void)
      "是最小的集合 (在映射进入所有其他集合的意义上), 而后者陈述在任意上下文中, " $Void "是最小的" (Em "类型")
      ". 更诗意地说, 在判断的层面上我们可以看到" $Void "并不总是空的, 但在类型的层面上, 每个类型都" (Q "相信") $Void "是空的.")
   (P "将" (rho Γ $A) "展开为推理规则, 我们得到:"
      (MB (Rules (Rule #:tag $pencil (Ctx Γ) (IsT $ΓVoid $A) (Of $ΓVoid $absurd^ $A))
                 (Rule #:tag $pencil (Ctx Γ) (Of $ΓVoid $a $A) (EqOf $ΓVoid $absurd^ $a $A)))))
   (P "我们用" $pencil "标记了这些规则, 以表示它们是暂定的. 在实践中, 正如先前对" (^ $lambda $-1)
      "所讨论的, 使用结论约束了其上下文形状的规则是很别扭的; 更标准的做法是呈现一个等价的公理化" (&:= (Absd $b) (sb $absurd^ $id.b))
      ", 它像" $app "一样" (Q "内置了一个切") ":"
      (MB (Rules (Rule (Of Γ $b $Void) (IsT $ΓVoid $A) (Of Γ (Absd $b) $Ab))
                 (Rule $subst (Of Γ $b $Void) (IsT $ΓVoid $A)
                       (EqOf Δ (sγ (Absd $b)) (Absd (sγ $b)) (sb $A $subst-b)))))
      (MB (Rule #:tag $pencil (Of Γ $b $Void) (Of $ΓVoid $a $A) (EqOf Γ (Absd $b) (sb $a $id.b) $Ab))))
   (P "项" (Absd $blank) "被称为" $Void "的" (Em "归纳原理") ", 其意义在于, 它允许用户通过对" $Void
      "的每个构造子证明一个定理成立, 来对所有类型为" $Void "的项证明该定理, 而" $Void "没有任何构造子.")
   (P "鉴于我们对" $Void "的定义, 我们将" (ERef "2.4.4") "更新如下:")
   ((Slogan #:id "e-2.5.2")
    "类型论中的一个联结词由以下两者给出: (1) 一个自然的类型形成操作" $Upsilon:normal ", 以及 (2) 以下两者之一:"
    (Ul #:attr* '((style "list-style: none"))
        (Li "2.1. 一个将" (TmS Γ $Upsilon:normal) "与由判断确定的结构联系起来的自然同构, 或者")
        (Li "2.2. 对于所有" (IsT (ext Γ $Upsilon:normal) $A) ", 一个将" (TmS (ext Γ $Upsilon:normal) $A) "与由判断确定的结构联系起来的自然同构.")))
   (P (Absd $blank) "的最后一条规则, 即" $eta "原理, 对不一致的上下文中的项蕴涵了一个非常强的相等原理 (" (ExRef "2.21")
      "), 我们在以下的一系列练习中将其推导出来. 出于这个原因, 并且因为这条规则在外延相等存在的情况下是可推导的 (" (SecRef "2.5.5")
      "), 我们暂时将其视为暂定的" $pencil ".")
   ((Lemma #:id "e-2.5.3")
    "如果" (Of Γ $b_0 $Void) "且" (Of Γ $b_1 $Void) ", 那么" (EqOf Γ $b_0 $b_1 $Void) ".")
   ((proof)
    "假设我们被给定" (Of Γ (&cm $b_0 $b_1) $Void) ", 并考虑项" (Of (ext Γ $Void $Void) (&cm q (sb q p)) $Void)
    ". 因为这两个项都是集合" (TmS (ext Γ $Void $Void) $Void) "的元素, 而这个集合恰有一个元素, 所以它们必须是相等的. 因此, 我们得出以下结论:"
    (MB (Calc (list $b_1 (sb q (ext id $b_0 $b_1)))
              (list #f (sb q p (ext id $b_0 $b_1)))
              (list #f (sb q (id. $b_0)))
              (list #f $b_0))))
   ((Ex "2.19")
    "固定" $subst ", 证明至多存在一个满足" (&= (&compose p $γbar) $gamma) "的代换" (Of Δ $γbar $ΓVoid) ".")
   ((Ex "2.20")
    "令" (IsT $ΓVoid $A) "且" (Of Γ $a $Ab) ". 证明" (EqT $ΓVoid (sb $A (&compose $id.b p)) $A) ", 并因此有" (Of $ΓVoid (sb $a p) $A) ".")
   ((Ex "2.21")
    "使用前一练习和" $eta "规则推导以下规则."
    (MB (Rule #:tag $derivable (Of Γ $b $Void) (IsT $ΓVoid $A) (Of Γ $a $Ab) (EqOf Γ $a (Absd $b) $Ab))))
   ((Ex "2.22")
    "我们包含了规则" (EqOf Δ (sγ (Absd $b)) (Absd (sγ $b)) (sb $A $subst-b)) ", 但事实上它可以使用" $eta "规则推导出来. 证明这一点.")
   ((Ex "2.23")
    "在" (ERef "2.5.1") "中, 我们声称" Σ "-类型既允许" (Q "映入") "刻画 (如在" (SecRef "2.4.3") "中), 也允许" (Q "映出")
    "刻画. 证明在" Γ "中自然地存在一个同构"
    (MB (&cong (TmS (ext Γ $SigAB) $C)
               (TmS $ΓAB (sb $C (ext (p^ $2) (PairT (sb q p) q)))))))
   (H4* "布尔类型" #:id "sec-2.5.2")
   (P "我们现在转向布尔类型" $Bool ", 一个" (Q "具有两个元素的类型") ". 类型形成子再一次是直接的: 在" Γ "中自然地有"
      (&in (_ $Bool Γ) (TyS Γ)) ", 或者"
      (MB (Rules (Rule $ (IsT Γ $Bool))
                 (Rule $subst (EqT Δ (sγ $Bool) $Bool)))))
   (P "同样清楚的是, 我们想要" $Bool "的两个构造子" $btrue "和" $bfalse ", 它们在" Γ "中是自然的:"
      (MB (Rules (Rule $ (Of Γ $btrue $Bool))
                 (Rule $ (Of Γ $bfalse $Bool))
                 (Rule $subst (EqOf Δ $btrue (sγ $btrue) $Bool))
                 (Rule $subst (EqOf Δ $bfalse (sγ $bfalse) $Bool)))))
   (P "牢记" (ERef "2.5.2") ", 有两种可能的方式来完成我们对" $Bool "的公理化. 与" $Void "一样, 定义"
      (&: $iota (&cong (TmS Γ $Bool) (setE $bigstar (&prime $bigstar)))) "是诱人但不正确的; 尽管自然变换" (^ $iota $-1) "等价于我们关于" $btrue "和" $bfalse
      "的规则, 但是" $iota "没有考虑到类型为" $Bool "的变量或者在非空上下文中出现的其他不定布尔值. {原注: 即便变量" (&: $x $Bool) "代表" $btrue "或" $bfalse
      "之一, " $x "本身也必须是一个不等于任何一个构造子的不定布尔值; 否则恒等函数" (&: (Lam $x $x) (&-> $Bool $Bool))
      "就会是一个常函数.} 因此, 我们必须转而通过给出一族自然同构于" (TmS $ΓBool $A) "的集合, 来刻画从" $Bool (Em "映出") "的映射.")
   (P "所以, 项" (Of $ΓBool $a $A) "应该是什么? 通过代换, 这样的项显然确定了一对项" (Of Γ $atrue $Atrue) "和" (Of Γ $afalse $Afalse)
      ". 反过来, 如果" $btrue "和" $bfalse "是" (Q "仅有") "的布尔值, 那么这样的一对项就应该唯一地确定" (TmS $ΓBool $A) "的元素, 其意义在于, 为了从" $Bool
      "映出, 只需解释在" $btrue "上和在" $bfalse "上做什么就足够了.")
   (P "为了将这个想法形式化, 让我们将把" (&in $a (TmS $ΓBool $A)) "发送到序对" (tu0 $atrue $afalse) "的函数写作" $boolmap
      ". 为了完成我们对" $Bool "的规定, 我们要求这个映射是一个自然同构. 总而言之, 在" Γ "中自然地我们有:"
      (MB (Lines (&in (_ $Bool Γ) (TyS Γ))
                 (&in (&cm (_ $btrue Γ) (_ $bfalse Γ)) (TmS Γ $Bool))
                 (&: $boolmap (&cong (TmS $ΓBool $A) (&c* (TmS Γ $Atrue) (TmS Γ $Afalse)))))))
   ((Remark #:id "e-2.5.4")
    "正向映射" $boolmap "已经在" Γ "中是自然的, 所以正如在" (ExRef "2.9") "中那样, 要求这个映射是自然同构等价于仅仅要求它对每个" Γ "都有逆.")
   (P "这个定义在几个方面都值得注意. 我们第一次不仅要求某个自然同构的存在, 而且要求" (Em "一个特定的映射")
      "是自然同构; 此外, 因为这个映射是用" $btrue "和" $bfalse "来定义的, 所以必须在自然同构本身之前断言它们. 我们相应地更新我们的口号:")
   ((Slogan #:id "e-2.5.5")
    "类型论中的一个联结词由以下两者给出: (1) 一个自然的类型形成操作" $Upsilon:normal ", 以及 (2) 以下两者之一:"
    (Ul #:attr* '((style "list-style: none"))
        (Li "2.1. 一个将" (TmS Γ $Upsilon:normal) "与由判断确定的结构联系起来的自然同构, 或者")
        (Li "2.2. " $Upsilon:normal "的一集自然的项构造子, 对于所有" (IsT (ext Γ $Upsilon:normal) $A) ", 它们确定了一个将"
            (TmS (ext Γ $Upsilon:normal) $A) "与由判断确定的结构联系起来的自然同构.")))
   (P "在" $Void "的情况下没有项构造子需要规定, 并且因为任何东西和" Unit* "之间至多有一个(自然)同构, 所以没有必要规定底层的映射. 然而, 一般而言, 我们强调规定这个映射是至关重要的; 这样做确保了当我们在"
      $btrue "和" $bfalse "上" (Q "分情况") "定义一个函数时, 将该函数应用于" $btrue "或" $bfalse
      "会恢复所规定的情况, 而不是其他什么东西. 另一方面, 因为我们已经规定了底层的映射, 所以它是同构就是一个" (Em "性质")
      ", 而不是额外的结构: 至多有一个可能的逆.")
   (P "放眼全局, 我们对" $Bool "的定义与我们在" (SecRef "2.5.1") "中对" $Void "的定义具有类似的效果: " (TmS Γ $Bool)
      "在判断的层面上" (Em "不") "是集合" (setE $btrue $bfalse) ", 但是每个类型都" (Q "相信") "它是. 这就是类型论归纳原理的作用.")
   ((AdvRemark #:id "e-2.5.6")
    "从范畴的视角来看, " (ERef "2.5.5") "中的选项2.2断言, 从" $Upsilon:normal "的构造子到" $Upsilon:normal "的项的包含映射" (Em "左正交") "于所有类型. 左正交于一类对象并且其陪域属于该类的映射被称为"
    (Em "纤维化替换") "; 因此我们已经将" (TmS $blank $Void) "和" (TmS $blank $Bool)
    "定义为恒为零元素的预层和恒为两元素的预层的纤维化替换. 这一视角对于同伦类型论的早期工作 " (Bib "AW09")
    " 以及自然模型中内涵相等类型的表述 " (Bib "Awo18") " 都至关重要.")
   (P "剩下要做的是将我们的自然同构展开为推理规则. 正向映射没有额外的规则, 它就是以" (id. $btrue) "和" (id. $bfalse)
      "进行的代换. 正如读者可能已经猜到的, 反向映射实质上就是依赖的" $bif ": {原注: 逆映射直接落在" $ΓBool "中而不是" Γ "中, 但正如" $absurd^ " (" (SecRef "2.5.1")
      ") 那样, 我们采用一种更标准的呈现, 其中所有结论都具有一般的上下文; 见" (ExRef "2.24") ".}"
      (MB (Rule $BoolA $Hat $Haf $Hb (Of Γ (If $a_t $a_f $b) $Ab)))
      (MB (Rule (Stack $subst (split8 $BoolA $Hat $Haf $Hb))
                (EqOf Δ (sγ (If $a_t $a_f $b)) (If (sγ $a_t) (sγ $a_f) (sγ $b)) (sb $A $subst-b)))))
   (P $bif "是" $boolmap "的逆这一事实表达了" $beta "和" $eta "律:"
      (MB (Rule $BoolA $Hat $Haf
                (split8 (EqOf Γ (If $a_t $a_f $btrue) $a_t $Atrue)
                        (EqOf Γ (If $a_t $a_f $bfalse) $a_f $Afalse))))
      (MB (Rule #:tag $pencil $BoolA (Of $ΓBool $a $A) $Hb
                (EqOf Γ (If $atrue $afalse $b) (sb $a $id.b) $Ab))))
   (P $beta "律" -- "前两个等式" -- "或许比" $eta "律更为熟悉, 后者实际上断言任意两个依赖于" $Bool "的项相等, 如果 (且仅如果) 它们在" $btrue "和" $bfalse "上相等. ("
      $eta "规则有时被分解为一个" (Q "局部展开") "和一集" (Q "交换转换") ".) 尽管在语义上得到了证成, 但通常会对所有归纳类型省略判断性的" $eta
      "律, 因为它们不是句法导向的, 因而难以实现, 而且因为它们在外延相等存在的情况下是可推导的 (" (SecRef "2.5.5") ").")
   ((Ex "2.24")
    "正如" (SecRef "2.5.1") "中的" $absurd "/" $absurd^ "和" (SecRef "2.4.2") "中的" $app "/" (^ $lambda $-1) "那样, " $bif
    "也有一个更直接地反映了自然同构的等价呈现. 证明以下关于" $bif^ "的规则等价于我们关于" (If $a_t $a_f $b) "的规则:"
    (MB (Rule $BoolA $Hat $Haf (Of $ΓBool (appl $bif^ $a_t $a_f) $A)))
    (MB (Rule $BoolA $Hat $Haf
              (Stack (EqOf Γ (sb (appl $bif^ $a_t $a_f) (id. $btrue)) $a_t $Atrue)
                     (EqOf Γ (sb (appl $bif^ $a_t $a_f) (id. $bfalse)) $a_f $Afalse))))
    (MB (Rule $BoolA (Of $ΓBool $a $A) (EqOf $ΓBool (appl $bif^ $atrue $afalse) $a $A)))
    "为什么我们可以省略" $bif^ "的代换规则, 但是不能省略" $bif "的?")
   (H4* "余积" #:id "sec-2.5.3")
   (P "我们的下一个例子是余积类型" $A+B ", 即" (Q $A "和" $B "的无交并") ". 这个归纳类型形成子遵循与布尔类型相同的模式, 但引入了一个重要的微妙之处. 与" Π "-类型, " Σ
      "-类型和" $Eq "-类型一样, " $+ "类型形成子接受参数, 在这种情况下是同一上下文中的一对类型:"
      (MB (Rules (Rule (IsT Γ $A) (IsT Γ $B) (IsT Γ $A+B))
                 (Rule $subst (IsT Γ $A) (IsT Γ $B) (EqT Δ (sγ (@+ $A $B)) (&+ $Aγ (sγ $B)))))))
   (P "与" $Bool "一样, " $A+B "有两个构造子; 与" $Bool "不同, 它的构造子是一元 (而非零元) 操作, 其参数分别具有类型" $A "和" $B ":"
      (MB (Rules (Rule (Of Γ $a $A) (IsT Γ $B) (Of Γ (inl $a) $A+B))
                 (Rule (Of Γ $b $B) (IsT Γ $A) (Of Γ (inr $b) $A+B))))
      (MB (Rules (Rule $subst (Of Γ $a $A) (IsT Γ $B) (EqOf Δ (sγ (inl $a)) (inl (sγ $a)) (&+ $Aγ (sγ $B))))
                 (Rule $subst (Of Γ $b $B) (IsT Γ $A) (EqOf Δ (sγ (inr $b)) (inr (sγ $b)) (&+ $Aγ (sγ $B)))))))
   (P $inl "和" $inr "这两个名字是惯用的, 它们是类型" $A "和" $B "到余积" $A+B "的左注入 (left injection) 和右注入 (right injection) 的缩写. 类型" $A+B "是无交并, 其意义在于即使在"
      (&= $A $B) "的情况下, 这些注入也是有区别的.")
   (P "遵循以" $Bool "所确立的模式, 我们断言从" $A+B "映出的映射由它们在其两个构造子" (inl $blank) "和" (inr $blank) "上的行为唯一地确定. 在这种情况下, 因为构造子" (inl $blank)
      "具有类型" (Q (&-> $A (@+ $A $B))) ", 所以" (Q "由其在" (&: (inl $a) $A+B) "上的行为确定") "这一条件恰当地是相对于一个变量" (&: $a $A)
      "来陈述的 (对于" (inr $b) "和变量" (&: $b $B) "也是类似的).")
   (P "因此, " $A+B "的映出性质涉及两个代换"
      (MB (Tab "right center left"
               (list (star (@ $pinl)) $: (&-> (TmS $Γ+ $C) (TmS $ΓA (sb $C $pinl))))
               (list (star (@ $pinr)) $: (&-> (TmS $Γ+ $C) (TmS (ext Γ $B) (sb $C $pinr))))))
      "其中第一个将" (&in $c (TmS $Γ+ $C)) "发送到" (&in (sb $c $pinl) (TmS $ΓA (sb $C $pinl))) ", 实质上是将类型为" (Q (&-> (@+ $A $B) $C))
      "的输入映射与左注入" (Q (&-> $A (@+ $A $B))) "进行前复合 (只不过" $C "依赖于" $A+B ", 并且眼前的一切都依赖于" Γ ").")
   (P "除了这些代换不落在上下文" Γ "中之外, 对" $A+B "的规定与对" $Bool "的规定如出一辙. 在" Γ "中自然地, 我们有形成和引入规则"
      (MB (Tab "right center left"
               (list (_ $+ Γ) $: (&-> (@c* (TyS Γ) (TyS Γ)) (TyS Γ)))
               (list (_cm $inl Γ $A $B) $: (&-> (TmS Γ $A) (TmS Γ $A+B)))
               (list (_cm $inr Γ $A $B) $: (&-> (TmS Γ $B) (TmS Γ $A+B)))))
      "并且我们断言对于所有" (IsT $Γ+ $C) ", 以下映射是一个自然同构:"
      (MB (Lines (: (tu0 (star (@ $pinl)) (star (@ $pinr))) $:)
                 (Ind 2 (&cong (TmS $Γ+ $C) (&c* (TmS $ΓA (sb $C $pinl)) (TmS (ext Γ $B) (sb $C $pinr))))))))
   (P "展开这个自然同构的反方向并内置一个切, 我们得到以下" (Q "情况区分") "消去子和代换规则:"
      (MB (Rule (Stack (split8 (IsT Γ $A) (IsT Γ $B) (IsT $Γ+ $C))
                       (split8 $Hcl $Hcr (Of Γ $p $A+B)))
                (Of Γ (Case $c_l $c_r $p) (sb $C (id. $p)))))
      (MB (Rule (Stack (split8 $subst (IsT Γ $A) (IsT Γ $B) (IsT $Γ+ $C))
                       (split8 $Hcl $Hcr (Of Γ $p $A+B)))
                (EqOf Δ (sγ (Case $c_l $c_r $p))
                      (Case (sb $c_l $γA) (sb $c_r (ext $gamma $B)) (sγ $p))
                      (sb $C (ext $gamma (sγ $p))))))
      "以及两条" $beta "律:"
      (MB (Rule (Stack (split8 (Of Γ $a $A) (IsT Γ $B) (IsT $Γ+ $C)) (split8 $Hcl $Hcr))
                (EqOf Γ (Case $c_l $c_r (inl $a)) (sb $c_l $id.a) (sb $C (id. (inl $a))))))
      (MB (Rule (Stack (split8 (Of Γ $b $B) (IsT Γ $A) (IsT $Γ+ $C)) (split8 $Hcl $Hcr))
                (EqOf Γ (Case $c_l $c_r (inr $b)) (sb $c_r $id.b) (sb $C (id. (inr $b))))))
      "和常常被省略的" $eta "律:"
      (MB (Rule #:tag $pencil (IsT $Γ+ $C) (Of $Γ+ $c $C) (Of Γ $p $A+B)
                (EqOf Γ (Case (sb $c $pinl) (sb $c $pinr) $p) (sb $c (id. $p)) (sb $C (id. $p))))))
   ((Ex "2.25")
    "使用余积类型, 我们可以定义" (&:= $Bool (&+ $Unit $Unit)) ". 通过定义" $btrue "和" $bfalse ", 并证明典范映射"
    (&-> (TmS $ΓBool $A) (&c* (TmS Γ $Atrue) (TmS Γ $Afalse))) "是自然同构来完成这个过程.")
   (H4* "自然数" #:id "sec-2.5.4")
   (P "我们最后一个归纳类型的例子是自然数类型" $Nat ", 即" (Q "在" (&: $zero $Nat) "和" (&: (Suc $blank) (&-> $Nat $Nat)) "下封闭的最小类型")
      ". 自然数在概念上类似于" $Bool "和" $+ ", 但是" (Suc $blank) "的递归本性使情况显著地复杂化. 形成和引入规则仍然是直接的:"
      (MB (Rules (Rule $ (IsT Γ $Nat)) (Rule $ (Of Γ $zero $Nat)) (Rule $Hn (Of Γ (Suc $n) $Nat))))
      (MB (Rules (Rule $subst (EqT Δ (sγ $Nat) $Nat))
                 (Rule $subst (EqOf Δ (sγ $zero) $zero $Nat))
                 (Rule $subst $Hn (EqOf Δ (sγ (Suc $n)) (Suc (sγ $n)) $Nat)))))
   (P "与" $Bool "和" $+ "一样, 我们可能会想象要求从" $Nat "映出的映射由它们在" $zero "和" (Suc $blank) "上的行为确定, 即要求代换"
      (MB (Tab "right center left"
               (list (star (@ (id. $zero))) $: (&-> (TmS $ΓNat $A) (TmS Γ $Azero)))
               (list (star (@ $psuc)) $: (&-> (TmS $ΓNat $A) (TmS $ΓNat (sb $A $psuc))))))
      "对每个" $NatA "都确定一个自然同构"
      (MB (split4
           (Lines (: (tu0 (star (@ (id. $zero))) (star (@ $psuc))) $:)
                  (Ind 2 (&cong (TmS $ΓNat $A) (&c* (TmS Γ $Azero) (TmS $ΓNat (sb $A $psuc))))))
           (Txt "(!?)"))))
   (P "原来这不是正确的定义, 但首先请注意, 第一个代换将我们从" $ΓNat "移动到" Γ ", 因为构造子" $zero "是零元的, 而第二个代换将我们从" $ΓNat "移动到同样的" $ΓNat
      ", 因为构造子" (Suc $blank) "具有类型" (Q (&-> $Nat $Nat)) "; 如果" (Suc $blank) "的参数具有类型" $X "而非" $Nat ", 那么后一个代换就会是" (Of (ext Γ $X) $psuc $ΓNat) ".")
   (P "但鉴于" (Suc $blank) (Em "是") "递归的" -- "将" $Nat "带到" $Nat  -- "我们现在第一次在用一个自然同构来定义一个判断, 而该同构的" (Em "右侧也") "含有我们正在试图定义的那同一个判断, 即"
      (TmS $ΓNat $..h) ", 也就是上下文" $ΓNat "中的项. 因此, 这个自然同构与其说是其左侧的一个" (Em "定义") ", 倒不如说是左侧必须满足的一个" (Em "方程")
       -- "原则上, 这个方程可能对" (TmS $ΓNat $A) "有许多不同的解, 也可能根本没有解.")
   (P (B "插曲: 初始代数") " 这个方程实质上断言自然数是一个满足同构" (&cong $N (&uplus Unit* $N)) "的集合" $N
      " {原注: 为什么? 使用代数记号并忽略依赖, 这个方程陈述" (&cong (^ $A (&c* Γ $N)) (&c* (^ $A Γ) (^ $A (&c* Γ $N)))) ", 它可以化简为"
      (&cong (@c* Γ $N) (&uplus Γ (@c* Γ $N))) ", 因而" (&cong $N (&uplus Unit* $N)) ".}, 其中反向映射为" $N "配备了" (&in $zero $N) "和"
      (&: (Suc $blank) (&-> $N $N)) "的一种" (Q "实现") "选择. 自然数集" $NN "连同" (&:= $zero $0) "和" (&:= (Suc $n) $n+1)
      "是一个解, 但还有无穷多个" (Em "其他的") "解, 例如" (&cup $NN (setE $inf)) "连同" (&:= $zero $0) ", " (&:= (Suc $n) $n+1) "和" (&:= (Suc $inf) $inf) ".")
   (P "尽管如此, 人们可能会想象" $NatAlg "在某种方式上是一个特异的解, 而且的确, 它是带有点" (&in $z $N) "和自函数" (&: $s (&-> $N $N)) "的" (Q "最小") "集合" $N
       -- "在这里我们放弃了" (tu0 $z $s) "是同构的要求" -- "其意义在于, 对于任意的" $Alg ", 存在唯一的函数" (&: $f (&-> $NN $N)) "满足" (&= (app $f $0) $z) "和"
      (&= (app $f $n+1) (app $s (app $f $n))) ". 这样的三元组" $Alg "被称为签名" $sig "的" (Em "代数") ", 代数之间保持结构的函数被称为" (Em "代数同态")
      ", 而具有上述极小性质的代数则是" (Em "初始代数") ".")
   (P "上述定义直接扩展到依赖的代数和同态: 给定一个通常的代数" $Alg ", " $Alg "上的一个" (Em "显示代数") "是一个三元组, 由一个以" $N "为索引的集合族"
      (_ (cur0 (N~ $n)) (&in $n $N)) ", 一个元素" (&in $z~ (N~ $z)) ", 以及一个函数" (&: $s~ (&-> (@: $n $N) (N~ $n) (N~ (app $s $n)))) "构成 " (Bib "KKA19")
      ". 给定自然数代数" $NatAlg "上的任意显示代数" (tu0 $N~ $z~ $s~) ", 再次存在唯一的函数" (&: $f (&-> (@: $n $NN) (N~ $n))) "满足" (&= (app $f $0) $z~) "和"
      (&= (app $f $n+1) (appl $s~ $n (app $f $n))) ". 读者很可能熟悉在" (Em "命题") "而非集合中取值的" $NN "上的显示代数这一特例:"
      (MB (Fa (&: $P (&-> $NN (Bf "Prop")))
              (&==> (app $P $0) (@ (Fa $n (&==> (app $P $n) (app $P $n+1)))) (Fa $n (app $P $n))))))
   ((AdvRemark #:id "e-2.5.7")
    $Alg "上的显示代数的数据等价于进入" $Alg "的代数同态的数据, 其中这个等价的正方向将族" (_ (cur0 (N~ $n)) (&in $n $N)) "发送到第一投影"
    (&-> (@ (Sum (&in $n $N) (N~ $n))) $N) ". 因此, 自然数代数上的显示代数是一个同态" (&-> $N~ $NN) "; " $NN
    "的初始性蕴涵这个映射具有唯一的截面同态, 它展开为上面陈述的依赖泛性质.")
   ((Remark #:id "e-2.5.8")
    "正如" (ChRef "3") "和" (ChRef "6") "特别是附录B中所讨论的, 代数将在我们对类型论的句法和语义的理解中起核心作用: 我们将把类型论的规则看作一个(广义形式的)代数签名, 类型论本身是其初始代数, 而其模型恰是代数同态. 我们鼓励读者之后回到本节来观察, 前面的讨论预示了类型论本身的模型论.")
   (P (B "重新审视自然数") " 回到我们对" $Nat "的规定, 我们的形成和引入规则为签名" $sig "公理化了一个代数" $NatObj ", 但是我们所提议的" $+
      "式的自然同构并不蕴涵这个代数是初始的. 解决方案就是直接公理化" $NatObj "上的任何显示代数都允许唯一的从" $NatObj "出发的显示代数同态.")
   (P "展开定义, 我们要求在" Γ "中自然地, 并且对于任意的" (&in $A (TyS $ΓNat)) ", " (&in $a_z (TmS Γ $Azero)) "和" (&in $a_s (TmS $ΓNatA $Astep)) ", 我们有一个同构:"
      (MB (&: (rho Γ $A $a_z $a_s)
              (&cong (SetOf (&in $a (TmS $ΓNat $A))
                            (&conj (&= $a_z (sb $a (id. $zero)))
                                   (&= (sb $a_s (ext p q $a)) (sb $a $psuc))))
                     Unit*)))
      "使用命名变量更容易理解" $a_s "的类型: 它是上下文" (&cm Γ (&: $n $Nat) (&: $a (app $A $n))) "中类型为" (app $A (Suc $n)) "的一个项.")
   ((Remark #:id "e-2.5.9")
    "这是我们第三次用与" Unit* "的自然同构来定义联结词. 在" (SecRef "2.4.5") "中, 我们使用这样的同构来断言" $Unit "在每个上下文中都有唯一的元素; 在" (SecRef "2.5.1")
    "中, 我们对偶地断言" $Void "上的每个依赖类型都允许唯一的从" $Void "出发的依赖函数. 当前的定义类似于后者, 但限制于代数: " $Nat "上的每个显示代数都允许唯一的从" $Nat "出发的显示代数同态.")
   ((AdvRemark #:id "e-2.5.10")
    "鉴于" (ERef "2.5.6") "和" (ERef "2.5.9") ", 我们已经将" $Nat "定义为" (@ (&uplus $one $blank)) "-代数范畴中的初始对象的纤维化替换.")
   (P "以规则的形式, 自然同构的反方向陈述" $Nat "上的任何显示代数" (tu0 $A $a_z $a_s) "都产生一个从" $Nat "映出的映射,"
      (MB (Rule $Hn $NatA $Haz $Has (Of Γ (Rec $a_z $a_s $n) (sb $A (id. $n)))))
      "它与代换交换,"
      (MB (Rule (Stack (split8 $subst $Hn $NatA) (split8 $Haz $Has))
                (EqOf Δ (sγ (Rec $a_z $a_s $n))
                      (Rec (sγ $a_z) (sb $a_s (ext $gamma $Nat $A)) (sγ $n))
                      (sb $A (ext $gamma (sγ $n))))))
      "并且是一个显示代数同态, 也就是说, 这个映射将" $zero "发送到" $a_z ", 并将" (Suc $n) "发送到" (appl $a_s $n (app $rec $n)) ":"
      (MB (Rule $NatA $Haz $Has (EqOf Γ (Rec $a_z $a_s $zero) $a_z $Azero)))
      (MB (Rule $Hn $NatA $Haz $Has
                (EqOf Γ (Rec $a_z $a_s (Suc $n)) (sb $a_s (ext id $n (Rec $a_z $a_s $n))) (sb $A (id. (Suc $n)))))))
   (P "最后, 同样通常会被省略的" $Nat "的" $eta "规则表达了从" $Nat "到" (tu0 $A $a_z $a_s) "恰有一个显示代数同态: 如果" (Of $ΓNat $a $A) "是一个将" $zero "发送到" $a_z
      "并将" (Suc $n) "发送到" (appl $a_s $n (sb $a (id. $n))) "的项, 那么它就等于" (Rec $a_z $a_s q) "."
      (MB (Rule #:tag $pencil
                (Stack (split8 $NatA (Of $ΓNat $a $A) $Hn)
                       (split8 $Haz (EqOf Γ $a_z (sb $a (id. $zero)) $Azero))
                       (split8 $Has (EqOf $ΓNat (sb $a_s (ext p q $a)) (sb $a $psuc) (sb $A $psuc))))
                (EqOf Γ (Rec $a_z $a_s $n) (sb $a (id. $n)) (sb $A (id. $n))))))
   ((Ex "2.26")
    "使用命名变量而非" p "和" q "来重写第一条" $rec "规则, 并说服自己它表达了一种形式的自然数归纳.")
   ((Ex "2.27")
    "用" $rec "为" $Nat "定义加法. 我们强烈建议在本练习之前先解决" (ExRef "2.26") ", 以便使用标准的命名句法.")
   (P (B "归纳类型是初始代数") " 我们对" $Nat "的定义与" $Void ", " $Bool "和" $+ "的定义比最初看起来的更为相似. 事实上, 所有四个类型都是不同签名的初始代数, 尽管没有递归构造子使我们直到现在都能回避这套机制. 空类型"
      $Void "是签名" (&\|-> $X $0:b) "的初始代数: 一个(显示)" $0:b "-代数就只是一个没有额外数据的(依赖)类型, 所以初始性断言任何" (IsT $ΓVoid $A)
      "都允许唯一的从" $Void "出发的显示代数同态" -- "也就是没有额外条件的依赖函数.")
   (P "同样, " (tu0 $Bool $btrue $bfalse) "是" (&\|-> $X (&uplus Unit* Unit*)) "的初始代数. " $Bool "上的一个显示" (@ (&uplus Unit* Unit*)) "-代数是一个类型" $BoolA "以及两个项"
      $Hat "和" $Haf "; 初始性陈述对于任何这样的显示代数, 存在唯一的显示代数同态" (&-> (tu0 $Bool $btrue $bfalse) (tu0 $A $a_t $a_f)) ":"
      (MB (&: (rho Γ $A $a_t $a_f)
              (&cong (SetOf (&in $a (TmS $ΓBool $A)) (&conj (&= $a_t $atrue) (&= $a_f $afalse))) Unit*)))
      "余积类型更为复杂, 因为它们的签名涉及可能依赖于上下文的类型, 但撇开这一点不谈, " (tu0 $A+B (inl $blank) (inr $blank)) "是" (&\|-> $X (&uplus $A $B)) "的初始代数.")
   (P "我们克制住自己, 不用初始代数来重述" (ERef "2.5.5") ", 因为给定签名的显示代数和同态的一般理论是一个过大的弯路; 我们希望读者已经信服存在一个一般的模式.")
   ((Ex "2.28")
    "在" (SecRef "2.5.2") "中, 我们对" $Bool "的定义大致断言了" (&in $a (TmS $ΓBool $A)) "与项的序对" (tu0 $atrue $afalse) "之间的一个自然同构. 证明这个定义等价于上面的"
    (rho Γ $A $a_t $a_f) "刻画.")
   (H4* "通过外延相等得到的唯一性" #:id "sec-2.5.5")
   (P "到目前为止, 我们通过为归纳类型" $Void ", " $Bool ", " $+ "和" $Nat "配备构造子, 并断言从它们映出的依赖映射" (Em "判断性地") "由它们将这些构造子发送到何处" (Em "唯一地确定") ", 来定义这些归纳类型. 也就是说, 对于将构造子发送到何处的一种选择通过消去确定了一个映射, 而从一个归纳类型映出的任意两个映射如果在构造子上一致, 那么就是判断相等的" -- "无论这些映射是以多么不同的方式得到的. 最令人惊恐的是, 正如我们在"
      (ExRef "2.21") "中所见, " $Void "的判断唯一性原理蕴涵包含" $Void "的上下文中的" (Em "所有") "项都彼此相等!")
   (P "原来, 在相等反射 (" (SecRef "2.4.4") ")" -- "外延类型论的另一条强得可疑的规则" -- "存在的情况下, 这些" $eta "律可以从归纳类型的其他规则推导出来.")
   ((Theorem #:id "e-2.5.11")
    "以下规则 (" $Void "的" $eta ") 可以由" $Void "的其他规则连同" $Eq "的规则推导出来."
    (MB (Rule #:tag $pencil-derivable (Of Γ $b $Void) (Of $ΓVoid $a $A) (EqOf Γ (Absd $b) (sb $a $id.b) $Ab))))
   ((proof)
    "假设" (Of Γ $b $Void) "且" (Of $ΓVoid $a $A) ". 根据相等反射 (" (SecRef "2.4.4") "), 只需给出" (EqTy $Ab (Absd $b) (sb $a $id.b)) "的一个元素, 我们可以通过" $Void "消去容易地得到:"
    (MB (Of Γ (Absd $b) (EqTy $Ab (Absd $b) (sb $a $id.b)))))
   (P "在" (ChRef "3") "中我们将看到, 所有这些可疑的规则从实现的视角来看都是有问题的, 这引导我们以" (Em "内涵类型论") " (" (ChRef "4") ") 来替换外延类型论, 前者在形式上只有两处不同: 它将" $Eq
      "-类型替换为一个不允许相等反射的不同的相等类型, 并且它从" $Void ", " $Bool ", " $+ "和" $Nat "中删除了" $eta "规则.")
   (P "鉴于后面这些" $eta "规则可以由相等反射推导出来的事实, 我们" -- "按照惯例" -- "直接从外延类型论的正式规定中省略归纳类型的" $eta "规则. (这些规则全都被标记为暂定的" $pencil ".) 注意到这" (Em "并不") "适用于" Π ", " Σ "或" $Unit "的" $eta
      "规则, 它们在两种类型论中都保留下来.")
   (P "在语义上, 删除这些" $eta "规则将唯一存在放宽为仅仅" (Em "存在") ". 允许一个 (可能不唯一的) 到任何其他代数的代数同态的代数被称为" (Em "弱初始") "的, 而不是初始的. 我们不再要求代数同态的集合自然同构于" Unit*
      ", 而是要求从代数同态到" Unit* "的映射允许一个自然的" (Em "截面") " (右逆).")
   ((AdvRemark #:id "e-2.5.12")
    "回忆" (ERef "2.5.6") ", " (ERef "2.5.11") "对应于这样的事实: 当" $R:script "在相对对角线下封闭 ("
    (&==> (&in (&-> $X $Y) $R:script) (&in (&-> $X $X/YX) $R:script)) ") 时, 弱正交于" $R:script "的态射类" $L:script "事实上正交于" $R:script ".")
   ((Ex "2.29")
    "通过仿照" (ERef "2.5.11") "的证明, 证明" $Bool "的" $eta "规则可以由" $Bool "的其他规则连同" $Eq "的规则推导出来.")))
