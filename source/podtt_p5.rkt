#lang racket
(provide podtt_p5)
(require SMathML "podtt_defs.rkt")
(define-font* Bf
  ($cpi "pi")
  ($csig "sig")
  ($ceq "eq")
  ($cunit "unit")
  ($cvoid "void")
  ($cbool "bool")
  ($cnat "nat")
  ($ccoprod "coprod")
  ($cuni "uni"))
(define-font* Sf
  ($disjoint "disjoint")
  ($ind "ind")
  ($wf "wf"))
(define (IfT a b c) (appl $If a b c))
(define $HAt (IsT Γ $A_t))
(define $HAf (IsT Γ $A_f))
(define $Hb^ (Of Γ $b $Bool))
(define $AT (IsT $ΓBool $A))
(define $at (Of Γ $a_t $Atrue))
(define $af (Of Γ $a_f $Afalse))
(define $EqB1 (ext $one $EqTF))
(define $eqb-disj (PiT $EqTF $Void))
(define (Cpi a b) (appl $cpi a b))
(define $ElA (El $a))
(define $ΓEl (ext Γ $ElA))
(define $HaU (Of Γ $a $Uni))
(define $HbU (Of $ΓEl $b $Uni))
(define $ΓEli (ext Γ (Eln $i $a)))
(define $Hai (Of Γ $a $Ui))
(define $Hbi (Of $ΓEli $b $Ui))
(define (Lift i x) (app (_ $lift i) x))
(define $lifta (Lift $i $a))
(define $liftpi
  (&= (Lift $i (appl (_ $cpi $i) $a $b))
      (appl (_ $cpi $i+1) $lifta (Lift $i $b))))
(define $uni_ij (_cm $cuni $i $j))
(define $uni_i+1 (_cm $cuni $i+1 $i))
(define $typetxt (Mtext "type" #:attr* '((mathvariant "sans-serif"))))
(define $ps $P:script)
(define $ps2 (^ $ps $2))
(define $ElΘ (El Θ))
(define $ElPΘ (El (Ap $ps Θ)))
(define $ElP2Θ (El (Ap $ps2 Θ)))
(define $sx (Ap $sigma $x))
(define $tsx (Ap $tau (@ $sx)))
(define $fts (&compose $f $tau $sigma))
(define $phits (&compose $phi $tau $sigma))
(define $sO (Ap $sigma Ω))
(define $tsO (Ap $tau (@ $sO)))
(define (Prog . x*)
  (MB (keyword-apply Tab '(#:attr*) '(((rowspacing "0.4ex")))
                     "left" (map list x*))))
(define $eq2.1 (quasiquote (a ((href "#eq-2.1")) "等式(2.1)")))
(define podtt_p5
  (list
   (H3. "宇宙: " (&cm (Un $0) (Un $1) (Un $2) $..h) #:id "sec-2.6")
   (P "我们对外延类型论的定义已经接近完成, 但是缺少的东西意义重大: 我们的理论仍然不是在" (SecRef "1.2")
      "中所描述的意义上全谱依赖的! 也就是说, 我们仍然没有引入这样的能力, 即定义一个在不同索引处头类型构造子不同的类型族, 例如一个以" $Bool "为索引的类型族, 它将" $btrue "发送到" $Nat
      "并将" $bfalse "发送到" $Unit ". 我们当前理论的一个更微妙但致命的缺陷是, 尽管我们拥有所有这些逻辑联结词, 我们却不能证明" $btrue "和" $bfalse
      "是不同的, 即我们不能给出一个项" (Of $one $p $eqb-disj) ".")
   (P "原来, 解决前者将会" (I "en passant") " {译注: 法语, 意即顺带地.} 解决后者, 所以在本节中我们将讨论通过情况分析来定义依赖类型的两种方法. 在" (SecRef "2.6.1")
      "中, 我们引入" (Em "大消去") ", 它为归纳类型配备了第二个消去原理, 其目标是类型值的代数 (它们将每个构造子发送到一个" (Em "类型") "), 除此之外还有其通常的消去原理, 其目标是在单个依赖类型中取值的代数 (它们将每个构造子发送到该类型的一个" (Em "项") ").")
   (P "不幸的是, 我们将看到大消去具有一些严重的限制, 所以它不会是我们对外延类型论的定义的正式部分. 取而代之, 在" (SecRef "2.6.2") "中, 我们引入" (Em "类型宇宙")
      ", 即 (在不计" (Q "大小问题") "的意义上) 内化了判断" (IsT Γ $A) "的联结词. 通过将类型内化为一个宇宙类型的项, 宇宙将通过情况分析来计算" (Em "类型") "的问题归约为通过情况分析来计算" (Em "项") "的问题, 而后者我们在"
      (SecRef "2.5") "中已经解决了. 话虽如此, 宇宙是一个深刻而复杂的主题, 它将使我们离" (ChRef "5") "中对于同伦类型论的讨论更近一步.")
   (H4* "大消去" #:id "sec-2.6.1")
   (P "在" (SecRef "2.5") "中, 我们讨论了诸如" $Bool "这样的归纳类型的消去原理, 它们允许我们通过对该类型的构造子分情况来定义从归纳类型出发的依赖函数. 实现全谱依赖的一种直接但不常见的方式是, 为每个归纳类型配备第二个消去原理, 即"
      (Em "大消去") ", 它允许我们通过分情况来定义依赖的" (Em "类型族") " " (Bib "Smi89") ". {原注: 大消去将" $Bool "映射到所有类型的收集之中, 它是" (Q "大的") " (在" (Q "所有集合的真类")
      "的意义上), 而不是映射到单个类型的项的收集之中, 后者是" (Q "小的") " (" (Q "一个集合") ").} 在" $Bool "的情况下, 大消去由以下规则刻画:"
      (MB (Rule #:tag $pencil $HAt $HAf $Hb^ (IsT Γ (IfT $A_t $A_f $b))))
      (MB (Rule #:tag $pencil $subst $HAt $HAf $Hb^
                (EqT Δ (sγ (IfT $A_t $A_f $b)) (IfT (sγ $A_t) (sγ $A_f) (sγ $b)))))
      (MB (Rule #:tag $pencil $HAt $HAf
                (split8 (EqT Γ (IfT $A_t $A_f $btrue) $A_t)
                        (EqT Γ (IfT $A_t $A_f $bfalse) $A_f)))))
   (P "如果我们将这些规则与普通的 (" (Q "小") ") 消去的规则进行比较,"
      (MB (Rule $AT $at $af $Hb^ (Of Γ (If $a_t $a_f $b) $Ab)))
      (MB (Rule $AT $at $af
                (split8 (EqOf Γ (If $a_t $a_f $btrue) $a_t $Atrue)
                        (EqOf Γ (If $a_t $a_f $bfalse) $a_f $Afalse))))
      "我们就会看到大消去子" $If "恰好类似于" (Q (Span "特化到" (&:= $A $typetxt))) "的小消去子" $bif ". 注意到这个陈述是无意义的, 因为判断" (Q $typetxt)
      "不是一个类型, 但是这种直觉是有用的, 并且很快就会得到形式化. (的确, 出于这个原因, 我们不能在形式上将" $If "作为" $bif "的特例得到.) 继续使用这个比喻, " $If "的规则比" $bif
      "的规则更简单, 因为它具有固定的陪域" (Q $typetxt) ", 而且它" (Em "不") "依赖于" $Bool ": 要求" (Q (: Γ $vdash $A_t (sb $type (id. $btrue)))) "是没有意义的.")
   (P "省略大消去的" $eta "规则甚至比省略小消去的 (它本身通常就被省略) 更为标准, 但是这样的规则会陈述以" $Bool "为索引的依赖类型由它们在" $btrue "和" $bfalse "上的值唯一地确定:"
      (MB (Rule #:tag $pencils $AT $Hb^ (EqT Γ $Ab (IfT $Atrue $Afalse $b)))))
   (P "如果我们包含了" $eta "规则, 那么" $If "的规则就会表达在" $btrue "和" $bfalse "处实例化一个以" $Bool "为索引的类型, 即" $boolmap ", 具有一个自然的逆:"
      (MB (&: $boolmap (&cong (TyS $ΓBool) (&c* (TyS Γ) (TyS Γ)))))
      "再一次, 将其与我们对" $Bool "的小消去的原始表述进行比较:"
      (MB (&: $boolmap (&cong (TmS $ΓBool $A) (&c* (TmS Γ $Atrue) (TmS Γ $Afalse)))))
      "当我们略去" $eta "时, 大消去转而陈述这个映射具有一个" (Em "截面") " (一个右逆), 也就是说, 对于将" $btrue "和" $bfalse "发送到何处的一种选择通过" $If
      "确定了一个类型族, 但" (Em "并不唯一") ". 这与" (SecRef "2.5.5") "中的讨论一脉相承, 只不过我们" (Em "不能") "从外延相等推导出大消去的" $eta "规则, 因为没有可用的类型"
      (Q (EqTy $typetxt $blank $blank)) "来执行" (ERef "2.5.11") "中的论证.")
   ((Remark #:id "e-2.6.1")
    "大消去只适用于由映出性质定义的类型, 例如归纳类型; 对于诸如" $PiAB "这样的映入联结词, 没有相应的原理, 因为它们没有对任何目标进行量化, 无论是" (Q "小的") "还是" (Q "大的") ".")
   ((Remark #:id "e-2.6.2")
    "如果我们对" $Bool "同时拥有小消去和大消去, 那么我们可以将它们组合成" $Bool "的一个派生归纳原理, 它对任意的" (&: $a_t $A_t) "和" (&: $a_f $A_f)
    "都有效, 其中使用大消去来定义我们向其中执行小消去的类型族."
    (MB (Rule #:tag $pencil-derivable (Of Γ $a_t $A_t) (Of Γ $a_f $A_f) $Hb^
              (Of Γ (If $a_t $a_f $b) (IfT $A_t $A_f $b)))))
   (P "有了大消去" -- "或者一种相关的特性, 即类型宇宙" -- "我们就可以证明布尔值的不相交性. (尽管下面的证明使用了相等反射, 但是出于本质上相同的原因, 同样的定理在内涵类型论中也成立.) 我们声称没有这些特性就" (Em "不能") "证明不相交性, 这是一条 (相对简单的) 独立性元定理, 它需要一个模型构造; 见"
      (I "The Independence of Peano's Fourth Axiom from Martin-L&ouml;f's Type Theory Without Universes") " " (Bib "Smi88") ".")
   ((Theorem #:id "e-2.6.3")
    "使用" $If "的规则, 存在一个项" (MB (Of $one $disjoint $eqb-disj)))
   ((proof)
    "我们非形式化地描述" $disjoint "的推导. 根据" Π "-引入, 我们可以假设" $EqTF "并证明" $Void ". 为了做到这一点, 考虑以下" $Bool "上的辅助类型族:"
    (MB (IsT (ext $one $EqTF $Bool) (&:= $P (IfT $Unit $Void q))))
    "那么"
    (MB (Tab #:attr* '((columnspacing "0.3em 0.3em 2em") (displaystyle "true"))
             "right center left left"
             (list (: $EqB1 $vdash $Unit) "" "" "")
             (list "" $= (sb $P (id. $btrue)) (Txt "根据" $If "的" $beta))
             (list "" $= (sb $P (id. $bfalse)) (Txt "根据对" q "的相等反射"))
             (list "" $= (Ht $Void) (Txt "根据" $If "的" $beta))))
    "因此" (Of $EqB1 $unit $Void) ". 总而言之, 我们定义" (&:= $disjoint (app $lambda $unit)) ".")
   (P "与其他归纳类型一样, " $Void "的大消去原理是:"
      (MB (Rule #:tag $pencil (Of Γ $a $Void) (IsT Γ (app $Absurd $a)))))
   (P "不幸的是, 我们在陈述" $Nat "的大消去时遇到了问题."
      (MB (Rule #:tag $!? (Of Γ $n $Nat) (IsT Γ $A_z) (IsT (ext Γ $Nat (Mtext "&quot;type&quot;" #:attr* '((mathvariant "sans-serif")))) $A_s)
                (IsT Γ (appl $Rec $A_z $A_s $n))))
      "在普通的消去子中, " (app $suc $blank) "的分支具有两个变量" (&cm (&: $m $Nat) (&: $a (app $A $m))) ", 它们绑定前驱" $m "以及 (递归地) 消去子在" $m "上的结果" $a ". 当"
      (Q (&:= $A $typetxt)) "时, 递归的结果是一个" (Em "类型") ", 这意味着" (app $suc $blank) "分支应该绑定一个" (Em "类型变量")
      ", 而这个概念不是我们的理论的一部分. 这是一个严重的问题, 因为类型的递归构造是" (SecRef "1.2") "中的一大类例子.")
   ((Ex "2.30")
    "然而, 存在" $Nat "的一个" (Em "非递归") "的大消去原理, 它通过对一个数是否为" $zero "进行情况分析来定义一个类型. 这个原理可以由本节中的规则连同外延类型论的其他规则推导出来; 陈述并定义它.")
   ((Ex "2.31")
    "尽管高度非标准, 但是可以考虑一种包含了用类型变量扩展上下文的规则的代换演算:"
    (MB (Rule (Ctx Γ) (Ctx (ext Γ $typetxt))))
    "写出掌管这种新形式的上下文扩展的其余规则. (提示: 代换" (Of Δ $gamma (ext Γ $typetxt)) "应该与某个集合处于双射之中.)")
   (H4* "宇宙" #:id "sec-2.6.2")
   (P "尽管大消去是一个有用的概念, 但它在实践中基本上没有被使用. 我们刚刚已经看到了一个原因: 大消去子不能是递归的. 标准的方法是转而包含" (Em "宇宙类型") ", 它们是"
      (Q "类型的类型") ", 或者说内化了判断" (IsT Γ $A) "的类型. 使用宇宙, 我们可以将大消去恢复为到一个宇宙中的小消去; 我们也能够使用从宇宙出发的依赖函数来表达多态的类型量化.")
   (P "宇宙是一个没有参数的类型, 所以其形成规则再一次是一个自然的常量族" (&in (_ $Uni Γ) (TyS Γ)) ", 或者"
      (MB (Rules (Rule $ (IsT Γ $Uni)) (Rule $subst (EqT Δ $Uni (sγ $Uni))))))
   (P "至于它的项, 最直接的定义将是规定" $Uni "的项与类型之间的一个自然同构:"
      (MB (split8 (&: $iota (&cong (TmS Γ $Uni) (TyS Γ))) (Txt "(?!)")))
      "注意到正如我们没有要求" Π "-类型的项在字面上就是带有一个额外的自由变量的项, 我们不能要求" $Uni "的项在字面上就是类型: 这是两个不同的种类!")
   (P "用推理规则来说, 该同构的正向映射会引入一个新的类型形成子" (El $blank) " {原注: 这个名字并不像看起来那样神秘: 它的意思是" (Q "元素 (elements of)")
      ", 读作" (Q "ell") ", 或者, 经常地, 被省略.}, 它将" $Uni "的一个元素" (Q "解码") "为一个真正的类型. 反过来, 反向映射将一个真正的类型" (Q "编码") "为" $Uni
      "的一个元素. 这些直觉使得我们常常将" $Uni "的元素称为类型的" (Em "代码") "."
      (MB (Rules (Rule $HaU (IsT Γ $ElA))
                 (Rule $subst $HaU (EqT Δ (sγ $ElA) (El (sγ $a))))
                 (Rule #:tag $?! (IsT Γ $A) (Of Γ (code $A) $Uni))))
      (MB (Rules (Rule #:tag $?! (IsT Γ $A) (EqT Γ (El (code $A)) $A))
                 (Rule #:tag $?! (Of Γ $c $Uni) (EqOf Γ (code (El $c)) $c $Uni)))))
   (P "不幸的是, 我们不能拥有美好的事物, 因为上面的最后三条规则" -- "涉及" $code "的那些" -- "是不可靠的. 特别地, 它们蕴涵" $Uni "包含" $Uni "(的一个代码)"
      ", 使其成为一个" (Q "包括其自身在内的所有类型的类型") ", 因此受制于Russell悖论的一个变体, 即被称为" (Em "Girard悖论") "的悖论 " (Bib "Coq86") ", 正如" (SecRef "2.6.4") "中所概述的.")
   (P "我们转而公设一个由类型代码构成的类型" $Uni ", 它们经由" $El "解码为类型. (的确, 有了大消去, 甚至可以手动定义这样的一个类型, 例如" (&:= $Uni $Bool) ", 其中"
      (&:= (El $btrue) $Unit) "且" (&:= (El $bfalse) $Void) ".)"
      (MB (Tab "right center left"
               (list (_ $Uni Γ) $in (TyS Γ))
               (list $El $: (&-> (TmS Γ $Uni) (TyS Γ))))))
   (P "为了充实这一类型代码的收集, 我们手动为" $Uni "配备代码, 它们解码为我们迄今为止所见的每个类型形成子, 但有一个关键的例外, 即" $Uni "本身. 这种方法有些冗长" -- "对于每个类型形成子, 我们都要添加" $Uni
      "的一条引入规则, 一条代换规则, 以及一个陈述" $El "将其解码为相应类型的等式" -- "但它允许我们避免Girard悖论, 同时仍然为" $Uni "配备我们的理论中(几乎)每个类型的代码. 这也意味着宇宙并不符合"
      (ERef "2.5.5") ", 尽管我们将在" (ERef "2.6.9") "中重新审视这一点.")
   (P "例如, 为了使" $Uni "在" Π "-类型下封闭, 我们添加以下规则:"
      (MB (Rules (Rule $HaU $HbU (Of Γ (Cpi $a $b) $Uni))
                 (Rule $subst $HaU $HbU
                       (EqOf Δ (sγ (Cpi $a $b)) (Cpi (sγ $a) (sb $b (ext $gamma $ElA))) $Uni))))
      (MB (Rule $HaU $HbU (EqT Γ (El (Cpi $a $b)) (PiT $ElA (El $b)))))
      "第三条规则陈述" (Cpi $a $b) "是类型" (PiT $ElA (El $b)) "在" $Uni "中的代码. 注意到" (Cpi $a $b) "的引入规则中" $b "的上下文提到了" $ElA ", 反映了" Π
      "-类型的依赖结构. 尽管这一步是被迫的, 但它意味着" $Uni "和" $El "的定义相互引用" --  $Uni "的一个构造子的类型提到了" $El ", 而" $El "本身的类型提到了" $Uni  -- "所以"
      $Uni "和" $El "必须同时定义. 事实上, 这是" (Em "归纳-递归定义") "的典范例子, 即一个与从其出发的递归函数同时定义的归纳类型 " (Bib "Dyb00") ".")
   (P "使" $Uni "在依赖对, 外延相等, 单位类型和归纳类型下封闭并不更加困难. 这些规则很快就会变得乏味, 所以我们在下面只写出它们的引入规则, 将其余的规则留给附录A."
      (MB (Rules (Rule $HaU $HbU (Of Γ (appl $csig $a $b) $Uni))
                 (Rule $HaU (Of Γ (&cm $x $y) $ElA) (Of Γ (appl $ceq $a $x $y) $Uni))))
      (MB (Rules (Rule $ (Of Γ $cunit $Uni)) (Rule $ (Of Γ $cvoid $Uni)) (Rule $ (Of Γ $cbool $Uni))
                 (Rule $ (Of Γ $cnat $Uni)) (Rule (Of Γ (&cm $a $b) $Uni) (Of Γ (appl $ccoprod $a $b) $Uni)))))
   (P "我们现在可以用到类型" $Uni "中的小消去来恢复" (SecRef "2.6.1") "的大消去原理. 此外, 因为我们完全可以用一个类型为" $Uni "的变量来扩展上下文, 所以我们现在也可以通过自然数上的递归来构造类型:"
      (MB (Rule #:tag $derivable (Of Γ $n $Nat) (Of Γ $a_z $Uni) (Of (ext Γ $Nat $Uni) $a_s $Uni)
                (IsT Γ (&:= (appl $Rec $a_z $a_s $n) (El (appl $rec $a_z $a_s $n)))))))
   ((Notation #:id "e-2.6.4")
    "一般而言, 每当适合将" $B "看作类型的代码的一个收集, 并将" $E "看作一个解码函数时, 我们就将由类型" (IsT Γ $B) "和其上的类型族" (IsT (ext Γ $B) $E) "构成的序对" (tu0 $B $E)
    "称为一个" (Em "宇宙") ". 例如, 当配备了将每个" $n "发送到" $n "份" $Unit "的余积的递归定义的类型族时, 我们可以将" $Nat "看作有限类型(的代码)的宇宙. 我们将在"
    (SecRef "2.7") "和" (SecRef "5.2") "中遇到更多宇宙的例子.")
   ((Remark #:id "e-2.6.5")
    "证明助手的用户对宇宙非常熟悉, 所以这样的读者可能会想知道他们为什么从未见过" $El ". 的确, 诸如Rocq和Agda这样的证明助手将类型和" $Uni "的元素当作不可区分的. 历史上, 许多文献将这样的宇宙" -- "对其有"
    (&sube (TmS Γ $Uni) (TyS Γ))  -- "称为" (Em "Russell式宇宙") " (universes à la Russell), 与我们的" (Em "Tarski式宇宙") " (universes à la Tarski) 相对, 但我们认为这样的子集包含在元层面上是可疑的."
    (P "取而代之, 我们更愿意说Rocq和Agda的程序根本不向用户暴露类型这个概念, 而是始终只提及" $Uni "的元素. 这就免除了用户书写或看到" $El "的需要, 而对" $El
       "的必要调用可以由证明助手在一个被称为" (Em "精化") " (elaboration) 的过程中自动插入."))
   ((Remark #:id "e-2.6.6")
    "宇宙的另一种在语义上更为自然的变体将掌管" $El "的判断相等放宽为" (Em "同构") (&cong (El (Cpi $a $b)) (PiT $ElA (El $b))) ", 产生了被称为" (Em "弱Tarski式宇宙")
    "的东西. 然而, 我们的" (Em "严格") "表述更为标准, 也更为方便.")
   ((AdvRemark #:id "e-2.6.7")
    "类型论中的宇宙扮演着与集合论和范畴论中的Grothendieck宇宙及其范畴对应物相似的角色. 我们常常将由" $Uni "编码的类型称为" (Em "小的") "或" $Uni "-小的"
    ", 并要求小类型在各种操作下封闭. 因此, 类型论中的宇宙大致具有与强不可达基数相同的证明论强度. 然而, 请注意, 类型论中选择和排中律的缺失 (见" (SecRef "2.7.4")
    ") 排除了将其与ZFC或类似理论进行朴素比较的可能; 见" (SecRef "3.5.1") ".")
   (H4* "宇宙层级" #:id "sec-2.6.3")
   (P "我们对" $Uni "的定义是完全正确的, 但是" $Uni "缺少其自身的代码这一事实意味着我们不能递归地定义提到" $Uni "的类型. 此外, 尽管我们可以用" (PiT $Uni $blank) "对" (Q "小")
      "类型进行量化, 但是我们不能写出任何定义域包含" $Uni "的类型量词. 我们不能直接修复这些缺点, 但是我们可以通过定义" (Em "第二个") "宇宙类型" (Un $1) "来缓解它们, 它在与之前相同的所有类型代码" (Em "以及")
      $Uni "的一个代码下封闭, 但是没有" (Un $1) "本身的代码. 同样的问题出现在上一层, 所以我们添加第三个宇宙" (Un $2) ", 它包含" $Uni "和" (Un $1) "的代码, 但不包含" (Un $2) "的, 诸如此类.")
   (P "在实践中, 类型论的几乎所有应用都只需要有限数目的宇宙, 但为了统一起见, 也因为这个数目随应用而变化, 所以通常会要求一个可数无限的 (或者, 有限但任意的) 宇宙塔, 其中每个宇宙都包含更小的宇宙的代码. (为了统一起见, 我们写下"
      (&:= (Un $0) $Uni) ".) 这一集" $Ui "被称为一个" (Em "宇宙层级") ".")
   (P "为了定义无限数目的类型和项, 我们现在必须写出" (Em "规则模式") ", 即对于每个 (外部的, 而非内部的) 自然数" (&> $i $0) "都必须重复的规则的收集. 这些规则中的每一条都遵循与" $Uni
      "中相同的模式, 但有一个新的特性: 每当" $j "严格小于" $i "时, " $Ui "就包含" (Un $j) "的一个代码" $uni_ij "."
      (MB (Rules (Rule $ (IsT Γ $Ui)) (Rule $Hai (IsT Γ (Eln $i $a)))
                 (Rule (Of Γ (&cm $a $b) $Ui) (Of Γ (appl (_ $ccoprod $i) $a $b) $Ui))))
      (MB (Rules (Rule $Hai $Hbi (split8 (Of Γ (appl (_ $cpi $i) $a $b) $Ui) (Of Γ (appl (_ $csig $i) $a $b) $Ui)))
                 (Rule $Hai (Of Γ (&cm $x $y) (Eln $i $a)) (Of Γ (appl (_ $ceq $i) $a $x $y) $Ui))))
      (MB (Rules (Rule $ (Of Γ (_ $cunit $i) $Ui)) (Rule $ (Of Γ (_ $cvoid $i) $Ui)) (Rule $ (Of Γ (_ $cbool $i) $Ui))
                 (Rule $ (Of Γ (_ $cnat $i) $Ui)) (Rule (&< $j $i) (Of Γ $uni_ij $Ui)))))
   (P "再一次为了统一起见, 我们写下" (&:= (appl (_ $cpi $0) $a $b) (Cpi $a $b)) ", 等等, 并且我们省略相关的代换规则以及解释每个" (_ $El $i) "如何在代码上进行计算的类型等式, 例如"
      (&= (Eln $i (appl (_ $ceq $i) $a $x $y)) (EqTy (Eln $i $a) $x $y)) "和" (&= (Eln $i $uni_ij) (Un $j)) ".")
   (P "容易看出, " $Ui+1 "的规则是" $Ui "的规则的超集: 唯一的区别是增加了代码" (&: $uni_i+1 $Ui+1) "以及提到这个代码的代码, 例如"
      (&: (appl (_ $cpi $i+1) $uni_i+1 $uni_i+1) $Ui+1) ". 因此, 应该可以证明类型" $Ui "的每个封闭代码都有一个类型" $Ui+1 "的对应物, 它解码为相同的类型, 也就是说, "
      (Q (: $Ui (Mo "&subne;") $Ui+1)) ". 然而, 这个事实在理论内部是不可见的. 我们没有宇宙的归纳原理, 所以我们不能定义一个" (Q "包含") "函数" (&: $f (&-> $Ui $Ui+1))
      ", 更不用说证明它满足" (&= (Eln $i+1 (app $f $a)) (Eln $i $a)) "了. 而且根本就没有办法, 无论是外部的还是其他的, 将一个类型为" $Ui "的变量" (Q "提升") "到类型" $Ui+1 ".")
   (P "因此, 我们为宇宙层级配备最后一个操作: 一个" (Em "提升") "操作, 它将" $Ui "的元素包含到" $Ui+1 "之中, 与" $El "相容, 并且将" $Ui "的类型代码发送到它们在" $Ui+1
      "中的对应物. 这样一个严格的提升操作允许用户通常避免为宇宙层次操心, 因为在需要的时候总是可以将小代码吊升到它们更大的对应物."
      (MB (Rules (Rule (Of Γ $c $Ui) (Of Γ (Lift $i $c) $Ui+1))
                 (Rule $subst $Hai (EqOf Δ (sγ $lifta) (Lift $i (sγ $a)) $Ui+1))
                 (Rule $Hai (EqT Γ (Eln $i+1 $lifta) (Eln $i $a))))))
   (P "上面的最后一条规则陈述一个代码和它的提升都编码了相同的类型. 回忆一下, 宇宙层级的全部意义就在于在不导致不一致的情况下尽可能接近" (Q (&: $Uni $Uni))
      ", 所以将提升当作一种不影响我们所谈论的类型的文书操作是合理的. 此外, 实际上正是需要上面这个等式, 才能陈述提升与代码 (例如" $cpi ") 交换 (其他规则省略):"
      (MB (Rule $Hai $Hbi (Of Γ $liftpi $Ui+1))))
   ((Remark #:id "e-2.6.8")
    "当一个宇宙层级配备了与代码 (严格) 交换的提升操作时, 我们说它是 (严格) " (Em "累积的") ". 历史上, " (Q "累积性") "这个术语常常指的是字面意义上的 (material) 子集包含"
    (&sube (TmS Γ $Ui) (TmS Γ $Ui+1)) ", 但再一次地, 这样的条件与我们的视角是不相容的.")
   ((Remark #:id "e-2.6.9")
    "宇宙层级有一种等价的呈现, 被称为" (Em "Coquand式宇宙") " (universes à la Coquand), 其中人们对类型判断本身进行分层, 并且第" $i "个宇宙恰好内化第" $i "个类型判断 "
    (Bib "Coq13" "Coq19" "Gra+21" "FAM23") ". 也就是说, 对于" (&in $i (&cup $NN (setE $top))) "我们有种类" (app (_ $Ty $i) Γ) ", 其中"
    (&:= (TyS Γ) (app (_ $Ty $top) Γ)) ", 并且对于" (&in $i $NN) "有由" (: (_ $El $i) $slash (_ $code $i)) "作为中介的自然同构" (&cong (app (_ $Ty $i) Γ) (TmS Γ $Ui))
    ". 这种呈现实质上创造了一种专门为了被" $Uni "内化而设计的新的判断结构, 并且具有将类型形成和宇宙引入统一为单一规则集的具体好处.")
   ((Ex "2.32")
    "检查上面的等式规则" $liftpi "是元良类型的. (提示: 你需要使用" (&= (Eln $i+1 $lifta) (Eln $i $a)) ".)")
   ((Ex "2.33")
    "我们只包含了从" $Ui "到" $Ui+1 "的提升, 而不是对于每个" (&< $i $j) "从" $Ui "到" (Un $j) "的提升. 证明后一种提升概念对于任何具体的" (&< $i $j) "都是可推导的, 并且它满足所期望的等式.")
   (H4* "Girard悖论" #:id "sec-2.6.4")
   (P "我们通过证实我们在" (SecRef "2.6.2") "中的断言来结束对宇宙的讨论, 即" $Uni "包含其自身的代码是不一致的, 这一事实通常被称为Girard悖论"
      "; 具体而言, 我们呈现一个归功于Hurkens的简化论证 " (Bib "Hur95") ". {原注: Hurkens悖论的一个Agda形式化可以在 "
      (Href "https://github.com/agda/agda/blob/master/test/Succeed/Hurkens.agda" "https://github.com/agda/agda/blob/master/test/Succeed/Hurkens.agda")
      " 获得; 其他证明助手中的形式化在网上也很容易找到.} 这个悖论的细节与本书之后的任何材料都无关, 所以读者可以自由地跳过本节的其余部分. 仅在这一小节中, 我们采用" (SecRef "2.6.2") "中有关" $code "的 (不一致的) 规则.")
   (P "从高层次来看, " $Uni "包含其自身的代码这一事实意味着我们可以构造一个宇宙" Θ ", 它允许一个来自其自身的双重幂集" (Ap $ps (@ (Ap $ps Θ)))
      "的嵌入; 由此我们可以定义一个" (Q "所有序数的集合") ", 并执行Burali-Forti悖论的一个版本. 细节变得有些复杂, 部分是因为集合论的标准悖论依赖于我们在类型论中不可用的概括和外延性原理. 的确, 历史上"
      (Q (&: $Uni $Uni)) "是不一致的这一点远非显然, 事实上Martin-Löf的第一版类型论恰恰就有这个缺陷 " (Bib "Mar71") ".")
   (Prog (&: $ps (&-> $Uni $Uni))
         (&= (Ap $ps $A) (code (&-> (El $A) $Uni)))
         (Mphantom $ps)
         (&: $ps2 (&-> $Uni $Uni))
         (&= (Ap $ps2 $A) (Ap $ps (@ (Ap $ps $A))))
         (Mphantom $ps)
         (&: Θ $Uni)
         (&= Θ (code (&-> (@: $A $Uni) (@-> (El (Ap $ps2 $A)) (El $A)) (El (Ap $ps2 $A))))))
   ((Lemma #:id "e-2.6.10")
    (B "[强大的宇宙]") " 宇宙" Θ "允许映射"
    (MB (Lines (&: $tau (&-> $ElP2Θ $ElΘ)) (&: $sigma (&-> $ElΘ $ElP2Θ))))
    "使得"
    (MB (Fun $C $ElP2Θ
             (@= (Ap $sigma (@ (Ap $tau $C)))
                 (: $lambda (&-> (@: $phi $ElPΘ) (Ap $C (@ $phits))))))))
   ((proof)
    "我们定义:"
    (Prog (&: $tau (&-> $ElP2Θ $ElΘ))
          (: (Ap $tau (@: Φ $ElP2Θ) (@: $A $Uni) (@: $f (&-> (El (Ap $ps2 $A)) (El $A))) (@: $chi (El (Ap $ps $A)))) $=)
          (Ind 1 (Ap Φ (@ (: $lambda (&-> (@: $theta Θ) (Ap $chi (@ (Ap $f (@ (Ap $theta $A $f))))))))))
          (Mphantom $ps)
          (&: $sigma (&-> $ElΘ $ElP2Θ))
          (&= (Ap $sigma $theta) (Ap $theta Θ $tau)))
    "我们将等式条件留给" (ExRef "2.34") ".")
   ((Ex "2.34")
    "证明上述对" (&cm $tau $sigma) "的定义满足必要的等式.")
   (P "作为" (ERef "2.6.10") "的一个直接推论, 我们有:")
   (Div #:attr* '((id "eq-2.1"))
        (MBL "(2.1)" (&= (Ap $sigma (@ $tsx)) (Lam (@: $phi $ElPΘ) (Ap $sigma $x (@ $phits))))))
   (P "理解" (ERef "2.6.10") "的陈述的一种方式是, 将" $ps "看作一个函子, 它在" (&: $f (&-> (El $Y) (El $X))) "上的作用是前复合" (&: (star $f) (&-> (El (Ap $ps $X)) (El (Ap $ps $Y))))
      ", 那么等式条件就等价于" (&= (&compose $sigma $tau) (^ (@compose $tau $sigma) (: (Mo "*") (Mo "*")))) ".")
   (P "我们通过在" Θ "内部构造序数, 从" (ERef "2.6.10") "推导出矛盾:")
   (Prog (Txt "--&nbsp;当" $sx "中的每个" $f "都包含" $y "时,&nbsp;" (&< $y $x) "&nbsp;(&quot;" (&in $y $x) "&quot;)")
         (&: (@ $<) (&-> $ElΘ $ElΘ $Uni))
         (&= (&< $y $x) (code (&-> (@: $f $ElPΘ) (El (Ap $sigma $x $f)) (El (Ap $f $y)))))
         (Mphantom $ps)
         (Txt "--&nbsp;" $f "是归纳的, 如果对于所有" $x ", 若" $f "在" $sx "中则" $x "在" $f "中")
         (&: $ind (&-> $ElPΘ $Uni))
         (&= (Ap $ind $f) (code (&-> (@: $x $ElΘ) (El (Ap $sigma $x $f)) (El (Ap $f $x)))))
         (Mphantom $ps)
         (Txt "--&nbsp;" $x "是良基的, 如果它在每个归纳的" $f "中")
         (&: $wf (&-> $ElΘ $Uni))
         (&= (Ap $wf $x) (code (&-> (@: $f $ElPΘ) (El (Ap $ind $f)) (El (Ap $f $x))))))
   (P "具体而言, 我们考虑" (&:= Ω (Ap $tau (@ (: $lambda (&-> $f (Ap $ind $f)))))) ", 即所有归纳的收集的收集. 使用" (ERef "2.6.10") ", 我们论证" Ω "既是良基的又不是良基的.")
   ((Lemma #:id "e-2.6.11") Ω "是良基的.")
   ((proof)
    "假设" (&: $f $ElPΘ) "是归纳的; 我们必须证明" (El (Ap $f Ω)) ". 根据" $ind "的定义, 为此只需证明" (El (Ap $sigma Ω $f)) ". 展开" Ω "的定义并取" (&:= $C $ind) "以" (ERef "2.6.10")
    "中的等式进行重写, 只需证明" $fts "是归纳的."
    (P "因此假设我们被给定" (&: $x $ElΘ) "使得" (El (Ap $sigma $x (@ $fts))) "; 我们必须证明" (El (Ap $f (@ $tsx))) ". 通过沿着" $eq2.1 "重写" (El (Ap $sigma $x (@ $fts)))
       ", 我们得出" (El (Ap $sigma (@ $tsx) $f)) ". 然而, 根据我们关于" $f "是归纳的假设, 这蕴涵" (El (Ap $f (@ $tsx))) ", 而这正是我们想要证明的."))
   (P "为了证明" Ω "不是良基的, 我们首先证明" (Q "不包含其自身的集合") "的收集"
      (&:= $phi (: $lambda (&-> $y (code (&-> (El (&< (Ap $tau (@ (Ap $sigma $y))) $y)) $Void))))) "是归纳的.")
   ((Lemma #:id "e-2.6.12") $phi "是归纳的.")
   ((proof)
    "假设我们被给定" $x "使得" (El (Ap $sigma $x $phi)) "; 我们必须证明" (&-> (El (&< $tsx $x)) $Void) ". 因此假设" (El (&< $tsx $x)) ", 也就是说, 对于任何使得" (El (Ap $sigma $x $f)) "的" $f
    ", 我们有" (El (Ap $f (@ $tsx))) ". 使用我们的假设, 我们可以令" (&:= $f $phi) ", 由此我们得出" (&-> (El (&< (Ap $tau (@ (Ap $sigma (@ $tsx)))) $tsx)) $Void)
    ". 我们通过证明" (El (&< (Ap $tau (@ (Ap $sigma (@ $tsx)))) $tsx)) "成立来推导出所需的矛盾, 这是根据" (El (&< $tsx $x)) "和" (ExRef "2.35") ".")
   ((Ex "2.35")
    "证明" (El (&< $x $y)) "蕴涵" (El (&< $tsx (Ap $tau (@ (Ap $sigma $y))))) ".")
   ((Theorem #:id "e-2.6.13") "存在一个类型为" $Void "的封闭项.")
   ((proof)
    "因为" Ω "是良基的且" $phi "是归纳的, 所以我们有" (&-> (El (&< $tsO Ω)) $Void) ". 为了推导出矛盾, 只需证明" (El (&< $tsO Ω)) ", 也就是说, 对于任何使得" (El (Ap $sigma Ω $f)) "的" $f
    ", 我们有" (El (Ap $f (@ $tsO))) ". 根据" Ω "的定义, " (El (Ap $sigma Ω $f)) "蕴涵" $fts "是归纳的; 将其与" Ω "是良基的这一事实相结合, 我们按照要求得到" (El (Ap $f (@ $tsO))) ".")))
