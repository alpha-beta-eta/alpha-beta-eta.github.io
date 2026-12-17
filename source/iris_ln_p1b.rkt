#lang racket
(provide iris_ln_p1b)
(require SMathML "iris_ln_defs.rkt")
(define (SJ . x*) (: $S $vdash (apply : x*)))
(define $fac (Kw "fac"))
(define (Fact n) (: n (Mo "!" #:attr* '((lspace "0")))))
(define (Pers? S) (Txt S "是持续的"))
(define &=v &=_Val)
(define (HtFrame)
  (Rule "Ht-frame" (SJ (Ht $P $e $v $Q)) (SJ (Ht (&* $P $R) $e $v (&* $Q $R)))))
(define (HtFalse)
  (Rule "Ht-False" (SJ (Ht $False $e $v $Q))))
(define (HtRet)
  (Rule "Ht-ret" (Txt $w "是一个值") (SJ (Ht $True $w $v (&= $v $w)))))
(define (HtBind)
  (Rule "Ht-bind" (Txt $K "是一个求值上下文") (SJ (Ht $P $e $v $Q))
        (SJ (∀ $v (Ht $Q (Plug $K $v) $w $R)))
        (SJ (Ht $P (Plug $K $e) $w $R))))
(define (HtCsq)
  (Rule "Ht-csq" (Pers? $S) (SJ (&=> $P $P^)) (SJ (Ht $P^ $e $v $Q^))
        (SJ (∀ $u (&=> (Subst $Q^ $u $v) (Subst $Q $u $v))))
        (SJ (Ht $P $e $v $Q))))
(define (HtDisj)
  (DRule "Ht-disj" (SJ (Ht $P $e $v $R)) (SJ (Ht $Q $e $v $R))
         (SJ (Ht (&disj $P $Q) $e $v $R))))
(define (HtExist)
  (Mtable #:attr* '((columnalign "left") (rowspacing "0.1em"))
          (Mtr (Mtd (RLabel "Ht-exist")))
          (Mtr (Mtd (Mtable #:attr* '((rowspacing "0.2em") (columnspacing "2em"))
                            (Mtr (Mtd (&!in $x (FV $Q))) (Mtd (SJ (∀ $x (Ht $P $e $v $Q)))))
                            (Mtr (Mtd #:attr* '((style "border-top: 3px double; padding-top: 0.2em"))
                                      (&!in $x (FV $Q)))
                                 (Mtd #:attr* '((style "border-top: 3px double; padding-top: 0.2em"))
                                      (SJ (Ht (∃ $x $P) $e $v $Q)))))))))
(define (HtOp)
  (Rule "Ht-op" (&= (&Prime $v) (&odot $v $v^))
        (Ht $True (&odot $v $v^) $r (&= $r (&Prime $v)))))
(define (HtLoad)
  (Rule "Ht-load" (SJ (Ht (&\|-> $ell $u) (Deref $ell) $v (&conj (&= $v $u) (&\|-> $ell $u))))))
(define (HtAlloc)
  (Rule "Ht-alloc" (SJ (Ht $True (Alloc $u) $v (∃ $ell (&conj (&= $v $ell) (&\|-> $ell $u)))))))
(define (HtStore)
  (Rule "Ht-store" (SJ (Ht (&\|-> $ell $hole) (Store $ell $w) $v (&conj (&= $v $unit) (&\|-> $ell $w))))))
(define (HtRec)
  (Rule "Ht-Rec"
        (Ent (&cm Γ (&: $g $Val)) (&conj $S (∀ $y (∀ $v (Ht $P (Ap $g $v) $u $Q))))
             (∀ $y (∀ $v (Ht $P (Subst $e $g $f $v $x) $u $Q))))
        (Ent Γ $S (∀ $y (∀ $v (Ht $P (Ap (@ (Rec $f $x $e)) $v) $u $Q))))))
(define (HtProj)
  (Rule "Ht-Proj" (SJ (Ht $True (Proj $i (tu0 $v_1 $v_2)) $v (&= $v $v_i)))))
(define (HtMatch)
  (Rule "Ht-Match" (SJ (Ht $P (Subst $e_i $u $x_i) $v $Q))
        (SJ (Ht $P (Match (Ap $inj_i $u) $x_1 $e_1 $x_2 $e_2) $v $Q))))
(define (HtIf)
  (Rule "Ht-If" (Ht (&* $P (&= $b $true:k)) $e_2 $u $Q)
        (Ht (&* $P (&= $b $false:k)) $e_3 $u $Q)
        (Ht $P (If $b $e_2 $e_3) $u $Q)))
(define (HtEq)
  (Rule "Ht-Eq" (&vdash (&conj $S (&=_tau $t $t^)) (Ht $P $e $v $Q))
        (SJ (Ht (&conj $P (&=_tau $t $t^)) $e $v $Q))))
(define (HtHt)
  (Rule "Ht-Ht" (&vdash (&conj $S (Ht $P_1 $e_1 $v $Q_1)) (Ht $P_2 $e_2 $v $Q_2))
        (SJ (Ht (&conj $P_2 (Ht $P_1 $e_1 $v $Q_1)) $e_2 $v $Q_2))))
(define $_ (Mi "_"))
(define $swap (Kw "swap"))
(define $inc (Kw "inc"))
(define $nil (Mrow (Mo "[" #:attr* '((stretchy "false"))) (Mo "]" #:attr* '((stretchy "false")))))
(define $:: (Mo "::"))
(define-infix* (&:: $::))
(define $isList (Mi "isList"))
(define (IsList l xs) (Ap $isList l xs))
(define $xs (Mi "xs"))
(define $xs^ (&prime $xs))
(define $hd (Mi "hd"))
(define $map (Mi "map"))
(define (Arm pat . line*)
  (cons (list pat (car line*)) (map (lambda (l) (list "" l)) (cdr line*))))
(define (Arms . arm*)
  (apply Tab "right left" (apply append arm*)))
(define (HtV P e v Q)
  (Lines (cur0 P) (Ind 1 e) (cur0 (if v (Bind v Q) Q))))
(define |$lambda_ref,conc| (_ $lambda (Mtext "ref,conc")))
(define $append (Kw "append"))
(define $append^ (Kw "append&prime;"))
(define $go (Mi "go"))
(define $length (Kw "length"))
(define $rev (Kw "rev"))
(define $acc (Mi "acc"))
(define $reverse (Mi "reverse"))
(define $reverse^ (Mi "reverse&prime;"))
(define $vs (Mi "vs"))
(define $vs^ (&prime $vs))
(define $us (Mi "us"))
(define $ys (Mi "ys"))
(define $++ (Mo "++"))
(define-infix* (&++ $++))
(define $mk_counter (Mi "mk_counter"))
(define $inc_counter (Mi "inc_counter"))
(define $read_counter (Mi "read_counter"))
(define $counter (Mi "counter"))
(define (Fld v f) (: v $. (Mi f)))
(define $mk_stack (Mi "mk_stack"))
(define $push (Mi "push"))
(define $pop (Mi "pop"))
(define $list (Mi "list"))
(define $isStack (Mi "isStack"))
(define $isStack_g (_ $isStack $g))
(define $isStack_u (_ $isStack $u))
(define (IsStack . x*) (apply appl $isStack x*))
(define $Phis (: Φ $s))
(define $PrimeLoc (Mi "PrimeLoc"))
(define $isPrime (Mi "isPrime"))
(define (EqL label . x*)
  (MBL label (apply : x*)))
(define iris_ln_p1b
  (list
   (H2. "顺序程序的分离逻辑" #:id "sec-4")
   (P "为了得到基本的分离逻辑, 我们用两个新的谓词扩展资源的基本逻辑: "
      "Hoare三元组和指向谓词. Hoare三元组是关于程序 (类型为"
      $Expr "的项) 的基本谓词, 而指向谓词" (&\|-> $x $v)
      "是关于资源的基本命题, 在这个阶段, 资源可以看作堆片段.")
   (P "新的构造满足下面的定型规则."
      (MB (split16
           (Rule #f (GJd (&: $P $Prop)) (GJd (&: $e $Expr)) (GJd (&: Φ (&-> $Val $Prop)))
                 (GJd (&: (Ht0 $P $e Φ) $Prop)))
           (Rule #f (GJd (&: $ell $Val)) (GJd (&: $v $Val))
                 (GJd (&: (&\|-> $ell $v) $Prop))))))
   (P "Hoare三元组" (Ht0 $P $e Φ) "的直觉读法是: 如果程序" $e
      "在满足" $P "的堆" $h "中运行, 那么计算不会卡住, 而且, "
      "如果它终止于值" $v "和堆" $h^ ", 那么" $h^ "满足" (app Φ $v)
      ". 注意" Φ "有两个用途. 它描述值" $v ", 例如它可以包含命题"
      (&= $v $3) "; 它也描述程序执行之后的资源, 例如它可以包含"
      (&\|-> $x (Mn "15")) ". 在这个阶段, 如果要证明这个三元组, 前条件" $P
      "必须描述" $e "安全运行所需的资源集合. 非正式地, 我们有时说"
      $P "必须包含" $e "的" (Em "足迹") ", 即" $e
      "安全运行所需的那些资源. 例如, 如果表达式" $e
      "在求值过程中用到某个位置 (读取它或写入它), 那么" $P
      "中的任何堆片段都必须在该位置上包含一个值. 因此, 如果表达式在一个包含位置"
      $ell "的堆中运行, 而" $P "没有提到" $ell
      ", 那么该位置上的值将不会被改变. 这是下面的框架规则之所以可靠的一个直觉.")
   (P "以后在" (Ref "sec-8") "中, 并不是执行" $e
      "所需的所有资源都需要出现在前条件中. 不同线程共享的资源将改为放在"
      (Em "不变式") "中, 只有线程" (Em "局部") "的资源才会放在前条件中. "
      "不过那是后话.")
   (P (B "指向谓词的定律 ")
      "如上所述, 基本谓词" (&\|-> $x $v) "描述的是那些把位置" $x
      "映射到值" $v "的堆片段.")
   (P "指向谓词的本质性质是: (1) 它是" (Em "不") "可复制的, 意思是"
      (MB (&vdash (&* (&\|-> $ell $v) (&\|-> $ell $v^)) $False))
      "以及 (2) 它在如下意义上是一个部分函数"
      (MB (&vdash (&conj (&\|-> $ell $v) (&\|-> $ell $v^)) (&=v $v $v^)) "."))
   (P "指向谓词的其他性质, 会在与Hoare三元组以及操纵状态的语言构造结合时起作用.")
   (P (B "Hoare三元组的定律 ")
      "Hoare三元组的基本公理列在" (Ref "fig-5")
      "中. 它们分为三组. 首先是结构规则. 这些规则变换前条件和后条件, "
      "但不改变程序. 其次, 对于语言的每个消去形式和基本的堆操作, "
      "都有一条规则说明这个原始操作如何变换前条件和后条件. "
      "第三组中我们列出了另外两条结构规则, 它们允许我们把持续的命题, "
      "即不依赖于任何资源的命题, 移入和移出前条件.")
   (P "在后条件中, 我们用" (Bind $v $Q) "表示" (Lam $v $Q) ".")
   (P "大多数规则中都有一个任意的命题/假设" $S ". 有些结构规则, 例如"
      (RN "Ht-Eq") ", 会改变它, 但在大多数规则中它保持不变. "
      "这个命题是必要的. 它会包含例如自然数之间的等式或不等式, "
      "以及关于三元组中出现的项的其他事实. 我们现在来解释这些规则.")
   (P (B "框架规则 ") "框架规则"
      (MB (HtFrame))
      "表示: 如果表达式" $e "满足一个Hoare三元组, 那么它将保持由一个"
      (Q "框架") " (即项的求值不会触及的环境资源) " $R
      "描述的任何资源, 只要它们与前条件" $P
      "描述的资源不相交. 直觉上, 这条框架规则是可靠的, 因为Hoare三元组"
      (Ht $P $e $v $Q) "的前条件" $P "描述了" $e
      "的整个足迹, 也就是说, " $e "不会触及任何与" $P
      "中的资源不相交的其他资源. 框架规则对于给出程序的"
      (Q "小足迹") "规约至关重要. 我们只需在前条件和后条件中提到"
      "程序所需要的和所影响的那些资源.")
   (P "例如, 一个交换两个位置上所存值的方法, 可以只提到这两个位置来给出规约. "
      "然后, 当使用这个规约时, 通常会有一个框架" $R
      ", 断言关于其他资源的事实. 由于交换函数既不依赖它们也不改变它们, 框架"
      $R "将被保持.")
   (P "在没有分离合取的原始Hoare逻辑中, 这样的规则是无法表达的. "
      "注意, 使用分离合取而不是合取是至关重要的. 规则"
      (MB (Rule "Ht-frame-invalid" (SJ (Ht $P $e $v $Q))
                (SJ (Ht (&conj $P $R) $e $v (&conj $Q $R)))))
      "是不可靠的.")
   ((Exercise #:id "e-4.1")
    "给出上面这条规则的一个反例.")
   ((Exercise #:id "e-4.2")
    "证明"
    (MB (SJ (@ (&=> (Ht $P $e $v $Q)
                    (&cm (: $forall (&: $R $Prop)) (Ht (&* $P $R) $e $v (&* $Q $R))))))))
   (P (B "假前条件 ") "下面的规则"
      (MB (HtFalse))
      "平凡地是可靠的, 因为没有满足" $False "的资源.")
   (P (B "值与求值上下文的规则")
      (MB (split16 (HtRet) (HtBind)))
      (RN "Ht-ret") "规则很简单: 由于仅由一个值构成的计算不会再进一步计算, "
      "它不需要任何资源, 返回值就是这个值本身.")
   (P (RN "Ht-bind") "规则更有意思, 它将被大量使用, "
      "用来把对一个大程序" (Plug $K $e)
      "的验证转化为对各个单独步骤的验证, 而这些单独步骤都有基本的Hoare三元组公理. "
      "为了说明这一点, 考虑下面的例子.")
   (P "假设我们要证明 (使用let表达式, 它在语言中是可定义的)"
      (MB (Ht $P (Let $x $e $e_2) $v $R))
      "并且假设我们已经对某个" $Q "证明了"
      (MB (Ht $P $e $v $Q))
      (RN "Ht-bind") "规则表明, 我们只需对所有的值" $u "验证"
      (MB (Ht0 (Subst $Q $u $v) (Let $x $u $e_2) (Bind $v $R)))
      "通常" $Q "会限制值的集合; 它们将是求值" $e "可能得到的那些结果.")
   ((Exercise #:id "e-4.3")
    "用" (RN "Ht-bind") "证明" (Ht $True (&+ $3 $4 $5) $v (&= $v (Mn "12"))) ".")
   (P (B "持续的命题 ")
      "有些命题, 即Hoare三元组和等式, 不依赖于任何独占的资源, "
      "这里的独占是指它们不能被共享. 我们称这样的命题是" (Em "持续的")
      ", 以后我们还会看到更多的例子, 以及更统一的处理. 目前, "
      "持续的命题的本质性质是规则" (RN "Ht-Eq") "和" (RN "Ht-Ht")
      ", 以及下面这条对任意" (Em "持续的命题") $P "和" (Em "任意命题") $Q
      "成立的公理."
      (MB (: (&vdash (&conj $P $Q) (&* $P $Q)) (Side "若" $P "是持续的") "."))
      "直觉上, 如果" $P "是持续的, 那么它不依赖于任何独占的资源. 因此, 如果"
      (&conj $P $Q) "成立, 那么" (&in $r (&conj $P $Q))
      "是可共享的, 因而可以在" $P "和" $Q "之间共享, 即" $r "在"
      (&* $P $Q) "中. 以后这一直觉会稍作细化, "
      "我们会确切地看到在Iris中可共享是什么意思.")
   (P "注意我们总有蕴涵"
      (MB (&vdash (&* $P $Q) (&conj $P $Q)))
      "因此, 如果其中一个命题是" (Em "持续的")
      ", 那么合取与分离合取就没有区别.")
   ((Exercise #:id "e-4.4")
    "对任意命题" $P "和" $Q "证明导出规则" (&vdash (&* $P $Q) (&conj $P $Q)) ".")
   (P (B "推论规则")
      (MB (HtCsq))
      "推论规则说明我们可以加强前条件并减弱后条件. "
      "重要的是, 发生加强和减弱的上下文是持续的, "
      "即它不依赖于任何资源 (因此上下文不能包含指向谓词这样的谓词). "
      "推论规则使用得非常频繁, 而且大多数时候是隐式地使用.")
   (P (B "析取与存在量化的消去 ") "规则"
      (MB (split16 (HtDisj) (HtExist)))
      "允许我们利用前条件中的析取和存在量化.")
   ((Exercise #:id "e-4.5")
    "用Hoare三元组的直觉读法解释为什么上面的规则是可靠的"
    " {原注: 注意这两条规则各自都是两条普通的规则, "
    "一条以上面为前提, 下面为结论, 另一条以下面为前提, 上面为结论.}"
    ".")
   (P (B "语言基本构造的规则. ")
      "出现的第一条规则是" (RN "Ht-op")
      ", 它把二元运算的操作语义内化了.")
   (P "接下来是读取内存位置的规则."
      (MB (HtLoad))
      "要读取, 我们需要资源: 我们需要知道要读取的位置" $ell
      "存在, 而且该位置上存储着一个值" $u
      ". 读取之后, 我们得到确切的值, 并且仍然拥有起初的资源. "
      "注意, 后条件仍然包含" (&\|-> $ell $u)
      "这一点至关重要. 否则, 如果我们想验证一个程序, "
      "就不可能多次使用同一个位置.")
   (P "分配不需要任何资源, 即在任何堆中运行" (Alloc $u)
      "都是安全的. 因此分配的前条件是" $True "."
      (MB (HtAlloc))
      "我们得到一个" (&\|-> $ell $u) "资源. 也就是说, 执行" (Alloc $u)
      "之后, 我们知道存在某个包含" $u "的位置" $ell
      ". 注意我们无法选择得到哪个位置 -- 确切的位置取决于我们运行"
      (Alloc $u) "的堆中已经分配了哪些位置 -- "
      "因此后条件中有存在量化.")
   (P "写入位置" $ell
      (MB (HtStore))
      "需要资源. 也就是说, 该位置需要存在于堆中 ("
      (&\|-> $ell $hole) "是" (∃ $u (&\|-> $ell $u))
      "的简写). 注意, 在Iris命题的所有权读法下, 要求" $ell
      "指向某个值, 意味着我们" (Em "拥有")
      "这个位置. 因此我们可以改变其中存储的值 "
      "(而不会违反其他模块或并发运行的线程的假设).")
   ((Remark #:id "e-4.6")
    "注意, 在" (RN "Ht-store") "中, " (&\|-> $ell $hole)
    "出现在前条件中是至关重要的, 尽管我们并不关心该位置上存储的是什么. 像"
    (MB (Rule #f (SJ (Ht $True (Store $ell $w) $v (&conj (&= $v $unit) (&\|-> $ell $w))))))
    "这样的规则, 与框架规则一起会导致不一致."
    (P "这样的规则之所以不一致, 一个概念上的原因是: "
       "程序运行所需的资源应当出现在前条件中. "
       "这保证了程序运行是安全的, 即它不会卡住. "
       "而由于程序在把值存储到一个未分配的位置时会卡住, "
       "我们不应该能够给它一个允许它在这样的堆中运行的规约, 即前条件为"
       $True "的规约."))
   (P "条件表达式的规则" (RN "Ht-If") "正如所料."
      (MB (HtIf))
      "它模仿了条件表达式的直觉含义. 消去积类型和和类型的值的规则"
      (MB (split16 (HtProj) (HtMatch)))
      "从语言的操作语义来看是直接的.")
   (P "最后, 递归规则很有意思."
      (MB (HtRec))
      "它说明: 为了证明递归函数的应用满足某个规约, 只需在"
      (Em "假设") "所有递归调用都满足该规约" (Em "的前提下")
      ", 证明递归函数的函数体满足该规约. 变量" $v
      "是函数所应用到的编程语言值. 变量" $y
      "是逻辑变量, 它通常会在前条件" $P "中与编程语言值" $v
      "联系起来. 举个我们以后会详细看到的例子, 值" $v
      "可以是指向一个链表的指针, 而变量" $y
      "可以是存储在该链表中的值的列表. " $y
      "确切地遍历哪种类型, 取决于具体的应用. 在一些例子中, "
      "我们不需要变量" $y ", 这时我们将使用规则"
      (EqL "(1)"
           (Rule #f
                 (Ent (&cm Γ (&: $g $Val)) (&conj $S (∀ $v (Ht $P (Ap $g $v) $u $Q)))
                      (∀ $v (Ht $P (Subst $e $g $f $v $x) $u $Q)))
                 (Ent Γ $S (∀ $v (Ht $P (Ap (@ (Rec $f $x $e)) $v) $u $Q)))))
      "取变量" $y "遍历单元素类型" $unitType
      ", 并利用逻辑等价" (&<=> (: $forall (&: $y $unitType) $. Φ) Φ)
      " (前提是" $y "不出现在" Φ "中), 就可以从规则" (RN "Ht-Rec")
      "导出这条规则.")
   ((Example #:id "e-4.7")
    "递归规则也许看起来有些吓人. 为了说明它如何使用, "
    "我们用它来验证一个非常简单的程序, 即计算阶乘的程序. "
    "阶乘函数可以在我们的语言中实现如下."
    (MB (: (split2 $rec:k (&:= (Ap $fac $n)
                               (If (&= $n $0) $1 (&* $n (app $fac (&- $n $1))))))
           "."))
    (P "我们想给它的规约当然是"
       (MB (: $forall $n $. (Ht (&>= $n $0) (Ap $fac $n) $v (&=v $v (Fact $n)))))
       "其中" (Fact $n) "是数" $n "的阶乘.")
    (P "现在我们来概述它的证明. 这里没有逻辑变量" $y
       ", 所以我们将使用简化的规则 (1). 使用这条规则, "
       "我们看到必须证明下面的蕴涵 (上下文" $S "为空)"
       (MB (&vdash (: $forall $n $. (Ht (&>= $n $0) (Ap $f $n) $v (&=v $v (Fact $n))))
                   (: $forall $n $. (Ht (&>= $n $0) (If (&= $n $0) $1 (&* $n (app $f (&- $n $1))))
                                        $v (&=v $v (Fact $n))))))
       "因此我们假设"
       (EqL "(2)" (: $forall $n $. (Ht (&>= $n $0) (Ap $f $n) $v (&=v $v (Fact $n)))) "."))
    (P "为了证明"
       (: $forall $n $. (Ht (&>= $n $0) (If (&= $n $0) $1 (&* $n (app $f (&- $n $1))))
                            $v (&=v $v (Fact $n))))
       ", 我们从使用" (RN "Ht-If") "规则开始. 于是我们需要证明两个三元组"
       (MB (Lines (Ht (&* (&>= $n $0) (&=v (@ (&= $n $0)) $true:k)) $1 $v (&=v $v (Fact $n)))
                  (Ht (&* (&>= $n $0) (&=v (@ (&= $n $0)) $false:k))
                      (&* $n (app $f (&- $n $1))) $v (&=v $v (Fact $n))))))
    (P "第一个留作练习, 我们专注于第二个. 对求值上下文" (&* $n $hole)
       "以及中间断言" $Q "使用" (RN "Ht-bind") ", 其中" $Q "取为"
       (&equiv $Q (&= $v (Fact (@ (&- $n $1)))))
       ", 我们需要证明下面两个三元组"
       (MB (Lines (Ht (&* (&>= $n $0) (&=v (@ (&= $n $0)) $false:k))
                      (app $f (&- $n $1)) $v (&=v $v (Fact (@ (&- $n $1)))))
                  (: $forall $v $. (Ht (&= $v (Fact (@ (&- $n $1)))) (&* $n $v) $u
                                       (&=v $u (Fact $n)))))))
    (P "第一个三元组由推论规则和假设 (2) 得到. 事实上, "
       (&* (&>= $n $0) (&=v (@ (&= $n $0)) $false:k))
       "蕴涵" (&>= (&- $n $1) $0) ", 而用" (&- $n $1)
       "实例化假设 (2) 就得到"
       (MB (Ht (&>= (&- $n $1) $0) (app $f (&- $n $1)) $v (&=v $v (Fact (@ (&- $n $1))))))
       "这正是所需要的. 第二个三元组由" (RN "Ht-Eq")
       "以及等式和阶乘函数的基本性质容易得到."))
   (P "注意, 上面的规则都是以非常基本的形式陈述的, 只要可能就使用值, "
      "这意味着以其基本形式使用它们往往不必要地繁琐. "
      "下面的练习发展了一些导出规则.")
   ((Exercise #:id "e-4.8")
    "证明下面的导出规则. 对于任意" (Em "值") $u "和表达式" $e ", 我们有"
    (MB (: (Rule #f (SJ (Ht $P $e $v $Q)) (SJ (Ht $P (ap $pi_1 (tu0 $e $u)) $v $Q))) "."))
    (P "第二个分量是值这一点很重要. 证明: 如果允许" $e_1
       "是任意表达式, 那么下面的规则一般不成立."
       (MB (: (Rule #f (SJ (Ht $P $e $v $Q)) (SJ (Ht $P (ap $pi_1 (tu0 $e $e_1)) $v $Q))) "."))
       "提示: 如果" $e "和" $e_1 "读写同一个位置会怎样?")
    (P "问题在于我们对" $e_1
       "的行为一无所知. 但我们可以用Hoare三元组刻画它的行为. "
       "请给出一些命题" $P_1 "和" $P_2 ", 或者关于" $P_1 "和" $P_2
       "的一些条件, 使得下面的规则"
       (MB (: (Rule #f (SJ (Ht $P $e $v $Q)) (SJ (Ht $P_1 $e_1 $v $P_2))
                    (SJ (Ht $P (ap $pi_1 (tu0 $e $e_1)) $v $Q))) "."))
       "是可导出的."))
   ((Exercise #:id "e-4.9")
    "从" (RN "Ht-If") "可以导出两条也许更自然的规则, 它们用起来更简单. "
    "它们只要求我们证明将被执行的那个分支的规约."
    (MB (split16
         (Rule "Ht-If-True" (Ht (&* $P (&= $v $true:k)) $e_2 $u $Q)
               (Ht (&* $P (&= $v $true:k)) (If $v $e_2 $e_3) $u $Q))
         (Rule "Ht-If-False" (Ht (&* $P (&= $v $false:k)) $e_3 $u $Q)
               (Ht (&* $P (&= $v $false:k)) (If $v $e_2 $e_3) $u $Q))))
    "从" (RN "Ht-If") "导出" (RN "Ht-If-True") "和" (RN "Ht-If-False") ".")
   ((Exercise #:id "e-4.10")
    "对任意表达式" $e "和" (&in $i (setE $1 $2)) ", 证明下面的导出规则."
    (MB (Rule #f (SJ (Ht $P $e $v (&* (&= $v (Ap $inj_i $u)) $Q)))
              (SJ (Ht (Subst $Q (Ap $inj_i $u) $v) (Subst $e_i $u $x_i) $v $R))
              (SJ (Ht $P (Match $e $x_1 $e_1 $x_2 $e_2) $v $R)))))
   ((Figure* #:id "fig-5")
    "Hoare三元组的规则."
    (P (B "结构规则."))
    (MB (Rules
         (list (HtFrame) (HtFalse) (HtRet))))
    (MB (HtBind))
    (MB (HtCsq))
    (MB (Rules (list (HtDisj) (HtExist))))
    (P (B "语言基本构造的规则."))
    (MB (Rules
         (list (HtOp) (HtLoad))
         (list (HtAlloc) (HtStore))))
    (MB (HtRec))
    (MB (Rules (list (HtProj) (HtMatch))))
    (MB (HtIf))
    (P (B "下面两条规则允许我们把持续的命题移入和移出前条件."))
    (MB (Rules (list (HtEq) (HtHt)))))
   (H3* "Hoare三元组的导出规则" #:id "sec-4.1")
   (P "下面的练习发展了一些以后在证明中会大量使用的基本构件. "
      "它们大多是" (Ref "fig-5")
      "中规则的简单应用或特例, 做这些练习是熟悉这些规则的良好训练.")
   ((Exercise #:id "e-4.11")
    "证明下面的导出规则"
    (MB (Rule "Ht-Pre-Eq"
              (Ent Γ $S (Ht (Subst $P $v $x) (Subst $e $v $x) $u (Subst $Q $v $x)))
              (Ent (&cm Γ (&: $x $Val)) $S (Ht (&conj (&= $x $v) $P) $e $u $Q)))))
   ((Exercise #:id "e-4.12")
    "回忆我们用抽象和应用来定义let表达式" (Let $x $e_1 $e_2)
    ". 证明下面的导出规则"
    (MB (Rule "Ht-let" (SJ (Ht $P $e_1 $x $Q))
              (SJ (∀ $v (Ht (Subst $Q $v $x) (Subst $e_2 $v $x) $u $R)))
              (SJ (Ht $P (Let $x $e_1 $e_2) $u $R))))
    (P "使用这条规则也许有些不方便, 因为大多数时候, 求值" $e_1
       "的结果将是单个值, 而后条件" $Q "将具有形式"
       (&conj (&= $x $v) $Q^) ", 其中" $v "是某个值.")
    (P "下面这条规则是上面那条规则的一个特例, 它反映了这种常见情形. "
       "请从规则" (RN "Ht-let") "导出它."
       (MB (Rule "Ht-let-det" (SJ (Ht $P $e_1 $x (&conj (&= $x $v) $Q)))
                 (SJ (Ht (Subst $Q $v $x) (Subst $e_2 $v $x) $u $R))
                 (SJ (Ht $P (Let $x $e_1 $e_2) $u $R)))))
    (P "定义顺序表达式" (Seq $e_1 $e_2) ", 使得运行这个表达式时, 先把"
       $e_1 "求值为一个值, 丢弃这个值, 然后求值" $e_2
       ". 为所定义的构造证明下面的规约."
       (MB (split16
            (Rule "Ht-seq" (SJ (Ht $P $e_1 $v $Q)) (SJ (Ht (∃ $x $Q) $e_2 $u $R))
                  (SJ (Ht $P (Seq $e_1 $e_2) $u $R)))
            (Rule #f (SJ (Ht $P $e_1 $_ $Q)) (SJ (Ht $Q $e_2 $u $R))
                  (SJ (Ht $P (Seq $e_1 $e_2) $u $R)))))
       "其中" (Bind $_ $Q) "表示" $Q "不提及返回值."))
   ((Exercise #:id "e-4.13")
    "回忆我们把" (Lam $x $e) "定义为" (Rec $f $x $e) ", 其中" $f
    "是某个新鲜变量. 证明下面的导出规则."
    (MB (Rule "Ht-beta" (SJ (Ht $P (Subst $e $v $x) $u $Q))
              (SJ (Ht $P (Ap (@ (Lam $x $e)) $v) $u $Q)))))
   ((Exercise #:id "e-4.14")
    "导出下面的规则."
    (MB (Rule "Ht-bind-det" (Txt $K "是一个求值上下文")
              (SJ (Ht $P $e $x (&conj (&= $x $u) $Q)))
              (SJ (Ht (Subst $Q $u $x) (Plug $K $u) $w $R))
              (SJ (Ht $P (Plug $K $e) $w $R)))))
   (P "证明例子时, 人们不断地使用推论规则" (RN "Ht-csq") ", 绑定规则"
      (RN "Ht-bind") "及其导出版本 (例如" (RN "Ht-bind-det") "), 以及框架规则"
      (RN "Ht-frame") ". 我们现在详细地证明一个简单程序的规约, "
      "以展示这些结构规则是如何使用的. 在后面的例子中, "
      "我们大多数时候会隐式地使用这些规则.")
   ((Example #:id "e-4.15")
    "我们想证明下面的三元组"
    (MB (: (Ht (&\|-> $y $hole) (Let $x $3 (Store $y (&+ $x $2))) $v
               (&conj (&= $v $unit) (&\|-> $y $5))) "."))
    (P "我们从使用规则" (RN "Ht-let-det")
       "开始, 这意味着我们需要证明两个三元组 (回忆等式是持续的命题)"
       (MB (split16 (Ht (&\|-> $y $hole) $3 $x (&* (&= $x $3) $Q))
                    (Ht0 (Subst $Q $3 $x) (Subst (@ (Store $y (&+ $x $2))) $3 $x)
                         (Bind $v (&* (&= $v $unit) (&\|-> $y $5))))))
       "其中" $Q "是某个中间命题. 我们取" $Q "为" (&\|-> $y $hole)
       ", 利用框架规则" (RN "Ht-frame") "和值规则" (RN "Ht-ret")
       ", 就得到第一个三元组.")
    (P "对于第二个三元组, 我们使用确定性的绑定规则" (RN "Ht-bind-det")
       "以及框架规则. 首先我们证明"
       (MB (Ht (&\|-> $y $hole) (&+ $3 $2) $v (&* (&= $v $5) (&\|-> $y $hole))))
       "然后用规则" (RN "Ht-store") "证明"
       (MB (: (Ht (&\|-> $y $hole) (Store $y $5) $v (&* (&= $v $unit) (&\|-> $y $5))) "."))))
   (P "在下文中, 我们不会展示证明的所有单独步骤, 因为那样证明会变得冗长乏味. "
      "我们的基本步骤将涉及下面这个练习所示范的粒度上的Hoare三元组.")
   ((Exercise #:id "e-4.16")
    "详细证明下面的三元组和蕴涵."
    (Ul (Li (MB (Ht (&* $R (&\|-> $ell $m)) (Store $ell (&+ (Deref $ell) $5)) $v
                    (&* $R (&= $v $unit) (&\|-> $ell (@ (&+ $m $5)))))))
        (Li (MB (&vdash (Ht $P (Subst $e (&+ $m $5) $x) $v $Q)
                        (Ht (&* $P (&\|-> $ell $m)) (Let $x (&+ (Deref $ell) $5) $e) $v
                            (&* $Q (&\|-> $ell $m))))))
        (Li "假定" $u "不出现在" $P "和" $Q "中, 证明下面的蕴涵."
            (MB (&vdash (Ht $P (Subst $e $v_1 $x) $v $Q)
                        (Ht (&* (&= $u (tu0 $v_1 $v_2)) $P) (Let $x (Ap $pi_1 $u) $e) $v $Q))))))
   ((Example #:id "e-4.17")
    "一个涉及内存位置的稍微复杂一些的例子涉及下面的函数. 令"
    (MB (&= $swap (Lam (split2 $x $y) (Let $z (Deref $x) (Seq (Store $x (Deref $y)) (Store $y $z))))))
    "为交换两个位置上的值的函数."
    (P "我们想刻画这个函数确实交换了给定的两个位置上的值. "
       "下面的规约是对此的一种可能的形式化."
       (MB (: (Ht (&* (&\|-> $ell_1 $v_1) (&\|-> $ell_2 $v_2)) (Ap $swap $ell_1 $ell_2) $v
                  (&conj (&= $v $unit) (&* (&\|-> $ell_1 $v_2) (&\|-> $ell_2 $v_1)))) ".")))
    (P "为了证明它, 我们将使用" (RN "Ht-let-det") ", 因此需要证明下面两个三元组:"
       (MB (Lines (Ht (&* (&\|-> $ell_1 $v_1) (&\|-> $ell_2 $v_2)) (Deref $ell_1) $v
                      (&conj (&= $v $v_1) (&* (&\|-> $ell_1 $v_1) (&\|-> $ell_2 $v_2))))
                  (Ht (&* (&\|-> $ell_1 $v_1) (&\|-> $ell_2 $v_2))
                      (Seq (Store $ell_1 (Deref $ell_2)) (Store $ell_2 $v_1)) $v
                      (&conj (&= $v $unit) (&* (&\|-> $ell_1 $v_2) (&\|-> $ell_2 $v_1)))))))
    (P "第一个由" (RN "Ht-frame") "和" (RN "Ht-load")
       "直接得到. 对于第二个, 我们使用顺序规则" (RN "Ht-seq")
       ", 因此需要证明下面两个三元组:"
       (MB (Lines (Ht (&* (&\|-> $ell_1 $v_1) (&\|-> $ell_2 $v_2)) (Store $ell_1 (Deref $ell_2)) $_
                      (&* (&\|-> $ell_1 $v_2) (&\|-> $ell_2 $v_2)))
                  (Ht (&* (&\|-> $ell_1 $v_2) (&\|-> $ell_2 $v_2)) (Store $ell_2 $v_1) $v
                      (&conj (&= $v $unit) (&* (&\|-> $ell_1 $v_2) (&\|-> $ell_2 $v_1)))))))
    (P "回忆" (&\|-> $ell_2 $v_2) "蕴涵" (&\|-> $ell_2 $hole)
       ". 因此第二个规约由" (RN "Ht-frame") ", " (RN "Ht-csq") "和"
       (RN "Ht-store") "得到.")
    (P "对于第一个, 我们需要再次使用确定性的绑定规则" (RN "Ht-bind-det")
       ". 之后, 证明由与我们已经解释过的部分类似的部分构成."))
   ((Remark #:id "e-4.18")
    "注意, 即使位置" $ell_1 "和" $ell_2 "相同, " $swap
    "也能正常工作. 因此" $swap "的另一个规约是"
    (MB (: (Ht (&conj (&\|-> $ell_1 $v_1) (&\|-> $ell_2 $v_2)) (Ap $swap $ell_1 $ell_2) $v
               (&conj (&= $v $unit) (&\|-> $ell_1 $v_2) (&\|-> $ell_2 $v_1))) "."))
    "就我们现有的规则而言, 这个规约与前一个是不可比较的 "
    "(两者都不能从另一个导出). 事实上, 用我们现有的规则, 我们无法证明这个规约.")
   (H3* "对可变数据结构的推理" #:id "sec-4.2")
   (P "在下面的例子中, 我们将使用链表 -- 带有前向链接的引用单元构成的链. "
      "为了刻画它们的行为, 我们假定 (如" (Ref "sec-3.3")
      "中所解释的) 我们的逻辑中有序列以及序列上的运算, 并且它们具有预期的性质. 我们用"
      $nil "表示空序列, 用" (&:: $x $xs) "表示由元素" $x "和序列" $xs
      "构成的序列. 我们定义一个谓词" $isList
      ", 把具体的程序值与逻辑序列联系起来. 链表的表示将模仿归纳定义的列表, "
      "它要么是空的 (" (ap $inj_1 $unit) "), 要么是一个指针, "
      "指向由一个值和另一个列表构成的序对 (" (Ap $inj_2 $ell) ", 其中"
      (&\|-> $ell (tu0 $h $t)) "). 不过要注意, 这" (Em "不")
      "是ML或Coq这类静态类型函数式语言中那种意义上的归纳定义的数据结构 -- "
      "它模仿了那种形状, 但没有什么东西本质上阻止形成例如循环的列表.")
   (P "谓词" (IsList $l $xs) "把值" $l "与序列" $xs
      "联系起来; 它通过对" $xs "归纳来定义:"
      (MB (Tab "left"
               (list (&equiv (IsList $l $nil) (&= $l (ap $inj_1 $unit))))
               (list (&equiv (IsList $l (@ (&:: $x $xs)))
                             (∃ $hd $l^ (&* (&= $l (app $inj_2 $hd)) (&\|-> $hd (tu0 $x $l^))
                                            (IsList $l^ $xs))))))))
   (P "注意, 虽然我们的数据表示本身并不能保证例如没有循环列表, 但上面的谓词"
      (IsList $l $xs) "确实保证了列表" $l "是无环的, 因为" $hd
      "指针与该谓词的归纳出现之间是分离的.")
   ((Exercise #:id "e-4.19")
    "解释为什么分离合取保证了列表是无环的. 如果我们使用普通合取, 会出什么问题?")
   (P "为了给出下一个例子的规约, 我们假定逻辑中有序列上的map函数. "
      "它是从序列到序列的逻辑函数, 把" $f
      "应用于序列的每个下标处: 它由下面两个等式定义"
      (MB (Tab "left"
               (list (&equiv (Ap $map $f $nil) $nil))
               (list (&equiv (Ap $map $f (@ (&:: $x $xs)))
                             (&:: (Ap $f $x) (Ap $map $f $xs)))))))
   ((Example #:id "e-4.20")
    "现在我们具备了编写一个链表上的简单程序并给出其规约的全部要素. 令"
    $inc "表示下面这个把整数链表中所有值加一的程序:"
    (MB (Prog (: (split2 $rec:k (Ap $inc $l)) $:= (split2 $match:k $l $with:k))
              (Ind 5 (Arms (Arm (: (Ap $inj_1 $x_1) $=>) $unit)
                           (Arm (: $\| (Ap $inj_2 $x_2) $=>)
                                (split2 $let:k (&:= $h (Ap $pi_1 (Deref $x_2))) $in:k)
                                (split2 $let:k (&:= $t (Ap $pi_2 (Deref $x_2))) $in:k)
                                (: (Store $x_2 (tu0 (&+ $h $1) $t)) $\;)
                                (Ap $inc $t))))
              (Ind 5 $end:k)))
    (P "我们希望给它下面的规约:"
       (MB (: $forall $xs $. $forall $l $.
              (Ht (IsList $l $xs) (Ap $inc $l) $v
                  (&conj (&= $v $unit) (IsList $l (@ (Ap $map (@ (: $1 $+)) $xs))))))))
    (P "我们使用" (RN "Ht-Rec") "规则, 并考虑两种情形: 我们利用序列" $xs
       "要么为空" $nil ", 要么有一个头" $x "后面跟着另一个序列" $xs^ "这一事实.")
    (P "在第一种情形中, 我们需要证明"
       (MB (: $forall $l $.
              (Ht (IsList $l $nil) (split2 $match:k $l $with:k $..h) $v
                  (&conj (&= $v $unit) (IsList $l (@ (Ap $map (@ (: $1 $+)) $nil)))))))
       "在第二种情形中, 需要证明"
       (MB (: $forall (&cm $x $xs^) $. $forall $l $.
              (Ht (IsList $l (@ (&:: $x $xs^))) (split2 $match:k $l $with:k $..h) $v
                  (&conj (&= $v $unit) (IsList $l (@ (Ap $map (@ (: $1 $+)) (@ (&:: $x $xs^)))))))))
       "其中在函数体中, 我们已经把" $inc "替换为函数" $f
       ", 对它我们假设下面的三元组成立 (" (RN "Ht-Rec") "规则前提中的假设)"
       (EqL "(3)" (: $forall $xs $. $forall $l $.
                     (Ht (IsList $l $xs) (Ap $f $l) $v
                         (&conj (&= $v $unit) (IsList $l (@ (Ap $map (@ (: $1 $+)) $xs))))) "."))
       "在两种情形中, 我们都借助" (Ref "e-4.10")
       "中导出的match规则来进行, 因为谓词" $isList
       "给出了足够的信息来确定match语句会选择哪个分支.")
    (P "在第一种情形中, 我们有" (&equiv (IsList $l $nil) (&= $l (ap $inj_1 $unit)))
       ", 因此借助" (RN "Ht-frame") "和" (RN "Ht-Pre-Eq") ", 再接上"
       (RN "Ht-ret") ", 我们容易证明"
       (MB (Ht (IsList $l $nil) $l $v (&* (&= $v (Ap $inj_1 $unit)) (IsList $l $nil)))))
    (P "因此我们知道会选择第一个分支, 于是根据" (Ref "e-4.10")
       "中导出的match规则, 我们需要证明下面的三元组."
       (MB (Ht (IsList $l $nil) $unit $v (&* (&= $v $unit) (IsList $l (@ (Ap $map (@ (&+ $1)) $nil))))))
       "在把" (IsList $l $nil) "框架掉之后, 它由" (RN "Ht-ret")
       "得到; 之所以可以这样做, 是因为" (&equiv (Ap $map (@ (&+ $1)) $nil) $nil) ".")
    (P "在序列非空的情形中, 我们有"
       (MB (&equiv (IsList $l (@ (&:: $x $xs^)))
                   (∃ $hd $l^ (&* (&= $l (Ap $inj_2 $hd)) (&\|-> $hd (tu0 $x $l^)) (IsList $l^ $xs^)))))
       "{译注: 原文左边写作" (IsList $l (@ (&:: $x $xs))) ", 应为笔误.} "
       "因此, 对某个" $l^ "和" $hd ", 借助规则" (RN "Ht-exist")
       ", 框架规则, " (RN "Ht-Pre-Eq") "规则和" (RN "Ht-ret") "规则, 我们可以证明"
       (MB (HtV (&* (&= $l (Ap $inj_2 $hd)) (&\|-> $hd (tu0 $x $l^)) (IsList $l^ $xs^))
                $l $r (&* (&= $r (Ap $inj_2 $hd)) (&= $l (Ap $inj_2 $hd))
                          (&\|-> $hd (tu0 $x $l^)) (IsList $l^ $xs^))))))
   ((Exercise #:id "e-4.21")
    "用刚才提到的规则详细证明这个Hoare三元组.")
   (P "这就足以确定match选择第二个分支, 并且借助" (Ref "e-4.10")
      "中导出的match规则, 我们接着验证第二个分支的函数体. 反复使用规则"
      (RN "Ht-let-det") "和" (RN "Ht-Proj") ", 我们很快就证明了"
      (MB (HtV (&* (&= $l (Ap $inj_2 $hd)) (&\|-> $hd (tu0 $x $l^)) (IsList $l^ $xs^))
               (Lines (split2 $let:k (&:= $h (Ap $pi_1 (Deref $hd))) $in:k)
                      (split2 $let:k (&:= $t (Ap $pi_2 (Deref $hd))) $in:k)
                      (Store $hd (tu0 (&+ $h $1) $t)))
               #f (&* (&= $l (Ap $inj_2 $hd)) (&\|-> $hd (tu0 (&+ $x $1) $l^)) (IsList $l^ $xs^)
                      (&= $t $l^) (&= $h $x))))
      "现在,"
      (MB (&* (&= $l (Ap $inj_2 $hd)) (&\|-> $hd (tu0 (&+ $x $1) $l^)) (IsList $l^ $xs^)
              (&= $t $l^) (&= $h $x)))
      "显然蕴涵"
      (MB (&* (&= $l (Ap $inj_2 $hd)) (&\|-> $hd (tu0 (&+ $x $1) $l^)) (IsList $t $xs^)))
      "因此, 借助顺序规则" (RN "Ht-seq") "和推论规则" (RN "Ht-csq")
      ", 剩下需要证明的是"
      (MB (HtV (&* (&= $l (Ap $inj_2 $hd)) (&\|-> $hd (tu0 (&+ $x $1) $l^)) (IsList $t $xs^))
               (Ap $f $t)
               $r (&* (&= $r $unit) (IsList $l (@ (Ap $map (@ (&+ $1)) (@ (&:: $x $xs^))))))))
      "而这由归纳假设 (3) 以及谓词" $isList "的定义得到.")
   ((Remark #:id "e-4.22")
    (B "(关于接受多个参数的函数) ")
    "编程语言" |$lambda_ref,conc|
    "只有接受单个参数的原始函数. 接受多个参数的函数可以编码为返回函数的高阶函数, "
    "或者编码为接受元组作为参数的函数."
    (P "因此我们使用一些句法糖, 以更可读的方式书写接受多个参数的函数. 我们把"
       (MB (split2 $rec:k (&:= (Ap $f (&cm $x $y)) $e)))
       "写作下面这个项的简写"
       (MB (: (split2 $rec:k (&:= (Ap $f $p) (Let $x (Ap $pi_1 $p) (Let $y (Ap $pi_2 $p) $e)))) "."))
       "这一记号以类似的方式推广到三个或更多的参数. 相应的导出Hoare规则如下"
       (MB (Rule "Ht-Rec-multi"
                 (Ent (&cm Γ (&: $g $Val))
                      (&conj $S (∀ $z (∀ $v_1 (∀ $v_2 (Ht $P (ap $g (tu0 $v_1 $v_2)) $u $Q)))))
                      (∀ $z (∀ $v_1 (∀ $v_2 (Ht $P (Subst $e $g $f $v_1 $x $v_2 $y) $u $Q)))))
                 (Ent Γ $S (∀ $z (∀ $v (Ht (&conj (∃ $v_1 $v_2 (&= $v (tu0 $v_1 $v_2))) $P)
                                           (Ap (@ (split2 $rec:k (&:= (Ap $f (&cm $x $y)) $e))) $v)
                                           $u (&conj (∃ $v_1 $v_2 (&= $v (tu0 $v_1 $v_2))) $Q)))))))
       "其中我们假定变量" $v "对" $P "和" $Q "是新鲜的."))
   ((Exercise #:id "e-4.23")
    "导出规则" (RN "Ht-Rec-multi") ".")
   ((Exercise #:id "e-4.24")
    "令" $append "为下面的函数, 它接受两个链表作为参数, 返回一个由两者连接而成的列表."
    (MB (Prog (: (split2 $rec:k (Ap $append (&cm $l $l^))) $:= (split2 $match:k $l $with:k))
              (Ind 7 (Arms (Arm (: (Ap $inj_1 $x_1) $=>) $l^)
                           (Arm (: $\| (Ap $inj_2 $x_2) $=>)
                                (split2 $let:k (&:= $p (Deref $x_2)) $in:k)
                                (split2 $let:k (&:= $r (Ap $append (@ (Ap $pi_2 $p)) $l^)) $in:k)
                                (: (Store $x_2 (tu0 (Ap $pi_1 $p) $r)) $\;)
                                (Ap $inj_2 $x_2))))
              (Ind 7 $end:k)))
    (P "我们希望给它下面的规约, 其中" $++ "是数学序列上的连接."
       (MB (: (: $forall (&cm $xs $ys $l $l^) $.
                 (Ht (&* (IsList $l $xs) (IsList $l^ $ys)) (Ap $append $l $l^) $v
                     (IsList $v (@ (&++ $xs $ys))))) ".")))
    (Ul (Li "证明这个规约.")
        (Li "下面的规约也成立吗?"
            (MB (: $forall (&cm $xs $ys $l $l^) $.
                   (Ht (&conj (IsList $l $xs) (IsList $l^ $ys)) (Ap $append $l $l^) $v
                       (IsList $v (@ (&++ $xs $ys))))))
            "提示: 想一想" (Ap $append $l $l) "的结果是什么.")))
   ((Exercise #:id "e-4.25")
    "上一个练习中的" $append
    "函数不是尾递归的, 因此它的空间消耗与第一个列表的长度成线性关系. "
    "链表的append的一个更好的实现如下."
    (MB (Prog (: (&= (Ap $append^ $l $l^)
                     (split2 $let:k (&:= $go (split2 $rec:k (&:= (Ap $f $h $p)
                                                                (split2 $match:k $h $with:k)))))))
              (Ind 14 (Arms (Arm (: (Ap $inj_1 $x_1) $=>) (Store $p (tu0 (Ap $pi_1 (@ (Deref $p))) $l^)))
                            (Arm (: $\| (Ap $inj_2 $x_2) $=>) (Ap $f (@ (Ap $pi_2 (@ (Deref $x_2)))) $x_2))))
              (Ind 14 $end:k)
              (Ind 5 (split2 $in:k $match:k $l $with:k))
              (Ind 6 (Arms (Arm (: (Ap $inj_1 $x_1) $=>) $l^)
                           (Arm (: $\| (Ap $inj_2 $x_2) $=>) (: (Ap $go $l $x_2) $\;) $l)))
              (Ind 6 $end:k)))
    (P "在函数" $go "中, 值" $p "是我们遍历" $l "时见到的列表" $l
       "的最后一个结点. 因此" $go "遍历第一个列表, 一旦到达末尾, "
       "它就更新最后一个结点中的尾指针, 使其指向第二个列表" $l^ ".")
    (P "为" $append^ "证明与上面的" $append
       "相同的规约. 你需要为函数" $go "想出一个足够强的不变式, 把"
       $h ", " $p "与" $xs "和" $ys "联系起来."))
   ((Exercise #:id "e-4.26")
    "为链表实现一个" $length "函数, 给出规约并证明其正确.")
   ((Exercise #:id "e-4.27")
    "利用上面的规约, 用" $append "和" $length
    "构造一个程序, 给它一个合理的规约并加以证明.")
   (P "对于下面的例子, 我们需要把一个链表与一个数学序列的逆序联系起来. "
      "序列上的reverse函数定义如下:"
      (MB (Tab "right center left"
               (list (Ap $reverse $nil) $equiv $nil)
               (list (Ap $reverse (@ (&:: $x $xs))) $equiv
                     (&++ (Ap $reverse $xs) (bra0 $x))))))
   ((Example #:id "e-4.28")
    "考虑下面的程序, 它原地逆转一个链表, 并用一个累加器记住函数访问过的最后一个元素:"
    (MB (Prog (: (split2 $rec:k (Ap $rev (&cm $l $acc))) $:= (split2 $match:k $l $with:k))
              (Ind 6 (Arms (Arm (: (Ap $inj_1 $x_1) $=>) $acc)
                           (Arm (: $\| (Ap $inj_2 $x_2) $=>)
                                (split2 $let:k (&:= $h (Ap $pi_1 (Deref $x_2))) $in:k)
                                (split2 $let:k (&:= $t (Ap $pi_2 (Deref $x_2))) $in:k)
                                (: (Store $x_2 (tu0 $h $acc)) $\;)
                                (ap $rev (tu0 $t $l)))))
              (Ind 6 $end:k)))
    (P "直觉上, 我们希望给它下面的规约:"
       (MB (: $forall $vs $. $forall $hd $.
              (Ht (IsList $hd $vs) (ap $rev (tu0 $hd (Ap $inj_1 $unit))) $r
                  (IsList $r (@ (Ap $reverse $vs)))))))
    (P "然而由此得到的归纳假设不够强, 我们需要" (Em "加强")
       "这个规约. 一方面, 我们现在要证明一个更强的命题, 这需要更多的工作. "
       "另一方面, 我们可以借助一个强得多的归纳假设, 最终让证明得以完成.")
    (P "我们把" $rev "的规约推广为下面的规约:"
       (MB (: $forall (&cm $vs $us) $. $forall (&cm $hd $acc) $.
              (Ht (&* (IsList $hd $vs) (IsList $acc $us)) (ap $rev (tu0 $hd $acc)) $r
                  (IsList $r (@ (&++ (Ap $reverse $vs) $us))))))))
   ((Exercise #:id "e-4.29")
    "考虑数学序列上reverse的一个尾递归实现, 它由下面的等式定义:"
    (MB (Tab "right center left"
             (list (Ap $reverse^ $nil $acc) $equiv $acc)
             (list (Ap $reverse^ (@ (&:: $x $xs)) $acc) $equiv
                   (Ap $reverse^ $xs (@ (&:: $x $acc))))))
    "请确信" (: $forall $xs $. (&equiv (Ap $reverse^ $xs $nil) (Ap $reverse $xs)))
    "不能直接通过归纳证明, 因为由此得到的归纳假设太弱.")
   ((Exercise #:id "e-4.30")
    "证明原地逆转两次会得到原来的列表.")
   (P "我们在这里继续证明一般的规约. 策略与" $inc "函数的情形相同: 我们使用"
      (RN "Ht-Rec") "规则并对序列" $vs "分情形讨论, 再接上导出的match规则.")
   (P "若" (&= $vs $nil) ", 我们论证"
      (MB (Ht (&* (IsList $l $nil) (IsList $acc $us)) $l $r
              (&* (&= $r (Ap $inj_1 $unit)) (IsList $acc $us))))
      "因此, 借助" (Ref "e-4.10")
      "中导出的match规则, 我们需要为match的第一个分支证明下面的三元组."
      (MB (Ht (IsList $acc $us) $acc $r (IsList $r (@ (&++ (Ap $reverse $nil) $us)))))
      "由于" (&equiv (&++ (Ap $reverse $nil) $us) $us) ", 容易看出它成立.")
   (P "若对某个" $v "和" $vs^ "有" (&= $vs (&:: $v $vs^))
      ", 那么展开谓词" $isList "可以看到存在" (&cm $l^ $hd) "使得"
      (MB (HtV (&* (IsList $l (@ (&:: $v $vs^))) (IsList $acc $us))
               $l
               $r (&* (&= $r (Ap $inj_2 $hd)) (&= $l $r) (&\|-> $hd (tu0 $v $l^))
                      (IsList $l^ $vs^) (IsList $acc $us))))
      "于是我们处于match的第二个分支. 我们先证明"
      (MB (HtV (&* (&= $l (Ap $inj_2 $hd)) (&\|-> $hd (tu0 $v $l^)) (IsList $l^ $vs^) (IsList $acc $us))
               (Lines (split2 $let:k (&:= $h (Ap $pi_1 (Deref $hd))) $in:k)
                      (split2 $let:k (&:= $t (Ap $pi_2 (Deref $hd))) $in:k)
                      (Store $hd (tu0 $h $acc)))
               #f (&* (&= $l (Ap $inj_2 $hd)) (&\|-> $hd (tu0 $v $acc)) (IsList $l^ $vs^)
                      (IsList $acc $us) (&= $h $v) (&= $t $l^))))
      "这要反复应用" (RN "Ht-let-det") "和" (RN "Ht-Proj") ". 显然命题"
      (MB (&* (&= $l (Ap $inj_2 $hd)) (&\|-> $hd (tu0 $v $acc)) (IsList $l^ $vs^)
              (IsList $acc $us) (&= $h $v) (&= $t $l^)))
      "蕴涵命题"
      (MB (&* (&= $l (Ap $inj_2 $hd)) (&\|-> $hd (tu0 $v $acc)) (IsList $t $vs^)
              (IsList $acc $us) (&= $h $v)))
      "而按照谓词" $isList "的定义, 它就是"
      (MB (&* (IsList $t $vs^) (IsList $l (@ (&:: $v $us)))))
      "最后, 利用归纳假设 (" (RN "Ht-Rec") "的假设), 我们有"
      (MB (HtV (&* (IsList $t $vs^) (IsList $l (@ (&:: $v $us))))
               (ap $rev (tu0 $t $l))
               $r (IsList $r (@ (&++ (Ap $reverse $vs^) (&:: $v $us))))))
      "注意到" (&equiv (@ (&++ (Ap $reverse $vs^) (&:: $v $us)))
                       (&++ (app $reverse (&:: $v $vs^)) $us))
      ", 我们就完成了. {译注: 原文这里以及下面的后条件中, 最后的" $us "都写作" $vs
      ", 应为笔误.}")
   (P "因此, 用顺序规则" (RN "Ht-seq") "和推论规则" (RN "Ht-csq")
      "把这些组合起来, 我们就证明了"
      (MB (HtV (&* (&= $l (Ap $inj_2 $hd)) (&\|-> $hd (tu0 $v $l^)) (IsList $l^ $vs^) (IsList $acc $us))
               (Lines (split2 $let:k (&:= $h (Ap $pi_1 (Deref $hd))) $in:k)
                      (split2 $let:k (&:= $t (Ap $pi_2 (Deref $hd))) $in:k)
                      (: (Store $hd (tu0 $h $acc)) $\; (ap $rev (tu0 $t $l))))
               $r (IsList $r (@ (&++ (app $reverse (&:: $v $vs^)) $us)))))
      "这正是所要求的.")
   (H3* "抽象数据类型" #:id "sec-4.3")
   (P "假设我们想编写一个简单的计数器模块并给出其规约. "
      "编写它和给出规约都有好几种方式.")
   (P "最简单的方式是编写下面三个函数"
      (MB (Tab "right center left"
               (list $mk_counter $= (Lam $_ (Alloc $0)))
               (list $inc_counter $= (Lam $x (Store $x (&+ (Deref $x) $1))))
               (list $read_counter $= (Deref $x))))
      "并证明下面三个规约"
      (MB (Lines (Ht $True (ap $mk_counter $unit) $v (&\|-> $v $0))
                 (Ht (&\|-> $ell $n) (Ap $inc_counter $ell) $v
                     (&conj (&= $v $unit) (&\|-> $ell (&+ $n $1))))
                 (: (Ht (&\|-> $ell $n) (Ap $read_counter $ell) $v
                        (&conj (&= $v $n) (&\|-> $ell $n))) "."))))
   ((Exercise #:id "e-4.31")
    "证明上面三个规约.")
   (P "上面的规约并不令人满意, 因为它完全暴露了计数器的内部, "
      "这意味着它不是模块化的: 如果我们相对于上面的规约验证了计数器的一个客户端, "
      "然后又改变了计数器的实现, 那么规约很可能也会改变, 我们就不得不重新验证客户端. "
      "一个更抽象也更模块化的规约如下, 它对" (Q "计数器表示谓词") $C
      "作存在量化, 从而隐藏了返回值是一个位置这一事实."
      (MBL "(4)"
           (Lines (: $exists (&: $C (&-> $Val $NN $Prop)) $.)
                  (: (Ht $True (ap $mk_counter $unit) $c (appl $C $c $0)) $*)
                  (: $forall $c $. (Ht (appl $C $c $n) (Ap $inc_counter $c) $v
                                       (&conj (&= $v $unit) (appl $C $c (&+ $n $1)))) $*)
                  (: $forall $c $. (Ht (appl $C $c $n) (Ap $read_counter $c) $v
                                       (&conj (&= $v $n) (appl $C $c $n))) "."))))
   (P "这种方法也不理想, 因为由三个独立函数构成的代码本身并不提供任何抽象 "
      "(这段代码的客户端可以直接修改表示计数器的引用单元的内容, "
      "而不仅仅是通过读取和递增方法), 而且这也不是实际中会写的那种代码. "
      "在有类型的语言中, 这三个函数通常会被封装在一个模块中, 而"
      $mk_counter "方法的返回类型将是抽象的, 只支持读和写操作.")
   (P "在我们的无类型语言中, 我们也可以隐藏内部状态, 只暴露读取和递增方法, 如下所示:"
      (MB (&= $counter (Lam $_ (Let $x (Alloc $0)
                                    (tu0 (Lam $_ (Store $x (&+ (Deref $x) $1)))
                                         (Lam $_ (Deref $x)))))))
      "其思想是, counter方法返回一对方法, 它们有一个隐藏的内部状态变量" $x
      ". 这个计数器的规约需要嵌套的Hoare三元组. 下面是一种可能. "
      "为了便于阅读, 我们用" (Fld $v "inc") "代替" (Ap $pi_1 $v) ", " (Fld $v "read") "也类似."
      (MB (split2 (cur0 $True) (ap $counter $unit)
                  (curb (: $v $. (∃ $ell (Tab "center"
                                              (list (: (&\|-> $ell $0) $*))
                                              (list (: $forall $n $. (Ht (&\|-> $ell $n) (ap (Fld $v "inc") $unit) $u
                                                                         (&conj (&= $u $unit) (&\|-> $ell (@ (&+ $n $1))))) $*))
                                              (list (: $forall $n $. (Ht (&\|-> $ell $n) (ap (Fld $v "read") $unit) $u
                                                                         (&conj (&= $u $n) (&\|-> $ell $n)))))))))))
      "这个规约的一个缺点同样是, 它暴露了内部状态是一个包含计数器值的位置这一事实.")
   ((Exercise #:id "e-4.32")
    "证明counter方法满足上面的规约.")
   (P "一个更好的, 模块化的规约把内部状态完全隐藏在一个抽象谓词中:"
      (MBL "(5)"
           (split2 (cur0 $True) (ap $counter $unit)
                   (curb (: $v $. $exists (&: $C (&-> $NN $Prop)) $.
                            (Tab "center"
                                 (list (: (app $C $0) $*))
                                 (list (: $forall $n $. (Ht (app $C $n) (ap (Fld $v "inc") $unit) $u
                                                            (&conj (&= $u $unit) (app $C (&+ $n $1)))) $*))
                                 (list (: $forall $n $. (Ht (app $C $n) (ap (Fld $v "read") $unit) $u
                                                            (&conj (&= $u $n) (app $C $n)))))))))))
   ((Exercise #:id "e-4.33")
    "证明counter方法的这个规约. 你能从前一个规约导出它吗? 反过来呢? "
    "你能从现在这个规约导出前一个规约吗? 提示: 想一想counter的另一种实现, "
    "它满足第二个规约, 但不满足第一个.")
   ((Exercise #:id "e-4.34")
    "借助方法" $mk_counter ", " $inc_counter "和" $read_counter
    "定义counter方法, 并从规约 (4) 导出规约 (5).")
   (P "理想情况下, 我们会希望使用这种代码与规约的组合. 然而, "
      "在配套的Coq形式化中使用时, 它在实用性上有一些缺点. "
      "其中最主要的是, 定义例如一个" (B "is_counter")
      "谓词并使用它, 要比总是不得不处理对一个存在量化的谓词的消去容易. "
      "为了让证明更易于处理, 我们因此通常会按照 (4) 的风格编写模块和规约, "
      "并且明白我们放弃了编程语言层面的抽象.")
   (P "只要我们只使用程序的规约, 实际的实现暴露了更多细节就无关紧要. "
      "正如我们将在例子中看到的, 这就是我们证明模块的客户端的方式. "
      "例如, 在Coq中工作时, 我们可以利用Coq的抽象特性来确保以这种方式使用代码和规约.")
   (H4. "抽象数据类型与所有权转移: 一个栈模块" #:switch? #f #:id "sec-4.3.1")
   (P "我们希望给一个栈模块写出规约, 它有三个方法: 用于创建栈的" $mk_stack
      ", 以及用于在栈顶添加和移除元素的" $push "和" $pop
      "方法. 从上一节获得启发, 我们可能会想出栈模块的如下规约."
      (MBL "(6)"
           (Lines (: $exists (&: $isStack (&-> $Val (Ap $list $Val) $Prop)) $.)
                  (Ind 1 (: (Ht $True (ap $mk_stack $unit) $s (IsStack $s $nil)) $conj))
                  (Ind 1 (: $forall $s $. $forall (&cm $x $xs) $.
                            (Ht (IsStack $s $xs) (appl $push $x $s) $v
                                (&conj (&= $v (Ap $inj_1 $unit)) (IsStack $s (&:: $x $xs))))
                            $conj))
                  (Ind 1 (: $forall $s $. $forall (&cm $x $xs) $.
                            (Ht (IsStack $s (&:: $x $xs)) (app $pop $s) $v
                                (&conj (&= $v (Ap $inj_2 $x)) (IsStack $s $xs)))))))
      "这里" (IsStack $s $xs) "是一个断言, 说明" $s
      "是一个栈, 它包含元素列表" $xs
      " (按指定的顺序). push和pop的规约是不言自明的. "
      "这个规约对于验证某些客户端是有用的, 即那些向栈中压入以及从栈中弹出纯值 "
      "(例如数, 字符串和整数) 的客户端. 然而, 要验证操作例如位置的栈的客户端, 它还不够强.")
   ((Exercise #:id "e-4.35")
    "利用上面的栈规约, 证明如下定义的程序" $e
    (MB (Let $s (ap $mk_stack $unit)
             (Seq (appl $push $1 $s) (appl $push $2 $s) (app $pop $s) (app $pop $s))))
    "满足规约"
    (MB (: (Ht $True $e $v (&= $v (Ap $inj_2 $1))) ".")))
   (P "上面的栈规约之所以足以推理压入和弹出纯值的栈客户端, "
      "是因为关于一个纯值的所有相关信息都包含在值本身之中. "
      "相反, 其他值 (例如位置) 的含义取决于其他特征, "
      "例如对于位置而言, 取决于堆. 因此, 为了能够推理压入和弹出非纯值的客户端, "
      "我们需要一个允许我们把这些额外信息转移到栈中以及从栈中转移出来的规约. "
      "为此, 我们修改规约, 使得" $isStack
      "谓词不直接指定值的列表, 而是以Iris谓词的形式指定它们的性质, "
      "这些谓词对栈中存储的值成立.")
   (P "于是, 栈模块的新规约如下."
      (MBL "(7)"
           (Lines (: $exists (&: $isStack (&-> $Val (Ap $list (@ (&-> $Val $Prop))) $Prop)) $.)
                  (Ind 1 (: (Ht $True (ap $mk_stack $unit) $s (IsStack $s $nil)) $conj))
                  (Ind 1 (: $forall $s $. $forall Φ $. $forall $Phis $.
                            (Ht (&* (IsStack $s $Phis) (app Φ $x)) (appl $push $x $s) $v
                                (&conj (&= $v $unit) (IsStack $s (&:: Φ $Phis))))
                            $conj))
                  (Ind 1 (: $forall $s $. $forall Φ $. $forall $Phis $.
                            (Ht (IsStack $s (&:: Φ $Phis)) (app $pop $s) $v
                                (&* (app Φ $v) (IsStack $s $Phis))))))))
   (P "关于这个规约, 有几点值得注意. 首先是对任意谓词" Φ "和谓词列表" $Phis
      "的全称量化, 这使得规约是" (Em "高阶的") ".")
   (P "第二点值得注意的是push和pop方法规约中的" (Em "所有权转移")
      ". 这与上面" (Ref "sec-3.1") "中解释的断言的所有权读法有关. "
      "其思想是, 压入时, 栈的客户端把与元素" $x "相关联的资源 (断言"
      (app Φ $x) ") 转移给栈. 反过来, 执行弹出操作时, 栈的客户端得到值" $v
      "以及与该值相关联的资源 (断言" (app Φ $v) ").")
   (P "可以转移的资源的一个例子是指向断言" (&\|-> $ell $3) ". 在这种情况下, 谓词"
      Φ "将被实例化为" (Lam $x (&\|-> $x $3)) ".")
   ((Exercise #:id "e-4.36")
    "从更一般的规约 (7) 导出规约 (6).")
   (P "为了看出这个更一般的规约在哪里有用, 我们来考虑一个示例客户端."
      (MBL "(8)"
           (Lines (split2 $let:k (&:= $s (ap $mk_stack $unit)) $in:k)
                  (split2 $let:k (&:= $x_1 (Alloc $1)) $in:k)
                  (split2 $let:k (&:= $x_2 (Alloc $2)) $in:k)
                  (: (Seq (appl $push $x_1 $s) (appl $push $x_2 $s) (app $pop $s)) $\;)
                  (split2 $let:k (&:= $y (app $pop $s)) $in:k)
                  (split2 $match:k $y $with:k)
                  (Arms (Arm (: (Ap $inj_1 $unit) $=>) $unit)
                        (Arm (: $\| (Ap $inj_2 $ell) $=>) (Deref $ell)))
                  $end:k)))
   ((Exercise #:id "e-4.37")
    "证明程序 (8) 的下面这个规约."
    (MB (: (Ht $True (Mtext "(8)") $v (&= $v $1)) ".")))
   (P "更强的规约也让我们在给处理栈的函数写规约时有了更多的灵活性. "
      "例如, 我们可以如下刻画一个函数" $f
      ", 它期望一个由指向素数的位置组成的栈, 并返回一个素数."
      (MB (Ht (&* (IsStack $s $Phis) (app $PrimeLoc $Phis)) (Ap $f $s) $v (app $isPrime $v)))
      "其中" (app $PrimeLoc Φ) "断言" $Phis
      "中的所有谓词都具有特定的形式, 即它们只对指向素数的位置成立. 而"
      (app $isPrime $v) "断言" $v "是一个素数. 这里我们略去它的定义.")
   (P "断言" (app $PrimeLoc $Phis) "可以通过对列表" $Phis
      "的递归, 由下面两种情形来定义."
      (MB (Tab "right center left"
               (list (app $PrimeLoc $nil) $equiv $True)
               (list (app $PrimeLoc (&:: Φ $Phis)) $equiv
                     (&* (@ (&wand (app Φ $v) (∃ $n (&* (&\|-> $v $n) (app $isPrime $n)))))
                         (app $PrimeLoc $Phis))))))
   (P "这种希望某个性质对栈的所有元素都成立的使用情形很常见. "
      "因此, 有一个为这种使用情形量身定制的, 不那么一般的栈模块规约是有用的. "
      "我们心目中的规约是"
      (MBL "(9)"
           (Lines (: $exists (&: $isStack (&-> $Val (Ap $list $Val) (@ (&-> $Val $Prop)) $Prop)) $.)
                  (: $forall (&: Φ (&-> $Val $Prop)) $.)
                  (Ind 1 (: (Ht $True (ap $mk_stack $unit) $s (IsStack $s $nil Φ)) $conj))
                  (Ind 1 (: $forall $s $. $forall $xs $.
                            (Ht (&* (IsStack $s $xs Φ) (app Φ $x)) (appl $push $x $s) $v
                                (&conj (&= $v $unit) (IsStack $s (&:: $x $xs) Φ)))
                            $conj))
                  (Ind 1 (: $forall $s $. $forall (&cm $x $xs) $.
                            (Ht (IsStack $s (&:: $x $xs) Φ) (app $pop $s) $v
                                (&conj (&= $v $x) (&* (IsStack $s $xs Φ) (app Φ $x))))))))
      "其思想是, " (IsStack $s $xs Φ) "断言" $s "是一个栈, 其值为" $xs
      ", 并且" $xs "中的所有值" (&in $x $xs) "都满足给定的谓词" Φ
      ". 与规约 (7) 的区别在于, 这里有一个" (Em "所有")
      "元素都必须满足的统一的谓词" Φ
      ", 而不是一个谓词列表, 栈的每个元素对应一个. 我们可以如下从规约 (7) 导出规约 (9).")
   (P "令" (&: $isStack_g (&-> $Val (Ap $list (@ (&-> $Val $Prop))) $Prop))
      "为与一般的栈规约 (7) 相关联的谓词. 我们把"
      (&: $isStack_u (&-> $Val (Ap $list $Val) (@ (&-> $Val $Prop)) $Prop)) "定义为"
      (MB (&equiv (appl $isStack_u $s $xs Φ) (appl $isStack_g $s (app $Phis $xs))))
      "其中列表" $Phis "由列表" $xs "递归地定义为"
      (MB (Tab "right center left"
               (list (app $Phis $nil) $equiv $nil)
               (list (app $Phis (&:: $x $xs)) $equiv
                     (&:: (@ (Lam $y (&conj (&= $x $y) (app Φ $y)))) (app $Phis $xs))))))
   ((Exercise #:id "e-4.38")
    "使用" $isStack_u "导出 (9) 中所述的" $mk_stack ", " $push "和" $pop "的规约.")
   ))
