#lang racket
(provide iris_ln_p1)
(require SMathML "iris_ln_defs.rkt")
(define |$lambda_ref,conc|
  (_ $lambda (Mtext "ref,conc")))
(define $loop (Kw "loop"))
(define (RecP f x e) (split2 $rec:k (&:= (Ap f (par0 x)) e)))
(define $mul (Mo "&lowast;"))
(define $inl (Mi "inl"))
(define $inr (Mi "inr"))
(define $case (Mi "case"))
(define (Case t c1 c2) (appl $case t c1 c2))
(define (Tj . x*) (apply GJd x*))
(define (Bin C) (Rule #f (GJd (&: $P $Prop)) (GJd (&: $Q $Prop)) (GJd (&: (C $P $Q) $Prop))))
(define $tau^^ (&Prime $tau))
(define iris_ln_p1
  (list
   (P "Lars Birkedal, Aleš Bizjak (Aarhus大学). 原文标题为"
      (Q "Lecture Notes on Iris: Higher-Order Concurrent Separation Logic")
      ", 版本日期为2023年8月25日.")
   (P "参与撰写者: Kristoffer Just Andersen (Aarhus大学), Johan Bay (Aarhus大学), "
      "Daniel Gratzer (Carnegie Mellon大学 / Aarhus大学), Dan Frumin (Radboud大学Nijmegen), "
      "Mathias Høier (Aarhus大学), Robbert Krebbers (Aarhus大学 / Delft理工大学), "
      "Marit Edna Ohlenbusch (Aarhus大学), Amin Timany (KU Leuven / Aarhus大学), "
      "Simon Friis Vindum (Aarhus大学), Felix Wiemuth (Aarhus大学), "
      "Jonas Kastberg Hinrichsen (Aarhus大学), Dorian Lesbre (ENS Paris / Aarhus大学).")
   (H2 "翻译术语对照")
   (SimpleTable
    ("英文" "中文")
    ("separation logic" "分离逻辑")
    ("separating conjunction" "分离合取")
    ("magic wand" "魔杖")
    ("entailment" "蕴涵")
    ("points-to predicate" "指向谓词")
    ("Hoare triple" "Hoare三元组")
    ("precondition / postcondition" "前条件 / 后条件")
    ("weakest precondition" "最弱前条件")
    ("frame rule" "框架规则")
    ("footprint" "足迹")
    ("specification" "规约")
    ("later modality" "later模态")
    ("persistently modality / persistent" "持续模态 / 持续的")
    ("invariant" "不变式")
    ("ghost state" "幽灵状态")
    ("resource algebra" "资源代数")
    ("core" "核")
    ("frame-preserving update" "保框更新")
    ("authoritative" "权威")
    ("exclusive" "独占")
    ("fancy update modality" "花式更新模态")
    ("view shift" "视图转移")
    ("mask" "掩码")
    ("timeless" "永恒的")
    ("namespace" "命名空间")
    ("guarded recursion" "守卫递归")
    ("contractive" "压缩的")
    ("thread pool" "线程池")
    ("evaluation context" "求值上下文")
    ("helping" "帮助")
    ("ticket lock" "票锁")
    ("logical relation" "逻辑关系")
    ("contextual refinement" "上下文精化")
    ("base logic" "基础逻辑")
    ("camera" "相机")
    ("unital" "有单位元的")
    ("carrier" "载体")
    ("agreement" "一致")
    ("extension order" "扩张序")
    ("spin lock" "自旋锁")
    ("offer / mailbox" "提议 / 邮箱")
    ("invitation" "邀请")
    ("Landin's knot" "Landin之结")
    ("logically atomic triple" "逻辑原子三元组")
    ("step-indexed" "步索引的")
    ("adequacy" "充分性")
    ("fundamental theorem" "基本定理"))
   (H2 "前言")
   (P "这些讲义旨在介绍Iris. "
      "Iris是一个高阶并发分离逻辑框架, "
      "它在Coq证明助手中实现并经过验证.")
   (P "Iris已有多年的发展历史, 起初是两个团队的联合研究: "
      "一个是Aarhus大学由Lars Birkedal领导的逻辑与语义研究组, "
      "另一个是Max Planck软件系统研究所由Derek Dreyer领导的编程基础研究组. "
      "近来, 其他几个国际研究组也参与了开发, "
      "尤其是TU Delft的Robbert Krebbers研究组.")
   (P "描述Iris程序逻辑框架的主要研究论文包括三篇会议论文 " (Cites 9 7 10)
      ", 以及一篇篇幅更长的期刊论文 " (Cites 8) ". "
      "期刊论文更详细地介绍了该逻辑的语义和最新进展. "
      "这些论文和其他几篇与Iris相关的研究论文都可以在Iris项目网站上找到:")
   (Center (Href "https://iris-project.org" "iris-project.org"))
   (P "在该网站上也可以获取Iris的Coq实现.")
   (P (B "设计选择 ")
      "应该如何介绍Iris这样复杂的逻辑框架, 并不是一个显而易见的问题. "
      "尤其是因为Iris在不止一种意义上是一个" (Em "框架") ": "
      "首先, Iris可以被实例化, "
      "用来对不同编程语言编写的程序进行推理; "
      "其次, Iris有一个" (Em "基础逻辑") ", "
      "可以用来定义各种程序逻辑和关系模型. "
      "下面我们说明这些讲义中的一些设计选择.")
   (P "这些讲义面向没有任何程序逻辑基础的学生. "
      "因此我们从零开始, 并专注于Iris的一个特定实例化, "
      "用来对一个核心的并发高阶命令式编程语言"
      |$lambda_ref,conc| "进行推理. "
      "(正如Martin Hyland曾经说过的 " (Cites 5) ": "
      (Q "一个好的例子胜过一大堆泛泛之谈") ".)")
   (P "我们从Hoare三元组及其证明规则等高层概念讲起. "
      "随着引入的概念逐渐增多, 我们会展示, 例如, 一开始"
      "作为公设给出的证明规则如何从更简单的概念推导出来. "
      "此外, 每个新的逻辑概念都会配有具体的验证示例, "
      "不过这些示例往往是人为构造的. "
      "讲义还包含一些较大的案例研究, "
      "用来说明该逻辑可以用于验证实际的程序. "
      "在此提醒读者: 讲义的开头部分, "
      "大约到" (Ref "sec-4") "为止, 相当形式化和抽象. "
      "请不要因此气馁. 这一部分是必要的, 它用来确定记号, "
      "并解释后面具体程序验证示例中所用推理的基本结构.")
   (P "由于Iris逻辑涉及若干新的逻辑模态和联结词, "
      "我们在给出程序的示例证明时采用了相当详细的风格, "
      "而不是常用的证明概要 (proof outline). "
      "我们希望这能帮助读者理解该逻辑中新颖的部分是如何运作的.")
   (P "我们收录了大量难度不一的练习. "
      "有些练习会引入后文用到的推理原则. "
      "因此, 练习是讲义不可分割的一部分, 不应跳过.")
   (P "在介绍逻辑时, 我们只用直觉性的语义来解释证明规则为何是可靠的. "
      "关于Iris模型的详尽描述, 目前请读者参阅研究论文 " (Cites 8) ". "
      "这样选择有几个原因: 第一, 形式语义并不平凡 "
      "(例如, 它涉及递归domain方程的求解); "
      "第二, 语义实际上是为基础逻辑定义的, "
      "而基础逻辑要到讲义后面才会引入; "
      "第三, 根据我们用这些讲义讲授课程的经验, "
      "学生不需要接触该逻辑的形式语义也能学会使用它.")
   (P "既然Iris有Coq实现, 也许有人会想从一开始就借助Coq实现来讲授Iris. "
      "但我们决定不这样做. 原因是我们的学生缺乏足够的Coq经验, 这种方式并不可行. "
      "而且我们认为, 对大多数读者来说, 这样做需要同时学习的东西太多了. "
      "讲义中确实有一章介绍Coq实现, 并且会讲解使用Coq实现所需的Iris的所有部分. "
      "讲义中的示例都已在Iris的Coq实现中形式化, 可以在Iris项目网站上获取.")
   (P "我们没有试图引用原始研究论文, 也没有加入历史评述. "
      "有关早期工作的参考文献, 请参阅Iris的研究论文.")
   (P (B "致谢 ")
      "我们感谢Aarhus大学程序分析与验证 "
      "(Program Analysis and Verification) "
      "课程的学生对这些讲义早期版本提出的反馈. "
      "我们感谢Ambal Guillaume, Jonas Kastberg Hinrichsen, "
      "Marianna Rapoport和Lily Tsai提出的宝贵意见.")
   (H2. "引论" #:id "sec-1")
   (P "这些讲义的目标是介绍一个强大的逻辑, 名为Iris, "
      "用于证明并发高阶命令式程序的" (Em "部分") "功能正确性 "
      "(partial functional correctness). "
      (Em "部分正确性") "的含义是: "
      "当一个程序被证明满足某个规约时, "
      "这只能保证" (Em "如果程序终止") ", 那么其结果满足所述性质. "
      "如果程序不终止, 规约对其行为不作任何断言, "
      "只保证它不会卡住 (get stuck). "
      "(知道一个无限计算不会卡住也是有用的: "
      "这意味着程序是安全的, 特别是不会出现内存错误, "
      "例如试图读取内存中不存在的位置.)")
   (P "Iris是一个高阶逻辑. 这意味着程序规约可以由任意命题参数化. "
      "这样做的一个主要好处是, 高阶逻辑规约的一般性支持模块化: "
      "库和模块可以一次性地给出规约并证明正确, "
      "而该库的不同客户端(或使用者)可以各自独立地验证, "
      "只需用到它们所使用的库的规约 (" (Em "而不需要库的实现") ").")
   (P "Iris借助所谓的" (Em "幽灵状态") " (ghost state) "
      "和" (Em "不变式") " (invariant) 来支持并发程序的验证. "
      (Em "不变式") "这一机制允许不同的程序线程访问共享资源, "
      "例如读写同一个位置, 前提是它们不会破坏其他线程所依赖的性质, "
      "也就是说, 前提是它们维持不变式. "
      (Em "幽灵状态") "这一机制允许不变式随时间演化. "
      "它让逻辑能够记录一些额外的信息. "
      "这些信息不出现在被验证的程序代码中, "
      "但对于证明程序的正确性却是必不可少的, "
      "例如不同程序变量的值之间的关系.")
   (P "在这些讲义中, 我们逐步介绍Iris: "
      "先给出推理简单顺序程序所需的基本要素, "
      "再不断细化和扩展, 直到该逻辑能够推理"
      "高阶, 并发, 命令式的程序. "
      "之后我们会展示如何把该逻辑简化为一个最小的" (Em "基础逻辑") ", "
      "在其中之前用到的所有规则都可以作为定理推导出来.")
   (P "用来引入和解释逻辑规则的示例通常是最小化的, 也有些刻意构造. "
      "不过讲义也在单独的章节中包含了一些较大的" (Em "案例研究") ", "
      "说明该逻辑同样可以用于验证和推理更大, 更贴近实际的程序. "
      "这些案例研究也更清楚地展示了该逻辑的模块化. "
      "更多案例研究可以在Iris项目主页上找到 {原注: iris-project.org}.")
   (H2. "编程语言" #:id "sec-2")
   (P (Em "程序") "逻辑用于对" (Em "程序") "进行推理, 也就是刻画程序的行为. "
      "逻辑的具体规则取决于编程语言中有哪些构造. "
      "Iris实际上是一个框架, 可以被实例化到多种不同的编程语言, "
      "但为了学习Iris, 最好先在某一种特定的编程语言上积累一些经验. "
      "因此在本章中, 我们确定一门具体的编程语言, 并在整个讲义中使用它. "
      "我们选择的语言记作" |$lambda_ref,conc|
      ", 它是一门无类型的高阶类ML语言, "
      "支持一般引用 (general references) 和并发. "
      "并发通过两个原语来支持: 一个是" (Fork $e)
      ", 用于派生一个新线程来计算" $e
      "; 另一个是比较并设置 (compare and set) 操作"
      $CAS ". " $CAS "是该语言中唯一的同步原语. "
      "其他同步构造, 例如锁, 信号量等, 都可以在该语言中定义. "
      "事实上, 我们会实现两种不同的锁并给出它们的规约. "
      "语言的句法和操作语义如" (Ref "fig-1") "所示.")
   (P (B "句法糖 ")
      "除了给定的构造之外, 我们在编写示例时还会使用一些额外的句法糖. 我们用"
      (Lam $x $e) "表示项" (Rec $f $x $e)
      ", 其中" $f "是某个不在" $e "中出现的新鲜变量. 因此"
      (Lam $x $e) "是一个参数为" $x ", 函数体为" $e
      "的非递归函数. 我们还用" (Let $x $e_1 $e_2)
      "表示项" (Ap (@ (Lam $x $e_2)) $e_1)
      ". 这就是标准的let表达式, "
      "它的操作含义 (见下文的操作语义) 是先把项"
      $e_1 "求值为一个值" $v ", 然后求值"
      (Subst $e_2 $v $x)
      ", 即把" $e_2 "中的变量" $x
      "替换为值" $v "后得到的项. "
      "引用函数定义可能相当冗长, 例如"
      (: $loop $defeq (Seq (Rec $loop $unit $unit) (Ap $loop $unit)))
      ". 因此, 我们经常把最外层的绑定和函数绑定合并, "
      "直接写成"
      (&= (Ap $loop $unit) (Seq $unit (Ap $loop $unit))) ".")
   (P (B "操作语义 ")
      "操作语义由三部分定义: 纯归约, "
      "涉及堆的单步归约, 以及配置之间的一般归约. "
      "一个配置由一个堆和一个线程池组成, "
      "而线程池是从线程标识符 (自然数) 到表达式的映射, "
      "即一个有限的具名线程集合. "
      "注意配置的归约是非确定性的: "
      "我们可以选择在线程池中的任意一个线程上进行归约. "
      "这反映了我们建模的是一种抢占式并发系统. "
      "任何线程都可能在任意时刻被挂起, 转而让其他线程运行. "
      "还要注意, 在线程" $i "中归约" (Fork $e)
      "表达式时, 会创建一个线程标识符为" $j
      ", 初始表达式为" $e "的新线程, 并且" (Fork $e)
      "的求值结果是单位值" $unit
      ". 求值上下文用于规定求值策略, "
      "也就是线程中下一步归约可以发生在哪里. "
      "我们采用传值调用 (call-by-value), 从左到右的求值策略. "
      "从左到右指的是函数应用, 序对, 二元运算, "
      "赋值以及比较并设置" $CAS "的求值顺序. 例如, 序对"
      (tu0 $e_1 $e_2) "的求值方式是先求值" $e_1
      " (" (Em "最左边") "的项), 再求值" $e_2
      ". 最后我们对比较并设置原语" $CAS
      "作一点说明: 在堆" $h "中, 比较并设置"
      (CAS $ell $v $v^)
      (Em "以原子方式") ", 即" (Em "在一个归约步内")
      ", 查找" $ell "在" $h "中的值, 将其与"
      $v "比较, 如果等于" $v ", 就把"
      (app $h $ell) "更新为" $v^
      ". (在真实机器上, " $CAS
      "只能用来比较能放进一个机器字的值, 例如指针和整数 -- "
      "为简单起见, 我们在这里不形式化这一限制; "
      "关于如何形式化, 可参见 " (Cites 18) " 中的一个例子.)")
   (P "我们来演示一个简单并发程序的执行过程. "
      "该程序分配一个初始值为" $0
      "的新位置, 并创建一个新线程, "
      "该线程把这个位置更新为" $3
      "后终止. 主线程 (即原始线程) 一直等待, "
      "直到该位置的值不再是" $0
      ", 此时它读取该位置并将其加" $1
      ". 程序如下:"
      (MB (Prog (split2 $let:k (&:= $x (Alloc $0)) $in:k)
                (split2 $let:k (&:= $y (Fork (CAS $x $0 $3))) $in:k)
                (Ap (@ (split2 $rec:k (&:= $f (If (&= (Deref $x) $0) (Ap $f $unit)
                                                   (Store $x (&+ (Deref $x) $1))))))
                    $unit)))
      "我们称它为" $e ".")
   ((Exercise #:id "e-2.1")
    "给出该程序的至少两种不同的执行过程.")
   ((Figure* #:id "fig-1")
    |$lambda_ref,conc| "的句法与操作语义."
    (P (B "句法"))
    (MB (Tab #:attr* '((columnspacing "1.5em 0.5em 0.5em")) "left right center left"
             (list "" (&cm $x $y $f) $in $Var)
             (list "" $ell $in $Loc)
             (list "" $n $in $ZZ)
             (list "" $odot $::= (&\| $+ $- $mul $= $< $..c))
             (list $Val $v $::= (&\| $unit $true:k $false:k $n $ell (tu0 $v $v)
                                     (Inj1 $v) (Inj2 $v) (RecP $f $x $e)))
             (list $Expr $e $::= (&\| $x $n (&odot $e $e) $unit $true:k $false:k
                                      (If $e $e $e) $ell))
             (list "" "" $\| (&\| (tu0 $e $e) (Proj $1 $e) (Proj $2 $e) (Inj1 $e) (Inj2 $e)
                                  (Match $e $x $e $y $e)))
             (list "" "" $\| (&\| (RecP $f $x $e) (Ap $e $e)))
             (list "" "" $\| (&\| (Alloc $e) (Deref $e) (Store $e $e) (CAS $e $e $e) (Fork $e)))
             (list $ECtx $E $::= (&\| $hole (&odot $E $e) (&odot $v $E) (If $E $e $e)
                                      (tu0 $E $e) (tu0 $v $E) (Proj $1 $E) (Proj $2 $E)
                                      (Inj1 $E) (Inj2 $E)))
             (list "" "" $\| (&\| (Match $E $x $e $y $e) (Ap $E $e) (Ap $v $E)
                                  (Alloc $E) (Deref $E) (Store $E $e) (Store $v $E)))
             (list "" "" $\| (&\| (CAS $E $e $e^) (CAS $v $E $e) (CAS $v $v^ $E)))
             (list $Heap $h $in (&fin $Loc $Val))
             (list $TPool $E:script $in (&fin $NN $Expr))
             (list $Config $varsigma $::= (tu0 $h $E:script))))
    (P (B "纯归约"))
    (MB (Tab #:attr* '((columnspacing "1em 4em")) "right left left"
             (list (&~>pure (&odot $v $v^) (&Prime $v)) "" (Txt "若" (&= (&Prime $v) (&odot $v $v^))))
             (list (&~>pure (If $true:k $e_1 $e_2) $e_1) "" "")
             (list (&~>pure (If $false:k $e_1 $e_2) $e_2) "" "")
             (list (&~>pure (Proj $i (tu0 $v_1 $v_2)) $v_i) "" "")
             (list (&~>pure (Match (Ap $inj_i $v) $x_1 $e_1 $x_2 $e_2) (Subst $e_i $v $x_i)) "" "")
             (list (&~>pure (Ap (@ (Rec $f $x $e)) $v)
                            (Subst $e (@ (Rec $f $x $e)) $f $v $x)) "" "")))
    (P (B "单线程单步归约"))
    (MB (Tab #:attr* '((columnspacing "0.5em 4em")) "right left left"
             (list (tu0 $h $e) (: $~> (tu0 $h $e^)) (Txt "若" (&~>pure $e $e^)))
             (list (tu0 $h (Alloc $v)) (: $~> (tu0 (Upd $h $ell $v) $ell)) (Txt "若" (&!in $ell (Dom $h))))
             (list (tu0 $h (Deref $ell)) (: $~> (tu0 $h (app $h $ell))) (Txt "若" (&in $ell (Dom $h))))
             (list (tu0 $h (Store $ell $v)) (: $~> (tu0 (Upd $h $ell $v) $unit)) (Txt "若" (&in $ell (Dom $h))))
             (list (tu0 $h (CAS $ell $v_1 $v_2)) (: $~> (tu0 (Upd $h $ell $v_2) $true:k)) (Txt "若" (&= (app $h $ell) $v_1)))
             (list (tu0 $h (CAS $ell $v_1 $v_2)) (: $~> (tu0 $h $false:k)) (Txt "若" (&!= (app $h $ell) $v_1)))))
    (P (B "配置归约"))
    (MB (split16
         (Rule #f (&~> (tu0 $h $e) (tu0 $h^ $e^))
               (&-> (tu0 $h (Upd $E:script $i (Plug $E $e)))
                    (tu0 $h^ (Upd $E:script $i (Plug $E $e^)))))
         (Rule #f (&!in $j (&union (Dom $E:script) (setE $i)))
               (&-> (tu0 $h (Upd $E:script $i (Plug $E (Fork $e))))
                    (tu0 $h (Upd $E:script $i (Plug $E $unit) $j $e)))))))
   (H2. "资源的逻辑" #:id "sec-3")
   (P "Iris是一个高阶逻辑. 逻辑是用来陈述和证明" (Q "东西")
      "的性质的. 例如, 一个自然数就是这样一个" (Q "东西")
      ", 一个自然数的列表, 一个编程语言的值等等也是. "
      "这些东西需要用某种语言写下来. "
      "就Iris而言, " (Q "东西")
      "的底层语言是带有若干基本常量的" (Em "简单类型论")
      ". 这些基本常量由" (Em "签名") $S:script "给出.")
   (P "注意这种" (Q "东西") "的语言不同于" (Ref "sec-2") "引入的" (Em "编程语言")
      ". 事实上, 编程语言的项正是我们要推理的" (Q "东西")
      "之一. 遗憾的是, 两者的记号往往非常相似, "
      "例如Iris项的语言和编程语言都有lambda抽象, 序对和和. "
      "我们希望读者能逐渐习惯这种区分.")
   (P "我们将逐步引入Iris的各个概念, "
      "先从一个对顺序语言有用的最小分离逻辑开始.")
   (P (B "句法. ")
      "Iris的句法由一个签名" $S:script "和一个可数无限的变量集合"
      $Var "构建而成 (元变量" (&cm $x $y $z)
      "遍历变量). 具体来说, 签名包含一个函数符号的列表"
      $F:script "以及它们的元数 (arity), 即它们的类型. 对于函数符号"
      $F ", 我们写"
      (&in (&: $F (&-> (&cm $tau_1 $..h $tau_n) (_ $tau (&+ $n $1)))) $F:script)
      "表示它可以应用于类型为" (&cm $tau_1 $..h $tau_n)
      "的项构成的元组, 并且结果的类型为" (_ $tau (&+ $n $1))
      ". 函数符号的一个例子是整数加法. 它的元数是"
      (&-> (&cm $ZZ $ZZ) $ZZ) ", 其中" $ZZ "是整数的类型.")
   (P "Iris的类型由下面的文法构建, 其中" $T
      "代表我们以后会添加的额外基类型, "
      $Val "和" $Expr "分别是语言中值和表达式的类型, 而"
      $Prop "是Iris命题的类型."
      (MB (&::= $tau
                (&\| $T $ZZ $Val $Expr $Prop
                     $unitType (&+ $tau $tau)
                     (&c* $tau $tau)
                     (&-> $tau $tau))))
      "相应的Iris项定义如下. "
      "以后引入Iris的新概念时, 项会得到扩展, "
      "而一些我们现在视为原语的项, 到时会被证明是可以定义出来的概念."
      (MB (Tab "right center left"
               (list (&cm $t $P) $::= (&\| $x $n $v $e (appl $F $t_1 $..h $t_n) $))
               (list "" "" (&\| $unit (tu0 $t $t) (Ap $pi_i $t)
                                (: $lambda (&: $x $tau) $. $t) (app $t $t) $))
               (list "" "" (&\| (Ap $inl $t) (Ap $inr $t)
                                (Case $t (Bind $x $t) (Bind $y $t)) $))
               (list "" "" (&\| $False $True (&=_tau $t $t)
                                (&=> $P $P) (&conj $P $P)
                                (&disj $P $P) (&* $P $P)
                                (&wand $P $P) $))
               (list "" "" (&\| (: $exists (&: $x $tau) $. $P)
                                (: $forall (&: $x $tau) $. $P) $))
               (list "" "" (&\| (Pers $P) (Later $P) $))
               (list "" "" (&\| (Ht0 $P $t $P) $))
               (list "" "" (&\|-> $t $t))))
      "其中" $x "是变量, " $n "是整数, " $v "和" $e
      "遍历语言的值和表达式 (即它们分别是类型"
      $Val "和" $Expr "的原始项), 而"
      $F "遍历签名" $S:script "中的函数符号.")
   (P "项" $unit "是单位类型" $unitType
      "唯一的项, " (tu0 $t $t) "是序对, " (Ap $pi_i $t)
      "是投影, " (: $lambda (&: $x $tau) $. $t)
      "是lambda抽象, 而" (app $t $t)
      "表示函数应用. 接下来是和类型的引入形式 ("
      $inl "和" $inr ") 以及相应的消去形式"
      $case ".")
   (P "其余的项是逻辑构造. "
      "它们大多是标准的命题联结词. "
      "额外的构造是分离合取 " (@ $*) " 和魔杖 " (@ $wand)
      ", 它们将在" (Ref "sec-3") "中解释. 然后是later模态"
      (Later $P) ", 在" (Ref "sec-6") "中解释, 以及持续模态"
      (Pers $P) ", 在" (Ref "sec-7") "中解释. "
      "最后是Hoare三元组" (Ht0 $P $t $P)
      "和指向谓词" (&\|-> $t $t)
      ", 它们在" (Ref "sec-4") "中解释.")
   (P "项语言的定型规则如" (Ref "fig-2") "所示. 判断的形式为"
      (: Γ (_ $vdash $S:script) (&: $t $tau))
      ", 它表示在给定签名" $S:script
      "的情况下, 项" $t "在上下文" Γ "中具有类型" $tau
      ". 变量上下文" Γ "为逻辑的变量指派类型. "
      "它是由变量" $x "和类型" $tau
      "组成的序对的列表, 其中所有变量都互不相同. "
      "我们按通常的方式书写上下文, 例如"
      (&cm (&: $x_1 $tau_1) (&: $x_2 $tau_2))
      "是一个上下文.")
   ((Figure* #:id "fig-2")
    "逻辑项的定型规则."
    (P (Em "基本逻辑的良类型项") " "
       (Box (: Γ (_ $vdash $S:script) (&: $t $tau))))
    (MB (Rules
         (list (Rule #f (Jd (&: $x $tau) (&: $x $tau)))
               (Rule #f (GJd (&: $t $tau)) (GJd (&: $x $tau^) (&: $t $tau)))
               (Rule #f (GJd (&: $x $tau^) (&: $y $tau^) (&: $t $tau))
                     (GJd (&: $x $tau^) (&: (Subst $t $x $y) $tau)))
               (Rule #f (Jd Γ_1 (&: $x $tau^) (&: $y $tau^^) Γ_2 (&: $t $tau))
                     (Jd Γ_1 (&: $x $tau^^) (&: $y $tau^) Γ_2
                         (&: (Subst $t $y $x $x $y) $tau))))))
    (MB (Rules
         (list (Rule #f (GJd (&: $t_1 $tau_1)) $..c (GJd (&: $t_n $tau_n))
                     (&in (&: $F (&-> (&cm $tau_1 $..h $tau_n) (_ $tau (&+ $n $1)))) $F:script)
                     (GJd (&: (appl $F $t_1 $..h $t_n) (_ $tau (&+ $n $1)))))
               (Rule #f (&in $v $Val) (GJd (&: $v $Val)))
               (Rule #f (&in $e $Expr) (GJd (&: $e $Expr))))
         (list (Rule #f (GJd (&: $unit $unitType)))
               (Rule #f (GJd (&: $t $tau_1)) (GJd (&: $u $tau_2))
                     (GJd (&: (tu0 $t $u) (&c* $tau_1 $tau_2))))
               (Rule #f (GJd (&: $t (&c* $tau_1 $tau_2))) (&in $i (setE $1 $2))
                     (GJd (&: (Ap $pi_i $t) $tau_i)))
               (Rule #f (GJd (&: $x $tau) (&: $t $tau^))
                     (GJd (&: (Lam $x $t) (&-> $tau $tau^)))))
         (list (Rule #f (GJd (&: $t (&-> $tau $tau^))) (GJd (&: $u $tau))
                     (GJd (&: (app $t $u) $tau^)))
               "" "" "")))
    (MB (Rules
         (list (Rule #f (GJd (&: $False $Prop)))
               (Rule #f (GJd (&: $True $Prop)))
               (Rule #f (GJd (&: $t $tau)) (GJd (&: $u $tau))
                     (GJd (&: (&=_tau $t $u) $Prop)))
               (Bin &=>))
         (list (Bin &conj) (Bin &disj) (Bin &*) "")
         (list (Bin &wand)
               (Rule #f (GJd (&: $x $tau) (&: $P $Prop))
                     (GJd (&: (: $exists (&: $x $tau) $. $P) $Prop)))
               (Rule #f (GJd (&: $x $tau) (&: $P $Prop))
                     (GJd (&: (: $forall (&: $x $tau) $. $P) $Prop)))
               "")))
    (P "{译注: 原文函数应用规则的第二个前提写作" (&: $u $tau)
       ", 漏掉了" (: Γ $vdash) ".}"))
   (H3* "命题与蕴涵" #:id "sec-3.1")
   (P "逻辑的蕴涵规则具有形式"
      (MB (Ent Γ $P $Q))
      "和通常一样, 它直觉上表示" $Q "可以从假设" $P "证明. 这里"
      $P "和" $Q "应当是良类型的命题, 即"
      (GJd (&: $P $Prop)) "且" (GJd (&: $Q $Prop)) ".")
   (P "陈述逻辑规则时, 如果上下文" Γ
      "从规则的前提到结论都没有改变, 我们就把它省略. "
      "而且, 如果有多个前提, 我们约定省略掉的上下文" Γ
      "在它们之中都是一样的. 这些规则见" (Ref "fig-3")
      ". 第一组规则是直觉主义"
      " {原注: 直觉主义指的是我们" (Em "不")
      "假定排中律" (&vdash $True (&disj $P (: $neg $P)))
      ". 这条定律与我们后面引入的逻辑的某些特性不相容.} "
      "高阶逻辑的标准蕴涵规则. 此外, 还有新的逻辑联结词"
      $* "和" $wand "的规则. 我们在下面解释这些新规则.")
   (P "在" (Ref "fig-4")
      "中, 我们列出了一些额外的规则, 它们说明不同的联结词如何相互作用. "
      "这些规则都是可导出的.")
   (P (B "术语 ")
      "关于术语说一句. 我们一般用" (Q "命题") "称呼类型为"
      $Prop "的项, 用" (Q "谓词") "称呼类型为" (&-> $tau $Prop)
      "的项, 其中" $tau "是类型. 不过这种区分并不那么分明, 因为如果"
      (&: $P (&-> $tau $Prop)) "是谓词而" (&: $x $tau) ", 那么"
      (Ap $P $x) "就是一个命题. 此外, 命题可以看作零元谓词, "
      "即类型" $unitType "上的谓词. 因此何时用哪个术语, "
      "很大程度上只是约定, 并不重要.")
   (P (B "Iris命题的直觉 ")
      "直觉上, 一个Iris命题描述一个资源的集合. "
      "资源的一个典型例子是堆片段. "
      "到目前为止, 我们还没有引入任何用来谈论资源的原语. "
      "其中一个原语是" (Q "指向") "谓词" (&\|-> $x $v)
      ", 我们将在" (Ref "sec-4") "中结合Hoare三元组大量使用它. "
      "现在只需这样理解" (&\|-> $x $v) ": 它描述所有把位置" $x
      "映射到值" $v "的堆片段的集合 (特别地, 位置" $x
      "需要存在于堆中).")
   (P "此外, Iris命题还有另一种读法, 另一种直觉. 命题"
      (Em "断言对资源的所有权") ". 例如, " (&\|-> $x $v)
      "断言我们对包含位置" $x "的那部分堆拥有唯一的权限, 即"
      "独占的所有权. 这意味着我们可以自由地读取和修改存储在" $x
      "中的值. 这一直觉将在Hoare三元组的部分变得更清楚, "
      "而当程序包含多个线程时, 命题的所有权读法会变得格外有用.")
   (P "按照这种直觉, 命题" (&* $P $Q)
      "描述的是这样一些资源的集合: 它们可以拆分成两个不相交的部分, "
      "一部分由" $P "描述, 另一部分由" $Q "描述.")
   (P "例如, " (&* (&\|-> $x $u) (&\|-> $y $v))
      "描述的是这样一些堆的集合: 它们有两个" (Em "不相交")
      "的位置" $x "和" $y ", 前者存储" $u ", 后者存储" $v ".")
   (P "命题" (&wand $P $Q) "描述的是满足下列条件的资源" $r
      ": 如果把" $r "与一个由" $P "描述的不相交的资源" $r^
      "结合起来, 就得到一个由" $Q "描述的资源. 例如, 命题"
      (MB (&wand (&\|-> $x $u) (@ (&* (&\|-> $x $u) (&\|-> $y $v)))))
      "描述的是把" $y "映射到" $v "的那些堆片段, "
      "因为当我们把它与一个把" $x "映射到" $u
      "的堆片段结合起来时, 就得到一个把" $x "映射到" $u
      "且把" $y "映射到" $v "的堆片段.")
   (P "在接下来的一章中, 把资源看作堆片段就足够了. "
      "之后我们会看到复杂得多的资源概念, "
      "以及比简单的指向谓词所刻画的要精细得多的所有权概念, "
      "包括共享的所有权. 当" $r "是由" $P
      "描述的资源时, 我们也说" $r (Em "满足") $P ", 或者" $r
      (Em "在") $P (Em "中") ".")
   (P (B "蕴涵关系 ")
      "蕴涵规则常常用一个公式序列加上若干结构规则来呈现, "
      "这些结构规则操纵这样的假设序列. "
      "而在这里, 蕴涵规则的假设只由单个公式构成, "
      "结构规则则由对蕴涵的传递性, "
      "以及合取与分离合取的性质 (例如结合律, 交换律和弱化) "
      "的适当使用来代替. 我们之所以选择这种单假设的呈现方式, "
      "是因为否则就需要两种扩展公式序列的方式, "
      "一种对应于普通合取, 另一种对应于分离合取. 蕴涵"
      (&vdash $P $Q) "的直觉读法是: 对于所有资源" $r
      ", 如果" $r "在" $P "中, 那么" $r "也在" $Q "中.")
   (H3* "分离合取与魔杖的规则" #:id "sec-3.2")
   (P "现在我们基于命题的资源读法, 解释分离合取与魔杖的逻辑蕴涵. "
      "首先回忆一下, 我们把命题" (&* $P $Q)
      "读作包含这样一些资源" $r ": 它们可以拆分成两个资源"
      $r_1 "和" $r_2 ", 其中" $r_1 "满足" $P "而" $r_2 "满足" $Q
      ". 拆分一个资源是什么意思, 取决于具体的资源概念. "
      "例如, 如果资源是堆片段, 那么拆分就意味着拆分堆: "
      "一些位置分到一个子堆, 其余的分到另一个子堆.")
   (P (B "弱化 ") "规则"
      (MB (Rule "&#8270;-weak" (&vdash (&* $P_1 $P_2) $P_1)))
      "说明我们可以忘掉资源. 这使得Iris成为一个"
      (Em "仿射") "分离逻辑"
      " {原注: 有时也称为直觉主义分离逻辑, "
      "但这个术语有歧义, 因为它也可以指没有排中律或其他经典公理.}"
      ". 在命题的资源读法下, 这条规则限制了哪些集合可以作为资源的集合.")
   (P "例如, 如果资源是堆, 那么指向谓词" (&\|-> $x $v)
      "包含的是那些把" $x "映射到" $v
      "的堆, 但其他位置也可以包含值. 于是, 例如规则"
      (MB (&vdash (&* (&\|-> $x $u) (&\|-> $y $v)) (&\|-> $x $u)))
      "就是显然的: 左边是把位置" $x "映射到" $u "且把位置"
      $y "映射到" $v "的堆. 任何这样的堆特别地都把" $x "映射到"
      $u ", 因此属于右边描述的资源集合.")
   (P "结合律和交换律规则"
      (MB (split16
           (Rule "&#8270;-assoc"
                 (&dashvdash (&* $P_1 (@ (&* $P_2 $P_3))) (&* (@ (&* $P_1 $P_2)) $P_3)))
           (Rule "&#8270;-comm" (&dashvdash (&* $P_1 $P_2) (&* $P_2 $P_1)))))
      "是基本的结构规则. 符号" $dashvdash
      "用来表示规则可以双向使用 (这样我们就不必为结合律写两条单独的规则). "
      "上面这些规则之所以成立, 是因为" (Q "分离")
      "是一个满足交换律和结合律的操作.")
   (P (B "分离合取的引入 ") "引入规则"
      (MB (Rule "&#8270;I" (&vdash $P_1 $Q_1) (&vdash $P_2 $Q_2)
                (&vdash (&* $P_1 $P_2) (&* $Q_1 $Q_2))))
      "说明: 为了证明分离合取" (&* $Q_1 $Q_2)
      ", 我们也需要拆分假设, 并决定用哪些来证明" $Q_1
      ", 用哪些来证明" $Q_2 ". 与普通合取的引入规则 ("
      (: $conj (Mtext "I")) ") 相比, 这种对假设的拆分限制了" $*
      "的基本结构性质. 例如, " (&vdash $P (&* $P $P))
      "一般是不可证明的. 然而, 这种" (Q "限制")
      "使我们能够结合原始的资源断言陈述更多的性质. "
      "例如, 如果资源是堆, 那么指向谓词有如下的基本性质"
      (MB (&vdash (&* (&\|-> $x $v) (&\|-> $x $u)) $False) ".")
      "注意, 如果我们在上面的公理中使用普通合取, 就能够对所有"
      $x "和" $v "推出" (: $neg (@ (&\|-> $x $v)))
      ", 使得指向谓词毫无用处.")
   (P (B "魔杖的引入与消去")
      (MB (split16
           (Rule "&minus;&#8270;I" (&vdash (&* $R $P) $Q) (&vdash $R (&wand $P $Q)))
           (Rule "&minus;&#8270;E" (&vdash $R_1 (&wand $P $Q)) (&vdash $R_2 $P)
                 (&vdash (&* $R_1 $R_2) $Q))))
      "魔杖" (&wand $P $Q) "类似于" $Q "中的资源与" $P
      "中的资源之差: 它是所有这样的资源的集合, "
      "这些资源与" $P "中的任意资源结合后都在" $Q
      "中. 有了这种直觉, 引入规则在直觉上应当是显然的.")
   (P "消去规则类似于蕴涵的消去规则 ("
      (: $=> (Mtext "E")) "), 只是我们需要拆分假设, "
      "并决定用哪些来证明魔杖, 用哪些来证明魔杖的前提.")
   (P (B "一条可导出规则的推导示例 ")
      "我们在这里给出一条可导出规则的推导, "
      "以说明分离合取和魔杖的规则如何使用, 以及这些联结词如何相互作用. "
      "其余的留给读者作为练习.")
   ((Example #:id "e-3.1")
    "我们证明"
    (MB (Rule "&#8270;-&or;-comm"
              (&dashvdash (&* $P (@ (&disj $Q $R))) (&disj (&* $P $Q) (&* $P $R)))))
    "从右到左的方向是直接的, 因为由" $* "的单调性和"
    $disj "引入, 我们有" (&vdash (&* $P $Q) (&* $P (@ (&disj $Q $R))))
    "以及" (&vdash (&* $P $R) (&* $P (@ (&disj $Q $R)))) "."
    (P "从左到右的方向依赖于魔杖的存在"
      " {原注: 事实上, 对熟悉伴随函子的人来说, "
      "这是" (Q "左伴随保持余极限") "这一一般范畴论事实的推论.}"
      ".")
   (P "考虑下面的证明树 (其中我们省略了结构规则的使用, 例如" $*
      "的交换律)"
      (MB (Rule #f
                (Rule #f
                      (Rule #f
                            (Rule #f (&vdash (&* $P $Q) (&* $P $Q)))
                            (&vdash (&* $P $Q) (&disj (&* $P $Q) (&* $P $R))))
                      (&vdash $Q (&wand $P (@ (&disj (&* $P $Q) (&* $P $R))))))
                (Rule #f
                      (Rule #f
                            (Rule #f (&vdash (&* $P $R) (&* $P $R)))
                            (&vdash (&* $P $R) (&disj (&* $P $Q) (&* $P $R))))
                      (&vdash $R (&wand $P (@ (&disj (&* $P $Q) (&* $P $R))))))
                (Rule #f
                      (&vdash (&disj $Q $R) (&wand $P (@ (&disj (&* $P $Q) (&* $P $R)))))
                      (&vdash (&* $P (@ (&disj $Q $R))) (&disj (&* $P $Q) (&* $P $R)))))
          "."))
    (P "注意我们实质性地用到了下面两条规则"
      (MB (split16
           (Rule "&minus;&#8270;I" (&vdash (&* $R $P) $Q) (&vdash $R (&wand $P $Q)))
           (Rule "&minus;&#8270;E&prime;" (&vdash $P (&wand $Q $R)) (&vdash (&* $P $Q) $R))))
      "第一条是" $wand "的引入规则, 第二条很容易导出. 我们利用" $wand
      "把上下文的一部分" (Q "移动") "到结论中. "
      "这使我们能够使用析取的消去规则."))
   (P "其他规则可以用类似的方式导出.")
   ((Exercise #:id "e-3.2")
    "仿照上面的例子, 导出下面两条规则:"
    (MB (split16
         (Rule "&#8270;-&exist;-comm" (&!in $x (FV $P))
               (&dashvdash (&* $P (∃ $x Φ)) (∃ $x (&* $P Φ))))
         (Rule "&and;-&exist;-comm" (&!in $x (FV $P))
               (&dashvdash (&conj $P (∃ $x Φ)) (∃ $x (&conj $P Φ)))))))
   ((Figure* #:id "fig-3")
    "逻辑蕴涵."
    (P (B "我们有关于投影, " $lambda "和" $mu "的通常的" $eta "和" $beta "律."))
    (MB (Rules
         (list (Rule (RLabel "unit-" $eta) (GJd (&: $t $unitType)) (GJd (&equiv $t $unit)))
               (Rule (RLabel $lambda "&minus;" $beta)
                     (GJd (&equiv (app (@ (: $lambda (&: $x $tau) $. $e_1)) $e_2)
                                  (Subst $e_1 $e_2 $x))))
               (Rule (RLabel $lambda "&minus;" $eta)
                     (Txt $x "不在" $e "中自由出现")
                     (GJd (&: $e (&-> $tau_1 $tau_2)))
                     (GJd (&equiv (@ (Lam $x (app $e $x))) $e))))
         (list (Rule (RLabel $pi "&minus;" $beta)
                     (GJd (&equiv (ap $pi_i (tu0 $e_1 $e_2)) $e_i)))
               (Rule (RLabel $pi "&minus;" $eta)
                     (GJd (&: $e (&c* $tau_1 $tau_2)))
                     (GJd (&equiv $e (tu0 (Ap $pi_1 $e) (Ap $pi_2 $e)))))
               (Rule (RLabel "inl-" $beta)
                     (GJd (&equiv (Case (Ap $inl $e) (Bind $x $e_1) (Bind $y $e_2))
                                  (Subst $e_1 $e $x)))))
         (list (Rule (RLabel "inr-" $beta)
                     (GJd (&equiv (Case (Ap $inr $e) (Bind $x $e_1) (Bind $y $e_2))
                                  (Subst $e_2 $e $y))))
               (Rule (RLabel "case-" $eta)
                     (GJd (&: $e (&+ $tau $sigma)))
                     (GJd (&: $z (&+ $tau $sigma)) (&: $e_1 $rho))
                     (GJd (&equiv (Case $e (Bind $x (Subst $e_1 (Ap $inl $x) $z))
                                        (Bind $y (Subst $e_1 (Ap $inr $y) $z)))
                                  (Subst $e_1 $e $z))))
               "")))
    (P (B "带等词的直觉主义高阶逻辑的定律.") " 标准规则.")
    (MB (Rules
         (list (Rule "W-T" (Ent Γ $P $Q) (Ent (&cm Γ (&: $x $tau)) $P $Q))
               (Rule "E-T" (Ent (&cm Γ (&: $x $tau) (&: $y $sigma)) $P $Q)
                     (Ent (&cm Γ (&: $y $sigma) (&: $x $tau)) $P $Q))
               (Rule "C-T" (Ent (&cm Γ (&: $x $tau) (&: $y $sigma)) $P $Q)
                     (Ent (&cm Γ (&: $x $tau)) (Subst $P $x $y) (Subst $Q $x $y)))
               (Rule "Subst" (: Γ $\| (&: $M $tau)) (Ent (&cm Γ (&: $x $tau)) $P $Q)
                     (Ent Γ (Subst $P $M $x) (Subst $Q $M $x))))
         (list (Rule "Asm" (&vdash $P $P))
               (Rule "Trans" (&vdash $P $Q) (&vdash $Q $R) (&vdash $P $R))
               (Rule "Eq" (GJd (&: $x $tau) (&: $Q $Prop))
                     (Ent Γ $P (Subst $Q $t $x)) (Ent Γ $P (&=_tau $t $t^))
                     (Ent Γ $P (Subst $Q $t^ $x)))
               (Rule "Eq-Refl" (&vdash $P (&=_tau $t $t))))
         (list (Rule "Eq-Symm" (&vdash $P (&=_tau $t $u)) (&vdash $P (&=_tau $u $t)))
               (Rule "Eq-Trans" (&vdash $P (&=_tau $t_1 $t_2)) (&vdash $P (&=_tau $t_2 $t_3))
                     (&vdash $P (&=_tau $t_1 $t_3)))
               (Rule "&perp;E" (&vdash $Q $False) (&vdash $Q $P))
               (Rule "&top;I" (&vdash $Q $True)))
         (list (Rule "&and;I" (&vdash $R $P) (&vdash $R $Q) (&vdash $R (&conj $P $Q)))
               (Rule "&and;EL" (&vdash $R (&conj $P $Q)) (&vdash $R $P))
               (Rule "&and;ER" (&vdash $R (&conj $P $Q)) (&vdash $R $Q))
               (Rule "&or;IL" (&vdash $R $P) (&vdash $R (&disj $P $Q))))
         (list (Rule "&or;IR" (&vdash $R $Q) (&vdash $R (&disj $P $Q)))
               (Rule "&or;E" (&vdash $S (&disj $P $Q)) (&vdash (&conj $S $P) $R)
                     (&vdash (&conj $S $Q) $R) (&vdash $S $R))
               (Rule "&rArr;I" (&vdash (&conj $R $P) $Q) (&vdash $R (&=> $P $Q)))
               (Rule "&rArr;E" (&vdash $R (&=> $P $Q)) (&vdash $R $P) (&vdash $R $Q)))
         (list (Rule "&forall;I" (Ent (&cm Γ (&: $x $tau)) $Q $P)
                     (Ent Γ $Q (: $forall (&: $x $tau) $. $P)))
               (Rule "&forall;E" (Ent Γ $Q (: $forall (&: $x $tau) $. $P)) (GJd (&: $t $tau))
                     (Ent Γ $Q (Subst $P $t $x)))
               (Rule "&exist;I" (Ent Γ $Q (Subst $P $t $x)) (GJd (&: $t $tau))
                     (Ent Γ $Q (: $exists (&: $x $tau) $. $P)))
               (Rule "&exist;E" (Ent Γ $R (: $exists (&: $x $tau) $. $P))
                     (Ent (&cm Γ (&: $x $tau)) (&conj $R $P) $Q)
                     (Ent Γ $R $Q)))))
    (P (B "(仿射)聚束蕴涵的定律."))
    (MB (Rules
         (list (Rule "&#8270;-weak" (&vdash (&* $P_1 $P_2) $P_1))
               (Rule "&#8270;-assoc"
                     (&dashvdash (&* $P_1 (@ (&* $P_2 $P_3))) (&* (@ (&* $P_1 $P_2)) $P_3)))
               (Rule "&#8270;-comm" (&dashvdash (&* $P_1 $P_2) (&* $P_2 $P_1))))
         (list (Rule "&#8270;I" (&vdash $P_1 $Q_1) (&vdash $P_2 $Q_2)
                     (&vdash (&* $P_1 $P_2) (&* $Q_1 $Q_2)))
               (Rule "&minus;&#8270;I" (&vdash (&* $R $P) $Q) (&vdash $R (&wand $P $Q)))
               (Rule "&minus;&#8270;E" (&vdash $R_1 (&wand $P $Q)) (&vdash $R_2 $P)
                     (&vdash (&* $R_1 $R_2) $Q))))))
   ((Figure* #:id "fig-4")
    "关于联结词相互作用的可导出规则."
    (MB (Rules
         (list (Rule "&minus;&#8270;E&prime;" (&vdash $P (&wand $Q $R)) (&vdash (&* $P $Q) $R))
               (Rule "&#8270;-&or;-comm"
                     (&dashvdash (&* $P (@ (&disj $Q $R))) (&disj (&* $P $Q) (&* $P $R)))))
         (list (Rule "&#8270;-&exist;-comm" (&!in $x (FV $P))
                     (&dashvdash (&* $P (∃ $x Φ)) (∃ $x (&* $P Φ))))
               (Rule "&and;-&exist;-comm" (&!in $x (FV $P))
                     (&dashvdash (&conj $P (∃ $x Φ)) (∃ $x (&conj $P Φ))))))))
   (H3* "Iris中的基本数学构造" #:id "sec-3.3")
   (P "对程序进行推理, 需要把带效应的行为翻译成数学规约, "
      "例如操纵链表的程序会用数学序列上的运算来给出规约. "
      "因此我们需要在逻辑中定义这样的数学对象并对其进行推理. "
      "就这些讲义而言, 我们假定可以像在普通数学中那样定义这些对象并对其进行推理. "
      "这是有根据的, 因为众所周知, 在一个带有自然数类型以及相应的"
      "适当归纳与递归原理的高阶逻辑中, 大多数数学概念, "
      "例如列表, 树, 整数, 算术, 有理数, 实数和复数, 都是可定义的. "
      "具体的编码超出了这些讲义的范围, 因此我们略去.")
   ))
