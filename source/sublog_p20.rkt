#lang racket
(provide sublog_p20)
(require "sublog_defs.rkt")
(use-rules! state structural linear)
(define (Foot url) (Fn (Href url url)))
(define (Gram . row*)
  (MB+ (apply STab #:attr* '((columnspacing "1em 0.3em 0.3em")) "left left center left" row*)))
(define sublog_p20
  (list
   (Ch "20" "逻辑框架")
   (Meta "Frank Pfenning" "2023年11月28日")
   (Sec "20.1" "引论")
   (P "一个" (Em "逻辑框架") "由一种用于定义逻辑和其他演绎系统的" (Em "形式元语言") "以及一套" (Em "表示方法论")
      "构成. 逻辑框架的开创性工作是LF " (Cp "harper87" "harper93") ", 其全规模的实现见于Twelf系统 "
      (Cp "pfenning99") ", 可从" (Href "http://www.twelf.org" "www.twelf.org")
      "获得. 逻辑框架提炼了用来定义逻辑和其他演绎系统 (例如编程语言的静态语义和动态语义) 的那些概念性想法的精髓. "
      "它们有别于一般的类型论及其在诸如Agda " (Foot "https://wiki.portal.chalmers.se/agda/pmwiki.php")
      " 和Coq " (Foot "https://coq.inria.fr/")
      " 这样的系统中的实现, 因为它们是为演绎系统这一特定领域, 而不是为一般的 (构造性或经典的) 数学而设计的.")
   (P "LF自身是" (Em "结构的") ", 而这一限制导致了以线性LF (LLF) " (Cp "cervesato96" "cervesato02llf") " "
      (Foot "https://github.com/clf/llf") " 和并发LF (CLF) "
      (Cp "watkins02" "cervesato02clf" "schacknielsen08" "schacknielsen11") " "
      (Foot "https://github.com/clf/celf")
      " 为形式的亚结构推广. 它们中的每一个都是为了应对其前身的某些不足而设计的, 适当地扩展了形式元语言和表示方法论.")
   (P "我们将遵循一条类似的路径, 在今天这一讲中引入LF, 然后在接下来的两讲中考虑亚结构的扩展. "
      "我们强调底层原则的普遍性, 它们反映了我们在这门课程中自始至终所运用的原则. 甚至可以说, "
      "这些原则在我们所表示的逻辑框架的设计中是显而易见的.")
   (P "逻辑框架用来做什么? 在这一讲以及余下的三讲中, 我们没有时间涵盖全部的应用, 但是我们可以大致将其分类如下:")
   (P (B "定义:") " 逻辑框架被用来" (Em "定义") "所考虑的逻辑和其他演绎系统, 理想情况下是在一个非常高的抽象层次上. "
      "逻辑一般由命题和推理规则来刻画, 编程语言则由程序, 类型系统和计算规则来刻画. 定义逻辑时所使用的主要原则可以总结为"
      (Em "判断即类型") "和" (Em "证明即对象") ".")
   (P (B "算法:") " 最基本的算法是对在逻辑框架中表示的对象逻辑进行证明检查, 但是还有许多其他的算法, "
      "例如证明搜索, 证明归约, 逻辑之间的翻译, 类型检查, 或者对象语言上的程序的求值. 我们所考虑的逻辑框架通过"
      (Em "计算即证明构造") "来支持算法, 这既包括反向的证明构造 " (Cp "miller91" "miller12")
      ", 也包括正向的证明构造 " (Cp "lopez05") ".")
   (P (B "元推理:") " 一旦定义了一个演绎系统, 我们通常会证明它的若干重要性质. 对于逻辑而言, "
      "这些性质包括切消去, 恒等消去, 聚焦, 翻译的可靠性和完全性, 等等. 对于编程语言而言, 它们是进展和保持, "
      "类型检查算法的可靠性和完全性, 编译器的正确性, 等等. 我们可以利用逻辑框架中表示的本性来形式地证明这样的元定理 "
      (Cp "pfenning99" "schurmann00") ". 一般的方法论是以算法的方式表示元定理的证明的计算内容, 然后验证其完全性 (totality). "
      "对于亚结构框架如何做到这一点, 我们的理解还存在一些空白 (一些进路见" (Ct "mccreight08") ", " (Ct "reed09") ", "
      (Ct "georges17") ").")
   (P "今天这一讲我们只考虑LF, 所以我们将专注于逻辑的定义和证明检查.")
   (Sec "20.2" "判断即类型")
   (P "基本的表示技术之一是" (Em "判断即类型") ". 这里的" (Em "判断") "是指服从于演绎推理的东西, 正如"
      (Ct "martinlof83") "所阐明的那样. 常见的判断有" (S (is A true)) "或" (S (is A false)) "或" (S (is A valid))
      ". 我们使用" (SecRef "1") "中定义有向图中的路径的那个非常简单的例子."
      (Rules '(step x y)
             '(trans x y z))
      "之前我们将" (S (edge x y)) "和" (S (path x y))
      "想成是命题, 但现在我们将把它们想成是判断, 因为它们直接服从于推理. 这意味着对于顶点" $x "和" $y ", "
      (S (edge x y)) "和" (S (path x y)) "应该由我们的形式元语言 (我们尚未定义它) 中的" (Em "类型")
      "来表示. 我们将" (S edge) "和" (S path) "都想成是类型的构造子, 以" (Em "顶点") "为参数. 所以我们有"
      (Cd "vertex : type.
edge : vertex -> vertex -> type.
path : vertex -> vertex -> type.")
      "用逻辑框架的术语来说, 我们称" (S edge) "和" (S path) "为" (Em "类型族") ", 每个都由两个顶点索引.")
   (P "很容易看出类型" (S vertex) "表示什么. 这里是来自" (SecRef "1") "的例子: 我们初始的知识状态是"
      (S (edge a b)) ", " (S (edge b c)) ", " (S (edge b d)) ", 其中" $a ", " $b ", " $c "和" $d "是某些顶点. 因此:"
      (Cd "a : vertex.
b : vertex.
c : vertex.
d : vertex.")
      "我们还必须要有类型为" (S (ap edge a b)) ", " (S (ap edge b c)) "和" (S (ap edge b d))
      "的对象. 它们是表示这些判断的 (平凡的)" (Em "证明") "的常量."
      (Cd "eab : edge a b.
ebc : edge b c.
ebd : edge b d.")
      "推理规则会怎样呢? 它们变成了" (Em "证明构造子") ". 作为初步的近似, 我们或许会写下"
      (Cd "step : edge x y -> path x y.
trans : path x y -> path y z -> path x z.")
      "剩下的是要澄清" $x ", " $y "和" $z "的地位. 我们必须以某种方式表达, 构造子以顶点" $x ", " $y "和" $z
      "进行的任何实例化都是规则的一个有效实例.")
   (P "在我们发展谓词演算时, 我们使用了全称量化来表达这一点, 其中我们有意让量词取遍任意的" (Q "个体")
      ". 在LF中, 我们想要更加精确, 并指明它们必须是顶点. 在句法上, 我们只是将" (S (∀ x (B x))) "替换为"
      (S (Π (: x A) (B x))) ", 其中" $A "是一个类型. 我们对此的具体句法是" (C "{x : A}B") "."
      (Cd "step : {x:vertex} {y:vertex} edge x y -> path x y.
trans : {x:vertex} {y:vertex} {z:vertex}
        path x y -> path y z -> path x z.")
      "现在我们可以展示证明表示的一个小例子了. 我们将"
      (Rules '(<== (step a b) (infer eab (edge a b))))
      "表示为"
      (Cd "step a b eab : path a b")
      "这里是一个稍大一些的证明:"
      (Rules '(<== (trans a b c) (<== (step a b) (infer eab (edge a b))) (<== (step b c) (infer ebc (edge b c)))))
      "它变成了"
      (Cd "trans a b c (step a b eab) (step b c ebc) : path a c"))
   (Sec "20.3" "形式元语言")
   (P "到目前为止, 我们已经通过一个非常简单的例子学习了" (Q (Em "判断即类型")) "和" (Q (Em "证明即对象"))
      ". 一个判断的一个证明由相应类型的一个对象来表示. 显然, 这应该是一个" (Em "双射")
      ": 每个有效的证明都应该是一个具有所期望的类型的对象, 而每个具有给定类型的对象都应该表示一个证明. {译注: 原文此处写作"
      (Q "应该表示一个类型") ", 应为笔误.} 如果框架中的定型是可判定的 (它将会是), 那么这意味着我们可以以类型检查来建模证明检查.")
   (P "在我们继续之前, 我们应该对元语言更加精确, 我们已经用它写了一些代码, 却没有实际定义它. "
      "尽管LF最初并不是以这种方式构想的, 但我们认为它产生自 [鼓声响起] " (Em "聚焦")
      ". 这种观点是有益的, 因为它将会扩展到我们在下一讲中开始讨论的亚结构框架.")
   (P "到目前为止我们使用了什么? 我们使用了原子类型" (S vertex) ", " (S (ap edge x y)) "和" (S (ap path x y))
      ". 我们还使用了函数类型" (S (→ A B)) "以及推广了" (S (∀ x (B x))) "的量化" (S (Π (: x A) (B x)))
      ". 我们观察到, 所有这些都是" (Em "负的") "! 这也缓解了关于原子的任何压力: 让我们就保持一致, 使它们也成为负的. "
      "这里是我们目前所拥有的."
      (Gram (list "负类型" '(cm A B) '::= '(alt P (→ A B) (Π (: x A) (B x))))
            (list "原子" 'P '::= '...)
            (list "对象" 'M '::= '...)
            (list "种类" 'K '::= '(alt (bf type) (→ A K) ...))
            (list "签名" 'Σ '::= '(alt · (cm Σ (: a K)) (cm Σ (: c A)))))
      "一个" (Em "签名") "包含项构造子" $c "的声明, 也包含诸如" (S edge) "和" (S path)
      "这样的可以依赖于对象的类型族" $a "的声明.")
   (P "对象的语言 (以及, 由类比, 类型的语言) 现在由在前件中的一个类型上" (Em "聚焦") "意味着什么, 以及对作为后件的一个类型进行"
      (Em "反演") "意味着什么来决定. 签名" (S Σ) " (对于一个特定的编码, 它一般是固定的) 中的声明" (S (: c A))
      "充当前件.")
   (P "我们从左聚焦开始, 首先是从一个" (Em "稳定的相继式") "启动左聚焦的规则. 在本节的末尾, 我们将看到一个稳定的相继式的后件"
      (S δ) "必须是什么样子."
      (Rules '(infer "FL/C" (⊢_Σ (Γ) δ) (∈ (: c A) Σ) (⊢_Σ (Γ (brack A)) δ))
             '(infer "FL/C" (⊢_Σ (Γ) (: (ap c S) δ)) (∈ (: c A) Σ) (⊢_Σ (Γ (brack A)) (: S δ))))
      "我们指派给左聚焦判断的那种证明项称为一个" (Em "脊") " " (Cp "cervesato03") ", 我们将其写成" $S
      ". 这让人回想起之前的项指派, 尽管目的不同.")
   (P "为简洁起见, 我们现在从十字转门中省略签名" (S Σ) ", 因为它在对象和脊的定型中永远不变."
      (Rules '(infer →L (⊢ (Γ (brack (→ A B))) δ) (⊢ (Γ) (brack A)) (⊢ (Γ (brack B)) δ))
             '(infer →L (⊢ (Γ (brack (→ A B))) (: (seq M S) δ))
               (infer "IR/FR" (⊢ (Γ) (: M (brack A))) (⊢ (Γ) (: M A)))
               (⊢ (Γ (brack B)) (: S δ))))
      "因为" $A "是负的, 所以我们将在第一个前提中失去" (S (brack A))
      "上的焦点, 并开始反演, 而那就是为对象 (而不是脊) 定型的判断.")
   (P "全称量化很有趣. 回忆一下, " (S (∀ x (B x))) "的一个证明是一个函数, 它对于每个个体" $t "返回" (S (B t))
      "的一个证明. 所以量化和推出都对应于函数. 这里, 没有单独的一类项" $t -- "我们就使用对象" $M "."
      (Rules '(infer ΠL (⊢ (Γ (brack (Π (: x A) (B x)))) (: (seq M S) δ))
               (infer "IR/FR" (⊢ (Γ) (: M (brack A))) (⊢ (Γ) (: M A)))
               (⊢ (Γ (brack (B M))) (: S δ))))
      "这条规则的棘手之处在于替换" (S (B M)) ". 所以" (S (→ A B)) "和" (S (Π (: x A) (B x))) "之间的唯一区别在于, 在后者中" $B
      "可以依赖于" $x ", 而在前者中则不然. 我们在" (SecRef "20.4") "中进一步讨论这个操作.")
   (P "至于最后的左规则, 我们考虑原子, 在LF中它们都被认为是负的. 左聚焦只在后件是同一个被悬置的原子时才成功. "
      "因此, 这条规则中没有真正的信息内容, 而脊就只是空的."
      (Rules '(infer (^ id -) (⊢ (Γ (brack P)) (ang P))) '(infer (^ id -) (⊢ (Γ (brack P)) (: () (ang P)))))
      "我们重新审视我们的文法. 原子就像是应用于脊的常量, 只不过这个常量自身是一个类型族. 另外, 变量可以像常量一样使用."
      (Gram (list "负类型" '(cm A B) '::= '(alt P (→ A B) (Π (: x A) (B x))))
            (list "原子" 'P '::= '(ap a S))
            (list "对象" 'M '::= '(alt (ap c S) (ap x S) ...))
            (list "脊" 'S '::= '(alt (paren (seq M S)) ()))
            (list "种类" 'K '::= '(alt (bf type) (→ A K) ...))
            (list "签名" 'Σ '::= '(alt · (cm Σ (: a K)) (cm Σ (: c A)))))
      "有了这个, 我们就可以给出我们之前的例子的一个形式表示, 其中将" (S (ap c ())) "和" (S (ap x ())) "缩写为只是" $c "和" $x
      ". 我们还省略末尾的空脊, 将" (S (paren (seq M_1 ... M_n ()))) "写成" (S (paren (seq M_1 ... M_n))) "."
      (MB+ (Lines '(: vertex (bf type))
                  '(: edge (→ vertex (→ vertex (bf type))))
                  '(: path (→ vertex (→ vertex (bf type))))
                  '(: step (Π (: x vertex) (Π (: y vertex) (→ (ap edge (seq x y)) (ap path (seq x y))))))
                  '(: trans (Π (: x vertex) (Π (: y vertex) (adj Π (: z vertex) "."))))
                  (Ind 3 '(→ (ap path (seq x y)) (→ (ap path (seq y z)) (ap path (seq x z)))))
                  '(: a vertex) '(: b vertex) '(: c vertex) '(: d vertex)
                  '(: eab (ap edge (seq a b))) '(: ebc (ap edge (seq b c))) '(: ebd (ap edge (seq b d)))))
      (MS (⊢ (: (ap trans (seq a b c (paren (ap step (seq a b eab))) (paren (ap step (seq b c ebc))))) (ap path (seq a c)))))
      "{译注: 原文此处的类型写作" (S (ap path (seq a b))) ", 应为笔误.} 这个表示中仍然有大量的冗余, " $a ", " $b "和" $c
      "多次出现, 但是实现可以通过允许用户省略其中的一些来进一步减轻这一点, 在某些情形下甚至可以将它们从表示中完全消除.")
   (P "即使在这个例子中只需要它来悬置原子, 我们也应该回到聚焦的反演阶段. 因为所有构造子都是负的, 所以这些将会是右规则. "
      "出于同样的原因, 我们可以免去通常的有序前件" (S Ω) ". 例如, " (S (→ A B)) "的右规则会将" $A
      "添加到有序上下文, 但是因为" $A "是负的, 因而是稳定的, 所以它会立即被转移到完全由负类型构成的结构上下文" (S Γ)
      "之中 (因为被悬置的正原子不是该语言的一部分)."
      (Rules '(infer →R (⊢ (Γ) (→ A B)) (⊢ (Γ A) B))
             '(infer →R (⊢ (Γ) (: (λ x (M x)) (→ A B))) (⊢ (Γ (: x A)) (: (M x) B))))
      "正如我们到现在或许会预期的那样, 量词就只是依赖函数类型, 可以有同样的行为."
      (Rules '(infer ΠR (⊢ (Γ) (: (λ x (M x)) (Π (: x A) (B x)))) (⊢ (Γ (: x A)) (: (M x) (B x)))))
      "最后, 右侧的原子被悬置, 因为它们是负的."
      (Rules '(infer "C/IR" (⊢ (Γ) P) (⊢ (Γ) (ang P))) '(infer "C/IR" (⊢ (Γ) (: M P)) (⊢ (Γ) (: M (ang P)))))
      "我们看到, 在稳定的相继式中, 后件" (S δ) "总是具有形式" (S (ang P)) ", 其中" $P "是某个原子.")
   (P "这使得我们可以补全文法, 其中我们额外允许种类是依赖的."
      (Gram (list "负类型" '(cm A B) '::= '(alt P (→ A B) (Π (: x A) (B x))))
            (list "原子" 'P '::= '(ap a S))
            (list "对象" 'M '::= '(alt (ap c S) (ap x S) (λ x (M x))))
            (list "脊" 'S '::= '(alt (paren (seq M S)) ()))
            (list "种类" 'K '::= '(alt (bf type) (→ A K) (Π (: x A) (K x))))
            (list "稳定前件" 'Γ '::= '(alt · (cm Γ (: x A))))
            (list "稳定后件" 'δ '::= '(ang P))
            (list "签名" 'Σ '::= '(alt · (cm Σ (: a K)) (cm Σ (: c A)))))
      "{译注: 原文中种类的最后一个备选项写作" (S (Π (: x A) (B x))) ", 应为笔误.} "
      "我们已经见过了最关键的定型规则; 它们总结于" (FigRef "20.1")
      "中. 其他规则是类似的, 从略, 可以在文献中找到. 仍然缺少的是" (S (B M))
      "的定义, 它看起来像是通常的替换, 但是更加复杂.")
   (P "在下一讲中, 我们将扩展表示方法论, 并展示相继式演算和半公理相继式演算的一些表示.")
   (Sec "20.4" "遗传替换")
   (P "考虑一个类型" (S (Π (: x A) (B x))) ". 在为一个应用定型时, 我们需要以一个项" (S (: M A)) "替换" $x ", 到目前为止写成"
      (S (B M)) ". 但是这个替换实际上有意义吗? 考虑由" (S (: x P)) "以左聚焦定型的项" (S (ap x ())) ". 只是代入对象"
      (S (: M P)) "会得到" (S (ap M ())) ", 但那实际上不是一个有效的对象. 类似地, 如果" (S (= A (→ P Q))) ", 那么项将会是"
      (S (λ y (N y))) ", 而在只是代入" (S (ap x (seq M ()))) "之后, 我们会得到" (S (ap (λ y (N y)) (seq M ())))
      ", 同样连句法上都不是有效的.")
   (P "我们使用一种更加传统的记号" (S (ap (_ (brack (/ M x)) A) (B x))) "来代替" (S (B M)) ", 其中这个操作还以" $x "的类型" $A
      "作为索引. 这很快就归约为" (S (ap (_ (brack (/ M x)) A) N)) "和" (S (ap (_ (brack (/ M x)) A) S)) ". 想法在于, 如果" $x
      "位于一个脊的头部, 那么我们就进一步归约, 启动更多的替换, 如此等等. 为什么这会终止呢? 与切消去类似, 它是通过嵌套归纳, "
      "首先在类型" $A "上, 其次在我们向其中进行替换的对象" $M "和脊" $S
      "上. 事实上, 它就是负类型上的聚焦演算的切消去的操作性解读.")
   ((Fig "20.1" "LF类型论 (节选), 给定一个固定的签名" (S Σ))
    (Rules* (list '(infer "FL/C" (⊢ (Γ) (: (ap c S) δ)) (∈ (: c A) Σ) (⊢ (Γ (brack A)) (: S δ)))
                  '(infer "FL/C" (⊢ (Γ) (: (ap x S) δ)) (∈ (: x A) Γ) (⊢ (Γ (brack A)) (: S δ))))
            (list '(infer →L (⊢ (Γ (brack (→ A B))) (: (seq M S) δ)) (⊢ (Γ) (: M A)) (⊢ (Γ (brack B)) (: S δ)))
                  '(infer ΠL (⊢ (Γ (brack (Π (: x A) (B x)))) (: (seq M S) δ))
                    (⊢ (Γ) (: M A))
                    (⊢ (Γ (brack (B M))) (: S δ))))
            (list '(infer (^ id -) (⊢ (Γ (brack P)) (: () (ang P)))))
            (list '(infer →R (⊢ (Γ) (: (λ x (M x)) (→ A B))) (⊢ (Γ (: x A)) (: (M x) B)))
                  '(infer ΠR (⊢ (Γ) (: (λ x (M x)) (Π (: x A) (B x)))) (⊢ (Γ (: x A)) (: (M x) (B x)))))
            (list '(infer "C/IR" (⊢ (Γ) (: M P)) (⊢ (Γ) (: M (ang P)))))))
   (P "{译注: 原文图中第二条规则的结论写作" (S (⊢ (Γ) (: (ap c S) δ))) ", 其名称写作" (Q "FL/C/") ", 应为笔误.}")
   (P "我们将一个" (Em "头") "写成" $h ", 也就是一个常量" $c "或一个变量" $y "."
      (MB+ (STab #:attr* '((columnspacing "0.5em 0.5em 2em")) "left center left left"
                 (list '(ap (_ (brack (/ M x)) A) (λ y N)) '= '(λ y (ap (_ (brack (/ M x)) A) N)) '(row y "不在" M "中自由出现"))
                 (list '(ap (_ (brack (/ M x)) A) (ap h S)) '= '(ap h (_ (brack (/ M x)) A) S) '(row "其中" (≠ x h)))
                 (list '(ap (_ (brack (/ M x)) A) (ap x S)) '= '(alt_A M (ap (_ (brack (/ M x)) A) S)) "(应用)")
                 (list '(ap (_ (brack (/ M x)) A) (seq N S)) '= '(seq (ap (_ (brack (/ M x)) A) N) (ap (_ (brack (/ M x)) A) S)) "")
                 (list '(ap (_ (brack (/ M x)) A) ()) '= '() "")
                 (list '(alt_P (paren (ap h S)) ()) '= '(ap h S) "")
                 (list '((_ alt (→ A B)) (paren (λ x M)) (paren (seq N S))) '= '(alt_B (ap (_ (brack (/ N x)) A) M) S) "")
                 (list '((_ alt (Π (: x A) (B x))) (paren (λ x M)) (paren (seq N S))) '= '((_ alt (B x)) (ap (_ (brack (/ N x)) A) M) S) "")))
      "第一种情形中的条件可以通过重命名绑定变量" $y "来满足, 而这总是 (默默地) 可能的. 就遗传替换的目的而言, "
      "普通的函数类型和依赖的函数类型以相同的方式处理; " (S (B x)) "中的自由变量" $x "与终止性的论证无关.")
   (P "另一个有趣之处在于, 遗传替换可能是未定义的, 但是由嵌套归纳的论证, 它总是可计算的. 遗传替换的概念最初是为一个亚结构逻辑框架 "
      (Cp "watkins02") " 而发展的, 它包含LF作为一个片段.")))
