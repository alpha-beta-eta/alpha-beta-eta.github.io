#lang racket
(provide thunk:synthetic_guarded_domain_theory.html)
(require SMathML "sgdt_defs.rkt"
         "sgdt_p1.rkt" "sgdt_p2.rkt" "sgdt_p3.rkt"
         "sgdt_p4.rkt" "sgdt_p5.rkt" "sgdt_p6.rkt")
(define (thunk:synthetic_guarded_domain_theory.html)
  (parameterize ([parameter:format-num format-num])
  (apply
   TnTmPrelude
   #:title "综合守卫domain论初探: 树topos中的步索引"
   #:css "styles.css"
   (H1. "综合守卫domain论初探: 树topos中的步索引")
   (P "Lars Birkedal, Rasmus Ejlers Møgelberg (哥本哈根信息技术大学), "
      "Jan Schwinghammer (萨尔大学), Kristian Støvring (哥本哈根大学DIKU). 原文标题为"
      (Q "First Steps in Synthetic Guarded Domain Theory: Step-Indexing in the Topos of Trees")
      ", 发表于Logical Methods in Computer Science, Vol. 8 (4:1), 2012, pp. 1&ndash;45, "
      "2006年12月21日投稿, 2012年10月3日发表 (DOI: 10.2168/LMCS-8 (4:1) 2012).")
   (P "{原注: 本文是LICS'11会议论文 " (Cites "4")
      "的扩充修订版. 除了包含更多的例子和证明之外, "
      "它还对综合守卫domain论的模型作了更一般的处理.}")
   (P "1998 ACM Subject Classification: D.3.1, F.3.2. 关键词: "
      "指称语义, 守卫递归, 步索引, 递归类型.")
   (H2 "翻译术语对照")
   (SimpleTable
    ("英文" "中文")
    ("synthetic guarded domain theory" "综合守卫domain论")
    ("topos of trees" "树topos")
    ("guarded recursion / guarded recursive" "守卫递归 / 守卫递归的")
    ("step-indexing / step-indexed" "步索引 / 步索引的")
    ("later (modality, operator)" "later (保留英文)")
    ("variable set / constant set" "可变集合 / 常集合")
    ("restriction map" "限制映射")
    ("total (object)" "全的 (对象)")
    ("inhabited (by a global element)" "(由某个整体元素)居留的")
    ("contractive / locally contractive" "压缩的 / 局部压缩的")
    ("non-expansive" "非扩张的")
    ("Kripke-Joyal forcing semantics" "Kripke-Joyal力迫语义")
    ("strong functor / strength" "强函子 / 强度")
    ("algebraically compact" "代数紧的")
    ("initial dialgebra" "始双代数 (dialgebra)")
    ("mixed-variance" "混合变型的")
    ("description (axiom of unique choice)" "摹状 (唯一选择公理)")
    ("codomain fibration / fibred / split" "上域纤维化 / 纤维化的 / 分裂的")
    ("slice (category) / reindexing" "切片(范畴) / 重索引")
    ("category of elements / forest" "元素范畴 / 森林")
    ("functorial / contractively functorial" "函子性的 / 压缩函子性的")
    ("subset type / exchange rule" "子集类型 / 交换规则")
    ("complete bounded ultrametric space" "完备有界超度量空间")
    ("bisected (metric space)" "二分的 (度量空间)")
    ("co-reflective subcategory" "余反射子范畴")
    ("well-founded basis" "良基的基")
    ("enriched category" "充实范畴")
    ("higher-order store / location" "高阶存储 / 位置")
    ("impredicative polymorphism" "非直谓多态")
    ("configuration / evaluation context" "格局 / 求值上下文")
    ("Kripke world / semantic type" "Kripke世界 / 语义类型")
    ("fundamental theorem (of logical relations)" "(逻辑关系的)基本定理"))
   (H2 "摘要")
   (P "我们把树topos" $Sc "作为守卫递归的一个模型来介绍. 我们研究了" $Sc
      "的内部依赖类型高阶逻辑, 并且表明" $Sc
      "模拟了两个分别作用于谓词和类型的模态算子, "
      "它们在项, 谓词和类型的递归定义中充当守卫. "
      "特别地, 我们说明了如何求解涉及" (Em "依赖") "类型的递归类型方程. "
      "我们提出, " $Sc "的内部逻辑为编程语言和程序逻辑的步索引模型的抽象版本的综合构造"
      "提供了恰当的设定. 作为一个例子, 我们展示了如何完全在" $Sc
      "的内部逻辑之中构造一个带有高阶存储和递归类型的编程语言的模型. 此外, "
      "我们对综合守卫domain论的模型给出了一种公理化的范畴论处理, "
      "并且证明了, 对于任意带有良基的基的完备Heyting代数" $A ", " $A
      "上的层topos构成综合守卫domain论的一个模型, 这推广了关于" $Sc "的结果.")
   (append
    sgdt_p1
    sgdt_p2
    sgdt_p3
    sgdt_p4
    sgdt_p5
    sgdt_p6))))
