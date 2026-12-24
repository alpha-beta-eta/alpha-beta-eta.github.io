#lang racket
(provide three_implementation_models_for_scheme.html)
(require "imp3_defs.rkt" "imp3_p1.rkt" "imp3_p2.rkt" "imp3_p3.rkt" "imp3_p4.rkt"
         "imp3_p5.rkt" "imp3_p6.rkt" "imp3_p7.rkt" "imp3_p8.rkt")
(define front
  (list
   (H1 "Scheme的三种实现模型")
   (P "R. Kent Dybvig. 原文标题为" (Q "Three Implementation Models for Scheme")
      ", 是作者于1987年提交给University of North Carolina at Chapel Hill计算机科学系的博士学位论文, 导师为Gyula A. Magó. "
      "译文中的代码按照现代的习惯重新缩进. 我们实际运行了" (SecRef "3") "和" (SecRef "4")
      "的编译器和虚拟机, 发现的问题在译注中指出.")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("heap-based / stack-based / string-based model" "基于堆的/基于栈的/基于字符串的模型")
     ("first-class" "第一级")
     ("closure" "闭包")
     ("display" "显示表")
     ("display closure" "显示闭包")
     ("continuation" "延续")
     ("snapshot continuation" "快照延续")
     ("continuation-passing style (CPS)" "延续传递风格")
     ("environment" "环境")
     ("rib cage" "肋骨笼")
     ("variable rib / value rib" "变量肋骨/值肋骨")
     ("accumulator" "累积器")
     ("call frame" "调用帧")
     ("control stack" "控制栈")
     ("caller / callee" "调用者/被调用者")
     ("dynamic link / static link" "动态链/静态链")
     ("dynamic chain / static chain" "动态链条/静态链条")
     ("tail call" "尾调用")
     ("functional" "泛函")
     ("box / unbox" "盒子, 装盒/拆盒")
     ("syntactic form" "句法形式")
     ("syntactic extension" "句法扩展")
     ("meta-circular interpreter" "元循环解释器")
     ("applicative order" "应用序")
     ("actual / formal parameter" "实际参数/形式参数")
     ("lazy stream" "惰性流")
     ("string reduction / graph reduction" "字符串归约/图归约")
     ("small-grained / large-grained" "细粒度/粗粒度")
     ("metacomposition" "元复合")
     ("selector" "选择子")
     ("bottom" "底")
     ("reducible application (RA)" "可归约应用")
     ("L-cell / T-cell / L-array" "L单元/T单元/L阵列")
     ("environment trimming" "环境修剪"))
    'align "center")
   (H2 "摘要")
   (P "本学位论文呈现了Scheme编程语言的三种实现模型. 第一种是基于堆的模型, 它以某种形式被用于迄今为止的大多数Scheme实现之中; "
      "第二种是一种新的基于栈的模型, 它在执行大多数程序时比基于堆的模型要高效得多; "
      "第三种是一种新的基于字符串的模型, 其意在用于Scheme的多处理器实现之中. "
      "基于堆的模型在堆中分配几种重要的数据结构, 包括实际参数列表, 绑定环境以及调用帧. "
      "基于栈的模型则尽可能地在栈上分配这些相同的结构. "
      "这导致了更少的堆分配, 更少的内存引用, 更短的指令序列, 更少的垃圾收集, 以及对内存更加高效的使用. "
      "基于字符串的模型直接在程序文本之中分配这些结构的某种版本, 而程序文本由一个符号的串来表示. "
      "在基于字符串的模型中, Scheme程序被翻译到一种专门为支持Scheme而设计的FFP语言. "
      "这种语言的程序由FFP机器, 一种多处理器字符串归约计算机, 直接执行. 基于栈的模型立即就具有实际的好处; "
      "它是作者的Chez Scheme系统, 一个高性能的Scheme实现, 所使用的模型. "
      "一旦FFP机器得以实现, 基于字符串的模型对于在FFP机器上提供Scheme作为FFP的高级替代品将会是有用的.")
   (H2 "致谢")
   (P "我想要感谢我的导师Gyula A. Magó, 感谢他在我从事这个项目的整个过程中给予的帮助和指导. "
      "他的稳重和耐心支持对于它的完成是必不可少的. 我对他的帮助的感激超出他所知道的.")
   (P "我也想要感谢我的委员会的其他成员: Dean Brock, Dave Plaisted, Rick Snodgrass和Don Stanat. "
      "他们每个人都愿意花时间讨论这项研究的各个方面, 并且每个人都提出了一路上帮助了我的挑战和建议.")
   (P "我也想要感谢Dan Friedman将Scheme以及函数式编程和并行计算的许多概念介绍给我.")
   (P "我想要感谢一路上给予帮助的许多其他人, 特别是Bruce Smith, Dave Middleton和Bharat Jayaraman.")
   (P "我想要感谢我的父母, Roger S. Dybvig和Elizabeth H. Dybvig, 感谢他们在我受教育的整个过程中给予的支持.")
   (P "最后, 我想要感谢我的妻子Susan, 她在我接受高等教育的整个过程中给予的支持, 以及在这篇学位论文的写作过程中给予的帮助和耐心, "
      "值得比我所能表达的更多的感激.")))
(define three_implementation_models_for_scheme.html
  (apply TnTmPrelude
         #:title "Scheme的三种实现模型"
         #:css "styles.css"
         (append front imp3_p1 imp3_p2 imp3_p3 imp3_p4 imp3_p5 imp3_p6 imp3_p7 imp3_p8)))
