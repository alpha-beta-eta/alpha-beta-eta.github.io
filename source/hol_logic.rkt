#lang racket
(provide hol_logic.html)
(require SMathML "hol_logic_defs.rkt"
         "hol_logic_p1.rkt" "hol_logic_p2.rkt" "hol_logic_p3.rkt")
(define hol_logic.html
  (apply
   TnTmPrelude
   #:title "HOL系统: 逻辑"
   #:css "styles.css"
   (H1. "HOL系统: 逻辑")
   (P "Andrew Pitts等. 原文标题为" (Q "The HOL System: LOGIC") " (For HOL Trindemossen-1), "
      "是HOL系统文档的四卷之一, 日期为2024年4月24日.")
   (H2 "翻译术语对照")
   (SimpleTable
    ("英文" "中文")
    ("higher order logic" "高阶逻辑")
    ("simple type theory" "简单类型论")
    ("meta-language / object language" "元语言 / 对象语言")
    ("universe" "宇宙")
    ("type variable / type constant" "类型变量 / 类型常量")
    ("atomic type / compound type / function type" "原子类型 / 复合类型 / 函数类型")
    ("type operator / arity" "类型运算符 / 元数")
    ("type structure / signature" "类型结构 / 签名")
    ("monomorphic / polymorphic" "单态的 / 多态的")
    ("type-in-context / term-in-context" "上下文中的类型 / 上下文中的项")
    ("canonical context" "典范上下文")
    ("instance / instantiate" "实例 / 实例化")
    ("combination" "组合 (即函数应用)")
    ("bound / free / closed" "绑定的 / 自由的 / 封闭的")
    ("choice function" "选择函数")
    ("standard model" "标准模型")
    ("sequent / assumption / conclusion" "相继式 / 假设 / 结论")
    ("satisfy / satisfaction" "满足")
    ("deductive system" "演绎系统")
    ("rule of inference / hypothesis (of a rule) / side condition" "推理规则 / 前提 / 附加条件")
    ("discharge" "解除")
    ("soundness / consistency" "可靠性 / 一致性")
    ("one-one / onto" "一对一的 / 到上的")
    ("extension / restriction" "扩张 / 限制")
    ("definitional extension" "定义性扩张")
    ("constant definition / constant specification" "常量定义 / 常量规约")
    ("loose specification" "松散规约")
    ("type definition / type specification" "类型定义 / 类型规约")
    ("representing type / characteristic function" "表示类型 / 特征函数")
    ("subtype" "子类型"))
   (H2 "前言")
   (P "本卷包含对HOL系统的逻辑的描述. 它是构成HOL文档的四卷之一:"
      (RList
       (list (I "LOGIC") ": 对HOL系统所实现的高阶逻辑的形式描述;")
       (list (I "TUTORIAL") ": 对HOL的教程式介绍, 带有案例研究;")
       (list (I "DESCRIPTION") ": HOL系统的详细用户指南;")
       (list (I "REFERENCE") ": HOL的参考手册."))
      "我们将以上面给出的短名字 (以小型的倾斜大写字母排印) 来指称这四份文档.")
   (P "本文档, 即" (I "LOGIC") ", 充当以集合论语义给出的高阶逻辑的形式定义. 这份材料由Andrew Pitts于1991年撰写, "
      "原本是" (I "DESCRIPTION") "的一部分. 由于这一逻辑为其他定理证明系统 (HOL Light, ProofPower) 所共有, "
      "并且与Isabelle中所实现的逻辑 (在那里称为Isabelle/HOL) 类似, 它现在以单独的手册呈现.")
   (P "HOL系统被设计来支持高阶逻辑 (Higher Order Logic) 中的交互式定理证明 (这就是首字母缩写"
      (Q "HOL") "的由来). 为此, 形式逻辑与一种通用编程语言 (ML, 代表元语言, meta-language) 相衔接, "
      "在其中可以指称逻辑的项和定理, 表达和应用证明策略, 以及发展逻辑理论. HOL所使用的高阶逻辑的版本是带有来自带类型的"
      $lambda "演算的项的谓词演算 (即简单类型论). 它原本是作为数学的基础而发展出来的 " (Cites 2)
      ". HOL最初预期的主要应用领域是硬件设计的规约和验证. (为此目的而使用高阶逻辑, 首先是由Keith Hanna倡导的 "
      (Cites 4) ".) 然而, 该逻辑并不将应用限制于硬件; HOL已经被应用于许多其他领域.")
   (P "因此, 本文档描述HOL系统的理论基础, 并抽象地呈现它.")
   (P "HOL所使用的将形式证明机械化的方法归功于Robin Milner " (Cites 3)
      ", 他还领导了设计和实现ML语言的团队. 那项工作以一个称为LCF (可计算函数的逻辑, logic for computable functions) "
      "的系统为中心, 它意在用于关于高阶递归定义的函数的交互式自动推理. 逻辑与元语言的衔接利用ML的类型结构得以明确, "
      "其意图在于最终可以尝试以其他逻辑来取代原来的逻辑. HOL系统是LCF的直系后代; "
      "这反映在方方面面, 从它的结构和观念到它对ML的吸纳, 甚至还有其实现的一些部分. "
      "因此, HOL实现了将LCF方法论应用于其他逻辑的早期计划.")
   (P "最初的LCF于1970年代早期在爱丁堡实现, 现在被称为" (Q "Edinburgh LCF")
      ". 它的代码由INRIA的Gérard Huet从Stanford Lisp移植到Franz Lisp, 并在一个称为" (Q "Formel")
      "的法国研究项目中使用. Huet的Franz Lisp版本的LCF由Larry Paulson在剑桥进一步开发, 并以"
      (Q "Cambridge LCF") "之名为人所知. HOL系统是在Cambridge LCF的一个早期版本之上实现的, "
      "于是Edinburgh LCF和Cambridge LCF的许多特性都为HOL所继承. 例如, 所使用的高阶逻辑的公理化并不是Church给出的经典公理化, "
      "而是一个受LCF影响的等价表述.")
   (P "在最初的HOL系统使用了数年之后, HOL的一个增强和合理化的版本, 称为HOL88, 得以发布 (于1988年). HOL90 "
      "(于1990年发布) 是由Calgary大学的Konrad Slind将HOL88移植到SML " (Cites 5)
      " 的产物. 它在整个1990年代得到了进一步的开发. HOL 4是HOL的最新版本, 也是以SML实现的; "
      "与其前身相比, 它具有许多新颖之处. HOL 4也是面向国际HOL社区的受支持的系统版本.")
   (P "我们追溯性地决定以如下方式为HOL的实现编号:"
      (Ol
       (Li "HOL88和更早的版本: 基于Lisp基底的实现, 带有Classic ML.")
       (Li "HOL90: 以Standard ML编写的实现, 主要使用SML/NJ实现.")
       (Li "HOL98 (Athabasca和Taupo发行版): 使用Moscow ML的实现, 并带有新的库和理论机制.")
       (Li "HOL (Kananaskis发行版)"))
      "因此, 从HOL 4开始, 我们废除了将实现与年份数字联系起来的习惯. HOL 4之内的各个发行版将保留湖名-数字的命名方案.")
   (P "在本文档中, 首字母缩写" (Q "HOL") "既指交互式定理证明系统, 也指该系统所支持的高阶逻辑的版本; "
      "在有严重歧义的地方, 前者被称为" (Q "HOL系统") ", 而后者被称为" (Q "HOL逻辑") ".")
   (H2 "致谢")
   (P "HOL的主体基于以下人员 (按字母顺序) 所编写的代码: Hasan Amjad, Richard Boulton, Anthony Fox, Mike Gordon, "
      "Elsa Gunter, John Harrison, Peter Homeier, Gérard Huet (以及INRIA的其他人), Joe Hurd, Ramana Kumar, "
      "Ken Friis Larsen, Tom Melham, Robin Milner, Lockwood Morris, Magnus Myreen, Malcolm Newey, "
      "Michael Norrish, Larry Paulson, Konrad Slind, Don Syme, 田春 (Chun Tian), Thomas Türk, Chris Wadsworth"
      "和Tjark Weber. 还有许多其他人提供了系统的部分内容, 错误修复等等.")
   (P (B "当前版本"))
   (P "全部四卷 (" (I "LOGIC") ", " (I "TUTORIAL") ", " (I "DESCRIPTION") "和" (I "REFERENCE")
      ") 的当前版本由Michael Norrish和Konrad Slind准备. 对这几卷的进一步贡献来自: Hasan Amjad, "
      "开发了一个模型检测库, 并撰写了描述其使用的各节; Jens Brandt, 开发了有理数的库并撰写了其文档; "
      "Anthony Fox, 形式化了新的字理论和相关的库, 并撰写了其文档; Mike Gordon, 撰写了BDD和SAT的库的文档; "
      "Peter Homeier, 实现了商库并撰写了其文档; Joe Hurd, 加入了关于一阶证明搜索的材料; 田春, "
      "撰写了HOL的概率论和测度论的理论的文档; 以及Tjark Weber, 编写了可满足性模理论 (SMT) 和量化布尔公式 (QBF) 的库.")
   (P "第三版中的材料构成了对之前版本的彻底改写和扩充. 唯一基本上未作改动的部分是Andy Pitts所写的语义 (在"
      (I "LOGIC") "中), 这反映了这样一个事实: 尽管HOL系统经历了持续的开发和改进, "
      "HOL逻辑自第一版 (1988年) 以来就没有改变过.")
   (P (B "第二版"))
   (P (I "REFERENCE") "的第二版是剑桥HOL小组共同努力的成果.")
   (P (B "第一版"))
   (P (I "TUTORIAL") ", " (I "DESCRIPTION") "和" (I "REFERENCE")
      "这三卷是在SRI International的剑桥研究中心, 在DSTO Australia的支持下制作的.")
   (P "HOL文档项目由Mike Gordon管理, Mike Gordon还撰写了" (I "DESCRIPTION") "和" (I "TUTORIAL")
      "的部分内容, 所用的材料基于一篇描述HOL系统的早期论文 "
      "{原注: M.J.C. Gordon, " (Q "HOL: a Proof Generating System for Higher Order Logic")
      ", in: VLSI Specification, Verification and Synthesis, edited by G. Birtwistle and P.A. Subrahmanyam, "
      "(Kluwer Academic Publishers, 1988), pp. 73&ndash;128.} 和" (I "The ML Handbook")
      " {原注: The ML Handbook, 来自Inria的未发表报告, 作者为Guy Cousineau, Mike Gordon, Gérard Huet, "
      "Robin Milner, Larry Paulson和Chris Wadsworth.}. " (I "DESCRIPTION") "的其他贡献者包括Avra Cohn, 贡献了关于定理, 规则, 转换和策略的材料, "
      "并且编写了索引 (由Juanito Camilleri排版); Tom Melham, 撰写了描述类型定义, 具体类型包和"
      (Q "消解") "策略的各节; 以及Andy Pitts, 设计了HOL逻辑的集合论语义, 并撰写了描述它的材料.")
   (P "最初的文档设计使用了Elsa Gunter, Tom Melham和Larry Paulson提供的LaTeX宏. 全部三卷的排版由Tom Melham管理. "
      "封面由Arnold Smith设计, 使用了Avra Cohn拍摄的一张" (Q "赏雪灯笼")
      "的照片 (灯笼原物就在Avra Cohn的花园里). John Van Tassel制作了灯笼的LaTeX图画.")
   (P "除了上面列出的人以外, 还有许多人为HOL文档工作作出了贡献, 他们或是提供材料, 或是寄来第一版中的错误列表. "
      "感谢每一位提供帮助的人, 也感谢DSTO和SRI的慷慨支持.")
   (P (B "纪念Mike Gordon"))
   (P "正如学术文献, 剑桥大学计算机实验室存档的Mike Gordon的网页上的材料, 以及这些手册中所记载的, "
      "Mike Gordon是HOL的主要创造者和开发者. Mike不仅创造了一个重要的软件, 启发了这个项目以及此后的许多其他项目, "
      "还在计算机实验室建立了一个世界领先的研究小组. 对于该系统的许多作者而言, 这个研究环境都是极为多产的, "
      "而我们所有人都对Mike亏欠良多, 既因为HOL的最初工作, "
      "也因为Mike及其小组对我们自身作为研究者和HOL黑客的成长所给予的支持.")
   (P #:attr* '((style "text-align: center")) (Em "Mike Gordon, 1948&ndash;2017"))
   (append hol_logic_p1 hol_logic_p2 hol_logic_p3)))
