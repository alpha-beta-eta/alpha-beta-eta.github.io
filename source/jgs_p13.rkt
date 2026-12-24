#lang racket
(provide jgs_p13)
(require "jgs_defs.rkt")
(define $m+n (&+ $m $n))
(define a_1..a_m (&cm $a_1 $..h $a_m))
(define b_1..b_n (&cm $b_1 $..h $b_n))
;a function of the specializer with its description
(define (Fun code . html*)
  (list (Dt (Code code))
        (keyword-apply Dd '(#:attr*) '(((style "margin-bottom: 0.6em"))) html*)))
(define (Funs . fun*)
  (apply Dl (apply append fun*)))
(define jgs_p13
  (list
   (Ch "18" "文献指南")
   (P "本章概述当前关于部分求值的文献. 我们首先勾勒从1952年到1984年的历史. "
      "然后, 我们按主体语言 (命令式, 函数式, 逻辑式), 按部分求值所用的技术 (包括绑定时间分析), "
      "以及按应用, 分组概述文献. 最后, 我们提及一些相关的主题.")
   (P "文献目录文件可以从" (Code "ftp.diku.dk") "以匿名ftp取得, 文件为"
      (Code "pub/diku/dists/jones-book/partial-eval.bib.Z")
      ". 见本书" (SecRef "5.6") " (原书第123页).")
   (Sec "18.1" "简要的历史概述")
   (SSec "18.1.1" "经典文献")
   (P "Kleene的" (Em "s-m-n定理") " (1952) 本质上断言了部分求值的可行性 " (Cites 149)
      ". Kleene证明了, 对于一个一般的" $m+n "元函数" $f "的任意给定的程序 (Turing机), "
      "以及前" $m "个参数的给定的值" a_1..a_m ", 存在特化的函数"
      (&= $g (_ $f a_1..a_m)) "的一个程序 (一个Turing机), 其对于所有" b_1..b_n "满足"
      (&= (appl $g $b_1 $..h $b_n)
          (appl $f $a_1 $..h $a_m $b_1 $..h $b_n))
      ". 此外, 存在一个程序 (一个Turing机), 它能行地由一般的程序和输入构造出特化的程序. "
      "因此, Kleene的构造性证明提供了一个部分求值器的设计.")
   (P "然而, 他的设计没有, 也无意于对特化的程序提供任何改进. "
      "通过符号归约或类似手段来达成这样的改进, 一直是部分求值领域所有后续工作的目标.")
   (P "Lombardi (意大利和美国, 1964) 大概是第一个使用" (Q "部分求值")
      "这个术语的人, 那是在讨论将Lisp用于增量计算, 或者说以不完全的信息进行计算的时候 "
      (Cites 175 176) ". Landin (英国) 在一次关于lambda演算表达式的求值的讨论中也提到了部分求值, "
      "但是没有定义它 " (Cites (list 161 "第318页")) ".")
   (P "Futamura (日本, 1971) 是第一个既将部分求值器视为变换器, 也将其视为" (Em "程序")
      ", 从而考虑将部分求值器应用于自身的研究者 " (Cites 92)
      ". Futamura的论文给出了使用部分求值进行编译和编译器生成 (单次自应用) 的方程, "
      "但是没有给出编译器生成器的生成 (二次自应用) 的方程. 这三个方程被Andrei Ershov称为"
      (Em "二村投影") " " (Cites 80) ". Futamura早期的想法没有被实现.")
   (P "1975年前后, Beckman, Haraldsson, Oskarsson和Sandewall (瑞典) 为Lisp的一个相当大的子集开发了一个名为"
      (Em "Redfun") "的部分求值器, 并描述了通过单次和二次自应用进行编译, 编译器生成, "
      "以及编译器生成器的生成的可能性 " (Cites 19)
      ". 这大概是对通过二次自应用来生成编译器生成器的可能性的第一次公开发表的描述.")
   (P "Turchin和他在莫斯科 (苏联) 的小组在1970年代早期也发现了部分求值的想法, "
      "当时他们正在研究函数式语言" (Em "Refal") "中的符号计算. 对自应用和二次自应用的描述见于 "
      (Cites 263) " (俄文). 那项工作的历史以英文简要地总结于 " (Cites 264) ".")
   (P "新西伯利亚 (苏联) 的Andrei Ershov也研究命令式语言, 他使用术语" (Em "混合计算")
      "来表示与部分求值大致相同的意思 " (Cites 76 77)
      ". Ershov给出了两篇对部分求值和混合计算领域的活动的全面综述, 其中包括对直到当时为止的文献的概述 "
      (Cites 78 79) ". Futamura给出了另一篇文献概述 " (Cites 93) ".")
   (SSec "18.1.2" "重燃的兴趣")
   (P "然而, 直到1984年, 无论是单次还是二次自应用都没有在实践中实现过. "
      "当时, Jones, Sestoft和Søndergaard (丹麦) 构造了第一个可自应用的部分求值器. "
      "它是用一个一阶递归方程的语言 (或者说, 一阶静态作用域的纯Lisp) 编写的, "
      "并被用来生成玩具编译器和编译器生成器 " (Cites 135 136 245) ".")
   (P "与此同时, 逻辑程序设计和其他领域对部分求值的兴趣也在增长. "
      "这便是1987年10月在丹麦举行的第一届Workshop on Partial Evaluation and Mixed Computation (PEMC) 的背景. "
      "这次研讨会由Dines Bjørner (丹麦), Andrei P. Ershov (苏联) 和Neil D. Jones (丹麦) 组织, "
      "首次将来自世界各地的相当数量的部分求值研究者聚集到了一起.")
   (P "这次研讨会的论文已发表于一本书 " (Cites 24) " 以及期刊New Generation Computing的一期特刊 "
      (Cites 84) ". 两者都包含Andrei Ershov对混合计算和部分求值的历史的个人叙述 " (Cites 82 83)
      ", 以及一份所有已知的部分求值论文的目录 " (Cites 248 249)
      ". 这份目录包括了相当数量的以俄文发表, 而大多不为西方研究者所知的论文.")
   (P "一次ACM Sigplan Symposium on Partial Evaluation and Semantics-Based Program Manipulation (PEPM) "
      "于1991年6月在美国举行, 由Charles Consel (美国) 和Olivier Danvy (美国) 组织 " (Cites 1)
      ". 同一主题的一次ACM Sigplan研讨会于1992年6月在美国举行 " (Cites 2)
      ", 而另一次ACM Sigplan PEPM Symposium于1993年6月在丹麦举行.")
   (Sec "18.2" "按主体语言划分的部分求值文献")
   (SSec "18.2.1" "命令式语言")
   (P "Ershov和他的小组主要研究命令式语言 " (Cites 76 78 79)
      ". 1985年, Bulyonkov和Ershov构造了他们的第一个可自应用的部分求值器 (针对一个流程图语言), 报告于 "
      (Cites 42) ".")
   (P "Gomard和Jones在 " (Cites 103) " 中报告了一个针对流程图语言的可自应用的部分求值器.")
   (P "Jacobsen为C的一个小子集构造了一个部分求值器 " (Cites 126)
      ". Meyer研究了一个命令式语言中的过程特化 " (Cites 182 183)
      ". Nirkhe和Pugh报告了一个类似的部分求值器, 但是它不能产生递归的剩余过程 " (Cites 205)
      ". Andersen的针对一个C子集的部分求值器既能处理过程, 也能处理指针和数组, 并且是可自应用的 "
      (Cites 7 8 9) ". 见本书" (SecRef "11") ".")
   (SSec "18.2.2" "函数式语言")
   (P "Beckman, Haraldsson, Oskarsson和Sandewall为Lisp的一个相当大的子集构造了第一个重要的部分求值器, 名为Redfun "
      (Cites 19 112 113) ".")
   (P "后来的针对Lisp和Scheme的部分求值器由Kahn " (Cites 143) ", Schooler " (Cites 243)
      ", 以及Guzowski " (Cites 108)
      " 报告. Weise等人为Scheme的一个子集构造了一个全自动的在线部分求值器 " (Cites 281) ".")
   (P "Jones, Sestoft和Søndergaard构造了第一个针对一阶递归方程的可自应用的部分求值器. "
      "它沿用Ershov的术语, 被称为" (Em "mix") ". 第一个版本要求用户提供注解 " (Cites 135 245)
      ", 但是后来的一个版本是全自动的 " (Cites 136 246)
      ". Sergei Romanenko在多个方面改进了那项工作 " (Cites 227)
      ". 本书" (SecRef "5") "呈现了一个针对一阶函数式语言的可自应用的部分求值器.")
   (P "Consel为一个用户可扩展的一阶Scheme子集构造了一个名为" (Em "Schism")
      "的可自应用的部分求值器, 它处理部分静态结构和多变的绑定时间 " (Cites 51 52 60)
      ". 之后他将其扩展到也处理高阶函数 " (Cites 53) ".")
   (P "Bondorf和Danvy为Scheme的一个用户可扩展的一阶子集构造了一个可自应用的部分求值器" (Em "Similix") " "
      (Cites 32) ". 随后, Bondorf构造了一系列扩展, 它们处理Scheme的一个高阶子集, 包括受限的副作用 "
      (Cites 28 27 29) ". 见本书" (SecRef "10") ".")
   (P "最近, Sergei Romanenko开发了一个类似Similix的系统, 名为" (Em "Semilux")
      ", 供个人计算机使用.")
   (P "Gomard和Jones描述了一个针对应用的无类型按值调用lambda演算的可自应用的部分求值器 "
      (Cites 102 106) ". 见本书" (SecRef "8") ".")
   (P "Mogensen为纯无类型lambda演算开发了一个可自应用的部分求值器, 它不局限于按值调用归约 "
      (Cites 191) ". Bondorf, Danvy, Gomard, Jones和Mogensen给出了一次关于高阶语言的可自应用部分求值的联合讨论 "
      (Cites 133) ".")
   (SSec "18.2.3" "Refal, 超编译, 以及项重写系统")
   (P "Turchin的" (Em "Refal") "语言是为程序的符号操纵而设计的, 而一个Refal程序是一种项重写系统. 通过"
      (Em "驱动") "操作, 一个带有部分输入的Refal程序可以被展开成一个由" (Em "格局")
      " (项) 和转移构成的图, 其中转移标记以" (Em "赋值") " (替换) 和" (Em "收缩") " (匹配). "
      (Em "超编译") "的目的是控制驱动过程, 使得所得到的图是有限的. 这是通过选取一个有限的"
      (Em "基本格局") "的集合, 并" (Em "泛化") "所有的格局以匹配基本格局来完成的 "
      (Cites 264 267 268 269 270)
      ". 因此, Refal中的超编译和泛化与部分求值有很强的联系, 而超编译已被用来特化和变换算法, "
      "例如Glück和Turchin的工作 " (Cites 100) ". 见本书" (SecRef "17.4") ".")
   (P "Bondorf为项重写系统构造了一个部分求值器, 所用的方法与先前用于函数式语言的方法更为相似 "
      (Cites 26) ".")
   (SSec "18.2.4" "Prolog和逻辑程序设计语言")
   (P "Komorowski开创了" (Em "Prolog") "的部分求值 " (Cites 151 152)
      ". Venken表明了可以由一个Prolog元解释器开发出一个部分求值器 " (Cites 272 273) ".")
   (P "许多后续的关于Prolog的各种子集的部分求值的工作都采取了这种方法. 这包括Takeuchi和Furukawa "
      (Cites 260) ", Fujita " (Cites 88) ", Fuller " (Cites 89 90 91) ", Gallagher " (Cites 95 96)
      ", Kursawe " (Cites 157) ", Chan和Wallace " (Cites 44) ", Lakhotia和Sterling " (Cites 159)
      ", Bugliesi, Rossi, Lamma和Mello " (Cites 38 39) ", Bossi, Cocco和Dulli " (Cites 35)
      ", 以及Benkerimi和Lloyd " (Cites 20) ".")
   (P "Sahlin为完整的Prolog构造了一个实用的 (但不是可自应用的) 部分求值器 " (Cites 235 236) ".")
   (P "Lam和Kusalik的一份报告比较了五个针对纯Prolog的部分求值器, 它们分别由Fujita, Kursawe, Lakhotia, "
      "Levi和Sardu, 以及Takeuchi构造 " (Cites 160) ".")
   (P "Komorowski建议以术语" (Em "部分演绎") "来称呼纯逻辑程序设计语言的部分求值 " (Cites 153)
      ". Lloyd和Shepherdson对声明式语义以及过程式语义都给出了一个形式定义 " (Cites 174)
      ". Sahlin建议以术语" (Em "部分求值") "来称呼对Prolog程序的处理, "
      "这样的程序可能具有非逻辑的特性和副作用, 并给出了一个定义 " (Cites 236) ".")
   (P "Bondorf, Frauendorf和Richter描述了第一个针对一个Prolog子集的自动的可自应用的部分求值器, "
      "其中包括一个绑定时间分析 " (Cites 33)
      ". Bondorf和Mogensen随后为Prolog的一个更大的子集构造了一个更强的可自应用的部分求值器, "
      "但是没有自动的绑定时间分析 " (Cites 34) ". 见本书" (SecRef "9") ".")
   (SSec "18.2.5" "面向对象语言")
   (P "Steensgaard和Marquard为一个面向对象的命令式语言构造了一个部分求值器 " (Cites 178) ".")
   (P "Khoo和Sundaresh使用Consel的部分求值器Schism来编译一个面向对象语言中的继承, "
      "从而消除了所有的方法查找 " (Cites 148) ".")
   (Sec "18.3" "原理和技术")
   (SSec "18.3.1" "多变特化")
   (P "如果在一种特化技术中, 特化的程序中的数个程序点可以对应于原本程序中的一个程序点, 那么这种技术被称为"
      (Em "多变特化") ". 根据Bulyonkov " (Cites 40 41) ", 这个术语应归功于Itkin " (Cites 125)
      ". Ershov " (Cites 81) " 和Jones " (Cites 130)
      " 也讨论了多变特化. 它通常是顺序地实现的, 即计算从初始的特化的程序点可达的特化的程序点的集合. "
      "Consel和Danvy展示了如何在具有共享内存的并行体系结构上完成此事 " (Cites 55) ".")
   (SSec "18.3.2" "绑定时间分析")
   (P "部分求值中的第一个" (Em "绑定时间分析")
      " (针对一个一阶语言, 具有原子的绑定时间值) 是由Jones, Sestoft和Søndergaard于1984年开发的 "
      (Cites 135) ", 并由Sestoft描述于 " (Cites 245) ". 本书" (SecRef "5.2")
      "呈现的本质上就是那个绑定时间分析.")
   (P "Mogensen设计了针对" (Em "部分静态") "数据结构的绑定时间分析的方法 " (Cites 187)
      ", 以及针对多态类型的高阶语言的绑定时间分析的方法 " (Cites 188 189) ".")
   (P "Launchbury使用domain投影研究了数据结构的绑定时间分析 (针对一个一阶语言), "
      "这给出了部分静态结构的一种非常自然的形式化 " (Cites 164 165 166 167 168)
      ". 见本书" (SecRef "15.4") ".")
   (P "Hunt和Sands使用部分等价关系 (" (Q "per") ") 而非投影, "
      "形式化了针对部分静态数据结构和高阶函数的绑定时间分析 " (Cites 122) ".")
   (P "Bondorf使用一个闭包分析为Similix部分求值器构造了一个针对 (高阶, 动态类型的) Scheme的绑定时间分析 "
      (Cites 28) ". Consel描述了一个针对 (高阶, 动态类型, 纯的) Scheme中的部分静态结构的绑定时间分析, "
      "它不要求一个单独的闭包分析 " (Cites 53)
      ". Rytz和Gengler描述了一个针对Similix的多变的绑定时间分析 " (Cites 233) ".")
   (P "针对lambda演算的各种变体的绑定时间分析的类型系统由Nielson和Nielson " (Cites 199 202)
      " 以及Schmidt " (Cites 242)
      " 描述. Gomard为lambda演算的绑定时间分析给出了一个更简单的类型系统和一个推断算法 " (Cites 102 104)
      ". Andersen和Mossin研究了Bondorf的Similix所需要的对Gomard的类型系统的 (有些复杂的) 扩展 "
      (Cites 12) ". Henglein为Gomard的类型系统给出了一个高效的推断算法 " (Cites 114) ".")
   (SSec "18.3.3" "自动的元数提升")
   (P (Em "元数提升") "是将一个变量替换为数个变量, 其中每个都持有原本变量的某个组成部分. "
      "用于元数提升的手工注解在 " (Cites 245) " 中提出, 在那里这个过程被称为" (Em "变量拆分") ".")
   (P "自动的元数提升在Mogensen关于部分静态结构的工作中得以实现 " (Cites 187) ".")
   (P "Sergei Romanenko创造了术语" (Q "元数提升") " " (Cites 227) ", 并在 " (Cites 228)
      " 中描述了一个一阶函数式语言中的元数提升的分析和变换. "
      "Steensgaard和Marquard使用一个闭包分析将Romanenko的方法扩展到了一个高阶函数式语言 "
      (Cites 253) ".")
   (SSec "18.3.4" "调用展开")
   (P "大多数关于自动的部分求值器的论文都讨论了如何在部分求值期间控制调用的展开. "
      "Sestoft给出了函数式环境中的调用展开的一个讨论 " (Cites 246)
      ", 而Bondorf和Danvy对此进行了改进 " (Cites (list 32 "第5节"))
      ". Fuller " (Cites 89) ", Lakhotia " (Cites 158) ", 以及Bruynooghe, de Schreye和Martens "
      (Cites 37) " 讨论了如何在逻辑程序的部分求值期间避免无限展开.")
   (SSec "18.3.5" "绑定时间改进")
   (P "Nielson和Nielson " (Cites 203 204) ", Holst和Hughes " (Cites 119)
      ", Holst和Gomard " (Cites 118) ", 以及Jørgensen " (Cites 139)
      " 讨论了绑定时间改进的各种技术.")
   (P "Consel和Danvy表明, (在部分求值之前) 将主体程序变换为延续传递风格, "
      "会 (在部分求值期间) 给出静态和动态数据之间的更好的分离 " (Cites 56)
      ". 后来Bondorf在Similix部分求值器上的工作达成了一些相同的效果, 而无需事先对主体程序进行变换 "
      (Cites 31) ". 见本书" (SecRef "10.5") ".")
   (SSec "18.3.6" "部分求值的有效性")
   (P "Nielson建议根据剩余程序的" (Q "归约程度") "来为部分求值器排序 " (Cites 199)
      ". Hansen给出了用以推理效率改进的另一个框架 " (Cites 111)
      ", 而Malmkjær展示了如何预测剩余程序的形式 " (Cites 177)
      ". Andersen和Gomard给出了一种估计由部分求值达成的加速的简单方法 " (Cites 11)
      ". 见本书" (SecRef "6") ".")
   (SSec "18.3.7" "在线和离线部分求值")
   (P "上面提到的大多数可自应用的部分求值器都使用离线技术, "
      "但是Glück表明了可以构造一个不需要绑定时间分析的可自应用的部分求值器 "
      (Cites (list 98 "第3节")) ".")
   (P "与之相对, 当效率, 简单性, 或者对静态数据的最大程度的利用被认为比自应用更重要时, "
      "在线技术受到青睐.")
   (P "Ruf和Weise的数份报告和论文 " (Cites 230 231 232) ", 以及Ruf的学位论文 " (Cites 229)
      ", 讨论了在线和离线部分求值的优点. 亦见本书" (SecRef "7") ".")
   (Sec "18.4" "应用")
   (SSec "18.4.1" "句法分析器和模式匹配")
   (P "Dybkjær使用部分求值器" (Q "mix") "将Earley的一般的上下文无关句法分析器 " (Cites 72)
      " 特化于给定的上下文无关文法 " (Cites 70) ".")
   (P "Ershov和Ostrovski使用部分求值 (半自动地) 将一个一般的句法分析器特化为真实的编程语言的特定的句法分析器 "
      (Cites 85 207) ". Pagan在 " (Cites 212) " 中研究了 (手工) 特化句法分析器的效果.")
   (P "Emanuelson将一个一般的模式匹配算法特化为针对一个给定模式的高效的算法 " (Cites 73 74)
      ". Danvy " (Cites 66) " 和Jørgensen " (Cites 138)
      " 独立地通过对一个一般的模式匹配器进行部分求值而得到了对多个备选模式的非常高效的匹配.")
   (P "Consel和Danvy使用部分求值从一个朴素的模式匹配算法推导出了高效的Knuth–Morris–Pratt模式匹配算法 "
      (Cites 54) ". Smith将那项工作扩展到了其他领域中的匹配 " (Cites 252) ".")
   (SSec "18.4.2" "程序的变换和推导")
   (P "Jørring和Scherlis的" (Em "分阶段变换") "基于数据的可用性将计算划分成阶段, "
      "它与部分求值密切相关 " (Cites 141)
      ". Kröger " (Cites 155) ", Kursawe " (Cites 156) " 和Hannan " (Cites 109)
      " 在编译器和抽象机 (或者说, 运行时系统) 的推导中使用了类似的技术. "
      "这种分阶段的另一个例子是Consel和Danvy由一个进行类型检查的解释器推导出一个编译时类型检查器 "
      (Cites 57) ".")
   (P "Gallagher " (Cites 94) ", Codish和Shapiro " (Cites 50) ", 以及Sakama和Itoh " (Cites 237)
      " 将部分求值用于逻辑程序的变换.")
   (SSec "18.4.3" "编译和编译器生成")
   (P "许多已经提到的关于部分求值的工作强调其在编译和编译器生成中的使用.")
   (P "Kahn和Carlsson实际应用了这种技术, 通过对一个用Lisp编写的Prolog解释器进行部分求值来将Prolog编译成Lisp "
      (Cites 145) ". Kahn和Carlsson只生成目标程序, 而Consel和Khoo则更进一步, "
      "生成了一个从Prolog到Scheme的独立的编译器 " (Cites 59)
      ". 类似地, Jørgensen生成了一个从Miranda的一个子集到Scheme的编译器 " (Cites 139 140) ".")
   (P "当一个(元)解释器被用来以所谓的嵌入式语言扩展一个编程语言时, 就出现了一种特殊的情形. "
      "元解释器的部分求值达成了嵌入式语言的编译, 并去除了元解释的开销. "
      "在Lisp世界中, Emanuelson和Haraldsson使用了这种做法 " (Cites 75 113) ".")
   (P "在逻辑程序设计社区中, 元解释器的使用非常流行, 而许多种类的元解释器的部分求值已由Safra和Shapiro "
      (Cites 234) ", Sterling和Beer " (Cites 254 255) ", Takeuchi和Furukawa " (Cites 259 260)
      ", Levi和Sardu " (Cites 172) ", Coscia " (Cites 62) ", Venken " (Cites 272) ", Huntbach "
      (Cites 123) ", Owen " (Cites 208) ", 以及Glück " (Cites 99) " 研究.")
   (SSec "18.4.4" "增量计算")
   (P "Lombardi自1960年代起的关于增量计算的工作 " (Cites 175 176)
      " 最近由Sundaresh和Hudak重新拾起 " (Cites 257 258) ".")
   (SSec "18.4.5" "人工智能")
   (P "Kahn " (Cites 144) " 以及Van Harmelen和Bundy " (Cites 271)
      " 讨论了部分求值和人工智能之间的关系.")
   (SSec "18.4.6" "科学计算中的程序特化")
   (P "自动程序特化的工作的早期例子由Gustavson等人 " (Cites 107) " 以及Goad " (Cites 101)
      " 提供. 然而, 这些作者并没有将自己与部分求值范式联系起来.")
   (P "通过部分求值来特化一般的科学计算算法可以带来相当大的节省. "
      "Mogensen将其用于光线追踪 " (Cites 186) ", Berlin和Weise将其用于行星轨道的计算 " (Cites 21 22)
      ", Jacobsen将其用于神经网络训练 " (Cites 126) ".")
   (Sec "18.5" "与部分求值相关的其他主题")
   (SSec "18.5.1" "程序变换")
   (P "手工的程序变换, 或者使用重写系统的符号求值, 多年以来一直被用于程序的优化或改进. "
      "与这些方法相对, 部分求值涉及一种应用这些变换的自动的" (Em "策略") ".")
   (P "McCarthy大概是第一个给出程序变换规则的人, 其形式是程序短语之间的可证明的等价 " (Cites 180) ".")
   (P "Boyer和Moore则反过来进行: 他们本质上是通过使用有效的变换或者说" (Q "部分求值")
      " (例如展开和简化) 来证明程序等价 " (Cites 36) ".")
   (P "Burstall和Darlington将变换规则分类为" (Em "定义") ", " (Em "实例化") ", " (Em "展开") ", "
      (Em "折叠") ", " (Em "抽象") ", 以及" (Em "定律") " (例如结合律) " (Cites 43) ".")
   (P "Bird由一个朴素的模式匹配算法手工推导出Knuth–Morris–Pratt模式匹配算法, "
      "这是使用部分求值的那些推导的先驱 " (Cites 23) ".")
   (P "Scherlis使用另一套变换规则, 通过特化和消除不需要的计算来改进程序 " (Cites 238 239)
      ". 作为例子, Scherlis由上下文无关文法的" (Q "推导出") "关系系统地开发出了Earley的句法分析算法.")
   (P "Wand " (Cites 276) " 和Wegbreit " (Cites 280)
      " 讨论了使得程序变换更加自动和系统的方法.")
   (SSec "18.5.2" "通过程序变换进行编译")
   (P "第一次由解释器手工推导出编译器大概是由F. Lockwood Morris给出的 " (Cites 193)
      ". 这样的推导也由Pagan " (Cites 209 210 213) ", Wand " (Cites 277 278)
      ", 以及Mazaher和Berry " (Cites 179)
      " 研究过. Pagan建议在编译器课程中将编译器推导用作教学辅助手段 " (Cites 211) ".")
   (SSec "18.5.3" "句法分析器生成系统")
   (P "存在数个由文法自动生成句法分析器的系统. "
      "这些生成器中所发生的事情可以看成是将一个一般的句法分析器特化于一个给定的具体文法, "
      "但是它们的作者通常并不这样看待它们. Johnson的Yacc (代表" (Q "Yet Another Compiler-Compiler")
      ") 大概是最著名的LALR(1)句法分析器生成器 " (Cites 3 128) " 和 " (Cites (list 4 "第4.9节")) ".")
   (P "句法分析器生成系统将" (Q "语义动作") "的设计和编码留给用户, "
      "这些动作在句法分析期间的某些时刻被执行. "
      "语义动作负责符号表操作, 代码生成, 以及类似的编译时任务. "
      "由属性文法生成编译器是朝向自动生成语义动作的一步. "
      "Kastens和他的小组构造了一个由属性文法生成特化的句法分析器和属性求值器的系统 " (Cites 146) ".")
   (SSec "18.5.4" "编译器生成系统")
   (P "句法分析和语义动作的进一步整合导向真正的编译器生成器, "
      "其中用户以某种定义语言来指定一个编程语言的语义. "
      "编译器生成器由该规范构造出一个句法分析器和语义动作, 而无需用户的协助. "
      "这更接近于以部分求值完成的那种编译器生成. 一个关于" (Em "语义导向的编译器生成")
      "的论文集见于 " (Cites 129) ".")
   (P "人们已经提出了数个由各种语言规范生成编译器的系统. Mosses构造了一个名为"
      (Q "Semantics Implementation System") "或者说" (Q (Em "SIS"))
      "的系统, 用于将指称语义规范转变为编译器 " (Cites 194 195)
      ". 编译一个程序的办法是, 构建 (指称语义风格的) 语言定义和源程序的符号复合, "
      "然后将其归约为一个lambda项, 而这就是目标程序. 然而, 编译出来的程序非常慢.")
   (P "Gaudel的系统" (Em "Perluette") "主要负责编译的句法方面 " (Cites 97)
      ". Jones和Schmidt的编译器生成器 (和Mosses的SIS一样) 基于自动的符号复合. "
      "一个特定语言的 (基于lambda演算的) 定义与从lambda演算到机器代码的一个一般的编译进行复合; "
      "其结果然后通过符号归约加以简化 " (Cites 134 240) ".")
   (P "Christiansen和Jones构造了一个名为" (Em "CERES")
      "的系统, 它进一步发展了语言定义的符号复合的想法 " (Cites 46)
      ". Tofte注意到编译器生成可以被视为编译的一种特殊情形, 并使得CERES可以自生成 " (Cites 262) ".")
   (P "Paulson的系统可以编译和执行由所谓的语义文法定义的语言, "
      "而语义文法是一种指定了语言的静态和动态方面的属性文法 " (Cites 214 215)
      ". 更近的工作包括Pleban " (Cites 218) " 和Lee " (Cites 170 171) " 的工作.")
   (Ch "A" "可自应用的Scheme0特化器")
   (P "本附录描述了一个针对Scheme0的简单的可自应用的特化器, Scheme0是" (SecRef "5")
      "中呈现的Scheme的一阶纯子集. 这些文件可以按" (SecRef "5.6") "中所解释的以电子方式取得.")
   (P "Scheme0特化器已在Chez Scheme, xscheme, Yale T Scheme, 以及TI PC Scheme 2.0上测试过. "
      "此外, 它应该能在任何大致遵循IEEE Scheme标准, 并且还具有一个" (Code "eval")
      "函数的Scheme系统 (例如MIT Scheme和elk) 上工作. 对于Yale T Scheme和MIT Scheme, 你可能不得不重新定义文件"
      (Code "\"scheme0.ss\"") "中的函数" (Code "s0eval") ".")
   (Sec "A.1" "使用Scheme0特化器")
   (SSec "A.1.1" "加载特化器")
   (P (Ul (Li "启动你的Scheme系统")
          (Li "键入" (Code "(load \"scheme0.ss\")"))
          (Li "键入" (Code "(create)"))))
   (SSec "A.1.2" "Scheme0特化器中的主要函数")
   (P "我们使用以下记号:")
   (CTable
    (Row (Code "program") "是一个普通的Scheme0程序")
    (Row (Code "annprogram") "是一个带注解的 (双层的) Scheme0程序")
    (Row (Code "sdpattern") (Span "是一个参数绑定时间" (Code "S") "和" (Code "D") "的元组"))
    (Row (Code "division") "是一个 (可能多变的) 划分")
    (Row (Code "staticinputs") "是一个静态参数值的元组"))
   (P "由加载" (Code "scheme0.ss") "并执行" (Code "(create)")
      "所定义的主要函数的效果和用法描述如下. 普通的和带注解的Scheme0程序的精确句法描述于"
      (SecRef "A.2") ".")
   (Funs
    (Fun "(monodiv program sdpattern)"
         "对主体程序" (Code "program") "进行单变的绑定时间分析, 给定其目标函数的绑定时间"
         (Code "sdpattern") ". 返回所得到的 (单变的) 划分.")
    (Fun "(polydiv program sdpattern)"
         "类似于" (Code "monodiv") ", 但是进行多变的绑定时间分析. 返回所得到的 (多变的) 划分.")
    (Fun "(annotate program division)"
         "根据 (单变的或多变的) " (Code "division") "为Scheme0程序" (Code "program")
         "加注解. 对于多变的划分, 可能会为每个函数制作数个副本. "
         "返回带注解的 (双层的) Scheme0程序, 或者报告" (Code "division") "不是同余的.")
    (Fun "(monotate program sdpattern)"
         "给定目标函数的绑定时间" (Code "sdpattern") ", 对" (Code "program")
         "进行单变的绑定时间分析和加注解. 返回带注解的 (双层的) Scheme0程序.")
    (Fun "(polytate program sdpattern)"
         "类似于" (Code "monotate") ", 但是执行多变的绑定时间分析和加注解. 返回带注解的 (双层的) Scheme0程序.")
    (Fun "(spec annprogram staticinputs)"
         "将带注解的" (Code "annprogram") "相对于静态参数值的列表" (Code "staticinputs")
         "进行特化. 返回剩余Scheme0程序.")
    (Fun "(monope program sdpattern staticinputs)"
         "对" (Code "program") "进行单变的绑定时间分析和加注解, 然后将其相对于给定的静态输入"
         (Code "staticinputs") "进行特化. 返回剩余Scheme0程序.")
    (Fun "(polype program sdpattern staticinputs)"
         "类似于" (Code "monope") ", 但是进行多变的绑定时间分析和加注解. 返回剩余Scheme0程序.")
    (Fun "(make f program)"
         "将" (Code "program") "从Scheme0转换为Scheme, 并定义一个Scheme函数" (Code "f")
         "来调用转换后的程序. 返回名字" (Code "f") ". 副作用: 定义函数" (Code "f")
         ". 这用于执行 (剩余) Scheme0程序.")
    (Fun "(scheme program)"
         "将" (Code "program") "从Scheme0转换为Scheme, 可能重命名函数. "
         "返回一个Scheme函数定义的列表. 这用于研究剩余Scheme0程序.")
    (Fun "onlineunfolding"
         "全局的布尔变量. 如果为" (Code "#t") ", 那么" (Code "annotate") "给出如" (SecRef "5.5")
         "所示的即时调用展开; 如果为" (Code "#f") ", 那么只有不带动态参数的调用会被展开. 默认值是"
         (Code "#t") "."))
   (SSec "A.1.3" "提示, 以及对于输入的要求")
   (P "目标函数绝不能 (被程序中的另一个函数) 以不同于绑定时间分析时所指定的绑定时间模式调用. "
      "对于单变的分析, 这可以放宽: 它不能以并不小于给定的绑定时间的绑定时间被调用. "
      "对于多变的分析: 它不能以" (Em "确实") "小于给定的绑定时间的绑定时间被调用.")
   (P "注意, 所有的剩余程序都恰好接受一个输入: 动态参数值的列表.")
   (Sec "A.2" "Scheme0特化器中的数据结构")
   (SSec "A.2.1" "Scheme0程序的表示")
   (P "其句法紧密遵循" (FigRef "5.1") "中给出的句法, 因此一个程序必须至少有一个定义, "
      "而函数定义可以有零个或更多的参数."
      (CodeB "program ::= (def ... def)
def     ::= (define (funcname var ... var) exp)
exp   ::= ()
        | number
        | var
        | (quote S-expression)
        | (if exp exp exp)
        | (call funcname exp ... exp)
        | (op basefunction exp ... exp)")
      "变量是Scheme符号, 也就是说, 不同于" (Code "()")
      "的非数值原子. 函数名也可以是简单的Scheme符号, 但是在剩余程序中, 一个函数名是一个序对"
      (Code "(annotatedname . staticvalues)")
      ", 由一个带注解的函数名和这个变体的函数的静态参数的值构成. "
      "带注解的函数名就是在交给特化器的带注解的主体程序中所见的那些 (见下文).")
   (SSec "A.2.2" "双层Scheme0程序的表示")
   (P "带注解的 (或者说, 双层的) Scheme0程序的句法与" (FigRef "5.5") "中给出的非常接近."
      (CodeB "program ::= (def ... def)
def     ::= (define (funcname (var ... var) (var ... var)) exp)
exp   ::= ()
        | number
        | var
        | (quote S-expression)
        | (ifs exp exp exp)
        | (ifd exp exp exp)
        | (calls funcname (exp ... exp) (exp ... exp))
        | (calld funcname (exp ... exp) (exp ... exp))
        | (ops basefunction exp ... exp)
        | (opd basefunction exp ... exp)
        | (lift exp)")
      "变量如上是一个Scheme符号, 但是一个函数名必须具有以下形式:"
      (CodeB "((f . dynvaroccs) . sdpattern)")
      "这里" (Code "f") "是来自Scheme0主体程序的一个函数名; " (Code "dynvaroccs") "是一个由"
      (Code "f") "的动态参数的出现次数构成的列表; 而" (Code "sdpattern") "描述了 (这个变体的) "
      (Code "f") "的参数的绑定时间. 因此, " (Code "f") "是一个Scheme符号; " (Code "dynvaroccs")
      "是一个由" (Code "0") ", " (Code "1") "或" (Code "2") "构成的列表, 其中" (Code "2")
      "代表任何大于1的数字; 而" (Code "sdpattern") "是一个由" (Code "S") "和" (Code "D") "构成的列表.")
   (P (Code "sdpattern") "部分用来区分" (Code "f") "的各个绑定时间变体 (并且也出现在单变地加了注解的程序中). "
      (Code "dynvaroccs") "部分用来避免在可能导致非平凡的 (非变量的) 动态参数表达式的重复时展开对"
      (Code "f") "的静态调用. 原则上, 这个部分可以在特化期间计算 (在这种情况下它不必是函数名的一部分), "
      "但是这将招致不必要的重复计算, 因此我们选择在给程序加注解时计算它.")
   (SSec "A.2.3" "划分的表示")
   (P "一个" (Code "division") "是一个列表"
      (Code "((fun" (Sub "1") " . sdpatterns" (Sub "1") ") ... (fun" (Sub (I "n"))
            " . sdpatterns" (Sub (I "n")) "))")
      " {译注: 原文最后一个元素写作" (Code "(fun" (Sub (I "n")) " ... sdpatterns" (Sub (I "n")) ")")
      ", 应为笔误}, 它为每个函数关联了一个sdpattern的列表. "
      "每个sdpattern的列表以非递减的顺序排序 (这个序是偏序).")
   (P "这种格式既适用于多变的划分, 也适用于单变的划分: 在一个单变的划分中, sdpattern的列表恰有一个元素. "
      "如果对应的函数从未被调用, 那么该列表也可以是空的.")
   (Sec "A.3" "Scheme0特化器的各个组件")
   (P "文件" (Code "scheme0.ss") "定义了句法缩写和用于实验的主要函数."
      (CodeB "; File \"scheme0.ss\" -- Global definitions and syntactic shorthands
; Partial evaluator for first order functional language

; Syntactic sugar for Scheme0.  Format: list of triples (abbrev var term),
; meaning: expand (abbrev e) into  term  with  e  substituted for  var .

(define sugars '(
; Select from e == (tag e1 e2 e3 ...)
    (tag e (hd e))
    (e1 e  (hd (tl e)))
    (e2 e  (hd (tl (tl e))))
    (e3 e  (hd (tl (tl (tl e)))))
; Select from e == (call funname sfunargs dfunargs)
    (funname  e (hd (tl e)))
    (sfunargs e (hd (tl (tl e))))
    (dfunargs e (hd (tl (tl (tl e)))))
; Select from e == (call/op funname . callargs)
    (callargs e (tl (tl e)))
; Select from def == (define (name svar dvar) body)
    (name def (hd (hd (tl def))))
    (svar def (hd (tl (hd (tl def)))))
    (dvar def (hd (tl (tl (hd (tl def))))))
    (body def (hd (tl (tl def))))
; Select from def == (define (name . var) body)
    (var def (tl (hd (tl def))))
; Introducing Scheme0 base operation shorthands
    (hd e (op car e))
    (tl e (op cdr e))
))

; Desugar: From sugared Scheme0 to plain Scheme0, using the \"sugars\" table

(define (desugar program)
   (define (desug e sub)
      (if (or (null? e) (number? e)) e
      (if (atom? e) (let ((var-term (assoc e sub)))
                       (if var-term (cdr var-term) e))
      (if (equal? (car e) 'quote) e
      (if (equal? (car e) 'if)
          (cons 'if (desug* (cdr e) sub))
      (if (member (car e) '(call op))
          (cons (car e) (cons (funname e) (desug* (callargs e) sub)))
      (if (equal? (car e) '::)
          (list 'op 'cons (desug (e1 e) sub) (desug (e2 e) sub))
      (if (equal? (car e) 'list)                ; (list e1 e2 ... en)
          (foldr (lambda (e lst) (list 'op 'cons (desug e sub) lst))
                 () (cdr e))
      (if (equal? (car e) 'slet)                ; (slet (var exp) body)
          (desug (caddr e)
                 (cons (cons (caadr e) (desug (cadadr e) sub)) sub))
      ; else it must be an abbreviation
          (let ((expansion (assoc (car e) sugars)))
             (if expansion
                 (let ((var (cadr expansion))
                       (term (caddr expansion)))
                    (desug (desug term (cons (cons var (cadr e)) sub)) sub))
                 (error 'desugar \"Unknown operator or macro: ~s\" (car e))
                 )))))))))))
   (define (desug* es sub) (map (lambda (e) (desug e sub)) es))
   (define (desugardef def)
      (list 'define (cons (name def) (var def)) (desug (body def) ())))
   (map desugardef program)
)

; Define Scheme functions corresponding to abbreviations
(define (sugartoscheme abbrevtriple)
   (let ((abbrev (car   abbrevtriple))
         (var    (cadr  abbrevtriple))
         (term   (caddr abbrevtriple)))
      (list 'define (list abbrev var)
            (if (and (pair? term) (equal? (car term) 'op)) (cdr term) term)
)))

; Convert plain Scheme0 programs to Scheme, possibly renaming functions

(define (scheme program)
  (define (rename fn)
     (define (variant f)
        (let ((original (car (car f))) (btvariant (cdr f)))
           (foldl string-append \"\"
                  (map symbol->string (cons original (cons '* btvariant))))))
     (define (gi f vs defs)
        (if defs
            (let ((fvs (name (car defs))))
               (if (equal? f (car fvs))
                   (if (equal? vs (cdr fvs))
                       1
                       (+ 1 (gi f vs (cdr defs))))
                   (gi f vs (cdr defs))))
            (error 'rename \"Unknown function: ~s\" (cons f vs))))
     (if (atom? fn)
         fn
         (let ((f (car fn)) (vs (cdr fn)))
            (string->symbol
             (string-append (variant f) \"-\"
                            (number->string (gi f vs program)))))))
  (define (schdef def)
    (list 'define
          (cons (rename (name def)) (var def))
          (schexp (body def))))
  (define (schexp e)
    (if (null? e)   e
    (if (number? e) e
    (if (atom? e)   e
    (if (equal? (tag e) 'quote) e
    (if (equal? (tag e) 'if)
        (list 'if (schexp (e1 e)) (schexp (e2 e)) (schexp (e3 e)))
    (if (equal? (tag e) 'call)
        (cons (rename (funname e)) (map schexp (callargs e)))
    (if (equal? (tag e) 'op)
        (cons (funname e) (map schexp (callargs e)))
        (error 'scheme \"Illegal Scheme0 expression: ~s\" e)))))))))
  (map schdef program)
)

(define (reorder parameters sdpattern)
  (if parameters
      (let ((pspd (reorder (cdr parameters) (cdr sdpattern))))
        (if (equal? (car sdpattern) 'S)
            (cons (cons (car parameters) (car pspd)) (cdr pspd))
            (cons (car pspd) (cons (car parameters) (cdr pspd)))))
      (cons () ())
))

; General auxiliary functions

(define (foldl f a bs) (if bs (foldl f (f a (car bs)) (cdr bs)) a))
(define (foldr f a bs) (if bs (f (car bs) (foldr f a (cdr bs))) a))
(define (all bs) (if bs (and (car bs) (all (cdr bs))) 't))

(define (s0sort leq? xs)
   (define (insert x xs)
      (if xs
          (if (leq? x (car xs))
              (cons x xs)
              (cons (car xs) (insert x (cdr xs))))
          (list x)))
   (foldr insert () xs)
)

(define (number->string n)      ; Works only for strictly positive n
   (define (num->str n digits)
      (if (equal? n 0)
          digits
          (num->str (quotient n 10)
                    (cons (integer->char (+ 48 (remainder n 10))) digits))))
   (list->string (num->str n ()))
)

; *** Eval is not standard Scheme.  Redefine to suit your Scheme version ***

; For Chez Scheme, xscheme, TI PC Scheme, and elk:
 (define (s0eval schemeexpression) (eval schemeexpression))
; For Yale T Scheme:
; (define (s0eval schemeexpression) (eval schemeexpression scheme-env))

; Main variables and functions for experiments

(define onlineunfolding 't)

(define (create)
   (map s0eval (map sugartoscheme sugars))
   (load \"spec.ss\")
   (make 'spec specializer)
   (load \"annotate.ss\")
   (load \"analyse.ss\")
   (load \"subject.ss\")
)

(define (polytate program sdpat) (annotate program (polydiv program sdpat)))
(define (monotate program sdpat) (annotate program (monodiv program sdpat)))
(define (polype program sdpat vs0) (specialize (polytate program sdpat) vs0))
(define (monope program sdpat vs0) (specialize (monotate program sdpat) vs0))

(define (make nam residual)
   (let ((schemeprogram (scheme residual)))
   (let ((f (name (car schemeprogram))))
      (s0eval (cons 'define
                    (cons (cons nam 'args)
                          (append schemeprogram (list (list 'apply f 'args)))
))))))")
      "{译注: 按照这里的清单, " (Code "create") "通过" (Code "(make 'spec specializer)")
      "将特化器定义为Scheme函数" (Code "spec") ", 而" (Code "polype") "和" (Code "monope")
      "却调用了没有定义的" (Code "specialize") ", 应将其改为" (Code "spec") ".}")
   (P "文件" (Code "analyse.ss") "定义了绑定时间分析函数, 以及处理" (Code "division") "和"
      (Code "sdpattern") "的函数."
      (CodeB "; File \"analyse.ss\" -- Binding time analysis of Scheme0 programs
; Partial evaluator for first order functional language

; General (monovariant or polyvariant) binding time analysis

(define (finddivision program sdpattern update)
  (define (bv e vn vt division)
    (if (null? e)   division
    (if (number? e) division
    (if (atom? e)   division
    (if (equal? (tag e) 'quote) division
    (if (equal? (tag e) 'if)
        (bv (e1 e) vn vt (bv (e2 e) vn vt (bv (e3 e) vn vt division)))
    (if (equal? (tag e) 'call)
        (let ((argsdpat (map (lambda (e) (be e vn vt)) (callargs e))))
          (foldl (lambda (d e) (bv e vn vt d))
                 (update (funname e) argsdpat division bv)
                 (callargs e)))
    (if (equal? (tag e) 'op)
      (foldl (lambda (d e) (bv e vn vt d)) division (callargs e))
      (error 'bv '\"Illegal Scheme0 expression: ~s\" e)
      ))))))))
  (let ((def (car program)))
    (let ((division0 (list (cons (name def) (list sdpattern)))))
      (bv (body def) (var def) sdpattern division0)
)))

; Monovariant binding time analysis

(define (monodiv program sdpattern)
  (define (monoupdate f sdpat div0 bv)
     (define (monoupd div0)
        (if div0
            (let ((d1 (car div0)))
               (if (equal? f (car d1))
                   (let ((oldsdpattern (car (cdr d1))))
                      (cons (cons f (list (lub* sdpat oldsdpattern)))
                            (cdr div0)))
                   (cons d1 (monoupd (cdr div0)))))
            (list (cons f (list sdpat)))))
    (let ((div1 (monoupd div0)))
      (if (equal? div0 div1)
          div0
          (let ((def (lookupfun f program)))
            (bv (body def) (var def) (car (getsdpatterns f div1)) div1)
            ))))
  (finddivision program sdpattern monoupdate)
)

; Polyvariant binding time analysis

(define (polydiv program sdpattern)
  (define (polyupdate f sdpat div0 bv)
     (define (polyupd div0)
        (if div0
            (let ((d1 (car div0)))
               (if (equal? f (car d1))
                   (let ((oldsdpatterns (cdr d1)))
                      (if (member sdpat oldsdpatterns)
                          div0
                          (cons (cons f (append oldsdpatterns (list sdpat)))
                                (cdr div0))))
                   (cons d1 (polyupd (cdr div0)))))
            (list (cons f (list sdpat)))))
    (let ((div1 (polyupd div0)))
      (if (equal? div0 div1)
          div0
          (let ((def (lookupfun f program)))
            (bv (body def) (var def) sdpat div1)
            ))))
  (sortdivision (finddivision program sdpattern polyupdate))
)

; Returns S if e is static, D if e is dynamic.
; vn = variable names, vt = variable binding times

(define (be e vn vt)
   (if (null? e)   'S
   (if (number? e) 'S
   (if (atom? e) (lookupbt e vn vt)
   (if (equal? (tag e) 'quote) 'S
   (if (equal? (tag e) 'if)
       (lub (be (e1 e) vn vt)
            (lub (be (e2 e) vn vt) (be (e3 e) vn vt)))
   (if (equal? (tag e) 'call)
       (foldl lub 'S (map (lambda (e) (be e vn vt)) (callargs e)))
   (if (equal? (tag e) 'op)
       (foldl lub 'S (map (lambda (e) (be e vn vt)) (callargs e)))
       (error 'be '\"Illegal Scheme0 expression: ~s\" e)
))))))))

(define (lub t1 t2) (if (equal? t1 'D) 'D t2))

(define (lub* t1s t2s)
  (if t1s
      (cons (lub (car t1s) (car t2s))
            (lub* (cdr t1s) (cdr t2s)))
      ()
))

(define (sdpattern-leq sdpat1 sdpat2) (equal? sdpat2 (lub* sdpat1 sdpat2)))

(define (sortdivision division)
   (map (lambda (fun-sdpats)
           (cons (car fun-sdpats) (s0sort sdpattern-leq (cdr fun-sdpats))))
        division
))

(define (getsdpatterns f division)
  (let ((binding (assoc f division)))
    (if binding (cdr binding) ())
))

(define (lookupbt x xs vs)
  (if xs
      (if (equal? x (car xs))
          (car vs)
          (lookupbt x (cdr xs) (cdr vs)))
      (error 'lookupbt '\"Unknown variable: ~s\" x)
))"))
   (P "文件" (Code "annotate.ss") "定义了加注解的函数和出现计数函数."
      (CodeB "; File \"annotate.ss\" -- Annotation (mono- or polyvariant) of Scheme0 programs
; Partial evaluator for first order functional language

; Takes a Scheme0 program and a (possibly polyvariant) division; returns
; an annotated Scheme0 program or reports non-congruence of the division.

(define (annotate program division)
   (foldl append ()
          (map (lambda (def) (anndef def program division)) program)
))

(define (anndef def program division)
   (define (anndefversion sdpattern)
      (let ((xsxd (reorder (var def) sdpattern)))
         (list 'define
               (list (cons (cons (name def)
                                 (dynoccs (name def) sdpattern program))
                                 sdpattern)
                     (car xsxd)
                     (cdr xsxd))
               ((if (cdr xsxd) lift exp)
                (annexp (body def) (var def) sdpattern onlineunfolding)))))
   (define (annexp e vn vt unf)
     (if (null? e)   (cons e 'S)
     (if (number? e) (cons e 'S)
     (if (atom? e)   (cons e (lookupbt e vn vt))
     (if (equal? (tag e) 'quote) (cons e 'S)
     (if (equal? (tag e) 'if)
         (let ((ae1 (annexp (e1 e) vn vt unf)))
         (let ((ae2 (annexp (e2 e) vn vt (and unf (static ae1))))
               (ae3 (annexp (e3 e) vn vt (and unf (static ae1)))))
            (if (static ae1)
                (if (and (static ae2) (static ae3))
                    (cons (list 'ifs (exp ae1) (exp ae2) (exp ae3)) 'S)
                    (cons (list 'ifs (exp ae1) (lift ae2) (lift ae3)) 'D))
                (cons (list 'ifd (exp ae1) (lift ae2) (lift ae3)) 'D))))
     (if (equal? (tag e) 'call)
         (let ((aes (map (lambda (e) (annexp e vn vt unf)) (callargs e)))
               (f (funname e)))
         (let ((argsdpat (map cdr aes)))
         (let ((sdpattern (getleast argsdpat (getsdpatterns f division) f)))
         (let ((esed (reorder aes sdpattern))
               (dynvaroccs (dynoccs f sdpattern program)))
         (let ((es (car esed)) (ed (cdr esed)))
         (let ((staticcall (or (null? ed)
                               (and unf (nodup dynvaroccs (map exp ed))))))
           (cons (list (if staticcall 'calls 'calld)
                     (cons (cons f dynvaroccs) sdpattern)
                     (map exp es)
                     (map lift ed))
               (if (null? ed) 'S 'D))))))))
     (if (equal? (tag e) 'op)
         (let ((aes (map (lambda (e) (annexp e vn vt unf)) (callargs e))))
            (if (all (map static aes))
                (cons (cons 'ops (cons (funname e) (map exp aes))) 'S)
                (cons (cons 'opd (cons (funname e) (map lift aes))) 'D)))
         (error 'annotate \"Illegal Scheme0 expression: ~s\" e)
         ))))))))
   (map anndefversion (getsdpatterns (name def) division))
)

(define (dynoccs f sdpattern program)
   (let ((def (lookupfun f program)))
   (let ((vn (var def)))
   (let ((occs (count (body def) vn sdpattern (map (lambda (v) 0) vn))))
      (cdr (reorder occs sdpattern))
))))

; Count occurrences of all variables vn in e, giving a list of 0, 1, or 2,
; (meaning 0, 1, or >= 2) occurrences of the corresponding variable in vn.

(define (count e vn vt occurrences)
   (if (null? e) occurrences
   (if (number? e) occurrences
   (if (atom? e) (incvar e vn occurrences)
   (if (equal? (tag e) 'quote) occurrences
   (if (equal? (tag e) 'if)
       (if (equal? (be (e1 e) vn vt) 'S)
           (count (e1 e) vn vt (maxoccs (count (e2 e) vn vt occurrences)
                                        (count (e3 e) vn vt occurrences)))
           (count (e1 e) vn vt (count (e2 e) vn vt
                                      (count (e3 e) vn vt occurrences))))
   (if (or (equal? (tag e) 'call) (equal? (tag e) 'op))
       (foldl (lambda (occs e)(count e vn vt occs)) occurrences (callargs e))
       (error 'count \"Illegal Scheme0 expression: ~s\" e)
)))))))

(define (incvar x vn occurrences)
   (if vn
       (if (equal? x (car vn))
           (cons (if (equal? (car occurrences) 0) 1 2)
                 (cdr occurrences))
           (cons (car occurrences) (incvar x (cdr vn) (cdr occurrences))))
       (error 'incvar \"Unknown variable: ~s\" x)
))

(define (maxoccs occs1 occs2)
   (if occs1 (cons (max (car occs1) (car occs2))
                   (maxoccs (cdr occs1) (cdr occs2)))
       ()
))

(define (static ae) (equal? (cdr ae) 'S))

(define (exp ae) (car ae))

(define (lift ae) (if (static ae) (list 'lift (car ae)) (car ae)))

; Find least sdpattern in sdpatterns which is compatible with sdpat

(define (getleast sdpat sdpatterns f)
   (if sdpatterns
       (if (sdpattern-leq sdpat (car sdpatterns))
           (car sdpatterns)
           (getleast sdpat (cdr sdpatterns) f))
       (error 'annotate \"Incongruent division ~s at function ~s\" sdpat f)
))"))
   (P "文件" (Code "spec.ss") " {译注: 原文此处写作" (Code "specialize.ss")
      ", 但清单和" (Code "create") "中的文件名都是" (Code "spec.ss") "} 定义了特化器本身和它的辅助函数 ("
      (Code "successors") ", " (Code "diff") ", " (Code "lookupfun") ", " $..h ")."
      (CodeB "; File \"spec.ss\" -- The specializer written in Scheme0
; Partial evaluator for first order functional language

; The specializer itself, written in Scheme0.  Inputs: annotated Scheme0
; program and values of the static parameters.  Output: a Scheme0 program.

(define specializer (desugar '(

(define (specialize program vs0)
  (call complete (list (:: (name (hd program)) vs0)) () program)
)

(define (complete pending marked program)
  (if pending
      (call generate (hd pending) program pending marked program)
      ()
))

(define (generate fvs defs pending marked program)
  (if defs
      (slet (def (hd defs))
        (if (op equal? (name def) (hd fvs))
          (slet (evs  (call reduce (body def) (svar def) (tl fvs)
                            (dvar def) (dvar def) program))
                (slet (newmarked (:: fvs marked))
                      (call gen1 def evs fvs pending newmarked program)))
          (call generate fvs (tl defs) pending marked program)))
      (op error 'generate '\"Undefined function: ~s\" (hd fvs))
))

(define (gen1 def evs fvs pending newmarked program)
  (slet (newpending (op diff (op successors evs pending) newmarked))
  (slet (newdef     (list 'define (:: fvs (dvar def)) evs))
        (:: newdef (call complete newpending newmarked program))
)))

(define (reduce e xs vs xd vd p)
  (if (op null? e)    e
  (if (op number? e)  e
  (if (op atom? e)    (call lookupvar e xs vs xd vd)
  (if (op equal? (tag e) 'quote) (e1 e)
  (if (op equal? (tag e) 'ifs)
      (if (call reduce (e1 e) xs vs xd vd p)
          (call reduce (e2 e) xs vs xd vd p)
          (call reduce (e3 e) xs vs xd vd p))
  (if (op equal? (tag e) 'ifd)
      (list 'if (call reduce (e1 e) xs vs xd vd p)
                (call reduce (e2 e) xs vs xd vd p)
                (call reduce (e3 e) xs vs xd vd p))
  (if (op equal? (tag e) 'calls)
      (call docalls (op lookupfun (funname e) p) p
            (call reduce* (sfunargs e) xs vs xd vd p)
            (call reduce* (dfunargs e) xs vs xd vd p))
  (if (op equal? (tag e) 'calld)
      (:: 'call
          (:: (:: (funname e) (call reduce* (sfunargs e) xs vs xd vd p))
              (call reduce* (dfunargs e) xs vs xd vd p)))
 (if (op equal? (tag e) 'ops)
     (op evalbase (funname e) (call reduce* (callargs e) xs vs xd vd p))
 (if (op equal? (tag e) 'opd)
     (:: 'op  (:: (funname e) (call reduce* (callargs e) xs vs xd vd p)))
 (if (op equal? (tag e) 'lift)
     (list 'quote (call reduce (e1 e) xs vs xd vd p))
     (op error 'reduce '\"Illegal annotated Scheme0 expression: ~s\" e)
))))))))))))

(define (reduce* es xs vs xd vd p)
  (if es
      (:: (call reduce (hd es) xs vs xd vd p)
          (call reduce* (tl es) xs vs xd vd p))
      '()
))

(define (docalls def p args argd)
   (if (op nodup (tl (hd (name def))) argd)
       (call reduce (body def) (svar def) args (dvar def) argd p)
       (:: 'call (:: (:: (name def) args) argd))
))

(define (lookupvar x xs vs xd vd)
  (if xs
      (if (op equal? x (hd xs))
          (hd vs)
          (call lookupvar x (tl xs) (tl vs) xd vd))
      (call lookupvar x xd vd 'slam 'slam)
))
)))

; Auxiliary base functions for the specializer

(define (successors e s)
  (if (null? e)   s
  (if (number? e) s
  (if (atom? e)   s
  (if (equal? (tag e) 'quote) s
  (if (equal? (tag e) 'if)
      (successors (e1 e) (successors (e2 e) (successors (e3 e) s)))
  (if (equal? (tag e) 'call)
      (successors* (callargs e) (cons (funname e) s))
  (if (equal? (tag e) 'op)
      (successors* (callargs e) s)
      (error 'successors '\"Illegal Scheme0 expression: ~s\" e)
))))))))

(define (successors* es s) (foldl (lambda (s e) (successors e s)) s es))

(define (diff set1 set2)
  (if set1
      (if (member (car set1) set2)
          (diff (cdr set1) set2)
          (cons (car set1) (diff (cdr set1) set2)))
      ()
))

(define (nodup occs exps)
   (if occs
       (and (or (atom? (car exps)) (&lt; (car occs) 2))
            (nodup (cdr occs) (cdr exps)))
       't
))

(define (lookupfun f program)
  (if program
      (if (equal? f (name (car program)))
          (car program)
          (lookupfun f (cdr program)))
      (error 'lookupfun '\"Undefined function: ~s\" f)
))

(define (evalbase f args) (apply (s0eval f) args))"))
   ))
