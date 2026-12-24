#lang racket
(provide thunk:reconciling_abstraction_with_high_performance.html)
(require SMathML)
(define (WB . html*)
  `(span ((style
           "background-color: var(--code-fg); color: var(--code-bg);"))
         . ,html*))
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (CTable
      (Tr (Td x) ...)
      ...))))
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
(define (Url url) (Href url url))
(define (Cite id . html*)
  (apply Href (string-append "#ref-" id) html*))
(define (Bib id . html*)
  (keyword-apply Li '(#:attr*) `(((id ,(string-append "ref-" id)))) html*))
;figures (numbered per chapter in the original)
(define (FigRef id . html*)
  (apply Href (string-append "#" id) html*))
(define (Fig id title #:caption caption . html*)
  (Div #:attr* `((id ,id))
       (apply Div #:attr* '((style "text-align: center; overflow-x: auto;")) html*)
       (P #:attr* '((style "text-align: center;"))
          (B title ": ") caption)))
(define $Re:part (Mi "&Re;"))
(define $Im:part (Mi "&Im;"))
(define $prime (Mo "&prime;"))
(define $OverBrace (Mo "&OverBrace;"))
(define $UnderBrace (Mo "&UnderBrace;"))
(define (OverBrace x y) (^^ x (^^ $OverBrace y)))
(define (UnderBrace x y) (__ x (__ $UnderBrace y)))
(define $.
  (Mo "." #:attr* '((lspace "0") (rspace "0"))))
(define-infix*
  (&. $.))
(define (Cells . x*)
  (Mtable
   #:attr*
   '((frame "solid")
     (columnlines "solid"))
   (apply Mtr (map Mtd x*))))
(define $v_0^ (_^ $v $0 $prime))
(define $v_1^ (_^ $v $1 $prime))
(define (num->str x) (number->string (exact->inexact x)))
(define (:math x y #:anchor [anchor "middle"] #:w [w 160] #:h [h 24]
               #:transform [transform #f] . x*)
  (define x0 (case anchor (("start") x) (("end") (- x w)) (else (- x (/ w 2)))))
  (define justify (case anchor (("start") "flex-start") (("end") "flex-end") (else "center")))
  `(foreignObject ((x ,(num->str x0)) (y ,(num->str (- y (/ h 2))))
                   (width ,(num->str w)) (height ,(num->str h))
                   . ,(if transform `((transform ,transform)) '()))
                  (div ((style ,(string-append
                                 "display: flex; align-items: center; height: 100%; "
                                 "white-space: nowrap; justify-content: " justify)))
                       . ,x*)))
(define (stem-plot title color sample*)
  (define L 64) (define T 30) (define W 260) (define H 200)
  (define (sx i) (+ L (* W (/ (+ i 0.6) 7.2))))
  (define (sy v) (+ T (* H (/ (- 1.2 v) 1.3))))
  (define (line x1 y1 x2 y2 stroke)
    `(line ((x1 ,(num->str x1)) (y1 ,(num->str y1))
            (x2 ,(num->str x2)) (y2 ,(num->str y2)) (stroke ,stroke))))
  `(svg ((viewBox "0 0 340 286") (width "340") (font-size "14")
         (style "display: inline-block; margin: 0.5em; max-width: 100%; height: auto;"))
        (rect ((x ,(num->str L)) (y ,(num->str T)) (width ,(num->str W)) (height ,(num->str H))
               (fill "none") (stroke "currentColor")))
        ,(:math (+ L (/ W 2)) 14 #:w W title)
        ,(:math (+ L (/ W 2)) 274 #:w W "样本" $i)
        ,(:math 14 (+ T (/ H 2)) #:w H #:transform (format "rotate(-90 14 ~a)" (+ T (/ H 2)))
                "幅度")
        ,@(append*
           (for/list ((v (in-list '(0 0.2 0.4 0.6 0.8 1 1.2))))
             (list (line L (sy v) (+ L 5) (sy v) "currentColor")
                   (:math (- L 6) (sy v) #:anchor "end" #:w 40 (Mn (~a v))))))
        ,@(append*
           (for/list ((v (in-list sample*)) (i (in-naturals)))
             (list (line (sx i) (+ T H) (sx i) (+ T H -5) "currentColor")
                   (:math (sx i) (+ T H 14) #:w 30 (Mn (~a i)))
                   (line (sx i) (sy 0) (sx i) (sy v) color)
                   `(circle ((cx ,(num->str (sx i))) (cy ,(num->str (sy v))) (r "4")
                             (fill ,color))))))))
(define figure-3.1
  (Fig "figure-3.1" "图3.1" #:caption "原始的和滤波后的尖峰"
       (stem-plot "原始的冲激" "#2a6fdb" '(0 0 1 0 0 0 0))
       (stem-plot "滤波后的冲激" "#d33" '(0 0 0.5 0.3 0.2 0 0))))
(define figure-4.1
  (Fig "figure-4.1" "图4.1"
       #:caption (Span "数据布局: 结构体的数组" (Code "v") "与数组的结构体" (Code "v'"))
       (CTable
        (Tr (Td (Code "v: float cmplx array"))
            (Td (OverBrace (Cells (&. $v_0 $Re:part) (&. $v_0 $Im:part)) $v_0))
            (Td (OverBrace (Cells (&. $v_1 $Re:part) (&. $v_1 $Im:part)) $v_1))
            (Td $..c))
        (Tr (Td (Code "v': float array cmplx"))
            (Td (UnderBrace (: (Cells (&. $v_0^ $Re:part) (&. $v_1^ $Re:part)) $..c)
                            (&. $v^ $Re:part)))
            (Td (UnderBrace (: (Cells (&. $v_0^ $Im:part) (&. $v_1^ $Im:part)) $..c)
                            (&. $v^ $Im:part)))
            (Td "")))))
(define (front)
  (list
   (P "Oleg Kiselyov (日本东北大学). 原文标题为"
      (Q "Reconciling Abstraction with High Performance: A MetaOCaml approach")
      ", 发表于Foundations and Trends in Programming Languages, vol. 5, no. 1, "
      "第1&ndash;101页, 2018年. DOI: "
      (Href "https://doi.org/10.1561/2500000038" "10.1561/2500000038") ".")
   (H2 "翻译术语对照")
   (SimpleTable
    ("英文" "中文")
    ("metaprogramming / generative programming" "元编程 / 生成式编程")
    ("staging / staged / multi-stage" "分阶段 / 分阶段的 / 多阶段")
    ("staging annotation" "分阶段注解")
    ("present stage / future stage" "当前阶段 / 未来阶段")
    ("code value / code template" "代码值 / 代码模板")
    ("bracket / escape" "括号 / 逃逸")
    ("quote / quasi-quote / unquote / splice" "引用 / 准引用 / 反引用 / 拼接")
    ("cross-stage persistence (CSP) / lifting" "跨阶段持久化 / 提升")
    ("hygiene / open code" "卫生性 / 开放代码")
    ("pure generativity" "纯生成性")
    ("offshoring / let-insertion" "离岸 / let插入")
    ("(run-time) specialization" "(运行时)特化")
    ("partial evaluation / binding-time analysis" "部分求值 / 绑定时间分析")
    ("partially known value" "部分已知的值")
    ("domain-specific language / domain expert" "领域特定语言 / 领域专家")
    ("tagless-final style / deep embedding" "tagless-final风格 / 深嵌入")
    ("signature / functor / sharing constraint" "签名 / 函子 / 共享约束")
    ("computational kernel / benchmark" "计算内核 / 基准测试")
    ("loop unrolling / selective unrolling" "循环展开 / 选择性展开")
    ("finite impulse response filter / filter order" "有限冲激响应滤波器 / 滤波器的阶")
    ("impulse response / low-pass filter" "冲激响应 / 低通滤波器")
    ("spine" "骨架")
    ("data layout" "数据布局")
    ("array of structures / structure of arrays" "结构体的数组 / 数组的结构体")
    ("pull vector / output vector / mutation function" "拉向量 / 输出向量 / 变更函数")
    ("reduction" "归约")
    ("hybrid vector / mongrel vector" "混血向量 / 杂种向量")
    ("dot-product / sparse matrix" "点积 / 稀疏矩阵")
    ("abstraction without guilt" "无负罪感的抽象"))
   (H2 "摘要")
   (P "生成式编程的一个常见应用是构建针对手头问题高度调优的高性能计算内核. "
      "一个典型的线性代数内核会针对数值领域 (有理数, 浮点数, 双精度浮点数等), 循环展开因子, "
      "数组布局和先验知识 (例如矩阵是正定的) 而特化. "
      "手工进行特化, 编写同一个算法的众多变体, 既乏味又容易出错.")
   (P "像ATLAS和SPIRAL这样广泛使用的生成器能可靠地产生高度调优的特化代码, 但难以扩展. "
      "在使用printf来生成代码的ATLAS中, 就连使圆括号配平都是一个挑战. "
      "根据ATLAS的创造者所言, 调试是噩梦.")
   (P "像MetaOCaml这样有类型的分阶段编程语言, 让我们能够陈述一个一般的, 显然正确的算法, "
      "并以模块化的方式添加层层特化. "
      "通过确保生成的代码总能编译, 并让我们能够快速地测试它, "
      "MetaOCaml使编写生成器不那么令人生畏, 且更有成效.")
   (P "读者将在这个动手实践的教程中亲眼看到这一点. "
      "假定没有MetaOCaml的预备知识, 而只对函数式编程有基本的熟悉, "
      "我们最终将实现一门简单的线性代数领域特定语言 (DSL), "
      "其中有针对矩阵和向量的稀疏性与内存布局, 以及它们的代数性质的层层优化. "
      "我们将生成最优的BLAS内核. 我们将体会到" (Q "无负罪感的抽象") "的滋味.")))
(define (ch1)
  (list
   (H2. "引论" #:id "introduction")
   (H3. "为什么要元编程?" #:id "why-metaprogramming")
   (P "在编程的所有领域中都无处不在的, 是一种令人苦恼的权衡: 一边是可维护, 可复用, "
      "易于阅读和理解, 显然正确的教科书式代码, 另一边是性能良好的代码. "
      "这种权衡在高性能计算 (HPC) 中尤为尖锐. 把矩阵-向量乘法就写成" (Code "a * v")
      ", 清晰, 可移植, 而且自我描述. 与之相对, "
      "将整数值矩阵与整数值向量相乘的典型高性能代码要占很多很多行, "
      "而且一点也不一目了然. 它看起来和" (Code "a * v")
      "毫无相似之处. 它看起来也和将单精度浮点矩阵与浮点向量相乘的代码毫无相似之处. "
      "而后者又与将稀疏矩阵与向量相乘的高性能代码几乎没有任何相像.")
   (P "早在上世纪末, 人们就已经认识到, "
      "我们不能再依赖优化编译器来将高层代码变成高性能代码 (见"
      (Cite "cohen2006" "Cohen et al. (2006)")
      " 中的参考文献): 许多有利可图的优化是领域特定的, 而且往往适用范围狭窄, "
      "因而不太可能得到通用编译器的支持. 即便是最简单的将" (Code "0 * e") "替换为"
      (Code "0") ", 一般而言也不是可靠的: 想想调用外部函数或者返回NaN的" (Code "e")
      " {原注: 事实上, 4.05版本之前的OCaml错误地执行了这个优化: "
      (Url "https://github.com/ocaml/ocaml/pull/956")
      ".}. 了解输入数据和整个算法的领域专家可以断定" (Code "e")
      "的副作用可以忽略, 或者NaN不会出现" -- "因此应当对特定表达式中的特定乘法实施这个优化.")
   (P "让通用编译器给予程序员对优化如此细致的控制, "
      "在认知上和经济上都是令人望而却步的. 因此, 专家手工编写计算内核是很常见的" --
      "而且还要不断重写它们, 以适应新的体系结构或者输入数据中新的模式.")
   (P "元编程" -- "特别是代码生成" --
      "许诺了一条出路: 我们不写程序, 而是写一个程序生成器, 它融入领域特定的知识, "
      "并输出若干低层的, 特化的, 高性能的程序. "
      "这就是下列广为人知且广泛使用的项目所采取的方法: 快速Fourier变换生成器FFTW "
      (Cite "frigo2005" "(Frigo和Johnson, 2005)") ", 基础线性代数 (BLAS) 生成器ATLAS "
      (Cite "whaley2005" "(Whaley和Petitet, 2005)") ", DSP与线性代数生成器SPIRAL "
      (Cite "puschel2005" "(Püschel et al., 2005)") ", 图像滤波器生成器Halide "
      (Cite "ragan2013" "(Ragan-Kelley et al., 2013)") ".")
   (P "上述项目也表明, 编写一个好的生成器仍然非常困难: "
      "它值得在有声望的会议上发表一篇论文. 例如, ATLAS" -- "它用C将C代码作为字符串来生成" --
      "向来以难以编写, 调试和扩展著称. 我们需要在代码生成的杂务上得到帮助" --
      "这由MetaOCaml, Scala中的轻量级模块化分阶段 (Lightweight Modular Staging) "
      (Cite "rompf2012" "(Rompf和Odersky, 2012)") " 或Template Haskell "
      (Cite "sheard2002" "(Sheard和Peyton Jones, 2002)") " 提供. 我们需要多层次的抽象.")
   (P "理想情况下, 最终用户就把矩阵-向量乘法的" (Em "生成器") "写成" (Code "a * v")
      ". (领域特定的)运算" (Code "*") "将使用另一个领域, 即" (Q "MapReduce")
      "领域的词汇来实现 (也许是由另一位程序员, 即算法设计者来完成):"
      (CodeB "let dot v1 v2 = reduce add zero (zip_with mul v1 v2)
let ( * ) a v = map (dot v) a")
      "生成器" (Code "reduce") ", " (Code "add")
      "等则由又一位领域专家, 即数据布局方面的专家来提供. "
      "而矩阵和向量取值于其上的那个领域的专家, 会提供一个代数定律的库, "
      "供调用以化简标量表达式. 最终落到MetaOCaml, "
      "由它来生成OCaml代码或者 (借助离岸) C或LLVM代码. 这个理想是可以达到的! 事实上, "
      "到本教程结束时, 我们将为简单的线性代数恰好实现这样一门分层的领域特定语言. "
      (Cite "rompf2013" "Rompf et al. (2013)") " 和FEniCS项目 "
      (Cite "markall2013" "(Markall et al., 2013)")
      " 给出了更多这种生成器DSL的例子, 它们通过复合逐步细化的抽象而构建起来" --
      "以及对它们的实验评估.")
   (P "总而言之, 我们确实让最终用户用熟悉的领域词汇, " "以对他们来说最清晰的形式来编写程序"
      -- "然而还是得到了针对各种领域调优的高性能代码. 借用Ken Kennedy的话来说, "
      "元编程给了我们" (Q "无负罪感的抽象") ".")
   (H3. "为什么要有这个教程?" #:id "why-tutorial")
   (P "本教程的目标是教授如何编写有类型的代码生成器, 如何使其模块化, "
      "以及如何逐渐引入领域特定的优化" --
      "使用MetaOCaml. 到教程结束时, 我们将实现一门简单的线性代数领域特定语言 (DSL), "
      "其中有针对矩阵和向量的内存布局, 它们的稀疏性和代数性质的层层优化. "
      "我们将生成最优的基础线性代数 (BLAS) 内核. 希望读者会看到, "
      "编写生成器并不太复杂, 而且(分阶段的)类型有很大帮助.")
   (P "我们不期望读者了解MetaOCaml, 但读者应当对某种现代函数式语言有些熟悉. "
      "即便只有ML家族某种语言的短暂经验, 也是一大助益. 不过, "
      "Scala或Haskell等语言的程序员也不必觉得受到冷落.")
   (P "眼前的这个教程大体上是一份现场教程的书面记录, "
      "该现场教程曾在若干场合讲授 (首次是在CUFP" --
      "Commercial Users of Functional Programming 2013). "
      "它继承了那些教程动手实践的风格, 即围绕现场编码, 在与MetaOCaml及其类型检查器" --
      "以及听众" -- "的互动中展开. 我们将一片一片地开发代码: 向MetaOCaml解释器提交小片段; "
      "修复所指出的类型问题; 生成样例代码并测试它; 记下可改进之处并按需调整生成器. "
      "教程包含许多练习和课后项目, 可以独自或者分组完成.")
   (H3. "为什么是MetaOCaml?" #:id "why-metaocaml")
   (P "我们将使用BER MetaOCaml " (Cite "kiselyov2017ber" "(Kiselyov, 2017") ", "
      (Cite "kiselyov2014" "2014)")
      ", 它是对已不再可用的原始MetaOCaml的一次完全重新实现, 原始版本由Walid Taha, "
      "Cristiano Calcagno及合作者完成 " (Cite "calcagno2003" "(Calcagno et al., 2003)") ".")
   (P "BER MetaOCaml是OCaml的一个保守扩展, 用于" (Q "编写生成程序的程序")
      ". BER MetaOCaml为OCaml增添了" (Em "代码值") " (指称" (Q "程序代码")
      ", 或者说未来阶段的计算) 的类型, 以及用于构建它们的两个基本构造: "
      "引用 (quoting) 和拼接 (splicing). 生成的代码可以打印出来, 存到文件中" --
      "或者被编译并链接回正在运行的程序, 从而实现运行时代码优化. "
      "没有分阶段注解的MetaOCaml代码, 或者擦除了注解的MetaOCaml代码, 就是普通的OCaml.")
   (P "MetaOCaml已被成功用于最优的流融合 "
      (Cite "kiselyov2017stream" "(Kiselyov et al., 2017)")
      ", 特化数值算法和动态规划算法, 构建FFT内核, "
      "图像处理DSL和数据库查询DSL的编译器, OCaml服务器页面, "
      "生成特化的基础线性代数例程和Gauss消元例程的族, "
      "以及高性能模板计算 (stencil computation) "
      (Cite "aktemur2013" "(Aktemur et al., 2013)") ". MetaOCaml应用的合集见"
      (Cite "lengauer2006" "Lengauer和Taha (2006)") ".")
   (P "在MetaOCaml这样有类型的分阶段语言中编写代码生成器有若干好处. 首先, "
      "生成的代码将是良形式的, 所有括号都匹配. 当用" (Code "printf")
      "来写C (就像ATLAS所做的那样) 或者用Matlab来写C++时, 这样的保证是梦寐以求的. "
      "MetaOCaml确保生成的代码是良类型的, 并且编译时不会出错. "
      "不再需要去揣摩生成的代码中的编译错误, 这种代码通常很大, 晦涩难懂, "
      "变量名也毫无帮助. 最主要的是, 代码生成的错误是就生成器而非生成的代码来报告的. "
      "本教程将给出许多机会来看到良好的错误报告的重要性.")
   (P "MetaOCaml生成器是卫生的, 它产生作用域良好的代码, 没有未绑定的变量. 否则, "
      "违反卫生性在实践中难以察觉, 并可能导致变量意外被绑定这种阴险的错误. "
      "尽管生成的代码中未绑定的变量 (在编译它时) 会很显眼, 但正如"
      (Cite "ofenbeck2016" "Ofenbeck et al. (2016)")
      " 所报告的, 确定是什么造成了它们在实践中被证明是高度非平凡的. "
      "这些作者编写了一个新的编译器测试框架, "
      "专门用来检测在重构生成器期间引入的未绑定变量以及其他此类问题. "
      "MetaOCaml的设计则从一开始就防止了有问题的代码的生成.")
   (P "最重要的是, MetaOCaml是有类型的. 类型, 特别是分阶段的类型, "
      "真的有助于编写代码. 在整个教程中, 我们将在与类型检查器的现场互动中编写代码" --
      "不把类型错误当作惩罚, 而是当作有价值的提示来接受. 我们将在许多场合看到, "
      "一旦我们定下了类型签名, 生成器实际上就自己写出了自己. "
      "类型检查器会告诉我们该把分阶段注解放在哪里.")
   (P "MetaOCaml是纯生成式的: 生成的代码被当作黑箱, 不能被检视. "
      "人们可以把代码拼合起来, 但不能把它拆开. 纯生成性大大简化了类型系统, "
      "并加强了静态保证. 纯生成性似乎也排除了代码优化. 幸运的是, 情况并非如此, "
      "我们很快就会看到.")
   (P "MetaOCaml的分阶段注解就像是元编程的" (Q "汇编")
      "指令. 我们需要更高层次的抽象. MetaOCaml最后一个好处" --
      "与camlp4或ppx这样的预处理器相比" --
      "在于它是OCaml本身的一部分, 因而能够充分利用OCaml的抽象和组合设施, "
      "从高阶函数到模块. 构建优化库以及复合生成器正是本教程的重点.")
   (H3. "概览" #:id "overview")
   (P "本教程基于一系列循序渐进的问题, 除了引入性的那个之外, "
      "它们都是现实问题的略微简化的版本:"
      (Ol (Li "分阶段与MetaOCaml的初步")
        (Li "数字滤波器")
        (Li "复向量乘法: 变化数据表示 (数组的结构体与结构体的数组)")
        (Li "简单线性代数的系统性优化: 构建高度特化的通用BLAS")
        (Li "从解释器到编译器: 用于图像操作的DSL")
        (Li "进一步的挑战 (课后作业)"))
      "事实上, 问题3, 4和6是HPC研究者作为对程序生成社区的挑战 (湘南挑战) 而提出的. "
      "共同的主题是构建针对手头问题高度调优的高性能计算内核. 因此, "
      "大多数问题都围绕简单的线性代数展开" -- "它是HPC中典型的且最频繁执行的部分.")
   (P "对于高性能应用以及模块化的优化和生成器的强调, 使本教程有别于Taha对" (Q "经典")
      "的部分求值和分阶段的非常平易近人的温和介绍, "
      "那些介绍专注于将一门通常是高阶的语言的解释器变成编译器 "
      (Cite "taha2004" "(Taha, 2004") ", " (Cite "taha2008" "2008)") ". 我们在"
      (Ref "image-dsl-chapter") "中也会见到这个经典领域; 不过, 我们较少关注" $lambda
      "演算, 而更多关注图像处理. 此外, 本教程还提及MetaOCaml新近的增添, "
      "例如离岸和let插入.")
   (P "本教程的源代码作为补充材料提供: 见" (Href "#code-index" "附带代码索引") ".")
   (H3. "获取MetaOCaml" #:id "obtaining")
   (P "本教程至少需要BER MetaOCaml N104, 它可以从OPAM获得"
      (CodeB "opam update
opam switch 4.04.0+BER # or a later version
eval `opam config env`"))
   (P "MetaOCaml的网页" (Url "http://okmij.org/ftp/ML/MetaOCaml.html")
      "深入谈论了MetaOCaml的设计, 实现和历史. 它还展示了安装它的其他方式.")))
(define (ch2)
  (list
   (H2. "初步" #:id "first-steps")
   (H3. "现在还是以后" #:id "now-or-later")
   (P "作为对MetaOCaml已正确安装并能工作的快速抽查, 让我们启动" (Code "metaocaml")
      " (交互式解释器: 顶层) 并在其提示符处输入"
      (CodeB "let v = 1+2;;
⇝ val v : int = 3")
      "双分号 (此后我们经常会省略它) 表示(Meta)OCaml顶层中输入的结束. " "解释器的响应显示在"
      (Code "⇝") "之后. 眼前没有任何分阶段注解, MetaOCaml的行为就和普通的OCaml完全一样. "
      "在我们的例子中, 加法表达式现在就被求值, 而结果被绑定到变量" (Code "v") ".")
   (P "有了被称为" (Em "括号") " (bracket) 的分阶段注解" (Code ".&lt; ... >.") ","
      (CodeB "let c = .&lt;1 + 2>.;;
⇝ val c : int code = .&lt;1 + 2>.")
      "我们就不再看到任何数字" (Code "3")
      ", 因为现在没有执行加法. 事实上, 现在什么都没有执行: " (Code ".&lt;1+2>.")
      "原封不动地绑定到了标识符" (Code "c")
      ". 括号引用了其所包含的表达式 {原注: 实际上, 使用Lisp术语来说, 括号是" (Q "准引用") --
      "我们马上就会看到.}, 将其注解为以后计算, 即以后运行生成的代码的时候. 目前, "
      (Code ".&lt;1+2>.") "是一个值, 并且作为值, 它可以绑定到标识符, 作为参数传递给函数, "
      "以及作为函数的结果返回. 它被称为一个" (Em "代码值")
      ". 作为初步的近似, 可以把代码值想成是所生成程序的抽象句法树; " "甚至可以就目前而言把"
      (Code ".&lt;1+2>.") "当作字符串" (Code "\"1+2\"") ". (自由变量, 它们出现在"
      (Ref "power")
      "中, 要求更复杂的表示.) 解释器的响应表明, 代码值具有一种特有的类型: 对于类型为"
      (Code "t") "的表达式" (Code "e") ", " (Code ".&lt;e>.") "是类型" (Code "t code")
      "的值. (封闭的)代码值可以打印出来, 从而揭示被引用的表达式.")
   (P "剩下的注解是所谓的" (Em "逃逸") " (escape) " (Code ".~e")
      ", 它必须在括号之内使用. 它表明" (Code "e")
      "是现在计算的, 但产生以后运行的代码. 那段代码被拼接进包含它的括号之中:"
      (CodeB ".&lt;.~c * 10>.;;
⇝ - : int code = .&lt;(1 + 2) * 10>.")
      "在我们的例子中, 表达式" (Code ".&lt; .~(.&lt;1+2>.) * 10 >.") "被求值而产生代码值"
      (Code ".&lt;(1 + 2) * 10>.") ": 就好像逃逸" (Q "溶解")
      "了括号, 释放出其中所包含的表达式. 用Lisp术语 " (Cite "bawden1999" "(Bawden, 1999)")
      " 来说, 括号是" (Q "准引用") ", 而逃逸是" (Q "反引用")
      " {原注: 我们很快就会看到, 当涉及带有绑定变量的代码时, "
      "MetaOCaml与Lisp中的元编程截然不同. 不像Lisp, MetaOCaml是卫生的.}. "
      "由逃逸反引用的表达式仍然作为一个子表达式, 而不仅仅是一个子字符串, "
      "出现在更大的引用之中: 因此, 打印出来的代码值在拼接进来的" (Code "1+2")
      "周围有圆括号.")
   ((Exercise) "要是没有圆括号会发生什么?")
   (P "在前面的例子中, 逃逸应用于一个变量或者一个值. 一般而言, 我们可以" (Q "逃逸")
      "到任意一个能够产生代码值的表达式:" (CodeB ".&lt; .~( .&lt;.~c * 10>. ) * 10 >.;;")
      "外层的逃逸应用于" (Code ".&lt;.~c * 10>.") ", 它不是一个值, 因为它自身含有一个逃逸.")
   ((Exercise) "我们没有展示上一个例子的结果. 先猜一猜, 然后用MetaOCaml检验.")
   (P "让我们进行推广, 对逃逸表达式进行抽象:"
      (CodeB "let times10 x = .&lt; .~x * 10 >.
⇝ val times10 : int code -> int code = &lt;fun>")
      "这样定义出来的函数本质上是一个" (Em "代码模板") ", 带有" (Q "洞") (Code "x")
      ". 将该函数应用于一个代码值, 即" (Code "times10 c") ", 就填上了洞, 生成了先前见过的"
      (Code ".&lt;(1 + 2) * 10>.") ". 我们也可以做" (CodeB ".&lt; .~(times10 c) * 10 >.")
      "甚至是" (CodeB "times10 (times10 c)")
      "最后这个代码片段是一个没有明显分阶段注解的生成器: " "注解都隐藏在先前定义的代码片段"
      (Code "c") "和代码模板" (Code "times10")
      "的背后. 有了恰当选取的抽象, 生成器的外观和行为就像我们平常所写的普通代码. "
      "我们不应当害怕元编程.")
   (P "尽管我们没有太多留意类型, 也从未输入过它们, 但它们确实存在. 如果我们写"
      (CodeB ".&lt;.~c *. 10.>.
⇝ .&lt;.~c *. 10.>.
      ^
Error: This expression has type int code
       but an expression was expected of type float code
       Type int is not compatible with type float")
      "就会得到一个类型错误. 假如这个例子被接受并求值, 它就会产生不良类型的代码值"
      (Code ".&lt; (1+2) *. 10. >.")
      ". 编译这段被引用的 (生成的) 代码会引发一个类型错误: 企图将浮点乘法" (Code "*.")
      "应用于一个整数表达式. (在OCaml中, 算术运算没有重载, "
      "也不执行隐式转换.) 但事情不会走到那一步: "
      "可能产生不良类型代码的生成器甚至无法通过类型检查 (更不用说运行了).")
   (P "类型检查器不仅可以拒绝一个准备好运行的生成器, " "而且可以拒绝一个尚未填充的代码模板:"
      (CodeB "fun x -> .&lt;if .~x then .~x+1 else 10>.
⇝ fun x -> .&lt;if .~x then .~x+1 else 10>.
                           ^
Error: This expression has type bool code
       but an expression was expected of type int code
       Type bool is not compatible with type int")
      "因为否则的话它就可能生成不良类型的代码. 事实上, 它总是如此.")
   ((Exercise) "试着实例化这个模板" -- "手工将括号内的" (Code ".~x") "替换为某个代码值" --
               "看看会出来什么样的代码.")
   (P "MetaOCaml不会等着看模板实例化时会发生什么: 模板当即就被拒绝, "
      "而错误消息指出了使用模板参数时的问题, 不管这个参数可能是什么. 总而言之, "
      "尽管生成的代码可能以后才被编译和运行, 它总是现在就被类型检查. 因此, "
      "一个良类型的生成器只生成良类型的代码.")
   (P "求值发生的阶段" -- "现在" -- "在文献中经常被称为" (Em "当前阶段")
      ". 以后的阶段被称为" (Em "未来阶段")
      ". MetaOCaml作为一门多阶段语言, 支持任意数目的未来阶段, "
      "让我们不仅能编写代码生成器, 还能编写代码生成器的生成器, 等等. 然而, "
      "多于一个未来阶段在实践中几乎从不出现 (在本教程中则完全没有).")
   (P "我们还没有讨论如何实际编译和运行生成的代码. "
      "我们将在一个更大的例子中看到这一点, 即使用分阶段来进行特化.")
   (H3. "幂" #:id "power")
   (P "尽管已经成为陈词滥调, 幂的例子仍然是引入元编程的最快方式之一 {原注: "
      "它是部分求值奠基论文的贯穿示例. 历史见" (Ref "historical-aside") ".}. 幂函数计算"
      $x^n ":"
      (CodeB "let square x = x * x
let rec power : int -> int -> int = fun n x ->
  if n = 0 then 1
  else if n mod 2 = 0 then square (power (n/2) x)
  else x * (power (n-1) x)")
      "我们显式地附上了类型签名, 尽管并不需要: 它会被推断出来. 不过, "
      "给顶层函数以签名一般而言是个好主意: 它使代码更容易编写, 以后更容易理解, "
      "而且使错误消息更清楚. 在元编程中, "
      "写下签名有助于放置分阶段注解 (有时甚至达到自动化的地步), "
      "我们马上就会看到这一点. 作为快速的抽查,"
      (CodeB "power 7 2;;
⇝ - : int = 128"))
   (P "设我们的程序必须多次计算" $x^7 ". 我们可以定义" (CodeB "let power7 x = power 7 x")
      "来命名并共享这个部分应用.")
   (P "在MetaOCaml中, 我们还可以将幂函数" (Em "特化") "到一个特定的值" (Code "n")
      ", 得到以后会接收" (Code "x") "并计算" $x^n "的代码. 我们将重写" (Code "power n x")
      ", 并把表达式注解为" (Q "现在") " (当" (Code "n") "已知时) 或者" (Q "以后") " (当"
      (Code "x") "给出时) 计算. 让我们逐步来做这件事.")
   (P "作为第一次尝试, 我们复制粘贴先前的" (Code "power") "代码, 把名字改为" (Code "spower")
      ", 并修改类型签名以表明哪些参数现在已知 (它们具有像" (Code "int")
      "这样的普通类型), 哪些参数只有以后才知道. 后者具有像" (Code "int code")
      "这样的类型, 不能立即用来计算. " (Code "spower") "的结果也将具有类型"
      (Code "int code") ".")
   ((Exercise) "为什么结果类型是" (Code "int code") "?")
   (P "我们还没有对函数体做任何调整 (除了将" (Code "power") "改名为" (Code "spower") "):"
      (CodeB "let rec spower : int -> int code -> int code = fun n x ->
  if n = 0 then 1
  else if n mod 2 = 0 then square (spower (n/2) x)
  else x * (spower (n-1) x)")
      "那么也就难怪类型检查器会抱怨了, 因为函数的签名和函数体不再对应:"
      (CodeB "⇝    Characters 74-75:
    if n = 0 then 1
                  ^
Error: This expression has type int but an expression was expected of type
         int code")
      "我们应当认真对待这个抱怨: 它说, 类型检查器期望看到类型为" (Code "int code")
      "的东西, 而不是" (Code "1") ". 为了满足这个期望, 我们只需要把" (Code "1")
      "包进括号里, 这就给出了" (Code "int code")
      "类型的表达式. 因此, 代码的第二个版本是 (我们高亮了改动):"
      (CodeB "let rec spower : int -> int code -> int code = fun n x ->
  if n = 0 then " (WB ".&lt;1>.") "
  else if n mod 2 = 0 then square (spower (n/2) x)
  else x * (spower (n-1) x)
;;
⇝   Characters 114-130:
    else if n mod 2 = 0 then square (spower (n/2) x)
                                    ^^^^^^^^^^^^^^^^
Error: This expression has type int code
       but an expression was expected of type int")
      "类型检查器再次抱怨, 不过是在另一个地方: " (Code "spower") "生成的代码以后会给出一个"
      (Code "int") ", 但" (Code "square") "现在就需要一个整数.")
   ((Exercise) "你觉得我们应该怎么做?")
   (P "以下是化解这种不匹配的一种方式: 既然我们不能现在就给" (Code "square") "一个"
      (Code "int") ", 我们就不得不将整个应用推迟到以后:"
      (CodeB "let rec spower : int -> int code -> int code = fun n x ->
  if n = 0 then .&lt;1>.
  else if n mod 2 = 0 then " (WB ".&lt; square .~(spower (n/2) x) >.") "
  else x * (spower (n-1) x)
;;
⇝  Characters 146-147:
    else x * (spower (n-1) x)
         ^
Error: This expression has type int code
       but an expression was expected of type int")
      "类型检查器指出, 我们同样不得不推迟与" (Code "x") "的乘法, 它的" (Code "int code")
      "类型表明它现在是不可用的. 代码的下一个版本:"
      (CodeB "let rec spower : int -> int code -> int code = fun n x ->
  if n = 0 then .&lt;1>.
  else if n mod 2 = 0 then .&lt; square .~(spower (n/2) x) >.
  else " (WB ".&lt;.~x * (spower (n-1) x)>.") "
;;
      Characters 154-170:
    else .&lt;.~x * (spower (n-1) x)>.
                 ^^^^^^^^^^^^^^^^
Error: This expression has type int code
       but an expression was expected of type int")
      "仍有欠缺: 我们忘记对" (Code "spower") "的调用进行逃逸了. 如果" (Code "e") "具有类型"
      (Code "int code") ", 那么" (Code ".~e") "显然具有类型" (Code "int")
      " (逃逸溶解了括号, 还记得吗?), 类型检查器应该就会满意了:"
      (CodeB "let rec spower : int -> int code -> int code = fun n x ->
  if n = 0 then .&lt;1>.
  else if n mod 2 = 0 then .&lt; square .~(spower (n/2) x) >.
  else .&lt;.~x * " (WB ".~(spower (n-1) x)") ">.
;;
⇝ val spower : int -> int code -> int code = &lt;fun>")
      "确实如此. 我们已经成功地将" (Code "power")
      "变成了一个代码生成器: 只是通过调整签名, 并在类型检查器所抱怨的地方添加注解. "
      "类型真真切切地帮助我们写出了代码.")
   (P "然而, 我们还没有完全大功告成. 考虑特化" (Code "spower 7") ", 它具有类型"
      (Code "int code -> int code") ". 这是代码模板的类型. 而描述一个将会接收" (Code "x")
      "并计算" $x^7 "的未来阶段函数的代码值具有不同的类型, 即" (Code "(int->int) code")
      ". 不过, 将前一种类型的值转换为后一种类型是相当容易的. 类型再次提供了帮助: "
      "如果我们需要某个类型为" (Code "t code") "的东西, 就必须找到一个类型为" (Code "t")
      "的表达式, 并把它包进括号里. 因此, 作为第一次近似:"
      (CodeB "let spowern : int -> (int -> int) code = fun n -> .&lt;fun x -> spower n x>.")
      "它看起来像是一个" $eta
      "展开, 不是吗? 类型检查器很快就指出了缺少分阶段注解的地方. 以下是最终的版本:"
      (CodeB "let spowern : int -> (int -> int) code =
   fun n -> .&lt;fun x -> .~(spower n .&lt;x>.)>.;;
⇝ val spowern : int -> (int -> int) code = &lt;fun>")
      "即我们想要的特化的幂. 让我们检查一下:"
      (CodeB "spowern 7;;
⇝ - : (int -> int) code = .&lt;
fun x_1 -> x_1 * ((* CSP square *) (x_1 * ((* CSP square *) (x_1 * 1))))>.")
      "我们已经看到代码值可以打印出来. 原来, 就连函数的代码也可以打印出来, "
      "所以我们总能看到自己生成了什么.")
   (P "我们还注意到了神秘的" (Code "(* CSP square *)")
      ". CSP代表跨阶段持久化 (cross-stage persistence). 回忆一下, " (Code "square")
      "是一个现在已定义且可用的函数. 然而我们却把它放进了括号之内, "
      "假定它在未来也将是可用的. 可以把" (Code "(* CSP ... *)")
      "想成是某种容器, 它保存当前阶段的值以供未来使用.")
   ((Exercise) "乘法也是一个CSP吗?")
   (P "我们可以安全地假定, (现在可用的)标准库在运行任何生成的代码时也将是可用的. "
      "因此, 标准库的CSP值不需要容器. 将" (Code "square") "变成一个" (Q "标准库")
      "函数是直接的: 把它的代码放进一个单独的文件中. 让我们来这么做: 创建文件"
      (Code "square.ml") ", 其中有一行" (CodeB "let square x = x * x") "用"
      (Code "ocamlc -c square.ml") "编译它. 接下来重新定义" (Code "spower") ", 使刚刚编译的"
      (Code "square") "可用 (注意, 要打开的模块的名字是去掉" (Code ".ml")
      "后缀并将首字母大写的文件名: 细节见OCaml参考手册) {原注: " (Code "open Square")
      "是一个OCaml声明, 它使得" (Code "square.ml") "的接口, 即名字" (Code "square")
      "及其类型, 为类型检查器所知. 另一方面, " (Code "#load \"square.cmo\"")
      "是顶层所特有的动态链接指令, 它使得" (Code "square") "的代码可用. 因此, 用C的话来说, "
      (Code "open") "和" (Code "#load") "之间的区别类似于" (Code "#include")
      "一个库的接口与链接库代码之间的区别.}:"
      (CodeB "open Square;;
#load \"square.cmo\";;

let rec spower : int -> int code -> int code = fun n x ->
  if n = 0 then .&lt;1>.
  else if n mod 2 = 0 then .&lt; square .~(spower (n/2) x) >.
  else .&lt;.~x * .~(spower (n-1) x)>.
;;
⇝ val spower : int -> int code -> int code = &lt;fun>

let spowern : int -> (int -> int) code =
   fun n -> .&lt;fun x -> .~(spower n .&lt;x>.)>.;;
⇝ val spowern : int -> (int -> int) code = &lt;fun>
let spower7c = spowern 7
⇝ - : (int -> int) code = .&lt;
fun x_2 -> x_2 * (Square.square (x_2 * (Square.square (x_2 * 1))))>."))
   ((Exercise) "特化的代码看起来已经相当接近最优, 除了与一相乘. "
               "你觉得我们可以如何消除这个无用的运算?")
   (P "打印出来的" (Code "spower7c")
      "代码中的变量很显眼: MetaOCaml系统性地重命名所有绑定变量, "
      "方法是给用户所给的名字附加一个数字后缀. 为了理解其原因, "
      "考虑以下代码及其生成的代码值"
      (CodeB ".&lt;fun x -> .~(let body = .&lt;x>. in .&lt;fun x -> .~body>.)>.
⇝ .&lt;fun x_1 -> fun x_2 -> x_1>.")
      "如果我们将外层变量重命名为" (Code "y") ":"
      (CodeB ".&lt;fun y -> .~(let body = .&lt;y>. in .&lt;fun x -> .~body>.)>.
⇝ .&lt;fun y_1 -> fun x_2 -> y_1>.")
      "生成的代码指称与之前相同的函数 (" $K "组合子). 这种在系统性重命名绑定变量 (" $alpha
      "转换) 之下的不变性被称为" (Em "卫生性") ".")
   ((Exercise) "如果MetaOCaml像Lisp那样不重命名绑定变量, 那么上面的两个例子会生成什么代码? "
               "它会指称相同的函数吗?")
   (H3. "离线代码生成" #:id "offline")
   (P "我们已经特化了幂函数: 我们编写了生成器" (Code "spowern")
      ", 它产生(相当接近最优的)函数代码, 对于某个固定的" $n ", 该函数接受" (Code "x")
      "并返回" $x^n
      ". 我们可以打印生成的代码. 我们应该也能够同样容易地将生成的代码保存到文件中. "
      "确实可以. MetaOCaml甚至为此提供了一个专门的函数: " (Code "Print_code.format_code")
      "将一个代码值写入所提供的输出流 (技术上说, 是" (Code "Format.formatter")
      ") {原注: 顺便一提, 这个函数会检查要写出的代码是否确实是封闭的, "
      "因而能够成功编译. 类型错误的不存在由MetaOCaml的类型系统保证; "
      "未绑定变量的不存在则在生成器的运行时检查: 更多讨论见"
      (Cite "kiselyov2014" "Kiselyov (2014)") ".}. 保存了" (Code "spower7c")
      "代码的文件看起来就像任何其他OCaml代码文件一样: "
      "它可以用字节码OCaml编译器或者优化OCaml编译器编译, 并链接到用户程序中.")
   (P "我们刚刚看到了使用MetaOCaml的一种方式: 生成特化的代码以及特化函数的整个库, "
      "以供以后链接. 特化的代码也可以现在就执行.")
   (H3. "运行时特化及其基准测试" #:id "runtime-specialization")
   (P "为了测试生成的代码, 我们可以如刚才所描述的那样把它保存到一个文件中, "
      "编译并与测试驱动程序链接. 幸运的是, 还有更容易的方式. 生成的代码可以立刻运行: "
      "MetaOCaml函数" (Code "Runcode.run : α code -> α")
      " {原注: OCaml中的类型变量写成带有前导撇号的形式: " (Code "'a") ", " (Code "'b") ", "
      (Code "'c") "等. 在排印的代码中, 它们通常表示为希腊字母: " (Code "α") ", " (Code "β")
      ", " (Code "γ") "等.} 接受一个代码值, 编译它, 将其链接回程序, 然后求值并返回结果. "
      "它是真的在一个正在运行的程序内部调用编译器:"
      (CodeB "open Runcode;;
let spower7 = run spower7c;;
⇝ val spower7 : int -> int = &lt;fun>")
      "现在我们可以做一个测试:"
      (CodeB "spower7 2;;
⇝ - : int = 128"))
   (P "特化的" (Code "spower7") "与我们先前见过的部分应用的" (Code "power7")
      " (为便于参考在下面重复) 具有相同的类型:"
      (CodeB "let power7 = power 7;;
⇝ val power7 : int -> int = &lt;fun>")
      "两者都返回其参数的七次幂. 然而, " (Code "power7 2") "是伪装的" (Code "power 7 2")
      ", 它递归地检查第一个参数的奇偶性. 与之相对, 特化的" (Code "spower7c")
      "没有递归 (从它的代码可以看出). 所有对" (Code "n") "的操作都在生成" (Code "spower7c")
      "时完成了; 生成的代码只是对" (Code "x") "做乘法.")
   (P "特化有多大帮助呢? 让我们来弄清楚, 方法是对" (Code "power7") "和" (Code "spower7")
      "进行基准测试. 为了性能, 我们将使用优化(Meta)OCaml编译器, 而不是基于字节码的"
      (Code "metaocaml") "解释器. 在一个新文件" (Code "power_rts.ml") "中, 我们放入先前的"
      (Code "power") ", " (Code "spower") "和" (Code "spowern") "的代码, 以及计时代码"
      (CodeB "let perf : (unit -> α) -> α = fun th ->
  let start_time = Sys.time () in
  let r = th () in
  let elapsed_time = Sys.time () -. start_time in
  Printf.printf \"\\nit took %g secs\\n\" elapsed_time;
  r")
      "和实际的基准测试, 即计算" (^ $2 (Mn "20")) "共100000000次 (" (Code "Runnative")
      "模块为特化的代码调用优化编译器):"
      (CodeB "let _ =
  let go count n x =
    let power_fn = power n in
    Printf.printf \"Unspecialized power %d ^ %d is %d\\n\"
      x n (perf (fun () -> for i = 1 to count do ignore (power_fn x) done;
                           power_fn x));
    Printf.printf \"\\nGenerating and compiling the specialized code (100 times)\";
    let spower_fn = perf (fun () ->
      for i = 1 to 99 do ignore(Runnative.run (spowern n)) done;
      Runnative.run (spowern n)) in
    Printf.printf \"Specialized power %d ^ %d is %d\\n\"
      x n (perf (fun () -> for i = 1 to count do ignore (spower_fn x) done;
                           spower_fn x))
  in
  go 100000000 20 2")
      "编译并运行该基准测试"
      (CodeB "metaocamlopt -o power_rts square.ml power_rts.ml
./power_rts")
      "给出了以下结果 (在Intel Core i3, 1.80GHz上):"
      (CodeB "it took 3.842 secs
Unspecialized power 2 ^ 20 is 1048576

Generating and compiling the specialized code (100 times)
it took 0.087 secs

it took 0.757 secs
Specialized power 2 ^ 20 is 1048576")
      "特化是值得的, 它将性能提升了四倍以上. "
      "这一改进应当与生成特化的代码再编译它所花的时间相权衡. "
      "在我们这个过于简单的例子中, "
      "如果特化的函数至少被调用28 200次 (= 87000 / (3.842 - 0.757)), "
      "那么运行时特化就是划算的. 这样的盈亏平衡点必须逐个情况来估计.")
   ((Exercise) "编写一个类型为" (Code "int -> float -> float") "的幂函数, 将其特化到已知的"
               (Code "int") "指数, 并对性能的提升进行基准测试.")
   ((Exercise) (B "[高级]") " " "特化的" (Code "spower7c") "代码显然调用了外部函数"
               (Code "square")
               ". 有办法内联它吗? 生成不调用额外函数的特化的幂, 并对其进行基准测试, "
               "量化这一改进.")
   (H3. "回顾" #:id "first-steps-recap")
   (P "有两个洞察值得强调. 首先, 代码值可以表示" (Em "开放代码")
      ", 即带有自由变量的代码. 例如, 在" (Code ".&lt;fun x -> .~(spower n .&lt;x>.)>.")
      "中, 代码值" (Code ".&lt;x>.") "就是未来阶段的变量" (Code "x")
      "本身. 我们可以将这样的变量存储在引用单元中, "
      "以及将它们作为函数的参数和结果来传递. 因而, "
      "分阶段让我们能够符号地操纵(未来阶段的)变量. 然而, "
      "我们不能确定未来阶段变量的真正名字, 更不用说篡改它了. 代码值不能被拆开和检视. "
      "MetaOCaml的这种" (Em "纯生成性")
      "有助于维持卫生性: 开放代码可以被操纵, 但词法作用域仍然得以保持.")
   (P "第二个洞察是使用MetaOCaml的两种不同方式. 第一种是运行时特化: "
      "将一个频繁使用的函数特化到在运行时获得的数据, 例如来自用户输入的数据. "
      "特化的代码可以立即使用, 也就是说, 运行. 第二种, 生成的代码可以保存到文件中. "
      "既然它是普通的OCaml, 它就可以用普通的OCaml编译器来编译, "
      "并在以后链接到各种普通的OCaml应用中. 在这种方法中, "
      "MetaOCaml运行代码值的设施并不是本质性的: "
      "运行是用来测试或者进行经验性的代码搜索的.")
   (P "因此, MetaOCaml不仅可以用于运行时特化, 而且可以用于离线生成特化的库代码, "
      "例如BLAS库和Linpack库. 人们可以对生成的代码进行基准测试, "
      "并挑选在给定平台上表现最好的版本. "
      "MetaOCaml因而可以像ATLAS和其他此类元编程系统那样使用. " "本教程后面的章会强调这一点.")
   (P "最后, 我们使用类型检查器来得知哪些分阶段注解应该放在哪里, "
      "这让人想知道这个过程是否可以自动化. 我们能否只提供想要的签名, "
      "就得到带有正确注解的特化的代码? "
      "这样的类型驱动的绑定时间分析 (BTA) 在简单情形下确实行得通 "
      (Cite "asai2016" "(Asai, 2016)") ". 然而, 我们很快就会看到, 往往需要创造性的步骤 ("
      (Ref "filter-order") ").")
   (P "到目前为止, 我们一直以纯函数式 (应用式) 的风格来生成无变更的, "
      "纯函数式 (应用式) 的代码. 在" (Ref "filtering")
      "中, 我们会遇到使用可变单元的生成器, 它们是特化命令式代码的自然结果 {原注: "
      "命令式的生成器也更具表达力" --
      "而且更危险, 容易产生带有未绑定变量的代码. 正如我们先前提到的, "
      "MetaOCaml采用代码生成时的检查来检测这种问题, 如"
      (Cite "kiselyov2014" "Kiselyov (2014)")
      " 所解释的. 甚至在运行生成器之前, 即在类型检查时, 就警示这种问题, "
      "是当前活跃的研究课题 " (Cite "kiselyov2016" "(Kiselyov et al., 2016)") ".}. 之后, "
      (Ref "data-layout-chapter")
      "展示了产生命令式的高性能数值代码的 (到头来是纯函数式的) 生成器.")
   (H3. "历史旁白" #:id "historical-aside")
   (P "幂的例子是那篇使部分求值成为一个研究领域的论文中的贯穿示例: A.P. "
      "Ershov 1977年的论文 " (Cite "ershov1977a" "(Ershov, 1977a)")
      ". 那个例子在论文的图1中, 可以在以下手稿扫描件上看到: "
      (Url "http://ershov.iis.nsk.su/files/archive/fold0241/241_75.gif")
      ". 人们有时会碰到线性时间的版本, 其中" $x^n "是通过反复乘以" $x
      "来计算的. 那不是原始的例子: Ershov和当时的大多数俄罗斯程序员一样, 痴迷于效率. "
      "他们绝不会考虑一个低效的算法.")
   (P "那篇广为人知的Ershov 1977年论文是" (Cite "ershov1977b" "Ershov (1977b)")
      " 的英文版, 后者发表于Doklady AN SSSR (苏联科学院报告). 由于篇幅的原因, "
      "幂的例子在Doklady AN SSSR论文中被省略了, 但可以在1976年11月草稿的笔记中看到: "
      (Url "http://ershov.iis.nsk.su/files/archive/fold0241/241_17.gif")
      ". 这也许是幂函数特化的首次出现.")
   (P "关于这篇论文的其他草稿, 见" (Q "The Ershov Archive for the history of computing")
      " {原注: " (Url "http://ershov.iis.nsk.su/archive/eaindex.asp?lang=2&gid=1480") "}.")))
(define (ch3)
  (list
   (H2. "滤波" #:id "filtering")
   (P "滤波器在无线电以及各式各样的语音和声音应用中无处不在. "
      "当我们想要收听90.5 MHz的电台时, "
      "我们会从传入的无线电信号中滤除以90.5 MHz为中心的小频带之外的一切. "
      "二维滤波在相机, 打印机和一般的图像处理中同样无处不在. 滤波器通常是模拟的. "
      "有了专门的数字信号处理器以及如今快速的通用CPU, 以数字方式, "
      "用软件来对信号滤波成为可能. "
      "对数字滤波器的一个清晰而令人愉悦的介绍是Richard Hamming的经典著作"
      (Cite "hamming1997" "Hamming (1997, 1983, 1989)") ". 另一份有帮助的在线参考资料是"
      (Cite "smith2007" "Smith (2007)") ".")
   (P "本章从介绍过渡到分阶段的现实应用. "
      "我们这里的数字滤波器仍然没有达到应有的最优程度. "
      "我们将进一步的优化步骤推迟到学习了系统性的方法之后, 即在" (Ref "data-layout-chapter")
      "和" (Ref "matvec-chapter") "中.")
   (P "和之前一样, 我们将在与MetaOCaml的互动中编写代码, "
      "向MetaOCaml解释器提交(试探性的)定义, 检视它的响应, "
      "并立刻测试所定义的函数和生成器. 让我们调用" (Code "metaocaml")
      "并开始一个新的会话. (本章的完整代码在随附的文件" (Code "filter.ml") "中.)")
   (P "数字滤波器变换数字化的信号, 它们表示为样本的序列, " "或者说均匀采样的信号值的序列: "
      $x_i "表示第" $i
      "个样本那一时刻的信号幅度. 本教程处理所谓的有限冲激响应 (FIR) 滤波器, "
      "它具有以下一般形式:"
      (MB (&= $y_i (sum (&= $k $0) (&- $m $1) (&i* $b_k (_ $x (&- $i $k))))))
      "输出信号的样本" $y_i "是" $m "个最近的输入信号样本"
      (&cm $x_i (_ $x (&- $i $1)) $..h (_ $x (: $i $- $m $+ $1))) "的加权和. 权重" $b_k
      "是滤波器系数. 数" (&- $m $1) "被称为滤波器的" (Em "阶")
      ". 既然系数的个数 (往往还有它们的值) 通常是已知的, "
      "那么特化滤波器的计算就是有意义的. 速度很重要: "
      "滤波器经常处理很长的信号或者在线工作.")
   (P "在这里我们遇到了我们之前谈了很多的通用性与性能的权衡, "
      "而且我们以后还将多次遇到它. 我们想要一劳永逸地, 以完全的一般性, "
      "并且希望是以领域专家所熟悉的形式, 来编写滤波器代码. "
      "然后我们想要利用特定的情况 (例如对系数的了解) 来特化或者优化那段代码. "
      "在本章中我们没有达到这个理想. 这里, "
      "特化是通过复制代码并手工插入注解 (尽管有类型检查器的帮助) 来进行的. 在"
      (Ref "data-layout-chapter") ", 特别是" (Ref "matvec-chapter")
      "中, 我们将看到如何特化代码而不用重写它, 也不用笨手笨脚地敲错键.")
   (P "上面的滤波器等式可以用OCaml地道地编码如下:"
      (CodeB "let filter : float array -> float array -> float array = fun b x ->
  let m = Array.length b in
  let y i =
    if i &lt; m-1 then x.(i) else
    let sum = ref 0.0 in
    for k = 0 to m-1 do
      sum := !sum +. b.(k) *. x.(i-k)
    done;
    !sum
  in
  Array.init (Array.length x) y      (* essentially, for-loop *)")
      "函数" (Code "filter") "接受系数的数组" (Code "b") "和输入样本的数组" (Code "x")
      ", 返回(新分配的)滤波后信号的样本的数组. 在OCaml中, 取数组" (Code "x") "的第" $i
      "个元素写成" (Code "x.(i)") ". 为简单起见, 我们不考虑原地的或者类似流的滤波. 然而, "
      "我们在本章中学到的特化技术原封不动地适用于流. " (Code "filter") "的核心是函数"
      (Code "y") ", 它计算输出信号的第" $i "个样本. "
      "我们将要特化的就是这个函数 (这就是为什么我们的特化将适用于流式滤波器). "
      "代码最后一行中的函数" (Code "Array.init: int -> (int -> α) -> α array") "将函数"
      (Code "y") "制成表格: 构建由其调用结果组成的数组" (Code "[| y 0; y 1; ... |]")
      ". 很难不注意到" (Code "y") "的代码的命令式风格" -- "带有可变的累积器" (Code "sum")
      ", 它在循环之内被解引用 (在OCaml中写成" (Code "!sum") "), 并被" (Code ":=")
      "操作破坏性地更新. "
      "这样的命令式OCaml代码是(有意地)仿照在高性能计算中如此常见的C和Fortran的.")
   (P "在高层来看, " (Code "y i") "计算系数向量" (Code "b") "与输入信号中长度为" $m "的窗口"
      (Code "[| x[i]; x[i-1]; ... x[i-m+1] |]")
      "的点积. 在后面的章中, 我们将看到如何在这样的高层次上编写滤波器代码.")
   ((Exercise) "当" (&< $i (&- $m $1)) "时, 对边界样本该怎么办? 有若干选项:"
               (Ul (Li (&= $y_i $x_i) ", 当" (&< $i (&- $m $1)) "时")
        (Li (&= $y_i $0) ", 当" (&< $i (&- $m $1)) "时")
        (Li (&= $y_i $x_0) ", 当" (&< $i (&- $m $1)) "时 {译注: 原文此处写作" (_ $x $o) ", 应为笔误.}")
        (Li "应用一个平滑窗 (例如Hamming窗)"))
               "为其他这些边界处理选项之一编写代码.")
   (P "以下函数创建用于测试目的的样本输入, 其大小为" (Code "n") ", 在位置" (Code "i") "和"
      (Code "j") " (可以相同) 处有两个尖峰 (冲激)"
      (CodeB "let impulses : int -> int -> int -> float array = fun i j n ->
  let x = Array.make n 0.0 in
  x.(i) &lt;- 1.0;
  x.(j) &lt;- 1.0;
  x"))
   figure-3.1
   (P (FigRef "figure-3.1" "图3.1") "对比了信号" (Code "impulses 2 2 7")
      " (在中间有单个尖峰的7样本信号) 与滤波后的"
      (Code "filter [| 0.5; 0.3; 0.2 |] (impulses 2 2 7)")
      "信号. 在输出信号中, 尖峰被平滑了, 这正是低通滤波器所应有的.")
   ((Exercise) "你如何能看出滤波器" (Code "[| 0.5; 0.3; 0.2 |]")
               "是低通的, 即保留低频而衰减高频?")
   (P (FigRef "figure-3.1" "图3.1") "中滤波后的冲激看起来就像滤波器系数" (Code "b")
      ": 这就是为什么系数也被称为滤波器的" (Em "冲激响应") ".")
   (H3. "特化到已知的滤波器阶数" #:id "filter-order")
   (P "在设计滤波器时, 人们通常首先决定它的阶 (系数的个数减一), 然后确定系数, "
      "以得到具有想要的行为 (例如保留特定范围的频率) 的滤波器. "
      "滤波器的性能 (运算次数, 所需的局部内存) 取决于它的阶; 这就是为什么首先选定阶.")
   (P "让我们将先前的" (Code "filter") "特化到已知的阶, 也就是数组" (Code "b")
      "的长度. 我们立刻就碰上了一个谜题:")
   ((Exercise) (Code "float array") "现在是完全已知的: 我们可以取它的元素并使用它们. "
               (Code "float array code")
               "只在未来才是已知的. 如果数组的长度已知, 其元素可以现在取出但只能以后参与运算, "
               "那么它的类型应该是什么?")
   (P "回答了这个练习, 有助于看出以下类型缩写的意义和用处"
      (CodeB "type spine_arr = float code array
type dyn_arr  = float array code"))
   (P "我们将使用" (Ref "power")
      "中描述的类型驱动的过程来编写特化的滤波器代码. 首先我们必须决定签名. 特化的"
      (Code "filter_spine") "将接受" (Code "spine_arr")
      "作为系数, 并生成接受输入信号且产生输出信号的代码. 因此第一次尝试是:"
      (CodeB "let filter_spine : spine_arr -> (float array -> float array) code =
  fun b -> .&lt;fun x ->
  .~(let m = Array.length b in
  .&lt;let y i =
    if i &lt; m-1 then x.(i) else
    let sum = ref 0.0 in
    for k = 0 to m-1 do
      sum := !sum +. b.(k) *. x.(i-k)
    done;
    !sum
  in
  Array.init (Array.length x) y
 >.)>.")
      "我们复制粘贴了滤波器代码, 改变了名字和类型签名, 并放上了最显然的分阶段注解: "
      "签名表明函数体必须具有" (Code "fun b -> .&lt;fun x -> ... >.")
      "的形式. (你看出来了吗?) " (Code "b") "的长度现在是已知的, 因而在括号之外确定.")
   (P "尽管代码远未完成, 我们还是把它提交给类型检查器, " "以获得关于下一步该做什么的提示:"
      (CodeB "⇝            Characters 238-243:
        sum := !sum +. b.(k) *. x.(i-k)
                       ^^^^^
Error: This expression has type float code
       but an expression was expected of type float")
      "当我们看到发现了一个类型为" (Code "t code") "的表达式, 而期望的却是类型为" (Code "t")
      "的东西时, 我们立即就知道缺少了一个逃逸 {原注: " (Ref "smarter")
      "展示了一种处理这个错误的不同方式.}. 让我们把它插入 (我们再次高亮改动):"
      (CodeB "let filter_spine : spine_arr -> (float array -> float array) code =
  fun b -> .&lt;fun x ->
  .~(let m = Array.length b in
  .&lt;let y i =
     if i &lt; m-1 then x.(i) else
     let sum = ref 0.0 in
     for k = 0 to m-1 do
       sum := !sum +. " (WB ".~(b.(k))") " *. x.(i-k)
     done;
     !sum
    in
    Array.init (Array.length x) y
 >.)>.

⇝              Characters 244-245:
        sum := !sum +. .~(b.(k)) *. x.(i-k)
                             ^
Error: A variable that was bound within brackets is used outside brackets
for example: .&lt;fun x -> .~(foo x)>.
Hint: enclose the variable in brackets, as in: .&lt;fun x -> .~(foo .&lt;x>.)>.")
      "这条信息丰富的错误消息指出, 循环变量" (Code "k")
      "是在括号之内绑定的, 因而现在不可用. 然而, 现在就访问" (Code "b")
      "的元素正是特化的意义所在. 因此, " (Code "k") "必须变成当前阶段的变量" --
      "这意味着整个循环必须是当前阶段的, 就像下面这样:"
      (CodeB "let filter_spine : spine_arr -> (float array -> float array) code =
  fun b -> .&lt;fun x ->
  .~(let m = Array.length b in
  .&lt;let y i =
    if i &lt; m-1 then x.(i) else
    let sum = ref 0.0 in
 " (WB ".~(for k = 0 to m-1 do") "
      " (WB "sum := !sum +. b.(k) *. .&lt;x.(i-k)>.") "
    " (WB "done;)") "
    !sum
   in
   Array.init (Array.length x) y
 >.)>.
⇝              Characters 223-226:
        sum := !sum +. b.(k) *. .&lt;x.(i-k)>.
        ^^^
Error: A variable that was bound within brackets is used outside brackets"))
   (P "类型检查器提示, " (Code "sum") "也必须在当前阶段绑定. 稍加思考便知, " (Code "sum")
      "的类型也必须改变. 在括号之内绑定时, " (Code "sum") "具有类型" (Code "float ref")
      ". 当在括号之外绑定时, 它必须是像" (Code "float ref code")
      "这样的东西, 即未来阶段的引用单元. 然而, 在那种情况下, 我们就不能现在在循环内对"
      (Code "sum") "解引用. 仅剩的另一个选择是让" (Code "sum") "具有类型"
      (Code "float code ref") ": 当前阶段的引用单元, 其内容是代码值."
      (CodeB "let filter_spine : spine_arr -> (float array -> float array) code =
  fun b -> .&lt;fun x ->
  .~(let m = Array.length b in
  .&lt;let y i =
    if i &lt; m-1 then x.(i) else
  .~(" (WB "let sum = ref .&lt;0.0>. in") "
    for k = 0 to m-1 do
      sum := !sum +. b.(k) *. .&lt;x.(i-k)>.
    done;
    !sum)
   in
   Array.init (Array.length x) y
 >.)>.

⇝              Characters 234-238:
        sum := !sum +. b.(k) *. .&lt;x.(i-k)>.
               ^^^^
Error: This expression has type float code
       but an expression was expected of type float"))
   (P "我们有了一些进展, 但还没有到达目的地. 正如我们所学到的, 这条错误消息说" (Code "!sum")
      "必须被逃逸. 既然逃逸只能出现在括号之内, 我们就还得插入包围它的括号:"
      (CodeB "let filter_spine : spine_arr -> (float array -> float array) code =
  fun b -> .&lt;fun x ->
  .~(let m = Array.length b in
  .&lt;let y i =
    if i &lt; m-1 then x.(i) else
  .~(let sum = ref .&lt;0.0>. in
    for k = 0 to m-1 do
      sum := " (WB ".&lt; .~(!sum) +. .~(b.(k)) *. x.(i-k) >.") "
    done;
    !sum)
   in
   Array.init (Array.length x) y
 >.)>.
⇝ val filter_spine : spine_arr -> (float array -> float array) code = &lt;fun>"))
   (P "这行得通了! 让我们看一看代码: 取滤波器的阶为二, 因此将" (Code "filter_spine")
      "应用于三个代码值的数组:"
      (CodeB ".&lt;fun b1 b2 b3 -> .~(filter_spine [| .&lt;b1>.; .&lt;b2>.; .&lt;b3>. |])>.;;
⇝ - : (float -> float -> float -> float array -> float array) code = .&lt;
fun b1_1 -> fun b2_2 -> fun b3_3 ->
  fun x_4 ->
    let y_6 i_5 =
      if i_5 &lt; (3 - 1)
      then x_4.(i_5)
      else
        ((0.0 +. (b1_1 *. (x_4.(i_5 - 0)))) +. (b2_2 *. (x_4.(i_5 - 1))))
          +. (b3_3 *. (x_4.(i_5 - 2)))
       in
    Array.init (Array.length x_4) y_6>.")
      "这一点也不坏: 即便有些瑕疵 (比如与零相加), 代码看起来也相当接近理想. "
      "也许出乎意料的是, 特化到静态已知的" (Code "b") "的数组长度, 导致了在" (Code "b")
      "上的循环被展开. 类型指导的注解插入比" (Ref "power")
      "的幂的例子更为复杂, 需要一点创造性.")
   (P "原始代码充满了变更; 这些变更全都保留在" (Code "filter_spine")
      "中. 它们在当前阶段执行: " (Code "filter_spine")
      "因而是一个命令式的生成器, 它在可变单元中累积(开放的!)代码片段. 然而, "
      "生成的代码是纯应用式的, 累积在更早的时候就完成了. 与之相对, "
      (Ref "data-layout-chapter") "使用纯函数式的生成器来产生命令式的代码.")
   (H3. "特化到已知的系数" #:id "filter-coef")
   (P "一旦设计好了滤波器, 它的系数 (冲激响应) 就是已知的. "
      "投入生产的滤波器代码应当利用这一知识. 因此, 让我们进一步特化" (Code "filter_spine")
      ": 不仅特化到系数的个数, 而且特化到它们的值.")
   (P "我们再次使用类型驱动的注解插入过程. 首先, 我们取" (Code "filter_spine")
      "的代码, 把名字改为" (Code "filter_staged")
      ", 并附上新的签名. 尽管我们还没有调整函数体, 我们还是把代码提交给类型检查器:"
      (CodeB "let filter_staged : float array -> (float array -> float array) code =
  fun b -> .&lt;fun x ->
  .~(let m = Array.length b in
  .&lt;let y i =
    if i &lt; m-1 then x.(i) else
  .~(let sum = ref .&lt;0.0>. in
    for k = 0 to m-1 do
      sum := .&lt; .~(!sum) +. .~(b.(k)) *. x.(i-k) >.
    done;
    !sum)
   in
   Array.init (Array.length x) y
 >.)>.
⇝                Characters 255-262:
        sum := .&lt; .~(!sum) +. .~(b.(k)) *. x.(i-k) >.
                                ^^^^^^^
Error: This expression has type float but an expression was expected of type
         float code")
      "人们可能已经预料到了关于" (Code "b.(k)")
      "的抱怨: 既然系数现在是已知的, 逃逸就不再合适了. 我们移除它:"
      (CodeB "let filter_staged : float array -> (float array -> float array) code =
  fun b -> .&lt;fun x ->
  .~(let m = Array.length b in
  .&lt;let y i =
    if i &lt; m-1 then x.(i) else
  .~(let sum = ref .&lt;0.0>. in
    for k = 0 to m-1 do
      sum := .&lt; .~(!sum) +. " (WB "b.(k)") " *. x.(i-k) >.
    done;
    !sum)
  in
  Array.init (Array.length x) y
 >.)>.
;;
⇝ val filter_staged : float array -> (float array -> float array) code = &lt;fun>")
      "突然之间, 就得到了能工作的生成器. 真的就那么简单吗? 让我们在样本系数上试一试:"
      (CodeB "filter_staged [| 0.5; 0.3; 0.2 |];;
⇝ - : (float array -> float array) code = .&lt;
fun x_7 ->
  let y_9 i_8 =
    if i_8 &lt; (3 - 1)
    then x_7.(i_8)
    else
      ((0.0 +. ((* CSP b *).(0) *. x_7.(i_8 - 0))) +.
         ((* CSP b *).(1) *. x_7.(i_8 - 1)))
        +. ((* CSP b *).(2) *. x_7.(i_8 - 2))
     in
  Array.init (Array.length x_7) y_9>.")
      "尽管技术上是正确的, 它却不完全是我们想要的: 虽然数组" (Code "b")
      "和索引现在都是已知的, 我们却还是以后才访问它的元素 (因此不得不将" (Code "b")
      "从当前阶段传送到未来阶段: 所以有了CSP).")
   ((Exercise) "在我们讨论解决方案之前, 对于如何解决这个问题有什么想法吗?")
   (P "既然" (Code "b.(k)") "出现在括号之内, 元素访问运算 (" (Q "点")
      ") 就只在运行生成的代码时才执行. 然而它现在就可以完成, "
      "因为它的两个参数都是已知的. 生成的代码应当包含数组访问的结果, "
      "而不是这个运算本身. 我们会想到let绑定: " (Code "let x = expr in body")
      "也是 (在按值调用的语言中) 先于" (Code "body") "对" (Code "expr") "求值, 只有"
      (Code "expr") "的结果在" (Code "body")
      "内使用. 我们的情形要求不仅更早地, 而且在更早的阶段对" (Code "b.(k)") "求值, "
      "而这可以通过相应地放置逃逸 (移到更早的阶段) 和括号 (将结果转移回未来) 来安排:"
      (CodeB "let filter_staged : float array -> (float array -> float array) code =
  fun b -> .&lt;fun x ->
  .~(let m = Array.length b in
  .&lt;let y i =
    if i &lt; m-1 then x.(i) else
    .~(let sum = ref .&lt;0.0>. in
       for k = 0 to m-1 do
         sum := .&lt; .~(!sum) +. .~(" (WB "let bk = b.(k) in .&lt;bk>.") ") *. x.(i-k) >.
       done;
    !sum)
  in
  Array.init (Array.length x) y
 >.)>.
;;
⇝ val filter_staged : float array -> (float array -> float array) code = &lt;fun>")
      "这个let表达式也可以从逃逸中提出来:"
      (CodeB "let filter_staged : float array -> (float array -> float array) code =
  fun b -> .&lt;fun x ->
  .~(let m = Array.length b in
  .&lt;let y i =
    if i &lt; m-1 then x.(i) else
  .~(let sum = ref .&lt;0.0>. in
    for k = 0 to m-1 do
     " (WB "let bk = b.(k) in") "
      sum := .&lt; .~(!sum) +. bk *. x.(i-k) >.
    done;
    !sum)
  in
  Array.init (Array.length x) y
 >.)>.
;;
⇝ val filter_staged : float array -> (float array -> float array) code = &lt;fun>")
      "经过这个小小的改动, 生成的滤波器代码"
      (CodeB "filter_staged [| 0.5; 0.3; 0.2 |];;
⇝ - : (float array -> float array) code = .&lt;
fun x_10 ->
  let y_12 i_11 =
    if i_11 &lt; (3 - 1)
    then x_10.(i_11)
    else
      ((0.0 +. (0.5 *. x_10.(i_11 - 0))) +. (0.3 *. x_10.(i_11 - 1))) +.
        (0.2 *. x_10.(i_11 - 2))
     in
  Array.init (Array.length x_10) y_12>.")
      "看起来就相当接近理想了.")
   (P "最后来点乐趣, 试一试本教程随附的文件" (Code "filter.ml")
      "末尾附近的代码. 那段代码构建样本波形 (包括警报声) 并播放它们. 应用各种滤波器, "
      "听听区别!")
   (H4. "关于CSP的题外话" #:id "csp-digression")
   (P "我们刚刚为分阶段的滤波器生成的代码, 事实上, 比人们可能预期的更接近理想. "
      "回忆一下, 关键在于let表达式" (Code "let bk = b.(k) in .&lt;bk>.")
      ", 它在当前阶段获得了数组" (Code "b") "的第" $k "个元素, 并通过把那个值" (Code "bk")
      "放进括号之内而将其转移到了未来. 这意味着" (Code "bk")
      "是一个CSP. 我们怎么没有在生成的代码中看到任何" (Code "(* CSP *)")
      "呢 (但我们在先前那次不令人满意的尝试中却看到了很多)?")
   (P "CSP的故事相当复杂 {原注: 在" (Url "http://okmij.org/ftp/ML/MetaOCaml.html#CSP")
      "中有较为详细的讲述.}. 在" (Ref "power") "中, 我们谈论了像" (Code "*")
      " (或者, 在本章中, " (Code "+.") "和" (Code "*.")
      ") 这样的标准库函数. 标准库被期望为总是可用的, 无论是现在, "
      "还是以后编译和运行生成的代码的时候. 因此, "
      "生成的代码可以仅仅通过名字来引用这些函数.")
   (P "另一方面, 当一个局部的当前阶段标识符 (例如函数参数) 出现在括号之内时, "
      "生成的代码不能通过名字来引用它: "
      "该标识符在其中被绑定的那个局部作用域很可能远在生成的代码运行之前就已经退出了. "
      "这里我们不得不将绑定到该标识符的值从当前阶段传送到未来阶段. 准确地说, "
      "给定一个值, 我们必须构建求值为那个值的代码. 这种一般而言不可判定的" (Q "反求值")
      "就是使CSP如此复杂的原因.")
   (P "不过, 也有简单的情形: 语言为其提供了字面量记号的值, 例如数字, 字符串, 布尔值. "
      "例如, 求值为机器整数10的代码就是字面量" (Code "10")
      ". MetaOCaml自动构建这样的字面量:"
      (CodeB ".&lt;10>.
⇝ - : int code = .&lt;10>.

let n = 10 in .&lt;n>.
⇝ - : int code = .&lt;10>.")
      "两个表达式都生成带有字面量" (Code "10") "的代码. 在" (Code ".&lt;10>.")
      "的情形下, 我们自己输入了那个字面量. 在第二个表达式中, "
      "那个字面量是由MetaOCaml在运行生成器时构建的. "
      "浮点数和其他数值字面量以类似的方式处理.")
   (P "CSP的其他情形是复杂的. 对于函数值, "
      "产生求值为 (行为上) 相同的函数的代码一般而言是不可判定的. "
      "MetaOCaml采用了各种技巧, 例如构建一个指向生成器堆中对象的引用. 被打印为"
      (Code "(* CSP *)")
      "的就是这个堆指针. 当进行运行时代码特化并将特化的代码链接回正在运行的程序时, "
      "这样的堆指针恰恰是我们对于CSP所想要的. 当生成供以后离线使用的代码时, "
      "这个技巧就完全不灵了: 等到使用代码的时候, 生成器连同它的堆早就不复存在了.")
   (P "从历史上看, MetaOCaml强调运行时代码特化, 鼓励用户不要介意CSP, "
      "让MetaOCaml去施展它的魔法. 在本教程中, 我们想要提倡更少地依赖魔法. "
      "让我们试着对CSP更加留心; 特别地, 让我们使用模块" (Code "lift.ml") "中的运算, 例如"
      (Code "Lift_list(Lift_float).lift") " {译注: 原文此处写作"
      (Code "Lift_list(Lift_float.lift)")
      ", 应为笔误.}, 来将一个当前阶段的值显式地转换为会求值为该值的未来阶段的代码. "
      "我们将在后面的章节中看到例子.")
   (H3. "更聪明的特化" #:id "smarter")
   (P "先前的两个特化, 即" (Ref "filter-order") "和" (Ref "filter-coef")
      "中的特化, 完全展开了将输出样本作为滤波窗内输入样本的加权和来计算的循环. "
      "展开消除了迭代的开销, 代价是代码的大小. 在具有很多系数的高阶滤波器中, "
      "完全展开的循环可能会占用太多代码, 从而妨碍性能. 那么, " "保持循环原样就是更好的权衡.")
   (P "回顾" (Ref "filter-order") ", 我们现在来开发一个特化到已知滤波器阶数的" (Q "更聪明")
      "的滤波器. 如果阶足够小 (即小于某个阈值), 那么加权和的循环就被展开. 来自"
      (Ref "filter-order") "的特化的" (Code "filter_spine")
      "会负责这一点. 否则, 循环将保持原样. 因此, 作为第一次近似, 更聪明的"
      (Code "filter_spine") "如下:"
      (CodeB "let filter_spine_adaptive ?(threshold= 3) :
    spine_arr -> (float array -> float array) code = fun b ->
 let m = Array.length b in
 if m &lt;= threshold then
   filter_spine b
 else
   .&lt;fun x ->
      let y i =
       if i &lt; m-1 then x.(i) else
       let sum = ref 0.0 in
       for k = 0 to m-1 do
         sum := !sum +. b.(k) *. x.(i-k)
       done;
      !sum
    in
    Array.init (Array.length x) y>.")
      "尽管我们试图远离" (Q "不寻常") "的OCaml特性, 默认参数 (记作" (Code "?(threshold= 3)")
      ") 实在太好, 不容错过. 技术上说, " (Code "filter_spine_adaptive")
      "有两个参数, 阈值和系数的数组. 如果函数以" (Code "filter_spine_adaptive b")
      "的形式被调用, 那么" (Code "threshold") "取默认值" (Code "3") ". 在调用"
      (Code "filter_spine_adaptive ~threshold:2 b") "中, 默认值被显式地覆盖.")
   (P "然而代码没有被类型检查器接受:"
      (CodeB "⇝                  Characters 328-333:
           sum := !sum +. b.(k) *. x.(i-k)
                          ^^^^^
Error: This expression has type float code
       but an expression was expected of type float")
      "我们之前在" (Ref "filter-order") "中见过那个错误. 在那里, 我们给" (Code "b.(k)")
      "加上了逃逸, 而这又导致了整个循环的逃逸, 从而展开. 然而, "
      "问题可以用不同的方式来解决. 回忆一下, " (Code "b") "是一个" (Code "spine_arr") ", 即"
      (Code "float code array") ". 假如它是一个" (Code "dyn_arr") ", 即"
      (Code "float array code") ", 那么我们本可以将它作为" (Code "(.~b).(k)")
      "拼接到循环中, 从而得到类型检查器所期望的未来阶段的" (Code "float")
      "表达式. 因此, 问题就在于将" (Code "float code array") "转换为"
      (Code "float array code") ".")
   ((Exercise) "在" (Ref "power") "中, 我们将" (Code "spower: int code -> int code")
               "变成了类型为" (Code "(int->int) code") "的" (Code "spowern")
               ". 这个转换是一种" $eta "展开. 以此为提示, 试着在进一步阅读之前自己开发"
               (Code "float code array") "到" (Code "float array code")
               "的转换. 还有哪些分阶段的" $eta "展开可能会有用?")
   ((Exercise #:id "list-lift") "作为前一个练习的另一个提示, 试着先写出"
                                (Code "float code list -> float list code")
                                "的转换. 你看出它与CSP" --
                                "将一个列表转换为会求值为那个列表的代码" -- "的联系了吗?")
   (P "这个转换看起来很简洁, 尽管乍看之下也许不容易领会. "
      "关键的想法是将数组转换为列表, 然后再转换回数组 (但是在未来阶段). "
      "既然列表是归纳的数据结构, 构建列表的代码就是直接的 (见" (Ref "list-lift") ")."
      (CodeB "let dyn_arr_of_spine_arr : spine_arr -> dyn_arr = fun xa ->
  .&lt;Array.of_list
    .~(Array.fold_right (fun x acc -> .&lt;.~x :: .~acc>.) xa .&lt;[]>.)>.")
      "测试一下,"
      (CodeB "dyn_arr_of_spine_arr [| .&lt;1.>.; .&lt;2.>.; .&lt;3.>. |]
⇝ - : dyn_arr = .&lt;Array.of_list [1.; 2.; 3.]>."))
   (P "自适应的特化滤波器代码现在就完成了:"
      (CodeB "let filter_spine_adaptive ?(threshold= 3) :
    spine_arr -> (float array -> float array) code = fun b ->
 let m = Array.length b in
 if m &lt;= threshold then
   filter_spine b
 else
   .&lt;" (WB "let bdyn = .~(dyn_arr_of_spine_arr b) in") "
     fun x ->
      let y i =
       if i &lt; m-1 then x.(i) else
       let sum = ref 0.0 in
       for k = 0 to m-1 do
         sum := !sum +. " (WB "bdyn.(k)") " *. x.(i-k)
       done;
      !sum
    in
    Array.init (Array.length x) y>.
⇝ val filter_spine_adaptive :
     ?threshold:int -> spine_arr -> (float array -> float array) code = &lt;fun>")
      "我们用let绑定了转换后的系数数组, 这样未来阶段数组的内存就在循环之外分配" --
      "甚至在函数" (Code "y") "之外" -- "而不是在循环的每次迭代时分配. "
      "我们可以容易地在生成的代码中看到这一点 (给定足够高的阶: 在我们的情形下为3)"
      (CodeB ".&lt;fun b1 b2 b3 b4 ->
            .~(filter_spine_adaptive [| .&lt;b1>.; .&lt;b2>.; .&lt;b3>.; .&lt;b4>. |])>.
⇝ - : (float -> float -> float -> float -> float array -> float array) code =
.&lt;
fun b1_28 -> fun b2_29 -> fun b3_30 -> fun b4_31 ->
    let bdyn_32 = Array.of_list [b1_28; b2_29; b3_30; b4_31] in
    fun x_33 ->
      let y_37 i_34 =
        if i_34 &lt; (4 - 1)
        then x_33.(i_34)
        else
          (let sum_35 = Pervasives.ref 0.0 in
           for k_36 = 0 to 4 - 1 do
             sum_35 :=
               ((! sum_35) +. ((bdyn_32.(k_36)) *. (x_33.(i_34 - k_36))))
           done;
           ! sum_35)
         in
      Array.init (Array.length x_33) y_37>.")
      "我们达到了想要的结果. 然而还留有一丝不满. 首先, "
      "我们实际上不得不为不同的特化层次写了两遍滤波器代码. 其次, "
      "我们幸运地有先见之明, 恰好在正确的地方用let绑定了系数的数组. 这显然是值得的. "
      "更值得的则是更少地依赖运气和先见之明, 让let绑定在需要的地方, 在正确的位置" (Q "自动")
      "出现. 这两个愿望都是可以达到的, 就在后面的章节中. 继续读下去吧!")
   (H3. "进一步的挑战" #:id "filter-challenges")
   (P "我们刚刚构建的特化的滤波器代码接近理想, 但还不完全是. 我们注意到了无用的运算"
      (Code "i-0") "以及与" (Code "0.0")
      "的相加. 还有一个更重要的问题, 在回声滤波器中看得最清楚:"
      (MB (&= $y_i (&+ (&i* (~ $1 (&+ $1 $alpha)) $x_i) (&i* (~ $alpha (@ (&+ $1 $alpha))) (_ $x (&- $i $P))))))
      "其中延迟 (对应于" $P ") 应当约为0.2秒, 而" $alpha "约为0.95. 在特化的回声代码"
      (CodeB "let alpha = 0.95 in let alpha1 = 1. +. alpha in
 filter_staged [| 1. /. alpha1; 0.; 0.;0.;0.;0.;0.; alpha /. alpha1 |];;
⇝ - : (float array -> float array) code = .&lt;
fun x_16 ->
  let y_18 i_17 =
    if i_17 &lt; (8 - 1)
    then x_16.(i_17)
    else
      (((((((0.0 +. (0.512820512821 *. (x_16.(i_17 - 0)))) +.
              (0. *. (x_16.(i_17 - 1))))
             +. (0. *. (x_16.(i_17 - 2))))
            +. (0. *. (x_16.(i_17 - 3))))
           +. (0. *. (x_16.(i_17 - 4))))
          +. (0. *. (x_16.(i_17 - 5))))
         +. (0. *. (x_16.(i_17 - 6))))
        +. (0.487179487179 *. (x_16.(i_17 - 7)))
     in
  Array.init (Array.length x_16) y_18>.")
      "中, 与零的乘法很显眼. 要让回声可以听见, 延迟应当至少为0.2秒, 而这换算成很多" --
      "数以千计" -- "与零的乘法.")
   (P "我们能指望优化编译器移除与" (Code "0.0") "的浮点乘法吗? 要是另一个乘数是"
      (Code "inf") "或者" (Code "NaN") "呢? 要使这个优化可以应用, 需要一个先验的知识, "
      "即输入信号的样本总是正常的浮点数. 情况往往就是这样, 有效的优化依赖于领域知识, "
      "因而通常得不到通用优化编译器的支持. "
      "这就是为什么编写融入了领域特定的专家知识的生成器是如此重要.")
   (P "数字滤波器是一个丰富而令人愉悦的领域, 其中有许多有趣的项目. 可以进一步尝试:"
      (Ul (Li "不同的边界条件和平滑窗;")
        (Li "生成用于原地滤波的代码;")
        (Li "摆弄声音;")
        (Li "为特定种类的滤波器 (低通, 双抽头等) 实现一种设计方法论;")
        (Li "为滤波器设计编写一个框架, 图形化的或者其他形式的.")))
   (H3. "回顾" #:id "filtering-recap")
   (P "滤波的例子教给我们循环展开, 以及let插入在将计算移到更早阶段时所起的作用. "
      "我们亲眼看到了有效的优化往往依赖于领域知识. "
      "我们也看到了MetaOCaml对于所需的优化而言足够强大, 但迄今为止的技术都是特设的. "
      "我们需要一种系统性的设计, 用分离的组件来构建优化. 我们需要DSL. "
      "本教程的其余部分将构建一门用于线性代数的DSL.")))
(define (ch4)
  (list
   (H2. "线性代数DSL: 复向量算术与数据布局" #:id "data-layout-chapter")
   (P "我们转向生成最优代码的系统性方法. 我们的目标是以清晰, 显然正确的方式, "
      "以接近于领域专家所使用的记号来编写代码" --
      "然后将该记号解释为代码生成器, 并逐一添加优化. 每个优化都体现了领域知识, "
      "应由领域专家独立地开发. 与之前的章相对, 我们将特化和优化代码, "
      "而无须不断重写和注解它.")
   (P "使优化成为模块化的且可复合的, 是一门公共的领域特定语言 (DSL)" --
      "或者准确地说, 是一种特定的DSL实现技术: 所谓的tagless-final风格 "
      (Cite "kiselyov2012" "(Kiselyov, 2012;") " "
      (Cite "carette2009" "Carette et al., 2009)")
      ". 当将一门DSL嵌入OCaml这样的宿主语言时, "
      "常见的做法是将DSL表达式表示为某个代数数据类型的值: 每种DSL语言形式, "
      "例如数值字面量或者加法, 都对应于那个数据类型的一个数据构造子. 这是所谓的"
      (Q "深嵌入") ". tagless-final方法则是另一种选择. "
      "它被定义为从DSL表达式到宿主语言 (OCaml) 的值的映射, "
      "这些值因而充当了表达式的意义, 或者说指称. 该映射是复合性的: "
      "每种DSL表达式形式都对应于一个宿主函数, "
      "它根据其直接组成部分的意义来计算该形式的意义. "
      "tagless-final方法因而将一门DSL表示为一个 (抽象代数意义上的) 代数, 也称为"
      (Q "代数结构")
      ". 可以选择各种OCaml值的集合来充当DSL表达式的意义. 换言之, 可以根据手头的任务, "
      "以不同的方式来解释同一个表达式. 代码生成器不过是一种解释. "
      "tagless-final风格的DSL是可扩展的: 可以随意添加特性, "
      "而不会破坏任何早先编写的代码. 解释也是可扩展的, (领域特定的)优化可以按需添加. "
      "DSL是有类型的. 解释" -- "代码生成器" --
      "像MetaOCaml本身一样, 是有类型的. 因此, 生成的代码总会是良形式的, 卫生的, "
      "良类型的. 类型不仅防止明显错误的生成器; 它们还会帮助编写生成器. 因此, "
      "在本章以及后续各章中, 我们将开发以tagless-final风格嵌入(Meta)OCaml的DSL.")
   (P "我们的主题是线性代数. 本章处理向量-向量运算" -- "所谓的BLAS Level 1 "
      (Cite "blas2017" "(BLAS)") -- "以及数据布局. " (Ref "matvec-chapter")
      "继续讨论矩阵-向量运算 (BLAS Level 2), 代数化简以及领域特定的稀疏矩阵优化. "
      "我们的DSL代码将看起来像这样"
      (CodeB "let vmult vout v1 v2 = vout := v1 *. v2
let mvmult vout a v  = vout := a * v")
      "采用许多人所熟悉的类似Matlab的记号" --
      "然而却生成一些人所熟悉的, 特化到特定数据布局的命令式循环. 顺便一提, "
      "这里丝毫不见括号和逃逸的踪影. 确实, 有了选取得当的抽象, "
      "面向用户的代码 (以及许多优化层) 没有明显的分阶段注解. "
      "它们只出现在非常低层的生成器中.")
   (H3. "数据布局问题" #:id "data-layout")
   (P "这个问题是由东京大学的HPC研究者须田礼仁 (Reiji Suda) 提出的" --
      "作为湘南挑战 (Shonan Challenges) 的一部分, " "这是由HPC研究者向元程序员提出的挑战 "
      (Cite "aktemur2013" "(Aktemur et al., 2013)")
      ". 该问题是针对特定数据表示的一种现实的特化. "
      "有些计算机体系结构偏爱所谓的结构体的数组 (array of structures), "
      "而GPU和向量处理器则偏爱数组的结构体 (structure of arrays). "
      "将一个程序从GPU移植到超级计算机, 或者反过来, 需要改变数据表示. "
      "目标是将这样的改变自动化, 只实现算法一次, 然后机械地将其调整到不同的数据布局.")
   figure-4.1
   (P "具体而言, 问题是要实现两个复向量的逐点乘法, 并且要以这样一种方式来实现, "
      "即允许容易地特化到不同的复向量表示:"
      (Ul (Li (Code "float cmplx array") " " (Br) "其元素是复数的数组: 复数是" $Re:part "部和" $Im:part "部的浮点数序对. 这种所谓的结构体的数组表示在基于缓存的机器中很流行.")
        (Li "分离的" (Code "float array") " (" $Re:part "部) 和" (Code "float array") " (" $Im:part "部) " (Br) "这种数组的结构体表示对于向量处理器和GPU而言更为可取.")
        (Li "单个" (Code "float array") ": 前一半是" $Re:part "部, 后一半是" $Im:part "部 (上一种的变体).")))
   (P (FigRef "figure-4.1" "图4.1")
      "示意性地比较了不同的布局. 为了使区别更加明显, 让我们比较将实数" (Code "1")
      "存储到复数组第一个元素中的代码的两个版本. 一个版本处理" (Code "float cmplx array")
      ", 另一个处理数组的结构体" (Code "float array cmplx") ". (尽管我们还没有精确地引入"
      (Code "cmplx") "数据类型, 代码应当是不言自明的):"
      (CodeB "let store_one_aos : float cmplx array -> unit = fun v ->
  v.(0) &lt;- {re= 1.0; im= 0.0}

let store_one_soa : float array cmplx -> unit = fun v' ->
  v'.re.(0) &lt;- 1.0;
  v'.im.(0) &lt;- 0.0"))
   (P "我们应当能够为所有这些不同的表示自动生成不同版本的代码. "
      "添加新的 (例如打包的) 表示也应当是容易的.")
   (H3. "抽象算术" #:id "arithmetic")
   (P "我们从为可以相加和相乘的事物设计一门DSL来开始系统性的方法. "
      "这看起来可能是一个奇怪的起点, 特别是对HPC实践者而言: 算术在HPC中是如此基本, "
      "以至于对其运算的任何开销都是不可容忍的. "
      "愤世嫉俗者可能会将我们的DSL看作沉溺于抽象废话 (abstract nonsense) 的借口. "
      "然而我们很快就会看到, 我们的抽象既是实用的, 而且最终也是无开销的.")
   (P "我们将再次在与MetaOCaml顶层的互动中开发代码, 提交定义, 检视MetaOCaml的响应, "
      "立刻测试所定义的函数和生成器. 作为准备, 让我们调用" (Code "metaocaml")
      "并开始一个新的会话. (本章的完整代码在随附的文件" (Code "ring.ml") ", "
      (Code "vector.ml") ", " (Code "complex.ml") "中.)")
   (P "我们从极小的DSL开始, 只有目前所需的运算. 以后总是可以添加更多: "
      "可扩展性是tagless-final方法的强项. 目前, 我们需要一个我们可以进行加, 减, "
      "乘的对象的集合, 其中有两个特异的元素零和一. "
      "这一集运算可以安排成一个所谓的(模块)签名:"
      (CodeB "module type RING = sig
  type t
  val zero : t
  val one : t
  val add : t -> t -> t
  val sub : t -> t -> t
  val mul : t -> t -> t
end")
      "声明" (Code "type t")
      "给予了我们的对象的类型以 (非常缺乏想象力的) 名字. 该类型是抽象的: 除了它的名字"
      (Code "t") "之外, 对它一无所知. 具体的实现会将" (Code "t")
      "实现为浮点数或者复数, 等等. 然而DSL代码不能知道或者依赖于" (Code "t")
      "的具体实现 (OCaml的类型系统会负责这一点), 因而仍然适用于所有可能的实现. "
      "我们本可以选择像" (Code "+%") "甚至" (Code "+") "这样更花哨的名字来代替" (Code "add")
      ".")
   (P "目前我们仅仅定义了" (Code "t")
      "上运算的名字及其元数. 这些运算被隐含地假定满足熟悉的性质: " (Code "add")
      "是交换的和结合的, 单位元为" (Code "zero") "; " (Code "mul") "是结合的, 单位元为"
      (Code "one") "而零元为" (Code "zero") "; " (Code "mul") "对" (Code "add")
      "分配. 总之, 我们定义了一个数学上的" (Em "环")
      ". 我们还没有在任何地方陈述这些代数定律. 我们将在" (Ref "matvec-chapter")
      "中谈到它们.")
   (P "可以将签名" (Code "RING") "看作定义了一门带有两个常量和三个运算的小型DSL. (事实上, "
      "这就是tagless-final的立场.) 这门DSL可以立刻使用:"
      (CodeB "module ExArith(R:RING) = struct
  open R
  let xsq1 x = add (mul x x) one
end
⇝ module ExArith : functor (R : RING) -> sig val xsq1 : R.t -> R.t end")
      "例如, 用来编写将其参数平方再加一的函数. 第一行表明, " (Code "RING")
      "的实现从后面的DSL表达式" (Code "xsq1")
      "中被抽象掉了. 技术上说, tagless-final的DSL表达式采取" (Em "函子") "的形式, 以"
      (Code "RING") "的实现" -- "任何实现" -- "为参数. 除了" (Code "let xsq1 x = ...")
      "那一行之外, 其他各行都是样板, 它们几乎从不改变, 而且可以自动化 (例如, 如"
      (Cite "yallop2016" "Yallop (2016)") " 使用" (Cite "white2014" "White et al. (2014)")
      " 的技术所阐明的那样). 然而, 我们在本教程中将避免使用句法糖, "
      "以保持其广泛地可理解和可移植.")
   (P "我们应当顺便提一下, (不可否认, 笨拙的)模块记号并不是严格必需的. 我们也可以写"
      (CodeB "let xsq1 (type a): (module RING with type t = a) -> (a->a) =
  fun (module R) -> let open R in
    fun x -> add (mul x x) one
⇝ val xsq1 : (module RING with type t = α) -> α -> α = &lt;fun>")
      "其中" (Code "add (mul x x) one")
      "是一个普通的OCaml表达式. 我们将前面样板部分的解释留作练习; 顺便一提, "
      "它也可以被缩写. 此后, 我们将使用更老的, 更常规的, 尽管笨拙的模块记号.")
   (P "为了试用刚才定义的DSL函数, 我们需要一个" (Code "RING")
      "的实现. 浮点数 (在很好的近似下) 构成一个环 {原注: 将一个中缀运算包在圆括号中, "
      "就使它成为一个二元函数: " (Code "(+.) x y") "因而等价于" (Code "x +. y") ". 事实上, "
      (Code "(+.)") "被当作任何其他标识符来对待. 特别地, 任何模块都可以定义它自己版本的"
      (Code "(+.)") "运算. 为了消除歧义, 我们用定义它的模块的名字来限定标识符. "
      (Code "Pervasives") "是最基本的, 初始就打开的OCaml模块的名字.}:"
      (CodeB "module RingFloat = struct
  type t = float
  let zero = 0.
  let one = 1.
  let add = Pervasives.( +. )
  let sub = Pervasives.( -. )
  let mul = Pervasives.( *. )
end")
      "模块头之后的第一行表明, 抽象类型" (Code "t") "被实现为OCaml的" (Code "float")
      ". 运算是标准的" (Code "float") "算术. 将这个实现提供给" (Code "ExArith")
      ", 就给出了将其浮点参数平方再加一的函数" (Code "xsq1")
      ". 我们可以试用这个函数, 比如将其应用于" (Code "2.0") ":"
      (CodeB "let f = let module M = ExArith(RingFloat) in M.xsq1
 in f 2.0
⇝ - : RingFloat.t = 5.")
      "采用另一种记号的例子看起来甚至更加简单:"
      (CodeB "let f = xsq1 (module RingFloat)
 in f 2.0
⇝ - : RingFloat.t = 5."))
   (P (Code "RING") "还有许多其他实现, 例如:"
      (CodeB "module RingFloatCode = struct
  type t = float code
  let zero = .&lt;0.>.
  let one = .&lt;1.>.
  let add = fun x y -> .&lt;.~x +. .~y>.
  let sub = fun x y -> .&lt;.~x -. .~y>.
  let mul = fun x y -> .&lt;.~x *. .~y>.
end")
      "这里, " (Code "add") "不再将浮点数相加. 它现在是加法的" (Em "生成器") ". 将"
      (Code "RingFloatCode") "传递给完全相同的DSL表达式" (Code "ExArith") ", 就给予了"
      (Code "xsq1") "以不同的解释. 它现在是一个生成器了!"
      (CodeB "let f = let module M = ExArith(RingFloatCode) in M.xsq1
  in .&lt;fun x -> .~(f .&lt;x>.) >.
⇝ - : (float -> float) code = .&lt;fun x_3 -> (x_3 *. x_3) +. 1.>."))
   (P "这就是抽象的回报: " (Q "一次编写, 到处运行")
      ". 一旦定义, 一个DSL表达式既可以被解释为当前阶段的计算 (现在运行, 用于测试), "
      "也可以被解释为代码生成器. 上一个例子中生成的代码"
      (Code ".&lt;fun x_3 -> (x_3 *. x_3) +. 1.>.")
      "没有模块, 函子和其他抽象的痕迹; 它只使用内置的OCaml浮点运算, "
      "因而达到了你在OCaml中所能做到的最快速度. 正如所许诺的, " (Code "RING")
      "抽象最终没有开销: 确实是无负罪感的抽象.")
   (P (Ref "matvec-chapter") "展示了更多" (Code "RING")
      "的实现, 它们根据环的代数定律进行化简. 现在, 我们转向复数" -- "在一种表示中, 它们是"
      (Code "re") "部和" (Code "im") "部的序对:" (CodeB "type α cmplx = {re: α; im: α}")
      "由于技术上的原因 (所谓的构造子限制, 见" (Cite "kiselyov2014" "Kiselyov (2014)")
      "), 这个声明应当放在一个单独的文件, 比如" (Code "cmplx.mli") "中" -- "用"
      (Code "ocamlc -c cmplx.mli") "来编译, 并以如下方式引入顶层" (CodeB "open Cmplx")
      "如果复数的" (Code "re") "部和" (Code "im")
      "部在一个环中, 那么复数本身也在一个环中. 以下定义就是构造性的证明:"
      (CodeB "module RingCmplx(R:RING) = struct
  type t = R.t cmplx
  let zero = {re = R.zero; im = R.zero}
  let one = {re = R.one; im = R.zero}
  let add = fun x y ->
    {re = R.add x.re y.re;
     im = R.add x.im y.im}
  let sub = fun x y -> ...
  let mul = fun x y -> ...
end"))
   ((Exercise) "实现" (Code "RingCmplx") "中缺失的" (Code "sub") "和" (Code "mul") "运算.")
   (P "这意味着, " (Code "RingCmplx(RingFloat)") "是一个" (Code "RING")
      "的实现, 可以传递给完全相同的贯穿示例" (Code "ExArith") ", 从而给出平方加一函数" --
      "这次是在复浮点数上:"
      (CodeB "module FloatComplex = RingCmplx(RingFloat)
type float_complex = FloatComplex.t

let f = let module M = ExArith(FloatComplex) in M.xsq1
  in f {re= 2.0; im= 1.0} (* test *)
⇝ - : FloatComplex.t = {re = 4.; im = 4.}")
      "既然我们将不断使用复浮点数, 我们就为" (Code "RingCmplx(RingFloat)") "实现定义了缩写"
      (Code "FloatComplex") ", 并为其类型定义了" (Code "float_complex") ".")
   (P "我们还免费得到了复浮点数上" (Code "xsq1") "的生成器 (准确地说, 是生成器模板):"
      (CodeB "module FloatCodeComplex = RingCmplx(RingFloatCode)
type float_code_complex = FloatCodeComplex.t

let module M = ExArith(FloatCodeComplex) in M.xsq1
⇝ - : FloatCodeComplex.t -> FloatCodeComplex.t = &lt;fun>")
      "我们再次为实现模块和类型引入了缩写.")
   (P "为了方便地使用这个模板, 让我们定义"
      (CodeB "let of_complex_code : float cmplx code -> float_code_complex =
  fun x -> {re = .&lt;.~x.re>.; im = .&lt;.~x.im>.}
let of_code_complex : float_code_complex -> float cmplx code =
  fun {re;im} -> .&lt;{re = .~re; im = .~im}>.")
      "将一个数" -- "这次是复数" -- "平方加一的代码于是如下得到"
      (CodeB "let _ =
  let f = let module M = ExArith(FloatCodeComplex) in M.xsq1
  in .&lt;fun x ->
         .~(of_code_complex (f (of_complex_code .&lt;x>.)))>.
⇝ - : (float Cmplx.cmplx -> float Cmplx.cmplx) code = .&lt;
fun x_3 ->
  {Cmplx.im =
      (((x_3.re *. x_3.im) +. (x_3.im *. x_3.re)) +. 0.);
    Cmplx.re =
      (((x_3.re *. x_3.re) -. (x_3.im *. x_3.im)) +. 1.)
  }>."))
   ((Exercise) "解释" (Code "of_complex_code") "和" (Code "of_code_complex") "的目的.")
   ((Exercise) "编写另一个" (Code "RING") "的实现, 其中" (Code "t") "为"
               (Code "float cmplx code") ". 与" (Code "FloatCodeComplex")
               "相比, 它的优缺点是什么?")
   (H3. "抽象向量" #:id "vectors")
   (P "特化到各种向量内存布局的问题, 要求找到一种适当抽象的向量表示. "
      "普通的浮点数组可以看成是一个在某个整数范围上的函数" (Code "int -> float")
      " {原注: FORTRAN对于访问数组的第" $I "个元素和以参数" (Code "I")
      "调用函数使用了相同的记号" (Code "A(I)")
      ".}. 加以推广, 我们将 (输入) 向量定义为这样一个函数, "
      "它接受一个索引并返回该索引处的值; "
      "向量还携带向量在其上有定义的那个范围的最小和最大索引."
      (CodeB "type (ι,α) vec = Vec of ι * (ι -> α)") "索引" (Code "ι")
      "被假定为可枚举的类型. 为简单起见, 我们假定索引范围的下界取默认值零, "
      "而只携带上界: 索引范围的长度. 这个" (Code "vec") "有时被称为" (Q "拉向量")
      " (pull vector). 数组是可变的数据结构. 为了表示数组赋值, 我们引入" (Em "输出向量") ":"
      (CodeB "type (ι,α,ω) ovec = OVec of ι * (ι -> α -> ω)") "它是向量长度与"
      (Em "变更函数")
      "的序对. 后者接受一个索引和要存储在该索引处的值, 并返回更新后的向量的某种表示. "
      "对于破坏性赋值, 该结果" (Code "ω") "可以是" (Code "unit") ".")
   (P "为了对抽象向量有更好的感觉, "
      "让我们看看一个OCaml数组如何可以表示为输入向量与输出向量的序对:"
      (CodeB "let vec_of_array : α array -> ( (int,α) vec * (int,α,unit) ovec ) = fun a ->
 let n = Array.length a in
 ( Vec (n, fun i  -> a.(i)),
   OVec (n, fun i v -> a.(i) &lt;- v)
 )")
      "OCaml数组是破坏性地变更的, 因此, 变更函数的结果类型是" (Code "unit") ".")
   (P "抽象向量上的逐元素运算可以通用地, 一劳永逸地定义. 例如, "
      "map运算 (将用户提供的函数应用于每个元素)"
      (CodeB "let vec_map : (α -> β) -> (ι,α) vec -> (ι,β) vec =
 fun tf (Vec (n, f)) -> Vec (n, fun i -> tf (f i))")
      "以及它到两个参数的扩展"
      (CodeB "let zip_with : (α->β->γ) -> (ι,α) vec -> (ι,β) vec -> (ι,γ) vec =
  fun tf (Vec (n1,f1)) (Vec (n2,f2)) ->
    Vec (n1, fun i -> tf (f1 i) (f2 i))"))
   ((Exercise) "我们假定了zip的两个参数向量具有相同的大小. 试着放宽或者确保这个假定.")
   (P "向量赋值是" (Code "zip_with") "的一种变体, 其中第一个参数是输出向量"
      (CodeB "let vec_assign : (ι,α,ω) ovec -> (ι,α) vec -> (ι,ω) vec =
 fun (OVec (no,fo)) (Vec (ni,fi)) ->
   Vec(no, fun i -> fo i (fi i))")
      "回忆一下, 抽象向量既支持破坏性赋值, 也支持非破坏性赋值. "
      "输出向量的变更函数返回更新后的元素的一种表示. 因此, " (Code "vec_assign")
      "的结果是一个由元素赋值的结果组成的输入向量.")
   (P (Code "vec_assign")
      "的定义给出了一个提示, 即要在实践中使用向量还需要别的东西: 具体来说, "
      "是在它们之上进行迭代的运算. 单凭自身, " (Code "vec") "和" (Code "ovec")
      "描述了对向量元素统一进行的运算: 映射 (map). 我们还需要归约 (reduce).")
   (P "将向量作为整体的运算不是通用的: 它们依赖于索引和向量更新的特定表示. 因此, "
      "它们被定义为一个签名"
      (CodeB "module type VEC = sig
  type idx
  type unt
  val iter : (idx, unt) vec -> unt
end")
      "目前, 我们只需要一个运算" (Code "iter") ", 它是一般的归约对于特定的结果类型"
      (Code "unt") "的版本 (" (Code "unt")
      "意在成为一个幺半群: 一个值的集合, 带有一个具有中性元素的结合的二元运算).")
   (P "对于表示普通数组的向量, 一种实现是:"
      (CodeB "module VecSta = struct
  type idx = int
  type unt = unit

  let iter (Vec (n,body)) =
    for i= 0 to n-1 do
      body i
    done
end"))
   (H3. "向量算术DSL" #:id "vector-dsl")
   (P "我们已经具备了向量-向量 (类似BLAS 1的) 运算DSL的所有部件, "
      "可以达成我们的目标了: 写得清晰而又高效的逐元素向量乘法.")
   (P "以下两个运算将使任务更容易: 向量赋值和逐元素乘法的缩写 {原注: 回忆一下, "
      (Code "( := )") "是中缀运算" (Code ":=") "的函数名. " (Code "BLAS1")
      "模块因而定义了它自己的版本, 与" (Q "标准") "的" (Code "Pervasives.( := )") "不同.}:"
      (CodeB "module BLAS1(R: RING)(A: VEC) = struct
  open R
  open A

  let ( := ) vout vin = iter (vec_assign vout vin)
  let ( *. ) v1 v2 = zip_with mul v1 v2
end")
      "它们以一个" (Code "RING") "实现 (它定义了乘法) 和一个" (Code "VEC")
      "实现 (它表明如何在输出向量的所有元素上执行" (Code "vec_assign") ") 为参数.")
   (P "将两个向量" (Code "v1") "和" (Code "v2") "逐元素相乘并把结果放入" (Code "vout")
      "的所要的运算采取以下形式"
      (CodeB "module VMULT(R: RING)(A: VEC) = struct
  module L = BLAS1(R)(A)
  open L
  let vmult vout v1 v2 =  vout := v1 *. v2
end")
      "忽略样板 (将刚刚定义的便利运算引入作用域), 代码是清晰的, 类似于Matlab的. "
      "它显然是正确的. 我们甚至可以立刻试用它, 来将复数的OCaml数组相乘:"
      (CodeB "let vmult :
    float_complex array -> float_complex array -> float_complex array -> unit =
  fun vout v1 v2 ->
    let n = Array.length vout in
    let vout = OVec (n, fun i v -> vout.(i) &lt;- v) in
    let v1  = Vec (n,fun i -> v1.(i)) in
    let v2  = Vec (n,fun i -> v2.(i)) in

    let module V = VMULT(FloatComplex)(VecSta) in
    V.vmult vout v1 v2")
      "这段代码用复浮点数运算的实现来实例化通用的" (Code "VMULT")
      ", 并将OCaml数组映射到抽象向量 (就像之前" (Code "vec_of_array") "中那样). 我们可以将"
      (Code "vmult") "应用于三个合适的数组并查看结果.")
   (P "以不同的方式实例化" (Code "VMULT")
      "或者改变抽象向量映射, 就给出了针对复数或复数组的不同表示的" (Code "vmult")
      "版本. 然而, 我们为这种一般性付出了多层间接的代价: 函子, 第一级函数, 等等. "
      "抽象的开销可以通过代码生成来消除, 这将在接下来展示.")
   (H3. "编译向量DSL" #:id "compiling-vector")
   (P "我们现在将完全相同的" (Code "VMULT") "向量乘法代码解释为代码生成器" --
      "更准确地说, 是针对复向量不同内存布局的一族生成器. "
      "其净效果就是我们的DSL的一个编译器.")
   (P "除了一个部分, 即在未来阶段数组上的迭代之外, 我们已经具备了编译器的所有部分. "
      "这里我们把它加上:"
      (CodeB "module VecDyn = struct
  type idx = int code
  type unt = unit code

  let iter (Vec (n,body)) =
    .&lt;for i= 0 to (.~n)-1 do
      .~(body .&lt;i>.)
    done>.
end")
      (Code "(int,float) vec") "显然是当前阶段的: 给定一个" (Code "int")
      "索引, 我们现在就得到了相应的, 同样是当前阶段的" (Code "float") "值. 反过来, "
      (Code "(int code, float code) vec") "则完全处于未来. 就连它的长度 (它是"
      (Code "int code") ") 现在也不是已知的.")
   ((Exercise) (Code "(int,float code) vec") "表示什么?")
   ((Exercise) "未来阶段的输出向量的类型是什么?")
   (P "一旦我们将索引的类型定为" (Code "int code") ", 将" (Code "unt") "的类型定为"
      (Code "unit code") ", 在未来向量上迭代的代码" (Code "iter") "就自己写出了自己. 我们从"
      (Code "VecSta") "复制" (Code "iter")
      "的代码, 并让类型检查器告诉我们该把分阶段注解放在哪里.")
   (P "先前编写的同一个向量乘法" (Code "VMULT") ", 一旦用" (Code "RING") "和" (Code "VEC")
      "的生成代码的实现来实例化, 就可以变成一个生成器:"
      (CodeB "let module V = VMULT(FloatCodeComplex)(VecDyn) in
 V.vmult
⇝ - : (VecDyn.idx, FloatCodeComplex.t, VecDyn.unt) ovec ->
    (VecDyn.idx, FloatCodeComplex.t) vec ->
    (VecDyn.idx, FloatCodeComplex.t) vec -> VecDyn.unt
= &lt;fun>"))
   (P "将这个代码模板变成代码的方式, 类似于" (Ref "power") "中将" (Code "spower")
      "模板转换为" (Code "spowern") "代码的方式. 然而, 我们现在对复向量的表示有了选择. "
      "设我们想要针对结构体的数组情形 (即" (Code "float_complex array") ") 的"
      (Code "vmult") "代码. 代码生成器应当具有以下签名和总体形状 (类似于" (Ref "power") "的"
      (Code "spowern") "):"
      (CodeB "let vmult_ca :
  (float_complex array -> float_complex array -> float_complex array -> unit) code
  = .&lt;fun aout a1 a2 ->
    let n = Array.length aout in
 .~(let vout = OVec (.&lt;n>., fun i v -> ... ) in
    let v1  = Vec (.&lt;n>.,fun i -> ... ) in
    let v2  = Vec (.&lt;n>.,fun i -> ... ) in
    let module V = VMULT(FloatCodeComplex)(VecDyn) in
    V.vmult vout v1 v2)
 >.")
      "我们必须定义如何将未来阶段的" (Code "float_complex array") "表示为" (Code "V.vmult")
      "模板所需要的" (Code "(VecDyn.idx, FloatCodeComplex.t) vec") "和"
      (Code "(VecDyn.idx, FloatCodeComplex.t, VecDyn.unt) ovec") ". 回忆一下, "
      (Code "(VecDyn.idx, FloatCodeComplex.t) vec") "将" (Code "int code")
      "索引映射到该索引处的" (Code "FloatCodeComplex.t") " (即" (Code "float code cmplx")
      ") 值. 第一个版本"
      (CodeB "let vmult_ca :
  (float_complex array -> float_complex array -> float_complex array -> unit) code
  = .&lt;fun aout a1 a2 ->
    let n = Array.length aout in
 .~(let vout = OVec (.&lt;n>., fun i v -> " (WB ".&lt;aout.(.~i) &lt;- .~v>.") " ) in
    let v1  = Vec (.&lt;n>.,fun i -> " (WB ".&lt;a1.(.~i)>.") " ) in
    let v2  = Vec (.&lt;n>.,fun i -> " (WB ".&lt;a2.(.~i)>.") " ) in
    let module V = VMULT(FloatCodeComplex)(VecDyn) in
    V.vmult vout v1 v2)
 >.
⇝ Characters 397-401:
      V.vmult vout v1 v2)
              ^^^^
Error: This expression has type
         (VecDyn.idx, float_complex code, unit code) ovec
       but an expression was expected of type
         (VecDyn.idx, FloatCodeComplex.t, VecDyn.unt) ovec
       Type float_complex code is not compatible with type
         FloatCodeComplex.t = RingFloatCode.t Cmplx.cmplx")
      "导致了类型不匹配的错误: 发现的是" (Code "float_complex code") ", 而需要的是"
      (Code "float code cmplx") ". 幸运的是, 我们已经定义了在这些类型之间转换的函数"
      (Code "of_complex_code") "和" (Code "of_code_complex") ". 插入它们"
      (CodeB "let vmult_ca :
  (float_complex array -> float_complex array -> float_complex array -> unit) code
  = .&lt;fun aout a1 a2 ->
    let n = Array.length aout in
 .~(let vout = OVec (.&lt;n>., fun i v -> .&lt;aout.(.~i) &lt;- .~(" (WB "of_code_complex") " v)>. ) in
    let v1  = Vec (.&lt;n>.,fun i -> " (WB "of_complex_code") " .&lt;a1.(.~i)>. ) in
    let v2  = Vec (.&lt;n>.,fun i -> " (WB "of_complex_code") " .&lt;a2.(.~i)>. ) in
    let module V = VMULT(FloatCodeComplex)(VecDyn) in
    V.vmult vout v1 v2)
 >.
⇝ val vmult_ca :
  (float_complex array -> float_complex array -> float_complex array -> unit)
  code = .&lt;
  fun aout_14 ->
    fun a1_15 ->
      fun a2_16 ->
        let n_17 = Array.length aout_14 in
        for i_18 = 0 to n_17 - 1 do
          aout_14.(i_18) &lt;-
            {im =
                (a1_15.(i_18)).re *. (a2_16.(i_18)).im +.
                   (a1_15.(i_18)).im *. (a2_16.(i_18)).re;
              re =
                (a1_15.(i_18)).re *. (a2_16.(i_18)).re -.
                   (a1_15.(i_18)).im *. (a2_16.(i_18)).im
            }
        done>.")
      "就给出了想要的生成器. 代码看起来是最优的, 没有函子, "
      "用来访问数组元素的第一级函数或者其他间接的痕迹.")
   ((Exercise) "人们还会希望代码中有一个优化: 将" (Code "a1_15.(i_18)")
               "绑定到一个局部变量. 你觉得我们可以如何插入这样一个let语句?")
   (P "向量抽象的意义在于处理不同的布局. 让我们为数组的结构体的情形构建" (Code "vmult")
      "代码:"
      (CodeB "let vmult_ac :
    (float array cmplx -> float array cmplx -> float array cmplx -> unit)
    code =
  .&lt;fun aout a1 a2 ->
    let n = Array.length aout in
 .~(let vout = OVec (.&lt;n>., fun i v -> ... ) in
    let v1  = Vec (.&lt;n>.,fun i -> ... ) in
    let v2  = Vec (.&lt;n>.,fun i -> ... ) in
    let module V = VMULT(FloatCodeComplex)(VecDyn) in
    V.vmult vout v1 v2)
 >.")
      "我们现在需要将未来阶段的" (Code "float array cmplx") "表示为一个"
      (Code "(VecDyn.idx, FloatCodeComplex.t) vec")
      "向量. 我们可以使用同样的老方法: 将未完成的代码提交给类型检查器, "
      "让它指出需要做什么. 我们很快就得到:"
      (CodeB "let vmult_ac :
    (float array cmplx -> float array cmplx -> float array cmplx -> unit)
    code =
 .&lt;fun aout a1 a2 ->
    let n = Array.length aout.re in
    let a1re = a1.re and a1im = a1.im and a2re = a2.re and a2im = a2.im in
  .~(let vout = OVec (.&lt;n>., fun i v ->
                             " (WB ".&lt;aout.re.(.~i) &lt;- .~(v.re); aout.im.(.~i) &lt;- .~(v.im)>.") ") in
     let v1  = Vec (.&lt;n>., fun i ->
                              " (WB "{re= .&lt;a1re.(.~i)>.;im= .&lt;a1im.(.~i)>.}") ") in
     let v2  = Vec (.&lt;n>., fun i ->
                              " (WB "{re= .&lt;a2re.(.~i)>.;im= .&lt;a2im.(.~i)>.}") ") in
     let module V = VMULT(FloatCodeComplex)(VecDyn) in
     V.vmult vout v1 v2)
  >.
⇝ val vmult_ac :
  (float array cmplx -> float array cmplx -> float array cmplx -> unit)
  code = .&lt;
  fun aout_19 ->
    fun a1_20 ->
      fun a2_21 ->
        let n_22 = Array.length aout_19.re in
        let a1re_23 = a1_20.re and a1im_24 = a1_20.im
        and a2re_25 = a2_21.re and a2im_26 = a2_21.im in
        for i_27 = 0 to n_22 - 1 do
          aout_19.re.(i_27) &lt;-
            a1re_23.(i_27) *. a2re_25.(i_27) -.
               a1im_24.(i_27) *. a2im_26.(i_27);
          aout_19.im.(i_27) &lt;-
            a1re_23.(i_27) *. a2im_26.(i_27) +.
               a1im_24.(i_27) *. a2re_25.(i_27)
        done>.")
      "代码再次看起来是最优的, 没有抽象和间接的痕迹.")
   (P "不过, HPC专家很可能会失望: 我们产生的是OCaml代码, "
      "而不是在高性能计算中占主导地位的C或FORTRAN. 问题不仅仅在于领先的C编译器, "
      "特别是FORTRAN编译器所执行的广泛的优化: OCaml库不容易与C或FORTRAN代码链接. "
      "然而, 理想比人们可能以为的要更近. 我们刚刚生成的代码是OCaml的" --
      "但处于OCaml的一个简单的命令式子集中, 没有高阶函数, 没有递归, "
      "更不用说更高级的设施了. 简而言之, 我们生成了类似FORTRAN的代码. "
      "将这种简化的OCaml代码自动翻译成C或FORTRAN是很诱人的. 这种翻译" -- "被称为"
      (Em "离岸") " (offshoring)" -- "确实已经在若干场合做过了 "
      (Cite "eckhardt2007" "(Eckhardt et al., 2007;") " "
      (Cite "takashima2015" "Takashima et al., 2015)")
      ". 当前的MetaOCaml已经对离岸提供了一些支持, "
      "甚至可能会在发行版中包括这种设施 {原注: 就其设计本身而言, "
      "离岸只处理OCaml的一个子集. 在现存的OCaml类型系统中难以描述该子集. 因此, "
      "对生成的代码进行离岸, 一般而言, 可能会以运行时错误告终. 然而, "
      "如果代码生成被封装在DSL解释器中, 就像我们在本章中一直在做的那样, "
      "那么DSL开发者就有条件确保生成的代码是可以离岸的. 这当然是DSL实现者的一个负担. "
      "然而最终用户可以放心, 每个DSL表达式都可以转换为高效的低层代码.}.")
   (H3. "回顾与进一步的挑战" #:id "data-layout-recap")
   (P "我们已经开始系统性地着手代码生成: 去理解问题领域 (在我们的情形下是线性代数), "
      "定义适合于该领域的抽象, 例如" (Code "RING") "和" (Code "VEC")
      ", 用这些抽象来编写想要的算法" --
      "然后设计解释, 作为普通的OCaml代码 (用于测试) 以及作为代码生成器. "
      "在设计领域抽象时, 我们应当只考虑什么对领域专家来说最有意义. "
      "我们不应当担心抽象在创建闭包, 函子和间接方面的代价" --
      "我们学到的技术将确保抽象的代价由生成器承担, 而在生成的代码中消失. "
      "这种方法 (定义环, 域以及不同布局的数组) 的早期起源可以在"
      (Cite "carette2011" "Carette和Kiselyov (2011)")
      " 中看到, 该文处理了一个复杂得多的问题, 即生成针对矩阵表示, 数值领域, "
      "原地操作以及更多方面而特化的Gauss消元代码.")
   (P "向量算术还提供了许多进一步的练习和挑战:"
      (Ul (Li "尝试复向量布局的其他选择 (例如, 类似C的" (Code "Bigarray") ").")
        (Li "尝试复数的极坐标表示.")
        (Li "为其他复向量运算生成代码, 例如计算" (&+ (&i* $a $x_i) $y_i) ", 其中" $a "是标量. (后一运算的常用BLAS名称是" (Code "caxpy") ", 其中'p'代表plus.)"))
      "所有这些扩展都应当模块化地添加, 重用已经编写的代码和已经实现的DSL.")))
(define (ch5)
  (list
   (H2. "线性代数DSL: 矩阵-向量运算与模块化优化" #:id "matvec-chapter")
   (P "程序生成的许诺是, 使领域专家能够并且便于在高层次的抽象上编写和应用" (Q "优化遍")
      ", 从而由高层的, 显然正确的规约产生高效的代码.")
   (P "以高性能计算向分阶段社区提出的第一个湘南挑战 "
      (Cite "aktemur2013" "(Aktemur et al., 2013)") " 为例, 我们表明这一许诺得到了兑现. "
      "我们用领域专家所熟悉的类似Matlab的记号来编写矩阵-向量乘法" --
      "并最终得到有保证是良类型的, 且最优的, 特化到给定的大部分稀疏的矩阵的代码. "
      "我们由此扩展了上一章中引入的程序特化的系统性方法, 不仅处理特化, "
      "而且处理模块化的优化.")
   (P "为了维持静态保证, MetaOCaml不让我们检视生成的代码, 更不用说重排它了. "
      "尽管如此, 优化是可能的; 此外, 它们是模块化的, 并且有保证是健全的. "
      "它们在比对抽象句法树或者源代码字符串进行查找替换高得多的层次上执行. "
      "优化在小而分离的模块中开发, 并被逐一混入, 在每个小步骤之后检查它们的效果" --
      "而且被应用于原封不动的原始代码, 而无须重写甚至注解它. 它们是有类型的, "
      "且保持类型, 从而确保优化后的程序仍然是良类型的. "
      "尽管类型保持本身并不保证完全的正确性, 但它保证了健全性. "
      "当代码由高水平的领域专家而非专业的编译器编写者来优化时, "
      "防止用户搬起石头砸自己的脚是明智的.")
   (P "最终的结果是一门嵌入在MetaOCaml中的小型领域特定语言, "
      "它让我们编写高层的基础线性代数表达式, 并应用若干遍领域特定的优化, "
      "例如选择性的循环展开, 稀疏矩阵表示和代数化简.")
   (H3. "湘南挑战1" #:id "shonan")
   (P "该挑战来自生物信息学中的隐Markov模型 (HMM) 计算, "
      "它是要得到以下矩阵-向量乘法的高效代码"
      (MB (&= (_^ $v $i $prime) (sum (&= $k $0) (&- $n $1) (&i* (_ $a (&i* $i $k)) $v_k))))
      "其中矩阵" $a "是静态已知的, 并且大部分是稀疏的, 例如:"
      (MB (Mat ("0.5" "0." "0." "0.5" "0.") ("0." "0." "1." "0." "0.") ("0." "0." "0.2" "0.3" "0.5")))
      "在HMM中, 它的元素是转移概率. (严格来说, 湘南挑战 "
      (Cite "aktemur2013" "(Aktemur et al., 2013)") " 将问题简化到了二值的情形: 所有的元素"
      (_ $a (&i* $i $j))
      "要么是零要么是一, 即它是一个邻接矩阵.) 矩阵的一些行, 但并非所有行, 是稀疏的. "
      "在生物信息学的HMM中, 行数和列数可以高达30 000.")
   (P "挑战在于:"
      (Ul (Li "构建一门DSL来尽可能简单而清晰地将问题表达为" (Code "vout := a * v") ";")
        (Li "生成特化到静态已知的矩阵" (Code "a") "的高效代码. 代码应当经过代数化简, 即不包含形如" (Code "0 * e") ", " (Code "1 * e") ", " (Code "0 + e") "等的表达式. 矩阵行上的循环必须完全展开; 计算" (Code "v") "与矩阵行的内积的内层循环, " "只有在该行足够稀疏 (其非零元素少于某个固定的阈值) 的情况下才应当展开. " "对于上面的样例矩阵, 假定稀疏性阈值为3, 想要的代码应当看起来像这样:"))
      (CodeB "let mvmult_ideal : float array -> float array -> unit =
  fun vout v ->
   vout.(0) &lt;- 0.5 *. v.(0) + 0.5 *. v.(3);
   vout.(1) &lt;- v.(2);
   let sum = ref 0.0 in
     for j= 0 to n-1 do sum &lt;- sum +. a.(2).(j) *. v.(j) done;
   vout.(2) &lt;- sum;
  ..."))
   (P "主要的挑战在于" (Em "模块化地") "添加这些优化" --
      "外层循环展开, 选择性的内层循环展开, 代数化简. 模块性正是下面的解决方案区别于"
      (Cite "aktemur2013" "(Aktemur et al., 2013)") " 中所描述的那些方案的地方.")
   (H3. "BLAS 2 DSL" #:id "blas2")
   (P "我们的目标是得到最优代码, 作为高层的, 显然正确的规约的一种特化" --
      "精化. 第一步是为所想要的运算, 即将矩阵" (Code "a") "与向量" (Code "v")
      "相乘并把结果存储到" (Code "vout")
      "中, 选择记号. 我们采用熟悉的类似Matlab的记号, 这是在" (Ref "why-metaprogramming")
      "中许诺过的:" (CodeB "let mvmult vout a v = vout := a * v")
      "并通过逐字逐句地遵循教科书的定义来规定它的含义: 结果向量的第" $i "个元素是"
      (Code "v") "与" (Code "a") "的第" $i
      "行的点积. 让我们用可以机械地进行(类型)检查, 执行和精化的形式语言把它写下来.")
   (P "回忆一下, " (Ref "arithmetic") "定义了一门DSL " (Code "RING")
      ", 用来谈论可以相加和相乘的事物: 我们的计算的数值领域, 带有运算" (Code "add") ", "
      (Code "sub") ", " (Code "mul") "以及常量" (Code "zero") "和" (Code "one")
      ". 我们将在这里原封不动地使用这门语言 (代码文件" (Code "ring.ml") "). 我们还在"
      (Ref "vectors") "中引入了输入向量和输出向量的一种抽象, 为便于参考在下面重复:"
      (CodeB "type (ι,α) vec   = Vec of ι * (ι -> α)
type (ι,α,ω) ovec = OVec of ι * (ι -> α -> ω)")
      "其中" (Code "α") "是向量元素的类型, " (Code "ι") "是索引类型, 而" (Code "ω")
      "是更新后的向量的一种表示. "
      "抽象向量是一个从有限的索引范围到值的映射 (对于输出向量: "
      "是从索引到更新函数的映射). 该映射与索引的上界配对 (它规定了所讨论的范围: "
      "下界是隐含的). 我们已经定义了运算" (Code "vec_map") ", " (Code "zip_with") ", "
      (Code "( := )") ", " (Code "( *. )") ": 见" (Ref "data-layout-chapter") "和随附的代码"
      (Code "vector.ml") ".")
   (P "矩阵-向量乘法的教科书规约将矩阵视为行的向量, 而行本身也是向量. 矩阵类型因而是"
      (Code "(ι,(ι,α) vec) vec") " {译注: 原文此处写作" (Code "(ι,(ι,a) vec) vec")
      ", 应为笔误.}. 我们将规约写成:" (CodeB "let ( * ) a v = vec_map (dot v) a")
      "其中点积还有待形式地定义. 教科书再次告诉我们, 为了求出两个向量的点积, "
      "我们将它们逐元素相乘, 并对结果求和, 即归约. 逐元素乘法是" (Ref "data-layout-chapter")
      "的主题; 剩下的就是归约.")
   (P "事实上, " (Ref "vectors") "已经引入了归约的一种特定形式, 称为" (Code "iter") ":"
      (CodeB "module type VEC = sig
  type idx
  type unt
  val iter : (idx, unt) vec -> unt
end")
      "它被定义为一个模块, 因为它的实现依赖于向量更新" (Code "unt") "和索引类型"
      (Code "idx") "实际上是如何实现的.")
   (P "我们现在需要归约的一般版本 (也称为" (Q "左折叠") "). 把它添加到" (Code "VEC")
      "是有意义的. 然而我们不想闯进去修改已经存在的代码, "
      "因为这可能会破坏一切依赖于它的东西; 我们也不想不断地制造副本. "
      "系统性方法的意义就在于摆脱本质上相同的代码的许多略有不同的版本所构成的不可维护的混乱. "
      "改动应当模块化地, 增量地, 向后兼容地引入. 幸运的是, "
      "OCaml的模块系统就是为此设计的. 在我们的情形下, 我们为不仅带有" (Code "iter")
      "而且带有一般归约的向量定义一个新的模块签名" (Code "VECR") ":"
      (CodeB "module type VECR = sig
  include VEC
  type t
  val reduce : (t -> t -> t) -> t -> (idx, t) vec -> t
end")
      "指令" (Code "include VEC") "可以说是插入了先前定义的" (Code "VEC")
      "的内容, 而我们给它添加了将" (Code "(idx,t) vec") "的元素归约到单个值" (Code "t")
      "的运算. " (Code "reduce") "的前两个参数是用来组合两个类型为" (Code "t") "的值的类似"
      (Code "add") "的函数, 以及在归约空向量时返回的类似" (Code "zero")
      "的值. 我们隐含地假定组合函数是结合的, 而" (Code "zero") "是其单位元" --
      "也就是说, 带有运算" (Code "add") "和" (Code "zero") "的类型" (Code "t")
      "是一个幺半群.")
   (P "一切就绪, 我们可以以一种以后能够被精化和实现的方式, "
      "来形式地编写教科书的矩阵-向量乘法 {原注: 本章其余部分的完整代码在"
      (Code "mvmult_full.ml") "中.}:"
      (CodeB "module BLAS2(R: RING)(A: VECR with type t = R.t) = struct
  open R
  open A
  include BLAS1(R)(A)
  let dot v1 v2 = reduce add zero (v1 *. v2)
  let ( * ) a v = vec_map (dot v) a    (* matrix-vector mul *)
end")
      "矩阵-向量运算属于BLAS Level 2 " (Cite "blas2017" "(BLAS)")
      ", 因此实现该规约的模块名为" (Code "BLAS2") ". 它是通过与" (Ref "vector-dsl") "中的"
      (Code "BLAS1") "类比而编写的, 并且同样以数值领域" (Code "RING") "以及提供"
      (Code "iter") -- "现在还有" (Code "reduce") --
      "的实现为参数. 有一个新的微妙之处: 所要归约 (求和) 的值的类型 (即" (Code "VECR")
      "中的" (Code "t") ") 与所要相乘的值的类型 (即" (Code "R") "中的类型" (Code "t")
      ") 必须是相同的. 因此, " (Code "VECR") "和" (Code "RING")
      "的实现不能是完全任意的: 它们必须在类型" (Code "t") "上一致" --
      "这被表达为一个共享约束" (Code "VECR with type t = R.t") ". 我们通过为相同的"
      (Code "RING") "和向量包括" (Code "BLAS1") ", 使" (Code "BLAS2") "成为" (Code "BLAS1")
      "的一个扩展. 细心的读者一定注意到了, " (Code "BLAS2") "中的" (Code "A") "是"
      (Code "VECR") " (带有完整归约运算的向量) 的实现, 而" (Code "BLAS1")
      "函子的第二个参数要求的是" (Code "VEC") ". 通过在签名" (Code "VECR") "中包括"
      (Code "VEC") ", 我们确保了" (Code "VEC") "所定义的一切也都在" (Code "VECR")
      "中有定义: 换言之, " (Code "VECR") "的任何实现也是" (Code "VEC") "的一个实现.")
   ((Exercise) (Code "BLAS2") "的任何实现也是" (Code "BLAS1") "的实现吗?")
   (P "最后, 我们用" (Code "RING") "和" (Code "VECR") "的实现来形式地定义" (Code "mvmult")
      "的一个实现:"
      (CodeB "module MVMULT(R: RING)(A: VECR with type t = R.t) = struct
  module L = BLAS2(R)(A)
  open L
  let mvmult vout a v =
    vout := a * v
end")
      "模块" (Code "MVMULT") "打开了" (Code "BLAS2") ", 但没有包括它 {原注: 尽管我们可以写"
      (Code "include BLAS2(R)(A)") ", 但由于微妙的技术原因, 我们 (尚) 不能写"
      (Code "open BLAS2(R)(A)") ", 所以不得不使用更冗长的记号, 首先将" (Code "BLAS2(R)(A)")
      "绑定到名字" (Code "L") ".}. 这意味着" (Code "MVMULT") "不是" (Code "BLAS2")
      "的扩展. 然而, 任何" (Code "BLAS2") "的运算在" (Code "MVMULT")
      "内都是可用的, 特别是我们的目的所需要的" (Code "( := )") "和" (Code "( * )") ".")
   (P "那就是非常一般的教科书代码, 我们一劳永逸地编写了它. "
      "我们将永远不必复制或者修改它. 从现在开始, 我们将用" (Code "RING") "和" (Code "VECR")
      "的各种实现来实例化" (Code "MVMULT") ", 得到越来越优化的矩阵-向量乘法代码.")
   (H3. "实现和生成矩阵-向量乘法" #:id "mvmult-implementation")
   (P "只要我们有" (Code "RING") "和可归约向量的实现, 刚刚定义的" (Code "MVMULT")
      "就给出了矩阵-向量乘法的一个实现. 让我们来看一看.")
   (P "让我们取来自" (Ref "data-layout-chapter") "的" (Code "RingFloat") "以及" (Code "VEC")
      "的" (Code "VecSta") "实现, 并扩展" (Code "VecSta") "以实现" (Code "VECR") "接口:"
      (CodeB "module VecRSta(T:sig type t end) = struct
  include T
  include VecSta
  let reduce plus zero (Vec (n,body)) =
    let sum = ref zero in
      for i = 0 to n-1 do
        sum := plus !sum (body i)
      done;
      !sum
end")
      (Code "VECR") "给" (Code "VEC") "添加了所要归约的值的类型" (Code "t") "和函数"
      (Code "reduce") ". 这就是要添加到" (Code "VecSta") "以使其成为" (Code "VECR")
      "的一个实现的两个组成部分. 为了一般性, 我们没有为" (Code "t")
      "挑选一个实现; 相反, 我们将其留作参数 (包在平凡的签名" (Code "T") "中).")
   (P "我们立即就得到了矩阵-向量乘法, 其中向量和矩阵表示为普通的OCaml数组 (如"
      (Ref "vector-dsl") "中所展示的那样映射到抽象向量):"
      (CodeB "let mvmult_p : float array -> float array array -> float array -> unit =
  fun vout a v ->
    let n = Array.length vout and m = Array.length v in
    let vout = OVec (n,fun i v -> vout.(i) &lt;- v) in
    let v   = Vec (m,fun j -> v.(j)) in
    let a   = Vec (n,fun i -> Vec (m, fun j -> a.(i).(j))) in
    let module MV = MVMULT(RingFloat)(VecRSta(RingFloat))
    in MV.mvmult vout a v")
      "回忆一下, " (Code "VecRSta") "以所要归约的值的类型" (Code "t")
      "为参数: 它要求一个带有字段" (Code "type t") "的模块. " (Code "RingFloat")
      "就是这样的模块 (不出意料, 它实现" (Code "type t") "的方式与, 呃, " (Code "RingFloat")
      "自身中的类型" (Code "t") "相匹配" --
      "正如共享约束所要求的) {原注: 人们也许会隐约感到, " "在所有模块中将实现类型统一命名为"
      (Code "t") ", 不仅仅是想象力的失败.}.")
   (P "让我们测试刚刚得到的" (Code "mvmult_p") ": 定义一个样例矩阵"
      (CodeB "let a = [|
    [| 0.5; 0.; 0.; 0.5; 0. |];
    [| 0.; 0.; 1.; 0.; 0. |];
    [| 0.; 1.; 0.; 0.; 0. |];
    [| 0.; 0.; 0.2; 0.3; 0.5 |];
    [| 0.; 0.; 0.3; 0.; 0.7 |]
  |]")
      "和一个样例向量, 计算输出 {译注: 以下代码中的" (Code "mvmult") "即刚刚得到的"
      (Code "mvmult_p") ".}"
      (CodeB "let v1 = [| 1.; 2.; 3.; 4.; 5. |]
let v1out =
  let vout = Array.make 5 0. in
  mvmult vout a v1; vout")
      "并检查它与期望的值匹配" (CodeB "let [| 2.5; 3.; 2.; 4.3; 4.4 |] = v1out")
      "(将单元测试写成一个左侧为常量的let语句是很方便的, 这是伪装的模式匹配. 如果"
      (Code "v1out") "与常量数组不匹配, 就会引发一个异常.)")
   ((Exercise) "实现复数值矩阵与复数值向量的乘法会有多困难? 我们已经具备所有的部件了吗?")
   (P "尽管" (Code "mvmult_p") "是一般的, 并且得来方便, 但它很难说是高效的. 例如, "
      "输入数组是通过抽象向量接口间接寻址的, 每次元素访问都有一次函数调用. "
      "这就是代码生成的用武之地. 从完全相同的" (Code "MVMULT")
      "规约, 我们将得到没有任何抽象开销的代码. 几乎所有的部件都已在手: 来自"
      (Ref "data-layout-chapter") "的" (Code "RING") "的" (Code "RingFloatCode") "实现和"
      (Code "VEC") "的" (Code "VecDyn") "; 后者被扩展以实现" (Code "VECR")
      ", 就像我们先前对" (Code "VecSta") "所做的那样:"
      (CodeB "module VecRDyn(T:sig type t end) = struct
  include T
  include VecDyn

  let reduce : (α code -> α code -> α code) -> α code ->
               (int code, α code) vec -> α code =
    fun plus zero (Vec (n,body)) ->
    .&lt;let sum = ref .~zero in
      for i = 0 to (.~n)-1 do
        sum := .~(plus .&lt;!sum>. (body .&lt;i>.))
      done;
      !sum>.
end")
      (Code "VecRDyn.reduce") "是" (Code "VecRSta.reduce") "的分阶段版本, 它是以我们在"
      (Ref "first-steps") "和" (Ref "filtering") "中学习并实践过的类型驱动的方法导出的.")
   ((Exercise) "将" (Code "VecRSta") "中的" (Code "reduce")
               "实现为一个尾递归函数, 并对其进行分阶段以得到" (Code "VecRDyn.reduce") ".")
   (P "当用" (Code "RingFloatCode") ", " (Code "VecRDyn")
      "和从未来阶段数组到抽象向量的映射 (与" (Ref "compiling-vector")
      "中的相同) 来实例化时, " (Code "MVMULT") "规约现在就变成了一个代码生成器:"
      (CodeB "let mvmult_c : (float array -> float array array -> float array -> unit) code =
 .&lt;fun vout a v ->
    let n = Array.length vout and m = Array.length v in
    .~(let vout = OVec (.&lt;n>.,fun i v -> .&lt;vout.(.~i) &lt;- .~v>.) in
       let v   = Vec (.&lt;m>.,fun j -> .&lt;v.(.~j)>.) in
       let a   = Vec (.&lt;n>.,fun i ->
                              Vec (.&lt;m>., fun j -> .&lt;a.(.~i).(.~j)>.)) in
       let module MV = MVMULT(RingFloatCode)(VecRDyn(RingFloatCode))
       in MV.mvmult vout a v)
  >.")
      (Code "mvmult_p") "是一个当前阶段的函数, 而" (Code "mvmult_c") "则是代码, 即:"
      (CodeB "val mvmult_c : (float array -> float array array -> float array -> unit) code =
  .&lt;fun vout_4 a_5 v_6 ->
        let n_7 = Array.length vout_4 and m_8 = Array.length v_6 in
        for i_9 = 0 to n_7 - 1 do
          vout_4.(i_9) &lt;-
            (let sum_10 = Pervasives.ref 0. in
             for i_11 = 0 to m_8 - 1 do
               sum_10 := (! sum_10) +. v_6.(i_11) *. a_5.(i_9).(i_11)
             done;
             ! sum_10)
        done>.")
      "数组" (Code "vout_4") ", " (Code "a_5") "和" (Code "v_6")
      "现在被原原本本地访问, 没有间接: 环和抽象向量的所有开销都消失了.")
   (P "代码可以保存到一个文件以供以后使用" -- "或者现在就测试:"
      (CodeB "let [| 2.5; 3.; 2.; 4.3; 4.4 |] =
  let vout = Array.make 5 0.0 in
  (run mvmult_c) vout a v1; vout"))
   (P "挑战在于将代码特化到已知的稀疏矩阵 (例如先前的矩阵" (Code "a")
      ") 并作相应的优化. 这就是我们接下来要以小步骤来做的事情.")
   (H3. "特化到已知的维数" #:id "known-dimensions")
   (P "挑战陈述道, 要与之相乘的矩阵是已知的 (即在程序运行之前). 它的维数, "
      "从而输入向量和输出向量的大小, 都是已知的. 作为第一步, 我们利用这一知识" --
      "正如我们在" (Ref "filter-order") "中将滤波器特化到已知的阶, 从而也特化到已知的"
      (Q "骨架") "时所做的那样.")
   (P "先前我们用" (Code "RingFloat") "和以" (Code "int") "为索引的带有" (Code "float")
      "元素的向量来实例化" (Code "MVMULT") -- "得到了供现在使用的矩阵-向量乘法函数"
      (Code "mvmult_p") ". 我们还用仅仅许诺将浮点数 {译注: 原文此处写作整数 (integers), "
      "应为笔误.} 相加或相乘的" (Code "RingFloatCode") ", 以及仅仅许诺对向量进行索引的"
      (Code "VECR") ", 来实例化" (Code "MVMULT") ". 结果是" (Code "mvmult_c")
      ", 它只能在以后, 即编译它之后使用" --
      "尽管我们现在就可以看到它的代码. 它没有优化. 一种混合的选择是" (Q "混血")
      "向量, 它带有" (Code "int") "索引, 但却是" (Code "float code")
      "元素: 我们现在就可以得到它的元素, 但只能将它们用于以后的计算. 混血向量的长度, "
      "一个" (Code "int") ", 现在也是已知的, 即在生成器运行时. "
      "我们由此得到将矩阵与静态已知维数的向量相乘的代码.")
   (P "混血向量由以下结构表示, 它与" (Code "VecRSta")
      "相当类似, 因为在两种情形下, 索引和维数都在生成时可用. 为了实现" (Code "VECR")
      "接口, 下面的" (Code "VecRStaDim") "为类型" (Code "unt") ", " (Code "idx") "和"
      (Code "t") "定义了实现 (后者通过包括" (Code "T") "). 显然, 类型" (Code "t")
      "必须是一个代码类型. " (Code "VecRStaDim") "还必须实现" (Code "reduce") "和"
      (Code "iter") ". 对于前者, 我们重用" (Code "VecRSta") "的" (Code "reduce") ", 它归约"
      (Code "float") "元素或" (Code "float code") "元素, 取决于它作为参数接收到的组合函数."
      (CodeB "module VecRStaDim(T: sig type t end) = struct
  include T
  module M = VecRSta(T)
  type idx = int
  type unt = unit code

  let reduce = M.reduce

  let seq e1 e2 = .&lt;.~e1; .~e2>.
  let iter arr = reduce seq .&lt;()>. arr
end")
      "运算" (Code "iter") "被定义为" (Code "reduce")
      "的一种特定情形, 正如我们先前所暗示的.")
   (P "通过在" (Code "mvmult_c") "中将" (Code "VecRDyn") "替换为" (Code "VecRStaDim")
      " (并考虑到矩阵的维数" (Code "n") "和" (Code "m")
      "现在是当前阶段的整数这一事实), 我们得到了 (改动已高亮)"
      (CodeB "let mvmult_nc : int -> int ->
  (float array -> float array array -> float array -> unit) code =
 fun n m -> .&lt;fun vout a v ->
    assert (n = Array.length vout &amp;&amp; m = Array.length v);
    .~(let vout = OVec (" (WB "n") ",fun i v -> .&lt;vout.(i) &lt;- .~v>.) in
       let v  = Vec (" (WB "m") ",fun j -> .&lt;v.(j)>.) in
       let a  = Vec (" (WB "n") ",fun i -> Vec (m, fun j -> .&lt;a.(i).(j)>.)) in
       let module MV = MVMULT(RingFloatCode)(" (WB "VecRStaDim") "(RingFloatCode))
       in MV.mvmult vout a v)
  >.")
      "尽管本质上与" (Code "mvmult_c")
      "类似, 新的生成器是一个函数, 它接受矩阵的维数作为参数并返回特化的代码. 例如,"
      (CodeB "let mvmult_5c = mvmult_nc 5 5") "产生:"
      (CodeB "val mvmult_5c :
  (float array -> float array array -> float array -> unit) code = .&lt;
  fun vout_38 a_39 v_40 ->
        assert ((5 = Array.length vout_38) &amp;&amp; (5 = Array.length v_40));
        vout_38.(0) &lt;-
              0. +. a_39.(0).(0) *. v_40.(0) +.
                    a_39.(0).(1) *. v_40.(1) +.
                    a_39.(0).(2) *. v_40.(2) +.
                    a_39.(0).(3) *. v_40.(3) +.
                    a_39.(0).(4) *. v_40.(4);
        vout_38.(1) &lt;-
              0. +. a_39.(1).(0) *. v_40.(0) +.
                    a_39.(1).(1) *. v_40.(1) +.
                    a_39.(1).(2) *. v_40.(2) +.
                    a_39.(1).(3) *. v_40.(3) +.
                    a_39.(1).(4) *. v_40.(4);
 ... >."))
   ((Exercise) "解释生成的" (Code "assert") "语句的目的.")
   (P "所有循环都完全展开了. 利用静态已知的维数就是这个意思, 不是吗?")
   (H3. "特化到已知的矩阵: 部分已知的值" #:id "known-matrix")
   (P "刚刚生成的代码充分利用了静态已知的维数: "
      "展开所有循环并静态地对所有向量进行索引. 在挑战中, 矩阵本身也是静态已知的. " "为了将"
      (Code "mvmult") "特化到已知的矩阵, 我们培育了另一种杂种向量, "
      "它的元素和索引是当前阶段与未来阶段的混血.")
   (P "所有类型为" (Code "float") "的值在生成时都是可用的; 所有类型为" (Code "float code")
      "的值只能以后使用. 在部分已知的值中, 有些现在可用, 有些以后可用:"
      (CodeB "type α pv = Sta of α | Dyn of α code")
      "一个部分已知的值在生成时可能是完全已知的. 在任何一种情况下, "
      "它在未来阶段都是已知的, 正如以下" (Code "dyn") "函数所见证的, 它" (Q "忘记")
      "我们可能知道的东西, 并返回不透明的代码值.")
   (P "实际上, 我们在" (Ref "csp-digression") "中许诺过要显式地对待将值从当前阶段传送到" --
      "或者按通常的称呼, " (Q "提升") "到" -- "未来阶段. 我们提到过" (Code "LIFT")
      "签名 (在下面重复)"
      (CodeB "module type LIFT = sig
  type t
  val lift: t -> t code
end")
      "以及它的若干实现, 例如用于提升特定类型的值的" (Code "Lift_float") -- "全都收集在"
      (Code "lift.ml") "中. 严格来说, " (Code "dyn") "函数只对于可提升的类型, 即对其存在"
      (Code "LIFT") "实现的类型, 才是可能的 (并且有意义):"
      (CodeB "module Dyn(L:LIFT) = struct
  let dyn : L.t pv -> L.t code = function
  | Sta x -> L.lift x
  | Dyn x -> x
end"))
   ((Exercise) "甚至更严格地说, 部分已知的值可以以不同的方式定义, 作为积 (记录) 而不是和:"
               (CodeB "type α pv = {sta: α option; dyn: α code}")
               "也就是说, 我们总是知道值的不透明的未来阶段形式" --
               "而我们也可能在当前阶段完全地知道这个值. 那么函数" (Code "dyn")
               "总是有定义的 (作为从记录的" (Code "dyn") "投影), 无论类型" (Code "α")
               "是否是可提升的. 你能推测出为什么在我们的挑战中, 这种一般性无关紧要, "
               "而且我们无论如何都仍然需要" (Code "lift") "吗?")
   (P "既然我们会经常处理整数 (索引) 和浮点数 (它们都是可提升的), " "我们就为它们定义以下的"
      (Code "dyn") "实例:"
      (CodeB "let dyni : int pv  -> int code  = let module M= Dyn(Lift_int)  in M.dyn
let dynf : float pv -> float code = let module M= Dyn(Lift_float) in M.dyn"))
   (P "正如" (Code "float") "和" (Code "float code")
      "可以放进一个环中, 它们的混血也可以. 我们在下面展示一般情形, 方法是组合两个环, "
      "一个 (称为" (Code "STA") ") 用于" (Code "t") ", 另一个用于" (Code "t code") ", 其中"
      (Code "t") "是任意的可提升类型:"
      (CodeB "module RingPV(STA:RING)(DYN:RING with type t = STA.t code)
               (L:LIFT with type t = STA.t) =
struct
  type t = STA.t pv
  include Dyn(L)

  let zero = Sta STA.zero
  let one = Sta STA.one
  let add x y =
    match (x,y) with
    | (Sta x, Sta y) -> Sta STA.(add x y)
    | (x, y) -> Dyn DYN.(add (dyn x) (dyn y))
  let sub x y = ...
  let mul x y = ...
end")
      "这个环看起来确实像是" (Code "STA") "和" (Code "DYN")
      "的杂交. 例如, 当将两个部分已知的值相加时, 如果两个加数现在都是已知的, " "我们就使用"
      (Code "STA") "环的" (Code "add") "现在将它们求和. (记号" (Code "STA.(add x y)") "是"
      (Code "let open STA in add x y") "的缩写, 在我们的情形下它等价于" (Code "STA.add x y")
      ".) 否则, 我们就用" (Code "DYN.add")
      "构建以后将它们相加的代码; 既然它接受代码类型的参数, 我们就不得不使用由"
      (Code "Dyn(L)") "模块提供的" (Code "dyn") "将" (Code "STA.t pv") "转换为"
      (Code "STA.t code") ". 显然, 零和一现在是已知的. "
      "部分已知的值在代码生成和部分求值中普遍都是基本的要素, 应当是一个库特性. "
      "为了完整性, 我们在这里实现了它们.")
   ((Exercise) "填充代码中缺失的部分.")
   (P "为了便于引用, 我们定义以下缩写, 即" (Code "RingPV") "对于浮点数的一个实例:"
      (CodeB "module RingFloatPCode = RingPV(RingFloat)(RingFloatCode)(Lift_float)"))
   (P "我们的杂种向量, 即下面的" (Code "VecRStaDyn") ", 是" (Code "VecRStaDim") "和"
      (Code "VecRDyn") "的杂交. 它们以部分已知的值既作为索引 (长度), 也作为元素. "
      "如果长度是静态已知的, 我们就分派到为这种情形而编写的" (Code "VecRStaDim")
      "实现. 否则, 我们将向量当作静态未知的, 并使用一般的" (Code "VecRDyn")
      " {译注: 原文此处将这两个模块分别写作" (Code "VecStaDim") "和" (Code "VecDyn")
      ", 应为笔误.}. 从现在开始, " "我们的开发将是对先前编写的代码进行混合搭配并略加扩展."
      (CodeB "module VecRStaDyn(T: LIFT) = struct
  type t = T.t pv
  include Dyn(T)
  type idx = int pv
  type unt = unit code

  module VSta = VecRStaDim(T)
  module VDyn = VecRDyn(T)

  let reduce plus zero = function
    | Vec (Sta n,v) ->
        VSta.reduce plus zero (Vec (n, fun i -> v (Sta i)))
    | Vec (Dyn n,v) ->
      Dyn (VDyn.reduce (fun x y -> dyn (plus (Dyn x) (Dyn y))) (dyn zero)
             (Vec (n,fun i -> dyn (v (Dyn i)))))

  let iter = ...
end"))
   (P "新的生成器用杂种向量来实例化同一个老的" (Code "MVMULT")
      ". 既然矩阵被视为静态已知的, 用现在已知的索引对其进行索引, 就给出现在可用的值. "
      "输入向量" (Code "v")
      ", 尽管具有静态已知的长度, 却由在生成时未知的元素组成 (因此标记为" (Code "Dyn") "):"
      (CodeB "let mvmult_ac : float array array -> (float array -> float array -> unit) code =
 fun a ->
   let n = Array.length a in
   let m = Array.length a.(0) in
   let a = Vec (Sta n, fun i -> Vec (Sta m,
    (fun j ->
      match (i,j) with
      | (Sta i, Sta j) -> Sta a.(i).(j)
      | (Sta i, Dyn j) -> Dyn .&lt;a.(i).(.~j)>.
      | (i, j) -> Dyn .&lt;a.(.~(dyni i)).(.~(dyni j))>.))) in
   .&lt;fun vout v ->
    assert (n = Array.length vout &amp;&amp; m = Array.length v);
   .~(let vout = OVec (Sta n, fun i v -> .&lt;vout.(.~(dyni i)) &lt;- .~(dynf v)>.) in
      let v   = Vec (Sta m, fun j -> Dyn .&lt;v.(.~(dyni j))>.) in
      let module MV = MVMULT(" (WB "RingFloatPCode") ")(" (WB "VecRStaDyn(Lift_float)") ")
      in MV.mvmult vout a v)
  >.")
      "与先前的" (Code "mvmult_nc") "相比, 生成器" (Code "mvmult_ac")
      "不仅接收矩阵的维数, 而且接收所要特化到的矩阵本身.")
   (P "从现在开始, 优化将是用" (Code "RingFloatPCode") "和" (Code "VecRStaDyn") "的更"
      (Q "精致") "的版本, 以及从矩阵" (Code "a") "到抽象向量的更精化的映射, 来实例化"
      (Code "MVMULT") ". 数组" (Code "v") "和" (Code "vout") "的抽象映射以及"
      (Code "mvmult_ac")
      "生成器的整体形状保持不变. 为了避免一遍又一遍地重复相同的代码, 我们将"
      (Code "mvmult_ac") "的可变部分抽象掉: " (Code "mvmult") "以及" (Code "a")
      "的映射. 请记住, 有了代码生成, 抽象, 不管多么高级, 都毫无代价.")
   (P "为了方便地将" (Q "抽象") "矩阵抽象掉, 我们引入记录"
      (CodeB "type amat = {n: int; m: int; a: (int pv, (int pv, float pv) vec) vec}")
      "它携带已知的矩阵维数以及抽象的" (Code "a") "本身.")
   (P "以" (Code "mvmult") "和抽象的" (Code "a") "为参数, " (Code "mvmult_ac")
      "生成器就变成:"
      (CodeB "let mvmult_abs : _ ->
 amat -> (float array -> float array -> unit) code =
 fun mvmult -> fun {n;m;a} ->
   .&lt;fun vout v ->
    assert (" (WB "n") " = Array.length vout &amp;&amp; " (WB "m") " = Array.length v);
   .~(let vout = OVec (Sta " (WB "n") ", fun i v -> .&lt;vout.(.~(dyni i)) &lt;- .~(dynf v)>.) in
      let v   = Vec (Sta " (WB "m") ", fun j -> Dyn .&lt;v.(.~(dyni j))>.) in
      " (WB "mvmult") " vout " (WB "a") " v)
  >.
⇝ val mvmult_abs :
      ((int pv, float pv, unit code) Vector.ovec ->
       (int pv, (int pv, float pv) Vector.vec) Vector.vec ->
       (int pv, float pv) Vector.vec -> unit code) ->
      amat -> (float array -> float array -> unit) code = &lt;fun>")
      "(参数表达式中的记号" (Code "{n;m;a}") "是" (Code "{n= n;m= m;a= a}") "的简写, 它使得"
      (Code "amat") "记录的三个字段可以通过同名的变量来访问.)")
   (P "我们仅仅将" (Code "mvmult_ac") "的" (Q "可变部分") "替换为变量" (Code "mvmult") ", "
      (Code "n") ", " (Code "m") "和" (Code "a") " (已高亮), 它们成为了生成器的参数. "
      (Code "mvmult") "的类型写起来相当乏味. 因此, 我们耍了个花招, "
      "在函数的签名中把它就写成一个下划线, 要求(Meta)OCaml来推断它. "
      "我们仍然应当浏览一遍推断出来的类型, 以确认它是健全的.")
   (P (Code "amat") "的一个实例就是我们从" (Code "mvmult_ac") "中抽象掉的那段代码:"
      (CodeB "let amat1 : amat =
  let n = Array.length a and m = Array.length a.(0) in
  {n= n; m= m;
   a = Vec (Sta n, fun i -> Vec (Sta m,
    (fun j ->
      match (i,j) with
      | (Sta i, Sta j) -> Sta a.(i).(j)
      | (Sta i, Dyn j) -> Dyn .&lt;a.(i).(.~j)>.
      | (i, j) -> Dyn .&lt;a.(.~(dyni i)).(.~(dyni j))>.)))
 }"))
   (P "将被抽象掉的部分, 即" (Code "amat1") "和" (Code "MVMULT") "的实例, 提供给"
      (Code "mvmult_abs") ", 就重现了原始的" (Code "mvmult_ac") ":"
      (CodeB "let mvmult_ac1 =
  mvmult_abs
   (let module MV =
         MVMULT(RingFloatPCode)(VecRStaDyn(Lift_float)) in MV.mvmult)
   amat1")
      "它产生以下代码:"
      (CodeB "val mvmult_ac1 : (float array -> float array -> unit) code = .&lt;
  fun vout_23 v_24 ->
      assert ((5 = Array.length vout_23) &amp;&amp; (5 = Array.length v_24));
      vout_23.(0) &lt;-
         0. +. v_24.(0) *. 0.5 +. v_24.(1) *. 0. +. v_24.(2) *. 0.
            +. v_24.(3) *. 0.5 +. v_24.(4) *. 0.;
      vout_23.(1) &lt;-
         0. +. v_24.(0) *. 0. +. v_24.(1) *. 0. +. v_24.(2) *. 1.
            +. v_24.(3) *. 0. +. v_24.(4) *. 0.;
... >."))
   (P "不仅循环被展开了, 矩阵元素也被内联了. 作为结果, "
      "我们看到了大量平凡的乘法和加法. 亟需代数化简.")
   (H3. "代数化简" #:id "algebraic-simplifications")
   (P "将代数化简作为一种优化添加进来, 事实证明是简单而模块化的, 重用了先前的代码. "
      "我们所需要做的只是调整环" (Code "RingFloatPCode") ", 覆盖或者说改进它的运算:"
      (CodeB "module RingFloatOPCode = struct
  include RingFloatPCode
  let add x y =
    match (x,y) with
    | (Sta 0.,y) -> y
    | (x,Sta 0.) -> x
    | (x,y)    -> RingFloatPCode.add x y
  let sub x y = ...
  let mul x y =
    match (x,y) with
    | (Sta 0.,_) -> Sta 0.
    | (_,Sta 0.) -> Sta 0.
    | (Sta 1.,y) -> y
    | (x,Sta 1.) -> x
    | (x,y)    -> RingFloatPCode.mul x y
end"))
   (P "这一改进给" (Code "add") ", " (Code "sub") "和" (Code "mul")
      "增加了情形. 例如, 当其中一个乘数静态地为零时, 无论另一个乘数是什么, "
      "乘积都静态地为零. 当一个乘数已知为一时, 乘积就是另一个乘数. 原始的"
      (Code "RingFloatPCode.mul") "处理其余的情形.")
   ((Exercise) "优化能否用一般的" (Code "RingPV") "来表述, 而不仅仅针对浮点数?")
   (P "仅仅通过在先前的生成器中将" (Code "RingFloatPCode") "替换为" (Code "RingFloatOPCode")
      " (改动已高亮):"
      (CodeB "let mvmult_opt =
 mvmult_abs
  (let module MV =
        MVMULT(" (WB "RingFloatOPCode") ")(VecRStaDyn(Lift_float)) in MV.mvmult)
  amat1")
      "就给出了以下特化到样例矩阵的优化代码. 它变得足够短, 可以完整地展示:"
      (CodeB "val mvmult_opt : (float array -> float array -> unit) code = .&lt;
  fun vout_25 v_26 ->
      assert ((5 = Array.length vout_25) &amp;&amp; (5 = Array.length v_26));
      vout_25.(0) &lt;- v_26.(0) *. 0.5 +. v_26.(3) *. 0.5;
      vout_25.(1) &lt;- v_26.(2);
      vout_25.(2) &lt;- v_26.(1);
      vout_25.(3) &lt;- v_26.(2) *. 0.2 +. v_26.(3) *. 0.3 +. v_26.(4) *. 0.5;
      vout_25.(4) &lt;- v_26.(2) *. 0.3 +. v_26.(4) *. 0.7
>."))
   (P "我们几乎达到了目标. 然而, 挑战规定, 只有在相应的矩阵行足够稀疏的情况下, "
      "内积循环才被展开. 展开应当是选择性的.")
   (H3. "选择性展开" #:id "selective-unrolling")
   (P "我们一直在展开所有具有静态已知界限的循环. 然而, "
      "展开一个大循环可能会导致代码爆炸. "
      "一种更聪明的策略是首先估计代码可能会变得多大. 在矩阵-向量乘法中, "
      "展开的点积循环的大小取决于所要归约的向量中非零元素的个数. 挑战所要求的聪明的"
      (Code "reduce") ", 将首先估计那个数目, 并且只在它低于所设定的阈值时才进行展开.")
   (P "和代数化简一样, 我们改进先前编写的代码, 尽可能多地重用. 这里我们通过给"
      (Code "VecRStaDyn") "的" (Code "reduce") "添加一些检查来使其更聪明:"
      (CodeB "module VecRStaOptDynFloat = struct
  module R = RingFloatOPCode
  module M = VecRStaDyn(Lift_float)
  include M
  let threshold = 3

  let count_non_zeros n vecf =
    let rec loop acc i =
      if i >= n then acc else
      let acc = if vecf (Sta i) = Sta 0. then acc else acc + 1 in
      loop acc (i+1)
    in loop 0 0

  let reduce plus zero = function
    | (Vec (Sta n,vecf)) as vec ->
        if count_non_zeros n vecf &lt; threshold then
         M.reduce plus zero vec
        else
         M.reduce plus zero (Vec (Dyn .&lt;n>.,vecf))
    | vec -> M.reduce plus zero vec
end"))
   (P "只要展开是可能的" -- "即向量的长度是已知的" --
      "我们就检查向量有多少元素是静态已知为零的. (一些在当前阶段未知的, "
      "由不透明的代码值所描述的元素, 到头来也可能是零.) 其余的则算作非零元. "
      "如果计数达到阈值 {译注: 原文此处写作" (Q "超过阈值")
      " (above the threshold), 但按照代码, 计数等于阈值时也不展开.}, 我们就通过用"
      (Code "Dyn") "标记向量的长度来使其成为静态未知的, 从而实际上关闭了展开.")
   (P "使用" (Code "VecRStaDyn") "的这个改进的实现"
      (CodeB "let mvmult_roll =
  mvmult_abs
   (let module MV = MVMULT(RingFloatOPCode)(" (WB "VecRStaOptDynFloat") ") in
        MV.mvmult)
  amat1")
      "我们就解决了该挑战, 达到了来自" (Ref "shonan") "的想要的" (Code "mvmult_ideal")
      " {译注: 以下代码中的" (Code ".(3).i_22") "应为" (Code ".(3).(i_22)") ".}:"
      (CodeB "val mvmult_roll : (float array -> float array -> unit) code = .&lt;
  fun vout_19 v_20 ->
      assert ((5 = Array.length vout_19) &amp;&amp; (5 = Array.length v_20));
      vout_19.(0) &lt;- v_20.(0) *. 0.5 +. v_20.(3) *. 0.5;
      vout_19.(1) &lt;- v_20.(2);
      vout_19.(2) &lt;- v_20.(1);
      vout_19.(3) &lt;-
         (let sum_21 = Pervasives.ref 0. in
           for i_22 = 0 to 5 - 1 do
             sum_21 := (! sum_21) +. v_20.(i_22) *. (* CSP a *).(3).i_22
           done;
           ! sum_21);
      vout_19.(4) &lt;- v_20.(2) *. 0.3 +. v_20.(4) *. 0.7>.
>."))
   (P "那个" (Code "CSP a") ", 尽管是无害的 (因为" (Code "a")
      "处于顶层), 还是避免为好. 我们应当力求使代码自成一体.")
   (H3. "大数据的跨阶段持久化" #:id "large-data-csp")
   (P "我们最后的任务是将矩阵" (Code "a") "本身插入到生成的代码中" --
      "至少是它的那些其点积没有被展开的行. (展开的点积循环的代码已经包括了" (Code "a")
      "的相应元素的值: 见上面的" (Code "mvmult_roll")
      "代码.) 生成的代码由此将变得自成一体, 没有对外部 (OCaml) 数据的引用" --
      "使得以后有可能通过离岸 (在" (Ref "compiling-vector") "末尾谈到过) 将其转换为C.")
   (P "将当前阶段的矩阵行转换为相应的代码就是跨阶段持久化, 或者说提升, 我们在"
      (Ref "csp-digression")
      "中讨论过. 在本节中, 我们将考察像长数组和矩阵这样的大数据的跨阶段持久化. "
      "数据的庞大应当使我们思考表示该数据的生成代码的大小, 以及运行它所需的内存.")
   (P "然而, 首先我们应当想一想" (Code "mvmult_roll") "代码中的" (Code "(* CSP a *)")
      "是从哪里来的. 既然所有的矩阵访问都封装在" (Code "amat")
      "中, 就让我们看看我们迄今为止一直使用的" (Code "amat") "记录, 为便于参考在下面重复:"
      (CodeB "let amat1 : amat =
  let n = Array.length a and m = Array.length a.(0) in
  {n= n; m= m;
   a = Vec (Sta n, fun i -> Vec (Sta m,
    (fun j ->
      match (i,j) with
      | (Sta i, Sta j) -> Sta a.(i).(j)
      | (Sta i, Dyn j) -> Dyn .&lt;a.(i).(.~j)>.
      | (i, j) -> Dyn .&lt;a.(.~(dyni i)).(.~(dyni j))>.)))
 }")
      "罪魁祸首是" (Code ".&lt;a.(i).(.~j)>.") ", 其中当前阶段的矩阵标识符" (Code "a")
      "出现在括号之内. 为了避免CSP引用, 生成的代码应当可以说是按值引用" (Code "a") "的第" $i
      "行: 代码应当拥有它自己的所需的" (Code "a") "的行的副本, 并使用那个副本.")
   (P "让我们引入一个具有如下类型的运算"
      (CodeB "type copy_row_t = float array -> (int code -> float code)") "用于将矩阵的行"
      (Q "复制") "到生成的代码中这一任务" --
      "更准确地说, 用于构建带有给定数组的内容的代码. "
      "它返回用于解引用所复制的数组 (即获得给定索引处的值) 的代码模板. 我们使"
      (Code "copy_row")
      "更一般了一点, 以便封装未来阶段数组的表示, 从而让我们按需调整它. 再说一次, "
      "我们不应当害怕一般性: 我们没有在生成的代码中引入任何开销. 抽象真的是免费的.")
   (P "新的矩阵访问运算, 当被要求给出静态已知的矩阵行 (但静态未知的列) 的一个元素时, "
      "使用" (Code "copy_row")
      "首先将该行插入到生成的代码中, 然后构建访问所需列的代码 (改动已高亮):"
      (CodeB "let amatcopy : copy_row_t -> amat = fun copy_row ->
  let n = Array.length a and m = Array.length a.(0) in
  {n= n; m= m;
   a = Vec (Sta n, fun i -> Vec (Sta m,
    (fun j ->
      match (i,j) with
      | (Sta i, Sta j) -> Sta a.(i).(j)
      | (Sta i, Dyn j) -> " (WB "let deref = copy_row a.(i) in Dyn (deref j)") "
      | (i, j) -> failwith \"not implemented yet: exercise\")))
 }"))
   ((Exercise) "实现缺失的接口 (提示: 我们本质上需要复制矩阵的所有行, 同时避免复制那些已经用"
               (Code "copy_row") "复制过的行).")
   (P (Code "copy_row") "的第一次尝试是直接的: 接受一个" (Code "float array") "并将其转换为"
      (Code "float array code")
      ", 返回对后一数组进行索引的代码模板. 我们已经做过一个相当类似的转换: " (Ref "smarter")
      "中的" (Code "dyn_arr_of_spine_arr") "."
      (CodeB "let copy_row1 : copy_row_t = fun v ->
  let vcode =
    .&lt;Array.of_list
      .~(List.fold_right (fun h t -> .&lt;.~h :: .~t>.)
                (List.map Lift_float.lift (Array.to_list v))
                .&lt;[]>.)>.
  in fun idx -> .&lt;.~vcode.(.~idx)>.")
      "代码是不言自明的: 将" (Code "float array") "转换为" (Code "float list") ", 映射"
      (Code "Lift_float.lift") "以得到" (Code "float code list") ", 归约到"
      (Code "float list code") ", 再将其转换为" (Code "float array code") ".")
   ((Exercise) "如何使" (Code "copy_row") "成为通用的, 而不仅仅针对浮点数?")
   (P "在上一节的" (Code "mvmult_roll") "生成器中将" (Code "amat1") "替换为"
      (Code "amatcopy") ", 如下:"
      (CodeB "let mvmult_let1 =
  mvmult_abs
  (let module MV = MVMULT(RingFloatOPCode)(VecRStaOptDynFloat) in
   MV.mvmult)
   " (WB "(amatcopy copy_row1)"))
      "产生以下代码 {译注: 最后一行的圆括号在原文中就不匹配.}:"
      (CodeB "val mvmult_let1 : (float array -> float array -> unit) code = .&lt;
  fun vout_23 v_24 ->
      assert ((5 = Array.length vout_23) &amp;&amp; (5 = Array.length v_24));
      vout_23.(0) &lt;- v_24.(0) *. 0.5 +. v_24.(3) *. 0.5;
      vout_23.(1) &lt;- v_24.(2);
      vout_23.(2) &lt;- v_24.(1);
      vout_23.(3) &lt;-
         (let sum_25 = Pervasives.ref 0. in
           for i_26 = 0 to 5 - 1 do
             sum_25 :=
               (! sum_25) +.
                  v_24.(i_26) *.
                     (" (WB "Array.of_list [0.; 0.; 0.2; 0.3; 0.5]") ").(i_26)
           done;
           ! sum_25);
      vout_23.(4) &lt;- v_24.(2)) *. 0.3) +. v_24.(4)) *. 0.7>.")
      "(相对于" (Code "mvmult_roll")
      "的改动已高亮). 尽管它具有正确的行为, 却有些不对劲: 数组分配"
      (Code "Array.of_list [0.; 0.; 0.2; 0.3; 0.5]") "在循环的每次迭代时都会执行, "
      "而所分配的数组在它的一个元素被取出之后立即就变成了垃圾. "
      "对于(现实的HMM问题的)长数组, 如此过度的浪费是致命的障碍. 所讨论的数组是常量. "
      "因此, 它应当在循环之外分配" -- "甚至在函数之外.")
   ((Exercise) "我们之前遇到过这样的情况吗? 我们应当如何着手处理它?")
   (P "假如我们手工编写像" (Code "mvmult_let1")
      "这样的代码, 那么我们就会在函数之外分配数组, 用let将其绑定到一个变量, "
      "并在循环中使用那个变量. 幸运的是, 最近的MetaOCaml恰好提供了这个操作: "
      "用let绑定一个表达式的结果, "
      "其中let约束子被放置在尽可能靠外的地方 (但仍处于该表达式的自由变量, "
      "如果有的话, 的约束子的作用域之内). 这个操作称为" (Code "genlet") " {原注: "
      (Code "genlet") "是MetaOCaml的一个相当新的设施, 它的接口可能会改变. 例如, "
      "它可能会在不同的库模块中定义. 请阅读你的MetaOCaml版本的发行说明.}. 以下是"
      (Code "copy_row") "的新版本 (仅在" (Code "genlet") "上有区别):"
      (CodeB "let copy_row_let : copy_row_t = fun v ->
  let vcode = " (WB "Print_code.genlet") "
    .&lt;Array.of_list
      .~(List.fold_right (fun h t -> .&lt;.~h :: .~t>.)
                (List.map Lift_float.lift
                 (Array.to_list v))
                .&lt;[]>.)>.
  in fun idx -> .&lt;.~vcode.(.~idx)>.")
      "相应的生成器:"
      (CodeB "let mvmult_let2 =
  mvmult_abs
  (let module MV = MVMULT(RingFloatOPCode)(VecRStaOptDynFloat) in
   MV.mvmult)
   (amatcopy " (WB "copy_row_let") ")")
      "以及生成的代码 (改动已高亮):"
      (CodeB "val mvmult_let2 : (float array -> float array -> unit) code = .&lt;
  " (WB "let lv_31 = Array.of_list [0.; 0.; 0.2; 0.3; 0.5] in") "
  fun vout_27 v_28 ->
      assert ((5 = Array.length vout_27) &amp;&amp; (5 = Array.length v_28));
      vout_27.(0) &lt;- v_28.(0) *. 0.5 +. v_28.(3) *. 0.5;
      vout_27.(1) &lt;- v_28.(2);
      vout_27.(2) &lt;- v_28.(1);
      vout_27.(3) &lt;-
         (let sum_29 = Pervasives.ref 0. in
           for i_30 = 0 to 5 - 1 do
             sum_29 := (! sum_29) +. v_28.(i_30) *. " (WB "lv_31") ".(i_30)
           done;
           ! sum_29);
      vout_27.(4) &lt;- v_28.(2) *. 0.3 +. v_28.(4) *. 0.7>.")
      "我们达到了理想.")
   (P "既然代码现在是自成一体的且类似C的 (命令式的, 没有内部函数或者高阶函数), "
      "它就可以相当直接地转换为C, 例如使用离岸. "
      "我们不展示这段C代码 (离岸仍然是一个实验性的设施), 但它并不那么难以想象.")
   ((Exercise) "尽管传给" (Code "copy_row")
               "的数组 (矩阵行) 应当足够稠密 (否则, 它们的点积循环就会被展开), "
               "仍然可能有许多零, 它们在生成的代码中占用空间. 改动" (Code "copy_row")
               "以使用一种避免存储零, 而仍然允许相对廉价地访问元素的表示.")
   ((Exercise) "我们一直假定已知的矩阵" (Code "a") "表示为嵌套的" (Code "float array array")
               ", 这在OCaml中是典型的. 挑战说, 矩阵是庞大的且大部分是稀疏的. "
               "考虑一种更经济的表示 (例如邻接表). 为了使用紧凑表示的" (Code "a")
               ", 生成器有多少必须改动? 生成的代码会有任何改变吗?")
   ((Exercise) (Code "amatcopy")
               "的代码有一个很大的缺点, 幸运的是它迄今为止还没有造成影响: 如果" (Code "a")
               "的用户访问" (Code "a")
               "的同一行两次, 它就会被复制两次. 找到一种避免这一点的方法.")
   ((Exercise) (B "[高级]") " " "检测矩阵是被顺序访问的, 并做些更聪明的事情来简化访问.")
   (H3. "回顾" #:id "matvec-recap")
   (P "我们再一次遇到了一般性与性能的权衡: " (Code "MVMULT")
      "是一般的, 简洁的, 显然正确的, 因为它是教科书规约的重述. 它的朴素实现"
      (Code "mvmult_p")
      "是低效的, 这是由于经过抽象层的间接数组访问. 另一方面, 高度特化而高效的代码"
      (Code "mvmult_let2")
      "则更难手工编写, 也更难看出是正确的. 当我们不断调整特化的代码以顾及" (Code "a")
      "中的变化 (这在生物信息学实验的过程中经常发生) 时, 维持正确性就尤其困难.")
   (P "在本章中我们看到了这一权衡的化解: 高性能的代码" (Code "mvmult_let2") "是从完全相同的"
      (Code "MVMULT") "机械地得到的. 如果矩阵" (Code "a")
      "改变了, 我们所需要做的就只是重新求值" (Code "mvmult_let2")
      ", 以得到新的, 同样特化的版本.")
   (P (Cite "kiselyov2004" "Kiselyov et al. (2004)")
      " 首次表明了如何在我们甚至不能检视代码的情况下优化它. 然而, "
      "当时还不清楚优化是否能够像编译器的遍那样模块化地编程. 这事实证明也是可能的, "
      "正如我们在本章中所看到的. 优化是在高的抽象层次上逐渐引入的, "
      "而且它们是经过类型检查的, 因而确保了所得到的代码一定能编译. "
      "优化作为可重用的模块, 以分层的方式编程. 既然生成的代码的表示没有暴露, "
      "而且对它的重排是被禁止的, 我们就别无选择, "
      "只能根据代码的恰当的高层性质来开发优化. 优化的高层次和复合性, "
      "有利于由领域专家来编写优化库.")))
(define (ch6)
  (list
   (H2. "从解释器到编译器: 用于图像操作的DSL" #:id "image-dsl-chapter")
   (P "分阶段的一个常见应用是构建DSL编译器. 首先, 人们将DSL实现为一个解释器; "
      "对它进行分阶段就产生了一个编译器. "
      "一门计算密集的图像处理DSL显然会从编译中受益. 我们教程的问题是"
      (Cite "herrmann2006" "Herrmann和Langhammer (2006)")
      " 中所描述的图像处理DSL编译器的一个非常简单的版本.")
   (H3. "图像处理DSL" #:id "image-dsl")
   (P "我们的灰度图像处理DSL相当精简, 常规, 且无类型. 它由以下模块签名定义, "
      "以tagless-final风格嵌入在OCaml中 (代码在" (Code "imgdsl.mli") "中):"
      (CodeB "module type IMGDSL = sig
  type exp

  val int: int -> exp
  val load: string -> exp
  val display: exp -> exp
  val it: exp
  val ( +% ): exp -> exp -> exp
  val ( -% ): exp -> exp -> exp
  val ( *% ): exp -> exp -> exp
  val ( &lt;% ): exp -> exp -> exp
  val ( >% ): exp -> exp -> exp
  val ( =% ): exp -> exp -> exp
  val if_: exp -> exp -> exp -> exp
  val iterate: exp -> exp -> exp
end")
      "这里, " (Code "exp") "是DSL表达式的类型. 该语言具有整数字面量, "
      "算术表达式和布尔表达式 (它们的运算记作" (Code "+%") ", " (Code "*%") ", " (Code ">%")
      "等), 以及条件表达式. 有从文件加载图像以及显示图像的操作. 唯一不熟悉的"
      (Code "iterate") "接受一个图像和一个表达式, 并在图像的每个像素上求值后者, 同时将"
      (Code "it") "绑定到当前的像素值. 表达式的结果 (它必须是一个整数) 被存储到当前像素中. "
      "以下DSL表达式"
      (CodeB "display(
   iterate (load \"takaosan.pgm\")
      (if_ (it >% int 128)
           (int 2 *% (it -% int 128))
           (int 0)))")
      "加载一个图像, 对其亮度进行阈值处理和增强, 并显示结果.")
   (H3. "解释DSL" #:id "interpreting")
   (P "签名" (Code "IMGDSL") "表明了DSL具有什么操作" --
      "但没有表明它们的含义. 含义由一个实现给出, 我们现在就来开发它. (相应的代码在"
      (Code "img_interp.ml") "中.)")
   (P "首先我们应当决定DSL表达式在OCaml中的表示. DSL具有整数, 布尔值和图像, 于是:"
      (CodeB "type value = Int of int | Bool of bool | Img of img") "其中" (Code "img")
      "是一个在小型灰度图像处理库" (Code "grayimg.mli") "和" (Code "grayimg.ml")
      "中定义的抽象类型. 该库具有这样的操作: " (Code "read_pgm") "从文件加载" (Code "img")
      ", 显示它, 以及将图像像素作为一个线性数组 (准确地说, 是OCaml的bigarray库的"
      (Code "Bigarray.Array1") ") 以逐行的顺序访问.")
   (P "因而, 一个DSL表达式可以表示为一个函数" (CodeB "type exp = value -> value") "它接收与"
      (Code "it") "关联的值并计算表达式的值.")
   (P "我们现在逐一实现DSL的操作. 操作" (Code "int") "将一个OCaml整数变成一个DSL表达式: "
      (Code "int x") "因而是一个函数, 它接收" (Code "it")
      "的当前值 (它并不需要这个值), 并返回" (Code "x") "作为DSL值, 带有适当的标签:"
      (CodeB "let int x = fun _ -> Int x"))
   (P "加载图像以类似的方式解释, 使用" (Code "grayimage") "库从文件中读入图像:"
      (CodeB "let load x = fun _ -> Img (read_pgm x)"))
   (P "操作" (Code "display e") "首先必须求值它的参数表达式, 方法是将" (Code "it")
      "的值传递给它. 然后我们检查结果: 如果是图像, 它就被显示出来; " "否则就报告一个错误."
      (CodeB "let display e = fun itv ->
  match e itv with
  | Img x -> Grayimg.display x; Int 0
  | _   -> failwith \"Display: type error\"")
      "这个错误本质上是一个类型错误, 但它是在运行时报告的: 我们的DSL是无类型的. "
      "(既然我们的DSL中没有单元类型, 我们就转而返回零.)")
   ((Exercise) "编写算术运算和布尔运算的解释.")
   (P "条件表达式先求值测试表达式, 然后根据测试的结果求值表达式" (Code "et") "或"
      (Code "ef") "之一 (如果测试表达式返回了布尔值以外的东西, 则报告一个错误):"
      (CodeB "let if_ e et ef = fun itv ->
  match e itv with
  | Bool true -> et itv
  | Bool false -> ef itv
  | _       -> failwith \"if: type error\""))
   (P "名副其实, " (Code "it") "表达式给出绑定到它的值, 该值是作为参数接收到的:"
      (CodeB "let it   = fun itv -> itv"))
   (P "操作" (Code "iterate") "接受两个表达式. 第一个立刻被求值, 并且应当产生一个图像. "
      "第二个表达式在那个图像的每个像素上求值" -- "即在一个循环中" -- "同时将" (Code "it")
      "绑定到当前像素. 结果 (它必须是一个整数) 更新当前像素."
      (CodeB "let iterate e body = fun itv ->
  match e itv with
  | Img img ->
    let pxs = pixels img in
    let open Bigarray.Array1 in
    for i = 0 to dim pxs - 1 do
      let p = unsafe_get pxs i in
      match body (Int p) with
      | Int v -> unsafe_set pxs i v
      | _   -> failwith \"iterate: updater must return an int\"
    done;
    Img img
  | _   -> failwith \"iterate: first argument must be an image\"")
      "在这里, 动态类型检查变得相当沉重: "
      "对表达式是否真的返回整数的测试是在图像的每个像素上执行的.")
   (P "为了求值一个表达式, 我们必须将绑定到" (Code "it") "的值传递给它. 最初, 我们传递零:"
      (CodeB "let run : exp -> value = fun e -> e (Int 0)"))
   (P "于是, 样例表达式如下运行"
      (CodeB "let open Img_interp in
 run
  display(
     iterate (load \"takaosan.pgm\")
        (if_ (it >% int 128)
             (int 2 *% (it -% int 128))
             (int 0)))")
      "自己试一试, 看看结果 (样例图像文件" (Code "takaosan.pgm")
      "包括在随附的代码中). 其他例子在" (Code "img_ex.ml") "和" (Code "img_trans.ml") "中.")
   (P "解释DSL显然承担着构建和应用表示DSL表达式的闭包的开销 (解释开销), "
      "外加附加和检查值标签" (Code "Int") ", " (Code "Bool") "和" (Code "Img")
      "的开销. 移除这种开销正是编译的目标.")
   (H3. "编译DSL" #:id "compiling")
   (P "我们现在对DSL解释器进行分阶段. 分阶段的解释器 (代码在" (Code "img_comp.ml")
      "中) 接收一个程序, 并产生计算其值的代码, 而不是产生它的值. "
      "分阶段的解释器因而生成特化到给定程序的解释代码: 分阶段的解释器就是编译器. "
      "将解释器特化到一个程序带来了一个意想不到的好处: 静态类型检查. "
      "类型错误 (例如试图显示一个整数, "
      "或者将一个布尔值与一个图像相加) 在程序运行之前就被报告" --
      "实际上, 是在编译完成之前. 消除运行时类型错误是移除值标签开销的一个后果" --
      "这也让我们能够在OCaml或C中原生地表示DSL的值. "
      "在所有图像像素上的循环应当会得到显著的提速.")
   (P "另一个惊喜是, 对解释器进行分阶段原来是多么简单. 解释器在"
      (CodeB "type value = Int of int | Bool of bool | Img of img")
      "上操作, 而编译器则处理分阶段的值"
      (CodeB "type svalue = Int of int code | Bool of bool code | Img of img code")
      "它们是用其类型, 即当前阶段的标签, 来注解的代码片段. 和之前一样, 表达式是在给定"
      (Code "it") "的" (Code "svalue") "的情况下计算表达式的结果 (即表达式的代码) 的函数:"
      (CodeB "type exp = svalue -> svalue"))
   (P "例如, " (Code "int x") "现在是一个代码生成器, 它接受一个OCaml整数" (Code "x")
      ", 并产生求值为这个整数的代码 (和之前一样, 忽略绑定到" (Code "it") "的"
      (Code "svalue") ")" (CodeB "let int x : exp = fun _ -> Int .&lt;x>.")
      "对解释器进行分阶段, 大体上说, 就是放置分阶段注解 (向OCaml类型检查器寻求提示, "
      "正如我们自始至终所做的那样).")
   (P "同样地, " (Code "load x") "不是现在加载图像, 而是构建相应的代码:"
      (CodeB "let load x : exp = fun _ -> Img (genlet .&lt;read_pgm x>.)")
      "然而有一个微妙之处: 单纯的" (Code ".&lt;read_pgm x>.")
      "是一个加载图像的带副作用的表达式的代码: "
      "它不是像数字或变量这样的惰性的值的代码. 我们希望" (Code "svalue") "像解释器中的"
      (Code "value")
      "那样, 可以在计算中使用多次, 而不用担心重复副作用. 这就是为什么我们依赖"
      (Code "genlet") "来生成一个let绑定, 并返回相应的let绑定变量的名字. "
      "这个变量名可以在生成的代码中使用多次 (每当我们需要所加载的图像时), "
      "而加载本身只执行一次.")
   (P "对" (Code "display") "的分阶段遵循放置注解的相同模式:"
      (CodeB "let display e : exp = fun itv ->
  match e itv with
  | Img x -> Int (genlet .&lt;Grayimg.display .~x; 0>.)
  | _   -> failwith \"Display: type error\"")
      "现在值标签在当前阶段, 即在编译时被检查. 类型错误因而在编译代码时, "
      "远在代码运行之前, 就被报告.")
   ((Exercise) "编写算术运算和布尔运算以及条件表达式的编译.")
   (P "和之前一样, " (Code "it") "返回绑定到它的任何东西:"
      (CodeB "let it : exp   = fun itv -> itv") "操作" (Code "iterate")
      "以相同的模式进行分阶段, 即对解释器代码作分阶段注解:"
      (CodeB "let iterate e body : exp = fun itv ->
  match e itv with
  | Img img -> Img (genlet
      .&lt;let pxs = pixels .~img in
        let open Bigarray.Array1 in
        for i = 0 to dim pxs - 1 do
          let p = unsafe_get pxs i in
          .~(match body (Int .&lt;p>.) with
             | Int v -> .&lt;unsafe_set pxs i .~v>.
             | _   -> failwith \"iterate: updater must return an int\")
        done;
        .~img>.)
  | _   -> failwith \"iterate: first argument must be an image\"")
      "对迭代的表达式是否真的产生整数的检查, 现在在编译时完成. 因此, "
      "循环应当没有开销地运行.")
   (P "整个程序必须产生一个" (Code "int") " (因为我们没有单元类型)"
      (CodeB "let run : exp -> int code = fun e ->
  match e (Int .&lt;0>.) with
  | Int x -> x
  | _   -> failwith \"The whole program must produce an int\""))
   (P "DSL编译器" (Code "img_comp.ml") ", 就像" (Code "img_interp.ml") "一样, 是"
      (Code "IMGDSL") "的一个实现. 任何针对" (Code "IMGDSL")
      "编写的代码都可以原封不动地被解释或者被编译. 编译贯穿示例"
      (CodeB "let ex5c =
 let open Img_comp in
 run
  display(
     iterate (load \"takaosan.pgm\")
        (if_ (it >% int 128)
             (int 2 *% (it -% int 128))
             (int 0)))")
      "产生以下代码:"
      (CodeB "- : int code = .&lt;
let lv_17 = Grayimg.read_pgm \"takaosan.pgm\" in
let lv_21 =
  let pxs_18 = Grayimg.pixels lv_17 in
  for i_19 = 0 to (Bigarray.Array1.dim pxs_18) - 1 do
     let p_20 = Bigarray.Array1.unsafe_get pxs_18 i_19 in
     Bigarray.Array1.unsafe_set pxs_18 i_19
       (if p_20 > 128 then 2 * (p_20 - 128) else 0)
  done;
  lv_17 in
let lv_22 = Grayimg.display lv_21; 0 in lv_22>.")
      "运行这段代码不再构造任何闭包, 也不再附加或检查任何标签. "
      "这样的命令式的一阶代码转换为C是简单的.")
   ((Exercise) "量化由编译带来的加速: 编写一个基准测试并测量运行时间. 使用"
               (Code "Runnative.run") "来运行代码.")
   ((Exercise) "采用tagless-final方法给图像DSL添加类型, 并查看是否不再需要值标签.")))
(define (ch7)
  (list
   (H2. "进一步的挑战" #:id "further-challenges")
   (H3. "数字滤波器" #:id "challenge-filters")
   (P "学习了线性代数特化的系统性方法之后, 我们应当将其应用于数字滤波器的特化. "
      "该项目是要依靠线性代数DSL, 重新实现最优FIR滤波器的生成器. 确保执行代数化简, "
      "以便为回声滤波器生成真正最优的代码.")
   (P "还可以尝试:"
      (Ul (Li "不同的边界条件和平滑窗;")
        (Li "生成用于原地滤波的代码;")
        (Li "为特定种类的滤波器 (低通, 双抽头等) 实现一种设计方法论;")
        (Li "为滤波器设计编写一个框架, 图形化的或者其他形式的.")))
   (H3. "线性代数DSL" #:id "challenge-linalg")
   (P "须田礼仁建议为其他复向量运算生成特化的代码, 例如" (&<- $z (&+ (&i* $a $x_i) $y_i))
      ", 其中" $a "是标量. (后一运算的常用BLAS名称是" (Code "caxpy") ", 其中'p'代表plus.)")
   (P "须田礼仁还提出了 {原注: "
      (Url "https://github.com/StagedHPC/shonan-challenge/tree/master/problems/spvec")
      "} 为" (&<- $z (&+ (&i* $a $x_i) $y_i)) "生成代码的问题, 其中" $a "是标量, 而" $x "和"
      $y "是浮点稀疏向量. 尝试稀疏向量的各种表示.")
   (P (Ref "algebraic-simplifications")
      "中的代数化简相当容易: 与零的加法和乘法, 与一的乘法. 我们能不能也化简"
      (&+ (&i* (Mn "0.5") $x) (&i* (Mn "0.5") $y)) "?")
   (P "我们迄今为止所实现的向量和矩阵运算不需要对向量元素的随机访问: "
      "顺序访问 (流式访问) 就足够了. 这种向量流的接口应当是什么, "
      "如何用它们来编写矩阵-向量乘法, 以及如何实现和优化它们? 旧的LinAlg库"
      (Url "http://okmij.org/ftp/NumMath.html#cpp.linalg") "给出了许多提示.")
   (H3. "其他挑战" #:id "challenge-other")
   (P "村主崇行 (Takayuki Muranushi) 提出了一个湘南挑战, "
      "即生成交错网格上的弹性波方程求解器 {原注: "
      (Url "https://github.com/StagedHPC/shonan-challenge/tree/master/problems/staggered-mesh")
      "}.")
   (P "几何代数是另一个提供了异常一般而清晰的形式体系的领域" --
      "其直接的实现则异常低效. 试着应用本教程的方法; 想法见"
      (Cite "fontijne2006" "Fontijne (2006)") ".")
   (P "同样地, 生成特化到某个文法的句法分析器一直是一个有吸引力的挑战. "
      "特别吸引人的是利用" (Cite "nederhof2004" "Nederhof和Satta (2004)")
      " 的一般的下推形式体系, 使用代码生成来移除一般性的开销. "
      "元编程被证明对另一种一般的形式体系也是有效的: 句法分析器组合子 "
      (Cite "jonnalagedda2014" "(Jonnalagedda et al., 2014)")
      "; 用各种组合子的集合 (回溯, PEG, 二元等) 进一步探索这个方向似乎是值得的.")
   (P (Ref "image-dsl-chapter") "中对图像DSL解释器的分阶段令人想起另一门DSL: 数据库查询. "
      "对它的解释器进行分阶段确实是有利可图的 "
      (Cite "klonatos2014" "(Klonatos et al., 2014)")
      ". 尝试类似的 (SQL和非SQL的) 数据库特化.")))
(define (ch8)
  (list
   (H2. "结论" #:id "conclusions")
   (P "一边是清晰性, 可维护性, 开发的容易程度, 另一边是性能, "
      "两者之间的权衡是真实存在的. 在整个教程中我们一次又一次地遇到它. "
      "我们也看到了这一权衡得到化解. 选取得当的抽象 (例如, "
      "以tagless-final风格嵌入的DSL) 让领域专家能够容易地编写代码, "
      "容易地看出它是正确的, 并容易地表达领域特定的知识和优化. "
      "代码生成从所得到的代码中移除抽象的开销 (将开销转移到生成器, "
      "在那里它是可以承受的).")
   (P "最近的" (Cite "kiselyov2017stream" "(Kiselyov et al., 2017)") " 在" (Q "工业强度")
      "的流处理上强化了这一经验. "
      "该论文中所设计的strymonas库让我们通过自由地嵌套和插入像映射, 过滤器, "
      "连接等这样的组件来构建流水线. 结果是高度命令式的代码, "
      "其性能不仅接近而且匹敌手写的代码 (在手写代码切实可行的那些情形下).")
   (P "如果我们利用抽象和类型, 那么构建哪怕是复杂的生成器也是简单的. " "OCaml优秀的抽象设施"
      -- "从高阶函数到模块系统" --
      "让我们能够以小片段的方式编写和调试生成器, 并用分离的层来复合优化. "
      "正如我们一直所说的, 有了代码生成, 抽象就毫无代价. 我们可以尽情地抽象.")
   (P "分阶段的类型有特别大的帮助. 它们有助于确保编译生成的代码不会产生错误. "
      "有问题的生成器会以有帮助的错误消息来报告, "
      "这些消息指向生成器的代码 (而不是生成的代码). 此外, 我们在许多场合看到, "
      "为了对代码进行分阶段, 我们只需要给予它想要的签名, 将代码提交给类型检查器, "
      "并修复所报告的错误. 类型检查器主动地帮助我们编写代码.")
   (P "本教程涵盖了MetaOCaml中十年来一直稳定且预期将保持如此的部分. "
      "MetaOCaml是一个活跃开发的项目, 具有更多的实验性特性, " "例如仅仅顺带提到过的离岸和"
      (Code "genlet")
      ". 它们都有助于容易地编写生成器, 并产生更快的代码, 同时维持对结果的信心.")))
(define (back)
  (list
   (H2 "致谢")
   (P "我非常感谢Walid Taha将我引入MetaOCaml, 感谢他的鼓励以及许许多多令人振奋的交谈. "
      "感谢Jeremy Yallop的许多讨论和评论. "
      "我感谢函数式语言的实现与应用研讨会 (IFL 2017) 上MetaOCaml教程的组织者和参与者. "
      "匿名审稿人的评论帮助改进了行文.")
   (P "这项工作部分地得到了JSPS KAKENHI的资助, 编号17K00091.")
   (H2 #:attr* '((id "code-index")) "附带代码索引")
   (P "本教程的完整源代码作为补充材料提供, 见"
      (Url "http://dx.doi.org/10.1561/2500000038_supp") ", 亦见"
      (Url "http://okmij.org/ftp/meta-programming/tutorial/") ".")
   (P "补充材料包含以下文件:")
   (SimpleTable
    ((Code "power.ml") "引入性的幂的例子" (Span (Ref "power")))
    ((Code "power_rts.ml") "幂的运行时特化" (Span (Ref "runtime-specialization")))
    ((Code "powerf_rts.ml") "同上, 但针对浮点数的幂" "")
    ((Code "square.ml") "外部定义的平方函数" (Span (Ref "power")))
    ((Code "filter.ml") "生成最优的FIR滤波器" (Span (Ref "filtering")))
    ((Code "lift.ml") "将值提升到代码" (Span (Ref "csp-digression")))
    ((Code "ring.ml") "抽象算术: 环" (Span (Ref "arithmetic")))
    ((Code "vector.ml") "抽象向量与BLAS 1" (Span (Ref "arithmetic")))
    ((Code "complex.ml") "复向量算术" (Span (Ref "arithmetic")))
    ((Code "cmplx.mli") "定义数据类型cmplx" (Span (Ref "arithmetic")))
    ((Code "mvmult_full.ml") "最优的矩阵-向量乘法" (Span (Ref "blas2")))
    ((Code "imgdsl.mli") "用于图像操作的DSL" (Span (Ref "image-dsl-chapter")))
    ((Code "img_ex.ml") "样例DSL表达式" (Span (Ref "interpreting")))
    ((Code "img_interp.ml") "DSL解释器" (Span (Ref "interpreting")))
    ((Code "img_comp.ml") "分阶段的解释器: 编译器" (Span (Ref "compiling")))
    ((Code "img_trans.ml") "解释和编译这些例子" (Span (Ref "interpreting") ", " (Ref "compiling")))
    ((Code "grayimg.mli, grayimg.ml") "低层图像处理库" (Span (Ref "interpreting")))
    ((Code "takaosan.pgm") "供处理的样例图像" (Span (Ref "image-dsl-chapter")))
    ((Code "Makefile") "如何构建教程代码" ""))
   (H2 "参考文献")
   (Ul
    (Bib "aktemur2013"
         "Baris Aktemur, Yukiyoshi Kameyama, Oleg Kiselyov, and Chung-chieh Shan. Shonan "
         "challenge for generative programming: Short position paper. In Elvira Albert "
         "and Shin-Cheng Mu, editors, Proceedings of the 2013 ACM SIGPLAN Workshop on "
         "Partial Evaluation and Program Manipulation, pages 147&ndash;154, New York, "
         "2013年1月. ACM Press.")
    (Bib "asai2016"
         "Kenichi Asai. Toward introducing binding-time analysis to MetaOCaml. In PEPM, "
         "pages 97&ndash;102.")
    (Bib "bawden1999"
         "Alan Bawden. Quasiquotation in Lisp. In PEPM, number NS-99-1 in Note, pages "
         "4&ndash;12. BRICS, 1999年1月.")
    (Bib "blas2017"
         "BLAS. BLAS: basic linear algebra subprograms. "
         (Url "http://www.netlib.org/blas/")
         ", 2017年2月.")
    (Bib "calcagno2003"
         "Cristiano Calcagno, Walid Taha, Liwen Huang, and Xavier Leroy. Implementing "
         "multi-stage languages using ASTs, gensym, and reflection. In GPCE, number 2830 "
         "in Lecture Notes in Computer Science, pages 57&ndash;76, 2003年9月22&ndash;25日.")
    (Bib "carette2011"
         "Jacques Carette and Oleg Kiselyov. Multi-stage programming with functors and "
         "monads: Eliminating abstraction overhead from generic code. Science of Computer "
         "Programming, 76(5):349&ndash;375, 2011. doi: 10.1016/j.scico.2008.09.008.")
    (Bib "carette2009"
         "Jacques Carette, Oleg Kiselyov, and Chung-chieh Shan. Finally tagless, "
         "partially evaluated: Tagless staged interpreters for simpler typed languages. "
         "Journal of Functional Programming, 19(5):509&ndash;543, 2009.")
    (Bib "cohen2006"
         "Albert Cohen, Sébastien Donadio, María Jesús Garzarán, Christoph Armin "
         "Herrmann, Oleg Kiselyov, and David A. Padua. In search of a program generator "
         "to implement generic transformations for high-performance computing. Science of "
         "Computer Programming, 62(1):25&ndash;46, 2006年9月.")
    (Bib "eckhardt2007"
         "Jason Eckhardt, Roumen Kaiabachev, Emir Pasalic, Kedar N. Swadi, and Walid "
         "Taha. Implicitly heterogeneous multi-stage programming. New Generation "
         "Computing, 25(3):305&ndash;336, 2007. doi: 10.1007/s00354-007-0020-x.")
    (Bib "ershov1977a"
         "Andrei P. Ershov. On the partial computation principle. IPL: Information "
         "Processing Letters, 6(2):38&ndash;41, 1977a.")
    (Bib "ershov1977b"
         "A.P. Ershov. A theoretical principle of system programming. Doklady AN SSSR "
         "(Soviet Mathematics Doklady), 18(2):312&ndash;315, 1977b.")
    (Bib "fontijne2006"
         "Daniel Fontijne. Gaigen 2: a geometric algebra implementation generator. In "
         "Proceedings of GPCE 2006: 5th International Conference on Generative "
         "Programming and Component Engineering, pages 141&ndash;150, New York, 2006年10月. "
         "ACM Press. doi: 10.1145/1173706.1173728.")
    (Bib "frigo2005"
         "Matteo Frigo and Steven G. Johnson. The design and implementation of FFTW3. "
         "Proceedings of the IEEE, 93(2):216&ndash;231, 2005.")
    (Bib "hamming1997"
         "Richard W. Hamming. Digital Filters. Prentice-Hall, Englewood Cliffs, NJ, 1997, "
         "1983, 1989.")
    (Bib "herrmann2006"
         "Christoph A. Herrmann and Tobias Langhammer. Combining partial evaluation and "
         "staged interpretation in the implementation of domain-specific languages. "
         "Science of Computer Programming, 62(1):47&ndash;65, 2006年9月. doi: "
         "10.1016/j.scico.2006.02.002.")
    (Bib "jonnalagedda2014"
         "Manohar Jonnalagedda, Thierry Coppey, Sandro Stucki, Tiark Rompf, and Martin "
         "Odersky. Staged parser combinators for efficient data processing. In OOPSLA, "
         "pages 637&ndash;653. ACM, 2014.")
    (Bib "kiselyov2012"
         "Oleg Kiselyov. Typed tagless final interpreters. In Proceedings of the 2010 "
         "International Spring School Conference on Generic and Indexed Programming, "
         "SSGIP’10, pages 130&ndash;174. Springer-Verlag, Berlin, Heidelberg, 2012. doi: "
         "10.1007/978-3-642-32202-0_3.")
    (Bib "kiselyov2014"
         "Oleg Kiselyov. The design and implementation of BER MetaOCaml - system "
         "description. In FLOPS, number 8475 in Lecture Notes in Computer Science, pages "
         "86&ndash;102. Springer, 2014. doi: 10.1007/978-3-319-07151-0_6.")
    (Bib "kiselyov2017ber"
         "Oleg Kiselyov. BER MetaOCaml N104. "
         (Url "http://okmij.org/ftp/ML/MetaOCaml.html")
         ", 2017年1月.")
    (Bib "kiselyov2004"
         "Oleg Kiselyov, Kedar N. Swadi, and Walid Taha. A methodology for generating "
         "verified combinatorial circuits. In EMSOFT, pages 249&ndash;258, "
         "2004年9月27&ndash;29日.")
    (Bib "kiselyov2016"
         "Oleg Kiselyov, Yukiyoshi Kameyama, and Yuto Sudo. Refined environment "
         "classifiers - type- and scope-safe code generation with mutable cells. In "
         "Atsushi Igarashi, editor, APLAS, volume 10017 of Lecture Notes in Computer "
         "Science, pages 271&ndash;291. Springer-Verlag, 2016. doi: "
         "10.1007/978-3-319-47958-3_15.")
    (Bib "kiselyov2017stream"
         "Oleg Kiselyov, Aggelos Biboudis, Nick Palladinos, and Yannis Smaragdakis. "
         "Stream fusion, to completeness. In POPL ’17: Conference Record of the Annual "
         "ACM Symposium on Principles of Programming Languages, pages 285&ndash;299, New "
         "York, 2017年1月. ACM Press. doi: 10.1145/3009837.")
    (Bib "klonatos2014"
         "Yannis Klonatos, Christoph Koch, Tiark Rompf, and Hassan Chafi. Building "
         "efficient query engines in a high-level language. PVLDB, 7(10):853&ndash;864, 2014.")
    (Bib "lengauer2006"
         "Christian Lengauer and Walid Taha, editors. MetaOCaml Workshop 2004, volume "
         "62(1) of Science of Computer Programming, 2006年9月.")
    (Bib "markall2013"
         "Graham R. Markall, Florian Rathgeber, Lawrence Mitchell, Nicolas Loriant, Carlo "
         "Bertolli, David A. Ham, and Paul H. J. Kelly. Performance-portable finite "
         "element assembly using pyOP2 and FEniCS. In Julian M. Kunkel, Thomas Ludwig, "
         "and Hans Werner Meuer, editors, Supercomputing - 28th International "
         "Supercomputing Conference, ISC 2013, volume 7905 of Lecture Notes in Computer "
         "Science, pages 279&ndash;289. Springer, 2013年6月.")
    (Bib "nederhof2004"
         "Mark-Jan Nederhof and Giorgio Satta. Tabular parsing. Formal Languages and "
         "Applications, Studies in Fuzziness and Soft Computing, 148:529&ndash;549, "
         "2004年4月5日. URL "
         (Url "http://arxiv.org/abs/cs/0404009")
         ".")
    (Bib "ofenbeck2016"
         "Georg Ofenbeck, Tiark Rompf, and Markus Püschel. RandIR: differential testing "
         "for embedded compilers. In Aggelos Biboudis, Manohar Jonnalagedda, Sandro "
         "Stucki, and Vlad Ureche, editors, Proceedings of the 7th ACM SIGPLAN Symposium "
         "on Scala, SCALA@SPLASH 2016, pages 21&ndash;30. ACM, 2016年10月30日至11月4日. doi: "
         "10.1145/2998392.")
    (Bib "pepm2016"
         "PEPM. Proceedings of the 2016 ACM SIGPLAN Symposium on Partial Evaluation and "
         "Semantics-Based Program Manipulation, New York, 2016年1月. ACM Press.")
    (Bib "puschel2005"
         "Markus Püschel, José M. F. Moura, Jeremy Johnson, David Padua, Manuela Veloso, "
         "Bryan W. Singer, Jianxin Xiong, Franz Franchetti, Aca Gačić, Yevgen Voronenko, "
         "Kang Chen, Robert W. Johnson, and Nick Rizzolo. SPIRAL: Code generation for DSP "
         "transforms. Proceedings of the IEEE, 93(2):232&ndash;275, 2005.")
    (Bib "ragan2013"
         "Jonathan Ragan-Kelley, Connelly Barnes, Andrew Adams, Sylvain Paris, Frédo "
         "Durand, and Saman P. Amarasinghe. Halide: a language and compiler for "
         "optimizing parallelism, locality, and recomputation in image processing "
         "pipelines. In Hans-Juergen Boehm and Cormac Flanagan, editors, ACM SIGPLAN "
         "Conference on Programming Language Design and Implementation, PLDI ’13, pages "
         "519&ndash;530. ACM, 2013年6月.")
    (Bib "rompf2012"
         "Tiark Rompf and Martin Odersky. Lightweight modular staging: a pragmatic "
         "approach to runtime code generation and compiled DSLs. Commun. ACM, "
         "55(6):121&ndash;130, 2012. doi: 10.1145/2184319.2184345.")
    (Bib "rompf2013"
         "Tiark Rompf, Arvind K. Sujeeth, Nada Amin, Kevin J. Brown, Vojin Jovanovic, "
         "HyoukJoong Lee, Manohar Jonnalagedda, Kunle Olukotun, and Martin Odersky. "
         "Optimizing data structures in high-level programs: New directions for "
         "extensible compilers based on staging. In POPL ’13: Conference Record of the "
         "Annual ACM Symposium on Principles of Programming Languages, pages "
         "497&ndash;510, New York, 2013年1月. ACM Press.")
    (Bib "sheard2002"
         "Tim Sheard and Simon L. Peyton Jones. Template meta-programming for Haskell. In "
         "Manuel M. T. Chakravarty, editor, Haskell Workshop, pages 1&ndash;16, "
         "2002年10月3日. doi: 10.1145/581690.581693.")
    (Bib "smith2007"
         "Julius O. III Smith. Introduction to digital filters with audio applications, "
         "2007年9月. URL "
         (Url "https://ccrma.stanford.edu/~jos/filters/filters.html")
         ".")
    (Bib "taha2004"
         "Walid Taha. A gentle introduction to multi-stage programming. In DSPG 2003, "
         "number 3016 in Lecture Notes in Computer Science, pages 30&ndash;50, 2004.")
    (Bib "taha2008"
         "Walid Taha. A gentle introduction to multi-stage programming, part II. In Ralf "
         "Lämmel, Joost Visser, and João Saraiva, editors, Revised Papers from GTTSE "
         "2007: International Summer School on Generative and Transformational Techniques "
         "in Software Engineering II, number 5235 in Lecture Notes in Computer Science, "
         "pages 260&ndash;290, Berlin, 2008. Springer-Verlag.")
    (Bib "takashima2015"
         "Naoki Takashima, Hiroki Sakamoto, and Yukiyoshi Kameyama. Generate and "
         "offshore: type-safe and modular code generation for low-level optimization. In "
         "Proc. ACM SIGPLAN Workshop on Functional High-Performance Computing, FHPC@ICFP "
         "2015, Vancouver, BC, Canada, 2015年9月3日, pages 45&ndash;53. ACM, 2015. doi: "
         "10.1145/2808091.")
    (Bib "whaley2005"
         "R. Clint Whaley and Antoine Petitet. Minimizing development and maintenance "
         "costs in supporting persistently optimized BLAS. Software&mdash;Practice and "
         "Experience, 35(2):101&ndash;121, 2005年2月.")
    (Bib "white2014"
         "Leo White, Frédéric Bour, and Jeremy Yallop. Modular implicits. In Oleg "
         "Kiselyov and Jacques Garrigue, editors, ML/OCaml, volume 198 of EPTCS, pages "
         "22&ndash;63, 2014. URL "
         (Url "http://arxiv.org/abs/1512.01438")
         ".")
    (Bib "yallop2016"
         "Jeremy Yallop. Staging generic programming. In PEPM, pages 85&ndash;96."))))
(define (thunk:reconciling_abstraction_with_high_performance.html)
  (parameterize ([local-entry? #f]
                 [separate-class? #t])
  (apply
   TnTmPrelude
   #:title "调和抽象与高性能: MetaOCaml方法"
   #:css "styles.css"
   (H1. "调和抽象与高性能: MetaOCaml方法")
   (append (front) (ch1) (ch2) (ch3) (ch4) (ch5) (ch6) (ch7) (ch8) (back)))))
