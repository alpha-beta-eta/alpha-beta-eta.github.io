#lang racket
(provide shonan_tensor.html)
(require SMathML)
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
(define (Url url) (Href url url))
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define (Row . x*) (apply Tr (map Td x*)))
;references
(define (Cite n)
  (Span "[" (Href (format "#bib-~a" n) (~a n)) "]"))
(define (Bib n . html*)
  (Li #:attr* `((id ,(format "bib-~a" n)))
      (format "[~a] " n) (apply Span html*)))
;talks
(define (Talk title original speaker . html*)
  (apply Div (H3 title) (P (Q original) (Br) (I speaker)) html*))
(define (Day date theme . html*)
  (Div (H3 date) (P "主题: " theme) (apply Ul (map Li html*))))
(define shonan_tensor.html
  (TnTmPrelude
   #:title "快速, 狂暴而又正确的张量处理"
   #:css "styles.css"
   (H1. "快速, 狂暴而又正确的张量处理")
   (P "Albert Cohen, 亀山幸義 (Yukiyoshi Kameyama), Sven-Bodo Scholz, Oleg Kiselyov. 原文标题为"
      (Q "Fast, furious, and yet correct tensor processing")
      ", 是NII湘南会议 (Shonan Meeting) 的第249号报告 (ISSN 2186-7437), "
      "会议于2026年5月18日至22日举行. 封面署日本国立情报学研究所 (National Institute of Informatics), "
      "东京都千代田区一桥2-1-2.")
   (H2 "翻译术语对照")
   (CTable
    (Row "英文" "中文")
    (Row "fast and furious" "快速而狂暴 (习语, 也令人想到电影《速度与激情》的英文名)")
    (Row "tensor contraction" "张量缩并")
    (Row "shape / ragged shape" "形状 / 参差形状")
    (Row "padding / masking" "填充 / 掩码")
    (Row "kernel" "内核")
    (Row "rank-polymorphism" "秩多态")
    (Row "tensor comprehension" "张量推导式")
    (Row "biproduct" "双积")
    (Row "exterior algebra" "外代数")
    (Row "size type" "尺寸类型")
    (Row "tensor network" "张量网络")
    (Row "coupled-cluster ansatz" "耦合簇拟设")
    (Row "tile" "瓦片")
    (Row "state vector / gate (quantum)" "态矢量 / 门")
    (Row "uniqueness type" "唯一性类型")
    (Row "data layout" "数据布局")
    (Row "automatic differentiation (AD) / reverse mode" "自动微分 / 反向模式")
    (Row "adjoint" "伴随")
    (Row "nonblocking execution" "非阻塞执行")
    (Row "multi-stage programming" "多阶段编程")
    (Row "translation validation" "翻译验证")
    (Row "back-pressure" "反压")
    (Row "fill-in (sparse LU)" "填入元")
    (Row "strip-mining / co-iteration" "条带化 / 共同迭代")
    (Row "supercombinator" "超组合子")
    (Row "systolic" "脉动")
    (Row "agentic AI" "智能体AI"))
   (H2 "背景与引言")
   (P (Em "张量处理") "是基本线性代数 (BLAS) 的一种高级形式, 而后者" (Em "正是")
      "一般而言的数值编程的基础, 例如计算流体力学以及从海啸到流行病的各种模拟. "
      "张量处理也是机器学习的基础, 特别是大语言 (Transformer) 模型, 以及神经网络和概率编程. "
      "最高的性能是至关重要的. 张量处理最具挑战性的方面在于维度的数目, 尺寸, "
      "存储/访问格式的多样性, 以及对性能的要求.")
   (P "为了在合理的时间内完成巨大的 (就维度的数目, 尤其是就尺寸而言) 张量上的运算, "
      "张量处理常常不得不依赖于特殊的硬件, 从GPU到张量处理单元 (TPU), 神经处理单元 (NPU), "
      "再到诸如Groq这样的专用计算机体系结构.")
   (H3 "业界趋势与最新进展")
   (P "尽管专用的张量处理硬件可以提供极高的性能, 但对其编程也是同样大的挑战. "
      "第一个公开的, 也是最为著名的张量处理框架是TensorFlow, 其编程模型是构建显式的计算图, "
      "这与常规的编程颇为不同. 自那以后, 出现了许多弥合这一鸿沟的尝试, 其中应该提到的是PyTorch, "
      "它允许人们以或多或少符合习惯的风格用Python的一个子集编写程序, 然后将其"
      (Q "编译") "到GPU或其他后端.")
   (P "张量处理器的极大多样性和各自的怪癖迫切地呼唤某种层次的抽象, 于是便有了" (Em "中间物")
      "的涌现和激增: 中间层, DSL, 或者中间表示 (IR). 例子包括JAX "
      "(一个用于张量变换和面向GPU的编译的框架, 现在是PyTorch的底层), "
      "Futhark (用于GPU编程的数组语言) " (Cite 2) ", Pallas (JAX的一个细化, 主要面向TPU); MLIR "
      "(或者说, 一个没那么低层的虚拟机, 将JAX和普通的编译器优化带入同一个框架) "
      (Cite 4) " 甚至名字里就有" (Q "IR") ".")
   (H3 "主要问题: 信任寥寥, 保证无几")
   (P "中间DSL和IR无疑是有帮助的: 这就是它们得到广泛使用的原因. 然而, 它们并没有消除"
      (Em "不断手工编写和重写") "最低层 (例如CUDA) 内核的需要. 主要原因之一是缺乏信任: "
      "不相信由更高层次的描述编译/变换而来的张量处理器代码真的是正确的, 尤其是, 不相信它是快的.")
   (P "人们看到了对于" (Em "由构造保证的正确性") "的迫切需要. 正确性有许多方面:"
      (Ul
       (Li "最起码, 所生成的张量处理代码应该是良形且良类型的: "
           "其准备和向处理器的加载 (上传) 应该确定无疑地没有错误;")
       (Li "形状正确性: 所有的数组访问都必须确保在界内; 进行相加, 归约等运算的张量的维度必须匹配;")
       (Li "稀疏张量和参差形状的处理;")
       (Li "正确地处理填充 (恰当地对填充的数据施加掩码等) 以及相关的掩码;")
       (Li "对浮点表示上的张量缩并的精度进行推理, 以及对诸如因子分解和奇异值分解这样的张量代数变换的正确性进行推理;")
       (Li "对对齐进行推理并确保对齐;")
       (Li "确保没有竞争;")
       (Li "确保内核调度和内存传输上的约束得到满足;")
       (Li "用户友好性: 尽管常常被忽视, 用户友好性是至关重要的; "
           "如果程序员不能理解编译器在警告什么, 他们就会放弃;")
       (Li "形式化的, 可证明的, 机械化的正确性. 尽管很难指望编译器自动证明所生成的代码符合规约, "
           "但它至少应该通过报告所使用的断言和假设来帮助这样的证明 "
           "(这些断言和假设随后可以用于离线的, 机械化的或纸面的证明);")
       (Li "某些性能上的保证, 例如确保没有争用, 没有内存体冲突, 等等.")))
   (H3 "处理关键问题的途径")
   (P "广义上理解的正确性问题是迫切的. 有若干种途径正在发展之中, 例如:"
      (Ul
       (Li "秩多态 " (Cite 5) ";")
       (Li "张量推导式及其变换 " (Cite 6) ";")
       (Li "双积 " (Cite 3) ";")
       (Li "在APL中发现的数组编程模式;")
       (Li "外代数: 张量操作的一种一般途径 " (Cite 1) ";")
       (Li "形状演算和尺寸类型 " (Cite 2) ".")))
   (P "尽管所有这些途径都已展现出前景, 但它们仍处于发展之中, 而且是在彼此隔绝的社区里. "
      "本次研讨会的目标是将开发者聚集在一起, 谈论共同的问题和已经获得的洞见, "
      "以激励进一步的发展, 或许还有融汇.")
   (H2 "会议概览")
   (P "正如计划的那样, 研讨会的参与者由若干社区的代表构成: 张量处理框架的高级用户; "
      "多种张量处理框架, DSL和IR的开发者; 代数学家; 数组语言的高级用户和开发者. "
      "简而言之, 实践者, 计算机科学家和数学家.")
   (P "我们有意让会议主要由讨论和交叉启发构成, 而不是标准的会议式报告. "
      "我们确定了几个主题 (见上), 并围绕它们组织报告和讨论. 在研讨会期间, 我们还确定了更多的主题和挑战.")
   (H2 "参与者名单")
   (Ul
    (Li "Albert Cohen, Google DeepMind (组织者)")
    (Li "亀山幸義 (Yukiyoshi Kameyama), University of Tsukuba (组织者)")
    (Li "Sven-Bodo Scholz, Radboud University (组织者)")
    (Li "Oleg Kiselyov, Tohoku University (组织者)")
    (Li "Pascal Costanza, 独立研究者")
    (Li "Martin Elsman, University of Copenhagen")
    (Li "Jeremy Gibbons, University of Oxford")
    (Li "Vinod Grover, NVIDIA")
    (Li "Fritz Henglein, DIKU, University of Copenhagen")
    (Li "Gabriele Keller, Utrecht University")
    (Li "Thomas Koehler, CNRS")
    (Li "Geoffrey Mainland, Drexel University")
    (Li "Jose Nuno Oliveira, University of Minho and INESC TEC")
    (Li "Adam Paszke, Google DeepMind")
    (Li "Marc Pouzet, Ecole Normale Sup&eacute;rieure")
    (Li "Ponnuswamy (Saday) Sadayappan, University of Utah")
    (Li "Amir Shaikhha, University of Edinburgh")
    (Li "Artjoms Sinkarovs, University of Southampton")
    (Li "Tarmo Uustalu, Reykjavik University / Tallinn University of Technology")
    (Li "Edward Valeev, Virginia Tech")
    (Li "Ana-Lucia Varbanescu, University of Twente"))
   (H2 "会议日程")
   (Day "5月18日 (星期一)" "介绍; 硬件为王!"
        "自我介绍 (5-7分钟)"
        "Ponnuswamy Sadayappan (Saday) (第一场教程)"
        "挑战讨论")
   (Day "5月19日 (星期二)" "ML计算图, 动态形状, 异步; 代数, 算法"
        "Vinod Grover (第二场教程)"
        "Adam Paszke"
        "Edward Valeev (第三场教程)"
        "Martin Elsman")
   (Day "5月20日 (星期三)" "性能分析与性能工程; 远足"
        "Ana-Lucia Varbanescu (第四场教程)"
        "Albert Cohen"
        "讨论1: 超越库"
        "非正式的挑战讨论 (在远足和晚餐期间及之后)")
   (Day "5月21日 (星期四)" "编译器构造; 自动微分; 正确的张量计算"
        "Gabriele Keller"
        "Thomas Koehler"
        "Amir Shaikhha"
        "Fritz Henglein"
        "Artjoms Sinkarovs"
        "Pascal Costanza"
        "Jose Nuno Oliveira"
        "Marc Pouzet"
        "讨论2")
   (Day "5月22日 (星期五)" "最后的讨论; 结论"
        "Peter Braam"
        "Albert Cohen (数值)"
        "闭幕讨论: 收获与后续步骤")
   (H2 "报告摘要")
   (P "摘要按照日程中报告的顺序给出.")
   (Talk "面向张量计算的领域特定优化: 教程"
         "Domain-Specific Optimization for Tensor Computing: Tutorial"
         "Ponnuswamy (Saday) Sadayappan, University of Utah"
         (P "对影响张量计算性能的软件因素的高层次概览, 以及对处理性能异常的程序变换的综述."))
   (Talk "形状与快速而狂暴的异步"
         "Shapes and Fast and Furious Asynchrony"
         "Vinod Grover, NVIDIA"
         (P "对用于张量代数的并发, 分布式和异构实现的形状分析与验证技术的综述和讨论."))
   (Talk "内存空间的安全管理, 以Flash Attention为例"
         "Safe Management of Memory Spaces, Illustrated on Flash Attention"
         "Adam Paszke, Google DeepMind"
         (P "探索用于在硬件加速器上编排异步计算和内存管理的逃生舱机制. "
            "以多种flash attention变体和JAX/Pallas框架为例进行说明."))
   (Talk "张量代数教程"
         "Tensor Algebra Tutorial"
         "Edward Valeev, Virginia Tech"
         (P "张量作为多元函数及其演算的自然表示, 是基于经典场和量子场的物理模拟的基础. "
            "维度诅咒限制了能够同时耦合的自由度的数目, 而向精确解推进通常都会撞上这个诅咒. "
            "破咒之法是结构, 而真实的数据和算子几乎总是有结构的. 我将综述由此产生的"
            (Q "稀疏性动物园") -- "元素稀疏性和块稀疏性, 秩稀疏性, 以及它们的复合" --
            "并配以定量的例示, 其密度跨越许多个数量级. 有两族结构化表示经常出现: "
            "一是真正的张量网络, 其中受诅咒的张量 (量子态及其性质) 被因子分解 "
            "(例如矩阵乘积态/张量列车, 树张量网络, 矩阵乘积算子, 等等); "
            "二是累积量展开或微扰展开, 其中一个张量网络之和编码了受诅咒的张量相对于一个简单参照的差"
            -- "耦合簇拟设是其典范例子.")
         (P "结构只有在能够用来计算时才有回报, 因而报告的最后一部分转向软件. "
            "张量代数现在是一个基础性的组件, 它必须能够在应用实际得以组合的场所中使用, "
            "并且必须在CPU和加速器上保持可移植和快速" --
            "这些要求与大多数利用稀疏性的补救手段的领域特定本性相冲突. "
            "我将以我的小组的两个工具来说明: TiledArray, 一个分布式内存的块稀疏张量框架, "
            "其中缩并是在指向瓦片的future上异步调度的SUMMA; 以及SeQuant, 一个符号张量代数引擎, "
            "它打通了从算子代数一直到可执行数值计算的闭环. 我将以开放问题作结" --
            "张量的张量的更为丰富的运算基, 可利用结构的自动发现, 以及误差控制."))
   (Talk "门融合就是映射融合"
         "Gate Fusion is Map Fusion"
         "Martin Elsman, University of Copenhagen (与Troels Henriksen的合作工作)"
         (P "大多数高效的态矢量量子模拟框架都是命令式的. 它们的工作方式是让线路中的门依次作用于全局的态矢量, "
            "并且每个门操作都并行地访问和更新态矢量的全部元素 (或者其中很大的子集). "
            "一个特定的门操作所使用的精确的访问和更新模式取决于这个门作用在哪些量子比特上.")
         (P "然而, 态矢量模拟器的命令式实现常常缺乏更为声明式的规约, 这可能会妨碍推理和优化. "
            "例如, 人们常常使用涉及态矢量索引上的位操作的推理来论证正确性, "
            "这使得编译器难以执行高层次的索引优化.")
         (P "在这项工作中, 我们展示了门操作如何可以被理解为索引经过变换的态矢量上的映射. "
            "我们展示了这种途径的正确性, 并在数据并行编程语言Futhark中实现了一个门操作的库. "
            "我们进一步展示了Futhark的融合引擎足够强大, 能够确保相同量子比特上的相继门操作通过映射-映射融合被融合. "
            "此外, 我们展示了使用Futhark的唯一性类型系统可以就地更新态矢量. "
            "我们通过与最先进的态矢量模拟器qsim和QuEST进行比较来评估这种途径."))
   (Talk "内存布局的性能影响: 一种基准测试途径"
         "The Performance Impact of Memory Layouts: A Benchmarking Approach"
         "Ana-Lucia Varbanescu, University of Twente"
         (P "数据布局可以显著地影响应用的性能. 然而, 为给定的应用, 特别是使用复杂数据结构的应用, "
            "选择性能最佳的布局, 对于不同类型的系统和应用而言仍然是一个挑战. "
            "数据布局的性能如何依赖于诸如数据访问模式和机器参数这样的因素, 尚未得到充分的理解.")
         (P "我们系统地研究数据布局的性能影响. 为此, 我们从一个给定的由 (复杂) 数据结构构成的数组开始, "
            "(1) 通过结构拆分和数据成员重排来生成输入数组的所有可能的数据布局, "
            "(2) 生成并执行采用每种布局的内核, (3) 对许多数组尺寸收集性能数据. "
            "通过这种穷尽的测试, 我们经验性地量化了不同布局的影响, 并观察到一些有助于制定数据布局选择指南的模式.")
         (P "为了展示我们的途径, 我们实现了两种基本的数据访问模式 (顺序的和随机的), "
            "并对简单的和复杂的数据结构都进行了全面的基准测试. "
            "我们的结果表明, 当输入足够大时, 数据布局的确对运行时性能有着显著的影响. "
            "我们辨识出布局之间的巨大性能差距 (至多67%) 的若干原因, 并基于这些观察, "
            "提出了(半)自动数据布局重构的经验性指南. 不过, 我们承认, "
            "许多观察到的性能差距还需要额外的调查, 才能确定其性能行为背后的实际原因.")
         (P "本报告基于与Jolly Chen和Axel Naumann一起完成的工作, 发表于ICPE'25和EuroPar'26."))
   (Talk "超越库"
         "Beyond Libraries"
         "Albert Cohen, Google DeepMind"
         (P "主张基于编译器来生产张量代数库, 这些库的接口位于" (Q "瓦片")
            "层次, 而不是终端用户的应用层次. 其动机来自硬件的需要, "
            "而领域特定编译, 基于ML的程序综合以及大规模自动调优的进展使其成为可能."))
   (Talk "衔接高性能计算与经过验证的编译: 研究挑战"
         "Bridging High-Performance Computing and Verified Compilation: Research Challenges"
         "Gabriele Keller, Utrecht University"
         (P "嵌入式领域特定语言Accelerate的故事. Haskell中安全而高效的高性能计算."))
   (Talk "OptiTrust: 工具与挑战"
         "OptiTrust: Tool and Challenges"
         "Thomas Koehler, CNRS"
         (P "张量计算的安全的交互式性能工程: 一种分离逻辑的视角, 带有保持语义和保持证明的变换."))
   (Talk "Einstein遇见Codd: 关系代数透镜下的张量代数"
         "Einstein Meets Codd: Tensor Algebra through the Lens of Relational Algebra"
         "Amir Shaikhha, University of Edinburgh"
         (P "在这场报告中, 我将展示张量处理系统与关系数据库之间的协同. "
            "首先, 我将展示两个社区使用相似的技术解决了融合和代数优化的问题. "
            "我也将展示数据库做得好得多的情形. 然后, 我将展示如何利用处于社区边界上的技术, "
            "以不同程度的正确性更快地解决数据库, 机器学习, 图以及程序分析的问题."))
   (Talk "经由伴随仿射解释的自动微分"
         "Automatic Differentiation via Adjoint Affine Interpretation"
         "Fritz Henglein, DIKU, University of Copenhagen"
         (P "我们展示了自动微分可以通过对程序进行(伴随)仿射解释来完成, 其使用针对常函数, "
            "线性函数和双线性函数, 以及针对它们的顺序复合和并行复合的一般微分规则. "
            "双线性函数包括张量积, Schur积, 点积/内积以及其他双线性算子.")
         (P "线性算子可以由一种组合子式的领域特定语言 (DSL) 表示, "
            "其中使用符号张量积算子来表示张量对于高维线性算子的紧凑表示而言是核心的. "
            "它们支持伴随的高效计算, 而这保留了数据并行性. 伴随仿射解释将以下两件事结合起来: "
            "产生一个函数在某个输入点处的(全)导数, 作为一个线性算子; 以及计算其伴随. "
            "对于标量函数, 这计算的是梯度; 它实现了反向传播.")
         (P "初步的经验结果表明, 与成熟的高层次高性能函数式AD框架, 例如Accelerate+AD, FutharkAD, "
            "JAX/XLA, NablaSD, 带有AD的SaC相比, 直接使用这个DSL (尚?) 不具有竞争力. "
            "我们猜测, 低秩符号张量表示与代数式线性算子优化的结合, "
            "或许可以有益地补充线性算子的高性能矩阵, 张量网络, 稀疏张量和代码 (VJP, JVP) 表示; "
            "更为大胆地猜测, 它对于拟Newton优化算法而言可能是一种有用的技术."))
   (Talk "正确性遇见性能: 从Agda到Futhark"
         "Correctness Meets Performance: From Agda to Futhark"
         "Artjoms Sinkarovs, University of Southampton"
         (P "我们展示了一种用于开发带有强正确性保证的高性能应用的技术. 使用一个定理证明器, "
            "我们导出应用的一个高层次规约, 其包含我们所选择的正确性不变量. 之后, 在同一个定理证明器之中, "
            "我们实现从所规定的应用到我们所选择的高性能语言的提取. "
            "具体来说, 我们使用Agda来规定一个自动微分 (反向模式) 的框架, 其专注于索引安全的张量. "
            "这个框架带有一个张量表达式的优化器, 以及将这些表达式翻译到Futhark的能力. "
            "我们在所提出的框架中规定了一个典范的卷积神经网络, 计算训练阶段所需的导数, "
            "然后展示了所生成的代码在GPU上运行时接近于TensorFlow代码的性能."))
   (Talk "Julia中经由多阶段编程实现非阻塞执行的GraphBLAS"
         "GraphBLAS in Julia with Nonblocking Execution via Multi-stage Programming"
         "Pascal Costanza, 独立研究者"
         (P "GraphBLAS是一集面向图算法的稀疏矩阵运算. 从一开始, GraphBLAS就是为"
            (Q "非阻塞执行") "设计的, 也就是说, 对GraphBLAS方法的调用在方法的参数得到验证后就立即返回, "
            "并定义出一个GraphBLAS运算的DAG. 这使得GraphBLAS的实现可以融合函数, 省去不需要的对象, "
            "利用并行性, 等等. 利用非阻塞执行的GraphBLAS实现是存在的, 但范围有限. "
            "在这场报告中, 我描述我们正在进行的工作, 即在Julia中基于多阶段编程来实现支持激进的非阻塞执行的GraphBLAS. "
            "这项工作受到Oleg Kiselyov等人关于流融合的工作的启发, 并添加了基于预期容器尺寸的算法选择机制, "
            "以及基于方法签名的已编译代码的缓存机制."))
   (Talk (Span "从范畴到HPC代码" -- "一条通往正确性的道路?")
         "From Categories to HPC Code &mdash; a Path for Correctness?"
         "Jose Nuno Oliveira, University of Minho and INESC TEC"
         (P "过去十年来, 我一直对线性代数 (LA) 的一种范畴式途径感兴趣, 其将线性代数提升为计算的一种"
            (Q "通用语") ". 这条研究路线应该包含在前述的范畴之伞下LA与关系代数 (=代数逻辑) 以及函数式编程的"
            (Q "统一") ".")
         (P "我也长期对并行编程感兴趣, 这可以追溯到遥远的1980年代我在Manchester Dataflow Machine小组读博士的时候. "
            "更近一些的WG2.1会议上的讨论使我意识到, 这样一种范畴式途径可能有助于设计"
            (Q "由构造保证正确") "的HPC代码.")
         (P "事实上, 范畴式LA提供了一种类型安全的矩阵处理方式, 其是丰富的, 富有表达力的, 并且是图解式的. "
            "特别地, 双积的概念构造性地刻画了分块LA, 并且推广了向量化, 其方式可以用来表达HPC代码变换. "
            "特别地, 已经实现了一个Haskell库, 以这样一种类型安全的方式处理矩阵.")
         (P "在所提议的这场报告中, 我想要呈现总体的策略, 并描述我的一些硕士生最近的工作, "
            "他们正从逆向工程的视角审视OpenBLAS的例程, 试图将其映射到高层次的以双积组织的LA规约. "
            "这个想法不仅是要核证这样的例程, 而且是要探究可能的, 更为多态 (也更为并行?) 的推广.")
         (P "这项工作仍在进行之中, 并且颇具探索性. 是否可能从这样的高层次规约出发, "
            "由机器生成类型安全的, 由构造保证正确的HPC代码? 是否存在我们尚未意识到的双积, "
            "能够规定新的" (Q "聪明") "的矩阵乘法策略? AI在这方面能有所帮助吗? "
            "{译注: 原文此处AI写作IA, 应为笔误.}"))
   (Talk "没有妨碍的尺寸类型安全"
         "Type Safety for Sizes without Hindrance"
         "Marc Pouzet, Ecole Normale Sup&eacute;rieure"
         (P "许多编程语言提供了定义由某个值参数化的系统的方式, 而这个值最终在编译时是已知的. "
            "一种更简单但常见的情形是这些参数为整数尺寸. 存在着各种各样的例子, "
            "例如, 在同步电路中 (一个" $n "元加法器), 在基于map/fold迭代器的基于数组的计算中 "
            "(此时" $n "是数组的尺寸), 在列车跟踪模型中. 这种参数性可以用各种技术来处理, "
            "例如, 用宏展开, 或者更好的元编程技术. 如何确保对这些尺寸的使用是正确的, 例如, 如果"
            $n "是一个数组的尺寸, 如何确保没有越界访问, 数组的所有元素都有定义, "
            $n "上的静态递归终止?")
         (P "这个问题, 就其一般形式而言, 可以表达为一个依赖类型系统. 在一般情形下, "
            "这可能会要求程序员编写两个类型等价 (也就是说, 两个尺寸表达式相等) 的证明, "
            "或者限制尺寸的表达力以得到可判定的判定算法, 或者接受某些正确的程序会被拒绝. "
            "人们已经提出了若干更为受限但更符合人体工学的解决方案. 例如, Futhark实现了一个ML式的类型系统, "
            "其强制要求转换是显式的. 后备的解决方案是抛出一个异常. "
            "但如果不可能有异常, 就像在Scade这样的实时编程语言中那样, 又该怎么办? "
            "Colaco, Pauget和Pouzet提出了一个ML式的类型系统, 其中尺寸是多元多项式. "
            "类型相等是在模这些多项式的相等性的意义上判定的. 然而, 不等式约束是不可避免的, "
            "仅仅是因为人们不得不检查整数尺寸可以用有限精度算术来表示.")
         (P "在这场报告中, 我将阐述一种替代途径, 以取代使用一般的依赖类型系统和显式地编写证明. "
            "它应用于一个面向实时应用的DSL, 其中所有数据的尺寸都必须静态已知并且静态分配. "
            "其观点是用计算来取代求解: 定型阶段检查类型并构建一个尺寸上的约束, "
            "这个约束被收集到由尺寸参数化的函数的类型之中. 当这个约束是封闭的时候, 就对其求值. "
            "这种途径可以与符号求解器 (例如z3) 的使用结合起来, 以检查尺寸约束是可以满足的. "
            "我将以Nisan和Schocken的书" (Q "computer elements")
            "中的一个简单CPU的同步模型的描述来说明这个系统. "
            "{译注: 原文将Schocken误拼为Shoken; 所指的书应为"
            (I "The Elements of Computing Systems") ".} "
            "它是在2026年的Zelus的新类型系统中实现的."))
   (Talk (Span "状态-时间几何" -- "基础设施与并行处理的一个模型")
         "State Time Geometry &mdash; A Model of Infrastructure and Parallel Processing"
         "Peter Braam"
         (P "状态-时间几何为并行程序在基础设施上的执行提供了一个直觉性的形式模型. "
            "时间显式地出现, 并将模型锚定于物理学之中. 状态-时间图几乎是平凡地易于理解的, "
            "其空间分量可以描述计算机体系结构或者抽象的框架, 例如一个语言运行时, "
            "而时间维度则是我们从执行中熟知的. 熟悉的计算机科学概念" --
            "例如分层, 复合, 抽象, 失败和恢复" -- "获得了精确的意义. "
            "我们将通过在很大程度上重新表述Kubernetes来说明这种推理能力. "
            "数学将我们带得更远: 粗糙路径的随机理论提供了定位影响性能的因果关系的机制. "
            "应用于跨计算基础设施的数据移动的最优传输理论成为了一种一般性的机制, "
            "其给出跨越基础设施, 数据和执行的梯度以改善性能. "
            "我们以SKA射电望远镜数据处理的一种新途径来说明这些初生的概念."))
   (Talk "面向快速而狂暴的编译器的正确数值"
         "Correct Numerics for Fast and Furious Compilers"
         "Albert Cohen, Google DeepMind"
         (P "关于使领域特定编译器感知数值精度的早期想法, 其办法是将数值表达式的经典的前向和后向误差分析"
            "提升到张量代数中间表示的层次."))
   (H2 "讨论总结")
   (P "研讨会的前两天专注于教程式的报告, 同时收集讨论的话题, 并将其组织成主导性的主题和挑战. "
      "然后, 全体成员投票对挑战进行排序. 我们安排了接下来的两天半, "
      "将按投票排出的次序进行的讨论与研究工作的报告交错进行.")
   (H3 "供全体讨论的挑战")
   (H4 "用于正确而狂暴的资源管理的" (Q "生成并验证") "范式 (亦称程序综合)")
   (Ul
    (Li "硬件加速器ISA的形式化 (操作性的或公理性的), 用于翻译验证和程序综合.")
    (Li "如何与硬件架构师互动, 以定义和精化这些形式化.")
    (Li "内存并发模型 (例如TileIR内存模型, PTX, Triton).")
    (Li "硬件拓扑 (内存和线程的层次结构, 并发).")
    (Li "异构异步编程: 用于流水线化的API和构造 (包括MPMD), 以及融合的集合通信.")
    (Li "静态的/基于类型的途径.")
    (Li "将正确的变换和语义与优化搜索分离开来.")
    (Li "考虑还是不考虑数值问题")
    (Li "在哪种张量IR上?")
    (Li "携带证明的途径?")
    (Li "分离逻辑, 例如OptiTrust?")
    (Li "哪种资源管理?")
    (Li "特别地, 使用OptiTrust的分离逻辑或者SAC的IR来表达内存空间管理" --
        "包括异步/双缓冲 (反压)" -- "怎么样?")
    (Li "用例: flash attention的内存空间管理, 包括最新Nvidia GPU上的TMEM, "
        "假设代数重写是已知的 (幺半群式的分治).")
    (Li "效应系统的一个潜在应用? 或者多方会话类型?")
    (Li "采用的问题怎么办 (程序员不想写证明)?"))
   (H4 "快速, 狂暴而又" (Q "数值正确") "的张量计算")
   (Ul
    (Li "定义一集带有高层次规约的基准测试 (数值精度方面见FPBench).")
    (Li "用户界面是什么, 编译器的契约又是什么?")
    (Li "有用的工作流是哪些, 它们在多大程度上依赖于应用?")
    (Li "数值以及数值之外: 确定性的代价 (例如Martin Elsman的关于cuCollection散列表的例子).")
    (Li "浮点仿真 (Ozaki方案, 用于科学计算的bf16/fp8). {译注: 原文此处写作Osaki, 应为笔误.}")
    (Li "更广泛地说, 探索数值正确性与狂暴究竟有多狂暴之间的权衡."))
   (H4 "张量的形状与表示")
   (Ul
    (Li "我们需要一个对不同语言和系统中的形状推断, 广播, 部分求值, JIT编译途径的分类法.")
    (Li "此外, 这些问题应该联系多阶段编程和准引用 (" (Code "`tensor tensor") ") 来考虑.")
    (Li "依赖于硬件的布局, 以及与调度和异步数据移动耦合在一起的不同约定, 又怎么样?")
    (Li "现有的零成本抽象对于稀疏线性代数库而言是否充分/合适, 例如用于就地SparseLU填入元的唯一性类型?")
    (Li "尺寸类型及其实际应用.")
    (Li "现有的布局表达式句法的表达力如何?")
    (Li "讨论reshape意味着什么" -- "例如就地还是非就地" -- "以及它是否应该作为单独一个原语存在.")
    (Li "探索稀疏计算与数据布局, 计算的分解 (索引, 拆分/条带化, 共同迭代), "
        "以及稀疏表示本身之间的紧密耦合; 以及与容器-迭代器模式的关系.")
    (Li "探索参差张量和异构形状的嵌套张量."))
   (H4 "性能工程的生产力与支持")
   (Ul
    (Li "错误: 例子, 类别, 轶事" -- "按应用领域划分, 例如Patrik Jansson的用于张量记号的类型系统.")
    (Li "我们如何能够提高性能工程的生产力? 直觉性的几何可视化有效吗? "
        "我们是否需要HCI (AgentCI?) 专家来共同设计工具?")
    (Li "为了性能/效率" (Em "以及") "性能调试, 我们需要从硬件那里得到什么? 是否存在一个针对它们的协同设计空间?")
    (Li "面向硬件加速器和复杂内存空间/层次结构的竞争检查, 并扩展到多设备/多节点系统.")
    (Li "我们如何能够设计出人 (洞察) 与编译器 (自动化) 之间的有效合作? 另外附带一问, AI的角色又如何?")
    (Li "我们如何能够以低廉的工程代价在所有抽象层次上为优化的想法制作原型?")
    (Li "做所有这些的同时, 还要牢记应用专家和系统构建者的观点; 例如, 以下是来自超大规模云计算业界的检查清单:"
        (Ul
         (Li "峰值性能是不容商量的;")
         (Li "可移植性不是目标;")
         (Li "最大化性能工程师的生产力;")
         (Li "将样板代码自动化" -- "我们不应该止步于汇编, 甚至不应该止步于C++的层次;")
         (Li "永远不要尝试解决困难的优化问题 (收益性和性能建模, 算法复杂度和健壮性), "
             "除非不这样做就完全不可行 (例如寄存器分配);")
         (Li "编译器必须是" (Q "可预测") "的;")
         (Li "数学/计算与调度交织在一起;")
         (Li "编译器的每个决定都必须可以被用户覆盖."))))
   (H4 "超越库: 更深的接口, 可组合的性能")
   (Ul
    (Li "库的构造与编译器的构造之比较.")
    (Li "什么是库? 将语言 (以及DSL, MLIR方言) 视为库, 考虑优化的库 (AnyDSL, MimIR的工作).")
    (Li "用户控制, 自动调优, 优化的库, 综合以及现有软件的可组合性之间有着怎样的相互作用?")
    (Li "调度, 融合语言的设计, 演算, 语义, 以及这些东西的推广 (瓦片层次/BLAS2.5接口, 见Jeremy Siek的工作).")
    (Li "重新点燃对Telescoping Languages和超组合子的投入.")
    (Li "我们能否/应否模糊软件编程与硬件电路综合之间的界线? 将硬件视为物化的代码.")
    (Li "CISC正在复兴: 可索引的寄存器堆与(脉动式)ALU流中的专用寄存器之比较. "
        "可编程性怎么样? 在张量层次上, 算法方面的影响是什么?")
    (Li "就性能和可移植性而言, 是否存在一个对于ML研究者和量子化学家 (以及更多领域) 都同样适用的"
        "共同的形式化, 抽象, 表示? 我们应该以此为目标吗?"))
   (H3 "其他讨论主题")
   (P "在现场讨论期间涌现出许多挑战和主题. 我们没有时间在专门的环节或者焦点小组中逐一妥善地讨论它们. "
      "我们在下面列出其中的一些, 留作对于社区未来工作的鼓励."
      (Ul
       (Li "自动微分 (AD) 与张量代数优化之间的相互作用."
           (Ul
            (Li "用于优化的 (例如内核层次的) 张量代数的反向模式AD是从科学计算的实践中涌现出来的, "
                "包括依赖于以C++或Julia编写的Enzyme框架的项目. 然而, 这样一种途径是否合理, 仍是部分未得到回答的问题, "
                "因为原计算通常被优化为避免写入上的重叠 (冲突), 但并不避免读取上的重叠, "
                "而余切计算则颠倒了读取和写入的角色.")
            (Li "有几位参与者表达了对流式程序的AD的兴趣, 其背景是用于控制自动化或机器学习的反应式编程. "
                "关于这一话题的文献很少, 理论和实践都需要探索.")))
       (Li "代数重写: 是否存在一个合适的数学框架和编译器框架来推广flash attention以及类似的优化?"
           (Ul
            (Li "一种可能的途径是无索引的代数重写, 将其作为一种使优化空间更易于探索的表示.")
            (Li "人们也可以将这个问题刻画为中间计算步骤的记忆化, 并由此推断出优化空间 "
                "(这与70年代的增量计算途径有关).")))
       (Li "更广泛地说, 整个社区有一个共同的痛点, 即如何在张量IR和编译器 (特别是用于AI的) 的巨大空间中找到方向."
           (Ul
            (Li "如何回答诸如" (Q "我的新系统应该派生自什么框架, 数学的还是软件的?") "这样的问题?")
            (Li "不同的IR如何互操作? 它们之间交互的形式语义是什么?")))))
   (H3 "辩论")
   (P (B "定义" (Q "快速而狂暴") ".") " 从研讨会一开始, 大家就普遍同意, 焦点应该放在达到"
      (Q "给定硬件平台的接近顶级的性能") "上. 正确性则是在此之上的一个要求. "
      "从应用的视角来看, 如何确保正确性或许可以被认为是次要的, 但是一旦我们与"
      (Q "接近顶级的性能") "打交道, 对于强正确性保证的需要就是至高无上的.")
   (P (B "定义" (Q "正确") ".") " 在整个研讨会期间, 出现并讨论了正确性的多种形式化. "
      "但是, 除了下面讨论的数值问题之外, 大家对于正确性指的是什么大体上是一致的.")
   (P (B "定义" (Q "数值正确") ".") " 这仍然是一个敏感的话题. 参与者们同意, 这个问题在应用一侧 "
      "(特别是科学或机器学习) 牵涉到其他领域. 但是, 对于需要什么才能将数值正确性自动化" --
      "不论是通过构造/设计, 通过机械化的证明, 还是借助于形式验证" --
      "几乎没有具体的进展. 这个问题 (数值正确性与自动化相结合) 或许应该作为一个独立的专题研讨会来研究.")
   (P (B "定义" (Q "库") ".") " 补充通常的应用层次的" (Q "瓦片层次")
      "接口的概念, 被性能工程师和编译器专家一致认为是重要的. 如何实现这一点, "
      "其应该采取何种层次的自动化和特化, 以及如何部署带有瓦片层次接口的扩展库, 仍然是开放的问题.")
   (P (B "定义" (Q "单一源码") ".") " 在经典的设计和编译流程中, 这个概念是良定义的. "
      "但是, 如果自动调优和反馈导向优化也加入进来呢? 这个问题引出了开放的可复现性问题和正确性问题.")
   (P (B "资源管理.") " 内存空间的高效管理问题是重要的. 并发和异步通信/计算是一个特别敏感的争用点, "
      "性能和正确性在此相互作用. 针对flash attention的内核编程是这样的问题的一个非常具有代表性的重要来源.")
   (P (B "智能体AI.") " 我们也讨论了编程语言抽象对于智能体AI的影响, 以及反过来的影响. "
      "还更广泛地讨论了生成式AI和智能体AI如何影响软件工程和性能工程. "
      "参与者的主要兴趣在于用于张量计算的DSL, 但这个问题当然要广泛得多.")
   (H2 "研究方向")
   (P "前一章包含了对于每个主要挑战的一些有前景的途径和开放问题的总结.")
   (P "研讨会的参与者同意在三个联合的研究方向上进行合作:"
      (Ol
       (Li "进行实验, 以比较不同途径的表达力, 性能, 正确性保证和局限, 以及它们的采用情况; "
           "重点放在稀疏和稠密矩阵乘法以及注意力内核这一族上;")
       (Li "探索用于高阶张量表达式的性能工程的统一软件框架的可行性, "
           "利用TiledArray和TAPP的经验, 并考虑不同类别的硬件;")
       (Li "内核库的瓦片层次接口, 包括应用驱动的特化和综合.")))
   (H2 "推荐阅读")
   (H3 "多面体编译")
   (Ul
    (Li "C&eacute;dric Bastoul, Contributions to High-Level Program Optimization (特许任教资格论文, 2012) "
        (Url "https://icps.u-strasbg.fr/people/bastoul/public_html/research/papers/Bastoul_HDR.pdf"))
    (Li "Sven Verdoolaege, Presburger Formulas and Polyhedral Compilation (教程, 2021) "
        (Url "https://libisl.sourceforge.io/tutorial.pdf"))
    (Li "Sven Verdoolaege, Polyhedral Compilation and the Integer Set Library "
        "(Trends in Arithmetic Theories, 2022) "
        (Url "http://www.cs.ox.ac.uk/people/christoph.haase/home/trends-in-arithmetic-theories/pdf/verdoolaege-trends-22.pdf")))
   (H3 "用于超优化的ML")
   (Ul
    (Li "Adapting AlphaEvolve to Optimize Fully Homomorphic Encryption on TPUs "
        (Url "https://arxiv.org/pdf/2605.14718")))
   (H3 "机械证明为正确的HPC/ML")
   (Ul
    (Li "Correctness Meets Performance: From Agda to Futhark "
        (Url "https://dl.acm.org/doi/10.1145/3747524"))
    (Li "OptiTrust的介绍: " (Url "https://github.com/charguer/optitrust") " "
        (Url "https://www.chargueraud.org/softs/optitrust")))
   (H3 "数值正确性的自动分析")
   (Ul
    (Li "Daisy " (Url "https://malyzajko.github.io/papers/tacas18_daisy_toolpaper.pdf"))
    (Li "Automated backward error analysis "
        (Url "https://dl.acm.org/doi/10.1145/2814270.2814317")))
   (H3 "人工智能")
   (Ul
    (Li "Brian Cantwell Smith, " (Q "The Promise Of Artificial Intelligence: Reckoning and Judgment")
        ", MIT Press, 2019 "
        (Url "https://mitpress.mit.edu/9780262043045/the-promise-of-artificial-intelligence/")))
   (H2 "参考文献")
   (Ul
    #:attr* '((style "list-style: none"))
    (Bib 1 "John M. Browne. Grassmann Algebra: Exploring applications of extended vector algebra with mathematica. "
         (Url "https://web.archive.org/web/20090219180241/http://grassmannalgebra.info/grassmannalgebra/book/index.htm")
         ", 2007.")
    (Bib 2 "Troels Henriksen, Niels G. W. Serup, Martin Elsman, Fritz Henglein, and Cosmin E. Oancea. "
         "Futhark: purely functional gpu-programming with nested parallelism and in-place array updates. "
         "In Albert Cohen and Martin T. Vechev, editors, "
         (I "Proceedings of the 38th ACM SIGPLAN Conference on Programming Language Design and Implementation, PLDI 2017, Barcelona, Spain, June 18-23, 2017")
         ", pages 556&ndash;571. ACM, 2017.")
    (Bib 3 "Hugo Daniel Macedo and Jos&eacute; Nuno Oliveira. Typing linear algebra: A biproduct-oriented approach. "
         (I "Sci. Comput. Program.") ", 78(11):2160&ndash;2191, 2013.")
    (Bib 4 "Multi-level IR compiler framework. " (Url "https://mlir.llvm.org/") ".")
    (Bib 5 "Sven-Bodo Scholz. Why rank-polymorphism matters. In Thomas Noll and Ira Justus Fesefeldt, editors, "
         (I "KPS 2023: 22. Kolloquium Programmiersprachen und Grundlagen der Programmierung")
         ", volume AIB-2023-03 of " (I "Aachener Informatik-Berichte") ", 2023. "
         (Url "https://doi.org/10.18154/RWTH-2023-10034") ".")
    (Bib 6 "Sven-Bodo Scholz and Artjoms Sinkarovs. Tensor comprehensions in SaC. "
         "In Jurri&euml;n Stutterheim and Wei-Ngan Chin, editors, "
         (I "IFL '19: Implementation and Application of Functional Languages, Singapore, September 25-27, 2019")
         ", pages 15:1&ndash;15:13. ACM, 2019."))
   ))
