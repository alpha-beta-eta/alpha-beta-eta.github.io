#lang racket
(provide reversegc.html)
(require SMathML)
(define-syntax-rule (define-code* (id str) ...)
  (begin
    (define id (Code str))
    ...))
(define-code*
  (:x "x")
  (:y "y")
  (:z "z")
  (:x:y "x:y")
  (:COPY "COPY")
  (:EQUAL "EQUAL")
  (:CAR "CAR")
  (:CDR "CDR")
  (:let "let")
  (:EVAL "EVAL")
  (:APPLY "APPLY")
  (:wind-unwind "wind-unwind"))
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
(define (Baker page key)
  (Href (string-append "https://www.plover.com/~mjd/misc/hbaker-archive/" page ".html")
        (string-append "[" key "]")))
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define (Row . x*)
  (apply Tr (map Td x*)))
(define (Bold str)
  (Mi str #:attr* '((mathvariant "bold"))))
(define $S:comb (Bold "S"))
(define $K:comb (Bold "K"))
(define $Y:comb (Bold "Y"))
(define $log (Mi "log"))
(define $logn (ap $log $n))
(define $nlogn (&i* $n $logn))
(define $x_i+1 (_ $x (&+ $i $1)))
(define $256 (Mn "256"))
(define $N/256 (&/ $N $256))
(define (Deg str)
  (: (Mn str) (Mo "&deg;")))
(define reversegc.html
  (TnTmPrelude
   #:title "命运的NREVERSAL: 垃圾回收的热力学"
   #:css "styles.css"
   (H1. "命运的NREVERSAL: 垃圾回收的热力学")
   (P "Henry G. Baker (Nimble Computer Corp.). 原文标题为"
      (Q "NREVERSAL of Fortune -- The Thermodynamics of Garbage Collection")
      " {原注: 向Alan Dershowitz致歉.} "
      "{译注: Dershowitz著有" (I "Reversal of Fortune") " (命运的逆转), "
      "而" (Code "NREVERSE") "是Lisp中原地反转列表的函数.} "
      "本文的一个早期版本见于" (I "Memory Management, Proc. IWMM'92")
      ", Y. Bekkers, J. Cohen (Eds.), Springer-Verlag LNCS 637, 1992. 译自"
      (Href "https://www.plover.com/~mjd/misc/hbaker-archive/ReverseGC.html"
            "Henry Baker文档库中的网页版") ".")
   (H2 "翻译术语对照")
   (CTable
    (Row "英文" "中文")
    (Row "reversible / injective" "可逆的 / 单射的")
    (Row "undo" "撤销")
    (Row "conservative / conservative logic" "守恒的 / 守恒逻辑")
    (Row "dissipate / dissipative" "耗散 / 耗散的")
    (Row "mutator / collector" "修改器 / 回收器")
    (Row "mutation (garbage collection)" "修改")
    (Row "free-list" "空闲列表")
    (Row "generational garbage collection" "分代垃圾回收")
    (Row "reference counting / unity reference count" "引用计数 / 为一的引用计数")
    (Row "linearity" "线性性")
    (Row "pointer automaton" "指针自动机")
    (Row "exchange / swap" "交换")
    (Row "to stick" "卡住")
    (Row "trail" "尾迹")
    (Row "destructuring" "解构")
    (Row "shallow binding / re-rooting" "浅绑定 / 换根")
    (Row "write-once" "一次写入")
    (Row "time warp" "时间扭曲")
    (Row "subjunctive computing" "虚拟式计算")
    (Row "phase space / reservoir" "相空间 / 热库")
    (Row "fan-in / fan-out" "扇入 / 扇出")
    (Row "crab canon / retrograde" "蟹行卡农 / 逆行的"))
   (H2 "摘要")
   (P (Em "逆转") "一个计算的需要出现于许多场合" --
      "调试, 编辑器撤销, 乐观并发的撤销, 推测性计算的撤销, 踪迹调度, 异常处理的撤销, 数据库恢复, "
      "乐观的离散事件模拟, 虚拟式计算, 等等. " (Em "分析")
      "一个逆转了的计算的需要则出现于静态分析的场合" --
      "活跃性分析, 严格性分析, 类型推断, 等等. 将计算恢复到先前状态的传统手段涉及检查点; "
      "检查点既需要时间来复制, 也需要空间来存储所复制的材料. "
      "传统的逆向抽象解释产生的信息相对贫乏, 因为它没有能力猜测被赋值的变量先前的值.")
   (P "我们提出一种抽象计算机模型和一种编程语言" -- "Psi-Lisp" --
      "其原始操作是单射的, 因而是可逆的, 于是允许任意的撤销而没有检查点的开销. "
      "这样的计算机可以由可逆的守恒逻辑电路构建, 并且有一个意外之喜, "
      "即其耗散的热量远少于传统的Boole AND/OR/NOT电路. "
      "函数式语言在所有时间里只有一个" (Q "状态") ", 与之不同, Psi-Lisp在每个时刻都有一个" (Q "状态")
      ", 它具有唯一的前驱状态和后继状态.")
   (P "即便目标是传统的计算机, 编译到可逆的伪代码也可能是有益的. "
      "某些优化, 例如原地更新和编译时垃圾回收, 或许可以更容易地执行, "
      "因为得出所需的信息不必经过大多数不可逆模型所要求的困难而耗时的迭代式抽象解释.")
   (P "在一台可逆机器中, 用于循环利用存储的垃圾回收总可以由一个逆转了的(子)计算来执行. "
      "尽管这一" (Q "回收即逆转的修改") "的洞察在用于整个计算时并不减少空间需求, "
      "但是当用于在更细的尺度上循环利用时, 它的确会节省空间. "
      "这一洞察也解释了为什么下推栈无论对于识别回文还是对于管理存储都具有根本的重要性.")
   (P "可逆计算机与" (Em "Prolog") ", " (Em "线性逻辑") "以及" (Em "化学抽象机") "有关.")
   (H2. "引论")
   (Blockquote
    (P (B "后面的人高喊" (Q "前进!") (Br)
          "前面的人高喊" (Q "后退!")) (Br)
       "T.B. Macaulay, " (I "Lays of Ancient Rome -- Horatius") " (1842)"))
   (P "计算机科学中正酝酿着一场物理学革命, 因为传统上使用的许多抽象模型都没能为并行和分布式计算提供深刻的洞察. "
      "离散时间的串行自动机不能忠实地建模一个通信比计算更昂贵的相对论性世界. "
      "一切现代计算机中都有的标准Boole AND/OR/NOT逻辑产生的热量太多, 无法用于高性能的3D逻辑电路. "
      "事实证明, 并行命令式程序的调试是一场噩梦. 基于格的编译时分析已达到其极限, 然而" (Q "别名/共享")
      ", " (Q "严格性/惰性") "和" (Q "资源估计") "中的重大问题依然存在.")
   (P "另一方面, 物理学家却常规地解决关于物理系统的深刻问题" --
      "例如, 他们能够头头是道地谈论150亿年前发生的事件. "
      "计算机科学家反驳说, 计算机程序比物理系统更加复杂. "
      "如果真是这样, 那么计算机科学家应当感到难堪, 因为计算机和计算机软件是" (Q "文化") "对象" --
      "它们纯粹是人的想象力的产物, 而且人改变主意有多快, 它们就可以改变得有多快. "
      "难道上帝是比人更好的黑客吗? "
      "{原注: 例如, 十诫中没有一条与von Neumann机有关, "
      "摩西也没有提到自己在获得诫命的那座山上见过von Neumann.}")
   (P "迄今为止, 计算一直基于" (Em "书写") "的隐喻, 或者是" (Em "黑板") "隐喻" --
      "例如von Neumann模型" -- "或者是" (Em "纸笔") "隐喻" --
      "例如函数式/逻辑式模型, 而不是物理学的" (Em "力学") "隐喻. "
      "书写隐喻的使用颇为奇怪, 因为计算中有很大一部分都致力于物理系统的模拟!")
   (P "使得书写隐喻如此有吸引力的性质是, 与" (Em "写") "相比, " (Em "读") "的代价非常小; "
      "某个东西可以被读许多次而不发生改变, 并且这个性质可以用来" (Em "广播")
      "信息, 以便在若干不同的时间或地点廉价地重用. "
      "这个性质允许人们以Heisenberg原理所不允许的不露痕迹的方式来对物理模拟进行观测.")
   (P "力学系统没有廉价复制的优势, 因为力学对象在一个时刻只能处于一个地点" -- "它们是守恒的. "
      "尽管信息可以被记录在力学对象的某种排列之中, 而且这种排列可以被复制为类似对象的类似排列, "
      "但是这种复制的开销是可以计算的, 并且可能相当大. "
      "因此, 对于通用计算而言, 与书写隐喻相比, 力学隐喻似乎处于毫无希望的劣势.")
   (P "然而, 我们享受廉价复制的好处已经太久, 以至于难以察觉它的代价. "
      "其最明显的缺点是, 软件公司很难收到自己软件的钱" --
      "这是个相当大的烦恼, 但还没有重要到会戏剧性地改变计算的未来. "
      "不过, 非法克隆展示了廉价复制的一个主要问题" --
      "这些副本之中哪一个是" (Q "真正") "的那个, 而多个副本又如何能够保持一致? "
      (Q "面向对象计算") "是当前软件的一个主要潮流, 其核心是对于" (Em "对象同一性")
      "的假定, 即一个软件对象能够具有一个使其与其他对象区分开来的身份. "
      "用物理的话来说, 一个对象的身份必须是" (Em "守恒")
      "的, 这意味着它有一个特定的位置, 不同于其他对象的位置. 根据Alan Kay [Kay77], "
      "面向对象编程始于用于(物理)模拟的" (Em "Simula") "语言, 这并非偶然.")
   (P "编写软件模拟的一个主要问题在于确保模拟忠实于" (Q "真实") "系统" --
      "即软件模型是否遵守与" (Q "真实") "系统相同的守恒律. "
      "如果真实系统是一个物理系统, 那么守恒律就是物理定律" --
      "例如质量守恒, 能量守恒, 等等; 而如果真实系统是一个经济系统, 那么守恒律就是经济学定律" --
      "例如货币守恒. 现代软件系统的复杂性有很大一部分可以追溯到这些要求" --
      "例如文件备份与恢复, 事务模型, 类型系统 (包括那些针对物理单位的类型系统), 等等. "
      "例如, 如果有人从一个实体的文件柜中实际取走一份实体的文件, 那么它就不再处于文件柜中, "
      "于是不存在冲突的可能. 另一方面, 读取一个" (Em "软件") "文件" (Em "并不")
      "会取走这个文件, 所以我们必须付出额外的努力来避免与写者和其他读者发生冲突. "
      "简而言之, 我们必须使用大量的计算" (Q "机械") "来模拟一个天生守恒的" (Q "力学") "系统.")
   (P "当前的计算机" (Em "语言") "基于来自三种模型的想法" --
      "von Neumann的随机访问存储器, Church的" $lambda "演算, 以及Boole逻辑网络. "
      "von Neumann RAM的串行本性体现于条件, goto和赋值; "
      "这一模型受到了函数式/应用式/逻辑式语言的倡导者的攻击, 这些语言大致基于一次写入的策略, "
      "这种策略允许更多的并行执行, 同时又保持Church-Rosser确定性. "
      "函数式/逻辑式社区和RAM社区都可以声称Boole电路归自己所有, 这取决于电路是纯组合的还是具有反馈. "
      "然而, 所有这些模型都假定 1) 信息的" (Em "复制") "是免费的; 并且 2) 信息的" (Em "销毁")
      "是免费的. {原注: 在函数式系统中, " (Q "垃圾回收器") "可以擦除" (Q "一次写入")
      "的存储而不产生矛盾, 因为这些存储在此之前已经变得不可访问.} "
      "RAM在两次写之间多次读取一个单元, 知道其值总会是上一次写入的值; "
      $S:comb "组合子兴高采烈地复制; 而Boole电路模型可能允许无限的扇出. "
      "RAM的写抹去了存储先前的内容; " $K:comb "组合子明知故犯地杀戮; 而Boole AND和OR都不可逆.")
   (P "物理电路从来没有达到这些理想. 物理存储 (磁芯, DRAM) 必须刷新, "
      "扇出是有限的, 而且产生了太多的热量. "
      "然而, 组成真实计算机的物理系统并没有这些问题. 所有微观物理过程天生都是" (Em "守恒的")
      ", 这意味着除了使质量, 能量, 动量等守恒之外, 它们也" (Em "使信息守恒") ". "
      "力学的基本定理陈述说" (Q "相空间是不可压缩的") " [Penrose89], "
      "这意味着两个分离的" (Q "状态") "不能汇聚, 单独一个状态也不能发散. "
      "当然, 相空间中起初" (Q "接近") "的分离的点可能会变得广泛分散; 这种行为被称为"
      (Em "混沌的") ", 尽管混沌的力学系统仍然使信息守恒. "
      "正是这个定理产生了对于Carnot热机的限制, 因为Carnot热机为了产生" (Em "功")
      ", 必须以某种方式使用低温热库中较少的能量来" (Em "概括") "描述高温热库中的随机性的信息. "
      "必须排放到低温热库中的不是多余的热" (Em "能") ", 而是多余的" (Em "信息") "! "
      "既然编码这种信息的可靠性与温度成反比, 那么只有当排放温度较低时, 才能用较少的能量来编码这种信息. "
      "{原注: 黑洞似乎会" (Q "吃掉") "信息; 或许黑洞是宇宙生物圈的" (Q "散热风扇") ".}")
   (P "电气工程师花费大量的时间用可逆的物理过程来建模传统的非守恒的二态Boole逻辑, "
      "而这些物理过程极不合作. 因此, 人们必须切换成百上千个电子, 放弃成百上千个"
      (Q (&i* $k $T)) ", 才能确保单独一个比特被可靠地传输. "
      "如果我们想要利用这些器件来计算守恒的计算, 那么我们又必须花费成百上千个器件来可靠地模拟守恒性. "
      "换言之, 我们白白放弃了" (^ (Mn "10") $6) "至" (^ (Mn "10") $9) "倍的时间和/或能量耗散! "
      "然而, 函数式/逻辑式编程, 数据库编程以及许多其他计算 (例如FFT) 要么本就是守恒的, "
      "要么可以很容易地重新组织为守恒的! 例如, 生物信息处理耗散的热量/信息就要少得多. "
      "用于复制DNA和转录RNA的过程大部分是守恒的, 否则的话, "
      "鸡胚胎中细胞有丝分裂期间耗散的热量会产生一颗煮熟的鸡蛋!")
   (P "如果热耗散是传统计算机模型的唯一问题, 那么乘法器和缓存等单个功能单元底层的硬件电路"
      "就可以使用守恒逻辑来重新实现, 从而消除80&ndash;90%的废热. "
      "这样我们就不需要改变程序员或编译器所看到的抽象; "
      "毕竟, 计算机工程师已经向程序员隐瞒物理真相50多年了.")
   (P "然而, 传统计算机模型最捉襟见肘的地方实际上是在计算机使用的" (Em "最高")
      "层次. 人们发现, 很难确保一个会计系统" (Q "使货币守恒") ", 或者确保一个排序程序"
      (Q "使记录守恒") ", 或者确保一个文件系统" (Q "保持信息") ". "
      "很难编写出一个编译器, 使其面对任意的控制结构仍能优化寄存器的使用; "
      "也很难让并行进程在乐观并发控制期间自动" (Q "退避") ". "
      "静态分析没能常规地产生重要的信息, 例如" (Q "逃逸分析") ", " (Q "严格性分析") "和"
      (Q "别名/共享分析") "所需要的信息. "
      "例如, Milner的优雅的类型推断算法常规地用于静态地给ML程序装饰以类型信息, "
      "这对于部分正确性来说是有用的, 但是与动态类型系统相比, 类型信息至多带来一个数量级的性能提升. "
      "Milner的算法也可以用来产生更深层的结构共享信息 " (Baker "Share-Unify" "Baker90UC")
      ", 但是我们猜想这种用法将会引出该算法潜在的指数行为. "
      "简而言之, 只有当静态分析技术的计算复杂度是毫无希望的指数级时, 它们才能产生有趣的信息.")
   (P "出于这些考虑, 我们提倡使用具有更多结构的计算模型, 其结构更多是因为它们遵守更多的定律和限制. "
      "强类型系统和函数式系统以自己的方式施加限制; 我们提倡的则是天生使信息守恒的限制" --
      "即复制是昂贵的, 而信息的销毁是不可能的. 既然信息是守恒的, 这些程序就是" (Em "可逆的")
      "; 可逆性成为了与Church-Rosser定理所保证的确定性同等重要的性质. "
      "因为对于大块的计算来说, 判定可逆性一般是不可解的, "
      "所以我们转而通过由可逆地组合起来的可逆原语构造计算来保证可逆性.")
   (P "尽管许多计算显然是可逆的" -- "例如FFT" -- "但是怀疑者或许想知道这有多常见. "
      "例如, 一个排序算法在排序" $n "个记录的过程中显然丢弃了至少" $nlogn
      "比特的信息. 然而, 如果给输入记录赋予" (Q "序列号")
      ", 那么通过对序列号重新排序就可以找回原来的顺序. "
      "既然将序列号拼接到输入记录上是守恒的, 我们就发现, 妨碍可逆性的是排序结束时对这些序列号的"
      (Em "擦除") ", 而不是排序操作本身. Newton迭代平方根算法"
      (MB (&= $x_i+1 (~ (&+ $x_i (~ $N $x_i)) $2)))
      "例示了一大类输出似乎独立于输入的计算, 因为Newton迭代产生的平方根独立于初始的近似值. 尽管如此, "
      "如果在无限精度的有理数上将这个算法运行固定次数的迭代, 并且" (&>= $x_0 (Msqrt $N))
      ", 那么它是" (Em "可逆的") "! {原注: 奇怪的是, 逆转Newton平方根迭代本身就需要取平方根. "
      "然而, 如果初始的正向近似值是有理数, 那么这些平方根的输入将总是" (Em "有理完全平方数")
      ". 如果选取初始近似值使得" (&- (_^ $x $0 $2) $N) (Em "不") "是完全平方数, "
      "那么逆转过程可以将这个性质用作其停止准则, 于是即使没有固定迭代次数的要求, 这个算法也会变得可逆.} "
      "Newton迭代本质上是将初始条件编码到越来越低阶的比特之中, 直到这些比特变得无关紧要. "
      "正是通过舍入和/或截断对这些低阶比特的" (Em "擦除") "耗散了可逆性所需要的信息. "
      "在某种意义上, Newton迭代之所以收敛, 只是因为Newton迭代的逆产生混沌.")
   (P "许多算术运算, 例如递增和取负, 都是可逆的. "
      "然而, 乘法却带来了将一个数乘以零从而失去关于这个数的所有信息的可能性. 在这种情况下, 我们必须有一个"
      (Q "乘以零") "的异常, 类似于" (Q "除以零") ". 尽管乘法在数学上是交换的, "
      "我们只需要检查一个参数是否为零, 因为这样一来, 在乘积为零的情况下我们就会知道另一个参数是零.")
   (P (Em "时间扭曲") " [Jefferson85] 是第一个用于逆转任意分布式计算的一般方案. "
      "然而, 时间扭曲所基于的原始的消息传递演员是传统的状态机; "
      "因此, 只有当它们保存了先前状态的副本时, 它们才能被" (Q "回滚") ". "
      "另一方面, 如果这些原始演员本身都是可逆的, 那么就可以从这个优雅的方案中去除大部分杂乱的东西.")
   (P "研究垃圾回收的人与研究用于非确定性搜索, 调试, 备份/恢复以及并发控制等目的的" (Q "撤销")
      "计算的人有相当大的重叠, 这并非偶然. 然而, 以前所采取的方法是利用垃圾回收来帮助管理用于"
      (Q "撤销") "的数据结构. 我们的方法恰恰相反" -- (U "我们提议使用" (Q "撤销") "来执行垃圾回收")
      ". 换言之, 可逆性的概念太过重要, 不能只留给垃圾回收和存储管理. "
      "通过撤销进行的垃圾回收比传统的垃圾回收更加强大, 因为它甚至可以用于演员系统, "
      "而那里的垃圾可能相当活跃, 因而难以捕捉 " (Baker "Futures" "Baker77") ".")
   (H2. "垃圾回收")
   (P "垃圾回收是研究者们最喜爱的主题之一; 就这一主题发表的论文数量接近1,000篇. "
      "然而, 符号处理系统中" (Q "垃圾回收") "的必要性从一开始就困扰着研究者. "
      "人工智能 (AI) 应用所要求的符号计算会产生必须加以循环利用的" (Q "垃圾")
      ", 这长久以来都是一个基本假定; AI应用倾向于" (Q "假设并测试")
      ", 所以当测试不成功时, 假设期间创建的结构必须以某种方式得到循环利用.")
   (P "尽管表面上颇受欢迎, 垃圾回收从来就不是计算机科学中独立的子领域, "
      "因为它总是被看作编程语言实现中的一种保持语义的" (Em "透明优化")
      ". 既然它根据定义对于程序员是" (Q "不可见") "的, 这个主题本身就继续被" (Q "扫到地毯下面")
      ". 不幸的是, 这块地毯下面已经鼓起了一个巨大的土堆, "
      "因为我们不能在理论的基础上刻画各种垃圾回收算法的代价和收益, 而是必须依赖于相对粗糙和"
      (Em "特设的") "测量. 例如, 我们没有任何理论模型能够告诉我们" (Q "分代")
      "垃圾回收天生就比非分代垃圾回收更好, 尽管若干测量似乎证实了这一点.")
   (P "一个计算对象是不是" (Q "垃圾") "取决于人的观点. 从计算本身" -- "即" (Q "修改器")
      " (mutator)" -- "的观点来看, 一个垃圾对象变得不可访问, 不能影响计算未来的进程. 然而, 从系统" --
      (Q "修改器") "加上" (Q "回收器") " (collector)" --
      "的观点来看, 这个对象仍然是可访问的, 并将由回收器回收.")
   (P "既然是修改器" (Q "丢失") "对象, 而回收器" (Q "找到")
      "它们, 我们就有了对于修改器/回收器交互的另一种刻画. 我们说" (Q "丢失一个对象")
      "是什么意思呢? 显然, 这个对象并没有完全丢失, 因为回收器可以找到它; 然而, 修改器已经"
      (Q "失去了它的踪迹") ". 更准确地说, 修改器销毁了自己关于对象位置的" (Em "信息")
      ", 而" (Em "重新生成") "这种信息则是回收器的事. 直觉上, 修改器是一种" (Q "随机化")
      "的影响, 而回收器是一种" (Q "有序化") "的影响. "
      "颇为有趣的是, 修改器和回收器必须要么都是耗散的, 要么都是守恒的; "
      "不能一个是耗散的而另一个仍是守恒的. 如果回收器是守恒的而修改器是非守恒的, "
      "那么回收器必须在某处耗散掉它所计算出来的关于哪些对象是垃圾的信息, "
      "因为它创建了一个具有零熵/信息的空闲列表. 类似地, 如果修改器是守恒的, "
      "那么它就不会产生垃圾, 而回收器平凡地是守恒的.")
   (P "分代垃圾回收器的效率来源于它能够在修改器耗散信息之前就回收存储. "
      "它之所以能够做到这一点, 是因为它可以将容易回收的垃圾局部化到地址空间的一小部分. "
      "如果最新的一代占全部单元的1/256, 并且其中有一半的单元是垃圾, 那么这一代的" (Em "温度")
      "就是单元的数目除以信息的量"
      (MB (&~ (~ $N/256 $N/256) (Deg "1")) ".")
      "分代回收器将有约" (Deg "1") "的输入" (Q "温度") "和约" (Deg "0.5") "的排放" (Q "温度")
      ". 回收同样多垃圾的非分代回收器则会有"
      (MB (&~ (~ $N (&i* (Mn "0.0204") $N)) (Deg "49")))
      "的输入" (Q "温度") ", 而排放" (Q "温度") "是它的511/512. "
      "因此, 分代回收器会以2:1的温度比运行, 而非分代回收器会以1.002:1的温度比运行. 既然一个"
      (Q "Carnot") "GC的效率正比于输入温度与排放温度之比, 就很容易看出为什么分代GC更加高效. "
      "(当然, 没有哪个合理的系统会以如此之小的温差来运行一个非分代的回收器.) "
      "因此, 分代回收器的有效性依赖于回收比完全GC更高比例的单元" -- "即一个" (Q "垂死")
      "的单元在统计上更有可能是年轻的而非年老的. 如果这不成立, 那么分代GC将不会有效.")
   (H2. "引用计数与函数式编程")
   (P $lambda "演算和组合子的实现可以使用引用计数来回收" (Q "垃圾") ", 因为这些模型不需要有向环. "
      "不过, 许多实现的确使用了有向环, 以便" (Q "高效") "地实现用于表达递归的" $Y:comb
      "组合子. 然而, 即使有了这些" $Y:comb "组合子的环, 引用计数仍然可以用来回收垃圾, 因为" $Y:comb
      "的环是结构良好的 [Peyton-Jones87].")
   (P "函数式语言不能" (Q "覆写") "一个存储位置, 因为赋值是被禁止的. "
      "这一性质被称为函数式语言的" (Q "一次写入") "性质, 并且" (Q "逻辑式语言") "也具有这一性质" --
      "例如Prolog. 既然存储永远不会被覆写, 计算的整个历史就被捕获了, "
      "于是看起来我们非常接近Charles Bennett最初的热力学上高效的Turing机 [Bennett73], "
      "那台机器在一条单独的纸带上记录自己的所有动作. "
      "然而, 标准的函数式语言实现并不保留关于选取了哪些分支的信息.")
   (P "有趣的是, 函数式语言实现依赖于垃圾回收来实现所有需要" (Q "副作用") "的优化. "
      "例如, MLNJ [Appel90] 在由垃圾回收管理的堆上进行帧分配, 于是所有通常由" (Q "栈分配")
      "循环利用的垃圾都由垃圾回收器来处理. 此外, 使用浅绑定来实现函数式数组 "
      (Baker "ShallowArrays" "Baker91SB") " 使得垃圾回收器能够执行原地" (Q "赋值")
      ", 而这通常是在命令式语言实现中才能期待的.")
   (P "既然函数式编程是个" (Q "好东西")
      ", 而且对于这些语言来说引用计数是充分的, 似乎就没有更多可说的了. 然而, 越来越多的证据开始表明, "
      "作为" (Em "代换") "和" (Em "复制") "的纯粹模型的" $lambda
      "演算和组合子, 对于最高性能的并行计算机来说可能并不是最好的模型. 尽管这其中的一个原因是, "
      "对于物理计算机而言" (Em "复制") "可能是非常昂贵的操作, 但是当前人们对于执行较少复制的模型" --
      "例如" (Q "线性逻辑") -- "感兴趣的主要原因却是, "
      "一个以不受限制的方式进行复制的系统也会失去事物的踪迹, 从而需要一个垃圾回收器.")
   (H2. "守恒自动机与可逆计算")
   (P "许多研究者一直在从物理的视角研究计算的终极极限, 以便指导工程师设计高性能的计算机. "
      "特别地, 这些研究者着手解决这些计算机的一个主要问题" -- "热量的产生. "
      "随着计算机变得更快更小, 散热变成了一个非常困难的问题. "
      "例如, 对于一块芯片上有源器件数目的限制之一, "
      "就是芯片封装是否能够足够快地散去热量, 以防芯片自焚.")
   (P "长久以来人们都猜想热量是计算的一种必不可少的副产品, "
      "但是Bennett通过展示一台热力学上可逆的计算机彻底摧毁了这个猜想 [Bennett73]. "
      "因为它在热力学上是可逆的, 所以计算的某一部分期间释放的任何多余能量都会在计算的另一部分期间被重新吸收, "
      "从而整个计算在能量和熵上都是中性的. Bennett的结果表明, 计算就其本身而言并不产生废热, "
      "但是对于信息的任何" (Em "擦除") "都必然产生废热.")
   (P "Fredkin和他的合作者 [Toffoli80] [Margolus88] 正在精化Bennett的工作, "
      "以给出可以用于热力学上高效的逻辑芯片的可逆逻辑模型. 他们展示了使用" (Em "守恒逻辑")
      "进行逻辑设计的技术, 这种逻辑通过保持可逆来使熵守恒. 他们继而给出了类似于物理学的守恒原理, 以及"
      (Em "能量") ", " (Em "熵") "和" (Em "温度") "的逻辑类似物.")
   (P "他们使用可逆逻辑对传统的AND/OR/NOT Boole逻辑电路进行的模拟引起了我们的兴趣. "
      "在这种模拟中, 每个传统的门都被映射为可逆逻辑门的一个配置, 但是除了被模拟的输出之外, 这些门还有若干"
      (Q "垃圾") "输出. Bennett使得这种仿真可逆的关键想法是用映射得到的电路自身的一个逆转版本来镜像它, "
      "其中每个" (Q "垃圾输出") "都连接到镜像的导线, 从而成为逆转电路的一个" (Q "垃圾输入")
      ". 到目前为止, 我们只是" (Q "无事生非") ", 因为逆转了的计算的输出与原来的输入完全相同! "
      "然而, 我们可以在映射得到的电路和它的逆" (Em "之间") "放置额外的可逆门, 它们可以" (Q "感知")
      "输出, 要么用来影响某个其他的计算, 要么用来复制最终的答案. "
      "因此, 正如可逆计算机" -- "在适当地概括了计算的结果之后" --
      "以逆转了的计算来回收其垃圾比特, 我们将利用逆转了的计算来循环利用其他种类的资源" --
      "例如存储和处理器.")
   (H2. "可逆指针自动机")
   (P "使用Fredkin对于非守恒逻辑的通用模拟, 可以由他的守恒逻辑构造出一台指针自动机 [Barton78] [Ressler81]. "
      "然而, 这种模拟并不是对于逻辑或空间的最高效的使用. "
      "我们描述一种可逆指针自动机, 对于守恒的高层次语言来说它是更好的模型.")
   (P "我们的可逆指针自动机将保留有限状态控制和指针寄存器, 但是有一些限制. "
      "我们需要确保每条指令都可以被" (Q "撤销") ", 因此必须保留关于先前状态的足够信息. "
      "所有的指令都是" (Em "交换") ", 条件交换, 以及原始的算术/逻辑运算. "
      "算术/逻辑指令只以可逆的形式出现; 例如, "
      "将编码了一个双精度整数被除数的一对寄存器替换为一个整数商和一个整数余数, 而在除数为零的情况下不作改变. "
      "既然双精度被除数可以由除数, 商和余数重新构成, 这条指令就是可逆的.")
   (P "以下是原始的机器操作, 其中" (Code "x,y,z,...") "表示不同的寄存器, " :x:y "表示由" :x "和" :y
      "拼接构成的双精度" (Q "寄存器") ", 而" (Code "a,b,c,...")
      "表示不同的常量. 一些操作具有额外的约束, 这会使得它们" (Q "卡") "在同一状态上. 对于" (Q "整数")
      "的算术运算以模" (^ $2 $w) "的方式执行, 其中" $w "是字长.")
   (CTable
    #:attr* '((cellpadding "3"))
    (Row (Code "x &lt;-> y;") (Span "交换" :x "和" :y "."))
    (Row (Code "x &lt;-> CAR(y);") (Span "交换" :x "和" (Code "CAR(y)") "."))
    (Row (Code "x &lt;-> CDR(y);") (Span "交换" :x "和" (Code "CDR(y)") "."))
    (Row (Code "y := CONS(x,y) &amp; x := nil;")
         (Span "将" :x "压入" :y ", 并将" :x "置为" (Code "nil") "."))
    (Row (Code "if x=nil then swap(y,z);") "条件交换操作.")
    (Row (Code "inc(x,y)") (Span "语义: " (Code "x:=x+y") "; 逆是" (Code "dec(x,y)") "."))
    (Row (Code "dec(x,y)") (Span "语义: " (Code "x:=x-y") "; 逆是" (Code "inc(x,y)") "."))
    (Row (Code "minus(x)") (Span "语义: " (Code "x:=-x") "; 逆是" (Code "minus(x)") "."))
    (Row (Code "mpy(x,y,z), 0&lt;=x&lt;z")
         (Span "语义: " (Code "x:y:=y*z+x") "; 逆是" (Code "div(x,y,z)") "."))
    (Row (Code "div(x,y,z), 0&lt;=x&lt;z")
         (Span "语义: " (Code "x:=(x:y) mod z || y:=((x:y)-((x:y) mod z))/z")
               "; 逆是" (Code "mpy(x,y,z)") "."))
    (Row (Code "rot(x,c)")
         (Span "将" :x "中的比特模式旋转" (Code "c") "个比特; 逆是" (Code "rot(x,-c)=rot(x,w-c)") "."))
    (Row (Code "xor(x,y)")
         (Span :x "和" :y "是不同的寄存器, 语义为" (Code "x:=x xor y") "; 逆是" (Code "xor(x,y)") "."))
    (Row (Code "reverse(x)")
         (Span "反转寄存器" :x "中的比特; 逆是" (Code "reverse(x)") ".")))
   (P (Code "push(r1,r2)") "的宏:"
      (CodeB "{car(free)&lt;->r1; r2&lt;->cdr(free); r2&lt;->free;}")
      (Code "pop(r2,r1)") "的宏:"
      (CodeB "if consp(r2) and null(r1) then {r2&lt;->free; r2&lt;->cdr(free); car(free)&lt;->r1;}")
      (Code "push(r)") "的宏:"
      (CodeB "{push(r,stack);}")
      (Code "pop(r)") "的宏:"
      (CodeB "{pop(stack,r);}"))
   (P "这种机器语言经过精心设计, 使得所有操作都是可逆的. 这一性质要求对程序流程图的拓扑施加限制. 我们可以"
      (Q "测试") "寄存器中的一个值, 但是这个值必须在依赖于该测试的操作期间得到保持, 或者在其之后得到恢复, "
      "这样当程序逆转时, 我们就可以再次测试它, 以逆转条件的恰当分支. "
      "具有适当结构的程序可以静态地检查其拓扑是否恰当. "
      "Suzuki证明了 [Suzuki82], 在这些条件下, 1) 所有引用计数都得以保持, 并且 2) 不可能创建垃圾. "
      "既然空闲列表上的所有cons单元起初都具有为一的引用计数, 它们就总是具有为一的引用计数" --
      "即我们有了一个线性Lisp. 因此, 整体的可逆性依赖于可逆地组合起来的可逆原语.")
   (H2. "编程风格")
   (P "当存在一个逆操作" $P^ "能够撤销第一个操作时, 操作" $P "就具有一个" (Q "右") "逆" --
      "即" (&= (&d* $P $P^) $I) " (恒等). 例如, " :COPY "和" :EQUAL "本质上互为逆, "
      (Q "解构绑定") " (destructuring bind) 和" (Q "反引号") " (backquote) 亦是如此. 然而, 我们或许不能在任意的状态下执行"
      $P^ ", 因为它可能带有不能被满足的条件. 当在前置条件不成立的情形下尝试" $P^ "时, 我们说" $P^
      (Em "卡住") "了, 而不做任何其他事情. 与大多数模型不同, 我们不将卡住的状态映射为整个计算的" (Em "失败")
      ", 因为失败丢失了关于什么失败了以及如何失败的所有信息, 而这恰恰是将可逆计算用于调试的全部意义所在.")
   (P "可逆编程风格的怪异主要是由于我们缺乏使用它的经验. "
      "每个子计算都必须是可逆的, 这意味着没有信息在子计算之内被销毁. 迭代次数" (Em "先验地")
      "固定的循环可以平凡地逆转; 其他循环可能需要一个计数器来记住迭代的次数.")
   (P "对迭代程序求逆的最困难的部分在于设法使循环迭代本身保持信息. 尽管一个循环总可以将其信息以" (Q "尾迹")
      " (类似于Prolog的" (Q "尾迹") ") 的形式存储起来, 但是所需要的存储量可能增长得相当快. "
      (U "将信息概括在固定数目的" (Q "状态变量") "之内的能力, 是可逆计算机中" (Q "尾递归优化") "的类似物")
      ", 后者将递归的函数式程序变换为迭代的命令式程序.")
   (P "可逆计算机可以对循环利用以下的优化. 大多数循环测试很少成功, 因而几乎不产生" (Q "信息")
      "; 然而它们又不能被省去, 否则循环永远不会终止. "
      "在可逆计算机上, 循环体的规模可以迭代地加倍, 而当它超出了最终的值时, 循环可以倒退到正确的点. "
      "这一方案只涉及" (app $O $logn) "次测试而不是" (app $O $n)
      "次, 但是非测试的工作可能会加倍. 因此, 只有当测试相对于循环体来说昂贵时, 它才是有用的.")
   (P "输入通过保存输入流来处理, 就像许多其他可逆系统和函数式系统那样 [Barton78] [Jefferson85]. "
      "可以设想, 输出在逆转时能够被" (Q "收回") ", 就像纯粹的" (Em "时间扭曲") "那样 [Jefferson85], "
      "或者一直保存到不再有任何逆转的可能性时才输出, 就像标准的" (Em "时间扭曲") "那样.")
   (H3. "Psi-Lisp" -- "可逆线性Lisp")
   (P "{原注: 给读者的附加题: 为什么它叫作Psi-Lisp?}")
   (P "在一篇姊妹论文 " (Baker "LinearLisp" "Baker92LLL") " 中, 我们引入了" (Em "线性Lisp")
      ", 它是Lisp的一个变种, 其中每个cons单元都有为一的引用计数. "
      "在本节中, 我们引入线性Lisp的一个叫作Psi-Lisp的变种, 它看上去非常像传统的Lisp, "
      "但是它的所有程序都是可逆的. Psi-Lisp的原始操作就是前面各章讨论过的许多操作. "
      "我们广泛地使用交换操作, 因为它们是自逆的.")
   (P "Psi-Lisp中的lambda表达式看上去与传统Lisp中的完全一样; 它们有一个由形式参数构成的" (Q "lambda列表")
      ", 还有一个由一列表达式构成的" (Q "体") ". 然而, 其中存在差异. lambda表达式被认为只有单独一个" (Q "参数")
      ", 它是一个按照给定的lambda列表以ML的方式被" (Q "解构") "的列表. "
      "出现于lambda列表中的所有变量名都必须是不同的, "
      "而且在Psi-Lisp的lambda表达式之内对于一个自由变量的任何引用都是对于该变量的" (Em "唯一")
      "引用, 以免违反线性性.")
   (P "Psi-Lisp的lambda表达式的解释是, 出现在其lambda列表中的" (Q "变量") "是" (Q "新")
      "的局部变量, 与任何其他变量都不同, 它们被绑定到参数列表的相应部分, "
      "而参数列表本身的cons单元则在解构期间返回给空闲列表. 这些新变量的绑定是可逆的, "
      "因为每个变量都是先前没有值的新变量, 而原来的参数列表可以由这些不同变量的值平凡地恢复. "
      "lambda表达式的体由一列Psi-Lisp表达式构成, 其中每个都是单独可逆的, "
      "并且只要将这个列表反转, 再逆转其中每个计算的执行, 就可以逆转整个体. "
      "在体的执行期间对于lambda列表变量的值的任何改变都将在逆转执行期间被逆转, 从而重新构成它们的值.")
   (P (U "如果在lambda表达式的体执行结束时仍有任何lambda列表变量具有值, 那么这是一个错误")
      ", 因为线性性许诺每个变量在体内都将被访问" (Em "恰好一次")
      ", 而任何这样的访问都会使变量回到未绑定的状态. 换言之, "
      (U "lambda表达式的参数列表在其求值期间被完全消耗")
      "; 列表本身在绑定期间被消耗, 而每个被绑定的值则在体的执行期间被消耗. "
      "这一性质, 连同Psi-Lisp的其他性质, 使得我们可以断定, "
      (U "lambda表达式的逆转执行所必需的全部信息都被编码到了它的返回值之中")
      ". 类似地, 如果体中除了最后一个之外的任何表达式返回了一个值, 那么这也是一个错误; "
      "也就是说, 这些表达式都必须是只有副作用而没有值的操作. 当然, 这些副作用都是完全局部的, "
      "因为线性性迫使每个自由变量只属于一个闭包; 也就是说, 外围lambda的任何" (Q "局部")
      "变量一旦被从属的lambda闭包引用, 就不能再被外围lambda访问.")
   (P :let "表达式求值一个表达式, 并将其解构以绑定若干新的不同变量 (解构意味着永远不必再说" :CAR "或"
      :CDR "). " :let "表达式的体是一列表达式, 其中只有最后一个可以返回值. 与lambda表达式一样, 如果一个" :let
      "表达式在其绑定的变量仍然具有值时终止, 那么这是一个错误. 这些规则允许逆转执行" :let
      "表达式的方式与它们允许逆转执行lambda表达式的方式相同.")
   (P "嵌套的表达式有着有趣的解释. 一般而言, 一个特定的变量只可以" (Q "出现")
      "一次. 子表达式的值概念上绑定到新的中间变量, 所以我们本可以将嵌套的表达式分解为等价的" :let
      "表达式的嵌套. 所有中间变量的值都立即被它们所嵌套于其中的表达式消耗, 于是它们满足对于" :let
      "表达式的限制. 因此, 嵌套表达式的执行方式类似于数据流体系结构, 其中值 (" (Q "token")
      ") 流过变量 (" (Q "导线") "), 并流入应用结点 (" (Q "算子")
      "); 没有值的变量类似于没有token的导线. 多个参数可以并行求值 "
      (Baker "LinearLisp" "Baker92LLL") ".")
   (P "最困难也最有趣的情形是if-then-else表达式的情形. 这个表达式有4个(!)子表达式" --
      "一个Boole测试表达式, 一个Boole谓词, 还有两个分支, 即一个then分支和一个else分支. "
      "如果我们以正常的方式执行测试表达式, 那么传递给它的任何参数都会被消耗, "
      "而且在执行逆转期间很难记住求值的方向. 因此, 我们将以与各分支的表达式有些不同的方式来求值测试表达式. "
      "我们求值测试表达式以确定执行的方向, 然后在执行恰当的分支之前, "
      (Em "我们撤销测试表达式以恢复其任何变量的值")
      ". 测试表达式中引用的变量必须在两个分支中都再次被引用, 因为否则的话它们不会被消耗. "
      (U "在逆转执行期间, 将Boole谓词应用于if-then-else表达式先前返回的值以确定要执行哪个分支")
      ". 为了使程序员保持诚实, 这个谓词也被应用于" (Em "将要返回的")
      "值, 以确保它在then分支上返回真, 而在else分支上返回假. 为了容许更加传统的编程风格, "
      "我们允许这个Boole谓词在正向执行期间将某个状态压入一个隐藏的条件" (Q "历史")
      "栈, 而在逆转执行期间将其弹出, 以记住分支的方向. "
      "既然对于一个条件表达式只保存单独一个比特的信息, 而且只有" (Em "某些")
      "条件表达式才需要保存, 这个比特栈就可以实现得非常高效. "
      "一个聪明的优化编译器有时或许能够推导出不使用比特栈的逆谓词; "
      "这样的函数将以有界的历史栈运行, 类似于尾递归.")
   (P "以下是阶乘函数的一个可逆版本, 它被限制于" (&> $n $0) ", 以使其是单射的; 结果是" $1 "当且仅当选取了"
      (Q "then") "分支, 而这迫使" (&= $n $1) "."
      (CodeB "(defun fact (n) (assert (and (integerp n) (> n 0)))
  (if (onep n) #'onep n (* n (fact (1- n)))))"))
   (P "到目前为止, 我们的解释与对lambda表达式的应用式/函数式解释大致一致. "
      "现在我们给出另一种更具操作性的解释. 参数既不是按复制传递的, 也不是按引用传递的, 而是按"
      (Q "换入, 换出") "传递的 [Harms91]. 当一个变量作为表达式中的一个参数被引用时, "
      "其值会从变量中换出, 换入到参数列表结构之中, "
      "于是计算表达式的一个副作用就是使得所有被引用的变量变为未绑定的! "
      "这就是为什么一个变量不应在一个表达式中出现多于一次" --
      "后续的出现将是未绑定的. 结果也通过交换返回, 于是当一个lambda表达式终止时, "
      "它的局部变量全都没有值.")
   (P "Psi-Lisp的" :EVAL "和" :APPLY "看起来类似于它们在传统Lisp中的对应物, "
      "而其熟悉的外表掩盖了它们倒着运行的元循环能力. 然而, 存在一些值得注意的差异. 既然" :EVAL
      "必须在只给定其计算出的值的情况下是可逆的, " :EVAL "就返回3个值: 表达式, 环境以及计算出的值. " :APPLY
      "则更加对称" -- "给它一个函数和一个参数列表, 它返回这个函数及其值. 既然许多函数返回多个值, 我们就使" :APPLY
      "完全对称" -- "它消耗一个参数列表并返回一个值列表, 后者必须由其接收者解构. "
      "我们利用这些额外的返回值来消除解释器本身保存状态的需要, 尽管被解释的程序本身可能会这样做.")
   (P "递归函数的代码在递归求值期间以类似于" $Y:comb "的方式增量地复制. "
      "不幸的是, 所有这些副本在递归结束时都变得可用, 必须加以循环利用. 一种更" (Q "高效")
      "的方案或许会将代码的多个副本保存在一个单独的" (Q "空闲列表")
      "上, 这样就不必在递归期间创建它们. 尾递归函数不仅可以重用其栈帧, 还可以重用其代码! 线性Lisp "
      (Baker "LinearLisp" "Baker92LLL") " 利用了一种更加高效的方案 (类似于" (Q "写时复制") ") 来管理副本.")
   (H2. "可逆垃圾回收器的时间和空间复杂度")
   (P "如果我们作出合理的假定 (对于具有单级RAM存储器的机器), 即每条指令的逆执行与其正向执行花费的时间完全相同, "
      "那么所需要的总时间恰好是不带回收的计算的两倍, 再加上复制答案所需要的时间.")
   (P "如果整个计算在被逆转之前就完成了, 那么" (Q "垃圾回收") "就根本没有起到帮助. "
      "然而, 人们可以在更细的尺度上逆转计算的各部分, 并达成显著的存储节省. "
      "在这种情况下, 在启动逆转之前必须复制的" (Q "答案") "就是对" (Q "到目前为止")
      "的计算的概括. 换言之, 我们必须" (Q "保存") "这个中间状态, 以供之后在更大的尺度上修改 (和逆转). "
      "对于这个中间状态的保存等价于传统的标记!")
   (P "从子程序返回的值就是一个好例子. 在调用者再次恢复" (Q "前进") "运动之前, 可以将" (Q "答案")
      "复制出来, 并启动一次逆转以回收子程序所使用的任何多余的存储. "
      "这种逆转等价于一个经典的栈帧的弹出. 事实上, 我们的" (Q "回收即逆转的修改")
      "假说可以模拟大多数标准的垃圾回收优化.")
   (H2. "逆转执行的换页")
   (P "研究者们发现垃圾回收算法的引用局部性比" (Q "正常") "程序少得多. 因此, 垃圾回收器会大量地换页, "
      "而许多垃圾回收的改进更多地旨在减少换页/缓存的代价, 而不是减少所执行的指令数目.")
   (P "如果我们执行一次" (Q "完全") "的垃圾回收, 那么每个结点和每个链接都必须被追踪, "
      "这要求访问每个页/缓存行, 即使它自从上一次垃圾回收以来并没有以其他方式被触碰或修改. "
      "如果我们在一个分代系统中执行一次" (Q "部分") "的垃圾回收, "
      "那么存在避免访问未曾以其他方式被触碰或修改的页的优化. 另一方面, "
      "即便是分代垃圾回收器也必须花费一些时间在修改器最近引用或修改过的页中进行追踪.")
   (P "如果有人相信" (Q "由逆转的修改进行垃圾回收") "的假说, 那么回收器必须访问与修改器相同的页/缓存行, "
      "但是不必费心去逆转大量与指针无关的额外计算. 因此, 回收器往往会比正向计算换页换得" (Q "更厉害")
      ", 这仅仅是因为那些不导致缺页的操作的逆转与垃圾回收的任务无关! "
      "于是, 尽管回收器所访问的页可能并不比正向计算更多, 但是它看上去却更加低效, "
      "因为它在每一页上所要做的事情更少.")
   (P "如果我们知道回收是修改的逆转, 那么我们或许能够利用这个信息来大幅改善回收器的换页. "
      "我们首先注意到, 栈的后进先出 (LIFO) 行为与最近最少使用 (LRU) 页替换算法配合得极好; "
      "即便是非常小的栈缓存, 在LRU之下也有很高的命中率. "
      "同样众所周知的是, 将逆转了的引用流提交给一个LRU算法, 就可以计算出最优换页算法 (OPT). "
      "但是, 我们在正向执行期间已经将我们的修改器程序提交给了LRU算法, "
      "所以我们可以计算出在逆转执行 (回收) 阶段利用OPT换页算法所必需的信息!")
   (P "因此, 尽管我们的由逆转的修改进行的垃圾回收似乎会使修改器的执行时间恰好加倍, "
      "但是在分页实现的背景下, 我们或许可以利用正向执行期间产生的额外信息来减少回收时间, "
      "从而达成只比不带回收的计算长一小部分的运行时间. {原注: 例如, TI Explorer的GC通过让运行中的程序增量地复制来"
      (Q "学习") "局部性; 这种方案似乎提供了优于任何统一的 (深度优先或广度优先) 复制策略的局部性.}")
   (H2. "对于真实硬件的意义")
   (P "面向交换的体系结构的最大问题在于, 它恰恰违背了关于计算的最为普遍持有的假定之一" --
      "按引用复制是免费的. 反过来, 交换比复制更便宜, 尽管" (Q "每个人都知道")
      "交换需要3次复制, 而且总线上的交换需要原子的 (即缓慢的) 背靠背总线周期.")
   (P "交换是昂贵的, 这似乎是传统的Boole" -- "即不可逆的" -- "逻辑所造成的假象. "
      "人们可以设想其他类型的逻辑, 其中同一个连接可以用来同时在两个方向上传递信号" --
      "例如光纤. 事实上, 既然所有足够小的物理系统都是可逆的, "
      "用小的组件来构建不可逆/非交换的体系结构其实比构建可逆/交换的体系结构更加困难.")
   (P "颇为有趣的是, 人们可以在当前用于MIMD多处理器的" (Em "缓存一致性") "协议中为交换体系结构找到先例. "
      "为了在多个写者活跃的情况下减少总线/网络流量, 某个缓存行可以为一个特定的处理器所" (Em "拥有")
      ". 如果另一个处理器试图写这一行, 那么该行的所有权可以转移给另一个处理器, "
      "在这种情况下第一个处理器不再拥有它. 尽管沿着与移动的缓存行相反的方向前进的信息本质上是一个" (Q "洞")
      ", 但是不难设想一种更有成效的交换协议, 例如允许它们立即同步的协议.")
   (P "交换体系结构受限的扇入/扇出为PRAM实现的设计者提供了慰藉, "
      "因为CRCW PRAM体系结构 [Cormen90] {译注: 原文此处写作Corman90, 应为笔误.} "
      "的无限制的扇入/扇出实现起来非常昂贵.")
   (H2. "是什么使得空闲列表空闲?")
   (P "{译注: free既有" (Q "空闲") "之意, 也有" (Q "免费") "之意.}")
   (P "Joseph Halpern等人 [Halpern84] 提出了问题" (Q "是什么使得空闲列表空闲?")
      ". 我们相信他们的论文不能恰当地回答这个问题, 因为这是一个" (Em "热力学") "问题, 而不是一个" (Em "语义")
      "问题. 我们的回答是, 空闲列表之所以空闲, 是因为它是处于最高可用状态的存储; 用热力学的术语来说, 它就是"
      (Em "功") ". 什么是功? Carnot定理告诉我们, 通过将随机性移除到一个更冷的热库之中, "
      "可以由热 (能量+随机性) 产生功 (可用的能量). 空闲列表总是具有完全相同的格局" --
      "单元的一个半无限序列 (" (Code "nil") "的列表)" -- "也就是说, 空闲列表的结构同构于第一个无限序数"
      $omega ". 既然" (&= (&+ $1 $omega) $omega) ", 从空闲列表中分配一个单元并不改变其结构. "
      "既然空闲列表的结构总是相同的, 它就具有" (Em "零") "熵/信息. "
      "空闲列表的任何其他简单结构都不会有这么少的熵/信息.")
   (H2. "结论与先前的工作")
   (P "我们提倡了使用可逆的计算模型, 并展示了如何对一个特定的模型编程以执行有趣的计算. "
      "可逆性是非常强的性质, 应当允许程序的静态分析产生比不可逆模型通常可行的更深的信息.")
   (P "Hoare, Dijkstra和Pratt的逻辑都考虑了程序的逆向操作, 但是令我们惊讶的是, "
      "似乎没有人采取我们在此提出的这条事后看来显然的进攻路线. "
      "{原注: 即便没有可逆性, 线性性也优雅地消除了令这些逻辑大伤脑筋的" (Em "别名") "问题!} "
      (Em "抽象解释") "和" (Em "类型推断") "经常考虑程序的逆行执行. "
      "计算机体系结构设计师发现, 引用串的逆转是存储层次结构研究中的一个重要概念; "
      "例如, 最优页替换算法就是在逆转了的引用串上运行的最近最少使用算法.")
   (P "我们的Psi-Lisp与数据流体系结构非常相似. 它消耗参数的性质巧妙地绕过了 [Inoue88] 所处理的存储回收问题.")
   (P "Deutsch-Schorr-Waite {译注: 原文此处写作Schorre, 应为笔误.} " (Q "指针逆转")
      "列表追踪算法 [Knuth73] {译注: 原文的参考文献中没有列出这一条.} "
      "是引用计数守恒的编程的典范. 绑定树的" (Q "换根") " " (Baker "ShallowBinding" "Baker78SB")
      " 是一个更加精巧的引用计数守恒的算法. Suzuki [Suzuki82] 给出了指针交换和旋转指令的基本性质; Common Lisp的"
      (Code "rotatef") "操作直接来自这篇论文.")
   (P "Common Lisp的" (Code "unwind-protect") "操作和Scheme的" :wind-unwind "操作提供了某种形式的" (Q "撤销")
      "计算. 事实上, " :wind-unwind "的一些实现利用了可逆的" (Q "状态空间") "树换根 "
      (Baker "ShallowBinding" "Baker78SB") ".")
   (P (Em "Prolog") "的逆转执行能力起初受到吹捧, 但是从未得到发展, "
      "而现代的Prolog不能倒着运行谓词 (这与回溯不是一回事!). "
      "虚拟式计算被提议作为一种有价值的编程风格 [Zelkowitz73] [Nylin76] [Lafora84] [Heering85] "
      "[Leeman85] [Leeman86] [Strothotte87]. 围绕着用于调试的可逆性, 已经发展出了数量庞大的文献 "
      "[Balzer69] [Grishman70] [Archer84] [LeBlanc87] [Feldman88] [Pan88] [Wilson89] [Tolmach90] [Agrawal91].")
   (P "Hofstadter在其荣获普利策奖的书 [Hofstadter79] {译注: 原文此处写作Hafstadter79, 应为笔误.} 中将一部分篇幅献给了回文和"
      (Q "蟹行卡农") ", 后者是同一主题同时沿正向和逆向行进的音乐作品. "
      "人们可以设想修改器进程演奏一个主题, 而回收器进程演奏逆行的主题.")
   (P "Bill Gosper是Digital Equipment Corporation的PDP-10的" (Code "EXCH")
      "指令之威力的早期研究者 [Beeler72], 我们将这条指令据为己有, 用于我们的可逆计算机. 交换以"
      (Q "比较并交换") "操作的形式, 作为共享内存多处理器体系结构中的一种基本同步原语获得了新生, "
      "而Herlihy证明了这种操作是强大而通用的 [Herlihy91].")
   (H2. "致谢")
   (P "我们感谢与Peter Deutsch, Richard Fateman, Richard Fujimoto, Bill Gosper, Robert Keller, "
      "Nori Suzuki, Tommaso Toffoli以及David Wise关于这些概念的讨论.")
   (H2 "参考文献")
   (Ul
    (Li "Abadi, M. &amp; Plotkin, G.D. " (Q "A Logical View of Composition and Refinement") ". " (I "Proc. ACM POPL 18") " (Jan. 1991),323-332.")
    (Li "Agrawal, H. " (I "et al") ". " (Q "An Execution-Backtracking Approach to Debugging") ". " (I "IEEE Software 8") ",3 (May 1991),21-26.")
    (Li "Appel, A.W. " (Q "Simple Generational Garbage Collection and Fast Allocation") ". " (I "Soft. Prac. &amp; Exper. 19") ",2 (Feb. 1989), 171-183.")
    (Li "Appel, A.W. " (Q "A Runtime System") ". " (I "Lisp &amp; Symbolic Comput. 3") ",4 (Nov. 1990),343-380.")
    (Li "Archer, J.E., " (I "et al") ". " (Q "User recovery and reversal in interactive systems") ". " (I "ACM TOPLAS 6") ",1 (Jan. 1984),1-19.")
    (Li "Bacon, David F., " (I "et al") ". " (Q "Optimistic Parallelization of Communicating Sequential Processes") ". " (I "Proc. 3rd ACM Sigplan PPOPP") ", Williamsburg, VA, April, 1991,155-166.")
    (Li (Baker "Futures" "Baker77") " Baker, H.G., and Hewitt, C. " (Q "The Incremental Garbage Collection of Processes") ". " (I "ACM Sigplan Not.") " 12, 8 (Aug. 1977), 55-59.")
    (Li (Baker "ShallowBinding" "Baker78SB") " Baker, H.G. " (Q "Shallow Binding in Lisp 1.5") ". " (I "CACM 21") ",7 (July 1978),565-569.")
    (Li (Baker "Share-Unify" "Baker90UC") " Baker, H.G. " (Q "Unify and Conquer (Garbage, Updating, Aliasing, ...) in Functional Languages") ". " (I "Proc. 1990 ACM Conf. on Lisp and Functional Progr.") ", June 1990,218-226.")
    (Li (Baker "TInference" "Baker90TI") " Baker, H.G. " (Q "The Nimble Type Inferencer for Common Lisp-84") ". Tech. Report, Nimble Computer, 1990.")
    (Li (Baker "ShallowArrays" "Baker91SB") " Baker, H.G. " (Q "Shallow Binding Makes Functional Arrays Fast") ". ACM " (I "Sigplan Notices 26,") " 8 (1991), 145-147.")
    (Li (Baker "CacheCGC" "Baker91CCCC") " Baker, H.G. " (Q "Cache-Conscious Copying Collectors") ". " (I "OOPSLA'91 GC Workshop") ", Oct. 1991.")
    (Li (Baker "LazyAlloc" "Baker92CONS") " Baker, H.G. " (Q "CONS Should not CONS its Arguments, or, A Lazy Alloc is a Smart Alloc") ". " (I "ACM Sigplan Not. 27") ",3 (March 1992),24-34.")
    (Li (Baker "LinearLisp" "Baker92LLL") " Baker, H.G. " (Q "Lively Linear Lisp -- 'Look Ma, No Garbage!'") ". ACM " (I "Sigplan Not. 27") ",8 (Aug. 1992), 89-98.")
    (Li (Baker "ObjectIdentity" "Baker93") " Baker, H.G. " (Q "Equal Rights for Functional Objects") ". ACM " (I "OOPS Messenger 4") ",4 (Oct. 1993), 2-27.")
    (Li "Balzer, R.M. " (Q "EXDAMS: Extendable Debugging and Monitoring System") ". " (I "Proc. AFIPS 1969 SJCC 34") ", AFIPS Press, Montvale, NJ,567-580.")
    (Li "Barghouti, N.S. &amp; Kaiser, G.E. " (Q "Concurrency Control in Advanced Database Applications") ". " (I "ACM Comput. Surv. 23") ",3 (Sept. 1991),269-317.")
    (Li "Barth, J. " (Q "Shifting garbage collection overhead to compile time") ". " (I "CACM 20") ",7 (July 1977),513-518.")
    (Li "Barth, Paul S., " (I "et al.") " " (Q "M-Structures: Extending a Parallel, Non-strict, Functional Language with State") ". " (I "Proc. Funct. Progr. Langs. &amp; Computer Arch.") ", LNCS 523, Springer-Verlag, Aug. 1991,538-568.")
    (Li "Barton, Ed. Conservative Logic. 6.895 Term Paper, MIT, May, 1978.")
    (Li "Bawden, Alan. " (Q "Connection Graphs") ". " (I "Proc. ACM Conf. Lisp &amp; Funct. Progr.") ", Camb., MA, Aug. 1986.")
    (Li "Beeler, M., Gosper, R.W, and Schroeppel, R. " (Q "HAKMEM") ". AI Memo 239, MIT AI Lab., Feb. 1972. Important items: 102, 103, 104, 149, 150, 161, 166, 172.")
    (Li "Benioff, Paul. " (Q "Quantum Mechanical Hamiltonian Models of Discrete Processes that Erase Their Own Histories: Application to Turing Machines") ". " (I "Int'l. J. Theor. Phys. 21") " (1982),177-201.")
    (Li "Bennett, Charles. " (Q "Logical Reversibility of Computation") ". " (I "IBM J. Res. Develop. 6") " (1973),525-532.")
    (Li "Bennett, Charles. " (Q "Thermodynamics of Computation") ". " (I "Int'l. J. Theor. Phys. 21") " (1982),905-940.")
    (Li "Bennett, Charles. " (Q "Notes on the History of Reversible Computation") ". " (I "IBM J. Res. Develop. 32") ",1 (1988),16-23.")
    (Li "Bennett, Charles. " (Q "Time/Space Trade-offs for Reversible Computation") ". " (I "SIAM J. Computing 18") ",4 (Aug. 1989).")
    (Li "Berry, G., and Boudol, G. " (Q "The Chemical Abstract Machine") ". " (I "ACM POPL 17") ", San Francisco, CA, Jan. 1990.")
    (Li "Chase, David. " (Q "Garbage Collection and Other Optimizations") ". PhD Thesis, Rice U., Nov. 1987.")
    (Li "Chen, W., and Udding, J.T. " (Q "Program Inversion: More than Fun!") ". " (I "Sci. of Computer Progr. 15") " (1990),1-13.")
    (Li "Chen, W. " (Q "A formal approach to program inversion") ". " (I "Proc. ACM 18th Comp. Sci. Conf.") ", Feb., 1990,398-403.")
    (Li "Cheney, C.J. " (Q "A Nonrecursive List Compacting Algorithm") ". " (I "CACM 13") ",11 (Nov. 1970),677-678.")
    (Li "Clarke, E.M. " (Q "Synthesis of resource invariants for concurrent programs") ". " (I "ACM TOPLAS 2") ",3 (July 1980).")
    (Li "Cohen, Jacques. " (Q "Non-Deterministic Algorithms") ". " (I "Comput. Surveys 11") ",2 (June 1979),79-94.")
    (Li "Cormen, T.H., " (I "et al") ". " (I "Introduction to Algorithms") ". MIT Press, Cambridge, MA, 1990.")
    (Li "Cousot, P., and Cousot, R. " (Q "Abstract interpretation: a unified lattice model for static analysis of programs by construction or approximation of fixpoints") ". " (I "Proc. ACM POPL 4") " (1977),238-252.")
    (Li "Coveney, P.V. &amp; Marcer, P.J. " (Q "Irreversibility and computation") ". " (I "Specs. in Sci. &amp; Tech. 14") ",1 (1991?),51-55.")
    (Li "DeWitt, B. &amp; Graham, N., " (I "eds") ". " (I "The Many-Worlds Interpretation of Quantum Mechanics") ". Princeton U. Press, 1973.")
    (Li "Deutsch, D. " (Q "Quantum Theory, the Church-Turing Hypothesis, and Universal Quantum Computers") ". " (I "Proc. Roy. Soc.") " (1985).")
    (Li "Dijkstra, E.W. " (I "A Discipline of Programming") ". Prentice-Hall, Englewood Cliffs, NJ, 1976.")
    (Li "Dobkin, D.P., and Munro, J.I. " (Q "Efficient Uses of the Past") ". " (I "Proc. ACM FOCS 21") " (1980),200-206.")
    (Li "Drescher, G.L. " (Q "Demystifying Quantum Mechanics: A Simple Universe with Quantum Uncertainty") ". " (I "Complex Sys. 5") " (1991),207-237.")
    (Li "Feldman, S., and Brown, C. " (Q "IGOR: A System for Program Debugging via Reversible Execution") ". " (I "Proc. Sigplan/Sigops WS on Parl &amp; Distr. Debugging") ", May 1988,112-123.")
    (Li "Feynman, Richard P., " (I "et al") ". " (I "The Feynman Lectures on Physics, Vol. I.") " Addison-Wesley, Reading, MA, 1963.")
    (Li "Feynman, Richard P. " (Q "Quantum Mechanical Computers") ". " (I "Founds. of Physics 16") ",6 (1986),507-531.")
    (Li "Fisher, J. " (Q "Trace scheduling: A technique for global microcode compaction") ". " (I "IEEE Tr.. Comps. C-30") ",7 (July 1981),478-490.")
    (Li "Floyd, R.W. " (Q "Nondeterministic Algorithms") ". " (I "J. ACM 14") ",4 (Oct. 1967),636-644.")
    (Li "Fredkin, E., and Toffoli, T. " (Q "Conservative Logic") ". " (I "Int'l. J. Theor. Physics 21") ",3/4 (1982),219-253.")
    (Li "Girard, J.-Y. " (Q "Linear Logic") ". " (I "Theoretical Computer Sci. 50") " (1987),1-102.")
    (Li "Grishman, R. " (Q "The debugging system AIDS") ". " (I "AFIPS 1970 SJCC 41") ", AFIPS Press, Montvale, NJ 1193-1202.")
    (Li "Halpern, J.Y., " (I "et al") ". " (Q "The Semantics of Local Storage, or What Makes the Free-List Free?") ". " (I "ACM POPL 11") ", 1984,245-257.")
    (Li "Harel, David. " (I "First Order Dynamic Logic") ". Springer-Verlag LNCS 68, 1979.")
    (Li "Harms, D.E., and Weide, B.W. " (Q "Copying and Swapping: Influences on the Design of Reusable Software Components") ". " (I "IEEE Trans. SW Engrg. 17") ",5 (May 1991),424-435.")
    (Li "Harrison, P.G. " (Q "Function Inversion") ". In Jones, N., " (I "et al") ", " (I "eds") ". " (I "Proc. Workshop on Partial Evaluation and Mixed Computation") ", Gammel Avernaes, Denmark, Oct. 1987, North-Holland, 1988.")
    (Li "Hederman, Lucy. " (Q "Compile Time Garbage Collection") ". MS Thesis, Rice U. Comp. Sci. Dept., Sept. 1988.")
    (Li "Heering, J., and Klint, P. " (Q "Towards monolingual programming environments") ". " (I "ACM TOPLAS 7") ",2 (April 1985),183-213.")
    (Li "Herlihy, Maurice. " (Q "Wait-Free Synchronization") ". " (I "ACM TOPLAS 11") ",1 (Jan. 1991),124-149.")
    (Li "Hofstadter, Douglas R. " (I "G&ouml;del, Escher, Bach: an Eternal Golden Braid") ". Vintage Bks., Random House, NY, 1979.")
    (Li "Inoue, K., " (I "et al") ". " (Q "Analysis of functional programs to detect run-time garbage cells") ". " (I "ACM TOPLAS 10") ",4 (Oct. 1988),555-578.")
    (Li "Johnsson, T. " (Q "Lambda lifting: transforming programs to recursive equations") ". " (I "Proc. FPCA") ", Nancy, France, Springer LNCS 201, 1985,190-203.")
    (Li "Kay, A.C. " (Q "Microelectronics and the Personal Computer") ". " (I "Sci. Amer. 237") ",3 (Sept. 1977),230-244.")
    (Li "Keller, Robert M., " (I "et al") ". " (Q "An Architecture for a Loosely-Coupled Parallel Processor") ". Tech. Rep. UUCS-78-105, Oct. 1978,50p.")
    (Li "Kieburtz, Richard B. " (Q "Programming without pointer variables") ". " (I "Proc. Conf. on Data: Abstraction, Definition and Structure, Sigplan Not. 11") " (special issue 1976),95-107.")
    (Li "Kieburtz, R. B. " (Q "The G-machine: a fast, graph-reduction evaluator") ". " (I "Proc. IFIP FPCA") ", Nancy, France, 1985.")
    (Li "Kieburtz, Richard B. " (Q "A RISC Architecture for Symbolic Computation") ". " (I "Proc. ASPLOS II, Sigplan Not. 22") ",10 (Oct. 1987),146-155.")
    (Li "Korth, H.F., " (I "et al") ". " (Q "Formal approach to recovery by compensating transactions") ". " (I "Proc. 16th Int'l. Conf. on Very Large Databases") ", 1990.")
    (Li "Kung, H.T. &amp; Robinson, J.T. " (Q "On optimistic methods for concurrency control") ". " (I "ACM Trans. on DB Sys. 6") ",2 (June 1981).")
    (Li "Jefferson, David R. " (Q "Virtual Time") ". " (I "ACM TOPLAS 7") ",3 (July 1985),404-425.")
    (Li "Lafont, Yves. " (Q "The Linear Abstract Machine") ". " (I "Theor. Computer Sci. 59") " (1988),157-180.")
    (Li "Lafont, Yves. " (Q "Interaction Nets") ". " (I "ACM POPL 17") ", San Franciso, CA, Jan. 1990,95-108.")
    (Li "Lafont, Yves. " (Q "The Paradigm of Interaction (Short Version)") ". Unpubl. manuscript, July 12, 1991, 18p.")
    (Li "Lafora, F, &amp; Soffa, M.L. " (Q "Reverse Execution in a Generalized Control Regime") ". " (I "Comp. Lang. 9") ",3/4 (1984), 183-192.")
    (Li "Landauer, R. " (Q "Dissipation and Noise Immunity in Computation and Communication") ". " (I "Nature 335") " (Oct. 1988),779-784.")
    (Li "LeBlanc, T.J., and Mellor-Crummey, J.M. " (Q "Debugging parallel programs with Instant Replay") ". " (I "IEEE Tr. Comp. 36") ",4 (April 1987),471-482.")
    (Li "Leeman, G.B. " (Q "Building undo/redo operations into the C language") ". " (I "Proc. IEEE 15th Annual Int'l. Symp. on Fault-Tolerant Computing") ", 1985,410-415.")
    (Li "Leeman, G.B. " (Q "A Formal Approach to Undo Operations in Programming Languages") ". " (I "ACM TOPLAS 8") ",1 (Jan. 1986),50-87.")
    (Li "Levy, E., " (I "et al.") " " (Q "An Optimistic Commit Protocol for Distributed Transaction Management") ". " (I "Proc. ACM SIGMOD") ", Denver, CO, May 1991,88-97.")
    (Li "Lewis, H.R., &amp; Papadimitriou, C.H. " (Q "Symmetric Space-bounded Computation") ". " (I "Theor. Comp. Sci. 19") " (1982),161-187.")
    (Li "Lieberman, H., &amp; Hewitt, C. " (Q "A Real-Time Garbage Collector Based on the Lifetimes of Objects") ". " (I "CACM 26") ", 6 (June 1983),419-429.")
    (Li "Lindstrom, Gary. " (Q "Efficiency in Nondeterministic Control through Non-Forgetful Backtracking") ". Tech. Rep. UUCS-77-114, Oct. 1977,18p.")
    (Li "MacLennan, B.J. " (Q "Values and Objects in Programming Languages") ". " (I "Sigplan Not. 17") ",12 (Dec. 1982),70-79.")
    (Li "Manthey, M.J., &amp; Moret, B.M.E. " (Q "The Computational Metaphor and Quantum Physics") ". " (I "CACM 26") ",2 (Feb. 1983),137-145.")
    (Li "Margolus, Norman. " (Q "Physics-Like Models of Computation") ". Elsevier North-Holland, " (I "Physica 10D") " (1984),81-95.")
    (Li "Margolus, Norman H. " (I "Physics and Computation") ". Ph.D. Thesis, MIT/LCS/TR-415, March 1988,188p.")
    (Li "Mattson, R.L., " (I "et al") ". " (Q "Evaluation Techniques for Storage Hierarchies") ". " (I "IBM Sys. J. 9") ",2 (1970),78-117.")
    (Li "McCarthy, John. " (Q "The Inversion of Functions defined by Turing Machines") ". In Shannon, C.E., and McCarthy, J., " (I "eds") ". " (I "Automata Studies") ", Princeton, 1956,177-181.")
    (Li "McDowell, C.E. &amp; Helmbold, D.P. " (Q "Debugging concurrent programs") ". " (I "ACM Comput. Surv. 21") ",4 (Dec. 1989),593-622.")
    (Li "Miller, B.P. &amp; Choi, J.-D. " (Q "A mechanism for efficient debugging of parallel programs") ". " (I "Proc. ACM PLDI,") " 1988,135-144.")
    (Li "Morita, K. " (Q "A Simple Construction Method of a Reversible Finite Automaton out of Fredkin Gates, and its Related Problem") ". " (I "Trans. IEICE E 73") ", 6 (1990),978-984.")
    (Li "Nylin, W.C.Jr., and Harvill, J.B. " (Q "Multiple Tense Computer Programming") ". " (I "Sigplan Not. 11") ",12 (Dec. 1976),74-93.")
    (Li "Pan, D.Z., and Linton, M.A. " (Q "Supporting reverse execution of parallel programs") ". " (I "Proc. ACM Sigplan/Sigops WS on Par. &amp; Distr. Debugging") ", May 1988,112-123.")
    (Li "Penrose, R. " (I "The Emperor's New Mind: Concerning Computers, Minds, and the Laws of Physics") ". Penguin Bks, London, 1989.")
    (Li "Peyton-Jones, S.L. " (I "The Implementation of Functional Programming Languages") ". Prentice-Hall, NY, 1987.")
    (Li "Planck, Max. " (I "Treatise on Thermodynamics") ". Transl. Ogg, A., Dover Publ., NY, 1945.")
    (Li "Ressler, A.L. " (I "The Design of a Conservative Logic Computer and a Graphical Editor Simulator") ". M.S. Th., MIT, 1981, 128p.")
    (Li "de Roever, Willem P. " (Q "On Backtracking and Greatest Fixpoints") ". In Neuhold, Erich J., " (I "Ed") ". " (I "Formal Description of Programming Concepts") ", North-Holland, Amsterdam, 1978.")
    (Li "Romanenko, Alexander. " (Q "Inversion and Metacomputation") ". " (I "ACM PEPM'91") ", New Haven, CT, June 1991,12-22.")
    (Li "Rosenschein, Stanley J. " (Q "Plan Synthesis: A Logical Perspective") ". " (I "Proc. IJCAI-81") ", Vancouver, Canada, Aug. 1981, 331-337.")
    (Li "Ruggieri, C. &amp; Murtagh, T. P. " (Q "Lifetime analysis of dynamically allocated objects") ". " (I "ACM POPL '88") ",285-293.")
    (Li "Schorr, H., &amp; Waite, W.M. " (Q "An efficient machine-independent procedure for garbage collection in various list structures") ". " (I "CACM 10") ",8 (Aug. 1967),501-506.")
    (Li "Shoman, Y., and McDermott, D.V. " (Q "Directed Relations and Inversion of Prolog Programs") ". " (I "Proc. Conf. of 5th Gen. Comp. Sys.") ", ICOT, 1984.")
    (Li "Sleator, D.D. &amp; Tarjan, R.E. " (Q "Amortized Efficiency of List Update and Paging Rules") ". " (I "CACM 28") ",2 (Feb. 1985),202-208.")
    (Li "Smith, J.M., and Maguire, G.Q., Jr. " (Q "Transparent concurrent execution of mutually exclusive alternatives") ". " (I "Proc. 9th Int'l. Conf. on Distr. Computer Sys.") ", Newport Bch., CA, June 1989.")
    (Li "Strom, R.E., " (I "et al") ". " (Q "A recoverable object store") ". IBM Watson Research Ctr., 1988.")
    (Li "Strothotte, T.W., and Cormack, G.V. " (Q "Structured Program Lookahead") ". " (I "Comput. Lang. 12") ",2 (1987),95-108.")
    (Li "Suzuki, N. " (Q "Analysis of Pointer 'Rotation'") ". " (I "CACM 25,") "5 (May 1982)330-335.")
    (Li "Toffoli, T. " (Q "Reversible Computing") ". MIT/LCS/TM-151, Feb. 1980, 36p.")
    (Li "Toffoli, T. " (Q "Reversible Computing") ". In De Bakker &amp; van Leeuwen, " (I "eds") ". " (I "Automata, Languages and Programming,") " Springer-Verlag (1980),632-644.")
    (Li "Toffoli, T. " (Q "Bicontinuous Extensions of Invertible Combinatorial Functions") ". " (I "Math. Sys. Theor. 14") " (1981),13-23.")
    (Li "Toffoli, T. " (Q "Physics and Computation") ". " (I "Int'l. J. Theor. Phys. 21") ", 3/4 (1982),165-175.")
    (Li "Tolmach, A.P., and Appel, A.W. " (Q "Debugging Standard ML without Reverse Engineering") ". " (I "Proc. ACM Lisp &amp; Funct. Progr. Conf.") ", Nice, France, June 1990,1-12.")
    (Li "Turner, D. " (Q "A New Implementation Technique for Applicative Languages") ". " (I "SW--Pract.&amp;Exper. 9") " (1979),31-49.")
    (Li "Vitter, J.S. " (Q "US&amp;R: a new framework for redoing") ". " (I "ACM Symp. on Pract. SW Dev. Envs") "., Pitts., PA, April 1984,168-176.")
    (Li "Wadler, P. " (Q "Views: A way for pattern matching to cohabit with data abstraction") ". " (I "ACM POPL 14") " (1987),307-313.")
    (Li "Wadler, P. " (Q "Is there a use for linear logic?") ". " (I "Proc. ACM PEPM'91") ", New Haven, June, 1991,255-273.")
    (Li "Wakeling, D. &amp; Runciman, C. " (Q "Linearity and Laziness") ". " (I "Proc. Funct. Progr. &amp; Comp. Arch.") ", Springer LNCS 523, 1991,215-240.")
    (Li "Wilson, P.R. &amp; Moher, T.G. " (Q "Demonic memory for process histories") ". " (I "Proc. Sigplan PLDI") ", June 1989.")
    (Li "Zelkowitz, M.V. " (Q "Reversible Execution") ". " (I "CACM 16") ",9 (Sept. 1973),566-566.")
    (Li "Zurek, W.H., " (I "ed") ". " (I "Complexity, Entropy and the Physics of Information") ". Addison-Wesley, Redwood City, 1990."))
   ))
