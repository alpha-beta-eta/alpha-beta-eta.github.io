#lang racket
(provide dsh2.html)
(require SMathML)
(define (Rule str) (Mi str))
(define $L-Step (Rule "L-Step"))
(define $L-Undo (Rule "L-Undo"))
(define $L-Divert (Rule "L-Divert"))
(define $L-Begin (Rule "L-Begin"))
(define $O-Restart (Rule "O-Restart"))
(define $held (Mi "held"))
(define App (&split 2))
(define (Lab r . x*) (apply App r x*))
(define (Row . x*)
  (apply Tr (map Td x*)))
(define (HRow . x*)
  (apply Tr (map Th x*)))
(define (Tab . row*)
  (apply Table
         #:attr* '((border "1")
                   (style "border-collapse: collapse; margin: auto;"))
         row*))
(define (Note0 . x*)
  (apply A x* #:attr* '((href "dsh0.html"))))
(define (Note1 . x*)
  (apply A x* #:attr* '((href "dsh1.html"))))
(define (Note3 . x*)
  (apply A x* #:attr* '((href "dsh1.html#part-err"))))
(define (Link0 id . x*)
  (apply A x* #:attr* `((href ,(string-append "dsh0.html#" id)))))
(define dsh2.html
  (TnTmPrelude
   #:title "deepseek harness笔记2"
   #:css "styles.css"
   (H1. "deepseek harness笔记2")
   (P (Note0 "笔记0") "是对核心演算的完整描述, 核心本身的结果都收在那里; 在核心之外加的扩展收在笔记1. "
      "本文把演算放进相邻的框架里对照: 运行时的实现, 可逆计算, 事务与动态更新文献中的一致性, 以及经过验证的agent harness内核vHarness. 它们不改规则, 也不加扩展. "
      "原先在本文的静态检查, 无死锁的引理, 执行的结构, 终态预测, 依赖者对提供者的恢复, "
      "卸载后没有要迁移的状态, 都已并入笔记0. "
      "每一节的定理都在单独的Rocq文件里, 笔记0的定理都不依赖它们. 术语和记号沿用笔记0, 对应关系见" (Ref "sec-rocq") ".")

   (H2. "两段式运行时模拟演算" #:id "sec-twophase")
   (P "服务操作要先等外部数据时, 实现不能把它作为一个原子步执行: 先准备 (等待), 再在一个同步片段里提交. "
      "两者之间什么都可能发生: 别的fiber走步, 编排者移除, fiber的目标转向. 提交时有两种策略:")
   (Ul (Li (B "落地") ": 照样提交, fiber在下一次检查时转向. 这就是论文的惯性宿主, 也是演算允许在途的一步在目标转向之后落地的原因.")
       (Li (B "放弃") ": 若目标已经离开所依据的视图, 就丢掉准备好的操作, 立刻转向 (Trio的" (Q "取消即没有发生") ")."))
   ((Theorem #:id "thm-twophase")
    "运行时的状态是演算的状态, 加上每个fiber的一个" (Q "已准备") "标记. 准备和丢掉过期的标记不改演算的状态; "
    "落地是" $L-Step "; 放弃是" $L-Divert ". 所以运行时的每次执行都投影成演算的一次执行, "
    "两种策略下, 汇总定理的安全, 活性, 恢复三层对它到达的每个状态都成立.")
   (P "活性这一层说的是运行时到达的状态: 从那里演算没有无穷执行, 并且静止即稳定. "
      "它不说运行时自己会走到静止: 若某次准备永远等不到外部数据, 运行时就停在" (Q "已准备")
      ", 而投影出的状态还有" $L-Step "可走, 并不静止. 要运行时本身终止, 还需要假设每次准备最终都提交或放弃.")
   (P "前提是提交时在当时的存储上计算操作. 准备时就算好结果, 之后再写回, 是检查器所抓的" (Q "读, 等待, 写")
      ", 不是演算的一步. " (Note3 "笔记1") "错误处理一章中外部资源的异步获取也按这个办法处理: 回答到达之前fiber既不转向也不重启.")

   (H2. "恢复即因果一致" #:id "sec-reversible")
   (P "Lanese, Phillips和Ulidowski用带独立关系的标号迁移系统的几条性质刻画可逆系统: "
      (B "Loop Lemma") " (前进一步再倒退一步回到原处), " (B "Square Property")
      " (两个独立的步可以按任一次序执行, 闭合成一个方块), 以及由它们推出的" (B "因果一致")
      ": 从同一状态出发, 因果等价的轨迹最终到达同一状态. 我们只需要其中恢复用到的那个方向, 而且精确到等价.")
   ((Theorem #:id "thm-reversible")
    (Ol (Li "在抽象的确定性部分迁移系统上, 设互逆的步满足Loop Lemma, 在起点处独立的相邻两步满足Square Property. "
            "则把一条能执行的轨迹改写 (交换独立的相邻两步, 或者让一步与它的逆相消) 之后, 新轨迹也能执行, 终点等价.")
        (Li "在一个服务上实例化: 配置是存储加每个线程的撤销栈, 前进一步执行一个操作并压入它的逆, 倒退一步弹出某个线程栈顶的逆并执行. "
            "服务规格中的" (Q "见证") "就是Loop Lemma, " (Q "撤销独立") "的两半就是Square Property.")
        (Li "一个线程的操作, 之后是不碰它的栈, 并且与它撤销独立的别的步, 再之后是它的撤销, 这样的轨迹可以改写成只有别的步. "
            "所以终点与从未执行这个操作的执行等价.")))
   (P "第3条就是笔记0中服务层的省略引理, 也是恢复精确性的形状, 在这里成为因果一致的一个实例: "
      "影子存储算的, 正是去掉" $n "的步之后那条因果等价的轨迹的终点. 下面把演算投影到这个迁移系统上, 从因果一致的角度重新读恢复精确性.")
   ((Theorem #:id "thm-lpu")
    (Ol (Li "每个绑定带着一条轨迹: fiber在这个绑定上跑通一个操作是一个前进步, 撤销它是对应线程的倒退步, 别的规则不碰这条轨迹; 绑定被撤回时轨迹清空. "
            "沿任意执行, 轨迹的终点等于绑定的状态 (相等, 不只是等价), 各线程的撤销栈逐项等于对应fiber的累加器在这个绑定上的待撤项.")
        (Li "一条轨迹若从好的配置出发, 线程" $n "的栈起止都为空, 并且每个别的步遇到" $n "的待撤项时与它撤销独立, "
            "就可以用交换与相消改写成删去" $n "的全部步骤的轨迹, 终点等价.")
        (Li "所以对从初始状态出发的执行, " $n "不再安装时, 每个绑定的状态等价于删去它的步骤以后那条因果等价轨迹的终点. "
            "前提与笔记0中从初始状态出发的恢复精确性相同, 没有加强.")))
   (P "第2条的证法是反复取" $n "的第一个倒退步和它之前" $n "的最后一个前进步, 把倒退步挪过中间的别的步, 再与前进步相消. "
      "所需的撤销独立在投影时由笔记0的(H)收集, 撤销栈上记着操作本身, 所以改写之后条件照样成立. "
      "与笔记0的证明对照: 那里不变式中" (Q "把待撤销的逆挪过别的fiber的操作或撤销") "的两处, 就是Square Property的两种情形; "
      (Q "把待撤销的逆作用上去") "就是Loop Lemma的相消; 不变式里尚未抵消的逆, 就是轨迹中还没改写的部分. "
      "两个证明的影子也对得上: 笔记0的影子沿用实际执行算出的逆, 这里删去" $n "之后的轨迹在自己的状态上重新算逆, 两者等价. "
      "不过这一点的证明用到了笔记0的恢复精确性, 所以对影子存储的陈述而言, 这不是独立的第二个证明; 独立的是第3条本身, 它讲的是轨迹的终点. "
      "只证了从初始状态出发的版本: 中途状态里已有的待撤项不记录操作本身, 造不出带操作的初始栈.")
   (P "第3条只让一个线程的操作与它的撤销相消. 在演算一侧, 一组fiber的版本已经证明 ("
      (Code "RecoveryGroup.v") "): 可判定的一组fiber都不再安装时, 真实存储在" (Q "≃")
      "下等于跳过这组fiber的全部操作与撤销, 其余照做的影子存储. 组里的fiber可以按任意次序卸载, 与组外的步任意交错, "
      "前提与笔记0中单个fiber的恢复精确性相同 (服务可撤销, 组件表被覆盖), 不要求活性的义务, 静止或者没有失败. "
      "组取全体插件, 就是" (Q "能卸干净") "在恢复一层的说法; 组取一个插件和它的子fiber, 就是" (Q "连同子fiber一起卸掉") ". "
      "按因果一致的读法, 这是让若干线程的操作各自与撤销相消. 它不能由单个fiber的定理对组的大小归纳得到: "
      "那里的影子执行只是存储上的函数, 不是演算的执行, 不能再对它用一次定理. "
      "所以不变式改为: 每个键上, 组内各fiber待撤销的逆按某种保持各自后进先出的交错作用于真实值, 得到影子值; "
      "组内的fiber撤销时, 它最近的逆要越过别的fiber的逆移到最前, 用的正是第2条中的Square Property (同一键上不同fiber的逆可交换). "
      "这条定理也有只在操作发生之后要求撤销独立的版本 (" (Code "RecoveryAfterGroup.v") "), 与" (Note0 "笔记0")
      "中单个fiber的那条对应: 服务一侧换成合流一档的条件 (逆与状态无关, 只在操作之后的状态上撤销独立), 组件表一侧仍只要求被覆盖. "
      "它也可以只对组碰得到的键提要求 (" (Code "RecoveryGroupLoc.v") "), 与" (Note0 "笔记0") "中按fiber的恢复合起来: "
      "组内fiber的组件落在一个可判定的集合里, 只要求这些组件的操作与外来的操作撤销独立, 结论在这些组件可能操作的键之外逐字相等. "
      "一组fiber与" (Q "一个fiber加键集") "这两份证明的逐步保持, 现在是同一个" (Q "一组fiber加键集") "的不变式的实例.")

   (H2. "一致性的几档" #:id "sec-consistency")
   (P (Note0 "笔记0") "的无毛刺定理对应FRP的glitch freedom: 已安装的fiber的上游从不混用同一个键的两个版本 (提供编号); "
      "稳定时, 以及fiber开始对外服务的那一刻, 上游是当前的. 动态软件更新与事务内存的文献要求更强的一致性: "
      "Neamtiu等的事务版本一致性 (TVC) 要求标出的代码块看起来整段运行在同一个版本上; "
      "Guerraoui与Kapałka的opacity要求每个事务, 不论提交, 中止还是仍在进行, 读到的都是某个串行历史上的同一个点; "
      "Drechsler等的线程安全响应式编程要求多个更新同时在途时, 每次计算看到的是某个更新前缀下的状态. "
      "下面把fiber的一段生命 (从" $L-Begin "到它不再安装) 读作事务: 视图是它读的版本, 累加器是它的迹, 到Active算提交, 卸载算中止. "
      "这些定理都对核心演算陈述, 不改规则.")
   ((Theorem #:id "thm-tvc")
    (B "[每段生命只读一个版本]: ")
    "在任何可达状态中, fiber累加器里依赖键上的每个操作, 读的都是视图给这个键记下的编号. "
    "所以同一段生命对一个依赖键的两次操作读同一个编号, 并且这个编号此刻仍是该键的绑定, 拥有者是别的fiber. "
    "这对Loading, Active, Unloading的fiber都成立, 对服务没有任何假设.")
   (P "这是TVC在演算中的形状, 粒度固定为一段生命, 不能由程序员缩小. Unloading的一段成立, 说的是被中止的事务也一致, "
      "这正是opacity比可串行化多要求的部分. 证明的不变式每一步都保持: 依赖键上压入的操作是经视图解析的, "
      "其余的步或者保持视图并保持或缩短累加器, 或者从空累加器重新开始.")
   ((Theorem #:id "thm-serial")
    (B "[在开始加载处串行化]: ")
    "设" $gamma "可达, " (Lab $L-Begin $n) "从" $gamma "走到" (_ $gamma $1) ". 则此刻" $n "的视图" $omega
    "就是它的目标, 其中每个键都在记下的编号下可见 (读到的每个提供都已提交且没有撤回); "
    "并且从" (_ $gamma $1) "起, 只要" $n "一直安装着, 它的视图就一直是" $omega ", " $omega
    "中每个编号仍是该键的绑定, 拥有者不是" $n ", 累加器里依赖键上的每个操作都读" $omega "记下的编号.")
   (P "这里的" (Q "读") "指视图里记下的版本 (提供编号), 不是存储里的值. 操作作用于此刻的存储, "
      "同一个键上别的fiber的操作可以穿插进来, 包括后来失败并被撤销的, 所以在值的层面会读到未提交的写. "
      "值层面的opacity要靠服务的假设 (例如同一个键上的操作两两可交换), 没有证明. "
      "在版本的层面, opacity要的那个点就是这段生命的" $L-Begin ", 提交的, 中止的, 进行中的都一样. "
      "别处让opacity变难的" (Q "读到一个点并一直保持") ", 在这里由卸载的守卫" $held
      "直接给出: 视图存在fiber里, 撤回要等所有读者先卸载.")
   ((Theorem #:id "thm-cut")
    (B "[每个输入在一个切换点生效]: ")
    "设" $gamma "可达, 计数器为" $t ", " (Lab $O-Restart $o) "从" $gamma "走到" (_ $gamma $1)
    ", 之后任意执行到达" (_ $gamma $2) ". 则以下两者之一成立:"
    (Ol (Li $o "仍在卸载旧的一段生命: 它绑定的每个键的编号都小于" $t ", " (_ $gamma $2) "不稳定, 并且" $o "此刻不能再被重启;")
        (Li $o "绑定的每个键的编号都不小于" $t ", 并且此后一直如此."))
    "重置, 插入, 反应中的spawn则立刻切换. 由此, 任一状态中, 任何fiber的上游对" $o
    "的读要么全是旧的, 要么全是新的; 重启之后只要经过一个稳定状态, 此后的读都是新的.")
   (P "由此可以论证一次执行内部的串行次序, 这是论证, 没有形式化: 输入的次序, 一段生命" (Q "看到")
      "一个输入, 前缀, 都没有定义, 也没有把上面几条拼起来的定理; " (Ref "thm-cut") "只管" $o
      "自己绑定的键, 被连带重新加载的下游fiber何时切换没有陈述. 论证如下. 输入按切换点排, 段按" $L-Begin "的时刻排. 切换只发生一次, 也不回退, "
      "所以一段生命恰好看到在它开始之前切换了的输入 (限于它上游够得着的fiber), 并且由" (Ref "thm-serial")
      "整段都不变; 中间隔着稳定状态的两个输入保持先后. 这是线程安全响应式编程的可串行化在演算中的历史形式. "
      "没有覆盖的有两样: 移除 (它改变的是" $o "在不在, 而不是读到哪个编号); "
      "以及状态形式, 即把每段生命的视图与真实的串行执行到达的状态比较, 这要跨执行对应fiber名与编号.")
   (P "最后是当前性. 称视图" $omega (B "新鲜") ", 若它的上游中每个键都在记下的编号下可见, 并且沿途每个提供者都是Active, 目标等于视图. "
      "笔记0只对稳定状态和激活的那一刻说到一层; 新鲜要求整个上游都是当前的.")
   ((Theorem #:id "thm-fresh")
    (Ol (Li "设组件表有秩 (不要上界), 并且没有spawn. 从稳定状态施加一个输入之后, 在随后的生命周期执行中, "
            "fiber开始加载时依据的视图, 以及fiber激活时的视图, 都是新鲜的.")
        (Li "设组件表有秩, 秩有上界 (可以spawn), 不要求程序有界. 从可达状态出发, 不论有多少输入在途, 之前怎样调度, "
            "一个fiber只要在没有别的生命周期步可走的状态上走" $L-Begin ", 它开始加载时依据的视图就是新鲜的. "
            "若调度是" (B "耐心") "的, 即只在没有别的生命周期步可走时才走" $L-Begin ", 执行中开始过的fiber激活时, 它的视图也是新鲜的.")
        (Li "设组件表有秩 (不要上界, 可以spawn). 从稳定状态施加一个输入 (或一次反应) 之后, 在随后" (B "安全")
            "的生命周期执行中 (加载失败的fiber不持有spawn项; 没有加载失败的执行都安全), 不论怎样调度, "
            "fiber开始加载时依据的视图, 以及fiber激活时的视图, 都是新鲜的.")))
   (P "三条都是" (Note0 "笔记0") "中每个fiber至多开始一次的定理的对应: 证明沿用那里的不变式, 在fiber开始时它们给出" (Q "每个Active的fiber目标等于视图")
      ", 键都可见的视图在这样的状态里就是新鲜的. 三条共用一条引理: 在这样的状态上开始加载或激活, 视图就是新鲜的; 各条只需说明调度类保证fiber开始时处在这样的状态. "
      "第1条是第3条的特例: 没有spawn时, 每段执行都安全. "
      "两个输入同时在途, 调度不加限制时, 这一条不成立. 反例 (" (Code "Counterexamples/ReachTwice.v") ") 是一条链" (&cm $E $A $D) ": 先插入" $D ", 再重启" $E "; " $A "的目标已是⊥却还是Active, "
      $D "可以对着它开始加载, 这时视图不新鲜, 随后" $A "离开, " $D "转向重来. 那个调度不耐心: " $D "开始加载时" $A "还能走" (Rule "L-Leave") ". 注意这不是可串行化的反例: "
      "依赖者开始加载时看到的旧实例是Active的, 那是某个输入前缀下的一致视图, 问题在于加载了两次. "
      "FRP的实现按拓扑序传播, 得到的就是新鲜; 在这里起同样作用的是对调度的限制. "
      "第2条中" (Q "开始过") "的前提去不掉: 起点上已经在加载的fiber, 可能在上游变了之后才走完加载.")

   (H2. "与vHarness的对照" #:id "sec-vharness")
   (P "Zhang, Du, Feng, Fu, Xia与Chen的" (I "vHarness: Formally Verifying AI Agent Harnesses via a Microkernel Architecture")
      " (arXiv 2612.20556v1, 2026-12-13, 上海交大IPADS与华为) 把agent harness里有状态的部分收进一个微内核: "
      "用Rust写, 用Verus验证, 编译成Wasm嵌进宿主. 移植到dsh的版本叫veriDSH, 代码在github.com/vharness/veriDSH, 下面看的是提交"
      (Code "ddbd1481e") " (2026-12-24). 论文评测的是dsh 0.2.2-rc.1 (" (Code "66491b05e3") "), 其中的Cordis是"
      (Code "@deepseek-ai/cordis@4.1.0") "; 这个提交已经合并了dsh 0.3.0-rc.4, Cordis是4.2.1.")
   (P "论文有两处直接谈到Cordis. 一处 (§6.2) 说它的证明覆盖了Cordis论文 (Shi, Zhang与Cui的"
      (I "A Programming Paradigm for Spatiotemporal Composability") ") 纸面演算中全部的生命周期, 依赖与效应处置规范, "
      "并且解除了演算里没有验证的假设, 例如无环与堆隔离; 另一处 (§8) 说演算从外部假设依赖图无环, 而vHarness在运行时拒绝成环的插件. "
      "本节回答两个问题: 这些说法站不站得住; vHarness的定理与笔记0, 笔记1的定理是什么关系. "
      "要先说明的是, 仓库里只有编译好的Wasm和压缩过的JS适配层, 没有Rust与Verus源码 (论文说随发表公开), "
      "所以下面关于证明内容的说法都依据论文的叙述, 关于接法的说法依据适配层的代码, 关于行为的说法另有实测 (2026-12-28). "
      "对照用的是veriDSH的分叉点 (" (Code "87df421be") "), 也就是不带内核的同一份Cordis; 脚本与步骤在cordis-rocq仓库的"
      (Code "docs/research/vharness-repro/") "下.")

   (H3. "内核管什么" #:id "sec-vh-kernel")
   (P "内核是每个会话一份的同步状态机, 不做I/O, 不碰消息正文. 宿主每完成一件外部的事调用它一次, "
      "它改自己私有的表, 回答下一步可以做什么, 不许做什么. 表有四张: 任务与配额, 只记消息ID的上下文, "
      "执行一次工具调用的一次性凭证, 以及插件的登记表. 论文的三条保证分别落在上面: "
      (Ol (Li (B "G1") ": 每个工具调用最终恰好配上一个结果或取消标记;")
          (Li (B "G2") ": 工具只在批准之后执行, 凭证绑定轮次与最终的参数字节, 用一次即作废;")
          (Li (B "G3") ": 插件的处置等依赖者都停下以后才进行, 清理按逆序排空; 活动的插件连同活着的提供者构成无环图."))
      "与演算有关的只有G3. 在veriDSH里, 它的接法是在Cordis的" (Code "Fiber") "旁边挂一张由内核管理的影子表: "
      (Code "_reload") "开始时把这个fiber和它这次绑定到的提供者登记进去, " (Code "_unload")
      "开始时先撤回, 等依赖者释放以后经内核排空清理. 谁在什么时候加载, 依赖缺了怎么办, 仍由Cordis原来的TS代码决定. "
      "也就是说, veriDSH没有替换Cordis的调度, 只给它配了一本经过验证的账.")

   (H3. "无环: 前提还是结论" #:id "sec-vh-acyclic")
   (P "两边都说无环, 说的不是同一件事. 在演算里, 无环是一条" (Em "前提")
      ", 对象是组件表里" (Em "声明") "的依赖与spawn. 不会卡住与能卸干净恰好只要它 (" (Link0 "thm-progress" "进展")
      "的前提就是论文定义72的无环); " (Link0 "thm-explain" "不静默失败") " (插件没有运行时说得出原因) 要" (Link0 "def-rank" "有秩")
      ", 没有无穷的生命周期执行还要秩有上界, 对有限的组件表这两条都与无环等价. 没有无环, 这些都不成立; "
      "Cordis不检查依赖环, 成环的声明永远停在PENDING, 不报错 (上游8dece7f与dsh带的Cordis 9e7a095都是如此). "
      "在vHarness里, 无环是G3的一条" (Em "安全不变式") ", 对象是" (Em "处于活动状态") "的插件与活着的提供者.")
   (Tab (HRow "" "演算" "vHarness的G3")
        (Row "无环的对象" "声明的依赖与spawn" "活动插件与活着的提供者")
        (Row "角色" "前提" "结论 (不变式)")
        (Row "用来证明" "活性, 不静默失败, 能卸干净" "卸载不打断还在用的依赖者")
        (Row "声明成环时" "定理不适用; Cordis停在PENDING, 不报错" "论文没有说; 实测同样停在PENDING, 不报错"))
   (P "按适配层的代码推断, 影子图无环几乎是按构造成立的: 边只在" (Code "_reload") "时加入, 而Cordis只对依赖已经齐全的fiber调用"
      (Code "_reload") ", 所以新加的边总是指向已经活动的提供者. 两个互相依赖的插件根本走不到" (Code "_reload")
      ", 影子图里没有它们的边, 它们照旧停在PENDING. README所说的" (Q "内核拒绝依赖环") ", 拒绝的是想加进影子图的环.")
   (P "实测与此相符. 在veriDSH的Cordis上装两个互相依赖的插件, 两个都一直停在PENDING, 没有报错; 依赖自己提供的键的插件也是这样. "
      "两种情形里, 内核都只加过根的那一条边, 而一对正常的提供者与依赖者会让它加三条. 不带内核的分叉点上, 各插件的状态完全相同.")
   (P "所以" (Q "解除了无环假设") "不成立. 演算需要无环, 是因为没有它活性本来就是假的, 任何实现都绕不过去; "
      "能做的是在装入时按声明检查, 并报告是哪个环. EDSL就是这样做的: 链接时对整张组件表查依赖与spawn有没有环, 有环就拒绝. "
      "vHarness证明的是另一条有用的性质, 而声明成环的那一半它没有回答. "
      "另外, §2.2说" (Q "even Cordis's formal calculus suffered reentrant publication and reload races in its shared-heap TypeScript runtime")
      ", 出问题的是Cordis的运行时, 不是演算, 这句话把两者混在了一起.")

   (H3. "定理对照" #:id "sec-vh-thms")
   (P "左列是G3与论文§5.3的端到端性质, 右列是笔记0, 笔记1中最接近的结论.")
   (Tab (HRow "vHarness" "演算" "关系")
        (Row "处置等依赖者停完, 清理按逆序完成"
             (Span (Link0 "thm-outlive" "提供者比依赖者活得久") ", " (Link0 "thm-ordering" "顺序"))
             "同一条性质; 他们证在实现上, 我们证在演算上")
        (Row "排空必然结束" (Link0 "thm-termination" "终止") "他们只证排空这一段会终止")
        (Row "PENDING或已处置的插件存在回到活动的迹" (Link0 "sec-recovery" "恢复")
             "他们给的是存在性的例子, 我们给的是落定时运行当且仅当键都有人提供")
        (Row "描述符带代号, 换代即作废" (Link0 "thm-noreuse" "撤回之后不再使用") "同一思路")
        (Row "超时的处置函数把资源隔离" (Span (Note3 "笔记1") "中外部资源的释放失败") "近似: 都承认释放会失败, 都不静默丢失")
        (Row "G1, G2, 崩溃日志" "&mdash;" "不在演算的范围内")
        (Row "&mdash;" (Link0 "thm-recovery" "卸掉如同没装过") "G3不涉及服务的状态")
        (Row "&mdash;" (Span (Link0 "sec-reach" "波及范围") ", " (Link0 "thm-once" "每个fiber至多开始一次")) "G3不涉及谁跟着重新加载")
        (Row "&mdash;" (Span (Link0 "sec-confluence" "合流") ", 失败如同没装, 撞名, 不静默失败") "不涉及"))
   (P "方法上, 他们把状态拆成已提交的与在途的, 用轮次号让过期的回调成为无操作 (论文的Definition 2), "
      "再对调用序列归纳得到迹包含. 这与" (Ref "sec-twophase") "的" (Q "放弃") ", 以及演算中Unloading这个中间态, "
      "是同一类问题的不同切法: 他们只要求过期的回调不起作用, 我们还要求中途的读者看到一致的视图 ("
      (Link0 "thm-glitch" "无毛刺") ", " (Ref "sec-consistency") ").")
   (P "我们审计第三方插件时发现的几类问题, G3也碰不到. 插件先做效应, 后登记它的逆, 撞名时就泄漏; "
      "内核只管已登记的清理按什么次序执行, 不管插件登记了没有, 登记得对不对. 服务重新加载以后, 插件挂在上面的功能静默消失, "
      "这是服务语义与插件义务的问题, 也在内核的边界之外.")
   (P "实测也是如此. 审计留下50个见证, 在veriDSH的Cordis上重放, 复现46个, 与不带内核的分叉点相同; 少的4个是因为插件用了新版本去掉的"
      (Code "ctx.root") ", 启动不了, 补回这个别名以后两边都是50个. 在完整的veriDSH宿主 (0.3.0-rc.4与rc.5) 上再跑22个缺陷, 与同版本的dsh对照, "
      "只有dsh-free-search一个判定不同: 它停用得太早, 碰上了veriDSH启动期的换装, 等5秒再停用, 两边就一致了.")
   (P "带spawn的组件表上, 一个插件重新加载不止一次的反例出在Cordis调度不耐心, 而veriDSH没有改调度. 两个反例在分叉点上都复现, 在veriDSH上只复现一个. "
      "另一个不再出现, 原因不在调度: 一个正在卸载的插件醒来后要派生子插件, 内核拒绝给已撤下的插件登记, 抛出的异常落在这个插件的启动函数里, 没有人看见. "
      "也就是说, 这条路是被一次静默的拒绝堵住的.")
   (P       "论文统计的" (Q "846个历史状态类bug中架构上避免52.0%") ", 口径是Pi与dsh核心文件的修复提交, 不是插件, 与我们审计的对象不同.")

   (H3. "用Cartwright与Felleisen的框架读" #:id "sec-vh-cf")
   (P "Cartwright与Felleisen的" (I "Extensible Denotational Language Specifications")
      "把计算的结果分成两种: 一个值, 或者一条动作加上挂起的其余计算; 所有动作都上交给顶层的" (B "Admin")
      ", 由它维护资源并回答. 后来的extensible effects沿用这条线, 把处理器称作回答请求的authority.")
   (P "vHarness的内核正是这个形状. 每次调用" (Q "跑到完成, 返回下一步外部动作") " (§4.1), 返回的就是那条动作; "
      "挂起的工具调用放在内核私有的续延槽里, §5.3说用整数下标的表项代替高阶回调闭包, 以便SMT求解, 这就是去函数化. "
      "宿主执行I/O, 再把结果送回, 相当于Admin回答请求后恢复续延. 端到端定理对抽象的宿主模型成立, "
      "相当于程序的指称不依赖Admin的具体实现, 只依赖它守的规矩.")
   (P "但有三处方向与原框架相反, vHarness的技术难点恰好都在这三处:")
   (Ol (Li (B "信任") ": 原框架里Admin可信, 资源由它持有. vHarness里状态和权限都在程序一侧 (内核), Admin (宿主) 不可信. "
           "所以内核要提防Admin出错; 论文对宿主的13条适配规则就是对Admin的假设, 由静态分析和故障注入检查, 没有证明.")
       (Li (B "续延归谁") ": 原框架把续延交给Admin, 由它决定何时恢复, 恢复几次. vHarness只给带代号的句柄: "
           "凭证是只能恢复一次, 并且绑定了参数字节的续延; 取消时轮次推进, 之前捕获的续延全部作废. "
           "G1要求每个续延最终恰好被回答一次, G2要求只恢复仍然有效, 参数未被改动的续延.")
       (Li (B "可扩展性在哪里") ": 原框架可扩展的是语言, 加一种新效应不必改已有的指称. vHarness加一种新动作要改内核, 补证明; "
           "能自由扩展的是宿主一侧的生态, 而那一侧不在证明之内."))
   (P "按这个框架, 插件是程序, Cordis运行时是Admin, 演算是这个Admin的规范, 走的是原来的方向: Admin可信, 第三方插件不可信, "
      "插件要守的规矩就是笔记0的前提. 放到这张图上, " (Ref "sec-vh-acyclic") "的结论就更清楚了: 在veriDSH里, "
      "插件与Cordis调度 (真正解释插件效应的Admin) 都在不可信的一侧, 被验证的内核只是Admin旁边的一本账, "
      "记下Admin做过的决定 (哪个fiber依赖谁, 登记了哪些清理), 卸载时按账上的次序执行. 所以G3讲得到卸载次序与活动图无环, "
      "讲不到卸掉如同没装过, 合流, 波及范围: 这些性质说的是Admin怎样回答请求, 而Admin不在他们的证明之内.")
   (P "两边因此是互补的, 可以叠起来: harness层 (会话, 工具执行) 用vHarness的方向, 可信的程序加不可信的Admin; "
      "插件层用原框架的方向, 可信的Admin (合乎演算的运行时) 加不可信的插件. vHarness保证运行时不越权, 不错配, "
      "演算刻画插件组合起来以后的语义. 两边共同缺的是实现与规范之间的证明: vHarness证了内核, Cordis调度在证明之外; "
      "演算有定理, 真实的Cordis与演算之间只有对拍.")
   (P "源码公开以后要核对的有两件: G3的无环在规范里说的是影子图还是声明 (实际行为已经测过, 见" (Ref "sec-vh-acyclic") "); "
      (Q "覆盖Cordis演算的全部规范") "具体对应哪几条.")

   (H2. "Rocq对应" #:id "sec-rocq")
   (P "文件都在cordis-rocq仓库的" (Code "theories/") "下.")
   (Tab (HRow "本文" "Rocq" "文件")
        (Row (Ref "thm-twophase") (Code "rstep_sim, rrun_reachable, rt_wf, rt_live, rt_recovery, abort_is_divert") (Code "TwoPhase.v"))
        (Row (Ref "thm-reversible") (Code "rews_cofinal, store_loop, store_square, store_cofinal, omission_lpu") (Code "Reversible.v"))
        (Row (Ref "thm-lpu") (Code "Track, Track_step, erase_rews, erase_cofinal, recovery_lpu, shadows_agree") (Code "RecoveryLPU.v"))
        (Row (Span (Ref "sec-reversible") "中一组fiber的恢复") (Code "recoveryN_exact, summary_recovery_group, summary_recovery_group_after")
             (Span (Code "RecoveryGroup.v") ", " (Code "RecoveryAfterGroup.v")))
        (Row (Span (Ref "sec-reversible") "中一组fiber的局部恢复") (Code "recovery_gl, recovery_exact_gl, recovery_gl_from_init") (Code "RecoveryGroupLoc.v"))
        (Row (Ref "thm-tvc") (Code "tvc_step, tvc_reachable, single_version, tvc_bound") (Code "GlitchTVC.v"))
        (Row (Ref "thm-serial") (Code "episode_serial, view_const") (Code "GlitchSerial.v"))
        (Row (Ref "thm-cut") (Code "restart_cut, fresh_cut, restart_uniform, restart_settled") (Code "GlitchCut.v"))
        (Row (Span (Ref "thm-fresh") "共用的引理") (Code "fresh_of, fresh_begin_of, fresh_done_of") (Code "GlitchFresh.v"))
        (Row (Span (Ref "thm-fresh") "第1条") (Code "dinv_safe, fresh_begin, fresh_done") (Code "GlitchSafe.v"))
        (Row (Span (Ref "thm-fresh") "第2条") (Code "fresh_begin_stuck, fresh_begin_patient, fresh_done_patient") (Code "GlitchPatient.v"))
        (Row (Span (Ref "thm-fresh") "第3条")
             (Code "fresh_begin_safe, fresh_done_safe, fresh_begin_react_safe, fresh_done_react_safe, fresh_begin_nofail, fresh_done_nofail")
             (Code "GlitchSafe.v"))
        (Row (Span (Ref "thm-fresh") "之后的反例") (Code "twice_not_fresh") (Code "GlitchFresh.v")))
   (P "这些文件不依赖任何公理.")
   ))
