#lang racket
(provide dsh5.html)
(require SMathML)
(define (Rule str) (Mi str))
(define $L-Step (Rule "L-Step"))
(define $L-Undo (Rule "L-Undo"))
(define $L-Divert (Rule "L-Divert"))
(define $held (Mi "held"))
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
  (apply A x* #:attr* '((href "dsh3.html"))))
(define dsh5.html
  (TnTmPrelude
   #:title "deepseek harness笔记5"
   #:css "styles.css"
   (H1. "deepseek harness笔记5")
   (P (Note0 "笔记0") "给出了核心演算和它的汇总定理, 笔记1到笔记4是在核心之外加的扩展. "
      "本文收集之后对核心本身得到的结果. 它们不改规则, 也不加扩展, 而是把已有的不变式再推进一步, "
      "或者把演算放进相邻领域的框架里对照: 静态检查, 会话类型, 结构化并发, 组件模型, 可逆计算. "
      "每一节都是一个独立的Rocq文件, 笔记0的定理都不依赖它们 (" (Note1 "笔记1")
      "中可选依赖与交集生命期的进展改用了第2节的引理). 术语和记号沿用笔记0, 对应关系见" (Ref "sec-rocq") ".")

   (H2. "组件的义务由检查给出" #:id "sec-provcheck")
   (P "汇总定理的合流层要求每个组件" (B "完整提供") ": 程序每条到达结束的路径都提供它可能提供的全部键. "
      "此外还有两种失败是组件自己造成的: 重复提供或提供未声明的键 (冲突), 以及在提供之前操作自己的键 (解析不到). "
      "这三样原先都留给组件自己负责. 现在用一个对程序的语法判断一起代替它们, 逐个组件检查.")
   ((Definition #:id "def-provok")
    "程序" (B "通过检查") ", 是指它记着已经提供的键, 并且: 每个操作都作用在声明的依赖或已经提供的键上; "
    "每次提供的都是声明过, 还没有提供过的键; 只有声明的键都已提供, 才能走到结束. 判断对操作的每一种结果都要成立.")
   ((Theorem #:id "thm-provok")
    (Ol (Li "程序都通过检查的组件表是完整提供的, 所以汇总定理的合流层可以用检查代替完整提供这条假设.")
        (Li "沿每一次执行, 每个加载中的fiber剩下的程序, 对它的累加器已经提供的键仍然通过检查.")
        (Li "所以在任何可达状态上, 加载的一步以冲突失败, 只会发生在spawn (冲突的对象是别的fiber, 与调度有关); "
            "以解析不到失败则从不发生: 自己的键在操作之前已经提供, 声明的依赖由视图解析, "
            "而良构性保证已安装的fiber视图中的每次提供都还有绑定, 即使目标已经离开了这个视图.")))
   (P "EDSL的分析器对组件程序的有限展开做同样的检查, 并补上了" (Q "provide之前使用自己的键") "一项. "
      "两者的区别在于这里的判断对操作的每一种结果量化.")

   (H2. "无死锁是一条引理的实例" #:id "sec-waits")
   (P "笔记0中" (Q "静止即稳定") "的证明里埋着一次沿秩的归纳. 把这次归纳拆出来, "
      (Q "卸载从不死锁") "就成了一条不知道任何规则的引理的实例.")
   ((Definition #:id "def-waits")
    "卸载中的fiber " $n (B "等待") "已安装的fiber " $m ", 是指下面两种情况之一: "
    $m "解析着一次提供, 而这次提供的提供项还在" $n "的累加器里 (这正是守卫" $held "等的客户引用); "
    "或者" $m "是" $n "的子fiber, 对应的spawn项还在那里.")
   ((Theorem #:id "thm-waits")
    (Ol (Li "被等待的fiber秩更高, 所以等待沿一个良基的序上升. 对客户引用这种情况, 这就是把论文的原则5写成不变式: "
            "一个绑定唯一的所有者引用是它的提供项, 每个客户引用都来自秩更高的fiber.")
        (Li "在静止的状态里, 还有东西要撤销的卸载中的fiber, 一定在等待某个目标已经消失的fiber.")
        (Li "若一个集合里每个元素都等待集合里另一个秩更高的元素, 这个集合就是空的.")
        (Li "由这三条重新得到笔记0的" (Q "静止即稳定") ".")))
   (P "第3条就是按优先级证明无死锁的论证 (Kobayashi, Padovani), 在这里只陈述一次. "
      "会话类型文献对演算最有用的正是这种证明技术, 而不是给服务操作加协议.")

   (H2. "执行的结构" #:id "sec-structured")
   (P "下面三条都是已有不变式的推论, 不对服务加任何假设. 它们是拿演算与结构化并发, 监督树比较时可以直接引用的陈述.")
   ((Theorem #:id "thm-structured")
    (Ol (Li (B "生命期嵌套") ": 已安装的fiber的父fiber, 以及它视图中每次提供的提供者, 都已安装. "
            "所以生命期沿父子边嵌套, 也沿依赖边嵌套, 整体是一个有向无环图, 不是树. "
            "一个名字一旦消失就不再回来, 所以父fiber弹出子fiber的spawn项之后, 撤销下面的项时子fiber已经永远消失, "
            "这就是nursery的LIFO嵌套.")
        (Li (B "失败局部") ": 加载中的fiber失败的那一步不改任何绑定, 不改别的fiber, 也不改任何fiber的目标, "
            "因为加载中的fiber从未可见. 之后卸载它 (撤销, 收尾) 也不改任何目标; 让一个子fiber退出, 只改这个子fiber的目标. "
            "所以失败只经它让退出的子fiber, 再沿那些子fiber自己的步, 影响别的fiber.")
        (Li (B "归因链") ": 在稳定的状态里, 每个没有失败却停在Inactive的fiber都有一条有限的原因链: "
            "它声明的某个键没有在场的fiber提供, 或者由失败的fiber提供, 或者由一个秩更低, 因自己的原因停在Inactive的fiber提供. "
            "在完整提供之下这条链是完整的: 没有别的原因.")))
   (P "第2条对应Cordis监督的one_for_one; 依赖者的重启 (沿依赖边的rest_for_one) 交给目标完成, 见"
      (Note1 "笔记1") "的监督者. 第3条回答" (Q "这个插件为什么没有运行") ". EDSL的运行时据此输出诊断, "
      "对真实Cordis上的dsh插件则由检查器静态给出.")

   (H2. "静态预测哪些fiber最终Active" #:id "sec-predict")
   (P "笔记0的合流说, 在稳定且没有失败的状态里, fiber是Active当且仅当它声明的每个依赖都由Active的fiber提供; "
      "秩使这个不动点方程只有一个解. 沿秩递归就能把这个解算出来, 以秩的上界为步数. "
      "预测的只是控制层, 即哪些fiber Active, 不包括服务存储的内容.")
   ((Theorem #:id "thm-predict")
    (Ol (Li "在任何稳定且没有失败的状态里 (允许spawn), fiber是Active当且仅当预测对它的组件说是, "
            "预测读的是在场组件的列表.")
        (Li "从某个状态出发, 不含spawn的生命周期执行里, 这个列表就是起点上没有被移除的fiber的组件, "
            "所以结局在执行之前就由起点确定.")))
   (P "含spawn时, 最终在场的子fiber取决于操作的结果, 所以只有第1条适用; 两条都要求没有失败, 失败不在预测之内. "
      "检查器按真实宿主的服务图预测了28个插件, 再装到真实的Cordis上对照, 可以比较的25个全部一致.")

   (H2. "恢复: 依赖者对提供者不需要独立性" #:id "sec-recdep")
   (P "笔记0的恢复精确性要求, 两个fiber可能在同一个键上执行的每一对操作都撤销独立. "
      "细看证明, 独立性只在两处用到: 一个fiber待执行的逆要挪过别的fiber在同一绑定上的操作, 或者挪过别的fiber在那里的撤销.")
   ((Theorem #:id "thm-recdep")
    "有一类操作对在这两处从不相遇: " $n "声明这个键 (它的逆撤销的是对它解析的那次提供的操作), 而对方提供这个键. "
    "提供者只在加载中操作自己的提供, 那时还没有人解析它; 它只在没有人解析时才撤销 (守卫" $held
    "). 所以把这类操作对从撤销独立的要求里去掉, 恢复精确性照样成立.")
   (P "换成服务的话说: 依赖者在提供者的服务上的操作, 不必与提供者自己在上面的操作撤销独立. "
      "以登记表为例, 插件可以用提供者启动时也登记的名字登记. 反方向仍然需要独立性: "
      "影子存储保留依赖者的操作而略去提供者的, 所以提供者的逆要挪过依赖者的操作. "
      "原先预期两个方向都能由嵌套推出, 实际只有这一个方向可以. 运行期的反应也是普通的fiber, 由同一个论证覆盖.")

   (H2. "卸载之后没有要迁移的状态" #:id "sec-nomig")
   (P "动态软件更新要把旧版本的状态迁移到新版本. 核心演算里没有可迁移的东西:")
   ((Theorem #:id "thm-nomig")
    "设程序有界, 组件完整提供, 并且" (Note0 "笔记0") "恢复精确性的服务假设成立: 所有服务操作良好 (特别是带见证), "
    "可能相遇的操作对撤销独立. 则从初始状态出发, 卸载中的提供者撤回一次提供 (对它的提供项走" $L-Undo ") 时, 这个绑定的状态在等价意义下就是创建时的初始状态.")
   (P "到那时, 这个绑定上的每个操作都已撤销: 依赖者的, 因为守卫" $held "等它们卸载; 提供者自己的, "
      "因为它们在累加器中压在提供项之上, 按后进先出先弹出. 证明只用到一条新的不变式: "
      "fiber的操作项要么指向它的视图为这个键解析的那次提供 (声明的键), 要么指向同一个累加器中更下方的一次提供 (自己的键). "
      "要做状态迁移的扩展 (卸载时保留一部分持久状态, 升级时把它交给新版本) 可以从这条定理出发: "
      "能活过卸载的东西, 一定在演算所跟踪的效应状态之外. "
      "反过来, 定理只说这个服务的状态在它自己的等价关系下回到初态; 新版本换了状态空间或等价关系时怎样对应, "
      "以及演算之外的状态, 都不在它的范围内.")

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
      ", 不是演算的一步. " (Note3 "笔记3") "中外部资源的异步获取也按这个办法处理: 回答到达之前fiber既不转向也不重启.")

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
      "影子存储算的, 正是去掉" $n "的步之后那条因果等价的轨迹的终点. "
      "还没有做的是把演算的" $L-Step "与" $L-Undo "投影到这个迁移系统上, 由此给出恢复精确性的第二个证明.")

   (H2. "Rocq对应" #:id "sec-rocq")
   (P "文件都在cordis-rocq仓库的" (Code "theories/") "下.")
   (Tab (HRow "本文" "Rocq" "文件")
        (Row (Ref "thm-provok") (Code "provok_total, provinv_reachable, checked_no_self_fail, summary_confluence_checked, summary_static_checked") (Code "ProvCheck.v"))
        (Row (Ref "thm-waits") (Code "waits_above, client_above, blocked_waits, rank_progress, quiet_settled_by_waits") (Code "Waits.v"))
        (Row (Ref "thm-structured") (Code "installed_closed, gone_forever, popped_child_gone, fail_step_local, unload_local, retire_local, blame_chain, blame_chain_reachable") (Code "Structured.v"))
        (Row (Ref "thm-predict") (Code "predict_settled, predict_static") (Code "Predict.v"))
        (Row (Ref "thm-recdep") (Code "loadfree_step, shift_ok_dep, comm_ok_dep, recovery_dep, recovery_from_init_dep, summary_recovery_dep") (Code "RecoveryDep.v"))
        (Row (Ref "thm-nomig") (Code "opsrc_step, opsrc_reachable, withdraw_no_items, withdraw_initial, withdraw_initial_reachable") (Code "NoMigration.v"))
        (Row (Ref "thm-twophase") (Code "rstep_sim, rrun_reachable, rt_wf, rt_live, rt_recovery, abort_is_divert") (Code "TwoPhase.v"))
        (Row (Ref "thm-reversible") (Code "rews_cofinal, store_loop, store_square, store_cofinal, omission_lpu") (Code "Reversible.v")))
   (P "这些文件不依赖任何公理.")
   ))
