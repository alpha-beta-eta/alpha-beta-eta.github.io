#lang racket
(provide dsh3.html)
(require SMathML)
(define App (&split 2))
(define (Rn str)
  (Mi str #:attr* '((mathvariant "normal"))))
(define $simeq (Mo "&simeq;"))
;marks
(define $EUser (Rn "EUser"))
(define $EOp (Rn "EOp"))
(define $EUnresolved (Rn "EUnresolved"))
(define $EConflict (Rn "EConflict"))
(define $Inactive (Mi "Inactive"))
(define (Inactive z) (app $Inactive z))
(define $ok (Rn "ok"))
(define $target (Mi "target"))
(define (&target n) (app $target n))
(define $world (Mi "world"))
(define $rep (Mi "rep"))
;rules
(define (Rule str) (Mi str))
(define $O-Insert (Rule "O-Insert"))
(define $O-Reset (Rule "O-Reset"))
(define $O-Dispose (Rule "O-Dispose"))
(define $O-React (Rule "O-React"))
(define $L-Begin (Rule "L-Begin"))
(define $L-Divert (Rule "L-Divert"))
(define $L-Undo (Rule "L-Undo"))
(define $L-Step (Rule "L-Step"))
(define $V-Clear (Rule "V-Clear"))
(define $Q-Insert (Rule "Q-Insert"))
(define $Q-Cancel (Rule "Q-Cancel"))
(define $L-Admit (Rule "L-Admit"))
(define $R-Fail (Rule "R-Fail"))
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
(define (Note2 . x*)
  (apply A x* #:attr* '((href "dsh2.html"))))
(define dsh3.html
  (TnTmPrelude
   #:title "deepseek harness笔记3"
   #:css "styles.css"
   (H1. "deepseek harness笔记3")
   (P (Note0 "笔记0") "的核心模型里, 错误只有一个去处: fiber带着错误标记" $xi "进入Unloading, 撤销完停在"
      (Inactive $xi) ", 之后只能由编排者的" $O-Reset "清除. 错误标记有四种:")
   (Tab (HRow "标记" "来源" "由什么决定")
        (Row $EUser "程序走到失败" "程序")
        (Row $EOp "服务操作被拒" "服务状态, 而服务状态可能与调度有关 (同名登记, 谁先谁成功)")
        (Row $EUnresolved "操作的键解析不到提供: 在提供之前操作自己的键, 或依赖当前的绑定已不是视图中记下的那一个" "程序, 以及视图是否过时")
        (Row $EConflict "提供的键已被绑定或未经声明, 或spawn的子组件与在场的fiber冲突" "spawn的检查与调度有关"))
   (P "保持性, 顺序, 恢复精确性, 终止, 进展对含失败的执行照样成立; 但合流的所有版本都以终态"
      (Em "没有失败的fiber") "为前提, 因为有的失败与调度有关. 核心还没有外部读取及其失败, "
      "外部资源及其释放失败, 也没有" (Q "稍后可以") "的接纳: 与已被请求移除但还没有移除的fiber冲突时, 核心直接拒绝插入.")
   (P "本文把这些放进演算. 取舍按五条原则:")
   (Ol (Li (B "失败由程序与输入决定, 不由调度决定") ": 同样的程序, 同样的编排输入与外部结果, "
           "哪些fiber失败, 带什么标记, 与调度无关. 合流因此可以把失败包括进来.")
       (Li (B "暂时的障碍是等待, 不是失败") ": 一定会消失的障碍让fiber等; 只有不会自行消失的条件才是失败.")
       (Li (B "失败是局部的, 受管状态上的撤销不失败") ": 失败不传给父fiber和依赖者; 撤销一定走完; "
           "服务状态上的逆是全函数. 能失败的只有程序, 服务操作, 外部读取, 外部资源的释放.")
       (Li (B "失败可归因") ": 错误标记说明原因; 没能释放的外部资源有记录.")
       (Li (B "保守") ": 不出错时就是核心."))
   (P "做法与" (Note1 "笔记1") ", " (Note2 "笔记2") "相同: 每一部分都把扩展的每一步归约为核心的一步, "
      "核心不改, 并给一条保守性定理. " (Ref "sec-subst") "说明, 把一个插件换成外界看不出区别的写法 (可替换性), "
      "在这些演算里照样不被别的插件察觉. 形式化在cordis-rocq仓库的" (Code "errors/theories/")
      ", 对应关系见" (Ref "sec-rocq") ".")

   (H2. "失败只对它所在的视图有效" #:id "sec-view")
   (P "合流要包含失败, 离不开一条新规则. 看两个调度:")
   (Ul (Li "调度A: fiber " $n "在视图" $w_1 "下加载, 按它读到的值失败; 之后它的一个依赖被重新提供, 目标变成" $w_2
           ". " $n "仍停在失败.")
       (Li "调度B: " $n "等到" $w_2 "出现才开始加载, 成功."))
   (P "编排输入相同, 终态不同. 失败本身由程序决定, 但" (Em "失败一直留着") "这件事取决于调度. Cordis正是这样: "
      "依赖变化不会让FAILED的fiber重新加载, 失败只由" (Code "update()") "一类的编排清除.")
   ((Definition #:id "def-vclear")
    (B "失败按视图记录") ". 状态多记下每个失败的fiber卸载时所在的视图. 新的生命周期规则" (App $V-Clear $n)
    ": 若" $n "失败, 而" (&target $n) "已不是记下的那个视图, 就清除失败, " $n "回到" (Inactive $ok)
    ". 它就是核心的" (App $O-Reset $n) ", 只是由运行时而不是编排者发起.")
   (P "视图记的是提供的编号, 依赖被重新提供就是新的编号, 所以" (Q "目标不再是那个视图")
      "就是" (Q "某个依赖换了一次提供, 或者被撤回") ". 而在同一视图下重试, 仍然只能靠编排者的" $O-Reset ".")
   ((Theorem #:id "thm-vfail")
    (Ol (Li "扩展的每一步都是核心的一步, 所以可达状态都良构, 笔记0的顺序性质都成立.")
        (Li "失败的fiber只由卸载完毕的一步产生, 并且每个失败的fiber都记有视图.")
        (Li (B "进展") " (组件表有秩, 秩有上界): 静止的可达状态是稳定的, 并且每个失败的fiber都是在当前目标下失败的.")
        (Li (B "终止") ": 生命周期步 (核心的加上" $V-Clear ") 不会无限进行.")))
   (P "终止不能直接沿用核心的结论: " $V-Clear "之后fiber会重新加载, 工作量增加, 而核心的度量把失败的fiber记得几乎为零. "
      "新的度量只在三处与核心不同: 视图过时的失败fiber记为比有同样目标的" (Inactive $ok)
      "多一步; 视图过时且带错误卸载中的fiber, 记为撤销项与收尾之和, 再加上同样的量; 目标已转向的加载中的fiber比核心多1 "
      "(它现在可能以过时的失败结束, 比转向多走一步). 成立的原因与核心相同: 失败的视图过时, "
      "只能是更低秩的提供者换了一次提供, 而那一步已经让更低秩的度量下降.")
   ((Example #:id "ex-vfail")
    "Rocq中计算了一个例子: 同样的编排输入, 核心里一种调度让依赖者永久失败, 另一种让全部fiber都成为Active; 加上" $V-Clear
    ", 前一种继续走下去, 终态与后一种在重命名意义下一致 (例子比较的是依赖者与新提供者的状态和服务的内容). "
    "那里依赖者的失败来自服务操作被拒 (" $EOp "): 旧提供者的状态里名字已被占用.")
   (P (B "过时的加载不记失败.") " 还有一条更强的规则: 加载中的fiber在目标已经转向时走到失败, 不记错误标记, "
      "按" $L-Divert "进入卸载. 照" (Ref "def-vclear") ", 过时的失败记下之后, 下一步就可以由" $V-Clear
      "清除; 这条规则让错误标记一次也不出现 (两者终态相同, 这是推理, 没有定理把两个扩展联系起来). Cordis在这里做对了: 被取代的加载失败时只记日志, 不置错误. "
      "这个扩展的每一步也是核心的一步 (标签相同, 或以转向代替一步), 安全, 进展, 终止都可以从核心沿用; "
      "加载以失败结束, 只发生在目标仍是这次加载所依据的视图时.")

   (H2. "合流包含失败" #:id "sec-fconf")
   (P "失败可以按决定它的因素分类:")
   (Tab (HRow "类别" "例子" "处理")
        (Row "程序决定" "程序走到失败; 对本fiber独占的状态的操作被拒" "进入合流")
        (Row "输入决定" (Span "外部读取失败 (" (Ref "sec-async") "); 外部资源释放失败 (" (Ref "sec-resource") ")") "外部结果是输入的函数, 进入合流")
        (Row "调度决定" "失败留在过时的视图上; 加载中途转向时失败与转向的竞争; 同名登记谁先谁赢; spawn冲突"
             (Span "前两种由" (Ref "sec-view") "的规则消除, 后两种由静态义务消除")))
   ((Definition #:id "def-fobl")
    "与核心的合流相比, 前提多三条."
    (Ol (Li (B "相遇的操作不拒绝") " (服务): 对两个fiber可能在同一个键上执行的操作" $a ", " $b ", 若" $a "和" $b
            "在" $x "上都成功, 则" $b "在" $a "之后仍成功. 核心的交换性允许对称的拒绝 (同名登记), "
            "那时失败由调度决定. 与对方无关的拒绝 (例如始终被拒的操作) 仍然允许.")
        (Li (B "提供有序") " (组件): 程序只提供声明过的键, 每条路径上每个键至多一次.")
        (Li (B "spawn不冲突") " (组件): 对提供键的子组件" $c^ ": 它提供的键与其他任何组件不交; "
            "它不可由编排者插入; 只有一个组件spawn它; 这个组件自己提供键 (所以同一时刻至多一个fiber); "
            "每条路径上至多spawn它一次. 不含spawn时这一条平凡成立.")))
   (P "不再需要的是核心合流的前提" (Q "终态没有失败的fiber") ". 第3条为什么足够: 冲突的在场fiber只能是" $c^
      "的fiber; 它不是根; 它的父fiber运行spawn " $c^ "的唯一组件, 而这个组件只有一个fiber, 就是正在加载的这个; "
      "前一次加载spawn的子fiber在这个fiber卸载完之前都已移除, "
      "于是" $c^ "已经出现在本次加载的理想轨迹中, 与" (Q "至多一次") "矛盾. "
      "就仓库里已有的服务而言, 登记表违反第1条, 贡献模型则从不拒绝, 所以失败合流实际覆盖的是" (Q "程序按读到的值失败")
      "与外部的拒绝.")
   (P "证明沿用笔记0的理想轨迹. 组件在依赖的初始状态" $rho "下" (B "理想失败")
      ", 指它的某条理想轨迹停在失败点: 程序失败 (标记" $EUser "), 操作的键解析不到 (" $EUnresolved
      "), 操作在理想状态上被拒 (" $EOp "). " $EConflict "不是理想失败点, 由第2, 3条义务排除. "
      "理想失败与理想地走到结束互斥, 只取决于" $rho "在依赖上的取值; 一条理想轨迹只有一个失败点, 所以标记也由此决定.")
   (Ul (Li (B "实际被拒即理想被拒") ": 照核心的证明, 实际状态是初始状态, 本fiber的操作, 再加别的fiber可能相遇的操作; "
           "第1条义务保证理想上成功的操作在相遇的操作之后仍成功.")
       (Li (B "每种失败都是理想失败, 标记相同") ": 加载的一步以标记" $xi "失败, 则以" $xi "理想失败.")
       (Li (B "静止状态") ": 失败的fiber记下的视图就是当前目标, 在它下面以所带的标记理想失败; "
           "Active的fiber在当前目标下理想地走到结束.")
       (Li (B "跨两次执行") ": 沿秩归纳, 依赖由同样的Active fiber以同样的理想轨迹提供, 于是看到同样的初始状态, "
           "理想失败与否相同, 标记也相同."))
   ((Theorem #:id "thm-fconf")
    "设组件表有秩 (秩有上界) 且相遇受控, 满足" (Ref "def-fobl") ", 服务满足可合流规格; 不要求程序有界, 也不要求组件完整提供."
    (Ol (Li (B "控制层与服务状态") " (不spawn): 从不经运行期反应可达的状态出发, 两次只走生命周期步 (含"
            $V-Clear ") 的执行最终静止时, 失败的fiber相同, 两边都失败的fiber标记相同, "
            "并且它们记下的两个视图在依赖上解析到相同的初始状态. 此外, fiber集合, 组件, Active集合, 每个键的提供者相同; "
            "每个绑定的服务状态" $simeq ".")
        (Li (B "含spawn") ": 起点还满足笔记0含spawn合流的不变式, 并且到达起点的前缀只插入可插入的组件时, 两个终态在重命名意义下一致, "
            "失败的fiber也对应, 标记相同.")
        (Li (B "与编排交错") ": 从初始状态出发, 两次执行的输入留下相同的存活组件, 顺序相同, 只插入可插入的组件, "
            "则静止的终态在重命名意义下一致, 失败的fiber也对应, 标记相同; 同样的输入任意交错; "
            "任何历史的终态都与只按顺序插入存活组件的执行一致.")))
   (P "几点说明. 视图里的提供编号随调度不同, 字面相等不成立, 所以" (Q "在同样的视图下失败")
      "只能陈述为" (Q "在依赖上解析到相同的初始状态") "; 含spawn时没有比较视图, spawn出的fiber的视图要沿规范名对应, 还没有做. "
      "第2条的起点不变式与核心的含spawn合流相同, 不能由可达性卸下: 处置一个spawn出的子fiber (" $O-Dispose
      "不限于根) 会破坏它, 而只处置根的编排 (第3条) 保持它. 第1, 2条的起点都不经运行期反应, 与核心一致.")
   (P "笔记0中两条派生的说法也随第3条去掉了" (Q "终态没有失败的fiber") ": 插入与处置相同的两段历史, 不论中间有哪些重启与重置, "
      "静止的终态在重命名意义下一致 (重启不留痕迹); 插入一个可插入的组件再处置它, 与没有插入一致. 失败的fiber两边对应, 标记相同.")
   ((Example #:id "ex-fconf")
    "为了确认这些定理不是空真的 (相遇不拒绝与spawn的义务会不会逼出" (Q "没有失败") "), Rocq中有两个实例. "
    "一个服务状态是布尔值, 唯一的操作只读; 提供者提供" (Code "true") ", 依赖者读到" (Code "true")
    "就失败. 第1条的全部前提都成立, 结论推出依赖者在每一个到达静止的调度中失败. "
    "另一个父组件提供键之后spawn一个立即失败, 也提供键的子组件; 第2条的全部前提都成立, 子fiber停在"
    (Inactive $EUser) ", 每个静止的调度都与算出的一致.")

   (H2. "接纳: 等待而不是失败" #:id "sec-queue")
   (P "cordis#358: 重载提供者时, 旧实例还在卸载, 新实例永久FAILED. Cordis插入时不检查冲突, 冲突在"
      (Code "provide") "时才发现, 那时已经带着部分效应, 而且失败之后不重试. 我们先把这种做法写成一个扩展, "
      "它不是设计, 只用来说明问题: 插入P, 插入依赖者D, 移除P后不等落定再插入P. 编排输入相同, 只有生命周期步的先后不同: "
      "新P先加载时停在" (Inactive $EConflict) ", D停在Inactive, 两者都不能再开始; "
      "旧P先被移除时全部fiber都成为Active. 新P的依赖为空, 目标从未改变, 所以" (Ref "sec-view")
      "的规则救不了它: 这是接纳的问题, 不是时机的问题. 同一时刻核心直接拒绝这次插入, 编排者得不到" (Q "稍后可以") "的信号.")
   (P "核心中组件静态声明提供的键, 插入时拒绝与在场fiber冲突的组件. 这个设计是对的: 单一提供者由构造保证, "
      "依赖是否无环可以静态判定. 问题只在于" (Q "在场") "包括已被请求移除但还没有移除的fiber.")
   ((Definition #:id "def-queue")
    (B "接纳队列") ". 状态多一个队列, 元素是票据与组件. 排队的组件还不是fiber."
    (Ul (Li (B $Q-Insert) ": 组件不可由编排者插入, 与某个" (Em "未被请求移除") "的fiber冲突, 或与队列中的某个组件冲突, 就拒绝; 否则进入队尾, 得到票据.")
        (Li (B $L-Admit) " (生命周期规则): 队首的组件与在场的fiber都不冲突时, 把它插入, 这时才分配名字, 与核心的" $O-Insert "完全相同.")
        (Li (B $Q-Cancel) ": 编排者凭票据撤回排队中的组件.")))
   (P "与已被请求移除的fiber冲突一定会消失 (这样的fiber终将被移除), 所以是等待; 与未被请求移除的fiber冲突不会自行消失, "
      "排队还会让两者争抢, 所以拒绝. 排队发生在fiber存在之前, 没有任何效应, 这是静态声明提供的键带来的好处. "
      "先进先出让接纳的顺序由输入决定 (名字仍取自共享的计数器, 随调度不同, 所以合流照旧在重命名意义下陈述).")
   ((Theorem #:id "thm-queue")
    (Ol (Li "每一步或者不改核心状态, 或者是核心的一步; 每次执行对应一次核心执行, 名字一致, 不需要重命名. 安全性由此得到.")
        (Li (B "终止") ": 生命周期步 (核心的加上" $L-Admit ") 不会无限进行 (队列长度与核心度量的字典序).")
        (Li (B "进展") ": 设组件表有秩, 秩有上界, spawn出的组件不提供任何可插入组件提供的键. 则队列两两不交, 不与未被请求移除的fiber相交; "
            "静止的可达状态队列为空.")))
   (P "第3条的理由: 静止时核心状态稳定, 稳定状态中没有被请求移除的fiber; 队首只可能被未被请求移除的fiber挡住, 而不变式排除了这一点. "
      "对#358的序列, Rocq算出新提供者排队, 旧fiber移除之后接纳, 全部fiber都成为Active; "
      "从请求新提供者的那个状态出发穷举全部接纳与生命周期步, 只有一个终点, 就是这个结果. "
      "到达那个状态之前的步骤是固定的一种交错, 所以这是对这个前缀的结论, 不是对全部调度的定理.")
   (P (Note2 "笔记2") "的键的卫生从另一个方向在不同实例之间消除了#358: 键带实例, 插入不因键冲突, 导出名只算Active的候选, 旧提供者卸载中就不再是候选. "
      "但同一实例重新插入时, 实例id仍被正在卸载的旧fiber占用, 插入被拒绝; 这种情形仍要这里的排队. "
      "两者针对的是不同的设计: 这里保留核心" (Q "每个键一个提供者") "的静态检查, 那里放弃全局的键.")

   (H2. "确定的外部读取" #:id "sec-async")
   (P "程序多一个外部读取: 发出请求" $e ", 按回答继续, 外部拒绝时失败. 它不碰服务状态, 不进累加器. "
      "需要外部数据的服务操作写成" (Q "读取之后跟一个操作, 外部数据作为操作的参数") ".")
   ((Definition #:id "def-world")
    "外部世界建模为" (&: $world (&-> (Mi "组件") (Mi "请求") (Mi "回答或拒绝")))
    "; 一次运行中, 同一个组件的同一个请求得到同一个回答.")
   (P "这里有两处取舍. 世界不读视图: 程序对视图的依赖要经过服务操作的结果才能进入程序, 而请求本身可以由这些结果构造 "
      "(先读配置, 再按配置里的路径请求文件), 所以" (Q "同样的依赖, 同样的结果") "已经由" (Q "同样的请求, 同样的回答")
      "覆盖. 重新读取外部世界由编排者完成: 移除旧组件, 插入带新世界的组件, 与核心对配置变更的建模相同; "
      $O-Reset "保持核心的含义.")
   (P "于是扩展不是新的演算: 把每个读取按世界展开就得到核心程序, 组件表是普通的核心组件表, "
      (Em "凡是对任意核心组件表陈述的定理 (核心的, 以及本文各节的) 都对它成立") ". 组件的一部分义务可以写在扩展程序上, 对任何世界成立: "
      "有界 (读取不计步; 终止已不需要它), 走到结束的路径提供声明的键, spawn与秩. 失败合流另需的" (Ref "def-fobl")
      "的第2, 3条与服务的规格没有提升: 服务的规格看展开之后的程序里有哪些操作, 随世界变化, 要对展开之后的表逐个世界验证. "
      "合流说的是相同输入的执行, 世界是输入之一.")
   ((Theorem #:id "thm-kind")
    (B "外部失败的归因") ". 展开之后, 外部拒绝与程序自己的失败在核心状态里都是" $EUser
    ". 区分放在扩展程序的理想轨迹上做: 一个组件在展开之后的表中理想失败, 当且仅当它的扩展轨迹停在被拒的读取, "
    "程序失败或操作失败上, 而且恰好是其中一种; 种类只取决于" $rho "在依赖上的取值.")
   (P "配合" (Ref "thm-fconf") "对静止状态的刻画, 静止状态中每个失败的fiber都有唯一的失败种类, 运行时可以据此报告. "
      "不含spawn时, 两次运行中失败的fiber看到的" $rho "在依赖上相同, 所以种类也相同 (这一步没有单独陈述成定理); "
      "含spawn时只证了标记相同.")
   (P (B "只替换回答变了的组件.") " 按上面的读法, 外部世界变了 (例如配置文件改了), 编排者要把每个组件换成按新世界构造的版本. "
      "EDSL的运行时的" (Code "reconfigure") "只重问记下的请求, 只替换回答变了的组件, 其余照常运行. 这与全部替换一致, 不过世界并不出现在下面的定理里.")
   ((Theorem #:id "thm-reconf")
    "给每个存活的根组件" $c "一个新版本" (App $rep $c) ", 并把其中一些组件标为变了, 只要求没标为变了的组件就是它自己的新版本."
    (Ol (Li "只替换标为变了的组件所留下的存活组件, 是全部替换所留下的存活组件的一个排列.")
        (Li "设组件表有秩且相遇受控, 服务可合流. 两种做法的执行都最终静止且不含失败的fiber时, "
            "终态在重命名意义下一致 (经" (Note1 "笔记1") "中顺序不限的编排合流), 并与从头只插入新版本的执行一致.")
        (Li "两个世界对程序可能发出的每个请求回答相同时, 程序按两者展开成同一个核心程序.")))
   (P "第1, 2条对任意的新版本和任意的标法都成立, 回答与世界都不在陈述之中. 把新版本读成按新世界构造的组件, 把"
      (Q "标为变了") "读成" (Q "回答变了") ", 是建模的约定, 第3条是这个约定的根据: 回答相同, 展开就相同, 所以不替换是对的. "
      "第2条要两边都不含失败的fiber, 而在本文的演算里外部读取被拒正是失败的来源之一, 新世界拒绝某个请求的执行不在这条定理之内. "
      "要去掉这一条, 得先给" (Ref "thm-fconf") "第3条补一个存活组件顺序不限的版本, 还没有做.")
   (P "第3条要求的比运行时检查的多: 运行时只比较实际走过的路径上发出过的请求, 藏在某个操作结果之后, "
      "还没走过的路径上的请求不比较, 第一次走到时才问新世界. 请求都出现在决定后续请求的操作之前时 (例如启动时读配置), 两者一致. "
      "第3条比较操作的续延, 用到函数外延性.")

   (H2. "外部资源的释放失败" #:id "sec-resource")
   (P "服务状态上的逆不失败. 会失败的是外部资源的释放: 关闭子进程, 清除计时器, 删除文件. "
      "这里不新增程序构造: 获取资源就是服务标记为获取的操作 (服务状态记下句柄), 释放就是撤销这个操作. "
      "服务状态照常去掉记录; 外部世界是否真的放手是另一件事, 由运行时记录. 状态多两个日志: 已释放与泄漏. "
      "核心的" $L-Undo "撤销一个获取并记为已释放; " (App $R-Fail $n) "同样在服务状态上撤销, 但记为泄漏.")
   ((Theorem #:id "thm-resource")
    (Ol (Li (B "鲁棒") ": 每一步都是核心的一步 (" $R-Fail "即" $L-Undo "), 所以无论哪些释放失败, 核心的定理都可以套用到服务状态上.")
        (Li (B "没有静默的泄漏") ": 曾经执行过的每个获取, 要么仍由某个fiber持有 (撤销项在累加器里), 要么已释放, 要么记为泄漏.")
        (Li (B "恰好一次") ": 没有已安装的fiber时, 每个获取在已释放与泄漏两个日志中恰好出现一次.")))
   (P "泄漏不标在fiber上: 演算判断不了残留是否造成问题, 标上则一个不稳定的释放就能让整个插件停下. 泄漏只作为诊断信息. "
      "第1条只写出了安全性; 进展, 终止与恢复精确性可以经它套用, 没有单独陈述. "
      "第3条覆盖的是已经记入核心日志的获取. 在加载被转向之后才实际发生, 却没有入账的获取, 需要另外的补偿义务; "
      "EDSL的运行时避开了这种情形: 异步的获取是一个在宿主中耗时的步, 回答到达之前fiber既不转向也不重启, "
      "获取先落地并入账, 卸载时再从累加器释放. 这样的运行时不增加任何东西:")
   ((Theorem #:id "thm-acquire")
    "把运行时写成核心状态旁加一个在途获取的集合: 发起一步只把停在操作处的加载中fiber记为在途, 不改核心状态; "
    "回答到达就是核心的" $L-Step "; 其余的核心步照常, 只是在途fiber自己的" $L-Step ", " $L-Divert "与重启要等回答."
    (Ol (Li "擦去发起步, 运行时的每次执行都是核心的一次执行, 所以核心的定理对它到达的每个状态成立.")
        (Li "在途的fiber一直是加载中, 停在它的操作处; 在途的获取总能落地, 不论目标此间怎样变化 "
            "(核心允许在途的一步在目标转向之后落地).")
        (Li "运行时没有步可走时, 没有在途的获取, 并且核心状态是静止的. 所以没有悬着的获取, 也没有不经累加器就丢掉的获取.")))
   (P "代价只有等待: 在途fiber的转向或重启要等回答, 运行时用获取的超时给它设上界, 这在模型之外. "
      "这与" (A "笔记5" #:attr* '((href "dsh5.html"))) "的两段式运行时中" (Q "落地") "的策略是同一回事.")
   (P (B "经键交出的句柄.") " EDSL允许fiber获取一个资源, 再把句柄经私有键交给它spawn的子fiber: "
      "获取是一个撤销项, 提供压在它上面, 子fiber声明这个键并读出句柄, 在整个安装期间都用它. "
      "运行时在资源释放时吊销句柄, 所以这样做安全的前提是: 只要还有别的fiber解析着这次提供, "
      "提供者就不释放提供之前获取的任何资源. 这是核心演算本身的定理, 不需要新规则.")
   ((Theorem #:id "thm-handle")
    (Ol (Li "一步对在场fiber的累加器只有三种改变: 不变, 压入一项, 弹出栈顶; 弹出提供项时, 已经没有fiber解析这次提供.")
        (Li "只要还有别的已安装的fiber解析着某次提供, 提供者累加器中这一项之下的部分 (提供之前获取的一切) 就不被任何一步改变. "
            "沿每一步都有这样的fiber的执行也是如此, 所以压在提供之下的获取一直有效.")
        (Li "视图把这个键解析到这次提供的已安装的fiber, 就是这样的fiber. 所以声明了这个键的子fiber, 在整个安装期间都使句柄保持有效.")))
   (P (B "交回外层的服务.") " 反方向也常见: EDSL的几个改写里, 子fiber " (Code "live")
      " 读调用期的服务, 写进外层fiber拥有的对象, 外层的闭包被调用时再读这个对象. "
      "在核心演算里, 这次写入是" (Code "live") "的一次获取, 撤销项还在累加器里时写入有效, 撤销即清空对象.")
   ((Theorem #:id "thm-livecell")
    (Ol (Li "写入有效时, " (Code "live") "已安装, 它视图中的每个提供仍绑在解析到的编号上, 提供者已安装, 仍持有这次提供, 也撤不走: "
            "对象里不会有提供已经撤回的服务.")
        (Li "写入在一个视图下做出, 也只在这个视图下有效: 保持写入的一步不改" (Code "live") "的视图. "
            "所以换提供者之前必须先撤销写入, 再在新视图下重新写入, 对象从不过期.")
        (Li "若外层fiber经" (Code "live") "解析的私有键交出对象的句柄, 对象 (外层在提供之前获取的) 在" (Code "live")
            "解析这个键的整个期间都有效 (由" (Ref "thm-handle") ").")))
   (P "写入的撤销发生, 或者记为泄漏, 由" (Ref "thm-resource") "保证; 闭包怎样使用读到的服务, 与任何闭包一样在演算之外.")
   (P "Cordis把服务上的登记与资源的释放混在一起: 每个顶层disposer单独捕获错误, 这符合" (Q "失败是局部的")
      "; 但同一个" (Code "ctx.effect") "内的子disposer串行执行, 一个同步抛错会中断循环, 同组剩下的disposer不再调用, "
      "泄漏也没有记录.")

   (H2. "可选依赖下的失败视图" #:id "sec-optfail")
   (P (Note1 "笔记1") "的可选依赖让视图多了一部分: 在场集. " (Ref "def-vclear") "要按完整的视图读.")
   (Ul (Li "加载中的fiber走到程序失败时, 若完整视图 (在场集, 以及捕获的提供编号) 仍然有效, 就记为" $EUser
           "失败; 视图过时, 就按" $L-Divert "进入卸载, 不记错误.")
       (Li "清除已记录的失败时, 看下一次开始加载会选中的完整视图: 相同则保留失败; 不同, 或者暂时不能装配, 就可以经" $O-Reset " (可选依赖扩展中原生的那一步) 清除. 紧随其后成功的开始加载捕获的视图异于失败时的视图."))
   (P "Rocq中证明了这几条以及它们保持良构性, 例子是: 可选的提供者出现之后, 旧的失败可以清除, 重新加载读到新的索引; "
      "正在加载的过时失败转为无错误的卸载, 并保留撤销记录. 这些转移已合成一个演算: 核心标签走可选依赖的步, "
      "卸载完毕时另记下视图, 清除失败即上面第2条. " (Ref "sec-subst") "的可替换性对它成立; 它的终止与合流还要另证, "
      "与" (Note2 "笔记2") "的键的组合也没有做.")

   (H2. "可替换性" #:id "sec-subst")
   (P "核心的四层回答的都是" (Q "整个系统的状态对不对") ", 回答不了" (Q "把插件A换成写法不同的A′, 别的插件看不看得出来")
      ": 后者要同时谈两张组件表. 这条性质 (可替换性) 的核心版本已在Rocq中证明 (" (Code "Subst.v") ", " (Code "SubstSkip.v")
      "), 还没有写进" (Note0 "笔记0") ", 这里只说要用到的部分. 两张组件表逐行相关, 指依赖, 提供, 处理器相同, 程序体按服务状态上的一族关系 "
      "(按键索引, 私有键上两边可以用不同的表示) 相关: 对应的操作在相关的状态上同时失败或同时成功, 后继与逆都相关; "
      "此外一侧可以多走几种别人看不见的步: 本fiber自己提供的私有键上的操作, 紧接在同一个键上的操作之前的纯读取, "
      "以及只在这一侧提供的私有键. 结论是: 一张表的每次执行, 另一张表都有一次执行与之对应, 名字经一个部分双射对应, "
      "终态相关; 去掉" (Em "全部") $L-Step "与" $L-Undo "之后 (不只是多走的那些), 其余标签逐个对应, 所以实质内容主要在终态的关系上; "
      "一边以静止结束, 另一边补走几步撤销也以静止结束; 相关的状态同时落定, 同时有失败; "
      "在关系是观察等价的键上 (只在一侧提供的私有键除外), 服务状态对任何观察者不可区分.")
   (P "本文的四个演算都多了核心没有的状态, 可替换性要在这些状态上也成立.")
   ((Theorem #:id "thm-subst")
    "设两张组件表逐行相关 (外部读取一条另见下面)."
    (Ol (Li (B "失败按视图记录") ": 两张表的执行双向对应, 关系多要求对应fiber记下的视图在改名下对应. "
            "对应的状态在对应的fiber上失败, 错误标记相同, 记下的视图对应; 一边以静止结束, 另一边也有以静止结束的对应执行, "
            "所以由" (Ref "thm-vfail") ", 两边静止时失败一一对应, 并且都在当前目标之下.")
        (Li (B "接纳队列") ": 两张表的执行双向对应, 队列与票据两边相同; 一边以静止 (没有生命周期步, 也不能接纳) 结束, 另一边也是.")
        (Li (B "外部读取") ": 扩展程序上的关系多一种情形, 两边读同一个请求, 对每个回答继续相关. "
            "这样相关的两张扩展表, 对每个外部世界都展开成逐行相关的核心表, 所以核心版本的结论逐个世界成立. "
            "只在一侧读不行: 世界拒绝时这一侧失败, 另一侧照常结束.")
        (Li (B "可选依赖下的失败视图") ": 两张带可选依赖的表, 对每个在场集, 两边的变体相关, 可选键不是单侧的私有键. "
            "合成的演算中两张表的执行双向对应, 记下的视图在改名下对应; 清除失败的判断两边一致.")))
   (P "外部世界按组件给, 两边相同: 替换改变的是组件怎么写, 不是外部怎么回答. 第4条的在场集与" (Q "在场集是否仍是当前的")
      "只读非单侧键的可见性, 而它在相关的状态上两边一致, 所以扩展规则两边同时可用.")
   ((Theorem #:id "thm-subst-fconf")
    (B "含失败的合流搬到新表") ". 设旧表满足" (Ref "thm-fconf") "第1条的前提 (不spawn), 新表与它逐行相关. "
    "则新表从同一个不经运行期反应可达的状态出发, 两次只走生命周期步 (含" $V-Clear ") 并以静止结束的执行, "
    "在同样的fiber上失败, 标记相同; fiber, 组件与是否Active相同; 两边都绑定的键 (非单侧键) 拥有者相同. "
    "新的行不用检查任何东西: 不要界, 不要完整提供, 不要新的相遇的操作对.")
   (P "证法不搬前提: 把新表的两次执行都追回旧表, 补走几步让它们也以静止结束, 在旧表上用" (Ref "thm-fconf")
      ", 再经两份改名带回来. 两份改名在起点之后新取的名字上可能不同, 但旧表的生命周期执行不取新名字, "
      "所以在有关的fiber上两者都等于起点的改名. 没有搬过来的是" (Q "失败所在的两个视图在依赖上解析到相同的初始状态")
      ": 它读的是记下初始状态的幽灵记录, 而关系不管幽灵记录. 要搬它, 关系得让幽灵记录在改名下按服务状态的关系对应, "
      "而且即使做了, 结论也只能是两边的初始状态与旧表上同一个值相关; 关系不是函数时推不出新表上相等, 所以暂不做.")

   (H2. "汇总" #:id "sec-fsummary")
   (Tab (HRow "部分" "保持性, 顺序" "终止, 进展" "合流" "可替换性")
        (Row "失败按视图记录" "对应核心执行" "新度量下终止; 静止即稳定, 失败都在当前视图下" "包含失败: 控制状态, 服务状态, spawn, 与编排交错; 比较失败与标记, 视图只在不含spawn时比较"
             "执行双向对应, 失败与视图对应; 不含spawn的含失败合流搬到新表")
        (Row "过时的加载不记失败" "核心的子集" "核心的子集" "没有单独的定理" "没有单独的定理")
        (Row "接纳队列" "对应核心执行, 名字一致" "字典序; 静止时队列为空" "#358在固定前缀之后只有一种结局" "执行双向对应, 队列相同")
        (Row "外部读取" "核心的实例" "核心的实例" "核心的实例; 失败种类唯一; 不含失败时只替换变了的组件与全部替换一致" "两边读同一个请求时逐个世界成立")
        (Row "可选依赖下的失败视图" "保持良构性" "未证" "未证" "执行双向对应, 视图对应")
        (Row "异步获取, 经键交出与交回" "核心演算本身的定理, 不加规则" "异步获取: 静止时没有在途的获取" "不涉及" "不涉及")
        (Row "资源释放失败" "核心的一步; 没有静默的泄漏, 恰好入账一次" "可经核心套用 (未单独陈述)" "服务状态可经核心套用 (未单独陈述); 已释放与泄漏两个日志不在其内" "未单独陈述"))

   (H2. "给Cordis的建议" #:id "sec-fsuggest")
   (P "Cordis现在不这样做. 依据是上游与dsh vendored版本的代码和测试 (只凭读代码得出, 没有另写测试复现).")
   (Ol (Li "提供的键静态声明 (强制执行" (Code "provide") "元数据), 插入时检查冲突; 与正在移除的插件冲突时排队, "
           "而不是在" (Code "provide") "时抛错 (" (Ref "sec-queue") ", #358).")
       (Li "失败记下它所在的视图, 依赖换了提供者时自动重试 (" (Ref "sec-view") "). 现在依赖变化不会让FAILED的fiber重新加载.")
       (Li "区分程序失败与外部失败; 外部结果按组件与请求缓存, 一次运行里同一个请求同一个回答; "
           "重新读取外部世界由编排者替换组件, 不由重置完成 (" (Ref "sec-async") ").")
       (Li "把服务上的登记 (不能失败) 与资源的释放 (可能失败, 要记录) 分开, 每个disposer单独隔离 (" (Ref "sec-resource") ")."))
   (P "读代码时还看到几处可能的问题, 都还没有写测试确认: 上游对依赖缺失的FAILED fiber调用" (Code "update()")
      "时状态停在过时的FAILED, 不发状态事件; 上游对PENDING或FAILED的fiber调用" (Code "dispose()")
      "不运行卸载, 失败之后登记在它上面的效应泄漏 (vendored版本已修); 撤回提供时通知抛错, 实现已离开存储却留在提供列表中.")

   (H2. "Rocq对应" #:id "sec-rocq")
   (P "文件都在cordis-rocq仓库的" (Code "errors/theories/") "下, 逻辑名" (Code "CordisErr") ", 核心与"
      (Code "theories/Ext/") "不引用它们.")
   (Tab (HRow "本文" "Rocq" "文件")
        (Row (Ref "thm-vfail") (Code "vstep_core, vrun_core, vwf_reachable, failed_after, vinv_reachable, vquiet_current") (Code "ViewFail.v"))
        (Row (Span (Ref "thm-vfail") "的终止") (Code "vtermination, vtermination_reachable") (Code "VTermination.v"))
        (Row (Ref "ex-vfail") (Code "core_diverges, core_stuck, view_agrees") (Code "ViewFail.v"))
        (Row (Span (Ref "sec-view") "中过时的加载") (Code "sstep_core, swf_reachable, sprogress_reachable, stermination, sfail_current") (Code "Superseded.v"))
        (Row (Span (Ref "sec-fconf") "中的理想失败") (Code "ideal_excl, ideal_fails_ext, fail_unique, ideal_mark_det, op_fail_ideal, load_fail_ideal, finv_reachable, quiet_failed_mark, quiet_active_done")
             (Span (Code "IdealFail.v") ", " (Code "FailCrux.v")))
        (Row (Span (Ref "thm-fconf") "的第1条") (Code "vcontrol_confluence, failed_agree, failed_same, vconfluence_failures, vstate_confluence")
             (Span (Code "Classify.v") ", " (Code "FailConf.v") ", " (Code "StateConfF.v")))
        (Row (Span (Ref "thm-fconf") "的第2条") (Code "vspawn_confluence, sl_oreset") (Code "SpawnConfF.v"))
        (Row (Span (Ref "thm-fconf") "的第3条") (Code "vdynamic_agree, vdynamic_confluence, vstatic_assembly, vrestart_invisible, vback_to_old") (Code "DynamicF.v"))
        (Row (Ref "ex-fconf") (Code "read_fails_every_schedule, spawn_fail_agree") (Code "FailExamples.v"))
        (Row (Span (Ref "sec-queue") " Cordis的做法") (Code "early_obs, early_stuck, late_obs, core_refuses") (Code "Admit.v"))
        (Row (Ref "thm-queue") (Code "qstep_core, qrun_core, qwf_reachable, qtermination, qinv_reachable, qquiet_empty, q358_queued, q358_blocked, q358_obs, q358_one_outcome")
             (Code "Queue.v"))
        (Row (Ref "sec-async") (Code "ebounded_unfold, eadp_unfold, atermination, acontrol_confluence") (Code "Async.v"))
        (Row (Ref "thm-kind") (Code "etr_det, efail_unique, kinds_cover, kinds_exclusive, kind_ext") (Code "AsyncKind.v"))
        (Row (Ref "thm-reconf") (Code "reconfigure_outcome, reconfigure_agree, reconfigure_static, unfold_agree") (Code "Reconfigure.v"))
        (Row (Ref "thm-resource") (Code "rstep_core, rrun_core, rwf_reachable, rinv_reachable, all_unloaded, all_unloaded_exact")
             (Span (Code "Resource.v") ", " (Code "ResourceExactness.v") ", " (Code "CoreLiveTokenFrame.v")))
        (Row (Ref "thm-acquire") (Code "rstep_erase, rrun_erase, rreach_reachable, rinv_step, commit_enabled, rquiet_settled") (Code "AsyncAcquire.v"))
        (Row (Ref "thm-handle") (Code "acc_move, below_kept, below_kept_run, handle_live, child_keeps_handle") (Code "HandleScope.v"))
        (Row (Ref "thm-livecell") (Code "write_fresh, write_view_step, write_view_run, write_handle") (Code "LiveCell.v"))
        (Row (Ref "sec-optfail") (Code "program_failure_marks_only_the_current_capture, clear_failure_exact, clear_then_begin_changes_full_capture, clearing_preserves_optional_wellformedness")
             (Span (Code "OptionalViewFail.v") ", " (Code "OptionalViewFailExamples.v")))
        (Row (Span (Ref "thm-subst") "的第1条") (Code "vstep_sim, vrun_sim, vsubst_skip, vsubst_skip_back, vrel_failed, clear_back, vcatch_up, vsubst_skip_quiet") (Code "SubstVF.v"))
        (Row (Span (Ref "thm-subst") "的第2条") (Code "live_conflict_S, qconflict_S, qstep_sim, qsubst_skip, qsubst_skip_back, qcatch_up, qsubst_skip_quiet") (Code "SubstQueue.v"))
        (Row (Span (Ref "thm-subst") "的第3条") (Code "eprogs_unfold, one_sided_read, ecomps_comps, asubst_skip, asubst_skip_back, asubst_skip_quiet") (Code "SubstAsync.v"))
        (Row (Span (Ref "thm-subst") "的第4条") (Code "ovstep, clear_S, ovstep_sim, ovsubst, ovsubst_back") (Span (Code "OptionalViewFail.v") ", " (Code "SubstOptionalVF.v")))
        (Row (Ref "thm-subst-fconf") (Code "confluence_failures_back, vconfluence_failures_subst") (Code "SubstFailConf.v")))
   (P "除" (Code "Reconfigure.v") "中的" (Code "unfold_agree") "用到函数外延性之外, 这些文件不引入新的公理. "
      "可替换性的几个文件建在核心的" (Code "SubstSkip.v") "上.")
   ))
