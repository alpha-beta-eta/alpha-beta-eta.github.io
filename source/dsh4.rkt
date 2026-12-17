#lang racket
(provide dsh4.html)
(require SMathML)
(define App (&split 2))
(define (Rn str)
  (Mi str #:attr* '((mathvariant "normal"))))
(define $simeq (Mo "&simeq;"))
(define $times (Mo "&times;"))
(define-infix*
  (&simeq $simeq)
  (&times $times))
;contributions
(define $Tag (Mi "Tag"))
(define $Name (Mi "Name"))
(define $Entry (Mi "Entry"))
(define $Contribute (Rn "Contribute"))
(define $Read (Rn "Read"))
(define $Put (Rn "Put"))
(define (&Contribute e) (App $Contribute e))
(define (&Read q x) (App $Read q x))
(define (&Put c) (App $Put c))
(define $RAbsent (Rn "RAbsent"))
(define $ROne (Rn "ROne"))
(define $RConflict (Rn "RConflict"))
(define $resolve (Mi "resolve"))
(define (&resolve s q x) (appl $resolve s q x))
(define $chain (Mi "chain"))
(define (&chain s) (app $chain s))
(define $eff (Mi "eff"))
(define (&eff s) (app $eff s))
(define $view (Mi "view"))
(define $base (Mi "base"))
(define $fold (Mi "fold"))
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
(define (Note3 . x*)
  (apply A x* #:attr* '((href "dsh3.html"))))
(define $hread (Mi "hread"))
(define dsh4.html
  (TnTmPrelude
   #:title "deepseek harness笔记4"
   #:css "styles.css"
   (H1. "deepseek harness笔记4")
   (P (Note0 "笔记0") "的核心对服务是抽象的: 只要服务满足规格 (操作良态, 撤销独立, 相遇的操作可交换), "
      "恢复精确性与合流就成立. 规格要逐个服务证明, 而且是两两之间的条件: 每往一份状态上加一种操作, "
      "就要和已有的每一种操作重新检查一遍. 多重集上的" (Q "放入") "加上" (Q "读个数")
      "就不再可交换; 独占的登记加上读同名条目就不再独立; 有序总线上的登记加上派发也不再独立.")
   (P "审计和差分测试中看到的冲突, 几乎都发生在" (Em "键里面的登记表") "上, 而不是键本身 ("
      (Note2 "笔记2") "处理的是后者):")
   (Ul (Li (B "新旧实例相遇") ": 15个见证都是中途失败或卸载之后还留着登记, 其中14个是路由, 再装时旧实例的路由挡住新实例. "
           "演算里每个操作都压入撤销项, 这不会发生; 它发生在真实宿主上, 是因为"
           (Code "webServer.register") "返回裸的disposer, 登记从演算假定的形式退化成了一次赋值.")
       (Li (B "不同插件相遇") ": 25个插件合起来登记了224条路由, 82个工具, 127条fetch路由, 没有一处跨插件重名, "
           "靠的是命名约定, 宿主不检查. 真正的跨插件相遇只有服务名" (Code "dshRemote")
           ", 以及3条有多个插件参与的中间件链."))
   (P "仓库里原有的两个服务模型都不够. 登记表上同名的第二次登记失败, 哪一方失败取决于次序, "
      "合流定理要求没有失败, 所以它对撞名的执行只是空真地成立. 监听器列表的等价是置换, 合流只保证同一个多重集, "
      "次序被抹掉了, 而中间件链的次序恰恰是语义. "
      "按令牌登记的有序总线保留了次序, 只留登记而去掉派发时, 它满足恢复层对服务的要求 (逆总是删去自己的令牌, 令牌不同的两次登记可撤销独立), "
      "但令牌与hook的次序都看得见, 两次登记不可交换, 所以合流层的假设不成立 (见" (Note0 "笔记0") "). "
      "还有一种更糟的写法是" (Em "覆盖")
      ": 读旧值, 写新值, 撤销时写回旧值. 它在变量不同时可撤销, 但对任何相遇关系都不可合流, 因为逆依赖于状态.")
   (P "本文分三步. 先给一类新的服务" (B "贡献键") ": 插件不改共享的表, 而是声明一份带标记的贡献, "
      "表从当前全部贡献推导出来, 与贡献的先后无关. 再把它收紧成一套" (B "受限的操作库")
      ", 使服务的规格随构造成立. 最后用它把覆盖式的改写变成" (B "分层") ". 演算本身都不改: "
      "它们都是普通的服务, 形式化在cordis-rocq仓库的" (Code "theories/Services/")
      "与" (Code "theories/Ext/") "的" (Code "Hygiene.v") ", " (Code "GHygiene.v") ", 对应关系见" (Ref "sec-rocq") ".")

   (H2. "贡献键" #:id "sec-contrib")
   (P "这个设计来自两个类比. " (B "卫生宏") "给展开引入的名字打上标记, 两段代码写同一个名字, 绑定的是两个不同的标识符. "
      "对应到这里, 每份贡献带一个标记, 由宿主按调用者的身份填写, 插件无法伪造. 名字分两种: "
      (Em "私有名") "按标记区分, 不同标记之间永不冲突, 插件内部用的路由, 工具id属于这一种; "
      (Em "公开名") "是对外可见的路径和给LLM看的工具名, 它们是全局的, 卫生帮不上忙, 只能把冲突变成一个确定的值, "
      "而不是让先到者赢. " (B "parameterize") "的绑定在离开动态范围时自动恢复. Cordis的上下文在键这一层已经是这样, "
      "缺的是键里面: " (Code "webServer.register") "是对共享表的赋值, 它的撤销要另外记账. "
      "贡献键把它改成绑定: 贡献随fiber存亡, 表是存活贡献的函数, 而不是登记历史的函数.")
   ((Definition #:id "def-contrib")
    "贡献键是一个服务, 参数是标记" $Tag ", 带" (Q "是否公开") "的名字" $Name
    ", 带优先级的值" $V ", 以及条目上一个可判定的全序. 条目是" (&= $Entry (&times $Tag $Name $V))
    ", 状态是条目的列表, 等价是置换. 操作有两个:"
    (Ul (Li (&Contribute $e) ": 把" $e "放进状态, 逆是删掉一个等于" $e "的条目. " (Em "从不失败") ".")
        (Li (&Read $q $x) ": 标记" $q "读名字" $x ", 结果是" (&resolve $s $q $x) ", 状态不变.")))
   (P "推导规则: 先取" $q "看得见的贡献 (私有名只看标记为" $q "的, 公开名看全部), 再取其中优先级最高的, 去重后的条目: "
      "没有就是" $RAbsent ", 恰好一个就是" (App $ROne $t $v) ", 否则是" $RConflict
      ". 规则可以换, 唯一的要求是对置换不变. 中间件按全序排序后组成链" (&chain $s)
      "; 只要是全序, 排序的结果只取决于多重集. 插件需要排在别人前面时, 显式提高优先级, 而不是靠先装.")
   (P "撞名不再使某个fiber失败, 而是体现在推导结果里, 这是与登记表最大的不同. "
      "笔记0的汇总定理的合流层说干净的终态等于静态组装; 贡献键相当于把静态组装直接当成实现: "
      "状态只取决于存活贡献构成的多重集.")
   ((Theorem #:id "thm-contrib")
    (Ol (Li "推导对置换不变; 每个操作良态, 逆与状态和令牌无关; " $Contribute "从不失败; "
            "两个" $Contribute "可交换, 两个" $Read "可交换; 私有名的解析只取决于同一标记下的贡献.")
        (Li "但对" $q "看得见的名字, " $Contribute "与" $Read "不可交换.")
        (Li "链, 以及冲突各方 (最高优先级的贡献, 排好序) 只取决于多重集.")))
   (P "第2条决定了插件剩下的义务: " (B "启动期不读别人的贡献") ". 读到的表取决于对方是否已经贡献, "
      "这与审计中" (Q "启动期不读有序分发的结果") "同源, 也是dsh-free-search" (Q "复用") "别人路由的形状. "
      "所以相遇关系取" (Q "除了读取与贡献相遇, 什么都允许")
      ". 启动程序在贡献键上只做贡献时, 这个相遇关系就自动覆盖程序, 不需要逐对检查名字. "
      "相遇关系还可以再宽一点: 读取也可以与它看不见的贡献 (别的名字, 或别的标记下的私有名) 相遇, "
      "因为解析按可见性过滤, 加入或撤回看不见的条目不改变读到的结果. "
      "运行期的分派 (处理请求, 调用中间件) 发生在反应或宿主里, 不在启动程序中.")
   ((Theorem #:id "thm-contrib-conf")
    "设启动程序在贡献键上的读取都看不见同一个键上 (任何组件的) 贡献, 例如从不读取."
    (Ol (Li (B "合流") " (另设组件表有秩, 不要秩的上界): 笔记0汇总定理的合流层对推导结果同样成立: 两次编排执行静止且没有失败时, "
            "两边都绑定的键上, 每个名字的解析结果相同, 每个名字下的链与冲突各方相同; 与静态组装比较也是如此.")
        (Li (B "恢复") " (对组件表不另作要求): fiber卸载之后, 每个名字的解析结果与略去它全部操作的影子执行相同.")))
   (P (Q "恢复") "这一条原先要求两次贡献的条目互不相同. 原因是恢复层要求逆在" (Em "任意") "状态上都与对方的操作独立, "
      "而不只是在操作发生之后的状态上: 从一个不含" $e "的状态里删一个" $e "什么也不做, 再补上一个" $e
      "就多出来了. 这些状态在真实执行中到不了, 但定理的陈述覆盖它们. "
      "后来走通了一条不改核心的路: 给每份存活的贡献配一个执行令牌, 写入拒绝已占用的令牌, 逆只撤回自己的令牌. "
      "这个令牌版的服务在" (Q "贡献两两相遇, 贡献与读取不相遇") "的关系下直接满足核心的恢复定理; 它与按值的贡献键逐步模拟, "
      "擦除令牌就得到按值的恢复, 精确到置换, 前提是提供的初始状态为空. "
      "于是两个fiber贡献同一个条目也可以. "
      "现在还有一条更直接的路: 贡献从不失败, 而" (Note0 "笔记0") "中只在操作之后要求撤销独立的那条定理只看操作发生之后的状态, "
      "按值的贡献键在上面那个更宽的相遇关系下就满足它. 这样既不要提供的初始状态为空, 也不要令牌; 上面定理的第2条就是这样得到的.")
   (H3. "标记由宿主填")
   (P "程序里写的是不带标记的贡献; 组件表在构造时把组件" $c "启动程序里的每个贡献改成带标记" $c
      ", 每次读取改成以" $c "的身份读, 就像" (Note1 "笔记1") "的可选依赖改写子组件那样. "
      "用组件而不是fiber的名字做标记, 是因为合流在重命名意义下陈述: 两次调度给同一个组件的名字不同, 组件相同.")
   ((Theorem #:id "thm-hygiene")
    "改写之后组件" $c "的每个操作都带标记" $c ". 相遇关系可以更宽: 允许读取与" (Em "别的标记")
    "下的贡献相遇, 只要读的是私有名. 只看程序的形状就能得到覆盖条件: 启动期只读自己的私有名, "
    "且读取的组件同一时刻只有一个fiber. 在这些条件下, 汇总定理的合流层对推导结果同样成立; "
    "恢复也只要这两个条件, 同一个组件的两个fiber可以贡献相同的条目.")
   (P "这一层让组件在启动期读自己的私有名成为合法的: 它与别的组件的贡献可交换. "
      "代价是读取的组件要单实例: 同一个组件的两个fiber标记相同, 彼此的贡献会出现在对方的私有名里; "
      "恢复一侧原先还要贡献的组件单实例, 因为同一组件的两个fiber贡献的条目相同; "
      "恢复改由只在操作之后要求撤销独立的那条定理得到之后, 这个条件已经去掉, 也不需要令牌. 读取一侧的条件去不掉.")

   (H3. "带守卫的贡献" #:id "sec-guard")
   (P "贡献可以带一个条件: " (Q "有某个工具时才有这条路由") ", " (Q "没有覆盖时才运行这个中间件")
      ". 条件和优先级一样是值的一部分, 是名字出现与否的布尔式, 说的是推导所读的同一个多重集: "
      "条件里的" (Q "有" $x) "成立, 当且仅当有" (Em "生效的") "条目以名字" $x "对这份贡献的标记可见; "
      "所以生效的条目是一个不动点: 恰是多重集中条件在它自身上成立的那些条目. "
      "表分两步算: 先由多重集决定其中哪些条目生效, 再对生效的条目照旧推导解析结果, 链与冲突各方.")
   ((Theorem #:id "thm-guard")
    (Ol (Li "生效的条目, 以及在其上的解析, 链与冲突各方都只取决于多重集; 条件都恒真时就是原来的推导.")
        (Li (B "只有正条件") " (不含" (Q "没有") "): 生效的条目是一个最小不动点, 并且对多重集单调, 加入贡献从不使已生效的条目失效.")
        (Li (B "否定") ": " (Q "A除非有b, B除非有a") "有两个不动点, 没有最小的; 两者之间没有与次序无关的选法, 选其中一个就要靠到达次序这类额外的信息. "
            "一般的否定环还可能没有不动点, 例如以名字a贡献的A, 条件是没有a.")
        (Li (B "分层") ": 否定按Datalog的办法分层, 但层次由存活的多重集现算, 不由组件声明 (分层的单位是名字, 私有名再带上标记). "
            "一个名字的层次是从它出发的路径上否定边的最多条数, 有封顶; 到顶的名字是坏的, 读它得到一个专门的值" (Q "不可分层") ", 就像撞名得到冲突; "
            "其余名字上的条目生效当且仅当它的条件在结果上成立. 只要存在某种分层, 现算的分层就没有坏名字.")
        (Li "服务层面只有读取变了: 合流照旧成立, 恢复在与贡献键相同的可撤销条件下成立, 汇总定理照旧适用.")))
   (P "按设计的本意, 坏名字就是处在含否定的环上, 或者依赖这样的环的名字. 但第4条只证了一个方向: 有分层就没有坏名字; "
      "反过来, 坏名字一定在这样的环上或依赖它, 没有证. "
      "坏名字是值, 不是失败: 贡献仍然从不失败. 一份贡献闭合了一个含否定的环, 环上名字的读取就都是"
      (Q "不可分层") ", 直到有一方离开 (Rocq中对第3条的例子算出了这一点, 没有一般的定理).")
   (P "标记改写 (" (Ref "thm-hygiene") ") 搬到带守卫的贡献上时, " (Q "私有名的解析只取决于同一标记下的贡献")
      "不再无条件成立: 私有贡献的守卫可以提公开名, 而公开名收所有标记的贡献. "
      "例如标记1在私有名5上贡献, 守卫是" (Q "有0") "; 标记2在公开名0上贡献之后, 1读5就从缺席变成了那份贡献. "
      "所以要求一个条件: " (B "私有贡献的守卫只提私有名") ". 这时标记" $q "读私有名, 只看" $q
      "自己在私有名上的贡献就够了: 两边的秩封顶不同, 但秩, 坏名字和各层生效的贡献都相同.")
   ((Theorem #:id "thm-ghygiene")
    "卫生层的读取" $hread "对私有名只在标记" $q "自己的私有贡献上求值, 公开名照旧; "
    "在条目都满足上述条件的状态上, 它就是带守卫的推导. 改写同" (Ref "thm-hygiene")
    "; 程序里的私有贡献满足条件时, 改写之后贡献的条目也满足. 读取换成" $hread
    "的服务满足合流层与恢复层的服务假设, 相遇关系与覆盖条件都同" (Ref "thm-hygiene")
    " (启动期只读自己的私有名, 读取的组件单实例). 于是汇总定理对这个服务成立, 前提里没有上述条件: 合流层给出两个终态上每个名字 (公开名也是) 的带守卫推导与"
    $hread "都相同; 恢复给出卸载之后每个名字的带守卫推导与影子执行相同, 同一个组件的两个fiber可以贡献相同的条目.")
   (P "换成" $hread "的原因是服务假设对" (Em "所有") "状态陈述, 而状态里可能有不满足条件的条目 (提供者给的初始状态里就可能有), "
      "在那样的状态上带守卫推导的私有读会随别的标记的贡献改变. 两个服务的状态与操作都相同, 读取只在这样的状态上不同. "
      "条件只经" (Q "在满足条件的状态上" $hread "就是带守卫的推导") "这一条起作用, 不是任何汇总定理的前提. "
      "要把结论说成对原来的带守卫贡献键成立, 还缺一步, 没有做: 把" (Q "程序满足条件, 初始状态也满足时, 两个服务的执行逐步相同") "写成执行之间的对应. "
      "EDSL的分析器在链接时报出守卫提到公开名的私有贡献 (注意级别).")

   (H2. "受限的操作库" #:id "sec-oplib")
   (P "贡献键还允许启动期读实时的推导结果, 只是把它排除在相遇关系之外, 让插件负责. "
      "更彻底的做法是从源头限制: " (Em "服务只有同一种形状, 插件只有两个操作") ", 组合只发生在没有证明义务的地方. "
      "这针对的是登记表, 事件, 配置这类状态可以由贡献推导的服务; 事务, 锁, 连接这类带协议的服务不在其内.")
   ((Definition #:id "def-oplib")
    "服务的状态由两部分组成: 冻结部分" $F ", 由提供者在提供时给出, 之后不变; 贡献多重集" $C
    ", 任何能访问这个服务的fiber (包括提供者) 都可以放入自己的贡献. 等价是" $F "相等, " $C "作为多重集相等. "
    "插件只有两个操作: " $Read "读" $F ", 逆是恒等; " (&Put $c) "放入" $c ", 逆是撤回一个" $c
    ". 两者都从不失败. 服务对外的含义由一个纯函数" (&: $view (&-> (&times $F (App (Mi "Multiset") $C)) $R)) "给出.")
   (P "读" $view "的是" (Em "宿主") " (派发事件, 调用工具, 渲染界面), 不是插件的启动程序. " $view
      "不是操作, 所以没有证明义务: 它定义在多重集上, 自然与贡献的先后无关. 组合只发生在两处, 都是自由的: "
      "贡献的类型 (和类型表示几类贡献, 积表示按键分开, 带上优先级表示需要顺序) 与" $view " (任意纯函数). "
      "服务之间的组合仍用核心已证的服务的和.")
   ((Theorem #:id "thm-frozen")
    (Ol (Li "在" (Em "全部") "操作对构成的相遇关系下, 合流层的服务规格成立: 就合流而言, 任意两个fiber在同一个服务上做什么都可以.")
        (Li "宿主的观察只要对贡献的置换不变, 等价的服务状态就给出相同的观察.")))
   (P "因为" $Put "放入多重集, 两两可交换; " $Read "读的是常量, 与一切可交换; 两者都不失败. "
      "就合流而言, 插件的义务只剩演算原有的那几条, 不需要再检查" (Q "不同插件不得用同一个名字") "之类的条件. "
      "两次相同的" $Put "的逆并不撤销独立, 这在Rocq中也计算过, 所以核心恢复定理的(H)对它不成立; "
      "但撤销独立只在" (Q "操作之后") "的状态上要求时 (" (Note0 "笔记0") "中只在操作之后要求撤销独立的那条定理), 这个库对一切相遇关系都满足, 恢复精确性成立, 对组件表也没有要求.")
   (P "已有的接口都能放进这个形状: 计数器取整数, " $view "求和; " (Code "tools.register")
      "的贡献是名字, 优先级, 工具, " $view "对每个名字取优先级最高的并列出冲突; " (Code "ctx.on")
      "的贡献是事件, 优先级, 回调, " $view "排序后派发; 覆盖写配置的贡献是优先级与值, " $view
      "取最高者; 提供者的配置就是" $F "; 单独撤销某次登记, 就把这次" $Put "放进一个子fiber再撤销它, 不需要句柄.")
   (P "代价有四个. 启动程序不能根据共享状态做分支: " $Put "没有结果, " $Read
      "读的是常量, 程序退化成读配置, 做一组贡献, spawn一些子fiber; 这正是本方案的意图, 依赖时机的读取是合流失败的根源. "
      "重名不再在登记时报错, 冲突由" $view "呈现, 宿主决定怎么处理. 提供者不能在运行期改" $F
      ", 它的可变状态也只能以贡献的形式放进" $C ". 审计中常见的" (Q "有这个服务就用") "不能靠启动时的读取实现, "
      "要交给" $view "或" (Note1 "笔记1") "的可选依赖.")
   (P "从" (Q "操作发生之后的撤销独立") "推出恢复精确性的一般核心定理已经有了 (2026-12-17), 冻结部分非空时的恢复由它得到, 监听器注册也是. "
      "还没有做的: 把监听器列表与登记表写成这个代数的实例.")

   (H2. "分层" #:id "sec-layer")
   (P "覆盖式的写法在真实插件里到处都是: 猴补丁服务方法与进程全局, " (Code "dns") "这类进程级设置, 写"
      (Code "process.env") ", " (Q "设为v") "的配置写入. 我们自己改写whale时也写过一个: "
      "资源获取时记下旧的DNS解析序再设成" (Code "ipv4first") ", 释放时写回旧值. 只有它一个人改时没事; "
      "两个插件都这样改, 只要卸载的次序不是装上的逆序, 先卸的那个就会写回它装上前的值, 把还在的那个插件的值换掉; "
      "都卸掉之后, 留下的是一个已经卸掉的插件的值. "
      "资源的LIFO只在一个fiber内成立, 管不到两个插件之间.")
   (P "办法是: 对每个要被覆盖的对象 (" (B "目标") "), 由唯一的" (B "所有者") "持有它, 别人不直接写. "
      "插件要覆盖, 就往这个目标贡献一层; 目标的实际值由所有者从当前全部层推导出来, 写到真实对象上. "
      "撤销只删自己那一层, 所有者重新推导, 重新写. 没有人写回旧值, 所以逆与状态无关. "
      "这就是贡献键加上一个推导; 包装层与组合层的推导是沿链的折叠:")
   (MB (&= (&eff $s) (App $fold (&chain $s) $base)) ",")
   (P "链只取决于多重集, 所以实际值也只取决于存活层的多重集. 类比是Nix模块系统的" (Code "mkOverride")
      ", Emacs的advice, Racket的parameterize.")
   (Ul (Li (B "值层") ": 设成某个值. 取优先级最高的那些层, 值去重之后: 没有就是" $base
           " (所有者装上时记下的原值), 恰好一个就是这个值, 多于一个是冲突, 用" $base
           "并报告冲突各方. 两个插件都要" (Code "ipv4first") "不算冲突. 不提供" (Q "先到者生效") ".")
       (Li (B "包装层") ": 包一层函数, 链从外到内依次包住" $base ". 这就是猴补丁. 包装函数不可比较, "
           "全序取 (优先级降序, 标记, 这一层在该插件程序里的序号); 程序是确定的, 所以全序与调度无关. "
           "所有者在真实对象上只装一次一个固定的函数 (蹦床), 每次调用按当时的链调用: "
           "别人先前取到的引用也走链. 一次调用开始时取链的快照, 固定这次调用经过哪些层以及次序, 途中加入的层不参与; "
           "每一跳再检查这一层是否仍存活, 途中撤掉的层被跳过. 所以撤层不打断其他正在进行的调用.")
       (Li (B "组合层") ": 包装层的" (Code "next") "在层手里, 一层不调它就遮住里面所有的层. "
           "组合目标把控制权交给所有者 (来源是Beta的" (Code "inner") "与CLOS的方法组合): "
           "每层只能取五种角色之一, 拿不到" (Code "next") ": 观察, 改参数, 认领 (由它代替基函数), 改结果, 环绕观察."))
   ((Theorem #:id "thm-layer")
    (Ol (Li "值层, 包装层, 组合层的实际值 (即推导" (&eff $s) ", 不是真实对象) 与冲突各方都只取决于层的多重集.")
        (Li "值层: 没有层时是" $base "; 单独一层即其值; 最高优先级的层都要同一个值时不算冲突; "
            "要不同的值时用" $base "并报告各方.")
        (Li "组合层: 除非在改写后的参数上最高优先级的认领者恰好一个, 基函数总在改写后的参数上运行; 认领发生冲突时, 哪一方都截不走调用; "
            "加一层观察或环绕观察, 实际函数不变.")
        (Li "汇总定理对实际值同样成立: 启动程序的读取看不见可能与它相遇的层时 (例如不读层), 两次调度与静态组装的每个目标的实际值, 值层的冲突各方都相同; "
            "卸载一方之后与影子执行也是如此, 不同fiber的层可以相同.")
        (Li (B "对照") ": 同样的操作序列 (A设x, B设x, 先撤销A), 覆盖式的变量存储写回A之前的值, "
            "与只有B的影子执行不同; 分层剩下B的那一层, 与影子执行相同.")))
   (P "第5条就是本节的动机写成的定理. 另外几个小功能也都归结为" (Q "只取决于层的集合") ":")
   (Ul (Li (B "并列报告") ": 两个插件的包装层落在同一优先级上时, 谁在外由标记的字典序决定, 次序固定, 但没有人选过; "
           "所有者把它们列出来作为诊断.")
       (Li (B "对象目标") ": 几个成组改的方法 (例如" (Code "webServer.register") "与"
           (Code "registerUpgrade") ") 原子地一起加层; 每个目标的实际值只看它自己名下的层, 所以成组只关乎原子性.")
       (Li (B "相对声明") ": 借AspectJ的" (Code "declare precedence") ", 一层可以声明排在某些标记的层之外, "
           "而不必选一个数. 链从里往外搭, 成环时取剩下的最大者并报告这个环. 结果只取决于存活层的集合; "
           "没有人声明时就是原来的链; 没有打破环, 也没有两个相同的层时, 每个声明都被满足; "
           "两层都没有声明时, 原来的链中在外的那层仍在外, 有环被打破时也一样. "
           "只提供" (Q "之外") ": 从里往外搭只挪声明者; " (Q "之内") "混进来, 按固定方向搭就会挪动另一类声明的目标 "
           "(这是设计上的推理, Rocq只证明了上面四条).")
       (Li (B "外部写入") ": 所有者之外的代码写了目标, 缺省记为漂移, 从此不再写, 也不写回; "
           "目标也可以声明" (Q "外部写入成为" $base) ": 层照旧胜出, 没有唯一的值时外部写入立刻生效."))
   (P "所有者本身不在演算里, 它是服务的实现. 它的正确性是一个不变式: 任何时刻, 真实对象等于当前存活层的实际值 (没有漂移时). "
      "这一条没有形式化证明, 而是用对拍检查: EDSL运行时的所有者在随机调度下每一步核对真实对象与从Rocq抽取的推导, "
      "两万次运行, 六十多万个快照全部一致. 进程全局的独占是" (Em "假设") ": 我们管不住任意npm代码, "
      "所有者只能在每次写之前核对真实对象仍是自己上次写的值, 不是就报告漂移.")
   ((Example #:id "ex-dns")
    "在真实的dsh上, whale的改写把DNS资源换成一层" (Code "ipv4first") ", 另一个插件以优先级1要" (Code "ipv6first")
    "; 对照两个覆盖式的插件. 同一序列, 每步读进程的解析序 (宿主启动时是" (Code "verbatim") "):"
    (Tab (HRow "步骤" "分层" "覆盖式")
         (Row "两者装上" (Code "ipv6first") (Code "ipv6first"))
         (Row "都停用" (B (Code "verbatim")) (Code "ipv4first"))
         (Row "启用X" (Code "ipv4first") (Code "ipv4first"))
         (Row "再启用Y" (Code "ipv6first") (Code "ipv6first"))
         (Row "先停X" (Code "ipv6first") (Span (B (Code "ipv4first")) " (Y还在)"))
         (Row "再停Y" (B (Code "verbatim")) (Code "ipv4first")))
    "分层的一列每一步都等于存活层的实际值. 覆盖式的一列正是" (Ref "thm-layer")
    "第5条: 先停X时X写回它装上前的值, 把还在的Y的值换掉; 都停之后留下的是某个已卸载插件的值.")
   (P "第一次运行时分层的一列也错了: 原插件在模块顶层就调用了" (Code "setDefaultResultOrder(\"ipv4first\")")
      ", 改写导入它时把所有者写的值改掉, 所有者记为漂移, 从此不再写. 修法在改写一侧: 导入之后把解析序还回去. "
      "这说明" (Q "进程里别的代码不直接写目标") "这条假设, 对改写的插件要由改写者兑现. "
      "开启" (Q "外部写入成为" $base) "也救不了: 原插件那次写入会成为" $base ", 全部停用之后留下的是它.")
   (P "目标没有所有者时 (配置文件, 别的进程, 外部服务上的设置), 只能按覆盖式处理, 作为只可撤销的资源: "
      "可撤销的前提是同一个目标只有一个写者, 这样的插件拿不到合流. 分层也不保证两个包装放在一起是对的: "
      "它保证链与调度无关, 一个不调" (Code "next") "的包装遮住里面所有的层, 这是插件的语义, 不是生命周期.")

   (H2. "在宿主上的检验" #:id "sec-host")
   (P "贡献键对宿主提出三条要求: " (B "H1") " 贡献经调用者的fiber登记; " (B "H2")
      " 宿主的表是存活贡献的函数, 撞名不抛错而是记成冲突; " (B "H3") " 标记由宿主按调用者所属的loader条目填写.")
   (Ul (Li (B "检查器") ": 宿主桩加一个贡献模式 (H1, H2), 插件代码一行不动, 重跑全部场景. 50个见证变成39个: "
           "路由泄漏全部消失, 其余类别 (进程级状态, 读一次服务并复用上下文, 插件内部的序号表, 键层面的服务名冲突) 一个不少, "
           "也没有新问题.")
       (Li (B "真实宿主") ": 在dsh 0.2.2-rc.5上只改" (Code "webServer") "一个文件 (59行) 实现H1, H2, 重跑8个场景. "
           "先占住一条路由再启用的5个插件, 原来内层fiber FAILED, 停用后旧处理器仍在应答, 撤掉占位之后装不回去; "
           "现在都正常. dsh-mobile-plugin停用后原来挂着286条旧路由 (这是运行时实际挂上的条数. 前面的224条只算了审计的26个插件中的25个, 统计口径没有记录, 两个数不能直接比较), 现在是0条. "
           "dsh-free-search原来把设置接口静默地让给占位者, 现在那条路径回409, 冲突显式化, 谁都不生效; "
           "代价是冲突期间路径对双方都不可用, 插件也收不到通知."))
   (Tab (HRow "问题" "贡献键与分层")
        (Row "泄漏与装不回去" "消除 (经H1); 这是宿主的一致性, 演算本来就假定登记有撤销项")
        (Row "跨插件撞名 (路由, 工具名, 提示段)" "按构造合流: 私有名不冲突, 公开名的冲突与次序无关, 不会使fiber失败")
        (Row "中间件链的次序" "确定: 次序是贡献集合的函数, 语义上谁在前写在优先级里")
        (Row "进程全局的覆盖" "分层: 有所有者的目标拿到合流")
        (Row (Code "dshRemote") (Span "不覆盖: 这是键本身的冲突, 见" (Note2 "笔记2")))
        (Row "读一次服务, 复用上下文" (Span "不覆盖: 见" (Note1 "笔记1") "的可选依赖"))
        (Row (Span (Code "globalThis") "槽, 外部资源") "不覆盖: 前者应当改成提供出去的服务, 后者只能做了再撤"))

   (H2. "给Cordis与dsh的建议" #:id "sec-csuggest")
   (P "Cordis与dsh现在不这样做. 保持" (Code "register") "的签名, 便于迁移:")
   (CodeB "// 私有路由: 挂在 /plugins/<entry-id>/ 下, 不与任何别的插件冲突
ctx.webServer.register({ path: 'state', handler })

// 公开路由: 显式声明; 撞名时双方都不生效, 宿主在诊断中报告冲突
ctx.webServer.register({ path: '/token-diet', public: true, handler })

// 中间件: 按 (priority, entry-id, 登记序号) 排序, 与装载次序无关
ctx.on('tools/pre-execute', handler, { priority: 10 })")
   (P "返回值仍是disposer, 用于提前撤销; 不调用它也不会泄漏. disposer撤回的是这次登记自己的那一份 (相当于"
      (Ref "sec-oplib") "中把这次登记放进子fiber再撤销), 同时去掉对应的撤销项, 并且是幂等的. 它不能只是"
      (Q "删掉一个相同的条目") ": 那样卸载时累加器里的逆会再删一次, 删掉别人登记的同值条目. 冲突策略有两种都对置换不变: 默认" (Q "都不生效并报告")
      ", 或者" (Q "唯一最高优先级者生效") "; 不能用的是现在的" (Q "先到者生效")
      ". 宿主服务上被猴补丁的方法 (" (Code "tools.register") ", " (Code "userQuestions.ask")
      "等) 应当由服务自己提供加层的接口, 不再暴露可写的方法.")

   (H2. "Rocq对应" #:id "sec-rocq")
   (P "服务都在cordis-rocq仓库的" (Code "theories/Services/") "下, 标记改写在" (Code "theories/Ext/") "的" (Code "Hygiene.v") "与" (Code "GHygiene.v")
      ". 它们都是核心的服务实例, 核心不引用它们, 都不依赖任何公理.")
   (Tab (HRow "本文" "Rocq" "文件")
        (Row (Span (Ref "thm-contrib") "的第1, 2条") (Code "resolve_perm, contrib_well_behaved, contrib_inverse_uniform, contrib_token_irrelevant, contribute_total, contribute_commute, read_commute, private_isolated, contribute_read_not_commute")
             (Code "Contrib.v"))
        (Row (Span (Ref "thm-contrib") "的第3条") (Code "sort_unique, prio_order, chain_perm, parties_perm, parties_in") (Code "ContribOrder.v"))
        (Row (Ref "thm-contrib-conf") (Code "contrib_hyps, covers_no_read, vmeet_hyps, covers_vis, contrib_confluence, contrib_static, contrib_recovery_perm, contrib_recovery, chain_confluence, chain_static, contrib_noread_recovery")
             (Span (Code "ContribConf.v") ", " (Code "ContribOrder.v") ", " (Code "TokenRefine.v")))
        (Row (Span (Ref "sec-contrib") "中的令牌") (Code "token_contrib_recovery, token_covers_no_read, sim_step, sim_run, contrib_meet_recovery, contrib_noread_recovery")
             (Span (Code "TokenContrib.v") ", " (Code "TokenRefine.v")))
        (Row (Ref "thm-hygiene") (Code "opat_retag, hprog_tagged, hyg_hyps, hyg_covers, hyg_covers_rev, hyg_vmeet, hyg_confluence, hyg_static, hyg_recovery, read_other_cons")
             (Code "Hygiene.v"))
        (Row (Ref "thm-ghygiene") (Code "gresolve_private_local, rank_filter, bad_own, strata_own, priv_needs_closed, hread_closed, ghprog_tagged, ghprog_closed, ghyg_hyps, ghyg_revertible, ghyg_covers, ghyg_covers_rev, ghyg_confluence, ghyg_static, ghyg_recovery")
             (Span (Code "ContribGuard.v") ", " (Code "GHygiene.v")))
        (Row (Ref "thm-guard") (Code "effective_perm, gresolve_perm, gchain_perm, gparties_perm, effective_true, gresolve_true, pos_no_bad, pos_effective_fix, pos_effective_least, pos_effective_mono, neg_two_fixpoints, neg_both_bad, effective_sound, stratified_no_bad, gcontrib_hyps, gcontrib_revertible, gcontrib_confluence, gcontrib_recovery") (Code "ContribGuard.v"))
        (Row (Ref "thm-frozen") (Code "frozen_contrib_hyps, frozen_host_view_respects, equal_puts_not_revert_independent") (Code "FrozenContrib.v"))
        (Row (Span (Ref "thm-frozen") "之后的恢复") (Code "frozen_recovery, listeners_recovery") (Code "RecoveryAfter.v"))
        (Row (Span (Ref "thm-layer") "的第1, 2条") (Code "eff_perm, comb_perm, eff_val_absent, eff_val_single, eff_val_agree, eff_val_conflict") (Code "Layer.v"))
        (Row (Span (Ref "thm-layer") "的第3条") (Code "comb_base_reached, comb_no_claim, comb_claim_unique, comb_claim_conflict, comb_inert") (Code "Layer.v"))
        (Row (Span (Ref "thm-layer") "的第4, 5条") (Code "layer_confluence, layer_static, layer_recovery, comb_confluence, comb_static, comb_recovery, layer_vs_store") (Code "Layer.v"))
        (Row (Span (Ref "sec-layer") "中的并列, 对象, 外部写入") (Code "wparties_perm, cparties_perm, ties_nil, eff_local, eff_other, comb_local, comb_other, eff_val_base, eff_val_base_shows") (Code "Layer.v"))
        (Row (Span (Ref "sec-layer") "中的相对声明") (Code "csort_perm, csort_respects, csort_free, cchain_perm, cchain_plain, cchain_respects, cchain_free")
             (Span (Code "ContribOrder.v") ", " (Code "Layer.v")))
        (Row (Span "引言中的反例") (Code "register_lookup_same_not_indep, on_emit_not_indep, store_revertible, store_not_confluent")
             (Span (Code "Registry.v") ", " (Code "EventBus.v") ", " (Code "Tiers.v")))
        (Row (Span "引言中原有的服务模型") (Code "registry_hyps, listeners_hyps, listeners_confluence, regbus_well_behaved, regbus_inv_uniform, regbus_revert_indep, regbus_token_relevant, regbus_not_commute")
             (Span (Code "RegistryConf.v") ", " (Code "Listeners.v") ", " (Code "EventBus.v"))))
   ))
