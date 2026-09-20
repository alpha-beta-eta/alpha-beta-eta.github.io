#lang racket
(provide dsh1.html)
(require SMathML)
(define App (&split 2))
(define (Rn str)
  (Mi str #:attr* '((mathvariant "normal"))))
(define $simeq (Mo "&simeq;"))
(define $isin (Mo "&isin;"))
(define $++ (Mo "++"))
(define-infix*
  (&++ $++))
;components
(define $Prog (Mi "Prog"))
(define $Done (Mi "Done"))
(define $Bool (Mi "Bool"))
(define $deps (Mi "deps"))
(define $body (Mi "body"))
(define $xdeps (Mi "xdeps"))
(define $xopt (Mi "xopt"))
(define $xprovs (Mi "xprovs"))
(define $xbody (Mi "xbody"))
(define $lift (Mi "lift"))
(define $comp (Mi "comp"))
(define $comp^ (^ $comp $prime))
(define $present (Mi "present"))
(define (&present c) (app (_ $present $gamma) c))
(define $held (Mi "held"))
(define $Inactive (Mi "Inactive"))
(define $Unloading (Mi "Unloading"))
(define (Inactive z) (app $Inactive z))
(define $entry (Mi "entry"))
(define (&entry a) (app $entry a))
(define $nil (Mi "[]"))
(define $kept (Mi "kept"))
(define $gk (Mi "gk"))
(define (Rule str) (Mi str))
(define $O-Restart (Rule "O-Restart"))
(define $O-React (Rule "O-React"))
(define $L-Begin (Rule "L-Begin"))
(define $L-Step (Rule "L-Step"))
(define $L-Divert (Rule "L-Divert"))
(define $L-Leave (Rule "L-Leave"))
(define $L-Undo (Rule "L-Undo"))
(define $X-Begin (Rule "X-Begin"))
(define $X-Step (Rule "X-Step"))
(define $X-Divert (Rule "X-Divert"))
(define $X-Leave (Rule "X-Leave"))
(define $I-React (Rule "I-React"))
(define (Lab r . x*) (apply App r x*))
(define (RuleLi name pre* . eff*)
  (apply Li (B name) ": 若" (append pre* (list ", 则") eff*)))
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
(define (Note3 . x*)
  (apply A x* #:attr* '((href "dsh3.html"))))
(define dsh1.html
  (TnTmPrelude
   #:title "deepseek harness笔记1"
   #:css "styles.css"
   (H1. "deepseek harness笔记1")
   (P (Note0 "笔记0") "给出了插件生命周期的核心模型和它的元理论, "
      "最后把结果汇总成一个定理: 若服务满足规格, 插件满足义务, 系统就有安全, 活性, 恢复, 合流四层保证. "
      "随后我们按这四层审计了npm上下载量最高的26个第三方dsh插件: "
      "0个到第3层, 5个到第2层, 7个到第1层, 14个不在模型之内. "
      "不在模型内的一部分是真正的bug (猴补丁, " (Code "globalThis") ", " (Code "internal/*")
      "钩子), 应当保持排除; 另一部分是模型缺少相应的机制. 缺的主要有三样, 按影响的插件数排列:")
   (Ol (Li (B "可选依赖") ": 有就用, 没有不等. 审计中这个问题涉及过半插件: 读未注入的服务, 或者按它在不在决定启动时登记什么. 其中多数写成依赖它的子fiber就能表达, 只有父fiber按它在不在分支时才需要本文的扩展, 这样的插件有12个 (见" (Ref "sec-regrade") ").")
       (Li (B "编排者") ": 插件市场, 自更新, bundle这类插件安装, 移除, 重启别的插件或自己.")
       (Li (B "交集生命期") ": 效应挂在另一个fiber (如agent的上下文) 上, 任一方结束即撤销."))
   (P "本文给出这三项扩展, 每项都说明规则, 插件的义务, 以及在义务之下哪几层保证仍然成立. "
      "三项都和核心隔离: 核心的规则不改动, 扩展只单向依赖核心. "
      "做法是在能归约的地方把扩展的每一步归约为核心的一步: 要么就是核心在某张按状态选定的组件表下的一步, "
      "要么是一个不碰服务状态, 也不碰累加器的簿记步. "
      "核心的定理都对任意组件表陈述, 所以单步的结论 (保持性, 顺序) 直接沿用, 进展经过一次换表也能沿用, "
      "只有核心没有的步 (如group严格版本中的摘除) 需要新的证明. 编排者一节另有四种常见的形状: 监督者, 由fiber发出的编排, group按id对账成员, 带数据的更新与升级. "
      "可选依赖一节最后说明可替换性 (外界看不出区别的两个插件可以互相替换) 在可选依赖下照样成立.")
   (P "术语和记号沿用笔记0. 扩展在Rocq中形式化 (cordis-rocq仓库的" (Code "theories/Ext/")
      "), 对应关系见" (Ref "sec-rocq") "; 可运行的原型是" (Code "programs/cordis3.rkt")
      ", 下面的例子都取自它.")

   (H2. "可选依赖" #:id "sec-opt")
   (P "审计中最常见的写法是这样的:")
   (CodeB "const llm = ctx.get('llm')   // 没有 inject
if (llm) { ... 登记 A ... } else { ... 登记 B ... }")
   (P "作者这样写, 是为了在缺少" (Code "llm") "的宿主上不停在PENDING. "
      "但核心模型只有必需依赖, " (Code "ctx.get") "读未声明的服务不在保证范围之内; "
      "而且" (Code "llm") "此刻在不在取决于它的提供者是否恰好先激活, "
      "所以登记了什么取决于调度, 合流不成立.")
   ((Definition #:id "def-xcomp")
    "带可选依赖的组件由以下部分组成: 必需依赖" (app $xdeps $c) ", 可选依赖" (app $xopt $c)
    ", 可能提供的键" (app $xprovs $c) ", 事件处理器, 以及启动程序"
    (MB (&: (app $xbody $c) (&-> (@-> $K $Bool) $Prog)) ",")
    "它按" (Q "哪些可选依赖在场") "选择变体.")
   ((Definition #:id "def-present")
    "状态" $gamma "下组件" $c "的" (B "在场集") (&present $c) "是" (app $xopt $c)
    "中当前可见 (提供者Active) 的键, 按声明的顺序排列.")
   (P "语义的关键是在场集变化时怎么办. 我们规定: fiber在开始加载时取定在场集" $S
      ", 运行变体" (app (app $xbody $c) (: $isin $S)) "; 在场的可选依赖进入它的视图, "
      "程序可以在其上执行操作. 加载中或Active的fiber, 只要当前的在场集不再等于" $S
      ", 就中途放弃或离开, 之后按新的在场集重新加载. 出现和消失两个方向都重载. "
      "若出现时不重载, 终态中的" $S "就取决于提供者是否恰好先激活, 合流一般不成立 (反例见" (Ref "rem-reluctant") "). "
      "可选依赖从不阻止激活: fiber能否激活只取决于必需依赖.")
   ((Definition #:id "def-xrules")
    "扩展的规则如下, 未列出的标签都是核心规则."
    (Ul (RuleLi (Lab $X-Begin $n) (list $n "是" (Inactive $bottom)) $n "先取" (&= $S (&present $c))
                ", 再走核心的" $L-Begin ".")
        (RuleLi (Lab $X-Step $n) (list "在场集仍是" $S) "走核心的" $L-Step
                " (核心目标改变后, 剩下的迭代照样可以落地, 见" (Note0 "笔记0") "; 在场集改变之后的落地不在扩展之内).")
        (RuleLi (Span (Lab $X-Divert $n) ", " (Lab $X-Leave $n))
                (list "核心的" $L-Divert "或" $L-Leave "可走, 或者在场集已不是" $S)
                $n "进入" $Unloading ".")))
   (P "这些规则可以直接读成核心规则. 让fiber的组件是二元组" (tu0 $c $S)
      ", 即基组件和它开始加载时的在场集, 核心的组件表取")
   (MB (&= (app $deps (tu0 $c $S)) (&++ (app $xdeps $c) (@ (: $S $cap (app $xopt $c))))) ",")
   (MB (&= (app $body (tu0 $c $S)) (app $lift (app (app $xbody $c) (: $isin $S)))) ",")
   (P "提供的键与" $S "无关, " $lift "把程序中spawn的组件" $c^ "记为" (tu0 $c^ $nil)
      ", 事件处理器列表中的每一项" $c^ "同样记为" (tu0 $c^ $nil) ". 于是:")
   ((Theorem #:id "thm-xcore")
    "扩展的每一步是以下三者之一: 核心在上述组件表下的一步; 给一个Inactive的fiber换上当前的在场集, "
    "再走核心的" $L-Begin "; 核心的" $O-Restart ". 没有任何可选依赖时 (每个fiber记下的在场集都为空), "
    "扩展的每一步就是核心的一步.")
   (P "第三种情况对应" (Q "可选依赖出现了, 核心目标却没有变") ": fiber此时未被请求移除, "
      "否则核心目标已是⊥, 走的是核心的" $L-Divert "或" $L-Leave ". "
      "换组件只发生在Inactive的fiber上, 而核心的良构性只在fiber已安装时读它的依赖, 所以换组件保持良构性. "
      "原型里这一点更直接: 在场的可选依赖记在视图中, 在场集一变, 视图就与应有的视图不符, "
      "核心已有的" (Q "视图不符就卸载") "规则自然使fiber重载.")
   ((Definition #:id "def-xobl")
    "带可选依赖的组件表满足义务, 如果"
    (Ol (Li (B "有界") ": 每个变体的每条路径都不超过某个界;")
        (Li (B "有秩") ": 有一个有界的秩, 沿提供, spawn, 事件处理器, " (Em "以及可选依赖") "的边严格递增;")
        (Li (B "完整提供") ": " (Em "每个") "变体到达" $Done "的每条路径都提供组件可能提供的全部键.")))
   (P (Q "有秩") "这一条意味着, 组件不能把自己提供的键列为自己的可选依赖, 否则它的秩就要严格大于它自己. "
      "这正是需要的: 否则fiber一激活, 自己就出现在自己的在场集里, 随即重载, 撤回, 再加载, 无限循环. "
      "两个互为可选依赖的组件同理.")
   ((Theorem #:id "thm-opt")
    "设组件表满足" (Ref "def-xobl") "的义务, 服务满足笔记0中相应层的规格, 其中相遇受控对所有变体" (tu0 $c $S) "陈述."
    (Ol (Li (B "安全") " (不需要义务): 扩展执行可达的状态都良构, 因而笔记0中的顺序性质 "
            "(提供者比依赖者活得久, 整个卸载等依赖者离开等) 都成立.")
        (Li (B "活性") ": 从可达状态出发, 扩展的生命周期步没有无限执行; "
            "没有扩展规则可用时, 状态按核心的意义是稳定的, 并且每个Active的fiber的在场集都是当前的.")
        (Li (B "恢复") " (服务可撤销): 笔记0的恢复精确性对任意扩展执行成立.")
        (Li (B "合流") " (服务可合流, 每个变体完整提供): "
            "设两次扩展执行的编排输入留下同一个基组件序列 (按插入次序), 两次执行都最终静止且不含失败的fiber. "
            "把Inactive的fiber过时的在场集换成终态的在场集之后, 两个终态在重命名意义下一致, "
            "并且对应的Active的fiber运行同一个变体. 被spawn的组件和作为处理器运行的组件也可以声明可选依赖 "
            "(对处理器只是组件表允许它, 秩的义务覆盖它: 与笔记0一样, 合流的执行不含运行期的反应).")))
   (P "下面按层说明证明的要点.")
   (Ul (Li (B "安全") "由" (Ref "thm-xcore") "和换组件保持良构性得到.")
       (Li (B "进展") "要用核心的" (Q "静止即稳定") ". 它要求子fiber的组件是父组件的程序可能spawn的, "
           "而给子fiber换上在场集之后, 它的组件" (tu0 $c^ $S^) "不再字面地等于父程序中的"
           (tu0 $c^ $nil) ". 办法是换一张组件表: 它与" $comp^
           "只差在事件处理器列表上, 把当前状态中子fiber的组件都列进去. "
           "生命周期规则不读事件处理器列表, 所以两张表走同样的生命周期步, 而这张表满足核心的前提.")
       (Li (B "终止") "需要新的度量. 核心的度量读核心目标, 而可选依赖刚出现的fiber核心目标没变, 却必须重载. "
           "新的度量形状与核心相同, 只改两处: 加载中或Active的fiber算作" (Q "在目标上")
           ", 要求在场集仍是当前的且核心目标等于它的视图; 卸载将尽或Inactive的fiber会不会再加载, "
           "按它换上当前在场集之后的目标判断. 一个fiber的一步, 不改变秩不高于它的fiber所读的键 "
           "(必需的和可选的) 的可见性, 因而也不改变它们的在场集; 这里用到秩沿可选边递增. "
           "于是按秩分层的度量向量仍然按字典序下降.")
       (Li (B "恢复") ": 换组件不碰存储, 也不碰任何累加器, 所以保持核心的影子不变式; 其余步都是核心步.")
       (Li (B "合流") "的核心是: 静止且没有失败时, 一个fiber是Active, 当且仅当它没有被请求移除, 且它的" (Em "必需") "依赖都由Active的fiber提供. "
           "否则它是" (Inactive $bottom) ", 而换上当前在场集之后它的目标可解析, " $X-Begin
           "可走, 与静止矛盾. 这个不动点方程只涉及基组件, 沿秩只有一个解, 所以两个终态的Active集合相同. "
           "在场集由Active集合决定, 所以也相同. 服务状态一层沿用笔记0的理想轨迹. "
           "含spawn时, 规范名的秩归纳对根和子fiber是同一个论证: 两个对应的fiber起初只知道基组件相同 "
           "(根由插入的次序给出, 子fiber由父fiber轨迹中的spawn事件给出), "
           "在场集相同由更低秩上的对应得到, 因为每个可选键的提供者秩更低; 于是完整的组件也相同."))
   ((Remark #:id "rem-child")
    "子组件的可选依赖碰上的是笔记0的两处检查. 一处是进展用的: 子fiber的组件出现在父组件程序的spawn中; "
    "另一处是理想轨迹不变式: 子fiber的组件等于父fiber轨迹中的spawn事件. 两处都按组件的完整值比较, "
    "而父程序里写死的spawn目标是" (tu0 $c^ $nil) ", 子fiber的组件却要记下它的在场集" (tu0 $c^ $S^)
    ". 这绕不过去: 子fiber的组件必须记下在场集, 因为在场集决定它运行哪个变体, 依赖哪些键. "
    "办法是在扩展一侧把这两处检查换成只比较基组件, 核心不改. 理想轨迹不变式以及用到它的合流部分照抄一份, "
    "唯一的改动是在每个fiber的组件都换成基组件的状态上读它; 这份照抄对任意组件类型成立, "
    "只要spawn目标是它自己的基组件, 并且取基组件不改变秩, 取基组件为恒等时它就是核心 (这一点显然, 但没有写成引理). "
    "进展一侧沿用上面换组件表的办法. 两个对应的fiber完整组件相同, 不再由不变式直接给出, "
    "而是在秩归纳的每一层, 凭更低秩上的对应补上 (见上面合流一条).")
   ((Example #:id "ex-assistant")
    "组件assistant可选依赖llm. 有llm时它往llm登记自己, 并提供用llm的summarize; "
    "没有时提供退化的summarize. 两个变体都提供skills. 先装assistant, 后装llm时, 原型的记录是 "
    "(Rocq中的对应是一个更小的系统, 只检查两种安装顺序终态相同; 移除llm一段只在原型中检查):"
    (CodeB "实例 25 (插件 assistant) 开始加载, 依赖 (服务 . 编号): (), 在场的可选依赖: ()
...
实例 28 (插件 llm) 开始加载, 依赖 (服务 . 编号): ()
提供 llm (编号 29)
加载完毕 -> active
实例 25 (插件 assistant) 开始卸载, 原因: 依赖变化, 原视图 (), 现在应为 ((llm . 29)); 在场的可选依赖从 () 变为 (llm)
...
实例 25 (插件 assistant) 开始加载, 依赖 (服务 . 编号): ((llm . 29)), 在场的可选依赖: (llm)")
    "按相反的顺序安装则一开始就选用llm的变体. 两种顺序 (以及随机的调度) 最终到达同一个状态. "
    "再移除llm时, llm的卸载被守卫挡住, assistant先卸载, 撤掉它在llm上的登记, 再按退化的变体加载.")
   ((Remark #:id "rem-reluctant")
    "可选依赖出现时也要重载, 这一点不能省. OSGi的Declarative Services对可选引用有两种策略: "
    "默认的reluctant在可选服务后来出现时不重新激活组件, greedy则重新激活. 本节的规则是greedy的. "
    "把它改成reluctant, 即只在选中的可选键消失时重载, 出现时不重载, 合流就不成立. "
    "Rocq中用" (Ref "ex-assistant") "对应的小系统 (B可选依赖A提供的llm) 算出: 同样的编排输入, 两种调度都最终静止且不含失败的fiber, "
    "但先启动B的那一次, B停在不用llm的变体上, 登记的工具也不同. 在greedy的规则下, 这个状态不是静止的, B必须重载. "
    "所以要对任意组件表保证结果与激活次序无关, 可选引用必须是greedy的.")

   (H3. "可替换性" #:id "sec-xsubst")
   (P "可替换性说的是: 外界看不出区别的两个插件, 可以互相替换. 它的核心版本陈述还在变, 没有写进" (Note0 "笔记0")
      ", 这里只交代本节要用的形式. 观察者比较服务状态所用的关系按键给出, 记为" (_ $R $k) ", 比较操作输出的关系记为" (_ $O $k)
      "; 另有一组" (B "单侧键") ", 它们的绑定在每一侧各自成立, 不与另一侧配对, 也没有组件依赖它们. "
      "两个程序相关, 指它们逐步对应: 对应的操作在相关的状态上同时失败或同时成功, 后继状态, 逆, 输出都相关, provide的初始状态相关, spawn的组件相同. "
      "此外一侧可以多走几步: 在本次加载自己提供过, 且不在依赖中的键上做不失败, 且 (连同逆) 不破坏关系的操作; "
      "在另一侧同一个键上的操作之前多做一次纯读取; provide一个单侧键. "
      "两张组件表逐行相关 (依赖, 提供, 处理器都相同, 程序相关) 时, 一张表从初态出发的每次执行, 都对应另一张表的一次执行, "
      "终态相关, 去掉" (Em "全部") $L-Step "与" $L-Undo "之后 (不只是多走的那些), 其余标签逐个对应, 所以实质内容主要在终态的关系上; 左边以静止结束时, 右边追平之后也以静止结束. 两个方向都成立. "
      "核心版本在Rocq的" (Code "Subst.v") " (同形状, 一步对一步) 与" (Code "SubstSkip.v") " (允许一侧多走) 中.")
   ((Theorem #:id "thm-xsubst")
    "设两张带可选依赖的组件表逐行相关: 必需依赖, 可选依赖, 可能提供的键, 事件处理器都相同, "
    "对每个在场集" $S ", 两边的变体" (app (app $xbody $c) (: $isin $S)) "按上面的意义相关, 并且必需依赖与可选依赖都不是单侧键."
    (Ol (Li "左表从初态出发的每次扩展执行, 都对应右表的一次扩展执行, 终态相关, 去掉全部" $L-Step "与" $L-Undo "之后其余标签逐个对应. 反方向同样成立.")
        (Li "左边的执行以扩展意义下的静止结束时 (没有扩展规则可用), 右边有一次对应的执行也以扩展意义下的静止结束. 反方向同样成立.")))
   (P "可选键不能是单侧键, 因为在场集必须两边看来一样. 扩展的规则比核心多读状态: " $X-Begin "按哪些可选键可见来选在场集, "
      $X-Step ", " $X-Divert ", " $X-Leave "要问在场集是否仍是当前的. 非单侧键的可见性在相关的状态上两边一致, "
      "所以在场集, 以及" (Q "是否仍是当前的") ", 两边一致, 重选在场集保持关系. "
      "另一个要点是: 右边为追上左边而多走的内部步也必须是扩展步, 而内部的" $L-Step "只在在场集仍是当前时才是" $X-Step
      ". 为此核心的单步模拟记下了每个内部步做了什么: 内部" $L-Step "只为对上左边的" $L-Step
      "而走, 在对应的fiber上, 不改任何键的可见性, 也不改任何fiber的组件, 所以对应的fiber一路保持当前. "
      "静止的版本分三步: 扩展的静止推出核心读法下的静止 (核心能开始的fiber, 重选在场集之后扩展也能开始; 在场集过时的fiber可以走扩展的离开); "
      "核心的追平只走" $L-Undo ", 扩展照核心的规则读这一步; 右边追平到核心的静止之后, 扩展的静止再由左边带过来.")
   (P "核心一侧还有两件事, 这里没有做: 把汇总定理的前提搬到换行之后的表, 以及把新表的执行追回旧表, 在旧表上用汇总定理再把结论带回来. "
      "所以对可选依赖, 目前得到的是执行的双向对应与静止. 加上" (Note3 "笔记3") "的失败视图, 执行的双向对应也成立 ("
      (Code "errors/theories/SubstOptionalVF.v") ").")

   (H2. "编排者" #:id "sec-orch")
   (P "审计中有6到7个插件本质上是编排者: 插件市场装卸插件, 插件自更新, bundle装配一组子插件. "
      "它们装上的插件不随编排者卸载而消失: 安装写在配置里, 下次启动仍在. "
      "这与spawn不同, spawn出的子fiber是父fiber的效应. 所以编排者不建模为父fiber, "
      "而是建模为" (B "输入源") ": 它发出编排输入 (插入, 移除, 重启, 重置), "
      "按插入序号指称根fiber, 交给笔记0中与生命周期步交错的执行. 它依据的状态是外部持久的配置, 不是服务. "
      "这一项扩展不新增任何规则.")
   ((Definition #:id "def-orch")
    "编排者的义务:"
    (Ol (Li (B "只编排根") ": 只对插入的根fiber发移除, 重启, 重置, 从不直接移除启动时spawn的子fiber. "
            "输入按插入序号指称, 这一条是内建的.")
        (Li (B "有限") ": 在一次会话中只发出有限多个输入.")
        (Li (B "结果确定") ": 存活的组件 (按多重集) 只由配置决定, 不由调度决定.")
        (Li (B "不在启动中自我重启") ": 自更新放在反应中, 或交给loader.")))
   (P "此外还有一条要求, 它在模型之外: 编排要经loader的条目进行. 改loader条目再由loader协调, "
      "或者经宿主的" (Code "pluginManager.installBundle") ", " (Code "hmr.reconcileProfile()")
      " (它们先装包, 再由loader按配置重组条目), 都在模型内; " (Code "internal/*")
      "钩子, 给自己进程发SIGTERM, 自己清模块缓存热替换自己, 则是在修改运行时本身.")
   ((Theorem #:id "thm-orch")
    "编排执行本身就是演算的一次执行, 所以笔记0汇总定理的前三层对它成立, 不需要笔记0之外的义务; "
    "活性一层只对最后一个输入之后的执行成立. 对合流 (组件表满足笔记0的义务, 服务可合流): 设两次编排执行留下的存活组件是同一个多重集, "
    (Em "顺序可以不同") ", 都最终静止且不含失败的fiber, 则存在根位置的一个单射, "
    "按它给第二次执行的根重新标号之后, 两个终态在重命名意义下一致.")
   (P "笔记0中与编排交错的合流要求存活组件的顺序也相同. 去掉这一要求的证明很短: "
      "两个列表互为排列, 就有一个单射把一边的位置送到另一边; 两边的位置是同一个有限集, 有限集到自身的单射即满射 "
      "(所以它在存活位置上其实是置换, 但Rocq的定理只导出单射); "
      "用它给根标号, 其余交给笔记0中与执行方式无关的终态比较. "
      "插件市场按下载完成的任意顺序安装同一组插件, 终态一致, 这正是论文5.2.1节对loader的说法: "
      (Q "whatever instantiations and retirements the loader performs on the way, and in whatever order")
      ", 系统都停在从头加载最终配置所得的状态.")
   ((Example #:id "ex-update")
    "自更新是移除旧版本, 再插入新版本. 次序要紧: 旧版本还在时插入新版本被拒绝, "
    "因为两者提供同一个键; 必须等旧版本卸载并被移除 (它的依赖者先行卸载), 再插入新版本. "
    "这与论文4.4节的修订一致: 退役, 让生命周期规则卸载, 移除, 再重新插入. "
    "原型的测试检查了终态与直接安装新版本相同.")
   (P (B "最终稳定的对账.") " Anvil (OSDI 2024) 把Kubernetes控制器的正确性陈述为ESR (eventually stable reconciliation): "
      "期望状态不再变化之后, 集群最终到达与它相符的状态, 并保持在那里. 演算里没有显式的期望状态, "
      "合流正好定义了它: 按次序插入存活组件, 静态组装所到达的状态.")
   ((Theorem #:id "thm-esr")
    "设组件表满足笔记0的义务, 服务可合流, 编排执行在执行完最后一个输入时到达状态" $gamma "."
    (Ol (Li (B "最终") ": 从" $gamma "出发, 生命周期步在任何调度下都只能走有限步. "
            "这不需要公平性假设, 因为模型里没有持续扰动它的环境.")
        (Li (B "保持") ": 走不下去时停在静止的状态, 没有生命周期规则可用, 下一个输入到来之前什么也不变; 这个状态是稳定的.")
        (Li (B "相符") ": 这个状态与静态组装都没有失败的fiber时, 两者在重命名意义下一致.")))
   (P "与Anvil不同, 这里的相符以静态组装没有失败为条件: 程序会失败的组件在两边都失败. "
      "按" (Note3 "笔记3") "把失败按视图记录之后, 这个条件可以去掉, 含失败的静止状态同样与静态组装一致; "
      "两边的Rocq文件不互相引用, 所以没有打包成一条定理.")
   (P "下面四小节是编排者的四种常见形状: 监督者, 由fiber发出的编排, group按id对账成员, 以及带数据的更新与升级. "
      "前两种仍是编排执行, 只是把输入的来源说得更具体; group的对账在扁平读法下也是编排执行, "
      "严格版本才需要新的步; 更新与升级编译成编排输入, 也是编排执行.")

   (H3. "监督者" #:id "sec-sup")
   (P "监督者在预算内对它监督的根发重置或重启, 预算按根计 (对应OTP的重启强度, 只计次数, 不计时间窗口). "
      "失败的根只能重置: 核心的" $O-Restart "只作用于加载中或Active的fiber. "
      "监督者的策略是任意的, 不要求只在失败时出手; 一次监督执行是生命周期步, 用户的输入 (按序), "
      "以及监督者按策略在当前状态上挑的重置与重启, 三者任意交错.")
   ((Theorem #:id "thm-sup")
    (Ol (Li "每次监督执行都是一次编排执行: 去掉重置与重启之后就是用户的输入, "
            "每个根上多出的重置与重启不超过预算. 所以安全与活性直接成立.")
        (Li "设组件表满足笔记0的义务, 服务可合流. 两次监督执行只要用户的输入留下同样的存活组件序列 (次序也相同), 最终静止且不含失败的fiber, "
            "就在重命名意义下一致, 并与从头加载存活组件一致, 与重试的次数和时机无关.")
        (Li "在这样的终态里, 一个fiber只要声明的键都由Active的fiber提供, 它就是Active.")))
   (P "第2条成立, 是因为存活组件只看插入与移除, 重置与重启不改变它, 剩下的就是笔记0中与编排交错的合流. "
      "笔记0说失败是合流唯一的例外, 有了监督者, 这个例外缩小成" (Q "重试之后仍然失败") ". "
      "第3条说的是: 提供者重启之后, 依赖者不必由监督者点名就会回来; OTP中rest_for_one的效果, 在这里由目标沿依赖边自动得到. "
      "预算用完之后的升级 (移除那个根) 改变存活组件, 在这里算用户的决定, 不在定理之内; "
      "监督非根的fiber违反" (Q "只编排根") ", 也不在之内.")

   (H3. "由fiber发出的编排" #:id "sec-emit")
   (P "上面把编排者建模为演算之外的输入源, 谁发出输入不在模型里, 所以" (Q "不在启动中自我重启")
      "和" (Q "编排要经loader的条目") "只能写在模型外. 这里让发出者是一个fiber.")
   (Ul (Li (B "持久配置是一份输入记录") ": 已经执行的 (历史) 加上已经写下, 还没执行的 (队列). "
           "队列先进先出, 队首在它的规则可用时执行, 与生命周期步任意交错. "
           "暂时执行不了的输入停在队首等待, 不丢弃, 例如提供的键还与正在卸载的旧实例相交的插入 "
           "(cordis#358): 旧实例被移除之后它才执行. 没有跳过的规则, 所以永远执行不了的输入 "
           "(移除已移除的根, 序号越界, 重启失败的根) 会永远堵住它后面的输入.")
       (Li (B "用户") "向队列写任意输入.")
       (Li (B "fiber") ": Active且未被请求移除的fiber可以对事件作出反应, 把它算出的输入写进队列. "
           "它算的依据是整份记录, 也就是插件市场或group读自己的配置文件时读到的东西."))
   (P "这样" (Q "只编排根") ", " (Q "不在启动中自我重启") ", " (Q "经loader的条目")
      "三条按构造成立: 输入只能指称根, 发出是Active的fiber的反应, 启动程序里没有发出的原语, 编排手段只有四种输入. "
      "这是对fiber如何发出输入的语法限制, 没有定理以它们为前提: 用户本来就可以写任意输入. "
      "仍需作为义务的是" (Q "有限") "与" (Q "结果确定") ", 现在都是对fiber算出的输入的要求, 而且只是非形式的义务. "
      "不在启动中自我重启的本意 (避免打转) 也没有因此得到: Active的fiber每次激活都可以发出重启自己的输入, "
      "这样的循环现在算违反" (Q "有限") ".")
   ((Theorem #:id "thm-emit")
    "带发出的执行就是历史上的一次编排执行, 记录只在末尾追加, 所以前三层照样成立. "
    "两次执行的历史留下同样的存活组件 (顺序可以不同), 最终静止且不含失败的fiber时, 终态在重命名意义下一致.")
   (P "合流比较的是历史, 不约束还在队列里的输入. 审计中判为模型外的编排者, 多数卡在改loader条目的内部结构, "
      (Code "internal/*") "钩子, 给自己发SIGTERM; 按本节的形状改写 (发出只在反应里, 手段只有四种输入) 之后就在模型内, "
      "只剩" (Q "有限") "与" (Q "结果确定") "要检查. 这只是改写的形状, 不改变下一章各插件的分层.")

   (H3. "group的对账" #:id "sec-reconcile")
   (P "group改配置时, Cordis按id对成员列表做差分: 还要的成员留下, 其余的卸载, 缺的插入 (论文5.2.1节). "
      "论文说这条捷径只按终点衡量, 终点由定理80保证, 但没有单独证明. 我们分三步证明它.")
   (P (B "扁平读法.") " 成员是经记录插入的根, group是上一小节中发出编排输入的fiber, 收到新成员列表" $L
      "就写下把记录带到" $L "的输入: 按插入次序走记录中存活的成员, " $L
      "中每个组件保留第一个存活的根, 其余移除, 再插入" $L "中没有保留下来的组件. "
      "成员组件带着它的配置, 所以改了配置就是另一个组件.")
   ((Theorem #:id "thm-reconcile")
    "设" $L "没有重复; 第3条另设组件表满足笔记0的义务, 服务可合流."
    (Ol (Li (B "结果确定") ": 对账之后, 存活组件是记录中不属于本group的存活组件, 接上" $L ", 相差一个排列.")
        (Li (B "不打转") ": 若" $L "还只含本group的成员, 对同一个" $L "再对账一次, 什么也不写.")
        (Li (B "发出即完成") ": 记录以这次对账结尾的执行, 队列清空, 最终静止且不含失败的fiber时, "
            "与从头加载" (Q "非成员的存活组件加上" $L) "在重命名意义下一致.")))
   (P "第2条正是审计中dsh-free-search的写回循环缺的: group收到它已经实现的配置时不应编排. "
      "第3条就是论文" (Q "a reconciliation is complete once its instantiations and retirements have been issued")
      "在扁平读法下的证明.")
   (P (B "按依赖嵌套.") " 实现里成员是group fiber的效应: group停下时成员随之卸载, group回来时成员也回来. "
      "先不用父子边, 而用依赖边表达同样的嵌套: group提供一个键" $gk ", 每个成员都声明依赖它. "
      "成员仍是根, 所以上面三条原样成立; 此外, 任一良构状态下, 已安装的成员把" $gk
      "解析到一个绑定, 它的所有者已安装, 并且还持有撤回它的项, 所以由笔记0中卸载的守卫, "
      "还有成员解析它时, group一项也不撤. 在静止且没有失败的终态里, 成员Active当且仅当有Active的fiber提供"
      $gk ", 并且它声明的其他键都由Active的fiber提供. 用它比较两个终态, 得到的正是"
      (Q "随group停, 随group回") ", 不需要任何输入点名成员 (这里说的group是提供" $gk
      "的fiber; 只有" $gk "只由group提供时它才是那个group, 定理不假设这一点). "
      "与spawn子fiber的差别只在卸载次序: 这里所有成员先停, group才开始撤销; "
      "spawn的子fiber则在父fiber按LIFO撤到对应的项时逐个退出. 两者的终点应当相同, 但这是推理, 没有定理把两种读法联系起来.")
   (P (B "按spawn嵌套.") " 要让卸载次序也与实现一致, 成员就得是group fiber spawn的子fiber, 这就是严格的版本. 难处在于按id对账要从累加器的中间撤掉子fiber, "
      "而笔记0的不变式要求子fiber在父fiber的累加器里有对应的项, Active的fiber spawn的子fiber都还活着, "
      "累加器对得上程序的理想轨迹. 办法是让group的组件随成员列表一起变, 并让撤下的子fiber当场离开group:")
   (Ul (Li "group的组件是一族" (App $G $l) ": 它的程序依次spawn " $l
           "中的成员, 然后结束; 不同的" $l "依赖, 提供, 处理器都相同. "
           "这一族只对" (Em "可容许") "的列表有定义, 可容许由使用者给出, 而且必须分层: "
           "笔记0要求成员的秩高于group, 若每个列表都给出group, "
           (App $G $nil) ", " (App $G (li0 (App $G $nil))) ", ...就会让秩无限下降. 例如按嵌套层数分层 (" (App $G $nil) "为1层, 每套一层" $G "加1), 秩取上界减层数.")
       (Li (B "撤下") "Active的group中的一个成员, 一步完成: 成员被请求移除, 它的spawn项从累加器中删去, "
           "它不再有父fiber, 成为自己卸载的孤儿根, 没有谁等它; group的组件换成去掉这个成员的列表. "
           "这与Cordis一致: 手动撤销的效应当即离开所有者的列表 (cordis#305). "
           "#305的漏洞在这里不出现, 因为守卫看的是所有还解析某个提供的已安装fiber, 不是所有者的列表: "
           "孤儿卸载完之前, 它依赖的提供者不撤回.")
       (Li (B "加入") "新成员: 像" $O-React "那样在Active且未被请求移除的group的累加器的表头spawn它, "
           "group的组件换成在末尾接上它的列表.")
       (Li (B "成员也可以是group") ", 深度不超过可容许所允许的上界. 嵌套的group改了组件, "
           "它的父group的成员列表里记的还是旧组件, 所以撤下或加入之后, 沿祖先链一直往上把每个祖先的列表中"
           "这个位置换成新组件, 到根为止. 嵌套group的配置本来就写在父group的配置里, 这一步就是把改动写回去. "
           "要求每个祖先都是Active的group."))
   (P "证明经过一个" (Q "带洞") "的不变式: 除了父fiber对某一个子fiber的两项检查把它看成指定的组件之外, "
      "就是笔记0的理想轨迹不变式. 撤下或加入得到洞在group处的不变式, 改写父group把洞上移一层, "
      "到了根洞就没了. 所以每一步之后成立的仍是笔记0的不变式本身, 不需要可选依赖那样按基组件比较. "
      "孤儿不在记录里, 所以根的台账推广为记录每个根的" (Em "当前") "组件, 并允许多出已被请求移除的根; "
      "静止且没有失败的终态里孤儿都已移除.")
   ((Theorem #:id "thm-nested")
    "设group族与可容许的列表满足上述要求, 组件表满足笔记0的义务, 服务可合流."
    (Ol (Li (B "不变式") ": 撤下, 加入, 以及沿祖先链的改写保持笔记0的不变式.")
        (Li (B "合流") ": 编排输入, group步, 生命周期步任意交错的两次执行, 最终静止且不含失败的fiber, "
            "存活根的当前组件依次相同时, 在重命名意义下一致, 并与从头依次插入这些组件一致.")
        (Li (B "发出即完成") ": group按id对账到" $L " (" $L "没有重复) 时, 走它的成员" $l ", "
            $L "中每个组件保留第一个成员, 其余就地撤下, 再按" $L "的次序加入没有保留下来的组件; "
            "每一步沿上一步改写之后的路径找到group. 记录以它结尾的执行最终静止且不含失败的fiber时, "
            "与从头加载一致, 其中group是" (App $G (@ (&++ $kept $N)))
            ": 留下的成员按原来的次序, 接上新成员, 上面各层group的列表也换成这个组件. "
            (&++ $kept $N) "是" $L "的一个排列.")))
   (P "终点是" (App $G (@ (&++ $kept $N))) ", 不是" (App $G $L)
      ". 两者spawn的次序不同, 把它们联系起来要重排彼此独立的spawn项, 这是另一条定理, 还没有做. "
      "为了确认定理不是空真的, Rocq中有一个深度为2的具体实例: 根group "
      (App $G (li0 (App $G (li0 $a $b))))
      ", 内层group从" (li0 $a $b) "对账到" (li0 $b $c) ", 发出撤下" $a "与加入" $c
      "两步, 各自改写到根; 这次执行和从头加载" (App $G (li0 (App $G (li0 $b $c))))
      "都由计算执行到底, 终态静止且没有失败, 代入" (Ref "thm-nested") "的第3条, 所有前提都成立.")
   (P "不覆盖的有两样. 祖先不全是Active的group时不能对账, 例如被普通组件spawn的group: 父组件的程序不会变; "
      "祖先正在卸载或加载时, group步要等它回到Active. 在group之间转移活着的fiber (Cordis的"
      (Code "fiber.leak()") ", cordis#370) 也不能用撤下再加入表达: 撤下让成员被请求移除, 卸载, 加入只spawn新的fiber, "
      "合起来是卸了再装. 转移要一步" (Q "换父fiber, 不请求移除") ", 新父fiber的名字可能更大, "
      "它的程序轨迹也要接上一个不是自己spawn的子fiber. 这里不做.")

   (H3. "更新与升级" #:id "sec-reload")
   (P "重载, 更新配置或升级一个插件以后, 应当保留的数据还在, 并且已经换成新版本的格式; 它运行时登记的效应则和从没装过一样. "
      "Cordis保留的只有配置: " (Code "fiber.update") "先按组件的schema校验 (不通过就拒绝, fiber不动), 默认的收尾是重启; "
      (Code "registry.replace") "让fiber换成新组件, 用原来的配置重启; 热重载只换模块, 不带运行时状态, 新组件启动失败时停在FAILED, 不回滚. "
      "核心里没有持久化, 演算跟踪的状态全是效应状态 (卸载时没有要迁移的状态, 见" (Note0 "笔记0") ").")
   (P "建模的办法是把插件的持久数据并进组件名: 组件表取在" (tu0 $c $d) "上, 它是" (Q "读到数据" $d "的组件" $c)
      ". 重启不改组件名, 新的一段生命读到的还是" $d ". 用户的输入除了插入, 移除, 重启, 重置, 还有两种:")
   (Ul (Li (B "更新") ": 把插件的数据换成" (^ $d $prime) ", 编译成移除当前的根, 再插入" (tu0 $c (^ $d $prime)) ".")
       (Li (B "升级") ": 换成新版本" $c^ "并用" $tau "变换数据, 编译成移除当前的根, 再插入" (tu0 $c^ (app $tau $d))
           ". 新版本可以有不同的依赖与提供, 所以升级不能只是重启."))
   (P "插件按插入的先后编号, 编译时维护一张表, 记下每个插件现在的根与数据. 指不到活插件的输入丢掉不执行; "
      "每个版本对数据有一个检查, 数据通不过检查的插入, 更新, 升级也丢掉, 插件保持原样, 这对应Cordis拒绝schema校验失败的更新. "
      "核心不改, 编译之后就是编排执行, 生命周期步可以插在任何地方, 包括移除与插入之间. "
      (B "幸存者") "是表里还在的插件, 各带最后一次被接受的数据.")
   ((Theorem #:id "thm-reload")
    (Ol (Li (B "安全与恢复") " (不需要义务): 可达状态都良构; 服务满足笔记0中恢复层的规格时, 没有安装的fiber在效应状态中不留痕迹. "
            "重启与重置不改插件的数据.")
        (Li (B "更新的终态确定") " (组件表满足笔记0的义务, 服务可合流): 以静止且无失败结束的执行, "
            "与按幸存者直接安装, 静止且无失败的执行在重命名意义下一致. 所以两段历史的幸存者相差一个排列时终态一致, "
            "与更新的次数, 时机, 中间的重启无关; 更新一个插件再改回原值, 终态如同没改过.")
        (Li (B "升级") ": 每个幸存者的数据都通过它所属版本的检查 (不需要假设), 所以在第2条的前提下, 终态是各个新版本都接受的一次冷启动的终态. "
            "若" $tau "有效, 即旧版本接受的数据经" $tau "变换之后新版本都接受, 升级一定生效; "
            "变换后的数据被新版本拒绝时, 这次升级在编译时就被丢掉, 如同没有发出: 旧版本照常运行, 在第2条的前提下终态与没有这次升级的历史一样.")))
   (P "第2条只能与幸存者相差一个排列地比较: 更新过的插件, 根被重新插到了最后. 所以它用的是" (Ref "thm-orch")
      ", 不是笔记0中顺序也相同的合流. 有效性是Gupta, Jalote和Barua对动态更新的要求在数据上的形式; "
      "让编译带上检查以后, " (Q "幸存者都有效") "无条件成立, 有效性只用来保证升级生效. "
      "被拒绝的升级不生效, 是" (Q "升级失败时保留旧版本") "的静态形式: 两段历史编译出的是同一串编排输入, "
      "第3条的后一半就是编排执行的合流, 演算里没有先装上新版本, 失败了再退回旧版本的过程; Cordis的新组件启动失败属于运行时的失败, 要到"
      (Note3 "笔记3") "里才能谈, 这里没有做.")
   ((Remark #:id "rem-write")
    "写了不重启的数据不在这个模型里, 而且一般没有确定的终态. Rocq中的实例: 插件A加载时读数据" $w
    ", 按它provide一个键, " (&= $w $0) "时登记表为空, " (&= $w $1) "时有一项; 运行时把" $w "从0改成1, 不重启A. "
    "数据在演算之外, 所以一次执行写成两段核心执行的拼接: 写入之前按" (&= $w $0) "的表, 之后按" (&= $w $1)
    "的表. 两次执行的输入相同 (插入A, 重启A, 写入), 一次在写入之后重启, 一次在写入之前. "
    "两者都在当前的表下静止; 前者A按新数据提供, 后者仍按旧数据提供, 并且后者与按当前数据冷启动的结果不同. "
    "所以启动时读, 运行时写而不重启的数据, 终态取决于重启发生在写入之前还是之后. "
    "本节的模型里改数据的输入只有更新与升级, 都编译成移除加插入, 所以模型里的每次执行都是写即重启. "
    "这是模型的边界, 不是" (Ref "thm-reload") "的前提, 也不筛选执行; 上面的反例不是这个模型里的执行, 而是在模型之外拼出来的. "
    "对插件的建议是二选一: 写即更新, 或者只在反应里读这份数据, 不在启动时读.")
   (P "不覆盖的有两样. Cordis的就地更新 (" (Code "internal/update") "的监听器不调用" (Code "next()")
      ") 让实例带着旧的效应接受新配置, 不在模型里. 读写都不重启的数据 (缓存, 会话) 要给状态加一张持久表和读它的原语, "
      "上面的反例说明那时能证的至多是对固定的表合流, 暂不做.")

   (H2. "交集生命期" #:id "sec-inter")
   (P "插件P给agent A的上下文挂一个效应, 例如限制A可用的工具, 要求P与A任一方结束时撤销. "
      "审计中的插件都用私有的表手工回收, 常常只处理一个方向: 有的只在agent结束时释放, 插件卸载时就泄漏了.")
   (P "核心已经能表达这件事. 效应做成P的反应子fiber; 它声明依赖A的条目键" (&entry $a)
      " (笔记0中" (Q "条目即键") "的编码). P结束时, 它先等运行期子fiber退出; "
      "A结束时, A离开Active, 子fiber的目标变为⊥, 子fiber卸载. "
      "而且只要子fiber还解析着A的条目, A的卸载就整体停住, 一项也不撤 (笔记0中卸载的守卫" $held
      "). 所以效应总在A的上下文的任何部分拆除之前撤销.")
   (P "核心缺的只有一样: agent是运行时的数据, 而事件处理器是静态的列表, 不能为每个agent列一个组件.")
   ((Definition #:id "def-ireact")
    "事件处理器可以是一族" (&-> $E $C) ", 其中" $E "是事件载荷 (如agent的编号). 标签"
    (Lab $I-React $n $i $e) "运行" $n "的第" $i "个处理器族在" $e
    "处的实例; 它就是核心的" (Lab $O-React $n $i) ", 只是用的组件表把处理器族实例化在" $e
    "处. 其余标签都是核心规则, 用不带处理器的组件表.")
   (P "两张表只差在处理器列表上, 而除" $O-React "外没有规则读它. 一族处理器的实例各是一个组件, "
      "这与论文4.4节" (Q "一个组件绑定两个载荷就是两个组件") "是同一个想法; "
      "区别在于论文的载荷在插入时绑定 (配置), 而这里是在反应时绑定.")
   ((Theorem #:id "thm-inter")
    "设组件表 (含每个处理器实例) 有界, 且秩沿提供, spawn和" (Em "每个处理器实例") "严格递增."
    (Ol (Li (B "安全与包含") " (不需要假设): 可达状态都良构; 已安装的fiber的生命期在它的父fiber, "
            "以及它解析的每个提供的提供者的生命期之内; "
            "只要有别的fiber还解析着一个Unloading的fiber的某个提供, 后者既不撤销任何一项, "
            "也不请子fiber退出.")
        (Li (B "活性") ": 从可达状态出发, 生命周期步没有无限执行, 静止即稳定.")
        (Li (B "恢复") " (服务可撤销): 一个效应, 从它的fiber出现之前到它不再安装之后 "
            "(agent结束, 插件卸载, 或被直接移除), 每个绑定都" $simeq
            "同一次执行中略去它的全部操作所得的结果, 不论别的fiber同时做了什么.")))
   (P "合流不在其中, 这与笔记0一样: 合流不含运行期的反应. 恢复所需的独立性对任意两个组件 "
      "(含任意处理器实例) 可能在同一键上执行的操作陈述, 这本来就遍历所有组件; "
      "同一处理器族的不同实例两两相遇受控, 通常由登记名带上agent编号得到. "
      "活性的证明与可选依赖一样换一张组件表: 它的处理器列表含当前这一步的实例和现存子fiber的组件.")
   ((Example #:id "ex-agent")
    "agent3提供键" (Code "(agent 3)") "; guard的处理器是restrict这一族, restrict3依赖"
    (Code "(agent 3)") "并在其中登记一项. guard以载荷3反应之后移除agent3, 原型的记录是:"
    (CodeB "实例 35 (插件 agent3) 开始卸载, 原因: 被要求移除
实例 38 (插件 restrict3) 开始卸载, 原因: 依赖变化, 原视图 (((agent 3) . 37)), 现在有依赖不可用
撤销 (agent 3) (编号 37) 上的一次操作 (令牌 39)
卸载完毕 -> inactive (正常卸载)
撤销提供 (agent 3) (编号 37)")
    "agent3开始卸载之后, 只要restrict3还解析着它, agent3就一步也走不了; 限制先撤销, agent3才撤回自己的上下文. "
    "若改为移除guard, 限制随guard撤销并移除, agent3照常运行, 上下文完整.")
   (P "限制撤销之后, 子fiber停在Inactive, 直到插件卸载才被移除; 若同一编号的agent重建, 它会重新加载. "
      "dsh的agent编号不复用, 所以这不会发生; 需要一次性的语义时, 插件在" (Q "agent结束")
      "的处理器里移除这个子fiber即可, 不必加规则.")
   (P (B "按电平的反应.") " " $I-React "是按边沿的: 事件来了才实例化, 插件在事件发过之后才装上, 那个实例就没有成员. "
      "EDSL的" (Code "each") "是按电平的: 作用域中每个在场的实例都有一个成员. 它不需要新规则, 只是给" $I-React
      "加一个守卫: 实例的条目键有可见的提供者, 而且" $n "还没有这个实例的成员. "
      "成员按组件认: 对带处理器族" $h "的" $n ", 它的子fiber中组件是" (App $h $e) "的就算实例" $e "的成员, fiber上不记载荷.")
   ((Theorem #:id "thm-each")
    (Ol (Li "每个含" (Code "each") "步的执行都是本节扩展的执行, 所以" (Ref "thm-inter") "的安全, 包含, 活性与恢复原样成立.")
        (Li "守卫不会为同一个组件造出第二个成员; 成员不提供键时, 在落定的状态上, 守卫满足的" (Code "each") "步一定能走.")
        (Li (B "电平") ": 静止, 不含失败的fiber, 且没有" (Code "each") "步可走时, 每个带处理器族" $h "的Active的fiber, 对每个条目可见的实例" $e
            "都有成员" (App $h $e) ", 而且这个成员已经落定 (目标有定义时Active, 否则Inactive).")))
   (P "这正是" (Q "整族处理器全部装上, 缺席实例的成员停在Inactive") "在这样的状态下给出的结果, 两者看不出区别, 前提是" $h "在在场的实例上单射. "
      (&= (App $h $e_1) (App $h $e_2)) "时两个实例共用一个成员, 而整族装上时是两个fiber; "
      "由按边沿的反应或启动程序spawn出, 组件恰好是" (App $h $e) "的子fiber也算成员. EDSL里" (App $h $e) "通常带着" $e ", 这时没有区别. "
      "EDSL不允许在反应里" (Code "provide") ", 所以成员不提供键, 实例化一个成员从不冲突.")

   (H2. "汇总" #:id "sec-xsummary")
   (P (Note0 "笔记0") "中" (Q "值只被声明或提供该键的fiber改变") "这一条对两项改变了步骤关系的扩展照样成立: "
      "一个绑定的编号不变时, 它的值要么不变, 要么被某个fiber的" $L-Step "或" $L-Undo "改变, 而这个fiber读取或提供这个键. "
      "可选依赖中, 读取包括在场的可选依赖; 重选在场集只动Inactive的fiber, 它不持有撤销项, 也不改任何绑定. "
      "带参数的反应中, 实例化之后的组件表声明的键相同.")
   (P "仿照笔记0的汇总定理, 下表列出每项扩展对组件表 (或编排者) 的义务换来哪几层保证. "
      "服务一侧沿用笔记0的两档规格: 可撤销与可合流.")
   (Tab (HRow "层" "可选依赖" "编排者" "交集生命期")
        (Row "0: 安全" "无假设" "无假设" "无假设; 另有包含性质")
        (Row "1: 活性" "有界, 秩含可选边" "笔记0的义务; 输入有限" "有界, 秩含处理器实例")
        (Row "2: 恢复" "可撤销" "可撤销" "可撤销")
        (Row "3: 合流" (Span "可合流; 每个变体完整提供; 以及第1层的义务")
             (Span "可合流; 存活组件相同, 顺序不限; 以及第1层的义务") "不覆盖"))
   (P "更新与升级 (" (Ref "sec-reload") ") 是编排执行, 层次同编排者一列; 它在合流一层多给出" (Q "终态只由幸存者各自最后的数据决定")
      ". 可替换性 (" (Ref "sec-xsubst") ") 不是新的一层, 它说的是同一层的保证在换掉一行之后怎样对应; 对可选依赖目前只到执行的对应与静止.")
   (P "下一章按这张表重新给审计过的26个插件分层.")

   (H2. "按扩展重新分层" #:id "sec-regrade")
   (P "审计按笔记0的四层给26个插件打过分, 也估计过每个插件按怎样的升级路径能到哪一层; "
      "其中8个插件只有等模型扩展之后才有希望进入模型. 有了三项扩展, 我们逐个重看: "
      "哪项扩展适用, 要满足什么前提, 在原有的升级路径之外再用上扩展能到哪一层. "
      "逐条证据 (文件与行号) 在cordis-rocq仓库的" (Code "docs/PLUGIN-AUDIT.md")
      "及其" (Code "docs/plugin-audit/") "目录里.")
   (P "判断时有几条要点.")
   (Ul (Li (B "可选依赖只解决时机") ". 分支若取决于文件, 网络, 环境变量或端口就绪的时刻, "
           "重载帮不上, 仍然算外部世界.")
       (Li (B "编排是否在模型内, 看走哪条路") ". 改loader的条目再由loader协调, "
           "或者经宿主的" (Code "pluginManager.installBundle") ", " (Code "updateBundle") ", "
           (Code "hmr.reconcileProfile()") ", 都在模型内: 后几个先装包, 再由loader按配置停止, 替换, 启动条目. "
           (Code "internal/*") "钩子, 给自己进程发SIGTERM, 自己清模块缓存再热替换自己, "
           "直接移除启动时spawn的子fiber, 都在模型外.")
       (Li (B "自更新拆成两半") ": 下载新版本属于外部世界; 让新版本生效应当是loader对条目的重启或替换.")
       (Li (B "插件自己创建的agent不算交集生命期") ": 效应的生命期就是插件的, 核心的子fiber已经够用."))
   (P "下表中" (Q "原估计") "是扩展之前审计估计的可达层, " (Q "现在") "是再用上扩展之后的可达层, 加粗的是可达层或覆盖范围变了的. "
      "那8个插件的原估计本来就以扩展为前提, 所以其中多数数字不变, 变的是扩展部分现在已经证明. "
      (Q "启动部分") "的第3层指合流对不含运行期反应的执行成立, 与笔记0相同.")
   (Tab (HRow "插件" "用到的扩展" "前提与剩余障碍" "原估计" "现在")
        (Row "dsh-token-diet" "可选依赖"
             "按connection在不在二选一传输; 拆成两个inject子fiber会在两者都在时都登记, 改变行为; 可选依赖正好表达二选一, 不必改行为"
             "3" "3")
        (Row "dsh-agent-compare" "可选依赖"
             "启动时按agents或subagents二选一runner; 两者都不在时不能抛错, 否则失败的fiber不会因依赖出现而重载"
             "3" "3")
        (Row "dsh-remote" "三项"
             "/remote命令按commands在不在登记; 每个agent上的工具限制; 自热重载要改为经loader; 原估计把限制作例外, 现在限制留在0–2层内"
             "3" (B "启动部分3"))
        (Row "dsh-skills-manager" "交集生命期, 可选依赖"
             "每个agent上登记的skill provider改为依赖agent条目键的反应子fiber; 启动部分可到3"
             "2" (B "2; 启动部分3"))
        (Row "dsh-onebot-qq" "编排者"
             "设置经configEditor改写自己的条目再重启, 是经loader的编排"
             "2" (B "3"))
        (Row "dsh-qqbot" "编排者, 可选依赖"
             "写cordis.patch.yml由loader热重载; 需约定唯一的审批拦截者; 凭据来自配置与环境变量"
             "2" (B "对固定环境3"))
        (Row "dsh-im" "编排者"
             "自更新改为下载加经loader重启; 去掉父fiber对子fiber的等待; 通道按本地文件启动"
             "2" (B "对固定环境3"))
        (Row "dshmarket" "编排者, 可选依赖"
             "改条目, 在处理器中热挂载插件 (即反应子fiber), 经hmr.reconcileProfile的自更新都在模型内; 须去掉internal/plugin钩子, SIGTERM, 子进程装卸, 启动后自动重装; 原来只有组件部分到2"
             "2" (B "2"))
        (Row "dsh-mnemon" "编排者, 交集生命期"
             "bundle经loader的group; 每个agent上的钩子改为反应子fiber; 须去掉internal/config钩子与CLI安装; 原来只有本体到2"
             "2" (B "2"))
        (Row "dsh-free-search" "编排者"
             "改写web条目必须只在值不同时写, 否则自我触发, 违反输入有限; 不再改别人的服务实例; 自升级经loader; 编排部分已在模型内"
             "2, 固定环境3" "同左")
        (Row "ds-harness-remote" "编排者, 可选依赖"
             "自更新经pluginManager; 按connection条件provide违反每个变体完整提供; 换服务器时移除启动期效应"
             "2" "2")
        (Row "dsh-ops" "交集生命期"
             "五处agent.ctx.plugin与每个agent的工具限制改为反应子fiber; 仍需宿主提供tools/change事件; 扩展部分已证"
             "2" "2")
        (Row "dsh-windows-mcp" "交集生命期"
             "每个agent的工具限制在插件卸载时泄漏, 改为反应子fiber后两个方向都撤销; 另需修丢弃的路由disposer; 扩展部分已证"
             "2" "2")
        (Row "dsh-mobile-plugin" "可选依赖"
             "唯一依赖时机的分支在被spawn的子组件里, 子组件的可选依赖现在也在合流之内; 换代时移除自己spawn的子fiber; 仍需宿主的路由分发原语"
             "1到2" "1到2")
        (Row "dsh-prime-memory" "可选依赖"
             "settings的挂载时机由重载解决, 不再需要internal/service; 数据目录属外部世界"
             "2" "2")
        (Row "dsh-image-gen" "可选依赖 (客户端)"
             "客户端按configForms在不在选设置作用域, 用可选依赖或两个静态inject子fiber; 宿主一侧不需要"
             "2" "2")
        (Row (Span "dsh-whale-widget, dsh-plugin-wallpaper-engine") "可选依赖"
             "为兼容旧宿主而软读的服务声明成可选依赖; 第3层的障碍 (配置文件, 跨profile的自检) 属外部世界"
             "不变" "不变")
        (Row (Span "其余8个") "无"
             "障碍是猴补丁, globalThis, internal/*, 泄漏, 撞名或外部世界, 三项扩展都不涉及"
             "不变" "不变"))
   (P "汇总起来:")
   (Ul (Li (B "第3层多了3个") ": dsh-onebot-qq无条件; dsh-qqbot要先约定唯一的审批拦截者, "
           "dsh-im要先去掉对子fiber的等待, 两者都只对固定的外部环境合流. "
           "它们原来都卡在" (Q "编排者") ", 而它们的编排本来就经loader的条目.")
       (Li (B "原来要等扩展的8个中有6个可以到第2层") ", 扩展部分都已证明: "
           "dshmarket与dsh-mnemon从只覆盖一部分扩大到整个插件, dsh-free-search与ds-harness-remote靠编排者, "
           "dsh-ops与dsh-windows-mcp靠交集生命期.")
       (Li (B "可选依赖") "让dsh-token-diet不必改行为就到第3层, 让dsh-prime-memory不再需要"
           (Code "internal/service") "; 对多数插件, 它把" (Q "为兼容旧宿主而软读") "变成正式的声明.")
       (Li (B "仍要宿主新增原语") "的: dsh-mobile-plugin (路由分发与换代), dsh-cost-meter (计费事件), "
           "dsh-ops (" (Code "tools/change") "), dsh-context (工具所有者查询). "
           "交集生命期还要宿主把agent的上下文暴露成键, 事件带上agent的编号.")
       (Li (B "剩下的主要障碍是外部持久的世界") ": 配置, 凭据, 缓存, 日志不属于上下文, "
           "恢复精确性只对上下文陈述; B类插件第3层的障碍大多是它. 其中写即重启的数据 (经loader的配置) 已按"
           (Ref "sec-reload") "建模, 终态由幸存者各自最后的数据决定; 启动时读, 运行时写而不重启的数据 (缓存, 会话) 仍在模型外, "
           (Ref "rem-write") "说明它的终态一般取决于重启的时机. 各插件的可达层不因此改变."))
   (P "审计文件中有五处原来没写清, 已按插件的发布包和宿主的源码逐一复核. "
      "dsh-agent-compare的runner确实在启动时选; " (Code "pluginManager") "的装包接口先装包, "
      "再由loader按配置重组条目, 所以经它的编排在模型内, dshmarket的自更新同理; "
      "dsh-mnemon移动的只是已禁用的配置行, 不涉及运行中的fiber; "
      "dsh-windows-mcp直接改写配置文件, 由下次启动执行, 但绕过了插件管理器的文件锁; "
      "dsh-im对" (Code "connection") "的检查是对必需依赖接口形状的检查, 不是存在性的分支. "
      "复核之后各插件的可达层不变, 只有dsh-agent-compare的第3层多了上表中的那个前提.")

   (H2. "与论文的关系" #:id "sec-xpaper")
   (P "论文 (arXiv:2608.25512v1) 4.4节给出四个扩展: 异步, 失败, 隔离, 配置. "
      "它们在笔记0的核心中已有对应, 都不是本文的三项. 重合与互补在这几处:")
   (Ul (Li "论文5.2.1节说, 由定理80, loader不论以什么顺序实例化和退役, 系统都停在从头加载最终配置的状态. "
           "笔记0中与编排交错的合流要求存活组件顺序相同, 覆盖不到" (Q "任意顺序") "; "
           (Ref "thm-orch") "补上了这一点.")
       (Li "论文5.2.1节说loader按字段挑最不打扰的做法 (group按id差分成员), 只按终点衡量, 但没有单独证明. "
           (Ref "sec-reconcile") "补上了证明: 扁平读法见" (Ref "thm-reconcile")
           ", 按依赖嵌套的读法紧随其后, 按spawn嵌套的严格版本见" (Ref "thm-nested") ", 后者的终点是保留成员原次序的列表, 不是新配置本身.")
       (Li "论文4.4节的修订 (退役, 卸载, 移除, 重新插入) 就是" (Ref "ex-update") "中的自更新; "
           "论文在同一名字上重新插入, 这里用新的名字, 合流本来就在重命名意义下成立. "
           (Ref "thm-reload") "把它推广到带数据的更新与升级: 数据通不过新版本的检查时, 修订不发生.")
       (Li "论文说组件修改自己的配置或禁用自己时, 改动写回它的条目. 这与把编排者建模为依据持久配置的输入源一致; "
           "论文覆盖了作为效应的实例化 (即这里的spawn), 没有覆盖比创建者活得久的持久安装 (插件市场), "
           "也没有讨论插件本身充当编排者时的义务.")
       (Li "交集生命期依赖论文同样采用的L-Unload守卫: 效应在agent上下文的任何部分拆除之前撤销, "
           "正是因为整个卸载被守卫停住.")
       (Li "可选依赖是论文没有覆盖的. 论文5.1.4节的代理访问对未声明的键抛" (Code "UNDECLARED_ACCESS")
           ", 而" (Code "ctx.get") "从不失败; 审计中读可选服务的写法正是绕道" (Code "ctx.get")
           ". 论文5.2.1节说, 组件只在部分配置下装上它声明的键时, 加载结果也随这些配置而定; "
           "这对应于可选依赖要求每个变体都完整提供."))

   (H2. "Rocq对应" #:id "sec-rocq")
   (P "文件都在cordis-rocq仓库的" (Code "theories/Ext/") "下, 核心不引用它们. 例外有两个: "
      (Code "ProjEpisode.v") "只依赖核心, 核心的含反应合流也用它, 已移到" (Code "theories/") "下; "
      (Code "WriteNoRestart.v") "在" (Code "theories/Examples/") "下.")
   (Tab (HRow "本文" "Rocq" "文件")
        (Row (Ref "thm-xcore") (Code "xstep_core, xstep_conservative") (Code "Optional.v"))
        (Row (Span (Ref "thm-opt") "的安全") (Code "wf_recomp, xwf_reachable") (Code "Optional.v"))
        (Row (Span (Ref "thm-opt") "的活性") (Code "xquiet_settled, xtermination") (Span (Code "OptProgress.v") ", " (Code "OptTermination.v")))
        (Row (Span (Ref "thm-opt") "的恢复") (Code "xrecovery_exact") (Code "OptRecovery.v"))
        (Row (Span (Ref "thm-opt") "的合流") (Code "xcontrol_confluence, xstate_confluence, xspawn_confluence, xdynamic_agree")
             (Span (Code "OptConfluence.v") ", " (Code "OptState.v") ", " (Code "OptSpawn.v") ", " (Code "OptDynamic.v")))
        (Row (Ref "rem-child") (Code "pinv_stepB, final_agreeB, xp_core, xp_rf, final_agreeX")
             (Span (Code "ProjEpisode.v") ", " (Code "OptSpawn.v")))
        (Row (Ref "thm-xsubst") (Code "XCompS, present_S, fresh_S, recomp_S, xsubst, xsubst_back, xquiet_core, xquiet_transfer, xsubst_quiet, xsubst_quiet_back") (Code "SubstOptional.v"))
        (Row (Ref "thm-orch") (Code "orch_wf, orch_live, orch_recovery, dynamic_agree_perm, install_order, self_update") (Code "Orchestrator.v"))
        (Row (Ref "thm-sup") (Code "srun_drun, sup_wf, sup_live, sup_agree, sup_static, sup_rest_for_one") (Code "Supervisor.v"))
        (Row (Ref "thm-emit") (Code "erun_drun, emit_wf, emit_live, emit_recovery, emit_agree") (Code "Emit.v"))
        (Row (Ref "thm-reconcile") (Code "reconcile_outcome, reconcile_fix, reconcile_complete, member_within_group, group_scope") (Code "Reconcile.v"))
        (Row (Ref "thm-nested") (Code "detach_inv, adopt_inv, retag_inv, nested_reachable, nested_agree, nested_static, nested_complete, reconcile_perm")
             (Code "Nested.v"))
        (Row (Span (Ref "sec-reconcile") "的实例") (Code "ex_complete") (Code "NestedEx.v"))
        (Row (Ref "thm-reload") (Code "scomps_compile, survivors_ok, restart_keeps, reload_wf, reload_recovery, update_static, update_agree, update_revert, upgrade_static, Valid, upgrade_valid, upgrade_rollback") (Code "Reload.v"))
        (Row (Ref "rem-write") (Code "write_no_restart") (Code "WriteNoRestart.v"))
        (Row (Ref "thm-inter") (Code "iwf_reachable, effect_within, unload_blocked_i, iquiet_settled, ieffect_exact, itermination") (Span (Code "Intersect.v") ", " (Code "IntersectLive.v")))
        (Row (Ref "sec-xsummary") (Code "xsum_*, osum_confluence, isum_*") (Code "ExtSummary.v"))
        (Row (Span (Ref "ex-assistant") ", " (Ref "ex-agent")) (Code "OptEx, AgentEx") (Code "Examples.v"))
        (Row (Ref "rem-reluctant") (Code "reluctant_not_confluent, greedy_reloads_reluctant_does_not") (Code "Reluctant.v"))
        (Row (Ref "thm-esr") (Code "esr, esr_unique") (Code "ESR.v"))
        (Row (Ref "thm-each") (Code "ereach_ireach, ewf_reachable, einv_reachable, equiet_settled, each_once, guard_runs, each_level") (Code "Each.v"))
        (Row (Span (Ref "sec-xsummary") "中的值的改变") (Code "xdecl_step, xdecl_reachable, xvalue_moves, idecl_step, idecl_reachable, ivalue_moves") (Code "ExtOrdering.v")))
   (P "只有" (Ref "thm-xcore") "的保守性 (" (Code "xstep_conservative")
      ") 用到核心已引入的函数外延性, 其余定理不依赖任何公理. "
      "可选依赖的合流原先限定子组件无可选依赖, 也用到函数外延性; 去掉限制之后两者都不需要了.")
   ))
