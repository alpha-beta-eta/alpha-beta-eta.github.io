#lang racket
(provide dsh2.html)
(require SMathML)
(define App (&split 2))
(define (Rn str)
  (Mi str #:attr* '((mathvariant "normal"))))
(define $simeq (Mo "&simeq;"))
(define $:: (Mo "::"))
(define (Cons x l) (: x $:: l))
;names and keys
(define $Local (Rn "Local"))
(define $Global (Rn "Global"))
(define (&Local x) (App $Local x))
(define (&Global x) (App $Global x))
(define $Rt (Rn "Rt"))
(define $Sp (Rn "Sp"))
(define $Re (Rn "Re"))
(define (&Rt n) (App $Rt n))
(define (&Sp j) (App $Sp j))
(define (&Re i t) (App $Re i t))
(define $scope (Mi "scope"))
(define (&scope n) (app $scope n))
(define $inst (Mi "inst"))
(define (&inst c) (app $inst c))
(define $select (Mi "select"))
(define (&select x) (app $select x))
(define $tied (Mi "tied"))
(define (&tied x) (app $tied x))
(define $prio (Mi "prio"))
(define $None (Rn "None"))
;rules
(define (Rule str) (Mi str))
(define $O-Insert (Rule "O-Insert"))
(define $O-Restart (Rule "O-Restart"))
(define $O-React (Rule "O-React"))
(define $L-Begin (Rule "L-Begin"))
(define $L-Step (Rule "L-Step"))
(define $L-Divert (Rule "L-Divert"))
(define $L-Leave (Rule "L-Leave"))
(define $X-Insert (Rule "X-Insert"))
(define $X-Begin (Rule "X-Begin"))
(define $X-Step (Rule "X-Step"))
(define $X-Divert (Rule "X-Divert"))
(define $X-Leave (Rule "X-Leave"))
(define $X-React (Rule "X-React"))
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
(define (Note1 . x*)
  (apply A x* #:attr* '((href "dsh1.html"))))
(define (Note3 . x*)
  (apply A x* #:attr* '((href "dsh3.html"))))
(define dsh2.html
  (TnTmPrelude
   #:title "deepseek harness笔记2"
   #:css "styles.css"
   (H1. "deepseek harness笔记2")
   (P (Note0 "笔记0") "的核心模型里, 键是一个全局的名字: 组件静态地声明它提供哪些键, "
      "插入和spawn都要求在场的fiber提供的键两两不交, 依赖按名字解析到唯一的绑定. "
      "这带来一系列问题, 它们在审计和差分测试中都出现过:")
   (Ul (Li "不同的插件用了同一个内部服务名就会冲突, 而冲突只能在插入或" (Code "provide") "时报告, "
           "cordis#358就是一例: 重载提供者时旧实例还在卸载, 新实例永久FAILED.")
       (Li "同一个插件只要提供了键, 就不能同时有两个实例.")
       (Li "子组件提供键时spawn可能冲突, 为此合流不得不加上关于spawn的额外义务.")
       (Li "子fiber不经" (Code "inject") "就能沿父链读到父fiber的服务, 它不在依赖者之列, "
           "父fiber卸载时不等它 (Cordis上已由测试确认).")
       (Li (Code "ctx.get") "可以读任何服务, 在dsh的非测试代码中有368处.")
       (Li "两个插件都提供" (Code "dshRemote") ", 这是键本身的冲突."))
   (P "第1, 2, 3, 6条来自" (Q "每个键都在一个全局命名空间里") ", 第4, 5条来自" (Q "读服务不必声明")
      ". 本文给出一个扩展, 按下面几条原则重新安排键:")
   (Ol (Li (B "默认私有") ": fiber提供的键只在它的子树 (它spawn出的子孙) 中可见.")
       (Li (B "显式导出") ": 要给子树之外用, 组件必须声明导出这个名字.")
       (Li (B "私有键按实例区分") ": 同一组件的两个实例的私有键互不相干.")
       (Li (B "导出名的冲突是值, 不是失败") ": 多个提供者导出同一个名字时, 解析的结果只取决于在场的提供者集合, "
           "与次序无关.")
       (Li (B "依赖必须声明") ": 私有的和导出的都一样, 没有隐式的读取.")
       (Li (B "保守") ": 所有名字都导出, 每个名字至多一个提供者, 没有私有依赖, 并且父组件为子树声明导出依赖 (" (Ref "def-ksub") ") 时, 就是核心; 确切的说法见" (Ref "thm-kcons") "."))
   (P "做法与" (Note1 "笔记1") "相同: 扩展的每一步都归约为核心在某张组件表下的一步, 核心不改. "
      "不同的是, 这里的作用域是运行时的实例, 不是静态的标签, 所以它不能归约为笔记0中用键重命名表达的隔离. "
      "扩展在Rocq中形式化 (cordis-rocq仓库的" (Code "keys/theories/") "), 对应关系见" (Ref "sec-rocq") ".")

   (H2. "模型" #:id "sec-model")
   (H3. "名字, 作用域与键")
   (P "关键的一步是: " (Em "运行时的键总是带实例的") ", 名字到键的映射是一次解析. "
      "程序和组件声明里写的是名字" $x "; 键是" (tu0 $s $x) ", 即作用域为" $s "的fiber提供的名字" $x
      ". 每个fiber有自己的作用域, 所以" (Em "绑定永远不冲突") ": fiber中的" (Code "provide x")
      "写的是键" (tu0 (&scope $n) $x) ", 别的fiber碰不到它.")
   ((Definition #:id "def-scope")
    "作用域是一条规范路径, 由段组成:"
    (Ul (Li "编排者以实例id " $i " 插入的根fiber, 作用域是" (li0 (&Rt $i)) ";")
        (Li "作用域为" $s "的fiber, 程序中第" $j "个spawn出的子fiber, 作用域是" (Cons (&Sp $j) $s) ";")
        (Li "它的第" $i "个反应处理器的一次触发若创建名为" $t "的fiber, 作用域是" (Cons (&Re $i $t) $s) ".")))
   (P "spawn的作用域静态可算; 反应的作用域靠盖戳: 反应之前先把父fiber的戳设为下一个fiber名, 再走核心的" $O-React
      ". 根的作用域由实例id给出, 而不是由根fiber的运行时名字给出. 运行时名字随调度变化 (生命周期步也会推进计数器), "
      "如果用它, 同样的输入换一种交错, 同一个根就有不同的作用域和键. 实例id相当于Cordis的配置项, 由编排者给出. 反应作用域中的" $t "却是运行时的fiber名, 随调度变化: 它保证新造的作用域唯一, 不保证同一个反应在不同调度下有同一个作用域. "
      "合流本来不含运行期的反应 (见" (Ref "sec-kconf") "), 所以这不影响下文的结论.")
   ((Definition #:id "def-kcomp")
    "组件声明"
    (Ul (Li "私有地提供的名字, 与导出的名字 (两者都是它提供的名字);")
        (Li "导出名的优先级" $prio ";")
        (Li "依赖, 每个依赖是" (&Local $x) " (私有依赖) 或" (&Global $x) " (导出依赖);")
        (Li "实例id " (&inst $c) ";")
        (Li "以及与核心相同的启动程序和事件处理器.")))
   (H3. "解析")
   (P "一个fiber的依赖在开始加载时解析成键, 记进视图.")
   (Ul (Li (B (&Local $x)) ": 沿父链向上, 找最近的, 私有地提供" $x "的祖先, 解析为它作用域上的键. "
           "这是词法作用域, 与Cordis现在沿父链的查找一致, 区别是必须声明. "
           "没有这样的祖先时, 该依赖解析为一个永远不可见的键, 安全地等待.")
       (Li (B (&Global $x)) ": 在导出名空间里解析, 见下面的定义."))
   ((Definition #:id "def-select")
    "导出名" $x "的" (B "候选") "是所有导出" $x "且键" (tu0 (&scope $n) $x) "可见 (已绑定, 提供者Active) 的fiber " $n
    ". " (&select $x) "是候选中优先级唯一最高者; 没有候选, 或者最高优先级并列时为" $None
    ", 并列时" (&tied $x) "为真, 作为诊断报告.")
   (P "所以导出名的冲突不会使任何fiber失败: 依赖它的fiber只是目标为⊥, 等着, 与依赖缺失同样处理. "
      "冲突的一方离开, 或者更高优先级者出现, 解析就落到唯一的一方, 依赖者照常加载. "
      "规则本身可以换, 例如" (Q "都不生效并报告") "; 唯一的要求是" (Em "只取决于候选集合") ". "
      "候选只算Active的: Unloading的提供者不参与解析. 代价是依赖者可能先绑到低优先级者, "
      "再改绑到高优先级者; 好处是卡住的候选挡不住别人, 而终止定理保证改绑不会无限进行.")
   (P "这样cordis#358的情形部分消失: 新提供者若是另一个实例 (例如换了版本的插件), 旧提供者已被请求移除, 正在卸载, "
      "不再是候选; 新提供者Active之后就是唯一候选, 依赖者绑定到它, 不需要排队. "
      "但重新插入的若是同一个实例, 实例id仍被正在卸载的旧fiber占用, 插入被拒绝, 与核心相同.")
   (H3. "规则")
   (P "fiber的组件是一条记录: 基组件, 作用域, 祖先私有名的环境, 导出依赖的选择 (以及反应用的戳). "
      "核心的组件表把这条记录读成键为" (tu0 $s $x) "的组件: 提供" $x "写" (tu0 (&scope $n) $x) "; "
      (&Local $x) "在spawn时由环境定为某个祖先的作用域; " (&Global $x) "取选择给出的作用域.")
   ((Definition #:id "def-krules")
    "扩展的规则如下, 未列出的标签都是核心规则."
    (Ul (RuleLi $X-Insert (list "没有在场的fiber占用作用域" (li0 (&Rt (&inst $c))))
                "走核心的" $O-Insert ", 否则拒绝.")
        (RuleLi $X-Begin (list "fiber是" (app (Mi "Inactive") (Rn "ok")) ", 每个导出依赖都已解析")
                "根fiber按当前的" $select "选定, 子fiber检查它继承的选择仍是当前的; 再走核心的" $L-Begin ".")
        (RuleLi $X-Step (list "选择仍是当前的") "走核心的" $L-Step ".")
        (RuleLi (Span $X-Divert ", " $X-Leave) (list "核心的" $L-Divert "或" $L-Leave "可走, 或者fiber加载中或Active, 且选择已不是当前的")
                "fiber进入Unloading (fiber被请求移除时是核心以空目标走的" $L-Divert "或" $L-Leave ", 选择变了时是核心的" $O-Restart ").")
        (RuleLi $X-React (list "核心的" $O-React "可走") "先给父fiber盖戳, 再走核心的" $O-React ".")))
   (P "子fiber不自己选择导出依赖, 而是在spawn时从父fiber的选择里继承. 父fiber的选择过时时, "
      "父fiber也过时, 经" $X-Divert "或" $X-Leave "重新加载, 带走整棵子树. 为此有一条新的静态义务:")
   ((Definition #:id "def-ksub")
    (B "kSub") ": 子组件依赖的每个导出名, 父组件也声明依赖它. 也就是说, 父组件为它的子树声明导出依赖.")
   (P "子fiber若自己选择, 它的组件就不再是父程序里spawn的那一个, 核心的理想轨迹不变式检查的正是这件事; "
      "继承之后两者始终一致. 父fiber的选择只在它Inactive时改变, 那时它没有子fiber.")
   (H3. "卸载")
   (P "私有依赖是真正的依赖: 父fiber的私有键被子fiber解析时, 笔记0中卸载的守卫" (Mi "held")
      "让父fiber等子fiber退出之后才撤销这个服务. 这修正了开头的第4个问题 "
      "(子fiber异步清理时读不到父fiber的服务), 不需要额外的规则.")
   ((Theorem #:id "thm-kcore")
    "扩展的每一步是以下四者之一: 核心在上述组件表下的一步; 选定选择之后核心的" $L-Begin
    "; 某个fiber的核心" $O-Restart "; 盖戳之后核心的" $O-React ". "
    "选择未变时, " $X-Step ", " $X-Divert ", " $X-Leave "就是核心的" $L-Step ", " $L-Divert ", " $L-Leave ".")
   (P "所以扩展执行保持核心的良构性, 因而笔记0中的顺序性质随之成立.")

   (H2. "安全" #:id "sec-ksafety")
   (P "不变式说的是作用域: 在场的fiber作用域两两不同; 作用域里的反应戳都小于下一个fiber名, 所以新造的作用域是新的; "
      "作用域非空; 作用域为" (Cons (&Sp $j) $s) "的fiber有作用域为" $s "的在场父fiber, 它的选择等于从父fiber当前记录继承来的; "
      "加载中的fiber下一次spawn的位置比它在场的子fiber都大.")
   ((Theorem #:id "thm-ksafety")
    (Ol (Li "每个扩展步都保持这个不变式.")
        (Li "实例id未被占用时, 插入总是可行; 加载中的fiber将要spawn的组件不冲突; "
            "fiber Active, 未被请求移除, 有这个处理器时, 反应总是可行, 同一个处理器可以并发触发多次.")
        (Li "fiber自己作用域上的绑定属于它自己: " (Code "provide") "只会与同一个fiber先前的同名提供相遇.")))
   (P "插入和spawn时核心的冲突检查因此永不触发: 没有在场的fiber与之同作用域的组件不会冲突. "
      (Code "provide") "仍可能与同一个fiber先前的同名提供相遇 (第3条), 这时与核心一样以冲突错误失败. "
      "开头的前三个问题都消失了: 同一插件的两个实例是两个实例id不同的组件, 各自的私有键互不相干; "
      "spawn与插入不再因为键冲突. 同一实例插入两次则被拒绝. "
      (Note3 "笔记3") "中为spawn冲突加的义务在这里是否可以去掉, 没有证明 (键只与" (Code "errors/")
      "中的外部读取组合过, 没有与失败组合), "
      "而键自己要求" (Ref "def-ksub") ".")
   ((Example #:id "ex-kbasic")
    "Rocq中计算验证了几个小例子: 同一插件两个实例各自提供私有的" (Code "state")
    ", 子fiber各读各的; 两个优先级相同的导出者并列, 依赖者等待, " $tied "报告; "
    "更高优先级者出现后依赖者绑定到它; 已绑定的依赖者在更好的候选Active之后离开并改绑; "
    "同一反应处理器并发触发两次, 两个子fiber各自提供私有的" (Code "state") "; "
    "依赖" (Code "svc") "的父组件spawn也依赖" (Code "svc") "的子组件, 子fiber继承选择并加载.")

   (H2. "保守性" #:id "sec-kcons")
   (P "原则6要按运行时理解: 在场的fiber提供的名字两两不交. 静态的" (Q "每个名字至多一个组件导出")
      "不够, 因为同一个组件的两次反应, 两个spawn位置都可能同时在场; 也不需要, 候选的唯一性来自运行时的不交.")
   ((Theorem #:id "thm-kcons")
    "设没有私有的名字, 没有私有依赖, 并且kSub成立. 把扩展的状态读成核心的状态 "
    "(键" (tu0 $s $x) "都读成名字" $x ")."
    (Ol (Li "扩展的一步若使在场fiber提供的名字两两不交, 就是核心在基组件表上的一步; "
            "每一步都满足这一点的扩展执行投影成核心的执行, 核心的定理因而对它成立.")
        (Li "反过来, 核心的一步除下面三种之外都是扩展的一步.")))
   (P "两者恰好在三处出现分歧, 都是设计使然:")
   (Tab (HRow "核心走而扩展不走 (或走法不同)" "原因")
        (Row "插入时实例id已被占用" "扩展拒绝; 核心只在提供的键冲突时拒绝")
        (Row "spawn遇到冲突, 核心以冲突错误失败" "扩展的作用域按实例区分, spawn从不冲突")
        (Row "视图里某个提供者已不可见的fiber继续走它过时的一步"
             (Span "扩展要求选择是当前的, 改为重新加载 (" $X-Divert "), 核心也可以这样走")))
   (P "保守性用到核心已经引入的函数外延性.")

   (H2. "活性" #:id "sec-klive")
   (P "终止需要一个秩. 先按原始名字来定义:")
   ((Definition #:id "def-kabove")
    (B "按名字的秩") ": 组件" $c "提供 (私有或导出) 某个" $c^ "依赖 (" $Local "或" $Global
    ") 的名字, 或者" $c "可能spawn " $c^ " (与笔记0相同, 含事件处理器列表中的组件) 时, 要求" $c^ "的秩严格大于" $c ".")
   (P "于是导出者低于它的" $Global "依赖者, 改绑只由更低秩的步骤触发. "
      "度量与笔记0同形, 只改两处: 加载中或Active的fiber算作" (Q "在目标上")
      ", 要求选择仍是当前的, 且核心目标等于视图; 卸载将尽或Inactive的fiber会不会再开始, 看重新选择之后的目标. "
      "关键的稳定性是: " $n "的一步不改变秩不高于" $n "的fiber所依赖的名字上的键的可见性, 也不改变这些名字的选择. "
      "后者要用作用域唯一: 只有作用域为" $s "的fiber在" $s "上绑定.")
   ((Theorem #:id "thm-klive")
    "设秩有界且满足" (Ref "def-kabove") "."
    (Ol (Li (B "终止") " (另设程序有界): 从任何可达状态出发, 扩展的生命周期步单独不能无限进行.")
        (Li (B "没有死锁") " (另设" (Ref "def-ksub") "): 从可达状态出发, 扩展的生命周期规则都不适用时, 没有fiber在加载或卸载; "
            "Active的fiber目标等于视图, 且选择是当前的; Inactive且没有错误的fiber未被请求移除, "
            "并且重新选择之后没有目标. 没有目标的原因只有两种: 某个导出依赖没有唯一候选 "
            "(没有候选, 或者最高优先级并列, 由" $tied "报告), 或者某个依赖的键不可见.")))
   (P "进展不能像可选依赖那样经换表套用核心的定理: 过时的选择可能仍能解析, 核心的" $L-Begin "可走而"
      $X-Begin "被挡住, 扩展意义下静止的状态未必是核心意义下静止的. 证明照核心的写, 沿秩归纳.")

   (H2. "合流" #:id "sec-kconf")
   (P "不动点方程换了形式: 静止且没有失败的状态中, fiber是Active当且仅当重新选择之后有目标. "
      "这个目标只读依赖名字上的键是否可见 (提供者秩更低) 和导出依赖的候选 (秩也更低), "
      "所以两个终态的活跃性沿秩归纳一致, 其余随之而来.")
   ((Theorem #:id "thm-kconf")
    "设组件表满足" (Ref "def-kabove") "的秩 (秩有上界) 和kSub, 服务满足笔记0的可合流规格 (第1条不需要服务的规格, 但另要组件完整提供). "
    "三条都不要求程序有界."
    (Ol (Li (B "控制层") " (组件不spawn): 从同一状态出发的两次扩展生命周期执行, 若各自最终静止且不含失败的fiber, "
            "就有同样的fiber, 基组件, 作用域, 私有环境; 同样的fiber是Active的; 每个键由同一个fiber绑定; "
            "每个导出名的候选列表相同, 因而解析相同, 并列 (冲突诊断) 也相同; 每个Active的fiber的选择相同.")
        (Li (B "含spawn与服务状态") ": 把Inactive的fiber过时的选择规范化之后, 按规范名对应: "
            "同名的fiber组件 (作用域与选择在内) 与活跃性相同, 对应的fiber拥有每个键, "
            "每个键上的服务状态" $simeq ", 每个导出名的解析与并列都相同.")
        (Li (B "与编排交错") ": 从初始状态出发, 两次执行的根编排输入 (" (Note0 "笔记0") "的意义: 只编排根fiber, 不含运行期的反应) 留下同样的存活组件, 次序相同, "
            "都最终静止且没有失败时, 规范化之后按标签对应, 每个导出名的解析与并列都相同; "
            "特别地, 任何历史的终态都与只按次序插入存活组件的执行一致.")))
   (P "含spawn时, 核心的秩归纳只改一处: 对应的根fiber除选择之外都相同, 选择相同由更低秩上的对应推出: "
      "导出名的候选秩更低, 对应的候选作用域, 优先级与活跃性都相同, 两边的候选列表互为排列, 而解析与次序无关. "
      "导出者可以是子fiber, 两次执行中名字不同, 所以需要排列, 而不是逐点相等. "
      "原则4" (Q "冲突是值") "说的就是第1条中" $tied "的一致: 并列不是某次调度的偶然, 而是终态的确定属性.")
   (P "为了确认第3条不是空真的, Rocq中对" (Ref "ex-kbasic") "的组件表证明了它的全部前提 (秩, 有界, 完整提供, kSub, 服务的规格), "
      "再代入两种交错的真实执行: 一次先加载并列的两个导出者, 依赖者等待并列解除, 一次先加载优先级更高的导出者和依赖者. "
      "两次都静止且没有失败, fiber的名字不同, 但都给" (Code "svc") "选中同一个导出者, 插件的子fiber都登记在插件的私有键上.")

   (H2. "秩的问题与词法模拟" #:id "sec-lexical")
   (P (Ref "def-kabove") "按原始名字匹配所有的提供与依赖, 这对私有键太粗. "
      "原因在于核心的秩义务对组件表中的" (Em "全部") "组件量化, 而这张表里有环境与选择任意的记录, "
      "所以秩只能按名字算: 两个分支中同名的私有提供者, 在某个环境下都可能互为提供者与依赖者.")
   ((Example #:id "ex-two-branch")
    "组件0, 1是根, 0 spawn 2, 1 spawn 3. 组件2私有地提供名字1, 读祖先0的名字0; "
    "组件3私有地提供名字0, 读祖先1的名字1. 实际运行时, 2只读到0, 3只读到1, 每个子fiber都能加载. "
    "但按名字, 3提供0而2依赖0, 2提供1而3依赖1, 要求2和3的秩互相大于对方, 秩不存在. "
    "更简单的一例: 两个不spawn的根, 0私有地提供0, 读" (&Local 1) "; 1私有地提供1, 读" (&Local 0)
    ". 根没有祖先, 两个私有依赖都落空, 按名字却有环.")
   (P "补救的办法是换一张表, 再把结论搬回来.")
   (Ul (Li (B "克隆表") ": 每个组件按它所处的词法上下文 (祖先列表) 复制一份, 名字随之改写: "
           "导出的名字统一编码为公开名, 只私有地提供的名字编码为" (Q "提供者加名字")
           ", 未解析的私有依赖编码为空名. 同一个名字在不同分支的私有提供, 在克隆表中是不同的键.")
       (Li (B "词法秩") ": 克隆表的秩只要求沿两种边递增: " $c "创建" $c^ " (spawn, 或作为事件处理器), 或" $c "导出某个名字而" $c^
           "公开地使用它. 私有提供者与不是它后代的私有依赖者之间没有边; 同一个组件依赖" (&Local $y)
           "又私有地提供" $y " (包装之后再遮蔽) 也不产生自环.")
       (Li (B "模拟") ": 源表的状态与克隆表的状态之间有一个关系: fiber一一对应, 源记录是克隆记录的像, "
           "生命周期对应, 克隆表规范键上的绑定一致. 从相关的可达状态出发, 两边的扩展步同时失败或同时成功, "
           "并到达相关的状态. 静止, 没有失败, 终态的规范化与比较都沿这个关系对应."))
   ((Theorem #:id "thm-lexical")
    "设秩沿词法秩的边递增且有界, 每个克隆的祖先是合法的上下文, kSub成立. 终止另要程序有界. 合流不要求程序有界, 另要服务的规格, "
    "其中服务的规格对克隆表陈述 (同名的私有提供在那里是不同的键); 第4条中组件不spawn的那一半例外, "
    "它不要服务的规格, 而要组件完整提供. 则对" (Em "源表") ":"
    (Ol (Li "可达且静止的状态都是稳定的;")
        (Li "从可达状态出发, 生命周期步单独不能无限进行 (这一条不需要kSub);")
        (Li "与编排交错的两次执行, 存活组件次序相同, 都静止且没有失败时, 终态规范化之后对应, "
            "解析与并列相同; 并与从头加载一致;")
        (Li "从源表一次编排执行的终点 (例如只插入根的前缀) 出发, 两次只走生命周期步的执行, "
            "含spawn与服务状态时同" (Ref "thm-kconf") "第2条的结论; 组件不spawn时同第1条的结论, 并且不需要服务的规格.")))
   (P "第4条的起点限于编排执行的终点, 不是任意可达状态; 核心与" (Ref "thm-kconf") "的起点同样要求不变式, "
      "运行期反应之后的状态不在其内.")
   (P "使用时不必自己写出克隆结构. 克隆可以取" (Q "组件加祖先列表") "; 祖先列表不是真实的spawn路径时取空, "
      "所以每个克隆都有合法的上下文; 使用者只要给出每个组件的子组件列表. "
      "反过来, 定理的前提要求每个组件都有祖先为空的根克隆, 又要求每个克隆的祖先合法, "
      "两者合起来迫使" (Q "是根") "这一谓词覆盖全体组件: 看上去更一般的陈述, 实际只能这样用. "
      "若没有组件对同一个名字既私有地提供又导出, 私有依赖就不会解析到导出者. "
      "这时词法秩只剩spawn边与" (Q "导出者到" $Global "依赖者") "的边, 可以直接从组件表读出.")
   (P (Ref "ex-two-branch") "的两张表都在Rocq中证明了全部前提: 第一张得到进展, 终止与合流; "
      "第二张的词法秩为空, 控制层合流以秩0成立.")

   (H2. "前提与限制" #:id "sec-klimits")
   (P (B "相遇关系只有一半按作用域区分.") " 服务的规格 (笔记0中相遇的操作满足的条件) 对核心组件表上可能相遇的一对组件陈述. "
      "提供者一侧已经按作用域: 作用域相同, 都提供名字的两条记录 (例如同一个fiber先后的两条) 不相遇, "
      "私有键上提供者不与自己相遇. 依赖者一侧仍按名字: 任何以" (&Local $y) "依赖的组件都算可能读到任何作用域上的私有键"
      $y ", 因为记录的环境可以任意. 所以相遇的范围是" (Q "同名的依赖者与提供者, 同名的依赖者之间")
      ", 比" (Q "解析到同一个导出键的依赖者") "大. 克隆表上陈述的规格 (" (Ref "thm-lexical")
      ") 在这一点上更细.")
   (P (B "同一棵树里不能导出给自己用.") " 由kSub与秩: 设" $p "spawn " $e "与" $u ", " $e "导出" $y ", " $u
      "以" (&Global $y) "依赖. 由kSub, " $p "也声明" (&Global $y) ", 于是" $e "的秩低于" $p
      "; 又" $p "spawn " $e ", " $p "的秩低于" $e ", 矛盾. 沿kSub往上推, 导出者与它这个名字的" $Global
      "依赖者不能有公共祖先. 这不只是证明上的限制, 也是运行时真会出现的问题: 若" $p "以" (&Global $y) "依赖, 又spawn一个导出" $y
      "且优先级更高的" $e ", " $e "一旦Active, " $p "的选择就过时, " $p "重新加载会撤掉" $e
      ", 选择又回到原来的导出者, 如此往复 (这是推理, 没有在Rocq中检查). "
      "所以一个插件包内部的服务只能由祖先私有地提供, 经" $Local "依赖读取; 子插件导出的服务只给别的根树用. "
      "这与Cordis中" (Q "一个插件包同时加载服务插件和使用它的插件") "的写法不同.")
   (P (B "保守性的限制.") " " (Ref "thm-kcons") "要求kSub; 第1条只覆盖每一步都两两不交的执行, 第2条只排除那三种步.")

   (H2. "与其他扩展的组合" #:id "sec-kcompose")
   (P "键, 外部读取, 可选依赖, 交集生命期都不是新的演算: 各自造一张核心组件表, 扩展的每一步都归约为核心的一步. "
      "所以组合就是把造表的方式组合起来, 规格是: 组合的次序无关; 小语言的程序在大语言里意义不变.")
   (Ul (Li (B "键与外部读取") ": 先按世界展开再用键的构造, 与先把程序提升到带作用域的键再按世界展开, "
           "给出同一张核心表, 因为展开与提升可交换. 于是两边的核心步相同, 两个扩展的定理 (都对任意组件表陈述) "
           "对组合都成立; 不读世界的程序在任何世界下展开为自身. 表相等用到函数外延性. "
           "组件的义务 (秩, kSub, 以及只有控制层合流要的完整提供) 写在扩展程序上一次给出, 于是任意世界下终止, 没有死锁, 控制层合流; "
           "含spawn的合流对给定的世界成立, 因为服务的规格要看展开之后的操作.")
       (Li (B "键与可选依赖") ": 可选依赖是导出名上的: 名字的解析有唯一胜出者即在场, 没有候选或并列都算作缺席. "
           "两个扩展都把一个选择放进fiber的组件, 再检查它仍是当前的; 组合把两个选择都放进去. "
           "子fiber照样不选择: 可选名在场与否, 解析到哪里, 都取父fiber的选择. "
           "父fiber没有解析的可选名算作缺席; kSub也计入可选名, 即父组件要声明子组件依赖的每个导出名, 可选的也在内. "
           "组合保持核心的良构性. 没有可选依赖时, 组合对每个标签序列与键给出同样的结果, 拒绝也一样. "
           "设可选名不同时是必需依赖, 秩沿可选边也递增, 组合的生命周期步终止; 再设父组件把它所spawn的组件的必需导出名也声明为必需, "
           "就没有死锁. 这里不能照搬键扩展的证明: 重选在场集会改fiber的基组件, 所以照笔记1换一张从状态读出的组件表. "
           "在同样的前提下, 再设服务可合流, 合流也成立: 两次生命周期执行最终静止且不含失败的fiber时, 把每个Inactive的fiber (根和子fiber都在内) "
           "换成它下一次开始加载时会作的选择之后, 两个终态在重命名意义下一致, 每个导出名的解析与并列也相同. "
           "子组件也可以声明可选名. 键的合流论证固定fiber的基组件, 这里固定的只是它的第一个分量 (组件本身); "
           "在静止的状态上, 在场集由可选名的解析读出, 而可选名的导出者秩更低, 所以秩归纳照走. "
           "子fiber第一次开始加载时组件会换成带在场集的那个, 核心按完整组件比较的两处检查不再成立, "
           "做法与笔记1中子组件的可选依赖相同: 换一张只在处理器列表上不同的组件表, 理想轨迹不变式在基组件上读. "
           "反过来, 没有私有名, 依赖都是导出名时, 组合与笔记1的可选依赖在" (Ref "thm-kcons") "的对应下走同样的步, "
           "例外是" (Ref "thm-kcons") "已有的三处, 再加一处: 子fiber的在场集取父fiber的选择, 可选依赖扩展取现在可见的. "
           "对根两者总是一致; 对子fiber, 父fiber不声明子fiber的某个可选名, 或父fiber的选择已经过时时, 两者不同. "
           "所以子组件不声明可选名时, 两个方向沿执行都成立, 例外只有" (Ref "thm-kcons") "的那三处.")
       (Li (B "键与交集生命期") ": 子fiber继承父fiber的选择, 而父fiber声明不了一个还不存在的agent的条目, "
           "反应子fiber因此继承不到它, 永远不开始. 组合让反应子fiber自己选它没继承到的导出依赖; "
           "spawn出的子fiber照旧继承. 组合保持核心的良构性. 在" (B "链接条件") "下 (kSub也用到每个处理器实例上), "
           "反应子fiber用到的导出依赖都从父fiber继承到, 自己选的那一步什么也不做; 于是处理器不看载荷时, 组合对每个标签序列与键结果相同, "
           "并且生命周期步终止, 没有死锁. 合流不覆盖, 交集生命期自己就不覆盖.")
       (Li (B "三者同时") ": 两种造表的次序给出同一张表; 组合保持良构性; 没有可选依赖时就是键与交集生命期的组合, "
           "链接条件下处理器不看载荷时就是键与可选依赖的组合 (两者都对每个标签序列成立); "
           "在两者的前提下终止, 没有死锁. 链接条件下三者组合的生命周期执行就是键与可选依赖的组合的生命周期执行, "
           "所以上一条的合流直接适用, 被spawn的组件与处理器实例都可以声明可选名; 与核心一样, 合流不含运行期的反应. "
           "外部读取没有写进三者的组合."))
   (P "以上各组合的终止, 没有死锁与合流, 秩都像" (Ref "def-kabove") "那样按原始名字算, 所以" (Ref "sec-lexical")
      "开头说的限制在组合上原样存在: 两个分支各私有地提供对方所读的名字时 (" (Ref "ex-two-branch") "), 按名字的秩不存在, 这些定理用不上. "
      "词法模拟只对纯键的表做了, 还没有搬到组合上.")
   (P "组合与可运行的原型 (EDSL的运行时) 逐步对拍: 可选依赖与交集生命期各一个组件库, 长度4的268600次与72424次运行全部一致. "
      "对拍查出过两处分歧. 一处在演算: 起初的组合让子fiber自己取可选名的解析, 原型取父fiber的选择, "
      "按" (Q "子fiber从不选择") "改了演算. 一处在原型: 继承来的可选名的选择过时之后, 原型当作不在场, 子fiber照样开始, "
      "演算要它等 (父fiber也过时, 带着子树重来), 改了原型. "
      "另有一组测试把键, 核心, 可选依赖, 交集生命期的程序与组合锁步走遍有界的全部交错: "
      "键的程序在两个组合里没有分歧, 其余的分歧都是上面规则的直接后果.")
   (P "没有做的: 把词法秩与模拟搬到组合上; 不满足链接条件时反应子fiber自己选择的刻画; 外部读取进三者组合 (展开与两种造表方式都可交换, 但没有写出); "
      "与" (Code "errors/") "的失败合起来.")

   (H2. "给Cordis的建议" #:id "sec-ksuggest")
   (P "Cordis现在不这样做. 若照本文改, 插件的声明大致是:")
   (CodeB "export const name = 'dsh-remote'
export const provide = {
  export: { dshRemote: { priority: 10 } },   // 导出名与优先级
  private: ['state', 'dispatcher'],           // 只给自己的子插件
}
export const inject = ['webServer', 'local:state']   // 导出依赖与私有依赖")
   (Ul (Li "宿主按实例给私有键分作用域 (相当于自动的" (Code "isolate") "), 插件不需要起全局唯一的名字;")
       (Li "导出名冲突时不抛错: 按优先级确定一个, 并列时各方都不生效, 宿主在诊断中报告;")
       (Li (Code "ctx.get") "只能读声明过的依赖; 子插件读父插件的服务要写" (Code "local:")
           ", 宿主因此知道这条依赖, 卸载时会等它;")
       (Li "迁移: 旧插件的" (Code "provide") "全部视为导出, 优先级相同; 新写法逐步采用."))
   (P "待定的有三处: 私有依赖取最近的祖先 (允许遮蔽, 与Cordis现在的查找一致) 还是要求唯一的提供者; "
      "导出冲突的默认策略, 以及优先级由组件声明还是由用户配置覆盖; 一个组件能否对同一个名字既导出又私有地提供.")

   (H2. "赢家离开, 另一方接手" #:id "sec-ktakeover")
   (P (Ref "def-select") "之后说过: 冲突的一方离开, 解析就落到唯一的一方, 依赖者照常加载. "
      "合流定理只比较两个终态, 没有直接说这件事. 下面把它写成沿执行的定理.")
   ((Theorem #:id "thm-takeover")
    "设秩有界且满足" (Ref "def-kabove") ", kSub成立."
    (Ol (Li (B "静止状态") ": 在可达的静止状态中, 依赖导出名" $x "的Active fiber, " (&select $x)
            "必有值, 它的选择在" $x "上就是这个值; 优先级严格高于其余候选的那个被选中. "
            "在场, 没有失败, 每个导出依赖" $x "都有" (&select $x) "的值, 私有依赖的键都可见的fiber一定是Active的, 并且绑在选出的作用域上; "
            "依赖一个没有选出值的导出名 (没有候选, 或最高优先级并列) 的fiber不是Active的.")
        (Li (B "根不会丢") ": 执行中没有移除的根到终点仍在场, 基组件和作用域不变, 既没有被移除, 也没有被重新插入. "
            "执行中被移除的fiber到静止的终点已经不在.")
        (Li (B "接手") ": 从可达状态出发, 执行可以移除赢家或任何别的fiber, 只要不移除依赖者" $d
            ", 并且停在静止状态. 则" $d "仍在场; 若它在终点没有失败, 私有依赖可见, 并且每个导出依赖在终点都选出了值 (例如有一个优先级严格最高的候选), 那么"
            $d "是Active的, 绑在选出的作用域上. 剩下的最高优先级并列时, " $d "在场但不是Active的, 并列由" $tied "报告.")))
   (P "第2条要一条新的不变式: 子fiber的spawn撤销项只由它的父fiber持有. 这样退役子fiber碰不到根, 根只会因为自己被移除而离开. "
      "第3条的条件 (终点上选出了值, 依赖者没有失败) 是关于终点的前提, 定理新给出的是依赖者还是原来那个fiber. "
      "败者在自己的作用域下不因撞名而离开 (不同作用域不冲突), 但它是否要重新加载没有定理: "
      "它若还依赖赢家导出的别的名字, 赢家离开时它也会重载. "
      "实例: 导出者A的优先级是20, B是10, 依赖者先绑在A上; 移除A之后只走生命周期步, 依赖者离开, 卸载, 重新开始, 绑到B上, "
      "这个例子里B全程Active. 全部前提由计算给出.")
   (P "结论都在静止的终点上陈述, 依赖者最终会到达静止由" (Ref "thm-klive") "的终止保证. "
      "依赖者不是Active而另有原因 (失败, 私有键不可见) 时, 定理只给条件, 不另讲原因. 讲原因的是"
      (Note0 "笔记0") "中不静默失败的那条定理, 它只对核心陈述, 没有搬到这里.")

   (H2. "Rocq对应" #:id "sec-rocq")
   (P "文件都在cordis-rocq仓库的" (Code "keys/theories/") "下, 逻辑名" (Code "CordisKeys") ", 核心不引用它们.")
   (Tab (HRow "本文" "Rocq" "文件")
        (Row (Ref "thm-kcore") (Code "kstep_core, kstep_fresh, kpreservation, kwf_reachable") (Code "Scoped.v"))
        (Row (Ref "thm-ksafety") (Code "si_reachable, insert_enabled, spawn_ok, react_enabled, provide_self, conflict_scope")
             (Span (Code "ScopedSafety.v") ", " (Code "Scoped.v")))
        (Row (Ref "ex-kbasic") (Code "twice_separate, tie_waits, tie_reported, single_leaves, fired_active, inherited_active, duplicate_rejected") (Code "Examples.v"))
        (Row (Ref "thm-kcons") (Code "sim_back, back_run, sim_fwd, fwd_run") (Code "ScopedCons.v"))
        (Row (Span (Ref "thm-klive") "的第1条") (Code "ktermination, kno_infinite_run, ktermination_reachable") (Code "ScopedTerm.v"))
        (Row (Span (Ref "thm-klive") "的第2条") (Code "kquiet_settled, kquiet_settled_reachable, bt_none_reason") (Code "ScopedProgress.v"))
        (Row (Span (Ref "thm-kconf") "的第1条") (Code "kcontrol_confluence, kselect_confluence") (Code "ScopedConf.v"))
        (Row (Span (Ref "thm-kconf") "的第2条") (Code "kspawn_confluence, select_corr, quiet_child_fresh") (Code "ScopedSpawn.v"))
        (Row (Span (Ref "thm-kconf") "的第3条") (Code "kdynamic_agree, kdynamic_confluence, kstatic_assembly") (Code "ScopedDynamic.v"))
        (Row (Span (Ref "thm-kconf") "的实例") (Code "e2e, no_copair") (Code "ExamplesConf.v"))
        (Row (Ref "thm-takeover") (Code "quiet_sel, select_top, quiet_takeover, quiet_unresolved, SpawnParent, spp_step, step_fwd, root_persists, winner_gone, takeover, takeover_sel, takeover_tied, ex_takeover, ex_winner_gone") (Code "Takeover.v"))
        (Row (Ref "ex-two-branch") (Code "unqualified_rank_is_impossible, name_rank_impossible")
             (Span (Code "ScopedLexicalExamples.v") ", " (Code "ScopedLexicalSimExamples.v")))
        (Row (Span (Ref "sec-lexical") "的克隆表与词法秩") (Code "contextual_clones_terminate, lexical_above_disjoint") (Code "ScopedLexicalRank.v"))
        (Row (Ref "thm-lexical") (Code "sim_kstep, lexical_quiet_settled, lexical_termination, lexical_dynamic_agree, lexical_static_assembly, lexical_spawn_confluence, lexical_control_confluence, roots_total")
             (Code "ScopedLexicalSim.v"))
        (Row (Span (Ref "sec-lexical") "的路径克隆") (Code "path_rank, path_quiet_settled, path_termination, path_dynamic_agree, path_spawn_confluence, path_control_confluence")
             (Code "ScopedLexicalPaths.v"))
        (Row (Span (Ref "ex-two-branch") "的前提") (Code "two_branch_progress, two_branch_termination, two_branch_confluence, two_roots_control")
             (Code "ScopedLexicalSimExamples.v"))
        (Row (Span (Ref "sec-kcompose") "的外部读取") (Code "ka_tables, ka_step, ka_stable") (Code "KeysAsync.v"))
        (Row (Span (Ref "sec-kcompose") "的外部读取: 活性与合流") (Code "ka_termination, ka_quiet_settled, ka_control_confluence, ka_spawn_confluence") (Code "KeysAsyncLive.v"))
        (Row (Span (Ref "sec-kcompose") "的可选依赖") (Code "kostep_cases, kowf_reachable, kostep_conservative, unchosen_reachable, korun_conservative_init") (Code "KeysOptional.v"))
        (Row (Span (Ref "sec-kcompose") "的可选依赖: 活性") (Code "kostep_cases', okinv_reachable, kotermination, koquiet_settled") (Code "KeysOptionalLive.v"))
        (Row (Span (Ref "sec-kcompose") "的可选依赖: 合流") (Code "kocontrol_confluence, koselect_confluence, kospawn_confluence, kospawn_confluenceB, fill_root, fill_child")
             (Span (Code "KeysOptionalConf.v") ", " (Code "KeysOptionalSpawn.v") ", " (Code "KeysOptionalSpawnB.v")))
        (Row (Span (Ref "sec-kcompose") "的可选依赖: 保守性") (Code "oci_step, kosim, ko_back, ko_fwd, koback_run, koback_run_plain, kofwd_run") (Code "KeysOptionalCons.v"))
        (Row (Span (Ref "sec-kcompose") "的交集生命期") (Code "kistep_cases, kiwf_reachable, kistep_conservative, resolved_reachable, kirun_conservative_init") (Code "KeysIntersect.v"))
        (Row (Span (Ref "sec-kcompose") "的交集生命期: 活性") (Code "ikinv_reachable, kitermination, kiquiet_settled") (Code "KeysIntersectLive.v"))
        (Row (Span (Ref "sec-kcompose") "的三者同时") (Code "tables_agree, ktstep_cases, ktwf_reachable, ktrun_intersect_init, ktrun_optional_init") (Code "KeysTriple.v"))
        (Row (Span (Ref "sec-kcompose") "的三者同时: 活性") (Code "ttinv_reachable, kttermination, ktquiet_settled") (Code "KeysTripleLive.v"))
        (Row (Span (Ref "sec-kcompose") "的三者同时: 合流") (Code "ktlrun_kolrun, ktspawn_confluence, ktspawn_confluence_init") (Code "KeysTripleConf.v")))
   (P "保守性 (" (Code "kstep_conservative") ", " (Ref "thm-kcons") ", 以及组合一侧的" (Code "kostep_conservative")
      ", " (Code "kistep_conservative") "和沿执行的版本, 以及可选依赖一侧的保守性" (Code "KeysOptionalCons.v") "), 组合时的表相等 (" (Code "ka_tables") ", " (Code "ka_step") ", " (Code "ka_stable")
      ", " (Code "tables_agree") "), 以及交集生命期一侧和三者组合中依赖链接条件的结论 (含三者组合的合流) 用到函数外延性; "
      "其余定理, 包括" (Code "KeysAsyncLive.v") ", " (Code "KeysOptionalLive.v") "以及键与可选依赖的合流的全部结论, 不依赖任何公理.")
   ))
