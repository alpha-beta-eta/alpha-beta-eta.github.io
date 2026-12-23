#lang racket
(provide thunk:abstracting_definitional_interpreters.html)
(require SMathML)
(define-syntax-rule (define-code* (id str) ...)
  (begin
    (define id (Code str))
    ...))
(define-code*
  (:ev "ev")
  (:ev0 "ev₀")
  (:ev@ "ev@")
  (:monad@ "monad@")
  (:define-monad "define-monad")
  (:return "return")
  (:bind "bind")
  (:do "do")
  (:ask-env "ask-env")
  (:local-env "local-env")
  (:get-store "get-store")
  (:update-store "update-store")
  (:mrun "mrun")
  (:run "run")
  (:alloc "alloc")
  (:alloc@ "alloc@")
  (:store@ "store@")
  (:find "find")
  (:ext "ext")
  (:zero? "zero?")
  (:delta@ "δ@")
  (:delta^@ "δ^@")
  (:delta^ "δ^")
  (:alloc^ "alloc^")
  (:alloc^@ "alloc^@")
  (:monad^@ "monad^@")
  (:store-nd@ "store-nd@")
  (:FailT "FailT")
  (:StateT "StateT")
  (:StateT+ "StateT+")
  (:ReaderT "ReaderT")
  (:WriterT "WriterT")
  (:WriterT_List "WriterT List")
  (:NondetT "NondetT")
  (:List "List")
  (:Set "Set")
  (:tell "tell")
  (:ev-tell "ev-tell")
  (:ev-dead@ "ev-dead@")
  (:eval-dead@ "eval-dead@")
  (:put-dead "put-dead")
  (:get-dead "get-dead")
  (:fix_ev "(fix ev)")
  (:N "'N")
  (:/ "'/")
  (:failure "'failure")
  (:mplus "mplus")
  (:for/monad+ "for/monad+")
  (:monad-cache@ "monad-cache@")
  (:ev-cache "ev-cache")
  (:ev-cache@ "ev-cache@")
  (:fix-cache@ "fix-cache@")
  (:$in "$in")
  (:$out "$out")
  (:$+ "$⁺")
  (:$ "$")
  (:eval "eval")
  (:mlfp "mlfp")
  (:e "e")
  (:f "f")
  (:x "x")
  (:id "id")
  (:0 "0")
  (:1 "1")
  (:2 "2")
  (:3 "3")
  (:precise-delta@ "precise-δ@")
  (:store-crush@ "store-crush@")
  (:get-path-cond "get-path-cond")
  (:refine "refine")
  (:ev-collect@ "ev-collect@")
  (:ev-roots@ "ev-roots@")
  (:gc "gc")
  (:roots-v "roots-v"))
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
(define (Url url) (Href url url))
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define-Entry*
  (Figure "图" "figure"))
(define $varsigma (Mi "&sigmaf;"))
(define (it s) (Mi s #:attr* '((mathvariant "italic"))))
;grammar rows
(define (GRow lhs op rhs ann)
  (Tr (Td lhs) (Td (Code op)) (Td rhs) (Td ann)))
;components: a boxed name followed by code
(define (Comp name . code*)
  (Div (Div #:attr* '((style "text-align: right"))
            (Code name #:attr* '((style "border: 1px solid; padding: 0 0.3em"))))
       (apply CodeB code*)))
(define (CompI name str)
  (Div (Div #:attr* '((style "text-align: right"))
            (Code name #:attr* '((style "border: 1px solid; padding: 0 0.3em"))))
       (CodeBI str)))
;free variables of the interpreter are set in italics
(define fv-rx
  #px"(?<=[( ])(return|bind|ask-env|local-env|find|ext|alloc|zero\\?|δ)(?=[ )\r\n])")
(define (CodeBI str)
  (let loop ((i 0) (pos* (regexp-match-positions* fv-rx str)) (acc '()))
    (if (null? pos*)
        (apply CodeB (reverse (cons (substring str i) acc)))
        (let ((s (caar pos*)) (e (cdar pos*)))
          (loop e (cdr pos*)
                (list* (I (substring str s e)) (substring str i s) acc))))))
(define (thunk:abstracting_definitional_interpreters.html)
  (parameterize ([local-entry? #f]
                 [separate-class? #t])
  (TnTmPrelude
   #:title "抽象化定义性解释器"
   #:css "styles.css"
   (H1. "抽象化定义性解释器")
   (Div #:attr* '((style "text-align: center")) "函数式珍珠")
   (P "David Darais, Nicholas Labich, Phúc C. Nguyễn, David Van Horn (马里兰大学). 原文标题为"
      (Q "Abstracting Definitional Interpreters: Functional Pearl")
      ", 发表于Proc. ACM Program. Lang. 1, ICFP, Article 12 (2017年9月), arXiv:1707.04755.")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("functional pearl" "函数式珍珠")
     ("definitional interpreter" "定义性解释器")
     ("abstract definitional interpreter / definitional abstract interpreter"
      "抽象定义性解释器 / 定义性抽象解释器")
     ("defining language / defined language" "定义语言 / 被定义语言")
     ("metalanguage" "元语言")
     ("abstracting abstract machines (AAM)" "抽象化抽象机 (AAM)")
     ("compositional evaluator" "组合式求值器")
     ("pushdown control flow / pushdown analysis" "下推控制流 / 下推分析")
     ("call-return matching" "调用-返回匹配")
     ("collecting semantics / trace semantics" "收集语义 / 迹语义")
     ("reachable state semantics" "可达状态语义")
     ("store / store-allocate" "存储 / 在存储中分配")
     ("store-widening / widened store" "存储加宽 / 加宽的存储")
     ("join / dereference" "并 / 解引用")
     ("sound / soundness / over-approximation" "可靠的 / 可靠性 / 过近似")
     ("precision" "精度")
     ("open recursive style" "开放递归风格")
     ("instrumentation" "插桩")
     ("component / mix-in" "组件 / 混入")
     ("monad transformer (stack)" "单子变换器 (栈)")
     ("unfixed / closed evaluator" "未取不动点的 / 封闭的求值器")
     ("configuration" "格局")
     ("cache / oracle" "缓存 / 神谕")
     ("co-inductive" "余归纳的")
     ("monovariant" "单变的")
     ("big-step reachability semantics" "大步可达性语义")
     ("symbolic execution / path condition / path-sensitive" "符号执行 / 路径条件 / 路径敏感的")
     ("blame semantics" "归咎语义")
     ("abstract garbage collection / root set" "抽象垃圾回收 / 根集")
     ("introspective pushdown analysis" "内省下推分析")
     ("tabling" "制表")
     ("shallow embedding" "浅嵌入")
     ("defunctionalization / refocusing" "去函数化 / 重聚焦")
     ("logic flow analysis" "逻辑流分析")
     ("literate program" "文学化程序"))
    'align "center")
   (H2 "摘要")
   (P "在这篇函数式珍珠中, 我们考察以定义性解释器作为高阶编程语言的抽象解释的基础. "
      "事实证明, 定义性解释器, 尤其是以单子风格写成的定义性解释器, "
      "可以为各种各样的收集语义, 抽象解释, 符号执行以及它们的混合提供一个很好的基础.")
   (P "但这个故事真正的洞见, 是重演了Reynolds的里程碑式论文"
      (I "Definitional Interpreters for Higher-Order Programming Languages")
      "中的一个洞见. 他在那篇论文中观察到, 定义性解释器使得被定义语言能够继承定义语言的性质. "
      "我们表明, 对于定义性" (Em "抽象") "解释器, 同样的结论也成立. 值得注意的是, "
      "我们观察到抽象定义性解释器可以继承所谓的" (Q "下推控制流")
      "性质, 即在抽象语义中函数调用和返回是精确匹配的, 而这仅仅凭借定义语言的函数调用机制就能做到.")
   (P "对于高阶语言达到这一性质的最初的方法出现在近十年之内, 此后成为许多论文的主题. "
      "这些方法从状态机语义出发, 并且无一例外地需要大量的技术工程才能恢复下推控制流的精度. "
      "与之相反, 如果从一个定义性解释器出发, 下推控制流性质是元语言所固有的, "
      "不需要任何进一步的技术机制就能达到.")
   (P (B "CCS概念") ": • Software and its engineering → Automated static analysis; Functional languages;")
   (P (B "其他关键词") ": 解释器, 抽象解释器")
   (H2. "引言" #:id "intro")
   (P "抽象解释器的目的是可靠而有效地计算其具体对应物的一个过近似. 对于高阶语言, "
      "这些具体解释器往往被表述为状态机 (例如Jagannathan和Weeks (1995); Jagannathan等 (1998); "
      "Wright和Jagannathan (1998); Might和Shivers (2006a); Midtgaard和Jensen (2008); "
      "Midtgaard和Jensen (2009); Might和Van Horn (2011); 以及Sergey等 (2013)). "
      "作出这一选择有好几个原因: 它们使用定义在同样简单的数据结构上的简单的转移函数来运作, "
      "它们把计算状态的所有方面都显式化了, 并且在可达状态的集合中计算不动点是直接的. "
      "基于状态机的方法的精髓被Van Horn和Might提炼为他们的" (Q "抽象化抽象机")
      " (AAM) 技术, 它提供了一种系统的方法, 从CEK机或Krivine机这样的标准抽象机构造出抽象解释器 "
      "(Van Horn和Might 2010). 想为自己的语言构建抽象解释器和程序分析工具的语言设计者, "
      "现在 (至少在原则上) 可以先构建一个状态机解释器, 然后摇动曲柄, 构造出起近似作用的抽象对应物.")
   (P "从这些已有的工作中自然会产生一个问题: 对于"
      (Em "不是") "写成状态机, 而是写成高层次的定义性解释器 (即递归的, 组合式的求值器) 的解释器, "
      "能否施行一种类似于AAM的系统的抽象技术? 这篇函数式珍珠给出了肯定的回答, "
      "并展示了这样做的一些有趣的后果.")
   (P "首先, 我们表明AAM的配方只需对原方法稍加改动就能应用于定义性解释器. "
      "在这个新的场景中, 主要的技术挑战是以一种既可靠又总是终止的方式来处理解释器的不动点"
      -- "对不动点的朴素抽象是可靠的, 但并不总是终止; 而朴素地对不动点使用缓存能保证终止, "
      "却本质上是不可靠的. 我们用一种带缓存的不动点寻找算法来应对这一技术挑战, "
      "在抽象任意的定义性解释器时, 它既是可靠的, 又保证终止.")
   (P "其次, 我们主张抽象定义性解释器的视角在两个方面富有成果. 第一个方面并不令人意外: "
      "高层次的抽象解释器在可复用和可扩展方面具有其具体对应物通常的那些好的性质. "
      "特别地, 我们表明抽象解释器可以用单子变换器来组织, 并且效果很好. 第二个方面则更令人意外, "
      "我们认为对它的观察是这篇珍珠的主要贡献.")
   (P "与抽象机不同, 定义性解释器可以让计算的某些方面保持隐式, 依靠" (Em "定义")
      "语言的语义来定义" (Em "被定义") "语言的语义. 这是Reynolds (1972) 在他的里程碑式论文"
      (I "Definitional Interpreters for Higher-order Programming Languages")
      "中作出的观察. 例如, Reynolds表明, 可以写出这样一个定义性解释器: "
      "当元语言是按值调用时, 它定义一个按值调用的语言; 当元语言是按名调用时, "
      "它定义一个按名调用的语言. 受Reynolds的启发, 我们表明" (Em "抽象")
      "定义性解释器同样可以继承元语言的性质. 特别地, 我们构造了一个抽象定义性解释器, "
      "其中没有延续或调用栈的显式表示. 相反, 这个解释器以一种直接的递归风格写成, "
      "调用栈由元语言隐式地处理. 从这一构造中浮现出来的是一个作为全函数的抽象求值函数, "
      "它可靠地近似给定程序所有可能的具体执行. 但值得注意的是, 由于抽象求值器依靠元语言来隐式地管理调用栈, "
      "很容易看出它在调用与返回的匹配上没有引入任何近似, 因此实现了一个"
      (Q "下推") "分析 (Earl等 2010; Vardoulakis和Shivers 2011), 而这完全不需要任何显式的机制.")
   (H3 "概要")
   (P "在这篇珍珠的余下部分, 我们把AAM方法改编到递归定义的组合式求值函数 (也就是定义性解释器) 的场景中. "
      "我们首先简要回顾AAM配方的基本要素 (" (Ref "machines") "), 然后定义我们的定义性解释器 ("
      (Ref "interpreter") "). 这个解释器大体上是标准的, 但它以单子的, 可扩展的风格写成, "
      "以便在我们所考察的各种形式的语义中复用. AAM技术基本上可以直接应用: "
      "在存储中分配绑定, 并可靠地使堆有限化. 但朴素地运行时, 解释器并不总是终止. "
      "为了解决这个问题, 我们引入一种缓存策略和一个简单的不动点计算, 以确保解释器终止 ("
      (Ref "caching") "). 正是在这一点上, 我们观察到所构建的解释器享有Reynolds式的"
      (Q "下推") "性质" -- "它继承自我们的解释器的定义语言, 不需要任何显式的机制 ("
      (Ref "pushdown") ").")
   (P "确立了主要结果之后, 我们以几则简短的小品探索一些变体, 以展示我们的定义性抽象解释器方法的灵活性. "
      "首先我们考虑广泛使用的所谓" (Q "存储加宽")
      "技术, 它通过全局地而非局部地建模抽象存储, 以精度换取效率 (" (Ref "widening")
      "). 得益于解释器的单子表述, 这只需简单地重排单子变换器栈就能做到. "
      "我们还探索了一些别的抽象, 表明由于构造是可扩展的, 很容易用抽象解释器的不同组件做实验. "
      "特别地, 我们定义了原语运算的另一种解释, 它在存储中的并迫使引入近似之前始终保持完全精确 ("
      (Ref "alternative") "). 作为另一个变体, 我们探索如何把某种形式的符号执行作为我们的解释器的又一个实例来计算 ("
      (Ref "symbolic") "). 最后, 我们展示如何纳入所谓的" (Q "抽象垃圾回收")
      ", 这是一种众所周知的技术, 它通过清除不可达的存储位置来提高抽象解释的精度, "
      "从而避免将来会导致不精确的并 (" (Ref "gc")
      "). 最后这个变体意义重大, 因为它表明, 尽管我们没有栈的显式表示, "
      "仍然可以计算那些通常需要这种显式表示 (以便为垃圾回收计算根集) 的分析.")
   (P "最后, 我们把我们的工作放到关于高阶抽象解释的已有文献的背景中 (" (Ref "related")
      "), 并得出一些结论 (" (Ref "conclusions") ").")
   (H3 "风格")
   (P "为了尽可能具体地传达本文的想法, 我们给出实现我们的定义性抽象解释器及其所有变体的代码. "
      "我们使用Racket (Flatt和PLT 2010) 的一个应用式子集作为元语言, 它是Scheme的一种方言. "
      "这个选择基本上无关紧要: 任何函数式语言都可以. 不过, 为了便于扩展, 我们使用Racket的"
      (Em "unit") "系统 (Flatt和Felleisen 1998) 来编写可以链接在一起的程序组件.")
   (P "这篇珍珠中给出的所有代码都能运行; 本文档就是一个文学化的Racket程序. "
      "我们还实现了一个小型DSL, 用来方便地组合这些解释器并用它们做实验. "
      "源代码, 文档以及一份简短的教程可以在下面的URL获得:"
      (Div #:attr* '((style "text-align: center"))
           (Url "https://github.com/plum-umd/abstracting-definitional-interpreters")))
   (H2. "从机器到组合式求值器" #:id "machines")
   (P "近年来, 人们在以抽象机 (一阶转移系统) 为语义基础, 系统地构造高阶语言的抽象解释器方面付出了相当大的努力. "
      "抽象解释的所谓" (Em "抽象化抽象机") " (AAM) 方法 (Van Horn和Might 2010) "
      "是一个把机器语义变换为易于抽象的形式的配方. 这个变换包括以下要素:"
      (Ul (Li "在存储中分配延续;")
          (Li "在存储中分配变量绑定;")
          (Li "使用把地址映射到值的" (Em "集合") "的存储;")
          (Li "把存储更新解释为并; 以及")
          (Li "把存储的解引用解释为非确定性选择.")))
   (P "由于原机器与导出的机器以步步同步的方式对应, 这些变换是保持语义的. "
      "以这种方式变换语义之后, 一个" (Em "可计算的") "抽象解释器可以这样得到:"
      (Ul (Li "把存储分配限制在一个有限的地址集合上; 以及")
          (Li "把基本值加宽到某个抽象域.")))
   (P "施行这些变换之后, 所得的抽象解释器的可靠性和可计算性便是不言自明而且容易证明的.")
   (P "AAM方法已被应用于各种各样的语言和应用. 鉴于这一方法的成功, "
      "人们自然会想知道它对低层次机器的使用中什么才是本质的. 对于语义的更高层次的表述, "
      "比如在表达式的句法上递归定义的组合式求值函数, 是否可能有类似的方法, 这一点完全不清楚.")
   (P "本文表明, AAM方法的精髓可以应用于高层次的语义基础. 我们表明, "
      "以单子风格写成的组合式求值器可以表达与AAM类似的抽象, 而且和AAM一样, 设计仍然是系统的. "
      "此外, 我们表明高层次的语义提供了机器模型所没有的若干好处.")
   (P "关于" (Em "可扩展") "解释器的工具和技术, 已有大量的工作 (Jaskelioff 2009; Kiselyov 2012; "
      "Liang等 1995), 它们全都适用于高层次的语义. 通过把高阶语言的抽象解释置于高层次的语义基础之上, "
      "我们就能把这些结果运用到可扩展抽象解释器的构造中.")
   (H2. "一个定义性解释器" #:id "interpreter")
   (P "我们首先为一个小而有代表性的高阶函数式语言构造一个定义性解释器. "
      "该语言的抽象句法如下; 它包括变量, 数, 数上的二元运算, 条件式, 递归表达式, 函数以及应用."
      (CTable
       (GRow (&in $e (it "exp")) "::=" (Code "(vbl " (I "x") ")") "[变量]")
       (GRow "" "|" (Code "(num " (I "n") ")") "[数]")
       (GRow "" "|" (Code "(if0 " (I "e") " " (I "e") " " (I "e") ")") "[条件式]")
       (GRow "" "|" (Code "(op2 " (I "b") " " (I "e") " " (I "e") ")") "[二元运算]")
       (GRow "" "|" (Code "(app " (I "e") " " (I "e") ")") "[应用]")
       (GRow "" "|" (Code "(rec " (I "x") " " (I "e") ")") "[递归绑定]")
       (GRow "" "|" (Code "(lam " (I "x") " " (I "e") ")") "[函数定义]")
       (GRow (&in $x (it "var")) "::=" (Code "x, y, &hellip;") "[变量名]")
       (GRow (&in $b (it "bin")) "::=" (Code "+, -, &hellip;") "[二元原语]"))
      "{译注: 原文的文法中漏掉了二元运算一行, 并且把" (Code "(num " (I "n") ")")
      "标为[条件式], 把" (Code "(if0 " (I "e e e") ")")
      "标为[二元运算], 这里按" (Ref "fig-1") "的解释器补全并更正.}")
   (P "这个语言的解释器定义在" (Ref "fig-1") "中. 乍看之下, 它有许多常规的方面: "
      "它通过在表达式句法上的结构递归组合式地定义; 它定义了一个按值调用的函数式语言; "
      "它把函数值表示为一个把lambda项与求值环境配成对的闭包数据结构; "
      "它以单子的方式组织, 并使用单子运算与环境和存储交互; 它还依靠一个辅助函数"
      $delta "来解释原语运算.")
   ((Figure #:id "fig-1")
    "可扩展的定义性解释器"
    (CompI "ev@" "(define ((ev ev) e)
  (match e
    [(num n)        (return n)]
    [(vbl x)        (do ρ ← ask-env
                        (find (ρ x)))]
    [(if0 e₀ e₁ e₂) (do v  ← (ev e₀)
                        z? ← (zero? v)
                        (ev (if z? e₁ e₂)))]
    [(op2 o e₀ e₁)  (do v₀ ← (ev e₀)
                        v₁ ← (ev e₁)
                        (δ o v₀ v₁))]
    [(rec f e)      (do ρ  ← ask-env
                        a  ← (alloc f)
                        ρ′ ≔ (ρ f a)
                        v  ← (local-env ρ′ (ev e))
                        (ext a v)
                        (return v))]
    [(lam x e₀)     (do ρ ← ask-env
                        (return (cons (lam x e₀) ρ)))]
    [(app e₀ e₁)    (do (cons (lam x e₂) ρ) ← (ev e₀)
                        v₁ ← (ev e₁)
                        a  ← (alloc x)
                        (ext a v₁)
                        (local-env (ρ x a) (ev e₂)))]))"))
   (P "有几个表面上的方面值得简单说明一下: 环境" $rho "是有限映射, 句法" (Code "(ρ x)") "表示"
      (app $rho $x) ", 而" (Code "(ρ x a)") "表示" (: $rho (bra0 (&\|-> $x $a)))
      ". 递归表达式" (Code "(rec f e)") "把" :f "绑定到在" :e "自身的作用域中对" :e
      "求值的结果; 如果对" :e "求值需要对" :f "求值, 那就是一个运行时错误. "
      "{译注: 原文此处写作" (Code "e₀") ", 应为笔误.} "
      :do "记号照例只是" :bind "的简写:"
      (CodeB "(do x ← e . r) ≡ (bind e (λ (x) (do . r)))
    (do e . r) ≡ (bind e (λ (_) (do . r)))
(do x ≔ e . r) ≡ (let ((x e)) (do . r))
        (do b) ≡ b"))
   (P "最后, 有两个非常规的方面值得注意.")
   (P "第一, 解释器以" (Em "开放递归风格") "写成; 求值器并不递归地调用自身, 而是接受一个函数"
      :ev "作为参数" -- "它遮蔽了正在定义的函数" :ev "的名字" -- "并调用" :ev
      " (参数) 来代替自递归. 这是在没有递归绑定的场景中对递归函数的一种标准编码. "
      "由外部的函数 (比如Y组合子) 来闭合这个递归的环. 这种开放递归的形式至关重要, "
      "因为它允许拦截递归调用, 以对解释器进行" (Q "深度") "插桩.")
   (P "第二, 这段代码显然是" (Em "不完整的") ". 其中有若干自由变量 (排成斜体), 它们实现了以下内容:"
      (Ul (Li "解释器底层的单子: " (Code (I "return")) "和" (Code (I "bind")) ";")
          (Li "原语的解释: " (Code (I "δ")) "和" (Code (I "zero?")) ";")
          (Li "环境运算: 用于取得环境的" (Code (I "ask-env")) "和用于安装环境的"
              (Code (I "local-env")) ";")
          (Li "存储运算: 用于更新存储的" (Code (I "ext")) "和用于解引用位置的"
              (Code (I "find")) "; 以及")
          (Li "一个分配 (" (Code (I "alloc")) "ate) 新的存储位置的运算.")))
   (P "接下来, 我们会频繁使用涉及自由变量的定义, 我们把这样的一集定义称为一个" (Em "组件")
      ". 我们假定组件可以被命名 (在这里, 我们把这个组件命名为" :ev@
      ", 由右上角的方框标出), 并且可以链接在一起以消除自由变量. "
      "{原注: 在我们的实现中, 我们用Racket的" (Em "unit") " (Flatt和Felleisen 1998) 来建模组件.}")
   (P "接下来我们考察一组补全这个定义性解释器的组件, 如" (Ref "fig-2") "所示. 第一个组件"
      :monad@ "使用了一个宏" :define-monad ", 它根据一个单子变换器栈生成一组绑定. "
      "我们用一个失败单子来建模除以零的错误, 用一个状态单子来建模存储, 用一个读取器单子来建模环境. "
      :define-monad "形式为" :return ", " :bind ", " :ask-env ", " :local-env ", "
      :get-store "和" :update-store "生成绑定; 它们的定义是标准的 (Liang等 1995).")
   (P "我们还为单子计算定义了" :mrun
      " {译注: 原文此处写作" :run ", 而代码中的名字是" :mrun ".}"
      ", 它从空环境和空存储开始:"
      (CodeB "(define (mrun m)
  (run-StateT ∅ (run-ReaderT ∅ m)))"))
   (P "尽管" :define-monad "形式隐藏了一些细节, 这个组件也完全可以等价地显式写出. 例如, "
      :return "和" :bind "可以定义为:"
      (CodeB "(define (((return a) r) s) (cons a s))
(define (((bind ma f) r) s)
  (match ((ma r) s)
    [(cons a s′) (((f a) r) s′)]
    ['failure 'failure]))"))
   (P "到目前为止, 我们对单子变换器的使用只是一种便利, 然而在后面轻松地导出新的分析时, "
      "单子抽象将变得必不可少.")
   ((Figure #:id "fig-2")
    "定义性解释器的组件"
    (Comp "monad@" "(define-monad (ReaderT (FailT (StateT ID))))")
    (Comp "δ@" "(define (δ o n₀ n₁)
  (match o
    ['+ (return (+ n₀ n₁))]
    ['- (return (- n₀ n₁))]
    ['* (return (* n₀ n₁))]
    ['/ (if (= 0 n₁) fail (return (/ n₀ n₁)))]))
(define (zero? v) (return (= 0 v)))")
    (Comp "store@" "(define (find a) (do σ ← get-store
                     (return (σ a))))
(define (ext a v) (update-store (λ (σ) (σ a v))))")
    (Comp "alloc@" "(define (alloc x) (do σ ← get-store
                      (return (size σ))))"))
   (P :delta@ "组件定义了原语的解释, 它是用底层的单子给出的. " :alloc@ "组件提供了"
      :alloc ", 它取出存储并用存储的大小返回一个新鲜地址, 这里假定了不变式"
      (Code "(∈ a σ) ⇔ (&lt; a (size σ))") ". " :alloc
      "函数接受单个参数, 即正在为其分配绑定的变量的名字. 目前这个参数被忽略, 但在抽象化闭包时 ("
      (Ref "closures") ") 它会变得有意义. " :store@ "组件定义了在存储中查找值和扩展值的"
      :find "和" :ext ".")
   (P "拼图中剩下的仅有的几块是一个不动点组合子和解释器的主入口, 它们定义起来很直接:"
      (CodeB "(define ((fix f) x) ((f (fix f)) x))
(define (eval e) (mrun ((fix ev) e)))"))
   (P "利用Racket的语言即库特性 (Tobin-Hochstadt等 2011), 我们构造了与这个解释器交互的REPL. "
      "下面几个求值的例子用一种简洁的具体句法展示了解释器的运作. "
      "这里是一个在空环境上的闭包, 与空存储配成对, 还有另一个在非空环境上的闭包, 与非空存储配成对:"
      (CodeB "> (λ (x) x)
'(((λ (x) x) . ()) . ())"))
   (P "这里是一个在非空环境和存储上的闭包:"
      (CodeB "> ((λ (x) (λ (y) x)) 4)
'(((λ (y) x) . ((x . 0))) . ((0 . 4)))"))
   ((Figure #:id "fig-3")
    "迹收集语义"
    (Comp "trace-monad@" "(define-monad (ReaderT (FailT (StateT (WriterT List ID)))))")
    (Comp "ev-tell@" "(define (((ev-tell ev₀) ev) e)
  (do ρ ← ask-env  σ ← get-store
      (tell (list e ρ σ))
      ((ev₀ ev) e)))"))
   (P "原语运算按预期工作:"
      (CodeB "> (* (+ 3 4) 9)
'(63 . ())"))
   (P "除以零的错误导致失败:"
      (CodeB "> (/ 5 (- 3 3))
'(failure . ())"))
   (P "因为我们的单子栈把" :FailT "放在" :StateT "之上, 答案中包含了出错时的 (空) 存储. 如果我们把"
      :monad@ "改为使用" (Code "(ReaderT (StateT (FailT ID)))") ", 失败就不会包含存储:"
      (CodeB "> (/ 5 (- 3 3))
'failure"))
   ((Figure #:id "fig-4")
    "死代码收集语义"
    (Comp "dead-monad@" "(define-monad (ReaderT (StateT (StateT (FailT ID)))))")
    (Comp "ev-dead@" "(define (((ev-dead ev₀) ev) e)
  (do θ ← get-dead
      (put-dead (set-remove θ e))
      ((ev₀ ev) e)))")
    (Comp "eval-dead@" "(define ((eval-dead eval) e₀)
  (do (put-dead (subexps e₀))
      (eval e₀)))"))
   (P "至此我们定义了一个简单的定义性解释器, 不过其中涉及的可扩展组件"
      -- "单子运算和开放递归" -- "将使我们能够实例化同一个解释器, 得到各种各样有用的抽象解释.")
   (H3. "收集的变体" #:id "collecting")
   (P "抽象解释的形式化发展常常从所谓的" (Q "非标准收集语义")
      "开始. 收集语义的一种常见形式是迹语义, 它收集解释器所到达的状态的流. "
      (Ref "fig-3") "展示了一个追踪解释器的单子栈, 以及求值器的一个" (Q "混入") ". 单子栈添加了"
      :WriterT_List ", 它提供了一个新的运算" :tell ", 用于把一列项写入已到达状态的流. "
      :ev-tell "函数是对底层的一个未取不动点的求值器" :ev0
      "的包装, 它把自己插入到每次递归调用之间, " :tell
      "出求值器的当前状态: 当前的表达式, 环境和存储. 于是顶层的求值函数为:"
      (CodeB "(define (eval e) (mrun ((fix (ev-tell ev)) e)))"))
   (P "现在, 当一个表达式被求值时, 我们得到一个答案以及求值器见过的所有状态的列表, "
      "按它们被见到的顺序排列. 例如:"
      (CodeB "> (* (+ 3 4) 9)
'((63 . ())
  ((* (+ 3 4) 9) () ())
  ((+ 3 4) () ())
  (3 () ())
  (4 () ())
  (9 () ()))"))
   (P "如果我们在单子栈中把" :List "换成" :Set ", 就会得到一个" (Em "可达") "状态语义, "
      "这是收集语义的另一种常见形式, 它丢失了状态的顺序和重复.")
   (P "作为收集语义的另一个变体, 我们展示如何收集程序中的" (Em "死代码")
      ". 这里我们使用的单子栈有一个额外的状态成分 (其运算名为" :put-dead "和" :get-dead
      "), 它存储死表达式的集合. 一开始, 这个集合包含程序的所有子表达式. "
      "随着解释器对表达式求值, 它会把它们从死集合中移除.")
   (P (Ref "fig-4") "定义了死代码收集语义的单子栈以及" :ev-dead@ "组件, 后者是对求值器" :ev0
      "的另一个混入, 它在递归之前移除给定的子表达式. 由于计算死代码需要一个外层的包装, "
      "把死代码的初始集合设为程序的所有子表达式, 我们定义了" :eval-dead@ ", 它接受一个"
      (Em "封闭的求值器") ", 即形如" :fix_ev "的东西. 把这些部件放在一起, 死代码收集语义定义为:"
      (CodeB "(define (eval e) (mrun ((eval-dead (fix (ev-dead ev))) e)))"))
   (P "用死代码解释器运行一个程序, 会产生一个答案以及在程序运行期间未被求值的表达式的集合:"
      (CodeB "> (if0 0 1 2)
(cons '(1 . ()) (set 2))
> (λ (x) x)
(cons '(((λ (x) x) . ()) . ()) (set 'x))
> (if0 (/ 1 0) 2 3)
(cons '(failure . ()) (set 3 2))"))
   (P "我们的设置使得不仅表达具体解释器很容易, 表达这些有用的收集语义形式也很容易.")
   (H3. "抽象化基本值" #:id "base-values")
   (P "我们的解释器必须先变得可判定, 才能被视为一个分析, 而迈向可判定性的第一步是把语言的基本类型抽象为某种有限的东西. "
      "对于我们的数这一基本类型, 我们通过引入一个新的" (Em "抽象") "数来做到这一点, 它写作" :N
      ", 代表所有数的集合. 抽象数由原语运算的另一种解释引入, 见" (Ref "fig-5")
      ", 它在所有情况下都简单地产生" :N ".")
   (P "对" :/ "的抽象需要小心一些. 如果分母是抽象数" :N ", 那么程序可能因除以零而失败, 因为"
      :0 "包含在" :N "的解释之中. 因此当分母是" :N "时有" (Em "两个") "可能的答案: " :N "和"
      :failure ". 通过把非确定性" :NondetT "引入单子栈, 两个答案都被" :return
      "出来. 添加非确定性提供了用于结合多个答案的" :mplus "运算. 非确定性也用在" :zero?
      "中, 它对" :N "同时返回真和假.")
   (P "把" :delta^@ "和带非确定性的单子栈链接在一起, 我们就得到一个产生结果集合的求值器:"
      (CodeB "> (* (+ 3 4) 9)
'((N . ()))
> (/ 5 (+ 1 2))
'((failure . ()) (N . ()))
> (if0 (+ 1 0) 3 4)
'((4 . ()) (3 . ()))"))
   (P "如果我们把" :delta^@ "与" (Em "追踪") "单子栈加上非确定性链接起来:"
      (CodeB "> (if0 (+ 1 0) 3 4)
(set
 '((4 . ()) (if0 (+ 1 0) 3 4) (+ 1 0) 1 0 4)
 '((3 . ()) (if0 (+ 1 0) 3 4) (+ 1 0) 1 0 3))"))
   ((Figure #:id "fig-5")
    "抽象化原语运算"
    (Comp "monad^@" "(define-monad (ReaderT (FailT (StateT (NondetT ID)))))")
    (Comp "δ^@" "(define (δ o n₀ n₁)
  (match* (o n₀ n₁)
    [('+ _ _)        (return 'N)]
    [('/ _ (? num?)) (if (= 0 n₁) fail (return 'N))]
    [('/ _ 'N)       (mplus fail (return 'N))] ...))
(define (zero? v)
  (match v
    ['N (mplus (return #t) (return #f))]
    [_  (return (= 0 v))]))"))
   ((Figure #:id "fig-6")
    "抽象化分配: 0CFA"
    (Comp "alloc^@" "(define (alloc x) (return x))")
    (Comp "store-nd@" "(define (find a)
  (do σ ← get-store
      (for/monad+ ([v (σ a)])
        (return v))))
(define (ext a v)
  (update-store (λ (σ) (σ a (if (∈ a σ) (set-add (σ a) v) (set v))))))"))
   (P "显然, 解释器只会见到有限多个数 (包括" :N "), 因为" $delta
      "的参数只会包括出现在程序文本中的数, 或者先前使用" $delta "的结果, 而后者就是" :N
      ". 然而, 解释器对所有输入都停机, 这绝对不成立. 首先, 仍然可能产生无穷多个闭包. "
      "其次, 解释器没有办法检测到它遇到了一个循环. 要做出一个会终止的抽象解释器, 需要同时解决这两个问题. "
      "我们接下来看如何抽象化闭包.")
   (H3. "抽象化闭包" #:id "closures")
   (P "闭包由代码" -- "一个lambda项" -- "和环境" -- "一个从变量到地址的有限映射"
      -- "组成. 由于lambda项和变量的集合受程序文本的限制, 要使闭包有限化, 只需使地址的集合有限化. "
      "遵循AAM方法, 我们通过修改分配函数, 使之产生取自一个有限集合的元素来做到这一点. "
      "为了在语义中保持可靠性, 我们修改存储, 使之把地址映射到值的" (Em "集合")
      ", 把存储更新建模为并, 并把解引用建模为非确定性选择.")
   (P (Em "任何") "产生有限集合的分配函数的抽象都可以 (不可能作出不可靠的选择), "
      "但抽象的选择将决定所得分析的精度. 一个简单的选择是用变量的名字作为它的地址来分配变量. "
      "这给出一个单变的, 或者说类似0CFA的抽象.")
   (P (Ref "fig-6") "展示了实现单态分配的组件" :alloc^@ ", 以及实现" :find "和" :ext
      "的组件" :store-nd@ ", 后两者与一个映射到值的" (Em "集合") "的存储交互. "
      :for/monad+ "形式是用" :mplus "来结合一集计算的一种便利写法, 用它是为了让" :find
      "返回存储中给定地址处的" (Em "所有") "值. " :ext
      "函数在地址已被分配时取并, 否则就把地址映射到一个单元素集合. "
      "把这些组件与前面同样的单子栈链接起来, 我们就得到一个每当变量被绑定到多个值时就会丢失精度的解释器. "
      "例如, 下面这个程序把" :x "同时绑定到" :1 "和" :2 ", 运行时会产生两个答案:"
      (CodeB "> (let ((f (λ (x) x)))
    (f 1)
    (f 2))
'(1 2)"))
   (P "我们的抽象解释器现在有了一个真正有限的域; 下一步是检测状态空间中的循环, 以达到终止.")
   (H2. "缓存与寻找不动点" #:id "caching")
   (P "此时, 把" :monad^@ ", " :delta^@ ", " :alloc^@ "和" :store-nd@
      "组件链接在一起得到的解释器, 对于给定的程序只会访问有限多个格局. 一个格局 ("
      $varsigma ") 由一个表达式 (" :e "), 环境 (" $rho ") 和存储 (" $sigma
      ") 组成. 这个格局是有限的, 因为: 表达式在给定的程序中是有限的; "
      "环境是从变量 (同样在程序中是有限的) 到地址的映射; 得益于" :alloc^
      ", 地址是有限的; 存储把地址映射到值的集合; 基本值被" :delta^
      "抽象为一个有限集合; 而闭包由一个表达式和一个环境组成, 两者都是有限的.")
   (P "尽管解释器只会见到有限多个输入, 它却" (Em "不知道这一点") ". 一个简单的循环就会导致解释器发散:"
      (CodeB "> ((rec f (λ (x) (f x))) 0)
with-limit: out of time"))
   (P "为了解决这个问题, 我们引入一个" (Em "缓存") " (" :$in
      ") 作为算法的输入, 它把格局 (" $varsigma ") 映射到值与存储的序对 (" (Code "v×σ")
      ") 的集合. 当一个格局第二次被到达时, 我们不再重新对表达式求值并进入无限循环, 而是从"
      :$in "中查找结果, 它起着神谕的作用. 重要的是缓存要以一种" (Em "有进展的")
      "方式使用: 只有在先取得了一些进展的前提下, 把" :$in
      "当作神谕使用才是安全的. "
      "{译注: 原文此处写作" (Code "in") ", 应为" :$in ".}")
   (P "求值的结果随后被存入一个输出缓存 (" :$out "), 同样依照一个余归纳的论证, "
      "在求值结束后它比输入缓存 (" :$in ") " (Q "定义得更多") ". 一个把神谕" :$in
      "变换为一个定义得更多的输出神谕" :$out
      " {译注: 原文此处误作" (Code "$racket[out]") ", 是Scribble源码的残留.} "
      "的求值器的最小不动点" :$+
      ", 于是就是程序的一个可靠的近似, 因为它过近似了未取不动点的求值器的所有有限展开.")
   (P (Ref "fig-7") "展示了这个余归纳的缓存算法, 以及单子变换器栈" :monad-cache@
      ", 后者有两个新的成分: 用于输入缓存" :$in "的" :ReaderT ", 以及用于输出缓存" :$out "的"
      :StateT+ ". 我们在输出缓存中使用" :StateT+ "而不是" :WriterT
      "单子变换器, 这样它可以同时用来追踪见过的状态的集合. " :StateT+ "中的" (Code "+")
      "表示多个非确定性分支的缓存会被自动合并, 产生一个结果的集合和" (Em "单个")
      "缓存, 而不是一个结果的集合各自配上单独的缓存.")
   ((Figure #:id "fig-7")
    "余归纳的缓存算法"
    (Comp "monad-cache@" "(define-monad
  (ReaderT (FailT (StateT (NondetT (ReaderT (StateT+ ID)))))))")
    (Comp "ev-cache@" "(define (((ev-cache ev₀) ev) e)
  (do ρ ← ask-env
      σ ← get-store
      ς ≔ (list e ρ σ)
      $out ← get-cache-out
      (if (∈ ς $out)
          (for/monad+ ([v×σ ($out ς)])
            (do (put-store (cdr v×σ))
                (return (car v×σ))))
          (do $in ← ask-cache-in
              v×σ₀ ≔ (if (∈ ς $in) ($in ς) ∅)
              (put-cache-out ($out ς v×σ₀))
              v ← ((ev₀ ev) e)
              σ′ ← get-store
              v×σ′ ≔ (cons v σ′)
              (update-cache-out
               (λ ($out) ($out ς (set-add ($out ς) v×σ′))))
              (return v)))))"))
   (P "在这个算法中, 当一个格局" $varsigma "首次被遇到时, 我们在输出缓存中放入一个条目, 把"
      $varsigma "映射到" (Code "($in ς)") ", 这就是" (Q "神谕")
      "给出的结果. 此外, 每当我们完成对一个格局" $varsigma "求值的结果" (Code "v×σ′")
      "的计算时, 我们就在输出缓存中放入一个条目, 把" $varsigma "映射到" (Code "v×σ′")
      ". 最后, 每当我们到达一个在输出缓存中已有映射的格局" $varsigma
      "时, 我们就立即使用它, 用" :for/monad+ "迭代器" :return "其中的每个结果. 因此, 对"
      :$out "的每次" (Q "缓存命中") "都处于两种可能的状态之一: 1) 我们已经见过这个格局, "
      "而结果是神谕给出的结果, 正如所期望的那样; 或者 2) 我们已经计算出了 (相对于神谕) "
      (Q "改进了的") "结果, 无需重新计算它.")
   (P "为了计算求值器" :ev-cache "的最小不动点" :$+
      ", 我们从空映射 (缓存的底元素) 开始进行标准的Kleene不动点迭代, 如" (Ref "fig-8") "所示.")
   ((Figure #:id "fig-8")
    "在缓存中寻找不动点"
    (Comp "fix-cache@" "(define ((fix-cache eval) e)
  (do ρ ← ask-env  σ ← get-store
      ς ≔ (list e ρ σ)
      $⁺ ← (mlfp (λ ($) (do (put-cache-out ∅)
                            (put-store σ)
                            (local-cache-in $ (eval e))
                            get-cache-out)))
      (for/monad+ ([v×σ ($⁺ ς)])
        (do (put-store (cdr v×σ))
            (return (car v×σ))))))
(define (mlfp f)
  (let loop ([x ∅])
    (do x′ ← (f x)
        (if (equal? x′ x) (return x) (loop x′)))))"))
   (P "这个算法从初始的环境和存储出发, 在给定的程序" :e "上迭代带缓存的求值器" :eval
      ". 单子式的最小不动点寻找器" :mlfp "用一个空缓存和改进了的神谕" :$ "对程序求值. 带缓存的"
      :eval "在求值时填充缓存, 当格局在先前的迭代中已知时会包含来自神谕的结果, "
      "并返回缓存, 用作下一次迭代中改进了的神谕. 找到神谕的最小不动点之后, "
      "初始格局" $varsigma "的最终值和存储被取出并返回.")
   (P "最小不动点的终止性由求值器的单调性 (它总是返回一个" (Q "改进了的")
      "神谕) 以及缓存的有限的域来保证, 缓存把抽象格局映射到值与存储的序对, 而它们全都是有限的.")
   (P "这些部件就位之后, 我们构造出一个完整的解释器:"
      (CodeB "(define (eval e) (mrun ((fix-cache (fix (ev-cache ev))) e)))"))
   (P "当与" :delta^ "和" :alloc^ "链接时, 这个抽象解释器是可靠且可计算的, 如下面的例子所示:"
      (CodeB "> ((rec f (λ (x) (f x)))
   0)
'()
> ((rec f (λ (n) (if0 n 1 (* n (f (- n 1))))))
   5)
'(N)
> ((rec f (λ (x) (if0 x 0 (if0 (f (- x 1)) 2 3))))
   (+ 1 0))
'(2 0 3)"))
   (H3 "形式化的可靠性与终止性")
   (P "在这篇珍珠中, 我们关注的是代码及其直觉, 而不是严格地确立我们的抽象解释器通常的那些形式性质, "
      "但这只是一个表述上的问题: 这个解释器确实被证明是可靠且可计算的. "
      "我们在本文附带的补充材料中形式化了这个余归纳的缓存算法, 在那里我们既证明了它总是终止, "
      "也证明了它计算出具体求值的一个可靠的过近似. 这里我们简要概括一下我们的元理论方法.")
   (P "在形式化这个缓存算法的可靠性时, 我们把一个标准的大步求值语义扩展为一个" (Em "大步可达性")
      "语义, 它刻画了在单个表达式的求值与其最终结果之间见到的所有中间格局. 这两个概念"
      -- (Em "求值") ", 它把表达式与完全求值的结果联系起来, 以及" (Em "可达性")
      ", 它刻画中间的格局状态" -- "在整个形式化中始终保持区分.")
   (P "在为具体求值规定了求值和可达性之后, 我们发展了一个" (Em "收集")
      "语义, 它为任何抽象解释器给出精确的规约, 以及一个" (Em "抽象")
      "语义, 它部分地规定了一个相对于收集语义可靠的, 过近似的算法.")
   (P "最后一步是为" (Em "抽象求值关系")
      "计算一个神谕, 它把单个格局映射到它们求值所得的值的抽象. 为了构造这个缓存, 我们"
      (Em "相互地") "计算求值关系和可达性关系二者的最小不动点: 根据被求值的东西, "
      "发现新的可达的东西; 再根据可达的东西, 发现新的求值结果. "
      "本章中发展的缓存算法是求解这个相互不动点的一个稍微更高效的策略, "
      "它对可达性关系进行深度的探索 (直到两次见到同一个格局为止), 而不是只应用单条推理规则.")
   (H2. "Reynolds式的下推" #:id "pushdown")
   (P "通过把基本值和闭包的有限抽象与保证终止的基于缓存的不动点算法结合起来, "
      "我们得到了一个会终止的抽象解释器. 但我们得到的是哪一种抽象解释呢? "
      "我们遵循了AAM的基本配方, 只是改编到组合式求值器而非抽象机上. 然而, "
      "我们确实设法跳过了AAM方法的关键步骤之一: 我们从未在存储中分配延续. "
      (Em "事实上, 根本就没有延续!"))
   (P "语义的传统抽象机表述会把对象层次的栈显式地建模为一个归纳定义的数据结构. "
      "因为栈可以任意大, 它们必须像基本值和闭包那样被有限化, 而且和闭包一样, "
      "AAM的诀窍是让它们经由存储来传递, 而存储本身必须变成有限的. 但在定义性解释器方法中 (也就是本文的故事中), "
      "栈的模型是隐式的, 简单地继承自元语言.")
   (P "但值得注意的地方在于: 由于栈继承自元语言, 抽象解释器继承了元语言的"
      (Q "调用-返回匹配") ", 也就是说, 在控制栈的分析中没有精度损失. "
      "在显式建模栈的高阶流分析表述中, 这一性质通常需要付出相当大的努力和工程才能得到. "
      "所谓的高阶" (Q "下推") "分析已经是多篇论文和两篇博士论文的主题 (Earl 2014; Earl等 2010; "
      "Earl等 2012; Gilray等 2016; Johnson等 2014; Johnson和Van Horn 2014; Van Horn和Might 2012; "
      "Vardoulakis 2012; Vardoulakis和Shivers 2011). 然而当以定义性解释器的风格表述时, "
      "下推性质不需要任何机制, 简单地继承自元语言.")
   (P "Reynolds在他著名的论文" (I "Definitional Interpreters for Higher-order Programming Languages")
      " (Reynolds 1972) 中首先观察到, 当一个编程语言的语义被表示为一个定义性解释器时, "
      "被定义语言可以继承作为定义语言的元语言的语义性质. 我们现在已经表明, 这一观察也可以推广到"
      (Em "抽象") "解释, 即推广到下推性质这一重要情形.")
   (P "在本文的余下部分, 我们探索对迄今为止所建立的基本的下推抽象解释器的一些自然的扩展和变体.")
   (H2. "加宽存储" #:id "widening")
   (P "在本章中, 我们展示如何重新得到众所周知的存储加宽技术, 并借此展示我们能多么轻松地构造已有的抽象设计选择.")
   (P "我们迄今构造的抽象解释器使用每个程序状态一个存储的抽象, 它是精确的, 但代价高得令人望而却步. "
      "对抗这一代价的一种常见技术是使用一个全局的" (Q "加宽的")
      "存储 (Might 2007a; Shivers 1991), 它过近似了当前设置中的每个单独的存储. "
      "在单子设置中, 这一改变只需重排单子栈就能轻松做到, 这一技术归功于Darais等 (2015). "
      "之前我们用的是" :monad-cache@ ", 现在我们改为交换存储的" :StateT "和" :NondetT "的顺序:"
      (CodeB "(ReaderT (FailT (NondetT (StateT+ (ReaderT (StateT+ ID))))))"))
   ((Figure #:id "fig-9")
    "精确原语的另一种抽象"
    (Comp "precise-δ@" "(define (δ o n₀ n₁)
  (match* (o n₀ n₁)
    [('+ (? num?) (? num?)) (return (+ n₀ n₁))]
    [('+ _        _)        (return 'N)] ...))
(define (zero? v)
  (match v
    ['N (mplus (return #t) (return #f))]
    [_  (return (= 0 v))]))")
    (Comp "store-crush@" "(define (find a)
  (do σ ← get-store
      (for/monad+ ([v (σ a)])
        (return v))))
(define (crush v vs)
  (if (closure? v)
      (set-add vs v)
      (set-add (set-filter closure? vs) 'N)))
(define (ext a v)
  (update-store (λ (σ) (if (∈ a σ)
                           (σ a (crush v (σ a)))
                           (σ a (set v))))))"))
   (P "这样我们就得到抽象解释器的一个存储加宽的变体. 因为存储的" :StateT
      "出现在非确定性之下, 它会被自动加宽. 我们写作" :StateT+ "以表示这个状态单元支持这样的加宽.")
   (H2. "另一种抽象" #:id "alternative")
   (P "在本章中, 我们展示通过替换组件来试验不同的抽象策略是多么容易. "
      "特别地, 我们考察原语运算和存储并的另一种抽象, 它得到的抽象"
      -- "据我们所知" -- "尚未在文献中被探索过. 这个例子展示了用我们的方法快速构建新抽象的原型的潜力.")
   (P (Ref "fig-9") "定义了两个新组件: " :precise-delta@ "和" :store-crush@
      ". 第一个是原语运算的另一种解释, 它是" (Em "保持精度的") ". 与" :delta^@
      "不同, 它并不引入抽象, 而只是传播抽象. 当两个具体的数相加时, 结果会是一个具体的数, "
      "但如果任一个数是抽象的, 那么结果就是抽象的.")
   (P "原语运算的这种解释本身显然没有施加一个有限的抽象, 因为具体的数的状态空间是无穷的. 因此, 如果"
      :precise-delta@ "与存储的" :store-nd@ "实现链接, 就不能保证终止.")
   (P :store-crush@ "的运算被设计为与" :precise-delta@
      "配合使用, 它在把多个具体值并入存储时进行" (Em "加宽")
      ". 这个抽象提供了很高的精度; 例如, 常量算术表达式以完全的精度计算:"
      (CodeB "> (* (+ 3 4) 9)
'(63)"))
   (P "即使是线性的绑定和算术也保持精度:"
      (CodeB "> ((λ (x) (* x x)) 5)
'(25)"))
   (P "只有当绑定结构的近似与基本值接触时, 我们才看到精度的损失:"
      (CodeB "> (let ((f (λ (x) x)))
    (* (f 5) (f 5)))
'(N)"))
   (P :precise-delta@ "和" :store-crush@ "的这个组合使大多数程序能够终止, 但仍不是全部. 在下面的例子中, "
      :id "最终被应用于一个加宽了的参数" :N ", 这使得条件式的两个分支都可达. 函数在基本情形返回"
      :0 ", 它被传播到递归调用, 并与" :1 "相加, 得到具体的答案" :1 ". 这导致了一个循环: 当应用于"
      :1 ", " :2 ", " :3 "等时, 中间的和返回" :2 ", " :3 ", " (Code "4") ", 如此等等."
      (CodeB "> ((rec id (λ (n) (if0 n 0 (+ 1 (id (- n 1))))))
   3)
with-limit: out of time"))
   (P "为了确保所有程序都终止, 我们假定对原语运算的所有引用都是" $eta
      "展开的, 这样在原语应用处也会发生存储分配, 从而确保在重复的绑定处进行加宽. 事实上, 当使用"
      :precise-delta@ ", " :store-crush@ "和" $eta
      "展开的原语时, 所有程序都会终止, 这意味着我们得到了一个可计算的, 精度独一无二的抽象解释器.")
   (P "在这里我们看到了可扩展的, 定义性的抽象解释器方法的长处之一. 增加的精度与加宽的组合被相当自然地编码了出来. "
      "相比之下, 很难想象这样的组合如何能表述为 (比如说) 一个基于约束的流分析.")
   (H2. "符号执行" #:id "symbolic")
   (P "在本章中, 我们再进行一个" -- "这次更复杂的" -- "例子, 它展示如何实例化我们的定义性抽象解释器, "
      "以得到一个进行可靠程序验证的符号执行引擎. 这用来展示这一方法的适用范围, "
      "它能涵盖通常被认为相当不同的分析形式.")
   (P "首先, 我们描述实现一个符号执行器 (King 1976) 的单子栈和元函数, "
      "然后我们展示前面几章讨论的抽象如何能被用来强制终止, 从而把传统的符号执行变成一个路径敏感的验证引擎.")
   (P "为了支持符号执行, 语言的句法被扩展为包括符号数:"
      (CTable
       (GRow (&in $e (it "exp")) "::=" (Code "&hellip; | (sym " (I "x") ")") "[符号数]")
       (GRow (&in $epsilon (it "pexp")) "::=" (: $e $\| $neg $e) "[路径表达式]")
       (GRow (&in $phi (it "pcon")) "::=" (app $P:script (it "pexp")) "[路径条件]")))
   (P (Ref "fig-10") " {译注: 原文此处写作Figure 11, 应为笔误.} "
      "展示了把现有的解释器变成一个符号执行器所需的unit. 像" :/
      "这样的原语现在也接受符号值作为输入并返回符号值. 按照惯例, "
      "符号执行使用一个路径条件来累积在每个分支处所作的假设, "
      "这使得能够消除可证明不可行的路径, 并构造测试用例. 我们把路径条件" $phi
      "表示为符号值或其否定的集合. 如果" :e "在" $phi "中, 就假定" :e "求值为" :0 "; 如果"
      (Code "¬ e") "在" $phi "中, 就假定" :e "求值为非" :0
      ". 这个集合是单子变换器栈中由" :StateT "提供的另一个状态成分. 单子运算" :get-path-cond
      "和" :refine "引用和更新路径条件. 元函数" :zero?
      "的工作方式与其具体对应物类似, 但还会利用路径条件来证明某些符号数一定是" :0 "或非" :0
      ". 在不确定的情况下, " :zero? "会返回两个答案, 而不是用所作的假设来精化路径条件.")
   ((Figure #:id "fig-10")
    "符号执行变体"
    (Comp "symbolic-monad@" "(define-monad (ReaderT (FailT (StateT (StateT (NondetT ID))))))")
    (Comp "ev-symbolic@" "(define (((ev-symbolic ev₀) ev) e)
  (match e
    [(sym x) (return x)]
    [_       ((ev₀ ev) e)]))")
    (Comp "δ-symbolic@" "(define (δ o n₀ n₁)
  (match* (o n₀ n₁)
    [('/ n₀ n₁) (do z? ← (zero? n₁)
                    (cond [z? fail]
                          [(and (num? n₀) (num? n₁)) (return (/ n₀ n₁))]
                          [else (return `(/ ,n₀ ,n₁))]))] ...))
(define (zero? v)
  (do φ ← get-path-cond
      (match v
        [(? num? n)             (return (= 0 n))]
        [v #:when (∈ v φ)       (return #t)]
        [v #:when (∈ `(¬ ,v) φ) (return #f)]
        [v (mplus (do (refine v)       (return #t))
                  (do (refine `(¬ ,v)) (return #f)))])))"))
   ((Figure #:id "fig-11")
    "带抽象数的符号执行"
    (Comp "δ^-symbolic@" "(define (δ o n₀ n₁)
  (match* (o n₀ n₁)
    [('/ n₀ n₁) (do z? ← (zero? n₁)
                    (cond [z? fail]
                          [(member 'N (list n₀ n₁)) (return 'N)]
                          ...))]
    ...))
(define (zero? v)
  (do φ ← get-path-cond
      (match v ['N (mplus (return #t) (return #f))] ...)))"))
   (P "在下面的例子中, 符号执行器识别出结果" :3 "和除以" :0 "的错误是不可行的:"
      (CodeB "> (if0 'x (if0 'x 2 3) (/ 5 'x))
(set
 (cons 2 (set 'x))
 (cons '(/ 5 x) (set '(¬ x))))"))
   (P "一个规模更大的符号执行器可以通过调用SMT求解器来实现" :zero?
      ", 以对算术进行更有趣的推理, 或者用符号函数和归咎语义扩展语言, 以进行可靠的高阶符号执行, "
      "这本质上就是重新创造Nguyễn等人的工作 (Nguyễn等 2014; Nguyễn和Van Horn 2015; "
      "Tobin-Hochstadt和Van Horn 2012) 的一个下推变体.")
   (P "传统的符号执行器旨在发现bug, 并不提供终止性保证. 然而, 如果我们把前面几章 ("
      (Ref "base-values") "和" (Ref "caching")
      ") 的有限抽象和缓存应用于这个符号执行器, 我们就把它变成了一个可靠的, 路径敏感的验证引擎.")
   (P "有一个小麻烦: 对符号值的运算在状态空间中引入了一个新的无界性来源, 因为符号值的空间不是有限的. "
      "确保终止的一个简单策略是, 当一个符号值与一个不同的数共享一个地址时, 把它加宽为抽象数"
      :N ", 这与" (Ref "alternative") "中保持精度的抽象类似. " (Ref "fig-11") "展示了在有"
      :N "时对" $delta "和" :zero? "的扩展. 对" :N
      "和符号值的不同处理说明了抽象值不是符号值: 前者代表多个值的集合, 而后者代表单个未知的值. 对抽象数"
      :N "的测试不会加强路径条件; 累积任何关于" :N "的假设都是不可靠的.")
   (H2. "垃圾回收" #:id "gc")
   (P "作为我们这一系列例子的收尾, 我们展示如何把垃圾回收纳入我们的定义性抽象解释器.")
   (P "这个例子和存储加宽一样, 是对一个众所周知的技术的重新创造: 抽象垃圾回收 (Might和Shivers 2006b) "
      "模仿了垃圾回收的具体解释器中回收不可达的堆地址的过程. 在具体的情形中, "
      "垃圾回收大体上可以被视为一个不影响计算结果的实现细节 (撇开内存消耗这样的实际问题不谈), "
      "而在抽象语义中, 它可以显著提高分析结果的精度. 这是因为在抽象语义中, 存储位置是并的媒介, "
      "从而也是不精确性的媒介. 如果一个地址可以被回收, 就避免了在没有垃圾回收时本会遇到的后来的一次并.")
   (P "在有限状态机模型中, 抽象垃圾回收相当直接, 并紧密地遵循具体的表述 (Might和Shivers 2006b; "
      "Van Horn和Might 2010). 然而, 同时纳入下推控制流和抽象垃圾回收被证明相当复杂, "
      "并需要新的技术 (Earl等 2012; Johnson等 2014). 对于下推机器模型 (它们本质上使用的是作为下推自动机的抽象模型), "
      "关键的困难在于, 垃圾回收通常的做法是爬过调用栈来计算可达地址的根集 (Morrisett等 1995). "
      "然而, 遍历栈并不是下推自动机所能表达的. 定义性解释器方法与一个不把栈具体化以供遍历的元语言 (Racket) "
      "相结合, 在一定程度上加剧了这一困难! 尽管如此, 正如我们将要展示的, 这一挑战可以被克服, "
      "从而得到一个下推的, 带垃圾回收的抽象解释器. 这样做表明定义性抽象解释器方法也能扩展到处理所谓的"
      (Em "内省") "下推分析, 它们需要对栈有某种程度的内省 (Earl等 2012; Johnson等 2014).")
   ((Figure #:id "fig-12")
    "带根地址集合的单子实例"
    (Comp "monad-pdcfa-gc@" "(define-monad
  (ReaderT (ReaderT (FailT (StateT (NondetT (ReaderT (StateT+ ID))))))))")
    (Comp "mrun-pdcfa-gc@" "(define (mrun m)
  (run-StateT+ ∅ (run-ReaderT ∅     ; out-$₀, in-$₀
  (run-StateT  ∅ (run-ReaderT ∅     ; σ₀, ρ₀
  (run-ReaderT (set) m))))))        ; ψ₀"))
   (P "解决抽象垃圾回收问题归结为回答下面这个问题: 当调用栈由元语言隐式定义时, "
      "我们如何追踪在调用栈上活跃的根地址? 答案相当简单: 我们用一个根地址的集合来扩展单子. "
      "在对复合表达式求值时, 我们为上下文计算适当的根集. 本质上, 我们只把调用上下文的地址显式化, "
      "而其余部分仍像以前一样依靠元语言隐式地处理.")
   (P (Ref "fig-12") "定义了适当的单子实例. 唯一的变化是增加了一个读取器成分, "
      "它将被用来建模上下文当前的根集. 使用这个增加的成分需要改变缓存和不动点的计算, "
      "也就是说, 我们必须把根集作为格局的一部分. 与" (Ref "caching") "的" :ev-cache@
      "组件相比, 我们对开头几行作一个简单的调整, 把根集与格局的其余部分一起缓存:"
      (CodeB "(define (((ev-cache ev₀) ev) e)
  (do ρ ← ask-env  σ ← get-store  ψ ← ask-roots
      ς ≔ (list e ρ σ ψ)
      ...))"))
   (P "对于" :fix-cache@ "也是类似的:"
      (CodeB "(define ((fix-cache eval) e)
  (do ρ ← ask-env  σ ← get-store  ψ ← ask-roots
      ς ≔ (list e ρ σ ψ)
      ...))"))
   (P "现在我们可以写一个回收垃圾的" :ev-collect@
      "组件: 它询问上下文中当前的根, 把一个表达式求值为一个值, 然后在回收了所有从上下文和值的根不可达的地址之后更新存储:"
      (CodeB "(define (((ev-collect ev0) ev) e)
  (do ψ ← ask-roots
      v ← ((ev0 ev) e)
      (update-store (gc (set-union ψ (roots-v v))))
      (return v)))"))
   (P "这里, " :gc "和" :roots-v "是 (省略了的) 辅助函数, 分别进行垃圾回收和计算一个值中的根地址的集合.")
   ((Figure #:id "fig-13")
    "地址的收集与传播"
    (Comp "ev-roots@" "(define (((ev-roots ev₀) ev) e)
  (match e
    [(if0 e₀ e₁ e₂) (do ρ  ← ask-env
                        ψ′ ≔ (set-union (roots e₁ ρ) (roots e₂ ρ))
                        v  ← (extra-roots ψ′ (ev e₀))
                        b  ← (truish? v)
                        (ev (if b e₁ e₂)))]
    [(op2 o e₀ e₁)  (do ρ  ← ask-env
                        v₀ ← (extra-roots (roots e₁ ρ) (ev e₀))
                        v₁ ← (extra-roots (roots-v v₀) (ev e₁))
                        (δ o v₀ v₁))]
    [(app e₀ e₁)    (do ρ  ← ask-env
                        v₀ ← (extra-roots (roots e₁ ρ) (ev e₀))
                        v₁ ← (extra-roots (roots-v v₀) (ev e₁))
                        (cons (lam x e₂) ρ′) ≔ v₀
                        a  ← (alloc x)
                        (ext a v₁)
                        (local-env (ρ′ x a) (ev e₂)))]
    [_ ((ev₀ ev) e)]))"))
   (P "剩下的只是定义一个把根集从复合表达式适当地传播到其组成部分的组件. " (Ref "fig-13") "给出了"
      :ev-roots@ "组件, 它所做的正是这件事. 最后, 用下面的代码把各个部件缝合在一起, "
      "就得到一个下推的, 带垃圾回收的定义性抽象解释器:"
      (CodeB "(define (eval e)
  (mrun ((fix-cache (fix (ev-cache (ev-collect (ev-roots ev))))) e)))"))
   (P "为了观察垃圾回收带来的额外精度, 考虑下面这个例子, 它用" (Ref "pushdown")
      "的 (不带垃圾回收的) 下推抽象解释器运行:"
      (CodeB "> (let ((f (λ (x) x)))
    (f 1)
    (f 2))
'(1 2)"))
   (P "这个例子把" :f "绑定到一个恒等函数, 并把" :f "应用于两个参数" :1 "和" :2 ". 由于在" :x "第二次绑定到"
      :2 "时, 它第一次绑定到" :1 "的绑定仍在存储中, 结果被取了并. 这导致" :f "的第二次应用产生"
      (Em "既有") :1 "又有" :2 ". 如果改用带垃圾回收的变体, 在对" :f "的两次调用之间会有一次回收, "
      "它发生在" :x "的第一次绑定之后, 第二次绑定之前. 在这一时刻, " :x "是不可达的, 并被回收. 当"
      :f "再次被应用时, " :x "被绑定在一个新鲜的位置上, 其值" (Em "只有") :2
      ", 而总的结果反映了这个更精确的事实:"
      (CodeB "> (let ((f (λ (x) x)))
    (f 1)
    (f 2))
'(2)"))
   (H2. "相关工作" #:id "related")
   (P "这项工作借鉴并重新表述了高阶语言抽象解释文献 (Midtgaard 2012) 中的许多想法. "
      "特别地, 它紧密地遵循了从小步机器导出抽象解释器的抽象化抽象机方法 (Van Horn和Might 2010, 2012). "
      "这里的关键区别在于, 我们是在单子式定义性解释器而非抽象机的场景中运作. "
      "在转向这个新场景时, 我们发展了一种新的缓存机制和不动点算法, 但除此之外遵循了同样的配方. "
      "值得注意的是, 在定义性解释器的场景中, 分析的下推性质简单地继承自元语言, "
      "而不需要对抽象解释器进行显式的插桩.")
   (P "高阶语言的组合式定义的抽象解释函数最早由Jones和Nielson (1995) 探索, "
      "他们引入了把高阶对象语言直接解释为元语言中的项以进行抽象解释的技术. "
      "尽管他们的工作为这一想法奠定了基础, 但它没有考虑域中的不动点的抽象, "
      "因此尽管他们的抽象解释器是可靠的, 它们一般来说并不可计算. "
      "他们提出了一个朴素的解决办法, 把句法不动点的解释截断到某个有限的深度, "
      "但这个办法并不一般, 也没有考虑到具体域中底元素的非句法出现 (" (Em "例如")
      "经由Y组合子). 我们的工作用一个不动点缓存算法为具体的指称不动点发展了这样一种抽象, "
      "从而为任意的定义性解释器得到一般的, 可计算的抽象.")
   (P "也许最密切相关的工作是Friedman和Medhekar (2003) 的一份未发表的研究生水平的教程, "
      "它给出了一个" (Q "抽象化了的")
      "解释器, 该解释器在 (抽象) 语义域的解释上参数化, 并以开放递归风格写成, "
      "然后用一个非标准的, 带缓存的不动点算子闭合, 以确保终止. 这个解释器与" (Ref "interpreter")
      "的定义性解释器非常相似, 而带缓存的不动点算子与" (Ref "caching")
      "中的类似. 不同的是, 他们的解释器没有以单子风格写成以获得可扩展性, "
      "并且使用可变状态来建模缓存并在抽象解释期间传递更新. 后者使得对算法的推理变得困难. "
      "这些讲义没有给出可靠性或终止性的论证, 尽管两者都是隐含的. 值得注意的是, "
      "这个解释器似乎不包含对闭包的抽象, 而是依靠缓存, 在每当见到一个先前遇到过的闭包时防止不终止. "
      "不幸的是, 这一策略看来是不可靠的" -- "涉及Church数码风格迭代的计算会产生"
      (Q $bottom) ", 但具体运行时并不发散. 尽管如此, 这份教程在精神上与本文的工作非常接近.")
   (P "用单子和单子变换器来做出可扩展的 (具体) 解释器是一个众所周知的想法 (Liang等 1995; Moggi 1989; "
      "Steele 1994), 我们把它扩展到组合式抽象解释器上. 在抽象解释器的基于机器的表述中使用单子和单子变换器, "
      "此前已分别由Sergey等 (2013) 和Darais等 (2015) 探索过, 这启发了我们自己对这些想法的采用. "
      "Darais还表明了某些单子变换器同时也是" (Em "Galois变换器")
      ", 即它们复合起来形成能传递Galois连接的单子. 这一想法也许能为以这里所展示的风格为抽象解释器同时得到组合式的代码"
      (Em "和证明") "铺平道路.")
   (P "我们的抽象解释器中用来确保终止的缓存机制与Johnson和Van Horn (2014) 所用的类似. "
      "他们在一个基于机器的解释器中使用局部和元记忆化表, 以确保一个下推抽象解释器终止. "
      "这个机制又让人想起Glück (2013) 在双向非确定性下推自动机的解释器中对记忆化的使用.")
   (P "缓存递归的非确定性函数是函数式逻辑编程社区中以" (Q "制表")
      "为题深入研究过的问题 (Bol和Degerstedt 1993; Chen和Warren 1996; Swift和Warren 2012; "
      "Tamaki和Sato 1986), 并已被有效地应用于程序验证和分析 (Dawson等 1996; Janssens和Sagonas 1998). "
      "与这些系统不同, 我们的方法使用带缓存的非确定性的一个浅嵌入, 它可以应用于通用的函数式语言. "
      "自Hinze的" (I "Deriving Backtracking Monad Transformers")
      "以来, 能浅嵌入带缓存的非确定性的单子变换器一直受到关注 (Fischer等 2011; Hinze 2000; "
      "Kiselyov等 2005), 而近来的工作 (Ploeg和Kiselyov 2014; Vandenbroucke等 2016) "
      "指出了可以应用于我们相对朴素的迭代策略的潜在优化和特化.")
   (P "Vardoulakis最先为高阶流分析发展了下推抽象的想法 (Vardoulakis和Shivers 2011), "
      "他用一个CPS模型形式化了CFA2, 这在精神上类似于基于机器的模型. 然而, 在他的博士论文 (Vardoulakis 2012) 中, "
      "他勾勒了一个名为" (Q "Big CFA2")
      "的替代表述, 这是一个用于进行下推分析的大步操作语义, 在精神上与这里给出的方法颇为相似. "
      "一个关键的区别在于, Big CFA2固定了基本值和闭包的一种特定的粗糙抽象" -- "例如, "
      "条件式的两个分支总是都被求值. 因此, 它只使用抽象求值函数的单次迭代, 避免了对"
      (Ref "caching") "中基于缓存的不动点的需要. 我们相信Big CFA2如其所述是可靠的, "
      "但如果底层的抽象被收紧, 它就可能需要一个像我们所发展的那样更复杂的不动点寻找算法.")
   (P "我们对下推抽象解释器的表述计算出的抽象, 与下推流分析的许多已有变体类似 (Earl等 2010; Earl等 2012; "
      "Gilray等 2016; Johnson等 2014; Johnson和Van Horn 2014; Van Horn和Might 2012; Vardoulakis 2012; "
      "Vardoulakis和Shivers 2011).")
   (P "符号执行与抽象解释的混合在精神上类似于Might的" (Em "逻辑流分析")
      " (Might 2007b), 只不过是在下推的场景中, 并且具有更强的否定概念; 总的来说, "
      "我们的表述更接近于符号执行的传统表述 (King 1976). 我们的符号执行方法只处理符号值的一阶情形, "
      "这很常见. 然而, Nguyễn关于高阶符号执行的工作 (Nguyễn和Van Horn 2015) 展示了如何扩展到行为性的符号值. "
      "原则上, 通过把Nguyễn的方法改编到组合式求值器的表述中, 应该可以在我们的方法中处理这一情形, "
      "但这还有待完成.")
   (P "既然我们已经有了以抽象机为基础和以单子式解释器为基础来表述的抽象解释器, "
      "一个明显的问题是, 我们能否得到它们之间的一种对应, 类似于它们的具体对应物之间的函数式对应 (Ager等 2005). "
      "未来工作的一个有趣的方向是, 尝试应用去函数化, CPS和重聚焦这些常用的工具, "
      "看看我们能否相互导出这些抽象的语义制品.")
   (H2. "结论" #:id "conclusions")
   (P "我们已经表明, AAM方法论可以改编到以单子风格写成的定义性解释器上. 这样做涵盖了各种各样的语义, "
      "比如通常的具体语义, 收集语义以及各种抽象解释. 除了重新创造文献中已有的技术 (比如存储加宽和抽象垃圾回收) 之外, "
      "我们还能设计新的抽象, 并涵盖像符号执行这样迥然不同的程序分析形式. "
      "此外, 我们的方法使得这些技术能以新的方式组合起来.")
   (P "令我们惊讶的是, 我们得到的定义性抽象解释器实现了一种形式的下推控制流抽象, "
      "其中调用和返回在抽象语义中总是正确匹配的. 忠实于Reynolds的定义性风格, "
      "这个求值器不涉及任何显式的机制来达到这一性质; 它简单地继承自元语言.")
   (P "我们相信, 抽象解释的这种表述为高阶程序的静态分析与验证的可复用组件提供了一个有前途的新基础. "
      "此外, 我们相信定义性抽象解释器方法是看待一个老话题的一个富有成果的新视角. "
      "我们不禁想知道: 还有什么别的东西可以有益地从抽象解释器的元语言中继承?")
   (H2 "致谢")
   (P "这项工作的种子是在东北大学编程研究实验室 (Northeastern University Programming Research Laboratory) 时种下的, "
      "这些想法从PRL内部热烈的讨论中获益良多. 特别地, 我们感谢Sam Tobin-Hochstadt和Dionna Glaze的几次富有成果的交谈. "
      "我们还感谢马里兰大学编程语言实验室的人们在最近帮助发展这些想法. 最后, 我们感谢ICFP 2016和2017的匿名审稿人的建设性反馈. "
      "我们特别感谢ICFP 2017的审稿人B, 他(她)向我们指出了Friedman和Medhekar (2003) 的教程"
      (I "Using an Abstracted Interpreter to Understand Abstract Interpretation")
      ", 这是本工作的一个(我们先前并不知道的)先驱, 它预见了我们用以开放递归写成的解释器来解释抽象解释的做法. "
      "这项工作部分地得到了NSF资助#1618756和#1518765的支持.")
   (H2 "参考文献")
   (Ul
    (Li "Mads S. Ager, Olivier Danvy, and Jan Midtgaard. A functional correspondence between monadic evaluators "
        "and abstract machines for languages with computational effects. Theoretical Computer Science, 2005.")
    (Li "Roland N Bol and Lars Degerstedt. Tabulated Resolution for Well Founded Semantics. In Proc. ILPS, 1993.")
    (Li "Weidong Chen and David S Warren. Tabled evaluation with delaying for general logic programs. "
        "Journal of the ACM (JACM) 43(1), pp. 20&ndash;74, 1996.")
    (Li "David Darais, Matthew Might, and David Van Horn. Galois Transformers and Modular Abstract Interpreters: "
        "Reusable Metatheory for Program Analysis. In Proc. Proceedings of the 2015 ACM SIGPLAN International "
        "Conference on Object-Oriented Programming, Systems, Languages, and Applications, 2015.")
    (Li "Steven Dawson, C. R. Ramakrishnan, and David S. Warren. Practical Program Analysis Using General Purpose "
        "Logic Programming Systems&mdash;a Case Study. In Proc. Proceedings of the ACM SIGPLAN 1996 Conference "
        "on Programming Language Design and Implementation, 1996.")
    (Li "Christopher Earl. Introspective Pushdown Analysis and Nebo. PhD dissertation, University of Utah, 2014.")
    (Li "Christopher Earl, Matthew Might, and David Van Horn. Pushdown control-flow analysis of higher-order "
        "programs. In Proc. Workshop on Scheme and Functional Programming, 2010.")
    (Li "Christopher Earl, Ilya Sergey, Matthew Might, and David Van Horn. Introspective pushdown analysis of "
        "higher-order programs. In Proc. Proceedings of the 17th ACM SIGPLAN International Conference on "
        "Functional Programming, 2012.")
    (Li "Sebastian Fischer, Oleg Kiselyov, and Chung-chieh Shan. Purely functional lazy nondeterministic "
        "programming. Journal of Functional Programming 21(4-5), pp. 413&ndash;465, 2011.")
    (Li "Matthew Flatt and Matthias Felleisen. Units: Cool Modules for HOT Languages. In Proc. Proceedings of the "
        "ACM SIGPLAN 1998 Conference on Programming Language Design and Implementation, 1998.")
    (Li "Matthew Flatt and PLT. Reference: Racket. PLT Inc., 2010.")
    (Li "Daniel P. Friedman and Anurag Medhekar. Tutorial: Using an Abstracted Interpreter to Understand Abstract "
        "Interpretation, Course notes for CSCI B621, Indiana University. 2003.")
    (Li "Thomas Gilray, Steven Lyde, Michael D. Adams, Matthew Might, and David Van Horn. Pushdown Control-flow "
        "Analysis for Free. In Proc. Proceedings of the 43rd Annual ACM SIGPLAN-SIGACT Symposium on "
        "Principles of Programming Languages, 2016.")
    (Li "Robert Glück. Simulation of Two-Way Pushdown Automata Revisited. In Proc. Semantics, Abstract "
        "Interpretation, and Reasoning about Programs: Essays Dedicated to David A. Schmidt on the Occasion of his "
        "Sixtieth Birthday, Manhattan, Kansas, USA, 19-20th September 2013, 2013.")
    (Li "Ralf Hinze. Deriving Backtracking Monad Transformers. In Proc. Proceedings of the Fifth ACM SIGPLAN "
        "International Conference on Functional Programming, 2000.")
    (Li "Suresh Jagannathan, Peter Thiemann, Stephen Weeks, and Andrew Wright. Single and loving it: must-alias "
        "analysis for higher-order languages. In Proc. POPL '98: Proceedings of the 25th ACM SIGPLAN-SIGACT "
        "Symposium on Principles of Programming Languages, 1998.")
    (Li "Suresh Jagannathan and Stephen Weeks. A unified treatment of flow analysis in higher-order languages. In "
        "Proc. POPL '95: Proceedings of the 22nd ACM SIGPLAN-SIGACT Symposium on Principles of Programming "
        "Languages, 1995.")
    (Li "Gerda Janssens and Konstantinos F Sagonas. On the Use of Tabling for Abstract Interpretation: An "
        "Experiment with Abstract Equation Systems. In Proc. TAPD, 1998.")
    (Li "Mauro Javier Jaskelioff. Lifting of operations in modular monadic semantics. PhD dissertation, "
        "University of Nottingham, 2009.")
    (Li "J. Ian Johnson, Ilya Sergey, Christopher Earl, Matthew Might, and David Van Horn. Pushdown flow analysis "
        "with abstract garbage collection. Journal of Functional Programming, 2014.")
    (Li "J. Ian Johnson and David Van Horn. Abstracting Abstract Control. In Proc. Proceedings of the 10th ACM "
        "Symposium on Dynamic Languages, 2014.")
    (Li "Neil D. Jones and Flemming Nielson. Abstract Interpretation: A Semantics-based Tool for Program "
        "Analysis. In Proc. Handbook of Logic in Computer Science (Vol. 4), 1995.")
    (Li "James C. King. Symbolic Execution and Program Testing. Commun. ACM, 1976.")
    (Li "Oleg Kiselyov. Typed tagless final interpreters. In Proc. Generic and Indexed Programming, 2012.")
    (Li "Oleg Kiselyov, Chung-chieh Shan, Daniel P. Friedman, and Amr Sabry. Backtracking, Interleaving, and "
        "Terminating Monad Transformers: (Functional Pearl). In Proc. Proceedings of the Tenth ACM SIGPLAN "
        "International Conference on Functional Programming, 2005.")
    (Li "Sheng Liang, Paul Hudak, and Mark Jones. Monad Transformers and Modular Interpreters. In Proc. "
        "Proceedings of the 22nd ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages, 1995.")
    (Li "Jan Midtgaard. Control-flow Analysis of Functional Programs. ACM Comput. Surv., 2012.")
    (Li "Jan Midtgaard and Thomas Jensen. A Calculational Approach to Control-Flow Analysis by Abstract "
        "Interpretation. In Proc. Static Analysis Symposium, 2008.")
    (Li "Jan Midtgaard and Thomas P. Jensen. Control-flow Analysis of Function Calls and Returns by Abstract "
        "Interpretation. In Proc. ICFP '09: Proceedings of the 14th ACM SIGPLAN International Conference on "
        "Functional Programming, 2009.")
    (Li "Matthew Might. Environment analysis of higher-order languages. PhD dissertation, Georgia Institute of "
        "Technology, 2007a.")
    (Li "Matthew Might. Logic-flow Analysis of Higher-order Programs. In Proc. Proceedings of the 34th Annual "
        "ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages, 2007b.")
    (Li "Matthew Might and Olin Shivers. Environment analysis via &Delta;-CFA. In Proc. POPL '06: Conference "
        "record of the 33rd ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages, 2006a.")
    (Li "Matthew Might and Olin Shivers. Improving Flow Analyses via &Gamma;CFA: Abstract Garbage Collection and "
        "Counting. In Proc. ICFP'06, 2006b.")
    (Li "Matthew Might and David Van Horn. A Family of Abstract Interpretations for Static Analysis of Concurrent "
        "Higher-Order Programs. In Proc. Static Analysis, 2011.")
    (Li "Eugenio Moggi. An Abstract View of Programming Languages. Edinburgh University, 1989.")
    (Li "Greg Morrisett, Matthias Felleisen, and Robert Harper. Abstract Models of Memory Management. In Proc. "
        "Proceedings of the Seventh International Conference on Functional Programming Languages and Computer "
        "Architecture, 1995.")
    (Li "Phúc C. Nguyễn, Sam Tobin-Hochstadt, and David Van Horn. Soft Contract Verification. In Proc. "
        "Proceedings of the 19th ACM SIGPLAN International Conference on Functional Programming, 2014.")
    (Li "Phúc C. Nguyễn and David Van Horn. Relatively Complete Counterexamples for Higher-order Programs. In "
        "Proc. Proceedings of the 36th ACM SIGPLAN Conference on Programming Language Design and "
        "Implementation, 2015.")
    (Li "Flemming Nielson, Hanne R. Nielson, and Chris Hankin. Principles of Program Analysis. 1999.")
    (Li "Atze van der Ploeg and Oleg Kiselyov. Reflection without remorse: revealing a hidden sequence to speed "
        "up monadic reflection. In Proc. Proceedings of the 2014 ACM SIGPLAN Symposium on Haskell, 2014.")
    (Li "John C. Reynolds. Definitional interpreters for higher-order programming languages. In Proc. ACM '72: "
        "Proceedings of the ACM Annual Conference, 1972.")
    (Li "Ilya Sergey, Dominique Devriese, Matthew Might, Jan Midtgaard, David Darais, Dave Clarke, and Frank "
        "Piessens. Monadic Abstract Interpreters. In Proc. Proceedings of the 34th ACM SIGPLAN Conference on "
        "Programming Language Design and Implementation, 2013.")
    (Li "Olin Shivers. Control-flow analysis of higher-order languages. PhD dissertation, Carnegie Mellon "
        "University, 1991.")
    (Li "Guy L. Steele Jr. Building Interpreters by Composing Monads. In Proc. Proceedings of the 21st ACM "
        "SIGPLAN-SIGACT Symposium on Principles of Programming Languages, 1994.")
    (Li "Terrance Swift and David S Warren. XSB: Extending Prolog with tabled logic programming. Theory and "
        "Practice of Logic Programming 12(1-2), pp. 157&ndash;187, 2012.")
    (Li "Hisao Tamaki and Taisuke Sato. OLD resolution with tabulation. In Proc. International Conference on "
        "Logic Programming, 1986.")
    (Li "Sam Tobin-Hochstadt, Vincent St-Amour, Ryan Culpepper, Matthew Flatt, and Matthias Felleisen. Languages "
        "As Libraries. In Proc. Proceedings of the 32nd ACM SIGPLAN Conference on Programming Language Design "
        "and Implementation, 2011.")
    (Li "Sam Tobin-Hochstadt and David Van Horn. Higher-order symbolic execution via contracts. In Proc. "
        "Proceedings of the ACM International Conference on Object Oriented Programming Systems Languages and "
        "Applications, 2012.")
    (Li "David Van Horn and Matthew Might. Abstracting Abstract Machines. In Proc. Proceedings of the 15th ACM "
        "SIGPLAN International Conference on Functional Programming, 2010.")
    (Li "David Van Horn and Matthew Might. Systematic abstraction of abstract machines. Journal of Functional "
        "Programming, 2012.")
    (Li "Alexander Vandenbroucke, Tom Schrijvers, and Frank Piessens. Fixing non-determinism. In Proc. IFL 2015: "
        "Symposium on the implementation and application of functional programming languages Proceedings, 2016.")
    (Li "Dimitrios Vardoulakis. CFA2: Pushdown Flow Analysis for Higher-Order Languages. PhD dissertation, "
        "Northeastern University, 2012.")
    (Li "Dimitrios Vardoulakis and Olin Shivers. CFA2: a Context-Free Approach to Control-Flow Analysis. "
        "Logical Methods in Computer Science, 2011.")
    (Li "Andrew K. Wright and Suresh Jagannathan. Polymorphic splitting: an effective polyvariant flow analysis. "
        "ACM Trans. Program. Lang. Syst., 1998."))
   )))
