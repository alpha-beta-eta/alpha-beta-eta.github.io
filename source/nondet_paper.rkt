#lang racket
(provide thunk:nondet_paper.html)
(require SMathML)
(define-syntax-rule (define-code* (id str) ...)
  (begin
    (define id (Code str))
    ...))
(define-code*
  (:NDet "NDet")
  (:NDetL "NDetL")
  (:NDetO "NDetO")
  (:NDetComm "NDetComm")
  (:NDetLComm "NDetLComm")
  (:NDetAbsND "NDetAbsND")
  (:NDetLCode "NDetLCode")
  (:Perm "Perm")
  (:NAT "NAT")
  (:Nat "Nat")
  (:S "S")
  (:int "int")
  (:int_t "int_t")
  (:ilist_t "ilist_t")
  (:ndet_deg "ndet_deg")
  (:nil "nil")
  (:cons "cons")
  (:list "list")
  (:recur "recur")
  (:recur1 "recur1")
  (:fail "fail")
  (:choice "|||")
  (:foldr "foldr")
  (:insert "insert")
  (:perm "perm")
  (:run "run")
  (:concatmap "concatmap")
  (:rId "rId")
  (:once "once")
  (:head "head")
  (:sort "sort")
  (:merge "merge")
  (:join "join")
  (:det "det")
  (:top "top")
  (:inf "inf")
  (:AInt "AInt")
  (:dyn "dyn")
  (:K "K")
  (:U "U")
  (:lift "lift")
  (:Lifts "Lifts")
  (:bind "bind")
  (:return "return")
  (:seq "seq")
  (:delimcc "delimcc")
  (:putp "putp")
  (:big "big")
  (:bigO "bigO")
  (:tail "tail")
  (:plus "plus")
  (:i "i")
  (:p "p")
  (:l "l")
  (:m "m")
  (:x "x")
  (:lst "lst"))
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
(define (Url url) (Href url url))
(define (Cites . x*)
  (define (link n) (Href (format "#ref~a" n) (number->string n)))
  (define (item x)
    (if (pair? x)
        (list (link (car x)) ", " (cadr x))
        (list (link x))))
  (apply Span
         (append (list "[")
                 (apply append (add-between (map item x*) (list ", ")))
                 (list "]"))))
(define (Bib . bib*)
  (apply Ol
         (for/list ((bib (in-list bib*))
                    (i (in-naturals 1)))
           (keyword-apply Li '(#:attr*) `(((id ,(format "ref~a" i)))) bib))))
(define-Entry*
  (Figure "图" "figure"))
(define split1 (&split 1))
(define (Tab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define (Ind k . x*)
  (apply : (Mspace #:attr* `((width ,(format "~aem" k)))) x*))
(define (Sf s) (Mi s #:attr* '((mathvariant "sans-serif"))))
(define (Kw s) (Mi s #:attr* '((mathvariant "bold"))))
(define $recur (Sf "recur"))
(define $nil (Sf "nil"))
(define $cons (Sf "cons"))
(define $fail (Sf "fail"))
(define $insert (Sf "insert"))
(define $inserted (Sf "inserted"))
(define $merge (Sf "merge"))
(define $det (Sf "det"))
(define $AInt (Sf "AInt"))
(define $h:sf (Sf "h"))
(define $t:sf (Sf "t"))
(define $c:sf (Sf "c"))
(define $n:sf (Sf "n"))
(define $d:sf (Sf "d"))
(define $d1 (Sf "d1"))
(define $d2 (Sf "d2"))
(define $fun (Kw "fun"))
(define $choice (Mo "|||"))
(define-infix*
  (&choice $choice))
(define $semi (Mo ";"))
(define-infix*
  (&semi $semi))
(define $Sqcup (Mo "&bigsqcup;"))
(define-bigop*
  (Sqcup $Sqcup))
(define (Ap f . x*) (apply split1 f x*))
(define $unit (: $lp0 $rp0))
(define (Fun . x*)
  (define-values (arg* body) (split-at-right x* 1))
  (apply split1 $fun (append arg* (cons $-> body))))
(define (Nl x) (OverBar x))
(define (Lit . x*)
  (OverBar (bra0 (cond ((null? x*) $)
                       ((null? (cdr x*)) (car x*))
                       (else (apply &semi x*))))))
(define (Cmt s)
  (: $equiv (Mtext (string-append "&nbsp;(* " s " *)")
                   #:attr* '((mathvariant "italic")))))
(define $type (Mi "type" #:attr* '((mathvariant "italic"))))
(define $nat (Mi "nat"))
(define $zero (Mi "zero"))
(define $succ (Mi "succ"))
(define $plus (Mi "plus"))
(define (thunk:nondet_paper.html)
  (parameterize ([local-entry? #f]
                 [separate-class? #t])
  (TnTmPrelude
   #:title "没有单子的效应: 非确定性"
   #:css "styles.css"
   (H1. "没有单子的效应: 非确定性" -- "回到元语言")
   (P "Oleg Kiselyov (日本东北大学). 原文标题为"
      (Q "Effects Without Monads: Non-determinism -- Back to the Meta Language")
      ", 发表于ML Family / OCaml Users and Developers workshops 2017 "
      "(EPTCS 294, 2019, 第15&ndash;40页).")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("effect / effectful" "效应 / 带效应的")
     ("monad / monadic" "单子 / 单子式的")
     ("non-determinism / deterministic" "非确定性 / 确定性的")
     ("committed choice" "承诺选择")
     ("don't care non-determinism" "不在乎非确定性")
     ("degree of non-determinism" "非确定性程度")
     ("Meta Language / metalanguage" "元语言")
     ("tagless-final" "tagless-final (不译)")
     ("factoring" "分解")
     ("first-order / higher-order" "一阶 / 高阶")
     ("macro / preprocessor" "宏 / 预处理器")
     ("embedding / embedded DSL" "嵌入 / 嵌入式DSL")
     ("signature" "签名")
     ("functor (OCaml)" "函子")
     ("first-class module" "第一级模块")
     ("modular implicits" "模块隐式参数")
     ("semantic domain" "语义域")
     ("compositionally" "组合式地")
     ("recursor" "递归子")
     ("(algebraic) identity" "(代数)恒等式")
     ("algebraic specification" "代数规约")
     ("sort (of a signature) / carrier" "种类 / 载体")
     ("thunk" "thunk (不译)")
     ("list of successes" "成功列表")
     ("slow sort" "慢排序")
     ("guard" "守卫")
     ("abstract interpretation" "抽象解释")
     ("join semi-lattice / least upper bound" "并半格 / 最小上界")
     ("over-approximation / sound" "过近似 / 可靠的")
     ("code generation / code value" "代码生成 / 代码值")
     ("bracket / escape / splice" "括号 / 逃逸 / 拼接")
     ("antiquotation" "反引用")
     ("lift / liftable" "提升 / 可提升的")
     ("binding-time analysis / annotation" "绑定时间分析 / 注解")
     ("applicative functor / arrow" "应用函子 / 箭头")
     ("purity / desugar" "纯粹性 / 去糖")
     ("parameterized programming" "参数化编程")
     ("lax modality" "松弛模态")
     ("position paper" "立场论文"))
    'align "center")
   (H2 "摘要")
   (P "我们反思带有复杂效应的编程, 回顾一种被不公正地遗忘了的单子式编程的替代方案, "
      "并检验它在现代函数式语言中实际上能运作得多好.")
   (P "我们采纳并论证这样一种立场: 把一个带效应的程序分解为一个一阶的带效应的DSL, "
      "外加一个丰富的高阶" (Q "宏") "系统. 并非所有程序都能这样分解. "
      "尽管这种方法不是通用的, 它确实容许有趣的程序. "
      "这个带效应的DSL同样相当针对具体问题, 缺乏通用的单子式复合, 甚至没有函数. "
      "好的一面是, 它优雅地表达了问题, 易于实现和推理, "
      "并且适合于诸如代码生成 (编译) 和抽象解释这样的非标准解释. "
      "一个专门化的DSL很可能会被频繁地扩展; tagless-final风格的DSL嵌入的经验表明, "
      "DSL的演化可以做到毫不痛苦, 并最大限度地重用代码.")
   (P "我们用一个简单但有代表性的例子来阐明这一论点, 它涉及一种相当复杂的效应"
      -- "非确定性, 包括承诺选择. 出乎意料的是, 原来我们可以在一门类ML语言中编写有趣的非确定性程序, "
      "就像在函数式逻辑语言Curry中一样自然而优雅" -- "而且不仅能运行它们, "
      "还能对它们进行静态分析, 优化和编译. 元语言的丰富性确实弥补了带效应的DSL的简单性.")
   (P "关键想法可以追溯到ML的起源: ML是Edinburgh LCF定理证明器的元语言 (Meta Language). "
      "我们现在用ML构建的不是定理, 而是(DSL)程序.")
   (H2. "引言" #:id "introduction")
   (P "如何应对编写程序的复杂性? 如何组织计算? 几十年来人们提出了许多方法论: "
      "过程, 结构化编程, OOP, AOP, 代数规约和模块, 高阶函数, 惰性"
      -- "以及近来的单子及其许多推广. 尽管单子并不是组织(带效应的)计算的唯一方式, "
      "但从各方面来看, 它们都受到了不成比例的关注 (只需快速Google搜索一下). "
      "在ML中, 单子已经被或多 " (Cites 38) " 或少 " (Cites 7)
      " 形式地引入, 并且是广泛使用的OCaml库Lwt {原注: " (Url "http://ocsigen.org/lwt/")
      "} 和Async {原注: " (Url "https://github.com/janestreet/async") "} 的基础.")
   (P "这篇立场论文旨在引起人们对一种非单子式替代方案的注意: "
      "我们不把(带效应的)程序组织成单子" -- "或者应用函子, 箭头等等"
      -- "而是把编程当作一种(微型)语言设计来对待. "
      "我们确定对于手头的问题而言, 哪些数据结构和(带效应的)操作似乎是不可或缺的"
      -- "然后设计一门恰好只有这些领域特定特性的朴素语言. "
      "我们把这门简陋的DSL嵌入到OCaml中, 依靠OCaml丰富的抽象和程序复合设施 "
      "(模块, 对象, 高阶函数), 以及它的语法分析和类型检查.")
   (P "我们在" (Ref "points-to-argue") "中陈述我们论证的要点. 我们要赶紧说明, "
      "关键的洞见相当古老 " (Cites 41) ", 与代数规约颇为相似 (见Wirsing的全面综述 "
      (Cites 43) "). 事实上, 这正是最初的ML背后的洞见, "
      "当时ML是Edinburgh LCF定理证明器的脚本语言 " (Cites 14)
      -- "只不过应用于程序而不是定理. 尚不清楚的是, 一个带效应的DSL可以简单到什么程度而仍然有用. "
      "它有多方便, 尤其是与单子式编码相比? 放弃第一级函数和单子的一般性有多可行, "
      "又可能带来什么好处? 我们报告一个为探索这些问题而进行的实验.")
   (P "本文沿袭Hughes " (Cites 20) ", Hudak " (Cites 18) "和Goguen " (Cites 13) "的风格"
      -- "或者对于有数学倾向的人来说, Pólya " (Cites 32) "的风格"
      -- "通过例子来论证. 正如那些论证一样, 确实很难把握其局限和适用性, 也很难将其形式化. "
      "一般而言, 解决问题是一种需要学习的技能, 而不是一个需要实现的算法; 它本质上是非形式的. "
      "即便在数学中, 如何证明定理也是一门艺术和一种判断; "
      "人们获得它, 不是靠遵循严格的描述, 而是靠阅读已有的证明并做练习. "
      "这就是我们在本文中采用的形式.")
   (H3. "动机" #:id "motivation")
   (P "本文是十年来使用tagless-final风格的DSL嵌入 " (Cites 24)
      " 以及重新发现 {原注: " (Url "http://okmij.org/ftp/Computation/having-effect.html")
      "} 并打磨可扩展效应 (" (Cites 26 25) ") 的经验的结果. "
      "然而, 促成本文的是Christoph Höger于2017年3月在Caml-list上发布的如下消息: "
      "{原注: Christoph Höger: Transforming side-effects to a monad. 于2017年3月23日 "
      "(星期四) 20:56:16 +0100发布到" (Code "caml-list@inria.fr") ".}")
   (Blockquote
    (P "假设有一个简单的OCaml程序, 它带有两个可能引起副作用的原语:"
       (CodeB "let counter = ref 0
let incr x = counter := !counter + x ; !counter
let put n = counter := n; !counter
put (5 + let f x = incr x in f 3)"))
    (P "这个例子可以用计数器单子 (使用" (Code "ppx_monadic") "语法) 变换为一个纯的程序:"
       (CodeB "do_;
  i &lt;-- let f x = incr x in f 3 ;
  p &lt;-- put (5 + i)
  return p"))
    (P "对于适当定义的bind和return, 两个程序的行为是等价的. "
       "我的问题是: 怎样才能把前一种程序自动地翻译成后一种?"))
   (P "这条消息让我对其作者的目标和动机感到困惑. "
      "很难想象他之所以偏爱单子式程序, 是因为它那冗长的记法, 充斥着像"
      :i "和" :p "这样无关紧要的名字. 作者追求的是纯粹性吗? "
      "那是一种海市蜃楼, 我们将在" (Ref "objections") "中揭穿它. "
      "他是被带效应代码与无效应代码的分离, 以及对效应进行多种解释的可能性 ("
      (Q "覆盖分号") ") 所吸引吗? 这些良好性质并不是单子所独有的. "
      "其他常被遗忘的处理副作用的方式应该更广为人知.")
   (P "第二个提示出现在大约一个月之后, 当时我观察学生们解决一个练习: "
      "计算给定整数列表的所有排列. 读者也许想在自己喜欢的语言中试着做一下. "
      "尽管是个简单的练习, 代码往往相当凌乱, 并且不是" (Em "显然")
      "正确的. 在围绕非确定性构建的函数式逻辑语言Curry " (Cites 15)
      " 中, 计算一个排列优雅得惊人: 仅仅是" (Code "foldr insert []")
      ". 它是对规约的重新陈述: 一个排列就是把源列表的元素逐个移动到初始为空的列表中的某个位置. "
      "代码立刻告诉我们, " $n "个元素的可能排列 (排列的可能选择) 的数目是" (&fact $n)
      ". 从它在1950年代被构想出来开始 " (Cites 33) ", 非确定性就被用来编写清晰的规约"
      -- "然后使它们可执行. 我们能否在一门在设计时没有考虑非确定性, "
      "也不为之提供任何支持的语言中, 同样优雅地写出列表排列的代码? 我们又能把它扩展到多远?")
   (H3. "要论证的观点" #:id "points-to-argue")
   (P "本文的首要目标是报告一个实验, 它旨在探索一种编写带效应程序的特定方法的可行性及其后果. "
      "尽管所有组成部分都早已为人所知 (其中一些由来已久, 以至于几乎被遗忘), "
      "但这种方法对于有趣的问题实际上运作得多好, 只能通过经验来确定.")
   (P "在描述实验及其影响的同时, 我们也提出一个论证: 为什么这种方法首先就值得探索. "
      "论证的要点贯穿全文, 汇总如下:")
   (Ul (Li (B "效应并非与单子成婚") " 本文在ML Family workshop 2017上首次报告之后的讨论, "
              "是众多迹象之一, 表明单子在函数式程序员的心目中具有一种特殊的, 几乎是崇拜的地位. "
              "毫无疑问, 单子在语法上和类型上清楚地划分出带效应的计算, "
              "并提供关于带效应程序的推理原则 (等式定律). "
              "许多人似乎没有意识到的是, 这些好处并不是单子所独有的, "
              "或者说并非所有效应都能用单子表达 {原注: Wadler " (Cites 40)
              " 已经注意到并非所有效应都能表达为单子. 这一事实推动了各种类单子接口 (相对单子 "
              (Cites 2) ", 参数化单子 " (Cites 3) ") 和非类单子接口 (应用函子 " (Cites 27)
              " 和箭头 " (Cites 19) ") 的发展.}, 又或者说单子式编码的灵活性 ("
              (Q "覆盖分号") ") 是有限的. 例如, 代码生成和抽象解释就不适合单子式的框架 (见"
              (Ref "when-monads-will-not-do") ")."
              (P "尽管这一点对某些人来说可能是显然的, 但caml-list (如" (Ref "motivation")
                 "所述), Reddit, Stack Overflow等讨论场所充斥着对单子的误解和非理性的狂热. "
                 "{原注: 这里是一小部分链接: "
                 (Url "https://stackoverflow.com/questions/44965/what-is-a-monad") " "
                 (Url "https://news.ycombinator.com/item?id=16422452") " "
                 (Url "https://news.ycombinator.com/item?id=17645277") " "
                 (Url "https://news.ycombinator.com/item?id=16419877")
                 "} 指出单子的恰当位置和局限的论证值得反复重申."))
          (Li (B "分离而非结合高阶与效应") " 本文探索的是一种较不常见的方法, "
              "用来编写可重用的, 适当抽象的带效应程序. "
              "我们不把带效应的操作与模块, 对象, 高阶函数结合起来, 而是把它们分离开. "
              "首先, 我们确定手头问题所需的数据类型和操作, 并定义相应的领域特定语言 (DSL). "
              "这门语言通常是一阶的, 它的操作具有若干领域特定的效应 "
              "(例如引用应用特定的上下文, 通信, 日志等)."
              (P "由于这门DSL有意地不带抽象或语法糖" -- "仅够表达手头的问题, 不管多么笨拙"
                 -- "直接用它编程是件苦差事. 这就是为什么我们通过把它嵌入到一门具有函数, 定义, "
                 "模块等丰富抽象的元语言中, 赋予它一个表达力非常强的" (Q "预处理器") ".")
              (P "并非所有问题都能这样分解为一个一阶DSL和一个高阶元语言 "
                 "(例如, 这种分解不支持任意的高阶带效应函数). 因此, 这种分解在实践中运作得多好, "
                 "以及它是否值得关注, 就成了经验问题. 本文描述一个案例研究, "
                 "探索我们能把这种方法推进到多远."))
          (Li (B "一般与特定: 这是一种权衡") " 本文要评估的方法"
              -- "把带效应的程序分解为一个简单的DSL和一个丰富的预处理器"
              -- "不是通用的. 非确定性DSL也不是通用的: "
              "我们只引入手头问题及其相近变体所需要的那些数据类型和操作. "
              "我们认为, 领域特定的, 狭窄的解决方案不应总是被人看轻."
              (P "Hudak " (Cites 18) " 已经为(嵌入式)DSL做出了令人信服的论证. "
                 "本文是另一个案例研究. 我们还在" (Ref "when-monads-will-not-do")
                 "中展示嵌入式DSL的又一个优点: 能够以多种方式对同一DSL代码求值. "
                 "我们不仅可以(缓慢地)解释代码, 还可以进行诸如抽象解释这样的静态分析, "
                 "并生成(更快的)代码.")
              (P "领域特定方法的优点必须与适用性 (领域有多宽, "
                 "它是否让我们做一些有趣或有实际意义的事情) "
                 "和可扩展性 (扩展程序和领域并重用已有代码有多容易) 相权衡. "
                 "这是一种权衡, 本文的案例研究正是要帮助评估它.")
              (P "因此, 我们并不主张领域特定的方法" (Q "更好")
                 ". 然而, 我们确实反对这样一种假定 (从收到的对本文草稿的评论中可见一斑): "
                 "人们总是必须追求一般的解决方案. 过早的一般化和抽象, "
                 "就像过早的优化一样, 并不是美德."))
          (Li (B "先尝试领域特定的方法") " 在决定哪种处理效应的方法适合手头问题时, "
              "我们提倡首先尝试专门化的解决方案 (例如DSL分解). "
              "通常, 它是否行得通很快就会清楚; 如果行不通, 也浪费不了多少精力, "
              "因为这种方法是如此简单."))
   (P "本文的结构如下. " (Ref "nondet-dsl")
      "描述主要的实验: 我们能否在OCaml中像在Curry中一样优雅地写出列表排列. 具体来说, "
      (Ref "dsl-definition") "引入一门有意设计得非常简单, 本质上是一阶的DSL, "
      "它针对的是整数列表上的非确定性计算这一特定领域; " (Ref "list-permutation")
      "用它来表达列表排列. 读者可以自己看看它看起来有多好 (简单, 易懂, 接近Curry). "
      (Ref "smoother-embedding") "描述一种使DSL嵌入天衣无缝的方法. "
      (Ref "implementing") "讨论DSL的几种" (Q "标准") "实现, 而" (Ref "sorting")
      "用承诺选择扩展了DSL及其实现, 并给出另一个经典的Curry例子: 慢排序. "
      "由此可见, 把带效应的计算分解为一个一阶DSL和一个强大的元语言是可行的"
      -- "这是一个在开始时完全不明朗的结果.")
   (P "我们的语言是真正领域特定的: 例如, 它没有自己的抽象机制, "
      "也没有用于编写带效应计算的一般单子接口. 好的一面是, 这门DSL容许有用的非标准实现. "
      (Ref "when-monads-will-not-do") "展示了三种. 特别地, " (Ref "abstract-interpretation")
      "描述了一种抽象解释, 用来静态地估计DSL项的非确定性程度. 代码生成解释"
      -- "也就是DSL编译器" -- "在" (Ref "code-generation") "中给出.")
   (P (Ref "objections") "讨论所提出的分解方法, 回应几种常听到的反对意见. 正如我们在"
      (Ref "history") "中所回顾的, 主要的理论想法都早已各自为人所知, 往往已有几十年之久.")
   (P "我们所有例子的源代码都可以在"
      (Url "http://okmij.org/ftp/tagless-final/nondet/") "获得.")
   (H2. "通过DSL实现非确定性" #:id "nondet-dsl")
   (P "本章引入一门DSL, 它让我们能以与Curry中同样极其优雅的方式, 编写给定整数列表的所有排列:"
      (CodeB "perm = foldr insert []"))
   (P "这个贯穿全文的例子, 尽管相当简单 (因而易于解释和彻底考察), "
      "却提炼了诸如机器学习 " (Cites 36) " 或临床试验的实施 " (Cites 29)
      " 这样大型的实际项目. 这个例子之所以有趣, 还因为它处理的是一种相当复杂的效应"
      -- "非确定性, 它很少得到原生支持. 然而, 我们能够像在专门为非确定性而设计的Curry语言中一样"
      "容易地使用非确定性. 我们手头只有OCaml, 而它看起来也许并不合适, "
      "因为它是传值调用的, 并且没有单子语法糖.")
   (P (Ref "dsl-definition") "定义DSL, " (Ref "list-permutation") "用它写出我们的例子, "
      (Ref "smoother-embedding") "通过克服笨拙的(对某些人来说也是令人反感的)"
      "函子来打磨DSL嵌入. DSL的(标准)实现在" (Ref "implementing") "中讨论"
      -- "三种非标准实现则在" (Ref "when-monads-will-not-do") "中讨论.")
   (H3. "DSL的定义" #:id "dsl-definition")
   (P "我们首先设计一门语言, 其表达力恰好足以用非确定性来解决计算列表排列的问题. "
      "我们用tagless-final风格把这门" (Q "领域特定") "语言 (DSL) 嵌入到OCaml中. "
      "(除了OCaml, 我们也可以使用任何其他ML或类ML语言" -- "或者Scala, Haskell, Rust.) "
      "回想一下, 在tagless-final风格中, 一门DSL是通过规定如何计算其表达式的含义来定义的 "
      (Cites 24) ". 含义由某个抽象类型的OCaml值来表示 (例如下面的类型" :int_t "和"
      :ilist_t ", 它们是整数表达式和整数列表表达式的语义域). "
      "一个复合表达式的含义是通过组合其直接子表达式的含义来计算的, 也就是说, 是组合式地计算的. "
      "因此, 一门语言是通过规定语义域类型以及其句法形式的含义计算来定义的. "
      "这些定义通常被收集到一个签名中, 例如:"
      (CodeB "module type NDet = sig
  type int_t
  val int: int -> int_t

  type ilist_t
  val nil:  ilist_t
  val cons: int_t -> ilist_t -> ilist_t
  val list: int list -> ilist_t

  val recur:      (* recur c n lst: see text for the explanation *)
    (int_t * ilist_t -> (unit -> ilist_t) -> ilist_t) -> ilist_t -> ilist_t ->
    ilist_t

  val fail:  ilist_t
  val (|||): ilist_t -> ilist_t -> ilist_t
end"))
   (P "由于我们将要讨论整数列表, 我们需要整数类型" :int_t ", 以及至少整数字面量. "
      (Code "1") "是一个OCaml整数字面量, 而OCaml表达式" (Code "int 1")
      "表示一个DSL整数字面量. 我们没有定义任何整数上的运算, 因为手头的问题并不需要它们. "
      "它们总是可以在以后添加. 毕竟, 用新的类型和操作扩展语言的便利性正是tagless-final嵌入的长处.")
   (P "我们还需要整数列表, 以及熟悉的构造子" :nil "和" :cons ". " :list
      "操作把一个OCaml列表变为我们DSL中的一个列表: " (Code "list [1;2;3]")
      " (与上面的" (Code "int 1") "例子比较). 尽管每个DSL列表都可以通过" :nil "和"
      :cons "表达, 但DSL字面量列表的特殊记法很方便.")
   (P "我们还需要一种递归地分析/解构列表的方式. 为此, 我们引入递归子" :recur
      ", 它受到Gödel的System T中自然数递归子" $R "的启发 (现代的阐述见Tait " (Cites 39)
      "; Tait称" $R "为一个迭代). 与" $R "类似, 我们的" :recur
      "的含义由以下等式 (或者说代数恒等式) 规定:"
      (MBL "(1)"
           (Tab "right center left"
                (list (Ap $recur $c $n $nil) $equiv $n)
                (list (Ap $recur $c $n (@ (Ap $cons $h $t))) $equiv
                      (Ap $c (tu0 $h $t) (@ (Fun $unit (Ap $recur $c $n $t))))))))
   (P "就像在中学代数里一样, 一个恒等式表明, 由" $equiv "符号连接的两个项应被视为"
      (Q "相同") "的. 如果一个恒等式包含变量 (例如上面的" $c ", " $n "等"
      -- "用数学字体排版), 那么它应当对所有实例化都成立, 即把变量替换为适当类型的项. "
      "可以打赌, (1) 中可见的thunk " (Fun $unit $..h) "并不存在于Gödel对" $R
      "的表述中. 我们为什么在" :recur "中引入它, 将在下一节中变得清楚.")
   (P "最后, " :NDet "签名定义了非确定性的操作: 失败和二元选择. 具体地说, "
      (Code "l1 ||| l2") "表示在两个列表" (Code "l1") "和" (Code "l2")
      "之间的一个非确定性选择. 为了确保操作" (Code "l1 ||| l2") "和" :fail
      ", 无论它们最终如何实现, 都符合关于非确定性选择和失败的直觉, 我们施加以下恒等式:"
      (MBL "(2)"
           (Tab "right center left"
                (list (Ap $cons $x $fail) $equiv $fail)
                (list (Ap $cons $x (@ (&choice $l_1 $l_2))) $equiv
                      (&choice (Ap $cons $x $l_1) (Ap $cons $x $l_2)))
                (list (Ap $recur $c $n $fail) $equiv $fail)
                (list (Ap $recur $c $n (@ (&choice $l_1 $l_2))) $equiv
                      (&choice (Ap $recur $c $n $l_1) (Ap $recur $c $n $l_2)))
                (list (&choice (@ (&choice $x $y)) $z) $equiv
                      (&choice $x (@ (&choice $y $z)))))))
   (P "任何" :NDet "的实现都应当验证上述恒等式在该实现中成立. "
      "在OCaml中, 我们无法机械地检查这种满足性; 除了在注释中之外, "
      "我们甚至无法把这些恒等式附加到签名上. Wirsing的综述 " (Cites 43)
      " 列举了许多确实会验证等式规约之满足性的系统.")
   (P "细心的读者可能会觉得有些不对劲: " :NDet " DSL看起来一点也不像一门函数式语言. "
      "它没有函数类型 (只有整数和整数列表), 因此也没有构造甚至应用函数的操作. "
      :NDet (Em "不是") "一个lambda演算. 这样一门平凡的语言能有多大用处? "
      "另一方面, 从其第一个参数的类型来看, " :recur "难道不是一个高阶函数吗? "
      "请暂且按捺住你的疑惑.")
   ((Exercise #:id "ex-1")
    "当人们听到递归地解构一个列表时, 很可能会首先想到" :foldr
    ". 然而出于某种原因, 我们引入了相对冷僻的" :recur
    ". 你能猜一猜我们为什么这样做吗? " :recur "与" :foldr "有什么关系?")
   ((Exercise #:id "ex-2")
    "为我们DSL的值和表达式定义不同的类型有意义吗? 这种分离可能带来什么好处?")
   ((Exercise #:id "ex-3")
    "签名" :NDet "不是代数的 (为什么?). 你会如何刻画它?")
   ((Exercise #:id "ex-4")
    "恒等式 (2) 绝不是非确定性的完整等式规约. 还可以向 (2) 中添加哪些关于"
    :fail "和" :choice "的恒等式?")
   (H3. "非确定性地排列列表" #:id "list-permutation")
   (P "无论我们的" :NDet " DSL多么孱弱, 它都足以完成手头的任务. "
      "我们现在用它像在Curry中一样优雅地写出列表排列. 作为参考, 以下是Curry标准库中的排列代码:"
      (CodeB "insert x [] = [x]
insert x (y:ys) = (x:y:ys) ? (y:insert x ys)

perm = foldr insert []"))
   (P "为了在" :NDet " DSL中实现这段代码, 我们首先处理非确定性的列表插入: "
      (Code "insert x lst") "要把元素" :x "插入到" :lst "中的" (Em "某处")
      ", 并返回扩展后的列表. 也就是说, 它把" :x "插入到" :lst "的前端, 或者"
      :lst "的第一个元素之后, 或者" :lst "的第二个元素之后, 等等. "
      "这个算法可以归纳地表述, 因而可以归纳地实现: " (Code "insert x lst") "要么把"
      :x "插入到" :lst "的前端, 要么插入到" :lst "之内, 即其尾部的某处. "
      "计算列表排列现在就完成了. 以下是用" :NDet
      " DSL写成的完整代码, 其中还包括一个简单的测试. {原注: 随附的代码包含多得多的(回归)测试.}"
      (CodeB "module Perm(S:NDet) = struct
  open S

  (* val foldr: (int_t -> ilist_t -> ilist_t) -> ilist_t -> ilist_t -> ilist_t *)
  let foldr c = recur (fun (h,_) r -> c h (r ()))

  let insert x =
   recur (fun (h,t) inserted -> cons x (cons h t) ||| cons h (inserted ()))
         (cons x nil)

  let perm = foldr insert nil
  let test1 = perm (list [1;2;3])
end"))
   (P "诸如" :recur ", " :cons ", " :nil "等DSL原语都定义在签名" :NDet "的实现" :S
      "中. 这段代码不依赖于任何特定的实现, 因此实现被抽象为一个参数" :S
      ". 所以, DSL代码通常表示为一个OCaml函子, 以DSL的实现为参数 (还有更好看的表示, 请等到"
      (Ref "smoother-embedding") "). 由于" :NDet "只提供了" :recur "而没有" :foldr
      ", 我们首先得实现后者 (预期推断出的类型写在注释中). 实现是直接的. " :insert
      "同样是直接的, 它与Curry代码如出一辙 (只需记住, 非确定性选择运算符在Curry中写作"
      (Code "?") ", 在我们的代码中写作" :choice "). 代码保持这样一个不变式: 表示"
      :insert "递归调用的" (Code "inserted ()") "是一个表达式, 它返回恰好在某处插入了一个"
      :x "的列表. 同样的不变式对Curry代码也成立.")
   (P "尽管我们的代码看起来像Curry代码, 而且极其简单, 但它有些古怪之处. 我们说过" :NDet
      "没有函数: 没有函数类型, 没有办法创建或应用函数. 那么" :insert "是什么? " :foldr
      "难道不是一个高阶函数吗? 它们是函数" -- "但它们是" (Em "元语言") "中的函数, 而不是"
      :NDet "中的函数. 我们使用OCaml的高阶设施来构造一阶的DSL表达式. "
      "OCaml真正充当了DSL的预处理器; 因此" :insert "是一个" (Q "宏")
      ". 于是, 我们的代码是一个平凡的非确定性DSL与一个表达力非常强的高阶" (Q "宏")
      "系统的结合. {原注: 我想起一个老笑话: "
      (Q "C的强大威力大多来自于拥有一个强大的预处理器. 这个预处理器叫作程序员.")
      " " (Cites 30) ".} 此外, DSL求值与" (Q "宏展开")
      "像协程一样运行. 这并非闻所未闻: 毕竟, 协程最初就是作为Cobol编译器各阶段之间的通信机制而被发明的 "
      (Cites 9) ". 基于lambda演算的" (Q "元语言") "与嵌入的" (Q "带效应")
      "语言之间的协程交替, 正是Reynolds的Idealized Algol " (Cites 34)
      " 和Moggi的计算演算 " (Cites 28) " 的精髓所在.")
   (P "为了更好地感受" (Q "宏展开") ", 同时也为了对DSL建立信心, 值得做一个简单的练习: "
      "确定应当与" (Code "perm (list [1;2;3])") "相等的DSL项. "
      "下面我们完成练习的一部分, 推导出" (Code "insert (int 1) (list [2;3])")
      "的恒等式. 为了可读性, 我们把像" (Code "int 1") "这样的DSL项写作" (Nl $1)
      ", 把像" (Code "cons (int 2) (cons (int 3) nil)") "这样的DSL列表字面量写作"
      (Lit $2 $3) "."
      (let* ((ins (&choice (Ap $cons (Nl $1) (@ (Ap $cons $h:sf $t:sf)))
                           (Ap $cons $h:sf (@ (Ap $inserted $unit)))))
             (F (@ (Fun (tu0 $h:sf $t:sf) $inserted ins)))
             (Fd (@ (Fun (tu0 $h:sf $t:sf) $inserted $..h))))
        (MB (Tab "left"
                 (list (Ap $insert (Nl $1) (Lit $2 $3)))
                 (list (Cmt "inlining definitions: &quot;macro-expansion&quot;"))
                 (list (Ap $recur F (Lit $1) (Lit $2 $3)))
                 (list (Cmt "identities (1)"))
                 (list (Ap F (tu0 (Nl $2) (Lit $3))))
                 (list (Ind 2 (@ (Fun $unit (Ap $recur Fd (Lit $1) (Lit $3))))))
                 (list (Cmt "substitution of values"))
                 (list (&choice (Ap $cons (Nl $1) (@ (Ap $cons (Nl $2) (Lit $3))))
                                (Ap $cons (Nl $2) (@ (Ap $recur Fd (Lit $1) (Lit $3))))))
                 (list (Cmt "convention for the literal lists"))
                 (list (&choice (Lit $1 $2 $3)
                                (Ap $cons (Nl $2) (@ (Ap $recur Fd (Lit $1) (Lit $3))))))
                 (list (Cmt "once again identities (1)"))
                 (list (&choice (Lit $1 $2 $3)
                                (Ap $cons (Nl $2)
                                    (@ (&choice (Ap $cons (Nl $1) (@ (Ap $cons (Nl $3) (Lit))))
                                                (Ap $cons (Nl $3) (@ (Ap $recur Fd (Lit $1) (Lit)))))))))
                 (list (Cmt "and again"))
                 (list (&choice (Lit $1 $2 $3)
                                (Ap $cons (Nl $2) (@ (&choice (Lit $1 $3) (Lit $3 $1))))))
                 (list (Cmt "identities (2)"))
                 (list (&choice (Lit $1 $2 $3)
                                (@ (&choice (Lit $2 $1 $3) (Lit $2 $3 $1)))))))))
   (P "这些恒等式在" :NDet "的任何实现中都应当成立. 因此, 无论实现如何, "
      (Ap $insert (Nl $1) (Lit $2 $3)) "都应当相当于在" (Lit $1 $2 $3) ", "
      (Lit $2 $1 $3) "和" (Lit $2 $3 $1) "之间的选择, 这与我们的直觉完全一致.")
   (P "我们用" $equiv "表示包含恒等式 (1) 和 (2), "
      "并且在把OCaml值代入OCaml lambda项的替换下封闭的最小等价关系. 换言之, "
      $equiv "包含了作为普通OCaml传值调用求值而进行的" (Q "宏展开") ". (1) 中的thunk "
      (Fun $unit (Ap $recur $c $n $t)) "恰恰是为了这种值替换才需要的.")
   ((Exercise #:id "ex-5")
    "完成这个练习, 推导出" (Code "perm (list [1;2;3])") ".")
   (H3. "更顺畅的DSL嵌入" #:id "smoother-embedding")
   (P "人们常常抱怨, 把DSL表达式写成函子很麻烦. 但还有其他方式, 可以把DSL代码融入常规的OCaml之中. "
      "结果看起来颇像Scala中的Lightweight Modular Staging (LMS) " (Cites 35)
      -- "这是一个元编程和DSL嵌入框架, 已被用于" (Q "工业级") "的DSL.")
   (P "作为热身, 让我们取一个特定的DSL实现, 例如将在" (Ref "implementing") "中描述的"
      :NDetL ". 这次我们不用任何函子, 而是把" :perm "写成一个普通的OCaml函数:"
      (CodeB "let perm : int list -> int list list = fun l ->
  let open NDetL in
  let foldr c = recur (fun (h,_) r -> c h (r ())) in
  let insert x =
   recur (fun (h,t) r -> cons x (cons h t) ||| cons h (r ())) (cons x nil)
  in foldr insert nil (list l)"))
   (P "这个" :perm "确实是一个普通的OCaml函数, 可以这样应用: " (Code "perm [1;2;3]") ".")
   (P "现在我们对DSL实现进行抽象. 首先, 我们向" :NDet "添加观察操作, 以便我们可以"
      (Em "泛型地") "从" :perm "计算的结果中提取排列选择的列表. (有人可能会认为, 这样一个"
      :run "操作本应是" :NDet "的一部分. 另一方面, 我们将展示" :NDet
      "的一些非标准解释, 它们的结果不是排列列表, 而是对所生成代码的静态分析.)"
      (CodeB "module type NDetO = sig
  include NDet
  val run : ilist_t -> int list list
end"))
   (P "排列函数将把DSL实现作为(第一级)模块参数接收: {原注: 优先级低的右结合中缀运算符"
      (Code "@@") "就是应用: " (Code "f @@ x + 1") "与" (Code "f (x + 1)")
      "相同, 但避免了括号. 这个运算符相当于Haskell中的" (Code "$") ".}"
      (CodeB "let perm : (module NDetO) -> int list -> int list list = fun (module S:NDetO) l ->
  let open S in
  let foldr c = recur (fun (h,_) r -> c h (r ())) in
  let insert x =
   recur (fun (h,t) r -> cons x (cons h t) ||| cons h (r ())) (cons x nil)
  in run @@ foldr insert nil (list l)"))
   (P "模块隐式参数 " (Cites 42) " 甚至可以省去我们显式传递" :NDet
      "实现的麻烦. DSL变得方便了: DSL原语看起来就像普通的OCaml操作, 但可以通过它们的类型加以区分. "
      "除了第一级模块, 我们也可以使用普通的记录. "
      "因此, 我们的方法很容易应用于其他ML(或类ML)语言.")
   (H2. "实现非确定性" #:id "implementing")
   (P "为了运行" :Perm "代码, 我们需要" :NDet "签名的一个实现. 这样的实现有很多, "
      "即便在本文中也是如此 (见本章末尾的练习, 以及" (Ref "when-monads-will-not-do")
      "). 我们从" (Q "成功列表") "开始, 它是最为人熟悉的非确定性模型, "
      "早在1950年代就已由Rabin和Scott设想出来 " (Cites 33) ". 这个模型也被称为"
      (Q "列表单子") "; 然而正如我们很快就会看到的, 我们的代码并没有在完全一般的意义上使用这个单子. "
      (Ref "when-monads-will-not-do") "中的" :NDet "实现根本无法表达为单子, 原因将在那里解释.")
   (P "在这个列表实现 (称为" :NDetL ") 中, " :ilist_t
      "是一个列表DSL表达式可能产生的所有选择的列表:"
      (CodeB "type int_t = int
type ilist_t = int list list"))
   (P "我们讨论的是OCaml列表, 它们是有限的和" (Q "急切")
      "的. 一般而言, 就性能来说这并不是最好的选择; 然而, 这种实现非常契合我们贯穿全文的例子, "
      "即计算所有可能的排列选择的列表. (我们还将多次遇到这种一般性与专门化之间的相互作用.) "
      "再说一次, 我们只对整数列表上的非确定性计算感兴趣; DSL整数总是确定性的, "
      "因此可以表示为普通的OCaml " :int ". 总而言之, " :NDetL "实现如下:"
      (CodeB "module NDetL = struct
  type int_t = int
  let int x = x

  let concatmap: ('a -> 'b list) -> 'a list -> 'b list =
    fun f l -> List.concat @@ List.map f l

  type ilist_t = int list list
  let nil = [[]]
  let cons: int_t -> ilist_t -> ilist_t =
    fun x -> List.map (fun l -> x::l)
  let list x = [x]

  let rec recur: (int_t * ilist_t -> (unit -> ilist_t) -> ilist_t) -> ilist_t -> ilist_t -> ilist_t =
    fun f z -> concatmap @@ function
      | []   -> z
      | h::t -> f (int h, list t) (fun () -> recur f z (list t))

  let fail: ilist_t = []
  let (|||): ilist_t -> ilist_t -> ilist_t = (@)
end"))
   (P "正如预期的那样, 诸如" :list "和" :nil "这样的字面量列表表达式是确定性的: "
      "恰好有一个值的选择. 另一方面, " :fail "没有选择; " (Code "(|||)")
      "把选择累加起来. 如前所述, 整数表达式在设计上就是确定性的. 尽管我们引入了"
      :concatmap " (列表单子的" (Q "bind") "), 并且同样可以引入" (Q "return")
      ", 但我们并不导出它们. 在代码中, 它们只在特定类型 (即整数列表) 上使用. "
      "正是这一性质让我们以后能够写出" :NDetL "的其他实现, 它们根本不是单子式的.")
   (P "有了" :NDet "的这个" :NDetL "实现, 样例测试" -- (Code "[1;2;3]") "的所有排列"
      -- "这样运行:"
      (CodeB "let module M = Perm(NDetL) in M.test1
⇝ [[1; 2; 3]; [2; 1; 3]; [2; 3; 1]; [1; 3; 2]; [3; 1; 2]; [3; 2; 1]]"))
   ((Exercise #:id "ex-6")
    "检验恒等式 (1) 和 (2) 在这个实现中成立.")
   ((Exercise #:id "ex-7")
    "考虑" :NDet "的其他实现, 用定界延续, " :delimcc "库或者操作系统线程来实现.")
   ((Exercise #:id "ex-8")
    "再添加一个" :NDet "的实现: 例如使用自由单子或更自由单子. "
    "除了深度优先搜索 (列表实现的基础) 之外, 试着实现完全的搜索策略, 例如广度优先搜索或迭代加深.")
   ((Exercise #:id "ex-9")
    "通常, tagless-final的陈述会有类型" (Code "'a repr") ", 它是表示类型为" $alpha
    "的DSL表达式的OCaml值的集合. 我们设法不用" (Code "'a repr") ". 我们失去了什么?")
   ((Exercise #:id "ex-10")
    "引入" (Code "'a repr") "来推广" :NDet "签名, 并实现这门语言.")
   (H2. "进阶的非确定性: 排序" #:id "sorting")
   (P "列表排列的一个直接应用就是排序: 根据定义, 排序就是得到一个有序的排列. "
      "这个定义可以原样写进我们的DSL, 给出排序函数" :sort ". 它被称为" (Q "慢排序")
      -- "函数式逻辑编程的基准测试之一. 尽管它通常并不快, 但它在定义上就是正确的. "
      "实际性能取决于实现, 而且可以相当好 (也就是说, 不需要关于列表长度的指数时间和空间).")
   (P "为了表达排序, 我们还需要两个非确定性原语. 扩展一门以tagless-final风格定义的语言很容易, "
      "只需添加新的定义并重用旧的定义:"
      (CodeB "module type NDetComm = sig
  include NDet
  val rId  : (int list -> bool) -> ilist_t -> ilist_t
  val once : ilist_t -> ilist_t
end"))
   (P "操作" :rId "是逻辑条件的一种形式: 它对一个非确定性表达式施加一个守卫 (谓词约束). "
      "因此它类似于" (Code "List.filter") ". 这个名字的选取是为了与Curry标准库一致. 原语"
      :once " (在Curry中称为" :head ") 表达了所谓的" (Em "不在乎非确定性")
      ": 如果一个表达式有几个潜在的选择, " :once "从中挑选一个.")
   (P "排序字面上就写作" (Q "一个有序的排列") ":"
      (CodeB "module Sort(Nd:NDetComm) = struct
  open Nd
  include Perm(Nd)
  let rec sorted = function
    | []  -> true
    | [_] -> true
    | h1 :: h2 :: t -> h1 >= h2 &amp;&amp; sorted (h2::t)

  let sort l = once @@ rId sorted @@ perm l
  let tests = sort (list [3;1;4;1;5;9;2])
end"))
   ((Exercise #:id "ex-11")
    "有人可能会说, 有序性是" (Q "元理论地") "表达的. 是什么让人这么说?")
   (P "扩展DSL的实现与扩展语言定义一样容易: 我们只需为新的原语添加代码, 而它们确实是原始的:"
      (CodeB "module NDetLComm = struct
  include NDetL
  let rId  = List.filter
  let once = function [] -> [] | h::_ -> [h]
end"))
   (P "我们真的可以排序了: " (Code "let module M = Sort(NDetLComm) in M.tests"))
   ((Exercise #:id "ex-12")
    "在所展示的" :NDet "列表实现中, 慢排序尤其慢. 为什么? 如何加速它?")
   ((Exercise #:id "ex-13")
    "实现Curry例子库" (Url "http://www.informatik.uni-kiel.de/~mh/curry/examples/")
    "中其他经典的非确定性谜题.")
   (H2. "当单子不能胜任时" #:id "when-monads-will-not-do")
   (P "尽管" :NDet " DSL用于非确定性计算, 但它并不像它可能的那样泛型和富有表达力. 例如, "
      :NDet "签名没有定义一般的单子" (Q "bind") "和" (Q "return")
      "操作 (手头的任务不需要它们). " :NDet "的实现, 例如" (Ref "implementing") "中的"
      :NDetL ", 可以支持这些操作, 甚至在内部使用它们" -- "但不把它们提供给DSL程序员. "
      "缺乏一般性有其好处: " :NDet " DSL容许根本不支持" (Q "bind") "和" (Q "return")
      "的实现. 本章给出" :NDet "的三种非单子式解释, 并解释它们为什么有趣, "
      "以及为什么它们落在传统的单子式框架之外.")
   (H3. "更高效的表示" #:id "efficient-representation")
   (P (Ref "dsl-definition") "中的" :NDet "签名展现了极端的专门化: "
      "这门DSL只有整数和整数列表作为数据类型. 然而, 明显缺少一般的列表, 恰恰容许了一种高效的表示. "
      "我们不必使用熟悉的由cons单元构成的链表 (每个单元持有一个列表元素), "
      "而可以把元素组合成紧密排列的块, 例如像Bagwell的VList " (Cites 4)
      " 那样. 一个块可以表示为一个数组, 甚至OCaml的Bigarray. {原注: "
      (Url "https://caml.inria.fr/pub/docs/manual-ocaml/libref/Bigarray.html")
      "} 后者尤其高效, 例如可以避免GC标记. 然而, Bigarray不是多态的: "
      "它们只限于整数和浮点数. 碰巧的是, 我们的整数列表符合这一限制. 随附的代码展示了"
      :NDet "的一个实现, 其中整数列表(目前还非常朴素地)用" :int "型Bigarray块来表示. 现在, "
      :NDet "签名没有定义" :return "和" :bind "反倒成了一个优点, 因为我们本来就无法支持它们: "
      "目前的实现只处理整数列表上的非确定性计算.")
   (P "我们再次看到了一般与特定之间的权衡: "
      "限制表达力 (可操作的数据类型的集合) 可能换来更高效的数据表示.")
   (H3. "抽象解释" #:id "abstract-interpretation")
   (P :NDet " DSL签名容许真正非标准的解释. 本节描述这样一个例子: "
      "我们不实际执行非确定性计算, 而是估计其非确定性选择的数目以及失败的可能性. "
      "这是被称为抽象解释的静态分析的一个例子 " (Cites 10 22)
      ". 我们的例子是现实的: 例如, Kiel Curry编译器就进行类似的确定性分析, 以生成高效的代码 "
      (Cites 5) ".")
   (P "回想一下, tagless-final DSL是通过规定如何组合式地计算其表达式的含义来定义的. "
      (Q "标准") "解释器, 例如" (Ref "implementing") "中的" :NDetL
      ", 把一个非确定性表达式的含义取为可能值的集合 (更准确地说, OCaml列表). "
      "本节要开发的非标准解释器使用一个粗糙的, " (Q "抽象")
      "的语义域, 仅仅近似这个集合. 也就是说, 我们这里的抽象域是表达式的非确定性程度:"
      (CodeB "type ndet_deg = {can_fail: bool; choices: Iint.t}"))
   (P "它记录了失败的可能性, 以及可能值数目的上界: 一个, 两个, 三个, 等等, 或者许多. "
      "(带有" (Q "许多") "的整数的一种实现见" (Ref "fig-1") ".) 度为" (Code "d1")
      "的表达式至少与度为" (Code "d2") "的表达式一样非确定 (记作" (&<= $d2 $d1)
      "), 当且仅当"
      (MB (&conj (&<= (Sf "d2.choices") (Sf "d1.choices"))
                 (&<= (Sf "d2.can_fail") (Sf "d1.can_fail")))))
   ((Figure #:id "fig-1")
    "带有" (Q "许多") " (" :inf ") 的半环/并半格"
    (CodeB "module Iint = struct
  type t = Int of int | Inf        (* integers with infinity *)

  let one  : t = Int 1
  let zero : t = Int 0
  let inf  : t = Inf

  let ( + ) : t -> t -> t = fun x y ->
    match (x,y) with
    | (Int x, Int y) -> Int (x+y)
    | _ -> Inf

  let ( * ) : t -> t -> t = fun x y ->
    match (x,y) with
    | (Int x, Int y) -> Int (x*y)
    | _ -> Inf

  let ( &lt;= ) : t -> t -> bool = fun x y ->  (* partial order *)
    match (x,y) with
    | (_,Inf) -> true
    | (Inf,_) -> false
    | (Int x, Int y) -> x &lt;= y

  let max : t -> t -> t = fun x y ->     (* join of the semilattice *)
    match (x,y) with
    | (Int x, Int y) -> Int (if x > y then x else y)
    | _              -> Inf
end"))
   (P "事实上, 我们的域不仅仅是一个偏序, 而是一个并半格 (这在抽象解释中很常见), "
      "因此我们可以为任意一个表达式的集合计算非确定性程度的最小上界 (二元并见"
      (Ref "fig-2") "中的" :join ").")
   (P "由于非确定性程度是在对表达式求值之前静态估计的, 它是一个近似. 它是一个过近似: "
      "一个估计程度为" (Code "{can_fail=true; choices=Int 5}")
      "的表达式, 实际上可能没有失败就结束了, 只有两个可能的值. "
      "然而, 我们的解释器保证这种过近似是可靠的: "
      "所讨论的表达式可能有少于5个可能的值, 但不会多于5个. 一个具有(最小)度"
      (CodeB "let det = {can_fail=false; choices=Iint.one}")
      "的表达式因此肯定是确定性的. 最大的度 (域的极大元) 是"
      (CodeB "let top = {can_fail=true; choices=Iint.inf}")
      "它是对实际非确定性程度最没有信息量的估计.")
   (P "抽象域的结构比单纯的并半格更多. 如果" (Code "e1")
      "是至多有2个选择的非确定性列表 (表达式), 而" (Code "e2")
      "是至多有3个选择的表达式, 我们希望估计出" (Code "e1 ||| e2")
      "至多有5个选择. 另一方面, 连接列表" (Code "e1") "和" (Code "e2")
      "的结果应当至多有6个选择. 因此我们需要加法运算和乘法运算. 前者只在解释"
      (Code "(|||)") "时使用, 而乘法运算更为常见. 在" (Ref "fig-2") "的代码中它称为"
      :merge "; 顺便一提, " :det "是它的单位元: 对于任意度" (Code "d") ", "
      (&equiv (Ap $merge $det $d:sf) $d:sf) ".")
   (P (Ref "fig-2") "给出了抽象解释器的完整代码, 其中大部分已经解释过了. "
      "与任何其他DSL解释器一样, 抽象解释器也实现了签名" :NDet ". 一个" :ilist_t
      "表达式的含义是它的非确定性程度; " :int_t "表达式总是确定性的, 用一个抽象整数"
      :AInt "表示. 递归子的解释值得说几句. 由于我们的抽象域只跟踪列表表达式的非确定性程度, "
      "而不跟踪列表的长度, 为了近似" (Code "recur c n l") ", 我们所能做的最好的事情就是求出"
      (Code "recur c n") "应用于每一种可能长度的列表时的上界:"
      (MB (Sqcup (&= $i $0) (Ap $recur $c:sf $n:sf (^ (bra0 $AInt) $i)))))
   (P "其中" (^ (bra0 $AInt) $i) "是由抽象整数构成的长度为" $i "的列表. 定义" :recur
      "的递归方程使得在已知" (Ap $recur $c:sf $n:sf (^ (bra0 $AInt) $i)) "时, 很容易计算"
      (Ap $recur $c:sf $n:sf (^ (bra0 $AInt) (&+ $i $1))) ". 剩下的就是不断地取并, 直到结果"
      (Q "稳定") ". 由于我们计算的是非确定性程度的近似, 我们满足于一个上界, 而不一定是最小上界. "
      "因此, 我们可以在若干步之后停止取并的迭代, 如果到那时还没有达到收敛, 就返回" :top
      ". 不动点计算也可以用别的方式组织: 抽象解释是一个广阔的领域. "
      "这里展示的tagless-final框架帮助我们对这样的静态分析进行实验.")
   (P "让我们看几个非确定性分析的例子:"
      (CodeB "let open NDetAbsND in  cons (int 20) (nil ||| cons (int 10) nil) ||| fail
⇝ - : NDetAbsND.ilist_t =
NDetAbsND.AList {NDetAbsND.can_fail = false; choices = NDetAbsND.Int 3}"))
   (P "结果告诉我们, 给定的非确定性列表计算如果求值, 至多有三个可能的值, 并且不会失败. "
      "对以下表达式求值"
      (CodeB "let open NDetAbsND in foldr cons nil (list [1;2;3])")
      "的结果表明" :foldr "表达式是确定性的. " :foldr " (或" :recur
      ") 的第一个参数可以忽略它的参数:"
      (CodeB "let open NDetAbsND in recur (fun _ _ -> fail) (list [1] ||| list [2]) nil
⇝ - : NDetAbsND.ilist_t =
NDetAbsND.AList {NDetAbsND.can_fail = true; choices = Iint.Int 2}"))
   (P "从抽象解释器的代码中容易看出, 我们从不低估非确定性程度. 因此这个分析是可靠的. 举个例子:"
      (CodeB "let open NDetAbsND in
foldr (fun x l -> l ||| cons x l) nil (list [1;2;3])
⇝ - : NDetAbsND.ilist_t =
NDetAbsND.AList {NDetAbsND.can_fail = true; choices = NDetAbsND.Inf}"))
   (P "我们甚至可以分析排列代码 (见" (Ref "list-permutation") ")"
      (CodeB "let module M = Perm(NDetAbsND) in NDetAbsND.observe M.test1")
      "(结果相同).")
   ((Figure #:id "fig-2")
    "估计非确定性程度的抽象解释器"
    (CodeB "module NDetAbsND = struct
  type ndet_deg = {can_fail: bool; choices: Iint.t}

  let det = {can_fail=false; choices=Iint.one} (* deterministic computations *)
  let top = {can_fail=true; choices=Iint.inf}

  let merge : ndet_deg -> ndet_deg -> ndet_deg = fun d1 d2 ->
    {can_fail = d1.can_fail || d2.can_fail;
     choices = Iint.(d1.choices * d2.choices)}

  let join : ndet_deg -> ndet_deg -> ndet_deg = fun d1 d2 ->
    {can_fail = d1.can_fail || d2.can_fail;
     choices = Iint.(max d1.choices d2.choices)}

  type int_t = AInt                        (* An abstract integer *)
  let int: int -> int_t = fun _ -> AInt

  type ilist_t = AList of ndet_deg
  let nil:  ilist_t = AList det
  let cons: int_t -> ilist_t -> ilist_t = fun _ x -> x
  let list: int list -> ilist_t   = fun _ -> AList det

  let merge_lst : ilist_t -> ilist_t -> ilist_t = fun (AList d1) (AList d2) ->
    AList (merge d1 d2)
  let join_lst : ilist_t -> ilist_t -> ilist_t = fun (AList d1) (AList d2) ->
    AList (join d1 d2)

  let recur:
    (int_t * ilist_t -> (unit -> ilist_t) -> ilist_t) -> ilist_t -> ilist_t ->
    ilist_t = fun f z l ->
      let rec loop acc res_i i =
        let res_i' = f (AInt, AList det) (fun () -> res_i) in
        let acc' = join_lst acc res_i' in
        if acc = acc' then acc
        else if i > 5 then AList top
        else loop acc' res_i' (i+1)
      in merge_lst l (loop z z 0)

  let fail: ilist_t = AList {can_fail=true; choices=Iint.one}
  let (|||): ilist_t -> ilist_t -> ilist_t = fun (AList d1) (AList d2) ->
    AList {can_fail = d1.can_fail &amp;&amp; d2.can_fail;
           choices = Iint.(d1.choices + d2.choices)}
end"))
   (P "最后, 我们应当强调, 如果" :NDet "签名要求单子操作" :bind
      ", 我们就无法对DSL代码进行抽象解释了; 回想一下, " :bind "的一般签名是"
      (CodeB "val bind  : 'a m -> ('a -> 'b m) -> 'b m")
      "其中" (Code "m") "是某个参数化的类型. " :bind "的第二个参数, 即延续, 要接收由"
      :bind "第一个参数的计算所产生的" $alpha "值. 如果" (Code "'a m") "实现为" :ndet_deg
      ", 它就永远不能产生任何具体的" $alpha "值. 因此, 在对" :bind
      "表达式进行抽象解释时, 我们永远无法调用, 从而也无法分析它的延续. "
      "单子式程序无法通过选择一个合适的抽象单子解释来进行静态分析, 这正是应用函子 "
      (Cites 27) " 和箭头 " (Cites 19) " 的主要动机. 更多的讨论请参阅这些文献.")
   ((Exercise #:id "ex-14")
    (Ref "fig-2") "中的" :recur "代码在5次迭代后停止取并. 解释为什么在第一次迭代后停止就足够了.")
   ((Exercise #:id "ex-15")
    "通过同时跟踪整数列表的大小 (如果静态已知) 使分析更精确.")
   (H3. "代码生成" #:id "code-generation")
   (P "本节描述" :NDet " DSL的又一个解释器, 它以另一种方式是非标准的. "
      "它不对DSL表达式求值, 而是为它生成代码. 这些代码可以保存到文件中, "
      "然后像任何其他OCaml代码一样编译和链接. 因此本节中的解释器是一个DSL编译器, "
      "把DSL表达式变成普通的OCaml代码和库.")
   (P "对于代码生成, 我们依靠MetaOCaml " (Cites 23) ", 它是OCaml的一个超集, 添加了类型"
      (Code "'a code") ", 表示所谓的代码值: 所生成代码(的片段). "
      "MetaOCaml提供了两个原语来构建这样的代码值. 括号引用一个OCaml表达式"
      (CodeB "let c = .&lt;5 + 7>.
⇝ val c : int code = .&lt;5 + 7>.")
      "把它" (Em "不经求值") "地变成所生成代码的一个片段. " (Em "逃逸")
      ", 或者说拼接, 用Lisp的术语来说是反引用的一种形式. "
      "它让我们能够构建带洞的代码模板, 这些洞以后再用其他片段填充, 例如:"
      (CodeB "let template x y = .&lt;if .~x>1 then .~y else .~y*2>. (* the template with two holes, x and y *)
⇝ val template : int code -> int code -> int code = &lt;fun>

template .&lt;read_int ()>. c   (* c was defined in the previous example *)
⇝ - : int code = .&lt;if (Stdlib.read_int ()) > 1 then 5 + 7 else (5 + 7) * 2>."))
   (P "显然, 代码值 (它所包含的生成代码) 可以被打印出来. 它也可以被保存到文件中. "
      "MetaOCaml主页 " (Cites 23) " 有更多的例子和解释, 以及各种教程的链接.")
   (P (Ref "fig-3") "中的DSL编译器代码把DSL表达式解释为代码值: 代码的片段, "
      "它们作为完整程序的一部分被编译和执行时, 将计算表达式的值. "
      "例如, 对于整数DSL表达式, 我们有:"
      (CodeB "type int_t = int code
let int x = .&lt;x>."))
   (P "我们本可以同样地表示列表DSL表达式, 即表示为计算所有选择之列表的代码:"
      (CodeB "type ilist_t = int list list code"))
   (P "抽象解释的经验教会了我们去分析, 去弄清在运行程序之前我们能对它说些什么. "
      "因此我们在DSL编译器中加入一些分析 (通常称为" (Q "绑定时间分析") " " (Cites 21)
      "), 这就要求非确定性列表表达式有更精细的语义域:"
      (CodeB "type ilist_t =
  | K of int list code list
  | U of int list list code"))
   (P "它区分了静态地知道非确定性选择数目的情形" -- "特别是知道一个列表表达式实际上是确定性的. "
      "诸如" (Code "list [1;2;3]") "这样的字面量列表表达式显然是确定性的. 我们记下这一事实 (用"
      :K "变体来表示它), 并在以后的代码生成中使用 (见" (Ref "fig-3") "). " :ilist_t "的"
      :U "变体对应于静态未知的非确定性程度. 它包含在运行时计算选择的代码. 相反, 在"
      :K "变体中选择是静态已知的, 尽管每个选择的内容一般不是静态已知的, 要在运行时计算. 因此"
      :U "和" :K "充当所生成代码上的注解" -- "所谓的" (Em "绑定时间")
      "注解. 注解可以被擦除: 人们总是可以忘掉静态的知识, 返回不透明的"
      (Code "int list list code") "值. 这就是" (Ref "fig-3") "中函数" :dyn
      "的用途. 除了其他用途之外, 它还提取编译DSL表达式的结果.")
   (P "DSL编译器的大部分是从" (Ref "implementing") "中的列表单子实现" :NDetL
      "推导出来的, 只需在适当的地方放置括号和逃逸. (模块类型" :lift "及其在" :Lifts
      "中的实现由MetaOCaml提供, 用来把OCaml值" (Q "提升")
      "为代码, 这些代码以后运行时会产生该值. 只有选定的OCaml类型才能提升.)")
   (P "递归子又需要稍作解释. 回想一下, 在表达式" (Code "recur c n l") "中, " :l
      "是一个非确定性列表计算. 因此, " (Ref "fig-3") "中的" :recur "编译器首先检查关于"
      :l "已经知道了什么: 它是否肯定是失败的计算 (在这种情况下, 整个" :recur
      "表达式也是失败), 或者它是否是确定性的. 在后一种情况下, 我们让" :recur1
      "处理它唯一的选择. 在一般情况下, 我们构建代码来处理 (同样使用" :recur1 ") "
      :l "在求值时可能产生的所有选择.")
   (P "对于" (Ref "list-permutation") "中的样例" (Code "Perm.test1") ", 我们生成以下代码"
      (CodeB "val pcode : int list list code = .&lt;
  let lv_10 = [1; 2; 3] in
  let rec go_11 = function
    | [] -> [[]]
    | h_12::t_13 ->
        Stdlib.List.concat @@
          (Stdlib.List.map
             (fun l_14 ->
                let rec go_15 = function
                  | [] -> [[h_12]]
                  | h_16::t_17 -> (h_12 :: h_16 :: t_17) ::
                      (Stdlib.List.map (fun l_18 -> h_16 :: l_18)
                         (go_15 t_17)) in
                go_15 l_14) (go_11 t_13)) in
  go_11 lv_10>."))
   (P "编译并运行时, 它产生给定样例列表" (Code "[1;2;3]")
      "的所有排列的列表. 这段代码出奇地清晰; 人们也可能会手写出类似的代码.")
   ((Exercise #:id "ex-16")
    "检验恒等式 (1) 和 (2) 在这个实现中同样成立.")
   ((Figure #:id "fig-3")
    "分阶段的DSL解释器: DSL编译器"
    (CodeB "module NDetLCode = struct
  type int_t = int code
  let int x = .&lt;x>.

  (* Utilities *)
  let scons : 'a code -> 'a list code -> 'a list code = fun x l ->
    .&lt;.~x :: .~l>.
  let concatmap: ('a -> 'b list) code -> 'a list code -> 'b list code =
    fun f l -> .&lt;List.concat (List.map .~f .~l)>.

  type ilist_t =
    | K of int list code list
    | U of int list list code

  let dyn : ilist_t -> int list list code = function
    | K ls -> List.fold_right scons ls .&lt;[]>.
    | U ll -> ll

  let nil = K [.&lt;[]>.]
  let cons: int_t -> ilist_t -> ilist_t =
    fun x -> let x = genlet x in function
      | K ll -> K (List.map (scons x) ll)
      | U ll -> U .&lt;List.map (fun l -> .~(scons x .&lt;l>.)) .~ll>.
  let list x =                          (* Lifts is part of MetaOCaml *)
    let open Lifts in let module M = Lift_list(Lift_int) in
    K [M.lift x]

  let recur1: (int_t * ilist_t -> (unit -> ilist_t) -> ilist_t) ->
            ilist_t -> int list code -> ilist_t = fun f z l ->
      U .&lt;let rec go = function
          | []   -> .~(dyn z)
          | h::t -> .~(dyn @@ f (.&lt;h>.,K [.&lt;t>.]) (fun () -> U .&lt;go t>.))
          in go .~l>.

  let recur: (int_t * ilist_t -> (unit -> ilist_t) -> ilist_t) -> ilist_t -> ilist_t -> ilist_t =
    fun f z -> function
      | K []  -> K []
      | K [l] -> recur1 f z l
      | ls    -> U (concatmap .&lt;fun l -> .~(dyn @@ recur1 f z .&lt;l>.)>. (dyn ls))

  let fail: ilist_t = K []
  let (|||): ilist_t -> ilist_t -> ilist_t = fun l1 l2 -> match (l1,l2) with
    | (K l1, K l2) -> K (l1 @ l2)
    | (K ls, U ll)
    | (U ll, K ls) -> U (List.fold_right scons ls ll)
    | (U l1, U l2) -> U .&lt;.~l1 @ .~l2>.

  let obs : ilist_t -> int list list code = dyn (* Finally, the observation function *)
end"))
   ((Exercise #:id "ex-17")
    "思考改进绑定时间分析的方法. 例如, 如何表示只部分静态已知的选择? "
    "要处理的列表也可能是(完全或部分)静态已知的. 在展开递归调用时, 当心代码爆炸.")
   ((Exercise #:id "ex-18")
    "你会如何扩展DSL编译器以生成" (Ref "sorting") "中所解释的慢排序的代码?")
   (P "如果" :NDet " DSL要求单子接口, 那么这个DSL编译器就不可能实现. "
      "的确, 如果要求的话, 它就必须支持以下操作:"
      (CodeB "val return : 'a -> 'a code
val bind   : 'a code -> ('a -> 'b code) -> 'b code"))
   (P "它们两个都有深刻的问题. 首先, 并非每个OCaml值都能转换为可以保存到文件中, "
      "并在运行时重新产生该值的代码. 想想闭包, 引用单元和I/O通道: "
      "要往文件中写入什么样的代码, 才能表示当前已打开的, 处于其当前状态的I/O通道? 我们并不是说类型"
      (Code "(int->int) code") ", " (Code "int ref code") ", " (Code "in_channel code")
      "等是空的 (没有居民). 它们显然有居民, 例如" (Code ".&lt;ref 1>. : int ref code")
      ". 我们做不到的是, 取一个" (Code "int ref")
      "值 (当前程序堆中的一个位置), 把它转换为要保存到文件中的代码, "
      "而这些代码在编译和运行时会产生同一个位置. 毕竟, 到生成的代码运行时, "
      "当前程序及其堆可能早已不复存在. 前面简要提到的" :lift
      "模块的用途就是划定那些可以转换为相应代码 (即可提升) 的值的类型. 操作" :bind
      "对于代码值同样有问题. 它的第二个参数是一个函数, 接受本应由作为" :bind
      "第一个参数提供的代码所产生的值. 一般来说, 所生成的代码在生成过程结束之前无法运行: "
      "例如, 因为代码可能包含自由变量, 它们要在过程的后期才被绑定. 因此, 一般而言"
      :bind "无法应用它的第二个参数. 换一种说法, 一般来说, 代码生成不能受已构建代码的结果影响. "
      "总而言之, 具有上述接口并满足熟悉的单子定律的" :bind "和" :return "是无法表达的.")
   (H2. "反对意见与讨论" #:id "objections")
   (P "在展示了把带效应程序写成嵌入强大元语言中的简单DSL之组合的实验之后, 我们现在讨论其结果. "
      "本章集中于与单子的比较, 以及回应常听到的反对意见. " (Ref "history")
      "讨论背后理论想法的历史和起源.")
   (H3. "我们还能清楚地分离带效应的计算吗?" #:id "separation")
   (P "单子式程序一个理所应当受到赞赏的好处, 是在类型和语法上清楚地分离带效应的计算. "
      "我们的DSL意在简单且一阶, 因此不支持单子接口. 然而, " :NDet
      "展现出同样清晰的带效应计算的分离. 任何类型为" :ilist_t
      "的东西都潜在地是非确定性的; 其他一切都是确定性的. 因此, 从类型"
      (Code "insert : int_t -> ilist_t -> ilist_t") "我们立刻就能看出, " :insert
      "确定性地变换非确定性的计算.")
   (H3. "它不是泛型的" #:id "not-generic")
   (P "单子的另一个好处是, 能以统一的方式表示许多(尽管不是所有)种类的带效应计算, "
      "特别是带效应的抽象: 高阶的带效应函数. 我们的分解方法不是泛型的. "
      "本文早期版本 (提交给ML Family Workshop 2017的扩展摘要) 的一位匿名审稿人很好地描述了这一情况, "
      "并如下表达了反对意见:")
   (Blockquote
    (P "这种用非确定性编程的风格似乎既显而易见又笨拙. 一切都必须被显式地提升, "
       "并且就这种方法不同于组织这类代码的传统单子式方式而言, 它似乎不那么泛型, "
       "也不那么统一 (例如, 没有指导性的结构来说明高阶函数应当如何被提升).")
    (P "如果是这样, 应当指出这一告诫, 因为它与单子方法的情形形成对比, "
       "在单子方法中, 单子的单个定义就足以适用于所有类型."))
   (P "人们可能会对" (Q "一切都必须被显式地提升") "这一评价的负面语气有所挑剔: "
      "毕竟, 在单子式方法中, 人们同样必须提升所有字面量以及任何纯计算的结果. 单子式的"
      :return "无处不在. 就事实本身而言, 审稿人的描述是准确的. 分解方法不是泛型的, "
      "不是普遍适用的, 也不是统一的.")
   (P "然而, 我们的实验表明, 要成功解决手头的问题, 我们并不需要高阶的领域特定函数. LMS "
      (Cites 35) " 的经验同样表明, 对于许多实际问题 (包括机器学习和数据库查询), 一阶DSL就足够了. "
      "我们并不是第一个观察到许多典型的函数式程序可以不用高阶函数来编写的人 (我们在"
      (Ref "history") "中更详细地讨论这一点). DSL的一阶性质大大简化了它的实现和推理. "
      "至于一般性, 即便在Haskell社区中, 人们也开始听到这样的建议: "
      (Q "在用到两次之前不要一般化") "以及" (Q "力求有意义的接口, 而不是泛型的接口") ".")
   (P "缺乏统一性和泛型性有其好处: 正如我们在" (Ref "when-monads-will-not-do")
      "中所描述的, 它带来了高效的和非标准的解释. 特别地, 代码生成同样缺乏把值提升为相应代码的统一方式, 见"
      (Ref "code-generation") ". 这对我们的方法不构成问题, 但对单子式方法构成问题.")
   (H3. "但单子是" (Q "纯") "的!" #:id "monads-are-pure")
   (P "最后, 我们不能放过那句常听到的口号: 单子式代码是" (Q "纯") "的 (言下之意是"
      (Q "更好") "的). 纯粹性出现在促成本文的, 引用于" (Ref "motivation")
      "的Christoph Höger的消息中. 纯粹性常被用作政治口号和战斗号召. "
      "{原注: 值得指出的是, Hughes " (Cites '(20 "§1")) " 注意到, 函数式编程的标准优点"
      -- "引用透明, 没有副作用, 没有显式的控制流" -- "是局外人不太当真的东西. 他写道: "
      (Q "即便是函数式程序员也应当对这些所谓的优点感到不满意.")
      "} 如果我们真的理性地审视单子式代码的纯粹性, 我们看到的只有混乱.")
   (P "确实, 让我们再看一下Christoph Höger的例子, 为了说明, 我们为它添加了额外的一行:"
      (CodeB "do_;
  i &lt;-- let f x = incr x in f 3 ;
  p &lt;-- put (5 + i) ;
  j &lt;-- let f x = incr x in f 3 ;
  return p"))
   (P "把这个模式抽象出来也许是有意义的:"
      (CodeB "let putp m = do_;
  i &lt;-- m ;
  p &lt;-- put (5 + i) ;
  j &lt;-- m ;
  return p"))
   (P "原来的代码可以通过实例化" (Code "putp (let f x = incr x in f 3)") "恢复. 假设"
      :putp "被用作一个更大计算的一部分:"
      (CodeB "let big m = do_;
  i &lt;-- m;
  j &lt;-- putp m;
  return (i+1,j)"))
   (P "由于" :big "无论如何都必须对它的参数" :m "求值, 人们可能会非常想把" :big
      (Q "优化") "成"
      (CodeB "let bigO m = do_;
  i &lt;-- m;
  j &lt;-- putp (return i);
  return (i+1,j)"))
   (P "也就是说, 我们共享的是计算的结果, 而不是计算" :m "本身" -- "并且无意中改变了程序的行为. "
      "在这个简单的例子中, 问题相当明显. 一方面, 人们不应该太惊讶: 高阶设施"
      -- "就像C预处理器一样" -- "赋予了我们抽象计算而非值的能力. 像" :big
      "这样的函数, 就像C宏一样, 可能相当微妙: 对它们看似直接的重构常常导致微妙的错误. "
      "诚然, 这不是单子造成的问题" -- "但单子也几乎无助于缓解它. 当我们编写带效应的代码时"
      -- "无论有没有单子" -- "我们都必须时刻记住所传递的表达式的上下文.")
   (P "单子式代码可以" (Q "去糖") "为无副作用代码 (即可以用无副作用代码实现), 这一事实是无关紧要的. "
      "当我们使用单子记法时, 我们是在该记法之内编程" -- "而不考虑这种记法去糖成什么. "
      "去想去糖后的代码就打破了单子抽象. 一个无副作用的, 应用式的代码通常被编译成 "
      "(也就是说, 去糖成) C或机器码. 如果去糖的论证有任何说服力, 它同样可以应用于应用式代码, "
      "从而得出这样的结论: 一切归根结底都是机器码, 因此一切编程都是命令式的.")
   (P "与Hughes " (Cites '(20 "§1")) " 一样, 我在方法论上也反对纯粹性论证. "
      "一种特定的编程风格应当根据其优点来评判, 而不是诉诸情感. 这些优点 (易于编写, 易于实现, "
      "在多个实现之间重用代码, 可扩展性) 理想情况下应当通过观察和实验来评估. "
      "不幸的是, (恰当进行的)关于编程风格的实证研究少之又少. 从个人经验来看, "
      "我注意到我在编写单子式代码时犯的错误, 恰恰就是我在用C编程时犯的错误. "
      "{原注: 事实上, " :bigO "例子是我的一个程序中一个实际问题的非常简化的版本. "
      "那个错误导致了枚举器接口的重新设计, 使它不那么优雅, 但也不那么容易出错.} "
      "实际上, 单子式的错误往往更糟, 因为单子记法 (与典型命令式语言的记法相比) 笨拙而晦涩.")
   (H2. "历史与联系" #:id "history")
   (P "我们把分解方法的主要想法" -- "将程序表示为带有强大宏系统的简单DSL"
      -- "归功于Milner及其元语言 (Meta Language) " (Cites 14)
      ". 不过, 我们用元语言构建的是可执行的, 带效应的表达式, 而不是公式和定理. "
      "人们可以把这种方法的起源追溯到Church对有类型lambda演算的设计 " (Cites 8)
      ", 它本意是作为提供抽象, 定义和命名的元语言" -- "人们可以在其中嵌入一个逻辑DSL, "
      "带有诸如等号, " $disj ", " (_ $forall $alpha) "等常量. 这一想法在逻辑框架LF "
      (Cites 17) " 中得到了进一步发展. 然而, ML明确地允许程序员定义他们自己对常量的解释"
      -- "这正是我们通过" :NDet "签名的几种不同实现所展示的.")
   (P "典型的高阶函数式程序可以用一门以参数化模块增强 (也就是说, 赋予了良好的" (Q "宏")
      "设施) 的一阶语言来编写, 这一点已由Goguen " (Cites 13) " 明确地阐述.")
   (Blockquote
    (P (Q "我并不认为高阶函数是" (Em "有害的") ", " (Em "无用的") "或者" (Em "不美的")
          "; 但我确实主张, 尽可能避免高阶函数有显著的好处, 并且我主张, "
          "通过转而使用参数化编程, 在函数式编程中可以相当系统地避免高阶函数.")
       " " (Cites '(13 "Sec. 1"))))
   (P "Goguen指出, 避免高阶函数给解释器和编译器带来了简单性和效率, 而且主要是带来了推理的便利: "
      "正确性证明可以完全在一阶逻辑中完成. 我们在本文中阐述的tagless-final风格可以被视为"
      "Goguen的参数化编程的一个实例. 我们并不把签名限制为(传统意义上)代数的 (见"
      (Ref "ex-3") ").")
   (P "Moggi和Fagorzi " (Cites 28) " 把单子描述为一种组织" -- "分阶段" -- "带效应计算的工具. "
      "还有其他引入子语言的方式, 例如本文所展示的tagless-final风格.")
   (P "Robert Atkey指出了Reynolds在 " (Cites 34)
      " 中的论证: Algol是lambda演算与命令式编程的正交组合. (后来, Abramsky和McCusker "
      (Cites 1) " 把" (Q "命令式编程") "部分描述为与一个实现存储单元行为的进程的交互.) "
      "因此, lambda演算可以被看作元语言, 而命令式部分则建模为以下(进程交互组合子的)DSL:"
      (CodeB "module type STATE = sig
  type comm
  type exp
  type var

  val skip : comm
  val seq  : comm -> comm -> comm

  val const  : int -> exp
  val add    : exp -> exp -> exp
  val (:=)   : var -> exp -> comm
  val read   : var -> exp
  val while_ : exp -> comm -> comm
  val new_   : (var -> comm) -> comm
end"))
   (P "(我非常感谢Robert Atkey提供这个签名和例子.) 在这种表述下, Algol也有"
      (Q "可编程的分号") ": " :seq "操作" -- "以及可编程的循环.")
   (P "Harper " (Cites '(16 "Sec.20. Modalities and Monads in Algol")) " 论证说, "
      (Q "纯") " (与上下文无关的) 计算与带效应的计算之间的区分是" (Em "模态的")
      ", 而不是" (Em "单子式的") ": 具体来说, 是在一种所谓的松弛模态中 " (Cites 31 11) ".")
   (H2. "结论" #:id "conclusions")
   (P "我们描述了单子式效应编码的一种直接的替代方案: 一门带有带效应操作的简陋的领域特定语言. "
      "这门DSL被融入诸如OCaml这样的元语言之中; 因此, 它可以保持极小, 没有自己的抽象设施, "
      "甚至没有函数. 充当表达力非同寻常的宏系统的元语言弥补了这一点. "
      "我们还论证了避免过早一般化和抽象的原则.")
   (P "我们只报告了一个实验, 它" -- "结合相关的LMS经验"
      -- "表明DSL-元语言分解的带效应编程方法是可行的. 需要更多的实验来更好地把握它的有用性. "
      "具体来说, 我们想尝试Async或Lwt库范围内的例子. 一个更大的练习是重新实现编程语言Icon"
      -- "另一门内置非确定性的语言.")
   (P "人们可能会想, 如果ML的演化走了另一条路, (元)编程的历史会是怎样的: "
      "继续像最初设计的那样把ML用作元语言, 但构建的是公式和定理以外的对象" -- "特别是程序.")
   (H2 "致谢")
   (P "非常感谢匿名审稿人的大量评论和建议. 我特别感谢Robert Atkey提出的许多有益建议, "
      "以及对Idealized Algol的解释. 我感谢Robert Harper指出松弛模态及其讨论. "
      "本工作部分得到了JSPS KAKENHI资助 (项目号17K00091) 的支持.")
   (H2 "参考文献" #:attr* '((id "references")))
   (Bib
    (list "Samson Abramsky &amp; Guy McCusker (1996): Linearity, Sharing and State: "
          "a fully abstract game semantics for Idealized Algol with active expressions. "
          "Electr. Notes Theor. Comput. Sci 3, pp. 2&ndash;14, doi:10.1016/S1571-0661(05)80398-6.")
    (list "Thorsten Altenkirch, James Chapman &amp; Tarmo Uustalu (2015): "
          "Monads need not be endofunctors. Logical Methods in Computer Science 11(1), "
          "doi:10.2168/LMCS-11(1:3)2015.")
    (list "Robert Atkey (2009): Parameterised Notions of Computation. "
          "J. Functional Programming 19(3-4), pp. 335&ndash;376, doi:10.1145/158511.158524.")
    (list "Phil Bagwell (2002): Fast Functional Lists, Hash-Lists, Deques and Variable Length Arrays. "
          "Technical Report, EPFL. 可在" (Url "http://infoscience.epfl.ch/record/52465") "获得.")
    (list "Bernd Braßel, Michael Hanus, Björn Peemöller &amp; Fabian Reck (2011): "
          "KiCS2: A New Compiler from Curry to Haskell. In: Functional and Constraint Logic "
          "Programming &ndash; 20th International Workshop, WFLP 2011, Odense, Denmark, July 19th, "
          "Proceedings, Lecture Notes in Computer Science 6816, Springer, pp. 1&ndash;18, "
          "doi:10.1007/978-3-642-22531-4_1.")
    (list "Stanley Burris &amp; H. P. Sankappanavar (1981): A Course in Universal Algebra. "
          "Graduate Texts in Mathematics 78, Springer, New York, doi:10.1007/978-1-4613-8130-3. 可在"
          (Url "http://www.math.uwaterloo.ca/~snburris/htdocs/UALG/univ-algebra2012.pdf") "获得.")
    (list "Jacques Carette &amp; Oleg Kiselyov (2011): Multi-stage Programming with Functors and "
          "Monads: Eliminating Abstraction Overhead from Generic Code. "
          "Science of Computer Programming 76(5), pp. 349&ndash;375, doi:10.1016/j.scico.2008.09.008.")
    (list "Alonzo Church (1940): A Formulation of the Simple Theory of Types. "
          "Journal of Symbolic Logic 5(2), pp. 56&ndash;68, doi:10.2307/2267254.")
    (list "Melvin E. Conway (1963): Design of a separable transition-diagram compiler. "
          "Commun. ACM 6(7), pp. 396&ndash;408, doi:10.1145/366663.366704.")
    (list "Patrick Cousot &amp; Radhia Cousot (1977): Abstract Interpretation: A Unified Lattice "
          "Model for Static Analysis of Programs by Construction or Approximation of Fixpoints. "
          "In: Fourth ACM Symposium on Principles of Programming Language, Los Angeles, ACM Press, "
          "New York, pp. 238&ndash;252.")
    (list "Matt Fairtlough &amp; Michael Mendler (1997): Propositional Lax Logic. "
          "Information and Computation 137(1), pp. 1&ndash;33, doi:10.1006/inco.1997.2627.")
    (list "Sebastian Fischer, Oleg Kiselyov &amp; Chung-chieh Shan (2011): Purely Functional Lazy "
          "Nondeterministic Programming. Journal of Functional Programming 21(4-5), "
          "pp. 413&ndash;465, doi:10.1016/S0049-237X(08)72018-4.")
    (list "Joseph A. Goguen (1988): Higher Order Functions Considered Unnecessary for Higher Order "
          "Programming. Technical Report SRI-CSL-88-1, Computer Science Laboratory, SRI International.")
    (list "M. Gordon, R. Milner, L. Morris, M. Newey &amp; C. Wadsworth (1978): A Metalanguage for "
          "Interactive Proof in LCF. In: Conference Record of the Fifth Annual ACM Symposium on "
          "Principles of Programming Languages, ACM SIGACT-SIGPLAN, Tucson, Arizona, "
          "pp. 119&ndash;130. 可在"
          (Url "http://www-public.tem-tsp.eu/~gibson/Teaching/CSC4504/ReadingMaterial/GordonMMNW78.pdf")
          "获得.")
    (list "Michael Hanus (2006): Curry: An Integrated Functional Logic Language (Vers. 0.8.2). "
          (Url "http://www.curry-language.org") ".")
    (list "Robert Harper (2017): Commentary on Practical Foundations for Programming Languages "
          "(Second Edition). 可在" (Url "http://www.cs.cmu.edu/~rwh/pfpl/commentary.pdf") "获得.")
    (list "Robert Harper, Furio Honsell &amp; Gordon Plotkin (1993): A Framework for Defining Logics. "
          "Journal of the ACM 40(1), pp. 143&ndash;184, doi:10.1145/138027.138060.")
    (list "Paul Hudak (1996): Building Domain-Specific Embedded Languages. "
          "ACM Computing Surveys 28(4es), p. 196, doi:10.1145/242224.242477.")
    (list "J. Hughes (2000): Generalising monads to arrows. Science of Computer Programming 37, "
          "pp. 67&ndash;111, doi:10.1016/S0167-6423(99)00023-4.")
    (list "John Hughes (1989): Why Functional Programming Matters. The Computer Journal 32(2), "
          "pp. 98&ndash;107, doi:10.1093/comjnl/32.2.98. 可在"
          (Url "http://www.cse.chalmers.se/~rjmh/Papers/whyfp.html") "获得.")
    (list "Neil D. Jones, Carsten K. Gomard &amp; Peter Sestoft (1993): Partial Evaluation and "
          "Automatic Program Generation. Prentice-Hall, Englewood Cliffs, NJ.")
    (list "Neil D. Jones &amp; Flemming Nielson (1995): Abstract Interpretation: Semantics-Based Tool "
          "for Program Analysis. In Samson Abramsky, Dov M. Gabbay &amp; Tom S. E. Maibaum, editors: "
          "Semantic Modelling, Handbook of Logic in Computer Science 4, Clarendon Press, Oxford, UK, "
          "pp. 527&ndash;636.")
    (list "Oleg Kiselyov: BER MetaOCaml Home page. 可在"
          (Url "http://okmij.org/ftp/ML/MetaOCaml.html") "获得.")
    (list "Oleg Kiselyov (2012): Typed Tagless Final Interpreters. In: Proceedings of the 2010 "
          "International Spring School Conference on Generic and Indexed Programming, SSGIP'10, "
          "Springer-Verlag, Berlin, Heidelberg, pp. 130&ndash;174, doi:10.1007/978-3-642-32202-0_3.")
    (list "Oleg Kiselyov &amp; Hiromi Ishii (2015): Freer monads, more extensible effects. "
          "In: Haskell, ACM, pp. 94&ndash;105, doi:10.1145/2804302.2804319.")
    (list "Oleg Kiselyov, Amr Sabry &amp; Cameron Swords (2013): Extensible effects: an alternative "
          "to monad transformers. In: Haskell, ACM, pp. 59&ndash;70, doi:10.1145/2503778.2503791.")
    (list "Conor McBride &amp; Ross Paterson (2008): Applicative Programming with Effects. "
          "J. Functional Programming 18(1), pp. 1&ndash;13, doi:10.1017/S0956796800003658.")
    (list "Eugenio Moggi &amp; Sonia Fagorzi (2003): A Monadic Multi-stage Metalanguage. "
          "In Andrew D. Gordon, editor: Proceedings of FoSSaCS 2003: Foundations of Software Science "
          "and Computational Structures, 6th International Conference, LNCS 2620, Springer, "
          "pp. 358&ndash;374. 可在" (Url "http://www.disi.unige.it/person/MoggiE/ftp/fossacs03.pdf")
          "获得.")
    (list "Sebastien Mondet (2017): Bioinformatics, The Typed Tagless Final Way. 可在"
          (Url "https://icfp17.sigplan.org/event/ocaml-2017-papers-bioinformatics-the-typed-tagless-final-way")
          "获得.")
    (list "P. J. Moylan (1992): The Case against C. Technical Report TR-EE9240, Centre for "
          "Industrial Control Science, Department of Electrical and Computer Engineering, "
          "University of Newcastle, Australia.")
    (list "Frank Pfenning &amp; Rowan Davies (2001): A judgmental reconstruction of modal logic. "
          "Mathematical Structures in Computer Science 11(4), pp. 511&ndash;540, "
          "doi:10.1017/S0960129501003322.")
    (list "George Pólya (1945): How to Solve It. Princeton University Press, Princeton, NJ.")
    (list "Michael O. Rabin &amp; Dana Scott (1959): Finite Automata and Their Decision Problems. "
          "IBM Journal of Research and Development 3, pp. 114&ndash;125, doi:10.1147/rd.32.0114.")
    (list "John C. Reynolds (1981): The Essence of Algol. In Jacobus Willem de Bakker &amp; "
          "J. C. van Vliet, editors: Algorithmic Languages, North-Holland, Amsterdam, "
          "pp. 345&ndash;372.")
    (list "Tiark Rompf &amp; Martin Odersky (2012): Lightweight modular staging: a pragmatic approach "
          "to runtime code generation and compiled DSLs. Commun. ACM 55(6), pp. 121&ndash;130, "
          "doi:10.1145/2184319.2184345.")
    (list "Tiark Rompf, Arvind K. Sujeeth, HyoukJoong Lee, Kevin J. Brown, Hassan Chafi, "
          "Martin Odersky &amp; Kunle Olukotun (2011): Building-Blocks for Performance Oriented DSLs. "
          "In: DSL, pp. 93&ndash;117, doi:10.4204/EPTCS.66.5.")
    (list "Sam Staton (2013): Instances of Computational Effects: An Algebraic Perspective. "
          "In: LICS, IEEE Computer Society, p. 519, doi:10.1109/LICS.2013.58.")
    (list "Nikhil Swamy, Nataliya Guts, Daan Leijen &amp; Michael Hicks (2011): Lightweight Monadic "
          "Programming in ML. In: ICFP'11, pp. 15&ndash;27, doi:10.1145/2034773.2034778.")
    (list "William W. Tait (1967): Intensional Interpretations of Functionals of Finite Type I. "
          "Journal of Symbolic Logic 32(2), pp. 198&ndash;212, doi:10.1007/BF01447860.")
    (list "Philip Wadler (1994): Monads and Composable Continuations. Lisp and Symbolic Computation "
          "7(1), pp. 39&ndash;56, doi:10.1007/BF01019944.")
    (list "Mitchell Wand (1982): Specifications, Models, and Implementations of Data Abstractions. "
          "Theoretical Computer Science 20(1), pp. 3&ndash;32, doi:10.1016/0304-3975(82)90097-4.")
    (list "Leo White, Frédéric Bour &amp; Jeremy Yallop (2014): Modular implicits. "
          "In Oleg Kiselyov &amp; Jacques Garrigue, editors: ML/OCaml, EPTCS 198, pp. 22&ndash;63, "
          "doi:10.4204/EPTCS.198.2.")
    (list "Martin Wirsing (1990): Algebraic specifications. In J. van Leeuwen, editor: "
          "Handbook of Theoretical Computer Science B, Elsevier, pp. 675&ndash;788."))
   (H2 "附录A 部分练习的提示" #:attr* '((id "hints")))
   (P (B "列表递归子 (" (Ref "ex-1") ")") " 请试着用" :foldr "和" :recur "写出函数"
      :tail " (获取列表的尾部).")
   (P "关于Gödel递归子及其与自然数上的折叠 (即Church数码) 之间联系的更多讨论, 见"
      (Url "http://okmij.org/ftp/Computation/lambda-calc.html#p-numerals") ".")
   (P (B "代数规约 (" (Ref "ex-3") ")") " 要回答" :NDet
      "是否是代数的这一问题, 我们需要代数规约的定义. 为了便于参考, 我们引用Wirsing的参考文章 "
      (Cites '(43 "§2.1")) " 中的定义 (另见Burris和Sankappanavar的详细课程 " (Cites 6)
      "). 形式上, 一个(多种类代数)签名" Σ "是一个序对" (ang0 (&cm $S $F)) ", 其中" $S
      "是一个(种类的)集合, " $F "是一个(函数符号的)集合, 并且" $F "配备有映射"
      (&: $type (&-> $F (&c* (^ $S $n) $S))) ", 其中" (&>= $n $0) ". 对于" $F "中某个特定的"
      $f ", 这个映射常常记作" (&: $f (&-> (&cm $s_1 $..h $s_n) $s)) ", 其中"
      (&sub (cur0 (&cm $s $s_1 $..h $s_n)) $S) ". 一个" Σ "-代数由一个" $S
      "-种类的非空(载体)集族" (_ (cur0 $A_s) (&in $s $S)) "以及对每个"
      (&in (&: $f (&-> (&cm $s_1 $..h $s_n) $s)) $F) "的一个全函数"
      (&: $f^A (&-> (&cm (_ $A $s_1) $..h (_ $A $s_n)) $A_s))
      "组成. 例如, 在以下OCaml代码中"
      (CodeB "module type NAT = sig
  type nat
  val zero : nat
  val succ : nat -> nat
  val plus : nat -> nat -> nat
end
module Nat : NAT = struct
  type nat = int
  let zero = 0
  let succ x = x + 1
  let plus x y = x + y
end"))
   (P :NAT "是签名, 其种类集合是单元素集" (cur0 $nat) ", 函数符号是"
      (cur0 (&cm $zero $succ $plus)) ". 用Wirsing的记法, 人们会把" :plus "的类型写作"
      (&: $plus (&-> (&cm $nat $nat) $nat)) ". " :Nat "是一个" :NAT
      "-代数, 其载体是OCaml整数的集合. 另见Staton对代数形式体系的扩展 " (Cites 37)
      ", 它允许" (Q "更丰富") "的签名.")
   (P (B "非确定性的定律 (" (Ref "ex-4") ")")
      " 对于非确定性计算, 哪些等式定律应当成立, 是一个相当复杂且有争议的问题, 没有唯一的答案. 网页"
      (Url "http://okmij.org/ftp/Computation/monads.html#monadplus") "讨论了其中的一些复杂之处.")
   (P (B "元理论地表达的有序性 (" (Ref "ex-11") ")")
      " 这个练习邀请大家再次思考整个(排序)计算是如何分布在DSL和元语言之间的. "
      :rId "的类型尤其值得仔细审视, 问问自己" (Code "int list") "和" :ilist_t
      "表示什么, 它们之间有什么区别. 另见" (Ref "ex-18") ".")
   (P (B "如何加速慢排序 (" (Ref "ex-12") ")") " 有一篇论文专门讨论这个: " (Cites 12) ".")
   )))
