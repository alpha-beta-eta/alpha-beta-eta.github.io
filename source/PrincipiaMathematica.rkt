#lang racket
(provide PrincipiaMathematica.html)
(require SMathML)
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
(define (Hat x) (^^ x (Mo "^")))
(define $x^ (Hat $x))
(define $y^ (Hat $y))
(define $hole (bra0 $))
(define $man (Mi "man"))
(define $R:rel (Mo "R" #:attr* '((mathvariant "italic"))))
(define $desc (Mo "&lsquo;" #:attr* '((lspace "0") (rspace "0"))))
(define (PMAll x e) (: (par0 x) $. e))
(define (PMEx x e) (: (par0 (: $exists x)) $. e))
(define (All x e) (: $forall x $. e))
(define $phix (ap $phi $x))
(define $phiy (ap $phi $y))
(define $phia (ap $phi $a))
(define $phix^ (ap $phi $x^))
(define (Is x) (: x (Mtext "受伤了")))
(define PrincipiaMathematica.html
  (TnTmPrelude
   #:title "Principia Mathematica既现代又富有洞见"
   #:css "styles.css"
   (H1. "Principia Mathematica既现代又富有洞见")
   (P "Oleg Kiselyov (okmij.org). 原文标题为" (Q "Principia Mathematica is modern and insightful")
      ", 页面最后更新于2026年8月6日.")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("referential transparency" "引用透明性")
     ("extension / intension" "外延 / 内涵")
     ("extensionality / intensionality" "外延性 / 内涵性")
     ("context" "上下文")
     ("incomplete symbol" "不完全符号")
     ("propositional function" "命题函数")
     ("ambiguous (value, variable)" "不定的(值, 变量)")
     ("apparent variable / real variable" "表面变量 / 真实变量")
     ("bound variable / free variable" "绑定变量 / 自由变量")
     ("schematic variable / assertion" "模式变量 / 断言")
     ("generalization" "概括")
     ("multiplicative axiom" "乘法公理")
     ("witness" "见证")
     ("descriptive function" "摹状函数")
     ("definite description" "限定摹状词")
     ("analytic continuation" "解析延拓"))
    'align "center")
   (H2. "引言" #:id "intro")
   (P "Whitehead和Russell的" (I "Principia Mathematica") "出版于1910年"
      -- "然而它读起来却像一本关于程序设计语言的现代教材. "
      "我发现Principia相当引人入胜, 难以释卷. Principia以深刻的洞见讨论了诸如外延性/内涵性, "
      "引用透明性, 类型这样的现代话题. 它包含了" (Q "定义域") ", " (Q $alpha "重命名")
      "以及现代意义上的" (Q "类型") "或许是最早的提及. 它的" (Q "不完全符号")
      -- "那些只有在上下文中才有意义的符号" -- "预示了延续和控制算子. "
      "它富有洞见地指出, 自由变量与绑定变量, 代换, 抽象以及应用这些概念都来自语言学. "
      "我禁不住觉得Principia中已经包含了" $lambda "演算. 似乎Russell和Whitehead还预示了直觉主义, "
      "例如他们坚持对" (Q "任一") "和" (Q "所有") "使用不同的记号 "
      "(尽管他们承认在他们的理论中这两个概念是等价的).")
   (P "整部Principia非常庞大: 据说这本书以花了一千页来证明" (&= (&+ $1 $1) $2)
      "而闻名. 正如序言所强调的, 书中的证明详尽到了令人痛苦的程度, "
      "以排除证明中用到某个未曾陈述的前提的可能. Principia的目标是提出一套非常基本的概念, "
      "并表明它们, 也只有它们, 就足以支撑整个数学. 如果Principia在今天出版, "
      "所有的证明都会被放进一个附录 (或一个定理证明器) 里. 重要的是基本概念和整体架构"
      -- "其中大部分在序言和第1章中得到了解释.")
   (P "下面是我在阅读Principia第1章时记下的一些笔记, 其中有几条评论是Jacques Carette慷慨提供的.")
   (P (B "版本"))
   (P "当前版本为1.3, 2026年8月.")
   (P (B "参考文献")
      (Ul (Li "Principia Mathematica by Alfred North Whitehead and Bertrand Russell. "
              "Cambridge: University Press, 1910-. "
              (Href "http://name.umdl.umich.edu/AAT3201.0001.001"
                    "http://name.umdl.umich.edu/AAT3201.0001.001")
              ". 完整的扫描文本, 非常感谢The University of Michigan Historical Mathematics Collection.")
          (Li "Linsky, Bernard. The Notation in Principia Mathematica. "
              "The Stanford Encyclopedia of Philosophy (Summer 2026 Edition), "
              "Edward N. Zalta &amp; Uri Nodelman (eds.). "
              (Href "https://plato.stanford.edu/archives/sum2026/entries/pm-notation/"
                    "https://plato.stanford.edu/archives/sum2026/entries/pm-notation/"))))
   (H2. "引用透明性, 外延性" #:id "extensionality")
   (P "Principia第8页或许是数学文献中第一次提到内涵和外延, 以及现在所谓的"
      (Q "引用透明性") ": " (Q "若" (&equiv $p $q) ", 我们就会有" (&equiv (app $f $p) (app $f $q)))
      ". 这里" (app $f $p) "是一个包含另一个命题" $p "的命题. 用现代的术语来说, 我们会把" $f
      "称为一个上下文, 记作" (: $C $hole) ", 并说若" (&equiv $p $q) "则"
      (&equiv (: $C (bra0 $p)) (: $C (bra0 $q)))
      ", 这正是引用透明的上下文的常见表述. 这一页接着给出了一个非引用透明的上下文的例子"
      (Q "A相信" $p) ": 这个命题的意义会随着" $p
      "被替换为等价的命题而变化. 这个例子透露了这一概念的来源: 它来自语言学, 具体而言, "
      "来自Frege的工作 (一个脚注中提到了他). 书中说" (Q "数学总是关心外延而非内涵")
      ". (又一次借用了Frege的术语, 不过是英译的.)")
   (H2. "定义: 只是排版上的便利, 却又至关重要" #:id "defn")
   (P "在第12页, 书中说定义只是排版上的便利. 另一方面, 定义又至关重要, 因为它们表明了意图."
      (Blockquote
       (P "…定义并不是我们的主题的一部分, 严格说来, 只是排版上的便利.… "
          "尽管定义在理论上是多余的, 但它们所传达的信息却常常比使用它们的命题中所包含的信息更为重要. "
          "… 定义的集合体现了我们对主题的选择, 以及我们对什么最为重要的判断. "
          "其次, … 定义包含了对一个常见观念的分析, 因此可能表达了一个显著的进步.")))
   (H2. "命题函数: " $lambda "演算的先声" #:id "propfn")
   (P "第15页引入了" (Q "命题函数") ", 也就是现在所说的" $lambda
      "项. 请从这一页上的贯穿始终的例子亲自看一看."
      (Blockquote
       (P (Q (Is $x)) " [称为不定的] 在我们确定" $x "是谁之前, 实际上根本没有作出任何断言. "
          "然而, 由于不定的变量" $x "所保留的个体性, 它是一个不定的例子, "
          "取自这样一个命题的集合: 通过给" (Q (Is $x)) "中的" $x
          "以一切可能的确定 (这些确定产生一个或真或假的命题) 而得到的那些命题.")))
   (P "作者们接着为这个" (Q "命题函数") "引入了记号: " (Q (Is $x^))
      ". 尽管在同一上下文中出现的" (Q (Is $x)) "和" (Q (Is $y)) "可以区分, 但"
      (Q (Q (Is $x^)) "和" (Q (Is $y^)) "在意义上毫无区别")
      ". 这一段的结论是: " (Q "更一般地, " $phix "是命题函数" $phix^ "的一个不定值, 而当用一个确定的意谓"
                                $a "代换" $x "时, " $phia "是" $phix^ "的一个确定的值.")
      " 这样我们就有了: 自由变量, 绑定变量, 代换以及" $alpha "等价.")
   (P "变量这个话题在第17页关于量化公式的讨论中再次出现:"
      (Blockquote
       (P "符号" (Q (PMAll $x $phix)) " [用现代记号写作" (All $x (app $phi $x)) "] "
          "表示一个确定的命题, 并且当" (Q (PMAll $x $phix)) "和" (Q (PMAll $y $phiy))
          "出现在同一上下文中时, 它们在意义上没有区别. "
          "… 符号" (Q (PMAll $x $phix)) "与符号" (integral $a $b (app $phi $x) $x)
          "有某种类比, 因为在这两种情形中, 表达式都不是" $x "的函数. … 出现在"
          (Q (PMAll $x $phix)) "或" (Q (PMEx $x $phix)) "中的" $x "被称为 (沿用Peano的说法) "
          "一个" (Q "表面变量") ".")))
   (P "这一页随后又引入了变量作用域的概念.")
   (P "Principia所说的" (Q "表面变量") "是现代术语中的绑定变量; " (Q "真实变量")
      "现在则称为自由变量. 用定积分的例子来说明绑定变量和" $alpha
      "等价, 令人印象深刻. 这也表明" $lambda "演算有着悠久的谱系. 我禁不住要赞叹Leibniz的洞见.")
   (H2. "任一与所有: 直觉主义的一瞥" #:id "anyall")
   (P "Principia的第18页和第19页讨论的是现在所说的模式变量和模式断言, 其形式为"
      (: $vdash (ap $f $x)) "."
      (Blockquote
       (P "当我们断言某个包含真实变量的东西时, 例如"
          (: $vdash (&= $x $x))
          ", 我们是在断言命题函数的" (Em "任一") "值. "
          "当我们断言某个包含表面变量的东西时, 例如"
          (: $vdash (PMAll $x (&= $x $x)))
          " [用现代记号即" (: $vdash (All $x (&= $x $x))) "], "
          "我们是在断言所讨论的命题函数的 ... " (Em "所有") "值. "
          "显然, 只有当" (Em "所有") "值都为真时, 我们才能断言" (Q (Em "任一") "值")
          "; 因为否则, 由于变量的值仍有待确定, 它就可能被如此确定以致给出一个假命题. "
          "因此在上面的例子中, 既然我们有" (: $vdash (&= $x $x))
          ", 我们就可以推出" (: $vdash (PMAll $x (&= $x $x))) ".")))
   (P "作者们接着引入了现在所说的概括, 或者说" $forall "引入. "
      "{译注: 原文此处写作" (Q "of " (Mo "&forall;") "-introduction") ", 应为" (Q "or") "的笔误.} "
      "(第20页引入了它的逆, 即" $forall "消去, 或者用Principia的话来说, "
      (Q "对所有成立的, 对任一也成立") ".)")
   (P "尽管在Principia的逻辑 [后来被提炼为现在所谓的一阶逻辑] 中, 模式公式 (任一) "
      "与相应的全称量化公式是等价的, 作者们仍然希望把这两个概念区分开来."
      (Blockquote
       (P "数学中的普通公式都包含这样的 [真实变量] 断言; 例如"
          (&= (&+ (ap (^ $sin $2) $x) (ap (^ $cos $2) $x)) $1)
          "既不断言该公式的这个或那个特例, 也不断言该公式对" $x "的" (Em "所有")
          "可能的值都成立, 尽管它等价于后一个断言; 它只是断言该公式成立, 而让" $x
          "完全不确定; 它能够合法地这样做, 是因为无论" $x "如何确定, 得到的都是一个真命题.")))
   (H2. "直觉主义的存在观" #:id "exist")
   (P "在第20页, Principia在描述了" $exists "引入"
      (: $vdash (&sup $phiy (PMEx $x $phix)))
      "之后说: {译注: 原文此处把蕴涵符号写作" (Mo "&sub;")
      ", 应为笔误; Principia中的蕴涵符号是" $sup ".}"
      (Blockquote
       (P "上述命题给出了在实践中证明存在定理的唯一方法: 我们总是必须找到某个特定的" $y
          ", 使得" $phiy "成立, 并由此推出" (PMEx $x $phix)
          ". 如果我们假定所谓的乘法公理, 或者Zermelo所提出的等价公理, "
          "那么在一类重要的情形中, 它会给出一个找不到任何特定的真实例的存在定理. "
          "{译注: 原文此处把Zermelo误拼为Zermello.}")))
   (P "因此, 对于Russell和Whitehead来说, 证明存在定理的" (Q "实践中唯一的方法")
      "是展示一个见证. 他们或许是不自觉地采取了直觉主义的, 甚至是构造主义的观点. "
      "而这是在1910年出版的...")
   (P "Jacques Carette指出, Brouwer大约在同一时期也在发表文章. "
      "(不过必须说, Brouwer那时的著述对数学家而言几乎无法理解. "
      "直觉主义与经典数学之争实际上是从Hermann Weyl开始的.) "
      "Jacques还进一步指出, 这种构造主义的某些方面可以追溯到30年前的Kronecker.")
   (H2. "类型" #:id "types")
   (P "在第21页, 作者们断言了一个命题 (用现代记号写作)"
      (MB (: $vdash (&rArr (&conj (All $x (app $phi $x)) (All $x (app $psi $x)))
                           (All $x (&conj (app $phi $x) (app $psi $x))))))
      "之后写道" (Q "这要求" $phi "和" $psi "应当是接受同一" (Em "类型")
                    "的变目的函数. (我们将在后面解释这一要求.)")
      " 多么现代! 这或许是" (Q "类型") "一词第一次在如今程序设计中如此常见的意义上被使用.")
   (H2. "集合成员关系的起源" #:id "inset")
   (P "在第26页, 作者们指出, 集合成员关系的符号实际上是希腊字母" $epsilon ", 即单词ἐστί的首字母"
      -- "根据与俄语的类比, 我猜它的意思是" (Q "是") ". 所以" (&in $x $man)
      "字面上的意思就是" (Q $x "是一个人 (man)")
      ". (我并不是说Principia首先提出了这个记号. 它在当时已经确立了.)")
   (H2. "摹状函数" #:id "descr")
   (P "第33页或许是第一次给出现代的函数定义, 把函数定义为二元关系的一种特殊形式: "
      "任何二元关系" $R "都诱导出一个函数" (: $R $desc $y) ", 即使得" (: $x $R:rel $y)
      "成立的唯一的" $x ". 对" $R "不施加任何限制; 不过, 后来引入了" (Q "定义域")
      ", 它是那些恰好只存在一个" $x "使得" (: $x $R:rel $y) "成立的" $y
      "所组成的类. 因此, 一个一对多的关系确实定义了一个函数, 其定义域为空.")
   (P "Principia把这种由二元关系诱导的函数称为" (Q "摹状函数")
      " (现在常称为" (Q "限定摹状词") "). 这个名称和阐述沿袭了Russell五年前 "
      "(在他著名的论文" (Q "On denoting") ", Mind 14(4), 1905中) "
      "所发展的关于自然语言中摹状词的理论.")
   (P "Jacques Carette指出, Principia早在1910年就预见到了" (Q "限定摹状词")
      "与" (Q "显式函数") "之间的区别, 因为数学中当时已经有这方面的例子. "
      (Q "解析延拓是数学中那些具有函数性但并不是一个" (Em "函数")
         "的过程之一, 因为它涉及一定程度的选择."))
   (P (B "参考文献")
      (Ul (Li "Ludlow, Peter. Descriptions. The Stanford Encyclopedia of Philosophy "
              "(Winter 2023 Edition), Edward N. Zalta &amp; Uri Nodelman (eds.). "
              (Href "https://plato.stanford.edu/archives/win2023/entries/descriptions/"
                    "https://plato.stanford.edu/archives/win2023/entries/descriptions/"))))
   ))
