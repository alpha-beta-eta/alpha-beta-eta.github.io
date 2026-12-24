#lang racket
(provide user_defined_effects_p4)
(require SMathML "user_defined_effects_defs.rkt")
;local notation
(define $M:t (Tl $M))
(define $N:t (Tl $N))
(define $P:t (Tl $P))
(define $X:t (Tl $X))
(define $E:t (Tl $E))
(define $A:t (Tl $A))
(define $C:t (Tl $C))
(define $x:t (Tl $x))
(define Γ:t (Tl Γ))
(define (TJ G E P X) (: G (_ $vdash E) P $: X))
(define (Forall vs . body) (: $forall (apply &cm vs) $. (apply : body)))
(define (Exists vs . body) (: $exist (apply &cm vs) $. (apply : body)))
(define (Ands . x*) (apply &conj (map par0 x*)))
;figure 20: size of the formalisation
(define (LRow label n [total #f])
  (Tr (Td label) (Td (or total "")) (Td #:attr* '((style "text-align: right")) n)))
(define fig20
  (CTable
   (Tr (Td (B "规约")) (Td "") (Td ""))
   (Tr (Td #:attr* '((style "padding-left: 1em")) "自动生成的 (模板代码行数)") (Td "") (Td ""))
   (LRow (Span #:attr* '((style "padding-left: 2em")) "演算") "892" "4 × 223")
   (LRow (Span #:attr* '((style "padding-left: 2em")) "翻译") "444" "6 × 74")
   (Tr (Td #:attr* '((style "padding-left: 1em")) "手工编写的") (Td "") (Td ""))
   (LRow (Span #:attr* '((style "padding-left: 2em")) "演算") "224")
   (LRow (Span #:attr* '((style "padding-left: 2em")) "翻译") "292")
   (LRow "" "1,852" "小计")
   (Tr (Td (B "证明")) (Td "") (Td ""))
   (LRow (Span #:attr* '((style "padding-left: 1em")) "引理") "465")
   (LRow (Span #:attr* '((style "padding-left: 1em")) "安全性") "351")
   (LRow (Span #:attr* '((style "padding-left: 1em")) "无类型翻译的正确性") "1,392")
   (LRow (Span #:attr* '((style "padding-left: 1em")) (Span "对" (Tr: DEL MON) "的类型保持")) "544")
   (LRow "" "2,752" "小计")
   (LRow "" (B "4,604") (B "总计"))))
(define (Ref: . x*) (apply Li x*))
(define user_defined_effects_p4
  (list
   (H2. "Abella使用经验报告" #:id "sec-abella")
   (P "我们已经在Abella证明助手 (Gacek, 2008) 中机械化了每个演算的安全性证明 ("
      (Ref "thm-mam-safety") ", " (Ref "thm-eff-safety") ", " (Ref "thm-mon-safety") ", "
      (Ref "thm-del-safety") "), 以及所有翻译的正确性定理 (" (Ref "thm-del-mon") ", "
      (Ref "thm-del-mon-typed") ", " (Ref "thm-mon-del") ", " (Ref "thm-del-eff") ", "
      (Ref "thm-eff-del") ", " (Ref "thm-mon-eff") ", " (Ref "thm-eff-mon")
      "). 此外, 我们还机械化了" (Ref "sec-mon-del-alt") "和" (Ref "sec-eff-del-alt")
      "中描述的两个替代翻译的正确性证明.")
   (P "我们此前已经有过使用Twelf中简洁的高阶抽象句法 (HOAS) 编码的积极经验 (Bauer &amp; Pretnar, 2014; "
      "Kammar &amp; Pretnar, 2017), 因此在这项开发中采用同样的方法是合理的, 尤其是考虑到我们所研究的编程抽象中有大量的绑定. "
      (Ref "fig-20") "证实了这一点, 因为即使有那么多重复, 规约和证明在规模上都是合理的. "
      "我们选择Abella, 是因为除了HOAS之外, 它还提供了一个用于交互式构造证明的简单策略语言, "
      "并允许人们用带等词的一阶逻辑来书写命题. 这与Twelf不同, 在Twelf中证明项是手工构造的, "
      "而定理相当于" (: $forall $exist) "-命题的输入类型与输出类型之间的全关系的存在性.")
   ((Figure* #:id "fig-20")
    "Abella形式化的规模, 以代码行数 (LoC) 计."
    fig20)
   (P "总的来说, Abella的使用体验是愉快的. 我们设法发现了逻辑编程引擎中的一个bug {原注: "
      (Href "https://github.com/abella-prover/abella/issues/107" "https://github.com/abella-prover/abella/issues/107")
      "}, 但它很快就得到了解决. 我们对Abella未来版本的愿望清单上排在首位的是对策略自动化的支持, "
      "因为我们的证明中有相当大的一部分是例行的归纳证明. 事实上, 如果有一个尝试对所有子目标使用同一策略的构造 "
      "(如Coq中那样), 许多证明就已经会短得多. 一个较小的改进是类似于Twelf中" (Code "%abbrev")
      "的缩写机制, 它将允许我们透明地用单个项来标注效应构造的相当庞大的翻译.")
   (P (B "在形式化多个演算时避免样板代码.") " 由于我们要比较不同的演算, 我们的规约为每个演算使用单独的句法种类. "
      "每个演算都有相当多不同的种类: 效应, 值类型, 计算类型, 值, 计算和上下文. "
      "此外, 变体还需要计算列表和值类型列表的辅助种类. 最后, 我们需要每个类型种类的种类判断, "
      "每个项种类的类型判断, 以及每个种类和每对演算的翻译关系. 这些演算共享大多数构造和判断, "
      "而宏翻译大多是平凡的, 因此所列出的规约中有很多是样板代码. 为了减少它, 我们使用了两种机制. "
      "首先, 一个简单的Python脚本为一个演算和一个翻译定义实例化一个模板. 其次, 我们没有修改生成的文件, "
      "而是使用了Abella的规约累积机制, 它使我们能够在一个导入自动生成文件的单独文件中提供规约的额外部分. "
      "这样, 当基础演算改变时, 生成的文件可以毫无问题地被替换. 扩展机制运作良好. "
      "它允许人们导入多个这样的签名, 而Abella会追踪它们在共同的定义上是否全都一致.")
   (P (B "翻译的编码.") " Abella没有函数定义, 我们把类型翻译和项翻译形式化为关系. 因此, 我们把形如"
      (&==> (&~> $M $N) (&~>c+ $M:t $N:t)) "的命题形式化为:"
      (MB (: (Forall (list $M $N $M:t)) $quad
             (&==> (par0 (&conj (&~> $M $N) (&->trans $M $M:t)))
                   (: $exist $N:t $. (par0 (&conj (&->trans $N $N:t) (&~>c+ $M:t $N:t))))))))
   (P "在一个包含归纳类型的证明助手 (例如Coq或Agda) 中, 翻译的存在性可以通过对" $M
      "的结构作归纳来证明. 在只提供对关系的归纳的Abella中, 人们需要在项上定义一个追踪其结构的辅助谓词 "
      "(Baelde et al., 2014, 第21页). 在我们的情形中, " $N:t "的存在性也可以通过对关系" (&~> $M $N)
      "作归纳来证明, 因此我们不必修改定理的陈述.")
   (P (B "类型的种类良好性.") " 对我们先前的机械化 (Forster et al., 2017) 最重要的扩展是"
      (Ref "thm-del-mon-typed") "的证明, 即" DEL "中的一个良类型短语" (Cj Θ Γ $E $P $X) "蕴涵"
      MON "中的" (Cj Θ Γ:t $E:t $P:t $X:t) ". 同样, 人们可以通过对类型推导作归纳来证明" $P:t
      "存在, 而对于类型, 效应和环境, 我们又需要一个归纳关系, 它相当于种类良好关系, 我们现在把它包含进来了. "
      "为了把开销降到最低, 这是通过把每个类型判断一分为二来实现的: 一个陈述类型规则通常的条件, "
      "另一个要求第一个判断以及所涉及的所有类型都是种类良好的. 这一改变确实破坏了我们之前所有的安全性证明, "
      "不过借助一个好的文本编辑器, 重写证明是直接的. 在一个带有归纳定义类型的证明助手中, "
      "我们本可以通过对它们的结构作归纳来解决问题, 但当转向一个多态类型系统时, 这种做法会迅速失效, "
      "因为在那里种类良好性并不平凡.")
   (P (B "环境的翻译.") " 遵循HOAS方法, 值环境在Abella中通过为新鲜的值项假设类型判断来编码. 例如, "
      (Cj Θ (: $x $: $A) $E $M $C) "是这样给出的: 陈述对于任何新鲜的值" $x ", 计算" (Ap $M $x)
      " (回忆在HOAS中, 带有一个自由变量的项用一个项抽象来表示) 在" $x "具有类型" $A "的假设下具有类型" $C
      ". 类型环境" Θ "通过假设适当的新鲜类型来隐式地编码. 关于这类判断的定理通过一个辅助谓词给出, "
      "它限制了可能的假设的形式 (Baelde et al., 2014, 第40页).")
   (P "为了翻译环境, 我们需要一个新鲜的值" $x:t "以及三个带有同步假设的判断 (Baelde et al., 2014, 第75页): "
      "首先, 我们像之前一样要求" (Ap $M $x) "在假设" (: $x $: $A) "下具有类型" $C
      "; 接着, 我们类似地要求" (Ap $M:t $x:t) "在假设" (: $x:t $: $A:t) "下具有类型" $C:t
      "; 最后, 我们要求在假设" (&->trans $x $x:t) "下有" (&->trans (Ap $M $x) (Ap $M:t $x))
      ". (通过从属关系, Abella可以推断出" $M:t "不可能依赖于" $x ", 因为它们属于不同的句法种类.) "
      "由于Abella中的新鲜值用名义常量表示, 存在无穷多个新鲜值" $x:t "可以作为" $x
      "的翻译. 这破坏了" (Ref "thm-del-mon-typed") "的显然的归纳证明, 后者用关系写出来是:"
      (MB (Lines (: (Forall (list Γ $E $P $X)) (par0 (TJ Γ $E $P $X)) $==>)
                 (Ind 2 (: (Exists (list Γ:t $E:t $P:t $X:t))
                           (Ands (&->trans Γ Γ:t) (&->trans $E $E:t) (&->trans $P $P:t) (&->trans $X $X:t)
                                 (TJ Γ:t $E:t $P:t $X:t)))))))
   (P "原因在于每个归纳假设" (Cj Θ (_ Γ $i) (_ $E $i) (_ $P $i) (_ $X $i)) "都给出一个不同的翻译"
      (_ Γ:t $i) ". 一个变通办法是先证明"
      (MB (Lines (: (Forall (list Γ $E $P $X Γ:t)) (Ands (TJ Γ $E $P $X) (&->trans Γ Γ:t)) $==>)
                 (Ind 2 (: (Exists (list $E:t $P:t $X:t))
                           (Ands (&->trans $E $E:t) (&->trans $P $P:t) (&->trans $X $X:t)
                                 (TJ Γ:t $E:t $P:t $X:t))))))
      "然后单独证明每个种类良好的环境" Γ "都有一个合适的翻译" Γ:t ", 并诉诸种类良好性.")
   (H2. "结论与未来工作" #:id "sec-conclusion")
   (P "我们给出了一族统一的形式演算, 它们表达了用户定义效应的常见抽象: 效应处理器 (" EFF "), 单子反射 ("
      MON ") 和定界控制 (" DEL "), 以及它们的自然类型与效应系统. 我们用这些演算形式化地分析了这些抽象的相对表达力. "
      "在不考虑类型时, 效应处理器, 单子反射和定界控制具有等价的表达力. 然而, 无论是单子反射还是定界控制, "
      "都不能在保持可类型化性的同时宏表达效应处理器. 我们在Abella证明助手中形式化了我们工作中更偏句法的方面, "
      "并使用集合论指称语义建立了不可表达性结果.")
   (P "我们的工作已经结出了出人意料, 但并非完全不出所料的果实. 通过把我们从效应处理器到定界延续的翻译与定界延续的CPS翻译复合起来, "
      "Hillerström et al. (2017) 推导出了效应处理器的一个CPS翻译, 然后他们以此为基础进行了一个实现.")
   (P "进一步的工作有很多. 我们希望扩展每个类型系统, 直到每个翻译都保持可类型化性. 我们猜想, 给" EFF
      "添加多态运算, 给" MON "添加数据类型多态, 并给" DEL "添加一种合适形式的回答类型多态, "
      "将使得在每一对演算之间存在有类型的宏变换. 我们有理由相信这应当会成功, 因为Piróg et al. (2019) "
      "最近已经对" EFF "和" DEL "的按值调用类似物分别用多态运算和一种新形式的回答类型多态扩展后的版本证明了这样的对应. "
      "他们的演算还包括其他特性, 包括Leijen (2017) 风格的行多态效应类型系统, 支持重复的效应标签和效应子类型.")
   (P "我们也对分析这些抽象之间的" (Em "全局") "翻译感兴趣. 特别是, 虽然" MON "和" DEL
      "允许反射/shift出现在一段代码内部的任何地方, 但在实践中, 库的设计者会用反射/shift定义一组固定的原语, "
      "并且只把这些原语暴露给用户. 这一观察提示了这样一些演算: 在其中每个具体化/reset都伴随着这组固定原语的声明. "
      "我们猜想, " MON "和" DEL "可以通过一个到相应受限演算的全局翻译被严格地模拟, "
      "并且这些受限演算可以在保持可类型化性的同时被宏翻译到" EFF
      ". 这样的两阶段翻译将给出一个更深层的理由, 说明为什么如此多通常用于单子反射和定界控制的例子可以直接用效应处理器重写. "
      "其他的全局预处理也可能消除我们翻译中的管理性归约, 并建立严格的模拟.")
   (P "我们希望我们所分析的这些基本演算能为系统性的进一步研究奠定基础. 支持回答类型修改 (Asai, 2009; Kobori et al., 2016) "
      "可以为效应处理器和单子反射的更有表达力的类型系统设计提供参考, 并刻画类型状态 (Atkey, 2009) 和会话类型 (Kiselyov, 2016). "
      "在实践中, 效应系统常常用子效应或效应多态加以扩展 (Lucassen &amp; Gifford, 1988; Bauer &amp; Pretnar, 2014; Pretnar, 2014; "
      "Hillerström &amp; Lindley, 2016; Leijen, 2017; Lindley et al., 2017; Saleh et al., 2018). "
      "在这些之上, 我们再加上效应转发 (Kammar et al., 2013) 和变基 (Filinski, 2010).")
   (P "最近的工作 (Inostroza &amp; van der Storm 2018, Brachthäuser et al. 2019, 未发表的草稿 {原注: "
      "Brachthäuser, J. I., Schuster, P., &amp; Ostermann, K. (2019). " (I "Effekt: Type- and effect-safe, extensible effect handlers in Scala")
      ". 未发表的草稿. 可从以下地址获得: "
      (Href "http://ps.informatik.uni-tuebingen.de/publications/brachthaeuser19effekt/"
            "http://ps.informatik.uni-tuebingen.de/publications/brachthaeuser19effekt/")
      ".}, Zhang &amp; Myers 2019) 探索了效应处理器的其他表述, 它们与面向对象编程模型有着密切的联系. "
      "我们希望应用我们的方法来研究这些替代表述的相对表达力. 受Bračevac et al. (2018) "
      "把效应处理器与隐式参数联系起来的建议的启发, Brachthauser &amp; Leijen (2019) 最近提出了用户定义效应的另一个基础. "
      "他们用隐式函数和隐式控制扩展了一个动态绑定演算. 遵循我们的做法, 他们给出了效应处理器与他们的动态绑定演算之间双向的宏翻译.")
   (P "我们采取的是编程语言设计者的视角, 即决定选择哪种编程抽象来表达用户定义效应. 相比之下, Schrijvers et al. (2019) "
      "采取的是某一特定编程语言 (Haskell) 的库设计者的视角, 并把基于单子的库所提供的抽象与效应处理器所提供的抽象进行比较. "
      "他们论证了, 这两种库通过Haskell的类型类机制在用户定义效应上收敛到同一个接口.")
   (P "相对表达力结果是微妙的, 而那些难以建立的潜在负面结果使之成为一条有风险的研究路线. "
      "我们认为指称模型为建立这类不可表达性结果提供了一种卓有成效的方法. "
      "把我们的工作与Laird的工作 (2002, 2013, 2017) 联系起来会很有意思, 他使用博弈语义分析了控制算子和异常的各种组合构成的层级的宏表达力, "
      "特别是使用这类指称技术证明了某些组合无法宏表达其他组合. "
      "我们希望应用类似的技术来比较局部效应 (例如ML风格的引用单元) 与效应处理器的表达力.")
   (H2 "致谢")
   (P "这项工作得到了以下资助的支持: 欧洲研究理事会资助项目" (Q "events causality and symmetry—the next-generation semantics")
      ", 牛津大学贝利奥尔学院职业发展奖学金, 英国皇家学会大学研究奖学金, 以及英国工程与自然科学研究理事会资助项目EP/H005633/1 "
      (Q "Semantic Foundations for Real-World Systems") ", EP/K034413/1 "
      (Q "From Data Types to Session Types—A Basis for Concurrency and Distribution") "和EP/N007387/1 "
      (Q "Quantum computation as a programming language") ". 本材料基于美国空军科学研究办公室资助编号FA9550-17-1-0326支持的工作. "
      "我们感谢Bob Atkey, Andrej Bauer, Paul Downen, Marcelo Fiore, Tamara von Glehn, Mathieu Huot, Oleg Kiselyov, "
      "Daan Leijen, Craig McLaughlin, Kayvan Memarian, Sean Moss, Alan Mycroft, Ian Orton, Hugo Paquet, Jean Pichon-Pharabod, "
      "Matthew Pickering, Didier Remy, Reuben Rowe, Philip Saville, Filip Sieczkowski, Ian Stark, Sam Staton, Philip Wadler, "
      "Jeremy Yallop以及匿名审稿人提供的有益建议和讨论.")
   (H2 "参考文献")
   (Ul
    (Ref: "Asai, K. (2009) On typing delimited continuations: three new solutions to the printf problem. "
          (I "Higher-Order Symb. Comput.") " 22(3), 275–291.")
    (Ref: "Asai, K. &amp; Kameyama, Y. (2007) Polymorphic delimited continuations. In "
          (I "Programming Languages and Systems") ", Shao, Z. (ed). Berlin, Heidelberg: Springer, pp. 239–254.")
    (Ref: "Atkey, R. (2009) Parameterised notions of computation. " (I "J. Funct. Program.") " 19(3–4), 335–376.")
    (Ref: "Baelde, D., Chaudhuri, K., Gacek, A., Miller, D., Nadathur, G., Tiu, A. &amp; Wang, Y. (2014) "
          "Abella: a system for reasoning about relational specifications. " (I "J. Form. Reason.") " 7(2), 1–89.")
    (Ref: "Barr, M. &amp; Wells, C. (1985) " (I "Toposes, Triples, and Theories")
          ". Grundlehren der mathematischen Wissenschaften. Springer-Verlag.")
    (Ref: "Bauer, A. &amp; Pretnar, M. (2014) An effect system for algebraic effects and handlers. "
          (I "Log. Methods Comput. Sci.") " 10(4), 29 pages.")
    (Ref: "Bauer, A. &amp; Pretnar, M. (2015) Programming with algebraic effects and handlers. "
          (I "J. Logical Alg. Methods Program.") " 84(1), 108–123. Special Issue: Domains X, "
          "International workshop on Domain Theory and applications, Swansea, er 5–7, 2011. "
          "{译注: 原文如此, " (Q "er 5–7") "应为" (Q "September 5–7") ".}")
    (Ref: "Brachthauser, J. &amp; Leijen, D. (2019) Programming with Implicit Values, Functions, and Control "
          "(or, Implicit Functions: Dynamic Binding with Lexical Scoping). Technical Report MSR-TR-2019-7. Microsoft.")
    (Ref: "Brady, E. (2013) Programming and reasoning with algebraic effects and dependent types. In "
          (I "Proceedings of the 18th ACM SIGPLAN International Conference on Functional Programming")
          ". ICFP'13. New York, NY, USA: ACM, pp. 133–144.")
    (Ref: "Bračevac, O., Amin, N., Salvaneschi, G., Erdweg, S., Eugster, P. &amp; Mezini, M. (2018) "
          "Versatile event correlation with algebraic effects. " (I "Proc. ACM Program. Lang.") " 2(ICFP), 67:1–67:31.")
    (Ref: "Bulwahn, L., Krauss, A., Haftmann, F., Erkök, L. &amp; Matthews, J. (2008). "
          "Imperative functional programming with Isabelle/HOL. In " (I "Theorem Proving in Higher Order Logics")
          ", Mohamed, O. A., Muñoz, C., &amp; Tahar, S. (eds). Berlin, Heidelberg: Springer, pp. 134–149.")
    (Ref: "Danvy, O. (2006) " (I "An Analytical Approach to Programs as Data Objects")
          ". DSc dissertation, Department of Computer Science, University of Aarhus.")
    (Ref: "Danvy, O. &amp; Filinski, A. (1989) " (I "A Functional Abstraction of Typed Contexts")
          ". Technical Report 89/12. DIKU.")
    (Ref: "Danvy, O. &amp; Filinski, A. (1990) Abstracting control. In "
          (I "Proceedings of the 1990 ACM Conference on LISP and Functional Programming")
          ". LFP'90. New York, NY, USA: ACM, pp. 151–160.")
    (Ref: "Doczkal, C. (2007) " (I "Strong Normalization of CBPV") ". Technical Report, Saarland University.")
    (Ref: "Doczkal, C. &amp; Schwinghammer, J. (2009) Formalizing a strong normalization proof for moggi's computational "
          "metalanguage: a case study in Isabelle/HOL-nominal. In "
          (I "Proceedings of the Fourth International Workshop on Logical Frameworks and Meta-Languages: Theory and Practice")
          ". LFMTP'09. New York, NY, USA: ACM, pp. 57–63.")
    (Ref: "Felleisen, M. (1991) On the expressive power of programming languages. "
          (I "Sci. Comput. Program.") " 17(1), 35–75.")
    (Ref: "Felleisen, M. &amp; Friedman, D. P. (1987) A reduction semantics for imperative higher-order languages. In "
          (I "PARLE Parallel Architectures and Languages Europe")
          ", de Bakker, J. W., Nijman, A. J. &amp; Treleaven, P. C. (eds). Berlin, Heidelberg: Springer, pp. 206–223.")
    (Ref: "Felleisen, M., Wand, M., Friedman, D. &amp; Duba, B. (1988) Abstract continuations: a mathematical semantics "
          "for handling full jumps. In " (I "Proceedings of the 1988 ACM Conference on LISP and Functional Programming")
          ". LFP'88. New York, NY, USA: ACM, pp. 52–62.")
    (Ref: "Filinski, A. (1994) Representing monads. In "
          (I "Proceedings of the 21st ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages")
          ". POPL'94. New York, NY, USA: ACM, pp. 446–457.")
    (Ref: "Filinski, A. (1996) " (I "Controlling Effects")
          ". PhD thesis, School of Computer Science, Carnegie Mellon University, Pittsburgh, Pennsylvania.")
    (Ref: "Filinski, A. (1999) Representing layered monads. In "
          (I "Proceedings of the 26th ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages")
          ". POPL'99. New York, NY, USA: ACM, pp. 175–188.")
    (Ref: "Filinski, A. (2010) Monads in action. In "
          (I "Proceedings of the 37th Annual ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages")
          ". POPL'10. New York, NY, USA: ACM, pp. 483–494.")
    (Ref: "Forster, Y. (2016) " (I "On the Expressive Power of Effect Handlers and Monadic Reflection")
          ". Technical Report, University of Cambridge.")
    (Ref: "Forster, Y., Kammar, O., Lindley, S. &amp; Pretnar, M. (2017) On the expressive power of user-defined effects: "
          "effect handlers, monadic reflection, delimited control. " (I "Proc. ACM Program. Lang.") " 1(ICFP), 13:1–13:29.")
    (Ref: "Forster, Y., Schäfer, S., Spies, S. &amp; Stark, K. (2019) Call-by-push-value in Coq: operational, equational, "
          "and denotational theory. In "
          (I "Proceedings of the 8th ACM SIGPLAN International Conference on Certified Programs and Proofs")
          ". CPP 2019. New York, NY, USA: ACM, pp. 118–131.")
    (Ref: "Gacek, A. (2008) The Abella interactive theorem prover (system description). In "
          (I "Automated Reasoning") ", Armando, A., Baumgartner, P. &amp; Dowek, G. (eds). Berlin, Heidelberg: Springer, pp. 154–161.")
    (Ref: "Gacek, A. (2009) " (I "A Framework for Specifying, Prototyping, and Reasoning about Computational Systems")
          ". PhD thesis, University of Minnesota.")
    (Ref: "Hermida, C. (1993) " (I "Fibrations, Logical Predicates and Related Topics")
          ". PhD thesis, University of Edinburgh.")
    (Ref: "Hillerström, D. &amp; Lindley, S. (2016) Liberating effects with rows and handlers. In "
          (I "Proceedings of the 1st International Workshop on Type-Driven Development")
          ". TyDe 2016. New York, NY, USA: ACM, pp. 15–27.")
    (Ref: "Hillerström, D., Lindley, S., Atkey, R. &amp; Sivaramakrishnan, K. C. (2017) Continuation Passing style for "
          "effect handlers. In " (I "2nd International Conference on Formal Structures for Computation and Deduction (FSCD 2017)")
          ", Miller, D. (ed). Leibniz International Proceedings in Informatics (LIPIcs), vol. 84. Dagstuhl, Germany: "
          "Schloss Dagstuhl–Leibniz-Zentrum fuer Informatik, pp. 18:1–18:19.")
    (Ref: "Hutton, G. &amp; Meijer, E. (1998) Monadic parsing in Haskell. " (I "J. Funct. Program.") " 8(4), 437–444.")
    (Ref: "Inostroza, P. &amp; van der Storm, T. (2018) JEff: objects for effect. In "
          (I "Proceedings of the 2018 ACM SIGPLAN International Symposium on New Ideas, New Paradigms, and Reflections on Programming and Software")
          ". Onward! 2018. New York, NY, USA: ACM, pp. 111–124.")
    (Ref: "Kammar, O. (2014) " (I "An Algebraic Theory of Type-and-Effect Systems")
          ". PhD thesis, University of Edinburgh.")
    (Ref: "Kammar, O., Lindley, S. &amp; Oury, N. (2013) Handlers in action. In "
          (I "Proceedings of the 18th ACM SIGPLAN International Conference on Functional Programming")
          ". ICFP'13. New York, NY, USA: ACM, pp. 145–158.")
    (Ref: "Kammar, O. &amp; McDermott, D. (2018) Factorisation systems for logical relations and monadic lifting in "
          "type-and-effect system semantics. " (I "Electron. Notes Theor. Comput. Sci.")
          " 341, 239–260. Proceedings of the Thirty-Fourth Conference on the Mathematical Foundations of Programming "
          "Semantics (MFPS XXXIV).")
    (Ref: "Kammar, O. &amp; Plotkin, G. D. (2012) Algebraic foundations for effect-dependent optimisations. In "
          (I "Proceedings of the 39th Annual ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages")
          ". POPL'12. New York, NY, USA: ACM, pp. 349–360.")
    (Ref: "Kammar, O. &amp; Pretnar, M. (2017) No value restriction is needed for algebraic effects and handlers. "
          (I "J. Funct. Program.") " 27, e7.")
    (Ref: "Katsumata, S. (2014) Parametric effect monads and semantics of effect systems. In "
          (I "Proceedings of the 41st ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages")
          ". POPL'14. New York, NY, USA: ACM, pp. 633–645.")
    (Ref: "Kiselyov, O. (2016) Parameterized extensible effects and session types (extended abstract). In "
          (I "Proceedings of the 1st International Workshop on Type-Driven Development")
          ". TyDe 2016. New York, NY, USA: ACM, pp. 41–42.")
    (Ref: "Kiselyov, O., Friedman, D. P. &amp; Sabry, A. A. (2005) "
          (I "How to Remove a Dynamic Prompt: Static and Dynamic Delimited Continuation Operators are Equally Expressible")
          ". Technical Report TR611, Indiana University School of Informatics and Computing.")
    (Ref: "Kiselyov, O., Sabry, A. &amp; Swords, C. (2013) Extensible effects: an alternative to monad transformers. In "
          (I "Proceedings of the 2013 ACM SIGPLAN Symposium on Haskell")
          ". Haskell'13. New York, NY, USA: ACM, pp. 59–70.")
    (Ref: "Kiselyov, O. &amp; Shan, C.-c. (2007) A substructural type system for delimited continuations. In "
          (I "Typed Lambda Calculi and Applications") ", Della Rocca, S. R. (ed). Berlin, Heidelberg: Springer, pp. 223–239.")
    (Ref: "Kiselyov, O., Shan, C.-c. &amp; Sabry, A. (2006). Delimited dynamic binding. In "
          (I "Proceedings of the Eleventh ACM SIGPLAN International Conference on Functional Programming")
          ". ICFP'06. New York, NY, USA: ACM, pp. 26–37.")
    (Ref: "Kiselyov, O. &amp; Sivaramakrishnan, K. C. (2018) Eff directly in OCaml. In "
          (I "Proceedings ML Family Workshop/OCaml Users and Developers workshops, Nara, Japan, September 22–23, 2016")
          ", Asai, K. &amp; Shinwell, M. (eds). Electronic Proceedings in Theoretical Computer Science, vol. 285. "
          "Open Publishing Association, pp. 23–58.")
    (Ref: "Kobori, I., Kameyama, Y. &amp; Kiselyov, O. (2016) Answer-type modification without tears: prompt-passing style "
          "translation for typed delimited-control operators. In "
          (I "Proceedings of the Workshop on Continuations, London, UK, April 12, 2015")
          ", Danvy, O. &amp; de'Liguoro, U. (eds). Electronic Proceedings in Theoretical Computer Science, vol. 212. "
          "Open Publishing Association, pp. 36–52.")
    (Ref: "Laird, J. (2002) Exceptions, continuations and macro-expressiveness. In "
          (I "Programming Languages and Systems") ", Le Métayer, D. (ed). Berlin, Heidelberg: Springer, pp. 133–146.")
    (Ref: "Laird, J. (2013) Combining and relating control effects and their semantics. In "
          (I "Proceedings First Workshop on Control Operators and their Semantics, Eindhoven, The Netherlands, June 24–25, 2013")
          ", de'Liguoro, U. &amp; Saurin, A. (eds). Electronic Proceedings in Theoretical Computer Science, vol. 127. "
          "Open Publishing Association, pp. 113–129.")
    (Ref: "Laird, J. (2017) Combining control effects and their models: game semantics for a hierarchy of static, "
          "dynamic and delimited control effects. " (I "Ann. Pure Appl. Logic")
          " 168(2), 470–500. Eighth Games for Logic and Programming Languages Workshop (GaLoP).")
    (Ref: "Leijen, D. (2017) Type directed compilation of row-typed algebraic effects. In "
          (I "Proceedings of the 44th ACM SIGPLAN Symposium on Principles of Programming Languages")
          ". POPL 2017. New York, NY, USA: ACM, pp. 486–499.")
    (Ref: "Levy, P. B. (2003) " (I "Call-by-Push-Value: A Functional/Imperative Synthesis")
          ". Semantics Structures in Computation, vol. 2. Dordrecht, Netherlands: Springer.")
    (Ref: "Lindley, S., McBride, C. &amp; McLaughlin, C. (2017) Do be do be do. In "
          (I "Proceedings of the 44th ACM SIGPLAN Symposium on Principles of Programming Languages")
          ". POPL 2017. New York, NY, USA: ACM, pp. 500–514.")
    (Ref: "Lindley, S. &amp; Stark, I. (2005) Reducibility and " (: $top $top) "-lifting for computation types. In "
          (I "Typed Lambda Calculi and Applications") ", Urzyczyn, P. (ed). Berlin, Heidelberg: Springer, pp. 262–277.")
    (Ref: "Lucassen, J. M. &amp; Gifford, D. K. (1988) Polymorphic effect systems. In "
          (I "Proceedings of the 15th ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages")
          ". POPL'88. New York, NY, USA: ACM, pp. 47–57.")
    (Ref: "Marmolejo, F. &amp; Wood, R. J. (2010) Monads as extension systems—no iteration is necessary. "
          (I "Theory Appl. Categor.") " 24(4), 84–113.")
    (Ref: "Materzok, M. &amp; Biernacki, D. (2012) A dynamic interpretation of the CPS hierarchy. In "
          (I "Programming Languages and Systems") ", Jhala, R. &amp; Igarashi, A. (eds). Berlin, Heidelberg: Springer, pp. 296–311.")
    (Ref: "Moggi, E. (1989) Computational lambda-calculus and monads. In "
          (I "Proceedings of the Fourth Annual Symposium on Logic in Computer Science")
          ". Piscataway, NJ, USA: IEEE, pp. 14–23.")
    (Ref: "Paré, R. (1974) Colimits in topoi. " (I "Bull. Amer. Math. Soc.") " 80(3), 556–561.")
    (Ref: "Piróg, M., Polesiuk, P. &amp; Sieczkowski, F. (2019) Typed equivalence of effect handlers and delimited control. In "
          (I "4th International Conference on Formal Structures for Computation and Deduction (FSCD 2019)")
          ", Geuvers, H. (ed). Leibniz International Proceedings in Informatics (LIPIcs), vol. 131. Dagstuhl, Germany: "
          "Schloss Dagstuhl–Leibniz-Zentrum fuer Informatik, pp. 30:1–30:16.")
    (Ref: "Plotkin, G. &amp; Power, J. (2002) Notions of computation determine monads. In "
          (I "Foundations of Software Science and Computation Structures")
          ", Nielsen, M. &amp; Engberg, U. (eds). Berlin, Heidelberg: Springer, pp. 342–356.")
    (Ref: "Plotkin, G. &amp; Power, J. (2003) Algebraic operations and generic effects. "
          (I "Appl. Categor. Struct.") " 11(1), 69–94.")
    (Ref: "Plotkin, G. &amp; Pretnar, M. (2008) A logic for algebraic effects. In "
          (I "Proceedings of the 2008 23rd Annual IEEE Symposium on Logic in Computer Science")
          ". LICS'08. Washington, DC, USA: IEEE Computer Society, pp. 118–129.")
    (Ref: "Plotkin, G. &amp; Pretnar, M. (2009) Handlers of algebraic effects. In "
          (I "Programming Languages and Systems") ", Castagna, G. (ed). Berlin, Heidelberg: Springer, pp. 80–94.")
    (Ref: "Pretnar, M. (2014) Inferring algebraic effects. " (I "Logical Methods Comput. Sci.") " 10(3), 43 pages.")
    (Ref: "Pretnar, M. (2015) An introduction to algebraic effects and handlers. invited tutorial paper. "
          (I "Electron. Notes Theoret. Comput. Sci.")
          " 319, 19–35. The 31st Conference on the Mathematical Foundations of Programming Semantics (MFPS XXXI).")
    (Ref: "Reynolds, J. C. (1998) " (I "Theories of Programming Languages") ". Cambridge University.")
    (Ref: "Saleh, A. H., Karachalias, G., Pretnar, M. &amp; Schrijvers, T. (2018). Explicit effect subtyping. In "
          (I "Programming Languages and Systems") ", Ahmed, A. (ed). Cham: Springer International Publishing, pp. 327–354.")
    (Ref: "Schrijvers, T., Piróg, M., Wu, N. &amp; Jaskelioff, M. (to appear) Monad transformers and modular algebraic effects: "
          "what binds them together. In " (I "Proceedings of the 12th ACM SIGPLAN International Symposium on Haskell")
          ". Haskell 2019. New York, NY, USA: ACM.")
    (Ref: "Schrijvers, T., Tack, G., Wuille, P., Samulowitz, H. &amp; Stuckey, P. J. (2013) Search combinators. "
          (I "Constraints") " 18(2), 269–305.")
    (Ref: "Shan, C.-c. (2007) A static simulation of dynamic delimited control. "
          (I "Higher-Order Symb. Comput.") " 20(4), 371–401.")
    (Ref: "Sinkovics, Á. &amp; Porkoláb, Z. (2013) Implementing monads for C++ template metaprograms. "
          (I "Sci. Comput. Program.") " 78(9), 1600–1621.")
    (Ref: "Spivey, M. (1990) A functional theory of exceptions. " (I "Sci. Comput. Program.") " 14(1), 25–42.")
    (Ref: "Swierstra, W. (2008) Data types à la carte. " (I "J. Funct. Program.") " 18(4), 423–436.")
    (Ref: "Tait, W. W. (1967) Intensional interpretations of functionals of finite type I. "
          (I "J. Symb. Logic") " 32(2), 198–212.")
    (Ref: "Wadler, P. (1990) Comprehending monads. In "
          (I "Proceedings of the 1990 ACM Conference on LISP and Functional Programming")
          ". LFP'90. New York, NY, USA: ACM, pp. 61–78.")
    (Ref: "Wadler, P. (1994) Monads and composable continuations. " (I "Lisp Symb. Comput.") " 7(1), 39–55.")
    (Ref: "Wright, A. K. &amp; Felleisen, M. (1994) A syntactic approach to type soundness. "
          (I "Infor. Comput.") " 115(1), 38–94.")
    (Ref: "Zhang, Y. &amp; Myers, A. C. (2019) Abstraction-safe effect handlers via tunneling. "
          (I "Proc. ACM Program. Lang.") " 3(POPL), 5:1–5:29.")
    (Ref: "Ziliani, B., Dreyer, D., Krishnaswami, N. R., Nanevski, A. &amp; Vafeiadis, V. (2015) "
          "Mtac: a monad for typed tactic programming in Coq. " (I "J. Funct. Program.") " 25, e12."))
   ))
