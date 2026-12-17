#lang racket
(provide materials.html)
(require SMathML)
(define (Item authors title link . note*)
  (define t (if link (LINK title link) (Q title)))
  (apply Li (if (string=? authors "") t (Span authors ", " t)) note*))
(define materials.html
  (TmPrelude
   #:title "资料整理"
   #:css "styles.css"
   (H1 "资料整理")
   (P "这一页按主题搜集整理材料. 有链接的就加链接, 没有找到链接的只记名字. "
      "说明文字只是为了便于检索, 未必准确, 以原文为准.")
   (H2 "成功/失败双延续")
   (P "回溯 (非确定性) 计算的一种经典实现是传递两个延续: "
      "成功延续接收一个结果和一个失败延续, 失败延续不接收参数 "
      "(或者只接收单位值), 调用它就回到最近的选择点去尝试下一个选择. "
      "这一表示最早用于在Lisp和函数式语言里实现Prolog, "
      "后来又用于Prolog和Icon的指称语义, 以及Haskell中的回溯单子 (变换子). "
      "它也可以看成列表单子的Church编码.")
   (H3 "在Lisp和函数式语言中实现Prolog")
   (Ul
    (Item "Mats Carlsson" "On implementing Prolog in functional programming"
          "https://www.softwarepreservation.org/projects/prolog/uppsala/doc/Carlsson-UPMAIL-TR-5.pdf"
          " (UPMAIL TR 5, 1983; New Generation Computing 2, 1984): "
          "以函数式编程的构造解释Prolog的过程语义, 成功延续技术常归功于这篇")
    (Item "Chris Mellish, Steve Hardy" "Integrating Prolog in the POPLOG environment"
          "https://ijcai.org/proceedings/1983/127"
          " (IJCAI 1983; Implementations of Prolog, 1984): "
          "POPLOG Prolog的延续传递实现, 成功时调用延续, 失败时直接返回")
    (Item "Ken Kahn, Mats Carlsson" "How to implement Prolog on a LISP machine" #f
          " (Implementations of Prolog, 1984)")
    (Item "Christopher T. Haynes" "Logic continuations"
          "https://scholarworks.iu.edu/dspace/items/03faa26f-ef61-4710-97c5-b7073e05d9cc/full"
          " (ICLP 1986; Journal of Logic Programming 4(2), 1987): "
          "把逻辑编程嵌入Scheme, 成功和失败延续都用Scheme的一等延续表示")
    (Item "Matthias Felleisen" "Transliterating Prolog into Scheme" #f
          " (Indiana University TR 182, 1985)")
    (Item "Dorai Sitaram" "Programming in Schelog" "https://ds26gte.github.io/schelog/"
          ": 沿用Felleisen和Haynes的做法, 用call/cc处理回溯")
    (Item "Conal Elliott, Frank Pfenning"
          "A semi-functional implementation of a higher-order logic programming language"
          "https://cflmark.nms.kcl.ac.uk/hg/regexp/raw-file/tip/Literature/pfenning.pdf"
          " (1990草稿, 收于Topics in Advanced Language Implementation, 1991): "
          "用SML写的" $lambda "Prolog解释器, 从命题Horn逻辑的成功延续解释器讲起")
    (Item "Paul Tarau, Michel Boyer" "Elementary logic programs" #f
          " (PLILP 1990): 把子句二元化, 即在谓词上加延续参数, 是BinProlog的基础")
    (Item "Paul Tarau"
          "The BinProlog experience: architecture and implementation choices for continuation passing Prolog and first-class logic engines"
          "https://arxiv.org/abs/1102.1178"
          " (TPLP 2012)")
    (Item "Harold Abelson, Gerald Jay Sussman"
          "Structure and Interpretation of Computer Programs, 4.3节"
          "https://mitp-content-server.mit.edu/books/content/sectbyfn/books_pres_0/6515/sicp.zip/full-text/book/book-Z-H-28.html"
          ": amb求值器, 每个执行过程接收环境, 成功延续和失败延续; "
          "赋值通过让失败延续撤销副作用来处理. 代码见"
          (LINK "ch4-ambeval.scm"
                "https://mitp-content-server.mit.edu/books/content/sectbyfn/books_pres_0/6515/sicp.zip/code/ch4-ambeval.scm.html")))
   (H3 "Prolog的延续语义")
   (Ul
    (Item "Neil D. Jones, Alan Mycroft"
          "Stepwise development of operational and denotational semantics for Prolog"
          "https://dblp.org/rec/conf/slp/JonesM84"
          " (SLP 1984): 直接风格的指称语义, 作为对照")
    (Item "Saumya K. Debray, Prateek Mishra"
          "Denotational and operational semantics for Prolog"
          "https://smsf.cs.arizona.edu/~debray/Publications/prolsem.pdf"
          " (Journal of Logic Programming 5(1), 1988): 以替换的序列为语义域, 含cut")
    (Item "Tim Nicholson, Norman Foo" "A denotational semantics for Prolog"
          "https://doi.org/10.1145/69558.69564"
          " (TOPLAS 11(4), 1989): 延续风格的语义")
    (Item "Finlay, Allison" "A correction to the denotational semantics for Prolog of Nicholson and Foo"
          "https://allisons.org/ll/Publications/1993TOPLAS/"
          " (TOPLAS 1993): 用SML实现时由类型检查发现的错误")
    (Item "Arie de Bruin, Erik de Vink" "Continuation semantics for Prolog with cut"
          "https://repub.eur.nl/pub/1507/eur-few-cs-89-03.pdf"
          " (TAPSOFT 1989): 不必用cut标记编码状态; 与转移系统的操作语义等价")
    (Item "Arie de Bruin, Erik de Vink" "Retractions in comparing Prolog semantics"
          "https://repub.eur.nl/pub/1505/eur-few-cs-89-06.pdf"
          " (1989): 有cut时需要三个延续")
    (Item "Dariusz Biernacki, Olivier Danvy" "From interpreter to logic engine by defunctionalization"
          "https://www.brics.dk/RS/04/5/"
          " (LOPSTR 2003; BRICS RS-04-5): 带cut的命题Prolog的延续解释器, "
          "去函数化成功和失败延续得到抽象机; 并与de Bruin和de Vink的工作比较, "
          "还给出了用定界控制算子写的直接风格解释器")
    (Item "Frank Pfenning (Iliano Cervesato讲)" "Failure continuations"
          "https://www.cs.cmu.edu/~fp/courses/97-comp-ded/lectures/lecture23.html"
          " (CMU 15-851 Computation and Deduction, 1997第23讲提纲)")
    (Item "Frank Pfenning" "15-819K Logic Programming, Lecture 5: Backtracking"
          "https://www.cs.cmu.edu/afs/cs.cmu.edu/Web/People/fp/courses/lp/lectures/05-backtrack.html"
          " (2006)"))
   (H3 "Icon与目标导向求值")
   (Ul
    (Item "David A. Gudeman" "Denotational semantics of a goal-directed language" #f
          " (TOPLAS 14(1), 1992): Icon的延续语义")
    (Item "Todd A. Proebsting" "Simple translation of goal-directed evaluation"
          "https://www.microsoft.com/en-us/research/?p=150896"
          " (PLDI 1997): 推广Byrd盒模型, 给出Icon的翻译")
    (Item "Olivier Danvy, Bernd Grobauer, Morten Rhiger"
          "A unifying approach to goal-directed evaluation"
          "https://brics.dk/RS/01/29"
          " (SAIG 2001; New Generation Computing 20(1), 2002): 先用列表单子给出语义, "
          "其Church编码就是延续单子, 与Gudeman的语义一致; "
          "再用类型导向的部分求值编译, 结果与Proebsting的编译器一致"))
   (H3 "回溯单子与单子变换子")
   (Ul
    (Item "Philip Wadler" "How to replace failure by a list of successes"
          "https://doi.org/10.1007/3-540-15975-4_33"
          " (FPCA 1985): 列表风格, 是双延续表示的出发点")
    (Item "Ralf Hinze" "Prological features in a functional setting: axioms and implementations" #f
          " (FLOPS 1998)")
    (Item "Ralf Hinze" "Deriving backtracking monad transformers"
          "https://www.cs.ox.ac.uk/publications/publication4828-abstract.html"
          " (ICFP 2000): 从自由项代数出发, 用Hughes的上下文传递技术推导出双延续的回溯单子变换子")
    (Item "Ralf Hinze" "Prolog's control constructs in a functional setting: axioms and implementation"
          "https://www.cs.ox.ac.uk/publications/publication1149-abstract.html"
          " (IJFCS 12(2), 2001): 在Haskell中嵌入cut, 异常处理等Prolog控制结构, 并给出公理")
    (Item "Mitchell Wand, Dale Vaillancourt" "Relating models of backtracking"
          #f
          " (ICFP 2004): 用逻辑关系联系流模型和双延续模型, 允许高阶值与无穷计算")
    (Item "Oleg Kiselyov, Chung-chieh Shan, Daniel P. Friedman, Amr Sabry"
          "Backtracking, interleaving, and terminating monad transformers"
          "https://doi.org/10.1145/1086365.1086390"
          " (ICFP 2005): LogicT, 用msplit实现公平析取, 公平合取, 条件与剪枝; "
          "给出双延续和定界控制两种实现. 代码见"
          (LINK "Hackage logict" "https://hackage.haskell.org/package/logict") ", "
          (LINK "LogicT-demos" "https://github.com/Kakadu/LogicT-demos"))
    (Item "" "Nondeterminism, monadically" "https://wiki.haskell.org/Nondeterminism,_monadically"
          ": HaskellWiki上用现代语法重写的Hinze的延续单子")
    (Item "Maciej Piróg" "Eilenberg–Moore monoids and backtracking monad transformers"
          "https://arxiv.org/abs/1604.01184"
          " (MSFP 2016): 列表单子变换子的代数, 经余密度单子得到Hinze式的延续实现")
    (Item "Maciej Piróg, Sam Staton" "Backtracking with cut via a distributive law and left-zero monoids"
          "https://www.cs.ox.ac.uk/people/samuel.staton/papers/jfp17.pdf"
          " (JFP 27, 2017)")
    (Item "J. Michael Spivey" "Algebras for combinatorial search"
          "https://www.cambridge.org/core/journals/journal-of-functional-programming/article/algebras-for-combinatorial-search/AB57FF99CEA76C1C31A336B560D6FD3C"
          " (JFP 19, 2009): 深度优先, 广度优先等搜索策略作为同一代数规范的不同实现"))
   (H3 "双管CPS (异常)")
   (P "同样传递两个延续, 但第二个延续用于异常而非回溯.")
   (Ul
    (Item "Jung-taek Kim, Kwangkeun Yi, Olivier Danvy"
          "Assessing the overhead of ML exceptions by selective CPS transformation"
          "https://www.brics.dk/RS/98/15/"
          " (ML Workshop 1998)")
    (Item "Hayo Thielecke" "Comparing control constructs by double-barrelled CPS"
          "https://doi.org/10.1023/A:1020887011500"
          " (HOSC 15(2-3), 2002): 改变" $lambda "翻译中的一个变量就得到不同的控制算子")
    (Item "Andrew Kennedy" "Compiling with continuations, continued"
          "https://www.microsoft.com/en-us/research/publication/compiling-with-continuations-continued/"
          " (ICFP 2007)"))
   (H2 "非确定计算")
   (P "这一节收集非确定计算本身的文献: 起源, 指称语义, 函数式语言中的非确定选择, "
      "以及用单子和代数效应描述非确定性. 回溯的双延续实现见上一节.")
   (H3 "起源")
   (Ul
    (Item "Michael O. Rabin, Dana Scott" "Finite automata and their decision problems"
          "https://doi.org/10.1147/rd.32.0114"
          " (IBM J. Res. Dev. 3(2), 1959): 非确定有限自动机")
    (Item "John McCarthy" "A basis for a mathematical theory of computation"
          "https://cs.cornell.edu/courses/cs6110/2015sp/docs/McCarthy-Basis-for-Math-Theory-of-Computation.pdf"
          " (1961/1963): 提出amb. MIT版本见"
          (LINK "AIM-031" "https://dspace.mit.edu/handle/1721.1/6099"))
    (Item "Robert W. Floyd" "Nondeterministic algorithms"
          "https://kilthub.cmu.edu/articles/journal_contribution/Non-deterministic_algorithms/6607739"
          " (JACM 14(4), 1967): 用多值的选择函数写组合搜索程序, 终止点标记为成功或失败, "
          "例子是八皇后和网络中的所有简单回路")
    (Item "Carl Hewitt" "Planner" #f
          " (1969): 带自动回溯的语言, 后有Sussman, Winograd, Charniak的Micro-Planner (1971)")
    (Item "Edsger W. Dijkstra" "Guarded commands, nondeterminacy and formal derivation of programs"
          "https://www.cs.utexas.edu/~EWD/transcriptions/EWD04xx/EWD472.html"
          " (EWD472; CACM 18(8), 1975): 卫式命令与最弱前条件, 非确定选择. 草稿见"
          (LINK "EWD418" "https://www.cs.utexas.edu/~EWD/transcriptions/EWD04xx/EWD418.html"))
    (Item "Ramin Zabih, David McAllester, David Chapman"
          "Non-deterministic Lisp with dependency-directed backtracking"
          "https://cdn.aaai.org/AAAI/1987/AAAI87-011.pdf"
          " (AAAI 1987): 带amb的Scheme方言SCHEMER, 用依赖导向回溯解释它. 扩展版见"
          (LINK "AITR-956" "https://dspace.mit.edu/handle/1721.1/46712")))
   (H3 "幂域与指称语义")
   (Ul
    (Item "Gordon Plotkin" "A powerdomain construction"
          "https://homepages.inf.ed.ac.uk/gdp/publications/Powerdomain_Construction.pdf"
          " (SIAM J. Comput. 5(3), 1976): 幂集构造在论域上的类比, 动机是非确定和并行语言")
    (Item "Michael B. Smyth" "Power domains"
          "https://doi.org/10.1016/0022-0000(78)90048-X"
          " (JCSS 16, 1978): 上幂域")
    (Item "Matthew Hennessy, Gordon Plotkin" "Full abstraction for a simple parallel programming language"
          "https://researchr.org/publication/HennessyP79"
          " (MFCS 1979): 基于恢复 (resumption) 的模型")
    (Item "C.-H. Luke Ong" "Non-determinism in a functional setting"
          "https://lics.siglog.org/archive/1993/Ong-Nondeterminisminafu.html"
          " (LICS 1993): 加了选择算子的无类型" $lambda "演算, may/must收敛, "
          "用Plotkin幂域求解论域方程")
    (Item "Michal Walicki, Sigurd Meldal" "Algebraic approaches to nondeterminism: an overview" #f
          " (ACM Computing Surveys 29(1), 1997): 综述, 涵盖幂域, 谓词变换器, 进程代数, 事件结构等")
    (Item "Heinrich Hussmann" "Nondeterminism in Algebraic Specifications and Algebraic Programs"
          "https://doi.org/10.1007/978-1-4684-6834-2"
          " (Birkhäuser, 1993): 以有向重写规则代替等式公理的代数规范")
    (Item "Ralph-Johan Back, Joakim von Wright" "Refinement Calculus: A Systematic Introduction" #f
          " (Springer, 1998): 天使选择和恶魔选择分别是谓词变换器格的上确界和下确界"))
   (H3 "函数式语言中的非确定选择")
   (Ul
    (Item "William D. Clinger" "Nondeterministic call by need is neither lazy nor by name"
          "https://dblp.uni-trier.de/rec/conf/lfp/Clinger82.html"
          " (LFP 1982)")
    (Item "John Hughes, John O'Donnell"
          "Expressing and reasoning about non-deterministic functional programs" #f
          " (Glasgow Workshop on Functional Programming 1989): 以集合为语义的committed choice, "
          "仍可做等式推理; Wadler的单子论文把它纳入单子框架")
    (Item "Harald Søndergaard, Peter Sestoft"
          "Referential transparency, definiteness and unfoldability"
          "https://www.cs.tufts.edu/~nr/cs257/archive/peter-sestoft/ref-trans.pdf"
          " (Acta Informatica 27, 1990): 有非确定性时, 确定性 (definiteness) 和可展开性不可兼得")
    (Item "Harald Søndergaard, Peter Sestoft" "Non-determinism in functional languages"
          "https://doi.org/10.1093/comjnl/35.5.514"
          " (Computer Journal 35(5), 1992): 引入有界非确定性后可以区分出许多种参数传递机制")
    (Item "J. C. González-Moreno, M. T. Hortalá-González, F. J. López-Fraguas, M. Rodríguez-Artalejo"
          "An approach to declarative programming based on a rewriting logic" #f
          " (Journal of Logic Programming 40(1), 1999): CRWL, 调用时选择 (call-time choice) 语义")
    (Item "Sergio Antoy, Michael Hanus" "Functional logic programming"
          "https://www.informatik.uni-kiel.de/~mh/publications/papers/CACM10.pdf"
          " (CACM 53(4), 2010): 函数式逻辑编程与Curry语言综述")
    (Item "Sebastian Fischer, Oleg Kiselyov, Chung-chieh Shan"
          "Purely functional lazy non-deterministic programming"
          "https://homes.sice.indiana.edu/ccshan/rational/lazy-nondet.pdf"
          " (ICFP 2009; JFP 21(4-5), 2011): 在Haskell中实现惰性的调用时选择, 显式共享")
    (Item "Jan Christiansen, Nikita Danilenko, Sandra Dylus" "All sorts of permutations"
          "https://doi.org/10.1145/2951913.2951949"
          " (ICFP 2016, functional pearl): 给排序函数传入非确定的比较谓词得到全排列")
    (Item "Oleg Kiselyov" "没有单子的效应: 非确定性" "nondet_paper.html"
          ": 本站译文"))
   (H3 "单子与代数效应")
   (Ul
    (Item "Gordon Plotkin, John Power" "Notions of computation determine monads"
          "https://homepages.inf.ed.ac.uk/gdp/publications/Comp_Eff_Monads.pdf"
          " (FoSSaCS 2002): 由运算和等式生成单子, 非确定性对应半格")
    (Item "Martin Hyland, Gordon Plotkin, John Power" "Combining effects: sum and tensor"
          "https://www.dpmms.cam.ac.uk/~jmeh1/Research/Publications/2006/hpp06.pdf"
          " (TCS 2006): 效应的和与张量, 例子包括状态与非确定性的组合")
    (Item "Daniele Varacca, Glynn Winskel" "Distributing probability over non-determinism"
          "https://www.cl.cam.ac.uk/~gw104/distprobnd_journal.pdf"
          " (MSCS 16(1), 2006): 概率单子与非确定单子不能直接组合, 引入索引赋值")
    (Item "Jeremy Gibbons, Ralf Hinze" "Just do it: simple monadic equational reasoning"
          "https://www.cs.ox.ac.uk/people/Ralf.Hinze/publications/ICFP11b.pdf"
          " (ICFP 2011): 公理化的单子等式推理, 含非确定性与概率的结合")
    (Item "Koen Pauwels, Tom Schrijvers, Shin-Cheng Mu" "Handling local state with global state"
          "https://doi.org/10.1007/978-3-030-33636-3_2"
          " (MPC 2019): 非确定性与状态, 回溯时撤销修改以用全局状态模拟局部状态. 后续见"
          (LINK "From high to low: simulating nondeterminism and state with state"
                "https://arxiv.org/abs/2312.02054")
          " (Tang, Schrijvers, JFP)"))
   (H2 "定界延续")
   (P "定界延续 (delimited continuation, 又称部分延续, 可组合延续) "
      "只捕获到某个界限 (prompt, reset) 为止的那一段延续, 被捕获的延续像函数一样可以组合. "
      "本站相关的译文有"
      (LINK "延续和定界控制" "delimited_control.html") ", "
      (LINK "shift与reset编程入门" "shift_reset_tutorial.html") ", "
      (LINK "抽象延续" "abstract_continuation.html") ", "
      (LINK "泛型Zipper" "generic_zipper.html") ", "
      (LINK "延续和自然语言" "continuation.html") ". "
      "Kiselyov的" (LINK "Continuations and Delimited Control" "https://okmij.org/ftp/continuations/")
      "是一个很好的总入口.")
   (H3 "起源: prompt, shift/reset及其同类")
   (Ul
    (Item "Matthias Felleisen, Daniel P. Friedman, Bruce Duba, John Merrill"
          "Beyond continuations" #f
          " (Indiana University TR 216, 1987): 最早出现F算子和prompt")
    (Item "Matthias Felleisen" "The theory and practice of first-class prompts"
          "https://doi.org/10.1145/73560.73576"
          " (POPL 1988): 通常认为是定界控制的开端")
    (Item "Matthias Felleisen, Mitchell Wand, Daniel P. Friedman, Bruce Duba"
          "Abstract continuations: a mathematical semantics for handling full functional jumps" #f
          " (LFP 1988): 本站有" (LINK "译文" "abstract_continuation.html"))
    (Item "Gregory F. Johnson, Dominic Duggan"
          "Stores and partial continuations as first-class objects in a language and its environment" #f
          " (POPL 1988)")
    (Item "Olivier Danvy, Andrzej Filinski" "A functional abstraction of typed contexts"
          "https://plv.mpi-sws.org/plerg/papers/danvy-filinski-89-2up.pdf"
          " (DIKU TR 89/12, 1989): 带答案类型修改的shift/reset类型系统")
    (Item "Olivier Danvy, Andrzej Filinski" "Abstracting control"
          "https://dblp.org/rec/conf/lfp/DanvyF90.html"
          " (LFP 1990): shift和reset, 由CPS翻译定义, 以及CPS层级")
    (Item "Olivier Danvy, Andrzej Filinski" "Representing control: a study of the CPS transformation"
          "https://doi.org/10.1017/S0960129500001535"
          " (MSCS 2(4), 1992): 一遍的CPS变换, 控制算子在其中的位置")
    (Item "Dorai Sitaram, Matthias Felleisen" "Control delimiters and their hierarchies"
          "https://doi.org/10.1007/BF01806126"
          " (LASC 3, 1990): 控制界符及其层级")
    (Item "Christian Queinnec, Bernard Serpette" "A dynamic extent control operator for partial continuations" #f
          " (POPL 1991)")
    (Item "Dorai Sitaram" "Handling control" #f
          " (PLDI 1993): fcontrol/run")
    (Item "Robert Hieb, R. Kent Dybvig, Claude W. Anderson" "Subcontinuations"
          "https://legacy.cs.indiana.edu/~dyb/pubs/LaSC-7-1-pp83-110.pdf"
          " (LASC 7, 1994; 初版PPoPP 1990): 面向并行的子延续")
    (Item "Luc Moreau, Christian Queinnec"
          "Partial continuations as the difference of continuations: a duumvirate of control operators"
          "https://eprints.soton.ac.uk/252764/1/Partial_Continuations_as_the_Difference_of_Continuations.pdf"
          " (PLILP 1994)")
    (Item "Carl A. Gunter, Didier Rémy, Jon G. Riecke"
          "A generalization of exceptions and control in ML-like languages"
          "https://seclab.illinois.edu/a-generalization-of-exceptions-and-control-in-ml-like-languages"
          " (FPCA 1995): 在ML式类型系统中加入函数式延续和带类型的prompt (cupto)"))
   (H3 "单子与表达能力")
   (Ul
    (Item "Philip Wadler" "Monads and composable continuations"
          "https://doi.org/10.1007/BF01019944"
          " (LASC 7(1), 1994): 用单子建模可组合延续, 需要的结构几乎是但不完全是单子")
    (Item "Andrzej Filinski" "Representing monads"
          "https://www.dcs.ed.ac.uk/home/aof/papers/"
          " (POPL 1994): 任何可定义的单子都能用shift/reset和一个状态单元在直接风格中表示 (单子反射)")
    (Item "Andrzej Filinski" "Representing layered monads" #f
          " (POPL 1999)")
    (Item "Chung-chieh Shan" "Shift to control"
          "https://legacy.cs.indiana.edu/ftp/techreports/TR600.pdf"
          " (Scheme Workshop 2004, 收于Indiana TR 600): 用shift/reset表达control/prompt等动态算子")
    (Item "Oleg Kiselyov"
          "How to remove a dynamic prompt: static and dynamic delimited continuation operators are equally expressible"
          "https://scholarworks.iu.edu/dspace/items/e038a7b3-1110-4471-8520-1a8584ac5a84"
          " (Indiana TR 611, 2005)")
    (Item "Dariusz Biernacki, Olivier Danvy, Chung-chieh Shan"
          "On the static and dynamic extents of delimited continuations"
          "https://ii.uni.wroc.pl/~dabi/publications/SCP06/biernacki-al-scp06.pdf"
          " (SCP 2006; BRICS RS-05-13题为On the dynamic extent of delimited continuations): "
          "shift与control的区别, 以广度优先遍历为例")
    (Item "Dariusz Biernacki, Olivier Danvy"
          "A simple proof of a folklore theorem about delimited control"
          "https://doi.org/10.1017/S0956796805005782"
          " (JFP theoretical pearl, 2006): 用动态定界延续模拟静态的")
    (Item "R. Kent Dybvig, Simon Peyton Jones, Amr Sabry" "A monadic framework for delimited continuations"
          "https://legacy.cs.indiana.edu/~dyb/pubs/monadicDC.pdf"
          " (JFP 17(6), 2007; Indiana TR 615, 2005): Haskell中带类型的多prompt定界延续库, runCC")
    (Item "Yannick Forster, Ohad Kammar, Sam Lindley, Matija Pretnar"
          "On the expressive power of user-defined effects: effect handlers, monadic reflection, delimited control"
          "https://arxiv.org/abs/1610.09161"
          " (ICFP 2017; JFP 29, 2019): 三者可以互相宏表达, 但处理器到单子反射没有保持可类型性的宏翻译")
    (Item "Maciej Piróg, Piotr Polesiuk, Filip Sieczkowski"
          "Typed equivalence of effect handlers and delimited control" #f
          " (FSCD 2019)"))
   (H3 "类型, 公理与操作语义")
   (Ul
    (Item "Yukiyoshi Kameyama, Masahito Hasegawa"
          "A sound and complete axiomatization of delimited continuations"
          "https://www.kurims.kyoto-u.ac.jp/~hassei/papers/icfp03.pdf"
          " (ICFP 2003): shift/reset的直接风格等式理论, 相对于CPS翻译可靠且完备")
    (Item "Zena M. Ariola, Hugo Herbelin, Amr Sabry" "A type-theoretic foundation of delimited continuations"
          "https://hal.archives-ouvertes.fr/inria-00177326"
          " (HOSC 22(3), 2009; ICFP 2004版题为A type-theoretic foundation of continuations and prompts): "
          "界符对应一个动态作用域的变量, 类型对应带减法的经典逻辑")
    (Item "Małgorzata Biernacka, Dariusz Biernacki, Olivier Danvy"
          "An operational foundation for delimited continuations in the CPS hierarchy"
          "https://arxiv.org/abs/cs/0508048"
          " (LMCS 1(2), 2005): 从CPS求值器推导出CPS层级的抽象机和归约语义")
    (Item "Kenichi Asai, Yukiyoshi Kameyama" "Polymorphic delimited continuations"
          "https://www.cs.tsukuba.ac.jp/~kam/paper/aplas07.pdf"
          " (APLAS 2007): 带答案类型修改的多态类型系统")
    (Item "Oleg Kiselyov, Chung-chieh Shan" "A substructural type system for delimited continuations" #f
          " (TLCA 2007): 本站" (LINK "译文" "delimited_control.html#delimcc-type") "中有介绍")
    (Item "Hugo Herbelin, Silvia Ghilezan" "An approach to call-by-name delimited continuations" #f
          " (POPL 2008)")
    (Item "Marek Materzok, Dariusz Biernacki" "Subtyping delimited continuations"
          "https://doi.org/10.1145/2034773.2034786"
          " (ICFP 2011): shift0/reset0的类型系统与效应子类型"))
   (H3 "实现")
   (Ul
    (Item "Martin Gasbichler, Michael Sperber" "Final shift for call/cc: direct implementation of shift and reset"
          "https://www.cs.tufts.edu/~nr/cs257/archive/mike-sperber/shift-reset-direct.pdf"
          " (ICFP 2002): 在Scheme 48中直接实现, 不经call/cc模拟")
    (Item "Matthew Flatt, Gang Yu, Robert Bruce Findler, Matthias Felleisen"
          "Adding delimited and composable control to a production programming environment"
          "https://users.cs.utah.edu/plt/publications/icfp07-fyff.pdf"
          " (ICFP 2007): Racket (当时的PLT Scheme) 中定界控制与dynamic-wind, 异常, 参数等的交互")
    (Item "Tiark Rompf, Ingo Maier, Martin Odersky"
          "Implementing first-class polymorphic delimited continuations by a type-directed selective CPS-transform"
          "https://infoscience.epfl.ch/record/149136"
          " (ICFP 2009): Scala的定界延续, 只对用到控制效应的部分做CPS变换")
    (Item "Oleg Kiselyov" "Delimited control in OCaml, abstractly and concretely" #f
          " (FLOPS 2010系统描述; TCS 435, 2012): delimcc库, 见"
          (LINK "实现汇总" "https://okmij.org/ftp/continuations/implementations.html"))
    (Item "Alexis King" "Delimited continuation primops"
          "https://github.com/lexi-lambda/ghc-proposals/blob/delimited-continuation-primops/proposals/0000-delimited-continuation-primops.md"
          " (GHC proposal #313): prompt#与control0#, GHC 9.6起可用")
    (Item "K. C. Sivaramakrishnan et al." "Retrofitting effect handlers onto OCaml" #f
          " (PLDI 2021): OCaml 5的效应处理器, 底层是一次性的定界延续"))
   (H3 "应用")
   (Ul
    (Item "Olivier Danvy" "Functional unparsing"
          "https://www.brics.dk/RS/98/12/"
          " (JFP 8(6), 1998): 用延续写出类型安全的printf")
    (Item "Julia L. Lawall, Olivier Danvy" "Continuation-based partial evaluation" #f
          " (LFP 1994)")
    (Item "Oleg Kiselyov, Chung-chieh Shan, Amr Sabry" "Delimited dynamic binding"
          "https://legacy.cs.indiana.edu/~sabry/papers/delim-dyn-bind.pdf"
          " (ICFP 2006): 动态绑定与定界控制的交互")
    (Item "Oleg Kiselyov, Chung-chieh Shan" "Delimited continuations in operating systems" #f
          " (CONTEXT 2007)")
    (Item "Chris Barker" "Continuations and the nature of quantification"
          "https://cb125.github.io/Papers/barker-continuations.pdf"
          " (Natural Language Semantics 10, 2002): 用延续分析自然语言中的量化")
    (Item "Chung-chieh Shan" "Delimited continuations in natural language"
          "https://arxiv.org/abs/cs/0404006"
          " (CW 2004)")
    (Item "Chung-chieh Shan" "Linguistic side effects"
          "https://homes.luddy.indiana.edu/ccshan/dissertation/book.pdf"
          " (Harvard博士论文, 2005): 把自然语言中看似不可组合的现象当作计算副作用, 量化是一种定界控制")
    (Item "Kenichi Asai, Oleg Kiselyov" "Introduction to programming with shift and reset"
          "http://logic.cs.tsukuba.ac.jp/cw2011/tutorial.html"
          " (CW 2011教程): 本站有" (LINK "译文" "shift_reset_tutorial.html")))
   (H2 "代数效应与效应处理器")
   (P "代数效应把计算效应看成由一组运算和等式给出的代数理论, 单子是由它生成的; "
      "效应处理器则是对这些运算的自定义解释, 可以看成异常处理器的推广, "
      "也和定界延续 (见上一节) 能够互相表达. 本站相关的有"
      (LINK "Having an Effect" "having_an_effect.html") ", "
      (LINK "可扩展指称性语言描述" "extensible_spec.html") ", "
      (LINK "可扩展指称语义, 现代重述" "extensible_modern.html") ". "
      "Jeremy Yallop等人维护的"
      (LINK "effects-bibliography" "https://github.com/yallop/effects-bibliography")
      "是这个领域最全的文献目录.")
   (H3 "入门")
   (Ul
    (Item "Matija Pretnar" "An introduction to algebraic effects and handlers" #f
          " (MFPS 2015特邀教程)")
    (Item "Andrej Bauer" "What is algebraic about algebraic effects and handlers?"
          "https://arxiv.org/abs/1807.05923"
          " (OPLSS 2018讲义): 从泛代数讲起, 再过渡到计算效应. 另见"
          (LINK "OPLSS讲义" "https://www.cs.uoregon.edu/research/summerschool/summer18/lectures/bauer_notes.pdf"))
    (Item "Andrej Bauer, Matija Pretnar" "Programming with algebraic effects and handlers"
          "https://arxiv.org/abs/1203.1539"
          " (JLAMP 84(1), 2015): Eff语言, 大量例子")
    (Item "Ohad Kammar, Sam Lindley, Nicolas Oury" "Handlers in action"
          "https://www.cs.ox.ac.uk/people/ohad.kammar/publications/kammar-lindley-oury-handlers-in-action.pdf"
          " (ICFP 2013): 用一系列小例子介绍处理器, 并给出Haskell等语言中的实现"))
   (H3 "基础")
   (Ul
    (Item "Robert Cartwright, Matthias Felleisen" "Extensible denotational language specifications" #f
          " (TACS 1994): 先驱工作, 本站有" (LINK "译文" "extensible_spec.html"))
    (Item "Gordon Plotkin, John Power" "Adequacy for algebraic effects"
          "https://doi.org/10.1007/3-540-45315-6_1"
          " (FoSSaCS 2001): 带代数运算的按值调用PCF的操作语义与充分性")
    (Item "Gordon Plotkin, John Power" "Notions of computation determine monads"
          "https://homepages.inf.ed.ac.uk/gdp/publications/Comp_Eff_Monads.pdf"
          " (FoSSaCS 2002): 由运算和等式生成单子, 延续单子是显著的例外")
    (Item "Gordon Plotkin, John Power" "Algebraic operations and generic effects"
          "https://homepages.inf.ed.ac.uk/gdp/publications/alg_ops_gen_effects.pdf"
          " (Applied Categorical Structures 11(1), 2003): 泛型效应与代数运算等价")
    (Item "Martin Hyland, Gordon Plotkin, John Power" "Combining effects: sum and tensor"
          "https://www.dpmms.cam.ac.uk/~jmeh1/Research/Publications/2006/hpp06.pdf"
          " (TCS 2006)")
    (Item "Gordon Plotkin, Matija Pretnar" "A logic for algebraic effects" #f
          " (LICS 2008)")
    (Item "Gordon Plotkin, Matija Pretnar" "Handlers of algebraic effects" #f
          " (ESOP 2009): 效应处理器的提出")
    (Item "Gordon Plotkin, Matija Pretnar" "Handling algebraic effects"
          "https://arxiv.org/abs/1312.1399"
          " (LMCS 9(4), 2013): 上一篇的期刊版, 处理器是自由模型出发的同态")
    (Item "Ohad Kammar, Gordon Plotkin" "Algebraic foundations for effect-dependent optimisations" #f
          " (POPL 2012)"))
   (H3 "类型与推理")
   (Ul
    (Item "Andrej Bauer, Matija Pretnar" "An effect system for algebraic effects and handlers"
          "https://arxiv.org/abs/1306.6316"
          " (CALCO 2013; LMCS 2014)")
    (Item "Ohad Kammar, Matija Pretnar" "No value restriction is needed for algebraic effects and handlers"
          "https://arxiv.org/abs/1605.06938"
          " (JFP 27, 2017)")
    (Item "Daniel Hillerström, Sam Lindley" "Liberating effects with rows and handlers"
          "https://homepages.inf.ed.ac.uk/slindley/papers/links-effect.pdf"
          " (TyDe 2016): Links中基于Rémy式行多态的处理器")
    (Item "Dariusz Biernacki, Maciej Piróg, Piotr Polesiuk, Filip Sieczkowski"
          "Handle with care: relational interpretation of algebraic effects and handlers"
          "https://ii.uni.wroc.pl/~ppolesiuk/papers/popl18.pdf"
          " (POPL 2018): 步进索引的逻辑关系, 在Coq中形式化")
    (Item "Dariusz Biernacki, Maciej Piróg, Piotr Polesiuk, Filip Sieczkowski"
          "Abstracting algebraic effects"
          "https://ii.uni.wroc.pl/~ppolesiuk/papers/popl19.pdf"
          " (POPL 2019): 存在效应与局部效应, Helium语言")
    (Item "Yizhou Zhang, Andrew C. Myers" "Abstraction-safe effect handlers via tunneling"
          "https://www.cs.cornell.edu/andru/papers/tunnel-eff"
          " (POPL 2019): 效应只能被静态知道它的处理器处理, 否则穿过 (tunnel)")
    (Item "Danel Ahman, Andrej Bauer" "Runners in action"
          "https://arxiv.org/abs/1910.11629"
          " (ESOP 2020): runner是只在尾位置调用一次延续的处理器, 用于管理资源")
    (Item "Maciej Piróg, Tom Schrijvers, Nicolas Wu, Mauro Jaskelioff"
          "Syntax and semantics for operations with scopes" #f
          " (LICS 2018): 作用域效应 (scoped effects) 的语义")
    (Item "Nicolas Wu, Tom Schrijvers, Ralf Hinze" "Effect handlers in scope"
          "https://doi.org/10.1145/2633357.2633358"
          " (Haskell Symposium 2014): 处理器难以表达catch, once这类带作用域的运算"))
   (H3 "语言与库")
   (Ul
    (Item "Edwin Brady" "Programming and reasoning with algebraic effects and dependent types"
          "https://doi.org/10.1145/2500365.2500581"
          " (ICFP 2013): Idris的Effects库")
    (Item "Oleg Kiselyov, Amr Sabry, Cameron Swords" "Extensible effects: an alternative to monad transformers" #f
          " (Haskell Symposium 2013)")
    (Item "Oleg Kiselyov, Hiromi Ishii" "Freer monads, more extensible effects" #f
          " (Haskell Symposium 2015): 不需要Functor约束的freer单子")
    (Item "Wouter Swierstra" "Data types à la carte" #f
          " (JFP 18(4), 2008): 可扩展的和类型, 是Haskell效应库的常用技巧")
    (Item "Daan Leijen" "Koka: programming with row polymorphic effect types" #f
          " (MSFP 2014)")
    (Item "Daan Leijen" "Type directed compilation of row-typed algebraic effects"
          "https://www.microsoft.com/en-us/research/wp-content/uploads/2016/08/algeff-tr-2016-1.pdf"
          " (POPL 2017): Koka中的类型推导与选择性CPS编译")
    (Item "Sam Lindley, Conor McBride, Craig McLaughlin" "Do be do be do"
          "https://arxiv.org/abs/1611.09259"
          " (POPL 2017): Frank语言, 把处理器作为函数抽象的推广. 期刊版为Convent等的"
          (Q "Doo bee doo bee doo") " (JFP 2020)")
    (Item "Jonathan Immanuel Brachthäuser, Philipp Schuster, Klaus Ostermann"
          "Effects as capabilities: effect handlers and lightweight effect polymorphism"
          "https://ps.informatik.uni-tuebingen.de/publications/brachthaeuser20effects/"
          " (OOPSLA 2020): Effekt语言, 效应类型读作所需的能力")
    (Item "Tom Schrijvers, Maciej Piróg, Nicolas Wu, Mauro Jaskelioff"
          "Monad transformers and modular algebraic effects: what binds them together" #f
          " (Haskell Symposium 2019)"))
   (H3 "编译与实现")
   (Ul
    (Item "Daniel Hillerström, Sam Lindley, Robert Atkey, K. C. Sivaramakrishnan"
          "Continuation passing style for effect handlers"
          "https://drops.dagstuhl.de/entities/document/10.4230/LIPIcs.FSCD.2017.18"
          " (FSCD 2017): 处理器的CPS翻译; 期刊版为"
          (Q "Effect handlers via generalised continuations") " (JFP 2020)")
    (Item "Ningning Xie, Jonathan Immanuel Brachthäuser, Daniel Hillerström, Philipp Schuster, Daan Leijen"
          "Effect handlers, evidently"
          "https://www.microsoft.com/en-us/research/uploads/prod/2020/07/evidently.pdf"
          " (ICFP 2020): 限于作用域内恢复, 把处理器作为证据直接传给运算")
    (Item "Ningning Xie, Daan Leijen" "Generalized evidence passing for effect handlers"
          "https://www.microsoft.com/en-us/research/uploads/prod/2021/08/genev-icfp21.pdf"
          " (ICFP 2021): Koka的C后端")
    (Item "K. C. Sivaramakrishnan, Stephen Dolan, Leo White, Tom Kelly, Sadiq Jaffer, Anil Madhavapeddy"
          "Retrofitting effect handlers onto OCaml"
          "https://arxiv.org/abs/2104.00250"
          " (PLDI 2021): OCaml 5的效应处理器")
    (Item "Daniel Hillerström, Sam Lindley, John Longley"
          "Effects for efficiency: asymptotic speedup with first-class control"
          "https://arxiv.org/abs/2007.00605"
          " (ICFP 2020; JFP 2024版题为Asymptotic speedup via effect handlers): "
          "有处理器时某些问题的渐近复杂度严格更低")
    (Item (string-append "Luna Phipps-Costin, Andreas Rossberg, Arjun Guha, Daan Leijen, "
                         "Daniel Hillerström, K. C. Sivaramakrishnan, Matija Pretnar, Sam Lindley")
          "Continuing WebAssembly with effect handlers"
          "https://arxiv.org/abs/2308.08347"
          " (OOPSLA 2023): WasmFX, 给Wasm加上基于处理器的栈切换"))
   (H2 "单子")
   (P "单子 (monad, 早期称为triple或standard construction) 起源于范畴论中的伴随与代数, "
      "Moggi把它用于编程语言的指称语义, Wadler等人把它带进函数式编程. "
      "单子的组合问题引出了单子变换子, 而代数效应 (见上一节) 是另一种回答. 本站相关的有"
      (LINK "计算的概念与单子" "notions_of_computation.html") ", "
      (LINK "模块化单子语义和编译" "monadic.html") ", "
      (LINK "monad的Schemer之见" "monad.html") ", "
      (LINK "CBPV" "cbpv.html") ". Wadler的"
      (LINK "Monads, Arrows, and Idioms" "https://homepages.inf.ed.ac.uk/wadler/topics/monads.html")
      "页面收有他这方面的全部论文.")
   (H3 "范畴论中的起源")
   (Ul
    (Item "Roger Godement" "Topologie algébrique et théorie des faisceaux" #f
          " (Hermann, 1958): 附录中的standard construction, 即后来的单子")
    (Item "Samuel Eilenberg, John C. Moore" "Adjoint functors and triples"
          "https://projecteuclid.org/euclid.ijm/1256068141"
          " (Illinois J. Math. 9, 1965): 每个伴随给出一个单子, 反之可由代数范畴实现")
    (Item "Heinrich Kleisli" "Every standard construction is induced by a pair of adjoint functors" #f
          " (Proc. AMS 16, 1965): Kleisli范畴")
    (Item "Jon Beck" "Distributive laws"
          "https://doi.org/10.1007/BFb0083084"
          " (LNM 80, 1969): 单子之间的分配律, 是组合单子的基本工具")
    (Item "Jon Beck" "Triples, algebras and cohomology"
          "https://emis.univie.ac.at/journals/TAC/reprints/articles/2/tr2.pdf"
          " (博士论文, 1967; TAC Reprints 2, 2003): Beck单子性定理")
    (Item "Anders Kock" "Strong functors and monoidal monads" #f
          " (Archiv der Mathematik 23, 1972): 强单子, 即Moggi所需的strength")
    (Item "Ross Street" "The formal theory of monads"
          "https://doi.org/10.1016/0022-4049(72)90019-9"
          " (JPAA 2, 1972): 任意2-范畴中的单子")
    (Item "Saunders Mac Lane" "Categories for the Working Mathematician, 第VI章" #f
          " (Springer, 1971)")
    (Item "Ernest G. Manes" "Algebraic Theories" #f
          " (Springer GTM 26, 1976)"))
   (H3 "单子与编程语言语义")
   (Ul
    (Item "Eugenio Moggi" "Computational lambda-calculus and monads"
          "https://www.lfcs.inf.ed.ac.uk/reports/88/ECS-LFCS-88-66"
          " (LFCS报告ECS-LFCS-88-66; LICS 1989): 计算" $lambda "演算")
    (Item "Eugenio Moggi" "An abstract view of programming languages"
          "https://ncatlab.org/nlab/files/Moggi-AbstractView.pdf"
          " (ECS-LFCS-90-113讲义): 单子变换子的雏形")
    (Item "Eugenio Moggi" "Notions of computation and monads"
          "https://courses.cs.cornell.edu/cs6110/2010sp/Handouts/MoggiMonads.pdf"
          " (Information and Computation 93(1), 1991): 本站有" (LINK "译文" "notions_of_computation.html"))
    (Item "Philip Wadler" "Comprehending monads"
          "https://www.pure.ed.ac.uk/ws/files/7944776/Comprehending_monads.pdf"
          " (LFP 1990; MSCS 2(4), 1992): 推广列表推导式, 把单子带进函数式编程")
    (Item "Philip Wadler" "The essence of functional programming"
          "https://www.st.cs.uni-saarland.de/edu/seminare/2005/advanced-fp/docs/wadler-essence-fp.pdf"
          " (POPL 1992特邀报告): 用单子组织解释器, 只改单子就能加入新特性")
    (Item "Simon Peyton Jones, Philip Wadler" "Imperative functional programming"
          "https://www.microsoft.com/en-us/research/wp-content/uploads/1993/01/imperative.pdf"
          " (POPL 1993): Haskell的IO单子")
    (Item "John Launchbury, Simon Peyton Jones" "Lazy functional state threads"
          "https://www.microsoft.com/en-us/research/wp-content/uploads/1994/06/lazy-functional-state-threads.pdf"
          " (PLDI 1994): ST单子与runST的秩2类型")
    (Item "Philip Wadler" "Monads for functional programming"
          "https://www.cse.sc.edu/~mgv/csce590f20/wadler_monadsForFP_95.pdf"
          " (Advanced Functional Programming, LNCS 925, 1995): 经典入门, 求值器, 原地更新的数组, 语法分析器")
    (Item "Philip Wadler, Peter Thiemann" "The marriage of effects and monads"
          "https://www.cs.tufts.edu/~nr/cs257/archive/phil-wadler/effectstocl.pdf"
          " (ICFP 1998; TOCL 4(1), 2003): 效应系统与单子类型的结合")
    (Item "Nick Benton, John Hughes, Eugenio Moggi" "Monads and effects"
          "https://person.dibris.unige.it/moggi-eugenio/APPSEM00/BHM-revised.pdf"
          " (APPSEM 2000讲义): 范畴论, 元语言, Haskell与MLj编译, 较全面的综述")
    (Item "Simon Peyton Jones"
          "Tackling the awkward squad: monadic input/output, concurrency, exceptions, and foreign-language calls in Haskell"
          "https://www.cis.upenn.edu/~bcpierce/courses/552-2008/resources/awkward.pdf"
          " (2001): IO单子的操作语义")
    (Item "Graham Hutton, Erik Meijer" "Monadic parsing in Haskell"
          "https://www.cs.tufts.edu/~nr/cs257/archive/graham-hutton/monadic-parsing-jfp.pdf"
          " (JFP 8(4), 1998, functional pearl)"))
   (H3 "组合单子与单子变换子")
   (Ul
    (Item "David J. King, Philip Wadler" "Combining monads" #f
          " (Glasgow Workshop on Functional Programming 1992)")
    (Item "Mark P. Jones, Luc Duponcheel" "Composing monads"
          "https://www.cs.tufts.edu/~nr/cs257/archive/mark-jones/composing-monads.pdf"
          " (Yale RR-1004, 1993): 借助辅助函数 (如分配律) 复合单子的三种构造")
    (Item "Guy L. Steele Jr." "Building interpreters by composing monads" #f
          " (POPL 1994): 伪单子 (pseudomonad)")
    (Item "David A. Espinosa" "Semantic Lego"
          "https://ncatlab.org/nlab/files/Espinosa-SemanticLego.pdf"
          " (Columbia博士论文, 1995): 用Scheme写的模块化语言构造工具. 另见"
          (LINK "Building interpreters by transforming stratified monads"
                "https://ncatlab.org/nlab/files/Espinosa-StratifiedMonads.pdf")
          " (1994)")
    (Item "Sheng Liang, Paul Hudak, Mark P. Jones" "Monad transformers and modular interpreters"
          "https://web.engr.oregonstate.edu/~walkiner/teaching/cs583-sp21/files/Liang-MonadTransformers.pdf"
          " (POPL 1995): 单子变换子与操作的提升")
    (Item "Christoph Lüth, Neil Ghani" "Composing monads using coproducts"
          "https://user.informatik.uni-bremen.de/clueth/papers/icfp02.pdf"
          " (ICFP 2002)")
    (Item "Mauro Jaskelioff" "Modular monad transformers" #f
          " (ESOP 2009): 操作沿变换子提升的一般理论"))
   (H3 "推广与变体")
   (Ul
    (Item "John Power, Edmund Robinson" "Premonoidal categories and notions of computation" #f
          " (MSCS 7(5), 1997): Freyd范畴")
    (Item "John Hughes" "Generalising monads to arrows"
          "https://www.cs.tufts.edu/~nr/cs257/archive/john-hughes/arrows.pdf"
          " (SCP 37, 2000; 链接为1998年草稿): arrow")
    (Item "Conor McBride, Ross Paterson" "Applicative programming with effects"
          "https://www.staff.city.ac.uk/~ross/papers/Applicative.pdf"
          " (JFP 18(1), 2008): 应用函子 (applicative functor), 介于函子和单子之间")
    (Item "Tarmo Uustalu, Varmo Vene" "Comonadic notions of computation" #f
          " (ENTCS 203, 2008): 余单子与依赖上下文的计算, 如数据流")
    (Item "Robert Atkey" "Parameterised notions of computation"
          "https://strathprints.strath.ac.uk/id/eprint/34572"
          " (JFP 19(3-4), 2009): 参数化单子, 前后状态作为指标")
    (Item "Shin-ya Katsumata" "Parametric effect monads and semantics of effect systems"
          "https://doi.org/10.1145/2535838.2535846"
          " (POPL 2014): 以效应的幺半群为指标的分级单子 (graded monad)")
    (Item "Dominic Orchard, Tomas Petricek, Alan Mycroft" "The semantic marriage of monads and effects"
          "https://arxiv.org/abs/1401.5391"
          " (2014): 回答Wadler–Thiemann关于效应系统语义的猜想")
    (Item "Exequiel Rivas, Mauro Jaskelioff" "Notions of computation as monoids"
          "https://arxiv.org/abs/1406.4823"
          " (JFP 27, 2017): 单子, 应用函子, arrow都是不同幺半范畴中的幺半群"))
   (H2 "CPS变换")
   (P "CPS变换把直接风格的程序改写成延续传递风格 (continuation-passing style), "
      "使求值顺序和控制流变得显式. 它既是语义工具 (延续语义, 求值顺序无关性, 经典逻辑的计算内容), "
      "也是编译器的中间表示. 本站相关的有"
      (LINK "高阶编程语言的定义性解释器" "definitional_interpreters.html") ", "
      (LINK "延续的多次发现" "reynolds_discoveries.html") ", "
      (LINK "延续传递风格的范畴结构" "cps.html") ", "
      (LINK "求值器与抽象机之间的函数式对应" "evaluators_abstract_machines.html") ", "
      (LINK "一种公式即类型的控制概念" "formulae_as_types_control.html")
      ". Danvy–Filinski的" (I "Representing control") " (一遍CPS变换) 已列在"
      (Q "定界延续") "一节, Kennedy的" (I "Compiling with continuations, continued")
      "已列在" (Q "成功/失败双延续") "一节, 这里不再重复.")
   (H3 "起源")
   (Ul
    (Item "Adriaan van Wijngaarden" "Recursive definition of syntax and semantics" #f
          " (Formal Language Description Languages, 1966): 为消去跳转而把程序改写成过程永不返回的形式, "
          "通常被视为CPS变换的最早出现")
    (Item "Christopher Strachey, Christopher P. Wadsworth"
          "Continuations: a mathematical semantics for handling full jumps"
          "https://doi.org/10.1023/A:1010026413531"
          " (Oxford PRG-11, 1974; 重印于HOSC 13, 2000): 延续语义, 处理从valof块跳到外部标签这样的一般跳转")
    (Item "Michael J. Fischer" "Lambda calculus schemata"
          "https://www.cs.yale.edu/homes/fischer/pubs/lambda.pdf"
          " (ACM Conference on Proving Assertions about Programs, 1972; 链接为LASC 6(3-4), 1993的扩充版): "
          "与Reynolds同时独立给出传值" $lambda "演算的CPS翻译")
    (Item "John C. Reynolds" "Definitional interpreters for higher-order programming languages"
          "definitional_interpreters.html"
          " (ACM Annual Conference, 1972; 站内译文): 用CPS使定义性解释器与被定义语言的求值顺序无关, 以及去函数化")
    (Item "Gordon D. Plotkin" (Span "Call-by-name, call-by-value and the " $lambda "-calculus")
          "cbn_cbv.html"
          " (TCS 1(2), 1975; 站内译文): 传名与传值的CPS翻译之间的模拟, 以及CPS项的求值顺序无关性")
    (Item "Guy L. Steele Jr." "RABBIT: a compiler for SCHEME"
          "https://hdl.handle.net/1721.1/6913"
          " (MIT AI-TR-474, 1978): 第一个以CPS为中间表示的编译器, 函数调用即带参数的GOTO")
    (Item "Mitchell Wand" "Continuation-based program transformation strategies"
          "https://doi.org/10.1145/322169.322183"
          " (JACM 27(1), 1980): 先CPS化再化简延续的表示, 把非尾递归程序变成尾递归")
    (Item "John C. Reynolds" "The discoveries of continuations"
          "reynolds_discoveries.html"
          " (LASC 6(3-4), 1993; 站内译文): 延续的多次独立发现的历史"))
   (H3 "管理性归约, 一遍变换与逆变换")
   (P "朴素的CPS变换会产生大量管理性 (administrative) 归约式, 下面这些工作研究如何在变换时消去它们, "
      "如何从CPS变回直接风格, 以及CPS程序的等式理论.")
   (Ul
    (Item "Amr Sabry, Matthias Felleisen" "Reasoning about programs in continuation-passing style"
          "https://doi.org/10.1007/BF01019462"
          " (LFP 1992; LASC 6(3-4), 1993): 找出与CPS程序上的" $lambda
          "归约相对应的传值公理, 即后来的A-归约")
    (Item "Olivier Danvy" "Three steps for the CPS transformation" #f
          " (Kansas State University CIS-92-2, 1992)")
    (Item "Olivier Danvy" "Back to direct style"
          "https://doi.org/10.1016/0167-6423(94)00003-4"
          " (ESOP 1992; SCP 22(3), 1994): CPS变换的逆, 把CPS项变回直接风格")
    (Item "John Hatcliff, Olivier Danvy" "A generic account of continuation-passing styles"
          "https://doi.org/10.1145/174675.178053"
          " (POPL 1994): 以Moggi的计算元语言为基础统一各种CPS变换")
    (Item "Amr Sabry, Philip Wadler" "A reflection on call-by-value"
          "https://homepages.inf.ed.ac.uk/wadler/papers/reflection-journal/reflection-journal.pdf"
          " (ICFP 1996; TOPLAS 19(6), 1997): CPS翻译, 单子翻译和Girard到线性逻辑的翻译都是计算"
          $lambda "演算的反射 (reflection)")
    (Item "Olivier Danvy, Lasse R. Nielsen" "Defunctionalization at work"
          "https://www.cs.cornell.edu/courses/cs6110/2012sp/Defunctionalization-at-work-Danvy.pdf"
          " (PPDP 2001): CPS变换与去函数化配合, 从直接风格的程序得到一阶的程序和抽象机")
    (Item "Olivier Danvy, Lasse R. Nielsen" "A first-order one-pass CPS transformation"
          "https://brics.dk/RS/01/49"
          " (FoSSaCS 2002; TCS 308, 2003): 一阶, 合成, 一遍的CPS变换, 正确性用Plotkin式的模拟证明")
    (Item "Olivier Danvy, Kevin Millikin, Lasse R. Nielsen" "On one-pass CPS transformations"
          "https://www.cambridge.org/core/product/FA023612B1FAB59194D6AD8884135FDC"
          " (JFP 17(6), 2007): 连接高阶与一阶两种一遍CPS变换; 也适用于单子范式"))
   (H3 "类型与逻辑")
   (Ul
    (Item "Albert R. Meyer, Mitchell Wand" "Continuation semantics in typed lambda-calculi"
          "https://doi.org/10.1007/3-540-15648-8_17"
          " (Logics of Programs, LNCS 193, 1985): 简单类型项的CPS变换的类型, 即对类型做双重否定式的翻译")
    (Item "Timothy G. Griffin" "A formulae-as-types notion of control"
          "formulae_as_types_control.html"
          " (POPL 1990; 站内译文): call/cc可以赋予经典逻辑的类型, CPS翻译对应于双重否定翻译")
    (Item "Chetan R. Murthy" "Extracting constructive content from classical proofs"
          "https://ecommons.cornell.edu/entities/publication/2f12c8d8-71fd-4dbc-80ae-7b5948faaae8"
          " (博士论文, Cornell TR 90-1151, 1990): 用CPS翻译与Friedman翻译从经典证明中抽取程序")
    (Item "Robert Harper, Mark Lillibridge" "Polymorphic type assignment and CPS conversion"
          "https://www.cs.cmu.edu/~rwh/papers/cps-ml/lasc93.pdf"
          " (LASC 6(3-4), 1993): Meyer–Wand的结果推广到Damas–Milner多态, 传值与传名都讨论; "
          "HOSC 16(4), 2003有勘误")
    (Item "Martin Hofmann, Thomas Streicher" "Continuation models are universal for lambda-mu-calculus"
          "https://lics.siglog.org/1997/HofmannStreicher-Continuationmodelsa.html"
          " (LICS 1997): 传名" $lambda $mu "演算的延续语义是完备的")
    (Item "Hayo Thielecke" "Categorical structure of continuation passing style"
          "cps.html"
          " (博士论文, Edinburgh ECS-LFCS-97-376, 1997; 站内译文): CPS把" $lambda
          "演算翻译到一个不以函数为原语的演算, 以及其中的范畴结构")
    (Item "Gilles Barthe, John Hatcliff, Morten Heine Sørensen"
          "CPS translations and applications: the cube and beyond"
          "https://doi.org/10.1023/A:1010000206149"
          " (HOSC 12(2), 1999): 域无关的" $lambda "立方中所有系统的CPS翻译及其逆")
    (Item "Peter Selinger"
          "Control categories and duality: on the categorical semantics of the lambda-mu calculus"
          "https://www.mscs.dal.ca/~selinger/papers/control.pdf"
          " (MSCS 11(2), 2001): 控制范畴, 传名与传值" $lambda $mu "演算之间的对偶")
    (Item "Amal Ahmed, Matthias Blume" "An equivalence-preserving CPS translation via multi-language semantics"
          "https://doi.org/10.1145/2034773.2034830"
          " (ICFP 2011): 从STLC到System F的CPS翻译保持观察等价, 即完全抽象")
    (Item "William J. Bowman, Youyou Cong, Nick Rioux, Amal Ahmed"
          (Span "Type-preserving CPS translation of " $Sigma:normal " and " $Pi:normal " types is not not possible")
          "https://williamjbowman.com/resources/cps-sigma.pdf"
          " (POPL 2018): 借助答案类型多态, 对依赖类型做保持类型的CPS翻译"))
   (H3 "编译器中的CPS")
   (Ul
    (Item "David Kranz, Richard Kelsey, Jonathan Rees, Paul Hudak, James Philbin, Norman Adams"
          "ORBIT: an optimizing compiler for Scheme" #f
          " (SIGPLAN Symposium on Compiler Construction, 1986): 继承Rabbit的CPS编译器")
    (Item "Andrew W. Appel, Trevor Jim" "Continuation-passing, closure-passing style"
          "https://www.cs.princeton.edu/~appel/papers/cpcps.pdf"
          " (POPL 1989): SML/NJ的CPS中间语言, 闭包转换也在CPS中表达")
    (Item "Olin Shivers" "Control-flow analysis of higher-order languages, or taming lambda"
          "https://khoury.northeastern.edu/~shivers/papers/diss.pdf"
          " (博士论文, CMU-CS-91-145, 1991): 在CPS上做控制流分析, k-CFA的出处")
    (Item "Andrew W. Appel" "Compiling with continuations"
          "https://www.cs.princeton.edu/~appel/papers/cwc.html"
          " (Cambridge University Press, 1992): 以CPS为中间表示的ML编译器")
    (Item "Cormac Flanagan, Amr Sabry, Bruce F. Duba, Matthias Felleisen"
          "The essence of compiling with continuations"
          "https://doi.org/10.1145/155090.155113"
          " (PLDI 1993): CPS编译器的效果可以用一个源到源的变换 (A范式, ANF) 达到; 作者另有"
          (LINK "回顾" "https://legacy.cs.indiana.edu/~sabry/papers/essence-retro.pdf"))
    (Item "Richard A. Kelsey"
          "A correspondence between continuation passing style and static single assignment form" #f
          " (IR'95, 1995): CPS与SSA之间的互相转换; 另见Appel的" (Q "SSA is functional programming")
          " (1998)")
    (Item "Greg Morrisett, David Walker, Karl Crary, Neal Glew" "From System F to typed assembly language"
          "https://www.cs.princeton.edu/~dpw/papers/tal-toplas.pdf"
          " (POPL 1998; TOPLAS 21(3), 1999): 保持类型的编译管线, 第一步是带类型的CPS变换")
    (Item "Zaynah Dargaye, Xavier Leroy" "Mechanized verification of CPS transformations"
          "https://xavierleroy.org/bibrefs/Dargaye-Leroy-CPS.html"
          " (LPAR 2007): 在Coq中验证Plotkin式与Danvy–Nielsen式两种CPS变换")
    (Item "Luke Maurer, Paul Downen, Zena M. Ariola, Simon Peyton Jones" "Compiling without continuations"
          "https://www.microsoft.com/en-us/research/publication/compiling-without-continuations/"
          " (PLDI 2017): 在直接风格的中间语言 (GHC Core) 中加入汇合点 (join point), 获得CPS的主要好处")
    (Item "Youyou Cong, Leo Osvald, Grégory Essertel, Tiark Rompf"
          "Compiling with continuations, or without? Whatever."
          "https://www.cs.purdue.edu/~rompf/papers/cong-icfp19.pdf"
          " (ICFP 2019): 带控制算子的中间表示与选择性CPS翻译, 需要多少CPS就用多少"))
   (H2 "宏")
   (P "Lisp的宏在展开时把句法变换为句法. 围绕它的主要问题是卫生 (hygiene, 即避免意外的变量捕获), "
      "宏与模块和分别编译的配合, 宏的语义与理论, 以及如何把宏推广到非括号语法的语言. 本站相关的有"
      (LINK "关于宏的笔记" "macro_notes.html") " (汇集了"
      (LINK "卫生宏技术" "macro.html") ", "
      (LINK "句法闭包" "synclo.html") ", "
      (LINK "从宏到DSL: Racket的演化" "macro_dsl.html") "), "
      (LINK "对于宏的恐惧" "fear-of-macros.html") ", "
      (LINK "Scheme编程语言" "tspl4.html") ".")
   (H3 "历史与综述")
   (Ul
    (Item "Timothy P. Hart" "MACRO definitions for LISP"
          "https://dspace.mit.edu/handle/1721.1/6111"
          " (MIT AI Memo 57, 1963): 在LISP 1.5中引入宏, 通常被视为Lisp宏的起点")
    (Item "Kent M. Pitman" "Special forms in Lisp"
          "https://nhplace.com/kent/Papers/Special-Forms.html"
          " (Lisp Conference 1980): 比较FEXPR, NLAMBDA与MACRO, 主张只保留宏; 影响了Common Lisp的设计")
    (Item "Guy L. Steele Jr., Richard P. Gabriel" "The evolution of Lisp"
          "https://dreamsongs.com/Files/HOPL2-Uncut.pdf"
          " (HOPL II, 1993; 链接为未删节版): 其中有Lisp宏发展的历史")
    (Item "William D. Clinger, Mitchell Wand" "Hygienic macro technology"
          "macro.html"
          " (HOPL IV, PACMPL 4, 2020; 站内译文; "
          (LINK "原文" "https://doi.org/10.1145/3386330")
          "): 卫生宏的历史, 在Scheme中的发展与标准化, 在非括号语言中的推广, 以及形式化的尝试")
    (Item "Ryan Culpepper, Matthias Felleisen, Matthew Flatt, Shriram Krishnamurthi"
          "From macros to DSLs: the evolution of Racket"
          "macro_dsl.html"
          " (SNAPL 2019; 站内译文; "
          (LINK "原文" "https://drops.dagstuhl.de/entities/document/10.4230/LIPIcs.SNAPL.2019.5")
          "): Racket宏系统的演化, 包括一次早期的失误"))
   (H3 "卫生宏")
   (Ul
    (Item "Eugene E. Kohlbecker" "Syntactic extensions in the programming language Lisp" #f
          " (博士论文, Indiana University, 1986)")
    (Item "Eugene E. Kohlbecker, Daniel P. Friedman, Matthias Felleisen, Bruce F. Duba"
          "Hygienic macro expansion"
          "https://doi.org/10.1145/319838.319859"
          " (LFP 1986): 提出卫生条件和满足它的展开算法 (KFFD), " (Q "卫生") "一词即出于此")
    (Item "Eugene E. Kohlbecker, Mitchell Wand"
          "Macro-by-example: deriving syntactic transformations from their specifications"
          "https://doi.org/10.1145/41625.41632"
          " (POPL 1987): 用模式和模板 (带省略号) 描述宏, 即syntax-rules的前身")
    (Item "Alan Bawden, Jonathan Rees" "Syntactic closures"
          "synclo.html"
          " (LFP 1988; 站内译文; "
          (LINK "MIT AI Memo 1049" "https://dspace.mit.edu/handle/1721.1/6036")
          "): 把句法片段和它的环境一起封装起来, MIT Scheme的宏系统即基于此")
    (Item "William Clinger, Jonathan Rees" "Macros that work"
          "https://scholarsbank.uoregon.edu/xmlui/handle/1794/28888"
          " (POPL 1991): 线性时间的卫生展开算法, 局部宏可以引用词法变量; R4RS宏附录的基础")
    (Item "William Clinger" "Hygienic macros through explicit renaming" #f
          " (Lisp Pointers 4(4), 1991): 低层的显式重命名接口")
    (Item "R. Kent Dybvig, Robert Hieb, Carl Bruggeman" "Syntactic abstraction in Scheme"
          "https://legacy.cs.indiana.edu/~dyb/pubs/LaSC-5-4-pp295-326.pdf"
          " (LASC 5(4), 1993): syntax-case, 句法对象与源位置的对应")
    (Item "Oscar Waddell, R. Kent Dybvig" "Extending the scope of syntactic abstraction"
          "https://legacy.cs.indiana.edu/~dyb/pubs/popl99.pdf"
          " (POPL 1999): 带模块和局部导入的syntax-case")
    (Item "Matthew Flatt" "Binding as sets of scopes"
          "https://users.cs.utah.edu/plt/publications/popl16-f.pdf"
          " (POPL 2016): 用作用域集合代替重命名来表示绑定, 现在Racket展开器的模型"))
   (H3 "语义与理论")
   (Ul
    (Item "Alan Bawden" "Quasiquotation in Lisp"
          "https://www.brics.dk/NS/99/1/BRICS-NS-99-1.pdf"
          " (PEPM 1999特邀报告; 链接为会议论文集): 准引用的历史与原理, 附展开算法")
    (Item "Mitchell Wand" "The theory of fexprs is trivial" #f
          " (LASC 10(3), 1998): 加入fexpr后, 等式理论退化为平凡的")
    (Item "John N. Shutt" "Fexprs as the basis of Lisp function application; or, $vau: the ultimate abstraction"
          "https://digital.wpi.edu/show/ht24wj541"
          " (博士论文, WPI, 2010): Kernel语言与vau演算, 以运行时的fexpr代替宏")
    (Item "Oleg Kiselyov" "Macros that compose: systematic macro programming" #f
          " (GPCE 2002, LNCS 2487): 用CPS风格写可组合的syntax-rules宏")
    (Item "Erik Hilsdale, Daniel P. Friedman" "Writing macros in continuation-passing style" #f
          " (Scheme Workshop 2000)")
    (Item "Steven E. Ganz, Amr Sabry, Walid Taha" "Macros as multi-stage computations" #f
          " (ICFP 2001): 把宏翻译为多阶段计算, 得到带类型的宏")
    (Item "David Herman, Mitchell Wand" "A theory of hygienic macros"
          "https://khoury.northeastern.edu/home/wand/papers/herman-wand-07.pdf"
          " (ESOP 2008): 不依赖展开结果的" $alpha "等价, 证明展开保持" $alpha "等价")
    (Item "Michael D. Adams" "Towards the essence of hygiene"
          "https://michaeldadams.org/papers/hygiene"
          " (POPL 2015): 基于nominal逻辑的卫生定义, 并由此导出展开算法"))
   (H3 "Racket")
   (Ul
    (Item "Matthew Flatt" "Composable and compilable macros: you want it when?"
          "https://users.cs.utah.edu/plt/publications/macromod.pdf"
          " (ICFP 2002): 阶段 (phase) 与模块, 使宏能与分别编译配合")
    (Item "Ryan Culpepper, Matthias Felleisen" "Debugging macros"
          "https://www2.ccs.neu.edu/racket/pubs/gpce07-cf.pdf"
          " (GPCE 2007): 宏步进器 (macro stepper)")
    (Item "Ryan Culpepper, Matthias Felleisen" "Fortifying macros"
          "https://doi.org/10.1145/1863543.1863577"
          " (ICFP 2010; JFP 22(4-5), 2012由Culpepper单独扩充): syntax-parse, 用带约束的句法类描述宏的语法并自动报错")
    (Item "Matthew Flatt, Ryan Culpepper, David Darais, Robert Bruce Findler"
          "Macros that work together: compile-time bindings, partial expansion, and definition contexts"
          "https://www.cs.northwestern.edu/~robby/pubs/papers/jfp2012-fcdf.pdf"
          " (JFP 22(2), 2012): Racket宏系统核心的模型")
    (Item "Sam Tobin-Hochstadt, Vincent St-Amour, Ryan Culpepper, Matthew Flatt, Matthias Felleisen"
          "Languages as libraries"
          "https://khoury.northeastern.edu/~stamourv/papers/lang-lib.pdf"
          " (PLDI 2011): 以Typed Racket为例, 用宏和模块把整个语言实现为库")
    (Item "Stephen Chang, Alex Knauth, Ben Greenman" "Type systems as macros"
          "https://www.cs.umb.edu/~stchang/pubs/ckg-popl2017.pdf"
          " (POPL 2017): Turnstile, 在展开的同时做类型检查")
    (Item "Matthias Felleisen, Robert Bruce Findler, Matthew Flatt, Shriram Krishnamurthi, Eli Barzilay, Jay McCarthy, Sam Tobin-Hochstadt"
          "A programmable programming language"
          "https://cs.brown.edu/people/sk/Publications/Papers/Published/fffkbmt-programmable-prog-lang/paper.pdf"
          " (CACM 61(3), 2018): 面向语言编程的综述"))
   (H3 "其他语言")
   (Ul
    (Item "Daniel Weise, Roger Crew" "Programmable syntax macros"
          "https://doi.org/10.1145/155090.155105"
          " (PLDI 1993): 在C上做作用于抽象语法树的可编程宏")
    (Item "Jonathan Bachrach, Keith Playford" "D-expressions: Lisp power, Dylan style"
          "https://people.csail.mit.edu/jrb/Projects/dexprs.htm"
          " (1999): 为有常规语法的Dylan提供Lisp式的宏")
    (Item "Jonathan Bachrach, Keith Playford" "The Java syntactic extender (JSE)" #f
          " (OOPSLA 2001): 把Dylan的做法移植到Java")
    (Item "Tim Sheard, Simon Peyton Jones" "Template meta-programming for Haskell"
          "https://www.microsoft.com/en-us/research/publication/template-meta-programming-for-haskell/"
          " (Haskell Workshop 2002): Template Haskell")
    (Item "Eugene Burmako" "Scala macros: let our powers combine!"
          "https://infoscience.epfl.ch/record/186844/files/2013-04-22-LetOurPowersCombine.pdf?version=1"
          " (Scala Workshop 2013): Scala 2.10的宏, 丰富的语法和静态类型如何与元编程配合")
    (Item "Jon Rafkind, Matthew Flatt" "Honu: syntactic extension for algebraic notation through enforestation"
          "https://users.cs.utah.edu/plt/publications/gpce12-rf.pdf"
          " (GPCE 2012): 先把记号流" (Q "森林化") "成树再展开, 使中缀语法也能有Scheme式的宏")
    (Item "Sebastian Ullrich, Leonardo de Moura"
          "Beyond notations: hygienic macro expansion for theorem proving languages"
          "https://arxiv.org/abs/2001.10490"
          " (IJCAR 2020; LMCS 18(2), 2022): Lean 4的卫生宏, 策略语言也是卫生的")
    (Item "Matthew Flatt et al." "Rhombus: a new spin on macros without all the parentheses"
          "https://doi.org/10.1145/3622818"
          " (OOPSLA 2023): 建立在Racket之上的中缀语言, 用多个绑定空间支持各种子语言"))
   (H3 "书与教程")
   (Ul
    (Item "Paul Graham" "On Lisp" #f
          " (Prentice Hall, 1993): Common Lisp的非卫生宏技巧")
    (Item "Doug Hoyte" "Let over Lambda" #f " (2008)")
    (Item "R. Kent Dybvig" "The Scheme Programming Language" "tspl4.html"
          " (第4版, 2009; 站内页面): 第8章讲syntax-rules和syntax-case")
    (Item "Greg Hendershott" "Fear of Macros"
          "https://www.greghendershott.com/fear-of-macros/index.html"
          ": Racket宏的入门教程; 站内有" (LINK "阅读笔记" "fear-of-macros.html")))
   (H2 "部分求值")
   (P "部分求值 (partial evaluation, 也称程序特化) 在已知部分输入时预先完成能做的计算, "
      "得到一个剩余程序. 把它用于解释器和部分求值器自身, 就得到二村 (Futamura) 投影: "
      "编译, 生成编译器, 生成编译器生成器. 本站相关的有"
      (LINK "部分求值" "pe_jones.html") " (Jones–Gomard–Sestoft的书), "
      (LINK "两层函数式语言" "twolevel.html") ", "
      (LINK "分阶段计算的模态分析" "modal_analysis.html") ", "
      (LINK "协调抽象和高性能: MetaOCaml方法" "metaocaml.html") ", "
      (LINK "可计算性和计算复杂度" "jones.html")
      ". 基于延续的特化与" (Q "CPS变换") ", " (Q "定界延续") "两节相关.")
   (H3 "起源")
   (Ul
    (Item "Stephen C. Kleene" "Introduction to metamathematics" #f
          " (1952): s-m-n定理, 即部分求值在递归论中的原型")
    (Item "Lionello A. Lombardi" "Incremental computation" #f
          " (Advances in Computers 8, 1967): 不完全信息下的计算")
    (Item "Yoshihiko Futamura (二村良彦)"
          "Partial evaluation of computation process—an approach to a compiler-compiler"
          "https://doi.org/10.1023/A:1010095604496"
          " (1971; 重印于HOSC 12(4), 1999): 二村投影的出处; 同期有作者的回顾"
          (Q "Partial evaluation of computation process, revisited"))
    (Item "Lennart Beckman, Anders Haraldson, Östen Oskarsson, Erik Sandewall"
          "A partial evaluator and its use as a programming tool" #f
          " (Artificial Intelligence 7(4), 1976): Lisp的部分求值器REDFUN")
    (Item "Andrei P. Ershov" "Mixed computation: potential applications and problems for study"
          "https://doi.org/10.1016/0304-3975(82)90111-6"
          " (TCS 18(1), 1982): 混合计算, 以编译为主要应用"))
   (H3 "自应用与二村投影")
   (Ul
    (Item "Neil D. Jones, Peter Sestoft, Harald Søndergaard"
          "Mix: a self-applicable partial evaluator for experiments in compiler generation"
          "https://doi.org/10.1007/BF01806312"
          " (RTA 1985; LASC 2(1), 1989): 第一个成功的自应用部分求值器, 引入绑定时间分析; 作者有"
          (LINK "2024年的回顾" "https://www.itu.dk/~sestoft/papers/sestoft-sondergaard-pepm2024-final.pdf"))
    (Item "Anders Bondorf, Olivier Danvy"
          "Automatic autoprojection of recursive equations with global variables and abstract data types"
          "https://doi.org/10.1016/0167-6423(91)90002-F"
          " (SCP 16(2), 1991): Similix, Scheme子集的自应用部分求值器")
    (Item "Carsten K. Gomard, Neil D. Jones" "A partial evaluator for the untyped lambda-calculus"
          "https://doi.org/10.1017/S0956796800000058"
          " (JFP 1(1), 1991): 高阶语言的自应用部分求值器, 显式绑定时间标注与良标注条件")
    (Item "Neil D. Jones, Carsten K. Gomard, Peter Sestoft"
          "Partial evaluation and automatic program generation"
          "https://raspi.itu.dk/people/sestoft/pebook/pebook.html"
          " (Prentice Hall, 1993; 作者主页可下载全书): 标准教材; 站内有"
          (LINK "笔记" "pe_jones.html"))
    (Item "Charles Consel, Olivier Danvy" "Tutorial notes on partial evaluation"
          "https://doi.org/10.1145/158511.158707"
          " (POPL 1993): 当时领域的综述")
    (Item "Lars Ole Andersen" "Program analysis and specialization for the C programming language"
          "https://www.cmi.ac.in/~madhavan/courses/program-analysis-2014/papers/andersen-thesis94.pdf"
          " (博士论文, DIKU, 1994): C-Mix, 以及为此做的指针分析 (即Andersen分析)")
    (Item "Neil D. Jones" "An introduction to partial evaluation"
          "https://doi.org/10.1145/243439.243447"
          " (ACM Computing Surveys 28(3), 1996): 综述")
    (Item "Robert Glück" "Is there a fourth Futamura projection?"
          "https://doi.org/10.1145/1480945.1480954"
          " (PEPM 2009): 自生成的编译器生成器与第三投影的产物是同一类"))
   (H3 "绑定时间分析与特化技术")
   (Ul
    (Item "Flemming Nielson, Hanne Riis Nielson" "Two-level functional languages"
          "twolevel.html"
          " (Cambridge University Press, 1992; 站内页面): 用两层" $lambda "演算区分编译时与运行时")
    (Item "Fritz Henglein" "Efficient type inference for higher-order binding-time analysis"
          "https://doi.org/10.1007/3540543961_22"
          " (FPCA 1991): 近线性时间的绑定时间分析")
    (Item "Julia L. Lawall, Olivier Danvy" "Continuation-based partial evaluation"
          "https://doi.org/10.1145/182409.182483"
          " (LFP 1994): 用控制算子在直接风格中实现基于延续的特化, 自动得到Bondorf的绑定时间改进")
    (Item "Olivier Danvy" "Type-directed partial evaluation"
          "https://doi.org/10.1145/237721.237784"
          " (POPL 1996): 由类型引导的规范化 (与NbE是同一回事) 用作部分求值")
    (Item "Rowan Davies" "A temporal-logic approach to binding-time analysis"
          "https://www.brics.dk/RS/95/51/"
          " (LICS 1996): 线性时序逻辑的" (Q "next") "算子经Curry–Howard对应于多层绑定时间分析")
    (Item "Rowan Davies, Frank Pfenning" "A modal analysis of staged computation"
          "modal_analysis.html"
          " (POPL 1996; JACM 48(3), 2001; 站内译文): 模态逻辑S4与分阶段计算")
    (Item "Peter Thiemann" "Cogen in six lines"
          "https://doi.org/10.1145/232627.232647"
          " (ICFP 1996): 手写的程序生成器生成器, 多层离线特化"))
   (H3 "超编译与相关变换")
   (Ul
    (Item "Valentin F. Turchin" "The concept of a supercompiler"
          "https://doi.org/10.1145/5956.5957"
          " (TOPLAS 8(3), 1986): 超编译, 驱动 (driving) 与推广, Refal")
    (Item "Philip Wadler" "Deforestation: transforming programs to eliminate trees"
          "https://homepages.inf.ed.ac.uk/wadler/topics/deforestation.html"
          " (ESOP 1988; TCS 73(2), 1990): 消除中间数据结构")
    (Item "Morten Heine Sørensen, Robert Glück, Neil D. Jones" "A positive supercompiler"
          "https://doi.org/10.1017/S0956796800002008"
          " (JFP 6(6), 1996): 只传播正信息的简化超编译器, 并与部分求值, 去森林化, 部分演绎比较"))
   (H3 "多阶段编程与实践")
   (Ul
    (Item "Walid Taha, Tim Sheard" "MetaML and multi-stage programming with explicit annotations"
          "https://doi.org/10.1016/S0304-3975(00)00053-0"
          " (PEPM 1997; TCS 248, 2000): 用显式标注代替绑定时间分析, 跨阶段持久性与安全性")
    (Item "Oleg Kiselyov" "Reconciling abstraction with high performance: a MetaOCaml approach"
          "metaocaml.html"
          " (站内译文): MetaOCaml的分阶段编程")
    (Item "Carl Friedrich Bolz, Antonio Cuni, Maciej Fijalkowski, Armin Rigo"
          "Tracing the meta-level: PyPy's tracing JIT compiler"
          "https://doi.org/10.1145/1565824.1565827"
          " (ICOOOLPS 2009): 对解释器而非用户程序做追踪JIT")
    (Item "Tiark Rompf, Martin Odersky"
          "Lightweight modular staging: a pragmatic approach to runtime code generation and compiled DSLs"
          "https://infoscience.epfl.ch/record/149131/files/paper.pdf?version=1"
          " (GPCE 2010): 只用类型区分绑定时间的库式分阶段 (LMS)")
    (Item "Thomas Würthinger et al."
          "Practical partial evaluation for high-performance dynamic language runtimes"
          "https://doi.org/10.1145/3062341.3062381"
          " (PLDI 2017): Truffle/Graal, 第一二村投影的工业实现")
    (Item "Nada Amin, Tiark Rompf" "Collapsing towers of interpreters"
          "https://www.cs.purdue.edu/~rompf/papers/amin-popl18.pdf"
          " (POPL 2018): 阶段多态的求值器, 把多层解释器塔压缩成一遍编译器"))
   (H2 "抽象机")
   (P "抽象机介于语义与实现之间: 它用一组显式的寄存器 (项, 环境, 栈, 延续, 堆等) 和转移规则描述求值. "
      "这里收集几类文献: 经典的抽象机, 语言实现中使用的抽象机, 从求值器或归约语义系统地推导抽象机的工作, "
      "以及抽象机在程序分析中的应用. 本站相关的有"
      (LINK "求值器与抽象机之间的函数式对应" "evaluators_abstract_machines.html") ", "
      (LINK "Scheme的三种实现模型" "3imp.html") ", "
      (LINK (Span "按名调用, 按值调用与" $lambda "演算") "cbn_cbv.html") ", "
      (LINK "接下来的700种编程语言" "next_700.html") ", "
      (LINK "高阶编程语言的定义性解释器" "definitional_interpreters.html") ", "
      (LINK "语义工程和PLT Redex" "sewpr.html")
      ". 推导抽象机所用的CPS变换与去函数化另见" (Q "CPS变换") "一节.")
   (H3 "经典抽象机")
   (Ul
    (Item "Peter J. Landin" "The mechanical evaluation of expressions"
          "https://doi.org/10.1093/comjnl/6.4.308"
          " (Computer Journal 6(4), 1964): SECD机, 第一个为" $lambda "表达式求值设计的抽象机")
    (Item "Peter J. Landin" "The next 700 programming languages"
          "next_700.html"
          " (CACM 9(3), 1966; 站内译文): ISWIM, 其实现以SECD机为基础")
    (Item "John C. Reynolds" "Definitional interpreters for higher-order programming languages"
          "definitional_interpreters.html"
          " (1972; 站内译文): 一阶的, CPS形式的定义性解释器, 实际上就是一台抽象机 (后来的CEK机即源于此)")
    (Item "Gordon D. Plotkin" (Span "Call-by-name, call-by-value and the " $lambda "-calculus")
          "cbn_cbv.html"
          " (TCS 1(2), 1975; 站内译文): 证明SECD机与传值" $lambda "演算的对应")
    (Item "Matthias Felleisen, Daniel P. Friedman" (Span "Control operators, the SECD-machine, and the " $lambda "-calculus") #f
          " (Formal Description of Programming Concepts III, 1986): CEK机, 用延续代替SECD的dump")
    (Item "Jean-Louis Krivine" "A call-by-name lambda-calculus machine"
          "https://doi.org/10.1007/s10990-007-9018-9"
          " (HOSC 20(3), 2007): Krivine机, 传名的弱头归约; 1980年代初即已流传, 直到2007年才正式发表"))
   (H3 "语言实现中的抽象机")
   (Ul
    (Item "David H. D. Warren" "An abstract Prolog instruction set" #f
          " (SRI Technical Note 309, 1983): WAM")
    (Item "Hassan Aït-Kaci" "Warren's abstract machine: a tutorial reconstruction"
          "https://lara.epfl.ch/w/_media/cc09/wambook.pdf"
          " (MIT Press, 1991; 已绝版, 作者允许免费传播): 逐步重构WAM")
    (Item "Thomas Johnsson" "Efficient compilation of lazy evaluation" #f
          " (SIGPLAN Symposium on Compiler Construction, 1984): G机")
    (Item "Guy Cousineau, Pierre-Louis Curien, Michel Mauny" "The categorical abstract machine"
          "https://doi.org/10.1016/0167-6423(87)90020-7"
          " (FPCA 1985; SCP 8(2), 1987): 以范畴组合子为指令的CAM, 最初的Caml即基于此")
    (Item "Simon L. Peyton Jones" "The implementation of functional programming languages"
          "https://www.microsoft.com/en-us/research/publication/the-implementation-of-functional-programming-languages/"
          " (Prentice Hall, 1987; 现可免费下载): 图归约与G机")
    (Item "Jon Fairbairn, Stuart Wray" "Tim: a simple, lazy abstract machine to execute supercombinators" #f
          " (FPCA 1987): TIM")
    (Item "R. Kent Dybvig" "Three implementation models for Scheme"
          "3imp.html"
          " (博士论文, UNC, 1987; 站内译文): 基于堆, 基于栈, 基于字符串的三种Scheme实现模型")
    (Item "Xavier Leroy" "The ZINC experiment: an economical implementation of the ML language"
          "https://xavierleroy.org/publi/ZINC.pdf"
          " (INRIA技术报告117, 1990): ZINC机, Caml Light与OCaml字节码解释器的基础")
    (Item "Simon L. Peyton Jones"
          "Implementing lazy functional languages on stock hardware: the Spineless Tagless G-machine"
          "https://doi.org/10.1017/S0956796800000319"
          " (JFP 2(2), 1992): STG机, GHC的执行模型")
    (Item "Stephan Diehl, Pieter Hartel, Peter Sestoft" "Abstract machines for programming language implementation"
          "https://www.st.uni-trier.de/diehl/pubs/articleDiehlHartelSestoft.pdf"
          " (FGCS 16, 2000): 综述"))
   (H3 "从语义推导抽象机")
   (Ul
    (Item "John Hannan, Dale Miller" "From operational semantics to abstract machines"
          "https://www.lix.polytechnique.fr/~dale/papers/mscs92.pdf"
          " (LFP 1990; MSCS 2(4), 1992): 对大步语义做保持正确性的变换, 得到Krivine机和简化的SECD机")
    (Item "John Launchbury" "A natural semantics for lazy evaluation"
          "https://doi.org/10.1145/158511.158618"
          " (POPL 1993): 带堆的惰性求值大步语义")
    (Item "Peter Sestoft" "Deriving a lazy abstract machine"
          "https://doi.org/10.1017/S0956796897002712"
          " (JFP 7(3), 1997): 从Launchbury的语义推导出Krivine机的惰性变体")
    (Item "Mads Sig Ager, Dariusz Biernacki, Olivier Danvy, Jan Midtgaard"
          "A functional correspondence between evaluators and abstract machines"
          "evaluators_abstract_machines.html"
          " (PPDP 2003; 站内译文): 闭包转换, CPS变换, 去函数化把求值器变成抽象机; 由此重新得到Krivine机, CEK机等")
    (Item "Mads Sig Ager, Olivier Danvy, Jan Midtgaard"
          "A functional correspondence between monadic evaluators and abstract machines for languages with computational effects"
          "https://www.brics.dk/RS/04/28/"
          " (TCS 342(1), 2005): 把上面的方法推广到单子求值器和计算效应")
    (Item "Olivier Danvy" "A rational deconstruction of Landin's SECD machine"
          "https://www.brics.dk/RS/03/33/"
          " (IFL 2004): 把SECD机拆解回求值函数, 解释其结构; 后有Danvy–Millikin关于J算子的续篇 (LMCS 2008)")
    (Item "Olivier Danvy, Lasse R. Nielsen" "Refocusing in reduction semantics"
          "https://www.brics.dk/RS/04/26/"
          " (BRICS RS-04-26, 2004): 重聚焦, 从归约语义推导出CK机和Krivine机")
    (Item "Małgorzata Biernacka, Olivier Danvy" "A concrete framework for environment machines"
          "https://ii.uni.wroc.pl/~mabi/papers/biernacka-danvy-tocl06.pdf"
          " (TOCL 9(1), 2007): 基于Curien的闭包演算推导Krivine机, CEK机, ZINC机等环境机")
    (Item "Olivier Danvy" "Defunctionalized interpreters for programming languages" #f
          " (ICFP 2008): 上面这一系列工作的综述")
    (Item "Beniamino Accattoli, Pablo Barenbaum, Damiano Mazza" "Distilling abstract machines"
          "https://arxiv.org/abs/1406.2370"
          " (ICFP 2014): 用线性替换演算" (Q "蒸馏") "抽象机, 它们实现的都是弱线性头归约, 且复杂度得以保持"))
   (H3 "抽象机与程序分析")
   (Ul
    (Item "David Van Horn, Matthew Might" "Abstracting abstract machines"
          "https://arxiv.org/abs/1007.4446"
          " (ICFP 2010; JFP 2012扩充为" (Q "Systematic abstraction of abstract machines")
          "): 把延续分配到存储中, 再对抽象机做结构化抽象, 系统地得到高阶语言的静态分析"))
   (H2 "去函数化")
   (P "去函数化 (defunctionalization) 把程序中的一等函数替换为一个数据类型的构造子, "
      "再用一个一阶的apply函数解释它们, 从而把高阶程序变成一阶程序. 它的逆变换称为重函数化 (refunctionalization). "
      "与CPS变换配合, 它把求值器变成抽象机. 本站相关的有"
      (LINK "高阶编程语言的定义性解释器" "definitional_interpreters.html") ", "
      (LINK "求值器与抽象机之间的函数式对应" "evaluators_abstract_machines.html")
      ". 已列在别处而这里不再重复的有: Danvy–Nielsen的" (I "Defunctionalization at work")
      " (" (Q "CPS变换") "一节), Biernacki–Danvy的" (I "From interpreter to logic engine by defunctionalization")
      " (" (Q "成功/失败双延续") "一节), Ager等人的函数式对应与Danvy的"
      (I "Defunctionalized interpreters for programming languages") " (" (Q "抽象机") "一节).")
   (H3 "起源与基础")
   (Ul
    (Item "John C. Reynolds" "Definitional interpreters for higher-order programming languages"
          "definitional_interpreters.html"
          " (1972; 站内译文): 去函数化的出处, 用来消除定义性解释器中的高阶函数")
    (Item "John C. Reynolds" "Definitional interpreters revisited"
          "https://doi.org/10.1023/A:1010075320153"
          " (HOSC 11(4), 1998): 原文重印时的回顾, 澄清与更正")
    (Item "Mitchell Wand" "Continuation-based program transformation strategies"
          "https://doi.org/10.1145/322169.322183"
          " (JACM 27(1), 1980; 亦列于" (Q "CPS变换") "一节): 先CPS化, 再为延续找数据结构表示 (实际上就是去函数化, "
          "但未用此名), 常可进一步化简为累积参数; Danvy–Nielsen的" (I "Defunctionalization at work")
          "第3.2节从去函数化的角度重新解释了这一做法")
    (Item "Lasse R. Nielsen" "A denotational investigation of defunctionalization"
          "https://www.brics.dk/RS/00/47/"
          " (BRICS RS-00-47, 2000): 用逻辑关系证明去函数化保持终止程序的指称")
    (Item "Olivier Danvy, Kevin Millikin" "Refunctionalization at work"
          "https://www.brics.dk/RS/08/4/"
          " (MPC 2006; SCP, 2009): 去函数化的逆, 以Dyck词识别和调度场算法为例")
    (Item "Jeremy Gibbons" "Continuation-passing style, defunctionalization, accumulations, and associativity"
          "https://programming-journal.org/2022/6/7/"
          " (Programming 6(2), 2022): CPS加去函数化得到累积参数式程序, 而其中起关键作用的是结合律"))
   (H3 "类型与编译")
   (Ul
    (Item "Thomas Johnsson" "Lambda lifting: transforming programs to recursive equations" #f
          " (FPCA 1985): " $lambda "提升, 另一种消除局部函数的变换")
    (Item "Yasuhiko Minamide, Greg Morrisett, Robert Harper" "Typed closure conversion"
          "https://www.cs.cmu.edu/~rwh/papers/closures/popl96.pdf"
          " (POPL 1996): 用存在类型表示闭包, 是与去函数化并列的另一种消除高阶函数的方法")
    (Item "Jeffrey M. Bell, Françoise Bellegarde, James Hook" "Type-driven defunctionalization"
          "https://doi.org/10.1145/258948.258953"
          " (ICFP 1997): 按类型分组, 使用多个apply函数")
    (Item "Andrew P. Tolmach, Dino P. Oliva"
          "From ML to Ada: strongly-typed language interoperability via source translation"
          "https://doi.org/10.1017/S0956796898003086"
          " (JFP 8(4), 1998): 用去函数化把ML类语言翻译成类型正确的Ada和C")
    (Item "Henry Cejtin, Suresh Jagannathan, Stephen Weeks" "Flow-directed closure conversion for typed languages"
          "https://doi.org/10.1007/3-540-46425-5_4"
          " (ESOP 2000): MLton中由流分析引导的去函数化式闭包转换")
    (Item "Anindya Banerjee, Nevin Heintze, Jon G. Riecke"
          "Design and correctness of program transformations based on control-flow analysis" #f
          " (TACS 2001): 由控制流分析引导的去函数化及其正确性")
    (Item "François Pottier, Nadji Gauthier" "Polymorphic typed defunctionalization"
          "https://doi.org/10.1145/964001.964009"
          " (POPL 2004; HOSC 19(1), 2006扩充为" (Q "Polymorphic typed defunctionalization and concretization")
          "): 多态语言的去函数化需要带守卫的代数数据类型 (即GADT) 才能保持类型")
    (Item "Yulong Huang, Jeremy Yallop" "Defunctionalization with dependent types"
          "https://arxiv.org/abs/2304.04574"
          " (PLDI 2023): 依赖类型语言的去函数化"))
   (H3 "对偶与教程")
   (Ul
    (Item "Tillmann Rendel, Julia Trieflinger, Klaus Ostermann"
          "Automatic refunctionalization to a language with copattern matching: with applications to the expression problem"
          "https://ps.cs.uni-tuebingen.de/publications/rendel15automatic"
          " (ICFP 2015): 推广到余数据和余模式匹配后, 去函数化与重函数化完全对称, 相当于程序矩阵的转置")
    (Item "Klaus Ostermann, Julian Jabs" "Dualizing generalized algebraic data types by matrix transposition" #f
          " (ESOP 2018): 把上面的对偶推广到GADT")
    (Item "James Koppel" "The best refactoring you've never heard of" #f
          " (Compose Conference 2019的报告, 有文字稿): 面向实践的介绍")
    (Item "Li-yao Xia" "Defunctionalize the continuation"
          "https://www.cis.upenn.edu/~plclub/blog/2020-05-15-Defunctionalize-the-Continuation/"
          " (PLClub博客, 2020): 去函数化延续的入门"))
   (H2 "闭包转换")
   (P "闭包转换 (closure conversion) 把函数的自由变量显式地放进一个环境数据结构, 使每个函数的代码都是封闭的, "
      "可以提升到顶层. 它与" (Q "去函数化") "是消除高阶函数的两种主要方法, 与" $lambda
      "提升 (lambda lifting) 也密切相关. 本站相关的有" (LINK "HOT编译" "hot.html")
      " (讲义目录中有闭包转换一讲), "
      (LINK "求值器与抽象机之间的函数式对应" "evaluators_abstract_machines.html")
      ". 已列在别处而这里不再重复的有: Landin的SECD机与Dybvig的3imp (" (Q "抽象机") "一节), "
      "Steele的Rabbit, Appel的" (I "Compiling with continuations") "与Morrisett等人的TAL ("
      (Q "CPS变换") "一节), Johnsson的" $lambda "提升与MLton的流导向闭包转换 (" (Q "去函数化") "一节).")
   (H3 "闭包表示与空间安全")
   (Ul
    (Item "Luca Cardelli" "Compiling a functional language"
          "https://www.cs.tufts.edu/~nr/cs257/archive/luca-cardelli/CompilingML.pdf"
          " (LFP 1984): ML编译器的实现经验, 平坦闭包 (flat closure) 常被追溯到Cardelli")
    (Item "Andrew W. Appel, Trevor Jim" "Continuation-passing, closure-passing style"
          "https://www.cs.princeton.edu/~appel/papers/cpcps.pdf"
          " (POPL 1989; 亦列于" (Q "CPS变换") "一节): 在CPS中间语言内做闭包转换")
    (Item "Mitchell Wand, Paul Steckler" "Selective and lightweight closure conversion"
          "https://doi.org/10.1145/239912.239915"
          " (POPL 1994; 链接为TOPLAS 19(1), 1997的期刊版" (Q "Lightweight closure conversion")
          "): 用流分析让闭包省去部分自由变量的绑定")
    (Item "Zhong Shao, Andrew W. Appel" "Efficient and safe-for-space closure conversion"
          "https://flint.cs.yale.edu/flint/publications/escc.html"
          " (LFP 1994 " (Q "Space-efficient closure representations") "; TOPLAS 22(1), 2000): "
          "SML/NJ中共享闭包的表示, 满足空间安全规则")
    (Item "William D. Clinger" "Proper tail recursion and space efficiency" #f
          " (PLDI 1998): 尾递归与空间安全的形式定义")
    (Item "Andrew W. Keep, Alex Hearn, R. Kent Dybvig" "Optimizing closures in O(0) time"
          "https://www.schemeworkshop.org/2012/papers/keep-hearn-dybvig-paper-sfp12.pdf"
          " (Scheme Workshop 2012): Chez Scheme中平坦闭包的优化, 消去或缩小闭包而不增加开销")
    (Item "Zoe Paraskevopoulou, Andrew W. Appel" "Closure conversion is safe for space"
          "https://www.cs.princeton.edu/~appel/papers/safe-closure.pdf"
          " (ICFP 2019): 在Coq中证明CPS演算上的平坦闭包转换不增加时间和空间, CertiCoq的一部分"))
   (H3 (Span $lambda "提升与" $lambda "下降"))
   (Ul
    (Item "Olivier Danvy, Ulrik P. Schultz"
          "Lambda-dropping: transforming recursive equations into programs with block structure"
          "https://brics.dk/RS/99/27"
          " (PEPM 1997; TCS 248, 2000): " $lambda "提升的逆, 恢复块结构与词法作用域, 用于部分求值的剩余程序"))
   (H3 "带类型的闭包转换")
   (Ul
    (Item "Yasuhiko Minamide, Greg Morrisett, Robert Harper" "Typed closure conversion"
          "https://www.cs.cmu.edu/~rwh/papers/closures/popl96.pdf"
          " (POPL 1996; 亦列于" (Q "去函数化") "一节): 用存在类型表示闭包的环境, 简单类型与多态" $lambda "演算都保持类型")
    (Item "Greg Morrisett, Robert Harper" "Typed closure conversion for recursively-defined functions"
          "https://doi.org/10.1016/S1571-0661(05)80702-9"
          " (HOOTS 1997, ENTCS 10): 递归函数的带类型闭包转换")
    (Item "Adam Chlipala" "A certified type-preserving compiler from lambda calculus to assembly language"
          "https://adam.chlipala.net/papers/CtpcPLDI07/"
          " (PLDI 2007): 在Coq中验证的编译器, CPS变换之后做闭包转换")
    (Item "Louis-Julien Guillemette, Stefan Monnier" "A type-preserving closure conversion in Haskell" #f
          " (Haskell Workshop 2007): 用GADT在Haskell中实现保持类型的闭包转换")
    (Item "Amal Ahmed, Matthias Blume" "Typed closure conversion preserves observational equivalence"
          "https://www.icfpconference.org/icfp2008/accepted/75.html"
          " (ICFP 2008): 带存在类型和递归类型的多态" $lambda "演算上, 带类型的闭包转换是完全抽象的")
    (Item "William J. Bowman, Amal Ahmed" "Typed closure conversion for the calculus of constructions"
          "https://arxiv.org/abs/1808.04006"
          " (PLDI 2018): 依赖类型 (构造演算) 的保持类型的闭包转换")
    (Item "Beniamino Accattoli, Cláudio Belo Lourenço, Dan R. Ghica, Giulio Guerrieri, Claudio Sacerdoti Coen"
          "Closure conversion, flat environments, and the complexity of abstract machines"
          "https://arxiv.org/abs/2507.15843"
          " (PPDP 2025): 受抽象机启发的正确性证明, 以及闭包转换对抽象机复杂度的影响"))
   (H2 "R. Kent Dybvig")
   (P "Dybvig是Chez Scheme的主要作者, 长期在Indiana大学任教. 这里以"
      (LINK "Chez Scheme相关出版物" "https://www.scheme.com/pubs/")
      "一页所列为主, 另补了几篇不在该页上的合作论文. 链接一律指向Dybvig在Indiana的主页. "
      "其中有些条目也列在本页其他各节. 本站相关的有"
      (LINK "Scheme编程语言" "tspl4.html") ", "
      (LINK "Scheme的三种实现模型" "3imp.html") ".")
   (H3 "书, 手册与回顾")
   (Ul
    (Item "R. Kent Dybvig, Bruce T. Smith" "Chez Scheme Reference Manual, Version 1.0" #f
          " (Cadence Research Systems, 1985)")
    (Item "R. Kent Dybvig" "The Scheme Programming Language" #f
          " (Prentice-Hall, 1987; 第2版 "
          (LINK "1996" "https://www.scheme.com/tspl2/") ", 第3版 "
          (LINK "2003" "https://www.scheme.com/tspl3/") ")")
    (Item "R. Kent Dybvig" "The Scheme Programming Language, fourth edition"
          "https://www.scheme.com/tspl4/"
          " (MIT Press, 2009): 站内有" (LINK "笔记" "tspl4.html"))
    (Item "R. Kent Dybvig" "Chez Scheme Version 8 User's Guide"
          "https://www.scheme.com/csug8/"
          " (Cadence Research Systems, 2010; 更早的有"
          (LINK "1998版" "https://www.scheme.com/csug/") "和"
          (LINK "第7版" "https://www.scheme.com/csug7/") ")")
    (Item "R. Kent Dybvig" "The development of Chez Scheme"
          "https://legacy.cs.indiana.edu/~dyb/pubs/hocs.pdf"
          " (ICFP 2006): Chez Scheme的发展史"))
   (H3 "宏与库")
   (Ul
    (Item "R. Kent Dybvig, Daniel P. Friedman, Christopher T. Haynes"
          "Expansion-passing style: a general macro mechanism"
          "https://legacy.cs.indiana.edu/~dyb/pubs/LaSC-1-1-pp53-75.pdf"
          " (LFP 1986 " (Q "Expansion-passing style: beyond conventional macros") "; LASC 1(1), 1988): "
          "展开器把自身作为参数传给宏")
    (Item "R. Kent Dybvig" "Writing hygienic macros in Scheme with syntax-case"
          "https://legacy.cs.indiana.edu/~dyb/pubs/tr356.pdf"
          " (Indiana TR 356, 1992): syntax-case的教程")
    (Item "R. Kent Dybvig, Robert Hieb, Carl Bruggeman" "Syntactic abstraction in Scheme"
          "https://legacy.cs.indiana.edu/~dyb/pubs/LaSC-5-4-pp295-326.pdf"
          " (LASC 5(4), 1993): syntax-case")
    (Item "Oscar Waddell, R. Kent Dybvig" "Extending the scope of syntactic abstraction"
          "https://legacy.cs.indiana.edu/~dyb/pubs/popl99.pdf"
          " (POPL 1999): 带模块和局部导入的syntax-case")
    (Item "R. Kent Dybvig" "Syntactic abstraction: the syntax-case expander"
          "https://legacy.cs.indiana.edu/~dyb/pubs/bc-syntax-case.pdf"
          " (Beautiful Code第25章, O'Reilly, 2007): syntax-case展开器的实现")
    (Item "Abdulaziz Ghuloum, R. Kent Dybvig" "Implicit phasing for R6RS libraries"
          "https://legacy.cs.indiana.edu/~dyb/pubs/implicit-phasing.pdf"
          " (ICFP 2007): 不需显式标注阶段的R6RS库系统")
    (Item "Andrew W. Keep, R. Kent Dybvig"
          "Enabling cross-library optimization and compile-time error checking in the presence of procedural macros"
          "https://legacy.cs.indiana.edu/~dyb/pubs/library-groups.pdf"
          " (Scheme Workshop 2010): 库组")
    (Item "Andrew W. Keep, R. Kent Dybvig" "Automatic cross-library optimization"
          "https://legacy.cs.indiana.edu/~dyb/pubs/auto-xlib-opt.pdf"
          " (Scheme Workshop 2013)"))
   (H3 "控制与延续")
   (P "另有Hieb–Dybvig–Anderson的" (I "Subcontinuations") "与Dybvig–Peyton Jones–Sabry的"
      (I "A monadic framework for delimited continuations") ", 见" (Q "定界延续") "一节.")
   (Ul
    (Item "R. Kent Dybvig, Robert Hieb" "Engines from continuations"
          "https://legacy.cs.indiana.edu/~dyb/pubs/engines.pdf"
          " (Computer Languages 14(2), 1989): 用延续和定时器实现引擎 (可抢占的计算)")
    (Item "Robert Hieb, R. Kent Dybvig, Carl Bruggeman" "Representing control in the presence of first-class continuations"
          "https://legacy.cs.indiana.edu/~dyb/pubs/stack.pdf"
          " (PLDI 1990): 分段栈, 在栈上高效实现一等延续")
    (Item "Carl Bruggeman, Oscar Waddell, R. Kent Dybvig" "Representing control in the presence of one-shot continuations"
          "https://legacy.cs.indiana.edu/~dyb/pubs/call1cc.pdf"
          " (PLDI 1996): 一次性延续call/1cc"))
   (H3 "编译与运行时")
   (Ul
    (Item "R. Kent Dybvig" "Three implementation models for Scheme"
          "https://legacy.cs.indiana.edu/~dyb/pubs/3imp.pdf"
          " (博士论文, UNC TR 87-011, 1987): 基于堆, 基于栈, 基于字符串的三种模型; 站内有"
          (LINK "译文" "3imp.html"))
    (Item "R. Kent Dybvig, Robert Hieb" "A new approach to procedures with variable arity"
          "https://legacy.cs.indiana.edu/~dyb/pubs/LaSC-3-3-pp229-244.pdf"
          " (LFP 1988 " (Q "A variable-arity procedural interface") "; LASC 3(3), 1990): case-lambda")
    (Item "R. Kent Dybvig, Robert Hieb, Tom Butler" "Destination-driven code generation"
          "https://legacy.cs.indiana.edu/~dyb/pubs/ddcg.pdf"
          " (Indiana TR 302, 1990)")
    (Item "R. Kent Dybvig, Carl Bruggeman, David Eby" "Guardians in a generation-based garbage collector"
          "https://legacy.cs.indiana.edu/~dyb/pubs/guardians-pldi93.pdf"
          " (PLDI 1993): 守护者, 分代垃圾回收中的终结机制")
    (Item "R. Kent Dybvig, David Eby, Carl Bruggeman"
          "Don't stop the BiBOP: flexible and efficient storage management for dynamically-typed languages"
          "https://legacy.cs.indiana.edu/~dyb/pubs/bibop.pdf"
          " (Indiana TR 400, 1994)")
    (Item "J. Michael Ashley, R. Kent Dybvig" "An efficient implementation of multiple return values in Scheme"
          "https://legacy.cs.indiana.edu/~dyb/pubs/mrvs.pdf"
          " (LFP 1994)")
    (Item "Robert G. Burger, Oscar Waddell, R. Kent Dybvig"
          "Register allocation using lazy saves, eager restores, and greedy shuffling"
          "https://legacy.cs.indiana.edu/~dyb/pubs/Reg-Alloc-PLDI95.pdf"
          " (PLDI 1995)")
    (Item "Robert G. Burger, R. Kent Dybvig" "Printing floating-point numbers quickly and accurately"
          "https://legacy.cs.indiana.edu/~dyb/pubs/FP-Printing-PLDI96.pdf"
          " (PLDI 1996): 浮点数的最短输出")
    (Item "Oscar Waddell, R. Kent Dybvig" "Fast and effective procedure inlining"
          "https://legacy.cs.indiana.edu/~dyb/pubs/inlining.pdf"
          " (SAS 1997, LNCS 1302): Chez Scheme的内联器")
    (Item "Robert G. Burger, R. Kent Dybvig" "An infrastructure for profile-driven dynamic recompilation"
          "https://legacy.cs.indiana.edu/~dyb/pubs/pdrtc.pdf"
          " (ICCL 1998)")
    (Item "Oscar Waddell, Dipanwita Sarkar, R. Kent Dybvig"
          "Fixing letrec: a faithful yet efficient implementation of Scheme's recursive binding construct"
          "https://legacy.cs.indiana.edu/~dyb/pubs/fixing-letrec.pdf"
          " (Scheme Workshop 2002; HOSC 18(3-4), 2005)")
    (Item "Michael D. Adams, R. Kent Dybvig" "Efficient nondestructive equality checking for trees and graphs"
          "https://legacy.cs.indiana.edu/~dyb/pubs/equal.pdf"
          " (ICFP 2008): 能处理环的equal?")
    (Item "Abdulaziz Ghuloum, R. Kent Dybvig" "Fixing letrec (reloaded)"
          "https://legacy.cs.indiana.edu/~dyb/pubs/letrec-reloaded.pdf"
          " (Scheme Workshop 2009): R6RS的letrec与letrec*, 用强连通分量划分绑定")
    (Item "Andrew W. Keep, R. Kent Dybvig" "Ftypes: structured foreign types"
          "https://legacy.cs.indiana.edu/~dyb/pubs/ftypes.pdf"
          " (Scheme Workshop 2010): 外部函数接口中的结构化类型")
    (Item "Andrew W. Keep, R. Kent Dybvig" "A sufficiently smart compiler for procedural records"
          "https://legacy.cs.indiana.edu/~dyb/pubs/records.pdf"
          " (Scheme Workshop 2012)")
    (Item "Andrew W. Keep, Alex Hearn, R. Kent Dybvig" "Optimizing closures in O(0) time"
          "https://legacy.cs.indiana.edu/~dyb/pubs/closureopt.pdf"
          " (Scheme Workshop 2012; 亦列于" (Q "闭包转换") "一节)")
    (Item "Dipanwita Sarkar, Oscar Waddell, R. Kent Dybvig" "A nanopass infrastructure for compiler education"
          "https://www.cambridge.org/core/services/aop-cambridge-core/content/view/1E378B9B451270AF6A155FA0C21C04A3/S0956796805005605a.pdf/educational-pearl-a-nanopass-framework-for-compiler-education.pdf"
          " (ICFP 2004; 链接为JFP 15(5), 2005的期刊版" (Q "A nanopass framework for compiler education")
          "): 由许多很小的遍组成的编译器")
    (Item "Andrew W. Keep, R. Kent Dybvig" "A nanopass framework for commercial compiler development"
          "https://legacy.cs.indiana.edu/~dyb/pubs/commercial-nanopass.pdf"
          " (ICFP 2013): 用nanopass框架重写Chez Scheme的编译器"))
   (H3 "教学")
   (Ul
    (Item "Eric Hilsdale, J. Michael Ashley, R. Kent Dybvig, Daniel P. Friedman" "Compiler construction using Scheme"
          "https://legacy.cs.indiana.edu/~dyb/pubs/fple95.pdf"
          " (FPLE 1995, LNCS 1022): Indiana的编译器课程"))
   (H2 "Scheme与Racket")
   (P "Scheme由Sussman和Steele于1975年在MIT设计, 是采用词法作用域, 一等延续和真正尾调用的Lisp方言. "
      "Racket起初是Rice大学PLT小组的PLT Scheme, 2010年改名, 以" (Q "面向语言编程") "为核心. "
      "这一节收录Scheme的历史文献与各版标准, 语义, 实现, PLT/Racket的研究, 以及以Scheme/Racket为载体的书. "
      "已列在别处而这里不再重复的有: 宏 (包括Racket的宏系统, 见" (Q "宏") "一节), "
      "Dybvig与Chez Scheme (见" (Q "R. Kent Dybvig") "一节), Steele的Rabbit, Orbit与Shivers的k-CFA ("
      (Q "CPS变换") "一节), Felleisen–Friedman的CEK机 (" (Q "抽象机") "一节), "
      "Clinger的尾递归与空间效率 (" (Q "闭包转换") "一节), Racket的定界控制 (" (Q "定界延续") "一节). "
      "本站相关的有"
      (LINK "Scheme编程语言" "tspl4.html") ", "
      (LINK "Chez Scheme用户指南" "csug.html") ", "
      (LINK "Scheme的三种实现模型" "3imp.html") ", "
      (LINK "EoPL3笔记" "eopl.html") ", "
      (LINK "The Little Typer" "little_typer.html") ", "
      (LINK "语义工程和PLT Redex" "sewpr.html") ", "
      (LINK "从宏到DSL: Racket的演化" "macro_dsl.html") ", "
      (LINK "高阶编程语言的定义性解释器" "definitional_interpreters.html") ", "
      (LINK "摆弄SICP图形语言" "picture.html") ", "
      (LINK "monad的Schemer之见" "monad.html") ", "
      (LINK "实时CG内容生产中的Scheme" "scheme_cg.html") ".")
   (H3 "历史与Lambda论文")
   (Ul
    (Item "Gerald Jay Sussman, Guy L. Steele Jr." "Scheme: an interpreter for extended lambda calculus"
          "https://dspace.mit.edu/handle/1721.1/5794"
          " (MIT AI Memo 349, 1975; HOSC 11(4), 1998重印): Scheme的第一份报告, 常称R0RS; 起因是理解Hewitt的actor模型")
    (Item "Guy L. Steele Jr., Gerald Jay Sussman" "Lambda: the ultimate imperative"
          "https://dspace.mit.edu/handle/1721.1/5790"
          " (AI Memo 353, 1976): 用" $lambda "表达式模拟各种命令式构造")
    (Item "Guy L. Steele Jr." "Lambda: the ultimate declarative"
          "https://dspace.mit.edu/handle/1721.1/6091"
          " (AI Memo 379, 1976): 过程调用与环境, 以及把CPS用于编译")
    (Item "Guy L. Steele Jr."
          "Debunking the \"expensive procedure call\" myth, or, procedure call implementations considered harmful, or, Lambda: the ultimate GOTO"
          "https://dspace.mit.edu/handle/1721.1/5753"
          " (AI Memo 443, 1977): 尾调用可以编译为跳转, 过程调用并不昂贵")
    (Item "Guy L. Steele Jr., Gerald Jay Sussman" "The revised report on SCHEME: a dialect of LISP"
          "https://dspace.mit.edu/handle/1721.1/6283"
          " (AI Memo 452, 1978): R1RS")
    (Item "Guy L. Steele Jr., Gerald Jay Sussman" "The art of the interpreter, or, the modularity complex (parts zero, one, and two)"
          "https://dspace.mit.edu/handle/1721.1/6094"
          " (AI Memo 453, 1978): 通过一系列解释器讨论作用域, 状态与模块性")
    (Item "Guy L. Steele Jr., Gerald Jay Sussman"
          "Design of LISP-based processors, or SCHEME: a dielectric LISP, or finite memories considered harmful, or LAMBDA: the ultimate opcode"
          "https://dspace.mit.edu/handle/1721.1/5731"
          " (AI Memo 514, 1979): 直接执行Scheme的VLSI处理器")
    (Item "Gerald Jay Sussman, Guy L. Steele Jr." "The first report on Scheme revisited"
          "https://doi.org/10.1023/A:1010079421970"
          " (HOSC 11(4), 1998): 二十多年后作者对第一份报告的回顾")
    (Item "Matthias Felleisen, Robert Bruce Findler, Matthew Flatt, Shriram Krishnamurthi, Eli Barzilay, Jay McCarthy, Sam Tobin-Hochstadt"
          "The Racket manifesto"
          "https://doi.org/10.4230/LIPIcs.SNAPL.2015.113"
          " (SNAPL 2015): Racket的设计理念, 即用语言来解决问题")
    (Item "Matthew Flatt" "Creating languages in Racket"
          "https://doi.org/10.1145/2063176.2063195"
          " (CACM 55(1), 2012; 先刊于ACM Queue 9(11), 2011): 以一个文字冒险游戏为例, 逐步把库变成语言"))
   (H3 "标准")
   (P "各版报告的PDF也收集在" (LINK "standards.scheme.org" "https://standards.scheme.org/") ".")
   (Ul
    (Item "William Clinger (ed.)" "The revised revised report on Scheme, or an uncommon Lisp"
          "https://dspace.mit.edu/handle/1721.1/5600"
          " (AI Memo 848, 1985): R2RS")
    (Item "Jonathan Rees, William Clinger (eds.)"
          (Span "Revised" (Sup "3") " report on the algorithmic language Scheme")
          "https://doi.org/10.1145/15042.15043"
          " (SIGPLAN Notices 21(12), 1986)")
    (Item "William Clinger, Jonathan Rees (eds.)"
          (Span "Revised" (Sup "4") " report on the algorithmic language Scheme")
          "https://doi.org/10.1145/382130.382133"
          " (Lisp Pointers 4(3), 1991): 附录中有卫生宏")
    (Item "" "IEEE Std 1178-1990: IEEE standard for the Scheme programming language"
          "https://standards.ieee.org/ieee/1178/1787/"
          " (1991; 2019年失效): 大体对应R4RS")
    (Item "Richard Kelsey, William Clinger, Jonathan Rees (eds.)"
          (Span "Revised" (Sup "5") " report on the algorithmic language Scheme")
          "https://standards.scheme.org/official/r5rs.pdf"
          " (HOSC 11(1), 1998): 加入syntax-rules, dynamic-wind, eval和多值; 附形式语义")
    (Item "Michael Sperber, R. Kent Dybvig, Matthew Flatt, Anton van Straaten (eds.)"
          (Span "Revised" (Sup "6") " report on the algorithmic language Scheme")
          "https://www.r6rs.org/"
          " (2007; JFP 19(S1), 2009): 库系统, syntax-case, 异常, Unicode, 标准库; 附Matthews–Findler的操作语义")
    (Item "Alex Shinn, John Cowan, Arthur A. Gleckler (eds.)"
          (Span "Revised" (Sup "7") " report on the algorithmic language Scheme")
          "https://small.r7rs.org/attachment/r7rs.pdf"
          " (2013; 主页" (LINK "r7rs.org" "https://r7rs.org/") "): R7RS small, 回到较小的核心")
    (Item "" "SRFI: Scheme Requests for Implementation" "https://srfi.schemers.org/"
          ": 社区提案的库与语言扩展"))
   (H3 "语义")
   (Ul
    (Item "William Clinger" "The Scheme 311 compiler: an exercise in denotational semantics"
          "https://doi.org/10.1145/800055.802052"
          " (LFP 1984): 从指称语义推导编译器")
    (Item "Matthias Felleisen, Robert Hieb" "The revised report on the syntactic theories of sequential control and state"
          "https://doi.org/10.1016/0304-3975(92)90014-7"
          " (TCS 103(2), 1992): 带call/cc和赋值的" $lambda "演算的归约语义与等式理论")
    (Item "Jacob Matthews, Robert Bruce Findler" "An operational semantics for Scheme"
          "https://doi.org/10.1017/S0956796807006478"
          " (JFP 18(1), 2008): 用PLT Redex写的R6RS操作语义, 收入R6RS报告")
    (Item "Casey Klein, John Clements, Christos Dimoulas, Carl Eastlund, Matthias Felleisen, Matthew Flatt, Jay A. McCarthy, Jon Rafkind, Sam Tobin-Hochstadt, Robert Bruce Findler"
          "Run your research: on the effectiveness of lightweight mechanization"
          "https://doi.org/10.1145/2103656.2103691"
          " (POPL 2012): 用Redex随机测试检查已发表的语义, 包括R6RS的形式语义")
    (Item "Matthias Felleisen, Robert Bruce Findler, Matthew Flatt" "Semantics Engineering with PLT Redex"
          "sewpr.html"
          " (MIT Press, 2009; 站内笔记)"))
   (H3 "实现")
   (Ul
    (Item "William D. Clinger, Anne H. Hartheimer, Eric M. Ost" "Implementation strategies for first-class continuations"
          "https://doi.org/10.1023/A:1010016816429"
          " (LFP 1988; HOSC 12(1), 1999): 比较实现call/cc的各种策略 (栈复制, 分段栈, 堆分配帧等)")
    (Item "Richard A. Kelsey, Jonathan A. Rees" "A tractable Scheme implementation"
          "https://doi.org/10.1007/BF01018614"
          " (LASC 7(4), 1994): Scheme 48, 虚拟机用Scheme的一个子集PreScheme写成")
    (Item "Marc Feeley, James S. Miller" "A parallel virtual machine for efficient Scheme compilation"
          "http://www.iro.umontreal.ca/~feeley/papers/FeeleyMillerLFP90.pdf"
          " (LFP 1990): Gambit编译器的中间表示PVM")
    (Item "Manuel Serrano, Pierre Weis" "Bigloo: a portable and optimizing compiler for strict functional languages"
          "https://doi.org/10.1007/3-540-60360-3_50"
          " (SAS 1995, LNCS 983): 编译到C的Bigloo")
    (Item "Henry G. Baker" "CONS should not CONS its arguments, part II: Cheney on the M.T.A."
          "http://home.pipeline.com/~hbaker1/CheneyMTA.html"
          " (SIGPLAN Notices 30(9), 1995): 编译到C时把CPS函数调用全放在C栈上, 栈满时做一次Cheney式回收; Chicken Scheme的做法")
    (Item "Abdulaziz Ghuloum" "An incremental approach to compiler construction"
          "http://scheme2006.cs.uchicago.edu/11-ghuloum.pdf"
          " (Scheme Workshop 2006): 从只编译整数开始, 一步步扩充为编译到x86的Scheme编译器")
    (Item "Matthew Flatt, Caner Derici, R. Kent Dybvig, Andrew W. Keep, Gustavo E. Massaccesi, Sarah Spall, Sam Tobin-Hochstadt, Jon Zeppieri"
          "Rebuilding Racket on Chez Scheme (experience report)"
          "https://users.cs.utah.edu/plt/publications/icfp19-fddkmstz.pdf"
          " (ICFP 2019): Racket CS, 把Racket的运行时从C换到Chez Scheme之上")
    (Item "James Swaine, Kevin Tew, Peter Dinda, Robert Bruce Findler, Matthew Flatt"
          "Back to the futures: incremental parallelization of existing sequential runtime systems"
          "https://users.cs.utah.edu/plt/publications/oopsla10-stdff.pdf"
          " (OOPSLA 2010): Racket的future"))
   (H3 "PLT与Racket的研究")
   (Ul
    (Item "Matthew Flatt, Shriram Krishnamurthi, Matthias Felleisen" "Classes and mixins"
          "https://doi.org/10.1145/268946.268961"
          " (POPL 1998): MzScheme类系统的模型")
    (Item "Matthew Flatt, Matthias Felleisen" "Units: cool modules for HOT languages"
          "https://doi.org/10.1145/277650.277730"
          " (PLDI 1998): 可链接, 可递归连接的一等模块")
    (Item "Matthew Flatt, Robert Bruce Findler, Shriram Krishnamurthi, Matthias Felleisen"
          "Programming languages as operating systems (or revenge of the son of the Lisp machine)"
          "https://www2.ccs.neu.edu/racket/pubs/icfp99-ffkf.pdf"
          " (ICFP 1999): 线程, 保管者 (custodian), 参数等使DrScheme能在同一进程中运行并管理用户程序")
    (Item "Robert Bruce Findler, John Clements, Cormac Flanagan, Matthew Flatt, Shriram Krishnamurthi, Paul Steckler, Matthias Felleisen"
          "DrScheme: a programming environment for Scheme"
          "https://www2.ccs.neu.edu/racket/pubs/jfp01-fcffksf.pdf"
          " (JFP 12(2), 2002): 面向教学的编程环境, 语言级别, 代数步进器")
    (Item "Robert Bruce Findler, Matthias Felleisen" "Contracts for higher-order functions"
          "https://www2.ccs.neu.edu/racket/pubs/icfp2002-ff.pdf"
          " (ICFP 2002): 高阶契约与责任 (blame) 的归属")
    (Item "Robert Bruce Findler, Matthew Flatt" "Slideshow: functional presentations"
          "https://users.cs.utah.edu/plt/publications/icfp04-ff.pdf"
          " (ICFP 2004; JFP 16(4-5), 2006): 用函数式程序做幻灯片")
    (Item "Greg Pettyjohn, John Clements, Joe Marshall, Shriram Krishnamurthi, Matthias Felleisen"
          "Continuations from generalized stack inspection"
          "https://www2.ccs.neu.edu/racket/pubs/icfp05-pcmkf.pdf"
          " (ICFP 2005): 在只有异常和栈检查的平台 (如JVM, .NET) 上用延续标记实现call/cc")
    (Item "Gregory H. Cooper, Shriram Krishnamurthi" "Embedding dynamic dataflow in a call-by-value language"
          "https://cs.brown.edu/~sk/Publications/Papers/Published/ck-frtime/"
          " (ESOP 2006): FrTime, 嵌入Scheme的函数式反应式编程")
    (Item "Matthew Flatt, Robert Bruce Findler, Matthias Felleisen" "Scheme with classes, mixins, and traits"
          "https://users.cs.utah.edu/plt/publications/aplas06-fff.pdf"
          " (APLAS 2006): 用宏在Scheme之上实现的类系统")
    (Item "Sam Tobin-Hochstadt, Matthias Felleisen" "Interlanguage migration: from scripts to programs"
          "https://www2.ccs.neu.edu/racket/pubs/dls06-tf.pdf"
          " (DLS 2006): 把无类型模块逐个迁移为有类型模块, 渐进类型的一个源头")
    (Item "Shriram Krishnamurthi, Peter Walton Hopkins, Jay McCarthy, Paul T. Graunke, Greg Pettyjohn, Matthias Felleisen"
          "Implementation and use of the PLT Scheme web server"
          "https://www2.ccs.neu.edu/racket/pubs/hosc07-sk-mf.pdf"
          " (HOSC 20(4), 2007): 用延续编写Web交互")
    (Item "Sam Tobin-Hochstadt, Matthias Felleisen" "The design and implementation of Typed Scheme"
          "https://www2.ccs.neu.edu/racket/pubs/popl08-thf.pdf"
          " (POPL 2008): 出现类型 (occurrence typing)")
    (Item "Matthew Flatt, Eli Barzilay, Robert Bruce Findler" "Scribble: closing the book on ad hoc documentation tools"
          "https://users.cs.utah.edu/plt/publications/icfp09-fbf.pdf"
          " (ICFP 2009): Racket的文档语言")
    (Item "Sam Tobin-Hochstadt, Matthias Felleisen" "Logical types for untyped languages"
          "https://www2.ccs.neu.edu/racket/pubs/icfp10-thf.pdf"
          " (ICFP 2010): 用命题推广出现类型")
    (Item "T. Stephen Strickland, Sam Tobin-Hochstadt, Robert Bruce Findler, Matthew Flatt"
          "Chaperones and impersonators: run-time support for reasonable interposition"
          "https://users.cs.utah.edu/plt/publications/oopsla12-stff.pdf"
          " (OOPSLA 2012): 契约所需的值代理")
    (Item "Asumu Takikawa, Daniel Feltey, Ben Greenman, Max S. New, Jan Vitek, Matthias Felleisen"
          "Is sound gradual typing dead?"
          "https://www2.ccs.neu.edu/racket/pubs/popl16-tfgnvf.pdf"
          " (POPL 2016): 系统地测量Typed Racket中有类型与无类型代码混合时的性能开销"))
   (H3 "教学")
   (Ul
    (Item "Philip Wadler" "A critique of Abelson and Sussman, or why calculating is better than scheming"
          "https://doi.org/10.1145/24697.24706"
          " (SIGPLAN Notices 22(3), 1987): 比较以Scheme和以Miranda式语言讲授SICP")
    (Item "Matthias Felleisen, Robert Bruce Findler, Matthew Flatt, Shriram Krishnamurthi"
          "The structure and interpretation of the computer science curriculum"
          "https://cs.brown.edu/people/sk/Publications/Papers/Published/fffk-htdp-vs-sicp-journal/paper.pdf"
          " (JFP 14(4), 2004): 比较HtDP与SICP作为入门课程")
    (Item "Matthias Felleisen, Robert Bruce Findler, Matthew Flatt, Shriram Krishnamurthi"
          "The TeachScheme! project: computing and programming for every student"
          "https://cs.brown.edu/people/sk/Publications/Papers/Published/fffk-ts-project-journal/paper.pdf"
          " (Computer Science Education 14(1), 2004)")
    (Item "Matthias Felleisen, Robert Bruce Findler, Matthew Flatt, Shriram Krishnamurthi"
          "A functional I/O system, or, fun for freshman kids"
          "https://cs.brown.edu/people/sk/Publications/Papers/Published/fffk-functional-io/paper.pdf"
          " (ICFP 2009): 2htdp/universe中用纯函数写交互程序"))
   (H3 "书")
   (Ul
    (Item "Harold Abelson, Gerald Jay Sussman, Julie Sussman" "Structure and Interpretation of Computer Programs"
          "https://mitp-content-server.mit.edu/books/content/sectbyfn/books_pres_0/6515/sicp.zip/full-text/book/book.html"
          " (第2版, MIT Press, 1996; 第1版1985)")
    (Item "Matthias Felleisen, Robert Bruce Findler, Matthew Flatt, Shriram Krishnamurthi" "How to Design Programs"
          "https://htdp.org/"
          " (第2版, MIT Press, 2018; " (LINK "第1版" "https://htdp.org/2003-09-26/Book/") ", 2001): 设计秘诀 (design recipe)")
    (Item "Daniel P. Friedman, Matthias Felleisen" "The Little Schemer"
          "https://mitpressbookstore.mit.edu/book/9780262560993"
          " (第4版, MIT Press, 1995; 前身是Friedman的" (I "The Little LISPer") ", 1974)")
    (Item "Daniel P. Friedman, Matthias Felleisen" "The Seasoned Schemer"
          "https://mitpressbookstore.mit.edu/book/9780262561006"
          " (MIT Press, 1995): 续篇, 讲letrec, 赋值与letcc")
    (Item "Daniel P. Friedman, William E. Byrd, Oleg Kiselyov, Jason Hemann" "The Reasoned Schemer"
          "https://mitpressbookstore.mit.edu/book/9780262535519"
          " (第2版, MIT Press, 2018): miniKanren")
    (Item "Daniel P. Friedman, Carl Eastlund" "The Little Prover"
          "https://mitpressbookstore.mit.edu/book/9780262527958"
          " (MIT Press, 2015)")
    (Item "Daniel P. Friedman, David Thrane Christiansen" "The Little Typer"
          "https://mitpressbookstore.mit.edu/book/9780262536431"
          " (MIT Press, 2018; 站内有" (LINK "笔记" "little_typer.html") "): 依赖类型")
    (Item "Daniel P. Friedman, Mitchell Wand" "Essentials of Programming Languages"
          "https://mitpressbookstore.mit.edu/book/9780262062794"
          " (第3版, MIT Press, 2008; 前两版另有Christopher T. Haynes, 1992与2001; 站内有"
          (LINK "笔记" "eopl.html") "): 用解释器讲编程语言")
    (Item "George Springer, Daniel P. Friedman" "Scheme and the Art of Programming" #f
          " (MIT Press/McGraw-Hill, 1989)")
    (Item "Brian Harvey, Matthew Wright" "Simply Scheme: Introducing Computer Science"
          "https://people.eecs.berkeley.edu/~bh/ss-toc2.html"
          " (第2版, MIT Press, 1999): SICP的预备读物")
    (Item "Christian Queinnec" "Lisp in Small Pieces"
          "https://www.cambridge.org/core/books/lisp-in-small-pieces/66FD2BE3EDDDC68CA87D652C82CF849E"
          " (Cambridge University Press, 1996; 法文原版" (I "Les langages Lisp") ", 1994): Lisp/Scheme的解释器与编译器, 从简单到完整")
    (Item "Shriram Krishnamurthi" "Programming Languages: Application and Interpretation"
          "https://www.plai.org/"
          " (第1版2007, 第2版2012, 第3版2022): 用Racket写解释器来讲编程语言")
    (Item "Dorai Sitaram" "Teach Yourself Scheme in Fixnum Days"
          "https://docs.scheme.org/tyscheme/"
          ": 简短的Scheme入门")
    (Item "Matthias Felleisen, Conrad Barski, David Van Horn, et al." "Realm of Racket"
          "https://nostarch.com/realmofracket"
          " (No Starch Press, 2013): 通过写游戏学Racket, 合著者另有Northeastern的八名学生")
    (Item "Matthew Butterick" "Beautiful Racket" "https://beautifulracket.com/"
          ": 用Racket实现语言的教程")
    (Item "Gerald Jay Sussman, Jack Wisdom" "Structure and Interpretation of Classical Mechanics"
          "https://mitp-content-server.mit.edu/books/content/sectbyfn/books_pres_0/9579/sicm_edition_2.zip/toc.html"
          " (第2版, MIT Press, 2015): 用Scheme表达经典力学")
    (Item "Gerald Jay Sussman, Jack Wisdom" "Functional Differential Geometry"
          "https://library.oapen.org/handle/20.500.12657/26057"
          " (MIT Press, 2013, 开放获取)")
    (Item "Chris Hanson, Gerald Jay Sussman" "Software Design for Flexibility: How to Avoid Programming Yourself into a Corner"
          "https://mitpressbookstore.mit.edu/book/9780262045490"
          " (MIT Press, 2021): 组合子, 泛型分派, 模式匹配, 传播子等增量扩展系统的技术")
    (Item "Matthew Flatt, Robert Bruce Findler, PLT" "The Racket Guide"
          "https://docs.racket-lang.org/guide/"
          "; 另有" (LINK "The Racket Reference" "https://docs.racket-lang.org/reference/")))
   (H2 "并行与并发")
   (P "并行 (parallelism) 关心的是利用多个处理器让计算更快, 结果通常是确定的; "
      "并发 (concurrency) 关心的是组织多个同时进行, 彼此交互的控制线程, 结果往往依赖于调度. "
      "这一节收录两方面的经典文献, 并行算法与代价模型, 调度, 函数式语言中的并行与并发, "
      "事务内存与无锁数据结构, 内存模型, 并发程序逻辑, 以及课程与书. "
      "已列在别处而这里不再重复的有: Hennessy–Plotkin的并行语言的完全抽象 (" (Q "非确定计算") "一节), "
      "Peyton Jones的" (I "Tackling the awkward squad") " (" (Q "单子") "一节), "
      "Racket的future (" (Q "Scheme与Racket") "一节). 本站相关的有"
      (LINK "ML中的并发编程" "cml.html") " (Reppy的书), "
      (LINK "并行和顺序算法" "cmu15210.html") " (CMU 15-210的教材), "
      (LINK "幺半群的并行乐趣" "map_monoid_reduce.html") ", "
      (LINK "分离逻辑" "seplogic.html") ", "
      (LINK "Iris讲义: 高阶并发分离逻辑" "iris-lecture-notes.html") ", "
      (LINK "从头构建Iris" "iris_gu.html") ".")
   (H3 "经典")
   (Ul
    (Item "Edsger W. Dijkstra" "Cooperating sequential processes"
          "https://www.cs.utexas.edu/users/EWD/transcriptions/EWD01xx/EWD123.html"
          " (EWD123, 1965; " (LINK "扫描件" "https://www.cs.utexas.edu/users/EWD/ewd01xx/EWD123.PDF")
          "): 临界区, 信号量 (P/V操作), 死锁")
    (Item "Edsger W. Dijkstra" "Solution of a problem in concurrent programming control"
          "https://doi.org/10.1145/365559.365617"
          " (CACM 8(9), 1965): N个进程的互斥问题的第一个解")
    (Item "Carl Hewitt, Peter Bishop, Richard Steiger" "A universal modular ACTOR formalism for artificial intelligence"
          "https://www.ijcai.org/Proceedings/73/Papers/027B.pdf"
          " (IJCAI 1973): actor模型")
    (Item "C. A. R. Hoare" "Monitors: an operating system structuring concept"
          "https://doi.org/10.1145/355620.361161"
          " (CACM 17(10), 1974): 管程与条件变量")
    (Item "Gilles Kahn" "The semantics of a simple language for parallel programming" #f
          " (IFIP Congress 1974): Kahn进程网络, 通过FIFO通道通信的确定性进程网络的不动点语义")
    (Item "C. A. R. Hoare" "Communicating sequential processes"
          "https://doi.org/10.1145/359576.359585"
          " (CACM 21(8), 1978): 以同步消息传递和卫式命令为基础的并发语言; 后来的同名书 (Prentice Hall, 1985) 有"
          (LINK "免费电子版" "http://www.usingcsp.com/cspbook.pdf"))
    (Item "Leslie Lamport" "Time, clocks, and the ordering of events in a distributed system"
          "https://lamport.azurewebsites.net/pubs/time-clocks.pdf"
          " (CACM 21(7), 1978): " (Q "先发生于") "关系与逻辑时钟")
    (Item "Leslie Lamport" "How to make a multiprocessor computer that correctly executes multiprocess programs"
          "https://lamport.azurewebsites.net/pubs/multi.pdf"
          " (IEEE Trans. Computers C-28(9), 1979): 顺序一致性的定义")
    (Item "Robin Milner" "A Calculus of Communicating Systems"
          "https://doi.org/10.1007/3-540-10235-3"
          " (LNCS 92, 1980): CCS与互模拟")
    (Item "Gul Agha" "Actors: a model of concurrent computation in distributed systems"
          "https://doi.org/10.7551/mitpress/1086.001.0001"
          " (MIT Press, 1986; " (LINK "MIT AI-TR-844" "https://dspace.mit.edu/handle/1721.1/6952") ", 1985)")
    (Item "Maurice Herlihy, Jeannette Wing" "Linearizability: a correctness condition for concurrent objects"
          "https://cs.brown.edu/~mph/HerlihyW90/p463-herlihy.pdf"
          " (TOPLAS 12(3), 1990): 可线性化性")
    (Item "Maurice Herlihy" "Wait-free synchronization"
          "https://cs.brown.edu/~mph/Herlihy91/p124-herlihy.pdf"
          " (TOPLAS 13(1), 1991): 共识数, 同步原语的层次")
    (Item "Robin Milner, Joachim Parrow, David Walker" "A calculus of mobile processes, I"
          "https://doi.org/10.1016/0890-5401(92)90008-4"
          " (Information and Computation 100(1), 1992; "
          (LINK "第II部分" "https://doi.org/10.1016/0890-5401(92)90009-5") "): " $pi "演算"))
   (H3 "并行算法与代价模型")
   (Ul
    (Item "Gene M. Amdahl" "Validity of the single processor approach to achieving large scale computing capabilities"
          "https://doi.org/10.1145/1465482.1465560"
          " (AFIPS 1967): Amdahl定律; 另见Gustafson的"
          (LINK "Reevaluating Amdahl's law" "https://doi.org/10.1145/42411.42415") " (CACM 31(5), 1988)")
    (Item "Richard P. Brent" "The parallel evaluation of general arithmetic expressions"
          "https://maths-people.anu.edu.au/~brent/pub/pub022.html"
          " (JACM 21(2), 1974): Brent定理, 由功 (work) 和深度 (span) 界定p个处理器上的运行时间")
    (Item "Steven Fortune, James Wyllie" "Parallelism in random access machines"
          "https://doi.org/10.1145/800133.804339"
          " (STOC 1978): PRAM模型")
    (Item "Guy E. Blelloch" "Vector models for data-parallel computing" #f
          " (MIT Press, 1990; 出自作者1988年的博士论文): scan原语与扁平化")
    (Item "Guy E. Blelloch" "Prefix sums and their applications"
          "https://www.cs.cmu.edu/~scandal/papers/CMU-CS-90-190.html"
          " (CMU-CS-90-190, 1990): 前缀和 (scan) 及其各种应用")
    (Item "Leslie G. Valiant" "A bridging model for parallel computation"
          "https://doi.org/10.1145/79173.79181"
          " (CACM 33(8), 1990): BSP模型")
    (Item "Joseph JáJá" "An Introduction to Parallel Algorithms" #f
          " (Addison-Wesley, 1992): PRAM算法的教材")
    (Item "Guy E. Blelloch" "Programming parallel algorithms"
          "https://www.cs.cmu.edu/~scandal/cacm/cacm2.html"
          " (CACM 39(3), 1996): NESL, 嵌套数据并行与基于功和深度的语言代价模型")
    (Item "Guy E. Blelloch, John Greiner" "A provable time and space efficient implementation of NESL"
          "https://doi.org/10.1145/232627.232650"
          " (ICFP 1996): 语言代价语义到机器时间与空间的界")
    (Item "Jeffrey Dean, Sanjay Ghemawat" "MapReduce: simplified data processing on large clusters"
          "https://www.usenix.org/legacy/event/osdi04/tech/full_papers/dean/dean.pdf"
          " (OSDI 2004)")
    (Item "Thomas H. Cormen, Charles E. Leiserson, Ronald L. Rivest, Clifford Stein" "Introduction to Algorithms" #f
          " (第3版第27章" (Q "Multithreaded algorithms") ", 2009; 第4版第26章" (Q "Parallel algorithms")
          ", 2022): fork-join模型下的功, 深度与并行度")
    (Item "Guy E. Blelloch, Jeremy T. Fineman, Phillip B. Gibbons, Julian Shun"
          "Internally deterministic parallel algorithms can be fast"
          "https://jshun.csail.mit.edu/determ.pdf"
          " (PPoPP 2012): 不仅结果而且中间过程都确定的并行算法")
    (Item "Charles E. Leiserson, Neil C. Thompson, Joel S. Emer, Bradley C. Kuszmaul, Butler W. Lampson, Daniel Sanchez, Tao B. Schardl"
          "There's plenty of room at the Top: what will drive computer performance after Moore's law?"
          "https://dspace.mit.edu/handle/1721.1/159445"
          " (Science 368, 2020; 链接为作者稿): 摩尔定律之后的性能来自软件, 算法与硬件体系结构, 包括并行"))
   (H3 "调度与运行时")
   (Ul
    (Item "Robert H. Halstead Jr." "Multilisp: a language for concurrent symbolic computation"
          "https://doi.org/10.1145/4472.4478"
          " (TOPLAS 7(4), 1985): future")
    (Item "Robert D. Blumofe, Charles E. Leiserson" "Scheduling multithreaded computations by work stealing"
          "https://doi.org/10.1145/324133.324234"
          " (FOCS 1994; JACM 46(5), 1999): 工作窃取调度的时间和空间界")
    (Item "Matteo Frigo, Charles E. Leiserson, Keith H. Randall" "The implementation of the Cilk-5 multithreaded language"
          "https://doi.org/10.1145/277650.277725"
          " (PLDI 1998): " (Q "功优先") "原则, THE协议")
    (Item "Nimar S. Arora, Robert D. Blumofe, C. Greg Plaxton" "Thread scheduling for multiprogrammed multiprocessors"
          "https://doi.org/10.1145/277651.277678"
          " (SPAA 1998): 非阻塞的工作窃取双端队列 (ABP队列)")
    (Item "David Chase, Yossi Lev" "Dynamic circular work-stealing deque" #f
          " (SPAA 2005): 可增长的循环数组实现的工作窃取队列")
    (Item "Nhat Minh Lê, Antoniu Pop, Albert Cohen, Francesco Zappa Nardelli"
          "Correct and efficient work-stealing for weak memory models"
          "https://fzn.fr/readings/ppopp13.pdf"
          " (PPoPP 2013): Chase–Lev队列在C11和ARM弱内存模型下的正确实现")
    (Item "Ram Raghunathan, Stefan K. Muller, Umut A. Acar, Guy E. Blelloch" "Hierarchical memory management for parallel programs"
          "https://hal.archives-ouvertes.fr/hal-01416237"
          " (ICFP 2016): 随任务树组织的分层堆, MPL (MaPLe) 的前身")
    (Item "Umut A. Acar, Arthur Charguéraud, Adrien Guatto, Mike Rainey, Filip Sieczkowski"
          "Heartbeat scheduling: provable efficiency for nested parallelism"
          "https://www.andrew.cmu.edu/user/mrainey/heartbeat/heartbeat.html"
          " (PLDI 2018): 定期把潜在的并行性提升为真正的任务, 以控制创建任务的开销")
    (Item "Sam Westrick, Rohan Yadav, Matthew Fluet, Umut A. Acar" "Disentanglement in nested-parallel programs"
          "https://doi.org/10.1145/3371115"
          " (POPL 2020): 解缠结性质及其对内存管理的意义")
    (Item "KC Sivaramakrishnan, Stephen Dolan, Leo White, Sadiq Jaffer, Tom Kelly, Anmol Sahoo, Sudha Parimala, Atul Dhiman, Anil Madhavapeddy"
          "Retrofitting parallelism onto OCaml"
          "https://arxiv.org/abs/2004.11663"
          " (ICFP 2020): OCaml 5的多核运行时与并行垃圾回收"))
   (H3 "函数式语言中的并行与并发")
   (Ul
    (Item "John H. Reppy" "CML: a higher-order concurrent language"
          "https://doi.org/10.1145/113445.113470"
          " (PLDI 1991): 一等同步事件")
    (Item "Simon Peyton Jones, Andrew Gordon, Sigbjorn Finne" "Concurrent Haskell"
          "https://www.microsoft.com/en-us/research/publication/concurrent-haskell/"
          " (POPL 1996): forkIO与MVar")
    (Item "Philip W. Trinder, Kevin Hammond, Hans-Wolfgang Loidl, Simon L. Peyton Jones" "Algorithm + strategy = parallelism"
          "https://www.cambridge.org/core/product/24CE696A9E76AEA63C2D6132BE25FC09"
          " (JFP 8(1), 1998): 求值策略, 把算法与并行化方式分开")
    (Item "John H. Reppy" "Concurrent Programming in ML"
          "https://doi.org/10.1017/CBO9780511574962"
          " (Cambridge University Press, 1999; 站内有" (LINK "译文" "cml.html") ")")
    (Item "Joe Armstrong" "Making reliable distributed systems in the presence of software errors"
          "http://erlang.org/download/armstrong_thesis_2003.pdf"
          " (博士论文, KTH, 2003): Erlang/OTP, " (Q "任其崩溃") "与监督树")
    (Item "Joe Armstrong" "A history of Erlang"
          "https://doi.org/10.1145/1238844.1238850"
          " (HOPL III, 2007)")
    (Item "Simon Peyton Jones, Roman Leshchinskiy, Gabriele Keller, Manuel M. T. Chakravarty"
          "Harnessing the multicores: nested data parallelism in Haskell"
          "https://drops.dagstuhl.de/entities/document/10.4230/LIPIcs.FSTTCS.2008.1769"
          " (FSTTCS 2008): Data Parallel Haskell, 嵌套数据并行的向量化")
    (Item "Robert L. Bocchino Jr., Vikram S. Adve, Danny Dig, Sarita V. Adve, Stephen Heumann, Rakesh Komuravelli, Jeffrey Overbey, Patrick Simmons, Hyojin Sung, Mohsen Vakilian"
          "A type and effect system for deterministic parallel Java"
          "https://doi.org/10.1145/1640089.1640097"
          " (OOPSLA 2009): 用区域与效应保证并行程序的确定性")
    (Item "Simon Marlow, Patrick Maier, Hans-Wolfgang Loidl, Mustafa K. Aswad, Phil Trinder"
          "Seq no more: better strategies for parallel Haskell"
          "http://simonmar.github.io/bib/papers/strategies.pdf"
          " (Haskell Symposium 2010): 重新设计的求值策略")
    (Item "Gabriele Keller, Manuel M. T. Chakravarty, Roman Leshchinskiy, Simon Peyton Jones, Ben Lippmeier"
          "Regular, shape-polymorphic, parallel arrays in Haskell"
          "https://www.cs.tufts.edu/~nr/cs257/archive/simon-peyton-jones/RArrays.pdf"
          " (ICFP 2010): Repa")
    (Item "Matthew Fluet, Mike Rainey, John Reppy, Adam Shaw" "Implicitly threaded parallelism in Manticore"
          "https://doi.org/10.1017/S0956796810000201"
          " (ICFP 2008; JFP 20(5-6), 2010): 在ML方言中结合隐式并行与CML式的显式并发")
    (Item "Manuel M. T. Chakravarty, Gabriele Keller, Sean Lee, Trevor L. McDonell, Vinod Grover"
          "Accelerating Haskell array codes with multicore GPUs"
          "https://doi.org/10.1145/1926354.1926358"
          " (DAMP 2011): Accelerate, 嵌入Haskell的GPU数组语言")
    (Item "Simon Marlow, Ryan Newton, Simon Peyton Jones" "A monad for deterministic parallelism"
          "http://simonmar.github.io/bib/papers/monad-par.pdf"
          " (Haskell Symposium 2011): Par单子")
    (Item "Lindsey Kuper, Ryan R. Newton" "LVars: lattice-based data structures for deterministic parallelism"
          "https://doi.org/10.1145/2502323.2502326"
          " (FHPC 2013): 只能沿格单调增长的共享变量")
    (Item "Lindsey Kuper, Aaron Turon, Neelakantan R. Krishnaswami, Ryan R. Newton"
          "Freeze after writing: quasi-deterministic parallel programming with LVars"
          "https://www.cl.cam.ac.uk/~nk480/lvish-popl.pdf"
          " (POPL 2014): LVish")
    (Item "Troels Henriksen, Niels G. W. Serup, Martin Elsman, Fritz Henglein, Cosmin E. Oancea"
          "Futhark: purely functional GPU-programming with nested parallelism and in-place array updates"
          "https://futhark-lang.org/publications/pldi17.pdf"
          " (PLDI 2017)")
    (Item "Rob Pike" "Concurrency is not parallelism" "https://go.dev/blog/waza-talk"
          " (Heroku Waza大会的演讲, 2012): 从Go的角度区分并发与并行"))
   (H3 "事务内存与无锁数据结构")
   (Ul
    (Item "R. Kent Treiber" "Systems programming: coping with parallelism"
          "https://dominoweb.draco.res.ibm.com/reports/rj5118.pdf"
          " (IBM Research Report RJ 5118, 1986): Treiber栈, 用CAS实现的无锁栈")
    (Item "Maurice Herlihy, J. Eliot B. Moss" "Transactional memory: architectural support for lock-free data structures"
          "https://doi.org/10.1145/165123.165164"
          " (ISCA 1993): 硬件事务内存")
    (Item "Nir Shavit, Dan Touitou" "Software transactional memory"
          "https://doi.org/10.1145/224964.224987"
          " (PODC 1995; Distributed Computing 10, 1997)")
    (Item "Maged M. Michael, Michael L. Scott" "Simple, fast, and practical non-blocking and blocking concurrent queue algorithms"
          "https://www.cs.rochester.edu/u/scott/papers/1996_PODC_queues.pdf"
          " (PODC 1996): Michael–Scott队列")
    (Item "Tim Harris, Simon Marlow, Simon Peyton Jones, Maurice Herlihy" "Composable memory transactions"
          "http://simonmar.github.io/bib/papers/stm.pdf"
          " (PPoPP 2005): Haskell的STM, retry与orElse使事务可以组合")
    (Item "Tim Harris, James Larus, Ravi Rajwar" "Transactional Memory"
          "https://doi.org/10.2200/S00272ED1V01Y201006CAC011"
          " (第2版, Morgan & Claypool, 2010): 综述")
    (Item "Aaron Turon" "Reagents: expressing and composing fine-grained concurrency"
          "https://www.ccs.neu.edu/home/turon/reagents.pdf"
          " (PLDI 2012): 可组合的细粒度并发原语"))
   (H3 "内存模型")
   (Ul
    (Item "Sarita V. Adve, Kourosh Gharachorloo" "Shared memory consistency models: a tutorial"
          "https://doi.org/10.1109/2.546611"
          " (IEEE Computer 29(12), 1996)")
    (Item "Hans-J. Boehm" "Threads cannot be implemented as a library"
          "https://doi.org/10.1145/1065010.1065042"
          " (PLDI 2005): 不在语言层面规定内存模型, 编译器优化就可能破坏多线程程序")
    (Item "Jeremy Manson, William Pugh, Sarita V. Adve" "The Java memory model"
          "https://rsim.cs.illinois.edu/Pubs/popl05.pdf"
          " (POPL 2005)")
    (Item "Hans-J. Boehm, Sarita V. Adve" "Foundations of the C++ concurrency memory model"
          "https://doi.org/10.1145/1375581.1375591"
          " (PLDI 2008): 无数据竞争的程序有顺序一致的语义")
    (Item "Peter Sewell, Susmit Sarkar, Scott Owens, Francesco Zappa Nardelli, Magnus O. Myreen"
          "x86-TSO: a rigorous and usable programmer's model for x86 multiprocessors"
          "https://www.cl.cam.ac.uk/~pes20/weakmemory/cacm.pdf"
          " (CACM 53(7), 2010)")
    (Item "Mark Batty, Scott Owens, Susmit Sarkar, Peter Sewell, Tjark Weber" "Mathematizing C++ concurrency"
          "https://www.cl.cam.ac.uk/~pes20/cpp/popl085ap-sewell.pdf"
          " (POPL 2011): C++11内存模型的形式化")
    (Item "Jade Alglave, Luc Maranget, Michael Tautschnig"
          "Herding cats: modelling, simulation, testing, and data-mining for weak memory"
          "https://arxiv.org/abs/1308.6810"
          " (TOPLAS 36(2), 2014): 用统一框架描述各种硬件内存模型, cat语言与herd工具")
    (Item "Jeehoon Kang, Chung-Kil Hur, Ori Lahav, Viktor Vafeiadis, Derek Dreyer"
          "A promising semantics for relaxed-memory concurrency"
          "https://sf.snu.ac.kr/publications/promising.pdf"
          " (POPL 2017): 用" (Q "承诺") "解决凭空产生值 (out-of-thin-air) 的问题")
    (Item "Ori Lahav, Viktor Vafeiadis, Jeehoon Kang, Chung-Kil Hur, Derek Dreyer" "Repairing sequential consistency in C/C++11"
          "https://plv.mpi-sws.org/scfix/paper.pdf"
          " (PLDI 2017)")
    (Item "Stephen Dolan, KC Sivaramakrishnan, Anil Madhavapeddy" "Bounding data races in space and time"
          "https://kcsrk.info/papers/pldi18-memory.pdf"
          " (PLDI 2018): OCaml 5的内存模型, 数据竞争的影响在空间和时间上都是局部的"))
   (H3 "并发程序逻辑")
   (Ul
    (Item "Susan Owicki, David Gries" "An axiomatic proof technique for parallel programs I"
          "https://doi.org/10.1007/BF00268134"
          " (Acta Informatica 6(4), 1976): 并行程序的Hoare逻辑, 无干扰条件")
    (Item "Cliff B. Jones" "Tentative steps toward a development method for interfering programs"
          "https://doi.org/10.1145/69575.69577"
          " (TOPLAS 5(4), 1983): 依赖/保证 (rely/guarantee)")
    (Item "Peter W. O'Hearn" "Resources, concurrency, and local reasoning"
          "https://doi.org/10.1016/j.tcs.2006.12.035"
          " (TCS 375(1-3), 2007): 并发分离逻辑")
    (Item "Stephen Brookes" "A semantics for concurrent separation logic"
          "https://doi.org/10.1016/j.tcs.2006.12.034"
          " (TCS 375(1-3), 2007): 并发分离逻辑的可靠性")
    (Item "Viktor Vafeiadis, Matthew Parkinson" "A marriage of rely/guarantee and separation logic"
          "https://www.cl.cam.ac.uk/techreports/UCAM-CL-TR-687.pdf"
          " (CONCUR 2007; 链接为技术报告版): RGSep")
    (Item "Stephen Brookes, Peter W. O'Hearn" "Concurrent separation logic"
          "https://doi.org/10.1145/2984450.2984457"
          " (ACM SIGLOG News 3(3), 2016): 回顾")
    (Item "Ralf Jung, Jacques-Henri Jourdan, Robbert Krebbers, Derek Dreyer"
          "RustBelt: securing the foundations of the Rust programming language"
          "https://people.mpi-sws.org/~dreyer/papers/rustbelt/paper.pdf"
          " (POPL 2018): 在Iris中证明Rust类型系统及其含unsafe代码的并发库的可靠性"))
   (H3 "课程")
   (Ul
    (Item "" "CMU 15-210: Parallel and Sequential Data Structures and Algorithms"
          "https://www.cs.cmu.edu/~15210/"
          ": 以功和深度为代价模型, 用函数式风格讲并行算法; 教材是Acar和Blelloch的"
          (LINK "Algorithms: Parallel and Sequential" "https://sites.google.com/site/umutacar/algorithms-book")
          ", 站内有" (LINK "译文" "cmu15210.html"))
    (Item "" "CMU 15-150: Functional Programming" "https://www.cs.cmu.edu/~15150/"
          ": 用SML讲函数式编程, 也讲功与深度的分析, 是15-210的先修课")
    (Item "" "CMU 15-418/618: Parallel Computer Architecture and Programming" "https://www.cs.cmu.edu/~418/")
    (Item "" "MIT 6.172: Performance Engineering of Software Systems"
          "https://ocw.mit.edu/courses/6-172-performance-engineering-of-software-systems-fall-2018/"
          " (OCW, 2018): 包括Cilk与多线程算法")
    (Item "" "Berkeley CS267: Applications of Parallel Computers" "https://sites.google.com/lbl.gov/cs267-spr2025"
          " (2025): 科学计算中的并行"))
   (H3 "书")
   (Ul
    (Item "Simon Marlow" "Parallel and Concurrent Programming in Haskell"
          "https://simonmar.github.io/pages/pcph.html"
          " (O'Reilly, 2013): 前半讲确定性并行 (策略, Par单子, Repa, Accelerate), 后半讲并发 (MVar, STM, 异步异常, 分布式编程)")
    (Item "Gregory R. Andrews" "Foundations of Multithreaded, Parallel, and Distributed Programming"
          "https://www2.cs.arizona.edu/~greg/mpdbook/"
          " (Addison-Wesley, 2000)")
    (Item "Allen B. Downey" "The Little Book of Semaphores" "https://greenteapress.com/wp/semaphores/"
          ": 用信号量解各种同步问题")
    (Item "Brian Goetz, Tim Peierls, Joshua Bloch, Joseph Bowbeer, David Holmes, Doug Lea" "Java Concurrency in Practice"
          "https://jcip.net/" " (Addison-Wesley, 2006)")
    (Item "Anthony Williams" "C++ Concurrency in Action"
          "https://www.manning.com/books/c-plus-plus-concurrency-in-action-second-edition"
          " (第2版, Manning, 2019)")
    (Item "Maurice Herlihy, Nir Shavit, Victor Luchangco, Michael Spear" "The Art of Multiprocessor Programming"
          "https://shop.elsevier.com/books/the-art-of-multiprocessor-programming/herlihy/978-0-12-415950-1"
          " (第2版, Morgan Kaufmann, 2020; 第1版2008只有前两位作者): 并发数据结构与同步的理论和实践")
    (Item "Paul E. McKenney" "Is Parallel Programming Hard, And, If So, What Can You Do About It?"
          "https://www.kernel.org/pub/linux/kernel/people/paulmck/perfbook/perfbook.html"
          ": 免费, 持续更新; 作者是Linux内核RCU的维护者")
    (Item "Mara Bos" "Rust Atomics and Locks" "https://mara.nl/atomics/"
          " (O'Reilly, 2023; 可在线免费阅读): 原子操作, 内存序与锁的实现")
    (Item "Steve Klabnik, Carol Nichols" "The Rust Programming Language"
          "https://doc.rust-lang.org/book/ch16-00-concurrency.html"
          ": 第16章" (Q "Fearless Concurrency") ", 所有权与类型系统如何排除数据竞争"))
   ))
