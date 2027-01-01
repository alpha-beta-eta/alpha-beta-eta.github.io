#lang racket
(provide planner_p16)
(require "planner_defs.rkt")
;formulas as S-expressions: lists are (...), vectors are [...],
;greek names become MathML letters, other symbols are typewriter
(define greek
  `((phi . ,$phi) (theta . ,$theta) (psi . ,$psi) (omega . ,$omega) (= . ,$=)))
(define (Fm x)
  (cond ((assq x greek) => cdr)
        ((symbol? x) (Tt (symbol->string x)))
        ((number? x)
         (Mn (number->string x) #:attr* '((mathvariant "monospace"))))
        ((vector? x) (bra0 (apply FmGap (map Fm (vector->list x)))))
        (else (par0 (apply FmGap (map Fm x))))))
(define FmGap split2)
;f is realized by g
(define (By f g) (Txt (Fm f) "由" (Fm g) "实现"))
(define (Say f g) (Txt "设" (By f g)))
;premises are stacked as in the thesis, subderivations are indented
(define (Stack . row*) (apply Tab "left" (map list row*)))
(define (Ind . x*) (apply : (Mspace #:attr* '((width "2.5em"))) x*))
(define (Dots) (: (Mspace #:attr* '((width "3em"))) $..v))
(define (Sub . row*) (Ind (apply Stack row*)))
(define (SubVar x . row*)
  (Ind (Txt x) (Mo "|" #:attr* '((stretchy "true") (symmetric "true")))
       (apply Stack row*)))
(define (Rl name . j*)
  (Div (P (B name)) (MB (apply &rule j*))))
(define (Bib . x*) (apply Li x*))
(define planner_p16
  (list
   (Sec "8.2" "综合理论")
   (SSec "8.2.1" "实现")
   (SSec "8.2.1.1" "量词演算的实现")
   (P "我们想要表明如何使用图式来过程性地表达谓词演算中某些构造性的逻辑有效句子的含义. "
      "经典上, 直觉主义逻辑被用来证明构造性的句子. 然而, 这种语言与下推图式自动机之间的联系有些间接. "
      "我们需要定义图式" (C "g") "实现公式" $phi "这一概念. 粗略地说, " (C "g") "实现" $phi
      ", 如果它告诉我们怎样依照" $phi "的逻辑联结词从" $phi "的子公式计算出" $phi "的值. Kleene的"
      (Q (C "g") "实现" $phi) "的概念是通过对" $phi "的结构进行归纳来定义的:")
   (P "对于{项}. 当" $phi "是项时, " (C "g") "实现" $phi ", 如果" (C "g") "为真当且仅当" $phi
      "为真. 例如, " (C "(P (F w) z)") "实现" (C "(P (F w) z)") ".")
   (P "对于{and...}. " (C "g") "实现" (: $phi $= (Fm '(and theta psi))) ", 如果" (C "(g 0)") "实现"
      $theta "而" (C "(g 1)") "实现" $psi ". 注意" (C "g") "实际上是伪装起来的两个函数.")
   (P "对于{or...}. " (C "g") "实现" (: $phi $= (Fm '(or theta psi))) ", 如果每当" (C "(g 0)")
      "为假时" (C "(g 1)") "实现" $psi ", 且每当" (C "(g 0)") "不为假时" (C "(g 1)") "实现" $theta ".")
   (P "对于{implies...}. " (C "g") "实现" (: $phi $= (Fm '(implies theta psi))) ", 如果每当" (C "h")
      "实现" $theta "时" (C "(g h)") "实现" $psi ".")
   (P "对于{not...}. " (C "g") "实现" (: $phi $= (Fm '(not theta))) ", 如果没有" (C "h") "使得"
      (C "(g h)") "实现" $theta ".")
   (P "对于{all...}. " (C "g") "实现" (: $phi $= (Fm '(all x #(theta x)))) ", 如果对于所有" (C "x")
      "都有" (C "(g x)") "实现" (Fm '#(theta x)) ".")
   (P "对于{some...}. " (C "g") "实现" (: $phi $= (Fm '(some x #(theta x)))) ", 如果" (C "(g 1)")
      "实现" (Fm '#(theta (g 0))) ".")
   (P "考虑以下公式, 我们将称其为" $phi ":")
   (Cb "
(implies
  (some x
    (implies (A x) (B x)))
  (implies (all x (A x)) (some x (B x))))
")
   (P "我们断言, 下面定义的函数" (C "g") "实现" $phi ".")
   (Cb "
g = (lambda h (lambda k (lambda s
      (if s = 0
          then (h 0)
          else ((h 1) (k (h 0)))))))
")
   (MB (Stack
        (Sub
         (Txt "假设" (Fm 'h) "实现" (Fm '(some x (implies (A x) (B x)))))
         (Txt (Fm '(h 1)) "实现" (Fm '(implies (A (h 0)) (B (h 0)))))
         (Sub
          (Txt "假设" (Fm 'k) "实现" (Fm '(all x (A x))))
          (Txt (Fm '(k (h 0))) "实现" (Fm '(A (h 0))))
          (Txt (Fm '((h 1) (k (h 0)))) "实现" (Fm '(B (h 0))))
          (Txt (Fm '(((g h) k) 1)) "实现" (Fm '(B (((g h) k) 0))))
          (Txt (Fm '((g h) k)) "实现" (Fm '(some x (B x)))))
         (Txt (Fm '(g h)) "实现" (Fm '(implies (all x (A x)) (some x (B x))))))
        (Txt (Fm 'g) "实现" $phi)))
   (P "我们感兴趣的是知道一个公式何时可以构造性地实现.")
   ((theorem) (B "[带函数参数的递归图式的实现定理]") " 如果" $phi "在直觉主义逻辑中可证, 那么"
              $phi "可由一个带函数参数的递归图式实现.")
   (P "实现定理代表了通往构造性计算理论的一种途径. 给定作为输入的某些其他对象的描述, "
      "从我们想要得到的那种对象的描述出发, 我们推导出一个计算我们的目标的程序. "
      "实际上, 我们将证明对于直觉主义逻辑而言, 实现函数可以做成原始递归的. "
      "这个证明是对于整数的标准证明的轻微修改. 它是对于PLANNER的演绎系统的类似证明的热身. "
      "然而, 在PLANNER中, 我们的构造性实现需要递归函数的全部能力.")
   ((proof)
    "以下证明是对于使用自然演绎的直觉主义证明的结构进行归纳. 它只是直接地卷起和展开定义. "
    "只要稍下一点功夫, 我们就能让PLANNER来创造出这个证明."
    (Rl "{and引入}"
        (Stack (Say 'theta 'g) (Say 'psi 'h))
        (By '(and theta psi) '(lambda s (if (s = 0) then g else h))))
    (Rl "{and消去}"
        (Say '(and theta psi) 'g)
        (Stack (By 'theta '(g 0)) (By 'psi '(g 1))))
    (Rl "{or引入}"
        (Say 'psi 'g)
        (Stack (By '(or theta psi) '(lambda t (if t = 0 then false else g)))
               (By '(or psi theta) '(lambda t (if t = 0 then true else g)))))
    (Rl "{or消去}"
        (Stack
         (Say '(or theta psi) 'g)
         (Sub (Txt $theta "假设; 假设" (By 'theta 'h))
              (Dots)
              (Txt "最终推出比如说" $omega ", 根据归纳假设, 它由" (Fm '(m h))
                   "实现, 其中" (Fm 'm) "是某个递归函数"))
         (Sub (Txt $psi "假设; 假设" (By 'psi 'k))
              (Dots)
              (Txt "最终推出" $omega ", 根据归纳假设, 它由" (Fm '(l k))
                   "实现, 其中" (Fm 'l) "是某个递归函数")))
        (By 'omega '(if (g 0) then (m (g 1)) else (l (g 1)))))
    (Rl "{implies引入}"
        (Sub (Txt $omega "假设; 假设" (By 'omega 'h))
             (Dots)
             (Txt "最终推出比如说" $psi ", 根据归纳假设, 它由" (Fm '(g h))
                  "实现, 其中" (Fm 'g) "是某个递归函数"))
        (By '(implies omega psi) '(lambda h (g h))))
    (Rl "{implies消去}"
        (Stack (Say '(implies omega psi) 'g) (Say 'omega 'h))
        (By 'psi '(g h)))
    (Rl "{neg引入}"
        (Sub (Txt $omega "假设; 假设" (By 'omega 'h))
             (Dots)
             (Txt "最终推出比如说" (Fm '(not psi)) ", 根据归纳假设, 它由" (Fm '(g h))
                  "实现, 其中" (Fm 'g) "是某个递归函数")
             (Txt "最终推出" $psi ", 根据归纳假设, 它由" (Fm '(k h))
                  "实现, 其中" (Fm 'k) "是某个递归函数"))
        (Stack
         (Txt (Fm '(not omega)) "由任意的函数实现, 因为不可能既有")
         (Txt (By '(not psi) '(g h)) ", 又有" (By 'psi '(k h)))))
    (Rl "{all引入}"
        (SubVar (Fm 'x)
                (Dots)
                (Txt "最终推出比如说" (Fm '#(omega x)) ", 根据归纳假设, 它由" (Fm '(g x))
                     "实现, 其中" (Fm 'g) "是某个递归函数"))
        (By '(all x #(omega x)) '(lambda x (g x))))
    (Rl "{all消去}"
        (Say '(all x #(omega x)) 'g)
        (Txt "对于某个项" (Fm 't) "的" (Fm '#(omega t)) "; 由" (Fm '(g t)) "实现"))
    (Rl "{exist引入}"
        (Txt (Say '#(omega t) 'g) ", 其中" (Fm 't) "是一个项")
        (By '(exist x #(omega x)) '(lambda s (if (s = 0) then t else g))))
    (Rl "{exist消去}"
        (Stack
         (Say '(some x #(omega x)) 'g)
         (SubVar (Fm 'x)
                 (By '#(omega x) '(g 1))
                 (Dots)
                 (Txt "最终推出比如说" $psi ", 其中" (Fm 'x) "不自由出现;")
                 (Txt "根据归纳假设,&nbsp;" (By 'psi '(m (g 0) (g 1))) ", 其中" (Fm 'm) "是某个递归函数")))
        $psi)
    (P "因此我们完成了归纳证明."))
   ((theorem) (B "[直觉主义实现定理]") " 对于每个递归图式" (C "P") ", 我们可以能行地找到一个一阶公式"
              (Fm '#(theta x y)) "使得" (C "P") "是完全的当且仅当" (Fm '(all x (some y #(theta x y))))
              "在直觉主义逻辑中可证. 此外, 程序" (C "P") "在输入" (C "x") "上收敛到值" (C "y") "当且仅当"
              (Fm '#(theta x y)) "在直觉主义逻辑中可证. 我们假定图式中的所有未解释的函数符号都是完全的. "
              "{译注: 这里的" (Q "实现") "原文是Implementation, 而不是上文的Realization.}")
   (P "我们将给出一个例子, 说明如何对于以下出自Paterson的程序构造公式" $theta ":")
   (Cb "
(g x) = (if (T (F x))
            then (h x (F x))
            else x)

(h x y) =
  (if (T (F (F y)))
      then x
   elseif (T (F x))
      then (h (F x) (F (F y)))
   else (g (F x)))
")
   (P "通过将递归方程直接翻译到量词演算之中, 我们就能得到所需要的公式. 这些公式在意图上类似于Manna的那些公式, "
      "然而我们只需使用直觉主义逻辑就能得到所要求的结果. 要构造的公式" (Fm '#(theta x y))
      "是以下三个公式的合取, 其中" (Q (C "iff")) "是" (Q "当且仅当") "的缩写:")
   (Cb "
(iff
  (PG x y)
  (or
    (and (T (F x)) (PH x (F x) y))
    (and (not (T (F x))) (y = x))))

(all x1 x2 y
  (iff
    (PH x1 x2 y)
    (or
      (and (T (F (F x2))) (y = x1))
      (and
        (not (T (F (F x2))))
        (T (F x1))
        (PH (F x1) (F (F x2)) y))
      (and
        (not (T (F (F x2))))
        (not (T (F x1)))
        (PG (F x1) y)))))

(all x (or (T x) (not (T x))))
")
   (P "{译注: 原文第一个公式中的" (C "(not (T (F x)))") "漏掉了一个右括号, 而在公式末尾多出一个, 应为笔误.}")
   (P "最后一个陈述来自于我们假定所有未解释的函数都是完全的这一事实. 图式" (C "g") "的确是完全的.")
   (P "甚至在添加了选择子和构造子之后, 实现定理仍然能够以标准的方式证明. 我们引入谓词" (C "atom")
      ", 它测试其参数是否是原子的 (从而不能使用选择子将其拆开). 以下规则被添加到直觉主义逻辑之中:")
   (MB (&rule
        (Stack
         (Say '(all x (implies (atom x) #(theta x))) 'g)
         (SubVar (&cm (Fm 'x) (Fm 'y))
                 (Txt (Fm '#(theta x)) "假设; 假设" (By '#(theta x) '(m x)))
                 (Txt (Fm '#(theta y)) "假设;&nbsp;" (By '#(theta y) '(m y)))
                 (Dots)
                 (Txt "根据归纳假设, 最终推出" (Fm '#(theta (c x y))) ", 设其由" (Fm '(h m x y)) "实现")))
        (Stack
         (Txt (Fm '(all x #(theta x))) "由以下函数实现")
         (: (Fm '(k x)) $=
            (pare (Stack (FmGap (Fm 'if) (Fm '(atom x)))
                         (Ind (FmGap (Fm 'then) (Fm '(g x))))
                         (Ind (FmGap (Fm 'else) (Fm '(h k (s1 x) (s2 x)))))))))))
   (P "{译注: 结论的最后一行原文写作" (C "(h k (s1 z) (s2 z))") ", 其中的" (C "z") "应为" (C "x") ".}")
   (P "有时从替换运算符" (C "r1") "和" (C "r2") "可以获得效率的提升, 它们满足")
   (Indent
    (P "如果" (C "x = (s1 z)") "且" (C "y = (s2 z)") ", 那么在" (C "(r1 z w)") "之后我们有"
       (C "(s1 z) = w") "且" (C "(s2 z) = y") ".")
    (P "如果" (C "x = (s1 z)") "且" (C "y = (s2 z)") ", 那么在" (C "(r2 z w)") "之后我们有"
       (C "(s1 z) = x") "且" (C "(s2 z) = w") "."))
   (P "我们将允许使用选择子和替换运算符的图式称为列表结构图式. 两个图式被称为是(作为列表结构图式)等价的, "
      "如果对于未解释的函数符号的所有解释它们都是相同的函数. 对于没有显式包含"
      (C* "s1" "s2" "r1") "或" (C "r2") "的图式, 列表结构等价与副作用等价相同. "
      "我们在上面已经表明如何构造一个项的全域使得两个图式是副作用等价的当且仅当它们在项的论域上等价. "
      "当允许使用替换运算符时, 不可能将项的全域用作通用的解释域.")
   (Sec "8.3" "当前的问题和未来的工作")
   (P "我们怎样才能更精确地刻画需要使用递归或并行控制结构的函数与只需要简单的迭代程序结构的函数之间的差异呢? "
      "判定任意给定的递归图式是否可以重写为程序图式的问题当然是不可判定的. "
      "我们想要找到具有独立意义的一般性判据, 其足以保证一个递归图式不能重写为程序图式.")
   (P "人们普遍同意计算理论目前的状况不佳. 三个主要领域 (自动机理论, 递归函数论, 特例技巧) 都不适用于实际的程序. "
      "我们可以将我们的困境与应用物理学的情况作对比. 应用物理学家发现, 无论是设计他的实验还是解释实验的结果, "
      "理解基本的物理定律都是必不可少的. 在编程中, 没有已知的这样的基本定律和原理. "
      "递归函数论设定了什么是可能的最外层极限. 很少有理论比它更优雅. "
      "然而, 经典的递归函数论处理的是部分递归函数的指标而非程序的含义, 这一事实从根本上限制了该理论的适用性. "
      "例如, 递归定理说对于任意可接受的Gödel编号都存在不动点. "
      "几乎所有递归函数论的经典定理都可以仅使用关于部分递归函数的指标的Gödel公理推导出来. "
      "类似地, 递归函数的复杂性理论可以从Blum的关于指标的公理推导出来. "
      "自动机理论家已经能够发现各种受限的自动机类的一些结构, 例如有限状态机, 下推机, 以及空间和时间有界的机器. "
      "然而, 由于所发展的理论主要关心的是被视为接受器的特殊机器的封闭性质和复杂性性质, 它对于真实的计算机程序的适用性有限. "
      "大多数程序的结构方式并不符合落入某个特殊机器类的要求. "
      "一些理论家希望, 在我们拥有大量领域相关知识的非常狭窄的算法领域中研究足够多的例子, "
      "我们就可以按照Bacon的方式归纳出一个计算理论. 对于诸如整数可以多快相乘以及矩阵可以多快相乘这样的问题, "
      "已经有了深入的研究. 搜索和排序理论的研究对于构造统一的计算理论而言似乎更为相关, "
      "因为它们关心的是基本的计算能力.")
   (P "以图式的方式研究程序的性质提供了数个优势. 图式可以用现实的方式来编程. 它们反映了应用中所使用的程序的结构. "
      "使用它们我们可以精确地定义结构性质. 结构类的性质可以得到证明. "
      "图式给了我们一种工具, 借此我们可以严格地表述和证明每个程序员直觉上知道的陈述. "
      "我们已使用图式在编程语言的语义扩展和句法扩展之间作出了某种区分. "
      "要求函数是未解释的这一限制的意图在于试图防止我们的数学落入Perlis喜欢称之为"
      (Q "Turing机焦油坑") "的境地. 通过使用未解释的函数符号, 我们可以证明关于程序类的分析性和构造性定理. "
      "在分析理论中, 阐述的是结构类的数学性质. 在构造理论中, 阐述的是从诸如PLANNER这样的面向目标的语言构造图式的过程. "
      "这个意图只是部分实现了, 我们必须寻找其他自然的数学结构来施加于我们的图式之上, "
      "以获得一个更为现实的关于编程语言的语义扩展的理论. "
      "我们正在继续研究从编程语言的以下扩展之中可以获得怎样的效率提升:")
   (Ul (Li "递归")
       (Li "回溯控制结构")
       (Li "PLANNER原语")
       (Li "作为一种类型的位置")
       (Li "重置")
       (Li "自由标识符")
       (Li "并行求值")
       (Li "构造子的替换运算符")
       (Li "作为原语的同一性测试"))
   (Ch "11" "参考文献")
   (Ul
    (Bib "Balzer, R. " (Q "Dataless programming") " Proceedings FJCC, 1967.")
    (Bib "Balzer, R. " (Q "EXDAMS - Extendable Debugging and Monitoring System")
         " Proc. SJCC 1969, 34. May, 1969.")
    (Bib "Balzer, R. M. " (Q "On the Future of Computer Program Specification and Organization")
         " December 1970.")
    (Bib "Black, F. 1964. " (Q "A Deductive Question Answering System")
         " Doctoral Dissertation, Harvard University, Cambridge, Mass.")
    (Bib "Bobrow D., Teitelman W., and Darley L. " (Q "The BBN-LISP System") ".")
    (Bib "Cooper, D. C. " (Q "The Equivalence of Certain Computations")
         " The Computer Journal, Vol. 9, no. 1.")
    (Bib "Conway, Melvin E. " (Q "A Multiprocessor System Design")
         " AFIPS Conference Proceedings, XXIV (Fall, 1963), 139-146.")
    (Bib "Dahl, O., and Nygaard, K. " (Q "SIMULA - an ALGOL-Based Simulation Language")
         " CACM. Sept. 1966.")
    (Bib "Davies, D. J. M. POPLER: A POP-2 PLANNER. MIP-89. School of A-I. University of Edinburgh.")
    (Bib "Dennis, Jack B. " (Q "Programming Generality, Parallelism and Computer Architecture")
         " Computation Structures Group Memo No. 32. August 1968.")
    (Bib "Earley Jay. " (Q "Toward an Understanding of Data Structures")
         " Computer Science Department, University of California, Berkeley.")
    (Bib "Evans, T. G. " (Q "A Heuristic Program to Solve Geometric-Analogy Problems")
         " Proceedings Spring Joint Computer Conference. 1964.")
    (Bib "Fikes, R. " (Q "Ref-Arf: A System for Solving Problems Stated as Procedures")
         " Artificial Intelligence (1970).")
    (Bib "Fisher, D. A. " (Q "Control Structures for Programming Languages") " 1970.")
    (Bib "Floyd, R. W. " (Q "Assigning meanings to Programs")
         " Proceedings of Symposia in Applied Mathematics. Volume XIX.")
    (Bib "Floyd, R. W. " (Q "Nondeterministic Algorithms") " JACM. Oct. 1967.")
    (Bib "Green, C. C. and Raphael B. " (Q "Research on Intelligent Question-answering Systems")
         " May 1967.")
    (Bib "Green C. C. " (Q "Application of Theorem Proving to Problem Solving") " Proc. IJCAI.")
    (Bib "Guzman, A. " (Q "Some Aspects of Pattern Recognition by Computer")
         " M.S. thesis, Massachusetts Institute of Technology, 1967.")
    (Bib "Guzman, A. and McIntosh, H. V. " (Q "Convert")
         " Communications of the Association for Computing Machinery, August, 1966.")
    (Bib "Hewitt, C. " (Q "PLANNER: a Language for Proving Theorems")
         " Artificial Intelligence Memo 137, Massachusetts Institute of Technology (project MAC), July 1967.")
    (Bib "Hewitt, C. " (Q "PLANNER: A Language for Manipulating Models and Proving Theorems in a Robot")
         " Proceedings of the International Joint Conference on Artificial Intelligence. "
         "Washington D. C. May 1969.")
    (Bib "Hewitt, C. " (Q "Procedural Embedding of Knowledge in PLANNER")
         ". Proceedings of the Second International Joint Conference on Artificial Intelligence. "
         "London Sept. 1971.")
    (Bib "Hewitt, C. " (Q "Description and Theoretical Analysis (using Schemata) of PLANNER: "
                          "A Language for Proving Theorems and Manipulating Models in a Robot")
         " Phd. Feb. 1971.")
    (Bib "Hewitt, C. " (Q "Functional Abstraction in LISP and PLANNER")
         " Artificial Intelligence Memo 151. January 1968. "
         "Massachusetts Institute of Technology (project MAC).")
    (Bib "Hewitt, C. " (Q "Teaching Procedures in Humans and Robots")
         " Conference on Structural Learning. April 5, 1970. Philadelphia, Pa. "
         "Journal of Structural Learning.")
    (Bib "Hewitt, C. and Paterson M. " (Q "Comparative Schematology")
         " Record of Project MAC Conference on Concurrent Systems and Parallel Computation. "
         "June 2-5, 1970. Available from ACM.")
    (Bib "Kaplan, D. M. " (Q "Correctness of a Compiler for ALGOL-like Programs")
         " Stanford A.I. Memo No. 48.")
    (Bib "Kay, Alan C. " (Q "Reactive Engine") " Ph. D. thesis at University of Utah, 1970.")
    (Bib "Kellogg, C. " (Q "A Natural Language Compiler for On-line Data Management")
         " Proc. of FJCC, 1968. pp. 473-492.")
    (Bib "Kleene, S. C. " (Q "Introduction to Metamathematics") " Van Nostrand.")
    (Bib "Manna Z. and Waldinger R. J. " (Q "Towards Automatic Program Synthesis") " July 1970.")
    (Bib "McCarthy, J. 1959. " (Q "Programs with Common Sense")
         ", Proceedings of the Symposium on Mechanisation of Thought Processes, "
         "National Physical Laboratory, Teddington, England, London: H. M. Stationery Office, pp. 75-84.")
    (Bib "McCarthy, J.; Abrahams, Paul W.; Edwards, Daniel J.; Hart, Timothy P.; and Levin, Michael I. "
         (Q "Lisp 1.5 Programmer's Manual") ", M. I. T. Press.")
    (Bib "McCarthy, J. " (Q "A Basis for a Mathematical Theory of Computation")
         " Computer Programming and Formal Systems. North-Holland, Amsterdam 1967.")
    (Bib "McCarthy, J. " (Q "Definitions of New Data Types in ALGOL X") " ALGOL Bulletin. Oct. 1964.")
    (Bib "McCarthy, J. and Hayes, P. "
         (Q "Some Philosophical Problems from the Standpoint of Artificial Intelligence")
         " Stanford A. I. Memo 73.")
    (Bib "Minsky, Marvin. " (Q "Matter, Mind, and Models")
         " in Semantic Information Processing. pp. 425-432.")
    (Bib "Minsky, Marvin. (ed.) " (Q "Semantic Information Processing")
         " M.I.T. Press, Cambridge, Mass., 1968.")
    (Bib "Minsky, Marvin. " (Q "Form and Content in Computer Science") " JACM. Jan. 1970.")
    (Bib "Newell, A., Shaw, J. C., and Simon, H. A. " (Q "Report on a General Problem-solving Program")
         " Proceedings of the International Conference on Information Processing, "
         "Paris: UNESCO House, pp. 256-264.")
    (Bib "Paterson, M. S. " (Q "Equivalence Problems in a Model of Computation")
         " Ph. D. Thesis University of Cambridge. August 1967.")
    (Bib "Paterson, M. S. " (Q "Program Schemata") " Machine Intelligence III.")
    (Bib "Perlis, A. J. " (Q "The Synthesis of Algorithmic Systems") " JACM. Jan. 1967.")
    (Bib "Raphael B. " (Q "The Frame Problem in Problem-solving Systems") " June 1970.")
    (Bib "Rulifson, Johns; Waldinger, Richard; and Derksen, Jan. "
         (Q "A Language for Writing Problem-Solving Programs") " IFIP 1971.")
    (Bib "Rovner, Paul D. " (Q "LEAP Users Manual")
         " Lincoln Laboratory Technical Memorandum No. 231-0009.")
    (Bib "Sandewall, E. " (Q "Formal Methods in the Design of Question-answering Systems")
         ". Uppsala University Department of Computer Sciences Report NR 28. Oct. 1970.")
    (Bib "Slagle, J., 1965. " (Q "Experiments with a Deductive Question-answering Program")
         " Communications of the Association for Computing Machinery, December, 8:792-798.")
    (Bib "Strong, H. R., Jr. " (Q "Translating Recursion Equations into Flow Charts")
         " Conference Record of Second Annual ACM Symposium on Theory of Computing.")
    (Bib "Waldinger R., " (Q "Robot and State Variable") " April 1970.")
    (Bib "Waldinger and Lee, " (Q "PROW: A Step Toward Automatic Program Writing") " Proc. IJCAI.")
    (Bib "Winograd, T. " (Q "Procedures as a Representation for Data in a Computer Program "
                            "for Understanding Natural Language")
         " MAC TR-84. February 1971.")
    (Bib "Woods, W. A. " (Q "Procedural Semantics for a Question-Answer Machine")
         " Proc. FJCC. 1968. pp. 457-471."))
   (Ch "12" "作者简介")
   (P "Carl Hewitt出生于Iowa州Clinton, 但他认为自己是Texas州El Paso人, 他两岁时搬到了那里. "
      "他就读于El Paso的公立学校, 并于1963年从El Paso高中毕业. 他凭借McDermott奖学金就读于M.I.T. "
      "1967年他从数学专业毕业, 获得了一份研究生奖学金, 从事人工智能和计算理论方面的研究生工作.")
   (P "他的出版物包括:")
   (Ul
    (Bib (Q "Automata on a Two Dimensional Tape")
         " (with Manuel Blum). Annual Conference on Switching and Automata Theory. "
         "October 1967. Austin, Texas.")
    (Bib (Q "Comparative Schematology")
         " (with Michael Paterson). Proceedings of Project MAC Conference on Parallelism. "
         "June 1970. Woods Hole, Mass.")
    (Bib (Q "PLANNER: A Language for Proving Theorems in Robots")
         " Proceedings of IJCAI. May 7-9, 1969. Washington D. C.")
    (Bib (Q "Teaching Procedures in Humans and Robots")
         " Proceedings of Conference on Structural Learning. April 5, 1970. Philadelphia, Pa."))
   (P "{译注: 原文的下一页只有打印机的字符集样张, 现照录如下. 字符是按照ASCII的次序排列的, "
      "由此可知报告中的" (C "¬") "就是ASCII的" (C "^") ".}")
   (Cb "
tabs are 8 spaces
 !\"#$%&'()
*+,-./0123
456789:;<=
>?@ABCDEFG
HIJKLMNOPQ
RSTUVWXYZ[
¢]¬_'abcde
fghijklmno
pqrstuvwxy
z{|}°
")
   (P "{译注: 报告最后是过程索引 (目录中的第10章, 列出各个过程的说明所在的页码), 译文从略. "
      "目录中还列有第9章" (Q "PLANNER的形式定义") " (Formal Definition of PLANNER), "
      "第8.1.1.8.3节" (Q "PLANNER图式") ", 第8.1.2节" (Q "意图") ", "
      "第8.2.1.2节" (Q "PLANNER定理的实现") "和第8.2.2节" (Q "图式的构造")
      ", 但是报告的正文并不包含它们.}")
   ))
