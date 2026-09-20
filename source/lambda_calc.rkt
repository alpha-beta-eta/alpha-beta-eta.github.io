#lang racket
(provide lambda_calc.html)
(require SMathML)
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
(define split1 (&split 1))
(define (Ap . x*) (apply split1 x*))
(define (Lam x . e*) (: $lambda x $. (apply Ap e*)))
(define (Txt . x*)
  (apply : (map (lambda (x) (if (string? x) (% x) x)) x*)))
(define $quad (Mspace #:attr* '((width "1em"))))
(define (Side . x*) (: $quad (apply Txt x*)))
(define (Tab align #:attr* [attr* '()] . row*)
  (keyword-apply
   Mtable
   '(#:attr*) `(((displaystyle "true") (columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define $->* (Mo "&twoheadrightarrow;"))
(define-infix*
  (&->* $->*))
(define $=a (_ $= $alpha))
(define $succ (Mi "succ"))
(define $succO (Mi "succO"))
(define $beq (Mi "beq"))
(define $bluff (Mi "bluff"))
(define $switch (Mi "switch"))
(define $cons (Mi "cons"))
(define $combI (Mi "combI"))
(define $id (Mi "id"))
(define $test (Mi "test"))
(define $stmt (Mi "stmt"))
(define $default (Mi "default"))
(define $test_1 (_ $test $1))
(define $test_2 (_ $test $2))
(define $test_i (_ $test $i))
(define $test_n (_ $test $n))
(define $stmt_1 (_ $stmt $1))
(define $stmt_2 (_ $stmt $2))
(define $stmt_i (_ $stmt $i))
(define $stmt_n (_ $stmt $n))
(define $c_-1 (_ $c $-1))
(define $c_n+1 (_ $c (&+ $n $1)))
(define $Id (Lam $x $x))
(define $true:term (Lam $x (Lam $y $x)))
(define $false:term (Lam $x (Lam $y $y)))
(define $delta:term (Lam $x (Ap $x $x)))
(define $Idelta (@ (Ap $I $delta)))
(define (LT x) (Lam $t (Lam $z (Lam x (Ap $z (@ (Ap $t x)) $z)))))
(define $LT (@ (LT $x)))
(define lambda_calc.html
  (TnTmPrelude
   #:title "lambda演算与lambda计算器"
   #:css "styles.css"
   (H1. $lambda "演算与" $lambda "计算器")
   (P "Oleg Kiselyov (okmij.org). 原文标题为"
      (Q "Lambda Calculus and Lambda Calculators")
      ", 页面最后更新于2026年12月12日.")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("lambda calculator" (Span $lambda "计算器"))
     ("Church numeral" "Church数码")
     ("successor / predecessor" "后继 / 前驱")
     ("beta-congruence" (Span $beta "同余"))
     ("meta-circular" "元循环的")
     ("alpha-conversion" (Span $alpha "转换"))
     ("beta-reduction / eta-reduction" (Span $beta "归约 / " $eta "归约"))
     ("eta-expanded" (Span $eta "展开的"))
     ("shadow" "遮蔽")
     ("binder" "约束子")
     ("staged language" "分阶段语言")
     ("P-numeral" "P数码")
     ("recursor" "递归子")
     ("for-any / for-all" "对任意 / 对所有")
     ("bluff combinator" "虚张组合子")
     ("reduction cycle" "归约环")
     ("redex" "可约式")
     ("normal order / applicative order" "正规序 / 应用序")
     ("weak reduction / strong reduction" "弱归约 / 强归约")
     ("weak normal form" "弱规范形式")
     ("call-by-name / call-by-value" "按名调用 / 按值调用")
     ("self-application" "自应用")
     ("higher-order abstract syntax" "高阶抽象语法")
     ("normalization-by-evaluation" "基于求值的规范化")
     ("delayed substitution" "延迟代换")
     ("pretty-printer" "美观打印器")
     ("shift / reduce" "移进 / 归约")
     ("coloring of identifiers" "标识符着色")
     ("tail-divergent" "尾发散的")
     ("type-level" "类型层面的")
     ("functional dependency" "函数依赖")
     ("explicit substitution" "显式代换")
     ("higher-ranked type" "高阶秩类型"))
    'align "center")
   (H2. "更多更多的前驱: 一次表示法锻炼" #:id "predecessors")
   (P "[摘要]")
   (P "从一开始, " $lambda "演算就通过迭代的应用来表示自然数. "
      "因此, 后继多加一次应用, 而前驱则去掉一次. 实际上, 前驱要对一个项进行"
      "反应用" -- "这看起来是不可能的, 即便在Church看来也是如此. "
      "Kleene不得不以相当迂回的眼光, 才瞥见了一种相关的数的表示, 它有更容易的前驱. "
      "让我们看看, 如果以今天的眼光看待这个老问题, 我们能做些什么. "
      "我们会辨识出" (Em "推导") "更多前驱的系统化方法" --
      "更小, 更快, 更锋利" -- "同时保住所有的牙齿.")
   (P $lambda "演算的运作是平庸的" -- "然而它又是令人愉快的谜题的无尽源泉. "
      "最早的谜题之一就是前驱: 把它应用于表示数" (Code "n+1") "的项, 应该归约到"
      (Code "n") "的表示. 当数" (Code "n") "表示为" (Code "n")
      "次重复的应用时, 前驱就相当于一次反应用" -- "而这不是" $lambda
      "演算所支持的运算. 正当Church将要放弃表达算术的希望时, 他的学生Kleene"
      "正在拔智齿, 并在麻醉之下 (至少Barendregt是这么说的) 预见到了解法. "
      "这个拔牙的故事和Kleene前驱已经成为函数式经典的一部分, "
      "在教程和教科书中被一讲再讲, 并总是被称为" (Q "非常巧妙") ". "
      "我能够感同身受, 因为我在1992年也寻找过, 并最终找到了一个不同的前驱. "
      "顺带一提, 那一年我也拔了一颗牙.")
   (P "这篇文章 (见下面的参考文献) 表明, 把这个谜题看作一个表示转换问题, "
      "我们就能一眼看到越来越多的解法" --
      "它们更有洞见, 更容易解释, 可以写在一行之内, 并且能够推广到数以外的东西. "
      "我们甚至发现了一种反应用. 我们将通过参悟下面的公案 (*) "
      "并沿着它展开的三条思路, 推导出许多前驱, 其中有些是已知的, 大多数是新的, "
      "并且全都是规范形式. 最后, 在第8节中, 我们手持地图回顾全程, "
      "辨识出其中的主题以及进一步的联系和推广. 推导前驱的一般方法确实是一般的: "
      "它让我们能为其他数据结构得到小而快的" (Q "前驱") ", 我们在论文的附录B中"
      "对二叉树展示了这一点. 我们强调的是直觉而非形式化. "
      "形式化的陈述和正确性证明的概要收集在附录A中.")
   (P "下面我们给出最有洞见的那个前驱的推导. 它只需要四行不言自明的式子. "
      "(请与对Kleene前驱的典型解释相比较.) 第一行是Church数码的基本恒真式, "
      "它很容易被忽视:"
      (MBL (% "(*)") (&= $c_n (Ap $c_n $succ $c_0)))
      "这里" $c_n "代表Church数码" $n ", 而" $succ "是Church数码上的后继; "
      "符号" $= "表示" $beta "同余 (相等). (*) 是平凡且显然的: 一个数" $n
      "是零的第" $n "个后继" -- "这本质上就是数的定义.")
   (P "如果我们从一而非从零开始数" $n "次, 最后就会多走一步:"
      (MBL (% "(1)") (&= $c_n+1 (Ap $c_n $succ $c_1))))
   (P "因此, 如下定义的项" $succO
      (MB (&:= $succO (Lam $n (Ap $n $succ $c_1))))
      "是Church数码上的一个后继. 也就是说, 把它应用于第" $n "个数码, 会归约到第"
      (&+ $n $1) "个数码, 如 (1) 所示.")
   (P "项" $succO "也可以应用于Church数码以外的东西. 例如, 很容易看出"
      (MB (&= (Ap $succO (@ (Lam (: $f $x) $c_0))) $c_0))
      "如果应用后继的结果是零, 那么它的参数必定是负一. 因此项"
      (Lam (: $f $x) $c_0) "扮演了" $c_-1 "的角色.")
   (P "如果按照 (1), 我们从一开始数" $n "次得到" $n
      "的后继, 那么从负一开始数就得到了前驱:"
      (MB (Lam $n (Ap $n $succO (@ (Lam (: $f $x) $c_0)))))
      "或者, 把" $succO ", " $c_0 "等缩写展开并规范化:"
      (MB (Lam $n (Ap $n (@ (Lam $p (Ap $p (@ (Lam (: $c $f $x) (Ap $f (@ (Ap $c $f $x)))))
                                        (@ $Id))))
                      (@ (Lam (: $f $x $s $z) $z)))))
      "这是Church数码上的一个新颖的前驱. 它不同于Kleene前驱: "
      "明显更短, 也容易理解得多. 或许它也更有洞见.")
   (P "名字" $succO "的选取是有原因的: " $succO "是一个元循环的后继. "
      "可以说, 通过提升后继的阶段, 我们找到了容纳负一的办法.")
   (P (B "版本"))
   (P "当前版本为2021年6月.")
   (P (B "参考文献")
      (Ul (Li (Href "https://okmij.org/ftp/Computation/pred.pdf" "pred.pdf")
              -- "完整的论文, 发表于J. Functional Programming, v30, 2020, e7, pp. 1-13 "
              (Href "http://doi.org/10.1017/S095679682000009X" "doi:10.1017/S095679682000009X"))
          (Li (Href "https://okmij.org/ftp/Computation/pred-talk.pdf" "pred-talk.pdf")
              -- "在LFCS研讨会 (University of Edinburgh) 上的报告的幻灯片, 2021年5月28日. "
              "录像可以在YouTube上找到.")
          (Li "第" (Ref "lambda-normalizer-ocaml") "章 (嵌入OCaml的" $lambda "演算及其规范化)"
              -- "用来测试这些前驱, 计算它们的大小, 估计其性能 (以及把它们表示为Scheme代码) "
              "的规范化器.")
          (Li "第" (Ref "predecessor") "章 (前驱与列表在简单类型" $lambda "演算中不可表示)")
          (Li "第" (Ref "p-numerals") "章 (" $lambda "演算中的数码与列表: P数码)"
              -- "一种不同的数码表示, 其前驱和后继一样简单.")
          (Li "第" (Ref "bluff") "章 (虚张组合子)")))
   (H2. $alpha "转换是不可避免的" #:id "alpha-conv")
   (P "在" $lambda "演算的所有 (三种) 运算中, 让人觉得麻烦的是" $alpha "转换" --
      "无论是编程实现归约还是手工归约. 当一个已有的变量被一个" $lambda "子表达式"
      (Em "遮蔽") -- "即局部地重新绑定" -- "时, 我们就不得不做" $alpha "转换. 例如, 在"
      (@ (Ap (@ (Lam $x (Lam $y (Ap $x $y)))) $y)) "中, 子表达式"
      (Lam $y (Ap $x $y)) "遮蔽了 (自由) 变量" $y ". " $alpha "转换对局部绑定的变量重新命名, "
      "从而消除遮蔽: " (Ap (@ (Lam $x (Lam $z (Ap $x $z)))) $y)
      ". 人们常常听说, 变量遮蔽使程序更难理解, 容易出错, 应当尽可能通过使用不同的变量名来避免. "
      "OCaml和GHC Haskell编译器等都把这条建议放在心上: "
      "GHC有一个专门的初始编译阶段, 为程序中的所有变量赋予唯一的名字.")
   (P "这就引出了一个问题: 假设我们在写" $lambda "项时有意费心避免变量遮蔽, "
      "为约束标识符选择新鲜 (唯一) 的名字. 那么在对这样的项求值时, 我们还需要" $alpha "转换吗? "
      "换言之, 我们能否在一开始对项做" $alpha "转换, 使所有约束子的名字都各不相同" --
      "然后在求值的剩余过程中就把" $alpha "转换忘掉? " $alpha "转换究竟有多必要?")
   (P "约束子的唯一命名确实使" $alpha "转换不再必要" -- "在非常多的情况下是这样. "
      "然而在一般情况下它是无法避免的. 我们展示几个微妙的例子, "
      "其中的项的约束子都是唯一命名的, 但在求值的中途仍然需要" $alpha "转换. "
      "事实上, 在某些情况下, 这种" (Q "动态的") $alpha "转换需要做无限多次.")
   (P "这个答案满足了一个由来已久的好奇: 为什么所有对" $lambda "演算的形式化介绍都以"
      (Q "设V是一个可数无限的变量名集合") "这样的话开头. "
      "我们将看到为什么" $lambda "演算需要无限多个名字. 出人意料的是, "
      "这还有实际的影响, 关系到分阶段语言的实现. 事实上, 下面的例子之一"
      "就是仿照MetaScheme的第一个实现中偶然发现的一个bug而构造的.")
   (P "首先回忆一下, (闭的) " $lambda "项中的变量扮演着指针的角色, "
      "它们连接约束子 (" $lambda ") 和将来的应用应当插入其参数的位置. "
      "因此名字本身并不重要, 重要的只是它们是否相等: " (Lam $x $x) "和"
      (Lam $y $y) "表示同一个恒等函数. 形式上, " $lambda
      "项之间的恒等关系和其他关系都是模" $alpha "转换 (即约束标识符的重命名) 来理解的.")
   (P $alpha "转换并不只是一种形式化的产物: 它是我们在求值时可能真的要做的事情. "
      "考虑下面的" $beta "归约:"
      (MB (Tab "right center left left"
               (list (Ap (@ (Lam $x (Lam $y (Ap $x $y)))) $y) $->
                     (Lam $y (Ap $y $y)) (Side "错误!"))
               (list (Ap (@ (Lam $x (Lam $z (Ap $x $z)))) $y) $->
                     (Lam $z (Ap $y $z)) $)
               (list (Ap (@ (Lam $x (Lam $u (Ap $x $u)))) $y) $->
                     (Lam $u (Ap $y $u)) $)))
      "要归约的这些项都是等价的, 只在一个约束变量的名字上有所不同. "
      "后两个归约的结果也是等价的: 都是" $y "的" $eta "展开版本. "
      "但第一个归约破坏了等价性. 因此它是被禁止的. 项"
      (Ap (@ (Lam $x (Lam $y (Ap $x $y)))) $y) "必须先做" $alpha "转换, 比如转换为"
      (Ap (@ (Lam $x (Lam $z (Ap $x $z)))) $y) ", 然后才能进行" $beta "归约. "
      "另一方面, " $alpha "转换让人觉得和" $beta "归约颇为相似: 两种情况下我们都要遍历一个"
      $lambda "抽象的体, 寻找某个特定的变量并替换它. "
      "在" $beta "归约之前还得先做一次复杂度大致相同的运算, 这显得麻烦而不优雅.")
   (P "在上面的情况以及许多其他情况下, 如果我们一开始就给约束变量起唯一的名字, "
      $alpha "转换是可以避免的. 但并非所有情况都如此. 无论一开始如何给变量命名, "
      "在求值过程中都可能有某个时刻出现遮蔽. 这发生在把一个项代换进它自身的时候:"
      (MB (deriv0 (Ap (@ (Lam $y (Ap $y $y))) (@ (Lam $z (Lam $x (Ap $z $x)))))
                  $-> (Ap (@ (Lam $z (Lam $x (Ap $z $x)))) (@ (Lam $z (Lam $x (Ap $z $x)))))
                  $-> (@ (Lam $x (Ap (@ (Lam $z (Lam $x (Ap $z $x)))) $x)))))
      "要继续下去, " $alpha "转换就无法避免.")
   (P "事实上, 我们可能不得不做无限多次" $alpha "转换, 例如在归约下面的项时:"
      (MB (deriv0 (Ap (@ (Lam $y (Ap $y $s $y))) $LT)
                  $-> (Ap $LT $s $LT)
                  $-> (Ap (@ (Lam $z (Lam $x (Ap $z (@ (Ap $s $x)) $z)))) $LT)
                  $-> (Lam $x (Ap $LT (@ (Ap $s $x)) $LT))
                  $ (Txt "{" $alpha "转换是必要的}")
                  $=a (Lam $x (Ap (@ (LT $x_1)) (@ (Ap $s $x)) $LT))
                  $-> (Lam $x (Ap (@ (Lam $z (Lam $x_1 (Ap $z (@ (Ap $s $x $x_1)) $z)))) $LT))
                  $-> (Lam $x (Lam $x_1 (Ap $LT (@ (Ap $s $x $x_1)) $LT)))
                  $ (Txt "{又需要一次" $alpha "转换, 把" $x "重命名为不同于" $x "和" $x_1 "的东西}")
                  $=a (Lam $x (Lam $x_1 (Ap (@ (LT $x_2)) (@ (Ap $s $x $x_1)) $LT)))
                  $-> $..h))
      "{译注: 原文用" (Code "-->") "标出每一步, 包括" $alpha "转换的步骤; 这里把" $alpha "转换的步骤记作"
      $=a ".} ")
   (P "到目前为止, 我们的例子都依赖于自应用, 并且是用无类型" $lambda
      "演算写的. 有人可能想知道, 在排除了自应用的简单类型" $lambda
      "演算中, 是否可以摆脱" $alpha "转换. 不能. 即便在这里也可能需要不定次数的" $alpha "转换, "
      "如下面这个用到第二个Church数码的例子所示:"
      (CodeB "fun t -> (fun y -> y (y t)) (fun u z x -> u x z);;
->
    fun t -> (fun u z x -> u x z) (fun z x -> t x z)
->
    fun t -> (fun z x -> (fun z x -> t x z) x z)")
      "这个例子用OCaml记号书写, 以便再次确认它是简单类型的.")
   (P "因此, 无论有类型还是无类型, " $alpha "重命名的步骤都可能需要在求值过程中做任意多次. "
      "我们可能需要取之不尽的新鲜名字. 这是在实现 (例如) 分阶段语言时需要牢记的.")
   (P (B "版本"))
   (P "当前版本为2016年7月.")
   (H2. $lambda "演算中的数码与列表: P数码" #:id "p-numerals")
   (P "本文推导出纯无类型" $lambda "演算中的一个项, 它" (Em "高效地")
      "计算两个Church数码的对称差. 我们引入另一种数码, 即所谓的P数码, "
      "它们对算术而言更方便. 我们展示P数码与列表折叠之间的联系.")
   (P "P数码是列表的函数式对应物: P数码上的递增, " (Em "递减")
      "和零测试运算都只需常数时间" -- "正如" (Code "cons") ", " (Code "car")
      "和" (Code "null?") "在列表上那样.")
   (P "Peter G. Hancock观察到, P数码与Gödel的递归子" (Code "R") "密切相关.")
   (P "Paul Brauner指出, P数码早在1988年就由Michel Parigot引入了, "
      "动机不同, 而且是在有类型的设定之中. 它们后来被称为" (Q "Parigot整数")
      ". Paul Brauner还指出了得到P数码的另一条途径, 即从演绎模 (deduction modulo) "
      "中整数的定义出发.")
   (P "Andrew Hodges在" (I "Alan Turing: The Enigma") "中写道: "
      (Q "但在底下潜藏着Gödel曾经用过的那个强有力的想法, 即数与对数的运算之间没有本质的区别.")
      " 因此, " $lambda "演算和Turing机是对偶的: 在 (通用) Turing机中, 一个整数编码一个运算. "
      "在" $lambda "演算中, 一个运算编码一个整数.")
   (P (B "版本"))
   (P "当前版本为1.5, 2010年11月.")
   (P (B "参考文献")
      (Ul (Li (Href "https://okmij.org/ftp/Haskell/LC_Pnum.lhs" "LC_Pnum.lhs")
              -- "文章本身. 它也是完整的文学化Haskell代码, 定义了这些数码和对称差, "
              "展示了它们的用法, 并比较了Church数码和P数码. "
              "这篇文章最初以" (Q "Symmetric difference in LC, P-numerals, and fold")
              "为题, 于2002年8月30日 (星期五) 01:49:31发表在comp.lang.functional上.")
          (Li "Michel Parigot: Programming with proofs: A second order type theory. "
              "LNCS 300, pp. 145-159, 1988.")
          (Li "Peter G. Hancock: The AMEN combinators and their reduction. "
              "关于组合完备的算术运算, 以及完全建立在加法, 乘法, 乘方和零之上的"
              "算术表达式的重写演算.")))
   (H2. "对任意 vs 对所有" #:id "forany-v-forall")
   (P "对比Church数码与P数码, 可以借机展示" (Q "对任意") "与" (Q "对所有")
      "之间的区别. " $lambda "演算让我们能对" (Em "任意") "Church数码证明命题"
      (Q "前驱是后继的左逆") "的真实性, 却无法对" (Em "所有")
      "数码证明它. 然而对于P数码, 我们可以在" $lambda
      "演算自身之中对所有数码证明这个命题. 换言之, 与Church数码截然相反, "
      "对于P数码, 复合" (Code "pred . succ") "会规范化为恒等函数.")
   (P "用Haskell的" $lambda "计算器的记号, Church数码, 后继和前驱定义如下:"
      (CodeB "c1 = f ^ x ^ f # x                    -- Church numeral 1
succ = n ^ f ^ x ^ f # (n # f # x)
pred = n ^ f ^ x ^ n # (g ^ h ^ h # (g # f)) # (y ^ x) # (y ^ y)")
      "以" (Code "c1") "为例, 下面的记录展示了: 应用后继, 再应用前驱, "
      "然后检查最终结果与原来的数码" (Code "c1") "是" (: $beta $eta) "等价的."
      (CodeB "*LC_Pnum> eval (succ # c1)
(\\f. (\\x. f (f x)))
*LC_Pnum> eval (pred # (succ # c1))
(\\f. f)
*LC_Pnum> eval (pred # (succ # c1)) == eval c1
True"))
   (P "我们可以对" (Em "任意") "具体的数码做这些运算. 然而, 当我们试图证明对"
      (Em "所有") "数码而言, 先取后继再取前驱都是恒等时, 我们就卡住了. "
      "定义前驱与后继的复合并把它规范化是很容易的:"
      (CodeB "*LC_Pnum> let predsucc_c = n ^ pred # (succ # n)
*LC_Pnum> eval predsucc_c
(\\n. (\\f. (\\x. n (\\g. (\\h. h (g f))) (\\y. x) f)))")
      "可惜, 规范化的结果看起来完全不像恒等函数. 我们必须使用" $lambda
      "演算之外的归纳原理. 下面是归纳步骤:"
      (CodeB "*LC_Pnum> eval (predsucc_c # (succ # n))
(\\f. (\\x. f (n (\\g. (\\h. h (g f))) (\\y. x) f)))
*LC_Pnum> eval (succ # (predsucc_c # n))
(\\f. (\\x. f (n (\\g. (\\h. h (g f))) (\\y. x) f)))
*LC_Pnum> eval (succ # (predsucc_c # n)) == eval (predsucc_c # (succ # n))
True")
      "这让人想起Robinson算术, 即Q, 它本质上就是去掉了归纳模式的Peano算术. "
      "在Q中可以证明任意两个具体自然数的加法是交换的, 但不能对所有自然数证明加法的交换性.")
   (P "现在我们转向P数码, 其后继和前驱如下:"
      (CodeB "p0 = c0                         -- the same as Church 0
succp = n ^ f ^ x ^ f # n # (n # f # x)
predp = n ^ n # combK # combI
p1 = succp # p0")
      "(在" (Code "predp") "中, 可以用任何东西代替" (Code "I") "组合子"
      (Code "combI") ". 更恰当的做法是用-1.) 和之前一样, 我们对一个具体的数码, "
      "在这个例子中是" (Code "p1") ", 检查前驱是后继的左逆:"
      (CodeB "*LC_Pnum> eval p1 -- The P-numeral 1
(\\f. f (\\f. (\\x. x)))
*LC_Pnum> eval (succp # p1)
(\\f. (\\x. f (\\f. f (\\f. (\\x. x))) (f (\\f. (\\x. x)) x)))
*LC_Pnum> eval (predp # (succp # p1))
(\\f. f (\\f. (\\x. x)))
*LC_Pnum> eval (predp # (succp # p1)) == eval p1
True")
      "同样可以证明, 对于任意数码" (Code "pn") ", " (Code "(predp # (succp # pn))")
      "与" (Code "pn") "是" (: $beta $eta) "等价的. {译注: 原文此处写作"
      (Code "(predp # (succp # p1))") ", 应为笔误.} "
      "现在我们在" $lambda "演算自身之中证明一个更强的论断" --
      "对所有数码而言, 前驱都是后继的左逆. 我们定义" (Code "predp") "与"
      (Code "succp") "的复合:"
      (CodeB "predsucc = n ^ predp # (succp # n)")
      "并把它规范化"
      (CodeB "*LC_Pnum> eval predsucc
(\\n. n)")
      "在句法上得到了恒等函数. 因此谓词" (Code "predsucc n == n")
      (Em "一致地") "成立, 也就是说, 对所有" (Code "n") "成立.")
   (P "虽然对任意与对所有的区别是直觉主义的标志, 但Whitehead和Russell在写"
      (I "Principia Mathematica") "时就已经意识到了它. 他们坚持对"
      (Q "任意") "和" (Q "所有") "使用不同的记号 (尽管承认在他们的理论中这两个概念是等价的) "
      "[第1章, 第18页, " (Q "Ambiguous assertion and the real variable") "一段].")
   (P "这篇文章是由Benedikt Ahrens的一个问题引发的.")
   (P (B "版本"))
   (P "当前版本为1.5, 2010年11月.")
   (P (B "参考文献")
      (Ul (Li "第" (Ref "p-numerals") "章 (" $lambda "演算中的数码与列表: P数码)")))
   (H2. "虚张组合子" #:id "bluff")
   (P "纯无类型" $lambda "演算中的虚张组合子问题是Mayer Goldberg在1990年代提出的:")
   (P "令" $c_i "表示数" $i "的Church数码. 我们要设计两个项" $beq "和" $bluff
      ", 使得以下归约成立:"
      (MB (Tab "right center left left"
               (list (Ap $beq $c_i $c_j) $->* $true:term
                     (Side "(即布尔值" $true "), 当且仅当" (&= $i $j)))
               (list $ $->* $false:term
                     (Side "(即布尔值" $false "), 其他情况"))
               (list (Ap $beq $bluff $c_i) $->* $true:term
                     (Side "(即布尔值" $true "), 对所有" $i))
               (list (Ap $beq $c_i $bluff) $->* $true:term
                     (Side "(即布尔值" $true "), 对所有" $i))
               (list (Ap $beq $bluff $bluff) $->* $false:term
                     (Side "(即布尔值" $false ")")))))
   (P "换言之, " $beq "应当充当Church数码上的相等. 虚张组合子应当与任何数码都"
      $beq "相等. 然而, 这个组合子不应与自身相等. 这个问题的要点在于把" (Em "任意")
      "Church数码与另外某个项区分开来.")
   (P (B "版本"))
   (P "当前版本为1.2, 2002年10月14日.")
   (P (B "参考文献")
      (Ul (Li (Href "https://okmij.org/ftp/Haskell/bluff.lhs" "bluff.lhs")
              -- "展示该问题的一个解法的完整代码. 其他解法见下面的文章.")
          (Li "Mayer Goldberg and Mads Torgersen: Circumventing Church Numerals. "
              "Nordic Journal of Computing, v9, 2002年1月, pp. 1-12.")))
   (H2. "归约环的老谜题" #:id "reduction-puzzle")
   (P "这是一个我曾经" (Q "解决") "过, 最近又偶然重温的谜题. 我是在USENET新闻组"
      " (一个原始的社交网络, 是这个词真正的, 未被扭曲的意义上的社交网络) "
      (Code "comp.lang.functional") "上2002年12月6日的一个题为"
      (Q "Simple but perplexing lambda calc question")
      "的帖子中遇到它的. 实际上, 我看到的是那个帖子的末尾, "
      "它部分地引用了另一个人对原始消息的部分引用, 其中有问题陈述的一个片段: "
      "找出三个" $lambda "项" $A ", " $B "和" $C ", 使得"
      (MB (&-> (&<-> $A $B) $C))
      "其中箭头表示单步归约. 不清楚它们是" $beta "归约还是也包括" $eta "归约, "
      "是否是弱的 (即不在" $lambda "之下进行), 是否应遵循某种特定的策略 (例如正规序), "
      "以及是否允许所示之外的其他归约. 在我的回复中, 我试图证明在最严格的意义下"
      -- "箭头是强归约, 并且没有其他归约" -- "这个问题无解. "
      "回头看那条消息, 我似乎没有错. 然而, 我当时没有认识到可能的选择是多么多样, "
      "其中一些有着吸引人的解法.")
   (P "总而言之, 这是一族有着共同主题的谜题: 项" $A "和" $B
      "在一步之内互相归约. 人们不禁会想到著名的" $Omega "项"
      (MB (Ap (@ $delta:term) (@ $delta:term)))
      "它在一步之内归约到自身. 然而在我们的问题中, 归约环的长度是2. "
      "加长一条归约链的一种办法是在某处塞进恒等" $I " (即" $Id ") 或一次" $eta "展开. "
      "由此得到第一批解法.")
   (P "令" $delta "为自应用, 即项" $delta:term ". 那么"
      (MB (&-> (&<-> (Ap $delta $Idelta) (Ap $Idelta $Idelta)) (Ap $Idelta $delta)))
      $B "只有两个可约式. 正规序 (即最左) 归约在" $A "和" $B "之间振荡; "
      "最右归约把" $B "变成" $C ". 缺点是: 严格来说, " $A
      "有不止一个可约式, 而且" $C "还可以进一步归约. 这是否符合原始的问题陈述, "
      "我不知道. 看起来, 没有哪个解法能同时免于这两个缺点.")
   (P "可以交换" $A "和" $B ":"
      (MB (&-> (&<-> (Ap $Idelta $Idelta) (Ap $delta $Idelta)) (Ap $delta $delta)))
      "和之前一样, 正规序归约使" $A "和" $B "相互转换; 应用序 (即先归约参数) 归约把"
      $B "变成" $C ". 虽然" $C ", 也就是" $Omega
      ", 技术上还可以进一步归约, 但它只归约到自身: 可以说, 它是终点. "
      "这或许是最接近问题本意的解法之一.")
   (P "另一批解法涉及弱归约: " $lambda "之下的可约式保持原样. 令" $D "为"
      (Lam $x (Ap $I (@ (Ap $x $x)))) ", 它是弱规范形式. 那么"
      (MB (&-> (&<-> (Ap $D $D) (Ap $I (@ (Ap $D $D))))
              (Ap $I (@ (Ap $I (@ (Ap $D $D)))))))
      "这里, 项" $A ", 即" (Ap $D $D) ", 只有一个弱归约 (只有一个不在" $lambda "之内的可约式). "
      $B "有两个弱可约式. 按名调用的归约使" $A "和" $B
      "交替出现; 从" $B "出发的按值调用归约给出" $C " (以及后续的项).")
   (P "下面是一个使用" $eta "归约的版本: 令" $D "为" (Lam $x (Ap $x (@ (Lam $y (Ap $x $y))))) "."
      (MB (&-> (&<-> (Ap $D $D) (Ap $D (@ (Lam $y (Ap $D $y)))))
              (Ap (@ (Lam $y (Ap $D $y))) (@ (Lam $y^ (Ap (@ (Lam $y (Ap $D $y))) $y^))))))
      "{译注: 原文中" $C "写作" (Code "(\\y. D y) ((\\y'. ((\\y. D y)) y')")
      ", 括号不配对, 这里按归约结果改正.} ")
   (P "令" $D "为" (Lam $x (Ap $x (@ (Ap $I $x)))) ", 它仍然是弱规范形式. 那么"
      (MB (&-> (&<-> (Ap (@ (Lam $x $I)) (@ (Ap $D $D)))
                   (Ap (@ (Lam $x $I)) (@ (Ap $D (@ (Ap $I $D))))))
              $I))
      "现在是按值调用的归约使" $A "和" $B "相互转换. 从" $B "出发的按名调用归约给出项"
      $I ", 它再也没有任何归约. 可惜" $A "有两个可约式. 这个解法或许也接近问题的本意.")
   (P "还有一批解法来自构造任意长度归约环的另一种办法. 下面是长度为2的环. 令"
      $E "为" (Lam $x (Ap $x $x $x)) ", " $F "为" (Lam $y $E) ". 那么"
      (MB (&<-> (Ap $F $F $F) (Ap $E $F)))
      "这个循环的序列可以与之前的解法结合起来.")
   (P "经验多了是否会使人更明智, 是有争议的, 但它确实会让人注意到更多的东西.")
   (H2. "杂项: 奇妙的等式" #:id "misc-equalities")
   (P "本章收集了一些特定" $lambda "项的奇妙性质. 其中一些性质曾被用于证明本站所描述的定理或解决其中的谜题. "
      "在本章中, " $c_i "表示整数" $i "的Church数码, " $true "代表项" $true:term ", 而"
      $false "代表" $false:term ". 符号" $->* "表示一步或多步的归约."
      (Dl (Dt (&->* (Ap $c_i (@ (Lam $x $false)) $false) $false))
          (Dd "Church数码的这一性质帮助解决了虚张组合子问题.")
          (Dt (&->* (Ap $c_i $combI) $combI))
          (Dd "其中" $combI "是恒等组合子" $Id ". 因此, 恒等组合子是任何Church数码的不动点.")
          (Dt (&->* (Ap $c_i $c_j $c_k) $c_n) ", 其中" (&= $n (^ $k (^ $j $i))))
          (Dd "这个性质说的是, 一个Church数码应用于另外两个Church数码, "
              "其本身也是一个Church数码, 对应于乘方得到的整数.")
          (Dt (&equiv $c_1 $combI) ", " (&equiv $true $K) ", " (&equiv $c_0 $false))
          (Dd "平凡的陈述: " $c_1 "是恒等组合子, 而" $true "是" $K
              " (又名const) 组合子. 在" $lambda "演算中" -- "和在C, Perl以及其他编程语言中一样"
              -- "数码" $0 "和布尔值false是同一个东西.")
          (Dt (&->* (Ap $c_i (@ (Lam $y $x)) $u) $x) ", "
              (&->* (Ap $c_0 (@ (Lam $y $x)) $u) $u) ", " (&> $i $0))
          (Dd "这个性质给出了把" $c_0 "与任何其他Church数码区分开来的简单检验.")
          (Dt (&->* (Ap $cons $a $x (@ (Ap $cons $b $y))) (Ap $a $b $y $x)))
          (Dd "其中" $cons "是" (Lam $x (Lam $y (Lam $p (Ap $p $x $y)))) ".")))
   (P (B "版本"))
   (P "当前版本为1.2, 2002年12月24日.")
   (H2. $lambda "演算中的" (Q "switch") #:id "switch")
   (P "我们实现" (Code "switch") "组合子: 具有如下归约规则的" $lambda "项."
      (MB (Tab "left center left"
               (list (Ap $switch $0) $-> $id)
               (list (Ap $switch $n $test_1 $stmt_1 $test_2 $stmt_2 $..h
                         $test_n $stmt_n $default) $ $)
               (list $ $-> (: $stmt_i (Side "对于使得" (&-> $test_i $true) "的第一个" $i)))
               (list $ $-> (: $default (Side "否则")))))
      "这里" $n "是Church数码, " $test_i "是Church布尔值, " $stmt_i "和" $default
      "是任意的项. 我们施加了一个额外的约束: 避免一般递归.")
   (P "例如, 假设" (Code "c2") "代表Church数码2, 等等, 而" (Code "true") ", "
      (Code "false") "和" (Code "zerop") "是含义显然的组合子,"
      (CodeB "((switch c2) true  x true y z)               ; reduces to: x
((switch c2) false x true y z)               ; reduces to: y
((switch c3) false x false y (zerop c1) z h) ; reduces to: h"))
   (P (B "版本"))
   (P "当前版本为1.1, 2003年3月25日.")
   (P (B "参考文献")
      (Ul (Li (Href "https://okmij.org/ftp/Haskell/LC_switch.lhs" "LC_switch.lhs")
              -- "完整的代码, 附有解释和例子. 这段代码最初发表在2003年3月25日 (星期二) "
              "14:13:34 -0800于comp.lang.functional上的消息"
              (Q "Re: Lambda Calculus Question") "中.")))
   (H2. $lambda "演算中的负数, 减法与除法" #:id "neg")
   (P "本文将展示非负整数和负整数上的基本算术运算" --
      "比较, 加法, 减法, 乘法和除法. 整数及其上的运算都表示为纯无类型" $lambda
      "演算中的项. 唯一的构件是标识符, 抽象和应用. 没有使用常量或" $delta "规则. "
      "归约只遵循熟悉的" $beta "代换和" $eta "规则. 我们还展示了定义Church数码的前驱的两种方法. "
      "奇妙的是, 所有算术运算都不涉及Y组合子; 即便是除法也不需要Y.")
   (P "加法, 乘法, 平方和乘方很容易在" $lambda "演算中表达. "
      "我们讨论它们的" (Q "逆运算") -- "减法, 除法, 求平方根和离散对数"
      -- "的两种方法. 逆运算是相当大的挑战. 一种基于不动点的方法更优雅, 但相当不实用. "
      "对偶的方法依赖于计数, 它得到构造性的, 有用的, 尽管凌乱的项.")
   (P (B "版本"))
   (P "当前版本为1.2, 2002年7月14日.")
   (P (B "参考文献")
      (Ul (Li (Href "https://okmij.org/ftp/Computation/lambda-calc-div-neg.txt"
                    "lambda-calc-div-neg.txt")
              -- "文章本身. 它最初以" (Q "Negativism and division in lambda-calculus")
              "为题, 于2001年5月13日 (星期日) 23:12:25 GMT发表在新闻组comp.lang.functional上.")
          (Li (Href "https://okmij.org/ftp/Computation/lambda-arithm-neg.scm"
                    "lambda-arithm-neg.scm")
              -- "负数与整数上的四则运算. 这份源代码在" $lambda
              "演算中定义并测试了正负整数上的全部四则运算. "
              "这份代码要用Scheme中的实用" $lambda "计算器来求值.")
          (Li (Href "https://okmij.org/ftp/Haskell/LC_neg.lhs" "LC_neg.lhs")
              -- "负数与整数上的四则运算 [Haskell版本].")
          (Li (Href "https://okmij.org/ftp/Computation/lambda-calc-opposites.txt"
                    "lambda-calc-opposites.txt")
              -- "文章" (Q "Subtraction, division, logarithms and other opposites in Lambda calculus")
              ", 于2001年5月29日 (星期二) 20:58:02 -0700发表在comp.lang.functional上.")
          (Li (Href "https://okmij.org/ftp/Computation/lambda-arithm-div-term.scm"
                    "lambda-arithm-div-term.scm")
              -- "除法的" $lambda "项. 实现两个有符号整数 (同样表示为" $lambda "项) "
              "的除法的不加修饰的" $lambda "项. 上面的文章详细解释了这个除法项是如何推导出来的.")))
   (H2. "基本的" $lambda "演算项" #:id "basic")
   (P "基本" $lambda "项的定义: Church数码, 组合子, 布尔值等. "
      "这些是运行更高级的例子所需的基本" $lambda
      "演算项. 给出了两个版本的项, 分别使用Scheme计算器和Haskell计算器的记号.")
   (P (B "版本"))
   (P "当前版本为1.3, 2002年8月18日.")
   (P (B "参考文献")
      (Ul (Li (Href "https://okmij.org/ftp/Scheme/lambda-arithm-basic.scm"
                    "lambda-arithm-basic.scm")
              -- "Scheme计算器版本.")
          (Li (Href "https://okmij.org/ftp/Haskell/LC_basic.lhs" "LC_basic.lhs")
              -- "Haskell计算器版本: 定义这些项并展示其用法的文学化Haskell代码.")))
   (H2. "前驱与列表在简单类型" $lambda "演算中不可表示" #:id "predecessor")
   (P "Church编码的数码的前驱, 或者一般地说, 带有" (Code "car") "和" (Code "cdr")
      "运算的列表的编码, 在简单类型" $lambda "演算中都是不可能的. Henk Barendregt的"
      (Q "The impact of the lambda-calculus in logic and computer science")
      " (The Bulletin of Symbolic Logic, v3, N2, 1997年6月) 第186页上有这样一段话:"
      (Blockquote
       (P "即便对于像前驱这样简单的函数, " $lambda "可定义性也一度是个悬而未决的问题. "
          "从我们现在的知识来看, 人们不禁想这样解释: 虽然" $lambda "演算是作为一种无类型理论构想的, "
          "但可类型化的项更符合直觉. 而加法和乘法函数都可以由可类型化的项定义, "
          "[101] 和 [108] 刻画了(简单)类型" $lambda "演算中" $lambda "可定义的函数, "
          "而前驱不在其中 [Kleene拔掉四颗智齿的故事从略...]")
       (P "(参考文献108是R.Statman: The typed lambda calculus is not elementary recursive. "
          "Theoretical Comp. Sci., vol 9 (1979), pp. 73-81.)")))
   (P "由于列表是数码的推广" -- (Code "cons") "是后继, " (Code "append")
      "是加法, " (Code "tail") " (又名" (Code "cdr") ") 是前驱" --
      "由此可知列表不能在简单类型" $lambda "演算中编码.")
   (P "要编码这两种运算, 我们需要归纳 (一般地, 递归) 类型, 或者带有多态性的System F. "
      "第一种方法最常见. 确实, 熟悉的列表定义"
      (CodeB "data List a = Nil | Cons a (List a)")
      "给出了一个 (同构) 递归数据类型 (在Haskell中如此. 在ML中, 它是一个归纳数据类型).")
   (P "列表也可以在System F中表示. 事实上, 我们并不需要完整的System F "
      "(其中类型重建是不可判定的). 我们只需要带有高阶秩类型的Hindley-Milner系统的扩展, "
      "它只需要少量的类型标注, 却能推断出所有其他项的类型. Haskell和OCaml都支持这一扩展. "
      "借助这样的扩展, 我们可以用列表的折叠来表示列表, 如下面的代码所示. "
      "较少为人所知的是, 这种表示是忠实的: 我们可以实现所有的列表运算, 包括"
      (Code "tail") ", " (Code "drop") ", 甚至" (Code "zip") ".")
   (P (B "参考文献")
      (Ul (Li (Href "https://okmij.org/ftp/Streams.html#zip-folds"
                    "How to zip folds: A library of fold transformers (streams)"))
          (Li (Href "https://okmij.org/ftp/Computation/list-representations.txt"
                    "list-representations.txt")
              -- "详细讨论了Haskell中列表的各种表示及其类型问题. 这条消息最初以"
              (Q "Re: Lists vs. Monads") "为题, 于2005年7月21日 (星期四) "
              "19:30:38 -0700 (PDT) 发表在Haskell-Cafe邮件列表上.")))
   (H2. "嵌入OCaml的" $lambda "演算及其规范化" #:id "lambda-normalizer-ocaml")
   (P "我们展示" $lambda "演算在OCaml中的一种实用, 方便, 无需预处理器的嵌入及其规范化. "
      "被嵌入的项的解释器之一是一个规范化器, 它通过相当于正规序归约的过程产生" $beta "规范的项. "
      "确切地说, 规范形式是通过基于求值的规范化与延迟代换的结合得到的. "
      "不过我们确实保持了与正规序归约步骤的紧密对应, 因而能准确地给出正规序归约的计数.")
   (P "源演算是无类型纯" $lambda "演算, 以tagless-final风格, 使用高阶抽象语法嵌入OCaml. "
      "开项通过包进" $lambda "来表示; 由于我们在" $lambda "之下规范化, 这其实不构成限制.")
   (P "我们的" $lambda "演算是纯的, 没有常量或原始运算 (除了应用). "
      "然而, 由于嵌入在OCaml之中, 我们可以用OCaml的let绑定给项起方便的名字, 并通过名字引用项. "
      "下面是几个例子:"
      (CodeB "let id = lam \"x\" (fun x -> x)")
      $lambda "抽象的体是一个OCaml函数. OCaml变量照原样充当" $lambda "演算的变量. 构造子"
      (Code "lam") "的第一个参数是一个字符串" -- "在美观打印该项时给约束变量起的名字. "
      "OCaml中缀运算符" (Code "@@") "是低优先级的OCaml应用, 让我们可以不加括号地写出恒等项:"
      (CodeB "let id = lam \"x\" @@ fun x -> x")
      "可以把" (Code "@@") "读作传统记号中的" (Q "点") ". " $lambda
      "演算的应用用左结合的中缀运算符" (Q "斜杠") "表示."
      (CodeB "let cmp = lam \"f\" @@ fun f -> lam \"g\" @@ fun g -> lam \"x\" @@ fun x -> f / (g / x)
let delta = lam \"x\" (fun x -> x / x)
let omega = delta / delta
let fix   = lam \"f\" @@ fun f -> delta / (lam\"u\" @@ fun u -> f / (u / u))"))
   (P "一个被嵌入的" $lambda "演算项可以有多种解释方式: 美观打印, 转换为Scheme表达式以在Scheme中求值, "
      "测量大小, 规范化" -- "包括带有正规序归约步数计数的规范化. "
      "很容易扩展规范化器使之也产生归约轨迹. 美观打印器试图聪明一些, "
      "尽可能保留用户给出的变量名 (仅当冲突迫在眉睫时才通过在名字后面附加整数计数器来重命名变量).")
   (P "作为一个例子,"
      (CodeB "lam \"x\" @@ fun x -> lam \"y\" @@ fun y -> fst / (pair / x / y)")
      "在六步归约内规范化为等于" (Code "lam \"x\" @@ fun x -> lam \"y\" @@ fun y -> x")
      "的项. 可以通过手工规范化来确认这个计数.")
   (P (B "版本"))
   (P "当前版本为2019年9月.")
   (P (B "参考文献")
      (Ul (Li (Href "https://okmij.org/ftp/tagless-final/pred.ml" "pred.ml")
              -- "规范化器, 美观打印器和其他解释器的完整OCaml代码. "
              "这份代码包含非常多的测试, 以及一个较大的应用: 数和树上的前驱.")))
   (H2. "Haskell中的一个实用" $lambda "计算器" #:id "lambda-calculator-haskell")
   (P "这个计算器实现了一个看起来高效而优雅的正规序归约算法. "
      "它和yacc所用的算法几乎相同, 只有一个关键的区别. "
      "这个计算器在" $beta "代换的卫生性上也采取了一种更函数式的方法, "
      "即只在绝对必要之处给标识符着色. 这种方法之所以" (Q "更函数式")
      ", 是因为它避免了全局计数器, 也避免了在整个过程中传递颜料桶. "
      "计算器与Haskell的集成让我们可以把项存放在变量中, 并方便直观地组合它们.")
   (P "正规序归约的传统做法包含一个令人不快的说法" (Q "一直煮到熟为止")
      ". 这个说法使得必须记录归约的尝试, 并意味着一个丑陋的迭代算法. "
      "我们提出一种看起来高效而优雅的技术, 它可以通过直观的重写规则来实现. "
      "我们的计算器像yacc一样拥有一个栈, 通过一系列" (Code "shift") "和"
      (Code "reduce") "步骤工作. 与yacc唯一显著的区别在于, " $lambda "计算器在一次成功的归约步骤之后会"
      (Q "重新分析") "结果. 我们的" (Q "分析器") " (" $lambda "计算器) 的源语言和目标语言是相同的; "
      "因此, 分析器确实可以应用于自身.")
   (P "分析栈可以是隐式的. 在那种情况下, 这个算法可以用于Twelf中有类型" $lambda "项的规范化.")
   (P "下面的例子表明, " $lambda "演算变成了嵌入Haskell的领域特定语言:"
      (CodeB "> c0 = f ^ x ^ x                -- Church numeral 0
> succ = c ^ f ^ x ^ f # (c # f # x)            -- Successor

> c1 = eval $ succ # c0   -- pre-evaluate other numerals
> c2 = eval $ succ # c1
> c3 = eval $ succ # c2
> c4 = eval $ succ # c3"))
   (P "把项存放在Haskell变量中并预先求值 (即规范化) 确实很方便. 它们确实是项. "
      "我们随时可以让解释器显示一个项. 例如, " (Code "show c4") "得到"
      (Code "(\\f. (\\x. f (f (f (f x)))))") "."
      (CodeB "let mul = a ^ b ^ f ^ a # (b # f)                 -- multiplication
eval $ mul # c1 ---> (\\b. b), the identity function
eval $ mul # c0 ---> (\\b. (\\f. (\\x. x))), which is \"const 0\"")
      "这些是代数的结果: 任何数乘以零总是得零. 我们现在可以看到" $lambda
      "演算如何能用于定理证明, 甚至是对全称量化的公式.")
   (P "这个计算器实现了Fairbairn博士的建议, 即限制打印的项的深度. "
      "这使得求值和打印某些发散的项 (所谓尾发散的项) 成为可能:"
      (CodeB "Lambda_calc> let y_comb = f^((p^p#p) # (c ^ f#(c#c))) in eval $ y_comb#c
    c (c (c (c (c (c (c (c (c (c (...))))))))))")
      $lambda "演算与Haskell配合得如此之好, 令人惊叹.")
   (P "计算器的一个单子版本会显示归约步骤的轨迹.")
   (P (B "版本"))
   (P "当前版本为2.3, 2005年5月5日.")
   (P (B "参考文献")
      (Ul (Li (Href "https://okmij.org/ftp/Haskell/Lambda_calc.lhs" "Lambda_calc.lhs")
              -- "这个计算器的完整的文学化Haskell代码. "
              "这份代码还包括一些便利函数, 用于列出项的自由变量, 以及模" $alpha "重命名比较两个项. "
              "后者在内置的回归测试中被大量使用. 要运行测试, 对" (Code "all_tests")
              "求值即可. 这份代码最初发表在2002年4月28日 (星期日) 14:11:59 -0700"
              "于Haskell邮件列表上的消息" (Q "ANN: Normal-order evaluation as bottom-up parsing")
              "中.")
          (Li "第" (Ref "basic") "章 (基本的" $lambda "演算项)")
          (Li "Reynald Affeldt. Abstract machines for functional languages. A Survey"
              -- "这篇综述描述了SECD, Krivine, CAM和ZAM机器以及它们的若干变体. "
              "顺带一提, " (Code "Lambda_calc.lhs") "看起来与Krivine, SECD或其他机器没有多少共同之处. "
              (Code "Lambda_calc.lhs") "这台机器有栈, 但没有环境的概念. "
              "{译注: 原网页此处因排版错误把下划线变成了强调, 显示为"
              (Code "Lambda&lt;em&gt;calc.lhs") "; 这里改正为" (Code "Lambda_calc.lhs") ".} "
              "这表明了一个更大的区别: 在" (Code "Lambda_calc.lhs") "中, 变量"
              (Q "没有意义") ". 对这台机器来说, " $lambda "项的规范化是一种纯句法的变换, "
              "类似于普通的分析器把" (Code "(((a+b)))") "变换为" (Code "a+b") ".")))
   (H2. "Scheme中的一个实用" $lambda "计算器" #:id "lambda-calculator-scheme")
   (P "下面的代码实现了一个无类型" $lambda "演算的正规序解释器. 这个解释器允许项的"
      (Q "快捷方式") ". 快捷方式不是一等的, 也不改变" $lambda
      "演算的语义. 但它们使复杂的项更容易定义和应用.")
   (P "这份代码还包括一些便利工具: 跟踪所有的归约, 模" $alpha "重命名比较两个项, 等等.")
   (P (B "版本"))
   (P "当前版本为1.1, 2001年3月30日.")
   (P (B "参考文献")
      (Ul (Li (Href "https://okmij.org/ftp/Scheme/index.html#lambda-calc"
                    "A practical lambda-calculator in Scheme"))
          (Li "第" (Ref "basic") "章 (基本的" $lambda "演算项)")))
   (H2. "作为CPS R5RS宏的" $lambda "计算器" #:id "lambda-calculator-macro-cps")
   (P "又一个无类型" $lambda "演算的正规序解释器, 实现为一个syntax-rule宏. "
      "计算器的源语言和对象语言都是普通的Scheme项. 计算器的" $lambda "抽象就是Scheme的普通" (Code "lambda") "形式:"
      (CodeB "(?lc-calc
 ((lambda (x) (x x)) (lambda (y) (y z))) ; term to reduce
 (??!lambda (result) (display '(??! result)))
)")
      "展开为" (Code "(display '(z z))") ". 那个奇怪的" (Code "??!lambda")
      "是一个宏" $lambda -- "(元)计算器的抽象.")
   (P "这个计算器规范化普通的Scheme项. 其结果可以在带常量的按值调用" $lambda
      "演算 (即Scheme) 中编译和求值. 因此, 这个" $lambda "计算器充当了部分求值器.")
   (P (B "版本"))
   (P "当前版本为2001年12月16日.")
   (P (B "参考文献")
      (Ul (Li (Href "https://okmij.org/ftp/Scheme/macros.html#macro-lambda-calc"
                    "Lambda-calculator as a R5RS macro"))))
   (H2. "作为简短的直接风格R5RS宏的" $lambda "计算器" #:id "lambda-calculator-macro-direct")
   (P "又一个无类型" $lambda "演算的正规序解释器, 实现为一个" (Em "直接风格")
      "的syntax-rule宏. 这个实现是最短也是最快的. 它不直接做" $alpha "重命名, 也不直接做代换. "
      "一切都与规范化融为一体, 一切都被推迟到尽可能晚的时刻. "
      "计算器的源语言和对象语言都是普通的Scheme项. 计算器的" $lambda "抽象就是Scheme的普通" (Code "lambda") "形式:"
      (CodeB "(((NORM ((lambda (c)     ; succ
            (lambda (f) (lambda (x) (f ((c f) x)))))
         (lambda (f) f)  ; c1
        ))
  (lambda (u) (+ 1 u))) 0)")
      "对把" (Code "succ") " " $lambda "项应用于Church数码1 (即" (Code "c1")
      ") 的应用式进行规范化. 结果是一个Scheme过程, 再把它应用于Scheme值"
      (Code "(lambda (u) (+ 1 u))") "和" (Code "0") ", 得到2" --
      "这表明规范化的结果是Church数码2.")
   (P "这个计算器规范化普通的Scheme项. 其结果可以在带常量的按值调用" $lambda
      "演算 (即Scheme) 中编译和求值. 因此, 这个" $lambda "计算器充当了部分求值器.")
   (P (B "版本"))
   (P "当前版本为2004年12月.")
   (P (B "参考文献")
      (Ul (Li (Href "https://okmij.org/ftp/Scheme/macros.html#macro-lambda-calc"
                    "Lambda-calculator as a R5RS macro"))))
   (H2. "三行代码的类型层面按值调用" $lambda "计算器" #:id "haskell-type-level")
   (P "我们展示一个带有布尔值, 自然数和情况判别的按值调用" $lambda "演算的"
      (Em "类型层面") "解释器. 它的项是Haskell类型. 用函数依赖来进行类型层面的归约是众所周知的. "
      "此前所缺少的是带有具名参数和闭包的抽象的编码.")
   (P "这个解释器的核心确实只需三行:"
      (CodeB "instance                                   E (F x)           (F x)
instance (E y y', A (F x) y' r)         => E ((F x) :&lt; y)    r
instance (E (x :&lt; y) r', E (r' :&lt; z) r) => E ((x :&lt; y) :&lt; z) r")
      "第一行说抽象求值为自身, 第二行执行可约式, 第三行递归地寻找可约式. "
      "抽象的表示从" (Code "S") "组合子的表达式中一目了然, 它同样只需三行:"
      (CodeB "instance A (F CombS)     f (F (CombS,f))
instance A (F (CombS,f)) g (F (CombS,f,g))
instance E (f :&lt; x :&lt; (g :&lt; x)) r => A (F (CombS,f,g)) x r")
      "类型类" (Code "A f x r") "的实例定义了把" (Code "f") "应用于" (Code "x")
      "的结果" (Code "r") ". 最后一行给出了熟悉的" (Code "S") "的" $lambda "表达式, "
      "用的是熟悉的变量名" (Code "f") ", " (Code "g") "和" (Code "x")
      ". 另外两行构建闭包" (Q "记录") ". 闭包转换确实就是诀窍所在. "
      "第二个诀窍是利用实例选择机制. 当类型检查器选择一个类型类实例时, "
      "它会实例化这个实例, 对实例头部中的类型变量进行代换. "
      "类型检查器因而完成了作为" $beta "归约之基础的代换这一基本运算. "
      "难怪我们的" $lambda "计算器如此简单.")
   (P "应用序不动点组合子的编码甚至更简单:"
      (CodeB "data Rec l
instance E (l :&lt; (F (Rec l)) :&lt; x) r => A (F (Rec l)) x r")
      "它表达了把应用" (Code "(fix l) x") "归约为" (Code "l (fix l) x")
      ". 文章展示了使用这个不动点组合子的几个例子, 例如计算Fibonacci数. "
      "顺带一提, 这份代码似乎构成了对带有undecidable instances扩展的Haskell类型系统"
      "确实是Turing完备的这一事实的最短证明.")
   (P "这个类型层面的" $lambda "计算器虽然平凡, 却具有所期望的性质, 例如对闭包和高阶函数的处理. "
      "它使用具名的函数参数而非De Bruijn索引, 并且基于显式代换. "
      "我们同样依靠Haskell类型检查器来进行适当的" $alpha "转换.")
   (P (B "版本"))
   (P "当前版本为1.1, 2006年9月14日.")
   (P (B "参考文献")
      (Ul (Li (Href "https://okmij.org/ftp/Haskell/TypeLC.lhs" "TypeLC.lhs")
              -- "完整的文学化Haskell代码, 附有解释和测试, "
              "包括Fibonacci, S和K组合子以及组合子算术. "
              "这份代码最初发表在2006年9月14日 (星期四) 19:07:29 -0700 (PDT) "
              "于Haskell邮件列表上的消息"
              (Q "On computable types. I. Typed lambda and type closures") "中.")
          (Li (Href "https://okmij.org/ftp/Haskell/dependent-types.html#computable-types"
                    "Applications of computable types"))))
   ))
