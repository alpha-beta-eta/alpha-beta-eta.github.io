#lang racket
(provide thunk:abstracting_abstract_machines.html)
(require SMathML)
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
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
;fonts
(define (It s) (Mi s #:attr* '((mathvariant "italic"))))
(define (Bf s) (Mi s #:attr* '((mathvariant "bold"))))
(define (Tt s) (Mi s #:attr* '((mathvariant "monospace"))))
(define (Rm s) (Mi s #:attr* '((mathvariant "normal"))))
(define (Hat x)
  (Mover #:attr* '((accent "true"))
         x (Mo "&#x2C6;" #:attr* '((stretchy "true")))))
(define (Bar x)
  (Mover #:attr* '((accent "true"))
         x (Mo "&#xAF;" #:attr* '((stretchy "true")))))
(define (Over x label)
  (Mover (Mover #:attr* '((accent "true"))
                x (Mo "&OverBrace;" #:attr* '((stretchy "true"))))
         label))
;layout
(define $quad (Mspace #:attr* '((width "1em"))))
(define (Txt . x*)
  (apply : (map (lambda (x) (if (string? x) (Mtext x) x)) x*)))
(define (Side . x*) (: $quad (apply Txt x*)))
(define (Tab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define (Lines align . x*) (apply Tab align (map list x*)))
(define (L . x*) (apply Lines "left" x*))
(define (R . x*) (apply Lines "right" x*))
(define (Machine head . row*)
  (apply Mtable
         #:attr* '((columnalign "left right") (rowlines "solid none")
                   (columnlines "solid") (rowspacing "0.6em")
                   (columnspacing "1.5em"))
         (Mtr (Mtd #:attr* '((columnspan "2") (columnalign "center")) head))
         (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define split1 (&split 1))
;atoms
(define $varsigma (Mi "&sigmaf;"))
(define $varsigma^ (&prime $varsigma))
(define $vs:hat (Hat $varsigma))
(define $vs:hat^ (&prime $vs:hat))
(define $sigma:hat (Hat $sigma))
(define $sigma:hat^ (&prime $sigma:hat))
(define $sigma:hat^^ (&Prime $sigma:hat))
(define $sigma:hat_0 (_ $sigma:hat $0))
(define $ell (Mi "&ell;"))
(define $beta_v:rel (_ (Mo "&beta;") $v))
(define $e0^ (_^ $e $0 $prime))
(define $e1^ (_^ $e $1 $prime))
(define $star (Mo "&#x22C6;"))
(define $setminus (Mo "&setminus;"))
(define $notin (Mo "&notin;"))
(define $ni (Mo "&ni;"))
(define $simeq (Mo "&simeq;"))
(define $sqsub (Mo "&sqsub;"))
(define-infix*
  (&setminus $setminus)
  (&notin $notin)
  (&ni $ni)
  (&simeq $simeq)
  (&sqsub $sqsub))
(define $->fin (_ $-> (Rm "fin")))
(define (&->fin a b) (: a $->fin b))
(define $\|--> (Mo "&longmapsto;"))
(define $\|-->> (Mo "&#x2905;"))
(define (Step m) (_ $\|--> m))
(define (Steps m) (_ $\|-->> m))
(define (&step m a b) (: a (Step m) b))
(define (&steps m a b) (: a (Steps m) b))
(define $wild (Mi "_"))
(define $bul (Mi "&bull;"))
(define $bigsqcup (Mo "&bigsqcup;"))
(define BigJoin (make-bigop $bigsqcup))
(define BigUnion (make-bigop $Union))
;sets
(define $Exp (It "Exp"))
(define $Env (It "Env"))
(define $Kont (It "Kont"))
(define $Store (It "Store"))
(define $Store:hat (Hat $Store))
(define $Addr (It "Addr"))
(define $Val (It "Val"))
(define $Var (It "Var"))
(define $Storable (It "Storable"))
(define $Time (It "Time"))
(define $Lab (It "Lab"))
(define $Lab_bot (_ $Lab $bottom))
(define $Contour (It "Contour"))
(define $Contour:hat_k (_ (Hat $Contour) $k))
(define $Lam (It "Lam"))
(define $Handl (It "Handl"))
(define $System (It "System"))
(define $System_0 (_ $System $0))
(define Σ:hat (Hat Σ))
;functions
(define $inj (It "inj"))
(define $eval (It "eval"))
(define $aval (It "aval"))
(define $dom (It "dom"))
(define $rng (It "rng"))
(define $tick (It "tick"))
(define $alloc (It "alloc"))
(define $tick:hat (Hat $tick))
(define $alloc:hat (Hat $alloc))
(define $lfp (Rm "lfp"))
(define $fv (Bf "fv"))
(define $OK (Mi "&Oscr;&Kscr;"))
(define $OK:hat* (^ (Hat $OK) $star))
(define $LL (Mi "&Lscr;&Lscr;"))
(define $LL_sigma (_ $LL $sigma))
(define $GG (Mi "&Gscr;"))
(define $BBB (Mi "&Bscr;"))
(define $LLL (Mi "&Lscr;"))
;machine names
(define $CEK (It "CEK"))
(define $CESK (It "CESK"))
(define $CESK* (^ $CESK $star))
(define $CESK*t (_^ $CESK $t $star))
(define $LK (It "LK"))
(define $LK* (^ $LK $star))
(define $LK*t (_^ $LK $t $star))
(define $LK^* (^ $LK (: $prime $star)))
(define $CESHK (It "CESHK"))
(define $CESHK* (^ $CESHK $star))
(define $CESHK*t (_^ $CESHK $t $star))
(define $CM (It "CM"))
(define $CM* (^ $CM $star))
(define $CM*t (_^ $CM $t $star))
(define $GC (It "GC"))
;machine names in prose
(define :CESK* (^ (Rm "CESK") $star))
(define :LK* (^ (Rm "LK") $star))
(define :CESHK* (^ (Rm "CESHK") $star))
(define :CM* (^ (Rm "CM") $star))
(define :lsec (_ $lambda (Rm "sec")))
;syntax
(define (Tup . x*) (ang0 (apply &cm x*)))
(define (Pr . x*) (par0 (apply &cm x*)))
(define (Lam x e) (@ $lambda x $. e))
(define $lam (Lam $x $e))
(define (Sx . x*) (@ (apply split1 x*)))
(define $e0e1 (Sx $e_0 $e_1))
(define $ee (Sx $e $e))
(define $if:tt (Tt "if"))
(define $set!:tt (Tt "set!"))
(define $callcc (Tt "callcc"))
(define $#f (Tt "#f"))
(define $throw (Tt "throw"))
(define $catch (Tt "catch"))
(define $fail (Tt "fail"))
(define $grant:tt (Tt "grant"))
(define $test (Tt "test"))
(define $frame (Tt "frame"))
(define $deny (Rm "deny"))
(define $grant (Rm "grant"))
(define $hole (bra0 (Mspace #:attr* '((width "0.4em")))))
(define (Plug E e) (: E (bra0 e)))
;continuations and storables
(define (K name . x*)
  (if (null? x*)
      (Bf name)
      (apply appl (Bf name) x*)))
(define $mt (Bf "mt"))
(define (Ar . x*) (apply K "ar" x*))
(define (Fn . x*) (apply K "fn" x*))
(define (IfK . x*) (apply K "if" x*))
(define (SetK . x*) (apply K "set" x*))
(define (Hn . x*) (apply K "hn" x*))
(define (Dk . x*) (apply K "d" x*))
(define (Ck . x*) (apply K "c" x*))
(define (Bsub name n) (_ (Bf name) (Mn n #:attr* '((mathvariant "bold")))))
(define $c1 (Bsub "c" "1"))
(define $c2 (Bsub "c" "2"))
(define (C1 . x*) (apply appl $c1 x*))
(define (C2 . x*) (apply appl $c2 x*))
(define (Km name m . x*)
  (if (null? x*)
      (^ (Bf name) m)
      (apply appl (^ (Bf name) m) x*)))
(define $a_mt (_ $a $mt))
(define (Ext f x v) (: f (bra0 (&\|-> x v))))
(define (Join s . b*) (&sqcup s (bra0 (apply &cm b*))))
(define (B= a v) (&\|-> a v))
(define (Where . x*) (apply Side "其中&nbsp;" x*))
(define (If . x*) (apply Txt "若&nbsp;" x*))
(define (Head m . x*)
  (if (null? x*)
      (&step m $varsigma $varsigma^)
      (: (&step m $varsigma $varsigma^) (apply Txt ",&nbsp;其中&nbsp;" x*))))
(define (HeadA m . x*)
  (if (null? x*)
      (&step m $vs:hat $vs:hat^)
      (: (&step m $vs:hat $vs:hat^) (apply Txt ",&nbsp;其中&nbsp;" x*))))
(define $kappa=sigma:hat_a (&in $kappa (app $sigma:hat $a)))
(define $b=alloc (&= $b (appl $alloc:hat $vs:hat $kappa)))
(define $u=tick (&= $u (appl $tick:hat $vs:hat $kappa)))
(define $abs-head-std (&cm $kappa=sigma:hat_a $b=alloc $u=tick))
(define Card ver0)
(define (Floor x k) (_ (: (Mo "&lfloor;") x (Mo "&rfloor;")) k))
(define (In x A) (&in x A))
(define (thunk:abstracting_abstract_machines.html)
  (parameterize ([local-entry? #f]
                 [separate-class? #t])
  (TnTmPrelude
   #:title "抽象化抽象机"
   #:css "styles.css"
   (H1. "抽象化抽象机")
   (P "David Van Horn (Northeastern University), Matthew Might (University of Utah). "
      "原文标题为" (Q "Abstracting Abstract Machines") ", 发表于ICFP&rsquo;10 (2010年9月27&ndash;29日, "
      "美国马里兰州巴尔的摩), 这里依据的是arXiv:1007.4446v2 (2010年9月7日). "
      "{原注: 第一作者由美国国家科学基金会 (National Science Foundation) 通过拨给Computing Research Association的"
      "0937060号基金资助, 用于CIFellow项目.}")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("abstract machine" "抽象机")
     ("abstract interpretation / static analysis" "抽象解释 / 静态分析")
     ("store / store-allocate / store-allocated continuation" "存储 / 在存储中分配 / 在存储中分配的延续")
     ("structural abstraction" "结构性抽象")
     ("pointer refinement" "指针求精")
     ("time-stamp / time-stamped" "时间戳 / 带时间戳的")
     ("refactoring" "重构")
     ("lock-step" "步调一致")
     ("sound / soundness / decidability" "可靠的 / 可靠性 / 可判定性")
     ("storable value / denotable value" "可存储值 / 可指称值")
     ("join / dereference" "并 / 解引用")
     ("transition relation / transitive closure" "转移关系 / 传递闭包")
     ("abstraction map" "抽象映射")
     ("contractum" "归约结果")
     ("standard reduction machine" "标准归约机")
     ("intensional / extensional" "内涵的 / 外延的")
     ("widening operator / lattice of approximation" "加宽算子 / 近似格")
     ("return-flow" "返回流")
     ("contour / call string / call site" "轮廓 / 调用串 / 调用点")
     ("context-sensitive / polyvariance / monovariant" "上下文敏感的 / 多变性 / 单变的")
     ("thunk / delayed computation / forced value" "thunk / 延迟计算 / 已强制的值")
     ("space leak" "空间泄漏")
     ("exception handler" "异常处理器")
     ("abstract garbage collection / live locations" "抽象垃圾回收 / 活跃位置")
     ("stack inspection / continuation marks" "栈检查 / 延续标记")
     ("permission / principal / annotator" "权限 / 主体 / 标注器")
     ("single-threaded store" "单线程存储")
     ("properly tail-recursive" "真正尾递归的")
     ("calculational (abstract interpretation)" "演算式的 (抽象解释)")
     ("reachable-states model" "可达状态模型"))
    'align "center")
   (H2 "摘要")
   (P "我们描述一种推导式的抽象解释方法, 当它被应用于久已确立的抽象机时, "
      "能够产生新颖且显然可靠的静态分析. 为了展示这一技术并支持我们的论断, "
      "我们把Felleisen和Friedman的CEK机, Krivine机的一个惰性变体, "
      "以及Clements和Felleisen的进行栈检查的CM机都变换成了它们自身的抽象解释. "
      "所得到的分析能够界定程序事件的时间顺序, 预测返回流与栈检查的行为, "
      "并近似按需参数的流动与求值. 对于所有这些机器, 我们发现, "
      "一系列众所周知的具体机器重构, 再加上一种我们称为在存储中分配的延续的技术, 就能得到这样的机器: 只需限定它们的存储的大小, 它们就抽象成为静态分析. "
      "我们表明这一技术可以统一地扩展, 从而能够对现实的语言特性进行静态分析, "
      "包括尾调用, 条件, 副作用, 异常, 第一级延续, 乃至垃圾回收.")
   (P (B "Categories and Subject Descriptors") " F.3.2 [Logics and Meanings of Programs]: "
      "Semantics of Programming Languages&mdash;Program analysis, Operational semantics; "
      "F.4.1 [Mathematical Logic and Formal Languages]: Mathematical Logic&mdash;Lambda calculus "
      "and related systems")
   (P (B "General Terms") " Languages, Theory")
   (P (B "关键词") ": 抽象机, 抽象解释")
   (H2. "引言" #:id "sec-intro")
   (P "像CEK机和Krivine机这样的抽象机是一阶的状态转移系统, 它们代表了一个真实的语言实现的核心. "
      "另一方面, 基于语义的程序分析所关心的是, 在这样一台机器运行程序时, "
      "安全地近似它的内涵性质. 因此, 想要从机器系统地推导出分析, 以近似现实的运行时系统的核心, "
      "似乎是很自然的.")
   (P "我们的目标是发展一种技术, 它通过把给定的机器描述变换为计算其有限近似的另一个机器描述的方法, "
      "使得对抽象机直接进行抽象解释成为可能.")
   (P "我们表明, 用" (B "在存储中分配的延续")
      "来重构一台机器的技术, 使得通过限定机器的存储就能进行直接的结构性抽象. "
      "{原注: 结构性抽象按分量, 逐点以及逐成员地分配.} "
      "因此, 我们能够把用来建模语言特性的语义技术, 转换为用来推理这些特性本身的行为的静态分析技术. "
      "通过抽象众所周知的机器, 我们的技术给出了能够推理按需求值, 高阶函数, 尾调用, 副作用, "
      "栈结构, 异常和第一级延续的静态分析器.")
   (P "在存储中分配的延续背后的基本想法并不新鲜. SML/NJ在堆中分配延续已经有十多年了 "
      (Cites 28) ". 乍看之下, 在一台带有在存储中分配的延续的抽象机中建模程序栈, "
      "似乎不会带来任何真正的好处. 的确, 就定义程序的意义这一目的而言, 并没有任何好处, "
      "因为程序的意义并不依赖于栈的实现策略. 然而, 更仔细的考察会发现, "
      "在存储中分配延续消除了机器状态空间的定义中的递归. 状态空间中没有了递归结构, "
      "抽象机就可以通过一个简单的结构性抽象转换为一个抽象解释器.")
   (P "为了展示这一方法的适用性, 我们推导出以下语言的抽象解释器:"
      (Ul (Li "一个带有状态和控制的按值调用" $lambda "演算, 基于Felleisen和Friedman的CESK机 "
              (Cites 13) ",")
          (Li "一个按需调用" $lambda "演算, 基于由Ager, Danvy和Midtgaard推导出的Krivine机的一个尾递归的惰性变体 "
              (Cites 1) ", 以及")
          (Li "一个带有栈检查的按值调用" $lambda "演算, 基于Clements和Felleisen的CM机 "
              (Cites 3) ";"))
      "并使用抽象垃圾回收来提高精度 " (Cites 25) ".")
   (H3 "概要")
   (P "在" (Ref "sec-cek") "中, 我们从CEK机出发, 尝试进行结构性的抽象解释, "
      "却发现被机器中的两种递归结构挡住了去路: 环境和延续. 我们进行三项重构:"
      (Ol (Li "在存储中分配绑定,")
          (Li "在存储中分配延续, 以及")
          (Li "给机器状态打上时间戳;"))
      "分别得到CESK机, " :CESK* "机, 以及带时间戳的" :CESK*
      "机. 时间戳编码了机器执行的历史 (上下文), 便于进行上下文敏感的抽象. "
      "然后我们表明, 带时间戳的机器可以直接抽象为一个参数化的, 可靠的, 可计算的静态分析.")
   (P "在" (Ref "sec-lazy") "中, 我们对Krivine机的一个惰性变体 (略为简略地) 重演这一过程, "
      "得到按需程序的一个静态分析.")
   (P "在" (Ref "sec-state") "中, 我们纳入条件, 副作用, 异常, 第一级延续以及垃圾回收.")
   (P "在" (Ref "sec-stack") "中, 我们抽象CM (延续标记) 机, 得到栈检查的一个抽象解释.")
   (P "在" (Ref "sec-widening") "中, 我们用一个单线程的" (Q "全局")
      "存储来加宽这些抽象解释, 以加快收敛. 对于我们的一些分析器, "
      "这种加宽得到多项式时间的算法, 并把它们与已知的分析联系起来.")
   (H2. "从CEK到抽象" :CESK* #:id "sec-cek")
   (P "在本章中, 我们从一台基于按值调用" $lambda
      "演算的编程语言的传统机器出发, 逐步推导出这台机器的一个抽象解释. "
      "本章所遵循的提纲涵盖了系统地推导抽象解释器的基本步骤, 我们在本文其余部分都将遵循这些步骤.")
   (P "首先, 考虑如下的表达式语言: "
      "{原注: 关于句法的细则: 在程序分析中, 语义值常常用被分析程序的" (Em "句法片段")
      "来近似, 在这种情况下, 我们希望能够区分程序中原本相同的表达式的不同句法出现. "
      "非形式地说, 这意味着我们想要追踪表达式的源代码位置. 形式地说, 这是通过给表达式加上"
      (Em "标签") "并假定程序中所有的标签互不相同来实现的:"
      (MB (Tab "right center left left"
               (list (In $e $Exp) $::=
                     (&\| (^ $x $ell) (^ $ee $ell) (^ $lam $ell)) $)
               (list (In $ell $Lab) $ $ (Txt "一个无穷的标签集合."))))
      "不过, 只要标签无关紧要, 并且略去它们能使叙述更清楚, 我们就审慎地略去它们. "
      "因此, 它们只出现在关注" $k "-CFA的" (Ref "kcfa") "和" (Ref "sec-widening") "中.}"
      (MB (Tab "right center left left"
               (list (In $e $Exp) $::= (&\| $x $ee $lam) $)
               (list (In $x $Var) $ $ (Txt "一个标识符的集合.")))))
   (P "求值这个语言的一台标准机器是Felleisen和Friedman的CEK机 " (Cites 12)
      ", 我们正是从这台机器推导出抽象语义" -- "即机器行为的一个可计算的近似. "
      "这一推导中的大多数步骤都对应于众所周知的机器变换和现实世界中的实现技术" -- "并且这些步骤中的大多数只关心"
      (Em "具体机器") "; 只在最后才使用一个非常简单的抽象.")
   (P "本章余下部分的安排如下: 我们给出CEK机, 为它添加一个存储, 并用存储来分配变量绑定. "
      "这台机器恰好就是Felleisen和Friedman的CESK机 " (Cites 13)
      ". 在此基础上, 我们进一步利用存储来分配延续, 这对应于函数式语言编译器中使用的一种众所周知的实现技术 "
      (Cites 28) ". 然后我们" (Em "只抽象存储") ", 得到一个可靠地, 可计算地分析程序的框架.")
   (H3. "CEK机" #:id "cek")
   (P "求值程序的一种标准方法是依靠一条Curry-Feys式的标准化定理, 它大致是说: "
      "如果表达式" $e "在 (比如说) 按值调用" $lambda "演算中归约到" $e^
      ", 那么" $e "以一种规范的方式归约到" $e^
      ". 于是这种规范的方式就确定了一台求值程序的状态机: 一台标准归约机.")
   (P "为了给我们的语言定义这样一台机器, 我们定义求值上下文的文法以及归约概念 (例如"
      (_ $beta $v) "). 求值上下文是一个带有" (Q "洞")
      "的表达式. 对于从左到右的求值顺序, 我们把求值上下文" $E "定义为:"
      (MB (&::= $E (&\| $hole (Sx $E $e) (Sx $v $E))) "."))
   (P "一个表达式要么是一个值, 要么可以唯一地分解为一个求值上下文和一个可约式. 标准归约机是:"
      (MB (: (&step (_ $beta $v) (Plug $E $e) (Plug $E $e^))
             (Txt ",&nbsp;若&nbsp;") (: $e $beta_v:rel $e^)) "."))
   (P "然而, 这台机器并没有对现实的实现给出多少启发. 在每一步, 机器都要遍历程序的整个源代码来寻找可约式. "
      "找到之后, 可约式被归约, 归约结果被插回洞中, 然后重复这一过程.")
   (P "像CEK机这样可以从标准归约机推导出来的抽象机, 提供了一个外延上等价, 但更现实的求值模型, "
      "它适合高效的实现. CEK是基于环境的; 它使用环境和闭包来建模代换. 它把求值上下文表示为"
      (Em "延续") ", 这是一种由内向外地建模上下文的归纳数据结构. "
      "CEK这类机器的关键想法是, 不需要遍历整个程序来寻找下一个可约式, "
      "因而机器把将归约结果插入上下文与寻找下一个可约式这两个过程结合在了一起.")
   ((Figure #:id "fig-1")
    "CEK机."
    (MB (Machine
         (Head $CEK)
         (list (Tup $x $rho $kappa)
               (: (Tup $v $rho^ $kappa) (Where (&= (app $rho $x) (Pr $v $rho^)))))
         (list (Tup $e0e1 $rho $kappa)
               (Tup $e_0 $rho (Ar $e_1 $rho $kappa)))
         (list (Tup $v $rho (Ar $e $rho^ $kappa))
               (Tup $e $rho^ (Fn $v $rho $kappa)))
         (list (Tup $v $rho (Fn $lam $rho^ $kappa))
               (Tup $e (Ext $rho^ $x (Pr $v $rho)) $kappa)))))
   (P "CEK机的状态 " (Cites 12) " 由一个控制串 (一个表达式), 一个闭合控制串的环境, 以及一个延续组成:"
      (MB (Tab "right center left"
               (list (In $varsigma Σ) $= (&c* $Exp $Env $Kont))
               (list (In $v $Val) $::= $lam)
               (list (In $rho $Env) $= (&->fin $Var (&c* $Val $Env)))
               (list (In $kappa $Kont) $::= (&\| $mt (Ar $e $rho $kappa) (Fn $v $rho $kappa)))))
      "状态在约束变量的一致重命名之下视为相同. 环境是从变量到闭包的有限映射. 环境的扩展记作"
      (Ext $rho $x (Pr $v $rho^)) ".")
   (P "求值上下文" $E "由延续 (由内向外地) 表示如下: " $hole "由" $mt "表示; "
      (Plug $E (Sx $hole $e)) "由" (Ar $e^ $rho $kappa) "表示, 其中" $rho "闭合" $e^
      "以表示" $e ", 而" $kappa "表示" $E "; " (Plug $E (Sx $v $hole)) "由" (Fn $v^ $rho $kappa)
      "表示, 其中" $rho "闭合" $v^ "以表示" $v ", 而" $kappa "表示" $E ".")
   (P "CEK机的转移函数定义在" (Ref "fig-1") "中 (我们遵循教科书中对CEK机的处理 "
      (Cites '(11 "第102页")) "). 闭表达式" $e "的初始机器状态由" $inj "函数给出:"
      (MB (&= (app (_ $inj $CEK) $e) (Tup $e $empty $mt)) "."))
   (P "通常, 求值函数被定义为从闭表达式到答案的一个部分函数:"
      (MB (: (&= (app (_^ $eval $CEK $prime) $e) (Pr $v $rho))
             (Txt ",&nbsp;若&nbsp;") (&steps $CEK (app $inj $e) (Tup $v $rho $mt))) "."))
   (P "这给出了机器的一个外延的视角, 它是有用的, 例如可以用来证明相对于某个规范的求值函数 "
      "(比如由标准归约或组合式赋值定义的求值函数) 的正确性. 然而, 就程序分析的目的而言, "
      "我们更关心机器的内涵方面. 因此, 我们把程序的意义定义为可达机器状态的 (可能无穷的) 集合:"
      (MB (&= (app (_ $eval $CEK) $e) (setI $varsigma (&steps $CEK (app $inj $e) $varsigma))) "."))
   (P "由于停机问题, 判定可达机器状态集合的成员关系是不可能的. 于是, 抽象解释的目标是构造一个函数"
      (_ $aval (Hat $CEK)) ", 它是" (_ $eval $CEK) "函数的一个可靠且可计算的近似.")
   (P "我们可以通过构造一台在结构上与CEK机相似的机器来做到这一点: 它由一个"
      (Em "抽象状态转移关系") (&sube (@ (Step (Hat $CEK))) (&c* Σ:hat Σ:hat))
      "定义, 该关系作用于近似CEK机状态的" (Em "抽象状态") Σ:hat
      "之上; 此外还有一个把具体机器状态映射到抽象机器状态的抽象映射"
      (&: $alpha (&-> Σ Σ:hat)) ".")
   (P "于是抽象求值函数定义为:"
      (MB (&= (app (_ $aval (Hat $CEK)) $e)
              (setI $vs:hat (&steps (Hat $CEK) (app $alpha (app $inj $e)) $vs:hat))) ".")
      (Ol (Li "我们这样来达到" (Em "可判定性") ": 构造近似时使得被抽象的机器的状态空间是有限的, "
              "这保证了对于任何闭表达式" $e ", 集合" (app $aval $e) "都是有限的.")
          (Li "我们这样来达到" (Em "可靠性") ": 证明被抽象的机器的转移保持抽象映射, 使得若"
              (: $varsigma $\|--> $varsigma^) "且" (&sqsube (app $alpha $varsigma) $vs:hat)
              ", 则存在一个抽象状态" $vs:hat^ "使得" (: $vs:hat $\|--> $vs:hat^) "且"
              (&sqsube (app $alpha $varsigma^) $vs:hat^) ".")))
   (P (B "抽象解释的第一次尝试: ")
      "抽象机器状态空间的一个简单方法是应用" (Em "结构性抽象解释")
      ", 它沿着机器状态 (即表达式, 环境和延续) 的结构, 逐点, 逐元素, 按分量以及逐成员地提升抽象.")
   (P "对CEK机采用结构性抽象方法的问题在于, 环境和延续都是递归结构. 结果, 映射" $alpha
      "所产生的对象位于一个具有递归结构的抽象状态空间中, 这意味着这个空间是无穷的. "
      "在无穷的状态空间上进行抽象解释是可能的, 但需要一个加宽算子. 加宽算子加速在近似格中的上升, "
      "并且必须保证收敛. 对于这些语义, 除了直接跳到格的顶部的那一个之外, 很难想象还有什么别的加宽算子.")
   (P "既然把递归结构视为问题的根源, 一个合理的做法就是给递归增加一层间接" -- "迫使递归结构经过显式分配的地址. "
      "这样一来, 我们就把程序的数据结构和控制流中的递归, 与状态空间中的递归结构脱开了.")
   (P "接下来我们把注意力转向CESK机 " (Cites 10 13) ", 因为CESK机消除了CEK机中的一种结构里的递归: 环境. "
      "在随后的一节 (" (Ref "cesk-star") ") 中, 我们将发展一台带有指针求精的CESK机 ("
      :CESK* "), 它消除了递归结构的另一个来源: 延续. 到那时, 机器通过单一的近似点就能进行结构性抽象: 存储.")
   (H3. "CESK机" #:id "cesk")
   (P "CESK机的状态扩展了CEK机的状态, 加入了一个" (Em "存储") ", 它为变量绑定提供了一层间接. "
      "存储是从" (Em "地址") "到" (Em "可存储值")
      "的有限映射, 而环境改为把变量映射到地址. 当机器查找一个变量的值时, "
      "现在的做法是先用环境查找变量的地址, 再用这个地址查找值. "
      "要把一个变量绑定到一个值, 就在存储中分配一个新的位置并把它映射到这个值; "
      "环境被扩展, 把变量映射到这个地址.")
   ((Figure #:id "fig-2")
    "CESK机."
    (MB (Machine
         (Head $CESK)
         (list (Tup $x $rho $sigma $kappa)
               (: (Tup $v $rho^ $sigma $kappa)
                  (Where (&= (app $sigma (app $rho $x)) (Pr $v $rho^)))))
         (list (Tup $e0e1 $rho $sigma $kappa)
               (Tup $e_0 $rho $sigma (Ar $e_1 $rho $kappa)))
         (list (Tup $v $rho $sigma (Ar $e $rho^ $kappa))
               (Tup $e $rho^ $sigma (Fn $v $rho $kappa)))
         (list (Tup $v $rho $sigma (Fn $lam $rho^ $kappa))
               (R (Tup $e (Ext $rho^ $x $a) (Ext $sigma $a (Pr $v $rho)) $kappa)
                  (Txt "其中&nbsp;" (&notin $a (app $dom $sigma))))))))
   (P "CESK机的状态空间定义如下:"
      (MB (Tab "right center left left"
               (list (In $varsigma Σ) $= (&c* $Exp $Env $Store $Kont) $)
               (list (In $rho $Env) $= (&->fin $Var $Addr) $)
               (list (In $sigma $Store) $= (&->fin $Addr $Storable) $)
               (list (In $s $Storable) $= (&c* $Val $Env) $)
               (list (In (&cm $a $b $c) $Addr) $ $ (Txt "一个无穷集合."))))
      "状态在约束变量和地址的一致重命名之下视为相同. CESK机的转移函数定义在"
      (Ref "fig-2") "中 (我们遵循教科书中对CESK机的处理 " (Cites '(11 "第166页")) ").")
   (P "闭表达式的初始状态由" $inj "函数给出, 它把表达式与空的环境, 存储和延续组合在一起:"
      (MB (&= (app (_ $inj $CESK) $e) (Tup $e $empty $empty $mt)) "."))
   (P (_ $eval $CESK) "求值函数按照" (Ref "cek") "中给出的CEK求值的模板来定义:"
      (MB (&= (app (_ $eval $CESK) $e) (setI $varsigma (&steps $CESK (app $inj $e) $varsigma))) "."))
   (P "注意, 对于任何闭表达式, CEK机和CESK机都步调一致地运行: "
      "每台机器按相应的规则进行转移, 当且仅当另一台机器进行转移.")
   ((Lemma #:id "lem-1")
    (B "[Felleisen, " (Cites 10) "]") " "
    (&simeq (app (_ $eval $CESK) $e) (app (_ $eval $CEK) $e)) ".")
   (P (B "抽象解释的第二次尝试: ")
      "有了CESK机, 之前尝试的朴素抽象解释的问题就解决了一半: 环境和闭包不再是相互递归的. "
      "不幸的是, 延续仍然具有递归结构. 我们可以粗糙地把一个延续抽象为一个帧的集合, "
      "丢掉所有的顺序信息, 但这会导致一个缺乏推理返回流的能力的静态分析: "
      "每一个调用都会看起来返回到所有其他调用. 更好的解决方案是像对待环境那样重构延续, "
      "让递归结构改道经过存储. 在下一节中, 我们探讨一台对延续进行了指针求精的CESK机.")
   (H3. :CESK* "机" #:id "cesk-star")
   (P "为了解开与延续相关的递归结构, 我们转向在存储中分配的延续. 机器的" $Kont
      "分量被替换为一个指向在存储中分配的延续的" (Em "指针")
      ". 我们把得到的机器称为" :CESK* " (控制, 环境, 存储, 延续指针) 机. "
      "注意存储现在映射到可指称值" (Em "以及") "延续:"
      (MB (Tab "right center left"
               (list (In $varsigma Σ) $= (&c* $Exp $Env $Store $Addr))
               (list (In $s $Storable) $= (&+ (&c* $Val $Env) $Kont))
               (list (In $kappa $Kont) $::= (&\| $mt (Ar $e $rho $a) (Fn $v $rho $a))))))
   (P "修改后的机器定义在" (Ref "fig-3") "中, 初始机器状态定义为:"
      (MB (&= (app (_ $inj $CESK*) $e) (Tup $e $empty (bra0 (&\|-> $a_0 $mt)) $a_0)) "."))
   ((Figure #:id "fig-3")
    :CESK* "机."
    (MB (Machine
         (Head $CESK* (&= $kappa (app $sigma $a)) ",&nbsp;" (&notin $b (app $dom $sigma)))
         (list (Tup $x $rho $sigma $a)
               (: (Tup $v $rho^ $sigma $a) (Where (&= (Pr $v $rho^) (app $sigma (app $rho $x))))))
         (list (Tup $e0e1 $rho $sigma $a)
               (Tup $e_0 $rho (Ext $sigma $b (Ar $e_1 $rho $a)) $b))
         (list (L (Tup $v $rho $sigma $a)
                  (If (&= $kappa (Ar $e $rho^ $c)))
                  (If (&= $kappa (Fn $lam $rho^ $c))))
               (R $
                  (Tup $e $rho^ (Ext $sigma $b (Fn $v $rho $c)) $b)
                  (Tup $e (Ext $rho^ $x $b) (Ext $sigma $b (Pr $v $rho)) $c))))))
   (P "求值函数 (这里没有给出) 的定义与CEK机 (" (Ref "cek") ") 和CESK机 (" (Ref "cesk")
      ") 的求值函数如出一辙. 与CESK机一样, 很容易把" :CESK*
      "机与它的前身联系起来; 从相应的初始格局出发, 这两台机器步调一致地运行:")
   ((Lemma #:id "lem-2")
    (&simeq (app (_ $eval $CESK*) $e) (app (_ $eval $CESK) $e)) ".")
   (P (B "地址, 抽象与分配: ")
      "如" (Ref "fig-3") "所定义的" :CESK*
      "机在存储中分配位置时非确定性地选择地址, 但由于机器在地址的一致重命名之下视为相同, 转移系统仍然是确定性的.")
   (P "稍微提前一点说, 限定这台机器的状态空间的一个简单方法是限定地址的集合. "
      "{原注: 有限个地址导致有限个环境, 进而导致有限个闭包和延续, 这又导致有限个存储, 最终导致有限个状态.} "
      "但一旦存储是有限的, 位置就可能需要被重用, 而当多个值要驻留在同一个位置时, "
      "存储就必须通过把这些值" (Em "并") "起来以可靠地近似这一情况.")
   (P "在我们的具体机器中, 一个分配策略唯一要紧的是它挑选一个未使用的地址. 然而在被抽象的机器中, 策略"
      (Em "可能不得不重用先前分配过的地址")
      ". 因此, 抽象分配策略对于分析的设计至关重要" -- "它指示何时应当分发有限的资源, "
      "并决定何时为了在有界资源内进行计算而有意地丢失信息. 本质上, 分配策略是一个分析的核心 "
      "(与众所周知的分析相对应的分配策略在" (Ref "kcfa") "中给出.)")
   (P "因此, 具体分配在机器中值得多一点关注. 程序分析中的一个老想法是, "
      "动态分配的存储可以由分配时的计算状态来表示 " (Cites 18 '(22 "第1.2.2节"))
      ". 也就是说, 分配策略可以基于机器历史的一个 (表示). 这些表示常被称为" (Em "时间戳") ".")
   (P "由Shivers " (Cites 29) " 推广开来的时间戳的一个常见选择, 是把计算的历史表示为" (Em "轮廓")
      ", 即编码调用上下文的有限串. 我们给出一台使用一般的时间戳方法的具体机器, 它以"
      $tick "和" $alloc "函数的选择为参数. 然后我们实例化" $tick "和" $alloc
      ", 得到一台使用轮廓方法计算" $k "-CFA式分析的抽象机.")
   (H3. "带时间戳的" :CESK* "机" #:id "time-stamped")
   (P "带时间戳的" :CESK* "机的机器状态包含一个" (Em "时间") "分量, 它被有意地留作未指定:"
      (MB (Tab "right center left"
               (list (In (&cm $t $u) $Time) $ $)
               (list (In $varsigma Σ) $= (&c* $Exp $Env $Store $Addr $Time))))
      "这台机器以如下函数为参数:"
      (MB ((&split 8) (&: $tick (&-> Σ $Time)) (&: $alloc (&-> Σ $Addr))) "."))
   ((Figure #:id "fig-4")
    "带时间戳的" :CESK* "机."
    (MB (Machine
         (Head $CESK*t (&= $kappa (app $sigma $a)) ",&nbsp;"
               (&= $b (app $alloc $varsigma)) ",&nbsp;" (&= $u (app $tick $varsigma)))
         (list (Tup $x $rho $sigma $a $t)
               (: (Tup $v $rho^ $sigma $a $u) (Where (&= (Pr $v $rho^) (app $sigma (app $rho $x))))))
         (list (Tup $e0e1 $rho $sigma $a $t)
               (Tup $e_0 $rho (Ext $sigma $b (Ar $e_1 $rho $a)) $b $u))
         (list (L (Tup $v $rho $sigma $a $t)
                  (If (&= $kappa (Ar $e $rho^ $c)))
                  (If (&= $kappa (Fn $lam $rho^ $c))))
               (R $
                  (Tup $e $rho^ (Ext $sigma $b (Fn $v $rho $c)) $b $u)
                  (Tup $e (Ext $rho^ $x $b) (Ext $sigma $b (Pr $v $rho)) $c $u))))))
   (P "{译注: 原文" (Ref "fig-4") "的第三条规则写作" (&= $kappa (Ar $e $rho $c)) "和"
      (Tup $e $rho (Ext $sigma $b (Fn $v $rho $c)) $b $u)
      ", 把延续中保存的环境与当前环境混为一谈, 应为笔误; 这里按" (Ref "fig-3") "和"
      (Ref "fig-5") "改为" $rho^ ".}")
   (P $tick "函数返回下一个时间; " $alloc "函数为一个绑定或延续分配一个新的地址. 我们要求"
      $tick "和" $alloc "满足: 对于所有的" $t "和" $varsigma ", "
      (&sqsub $t (app $tick $varsigma)) "且" (&notin (app $alloc $varsigma) $sigma) ", 其中"
      (&= $varsigma (Tup $wild $wild $sigma $wild $wild)) ".")
   (P "带时间戳的" :CESK* "机定义在" (Ref "fig-4") "中. 注意, 这个定义右边出现的" $varsigma
      "隐式地绑定到左边出现的状态. 初始机器状态定义为:"
      (MB (&= (app (_ $inj $CESK*t) $e) (Tup $e $empty (bra0 (&\|-> $a_0 $mt)) $a_0 $t_0)) "."))
   (P "满足要求的参数定义是:"
      (MB (Tab "center"
               (list (&= $Time $Addr $ZZ))
               (list ((&split 8)
                      (&= $a_0 $t_0 $0)
                      (&= (ap $tick (Tup $wild $wild $wild $wild $t)) (&+ $t $1))
                      (&= (ap $alloc (Tup $wild $wild $wild $wild $t)) $t))))))
   (P "在这些定义下, 带时间戳的" :CESK* "机与" :CESK*
      "机步调一致地运行, 因而也与CESK机和CEK机步调一致地运行.")
   ((Lemma #:id "lem-3")
    (&simeq (app (_ $eval $CESK*t) $e) (app (_ $eval $CESK*) $e)) ".")
   (P "带时间戳的" :CESK* "机构成了下一节中我们的被抽象的机器的基础.")
   (H3. "抽象的带时间戳的" :CESK* "机" #:id "abstract-time-stamped")
   (P "如前所述, 有了带时间戳的" :CESK*
      "机, 我们现在就有了一台可以经由单一的近似点进行直接抽象解释的机器: 存储. "
      "我们的目标是一台与带时间戳的" :CESK*
      "机相似, 但在有限状态空间上运行的机器, 并且它可以是非确定性的. "
      "一旦状态空间是有限的, 转移关系的传递闭包就变得可计算, 而这个传递闭包就构成了一个静态分析. "
      "埋藏在传递闭包中的某条路径里的, 是一个与程序的具体执行相对应的 (可能无穷的) 遍历.")
   (P "带时间戳的" :CESK* "机的抽象变体来自于限定存储的地址空间以及可用的时间的数目. "
      "通过限定这些集合, 状态空间就变成有限的, "
      "{原注: 像" $Exp "这样的句法集合是无穷的, 但对于任何给定的程序都是有限的.} "
      "但为了可靠性, 存储中的一个条目可能被迫同时持有多个值:"
      (MB (&= (In $sigma:hat $Store:hat) (&->fin $Addr (app $P:script $Storable))) "."))
   (P "因此, 存储现在把一个地址映射到可存储值的一个" (Em "集合")
      ", 而不是单个值. 这些值的集合建模了分析中的近似. 如果存储中的一个位置被重用, "
      "新的值就与当前的值集合并起来. 当一个位置被解引用时, 分析必须把集合中的任何一个值都考虑为解引用的结果.")
   ((Figure #:id "fig-5")
    "抽象的带时间戳的" :CESK* "机."
    (MB (Machine
         (HeadA (Hat $CESK*t) $abs-head-std)
         (list (Tup $x $rho $sigma:hat $a $t)
               (: (Tup $v $rho^ $sigma:hat $a $u) (Where (&in (Pr $v $rho^) (app $sigma:hat (app $rho $x))))))
         (list (Tup $e0e1 $rho $sigma:hat $a $t)
               (Tup $e_0 $rho (Join $sigma:hat (B= $b (Ar $e_1 $rho $a))) $b $u))
         (list (L (Tup $v $rho $sigma:hat $a $t)
                  (If (&= $kappa (Ar $e $rho^ $c)))
                  (If (&= $kappa (Fn $lam $rho^ $c))))
               (R $
                  (Tup $e $rho^ (Join $sigma:hat (B= $b (Fn $v $rho $c))) $b $u)
                  (Tup $e (Ext $rho^ $x $b) (Join $sigma:hat (B= $b (Pr $v $rho))) $c $u))))))
   (P "抽象的带时间戳的" :CESK* "机定义在" (Ref "fig-5")
      "中. 与具体机器相比, (非确定性的) 抽象转移关系变化很小. "
      "我们只需修改它, 以考虑多个可存储值 (其中包括延续) 可能一起驻留在存储中的可能性, "
      "我们的处理办法是让机器从给定存储位置的集合中非确定性地选择一个特定的值.")
   (P "这个分析以参数化具体版本的那些函数的抽象变体为参数:"
      (MB ((&split 8)
           (&: $tick:hat (&-> (&c* Σ:hat $Kont) $Time))
           (&: $alloc:hat (&-> (&c* Σ:hat $Kont) $Addr))) "."))
   (P "在具体机器中, 这些参数决定了分配和栈的行为. 在抽象机器中, 它们是精度的仲裁者: "
      "它们决定一个地址何时被重新分配, 分配多少个地址, 以及哪些值必须共享地址.")
   (P "回想在具体语义中, 这些函数消耗的是状态" -- "而不是像这里这样消耗状态和延续. "
      "这是因为在具体机器中, 单靠一个状态就足够了, 因为状态决定了延续. "
      "但在抽象机器中, 状态中的一个延续指针可能指称许多个延续; 而转移关系是相对于其中某个特定的选择来定义的. "
      "因此我们把状态与延续配成对, 以编码这一选择.")
   (P (Em "抽象") "语义计算可达状态的集合:"
      (MB (&= (app (_ $aval (Hat $CESK*t)) $e)
              (setI $vs:hat (&steps (Hat $CESK*t)
                                    (Tup $e $empty (bra0 (&\|-> $a_0 $mt)) $a_0 $t_0)
                                    $vs:hat))) "."))
   (H3. "可靠性与可计算性" #:id "soundness")
   (P "抽象状态空间的有限性保证了可判定性.")
   ((Theorem #:id "thm-1")
    (B "[抽象" :CESK* "机的可判定性]") " "
    (&in $vs:hat (app (_ $aval (Hat $CESK*t)) $e)) "是可判定的.")
   ((proof)
    "在地址有限的假定下, 机器的状态空间是非递归的, 并且叶子处都是有限集合. "
    "因此可达性是可判定的, 因为抽象状态空间是有限的.")
   (P "我们努力让抽象机逐步演化, 使得它在可靠地模拟原来的CEK机时的保真性既直觉又显然. "
      "但为了形式地确立抽象的带时间戳的" :CESK*
      "机的可靠性, 我们使用一个抽象函数, 定义在" (Ref "fig-6")
      "中, 它从具体的带时间戳的机器的状态空间映射到被抽象的状态空间.")
   (P "时间和地址上的抽象映射被定义成使得参数" $alloc:hat "和" $tick:hat "分别是参数"
      $alloc "和" $tick "的可靠模拟. 我们还把抽象状态空间上的偏序" (@ $sqsube)
      "定义为自然的逐点, 逐元素, 按分量以及逐成员的提升, 其中集合" $Exp "和" $Addr
      "上的偏序是平坦的. 然后, 我们就可以证明抽象机器的转移关系模拟了具体机器的转移关系.")
   ((Figure #:id "fig-6")
    "抽象映射" (&: $alpha (&-> (_ Σ $CESK*t) (_ Σ:hat (Hat $CESK*t)))) "."
    (MB (Tab "right center left left"
             (list (app $alpha (Tup $e $rho $sigma $a $t)) $=
                   (Pr $e (app $alpha $rho) (app $alpha $sigma) (app $alpha $a) (app $alpha $t))
                   (Txt "[状态]"))
             (list (app $alpha $rho) $= (: $lambda $x $. (app $alpha (app $rho $x))) (Txt "[环境]"))
             (list (app $alpha $sigma) $=
                   (: $lambda (Hat $a) $.
                      (BigJoin (&= (app $alpha $a) (Hat $a))
                               (setE (app $alpha (app $sigma $a)))))
                   (Txt "[存储]"))
             (list (app $alpha (Pr $lam $rho)) $= (Pr $lam (app $alpha $rho)) (Txt "[闭包]"))
             (list (app $alpha $mt) $= $mt (Txt "[延续]"))
             (list (app $alpha (Ar $e $rho $a)) $= (Ar $e (app $alpha $rho) (app $alpha $a)) $)
             (list (app $alpha (Fn $v $rho $a)) $= (Fn $v (app $alpha $rho) (app $alpha $a)) $))))
   ((Theorem #:id "thm-2")
    (B "[抽象" :CESK* "机的可靠性]") " "
    "若" (&step $CEK $varsigma $varsigma^) "且" (&sqsube (app $alpha $varsigma) $vs:hat)
    ", 则存在一个抽象状态" $vs:hat^ ", 使得" (&step (Hat $CESK*t) $vs:hat $vs:hat^) "且"
    (&sqsube (app $alpha $varsigma^) $vs:hat^) ".")
   ((proof)
    "由" (Ref "lem-1") ", " (Ref "lem-2") "和" (Ref "lem-3") ", 只需证明相对于"
    (Step $CESK*t) "的可靠性. 假设" (&step $CESK*t $varsigma $varsigma^) "且"
    (&sqsube (app $alpha $varsigma) $vs:hat) ". 由于" $varsigma "进行了转移, "
    (@ (Step $CESK*t)) "的定义中恰好有一条规则适用. 我们按这些规则分情况讨论. "
    "第二种情况的规则是确定性的, 通过计算即可得证. 对于其余 (非确定性的) 情况, "
    "我们必须证明存在一个使模拟得以保持的抽象状态. 考察这些情况的规则, 我们看到三者都取决于"
    $vs:hat "中的抽象存储可靠地近似" $varsigma "中的具体存储, 而这由假设"
    (&sqsube (app $alpha $varsigma) $vs:hat) "得出.")
   (H3. "一台类似于" $k "-CFA的抽象" :CESK* "机" #:id "kcfa")
   (P "在本节中, 我们实例化带时间戳的" :CESK*
      "机, 得到一台基于轮廓的机器; 这一实例化构成了一个上下文敏感的抽象解释器的基础, 它具有类似于"
      $k "-CFA " (Cites 29) " 中的那种多变性. 为了准备抽象, 我们用带标签的调用串来实例化带时间戳的机器.")
   (P "在时间中, 我们使用轮廓 (" $Contour "), 它们是描述当前上下文的调用点标签的有限串:"
      (MB (&::= (In $delta $Contour) (&\| $epsilon (: $ell $delta))) "."))
   (P "带标签的CESK机的转移关系必须适当地实例化参数" $tick "和" $alloc ", 以便在函数调用时扩充时间戳.")
   (P "接下来, 我们换用抽象存储, 并通过把调用串轮廓截断到长度至多为" $k
      " (对于" $k "-CFA) 来限定地址空间:"
      (MB (: (In $delta $Contour:hat_k) (Txt "&nbsp;当且仅当&nbsp;")
             (In $delta $Contour) (Txt "&nbsp;且&nbsp;") (&<= (Card $delta) $k)) "."))
   (P "把这些改变组合起来, 我们就得到了" (Ref "fig-7") "中给出的具体机器和抽象机器的实例化, 其中值"
      (Floor $delta $k) "是轮廓" $delta "最左边的" $k "个标签.")
   ((Figure #:id "fig-7")
    $k "-CFA机的实例化."
    (MB (Tab "right center left"
             (list $Time $= (&c* (@ (&+ $Lab $bul)) $Contour))
             (list $Addr $= (&c* (@ (&+ $Lab $Var)) $Contour))
             (list $t_0 $= (Pr $bul $epsilon))
             (list (ap $tick (Tup $x $wild $wild $wild $t)) $= $t)
             (list (ap $tick (Tup (^ $e0e1 $ell) $wild $wild $wild (Pr $wild $delta))) $= (Pr $ell $delta))
             (list (ap $tick (Tup $v $wild $sigma $a (Pr $ell $delta))) $=
                   (Choice0 ((: (Pr $ell $delta) ",") (Txt "若&nbsp;" (&= (app $sigma $a) (Ar $wild $wild $wild))))
                            ((: (Pr $bul (: $ell $delta)) ",") (Txt "若&nbsp;" (&= (app $sigma $a) (Fn $wild $wild $wild))))))
             (list (app $alloc (Tup (Sx (^ $e_0 $ell) $e_1) $wild $wild $wild (Pr $wild $delta))) $= (Pr $ell $delta))
             (list (app $alloc (Tup $v $wild $sigma $a (Pr $wild $delta))) $=
                   (: (Pr $ell $delta) (Side "若&nbsp;" (&= (app $sigma $a) (Ar (^ $e $ell) $wild $wild)))))
             (list (app $alloc (Tup $v $wild $sigma $a (Pr $wild $delta))) $=
                   (: (Pr $x $delta) (Side "若&nbsp;" (&= (app $sigma $a) (Fn $lam $wild $wild)))))
             (list (appl $tick:hat (Tup $x $wild $wild $wild $t) $kappa) $= $t)
             (list (appl $tick:hat (Tup (^ $e0e1 $ell) $wild $wild $wild (Pr $wild $delta)) $kappa) $= (Pr $ell $delta))
             (list (appl $tick:hat (Tup $v $wild $sigma:hat $a (Pr $ell $delta)) $kappa) $=
                   (Choice0 ((: (Pr $ell $delta) ",") (Txt "若&nbsp;" (&= $kappa (Ar $wild $wild $wild))))
                            ((: (Pr $bul (Floor (: $ell $delta) $k)) ",") (Txt "若&nbsp;" (&= $kappa (Fn $wild $wild $wild))))))
             (list (appl $alloc:hat (Tup (Sx (^ $e_0 $ell) $e_1) $wild $wild $wild (Pr $wild $delta)) $kappa) $= (Pr $ell $delta))
             (list (appl $alloc:hat (Tup $v $wild $sigma:hat $a (Pr $wild $delta)) $kappa) $=
                   (: (Pr $ell $delta) (Side "若&nbsp;" (&= $kappa (Ar (^ $e $ell) $wild $wild)))))
             (list (appl $alloc:hat (Tup $v $wild $sigma:hat $a (Pr $wild $delta)) $kappa) $=
                   (: (Pr $x $delta) (Side "若&nbsp;" (&= $kappa (Fn $lam $wild $wild))))))))
   (P (B "与" $k "-CFA的比较: ")
      "我们说" (Q $k "-CFA式的") "而不是" (Q $k "-CFA")
      ", 是因为刚才描述的机器与" $k "-CFA之间有一些区别:"
      (Ol (Li $k "-CFA关注的是" (Q "什么流向哪里") "; 而我们的机器所产生的抽象转移图中状态之间的顺序, 给出的是"
              (Q "什么流向哪里" (Em "以及何时")) ".")
          (Li $k "-CFA的标准表述隐式地把存储的一个全局近似内联进算法之中 " (Cites 29)
              "; 我们的则为每个状态使用一个存储, 以复杂度为代价提高精度. 用我们的框架的话来说, 经典的"
              $k "-CFA所上升经过的格是"
              (&c* (app $P:script (&c* $Exp $Env $Addr)) $Store:hat)
              ", 而我们的分析上升经过的格是"
              (app $P:script (&c* $Exp $Env $Store:hat $Addr))
              ". 我们可以显式地内联存储以达到同样的复杂度, 如" (Ref "sec-widening") "所示.")
          (Li "在函数调用时, " $k "-CFA把实参值与来自同一上下文的那些实参先前的实例合并在一起; "
              "我们对抽象机的" (Q "极简主义")
              "演化采取了一种精度更高的方法: 它为每个实参值分叉出一台机器, 而不是立即把它们合并.")
          (Li $k "-CFA并不恢复关于栈结构的显式信息; 我们的机器则对每个机器状态都包含了栈的一个显式模型.")))
   (H2. "用Krivine机分析按需求值" #:id "sec-lazy")
   (P "尽管上一章中的抽象机比传统的CFA有优势, 但当我们所采取的方法 (在存储中分配的延续) "
      "被应用于另一个场景时, 会产生更新颖的结果: Krivine机的一个惰性变体. 也就是说, "
      "我们可以构造一个既分析又利用惰性的抽象解释器. 具体来说, 我们给出由Ager, Danvy和Midtgaard "
      (Cites 1) " 推导出的一个惰性的, 真正尾递归的Krivine机 " (Cites 19 20)
      " 变体的抽象对应物. 从Ager等人的机器到抽象解释器的推导遵循与" (Ref "sec-cek")
      "相同的提纲: 我们通过在存储中分配延续来进行指针求精, 并通过限定存储来实施近似.")
   (P "这里考虑的Krivine机的按需变体使用了一种常见的实现技术: 在存储中分配thunk和已强制的值. "
      "当求值一个应用时, 会创建一个thunk, 它在被强制时将计算实参的值. "
      "当求值一个变量出现时, 如果它被绑定到一个thunk, 这个thunk就被强制 (求值), "
      "并且存储被更新为其结果. 否则, 如果求值的变量出现被绑定到一个已强制的值, 就返回这个值.")
   (P "可存储值包括延迟计算 (thunk) " (Dk $e $rho) ", 以及已计算的值" (Ck $v $rho)
      ", 后者不过是带标记的闭包. 有两个延续构造子: " (C1 $a $kappa)
      "由一个其绑定尚未被强制为值的变量出现引入. 地址" $a
      "是这个延续被调用时我们想要写入给定值的位置. 另一个: " (C2 $a $kappa)
      "由一个应用表达式引入, 它把算子表达式强制为一个值. 地址" $a "是实参的地址.")
   ((Figure #:id "fig-8")
    "LK机."
    (MB (Machine
         (Head $LK)
         (list (L (Tup $x $rho $sigma $kappa)
                  (If (&= (app $sigma (app $rho $x)) (Dk $e $rho^)))
                  (If (&= (app $sigma (app $rho $x)) (Ck $v $rho^))))
               (R $
                  (Tup $e $rho^ $sigma (C1 (app $rho $x) $kappa))
                  (Tup $v $rho^ $sigma $kappa)))
         (list (Tup $e0e1 $rho $sigma $kappa)
               (R (Tup $e_0 $rho (Ext $sigma $a (Dk $e_1 $rho)) (C2 $a $kappa))
                  (Txt "其中&nbsp;" (&notin $a (app $dom $sigma)))))
         (list (Tup $v $rho $sigma (C1 $a $kappa))
               (Tup $v $rho (Ext $sigma $a (Ck $v $rho)) $kappa))
         (list (Tup $lam $rho $sigma (C2 $a $kappa))
               (Tup $e (Ext $rho $x $a) $sigma $kappa)))))
   (P "具体状态空间定义如下, 转移关系定义在" (Ref "fig-8") "中:"
      (MB (Tab "right center left"
               (list (In $varsigma Σ) $= (&c* $Exp $Env $Store $Kont))
               (list (In $s $Storable) $::= (&\| (Dk $e $rho) (Ck $v $rho)))
               (list (In $kappa $Kont) $::= (&\| $mt (C1 $a $kappa) (C2 $a $kappa))))))
   (P "当控制分量是一个变量时, 机器查找它所存储的值, 这个值要么是已计算的, 要么是延迟的. "
      "如果是延迟的, 就压入一个" $c1 "延续, 并把被冻结的表达式置于控制中. "
      "如果是已计算的, 就直接返回这个值. 当一个值被返回给" $c1
      "延续时, 存储被更新以反映计算出的值. 当一个值被返回给" $c2
      "延续时, 它的函数体被置于控制中, 并且形式参数被绑定到实参的地址.")
   (P "现在我们重构这台机器, 使之使用在存储中分配的延续; 可存储值被扩展为包含延续:"
      (MB (Tab "right center left"
               (list (In $varsigma Σ) $= (&c* $Exp $Env $Store $Addr))
               (list (In $s $Storable) $::= (&\| (Dk $e $rho) (Ck $v $rho) $kappa))
               (list (In $kappa $Kont) $::= (&\| $mt (C1 $a $a) (C2 $a $a))))))
   (P "像" (Ref "cesk-star") "中对CESK机所做的那样, 对LK机进行指针求精以在存储中分配延续是直接的, "
      "并且可以观察到Krivine机的惰性变体与它的指针求精对应物 (这里没有给出) 步调一致地运行:")
   ((Lemma #:id "lem-4")
    (&simeq (app (_ $eval $LK) $e) (app (_ $eval $LK*) $e)) ".")
   ((Figure #:id "fig-9")
    "抽象" :LK* "机."
    (MB (Machine
         (HeadA (Hat $LK*t) $abs-head-std)
         (list (L (Tup $x $rho $sigma:hat $a $t)
                  (If (&ni (app $sigma:hat (app $rho $x)) (Dk $e $rho^))))
               (Tup $e $rho^ (Join $sigma:hat (B= $b (C1 (app $rho $x) $a))) $b $u))
         (list (L (Tup $x $rho $sigma:hat $a $t)
                  (If (&ni (app $sigma:hat (app $rho $x)) (Ck $v $rho^))))
               (Tup $v $rho^ $sigma:hat $a $u))
         (list (Tup $e0e1 $rho $sigma:hat $a $t)
               (R (Tup $e_0 $rho $sigma:hat^ $b $u)
                  (Txt "其中&nbsp;" (&= $c (appl $alloc:hat $vs:hat $kappa)) ",")
                  (&= $sigma:hat^ (Join $sigma:hat (B= $c (Dk $e_1 $rho)) (B= $b (C2 $c $a))))))
         (list (L (Tup $v $rho $sigma:hat $a $t)
                  (If (&= $kappa (C1 $a^ $c))))
               (Tup $v $rho (Join $sigma:hat (B= $a^ (Ck $v $rho))) $c $u))
         (list (L (Tup $lam $rho $sigma:hat $a $t)
                  (If (&= $kappa (C2 $a^ $c))))
               (Tup $e (Ext $rho $x $a^) $sigma:hat $c $u)))))
   (P "{译注: 原文" (Ref "fig-9") "的最后两条规则的右边分别写作"
      (Tup $v $rho^ (Join $sigma:hat (B= $a^ (Ck $v $rho))) $c $u) "和"
      (Tup $e (Ext $rho^ $x $a^) $sigma:hat $c $u) ", 其中的" $rho^
      "没有被绑定, 应为笔误; 这里按" (Ref "fig-8") "改为" $rho ".}")
   (P "像" (Ref "time-stamped") "中那样让时间戳贯穿机器, 并类似于" (Ref "abstract-time-stamped")
      "中给出的定义来定义" $tick:hat "和" $alloc:hat "之后, 经过指针求精的机器直接抽象, 得到"
      (Ref "fig-9") "中的抽象" :LK* "机.")
   (P "这台机器的抽象映射是一个直接的结构性抽象, 与" (Ref "soundness")
      "中给出的类似 (因而从略). 被抽象的机器相对于" :LK* "机是可靠的, 因而相对于原来的LK机也是可靠的.")
   ((Theorem #:id "thm-3")
    (B "[抽象" :LK* "机的可靠性]") " "
    "若" (&step $LK $varsigma $varsigma^) "且" (&sqsube (app $alpha $varsigma) $vs:hat)
    ", 则存在一个抽象状态" $vs:hat^ ", 使得" (&step (Hat $LK*t) $vs:hat $vs:hat^) "且"
    (&sqsube (app $alpha $varsigma^) $vs:hat^) ".")
   (P (B "通过特化来优化机器: ")
      "Ager等人通过特化应用的转移来优化LK机. 当应用的运算对象是一个变量时, 不需要构造延迟计算, 从而"
      (Q "避免构造会造成空间泄漏的thunk链") ". 类似地, 当运算对象是一个" $lambda "抽象时, "
      (Q "我们可以把相应的闭包作为一个已计算的值而不是一个延迟计算存储起来")
      ". 这两项优化都节约了宝贵的抽象资源, 并且都可以毫无困难地加入, 如" (Ref "fig-10") "所示.")
   ((Figure #:id "fig-10")
    "抽象的优化" :LK* "机."
    (MB (Machine
         (HeadA (Hat $LK*) $abs-head-std)
         (list (Tup (Sx $e $x) $rho $sigma:hat $a $t)
               (Tup $e $rho (Join $sigma:hat (B= $b (C2 (app $rho $x) $a))) $b $u))
         (list (Tup (Sx $e $v) $rho $sigma:hat $a $t)
               (R (Tup $e $rho (Join $sigma:hat (B= $b (Ck $v $rho)) (B= $c (C2 $b $a))) $c $u)
                  (Txt "其中&nbsp;" (&= $c (appl $alloc:hat $vs:hat $kappa))))))))
   (P "{译注: 原文" (Ref "fig-10") "的第二条规则的右边以" $e_0
      "开头, 但左边并没有" $e_0 ", 应为笔误; 这里改为" $e ".}")
   (P (B "通过推迟thunk的创建来变化机器: ")
      "Ager等人还对LK机作了另一种变化: 把延迟计算的构造, 从应用作为控制串的时刻, "
      "推迟到算子已被求值并正在被应用的时刻. " $c2
      "延续被修改为持有计算本身的组成部分, 而不是一个延迟计算的地址:"
      (MB (&::= (In $kappa $Kont) (&\| $mt (C1 $a $a) (C2 $e $rho $a))) "."))
   (P "应用和函数的转移被替换为" (Ref "fig-11")
      "中的那些转移. 这样, thunk是在函数被应用时分配的, 而不是在控制串是一个应用时分配的.")
   ((Figure #:id "fig-11")
    "抽象的推迟thunk的" :LK* "机."
    (MB (Machine
         (HeadA (Hat $LK^*) $abs-head-std)
         (list (Tup $e0e1 $rho $sigma:hat $a)
               (Tup $e_0 $rho (Join $sigma:hat (B= $b (C2 $e_1 $rho $a))) $b))
         (list (L (Tup $lam $rho $sigma:hat $a)
                  (If (&= $kappa (C2 $e^ $rho^ $c))))
               (Tup $e (Ext $rho $x $b) (Join $sigma:hat (B= $b (Dk $e^ $rho^))) $c)))))
   (P "正如Ager等人所指出的, 这些变体中的每一个都产生一台抽象机. 从这些机器中的每一台, "
      "我们都能够系统地推导出它们的抽象.")
   (H2. "状态与控制" #:id "sec-state")
   (P "我们已经表明, 在存储中分配的延续使得对CESK机和Krivine机的一个惰性变体进行抽象解释变得直接. "
      "在本章中, 我们想要表明, 在加入条件, 副作用, 异常和延续这样的语言特性之后, "
      "具体与抽象之间的紧密对应依然保持. 我们逐一处理每个特性, 并给出处理它所需的额外机制. "
      "在大多数情况下, 从一台规范的具体机器到这台机器的经过指针求精的抽象的道路非常简单, "
      "以至于我们只给出被抽象的系统. 通过这样做, 我们论证这种面向抽象机的抽象解释方法代表了"
      "一个灵活而可行的构建抽象解释器的框架.")
   (H3. "条件, 变更与控制" #:id "cond")
   (P "为了处理条件, 我们用一个新的句法形式" (Sx $if:tt $e $e $e) "扩展语言, 并引入一个基本值"
      $#f ", 代表假. 条件表达式引入一种新的延续形式: " (IfK $e0^ $e1^ $rho $a)
      ", 它表示求值上下文" (Plug $E (Sx $if:tt $hole $e_0 $e_1)) ", 其中" $rho "闭合" $e0^
      "以表示" $e_0 ", " $rho "闭合" $e1^ "以表示" $e_1 ", 而" $a "是" $E "的表示的地址.")
   ((Figure #:id "fig-12")
    "抽象的扩展" :CESK* "机."
    (MB (Machine
         (HeadA (Hat $CESK*t) $abs-head-std)
         (list (Tup (Sx $if:tt $e_0 $e_1 $e_2) $rho $sigma:hat $a $t)
               (Tup $e_0 $rho (Join $sigma:hat (B= $b (IfK $e_1 $e_2 $rho $a))) $b $u))
         (list (L (Tup $#f $rho $sigma:hat $a $t)
                  (If (&= $kappa (IfK $e_0 $e_1 $rho^ $c))))
               (Tup $e_1 $rho^ $sigma:hat $c $u))
         (list (L (Tup $v $rho $sigma:hat $a $t)
                  (If (&= $kappa (IfK $e_0 $e_1 $rho^ $c)) ",")
                  (Txt "且&nbsp;" (&!= $v $#f)))
               (Tup $e_0 $rho^ $sigma:hat $c $u))
         (list (Tup (Sx $set!:tt $x $e) $rho $sigma:hat $a $t)
               (Tup $e $rho (Join $sigma:hat (B= $b (SetK (app $rho $x) $a))) $b $u))
         (list (L (Tup $v $rho $sigma:hat $a $t)
                  (If (&= $kappa (SetK $a^ $c))))
               (R (Tup $v^ $rho (Join $sigma:hat (B= $a^ $v)) $c $u)
                  (Txt "其中&nbsp;" (&in $v^ (app $sigma:hat $a^)))))
         (list (L (Tup $lam $rho $sigma:hat $a $t)
                  (If (&= $kappa (Fn $callcc $rho^ $c))))
               (R (Tup $e (Ext $rho $x $b) (Join $sigma:hat (B= $b $c)) $c $u)
                  (Txt "其中&nbsp;" (&= $c (appl $alloc:hat $vs:hat $kappa)))))
         (list (L (Tup $c $rho $sigma:hat $a $t)
                  (If (&= $kappa (Fn $callcc $rho^ $a^))))
               (Tup $a $rho $sigma:hat $c $u))
         (list (L (Tup $v $rho $sigma:hat $a $t)
                  (If (&= $kappa (Fn $c $rho^ $a^))))
               (Tup $v $rho $sigma:hat $c $u)))))
   (P "副作用完全适用于我们的方法; 我们引入Scheme的" (Code "set!")
      ", 用" (Sx $set!:tt $x $e) "句法来变更变量. " (Code "set!") "形式求值其子表达式" $e
      ", 并把值赋给变量" $x ". 尽管" (Code "set!")
      "表达式是为了其效应而被求值的, 我们仍遵循Felleisen等人的做法, 规定" (Code "set!")
      "表达式求值为" $x "被变更之前的值 " (Cites '(11 "第166页")) ". 求值上下文"
      (Plug $E (Sx $set!:tt $x $hole)) "由" (SetK $a_0 $a_1) "表示, 其中" $a_0 "是" $x
      "的值的地址, 而" $a_1 "是" $E "的表示的地址.")
   (P "第一级控制的引入方式是添加一个新的基本值" $callcc
      ", 它把延续具体化为一种新的可应用的值. 可指称值被扩展为包含延续的表示. "
      "由于延续是在存储中分配的, 我们选择用地址来表示它们. 当一个地址被应用时, "
      "它表示把一个 (经由" $callcc "具体化的) 延续应用于一个值. "
      "此时的延续被丢弃, 而被应用的地址被安装为延续.")
   (P "所得的文法是:"
      (MB (Tab "right center left"
               (list (In $e $Exp) $::= (&\| $..h (Sx $if:tt $e $e $e) (Sx $set!:tt $x $e)))
               (list (In $kappa $Kont) $::= (&\| $..h (IfK $e $e $rho $a) (SetK $a $a)))
               (list (In $v $Val) $::= (&\| $..h $#f $callcc $a)))))
   (P "我们只给出抽象转移, 它们是对条件, 变更和控制的具体转移进行在存储中分配延续, "
      "加时间戳和抽象的结果. 前三条机器转移处理条件; 这里我们遵循Scheme的传统, "
      "把所有非假的值都视为真. 第四和第五条转移处理变更.")
   (P "其余三条转移处理第一级控制. 在其中第一条中, " $callcc "被应用于一个闭包值" $v ". 于是值" $v
      (Q "以当前延续被调用") ", 即" $v "被应用于一个代表此时的延续的值. 在第二条中, " $callcc
      "被应用于一个延续 (地址). 当这个值被应用于具体化的延续时, 它中止当前的计算, "
      "把自己安装为当前的延续, 并把具体化的延续放进" (Q "洞中") ". 最后, 在第三条中, "
      "一个延续正在被应用; " $c "被丢弃, 而" $v "被插入延续" $b "之中.")
   (P "{译注: 这一段与" (Ref "fig-12") "对不上. 按" (Ref "fig-12")
      "的最后一条规则, 当前延续是" (&= $kappa (Fn $c $rho^ $a^))
      ", 被应用的延续是地址" $c ", 被丢弃的是这次应用自己的延续" $a^ ", 而" $v
      "被插入延续" $c "之中; 正文所说的" $b "在这条规则中并没有出现. 此外, 第一条" $callcc
      "规则中的" $c "已经由" (&= $kappa (Fn $callcc $rho^ $c))
      "绑定, 右边又写了" (Q "其中" (&= $c (appl $alloc:hat $vs:hat $kappa)))
      ", 两者冲突, 而" $x "所绑定的地址" $b "已经由表头的" $b=alloc
      "给出; 第二条规则把" $a "作为具体化的延续传给" $c ", 但" $a
      "指向的是" (Fn $callcc $rho^ $a^) "这一帧, 按正文的意思似乎应为" $a^
      ". 原文的这几处无法确定应当怎样更正, 译文照录.}")
   (P "在所有情况下, 这些转移都是对通常的机器转移进行指针求精, 加时间戳和抽象的结果.")
   (H3. "异常与处理器" #:id "exceptions")
   (P "为了分析异常控制流, 我们给CESK机扩展一个寄存器, 用来存放一个异常处理器的栈. "
      "这建模了一种归约语义, 其中有两种额外的求值上下文:"
      (MB (Tab "right center left"
               (list $E $::= (&\| $hole (Sx $E $e) (Sx $v $E) (Sx $catch $E $v)))
               (list $F $::= (&\| $hole (Sx $F $e) (Sx $v $F)))
               (list $H $::= (&\| $hole (Plug $H (Plug $F (Sx $catch $H $v)))))))
      "以及额外的, 上下文敏感的归约概念:"
      (MB ((&split 8)
           (&-> (Sx $catch (Plug $E (Sx $throw $v)) $v^) (Sx $v^ $v))
           (&-> (Sx $catch $v $v^) $v)) "."))
   (P $H "上下文表示异常处理器的栈, 而" $F "上下文表示一个" (Q "局部")
      "延续, 即 (相对于洞而言的) 计算的其余部分, 直到外围的处理器 (如果有的话) 为止. "
      $E "上下文表示计算的整个其余部分, 包括处理器.")
   (P "语言被扩展了用于抛出和捕获异常的表达式. 引入了一种新的延续来表示处理器的栈. "
      "在栈的每一帧中, 有一个用于处理异常的过程和一个 (不含处理器的) 延续:"
      (MB (Tab "right center left"
               (list (In $e $Exp) $::= (&\| $..h (Sx $throw $v) (Sx $catch $e $lam)))
               (list (In $eta $Handl) $::= (&\| $mt (Hn $v $rho $kappa $eta)))))
      "一个" $eta "延续表示异常处理器上下文的栈, 即" (Hn $v^ $rho $kappa $eta) "表示"
      (Plug $H (Plug $F (Sx $catch $hole $v))) ", 其中" $eta "表示" $H ", " $kappa "表示" $F
      ", 而" $rho "闭合" $v^ "以表示" $v ".")
   (P "这台机器包含CESK机的所有转移, 并为它们扩展了一个" $eta
      "分量; 为简洁起见, 这些转移从略. 额外的转移在" (Ref "fig-13")
      "中给出. 这一表述基于教科书中对异常和处理器的处理 " (Cites '(11 "第135页"))
      ". {原注: 确切地说, Felleisen等人给出的是CHC机, 这是一台基于代换的机器, "
      "它用求值上下文代替延续. 从它推导出CESHK机是一个简单的练习.} 初始格局由下式给出:"
      (MB (&= (app (_ $inj $CESHK) $e) (Tup $e $empty $empty $mt $mt)) "."))
   ((Figure #:id "fig-13")
    "CESHK机."
    (MB (Machine
         (Head $CESHK)
         (list (Tup $v $rho $sigma (Hn $v^ $rho^ $kappa $eta) $mt)
               (Tup $v $rho $sigma $eta $kappa))
         (list (Tup (Sx $throw $v) $rho $sigma (Hn $lam $rho^ $kappa^ $eta) $kappa)
               (R (Tup $e (Ext $rho^ $x $a) (Ext $sigma $a (Pr $v $rho)) $eta $kappa^)
                  (Txt "其中&nbsp;" (&notin $a (app $dom $sigma)))))
         (list (Tup (Sx $catch $e $v) $rho $sigma $eta $kappa)
               (Tup $e $rho $sigma (Hn $v $rho $kappa $eta) $mt)))))
   ((Figure #:id "fig-14")
    :CESHK* "机."
    (MB (Machine
         (Head $CESHK* (&= $eta (app $sigma $h)) ",&nbsp;" (&= $kappa (app $sigma $a)) ",&nbsp;"
               (&notin $b (app $dom $sigma)))
         (list (L (Tup $v $rho $sigma $h $a)
                  (If (&= $eta (Hn $v^ $rho^ $a^ $h^)) ",")
                  (Txt "且&nbsp;" (&= $kappa $mt)))
               (Tup $v $rho $sigma $h^ $a^))
         (list (L (Tup (Sx $throw $v) $rho $sigma $h $a)
                  (If (&= $eta (Hn $lam $rho^ $a^ $h^))))
               (Tup $e (Ext $rho^ $x $b) (Ext $sigma $b (Pr $v $rho)) $h^ $a^))
         (list (Tup (Sx $catch $e $v) $rho $sigma $h $a)
               (Tup $e $rho (Ext $sigma $b (Hn $v $rho $a $h)) $b $a_mt)))))
   (P "在经过指针求精的机器中, 处理器延续的文法变为:"
      (MB (&::= (In $eta $Handl) (&\| $mt (Hn $v $rho $a $h))) ",")
      "其中" $h "用来取遍指向处理器延续的地址. 记号" $a_mt "指这样的" $a
      ": 在具体情形中" (&= (app $sigma $a) $mt) ", 在抽象情形中"
      (&in $mt (app $sigma:hat $a)) ", 其中所指的存储应当可以从上下文中看清. 经过指针求精的机器在"
      (Ref "fig-14") "中给出.")
   ((Figure #:id "fig-15")
    "抽象" :CESHK* "机."
    (MB (Machine
         (HeadA (Hat $CESHK*t)
                (&cm (&in $eta (app $sigma:hat $h)) $kappa=sigma:hat_a
                     (&= $b (appl $alloc:hat $vs:hat $eta $kappa))
                     (&= $u (appl $tick:hat $vs:hat $eta $kappa))))
         (list (L (Tup $v $rho $sigma:hat $h $a $t)
                  (If (&= $eta (Hn $v^ $rho^ $a^ $h^)) ",")
                  (Txt "且&nbsp;" (&= $kappa $mt)))
               (Tup $v $rho $sigma:hat $h^ $a^ $u))
         (list (L (Tup (Sx $throw $v) $rho $sigma:hat $h $a $t)
                  (If (&= $eta (Hn $lam $rho^ $a^ $h^))))
               (Tup $e (Ext $rho^ $x $b) (Join $sigma:hat (B= $b (Pr $v $rho))) $h^ $a^ $u))
         (list (Tup (Sx $catch $e $v) $rho $sigma:hat $h $a $t)
               (Tup $e $rho (Join $sigma:hat (B= $b (Hn $v $rho $a $h))) $b $a_mt $u)))))
   (P "像" (Ref "time-stamped") "中那样让时间戳贯穿机器之后, 机器照常抽象, 得到"
      (Ref "fig-15") "中的机器. 推导中唯一不寻常的一步是要注意到, 有些机器转移依赖于从存储中选择"
      (Em "两个") "延续: 一个处理器和一个局部延续. 类似于" (Ref "abstract-time-stamped") ", 我们扩展"
      $tick:hat "和" $alloc:hat ", 让它们接受两个延续参数来编码这一选择:"
      (MB (Tab "right center left"
               (list $tick:hat $: (&-> (&c* Σ:hat $Handl $Kont) $Time))
               (list $alloc:hat $: (&-> (&c* Σ:hat $Handl $Kont) $Addr)))))
   (H2. "抽象垃圾回收" #:id "sec-gc")
   (P "垃圾回收确定一个存储位置何时变得不可达, 从而可以被重新分配. "
      "这在抽象语义中意义重大, 因为由于地址空间的有限性, 一个地址可能被分配给多个值. "
      "没有垃圾回收的话, 分配给这个共同地址的值必须被并起来, 从而在分析中引入不精确 "
      "(并引发更多的, 也许是虚假的计算). 通过在抽象语义中纳入垃圾回收, "
      "就可能证明该位置是不可达的, 从而安全地" (Em "覆写") "它而不是并入, 这样就不会引入不精确.")
   (P "与本文处理的其余特性一样, 我们可以把抽象垃圾回收纳入我们的静态分析器, "
      "方法是对教科书中关于具体垃圾回收的叙述进行直接的指针求精, 再进行有限存储抽象.")
   (P "具体垃圾回收是用一台计算存储中可达地址的GC机来定义的 " (Cites '(11 "第172页")) ":"
      (MB (: (&step $GC (Tup $GG $BBB $sigma)
                    (Tup (@ (&setminus (&cup $GG (app $LL_sigma (app $sigma $a)))
                                       (@ (&cup $BBB (setE $a)))))
                         (&cup $BBB (setE $a)) $sigma))
             (Txt ",&nbsp;若&nbsp;") (&in $a $GG)) "."))
   (P "这台机器在一个可达但尚未访问的" (Q "灰色") "位置的集合" $GG
      "上迭代. 每次迭代中, 一个元素被移出, 并加入可达且已访问的" (Q "黑色") "位置的集合" $BBB
      ". 任何新近可达且未被访问的位置, 由" (Q "活跃位置") "函数" $LL_sigma
      "确定, 被加入灰色集合. 当没有灰色位置时, 黑色集合就包含了所有可达的位置. 其余的一切都是垃圾.")
   (P "活跃位置函数计算可能在存储中被使用的位置的集合. 它的定义会随着被回收垃圾的具体机器而变化, "
      "而适合于" (Ref "cesk-star") "的" :CESK* "机的定义是"
      (MB (Tab "right center left"
               (list (app $LL_sigma $e) $= $empty)
               (list (app $LL_sigma (Pr $e $rho)) $= (app $LL_sigma (_ (: $rho (Mo "|")) (app $fv $e))))
               (list (app $LL_sigma $rho) $= (app $rng $rho))
               (list (app $LL_sigma $mt) $= $empty)
               (list (app $LL_sigma (Fn $v $rho $a)) $=
                     (&cup (setE $a) (app $LL_sigma (Pr $v $rho)) (app $LL_sigma (app $sigma $a))))
               (list (app $LL_sigma (Ar $e $rho $a)) $=
                     (&cup (setE $a) (app $LL_sigma (Pr $e $rho)) (app $LL_sigma (app $sigma $a)))))))
   (P "我们用" (_ (: $rho (Mo "|")) (app $fv $e)) "表示把" $rho "限制到" $e
      "中的自由变量所构成的定义域上. 在函数" $LL "对自身递归的情形中, 我们假定在其计算中取最小不动点解.")
   (P "机器的指针求精要求给" $LL
      "函数添加一个存储参数, 用来解析指向延续的指针. 这一参数化的一个好的推论是, 我们可以通过给这个参数提供一个抽象存储, "
      "把" $LL "重用于" (Em "抽象垃圾回收") ". 这样做只需把" $LL "扩展到可存储值的集合的情形:"
      (MB (&= (app $LL_sigma $S) (BigUnion (&in $s $S) (app $LL_sigma $s))) "."))
   ((Figure #:id "fig-16")
    :CESK* "机的GC转移."
    (MB (Machine
         (Head $CESK*)
         (list (L (Tup $e $rho $sigma $a)
                  (If (&steps $GC
                              (Tup (&cup (appl $LL_sigma $e $rho) (app $LL_sigma (app $sigma $a)))
                                   (setE $a) $sigma)
                              (Tup $empty $LLL $sigma))))
               (Tup $e $rho (setI (Tup $b (app $sigma $b)) (&in $b $LLL)) $a)))))
   (P :CESK* "机通过一条转移规则纳入垃圾回收, 这条规则把GC机作为子程序来调用, 以便从存储中清除垃圾 ("
      (Ref "fig-16") "). 垃圾回收转移给" :CESK*
      "机引入了非确定性, 因为它适用于任何机器状态, 从而与已有的转移规则相重叠. 这一非确定性被解释为把"
      (Em "何时") "回收垃圾的选择留给机器.")
   (P "抽象" :CESK* "通过" (Em "具体垃圾回收转移") "来纳入垃圾回收, 即我们重用" (Ref "fig-16")
      "中的定义, 只是用一个抽象存储" $sigma:hat
      "代替具体存储. 因此, 很容易验证抽象垃圾回收近似了它的具体对应物.")
   (P :CESK* "机可以在计算中的任何时刻回收垃圾, 因此一个抽象解释必须可靠地近似"
      (Em "何时触发回收的所有可能选择") ", 而抽象" :CESK*
      "机正确地做到了这一点. 这或许是一个有用的" (Em "关于")
      "垃圾回收的分析, 然而它不是一个有用的" (Em "带有")
      "垃圾回收的分析: 为了可靠性, 被抽象的机器必须考虑垃圾从不被回收的情形, "
      "这意味着没有存储被回收以提高精度.")
   (P "不过, 我们可以利用抽象垃圾回收来缩小分析中探索的状态空间, 并改进精度和分析时间. "
      "这 (再一次) 是通过考虑" (Em "具体")
      "机器的性质来达到的, 这些性质会直接抽象过去; 在这里, 我们想要具体机器确定性地回收垃圾. "
      "通过把转移关系定义为一个非GC转移 (" (Ref "fig-3") ") 之后紧接着一个GC转移 ("
      (Ref "fig-16") "), " :CESK* "机的确定性得以恢复. 这台具体机器的状态空间是"
      (Q "无垃圾的") ", 因而被抽象的机器的状态空间是" (Q "无抽象垃圾的") ".")
   (P "在具体语义中, 这一性质的一个好的推论是, 尽管延续是在存储中分配的, "
      "但它们一旦变得不可达就会被释放, 这对应于在未经指针求精的机器中它们被弹出栈的时刻. "
      "因此具体机器真的像栈一样管理延续.")
   (P "类似地, 在抽象语义中, 延续一旦变得不可达就会被释放, 这" (Em "常常")
      "对应于它们会被弹出的时刻. 我们说常常, 是因为由于存储的有限性, 这一对应不可能总是成立. "
      "不过, 这种方法对总能匹配调用和返回的无穷栈分析给出了一个很好的有限近似.")
   (H2. "抽象栈检查" #:id "sec-stack")
   (P "在本章中, 我们为一个带有栈检查的高阶语言的静态分析推导出一个抽象解释器. 遵循"
      (Ref "sec-cek") "和" (Ref "sec-lazy") "的提纲, 我们从Clements和Felleisen的尾递归CM机 "
      (Cites 3) " 出发, 对延续进行指针求精, 然后通过参数化地限定存储来抽象语义.")
   (H3. :lsec "演算与栈检查" #:id "lambda-sec")
   (P "Pottier, Skalka和Smith的" :lsec "演算是高阶栈检查的一个按值调用" $lambda "演算模型 "
      (Cites 26) ". 我们按Clements和Felleisen " (Cites 3) " 给出的形式来介绍这个语言.")
   (P "所有代码都静态地标注了一个给定的权限集合" $R ", 这些权限选自一个固定的集合"
      $P:script ". 一个源代码被静态地标注了某个权限的计算, 可以在一个子计算的动态范围内"
      (Em "启用") "这个权限. 只要这个子计算标注了同样的权限, 并且其间的每一个过程调用同样标注了这一特权, "
      "这个子计算就是有特权的."
      (MB (Tab "right center left"
               (list (In $e $Exp) $::= (&\| $..h $fail (Sx $grant:tt $R $e)))
               (list $ (Mo "|") (&\| (Sx $test $R $e $e) (Sx $frame $R $e))))))
   (P "一个" (Code "fail") "表达式在被求值时发出一个异常信号; 按惯例, 它用来表示栈检查失败. "
      (Sx $frame $R $e) "以主体" $R "的身份求值" $e ", 表示根据" $e "的来源赋予它的权限. "
      (Sx $grant:tt $R $e) "表达式像" $e "一样求值, 但启用的权限扩展了" $R ". "
      (Sx $test $R $e_0 $e_1) "表达式在" $R "被启用时求值为" $e_0 ", 否则求值为" $e_1 ".")
   (P "一个受信任的标注器读入一个程序以及它将在其下运行的权限集合, 在每个" $lambda
      "体的周围插入frame表达式, 并把所有的grant表达式与这个权限集合取交. 我们假定所有程序都已被恰当地标注.")
   (P "栈检查可以用求值上下文和权限上的一个" $OK
      "谓词来理解. 这个谓词判定给定的权限对于处在上下文的洞中的一个子表达式是否被启用. 只要能够从洞出发向外遍历上下文, "
      "并且对于每个权限, 在找到一个拒绝它的frame上下文之前找到一个启用它的grant上下文, " $OK "谓词就成立.")
   ((Figure #:id "fig-17")
    "CM机与" $OK "谓词."
    (MB (Machine
         (Head $CM)
         (list (Tup $fail $rho $sigma $kappa)
               (Tup $fail $rho $sigma (^ $mt $empty)))
         (list (Tup (Sx $frame $R $e) $rho $sigma $kappa)
               (Tup $e $rho $sigma (: $kappa (bra0 (&\|-> (Bar $R) $deny)))))
         (list (Tup (Sx $grant:tt $R $e) $rho $sigma $kappa)
               (Tup $e $rho $sigma (: $kappa (bra0 (&\|-> $R $grant)))))
         (list (Tup (Sx $test $R $e_0 $e_1) $rho $sigma $kappa)
               (Choice0 ((Tup $e_0 $rho $sigma $kappa) (Txt "若&nbsp;" (appl $OK $R $kappa) ","))
                        ((Tup $e_1 $rho $sigma $kappa) (Txt "否则"))))))
    (MB (Tab "right center left"
             (list (appl $OK $empty $kappa) $ $)
             (list (appl $OK $R (^ $mt $m)) $<==> (@ (&= (&cap $R (app (inv $m) $deny)) $empty)))
             (list (: (Tab "left"
                           (list (appl $OK $R (Km "fn" $m $v $rho $kappa)))
                           (list (appl $OK $R (Km "ar" $m $e $rho $kappa))))
                      $rc)
                   $<==>
                   (Tab "left"
                        (list (&conj (@ (&= (&cap $R (app (inv $m) $deny)) $empty)) $))
                        (list (appl $OK (&setminus $R (app (inv $m) $grant)) $kappa)))))))
   (H3. "CM机" #:id "cm")
   (P "Clements和Felleisen的CM (延续标记) 机是一台真正尾递归的扩展CESK机, 用于解释带有栈检查的高阶语言 "
      (Cites 3) ".")
   (P "在CM机中, 延续被标注了" (Em "标记") " " (Cites 4)
      ", 就栈检查的目的而言, 标记是从权限到" (setE $deny $grant) "的有限映射:"
      (MB (&::= $kappa (&\| (^ $mt $m) (Km "ar" $m $e $rho $kappa) (Km "fn" $m $v $rho $kappa))) "."))
   (P "我们用" (: $kappa (bra0 (&\|-> $R $c))) "表示把" $kappa "上的标记更新为"
      (: $m (bra0 (&\|-> $R $c))) ".")
   (P "CM机定义在" (Ref "fig-17") "中 (那些只是把相应的" :CESK*
      "转移直接改编为纳入延续标记的转移被略去了). 它依靠" $OK "谓词来判定" $R
      "中的权限是否被启用. " $OK "谓词进行对上下文 (表示为一个延续) 的遍历, 使用标记来判定哪些权限被授予或被拒绝.")
   (P "程序的语义由从初始机器格局出发的可达状态的集合给出:"
      (MB (&= (app (_ $inj $CM) $e) (Tup $e $empty (bra0 (&\|-> $a_0 (^ $mt $empty))) $a_0)) "."))
   (H3. "抽象" :CM* "机" #:id "abstract-cm")
   (P "在存储中分配延续, 加时间戳, 并限定存储, 就得到了" (Ref "fig-18") "中给出的转移系统. 记号"
      (: (app $sigma:hat $a) (bra0 (&\|-> $R $c))) "用来表示" (bra0 (&\|-> $R $c)) "应当更新"
      (app $sigma:hat $a) "中的" (Em "某个") "延续, 即"
      (MB (&= (: (app $sigma:hat $a) (bra0 (&\|-> $R $c)))
              (Ext $sigma:hat $a (&cup (&setminus (app $sigma:hat $a) (setE $kappa))
                                       (setE (: $kappa (bra0 (&\|-> $R $c))))))) ",")
      "其中" (&in $kappa (app $sigma:hat $a)) ". 值得注意的是, 在抽象转移系统中, 延续标记是被更新的, 而不是被并起来的.")
   (P $OK:hat* "谓词 (" (Ref "fig-18") ") 近似它的具体对应物" $OK
      "的指针求精, 后者可以理解为在存储中追踪一条与遍历延续相对应的路径. "
      "只要在抽象存储中存在一条会满足具体谓词的这样的路径, 抽象谓词就成立: "
      "因此, 在分析" (Sx $test $R $e_0 $e_1) "时, 只有当分析能够证明" $OK:hat*
      "谓词在穿过抽象存储的某条路径上成立时, " $e_0 "才是可达的.")
   (P "定义一个结构性的抽象映射并验证抽象" :CM* "机是其具体对应物的一个可靠近似, 是直接的:")
   ((Theorem #:id "thm-4")
    (B "[抽象" :CM* "机的可靠性]") " "
    "若" (&step $CM $varsigma $varsigma^) "且" (&sqsube (app $alpha $varsigma) $vs:hat)
    ", 则存在一个抽象状态" $vs:hat^ ", 使得" (&step (Hat $CM*t) $vs:hat $vs:hat^) "且"
    (&sqsube (app $alpha $varsigma^) $vs:hat^) ".")
   ((Figure #:id "fig-18")
    "抽象" :CM* "机."
    (MB (Machine
         (HeadA (Hat $CM*))
         (list (Tup $fail $rho $sigma:hat $a)
               (Tup $fail $rho $sigma:hat $a_mt))
         (list (Tup (Sx $frame $R $e) $rho $sigma:hat $a)
               (Tup $e $rho (: (app $sigma:hat $a) (bra0 (&\|-> (Bar $R) $deny))) $a))
         (list (Tup (Sx $grant:tt $R $e) $rho $sigma:hat $a)
               (Tup $e $rho (: (app $sigma:hat $a) (bra0 (&\|-> $R $grant))) $a))
         (list (Tup (Sx $test $R $e_0 $e_1) $rho $sigma:hat $a)
               (Choice0 ((Tup $e_0 $rho $sigma:hat $a) (Txt "若&nbsp;" (appl $OK:hat* $R $sigma:hat $a) ","))
                        ((Tup $e_1 $rho $sigma:hat $a) (Txt "否则"))))))
    (MB (Tab "left center left"
             (list (appl $OK:hat* $empty $sigma:hat $a) $ $)
             (list (appl $OK:hat* $R $sigma:hat $a) $<==> (@ (&= (&cap $R (app (inv $m) $deny)) $empty)))
             (list (If (&ni (app $sigma:hat $a) (^ $mt $m))) $ $)
             (list (appl $OK:hat* $R $sigma:hat $a) $<==> (&conj (@ (&= (&cap $R (app (inv $m) $deny)) $empty)) $))
             (list (L (If (&ni (app $sigma:hat $a) (Km "fn" $m $v $rho $b)))
                      (Txt "或&nbsp;" (&ni (app $sigma:hat $a) (Km "ar" $m $e $rho $b))))
                   $
                   (appl $OK:hat* (&setminus $R (app (inv $m) $grant)) $sigma:hat $b)))))
   (H2. "通过加宽改进复杂度" #:id "sec-widening")
   (P "如果朴素地实现, 计算被抽象的机器的可达状态所需的时间是输入程序大小的指数. "
      "考虑抽象的带时间戳的" :CESK* "机的状态空间的大小:"
      (MB (deriv (Card (&c* $Exp $Env $Store:hat $Addr $Time))
                 (&c* (Card $Exp) (^ (Card $Addr) (Card $Var))
                      (^ (Card $Storable) (Card $Addr)) (Card $Addr) (Card $Time))) "."))
   (P "不作任何进一步的化简, 我们显然就有指数多个抽象状态.")
   (P "为了降低复杂度, 我们可以采用Shivers的单线程存储 " (Cites 29)
      " 这种形式的加宽. 为了使用单线程存储, 我们必须重新考虑抽象求值函数本身. "
      "我们不再把它看作返回可达状态集合的函数, 而是看作返回一个部分状态的集合外加单个全局近似存储的函数, 即"
      (&: $aval (&-> $Exp $System)) ", 其中:"
      (MB (&= $System (&c* (app $P:script (&c* $Exp $Env $Addr $Time)) $Store:hat)) "."))
   (P "我们把它作为一个单调函数" $f "的不动点来计算:"
      (MB (Tab "right center left"
               (list $f $: (&-> $System $System))
               (list (appl $f $C $sigma:hat) $= (: (Pr $C^ $sigma:hat^^) (Txt "&nbsp;其中")))
               (list $Q^ $= (setI (Pr $c^ $sigma:hat^)
                                  (Txt (&in $c $C) "&nbsp;且&nbsp;"
                                       (: (Pr $c $sigma:hat) $\|--> (Pr $c^ $sigma:hat^)))))
               (list (Pr $c_0 $sigma:hat_0) $cong (app $inj $e))
               (list $C^ $= (&cup $C (setI $c^ (&in (Pr $c^ $wild) $Q^)) (setE $c_0)))
               (list $sigma:hat^^ $= (&sqcup $sigma:hat (BigJoin (&in (Pr $wild $sigma:hat^) $Q^) $sigma:hat^)))))
      "从而" (&= (app $aval $e) (app $lfp $f))
      ". 函数" $f "的最大迭代次数乘以每次迭代的代价, 就界定了分析的复杂度.")
   (P (B "单变分析的多项式复杂度: ")
      "计算带有这种加宽的单变分析 (在我们的框架中, 即一个" (Q "类似0CFA的")
      "分析) 的代价是直接的. 在单变分析中, 环境消失了; 单变的系统空间化简为:"
      (MB (Tab "right center left"
               (list $System_0 $= (app $P:script (&c* $Exp $Lab $Lab_bot)))
               (list $ $ (: $c* (pare (&-> (Over (@ (&+ $Var $Lab)) (Txt "地址"))
                                              (&+ (Over (@ (&c* $Exp $Lab)) (: (Bf "fn") (Txt "延续")))
                                                  (Over (@ (&c* $Exp $Lab)) (: (Bf "ar") (Txt "延续")))
                                                  $Lam))))))))
   (P "如果单调地上升, 每次可以添加一个新的部分状态, 或者在全局存储中引入一个新的条目. 因此, 单变迭代的最大次数是:"
      (MB (Tab "left"
               (list (&+ (&c* (Card $Exp) (^ (Card $Lab) $2)) $1))
               (list (: $+ (&c* (Card (&+ $Var $Lab))
                                (@ (&+ (: $2 (Card (&c* $Exp $Lab))) (Card $Lam))))))))
      "这是程序大小的三次方.")
   (H2. "相关工作" #:id "related")
   (P $lambda "演算的抽象机的研究始于Landin的SECD机 " (Cites 21)
      ", 抽象解释的理论始于Cousot夫妇的POPL论文 " (Cites 6 7) ", 而" $lambda
      "演算的静态分析始于Jones对抽象机与抽象解释的结合 " (Cites 17)
      ". 这三者自诞生以来一直是活跃的研究领域, 但直到最近, 众所周知的抽象机才由Midtgaard和Jensen与抽象解释联系起来 "
      (Cites 23 24) ". 我们通过展示一种抽象化抽象机的一般技术来加强这一联系.")
   (P (B "抽象机的抽象解释: ")
      "为了分析高阶语言而近似抽象机状态, 这可以追溯到Jones " (Cites 17)
      ", 他论证了正则树自动机的抽象可以解决环境中的递归结构问题. "
      "我们重新援引了这一智慧, 通过在存储中分配延续来消除延续的递归结构.")
   (P "Midtgaard和Jensen为一个CPS " $lambda "演算语言给出了一个0CFA " (Cites 23)
      ". 这一方法基于Cousot式的演算式抽象解释 " (Cites 5)
      ", 并应用于一个函数式语言. 与本文一样, Midtgaard和Jensen从一台" (Q "现成的")
      "具体语义抽象机 (在这里是Flanagan等人的CE机 " (Cites 14)
      ") 出发, 并采用可达状态模型. 然后他们复合众所周知的Galois连接, 揭示出一个Ayers " (Cites 2)
      " 风格的带可达性的0CFA. "
      "{原注: Ayers通过把Scheme的一个指称式延续语义 (的表示) 变换为一个状态转移系统 (一台抽象机), "
      "推导出一个抽象解释器, 然后他用Galois连接近似了这个系统 " (Cites 2) ".} "
      "CE机不足以解释直接风格的程序, 所以这一分析专门针对延续传递风格的程序. "
      "Midtgaard和Jensen后来的工作进而对一个ANF " $lambda
      "演算的单态CFA给出了类似的演算式抽象解释处理 " (Cites 24) ". 其具体语义基于"
      (_ (Rm "C") $a) "EK机 " (Cites 14)
      " 的可达状态. 抽象语义用机器的控制栈分量的栈顶元素来近似它, 这类似于"
      (Ref "kcfa") "中当" (&= $k $0) "时给出的带标签的机器抽象.")
   (P "尽管我们的方法不像Midtgaard和Jensen的那样是演算式的, 但它延续了他们的传统, "
      "把抽象解释应用于现成的尾递归机器. 我们把这一应用扩展到直接风格的机器, 得到一个类似"
      $k "-CFA的抽象, 它能处理尾调用, 惰性, 状态, 异常, 第一级延续和栈检查. 我们已经在一个考虑了多变性的框架中, 把"
      (Em "返回流分析") "扩展到了完全的直接风格 (不需要ANF或CPS).")
   (P "Harrison为一个带有控制和状态的高阶语言给出了一个抽象解释, 用于自动并行化 " (Cites 15)
      ". Harrison把Scheme程序映射到一个命令式中间语言, 这个中间语言在一台新颖的抽象机上被解释. "
      "这台机器使用了一种过程串方法, 它与" (Ref "kcfa")
      "中给出的方法类似, 都是用过程串来对存储编址. Harrison的第一台机器使用高阶值来表示函数和延续, "
      "他指出: " (Q "对这一语义的直接抽象会导致包含自反domain之上的高阶对象 (函数) 的抽象domain, "
                   "而我们的目的需要对变量所取的值有一个更具体的编译时表示. 因此, "
                   "我们修改语义, 使得对它的抽象产生既有限又非自反的domain.")
      " 由于可指称值的自反性, 直接的抽象是不可能的, 所以他对语义函数 (的表示) 进行了闭包转换. "
      "然后Harrison通过一种他称为" (Em "栈配置")
      "的抽象来限定过程串空间 (从而限定存储), 以此抽象这台机器; 栈配置由一个有限的成员集合表示, "
      "每个成员描述一个无穷的过程串集合.")
   (P "为了证明Harrison的抽象解释器是正确的, 他论证, 解释程序在中间语言中的翻译的那台机器, "
      "对应于按照标准语义" -- "在这里是R" (Sup "3") "RS的指称语义" -- "来解释按原样写出的程序. "
      "另一方面, 我们的方法依靠的是众所周知的机器, 它们与演算, 归约语义以及其他机器之间有着众所周知的关系 "
      (Cites 10 8) ". 这些联系, 再加上我们的具体机器与抽象机器之间的高度相似性, "
      "使得相比之下证明义务极少. 此外, 在我们的方法下, 程序是以直接风格被分析的.")
   (P (B "惰性语言的抽象解释: ")
      "Jones分析过非严格的函数式语言 " (Cites 17 16)
      ", 但那项工作只关注惰性的按名方面, 并没有像这里那样处理记忆化. Sestoft研究了惰性语言的流分析, "
      "并使用抽象机来证明可靠性 " (Cites 27) ". 特别地, Sestoft给出了一个与" (Ref "sec-lazy")
      "中给出的类似的Krivine机的惰性变体, 并证明分析相对于这台机器是可靠的. 同样地, "
      "Sestoft使用Landin的SECD机作为证明全局化优化正确的操作基础. "
      "Sestoft的工作与我们的不同之处在于, 其分析是与抽象机分开发展的, 而我们直接从机器定义推导出抽象解释器. "
      "Fax&eacute;n使用一种基于类型的流分析方法来分析一个带有显式thunk和eval的函数式语言, "
      "这个语言旨在作为一个惰性语言的编译器的中间语言 " (Cites 9)
      ". 与之相反, 我们的方法不对类型规范作任何假设, 并且直接分析源代码.")
   (P (B "现实的语言特性与垃圾回收: ")
      "在存在异常和第一级延续的情况下, 静态分析器通常会大量丢失精度: "
      "遇到这些特性时, 它们会跳到近似格的顶部. 转换到延续传递风格和异常传递风格可以处理这些特性, "
      "而不会迫使在近似格中急剧上升 " (Cites 29) ". 然而, 这种转换的代价是丢失知识" --
      "这两种方法都通过把栈结构脱糖为句法, 遮蔽了关于栈结构的静态知识.")
   (P "Might和Shivers引入了使用抽象垃圾回收来改进流分析的精度和效率的想法 " (Cites 25)
      ". 他们为一个CPS语言发展了一台进行垃圾回收的抽象机, 并证明了它的正确性. "
      "我们把抽象垃圾回收扩展到在CESK机上解释的直接风格语言.")
   (P (B "静态栈检查: ")
      "关于栈检查的静态验证的大多数工作都集中于基于类型的方法. Skalka和Smith给出了一个静态实施栈检查的类型系统 "
      (Cites 30) ". Pottier等人给出了实施栈检查的类型系统, 它们是通过与安全传递风格这一动态概念的静态对应而发展出来的 "
      (Cites 26) ". Skalka等人给出了类型与效应系统, 它们使用线性时序逻辑来表达程序迹的正则性质, "
      "并展示了如何静态地实施基于栈和基于历史的安全机制 " (Cites 31)
      ". 与之相反, 我们的方法不是基于类型的, 并且只关注栈检查, 尽管" (Ref "sec-stack")
      "的方法看来有可能推广到更一般的基于历史的机制.")
   (H2. "结论与展望" #:id "conclusions")
   (P "我们通过推导CEK机, Krivine机的一个惰性变体以及进行栈检查的CM机的新颖的抽象解释, "
      "展示了在存储中分配的延续的效用. 这些抽象解释器是通过直接的指针求精和限定地址空间的结构性抽象得到的, "
      "这使得抽象语义安全且可计算. 我们的技术使得具体的实现技术能够被直接映射为静态分析的技术, "
      "我们通过纳入抽象垃圾回收以及避免抽象空间泄漏的优化展示了这一点, 二者都基于已有的关于具体GC和空间效率的叙述. "
      "此外, 这些抽象解释器恰当地建模了尾调用, 这是因为它们的具体对应物进行了恰当的尾调用优化. "
      "最后, 我们的技术统一地扩展到更丰富的语言特性. 我们通过扩展抽象CESK机来分析条件, "
      "第一级控制, 异常处理和状态, 支持了这一点. 我们推测, 在存储中分配绑定和延续, "
      "就足以对大多数已有的机器进行直接的抽象.")
   (P (B "致谢: ") "我们感谢Matthias Felleisen, Jan Midtgaard和Sam Tobin-Hochstadt的讨论和建议. "
      "我们也感谢匿名审稿人仔细的阅读和有益的批评; 他们的意见改进了这篇论文.")
   (H2 "参考文献")
   (Bib
    (list "Mads S. Ager, Olivier Danvy, and Jan Midtgaard. A functional correspondence between "
          "call-by-need evaluators and lazy abstract machines. Information Processing Letters, "
          "90(5):223&ndash;232, June 2004.")
    (list "Andrew E. Ayers. Abstract analysis and optimization of Scheme. PhD thesis, "
          "Massachusetts Institute of Technology, 1993.")
    (list "John Clements and Matthias Felleisen. A tail-recursive machine with stack inspection. "
          "ACM Trans. Program. Lang. Syst., 26(6):1029&ndash;1052, November 2004.")
    (list "John Clements, Matthew Flatt, and Matthias Felleisen. Modeling an algebraic stepper. "
          "In ESOP &rsquo;01: Proceedings of the 10th European Symposium on Programming Languages "
          "and Systems, pages 320&ndash;334, 2001.")
    (list "Patrick Cousot. The calculational design of a generic abstract interpreter. "
          "In M. Broy and R. Steinbr&uuml;ggen, editors, Calculational System Design. 1999.")
    (list "Patrick Cousot and Radhia Cousot. Abstract interpretation: A unified lattice model for "
          "static analysis of programs by construction or approximation of fixpoints. In Conference "
          "Record of the Fourth ACM Symposium on Principles of Programming Languages, pages "
          "238&ndash;252, 1977.")
    (list "Patrick Cousot and Radhia Cousot. Systematic design of program analysis frameworks. "
          "In POPL &rsquo;79: Proceedings of the 6th ACM SIGACT-SIGPLAN Symposium on Principles "
          "of Programming Languages, pages 269&ndash;282, 1979.")
    (list "Olivier Danvy. An Analytical Approach to Program as Data Objects. DSc thesis, "
          "Department of Computer Science, Aarhus University, October 2006.")
    (list "Karl Fax&eacute;n. Optimizing lazy functional programs using flow inference. "
          "In Static Analysis, pages 136&ndash;153. 1995.")
    (list "Matthias Felleisen. The Calculi of Lambda-v-CS Conversion: A Syntactic Theory of Control "
          "and State in Imperative Higher-Order Programming Languages. PhD thesis, Indiana University, 1987.")
    (list "Matthias Felleisen, Robert B. Findler, and Matthew Flatt. Semantics Engineering with "
          "PLT Redex. August 2009.")
    (list "Matthias Felleisen and Daniel P. Friedman. Control operators, the SECD-machine, and the "
          "lambda-calculus. In 3rd Working Conference on the Formal Description of Programming "
          "Concepts, August 1986.")
    (list "Mattias Felleisen and Daniel P. Friedman. A calculus for assignments in higher-order "
          "languages. In POPL &rsquo;87: Proceedings of the 14th ACM SIGACT-SIGPLAN Symposium on "
          "Principles of Programming Languages, pages 314+, 1987.")
    (list "Cormac Flanagan, Amr Sabry, Bruce F. Duba, and Matthias Felleisen. The essence of "
          "compiling with continuations. In PLDI &rsquo;93: Proceedings of the ACM SIGPLAN 1993 "
          "Conference on Programming Language Design and Implementation, pages 237&ndash;247, June 1993.")
    (list "Williams L. Harrison. The interprocedural analysis and automatic parallelization of "
          "scheme programs. LISP and Symbolic Computation, 2(3):179&ndash;396, October 1989.")
    (list "N. Jones and N. Andersen. Flow analysis of lazy higher-order functional programs. "
          "Theoretical Computer Science, 375(1-3):120&ndash;136, May 2007.")
    (list "Neil D. Jones. Flow analysis of lambda expressions (preliminary version). In Proceedings "
          "of the 8th Colloquium on Automata, Languages and Programming, pages 114&ndash;128, 1981.")
    (list "Neil D. Jones and Steven S. Muchnick. A flexible approach to interprocedural data flow "
          "analysis and programs with recursive data structures. In POPL &rsquo;82: Proceedings of "
          "the 9th ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages, pages "
          "66&ndash;74, 1982.")
    (list "Jean-Louis Krivine. Un interpr&eacute;teur du lambda-calcul. 1985.")
    (list "Jean-Louis Krivine. A call-by-name lambda-calculus machine. Higher-Order and Symbolic "
          "Computation, 20(3):199&ndash;207, September 2007.")
    (list "Peter J. Landin. The mechanical evaluation of expressions. The Computer Journal, "
          "6(4):308&ndash;320, 1964.")
    (list "Jan Midtgaard. Control-flow analysis of functional programs. Technical Report BRICS "
          "RS-07-18, DAIMI, Department of Computer Science, University of Aarhus, December 2007. "
          "To appear in revised form in ACM Computing Surveys.")
    (list "Jan Midtgaard and Thomas Jensen. A calculational approach to control-flow analysis by "
          "abstract interpretation. In Mar&iacute;a Alpuente and Germ&aacute;n Vidal, editors, SAS, "
          "volume 5079 of Lecture Notes in Computer Science, pages 347&ndash;362, 2008.")
    (list "Jan Midtgaard and Thomas P. Jensen. Control-flow analysis of function calls and returns "
          "by abstract interpretation. In ICFP &rsquo;09: Proceedings of the 14th ACM SIGPLAN "
          "International Conference on Functional Programming, pages 287&ndash;298, 2009.")
    (list "Matthew Might and Olin Shivers. Improving flow analyses via " Γ "CFA: Abstract garbage "
          "collection and counting. In ICFP &rsquo;06: Proceedings of the Eleventh ACM SIGPLAN "
          "International Conference on Functional Programming, pages 13&ndash;25, 2006.")
    (list "Fran&ccedil;ois Pottier, Christian Skalka, and Scott Smith. A systematic approach to "
          "static access control. ACM Trans. Program. Lang. Syst., 27(2):344&ndash;382, March 2005.")
    (list "Peter Sestoft. Analysis and efficient implementation of functional programs. PhD thesis, "
          "University of Copenhagen, October 1991.")
    (list "Zhong Shao and Andrew W. Appel. Space-efficient closure representations. In LFP &rsquo;94: "
          "Proceedings of the 1994 ACM Conference on LISP and Functional Programming, pages "
          "150&ndash;161, 1994.")
    (list "Olin G. Shivers. Control-Flow Analysis of Higher-Order Languages. PhD thesis, "
          "Carnegie Mellon University, 1991.")
    (list "Christian Skalka and Scott Smith. Static enforcement of security with types. In ICFP "
          "&rsquo;00: Proceedings of the fifth ACM SIGPLAN International Conference on Functional "
          "Programming, pages 34&ndash;45, September 2000.")
    (list "Christian Skalka, Scott Smith, and David Van Horn. Types and trace effects of higher "
          "order programs. Journal of Functional Programming, 18(02):179&ndash;249, 2008."))
   )))
