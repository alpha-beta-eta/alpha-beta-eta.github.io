#lang racket
(provide jcc_p13)
(require "jcc_defs.rkt")
(define $calF (Mi "&Fscr;"))
(define $calH (Mi "&Hscr;"))
(define $logs<= (Munder $<= (It "logs")))
(define (&logs<= a b) (: a $logs<= b))
(define $SAT (Rm "SAT"))
(define $CLIQUE (Rm "CLIQUE"))
(define $VertexCover (Rm "VertexCover"))
(define $SetCover (Rm "SetCover"))
(define $NonTrivial (Rm "NonTrivial"))
(define $BooleComp (Rm "BooleComp"))
(define $Bterm (Rm "Bterm"))
(define $REGALL (Rm "REGALL"))
(define $REGNOTALL (Rm "REGNOTALL"))
(define $QBT (Rm "QBT"))
(define :Init (Tt "Init"))
(define :Accept (Tt "Accept"))
(define $t:it (It "true"))
(define $f:it (It "false"))
(define $semi (Mo ";" #:attr* '((lspace "0") (rspace "0.25em"))))
(define (Seq . x*) (apply : (add-between x* $semi)))
(define $or:tt (Tt "or"))
(define $bar (Mo "|" #:attr* '((stretchy "false") (lspace "0.25em") (rspace "0.25em"))))
(define $bar0 (Mo "|" #:attr* '((stretchy "false") (lspace "0") (rspace "0"))))
(define (Alt . x*) (apply : (add-between x* $bar)))
(define (Alt0 . x*) (par0 (apply : (add-between x* $bar0))))
(define $sm (Mo "&setminus;"))
(define $hash (Tt "#"))
(define $log (Mi "log"))
(define (&log x) (ap $log x))
(define (Len x) (&abs x))
(define (Ceil x) (: (Mo "&lceil;" #:attr* '((stretchy "false"))) x (Mo "&rceil;" #:attr* '((stretchy "false")))))
(define (Vect x) (Mover x (Mo "&rarr;" #:attr* '((stretchy "false")))))
(define $vX (Vect :X))
(define $vL (Vect :L))
(define $vX^ (Vect (&prime :X)))
(define $vL^ (Vect (&prime :L)))
(define :Nx (Tt "Nx"))
(define (Nx2 e) (^ :Nx (^ $2 e)))
(define :Lab (Tt "Lab"))
(define :Lab^ (&prime :Lab))
(define $<=>:op (Mo "&hArr;"))
(define (Iff I) (_ $<=>:op I))
(define (co a b) (: (Mo "[" #:attr* '((stretchy "false"))) (&cm a b) $rp0))
(define (oc a b) (: $lp0 (&cm a b) (Mo "]" #:attr* '((stretchy "false")))))
(define (cc a b) (bra0 (&cm a b)))
(define $lab^ $ell^)
(define $1:tt :1)
(define $l+1 (&+ $ell $1))
(define $m+1 (&+ $m $1))
(define $epsi (Mi "&epsi;"))
(define $n+1 (&+ $n $1))
(define (GTable . row*)
  (apply CTable #:attr* '((border "1") (cellpadding "5")) row*))
(define (Head . x*) (apply Tr (map Th x*)))
(define (G? G k) (tu0 G k))
(define (Given . x*) (apply P (Em "给定") ": " x*))
(define (Decide . x*) (apply P (Em "判定") ": " x*))
(define $dot:q (Mo "." #:attr* '((lspace "0.1em") (rspace "0.25em"))))
(define $thin (Mspace #:attr* '((width "0.2em"))))
(define :E+ (Tt "E+"))
(define :E- (Tt "E-"))
(define $Traces (It "Traces"))
(define $!-> (Mo "&#8603;"))
(define $nvdash (Mo "&nvdash;"))
(define ch27
  (list
   (Ch "27" $NPTIME "的完全问题")
   (P "在" (SecRef "26") "中, 我们证明了Horn子句可推导性问题对于" $PTIME "是完全的. "
      "难度是通过若干步骤证明的, 其总体效果是将确定性多项式时间Turing机器程序对输入的接受归约到"
      "一集Horn子句对目标的可证明性. 本章的核心结果, 即SAT是" $logs<= "-完全的 (对于" $NPTIME
      "), 就用这一构造的一个变体来证明.")
   (P (B "扼要重述.") " " (SecRef "26") "的许多内容可以重新用于" $NPTIME
      ", 因此我们扼要重述其两个阶段的展开过程. 第一阶段:"
      (Ol (Li "从一个在多项式时间内运行的确定性TM程序" :p "以及输入" :d "开始.")
          (Li "从" :p "和" :d "构建一个SBOOLE程序" :q ", 使得"
              (&= (app (den :p :TM) :d) :true) "当且仅当"
              (&= (den :q :BOOLE) :true) ".")))
   (P "结论: 问题SbooleComp对于" $PTIME "是" $logs<= "-完全的. "
      "Horn子句可推导性的完全性是通过如下继续这一展开过程而证明的:"
      (Ol (Li "从" :q "中消除" (Code "if") ", 得到一个等价的SBOOLE程序" (&prime :q)
              ", 其指令都具有形式" (Code "X:=true") ", " (Code "X:=Y") ", "
              (&:= :X (&disj :Y :Z)) "或" (&:= :X (&conj :Y :Z)) ".")
          (Li "从" (&prime :q) "构建一个等价的单赋值SBOOLE程序" (&Prime :q) ".")
          (Li "从" (&Prime :q) "构建一个Horn问题" (&cm $calH $A) ", 使得"
              (&= (den (&Prime :q) :BOOLE) :true) "当且仅当" (: $calH $vdash $A) ".")))
   (P $NPTIME "的展开过程非常类似. 与" $PTIME "的本质区别在于, 程序" :p
      "可以是非确定性的 (回忆" (SecRef "22") "): Turing程序" :p "可以通过执行形如"
      (Code "goto " $ell^ " or " $ell^^) "的指令来不时地" (Q "猜测") ". 第一阶段几乎和上面一样:"
      (Ol (Li "从一个在多项式时间内运行的" (Em "非确定性") "TM程序" :p "以及一个输入" :d "开始.")
          (Li "从" :p "和" :d "构建一个" (Em "确定性") "SBOOLE程序" :q
              ", 使得应用于输入" :d "的TM程序" :p "能够产生" :true "当且仅当对于某个赋值序列" :Init
              "有" (&= (app (den (Seq :Init :q) :BOOLE) :d) :true) ".")))
   (P "基于这一构造, 我们将会看到以下问题对于" $NPTIME "是完全的, 我们称其为" (Q "非平凡性") ":")
   (Blockquote
    (P "给定一个SBOOLE程序, 是否存在对其变量的一个初始化, 使得它产生输出" :true "?"))
   (P "第二阶段也要从程序" :p "和输入" :d "构造一个布尔表达式" $calF ", 但是所问的问题和"
      (SecRef "26") "不同: 表达式" $calF "是" (Em "可满足的") "吗, 即是否可能为其变量指派真值, 使得"
      $calF "求值为" $t:it "? {原注: 根据" (ERef "命题" "26.3.2")
      ", Horn子句可推导性是" (Em "不") "可满足性的一个特殊情形, 因而Horn子句" (Em "不可推导性")
      "是可满足性的一个特殊情形. 根据" (ERef "定理" "25.3.10") ", Horn子句不可推导性对于" $PTIME
      "也是完全的, 因此第二阶段的结果自然地扩展了" $PTIME "的相应结果.} 这个构造沿袭了与前一章相同的思路:"
      (Ol (Li "从TM程序" :p "和" (∈ :d (^ (setE :0 :1) $*)) "构建一个SBOOLE程序" :q
              ", 使得程序" :p "在输入" :d "上能够产生" :true "当且仅当对于某些赋值" :Init "有"
              (&= (app (den (Seq :Init :q) :BOOLE) :d) :true) ".")
          (Li "从" :q "构建一个等价的没有条件指令的SBOOLE程序" (_ :q $1) ".")
          (Li "从" (_ :q $1) "构建一个等价的单赋值, 无" (Code "if") ", 无" (Code "goto")
              "的SBOOLE程序" (_ :q $2) ".")
          (Li "从" (_ :q $2) "构建一个布尔表达式" $calF ", 使得" $calF
              "可满足当且仅当对于某个赋值序列" :Init "有"
              (MB (&= (den (Seq :Init :q) :SBOOLE)
                      (den (Seq :Init (_ :q $1)) :SBOOLE)
                      (den (Seq :Init (_ :q $2)) :SBOOLE)
                      :true) "."))))
   (Sec "27.1" "布尔程序非平凡性对于" $NPTIME "是完全的")
   (P "一个非常简单的对于" $NPTIME "完全的问题如下:")
   ((Theorem "27.1.1")
    "以下问题NonTrivial对于" $NPTIME "是" $logs<= "-完全的:"
    (Given "一个确定性SBOOLE程序" :q ".")
    (Decide "是否对于某个赋值序列" (Seq (&:= (_ :X $1) (_ :b $1)) $..h (&:= (_ :X $k) (_ :b $k)))
            " (其中" (∈ (_ :b $i) (setE :true :false)) ") 有"
            (MB (&= (den (Seq (&:= (_ :X $1) (_ :b $1)) $..h (&:= (_ :X $k) (_ :b $k)) :q)) :true) "?")
            "{译注: 原文把其中的" (&:= (_ :X $1) (_ :b $1)) "写作" (&:= (_ :X $1) (_ :b $i)) ", 应为笔误.}"))
   ((proof)
    "NonTrivial可由一个简单的" (Q "猜测并验证") "算法判定, 因而属于" $NPTIME ": 非确定性地选择值" (_ :b $i)
    ", 建立一个将变量绑定到这些值的初始存储, 然后对" :q "求值. 下面的" (ERef "引理" "27.1.2")
    "表明NonTrivial对于" $NPTIME "是" $logs<= "-难的, 从而是完全的.")
   (P "假定" $A "被非确定性TM程序" :p "接受. {原注: 来自" (SecRef "22")
      ": 即还可以具有形如" (Code "goto " $ell^ " or " $ell^^) "的指令的TM程序.} 要证明的是: "
      $A "可以在对数空间中归约到SBOOLE程序非平凡性.")
   ((Lemma "27.1.2")
    "令" :p "是一个非确定性TM程序, 对于任何输入" (∈ :d $DD) "在时间" (app $pi (Len :d))
    "内运行, 其中" (app $pi $n) "是一个多项式. 那么, 对于任何输入" :d ", 存在一个确定性SBOOLE程序" :q
    ", 使得对于某个赋值序列" :Init "有" (&= (den (Seq :Init :q) :BOOLE) :true) "当且仅当" :p "能够接受" :d
    ". 而且, " :q "可以在空间" (app $O (&log (Len :d))) "中从" :p "和" :d "构造出来.")
   ((proof)
    "我们基本上遵循" (ERef "引理" "26.1.3") "的证明的模式. 第一步是从" (&= :p (: (_ :I $1) $..h (_ :I $m)))
    "和" :d "构造一个SBOOLE程序"
    (MB (&= (&prime :q)
            (Seq (&:= (_ :L $1) :true) (^ (Oline :I) $1) $..h (^ (Oline :I) (app $pi $n))
                 (&:= (Tt "Answer") (_ :L $m+1)))) ".")
    "{译注: 原文写作" (Q "从" :p "和" (&= :d (: (_ :I $1) $..h (_ :I $m)))) ", 应为笔误.} "
    "可以使用与" (FigRef "26.2") "完全相同的构造, 再加上对于非确定性选择指令的如下翻译:"
    (GTable
     (Head (Span "TM指令" (_ :I $ell))
           (Span "SBOOLE指令" (_^ (Oline :I) $ell $t) ", 对于" (∈ $t (cc $0 (app $pi $n)))))
     (Row (Code "goto " $ell^ " or " $ell^^)
          (Code (_ :L $ell) ":=false; if " (_ :O $t) " then " (_ :L $ell^) ":=true else "
                (_ :L $ell^^) ":=true")))
    (P "这显然是一个确定性程序. 对于" :q "中的每个变量, " (Em "除了") "谕示变量" (_ :O $t)
       ", 在" (&prime :q) "前面加上指令" (Code "X:=false") ", 就从" (&prime :q) "构造出了" :q ". 显然, "
       (setE (_ :O $0) (_ :O $1) $..h (_ :O (app $pi $n))) "包含了" :q "中所有未被赋值的变量.")
    (P "现在, " :q "具有这样的性质: TM程序" :p "在输入" :d "上具有一个终止的计算, 当且仅当对于某个初始化赋值序列" :Init
       "有" (&= (den (Seq :Init :q)) :true) ". (这对于" (&prime :q)
       "并不成立, 因为其构造依赖于未赋值的变量为假.) 初始化序列的一个例子:"
       (MB (&= :Init (Seq (&:= (_ :O $0) :true) (&:= (_ :O $1) :false) $..h
                          (&:= (_ :O (app $pi $n)) :true)))))
    (P (B (Span :q "的正确性.")) " 首先, 如果对于某个初始化序列" :Init "有" (&= (den (Seq :Init :q)) :true)
       ", 那么" (Seq :Init :q) "的接受计算显然对应于" :p "在" :d "上的一个接受计算. 现在考虑" :p "在" :d
       "上的任何计算 (可能有很多):"
       (MB (: :p $vdash (tu0 $1 (: (Uline :B) :d)) $->*
              (tu0 (_ $ell (_ $t $1)) (_ $sigma (_ $t $1))) $->
              (tu0 (_^ $ell (_ $t $1) $prime) (_^ $sigma (_ $t $1) $prime)) $->* $..h
              (tu0 (_ $ell (_ $t $r)) (_ $sigma (_ $t $r))) $->
              (tu0 (_^ $ell (_ $t $r) $prime) (_^ $sigma (_ $t $r) $prime)) $->* $..h))
       "{译注: 原文最后一个状态中的存储写作" (_^ $sigma (_ $t $1) $prime) ", 应为笔误.} 其中"
       (&cm (tu0 (_ $ell (_ $t $1)) (_ $sigma (_ $t $1)))
            (tu0 (_ $ell (_ $t $2)) (_ $sigma (_ $t $2))) $..h)
       "是一个列表, 包含了所有使得" (_ :I (_ $ell $t)) "具有形式" (Code "goto " $ell^ " or " $ell^^)
       "的状态" (tu0 (_ $ell $t) (_ $sigma $t)) ". 对于每个这样的" (_ $t $i) ", 如果在这个计算中取的是分支"
       (_^ $ell (_ $t $i) $prime) ", 就令" :Init "包含赋值" (&:= (_ :O (_ $t $i)) :true)
       "; 如果取的是分支" (_^ $ell (_ $t $i) $Prime) ", 则令其包含赋值" (&:= (_ :O (_ $t $i)) :false)
       ". 那么, " (Seq :Init :q) "在遇到其第" (_ $t $i) "条指令"
       (CodeB (_ :L $ell) " := false; if " (_ :O (_ $t $i)) " then " (_ :L $ell^) " := true else "
              (_ :L $ell^^) " := true")
       "时, 将会取" :p "在" :d "上所取的分支. 因此, " (Seq :Init :q) "将具有一个与" :p "在" :d
       "上的计算平行的计算, 产生结果" (&= (den (Seq :Init :q)) :true) ".")
    (P "这个构造可以在对数空间中完成, 这应该是显然的, 因为它与" (ERef "引理" "26.1.3") "的构造如此相似."))
   (Sec "27.2" "可满足性对于" $NPTIME "是完全的")
   (P "要从" :p "和" :d "构建的表达式" $calF "将具有与前一节相同的布尔变量, 再加上新的布尔"
      (Q "谕示") "变量" (_ :O $t) ", 每个时间点一个, 即多项式多个新变量.")
   (P :p "在时间" $t "将控制转移到" $ell^ "的" (Q "选择") ", 相当于在" $calF "中设置"
      (&= (_ :O $t) $t:it) ", 而转移到" $ell^^ "则相当于在" $calF "中设置" (&= (_ :O $t) $f:it)
      ". 每个" (_ :O $t) "被称为一个" (Em "谕示变量") ", 因为对于" $calF "的一个满足它的真值赋值 ("
      (ERef "定义" "25.1.1") ") 的选择, 实际上预先决定了程序" :p "将要做出的选择的序列, 正如前一节的初始化序列" :Init
      "一样. 变量" (_ :O $t) "的值" (Em "不") "会是唯一确定的: 既然" :p "在相同的输入" :d
      "上可能具有许多不同的计算, 有些接受而另一些不接受, 那么就可能存在许多满足的真值赋值.")
   (P "从" :q "构造" $calF "的方式与构建" $calH "的方式非常相似, 但是还需要少数额外的子句, "
      "以确保" $calF (Em "只") "能以与正确的计算相对应的方式被满足.")
   ((Theorem "27.2.1")
    "SAT对于" $NPTIME "是" $logs<= "-完全的.")
   ((proof)
    "首先, 根据一个简单的" (Q "猜测并验证") "算法, " (∈ $SAT $NPTIME) ". 给定一个布尔表达式" $calF
    ", 非确定性程序可以首先选择一个真值赋值" $theta ", 使用指令" (Code "goto " $ell " or " $ell^)
    "来为每个变量选择赋值" :true "还是" :false ". 然后根据" (ERef "引理" "26.1.2") "在多项式时间内对"
    (app $theta $calF) "求值. 如果为真, 接受输入, 否则不接受. 所有这些当然都可以由一个非确定性多项式时间计算完成."
    (P "接下来的任务是证明对于任何" (^ $NPTIME :TM) "中的集合" (&sube $A (_ $DD (Mn "01"))) "有"
       (&logs<= $A $SAT) ". 这是通过修改之前所见的从TM程序构造Horn子句程序的方法来完成的; "
       "细节见接下来的小节. 之后, 将会确立这个构造的正确性和空间使用."))
   (SSec "27.2.1" "从程序及其输入构造3CNF表达式")
   ((Lemma "27.2.2")
    "令" :p "是一个非确定性TM程序, 对于任何输入" (∈ :d $DD) "在时间" (app $g (Len :d))
    "内运行, 其中" (app $g $n) "是一个多项式. 那么, 对于任何输入" :d
    ", 存在一个3CNF布尔表达式 {原注: 3CNF的含义: 每个" (_ $C $i)
    "是至多三个文字的析取. 如果不熟悉术语, 见附录" (SecRef "A.1") ".}"
    (MB (&= $calF (&conj (_ $C $1) (_ $C $2) $..h (_ $C $t))))
    "它是可满足的当且仅当" :p "能够接受" :d ". 而且, " $calF "可以在空间" (app $O (&log (Len :d)))
    "中从" :p "和" :d "构造出来.")
   ((proof)
    "从" (ERef "引理" "27.1.2") "的SBOOLE程序" :q "开始. 将" (ERef "引理" "26.2.1") "中的一个构造应用于" :q
    ", 以构造一个等价的没有条件指令的SBOOLE程序" (_ :q $1) ". 其指令只可能具有形式"
    (Code "X:=true") ", " (Code "X:=false") ", " (Code "X:=Y") ", " (&:= :X (&neg :Y)) ", "
    (&:= :X (&disj :Y :Z)) "或" (&:= :X (&conj :Y :Z)) "."
    (P "接着, 将" (ERef "引理" "26.2.1") "中的另一个构造应用于" (_ :q $1)
       ", 以构造一个等价的单赋值, 无" (Code "if") ", 无" (Code "goto") "的SBOOLE程序"
       (&= (_ :q $2) (: (_ :I $1) (_ :I $2) $..h (_ :I $m))) ". 最后, 从" (_ :q $2) "构造布尔表达式"
       (MB (&= $calF (&conj (Oline (_ :I $1)) $..h (Oline (_ :I $m)))))
       "其中每个" (Oline :I) "定义如下:")
    (GTable
     (Head (Span "BOOLE指令" :I) (Span "子句" (Oline :I)) "等价的3CNF")
     (Row (Code "X := true") :X :X)
     (Row (Code "X := false") (&neg :X) (&neg :X))
     (Row (Code "X := Y") (&=> :Y :X) (&disj (&neg :Y) :X))
     (Row (&:= :X (&neg :Y)) (&=> (&neg :Y) :X) (&disj :Y :X))
     (Row (&:= :X (&disj :Y :Z)) (&conj (@=> :Y :X) (@=> :Z :X))
          (&conj (@disj (&neg :Y) :X) (@disj (&neg :Z) :X)))
     (Row (&:= :X (&conj :Y :Z)) (&=> (&conj :Y :Z) :X)
          (@disj (&neg :Y) (&neg :Z) :X)))
    (P "{译注: 原文表中" (&:= :X (&disj :Y :Z)) "一行的3CNF写作"
       (&conj (@disj (&neg :Y) :X) (@disj (&neg :Z) :Y)) ", 应为笔误.}")
    (P "表达式" $calF "不具有一集Horn子句的形式, 因为否定运算符出现在两个地方. 而且, "
       "我们问的是一个不同的问题, 即可满足性, 而不是Horn子句可推导性.")
    (P (B "正确性.") " 首先, 注意到表达式" $calF "恰好具有和" (_ :q $2) "相同的变量. 其次, " (_ :q $2)
       "中仅有的未赋值变量是谕示变量" (_ :O $i) ".")
    (P "如果对于谕示变量的某个初始化" :Init "有" (&= (den (Seq :Init (_ :q $2)) :BOOLE) :true)
       ", 那么" (app $theta $calF) "在真值赋值"
       (MB (&= (app $theta :X) (Txt :Init "&nbsp;赋给&nbsp;" :X "&nbsp;的值")))
       "下显然会求值为" $t:it ".")
    (P "反过来, 设" (app $theta $calF) "对于真值赋值" $theta "求值为" $t:it ", 并令" :Init
       "对于每个满足" (&= (app $theta :X) $t:it) "的" :X "包含" (Code "X:=true")
       ", 对于每个满足" (&= (app $theta :X) $f:it) "的" :X "包含" (Code "X:=false") ". 既然" (_ :q $2)
       "是单赋值的, 一个与" (ERef "引理" "26.3.4") "的证明非常相似的对于计算长度的简单归纳表明, 对于"
       (Seq :Init (_ :q $2)) "所执行的每个赋值" (Code "X:=...") ", 真值赋值" $theta "必然将变量" :X "映射到"
       (Seq :Init (_ :q $2)) "存储到" :X "中的 (唯一的) 值.")
    (P "因此, " $calF "是可满足的当且仅当对于某个真值赋值" $theta "有"
       (&= (den (Seq :Init (_ :q $2))) :true) ". 我们已经看到, 这成立当且仅当对于某个真值赋值" $theta "有"
       (&= (den (app $theta (_ :q $1))) :true) ", 而且这成立当且仅当" :p "在输入" :d "上能够产生" :true ".")
    (P "因此, " $calF "是可满足的当且仅当" :p "接受" :d ". " (ExRef "27.2")
       "是证明这个构造可以在对数空间中完成."))
   (Sec "27.3" "其他对于" $NPTIME "完全的问题")
   (P "已有数千个问题被证明对于" $NPTIME "是完全的. 大量的选例见 " (Cites 52) ". 最早被证明对于" $NPTIME
      "完全的问题中, 有许多是关于图的, 正如以下选例所示. 然而, 在几乎所有可能出现组合爆炸的领域中, "
      "都存在着多种多样的这类问题. 由于历史原因, 我们现在有时会写" (Q "顶点") ", 而本书的其他地方则使用" (Q "结点")
      "; 但是含义完全相同.")
   ((Corollary "27.3.1")
    "CLIQUE问题对于" $NPTIME "是" $logs<= "-完全的.")
   ((proof)
    "首先, 根据一个简单的算法, " (∈ $CLIQUE $NPTIME) ". 给定图" $G "和数字" $k ", 只需猜测" $G "的顶点的一个"
    $k "元子集, 并检查是否每一对顶点都由" $G "的一条边连接. 这至多花费二次时间."
    (P "其次, 我们在" (ERef "构造" "25.3.1") "中看到了如何将SAT问题归约到CLIQUE. 容易看出这个构造可以在对数空间中完成, 因此"
       (&logs<= $SAT $CLIQUE) ". 根据" (ERef "命题" "25.3.5") ", CLIQUE对于" $NPTIME "也是" $logs<= "-完全的."))
   ((Theorem "27.3.2")
    "以下被称为VertexCover (顶点覆盖) 的问题对于" $NPTIME "是" $logs<= "-完全的:"
    (Given "一个无向图" (&= $G (tu0 $V $E)) "和一个数字" $k ".")
    (Decide "是否存在一个大小为" $k "的子集" (&sube $S $V) ", 使得" $E "中的每条边都有一个端点在" $S "中?"))
   ((proof)
    "根据一个简单的猜测并验证算法, VertexCover显然属于" $NPTIME ". 其次, 我们证明"
    (&logs<= $CLIQUE $VertexCover) ", 根据前一个结果和" (ERef "命题" "25.3.5")
    ", 这蕴涵了VertexCover对于" $NPTIME "也是" $logs<= "-完全的."
    (P "归约如下. 给定一个CLIQUE问题实例" (tu0 $G $k) " (" (&= $G (tu0 $V $E)) "具有" $k
       "个相互邻接的顶点吗?). 构造" (Q "补") "图" (&= (Oline $G) (tu0 $V $E^)) ", 其中"
       (&= $E^ (setI (tu0 $v $w) (&cm (∈ $v $w $V) (&!= $v $w) (&!in (tu0 $v $w) $E))))
       ". 令" $n "是" $V "中顶点的数目.")
    (P "断言: " $C "是" $G "的一个" $k "元团, 当且仅当" (&= $S (: $V $sm $C)) "是" (Oline $G) "的一个" (@- $n $k)
       "元顶点覆盖. 假定" $C "是一个" $k "元团. " (Oline $G) "的任意一条边" (tu0 $v $w) "连接两个不同的顶点, 并且"
       (Em "不") "在" $E "中. 因此, " $v "或" $w "中至少有一个必然不在" $C "中, 从而必然在" (: $S $sm $C)
       "中. 因此, 每条边都有一个端点在" $S "中, 所以" $S "是"
       (Oline $G) "的一个" (@- $n $k) "元顶点覆盖.")
    (P "现在假定" $S "是" (Oline $G) "的一个" (@- $n $k) "元顶点覆盖, 并且" (&cm $v $w) "是" $C
       "的任意两个不同的顶点. 如果" (tu0 $v $w) "是" $E^ "中的一条边, 那么其中之一就会在"
       (&= $S (: $V $sm $C)) "中. 因此, " (tu0 $v $w) "是" $E "中的一条边, 所以" $C "是一个团.")
    (P "因此, " (∈ (tu0 $G $k) $CLIQUE) "当且仅当" (∈ (tu0 (Oline $G) (&- $n $k)) $VertexCover)
       ". 而且, " (tu0 (Oline $G) (&- $n $k)) "可以在对数空间中从" (tu0 $G $k) "构造出来, 所以"
       (&logs<= $CLIQUE $VertexCover) "."))
   ((Theorem "27.3.3")
    "以下被称为SetCover (集合覆盖) 的问题对于" $NPTIME "是" $logs<= "-完全的:"
    (Given "一个数字" $k "和一个集合的集合族" (&cm (_ $S $1) $..h (_ $S $n)) ". {原注: 例如, 将每个集合列为一个字符串"
           (setE (_ $v $1) $..h (_ $v $m)) ", 使用二进制整数来表示各个元素" (_ $v $i) ".}")
    (Decide "是否存在其中至多" $k "个集合构成的子族" (&cm (_ $S (_ $i $1)) $..h (_ $S (_ $i $k)))
            ", 其并覆盖任何" (_ $S $i) "中的所有元素:"
            (MB (&= (Union (&= $j $1) $n (_ $S $j)) (Union (&= $j $1) $k (_ $S (_ $i $j)))))
            "{译注: 原文左侧的并中写作" (_ $S $i) ", 应为笔误.}"))
   ((proof)
    "同样, 根据一个简单的猜测并验证算法, SetCover显然属于" $NPTIME ". 其次, 我们证明"
    (&logs<= $VertexCover $SetCover) ". 根据前一个结果和" (ERef "命题" "25.3.5")
    ", 这蕴涵了SetCover对于" $NPTIME "也是" $logs<= "-完全的."
    (P "归约如下. 给定一个VertexCover问题实例" (tu0 $G $k) " (" (&= $G (tu0 $V $E)) "具有一个由" $k
       "个顶点构成的集合, 其接触到每条边吗?). 构造集合族" (_ $S $v) ", 每个顶点" (∈ $v $V) "对应一个集合, 使得"
       (MB (&= (_ $S $v) (setI (∈ (tu0 $u $w) $E) (&disj (&= $v $u) (&= $v $w)))) ".")
       "显然, " (&cm (_ $S (_ $i $1)) $..h (_ $S (_ $i $k))) "是" (&= $E (Union (∈ $v $V) (_ $S $v)))
       "的一个集合覆盖, 当且仅当" (setE (_ $v (_ $i $1)) $..h (_ $v (_ $i $k))) "是" $E
       "的一个顶点覆盖. {译注: 原文此处两次将" $E "写作" $V ", 应为笔误.} 对数空间中的可构造性是简单的."))
   (H3 "练习")
   ((Ex "27.1") "证明" (ERef "定理" "27.1.1") ". 提示: 对于难度, 证明" (&logs<= $SAT $NonTrivial) ".")
   ((Ex "27.2") "通过证明函数" $f "可在对数空间中计算, 完成" (ERef "定理" "27.2.1") "的证明.")
   ((Ex "27.3") "验证" (ERef "定理" "27.3.3") "中所陈述的等价性.")
   ((Ex "27.4") "证明FeedbackVertexSet (反馈顶点集) 问题对于" $NPTIME "是" $logs<= "-完全的:"
    (Given "一个有向图" (&= $G (tu0 $V $E)) "和一个数字" $k ".")
    (Decide "是否存在一个" $k "元子集" (&sub $S $V) ", 使得" $G "的每个环都包含至少一个" $S
            "中的顶点? {译注: 原文写作" $E "中的顶点, 应为笔误.} 提示: 将VertexCover归约到FeedbackVertexSet."))
   (H3 "参考文献")
   (P "已有成千上万的组合问题和其他问题被证明对于" $NPTIME "是完全的. 在Garey和Johnson的书 " (Cites 52)
      " 中可以找到一个涉及广泛的综述.")))
(define (conf . x*) (tu0 (car x*) (bra0 (apply &cm (cdr x*)))))
(define (bits a b) (^ (Alt0 a b) $k))
(define (Bi s) (_^ $B $i s))
(define (Bj s) (_^ $B $j s))
(define $ff:s (: :f :f))
(define $ft:s (: :f :t))
(define $tf:s (: :t :f))
(define $tt:s (: :t :t))
(define (N1 l) (_^ $N l :1))
(define $skip (: (^ Σ (&+ $m $2 $k))))
(define ch28
  (list
   (Ch "28" $PSPACE "的完全问题")
   (Sec "28.1" "带有goto的布尔程序的接受")
   (P "首先, 我们将证明以下定理:")
   ((Theorem "28.1.1")
    "以下集合对于" $PSPACE "是" $logs<= "-完全的:"
    (MB (&= $BooleComp (setI :p (Txt :p "&nbsp;是一个其最后的赋值产生&nbsp;" :true "&nbsp;的BOOLE程序")))))
   (P "根据" (ERef "定理" "26.1.8") ", 这是说模拟带有" (Code "goto") "的程序和不带" (Code "goto")
      "的程序之间的差别, 对应于" $PSPACE "和" $PTIME "之间的差别 (如果有的话). 以此为基础, 我们将着手证明以下问题对于"
      $PSPACE "是完全的:"
      (MB (Tab "right center left"
               (list $REGALL $= (setI $R (Txt $R "&nbsp;是&nbsp;" Σ "&nbsp;上的正则表达式且&nbsp;"
                                              (&= (app $L $R) (^ Σ $*)))))
               (list $QBT $= (setI $calF (Txt $calF "&nbsp;是一个真的量化布尔表达式"))))))
   ((Lemma "28.1.2")
    "布尔程序可以在至多为其长度的多项式函数的空间中执行. 而且, 终止性可以在多项式空间内判定.")
   ((proof)
    "一个稍微扩展了" (SecRef "3.4.2") "的解释器的简单解释器可以执行任意的BOOLE程序. 令被解释的程序" :p "具有"
    $m "个标号和" $k "个布尔变量. 显然" (&<= $m (Len :p)) "且" (&<= $k (Len :p)) ". 解释器可以存储" :p
    "的当前状态" (tu0 $ell $sigma) ", 其中控制点使用" (app $O (&log (Len :p)))
    "个比特, 每个程序变量的当前值使用一个比特, 总共" (app $O (Len :p)) "个比特."
    (P "当然, 如果被解释的程序无限循环, 那么这个朴素的解释器也会如此. 可以如下修改它, 使其总是终止. 注意到程序" :p
       "至多能够进入" (&cdot $m (^ $2 $k)) "个格局而不重复, 否则就进入了无限循环.")
    (P "修改解释器以维护一个由" (&= $r (: $k (Ceil (&log $m)))) "个布尔值 (初始时全为假) 构成的二进制计数器" $c
       ", 每当" :p "的一条指令被模拟时, 就将这个计数器增加" $1 ". 如果" $c "变为" (&- (^ $2 $r) $1) " (全为" :true
       "), 那么解释器停止模拟, 并表明" :p "已进入无限循环. 这是充分的, 因为"
       (&>= (^ $2 $r) (&cdot $m (^ $2 $k)))
       ". {译注: 对于较小的" $m "或" $k ", 例如" (&= $k $1) "时, 这个不等式并不成立; 取"
       (&= $r (&+ $k (Ceil (&log $m)))) "即可.}")
    (P "显然, 修改后的解释器使用" (app $O (: (Len :p) (&log (Len :p)))) "空间."))
   (P (ERef "定理" "28.1.1") "本质上是说, 如果布尔程序可以在多项式时间内执行, 那么" (&= $PTIME $PSPACE)
      ". 为了证明BooleComp对于" $PSPACE "是难的, 我们将任意多项式空间有界的Turing机器的计算归约到BooleComp.")
   ((Lemma "28.1.3")
    "令Turing机器程序" :p "对于长度为" $n "的输入在多项式空间" (app $pi $n) "内运行. 存在一个对数空间可计算函数"
    (func $f (^ (setE :0 :1) $*) (cur0 (Txt "BOOLE程序"))) ", 使得对于任何" (∈ :d (^ (setE :0 :1) $*)) ":"
    (MB (Txt :p "&nbsp;接受&nbsp;" :d "&nbsp;当且仅当&nbsp;" (&= (den (app $f :d) :BOOLE) :true)) "."))
   ((proof)
    "令给定的Turing程序为" (&= :p (: (_ :I $1) $..h (_ :I $m))) ". 根据假设, 对于某个多项式" (app $pi $n) "和所有"
    (∈ :d (^ (setE :0 :1) $*)) "有" (&<= (app (_^ (It "space") :p :TM) :d) (app $pi (Len :d)))
    ". 对于固定的" :p ", 我们展示如何从" :d "构造一个所期望的布尔程序" (&= :q (app $f :d))
    ". 不失一般性, 我们可以假定" :p "接受" :d "当且仅当" :p "在" :d "上的计算在程序控制点" $m+1 "处终止."
    (P (FigRef "28.1") "展示了模拟" :p "在" :d "上的计算的BOOLE程序" :q "的结构. 它使用了" (SecRef "26")
       "中的记号和" (Code "STEP") "宏. 正确性论证与" (ERef "引理" "26.1.5") "的完全相同 (唯一的差别在于"
       (FigRef "28.1") "中使用了" (Code "WHILE") "循环)."))
   ((Fig "28.1" "由布尔程序" (&= :q (app $f :d)) "模拟Turing机器, 其中" (&= :d (: (_ :a $1) $..h (_ :a $n))))
    (let ()
      (define $:== (Mo ":&equiv;"))
      (define (Asg i a) (: (_ :T i) $:== a))
      (CTable
       #:attr* '((cellpadding "3"))
       (Row (Seq (Asg $1 (_ :a $1)) $..h (: (Asg $n (_ :a $n)) $semi))
            (Span "方格" (&cm $1 $2 $..h $n) "上的输入" (&= :d (: (_ :a $1) $..h (_ :a $n))) ";"))
       (Row (Seq (Asg $n+1 :B) $..h (: (Asg (app $pi $n) :B) $semi)) "右侧的空白; 以及")
       (Row (Seq (Asg $0 :B) (Asg $-1 :B) $..h (: (Asg (&- (app $pi $n)) :B) $semi)) "左侧的空白.")
       (Row (Code (_ :L $1) " := true; Accept := false;")
            (Span "从" (_ :I $1) "开始; " :p "尚未接受" :d "."))
       (Row (Code "while not Accept do STEP;") (Span "运行" :p "直到其终止."))
       (Row (Code "Accept := true;")
            (Span (&= :Accept :true) "当且仅当" :p "最终接受了" :d ".")))))
   ((proof)
    (ERef "定理" "28.1.1") ": 根据" (ERef "引理" "28.1.2") ", BooleComp属于" $PSPACE ". 如果" $A "属于" $PSPACE
    ", 那么它可由某个多项式空间有界的Turing机器程序" :p "判定. 前面的引理展示了如何将" $A
    "归约到BooleComp, 所以BooleComp对于" $PSPACE "是" $logs<= "-难的.")
   (P "以下变体要简单一点, 因而后面将会在一些归约中用它来证明问题对于" $PSPACE "是难的.")
   ((Corollary "28.1.4")
    "以下集合对于" $PSPACE "是" $logs<= "-完全的:"
    (MB (&= $Bterm (setI :p (Txt :p "&nbsp;是一个终止的BOOLE程序")))))
   (Sec "28.2" "量化布尔代数")
   ((Definition "28.2.1")
    "一个" (Em "量化布尔表达式") "是一个具有由以下文法给出的形式的表达式" :E ":"
    (MB (Tab "right center left"
             (list :E $::= (Alt :X :true :false (&disj (_ :E $1) (_ :E $2)) (&conj (_ :E $1) (_ :E $2))
                                (&neg :E) (&=> (_ :E $1) (_ :E $2)) (&<=> (_ :E $1) (_ :E $2))))
             (list "" $bar (Alt (: $forall :X $dot:q :E) (: $exists :X $dot:q :E)))
             (list :X $::= (Alt (Tt "X0") (Tt "X1") $..h))))
    "我们称" :E "是" (Em "封闭的") ", 如果每个变量" :X "都是绑定的, 即位于某个量词"
    (: $forall :X $dot:q :E) "或" (: $exists :X $dot:q :E) "的作用域之内. 一个封闭的量化布尔表达式" :E "的"
    (Em "值") "要么是" $t:it ", 要么是" $f:it "."
    (P "一个形如" (: $forall :X $dot:q :E) "的表达式具有值" $t:it ", 如果" :E+ "和" :E- "都具有值" $t:it
       ", 其中" (&cm :E+ :E-) "是将" :E "中" :X "的每个未绑定的出现分别替换为" :true "和" :false "而得到的. 表达式"
       (: $exists :X $dot:q :E) "具有值" $t:it ", 如果" :E+ "或" :E- "具有值" $t:it
       " (或者两者都是), 而" (&disj (_ :E $1) (_ :E $2)) "等表达式则以布尔表达式的通常方式, 通过组合其成分的值来求值."))
   ((Theorem "28.2.2")
    "真的量化布尔表达式的集合QBT对于" $PSPACE "是" $logs<= "-完全的.")
   ((proof)
    "首先, 应该清楚的是, 一个量化布尔表达式为真可以在线性空间中确立, 所用的算法枚举其量化变量的值" (&cm $t:it $f:it)
    "的所有组合, 并根据" :E "中的逻辑运算符和量词来组合子表达式的结果. 这需要每个变量一个比特."
    (P "接下来我们证明" (&logs<= $Bterm $QBT) ", 所以根据" (ERef "推论" "28.1.4") "和" (ERef "命题" "25.3.5")
       ", QBT对于" $PSPACE "是" $logs<= "-完全的. {译注: 原文此处引用的是定理28.1.1和25.3.5, 但是Bterm的完全性见于推论28.1.4.}")
    (P "考虑BOOLE程序" (&= :p (: (_ :I $1) $..h (_ :I $m))) ", 其变量为" (&cm (_ :X $1) $..h (_ :X $k))
       ". 不失一般性, 我们可以假定" :p "中的每条指令都具有形式" (Code "X := true") ", " (Code "X := false") "或"
       (Code "if X goto " $ell " else " $ell^) ", 其中最后一个是"
       (Code "if X then goto " $ell " else goto " $ell^)
       "的缩写. 理由在于, 布尔运算符和赋值都可以被变换为" (Q "测试并跳转")
       "的代码, 而程序的大小至多线性增长 (这个变换显然可在对数空间中计算).")
    (P "例如, 赋值" (Code "X := Y") "可以由"
       (CodeB "1: X := true;
2: if Y goto 4 else 3
3: X := false")
       "实现, 其他形式也类似.")
    (P (B "单步模拟") " 我们从构造一个量化布尔表达式" (appl :Nx $vX $vL $vX^ $vL^) "开始, 其中" $vX "代表序列"
       (&cm (_ :X $1) $..h (_ :X $k)) ", " $vL "代表" (&cm (_ :L $1) $..h (_ :L $m+1))
       ", 其带撇的版本类似. 这个表达式将满足"
       (MB (: :p $vdash (conf $ell (&\|-> $1 (_ $v $1)) $..h (&\|-> $k (_ $v $k))) $->
              (conf $ell^ (&\|-> $1 (_prime $v $1)) $..h (&\|-> $k (_prime $v $k)))))
       "当且仅当"
       (MB (appl :Nx (_ $v $1) $..h (_ $v $k) $f:it $..h $t:it $..h $f:it
                 (_prime $v $1) $..h (_prime $v $k) $f:it $..h $t:it $..h $f:it))
       "求值为" $t:it ", 其中第一个真值序列只在位置" $ell "处为" $t:it ", 第二个只在位置" $ell^ "处为" $t:it
       ". 意图是: 如果当前控制点 (下一个控制点) 是指令" (_ :I $ell) ", 则" (&= (_ :L $ell) $t:it) " ("
       (&= (_prime :L $ell) $t:it) ").")
    (P "一些辅助记号: 如果向量" (&cm (Vect :U) (Vect :V)) "具有相同的长度" $s ", 那么" (&<=> (Vect :U) (Vect :V))
       "代表" (&conj (@ (&<=> (_ :U $1) (_ :V $1))) $..h (@ (&<=> (_ :U $s) (_ :V $s))))
       ". 类似地, 如果" (&sube $I (setE $1 $2 $..h $s)) ", 那么" (: (Vect :U) (Iff $I) (Vect :V)) "代表"
       (Conj (∈ $i $I) (@ (&<=> (_ :U $i) (_ :V $i))))
       ". {译注: 原文的这两个展开式中都把" (_ :V $i) "写作" (_ :U $i) ", 应为笔误.} 最后, 再有两个缩写, 其中我们将"
       (setI $i (&< (&<= $r $i) $s)) "写作" (co $r $s) ":"
       (MB (Tab "left left left"
                (list (app :Lab $ell) (Txt "代表")
                      (&conj (_ :L $ell) (Conj (∈ $i (&union (co $1 $ell) (oc $ell $m+1))) (&neg (_ :L $i)))))
                (list (app :Lab^ $ell) (Txt "代表")
                      (&conj (_prime :L $ell) (Conj (∈ $i (&union (co $1 $ell) (oc $ell $m+1))) (&neg (_prime :L $i)))))))
       "{译注: 原文将" (oc $ell $m+1) "写作" (oc $ell $k) ", 但是" $vL "的长度为" $m+1 ".}")
    (P "有了这些机制, 定义"
       (MB (&equiv (appl :Nx (_ $vX $k) (_ $vL $m+1) (_ $vX^ $k) (_ $vL^ $m+1))
                   (&disj (@conj (app :Lab $1) (_ :E $1)) $..h (@conj (app :Lab $m) (_ :E $m))
                          (app :Lab $m+1))))
       "其中" (_ :E $ell) "由下表定义:")
    (GTable
     (Head (Span "BOOLE指令" (_ :I $ell)) (Span "量化布尔表达式" (_ :E $ell)))
     (Row (Code "goto " $ell^) (&conj (app :Lab^ $ell^) (&<=> $vX $vX^)))
     (Row (Code "X" (Sub $i) " := true")
          (&conj (app :Lab^ $l+1) (: $vX (Iff (co $1 $i)) $vX^) (_prime :X $i) (: $vX (Iff (oc $i $k)) $vX^)))
     (Row (Code "X" (Sub $i) " := false")
          (&conj (app :Lab^ $l+1) (: $vX (Iff (co $1 $i)) $vX^) (&neg (_prime :X $i)) (: $vX (Iff (oc $i $k)) $vX^)))
     (Row (Code "if X" (Sub $i) " goto " $ell^ " else " $ell^^)
          (&conj (pare (&disj (@conj (_ :X $i) (app :Lab^ $ell^))
                              (@conj (&neg (_ :X $i)) (app :Lab^ $ell^^))))
                 (&<=> $vX $vX^))))
    (P "这个表达式的大小显然是" (&+ $m $k) "的多项式, 而且同样显然的是, 借助几个以" $k "或" $m
       "为界的计数器, 它可在对数空间中计算.")
    (P (B "多步模拟") " 为此, 我们将对于" (&= $i (&cm $0 $1 $2 $..h)) "构造量化布尔表达式"
       (appl (Nx2 $i) $vX $vL $vX^ $vL^) ", 其求值为" $t:it "如果程序" :p "可以从" (tu0 $vX $vL)
       "所表示的状态经由一个" (^ $2 $i) "步的转移序列到达" (tu0 $vX^ $vL^)
       "所表示的状态. {译注: 原文将这里以及下文中" (^ :Nx (^ $2 $i)) ", " (^ :Nx (^ $2 $r)) ", " :Nx
       "的第二个参数" $vL "写作" $vL^ ", 应为笔误.}")
    (P "这可以如下归纳地定义. 为了不使用过长的参数列表来说明这一技巧, 我们只考虑一个二元谓词"
       (appl (^ $P (^ $2 $i)) $a $b) ", 而不是" (: $2 (@+ $m $k)) "元布尔谓词" (app (Nx2 $i) $..h) "."
       (MB (Tab "left center left"
                (list (appl (^ $P $1) $a $b) $equiv (appl $P $a $b))
                (list (appl (^ $P (: $2 $t)) $a $b) $equiv
                      (: $exists $c $thin $forall $u $thin $forall $v $thin
                         (cur0 (&=> (bra0 (&disj (@conj (&= $u $a) (&= $v $c)) (@conj (&= $u $c) (&= $v $b))))
                                    (appl (^ $P $t) $u $v))))))))
    (P "断言: 首先, 表达式" (appl (^ $P (^ $2 $i)) $a $b) "为真当且仅当存在一个序列"
       (&cm (_ $a $1) (_ $a $2) $..h (_ $a (^ $2 $i))) "使得" (appl (^ $P (^ $2 (&- $i $1))) (_ $a $i) (_ $a (&+ $i $1)))
       "对于每个" (∈ $i (co $1 (^ $2 $i))) "成立. {译注: 原文此处的下标有误, 应为: 存在一个序列"
       (&cm (&= $a (_ $a $1)) (_ $a $2) $..h (&= (_ $a (&+ (^ $2 $i) $1)) $b))
       "使得" (appl $P (_ $a $j) (_ $a (&+ $j $1))) "对于每个" (∈ $j (cc $1 (^ $2 $i))) "成立.} 其次, 表达式" (appl (^ $P (^ $2 $i)) $a $b) "的大小是"
       (app $O (&+ $i $s)) ", 其中" $s "是表达式" (appl $P $a $b)
       "的大小, 因为指数的每次加倍只给前一个表达式添加常数个符号.")
    (P "现在, 令" (&= $r (Ceil (&cdot $k (ap $log (@+ $m $1))))) ", 于是"
       (&>= (^ $2 $r) (: (@+ $m $1) (^ $2 $k))) " (" :p "不循环时所能进入的格局的数目). {译注: 与"
       (ERef "引理" "28.1.2") "的证明中一样, 这个不等式对于较小的" $m "或" $k "并不成立; 取"
       (&= $r (&+ $k (Ceil (ap $log (@+ $m $1))))) "即可.} 考虑量化布尔表达式"
       (appl (Nx2 $r) $vX $vL $vX^ $vL^) ". 值" (^ $2 $r) "足够大, 使得如果程序" :p "可以从" (tu0 $vX $vL)
       "所表示的状态经由任何转移序列到达" (tu0 $vX^ $vL^) "所表示的状态, 那么它可以在至多" (^ $2 $r) "次转移之内做到.")
    (P "因此, " :p "终止当且仅当其起始状态能够在" (^ $2 $r) "步之内到达一个控制点为" $m+1 "的状态. 于是, "
       (&= (den :p) :true) "当且仅当以下量化布尔表达式为真:"
       (MB (: $exists $vX $exists $vL $dot:q
              (&conj (bra0 (&conj (&<=> $vX (Mover :false $rarr)) (_ :L $1)
                                  (: $vL (Iff (oc $1 $m+1)) (Mover :false $rarr))))
                     (appl (Nx2 $r) $vX $vL $vX^ $vL^)
                     (_prime :L $m+1))))
       "{原注: 方括号中的部分刻画了" :p "的初始状态.}")
    (P "最后是大小分析: 根据上面关于" (appl $P $a $b) "的论证, 布尔表达式" (app (Nx2 $r) $..h) "的大小的量级是" $r "乘以"
       (appl :Nx $vX $vL $vX^ $vL^) "的大小. 后者已被论证是程序" :p "的大小的多项式, 所以总的大小是多项式有界的. "
       "最后一步, 即归约的对数空间可计算性, 是" (ExRef "28.4") "."))
   (Sec "28.3" "正则表达式的全性")
   ((Theorem "28.3.1")
    "正则表达式的全性问题REGALL (" (&= (app $L $R) (^ Σ $*)) "吗?) 对于" $PSPACE "是" $logs<= "-完全的.")
   ((proof)
    "实际上我们证明的是补问题" (&= $REGNOTALL (setI $R (&!= (app $L $R) (^ Σ $*)))) "对于" $PSPACE "是" $logs<=
    "-完全的. 根据" (ERef "定理" "25.3.10") "和" (ERef "定理" "23.5.2") ", 这是充分的."
    (P (B "REGNOTALL属于" $PSPACE ".") " 给定字母表" Σ "上的正则表达式" $R ", 性质" (&!= (app $L $R) (^ Σ $*))
       "可以如下在线性空间中判定. 首先, 构造一个NFA " (&= $M (tu0 $Q Σ $m (_ $q $0) $F))
       " (非确定性有限自动机, 见附录), 使得" (&= (app $L $M) (app $L $R)) ". 这可以做到使" $M "的大小是" $R
       "的大小的线性函数 " (Cites 3) ".")
    (P "然后应用通常的" (Q "子集构造") " " (Cites 3) " 来定义一个接受相同集合" (&= (app $L $R) (app $L $M) (app $L (_ $M $D)))
       "的DFA (确定性有限自动机) " (_ $M $D) ". 注意到" (_ $M $D) "的状态数目可能是" $M "的大小的指数级, 因为其每个状态是"
       $M "的状态的一个子集.")
    (P "性质" (&!= (app $L (_ $M $D)) (^ Σ $*)) "成立, 当且仅当存在从自动机的初始状态" (setE (_ $q $0))
       "到一个非接受状态的某条路径. 正如之前所见, 这可以通过对" (_ $M $D) "的转移图的非确定性搜索来完成, "
       "一次至多存储一个图结点 (没有必要先构建整个" (_ $M $D) "). 表示自动机" (_ $M $D) "的一个状态的自然方式是为" $M
       "的每个状态存储一个比特, 也就是表示为一个大小为" (app $O (Len $R)) "的比特向量. 因此, 非确定性搜索可以在至多线性空间中完成.")
    (P "这表明问题" (&!= (app $L $R) (^ Σ $*)) "属于" (app $NSPACE $n) ", 因而根据" (ERef "定理" "23.4.3") "属于" $PSPACE ".")
    (P (B "REGNOTALL对于" $PSPACE "是难的.") " 我们证明" (&logs<= $Bterm $REGNOTALL) ". 设我们给定了一个BOOLE程序"
       (&= :p (: (_ :I $1) $..h (_ :I $m))) ", 其变量为" (&cm (_ :X $1) $..h (_ :X $k)) ". 不失一般性, 我们可以假定" :p
       "中的每条指令都具有形式" (Code "X := true") ", " (Code "X := false") "或" (Code "if X goto " $ell " else " $ell^) ".")
    (P "我们将展示如何构造一个" (&= Σ (setE $hash :0 :1 :t :f)) "上的正则表达式" (_ $R :p) ", 其生成所有" (Em "不是") :p "的"
       (Em "终止计算") "的序列. 因此, " (&= (app $L (_ $R :p)) (^ Σ $*)) "当且仅当" :p "不终止 (这蕴涵了" (^ Σ $*) "中的"
       (Em "每个") "字符串都是一个非计算), 所以" (∈ :p $Bterm) "当且仅当" (_ $R :p) "属于REGNOTALL.")
    (P "将格局" (&= $C (conf $ell (&\|-> $1 (_ $b $1)) $..h (&\|-> $k (_ $b $k)))) "表示为以下字母表" Σ "上长度为"
       (&+ $m $1 $k) "的字符串:"
       (MB (&= (Oline $C) (: (^ :0 (&- $ell $1)) :1 (^ :0 (&- (&+ $m $1) $ell)) (_ :b $1) $..h (_ :b $k))))
       "其中对于" (&= $i (&cm $1 $..h $k)) ", 如果" (&= (_ $b $i) $t:it) "则" (&= (_ :b $i) :t) ", 如果"
       (&= (_ $b $i) $f:it) "则" (&= (_ :b $i) :f) ". 一个" (Em "计算轨迹") "是字母表" Σ "上的一个字符串:"
       (MB (&= (_ $Traces :p)
               (curb (: (: $hash (Oline (_ $C $1)) $hash $..h $hash (Oline (_ $C $t)) $hash)
                        $\|
                        (Lines (: :p $vdash (&-> (_ $C $1) $..h (_ $C $t)))
                               (Txt "且&nbsp;" (&= (_ $C $1) (conf $1 (&\|-> $1 $f:it) $..h (&\|-> $k $f:it))))
                               (Txt "且&nbsp;" (&= (_ $C $t) (conf $m+1 $..h)))))))))
    (P (Em "断言") ": 对于每个BOOLE程序" :p ", 存在一个" (Q "标尺") "正则表达式" (_ $R :p) "使得"
       (Ol (Li (&= (app $L (_ $R :p)) (: (^ Σ $*) $sm (_ $Traces :p))) ".")
           (Li (_ $R :p) "可在空间" (app $O (Len :p)) "中构造.")
           (Li (&= (_ $R :p) (Alt (_ $R $1) (_ $R $2) (_ $R $3) (_ $R $4))) ", 其中各" (_ $R $i) "的行为如下:"
               (MB (Tab "right center left left"
                        (list (app $L (_ $R $1)) $=
                              (: (^ Σ $*) $sm $hash
                                 (^ (bra0 (: (^ (Alt0 :0 :1) $m+1) (bits :t :f) $hash)) $*))
                              (Txt "格式错误"))
                        (list (app $L (_ $R $2)) $=
                              (: (^ Σ $*) $sm $hash :1 (^ :0 $m) (^ :f $k) (^ Σ $*))
                              (Txt "开始错误"))
                        (list (app $L (_ $R $3)) $=
                              (: (^ Σ $*) $sm (^ Σ $*) $hash (^ :0 $m) :1 (bits :t :f) $hash)
                              (Txt "结束错误"))
                        (list (app $L (_ $R $4)) $=
                              (: (^ Σ $*) $hash (Alt0 (_ $E $1) (_ $E $2) $..h (_ $E $m)) $hash (^ Σ $*))
                              (Txt "某个&nbsp;" (: (_ $C $i) $!-> (_ $C (&+ $i $1)))))))
               "{译注: 原文" (app $L (_ $R $2)) "中的" (: :1 (^ :0 $m)) "和" (^ :f $k) "之间多了一个" $hash
               ", 与" (Oline $C) "的定义不符, 应为笔误.}"))
       (ExRef "28.2") "是证明" (&cm (_ $R $1) (_ $R $2) (_ $R $3)) "可以不使用" $sm "来定义.")
    (P "对于每个指令标号" $ell ", 正则表达式" (_ $E $ell) "定义了使得" (: :p $nvdash (&-> $C $C^)) "的字符串"
       (: (Oline $C) $hash (Oline $C^)) "的集合. 为了定义它们, 我们使用缩写" (: Σ $sm $a) "来表示显然的有限并, 并用"
       (Disj (∈ $i $I) (_ $X $i)) "来表示对于每个" (∈ $i $I) "的" (_ $X $i) "的并 (" $bar0 ").")
    (P "在位置" $i "处具有符号" $a "的字符串由" (&= (_^ $Y $i $a) (: (^ Σ (&- $i $1)) $a (^ Σ $*))) "生成. 在位置" $i
       "处不具有符号" $a "的字符串:"
       (MB (&= (_^ $N $i $a) (: (^ Σ $*) $sm (_^ $Y $i $a))
               (Alt $epsi Σ $..h (^ Σ (&- $i $1)) (: (^ Σ (&- $i $1)) (par0 (: Σ $sm $a)) (^ Σ $*)))))
       "在" (Oline $C) "和" (Oline $C^) "的位置" $i "处分别具有" (∈ $a $b (setE :t :f)) "的包含"
       (: (Oline $C) $hash (Oline $C^)) "的字符串:"
       (MB (&= (_^ $B $i (: $a $b))
               (: (^ (Alt0 :0 :1) $m+1) (^ (Alt0 :t :f) (&- $i $1)) $a (^ (Alt0 :t :f) (&- $k $i)) $hash
                  (_^ $Y (&+ $i $m $1) $b))))
       "在" (Oline $C) "和" (Oline $C^) "的某个位置" $i "处分别具有" (∈ $a $b (setE :t :f)) "的包含"
       (: (Oline $C) $hash (Oline $C^)) "的字符串:"
       (MB (&= (^ $B (: $a $b)) (Alt (_^ $B $1 (: $a $b)) $..h (_^ $B $k (: $a $b)))))
       "在" (Oline $C) "的位置" $i "处具有" $a "并且" $ell "不是" (Oline $C^) "中的控制点的字符串:"
       (MB (&= (_^ $C $i (: $a $ell))
               (: (^ (Alt0 :0 :1) $m+1) (^ (Alt0 :t :f) (&- $i $1)) $a (^ (Alt0 :t :f) (&- $k $i)) $hash (N1 $ell)))))
    (P "给定这些, " (_ $E $ell) "的定义是直接的:")
    (GTable
     (Head (Span "BOOLE指令" (_ :I $ell)) (Span "正则表达式" (_ $E $ell)))
     (Row (Code "goto " $ell^) (Alt (N1 $ell) (: $skip (N1 $ell^)) (^ $B $ft:s) (^ $B $tf:s)))
     (Row (Code "X" (Sub $i) " := true")
          (Alt (N1 $ell) (: $skip (N1 $l+1)) (Bi $ff:s) (Bi $tf:s)
               (Disj (∈ $j (&union (co $1 $i) (oc $i $k))) (Alt0 (Bj $ft:s) (Bj $tf:s)))))
     (Row (Code "X" (Sub $i) " := false")
          (Alt (N1 $ell) (: $skip (N1 $l+1)) (Bi $ft:s) (Bi $tt:s)
               (Disj (∈ $j (&union (co $1 $i) (oc $i $k))) (Alt0 (Bj $ft:s) (Bj $tf:s)))))
     (Row (Code "if X" (Sub $i) " goto " $ell^ " else " $ell^^)
          (Alt (N1 $ell) (^ $B $ft:s) (^ $B $tf:s)
               (_^ $C $i (: :t $ell^)) (_^ $C $i (: :f $ell^^)))))
    (P "{译注: 原文表中的若干笔误已更正: 跳过" (Oline $C) "和分隔符" $hash "的" $skip "原写作" (^ Σ (&+ $m $1 $k))
       "; 两个赋值指令的后继标号" $l+1 "原写作" $ell^ "; 指标集中的" (co $1 $i) "原写作" (cc $1 $i)
       ", 其后的" (&cm (Bj $ft:s) (Bj $tf:s)) "原缺少下标" $j ".}")
    (P "验证这个构造的正确性是直接但冗长乏味的."))
   (P (B "一个推广: 带有平方的正则表达式.") " 设通过添加运算符" (^ $R $2) "来丰富正则表达式的类, 其中根据定义"
      (&= (app $L (^ $R $2)) (&cdot (app $L $R) (app $L $R))) ". 可以用本质上类似的方法证明, 这个类的全性问题 (自然地称为"
      (: (^ (Rm "REG") $2) (Rm "ALL")) ") 对于" (Union $c (app $SPACE (^ $2 (: $c $n)))) "是完全的.")
   (P "平方的能力使得借助一个大小为" (app $O $n) "的扩展正则表达式来生成一个指数空间有界的Turing机器的所有非计算成为可能. "
      "直觉上说, 关键在于大小为" $n "的表达式" (^ (par0 (: $..h (^ (par0 (^ Σ $2)) $2) $..h)) $2)
      "生成" (^ Σ $*) "中所有长度为" (^ $2 $n) "的字符串, 所以上面使用的" (Q "标尺") (&+ $m $k $1)
      "可以由一个长度为" (app $O $n) "的扩展正则表达式变得指数长. 这允许由一个带有平方的线性长度的正则表达式来生成"
      "一个指数空间Turing机器的所有非计算.")
   (Sec "28.4" "博弈复杂度")
   (P (B "棋盘博弈.") " 我们在" (ERef "定理" "26.4.4") "中证明了一个简单的单棋子博弈对于" $PTIME
      "是完全的. 一个自然的问题是, 对于多棋子博弈, 例如" (&c* $n $n)
      "棋盘大小的国际象棋, Hex或围棋, 其复杂度是什么. 可以预料它们的复杂度更高, 因为可能的格局的数目是棋盘大小的指数级. "
      "情况确实如此; 构造和参考文献可以在 " (Cites 164) ", " (Cites 173) ", " (Cites 52) " 中找到.")
   (P (B "蒙眼博弈.") " 诸如Battleship, Kriegspiel (蒙眼国际象棋), 甚至纸牌游戏这样的博弈都基于"
      (Em "不完美信息") ": 没有玩家完全知晓整个博弈状态. 同样, 可以预料它们的复杂度更高. " (Cites 77)
      " 中证明了, 在" (ERef "定理" "26.4.4") "中被证明对于" $PTIME "完全的单棋子博弈, 其自然的蒙眼版本对于" $PSPACE
      "是完全的. 所用的技术是一个从REGALL出发的简单归约.")
   (H3 "练习")
   ((Ex "28.1") "证明" (ERef "推论" "28.1.4") ": 判定布尔程序的终止性的问题对于" $PSPACE "是完全的.")
   ((Ex "28.2") "不使用集合补" $sm "来构造" (&cm (_ $R $1) (_ $R $2) (_ $R $3)) "的正则表达式. 给出其长度相对于程序" :p
    "的大小的界.")
   ((Ex "28.3") "证明上下文有关文法的成员资格问题对于" $PSPACE "是完全的.")
   ((Ex "28.4") "证明" (ERef "定理" "28.2.2") "的证明中的量化布尔表达式可以在对数空间中构建.")
   (H3 "参考文献")
   (P "将任意程序的计算归约到仅使用布尔变量的程序的计算, 这一技术被Jones和Muchnick在 " (Cites 81 82)
      " 中广泛使用. REGALL和QBT问题对于" $PSPACE "的完全性归功于Meyer以及Stockmeyer " (Cites 126 165) ".")))
(define jcc_p13 (append ch27 ch28))
