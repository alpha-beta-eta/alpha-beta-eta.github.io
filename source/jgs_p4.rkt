#lang racket
(provide jgs_p4)
(require "jgs_defs.rkt")
(define (Prime x) (^ x $prime))
(define (Prime2 x) (^ x (Mo "&Prime;")))
(define :pp^ (Prime :pp))
(define :pp^^ (Prime2 :pp))
(define :vs^ (Prime :vs))
(define :pp_0 (_ :pp $0))
(define :vs_0 (_ :vs $0))
(define :poly (Tt "poly"))
(define :result (Tt "result"))
(define :mix_1 (_ :mix $1))
(define :mix_2 (_ :mix $2))
(define :div_mix (_ :div :mix))
(define :div_int (_ :div :int))
(define :d1 (Tt "d1"))
(define :d2 (Tt "d2"))
(define (a_ n) (_ :a n))
(define (Neg n) (: (Mo "-" #:attr* '((form "prefix"))) n))
(define $pp (It "pp"))
(define $pp^ (Prime $pp))
(define $v^ (Prime $v))
(define $v_s (_ $v $s))
(define $v_d (_ $v $d))
(define $v_s^ (_^ $v $s $prime))
(define $v_d^ (_^ $v $d $prime))
(define $stat (It "stat"))
(define $dyn (It "dyn"))
(define $pair (It "pair"))
(define ~b (Oline $b))
(define ~B (Oline $B))
(define SD (tu0 $S $D))
(define DD (tu0 $D $D))
;the result of running a residual program: [[([[mix]]_L [p, d1])]]_L d2
(define (Res p . in*) (apply Run1 (par0 p) :L in*))
;grammar
(define (Nt s) (ang0 (Rm s)))
(define split1 (&split 1))
(define (Gr . x*) (apply split1 x*))
(define :\; (Mo ";" #:attr* '((mathvariant "monospace"))))
;bordered tables
(define border* '((border "1") (cellpadding "5") (cellspacing "0")))
(define (BT . row*) (apply CTable #:attr* border* row*))
(define (NumRow x . n*)
  (apply Tr (Td x) (map (lambda (n) (Td #:attr* '((align "right")) n)) n*)))
(define-syntax-rule (define-code* (id str) ...)
  (begin
    (define id (Code str))
    ...))
(define-code*
  (:name "name")
  (:namelist "namelist")
  (:value "value")
  (:valuelist "valuelist")
  (:pending "pending")
  (:marked "marked")
  (:division "division")
  (:program "program")
  (:bb "bb")
  (:command "command")
  (:Right "Right")
  (:Left "Left")
  (:Qtail "Qtail")
  (:gotos "goto")
  (:ppvs "(pp, vs)")
  (:lookup "lookup"))
(define jgs_p4
  (list
   (PartH "II" "部分求值的原理")
   (Ch "4" "流程图语言的部分求值")
   (P "早在1971年 " (Cites 92) " 人们就已知道, 名为" (Em "部分求值") "或" (Em "程序特化")
      "的程序变换原理与编译有着密切的联系. 特别地, 若将一个编程语言的解释性定义作为输入数据给出, "
      "那么程序特化器就可以用来编译. 而且, 只要程序特化器是可自应用的, 它就能够生成编译器, "
      "甚至生成编译器生成器. 本章的目的是用一个具体的例子表明, 某些相当简单的技术就足以"
      "为一个简单的命令式语言构造全自动且非平凡的程序特化器. 而且, 这个特化器是可自应用的, "
      "其结果是它既能编译, 又能生成独立的编译器.")
   (P "为了引入部分求值的基本原理, 我们使用" (SecRef "3.3.3") "引入的简单命令式语言. "
      "与真实的编程语言相比, 这个语言小得可笑, 研究这样一个语言能学到什么似乎值得怀疑. "
      "多年的部分求值工作引出了以下理由:"
      (Ul
       (Li "这个语言的语义非常容易理解, 因而不会分散对于部分求值问题的注意力.")
       (Li "这个语言是第一个成功实现了可自应用的部分求值的命令式语言. "
           "成功的关键其实就在于这个语言的简单性. "
           "之后对于更强的命令式语言的部分求值的实验都以这里呈现的技术为垫脚石 (我们将在之后的章节看到).")
       (Li "流程图语言的部分求值也是通向Scheme和Prolog这样各异的语言的部分求值的垫脚石. "
           "尽管这些语言性质不同, 核心的技术却可以沿用, 并充当一个自然的起点 (见之后的章节).")
       (Li "部分求值中常见的复杂情况有许多都会出现, 但由于语言的简单性, 它们以非常干净的形式呈现. "
           "事实表明, 先为最小的命令式语言解决问题, 再将解法移至更复杂的框架, 是富有成效的.")))
   (Sec "4.1" "引论")
   (P "我们表明, 某些基本技术就足以为一个非常简单的命令式语言构造非平凡且可自应用的程序特化器. "
      "其结果称为" :mix ", 只有65行长.")
   (P "我们呈现程序特化的一种方法, 即" (Em "多变特化") ", 也称为" (Em "多变混合计算") " " (Cites 40)
      " (也存在其他方法, 例如" (Em "超编译") " " (Cites 265 267) "). 后续的概念和技术只在需要时才引入, "
      "以便将必要的设计决定与任意的设计决定区分开来, 并减轻为现有系统撰写文档时不可避免的复杂性问题. "
      "为了使我们的" :mix "尽可能简单易读, 我们按需假定了一些" (Q "库") "函数; "
      "我们让这些函数去做一些对于程序特化的概念而言并非核心的繁琐工作.")
   (P "三个基本假设支配着本章, 并将其与程序变换方面的许多其他工作区别开来. "
      "第一, 我们只对" (Em "完全自动的") "方法感兴趣, 在程序变换进行时完全不需要用户的建议. "
      "第二, 我们的方法必须足够强, 能够通过相对于固定的源程序特化解释器来进行编译. "
      "第三, 我们必须能够自动地生成独立的编译器. 为此, 我们必须能够" (Em "自应用")
      "这个特化器, 即相对于固定的解释器特化特化器自身.")
   (Hd "论题")
   (P "我们的主要论题是, 程序特化可由三个步骤完成, 它们在本质上都独立于被变换的特定编程语言. "
      "背后的想法并不新, 已隐含地见于数个较早的工作, 包括 " (Cites 19 76 175 265 267)
      ", 并更明确地见于 " (Cites 40) ".")
   (P "我们只考虑确定性的语言, 并设任意的程序都有一集" (Em "程序点")
      ", 其中包括程序执行期间任一时刻的" (Q "当前控制点")
      ". 例子包括流程图语言中的标号, 函数式语言中的函数名, 以及逻辑编程语言中的过程 (谓词) 名. "
      "程序特化算法的三个步骤如下:"
      (Ol
       (Li "给定程序的部分输入的值, 获得对于在所有可能的输入值上运行该程序时可达的全部计算状态的描述.")
       (Li "将数据状态的一部分并入控制状态, 从而重新定义程序的控制, "
           "程序的每个控制点可能由此得到数个特化的版本 (0个, 1个或更多; 因而有" (Em "多变") "特化这一术语).")
       (Li "所得的程序通常包含许多平凡的转移. 以传统技术优化它, 得到特化的 (或者说"
           (Em "剩余") ") 程序.")))
   (Hd "关于终止性的说明")
   (P "在某些地方, 本章对于终止性质并不完全精确. 这些问题一般会被忽略, "
      "因此某些描述计算机执行的等式可能在形式上不正确, 因为有可能一边未定义而另一边有定义. "
      "本章的目的是传达某些编程概念; 更形式化的处理或许会使基本算法更难理解. "
      "我们将有关终止性的问题和解法的讨论推迟到" (SecRef "14")
      ". 因此, 我们直接忽略这个问题, 只保证我们所处理的程序" (Q "足够经常地") "终止.")
   (Sec "4.2" "什么是部分求值?")
   (P "给定一个程序及其输入数据, 解释器可以执行该程序, 产生最终的答案. "
      "给定一个程序和该程序输入数据的仅仅一部分, 程序特化器则会尽可能远地执行给定的程序, "
      "产生一个" (Em "剩余程序") "作为结果, 它会在其余的输入数据被提供时执行其余的计算.")
   (P "为了更精确地定义程序特化, 我们需要一个简洁的记号来描述运行程序的效果. 设" :p
      "是用语言" :L "写的程序. 回忆一下" (SecRef "3.1.2") ", 我们将在某个输入数据" :d
      "上运行程序" :p "的结果 (如果终止的话) 记作"
      (MB (&= (Run1 :p :L :d) :result))
      "既然程序特化器同时接受程序和数据作为输入, 我们假定" :p "和" :d "都取自一个公共的数据值集合"
      :D ". 允许将程序当作数据处理的一个众所周知的记号是Lisp的列表记号, 因此我们取" :D
      "为Lisp的S-表达式的集合. 我们将以Lisp列表表示程序, 如" (SecRef "2.3.4") "所描述的那样.")
   (SSec "4.2.1" "流程图语言")
   (P "在本章中, " :L "是一个带有变量, 赋值语句, " :gotos "和测试的简单流程图语言. 其句法如"
      (FigRef "4.1") "所示. 这几乎就是" (SecRef "3.3.3") "描述的语言, 只是句法有所改动, "
      "使得单入口的块变得显式. 对于这个语言的主要修改在于, 常量的集合是Lisp的S-表达式的集合, "
      "而且操作作用于S-表达式. 简短起见, 我们将常量表达式" (Code "(quote value)") "写成"
      (Code "'value") ".")
   ((Fig "4.1" :L "程序的句法.")
    (MB
     (Tab "left center left"
          (list (Nt "Program") $::=
                (Gr :read (: (Nt "Var") $cm $..h $cm (Nt "Var") :\;) (^ (Nt "BasicBlock") (Mo "+"))))
          (list (Nt "BasicBlock") $::=
                (Gr (: (Nt "Label") (Mo ":")) (^ (Nt "Assignment") (Mo "*")) (Nt "Jump")))
          (list (Nt "Assignment") $::= (Gr (Nt "Var") (Tt ":=") (: (Nt "Expr") :\;)))
          (list (Nt "Jump") $::= (Gr :goto (: (Nt "Label") :\;)))
          (list "" $\|
                (Gr :if (Nt "Expr") :goto (Nt "Label") :else (: (Nt "Label") :\;)))
          (list "" $\| (Gr :return (: (Nt "Expr") :\;)))
          (list (Nt "Expr") $::= (Nt "Constant"))
          (list "" $\| (Nt "Var"))
          (list "" $\| (Gr (Nt "Op") (Nt "Expr") $..h (Nt "Expr")))
          (list (Nt "Constant") $::= (Gr :quote (Nt "Val")))
          (list (Nt "Op") $::= (Gr :hd $\| :tl $\| :cons $\| $..h))
          (list "" "" (Mtext "以及编写解释器或程序特化器所需的任何其他操作"))
          (list (Nt "Label") $::= (Mtext "任意标识符或数字")))))
   (P "程序的存储 (内存) 是从程序的变量到其当前值的函数. 程序" :p "的输入是值的列表"
      (&= :d (par0 (Gr (_ :v $1) $..h (_ :v $n)))) ", 初始时绑定至"
      (&cm (_ (Tt "var") $1) $..h (_ (Tt "var") $n)) ". 所有的非输入变量"
      (&cm (_ (Tt "var") (&+ $n $1)) $..h (_ (Tt "var") (&+ $n $k))) "都以空列表" (Code "()")
      "为初始值, 因此初始存储是有限函数:"
      (MB (bra0 (&cm (&\|-> (_ (Tt "var") $1) (_ :v $1)) $..h
                     (&\|-> (_ (Tt "var") $n) (_ :v $n))
                     (&\|-> (_ (Tt "var") (&+ $n $1)) (Tt "()")) $..h
                     (&\|-> (_ (Tt "var") (&+ $n $k)) (Tt "()")))))
      "基本函数被假定对于变量的值没有副作用. 赋值, 条件和" :gotos "以通常的方式执行, 而"
      (Code "return expression") "终止执行, 产生" (Code "expression") "的值作为程序执行"
      (Run1 :p :L :d) "的值.")
   (Hd "句法糖")
   (P "为了可读性, 我们将自由地使用类似Pascal的构造编写程序, 例如" (Code "begin ... end") ", "
      (Code "while ... do ...") "和" (Code "repeat ... until ...")
      ", 它们应被视为以上述句法编写程序的结构化方式.")
   (SSec "4.2.2" "剩余程序和程序特化")
   ((Definition "4.1")
    "令" :p "是以二元素列表为输入的" :L "程序, 并令" (&in :d1 :D) ". 那么, " :L "程序" :r "是"
    (Em :p "相对于" :d1 "的剩余程序") ", 当且仅当对于所有的" (&in :d2 :D) ","
    (MB (&= (Run :p :L :d1 :d2) (Run1 :r :L :d2)) "."))
   (P "这个等式表达了在" :d2 "上运行" :r "与在" :d1 "和" :d2 "两者上运行" :p
      "产生相同的结果. 直觉上说, 输入" :d1 "已被并入剩余程序" :r
      "之中. 现在我们将(正确的)程序特化器定义为这样一个程序, 它在给定" :p "和" :d1
      "时产生使得上述等式成立的剩余程序" :r "作为结果.")
   ((Definition "4.2")
    :L "程序" :mix "是一个" (Em "程序特化器") ", 当且仅当对于每个" (&in (&cm :p :d1) :D) ", 程序"
    (&= :r (Run :mix :L :p :d1)) "是" :p "相对于" :d1 "的剩余" :L "程序. {译注: 原文此处写作"
    (&= :r (Run1 :p :L :d1)) ", 应为笔误.} 用符号表达, 我们得到" (Em "mix等式") ": 对于所有的"
    (&in :d2 :D) ","
    (MB (&= (Run :p :L :d1 :d2) (Res (Run :mix :L :p :d1) :d2)) "."))
   (P "程序" :p "被称为" (Em "主体程序") ". 注意mix等式的右边涉及两次程序执行. 首先, 生成剩余程序"
      (&= :r (Run :mix :L :p :d1)) ". 其次, 在数据" :d2 "上运行剩余程序" :r ".")
   (P "这些等式可以推广至如下情形: " :p "接受固定数目的" $n "份输入数据, 其中" $m
      "份被给予程序特化器, " (&<= $0 $m $n) ". 在上面的等式中, " (&= $n $2) "而" (&= $m $1) ".")
   ((Example "4.1")
    "考虑" (FigRef "4.2") "中的程序片段. 它可能出现在一个解释器中, 该解释器将被解释程序的运行时存储表示为"
    "变量名的列表" :namelist "和与之平行的变量值的列表" :valuelist ". 程序片段的" (Q "输入数据")
    "是三个变量" :name ", " :namelist "和" :valuelist ", 也就是说, " (&= $n $3) "."
    ((Fig "4.2" "查找名字的" :L "程序片段.")
     (CodeB "while name &ne; hd (namelist) do
begin
    valuelist := tl (valuelist);
    namelist  := tl (namelist)
end;
value := hd (valuelist);"))
    (P "设程序特化器被给定了变量" :name "和" :namelist "的初始值, 例如" (Code "name = z") "和"
       (Code "namelist = (x y z)") ", 但是" :valuelist "未知, 也就是说, " (&= $m $2)
       ". 既然程序的控制完全由" :name "和" :namelist "决定, 它可以被符号执行, 产生剩余程序片段:"
       (CodeB "valuelist := tl (valuelist);
valuelist := tl (valuelist);
value     := hd (valuelist);")
       "注意, " (Code "while") "循环已经消失, 剩余程序片段只包含主体程序中那些"
       "其效果不能在程序特化时计算的命令. 还应注意, 命令"
       (CodeB "valuelist := tl (valuelist)")
       "在剩余程序中出现了两次, 循环的每次迭代对应一次, 尽管它在主体程序中只出现了一次. "
       "这两次迭代源于这样的事实, 即我们不得不对" :namelist "取两次" (Code "tl") ", 它的"
       (Code "hd") "才等于" :name "."))
   (P "关于程序特化的定义有三点评注:")
   (P (Em "进一步的优化: ") "既然变量" :valuelist "在这个程序片段之后不会被使用, "
      "人们很想将所得的程序优化为" (Code "value := hd (tl (tl (valuelist)))")
      ". 做这类变换的一种合适技术是使用" (Q "dag") " " (Cites 4)
      ". 既然这种优化对于程序特化而言并非必要, 我们在此不再深究这个想法.")
   (P (Em "剩余程序的存在性: ") "部分求值一个程序的一般可能性在递归函数论中被称为Kleene的"
      (Em "s-m-n定理") ". 然而, 该定理只陈述了剩余程序的存在性, 对于效率则只字未提. "
      "s-m-n定理通常的证明涉及生成一个平凡的剩余程序, 例如:"
      (CodeB "name := 'z;  namelist := '(x y z);
while name &ne; hd(namelist) do
begin
    valuelist := tl (valuelist);
    namelist  := tl (namelist)
end;
value := hd(valuelist);")
      "这个剩余程序显然满足定义等式, 但是没有实际价值.")
   (P (Em "剩余程序的语言: ") "注意, 我们假定程序特化器生成的剩余程序" :r "与输入程序" :p
      "以同一种语言写成. 只要目标是理解原理并获得程序特化的经验, 这就使得" :mix
      "所执行的变换容易理解得多. 如果目标是最大的效率, 那么让" :mix
      "生成更低级的语言的程序则是自然的 " (Cites 120) ".")
   (Sec "4.3" "部分求值和编译")
   (P "在本节中, 我们首先用一个具体的例子表明, 给定一个解释器和一个源程序, 部分求值器可以用来编译. "
      "然后, 我们表明这个引人注目的事实是上面呈现的mix等式以及" (SecRef "3.1")
      "的解释器和编译器的定义的简单推论. 这一结果被称为" (Em "第一个二村投影") ".")
   (SSec "4.3.1" "Turing机程序的解释器")
   (P "本小节呈现一个具体的程序, 本章之后将用它来说明数个要点. 这个程序是一种Turing机 (Post的变体) "
      "的解释器, 其纸带字母表为" (&= :A (setE :0 :1 :B)) ", 其中" :B "代表" (Q "空白")
      ". 一个Turing程序" :Q "是指令的列表" (par0 (Gr (_ :I $0) (_ :I $1) $..h (_ :I $n)))
      ", 每条指令具有以下形式之一:"
      (CodeB "right,  left,  write a,  goto i,  if a goto i")
      "一个计算状态由即将执行的当前指令" (_ :I $i) "和一条由方格" (a_ $i) "组成的无限纸带构成:"
      (MB (Gr $..h (a_ (Neg $2)) (a_ (Neg $1)) (a_ $0) (a_ $1) (a_ $2) $..h))
      "只有有限多个方格包含不等于" :B "的符号" (a_ $i) "; " (a_ $0) "称为" (Em "被扫描的方格")
      ". 指令的效果为: " (Code "write a") "将" (a_ $0) "改为" :a ", " (Code "right") "和" (Code "left")
      "改变扫描点, 而" (Code "if a goto i") "在" (&= (a_ $0) :a) "的情况下使下一个控制点为" (_ :I $i)
      "; 在所有其他情况下, 下一个控制点是其后的指令 (如果有的话).")
   (P (FigRef "4.3") "给出了Turing语言的一个示例程序" :Q ". 这个程序的输入是"
      (&in (Gr (a_ $0) (a_ $1) $..h (a_ $n)) (^ (setE :0 :1) (Mo "*")))
      ", 初始纸带在所有其他位置, 即" (&cm (a_ (&+ $n $1)) (a_ (&+ $n $2)) $..h) "以及"
      (&cm (a_ (Neg $1)) (a_ (Neg $2)) $..h) ", 都包含" :B ". 程序的输出是"
      (Gr (a_ $0) (a_ $1) $..h) "的最终值 (至少直到并包括最后一个非空白符号), "
      "在没有下一条指令可执行时产生. 注意, 终止时扫描的方格可能与开始时不同.")
   ((Fig "4.3" "一个Turing机程序.")
    (CodeB "0: if 0 goto 3
1: right
2: goto 0
3: write  1"))
   (P "该程序找出初始纸带上向右的第一个" :0 ", 将其转换为" :1 " (若找不到则陷入无限循环). 如果" :Q
      "的输入是" (Code "110101") ", 那么输出将是" (Code "1101") ".")
   (P (FigRef "4.4") "中的Turing解释器有一个变量" :Q "用于整个Turing程序, 而控制点由" :Q "的一个后缀"
      :Qtail " (余下待执行的指令的列表) 表示. 纸带由取值于" (^ :A (Mo "*")) "的变量" :Left "和" :Right
      "表示, 其中" :Right "等于" (Gr (a_ $0) (a_ $1) (a_ $2) $..h)
      " (直到并包括最后一个非空白符号), 而" :Left "类似地表示"
      (Gr (a_ (Neg $1)) (a_ (Neg $2)) (a_ (Neg $3)) $..h) ". 注意其顺序是反转的.")
   ((Fig "4.4" "以" :L "编写的Turing机解释器.")
    (CodeB "read (Q, Right);
init:     Qtail := Q;  Left := '();

loop:     if Qtail = '() goto stop else cont;
cont:     Instruction  :=  first_instruction(Qtail);
          Qtail        :=  rest(Qtail);
          Operator     :=  hd(tl(Instruction));

          if Operator = 'right goto do-right else cont1;
cont1:    if Operator = 'left  goto do-left  else cont2;
cont2:    if Operator = 'write goto do-write else cont3;
cont3:    if Operator = 'goto  goto do-goto  else cont4;
cont4:    if Operator = 'if    goto do-if    else error;

do-right: Left      := cons(firstsym(Right), Left);
          Right     := tl(Right); goto loop;
do-left:  Right     := cons(firstsym(Left), Right);
          Left      := tl(Left); goto loop;
do-write: Symbol    := hd(tl(tl(Instruction)));
          Right     := cons(Symbol,tl(Right)); goto loop;
do-goto:  Nextlabel := hd(tl(tl(Instruction)));
          Qtail     := new_tail(Nextlabel, Q); goto loop;
do-if:    Symbol    := hd(tl(tl(Instruction)));
          Nextlabel := hd(tl(tl(tl(tl(Instruction)))));
          if Symbol = firstsym(Right) goto jump else loop;

jump:     Qtail     := new_tail(Nextlabel,Q); goto loop;

error:    return ('syntax-error: Instruction);

stop:     return right;"))
   (P "{译注: 图中最后一行的" (Code "right") "应为" :Right ".} 这个解释器使用了一些特殊的基本函数. 它们是"
      (Code "new_tail") ", 以标号" (Code "lab") "和程序" :Q "为参数, 返回程序从标号" (Code "lab")
      "开始的部分 (后缀); " (Code "first_instruction") ", 返回指令序列的第一条指令; 以及" (Code "rest")
      ", 返回指令序列除第一条指令以外的全部. 此外, 我们需要" (Code "hd") "的一个特殊版本"
      (Code "firstsym") ", 满足" (Code "firstsym () = B") ", 并且我们假定" (Code "tl ()") "是"
      (Code "()") ".")
   ((Example "4.2")
    "令" :Q "为" (Code "(0: if 0 goto 3  1: right  2: goto 0  3: write 1)") ". 那么"
    (MB (Tab "left center left"
             (list (Run :int :L :Q (Tt "110101")) $= (Tt "1101"))
             (list (Tt "new_tail(2, Q)") $= (Tt "(2: goto 0&nbsp;&nbsp;3: write 1)"))
             (list (Tt "first_instruction(Q)") $= (Tt "(0: if 0 goto 3)"))
             (list (Tt "rest(Q)") $= (Tt "(1: right&nbsp;&nbsp;2: goto 0&nbsp;&nbsp;3: write 1)"))))
    "是这些辅助函数的一些典型的值.")
   (P (Em "时间分析. ") (FigRef "4.4") "中的Turing解释器对于" :Q
      "的每个被执行的命令执行15至28个操作, 其中我们对于每个赋值, " :gotos "或基本函数调用计一个操作.")
   (SSec "4.3.2" "二村投影")
   (P "二村良彦 (Yoshihiko Futamura) 是第一个认识到部分求值器的自应用原则上可以实现编译器生成的研究者 "
      (Cites 92) ". 因此, 描述编译, 编译器生成和编译器生成器的生成的等式现在被称为" (Em "二村投影")
      ". {译注: 原文将" (Q "编译器生成") "重复了一次, 后一个应为编译器生成器的生成.}"
      (MB (Tab "left center left"
               (list :target $= (Run :mix :L :int (Tt "source program")))
               (list :compiler $= (Run :mix :L :mix :int))
               (list :cogen $= (Run :mix :L :mix :mix))))
      "尽管容易验证, 但必须承认, 这些等式的直觉意义很难看出. "
      "在本章的剩余部分, 我们将给出一些示例目标程序, 以及一个从刚才给出的解释器导出的编译器.")
   (SSec "4.3.3" "由第一个二村投影编译")
   (P "在本小节中, 我们将表明如何仅用一个解释器和程序特化器来编译程序. 我们从验证" (Em "第一个二村投影")
      "开始, 它陈述了相对于源程序特化解释器具有编译该源程序的效果. 令" :int "是以" :L "写成的" :S
      "解释器, 令" :s "是一个" :S "程序, " :d "是其输入数据. 等式证明如下:"
      (MB (Calc (list (Run1 :s :S :d) (Run :int :L :s :d) "根据解释器的定义")
                (list #f (Res (Run :mix :L :int :s) :d) "根据mix等式")
                (list #f (Run1 :target :L :d) (Txt "将剩余程序命名为" :target))))
      "这些等式没有陈述任何有关目标程序质量的内容, 但在实践中它可以相当好. " (FigRef "4.5")
      "展示了从上面的解释器 (" (FigRef "4.4") ") 和源程序" (Code "s = (0: if 0 goto 3  1: right  2: goto 0  3: write 1)")
      "生成的目标程序. 在此我们只是呈现结果; 之后的一节将表明它是如何得到的.")
   ((Fig "4.5" :mix "生成的一个目标程序.")
    (CodeB "read (Right);
lab0: Left := '();
      if '0 = firstsym(Right) goto lab2 else lab1;
lab1: Left := cons(firstsym(Right), Left);
      Right := tl(Right);
      if '0 = firstsym(Right) goto lab2 else lab1;
lab2: Right := cons('1, tl(Right));
      return(Right);"))
   (P "注意, 目标程序与解释器以同一种语言写成; 这直接来自mix等式. 另一方面, 这个目标程序的"
      (Em "结构") "更接近于它所源自的源程序的结构, 而非解释器的结构. 而且, 它由解释器的零碎片段组成, 例如"
      (Code "Left := cons(firstsym(Right), Left)") ". 其中一些相对于来自源程序的数据进行了" (Em "特化")
      ", 例如" (Code "if '0 = firstsym(Right) goto lab2 else lab1") ". 这是" :mix "产生的目标程序的特征.")
   (P (Em "时间分析. ") "我们看到, 目标程序 (" (FigRef "4.5") ") 具有相当自然的结构. "
      "目标程序的主循环需要8个操作, 而解释器解释源程序的主循环需要61个操作, "
      "因此在运行这个源程序时, 目标程序几乎比解释器快8倍.")
   (Sec "4.4" "程序特化技术")
   (P "现在我们描述足以进行程序特化的基本原理; 具体的算法将在之后的一节给出.")
   (SSec "4.4.1" "状态, 程序点, 以及划分")
   (P "在我们的简单命令式语言的程序的执行期间, 任一时刻的" (Em "计算状态") "是一个序对"
      (Code "(pp, store)") ", 其中" :pp "是指明当前控制点的程序点, 而" (Code "store")
      "包含所有程序变量的当前值. 包含变量" (&cm (_ :X $1) $..h (_ :X $n)) "的当前值的存储将由形如"
      (par0 (Gr (_ :v $1) $..h (_ :v $n))) "的列表表示. 当执行赋值时, " (Code "store") "被更新, "
      :pp "被重置为下一个程序点; 当执行条件或" :gotos "时, 只有控制点被更新.")
   (P "现在设只有部分输入数据在手. 那么, 我们不能执行这个程序, 但可以相对于已知的输入特化它. "
      "在这种情况下, 初始的以及后续的存储将是不完整的 (在特化时), 因此我们不能指望能够在特化时"
      "求值主体程序中的所有表达式.")
   (P "这样一个不完整的存储应该采取什么形式呢? 一种简单的方法是将每个变量独立地分类: "
      "如果其值能够在程序特化时确定, 那么它是" (Em "静态的") ", 否则它是" (Em "动态的") ". 于是, 一个"
      (Em "部分计算状态") "是形如" :ppvs "的序对, 其中" :vs
      "是静态变量的值的列表 {译注: " :vs "取自" (Q (U "v") "alues of the " (U "s") "tatic variables")
      "}, 而动态变量的值是未知的.")
   (P "这样一种静态/动态分类在 " (Cites 130) " 中被称为" (Em "划分") ", 那里也考虑了更一般的版本. "
      "除非明确说明相反情形, 我们将在本章中始终假定同一个划分在所有程序点都有效. 称这样的划分是"
      (Em "均匀的") ". 这个假定简化了问题而并非必要, 它在实践中经常成立, 尽管反例很容易找到, 例如, "
      "对于交换两个变量的程序, 其中一个初始时静态而另一个动态, 违反这个假定会比较方便.")
   (P "用于程序特化时的一个基本要求是划分是" (Em "(均匀)同余的") ". 这意味着, 在从计算状态"
      (Code "(pp, store)") "到" (tu0 :pp^ (Prime (Tt "store"))) "的任意转移中, 程序点" :pp^
      "处的静态变量的值必须可由" :pp "处的静态变量的值计算出来. 简洁地表达就是: "
      (Em "任何依赖于动态变量的变量自身必须是动态的") ".")
   (P "完全由常量和静态变量构成的表达式也被称为静态的, 而如果它包含动态变量则被称为动态的. 设主体程序包含赋值"
      (CodeB "X := exp")
      "如果" (Code "exp") "是动态的, 那么根据同余条件, " :X "也必须是动态的.")
   (P "考虑" (FigRef "4.2") "中的程序片段, 并像那里一样假定" :name "和" :namelist "是静态的, 而" :value
      "和" :valuelist "是动态的:"
      (CodeB "while name &ne; hd (namelist) do
begin
    valuelist := tl (valuelist);
    namelist  := tl (namelist)
end;
value := hd (valuelist);")
      "我们看到, 没有哪个赋值违反同余条件.")
   (SSec "4.4.2" "程序点特化")
   (P "程序点特化的想法是将静态变量的值并入控制点. 设在程序特化时我们发现, "
      "如果程序以提供了的全部输入数据正常执行, 那么计算最终可能处于这样的状态, 其控制在点" :pp
      ", 并以" :vs "为静态变量的值. 于是, 序对" :ppvs "成为剩余程序中的一个程序点. " :ppvs
      "在剩余程序中所标记的代码是主体程序中" :pp "处的代码的优化版本. 优化的潜力来自我们知道静态变量的值. "
      "正如例子所暗示的, 这意味着一个程序点" :pp "可能以数个剩余版本出现, 每个版本有着不同的静态变量的值.")
   (P "让我们继续上面的例子. 既然我们需要显式命名的程序点, 这次我们使用该程序片段的去糖版本."
      (CodeB "search: if name = hd(namelist) goto found else cont;
cont:   valuelist := tl(valuelist);
        namelist  := tl(namelist);
        goto search;
found:  value := hd(valuelist);")
      "假定我们的任务是从" (Code "search") "开始特化这个片段, 并且初始时" :name "是" :z "而" :namelist "是"
      (Code "(x y z)") ". 因此, 特化器中" :vs "的初始值是序对:"
      (CodeB "vs = (z, (x y z))")
      "现在考虑程序在这个初始的" :vs "和未知的变量" :value "和" :valuelist "上的执行. 列表" :vs "在"
      (Code "search") "处可以取三个不同的值, 即" (Code "(z, (x y z))") ", " (Code "(z, (y z))") "和"
      (Code "(z, (z))") ". 在标号" (Code "cont") "处, " :vs "可以取所列值中的前两个, 而在点" (Code "found")
      "处, " :vs "以" (Code "(z, (z))") "为其唯一的值.")
   ((Definition "4.3")
    "一个" (Em "特化的程序点") "是一个元组" :ppvs ", 其中" :pp "是来自主体程序的程序点, 而" :vs
    "是静态变量的一集值.")
   (P "一个特化的程序点" :ppvs "代表了主体程序计算的一个状态集合" -- "即所有控制点为" :pp "且静态变量值为"
      :vs "的状态. 在剩余程序中, " :vs "的值" (Q "内建") "于特化的程序点" :ppvs
      ", 而不像在程序特化时那样是显式的.")
   ((Definition "4.4")
    "在程序执行期间可达的所有特化的程序点" :ppvs "的集合称为" :poly ".")
   (P "注意, " :poly "因而代表了剩余程序中控制点的集合; 在我们的例子中:"
      (CodeB "poly = { (search, (z,(x y z))),(search,(z,(y z))),(search,(z,(z))),
         (cont,   (z,(x y z))),(cont, (z,(y z))),
         (found,  (z,(z)))                                    }")
      "在接下来的几节中, 我们表明如何计算" :poly ", 以及给定" :poly "如何生成剩余程序. 我们先处理后一个问题.")
   (SSec "4.4.3" "为各种命令生成代码")
   (P "设我们被给定了一个特化的程序点" :ppvs ". 在主体程序中, 标号" :pp "附着于由一个命令序列构成的基本块. "
      "为基本块生成的代码是为各命令生成的代码的拼接.")
   (P "在下文中, 我们假定有一个丰富的基本函数库. 特别地, 设" (Code "exp") "是一个表达式, 而" :vs
      "是程序的静态变量的值的列表. 我们需要两个函数: " (Code "eval(exp, vs)") ", 返回静态表达式"
      (Code "exp") "的值; 以及" (Code "reduce(exp, vs)") ", 对于动态表达式的静态部分执行常量折叠 "
      (Cites 4) ". 例如, 如果" :vs "说" (Code "b = 2") ", 那么表达式" (Code "b * b + a") "可以被替换为"
      (Code "4 + a") ".")
   (BT
    (Row (Em "命令") (Em "特化时完成") (Em "生成的代码"))
    (Row (Span (Code "X := exp") (Br) "(如果" :X "是动态的)")
         (Code "reduced_exp := reduce(exp, vs)") (Code "X := reduced_exp"))
    (Row (Span (Code "X := exp") (Br) "(如果" :X "是静态的)")
         (Span (Code "val := eval(exp, vs);") (Br) (Code "vs := vs[X &#8614; val]")) "")
    (Row (Code "return exp") (Code "reduced_exp := reduce(exp, vs)") (Code "return reduced_exp"))
    (Row (Code "goto pp&prime;") "" (Code "goto (pp&prime;, vs)")))
   (P "{译注: 原文表中最后一行的" (Code "goto (pp&prime;, vs)") "误置于" (Q "特化时完成") "一栏.}")
   (BT
    (Tr (Td #:attr* '((colspan "3")) (Em "条件的代码生成: ") (Code "if exp goto pp&prime; else pp&Prime;")))
    (Row "" (Em "特化时完成") (Em "生成的代码"))
    (Row (Span "(如果" (Code "exp") "是动态的)") (Code "reduced_exp := reduce(exp,vs)")
         (Span (Code "if reduced_exp") (Br) (Code "goto(pp&prime;,vs)") (Br) (Code "else(pp&Prime;,vs)")))
    (Row (Span "(如果" (Code "exp") "是静态的且" (Code "val = true") ")")
         (Code "val := eval(exp,vs)") (Code "goto (pp&prime;, vs)"))
    (Row (Span "(如果" (Code "exp") "是静态的且" (Code "val = false") ")")
         (Code "val := eval(exp,vs)") (Code "goto (pp&Prime;,vs)")))
   (Hd "计算poly")
   (P "令" :pp_0 "是程序的第一个标号, 并令" :vs_0 "是静态数据的初始值. 显然, " (tu0 :pp_0 :vs_0)
      "应该在" :poly "之中. 此外, 如果任何特化的程序点" :ppvs "在" :poly "之中, 那么从" :ppvs
      "可达的所有特化的程序点也应该在那里. 也就是说, " :poly "是" (tu0 :pp_0 :vs_0) "在关系" (Q "从...可达")
      "之下的闭包. {译注: 原文此处写作" :vs_0 "的闭包, 应为笔误.}")
   (P "现在我们更仔细地处理这一点. 考虑特化的程序点" :ppvs ", 其中" :pp
      "附着于主体程序中的一个命令的基本块: 一个以" (Q "控制传递") "结束的赋值序列. "
      "有些赋值可能对静态变量重新赋值, 因而迫使入口处静态已知的值的列表" :vs
      "被更新, 于是新的特化的程序点具有形式" (tu0 :pp^ :vs^) ". 后继的集合自然地依赖于控制传递的形式. 让我们将"
      (Code "successors(pp, vs)")
      "写作可能的后继的集合 (对于动态条件它有两个元素, 对于返回没有元素, 其他情况则有一个元素). 在之前的例子中,"
      (CodeB "successors(search,(z, (x y z)))  =  { (cont,  (z, (x y z))) }
successors(search,(z, (z)))      =  { (found, (z, (z))) }
successors(cont,  (z, (x y z)))  =  { (search,(z, (y z))) }")
      "诸如此类. 现在可以给出" :mix "的总体结构的初步近似 (" (FigRef "4.6") ").")
   ((Fig "4.6" "一个简单的特化算法.")
    (CodeB "poly := { (pp" (Sub "0") ", vs" (Sub "0") ") };
while poly 包含未标记的 (pp, vs) do
begin
   标记 (pp, vs);
   使用 vs 中的值为从 pp 开始的基本块生成代码;
   poly := poly &cup; successors(pp, vs)
end"))
   (P "计算后继的规则很容易给出. 如果由" :pp "标记的基本块将静态存储" :vs "变换为" :vs^ ", 那么使用:")
   (BT
    (Tr (Td #:attr* '((colspan "3")) (Em "条件的代码生成: ") (Code "if exp goto pp&prime; else pp&Prime;")))
    (Row (Span :pp (Em "的控制成分")) (Code "successors(pp, vs)") "")
    (Row (Code "return") (Code "{}") "")
    (Row (Code "goto pp&prime;") (Code "{(pp&prime;, vs&prime;)}") "")
    (Tr (Td #:attr* '((rowspan "3")) (Code "if exp") (Br) (Code "goto pp&prime; else pp&Prime;"))
        (Td (Code "{(pp&prime;, vs&prime;)}")) (Td "如果" (Code "exp") "求值为真"))
    (Row (Code "{(pp&Prime;, vs&prime;)}") (Span "如果" (Code "exp") "求值为假"))
    (Row (Code "{(pp&prime;, vs&prime;), (pp&Prime;, vs&prime;)}") (Span "如果" (Code "exp") "是动态的")))
   (P "{译注: 原文这个表的标题与上一个表相同, 实际上它给出的是后继的计算.}")
   (SSec "4.4.4" "转移压缩")
   (P "当使用" (FigRef "4.6") "的算法一板一眼地特化" (FigRef "4.2") "中的主体程序时, 产生以下剩余程序:"
      (CodeB "(search, (z, (x y z))): goto (cont, (z, (x y z)));
(cont,   (z, (x y z))): valuelist := tl (valuelist);
                        goto (search, (z, (y z)));
(search, (z, (y z)))  : goto (cont, (z, (y z)));
(cont,   (z, (y z)))  : valuelist := tl (valuelist);
                        goto (search, (z, (z)));
(search, (z, (z)))    : goto (found, (z, (z)));
(found,  (z, (z)))    : value := hd (valuelist);")
      "尽管正确, 这个结果却不太令人愉快. 因此, 我们应用称为" (Em "转移压缩") "的技术来消除多余的" :gotos ".")
   ((Definition "4.5")
    "令" :pp "是出现在程序" :p "中的标号, 并考虑跳转" (Code "goto pp") ". 将这个" :gotos "替换为由" :pp
    "标记的基本块的副本称为" (Em "转移压缩") ".")
   (P "当我们压缩上面的程序以移除多余的跳转时, 我们得到自然的剩余程序, 只是复合标号"
      (Code "(search, (z, (x y z)))") "应该替换为简单的标号 (数字或标识符):"
      (CodeB "(search, (z, (x y z))):  valuelist  :=  tl (valuelist);
                         valuelist  :=  tl (valuelist);
                         value      :=  hd (valuelist);")
      "压缩的好处是明显的: 代码变得更整洁, 也更高效. 然而, 不加区分地使用转移压缩有两个陷阱: "
      "代码重复和无限压缩. 当到同一程序点的两个不同转移都被压缩时, 就会出现代码重复. "
      "当剩余程序包含循环时, 压缩甚至可以无限地继续下去.")
   (Hd "什么时候应该做转移压缩?")
   (P "转移压缩可以在整个剩余程序生成之后作为单独的阶段执行, 这使得避免上述问题变得容易. "
      "那时可以构建并分析程序的流程图, 以看出哪些转移可以安全地压缩. "
      "然而, 在实践中, 人们希望在代码生成的同时进行压缩, 因为这可能比先生成包含多余" :gotos
      "的整个程序, 随后再压缩掉其中许多" :gotos "更高效. 即时进行压缩使得保证安全的压缩更加复杂. "
      "一种解决方法是将某些" :gotos "注解为" (Q "剩余的") ", 并让" :mix "压缩来自所有其余" :gotos
      "的转移. (我们将在" (SecRef "5") "详述这种方法.)")
   (P "在本章中, 我们使用一种更简单的策略, 它不涉及对" :gotos "的注解. 我们压缩" (Em "所有")
      "不属于剩余条件的转移. 注意, 这个语言不允许比我们的策略所指示的更广泛的压缩, 因为if语句的分支只能包含跳转, 而"
      (Em "不能") "包含任何其他命令. 这个策略会导致一些代码重复, 但经验表明这是个小问题. "
      "更重要的是, 这个压缩策略不会导致程序特化器无限循环, 除非主体程序 (连同给定的初始静态数据) 包含潜在的"
      (Q "炸弹") ", 即一个无论提供什么(动态)输入数据, 只要被执行就必定会无限循环的指令序列.")
   (P "同时进行转移压缩和代码生成能显著改善自应用的结果. 对于这一现象的解释有点微妙, "
      "而既然这个问题目前并不重要, 我们将其处理推迟到之后的一节.")
   (SSec "4.4.5" "选择正确的划分是棘手的")
   (P "将变量分类为静态或动态的任务比初看上去要困难. "
      "一种自然的策略是将所有被赋予由常量和静态输入数据计算出的值的变量标为静态. "
      "正如以下程序片段所展示的, 这种策略可能导致程序特化器无限循环."
      (CodeB "iterate: if Y &ne; 0 then begin
             X := X + 1;  Y := Y - 1; goto iterate;
         end;")
      "这个看似无辜的程序有两个变量" :X "和" :Y ". 如果已知" :X "的初始值是" :0 "而" :Y "未知, 将" :X
      "分类为静态而将" :Y "分类为动态似乎是自然的. 理由是赋给" :X "的唯一值是" (Code "X + 1") ", 既然" :X
      "已知, 它可以在程序特化时计算. 但是这行不通, 如下所示.")
   (P "像实践中通常所做的那样, 我们将" :poly "的计算与代码生成交织在一起. 初始时" :poly "包含特化的程序点"
      (Code "(iterate, 0)") ". 代码生成产生"
      (CodeB "(iterate, 0): if Y &ne; 0 then begin
                  Y := Y - 1; goto (iterate, 1);
              end;")
      "我们看到" (Code "(iterate, 1)") "应该加入" :poly ", 因此我们应该向剩余程序添加"
      (CodeB "(iterate, 1): if Y &ne; 0 then begin
                  Y := Y - 1; goto (iterate, 2);
              end;")
      "如此等等, 令人生厌. 问题在于" :poly "变成了无限的:"
      (MB (&= :poly (setE (Tt "(iterate, 0)") (Tt "(iterate, 1)") (Tt "(iterate, 2)") $..h)))
      "之所以如此, 是因为" :X "的值尽管已知, 却是无界的, 因为它的值是在动态控制之下计算的. "
      "在我们特化本章的示例程序 (一个解释器和" :mix "自身) 时, 这个问题并未出现. "
      "处理这个问题的方法是将无界的变量分类为动态. 保证" :poly "有限性的划分自身也被称为" (Em "有限的") ".")
   (P "在这个例子中, " :X "应该被分类为动态, 以防止程序特化器利用它的值, 而不顾它本可以在部分求值时计算. "
      "在同余性本允许变量" :X "为静态时却将其分类为动态的过程称为" (Em "泛化")
      ". 正如刚才所见, 为了避免不终止的部分求值, 泛化可能是必要的. 泛化的另一个目的是避免无用的特化 (见"
      (SecRef "4.9.2") ").")
   (P "将足够数量的变量分类为动态以保证" :poly "的有限性, 同时又总是避免分类不必要的大量变量, 这是不可计算的. "
      "我们在" (SecRef "14") "处理这个问题以及如何找到可接受的近似解.")
   (SSec "4.4.6" "简单的绑定时间分析")
   (P "通过假定同一划分适用于每个程序点, 并忽略保证有限性的问题, 给定输入变量的划分, "
      "很容易计算所有程序变量的划分. 这个过程称为" (Em "绑定时间分析") ", 通常缩写为" (Em "BTA")
      ", 因为它确定了一个变量的值在什么时间能够被计算, 也就是该值能够绑定至该变量的时间.")
   (P "将程序变量称为" (&cm (_ :X $1) (_ :X $2) $..h (_ :X $N)) ", 并假定输入变量是"
      (&cm (_ :X $1) $..h (_ :X $n)) ", 其中" (&<= $0 $n $N) ". 假定我们被给定了输入变量的绑定时间"
      (&cm (_ ~b $1) $..h (_ ~b $n)) ", 其中每个" (_ ~b $j) "要么是" $S " (代表静态), 要么是" $D
      " (代表动态). 现在的任务是为" (Em "所有") "程序变量计算一个同余的划分 (" (SecRef "4.4.1") "): "
      (&= $B (tu0 (_ $b $1) $..h (_ $b $N))) ", 对于输入变量满足"
      (&rArr (&= (_ ~b $i) $D) (&= (_ $b $i) $D)) ". 这由以下算法完成:"
      (Ol
       (Li "构造初始划分" (&= ~B (tu0 (_ ~b $1) $..h (_ ~b $n) $S $..h $S)) ", 并置" (&= $B ~B) ".")
       (Li "如果程序包含赋值" (MB (&= (_ :X $k) (Tt "exp"))) "其中变量" (_ :X $j) "出现在" (Code "exp")
           "中, 且" $B "中" (&= (_ $b $j) $D) ", 那么在" $B "中置" (&= (_ $b $k) $D) ".")
       (Li "重复步骤2, 直到" $B "不再改变. 于是, 算法以同余的划分" $B "终止.")))
   (SSec "4.4.7" "在线和离线部分求值")
   (P "在上文中, 我们将部分求值描述为具有两个 (或更多) 阶段的过程. " (Em "首先") "由程序和初始划分" ~B
      "计算划分" $B ", " (Em "不") "利用静态输入变量的具体值. " (Em "然后") "进行实际的程序特化, 在"
      (Em "由划分") "所决定的程度上利用静态输入, 而非由特化期间计算出的具体值决定. 这种方法称为"
      (Em "离线部分求值") ", 与" (Em "在线部分求值") "相对.")
   (P "部分求值器 (至少) 要做两类决定: 哪些可用的值应该用于特化, 以及哪些转移应该被压缩. "
      "每个决定都按照部分求值器采用的" (Em "策略") "做出.")
   ((Definition "4.6")
    "如果程序特化期间计算出的具体值能够影响对于所采取行动的选择, 那么策略被称为" (Em "在线的") ". 否则, 策略是"
    (Em "离线的") ".")
   (P "几乎所有的离线策略, 包括本书将呈现的那些, 都将其决定建立在一个预处理, 即绑定时间分析的结果之上.")
   (P "许多部分求值器混合使用在线和离线方法, 因为两类策略都有各自的优点. "
      "在线部分求值的主要优点是, 它有时能在特化期间比离线利用更多的静态信息, 因而产生更好的剩余程序. "
      "离线技术使得通过自应用生成编译器等变得可行, 并使用更简单的特化算法得到更快的系统.")
   (P (SecRef "7") "包含了对于在线和离线部分求值的更详细的比较.")
   (SSec "4.4.8" "不用编译器来编译")
   (P "现在我们回到通过特化" (FigRef "4.4") "的Turing解释器来编译. 第一个任务是确定解释器变量的划分, "
      "已知被解释的程序 (" :Q ") 是静态的, 而其初始输入纸带 (" :Right ") 是动态的. 很容易看出, 以下变量"
      (CodeB "Q, Qtail, Instruction, Operator, Symbol, Nextlabel")
      "在划分中可以是静态的 (" $S "), 而" :Right "和" :Left "必须是动态的 (" $D
      "). 这些信息与解释器文本一起被给予程序特化器. 设" :mix "被给定了Turing解释器文本, 解释器变量的划分, 以及"
      (FigRef "4.3") "中的Turing程序"
      (CodeB "Q = (0: if 0 goto 3   1: right  2: goto 0  3: write 1)")
      "那么, 生成" (FigRef "4.5") "所示的剩余程序. 所有" :X "为静态的赋值" (Code "X := exp") ", 以及所有"
      (Code "exp") "为静态的测试" (Code "if exp ...") ", 都已被归约掉; 它们在程序特化时就已执行. "
      (FigRef "4.5") "中所见的标号" (Code "lab0") ", " (Code "lab1") "和" (Code "lab2")
      "事实上是特化的程序点" :ppvs "的别名, 其中" :pp "是解释器标号, 而" :vs "持有静态的解释器变量的值. "
      "在下面的表中, 我们展示了目标程序中的标号与特化的程序点之间的对应. (既然解释器变量" :Q
      "在每个程序点都以整个Turing程序为值, 表中将其省略. 变量" (Code "Operator") "因篇幅而省略.) 那些"
      (Code "()") "是未初始化变量的值.")
   (BT
    (Tr (Td #:attr* '((rowspan "2")) (Em "目标标号")) (Td #:attr* '((rowspan "2")) (Em "解释器标号"))
        (Td #:attr* '((colspan "4")) (Em "静态解释器变量 (vs):")))
    (Row (Code "Instruction") (Code "Qtail") (Code "Symbol") (Code "Nextlabel"))
    (Row (Code "lab0") (Code "init") (Code "( )") (Code "( )") (Code "( )") (Code "( )"))
    (Row (Code "lab1") (Code "cont") (Code "right") (Code "(2:goto 0 3:write 1)") (Code "0") (Code "3"))
    (Row (Code "lab2") (Code "jump") (Code "if 0 goto 3") (Code "(1:right 2:goto 0 3:write 1)")
         (Code "0") (Code "3")))
   (Sec "4.5" "mix中使用的算法")
   (P "我们已经描述了共同构成程序特化的各项技术. 它们是逐一呈现的, "
      "可以构建一个依次应用这些技术的程序特化器, 产生像这样的算法:")
   (P (Em "输入: ") "一个主体程序, 将其变量划分为静态和动态的一个划分, 以及程序的一些输入." (Br)
      (Em "输出: ") "一个剩余程序." (Br)
      (Em "算法: ")
      (Ul
       (Li "计算" :poly "并为" :poly "中的所有特化的程序点生成代码;")
       (Li "应用转移压缩以缩短代码;")
       (Li "重新标记特化的程序点, 以使用自然数作为标号.")))
   (P "这个结构很好地反映了程序特化的原理, 但我们发现它在实践中效率低下, 因为它涉及先建立一个大的剩余程序, "
      "然后再将其削减以形成最终版本.")
   (Hd "一个更高效的算法")
   (P "现在我们呈现我们所实现的算法, 其中上面提到的各阶段被交织在一起. 在计算" :poly
      "的同时, 我们生成代码并应用转移压缩. 变量" :pending "持有尚未为其生成代码的特化的程序点的集合, 而" :marked
      "持有已经为其生成代码的特化的程序点的集合. 该算法如" (FigRef "4.7") "所示.")
   (P "简单起见, 我们省略了对于特化的程序点" :ppvs "的重新标记.")
   (Sec "4.6" "第二个二村投影: 编译器生成")
   (P "我们已经看到相对于源程序特化解释器如何给出源程序的编译版本. 在本节中, 我们考察如何通过相对于解释器特化"
      :mix "来生成独立的编译器. 其理论基础是" (Em "第二个二村投影") ":"
      (MB (&= :compiler (Run :mix :L :mix :int)))
      "这个等式陈述了当" :mix "相对于解释器被特化时, 剩余程序将是编译器. (我们的" :mix "事实上有一个额外的参数"
      :division ", 为了避免使等式变得杂乱, 二村投影中没有显式写出.) 为了证明, 令" :int "是以" :L "写成的" :S
      "解释器, 并令" :s "是一个" :S "程序."
      (MB (Calc (list (Run1 :s :S :d) (Run :int :L :s :d) "根据解释器的定义")
                (list #f (Res (Run :mix :L :int :s) :d) "根据mix等式")
                (list #f (Res (Res (Run :mix :L :mix :int) :s) :d) "根据mix等式")
                (list #f (Res (Run1 :compiler :L :s) :d) "命名剩余程序")))
      "这就确立了" :compiler "是一个以" :L "写成的从" :S "到" :L "的编译器.")
   ((Fig "4.7" :mix "算法.")
    (CodeB "read(program, division, vs" (Sub "0") ");
1   pending := { (pp" (Sub "0") ", vs" (Sub "0") ") };    (* pp" (Sub "0") " 是 program 的初始程序点 *)
2   marked  := {};
3   while pending &ne; {} do
4   begin
5     选取一个元素 (pp, vs) &isin; pending 并将其移除;
6     marked := marked &cup; {(pp, vs)};
7     bb := lookup (pp, program);  (* 在 program 中找出由 pp 标记的基本块 *)
                                   (* 现在给定 vs, 为 bb 生成剩余代码 *)
8     code := initial_code(pp, vs);(* 一个带有标号 (pp, vs) 的空基本块 *)

9     while bb 非空 do
10    begin
11,12   command := first_command(bb); bb := rest (bb);
13      case command of
14      X := exp:
15        if X 被 division 分类为静态
16        then vs := vs [X &#8614; eval(exp, vs)];
                                         (* 静态赋值 *)
17        else code := extend(code, X := reduce(exp, vs));
                                         (* 动态赋值 *)
18      goto pp':
19        bb := lookup (pp', program);   (* 压缩转移 *)
20      if exp then goto pp' else goto pp'':
          if exp 根据 division 是静态的
          then begin                     (* 静态条件 *)
21            if eval (exp, vs) = true
22            then bb := lookup (pp', program);
                                         (* 压缩转移 *)
23            else bb := lookup (pp'', program);
                                         (* 压缩转移 *)
          end
24        else begin                     (* 动态条件 *)
25            pending := pending &cup; ( {(pp', vs)} \\ marked );
26            pending := pending &cup; ( {(pp'', vs)} \\ marked );
27            code    := extend (code,  if reduce(exp, vs)
                                        goto (pp', vs)
                                        else (pp'', vs) );
          end
        return exp:
          code := extend(code, return reduce(exp, vs));
        otherwise error;
28    end; (* while bb 非空 *)

29    residual := extend(residual, code);  (* 添加新的剩余基本块 *)
30  end    (* while pending &ne; {} *)"))
   (SSec "4.6.1" "特化mix")
   (P "当我们想要相对于" :int "特化" :mix "时, 我们必须确定" :mix "的变量的划分. "
      "我们不会像对Turing解释器那样详尽地处理这一点, 因为" :mix "是稍大一些的程序. 在以下讨论中, 我们将参照"
      (FigRef "4.7") "所呈现的" :mix "算法.")
   (P "现在要问的问题是: 当执行以下运行, 即编译器生成时, 什么信息对于" :mix_1
      "是可用的 (为了准确起见, 我们也展示了上面省去的参数" :div_mix "和" :div_int ")?"
      (MB (&= :compiler (Run :mix_1 :L :mix_2 :div_mix (bra0 (&cm :int :div_int)))))
      "在这次运行中, " :mix_1 "是活动的特化器, 它实际地在其三个参数上运行. 第一个参数是" :mix_2
      "的程序文本, 它与" :mix_1 "相同. 第二个参数是" :mix_2 "的变量的一个划分. 第三个参数是" :mix_2
      "的静态输入变量的初始值. " :mix_2 "的三个输入变量中有两个是静态的, 即" :program ", 其值为解释器, 以及"
      :division ", 其值为划分" :div_int ". 因此, " :mix_2 "被给定了解释器文本和解释器变量的一个划分, 但"
      (Em "没有") "被给定解释器的输入变量的初始值.")
   (P "回忆一下, 应用于解释器和源程序的" :mix "产生目标程序. 当运行"
      (Run :mix_1 :L :mix_2 :div_mix (bra0 (&cm :int :div_int)))
      "时 {译注: 原文此处写作" (Run :mix_1 :L :mix_2 :div_int :int) ", 与上式不符.}, 只有解释器对于" :mix_2
      "是可用的, 因此它只能执行那些仅依赖于解释器文本而不依赖于源程序的动作. " :mix_2
      "能够在编译器生成时执行其一部分计算, 这对于所生成的编译器的效率而言至关重要.")
   (P "现在我们将考察最重要的" :mix_2 "变量, 看看哪些在编译器生成时有值在手, 因而可以被划分分类为静态.")
   (P "首先, 变量" :program "和" :division "是静态的. 变量" :vs "和" :vs_0
      "意在持有某些解释器变量的值: 在提供源程序之前, 这一信息不可用, 因此它们是动态的. 现在, 同余原则迫使"
      :pending ", " :marked ", " (Code "code") "和" (Code "residual") "被分类为动态. 因此, 这些变量不会被"
      :mix_1 "归约掉, 从而将出现在对应于" :int "的剩余程序, 即编译器之中.")
   (P "现在考虑算法的第5-7行. 变量" :pp "从" :pending "得到其值, 因而是动态的. 变量" :bb "通过在" :program
      " (=解释器) 中查找" :pp "得到其值. 尽管源程序显然是静态的, 且" :bb "总是其一部分, 同余原则却蕴涵" :bb
      "必须是动态的, 因为" :pp "是动态的. 果真如此的话将是相当不幸的. 依赖原则现在会将" :command
      "分类为动态, 其后果是在编译器生成时几乎不能做任何计算.")
   (P "变量" :pp "可以说是具有" (Em "有界静态变化")
      "的, 意思是它只能取有限多个值之一; 并且其可能的值的集合是静态可计算的. 在这里, " :pp
      "必须是解释器中的标号之一, 这使我们能够采用一种编程" (Q "窍门") ", 其效果是" :bb ", 从而" :command
      ", 变为静态的. 这个窍门在程序特化中如此常见, 以至于我们专门用之后的一节 (" (SecRef "4.8.3")
      ") 来明确地处理. 目前, 请读者不加解释地接受" :bb "和" :command "是静态变量.")
   (SSec "4.6.2" "所生成的编译器的结构")
   (P "事实证明, 所生成的独立编译器的结构接近于传统的递归下降编译器. "
      "我们已经见过通过特化解释器生成的目标代码的例子, 而根据mix等式, 所生成的编译器以完全相同的方式工作. "
      "我们当前关心的是编译器的结构和效率.")
   (P (FigRef "4.8") "展示了从Turing解释器生成的编译器. (为了可读性, 这个编译器加了句法糖.)")
   (P "所生成的编译器代表了部分求值器" :mix "和Turing解释器的一种有趣的" (Q "混合")
      ". 内层的while循环 (第10-23行) 非常类似于解释循环. 执行句法分派的条件直接源自解释器. "
      "介于其间的代码生成指令当然不像解释器中的那样, 但联系是紧密的; 在这里" (Em "生成")
      "的代码恰恰是解释器本来会" (Em "执行") "的指令.")
   (P "包含句法分派和代码生成的内层while循环看起来相当自然, 或许除了编译if语句的动作. "
      "这与使用纯粹预测分析的手写编译器不同, 后者可能会对源程序执行一次线性扫描并即时生成代码, 随后进行回填.")
   (P "另一方面, 这个编译器是从解释器自动导出的, 因而它继承了解释器的一些特征. "
      "解释器并不对源程序执行线性扫描; 它遵循由语义决定的控制流. 编译器也一样. "
      "只要控制能够单独由源程序决定, 就会生成线性的代码序列.")
   (P "当遇到" (Code "if") "语句时, 这就不再可能了, 因为必须为两个分支都生成代码. 编译器使用" :pending "和"
      :marked "来追踪哪些源程序片段需要被编译. 在编译" (Code "if")
      "语句之后, 编译必须从两个不同的点继续. 其中一个 (在条件为假时执行) 由" :Qtail
      "刻画, 另一个 (在进行跳转时执行) 由条件跳转的目标" (Code "lbl") "刻画. 因此, 两个元组"
      (Code "(cont, Qtail)") "和" (Code "(jump, lbl)") "被添加到" :pending
      ", 前提是它们尚不在那里, 且它们尚未被处理过 (也就是说, 它们不在" :marked "中).")
   (P "有一点需要进一步解释: 序对" (Code "(init, Q)") ", " (Code "(cont, Qtail)") "和" (Code "(jump, lbl)")
      "被声称具有形式" :ppvs ". 初看起来这似乎并不合理, 因为" :vs "应该包含解释器的" (Em "所有")
      "静态变量的值. 关键在于, 在程序点" (Code "init") ", " (Code "cont") "和" (Code "jump")
      "之后, 其值可能被引用的静态变量只有" :Q ", " :Qtail "和" (Code "lbl")
      ". 这由之后描述的一个简单的活跃静态变量分析检测.")
   ((Fig "4.8" :mix "生成的一个编译器.")
    (CodeB "read(Q);
1     pending := { ('init, Q) };
2     marked := {};
3     while pending &ne; '() do
4     begin
5       选取一个元素 (pp, vs) &isin; pending 并将其移除;
6       marked := marked &cup; {(pp, vs)};
7       case pp of
8       init:Qtail := Q;                          (* vs = Q *)
9            generate initializing code;
10           while Qtail &ne; '()' do
11           begin
12             Instruction := hd(Qtail); Qtail := tl(Qtail);
13             case Instruction of
14             right:       code := extend(code,
                                         left := cons(firstsym(right),left),
                                         right := tl(right))
15             left:        code := extend(code,
                                         right:= cons(firstsym(left),right),
                                         left := tl(left))
16             write s:     code :=
                            extend(code, right := cons(s, tl(right)))
17             goto lbl:    Qtail := new_tail(lbl, Q);
18             if s goto lbl:pending := pending &cup; {('cont, Qtail)} \\ marked;
19                          pending := pending &cup; {('jump, lbl)} \\ marked;
20                          code := extend(code,  if s = firstsym(right)
                                                  goto ('jump, lbl)
                                                  else ('cont, Qtail));
21,22          otherwise:   error
23           end;
24      cont:if Qtail &ne; '() goto line 11         (* vs = Qtail *)
25      jump:Qtail := new_tail(lbl, Q); if Qtail &ne; '() goto line 11
                                                  (* vs = lbl *)
26      otherwise:  error;
27      residual := extend(residual, code)
28    end;"))
   (P "变量" :pending "和" :marked "有两个作用. 第一, " :pending
      "追踪编译的进展, 其方式对应于递归下降编译器中的递归栈. 第二, " :pending "和" :marked
      "处理源程序和目标程序中标号之间的对应, 就像传统编译器中的符号表所做的那样.")
   (P "至于效率, 计算机运行表明, 计算" (&= :target (Run1 :compiler :L :source)) "的速度大约是计算"
      (&= :target (Run :mix :L :int :source)) "的9倍. {译注: 后一式原文写作" (Run :mix :L :mix :source)
      ", 应为笔误.}")
   (Sec "4.7" "生成编译器生成器: " (^ (Rm "mix") $3))
   (P "我们已经看到如何使用" :mix "生成独立的编译器. 在本节中, 我们将展示如何生成独立的编译器生成器" :cogen
      ". " (Em "第三个二村投影") "是"
      (MB (&= :cogen (Run :mix :L :mix :mix)))
      "我们声称" :cogen "是编译器生成器, 也就是说, 应用于解释器的" :cogen "产生编译器. 这个断言由下式验证:"
      (MB (Calc (list (Run1 :cogen :L :int) (Res (Run :mix :L :mix :mix) :int) (Txt "根据" :cogen "的定义"))
                (list #f (Run :mix :L :mix :int) "根据mix等式")))
      "因为我们已经知道" (Run :mix :L :mix :int) "产生编译器. 此外, " :cogen
      "还有一个有趣的性质, 即它是自生成的."
      (MB (Calc (list (Run1 :cogen :L :mix) (Res (Run :mix :L :mix :mix) :mix) (Txt "根据" :cogen "的定义"))
                (list #f (Run :mix :L :mix :mix) "根据mix等式")
                (list #f :cogen (Txt "根据" :cogen "的定义"))))
      "我们不会在此描述" :cogen ", 但其大小和速度的度量在本章末尾的" (SecRef "4.10") "给出.")
   (Sec "4.8" "地毯下的窍门")
   (SSec "4.8.1" "成功的自应用: 绑定时间分析")
   (P "为了使自应用成功, 使用称为绑定时间分析的预备阶段是必不可少的. "
      "其输出是一个划分: 将每个程序变量分类为静态或动态. 程序特化器使用这个划分预先确定主体程序的静态部分, "
      "而不是在程序特化时在线地分析主体程序. 其结果是, 自应用的结果要小得多, 也高效得多.")
   (P "重要的一点在于, 主体程序的静态部分在特化阶段之前就已确定, 并且程序特化器在运行时能够使用这一信息. "
      "我们发现, 提供主体程序变量的划分是将必要的洞察传达给" :mix "的最简单的方式.")
   (P "实验表明, 通过注解主体程序, 特化还可以变得更加高效: 所有的赋值和条件都被标记为" (Em "可消除的") "或"
      (Em "剩余的") ". 这使程序特化器能够以非常低的代价决定其动作. 在此不再深究这个主题, 但我们将在"
      (SecRef "7") "回到它.")
   (SSec "4.8.2" "基本函数的使用")
   (P "我们包含了大量的基本函数, 以使" :mix "更易读, 并将焦点保持在程序特化的原理上. "
      "在工作如何完成无关紧要的地方, 使用了基本函数来执行计算; 例子包括变量的查找, 存储的更新等. "
      "使用基本函数使得以" :L "编程不那么繁琐, 也使程序执行更加高效, 因为以底层实现语言Chez Scheme"
      "写成的基本函数比相应的被解释的" :L "指令运行得更快.")
   (P "基本函数调用的部分求值由另一个基本函数" (Code "reduce")
      "完成, 它使用一种平凡的策略: 如果基本函数调用的所有参数都是静态的, 就完全求值该调用. "
      "如果有些是动态的, 那么保持该基本函数调用不变, 并将静态的参数表达式 (如果有的话) 替换为其值. "
      "当一个基本函数通常以全部静态或全部动态的参数调用时, 这种方法效果很好, "
      "但是当静态和动态参数同时存在时, 有用的信息很可能会被浪费. 使用这种简单策略" (Em "并无")
      "好处的一种情形是在静态程序中查找动态标号, 如下一小节所描述的那样.")
   (SSec "4.8.3" "具有有界静态变化的变量")
   (P "在部分求值中经常发生这样的情况: 一个变量因为依赖于动态输入而看似动态, 却只取有限多个值. "
      "在这种情况下, 稍微重新编程就能从部分求值中得到好得多的结果. 这类重新编程, 或者说程序变换, "
      "不改变程序的标准含义, 却导致更好的剩余程序, 它被称为" (Em "绑定时间改进") ". 绑定时间的" (Q "改进")
      "这一术语指的是变换的目标: 使更多的计算能够被分类为静态, 从而由部分求值器归约. 以下展示了见于" :mix
      "自身的一个经典例子, 而" (SecRef "12") "给出了对于最常见的绑定时间改进技术的综述.")
   (P "考虑" :mix "算法中的以下一行, 它找出由" :pp "标记的基本块:"
      (CodeB "bb := lookup (pp, program);")
      "回忆一下, " :pp "取自" :pending ", 因而是动态的. 如果" :lookup "由一个基本函数实现, 那么" :bb
      "也将是动态的. 然而, 既然" :pp
      "只能取有限多个值之一 (出现在程序中的标号), 就存在另一种选择. 我们以如下循环实现查找:"
      (CodeB "pp&prime; := pp" (Sub "0") ";                         (* 第一个标号 (静态) *)
while pp &ne; pp&prime; do
 pp&prime; := pp&prime; 之后的下一个标号;    (* pp&prime; 保持静态 *)
 bb := 标号 pp&prime; 处的基本块;      (* bb 也是静态的 *)
&lt;涉及 bb 的计算&gt;")
      "直觉上说, " :mix "将动态的" :pp "与它能取的所有可能的值 (" (&cm :pp_0 (_ :pp $1) $..h)
      ") 比较, 并相对于查找的相应结果 (" (&cm (_ (Tt "bb") $0) (_ (Tt "bb") $1) $..h)
      ") 特化代码. 关键在于, 标号之间的选择是在运行时完成的, 但其值的范围可以在编译时知道.")
   (P "在" :mix "的剩余程序 (例如编译器) 中, 出现了与此等价的流程图 (许多嵌套的条件):"
      (CodeB "case pp of
         pp" (Sub "0") ": &lt; 相对于 bb" (Sub "0") " 特化的代码 &gt;
         pp" (Sub "1") ": &lt; 相对于 bb" (Sub "1") " 特化的代码 &gt;
         ...
         pp" (Sub "n") ": &lt; 相对于 bb" (Sub "n") " 特化的代码 &gt;
     end case")
      "事实上, 为了避免上面描述的" :mix "的平凡自应用, 利用" (Q "静态有界的值")
      "的窍门是必要的. 在更复杂的语言的部分求值器中, 这通常会在数个地方出现, 尽管在此我们只将这项技术应用于标号.")
   (P "这个窍门如此常见, 以至于它被命名为" (Em "窍门") " (The Trick).")
   (SSec "4.8.4" "重访即时转移压缩")
   (P "所生成的case语句的大小自然地依赖于" :pp "的值能够被近似得多好, 也就是可能的值的集合"
      (setE :pp_0 $..h (_ :pp $n)) "的大小. 只有当" :pp "能取值" (_ :pp $i) "时, 程序点" (_ :pp $i)
      "才应该在该集合中, 从而对case语句有所贡献. 现在我们处理一个重要的问题: " :pp " (它取自" :pending
      ") 能取哪些值? 第一个回答是: 出现在主体程序中的任何标号. 这个回答肯定是安全的, 但更小的集合也足够. "
      "既然我们将" :pending "初始化为" (setE (tu0 :pp_0 :vs_0)) ", 近似集合必须包含" :pp_0
      ", 它被假定为程序的第一个标号. 当" :mix "遇到剩余的if语句" (Code "if exp goto pp&prime; else pp&Prime;")
      "时, 算法添加分别包含" :pp^ "和" :pp^^ "的特化的程序点. 这蕴涵着, 出现在条件分支中的所有程序点" :pp^ "和"
      :pp^^ "也应该在近似" :pp "的集合中. 由于我们的简单转移压缩策略压缩所有其他的" :gotos
      ", 没有其他程序点需要出现在近似集合中.")
   (P "因此, 我们使用一个基本函数" (Code "find-blocks-in-pending") "来计算由那些能够出现在" :pending "中的程序点"
      :pp "标记的基本块的集合. 结果被存放于" (Code "blocks-in-pending") ". 当" :mix "从" :pending "取出程序点"
      :pp "并查找它时, 并不扫描整个程序, 只扫描" (Code "blocks-in-pending")
      ". (Romanenko给出了对于这个想法的第一个描述 " (Cites 227) ".)")
   (P "读者或许想要重新审视" (FigRef "4.4") "中的解释器和" (FigRef "4.8")
      "中所生成的编译器的结构, 以看出所生成的case语句对于" (Code "init") ", " (Code "cont") ", " (Code "jump")
      "中的每个程序点都包含一个分支, 它们要么是初始的 (" (Code "init") "), 要么是具有动态条件的条件跳转的目标 ("
      (Code "cont") ", " (Code "jump") ").")
   (P "解释器的15个标号中只有三个对case语句有所贡献, 其根本原因是转移压缩是即时进行的. 如果" :mix
      "生成了所有平凡的" :gotos "并在之后压缩它们, 那么许多特化的程序点, 即所有" :gotos
      "的目标 (而不仅仅是剩余条件的目标), 会在程序特化期间被添加到" :pending
      ". 这将意味着, 每个作为主体程序中某个" :gotos "的目标的程序点" :pp^ "都会在集合"
      (setE :pp_0 $..h (_ :pp $n)) "中. 即时压缩的这一优点初看起来肯定并不明显: 当" :mix
      "被自应用时, 产生更小的剩余程序.")
   (Sec "4.9" "绑定时间分析的粒度")
   (P "直到现在, 我们都假定绑定时间分析的任务是计算" (Em "一个") "在所有程序点都有效的划分. "
      "对于大多数小程序而言, 事实证明可以使用一个划分来分类变量在整个程序中的状态, 这是一个非常合理的假定. "
      "然而, 对于这种简化的BTA观点有一系列的反对意见.")
   (SSec "4.9.1" "逐点划分")
   (P "考虑以下程序片段, 其中初始划分是" SD ":"
      (CodeB "read (X Y);
init: X := X + 1;
      Y := Y - 1;
      goto cont;
cont: Y := 3;
next: ...")
      "显然, 同余的均匀划分不得不是" SD ", 但是 (仅从所示的片段判断) 更细致的划分" (Code "init") ": " SD ", "
      (Code "cont") ": " SD ", " (Code "next") ": " (tu0 $S $S) "将是安全的. 我们将这样的划分称为"
      (Em "逐点的") ".")
   (P "与计算均匀划分的最简单的绑定时间分析 (" (SecRef "4.4.6")
      ") 相对, 计算逐点划分的分析必须考虑程序的控制流. 构造该算法并不困难, 留作练习.")
   (P :mix "算法 (" (FigRef "4.7") ") 需要稍加扩展以处理逐点划分. 参数" :division "应该替换为"
      (Code "division-table") ", 并且每次从" :pending "取出特化的程序点" :ppvs "时, 相关的划分应该由"
      (Code "division = lookup(pp,division-table)")
      "计算. 我们曾声称, 为了从自应用得到好的结果, 使划分保持静态至关重要. 既然" :pp "是静态的 ("
      (SecRef "4.8.3") "), 使用逐点划分并不会破坏这一性质.")
   (SSec "4.9.2" "活跃和死亡的静态变量")
   (P "命令式语言的使用引入了一个严重的问题: 相对于死亡的静态数据的特化. 这个问题并非直接由自应用引起, 但它出现在每次对"
      (Q "非玩具程序") ", 即超过一定大小的程序的特化中. 考虑一个特化的程序点" :ppvs ", 其中像往常一样, " :vs
      "包含程序的那些静态的值. 其中一些静态值对于将在程序点" :pp
      "处执行的计算可能完全无关. 作为一个简单的例子, 考虑程序片段:"
      (CodeB "start: if &lt;动态条件&gt;
       then a := 1; &lt;使用 a 的命令&gt;; goto next
       else a := 2; &lt;使用 a 的命令&gt;; goto next
next:  &lt;不引用 a 的命令&gt;;")
      "就这个程序片段而言, 变量" :a "是静态的, 因此其值在" :vs
      "中, 尽管该值与进一步的计算完全无关. 不幸的后果是, 特化的程序点" (Code "(start, ...)") "有两个后继: "
      (Code "(next, ..1..)") "和" (Code "(next, ..2..)") ", 尽管为这两个后继生成的代码片段显然是相同的.")
   (P "幸运的是, 这个问题可以通过如下方式避免: 进行" (Em "活跃变量分析") " " (Cites 4)
      " 以识别哪些静态变量能够影响未来的计算或控制流, 并只相对于这样的变量特化程序点. 这个分析由基本函数"
      (Code "find-projections") "执行, 它在给定程序文本和划分时, 为每个能够出现在" :pending
      "中的程序点计算活跃静态变量的集合. 当" (Code "find-projections")
      "应用于解释器文本和相应的划分时, 结果是"
      (CodeB "(jump  Nextlabel Q)
(cont  Qtail Q)")
      "这表明, 当解释器的控制处于点" (Code "jump") "时, 将会被引用 (在被重新定义之前) 的静态变量只有"
      (Code "Nextlabel") "和" :Q ".")
   (P "在本章用作例子的程序中, 我们不需要计算" (SecRef "4.9.1")
      "所讨论的逐点划分, 但是将死亡的静态变量重新分类为动态对于成功特化较大的程序 (例如" :mix
      "自身) 而言是必不可少的. 我们从计算均匀划分开始, 而随后对于死亡变量的重新分类将均匀划分变换为逐点划分.")
   (SSec "4.9.3" "多变划分")
   (P "即便是逐点划分也可能被指责为过于严格, 即在变量的" $S "/" $D "状态不仅依赖于程序点, 而且依赖于程序点是"
      (Em "如何") "到达的情况下. 一个例子 (假定初始划分为" SD "):"
      (CodeB "read (X Y);
init: if Y > 42 goto xsd else dyn
dyn:  X := Y;
      goto xsd;
xsd:  X := X + 17;
      ...")
      "同余的逐点划分不得不裁定" (Code "xsd") ": " DD ". 一个" (Em "多变划分") "为每个标号指派划分的"
      (Em "集合") ". 对于上面的程序, 一个同余的多变划分将是: " (Code "init") ": " (setE SD) ", "
      (Code "dyn") ": " (setE DD) ", " (Code "xsd") ": " (setE SD DD) ". 不是多变的划分称为" (Em "单变的") ".")
   (P "计算多变划分并不困难, 但是" :mix "应该如何利用这些更细致的信息呢? 在为" :ppvs "生成代码时, 存在" :pp
      "的一集可能的划分可供选择. 除非" :ppvs "是初始的特化的程序点, 否则存在" (tu0 (_ :pp $1) (_ :vs $1)) "使得"
      (&in (tu0 :pp :vs) (app (Tt "successors") (tu0 (_ :pp $1) (_ :vs $1)))) ", 并且" :vs "的恰当划分依赖于用于"
      (_ :vs $1) "的划分. 追踪划分的一种方式是扩展特化的程序点的定义, 使之包含一个划分成分. 然后, 通过采用"
      (SecRef "4.8.3") "的窍门, 在自应用时划分将是静态的 (保证好的结果).")
   (P "一种诱人的替代做法是在部分求值之前变换源程序, 将那些具有多于一个可能划分的块加以复制. 上面的例子被变换为:"
      (CodeB "read (X Y);
init:  if Y > 42 goto xsd-s else dyn
dyn:   X := Y;
       goto xsd-d;
xsd-s: X := X + 17;
       ...
xsd-d: X := X + 17;
       ...")
      "这种复制否则也会在特化期间由" :mix "自身完成, 因此预变换并未引入" (Q "额外的")
      "代码重复. 这个变换可以被视为源程序相对于绑定时间信息的特化, 而其主要优点在于" :mix
      "算法保持简单 (也就是说, 不需要修改).")
   (P "在本章的程序中 (包括" :mix "自身), 我们没有需要多变划分. "
      "函数, 过程和子例程的缺席并不鼓励那种一段代码可以用于许多不同上下文的模块化编程风格, 而这消除了对于多变性的许多需求. "
      "之后的章节将包含自然地出现对于多变划分的需求的例子.")
   (Sec "4.10" "mix的性能概览")
   (P "以下是" :mix "的一个初步版本的一些程序大小和运行时间. " :int "是" (FigRef "4.4") "的Turing解释器, "
      :source "是" (FigRef "4.3") "的Turing程序, 而" :target "是将" :source "从Turing语言编译到我们的语言" :L
      "的结果 (" (FigRef "4.5") "). 运行时间以Sun 3/50的cpu秒度量, 使用Chez Scheme, 并包含垃圾回收.")
   (BT
    (Row (Em "程序") (Em "大小 (行数)") (Em "比率") (Em "大小 (字节)") (Em "比率"))
    (NumRow (Code "source") "4" "" "57" "")
    (NumRow (Code "target") "7" "1.75" "265" "4.6")
    (NumRow (Code "int") "31" "" "1.1 K" "")
    (NumRow (Code "compiler") "60" "1.94" "4.5 K" "4.1")
    (NumRow (Code "mix") "65" "" "2.8 K" "")
    (NumRow (Code "compiler generator") "126" "1.94" "15.0 K" "5.4"))
   (P)
   (let ()
     (define (Two l r1 t1 r2 t2 ratio)
       (list (NumRow (: l $= r1) t1 "")
             (NumRow (: (Mphantom l) $= r2) t2 ratio)))
     (apply BT
            (Row (Em "运行") (Em "时间") (Em "比率"))
            (append
             (Two (Tt "output") (Run :int :L :source (Tt "data")) "0.085"
                  (Run1 :target :L (Tt "data")) "0.010" "8.5")
             (Two :target (Run :mix :L :int :source) "2.63" (Run1 :compiler :L :source) "0.27" "9.7")
             (Two :compiler (Run :mix :L :mix :int) "28.90" (Run1 :cogen :L :int) "3.37" "8.6")
             (Two :cogen (Run :mix :L :mix :mix) "59.30" (Run1 :cogen :L :mix) "7.13" "8.3"))))
   (Sec "4.11" "总结和更抽象的视角")
   (P "本章讨论了流程图语言的可自应用的部分求值. 尽管这个语言很简单, 我们将看到这里引入的几乎所有概念"
      "对于更复杂的语言的部分求值也是核心的: 函数式语言, 逻辑编程语言, 具有递归过程的命令式语言等. "
      "此外, 本质上相同的方法就足以对这些看似相当不同的语言进行部分求值.")
   (Hd "程序特化的本质")
   (P "前面的几节有意写得具体而详细. 现在, 作为更复杂的语言的部分求值的准备, "
      "我们将所涉及的想法提炼至其本质的核心.")
   (P "几乎所有的编程语言都涉及某种形式的" (Em "状态") ", 它可以是流程图语言中的序对" (tu0 $pp (It "store"))
      "; 或者函数式语言中的" (tu0 (It "fname") (It "environment")) ", 其中" (It "fname")
      "是当前正被求值的函数的名字, 而" (It "environment") "将实际参数绑定至其值; 或者Prolog中的"
      (tu0 (It "pname") (It "argumentlist")) ", 其中" (It "pname") "是当前过程 (谓词) 的名字, 而"
      (It "argumentlist") "是项的列表, 可能包含未实例化的 (自由) 变量.")
   (P "同样核心的是" (Em "状态转移") "的概念, 它由" :gotos
      ", 函数调用或谓词调用产生. 每一个都改变状态和控制点, 符号化地描述为"
      (MB (&rArr (tu0 $pp $v) (tu0 $pp^ $v^)) ",")
      "其中" (&cm $pp $pp^) "是控制点 {译注: 原文此处写作" (&cm $p (Prime $p)) ", 应为笔误.}, 而"
      (&cm $v $v^) "是诸如存储或参数列表这样的数据.")
   (P "设存在一种方式将数据值" $v "分解为静态和动态部分而不丢失信息. 这样一种" (Em "数据划分")
      "可以被视为函数的三元组" (tu0 $stat $dyn $pair) ", 其中每个函数将数据值的集合" $V
      "映射至自身. 分解和重组而不丢失信息的能力可由三个等式表达:"
      (MB (eqn* ((appl $pair (app $stat $v) (app $dyn $v)) $= $v)
                ((app $stat (appl $pair $v_s $v_d)) $= $v_s)
                ((app $dyn (appl $pair $v_s $v_d)) $= $v_d))))
   (P (Em "评注. ") "在本章中, 划分由" $S "-" $D "向量指定, 例如" (: $S $D $S $D) "指定了" (&= $V (^ $D $4))
      "的划分, 其中" (&= (appl $pair (tu0 $a $c) (tu0 $b $d)) (tu0 $a $b $c $d)) ", "
      (&= (app $stat (tu0 $a $b $c $d)) (tu0 $a $c)) ", 而" (&= (app $dyn (tu0 $a $b $c $d)) (tu0 $b $d))
      ". 更一般地, 如本章所用的离线特化器将使用单一的预先定义的划分, "
      "而在线特化器将更动态地决定静态和动态投影.")
   (P "使用划分, 转移可以被分解为:"
      (MB (&= (&rArr (tu0 $pp $v) (tu0 $pp^ $v^))
              (&rArr (tu0 $pp (appl $pair $v_s $v_d)) (tu0 $pp^ (appl $pair $v_s^ $v_d^)))))
      "通过重新结合, 这个转移可以被特化, 得到"
      (MB (&rArr (tu0 (tu0 $pp $v_s) $v_d) (tu0 (tu0 $pp^ $v_s^) $v_d^)))
      "这也是一个转移, 但具有" (Em "特化的控制点") (tu0 $pp $v_s) "和" (tu0 $pp^ $v_s^)
      ", 每个都并入了一些静态数据. 运行时数据是" (&cm $v_d $v_d^) ", 即动态投影的结果.")
   (Hd "重访基本概念")
   (P "剩余代码生成相当于找出在句法上指定从" $v_d "到" $v_d^ "的转移的命令, 或者函数调用, 或者过程调用. 如果"
      (&= $v_d $v_d^) ", 那么" (Em "转移压缩") "或许是可能的, 因为除了至多一次控制转移之外, "
      "不需要生成任何剩余代码. (对于流程图而言, 如果从" $pp
      "开始的基本块不包含动态表达式或命令, 这就会发生.) 最后, 我们已经看到代码生成需要同余条件. "
      "在当前的上下文中, 这变为: 在每个转移中, " $v_s^ "必须由" $v_s "函数式地决定.")
   (Sec "4.12" "练习")
   ((Ex "4.1")
    "编写一个程序并选择一个划分, 使得没有转移压缩的部分求值终止, 而带有即时转移压缩 (如本章所描述的那样) 的部分求值陷入循环.")
   ((Ex "4.2")
    "这个练习的目的是研究对于流程图语言的某些扩展会使部分求值复杂化到何种程度. "
    "对于每个构造, 分析可能的问题, 并展示特化时的计算和代码生成."
    (Ol
     (Li "for循环,")
     (Li "while循环,")
     (Li "case/switch条件,")
     (Li "计算的" :gotos ", " (Code "cgoto") " " (Nt "Expr") ", 其中" (Rm "Expr") "求值为一个自然数 (=一个标号),")
     (Li (Code "gosub ... return") "."))
    "上面的构造中有哪个会使绑定时间分析复杂化吗?")
   ((Ex "4.3")
    (SecRef "4.2.2") "的末尾提到, mix可以生成低级语言的剩余程序, 例如机器代码."
    (Ol
     (Li "为生成机器代码的mix写出mix等式.")
     (Li "二村投影仍然成立吗?")
     (Li "对于编译器生成有什么后果?")))
   ((Ex "4.4")
    "考虑" (FigRef "4.5") "中mix生成的程序. 该程序在两个方面是次优的; "
    "讨论如何修订部分求值策略, 以在这个特定的例子中得到最优的剩余程序."
    (Ol
     (Li "同一个条件语句出现了两次.")
     (Li "对于变量" :Left "的赋值对最终的答案没有贡献."))
    "所提议的修订会有任何不利的影响吗?")
   ((Ex "4.5")
    "相对于以下程序特化Turing解释器:"
    (CodeB "0: if B goto 3
1: right
2: goto 0
3: write 1
4: if B goto 7
5: left
6: goto 4
7: write 1"))
   ((Ex "4.6")
    "本章所呈现的mix等式和二村投影掩盖了这样的事实, 即 (这里的) 部分求值由一个绑定时间分析阶段和一个特化阶段构成. "
    "精化mix等式和二村投影, 以反映这种两阶段的方法.")
   ((Ex "4.7")
    "相对于程序" :p "特化Turing解释器 (" (FigRef "4.4") ") 对于所有的Turing程序" :p "都会终止吗?")
   ((Ex "4.8")
    "使用" (SecRef "4.4.6") "的算法确定Turing解释器的一个同余的划分, 其中输入变量" (Code "(Q, Right)") "的划分是"
    (Ol
     (Li SD ",")
     (Li (tu0 $D $S) ".")))
   ((Ex "4.9")
    "编写一个计算逐点划分的绑定时间分析算法.")
   ((Ex "4.10")
    "编写一个计算多变划分的绑定时间分析算法.")
   ((Ex "4.11")
    (SecRef "4.4.6") "的绑定时间分析算法在实践中不太可能非常高效. 构造一个完成同样工作的高效算法.")
   ))
