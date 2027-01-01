#lang racket
(provide planner_p14)
(require "planner_defs.rkt")
;code block with superscripts
(define (Cbx . x*)
  (apply CodeB (map (lambda (x) (if (string? x) (escape x) x)) x*)))
(define s0 (Sup "0"))
(define s1 (Sup "1"))
(define s2 (Sup "2"))
(define s3 (Sup "3"))
(define s4 (Sup "4"))
(define (xi i) (Cx "x" (Sub i)))
(define (yi i) (Cx "y" (Sub i)))
;terms in the figures, without the background of code
(define (Fx . x*)
  (apply Span #:attr* '((style "font-family: monospace")) x*))
;tree edges, shortened by the radius of the nodes
(define ((edge r) x1 y1 x2 y2)
  (define d (sqrt (+ (sqr (- x2 x1)) (sqr (- y2 y1)))))
  (define dx (* r (/ (- x2 x1) d)))
  (define dy (* r (/ (- y2 y1) d)))
  (:seg (+ x1 dx) (+ y1 dy) (- x2 dx) (- y2 dy) #:arrow? #t))
;an edge leading to no node: an arrow followed by a dashed line
(define ((stub r) x1 y1 x2 y2 x3 y3)
  (define d (sqrt (+ (sqr (- x2 x1)) (sqr (- y2 y1)))))
  `(g ()
      ,(:seg (+ x1 (* r (/ (- x2 x1) d))) (+ y1 (* r (/ (- y2 y1) d))) x2 y2 #:arrow? #t)
      ,(:seg x2 y2 x3 y3 #:dashed? #t)))
(define complete-tree
  (let ((e (edge 11)) (s (stub 11)))
    (define (leaf x)
      (list (s x 240 (- x 20) 292 (- x 32) 324)
            (s x 240 (+ x 20) 292 (+ x 32) 324)))
    (apply
     diagram #:scale 0.9 690 340
     `(,(:label 330 14 "输入")
       ,(:math 352 34 #:w 20 (Fx "x"))
       ,(:circ 330 42 #:r 11)
       ,(:circ 200 135 #:r 11) ,(:circ 460 135 #:r 11)
       ,(:circ 140 240 #:r 11) ,(:circ 260 240 #:r 11)
       ,(:circ 400 240 #:r 11) ,(:circ 520 240 #:r 11)
       ,(e 330 42 200 135) ,(e 330 42 460 135)
       ,(e 200 135 140 240) ,(e 200 135 260 240)
       ,(e 460 135 400 240) ,(e 460 135 520 240)
       ,(:math 252 82 #:w 20 $L) ,(:math 408 82 #:w 20 $R)
       ,(:math 157 184 #:w 20 $L) ,(:math 244 184 #:w 20 $R)
       ,(:math 417 184 #:w 20 $L) ,(:math 504 184 #:w 20 $R)
       ,(:math 182 120 #:w 60 #:anchor "end" (Fx "(L x)"))
       ,(:math 478 120 #:w 60 #:anchor "start" (Fx "(R x)"))
       ,(:math 144 217 #:w 70 #:anchor "end" #:size 11 (Fx "(L" s2 " x)"))
       ,(:math 268 219 #:w 90 #:anchor "start" #:size 11 (Fx "(R (L x))"))
       ,(:math 392 219 #:w 90 #:anchor "end" #:size 11 (Fx "(L (R x))"))
       ,(:math 528 219 #:w 70 #:anchor "start" #:size 11 (Fx "(R" s2 " x)"))
       ,@(append-map leaf '(140 260 400 520))
       ,(:seg 5 200 685 200 #:dashed? #t)
       ,(:seg 5 274 685 274 #:dashed? #t)
       ,(:math 10 217 #:w 120 #:size 14 #:anchor "start" "谓词" $Q "至多对")
       ,(:math 10 238 #:w 120 #:size 14 #:anchor "start" "第2层的一个")
       ,(:math 10 259 #:w 120 #:size 14 #:anchor "start" "节点为真.")
       ,(:math 575 226 #:w 110 #:size 14 #:anchor "start" "谓词" $P "只对第2层")
       ,(:math 575 248 #:w 110 #:size 14 #:anchor "start" "的节点为真.")))))
(define planner_p14
  (list
   (Ch "8" "再论比较图式学")
   (P "{译注: 目录中本章题为" (Q "Theoretical Foundations") " (理论基础).}")
   (Center (B "摘要"))
   (P "图式是其中某些函数符号未解释的程序. 在本章中, 我们比较各类图式, 其中某些函数符号被施加了各种各样的约束. "
      "所比较的图式类包括程序图式, 递归图式, 回溯图式和并行图式.")
   (Sec "8.1" "分析理论")
   (SSec "8.1.1" "图式的类")
   (SSec "8.1.1.1" "递归图式")
   (P "以下是我与Mike Paterson所做的一些工作的非正式进展报告. John L. White提出了重要的建议和更正. "
      "递归图式比程序图式更强大这一结果是作为1969年春的一个学期项目得到的. 这里不给出严格的证明, 而只是指出证明会如何进行. "
      "程序图式是具有未解释的函数符号和谓词符号的非递归过程. 我们将用大写字母来表示未解释的符号. "
      "我们假定在每个计算域中都有一个特异元素, 记作" (C "false") ", 并且计算域的所有其他元素在条件表达式中都被当作真. "
      "因此我们无需区分谓词和其他函数. 程序图式中的迭代由" (C "REPEAT") "循环来执行. repeat的定义使得"
      (C "(repeat <body>)") "将会重复执行" (C "<body>") ", 直到遇到一个" (C "(return <values>)")
      "语句, 此时控制带着所指明的值转移到最小的外围块之外. 块可以被赋予名字, 而函数" (C "(exit <name> <values>)")
      "将使控制带着适当的值离开具有该名字的块. 容易看出, 任何Paterson意义上的程序图式都可以用"
      (C "REPEAT") "和" (C "EXIT") "写出, 而不使用" (C "GO") ". 使用" (C "REPEAT") "和" (C "EXIT")
      "来编写迭代计算有一个好处, 即所有的循环都必然是嵌套的. 我们将允许图式使用有限数目的特异对象, "
      "它们可以由二元谓词" (C "IS") "来测试. 例如, " (C "(is x \"hello\")") "为真仅当" (C "x") "是特异常量"
      (C "\"hello\"") ". 函数从左到右求值其参数.")
   (P "以下是程序图式的一个例子:")
   (Cb "
(g x) =
  (repeat ((y <- x))
    ;\"y is a a register of the program schema g which is
      initialized to the value of the argument x\"
    (if (or (P x) (is x \"dolly\")) then (return y))
    (x <- (L y))
    (y <- (R (R y))))
")
   (P "程序图式的BNF句法如下:")
   (Cb "
program ::= <term>
term ::= <block>
       | <repeat>
       | <again>
       | <exit>
       | (if <term> then <terms> else <terms>)
       | <assignment>
       | false
       | <literal-string>
       | <identifier>
       | <function-call>
block ::= (block <body>)
assignment ::= (<identifier> \"<-\" <term>)
repeat ::= (repeat <body>)
function-call ::= (<uninterpreted-function> <arguments>)
                | (is <term> <term>)
                | (call
                    (<uninterpreted-function> <arguments>)
                    <function>)
again ::= (again) | (again <name>)
exit ::= (exit <name> <terms>) | (return <terms>)
body ::= <name> <declaration> <terms>
       | <declaration> <terms>
terms ::= <term> | <term> <terms>
declaration ::= (<identifiers>)
arguments ::= | <terms>
identifiers ::= | <identifier> <identifiers>
")
   (P "{译注: 原文在" (C "term") "的" (C "<exit>") "之后漏掉了" (C "|") ".}")
   (P "递归图式是允许递归地调用自身或其他递归图式的程序图式. 以下是递归图式" (C "k") "的一个例子, 它由一集递归方程定义:")
   (Cb "
(k x) = (if (P x)
          then x
          else (C (k x) (m (R x))))

(m y) = (if (P (R y))
          then (L y)
          else (C (m (L y)) (k (k y))))
")
   (P "{译注: 第二个方程的最后一行原文写作" (C "(C (m (l y)) (k (k x)))") ", 其中的" (C "l") "和" (C "x") "应为笔误.}")
   (P "对于任何由一集递归方程定义的递归图式, 我们都可以构造一个等价的递归图式, 其只有一个方程, "
      "以及一个额外的参数来说明正在模拟的是哪一个方程. 这之所以可能, 是因为我们允许递归图式使用有限数目的特异常量, "
      "以及测试这些常量的谓词. 以下是一个使用已解释的常量符号" (C "true") "和" (C "false") "的递归图式的例子.")
   (Cb "
(f x) = (if (P x)
          then
            (if (Q x)
              then true
              else false)
         elseif (f (L x))
          then true
          else (f (R x)))
")
   (SSec "8.1.1.1.1" "与程序图式的比较")
   (P "事实上, 上面的递归图式不等价于任何程序图式. 所谓等价, 我们的意思是对于函数" (C* "P" "Q" "L") "和" (C "R")
      "的所有解释, 两个图式必须都不终止, 或者都必须返回相同的值. 我们经常取未解释的项的集合作为我们的解释域. "
      "在上面的情形中, 解释域是" (C* "x" "(L x)" "(R x)" "(L (L x))" "(L (R x))" "(R (L x))") "等等. 函数字母"
      (C "L") "和" (C "R") "被解释为" (C "l") "和" (C "r") ", 其中:")
   (Indent
    (P (C "(l y)") "定义为项" (C "(L y)"))
    (P (C "(r y)") "是项" (C "(R y)")))
   (P "因此" (C "(l (R (L x)))") "是项" (C "(L (R (L x)))")
      ". 两个图式等价, 当且仅当它们在项的论域上定义了相同的函数.")
   ((theorem) "上面定义的函数" (C "f") "不等价于任何程序图式.")
   ((proof)
    "考虑以下这类解释" (C "{I n}") ", 其中" $n "是非负整数: 解释域是可以由未定元" (C "x") "和谓词字母" (C "L") "和" (C "R")
    "构造出来的项的集合. {译注: " (C "L") "和" (C "R") "应为函数字母.} 谓词" (C "Q") "被解释为一个值域为" (C "{true false}")
    "的函数" (C "q") ". 谓词" (C "P") "被解释为函数" (C "p") ":"
    (Indent
     (P (Cx "(p (h" (Sub "0") " ...(h" (Sub "m") " x)...))") " = " (C "true") ", 若" (&= $m $n))
     (P (Cx "(p (h" (Sub "0") " ...(h" (Sub "m") " x)...))") " = " (C "false") ", 否则"))
    "其中每个" (Cx "h" (Sub "i")) " (" (Q "以" (C "i") "为下标的" (C "h")) ") 是" (C "R") "的解释或者" (C "L")
    "的解释, 并且至多存在一条路径使得"
    (Indent
     (P (Cx "(q (h" (Sub "0") "...(h" (Sub "n") " x)...))") " = " (C "true")))
    "{译注: 按照图与下文, 第" $n "层的项由" $n "次函数应用构成, 故这里的下标应从1开始.} "
    (C "{I n}") "的论域是可以由未定元" (C "x") "和函数" (C "L") "和" (C "R") "构造出来的所有项的集合. "
    "我们将要证明, 对于任何程序图式" $P ", 我们都可以找到一个整数" $t ", 使得" $P "与递归图式" (C "f")
    "至少在类" (C "{I n}") "的一个成员上没有定义相同的函数. 在解释" (C "{I 3}") "中, 我们有以下的" $L "-" $R
    "树 (其中每个节点都是" (C "{I 3}") "的论域中的一个项):"
    (Cb "
{x
  {(L x)
    {(L (L x))
      {(L (L (L x)))}
      {(R (L (L x)))}}
    {(R (L x))
      {(L (R (L x)))}
      {(R (R (L x)))}}}
  {(R x)
    {(L (R x))
      {(L (L (R x)))}
      {(R (L (R x)))}}
    {(R (R x))
      {(L (R (R x)))}
      {(R (R (R x)))}}}}
")
    (Fig complete-tree (C "{I 2}") "的完全" $L "-" $R "树")
    "函数" (C "p") "只在最右端 (即底端) 的节点上为真, 而" (C "q") "至多在一个最右端 (底端) 的节点上为真. "
    "我们将把程序图式" $P "在其计算中的某一点处的状态定义为" $P "的寄存器的内容连同" $P "接下来将要执行的语句. "
    "在解释" $I "之下" $P "的两个状态" $S_1 "和" $S_2 "将被称为" (Em "等价的") ", 如果" $P "从" $S_1 "启动时与从" $S_2
    "启动时执行完全相同的指令序列. 我们将把一个程序图式的语句数目定义为该程序图式的文本中左括号的总数. 设我们有一个程序图式"
    $P ", 具有" $s "个语句和" $k "个寄存器. 在解释" (C "{I n}") "中, 程序图式" $P "至多有"
    (&d* $s (^ (@+ $n $2) $k)) "个状态的等价类. {译注: 原文写作" (C "s*((n+2)¬k)") ", 并说明" (C "¬")
    "是指数函数.} (直觉上说, 该图式唯一能做的事情就是将它的" $k "个寄存器中的每一个都朝着" $L "-" $R
    "树的底端倒计数, 并测试其中的每一个以查看它是否到达了底端.) 然而, 一个程序图式至少需要" (^ $2 $n) "步来检查" (C "q")
    "是否在第" $n "层的各个节点上为真. 但是在" (^ $2 $n) "步之后, " $P "必定处于无限循环之中, 因为它将会以同一个状态的等价类到达"
    $L "-" $R "树的两个不同节点. 为了稍微换一个角度来看待这件事, 请看状态的等价类的序列. 如果该序列重复, 那么程序图式处于无限循环之中. "
    "但是程序图式必须寻找并测试所有" (^ $2 $n) "个终端节点, 然后停机. 因此, 程序图式至少需要" (^ $2 $n) "个等价类.")
   ((theorem)
    (B "[单实例定理]") " 定义了函数形式" (C "f") "的单个递归图式方程可以被变换为一个等价的程序图式, 如果形式" (C "f")
    "在该函数的定义中只出现一次.")
   ((proof)
    "定义" (Cx "(F" (Sup "n") " x)") "为" (C "F") "应用于某个参数" (C "x") $n "次."
    (Indent
     (P (Cx "(F" s0 " x) = x"))
     (P (Cx "(F" (Sup "n+1") " x) = (F (F" (Sup "n") " x))")))
    "例如, " (Cx "(F" s1 " x)") "是" (C "(F x)") ", 而" (Cx "(F" s2 " x)") "是" (C "(F (F x))") "."
    (P "设" (C "f") "的定义具有形式")
    (Cb "
(f k) = if {alpha k}
          then {beta k}
          else {gamma (f {delta k}) k}
")
    "其中" (C "{alpha k}") "是在对" (C "f") "的递归调用之前被求值的表达式, " (C "{beta k}") "是在没有对" (C "f")
    "的递归调用时被求值的表达式, 而" (C "{gamma (f {delta k}) k}") "是对" (C "f") "进行递归调用时的值. 读者可以查看也可以不查看以下的树, 它展示了部分展开的"
    (C "f") ":"
    (Cbx "(if {alpha {delta" s0 " k}}
  then
    {beta {delta" s0 " k}}
  else
    {gamma
      (if {alpha {delta" s1 " k}}
        then
          {beta {delta" s1 " k}}
        else
          {gamma
            (if {alpha {delta" s2 " k}}
              then
                {beta {delta" s2 " k}}
              else
                ...)
            {delta" s1 " k}})
      {delta" s0 " k}})")
    "函数" (C "f") "可以重写如下:"
    (Cb "
(f k) =
  (block ((m <- k) n i j)
    ;\"m, n, i, and j are registers of the program schema f; m is
      initialized to the value of k\"
    (repeat ()
      (if {alpha m} then (return))
      (m <- {delta m}))
    (i <- k)
    (n <- {beta m})
    (repeat ((i <- k) (n <- k))
      (if {alpha i}
        then
          (exit f n))
      (i <- {delta i})
      (repeat ((j <- i) (m <- k))
        (if {alpha j} then (return))
        (j <- {delta j})
        (m <- {delta m}))
      (n <- {gamma n m})))
")
    "{译注: 第二个循环的声明中的" (C "(n <- k)") "会使前面算出的" (C "{beta m}") "失效, 应当去掉; 最内层循环的声明中的"
    (C "(m <- k)") "则应理解为对外层的" (C "m") "赋值, 而不是引入新的寄存器, 否则循环之后的" (C "{gamma n m}")
    "得不到所要的" (C "m") ". 下面带注释的版本亦然.}"
    (P "我们想要重复" (C "f") "的迭代定义, 并给出注释. 出现在" (C "[") "和" (C "]")
       "之中的表达式是一个意图, 每当控制经过该表达式时, 它都被预期为真. 为了理解图式" (C "f")
       ", 没有必要理解这些意图. 事实上, 许多读者也许宁愿不去阅读这些意图. 意图函数" (C* "fa" "fc") "和" (C "fd")
       "分别意在表达循环" (C* "a" "c") "和" (C "d") "中所发生的事情.")
    (Cb "
(f k) =
  (block ((m <- k) n i j)
    ;\"m, n, i, and j are registers of the program schema f; m is
      initialized to the value of k\"
    (repeat a ()
      (if {alpha m} then (exit a))
      (m <- {delta m}))
    [define (fa m) = if {alpha m} then m else (fa {delta m})]
    [(m = (fa k)) ;\"It is our intent that m be equal to (fa k) at
                    this point.  It can be shown by induction that
                    this intention is always realized.\"]
    (i <- k)
    (n <- {beta m})
    (repeat c ((i <- k) (n <- k))
      (if {alpha i}
        then
          [(f k) = (fc {beta (fa k)} k) = n]
          (exit f n))
      [n = (f i)]
      [define (fd n m j) =
         if {alpha j}
           then {gamma n m}
           else (fd n {delta m} {delta j})]
      [define (fc n i) =
         if {alpha i}
           then n
           else (fc (fd n k {delta i}) {delta i})]
      [n = (fd {beta (fa k)} k i)]
      (i <- {delta i})
      (repeat d ((j <- i) (m <- k))
        (if {alpha j} then (exit d))
        (j <- {delta j})
        (m <- {delta m}))
      (n <- {gamma n m})
      [n = (f m)]))
")
    "{译注: 这里改正了意图中的三处笔误: 原文" (C "fa") "的定义以" (C "else {delta m}") "结尾, 漏掉了递归调用; "
    (C "(fc {beta (fa k)} k)") "写作" (C "(fc {delta (fa k)} k)") "; " (C "fc") "的定义中的" (C "(fd n k {delta i})")
    "写作" (C "(fd n k i)") ". 此外, 循环" (C "c") "中的意图" (C "[n = (f i)]") "和" (C "[n = (fd {beta (fa k)} k i)]")
    "一般也不成立, 这里照录.}")
   (SSec "8.1.1.1.2" "编译")
   (P "我们可以将程序图式和递归图式看作以项的全域作为数据空间进行操作的自动机. 有限状态图式自动机在有限状态控制结构之下操作, "
      "使用有限数目的寄存器, 其中每个寄存器都可以存放一个项. 作为原始操作, 自动机被允许通过将一个函数应用于存储在其寄存器中的项来创建一个项, "
      "然后将结果存储回一个寄存器. 此外, 自动机被允许使用有限数目的原始谓词来测试其寄存器的内容. "
      "有限状态图式自动机的类以显然的方式等价于程序图式的类. 程序图式可以被视为在经过适当的编译之后由一个有限状态图式自动机执行. "
      "下推图式自动机定义为带有一个下推栈的有限状态图式自动机. 此外, 下推图式自动机被允许使用有限数目的特异常量作为项, "
      "以及测试这些特异常量的谓词. 我们将研究这些机器与图式之间的关系. 适当的等价种类是允许副作用的那一种. "
      "两个图式将被称为是副作用等价的, 如果它们对于所有解释 (包括那些涉及副作用的解释) 都是相同的函数. "
      "一个未解释的函数在被求值时, 可能会作为副作用而改变任何未解释的函数的定义. 例如, 下面的图式"
      (C "j1") "和" (C "j2") "不是副作用等价的.")
   (Cb "
(j1 x) = if (P x)
           then x
           else (j1 (p1 (G x) (G x)))

(p1 x y) = x

(j2 x) = if (P x)
           then x
           else (j2 (G x))
")
   (P "副作用图式的自由解释是这样的解释, 其中每个未解释的函数符号都被解释为这样的函数, "
      "它求值为在计算中先前已被求值的所有原始项的列表. 例如, " (C "j2") "的副作用行动记录树是")
   (Cbx "if (P x)
  then {x +(P x)}
  else
    if (P (G x))
      then {(G x) +(P (G x)) (G x) -(P x)}
      else
        if (P (G" s2 " x))
          then {(G" s2 " x) +(P (G" s2 " x)) (G" s2 " x) -(P (G x)) (G x) -(P x)}
          else...")
   (P "另一方面, " (C "j1") "的副作用行动记录树是:")
   (Cbx "if (P x)
  then {x +(P x)}
  else
    if (P (G x))
      then {(G x) +(P (G x)) (G x) (G x) -(P x)}
      else
        if (P (G" s2 " x))
          then {(G" s2 " x) +(P (G" s2 " x)) (G" s2 " x) (G" s2 " x) -(P (G x)) (G x) (G x) -(P x)}
          else...")
   (P "因此" (C "j1") "和" (C "j2") "不是副作用等价的.")
   ((theorem) "程序图式的副作用等价是可判定的.")
   ((proof)
    "证明通过树的展开进行. 两个程序图式是副作用等价的, 当且仅当对于其中一个图式的每条执行路径, "
    "另一个图式都有一条执行路径, 其中未解释的函数以完全相同的次序被调用. 给定一个图式中的一个循环, 该循环是否能够嵌入另一个图式是可判定的.")
   (P (B "猜想.") " 递归图式的副作用等价可以通过树的展开来判定.")
   (P "如果这个猜想是正确的, 那么我们就可以为编译器附上一个后处理器, 由它来判定编译后的代码是否与源代码副作用等价.")
   (P "程序图式自动机的BNF句法如下:")
   (Cb "
program ::= <command>
command ::= <block>
          | <repeat>
          | <again>
          | <exit>
          | <push>
          | <pop>
          | <conditional>
          | <function-call>
value ::= false | <identifier> | <literal-string>
values ::= <value> | <value> <values>
pop ::= (pop) | (pop <identifier>)
exit ::= (exit <name> <values>) | (return <values>)
conditional ::= (iftrue <commands> else <commands>)
              | (ifempty <commands> else <commands>)
again ::= (again) | (again <name>)
push ::= (push) | (push <value>)
block ::= (block <body>)
repeat ::= (repeat <body>)
function-call ::= (call
                    <number-of-args>
                    <uninterpreted-function>)
                | (call
                    <number-of-args>
                    <uninterpreted-function>
                    (<identifiers>)
                    <commands>)
                | (call 2 is)
identifiers ::= | <identifier> <identifiers>
body ::= <name> <declaration> <commands>
       | <declaration> <commands>
declaration ::= (<declarers>)
declarers ::= | (<identifier> <value>) <declarers>
")
   (P "{译注: 原文" (C "value") "中的" (C "<identifier>") "和" (C "declaration") "中的" (C "<declarers>")
      "漏掉了尖括号. 文法也没有给出" (C "<commands>") "的产生式, 它应该是" (C "<command>") "的序列. "
      "以下几个构造原文没有解释, 其含义是从后面的例子推断出来的: " (C "iftrue") "检测的是栈顶的值, 所以没有写出条件, "
      "并且它不弹出这个值, 因而两个分支往往都以" (C "(pop)") "开始; " (C "ifempty") "检测栈是否为空; 不带参数的" (C "(push)")
      "复制栈顶元素. 后面的例子与这个文法也不完全相符: " (C "(return 1)") "中的" (C "1")
      "应当是要返回的栈上结果的数目, 而不是" (C "<value>") "; " (C "ifempty") "可以省略" (C "else")
      "部分; 命令" (C "terminate") "没有列入文法.}")
   (P "上面的句法中有少数不太显然的构造. 表达式" (C "(pop <identifier>)")
      "从栈中移除顶端元素, 并使其成为该标识符的新值. 函数的参数在栈上传递, 而结果也在栈上返回.")
   ((theorem)
    (B "[编译定理]") " 对于每个递归图式, 都存在一个副作用等价的下推图式自动机.")
   ((proof)
    "我们将展示如何编译下面定义的图式" (C "f") ":"
    (Cb "
(f x) =
  (block ((y <- (H x)))
    ;\"y is a new local which is initialized to (H x)\"
    (if (P x)
      then (K x y)
     elseif (and y (P (f x)))
      then (K y x)
      else (G (K y x) y)))
")
    "编译后的形式是"
    (Cb "
(f x) =
  (block ((y false))
    (push x)
    (call 1 H)
    (pop y)
    (push x)
    (call 1 P)
    (iftrue
      (pop)
      (push x)
      (push y)
      (call 2 K)
      (return 1)
     else
      (pop)
      (push y)
      (iftrue
        (pop)
        (push x)
        (call 1 f)
        (call 1 P)
        (iftrue
          (pop)
          (push y)
          (push x)
          (call 2 K)
          (return 1)
         else
          (pop))
       else
        (push y)
        (push x)
        (call 2 K)
        (push)
        (push y)
        (call 2 G)
        (return 1))))
")
    "{译注: 原文将其中一处" (C "(call 1 P)") "写作" (C "(call 1 p)") ", 一处" (C "(call 2 K)") "写作" (C "(call 2 k)")
    ". 此外, 按照源图式, 当" (C "(P (f x))") "为假时也应执行最后计算" (C "(G (K y x) y)") "的那一段, 而这里的嵌套方式做不到这一点; "
    "这一段应当放在第二个" (C "iftrue") "之后, 而该" (C "iftrue") "的" (C "else") "部分只含" (C "(pop)") ".}")
   (SSec "8.1.1.1.3" "带重置的图式")
   (P "标签可以被认为是在每个活动层次上被绑定的标识符. 通过将活动作为参数传递, 可以经由该活动执行一次控制转移, 从而立即重置活动的层次. "
      "为了得到一个等价的机器, 我们可以扩展下推图式自动机的指令, 允许它们将指向栈顶元素的指针存储到其中一个寄存器. "
      "所得到的机器的类被称为重置下推图式自动机. 如果栈弹出时退过了某个寄存器所指向的位置, 那么自动机带着错误停机. "
      "我们发现与Mike Fischer的讨论对于分析带重置的图式很有帮助.")
   ((theorem)
    (B "[重置定理]") " 重置下推图式自动机的类等价于普通下推图式自动机的类.")
   (P "我们将展示如何将一个重置下推图式翻译为一个等价的普通下推图式. 一个普通的函数调用"
      (Cx "(f x" (Sub "1") " ... x" (Sub "n") ")") "将被翻译为"
      (Cx "(call (f x" (Sub "1") " ... x" (Sub "n") ") (y y" (Sub "1") " ... y" (Sub "n") ") body)")
      ", 我们将在下面解释其中的" (C "body") ". {译注: 原文将这里的" (yi "n") "写作" (yi "1") ", 应为笔误.} 想法是, 如果函数"
      (C "f") "想要经由参数" (xi "i") "执行一次非局部的控制转移, 我们可以通过将相应的" (yi "i") "返回为"
      (C "\"exit\"") "或" (C "\"again\"") "来模拟它, 这取决于块" (xi "i") "是要被退出还是要被重新迭代. 然后, 对"
      (C "f") "进行调用的过程就可以测试诸" (yi "i") "的值, 并根据名字是如何生成的来采取适当的行动. 考虑以下的例子:")
   (Cb "
(try x) =
  (repeat t1 ()
    (if (Q x)
      then
        (x <- (F x))
     elseif (P x)
      then
        (x <- (harder (F x) t1))
        ;\"the name t1 is an identifier\"
        (if (not x)
          then (return false))
      else (return false)))

(harder x1 tag) =
  (repeat ()
    (if (Q x1)
      then
        (x <- (F x1)) ;\"set the global x to (F x1)\"
        (again tag) ;\"reiterate the repeat loop named tag\"
     elseif (P x1)
      then
        (x1 <- (harder (F x1) tag))
        (if (not x1)
          then (return false))
      else (return false)))
")
   (P "{译注: 原文" (C "harder") "中的" (C "elseif (P x1)") "写作" (C "elseif (P x)") ", 并且末尾少一个右括号.}")
   (P "我们可以将" (C "try") "和" (C "harder") "分别重写为" (C "try'") "和" (C "harder'") ", 从而消去重置.")
   (Cb "
(try' x) =
  (repeat t1 ()
    (if (Q x)
      then
        (x <- (F x))
     elseif (P x)
      then
        (x <- (call (harder' (F x) t1) (y y1 y2)
                (if (is y2 \"again\")
                  then
                    (again t1)
                 elseif (is y2 \"exit\")
                  then
                    (exit t1)
                  else y)))
        (if (not x)
          then (return false))
      else (return false)))

(harder' x1 tag) =
  (repeat ()
    (if (Q x1)
      then
        (x <- (F x1))
        (exit harder' false false \"again\")
        ;\"reiterate the loop named tag\"
     elseif (P x1)
      then
        (x1 <- (call
                 (harder' (F x1) tag)
                 (y y1 y2)
                 (if (is y2 \"exit\")
                   then
                     (exit harder' false false \"exit\")
                  elseif (is y2 \"again\")
                   then
                     (exit harder' false false \"again\")
                   else y)))
        (if (not x1)
          then (return false))
      else (return false)))
")
   (P "{译注: 原文" (C "try'") "中的" (C "(x <- (F x))") "多一个右括号, " (C "(harder' (F x) t1)") "写作"
      (C "(harder' (f x) t1)") "; " (C "harder'") "中的" (C "(harder' (F x1) tag)") "写作" (C "(harder (F x1) tag)") ".}")
   (SSec "8.1.1.1.4" "反编译")
   ((theorem)
    (B "[反编译定理]") " 对于每个下推图式自动机, 我们都可以能行地构造一个副作用等价的递归图式.")
   ((proof)
    "唯一难以翻译的构造是" (C "push") "和" (C "pop") "命令. 我们将把" (C "(push <value>)") "翻译为"
    (C "(<function> <value> tags false)") ", 其中" (C "<function>")
    "是一个不同于所有其他函数名的唯一的函数名. 该函数被定义为具有两个参数" (C "x") "和" (C "y")
    ", 并且其体是紧跟在正被翻译的" (C "push") "命令之后的代码. 命令" (C "(pop)") "被翻译为" (C "(GO <tag>) <tag>:")
    ", 其中" (C "<tag>") "是一个不同于所有其他标签的唯一的标签, 而" (C "(pop <identifier>)") "被翻译为"
    (C "(<identifier> \"<-\" x) (GO <tag>) <tag>:") ". 想法是, 对" (C "pop")
    "的调用的每个实例都必须有一个标签, 以使控制能够回到恰当的地方."
    (P "考虑以下的下推图式自动机:")
    (Cb "
(f y) =
  (block ()
    (push)
    (call 1 g)
    (return 1))

(g y) =
  (repeat ()
    (push)
    (call 1 P)
    (iftrue
      (pop)
      (push)
      (call 1 Q)
      (iftrue
        (pop)
        (repeat ()
          (ifempty
            (terminate \"t\"))
          (pop))
       else
        (pop)
        (pop)
        (ifempty
          (terminate false)
         else
          (call 1 R)))
     else
      (pop)
      (push)
      (call 1 L)))
")
    "{译注: 原文" (C "g") "中第一个" (C "else") "之前多一个右括号, " (C "(terminate false)") "之后多一个右括号, 而"
    (C "(call 1 R)") "之后少两个右括号.}"
    (P "图式" (C "f") "可以反编译如下:")
    (Cb "
(f x) =
  (block outer ()
    (f0 x false false false false false false \"t\"))

(f0 x n1 n2 n3 n4 n5 n6 empty) =
  (repeat ()
    (f1 x t1 t2 t3 t4 t5 t6 false)
    (x <- (P x))
    (if x
      then
        (go n1)
       t1:
        (f2 x t1 t2 t3 t4 t5 t6 false)
        (x <- (Q x))
        (if x
          then
            (go n2)
           t2:
            (repeat ()
              (if empty
                then
                  (exit outer \"t\"))
              (go n3)
             t3:
              )
          else
            (go n4)
           t4:
            (go n5)
           t5:
            (if empty
              then
                (exit outer false)
              else
                (x <- (R x))))
      else
        (go n6)
       t6:
        (f3 x t1 t2 t3 t4 t5 t6 false)
        (x <- (L x))))

(f1 x n1 n2 n3 n4 n5 n6 empty) =
  (block ()
    (if x
      then
        (go n1)
      else
        (go n2)))

(f2 x n1 n2 n3 n4 n5 n6 empty) =
  (block ()
    (if x
      then
        (go n3)
      else
        (go n4)))

(f3 x n1 n2 n3 n4 n5 n6 empty) =
  (block ()
    (x <- (L x))
    (f0 x n1 n2 n3 n4 n5 n6 empty))
")
    "{译注: 原文" (C "f") "中对" (C "f0") "的调用只有四个" (C "false") ", 与" (C "f0") "的参数个数不符; " (C "f0")
    "中的" (C "(go n6)") "之后多一个右括号, 而末尾少一个. 此外, " (C "f1") "和" (C "f2")
    "所转移到的标签与" (C "f0") "中各标签的用途也不完全相符, 这里照录.}")
   (SSec "8.1.1.1.5" "原始递归图式")
   ((definition)
    "一个递归图式" (C "f") "将被称为在未解释的函数符号" $U "中是" (Em "原始递归的") ", 如果" (C "f") "可以被递归地定义为"
    (Cx "(f x" (Sub "1") " ... x" (Sub "n") ")") " = " $phi (Cx "[x" (Sub "1") " ... x" (Sub "n") "]")
    ", 其中" $phi (Cx "[x" (Sub "1") " ... x" (Sub "n") "]") "中对" (C "f") "的调用的每个实例"
    (Cx "(f t" (Sub "1") " ... t" (Sub "n") ")") "的" (Cx "t" (Sub "1")) "都具有形式" (Cx "(h x" (Sub "1") ")")
    ", 其中" (C "h") "在集合" $U "之中, 并且该定义中仅有的其他函数要么是未解释的, 要么其本身在" $U "中是原始递归的.")
   (P "例如, 以下的图式在" (C "{L R}") "中是原始递归的.")
   (Cb "
(f x) = if (P x)
          then (Q x)
          else (C (f (L x)) (f (R x)))
")
   (P "以下的图式在" (C "{S}") "中不是原始递归的:")
   (Cb "
(ackerman w x y) =
  (if (Z x)
    then
      if (Z w)
        then y
       elseif (O w)
        then (ZERO)
        else (ONE)
   elseif (Z w)
    then
      (P
        (ackerman (ZERO) (S x 1) y)
        (ONE))
    else
      (ackerman
        (S w 1)
        (ackerman w (S x 1) y)
        y))
")
   ))
