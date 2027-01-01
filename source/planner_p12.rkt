#lang racket
(provide planner_p12)
(require "planner_defs.rkt")
(define (:brick x y a b)
  (list (:rect x y 76 46)
        (:math (+ x 38) (+ y 23) #:w 76 #:h 40 (tu0 a b))))
(define planner_p12
  (list
   (Ch "7" "过程的模型与过程的教授")
   (Sec "7.1" "过程的模型")
   (SSec "7.1.1" "表达式的模型: INTENDER中的意图")
   (P "问题求解器需要有某种方式来知道它用来求解问题的过程的性质. 它可以将自己所拥有的知识用作它自身的一个部分模型. "
      "为了能够对于过程建模, 它需要:")
   (P "1: 一种表达过程的性质的方式.")
   (P "2: 一种确立这些性质对于过程而言的确成立的方式.")
   (P "INTENDER是用于表达过程的模型的一种面向目标的形式系统. 模型是以过程应该完成什么的意图来表达的. "
      "INTENDER的原语关心的是以过程性的方式表达意图. 因此, 意图自身也能够具有意图. "
      "INTENDER将对于过程进行执行归纳所需的知识机械化. 它调用PLANNER来满足目标, 并使用PLANNER定理来保存证明过程的性质所需的实质性知识 "
      "(例如关于整数的事实).")
   (P "INTENDER对于PLANNER有三种主要的用途:")
   (Indent
    (P "1: 它使得PLANNER能够验证其过程做了意图之事.")
    (P "2: PLANNER中的大部分知识都嵌入在过程之中. INTENDER帮助PLANNER理解这些过程, 因而对于它自己的问题求解行为有所了解.")
    (P "3: INTENDER使得PLANNER能够验证其计划 (过程) 相对于它的世界的过程性模型而言是有效的."))
   (P "我们将用以下的函数来表达一个表达式" (C "x") "的性质.")
   (Proc "<INTENT [-declarations-] |predecessor| |x| |function| -successors->"
         "为真, 如果" (C "|predecessor|") "求值为真, 函数应用于" (C "|x|") "的值为真, 并且诸" (C "-successors-")
         "都求值为真. 函数" (C "intent") "的值是" (C "|x|") "的值. 函数" (C "intent") "用来陈述表达式" (C "x")
         "的一个模型. 正如所预料的那样, 模型是用PLANNER来陈述的. 意图由INTENDER确立, 而INTENDER就是陈述意图所用的语言. "
         "证明是对于过程的活动进行归纳. 因此, 对于LISP的控制结构而言, 证明是通过递归归纳进行的. "
         "为了避免混淆, 我们将把意图变量写成大写. 我们还将使用" (C "!'") "来抑制调用. 因此, "
         (C "<+ 2 3>") "求值为数字5, 而" (C "!'<+ 2 3>") "求值为" (C "<+ 2 3>") ". 例如, 下面的" (C "prog") "中的意图都为真.")
   (Cb "
<prog foo [[a 1] [b 2]]
  !;<intent [] <goal !'<= 1 .a>>>
  ;\"Yes the identifier a was
    indeed initialized to 1. Will wonders never cease?\"
  !;<intent [] <goal !'<= .b !'<+ .a 1>>>>
  !;<intent []
      <goal !'<= .b 2>>
      <_ :b <+ .b 1>>
      <function [X] <goal !'<= .X 3>>>
      <goal !'<= .b 3>>>
  ;\"We have just verified that an assignment statement
    can change the value of the identifier b from 2 to 3\"
  <.foo .b>
  ;\"exit .foo with .b\">
")
   (P "以下INTENDER的行动记录验证了上面的程序中的意图的确成立. 我们将使用记号" (C "|identifier|_|n|") "表示"
      (C "|identifier|") "的第" (C "|n|") "个值, 而用" (C "|identifier|_") "表示初始值.")
   (Cb "
<assert !'<= 1 a_>>
<assert !'<= 2 b_>>
<goal !'<= 1 a_>>
<goal !'<= b_ !'<+ a_ 1>>>
<goal !'<= 2 b_>>
<assert !'<= b_1 <+ b_ 1>>>
<goal !'<= <+ b_ 1> 3>>
<goal !'<= b_1 3>>
")
   (P "意图的基本想法来自于由W. Martin引入LISP的" (C "break") "函数. 意图不允许对于非意图标识符赋值, "
      "而普通的代码不允许引用意图标识符. 我们将通过把意图标识符全部写成大写来将其与普通的标识符区分开来. 意图")
   (Proc "<INTEND [-declarations-] |predecessor| |expression| |function|>"
         "与函数" (C "intent") "完全一样, 除了可以在声明中声明意图变量. 此外, 我们还需要一个函数")
   (Proc "<OVERALL [-declarations-] |predecessor| |expression| |function|>"
         "它与函数" (C "INTEND") "完全一样, 除了它是用来陈述一个过程的总体意图的. 如果" (C "|expression|")
         "是一个汇合点 (junction), 那么这个汇合点的总体输入输出意图就由" (C "|predecessor|") "和" (C "|function|")
         "给出. 因此, INTENDER能够跨越进程的边界进行计算归纳. 函数" (C "fact") "中的所有意图都为真, 其中")
   (Cb "
<define fact
  <function fact [n]
    <overall []
      <intention []
        <goal !'<is? !'<non-neg> .n>>
        <assert !'<is? !'<non-neg> .n>>>
      <repeat [[temp 1] [i 0]]
        !;<intention []
            <prog []
              <goal !'<is? !'<non-neg> .i>>
              <goal !'<= .temp !'<factorial .i>>>>
            <prog []
              <assert !'<is? !'<non-neg> .i>>
              <assert !'<= .temp <factorial .i>>>>>
        <cond
          [<is? .n .i>
           <.fact .temp>
           ;\"exit .fact with .temp\"]>
        <_ :i <+ .i 1>>
        <_ :temp <* .i .temp>>>
      <function [X]
        <intention []
          <assert !'<= .X !'<factorial .n>>>
          <goal !'<= .X !'<factorial .n>>>>>>>>
")
   (P "而")
   (Cb "
<define factorial
  <function [n]
    <overall []
      <intention []
        <goal !'<is? !'<non-neg> .n>>
        <assert !'<is? !'<non-neg> .n>>>
      <cond
        [<is? 0 .n>
         1]
        [¬\"else\"
         <* .n <factorial <- .n 1>>>]>
      <function [X]
        <intention []
          <prog []
            <cond
              [&<goal !'<= .n 0>>
               <assert !'<= .X 1>>]
              [<goal !'<not !'<= .n 0>>>
               <assert
                 !'<= .X
                      !'<* .n !'<fact !'<- .n 1>>>>>]>
            <assert !'<= .X !'<combinations .n 0>>>
            <assert !'<= .X !'<fact .n>>>>
          <prog []
            <cond
              [&<goal !'<= .n 0>>
               <goal !'<= .X 1>>]
              [&<goal !'<not !'<= .n 0>>>
               <goal
                 !'<= .X
                      !'<* .n !'<fact !'<- .n 1>>>>>]>
            <goal !'<= .X !'<combinations .n 0>>>
            <goal !'<= .X !'<fact .n>>>>>>>>>
")
   (P "以下是INTENDER作用于" (C "fact") "的意图的行动记录:")
   (Cb "
<assert !'<is? !'<non-neg> n_>>
enter intentions of repeat

Case 1: initial entry
<assert !'<= 1 temp_>>
<assert !'<= 0 i_>>
  <goal !'<is? !'<non-neg> i_>>
  <goal !'<= 1 !'<factorial 0>>>
    enter intentions of factorial
      n becomes 0
      X becomes 1
      <goal !'<is? !'<non-neg> 1>>
      <goal !'<= 1 1>>
      <assert !'<= 1 !'<factorial 0>>>

Case 2: inductively assume
<assert !'<is? !'<non-neg> i_>>
<assert !'<= temp_ !'<factorial i_>>>
enter conditional

  Case 1:
  <assert !'<= n_ i_>>
    <goal !'<= temp_ !'<factorial n_>>>

  Case 2:
  <assert !'<not !'<= n_ i_>>>
    <assert !'<= i_1 !'<+ i_ 1>>>
    <assert !'<= temp_1
                 !'<* i_1 temp_>>>
    <goal !'<= temp_1 !'<factorial i_1>>>
    enter intentions of factorial
      n becomes i_1
      X becomes temp_1
      <goal !'<is? !'<non-neg> i_1>>
      <goal !'<= 0 i_1>>
      FAIL
      <goal !'<= !'<* i_1
                      !'<factorial !'<- i_1 1>>>
                 temp_1>>
")
   (P "另一方面, 如果INTENDER分析" (C "factorial") "的意图, 那么我们得到:")
   (Cb "
<assert !'<is? !'<non-neg> n_>>
enter conditional

  Case 1:
  <assert !'<= 0 n_>>
    <goal !'<= 1 !'<fact 0>>>
    enter intentions of fact
      n becomes 0
      X becomes 1
      <goal !'<= 0 0>>
      <goal !'<= 1 1>>

  Case 2:
  <assert !'<not !'<= 0 n_>>>
    <assert !'<= !'<factorial !'<- n_ 1>>
                 !'<fact !'<- n_ 1>>>>
    <goal !'<= !'<* n_
                    !'<factorial !'<- n_ 1>>>
               !'<fact n_>>>
    enter intentions of fact
      n becomes n_
      X becomes
        !'<* n_
             !'<factorial !'<- n_ 1>>>
      <goal !'<= !'<* n_
                      !'<factorial !'<- n_ 1>>>
                 !'<combinations n_ 0>>>
      <goal !'<= !'<* n_
                      !'<factorial !'<- n_ 1>>>
                 !'<* n_
                      !'<fact !'<- n_ 1>>>>>
")
   (P "{译注: 原文中第一个含有" (C "!'<fact n_>") "的目标里有一个右尖括号放错了位置, 最后一个目标中的"
      (C "!'<- n_ 1>") "写作" (C "''<- n_ 1>") ", 应为笔误.}")
   (P "下面定义的函数" (C "fctrl") "的意图就不那么容易确立了.")
   (Cb "
<define fctrl
  <function fctrl [n]
    <overall [[ARG .n]]
      <intention []
        <goal !'<is? !'<non-neg> .n>>
        <assert !'<is? !'<non-neg> .n>>>
      <repeat [[temp 1]]
        !;<intention []
            <goal !'<= .temp !'<combinations .ARG .n>>>
            <assert !'<= .temp !'<combinations .ARG .n>>>>
        <cond
          [<is? 0 .n>
           <.fctrl .temp>
           ;\"exit .fctrl with .temp\"]>
        <_ :temp <* .temp .n>>
        <_ :n <- .n 1>>>
      <function [X]
        <intention []
          <assert !'<= .X !'<factorial .ARG>>>
          <goal !'<= .X !'<factorial .ARG>>>>>>>>
")
   (P "为了完成证明, 我们需要定义一个辅助函数:")
   (Cb "
<define combinations
  <function [n r]
    <overall []
      <intention
        <and
          &<goal !'<is? !'<non-neg> .n>>
          &<goal !'<is? !'<non-neg> .r>>
          &<goal !'<is? !'<greater= .r> .n>>>
        <and
          &<assert !'<is? !'<non-neg> .n>>
          &<assert !'<is? !'<non-neg> .r>>
          &<assert !'<is? !'<greater= .r> .n>>>>
      <cond
        [<is? .n .r>
         1]
        [¬\"else\"
         <* .n <combinations <- .n 1> .r>>]>
      <function [X]
        <intention []
          <prog []
            <cond
              [&<goal !'<= .n .r>>
               <assert !'<= 1 .X>>]
              [&<goal !'<= .r 0>>
               <assert !'<= .X !'<factorial .n>>>]>
            <assert
              !'<= .X
                   !'<* !'<combinations !'<- .n 1> .r>
                        .n>>>>
          <prog []
            <cond
              [&<goal !'<= .n .r>>
               <goal !'<= 1 .X>>]
              [<goal !'<= .r 0>>
               <goal !'<= .X !'<factorial .n>>>]>
            <goal
              !'<= .X
                   !'<* !'<combinations !'<- .n 1> .r>
                        .n>>>>>>>>>
")
   (P "对于" (C "fctrl") "的意图, INTENDER产生以下的行动记录:")
   (Cb "
<assert !'<is? !'<non-neg> n_>>
enter intentions of repeat

Case 1: initial entry
  <assert !'<= 1 temp_>>
    <goal !'<= 1 !'<combinations n_ n_>>>
    enter intentions of combinations
      n becomes n_
      r becomes n_
      <goal !'<is? !'<non-neg> n_>>
      <goal !'<is? !'<non-neg> n_>>
      <goal !'<is? !'<greater= n_> n_>>
      <goal !'<= n_ n_>>
      <goal !'<= 1 1>>

Case 2: inductively assume
  <assert
    !'<= temp_
         !'<combinations n_ n_>>>
enter conditional

  Case 1:
  <assert !'<= 0 n_1>>
    <goal !'<= temp_ !'<factorial n_>>>
    enter intentions of factorial
      n becomes n_
      X becomes temp_
      <goal
        !'<= temp_
             !'<combinations n_ 0>>>

  Case 2:
  <assert !'<not !'<= 0 n_1>>>
    <assert
      !'<= temp_1
           !'<* temp_ n_1>>>
    <assert !'<= n_2 !'<- n_1 1>>>
    <goal
      !'<= temp_1
           !'<combinations n_ n_2>>>
    enter intentions of combinations
      n becomes n_
      r becomes n_2
      X becomes temp_1
      <goal !'<is? !'<non-neg> n_>>
      <goal !'<is? !'<non-neg> n_2>>
      <goal !'<is? !'<greater= n_2> n_>>
      <goal
        !'<= temp_1
             !'<* !'<combinations n_ n_1>
                  n_1>>>
")
   (P "我们可以使用相同的技术来表明当一个过程的参数满足特定的条件时该过程将会收敛. 想法在于定义一个没有无穷下降链的偏序, "
      "然后证明每次控制经过程序中的同一点时它都在这个偏序之中下降了. 我们将使用的序是, "
      (C "[SMALLER [|a| |b| |c|] [|d| |e| |f|]]") "为真, 如果以下三个条件之一成立:")
   (Indent
    (P (C "|a|") "小于" (C "|d|"))
    (P (C "|a|=|d|") "并且" (C "|b|") "小于" (C "|e|"))
    (P (C "|a|=|d|") "并且" (C "|b|=|e|") "并且" (C "|c|") "小于" (C "|f|")))
   (P "{译注: 原文的后两个条件将" (C "|a|=|d|") "写作" (C "|a|=|e|") "和" (C "|as|=|e|") ", 应为笔误.} 例如, 考虑如下定义的Ackermann函数:")
   (Cb "
<define ackerman
  <function [z x y]
    <overall []
      <intention []
        <prog []
          <goal !'<is? !'<non-neg> .z>>
          <goal !'<is? !'<non-neg> .x>>
          <goal !'<is? !'<non-neg> .y>>>
        <prog []
          <assert !'<is? !'<non-neg> .z>>
          <assert !'<is? !'<non-neg> .x>>
          <assert !'<is? !'<non-neg> .y>>>
        smaller>
      <cond
        [<is? 0 .x>
         <rule [] .z
           [0 .y]
           [1 0]
           [<greater 1> 1]>]
        [<is? 0 .z>
         <+ <ackerman 0 <- .x 1> .y>
            1>]
        [¬\"else\"
         <ackerman
           <- .z 1>
           <ackerman .z <- .x 1> .y>
           .y>]>
      <function [w]
        <intention []
          <assert !'<is? !'<non-neg> .w>>
          <goal !'<is? !'<non-neg> .w>>>>>>>

<define show-smaller
  <consequent [a b c d e f]
    [smaller [?a ?b ?c] [?d ?e ?f]]
    <cond
      [&<goal !'<is? !'<less ?d> ?a>>]
      [&<goal !'<= ?a ?d>>
       <cond
         [&<goal !'<is? !'<less ?e> ?b>>]
         [&<goal !'<= ?b ?e>>
          <goal !'<is? !'<less ?f> ?c>>]
         [¬\"else\" <fail>]>]
      [¬\"else\" <fail>]>>>
")
   (P "PLANNER作用于Ackermann函数的行动记录是:")
   (Cb "
<assert !'<is? !'<non-neg> z_>>
<assert !'<is? !'<non-neg> x_>>
<assert !'<is? !'<non-neg> y_>>
enter conditional

  Case 1:
  <assert !'<= 0 x_>>

<assert !'<is? !'<greater 0> x_>>

  Case 2:
  <assert !'<= 0 z_>>
    <goal [smaller
            [0 !'<- x_ 1> y_]
            [0 x_ y_]]>
    enter show-smaller
      a becomes 0
      b becomes !'<- x_ 1>
      c becomes y_
      d becomes 0
      e becomes x_
      f becomes y_
        <goal !'<is !'<less 0> 0>>
        FAIL
        <goal !'<= 0 0>>
        <goal !'<less x_> !'<- x_ 1>>

<assert !'<is? !'<greater 0> z>>

  Case 3:
    <goal [smaller
            [z_ !'<- x_ 1> y_]
            [z_ x_ y_]]>
    <goal [smaller
            [!'<- z_ 1> <ackerman z_ !'<- x_ 1> y_> y_]
            [z_ x_ y_]]>
")
   (P "{译注: 原文最后一个目标中多了一个右尖括号, 已删去.}")
   (P "我们想要表明如果将一个列表反转两次, 那么我们就会得到原来的列表.")
   (Cb "
<define reverse
  <function rev [l]
    <overall []
      t
      <repeat [[u .l] [v ()]]
        !;<intention []
            <goal !'<is? .v !'<reverse !'<sub .l .u>>>>
            <assert !'<is? .v !'<reverse !'<sub .l .u>>>>>
        <cond
          [<empty? .u>
           <.rev .v>
           ;\"exit .rev with .v\"]>
        <_ :v (<1 .u> !.v)>
        <_ :u <rest .u>>>
      <function [X]
        <intention []
          <and
            <cond
              [<is? () .l>
               <assert !'<= .X ()>>]>
            <assert !'<is? .X !'<rev .l>>>
            <assert !'<is? .l !'<reverse .X>>>>
          <prog []
            <cond
              [<is? () .l>
               &<goal !'<= .X ()>>]>
            &<goal !'<is? .X !'<rev .l>>>
            &<goal !'<is? .l !'<reverse .X>>>>>>>>>
")
   (P "我们想要表明对于所有的" (C "|l|") ", " (C "<reverse <reverse |l|>>") "是" (C "|l|")
      ". 我们又一次需要一个辅助函数来表达我们的意图. 我们将定义" (C "<SUB |x| |y|>") "为作为列表的"
      (C "|x|") "减去" (C "|y|") ".")
   (Cb "
<define last
  <function [x]
    <cond
      [<empty? <rest .x>>
       <1 .x>]
      [¬\"else\"
       <last <rest .x>>]>>>

<define butlast
  <function [x]
    <cond
      [<empty? <rest .x>>
       ()]
      [¬\"else\"
       (<1 .x> <butlast <rest .x>>)]>>>

<define sub
  <function [x y]
    <overall []
      t
      <cond
        [<is? .x .y>
         ()]
        [¬\"else\"
         (<1 .x> {sub <rest .x> .y})]>
      <function [Z]
        <intention []
          <cond
            [&<goal !'<is? .y ()>>
             <assert !'<is? .Z .x>>]
            [&<goal !'<not !'<is? .y ()>>>
             <assert
               !'<= !'<last !'<sub .x !'<rest .y>>>
                    !'<1 .y>>>
             <assert
               !'<= .Z
                    !'<butlast !'<sub .x !'<rest .y>>>>>]>
          <cond
            [&<goal !'<is? .y ()>>
             <goal !'<is? .Z .x>>]
            [&<goal !'<not !'<is? .y ()>>>
             <goal
               !'<= !'<last !'<sub .x !'<rest .y>>>
                    !'<1 .y>>>
             <goal
               !'<= .Z
                    !'<butlast !'<sub .x !'<rest .y>>>>>]>>>>>>

<define rev
  <function [list]
    <overall []
      t
      <cond
        [<monad? .list>
         .list]
        [¬\"else\"
         (<last .list> {rev <butlast .list>})]>
      <function [X]
        <intention []
          <prog []
            <assert !'<is? .X !'<reverse .list>>>
            <assert !'<is? .list !'<reverse .X>>>>
          <prog []
            <goal !'<is? .X !'<reverse .list>>>
            <goal !'<is? .list !'<reverse .X>>>>>>>>>
")
   (P "{译注: 原文中" (C "butlast") "的最后一个子句漏掉了一个右圆括号; " (C "sub") "中的"
      (C "{sub <rest .x> .y}") "写作" (C "{sub <rest .x>} .y") ", 应为笔误.}")
   (P "INTENDER作用于" (C "REVERSE") "的行动记录是:")
   (Cb "
enter intentions of repeat

Case 1: initial entry
  <assert !'<= u_ l_>>
  <assert !'<= v_ ()>>
    <goal !'<is? () !'<reverse !'<sub l_ l_>>>>
    enter intentions of sub
      x becomes ()
      y becomes ()
      <assert !'<= () !'<sub l_ l_>>>
    enter intentions of reverse
      l becomes ()
      <assert !'<= () !'<reverse ()>>>

Case 2: inductive hypothesis
<assert !'<is v_ !'<reverse !'<sub l_ u_>>>>
  enter conditional

    Case 1:
    <assert !'<= () u_>>
      enter overall consequent
        X becomes v_
          <goal !'<is v_ !'<reverse l_>>>

  <assert !'<not !'<= () u_>>>

    Case 2:
      <assert !'<= v_1 (!'<1 u_> !'{value v})>>
      <assert !'<= u_1 !'<rest u_>>>
      <goal
        !'<is (!'<1 u_>
               !'{reverse !'<sub l_ u_>})
              !'<reverse
                !'<sub l_
                       !'<rest u_>>>>>
")
   (P "在结构化数据之中允许共享的副作用会使得证明意图的过程变得相当复杂.")
   (SSec "7.1.2" "模式中的模型: 目的")
   (P "目的就像意图一样, 除了它们是演员并且出现于模式之中.")
   (P (C "<AIM predecessor pattern down up successors>") "是调用演员" (C "aim")
      "的形式. 当以下条件得到满足时, 我们称一个目的达到了:")
   (Indent
    (P "[1] 其" (C "predecessor") "求值为真.")
    (P "[2] 我们以两个参数应用函数" (C "down") ". 第一个是要匹配的表达式. 第二个是" (C "<>") "当且仅当"
       (C "pattern") "不匹配.")
    (P "[3] 我们以两个参数应用函数" (C "up") ". 第一个是" (C "<>") "当且仅当模式的其余部分不匹配. 第二个是"
       (C "<>") "当且仅当" (C "pattern") "失败.")
    (P "[4] 诸" (C "successors") "求值为真."))
   (P "函数" (C "down") "表达了模式的向下动作的意图, 而函数" (C "up") "表达了向上进行的动作. 演员"
      (C "<AIMING [declarations] predecessor pattern down up successors>") "与演员" (C "AIM")
      "完全一样, 除了可以声明意图变量. 例如, 以下表达式中的目的达到了:")
   (Cb "
<aiming [[OLD-F .f]]
  t
  _f
  <function [X Y]
    <assert !'<eq .f .X>>
    <assert !'<is? .Y t>>>
  <function [X Y]
    <cond
      [&<goal !'<is? .X <>>>
       <assert !'<eq .f .OLD-F>>
       <assert !'<is? .Y []>>]
      [&<goal !'<is? .X t>>
       <assert !'<eq .f .X>>
       <assert !'<is? .Y t>>]>>>
")
   (P "只有当匹配的其余部分成功时" (C "f") "的值才会改变. 演员"
      (C "<ENTIRE [declarations] predecessor pattern down up successors>") "与演员" (C "AIMING")
      "完全一样, 除了它是用来表达模式的整个意图的. 例如, 不取参数并且只匹配原子的演员" (C "ATOMIC") "可以由以下定义来刻画:")
   (Cb "
<define atomic
  <actor []
    <entire []
      t
      <atomic>
      <function [X Y]
        <cond
          [&<goal !'<atom .X>>
           <assert !'<is? .Y t>>]
          [&<goal !'<not !'<atom .X>>>
           <assert !'<is? .Y <>>>]>>
      <function [X Y]
        <assert !'<is? .X .Y>>>>>>
")
   (SSec "7.1.3" "PLANNER定理的模型")
   (P "我们将以与MATCHLESS模式大致相同的方式来构造PLANNER定理的模型.")
   (P (C "<THINTENT predecessor x down up successors>") "为真, 如果满足以下条件:")
   (Indent
    (P "[1] " (C "predecessor") "为真.")
    (P "[2] 我们以两个参数应用函数" (C "down") ": 第一个参数是" (C "<>") "当且仅当" (C "x")
       "的求值失败. 如果第一个参数不是" (C "<>") ", 那么第二个参数的值是" (C "x") "的值.")
    (P "[3] 我们以四个参数应用函数" (C "up") ". 第一个是" (C "<>") "当且仅当计算的其余部分失败. 如果第一个参数是"
       (C "<>") ", 那么第二个参数是失败的消息. 第三个参数是" (C "<>") "当且仅当" (C "x")
       "的求值失败. 如果第三个参数不是" (C "<>") ", 那么第四个参数是" (C "x") "的值."))
   (P "函数" (C "THINTEND") "与函数" (C "THINTENT") "完全一样, 除了其第一个参数必须是对于意图变量的声明. "
      "例如, 以下的意图总是得到满足: 回忆一下, 函数" (C "ASSERT1") "将会断言一个陈述, 如果该陈述还没有得到证明的话.")
   (Cb "
<thintend [[already-proved <>]]
  t
  <assert1 [subset a b]>
  <function [X Y]
    <cond
      [&<goal [proved [subset a b]]>
       <assert !'<is? .X <>>>
       <_ :already-proved t>
       <assert !'<is? .Y <>>>]
      [&<goal !'<not [proved [subset a b]]>>
       <assert [proved [subset a b]]>
       <assert !'<is? .X t>>
       <assert !'<is? .Y [subset a b]>>]>>
  <function [X Y U V]
    <cond
      [<is? <> .already-proved>
       <cond
         [&<goal !'<is? .X <>>>
          <erase [proved [subset a b]]>]>]>
    <assert !'<is? .U .X>>
    <assert !'<is? .V .Y>>>>
")
   (Sec "7.2" "教授过程")
   (P "对于我们理解教授这种现象而言, 至关重要的是过程的教授. 理解过程的教授之所以至关重要, "
      "是因为过程的结构分析在问题求解的基础之中扮演着核心的角色. 诸如乘法, 代数化简和语言类比问题求解这样的过程如何才能高效地教授? "
      "一旦教授了这些过程, 又如何才能最有效地利用它们来教授其他过程? 除了作为黑盒直接纳入之外, "
      "已经教授了的过程还可以用作模型来教授具有类似结构的其他过程. 教授过程最重要的方法之一就是告知. "
      "例如, 有人可以被告知进行符号积分的算法. 告知应该以一种高层次的面向目标的语言来完成. "
      "在提升我们可以用来向计算机表达过程的语言的层次这个方面, PLANNER前进了一定的距离. 这种语言拥有实现基本的问题求解能力的原语. "
      "教授过程与表面上看起来是其特殊情形的教授编写过程的过程紧密地联系在一起. "
      "教授一个过程的过程不应该与试图让被教授者猜测某个黑盒过程到底做了什么的过程混淆起来 (例如序列外推就是这种情况). "
      "教师有义务告知任何可能帮助被教授者理解过程的性质和结构的东西. 我们假定教师对于学生如何思考有一个好的模型. "
      "而且, 仅仅因为我们谈到了" (Q "教授") ", 我们并不由此就假定学生那里正在发生任何类似于经典上所谓的学习的事情. "
      "然而, 这并不排除教授许多过程的最容易的方式是通过例子的可能性. 我们可以给出过程对于各种输入和环境的行动记录. 通过"
      (Q "变元化") " (为例子中的常量引入标识符), 行动记录可以形成一棵树. "
      "然后, 通过等同这棵树上不可区分的节点, 就可以生成一个递归过程. 我们将上述从例子中构造过程的过程称为行动记录的过程抽象. "
      "过程抽象可以用来教自己一个过程.")
   (SSec "7.2.2" "借助于过程抽象")
   (SSec "7.2.2.4" "过程抽象的例子")
   (P "{译注: 论文目录中还列有第7.2.1节 (借助于告知), 第7.2.2.1节 (行动记录), 第7.2.2.2节 (变元化与行动记录树的形成) "
      "和第7.2.2.3节 (等同不可区分的节点), 但正文中没有这些标题, 编号因而不连续.}")
   (SSec "7.2.2.4.1" "砌一堵墙")
   (P "我们将用砌墙的例子来更加详细地解释过程抽象. 我们定义" (C "<brick-at |w| |h|>") "的意思是在宽度为"
      (C "|w|") "而高度为" (C "|h|") "的位置上有一块砖, 并且定义陈述" (C "[wall |w| |h|]") "的意思是有一堵宽度为"
      (C "w") "而高度为" (C "h") "的墙, 使用的定义是")
   (Cb "
<define wall
  <function [w h]
    <conjunction [[ww 0]]
      [¬\"inc\" ww ¬\"by\" 1 ¬\"thru\" .w]
      <conjunction [[hh .h]]
        [¬\"dec\" hh ¬\"by\" 1 ¬\"thru\" 0]
        <brick-at .ww .hh>>>>>
")
   (Fig (apply diagram 420 250
               (append
                (:brick 50 30 $0 $2)
                (:brick 50 76 $0 $1)
                (:brick 50 122 $0 $0)
                (list (:code 88 190 "[WALL 1 2]" #:anchor "middle"))
                (:brick 220 76 $0 $1)
                (:brick 296 76 $1 $1)
                (:brick 220 122 $0 $0)
                (:brick 296 122 $1 $0)
                (list (:code 296 190 "[WALL 2 1]" #:anchor "middle")
                      (:label 210 230 "注: 方框中的数字代表砖的坐标."))))
        "砌墙")
   (P "因此, " (C "<wall 1 2>") "的意思是")
   (Cb "
<and
  <and
    <brick-at 0 2>
    <brick-at 0 1>
    <brick-at 0 0>>
  <and
    <brick-at 1 2>
    <brick-at 1 1>
    <brick-at 1 0>>>
")
   (P "请注意, 墙的句法定义与必须用来建造墙的方式是正交的. 因此, 我们不能使用纯粹句法导向的方法来建造墙. 谓词"
      (C "<ASSIGNED? var>") "为真, 仅当标识符" (C "var") "已经赋了值.")
   (Cb "
<define build-tower
  <consequent build
    [[!=fix w h] [actions []]]
    [brick-at ?w ?h]
    <cond
      [<not? <assigned? h>>
       <_ .h 0>]>
    <cond
      [<current? [brick-at ?w ?h]>
       <.build ()>
       ;\"exit .build with ()\"]
      [<is? .h 0>
       <.build (!'<put-brick-at ?w ?h>)>]>
    <_ :actions <goal [brick-at ?w <- .h 1>]>>
    <goal [put-brick-at ?w ?h]>
    <goal [check-brick-at .w .h]>
    <assert [brick-at .w .h]>
    <.build (!.actions !'<put-brick-at .w .h>)>>>
")
   (P "{译注: 原文中第二个" (C "cond") "的注释漏掉了右引号, 其后多了一个右尖括号, 而整个定义的末尾则少了一个右尖括号.}")
   (P "如果我们交给PLANNER建造一堵" (C "[wall 1 2]") "的任务, 那么所采取的行动将是:")
   (Cb "
<put-brick-at 0 0>
<put-brick-at 0 1>
<put-brick-at 0 2>
")
   (P "如果目标是" (C "[wall 2 1]") ", 那么行动是:")
   (Cb "
<put-brick-at 0 0>
<put-brick-at 0 1>
<put-brick-at 1 0>
<put-brick-at 1 1>
")
   (P "我们将使用表达式" (C "new 5") "来表示绑定了一个新的标识符并将其初始化为5. 我们将使用表达式" (C "<value 9>")
      "来表示对于一个值为9的标识符的引用; 表达式" (C "<alter 3 7>") "的意思是一个值为3的标识符被更改为值7. 更确切地说, "
      (C "[wall 1 2]") "的行动记录是")
   (Cb "
<new [1 2]
<new [UNASSIGNED UNASSIGNED]
<_ <alter UNASSIGNED 0> 0>
<is? <value 0> <value 1>> IS FALSE
SO
<_ <alter UNASSIGNED 0> 0>
<is? <value 0> <value 2>> IS FALSE
  SO
    <put-brick-at <value 0> <value 0>>
    <_ <alter 0 1> <+ <value 0> 1>>
    <is? <value 1> <value 2>> IS FALSE
      SO
        <put-brick-at <value 0> <value 1>>
        <_ <alter 1 2> <+ <value 1> 1>>
        <is? <value 2> <value 2>> IS TRUE
          SO
            <_ <alter 0 1> <+ <value 0> 1>>
            <is? <value 1> <value 1>> IS TRUE
              SO
                []>>
")
   (P (C "[wall 2 1]") "的行动记录是")
   (Cb "
<new [2 1]
<new [UNASSIGNED UNASSIGNED]
<_ <alter UNASSIGNED 0> 0>
<is? <value 0> <value 2>> IS FALSE
SO
<_ <alter UNASSIGNED 0> 0>
<is? <value 0> <value 1>> IS FALSE
  SO
    <put-brick-at <value 0> <value 0>>
    <_ <alter 0 1> <+ <value 0> 1>>
    <is? <value 1> <value 1>> IS TRUE
      SO
        <_ <alter 0 1> <+ <value 0> 1>>
        <is? <value 1> <value 2>> IS FALSE
          SO
            <_ <alter 1 0> 0>
            <is? <value 0> 1> IS FALSE
              SO
                <put-brick-at <value 1> <value 0>>
                <_ <alter 0 1> <+ <value 0> 1>>
                <is? <value 1> <value 1>> IS TRUE
                  SO
                    <_ <alter 1 2>
                       <+ <value 1> 1>>
                    <is? <value 2>
                         <value 2>> IS TRUE
                      SO []>>
")
   (P (C "[wall 2 2]") "的行动记录是")
   (Cb "
<new [2 2]
  <new [UNASSIGNED UNASSIGNED]
  <_ <alter UNASSIGNED 0> 0>
  <is? <value 0> <value 2>> IS FALSE
  SO
  <_ <alter UNASSIGNED 0> 0>
  <is? <value 0> <value 2>> IS FALSE
  SO
  <put-brick-at <value 0> <value 0>>
  <_ <alter 0 1> <+ <value 0> 1>>
  <is? <value 1> <value 2>> IS FALSE
  SO
  <put-brick-at <value 0> <value 1>>
  <_ <alter 1 2> <+ <value 1> 1>>
  <is? <value 2> <value 2>> IS TRUE
  SO
  <_ <alter 0 1> <+ <value 0> 1>>
  <is? <value 1> <value 2>> IS FALSE
  SO
  <_ <alter 2 0> 0>
  <is? <value 0> <value 2>> IS FALSE
  SO
  <put-brick-at 1 0>
  <_ <alter 0 1> <+ <value 0> 1>>
  <is? <value 1> <value 2>> IS FALSE
  SO
  <put-brick-at <value 1> <value 1>>
  <_ <alter 1 2> <+ <value 1> 1>>
  <_ <alter 1 2> <+ <value 1> 1>>
  <is? <value 2> <value 2>> IS TRUE
  SO
  []>>
")
   (P "{译注: 原文第一行写作" (C "<new [2 1]") ", 应为笔误.}")
   (P "通过为常量引入标识符, 并追踪" (C "BUILD-TOWER") "的标识符的绑定, 行动记录可以排列成如下的一棵树:")
   (Cb "
new [w h]
new [ww=UNASSIGNED; hh=UNASSIGNED]
<_ :ww 0>
if <is? .ww .w>
then
[]
else <_ :hh 0> if <is? .hh .h>
  then
    <_ :ww <+ .ww 1>>
    if <is? .ww .w>
      then
        []
      else
        <_ :hh 0>
        if <is? .hh 0>
          then
            <_ :ww <+ .ww 1>>
            if <is? .ww .w>
              then
                []
              else...
          else...
  else
    <put-brick-at .ww .hh>
    <_ :hh <+ .hh 1>>
    if <is? .hh .h>
      then
        <_ :ww <+ .ww 1>>
        if <is? .ww 1>
          then
            []
          else
            <_ :hh 0>
            if <is? .hh .h>
              then
                <put-brick-at .ww .hh>
                <_ :hh <+ .hh 1>>
                if <is? .hh .h>
                  then
                    <_ :ww <+ .ww 1>>
                    if <is? .ww .w>
                      then []
                      else...
                  else...
              else...
      else
        <_ :hh <+ .hh 1>>
        if <is? .hh .h>
          then
            <_ :ww <+ .ww 1>>
            if <is? .ww .w>
              then []
              else...
          else...
")
   (P "我们将一次求值的行动记录定义为进行该求值时所发生的事件以及它们在程序中发生的位置的一个列表. "
      "通过检视系统试图砌墙时的行动记录, 我们发现它总是使用相同的过程. "
      "当然, 来自于一个目标的诸实例的解的行动记录并不总是能够合并成一个过程. "
      "基本的想法是将行动记录的集合合并成一棵树, 然后将树上任何两个不能根据行动记录加以区分的节点视为等同的. 换言之, "
      "有必要计算可用的行动记录的集合的一个极小的或者几乎极小的同态像. 不幸的是, "
      "从PLANNER定理求解问题时所产生的行动记录中提取进行过程抽象所需的信息常常是困难的. "
      "该定理实际上所使用的过程可以表达如下:")
   (Cb "
<define compile-build
  <function [w h]
    <overall []
      !;<intention []
          <and
            <goal !'<is? !'<non-neg> .w>>
            <goal !'<is? !'<non-neg> .h>>>
          <and
            <assert !'<is? !'<non-neg> .w>>
            <assert !'<is? !'<non-neg> .h>>>>
      <repeat column [[ww 0]]
        !;<intention []
            <goal [wall .ww .h]>
            <assert [wall .ww .h]>>
        <cond
          [<is? .ww .w>
           <intent <wall .w .h>>
           <.column>
           ;\"exit .column\"]>
        <repeat height [[hh 0]]
          !;<intention []
              <goal [column .ww .hh]>
              <assert [column .ww .hh]>>
          <cond
            [<is? .hh .h>
             <.height>
             ;\"exit .height with <>\"]>
          !;<intent <goal [support-for .ww .hh]>>
          <put-brick-at .ww .hh>
          !;<intent <goal [brick-at .ww .hh]>>
          <_ :hh <+ .hh 1>>>
        <_ :ww <+ .ww 1>>>
      <function [X]
        <assert [wall .w .h]>
        <goal [wall .w .h]>>>>>

<define check-wall
  <consequent
    check-wall
    [w' w h' h]
    [wall ?w' ?h']
    <cond
      [<or?
         &<goal !'<is? ?h' 0>>
         &<goal !'<is? ?w' 0>>>]
      [<is? !'<+ ?h 1> .h'>
       <goal [wall ?w' .h]>
       <goal [column ?w' ?h']>]
      [<is? !'<+ ?w 1> .w'>
       <goal [wall ?w .h']>
       <goal [column ?w' ?h']>]
      [¬\"else\"
       <fail <> .check-wall>]>>>

<define check-column
  <consequent
    check-column
    [w h h']
    [column ?w ?h']
    <cond
      [&<goal !'<is? ?h' 0>>]
      [<is? !'<+ ?h 1> .h'>
       <goal [column ?w ?h]>]
      [¬\"else\"
       <fail <> .check-column>]>>>

<define check-support
  <consequent
    check-support
    [w h]
    [support-for ?w ?h]
    <cond
      [&<goal !'<is? ?h 0>>]
      [<goal [column .ww .hh]>]
      [¬\"else\"
       <fail <> .check-support>]>>>

<define put-brick-at
  <function [w h]
    <overall []
      <goal [support-for .w .h]>
      <put-brick-at .w .h>
      <assert [brick-at .w .h]>>>>
")
   (P "{译注: 原文中" (C "compile-build") "的第一个" (C "and") "之后多了一个右尖括号, 而整个定义的末尾则少了一个右尖括号.}")
   (P "验证" (C "compile-build") "的意图的INTENDER行动记录是:")
   (Cb "
<assert !'<is? !'<non-neg> w_>>
<assert !'<is? !'<non-neg> h_>>
enter intentions of repeat

Case 1: initial entry
<assert !'<is? 0 ww_>>
  <goal [wall 0 h_]>
    enter intentions of check-wall
      w' becomes 0
      h' becomes h_
      <goal !'<is? h_ 0>>
      FAIL
      <goal !'<is? 0 0>>

Case 2: Inductively assume
<assert [wall ww_ h_]>
enter conditional

  Case 1:
  <assert !'<is? w_ ww_>>
    <goal [wall w_ h_]>

  Case 2:
  <assert !'<not !'<is? w_ ww_>>>
    enter intentions of repeat

    Case 1: initial entry
    <assert !'<is? 0 hh_>>
      <goal [column ww_ hh_]>
        enter intentions of check-column
        w becomes ww_
        h' becomes hh_
        <goal !'<is? 0 hh_>>

    Case 2: inductively assume
    <assert [column ww_ hh_]>
    enter conditional

      Case 1:
      <assert !'<is? hh_ h_>>
        <assert !'<is? ww_1 !'<+ ww_ 1>>>
        <goal [wall ww_1 h_]>
        enter intentions of check-wall
          w' becomes ww_1
          h' becomes h_
          <goal !'<is? !'<+ ?h 1> h_1>>
          w becomes w_
          <goal [wall ww_ h_]>

      Case 2:
      <assert !'<not !'<is? hh_ h_>>>
        <goal [support-for ww_ hh_]>
        enter intentions of check-support
          w becomes ww_
          h becomes hh_
          <goal [column ww_ hh_]>
        <assert !'<is? hh_1 !'<+ hh_ 1>>>
        <goal [column ww_ hh_1]>
        enter intentions of check-column
          w becomes ww_
          h' becomes hh_1
          <goal !'<is? !'<+ ?h 1> hh_1>>
          h becomes hh_1
          <goal [column ww_ hh_1]>
")
   (P "请注意, 上面对于" (C "COMPILE-BUILD") "满足其意图的证明是相对于我们所构造的过程性模型而言的. 过程性模型由诸如"
      (C "PUT-BRICK-AT") "这样的过程构造而成. 过程性模型通过诸如" (C "CHECK-SUPPORT")
      "这样的对应规则与我们的面向目标的语言联系起来.")
   (P "抽象出来的过程的结构必须至少反映它所抽象自的PLANNER定理的结构. 因此, 对于一个" (C "for-proved")
      "循环的抽象将会生成一个递归方程, 而这个方程或许可以简化为一个循环. 抽象出来的函数中的某些递归主要是由问题的数据的结构生成的. "
      "如果我们认为标签" (C "column") "和" (C "height") "定义了函数, 那么这个证明本质上是通过递归归纳进行的. 在上面的过程中, "
      (C ".w") "是要砌的墙的宽度, " (C ".ww") "是遍历宽度的游动索引, " (C ".h") "是高度, 而" (C ".hh")
      "是遍历高度的游动索引. 将上面的过程中的意图用作子目标, 我们可以容易地看出这个过程的确会砌墙. "
      "请注意, 我们可以使用过程的行动记录 (在一个我们称为" (Q "行动记录拒斥")
      "的过程中) 来拒斥假的子目标, 这与Gelernter在他的几何定理证明器中使用图形的方式大致相同. 例如, 我们可以求值"
      (C* "<compile-build 1 2>" "<compile-build 2 1>") "和" (C "<compile-build 3 2>")
      ", 并记住这些求值的行动记录. 因此, 当考虑意图")
   (Cb "
<intent
  <or
    <is? .ww 0>
    <wall <sub1 .ww> .hh>>>
")
   (P "在" (C "<end column>") "求值之后立即求值的情况时, " (C "<is? .ww 0>")
      "将会为假, 因而不可能是一个可证的子目标, 即便它蕴涵这个意图. 子目标将会是证明"
      (C "[implies <not <is? .w 0>> <wall <sub1 .ww> .hh>]")
      ". 当然, 为了拒斥假的子目标而使用行动记录并不能帮助我们消除那些为真但不可证的子目标.")
   (SSec "7.2.2.4.2" "在所有层次上反转一个列表")
   (P "考虑一个过程" (C "r") "的以下行动记录:")
   (Cb "
<new [a]
<is? <monadic> <value a>> IS TRUE
SO <value a>>
")
   (P "因此, " (C "<r a>") "是" (C "a") ". {译注: 原文将最后一个右尖括号放在了" (C "IS TRUE") "之前, 应为笔误.}")
   (Cb "
<new [[n]]
<is? <monadic> <value [n]>> IS FALSE
  SO
    [
    {new [<rest <value [n]>>]
    <is? <monadic> <value []>> IS TRUE
      SO <value []>}
    <new [<<value [n]> 1>]
    <is? <monadic> <value n>> IS TRUE
      SO <value n>>]>
")
   (P "因此, " (C "<r [n]>") "是" (C "[n]") ".")
   (Cb "
<new [[a b]]
<is? <monadic> <value [a b]>> IS FALSE
  SO
    [
    {new [<rest <value [a b]>>]
    <is? <monadic> <value [b]>> IS FALSE
      SO
        [
        {<new [<rest <value [b]>>]
        <is? <monadic> <value []>> IS TRUE
          SO <value []>>}
        <new [<<value [b]> 1>]
        <is? <monadic> <value b>> IS TRUE
          SO <value b>>]}
    <new [<<value [a b]> 1>]
    <is? <monadic> <value a>> IS TRUE
      SO <value a>>]>
")
   (P "因此, " (C "<r [a b]>") "是" (C "[b a]") ".")
   (Cb "
<new [[[a]]]
<is? <monadic> <value [[a]]>> IS FALSE
  SO
    [
    {<new [<rest <value [[a]]>>]
    <is? <monadic> <value []>> IS TRUE
      SO []>}
    <new [<<value [[a]]> 1>]
    <is? <monadic> <value [a]>> IS FALSE
      SO
        [
        {<new [<rest <value [a]>>]
        <is? <monadic> <value []>> IS TRUE
          SO []>}
        <new [<<value [a]> 1>]
        <is? <monadic> <value a>> IS TRUE
          SO <value a>>]>]>
")
   (P "因此, " (C "<r [[a]]>") "是" (C "[[a]]") ".")
   (P "我们得到以下的行动记录树:")
   (Cb "
<new [x1]
if <is? <monadic> .x1>
  then .x1
  else
    [
    {new [x2 <rest .x1>]
    if <is? <monadic> .x2>
      then .x2
      else
        [
        {new [x3 <rest .x2>]
        if <is? <monadic> .x3>
          then .x3
          else...}
        <new [x4 <1 .x2>]
        if <is? <monadic> .x4>
          then .x4
          else...>]}
    <new [x5 <1 .x1>]
    if <is? <monadic> .x5>
      then .x5
      else
        [
        {new [x6 <rest .x5>]
        if <is? <monadic> .x6>
          then .x6
          else...}
        <new [x7 <1 .x5>]
        if <is? <monadic> .x7>
          then .x7
          else...>]>]>
")
   (P "通过等同不可区分的节点, 我们得到:")
   (Cb "
<define super-reverse
  <function [x]
    <cond
      [<is? <monadic> .x>
       .x]
      [¬\"else\"
       [{super-reverse <rest .x>}
        <super-reverse <1 .x>>]]>>>
")
   ))
