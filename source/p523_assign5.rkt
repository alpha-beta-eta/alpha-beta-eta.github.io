#lang racket
(provide p523_assign5.html)
(require SMathML "p523_utils.rkt")
(define (Ii s) (Mi s #:attr* '((mathvariant "italic"))))
(define $fv (Ii "fv"))
(define $63 (Mn "63"))
(define (TopRow . x*)
  (apply Tr (map (lambda (x) (Td #:attr* '((style "vertical-align: top")) x)) x*)))
(define (VRule lhs alt . alt*)
  (cons (TopRow (Nt lhs) "&#x27F6;" alt)
        (map (lambda (a) (TopRow "" "|" a)) alt*)))
(define (Ln k . html*)
  (keyword-apply Div '(#:attr*) `(((style ,(format "padding-left: ~aem" k)))) html*))
(define (Lines . html*) (apply Div html*))
(define Uvar* (Span (Nt "uvar") (Sup "*")))
(define LocalsLn (Ln 0 (Tt "(locals (") Uvar* (Tt ")")))
(define CompleteBody
  (Alt (Tt "(locate ([") (Nt "uvar") " " (Nt "Loc") (Tt "]") (Sup "*") (Tt ") ")
       (Nt "Tail") (Tt ")")))
(define (LocateLn k)
  (Ln k (Tt "(locate ([") (Nt "uvar") " " (Nt "fvar") (Tt "]") (Sup "*") (Tt ")")))
(define (FrameConflictLn k close)
  (Ln k (Tt "(frame-conflict ") (Nt "conflict-graph") " " (Nt "Tail") (Tt close)))
(define p523_assign5.html
  (TnTmPrelude
   #:title "P523 作业5"
   #:css "styles.css"
   (H1. "P523 作业5")
   (P523Head 5 "2009年2月12日")
   (H2 "翻译术语对照")
   (CTable
    (Row "英文" "中文")
    (Row "pass" "趟")
    (Row "verifier" "验证器")
    (Row "driver" "驱动程序")
    (Row "register allocation" "寄存器分配")
    (Row "register assignment" "寄存器指派")
    (Row "frame allocation" "帧分配")
    (Row "frame variable" "帧变量")
    (Row "frame location" "帧位置")
    (Row "frame pointer" "帧指针")
    (Row "spill / spilled" "溢出 / 被溢出的")
    (Row "spillable / unspillable" "可溢出的 / 不可溢出的")
    (Row "home" "归宿")
    (Row "temporary" "临时变量")
    (Row "calling conventions" "调用约定")
    (Row "nontail call" "非尾调用")
    (Row "call-live" "跨调用活跃")
    (Row "conflict graph" "冲突图")
    (Row "live analysis" "活跃分析")
    (Row "unique variable (uvar)" "唯一变量")
    (Row "machine constraint" "机器约束")
    (Row "instruction selection" "指令选择")
    (Row "simplify / select phase" "简化 / 选择阶段")
    (Row "move related" "传送相关")
    (Row "stub" "桩"))
   (H2. "背景" #:id "background")
   (P "寄存器与帧分配器的目标是: 尽可能把局部变量放进寄存器, 否则就放进帧位置. "
      "被放进帧位置的变量称为" (Em "被溢出的变量") ", 或者简称为" (Em "溢出")
      ", 因为它们放不进寄存器集合. 被溢出的变量不再是寄存器的候选者, "
      "但每当一个被溢出的变量被放进帧位置时, 可能需要添加额外的局部变量, "
      "作为这些被溢出的变量的加载和存储用的临时变量. 例如, 在x86_64上, 如果"
      "x和y在"
      (CodeB "(set! x (+ x y))")
      "中都被溢出了, 那么就必须为x或y引入一个临时变量, 即"
      (CodeB "(set! u y)
(set! x (+ x u))"))
   (P "这样的临时变量称为" (Em "不可溢出的") "变量, 因为它们必须被指派到寄存器. "
      "同一时刻活跃的不可溢出变量不会多于可用寄存器的数目, 所以总是可以做到这一点. "
      "必要时可以被溢出的变量称为" (Em "可溢出的") "变量.")
   (P "在寄存器分配结束时, 一部分原有的局部变量和所有不可溢出的变量都有了寄存器归宿, "
      "而其余原有的局部变量则有了帧归宿.")
   (P "寄存器与帧分配器的主体是一个迭代过程, 它反复尝试把尽可能多的变量指派到寄存器, "
      "并溢出那些放不下的变量.")
   (P "在迭代过程之前, 要先进行几项准备工作."
      (Ol (Li "改写程序以反映目标架构和运行时系统的调用约定, 例如, 使寄存器参数和帧参数变得显式. "
              "在这个过程中, 传出的非尾调用帧参数的位置不作指定, "
              "因为此时还无法确定非尾调用处的帧大小.")
          (Li "{译注: 原文此处的编号误作1.} "
              "构建一个帧冲突图, 把每个局部变量与同它冲突的其他局部变量和帧位置的列表关联起来. "
              "在这一阶段, 所有的局部变量都被悲观地假定为注定要放进帧中, "
              "所以这些集合把局部变量彼此联系起来, 并把它们与固定的帧位置联系起来. "
              "构建冲突集合需要用到活跃分析.")
          (Li "跨越非尾调用而活跃的变量 (称为" (Q "跨调用活跃")
              "的变量) 被认定为溢出, 并且每个都被指派一个特定的帧位置.")
          (Li "根据跨调用活跃变量的位置, 确定每一块非尾调用帧参数的位置. "
              "每一块都放在跨越相应调用而活跃的那些变量之上. "
              "在调用前后帧指针必须增加和减少的量也在这时确定.")))
   (P "迭代过程本身由四项任务组成."
      (Ol #:attr* '((start "5"))
          (Li "确定每个运算所要使用的指令, 并在必要处引入不可溢出的变量, "
              "例如, 在要求使用寄存器的地方用寄存器替换内存操作数. "
              "可溢出的变量和不可溢出的变量都被乐观地假定为寄存器.")
          (Li "构建一个寄存器冲突图, 把每个变量与同它冲突的变量和寄存器的列表关联起来.")
          (Li "尝试把每个不可溢出的和可溢出的变量指派到一个寄存器. "
              "如果成功, 迭代就终止, 编译器继续进行寄存器/帧分配之后的各趟. "
              "否则, 一部分可溢出的变量被溢出, 迭代继续进行帧分配.")
          (Li "使用迭代开始之前建立的帧冲突集合和传送集合, 把每个溢出指派到一个帧位置. "
              "过程从第5步继续.")))
   (P "我们的新趟执行任务2, 5和8. 我们在上一个作业中处理了任务6和7. "
      "实际上, 我们在编写测试用例时是在手工完成任务1, 3和4, "
      "但在后续的作业中我们会修改编译器, 让它接管这些任务.")
   (H2. "Scheme子集5" #:id "subset")
   (P "本周我们要处理的Scheme子集的文法与上周的文法相同:"
      (Grammar
       (Rule "Program"
             (Alt (Tt "(letrec ([") (Nt "label") (Tt " (lambda () ") (Nt "Body")
                  (Tt ")]") (Sup "*") (Tt ") ") (Nt "Body") (Tt ")")))
       (Rule "Body"
             (Alt (Tt "(locals (") Uvar* (Tt ") ") (Nt "Tail") (Tt ")")))
       (Rule "Tail"
             (Alt (Tt "(") (Nt "Triv") " " (Nt "Loc") (Sup "*") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Tail") " " (Nt "Tail") (Tt ")"))
             (Alt (Tt "(begin ") (Nt "Effect") (Sup "*") " " (Nt "Tail") (Tt ")")))
       (Rule "Pred"
             (Tt "(true)")
             (Tt "(false)")
             (Alt (Tt "(") (Nt "relop") " " (Nt "Triv") " " (Nt "Triv") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Pred") " " (Nt "Pred") (Tt ")"))
             (Alt (Tt "(begin ") (Nt "Effect") (Sup "*") " " (Nt "Pred") (Tt ")")))
       (Rule "Effect"
             (Tt "(nop)")
             (Alt (Tt "(set! ") (Nt "Var") " " (Nt "Triv") (Tt ")"))
             (Alt (Tt "(set! ") (Nt "Var") (Tt " (") (Nt "binop") " "
                  (Nt "Triv") " " (Nt "Triv") (Tt "))"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Effect") " " (Nt "Effect") (Tt ")"))
             (Alt (Tt "(begin ") (Nt "Effect") (Sup "*") " " (Nt "Effect") (Tt ")")))
       (Rule "Loc"
             (Alt (Nt "reg") " | " (Nt "fvar")))
       (Rule "Var"
             (Alt (Nt "uvar") " | " (Nt "Loc")))
       (Rule "Triv"
             (Alt (Nt "Var") " | " (Nt "int") " | " (Nt "label")))))
   (P "唯一变量 (" (I "uvar") "), 寄存器 (" (I "reg") "), 帧变量 (" (I "fvar")
      "), 标签 (" (I "label") "), 整数 (" (I "int") "), 二元运算符 (" (I "binop")
      ") 和关系运算符 (" (I "relop") ") 都与上一个子集相同.")
   (P "唯一的区别是, 在这个子集中, 文法表达式不再受x86_64目标架构的所有约束的限制, "
      "因为我们新的指令选择趟会在必要时改写代码, 使之遵守其中的大部分约束.")
   (P "不过, 仍有两条约束保留了下来: " (Code "sra") "的第二个操作数仍然必须是一个精确整数常量"
      $k ", " (&<= $0 $k $63) ", 而其他每个整数常量都必须是一个精确整数" $n ", "
      (&<= (&- (^ $2 $63)) $n (&- (^ $2 $63) $1)) ".")
   (H2. "要做的事" #:id "things-to-do")
   (P "为了处理新的源语言, 我们需要更新验证器 (去掉对大多数目标机器约束的检查), "
      "对下面这一趟作表面上的修改:"
      (CodeB "uncover-register-conflict")
      "对下面这些趟作少量修改:"
      (CodeB "assign-registers
finalize-locations")
      "并添加几个新的趟:"
      (CodeB "uncover-frame-conflict
introduce-allocation-forms
select-instructions
assign-frame
finalize-frame-locations"))
   (P "这看起来要做的事情很多, 但幸运的是, 新的趟中除了两个以外都是对现有的趟的改编. "
      "两个全新的趟是" (Code "introduce-allocation-forms") "和"
      (Code "select-instructions") ". 前者是平凡的, 而后者颇具挑战性. "
      "对现有的趟的修改都很直接.")
   (P (Ref "iterating") "描述这些趟如何协同完成迭代式的寄存器与帧分配过程, "
      "新的和修改过的趟在" (Ref "verify-scheme") "至" (Ref "finalize-locations")
      "中描述.")
   (H3. "迭代" #:id "iterating")
   (P "如果寄存器分配器未能把所有变量都指派到寄存器, 它就把其中一些溢出到帧中. "
      "这些变量被赋予帧归宿, 必要时引入不可溢出的变量来加载和存储这些溢出, "
      "然后重新运行寄存器分配器. 这个过程不断重复, 直到寄存器分配成功为止. "
      "虽然这通常需要一次或三次迭代, 但实际的迭代次数是不定的.")
   (P "到目前为止, 我们一直能够用一个扁平的趟的列表来向驱动程序描述编译器的结构. "
      "然而现在, 我们必须表达寄存器分配趟和帧分配趟的迭代. 为此, 我们要用上"
      (Code "compiler-passes") "参数的全部一般性, 它的调用方式如下所示."
      (CodeB "(compiler-passes '(" (I "spec") " ...))")
      "每个" (I "spec") "必须取下列形式之一."
      (Ul (Li (I "pass-name") ": 这告诉驱动程序在前一趟的输出上运行所指名的趟, "
              "以产生中间代码的一个新版本. 这是我们到目前为止唯一使用过的形式.")
          (Li (Code "(iterate " (I "spec") " ...)") ": 这告诉驱动程序反复运行"
              (I "spec") " ..., 每次重新运行" (I "spec") " ...时, 都把最后一个"
              (I "spec") "的输出用作第一个" (I "spec") "的输入.")
          (Li (Code "(break when " (I "predicate") ")")
              ": 这告诉驱动程序, 如果" (I "predicate")
              "应用于当前的中间程序时返回真, 就跳出当前的迭代 (如果不在"
              (Code "iterate") "形式之内, 就跳出编译器).")))
   (P "例如,"
      (CodeB "(compiler-passes '(a (iterate b (break when c?) d) e))")
      "使驱动程序在输入上运行" (Code "a") ", 并把它的输出交给" (Code "b") ". 如果"
      (Code "c?") "应用于" (Code "b") "的输出为真, 驱动程序就把" (Code "b")
      "的输出交给" (Code "e") "; 否则, 驱动程序把" (Code "b") "的输出交给"
      (Code "d") ", 把" (Code "d") "的输出交给" (Code "b") ", 然后再次在"
      (Code "b") "的输出上测试" (Code "c?") ", 如此等等.")
   (P "在我们的编译器中, 需要一直迭代, 直到每个" (Code "lambda")
      "表达式都完成为止, 即它的所有变量都被指派了寄存器位置或帧位置. "
      "有可能一个程序中某些" (Code "lambda") "表达式的变量在一趟之后就有了归宿, "
      "另一些在两趟之后才有, 还有一些要在两趟以上之后才有. 要查看是否所有的"
      (Code "lambda") "表达式都已完成, 我们可以使用下面的谓词"
      (Code "everybody-home?") "."
      (CodeB "(define-who everybody-home?
  (define all-home?
    (lambda (body)
      (match body
        [(locals (,local* ...)
           (ulocals (,ulocal* ...)
             (spills (,spill* ...)
               (locate (,home* ...)
                 (frame-conflict ,ct ,tail))))) #f]
        [(locate (,home* ...) ,tail) #t]
        [,x (error who \"invalid Body ~s\" x)])))
  (lambda (x)
    (match x
       [(letrec ([,label* (lambda () ,body*)] ...) ,body)
        (andmap all-home? `(,body ,body* ...))]
       [,x (error who \"invalid Program ~s\" x)])))"))
   (P "当" (Code "assign-registers") "成功地把寄存器指派给所有 (剩余的) 变量时, 它把寄存器归宿, "
      "连同其中已经记录的帧归宿, 一起记录在" (Code "locate")
      "形式中. 由于不再需要, 它还会丢掉" (Code "locals") ", " (Code "ulocals") ", "
      (Code "frame-conflict") "和" (Code "register-conflict") "形式, 只留下包在主体外面的"
      (Code "locate") "形式.")
   (P "因此, " (Code "everybody-home?") "谓词只需查看这些其他形式是否出现在任何"
      (Code "lambda") "主体或" (Code "letrec")
      "主体中, 如果没有出现, 就宣布大家确实都有了归宿.")
   (P "有了这个谓词, 我们就可以像下面这样为驱动程序定义编译器的各趟."
      (CodeB "(compiler-passes '(
  verify-scheme
  uncover-frame-conflict
  introduce-allocation-forms
  (iterate
    select-instructions
    uncover-register-conflict
    assign-registers
    (break when everybody-home?)
    assign-frame
    finalize-frame-locations)
  discard-call-live
  finalize-locations
  expose-frame-var
  expose-basic-blocks
  flatten-program
  generate-x86-64
))"))
   (H3. (Code "verify-scheme") #:id "verify-scheme")
   (P "这一趟必须修改, 去掉或调整那些验证输入满足机器约束的检查.")
   (H3. (Code "uncover-frame-conflict") #:id "uncover-frame-conflict")
   (P "这一趟为每个变量记录同它冲突的其他变量和帧位置 (帧变量) 的集合. 这一趟和"
      (Code "uncover-register-conflict") "很相似. 就主体表达式的处理而言, 唯一的区别是, 在"
      (Code "uncover-register-conflict") "用" (Code "register?") "寻找寄存器的地方, "
      (Code "uncover-frame-conflict") "用" (Code "frame-var?")
      "寻找帧变量. 你也许希望把发现冲突的代码从这个谓词中抽象出来, 创建一个两者都能使用的辅助函数.")
   (P "帧冲突记录在一个包在主体外面的新的" (Code "frame-conflict")
      "形式中. 因此, 文法中唯一的变化在于非终结符" (I "Body") ", 它现在如下所示."
      (Grammar
       (VRule "Body"
              (Lines LocalsLn
                     (FrameConflictLn 1 "))")))))
   (H3. (Code "introduce-allocation-forms") #:id "introduce-allocation-forms")
   (P "在寄存器与帧分配的每次迭代中, 指令选择趟把不可溢出的变量添加到需要寄存器归宿的变量集合中, "
      "而帧分配器为被溢出的变量指派位置. 前者记录在一个" (Code "ulocals")
      "形式中, 后者记录在一个" (Code "locate") "形式中. "
      "{译注: 原文本节两处写作" (Code "ulocal") ", 根据文法应为" (Code "ulocals") ".}")
   (P "由于这些形式在第二次及以后的迭代中都存在, 让它们在第一次迭代中也存在会比较方便. 因此, "
      (Code "introduce-allocation-forms") "只是用一个带有空的不可溢出变量列表的"
      (Code "ulocals") "形式和一个带有空的绑定列表的" (Code "locate")
      "形式把每个主体包起来. 这只影响文法的非终结符" (I "Body") ", 如下所示."
      (Grammar
       (VRule "Body"
              (Lines LocalsLn
                     (Ln 1 (Tt "(ulocals ()"))
                     (Ln 2 (Tt "(locate ()"))
                     (FrameConflictLn 3 "))))")))))
   (P "这是一个平凡的趟, 它只在每个" (I "Body") "上作表面的操作, 而不深入到" (I "Body")
      "内部的" (I "Tail") "表达式中.")
   (H3. (Code "select-instructions") #:id "select-instructions")
   (P "计算机架构对常量操作数的大小以及常量或内存操作数可以出现的上下文都有限制, "
      "偶尔还会限制在特定的上下文中可以使用哪些寄存器. "
      "这些限制决不应当影响高级源语言所能表达的东西, "
      "所以编译器必须在某个时候改写输入的代码, 使之遵守目标架构的限制. "
      "在某些情况下, 改写过程要求编译器引入必须被指派到寄存器的临时变量, "
      "所以这个过程合乎逻辑的发生位置是在寄存器分配之前.")
   (P "虽然实际的指令要到代码生成器运行时才会生成, "
      "但把代码改写成遵守目标架构的限制, 实质上就是在选择指令, 所以这个过程通常称为"
      (Em "指令选择") ".")
   (P "这一趟应当假定每个唯一变量" (I "uvar")
      "都会得到一个寄存器. 如果结果并非如此, 那么在寄存器分配器所溢出的变量被替换为固定的帧变量之后, "
      "这一趟会再次运行.")
   (P "这一趟的输出语言文法与输入语言文法相同, "
      "但我们在上一个作业的源语言中去掉的所有架构限制, 在这一趟之后都重新生效.")
   (P "这一趟可能没有什么优雅的写法, 因为它必然反映出x86_64架构的种种怪癖. "
      "我们建议你让每个辅助函数返回两个值: 改写后的表达式, 以及插入到改写后的代码中的不可溢出变量的集合. "
      "用helpers.ss中的过程" (Code "unique-name") "创建新的不可溢出变量. 在我们的实现中, 我们使用"
      (Code "(unique-name 't)") ", 这样每个不可溢出变量看起来都像" (Code "t." (I "n"))
      ", 但实际的名字并不重要, 只要它们是" (I "uvar") "就行. 此外, 凡是你的趟可能需要创建"
      (Code "begin") "表达式的地方, 都使用helpers.ss中的过程" (Code "make-begin")
      ", 这样就不会产生不必要的或嵌套的" (Code "begin") "表达式.")
   (P "你也许希望在可能时考虑运算符" (Code "+") ", " (Code "*") ", " (Code "logand")
      "和" (Code "logor") "的交换律, 以避免引入不必要的不可溢出变量. 例如, 如果遇到"
      (Code "(set! x.5 (- 3 x.5))") ", 你必须把它转换成类似下面这样的代码:"
      (CodeB "(begin
  (set! t.6 3)
  (set! t.6 (- t.6 x.5))
  (set! x.5 t.6))")
      "其中" (Code "t.6") "是一个新的不可溢出变量. 然而, 对于"
      (Code "(set! x.5 (+ 3 x.5))") ", 你只需交换操作数即可:"
      (CodeB "(set! x.5 (+ x.5 3))")
      "{译注: 原文此处写作" (Code "(set! x (+ x 3))") ", 应为笔误.}")
   (P "类似地, 对于某些关系运算符的调用, 你可以通过交换操作数并把比较的方向反过来, "
      "避免不必要的不可溢出变量, 例如" (Code "(&lt; 3 x.5)") "变成"
      (Code "(> x.5 3)") ".")
   (P "上周的" (Code "verify-scheme") "趟对于" (Code "select-instructions")
      "必须进行的某些检查来说, 可能是一个很好的参考.")
   (P "这一趟的输入语言文法与" (Code "introduce-allocation-forms")
      "的输出语言文法略有不同, 因为这一趟的输入也可能来自寄存器分配器的前一次迭代. "
      "在这种情况下, 一个或多个主体的寄存器与帧分配还没有完成, 但其他主体的可能已经完成了, "
      "因为任意两个主体所需的迭代次数可能不同. 此外, " (Code "ulocals")
      "形式中的不可溢出变量列表和" (Code "locate") "形式中的绑定列表可能非空. 这反映在"
      (I "Body") "的句法中."
      (Grammar
       (VRule "Body"
              (Lines LocalsLn
                     (Ln 1 (Tt "(ulocals (") Uvar* (Tt ")"))
                     (LocateLn 2)
                     (FrameConflictLn 3 "))))"))
              CompleteBody)))
   (P (I "Body") "的第一种形式是" (Em "未完成的") "形式, 用于仍需寄存器与帧分配器进一步处理的主体; "
      "第二种形式是" (Em "已完成的") "形式, 用于其变量都已被赋予位置的主体. "
      "对于后者, 这一趟只需在输出中原样重现该主体形式.")
   (P "这一趟的输出语言文法与输入语言文法相同. 不过, 如上所述, "
      "这一趟输出的程序的实际句法反映了x86_64架构的约束.")
   (H3. (Code "uncover-register-conflict") #:id "uncover-register-conflict")
   (P "与上一个作业一样, 这一趟的目标是记录每个变量与同它冲突的变量和寄存器之间的冲突. "
      "这个版本只在表面上有所不同, 即现在" (I "Body") "表达式外面有了更多的包装, 如上面给出的"
      (I "Body") "的文法所反映的那样.")
   (P "对于一个已完成的主体, 即只有一个" (Code "locate")
      "包装的主体, 这一趟只需在输出中原样重现该主体形式. 对于一个未完成的主体, 它应当处理"
      (I "Tail") "表达式, 并像前一个版本那样插入" (Code "register-conflict")
      "形式. 输出语言文法与输入语言文法的区别仅在于未完成的" (I "Body") "的句法中出现了"
      (Code "register-conflict") "形式."
      (Grammar
       (VRule "Body"
              (Lines LocalsLn
                     (Ln 1 (Tt "(ulocals (") Uvar* (Tt ")"))
                     (LocateLn 2)
                     (Ln 3 (Tt "(frame-conflict ") (Nt "conflict-graph"))
                     (Ln 4 (Tt "(register-conflict ") (Nt "conflict-graph") " "
                         (Nt "Tail") (Tt ")))))")))
              CompleteBody)))
   (H3. (Code "assign-registers") #:id "assign-registers")
   (P "这一趟与上一个作业相比有三处变化."
      (Ul (Li (I "Body") "的句法的变化基本上与" (Code "uncover-register-conflict") "相同,")
          (Li "寄存器指派算法必须考虑" (Code "ulocals") "形式中列出的不可溢出变量.")
          (Li "当有变量被溢出时, 它应当使用一个新的" (Code "spills")
              "包装, 在输出中产生一个溢出的列表, 而不是报错中止.")))
   (P "输入文法与" (Code "uncover-register-conflict")
      "的输出文法相同. 同样, 这一趟应当在输出中原样重现所有已完成的主体.")
   (P "对于未完成的主体, 它产生什么取决于它是否能为" (Code "locals") "和" (Code "ulocals")
      "形式中列出的所有可溢出和不可溢出变量找到寄存器. 如果能, 它应当产生一个已完成的主体, 其中只有"
      (Code "locate") "形式, 列出原有的帧位置和新的寄存器位置. 否则, 它应当产生一个未完成的主体, 并在一个"
      (Code "spills") "形式中给出被溢出的变量的列表. 它" (Em "不得")
      "记录它已经能够作出的指派, 因为这些指派在下一次迭代中很可能必须改变. 不过, 它"
      (Em "必须") "把被溢出的变量从" (Code "locals")
      "形式中去掉, 因为它们不再是寄存器的候选者. "
      "溢出的集合与可溢出变量的集合应当不相交, 并且它们的并应当与原来的可溢出变量的集合相同. "
      "不可溢出变量的列表不应改变. 这一趟还必须丢掉" (Code "register-conflict")
      "形式, 因为它在下一次迭代中肯定会改变. 因此, 输出语言文法如下."
      (Grammar
       (VRule "Body"
              (Lines LocalsLn
                     (Ln 1 (Tt "(ulocals (") Uvar* (Tt ")"))
                     (Ln 2 (Tt "(spills (") Uvar* (Tt ")"))
                     (LocateLn 3)
                     (FrameConflictLn 4 ")))))"))
              CompleteBody)))
   (P "这一趟必须把" (Code "ulocals")
      "形式中列出的不可溢出变量包括在它试图为之寻找寄存器归宿的变量集合中. "
      "当被迫从图中移除一个高度数的结点时, 它还必须避免选择不可溢出的变量, 因为不可溢出的变量"
      (Em "必须") "得到寄存器. 只要提供哪怕少数几个寄存器, 这就保证可行, "
      "因为不可溢出的变量的活跃范围很短, 因而只与很少的其他不可溢出变量冲突.")
   (H3. (Code "assign-frame") #:id "assign-frame")
   (P "如果" (Code "assign-registers") "未能为所有局部变量找到寄存器归宿, 就调用这一趟. "
      "必须为之指派帧位置的集合由" (Code "assign-registers") "产生的" (Code "spills")
      "包装给出.")
   (P "帧分配与寄存器分配相似, 但更简单, 因为所有结点都是低度数的, 这是由于帧位置的数目实际上是无限的. "
      "这意味着不会发生任何相当于溢出的事情. 这也意味着我们可以立即从图中简化掉所有结点, "
      "即我们可以跳过简化, 直接进入选择.")
   (P "另一方面, 寄存器分配器的简化阶段可以看作一种把变量排序的方式, "
      "与随机的顺序相比, 这个顺序旨在增加被指派到寄存器的变量的数目, 即减少溢出的数目. "
      "在帧分配器的输入上对变量排序可能也是值得的, 你也许希望试验不同的策略, 看看哪种效果最好. "
      "例如, 如果我们记录了变量之间的传送, 我们就会希望先为那些直接或间接地与固定帧位置传送相关的溢出选择位置. "
      "这减少了这样的可能性: 一个对该帧位置并无特别需要的冲突变量反而被指派到了该位置.")
   (P "选择阶段把溢出列表中的第一个变量指派到一个相容的帧位置 (帧变量). 如果变量"
      $x "不 (在帧冲突集合中) 直接与帧变量" $fv "冲突, 并且" $x "不与先前被指派到" $fv
      "的变量" $y "冲突, 那么" $x "就与" $fv "相容. 在作后一项判断时, "
      "必须考虑在先前的迭代中指派给帧变量的归宿, 它们记录在传入的" (Code "locate") "形式中.")
   (P "找到一个相容位置的简单办法是, 先确定" $x "不能被指派到的帧变量的集合, 然后从"
      (Code "fv0") "开始遍历帧变量, 找到一个不在该集合中的帧变量. helpers.ss中的过程"
      (Code "index->frame-var") "应当能简化这项工作.")
   (P "这一趟作出的指派应当添加到" (Code "locate") "形式中已有的指派里. 输出文法与"
      (Code "assign-registers") "的输出文法相同, 只是去掉了" (Code "spills") "形式."
      (Grammar
       (VRule "Body"
              (Lines LocalsLn
                     (Ln 1 (Tt "(ulocals (") Uvar* (Tt ")"))
                     (LocateLn 2)
                     (FrameConflictLn 3 "))))"))
              CompleteBody)))
   (H3. (Code "finalize-frame-locations") #:id "finalize-frame-locations")
   (P "这一趟在" (Code "assign-frame") "之后调用, 根据" (Code "locate")
      "形式, 把被分配到帧的变量的每次出现替换为相应的帧变量. 它与"
      (Code "finalize-locations") "基本相同, 只是这里的" (I "Body")
      "形式同样分为已完成和未完成两种, 而原来那一趟的" (I "Body") "形式总是已完成的形式. 此外, 这一趟不丢弃"
      (Code "locate") "形式, 因为如果有更多变量被溢出, "
      "寄存器与帧分配各趟在本次迭代中指派给帧变量的位置需要在下一次迭代中被考虑. "
      "因此, 这一趟的输出语言文法与前一趟的输出语言文法相同.")
   (P "这一趟还必须再作一处修改, 即它必须识别出它何时会产生如下形式的赋值:"
      (CodeB "(set! fv" (I "i") " fv" (I "i") ")")
      "当它会产生这样的赋值时, 它应当改为产生" (Code "(nop)")
      ", 因为这个赋值毫无用处. 这些" (Code "nop") "稍后会被"
      (Code "expose-basic-blocks") "清除掉.")
   (H3. (Code "finalize-locations") #:id "finalize-locations")
   (P "这一趟唯一的变化是避免产生从一个位置到它自身的传送, 即如下形式的赋值:"
      (CodeB "(set! " (I "loc") (Sub "1") " " (I "loc") (Sub "2") ")")
      "其中在完成所有替换之后, " (I "loc") (Sub "1") "和" (I "loc") (Sub "2")
      "是同一个位置. 所以, 例如, 如果" (Code "x") "已被指派到" (Code "rax") ", 那么"
      (CodeB "(begin
  (set! x 15)
  (set! x (+ x 5))
  (set! x rax)
  (r15))")
      "会变成:"
      (CodeB "(begin
  (set! rax 15)
  (set! rax (+ rax 5))
  (nop)
  (r15))"))
   (P "即使" (Code "locate") "形式可能为某些变量列出了帧位置, 所有的帧替换也都应当已经在迭代式的寄存器与帧分配过程中由"
      (Code "finalize-frame-locations")
      "完成了, 所以在这一趟中实际应当发生的替换只有寄存器替换. "
      "这不必影响代码的写法, 不过你可以利用这一事实, 创建一个只包含寄存器指派的环境.")
   (H2. "样板代码与运行时代码" #:id "boilerplate")
   (P "样板代码和运行时代码没有变化.")
   (H2. "测试" #:id "testing")
   (P "本作业的一小集不合法的和合法的测试已发布在" (Code "tests5.ss")
      "中. 你应当确保你的编译器的各趟至少在这集测试上能正常工作.")
   (H2. "编码提示" #:id "hints")
   (P "在开始之前, 研究一下在线编译器对若干例子的输出, "
      "包括含有多个主体的例子, 其中一些主体需要寄存器与帧分配趟的不止一次迭代. 下面就是这样一个例子:"
      (CodeB "(letrec ([f$1 (lambda ()
                (locals (x.1 y.2 z.3)
                  (begin
                    (set! x.1 1)
                    (set! y.2 2)
                    (set! rax (+ x.1 y.2))
                    (r15 rax rcx rdx rbx rbp rdi rsi r8 r9 r10
                         r11 r12 r13 r14))))])
  (locals () (f$1 rbp r15)))"))
   (P "我们建议你不要一下子处理所有的修改, 而是先对现有的趟作所需的修改; 添加"
      (Code "introduce-allocation-forms") "; 并放入" (Code "uncover-frame-conflict") ", "
      (Code "select-instructions") ", " (Code "assign-frame") "和"
      (Code "finalize-frame-locations")
      "的桩版本. 然后用不需要新的趟做任何事情的程序来测试, 即不违反架构约束, 也不溢出任何变量的程序. "
      "上一个作业中任何合法的测试都可以.")
   (P "一旦这些能够工作, 你就可以把桩版本逐个替换为能工作的版本. 你也许希望把"
      (Code "select-instructions")
      "留到最后, 因为其他的一切都相对直接, 但要注意, 一个看起来没有违反架构约束的源程序, "
      "在一些变量被溢出之后可能就违反了.")
   ))
