#lang racket
(provide p523_assign3.html)
(require SMathML "p523_utils.rkt")
(define p523_assign3.html
  (TnTmPrelude
   #:title "P523 作业3"
   #:css "styles.css"
   (H1. "P523 作业3")
   (P523Head 3 "2009年1月25日")
   (H2 "翻译术语对照")
   (CTable
    (Row "英文" "中文")
    (Row "pass" "趟")
    (Row "verifier" "验证器")
    (Row "code generator" "代码生成器")
    (Row "boilerplate code" "样板代码")
    (Row "run-time code" "运行时代码")
    (Row "driver" "驱动程序")
    (Row "jump table" "跳转表")
    (Row "unique variable (uvar)" "唯一变量")
    (Row "location" "位置")
    (Row "alias" "别名")
    (Row "live" "活跃")
    (Row "predicate" "谓词")
    (Row "nullary operator" "零元运算符")
    (Row "relational operator" "关系运算符")
    (Row "tail / predicate / effect context" "尾 / 谓词 / 效应上下文")
    (Row "running example" "贯穿始终的例子")
    (Row "tree walk" "树遍历")
    (Row "basic block" "基本块")
    (Row "two-way conditional jump" "双路条件跳转")
    (Row "join point" "汇合点")
    (Row "compare-and-branch instruction" "比较并分支指令")
    (Row "extended quasiquote" "扩展的准引用"))
   (H2. "背景" #:id "background")
   (P "直到现在, 我们在代码中都不得不使用像" (Code "rax") ", " (Code "r12") "和"
      (Code "fv3") "这样的变量名. 这些名字很难说是易记的. "
      "我们还不得不避免提出问题, 或者使用某种动态构造的跳转表来提问, 就像" (Code "tests2.ss")
      "中递归的阶乘例子那样. 这次作业通过增加一个新的" (Code "locate")
      "形式部分地解决了前一个问题, 并通过增加" (Code "if") "表达式完全解决了后一个问题.")
   (H2. "Scheme子集3" #:id "subset")
   (P "下面是我们本周要处理的扩充后的Scheme子集的文法."
      (Grammar
       (Rule "Program"
             (Alt (Tt "(letrec ([") (Nt "label") (Tt " (lambda () ") (Nt "Body")
                  (Tt ")]") (Sup "*") (Tt ") ") (Nt "Body") (Tt ")")))
       (Rule "Body"
             (Alt (Tt "(locate ([") (Nt "uvar") " " (Nt "Loc") (Tt "]") (Sup "*")
                  (Tt ") ") (Nt "Tail") (Tt ")")))
       (Rule "Tail"
             (Alt (Tt "(") (Nt "Triv") (Tt ")"))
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
   (P "唯一变量" (Nt "uvar") "是一个带有后缀的Scheme变量, 其后缀与标签的后缀类似, "
      "只不过后缀以" (Q (Code ".")) "而不是" (Q (Code "$")) "标记. "
      "也就是说, 唯一变量是一个名字形如" (I "prefix") (Code ".") (I "suffix")
      "的符号, 其中" (I "suffix") "是一个非空的数字序列, 且没有不必要的前导零, 例如"
      (Code "f.0") ", " (Code "minimal?.3") "或" (Code "destroy-instance!.50")
      ". 在同一个" (Nt "Body") "中, 每个uvar都必须有唯一的后缀, 但前缀不必唯一, 所以"
      (Code "f.1") "和" (Code "f.2") "可以在同一个" (Nt "Body") "中使用, 但"
      (Code "f.1") "和" (Code "g.1") "不行. " (Nt "Body") "中的每个uvar都应当恰好被"
      (Code "locate") "的一个绑定所绑定.")
   (P "寄存器 (" (Nt "reg") "), 帧变量 (" (Nt "fvar") "), 标签 (" (Nt "label")
      "), 整数 (" (Nt "int") ") 和二元运算符 (" (Nt "binop") ") 与上一个子集相同.")
   (P "文法中的表达式仍然受到x86_64目标架构的约束的限制, 这些约束如" (LINK "作业2" "p523_assign2.html") "中所述; "
      "此外, 这一架构对新的关系运算符也隐含着类似的约束.")
   (H2. "语义" #:id "semantics")
   (P "在我们的新子集中, " (Code "locate") "表达式看起来很像" (Code "let")
      "表达式, 但它并不像" (Code "let")
      "那样创建新的位置, 而是创建从左边的变量名到右边的位置的别名. "
      "换言之, 它说明了每个变量存放在哪里. 每个变量都必须被指派单一的位置, "
      "所以它在一个给定的" (Code "locate") "形式中至多只能作为左边出现一次. "
      "另一方面, 多个变量可以被指派到同一个位置, 也就是说, " (Code "x") "和" (Code "y")
      "可以都位于寄存器" (Code "rbx") "中. 当然, 程序员应当确保这种情况只在这些变量不同时活跃时发生, "
      "或者在已知这些变量同时活跃时持有相同的值时发生. (一个变量在它还可能被引用时是"
      (Em "活跃") "的.)")
   (P "在我们的新子集中, " (Code "if") "表达式的工作方式与Scheme中的" (Code "if")
      "表达式一样, 只是谓词表达式的集合受到一定限制. 谓词可以是零元运算符" (Code "(true)")
      ", 零元运算符" (Code "(false)") ", 一个二元关系运算符, 一个then部分和else部分都是谓词的"
      (Code "if") "表达式, 或者一个最后的子表达式是谓词的" (Code "begin") "表达式.")
   (P "谓词不能是变量引用或过程调用. 原因很简单: 我们希望我们的中间语言独立于原来的源语言, "
      "因而独立于真值和假值的任何特定表示. "
      "要让谓词位置上的变量引用或过程调用有意义, 我们就不得不确定这样一种表示.")
   (H2. "要做的事" #:id "things-to-do")
   (P "为了处理新的源语言, 我们需要更新验证器; 增加一个新的趟, 把每个uvar的出现替换为相应的位置; 更新"
      (Code "expose-frame-var") ", 使它能处理" (Code "if") "表达式, 谓词表达式, 以及效应上下文中的"
      (Code "begin") "表达式; 增加一个新的趟" (Code "expose-basic-blocks")
      ", 它重写程序, 以恢复跳转只出现在尾上下文中这一性质; 并修改" (Code "flatten-program")
      "和代码生成器, 使它们能处理条件跳转. 这些新的和修改过的趟在"
      (Ref "verify-scheme") "至" (Ref "generate-x86-64") "中描述.")
   (H3. (Code "verify-scheme") #:id "verify-scheme")
   (P "这一趟必须加以修改, 以反映新的Scheme子集的结构.")
   (H3. (Code "finalize-locations") #:id "finalize-locations")
   (P "这一趟把每个" (Code "locate") "形式的体中" (Nt "uvar") "的每次出现替换为相应的"
      (Code "Loc") ". 它还会丢弃" (Code "locate") "形式. 这一趟的输出的文法如下所示."
      (Grammar
       (Rule "Program"
             (Alt (Tt "(letrec ([") (Nt "label") (Tt " (lambda () ") (Nt "Tail")
                  (Tt ")]") (Sup "*") (Tt ") ") (Nt "Tail") (Tt ")")))
       (Rule "Tail"
             (Alt (Tt "(") (Nt "Triv") (Tt ")"))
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
             (Alt (Tt "(set! ") (Nt "Loc") " " (Nt "Triv") (Tt ")"))
             (Alt (Tt "(set! ") (Nt "Loc") (Tt " (") (Nt "binop") " "
                  (Nt "Triv") " " (Nt "Triv") (Tt "))"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Effect") " " (Nt "Effect") (Tt ")"))
             (Alt (Tt "(begin ") (Nt "Effect") (Sup "*") " " (Nt "Effect") (Tt ")")))
       (Rule "Loc"
             (Alt (Nt "reg") " | " (Nt "fvar")))
       (Rule "Triv"
             (Alt (Nt "Loc") " | " (Nt "int") " | " (Nt "label")))))
   (P "例子: 源程序"
      (CodeB "(letrec ([f$1 (lambda ()
                (locate ([x.1 r8] [y.2 r9])
                  (if (if (= x.1 1) (true) (> y.2 1000))
                      (begin (set! rax y.2) (r15))
                      (begin
                        (set! y.2 (* y.2 2))
                        (set! rax x.1)
                        (set! rax (logand rax 1))
                        (if (= rax 0) (set! y.2 (+ y.2 1)) (nop))
                        (set! x.1 (sra x.1 1))
                        (f$1)))))])
  (locate () (begin (set! r8 3) (set! r9 10) (f$1))))")
      "被转换为如下代码."
      (CodeB "(letrec ([f$1 (lambda ()
                (if (if (= r8 1) (true) (> r9 1000))
                    (begin (set! rax r9) (r15))
                    (begin
                      (set! r9 (* r9 2))
                      (set! rax r8)
                      (set! rax (logand rax 1))
                      (if (= rax 0) (set! r9 (+ r9 1)) (nop))
                      (set! r8 (sra r8 1))
                      (f$1))))])
  (begin (set! r8 3) (set! r9 10) (f$1)))"))
   (P "这个例子是特意构造的, 除了一个非空的" (Code "locate") "形式之外, 它还在"
      (Code "if") "表达式合法的全部三种上下文中都包含了" (Code "if") "表达式: "
      (Nt "Tail") ", " (Nt "Pred") "和" (Nt "Effect")
      ". 对于新的以及有重大更新的趟, 我们将把它用作贯穿始终的例子.")
   (H3. (Code "expose-frame-var") #:id "expose-frame-var")
   (P "取决于你如何编写这一趟, 它可能需要加以修改, 以反映" (Code "finalize-locations")
      "的输出的文法结构. 它" (Em "不") "需要处理" (Code "locate")
      "形式, 因为它们已被上一趟丢弃.")
   (P "如果你把这一趟写成了一个独立于文法结构的简单树遍历, 你应该不需要做任何改动.")
   (H3. (Code "expose-basic-blocks") #:id "expose-basic-blocks")
   (P "这一趟的目标是把语言归约为与上周" (Code "flatten-program")
      "的输入语言基本相同的语言, 只是增加了尾上下文中一种受限形式的" (Code "if")
      "表达式, 它们相当于双路条件跳转. 在此过程中, 它必须引入新的标签来处理条件控制流, "
      "并在顶层的" (Code "letrec") "中把这些标签绑定到过程, 这些过程表示每个跳转的目标处要执行的代码.")
   (P "下面的文法描述了这一趟输出的程序的中间语言."
      (Grammar
       (Rule "Program"
             (Alt (Tt "(letrec ([") (Nt "label") (Tt " (lambda () ") (Nt "Tail")
                  (Tt ")]") (Sup "*") (Tt ") ") (Nt "Tail") (Tt ")")))
       (Rule "Tail"
             (Alt (Tt "(") (Nt "Triv") (Tt ")"))
             (Alt (Tt "(if (") (Nt "relop") " " (Nt "Triv") " " (Nt "Triv")
                  (Tt ") (,label) (,label))"))
             (Alt (Tt "(begin ") (Nt "Effect") (Sup "*") " " (Nt "Tail") (Tt ")")))
       (Rule "Effect"
             (Alt (Tt "(set! ") (Nt "Loc") " " (Nt "Triv") (Tt ")"))
             (Alt (Tt "(set! ") (Nt "Loc") (Tt " (") (Nt "binop") " "
                  (Nt "Triv") " " (Nt "Triv") (Tt "))")))
       (Rule "Loc"
             (Alt (Nt "reg") " | " (Nt "disp-opnd")))
       (Rule "Triv"
             (Alt (Nt "Loc") " | " (Nt "int") " | " (Nt "label")))))
   (P "把这个文法与上一个文法比较, 你会看到以下几点."
      (Ul (Li (Nt "Tail") "表达式发生了微妙的变化: " (Code "if")
              "表达式的then部分和else部分不再是任意的" (Nt "Tail")
              "表达式, 而是对标签的调用 (跳转).")
          (Li (Nt "Pred") "表达式消失了. 唯一幸存的残余是" (Code "if")
              "表达式的测试部分中的" (Nt "relop") "调用.")
          (Li (Nt "Effect") "表达式被简化回两种形式的赋值.")))
   (P "我们之所以把这一趟叫做" (Code "expose-basic-blocks") ", 是因为这一趟实际上把含有任意嵌套的"
      (Code "if") "和" (Code "begin") "表达式的输入代码转换为只含有" (Em "基本块")
      "的代码, 基本块是只从顶部进入, 只从底部退出的代码序列. "
      "利用基本块可以做好几种有趣的优化, 我们不久就会着手做其中的一两种.")
   (P "下面是贯穿始终的例子程序在经过" (Code "expose-basic-blocks") "之后的代码应有的样子:"
      (CodeB "(letrec ([f$1 (lambda () (if (= r8 1) (c$8) (a$9)))]
         [c$8 (lambda () (c$6))]
         [a$9 (lambda () (if (> r9 1000) (c$6) (a$7)))]
         [c$6 (lambda () (begin (set! rax r9) (r15)))]
         [a$7 (lambda ()
                (begin
                  (set! r9 (* r9 2))
                  (set! rax r8)
                  (set! rax (logand rax 1))
                  (if (= rax 0) (c$3) (a$4))))]
         [c$3 (lambda () (begin (set! r9 (+ r9 1)) (j$5)))]
         [a$4 (lambda () (j$5))]
         [j$5 (lambda () (begin (set! r8 (sra r8 1)) (f$1)))])
  (begin (set! r8 3) (set! r9 10) (f$1)))"))
   (P "仔细研究这段代码, 并向你自己证明它 (a) 执行与输入程序相同的计算, 并且 (b) 具有输出文法所要求的形式.")
   (P "这样, 我们知道了这一趟的输入程序是什么样子, 也知道了从这一趟输出的程序应当是什么样子. "
      "挑战一如既往, 在于如何在保持输入程序的语义的同时, 从上一个文法得到新的文法. "
      "我们将在课堂上讨论这一点, 不过下面的建议应当能帮助你入门."
      (Ul (Li "处理" (Nt "Tail") ", " (Nt "Pred") "和" (Nt "Effect")
              "表达式的每个辅助函数都可能创建新的标签绑定, 所以每个辅助函数除了输出表达式之外, "
              "还需要返回一个绑定的列表. 代码可以用" (Code "values") "过程返回这两个值, 并用"
              (Code "match") "的" (Q "cata") "句法或" (Code "let-values")
              "来接收它们. 标签应当用" (Code "helpers.ss") "中的过程" (Code "unique-label") "来创建.")
          (Li "调用" (Nt "Pred") "辅助函数时需要传给它" (Q "真") "标签和" (Q "假") "标签. 如果"
              (Nt "Pred") "辅助函数遇到对关系运算符的调用, 它应当生成一个到这两个标签的双路条件跳转. 如果它遇到"
              (Code "(true)") "或" (Code "(false)") ", 它可以做一些简单得多的事.")
          (Li "调用" (Nt "Effect") "辅助函数时需要传给它一个由跟在它后面的输出表达式组成的列表, "
              "这样, 如果这个效应表达式是一个" (Code "if")
              "表达式, 它就可以把后面的代码打包起来并加上标签, 用作" (Code "if")
              "表达式的then部分和else部分的" (Q "汇合") "点.")))
   (H3. (Code "flatten-program") #:id "flatten-program")
   (P "这一趟必须加以扩展, 以处理尾上下文中的双路条件 (" (Code "if")
      ") 表达式以及无条件跳转, 把它们转换为相当于汇编语言中单标签的比较并分支指令的东西. "
      "它还应当加以修改, 把下一个letrec绑定 (如果有的话) 的标签考虑在内, 从而不产生不必要的跳转.")
   (P "新的跳转应当是以下两种形式之一."
      (CodeB "(if (" (I "relop") " " (I "Triv") " " (I "Triv") ") (" (I "label") "))
(if (not (" (I "relop") " " (I "Triv") " " (I "Triv") ")) (" (I "label") "))"))
   (P (Code "flatten-program") "应当根据跳转的目标来选择使用哪种形式. 如果其中一个目标与下一个要处理的"
      (Code "letrec") "绑定的标签是同一个标签, " (Code "flatten-program")
      "就应当产生一个到另一个目标的条件跳转, 必要时 (即跳转到" (Q "假")
      "标签时) 在关系运算符调用外面加上" (Code "not") "包装. 如果两个目标都与下一个要处理的"
      (Code "letrec") "绑定的标签不同, 它就应当产生一个到其中一个目标的条件跳转, "
      "后面跟着一个到另一个目标的绝对跳转. 例如, 如果" (Code "l$2") "是下一个"
      (Code "letrec") "绑定的标签, " (Code "(if (&lt; rax 3) (l$1) (l$2))") "应当产生"
      (CodeB "(if (&lt; rax 3) (jump l$1))")
      "而如果" (Code "l$1") "是下一个" (Code "letrec") "绑定的标签, 则应当产生"
      (CodeB "(if (not (&lt; rax 3)) (jump l$2))")
      "如果" (Code "l$1") "和" (Code "l$2") "都不是下一个" (Code "letrec")
      "绑定的标签, 它应当产生"
      (CodeB "(if (&lt; rax 3) (jump l$1))
(jump l$2)")
      "或者"
      (CodeB "(if (not (&lt; rax 3)) (jump l$2))
(jump l$1)")
      "两者之一.")
   (P "处理无条件跳转的代码也应当把它的跳转目标与下一个要处理的" (Code "letrec")
      "绑定的标签比较. 如果两者相同, 它就应当省略这个跳转, 以避免像下面这样的代码序列."
      (CodeB "(jump l$7)
l$7"))
   (P "标签不应当被省略, 因为它可能是另一个跳转的目标.")
   (P "在某些情况下, 这会导致输出中出现两个连续的标签, 我们仍然可能得到像下面这样的代码:"
      (CodeB "(jump l$7)
l$6
l$7"))
   (P "这没有关系" -- "我们很快就会增加一个优化趟, 它应当能防止这种情况出现.")
   (P "例子: 贯穿始终的例子的" (Code "flatten-program") "输出如下所示."
      (CodeB "(code
  (set! r8 3)
  (set! r9 10)
  f$1
  (if (not (= r8 1)) (jump a$9))
  c$8
  (jump c$6)
  a$9
  (if (not (> r9 1000)) (jump a$7))
  c$6
  (set! rax r9)
  (jump r15)
  a$7
  (set! r9 (* r9 2))
  (set! rax r8)
  (set! rax (logand rax 1))
  (if (not (= rax 0)) (jump a$4))
  c$3
  (set! r9 (+ r9 1))
  (jump j$5)
  a$4
  j$5
  (set! r8 (sra r8 1))
  (jump f$1))"))
   (H3. (Code "generate-x86-64") #:id "generate-x86-64")
   (P "这一趟必须加以修改, 以处理" (Code "flatten-program") "现在产生的条件跳转形式, 为此要使用"
      (Code "cmpq") "以及条件跳转指令" (Code "je") ", " (Code "jne") ", " (Code "jl") ", "
      (Code "jle") ", " (Code "jg") "和" (Code "jge") ".")
   (P "例子: 贯穿始终的例子的" (Code "generate-x86-64") "输出如下所示, 其中省略了样板代码. "
      "{译注: 原文此处写作" (Code "flatten-program") ", 应为笔误.}"
      (CodeB "    movq $3, %r8
    movq $10, %r9
L1:
    cmpq $1, %r8
    jne L9
L8:
    jmp L6
L9:
    cmpq $1000, %r9
    jle L7
L6:
    movq %r9, %rax
    jmp *%r15
L7:
    imulq $2, %r9
    movq %r8, %rax
    andq $1, %rax
    cmpq $0, %rax
    jne L4
L3:
    addq $1, %r9
    jmp L5
L4:
L5:
    sarq $1, %r8
    jmp L1"))
   (H2. "样板代码与运行时代码" #:id "boilerplate")
   (P "样板代码和运行时代码没有变化.")
   (H2. "编码提示" #:id "hints")
   (P "我们再次强烈建议你使用" (Code "match") ". 看看发布的部分" (LINK "作业2" "p523_assign2.html") "解答, 从中获得一些想法, "
      "了解如何利用" (Code "match") "的" (Q "cata")
      "和扩展的准引用, 来避免你在作业2的解答中可能做过的一些显式的映射和拼接.")
   (H2. "测试" #:id "testing")
   (P "这次作业的一小集不合法的和合法的测试已经发布在" (Code "tests3.ss")
      "中. 你应当确保你的编译器的各趟至少在这集测试上能正常工作.")
   (P "我们强烈建议你使用发布的驱动程序来自动化你的测试过程.")
   ))
