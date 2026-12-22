#lang racket
(provide p523_assign2.html)
(require SMathML "p523_utils.rkt")
(define $31 (Mn "31"))
(define $63 (Mn "63"))
(define (Bounds e n)
  (&<= (&- (^ $2 e)) n (&- (^ $2 e) $1)))
(define p523_assign2.html
  (TnTmPrelude
   #:title "P523 作业2"
   #:css "styles.css"
   (H1. "P523 作业2")
   (P523Head 2 "2009年1月20日")
   (H2 "翻译术语对照")
   (CTable
    (Row "英文" "中文")
    (Row "pass" "趟")
    (Row "verifier" "验证器")
    (Row "code generator" "代码生成器")
    (Row "boilerplate code" "样板代码")
    (Row "run-time system" "运行时系统")
    (Row "primitive" "原语")
    (Row "datum" "数据")
    (Row "successive refinement" "逐步求精")
    (Row "retarget" "重定向")
    (Row "frame variable" "帧变量")
    (Row "frame" "帧")
    (Row "frame pointer" "帧指针")
    (Row "stack pointer" "栈指针")
    (Row "label" "标签")
    (Row "machine constraint" "机器约束")
    (Row "instruction selection" "指令选择")
    (Row "tail call / tail position" "尾调用 / 尾位置")
    (Row "nontail call" "非尾调用")
    (Row "jump" "跳转")
    (Row "return address" "返回地址")
    (Row "displacement-mode operand" "位移模式操作数")
    (Row "base register" "基址寄存器")
    (Row "effect expression" "效应表达式"))
   (H2. "背景" #:id "background")
   (P "我们这学期的最终目标是一个编译器, 它处理下面的文法所描述的Scheme子集. "
      "在这个子集中, 常量是fixnum和布尔值, 而数据是fixnum, 布尔值, 空表, "
      "数据的序对和数据的向量. Fixnum是有限范围内的整数, 其范围由我们所选择的表示决定. "
      "原语是Scheme过程"
      (Code "*") ", " (Code "+") ", " (Code "-") ", " (Code "&lt;") ", "
      (Code "&lt;=") ", " (Code "=") ", " (Code ">=") ", " (Code ">") ", "
      (Code "add1") ", " (Code "sub1") ", " (Code "zero?") ", "
      (Code "boolean?") ", " (Code "integer?") ", " (Code "null?") ", "
      (Code "pair?") ", " (Code "procedure?") ", " (Code "vector?") ", "
      (Code "not") ", " (Code "eq?") ", " (Code "cons") ", " (Code "car") ", "
      (Code "cdr") ", " (Code "set-car!") ", " (Code "set-cdr!") ", "
      (Code "make-vector") ", " (Code "vector-length") ", " (Code "vector-ref") ", "
      (Code "vector-set!") "以及" (Code "void") "."
      (Grammar
       (Rule "Expr"
             (Nt "constant")
             (Alt (Tt "(quote ") (Nt "datum") (Tt ")"))
             (Nt "var")
             (Alt (Tt "(set! ") (Nt "var") " " (Nt "Expr") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Expr") " " (Nt "Expr") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Expr") " " (Nt "Expr") " " (Nt "Expr") (Tt ")"))
             (Alt (Tt "(begin ") (Nt "Expr") " " (Nt "Expr") (Sup "*") (Tt ")"))
             (Alt (Tt "(lambda (") (Nt "var") (Sup "*") (Tt ") ")
                  (Nt "Expr") " " (Nt "Expr") (Sup "*") (Tt ")"))
             (Alt (Tt "(let ([") (Nt "var") " " (Nt "Expr") (Tt "]") (Sup "*") (Tt ") ")
                  (Nt "Expr") " " (Nt "Expr") (Sup "*") (Tt ")"))
             (Alt (Tt "(letrec ([") (Nt "var") " " (Nt "Expr") (Tt "]") (Sup "*") (Tt ") ")
                  (Nt "Expr") " " (Nt "Expr") (Sup "*") (Tt ")"))
             (Alt (Tt "(") (Nt "primitive") " " (Nt "Expr") (Sup "*") (Tt ")"))
             (Alt (Tt "(") (Nt "Expr") " " (Nt "Expr") (Sup "*") (Tt ")")))))
   (P "在第一次作业中, 我们为一个小得多的Scheme子集编写了编译器, "
      "而这个子集 (按照设计) 恰好也是一种小型汇编语言的加括号版本. "
      "除了源程序验证器之外, 我们" (LINK "作业1" "p523_assign1.html") "的编译器由一个代码生成器组成, "
      "其输入用这种加括号的汇编语言表达, 因而代码生成器只不过是一个汇编代码格式化器而已. "
      "这正是代码生成器应有的样子. 如果我们给代码生成器更多的职责, 由于它本质上与特定的机器绑定, "
      "那么把编译器重定向到另一种机器时, 我们需要重写的代码就会超出必要的限度. "
      "所以, 尽管我们的代码生成器会逐渐扩大, 以处理更大的x86_64汇编代码子集, "
      "它仍会保持汇编代码格式化器的风格. 由于随着我们推广和扩展输入语言, "
      "它会变得越来越不像汇编代码, 我们需要在源程序验证器和代码生成器之间加入额外的趟, "
      "把语言归约为加括号的汇编代码.")
   (P "我们这学期的总体方法是, 通过一个逐步求精的过程, 扩展编译器所处理的Scheme子集, "
      "有时也让编译器生成的代码更加高效. 每周我们都会向编译器添加新的趟, 或增强已有的趟, 或者两者兼有.")
   (P "在这次作业中, 我们通过稍微扩展编译器所处理的源语言来开始这个过程, "
      "目标是让它更接近上面描述的最终的Scheme子集. "
      "这次作业的另一个目标是扩展代码生成器, 使它能处理更大的x86_64汇编语言子集. "
      "在某种意义上, 这是一个次要的目标, 因为如果不是为了处理更大的语言而必须这样做, "
      "我们就不会费心去扩展代码生成器. 另一方面, 我们越早把代码生成器充实起来, "
      "就能越早宣布它已完成, 并转向更高层次的任务. "
      "所以, 我们扩展后的源语言的设计着眼于向代码生成器提供某种接近最终版本的加括号汇编语言, "
      "也就是我们最终需要它处理的那种语言.")
   (H2. "Scheme子集2" #:id "subset")
   (P "下面是我们本周要处理的扩充后的Scheme子集的文法."
      (Grammar
       (Rule "Program"
             (Alt (Tt "(letrec ([") (Nt "label") (Tt " (lambda () ") (Nt "Tail")
                  (Tt ")]") (Sup "*") (Tt ") ") (Nt "Tail") (Tt ")")))
       (Rule "Tail"
             (Alt (Tt "(") (Nt "Triv") (Tt ")"))
             (Alt (Tt "(begin ") (Nt "Effect") (Sup "*") " " (Nt "Tail") (Tt ")")))
       (Rule "Effect"
             (Alt (Tt "(set! ") (Nt "Var") " " (Nt "Triv") (Tt ")"))
             (Alt (Tt "(set! ") (Nt "Var") (Tt " (") (Nt "Binop") " "
                  (Nt "Triv") " " (Nt "Triv") (Tt "))")))
       (Rule "Var"
             (Alt (Nt "reg") " | " (Nt "fvar")))
       (Rule "Triv"
             (Alt (Nt "Var") " | " (Nt "int") " | " (Nt "label")))))
   (P "寄存器" (Nt "reg") "是一个符号, 它命名x86_64的寄存器"
      (Code "rax") ", " (Code "rcx") ", " (Code "rdx") ", " (Code "rbx") ", "
      (Code "rbp") ", " (Code "rsi") ", " (Code "rdi") ", " (Code "r8") ", "
      (Code "r9") ", " (Code "r10") ", " (Code "r11") ", " (Code "r12") ", "
      (Code "r13") ", " (Code "r14") "和" (Code "r15") "之一. "
      "{译注: 原文此处的列表中没有" (Code "rax") ", 而在" (Code "rdi")
      "之后多出一个" (Q "|") ", 应为笔误; 这里按" (Code "helpers.ss")
      "中寄存器的定义补上了" (Code "rax") ".}")
   (P "帧变量" (Nt "fvar") "是一个名字形如" (Code "fv") (I "index")
      "的符号, 其中" (I "index") "是一个非空的数字序列, 且没有不必要的前导零, 例如"
      (Code "fv0") ", " (Code "fv3") "或" (Code "fv10")
      ". 帧变量用一个实际上无界的变量集合扩展了原先有限的寄存器变量集合.")
   (P "标签" (Nt "label") "是一个名字形如" (I "prefix") (Code "$") (I "suffix")
      "的符号, 其中" (I "suffix") "是一个非空的数字序列, 且没有不必要的前导零, 例如"
      (Code "f$0") ", " (Code "minimal?$3") ", " (Code "destroy-instance!$50")
      "或" (Code "$$$$17") ". 每个标签都必须有唯一的后缀, 但前缀不必唯一, 所以"
      (Code "f$1") "和" (Code "f$2") "可以在同一个程序中使用, 但" (Code "f$1")
      "和" (Code "g$1") "不行. 程序中的每个标签都应当恰好被" (Code "letrec")
      "的一个绑定所绑定.")
   (P "整数" (Nt "int") "是一个精确整数.")
   (P "二元运算符" (Nt "binop") "是" (Code "+") ", " (Code "-") ", " (Code "*") ", "
      (Code "logand") ", " (Code "logor") "和" (Code "sra") "之一. 其中除了"
      (Code "sra") "之外都是普通的Scheme原语; " (Code "sra") "代表"
      (Q "shift right arithmetic") " (算术右移), 它的定义在" (Code "helpers.ss") "中给出.")
   (P "文法中的表达式仍然受到x86_64目标架构特有的约束的限制. 具体来说:"
      (Ul (Li "在" (Tt "(set! ") (Nt "Var") (Tt " (") (Nt "op") " " (Nt "Triv" "1")
              " " (Nt "Triv" "2") (Tt "))") "中, " (Nt "Triv" "1") "必须与"
              (Nt "Var") "相同.")
          (Li "标签不能作为二元运算符的任何一个操作数.")
          (Li "在" (Tt "(set! ") (Nt "Var") " " (Nt "Triv") (Tt ")") "中, 如果"
              (Nt "Triv") "是标签, 那么" (Nt "Var") "必须是寄存器. (这是因为我们需要使用"
              (Code "leaq") "指令, 它要求目标是寄存器.)")
          (Li "在" (Tt "(set! ") (Nt "Var") " " (Nt "Triv") (Tt ")") "中, 如果"
              (Nt "Triv") "是整数" $n ", 那么要么 (a) " (Bounds $31 $n) ", 要么 (b) "
              (Bounds $63 $n) "且" (Nt "Var") "是寄存器.")
          (Li "对于" (Tt "(set! ") (Nt "Var") (Tt " (* ") (Nt "Triv") " " (Nt "Triv")
              (Tt "))") ", " (Nt "Var") "必须是寄存器.")
          (Li "对于" (Tt "(set! ") (Nt "Var") (Tt " (sra ") (Nt "Triv" "1") " "
              (Nt "Triv" "2") (Tt "))") ", " (Nt "Triv" "2") "必须是精确整数" $k ", "
              (&<= $0 $k $63) ". 二元运算符的任何其他整数操作数" $n "都必须是精确整数, "
              (Bounds $31 $n) ".")
          (Li "对于" (Tt "(") (Nt "Triv") (Tt ")") ", " (Nt "Triv") "不能是整数.")))
   (P "我们选择不把这些机器约束编码进文法, 因为我们希望保留将来以具有不同约束的其他机器为目标的可能性. "
      "从长远来看, 这些约束只会影响代码生成器和一个指令选择趟, 前者可以假定这些约束成立, "
      "而后者负责强制这些约束. 目前, 它们也影响我们的验证器, 当然还有我们能够编写的测试程序的集合.")
   (H2. "语义" #:id "semantics")
   (P "在我们的新子集中, " (Code "lambda") "表达式用来创建过程, 但这些过程与Scheme过程并不完全相同. "
      "首先, " (Code "lambda") "表达式出现在程序的顶层, 就像C程序中的函数. "
      "其次, 这些过程不接受显式的参数 (尽管它们可以在寄存器和帧变量中接收值). "
      "事实上, 这些过程只不过是带标签的代码块, 标签由" (Code "letrec")
      "形式指定. 这正是我们能够在汇编代码中直接表达的东西, 所以我们还没有偏离加括号的汇编语言太远.")
   (P "我们的新子集中的调用也是受限的, 首先是因为它们没有参数表达式, 其次是因为它们只出现在尾位置"
      -- "所以所有的调用都是尾调用. 尾调用有时被称为带参数的跳转. 我们的尾调用是"
      (Em "不带") "参数的跳转, 也就是说, 只是单纯的跳转. 同样, 这正是我们能够在汇编代码中直接表达的东西.")
   (P "为了处理帧变量, 运行时系统和样板代码相互配合, 把" (Code "rbp")
      "寄存器设置为一块栈区域的基址; 而为了让Scheme代码能够返回到样板代码, 寄存器"
      (Code "r15") " (我们的" (Q "返回地址寄存器") ") 被设置为一个" (Code "_scheme_exit")
      "标签的地址, 每个程序都必须 (通过尾调用) 跳转到这个标签, 才能返回到运行时系统. (见"
      (Ref "boilerplate") ".)")
   (P "一个有趣的问题是, 这个语言是否允许表达任意的计算, 也就是说, 它是否是图灵完备的. "
      "具体来说, 它能否表达无限循环, 然后根据某个变化的条件终止的程序? "
      "尽管有所有调用都是尾调用这一限制, 它能否以某种方式表达递归过程? 我们将在课堂上讨论这些问题.")
   (H2. "要做的事" #:id "things-to-do")
   (P "为了处理新的源语言, 我们需要更新验证器, 编写两个新的趟来把源语言归约为加括号的汇编语言, "
      "并更新代码生成器. 两个新的趟是" (Code "expose-frame-var") ", 它把帧变量" (Nt "fvar")
      "转换为显式的内存操作数, 以及" (Code "flatten-program")
      ", 它把代码展平为一个由标签和语句组成的直线序列. 这些新的和修改过的趟在"
      (Ref "verify-scheme") "至" (Ref "generate-x86-64") "中描述.")
   (H3. (Code "verify-scheme") #:id "verify-scheme")
   (P "这一趟必须加以修改, 以反映新的Scheme子集的结构, 以及限制" (Code "set!")
      "形式的句法的机器约束.")
   (H3. (Code "expose-frame-var") #:id "expose-frame-var")
   (P (Code "expose-frame-var") "的任务是把帧变量" (Nt "fv" "0") ", " (Nt "fv" "1")
      "等等的出现转换为位移模式操作数 (见" (I "X86_64 Primer") "), 以" (Code "rbp")
      "作为基址寄存器, 偏移量则基于帧变量的" (I "index") ". "
      "{译注: 原文此处写作" (Code "expose-frame-variable") ", 应为笔误.} "
      "由于我们的字是64位, 即8字节, " (Nt "fv" (I "i")) "的偏移量应当是"
      (&i* $8 $i) ", 例如, 对于" (Nt "fv" "0") ", " (Nt "fv" "1") ", " (Nt "fv" "2")
      "等等, 偏移量分别是0, 8, 16等等.")
   (P "关于帧和帧变量以及它们在整个体系中的位置, 见" (Ref "frame-variables") ".")
   (P "应当使用" (Code "helpers.ss") "中的过程" (Code "make-disp-opnd")
      "来构造位移模式操作数. 这个过程由" (Code "disp-opnd") "的" (Code "define-record")
      "形式产生, 一同产生的还有谓词" (Code "disp-opnd?") "以及访问器"
      (Code "disp-opnd-reg") "和" (Code "disp-opnd-offset") ".")
   (P "这一趟中没有其他变化.")
   (P "例子: 源程序"
      (CodeB "(letrec ([f$1 (lambda ()
                 (begin
                   (set! fv0 rax)
                   (set! rax (+ rax rax))
                   (set! rax (+ rax fv0))
                   (r15)))])
   (begin
     (set! rax 17)
     (f$1)))")
      "被转换为"
      (CodeB "(letrec ([f$1 (lambda ()
                 (begin
                   (set! #&lt;disp rbp 0> rax)
                   (set! rax (+ rax rax))
                   (set! rax (+ rax #&lt;disp rbp 0>))
                   (r15)))])
   (begin
     (set! rax 17)
     (f$1)))")
      "其中" (Code "#&lt;disp ") (I "reg") " " (I "offset") (Code ">")
      "是位移模式操作数的打印句法.")
   (H3. (Code "flatten-program") #:id "flatten-program")
   (P "这一趟把我们的源语言现在略带嵌套的结构展平为更接近汇编语言的结构: 没有"
      (Code "letrec") ", 没有" (Code "begin") "形式, 调用变成显式的跳转, "
      "过程的名字变成标签形式. 它产生单个" (Code "code")
      "形式, 其中包含由标签, 效应表达式和跳转组成的序列, " (Code "letrec")
      "的体的代码出现在最前面, 后面依次是每个" (Code "lambda") "表达式的体, 并以其标签为前缀.")
   (P "例子: " (Code "expose-frame-var") "的输出"
      (CodeB "(letrec ([f$1 (lambda ()
                 (begin
                   (set! #&lt;disp rbp 0> rax)
                   (set! rax (+ rax rax))
                   (set! rax (+ rax #&lt;disp rbp 0>))
                   (r15)))])
   (begin
     (set! rax 17)
     (f$1)))")
      "被转换为如下代码."
      (CodeB "(code
  (set! rax 17)
  (jump f$1)
  f$1
  (set! #&lt;disp rbp 0> rax)
  (set! rax (+ rax rax))
  (set! rax (+ rax #&lt;disp rbp 0>))
  (jump r15))"))
   (H3. (Code "generate-x86-64") #:id "generate-x86-64")
   (P "这一趟必须加以修改, 以处理代替" (Code "begin") "形式的" (Code "code")
      "形式 (这是平凡的), 并增加对标签, 跳转以及新的运算符" (Code "logand") ", "
      (Code "logor") "和" (Code "sra") "的处理.")
   (P "例子: " (Code "flatten-program") "的输出"
      (CodeB "(code
  (set! rax 17)
  (jump f$1)
  f$1
  (set! #&lt;disp rbp 0> rax)
  (set! rax (+ rax rax))
  (set! rax (+ rax #&lt;disp rbp 0>))
  (jump r15))")
      "被转换为如下代码."
      (CodeB "    movq $17, %rax
    jmp L1
L1:
    movq %rax, 0(%rbp)
    addq %rax, %rax
    addq 0(%rbp), %rax
    jmp *%r15"))
   (H2. "样板代码" #:id "boilerplate")
   (P "样板代码变得更复杂了, 首先是因为我们意识到还有一些x86_64寄存器 ("
      (Code "rbx") "和" (Code "r12") "-" (Code "r15")
      ") 是我们本应保存却没有保存的, 其次是因为" (Code "rbp")
      "必须被设置为运行时系统所创建的栈的基址 (运行时系统在第一个C参数寄存器" (Code "rdi")
      "中传入它), 再次是因为返回地址必须放在寄存器" (Code "r15") "中."
      (CodeB "    .globl _scheme_entry
_scheme_entry:
    pushq %rbx
    pushq %rbp
    pushq %r12
    pushq %r13
    pushq %r14
    pushq %r15
    movq %rdi, %rbp
    leaq _scheme_exit(%rip), %r15
    " (I "生成的代码") "
_scheme_exit:
    popq %r15
    popq %r14
    popq %r13
    popq %r12
    popq %rbp
    popq %rbx
    ret"))
   (H2. "运行时系统" #:id "runtime")
   (P "新的运行时系统在文件" (Code "runtime.c")
      "中. 它比上周的运行时系统更复杂, 因为它负责为栈创建存储空间, "
      "并把栈的地址传给样板代码, 以便设置为" (Code "rbp")
      "寄存器的初始值. 它还建立一块堆区域, 并把堆区域的基址作为第二个参数传给样板代码, "
      "不过样板代码目前忽略这个参数, 因为我们还不需要堆.")
   (H2. "编码提示" #:id "hints")
   (P "即使你在第一次作业中没有使用" (Code "match") ", 这次也应当使用它. 看看"
      (I "Using match") "和发布的" (LINK "作业1" "p523_assign1.html") "的解答" (Code "a1.ss") ", 它们能帮助你入门.")
   (P "我们在" (Code "helpers.ss") "中发布了一套辅助工具, 包括上面描述的"
      (Code "make-disp-opnd") "过程, 寄存器, 帧变量和标签的谓词, 以及我们的一套"
      (Code "emit") "宏, 你大概会发现它们相当好用. 所有辅助工具都在文件开头有文档说明.")
   (H2. "测试" #:id "testing")
   (P "这次作业的一小集不合法的和合法的测试已经发布在" (Code "tests2.ss")
      "中. 你应当确保你的编译器的各趟至少在这集测试上能正常工作.")
   (P "为了便于测试, 寄存器和一组默认的帧变量 (" (Code "fv0") "到" (Code "fv100")
      ") 在" (Code "helpers.ss") "中有预先定义. 帧变量被设置为宏, "
      "它们操作一个表示栈的向量中的元素, 以存放在" (Code "rbp")
      "中的下标为基址. 所以, 如果" (Code "rbp") "被设置为零, " (Code "fv0")
      "访问栈的第一个元素, " (Code "fv1") "访问第二个, 依此类推.")
   (H2. "关于帧变量的更多内容" #:id "frame-variables")
   (P "我们可用的15个寄存器对于大多数过程来说已经绰绰有余. 毕竟, 有多少过程真的会同时使用超过15个变量呢? "
      "去看看你写过的最近50个过程吧. 很可能它们全都用15个变量就够了.")
   (P "但是, 当一个过程确实需要超过15个变量时会怎样? 当一个过程调用第二个过程, "
      "第二个又调用第三个, 依此类推, 而整条调用链合起来需要超过15个变量时会怎样? "
      "如果一个过程非尾递归地调用自身, 深度不定, 会怎样? "
      "如果一个过程调用一个库过程, 却完全不知道这个库过程使用多少个或者哪些寄存器, 会怎样?")
   (P "答案是, 每个过程在被调用时都会得到一组称为" (Em "帧")
      "的内存位置, 并且为了支持递归, 这些帧存放在一个" (Em "栈")
      "上. 这可以有很多种工作方式. 例如, 一个过程在被调用时, 可能通过减小栈指针来分配它可能需要的全部空间, "
      "然后在返回时通过增大栈指针来释放这些空间. 或者它也可能按需在栈上分配和释放空间. "
      "无论如何, 一个过程在其执行的任意给定时刻所占据的空间, 都被看作该过程在那一时刻的帧.")
   (P "在我们的编译器中, 我们将使用" (Em "帧指针")
      "来代替栈指针, 帧指针总是指向过程的帧的基址. 如果过程进行非尾调用, "
      "它将确保在非尾调用返回时可能需要用到的所有变量值都保存在它的帧中, "
      "把帧指针调整到所保存的值之上的某个位置, 进行调用, 最后在调用返回时把帧指针调整回它自己的帧的基址.")
   (P "关于这个过程, 我们以后还会有更多要说的. 目前, 编译器不需要支持非尾调用, "
      "所以我们不必担心调整帧指针的问题. 本质上, 我们只需要单独的一个帧, "
      "因为每个过程在通过尾调用被调用时都可以重用其调用者的帧.")
   (P "不过, 我们确实需要留出一个寄存器用作帧指针, 为此我们使用机器的设计者本来就打算用于这一目的的寄存器, 即"
      (Code "rbp") "寄存器. 我们将假定运行时系统已经为我们所需的单个帧提供了空间, "
      "并且样板代码已经把帧的基址放进了" (Code "rbp") "寄存器. "
      "{译注: 原文此处写作" (Code "bfp") ", 应为笔误.}")
   ))
