#lang racket
(provide p523_assign11.html)
(require SMathML "p523_utils.rkt")
(define p523_assign11.html
  (TnTmPrelude
   #:title "P523 作业11"
   #:css "styles.css"
   (H1. "P523 作业11")
   (P523Head 11 "2009年3月29日")
   (H2 "翻译术语对照")
   (CTable
    (Row "英文" "中文")
    (Row "pass" "趟")
    (Row "verifier" "验证器")
    (Row "primitive" "原语")
    (Row "value/predicate/effect primitive" "值/谓词/效应原语")
    (Row "context (value/effect/predicate)" "值/效应/谓词上下文")
    (Row "unique variable (uvar)" "唯一变量")
    (Row "label" "标签")
    (Row "free variable" "自由变量")
    (Row "jump" "跳转")
    (Row "consequent / alternative" "后件 / 替代")
    (Row "association list" "关联列表")
    (Row "boilerplate code" "样板代码")
    (Row "run-time code" "运行时代码"))
   (H2. "背景" #:id "background")
   (P "在这次作业中, 我们去掉对原语调用, 过程调用和quote常量可以出现的位置的限制, "
      "并为出现在" (Q "反常") "上下文中的这些表达式赋予含义, "
      "例如值上下文中的谓词原语调用, 或者效应上下文中的值原语调用. "
      "我们还推广了语言, 允许" (Code "letrec") "表达式出现在任何地方, 而不只是在顶层, "
      "尽管我们仍然不允许" (Code "lambda") "表达式含有自由变量.")
   (P "最后, 我们添加一个优化趟, 它消除" (Code "expose-basic-blocks")
      "在某些情况下产生的跳转到跳转的跳转.")
   (H2. "Scheme子集11" #:id "subset")
   (P "下面是本周我们要处理的Scheme子集的文法:"
      (Grammar
       (Rule "Program"
             (Nt "Expr"))
       (Rule "Expr"
             (Nt "label")
             (Nt "uvar")
             (Alt (Tt "(quote ") (Nt "Immediate") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Expr") " " (Nt "Expr") " " (Nt "Expr") (Tt ")"))
             (Alt (Tt "(begin ") (Nt "Expr") (Sup "*") " " (Nt "Expr") (Tt ")"))
             (Alt (Tt "(let ([") (Nt "uvar") " " (Nt "Expr") (Tt "]") (Sup "*")
                  (Tt ") ") (Nt "Expr") (Tt ")"))
             (Alt (Tt "(letrec ([") (Nt "label") (Tt " (lambda (") (Nt "uvar") (Sup "*")
                  (Tt ") ") (Nt "Expr") (Tt ")]") (Sup "*") (Tt ") ") (Nt "Expr") (Tt ")"))
             (Alt (Tt "(") (Nt "prim") " " (Nt "Expr") (Sup "*") (Tt ")"))
             (Alt (Tt "(") (Nt "Expr") " " (Nt "Expr") (Sup "*") (Tt ")")))
       (Rule "Immediate"
             (Alt (Nt "fixnum") " | " (Tt "()") " | " (Tt "#t") " | " (Tt "#f")))))
   (P "在同一个" (Nt "Program") "中, 由" (Code "letrec") "表达式绑定的每个" (Nt "label")
      "都必须有唯一的后缀, 由" (Code "lambda") "或" (Code "let") "表达式绑定的每个"
      (Nt "uvar") "也都必须有唯一的后缀.")
   (P (Nt "label") "在绑定它的" (Code "letrec") "表达式中处处可见. " (Nt "uvar")
      "在绑定它的" (Code "let") "或" (Code "lambda") "体中处处可见, 但嵌套的"
      (Code "lambda") "表达式之内除外. 因此, " (Nt "label") "可以自由出现在" (Code "lambda")
      "表达式之内, 但" (Nt "uvar") "不可以.")
   (P (Nt "fixnum") "是一个处于机器相关的范围之内的精确整数, 这个范围可以由helpers.ss中的"
      (Code "fixnum-bits") "确定.")
   (P "原语的集合" (Nt "prim") "是" (LINK "作业10" "p523_assign10.html")
      "中给出的值原语, 谓词原语和效应原语的集合的并.")
   (H2. "要做的事" #:id "things-to-do")
   (P "我们需要重写程序, 使之处于" (LINK "作业10" "p523_assign10.html")
      "的源语言之中, 这意味着我们需要把所有的" (Code "letrec")
      "表达式移到顶层, 并把代码重新组织为分开的" (Nt "Value") ", " (Nt "Pred") "和"
      (Nt "Effect") "上下文. 我们通过两个新的趟" (Code "lift-letrec") "和"
      (Code "normalize-context") "来实现这一点. 我们还必须添加一个优化趟"
      (Code "optimize-jumps") ", 它在" (Code "expose-basic-blocks") "之后运行, 以消除"
      (Code "expose-basic-blocks") "可能留下的跳转到跳转的跳转.")
   (H3. (Code "verify-scheme") #:id "verify-scheme")
   (P "这一趟必须更新以反映语言的变化.")
   (H3. (Code "lift-letrec") #:id "lift-letrec")
   (P "这一趟只是把所有的" (Code "letrec") "绑定从它们出现的地方移到一个包在最外层表达式外面的"
      (Code "letrec") "表达式中, 并在此过程中去掉所有内部的" (Code "letrec") "表达式.")
   (H3. (Code "normalize-context") #:id "normalize-context")
   (P "在这一趟的输入中, 任何表达式都可以出现在三种上下文中的任何一种之中:"
      (Ul (Li (I "效应") "上下文, 其中结果值是不需要的, 例如" (Code "begin")
              "中除最后一个以外的所有子表达式;")
          (Li (I "谓词") "上下文, 其中表达式决定控制流, 例如" (Code "if") "的测试部分; 以及")
          (Li (I "值") "上下文, 其中值是需要的, 例如" (Code "let") "的右手边.")))
   (P "由于任何表达式都可以出现在这三种上下文中的任何一种之中, " (Ref "subset")
      "给出的文法甚至不区分这些上下文.")
   (P "然而, 有些表达式在某些上下文中是没有意义的, 例如效应上下文中的常量. "
      "另一些则在我们朝着语言无关的代码前进时会成为问题. "
      "在编译器的机器无关部分中, 当" (Code "(&lt; 3 4)")
      "出现在值上下文中时, 编译器不能 (也不应该!) 知道要为它返回什么值. 应该返回"
      (Code "#t") "吗? 那就不是语言无关的了. 像C那样返回" (Code "1")
      "怎么样? 那也不是语言无关的. " (Code "(- 17 17)")
      "求值为真值还是假值? 过程调用返回的值中哪些是真, 哪些是假? "
      "编译器的语言无关部分没有办法知道.")
   (P "这一趟的目标是识别出上面三种不同的上下文, 并重写代码, "
      "使每种表达式只出现在适合该表达式的上下文中.")
   (P "伴随上下文的这种划分而来的是原语的划分. 对谓词原语 (例如" (Code "&lt;")
      ") 的调用只允许出现在谓词上下文中. 对值原语 (例如" (Code "+")
      ") 的调用只允许出现在值上下文中. 对效应原语 (例如" (Code "set-car!")
      ") 的调用只允许出现在效应上下文中. 我们的每个原语都属于这些类别之一.")
   (P "在输入语言中, Scheme原语" (Code "void") "既可以用作一个值 (表示未指明的值), "
      "也可以用作" (Q "no-op") " (无操作) 占位符, 例如在把单臂" (Code "if")
      "表达式表示为双臂" (Code "if") "表达式时. 在" (Code "normalize-context")
      "的输出中, 对于后一种用途, 用" (Code "(nop)") "代替对" (Code "void") "的调用.")
   (P "除了原语调用之外, 在这一趟的输出中还有其他几种表达式被限制在特定的上下文中"
      (Ul (Li "常量, 即" (Code "quote") "表达式, 只允许出现在值上下文中. "
              "它们在效应上下文中是不必要的, 在该上下文中直接丢弃, 即替换为" (Code "(nop)")
              ". 在谓词上下文中, " (Code "#f") "被替换为" (Code "(false)")
              ", 所有非假的常量被替换为" (Code "(true)") ".")
          (Li "变量引用和" (Code "label") "表达式只在值上下文中合法.")
          (Li "过程调用在值上下文和效应上下文中都合法, 但在谓词上下文中不合法.")))
   (P (Code "if") ", " (Code "begin") "或" (Code "let") "表达式可以出现在三种上下文中的任何一种之中.")
   (P "上下文的划分以及对每种上下文中可以出现什么的限制, 都反映在这一趟的输出的文法中, 它就是"
      (LINK "作业10" "p523_assign10.html") "的源语言的文法.")
   (P "下面这个人为构造的输入程序展示了" (Code "normalize-context") "的作用."
      (CodeB "(letrec ()
  (let ([x.1 '1] [y.2 '2] [a.3 '3] [b.4 '4] [p.5 (cons '#f '#t)])
    (begin
      (* (begin (set-car! p.5 '#t) x.1) y.2)
      (if (if (car p.5) (if (&lt; x.1 y.2) '#f '#t) '17)
          (if (= a.3 b.4) '#f '#t)
          (&lt;= y.2 x.1)))))"))
   (P "这个程序有好几处违反了" (Code "normalize-context") "所要强制实施的限制. 对"
      (Code "&lt;") "的调用被恰当地用来指挥交通, 决定其两臂中的哪一臂应当继续, 而对"
      (Code "&lt;=") "的调用却处在值上下文中. 对" (Code "*")
      "的调用出现在效应上下文中, 它在那里是无用的, 对" (Code "x.1") "和" (Code "y.2")
      "的引用也是如此. 对" (Code "car") "的调用出现在谓词上下文中, 但" (Code "car")
      "更适合被当作值原语. 最后, 表达式" (Code "'17")
      "出现在谓词上下文中, 几个quote的布尔常量也是如此.")
   (P "下面是" (Code "normalize-context") "为这个程序产生的结果."
      (CodeB "(letrec ()
  (let ([x.1 '1] [y.2 '2] [a.3 '3] [b.4 '4] [p.5 (cons '#f '#t)])
    (begin
      (set-car! p.5 '#t)
      (if (if (if (eq? (car p.5) '#f) (false) (true))
              (if (&lt; x.1 y.2) (false) (true))
              (true))
          (if (= a.3 b.4) '#f '#t)
          (if (&lt;= y.2 x.1) '#t '#f)))))"))
   (P "对" (Code "&lt;=") "的调用被替换成了一个等价的" (Code "if")
      "表达式, 它显式地计算出布尔值, 从而使所得的调用处于谓词上下文中. 对" (Code "*")
      "的调用以及对" (Code "x.1") "和" (Code "y.2") "的变量引用都被消除了. "
      "{译注: 原文此处写作" (Code "y.1") ", 应为" (Code "y.2") "的笔误.} 对" (Code "car")
      "的调用被替换成了" (Code "(if (eq? (car p.5) '#f) (false) (true))")
      ", 显式地测试其布尔值. 最后, 出现在谓词上下文中的常量都被相应地替换成了"
      (Code "(true)") "或" (Code "(false)") ".")
   (P "每种变换都是直接的, 并且一般地适用于类似种类的表达式. 谓词上下文中的任何常量都可以转换为"
      (Code "(true)") "或" (Code "(false)") ". 谓词上下文中任何其他产生值的表达式"
      (I "expr") "都可以转换为"
      (CodeB "(if (eq? " (I "expr") " '#f) (false) (true))")
      "值上下文中的任何谓词表达式" (I "expr") "都可以转换为"
      (CodeB "(if " (I "expr") " '#t '#f)"))
   (P "在效应上下文中, 常量, 变量和标签引用都可以转换为" (Code "(nop)")
      ", 但对于值原语和谓词原语的调用必须小心. 尽管调用本身可以丢弃, "
      "但其操作数必须为了其可能具有的效应而被求值. "
      "这可以通过在效应上下文中处理操作数, 并把所得的代码包在一个" (Code "begin")
      "表达式中来实现. 不必要的" (Code "(nop)") "应当用一个辅助函数"
      (Code "make-nopless-begin") "去掉."
      (CodeB "(define (make-nopless-begin x*)
  (let ([x* (remove '(nop) x*)])
    (if (null? x*)
        '(nop)
        (make-begin x*))))"))
   (P "输入表达式的集合很小, 但我们必须在三种上下文的每一种中考虑每种表达式, "
      "而且必须识别三种不同类别的原语. 对于每种上下文, 我们必须查找每种表达式, "
      "并以适合该上下文的方式处理它, 使输出语言符合上面所示的文法. "
      "因此, 这一趟的结构必然像我们已经写过的许多趟一样, 对" (Nt "Value") ", " (Nt "Pred")
      "和" (Nt "Effect") "上下文分别有各自的处理函数. 一般来说, "
      "一个趟的高层结构通常反映输出文法的结构, 尽管它必须处理的表达式的集合是由输入文法的结构决定的.")
   (H3. (Code "optimize-jumps") #:id "optimize-jumps")
   (P "当我们把" (Code "expose-basic-blocks") "加入编译器时, 我们决定不对后件或替代为"
      (Code "(nop)") ", " (Code "(true)") "或" (Code "(false)") "的" (Code "if")
      "表达式作特殊处理, 尽管如果我们那样做了, 这一趟会生成更好的代码. 我们这样做有两个原因: "
      "(1) 为了避免让一个已经很复杂的趟更加复杂, (2) 因为我们一般希望在专门执行优化的趟中进行优化. "
      "我们把优化放在专门的趟中, 是为了让它们可以在测试时被选择性地禁用, "
      "并让程序员在程序开发期间可以用运行时性能换取编译速度.")
   (P "在每一处我们本可以对" (Code "if") "表达式作特殊处理的地方, "
      (Code "expose-basic-blocks") "都会生成一个" (Code "letrec")
      "绑定, 绑定到一个只是跳转到另一个块的过程. 尽管这些额外的块不影响所生成代码的正确性, "
      "但它们确实会影响所生成代码的大小, 可能还有性能. 新的优化趟" (Code "optimize-jumps")
      "在" (Code "expose-basic-blocks") "之后运行, 消除这些不必要的跳转.")
   (P "例如, 假设我们有这样的程序:"
      (CodeB "(letrec ()
  (let ([x.1 '5])
    (if (if (= x.1 '6) (true) (if (= x.1 '5) (true) (= x.1 '4)))
        (+ x.1 x.1)
        (* x.1 2))))"))
   (P (Code "expose-basic-blocks") "为这个程序生成类似下面的代码:"
      (CodeB "(letrec ([c$9 (lambda () (c$5))]
         [a$10 (lambda () (if (= rax 40) (c$7) (a$8)))]
         [c$7 (lambda () (c$5))]
         [a$8 (lambda () (if (= rax 32) (c$5) (a$6)))]
         [c$5 (lambda () (begin (set! rax (+ rax rax)) (r15)))]
         [a$6 (lambda () (begin (set! rax (* rax 2)) (r15)))])
  (begin (set! rax 40) (if (= rax 48) (c$5) (a$10))))"))
   (P "其中两个" (Code "lambda") "体只由跳转组成. 经过" (Code "optimize-jumps")
      "之后, 这些" (Code "lambda") "体的绑定就不再出现了."
      (CodeB "(letrec ([a$10 (lambda () (if (= rax 40) (c$5) (a$8)))]
         [a$8 (lambda () (if (= rax 32) (c$5) (a$6)))]
         [c$5 (lambda () (begin (set! rax (+ rax rax)) (r15)))]
         [a$6 (lambda () (begin (set! rax (* rax 2)) (r15)))])
  (begin (set! rax 40) (if (= rax 48) (c$5) (a$10))))"))
   (P "除了删除绑定之外, 这一趟还把到" (Code "c$7") "和" (Code "c$9") "的跳转替换为到"
      (Code "c$5") "的跳转, 后者恰好是这两种情况下的最终目标.")
   (P "这一趟可以分三个逻辑步骤进行这项优化:"
      (Ul (Li "建立一个关联列表, 把每个体为跳转的" (Code "lambda")
              "表达式的标签映射到其目标标签; 并且")
          (Li "删除体为跳转的" (Code "lambda") "表达式的绑定; 并且")
          (Li "在其余的体中, 把每个到这些" (Code "lambda")
              "表达式之一的跳转的目标替换为直接跳到最终目标.")))
   (P "第一和第二个逻辑步骤可以同时进行, 但我们需要先建立关联列表, 才能进行最后一步.")
   (P "用上面的例子走一遍:"
      (CodeB "(letrec ([c$9 (lambda () (c$5))]
         [a$10 (lambda () (if (= rax 40) (c$7) (a$8)))]
         [c$7 (lambda () (c$5))]
         [a$8 (lambda () (if (= rax 32) (c$5) (a$6)))]
         [c$5 (lambda () (begin (set! rax (+ rax rax)) (r15)))]
         [a$6 (lambda () (begin (set! rax (* rax 2)) (r15)))])
  (begin (set! rax 40) (if (= rax 48) (c$5) (a$10))))"))
   (P "同时进行第一和第二步, 我们消除了" (Code "c$9") "和" (Code "c$7") "的"
      (Code "letrec") "绑定, 同时生成一个关联列表, 把" (Code "c$9") "映射到" (Code "c$5")
      ", 把" (Code "c$7") "也映射到" (Code "c$5") ". 于是, 我们的程序现在是:"
      (CodeB "(letrec ([a$10 (lambda () (if (= rax 40) (c$7) (a$8)))]
         [a$8 (lambda () (if (= rax 32) (c$5) (a$6)))]
         [c$5 (lambda () (begin (set! rax (+ rax rax)) (r15)))]
         [a$6 (lambda () (begin (set! rax (* rax 2)) (r15)))])
  (begin (set! rax 40) (if (= rax 48) (c$5) (a$10))))")
      "而关联列表是:"
      (CodeB "((c$9 . c$5) (c$7 . c$5))"))
   (P "接下来我们递归地遍历其余的体, 按照关联列表的指示重写跳转目标, 得到下面的最终结果."
      (CodeB "(letrec ([a$10 (lambda () (if (= rax 40) (c$5) (a$8)))]
         [a$8 (lambda () (if (= rax 32) (c$5) (a$6)))]
         [c$5 (lambda () (begin (set! rax (+ rax rax)) (r15)))]
         [a$6 (lambda () (begin (set! rax (* rax 2)) (r15)))])
  (begin (set! rax 40) (if (= rax 48) (c$5) (a$10))))"))
   (P "在建立关联列表和删除绑定的时候, 这一趟必须小心, 不要把参与一个环的跳转全部删除. "
      "例如, 如果" (Code "expose-basic-blocks") "的输出"
      (CodeB "(letrec ([f$1 (lambda () (f$2))]
         [f$2 (lambda () (f$1))])
  (f$1))")
      "被传给" (Code "optimize-jumps") ", 它一定不能把两个绑定都消除, 尽管它可以删除两者之一, 产生"
      (CodeB "(letrec ([f$2 (lambda () (f$2))]) (f$2))")
      "或者同构的"
      (CodeB "(letrec ([f$1 (lambda () (f$1))]) (f$1))"))
   (P "这一趟应当加在你的编译器中紧跟在" (Code "expose-basic-blocks") "之后的位置. "
      (Code "optimize-jumps") "的文法与" (Code "expose-basic-blocks")
      "的输出文法相同. 一般来说, 我们应当能够随意启用或禁用任何优化趟, 所以它的输入文法和输出文法必须相同.")
   (H2. "样板代码与运行时代码" #:id "boilerplate")
   (P "样板代码和运行时代码没有变化.")
   (H2. "测试" #:id "testing")
   (P "这次作业的一小集不合法的和合法的测试已经发布在" (Code "tests11.ss")
      "中. 你应当确保你的编译器的各趟至少在这集测试上能正常工作.")
   (H2. "编码提示" #:id "hints")
   (P "开始之前, 先研究在线编译器对若干例子的输出.")
   (P "使用" (Code "make-begin") "或" (Code "make-nopless-begin") "来避免嵌套的"
      (Code "begin") "表达式.")
   ))
