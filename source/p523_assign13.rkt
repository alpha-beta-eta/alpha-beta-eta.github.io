#lang racket
(provide p523_assign13.html)
(require SMathML "p523_utils.rkt")
(define p523_assign13.html
  (TnTmPrelude
   #:title "P523 作业13"
   #:css "styles.css"
   (H1. "P523 作业13")
   (P523Head 13 "2009年4月12日")
   (H2 "翻译术语对照")
   (CTable
    (Row "英文" "中文")
    (Row "pass" "趟")
    (Row "boilerplate code" "样板代码")
    (Row "run-time code" "运行时代码")
    (Row "optimization" "优化")
    (Row "anonymous lambda" "匿名lambda")
    (Row "direct call" "直接调用")
    (Row "indirect call" "间接调用")
    (Row "anonymous call" "匿名调用")
    (Row "known call" "已知调用")
    (Row "known procedure" "已知过程")
    (Row "call site" "调用点")
    (Row "callee" "被调用者")
    (Row "operator position" "运算符位置")
    (Row "macro expander" "宏展开器")
    (Row "closure" "闭包")
    (Row "closed procedure" "封闭过程")
    (Row "free variable" "自由变量")
    (Row "unique variable (uvar)" "唯一变量")
    (Row "continuation" "延续")
    (Row "heap allocation" "堆分配")
    (Row "jump" "跳转")
    (Row "label" "标签")
    (Row "location" "位置")
    (Row "primitive" "原语")
    (Row "sound" "可靠的"))
   (H2. "背景" #:id "background")
   (P "在这次作业中, 我们推广我们的语言, 允许" (Code "lambda")
      "表达式出现在其他表达式可以出现的任何地方, 也就是说, 不再只是作为"
      (Code "letrec") "绑定的右边.")
   (P "我们还添加两个优化趟, 一个把直接的" (Code "lambda") "应用转换为"
      (Code "let") "表达式, 另一个在被调用者已知的调用点把间接调用替换为对标签的直接调用.")
   (H2. "Scheme子集13" #:id "subset")
   (P "下面是我们本周要处理的Scheme子集的文法:"
      (Grammar
       (Rule "Program"
             (Alt (Nt "Expr")))
       (Rule "Expr"
             (Alt (Nt "uvar"))
             (Alt (Tt "(quote ") (Nt "Immediate") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Expr") " " (Nt "Expr") " " (Nt "Expr") (Tt ")"))
             (Alt (Tt "(begin ") (Nt "Expr") (Sup "*") " " (Nt "Expr") (Tt ")"))
             (Alt (Nt "Lambda"))
             (Alt (Tt "(let ([") (Nt "uvar") " " (Nt "Expr") (Tt "]") (Sup "*")
                  (Tt ") ") (Nt "Expr") (Tt ")"))
             (Alt (Tt "(letrec ([") (Nt "uvar") " " (Nt "Lambda") (Tt "]") (Sup "*")
                  (Tt ") ") (Nt "Expr") (Tt ")"))
             (Alt (Tt "(") (Nt "prim") " " (Nt "Expr") (Sup "*") (Tt ")"))
             (Alt (Tt "(") (Nt "Expr") " " (Nt "Expr") (Sup "*") (Tt ")")))
       (Rule "Lambda"
             (Alt (Tt "(lambda (") (Nt "uvar") (Sup "*") (Tt ") ") (Nt "Expr") (Tt ")")))
       (Rule "Immediate"
             (Alt (Nt "fixnum") " | () | " (Tt "#t") " | " (Tt "#f")))))
   (P "原语的集合以及对唯一变量和fixnum的约束都不变.")
   (H2. "要做的事" #:id "things-to-do")
   (P "在作业12的源语言中, " (Code "lambda") "表达式只能出现在" (Code "letrec")
      "绑定的右边, 因此本周的趟必须设法保证这一点. 我们分两步来做: "
      "先给每个匿名的" (Code "lambda") "一个名字 (" (Code "remove-anonymous-lambda")
      "), 然后把右边是" (Code "lambda") "表达式的" (Code "let") "绑定转换为"
      (Code "letrec") "绑定 (" (Code "sanitize-binding-forms") ").")
   (P "我们在" (Code "optimize-direct-call") "和" (Code "optimize-known-call")
      "中进行直接调用优化和已知调用优化.")
   (H3. (Code "verify-scheme") #:id "verify-scheme")
   (P "这一趟必须更新, 以反映语言的变化, 也就是说, 允许" (Code "lambda")
      "表达式出现在其他表达式可以出现的任何地方.")
   (H3. (Code "optimize-direct-call") #:id "optimize-direct-call")
   (P "在消除匿名的" (Code "lambda") "表达式之前, 我们有机会优化那些出现在应用的运算符位置上的"
      (Code "lambda") "表达式. 这些直接的" (Code "lambda")
      "应用常常是由宏展开器引入的, 宏展开器在编译之前把程序从丰富的源语言翻译成由编译器本体处理的更简单的核心语言. "
      "直接调用也可能产生于编译器较早的变换.")
   (P "例如, " (Code "let") "表达式常常被宏展开器翻译成如下形式."
      (CodeB "(let ((" (I "x") " " (I "e") ") ...) " (I "body") ")  &rarr;  ((lambda (" (I "x")
             " ...) " (I "body") ") " (I "e") " ...)"))
   (P "这一趟进行相反的变换. 例如,"
      (CodeB "((lambda (x.1) x.1) '3)  &rarr;  (let ([x.1 '3]) x.1)"))
   (P "这就把原本会是对匿名" (Code "lambda") "的匿名调用替换成了一个简单的" (Code "let")
      "表达式. 从实际效果上说, 这个变换避免了一次不必要的堆分配, 一次间接跳转, "
      "以及 (当体中有自由变量时) 一些额外的间接内存访问. "
      "如果这个表达式被频繁求值, 这个几乎平凡的优化所带来的节省可能相当可观.")
   (P "进行这个优化很简单, 只需识别出直接应用的模式并把它转换为" (Code "let")
      ". 只有当" (Code "lambda")
      "表达式的形式参数的个数与外围调用的实际参数的个数相符时, 才应当进行这个变换.")
   (H3. (Code "remove-anonymous-lambda") #:id "remove-anonymous-lambda")
   (P "这一趟为每个不作为" (Code "let") "或" (Code "letrec")
      "表达式的右边出现的" (Code "lambda") "表达式引入一个唯一的名字. 它通过下面的变换做到这一点."
      (CodeB "(lambda (" (I "formal") " ...) " (I "body") ")  &rarr;
  (letrec ([" (I "anon") " (lambda (" (I "formal") " ...) " (I "body") ")])
    " (I "anon") ")")
      "其中" (I "anon") "是一个新的唯一变量.")
   (P "例如:"
      (CodeB "(let ([f.3 (lambda (x.1)
             (lambda (y.2)
               (+ x.1 y.2)))])
  ((f.3 '3) '8))")
      "变为"
      (CodeB "(let ([f.3 (lambda (x.1)
             (letrec ([anon.4 (lambda (y.2) (+ x.1 y.2))])
               anon.4))])
  ((f.3 '3) '8))"))
   (P "尽管在这一趟之前运行的" (Code "optimize-direct-call")
      "会消除出现在运算符位置上的匿名" (Code "lambda") "表达式, 我们在这里并不依赖这一点, 因为"
      (Code "optimize-direct-call") "是一个优化趟, 有可能没有启用.")
   (H3. (Code "sanitize-binding-forms") #:id "sanitize-binding-forms")
   (P "到这里, 所有的" (Code "lambda")
      "表达式都有了名字, 这是朝着最终目标迈出的重要一步, 最终目标是用一个带标签的代码块来表示每个过程的代码. "
      "然而, 为了产生一个用编译器其余部分所接受的语言写成的程序, 这些名字必须全部由"
      (Code "letrec") "给出, 也就是说, " (Code "lambda") "表达式必须只作为"
      (Code "letrec") "绑定的右边出现, 而绝不能作为" (Code "let") "绑定的右边出现.")
   (P "为此, 我们把每个" (Code "let") "表达式的绑定划分为两个集合: 绑定" (Code "lambda")
      "表达式的绑定, 以及不绑定" (Code "lambda") "表达式的绑定. 我们把绑定"
      (Code "lambda") "表达式的那些绑定提升出来, 放进一个" (Code "letrec")
      "表达式, 这个" (Code "letrec") "表达式包在" (Code "let")
      "表达式剩下的部分外面. 例如,"
      (CodeB "(let ([x.4 '0] [f.2 (lambda (x.1) x.1)] [y.3 '1])
  (+ x.4 (f.2 y.3)))")
      "变为"
      (CodeB "(letrec ([f.2 (lambda (x.1) x.1)])
  (let ([x.4 '0] [y.3 '1])
    (+ x.4 (f.2 y.3))))"))
   (P "如果变量不是唯一命名的, 这个变换就不可靠, 因为提升出来的" (Code "letrec")
      "绑定可能会不恰当地捕获" (Code "letrec") "和" (Code "let")
      "的右边中的自由引用. 此外, 在存在" (Code "call/cc")
      "和赋值的情况下, 它也是不可靠的, 因为它们可以被用来揭示这样一个事实: 对每个生成的"
      (Code "letrec") "绑定只创建了一个位置, 而不是每次调用" (Code "let")
      "右边的一个延续时都创建一个位置.")
   (P "把" (Code "letrec") "表达式放在" (Code "let") "表达式里面, 对于我们的中间语言也行得通."
      (CodeB "(let ([x.4 '0] [y.3 '1])
  (letrec ([f.2 (lambda (x.1) x.1)])
    (+ x.4 (f.2 y.3))))"))
   (P "为了避免输出杂乱, 这一趟应当避免产生不绑定任何变量的" (Code "let") "和"
      (Code "letrec") "表达式. 也就是说, 如果上述变换所产生的" (Code "let") "或"
      (Code "letrec") "表达式不绑定任何变量, 就应当把它略去. 类似地, 这一趟的输入中的"
      (Code "let") "和" (Code "letrec")
      "表达式如果不绑定任何变量, 也不妨消除掉. 因此, 这一趟在重新构建" (Code "let") "和"
      (Code "letrec") "绑定时, 应当进行下面这些简单的变换."
      (CodeB "(let () " (I "Body") ")  &rarr;  " (I "Body"))
      (CodeB "(letrec () " (I "Body") ")  &rarr;  " (I "Body")))
   (P "和" (Code "make-begin") "对" (Code "begin")
      "表达式的展平 (它在这一趟中也很有用) 一样, 这样做只是为了方便, 我们并不认为这是语言的改变. "
      "在后面的趟中, 我们不假定绑定列表非空, 正如我们不假定" (Code "begin") "表达式已被展平.")
   (P "这一趟的输出语言与作业12的输入语言相同.")
   (P "在同时包含" (Code "call/cc") "和变量赋值的源语言中, 这一趟所进行的变换是不可靠的. "
      "即使我们决定添加" (Code "call/cc")
      ", 在这个时刻进行这个变换也是安全的, 因为我们没有变量赋值.")
   (H3. (Code "optimize-known-call") #:id "optimize-known-call")
   (P "对于程序中的每个过程调用, 我们假定其运算符求值为一个过程, 这个过程表示为一个闭包. "
      "为一个调用生成的代码一般必须从闭包中取出封闭过程的地址, 然后跳转到取出的地址. "
      "这被称为" (Em "间接调用")
      ": 代码并不直接调用封闭过程, 而是通过闭包间接地调用. "
      "这适用于" (Em "匿名调用")
      ", 也就是在调用点并不确切知道被调用的是哪个过程的调用. 然而, 对于"
      (Em "已知") "过程的调用, 直接调用封闭过程会更高效.")
   (P "因此, " (Code "optimize-known-call") "的目标是, 当" (I "e") (Sub "0")
      "求值得到的那个" (Code "lambda") "表达式的标签可以确定时, 把每个形如"
      (CodeB "(" (I "e") (Sub "0") " " (I "e") (Sub "1") " ...)")
      "的匿名调用转换为"
      (CodeB "(" (I "label") " " (I "e") (Sub "1") " ...)")
      "前者既需要一次内存间接访问 (在" (Code "introduce-procedure-primitives")
      "中通过使用" (Code "procedure-code")
      "而显式化), 又需要一次间接跳转, 两者的代价都很高, 而后者只涉及一次直接的 (无条件的) 跳转.")
   (P "这一趟在" (Code "convert-closures") "之后, " (Code "introduce-procedure-primitives")
      "之前运行; 在这个时刻, 每个由" (Code "letrec")
      "绑定的过程都是一个显式地带有标签的封闭过程, 它期望其第一个参数是一个闭包, "
      "这个闭包包含着它的 (原先的) 自由变量的值. 每个由" (Code "closures")
      "绑定的过程都是一个闭包, 它同时封装了一个指向相应封闭过程的指针以及该过程的自由变量的值.")
   (P "尽管可以用一种精细的分析来确定已知过程, 但就我们的目的而言, "
      "一个过程在某个调用点是已知的, 当且仅当过程表达式是一个变量, 且这个变量由一个"
      (Code "closures") "形式绑定.")
   (P "因此, 这一趟把对由" (Code "closures")
      "绑定的变量的调用转换为对相应封闭过程的直接调用. 如果" (I "f") "." (I "n") "是一个由"
      (Code "closures") "绑定的变量, 而" (I "f") "$" (I "n")
      "是相应封闭过程的标签, 那么调用"
      (CodeB "(" (I "f") "." (I "n") " " (I "e") (Sub "1") " ...)")
      "就简单地变为"
      (CodeB "(" (I "f") "$" (I "n") " " (I "e") (Sub "1") " ...)"))
   (P "在下面的Scheme程序中, 对" (Code "f") "的调用是匿名的, 而对" (Code "map") "和"
      (Code "mulx") "的调用是对已知过程的调用."
      (CodeB "(letrec ([map (lambda (f ls)
                (if (null? ls)
                    '()
                    (cons (f (car ls))
                          (map f (cdr ls)))))])
  (let ([mulx (lambda (x)
                (lambda (y)
                  (* x y)))])
    (map (mulx 7)
         (map (lambda (z) (+ z 1))
              (cons 1 (cons 2 '()))))))"))
   (P "把它转换到我们的语言 (把变量替换为唯一变量), 并运行直到" (Code "convert-closures")
      "为止的所有趟之后, " (Code "optimize-known-call") "的输入中出现的是下面的程序:"
      (CodeB "(letrec ([map$1 (lambda (cp.13 f.3 ls.2)
                  (bind-free (cp.13 map.1)
                    (if (null? ls.2)
                        '()
                        (cons
                          (f.3 f.3 (car ls.2))
                          (map.1 map.1 f.3 (cdr ls.2))))))])
  (closures ([map.1 map$1 map.1])
    (letrec ([mulx$6 (lambda (cp.12 x.4)
                       (bind-free (cp.12)
                         (letrec ([anon$9 (lambda (cp.11 y.5)
                                            (bind-free (cp.11 x.4)
                                              (* x.4 y.5)))])
                           (closures ([anon.9 anon$9 x.4]) anon.9))))])
      (closures ([mulx.6 mulx$6])
        (map.1 map.1
          (mulx.6 mulx.6 '7)
          (map.1 map.1
            (letrec ([anon$8 (lambda (cp.10 z.7)
                               (bind-free (cp.10) (+ z.7 '1)))])
              (closures ([anon.8 anon$8]) anon.8))
            (cons '1 (cons '2 '()))))))))")
      "而" (Code "optimize-known-call") "产生的是下面的程序."
      (CodeB "(letrec ([map$1 (lambda (cp.13 f.3 ls.2)
                  (bind-free (cp.13 map.1)
                    (if (null? ls.2)
                        '()
                        (cons
                          (f.3 f.3 (car ls.2))
                          (map$1 map.1 f.3 (cdr ls.2))))))])
  (closures ([map.1 map$1 map.1])
    (letrec ([mulx$6 (lambda (cp.12 x.4)
                       (bind-free (cp.12)
                         (letrec ([anon$9 (lambda (cp.11 y.5)
                                            (bind-free (cp.11 x.4)
                                              (* x.4 y.5)))])
                           (closures ([anon.9 anon$9 x.4]) anon.9))))])
      (closures ([mulx.6 mulx$6])
        (map$1 map.1
          (mulx$6 mulx.6 '7)
          (map$1 map.1
            (letrec ([anon$8 (lambda (cp.10 z.7)
                               (bind-free (cp.10) (+ z.7 '1)))])
              (closures ([anon.8 anon$8]) anon.8))
            (cons '1 (cons '2 '()))))))))"))
   (P "唯一的变化在于对" (Code "map.1") "和" (Code "mulx.6")
      "的调用, 其中运算符被替换成了" (Code "map$1") "和" (Code "mulx$6") ".")
   (P "因为这是一个优化趟, 所以输入语言和输出语言是相同的. "
      "这一趟有可能被禁用, 而编译器的其余部分必须能够为程序的未优化形式或优化形式产生正确的代码.")
   (P "在编写这一趟时, 有必要把" (Code "letrec") "和" (Code "closures")
      "形式识别为单个复合表达式, 这样这一趟所进行的优化才能既在" (Code "closures")
      "形式的体内进行, 又在" (Code "letrec")
      "的右边表达式中进行. 否则, 优化器会错过一些应用这个优化的机会. 例如, 如果你不在相应的"
      (Code "letrec") "的右边表达式中寻找并替换对由" (Code "closures")
      "绑定的uvar的调用, 那么在上面的程序中, " (Code "map.1") "内部对" (Code "map.1")
      "的递归调用就不会被优化, 大部分好处也就丧失了.")
   (H2. "样板代码与运行时代码" #:id "boilerplate")
   (P "样板代码和运行时代码不变.")
   (H2. "测试" #:id "testing")
   (P "这次作业的一小集不合法的和合法的测试已经发布在" (Code "tests13.ss")
      "中. 你应当确保你的编译器的各趟至少在这集测试上能正常工作.")
   (H2. "编码提示" #:id "hints")
   (P "在开始之前, 先研究在线编译器对若干例子的输出.")
   ))
