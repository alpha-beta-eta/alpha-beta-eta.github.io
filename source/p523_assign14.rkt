#lang racket
(provide p523_assign14.html)
(require SMathML "p523_utils.rkt")
(define (X s) (Span (I "x") (Sub s)))
(define (E s) (Span (I "e") (Sub s)))
(define p523_assign14.html
  (TnTmPrelude
   #:title "P523 作业14"
   #:css "styles.css"
   (H1. "P523 作业14")
   (P523Head 14 "2009年4月26日")
   (H2 "翻译术语对照")
   (CTable
    (Row "英文" "中文")
    (Row "pass" "趟")
    (Row "boilerplate code" "样板代码")
    (Row "run-time code" "运行时代码")
    (Row "optimization" "优化")
    (Row "datum" "数据")
    (Row "immediate" "立即数")
    (Row "complex constant / quoted constant" "复杂常量 / 被引用的常量")
    (Row "constant" "常量")
    (Row "assigned variable" "被赋值的变量")
    (Row "assignment conversion" "赋值转换")
    (Row "pure / impure" "纯的 / 不纯的")
    (Row "simple / lambda / complex binding" "简单 / lambda / 复杂绑定")
    (Row "unique variable (uvar)" "唯一变量")
    (Row "location" "位置")
    (Row "primitive" "原语")
    (Row "heap" "堆")
    (Row "temporary" "临时变量")
    (Row "scope" "作用域")
    (Row "undecidable" "不可判定的"))
   (H2. "背景" #:id "background")
   (P "本周我们推广这个语言, 允许"
      (Ol (Li "被引用的列表常量和向量常量;")
          (Li (Code "letrec") "的右边是任意表达式; 以及")
          (Li "用" (Code "set!") "给变量赋值.")))
   (H2. "Scheme子集14" #:id "subset")
   (P "下面是我们本周要处理的Scheme子集的文法:"
      (Grammar
       (Rule "Program"
             (Alt (Nt "Expr")))
       (Rule "Expr"
             (Alt (Nt "uvar"))
             (Alt (Tt "(quote ") (Nt "datum") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Expr") " " (Nt "Expr") " " (Nt "Expr") (Tt ")"))
             (Alt (Tt "(begin ") (Nt "Expr") (Sup "*") " " (Nt "Expr") (Tt ")"))
             (Alt (Tt "(lambda (") (Nt "uvar") (Sup "*") (Tt ") ") (Nt "Expr") (Tt ")"))
             (Alt (Tt "(let ([") (Nt "uvar") " " (Nt "Expr") (Tt "]") (Sup "*")
                  (Tt ") ") (Nt "Expr") (Tt ")"))
             (Alt (Tt "(letrec ([") (Nt "uvar") " " (Nt "Expr") (Tt "]") (Sup "*")
                  (Tt ") ") (Nt "Expr") (Tt ")"))
             (Alt (Tt "(set! ") (Nt "uvar") " " (Nt "Expr") (Tt ")"))
             (Alt (Tt "(") (Nt "prim") " " (Nt "Expr") (Sup "*") (Tt ")"))
             (Alt (Tt "(") (Nt "Expr") " " (Nt "Expr") (Sup "*") (Tt ")")))))
   (P "一个" (Em "数据") " (" (I "datum") ") 是一个" (Em "立即数") " (" (I "immediate")
      "), 数据的序对, 或者数据的向量; 而一个立即数是一个布尔值, 一个fixnum, 或者空列表. "
      "原语的集合以及对唯一变量和fixnum的约束都不变.")
   (H2. "要做的事" #:id "things-to-do")
   (P "本周的趟必须把列表常量和向量常量转换为显式地分配所指定的列表和向量的代码 ("
      (Code "convert-complex-datum") "), 找出被赋值的变量并为它们分配显式的位置 ("
      (Code "uncover-assigned") "和" (Code "convert-assignments")
      "), 并把任意的Scheme " (Code "letrec") "表达式改写为只把未被赋值的变量绑定到"
      (Code "lambda") "表达式的" (Q "纯") (Code "letrec") "表达式 ("
      (Code "purify-letrec") ").")
   (H3. (Code "verify-scheme") #:id "verify-scheme")
   (P "这一趟必须更新, 以反映源语言的变化.")
   (H3. (Code "convert-complex-datum") #:id "convert-complex-datum")
   (P "随着我们朝独立于Scheme的UIL前进, 我们必须在某个时候把被引用的序对和向量的表示显式化. "
      "这些数据类型是Scheme特有的, 尽管其他语言可能也有类似的数据类型; "
      "无论如何, 它们最终都必须作为内存块在Scheme堆中分配, 就像序对和向量由"
      (Code "cons") "和" (Code "make-vector") "分配一样.")
   (P "做到这一点的一种方法是把被引用的序对和向量转换为用" (Code "cons") "和"
      (Code "make-vector") "构建它们的代码. 于是,"
      (CodeB "'(1 (2 (3 4 5)))")
      "会被替换为"
      (CodeB "(cons '1 (cons (cons '2 (cons (cons '3 (cons '4 (cons '5 '()))) '())) '()))")
      "而"
      (CodeB "'#(32 (33 33) 34)")
      "会被替换为"
      (CodeB "(let ([tmp.1 (make-vector '3)])
  (begin
    (vector-set! tmp '0 32)
    (vector-set! tmp '1 (cons 33 (cons 33 '())))
    (vector-set! tmp '2 34)
    tmp.1))")
      "{译注: 这段代码照录原文. 按上下文, 其中的" (Code "tmp") "应为" (Code "tmp.1")
      ", 而" (Code "32") ", " (Code "33") ", " (Code "34") "也应当被引用, 写作"
      (Code "'32") "等.} ")
   (P "进行了这个变换之后, " (Code "quote")
      "表达式就只包含立即值了, 即可以用单个机器字表示的值, 也就是fixnum, 布尔值, 空列表以及void对象.")
   (P "我们并不满足于仅仅把每个复杂常量替换为构建它的代码, "
      "因为这可能导致同一个 (本应是常量的) 结构被创建多次, 从而导致效率较低的代码, 有时还会导致令人吃惊的结果. 例如:"
      (CodeB "(let ([f.1 (lambda () '(1 . 2))])
  (eq? (f.1) (f.1)))")
      "会变为"
      (CodeB "(let ([f.1 (lambda () (cons '1 '2))])
  (eq? (f.1) (f.1)))")
      "它在每次调用" (Code "f.1") "时都创建一次序对" (Code "(1 . 2)") ", 因而返回"
      (Code "#f") "而不是" (Code "#t")
      ". Scheme标准允许这两种行为中的任何一种, 但最好还是避免重复分配同一个常量结构.")
   (P "因此, 我们改为把一个新变量绑定到构建该结构的结果, 并用对这个新变量的引用来代替被引用的常量, 如下所示."
      (CodeB "(let ([tmp.2 (cons '1 '2)])
  (let ([f.1 (lambda () tmp.2)])
    (eq? (f.1) (f.1))))"))
   (P "在这个版本中, 序对只被创建一次, 正如我们所希望的.")
   (P "这个解决方案可以自然地推广到多个复杂常量, 于是"
      (CodeB "(let ([f.1 (lambda () (cons '(1 . 2) '(3 . 4)))])
  (cons (f.1) (f.1)))")
      "变为"
      (CodeB "(let ([tmp.2 (cons '1 '2)] [tmp.3 (cons '3 '4)])
  (let ([f.1 (lambda () (cons tmp.2 tmp.3))])
    (cons (f.1) (f.1))))"))
   (P (Code "convert-complex-datum") "应当进行这个变换, 把引入的" (Code "let")
      "表达式 (如果需要的话) 包在整个程序的外面.")
   (P "把出现在两个地方的相同结构公共化是可以的, 但不是必需的. 例如,"
      (CodeB "(eq? '(2) (cdr '(1 2)))")
      "可能变为"
      (CodeB "(let ([tmp.1 (cons '2 '())] [tmp.2 (cons '1 (cons '2 '()))])
  (eq? tmp.1 (cdr tmp.2)))")
      "并求值为" (Code "#f") ", 也可能变为"
      (CodeB "(let ([tmp.1 (cons '2 '())])
  (let ([tmp.2 (cons '1 tmp.1)])
    (eq? tmp.1 (cdr tmp.2))))")
      "并求值为" (Code "#t") ".")
   (P "后一种变换要复杂得多. 为了让事情保持简单, 我们的实现进行前一种变换. 两者都是Scheme中"
      (Code "quote") "的合法实现.")
   (H3. (Code "uncover-assigned") #:id "uncover-assigned")
   (P "添加" (Code "set!") "表达式本身并不是什么大事, "
      "但由于同一个变量可以被不止一个过程访问, 我们需要把每个被赋值的变量的值放在由这些过程共享的某个位置中, "
      "这样一个过程所做的赋值的效果才能被其他过程观察到. 识别出被赋值的变量的集合是这项工作的第一步, 这也正是"
      (Code "uncover-assigned") "的任务.")
   (P "这一趟找出所有被赋值的变量, 并把每个被赋值的变量记录在绑定它的" (Code "lambda") ", "
      (Code "let") "或" (Code "letrec") "形式之中. 一个被赋值的变量是在其作用域内的某处作为"
      (Code "set!") "表达式的左边出现的变量. 为了记录这一信息, 每个" (Code "lambda") ", "
      (Code "let") "和" (Code "letrec") "表达式的体都被包在一个" (Code "assigned")
      "形式中, 这个形式列出由该表达式绑定的被赋值的变量. 即使被赋值的变量的列表为空, 也要插入"
      (Code "assigned") "形式.")
   (P "例如:"
      (CodeB "(let ([x.1 '0]) x.1)")
      "变为"
      (CodeB "(let ([x.1 '0])
  (assigned ()
    x.1))")
      "因为" (Code "x.1") "没有被赋值; 而"
      (CodeB "(let ([x.1 '0])
  (begin
    (set! x.1 (+ x.1 '1))
    x.1))")
      "变为"
      (CodeB "(let ([x.1 '0])
  (assigned (x.1)
    (begin
      (set! x.1 (+ x.1 '1))
      x.1)))")
      "因为" (Code "x.1") "被赋值了; 并且"
      (CodeB "(let ([x.3 '10] [y.1 '11] [z.2 '12])
  (let ([f.9 (lambda (u.7 v.6)
               (begin
                 (set! x.3 u.7)
                 (+ x.3 v.6)))]
        [g.8 (lambda (r.5 s.4)
               (begin
                 (set! y.1 (+ z.2 s.4))
                 y.1))])
    (* (f.9 '1 '2) (g.8 '3 '4))))")
      "变为"
      (CodeB "(let ([x.3 '10] [y.1 '11] [z.2 '12])
  (assigned (x.3 y.1)
    (let ([f.9 (lambda (u.7 v.6)
                 (assigned ()
                   (begin
                     (set! x.3 u.7)
                     (+ x.3 v.6))))]
          [g.8 (lambda (r.5 s.4)
                 (assigned ()
                   (begin
                     (set! y.1 (+ z.2 s.4))
                     y.1)))])
      (assigned ()
        (* (f.9 '1 '2) (g.8 '3 '4))))))")
      "因为" (Code "x.3") "和" (Code "y.1") "被赋值了, 而" (Code "z.2") "没有; 另外"
      (Code "f.9") "和" (Code "g.8") "没有被赋值; 另外" (Code "u.7") "和" (Code "v.6")
      "没有被赋值; 另外" (Code "r.5") "和" (Code "s.4") "也没有被赋值.")
   (P "最后:"
      (CodeB "(let ([x.3 '10] [y.1 '11] [z.2 '12])
  (let ([f.7 '#f]
        [g.6 (lambda (r.5 s.4)
               (begin
                 (set! y.1 (+ z.2 s.4))
                 y.1))])
    (begin
      (set! f.7 (lambda (u.9 v.8)
                  (begin
                    (set! v.8 u.9)
                    (+ x.3 v.8))))
      (* (f.7 '1 '2) (g.6 '3 '4)))))")
      "变为"
      (CodeB "(let ([x.3 '10] [y.1 '11] [z.2 '12])
  (assigned (y.1)
    (let ([f.7 '#f]
          [g.6 (lambda (r.5 s.4)
                 (assigned ()
                   (begin
                     (set! y.1 (+ z.2 s.4))
                     y.1)))])
      (assigned (f.7)
        (begin
          (set! f.7
            (lambda (u.9 v.8)
              (assigned (v.8)
                (begin
                  (set! v.8 u.9)
                  (+ x.3 v.8)))))
          (* (f.7 '1 '2) (g.6 '3 '4)))))))")
      "因为" (Code "y.1") "被赋值了, 而" (Code "x.3") "和" (Code "z.2") "没有; 另外"
      (Code "f.7") "被赋值了, 而" (Code "g.6") "没有; 另外" (Code "v.8") "被赋值了, 而"
      (Code "u.9") "没有; 另外" (Code "r.5") "和" (Code "s.4") "也没有被赋值.")
   (P "在编译时确定一个变量在运行时是否会被赋值, 一般来说是不可判定的, "
      "因此我们保守地假定: 一个变量只要出现在某个赋值 (" (Code "set!")
      "表达式) 的左边, 它就是被赋值的. 因此, 我们认为在"
      (CodeB "(let ([x.1 '#f])
  (begin
    (if x.1 (set! x.1 '#t) (void))
    x.1))")
      "中" (Code "x.1") "是被赋值的, 尽管可以证明对" (Code "x.1")
      "的赋值是不可达的. 无论如何, 更好的做法是在较早的优化趟中消除不可达的赋值.")
   (P "这一趟可以用类似于" (Code "uncover-free") "的方式来实现.")
   (H3. (Code "purify-letrec") #:id "purify-letrec")
   (P "这一趟改写" (Code "letrec") "表达式, 使得在这一趟的输出中, 所有的" (Code "letrec")
      "表达式都是" (Q "纯") "的, 即只把未被赋值的变量绑定到" (Code "lambda") "表达式.")
   (P "Scheme的" (Code "letrec") "表达式"
      (CodeB "(letrec ((f (lambda (x) (+ x 1)))
         (g (lambda (y) (f (f y)))))
  (+ (f 1) (g 1)))")
      "是纯的, 而"
      (CodeB "(letrec ((f (lambda (x) (+ x 1)))
         (g (lambda (y) (f (f y)))))
  (set! f (lambda (x) (- x 1)))
  (+ (f 1) (g 1)))")
      "是不纯的, 因为" (Code "f") "被赋值了; 并且"
      (CodeB "(letrec ((f (cons (lambda (x) x) 17))
         (g (lambda (y) ((car f) ((car f) y)))))
  (+ ((car f) (cdr f)) (g 1)))")
      "是不纯的, 因为第一个绑定的右边不是" (Code "lambda") "表达式.")
   (P "输入中的纯" (Code "letrec") "表达式在输出中应当仍是纯" (Code "letrec")
      "表达式. 在这一趟所处位置的中间语言中, 纯" (Code "letrec")
      "表达式确实会有一点变化: 不必要的" (Code "assigned") "形式被去掉了, 它之所以多余, 是因为在这一趟之后, 没有由"
      (Code "letrec") "绑定的变量会被赋值."
      (CodeB "(letrec ((" (I "x") " " (I "e") ") ...) (assigned () " (I "body") "))  &rarr;
  (letrec ((" (I "x") " " (I "e") ") ...) " (I "body") ")"))
   (P "但是不纯的" (Code "letrec") "表达式怎么办呢?")
   (P "最简单的解决方案是把所有不纯的" (Code "letrec") "表达式替换为下面这个标准的, 用"
      (Code "let") "和" (Code "set!") "对" (Code "letrec") "进行的展开."
      (CodeB "(letrec ((" (I "x") " " (I "e") ") ...) " (I "body") ")  &rarr;
  (let ((" (I "x") " (void)) ...)
    (let ((t " (I "e") ") ...)
      (set! " (I "x") " t) ...)
    " (I "body") ")"))
   (P "在我们的语言中, 这个变换可以表示如下:"
      (CodeB "(letrec ((" (I "x") " " (I "e") ") ...)
  (assigned (" (I "x!") " ...)
    " (I "body") "))  &rarr;
  (let ((" (I "x") " (void)) ...)
    (assigned (" (I "x") " ...)
      (begin
        (let ((" (I "t") " " (I "e") ") ...)
          (assigned ()
            (begin (set! " (I "x") " " (I "t") ") ...)))
        " (I "body") ")))")
      "其中每个" (I "t") "都是一个新变量.")
   (P "实际上, 我们可以用这种方式消除所有的" (Code "letrec") "表达式, 但在语言中保留纯"
      (Code "letrec") "表达式能让后续的趟生成更好的代码.")
   (P "就此而言, 即使对某些不纯的" (Code "letrec") "表达式, 我们也可以做得更好, 因为一个不纯的"
      (Code "letrec") "表达式的某些绑定可能是纯的. 下面描述的更精巧的变换会产生更少的被赋值的变量和更多的(纯)"
      (Code "letrec") "绑定.")
   (P "对于更精巧的变换, 按如下方式处理每个" (Code "letrec") "表达式"
      (CodeB "(letrec ([" (I "x") " " (I "e") "] ...) (assigned (" (I "x!") " ...) "
             (I "body") "))")
      (Ol (Li "通过递归地应用这个变换来变换表达式" (I "e") " " (Code "...") "和"
              (I "body") ", 产生新的" (I "e") " " (Code "...") "和" (I "body") ".")
          (Li "把绑定" (Code "[" (I "x") " " (I "e") "] ...") "划分为三个集合:"
              (CTable
               (Row (Code "[" (X "s") " " (E "s") "] ...") (Em "简单"))
               (Row (Code "[" (X "l") " " (E "l") "] ...") (Em "lambda"))
               (Row (Code "[" (X "c") " " (E "c") "] ...") (Em "复杂"))))
          (Li "由划分好的绑定和" (I "body") "产生一组嵌套的" (Code "let") "和"
              (Code "letrec") "表达式, 如下所示:"
              (CodeB "(let ([" (X "s") " " (E "s") "] ...)
  (assigned ()
    (let ([" (X "c") " (void)] ...)
      (assigned (" (X "c") " ...)
        (letrec ([" (X "l") " " (E "l") "] ...)
          (let ([" (X "t") " " (E "c") "] ...)
            (assigned ()
              (set! " (X "c") " " (X "t") ")
              ...)
            " (I "body") "))))))")
              "其中" (X "t") " " (Code "...") "是新的临时变量. 只有当"
              (Code "[" (X "c") " " (E "c") "] ...")
              "非空时才产生最里面的" (Code "let") ", 并在需要的地方产生" (Code "begin")
              "表达式.")))
   (P "一个绑定" (Code "[" (I "x") " " (I "e") "]") "被认为是")
   (P (Em "简单") "的, 如果" (I "x") "没有被赋值, 且" (I "e") "是一个简单表达式;")
   (P (Em "lambda") "的, 如果" (I "x") "没有被赋值, 且" (I "e") "是一个lambda表达式; 以及")
   (P (Em "复杂") "的, 在其他情况下.")
   (P "一个简单表达式不包含由该" (Code "letrec")
      "表达式绑定的变量的任何出现, 也不包含任何应用, 除非它嵌套在" (Code "lambda")
      "表达式之内. 如果我们将来向语言中添加" (Code "call/cc")
      ", 后一个约束可以防止简单表达式到达对" (Code "call/cc") "的调用. 当然, 到那时我们也要排除对"
      (Code "call/cc") "本身的原语调用. 禁止" (Code "letrec")
      "表达式也是合理的, 这可以防止这一趟变成非线性的; 禁止其他表达式, 例如" (Code "lambda")
      "表达式, 也是合理的, 这可以降低" (Q "简单")
      "检查的代价. 在这一点上你可以自行判断, 只要你确实把常量, 对不由该letrec绑定的变量的引用, "
      "以及操作数都是简单表达式的原语调用当作简单的即可.")
   (H3. (Code "convert-assignments") #:id "convert-assignments")
   (P "这一趟消除" (Code "set!") "表达式, 更重要的是, 消除被赋值的变量. 为此, 它 (a) 引入一个"
      (Code "let") "表达式, 把每个被赋值的变量绑定到一个新分配的序对, 这个序对的car是该变量原来的值, "
      "(b) 把对被赋值的变量的每个引用替换为对" (Code "car") "的调用, 以及 (c) 把每个赋值替换为对"
      (Code "set-car!") "的调用. 下面更详细地描述这些变换.")
   (P "a. 把每个" (Code "assigned") "形式"
      (CodeB "(assigned (" (I "x") " ...) " (I "expr") ")")
      "替换为"
      (CodeB "(let ((" (I "x") " (cons " (I "t") " (void))) ...) " (I "expr") ")")
      "并把外围的" (Code "lambda") "或" (Code "let") "表达式对" (I "x")
      "的绑定替换为一个对" (I "t") "的相同的绑定, 其中每个" (I "t") "都是一个新的唯一名字.")
   (P "b. 把对被赋值的变量的每个引用" (I "x") "替换为"
      (CodeB "(car " (I "x") ")"))
   (P "c. 把每个赋值"
      (CodeB "(set! " (I "x") " " (I "e") ")")
      "替换为"
      (CodeB "(set-car! " (I "x") " " (I "e") ")"))
   (P "例如,"
      (CodeB "(let ([x.3 '10] [y.1 '11] [z.2 '12])
  (assigned (x.3 z.2)
    (begin
      (set! x.3 (+ x.3 y.1))
      (set! z.2 (* y.1 '2))
      (cons y.1 z.2))))")
      "变为"
      (CodeB "(let ([x.5 '10] [y.1 '11] [z.4 '12])
  (let ([x.3 (cons x.5 (void))] [z.2 (cons z.4 (void))])
    (begin
      (set-car! x.3 (+ (car x.3) y.1))
      (set-car! z.2 (* y.1 '2))
      (cons y.1 (car z.2)))))"))
   (P "如果我们对原来的绑定和引入的绑定使用相同的名字, 代码仍然是正确的Scheme代码. "
      "我们之所以进行重命名, 是为了维持同一个名字不会用于两个不同变量的不变式. "
      "原来的绑定只在插入的" (Code "let")
      "的右边被引用, 重命名它们比重命名由插入的" (Code "let") "所绑定的变量要简单.")
   (P "尽管这一趟输出的程序中不再有" (Code "set!") "表达式, 但" (Code "set!")
      "表达式并没有真正被消除" -- "它们只是改变了形式. 因此, 这个变换被称为"
      (Q "赋值转换") ". 本质上, 赋值转换把存放被赋值的变量的值的位置显式化了.")
   (P (Code "convert-assignments") "的一个充分的理由是, 它让我们可以稍微简化语言: 我们可以去掉"
      (Code "set!") "而不添加任何新东西 (我们本来就必须处理" (Code "cons") ", " (Code "car")
      "和" (Code "set-car!") "). 然而, 这只是一个表面上的好处. "
      "真正的原因在于, 它把存放被赋值的变量的位置显式化了, 从而使这些位置可以被多个过程共享.")
   (H2. "样板代码与运行时代码" #:id "boilerplate")
   (P "样板代码和运行时代码不变.")
   (H2. "测试" #:id "testing")
   (P "这次作业的一小集不合法的和合法的测试已经发布在" (Code "tests14.ss")
      "中. 你应当确保你的编译器的各趟至少在这集测试上能正常工作.")
   (H2. "编码提示" #:id "hints")
   (P "在开始之前, 先研究在线编译器对若干例子的输出.")
   ))
