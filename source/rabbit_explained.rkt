#lang racket
(provide rabbit_explained.html)
(require SMathML "rabbit/show.rkt")
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
(define (Orig n . html*)
  (apply Href (string-append "rabbit.html#sec-" n) html*))
(define (Tab head . row*)
  (define style "border-collapse: collapse; margin: auto;")
  (keyword-apply Table '(#:attr*) `(((border "1") (cellpadding "5") (style ,style)))
                 (apply Tr (map Th head))
                 (map (lambda (row) (apply Tr (map Td row))) row*)))
(define (escape str)
  (string-replace (string-replace str "&" "&amp;") "<" "&lt;"))
(define (CB str) (CodeB (escape str)))
;the output of the compiler itself
(define (Stage stage s #:optimize? [optimize? #t])
  (CB (show stage s #:optimize? optimize?)))
;a small CPS transformation, quoted in the text and run by the test submodule
(define cps-code
  "(define (cps-lambda e)
  (match-define `(lambda ,x* ,b) e)
  (define k (fresh 'k))
  `(lambda (,k . ,x*) ,(cps b k)))
(define (cps e k)
  (match e
    [(? trivial?) `(,k ,e)]
    [`(lambda . ,_) `(,k ,(cps-lambda e))]
    [`(if ,p ,c ,a)
     (if (symbol? k)
         (cps-value p
                    (lambda (v)
                      `(if ,v
                           ,(cps c k)
                           ,(cps a k))))
         (let ((j (fresh 'j)))
           `((lambda (,j) ,(cps e j)) ,k)))]
    [`(labels ((,f* ,e*) ...) ,b)
     `(labels ,(map list f* (map cps-lambda e*))
        ,(cps b k))]
    [`((lambda ,x* ,b) . ,e*)
     (cps-value* e*
                 (lambda (v*)
                   `((lambda ,x* ,(cps b k)) . ,v*)))]
    [`(,f . ,e*)
     (if (primitive? f)
         (cps-value* e*
                     (lambda (v*)
                       `(,k (,f . ,v*))))
         (cps-value* (cons f e*)
                     (lambda (v*)
                       `(,(car v*) ,k . ,(cdr v*)))))]))
(define (cps-value e use)
  (match e
    [(? trivial?) (use e)]
    [`(lambda . ,_) (use (cps-lambda e))]
    [_ (define a (fresh 'a))
       (cps e `(cont (,a) ,(use a)))]))
(define (cps-value* e* use)
  (if (null? e*)
      (use '())
      (cps-value (car e*)
                 (lambda (v)
                   (cps-value* (cdr e*)
                               (lambda (v*)
                                 (use (cons v v*))))))))")
(define fact
  '(lambda (n) (if (= n 0) 1 (* n (fact (- n 1))))))
(define ifact
  '(lambda (n)
     (labels ((f (lambda (m a) (if (= m 0) a (f (- m 1) (* m a))))))
       (f n 1))))
(define and-example
  '(lambda (p q) (if (and p q) (win) (lose p q))))
(define or-example
  '(lambda (p q) (if (or p q) (win) (lose p q))))
(define rabbit_explained.html
  (TnTmPrelude
   #:title "重读RABBIT: 过程调用就是带参数的GOTO"
   #:css "styles.css"
   (H1. "重读RABBIT: 过程调用就是带参数的GOTO")
   (P "RABBIT是Steele在1978年写的Scheme编译器, 也是第一个以延续传递风格 (CPS) 为中间表示的编译器. "
      "原报告的" (Href "rabbit.html" "译文") "很长, 其中不少内容是当时的背景和MacLISP的细节. "
      "本文只讲编译器本身, 按编译的次序走一遍, 最后讨论CPS后来的变化. 读者只需要会读Scheme.")
   (P "文中各阶段的输出都由我们用Racket写的"
      (Href "https://github.com/alpha-beta-eta/alpha-beta-eta.github.io/tree/main/source/rabbit"
            "重新实现")
      "生成, 不是手写的. 它与原版在细节上有出入 (例如闭包的表示), 但是结构相同.")
   (H2. "核心想法" #:id "sec-idea")
   (P "先看终点. 下面是一个用尾递归写成的阶乘, 其中" (Code "labels") "就是" (Code "letrec") ":"
      (Stage 'source ifact)
      "它被编译成这样的寄存器代码:"
      (Stage 'code ifact)
      (Code "f1") "是一个循环: 没有栈, 没有闭包, 没有调用, 变量" (Code "m") "和" (Code "a")
      "就是寄存器" (Code "r3") "和" (Code "r4") ". 然而编译器并不认识循环, 它只认识过程和过程调用. "
      "循环是由两条原则得出的:")
   (Ul
    (Li (Code "lambda") (B "只是给值取名字.")
        " 绑定一个变量, 就是约定某个值放在某个寄存器里, 不一定要有运行时的动作.")
    (Li (B "过程调用就是带参数的GOTO.")
        " 先把参数放到约定的位置, 再跳转. 调用本身不压返回地址."))
   (P "第二条看上去不对: " (Code "(* n (fact (- n 1)))") "里的" (Code "fact")
      "算完之后总得回来做乘法. 答案是, 需要记住" (Q "回来之后做什么") "的不是" (Code "fact")
      "这次调用, 而是外面的乘法, 因为" (Code "fact") "的调用处在乘法的参数位置. "
      "CPS变换把这件要记住的事写成一个普通的过程, 即延续, 并当作参数传给" (Code "fact")
      ". 这样一来, 每个调用就真的都是GOTO了, 而编译器剩下的任务只有一个: "
      (Em "想办法不为这些过程创建闭包") ".")
   (P "整个编译器有五步:")
   (Tab '("步骤" "做什么" "对应的文件")
        (list "展开" "宏展开, 给变量取不同的名字" (Code "expand.rkt"))
        (list "优化" "源到源的变换, 结果仍是Scheme程序" (Code "optimize.rkt"))
        (list "CPS变换" "写明控制流: 次序, 中间结果, 返回到哪里" (Code "cps.rkt"))
        (list "闭包分析" "决定哪些过程在运行时真的需要闭包" (Code "closure.rkt"))
        (list "代码生成" "参数变成寄存器, 调用变成跳转" (Code "codegen.rkt")))
   (H2. "源语言: 少数几个构造加上宏" #:id "sec-source")
   (P "核心语言只有常量, 变量, " (Code "lambda") ", " (Code "if") ", " (Code "set!") ", "
      (Code "labels") ", 过程应用, 以及捕获延续的" (Code "catch")
      ". 其余构造都是宏, 例如")
   (CB "(let ((x a)) b)  =>  ((lambda (x) b) a)
(begin a b)      =>  ((lambda (x r) (r)) a (lambda () b))
(or a b)         =>  ((lambda (v r) (if v v (r))) a (lambda () b))
(do ...)         =>  (labels ((loop (lambda ...))) (loop ...))")
   (P (Code "or") "的展开值得细看. " (Code "a") "的值要用两次, 所以给它取名" (Code "v") "; 而"
      (Code "b") "只有在" (Code "v") "为假时才能求值, 所以包在" (Code "(lambda () b)")
      "里. 把" (Code "b") "放在" (Code "(lambda (v r) ...)") "的外面, 还保证了用户代码里若有叫作"
      (Code "v") "的变量, 也不会被宏的" (Code "v") "捕获.")
   (P "按通常的看法, 这样写太浪费了: 一个" (Code "or") "要创建闭包, 还要调用两次过程. RABBIT的论点正是, "
      "只要正确地编译过程调用, 这些宏就没有代价, 编译器也不需要专门认识" (Code "or") "或者" (Code "do")
      ". 下面几章就来兑现这句话.")
   (H2. "优化: 几条源到源的变换" #:id "sec-opt")
   (P "优化器主要有四类变换, 结果都仍是合法的源程序:")
   (Ol
    (Li $beta "变换: 在" (Code "((lambda (x) body) a)") "中用" (Code "a") "代换" (Code "x")
        ", 之后没有引用的参数删去, 没有参数的" (Code "((lambda () body))") "变成" (Code "body") ".")
    (Li "常量折叠: " (Code "(+ 1 2)") "变成" (Code "3") ".")
    (Li "死代码消除: " (Code "(if #f c a)") "变成" (Code "a") ".")
    (Li "嵌套的" (Code "if") "展平, 见下."))
   (P "嵌套的" (Code "if") "来自谓词中的" (Code "and") "和" (Code "or") ". 直接展平会把"
      (Code "d") "和" (Code "e") "各抄两份:")
   (CB "(if (if a b c) d e)  =>  (if a (if b d e) (if c d e))")
   (P "于是先给两个分支取名字:")
   (CB "(if (if a b c) d e)
  =>  ((lambda (con alt)
         (if a
             (if b (con) (alt))
             (if c (con) (alt))))
       (lambda () d)
       (lambda () e))")
   (P (Code "con") "和" (Code "alt") "现在通常叫作" (B "汇合点")
      " (join point): 几条控制路径汇到同一段代码. 这里它们只是两个普通的过程. 来看一个例子:"
      (CB (pretty and-example))
      (Code "(and p q)") "展开为" (Code "(if p q #f)") ". 展平之后, 内层的" (Code "(if #f (con) (alt))")
      "化简为" (Code "(alt)") "; " (Code "con") "只剩下一次引用, 因而被代换进去; 而" (Code "alt")
      "有两次引用, 体又不够小, 所以留着名字. 结果是"
      (Stage 'optimized and-example)
      "最终的代码中, 对" (Code "alt") "的两次调用就是两条" (Code "goto") ":"
      (Stage 'code and-example)
      "这正是手写汇编时会写出的短路求值, 而编译器里没有一行代码是专门处理短路求值的.")
   (P "优化器也有不足. 把" (Code "and") "换成" (Code "or") ", 得到的是"
      (Stage 'optimized or-example)
      "第二个" (Code "(if p ...)") "显然多余, 但是优化器没有记住" (Code "p")
      "已经测试过. 原版也是这样, Steele在报告末尾指出了这一点.")
   (H3. "代换的条件" #:id "sec-effect")
   (P $beta "变换是优化器中唯一容易出错的地方, 因为Scheme是传值的, 参数里又可能有副作用. "
      "代换把" (Code "a") "的求值推迟到了" (Code "x") "出现的地方, 因此要检查三件事:")
   (Ul
    (Li (B "次数: ") "如果" (Code "a") "有副作用, 就只能代换到一处, 也不能移进可能多次执行的过程体.")
    (Li (B "次序: ") (Code "a") "所越过的表达式, 不能与" (Code "a") "互相影响. 例如" (Code "(car y)")
        "不能越过" (Code "(set-car! y 7)") ".")
    (Li (B "是否执行: ") "如果" (Code "a") "有副作用, 就不能移进" (Code "if")
        "的一个分支, 因为那个分支可能不执行."))
   (P "漏掉哪一件都会得到错误的程序. 原版恰好漏了第三件: 编译"
      (CB "((lambda (x) (if p x 0)) (print 1))")
      "时, 它把" (Code "(print 1)") "移进了分支, 于是" (Code "p") "为假时就不再打印. 原版还在副作用表里写错了"
      (Code "rplacd") "的名字 (" (Code "rplacd") "就是" (Code "set-cdr!") "), 导致" (Code "cdr")
      "可以越过它. 这两处错误我们都在模拟的PDP-10上运行原版确认过.")
   (P "就算允许代换, 也未必值得, 因为代码可能变大. 所用的规则很保守: 变量只引用一次, "
      "或者参数是常量, 变量, 或体非常小的" (Code "lambda") ", 才做代换.")
   (H2. "CPS变换" #:id "sec-cps")
   (P "CPS变换之后, 每个过程多一个参数" (Code "k")
      ", 即延续; 过程不再" (Q "返回") ", 而是以结果为参数调用" (Code "k") ". 对比递归的阶乘"
      (Stage 'source fact)
      "和变换的结果"
      (Stage 'cps fact)
      "这里" (Code "cont") "也是" (Code "lambda") ", 换个写法只是为了标明它是延续: 延续只接受一个值, "
      "自己不再接受延续. 延续" (Code "(cont (a) (k (* n a)))") "说的就是" (Q "得到"
      (Code "(fact (- n 1))") "的值" (Code "a") "之后, 乘以" (Code "n") ", 交给原来的" (Code "k"))
      ".")
   (P "迭代的阶乘则不同:"
      (Stage 'cps ifact)
      "循环里的调用" (Code "(f k1 ...)") "把" (Code "k1")
      "原样传下去, 没有新的延续. 尾调用和非尾调用的差别, 在CPS中就是"
      (Q "传递原有的延续") "和" (Q "创建新的延续") "的差别. 尾递归因此不是一种优化, 它只是没有多做事.")
   (H3. "变换的规则")
   (P "并不是所有子表达式都要变换. " (Code "(* n a)") "这样的表达式只用到变量, 常量和数据原语, "
      "机器可以直接算出来, 称为" (B "平凡") "的. 只有非平凡的子表达式才需要延续. "
      "下面是一个可以运行的CPS变换, 它省略了" (Code "set!") "和" (Code "catch")
      ", 并假定变量名互不相同, 平凡的表达式没有副作用. "
      (Code "fresh") "产生新的名字, " (Code "trivial?") "判断是否平凡, " (Code "primitive?")
      "判断是否为数据原语, 它们的定义从略:")
   (CB cps-code)
   (P (Code "(cps e k)") "的意思是: 产生一段代码, 它求出" (Code "e") "的值, 并交给" (Code "k")
      "; 这里" (Code "k") "是表示延续的代码, 或者是变量, 或者是" (Code "(cont ...)") ". 读的时候注意三点:")
   (Ul
    (Li (Code "cps-value") "的参数" (Code "use") "是编译器自己的过程, 即编译时的延续. "
        "对于平凡的" (Code "e") ", 它直接把" (Code "e") "填进要去的位置; 只有对于非平凡的" (Code "e")
        ", 才产生一个运行时的" (Code "cont") ".")
    (Li (Code "if") "要使用" (Code "k") "两次, 所以先保证" (Code "k") "是变量, 否则代码会成倍增长. "
        "这里取的名字" (Code "j") "又是一个汇合点.")
    (Li "应用的规则把" (Code "k") "直接传给被调用的过程. 这就是尾调用."))
   (P "在完整的编译器里还要注意求值次序: 平凡的参数会被推迟到最后的调用处才求值, 如果它读取的东西会被"
      "其他参数修改, 就得先给它的值取名.")
   (H3. "变换得到了什么")
   (P "CPS程序仍是Scheme程序, 所以可以直接运行, 语义也不需要另外规定. 但是它有原来的程序没有的性质:")
   (Ul
    (Li "调用全都是尾调用, 所以全都可以当作GOTO.")
    (Li "求值次序写在了程序里.")
    (Li "每个中间结果都有名字, 所以分配寄存器就是给变量安排位置.")
    (Li "控制栈消失了. 原来由栈保存的东西, 现在是延续的自由变量."))
   (P "最后一点可以在" (Code "fact") "中看到. 延续" (Code "(cont (a) (k (* n a)))")
      "的自由变量是" (Code "n") "和" (Code "k") ", 所以它的闭包里有代码地址, " (Code "n") "和" (Code "k")
      ". 这三样东西就是通常的栈帧: 返回地址, 保存的局部变量, 上一帧的指针.")
   (H3. "捕获延续")
   (P "既然延续已经是变量, 捕获延续就几乎不用做事. " (Code "(catch x e)") "相当于"
      (Code "(call/cc (lambda (x) e))") ", 对于"
      (CB "(lambda (l)
  (catch return
    (begin (walk l return)
           0)))")
      "变换的结果是"
      (Stage 'cps '(lambda (l) (catch return (begin (walk l return) 0))))
      (Code "return") "是一个普通的过程, 它忽略自己收到的延续, 而把值交给捕获时的" (Code "k") ".")
   (H2. "闭包分析" #:id "sec-closure")
   (P "现在程序里到处都是" (Code "lambda") ": 用户写的, 宏产生的, 优化器产生的, CPS变换产生的. "
      "如果每个都在运行时分配一个闭包, 程序就会很慢. 这一步对它们一视同仁, 逐个判断需要多少东西. "
      "闭包有两个部分, 代码地址和环境 (自由变量的值), 于是有三种情况:")
   (Tab '("情况" "条件" "调用时做什么")
        (list "不需要闭包"
              "所有调用处都知道调用的是它, 而且在那里它的自由变量仍在原来的寄存器里"
              (Span "放好参数, " (Code "goto")))
        (list "只需要环境"
              "所有调用处都知道调用的是它, 但是有的调用处在另一个闭包的体内, 寄存器已经变了"
              (Span "取出环境, 放好参数, " (Code "goto") "已知的标签"))
        (list "完整的闭包"
              "它被当作值传递或保存, 有的调用处不知道调用的是谁"
              (Span "跳到闭包中的代码地址")))
   (P (Q "知道调用的是谁") "是指: 操作符是一个变量, 而这个变量由" (Code "labels") "或者"
      (Code "((lambda (x) ...) (lambda ...))") "绑定到一个确定的过程, 并且从不被赋值. "
      "判断并不需要复杂的流分析, 看看变量在哪里绑定, 又在哪里出现就够了.")
   (P (Code "ifact") "中的" (Code "f") "和" (Ref "sec-opt") "中的" (Code "alt") "都是第一种情况. 第三种情况最常见的例子是"
      (Stage 'source '(lambda (y) (lambda (x) (+ x y))))
      "其中返回的过程不知会被谁调用. 第二种情况介于两者之间:"
      (Stage 'source '(lambda (y) (labels ((f (lambda (x) (+ x y)))) (lambda (z) (f z)))))
      (Code "f") "的唯一一次调用在" (Code "(lambda (z) ...)")
      "中, 目标是已知的; 可是等到它执行时, " (Code "y") "早已不在寄存器里了, 所以要保存" (Code "f")
      "的环境.")
   (P "需要注意, 这三种情况互相影响. 如果过程" (Code "g") "需要闭包, 那么在" (Code "g")
      "的体内调用的外部过程就不能是第一种情况. 因此算法先假定所有已知的过程都不需要闭包, "
      "再反复检查, 有不成立的就改正, 直到不再变化.")
   (P "延续也要经过同样的分析. " (Code "fact") "的延续被传给了未知的全局过程" (Code "fact")
      ", 所以是完整的闭包; 优化器引入的汇合点则是已知的, 所以往往只是标签. "
      "这也说明了为什么闭包分析应该放在CPS变换之后: 只要做一次, 用户的过程和返回地址就都处理了.")
   (H2. "代码生成" #:id "sec-code")
   (P "有了闭包分析的结果, 代码生成几乎是照抄. 约定" (Code "env") "放当前闭包, "
      (Code "r0") ", " (Code "r1") ", ...放参数, 其中" (Code "r0") "是延续; 调用延续时, "
      (Code "r0") "放返回值. 每种构造对应的代码如下:")
   (Tab '("CPS程序" "代码")
        (list (Code "((lambda (x) ...) v)")
              (Span "给" (Code "x") "一个新的寄存器, 赋值, 继续往下"))
        (list "调用不需要闭包的过程" (Span "赋值给它的参数寄存器, " (Code "goto")))
        (list "调用未知的过程"
              (Span "赋值给" (Code "env") "和" (Code "r0") ", " (Code "r1") ", ..., "
                    (Code "call env")))
        (list "调用未知的延续"
              (Span "赋值给" (Code "env") "和" (Code "r0") ", " (Code "return"))))
   (P (Code "call env") "和" (Code "return") "其实是同一件事: 跳到" (Code "env")
      "所指闭包的代码. 分开写只是为了区分两种参数约定, 两者都不压返回地址. 递归的阶乘得到"
      (Stage 'code fact)
      (Code "[cont1: r0, r1]") "表示创建一个闭包, 代码是" (Code "cont1") ", 环境里有" (Code "r0")
      "和" (Code "r1") "的值, 之后用" (Code "env[0]") "和" (Code "env[1]") "取出. "
      "对" (Code "fact") "的调用是间接的, 因为它是全局变量, 随时可能被重新定义.")
   (P "再回头看" (Ref "sec-idea") "中" (Code "ifact") "的代码, 每一行都有了来历: " (Code "f") "不需要闭包, 所以是标签"
      (Code "f1") "; 它的三个参数" (Code "k1") ", " (Code "m") ", " (Code "a") "是" (Code "r2") ", "
      (Code "r3") ", " (Code "r4") "; 循环中传的延续仍是" (Code "k1")
      ", 赋给自己的动作就省去了. 还有一处细节: "
      (CB "r3, r4 := (- r3 1), (* r3 r4)")
      "是同时赋值, 右边全部算完才写入. 在真正的机器上, 要把它拆成次序正确的若干条指令, "
      "有时还要借用一个临时寄存器.")
   (H2. "效果" #:id "sec-cost")
   (P "我们的抽象机会统计执行的步数和分配的对象个数. 两个阶乘的结果如下 (包括执行定义本身的几步):")
   (Tab '("程序" "步数" "分配的对象")
        (list (Code "(fact 100)") "1919" "100")
        (list (Code "(fact 200)") "3819" "200")
        (list (Code "(ifact 100)") "1224" "0")
        (list (Code "(ifact 200)") "2424" "0"))
   (P (Code "fact") "每次递归分配一个延续, 而" (Code "ifact") "完全不分配. 关掉优化器, 这两个程序的数字都不变. "
      "在一个带有" (Code "or") ", " (Code "cond") "和循环的列表程序上, 优化器把步数从442减到327, "
      "把分配从21次减到13次. 也就是说, 优化器有用, 但是大量的闭包单靠闭包分析就已经消除了. "
      "Steele的测量结论与此一致: 用RABBIT编译它自己, 优化后的编译器只比不优化的快大约1.2倍; "
      "而与解释执行相比, 即使不优化也快25倍.")
   (H2. "CPS后来的变化" #:id "sec-later")
   (P "RABBIT之后, 编译器还在使用它的想法, 但是未必还在使用它的CPS. 下面按问题来说.")
   (H3. "变换本身: 去掉多余的" $beta "可约式")
   (P "Fischer和Plotkin在七十年代给出的CPS变换对每个子表达式都产生一个延续, 连变量和常量也不例外. "
      "结果中有大量只由变换产生的" $beta "可约式, 称为" (B "管理可约式")
      " (administrative redex), 要再做一遍化简. RABBIT用平凡性避开了其中的大部分. "
      "Danvy和Filinski在1992年给出了系统的办法: 让变换的参数是编译时的延续, 只在必要时才把它变成运行时的"
      (Code "cont") ", 于是一遍就得到没有管理可约式的结果.")
   (P "前面的" (Code "cps-value") "只做到了一半. 它的" (Code "use") "是编译时的延续, 但是" (Code "cps")
      "只接受代码形式的" (Code "k") ", 所以遇到非平凡的" (Code "e") "时, " (Code "use")
      "立刻就变成了" (Code "cont") ". 例如" (Code "(g (+ (f 1) 2))") "在延续" (Code "k") "下变换为")
   (CB "(f (cont (a)
     ((cont (b) (g k b))
      (+ a 2)))
   1)")
   (P "其中对" (Code "(cont (b) ...)") "的直接应用就是一个管理可约式. 如果让" (Code "cps")
      "也能接受编译时的延续, 得到的就是")
   (CB "(f (cont (a)
     (g k (+ a 2)))
   1)")
   (P "我们的编译器也留有这样的可约式, 不过它们不会产生闭包, 至多多一次寄存器赋值.")
   (H3. "延续不必是普通的过程")
   (P "只要不用" (Code "call/cc") ", CPS变换产生的延续就用得很规矩: 不会存进数据结构, 不会被返回, "
      "而且按后进先出的次序使用. 如果把它们与用户的过程混为一谈, 这些信息就丢失了. RABBIT已经在语法上区分了两者, "
      "但是仍把延续的闭包分配在堆上, 靠垃圾回收来清理. 后来有两种走法:")
   (Ul
    (Li "继续放在堆上. SML/NJ (Appel, 1992) 就是这样. 它没有栈, 所以" (Code "call/cc")
        "几乎没有代价, 代价是分配更多, 并且用不上硬件为调用和返回所做的分支预测.")
    (Li "放回栈上. Orbit (1986) 的闭包分析会区分栈上和堆上的闭包. Chez Scheme则使用分段的栈, 捕获延续时才把"
        "栈段交给堆, 平时的调用和返回与别的语言一样快."))
   (P "Kennedy在2007年的" (I "Compiling with continuations, continued")
      "中把延续规定为二等的: 它有名字, 可以调用, 可以当作参数传递, 但是不能当作值保存. "
      "这样, 局部的延续总能编译为基本块, 用不着在堆上分配. 他还给每个过程两个延续, 一个用于正常返回, 一个用于异常, "
      "这叫作双管 (double-barrelled) CPS.")
   (H3. "还需要CPS吗: A范式")
   (P "Flanagan, Sabry, Duba和Felleisen在1993年指出, CPS编译器常常先引入延续, 到生成代码时又把它们当作栈来处理. "
      "那么不如只取它的好处: 给中间结果取名, 写明次序, 而保留直接风格. 这就是A范式 (ANF). 阶乘的A范式是")
   (CB "(lambda (n)
  (if (= n 0)
      1
      (let ((a (fact (- n 1))))
        (* n a))))")
   (P "把" (Code "(let ((a M)) N)") "读成" (Code "(cont (a) N)")
      ", 就回到了CPS. A范式更短, 也更容易读, 但是它有一个弱点. 考虑非尾位置的" (Code "if") ":")
   (CB "(let ((a (if p
             (g x)
             (f x))))
  (h a x))")
   (P "A范式不允许" (Code "let") "里有" (Code "if") ". 把外面的" (Code "(h a x)")
      "移进两个分支, 代码就会重复; 不想重复, 就要给它取名:")
   (CB "(let ((j (lambda (a) (h a x))))
  (if p
      (let ((b (g x)))
        (j b))
      (let ((c (f x)))
        (j c))))")
   (P "这正是CPS变换里的" (Code "j") ". 然而在这里, " (Code "(j b)") "看上去是普通的过程调用, "
      "编译器要重新发现" (Code "j") "只是一个汇合点. 类似地, 把一个过程的体内联到" (Code "let")
      "的右边之后, 结果往往不再是A范式, 要重新整理; 而CPS对这样的代换是封闭的. 这就是Kennedy主张继续使用CPS的理由.")
   (H3. "折中: 直接风格加上汇合点")
   (P "GHC的做法是在直接风格的中间语言里加一个构造, 专门声明汇合点 (Maurer等人, 2017, 题目就叫"
      (I "Compiling without continuations")
      "). 汇合点只能在尾位置调用, 因此从不分配闭包, 而且优化时各种变换都要保持它的身份. "
      "换成本文的说法, 就是把闭包分析中的第一种情况从分析的结果变成了语言的构造.")
   (H3. "SSA: 同一个想法的命令式版本")
   (P "命令式语言的编译器多用静态单赋值形式 (SSA), 即程序由基本块组成, 每个变量只赋值一次. "
      "Kelsey在1995年说明了它与CPS的一个子集可以互相转换, Appel在1998年则干脆说SSA就是函数式编程. 把"
      (Code "ifact") "的循环写成SSA, 对应是一目了然的:")
   (CB "entry(n):
    goto f(n, 1)
f(m, a):
    if m = 0 goto done(a) else goto next
next:
    m1 = m - 1
    a1 = m * a
    goto f(m1, a1)
done(r):
    return r")
   (P "基本块就是不需要闭包的过程, 块的参数就是过程的参数, 跳转就是调用. 传统的SSA不写块参数, 而是在"
      (Code "f") "的开头写" $phi "函数, 意思相同. MLIR, Swift的SIL和Cranelift如今都直接采用带参数的基本块. "
      (Q "过程调用就是带参数的GOTO") ", 在这里就是字面上的意思.")
   (H3. "CPS的另一种用途: 实现控制")
   (P "以上说的都是把CPS当作中间表示. 当语言本身提供协程, 异步, 生成器或者效应处理器, 而目标平台又不允许操作栈时, "
      "CPS变换就成了实现手段. 此时一般只变换用到这些特性的过程, 称为"
      (B "选择性") "的CPS变换. 例如Kotlin的" (Code "suspend")
      "函数会多出一个延续参数, 函数体编译为状态机; Js_of_ocaml可以用部分的CPS变换来支持OCaml 5的效应处理器. "
      "此外, 定界延续和多次CPS变换则用来描述比" (Code "call/cc") "更精细的控制运算.")
   (H3. "哪些留了下来")
   (P "可以把RABBIT的CPS拆成几个独立的好处, 逐个看它们如今在哪里:")
   (Tab '("RABBIT从CPS得到的" "如今的其他做法")
        (list "中间结果有名字, 次序明确" "A范式, SSA")
        (list "汇合点只是标签" "GHC的汇合点, SSA的基本块")
        (list "尾调用就是跳转" "不需要CPS, 只要在生成代码时识别尾位置")
        (list "返回地址与闭包统一处理" "多数编译器仍用栈; CPS编译器则把延续当作二等的值")
        (list (Span "容易实现" (Code "call/cc")) "分段栈, 以及只能使用一次的延续"))
   (P "所以, 今天写一个编译器未必要用CPS. 但是无论选择A范式, SSA还是CPS, 都要回答RABBIT提出的问题: "
      "一个" (Code "lambda") "在运行时究竟需要什么? 答案常常是, 只需要一个标签和几个寄存器.")
   (H2. "延伸阅读")
   (Ul
    (Li "原报告的" (Href "rabbit.html" "译文") ": 第" (Orig "7" "7") "章讲过程调用与GOTO, 第"
        (Orig "8" "8") "章讲编译的各个阶段, 第" (Orig "9" "9") "章是迭代阶乘的完整例子.")
    (Li "Olivier Danvy, Andrzej Filinski, " (I "Representing control: a study of the CPS transformation")
        ", 1992.")
    (Li "Andrew W. Appel, "
        (Href "https://www.cs.princeton.edu/~appel/papers/cwc.html" (I "Compiling with continuations"))
        ", 1992.")
    (Li "Cormac Flanagan, Amr Sabry, Bruce F. Duba, Matthias Felleisen, "
        (Href "https://doi.org/10.1145/155090.155113" (I "The essence of compiling with continuations"))
        ", 1993.")
    (Li "Richard A. Kelsey, "
        (I "A correspondence between continuation passing style and static single assignment form")
        ", 1995.")
    (Li "Andrew Kennedy, "
        (Href "https://www.microsoft.com/en-us/research/publication/compiling-with-continuations-continued/"
              (I "Compiling with continuations, continued"))
        ", 2007.")
    (Li "Luke Maurer, Paul Downen, Zena M. Ariola, Simon Peyton Jones, "
        (Href "https://www.microsoft.com/en-us/research/publication/compiling-without-continuations/"
              (I "Compiling without continuations"))
        ", 2017.")
    (Li "更多文献见" (Href "materials.html" "资料整理") "中关于CPS变换的一节."))
   ))
(module+ test
  (require rackunit)
  (define ns (make-base-namespace))
  (define (run . s*)
    (parameterize ((current-namespace ns))
      (for/last ((s (in-list s*))) (eval s))))
  (run '(require racket/match)
       '(define-syntax-rule (cont x b) (lambda x b))
       '(define-syntax-rule (labels ((f e) ...) b) (letrec ((f e) ...) b))
       '(define fresh
          (let ((n 0))
            (lambda (x) (set! n (add1 n)) (string->symbol (format "~a~a" x n)))))
       '(define (primitive? f) (and (memq f '(+ - * = car cdr cons null?)) #t))
       '(define (trivial? e)
          (match e
            [`(quote ,_) #t]
            [`(,(or 'lambda 'labels) . ,_) #f]
            [`(if . ,e*) (andmap trivial? e*)]
            [`(,f . ,e*) (and (primitive? f) (andmap trivial? e*))]
            [_ #t])))
  (apply run (call-with-input-string cps-code (lambda (p) (sequence->list (in-port read p)))))
  (define cps-lambda (run 'cps-lambda))
  (define definition*
    `((fact ,fact)
      (ifact ,ifact)
      (h (lambda (x y) (- x y)))
      (g (lambda (x) (+ x 10)))
      (f (lambda (x) (* x 7)))
      (branch (lambda (p x) (h (if p (g x) (f x)) x)))
      (nested (lambda (x) (if (if (= x 1) (g x) (= (g x) 12)) 5 (g 9))))
      (map1 (lambda (f l) (if (null? l) '() (cons (f (car l)) (map1 f (cdr l))))))
      (add (lambda (n) (map1 (lambda (x) (+ x n)) '(1 2 3))))
      (let2 (lambda (x) ((lambda (y z) (+ (h y z) (g y))) (g x) (f x))))))
  (define call* '((fact 5) (ifact 6) (branch #t 3) (branch #f 3) (nested 1) (nested 2) (nested 3)
                           (add 5) (let2 4)))
  (define (value* transform k*)
    (for ((d (in-list definition*))) (run `(define ,(car d) ,(transform (cadr d)))))
    (for/list ((c (in-list call*))) (run `(,(car c) ,@k* . ,(cdr c)))))
  (check-equal? (value* cps-lambda '(values)) (value* values '())))
