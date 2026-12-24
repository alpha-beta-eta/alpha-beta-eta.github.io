#lang racket
(provide programming.html)
(require SMathML)
(define $fib (Mi "fib"))
(define (&fib n)
  (app $fib n))
(define :if (Code "if"))
(define :and (Code "and"))
(define :or (Code "or"))
(define :not (Code "not"))
(define :gcd (Code "gcd"))
(define :fact (Code "fact"))
(define :cons (Code "cons"))
(define :car (Code "car"))
(define :cdr (Code "cdr"))
(define :map (Code "map"))
(define :append (Code "append"))
(define :append-map (Code "append-map"))
(define :flatmap (Code "flatmap"))
(define :fold-left (Code "fold-left"))
(define :fold-right (Code "fold-right"))
(define programming.html
  (TnTmPrelude
   #:title "程序设计的邀请"
   #:css "styles.css"
   (H1. "程序设计的邀请")
   (H2 "声明")
   (P "本书的写作不论是结构选材还是具体内容都没有参考基于LLM的AI. "
      "本页面的样式风格有一小部分是在AI辅助下完成的. "
      "未来需要绘图的地方很有可能利用AI, 但是暂时本书还没有图片. "
      "(2026年12月27日)")
   (H2 "序言")
   (P "程序设计是计算机科学的基础. 这句话或许有人同意或许有人反对, 但是并不会影响到"
      "程序设计教育的糟糕现实. 不论如何, 程序设计的重要性都被严重低估了, 尤其是当其"
      "被人拿来与算法和数据结构进行比较的时候. 程序设计教育的核心应该是让人理解到"
      "可复合性, 或者说抽象和组合, 在这个世界中的地位, 而不是教授具体编程语言的句法. ")
   (P "请允许我在这里重复SICP (一本光辉而伟大的计算机科学教科书) 里的文字和想法. "
      "编程语言不仅是指挥计算机器执行命令的手段, 还是组织关于过程的想法的框架. "
      "任何编程语言都必须提供原语, 组合的手段, 和抽象的手段. 原语就是最基本的表达形式, "
      "组合是由较为简单的东西构造更加复杂的东西, 而抽象将不论复杂还是简单的东西当作一个整体看待和操纵, "
      "忽略其细节. 任何复杂的系统, 不论看起来有多么不可思议, 也都是由组合和抽象的基本原则构筑起来的. "
      "换句话说, 就是没有真正的魔法.")
   (P "和SICP颇为不同的是, 我并不声称我们所讨论的内容和具体的编程语言独立. "
      "SICP言称使用Scheme语言只是确定了记号, 但我认为这并不成立. "
      "的确, 本书和SICP一样, 也使用Scheme/Racket语言. "
      "尽管其中的大部分程序可以几乎等价地改写为"
      "Standard ML, OCaml或者Haskell程序, "
      "但是这也并不意味着写下这些程序的体验会是一样的. "
      "这不完全是表达力的问题. 尽管本书的作者对此现象没有深入的研究, "
      "但是我们希望让读者在阅读过程中体悟到什么是Scheme程序特有的风格. "
      "这种风格与古典AI的研究和实践也是无法分离的.")
   
   (H2. "编程基础")
   (H3. "读取求值输出循环")
   (P "读取求值输出循环是一种模式, 其中用户输入一个表达式, 按下回车, "
      "系统就会对于该表达式求值, 并将结果输出于下方, "
      "接着等待用户的下一次输入, 因而是一个循环. "
      "学习程序设计的最好方法或许就是"
      "观察读取求值输出循环的交互结果, 并思考缘由.")
   (P "让我们观察以下示例交互.")
   (CodeB "> 42
42")
   (P "这段交互应该读作&quot;表达式" (Code "42") "的值是" (Code "42")
      "&quot;.")
   (H3. "字面量")
   (P "字面量是对其求值得到本身的表达式.")
   (CodeB "> -123
-123
> 22/7
22/7
> 3.14
3.14
> #t
#t
> #f
#f
> &quot;hello, world&quot;
&quot;hello, world&quot;")
   (P "数字, 布尔值, 字符串等都是字面量. Scheme用" (Code "#t")
      "表示真, 用" (Code "#f") "表示假.")
   (H3. "变量")
   (P "变量在字面上是符号, 然而它不代表字面, 而是引用一个值, 值也被称为对象.")
   (CodeB "> (define three 3)
> three
3")
   (P "我们可以使用" (Code "define") "形式将符号和值关联起来, 之后就可以"
      "用符号来引用这个值.")
   (H3. "过程应用")
   (P "过程是函数的近义词, 过程应用即函数应用, 即应用函数于具体的参数上. "
      "一般说来我们并不区分过程和函数这两种术语, 但是现在我们希望讨论一下"
      "它们之间微妙的区别.")
   (P "现代数学意义上的函数是函数的外延, 因为它只是输入和输出的对应, 但并不直接诉诸于"
      "算术, 几何与算法. 过程, 在某种意义上来说, 是函数的古老概念, 它蕴涵着如何从输入"
      "通过计算得到输出的规则. 也就是说, 过程是内涵性的实体.")
   (P "现在让我们回到正题. 数学中函数应用的句法是多种多样的, 例如中缀式" (&+ $3 $4) ", 前缀式"
      (appl $f $x $y $z) ", 抑或是采用角标记号, 例如用于引用集族"
      (_ (@ $A_lambda) (&in $lambda $I)) "里的一个集合" $A_mu ". 实际上, 为了各种各样的目的, "
      "数学家经常创制出许多ad hoc的记号, Halmos就喜欢这么做. 但是, Scheme中过程应用的句法"
      "是异常简单的, 或可以被称为全加括号的前缀记号."
      (CodeB "> (+ 1 (* 2 3))
7
> (quotient 11 3)
3
> (remainder 11 3)
2
> (* 1/2 1/3 1/4)
1/24")
      "尽管这种记号看上去非常古怪, 且违背读者自小学以来被灌输的数学实践, 然而它却是更加"
      "简单和一致的. 在真正复杂的情况下, 这种记号将展示出它的威力." (Br)
      "至于Scheme实现所提供的内置过程, 请读者参考Scheme标准和实现手册."
      )
   (H3. (Code "lambda") "表达式")
   (P "显然我们需要一种方式来表达过程, 在Scheme语言中, 那就是" (Code "lambda") "表达式. "
      "这个名字来源于" (Math $lambda) "演算, 一种由Alonzo Church设计的内涵性函数理论.")
   (CodeB "> ((lambda (x) (* x x)) 1/2)
1/4")
   (P "在以上交互中, " (Code "(lambda (x) (* x x))") "表示一个函数, 其中" (Code "(x)")
      "是参数的列表, " (Code "(* x x)") "是过程的体. 在某种意义上, "
      "它就类似于数学记号" (&\|-> $x (&d* $x $x)) ". 或者, 对于大多数人更熟悉的表达是"
      "&quot;令函数" (&= (app $f $x) (&d* $x $x)) "&quot;, 但是读者应该注意到我们没有"
      "必要为每个函数取一个名字.")
   (P "另外, 有时" (Code "(x)") "中的" (Code "x") "也被称为形式参数, 这是因为它本身"
      "不具备意义, 仅仅是一个占位的符号而已. 如果将其一致地替换为其他符号, 也不会改变"
      "函数本身的意义, 例如" (Code "(lambda (y) (* y y))") "也表达了和"
      (Code "(lambda (x) (* x x))") "一样的含义.")
   (P "这种记号是相当灵活的, 请读者观察以下例子.")
   (CodeB "> (((lambda (f g)
      (lambda (x)
        (f (g x))))
    (lambda (x) (* x x))
    (lambda (x) (+ x 3)))
   13)
256")
   (P "这似乎看上去有些复杂, 然而读者只要明白"
      (Code "(lambda (f g) (lambda (x) (f (g x))))")
      "表达了函数复合之意, 那就不难理解.")
   (H3. "定义")
   (P "定义即命名, 是最基本的抽象方式, 请读者阅读以下交互.")
   (CodeB "> (define pi 3.14)
> (define square
    (lambda (x) (* x x)))
> (define area
    (lambda (radius)
      (* pi (square radius))))
> (area 5)
78.5")
   "鉴于函数的定义频繁出现, Scheme具有一个定义函数的句法糖. 所谓句法糖, "
   "就是等价的但更为简化的句法. 以下是用句法糖改写上述交互的结果."
   (CodeB "> (define pi 3.14)
> (define (square x) (* x x))
> (define (area radius)
    (* pi (square radius)))
> (area 5)
78.5")
   (H3. "条件分支")
   (P "条件分支表达了某种选择. 在Scheme中, 我们有两种这样的构造: "
      :if "和" (Code "cond") ", 其中" (Code "cond")
      "可以被视为" :if "的句法糖. 首先让我们来看" :if
      ", 这是更简单的构造.")
   (CodeB "(define (abs x)
  (if (&lt; x 0)
      (- x)
      x))")
   (P "以上的绝对值函数" (Code "abs") "在某种意义上可能是自明的, "
      "但我们仍然最好对其作出一些解释. 这里的" :if "表达式会先对于"
      (Code "(&lt; x 0)") "求值, 然后根据其结果来确定对于" (Code "(- x)")
      "求值还是对于" (Code "x") "求值, 并将这个结果作为整个" :if
      "表达式的值. 机敏的读者应该注意到, " :if
      "并非函数, 因为它不会对于它的每个参数都进行求值, 因而若当我们试图按照"
      (CodeB "(define (if^ Q A E)
  (if Q A E))")
      "来定义我们自己的" :if "类似物" (Code "if^")
      ", 则会造成问题.")
   ((exercise)
    "举一个例子说明为什么在行为上" (Code "if^")
    "并不等价于" :if "? (读者不必立即回答此问题, 之后的练习也是类似.)")
   (P "接下来让我们看" (Code "cond") "表达式. "
      "我们先给出一个具体的例子."
      (CodeB "(define (sgn x)
  (cond ((&lt; x 0) -1)
        ((= x 0) 0)
        (else 1)))")
      "即便我们未加解释, 读者可能也应该看出来"
      (Code "sgn") "计算了所谓的符号函数."
      )
   (H3. :and ", " :or ", " :not)
   (P "与或非是三种常见的逻辑联结词. 在Scheme中, 和绝大多数编程语言一样, "
      :and "和" :or "具有短路性质. 也正因如此, " :and
      "和" :or "显然不是函数, 鉴于它并不遵循通常函数应用的求值规则. "
      "请看以下交互.")
   (CodeB "> (and)
#t
> (and 1)
1
> (and 1 2)
2
> (and 1 2 3)
3
> (or)
#f
> (or 1)
1
> (or 1 2)
1
> (or 1 2 3)
1")
   (P :not "的确是一个函数, 其可以定义如下:"
      (CodeB "(define (not x)
  (if x #f #t))"))
   
   (H3. "递归定义")
   (P "所谓递归定义, 指的是在定义中(直接或间接地)引用自身的定义. "
      "尽管这听上去有些奇怪, 但是在阅读了以下的几个例子之后, "
      "读者应该意识到递归是一种相当自然的表达方式.")
   (P "请读者观察第一个例子, 即Fibonacci数列, 它在数学上是由递归定义的.")
   (MB (&= (&fib $n)
           (Choice0
            ($n ", 如果" (&< $n $2))
            ((&+ (&fib (&- $n $1))
                 (&fib (&- $n $2)))
             ", 否则的话"))))
   (P "我们可以将" $fib "较为直接地翻译为Scheme代码.")
   (CodeB "(define (fib n)
  (if (&lt; n 2)
      n
      (+ (fib (- n 1))
         (fib (- n 2)))))")
   (P "阶乘是另一个数学上常见的函数, 其也可以用递归进行定义.")
   (MB (&= (&fact $n)
           (Choice0
            ($1 ", 如果" (&= $n $0))
            ((&d* $n (&fact (@- $n $1)))
             ", 否则的话"))))
   (CodeB "(define (fact n)
  (if (= n 0)
      1
      (* n (fact (- n 1)))))")
   (P "递归的要义在于: 对于某些简单的基本情形, 我们可以直接给出结果; "
      "对于复杂的情形, 我们可以将其转化为更简单的情形的结果的组合. "
      "之后我们将看到, 递归不仅可以在自然数上进行, 还可以在列表和"
      "树等结构上进行. 实际上, 最一般地, 递归可以定义于良基集合上. "
      "良基的条件将允许我们用归纳法来证明关于程序的性质.")
   (P "我们再看几个递归函数的例子.")
   (CodeB "(define (gcd a b)
  (if (= b 0)
      a
      (gcd b (remainder a b))))")
   
   (H3. "局部定义")
   (P "以下过程" (Code "sqrt") "可以计算正实数的平方根.")
   (CodeB "(define (sqrt x)
  (define init 1.0)
  (define tol 0.0001)
  (define (average a b)
    (/ (+ a b) 2))
  (define (good-enough? guess)
    (&lt; (abs (- x (sqr guess))) tol))
  (define (improve guess)
    (average guess (/ x guess)))
  (define (iter guess)
    (if (good-enough? guess)
        guess
        (iter (improve guess))))
  (iter init))")
   (P "当然, " (Code "sqrt")
      "的正确性是一个(数学)分析的问题, 但我们的重点不在于此. "
      "这里的要义是我们引入了" (Code "lambda")
      "体中的局部定义, 这些定义只在该" (Code "lambda")
      "体中有效, 而无法在外部引用. 并且, 内部的定义还会"
      (Q "遮蔽") "外部的定义.")
   (P "另一种引入局部定义 (或者说局部绑定) 的方式是藉由"
      (Code "let") ". 就个人看来, " (Code "let")
      "的语义更容易理解也更为明确. 因此, "
      "有的Scheme程序员更偏爱使用" (Code "let")
      "以及之后将介绍的" (Code "letrec")
      ". (顾名思义, 后者引入局部的递归绑定.) 不过, "
      (Code "letrec") "的语义也并不那么简单, "
      "所以最好将其的使用限于引入明确的局部递归定义的情形."
      )
   (P (Code "let") "还有一种用法, 称之为"
      (Q "命名" (Code "let"))
      ", 其也可以用来引入局部的递归定义."
      (CodeB "(define (fib-iter n)
  (let iter ((a 0) (b 1) (c 0))
    (if (= c n)
        a
        (iter b (+ a b) (+ c 1)))))")
      "与之等价的写法是"
      (CodeB "(define (fib-iter n)
  (define (iter a b c)
    (if (= c n)
        a
        (iter b (+ a b) (+ c 1))))
  (iter 0 1 0))"))
   ((exercise)
    "证明" (Code "fib-iter") "和" (Code "fib")
    "计算了相同的函数.")
   (H3. "高阶过程")
   (P "高阶过程指的是以过程作为参数或者返回值的过程. "
      "或许有人会问为什么需要高阶过程, 那是因为若是没有高阶过程, 许多概念就无法表达. "
      "实际上, 我们已经在第1.5节见过一个高阶过程的例子了, "
      "即函数复合, 现在我们为其取一个名字" (Code "compose") ".")
   (CodeB "(define (compose f g)
  (lambda (x)
    (f (g x))))")
   (P "实际上数学中高阶函数的例子是很多的, 就是往往它们被称为算子, 泛函之类的, 但就是不叫函数. "
      "例如, 求和记号" $sum "在某种意义上就是一个高阶过程.")
   (CodeB "(define (Sigma f a b)
  (if (> a b)
      0
      (+ (f a)
         (Sigma f (+ a 1) b))))")
   ((exercise)
    "请仿照" (Code "Sigma") "的定义编写用以求积的" (Code "Pi") ".")
   (P "函数的幂次也是一种相当经典的高阶函数, 其可以基于函数复合递归地定义:"
      (MB (&= $f^n (Choice0
                    ('id ", 如果" (&= $n $0))
                    ((&compose $f (^ $f (&- $n $1)))
                     ", 否则的话"))))
      "其中" 'id "代表恒等函数, 其对于函数复合而言相当于单位元. "
      "这个定义显然也可以直接地翻译为一个Scheme过程.")
   (CodeB "(define (power f n)
  (if (= n 0)
      identity
      (compose f (power f (- n 1)))))")
   (P "其中" (Code "identity") "可以定义为")
   (CodeB "(define identity
  (lambda (x) x))")
   ((exercise)
    "Church编码是Alonzo Church发明的一种利用" $lambda
    "演算的编码方式. 例如, 在Church编码中, 自然数" $0 "被编码为"
    (CodeB "(define zero
  (lambda (f) (lambda (x) x)))")
    "而自然数" $1 "则被编码为"
    (CodeB "(define one
  (lambda (f) (lambda (x) (f x))))")
    "似乎规律还没有那么明显, 不过自然数" $2 "的编码是"
    (CodeB "(define two
  (lambda (f) (lambda (x) (f (f x)))))")
    "这下读者应该看得比较清楚了. 也就是说, Church编码下的自然数" $n
    "是一个高阶函数, 其以某个函数为输入, 产生了一个新的函数, "
    "其是该函数的" $n "次幂." (Br)
    "以此概念为基础, 我们可以编写一些常见的自然数上的函数, 例如"
    (CodeB "(define (succ n)
  (lambda (f)
    (lambda (x)
      (f ((n f) x)))))")
    (Code "succ") "正如其名, 可以计算一个Church编码下的自然数的后继."
    (CodeB "(define (plus m n)
  ((m succ) n))")
    "而" (Code "plus") "看上去更简单, 因为它利用了" (Code "succ")
    ". 这里我们没有按照" $lambda "演算本来的样子书写, 因为那里的函数都是单参数的. "
    "不过多参数的函数可以藉由Currying转化为多个单参数函数的嵌套, 它们并无本质上的区别. "
    "利用Currying, 以上的" (Code "plus") "可以写成"
    (CodeB "(define plus-curried
  (lambda (m)
    (lambda (n)
      ((m succ) n))))")
    "现在请你定义乘法"
    (Code "mult") "和幂" (Code "expt")
    ". (提示: 也可以先看看下一个练习.) "
    "如果有余力的话, 还可以思考一下前驱"
    (Code "pred") ", 其将Church编码下的" $0
    "变为" $0 ", 而将其他Church编码下的数字" $n
    "变为" (&- $n $1) ".")
   ((exercise)
    "我们定义函数" (Code "powerc") "如下:"
    (CodeB "(define (powerc n)
  (lambda (f)
    (if (= n 0)
        identity
        (compose f ((powerc (- n 1)) f)))))")
    "其可以视为" (Code "power")
    "的Curry化版本, 不过参数顺序也对调了一下. "
    "另外一种看法是" (Code "powerc")
    "将一个自然数转换为其Church编码的版本." (Br)
    "现在请你预测以下几个表达式的值, "
    "而不要直接输进REPL之中查看答案."
    (CodeB "((((powerc 3) (powerc 4)) add1) 0)
((((powerc 4) (powerc 3)) add1) 0)
(((powerc 3) ((powerc 4) add1)) 0)
(((powerc 4) ((powerc 3) add1)) 0)")
    "你看出来什么规律了吗? "
    "或者更确切地说, 对于正整数"
    (Code "m") "和" (Code "n") ", 表达式"
    (Code "((powerc m) (powerc n))") "和"
    (Code "(lambda (f) ((powerc m) ((powerc n) f)))")
    "的含义分别是什么?")
   ((remark)
    (Code "powerc") "也可以定义为"
    (CodeB "(define ((powerc n) f)
  (if (= n 0)
      identity
      (compose f ((powerc (- n 1)) f))))")
    "但是这种句法糖不是在每种Scheme实现中都成立.")
   (H3. "计算行为")
   (P "过程" :gcd "和" :fact "呈现的计算行为有何不同? "
      "实际上, 这只需略微动笔计算即可得知."
      (CodeB "  (gcd 21 13)
= (gcd 13 8)
= (gcd 8 5)
= (gcd 5 3)
= (gcd 3 2)
= (gcd 2 1)
= (gcd 1 0)
= 1")
      (CodeB "  (fact 3)
= (* 3 (fact 2))
= (* 3 (* 2 (fact 1)))
= (* 3 (* 2 (* 1 (fact 0))))
= (* 3 (* 2 (* 1 1)))
= (* 3 (* 2 1))
= (* 3 2)
= 6")
      "它们最大的区别在于, " :fact "需要在计算过程之中不断记住要乘上的数字, "
      "以至于&quot;记忆&quot;不断膨胀, 反观" :gcd ", 它不需要在计算过程之中"
      "记住任何额外的信息, 参数本身就已经构成了计算的全部状态. 如果一个过程在计算之中"
      "所需要的记忆是没有上界可言的, 那么我们就称其为呈现了递归计算行为. 反之, 我们"
      "就称该过程呈现了迭代计算行为. 所谓递归计算行为和迭代计算行为和过程本身的形式"
      "无关, 比如这里的" :gcd "在形式上就是递归的. 有的时候, 我们将呈现了"
      "迭代计算行为但是形式上是递归的过程称为尾递归的. 其实是这样的, 出现在尾位置的"
      "过程调用并不需要记住什么新的信息, 这是最关键的地方. 但是, 尾递归过程是否在"
      "实际执行中真的仅使用有界空间的记忆依赖于语言本身的实现方式.")
   (P "实际上, 存在一种编程的技巧被称为延续传递风格 (Continuation-Passing Style), "
      "其可以用尾递归的形式表达任意的递归过程. 然而, 实际的空间消耗并不可能减少, "
      "因为它把记忆转移到了所谓的延续参数上. 延续是这样一种函数, 其接受值作为参数, "
      "然后完成&quot;剩余的计算&quot;. 对于延续进行&quot;具体化&quot;, 也就是说"
      "用某种非常具体的数据结构来表示延续将导致所谓的&quot;累积器传递风格&quot;. "
      "这种具体化的技术也常被称为所谓的" (Q "去函数化")
      ". 似乎以上的讨论非常抽象, 然而现在我们举一个简单的例子来说明这些想法."
      (CodeB "(define (fact-cps n k)
  (if (= n 0)
      (k 1)
      (fact-cps (- n 1)
                (lambda (v)
                  (k (* n v))))))")
      (CodeB "(define (fact-acc n a)
  (if (= n 0)
      a
      (fact-acc (- n 1) (* n a))))")
      )
   (H3. "复杂度")
   (P "复杂度是对于程序运行的代价的一种度量. ")
   (H2. "列表处理")
   (P "Scheme是Lisp的方言, Lisp旧称LISP, 而LISP代表LISt Processor, 列表处理器之意.")
   (H3. "序对和列表")
   (P "序对是数据的黏合剂, 一个序对恰将两个对象组合成一个对象. 在Scheme中, "
      :cons "用来构造序对, " :car "是第一投影, " :cdr "是第二投影.")
   (CodeB "> (define p (cons 1 2))
> (car p)
1
> (cdr p)
2")
   (P :cons ", " :car ", " :cdr "并非魔法. 实际上, 仅使用第1章"
      "读者所学到的东西, 也可以实现它们.")
   (CodeB "(define (cons x y)
  (lambda (m)
    (m x y)))
(define (car p)
  (p (lambda (x y) x)))
(define (cdr p)
  (p (lambda (x y) y)))")
   (P "所谓列表, 是一种使用序对串联起来的结构, 以一个特殊的对象" (Q "空表") "作结."
      (CodeB "> '()
()
> (cons 1 '())
(1)
> (cons 1 (cons 2 '()))
(1 2)
> (cons 1 (cons 2 (cons 3 '())))
(1 2 3)")
      "空表并非一个字面量, 故我们在它的前面加上了一个单引号" (Code "'")
      ". 这个单引号的作用类似于自然语言中的引用, 例如"
      (Blockquote
       "apple是一种水果, 而" (Q "apple") "是一个具有五个字母的单词.")
      "使用" :cons "构造列表往往是繁琐的, 很多时候我们也可以使用"
      (Code "list") "过程."
      (CodeB "> (list)
()
> (list 1)
(1)
> (list 1 2)
(1 2)
> (list 1 2 3)
(1 2 3)")
      "亦或是继续使用单引号" (Code "'") "."
      (CodeB "> '()
()
> '(1)
(1)
> '(1 2)
(1 2)
> '(1 2 3)
(1 2 3)")
      "值得注意的是, " (Code "'")
      "并没有任何特殊的地方, 其实际上会被转换为"
      (Code "quote") "形式, 例如"
      (Code "'(1 2 3)") "其实就是"
      (Code "(quote (1 2 3))")
      ". 另外, Scheme以及其他Lisp系语言往往具有一种特殊的数据类型, "
      "叫做符号, 其可以通过引用机制引入."
      (CodeB "> (+ 1 (* 2 3))
7
> '(+ 1 (* 2 3))
(+ 1 (* 2 3))")
      "这里的" (Code "+") "和" (Code "*")
      "实际上就是以符号形式出现的. "
      "符号和字符串并不相同, "
      "尽管这些差异之后读者才会了解到. "
      "除了单引号, 也就是" (Code "quote")
      ", Lisp系语言往往还有一种叫做准引用的机制. "
      "这个机制的名字来源于逻辑学家和哲学家Quine. "
      "对于准引用, 我们使用反引号" (Code "`")
      ", 并且其对应于" (Code "quasiquote")
      "形式. " (Code "quasiquote") "和"
      (Code "quote") "的不同之处在于, "
      "我们可以在引用的内部对于引用进行(部分)取消. "
      "对于部分取消, 我们使用" (Code ",")
      ", 其对应于" (Code "unquote")
      "形式. 请看以下例子."
      (CodeB "> `(= (+ 1 (* 2 3)) ,(+ 1 (* 2 3)))
(= (+ 1 (* 2 3)) 7)")
      "可以看到, 准引用在构造基于列表的程序文本表示时特别有用. "
      "这种表示在历史上往往被称为S-exp, "
      "即symbolic expression (符号表达式). "
      "S-exp在John McCarthy的设计里是与M-exp "
      "(mathematical expression, 数学表达式) "
      "相对的一种句法记号, 后者在形式上和一般数学实践类似. "
      "但是, S-exp的含义后来发生了很多变化. "
      "我们对于S-exp的理解更多是从语义上而言的, "
      "而不仅仅是表面上" (Q "层层嵌套的括号")
      ". 语义上的S-exp是一种基于序对和列表的程序表示. "
      "这当然不局限于Lisp系语言, "
      "尽管其他语言可能没有符号, 也没有准引用.")
   ((remark)
    "除了" (Code "unquote") ", 我们还有"
    (Code "unquote-splicing")
    ", 这种形式可以简写为" (Code ",@")
    ". " (Code "unquote-splicing") "和"
    (Code "unquote")
    "类似, 但是其求得的值应该是一个列表, "
    "然后会被展平拼进一个列表里. 请看以下示例:"
    (CodeB "> `(1 ,@(list 2 3) 4)
(1 2 3 4)")
    "当然, 以上其实是一个过于简化的描述, "
    "不同的Lisp系语言之间可能也有差异. "
    "不过, 作者暂时没有在真实程序中看到过别的用法. "
    "另外, 如果只是想给一个列表的尾端拼上一个列表, "
    "也可以使用" (Code "unquote") "和点记号, 例如"
    (CodeB "> `(1 2 . ,(list 3 4))
(1 2 3 4)")
    "尽管我们之前有意避免了点记号, "
    "不过读者稍加实验就会发现这和"
    "序对结构的输出方式其实是一致的, 例如"
    (CodeB "> (cons 1 (cons 2 3))
(1 2 . 3)")
    "这种由序对串起来但是结尾并非空表的结构"
    "有时被人称为improper list.")
   ((remark)
    "除了准引用, 编程语言理论中人们还用Quine"
    "这个名字本身指代求值等于自身的表达式.")
   (H3. "序对和列表的图形表示")
   (P "有道是" (Q "一图胜千言")
      ", 这对于编程领域也不例外. "
      "本节我们介绍一种典型的用于表示序对和列表的图形记号.")
   
   (H3. "列表上的函数")
   (P (Code "length") "计算一个列表的长度.")
   (CodeB "(define (length lst)
  (if (null? lst)
      0
      (+ (length (cdr lst)) 1)))")
   (P (Code "assq") "在所谓的关联列表 (association list) 中进行检索."
      (CodeB "(define (assq key alst)
  (cond ((null? alst) #f)
        ((eq? (caar alst) key) (car alst))
        (else (assq key (cdr alst)))))")
      "关联列表是一种列表, 其每个元素都是一个序对, "
      "这个序对的第一分量从概念上是键, 而第二分量则是值. "
      "在别的语言里, 具有这种功能的数据结构往往被称为字典.")
   (P "这里我们稍微离题, 介绍一下相等谓词" (Code "eq?") ", "
      (Code "eqv?") "和" (Code "equal?")
      ". 从直觉上来说, " (Code "eq?")
      "看重的是所比较对象究竟是否" (Q "同一")
      ", 而" (Code "equal?") "则是比较对象是否"
      (Q "等价") ". 在某种意义上, "
      (Code "eq?") "是对于内涵相等的近似, "
      (Code "equal?") "是对于外延相等的近似. "
      (Code "eqv?") "介于两者之间, "
      "一般可以视为对于" (Code "eq?")
      "进行了一些扩展, 容纳更多的相等.")
   
   (H3. "列表处理工具箱")
   (P "列表可以用来表示有限的序列. 围绕列表, "
      "我们可以设计一组过程, 它们可以对于列表进行各种各样的操作. "
      "这些列表处理的过程可以灵活地组合在一起, 以表达各种各样的概念.")
   (P "或许各种列表处理过程之中最为典型的就是"
      :map ", 它对于列表的每个元素施行某种变换, "
      "而结果仍然是一个列表.")
   (CodeB "(define (map proc lst)
  (if (null? lst)
      '()
      (cons (proc (car lst))
            (map proc (cdr lst)))))")
   (P (Code "filter") "从列表中过滤出满足谓词的元素.")
   (CodeB "(define (filter pred lst)
  (cond ((null? lst) '())
        ((pred (car lst))
         (cons (car lst)
               (filter pred (cdr lst))))
        (else
         (filter pred (cdr lst)))))")
   (P :append "合并两个列表.")
   (CodeB "(define (append lst1 lst2)
  (if (null? lst1)
      lst2
      (cons (car lst1)
            (append (cdr lst1) lst2))))")
   (P (Code "reverse") "反转一个列表.")
   (CodeB "(define (reverse lst)
  (let iter ((rest lst) (result '()))
    (if (null? rest)
        result
        (iter (cdr rest)
              (cons (car rest) result)))))")
   (P :fold-left "和" :fold-right
      "是对于列表处理的抽象.")
   (CodeB "(define (fold-left proc init lst)
  (if (null? lst)
      init
      (fold-left proc (proc init (car lst)) (cdr lst))))
(define (fold-right proc init lst)
  (if (null? lst)
      init
      (proc (car lst)
            (fold-right proc init (cdr lst)))))")
   (P "我们应该注意到, 这里的" :fold-left
      "是尾递归的, 但是" :fold-right
      "不是尾递归的. 不过, 实际上的确可以将" :fold-right
      "定义成尾递归的, 这留给读者思考.")
   ((exercise)
    "定义尾递归的" :fold-right ".")
   (P "我们可以使用" :fold-left "和" :fold-right
      "来表达之前定义的几个列表处理过程.")
   (CodeB "(define (map proc lst)
  (fold-right
   (lambda (a d)
     (cons (proc a) d))
   '() lst))
(define (filter pred lst)
  (fold-right
   (lambda (a d)
     (if (pred a) (cons a d) d))
   '() lst))
(define (append lst1 lst2)
  (fold-right cons lst2 lst1))
(define (reverse lst)
  (fold-left
   (lambda (a d) (cons d a))
   '() lst))")
   (H3. "列表处理: 更进一步")
   (P "上一节我们已经讨论了列表处理的最基本的一些模式, "
      "现在我们想要处理一些更加复杂的问题.")
   (P "许多时候, 虽然我们希望使用" :map
      "来对于列表的每个元素施行某种变换, 但是这种变换返回的并不是一个结果, "
      "而是一列结果. 从某种角度来说, 此时列表处理作为有限序列带来的可复合性"
      "被稍稍破坏了. 然而, 我们很容易修复这个问题, 通过一个与" :map
      "类似的过程" :append-map ", 有时也被称为" :flatmap ".")
   (CodeB "(define (append-map proc lst)
  (if (null? lst)
      '()
      (append (proc (car lst))
              (append-map proc (cdr lst)))))")
   (P "和" :map "不同的是, " :append-map
      "使用" :append "将变换的结果连接在一起, 起到了展平的效果, 因而"
      :flatmap "的确也是一个合适的名字, 这被其他许多编程语言所采用.")
   (P "为了刻画" :append-map "的用途, 接下来我们举一个稍微复杂一点的例子, "
      "即所谓的" $n "皇后. 这个问题要求我们枚举出在一个" (&c* $n $n)
      "的棋盘上放置" $n "枚皇后棋子并使得这些棋子相互之间无法攻击的所有可能方案.")
   (P "在编写程序之前, 我们最好先观察一下问题的结构, 有时简单的观察可以"
      "极大地简化程序或者提高效率. 当然, 读者也可以观察良久, 不过那更多是数学家的习惯. "
      "首先, 我们注意到既然皇后可以自由地横行或直行, 那么对于可能的方案而言, "
      "每一列和每一行必恰有一个皇后. 显然, 读者看出来我们可以将方案表示为一个置换. "
      
      )
   (H2. "符号处理")
   (P "Lisp统治了古典AI的时代, 那也被称为符号AI的时代. "
      "就历史而言, 那时的人们似乎相信能够对于符号进行处理, "
      "而非仅仅进行数值计算, 可以视为一种智能的标志. "
      "当然, 这种观念业已被大众所抛弃, "
      "提到符号AI时他们只会想到所谓的" (Q "专家系统")
      ", 作为一种讽刺和嘲弄的稻草人. "
      "不过, 能够对于符号进行处理的各种技术本身, "
      "早已融入到了日常计算生活之中.")
   (H3. "符号求导")
   (P "我们以这个例子开始, 在某种意义上是因为其具有历史意义. "
      "John McCarthy设计Lisp语言的初衷之一是为了描述他的符号求导算法. "
      "这个算法是典型的基于模式的规则导向程序. "
      "我们并不全然遵循历史, 而是先引入一个所谓的模式匹配宏."
      (CodeB "(define-syntax match
  (syntax-rules (guard)
    ((_ v) (error 'match &quot;~s&quot; v))
    ((_ v (pat (guard g ...) e ...) cs ...)
     (let ((fk (lambda () (match v cs ...))))
       (ppat v pat (if (and g ...) (let () e ...) (fk)) (fk))))
    ((_ v (pat e ...) cs ...)
     (let ((fk (lambda () (match v cs ...))))
       (ppat v pat (let () e ...) (fk))))))
(define-syntax ppat
  (syntax-rules (unquote)
    ((_ v () kt kf) (if (null? v) kt kf))
    ((_ v (unquote var) kt kf) (let ((var v)) kt))
    ((_ v (x . y) kt kf)
     (if (pair? v)
         (let ((vx (car v)) (vy (cdr v)))
           (ppat vx x (ppat vy y kt kf) kf))
         kf))
    ((_ v lit kt kf) (if (eqv? v (quote lit)) kt kf))))")
      "当然, 读者可能完全看不明白, 因为它使用了宏. "
      "宏是对于句法的变换, 其是一种可靠的语言扩展机制. "
      "我们并不会在这里讨论宏的使用方法, "
      "而是直接呈现如何使用" (Code "match") ".")
   (P "我们直接给出符号求导过程" (Code "D") "的定义."
      (CodeB "(define (D e v)
  (match e
    (,n (guard (number? n)) 0)
    (,x (guard (symbol? x)) (if (eq? x v) 1 0))
    ((+ ,e1 ,e2) `(+ ,(D e1 v) ,(D e2 v)))
    ((* ,e1 ,e2) `(+ (* ,e1 ,(D e2 v))
                     (* ,e2 ,(D e1 v))))))")
      
      )
   ((exercise)
    "对于符号求导过程的定义进行补充, 以涵盖常见的函数.")
   (H3. "一个简单的解释器")
   (P "本节我们引入一个简单的解释器, "
      "但是从某种意义上来说, "
      "学习编写解释器并不是本节的目的. "
      "实际上, 本节只是顺带引入一些概念和想法, "
      "其在后文中十分有用.")
   (P "先让我们引入用于描述句法的文法. "
      "这里我们所刻画的特定文法常被人称为BNF文法, "
      "或者说所谓的扩展BNF文法. "
      "但是, BNF文法实际上没有具体的标准, "
      "所以说各种材料里使用的BNF文法都有微妙的差异.")
   (P "以下是BNF文法的一个简单例子, 用于描述前一节的函数"
      (Code "D") "的输入" (Code "e") "的形状:"
      (CodeB "&lt;exp> ::= &lt;num>
       |  &lt;var>
       |  (+ &lt;exp> &lt;exp>)
       |  (* &lt;exp> &lt;exp>)")
      "像" (Code "&lt;exp>") "这种我们称之为" (Q "非终结符号")
      ", 惯例是在外围以尖括号作为提示. 像" (Code "+")
      "和" (Code "*") "被人称为" (Q "终结符号")
      ". 有时人们也使用大小写来区分这两种符号. "
      "不过, 具体的这种记号约定其实完全不重要, "
      "因为将其用编程语言表达时大多歧义也会消除. "
      "不过, 本书我们只是非形式化地使用BNF记号.")
   (P "值得注意的是, 我们使用BNF所描述的其实并非字符串的集合, "
      "而实际上是Scheme值(或者说对象)的集合. "
      "后者或许可以说是语义或者概念上的BNF? "
      "当然, 这种说法是我自己取的, 并不是公认的术语. "
      "在别的编程语言之中, 各种程序(文本)上的程序"
      "往往都会包含一个句法分析器 (parser). "
      "一个parser将字符串形式的程序文本转换为更有结构的表示, "
      "而这种更有结构的表示往往称为抽象句法树 (AST). "
      "我们遵循Lisp系语言的惯例, 将S-exp当作AST运用. "
      "这也正是为什么我说我们的BNF只是语义或者概念上的.")
   (P "处理由BNF所描述的句法的程序"
      "往往遵循着一种口口相传的简单技巧. "
      "这种技巧有时会被某些材料明确点出, "
      "但更多时候隐藏在字里行间, "
      "被无数人不断重复发明和理解. "
      "实际上, 这种技巧简而言之就是"
      (Q "遵循文法") ", 更一般的就是" (Q "遵循结构")
      ". 这种技巧当然相当通用, "
      "但不是每个程序员都能够熟练掌握.")
   (P "我们以极其简单的程序来刻画这一想法. "
      "我们打算编写一个极其简单的语言的解释器. "
      "至于这个语言是什么, 其句法如下:"
      (CodeB "&lt;exp> ::= &lt;num>
       |  &lt;var>
       |  (let &lt;var> &lt;exp> &lt;exp>)
       |  (+ &lt;exp> &lt;exp>)
       |  (* &lt;exp> &lt;exp>)")
      "这个语言的语义读者应该能够猜出来, "
      "它在任何方面都没有令人惊讶的地方. "
      "它和我们之前的符号求导程序所接受的语言相比, "
      "多了一种构造用于引入变量绑定, "
      "这是为了与变量提及形成对称而已.")
   (P "我们的解释器" (Code "interp")
      "具有两个参数, 一个是表达式" (Code "exp")
      ", 另一个是环境" (Code "env")
      ". 环境是一种上下文 (context), "
      "其将变量映射为它们的值. "
      "一个解释器对于程序进行求值 (evaluation), "
      "这里的程序是表达式, 最终得到一个值 (value)."
      
      )
   (H3. "给定句法的句子生成")
   (P "如果没有符号求导的话, 或许本来这应该是第一节. "
      "本节我们呈现一种历史上颇为流行的程序设计模式, "
      "有的人将其称为" (Q "模式导向编程")
      ". 前一节可以算是模式导向编程的例子, "
      "但从历史来看其写法并不特别典型. "
      "实际上, 模式导向编程更特指那种以"
      (Q "非常具体的数据结构")
      "编码了模式性知识, "
      "自动产生一个可以运行的特制过程的程序. "
      "并且, 这种数据结构往往就是S-exp (符号表达式).")
   
   (H3. "模式匹配")
   
   (H2. "状态与对象")
   (H3. "赋值与变动")
   (H3. "局部状态与对象")
   (H3. "消息传递")
   
   (H2. "流处理")
   
   ))