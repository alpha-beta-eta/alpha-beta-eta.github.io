#lang racket
(provide imp3_p2)
(require "imp3_defs.rkt")
(define imp3_p2
  (list
   (Ch "2" "Scheme语言")
   (P "Scheme是一种在精神上接近于函数式编程语言, 但是在许多方面又类似于诸如Algol 60这样更加传统的语言的编程语言. "
      "Scheme和Algol 60之间主要的相似之处在于它们都是词法作用域的块结构语言. "
      (Em "词法作用域") "意味着变量可见的代码体, 或者说" (Em "作用域") ", 只取决于代码的结构, "
      "而不取决于计算的动态性质 (就像许多Lisp方言所采用的动态作用域那样). "
      (Em "块结构") "意味着作用域可以嵌套 (在块中); 任何语句 (或者在Scheme中, 表达式) "
      "都可以引入一个新的块, 带有只在该块内可见的自己的局部变量. Scheme与Algol 60的不同之处在于它是一种"
      (Em "应用序") "语言, 这意味着一个函数应用的子表达式, 即函数表达式和参数表达式, "
      "总是在应用执行之前被求值. (与之相对的是, 在Algol 60中, 对于按名传递的参数的求值直到该参数被使用时才发生.) "
      "此外, Scheme支持第一级函数, 或者说" (Em "闭包") ". 闭包是将函数与其自由变量在闭包创建时的词法绑定组合起来的对象. "
      "闭包是第一级数据对象, 因为它们可以作为参数传递给其他函数, 或者作为值从其他函数返回, 或者无限期地存储在系统之中.")
   (P "Scheme也支持第一级延续. 延续是一个体现了" (Q "计算的剩余部分")
      "的Scheme函数. 任何Scheme表达式的延续 (每个表达式都有一个延续存在着, 等待着它的值) "
      "决定了要用该表达式的值来做什么. 这个延续总是存在着的, 不论是在哪种语言实现之中, "
      "因为系统能够从计算的每一点处继续进行下去. Scheme只是提供了将这个延续作为一个闭包来获得的机制. "
      "延续一旦获得, 就可以被用来从获得它的那一点处继续, 或者说重新开始计算, "
      "不管计算之前是否已经完成, 即不管该延续是否已经被显式或者隐式地使用过. "
      "这对于处理异常时的非局部退出是有用的, 对于诸如协程或者任务这样的复杂控制结构的实现也是有用的.")
   (P "Scheme和Lisp都基于" $lambda "演算. " $lambda "演算是一种用来研究函数的数学语言. "
      "1982年, Rosser总结了" $lambda "演算的历史, 其根源可以追溯到Frege在1893年的工作以及Schönfinkel在1924年的工作 "
      (Cites "Ros82") ". 此后, Church和Curry对于" $lambda "演算及相关问题进行了广泛的研究 "
      (Cites "Chu41" "Cur58") ". 阅读本学位论文并不必须具备" $lambda
      "演算的知识, 尽管这对于理解Lisp和Scheme的全部力量和重要性当然是有用的.")
   (P "McCarthy在1960年左右引入了Lisp (这使得它成为至今仍在使用的第二古老的计算机编程语言, 仅次于Fortran) "
      (Cites "McC60") ". McCarthy最初的语言常常被称为" (Em "纯Lisp") ", 因为它完全是面向表达式的. "
      "随后的Lisp方言包含了许多不同种类的命令式控制结构. 早期的Lisp方言采用动态作用域, 并且不允许第一级函数, "
      "这明确地背离了" $lambda "演算.")
   (P "Sussman和Steele于1975年引入了Lisp的Scheme方言 " (Cites "Sus75")
      ". Scheme通过支持词法作用域和第一级函数, 更加准确地反映了" $lambda
      "演算. 因为采用了词法作用域而非传统的动态作用域, Scheme在许多方面类似于Algol 60以及诸如Pascal和C这样的其他块结构语言.")
   (P "Steele将Common Lisp描述为许多不同的Lisp方言的组合 " (Cites "Ste84")
      ". 尽管Common Lisp是一种大得多的Lisp方言, 它部分地基于Scheme. "
      "与除了Scheme以外的所有流行的Lisp方言不同, Common Lisp提供了词法作用域和第一级函数.")
   (P "Scheme和Lisp都是" (Em "弱类型") "语言, 这意味着对于类型正确性的确定被推迟到了运行时, 而非在编译时进行分析. "
      "与之相对的是, Algol 60和Pascal是" (Em "强类型") "语言. ML语言 " (Cites "Car83a" "Gor79" "Mil84")
      " 是一种具有词法作用域和第一级函数的强类型语言. ML的类型系统与Algol 60和Pascal的不同, "
      "在于一个表达式的类型由上下文确定, 而非由用户的声明确定. "
      "强类型使得编译之后的错误更少, 并且有可能生成更加高效的代码. 然而, 在实践中, "
      "类型系统以许多对于Lisp程序员来说不可接受的方式约束着程序员: 数据不能被解释为程序, 列表必须是同质的, "
      "并且如果不重新编译其他依赖的函数, 函数就不容易被重新定义 (例如为了调试).")
   (P "Scheme语言由一集" (Em "句法形式") "和" (Em "原始函数") "构成. "
      "各个Scheme系统在所提供的特定的句法形式和原始函数上差别很大. 本学位论文集中于一小集最为重要的, 或者说"
      (Em "核心") "的句法形式. 本章描述了这个集合, 以及 (以核心集合定义的) 句法扩展的集合, "
      "还有本学位论文的剩余部分中以Scheme写成的程序所采用的原始函数的集合. "
      "之后是对于三个重要的Scheme概念的讨论: 闭包, 赋值和延续. 本章的最后一节呈现了Scheme的一个元循环解释器.")
   (Sec "2.1" "句法形式和原始函数")
   (P "Scheme表达式的句法包括一集核心句法形式 (" (Em "核心语言") "), 连同一集" (Em "句法扩展")
      ". 句法扩展可以由系统提供, 也可以由程序员定义. "
      "任何句法扩展都必须以核心句法形式, 其他句法扩展, 以及函数来定义, 从而底层的实现只需要支持核心形式.")
   (P "函数可以分为两类: 原始的 (由Scheme系统提供) 和用户定义的. "
      "一些原始函数可以由宿主语言, 例如汇编语言的代码来支持, 而另一些则可以用Scheme写成. "
      "然而, 这种区分在本学位论文中并不相关; 重点在于对核心句法形式的支持, 而不在于语言所提供的特定的原始函数.")
   (P "本节首先介绍核心语言. 之后是对于本学位论文中所采用的原始函数和句法扩展的两个小集合的描述.")
   (SSec "2.1.1" "核心句法形式")
   (P "核心语言随系统而异. 一般说来, 核心语言越小, 解释器或者编译器就越小且越简单. "
      "然而, 对于小的核心语言而言, 剩余的句法形式中的大多数都必须由句法扩展来提供. "
      "这可能导致效率的损失, 除非使用复杂的技术来恢复在从句法扩展到核心语言的变换中可能变得模糊的信息. "
      "许多Scheme系统将之后介绍的一些句法扩展当作核心形式. 类似地, 另一些系统将以下的一些核心形式当作句法扩展. "
      "这个集合是特地设计来展示该语言最重要的特性以及Scheme系统对它们的支持的.")
   (P "Scheme的一个重要方面是任何Scheme程序本身都是Scheme数据. Scheme支持列表, 例如" (Code "(a b c)")
      ", 符号, 例如" (Code "xyz") ", 整数, 例如" (Code "12934") ", 字符串, 例如" (Code "\"hi there\"")
      ", 以及其他类型的对象. 同时, Scheme变量是符号, 例如" (Code "x") ", Scheme复合表达式是列表, 例如"
      (Code "(if (eq? x 0) 0 (* x y))") ", 而Scheme常量是数字, 字符串和其他类型的对象. "
      "(列表和符号可以通过" (Code "quote") "句法形式被当作数据.) "
      "这简化了以Scheme来编写Scheme的解释器, 编译器和编程工具, 尽管列表记号的使用往往需要大量的括号.")
   (P (FigRef "2.1") "给出了核心语言的一个语法. 从技术上说, 这个语法在两个方面是歧义的: "
      "每个表达式都匹配第一个子句 (因为每个表达式都是一个对象), 而每个匹配" (Code "quote") ", " (Code "lambda") ", "
      (Code "if") ", " (Code "set!") "或者" (Code "call/cc") "子句的表达式也匹配最后一个子句. "
      "歧义通过选择最为特定的产生式来解决.")
   ((Fig "2.1" "Scheme核心语言的句法")
    (let ()
      (define (Prod rhs) (Tr (Td (C 'core)) (Td $rarr) (Td rhs)))
      (CTable
       (Prod (C 'object))
       (Prod (C 'variable))
       (Prod (C '(quote object)))
       (Prod (C '(lambda (variable ...) core)))
       (Prod (C '(if core core core)))
       (Prod (C '(set! variable core)))
       (Prod (C '(call/cc core)))
       (Prod (C '(core core ...))))))
   (P "以下是对于每种表达式的意义的一个快速概览:")
   (P (C 'object) ": 任何除列表或者符号之外的对象都被当作常量. "
      "列表或者符号不被当作常量, 因为它总是可以匹配一个更加特定的句法形式.")
   (P (C 'variable) ": 任何符号都被当作对于一个变量绑定的引用, 该变量应当由外围的" (Code "lambda") "绑定.")
   (P (C '(quote object)) ": 在" (Code "quote") "表达式之内的列表或者符号被当作常量. "
      "换言之, 其正常的句法解释被禁用了. " (C '(quote object)) "常常以单个引号来缩写, 例如, "
      (Code "(quote (a b c))") "缩写为" (Code "'(a b c)") ".")
   (P (C '(lambda (variable ...) core)) ": " (Code "lambda") "表达式求值为一个闭包. 闭包是函数体" (C 'core)
      "与该函数的自由变量 (那些不作为形式参数出现, 因而由外围的" (Code "lambda")
      "表达式所绑定的变量) 的绑定的组合. 变量" (Code (I "variable") " ...") "是函数的" (Em "形式参数")
      ". 当闭包随后被应用时, 每个形式参数都会被绑定到相应的" (Em "实际参数")
      ". 这些绑定, 连同保存在闭包中的自由变量的绑定, 构成了函数体的" (Em "环境")
      "; 在函数体中所引用的任何变量的值都可以在这个环境中找到.")
   (P (C '(if core core core)) ": " (Code "if") "表达式根据第一个子表达式的值, 引起对第二个或者第三个子表达式的求值. "
      "如果第一个求值为真, 那么第二个就会被求值, 并返回其结果. 如果不是, 那么第三个就会被求值, 并返回其结果.")
   (P (C '(set! variable core)) ": 这个句法形式指定将变量" (C 'variable) "赋以对" (C 'core)
      "求值的结果; 这个结果也是" (Code "set!") "表达式的值. " (Code "!") "的出现是为了表明有副作用.")
   (P (C '(call/cc core)) ": " (Code "call/cc") " (" (Code "call-with-current-continuation") "的简写) 指定对"
      (C 'core) "求值, 并将其结果 (必须是单参数的闭包) 应用于当前延续 (这会在" (SecRef "2.4")
      "进一步解释). {原注: 句法形式" (Code "call/cc") "常常实现为函数; 既然它接受已求值的参数, "
      "它就不需要特殊的求值规则. 它在这里被当作句法形式, 是因为对它的支持对于编译器或解释器以及底层系统来说是根本性的.}")
   (P (C '(core core ...)) ": 这个句法形式指定对所有子表达式求值, 并将最左边表达式的值 (必须是闭包) 应用于剩余表达式的值. "
      "{原注: 这蕴涵着, 并且事实的确如此, 所有的Scheme函数应用都以前缀记法书写. "
      "对于大多数语言所提供的传统的二元前缀和一元后缀函数的集合, 并没有特殊情形.} "
      "{译注: 原文如此, 但是从上下文来看, 似应为二元中缀和一元前缀.}")
   (SSec "2.1.2" "原始函数")
   (P "Scheme提供了用于算术计算, 列表和符号处理, 以及各种其他应用的原始函数. "
      "本学位论文主要关注列表和符号处理函数, 因为它依赖于这些函数来展示对于Scheme表达式的分析和求值. "
      "不过, 某些算术函数也是需要的, 另外还需要少数几个特殊用途的函数.")
   (P "这里所给出的原始函数在序对, 列表, 符号, 整数和向量上进行操作. 整数和任何其他语言中的相同. "
      (Em "符号") "是与变量名或者其他名字相似的原子对象, 例如" (Code "ThisIsAnAtom") ", " (Code "Hello-Mom") "和"
      (Code "cons") ". 在Scheme编译器中, 符号常常被用来表示变量; 它们也常用作自然语言程序中的普通名字. "
      "符号特别适合用作变量的一个方面是, 任意两个看起来一样的符号都是相同的 (见下面的" (Code "eq?")
      "). 与之相对的是, 两个列表可能不是同一个对象, 即便它们看起来是相同的.")
   (P (Em "序对") "是Scheme中列表和其他结构的基本构造单元. 序对是具有两个域的结构, 即" (Code "car") "域和"
      (Code "cdr") "域. 序对写成由圆括号围住并由点分隔的两个对象, 例如, " (Code "(a . b)") "是其" (Code "car")
      "为符号" (Code "a") "而其" (Code "cdr") "为符号" (Code "b") "的序对. 这种记号常常被称为" (Em "点对") "记号.")
   (P "序对可以嵌套到任意的深度, 因而对于构造各种各样的结构是有用的. 一种这样的结构, " (Em "列表")
      ", 是如此常见以至于被赋予了特殊的句法. 列表是通过" (Code "cdr")
      "域链接起来的序对的序列, 打印为由圆括号围住的对象的序列 (不以点分隔). 列表的末尾 (最后的" (Code "cdr")
      "域) 由一个特殊的对象" (Code "()") "表示, 称为空表. 列表" (Code "(a b c)")
      "是三个元素的列表, 实际上就是序对的集合" (Code "(a . (b . (c . ())))") ".")
   (P (Em "向量") "在空间和访问时间上比列表更加高效, 因为它们存储在连续的内存位置, 而不是链接起来的单元里. "
      "四个元素的向量通常会占用五个内存位置, 五个中的第一个存放长度, 而四个元素的列表通常会占用八个内存位置 (四对内存位置). "
      "向量以类似于列表的句法书写, 只是前面有一个" (Code "#") ", 例如" (Code "#(a b c d e)")
      ". 通常只有当结构的大小事先已知, 并且结构的长度超过少数几个元素时才使用向量. "
      "当结构较小, 最终大小无法提前知道, 或者结构需要递增地构造时, 就使用列表. "
      "改变列表的大小只需要添加或者移除一个序对或者一集序对, 而改变向量的大小则需要创建一个新的向量.")
   (P "字符串, 字符, 有理数, 浮点数, 以及各种其他数据类型也能在大多数Scheme系统中找到, "
      "但是它们在本学位论文中至多扮演次要的角色. 特别地, 字符串打印为双引号之内的字符序列, 例如" (Code "\"hi there\"")
      ", 它们在一些程序中被用作错误消息, 除此之外别无他用.")
   (P "应该简要地解释一下Scheme的布尔值的概念. 在Scheme中, 对于条件表达式, 即" (Code "if")
      "的目的而言, 除了一个对象之外的所有对象都被认为是真. 唯一的假对象与空表" (Code "()")
      "是相同的对象. 这个事实在写得好的Scheme代码中很少被使用, 但是知道它是重要的. "
      "当布尔常量出现在行文中时, 假值自然以" (Code "()") "的形式出现, 而真值以" (Code "t") "的形式出现. (更精确地说, 是"
      (Code "'()") "和" (Code "'t") ", 或者" (Code "(quote ())") "和" (Code "(quote t)") ".) "
      "{译注: 这反映了1987年时Scheme的情况. 自R5RS以来, 空表与假是不同的对象, 只有" (Code "#f") "是假.}")
   (P "以下简要描述的每个原始函数都以将其名字应用于一集参数的形式给出. 函数的名字就是访问该函数的变量名. "
      "参数的数目和参数的类型由示例应用的形式暗示. 例如, 对于" (Code "car") "的描述的标题, " (C '(car pair)) ", 声明了"
      (Code "car") "是一个单参数的函数, 其参数必须是一个序对.")
   (P (C '(+ int_1 int_2)) ", " (C '(- int_1 int_2)) ", " (C '(* int_1 int_2)) "和" (C '(/ int_1 int_2))
      "是标准的整数加法, 减法, 乘法和除法运算. 假定除法将结果截断.")
   (P (C '(= int_1 int_2)) ", " (C '(< int_1 int_2)) ", " (C '(> int_1 int_2)) ", " (C '(<= int_1 int_2)) "和"
      (C '(>= int_1 int_2)) "是标准的整数关系谓词. 如果关系成立, 每个都返回真值, 否则返回" (Code "()") ".")
   (P (C '(eq? obj_1 obj_2)) "在" (C 'obj_1) "和" (C 'obj_2) "是相同的对象时返回真值, 否则返回假值" (Code "()") ". "
      (Code "?") "常常被附加到用作谓词的函数的名字之后. 打印起来相同的两个符号从不会是不同的, "
      "而两个序对或者两个向量如果在不同的时间被创建, 那么就是不同的. 例如, " (Code "(eq? 'a 'a)") "为真, 而"
      (Code "(eq? (cons 'a 'b) (cons 'a 'b))") "不为真. {译注: 原文将前者写作" (Code "(eq? a a)") ", 漏掉了引号.} 然而, "
      (Code "((lambda (x) (eq? x x)) (cons 'a 'b))") "为真, 因为" (Code "eq?") "的两个参数都由同一个" (Code "cons")
      "操作创建. 这个性质实际上只有在允许对于对象的副作用时才是重要的; "
      "对一个对象的改变会改变另一个对象, 当且仅当这两个对象是相同的.")
   (P (C '(cons obj_1 obj_2)) "创建一个新的序对, 例如, " (Code "(cons 'a 'b)") "返回" (Code "(a . b)")
      ". 如果第二个参数是列表, 那么" (Code "cons") "可以看成是创建了一个新的列表, 其第一个元素是" (C 'obj_1) "而其尾部是"
      (C 'obj_2) ", 例如, " (Code "(cons 'a '(b c))") "返回" (Code "(a b c)") ".")
   (P (C '(list obj_1 obj_2 ...)) "接受任意数目的参数, 并创建以" (C 'obj_1) "为第一个元素, " (C 'obj_2)
      "为第二个元素, 以此类推的列表, 例如, " (Code "(list 'a 'b 'c)") "返回" (Code "(a b c)") ". 这比相应的" (Code "cons")
      "的应用" (Code "(cons 'a (cons 'b (cons 'c '())))") "更加方便.")
   (P (C '(car pair)) "返回" (C 'pair) "的" (Code "car") "域, 例如, " (Code "(car '(a . b))") "返回" (Code "a")
      ". 如果参数是列表, " (Code "car") "可以看成是返回列表的第一个元素, 例如, " (Code "(car '(a b c))") "返回" (Code "a") ".")
   (P (C '(cdr pair)) "返回" (C 'pair) "的" (Code "cdr") "域, 例如, " (Code "(cdr '(a . b))") "返回" (Code "b")
      ". 如果参数是列表, " (Code "cdr") "可以看成是返回列表的尾部, 例如, " (Code "(cdr '(a b c))") "返回" (Code "(b c)") ".")
   (P (Code "car") "和" (Code "cdr") "的复合经常被替换为具有" (Code "c...r") "形式的名字的函数, 其中" (Code "...")
      "表示2次或更多次字母" (Code "a") " (代表" (Code "car") ") 和" (Code "d") " (代表" (Code "cdr") ") 的出现. 例如, "
      (Code "cdar") "等同于" (Code "(lambda (x) (cdr (car x)))") ", 而" (Code "caddr") "等同于"
      (Code "(lambda (x) (car (cdr (cdr x))))") ". 使用这些函数有助于缩短和简化代码.")
   (P (C '(set-car! pair obj)) "将" (C 'pair) "的" (Code "car") "域改变为" (C 'obj) ", 实际上丢弃了旧的" (Code "car")
      "域, 并且破坏性地改变了" (C 'pair) "作为其一部分的任何结构. 和" (Code "set!") "一样, " (Code "!")
      "的出现是为了表明有副作用. " (Code "set-car!") "和 (下面的) " (Code "set-cdr!")
      "很少有用; 它们在本学位论文中被用来记录堆上分配的环境中变量绑定的改变, 即用来支持" (Code "set!") ".")
   (P (C '(set-cdr! pair obj)) "改变" (C 'pair) "的" (Code "cdr") "域.")
   (P (C '(length list)) "计数并返回" (C 'list) "中元素的数目. 例如, " (Code "(length '(a b c))") "为" (Code "3") ".")
   (P (C '(append list_1 list_2)) "由" (C 'list_1) "的元素后面跟着" (C 'list_2) "的元素来创建一个新的列表. 例如, "
      (Code "(append '(a b) '(d e))") "为" (Code "(a b d e)") ". {译注: 原文此处的结果写作" (Code "(a b c d)")
      ", 应为笔误.}")
   (P (C '(make-vector n)) "创建长度为" (C 'n) "的新向量.")
   (P (C '(vector-ref vector int)) "返回" (C 'vector) "的第" (C 'int) "个元素 (从零开始).")
   (P (C '(vector-set! vector int obj)) "将" (C 'vector) "的第" (C 'int) "个元素改变为" (C 'obj) ".")
   (P (C '(vector-length vector)) "返回" (C 'vector) "中元素的数目; 向量的长度总是记录在向量之中.")
   (P (C '(box obj)) "创建一个包含" (C 'obj) "的单单元盒子.")
   (P (C '(unbox box)) "返回" (C 'box) "的内容.")
   (P (C '(set-box! box obj)) "将" (C 'obj) "存储到" (C 'box) "之中.")
   (P (C '(integer? obj)) ", " (C '(symbol? obj)) ", " (C '(string? obj)) ", " (C '(pair? obj)) ", " (C '(list? obj))
      "和" (C '(null? obj)) "都在对象具有适当的类型时返回真, 否则返回假. 谓词" (Code "null?") "只对一个对象" (Code "()")
      "返回真. 谓词" (Code "list?") "对于序对和" (Code "()") "返回真, 即它不会检查一个序对序列最后的" (Code "cdr")
      "是否为" (Code "()") ".")
   (P (C '(map closure list)) "将" (C 'closure) "应用于" (C 'list) "的每个元素, 并返回由所得到的值构成的新列表. 例如, "
      (Code "(map car '((a b) (c d) (e f)))") "为" (Code "(a c e)") ".")
   (P (C '(apply closure list)) "将" (C 'closure) "应用于" (C 'list) "的元素; " (C 'list)
      "的每个元素都作为单独的参数传递给" (C 'closure) ". 例如, " (Code "(apply + '(3 4))") "与" (Code "(+ 3 4)")
      "具有相同的结果. 以" (Code "apply") "来拆开大小已知的列表, 常常比用相应的" (Code "car") "和" (Code "cdr")
      "的应用更加容易. 之后所描述的" (Code "record") "句法扩展使用了" (Code "apply") ".")
   (P (C '(error string)) "中止正在运行的Scheme程序, 并给出由" (C 'string) "所表示的消息. {原注: 这个特性通常用"
      (Code "call/cc") "来实现.}")
   (SSec "2.1.3" "句法扩展")
   (P "句法扩展提供了一种以其他句法形式和函数来定义新的句法形式的方法. 存在着各种不同的指定句法扩展的机制. "
      "在本节中, 它们由" (Em "输入模式") "和" (Em "输出模式") "的序对来指定, 其中用斜体来突出模式变量. "
      "{原注: 这种记号类似于Eugene Kohlbecker所提出的一种句法扩展机制 " (Cites "Koh86") ".}")
   (P "句法扩展在Scheme中是一种重要的工具, 因为它减少了由解释器或者编译器识别的句法形式的数目, "
      "而同时允许完全的句法灵活性. 句法扩展所蕴涵的变换发生在编译或者解释之前, "
      "所以编译器或者解释器只需要寻找核心形式.")
   (P "同等重要的是从程序员的角度来看的概念上的简单性; 一旦学会了少数的核心形式, 剩下的就只是理解所发生的变换的问题了. "
      "人们可以抽象地看待句法扩展的作用, 而不考虑底层的实现, 或者也可以查看变换, 并试图以熟知的核心形式来理解它.")
   (P "讨论Scheme中句法扩展的所有有趣的可能性不在本学位论文的范围之内, "
      "但是有一些标准的句法扩展在本学位论文之中被使用, 需要在这里讨论. "
      "另外, 少数其他可能的在这里没有使用的扩展也值得注意, 因为它们展示了Scheme, 特别是Scheme的第一级闭包的有趣用法.")
   (P "也许最重要的句法扩展是" (Code "begin") ", 因为其重要性, 它也常常被包括为核心句法形式. "
      (C '(begin exp_1 exp_2 ...)) "首先对" (C 'exp_1) "求值, 然后对" (C 'exp_2)
      "求值, 以此类推, 返回最后一个表达式的值. 除了最后一个表达式之外的所有表达式的值都被忽略, 因此, " (Code "begin")
      "只有在这些表达式引起诸如赋值或者输入/输出这样的副作用时才是有用的. " (Code "begin")
      "的句法扩展利用了Scheme的应用序求值:"
      (CodeB "(begin " (I "exp") (Sub "1") ") &rarr; " (I "exp") (Sub "1") "
(begin " (I "exp") (Sub "1") " " (I "exp") (Sub "2") " ...) &rarr;
  ((lambda (x) (begin " (I "exp") (Sub "2") " ...)) " (I "exp") (Sub "1") ")"))
   (P "这个变换是递归地描述的. 基础情形是恰有一个子表达式的" (Code "begin") "表达式; 它简单地被变换为该子表达式本身. "
      "在所有其他情形下, 引入了一个" (Code "lambda") "表达式以推迟对第二个以及之后的子表达式的求值. 这个" (Code "lambda")
      "被应用于第一个子表达式的结果; 因为应用序, 这必定发生在对函数体的求值, 从而对" (Code "begin")
      "形式的第二个以及之后的子表达式的求值之前. 必须对这个变换施加一个微妙的限制: 被引入到展开之中的变量" (Code "x")
      "不可在" (Code (I "exp") (Sub "2") " ...") "中自由地出现. 也就是说, 由这个" (Code "lambda") "表达式创建的对" (Code "x")
      "的新绑定, 不可" (Em "捕获") "这些表达式之内任何地方对" (Code "x") "的引用.")
   (P "以下函数返回" (Code "(a b)") ", 而不管其参数的值为何:"
      (CodeB "(lambda (x)
  (begin
    (set! x 'b)
    (cons 'a (cons x '()))))"))
   (P "方便起见, Scheme将" (Code "lambda") "表达式的体当作隐式的" (Code "begin") ", 所以上面的表达式可以写成:"
      (CodeB "(lambda (x)
  (set! x 'b)
  (cons 'a (cons x '())))")
      "{译注: 原文此处写作" (Code "(set! x b)") ", 漏掉了引号.} 对于" (Code "let") ", " (Code "recur") "和" (Code "record")
      "的体, 以及" (Code "cond") "和" (Code "record-case") " (马上就会讨论) 的子句, 这也是成立的.")
   (P "句法形式" (Code "let") "是一个句法扩展, 也展开为" (Code "lambda") "表达式的直接应用:"
      (CodeB "(let ([" (I "var") " " (I "val") "] ...) " (I "exp") " ...) &rarr;
  ((lambda (" (I "var") " ...) " (I "exp") " ...) " (I "val") " ...)")
      "方括号用来突出变量/值绑定的序对; 方括号可以与圆括号互换; 它们出现在数个句法形式之中以帮助可读性. " (Code "let")
      "与" (Code "lambda") "的不同在于它绑定其变量的值并立即执行其体, 而不是返回一个必须应用于值的闭包. 以下表达式返回"
      (Code "(a b c)") ":"
      (CodeB "(let ([x 'a] [y '(b c)])
  (cons x y))"))
   (P "句法形式" (Code "rec") "允许创建自递归的闭包. " (Code "rec") "的定义有些巧妙:"
      (CodeB "(rec " (I "var") " " (I "exp") ") &rarr;
  (let ([" (I "var") " '()])
    (set! " (I "var") " " (I "exp") "))")
      "由" (Code "let") "所作的" (C 'var) "到" (Code "()") "的绑定围住了表达式" (C 'exp) ", 而" (C 'var) "正被赋以"
      (C 'exp) ". (原来的值" (Code "()") "从不会被引用.) 这意味着, 由于词法作用域, 在" (C 'exp) "之内对" (C 'var)
      "的引用指的是这个" (C 'var) ", 而非这个作用域之外的某个. 因此, 一个新的局部变量" (C 'var) "被创建并初始绑定到"
      (Code "()") ". " (C 'var) "在" (C 'exp) "中的出现指的是这个新的" (C 'var) ". 然后, " (C 'var) "被绑定到" (C 'exp)
      ", 这蕴涵着在" (C 'exp) "之内对" (C 'var) "的引用求值为" (C 'exp) "本身的值. 表达式" (C 'exp) "通常是一个递归的"
      (Code "lambda") "表达式, 所以" (C 'var) "直到由" (Code "lambda")
      "表达式创建的函数被应用之后才实际上被引用. 以下这个递归地定义的函数对作为参数传入的列表中的元素进行计数:"
      (CodeB "(rec count
  (lambda (x)
    (if (null? x)
        0
        (+ (count (cdr x)) 1))))")
      "因为" (Code "rec") ", 在这个函数之内, " (Code "count") "指的是该函数本身.")
   (P "一个体为" (Code "lambda") "的" (Code "rec") "表达式相当经常地被直接应用于参数, 通常是为了实现循环. 句法形式"
      (Code "recur") "使得代码更加可读. " (Code "recur") "以类似于" (Code "let") "的方式由" (Code "rec") "和"
      (Code "lambda") "定义:"
      (CodeB "(recur f ([" (I "var") " " (I "init") "] ...) " (I "exp") " ...) &rarr;
  ((rec f (lambda (" (I "var") " ...) " (I "exp") " ...))
   " (I "init") " ...)")
      "方括号中的序对同时指定了递归函数的参数和它们的初始值. 以下" (Code "recur") "表达式直接确定列表"
      (Code "(a b c d e)") "有5个元素:"
      (CodeB "(recur count ([x '(a b c d e)])
  (if (null? x)
      0
      (+ (count (cdr x)) 1)))"))
   (P "两个类似的句法表达式提供了非严格的" (Em "与") "和" (Em "或")
      "逻辑运算. 它们是非严格的, 因为它们从左到右对其子表达式求值, 并且一找到真值 (" (Code "or") ") 或者假值 ("
      (Code "and") ") 就返回. 两个展开都是递归地表达的:"
      (CodeB "(and " (I "exp") (Sub "1") ") &rarr; " (I "exp") (Sub "1") "
(and " (I "exp") (Sub "1") " " (I "exp") (Sub "2") " ...) &rarr;
  (if " (I "exp") (Sub "1") " (and " (I "exp") (Sub "2") " ...) '())")
      (CodeB "(or " (I "exp") (Sub "1") ") &rarr; " (I "exp") (Sub "1") "
(or " (I "exp") (Sub "1") " " (I "exp") (Sub "2") " ...) &rarr;
  (if " (I "exp") (Sub "1") " 't (or " (I "exp") (Sub "2") " ...))")
      "非严格的" (Code "or") "和" (Code "and")
      "可以用来有条件地避免不必要的计算, 未定义的计算, 或者副作用. 例如, 以下函数返回其参数的倒数, "
      "除非其参数是零, 在这种情况下它返回" (Code "()") ":"
      (CodeB "(lambda (x)
  (and (not (= x 0))
       (/ 1 x)))"))
   (P "句法扩展" (Code "when") "和" (Code "unless") "可以用来代替" (Code "if")
      ", 条件是 (1) 表达式的值并不被使用 (换言之, 当表达式是为了效应而非值被使用时, 例如执行赋值), 并且 (2) 如果谓词为假 ("
      (Code "when") ") 或者为真 (" (Code "unless") "), 那么什么也不做. 换言之, 某个操作只有当某个谓词为真时, "
      "或者只有当它为假时才被执行. 在这样的情况下, " (Code "when") "和" (Code "unless") "比" (Code "if")
      "传达了更多的信息."
      (CodeB "(when " (I "test") " " (I "exp") " ...) &rarr;
  (if " (I "test") " (begin " (I "exp") " ...) '())
(unless " (I "test") " " (I "exp") " ...) &rarr;
  (if " (I "test") " '() (begin " (I "exp") " ...))"))
   (P "另一个句法扩展, " (Code "record") ", 将一集变量绑定到列表的元素 (这个列表, 或者说" (Em "记录")
      ", 必须包含和变量数目一样多的元素; 变量命名了记录的域). 这个句法扩展使用了先前描述的" (Code "apply")
      "函数, 其将函数应用于参数的列表:"
      (CodeB "(record (" (I "var") " ...) " (I "val") " " (I "exp") " ...) &rarr;
  (apply (lambda (" (I "var") " ...) " (I "exp") " ...) " (I "val") ")")
      "以下函数使用" (Code "record") "来帮助反转有三个元素的列表:"
      (CodeB "(lambda (x)
  (record (a b c) x
    (list c b a)))")
      "{译注: 后面各章的虚拟机代码在使用" (Code "record") "时, 却将值放在了变量列表之前, 例如"
      (Code "(record a (body e vars) ...)") ". 我们保留原文的写法, 运行这些代码时需要注意.}")
   (P "另外两个值得关注的句法扩展提供了类似于在许多其他语言中能够找到的case语句的句法. 它们是" (Code "cond") "和"
      (Code "record-case") ". " (Code "cond") "是" (Code "if") "的推广, 允许多个测试和后件. " (Code "cond") "可以用"
      (Code "if") "定义如下:"
      (CodeB "(cond [else " (I "exp") " ...]) &rarr;
  (begin " (I "exp") " ...)
(cond [" (I "test") " " (I "exp") " ...] " (I "clause") " ...) &rarr;
  (if " (I "test") "
      (begin " (I "exp") " ...)
      (cond " (I "clause") " ...))")
      "当根据表达式的类型或者值要采取数个动作之一时, 这个形式特别有用, 就像在以下的函数中那样, 其根据参数的类型返回"
      (Code "symbol") ", " (Code "integer") ", " (Code "list") ", " (Code "string") "或者" (Code "other") "之一:"
      (CodeB "(lambda (x)
  (cond
    [(symbol? x) 'symbol]
    [(integer? x) 'integer]
    [(list? x) 'list]
    [(string? x) 'string]
    [else 'other]))"))
   (P "句法扩展" (Code "record-case") "是" (Code "cond") "和" (Code "record") "的一个特殊用途的组合. 它对于根据作为记录的第一个元素出现的"
      (Q "键") "来解构记录是有用的:"
      (CodeB "(record-case " (I "exp") (Sub "1") "
  [" (I "key") " " (I "vars") " " (I "exp") (Sub "2") " ...]
  &vellip;
  [else " (I "exp") (Sub "3") " ...]) &rarr;
  (let ([r " (I "exp") (Sub "1") "])
    (cond
      [(eq? (car r) '" (I "key") ")
       (record " (I "vars") " (cdr r) " (I "exp") (Sub "2") " ...)]
      &vellip;
      [else " (I "exp") (Sub "3") " ...]))")
      "引入变量" (Code "r") "是为了使得" (C 'exp_1) "只被求值一次. 必须小心防止" (Code "r")
      "捕获任何自由变量, 就像上面对" (Code "begin") "句法扩展的描述中所提到的那样. " (Code "record-case")
      "对于分析表达式是方便的, 就像在以下的函数中那样, 其对由整数, 二元加法, 二元乘法和一元负号构成的简单算术表达式求值:"
      (CodeB "(rec calc
  (lambda (x)
    (if (integer? x)
        x
        (record-case x
          (+ (x y) (+ (calc x) (calc y)))
          (* (x y) (* (calc x) (calc y)))
          (- (x) (- 0 (calc x)))
          (else (error \"invalid expression\"))))))"))
   (P "最后, " (Code "define") "句法形式贯穿本学位论文被用来创建全局变量绑定, 即到处可见的变量绑定. " (Code "define")
      "表达式具有形式" (C '(define var exp)) ", 其中" (C 'var) "是一个变量而" (C 'exp) "是某个Scheme表达式. 这个"
      (Code "define") "表达式的效应是创建" (C 'var) "到" (C 'exp) "的值的一个全局绑定. 因为支持" (Code "define")
      "的确切机制高度依赖于实现, 这里就不给出其展开了, 尽管它几乎总是定义为句法扩展 (也就是说, 它很少是核心句法形式).")
   (P "递归函数常常就通过使用" (Code "define") "而成为全局的. 既然全局值到处可见, 这就是定义递归函数的一种有效方法. 以"
      (Code "rec") "定义的递归函数并不使用全局名字, 所以当不需要或者不想要全局定义时, 就使用" (Code "rec") ".")
   (Sec "2.2" "闭包")
   (P "第一级函数, 或者说" (Em "闭包") ", 在Scheme中服务于各种各样的目的. 显然, 它们就像简单的函数在传统编程语言中那样被使用, "
      "但是它们也被用于, 例如, 实现抽象对象或者指定复杂的控制流. 闭包常常被审慎地与赋值结合起来使用, 以提供具有状态的抽象对象.")
   (P "闭包保持着词法绑定, 所以由以下表达式返回的闭包中的" (Code "x") "是由外围的" (Code "let") "绑定到" (Code "3") "的"
      (Code "x") ", 不论该闭包在何处被使用:"
      (CodeB "(let ([x 3])
  (lambda (y)
    (+ x y)))")
      "使用" (Code "define") "使得这个闭包全局可见, 而" (Code "x") "仍然绑定到" (Code "3") ":"
      (CodeB "(define addx
  (let ([x 3])
    (lambda (y)
      (+ x y))))")
      "如果" (Code "addx") "后来被应用于参数" (Code "4") ", 那么它将返回" (Code "7") ", 不论对" (Code "addx")
      "的调用出现在哪里. 特别地, 在以下表达式中" (Code "x") "的绑定对" (Code "addx") "所返回的值没有影响; 其值仍然是"
      (Code "7") ":"
      (CodeB "(let ([x 17])
  (addx 4))")
      "正是对于词法绑定的保持使得闭包变得有趣.")
   (P "以下" (Code "kons") "的定义展示了使用闭包来实现抽象对象:"
      (CodeB "(define kons
  (lambda (kar kdr)
    (lambda (msg)
      (if (eq? msg 'kar)
          kar
          (if (eq? msg 'kdr)
              kdr
              (error \"invalid message\"))))))")
      "对" (Code "kons") "的调用将两个变量" (Code "kar") "和" (Code "kdr")
      "绑定到一对值, 并产生一个保持着这些绑定的闭包. 每次" (Code "kons")
      "被调用时, 它都会创建一个保持着一集新绑定的新闭包. 这些闭包中的每一个都接受消息" (Code "kar") "和" (Code "kdr")
      ", 返回变量" (Code "kar") "或者变量" (Code "kdr") "的值. 例如, 表达式"
      (CodeB "(let ([p1 (kons 1 2)] [p2 (kons 'a 'b)])
  (list (p1 'kar) (p2 'kdr)))")
      "返回" (Code "(1 b)") ".")
   (P "因为计算的词法绑定 (状态) 存储在闭包之中, 所以闭包可以用来回到某个状态以完成计算. "
      "例如, 这允许从一个给定的计算返回多个值. 以下函数" (Code "split")
      "接受一个列表和一个函数, 并将列表的第一个和第二个元素传递给该函数:"
      (CodeB "(define split
  (lambda (pair return)
    (return (car pair) (cadr pair))))")
      (Code "(split '(a b) (lambda (x y) (cons y x)))") "返回" (Code "(b a)") ". {译注: 准确地说, 结果应为"
      (Code "(b . a)") ".} 另一个例子是函数" (Code "integer-divide") ", 其将两个数的商和余数" (Q "返回") "给它的第三个参数:"
      (CodeB "(define integer-divide
  (lambda (x y return)
    (return (quotient x y) (remainder x y))))")
      (Code "(integer-divide 13 4 cons)") "返回" (Code "(3 . 1)") ".")
   (P "可以传递不止一个返回函数, 例如, 以提供" (Q "成功") "和" (Q "失败") "两种返回. 例如, " (Code "integer-divide")
      "可以将错误消息" (Code "\"divide by zero\"") "返回给一个失败闭包, 使得调用者完全不必进行任何显式的测试:"
      (CodeB "(define integer-divide
  (lambda (x y success failure)
    (if (= y 0)
        (failure \"divide by zero\")
        (success (quotient x y) (remainder x y)))))")
      "调用"
      (CodeB "(integer-divide 13 4 cons (lambda (x) x))")
      "返回" (Code "(3 . 1)") ", 而"
      (CodeB "(integer-divide 13 0 cons (lambda (x) x))")
      "返回" (Code "\"divide by zero\"") ".")
   (P "这种传递显式的返回函数的技术称为" (Em "延续传递风格") " (CPS). 它类似于但不等同于在" (SecRef "2.4")
      "所讨论的延续的使用. 这里的延续是由程序显式地创建的, 而不是用" (Code "call/cc") "从系统获得的.")
   (P "延迟求值, 或者说惰性求值, 使用闭包也是可能的. 闭包的体直到闭包被调用之后才执行. "
      "为了将一个计算推迟到将来的某个时间, 所有要做的就是创建一个没有参数的闭包 (常常称为" (Em "thunk")
      ", 这是一个用来描述Algol 60的按名参数的术语), 并在将来的某个时间应用这个闭包. 这是应用序求值的一个后果; "
      "直到 (除非) 函数被应用, 否则函数的体不能被求值. 例如, 设想核心句法形式的集合不包括" (Code "if")
      ". 转而设想提供了一个三个参数的原始函数" (Code "choose") ", 其根据第一个参数的值返回第二个或者第三个参数. 也就是说, "
      (Code "(choose 't 'a 'b)") "返回" (Code "a") ", 而" (Code "(choose '() 'a 'b)") "返回" (Code "b") ".")
   (P "以" (Code "choose") "将" (Code "if") "定义为句法扩展的一个可能的定义是:"
      (CodeB "(if " (I "test") " " (I "then") " " (I "else") ") &rarr;
  (choose " (I "test") " " (I "then") " " (I "else") ")")
      "然而, 这会导致" (C 'then) "和" (C 'else) "表达式都被求值, 不论" (C 'test) "的值为何. 这通常会是一场灾难 (考虑使用"
      (Code "if") "来检查零除数, 或者检查递归例程的基础情形). 转而, 对" (C 'then) "和" (C 'else)
      "的求值必须推迟到选定其中一个之后:"
      (CodeB "(if " (I "test") " " (I "then") " " (I "else") ") &rarr;
  ((choose " (I "test") " (lambda () " (I "then") ") (lambda () " (I "else") ")))")
      (Code "choose") "在" (C 'then) "和" (C 'else) "的thunk之间选择, 而其结果被应用, 产生正确的行为.")
   (P "顺带一提, 如果真值和假值以不同的方式定义, 那么就不需要原始函数" (Code "choose") "了. 例如, 如果将真定义为"
      (Code "(lambda (x y) x)") "而将假定义为" (Code "(lambda (x y) y)") ", 那么" (Code "if") "就可以简单地是:"
      (CodeB "(if " (I "test") " " (I "then") " " (I "else") ") &rarr;
  ((" (I "test") " (lambda () " (I "then") ") (lambda () " (I "else") ")))")
      "(当然, 如果在Scheme系统中以这种方式定义真和假, 那么诸如" (Code "eq?") "这样的原始函数就需要返回这两个值之一.)")
   (P "将推迟求值的想法加以扩展, 闭包可以用来创建看似无穷的结构. Friedman和Wise在1976年提出"
      (Q "Cons不应该对其参数求值") " " (Cites "Fri76")
      ". 他们提议将对其参数的求值推迟到原始操作需要它们的时候. 使用类似的想法, 可以定义一种通常称为" (Em "流")
      "的特殊对象, 其本质上是尾部被推迟的列表, 即其尾部是一个thunk. 流对象可以实现看似无穷的列表.")
   (P "以下所定义的句法扩展" (Code "stream") "创建一个流对象:"
      (CodeB "(stream " (I "exp") (Sub "1") " " (I "exp") (Sub "2") ") &rarr;
  (cons " (I "exp") (Sub "1") " (lambda () " (I "exp") (Sub "2") "))")
      (Code "stream-ref") "对于某个流" (C 's) "和索引" (C 'n) "返回流的第" (C 'n) "个元素. 它通过应用流的" (Code "cdr")
      "以强迫求值来遍历流:"
      (CodeB "(define stream-ref
  (lambda (s n)
    (if (zero? n)
        (car s)
        (stream-ref ((cdr s)) (- n 1)))))")
      "现在就可以直接地编写一个函数, 以生成绝对值递增且正负交替的整数的流:"
      (CodeB "(define alternate
  (lambda (n)
    (stream n (alternate (- 0 (+ n 1))))))")
      "注意到" (Code "alternate") "是递归的, 却没有显式的基础情形! 隐式的基础情形是" (&= $n $0) ". 现在, "
      (Code "stream-ref") "可以被用来获得一个交错序列的特定元素, 即" (Code "(stream-ref (alternate 1) 10)") "返回"
      (Code "-10") ". {译注: 这段代码与描述不符. 当" $n "为负时, " (Code "(- 0 (+ n 1))") "的绝对值反而变小, 所以"
      (Code "(alternate 1)") "实际上产生的是1, " (&- $2) ", 1, " (&- $2) ", ..., 而" (Code "(stream-ref (alternate 1) 10)")
      "返回" (Code "1") ".} 当然, 我们可以将函数" (Code "alternate") "推广以创建许多其他种类的序列.")
   (P "下面关于赋值的一节展示了闭包与赋值结合起来的更多用法. 特别地, 给出了一个修改过的流对象, 其" (Q "记住")
      "了迄今为止所计算的东西, 从而不需要在每次访问流时都重新计算元素.")
   (Sec "2.3" "赋值")
   (P "对于赋值在传统语言中所服务的目的而言, Scheme中的赋值通常不是必要的. 传统语言中写得好的程序采用赋值来初始化变量, "
      "更新循环中的控制变量, 以及通过共享变量在过程之间通信, 这常常是因为必须从被调用的例程返回不止一个值. "
      "在Scheme中, 初始化发生在函数应用 (或者" (Code "let")
      ") 处, 与绑定 (声明) 发生的时间相同, 循环的控制变量是传递给实现循环的尾递归函数的参数, "
      "而多个值的返回则通过返回一个值的列表或者使用延续传递风格来完成.")
   (P "没有了赋值的这些传统用途, 写得好的Scheme程序很少需要" (Code "set!") ". 然而, " (Code "set!")
      "有足够多有趣的用途, 以至于没有它的话语言就会不那么强大. 本节呈现了其中的几个用途.")
   (SSec "2.3.1" "以赋值维护状态")
   (P (SecRef "2.2") "的抽象" (Code "kons") "对象支持" (Code "kar") "和" (Code "kdr") "操作, 但是不支持相应的"
      (Code "set-kar!") " (对应于" (Code "set-car!") ") 和" (Code "set-kdr!") " (对应于" (Code "set-cdr!")
      ") 操作. 支持这些额外的操作会要求修改实现该抽象对象的闭包之中的状态. 以下版本的" (Code "kons") "使用"
      (Code "set!") "来维护这一局部状态:"
      (CodeB "(define kons
  (lambda (kar kdr)
    (lambda (msg)
      (cond
        [(eq? msg 'kar) kar]
        [(eq? msg 'set-kar!)
         (lambda (x) (set! kar x))]
        [(eq? msg 'kdr) kdr]
        [(eq? msg 'set-kdr!)
         (lambda (x) (set! kdr x))]
        [else (error \"invalid message\")]))))")
      "因为消息" (Code "set-kar!") "和" (Code "set-kdr!") "需要一个参数 (新的值), 它们返回一个实际上执行赋值的闭包. 这个新的"
      (Code "kons") "对象足够强大, 给定以下定义就能够实现Scheme的序对:"
      (CodeB "(define cons kons)
(define car
  (lambda (x)
    (x 'kar)))
(define set-car!
  (lambda (x y)
    ((x 'set-kar!) y)))
(define cdr
  (lambda (x)
    (x 'kdr)))
(define set-cdr!
  (lambda (x y)
    ((x 'set-kdr!) y)))")
      "(与上面所建议的对真和假的重定义一样, 重定义" (Code "cons")
      "及与之相关的函数会使得Scheme系统中的许多改变成为必要, 包括修改读取器以在看到列表输入时创建这些结构.)")
   (P "局部的状态改变可以是隐式的, 而不必像" (Code "set-kar!") "和" (Code "set-kdr!") "操作那样是显式的. 以下的"
      (Code "stack") "对象通过维护一个局部的栈 (列表) 来支持" (Code "push") ", " (Code "pop") "和" (Code "empty?") "操作. "
      (C '("push" x)) "将新元素" (C 'x) "添加到栈的顶部, " (Code "(pop)") "返回栈顶元素并将其从栈中移除, 而"
      (Code "(empty?)") "返回真当且仅当栈为空."
      (CodeB "(define stack
  (lambda ()
    (let ([s '()])
      (lambda (msg)
        (record-case msg
          [(empty?) (null? s)]
          [(push x) (set! s (cons x s))]
          [(pop) (let ([x (car s)]) (set! s (cdr s)) x)]
          [else (error \"invalid message\")])))))")
      "{译注: 原文的" (Code "pop") "子句写作" (Code "(set! x (cdr s))")
      ", 应为笔误. 另外, 这里子句的形式与先前所定义的" (Code "record-case") "不同, 按照先前的定义应该写成"
      (Code "[empty? () (null? s)]") "等.}")
   (P "没有创建和修改状态的能力, 就不可能准确地对诸如" (Code "kons") "和" (Code "stack")
      "这样的对象建模. 闭包允许创建具有对象局部状态的对象, 而赋值允许这个状态被改变. "
      "许多问题并不需要这种能力, 但是存在着足够多的需要状态的有趣问题, 以至于在语言中略去赋值会显著地减弱其表达力. "
      "接下来描述的惰性流为使得流高效这一问题提供了解决方案, 如果不是因为有赋值, 它就会需要某种其他的语言支持 (诸如惰性求值).")
   (SSec "2.3.2" "惰性流")
   (P (SecRef "2.2") "所引入的流具有这样的性质, 即每次遍历流时, 流中的值都会被重新计算. 不必说, 这可能是极其低效的. "
      (Em "惰性流") "并不重新计算这些值, 而是将它们保存起来以备将来使用. 它在遍历流的时候用" (Code "set-cdr!")
      "修改流的列表结构, 从而保存这些值. 这些修改实际上由" (Code "stream-ref") "执行, 所以" (Code "stream") "与之前相同:"
      (CodeB "(stream " (I "exp") (Sub "1") " " (I "exp") (Sub "2") ") &rarr;
  (cons " (I "exp") (Sub "1") " (lambda () " (I "exp") (Sub "2") "))")
      "新的" (Code "stream-ref") "检查" (Code "cdr")
      "是否仍然是闭包, 即流的这一部分是否还没有被遍历. 如果是这样的话, 它就计算" (Code "cdr") "的新值, 并在继续之前将"
      (Code "cdr") "改变为这个值:"
      (CodeB "(define stream-ref
  (lambda (s n)
    (if (zero? n)
        (car s)
        (if (pair? (cdr s))
            (stream-ref (cdr s) (- n 1))
            (let ([v ((cdr s))])
              (set-cdr! s v)
              (stream-ref (cdr s) (- n 1)))))))"))
   (P "迄今为止所给出的例子使用赋值来维护单个函数局部的状态. 赋值对于维护一集闭包或者抽象对象局部的状态, "
      "或者允许协作的任务 (协程) 之间的通信也是有用的. 赋值常常可以避免, 而所得到的没有赋值的代码可能更加清晰, 但是有时恰恰相反.")
   (Sec "2.4" "延续")
   (P (SecRef "2.2") "的延续传递风格 (CPS) 的例子展示了将闭包用作延续以改变Scheme程序的控制流. "
      "在CPS中, 程序员必须显式地创建延续闭包, 并且显式地调用一个以返回结果 (在前面的例子中, 如果不调用某个"
      (Q "返回") "闭包而只是简单地返回, 是没有意义的). 虽然CPS是一种有着许多用途的强大的编程工具, "
      "但是Scheme提供了另一种选择, 其要求更少的显式编程, 并且有时比CPS更为合适. 使用句法形式" (Code "call/cc")
      ", 程序可以获得它自己的延续. 这个延续是一个Scheme闭包, 可以在任何时候被调用以从" (Code "call/cc")
      "这一点处继续计算. 它可以在计算返回之前或者之后被调用; 它也可以被调用不止一次.")
   (P "最简单的用途之一是允许非局部退出, 就像在以下" (Code "reciprocals")
      "的定义中那样, 其接受一个数的列表, 返回由它们的倒数构成的列表. 如果它发现其中一个数是零, 那么就会立即返回一个错误消息:"
      (CodeB "(define reciprocals
  (lambda (lst)
    (call/cc
      (lambda (exit)
        (recur loop ([lst lst])
          (if (null? lst)
              '()
              (if (= (car lst) 0)
                  (exit \"divide by zero\")
                  (cons (/ 1 (car lst))
                        (loop (cdr lst))))))))))")
      "有了这个定义, " (Code "(reciprocals '(1 2 3 4))") "返回" (Code "(1 1/2 1/3 1/4)") ", 而"
      (Code "(reciprocals '(0 1 2 3))") "返回" (Code "\"divide by zero\"") ".")
   (P (Code "reciprocals") "函数展示了使用" (Em "向外的") "延续, 以在一个表达式完成之前将控制" (Q "向外")
      "返回到该表达式. 换言之, 使用了" (Code "call/cc") "表达式的代码仍然是活跃的, 并在等待着答案. 延续也可以将控制"
      (Q "向内") "返回; " (Em "向内的") "延续将控制返回到一个已经完成的表达式; 计算从" (Code "call/cc")
      "表达式处重新开始. 一般说来, 同一个延续可以被调用任意次, 以向外或者向内返回控制.")
   (P "向内的延续能够轻易地产生无限循环:"
      (CodeB "(let ([comeback (call/cc (lambda (c) c))])
  (comeback comeback))")
      "这个" (Code "call/cc") "表达式创建了一个延续, 并将其传递给由" (Code "(lambda (c) c)")
      "创建的闭包. 该闭包只是返回这个延续, 于是它成为了" (Code "comeback") "的值. 将这个延续应用于它自身会把控制返回到"
      (Code "call/cc") ", 而该延续 (又一次) 作为其值. 这导致" (Code "comeback")
      " (又一次) 被绑定到该延续, 而整个过程永远地重复下去.")
   (P "如果将代码略作改变, 使得传递给该延续的是一个不同的值, 比如说" (Code "3") ":"
      (CodeB "(let ([comeback (call/cc (lambda (c) c))])
  (comeback 3))")
      "那么" (Code "comeback") "在第二次经过时会被绑定到" (Code "3") ", 而程序会以类似于" (Q "试图应用非闭包3")
      "这样的错误消息中止.")
   (P "合乎逻辑的下一步是将" (Code "3") "替换为一个闭包, 诸如恒等闭包" (Code "(lambda (x) x)") ":"
      (CodeB "(let ([comeback (call/cc (lambda (c) c))])
  (comeback (lambda (x) x)))")
      "现在, " (Code "comeback") "第二次会被绑定到恒等闭包. 这个闭包会被应用于恒等闭包, 它并不将控制返回到"
      (Code "call/cc") ", 而是简单地返回其参数. 所以, 上面的表达式的确会终止, 并返回恒等闭包.")
   (P "顺带一提, 这个表达式可以简化为"
      (CodeB "((call/cc (lambda (c) c)) (lambda (x) x))")
      "并应用于某种值:"
      (CodeB "(((call/cc (lambda (c) c)) (lambda (x) x)) 'HEY!)")
      "大多数人猜测这会返回" (Code "HEY!") ", 即便他们弄不明白为什么. 这或许是同等大小的Scheme程序中最令人困惑的!")
   (P "除了为头脑提供有趣的谜题之外, 向内的延续也有实际的用途. 一个例子是协程的创建和使用 " (Cites "Hay86")
      ". 协程类似于函数, 在两个重要的方面有所不同. 首先, 它们通常不返回值; 相反, 它们只是停止执行. "
      "其次, 它们可以从停下的地方重新开始. 通常, 两个或更多的协程会彼此协作, 每个执行一段时间, 然后停止并重新开始下一个.")
   (P "以下是一个简单的协程句法扩展:"
      (CodeB "(coroutine " (I "var") " " (I "exp") ") &rarr;
  (define " (I "var") "
    (let ([resume
           (lambda (next)
             (call/cc
               (lambda (c)
                 (set! " (I "var") " (lambda () (c)))
                 (next))))])
      (lambda () " (I "exp") ")))")
      "具有形式" (C '(coroutine var exp)) "的表达式引起一个新的协程被创建, 并绑定到变量" (C 'var) ". 在每个协程的体"
      (C 'exp) "之中, 变量" (Code "resume") "被绑定到一个不同的" (Code "resume")
      "函数. 每当协程希望将控制传递给另一个协程时, 它就调用它自己的" (Code "resume") "函数. " (Code "resume")
      "函数将当前延续 (包装在一个thunk之中, 因为它不接受参数) 保存为" (C 'var) "的新值. 所以, " (C 'var)
      "初始绑定到开始该协程的函数, 而此后则绑定到继续该协程的执行的函数.")
   (Sec "2.5" "一个元循环解释器")
   (P "本节呈现了Scheme的一个元循环解释器. Scheme的元循环解释器是为Scheme编写的, 以Scheme写成的解释器. "
      "运行解释器的Scheme系统可以认为处于相对于由解释器实现的Scheme系统的" (Em "元") "层次. "
      "在元循环解释器之中运行另一个解释器也是可能的. 原来的元层次就会变成元元层次. "
      "从理论上说, 这个过程可以无限地进行下去, 提供一个解释器的无穷塔 " (Cites "Smi82") ".")
   (P "在这里呈现这个解释器的目的有两方面. 首先, 它有助于描述Scheme, 为该语言提供了一种操作语义. "
      "其次, 它充当了一个基础, " (SecRef "3") ", " (SecRef "4") "和" (SecRef "5")
      "的实现模型的代码可以由此生长出来, 并且可以与之比较.")
   (P "虽然它的确充当了更好地理解该语言的工具, 但是元循环解释器并没有为该语言提供一个具体的语义 " (Cites "Rey72")
      ", 也没有提供一个可行的实现基础, 除非你已经有了一个Scheme系统. 因为它依赖于底层的Scheme系统 (处于元层次) "
      "来支持闭包和延续, 以及正确处理尾调用, 所以它没有直接展示任何实现这些特性的技术.")
   (P "词法变量绑定被记录在一个" (Em "环境")
      "结构之中. 环境是列表的序对的列表, 每个序对中的两个列表是一个变量的列表和一个相应的值的列表. "
      "在求值任何表达式的过程中, 序对的列表对应于围绕着该表达式的" (Code "lambda")
      "表达式的嵌套; 第一个列表的序对包含了最近的外围" (Code "lambda") "的绑定, 第二个包含了下一个外围" (Code "lambda")
      "的绑定, 以此类推. 因为其结构, 这种环境的表示常常被称为" (Em "肋骨笼") " (rib cage), 而变量的列表和值的列表则被称为"
      (Em "变量肋骨") "和" (Em "值肋骨") ". 这种结构也在" (SecRef "3") "中使用, 并在那里得到更加完整的描述.")
   (P "被解释的代码中的闭包由解释器中的闭包实现. 词法环境和体存在于被解释的闭包之中, "
      "因为它们在由解释器创建的闭包中是词法可见的. 延续也由解释器中的延续实现.")
   (P "以下是代码. 首先, " (Code "meta") "接受输入表达式, 并将其连同一个空的环境传递给" (Code "exec") ":"
      (CodeB "(define meta
  (lambda (exp)
    (exec exp '())))"))
   (P (Code "exec") "以表达式" (Code "exp") "和环境" (Code "env") "为输入, 并执行求值. 代码之中的" (Code "cond") "和"
      (Code "record-case") "句法形式分析表达式. 三个" (Code "cond")
      "子句对应于变量, 列表结构的形式, 以及其他对象. 除了最后一个 (" (Code "else") ") 子句之外, 每个"
      (Code "record-case") "子句都是针对一个特定的核心句法形式的; " (Code "else") "子句则是针对应用的."
      (CodeB "(define exec
  (lambda (exp env)
    (cond
      [(symbol? exp) (car (lookup exp env))]
      [(pair? exp)
       (record-case exp
         [quote (obj) obj]
         [lambda (vars body)
          (lambda (vals)
            (exec body (extend env vars vals)))]
         [if (test then else)
          (if (exec test env)
              (exec then env)
              (exec else env))]
         [set! (var val)
          (set-car! (lookup var env) (exec val env))]
         [call/cc (exp)
          (call/cc
            (lambda (k)
              ((exec exp env)
               (list (lambda (args) (k (car args)))))))]
         [call/cc (exp) (call/cc (exec exp env))]
         [else
          ((exec (car exp) env)
           (map (lambda (x) (exec x env)) (cdr exp)))])]
      [else exp])))")
      "{译注: 原文如此, 有两个" (Code "call/cc") "子句. 第二个子句永远不会被选中, 看起来是写作过程中遗留下来的. "
      "既然被解释的闭包以参数的列表为参数, 那么第一个子句才是正确的.}")
   (P "当表达式是变量时, 解释器通过调用函数" (Code "lookup") "返回该变量在当前环境中的值. 因为" (Code "lookup")
      "既用于变量引用, 也用于变量赋值, 所以它返回以该值为第一个元素的列表, 从而可以用" (Code "set-car!")
      "来改变它. 函数" (Code "lookup") "遍历环境结构以找到变量, 返回相应的列表尾部:"
      (CodeB "(define lookup
  (lambda (var e)
    (recur nxtrib ([e e])
      (recur nxtelt ([vars (caar e)] [vals (cdar e)])
        (cond
          [(null? vars) (nxtrib (cdr e))]
          [(eq? (car vars) var) vals]
          [else (nxtelt (cdr vars) (cdr vals))])))))"))
   (P "当表达式具有形式" (C '(quote obj)) ", 或者就是" (C 'obj) " (其中" (C 'obj) "不是符号或者序对) 时, 解释器简单地返回"
      (C 'obj) ".")
   (P "当表达式具有形式" (C '(lambda vars body))
      "时, 解释器在绑定到体, 变量和环境的变量的作用域之中创建一个闭包. 之后, 当这个闭包被应用时, "
      "它以这些变量和传递给它的值来扩展环境, 然后使用这个新的环境递归地对体求值. 函数" (Code "extend")
      "通过由变量肋骨和值肋骨创建一个序对, 并将这个序对添加到旧的环境来构造新的环境:"
      (CodeB "(define extend
  (lambda (env vars vals)
    (cons (cons vars vals) env)))"))
   (P "对于" (Code "if") "表达式" (C '(if test then else)) ", 解释器根据递归地对" (C 'test) "求值的结果, 递归地对"
      (C 'then) "或者" (C 'else) "求值. {译注: 原文此处写作" (Q "either " (I "test") " or " (I "else")) ", 应为笔误.}")
   (P (Code "set!") "表达式" (C '(set! var val)) "修改环境结构, 将" (C 'var) "的绑定改变为递归地对" (C 'val) "求值的结果.")
   (P "对于具有形式" (C '(call/cc exp)) "的" (Code "call/cc") "表达式, 解释器递归地对" (C 'exp) "求值, 并调用"
      (Code "call/cc") "将所得到的闭包 (它必须是闭包) 应用于当前延续.")
   (P "最后, 对于具有形式" (C '(fcn arg_1 ... arg_n)) "的应用, 解释器将对" (C 'fcn)
      "求值的结果 (必须是闭包) 应用于由对" (Code (I "arg") (Sub "1") " ... " (I "arg") (Sub "n"))
      "求值的结果构成的列表. 如上所述, 这导致对闭包的体的求值.")))
