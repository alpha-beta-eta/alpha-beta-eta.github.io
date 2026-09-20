#lang racket
(provide ai.html)
(require SMathML)
(define ai.html
  (TnTmPrelude
   #:title "使用抽象了的解释器来理解抽象解释"
   #:css "styles.css"
   (H1. "使用抽象了的解释器来理解抽象解释")
   (H2. "引论")
   (P "抽象解释的目标是让使用者能够用一个值的集合来做程序分析, "
      "而这个集合是对另一个值的集合的抽象. "
      "我们从现实生活的经验中举一个抽象解释的例子. "
      "假设我们想从Nice前往Paris. 我们不确定这趟旅程要花多长时间. "
      "当然, 有一个非常简单的办法可以知道: "
      "在出发前看一下时间, 到达时再看一次, "
      "然后根据这两个数算出用了多长时间. 这样做是可行的, "
      "但我们大概是想在不真正走这一趟的情况下就知道要多久. "
      "我们需要的是对从Nice到Paris这条路的一个抽象刻画. "
      "这样的东西确实存在, 它们叫作公路地图. "
      "所以, 如果我们看了这样一张地图, "
      "并利用它的比例尺, 就能算出距离; "
      "再估计一下我们的平均速度, 很可能不用真正走这一趟, "
      "就能为我们的问题得出一个合理的答案.")
   (P "我们可以把真正走这一趟看作真实计算, "
      "而把对公路地图的分析看作抽象计算. "
      "我们在抽象计算中学到的东西, "
      "在进行真实计算时可以成为我们知识的一部分."
      "例如, 大致知道这趟旅程要花多长时间, "
      "能帮助我们规划在去Paris的途中应该在哪里停下来吃饭.")
   (P "抽象解释最广为人知的应用例子大概就是严格性分析了. "
      "在这里, 函数式程序员预先分析他们的程序, "
      "使得过程的某些参数可以不作为按需 (或按名) 参数, "
      "而作为按值参数来对待. 然而, "
      "函数式编程要求, 即使参数是按值的, "
      "任何会终止的程序也不能变得不终止. "
      "Scheme (或ML) 中有一些函数式程序不会终止, "
      "而等价的按需函数式程序却会终止. "
      "因此显然, 在按需函数式编程中, "
      "并非所有过程都能按值接受它们的变量. "
      "尽管如此, 一个分析能发现的这类参数越多, "
      "得到的程序就会越高效. 所以, "
      "严格性分析在找出哪些变量可以改为按值这件事上做得相当不错.")
   (P "此外, 部分求值是抽象解释的一个经典例子. "
      "部分求值器生成通用函数的特化版本. "
      "有一种方式可以帮助理解它. "
      "设想有人在我们的程序里随意放置了一些常量. "
      "那么我们可能会问: "
      (Q "既然我们知道这里会是一个常量, "
         "我们能怎样改进这个程序呢?")
      " 实际情况并不完全如此, 但很接近. "
      "变量出现在常量的位置上, "
      "而真正的常量要到能被利用的时候才出现. "
      "一旦我们知道了这些常量的值, "
      "就可以生成特化的程序. "
      "例如, 假设我们在做" (Code "member")
      ", 并且我们知道在编译程序之前就会知道列表的长度. "
      "那么, 我们就可以生成"
      (Code "(or (eq? x (car l)) (eq? x (cadr l)) ...)")
      ", 从而避免显式地建立一个循环, "
      "也不用在每次迭代时检测是否到达列表末尾. "
      "正是这类信息让部分求值能够提高代码的质量. "
      "要记住, 我们分析程序时并不知道这个长度, 但我们"
      (Q "知道我们会及时知道它, 从而好好地利用它") ".")
   (P "这些都是抽象解释的用途. "
      "还有其他用途, 但大多与分析程序有关, "
      "目的是收集可供编译器, 解释器或用户使用的信息. "
      "这种工作在计算机科学中已经开展了一段时间, "
      "所以并没有什么特别新的东西, "
      "只是这种分析在大多数时候都是针对一阶语言的. "
      "使用高阶语言, 也就是允许表达式的值为函数的语言, "
      "会让它成为一个有趣得多的问题.")
   (P "为了既理解抽象解释是什么, 又理解它是如何实现的, "
      "有几个概念必须掌握. 具体来说, 就是" (Q "潜在递归")
      "的过程这一概念, 以及domain, "
      "最小上界和最小不动点这些概念. "
      "还有一些概念是默认读者已经知道的, "
      "但其中大多数是计算机科学一般学习中常见的内容, "
      "比如栈和缓存, 以及集合上的运算.")
   (H2. "潜在递归过程")
   (P "正如引言中所说, 我们必须刻画潜在递归的过程这一概念. "
      "下面是两个非负整数之和的一个潜在递归的定义."
      (CodeB "(define potentially-recursive-sum
  (lambda (sum)
    (lambda (n m)
      (cond
        [(zero? n) m]
        [else (+ 1 (sum (- n 1) m))]))))"))
   (P "这显然不是" (Code "sum")
      "的定义. 这有点微妙, "
      "不过下面这个表达式的值是什么?"
      (CodeB "((potentially-recursive-sum *) 3 8)")
      "它是" 17 ". 这当然不是" $3 "和"
      $8 " (用递归求出) 的和. "
      "考虑另一种可能. 下面这个表达式的值是什么?"
      (CodeB "((potentially-recursive-sum (lambda (x y) y)) 3 8)")
      "它是" $9 ". 要让这个程序得出预期的值" 11
      ", 一种方式是对于以下表达式求值."
      (CodeB "((potentially-recursive-sum sum) 3 8)"))
   (P "但是, 我们还没有" (Code "sum")
      ". 因此, 我们改为编写一个程序" (Code "fix")
      ", 它以" (Code "potentially-recursive-sum")
      "为参数, 并把它变成" (Code "sum") ". 程序如下."
      (CodeB "(define fix
  (lambda (potentially-recursive-sum)
    (letrec
      ([sum
         (potentially-recursive-sum
           (lambda (n m)
             (sum n m)))])
      sum)))")
      "当然, 我们可以选用更通用的名字."
      (CodeB "(define fix
  (lambda (potentially-recursive-function)
    (letrec
      ([function
         (potentially-recursive-function
           (lambda (n m)
             (function n m)))])
      function)))")
      "或者让它适用于任意数目参数的过程."
      (CodeB "(define fix
  (lambda (potentially-recursive-function)
    (letrec
      ([function
         (potentially-recursive-function
           (lambda args
             (apply function args)))])
      function)))")
      "现在, 使用一个像上面任何一个这样的" (Code "fix")
      "算子, 就能让我们把一个潜在递归的程序变成递归的. 因此,"
      (CodeB "> (let ([sum (fix potentially-recursive-sum)])
    (sum 3 8))")
      "的确求值为了" 11 ".")
   (H2. "潜在递归eval")
   (P "我们将以一种需要用这个" (Code "fix")
      "才能使其递归的风格来编写我们的解释器. "
      "实际上, 我们已经可以开始设想它的样子了: "
      "它接受它自己的求值器, 并且它当然不是递归的."
      (CodeB "(define potentially-recursive-eval
  (lambda (eval)
    (lambda (exp env)
      (match exp
        [,int (guard (integer? int)) (... int)]
        [,bool (guard (boolean? bool)) (... bool)]
        [,var (guard (symbol? var)) (apply-env env var)]
        [(zero? ,e1) ...]
        [(+ ,e1 ,e2) ...]
        [(- ,e1 ,e2) ...]
        [(* ,e1 ,e2) ...]
        [(if ,test-exp ,then-exp ,else-exp) ...]
        [(lambda ,formals ,body) (... `(closure ,formals ,body ,env))]
        [(,rator ,rands ...)
         (... (eval rator env)
              (map (lambda (x) (eval x env)) `(,rands ...)))]))))")
      
      )
   ))