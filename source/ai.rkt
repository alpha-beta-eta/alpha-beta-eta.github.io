#lang racket
(provide ai.html)
(require SMathML)
(define (Row . x*) (apply Tr (map Td x*)))
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define ai.html
  (TnTmPrelude
   #:title "使用抽象了的解释器来理解抽象解释"
   #:css "styles.css"
   (H1. "使用抽象了的解释器来理解抽象解释")
   (P "Daniel P. Friedman和Anurag Mendhekar (Indiana University计算机科学系). "
      "原文标题为" (Q "Using an Abstracted Interpreter to Understand Abstract Interpretation")
      ".")
   (H2 "翻译术语对照")
   (CTable
    (Row "英文" "中文")
    (Row "abstract interpretation" "抽象解释")
    (Row "strictness analysis" "严格性分析")
    (Row "partial evaluation" "部分求值")
    (Row "call by need / by name / by value" "按需 / 按名 / 按值")
    (Row "potentially recursive" "潜在递归")
    (Row "stepper" "单步执行器")
    (Row "least upper bound" "最小上界")
    (Row "least fixed point" "最小不动点")
    (Row "closure cache" "闭包缓存")
    (Row "higher-order value (hov)" "高阶值")
    (Row "applicative-order Y combinator" "应用序Y组合子"))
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
      "在进行真实计算时可以成为我们知识的一部分. "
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
   (P "正如引言中所说, 我们必须刻画" (Em "潜在递归") "的过程这一概念. "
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
      "它接受它自己的求值器, 并且它当然" (Em "不") "是递归的."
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
              (map (lambda (x) (eval x env)) `(,rands ...)))]))))"))
   (P "我们略去了这个解释器中的一部分代码, "
      "因为它实际上是许多个解释器. "
      "我们用什么来填充这些省略号, "
      "将决定这个按值调用解释器的性质. "
      "不过要记住, 除非我们把它交给" (Code "fix")
      ", 否则它并不是一个递归解释器, "
      "而这样做的结果才是一个递归解释器.")
   (P "当然, 我们还需要一个应用过程的过程, 所以我们创建"
      (Code "apply-procedure") "的一个类似的柯里化版本, 它同样"
      (Em "不") "是递归的. 它只是必须得到正确的" (Code "eval") "."
      (CodeB "(define potentially-apply-procedure
  (lambda (eval)
    (lambda (proc args)
      (match proc
        [(closure ,formals ,body ,env)
         (eval body (extend-env formals args env))]
        [,else (error 'potentially-apply-procedure
                 \"Cannot apply closure: ~s\" proc)]))))"))
   (P "如何使用这个潜在递归的解释器取决于我们. "
      "此外, 理论告诉我们, " (Code "fix")
      "有很多个, 而不仅仅是上面那一个. 事实上, " (Code "fix")
      "可以非常不寻常; 而如果语言满足某些非常合理的数学性质, "
      "就可以使用非标准的" (Code "fix") ". "
      "在存在domain以及值为domain元素的原语的情况下使用非标准的"
      (Code "fix") ", 就会给我们一个抽象解释器. "
      "不过, 在讲到那种" (Code "fix") "之前, 我们先来看简单"
      (Code "fix") "的一个变体. 下面是一个可以用来构建"
      (Em "单步执行器") "的" (Code "fix") "."
      (CodeB "(define fix
  (lambda (potentially-recursive-eval)
    (letrec
      ([eval
         (potentially-recursive-eval
           (lambda (exp env)
             (stepper exp (lambda () (eval exp env)))))])
      eval)))")
      "以及最基本的单步执行器:"
      (CodeB "(define stepper
  (lambda (exp continue)
    (case (prompt-and-read exp)
      [(n) (let ([x (continue)])
             (display x)
             (newline)
             x)]
      [(q) (abort exp)]
      [else (error 'stepper \"Invalid command: ~s\" exp)])))")
      "这个单步执行器不是递归的. 每次调用" (Code "eval")
      "时, 都会调用" (Code "stepper")
      ". 它打印表达式, 并提示用户输入" $n "或者" $q ". "
      $n "表示用户想看下一个表达式, 以此类推. "
      $q "用于退出.")
   (H2. "抽象domain")
   (P "我们有两个目标: 描述domain, 以及刻画非标准的" (Code "fix")
      ". 让我们集中考虑两个domain. 第一个domain" $D_i
      "是整数以及所有可以在整数上定义的函数. 第二个domain"
      $D_s "与之类似, 但把基本值限制为整数的一个子集: "
      $-1 ", " $0 "和" $1 ". 如果" $D_i
      "中的一个数是正的 (负的或" $0 "), 那么它在" $D_s
      "中就是" $1 " (" $-1 "或" $0 "). "
      "让我们用这两个domain来考虑几个简单的表达式.")
   (Ul
    (Li (Code "(+ 5 3)") "在" $D_i "中是" 8 ", 在" $D_s
        "中是" $1 ". 它是" $1 "是因为" 5 "映射到" $1 ", " 3
        "映射到" $1 ". 然后把它们加起来得到的数" 8 "也映射到" $1 ".")
    (Li (Code "(* 5 3)") "在" $D_i "中是" 15 ", 在" $D_s
        "中是" $1 ", 因为两个正数相乘得到正数.")
    (Li (Code "(* -5 -3)") "在" $D_i "中是" 15 ", 在" $D_s
        "中是" $1 ", 因为两个负数相乘得到正数. "
        "{译注: 原文此处写作" (Q "得到负数") ", 应为笔误.}")
    (Li (Code "(* -5 3)") "在" $D_i "中是" -15 ", 在" $D_s
        "中是" $-1 ", 因为符号不同 (这就是" $D_s "中" $s
        "的由来) 的数相乘得到负数. {译注: " $s "即sign (符号).}"))
   (P "到了这里, 要是能说一句" (Q "等等")
      "就方便了. 可惜情况并非如此. 考虑")
   (Ul
    (Li (Code "(+ -5 3)") "在" $D_i "中是" $-2 ", 在" $D_s
        "中是..."))
   (P "有两种方式来推理这件事. " $-5 "映射到" $-1 ", " 3
      "映射到" $1 ". 因此, " (Code "(+ -1 1)")
      "一定是" $0 ". 不, 当然不是. "
      "不过, 我们多少有点希望它可能是" $-1
      ". 但是, 一个类似的例子")
   (Ul
    (Li (Code "(+ -3 5)") "在" $D_i "中是" 2 ", 在" $D_s
        "中是..."))
   (P "一旦我们丢掉了一个数的大小, 就无法再恢复它. 所以, "
      (Code "(+ -5 3)") "和" (Code "(+ -3 5)")
      "必须映射到我们domain中的同一个点, 并且它不能是"
      $-1 ", " $0 "或" $1 ".")
   (P "我们必须加入某个东西来表示"
      (Q "我们拥有的信息太多, 无法确定答案. 它是有歧义的.")
      " 数学家选择了用" (Em "top")
      "这个词来表示这种情况. 现在, " $D_s
      "中不再只有三个元素, 我们不得不加入一个新的值. "
      "此外, 我们必须决定, 当它与零比较, "
      "或与我们这个四元素domain中任何其他元素相加, 相减, 相乘时, "
      "我们希望它意味着什么. 事实上, 我们的domain中还有一个元素, "
      "是为了完备性而放进去的. 它叫作" (Em "bottom")
      ". 它代表top的反面. top是信息太多, "
      "而bottom是信息太少, 都无法确定答案. "
      "实际上, bottom是关于一个domain的信息的完全缺失.")
   (H3. "实现符号domain的原语")
   (P "根据上面的讨论, 我们可以导出下面这些过程. "
      "我们这样编写它们, 使得它们的参数和值都取自由bottom, "
      $-1 ", " $0 ", " $1 "和top组成的集合."
      (CodeB "(define Ds-zero?
  (lambda (x)
    (match x
      [bottom 'bottom]
      [,x (guard (integer? x)) (zero? x)]
      [,else 'top])))

(define Ds-plus
  (lambda (x y)
    (match `(,x ,y)
      [(bottom ,y) 'bottom]
      [(,x bottom) 'bottom]
      [(,x ,y) (guard (integer? x) (integer? y))
       (cond
         [(or (zero? x) (zero? y)) (+ x y)]
         [(= x y) x]
         [else 'top])]
      [,else 'top])))

(define Ds-minus
  (lambda (x y)
    (match `(,x ,y)
      [(bottom ,y) 'bottom]
      [(,y bottom) 'bottom]
      [(,any ,y) (guard (integer? y)) (Ds-plus any (- y))]
      [,else 'top])))

(define Ds-times
  (lambda (x y)
    (match `(,x ,y)
      [(bottom ,y) 'bottom]
      [(,x bottom) 'bottom]
      [(,x ,y) (guard (integer? x) (integer? y)) (* x y)]
      [,else 'top])))"))
   (H2. "字面量")
   (P "现在是时候考虑我们的潜在递归解释器中的前六个省略号了. "
      "我们希望对两个domain使用完全相同的程序, "
      "只是期待得到不同的结果. 对于像" (Code "(+ -3 5)")
      "这样的表达式, 我们应该怎么办? 在" $D_i "中, "
      $-3 "和" 5 "保持原样, 但在" $D_s
      "中, 我们期待它们分别求值为" $-1 "和" $1
      ". 对于true和false我们又该怎么办? "
      "这些都通过给我们的解释器加入domain特定的参数来处理.")
   (P "因此, " (Code "potentially-recursive-eval-maker") "的定义变为"
      (CodeB "(define potentially-recursive-eval-maker
  (lambda (D-int D-bool D-zero? D-plus D-minus D-times)
    (lambda (eval)
      (lambda (exp env)
        (match exp
          [,int (guard (integer? int)) (D-int int)]
          [,bool (guard (boolean? bool)) (D-bool bool)]
          [,var (guard (symbol? var)) (apply-env env var)]
          [(zero? ,e1) (D-zero? (eval e1 env))]
          [(+ ,e1 ,e2) (D-plus (eval e1 env) (eval e2 env))]
          [(- ,e1 ,e2) (D-minus (eval e1 env) (eval e2 env))]
          [(* ,e1 ,e2) (D-times (eval e1 env) (eval e2 env))]
          [(if ,test-exp ,then-exp ,else-exp) ...]
          [(lambda ,formals ,body) (... `(closure ,formals ,body ,env))]
          [(,rator ,rands ...)
           (... (eval rator env)
                (map (lambda (x) (eval x env)) `(,rands ...)))])))))")
      "而在使用" $D_i "中的值时, " (Code "D-int") ", " (Code "D-bool")
      ", " (Code "D-zero?") ", " (Code "D-plus") ", " (Code "D-minus")
      "和" (Code "D-times") "分别是恒等函数, 恒等函数, "
      (Code "zero?") ", " (Code "+") ", " (Code "-") "和" (Code "*")
      ". 在" $D_s "中, 它们分别是" (Code "Ds-int") ", "
      (Code "Ds-bool") " (定义见下), 以及我们已经定义过的"
      (Code "Ds-zero?") ", " (Code "Ds-plus") ", " (Code "Ds-minus")
      "和" (Code "Ds-times") "."
      (CodeB "(define Ds-int
  (lambda (x)
    (cond
      [(positive? x) 1]
      [(negative? x) -1]
      [else 0])))")
      "以及"
      (CodeB "(define Ds-bool
  (lambda (x)
    'bottom))")
      "对于" $D_s "而言, true或false不能提供任何信息, 所以它是bottom.")
   (H3. "完成整数domain解释器")
   (P "到了这里, 我们还有三个省略号要填, "
      "而且还必须给出非标准" (Code "fix") "的定义.")
   (P "现在我们为标准解释器填上余下的省略号, "
      "并借此为这些动作引入名字 (" (Code "D-if") ", "
      (Code "D-closure") "和" (Code "D-apply-hov")
      "), 它们稍后会在非标准解释器中定义."
      (CodeB "(define potentially-recursive-eval-maker
  (lambda (D-int D-bool D-zero? D-plus D-minus D-times D-if D-closure D-apply-hov)
    (lambda (eval)
      (lambda (exp env)
        (match exp
          [,int (guard (integer? int)) (D-int int)]
          [,bool (guard (boolean? bool)) (D-bool bool)]
          [,var (guard (symbol? var)) (apply-env env var)]
          [(zero? ,e1) (D-zero? (eval e1 env))]
          [(+ ,e1 ,e2) (D-plus (eval e1 env) (eval e2 env))]
          [(- ,e1 ,e2) (D-minus (eval e1 env) (eval e2 env))]
          [(* ,e1 ,e2) (D-times (eval e1 env) (eval e2 env))]
          [(if ,test-exp ,then-exp ,else-exp)
           ((D-if eval) test-exp then-exp else-exp env)]
          [(lambda ,formals ,body) (D-closure `(closure ,formals ,body ,env))]
          [(,rator ,rands ...)
           ((D-apply-hov eval) (eval rator env)
            (map (lambda (x) (eval x env)) `(,rands ...)))])))))"))
   (P "过程" (Code "D-if") "和" (Code "D-apply-hov")
      "是柯里化的. 这种柯里化的好处在于, "
      "它让我们可以把对柯里化函数的应用提升到"
      (Code "(lambda (exp env) ...)")
      "之外. 不过, 这只是一种效率上的考虑, 所以我们在这里不包含它.")
   (P "我们从其中最简单的" (Code "Di-if") "开始."
      (CodeB "(define Di-if
  (lambda (eval)
    (lambda (test-exp then-exp else-exp env)
      (if (eval test-exp env)
        (eval then-exp env)
        (eval else-exp env)))))"))
   (P "接下来我们看" (Code "Di-apply-hov") "."
      (CodeB "(define Di-apply-hov
  (lambda (eval)
    (let ([apply-procedure (potentially-apply-procedure eval)])
      (lambda (hov args)
        (apply-procedure hov args)))))")
      "这个定义可以先通过一次" $eta "变换来简化, 把"
      (CodeB "(lambda (hov args) (apply-procedure hov args))")
      "变为" (Code "apply-procedure") ". 然后, 还可以进一步删去"
      (Code "let") "表达式来改进, 因为" (Code "(let ([x e]) x)")
      "与" (Code "e") "相同. 最终, 它可以简化为"
      (CodeB "(define Di-apply-hov potentially-apply-procedure)")
      "但我们不打算这样做, 因为我们想比较" $D_i "和" $D_s "的版本.")
   (P "然后, 我们就可以通过把这九个domain特定的函数传给"
      (Code "potentially-recursive-eval-maker") "来定义"
      (Code "potentially-recursive-eval") "."
      (CodeB "(define potentially-recursive-eval
  (potentially-recursive-eval-maker
    Di-int Di-bool Di-zero? Di-plus Di-minus Di-times Di-if Di-closure Di-apply-hov))"))
   (H2. "引入闭包缓存")
   (P (Code "Di-closure") "的定义本可以就是恒等函数, "
      "但我们要在此时引入一个新的想法. 下面是它的定义, "
      "它依赖于高阶值缓存" (Code "**hov-cache**") "的含义."
      (CodeB "(define cache-maker
  (lambda (binary-predicate? not-found-value-constructor)
    (let ([cache '()])
      (lambda (target)
        (letrec
          ([lookup
             (lambda (table)
               (cond
                 [(null? table)
                  (let ([value (not-found-value-constructor target)])
                    (set! cache (cons `(,target . ,value) cache))
                    value)]
                 [(binary-predicate? target (caar table)) (cdar table)]
                 [else (lookup (cdr table))]))])
          (lookup cache))))))

(define initialize-hov-cache
  (lambda ()
    (set! **hov-cache** (cache-maker Di-closure-eq? (lambda (target) target)))))

(define Di-closure
  (lambda (closure)
    (**hov-cache** closure)))")
      "每次我们构建一个闭包, 都是在创建一个可能已经存在的数据结构. "
      "如果我们把构建过的所有闭包都保存在一张表里, "
      "那么我们就可能发现表里已经有这样一个闭包, "
      "于是可以直接返回那一个.")
   (P "我们把这张表的行为封装在一个称为缓存的单参数过程中. "
      "如果在表中找到了这个过程的参数, 就返回与之关联的值. "
      "否则, 就往表里加入一个新的条目, 它由这个参数, "
      "以及把一个构造器应用于这个参数的结果组成. "
      "然后返回这个新构造的值. 为了构建缓存, "
      "我们必须传入一个谓词和一个构造器. 对于这个缓存, "
      "我们用恒等函数作为构造器, 并编写一个闭包相等谓词, 见下.")
   (P "考虑下面的代码."
      (CodeB "(let ([curry-plus
        (lambda (x)
          (lambda (y)
            (+ x y)))])
  (let ([plus-5 (curry-plus 5)])
    (let ([plus-five (curry-plus 5)])
      (eq? plus-5 plus-five))))")
      "没有理由为" (Code "plus-five")
      "分配一个新的闭包, 因为我们已经有了" (Code "plus-5")
      ". 通过使用缓存, 我们可以保证这个表达式总是返回真.")
   (H3. "测试两个闭包是否相等的谓词")
   (P "因为这个语言不支持副作用, 我们使用"
      (Code "Di-closure-eq?") "的一个朴素定义. "
      "如果两个闭包包含相同的 (在" (Code "eq?")
      "意义下) 体, 并且它们的自由变量 (在两个闭包中是相同的) "
      "在各自的环境中有等价的绑定, 那么这两个闭包就相等. "
      "{译注: 原文正文和" (Code "initialize-hov-cache")
      "中写作" (Code "Di-closure-eq?") ", 而下面给出的定义名为"
      (Code "Di-closure-equiv?") ", 二者应指同一个谓词.}"
      (CodeB "(define Di-closure-equiv?
  (lambda (cl-x cl-y)
    (match `(,cl-x ,cl-y)
      [((closure ,formals-x ,body-x ,env-x)
        (closure ,formals-y ,body-y ,env-y))
       (and
         (eq? body-x body-y)
         (andmap
           (lambda (var)
             (Di-equiv? (apply-env env-x var) (apply-env env-y var)))
           (set-diff (free-vars body-x) formals-x)))])))

(define Di-equiv?
  (lambda (x y)
    (match `(,x ,y)
      [(,x ,y) (guard (integer? x) (integer? y)) (= x y)]
      [((closure ,formals-x ,body-x ,env-x)
        (closure ,formals-y ,body-y ,env-y))
       (Di-closure-equiv? x y)]
      [else #f])))")
      "在" (Code "Di-closure-equiv?") "的定义中用到的谓词"
      (Code "Di-equiv?") "是依赖于domain的. "
      "如果两个参数都是数, 那么它们必须相同. "
      "如果它们都是闭包, 那么它们必须满足"
      (Code "Di-closure-equiv?") ". 否则结果为假.")
   (P "现在我们已经有了足以构建整个标准解释器的东西.")
   (H2. "使测试程序递归")
   (P "到目前为止, 我们的测试程序还不能很复杂, "
      "因为我们无法编写递归的程序. 其实, 我们是可以的. "
      "我们可以在不使用递归的情况下编写" (Code "fix")
      ". 因此, 我们可以取阶乘的一个潜在递归的定义:"
      (CodeB "(define potentially-recursive-factorial
  (lambda (factorial)
    (lambda (n)
      (if (zero? n) 1 (* n (factorial (- n 1)))))))")
      "并把它交给一个不用" (Code "letrec") "编写的过程"
      (Code "fix") ", 这让我们能求出" 4 "的" (Code "factorial") ":"
      (CodeB "> (let ([factorial (fix potentially-recursive-factorial)])
    (factorial 4)).")
      "下面是一个能够工作的" (Code "fix") "版本, 它不是递归的."
      (CodeB "(define fix
  (lambda (potentially-recursive-function)
    (let ([prf* (lambda (prf**)
                  (potentially-recursive-function
                    (lambda (arg) ((prf** prf**) arg))))])
      (prf* prf*))))")
      "这个" (Code "fix") "也被称为应用序Y组合子. "
      "它能够工作, 并且让我们可以测试像" (Code "factorial")
      "这样的函数.")
   (H2. "一个有趣的while循环")
   (P "因为我们使用近似, 也就是说, " $D_s "近似" $D_i
      ", 所以我们并不是把结果看作人们通常在运行时想要的东西. "
      "因此, 有理由认为抽象解释更一般地是在更早的时刻有用. "
      "抽象解释让我们能够问这样一个问题: "
      (Q "在运行程序之前, 我们能从中收集到什么信息, "
         "并且也许可以把这些答案与解释器或编译器共享?")
      " 此外, 它要求我们构造一个与我们所寻找的特定信息相关的domain, "
      "并定义该domain上的原语. 但是, 一旦我们做到了这些, "
      "就不需要再做别的了.")
   (P "现在我们准备好看看运行我们的抽象解释器时会得到什么结果了. "
      "一个会令人惊讶的特性是, 由于我们的domain是有限的, "
      "即使是看起来不会终止的程序也会终止. 例如, 使用上面"
      (Code "factorial") "的定义, 但传入" $-4 "而不是" 4
      ", 在" $D_s "中会终止, 但在" $D_i "中会永远循环下去. "
      "此外, 如果在每次递归时不是把" (Code "n")
      "的值减一, 而是加" 1 ", 我们在" $D_i
      "中会无限循环, 但在" $D_s "中会终止. "
      "所以, 我们固有的直觉常常是派不上用场的.")
   (P "我们如何让看起来会无限循环的程序终止呢? "
      "为了理解这一点, 我们要看一下过程" (Code "finite-fix")
      ", 它做的是" (Code "fix")
      "的工作, 只不过是以一种非标准的方式; 然而在这之前, "
      "我们需要研究一个像" (Code "map")
      "那样普遍有用的函数, 叫作" (Code "fix-maker") "."
      (CodeB "(define fix-maker
  (lambda (binary-op predicate?)
    (lambda (memo thunk)
      (letrec
        ([fix-loop
           (lambda ()
             (let ([value (binary-op (thunk) (cdr memo))])
               (cond
                 [(predicate? value (cdr memo)) value]
                 [else (begin
                         (set-cdr! memo value)
                         (fix-loop))])))])
        (fix-loop)))))"))
   (P "这个程序接受一个" (Code "binary-op") "和一个二元的"
      (Code "predicate?") ", 并返回一个函数. 返回的这个函数接受一个"
      (Code "cdr") "中包含初始值的cons单元, "
      "以及一个thunk (零个参数的过程), "
      "并反复调用这个thunk, 直到谓词成立. "
      "这有点像较为传统的语言中的while循环. "
      "对下面这个表达式求值的结果是什么?"
      (CodeB "((fix-maker max (lambda (m x) (= (- m 1) x)))
 (cons 'a 0)
 (lambda () (random 10)))")
      "它给出" 1 "到" 9
      "之间第一个恰好比已生成的最大随机数大一的随机数. "
      "由于它被初始化为" $0 ", 只有当出现一个 (可能为空的) "
      $0 "的序列, 后面跟着一个" $1 "时, 结果才能是" $1
      ". 如果先前生成的最大数不是" 8 ", 却生成了一个" 9
      ", 那么它就会无限循环, 因为" 9 "是最大的随机数.")
   (P "一个自然的问题是: "
      (Q "为什么我们使用cons单元, 而不是仅仅使用一个初始值, "
         "并直接更新这个值, 而不是对cons单元做副作用?")
      " 这样的程序看起来像下面这样, 并且对于同样的测试表达式, "
      "只要传入" $0 "而不是" (Code "(cons 'a 0)") ", 就会同样地工作."
      (CodeB "(define fix-maker
  (lambda (binary-op predicate?)
    (lambda (memo thunk)
      (letrec
        ([fix-loop
           (lambda ()
             (let ([value (binary-op (thunk) memo)])
               (cond
                 [(predicate? value memo) value]
                 [else (begin
                         (set! memo value)
                         (fix-loop))])))])
        (fix-loop)))))")
      "而且它可以很容易地改写成没有副作用的形式:"
      (CodeB "(define fix-maker
  (lambda (binary-op predicate?)
    (lambda (memo thunk)
      (letrec
        ([fix-loop
           (lambda (memo)
             (let ([value (binary-op (thunk) memo)])
               (cond
                 [(predicate? value memo) value]
                 [else (fix-loop value)])))])
        (fix-loop memo)))))")
      "因此, 使用cons单元必定有某种特殊的原因. "
      "一般来说, 当用一个单元来代替一个值时, "
      "是因为程序中不止一个部分会访问这个单元, "
      "并看到存储在其中的结果. 这里正是这种情况. "
      "程序的一部分忙于对这个单元求不动点, "
      "而程序的另一部分则在享受求不动点的过程中所发生的副作用带来的好处.")
   (H2. "适用于" $D_s "的fix")
   (P "现在我们有足够的工具来看这个系统的核心了: "
      (Code "finite-fix") ": "
      "{译注: 原文正文中称之为" (Code "finite-fix")
      ", 而代码中的名字是" (Code "fix-finite") ", 二者指同一个过程.}"
      (CodeB "(define fix-finite
  (lambda (potentially-recursive-eval)
    (let ([stack '()])
      (letrec
        ([eval (potentially-recursive-eval
                 (lambda (exp env)
                   (cond
                     [(assq exp stack) => cdr]
                     [else (let ([memo (cons exp 'bottom)]
                                 [thunk (lambda () (eval exp env))])
                             (set! stack (cons memo stack))
                             (let ([value (fix-memo memo thunk)])
                               (set! stack (cdr stack))
                               value))])))])
        eval))))"))
   (P "首先, 把它与我们上面定义的递归" (Code "fix")
      "比较一下. " (Code "eval") "的定义使用了" (Code "letrec")
      ", 并把一个形如" (Code "(lambda (exp env) ...)")
      "的过程传给" (Code "potentially-recursive-eval")
      ". 所以, 它们在结构上是一样的. 这是一个好的开始. "
      "所以, 只有过程" (Code "(lambda (exp env) ...)")
      "的体变了. 二者的目标相同, 都是求出表达式在环境中的值. "
      "不过, 相似之处也就到此为止了.")
   (P "但是, 让我们再进一步分析一下这里发生了什么. "
      "这里有一个栈, 它是一个关联列表, "
      "由表达式与该表达式当前值组成的序对构成. "
      "如果一个表达式在栈中, 那么它就是正在被求值的表达式之一. "
      "如果不在, 我们就把它加入栈中, 并将bottom与之关联.")
   (P "让我们暂且假设有一个不在栈中的表达式. "
      "于是, 我们把由该表达式和bottom组成的序对压入这个由序对构成的栈. "
      "然后, 我们通过调用" (Code "fix-memo")
      "来对该表达式求值, " (Code "fix-memo")
      "的定义见下. 当它带着一个值返回时, 我们弹栈并返回这个值. "
      "通过把表达式压入栈中, 并在以同一个表达式重新进入"
      (Code "eval") "时检测它是否在栈中, "
      "我们就避免了重复求值这个表达式; 它已经在被求值了. "
      "但是, 这难道不可能是对同一个表达式的递归调用吗? "
      "这正是关键所在: 我们用这个检测来避免对递归调用求值, "
      "从而挫败对这个表达式求值的任何其他尝试. "
      "递归调用的值就是该表达式的当前值.")
   (H2. "最小上界与最小不动点")
   (P "在定义过程" (Code "fix-memo")
      "之前, 我们必须了解最小上界和最小不动点. "
      "在某种程度上, 我们已经在下面这个表达式的求值中见过这两个概念了:"
      (CodeB "((fix-maker max (lambda (m x) (= (- m 1) x)))
 (cons 'a 0)
 (lambda () (random 10))).")
      "例如, 当我们看到第一个比迄今为止生成的最大随机数大一的随机数时, "
      "我们就到达了一个不动点. 我们程序的答案不会再变化. 而"
      (Code "max") "是一种朴素的最小上界. 按照" (Code "max")
      "的定义, 两个参数中必有一个是结果. "
      "然而对于最小上界来说, 并不一定如此. "
      "借助一个与组织有关的简单比喻, "
      "我们可以更好地理解最小上界是什么.")
   (P "让我们设想一家公司. 在不同部门工作的两个朋友" $P "和" $Q
      "有了一个他们认为会给组织带来利润的想法. "
      "他们应该把这个想法交给谁呢? " $P "说: "
      (Q "我会把它交给我的主管.") " " $Q "回答: "
      (Q "那这个想法的功劳就全归你了.")
      " 他们希望这个想法的功劳能平分. 因此, "
      "他们决定把这个想法交给最直接地同时管理他们两个部门的那位主管. "
      "这位主管就是" $P "和" $Q "的最小上界. 因为我们规定了"
      $P "和" $Q "在不同的部门, 所以忽略了一些重要的特殊情况. 如果"
      $P " (" $Q ") 直接或间接地管理" $Q " (" $P "), 那么"
      $P " (" $Q ") 就是最小上界. 此外, 如果" $P "就是" $Q
      ", 那么" $P "就是最小上界. (在这些特殊情况下, 最小上界就像"
      (Code "max") ".) 随着我们取不同值的最小上界, "
      "我们在组织中越升越高. 例如, 假设" $R "是" $P "和" $Q
      "的最小上界. 他喜欢这个想法. 于是, 他把它告诉了他的一个朋友"
      $S ", " $S "大大改进了这个想法. 这样, 我们又遇到了同样的情形. "
      $R "和" $S "必须找到他们的最小上界, 把这个想法传达给他, "
      "以此类推. 这个想法在组织中逐级上升. 它一定会到达CEO那里吗, "
      "还是某个级别较低的主管就可能把这个想法变成公司的利润? "
      "那个对这个想法采取行动, 而不是向朋友或主管寻求意见的人, "
      "就是一个不动点. 这个想法就固定在了没有把它继续传下去的那个人那里. "
      "它是最小不动点, 因为我们只取最小上界.")
   (P "现在, 我们可以定义" (Code "fix-memo") "了."
      (CodeB "(define fix-memo (fix-maker Ds-lub Ds-equiv?))")
      "在每一次迭代中, 打包成thunk的表达式连同其环境都会被求值. "
      "然后求出这个值与关联列表序对中的值的最小上界 ("
      (Code "Ds-lub") "). 如果没有发生变化 (到达了一个不动点), "
      "那么我们就完成了, 返回这个值. 否则, "
      "我们把最小上界作为下一个近似, 让它成为该表达式的当前值. "
      "而每次重新进入" (Code "eval")
      "的代码时, 我们都会获得这个新近似带来的好处. 因此, 在"
      (Code "eval") "内部, 即使表达式仍然在栈中, 我们也得到了"
      (Code "fix-memo") "中发生的副作用的所有好处. "
      "如果不是这样, 那么bottom就会是所有递归调用的结果. "
      "这正是上面提到的共享变得重要的地方.")
   (P "所以, 在我们的程序中, 我们不断取最小上界, "
      "直到到达一个最小不动点. "
      "这个不动点就是目标表达式在环境中的值. 下面是"
      $D_s "的" (Code "Ds-lub") "的定义."
      (CodeB "(define Ds-lub
  (lambda (x y)
    (match `(,x ,y)
      [(,x ,y) (guard (Ds-equiv? x y)) x]
      [(bottom ,y) y]
      [(,x bottom) x]
      [(,x ,y) (guard (integer? x) (integer? y)) (Ds-bass-lub x y)]
      [((hov ,closures-x) (hov ,closures-y))
       (**hov-cache** (union closures-x closures-y))]
      [((hov ,closures-x) ,y) `(top ,closures-x)]
      [(,x (hov ,clsoures-y)) `(top ,closures-y)]
      [((top ,closures-x) (top ,closures-y))
       `(top ,(union closures-x closures-y))]
      [(top ,y) 'top]
      [(,x top) 'top]
      [,else (error 'Ds-lub \"Cannot take lub of ~s\" \"and ~s\" x y)])))")
      "{译注: 代码中的" (Code "Ds-bass-lub") "应为" (Code "Ds-base-lub")
      ", " (Code "clsoures-y") "应为" (Code "closures-y")
      ", 均为原文笔误, 代码保持原样.}")
   (P "为了理解这个程序, 我们来仔细看一下这个定义. "
      "如果两个参数相同, 那么任何一个都可以作为最小上界. "
      "如果其中一个是bottom, 那么另一个必然是最小上界, "
      "即使它也是bottom. 如果它们都是三个基本值之一, "
      "那么我们就去查询该domain特定的" (Code "Ds-base-lub")
      ". 它在所有情况下都会返回top, 因为从第一个测试我们就知道它们不是"
      (Em "Ds-equiv") "的. 由于我们工作在一个把函数作为值的世界中, "
      "我们必须有一个概念, 说明对这样的值取最小上界意味着什么. "
      "有趣的是, 当我们从一个" (Code "lambda") "表达式构造出一个"
      $D_s "domain的值时, 它一开始并不像标准情形那样是一个闭包, "
      "而是一个只含一个闭包的集合. "
      "随着它与其他函数一起在值domain中向上移动, "
      "我们取它们各自集合的并. 当我们有两个这样的集合时, "
      "我们取它们的并, 但如果这个并之前已经构建过, "
      "那么就像在标准解释器中一样, 我们无需再构建它. 这就是为什么在"
      (Code "Ds-lub") "的定义中用到了" (Code "**hov-cache**")
      ". 由于" (Code "**hov-cache**") "的参数是一个闭包的" (Em "集合")
      ", 缓存的谓词要稍微复杂一些. 尽管如此, 它也不过是"
      (Q "如果在比较单个闭包时使用" (Code "closure-eq?")
         ", 两个闭包集合是否相等.")
      " 其余情况的味道与此类似, 我们不必操心它们. "
      "一旦给出了这个组织的形状, 过程" (Code "Ds-base-lub")
      "就是显然的.")
   (P "不出所料, bottom (top) 位于底部 (顶部), "
      "而其他值直接位于它的上方 (下方). 为了理解"
      (Code "Ds-equiv?") ", 我们需要知道, 它只关心非人为的值: "
      $-1 ", " $0 "和" $1 ", 以及高阶函数值 (即闭包的集合)."
      (CodeB "(define Ds-equiv?
  (lambda (x y)
    (match `(,x ,y)
      [(,x ,y) (guard (eq? x y)) #t]
      [((hov ,closures-x) (hov ,closures-y)) (set-equiv? closures-x closures-y)]
      [((top .closures-x) (top ,closures-y)) (set-equiv? closures-x closures-y)]
      [,else #f])))")
      "{译注: 代码中的" (Code "(top .closures-x)") "应为"
      (Code "(top ,closures-x)") ", 为原文笔误, 代码保持原样.}")
   (P "如果两个参数是同一个, 那么它们是值等价的. "
      "如果它们是两种集合之一, 那么我们就看这两个集合是否 (相对于下面这个"
      (Code "Ds-closure-equiv?") "的定义) 由相同的闭包构成."
      (CodeB "(define Ds-closure-equiv?
  (lambda (cl-x cl-y)
    (match `(,cl-x ,cl-y)
      [((closure ,formals-x ,body-x ,env-x)
        (closure ,formals-y ,body-y ,env-y))
       (and
         (eq? body-x body-y)
         (andmap
           (lambda (var)
             (Ds-equiv? (apply-env env-x var) (apply-env env-y var)))
           (set-diff (free-vars body-x) formals-x)))])))"))
   (H2. "完成有限domain上的潜在递归eval")
   (P "接下来, 我们定义在" (Code "potentially-recursive-eval")
      "的上一个定义中引入的余下三个过程, 不过这一次我们是为"
      $D_s "来定义它们. 我们从" (Code "Ds-closure")
      "开始. 由于一个lambda表达式的值是一个闭包的单元素集合, "
      "我们必须查询缓存, 看看那个集合是否已经存在."
      (CodeB "(define initialize-hov-cache
  (lambda ()
    (set! **hov-cache** (cache-maker Ds-closure-equiv? (lambda (target) target)))))

(define Ds-closure
  (lambda (closure)
    (**hov-cache** (list closure))))")
      "对这样一个过程的应用求值意味着什么呢? 相当简单. "
      "我们只是把集合中的所有闭包逐个应用于参数, "
      "并把它们的最小上界累积起来作为整个应用的值: "
      "把这个与上面为无限domain给出的定义比较一下."
      (CodeB "(define Ds-lub-map
  (lambda (f l)
    (cond
      [(null? l) bottom]
      [else (Ds-lub (f (car l)) (Ds-lub-map f (cdr l)))])))

(define Ds-apply-hov
  (lambda (eval)
    (let ([apply-procedure (potentially-apply-procedure eval)])
      (lambda (hov args)
        (match hov
          [bottom 'bottom]
          [(hov ,closures)
           (Ds-lub-map (lambda (proc)
                         (apply-procedure proc args))
             closures)])))))"))
   (P "我们只剩下一个操作了. "
      "我们必须决定对条件表达式求值意味着什么. "
      "当我们确信会终止时, 规则会改变吗? 会. "
      "我们现在做的是取条件表达式两个分支的最小上界. "
      "所以, 与标准解释不同, 我们可以 (而且必须) 对条件表达式的"
      (Em "then") "和" (Em "else") "表达式都求值:"
      (CodeB "(define Ds-if
  (lambda (eval)
    (lambda (test-exp then-exp else-exp env)
      (let ([test (eval test-exp env)])
        (Ds-lub (eval then-exp env) (eval else-exp env))))))")
      "这就是我们丢失信息的地方. "
      "我们不去确定测试求值为真还是假, "
      "所以我们不得不取两个分支的最小上界, "
      "而这比任何一个分支都更不精确, 因为" (Code "Ds-lub")
      "倾向于把我们沿着组织往上推向top.")
   (P "因此, 我们的新解释器是这样构建的: "
      "先传入domain特定的参数, 再把得到的结果传给"
      (Code "fix-finite") "."
      (CodeB "(define Ds-eval
  (fix-finite
    (potentially-recursive-eval-maker
      Ds-int Ds-bool Ds-zero? Ds-plus Ds-minus Ds-times Ds-if Ds-closure Ds-apply-hov)))")
      "当然, 我们不要忘了在调用" (Code "Ds-eval")
      "之前, 为这个domain初始化" (Code "**hov-cache**") ".")
   (P "抽象解释器的细节至此就完整了. 在研读这些代码时, "
      "请考虑以下问题. " (Code "**hov-cache**") "在" $D_i "和" $D_s
      "中是必要的, 可选的, 还是无用的? 在" $D_s "中, 如果没有"
      (Code "**hov-cache**") ", 程序还会终止吗? 在" (Code "Ds-if")
      "中, 有什么理由对" (Code "test-exp") "使用" (Code "eval") "吗?")
   ))