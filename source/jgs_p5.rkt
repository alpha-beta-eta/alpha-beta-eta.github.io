#lang racket
(provide jgs_p5)
(require "jgs_defs.rkt")
;program text with subscripts: e_1 x_m x_{m+1} e_[vs] (typewriter subscript) e_{s1} (s with subscript 1) e'_j
;<Expr> is a nonterminal inside mathematics, @20@ pads a line of a listing to column 20
(define split1 (&split 1))
(define atom-rx #px"([A-Za-z]+)('?)_(\\{[^}]*\\}|\\[[^\\]]*\\]|[A-Za-z0-9])")
(define (sub-exp s)
  (define (one c) (if (regexp-match? #px"^[0-9]$" c) (Mn c) (Mi c)))
  (define (part m i) (substring m i (+ i 1)))
  (cond ((equal? s "{m+1}") (&+ $m $1))
        ((equal? (part s 0) "[") (Tt (substring s 1 (- (string-length s) 1))))
        ((equal? (part s 0) "{") (_ (one (part s 1)) (one (part s 2))))
        (else (one s))))
(define (atom base prime? sub)
  (if prime?
      (Msubsup (Tt base) (sub-exp sub) $prime)
      (_ (Tt base) (sub-exp sub))))
(define (atom-width base sub)
  (+ (string-length base) (cond ((equal? sub "{m+1}") 4) ((member sub '("[vs]" "m")) 2) (else 1))))
;-> list of strings and (vector base prime? sub)
(define (scan str)
  (let loop ((s str) (acc '()))
    (define m (regexp-match-positions atom-rx s))
    (cond (m
           (define (part i) (substring s (car (list-ref m i)) (cdr (list-ref m i))))
           (loop (substring s (cdar m))
                 (list* (vector (part 1) (equal? (part 2) "'") (part 3))
                        (substring s 0 (caar m))
                        acc)))
          (else (filter (lambda (x) (not (equal? x ""))) (reverse (cons s acc)))))))
(define (atom* v) (atom (vector-ref v 0) (vector-ref v 1) (vector-ref v 2)))
;inline program fragment
(define (C str)
  (apply Code (map (lambda (x) (if (string? x) x (atom* x))) (scan str))))
;program listing; subscripted names occupy a whole number of columns
(define (CB str)
  (define (line s)
    (let loop ((x* (append-map
                    (lambda (x)
                      (if (string? x)
                          (let ((p (regexp-match #px"^(.*)@(\\d+)@(.*)$" x)))
                            (if p (list (cadr p) (string->number (caddr p)) (cadddr p)) (list x)))
                          (list x)))
                    (scan s)))
               (col 0))
      (cond ((null? x*) '())
            ((string? (car x*))
             (cons (car x*) (loop (cdr x*) (+ col (string-length (car x*))))))
            ((number? (car x*))
             (cons (make-string (max 0 (- (car x*) col)) #\space)
                   (loop (cdr x*) (max col (car x*)))))
            (else
             (define v (car x*))
             (define w (atom-width (vector-ref v 0) (vector-ref v 2)))
             (cons (Span #:attr* `((style ,(format "display: inline-block; width: ~ach" w))) (atom* v))
                   (loop (cdr x*) (+ col w)))))))
  (apply CodeB (apply append (add-between (map line (string-split str "\n" #:trim? #f)) '("\n")))))
;the same notation as mathematics
(define (Nt s) (ang0 (Rm s)))
(define (M str)
  (define (piece* s)
    (append-map
     (lambda (x)
       (if (string? x)
           (map (lambda (y)
                  (cond ((regexp-match #px"^<(.*)>$" y) => (lambda (m) (Nt (cadr m))))
                        ((equal? y "...") $..h)
                        (else (Tt y))))
                (regexp-match* #px"<[A-Za-z]+>|\\.\\.\\.|[^<]+" x))
           (list (atom* x))))
     (scan s)))
  (define word* (map (lambda (s) (apply : (piece* s))) (string-split str)))
  (if (null? (cdr word*)) (car word*) (apply split1 word*)))
(define :e_1 (_ :e $1))
(define :e_2 (_ :e $2))
(define :e_3 (_ :e $3))
(define :e_a (_ :e $a))
(define :e_j (_ :e $j))
(define :e_i (_ :e $i))
(define :e_m (_ :e $m))
(define :e_n (_ :e $n))
(define :x_1 (_ :x $1))
(define :x_a (_ :x $a))
(define :x_j (_ :x $j))
(define :x_m (_ :x $m))
(define :f_1 (_ :f $1))
(define :f_2 (_ :f $2))
(define :f_i (_ :f $i))
(define :f_k (_ :f $k))
(define :f_n (_ :f $n))
(define :y_j (_ :y $j))
(define :v_j (_ :v $j))
(define :vs_0 (_ :vs $0))
(define :vs_j (_ :vs $j))
(define :e_vs (_ :e :vs))
(define :e_j^ (Msubsup :e $j $prime))
(define :e_m+1 (_ :e (&+ $m $1)))
(define :x_m+1 (_ :x (&+ $m $1)))
(define &: (make-op (Mo ":") void values))
;analysis functions
(define $BTe (_ $B:script $e))
(define $BTv (_ $B:script $v))
(define (Be e . x*) (App (: $BTe (&db0 e)) x*))
(define (Bv e . x*) (App (: $BTv (&db0 e)) x*))
(define (App f x*) (foldl (lambda (x r) (ap r x)) f x*))
(define $bigsqcup (Mo "&bigsqcup;" #:attr* '((movablelimits "false"))))
(define (Lub i a x) (: (_^ $bigsqcup (&= i $1) a) x))
(define $bt (Rm "bt"))
(define $BTEnv (Rm "BTEnv"))
(define $BindingTime (Rm "BindingTime"))
(define $Monodivision (Rm "Monodivision"))
(define $FuncName (Rm "FuncName"))
(define :div_0 (_ :div $0))
(define :div_1 (_ :div $1))
(define :div_2 (_ :div $2))
(define $SD (setE $S $D))
(define $S...S (tu0 $S $..h $S))
(define $tuple (tu0 $t_1 $..h $t_a))
(define $tuple^ (tu0 (Msubsup $t $1 $prime) $..h (Msubsup $t $a $prime)))
(define (Div f) (par0 (split1 :div f)))
(define (Iff a b) (: a (Side "当且仅当") $quad b))
(define (J e t #:env [env $tau]) (: env $vdash (&: e t)))
(define (Prem a b t) (split2 (J a t) $..h (J b t)))
(define (Ub x s) (Munder (Munder x (Mo "&UnderBrace;" #:attr* '((stretchy "true")))) (Mtext s)))
(define grammar* '((columnspacing "0.8em 0.8em 2em")))
(define jgs_p5
  (list
   (Ch "5" "一阶函数式语言的部分求值")
   (P "本章呈现一个一阶函数式语言的可自应用的部分求值. 许多对" (SecRef "4")
      "中简单的流程图语言行之有效的想法和原理, 都可以顺利地适应于这个更强的编程语言.")
   (P "事实上, 下面所用的语言和最早的那个可自应用的部分求值器 (由Jones, Sestoft和Søndergaard构造 "
      (Cites 135 136) ") 所用的语言非常相似.")
   (P "在流程图中, 程序点是标号; 在一阶函数式语言中, 程序点是函数定义. "
      "带标号的语句相对于静态的全局变量而特化, 函数定义则将相对于静态的函数参数而特化. "
      "两种语言的技术之间的强烈相似性意味着, 多变程序点特化的核心算法只需很少的修改就可以搬到这个新的语言上.")
   (Sec "5.1" "从流程图到函数")
   (P "本节考察" (SecRef "4") "所呈现的部分求值的基本概念, 并展示它们在一阶函数式语言中的对应物.")
   (P "作为例子语言, 我们将使用Scheme的一个一阶子集, 这里称为" (Q "Scheme0")
      ". 的确, 函数式语言的部分求值方面的大多数工作都是在Lisp或Scheme的框架中完成的, "
      "因为对于这样的程序进行句法分析, 也就是将其从具体句法转换为抽象句法, 是平凡的. "
      "具体句法 (字符的串) 便于书写例子程序, 而符号操作则需要抽象句法 (一种树形数据结构); "
      "简单的Lisp或Scheme记号提供了一个很好的折衷. 这里使用Scheme子集的另一个理由是为"
      (SecRef "10") "铺平道路, 那一章描述了一个可以公开获取的针对Scheme的高阶子集的部分求值器.")
   (P (FigRef "5.1") "给出了Scheme0的句法. 注意, 一个Scheme0程序非常类似于"
      (SecRef "3.3.2") "所呈现的递归方程组. Scheme0程序通过第一个函数的(形式)参数取得其输入. "
      "它具有按值调用的语义, 并且是静态作用域的. 部分函数应用是不允许的, 语言中也没有无名函数 (即lambda抽象). "
      "没有赋值操作, 而基本函数应用" (C "(Op ...)")
      "没有副作用, 所以Scheme0程序是纯应用式的. 函数定义" (Nt "Equation") "中的表达式" (Nt "Expr")
      "被称为函数" (Em "体") ". 程序中的第一个函数被称为其" (Em "目标函数") ".")
   ((Fig "5.1" "Scheme0的句法, 一个一阶函数式语言.")
    (MB (Tab #:attr* grammar* "left center left left"
             (list (Nt "Program") $::= (M "(<Equation> ... <Equation>)") (Mtext "函数定义"))
             (list (Nt "Equation") $::= (M "(define (<FuncName> <Varlist>) <Expr>)") "")
             (list (Nt "Varlist") $::= (M "<Var> ... <Var>") (Mtext "形式参数"))
             (list (Nt "Expr") $::= (M "<Constant>") (Mtext "常量"))
             (list "" $\| (M "<Var>") (Mtext "变量"))
             (list "" $\| (M "(if <Expr> <Expr> <Expr>)") (Mtext "条件"))
             (list "" $\| (M "(call <FuncName> <Arglist>)") (Mtext "函数应用"))
             (list "" $\| (M "(<Op> <Expr> ... <Expr>)") (Mtext "基本应用"))
             (list (Nt "Arglist") $::= (M "<Expr> ... <Expr>") (Mtext "实参表达式"))
             (list (Nt "Constant") $::= (M "<Numeral>") "")
             (list "" $\| (M "(quote <Value>)") "")
             (list (Nt "Op") $::=
                   (apply split1 (add-between (list :car :cdr :cons (Tt "=") (Tt "+") $..h) $\|)) ""))))
   (P (B "程序和程序点. ") "流程图程序 (" (SecRef "4") ") 是一集带标号的基本块; Scheme0程序是一集具名的函数定义. "
      "在流程图程序中, 程序点是基本块的标号; 在Scheme0程序中, 程序点是所定义的函数的名字. "
      "在通常的程序执行期间, 控制从程序点传递到程序点; 在流程图程序中是通过跳转, 在Scheme0中则是通过函数调用.")
   (P (B "全局变量与函数参数. ") "在流程图语言中, 值被绑定到全局的可变变量. 绑定由赋值创建或改变, "
      "并且语言具有当前状态的概念. 在Scheme0中, 值被绑定到函数参数. 绑定由函数应用创建, 并且不能被修改; "
      "它们是不可变的, 而语言没有当前状态的概念.")
   (P (B "划分. ") "在流程图语言中, 每个全局变量被分类为静态的或动态的; 这样的一个分类被称为划分. "
      "类似地, 在Scheme0中, " (Em "划分") "是将每个函数参数分类为静态的或动态的. 在特化期间, "
      (Em "静态") "参数永远不会被绑定到剩余表达式, 而只会被绑定到通常的值; "
      (Em "动态") "参数既可以被绑定到剩余表达式, 也可以被绑定到通常的值.")
   (P "Scheme0程序的" (Em "单变划分") "将每个函数映射到其变量的单独一个分类. "
      "这大致对应于流程图语言中的逐点划分, 即给每个单独的程序点一个分类的划分. "
      (Em "多变划分") "将每个函数映射到其变量的分类的一个有限集合.")
   (P "在函数式语言中, 多变划分额外的灵活性常常是有用的. 人们可以写一个一般的库函数, "
      "并从数个地方以静态和动态实参的不同组合来调用它, 而不会让一种实参组合影响其他的组合.")
   (P "现有的部分求值器通过创建函数定义的数个(单变)副本来处理多变的绑定时间. 这种复制是在特化之前完成的, 如"
      (SecRef "4.9.3") "所描述的那样. 因此, 从现在开始我们将假定划分是单变的.")
   (P (B "同余性. ") "如果每个静态参数的值由其他静态参数的值所确定 (因而最终由可用的输入所确定), 那么划分就是"
      (Em "同余的") ". 等价地说, 值依赖于动态参数的参数自身也必须是动态的. "
      "这意味着静态参数在特化期间不能被绑定到剩余表达式.")
   (P "在流程图语言中, 同余性被表述为对于赋值语句的要求: 正是这些语句创建并修改了变量绑定. "
      "在Scheme0中, 同余性被表述为对于函数应用" (C "(call f ... e_j ...)")
      "的一个类似的要求. 如果第" $j "个实参表达式" :e_j "依赖于动态变量, 那么" (C "(define (f ... x_j ...) ...)")
      "中相应的参数" :x_j "也必须是动态的.")
   (P (B "特化的程序点. ") "在流程图语言中, 程序点" :pp "的特化是一个特化的基本块, 其以特化的标号"
      (C "(pp,vs)") "作为标号. 这个特化的标号是由原来的标号" :pp " (来自主体程序) 和全局状态中静态变量的值"
      :vs "构成的序对. 一个特化的流程图程序是一集这样的特化的基本块.")
   (P "类似地, 在Scheme0中" (Em "特化的程序点") "是一个特化的函数定义, 其名字是一个特化的函数名. 特化的函数名是由原来的函数名"
      :f "和" :f "的静态参数的值" :vs "构成的序对" (C "(f,vs)") ". 一个特化的Scheme0程序是一集这样的特化的函数定义.")
   (P "然而, 选择函数定义以外的特化点可能会给出更" (Q "自然") "的剩余程序. 例如, 在每个条件"
      :e_1 "为动态的条件表达式" (C "(if e_1 e_2 e_3)") "处引入一个特化点, 可能会在剩余程序中给出更合理也更紧凑的分支结构. "
      "这样的新特化点可以通过在特化发生之前为每个动态条件表达式定义一个新函数来引入. 新函数的体由条件表达式"
      (C "(if e_1 e_2 e_3)") "构成, 而该条件表达式必须被替换为对于新函数的一个调用. 部分求值器Similix ("
      (SecRef "10") ") 使用了这个想法.")
   (P (B "转移压缩. ") "在流程图语言中, 转移压缩用来改进剩余程序, 即移除多余的跳转, 例如跳转到一个仅由一个跳转构成的平凡基本块, 等等. "
      "转移压缩可以在特化期间完成, 也可以在特化之后完成. 这两种选择也被称为" (Em "即时压缩") "和" (Em "后阶段压缩")
      ". 我们曾论证过即时压缩更为可取.")
   (P "Scheme0中与转移压缩相对应的概念是函数应用的" (Em "展开") ". 展开将函数调用" (C "(call f ... e_j ...)")
      "替换为" :f "的体的一个副本, 其中每个实参表达式" :e_j "被代入相应的形式参数" :x_j ".")
   (P "平凡的基本块对应于除了调用另一个函数以外什么也不做的函数; 对于这样的函数的调用可以通过展开来消除. "
      "展开要比(流程图的)转移压缩更复杂, 因为除了单纯的代码内联之外, 它还涉及将实参表达式代入形式参数. "
      "这种代入引入了计算重复的风险, 而这比代码重复还要糟糕: 除了空间以外, 它还浪费运行时间.")
   (P "和转移压缩一样, 展开可以" (Em "即时") "完成, 或者在一个" (Em "后阶段") "中完成. 和流程图语言的情形一样, "
      "即时展开极大地改进了由特化生成的剩余程序, 特别是由自应用生成的编译器. "
      "即时展开的策略必须 (1) 避免无限展开, (2) 避免代码和计算的重复, 并且 (3) 产生尽可能少的剩余调用. "
      "试图满足这些要求的策略已经提出了数种.")
   (P "最保守的策略不做任何即时展开. 于是在特化期间, 函数应用总会归约为剩余函数应用, 永远不会归约为值. "
      "但是这样的话, 函数应用的结果就会是动态的, 即便其所有实参都是静态的. 这意味着静态数据没有得到良好的利用, "
      "并且几乎没有达成什么特化.")
   (P "第二保守的策略是恰好即时展开那些" (Em "只") "具有静态参数的应用. 这引入了无限展开的风险, "
      "不过只有当主体程序中已经存在一个仅由静态条件表达式控制 (或者根本不受控制) 的潜在无限循环时才会如此.")
   (P "目前我们选择恰好展开那些没有动态参数的调用, 但是在" (SecRef "5.5.6")
      "中我们会考虑一个更加宽松的即时展开策略. 在这两种情形下, 我们都必须接受无限展开的风险.")
   (P (B "绑定时间分析. ") "在流程图语言中, 同余划分是由一个简单的程序流分析找到的. "
      "对于给定的Scheme0程序, 找到同余划分的方法有两种. 一种方法是抽象解释, " (SecRef "15")
      "对其有更详细的描述. 这是编译器所做的经典程序流分析的函数式对应物: 程序在抽象值域" $SD "上被求值, 其中"
      $S "抽象了所有通常的值 (静态结果), 而" $D "抽象了所有的剩余表达式和值 (动态结果). "
      "这是我们在这里将要使用的方法. 它也用于最早的那个可自应用的部分求值器 " (Cites 135)
      ", 并用于部分求值器Similix (见" (SecRef "10") ").")
   (P "另一种方法采用一个类型推断系统来构建所有变量的绑定时间上的一个约束集合. " (Em "约束")
      "是关于变量的绑定时间的不等式. 例如, 如果" :x "依赖于" :y ", 那么我们想要表达同余性要求" (Q "如果" :y "是动态的, 那么"
      :x "也必须是动态的") ". 在绑定时间值上采用序" (&< $S $D) ", 并将" :x "的绑定时间记作" (app $bt :x)
      ", 这个要求就是约束" (&<= (app $bt :y) (app $bt :x)) ". 约束集合随后可以被求解, 给出每个变量的绑定时间. "
      "这种方法的变体用于lambda演算 (" (SecRef "8") ") 和C的一个子集 (" (SecRef "11") ") 的部分求值器.")
   (P (B "用于表达划分的注解. ") "程序划分" :div "可以以两种方式交给特化器: 单独地作为从函数名到变量分类的一个映射, 或者作为"
      (Em "注解") "整合到主体程序之中.")
   (P "划分和注解以略有不同的方式提供了相同的信息. 划分描述了变量或表达式的绑定时间, "
      "而注解则告诉我们在特化时如何处理程序短语. 注解可以方便地以一种" (Em "双层句法")
      "来表示, 其对于语言的每种构造 (条件表达式, 函数应用, 基本函数应用) 都有一个静态版本和一个动态版本. "
      "一般来说, (在特化时)归约静态版本会产生一个值, 而归约动态版本不会改变其形式, 只会归约其子表达式.")
   (P "原则上注解并不是必要的" -- "相关的信息总是可以由划分计算出来" -- "但是它们极大地简化了特化算法中对于表达式的符号归约. "
      "因此我们将使用注解来在Scheme0特化器中表示划分.")
   (P "我们要求划分是同余的. 类似地, 注解应该是" (Em "一致的") ". 例如, 静态基本函数必须只应用于静态的实参表达式; "
      "而函数调用的静态实参列表中的实参表达式必须是静态的. 注解的一致性规则在下面的" (SecRef "5.7")
      "中以类型推断规则的形式呈现. 注解的类型规则和上面提到的绑定时间分析的类型推断方法是相关的.")
   (P (B "特化算法. ") "Scheme0的特化算法和流程图的特化算法非常相似. 它具有一个尚待特化的函数的集合" (C "pending")
      ", 以及一个已经特化过的函数的集合" (C "marked") ". 只要" (C "pending") "非空, 它就反复地从" (C "pending")
      "中选取并移除一个成员" (C "(f . vs)") ", 并构造函数" :f "的一个特化于其静态参数的值" :vs "的版本. 将" :f "的体相对于" :vs
      "特化可能需要将新的函数添加到" (C "pending") ", 也就是那些由特化的体所调用的函数. 和流程图特化器一样, 当" (C "pending")
      "为空时, 剩余程序就完成了.")
   (P "Scheme0的函数体是通过使用静态变量的值对其进行符号归约来特化的. 因为Scheme0没有语句, 所有的程序片段都是表达式, 单独一个函数"
      (C "reduce") "就足以满足这个目的. 请将其与流程图特化器相比较, 后者具有不同的机制来归约语句和归约表达式.")
   (P "Scheme0的归约函数作用于Scheme0的带注解的句法, 使用注解来决定是对表达式求值还是对其归约.")
   ((Example "5.1")
    "下面的" (FigRef "5.2") "首先展示了用于列表拼接的" (C "append") "函数, 其写成一个Scheme0程序. 其次, 它给出了一个带注解的版本 "
    "(以双层Scheme0句法), 对应于输入" (C "xs") "为静态而输入" (C "ys") "为动态. 第三, 图中展示了带注解的程序相对于列表"
    (&= (Tt "xs") (M "'(a b)")) "的特化. 最后, 这个特化的程序由转移压缩改进: 展开对于颇为平凡的函数" (C "app-b") "和" (C "app-()") "的调用."
    (P "结果是特化的函数" (C "app-ab") ", 其性质为对于所有的列表" (C "ys") ", " (C "(app-ab ys)") "等于" (C "(app '(a b) ys)") "."))
   ((Fig "5.2" "Scheme0中append函数的特化的例子.")
    (P "一个实现append函数的程序:")
    (CodeB "(define (app xs ys)
   (if (null? xs)
       ys
       (cons (car xs) (call app (cdr xs) ys))))")
    (P "假定" (C "xs") "是静态的, 带注解的append函数如下所示. " (C "lift") "操作将静态表达式" (C "(cars xs)") "嵌入到动态上下文之中:")
    (CodeB "(define (app (xs) (ys))
   (ifs (null?s xs)
        ys
        (consd (lift (cars xs))
               (calld app ((cdrs xs)) (ys)))))")
    (P "相对于" (&= (Tt "xs") (M "'(a b)")) "特化的append函数:")
    (CodeB "(define (app-ab ys) (cons 'a (app-b ys)))

(define (app-b ys) (cons 'b (app-() ys)))

(define (app-() ys) ys)")
    (P "通过展开对于" (C "app-b") "和" (C "app-()") "的调用, 可以改进上面的剩余程序, 给出:")
    (CodeB "(define (app-ab ys) (cons 'a (cons 'b ys)))"))
   (Sec "5.2" "基于抽象解释的绑定时间分析")
   (P "对于Scheme0主体程序的绑定时间分析计算出一个划分: 将每个函数参数" (_ :x (: $i $j)) "分类为静态的 (" $S ") 或动态的 (" $D
      "). 这个分类可以由程序在抽象值域" $SD "上的" (Em "抽象解释") "找到. 这里我们展示" (Em "单变绑定时间分析")
      "的细节; 多变分析非常类似.")
   (P "如果绑定时间分析所计算的划分是同余的, 那么它就是" (Em "安全的") ": 参数只有在不能被绑定到剩余表达式时才可以被分类为静态的 (" $S
      "). 因此, 将参数分类为动态的总是安全的: " $D "是" $S "的一个安全的近似. 所以绑定时间分析完全可以是" (Em "近似的")
      ", 即便参数不能被绑定到剩余表达式, 也将其分类为动态的.")
   (P "从此以后, 假定我们被给定了一个Scheme0主体程序" (C "pgm") ", 其形式为"
      (MB (Lines (split1 (Tt "(define") (: (Tt "(") :f_1) (_ :x (Mn "11")) $..h
                         (: (_ :x (: $1 $a_1)) (Tt ")")) (: :e_1 (Tt ")")))
                 (Ind 4 $..v)
                 (split1 (Tt "(define") (: (Tt "(") :f_n) (_ :x (: $n $1)) $..h
                         (: (_ :x (: $n $a_n)) (Tt ")")) (: :e_n (Tt ")")))))
      "以及程序的输入参数 (即其第一个函数" :f_1 "的参数) 的一个绑定时间分类" $tau_1 ".")
   (P "分析为" (C "pgm") "计算出一个同余的单变划分. 划分" :div "将函数名" :f "映射到绑定时间环境" $tau
      ", 其是绑定时间值的一个元组. 绑定时间环境" (&= $tau $tuple) "将变量" :x_j "映射到其绑定时间" $t_j "."
      (MB (Tab #:attr* '((columnspacing "0.6em")) "left center left center left"
               (list $t $in $BindingTime $= $SD)
               (list $tau $in $BTEnv $= (^ $BindingTime (Mo "*")))
               (list :div $in $Monodivision $= (&-> $FuncName $BTEnv)))))
   (P "我们在集合" $BindingTime "上施加序" (&< $S $D) ":"
      (MB (Iff (&<= $t $t^) (: (&= $t $S) (Mtext "&nbsp;或&nbsp;") (&= $t $t^))) "."))
   (P "也就是说, " (Q $<=) "的意思是" (Q "动态程度不高于") ". 这个序逐点地扩展到" $BTEnv "中的绑定时间环境和" $Monodivision
      "中的划分, 如下所示. 如果" :div_1 "没有将更多的变量分类为动态的, 那么划分" :div_1 "小于划分" :div_2
      ". 更确切地说, 对于绑定时间环境" (&= $tau $tuple) "和" (&= $tau^ $tuple^) ":"
      (MB (Iff (&<= $tuple $tuple^)
               (: (&<= $t_j (Msubsup $t $j $prime)) (Side "对于" (&in $j (setE $1 $..h $a))))) ",")
      "而对于划分"
      (MB (Iff (&<= :div_1 :div_2)
               (: (&<= (app :div_1 :f_k) (app :div_2 :f_k)) (Side "对于所有函数" :f_k))) "."))
   (P "分析所计算的划分" :div "应该尊重输入参数的给定分类" $tau_1 ". 因此, 如果根据" $tau_1 "输入参数" :x "是" $D ", 那么根据"
      (app :div :f_1) "它也必须是动态的. 对于" :div "的这个要求现在可以由不等式" (&>= (app :div :f_1) $tau_1) "来表达.")
   (P "在分析中, 我们需要找到" $BTEnv "或" $Monodivision "的两个或更多元素的最佳 (动态程度最低) 的共同描述. " $tau "和" $tau^ "的"
      (Em "最小上界") " (least upper bound, 常缩写为" (Em "lub") ") 记作" (&sqcup $tau $tau^) ", 它是同时大于等于" $tau "和" $tau^ "的最小的"
      (^ $tau (Mo "&Prime;")) ". 容易看出, 最小上界" (&sqcup $tau $tau^) "是至少和" $tau "以及" $tau^
      "一样动态的最小 (动态程度最低) 的绑定时间环境. 例如, "
      (&= (&sqcup (tu0 $S $S $D $D) (tu0 $S $D $S $D)) (tu0 $S $D $D $D)) ". 请将" $sqcup "与集合的并相比较: 两个集合"
      $A "和" $B "的并" (&cup $A $B) "是同时大于等于" $A "和" $B "的最小集合.")
   (SSec "5.2.1" "分析函数")
   (P "绑定时间分析的核心是下面定义的分析函数" $BTe "和" $BTv ". 第一个分析函数" $BTe "应用于表达式" :e "和绑定时间环境" $tau
      ", 结果" (&in (Be :e $tau) $SD) "是" :e "在绑定时间环境" $tau "中的绑定时间. 函数" $BTe "定义于" (FigRef "5.3") ".")
   ((Fig "5.3" "Scheme0的绑定时间分析函数" $BTe ".")
    (MB (&: (Be :e) (&-> $BTEnv $BindingTime)))
    (MB (Tab #:attr* '((columnspacing "0.8em") (rowspacing "0.6em")) "left center left"
             (list (Be :c $tau) $= $S)
             (list (Be :x_j $tau) $= (: $t_j (Side "其中" (&= $tau $tuple))))
             (list (Be (M "(if e_1 e_2 e_3)") $tau) $=
                   (&sqcup (Be :e_1 $tau) (Be :e_2 $tau) (Be :e_3 $tau)))
             (list (Be (M "(call f e_1 ... e_a)") $tau) $= (Lub $j $a (Be :e_j $tau)))
             (list (Be (M "(op e_1 ... e_a)") $tau) $= (Lub $j $a (Be :e_j $tau))))))
   (P $BTe "的定义可以解释如下. 常量" :c "的绑定时间总是静态的 (" $S "). 变量" :x_j "的绑定时间由绑定时间环境确定. 条件表达式"
      (C "(if e_1 e_2 e_3)") "的结果在所有子表达式都为静态时是静态的, 否则是动态的" -- "回忆一下, 最小上界" (&sqcup $D $S) "是" $D
      ". 注意, 如果条件是动态的, 那么结果就是动态的, 即便两个分支都是静态的. 函数应用和基本函数应用类似于条件表达式.")
   (P "第二个分析函数" $BTv "应用于表达式" :e ", 绑定时间环境" $tau ", 以及主体程序" (C "pgm") "中函数的名字" :g ". 结果"
      (&in (Bv :e $tau :g) $BTEnv) "是表达式" :e "中所有对于" :g "的调用的实参绑定时间的最小上界. 因此" (Bv :e $tau :g) "给出了"
      :g "在" :e "中的绑定时间上下文. 函数" $BTv "定义于" (FigRef "5.4") ".")
   ((Fig "5.4" "Scheme0的绑定时间传播函数" $BTv ".")
    (MB (&: (Bv :e) (&-> $BTEnv $FuncName $BTEnv)))
    (MB (Tab #:attr* '((columnspacing "0.8em 0.8em 1.5em") (rowspacing "0.6em")) "left center left left"
             (list (Bv :c $tau :g) $= $S...S "")
             (list (Bv :x_j $tau :g) $= $S...S "")
             (list (Bv (M "(if e_1 e_2 e_3)") $tau :g) $=
                   (&sqcup (Bv :e_1 $tau :g) (Bv :e_2 $tau :g) (Bv :e_3 $tau :g)) "")
             (list (Bv (M "(call f e_1 ... e_a)") $tau :g) $=
                   (&sqcup $t (tu0 (Be :e_1 $tau) $..h (Be :e_a $tau))) (Txt "若&nbsp;" (&= :f :g)))
             (list "" $= $t (Txt "若&nbsp;" (&!= :f :g)))
             (list "" "" (Txt "其中&nbsp;" (&= $t (Lub $j $a (Bv :e_j $tau :g)))) "")
             (list (Bv (M "(op e_1 ... e_a)") $tau :g) $= (Lub $j $a (Bv :e_j $tau :g)) ""))))
   (P "这个定义解释如下. 常量" :c "不包含对于函数" :g "的调用, 所以实参绑定时间的最小上界是" $S...S ", 即" $sqcup
      "的单位元. (请与一个数的集合之和相比较. 如果集合为空, 那么和为" $0 ", 即" $+ "的单位元.) 变量" :x_j "也不包含对于" :g
      "的调用. 条件表达式" (C "(if e_1 e_2 e_3)") "包含那些包含于" :e_1 ", " :e_2 "或" :e_3 "中的对于" :g "的调用. 函数调用"
      (C "(call f e_1 ... e_a)") "可能在子表达式" :e_j "中包含对于" :g "的调用. 而且, 如果" :f "是" :g
      ", 那么这个调用本身就是对于" :g "的, 于是我们必须使用第一个分析函数" $BTe "来找到实参表达式" (M "e_1 ... e_a")
      "的绑定时间. 最后, 基本函数应用只包含那些在子表达式" :e_j "中的对于" :g "的调用.")
   (SSec "5.2.2" "同余性要求")
   (P "现在我们可以用涉及" $BTv " (其又使用了" $BTe ") 的方程来表达同余性要求. 对于单变划分的同余性要求说的是: 如果存在函数" :g
      "的某个调用, 其第" $j "个实参表达式是动态的, 那么" :g "的第" $j "个参数必须被描述为动态的. 换言之, " :g "的第" $j
      "个参数的绑定时间必须大于等于" :g "的每个应用的第" $j "个实参表达式的绑定时间.")
   (P "函数" $BTv "被定义成使得" (Bv :e $tau :g) "大于等于 (至少一样动态) " :e "中函数" :g
      "的所有实参模式的绑定时间. 取这些值在程序中所有表达式上的最小上界, 就给出了" :g "的实参的同余的绑定时间. 因此, " :g
      "的绑定时间环境" (Div :g) "应该满足:"
      (MB (&= (Div :g) (Lub $i $n (Bv :e_i (Div :f_i) :g))))
      "其中" (M "f_1 ... f_n") "是程序" (C "pgm") "中的所有函数, 而" (M "e_1 ... e_n") "是相应的函数体. 将这个想法从" :g "扩展到所有函数" :f_k
      ", 我们得到, 如果划分" :div "求解了方程组"
      (MB (&= (Div :f_k) (Lub $i $n (Bv :e_i (Div :f_i) :f_k))) (Side "对于" (&= $k (&cm $1 $..h $n))) ",")
      "那么它就是同余的. 注意" :div "出现在方程的两侧. 由于" $BTe "和" $BTv
      "的定义方式, 这个方程组总是具有一个或更多的解. 下面我们展示如何计算最佳 (动态程度最低) 的那个.")
   (SSec "5.2.3" "找到最佳划分")
   (P "一般来说, 我们想要尽可能多的特化, 也就是尽可能多的静态表达式. 换言之, 我们对于尽可能小的划分感兴趣, "
      "所以我们的分析的目标是找到最小 (或者说动态程度最低) 的同余划分. 这个划分是上面所展示的方程的满足"
      (&>= (Div :f_1) $tau_1) " (即尊重输入分类" $tau_1 ") 的最小解.")
   (P "这个最小解可以从最小的划分"
      (MB (&= :div_0 (bra0 (&cm (&\|-> :f_1 $tau_1) (&\|-> :f_2 $S...S) $..h (&\|-> :f_n $S...S)))))
      "开始计算, 它将每个参数都分类为静态的, 除了目标函数" :f_1 "的绑定时间环境为" $tau_1 ". 为了可能地找到" (Div :f_k)
      "的一个新值, 我们对于所有的" (&in $k (setE $1 $..h $n)) "反复计算" (Lub $i $n (Bv :e_i (Div :f_i) :f_k))
      ". 如果新值大于旧值, 我们就更新" :div "并再次重新计算. 如果对于任何" $k "新值都不大于旧值, 我们就停止, 并且已经找到了同余性方程的最小解" :div
      ". (因为分析函数" $BTv "是单调的, 新值总是会大于等于旧值.)")
   (P "重新计算会终止, 因为" :div "的变化必然会将某个值的绑定时间从" $S "改变为" $D ", 而这只能发生有限多次.")
   (Sec "5.3" "添加注解")
   (P "对主体程序进行注解是表示由绑定时间分析找到的划分的一种方便的方式. 为此目的, 我们为Scheme0引入一种" (Em "双层句法")
      ". Nielson在 " (Cites 201) " 中深入研究了双层语言.")
   (SSec "5.3.1" "Scheme0的双层句法")
   (P "在双层句法中, 条件表达式, 函数调用和基本函数应用既有静态版本又有动态版本, 例如" (C "ifs") "和" (C "ifd") ", " (C "cars") "和" (C "card")
      ", 等等. 在部分求值期间, 静态表达式" :e "求值为某个" (Em "值") :v ", 而动态表达式求值为一个" (Em "剩余表达式") (^ :e $prime) ".")
   (P "而且, 函数定义或函数应用的参数列表被一分为二: 一个静态参数的列表和一个动态参数的列表. 常量总是静态的, 所以没有必要注解它们.")
   (P "新的构造" (C "(lift e)") "标记了出现在" (Em "动态上下文") "中的静态表达式" :e ". 在部分求值期间, 静态表达式" :e "求值为某个值" :v
      ", 但是如果它处于动态上下文之中, 那么它其实应该产生一个剩余" (Em "表达式") ". 这可以通过将" :v "变成常量表达式" (C "(quote v)")
      "来达成. " (C "lift") "标记告诉特化器去做这件事 " (Cites 187 227) ". 双层句法如" (FigRef "5.5") "所示. 非终结符"
      (Nt "Arglist") ", " (Nt "Constant") "和" (Nt "Op") "定义于" (FigRef "5.1") ".")
   ((Fig "5.5" "双层(带注解的)Scheme0表达式的句法.")
    (MB (Tab #:attr* grammar* "left center left left"
             (list (Nt "Expr") $::= (M "<Constant>") (Mtext "常量"))
             (list "" $\| (M "<Var>") (Mtext "变量"))
             (list "" $\| (M "(ifs <Expr> <Expr> <Expr>)") (Mtext "静态条件"))
             (list "" $\| (M "(ifd <Expr> <Expr> <Expr>)") (Mtext "动态条件"))
             (list "" $\| (M "(calls <FuncName> <SDArgs>)") (Mtext "静态函数应用"))
             (list "" $\| (M "(calld <FuncName> <SDArgs>)") (Mtext "动态函数应用"))
             (list "" $\| (M "(<Op>s <Expr> ... <Expr>)") (Mtext "静态基本应用"))
             (list "" $\| (M "(<Op>d <Expr> ... <Expr>)") (Mtext "动态基本应用"))
             (list "" $\| (M "(lift <Expr>)") (Mtext "提升静态表达式"))
             (list (Nt "SDArgs") $::= (M "(<Arglist>) (<Arglist>)") (Mtext "实参列表")))))
   (P "双层Scheme0程序若要是良形式的, 函数" :f "的每个应用都必须与" :f "的定义相符, 特别是在静态和动态参数的数目方面. "
      "这个要求对应于对单变划分的同余性要求.")
   (SSec "5.3.2" "从划分到注解")
   (P "设给定了划分" :div ", 考虑函数定义" (MB (M "(define (f x_1 ... x_a) e)") "."))
   (P "假定根据" :div ", " (M "x_{s1} ... x_{sm}") "是" :f "的静态参数, 而" (M "x_{d1} ... x_{dk}") "是动态参数. 相应的带注解的定义是:"
      (MB (split1 (Tt "(define") (Tt "(f")
                      (Ub (M "(x_{s1} ... x_{sm})") "静态")
                      (: (Ub (M "(x_{d1} ... x_{dk})") "动态") (Tt ")"))
                      (: (^ :e (It "ann")) (Tt ")")))))
   (P "体" (^ :e (It "ann")) "是" :e "的带注解的版本, 其按照如下方式得到. 考虑" :e "中的一个函数调用:"
      (MB (M "(call g e_1 ... e_a)"))
      "并假定根据" :div ", " (M "e_{s1} ... e_{sm}") "是" :g "的静态参数, 而" (M "e_{d1} ... e_{dk}")
      "是动态的那些. 我们必须将实参列表一分为二, 并且必须使该调用成为一个" (C "calls") "或者" (C "calld")
      ". 如果没有动态实参 (即如果" (&= $m $a) "且" (&= $k $0) "), 那么调用是静态的 (应该在特化期间被展开), 并被变换为"
      (MB (M "(calls g (e_{s1} ... e_{sa}) ())") ".")
      "如果存在动态实参 (即如果" (&< $m $a) "且" (&> $k $0) "), 那么调用是动态的 (不应该在特化期间被展开), 并被变换为"
      (MB (M "(calld g (e_{s1} ... e_{sm}) (e_{d1} ... e_{dk}))") "."))
   (P "这种对于调用的注解对应于" (SecRef "5.1") "的" (Q "转移压缩") "部分所提到的第二保守的调用展开 (或者说转移压缩) 策略. 在下面的"
      (SecRef "5.5") "中, 我们将讨论更宽松的展开技术. 注意, 对于单变划分" :div ", 很可能会发生这样的情况: 根据绑定时间分析, 实参表达式" :e_j
      "是静态的, 然而它处于动态实参列表之中, 因为根据划分" :div ", " :f "的第" $j "个参数是动态的.")
   (P "条件表达式和基本函数应用被标记为静态的还是动态的, 取决于其实参的绑定时间. 如果" :e_1 "是静态的, 那么条件表达式"
      (C "(if e_1 e_2 e_3)") "被注解为" (C "(ifs e_1 e_2 e_3)") ", 而如果" :e_1 "是动态的, 则被注解为" (C "(ifd e_1 e_2 e_3)")
      ". 如果所有的" :e_j "都是静态的, 那么基本函数应用" (C "(op e_1 ... e_a)") "被注解为" (C "(ops e_1 ... e_a)") ", 而如果某个" :e_j
      "是动态的, 则被注解为" (C "(opd e_1 ... e_a)") ".")
   (P "每个根据绑定时间分析为静态但是出现在动态上下文中的表达式" :e ", 都必须被标记为" (C "(lift e)") ". " (Em "动态上下文")
      "有: 动态实参列表, " (C "opd") "的实参列表, " (C "ifd") "的子表达式, 自身处于动态上下文中的" (C "ifs")
      "的分支, 目标函数的体, 以及具有至少一个动态参数的函数定义的体.")
   (P "正如之前所指出的, " (Em "多变绑定时间") "可以通过为每个函数造出足够多的版本来处理. 例如, 假定一个二元函数" :f
      "在一处只以静态实参" (tu0 $S $S) "被调用, 而在另一处以一个静态实参和一个动态实参" (tu0 $S $D) "被调用. 那么我们首先构造" :f "的两个版本"
      (_ :f (It "SS")) "和" (_ :f (It "SD")) ", 然后如上所述对程序进行注解. 因此, 处理多变绑定时间的一种简单方式是引入一个充分的绑定时间变体集合, "
      "然后应用本质上单变的注解过程. 下面所展示的特化算法可以用于这两种情形.")
   (Sec "5.4" "Scheme0的特化算法")
   (P "Scheme0特化器在下面的" (FigRef "5.6") "和" (FigRef "5.7") "中勾勒. 这个特化器和" (FigRef "4.7")
      "所展示的流程图特化器颇为相似, 我们鼓励读者在我们推进的过程中将这两者进行比较.")
   (SSec "5.4.1" "特化函数定义")
   (P (FigRef "5.6") "中的主函数" (C "specialize") "以带注解的主体程序" (C "program") "和第一个函数的静态参数的值的列表" :vs_0
      "为输入, 并返回一个特化的程序. 特化的程序是特化的函数定义的列表. 因为主体程序是带注解的, 所以不需要" (C "division") "参数.")
   (P "函数" (C "complete") "实现了特化循环. 和" (FigRef "4.7") "中的流程图特化器一样, " (C "pending") "保存着尚待特化的函数 (即程序点) 的集合, 而"
      (C "marked") "保存着已经特化过的函数. 当" (C "pending") "非空时, 函数" (C "complete") "反复地选取" (C "pending") "的一个成员"
      (C "(f . vs)") ", 然后构造一个被称为" (C "(f . vs)") "的新的特化的函数的定义, 其中" :f "是原来的函数名, 而" :vs
      "是其静态参数的值. 当" (C "pending") "变为空时, 返回特化的函数定义的列表. 这个列表对应于流程图特化器中的" (C "code") ".")
   ((Fig "5.6" "Scheme0特化算法的主循环.")
    (CB "(define (specialize program vs_0)
   let ((define (f_1 _ _ ) _ ) . _ ) = program
   in  (complete (list (f_1 :: vs_0)) () program)
)

(define (complete pending marked program)
   if pending 为空 then
      ()
   else
      let (f . vs) &isin; pending
      let (define (f (x_1...x_m) (x_{m+1}...x_a)) e) = (lookup f program)
      let (vs_1 ... vs_m) = vs
      let e_[vs] = (reduce e (x_1...x_m x_{m+1}...x_a) (vs_1...vs_m x_{m+1}...x_a))
      let newmarked  = marked &cup; {(f . vs)}
      let newpending = (pending &cup; (successors e_[vs])) \\ newmarked
      let newdef     = (list 'define (list (f . vs) x_{m+1}...x_a) e_[vs])
      in (newdef :: (complete newpending newmarked program))
)"))
   (P "辅助函数" (C "lookup") "和" (C "successors") " (图中没有展示) 类似于流程图特化器中的那些. 应用" (C "(lookup f program)") "在"
      (C "program") "中找到函数" :f "的定义, 而应用" (C "(successors e_[vs])") "找到表达式" :e_vs "中剩余调用的集合.")
   (P "构造特化的函数体" :e_vs "的函数" (C "reduce") "将在下一小节展示. 调用它时, 给出的是原来的函数的体" :e ", 可能出现在" :e
      "中的该函数的参数的列表" (C "(x_1 ... x_m x_{m+1} ... x_a)") ", 以及相应的值和表达式的列表" (C "(vs_1 ... vs_m x_{m+1} ... x_a)")
      ": 静态参数对应于值" :vs_j ", 而动态参数" :x_j "对应于平凡的表达式" :x_j ". (意图在于, 当" :e "被特化时, 动态参数归约为其自身.)")
   (P "注意, 特化器的函数本身是用Scheme0编写的, 但是带有句法糖, 例如" (C "if-then-else") ", " (C "let-in") ", 中缀cons "
      (Q (C "::")) ", " (C "case-of") ", 以及简单的模式匹配.")
   (SSec "5.4.2" "归约Scheme0表达式")
   (P "Scheme0特化器的核心是用于表达式的符号归约的函数" (C "reduce") ", 如下面的" (FigRef "5.7")
      "所示, 其中又使用了加了句法糖的Scheme0. 它部分地对应于那个大的" (C "case") "语句 (" (FigRef "4.7") "的第13–28行), 部分地对应于流程图特化器中用于表达式求值和归约的基本函数"
      (C "eval") "和" (C "reduce") ". 在Scheme0中没有语句, 只有表达式, 所以单独一个归约函数就足够了. 另一方面, 归约现在更加复杂了, 主要是因为函数调用的存在.")
   (P "函数" (C "reduce") "以一个带注解的Scheme0表达式" :e ", 可能出现在" :e "中的变量的列表" (&= (Tt "vn") (M "(y_1 ... y_k)"))
      ", 以及相应的变量值的列表" (&= (Tt "vv") (M "(v_1 ... v_k)")) "为实参. 根据" :e "是静态的还是动态的, 函数" (C "reduce")
      "要么返回一个值 (数字或S-表达式), 要么返回一个归约后的剩余表达式.")
   (P (C "vn") "和" (C "vv") "一起构成了特化环境, 其将" :y_j "映射到" :v_j ". 这里的" :v_j
      "是一个值 (数字或S-表达式) 还是一个Scheme0表达式, 取决于" :y_j "是静态的还是动态的. 动态变量" :y "通常会被映射到其自身: 表达式" :y
      ". 在流程图特化器中, 环境" (C "vs") "仅映射静态变量, 因此只对应于" (C "vn") "和" (C "vv") "的静态部分.")
   ((Fig "5.7" "Scheme0表达式的归约.")
    (P "环境由可能出现在" :e "中的变量的名字的列表" (&= (Tt "vn") (M "(y_1 ... y_k)")) "和相应的值的列表"
       (&= (Tt "vv") (M "(v_1 ... v_k)")) "表示.")
    (CB "(define (reduce e vn vv)
   case e of
      number n@22@=> n
      (quote c)@22@=> c
      y_j@22@=> v_j 其中 (y_1 ... y_j ... y_k) = vn
@34@(v_1 ... v_j ... v_k) = vv
      (ifs e_1 e_2 e_3)@22@=> if (reduce e_1 vn vv)
@25@then (reduce e_2 vn vv)
@25@else (reduce e_3 vn vv)
      (ifd e_1 e_2 e_3)@22@=> (list 'if (reduce e_1 vn vv)
@35@(reduce e_2 vn vv)
@35@(reduce e_3 vn vv))
      (calls f (e_1 ... e_m) (e_{m+1} ... e_a)) =>
@25@(reduce e_[f] (x_1 ... x_a) (e'_1 ... e'_a))
@25@其中 e'_j = (reduce e_j vn vv) 对于 j = 1,...,a
@31@(define (f (x_1...x_m) (x_{m+1}...x_a)) e_[f])
@39@= (lookup f program)
      (calld f (e_1 ... e_m) (e_{m+1} ... e_a)) =>
@25@(list 'call (f :: (e'_1 ... e'_m)) e'_{m+1} ... e'_a)
@25@其中 e'_j = (reduce e_j vn vv) 对于 j = 1,...,a
      (ops e_1 ... e_a)@22@=> (op (reduce e_1 vn vv) ... (reduce e_a vn vv))
      (opd e_1 ... e_a)@22@=> (list 'op (reduce e_1 vn vv) ...
@35@(reduce e_a vn vv))
      (lift e)@22@=> (list 'quote (reduce e vn vv)))"))
   (P "函数" (C "reduce") "的各个情形可以解释如下. 数字或常量是静态的, 并归约为值. 变量" :y_j "归约为在" (C "vv") "中找到的值或表达式" :v_j
      ". 静态" (C "ifs") "的条件表达式" :e_1 "必须是静态的, 并归约为值. 根据这个值, 整个" (C "ifs") "归约为其" (C "then") "或" (C "else")
      "分支的归约. 动态的" (C "ifd") "归约为一个" (C "if") "表达式.")
   (P "静态函数调用 (" (C "calls") ") 的归约是通过在一个将函数的参数绑定到归约后的实参表达式的环境中归约被调用函数的体来进行的. "
      "这相当于展开该调用. 如果函数体归约为值, 那么结果是值, 否则是剩余表达式. 注意, 对于到目前为止所使用的调用注解策略, " (C "calls")
      "的动态实参列表" (C "(e_{m+1} ... e_a)") "总是空的. 在下面的" (SecRef "5.5") "中, 情况将不再如此.")
   (P "动态函数调用 (" (C "calld") ") 归约为对于新的特化的函数" (C "(f . vs)") "的调用" (C "(call (f . vs) ...)")
      ". 剩余调用的实参是归约后的动态实参表达式, 而" :vs "是静态实参表达式的值的列表.")
   (P "静态基本函数" (C "ops") "的应用归约为将" :op "应用于其 (必然是静态的) 实参表达式的值的结果. 动态基本函数" (C "opd")
      "的应用归约为一个基本函数应用, 其实参是归约后的实参表达式.")
   (P "表达式" (C "(lift e)") "归约为常量表达式" (C "(quote v)") ", 其中" :v "是表达式" :e "的值.")
   (SSec "5.4.3" "特化器的自应用")
   (Hd "有界静态变化的值")
   (P (FigRef "5.6") "所展示的Scheme0特化器具有和" (SecRef "4") "中的流程图特化器相同的缺点: 当自应用时, 它会产生非常糟糕的结果. "
      "原因和之前是一样的. 假定我们特化函数" (C "specialize") ", 其中" (C "program") "是静态的, 而" :vs_0 "是动态的. 那么在函数" (C "complete")
      "中, 参数" (C "pending") "是动态的, 而因为" (C "(lookup f program)") "中的实参" :f "来自于" (C "pending")
      ", 查找的结果也是动态的. 但是这样的话, 要被归约的表达式" :e "也是动态的, 所以函数" (C "reduce") "不能在特化时分解" :e ".")
   (P "例如, 如果我们试图通过相对于解释器" (C "int") "特化特化器来生成一个编译器, 那么表达式" :e "将会是" (C "int")
      "的子表达式. 因此, 解释器不会被这个过程所分解, 生成的编译器将会包含整个未经修改的解释器, 而编译将只不过是以一般的部分求值进行"
      -- "这显然是一个不令人满意的结果.")
   (P "这个问题的解决方案是" (Q "窍门") ", 与用于流程图特化器的完全一样. 我们必须编写并展开" (C "lookup") "以得到一个绑定时间改进, 利用实参" :f
      "具有有界静态变化这一事实 (参见" (SecRef "4.8.3") "). 也就是说, " :f "的值必然是" (C "program") "中有限多个函数名" (C "fv") "之一, 而"
      (C "program") "是静态的. " (FigRef "5.8") "展示了如何在Scheme0中得到这个效果. 这个解决方案要比流程图语言中的稍微复杂一些.")
   ((Fig "5.8" "Scheme0特化算法的可自应用版本.")
    (CB "(define (specialize program vs_0)
   let ((define (f_1 _ _ ) _ ) . _ ) = program
   in  (complete (list (f_1 :: vs_0)) () program)
)

(define (complete pending marked program)
   if pending 为空 then
      ()
   else
      let (f . vs) &isin; pending
      in (generate f vs program pending marked program)
)

(define (generate f vs defs pending marked program)
   if defs = () then
      (error-undefined-function f)
   else
      let ((define (fv (x_1...x_m) (x_{m+1}...x_a)) e) . restdefs) = defs
      let (vs_1 ... vs_m) = vs
      in
      if f = fv then
         let e_[vs] = (reduce e (x_1...x_m x_{m+1}...x_a)(vs_1...vs_m x_{m+1}...x_a))
         let newmarked  = marked &cup; {(f . vs)}
         let newpending = (pending &cup; (successors e_[vs])) \\ newmarked
         let newdef = (list 'define (list (f . vs) x_{m+1}...x_a) e_[vs])
         in (newdef :: (complete newpending newmarked program))
      else
         (generate f vs restdefs pending marked program)
)"))
   (P "新的函数" (C "generate") "服务于与旧的" (C "complete") "中以对" (C "lookup") "的调用开头的那个部分相同的目的.")
   (P "再次假定我们特化函数" (C "specialize") ", 其中" (C "program") "是静态的, 而" :vs_0 "是动态的. 那么在函数" (C "generate") "中, 参数"
      (C "program") "和" (C "defs") "是静态的, 从" (C "defs") "中提取的表达式" :e "也是如此. 因此" (Em "现在") "函数" (C "reduce") "的" :e
      "参数也是静态的, 所以" (C "reduce") "可以分解" :e ", 而特化特化器的结果将会好得多.")
   (P "在某种意义上, 旧的" (C "complete") "函数中依赖于" (C "lookup") "的结果的那个部分被移入到了" (C "lookup") "的体中 (给出了函数"
      (C "generate") "). 这个变换可以被理解为变换到" (Em "延续传递风格") "的一个特殊情形. 这个变换在最早的那个可自应用的部分求值器中就已经使用了 "
      (Cites 135) ", 但是以延续来理解则是更近的事 " (Cites 56 139) ".")
   (Hd "分离静态和动态数据")
   (P "同样值得注意的是, 将" (C "reduce") "的环境拆分成一个变量列表" (C "vn") "和一个值列表" (C "vv")
      "对于特化器的自应用非常有益. 也就是说, 当相对于已知的主体程序但未知的输入特化特化器 (因而特化" (C "reduce") "函数) 时, " (C "vn")
      "将会是静态的, 而" (C "vv") "将会是动态的. 如果将这两个列表合并成一个, 那么得到的列表就会是动态的, 因为我们目前还不处理部分静态的结构 (见"
      (SecRef "15.4") ").")
   (P "当相对于解释器特化特化器 (以得到编译器) 时, 这意味着解释器中所使用的变量名仍然会存在于编译器之中. 在编译期间, "
      "对源程序的句法分析将会通过解释解释器的句法分析来进行. 特别地, 编译器并不是仅仅访问源程序的一个成分, 而是会在一个解释器数据结构的列表中进行查找, "
      "以找到对应于某个解释器变量的数据结构.")
   (Hd "绑定时间改进")
   (P "上面所讨论的两个绑定时间改进的使用绝不局限于部分求值器的自应用. 事实上, 它们已被证明在许多其他上下文中也非常有用, "
      "例如解释器, 模式匹配器等的特化. 编写可自应用的部分求值器的挑战在于, 人们不仅必须意识到部分求值器做" (Em "什么") ", 还必须意识到它"
      (Em "如何") "去做.")
   (Sec "5.5" "即时调用展开")
   (P "到目前为止, 我们只做了最少的即时 (在特化期间的) 调用展开. 也就是说, 我们仅展开没有动态实参的调用. "
      "更多的展开常常是可取的, 例如" (FigRef "5.2") "中的第一个剩余程序就证明了这一点. 为了即时地做更多的展开, 人们需要一个" (Em "展开策略")
      ". 这样的策略必须 (1) 避免无限展开, 并且 (2) 避免代码和计算的重复, 而仍然消除尽可能多的调用.")
   (SSec "5.5.1" "避免无限展开")
   (P "为了避免无限展开, 策略可以仅在某个静态实参的值在一个良基序中变得更小 (或者所有实参都是静态的) 时才展开递归调用. "
      "那么展开必然会在有限多步内停止, 除非存在一个潜在的" (Em "无限静态循环") ": 不涉及任何动态测试的循环. Sestoft使用了这个策略 " (Cites 246) ".")
   (P "在Scheme0特化器中, 我们使用一个简单的策略, 其类似于流程图" (C "mix") "中所使用的转移压缩策略, 即恰好当调用不处于动态条件表达式的分支之中时才展开它. "
      "因此, 动态条件表达式的分支中的调用被设为动态的 (" (C "calld") "), 而所有其他的调用都被设为静态的 (" (C "calls")
      "). 只要主体程序不包含无限静态循环, 这个策略就保证了有限的展开.")
   (P "考虑来自" (FigRef "5.2") "的" (C "append") "函数, 并换换花样, 设" (C "ys") "是静态的而" (C "xs") "是动态的. 现在, 带注解的程序是:"
      (CodeB "(define (app (ys) (xs))
   (ifd (null?d xs)
        (lift ys)
        (consd (card xs) (calld app (ys) ((cdrd xs))))))"))
   (P "条件" (C "(null? xs)") "现在变成动态的, 所以对于" (C "app") "的递归调用出现在动态条件表达式 (" (C "ifd") ") 的分支之中, 因而必须被设为动态的 ("
      (C "calld") "). 它不会被展开, 而这是有充分理由的: 展开不会被静态条件表达式所停止.")
   (P "这个策略保证了, 仅当两次展开之间没有经过动态条件表达式时, 一个函数才会被展开两次. 然而, 一个" (Q "无害的")
      "调用, 例如仅仅碰巧处于动态条件表达式的分支之中的非递归调用, 也不会被展开. 因此, 我们的策略避免了无限展开, 但是比必要的稍微保守了一些.")
   (SSec "5.5.2" "避免代码和计算的重复")
   (P "展开策略也必须避免代码和计算的" (Em "重复") ", 所以我们需要精化我们的策略. 回忆一下, 当展开调用"
      (C "(calls (f (...) (...e_j...)))") "时, 动态实参表达式" :e_j "的归约形式被代入函数" :f "的归约后的体中相应的动态变量" :x_j
      ". 因此, 如果变量" :x_j "在" :f "的归约后的体中出现数次, 那么重复就会发生. 在这种情形下, 我们将说" :e_j "是" (Em "可重复的") ".")
   (P :x_j "在归约后的函数体中的出现次数可以通过分析带注解的Scheme0程序来" (Em "近似") ". 例如, " :x_j "在" (C "(consd x_j x_j)")
      "的归约形式中出现两次, 在" (C "(ifd ... x_j x_j)") "的归约形式中也出现两次, 因为这些动态表达式归约为其自身. 对于其他表达式中的" :x_j
      "的出现进行计数是类似的, 但有一个例外: 静态条件表达式归约为恰好其中一个分支, 所以在"
      (CB "(ifs ...
     (... x_j ...)
     (... x_j ...))")
      "的归约形式中" :x_j "仅出现一次. 对于静态条件表达式, 取各分支中出现次数的最大值 (而不是和) 是安全的. 因此, 我们可以在对程序进行注解时通过一个分析来近似"
      :x_j "的出现次数.")
   (P "代码重复有时会导致计算重复. 在这个例子中, 一个非常适度的代码重复给出了指数级的计算重复:"
      (CodeB "(define (f n) (if (= n 0) 1 (g (f (- n 1)))))
(define (g m) (+ m m))")
      "对于" :g "的调用的展开会给出:"
      (CodeB "(define (f n) (if (= n 0) 1 (+ (f (- n 1)) (f (- n 1)))))")
      "展开后的程序具有对于" :n "而言指数级的运行时间, 而原来的程序则具有线性的运行时间.")
   (P "当" :x_j "在动态条件表达式的两个分支中(各)出现(一次)时, 就会发生没有计算重复的代码重复.")
   (SSec "5.5.3" "展开和副作用")
   (P "Scheme0不允许" (Em "副作用") ", 例如增加一个全局变量" :X ", 或者向打印机输出一条消息. 然而, 为了完整起见应该指出, "
      "副作用会给展开带来新的问题, 因为副作用永远不应该被" (Em "重复") ", " (Em "重排") "或" (Em "丢弃") ".")
   (P "设想一个调用" (C "(call g e_1)") ", 其中(动态的)实参表达式" :e_1 "具有副作用. 首先, 如果相应的形式参数在" :g
      "中出现两次, 那么展开这个调用可能会重复" :e_1 ". 其次, 展开可能会重排副作用, 因为它推迟了对于" :e_1 "的求值. 第三, 如果形式参数没有出现在" :g
      "的所有分支之中, 那么展开可能会丢弃" :e_1 ".")
   (P "即便没有副作用, 展开也可能会改变程序的终止性质, 因为它可能会丢弃一个其求值不会终止的实参表达式.")
   (SSec "5.5.4" "协助展开的程序变换")
   (P "到目前为止, 展开策略被描述为一个决定哪些调用要展开的过程, 并且我们已经看到必须将许多问题纳入考虑. "
      "为了简化展开策略并改进展开的结果, 人们可以在特化之前自动地变换主体程序. 部分求值器Similix (" (SecRef "10") ") 就是这么做的.")
   (Hd "插入let表达式")
   (P "为每个可重复的变量自动引入一个" (C "let") "绑定, 使得可以将代码重复的问题与有限调用展开的问题分离开来. 考虑来自" (SecRef "5.5.2")
      "的例子程序. 插入" (C "let") "绑定会给出"
      (CodeB "(define (f n) (let (x n) (if (= x 0) 1 (g (f (- x 1))))))
(define (g m) (let (y m) (+ y y)))")
      "现在展开策略根本不需要关心代码重复, 而只需要保证有限的展开. 展开对于" :g "的调用不可能导致无限展开, 而我们得到"
      (CodeB "(define (f n)
        (let (x n) (if (= x 0) 1 (let (y (f (- x 1))) (+ y y)))))")
      "这比上面的结果要好得多, 尽管外层的" (C "let") "绑定是多余的. 对于具有多于一个参数的函数, 只需要为可重复的实参插入" (C "let") ".")
   (P "而且, 在严格的语言中, " (C "let") "表达式提供了一种避免重排和丢弃具有副作用的计算的简单方式. 部分求值器Similix在程序特化之前插入"
      (C "let") "表达式, 以将无限展开的问题与重复, 重排和丢弃的问题分离开来.")
   (Hd "插入函数调用")
   (P "到目前为止, 特化的程序点是由" (Em "存在于主体程序中") "的程序点 (标号或函数名) 和静态数据值构成的序对. Similix将每个动态条件表达式"
      (C "(ifd ...)") "替换为对于一个新函数" :f "的调用, 其定义" (C "(define (f ...) (ifd ...))") "被添加到主体程序之中. " :f "的参数是"
      (C "(ifd ...)") "的自由变量. 插入的调用被注解为动态的以出现在剩余程序之中, 而" (Em "所有") "其他的调用都被展开. 这个策略是"
      (SecRef "4") "的压缩策略和" (SecRef "5.5.1") "的Scheme0策略的一个微小变体, 并且其终止性质是相同的: "
      "仅当主体程序包含无限静态循环时, 展开才会无限地循环.")
   (P "将展开的切割点" (Q "移动") "到动态条件表达式处, 在许多实际应用中减少了代码重复. 作为例子, 设函数" :f "具有静态参数" :x
      " (可能的值为2和3) 和动态参数" :y "."
      (CodeB "(define (f x y) (+d (*s x x) (ifd (=d y 0) 1 (calld g y))))")
      "Scheme0策略会重复条件表达式, 并给出特化的函数"
      (CodeB "(define (f-2 y) (+ 4 (if (= y 0) 1 (call g y))))
(define (f-3 y) (+ 9 (if (= y 0) 1 (call g y))))")
      "我们可以转而引入一个新函数" :h ", 并将主体程序变换为:"
      (CodeB "(define (f x y) (+d (*s x x) (calld h y)))
(define (h y) (ifd (=d y 0) 1 (calls g y)))")
      "它部分求值为:"
      (CodeB "(define (f-2 y) (+ 4 (call h y)))
(define (f-3 y) (+ 9 (call h y)))")
      "其中条件表达式没有被重复.")
   (P "来自" (SecRef "4") "的压缩策略倾向于重复条件表达式, 因为展开的切割点处于分支之中, 而不是在条件表达式" (Em "之前") ". 例如, 见"
      (FigRef "4.5") "中的剩余程序.")
   (SSec "5.5.5" "无害的重复")
   (P "考虑展开调用" (C "(calls (f (...) (...e_j...)))") ", 其中" :e_j "是可重复的. 如果" :e_j "的归约形式" :e_j^
      "只是一个变量, 那么重复就是" (Em "无害的") ". 将一个变量代换为另一个变量既不会使得到的表达式更大, 也不会使其求值代价更高. "
      "因此, 在注解调用之前, 我们想要检测" :e_j^ "何时" (Em "必然") "是一个变量. 不幸的是, 我们只能检测它何时" (Em "不可能") "是一个变量.")
   (P "令" :e_j "是一个动态表达式. 如果" :e_j "不是变量, 那么其归约形式" :e_j^ "也不会是变量. 当" :e_j "是变量" :w "时, " :e_j^
      "并不一定是变量, 因为" :w "可能会 (由一个被展开的调用) 被绑定到一个非变量的动态表达式:"
      (CodeB "(define (f () (v)) (calls g () ((consd v v))))
(define (g () (w)) (calls h () (w)))
(define (h () (z)) (consd z z))")
      "这里" :w "将会被绑定到剩余表达式" (C "(consd v v)") "; 展开对于" :h "的调用会重复那个表达式.")
   (P "在注解调用之前, 我们不能检测" :e_j "何时" (Em "必然") "归约为变量. 然而, 在特化期间, 我们可以容易地检测" :e_j
      "的归约形式是否是变量. 这暗示了一个不需要插入" (C "let") "的调用展开策略, 其工作分为两个阶段: 在注解期间, 以及在特化期间.")
   (SSec "5.5.6" "一个两阶段的调用展开策略")
   (P "当注解程序时, 我们对动态变量的出现进行计数, 然后按照如下方式注解函数调用. 如果调用没有动态实参, 或者如果它不处于动态条件表达式的分支之中, "
      "并且其所有可重复的动态实参都" (Em "是") "变量, 那么它就被设为静态的 (" (C "calls") "). 在所有其他情形下, 调用被设为动态的 (" (C "calld")
      "), 也就是说, 如果它具有动态实参, 并且要么出现在动态条件表达式的分支之中, 要么具有可重复的非变量动态实参.")
   (P "当特化程序时, 动态调用永远不会被展开. 这足以避免无限展开 (忽略无限静态循环). 为了避免代码重复, 如果静态调用的所有可重复的动态实参表达式都"
      (Em "归约") "为变量, 那么它就可以被展开. 对于没有动态实参的静态调用, 这个要求平凡地得到满足, 所以它总是会被展开.")
   (P "注意, 静态调用的含义已经改变了: 静态调用" (Em "可能") "会但并不一定会被展开. 因此, 两阶段的调用展开策略需要对特化器中的" (C "reduce")
      "函数作出修改. " (C "calls") "情形必须检查每个动态实参表达式要么不是可重复的, 要么归约为变量. 必要的修改如" (FigRef "5.9")
      "所示. 注意, 与之前呈现的那些相反, 这个展开策略部分地但并不完全由注解所引导. 因此, 这个策略结合了在线和离线的技术 (见" (SecRef "4.4.7")
      "和" (SecRef "7") ").")
   ((Fig "5.9" "带有在线" (Q "变量测试") "的即时调用展开.")
    (CB "case e of
     &vellip;
   (calls f (e_1 ... e_m) (e_{m+1} ... e_a)) =>
            let e'_j = (reduce e_j vn vv)  对于 j = 1,...,a
            let (define (f (x_1...x_m) (x_{m+1}...x_a)) e_[f])
                        = (lookup f program)
            in if e'_j 是变量或者 x_j 不是可重复的, j = m+1,...,a
               then (reduce e_[f] (x_1 ... x_a) (e'_1 ... e'_a))
               else (list 'call (f :: (e'_1 ... e'_m)) e'_{m+1} ... e'_a)
     &vellip;"))
   (Sec "5.6" "实现")
   (P "附录" (hash-link "sec-" "A" "A") "给出了使用本章到目前为止所描述的想法的Scheme0特化器的一个实现. 该实现包括单变和多变的绑定时间分析, 注解, 以及特化器.")
   (P "该实现可以以电子方式 (通过Internet) 从" (C "ftp.diku.dk") "以匿名ftp获取, 文件为" (C "pub/diku/dists/jones-book/Scheme0.tar.Z") ".")
   (P "在Unix系统上, 按照如下步骤进行:"
      (Ol (Li "在你的终端上键入" (Q (C "ftp ftp.diku.dk")) ".")
          (Li "对于" (Q (C "Name (freja.diku.dk:...):")) ", 键入" (Q (C "ftp")) "作为回应.")
          (Li "对于" (Q (C "Password:")) ", 键入你自己的电子邮件地址作为回应.")
          (Li "键入" (Q (C "binary")) ".")
          (Li "键入" (Q (C "cd pub/diku/dists/jones-book")) ".")
          (Li "键入" (Q (C "get Scheme0.tar.Z")) "以获取打包的Scheme0文件.")
          (Li "键入" (Q (C "bye")) "以终止ftp会话.")
          (Li "键入" (Q (C "zcat Scheme0.tar.Z | tar xf -")) "以解包文件.")))
   (Sec "5.7" "使用类型规则进行绑定时间检查")
   (P (SecRef "5.2") "将绑定时间分析呈现为主体程序在抽象值域" $SD "上的一种解释. 本节将" (Em "类型推断") "规则 (见" (SecRef "2.2.2")
      ") 的概念应用于带注解的(双层)Scheme0表达式. 类型推断规则可以立即用于" (Em "检查") "绑定时间注解的正确性. 在" (SecRef "8")
      "中, 我们会展示如何使用这样的规则来" (Em "推断") "绑定时间注解. 类型推断方法可以有益地用于绑定时间分析, 特别是对于诸如lambda演算这样比Scheme0更强大的语言.")
   (P "双层Scheme0的绑定时间检查规则的集合如" (FigRef "5.10") "所示. " (Em "判断") (J :e $t) "断言, 给定" :e
      "中的变量具有由环境" $tau "所确定的绑定时间, 表达式" :e "的注解是" (Em "一致的") ", 并且其绑定时间是" $t ".")
   ((Fig "5.10" "带注解的Scheme0的绑定时间检查规则.")
    (P "在判断" (J :e $t) "中, 参数" $tau "是绑定时间环境, " :e "是双层Scheme0表达式, 而" (&in $t $SD) "是" :e "在绑定时间环境" $tau "中的绑定时间.")
    (MB (Tab #:attr* '((rowspacing "1em")) "center"
             (list (J :c $S))
             (list (J :x $t #:env (: $tau (bra0 (&\|-> :x $t)))))
             (list (Rule #f (Prem :e_1 :e_a $S) (J (M "(ops e_1 ... e_a)") $S)))
             (list (Rule #f (Prem :e_1 :e_a $D) (J (M "(opd e_1 ... e_a)") $D)))
             (list (Rule #f (J :e_1 $S) (J :e_2 $t) (J :e_3 $t) (J (M "(ifs e_1 e_2 e_3)") $t)))
             (list (Rule #f (J :e_1 $D) (J :e_2 $D) (J :e_3 $D) (J (M "(ifd e_1 e_2 e_3)") $D)))
             (list (Rule #f (Prem :e_1 :e_a $S) (J (M "(calls f (e_1 ... e_a) ())") $S)))
             (list (Rule #f (Prem :e_1 :e_m $S) (Prem :e_m+1 :e_a $D) (&< $m $a)
                 (J (M "(calls f (e_1 ... e_m) (e_{m+1} ... e_a))") $D)))
             (list (Rule #f (Prem :e_1 :e_m $S) (Prem :e_m+1 :e_a $D) (&< $m $a)
                 (J (M "(calld f (e_1 ... e_m) (e_{m+1} ... e_a))") $D)))
             (list (Rule #f (J :e $S) (J (M "(lift e)") $D))))))
   (P "这些规则可以按照如下方式来读. 常量" :c "在任何绑定时间环境中都是静态的. 如果环境将" :x "映射到" $t ", 那么变量" :x "具有绑定时间" $t
      ". 静态基本函数" (C "ops") "的应用必须具有静态的实参, 并且其结果是静态的. 动态基本函数" (C "opd")
      "的应用必须具有动态的实参, 并且其结果是动态的. 静态条件表达式" (C "ifs") "必须具有静态的第一个实参" :e_1 ", 其两个分支必须具有相同的绑定时间" $t
      ", 并且这就是结果的绑定时间. 动态条件表达式" (C "ifd") "的所有三个子表达式必须都是动态的, 并且其结果是动态的. "
      "没有动态实参的函数调用的结果是静态的. 具有动态实参的函数调用的结果是动态的. 最后, 如果表达式" :e "的结果是静态的, 那么" (C "(lift e)")
      "的结果是动态的.")
   (P "带注解的Scheme0程序" (C "(def_1 ... def_n)") "的检查是通过按照如下方式检查每个函数定义" (_ (Tt "def") $i) "来进行的. 假定定义具有如下形式:"
      (MB (M "(define (f (x_1 ... x_m) (x_{m+1} ... x_a)) e)") ".")
      "两个参数列表表明相关的绑定时间环境是"
      (&= $tau (bra0 (&cm (&\|-> :x_1 $S) $..h (&\|-> :x_m $S) (&\|-> :x_m+1 $D) $..h (&\|-> :x_a $D))))
      ". 那么我们必须检查" (J :e $t) ", 其中如果函数没有动态参数 (即如果" (&= $m $a) "), 那么" (&= $t $S)
      ", 而如果它具有动态参数 (即如果" (&< $m $a) "), 那么" (&= $t $D) ".")
   (P "与双层Scheme0程序的良形式性要求一起, 这足以保证绑定时间安全性. 如果带注解的主体程序相对于这些规则是正确的, 那么特化器就不会失败: "
      "它永远不会试图将1加到一个剩余表达式上, 或者将值 (例如数据结构) 误认为表达式. 然而, 特化器很可能会循环, "
      "试图产生一个无限的剩余程序, 或者无限次地展开一个函数. 对于特化器安全性的这个" (Em "有限性") "方面的处理将在" (SecRef "14") "中讨论.")
   (Sec "5.8" "构造生成扩展")
   (P "设给定了Scheme0程序" (C "pgm") ", 并令" (C "pgma") "是" (C "pgm") "的一个双层(带注解的)版本, 其第一个参数是静态的, 而第二个参数是动态的. "
      (C "pgma") "的" (Em "生成扩展") "是一个程序" (C "pgmgen") ", 使得对于所有的输入" (C "in1") "和" (C "in2") "都有"
      (MB (&= (Run1 (Run1 (Tt "pgmgen") #f :in1) #f :in2) (Run (Tt "pgm") #f :in1 :in2)) ".")
      "也就是说, 将" (C "pgmgen") "应用于实参" (C "in1") "的结果是" (C "pgm") "的一个特化于其第一个参数的值" (C "in1") "的版本.")
   (P "正如在" (SecRef "1.5.3") "中所见, 程序" (C "pgmgen") "可以由" (C "cogen") "或" (C "mix") "生成:"
      (MB (&= (Tt "pgmgen") (Run1 :cogen #f (Tt "pgma")) (Run :mix #f :mix (Tt "pgma"))) "."))
   (P "Sergei Romanenko注意到, 机器生成的" (C "cogen") "包含一个相当自然的函数" (C "gex") ", 如" (FigRef "5.11") "所示, 它将" (C "pgma")
      "的双层Scheme0表达式变换为" (C "pgmgen") "中的Scheme0表达式 " (Cites '(227 "第460页")) ".")
   (P "Holst和Launchbury提出, 对于强类型语言, 手工编写" (C "cogen") " (包括" (C "gex")
      ") 要比通过部分求值生成它更容易, 因为类型使得自应用更加复杂 (见" (SecRef "11.7") "和 " (Cites 69 169) ").")
   ((Fig "5.11" "构造生成扩展.")
    (CB "(define (gex e)
   case e of
      number n@22@=> n
      (quote c)@22@=> (list 'quote c)
      variable y@22@=> y
      (ifs e_1 e_2 e_3)@22@=> (list 'if e_1 (gex e_2) (gex e_3))
      (ifd e_1 e_2 e_3)@22@=> (list 'list ''if (gex e_1) (gex e_2) (gex e_3))
      (calls f (e_1 ... e_m) (e_{m+1} ... e_a)) =>
@25@(list 'call f e_1 ... e_m (gex e_{m+1}) ... (gex e_a))
      (calld f (e_1 ... e_m) (e_{m+1} ... e_a)) =>
@25@(list 'list ''call (list 'quote f)
@31@(list 'quote e_1) ... (list 'quote e_m)
@31@(gex e_{m+1}) ... (gex e_a))
      (ops e_1 ... e_a)@22@=> (list op e_1 ... e_a)
      (opd e_1 ... e_a)@22@=> (list 'list (list 'quote op)(gex e_1)...(gex e_a))
      (lift e)@22@=> (list 'list ''quote e)
)"))
   (Sec "5.9" "练习")
   ((Ex "5.1")
    "特化Scheme0函数" (C "power") ", 其中" :x "是动态的而" :n "是静态的:"
    (CodeB "(define (power x n)
  (if (= n 0)
      1
      (* x (power x (- n 1)))))")
    (Ol (Li "按照" (SecRef "5.2") "所描述的那样进行绑定时间分析, 并相应地注解程序.")
        (Li "相对于" (C "n = 3") "手工完成特化.")))
   ((Ex "5.2")
    "对Ackermann函数" (C "ack") "进行部分求值, 其中" :m "是静态的而" :n "是动态的:"
    (CodeB "(define (ack m n)
  (if (= m 0)
      (+ n 1)
      (if (= n 0)
          (ack (- m 1) 1)
          (ack (- m 1) (ack m (- n 1))))))")
    (Ol (Li "按照" (SecRef "5.2") "所描述的那样进行绑定时间分析, 并相应地注解程序.")
        (Li "以" (C "m = 2") "手工完成特化 (不做调用展开).")
        (Li "一个合理的调用展开策略将如何导致比第2步中所生成的更好的剩余程序? 从Ackermann函数开始, 讨论(至少)两种不同的展开策略. "
            "选择一个策略, 并再次以" (C "m = 2") "特化" (C "ack") ".")
        (Li "设你想要在" :m "为动态而" :n "为静态的情况下特化" (C "ack") ". 解释为什么单变绑定时间分析给出了一个不必要地糟糕的结果, 并勾勒这个问题的一个自动的解决方案.")))
   ))
