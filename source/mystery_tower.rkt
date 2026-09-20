#lang racket
(provide thunk:mystery_tower.html)
(require SMathML)
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (CTable
      (Tr (Td x) ...)
      ...))))
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
;; 作者-年份式引用, 例如 (BibRef "smith82" "Smith 82"); 不叫Cite, 以免遮蔽SMathML的<cite>
(define (BibRef id . text) (apply Href (string-append "#ref-" id) text))
(define (Cites . x*)
  (apply Span
         (append (list "[")
                 (add-between x* ", ")
                 (list "]"))))
(define (BibItem id label . html*)
  (keyword-apply Li '(#:attr*) `(((id ,(string-append "ref-" id))))
                 (cons (string-append "[" label "] ") html*)))
(define (Bib . item*)
  (keyword-apply Ul '(#:attr*) '(((style "list-style: none"))) item*))
(define (It s) (Mi s #:attr* '((mathvariant "italic"))))
(define $Exp (It "Exp"))
(define $Env (It "Env"))
(define $MK (It "MK"))
(define $BF (It "BF"))
(define $meta-cons (It "meta-cons"))
(define $mu_inf (_ $mu $inf))
(define split1 (&split 1))
(define (Ap . x*) (apply split1 x*))
(define (Lam x . e*) (: $lambda x $. (apply Ap e*)))
(define (Sem e) (: $E:script (&db0 e)))

(define (thunk:mystery_tower.html)
  (parameterize ([local-entry? #f]
                 [separate-class? #t])
  (TnTmPrelude
   #:title "塔之谜揭晓: 对反射塔的一个非反射式描述"
   #:css "styles.css"
   (H1. "塔之谜揭晓: 对反射塔的一个非反射式描述")
   (P "Mitchell Wand (东北大学, 波士顿) 与 Daniel P. Friedman (印第安纳大学, 布卢明顿). "
      "原文标题为"
      (Q "The Mystery of the Tower Revealed: A Non-Reflective Description of the Reflective Tower")
      ", 印第安纳大学计算机科学系技术报告第196号, 1986年5月. "
      "该报告将收录于1986年ACM LISP与函数式程序设计研讨会论文集.")
   (P "本材料基于美国国家科学基金会资助的工作, 资助号为MCS 83-03325, "
      "MCS 83-04567和DCR 86-05218.")
   (H2 "翻译术语对照")
   (SimpleTable
    ("英文" "中文")
    ("reflection / reflective" "反射 / 反射式的")
    ("reification / reify / reifier" "具体化 / 具体化 / 具体化器")
    ("reflective tower" "反射塔")
    ("meta-circular interpreter" "元循环解释器")
    ("continuation / metacontinuation" "延续 / 元延续")
    ("environment / store" "环境 / 存储")
    ("register" "寄存器")
    ("valuation" "估值函数")
    ("thunk" "thunk (不译)")
    ("special form" "特殊形式")
    ("first-class citizen" "一等公民")
    ("actuals / formal parameters" "实际参数 / 形式参数")
    ("call-by-text" "按文本调用")
    ("read-eval-print loop" "读取-求值-打印循环")
    ("readloop" "读取循环 (readloop)")
    ("extensional if" "外延if")
    ("pairing combinator / fixpoint combinator" "配对组合子 / 不动点组合子")
    ("applicative-order" "应用序")
    ("Curried / Currying" "柯里化的 / 柯里化")
    ("rib" "肋 (rib, 即环境中的一帧)")
    ("cell" "单元")
    ("handle" "句柄")
    ("defined language / defining language" "被定义语言 / 定义语言")
    ("unsolvable term / head normal form" "不可解项 / 头正规形"))
   (H2. "摘要" #:id "abstract")
   (P "在一系列重要的论文 " (Cites (BibRef "smith82" "Smith 82") (BibRef "smith84" "84"))
      " 中, Brian Smith讨论了一类程序的本质: 这类程序被允许拥有关于其自身文本以及"
      "其执行所在上下文的知识. 他把这类知识称为" (Em "反射") ". "
      "Smith提出了一种名为3-LISP的程序设计语言, 它在元循环解释器的领域中体现了这种自我知识. "
      "每个3-LISP程序都由一个同样用3-LISP写成的元循环解释器解释. "
      "这就产生了一幅元循环解释器的无穷塔的图景, 其中每个解释器都由它上面的那个解释器解释. "
      "这样一个隐喻对于理解程序设计语言的常规方式构成了严峻的挑战.")
   (P "在我们早先关于反射的工作 " (Cites (BibRef "fw84" "Friedman &amp; Wand 84"))
      " 中, 我们展示了如何不使用塔来对一类有用的反射建模. "
      "在那次报告之后的提问环节中, Smith向我们发起挑战, 要求我们扩展自己的技术, "
      "也为塔给出一个模型. 在本文中, 我们通过给出反射塔的一个语义解释来回应这一挑战. "
      "这个解释是自足的, 意思是它并不借助反射来解释反射.")
   (P "作者地址: Mitchell Wand, 东北大学计算机科学学院, 360 Huntington Avenue #161CN, "
      "Boston, MA 02115. Daniel P. Friedman, 印第安纳大学计算机科学系, Lindley Hall 101, "
      "Bloomington, IN 47405.")
   (H2. "对反射建模" #:id "modelling-reflection")
   (P "让我们首先考虑常规的指称语义是如何对计算发生于其中的上下文进行建模的. "
      "在常规语言中, 表达式在一个由若干部分组成的上下文中求值:")
   (Ol
    (Li "一个" (Em "环境") ", 它描述标识符的绑定, 依语言的不同, 这些绑定可能是值或位置.")
    (Li "一个" (Em "延续") ", 它描述控制上下文. 它通常被建模为一个函数, "
        "其职责是从当前表达式接收答案, 然后完成整个计算.")
    (Li "一个" (Em "存储") ", 它描述计算的"
        (Q "全局状态") ", 包括各个位置的内容以及输入输出系统的状态. "
        "在本文中, 我们不处理上下文的存储部分."))
   (P "这些上下文片段是通过作为参数传递给估值函数或解释器而被纳入考虑的. "
      "因此, 解释器或估值函数的类型是")
   (MB (&: $E:script (&= (&-> (ang0 $Exp) $Env $K $A) (Lam (: $e $rho $kappa) $..h))))
   (P "其中" (Math $A) "是某个答案论域. 因此, 我们可以把" (Math $E:script)
      " (一旦我们把它写出来) 看作定义了一个操纵三个寄存器"
      (Math $e) ", " (Math $rho) "和" (Math $kappa) "的解释器.")
   (P "在 " (Cites (BibRef "fw84" "Friedman &amp; Wand 84"))
      " 中, 我们展示了Smith的反射概念可以如何分解为两个过程, 我们称之为"
      (Em "具体化") "和" (Em "反射") ". 我们用具体化这个术语来指这样一个过程: "
      "解释器寄存器" (Math $e) ", " (Math $rho) "和" (Math $kappa)
      "的内容经过适当包装 (或者说" (Em "被具体化") ") 之后被传递给程序本身, "
      "从而程序可以操纵它们. 我们把这个过程看作是把程序转换为数据. "
      "反过来, 反射是这样一个过程: 某个表达式, 某个环境和某个延续的程序值"
      "被重新安装为解释器寄存器的值. 这个过程可以被看作是把数据转换为程序.")
   (P "仿照Smith, 我们通过使用一类特殊的过程 (被称为" (Em "反射式过程")
      ", 尽管这个名字容易引起混淆) 把具体化构建进了我们的语言. "
      "这样一个过程被调用时, 把解释器寄存器的被具体化的内容绑定到形式参数上, "
      "然后执行过程体. 这一机制推广了Lisp的Fexpr机制. 反射是通过一个名为"
      (Code "meaning") "的函数构建进来的, 它接受三个参数, 并把它们安装为解释器寄存器的值 "
      "(从而推广了Lisp的" (Code "eval") "). 借助这个模型, 我们得以推广对特殊形式的常规处理, "
      "使特殊形式成为一等公民. 所有这一切都是在无需引入反射塔的概念的情况下完成的.")
   (P "既然已经展示了具体化的概念独立于无穷塔的想法, 我们接下来便被引向考虑"
      "为塔本身提供一个合理模型的问题. 反射式模型 (如 "
      (Cites (BibRef "smith84" "Smith 84"))
      " 中的模型) 出于基础性的原因而不能令人满意: 它们依赖于对定义语言中的反射塔的理解, "
      "而这恰恰是我们希望解释的特性. 仅有的非反射式模型 ("
      (Cites (BibRef "smith82" "Smith 82, 第5章") (BibRef "sdr84" "Smith &amp; des Rivières 84b"))
      ") 都是极其操作性的. 的确, 当时尚不清楚指称语义的技术是否足以描述这个塔.")
   (P "在下一节中, 我们将展示如何使用指称语义来描述一个计算之塔.")
   (H2. "对塔建模" #:id "modelling-tower")
   (P "3-LISP为反射结构增添了对元循环解释器这一想法的严肃承诺. "
      "每个3-LISP程序都由一个同样用3-LISP写成的元循环解释器解释, "
      "而这个解释器又由它上面的一个元循环解释器解释, 以此类推. "
      "这就导致了一个解释器的无穷塔, 其中每个解释器都操纵一个表达式, 一个环境和一个延续. "
      "每个解释器都在一个由它上面所有解释器的状态构成的上下文中运行.")
   (P "这产生了一幅关于具体化和反射的略有不同的图景. "
      "当反射发生时 (通过调用函数" (Code "meaning") "), "
      "一个新的解释器在当前解释器的下方被派生出来. "
      "当下层解释器退出时, 控制返回到派生它的那个解释器. "
      "当下层解释器调用一个反射式过程时, 它的寄存器被具体化并被传递给反射式过程的过程体, "
      "这与我们早先的模型一样. 然而, 在3-LISP中, 反射式过程的过程体接下来被执行时"
      (Em "就好像它位于上层解释器之中一样") ". 因此, 3-LISP的反射式过程, "
      "就像Lisp的特殊形式那样, 实际上是向解释器添加了新的代码行.")
   (P "我们对上下文信息的标准处理方式为这种情形的建模提供了一条直截了当的途径. "
      "我们只需改变语义函数的类型, 使得它除了通常的表达式, 环境和延续之外, "
      "还接受一份新的上下文信息, 我们称之为" (Em "元延续") ". 于是" (Math $E:script) "的类型现在是")
   (MB (&: $E:script (&-> (ang0 $Exp) $Env $K $MK $A)))
   (P "问题在于刻画论域" (Math $MK) ". 一个元延续表示上层解释器 "
      "(以及由此隐含的, 它上面的整个塔) 等待下层解释器给出结果时的状态. 因此"
      (Math $MK) "将具有如下形式")
   (MB (&= $MK (&-> $R $A)))
   (P "其中" (Math $R) "是解释器结果的论域. 我们的下一个任务是确定论域" (Math $R)
      ". 为此, 我们将主要思考当下层解释器调用一个反射式过程并返回到上一层时会发生什么.")
   (P "当下层解释器执行一个反射式过程时, 该过程的过程体在上层解释器中调用meaning函数的地方运行. "
      "这里我们所说的" (Q "过程体") "是什么意思呢? 显然我们指的是一个由一个表达式 "
      "(过程的过程体) 和一个环境 (由过程的词法环境扩展上绑定到实际参数的形式参数而构建) "
      "构建起来的对象. 换言之, 是一个thunk. 观察" (Math $E:script)
      "的函数性 (functionality), 我们看到把一个表达式和一个环境结合起来会给出一个类型为"
      (Math (&-> $K $MK $A)) "的对象. 当一个反射式过程被调用时, "
      "相应的thunk被构建出来并被传递给元延续. 因此, 元延续的论域应该是")
   (MB (&= $MK (&-> (brac (&-> $K $MK $A)) $A)))
   (P "这个thunk是如何构建的? 它是一个由过程的过程体和一个环境构建的对象, "
      "这个环境由过程的词法环境扩展上绑定到实际参数的形式参数构成. "
      "在反射式过程的情形下, 实际参数是经过适当包装 (或者说" (Em "被具体化")
      ") 的" (Math $e) ", " (Math $rho) "和" (Math $kappa) ", 从而过程体可以使用它们.")
   (P "我们所说的" (Q "地方") "又是什么意思呢? 我们指的是调用" (Code "meaning")
      "时有效的延续 (以及元延续). 当一个新的解释器在延续" (Math $kappa) "和元延续"
      (Math $mu) "处被派生时, 我们期望它返回一个thunk " (Math $theta) ", 这个thunk将在延续"
      (Math $kappa) "和元延续" (Math $mu) "上运行. 因此, 下层解释器应该以如下元延续运行")
   (MB (Lam $theta $theta $kappa $mu))
   (P "也就是说, 构建这个新的元延续的操作是")
   (MB (&= $meta-cons (Lam (: $kappa $mu $theta) $theta $kappa $mu)))
   (P "在Scheme中, 这可以写成:")
   (CodeB "(define meta-cons
  (lambda (k)
    (lambda (mk)
      (lambda (theta)
        ((theta k) mk)))))")
   (P "这个组合子正是Church的配对组合子 "
      (Cites (BibRef "barendregt81" "Barendregt 81, 第129页"))
      ", 因此把元延续看作一个解释器 (或延续) 的列表并不算离谱. "
      "然而, 以函数式的方式书写它, 使我们得以用标准的不动点组合子构成一个无穷塔:")
   (MB (&= $mu_inf (Ap $Y (@ (Lam $mu $meta-cons $kappa_0 $mu)))))
   (P "其中" (Math $kappa_0) "是用来初始化塔中每个解释器的初始延续.")
   (P "在Scheme中, 这可以写成")
   (CodeB "(define tower
  (letrec
    ([loop
      (lambda (n)
        (lambda (theta)
          ((theta (R-E-P n)) (loop (add1 n)))))])
    (loop 0)))")
   (P "其中" (Code "(R-E-P n)") "为第" (Code "n")
      "层的解释器生成初始延续 (一个读取-求值-打印循环). "
      "因此每个解释器都以一个作为读取-求值-打印循环的延续开始.")
   (P "那么下层解释器的终止又如何呢? 让我们设想我们想要以值" (Math $v)
      "终止下层解释器. 为此, 我们必须把" (Math $v) "传递给在上层解释器中等待着的延续"
      (Math $kappa) ". 因此我们必须向元延续传递一个thunk, 这个thunk在给定"
      (Math $kappa) "时把" (Math $v) "传递给它. 这可以通过调用如下定义的延续"
      (Code "initk") "来做到:")
   (CodeB "(define initk
  (lambda (v)
    (lambda (mk)
      (mk (lambda (k) (k v))))))")
   (H2. "在塔中上上下下" #:id "up-and-down")
   (P "在本节中, 我们将管窥在塔中成为可能的一些程序设计技术, 并试着把它们与 "
      (Cites (BibRef "fw84" "Friedman &amp; Wand 84"))
      " 中无塔的具体化相比较. 我们对这一强大工具的理解仍然粗浅, 但我们会尝试分享我们确实理解的东西.")
   (P "我们把这个语言称为" (Em "Brown") ". 它的表层语法是人们熟悉的. "
      "它有标识符, 抽象 (我们为抽象使用记号" (Code "(lambda (id ...) body)")
      "), 以及任意多个参数的组合 (combination, 即应用). "
      "这个语言的这部分表现得就像常规的应用序语言.")
   (P "反射通过两个原语构建进语言之中: " (Code "meaning") "和" (Code "make-reifier") ". "
      (Code "meaning") "接受三个参数: 一个表达式, 一个环境和一个延续, "
      "并以这三个值作为寄存器的初始内容启动一个新的解释器. "
      (Code "make-reifier") "接受一个3参数的抽象, 并把它转换为一个反射式过程, "
      "后者在被调用时, 把寄存器" (Math $e) ", " (Math $rho) "和" (Math $kappa)
      "具体化为Brown值, 创建一个合适的thunk, 并把它传递给元延续. "
      "这样一个反射式过程表现得就好像它的过程体正在被解释器执行一样. 例如考虑:")
   (CodeB "(make-reifier
  (lambda (e r k)
    (meaning (car (cdr e)) r
      (lambda (v)
        (k (set-cell! (r (car e)) v))))))")
   (P "这构建了一个具体化器, 当它在一个由两个参数组成的表达式上被调用时, 做如下的事: "
      "首先, 对第二个参数求值, 得到一个值" (Code "v") ". "
      "然后用第一个参数 (未求值的) 查询环境以得到一个单元, "
      "所得的单元被修改 (使用原语" (Code "set-cell!")
      "), 所得的值被发送给延续" (Code "k") ". "
      "这将是一个适合绑定到名字" (Code "set!")
      "的具体化器. 我们可以通过把它用在它自己身上来做到这一点, 代码如下 (在Brown中执行!):")
   (CodeB "((lambda (setter)
   (setter set! setter))
 (make-reifier
   (lambda (e r k)
     (meaning (car (cdr e)) r
       (lambda (v)
         (k (set-cell! (r (car e)) v)))))))")
   (P "一旦定义了" (Code "set!") ", 我们就可以在语言内部进行所有后续的定义. "
      "因此在本文中, 所有用" (Code "set!") "进行的定义都在Brown中, 而所有用"
      (Code "define") "进行的定义都在Scheme中. 于是, 例如, 我们可以在Brown中执行如下代码:")
   (CodeB "(set! if
  (make-reifier
    (lambda (e r k)
      (meaning (car e) r
        (lambda (v)
          (meaning
            (ef v
                (car (cdr e))
                (car (cdr (cdr e))))
            r k))))))")
   (P "这段代码定义了" (Code "if") ", 使得在" (Code "(if exp0 exp1 exp2)") "中, "
      (Code "exp0") "首先被求值, 其延续根据" (Code "exp0") "返回的值来对"
      (Code "exp1") "或" (Code "exp2") "求值. 这段代码使用了"
      (Q "外延if") "函数" (Code "ef") ", 它接受一个布尔值和两个值, 并返回这两个值之一. "
      "与" (Code "if") "不同, " (Code "ef") "是纯函数式的; 它可以在Scheme中定义为:")
   (CodeB "(define ef
  (lambda (bool x y)
    (if bool x y)))")
   (P "我们现在可以开始探索塔世界的种种奇特之处了. 我们从" (Code "quote")
      "开始, 它可以定义为:")
   (CodeB "(set! quote
  (make-reifier
    (lambda (e r k) (k (car e)))))")
   (P "这个函数被调用时, 接受它的第一个参数并将其不加求值地传递给调用时的延续. "
      "当然, 这正是" (Code "quote") "应该做的事. 现在考虑")
   (CodeB "(set! jump
  (make-reifier
    (lambda (e r k) (car e))))")
   (P "这个函数被调用时, 仅仅不加求值地返回它的第一个参数. 但是返回给什么呢? "
      "在一个无塔的世界里, 这只会终止计算. 然而, 有了塔, 其效果是终止当前解释器, "
      "并把这个值返回给在上层解释器中等待着的延续. 因此:")
   (CodeB ">>> (boot-tower)      ; 启动塔

0:: starting-up
0-> (jump foo)
1:: foo
1-> (jump bar)
2:: bar
2-> (jump baz)
3:: baz
3->")
   (P "以此类推. 一个对其参数求值然后退出的函数可以写成如下形式:")
   (CodeB "(set! exit
  (lambda (x)
    ((make-reifier
       (lambda (e r k) x)))))")
   (P "这个函数被调用时接收一个值" (Code "x") ". 然后它创建并立即调用一个具体化器, "
      "该具体化器以" (Code "x") "为值从当前解释器退出.")
   (P "我们可以用" (Code "openloop") "打开一个新的读取-求值-打印循环:")
   (CodeB "(set! openloop
  (lambda (prompt)
    ((readloop prompt) 'starting-up)))")
   (P "这里" (Code "readloop") "是一个原语函数, 它接受一个提示符并产生一个Brown延续 (见下面的"
      (Ref "the-tower") "). 我们调用" (Code "readloop")
      "来创建这个延续, 然后用一个任意的值" (Code "starting-up")
      "调用它, 这个值作为该读取循环的第一个响应被打印出来.")
   (P "于是我们可能得到如下的对话:")
   (CodeB "0:: starting-up
0-> (exit 'foo)          ; 从这个读取器退出
                         ; 并沿塔向上走.
1:: foo                  ; 现在我们位于第1层.
1-> (exit 'bar)          ; 让我们再来一次.
2:: bar
2-> (exit 'baz)          ; 再来一次.
3:: baz
3-> (openloop 'N)        ; 现在让我们在第3号循环之下
                         ; 打开一个新的循环.
                         ; 提示符是任意的.
N:: starting-up
N-> (exit 'bow)          ; 现在我们将回到
                         ; 这个循环的创建者,
3:: bow                  ; 正如预期,
                         ; 它是第3号.
3->")
   (P "现在我们可以如下定义" (Code "call/cc") ":")
   (CodeB "(set! call/cc
  (lambda (f)
    ((make-reifier
       (lambda (e r k) (k (f k)))))))")
   (P "这个函数接收一个函数, 立即进行具体化 (就像上面的" (Code "exit")
      "所做的那样), 并把" (Code "f") "应用于延续" (Code "k") ". 如果对" (Code "f")
      "的调用正常返回, 控制应当返回到延续" (Code "k") ". 因此")
   (CodeB "(call/cc (lambda (k) '3))")
   (P "应当与" (Code "'3") "相同. 然而, 如果" (Code "k") "在" (Code "f")
      "之中被调用, 会发生什么呢? 在一个无塔的世界里, 对一个延续的调用是一个"
      (Q "黑洞") ": 当前延续被丢弃, 新的延续被安装到它的位置上. "
      "在塔模型中, 事情没有这么简单. 考虑如下的例子 [J. des Rivières, 私人通信]:")
   (CodeB "0:: starting-up
0-> (call/cc
      (lambda (k)
        (cons (k '2) (k '3))))
0:: 2")
   (P "这里" (Code "k") "被绑定到第0层的读取循环. 然后"
      (Code "(cons (k '2) (k '3))") "由上层解释器求值. 当它在" (Code "2")
      "上调用" (Code "k") "时, 它打印出" (Code "2")
      "并以第0层的读取循环继续, 同时 (通过" (Code "meta-cons")
      ") 记住下层解释器是从" (Code "cons") "内部被调用的. "
      "因此, 当下层解释器终止时, 它返回的值将作为第一个参数传递给" (Code "cons")
      ". 下一步是对" (Code "cons") "的第二个参数求值, 在这里就是" (Code "(k '3)")
      ". 同样, 由于" (Code "k") "被绑定到第0层的读取循环, 第0层被再次启动. "
      "所以, 如果我们执行一次" (Code "exit") ", 我们并不会到达第1层的读取循环, "
      "而是立即又弹回第0层:")
   (CodeB "0-> (exit 'foo)
0:: 3                    ; 而不是 1:: foo")
   (P "如果我们让第0层的读取循环退出, 它的终止值就成为" (Code "(k '3)")
      "的值. 然后第1层执行" (Code "cons") ", 并把所得的值传递给" (Code "k")
      ", 后者 (第三次) 重新启动第0层的读取循环:")
   (CodeB "0-> (exit 'bar)
0:: (foo . bar)
0->")
   (P "如果我们使用" (Code "call/cc") "的另一个变体, 一个更接近 "
      (Cites (BibRef "felleisen86" "Felleisen " (Em "et al.") " 86"))
      " 中所分析的变体, 会发生什么呢?")
   (CodeB "(set! new-call/cc
  (lambda (f)
    ((make-reifier (lambda (e r k) (f k))))))")
   (P "这与之前的版本类似, 只不过它期望" (Code "(f k)") "通过调用" (Code "k")
      "来终止. 它的行为将与前一个例子完全相同, 只是当" (Code "cons")
      "终止时, 它把自己的值发送给第1层的读取循环, 而不是重新调用第0层, "
      "因此最后几行将是:")
   (CodeB "0-> (exit 'bar)
1:: (foo . bar)
1->")
   (P "其他稀奇古怪的事情也是可能的. 考虑")
   (CodeB "(set! strange
  (lambda ()
    (new-call/cc
      (lambda (k) (set! new-k k)))))")
   (P "这是一个这样的函数: 它被调用时, 把一个全局变量" (Code "new-k")
      "设置为当前的读取循环, 然后退出当前的读取循环. 随后对" (Code "new-k")
      "的调用将跳回调用" (Code "strange") "时所在的那个读取循环. "
      "如果那个读取循环被终止 (通过" (Code "exit") "甚至通过再次调用" (Code "strange")
      "), 那么控制将返回到调用" (Code "new-k") "时所在的那个读取循环.")
   (P "显然, 对于塔模型中所固有的种种可能性, 我们才刚刚开始探索.")
   (H2. "模型" #:id "the-model")
   (P "在本节中, 我们开始对模型进行一次附带注释的巡览. 我们用"
      (Q "纯") "Scheme表达了这个模型, 除了用于实现与外部世界之间的接口之外, "
      "不使用副作用或" (Code "call/cc")
      ". 我们相信这与指称语义足够接近, 从而允许一个相对直截了当的转写. "
      "这里所呈现的模型也是完整且可测试的. 大部分代码包含在正文之中; "
      "少量辅助函数留到了附录中.")
   (H3. "柯里化" #:id "currying")
   (P "语义中几乎每个函数都是完全柯里化的. 这使我们能够删去多余的参数, "
      "正如在语义规范中通常所做的那样. 为了使这一点更容易, 我们从一些语法扩展开始, "
      "它们使我们无需把所有的应用和嵌套的lambda都完全加上括号. "
      "我们使用宏声明工具" (Code "extend-syntax") " "
      (Cites (BibRef "kohlbecker86" "Kohlbecker 86")) "来做到这一点.")
   (CodeB "(extend-syntax (C)
  [(C m n) (m n)]
  [(C m n p ...) (C (m n) p ...)])")
   (CodeB "(extend-syntax (curry)
  [(curry (i) b ...) (lambda (i) b ...)]
  [(curry (i j ...) b ...)
   (lambda (i)
     (curry (j ...) b ...))])")
   (P "有了这些, 我们可以把" (Code "meta-cons") "重写如下:")
   (CodeB "(define meta-cons
  (curry (k mk theta)
    (C theta k mk)))")
   (H3. "指称" #:id "denotations")
   (P "语义中的主函数是" (Code "denotation")
      ", 它根据表达式的语法类型进行分支, 然后分派到三个语义函数之一:")
   (CodeB "(define denotation
  (lambda (e)
    (cond
      [(atom? e) (denotation-of-identifier e)]
      [(eq? (first e) 'lambda)
       (denotation-of-abstraction e)]
      [else (denotation-of-application e)])))")
   (P "与上面所讨论的函数性保持一致, 每个语义函数的类型都是")
   (MB (&-> $Exp $Env $K $MK $A))
   (P "表达式按通常的方式表示为一个表结构. "
      "环境表示为一个接受两个 (柯里化的) 参数的函数: 一个标识符, "
      "以及一个等待着与该标识符相关联的L值的延续. "
      "延续或元延续表示为一个单参数的函数. "
      "元延续并不出现在语义函数中, 因为 (目前) 我们只是在对单个解释器建模. "
      "它们将出现在某些原语之中, 因为反射和具体化正是通过原语而发生的. "
      "(这类似于指称语义的常规表述, 在其中, 例如, 存储参数几乎总是出现在原语的定义中, "
      "而不是出现在主要的语义方程中. 这是使方程得以模块化的一种方式.)")
   (P "如果表达式是一个标识符, 那么该标识符会连同一个用于对返回的单元进行解引用的延续一起"
      "被传递给环境. 按照约定, 即使对于一个未绑定的标识符, 也会返回一个单元.")
   (CodeB "(define denotation-of-identifier
  (curry (e r k)
    (C r e
      (lambda (cell)
        (let ([v (deref-cell cell)])
          (if (eq? v 'UNASSIGNED)
              (wrong
                (list \"Brown: unbound id \" e))
              (k v)))))))")
   (P "为了容纳具体化, Brown使用按文本调用. 一个Brown函数具有函数性")
   (MB (&= $BF (&-> (^ $Exp (Mo "*")) $Env $K $MK $A)))
   (P "它得到实际参数的文本, 调用时的环境, 以及调用时的延续和元延续, "
      "并根据这些信息计算出一个答案:")
   (CodeB "(define denotation-of-application
  (curry (e r k)
    (C denotation (first e) r
      (lambda (f) (C f (rest e) r k)))))")
   (P "如果表达式是一个抽象, 我们就产生通常的过程对象&mdash;&mdash;"
      "一个接受一个值序列, 然后在一个适当扩展了的环境中对抽象的过程体求值的函数&mdash;&mdash;"
      "使用辅助函数" (Code "F->BF") "把它转换为一个按文本调用的函数, 并把结果传递给延续:")
   (CodeB "(define denotation-of-abstraction
  (curry (e r k)
    (k (F->BF
         (lambda (v*)
           (C denotation (third e)
              (extend r (second e) v*)))))))")
   (P "函数" (Code "F->BF") "接受" (Math $F) "的一个元素 ("
      (Math (&= $F (&-> $V $K $MK $A)))
      "), 并把它转变为一个Brown函数, 这个Brown函数在调用时的环境中对其实际参数求值, "
      "并把结果的列表传递给该函数:")
   (CodeB "(define F->BF
  (curry (fun e r k)
    (C Y (curry (eval-args e k)
           (if (null? e) (k '())
               (C denotation (first e) r
                 (lambda (v)
                   (C eval-args (rest e)
                     (lambda (w)
                       (k (cons v w))))))))
       e (curry (v* mk) (C fun v* k mk)))))")
   (P "这段代码使用了应用序的" (Code "Y") "组合子 (见" (Href "#appendix" "附录") ").")
   (H3. "具体化" #:id "reification")
   (P "接下来我们转向具体化函数. 这些函数从底层论域" (Math $K) "和" (Math $Env)
      "中取出对象, 并把它们转变为可以被操纵的Brown函数 "
      (Cites (BibRef "fw84" "Friedman &amp; Wand 84"))
      ". 一个环境被转变为一个单参数的Brown函数, 它对其参数求值并把结果传递给该环境:")
   (CodeB "(define U->BF
  (curry (r1 e r k)
    (if (= (length e) 1)
        (C denotation (first e) r
          (lambda (v) (C r1 v k)))
        (wrong (list
                 \"U->BF: wrong number of args \"
                 e)))))")
   (P "延续的处理与之类似. 这里" (Code "k1") "是要被转换的延续, 而" (Code "e") ", "
      (Code "r") "和" (Code "k") "是" (Code "k1")
      "被调用时Brown解释器的寄存器. 由于一个延续被视为重新启动一个下层解释器, "
      "我们通过使用" (Code "meta-cons") "把延续" (Code "k")
      "放入元延续之中来保存它, 正如" (Ref "modelling-tower") "中所讨论的那样:")
   (CodeB "(define K->BF
  (curry (k1 e r k)
    (if (= (length e) 1)
        (lambda (mk)
          (C denotation (first e) r
             k1 (C meta-cons k mk)))
        (wrong (list
                 \"K->BF: wrong number of args \"
                 e)))))")
   (P "正是在这里, 塔模型开始与非塔模型截然不同. 我们有两个延续需要处理, "
      "但如果没有塔, 我们就只有一个延续寄存器. 元延续的存在给了我们一个保存第二个延续的地方. "
      "在 " (Cites (BibRef "fw84" "Friedman &amp; Wand 84")) " 中相应的函数"
      (Code "schemeK-to-brown") "里, 我们干脆丢掉了延续" (Code "k") ", 它对应于"
      (Code "(K->BF k1)") "被调用的那个点.")
   (H3. "构建反射式过程" #:id "building-reflective-procedures")
   (P "我们需要编写一个函数, 它接受一个简单的Brown函数, 并把它转换为一个反射式过程: "
      "一个具体化其参数并把所得的thunk传递给元延续的Brown函数. 对此的第一次尝试可能是:")
   (CodeB "(define make-reifier
  (curry (bf e r k mk)
    (mk (bf
          (list e (U->BF r) (K->BF k))))))")
   (P "其中" (Code "U->BF") "和" (Code "K->BF") "分别具体化环境和延续.")
   (P "然而, 这个版本并不能完全正常工作. 问题在于" (Code "bf")
      "是一个按文本调用的函数, 它接受的是一个文本 (实际参数) 的序列, 而不是一个值的列表.")
   (P "我们怎样才能骗过一个像" (Code "bf") "这样的按文本调用的函数, 使它转而接受值呢? "
      "我们假定" (Code "bf") "是一个简单的抽象, 它会对自己的参数求值. 在这种情况下, "
      "一种方法是把值包裹在" (Code "quote") "中, 这是我们在 "
      (Cites (BibRef "fw84" "Friedman &amp; Wand 84"))
      " 中大量使用的方法. 这在当前的上下文中行不通, 因为我们想要用"
      (Code "make-reifier") "来定义" (Code "quote") ". "
      "一种确实可行的方法是, 传给" (Code "bf")
      "三个标识符以及一个环境, 在该环境中这些标识符被绑定到正确的值. "
      "即使在" (Code "quote") "可以奏效的地方 (如下面的反射函数中), 这种方法也是更可取的, "
      "因为它不再依赖于" (Code "quote") "的正确定义, 而且它还进一步避免了句柄的使用 "
      (Cites (BibRef "smith82" "Smith 82")) ". 这就引出了如下定义:")
   (CodeB "(define make-reifier
  (let ([ERK '(E R K)])
    (curry (bf e r k mk)
      (mk (C bf ERK
             (extend r ERK
               (list e (U->BF r) (K->BF k))))))))")
   (P "这里" (Code "E") ", " (Code "R") "和" (Code "K")
      "是被绑定到正确的值的三个标识符. 这把" (Code "make-reifier")
      "定义为Scheme中的一个原语操作, 其类型为" (Math (&-> $BF $BF))
      ". 然后可以通过我们将在下面解释的技术把它导入到初始环境之中.")
   (P "这段代码假定" (Code "bf") "是一个简单的抽象. 通过编写" (Code "bf")
      "不是简单抽象的代码, 可以做各种有趣的事情. 例如, 形式参数" (Code "E") ", "
      (Code "R") "和" (Code "K") "的名字可以通过不带参数地调用如下函数来探知:")
   (CodeB "(set! find-make-reifier-formals
  (make-reifier
    (lambda (a b c)
      ((make-reifier
         (make-reifier
           (lambda (x y z) (c x))))))))")
   (P "在 " (Cites (BibRef "smith82" "Smith 82") (BibRef "smith84" "84"))
      " 中, 类似的技术可以用来探知解释器的基本上全部文本; 因此, 正如Smith所指出的, 对3-LISP解释器的"
      (Em "任何") "改变, 无论多么微小 (包括约束变量的改名), 都会导致一个不同的语言. "
      "通过在Brown中限制这类访问, 我们在获得塔模型的好处的同时, "
      "保持了被定义语言与定义语言之间的传统区分. 通过这一选择, 我们对反射式语言的设计空间有了更多的了解.")
   (H3. "反射" #:id "reflection")
   (P "接下来我们转向反射函数. 这些函数接受Brown函数, 并把它们转变回类型为"
      (Math $K) "或" (Math $Env) "的对象. 与" (Code "make-reifier")
      "一样, 这里的技术问题在于Brown函数" (Code "bf")
      "通常是一个会对其参数求值的按文本调用的函数 (很可能是通过对形如"
      (Code "(lambda (...) ...)") "的表达式求值而创建的). 与对待"
      (Code "make-reifier") "的做法一样, 我们解决这个问题的办法是把一个标识符作为实际参数"
      "传递给该函数, 同时传递一个在其中该标识符被绑定到正确的值的环境.")
   (CodeB "(let ([z '(v)])
  (define BF->K
    (curry (bf v)
      (C bf z
        (extend global-env z (list v)) initk)))
  (define BF->U
    (curry (bf v)
      (C bf z
        (extend global-env z (list v))))))")
   (P "这些函数在我们启动一个下层解释器时被使用. 这是通过函数" (Code "meaning")
      "完成的, 它接受一个Brown值的列表, 这些值表示一个表达式, 一个环境和一个延续, "
      "并启动一个新的解释器. 新解释器启动时的延续被构建进新的元延续之中, 就像在"
      (Code "K->BF") "中那样:")
   (CodeB "(define meaning
  (curry (erk k mk)
    (C denotation
       (first erk)
       (BF->U (second erk))
       (BF->K (third erk))
       (C meta-cons k mk))))")
   (H3. "塔" #:id "the-tower")
   (P "我们现在已经准备好编写读取-求值-打印循环和塔了. "
      "我们在这里用我们的柯里化风格重写塔.")
   (CodeB "(define R-E-P
  (lambda (prompt)
    (Y (curry (loop v)
         (C denotation
            (prompt&amp;read
              (print&amp;prompt prompt v))
            global-env
            loop)))))

(define tower
  ((Y (curry (loop n theta)
        (C theta (R-E-P n) (loop (add1 n)))))
   0))")
   (P "我们还定义了一个适合作为原语导入到Brown中的" (Code "readloop") "版本:")
   (CodeB "(define readloop
  (lambda (prompt)
    (K->BF (R-E-P prompt))))")
   (P "我们通过调用" (Code "boot-tower") "来启动系统:")
   (CodeB "(define boot-tower
  (lambda ()
    (C initk 'starting-up tower)))")
   (H3. "初始环境" #:id "initial-environment")
   (P "在启动塔之前, 我们必须为它提供一个合适的全局环境, 这个环境将由所有的解释器层共享.")
   (P "我们首先定义" (Code "extend")
      ", 它扩展一个给定的环境: 把一个名字列表绑定到一组新的单元上, 这些单元中装着一个值列表. "
      "这是相对常规的; 我们所做的唯一编码技巧是使用一个函数" (Code "rib-lookup")
      ", 它接受一个要查找的名字, 一个名字列表, 一个对应的单元列表, "
      "一个成功延续 (匹配到的单元将被发送给它), 以及一个失败延续 (一个无参数的函数, 在查找失败时被调用):")
   (CodeB "(define extend
  (lambda (r names vals)
    (if (= (length names) (length vals))
        (let ([cells (map make-cell vals)])
          (curry (name k)
            (rib-lookup name names cells k
              (lambda () (C r name k)))))
        (wrong (list \"extend: \"
                     \"Formals: \" names
                     \"Actuals: \" vals)))))

(define rib-lookup
  (lambda (id names cells sk fk)
    (C Y (curry (lookup names cells)
           (cond
             [(null? names) (fk)]
             [(eq? (first names) id)
              (sk (first cells))]
             [else
              (C lookup
                 (rest names)
                 (rest cells))]))
       names cells)))")
   (P "我们选择按名字从Scheme导入值. 为此, 我们使用函数" (Code "id->BF")
      ". 它接受一个标识符, 找到它在Scheme中的全局绑定, 把它转换为" (Math $F)
      "的一个元素 (一个接受一个参数列表和一个延续的函数), 然后把它转换为一个简单的Brown函数:")
   (CodeB "(define id->BF
  (let ([host->F
         (curry (f v* k) (k (apply f v*)))])
    (lambda (x)
      (F->BF (host->F (host-value x))))))")
   (P "我们现在可以描述初始环境的创建了. 函数" (Code "boot-global-env")
      "创建一个初始的肋 (rib), 它由一个名字列表和一个包含相应值的单元的对应列表组成. "
      "名字列表由若干特殊情形以及一个名为" (Code "primop-name-table")
      "的名字列表构成, 后者列出的是要从宿主导入的函数. 对应于这些名字, "
      "它创建一个单元的列表; 对于被导入的函数, 其值使用" (Code "id->BF") "导入.")
   (P "然后创建函数" (Code "global-env") "; 它是这样一个函数, 它仅仅以这个初始肋调用"
      (Code "rib-lookup") ", 并带上一个失败延续, 该失败延续指明在查找一个不出现在"
      "全局环境中的标识符的情况下该做什么. 这个失败延续向全局环境添加一个对应于"
      "先前未知的标识符的单元. 这使我们能够容纳全局环境的运行时扩展, 如在上面"
      (Code "if") "的定义中那样.")
   (CodeB "(define boot-global-env
  (let ([id->F-cell
         (lambda (x) (make-cell (id->BF x)))])
    (lambda ()
      (let ([initnames
             (append
               (list 'nil 't 'wrong 'meaning)
               primop-name-table)]
            [initcells
             (append
               (map make-cell
                    (list 'nil 't
                          (K->BF wrong)
                          (F->BF meaning)))
               (map id->F-cell
                    primop-name-table))])
        (define global-env
          (curry (id k)
            (rib-lookup
              id initnames initcells k
              (lambda ()
                (let
                  ([c (make-cell 'UNASSIGNED)])
                  (set! initnames
                        (cons id initnames))
                  (set! initcells
                        (cons c initcells))
                  (k c))))))))))")
   (H3. "副作用" #:id "side-effects")
   (P "一个毫无副作用 (包括打印它的结果!) 的纯函数式语言将是无用的, "
      "因为它没有任何能力与真实世界交互. 因此, 有必要构建某种带副作用的接口. "
      "管理这一接口的关键问题在于需要确保带副作用的操作在正确的时刻完成. "
      "在像Scheme这样的应用序语言中, 这是通过把每个可能具有破坏性的操作包裹在一个"
      (Code "lambda") "中来做到的; 这样我们就确信该操作在函数被应用之前不会执行. "
      "在我们的情形中, 我们把每个破坏性的操作包裹在" (Code "(lambda (mk) ...)")
      "中, 因此在指称真正被应用于一个元延续之前不会执行任何副作用. 于是我们使用如下代码报告错误")
   (CodeB "(define wrong
  (curry (v mk)
    (writeln \"wrong: \" v)
    (C initk 'wrong mk)))")
   (P "并且错误直到" (Code "(wrong v)") "被应用于一个元延续时才会被报告. "
      "类似地, 由于从Scheme导入的任意函数都可能有副作用, 我们特意在"
      (Code "F->BF") "的定义中写下")
   (CodeB "(curry (v* mk) (C fun v* k mk))")
   (P "由于" (Code "F->BF") "被用作导入过程的一部分, 这就保证了没有任何被导入的原语会被过早地执行.")
   (H2. "元延续是必要的吗?" #:id "necessary")
   (P "人们可能会问引入元延续是否是必要的, 因为它们是不可具体化的, "
      "而且塔维持着严格的栈纪律: 塔中没有任何东西像那些迫使我们在解释器中引入常规延续的"
      "非局部跳转. 实际上, 人们可以为塔构造一个看似合理的"
      (Q "直接") "语义. 在这一语义中, 我们不让" (Math $E:script)
      "是尾递归的并让元延续作为一个参数出现, 而是保留" (Math $E:script)
      "原来的函数性, 并让下层解释器以非尾递归的方式被派生, 通过类似这样的东西")
   (MB (Ap $mu (@ (Ap (Sem $e) $rho $kappa))))
   (P "初始的元延续 (塔) 将被构造为如下表达式的值")
   (MB (&= $mu_inf (Ap $Y (@ (Lam $mu $mu (@ (Ap (Sem $e_0) $rho_0 $kappa_0)))))))
   (P "这一语义在Smith的方法论中将会远为吸引人, 因为它将避免引入一个不可具体化的成分. "
      "不幸的是, 关于" (Math $mu_inf) "的那个项是λ演算的一个不可解项: 它没有头正规形. "
      "因此, 它在λ演算的任何合理模型 "
      (Cites (BibRef "barendregt81" "Barendregt 81"))
      " 中都指称最小元, 包括所有的标准模型. 因此, 要使这一语义非平凡, "
      "就需要一个非常非标准的λ演算模型.")
   (H2. "结论" #:id "conclusion")
   (P "我们通过引入一个新的上下文成分, 称为元延续, 它抽象了当前解释器之上的塔的状态, "
      "从而给出了Smith的元循环解释器之塔的一个语义解释. 这个解释是纯函数式的, "
      "只做了极少的实现决策, 并且没有借助反射来解释反射.")
   (H2 "致谢")
   (P "作者们希望感谢Bruce Duba对本文的贡献. 特别地, 自定义的" (Code "set!")
      "以及避免使用" (Code "quote") "的技巧都出自他之手. 还要感谢Matthias Felleisen的意见.")
   (H2 "参考文献")
   (Bib
    (BibItem "barendregt81" "Barendregt 81"
             "Barendregt, H.P. " (Em "The Lambda Calculus: Its Syntax and Semantics")
             ", North-Holland, Amsterdam, 1981.")
    (BibItem "felleisen86" "Felleisen et al. 86"
             "Felleisen, M., Friedman, D.P., Kohlbecker, E., and Duba, B. "
             "“Reasoning with Continuations” "
             (Em "Proc. First Ann. IEEE Symp. on Logic in Computer Science")
             " (Cambridge, MA, June, 1986).")
    (BibItem "fw84" "Friedman &amp; Wand 84"
             "Friedman, D.P., and Wand, M. “Reification: Reflection without Metaphysics” "
             (Em "Proc. 1984 ACM Symposium on Lisp and Functional Programming")
             " (August, 1984), 348&ndash;355.")
    (BibItem "kohlbecker86" "Kohlbecker 86"
             "Kohlbecker, E. " (Em "Syntactic Extensions in a Lexically Scoped Language")
             ", Ph.D. dissertation, Indiana University, to appear.")
    (BibItem "smith82" "Smith 82"
             "Smith, B.C., " (Em "Reflection and Semantics in a Procedural Language")
             ", MIT-LCS-TR-272, Mass. Inst. of Tech., Cambridge, MA, January, 1982.")
    (BibItem "smith84" "Smith 84"
             "Smith, B.C., “Reflection and Semantics in Lisp,” "
             (Em "Conf. Rec. 11th ACM Symp. on Principles of Programming Languages")
             " (1984), 23&ndash;35.")
    (BibItem "sdr84" "Smith &amp; des Rivières 84"
             "Smith, B.C., and des Rivières, J. “The Implementation of Procedurally "
             "Reflective Languages,” "
             (Em "Proc. 1984 ACM Symposium on Lisp and Functional Programming")
             " (August, 1984), 331&ndash;347."))
   (keyword-apply H2 '(#:attr*) '(((id "appendix"))) (list "附录: 辅助函数"))
   (P "本附录列出了使正文中的代码可以运行所必需的全部辅助函数.")
   (CodeB "; 应用序的Y组合子

(define Y
  (lambda (f)
    (let ([d (lambda (x)
               (f (lambda (arg)
                    (C x x arg))))])
      (d d))))

; 分解表达式

(define first car)
(define second cadr)
(define third caddr)
(define rest cdr)

; 单元

(define deref-cell car)
(define make-cell (lambda (x) (cons x '())))
(define set-cell!
  (lambda (x y) (set-car! x y) y))

; 带提示符的输入/输出

(define prompt&amp;read
  (lambda (prompt)
    (print prompt) (print \"-> \") (read)))
(define print&amp;prompt
  (lambda (prompt v)
    (writeln prompt \":: \" v) prompt))

; 找到一个标识符的全局绑定

(define host-value
  (lambda (id) (eval id)))

; 要从宿主导入的名字的列表

(define primop-name-table
  (list 'car 'cdr 'cons 'eq? 'atom? 'symbol?
        'null? 'not 'add1 'sub1 'zero? '+ '- '*
        'set-car! 'set-cdr!
        'print 'length 'read 'newline 'reset
        'make-cell 'deref-cell 'set-cell!
        'ef 'readloop 'make-reifier))")
   )))
