#lang racket
(provide thunk:evaluators_abstract_machines.html)
(require SMathML)
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
(define (Url url) (Href url url))
(define (Cites . x*)
  (define (link n) (Href (format "#ref~a" n) (number->string n)))
  (define (item x)
    (if (pair? x)
        (list (link (car x)) ", " (cadr x))
        (list (link x))))
  (apply Span
         (append (list "[")
                 (apply append (add-between (map item x*) (list ", ")))
                 (list "]"))))
(define (Bib . bib*)
  (apply Ol
         (for/list ((bib (in-list bib*))
                    (i (in-naturals 1)))
           (keyword-apply Li '(#:attr*) `(((id ,(format "ref~a" i)))) bib))))
(define (Tab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define (Rules lines . row*)
  (apply Tab #:attr* `((frame "solid") (rowlines ,lines)
                       (columnspacing "0.4em 0.4em 0.8em"))
         "right center left left" row*))
(define split1 (&split 1))
(define (Ap f . x*) (apply split1 f x*))
(define (It s) (Mi s #:attr* '((mathvariant "italic"))))
(define (Tt s) (Mi s #:attr* '((mathvariant "monospace"))))
(define $nil (It "nil"))
(define $mt (It "mt"))
(define $nth (It "nth"))
(define $ap (Tt "ap"))
(define $stop (Tt "stop"))
(define $null (Tt "null"))
(define $nil:tt (Tt "nil"))
(define $. (Mo "."))
(define $:: (Mo "::"))
(define-infix*
  (&:: $::))
(define $=> $rArr)
(define $=>eval (_ $rArr (It "eval")))
(define $=>cont (_ $rArr (It "cont")))
(define $where (Mtext "其中&nbsp;"))
(define (Tup . x*) (ang0 (apply &cm x*)))
(define (Clo . x*) (bra0 (apply &cm x*)))
(define (Pr . x*) (par0 (apply &cm x*)))
(define (Lam . x*) (apply : $lambda x*))
(define (Ext e x v) (: e (bra0 (&\|-> x v))))
(define (K name . x*)
  (if (null? x*)
      (Tt name)
      (apply appl (Tt name) x*)))
(define (Prim name . x*) (@ (apply Ap (Tt name) x*)))
(define (Grammar . row*)
  (apply Tab "right center left"
         (map (lambda (row)
                (list (car row) $::=
                      (if (null? (cddr row)) (cadr row) (apply &\| (cdr row)))))
              row*)))
(define $t0t1 (Ap $t_0 $t_1))
(define (Center . html*)
  (keyword-apply Div '(#:attr*) '(((style "text-align: center"))) html*))
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define (Correct a b) (Center (Code a) " &cong; " (Code b)))
(define (thunk:evaluators_abstract_machines.html)
  (parameterize ([local-entry? #f]
                 [separate-class? #t])
  (TnTmPrelude
   #:title "求值器与抽象机之间的函数式对应"
   #:css "styles.css"
   (H1. "求值器与抽象机之间的函数式对应")
   (P "Mads Sig Ager, Dariusz Biernacki, Olivier Danvy, Jan Midtgaard "
      "(BRICS, 奥胡斯大学计算机科学系). 原文标题为"
      (Q "A Functional Correspondence between Evaluators and Abstract Machines")
      ", BRICS报告RS-03-13, 2003年3月 ("
      (Href "http://www.brics.dk/RS/03/13/" "原文") ").")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("evaluator / abstract machine / virtual machine" "求值器 / 抽象机 / 虚拟机")
     ("instruction set" "指令集")
     ("closure conversion / closure-converted" "闭包转换 / 经过闭包转换的")
     ("continuation-passing style (CPS)" "延续传递风格")
     ("direct style" "直接风格")
     ("defunctionalization / refunctionalization" "去函数化 / 再函数化")
     ("inlining" "内联")
     ("denotable value / expressible value" "可指称值 / 可表达值")
     ("thunk" "thunk (不译)")
     ("compositional" "组合式的")
     ("canonical" "典范的")
     ("transition / transition function" "转移 / 转移函数")
     ("evaluation context" "求值上下文")
     ("trivial term / serious term" "平凡项 / 严肃项")
     ("summand" "和项")
     ("observationally equivalent" "观察等价")
     ("directive" "指示")
     ("dump" "转储")
     ("disentangled" "解耦的")
     ("threading (a stack)" "贯穿传递 (一个栈)")
     ("caller-save / callee-save" "调用者保存 / 被调用者保存")
     ("partial endofunction" "部分自函数")
     ("control delimiter" "控制定界符")
     ("properly tail recursive" "真正尾递归的")
     ("strictness-annotated" "带严格性标注的")
     ("standard semantics / stack semantics" "标准语义 / 栈语义")
     ("companion article" "姊妹篇"))
    'align "center")
   (H2 "摘要")
   (P "我们借助闭包转换, 到延续传递风格的变换, 以及延续的去函数化, "
      "在λ演算的函数式求值器与抽象机之间架起一座桥梁.")
   (P "我们通过从一个普通的按名调用求值器推导出Krivine的抽象机, "
      "以及从Felleisen等人的CEK机器推导出一个普通的按值调用求值器, 来展示这座桥梁. "
      "第一个推导比文献中能找到的推导简单得惊人. 第二个推导是新的. "
      "二者共同表明, Krivine的抽象机和CEK机器分别对应于λ演算的一个普通求值器的"
      "按名调用侧面和按值调用侧面.")
   (P "然后, 我们揭示Hannan和Miller的CLS机器以及Landin的SECD机器的指称内容. "
      "我们形式地比较相应的求值器, 并展示带计算效应的λ演算的求值器与抽象机的"
      "设计空间中的若干相对自由度.")
   (P "就本文而言, 我们区分虚拟机与抽象机: 虚拟机有指令集, 抽象机则没有. "
      "例如, Categorical Abstract Machine有指令集, 而Krivine的机器, CEK机器, "
      "CLS机器和SECD机器都没有; 它们直接作用于λ项. "
      "我们给出与Categorical Abstract Machine相对应的抽象机.")
   (H2. "引言与相关工作" #:id "introduction")
   (P "用Hannan和Miller的话说 " (Cites '(21 "第7节"))
      ", 指称定义与抽象机的定义之间存在根本的差异. "
      "函数式程序员往往熟悉指称定义 " (Cites 34) ", 而他通常会对以下问题感到疑惑:")
   (Ul
    (Li "人们如何设计抽象机? 已有的抽象机, 从Landin的SECD机器开始, 是如何设计出来的? "
        "人们如何构造已有抽象机的变体? 人们如何把已有抽象机扩展到更大的源语言? "
        "人们如何着手设计一个新的抽象机? 人们如何把两个抽象机联系起来?")
    (Li "人们如何证明一个抽象机的正确性? 假设它实现了某种归约策略, "
        "是否应当证明它的每个转移都实现了这一策略的一部分? "
        "还是应当参照一个给定的求值器, 或者另一个抽象机来刻画它?")
    (Li "为什么有些抽象机直接作用于λ项, 而另一些则作用于用指令集表达的编译后的λ项?"))
   (P "文献中可以找到对这些问题的各种回答. "
      "Landin发明了SECD机器, 作为函数式语言的一种实现模型 " (Cites 25) ". "
      "Plotkin联系一个求值函数证明了它的正确性 " (Cites '(29 "第2节")) ". "
      "Krivine从逻辑的观点发现了一个抽象机 " (Cites 24) ". "
      "Crégut参照一种归约策略证明了它的正确性, 并把它从弱正规化推广到了强正规化 "
      (Cites 6) ". Curien从范畴论的观点发现了Categorical Abstract Machine "
      (Cites 5 7) ". Felleisen等人从操作的观点发明了CEK机器 " (Cites 16) ". "
      "Hannan和Miller从证明论的观点发现了CLS机器 " (Cites 21) ". "
      "许多人推导, 发明或重新发现了Krivine的机器. 还有许多人提出了对已有机器的修改. "
      "而最近, Hardin, Maranget和Pagano提出了一种方法, "
      "通过从机器的转移中提取公理, 从机器的体系结构中提取结构规则, "
      "来提取机器的归约策略 " (Cites 22) ".")
   (P "在本文中, 我们对上述所有问题提出一个简单的回答. "
      "我们给出函数式求值器与抽象机之间的一种对应, 它基于一个双向的推导: "
      "闭包转换, 到延续传递风格 (CPS) 的变换, 以及去函数化. "
      "这个双向推导让我们能够把上述每一个机器都与一个求值器联系起来, "
      "并使得把求值器上的变化反映为抽象机上的变化成为可能, 反之亦然. "
      "求值器把机器的归约策略摆到明处. 抽象机则在一个转移系统中把求值步骤显式化. "
      "此外, 我们还在如下意义上区分抽象机与虚拟机: 虚拟机有指令集, 而抽象机没有; "
      "抽象机直接作用于源项, 不需要编译器.")
   (P (B "预备知识: ")
      "我们使用ML作为元语言, 并假定读者基本熟悉Standard ML以及关于ML程序的推理. "
      "特别地, 给定两个纯的ML表达式" $e "和" $e^ ", 我们写" (&cong $e $e^)
      "表示" $e "和" $e^ "观察等价. "
      "我们对抽象机的大多数实现都会引起编译器关于非穷尽匹配的警告. "
      "这是用类ML语言编写抽象机所固有的. "
      "这些警告可以用option类型或者显式的异常来避免, "
      "代价是可读性, 以及与抽象机通常的数学规约之间的直接联系.")
   (P "如果读者至少了解本文其余部分考虑的机器中的一个, "
      "无论是Krivine的机器, CEK机器, CLS机器, SECD机器, 还是Categorical Abstract Machine, "
      "都会有所帮助. 如果读者已经见过用函数式语言编写的λ解释器 "
      (Cites 19 30 33 37) ", 也会有所帮助.")
   (P "我们使用CPS变换 " (Cites 11 31)
      ": 对一个项进行CPS变换, 就是给它的所有中间结果命名, 把它们的计算顺序化, "
      "并引入延续. Plotkin最先确立了CPS变换的正确性 " (Cites 29) ".")
   (P "我们还使用Reynolds的去函数化 " (Cites 30)
      ": 对一个程序去函数化, 就是把它的每个函数空间替换为一个数据类型和一个apply函数; "
      "这个数据类型枚举所有可能产生这个函数空间的居留元的函数抽象 " (Cites 14) ". "
      "特别地, 闭包转换就是把可表达值和可指称值中的每个函数空间替换为一个元组, "
      "并内联相应的apply函数. Nielsen, Banerjee, Heintze和Riecke确立了去函数化的正确性 "
      (Cites 2 28) ".")
   (P (B "概览: ")
      "本文其余部分的组织如下. 我们首先考虑一个按名调用求值器和一个按值调用求值器, "
      "并给出相应的机器, 即Krivine的机器和CEK机器. "
      "然后我们考虑CLS机器和SECD机器, 并给出相应的求值器. "
      "最后我们转向Categorical Abstract Machine. 为简单起见, 我们不讨论惰性和共享, "
      "不过通过CPS变换, 再贯穿传递一个由可更新的thunk构成的堆, 就可以免费得到它们.")
   (H2. "按名调用, 按值调用与λ演算" #:id "cbn-cbv")
   (P "我们首先从一个按名调用求值器走到Krivine的抽象机 (" (Ref "cbn-krivine")
      "), 然后从CEK机器走到一个按值调用求值器 (" (Ref "cek-cbv") "). "
      "推导的步骤包括闭包转换, 到延续传递风格的变换, 以及延续的去函数化.")
   (P "Krivine的抽象机作用于de Bruijn编码的λ项, 而CEK机器作用于带名字的λ项. "
      "从相应的求值器出发, 可以简单地构造出作用于带名字的λ项的Krivine抽象机版本, "
      "以及作用于de Bruijn编码的λ项的CEK机器版本 (" (Ref "krivine-cek-variants") ").")
   (H3. "从按名调用求值器到Krivine的机器" #:id "cbn-krivine")
   (P "Krivine的抽象机 " (Cites 6) " 作用于de Bruijn编码的λ项. "
      "在这种表示中, 标识符由它们的词法偏移表示, 这是自Algol 60 " (Cites 38)
      " 以来的传统."
      (CodeB "datatype term = IND of int    (* de Bruijn index *)
              | ABS of term
              | APP of term * term")
      "程序是闭项.")
   (H4. "一个高阶的组合式按名调用求值器" #:id "cbn-evaluator")
   (P "我们的起点是λ演算的典范按名调用求值器 " (Cites 33 35) ". "
      "这个求值器在指称语义 " (Cites 32 35 39) " 的意义上是组合式的, 并且是高阶的. "
      "它是组合式的, 因为它仅仅把每个项的含义定义为其各部分含义的复合. "
      "它是高阶的, 因为数据类型" (Code "denval") "和" (Code "expval") "包含函数. "
      "可指称值是thunk, 可表达值是函数 " (Cites 36) ". "
      "环境表示为可指称值的列表. 程序在空环境中求值."
      (CodeB "structure Eval0
= struct
    datatype denval = THUNK of unit -> expval
         and expval = FUNCT of denval -> expval

    (*  eval : term * denval list -> expval  *)
    fun eval (IND n, e)
        = let val (THUNK thunk) = List.nth (e, n)
          in thunk ()
          end
      | eval (ABS t, e)
        = FUNCT (fn v => eval (t, v :: e))
      | eval (APP (t0, t1), e)
        = let val (FUNCT f) = eval (t0, e)
          in f (THUNK (fn () => eval (t1, e)))
          end

    (*  main : term -> expval  *)
    fun main t
        = eval (t, nil)
  end"))
   (H4. "从高阶函数到闭包" #:id "cbn-closures")
   (P "在" (Code "Eval0") "中, 可指称值和可表达值的数据类型中的函数空间, "
      "只有以下λ抽象的实例作为居留元: 抽象的含义中的" (Code "fn v => eval (t, v :: e)")
      ", 以及应用的含义中的" (Code "fn () => eval (t1, e)") ". "
      "这些λ抽象各有两个自由变量: 一个项和一个环境. 我们把这些函数空间去函数化为闭包 "
      (Cites 14 25 30) ", 并内联相应的apply函数."
      (CodeB "structure Eval1
= struct
    datatype denval = THUNK of term * denval list
         and expval = FUNCT of term * denval list

    (*  eval : term * denval list -> expval  *)
    fun eval (IND n, e)
        = let val (THUNK (t, e')) = List.nth (e, n)
          in eval (t, e')
          end
      | eval (ABS t, e)
        = FUNCT (t, e)
      | eval (APP (t0, t1), e)
        = let val (FUNCT (t, e')) = eval (t0, e)
          in eval (t, (THUNK (t1, e)) :: e')
          end

    (*  main : term -> expval  *)
    fun main t
        = eval (t, nil)
  end")
      "现在, 抽象的定义是" (Code "Eval1.FUNCT (t, e)") ", 而不是"
      (Code "fn v => Eval0.eval (t, v :: e)") ", 它的使用是"
      (Code "Eval1.eval (t, (Eval1.THUNK (t1, e)) :: e')") ", 而不是"
      (Code "f (Eval0.THUNK (fn () => Eval0.eval (t1, e)))") ". "
      "类似地, thunk的定义现在是" (Code "Eval1.THUNK (t1, e)") ", 而不是"
      (Code "Eval0.THUNK (fn () => Eval0.eval (t1, e))") ", 它的使用是"
      (Code "Eval1.eval (t, e')") ", 而不是" (Code "thunk ()") ".")
   (P "下面的命题是去函数化正确性的推论.")
   ((Proposition #:id "prop-cbn-closures")
    (B "[完全正确性]") " 对任意表示一个程序的ML值" (Code "p : term")
    ", 求值" (Code "Eval0.main p") "得到一个值" (Code "FUNCT f")
    ", 求值" (Code "Eval1.main p") "得到一个值" (Code "FUNCT (t, e)") ", 使得"
    (Correct "f" "fn v => Eval1.eval (t, v :: e)"))
   (H4. "CPS变换" #:id "cbn-cps")
   (P "我们把" (Code "eval") "变换为延续传递风格. "
      "{原注: 由于程序是闭的, 应用" (Code "List.nth") "不会失败, 因此它表示一个全函数. "
      "所以我们让它保持直接风格 " (Cites 13) ".} 这样做使它成为尾递归的."
      (CodeB "structure Eval2
= struct
    datatype denval = THUNK of term * denval list
         and expval = FUNCT of term * denval list

    (*  eval : term * denval list * (expval -> 'a) -> 'a  *)
    fun eval (IND n, e, k)
        = let val (THUNK (t, e')) = List.nth (e, n)
          in eval (t, e', k)
          end
      | eval (ABS t, e, k)
        = k (FUNCT (t, e))
      | eval (APP (t0, t1), e, k)
        = eval (t0, e, fn (FUNCT (t, e'))
                       => eval (t, (THUNK (t1, e)) :: e', k))

    (*  main : term -> expval  *)
    fun main t
        = eval (t, nil, fn v => v)
  end"))
   (P "下面的命题是CPS变换正确性的推论. "
      "(这里观察等价归结为类型" (Code "expval") "的ML值上的结构相等.)")
   ((Proposition #:id "prop-cbn-cps")
    (B "[完全正确性]") " 对任意表示一个程序的ML值" (Code "p : term") ","
    (Correct "Eval1.main p" "Eval2.main p"))
   (H4. "延续的去函数化" #:id "cbn-defunct")
   (P "延续的函数空间有两个λ抽象的实例作为居留元: "
      "一个是" (Code "Eval2.main") "的定义中的初始延续, 没有自由变量; "
      "另一个在应用的含义中, 有三个自由变量. "
      "因此, 为了对延续去函数化, 我们定义一个有两个和项的数据类型" (Code "cont")
      ", 以及相应的" (Code "apply_cont") "函数来解释这些和项."
      (CodeB "structure Eval3
= struct
    datatype denval = THUNK of term * denval list
         and expval = FUNCT of term * denval list
         and   cont = CONT0 | CONT1 of term * denval list * cont

    (*  eval : term * denval list * cont -> expval  *)
    fun eval (IND n, e, k)
        = let val (THUNK (t, e')) = List.nth (e, n)
          in eval (t, e', k)
          end
      | eval (ABS t, e, k)
        = apply_cont (k, FUNCT (t, e))
      | eval (APP (t0, t1), e, k)
        = eval (t0, e, CONT1 (t1, e, k))
    and apply_cont (CONT0, v)
        = v
      | apply_cont (CONT1 (t1, e, k), FUNCT (t, e'))
        = eval (t, (THUNK (t1, e)) :: e', k)

    (*  main : term -> expval  *)
    fun main t
        = eval (t, nil, CONT0)
  end"))
   (P "下面的命题是去函数化正确性的推论. "
      "(这里观察等价同样归结为类型" (Code "expval") "的ML值上的结构相等.)")
   ((Proposition #:id "prop-cbn-defunct")
    (B "[完全正确性]") " 对任意表示一个程序的ML值" (Code "p : term") ","
    (Correct "Eval2.main p" "Eval3.main p"))
   (P "我们认出" (Code "cont") "是一个thunk的栈, 并且这些转移正是Krivine抽象机的转移.")
   (H4. "Krivine的抽象机" #:id "krivine-machine")
   (P "为了得到Krivine抽象机的典范定义, 我们放弃可指称值与可表达值之间的区分, "
      "改用thunk; 把去函数化的延续表示为thunk的列表, 而不是一个数据类型; "
      "并内联" (Code "apply_cont") "."
      (CodeB "structure Eval4
= struct
    datatype thunk = THUNK of term * thunk list

    (*  eval : term * thunk list * thunk list -> term * thunk list  *)
    fun eval (IND n, e, s)
        = let val (THUNK (t, e')) = List.nth (e, n)
          in eval (t, e', s)
          end
      | eval (ABS t, e, nil)
        = (ABS t, e)
      | eval (ABS t, e, (t', e') :: s)
        = eval (t, (THUNK (t', e')) :: e, s)
      | eval (APP (t0, t1), e, s)
        = eval (t0, e, (t1, e) :: s)

    (*  main : term -> term * thunk list  *)
    fun main t
        = eval (t, nil, nil)
  end"))
   (P "下面的命题可以直接证明.")
   ((Proposition #:id "prop-krivine")
    (B "[完全正确性]") " 对任意表示一个程序的ML值" (Code "p : term") ","
    (Correct "Eval3.main p" "Eval4.main p"))
   (P "作为比较, Krivine抽象机的典范定义如下 " (Cites 6 20 24)
      ", 其中" $t "表示项, " $v "表示可表达值, " $e "表示环境, "
      $s "表示可表达值的栈:"
      (Ul
       (Li "源语法:"
           (MB (Grammar (list $t $n (Lam $t) $t0t1))))
       (Li "可表达值 (闭包):"
           (MB (Grammar (list $v (Clo $t $e)))))
       (Li "初始转移, 转移规则, 以及最终转移:"
           (MB (Rules "solid none none solid"
                      (list $t $=> (Tup $t $nil $nil))
                      (list (Tup $n $e $s) $=> (Tup $t $e^ $s)
                            (: $where (&= (Clo $t $e^) (appl $nth $e $n))))
                      (list (Tup (Lam $t) $e (&:: (Clo $t^ $e^) $s)) $=>
                            (Tup $t (&:: (Clo $t^ $e^) $e) $s))
                      (list (Tup $t0t1 $e $s) $=> (Tup $t_0 $e (&:: (Clo $t_1 $e) $s)))
                      (list (Tup (Lam $t) $e $nil) $=> (Clo $t $e))))))
      "变量" $n "由它的de Bruijn索引表示, 抽象机作用于由一个项, 一个环境和一个可表达值的栈"
      "组成的三元组.")
   (P "典范定义中的每一行都与" (Code "Eval4") "中的一个子句相匹配. "
      "我们的结论是, Krivine的抽象机可以看作λ演算的标准按名调用求值器"
      "经过去函数化, CPS变换和闭包转换之后的版本. "
      "这个求值器显然实现了Hardin, Maranget和Pagano的K策略 " (Cites '(22 "第3节")) ".")
   (H3. "从CEK机器到按值调用求值器" #:id "cek-cbv")
   (P "CEK机器 " (Cites 15 16) " 作用于带名字的λ项, 并在语法上区分值和计算 "
      "(也就是说, 用Reynolds的话 " (Cites 30) ", 它区分平凡项和严肃项)."
      (CodeB "datatype term = VALUE of value
              | COMP of comp
    and value = VAR of string    (* name *)
              | LAM of string * term
    and  comp = APP of term * term")
      "程序是闭项.")
   (H4. "CEK抽象机" #:id "cek-machine")
   (P "我们的起点如下 " (Cites '(18 "图2, 第239页"))
      ", 其中" $t "表示项, " $w "表示值, " $v "表示可表达值, " $k "表示求值上下文, "
      $e "表示环境, " $s "表示可表达值的栈:"
      (Ul
       (Li "源语法:"
           (MB (Grammar (list $t $w $t0t1)
                        (list $w $x (Lam $x $. $t)))))
       (Li "可表达值 (闭包) 和求值上下文:"
           (MB (Grammar (list $v (Clo $x $t $e))
                        (list $k $stop (K "fun" $v $k) (K "arg" $t $e $k)))))
       (Li "初始转移, 转移规则 (两种), 以及最终转移:"
           (MB (Rules "solid none solid none solid"
                      (list $t $=>eval (Tup $t $mt $stop))
                      (list (Tup $w $e $k) $=>eval (Tup $k (appl $gamma $w $e)))
                      (list (Tup $t0t1 $e $k) $=>eval (Tup $t_0 $e (K "arg" $t_1 $e $k)))
                      (list (Tup (K "arg" $t_1 $e $k) $v) $=>cont
                            (Tup $t_1 $e (K "fun" $v $k)))
                      (list (Tup (K "fun" (Clo $x $t $e) $k) $v) $=>cont
                            (Tup $t (Ext $e $x $v) $k))
                      (list (Tup $stop $v) $=>cont $v))))))
   (MB (Tab "left right center left"
            (list (Mtext "其中") (appl $gamma $x $e) $= (app $e $x))
            (list $ (appl $gamma (Lam $x $. $t) $e) $= (Clo $x $t $e))))
   (P "变量" $x "由它的名字表示, 抽象机由两个互递归的转移函数组成. "
      "第一个转移函数作用于由一个项, 一个环境和一个求值上下文组成的三元组. "
      "第二个作用于由一个求值上下文和一个可表达值组成的序对. "
      "环境在" (Code "fun") "转移中扩展, 在" $gamma "中查询. 空环境记作" $mt ".")
   (P "这个规约可以直接用ML编程实现:"
      (CodeB "signature ENV
= sig
    type 'a env
    val mt : 'a env
    val lookup : 'a env * string -> 'a
    val extend : string * 'a * 'a env -> 'a env
  end")
      "环境表示为一个结构" (Code "Env : ENV") ", 它包含空环境的表示" (Code "mt")
      ", 用来取出环境中绑定到一个名字的值的操作" (Code "lookup")
      ", 以及用一个绑定扩展环境的操作" (Code "Env.extend") "."
      (CodeB "structure Eval0
= struct
    datatype expval = CLOSURE of string * term * expval Env.env
    datatype evaluation_context = STOP
             | ARG of term * expval Env.env * evaluation_context
             | FUN of expval * evaluation_context

    (*  eval : term * expval Env.env * evaluation_context -> expval  *)
    fun eval (VALUE v, e, k)
        = continue (k, eval_value (v, e))
      | eval (COMP (APP (t0, t1)), e, k)
        = eval (t0, e, ARG (t1, e, k))
    and eval_value (VAR x, e)
        = Env.lookup (e, x)
      | eval_value (LAM (x, t), e)
        = CLOSURE (x, t, e)
    and continue (STOP, w)
        = w
      | continue (ARG (t1, e, k), w)
        = eval (t1, e, FUN (w, k))
      | continue (FUN (CLOSURE (x, t, e), k), w)
        = eval (t, Env.extend (x, w, e), k)

    (*  main : term -> expval  *)
    fun main t
        = eval (t, Env.mt, STOP)
  end"))
   (H4. "把求值上下文再函数化为延续" #:id "cek-refunct")
   (P "我们认出数据类型" (Code "evaluation_context") "和函数" (Code "continue")
      "是一个去函数化的表示. 相应的高阶求值器如下. 可以看出, 它采用延续传递风格."
      (CodeB "structure Eval1
= struct
    datatype expval = CLOSURE of string * term * expval Env.env

    (*  eval : term * expval Env.env * (expval -> 'a) -> 'a  *)
    fun eval (VALUE v, e, k)
        = k (eval_value (v, e))
      | eval (COMP (APP (t0, t1)), e, k)
        = eval (t0,
                e,
                fn (CLOSURE (x, t, e'))
                => eval (t1,
                         e,
                         fn w
                         => eval (t,
                                  Env.extend (x, w, e'),
                                  k)))
    and eval_value (VAR x, e)
        = Env.lookup (e, x)
      | eval_value (LAM (x, t), e)
        = CLOSURE (x, t, e)

    (*  main : term -> expval  *)
    fun main t
        = eval (t, Env.mt, fn w => w)
  end")
      "{译注: 原文此处写作" (Code "Env.extend (x, w, e)")
      ", 应为笔误: 闭包的环境是" (Code "e'") ", 与" (Code "Eval0")
      "中的" (Code "continue") "一致.}")
   (P "下面的命题是去函数化正确性的推论. "
      "(这里观察等价归结为类型" (Code "expval") "的ML值上的结构相等.)")
   ((Proposition #:id "prop-cek-refunct")
    (B "[完全正确性]") " 对任意表示一个程序的ML值" (Code "p : term") ","
    (Correct "Eval0.main p" "Eval1.main p"))
   (H4. "回到直接风格" #:id "cek-direct-style")
   (P "对下面的直接风格求值器进行CPS变换, 就得到" (Ref "cek-refunct") "的求值器 "
      (Cites 9) "."
      (CodeB "structure Eval2
= struct
    datatype expval = CLOSURE of string * term * expval Env.env

    (*  eval : term * expval Env.env -> expval  *)
    fun eval (VALUE v, e)
        = eval_value (v, e)
      | eval (COMP (APP (t0, t1)), e)
        = let val (CLOSURE (x, t, e')) = eval (t0, e)
              val w = eval (t1, e)
          in eval (t, Env.extend (x, w, e'))
          end
    and eval_value (VAR x, e)
        = Env.lookup (e, x)
      | eval_value (LAM (x, t), e)
        = CLOSURE (x, t, e)

    (*  main : term -> expval  *)
    fun main t
        = eval (t, Env.mt)
  end")
      "{译注: 同上, 原文此处写作" (Code "Env.extend (x, w, e)") ", 应为笔误.}")
   (P "下面的命题是直接风格变换正确性的推论. "
      "(这里观察等价同样归结为类型" (Code "expval") "的ML值上的结构相等.)")
   ((Proposition #:id "prop-cek-direct-style")
    (B "[完全正确性]") " 对任意表示一个程序的ML值" (Code "p : term") ","
    (Correct "Eval1.main p" "Eval2.main p"))
   (H4. "从闭包到高阶函数" #:id "cek-functions")
   (P "我们观察到, " (Code "Eval2") "中的闭包是内联了apply函数的去函数化表示. "
      "相应的高阶求值器如下."
      (CodeB "structure Eval3
= struct
    datatype expval = CLOSURE of expval -> expval

    (*  eval : term * expval Env.env -> expval  *)
    fun eval (VALUE v, e)
        = eval_value (v, e)
      | eval (COMP (APP (t0, t1)), e)
        = let val (CLOSURE f) = eval (t0, e)
              val w = eval (t1, e)
          in f w
          end
    and eval_value (VAR x, e)
        = Env.lookup (e, x)
      | eval_value (LAM (x, t), e)
        = CLOSURE (fn w => eval (t, Env.extend (x, w, e)))

    (*  main : term -> expval  *)
    fun main t
        = eval (t, Env.mt)
  end"))
   (P "下面的命题是去函数化正确性的推论.")
   ((Proposition #:id "prop-cek-functions")
    (B "[完全正确性]") " 对任意表示一个程序的ML值" (Code "p : term")
    ", 求值" (Code "Eval2.main p") "得到一个值" (Code "CLOSURE (x, t, e)")
    ", 求值" (Code "Eval3.main p") "得到一个值" (Code "CLOSURE f") ", 使得"
    (Correct "fn w => Eval2.eval (t, Env.extend (x, w, e))" "f"))
   (H4. "一个高阶的组合式按值调用求值器" #:id "cbv-evaluator")
   (P (Code "Eval3") "中的结果是一个组合式的高阶按值调用求值器. "
      "这个按值调用求值器就是λ演算的典范按值调用求值器 " (Cites 33 35) ". "
      "我们的结论是, CEK机器可以看作λ项的标准按值调用求值器"
      "经过去函数化, CPS变换和闭包转换之后的版本.")
   (H3. "Krivine的机器与CEK机器的变体" #:id "krivine-cek-variants")
   (P "从带名字的λ项的按名调用求值器出发, 很容易构造出Krivine抽象机针对带名字的λ项的变体. "
      "类似地, 从带索引的λ项的按值调用求值器出发, "
      "很容易构造出CEK机器针对带de Bruijn索引的λ项的变体. "
      "从带de Bruijn索引且不区分值和计算的λ项的按值调用求值器出发也同样容易; "
      "得到的抽象机与Hankin的急切机器一致 " (Cites '(20 "第8.1.2节")) ".")
   (P "处理带de Bruijn索引的λ项的抽象机常常用如下转移来解析索引:"
      (MB (Tab "right center left"
               (list (Tup $0 (&:: $v $e) $s) $=> (&:: $v $s))
               (list (Tup (&+ $n $1) (&:: $v $e) $s) $=> (Tup $n $e $s))))
      "与" (Ref "cbn-evaluator") "的求值器相比, 对应于这个机器的求值器内联了"
      (Code "List.nth") ", 并且不是组合式的:"
      (CodeB "fun eval (IND 0, denval :: e, s)
    = ... denval ...
  | eval (IND n, denval :: e, s)
    = eval (IND (n - 1), e, s)
  | ..."))
   (H3. "结论" #:id "cbn-cbv-conclusion")
   (P "我们已经证明, Krivine的抽象机和CEK抽象机分别是按名调用λ项和按值调用λ项的"
      "典范求值器的对应物. Krivine机器的推导比文献中能找到的推导简单得惊人. "
      "就我们所知, CEK机器可以被推导出来这一点是新的. "
      "这两个机器是同一枚硬币的两面, 这一点也是新的. "
      "我们没有探索这种按名调用/按值调用对偶性 " (Cites 8) " 的任何其他方面.")
   (P "在按值调用求值器中用替换代替环境, 或者内联一个标准的计算单子 (状态, 延续等 "
      (Cites 37) "), 就得到文献中已有记载的CEK机器的各种变体 " (Cites '(15 "第8章")) ". "
      "例如, 在一个单子式求值器中内联状态单子, 就得到一个状态传递求值器. "
      "相应的抽象机多一个分量来表示状态. "
      "一般而言, 内联单子提供了一种通用的配方, 可以构造出任意多个新的抽象机. "
      "然而, 构造一个" (Q "单子式抽象机") "再内联一个单子, 似乎就没有那么直接了; "
      "我们目前正在研究这个问题.")
   (P "另一方面, 我们可以考虑带严格性标注的λ项的求值器" -- "这些项可以用名字或索引表示, "
      "可以区分也可以不区分值和计算. 这样就会得到一个推广了Krivine机器和CEK机器的抽象机 "
      (Cites 12) ".")
   (P "最后, 从更大的源语言 (带有字面量, 原始操作, 条件表达式, 块结构, 递归等) 的求值器出发, "
      "可以直接把Krivine的机器和CEK机器扩展到这些更大的语言. 例如, "
      (Q "The essence of compiling with continuations") " " (Cites 18)
      " 中的所有抽象机都是去函数化的延续传递求值器, 也就是解释器.")
   (P "在本文的其余部分, 我们进一步说明求值器与抽象机之间的对应.")
   (H2. "CLS抽象机" #:id "cls")
   (P "CLS抽象机出自Hannan和Miller " (Cites 21) ". 下文中, " $t "表示项, "
      $v "表示可表达值, " $c "表示指示 (一个项或特殊标记" $ap ") 的列表, "
      $e "表示环境, " $l "表示环境的栈, " $s "表示可表达值的栈."
      (Ul
       (Li "源语法:"
           (MB (Grammar (list $t $n (Lam $t) $t0t1))))
       (Li "可表达值 (闭包):"
           (MB (Grammar (list $v (Clo $t $e)))))
       (Li "初始转移, 转移规则, 以及最终转移:"
           (MB (Rules "solid none none none none solid"
                      (list $t $=> (Tup (&:: $t $nil) (&:: $nil $nil) $nil))
                      (list (Tup (&:: (Lam $t) $c) (&:: $e $l) $s) $=>
                            (Tup $c $l (&:: (Clo $t $e) $s)))
                      (list (Tup (&:: (@ $t0t1) $c) (&:: $e $l) $s) $=>
                            (Tup (&:: $t_0 $t_1 $ap $c) (&:: $e $e $l) $s))
                      (list (Tup (&:: $0 $c) (&:: (@ (&:: $v $e)) $l) $s) $=>
                            (Tup $c $l (&:: $v $s)))
                      (list (Tup (&:: (&+ $n $1) $c) (&:: (@ (&:: $v $e)) $l) $s) $=>
                            (Tup (&:: $n $c) (&:: $e $l) $s))
                      (list (Tup (&:: $ap $c) $l (&:: $v (Clo $t $e) $s)) $=>
                            (Tup (&:: $t $c) (&:: (@ (&:: $v $e)) $l) $s))
                      (list (Tup $nil $nil (&:: $v $s)) $=> $v)))))
      "变量" $n "由它的de Bruijn索引表示, 抽象机作用于由一个指示列表, 一个环境的栈"
      "和一个可表达值的栈组成的三元组.")
   (H3. "CLS机器" #:id "cls-machine")
   (P "Hannan和Miller的规约可以直接用ML编程实现:"
      (CodeB "datatype term = IND of int    (* de Bruijn index *)
              | ABS of term
              | APP of term * term")
      "程序是闭项."
      (CodeB "structure Eval0
= struct
    datatype directive = TERM of term
                       | AP
    datatype env = ENV of expval list
      and expval = CLOSURE of term * env

    (*  run : directive list * env list * expval list -> expval  *)
    fun run (nil, nil, v :: s)
        = v
      | run ((TERM (IND 0)) :: c, (ENV (v :: e)) :: l, s)
        = run (c, l, v :: s)
      | run ((TERM (IND n)) :: c, (ENV (v :: e)) :: l, s)
        = run ((TERM (IND (n - 1))) :: c, (ENV e) :: l, s)
      | run ((TERM (ABS t)) :: c, e :: l, s)
        = run (c, l, (CLOSURE (t, e)) :: s)
      | run ((TERM (APP (t0, t1))) :: c, e :: l, s)
        = run ((TERM t0) :: (TERM t1) :: AP :: c, e :: e :: l, s)
      | run (AP :: c, l, v :: (CLOSURE (t, ENV e)) :: s)
        = run ((TERM t) :: c, (ENV (v :: e)) :: l, s)

    (*  main : term -> expval  *)
    fun main t
        = run ((TERM t) :: nil, (ENV nil) :: nil, nil)
  end"))
   (H3. "CLS机器的解耦定义" #:id "cls-disentangled")
   (P "在" (Ref "cls-machine") "的定义中, 所有可能的转移都交织在一个递归函数"
      (Code "run") "中. 我们换一种做法, 把" (Code "run")
      "分解为若干互递归的函数, 每个函数只有一个归纳变量.")
   (P "在这个解耦的定义中,"
      (Ul
       (Li (Code "run_c") "解释控制指示的列表, 也就是说, 它规定当列表为空, "
           "以一个项开头, 或者以一个应用指示开头时, 分别采取哪个转移. "
           "如果列表为空, 计算终止. 如果列表以一个项开头, 就调用" (Code "run_t")
           ", 并把这个项缓存在第一个参数中. 如果列表以一个应用指示开头, 就调用"
           (Code "run_a") ".")
       (Li (Code "run_t") "解释控制指示列表中最上面的项.")
       (Li (Code "run_a") "解释当前栈中最上面的值.")))
   (P "解耦的定义如下:"
      (CodeB "structure Eval1
= struct
    datatype directive = TERM of term
                       | AP
    datatype env = ENV of expval list
      and expval = CLOSURE of term * env

    (*  run_c : directive list * env list * expval list -> expval  *)
    fun run_c (nil, nil, v :: s)
        = v
      | run_c ((TERM t) :: c, l, s)
        = run_t (t, c, l, s)
      | run_c (AP :: c, l, s)
        = run_a (c, l, s)
    and run_t (IND 0, c, (ENV (v :: e)) :: l, s)
        = run_c (c, l, v :: s)
      | run_t (IND n, c, (ENV (v :: e)) :: l, s)
        = run_t (IND (n - 1), c, (ENV e) :: l, s)
      | run_t (ABS t, c, e :: l, s)
        = run_c (c, l, (CLOSURE (t, e)) :: s)
      | run_t (APP (t0, t1), c, e :: l, s)
        = run_t (t0, (TERM t1) :: AP :: c, e :: e :: l, s)
    and run_a (c, l, v :: (CLOSURE (t, ENV e)) :: s)
        = run_t (t, c, (ENV (v :: e)) :: l, s)

    (*  main : term -> expval  *)
    fun main t
        = run_t (t, nil, (ENV nil) :: nil, nil)
  end"))
   ((Proposition #:id "prop-cls-disentangled")
    (B "[完全正确性]") " 对任意表示一个程序的ML值" (Code "p : term") ","
    (Correct "Eval0.main p" "Eval1.main p"))
   ((proof)
    "由fold-unfold " (Cites 4) ". 不变量如下. 对任意ML值" (Code "t : term")
    ", " (Code "e : expval list") "和" (Code "s : expval list") ","
    (CTable
     (Tr (Td #:attr* '((rowspan "3"))
             (Mo "{" #:attr* '((stretchy "true") (minsize "4.2em"))))
         (Td #:attr* '((align "right")) (Code "Eval1.run_c (c, l, s)"))
         (Td "&cong;") (Td (Code "Eval0.run (c, l, s)")))
     (Tr (Td #:attr* '((align "right")) (Code "Eval1.run_t (t, c, l, s)"))
         (Td "&cong;") (Td (Code "Eval0.run ((TERM t) :: c, l, s)")))
     (Tr (Td #:attr* '((align "right")) (Code "Eval1.run_a (c, l, s)"))
         (Td "&cong;") (Td (Code "Eval0.run (AP :: c, l, s)")))))
   (H3. "对应于CLS机器的求值器" #:id "cls-evaluator")
   (P "在" (Ref "cls-disentangled") "的解耦定义中, 构造控制指示列表的方式有三种 "
      "(nil, 把一个项cons上去, 以及把一个应用指示cons上去). "
      "我们可以把这些构造规定为一个数据类型, 而不是一个列表. "
      "这样一个数据类型连同" (Code "run_c") "一起, 处在去函数化的像中 ("
      (Code "run_c") "就是这个数据类型的apply函数). "
      "相应的高阶求值器采用延续传递风格. 把它变换回直接风格, 就得到如下求值器:"
      (CodeB "structure Eval3
= struct
    datatype env = ENV of expval list
      and expval = CLOSURE of term * env

    (*  run_t : term * env list * expval list -> env list * expval list  *)
    fun run_t (IND 0, (ENV (v :: e)) :: l, s)
        = (l, v :: s)
      | run_t (IND n, (ENV (v :: e)) :: l, s)
        = run_t (IND (n - 1), (ENV e) :: l, s)
      | run_t (ABS t, e :: l, s)
        = (l, (CLOSURE (t, e)) :: s)
      | run_t (APP (t0, t1), e :: l, s)
        = let val (l, s) = run_t (t0, e :: e :: l, s)
              val (l, s) = run_t (t1, l, s)
          in run_a (l, s)
          end
    and run_a (l, v :: (CLOSURE (t, ENV e)) :: s)
        = run_t (t, (ENV (v :: e)) :: l, s)

    (*  main : term -> expval  *)
    fun main t
        = let val (nil, v :: s) = run_t (t, (ENV nil) :: nil, nil)
          in v
          end
  end"))
   (P "下面的命题是去函数化和CPS变换正确性的推论. "
      "(这里观察等价归结为类型" (Code "expval") "的ML值上的结构相等.)")
   ((Proposition #:id "prop-cls-evaluator")
    (B "[完全正确性]") " 对任意表示一个程序的ML值" (Code "p : term") ","
    (Correct "Eval1.main p" "Eval3.main p"))
   (P "和" (Ref "cbn-cbv") "一样, 把闭包再函数化为高阶函数, "
      "并把de Bruijn索引的解析分解到一个辅助的查找函数中, 就可以使这个求值器成为组合式的.")
   (P "我们的结论是, CLS机器所体现的求值模型是一个按值调用解释器, "
      "它贯穿传递一个环境的栈和一个中间结果的栈, 采用调用者保存策略 "
      "(应用的含义中环境在栈上的复制即为明证), 并从左到右地求值子项. "
      "特别地, 一个项的含义是环境的栈和中间结果的栈上的一个部分自函数.")
   (H2. "SECD抽象机" #:id "secd")
   (P "SECD抽象机出自Landin " (Cites 25) ". 下文中, " $t "表示项, "
      $v "表示可表达值, " $c "表示指示 (一个项或特殊标记" $ap ") 的列表, "
      $e "表示环境, " $s "表示可表达值的栈, " $d "表示转储 "
      "(由一个栈, 一个环境和一个指示列表组成的三元组的列表)."
      (Ul
       (Li "源语法:"
           (MB (Grammar (list $t $x (Lam $x $. $t) $t0t1))))
       (Li "可表达值 (闭包):"
           (MB (Grammar (list $v (Clo $x $t $e)))))
       (Li "初始转移, 转移规则, 以及最终转移:"
           (MB (Rules "solid none none none none solid"
                      (list $t $=> (Tup $nil $mt (&:: $t $nil) $nil))
                      (list (Tup $s $e (&:: $x $c) $d) $=>
                            (Tup (&:: (app $e $x) $s) $e $c $d))
                      (list (Tup $s $e (&:: (@ (Lam $x $. $t)) $c) $d) $=>
                            (Tup (&:: (Clo $x $t $e) $s) $e $c $d))
                      (list (Tup $s $e (&:: (@ $t0t1) $c) $d) $=>
                            (Tup $s $e (&:: $t_1 $t_0 $ap $c) $d))
                      (list (Tup (&:: (Clo $x $t $e^) $v $s) $e (&:: $ap $c) $d) $=>
                            (Tup $nil (Ext $e^ $x $v) (&:: $t $nil) (&:: (Pr $s $e $c) $d)))
                      (list (Tup (&:: $v $s) $e $nil (&:: (Pr $s^ $e^ $c^) $d)) $=>
                            (Tup (&:: $v $s^) $e^ $c^ $d))
                      (list (Tup (&:: $v $s) $e $nil $nil) $=> $v)))))
      "{译注: 原文倒数第二条转移规则的左边写作" (Pr $s^ $e^ (&prime $d))
      ", 应为笔误.} 变量" $x "由它的名字表示, 抽象机作用于由一个可表达值的栈, 一个环境, "
      "一个指示列表和一个转储组成的四元组. 环境在第一条转移规则中查询, 在第四条中扩展. "
      "空环境记作" $mt ".")
   (H3. "SECD机器" #:id "secd-machine")
   (P "Landin的规约可以直接用ML编程实现. 程序是闭项. 环境同" (Ref "cek-cbv") "."
      (CodeB "datatype term = VAR of string    (* name *)
              | LAM of string * term
              | APP of term * term

structure Eval0
= struct
    datatype directive = TERM of term
                       | AP

    datatype value = CLOSURE of string * term * value Env.env

    fun run (v :: nil, e', nil, nil)
        = v
      | run (s, e, (TERM (VAR x)) :: c, d)
        = run ((Env.lookup (e, x)) :: s, e, c, d)
      | run (s, e, (TERM (LAM (x, t))) :: c, d)
        = run ((CLOSURE (x, t, e)) :: s, e, c, d)
      | run (s, e, (TERM (APP (t0, t1))) :: c, d)
        = run (s, e, (TERM t1) :: (TERM t0) :: AP :: c, d)
      | run ((CLOSURE (x, t, e')) :: v :: s, e, AP :: c, d)
        = run (nil, Env.extend (x, v, e'), (TERM t) :: nil, (s, e, c) :: d)
      | run (v :: nil, e', nil, (s, e, c) :: d)
        = run (v :: s, e, c, d)

    (*  main : term -> value  *)
    fun main t
        = run (nil, Env.mt, (TERM t) :: nil, nil)
  end"))
   (H3. "SECD机器的解耦定义" #:id "secd-disentangled")
   (P "和CLS机器一样, 在" (Ref "secd-machine") "的定义中, 所有可能的转移都交织在一个递归函数"
      (Code "run") "中. 我们可以换一种做法, 把" (Code "run")
      "分解为若干互递归的函数, 每个函数只有一个归纳变量. "
      "这些互递归的函数处于去函数化的形式: 处理转储的那个函数是表示转储的数据类型 "
      "(栈, 环境和指示列表的列表) 的apply函数, 而处理控制的那个函数是表示控制的数据类型 "
      "(指示列表) 的apply函数. 相应的高阶求值器采用延续传递风格, "
      "带有两个嵌套的延续和一个控制定界符 " (Cites 11 17) ". "
      "在求值λ抽象的体时, 这个定界符重置控制延续. (更多细节见一份技术报告 " (Cites 10) ".)")
   (H3. "对应于SECD机器的求值器" #:id "secd-evaluator")
   (P (Ref "secd-disentangled") "中的求值器的直接风格版本如下:"
      (CodeB "structure Eval4
= struct
    datatype value = CLOSURE of string * term * value Env.env

    (*  eval : term * value list * value Env.env  *)
    (*             -> value list * value Env.env  *)
    fun eval (VAR x, s, e)
        = ((Env.lookup (e, x)) :: s, e)
      | eval (LAM (x, t), s, e)
        = ((CLOSURE (x, t, e)) :: s, e)
      | eval (APP (t0, t1), s, e)
        = let val (s, e) = eval (t1, s, e)
              val (s, e) = eval (t0, s, e)
          in apply (s, e)
          end
    and apply ((CLOSURE (x, t, e')) :: v :: s, e)
        = let val (v :: nil, _)
                  = reset (fn ()
                           => eval (t, nil, Env.extend (x, v, e')))
          in (v :: s, e)
          end

    (*  main : term -> value  *)
    fun main t
        = let val (v :: nil, _)
                  = reset (fn ()
                           => eval (t, nil, Env.mt))
          in v
          end
  end")
      "{译注: 原文此处写作" (Code "Env.lookup (x, e)") ", 应为笔误, 参数的顺序应与签名"
      (Code "ENV") "以及" (Code "Eval0") "一致.}")
   (P "下面的命题是去函数化和CPS变换正确性的推论. "
      "(这里观察等价归结为类型" (Code "value") "的ML值上的结构相等.)")
   ((Proposition #:id "prop-secd-evaluator")
    (B "[完全正确性]") " 对任意表示一个程序的ML值" (Code "p : term") ","
    (Correct "Eval0.main p" "Eval4.main p"))
   (P "和" (Ref "cbn-cbv") "与" (Ref "cls")
      "一样, 把闭包再函数化为高阶函数, 就可以使这个求值器成为组合式的.")
   (P "我们的结论是, SECD机器所体现的求值模型是一个按值调用解释器, "
      "它贯穿传递一个中间结果的栈和一个环境, 采用被调用者保存策略 "
      "(应用的含义中环境的动态传递即为明证), 从右到左地求值子项, 并带有一个控制定界符. "
      "特别地, 一个项的含义是中间结果的栈和环境上的一个部分自函数. "
      "此外, 这个求值器显然实现了Hardin, Maranget和Pagano的L策略, "
      "即从右到左的按值调用, 而我们不必去" (Q "猜") "它的推理规则 "
      (Cites '(22 "第4节")) ".")
   (P "SECD机器的指称内容让人们以新的眼光看待它. "
      "例如, 它把控制寄存器和转储寄存器分开, 这可以用求值器中的控制定界符来解释. "
      "去掉这个控制定界符, 就得到一个只有单个控制栈分量的抽象机" -- "这不是靠对机器本身的"
      "巧妙改动, 而是靠对相应求值器的直接简化.")
   (H2. "CLS机器与SECD机器的变体" #:id "cls-secd-variants")
   (P "从带名字的λ项的求值器出发, 可以直接构造出CLS机器针对带名字的λ项的变体. "
      "类似地, 从带索引的λ项的求值器出发, 可以直接构造出SECD机器针对带de Bruijn索引的"
      "λ项的变体. 同样, 从按名调用求值器出发, 可以简单地构造出CLS机器和SECD机器的按名调用版本. "
      "通过扩展相应的求值器, 还可以简单地构造出SECD机器的一个真正尾递归的版本, "
      "以及把CLS机器和SECD机器扩展到更大的源语言.")
   (H2. "Categorical Abstract Machine" #:id "cam")
   (P "抽象机和虚拟机的区别是什么? 在一篇姊妹篇 " (Cites 1)
      " 中, 我们提议基于指令集的概念来区分它们: 虚拟机有指令集, 而抽象机没有. "
      "抽象机直接作用于λ项, 而虚拟机作用于λ项的一种编译后的表示, 这种表示是用指令集表达的.")
   (P "例如, Categorical Abstract Machine " (Cites 5) " 有一个指令集" -- "范畴组合子"
      -- "因此 (尽管它叫这个名字) 它是虚拟机, 而不是抽象机. "
      "相反, Krivine的机器, CEK机器, CLS机器和SECD机器都是抽象机, 而不是虚拟机, "
      "因为它们直接作用于λ项. 在本章中, 我们给出对应于Categorical Abstract Machine (CAM) "
      "的抽象机. 我们从CAM所体现的求值模型出发, 它是在姊妹篇中得到的.")
   (H3. "对应于CAM的求值器" #:id "cam-evaluator")
   (P "CAM所体现的求值模型是一个解释器, 它贯穿传递一个栈, 栈顶元素缓存在一个寄存器中; "
      "它把环境表示为可表达值 (即像列表那样链接起来的嵌套序对), 采用调用者保存策略 "
      "(下面应用的含义中寄存器在栈上的复制即为明证), 并从左到右地求值子项. "
      "特别地, 一个项的含义是寄存器和栈上的一个部分自函数. 这个求值器如下:"
      (CodeB "datatype term = IND of int    (* de Bruijn index *)
              | ABS of term
              | APP of term * term
              | NIL
              | CONS of term * term
              | CAR of term
              | CDR of term")
      "程序是闭项."
      (CodeB "structure Eval0
= struct
    datatype expval = NULL
                    | PAIR of expval * expval
                    | CLOSURE of expval * (expval * expval list ->
                                           expval * expval list)

    (*  access : int * expval * 'a -> expval * 'a  *)
    fun access (0, PAIR (v1, v2), s)
        = (v2, s)
      | access (n, PAIR (v1, v2), s)
        = access (n - 1, v1, s)

    (*  eval : term * expval * expval list -> expval * expval list  *)
    fun eval (IND n, v, s)
        = access (n, v, s)
      | eval (ABS t, v, s)
        = (CLOSURE (v, fn (v, s) => eval (t, v, s)), s)
      | eval (APP (t0, t1), v, s)
        = let val (v, v' :: s) = eval (t0, v, v :: s)
              val (v', (CLOSURE (v, f)) :: s) = eval (t1, v', v :: s)
          in f (PAIR (v, v'), s)
          end
      | eval (NIL, v, s)
        = (NULL, s)
      | eval (CONS (t1, t2), v, s)
        = let val (v, v' :: s) = eval (t1, v, v :: s)
              val (v, v' :: s) = eval (t2, v', v :: s)
          in (PAIR (v', v), s)
          end
      | eval (CAR t, v, s)
        = let val (PAIR (v1, v2), s) = eval (t, v, s)
          in (v1, s)
          end
      | eval (CDR t, v, s)
        = let val (PAIR (v1, v2), s) = eval (t, v, s)
          in (v2, s)
          end

    (*  main : term -> expval  *)
    fun main t
        = let val (v, nil) = eval (t, NULL, nil)
          in v
          end
  end")
      "这个求值器显然实现了Hardin, Maranget和Pagano的X策略 " (Cites '(22 "第6节")) ".")
   (H3. "对应于CAM的抽象机" #:id "cam-machine")
   (P "和" (Ref "cbn-cbv") ", " (Ref "cls") "与" (Ref "secd") "一样, 我们可以对"
      (Ref "cam-evaluator") "的求值器进行闭包转换 (对它的可表达值去函数化), "
      "把它变换为延续传递风格, 再对它的延续去函数化. "
      "得到的抽象机如下, 其中" $t "表示项, " $v "表示可表达值, " $k "表示求值上下文, "
      $s "表示可表达值的栈."
      (Ul
       (Li "源语法:"
           (MB (Grammar (list $t $n (Lam $t) $t0t1 $nil:tt (Prim "cons" $t_1 $t_2)
                              (Prim "car" $t) (Prim "cdr" $t)))))
       (Li "可表达值 (单位值, 序对和闭包) 和求值上下文:"
           (MB (Tab "right center left"
                    (list $v $::= (&\| $null (Pr $v_1 $v_2) (Clo $v $t)))
                    (list $k $::= (: (&\| (K "CONT0") (K "CONT1" $t $k) (K "CONT2" $k)
                                          (K "CONT3" $t $k))
                                     $\|))
                    (list $ $ (&\| (K "CONT4" $k) (K "CONT5" $k) (K "CONT6" $k))))))
       (Li "初始转移, 转移规则 (两种), 以及最终转移:"
           (MB (Rules "solid none none none none none none solid none none none none none solid"
                      (list $t $=>eval (Tup $t $null $nil (K "CONT0")))
                      (list (Tup $n $v $s $k) $=>eval (Tup $k (appl $gamma $n $v) $s))
                      (list (Tup (Lam $t) $v $s $k) $=>eval (Tup $k (Clo $v $t) $s))
                      (list (Tup $nil:tt $v $s $k) $=>eval (Tup $k $null $s))
                      (list (Tup $t0t1 $v $s $k) $=>eval
                            (Tup $t_0 $v (&:: $v $s) (K "CONT1" $t_1 $k)))
                      (list (Tup (Prim "cons" $t_1 $t_2) $v $s $k) $=>eval
                            (Tup $t_1 $v (&:: $v $s) (K "CONT3" $t_2 $k)))
                      (list (Tup (Prim "car" $t) $v $s $k) $=>eval
                            (Tup $t $v $s (K "CONT5" $k)))
                      (list (Tup (Prim "cdr" $t) $v $s $k) $=>eval
                            (Tup $t $v $s (K "CONT6" $k)))
                      (list (Tup (K "CONT1" $t $k) $v (&:: $v^ $s)) $=>cont
                            (Tup $t $v^ (&:: $v $s) (K "CONT2" $k)))
                      (list (Tup (K "CONT2" $k) $v^ (&:: (Clo $v $t) $s)) $=>cont
                            (Tup $t (Pr $v $v^) $s $k))
                      (list (Tup (K "CONT3" $t_1 $k) $v (&:: $v^ $s)) $=>cont
                            (Tup $t_1 $v^ (&:: $v $s) (K "CONT4" $k)))
                      (list (Tup (K "CONT4" $k) $v (&:: $v^ $s)) $=>cont
                            (Tup $k (Pr $v^ $v) $s))
                      (list (Tup (K "CONT5" $k) (Pr $v_1 $v_2) $s) $=>cont (Tup $k $v_1 $s))
                      (list (Tup (K "CONT6" $k) (Pr $v_1 $v_2) $s) $=>cont (Tup $k $v_2 $s))
                      (list (Tup (K "CONT0") $v $nil) $=>cont $v))))))
   (MB (Tab "left right center left"
            (list (Mtext "其中") (appl $gamma $0 (Pr $v_1 $v_2)) $= $v_2)
            (list $ (appl $gamma $n (Pr $v_1 $v_2)) $= (appl $gamma (&- $n $1) $v_1))))
   (P "变量" $n "由它的de Bruijn索引表示, 抽象机由两个互递归的转移函数组成. "
      "第一个转移函数作用于由一个项, 一个可表达值, 一个可表达值的栈和一个求值上下文"
      "组成的四元组. 第二个转移函数作用于由一个求值上下文, 一个可表达值和一个可表达值的栈"
      "组成的三元组.")
   (P "这个抽象机体现了CAM的求值模型. 当然, 可以选用比" (Code "CONT0") ", "
      (Code "CONT1") "等更直观的名字.")
   (H2. "结论与问题" #:id "conclusion")
   (P "我们给出了函数式求值器与抽象机之间一种构造性的, 机械的, 通用的对应. "
      "这种对应建立在现成的程序变换之上: 闭包转换, CPS变换, 去函数化, 以及内联. "
      "{原注: 事实上, Krivine机器的push-enter特色就是通过在" (Ref "krivine-machine")
      "中内联" (Code "apply_cont") "得到的.} "
      "我们展示了如何重构已知的机器 (Krivine的机器, CEK机器, CLS机器和SECD机器), "
      "以及如何构造新的机器. 反过来, 我们揭示了已知抽象机的指称内容. "
      "我们证明了Krivine的抽象机和CEK机器对应于λ演算的典范求值器. "
      "我们还证明了它们互为对偶, 因为它们对应于同一种直接风格中的按名调用求值器和按值调用求值器. "
      "{原注: 事实上, 可以说它们对应于同一个求值器, 意思是在闭包转换之后, "
      "Krivine的机器由按名调用CPS变换得到, 而CEK机器由按值调用CPS变换得到 " (Cites 23)
      ". 我们在姊妹篇 " (Cites 1) " 中详细阐述这一点.} "
      "用指称语义的术语 " (Cites 26 32) " 来说, Krivine的机器和CEK机器对应于λ演算的标准语义, "
      "而CLS机器和SECD机器对应于λ演算的栈语义. "
      "最后, 我们展示了对应于CAM的抽象机, 这让读者处于一个新的位置, "
      "来回答一个反复出现的问题: CLS机器究竟更接近CAM, 还是更接近SECD机器.")
   (P "在我们看来, 函数式求值器与抽象机之间的这种对应, "
      "在指称定义与抽象机的定义之间架起了一座可靠的桥梁. "
      "一方面, 它让人们能够以函数式解释器的形式辨认出一个抽象机的指称内容. "
      "另一方面, 它给出了一种精确而通用的配方, 可以从一个带有任意给定计算单子 " (Cites 27)
      " 的求值器出发, 构造出任意多个抽象机的新变体 (例如, 带替换或环境的, 或者带栈的), "
      "或者任意多个新的抽象机.")
   (P (B "致谢: ") "我们感谢Małgorzata Biernacka和Henning Korsholm Rohde及时的意见.")
   (H2 "参考文献" #:attr* '((id "references")))
   (Bib
    (list "Mads Sig Ager, Dariusz Biernacki, Olivier Danvy, and Jan Midtgaard. "
          "From interpreter to compiler and virtual machine: a functional derivation. "
          "Technical Report BRICS RS-03-14, DAIMI, Department of Computer Science, "
          "University of Aarhus, Aarhus, Denmark, March 2003.")
    (list "Anindya Banerjee, Nevin Heintze, and Jon G. Riecke. Design and correctness of program "
          "transformations based on control-flow analysis. In Naoki Kobayashi and Benjamin C. Pierce, "
          "editors, Theoretical Aspects of Computer Software, 4th International Symposium, TACS 2001, "
          "number 2215 in Lecture Notes in Computer Science, Sendai, Japan, October 2001. Springer-Verlag.")
    (list "Hans-J. Boehm, editor. Proceedings of the Twenty-First Annual ACM Symposium on Principles "
          "of Programming Languages, Portland, Oregon, January 1994. ACM Press.")
    (list "Rod M. Burstall and John Darlington. A transformational system for developing recursive "
          "programs. Journal of ACM, 24(1):44&ndash;67, 1977.")
    (list "Guy Cousineau, Pierre-Louis Curien, and Michel Mauny. The categorical abstract machine. "
          "Science of Computer Programming, 8(2):173&ndash;202, 1987.")
    (list "Pierre Crégut. An abstract machine for lambda-terms normalization. In Mitchell Wand, editor, "
          "Proceedings of the 1990 ACM Conference on Lisp and Functional Programming, "
          "pages 333&ndash;340, Nice, France, June 1990. ACM Press.")
    (list "Pierre-Louis Curien. Categorical Combinators, Sequential Algorithms and Functional "
          "Programming. Progress in Theoretical Computer Science. Birkhäuser, 1993.")
    (list "Pierre-Louis Curien and Hugo Herbelin. The duality of computation. In Philip Wadler, editor, "
          "Proceedings of the 2000 ACM SIGPLAN International Conference on Functional Programming, "
          "SIGPLAN Notices, Vol. 35, No. 9, pages 233&ndash;243, Montréal, Canada, September 2000. "
          "ACM Press.")
    (list "Olivier Danvy. Back to direct style. Science of Computer Programming, "
          "22(3):183&ndash;195, 1994.")
    (list "Olivier Danvy. A lambda-revelation of the SECD machine. Technical Report BRICS RS-02-53, "
          "DAIMI, Department of Computer Science, University of Aarhus, Aarhus, Denmark, "
          "December 2002.")
    (list "Olivier Danvy and Andrzej Filinski. Representing control, a study of the CPS "
          "transformation. Mathematical Structures in Computer Science, 2(4):361&ndash;391, 1992.")
    (list "Olivier Danvy and John Hatcliff. CPS transformation after strictness analysis. "
          "ACM Letters on Programming Languages and Systems, 1(3):195&ndash;212, 1993.")
    (list "Olivier Danvy and John Hatcliff. On the transformation between direct and continuation "
          "semantics. In Stephen Brookes, Michael Main, Austin Melton, Michael Mislove, and "
          "David Schmidt, editors, Proceedings of the 9th Conference on Mathematical Foundations of "
          "Programming Semantics, number 802 in Lecture Notes in Computer Science, "
          "pages 627&ndash;648, New Orleans, Louisiana, April 1993. Springer-Verlag.")
    (list "Olivier Danvy and Lasse R. Nielsen. Defunctionalization at work. In Harald Søndergaard, "
          "editor, Proceedings of the Third International Conference on Principles and Practice of "
          "Declarative Programming, pages 162&ndash;174, Firenze, Italy, September 2001. ACM Press. "
          "Extended version available as the technical report BRICS RS-01-23.")
    (list "Matthias Felleisen and Matthew Flatt. Programming languages and lambda calculi. "
          "Unpublished lecture notes. "
          (Url "http://www.ccs.neu.edu/home/matthias/3810-w02/readings.html")
          ", 1989&ndash;2003.")
    (list "Matthias Felleisen and Daniel P. Friedman. Control operators, the SECD machine, and the "
          "λ-calculus. In Martin Wirsing, editor, Formal Description of Programming Concepts III, "
          "pages 193&ndash;217. Elsevier Science Publishers B.V. (North-Holland), Amsterdam, 1986.")
    (list "Andrzej Filinski. Representing monads. In Boehm " (Cites 3) ", pages 446&ndash;457.")
    (list "Cormac Flanagan, Amr Sabry, Bruce F. Duba, and Matthias Felleisen. The essence of "
          "compiling with continuations. In David W. Wall, editor, Proceedings of the ACM "
          "SIGPLAN'93 Conference on Programming Languages Design and Implementation, "
          "SIGPLAN Notices, Vol. 28, No 6, pages 237&ndash;247, Albuquerque, New Mexico, "
          "June 1993. ACM Press.")
    (list "Daniel P. Friedman, Mitchell Wand, and Christopher T. Haynes. Essentials of Programming "
          "Languages, second edition. The MIT Press, 2001.")
    (list "Chris Hankin. Lambda Calculi, a guide for computer scientists, volume 1 of Graduate Texts "
          "in Computer Science. Oxford University Press, 1994.")
    (list "John Hannan and Dale Miller. From operational semantics to abstract machines. "
          "Mathematical Structures in Computer Science, 2(4):415&ndash;459, 1992.")
    (list "Thérèse Hardin, Luc Maranget, and Bruno Pagano. Functional runtime systems within the "
          "lambda-sigma calculus. Journal of Functional Programming, 8(2):131&ndash;172, 1998.")
    (list "John Hatcliff and Olivier Danvy. A generic account of continuation-passing styles. "
          "In Boehm " (Cites 3) ", pages 458&ndash;471.")
    (list "Jean-Louis Krivine. Un interprète du λ-calcul. Brouillon. Available online at "
          (Url "http://www.logique.jussieu.fr/~krivine") ", 1985.")
    (list "Peter J. Landin. The mechanical evaluation of expressions. The Computer Journal, "
          "6(4):308&ndash;320, 1964.")
    (list "Robert E. Milne and Christopher Strachey. A Theory of Programming Language Semantics. "
          "Chapman and Hall, London, and John Wiley, New York, 1976.")
    (list "Eugenio Moggi. Notions of computation and monads. Information and Computation, "
          "93:55&ndash;92, 1991.")
    (list "Lasse R. Nielsen. A denotational investigation of defunctionalization. Technical Report "
          "BRICS RS-00-47, DAIMI, Department of Computer Science, University of Aarhus, Aarhus, "
          "Denmark, December 2000.")
    (list "Gordon D. Plotkin. Call-by-name, call-by-value and the λ-calculus. Theoretical "
          "Computer Science, 1:125&ndash;159, 1975.")
    (list "John C. Reynolds. Definitional interpreters for higher-order programming languages. "
          "Higher-Order and Symbolic Computation, 11(4):363&ndash;397, 1998. Reprinted from the "
          "proceedings of the 25th ACM National Conference (1972).")
    (list "Amr Sabry and Matthias Felleisen. Reasoning about programs in continuation-passing style. "
          "Lisp and Symbolic Computation, 6(3/4):289&ndash;360, 1993.")
    (list "David A. Schmidt. Denotational Semantics: A Methodology for Language Development. "
          "Allyn and Bacon, Inc., 1986.")
    (list "Guy L. Steele Jr. and Gerald J. Sussman. The art of the interpreter or, the modularity "
          "complex (parts zero, one, and two). AI Memo 453, Artificial Intelligence Laboratory, "
          "Massachusetts Institute of Technology, Cambridge, Massachusetts, May 1978.")
    (list "Joseph Stoy. Some mathematical aspects of functional programming. In John Darlington, "
          "Peter Henderson, and David A. Turner, editors, Functional Programming and its "
          "Applications. Cambridge University Press, 1982.")
    (list "Joseph E. Stoy. Denotational Semantics: The Scott-Strachey Approach to Programming "
          "Language Theory. The MIT Press, 1977.")
    (list "Christopher Strachey. Fundamental concepts in programming languages. Higher-Order and "
          "Symbolic Computation, 13(1/2):1&ndash;49, 2000.")
    (list "Philip Wadler. The essence of functional programming (invited talk). In Andrew W. Appel, "
          "editor, Proceedings of the Nineteenth Annual ACM Symposium on Principles of Programming "
          "Languages, pages 1&ndash;14, Albuquerque, New Mexico, January 1992. ACM Press.")
    (list "Mitchell Wand. A short proof of the lexical addressing algorithm. Information Processing "
          "Letters, 35:1&ndash;5, 1990.")
    (list "Glynn Winskel. The Formal Semantics of Programming Languages. Foundation of Computing "
          "Series. The MIT Press, 1993."))
   )))
