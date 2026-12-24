#lang racket
(provide jgs_p11)
(require "jgs_defs.rkt")
;program fragments inside mathematics; strings become typewriter text
(define (K . x*)
  (apply : (map (lambda (x) (if (string? x) (Tt (string-replace x " " "&nbsp;")) x)) x*)))
;spaced application, thinner than (&split n)
(define ((thin w) f . x*)
  (apply : (add-between (cons f x*) (Mspace #:attr* `((width ,w))))))
(define Ap (thin "0.15em"))
(define split2 (thin "0.3em"))
(define (Script s) (Mi s #:attr* '((mathvariant "script"))))
(define-bigop*
  (Sqcup (Mo "&bigsqcup;"))
  (Sqcap (Mo "&#10757;")))
(define $sqsub (Mo "&sqsub;"))
(define-infix* (&sqsub $sqsub))
(define $empty-set (: $lc0 $rc0))
(define $wp (Mi "&weierp;"))
(define (Pow x) (app $wp x))
(define $Nat (Script "N"))
(define $Int (Script "Z"))
(define $tri (Mo "&#9655;"))
(define-infix* (&tri $tri))
(define $=>* (^ $=> (Mo "*")))
(define $=>+ (^ $=> (Mo "+")))
(define $i+1 (&+ $i $1))
(define $j+1 (&+ $j $1))
(define $j-1 (&- $j $1))
(define $s+1 (&+ $s $1))
;aligned equations: (list lhs rhs [side]), lhs #f repeats only the sign, lhs 'where drops the sign
(define (EqT #:attr* [attr* '()] . row*)
  (apply Tab #:attr* `((columnspacing "0.4em 0.4em 2em") (rowspacing "0.6ex") . ,attr*)
         "left center left left"
         (map (lambda (r)
                (define w? (eq? (car r) 'where))
                (list (if (or w? (not (car r))) "" (car r))
                      (if w? "" $=)
                      (cadr r)
                      (if (null? (cddr r)) "" (caddr r))))
              row*)))
;cases with both columns aligned to the left
(define-syntax-rule (LChoice (x ...) ...)
  (: $lc (Tab "left left" (list x ...) ...)))
(define (If . x*) (apply Txt "若&nbsp;" x*))
(define $otherwise (Mtext "否则"))
(define (Where . x*) (apply Txt "其中&nbsp;" x*))
;chapter 14
(define $poly (It "poly"))
(define $succs (It "successors"))
(define $div (It "div"))
(define $FD (It "FD"))
(define $ac (It "ac"))
(define (PP i) (_ :pp i))
(define (VS i) (_ :vs i))
(define (BB i) (_ (Tt "bb") i))
(define (X i) (_ :x i))
(define (D i) (_ :d i))
(define ~v (Oline :v))
(define ~d (Oline :d))
(define ~d^ (^ ~d $prime))
(define :seq (Tt "seq"))
(define $PPoint (Rm "PPoint"))
(define $VDesc (Rm "VDesc"))
(define $Value (Rm "Value"))
(define $BlockDesc (It "BlockDesc"))
(define $AsgDesc (It "AsgDesc"))
(define $ExpDesc (It "ExpDesc"))
(define $decrease (It "decrease"))
(define $? (Mi "?"))
(define ($?of V) (app $? V))
(define (Desc x k-1 k+1) ;(d1, ..., d_{k-1}, x, d_{k+1}, ..., dm)
  (tu0 (D $1) $..h (D k-1) x (D k+1) $..h (D $m)))
(define (Flow i j d) (&: (tu0 (PP i) (PP j)) d))
(define (Sel v k) (: v $darr k))
;chapter 15
(define $even (It "even"))
(define $odd (It "odd"))
(define $EvenOdd (It "EvenOdd"))
(define $sharp (Mo "#"))
(define $f# (^ $f $sharp))
(define $g# (^ $g $sharp))
(define-syntax-rule (define-set* (id str) ...)
  (begin (define id (Rm str)) ...))
(define-set*
  ($Scheme0Val "Scheme0Val") ($Scheme1Val "Scheme1Val") ($SchemeExpr "SchemeExpr")
  ($PEValue0 "PEValue0") ($BindingTime "BindingTime") ($Closure "Closure")
  ($Var "Var") ($Label "Label") ($LabelSet "LabelSet") ($Names "Names")
  ($ResEnv "ResEnv") ($VarEnv "VarEnv")
  ($Proj "Proj") ($FuncName "FuncName") ($FunEnv "FunEnv") ($BTEnv "BTEnv")
  ($Fun "Fun") ($Monodivision "Monodivision"))
(define $Scheme1Val* (^ $Scheme1Val (Mo "*")))
(define :pgm (Tt "pgm"))
(define :body (Tt "body"))
(define :body_i (_ :body $i))
(define :f_i (_ :f $i))
(define :x_ij (_ :x (: $i $j)))
(define :xl (^ :x $ell))
(define :e_1 (_ :e $1))
(define :e_2 (_ :e $2))
(define :e_3 (_ :e $3))
(define :e_i (_ :e $i))
(define :e_j (_ :e $j))
(define :e_n (_ :e $n))
(define :e_m (_ :e $m))
(define :e_a (_ :e $a))
(define :vv (Tt "vv"))
(define $lam-x (K $lambda :xl "." :e))
(define $lam-x... (K $lambda :xl "." $..h))
(define $app12 (K "(" :e_1 " " :e_2 ")"))
(define $P_e (_ (Script "P") $e))
(define $P_v (_ (Script "P") $v))
(define $B_e (_ (Script "B") $e))
(define $B_v (_ (Script "B") $v))
(define $B_d (_ (Script "B") $d))
(define $B_dd (_ (Script "B") (It "dd")))
(define $B_pe (_ (Script "B") (It "pe")))
(define $B_pv (_ (Script "B") (It "pv")))
(define $Eval (Script "E"))
(define (Sem F e . x*) (apply Ap (: F (&db0 e)) x*))
(define (Pe e . x*) (apply Sem $P_e e $phi $rho x*))
(define (Pv e . x*) (apply Sem $P_v e $phi $rho x*))
(define (Be e) (Sem $B_e e $psi $tau $delta))
(define (Bv e x) (Sem $B_v e $psi $tau $delta x))
(define (Bd e . x*) (apply Sem $B_d e $psi $tau $delta x*))
(define (Bdd e . x*) (apply Sem $B_dd e $psi $tau $delta x*))
(define (Bpe e) (Sem $B_pe e $psi $tau))
(define (Bpv e) (Sem $B_pv e $psi $tau :g))
(define :if123 (K "if " :e_1 " " :e_2 " " :e_3))
(define :callf (K "(call " :f_i " " :e_1 " " $..h " " :e_a ")"))
(define :opf (K "(op " :e_1 " " $..h " " :e_a ")"))
(define :lamf (K "(" $lam-x ")"))
(define :letf (K "(let (x " :e_1 ") e)"))
(define j=1 (&= $j $1))
(define i=1 (&= $i $1))
(define $ABS (It "ABS"))
(define $ID (It "ID"))
(define $LEFT (It "LEFT"))
(define $RIGHT (It "RIGHT"))
(define $TAG (It "TAG"))
(define $STRUCT (It "STRUCT"))
(define $sl (app $STRUCT $LEFT))
(define $sr (app $STRUCT $RIGHT))
(define $Intc (It "Int"))
(define $Bl (It "Bl"))
(define $Nil (It "Nil"))
(define $Cons (It "Cons"))
(define $End (It "End"))
(define $More (It "More"))
(define (Con c x) (split2 c x))
(define $gamma_a (_ $gamma $a))
(define $gamma_b (_ $gamma $b))
(define $gamma_c (_ $gamma $c))
(define $gamma_d (_ $gamma $d))
(define $gamma_e (_ $gamma $e))
(define $gamma_i (_ $gamma $i))
(define $gamma_n (_ $gamma $n))
(define $gamma^ (^ $gamma $prime))
(define (Mu x . b*) (: $mu x (Mo ".") (apply : b*)))
(define $sum-c (sum i=1 $n (: (_ $c $i) $i* $gamma_i)))
(define (To x v) (&\|-> x v))
;framed tables of mathematics
(define (Boxed #:cols [cols #f] #:rows [rows "solid"] align . row*)
  (keyword-apply Tab '(#:attr*)
                 `(((frame "solid") (rowlines ,rows)
                    ,@(if cols `((columnlines ,cols)) '())))
                 align row*))
(define (Bnf s) (ang0 (Rm s)))
(define (Lattice h . x*) (apply diagram 220 h x*))
(define (Edge x1 y1 x2 y2) (:seg x1 y1 x2 y2))
;a body element may be a list of elements
(define (flat . x*)
  (append-map (lambda (x) (if (or (null? x) (pair? (car x))) x (list x))) x*))
(define jgs_p11
  (flat
   (PartH "V" "高级主题")
   (Ch "14" "部分求值的终止性")
   (P "许多部分求值器的终止性质并不完美, 其中最严重的是, 不能保证它们在所有静态输入上都终止. "
      "部分求值器在不完全信息的基础上做推测性求值, 这使得它们比标准求值器更容易陷入无限循环. "
      "例如, 当非平凡的部分求值器无法判定条件表达式的守卫条件时, 它会归约两个分支. "
      "换一种说法, 部分求值比标准求值更加急切.")
   (P "对于一个改进程序的自动工具而言, 不终止是极为不幸的行为. "
      "如果由部分求值器生成的编译器继承了它可疑的终止性质, 问题就更加严重. "
      "这样的编译器几乎毫无价值: 非专家用户完全不知道该如何修改那个使得编译器循环的源程序. "
      "一种反对意见是: 某些语言, 例如PL/I, 其静态语义可能就允许编译时循环, 但是在本章中, 我们关心的是"
      (Em "杜绝") "部分求值的不终止. 在另一种设定下, 可以设想允许了解情况的用户推翻特化器的保守假设, "
      "以获得额外的静态计算.")
   (P "在简要描述在线部分求值器所用的终止策略之后, 我们在" (SecRef "4")
      "的离线框架中分析部分求值不终止的问题. 然后, 我们开发一个解决终止问题的绑定时间分析.")
   (Sec "14.1" "在线部分求值器的终止性")
   (P "在线部分求值器采用若干技术来确保终止. 大多数会查阅某种形式的计算历史, "
      "它在特化过程中得到维护, 据此作出折叠和展开的决定. 当特化期间遇到一个调用时, 要做的决定是: "
      "这个调用应该展开吗; 如果不, 应该生成" (Em "特化到何种程度") "的剩余调用?")
   (P "这里有几个众所周知的权衡. 过于随意地展开可能导致特化时的无限循环, 甚至不生成任何剩余代码. "
      "生成过于特化 (即包含过多静态数据) 的剩余调用可能导致无穷大的剩余程序; "
      "而另一个极端, 即生成过于一般的剩余调用, 可能导致几乎没有或完全没有加速.")
   (P "从最早的部分求值文章开始, 人们就设计了各种启发式方法来引导在线的调用展开. "
      "没有递归就不可能发生无限展开; 所以特化器常常将函数或过程调用中遇到的参数的大小和/或结构与其前驱的相比较, "
      "并用比较的结果来决定是否展开, 以及若不展开, 应将该调用泛化到何种程度. 已有文献描述了各种策略, 其中一些相当精巧 "
      (Cites 19 75 112 158 178 230 235 267 269 281) ".")
   (Sec "14.2" "离线部分求值器的终止性")
   (P "在离线部分求值中, 本质上必须做出同样的决定, 有着同样的权衡. 一个区别在于, "
      "这是由BTA (绑定时间分析) 完成的预处理工作. BTA根据" (Em "输入") "变量的划分, 计算"
      (Em "所有") "程序变量的划分. 在特化时, 这种将变量 (从而将计算) 分为静态或动态的分类被盲目地遵守"
      -- "因此, 何时特化这种至关重要的决定都封装在计算出的划分之中.")
   (P "在关于离线部分求值终止性的文献中, 包括本章在内, 重点在于递增的和递减的静态变量之间的区别 "
      (Cites 117 130 246) ". (一个例外是Holst的" (Em "穷人的泛化")
      ", 它泛化所有没有控制决定依赖于其上的变量. 这并不" (Em "保证")
      "终止, 但是这种启发式方法或许有一些实用价值.)")
   (SSec "14.2.1" "问题的表述")
   (P "选择划分时有多少自由? 一个不可或缺的要求是它必须是" (Em "同余的")
      ": 任何依赖于动态变量的变量本身必须归为动态. (没有这一点, 代码生成是不可能的.) "
      "此外, 有些同余的划分是坏的, 因为它们导致无穷的剩余程序, 如" (SecRef "4.4.5") "的例子所见.")
   (P "划分也可以用来作出注解, 指明何时可以安全地压缩转移 (展开) 而不引起代码重复或计算重复. "
      "有用性在实践中也是相关的: 如果一个变量是死的, 即没有计算依赖于它, 那么它应该归为动态. "
      "在" (SecRef "4") "中, 人们发现这一原则对于特化较大的命令式程序至关重要.")
   (P "既然确保有限的特化远比其他问题困难, 我们将专注于它, 而忽略其他问题. 回忆" (SecRef "4")
      ", 特化的程序有限当且仅当其特化的程序点的集合" $poly "有限. 于是我们忽略代码生成和转移压缩的问题. "
      "因此, 我们已将问题归结为如下:")
   (Blockquote
    (P "给定程序输入的一个划分, 找到所有变量的一个划分, 它")
    (Ol (Li "是同余的;")
        (Li "是有限的, 也就是对于所有输入数据, 可达的特化的程序点的集合" $poly "都是有限的; 并且其中")
        (Li "尽可能多的变量被归为" (Q "静态") ".")))
   (P "同余的有限划分是可以达到的目标, 因为将" (Em "所有")
      "变量归为动态是同余的, 而且的确会确保终止 (这是一个根本不产生特化的平凡解). "
      "因此, 主要的问题是将" (Q "刚好") "足够的变量归为动态以确保同余性和有限性. "
      "第3点确保特化器执行最大量的计算, 从而提高剩余程序的效率, 并在可能时避免平凡解.")
   (SSec "14.2.2" "问题分析")
   (P "给定一个程序" :p ", 一个划分, 以及静态程序输入" (VS $0) ", " (SecRef "4")
      "将所有可达的特化的程序点的集合" $poly "定义为满足以下条件的最小集合:"
      (Ul (Li (tu0 (PP $0) (VS $0)) "在" $poly "之中, 其中" (PP $0) "是" :p "的初始程序点; 并且")
          (Li "如果" (&in (tu0 :pp :vs) $poly) ", 那么" (app $succs (tu0 :pp :vs)) "是" $poly "的子集"))
      "其中" (&= (app $succs (tu0 :pp :vs))
                 (setE (tu0 (PP $1) (^ :vs $prime)) $..h (tu0 (PP $n) (^ :vs $prime))))
      "是从" (tu0 :pp :vs) "开始并持续到由" :pp "起始的基本块末尾的计算中可达的程序点的静态部分的集合. "
      "显然, " $poly "有限当且仅当所有静态变量只取有限多个不同的值.")
   (Hd "有界静态变化")
   (P "某些源程序变量只能取有限多个不同的值. 一个例子是从不改变的静态程序输入. "
      "另一个例子是在执行期间可以改变, 但其值总是某个静态输入的子结构的变量. 这个想法可以形式化如下.")
   (P (SecRef "4.4.6") "中的绑定时间分析算法构造一个同余但并不总是有限的划分" $div
      ". 让我们说一个变量" (X $k) "具有" (Em "有界静态变化") ", 如果 (1) 它被" $div
      "归为静态; 并且 (2) 对于任何静态程序输入" (VS $0) ", 以下集合是有限的:"
      (MB (setI (_ :v $k)
                (&in (tu0 :pp (par0 (: (_ :v $1) $..h (_ :v $k) $..h (_ :v $n)))) $poly)) ".")
      "因此, 我们的目标是一个程序分析, 它通过识别出某些变量具有有界静态变化, 将它们归为" (Q "静态")
      ", 并将所有其他变量归为" (Q "动态") ", 来构造一个更好的划分.")
   ((Example "14.1")
    "考虑以下程序, 并假设已知" (Code "x") "是静态的. " (Code "y") "应该如何归类?"
    (CodeB "      y := 0;
loop: x := x-1;
      y := y+2;
      if x&ne;0 goto loop else exit;
exit: ...")
    "将" (Code "y") "归为静态既不违反同余性, 也不违反有限性, 因为如果" (Code "x") "的初始值是" $n
    ", 那么赋值" (Code "y:=y+2") "只执行" $n "次. 于是在整个计算中, " (Code "y") "的值以" (&i* $2 $n)
    "为界. 注意到, 尽管对于" (Code "x") "的任何一个值, " (Code "y") "都有一个界, 但是" (Code "y")
    "并不存在一致的界."
    (P "如果" (Code "x") "是动态的, 情况就不同了: 我们失去了迭代次数的界. 因此" (Code "y")
       "是无界的, 尽管" (SecRef "4.4.6") "中的绑定时间分析会称其为静态的. 故而, 为了符合有限性判据, "
       (Code "y") "应该归为动态."))
   (Hd "有限向下封闭性")
   (P "我们如何选择划分以使" $poly "有限? 利用实践中使用的许多值domain都是有限向下封闭的这一事实, "
      "可以做出识别有界静态变化等性质的程序分析.")
   ((Definition "14.1")
    "带有偏序" $< "的集合" $D "是" (Em "有限向下封闭的") ", 当且仅当"
    (: $forall (&in $x $D) $: (setI $y (&< $y $x))) "是有限的.")
   (P "一个平凡的推论是, 不存在无穷下降链, 也就是满足: 对于" (&>= $i $1) ", " (&in $v_i $D) "且"
      (&> $v_i (_ $v $i+1)) "的序列" (&cm $v_1 $v_2 $v_3 $..h) ".")
   (Hd "例子")
   (Ul (Li "带有通常的序" $< "的自然数集" $Nat "是有限向下封闭的.")
       (Li "带有通常的序" $< "的整数集" $Int (Em "不是") "有限向下封闭的, 因为"
           (: $forall (&in $x $Int) $: (setI $y (&< $y $x))) "是" (Em "无限的") ".")
       (Li "如果定义" (&< $x $y) "的意思是" (Em $x "是" $y "的子结构")
           ", 那么有限树的集合是有限向下封闭的. 有限列表和S-表达式的集合, 以及其他常见的有限代数结构, 也是如此."))
   (P "既然变量的值只能减小有限多次, 对于每次迭代都有一个静态变量减小的循环, 我们就得到了其迭代次数的一个界. 正如"
      (ERef "例子" "14.1") "的第一部分所见, 这可以限定其他变量在该循环中能够增大的次数.")
   (P "有限向下封闭的性质对于这一推理至关重要, 这意味着我们的方法对于, 比如说, 整数类型不起作用. "
      "因此, 在本章余下的部分中, 我们假设所有数字都是自然数.")
   (Sec "14.3" "确保终止的绑定时间分析")
   (P "在本节中, 我们开发一个新的算法, 与" (SecRef "4.4.6")
      "中的算法不同, 它产生同余且总是有限的划分. 变量将被归入三类之一: " (Em "静态")
      ", 意即保证它只取有限多个值, 且可以在部分求值时计算 (同余性); 或者" (Em "可疑")
      ", 意即它不依赖于动态变量, 但是(尚)不知道它是否具有有界静态变化; 或者" (Em "动态") ".")
   (P "(注意, 前面的章节对于术语" (Q "静态") "采取了更为宽松的态度.) 我们的定义并不意味着静态变量不能增长, "
      "只是说对于任何静态程序输入, 所有变化都必须是有界的.")
   (P "为了确保有限性, 可能有必要将某些可疑变量重新归为动态, 而这可能导致更多的重新归类以重新建立同余性. "
      "例如, 一个变量如果在循环内增大, 它就是可疑的. 如果某个有界的静态变量在同一循环中真正减小, 那么其增长就是有限度的; "
      "如果不然, 它必须归为动态.")
   (P "下面我们呈现一个分析, 它收集关于程序中变量之间的依赖和大小关系的信息. 从这一分析的结果, "
      "将大致以如下方式找到确保终止的划分:"
      (Ol (Li "将所有依赖于动态输入变量的变量归为动态. 将所有非动态的变量归为可疑.")
          (Li "一个只依赖于自身和静态变量的可疑变量" (Code "x") "被重新归为静态, 如果"
              (Blockquote "每当" (Code "x") "在一个循环中增大, 就有某个静态变量减小. (特殊情形: "
                          (Code "x") "从不在循环中增大.)"))
          (Li "当步骤2不再适用时, 将余下的可疑变量重新归为动态.")))
   (SSec "14.3.1" "重要概念")
   (Hd "句法和语义")
   (P "回忆一下, 具有输入变量" (: (X $1) $..h (X $k)) "的流程图程序由一个" (Code "read") "语句"
      (K "read " (X $1) " " $..h " " (X $k) ";") "和其后的一列带标号的基本块"
      (: (K (_ :l $0) ":" (BB $0)) (Mtext "&nbsp;") (K (_ :l $1) ":" (BB $1)) (Mtext "&nbsp;") $..h
         (Mtext "&nbsp;") (K (_ :l $n) ":" (BB $n)))
      "构成. 如果程序具有变量" (&cm (X $1) $..h (X $m)) " (" (&>= $m $k) "), 那么一个" (Em "存储") ~v
      "由值的" $m "元组" (&= ~v (tu0 (_ :v $1) $..h (_ :v $m))) "表示. 下面我们将使用" (SecRef "3.3.3")
      "中给出的流程图程序的数学语义.")
   (Hd "依赖")
   (P "如果" (Code "y") "出现在" (Code "e") "中, 那么在只有一个赋值的序列" (Code "x := e") "上, 变量" (Code "x")
      (Em "依赖") "于变量" (Code "y") ". 此外, 在序列" (K (_ :seq $1) "; " (_ :seq $2)) "上, "
      (Code "x") "依赖于" (Code "y") ", 如果以下条件之一成立:"
      (Ol (Li "在" (_ :seq $1) "上" (Code "z") "依赖于" (Code "y") ", 且在" (_ :seq $2) "上"
              (Code "x") "依赖于" (Code "z") ";")
          (Li "在" (_ :seq $1) "上" (Code "x") "依赖于" (Code "y") ", 且" (Code "x") "在" (_ :seq $2)
              "中没有被赋值.")))
   (P "沿着流程图中的标号路径" (&cm (_ :l $1) (_ :l $2) $..h (_ :l $i)) ", 变量" (Code "x") (Em "依赖") "于变量"
      (Code "y") ", 当且仅当在" (&cm (_ :l $1) $..h) "处的赋值的拼接上, " (Code "x") "依赖于" (Code "y") ".")
   (Hd "循环")
   (P (Em "循环") "是满足" (&= (_ :l $1) (_ :l $i)) "的标号序列" (&cm (_ :l $1) (_ :l $2) $..h (_ :l $i))
      ". 注意, 我们并不禁止对于" (&<= $1 $j $i) "有" (&= (_ :l $j) (_ :l $1)) ". 当沿着一个循环" (Code "y") "依赖于"
      (Code "y") (Em "并且") "其值在每次迭代中增长时, 变量" (Code "y") "在该循环中" (Em "增大")
      ". 类似地, 如果沿着循环" (Code "x") "依赖于" (Code "x") "且其值在每次迭代中变小, 那么" (Code "x")
      "在该循环中" (Em "减小") ". 在" (ERef "例子" "14.1") "中, " (Code "y") "在循环中增大, 而" (Code "x") "减小.")
   ((Example "14.2")
    "考虑以下程序片段:"
    (CodeB "a: x := x-1;
   y := y+2;
   if e" (Sub "1") " goto a else b;
b: x := x+2;
   y := y-1;
   if e" (Sub "2") " goto a else b;")
    "在循环" (&cm :a :a) "中, " (Code "x") "减小而" (Code "y") "增大. 注意, 在循环" (&cm :a :b :a)
    "中, 两个变量都增大. 无论程序的其余部分是什么样子, 两个变量都应该归为动态.")
   (SSec "14.3.2" "大小和依赖分析")
   (P "在本节中, 我们分析沿着流程图中各种程序控制路径" (&cm (PP $i) (PP $i+1) $..h (PP $j)) ", 程序变量"
      (: (X $1) $..h (X $m)) "之间的依赖和大小变化. 一个" (Em "流描述") "具有形式"
      (Flow $i $j (tu0 (D $1) $..h (D $m))) ". 每个" (D $k) "描述变量" (X $k) "在路径末尾的值对于路径开头的变量"
      (: (X $1) $..h (X $m)) "的依赖.")
   (Hd "变量描述")
   (P "变量描述具有以下三种形式之一: " (&= :d (app $I $V)) ", " (&= :d (app $E $V)) ", 或者"
      (&= :d (app $D $V)) ", 其中" (: $V $sube (&= (Rm "VarIndex") (setE $1 $..h $m))) ". " $VDesc
      "是所有变量描述的集合.")
   (P "当变量" (X $i) "由" :d "描述时, 它依赖于那些满足" (&in $j $V) "的变量" (X $j) ". 字母" $I ", " $E ", 或者" $D
      "描述" (X $i) "的大小和诸" (X $j) "的大小之间的关系: " $D "表示" (Em "严格递减 (Decreasing)") ", " $E "表示"
      (Em "非递增, 即小于或等于 (Equal)") ", 而" $I "表示" (Em "(可能)递增 (Increasing)")
      ". 另外, 当一个值既增大又减小时, 我们将其归为递增.")
   (P "给定形式为" (Flow $i $j ~d) "的流描述, 下表总结了如何解释" ~d "的元素 (回忆" (Sel ~v $k) "选取" ~v "的第" $k "个分量):"
      (MB (Tab "left left left"
               (list (&= (D $k) (app $D $V))
                     (Txt "意即&nbsp;" (&< (Sel (_ ~v $j) $k) (Sel (_ ~v $i) $s)))
                     (Txt "对于所有&nbsp;" (&in $s $V)))
               (list (&= (D $k) (app $E $V))
                     (Txt "意即&nbsp;" (&<= (Sel (_ ~v $j) $k) (Sel (_ ~v $i) $s)))
                     (Txt "对于所有&nbsp;" (&in $s $V)))
               (list (&= (D $k) (app $I $V))
                     (Txt "意即&nbsp;" (Sel (_ ~v $j) $k) "&nbsp;依赖于&nbsp;" (Sel (_ ~v $i) $s))
                     (Txt "对于所有&nbsp;" (&in $s $V))))))
   (P "我们用" ($?of $V) "表示" (app $I $V) ", " (app $E $V) ", 或者" (app $D $V) "之中的任何一个. 注意特殊情形"
      (&= $V $empty-set) ". 这意味着" (X $i) (Em "不") "依赖于任何变量, 因而是常量. 任何描述" ($?of $empty-set)
      "都将正确地描述赋予常量值的效果, 例如" (K (X $i) " := 42") ".")
   (Hd "流描述")
   (P "给任意两个程序点" (PP $i) "和" (PP $j) "关联一个变量的描述, 就得到形式为" (Flow $i $j ~d) "的" (Em "流描述")
      ", 其中" (&= ~d (tu0 (D $1) $..h (D $m))) ". 因此, 流描述的类型是" (&c* $PPoint $PPoint (^ $VDesc $m))
      ". 这种形式的流描述意味着, 在一个可能的计算"
      (MB (&-> (tu0 (PP $i) (_ ~v $i)) $..h (tu0 (PP $j) (_ ~v $j))))
      "中, " (_ ~v $j) "对" (_ ~v $i) "的依赖由" (tu0 (D $1) $..h (D $m))
      "描述. 注意, 我们也包括不从初始程序点开始的计算.")
   (SSec "14.3.3" "所有可能计算的流描述")
   (P "我们现在定义流描述的集合" (&: $FD (Pow (&c* $PPoint $PPoint (^ $VDesc $m)))) ", 它刻画所有可能的计算. " $FD
      "将是三元组" (Flow $i $j ~d) "的集合, 其中" ~d "描述从" (PP $i) "到" (PP $j)
      "的一条可能路径末尾处的程序变量与该路径开头处的变量值之间的依赖关系.")
   (P "注意, " $FD "是有限的, 因为只有有限多个不同的三元组 (尽管有无穷多条路径). 我们用 (独立于存储的) "
      (_ $ac $i) "来近似控制函数" $c_i ", 其定义为:"
      (MB (EqT (list (_ $ac $i) (setE (_ :l $j) (_ :l $k))
                     (If (&= (BB $i) (K $..h "; if e then goto " (_ :l $j) " else goto " (_ :l $k)))))
               (list (_ $ac $i) (setE (_ :l $j)) (If (&= (BB $i) (K $..h "; goto " (_ :l $j)))))
               (list (_ $ac $i) $empty-set (If (&= (BB $i) (K $..h "; return e"))))))
      "并且由以下两条规则归纳地定义" $FD ":"
      (Ol (Li "对于所有程序点" (PP $i) ", "
              (&in (Flow $i $i (tu0 (app $E (setE $1)) $..h (app $E (setE $m)))) $FD) ".")
          (Li "如果" (&in (Flow $i $j ~d) $FD) ", " (&in (PP $q) (_ $ac $j)) ", 并且"
              (&= ~d^ (Sem $BlockDesc (BB $j) ~d)) ", 那么" (&in (Flow $i $q ~d^) $FD) ".")))
   (P "函数" $BlockDesc "计算一个基本块对存储描述" ~d "的效果, 其定义如下:"
      (MB (EqT (list (Sem $BlockDesc (K (_ :a $1) "; " $..h "; " (_ :a $n)) ~d)
                     (Ap (par0 (&compose (: $AsgDesc (&db0 (_ :a $n))) $..h (: $AsgDesc (&db0 (_ :a $1))))) ~d))
               (list (Sem $AsgDesc (K (X $k) " := e") ~d)
                     (Desc (Sem $ExpDesc :e ~d) (&- $k $1) (&+ $k $1)))
               (list 'where (Where (&= ~d (tu0 (D $1) $..h (D $m)))))
               (list (Sem $ExpDesc (K :e_1 " + " :e_2) ~d) (app $I (&union $V_1 $V_2)))
               (list 'where (Where (&= ($?of $V_1) (Sem $ExpDesc :e_1 ~d)) ",&nbsp;"
                                   (&= ($?of $V_2) (Sem $ExpDesc :e_2 ~d))))
               (list (Sem $ExpDesc (K "sub1 e") ~d) (app $decrease (Sem $ExpDesc :e ~d)))
               (list (Sem $ExpDesc (K "cons " :e_1 " " :e_2) ~d) (Sem $ExpDesc (K :e_1 " + " :e_2) ~d))
               (list (Sem $ExpDesc (K "hd e") ~d) (Sem $ExpDesc (K "sub1 e") ~d))
               (list (Sem $ExpDesc (X $p) ~d) (Sel ~d $p))
               (list (Sem $ExpDesc (K "&lt;constant>") ~d)
                     (Txt ($?of $empty-set) "&nbsp;(选择" $I ",&nbsp;" $E ",&nbsp;还是" $D "无关紧要)"))))
      (MB (Tab #:attr* '((rowlines "solid") (columnlines "solid")) "left center center center"
               (list :d (app $I $V) (app $E $V) (app $D $V))
               (list (app $decrease :d) (app $I $V) (app $D $V) (app $D $V))))
      (Code "cons") "的情形是递增函数的典型, 而" (Code "hd") "的情形是递减函数的典型.")
   (SSec "14.3.4" "绑定时间分析算法")
   (P "设给定一个具有基本块"
      (: (K (PP $0) ":" (BB (PP $0))) (Mtext "&nbsp;") (K (PP $1) ":" (BB (PP $1))) (Mtext "&nbsp;") $..h
         (Mtext "&nbsp;") (K (PP $n) ":" (BB (PP $n))))
      "的程序. 输入变量是" (: (X $1) $..h (X $k)) ", 其中" (: (X $1) $..h (X $s)) " (" (&<= $s $k) ") 是"
      (Em "可疑的") ". (在有界性得到证明之前, 我们小心地避免使用静态一词.) 下面的算法计算一个保证部分求值终止的划分."
      (Ol (Li "按照上一小节的描述计算" $FD ".")
          (Li "将" (: (X $s+1) $..h (X $k)) "归为动态, 并将所有满足以下条件的变量" (X $j) "也归为动态: 存在"
              (&in $q (setE $0 $..h $n)) "和" (&in $i (setE $s+1 $..h $k)) "使得"
              (MB (&cm (&in (Flow $0 $q (Desc ($?of $V) $j-1 $j+1)) $FD) (&in $i $V)) ".")
              "{译注: 原文此处写作" (&in $i $S) ", 应为笔误.}")
          (Li "将所有尚未归类的变量归为可疑.")
          (Li "将满足以下两个条件的任何可疑变量的集合" $W "重新归为静态:"
              (Ol #:attr* '((type "a"))
                  (Li (: $forall (&in (X $j) $W)) ", " (: $forall (&in (Flow $p $q (Desc ($?of $V) $j-1 $j+1)) $FD))
                      ", " (: $forall (&in $i $V)) ":"
                      (MB (Txt (X $i) "&nbsp;可疑推出&nbsp;" (&in (X $i) $W))))
                  (Li (: $exists (&in $g (setE $1 $..h $m))) "使得: "
                      (Fn "这一步骤的一个推广见" (ExRef "14.8") ".") " "
                      (: $forall (&in (Flow $q $q (Desc (app $I $V) $j-1 $j+1)) $FD)) ":"
                      (MB (Txt (par0 (Txt (&in $j $V) "&nbsp;且&nbsp;" (&in (X $j) $W))) "&nbsp;推出&nbsp;"
                               (par0 (Txt (X $g) "&nbsp;是静态的且&nbsp;" (&= (D $g) (app $D $T)) "&nbsp;且&nbsp;"
                                          (&in $g $T))))))))
          (Li "当步骤4不能再用于将可疑变量重新归为静态时, 将余下的可疑变量重新归为动态."))
      "注意, 步骤4可以一次重新归类一" (Em "集") "可疑变量. 当可疑变量相互依赖而无法" (Q "一次一个")
      "地重新归类时, 这是有用的.")
   (Sec "14.4" "BTA算法的安全性")
   (P "关于上述算法, 需要证明的是, 步骤4的应用不会将任何可以取无穷多个值的变量归为静态. "
      "假设将所有可疑变量重新归为动态而得到的划分保证" $poly "的有限性, 证明步骤4的一次应用不会破坏这一性质.")
   (P "设算法将" (: (X $1) $..h (X $s)) "归为静态而将" (: (X $s+1) $..h (X $m)) "归为动态. 令"
      (&: (_ :div $s) (&-> (^ $Value $m) (^ $Value $s))) "是选取存储" ~v "的静态部分" :vs "的函数. 定义"
      (&=> (tu0 (PP $i) (VS $i)) (tu0 (PP $j) (VS $j))) "成立, 当且仅当"
      (Ol (Li (&in (PP $j) (_ $ac $i)))
          (Li (: $exists ~v $:) " " (&= (VS $i) (app (_ :div $s) ~v)) ", "
              (&= (VS $j) (app (_ :div $s) (app (_ $w $i) ~v))))))
   (P "关系" $=> "近似于" (SecRef "4") "中定义的" (Q "后继")
      "的概念, 因为对于静态条件, 两个分支都会被跟随. 设给定一个程序和静态输入" (VS $0)
      ". 我们将通过证明以下超集有限来说明" $poly "的有限性:"
      (MB (setI (tu0 :pp :vs) (: (tu0 (PP $0) (VS $0)) $=>* (tu0 :pp :vs))))
      "其中" (tu0 (PP $0) (VS $0)) "是初始的特化的程序点.")
   (P "证明用反证法, 所以反过来假设" (setI (tu0 :pp :vs) (: (tu0 (PP $0) (VS $0)) $=>* (tu0 :pp :vs)))
      "是无限的. 那么必定存在一条无穷链, 其中所有" (tu0 (PP $i) (VS $i)) "都不同: "
      (Fn "不难证明 (König引理).")
      (MB (&=> (tu0 (PP $0) (VS $0)) (tu0 (PP $1) (VS $1)) $..h) ".")
      "我们将把这条无穷链称为" (par0 (Mo "*")) ".")
   (P (Em "依赖链") "是满足以下条件的自然数序对的序列"
      (&tri (tu0 $i_1 $k_1) (tu0 $i_2 $k_2) $..h) ":"
      (Ol (Li (: (tu0 (PP $i_1) (VS $i_1)) $=>+ (tu0 (PP $i_2) (VS $i_2)) $=>+ $..h))
          (Li "对于" (&= $j (&cm $1 $2 $..h)) ":"
              (let ((kj+1 (_ $k $j+1)))
                (MB (&cm (&in (&: (tu0 (PP $i_j) (PP (_ $i $j+1))) ~d) $FD)
                         (&= ~d (Desc (app $I $V) (&- kj+1 $1) (&+ kj+1 $1)))
                         (&in $k_j $V)) ".")))))
   (P "在依赖链的定义中, 诸" $i "是" (par0 (Mo "*")) "的索引. 对于每个" $j ", " (X (_ $k $j+1)) "依赖于" (X $k_j)
      "且大于它. 注意到依赖链的任何子链本身也是依赖链.")
   (P "存在任意长的依赖链. 理由: 假设它们有最大长度" $K
      ". 变量在有限个位置被赋予常量值 (输入变量的初始绑定以及(可能的)对常量表达式的赋值). "
      "而且, 由基本块定义的存储变换的数目也是有限的. 根据值domain的有限向下封闭性质, 应用至多" $K
      "个连续的递增存储变换只能导致有限个不同的值. " (Fn "见" (ExRef "14.6") "."))
   (P "从任意长的依赖链的存在, 我们可以断定存在任意长的" (Em "自依赖") "链, 其形式为"
      (&tri (tu0 $i_1 $k) (tu0 $i_2 $k) $..h) ", 满足" (&= (PP $i_1) (PP $i_2) $..h)
      ", 因为只有有限多个不同的程序点和变量. 对于二元的自依赖链" (&tri (tu0 $i_1 $k) (tu0 $i_2 $k))
      ", 我们有 (根据依赖链的定义) " $FD "中一个形式为" (Flow $i $i ~d) "的元素, 其中"
      (&= ~d (Desc (app $I $V) (&- $k $1) (&+ $k $1))) ", " (&in $k $V) ", 并且对于这样的" $k ", BTA的步骤4b提供了一个"
      $g "使得" (&= (D $g) (app $D $T)) ", " (&in $g $T) ", " (X $g) "静态.")
   (P "这一事实产生了任意长的链"
      (MB (&> (Sel (VS $i_1) $g) (Sel (VS $i_2) $g) $..h))
      "其长度无界, 这与有限向下封闭性质矛盾, 从而完成证明.")
   (Sec "14.5" "练习")
   ((Ex "14.1") "在" (ERef "例子" "14.1") "和" (ERef "例子" "14.2") "的程序上执行" (SecRef "14.3.4") "的绑定时间分析算法.")
   ((Ex "14.2") (SecRef "4.4.5") "中声称, 不存在总是保证终止且从不进行不必要泛化的可计算的BTA. "
                "通过从停机问题归约来证明这一点. 说明去掉两个要求中的任何一个都会使该问题可计算.")
   ((Ex "14.3") "考虑mix等式 (" (ERef "定义" "4.2") "). 假设mix是" (SecRef "4")
                "中描述的部分求值器, 是否存在一个程序使得左边循环而右边终止?")
   ((Ex "14.4") "证明91函数和Ackermann函数对于任何输入都终止. 91函数:"
                (MB (&= (app $f $x)
                        (LChoice ((&- $x (Mn "10")) (If (&> $x (Mn "100"))))
                                 ((app $f (app $f (&+ $x (Mn "11")))) $otherwise))))
                "Ackermann函数:"
                (let ((ack (It "ack")))
                  (MB (&= (appl ack $m $n)
                          (LChoice ((&+ $n $1) (If (&= $m $0)))
                                   ((appl ack (&- $m $1) $1) (If (&conj (&!= $m $0) (&= $n $0))))
                                   ((appl ack (&- $m $1) (appl ack $m (&- $n $1)))
                                    (If (&conj (&!= $m $0) (&!= $n $0)))))))))
   ((Ex "14.5") "构造一个程序和一个有限划分, 使得将某个静态变量重新归为动态会使" $poly "无限.")
   ((Ex "14.6") "找到一个程序和一个划分, 使得" $poly "无限但不存在无穷依赖链.")
   (let ((B1 (_ (Rm "B") $1)) (B2 (_ (Rm "B") $2)))
     ((Ex "14.7") "设" B1 "和" B2 "是划分, 令" (&sqcup B1 B2) "是这样的划分: 它将变量" (X $i) "归为静态当且仅当"
                  (X $i) "在" B1 "和" B2 "中都是静态的, 并令" (&sqcap B1 B2) "是这样的划分: 如果" (X $i) "在" B1 "和" B2
                  "中的至少一个之中是静态的, 则将" (X $i) "归为静态. 假设" B1 "和" B2 "都是同余的和有限的."
                  (Ol (Li (&sqcap B1 B2) "同余吗? 它有限吗?")
                      (Li (&sqcup B1 B2) "同余吗? 它有限吗?"))))
   ((Ex "14.8") "在BTA算法中, 步骤4b可以放宽为:"
                (MB (Tab "left"
                         (list (&cm (: $forall (&in (Flow $q $q ~d) $FD))
                                    (&= ~d (Desc (app $I $V) $j-1 $j+1)) (&in $j $V)))
                         (list (Txt "推出&nbsp;" (: $exists (&in $g (setE $1 $..h $m)) $:
                                                    (&cm (&= (D $g) (app $D $T)) (&in $g $T)))
                                    ",&nbsp;" (X $g) "&nbsp;静态"))))
                (Ol (Li "找到使放宽的算法产生与原算法不同的结果的程序.")
                    (Li "证明放宽的算法仍然是安全的.")))
   (Ch "15" "程序分析")
   (P "自动的" (Em "程序分析") "的目的是在不实际执行程序, 也不使用其输入的情况下, 获得关于程序执行的某些信息. "
      "这种信息的典型例子有: " (Q "变量" (Code "y") "的值总是偶整数") "以及" (Q "变量" (Code "g") "的值永远不会是lambda抽象" $lam-x)
      ". 该信息必须对于程序的所有可能的执行都有效.")
   (P "本章解释称为" (Em "抽象解释") "的程序分析方法论, 并讨论一些与部分求值相关的程序分析: 重新审视Scheme0程序的绑定时间分析 ("
      (SecRef "5.2") "), 并呈现高阶语言的闭包分析. 我们展示如何结合这些分析以得到高阶语言Scheme1的绑定时间分析. "
      "最后, 我们呈现Launchbury的基于投影的部分静态结构的绑定时间分析.")
   (Sec "15.1" "抽象解释")
   (P "考虑一个算术表达式, 例如" (Code "8 + 3") ", 假设我们想知道其结果是偶数还是奇数. 我们可以具体地对其求值, "
      "得到具体的数字11, 它是奇数. 然而, 我们也可以用奇偶性 (即" $even "(偶)和" $odd "(奇)) 来" (Em "抽象")
      "值8和3, 转而考虑问题" (&+ $even $odd) ". 这可以抽象地求值, 给出抽象的结果" $odd ".")
   (P "显然, 也可以考虑其他抽象, 以获得关于表达式的不同信息, 例如它的符号. 对此, 我们将抽象地对"
      (&+ (It "positive") (It "positive")) "求值, 产生" (It "positive") ".")
   (P "重要的观察是, 我们既有" (Em "值") " (例如8) 的抽象版本, 也有值上的" (Em "运算") " (例如" (Q $+)
      ") 的抽象版本. 下表定义了" (setE $even $odd) "上的抽象加法和乘法:"
      (let ((T (lambda (op a b c d)
                 (Boxed "left left left" #:cols "solid none"
                        (list op $even $odd) (list $even a b) (list $odd c d)))))
        (MB ((&split 16) (T $+ $even $odd $odd $even) (T $c* $even $even $even $odd)))))
   (P "将抽象求值的想法应用于程序, 我们就得到" (Em "抽象解释")
      ": 程序可以具体地或抽象地解释. 命令式程序的抽象解释由Sintzoff引入 " (Cites 251) ", 并由Cousot和Cousot "
      (Cites 65 64) " 以及Nielson " (Cites 198 200) " 深入研究. 这里我们概述函数式程序的抽象解释, 其先驱是Mycroft "
      (Cites 197) ".")
   (SSec "15.1.1" "变量, 条件表达式, 和函数")
   (P "表达式可以包含变量: " (Code "x * 3 + 7") ". 这个表达式的普通求值依靠一个环境来提供" (Code "x")
      "的一个(具体)值, 比如8, 并使用这个值来对表达式求值. 这个表达式的抽象求值自然依靠一个" (Em "抽象环境") "来提供"
      (Code "x") "的一个抽象值, 比如" $even ".")
   (P "继续奇偶性的例子, 我们令" $EvenOdd "表示抽象的奇偶性的集合. 到目前为止, 我们有" (&in (&cm $even $odd) $EvenOdd)
      ", 但是我们将看到" $EvenOdd "必须还有两个元素: 一个是因为条件表达式 (本小节), 另一个是因为递归定义 (下一小节).")
   (P "考虑一个条件表达式, 例如" (Code "if e then 3 else 2") ". 显然, 第一个分支的抽象值是" $odd ", 而第二个分支的是" $even
      ", 但是整个表达式的抽象值是什么? 如果我们能够判定条件" (Code "e") "是真还是假, 那就没有问题, 但是一般而言我们不能.")
   (P "因此, 我们能给出的最好描述是" (Q "它或为" $even "或为" $odd)
      ": 我们一无所知, 但是到目前为止, 我们缺少一种表达这一点的方式. 我们被迫引入一个新的抽象值" (&in $top $EvenOdd)
      " (读作" (Q "top") ") 来表示知识的缺失.")
   (P "我们还为" (&sube (setE $even $odd $top) $EvenOdd) "配备一个序" $sqsube ", 使得" (&sqsub $even $top) "且"
      (&sqsub $odd $top) ". 当" (&sqsube $s $t) ", 也就是" $s "小于或等于" $t "时, 显然" $s "比" $t
      "更精确 (或者说信息更多). 三个抽象值之间的关系可以如下展示, 较小的 (或者说信息更多的) 值位于较大的 (或者说信息更少的) 值之下:")
   (Lattice 90
            (:math 110 14 $top) (:math 50 72 $even) (:math 170 72 $odd)
            (Edge 100 26 58 58) (Edge 120 26 162 58))
   (P "设" (&cm $s $t) "是两个抽象值. 那么它们有一个" (Em "最小上界") ", 记作" (&sqcup $s $t) ". 它是大于或等于" $s "和" $t
      "两者的最小元素. 现在, " (&sqsube $s $t) "意味着" $s "比" $t "更精确 (或者说信息更多), 所以" (&sqcup $s $t) "是" $s "和"
      $t "最好的 (或者说信息最多的) 联合描述. 这允许我们抽象地解释条件表达式" (Code "if e then 3 else 2")
      ": 孤立地考虑其分支, 得到抽象值" $odd "和" $even ", 然后计算" (&sqcup $odd $even) "以得到整个条件表达式的抽象值" $top ".")
   (P "最小上界" (&sqcup $s $t) "也称为" $s "和" $t "的" (Em "lub") "或者" (Em "并 (join)") ".")
   (P "最后, 考虑函数定义" (Code "f(x) = x + 1") ". 当抽象地解释一个涉及此函数的程序时, 我们只需使用对应的"
      (Em "抽象函数") ", 记作" $f# ". 在这个例子中, " (&= (app $f# $X) (&+ $X $odd)) ", 所以"
      (MB (EqT (list (app $f# $X) $odd (If (&= $X $even)))
               (list #f $even (If (&= $X $odd))))))
   (P "总之, 要找到一个表达式的抽象值, 我们首先将每个运算 (例如" $+ "或" $c*
      ") 替换为其抽象版本, 将每个条件表达式替换为其分支的最小上界, 然后对得到的抽象表达式求值. 如果表达式涉及函数应用, "
      "我们只需应用对应的抽象函数, 它通过将函数体变成抽象表达式而得到.")
   (SSec "15.1.2" "递归定义的函数")
   (P "这种方法甚至对于递归定义的函数也有效, 例如"
      (CodeB "g(x) = if x > 17 then x else 8 + g(3*x)")
      "既然" (Code "g") "是递归定义的, 其抽象函数" $g# "也是如此:"
      (MB (&= (app $g# $X) (&sqcup $X (par0 (&+ $even (app $g# (&c* $odd $X)))))) ".")
      "我们现在有了一个描述抽象函数" $g# "的递归等式. 它有解吗? 事实证明答案是" (Q "是")
      ", 只要我们再引入一个新的抽象值" (&in $bottom $EvenOdd) " (读作" (Q "bottom") ") 来代表" (Q "未定义") "或者" (Q "没有值")
      ". 规定对于所有其他抽象值" (&in $s $EvenOdd) "有" (&sqsub $bottom $s) ", 抽象值的完整集合"
      (&= $EvenOdd (setE $bottom $even $odd $top)) "就是:")
   (Lattice 145
            (:math 110 14 $top) (:math 50 72 $even) (:math 170 72 $odd) (:math 110 130 $bottom)
            (Edge 100 26 58 58) (Edge 120 26 162 58) (Edge 58 86 100 118) (Edge 162 86 120 118))
   (P "也就是说, " $EvenOdd "是一个完备格: 由" $EvenOdd "的元素构成的每个集合" $S "都有最小上界" (Sqcup $S) "和最大下界" (Sqcap $S)
      ". 只要抽象运算" $+ "和" $c* "是单调的 (它们的确是), 定义" $g# "的等式 (事实上, 任何抽象函数的) 就因此有一个最小解 "
      (Cites 261) ". 回忆一下, 最小意味着信息最多. 既然这个格具有有限高度, 该解甚至可以在有限时间内找到, "
      "这很重要, 因为程序分析应该总是终止. 出于这个原因, 通常要求抽象值构成一个有限高度的格.")
   (P "在上面" $g# "的例子中, 对于四个可能的参数值列出 (参数, 结果) 序对的表格, 表明" $g# "是" $EvenOdd "上的恒等函数:"
      (MB (EqT (list (app $g# $X) $top (If (&= $X $top)))
               (list #f $even (If (&= $X $even)))
               (list #f $odd (If (&= $X $odd)))
               (list #f $bottom (If (&= $X $bottom))))))
   (P (&= $EvenOdd (setE $bottom $even $odd $top)) "上的抽象加法和乘法由下表定义. 注意, 它们是本节开头给出的表格的扩展."
      (let ((T (lambda (op . r*)
                 (apply Boxed "left left left left left" #:cols "solid none none none"
                        #:rows "solid none none none"
                        (list op $bottom $even $odd $top)
                        (map cons (list $bottom $even $odd $top) r*)))))
        (MB ((&split 12)
             (T $+
                (list $bottom $bottom $bottom $bottom)
                (list $bottom $even $odd $top)
                (list $bottom $odd $even $top)
                (list $bottom $top $top $top))
             (T $c*
                (list $bottom $bottom $bottom $bottom)
                (list $bottom $even $even $even)
                (list $bottom $even $odd $top)
                (list $bottom $even $top $top))))))
   (P "总之, 我们已经看到, 表达式可以抽象地求值, 例如用来知道普通求值的结果将是" $even "还是" $odd
      ". 我们还看到, 由于条件表达式和递归定义的函数, 我们还需要两个抽象值" $top "和" $bottom ", 它们对应于" (Q "没有信息") "和" (Q "未定义") ".")
   (SSec "15.1.3" "抽象和具体化映射")
   (P "非形式地说, 抽象值" $even "表示所有偶数, " $odd "表示所有奇数, " $top "表示所有数, 而" $bottom
      "不表示任何数. 而且, 如果一个数由某个抽象值" (&in $s $EvenOdd) "表示, 那么它也由每个大于" $s ", 也就是不如" $s "精确的抽象值" $t "表示.")
   (P "这些概念可以用一个" (Em "抽象函数") $alpha "和一个" (Em "具体化函数") $gamma "来形式化. 令" (&= $Nat (setE $0 $1 $..h))
      "是自然数集, 并令" (Pow $Nat) "是" $Nat "的幂集, 也就是" $Nat "的子集的集合, 由集合包含" $sube "偏序化.")
   (P "那么, 具体化函数" (&: $gamma (&-> $EvenOdd (Pow $Nat))) "将一个抽象值" $s "映射至由" $s "表示的具体的数的集合" (app $gamma $s)
      ". 反过来, 抽象函数" (&: $alpha (&-> (Pow $Nat) $EvenOdd)) "将一个数的集合" $V "映射至表示该集合中所有数的(最小)抽象值" (app $alpha $V) ".")
   (P "抽象函数和具体化函数必须 (1) 是单调的, 并进一步满足以下要求:"
      (MB (Tab "left left"
               (list (Mtext "(2)") (: $forall (&in $s $EvenOdd) (Mo ".") (&= (app $alpha (app $gamma $s)) $s)))
               (list (Mtext "(3)") (: $forall (&in $V (Pow $Nat)) (Mo ".") (&supe (app $gamma (app $alpha $V)) $V)))))
      "单调性要求 (1) 意味着较大的抽象值表示较大的具体值集合. 要求 (2) 意味着每个抽象值都表示某些东西; "
      "没有多余的抽象值. 要求 (3) 意味着将一个具体值的集合" $V "先抽象再具体化, 给出一个包含" $V "的集合. 换言之, " $V
      "的抽象安全地表示" $V "的所有元素.")
   (P "在" $EvenOdd "的例子中, 具体化函数" $gamma "是"
      (MB (EqT (list (app $gamma $bottom) $empty-set (Mtext "空集"))
               (list (app $gamma $even) (setE $0 $2 $..h) (Mtext "偶数集"))
               (list (app $gamma $odd) (setE $1 $3 $..h) (Mtext "奇数集"))
               (list (app $gamma $top) (setE $0 $1 $2 $3 $..h) (Mtext "所有数的集合"))))
      "使用" $alpha "和" $gamma ", 我们现在可以定义抽象函数" (&: $f# (&-> $EvenOdd $EvenOdd)) "安全地抽象具体函数"
      (&: $f (&-> $Nat $Nat)) "是什么意思. 也就是说, 设" (&in $n $Nat) "是一个具体的数; 它由抽象值" (app $alpha (setE $n))
      "描述. 对于" $f# "的要求是, 具体结果" (app $f $n) "由抽象结果" (app $f# (app $alpha (setE $n))) "安全地表示:"
      (MB (: $forall (&in $n $Nat) (Mo ".")
             (&in (app $f $n) (app $gamma (app $f# (app $alpha (setE $n)))))) "."))
   (SSec "15.1.4" "作为抽象解释的Scheme0绑定时间分析")
   (P "回顾" (SecRef "5.2") "中呈现的Scheme0的绑定时间分析, 我们发现它是一个非常简单的抽象解释. 考虑表达式" (Code "x+8")
      "并假设" (Code "x") "是动态的 (显然, 常量" (Code "8") "是静态的). 也就是说, " (Code "x") "具有绑定时间" $D "而" (Code "8")
      "具有绑定时间" $S ", 所以整个表达式具有绑定时间" (&+ $D $S) ", 即" $D ".")
   (P "在Scheme0中, 每个具有动态子表达式的表达式本身都是动态的, 所以所有抽象运算符都非常简单: "
      "表达式的抽象值是所有子表达式的抽象值的最小上界. 特别地, 函数应用" (Code "(f e)") "的抽象求值不使用" (Code "f")
      "的任何抽象, 只使用" (Code "e") "的绑定时间. 尽管这个分析非常简单, 它给出了相当好的结果, "
      "因为Scheme0是一阶语言, 并且没有部分静态的结构: 一个值要么是完全静态的, 要么是动态的. 因此, 如果" (Code "e") "是动态的, 那么"
      (Code "(f e)") "也将是动态的 (除非函数" (Code "f") "总是忽略其参数).")
   (P "抽象值的集合" (&= $BindingTime (setE $S $D)) "构成简单的格")
   (Lattice 85 (:math 110 14 $D) (:math 110 71 $S) (Edge 110 28 110 57))
   (P "Scheme0的绑定时间分析的另一个特别之处在于, 抽象值并不表示标准求值中使用的值, 而是表示部分求值期间使用的" (Q "值") ".")
   (P "为了大致地将其形式化, 令" $Scheme0Val "表示普通的Scheme0计算中使用的(一阶)值的集合: 数字如1, 符号如" (Code "a") ", 序对如"
      (Code "(1 . a)") ", 列表如" (Code "(a b)") ", 等等. 令" $SchemeExpr "表示(Scheme0)表达式的集合: 数字常量如" (Code "1")
      ", 常量表达式如" (Code "(quote a)") "和" (Code "(quote (1 . a))")
      ", 表达式, 等等. 进一步假设这两个集合不相交, 所以我们可以区分它们的元素. 那么部分求值期间使用的值的集合是"
      (MB (&= $PEValue0 (&union $Scheme0Val $SchemeExpr)) ".")
      "绑定时间" $S "描述一个必定求值为普通值的表达式, 而" $D "描述一个可能归约为剩余表达式或普通值的表达式. 也就是说, " $S "表示"
      $Scheme0Val "中的值, 而" $D "表示所有特化时的值, 包括剩余表达式. 于是抽象和具体化映射为"
      (MB (Lines (&: $gamma (&-> $BindingTime (Pow $PEValue0)))
                 (EqT (list (app $gamma $S) $Scheme0Val)
                      (list (app $gamma $D) $PEValue0))
                 (&: $alpha (&-> (Pow $PEValue0) $BindingTime))
                 (EqT (list (app $alpha $V) $S (If (&= (&cap $V $SchemeExpr) $empty-set)))
                      (list #f $D (If (&!= (&cap $V $SchemeExpr) $empty-set)))))))
   (P "这些函数满足上面" (SecRef "15.1.3") "中的三个要求. 也就是说, (1) 它们是单调的, 并且 (2) "
      (&= (app $alpha (app $gamma $S)) (app $alpha $Scheme0Val) $S) "且"
      (&= (app $alpha (app $gamma $D)) (app $alpha $PEValue0) $D) ". 要求 (3) 可以类似地证明.")
   (Sec "15.2" "闭包分析")
   (P "在一阶语言中, 在诸如" (Code "(f e)") "的应用中被应用的是哪个函数总是清楚的. 在高阶语言中, 情况并非如此. 在应用"
      $app12 "中被应用的是什么函数, 只有当" :e_1 "被求值时才确定.")
   (P (Em "闭包分析") "的目的是在不实际执行程序的情况下计算这一信息. 也就是说, 闭包分析计算" :e_1
      "可能求值为的函数的集合的一个近似 " (Cites 247) ".")
   (P "首先我们呈现闭包分析的各组成部分, 然后我们看看如何将它视为一个抽象解释.")
   (SSec "15.2.1" "高阶语言Scheme1")
   (P "我们描述" (SecRef "10") "中使用的高阶函数式语言Scheme1的闭包分析. 回忆一下, Scheme1程序" :pgm "具有形式:"
      (CodeB "(define (f" (Sub "1") " x" (Sub "11") " ... x" (Sub "1a" (Sub "1")) ")  body" (Sub "1") ")
        &vellip;
(define (f" (Sub "n") " x" (Sub "n1") " ... x" (Sub "na" (Sub "n")) ") body" (Sub "n") ")")
      "每个函数体" :body_i "是一个Scheme1表达式. 表达式的句法如" (FigRef "10.1")
      "所示. 所有lambda抽象以及对应的由lambda约束的变量都以上标" $ell "来" (Em "标号") ". 为简短起见, 在本章中我们说" (Q "lambda")
      "而不说" (Q "lambda抽象") ", 并写" (K "(" $lam-x ")") "而不写" (K "(" (^ (Tt "lambda") $ell) " (x) e)") ".")
   (P "我们区分三种变量: " (Em "函数变量") :x_ij ", " (Em "lambda变量") :xl ", 以及" (Code "let") "变量" :x ". 函数变量" :x_ij
      "是具名函数的形式参数, lambda变量" :xl "由lambda抽象约束, 而" (Code "let") "变量在" (Code "let")
      "表达式中被约束. 所有变量名必须互不相同. 目标函数和基本函数的参数和结果必须是基本值.")
   (SSec "15.2.2" "闭包分析函数")
   (P "假设给定一个具有上述形式的Scheme1程序" :pgm ". 我们想知道在应用" $app12 "中可以应用哪些lambda. 因此我们需要知道"
      :e_1 "可以求值为哪些lambda. 在这个方向上的重要一步是找到变量和应用可以求值为的lambda的集合. 闭包分析基于给出这两种信息的两个映射"
      $phi "和" $rho ", 其中我们将lambda表达式" $lam-x "与其" (Em "标号") $ell "等同. 形式地说, 令"
      (MB (Tab "left center left center left"
               (list :y $in $Var $= (cur0 (Txt :pgm "&nbsp;中的变量")))
               (list $ell $in $Label $= (cur0 (Txt :pgm "&nbsp;中的标号")))
               (list $L $in $LabelSet $= (Pow $Label))
               (list "" "" $Names $= (&union (setE (_ :f $1) $..h (_ :f $n)) $Label))
               (list $phi $in $ResEnv $= (&-> $Names $LabelSet))
               (list $rho $in $VarEnv $= (&-> $Var $LabelSet))))
      $phi "和" $rho "的预期含义是"
      (MB (EqT (list (Ap $phi :f_i) (Txt :f_i "&nbsp;的函数体&nbsp;" :body_i "&nbsp;可以求值为的lambda的集合"))
               (list (Ap $phi $ell) (Txt $lam-x "&nbsp;的体&nbsp;" :e "&nbsp;可以求值为的lambda的集合"))
               (list (Ap $rho :x_ij) (Txt "函数变量&nbsp;" :x_ij "&nbsp;可以被绑定到的lambda的集合"))
               (list (Ap $rho :xl) (Txt "lambda变量&nbsp;" :xl "&nbsp;可以被绑定到的lambda的集合"))
               (list (Ap $rho :x) (Txt :let "&nbsp;变量&nbsp;" :x "&nbsp;可以被绑定到的lambda的集合")))))
   (P "和以前一样, 我们必须满足于" (Em "近似") "的信息, 所以我们实际上只要求集合" (Ap $phi :f_i) (Em "包含") :body_i
      "可以求值为的所有lambda, 对于" $rho "也类似. {译注: 原文此处的" :body_i "写作" :e_i ", 应为笔误.} 因此, "
      (Em "安全性要求") "是: 表达式" :e_1 "的闭包分析必须告诉我们至少" :e_1
      "可以求值为的所有lambda (可能还有更多). 注意, 根据对目标函数的限制, " (&= (Ap $phi (_ :f $1)) $empty-set) "且"
      (&= (Ap $rho (_ :x (: $1 $j))) $empty-set) ". {译注: 原文后一等式的左边写作" (Ap $rho (_ :f $1)) ", 但是" $rho
      "作用于变量, 应为笔误.}")
   (P "在分析中, 标号" $ell "抽象了可以 (在运行时) 由表达式" $lam-x "构建的所有闭包的集合.")
   (let ((l1 (Sup (_ $ell $1))) (l2 (Sup (_ $ell $2))) (l3 (Sup (_ $ell $3))) (l4 (Sup (_ $ell $4)))
         (rho= (lambda (x . l*) (&= (Ap $rho (Tt x)) (if (null? l*) $empty-set (apply setE l*)))))
         (L (lambda (x i b) (K $lambda (^ (Tt x) (_ $ell i)) "." b))))
     ((Example "15.1")
      "考虑以下程序 (上标" $ell "是lambda标号):"
      (CodeB "(define (f x n) ((&lambda;k" l1 ".k x) (if (even n) (&lambda;y" l2 ".y*y) (&lambda;z" l3 ".2*z))))")
      "我们有" (rho= "k" (_ $ell $2) (_ $ell $3)) ", 因为表达式" (Code "(if ...)") "可以求值为" (L "y" $2 "y*y") "以及"
      (L "z" $3 "2*z") ". 而且, 对于所有其他变量" :v "有" (rho= "v") ", " (&= (Ap $phi :f) $empty-set) ", 并且对于所有标号"
      $ell "有" (&= (Ap $phi $ell) $empty-set) "."
      (P "现在考虑等价但更复杂的程序:"
         (CodeB "(define (f x n)   (g ((&lambda;x1" l1 ".&lambda;k" l2 ".k x1) x)
                     (h (even n) (&lambda;x3" l3 ".x3*x3) (&lambda;x4" l4 ".2*x4))))
(define (g k1 z)  (k1 z))
(define (h b c a) (if b c a))")
         "这里我们有" (&= (Ap $rho (Tt "k1")) (Ap $phi (_ $ell $1)) (setE (_ $ell $2))) ", "
         (&= (Ap $rho :z) (Ap $phi :h) (setE (_ $ell $3) (_ $ell $4))) ", " (rho= "c" (_ $ell $3)) ", "
         (rho= "a" (_ $ell $4)) ", 对于所有其他变量" :v "有" (rho= "v") ", 对于所有其他标号" $ell "有"
         (&= (Ap $phi $ell) $empty-set) ", 并且" (&= (Ap $phi :f) (Ap $phi :g) $empty-set) ".")))
   (P "为了一般地计算" $phi "和" $rho ", 我们定义两个分析函数" $P_e "和" $P_v ", 其中" $P_e "称为" (Em "闭包分析函数") "而" $P_v
      "称为" (Em "闭包传播函数") ". 闭包分析函数" $P_e "定义于" (FigRef "15.1") ".")
   (P "其意图是" (Pe :e) "是" :e "可能求值为的lambda的集合 (的一个超集). 变量环境" $rho "使用分析函数" $P_v
      "来定义, 稍后将展示.")
   (P (FigRef "15.1") "中定义" $P_e "的等式的理由如下. 常量不能求值为任何lambda. 变量" :x
      "只能求值为它可以被绑定到的那些lambda, 即" (par0 (Ap $rho :x))
      ". 条件表达式只能求值为两个分支可以求值为的那些lambda. 具名函数" :f_i "的应用可以求值为该函数的体可以求值为的那些lambda, 即"
      (par0 (Ap $phi :f_i)) ". 基本函数必须返回基本值, 所以不能求值为lambda. 标号为" $ell "的lambda表达式只能求值为其自身. 应用"
      $app12 "可以求值为: 当" $lam-x... "是" :e_1 "的一个可能的值时, lambda " $ell "的应用可以求值为的那些lambda. "
      (Code "let") "表达式可以求值为其体可以求值为的那些lambda.")
   ((Fig "15.1" "闭包分析函数" $P_e ".")
    (MB (EqT (list (Pe :c) $empty-set)
             (list (Pe :x) (Ap $rho :x))
             (list (Pe :if123) (&union (Pe :e_2) (Pe :e_3)))
             (list (Pe :callf) (Ap $phi :f_i))
             (list (Pe :opf) $empty-set)
             (list (Pe :lamf) (setE $ell))
             (list (Pe $app12) (: $Union (setI (Ap $phi $ell) (&in $ell (Pe :e_1)))))
             (list (Pe :letf) (Pe :e)))))
   (P "闭包传播函数" $P_v "如" (FigRef "15.2") "所示. 应用" (Pv :e :y) "是在" :e "的求值中变量" :y
      "可以被绑定到的lambda的集合 (的一个超集). 如果" :y "是函数变量" :x_ij ", 那么它只能在函数" :f_i
      "的应用中被绑定到lambda. 类似地, 如果" :y "是lambda变量" :xl ", 那么它只能在标号为" $ell "的lambda表达式" $lam-x...
      "的应用中被绑定到lambda. 如果" :y "是" (Code "let") "变量, 那么它只能在对应的" (Code "let") "中被绑定.")
   ((Fig "15.2" "闭包传播函数" $P_v ".")
    (MB (EqT (list (Pv :c :y) $empty-set)
             (list (Pv :x :y) $empty-set)
             (list (Pv :if123 :y) (&union (Pv :e_1 :y) (Pv :e_2 :y) (Pv :e_3 :y)))
             (list (Pv :callf :y) (&union $L (Pe :e_j)) (If :y "&nbsp;是&nbsp;" :x_ij))
             (list #f $L $otherwise)
             (list 'where (Where (&= $L (Union j=1 $a (Pv :e_j :y)))))
             (list (Pv :opf :y) (Union j=1 $a (Pv :e_j :y)))
             (list (Pv :lamf :y) (Pv :e :y))
             (list (Pv $app12 :y) (&union $L (Pe :e_2))
                   (If :y "&nbsp;是&nbsp;" :xl "&nbsp;且&nbsp;" (&in $ell (Pe :e_1))))
             (list #f $L $otherwise)
             (list 'where (Where (&= $L (&union (Pv :e_1 :y) (Pv :e_2 :y)))))
             (list (Pv :letf :y) (&union $L (Pe :e_1)) (If :y "&nbsp;是&nbsp;" :x))
             (list #f $L $otherwise)
             (list 'where (Where (&= $L (&union (Pv :e_1 :y) (Pv :e :y))))))))
   (P "于是, " (FigRef "15.2") "中定义函数" $P_v "的等式的理由如下. 对常量或变量求值不能绑定变量" :y
      ". 对条件表达式求值可以做出三个子表达式中任何一个可以做出的那些绑定. 应用具名函数" :f_i "会绑定" :y ", 如果它是" :f_i "的参数"
      :x_ij "之一. 在这种情况下, " :y "可以被绑定到参数" :e_j "可以求值为的任何lambda. 此外, " :y
      "可以通过对任何一个参数表达式求值而被绑定. 在lambda抽象中, " :y "可以在体" :e "中被绑定. lambda应用" $app12 "会绑定" :y
      ", 如果它是lambda变量" :xl "且" :e_1 "可以求值为标号为" $ell "的lambda. 在这种情况下, " :y "可以被绑定到参数" :e_2
      "可以求值为的任何lambda. 最后, " (Code "let") "表达式会绑定" :y ", 如果" :y "与被绑定的变量" :x "相同.")
   (SSec "15.2.3" "程序的闭包分析")
   (P "程序的闭包分析应该产生一个尽可能精确的安全描述" (tu0 $phi $rho)
      ". 该描述作为一组规定安全性要求的等式的最小解而得到.")
   (P "如上所述, " $phi "应该将具名函数" :f_i "映射至其体可以求值为的lambda的集合, 即" (Pe :body_i)
      ". 类似地, 它应该将lambda标号" $ell "映射至" $lam-x "的体" :e "可以求值为的lambda的集合, 即" (Pe :e) ".")
   (P "映射" $rho "应该将函数变量" :x "映射至它可以被绑定到的lambda的集合, 即" (Pv :body_i :x) "遍历所有函数体" :body_i "的并. 类似地, "
      $rho "应该将lambda变量" :xl "映射至它可以被绑定到的lambda的集合, 即" (Pv :body_i :xl) "遍历所有函数体" :body_i "的并; 对于"
      (Code "let") "变量也同样.")
   (P "这些要求总结为以下等式:"
      (MB (EqT (list (Ap $phi :f_i) (Pe :body_i))
               (list (Ap $phi $ell) (Pe :e) (Where :e "&nbsp;是&nbsp;" $lam-x "&nbsp;的体"))
               (list (Ap $rho :x) (Union i=1 $n (Pv :body_i :x)) (Txt "对于每个函数变量&nbsp;" :x))
               (list (Ap $rho :xl) (Union i=1 $n (Pv :body_i :xl)) (Txt "对于每个lambda变量&nbsp;" :xl))
               (list (Ap $rho :x) (Union i=1 $n (Pv :body_i :x)) (Txt "对于每个&nbsp;" :let "&nbsp;变量&nbsp;" :x))))
      "这些等式的任何解都是一个安全的分析结果. 最小解是最精确的安全解.")
   (SSec "15.2.4" "作为抽象解释的闭包分析")
   (P "如上所述的闭包分析可以理解为一个抽象解释. 一个抽象值" (&in $L $LabelSet) "是标号的一个集合. 抽象值以包含关系为序: " $L_1
      "小于" $L_2 "当且仅当" (&sube $L_1 $L_2) ". 这使得" $LabelSet
      "成为一个格, 并且直觉上非常合理: 较小的lambda标号集合信息更多, 因为它说的是: " (Em "只有") "这些lambda是可能的.")
   (P "程序的抽象解释产生一个描述" (&in (tu0 $phi $rho) (&c* $ResEnv $VarEnv)) ". 回忆" $ResEnv "和" $VarEnv
      "是 (从函数名和变量名) 到标号集合的映射, 所以描述的集合" (&c* $ResEnv $VarEnv) "可以由逐点的包含来排序, 这使其成为一个格.")
   (let* ((clo (K "(closure " $ell " " :vv ")"))
          (big (lambda (op) (_ op $i))))
     (P "为了大致地形式化抽象函数和具体化函数, 我们必须定义可以出现在" (Em "普通") "的Scheme1求值中的值的集合" $Scheme1Val
        ". 这是(一阶)Scheme0值的集合, 扩展以闭包对象:"
        (MB (EqT (list $Scheme1Val (&union $Scheme0Val $Closure))
                 (list $Closure (setI clo (&cm (&in $ell $Label) (&in :vv $Scheme1Val*))))))
        "有了这一定义, 抽象函数和具体化函数为"
        (MB (Lines (&: $gamma (&-> $LabelSet (Pow $Scheme1Val)))
                   (EqT (list (app $gamma (setE $ell))
                              (&union (setI clo (&in :vv $Scheme1Val*)) $Scheme0Val))
                        (list (app $gamma (: (big $Union) $L_i)) (: (big $Union) (app $gamma $L_i))))
                   (&: $alpha (&-> (Pow $Scheme1Val) $LabelSet))
                   (EqT (list (app $alpha (setE :v)) $empty-set (Txt "当&nbsp;" (&in :v $Scheme0Val)))
                        (list (app $alpha (setE clo)) (setE $ell))
                        (list (app $alpha (: (big $Union) $C_i)) (: (big $Union) (app $alpha $C_i))))))
        "显然" $gamma "和" $alpha "是单调的, 并且不难看出它们也满足对抽象函数和具体化函数的要求 (2) 和 (3)."))
   (Sec "15.3" "高阶绑定时间分析")
   (P "使用闭包分析, " (SecRef "5.2") "中的一阶Scheme0绑定时间分析可以扩展为Scheme1的高阶绑定时间分析. "
      "这给出了一个没有部分静态结构的单变绑定时间分析.")
   (P "在" (SecRef "10.1.4") "中, 我们讨论了Scheme1的绑定时间分析的三个问题. 问题 (1) 是对lambda应用" $app12
      "的处理. 为了解决它, 我们使用" (SecRef "15.2") "的闭包分析, 并简单地令" (Sem $P_e :e_1) "代表" :e_1 "可能求值为的lambda的集合.")
   (P "问题 (2) 是对动态上下文中的lambda的检测. 如果lambda " $lam-x "可能出现在动态上下文中, 那么必须为该lambda生成代码, 所以" :xl
      "必须是动态的, 且其体" :e "处于动态上下文中. 为了检测动态上下文中的lambda, 我们引入一个新的映射" $delta "和一个新的分析函数" $B_d
      " (除了从Scheme0绑定时间分析中已知的映射" $psi "和" $tau "以及函数" $B_e "和" $B_v ").")
   (P "问题 (3) 是" (Code "let") "的绑定时间分析. 在这里的呈现中, 我们使用" (SecRef "10.1.4")
      "中建议的保守规则. 如果特化器不使用基于延续的归约 (" (SecRef "10.5")
      "), 这是不可避免的. 如果特化器使用基于延续的归约, 那么我们可以转而使用" (SecRef "10.5.5") "中更宽松的规则.")
   (SSec "15.3.1" "绑定时间分析映射")
   (P "与Scheme0绑定时间分析一样, 绑定时间domain是" (&= $BindingTime (setE $S $D)) ", 其中" (&< $S $D) ". 该分析使用三个映射" $psi ", "
      $tau ", 和" $delta ", 其预期含义是"
      (MB (EqT (list (Ap $psi :f_i) (Txt :f_i "&nbsp;的体的绑定时间"))
               (list (Ap $psi $ell) (Txt $lam-x "&nbsp;的体&nbsp;" :e "&nbsp;的绑定时间"))
               (list (Ap $tau :x_ij) (Txt "函数变量&nbsp;" :x_ij "&nbsp;的绑定时间"))
               (list (Ap $tau :xl) (Txt "lambda变量&nbsp;" :xl "&nbsp;的绑定时间"))
               (list (Ap $tau :x) (Txt :let "&nbsp;变量&nbsp;" :x "&nbsp;的绑定时间"))
               (list (Ap $delta $ell) (Txt $D ", 若&nbsp;" $lam-x "&nbsp;需要被提升; 否则为&nbsp;" $S))))
      "{译注: 原文第二行的左边写作" (Ap $psi :xl) ", 与" (SecRef "15.3.4") "的等式不一致, 应为笔误.}")
   (P "因此, " $psi "将一个lambda映射至应用它的结果的绑定时间, 而" $tau "是一个" (Em "绑定时间环境")
      ", 它将变量 (无论是由具名函数, lambda, 还是" (Code "let") "约束的) 映射至其绑定时间. 这些映射的用途类似于上面闭包分析中的" $phi
      "和" $rho ". 映射" $delta "用来记录可能出现在动态上下文中的lambda.")
   (SSec "15.3.2" "绑定时间分析函数")
   (P "该分析由一个绑定时间分析函数" $B_e "和一个绑定时间传播函数" $B_v "构成, 与Scheme0绑定时间分析中的函数" $B_e "和" $B_v
      "类似. 此外, 还有一个上下文传播函数" $B_d ", 用于检测动态上下文中的lambda.")
   (P "函数" $B_e "的应用" (Be :e) "求出表达式" :e "在绑定时间环境" $tau "中的绑定时间. 函数" $B_e "定义于" (FigRef "15.3")
      ". 第一, 二, 三, 五个等式的解释与Scheme0的相同. 第四个等式 (函数调用) 陈述, 如果被调用函数的体是动态的, 那么函数调用的结果是动态的. "
      "绑定时间不再能由参数决定, 因为一个静态参数可能是包含自由的动态变量的部分静态lambda. 第六个等式陈述, "
      "如果lambda表达式可能出现在动态上下文中, 那么它是动态的, 否则是静态的. 第七个等式说, 高阶应用" $app12 "的绑定时间是动态的, 如果" :e_1
      "是动态的, 或者如果" :e_1 "可以求值为的任何一个lambda在被应用时给出动态的结果. 第八个等式说, " (Code "let")
      "表达式的绑定时间是动态的, 如果被绑定的表达式" :e_1 "或者体" :e "是动态的.")
   (P "应用" (Bv :e :y) "求出在表达式" :e "的求值期间赋给变量" :y "的值的绑定时间, 其中" :y "可以是函数变量" :x_ij ", lambda变量" :xl
      ", 或者" (Code "let") "变量" :x ". 函数" $B_v "定义于" (FigRef "15.4") ", 其结构和目的与闭包分析中的函数" $P_v "非常相似.")
   (P "应用" (Bdd :e $ell $t) "返回" :e "中的lambda " $lam-x... "的上下文 (" $S "或" $D "), 其中" $t "是" :e "的上下文. 应用"
      (Bd :e $ell) "返回" :e "中的lambda " $lam-x... "的上下文 (" $S "或" $D "), 其中" :e "处于静态上下文中, 所以"
      (&= (Bd :e $ell) (Bdd :e $ell $S)) ".")
   ((Fig "15.3" "Scheme1的绑定时间分析函数" $B_e ".")
    (MB (EqT (list (Be :c) $S)
             (list (Be :x) (Ap $tau :x))
             (list (Be :if123) (&sqcup (Be :e_1) (Be :e_2) (Be :e_3)))
             (list (Be :callf) (Ap $psi :f_i))
             (list (Be :opf) (Sqcup j=1 $a (Be :e_j)))
             (list (Be :lamf) (Ap $delta $ell))
             (list (Be $app12)
                   (&sqcup (Be :e_1) (par0 (Sqcup (setI (Ap $psi $ell) (&in $ell (Sem $P_e :e_1)))))))
             (list (Be :letf) (&sqcup (Be :e_1) (Be :e))))))
   ((Fig "15.4" "Scheme1的绑定时间传播函数" $B_v ".")
    (MB (EqT (list (Bv :c :y) $S)
             (list (Bv :x :y) $S)
             (list (Bv :if123 :y) (&sqcup (Bv :e_1 :y) (Bv :e_2 :y) (Bv :e_3 :y)))
             (list (Bv :callf :y) (&sqcup $t (Be :e_j)) (If :y "&nbsp;是&nbsp;" :x_ij))
             (list #f $t $otherwise)
             (list 'where (Where (&= $t (Sqcup j=1 $a (Bv :e_j :y)))))
             (list (Bv :opf :y) (Sqcup j=1 $a (Bv :e_j :y)))
             (list (Bv :lamf :y) (Bv :e :y))
             (list (Bv $app12 :y) (&sqcup $t (Be :e_2))
                   (If :y "&nbsp;是&nbsp;" :xl "&nbsp;且&nbsp;" (&in $ell (Sem $P_e :e_1))))
             (list #f $t $otherwise)
             (list 'where (Where (&= $t (&sqcup (Bv :e_1 :y) (Bv :e_2 :y)))))
             (list (Bv :letf :y) (&sqcup $t (Be :e_1)) (If :y "&nbsp;是&nbsp;" :x))
             (list #f $t $otherwise)
             (list 'where (Where (&= $t (&sqcup (Bv :e_1 :y) (Bv :e :y))))))))
   ((Fig "15.5" "Scheme1的动态上下文函数" $B_d ".")
    (let ((l^ (^ $ell $prime)))
      (MB (EqT (list (Bd :c $ell) $S)
               (list (Bd :x $ell) $S)
               (list (Bd :if123 $ell) (&sqcup (Bd :e_1 $ell) (Bd :e_2 $ell) (Bd :e_3 $ell)))
               (list (Bd :callf $ell) (Sqcup j=1 $a (Bdd :e_j $ell (par0 (Ap $tau :x_ij)))))
               (list (Bd :opf $ell) (Sqcup j=1 $a (Bd :e_j $ell)))
               (list (Bd (K "(" $lambda (^ :x l^) ".e)") $ell) (Bdd :e $ell (par0 (Ap $delta l^))))
               (list (Bd $app12 $ell) (&sqcup (Bdd :e_1 $ell (par0 (Be :e_1))) (Bdd :e_2 $ell $t)))
               (list 'where (Where (&= $t (Sqcup (setI (Ap $tau :xl) (&in $ell (Sem $P_e :e_1)))))))
               (list (Bd :letf $ell) (&sqcup (Bdd :e_1 $ell (par0 (Ap $tau :x))) (Bd :e $ell)))
               (list (Bdd :e $ell $t) $D (If (&= $t $D) "&nbsp;且&nbsp;" (&in $ell (Sem $P_e :e))))
               (list #f (Bd :e $ell) $otherwise)))))
   (P "{译注: 原文" (FigRef "15.4") "和" (FigRef "15.5") "的" (Code "let") "情形的最后一项写作" (Bv :e_2 :y) "和" (Bd :e_2 $ell)
      ", 但是该表达式的体是" :e ", 应为笔误.}")
   (P "除了由提升lambda抽象引起的复杂之处 (见" (SecRef "10.1.4") ") 以外, Scheme1的绑定时间分析函数" $B_e "和" $B_v
      "与Scheme0的相当类似. 而且, 闭包分析的结果" (Sem $P_e :e) "只用于高阶应用" $app12
      ". 闭包分析给出了一种非常简单的, 本质上一阶的, 将分析扩展到高阶语言的方法. 这种方法对于单变的绑定时间分析效果相当好, "
      "如在Similix中那样, 但是对于其他程序分析可能非常不精确.")
   (SSec "15.3.3" "与真实Similix的比较")
   (P "现在的绑定时间格是" (setE $S $D) ", 其中" $S "是最小元. Similix中使用的绑定时间格是" (setE $bottom $S (It "Cl") $D)
      ", 它区分静态的一阶值与静态的闭包值 " (Cites '(27 "第5.7节")) ". 新的bottom元素" $bottom
      "描述不终止的表达式, 它是必要的, 因为元素" $S "和" (It "Cl") "不可比较.")
   (P "然而, 在Similix中, " (It "Cl") "起着类型的作用而非绑定时间的作用. 它允许特化器在特化期间无需使用类型标签就能区分静态闭包与其他静态数据. 因此, "
      $S "和" (It "Cl") "之间的区分对于纯粹的绑定时间而言并不重要, 在这里被省略了. 的确, 在最近为Similix开发的一个绑定时间分析中, "
      "类型方面和绑定时间方面已经被分离为两个不同的分析.")
   (SSec "15.3.4" "Scheme1程序的绑定时间分析")
   (P "程序的绑定时间分析应该产生一个尽可能精确的安全描述" (tu0 $psi $tau $delta)
      ". 它作为一组规定安全性要求的等式的最小解而得到.")
   (P "首先, " $psi "必须将lambda标号" $ell "映射至" $lam-x "的体的绑定时间" (Be :e) ". {译注: 原文此处漏掉了参数" $delta ".}")
   (P "其次, " $tau "应该将函数变量" :x "映射至其绑定时间, 即它可以被绑定到的值的绑定时间的最小上界 (lub). 而这是"
      (Bv :body_i :x) "遍历程序中所有函数体" :body_i "的lub. {译注: 原文此处写作" (Bv :e :x) ", 应为笔误.} 而且, " $tau
      "应该将lambda变量" :xl "映射至其绑定时间, 即" (Bv :body_i :xl) "遍历所有函数体" :body_i "的lub. 第三, " $delta
      "应该将lambda标号" $ell "映射至" $D ", 如果lambda " $lam-x "处于动态上下文中, 即" (Bd :body_i $ell) "遍历程序中所有函数体"
      :body_i "的lub.")
   (P "这些要求体现于以下等式:"
      (MB (EqT (list (Ap $psi :f_i) (Be :body_i) (Where :body_i "&nbsp;是&nbsp;" :f_i "&nbsp;的体"))
               (list (Ap $psi $ell) (Be :e) (Where :e "&nbsp;是&nbsp;" $lam-x "&nbsp;的体"))
               (list (Ap $tau :x) (Sqcup i=1 $n (Bv :body_i :x)) (Txt "对于每个函数变量&nbsp;" :x))
               (list (Ap $tau :xl) (&sqcup (Ap $delta $ell) (par0 (Sqcup i=1 $n (Bv :body_i :xl))))
                     (Txt "对于每个lambda变量&nbsp;" :xl))
               (list (Ap $tau :x) (Sqcup i=1 $n (Bv :body_i :x)) (Txt "对于每个&nbsp;" :let "&nbsp;变量&nbsp;" :x))
               (list (Ap $delta $ell) (Sqcup i=1 $n (Bd :body_i $ell)))))
      "注意, 如果lambda " $ell "是动态的 (" (&= (Ap $delta $ell) $D) "), 那么根据第二个" $tau "等式, 其变量" :xl "也是动态的 (即"
      (&= (Ap $tau :xl) $D) ").")
   (P "这些联立等式的任何解都是一个安全的分析结果. 最小解是最精确的解.")
   (Sec "15.4" "投影和部分静态数据")
   (P "在迄今为止展示的绑定时间分析中, 只有函数值可以是部分静态的, 而一阶值被视为要么完全静态, 要么动态. 然而, 如" (SecRef "10.6")
      "所概述的, 也可以允许" (Em "部分静态") "的一阶数据结构.")
   (P "例如, 一个值可以是第一个分量静态而第二个分量动态的序对. 另一个典型情形是在解释器中用来表示环境的关联表. "
      "这是(名字, 值)序对的列表, 每个序对具有静态的左分量和动态的右分量.")
   (P "下面我们解释一种对强类型语言中的部分静态数据结构进行绑定时间分析的基于投影的方法. 该方法归功于Launchbury, 而这里的描述基于他的学位论文和书 "
      (Cites 167) ". 本质上我们将" (Em "举例说明") "Launchbury的方法, 并且为简单起见, 我们的表述将不如他的精确.")
   (SSec "15.4.1" "静态投影")
   (P "令" $X "是一个值的domain, 配备以一个序" $sqsub "和一个最小元" $bottom " (意即" (Q "未定义") "或者" (Q "不可用") "). " $X "上的"
      (Em "投影") $gamma "是一个函数" (&: $gamma (&-> $X $X)) ", 使得对于" (&in (&cm $x $y) $X) "满足以下三个条件: (1) "
      (&sqsube (Ap $gamma $x) $x) ", (2) " (&= (app $gamma (Ap $gamma $x)) (Ap $gamma $x)) ", 以及 (3) " (&sqsube $x $y) "推出"
      (&sqsube (par0 (Ap $gamma $x)) (par0 (Ap $gamma $y))) ".")
   (P "如果我们将" (&sqsube $y $x) "读作" (Q $y "是" $x "的一部分") " (其中" $bottom "是" (Q "空的") "或者" (Q "虚无的")
      "部分), 那么要求 (1) 说" $gamma "将值" $x "映射至" $x "的一部分.")
   (P "现在将" (Ap $gamma $x) "想成是" $x "的" (Em "静态部分") ". 那么要求 (1) 说" $x "的静态部分必须的确是" $x
      "的一部分, 要求 (2) 说" $x "的静态部分" (Ap $gamma $x) "的静态部分恰好是" $x "的静态部分, 而要求 (3) 说当" $x "是" $y
      "的一部分时, " $x "的静态部分是" $y "的静态部分的一部分. 这些都是直觉上合理的要求.")
   (P "在这种情况下, 我们称" $gamma "为" (Em "静态投影") ": 挑选出一个值的静态部分的投影.")
   (SSec "15.4.2" "原子类型domain上的投影")
   (P "首先考虑原子数据的类型, 例如" (Code "int") "或" (Code "bool") ". 如果" $X "是类型" (Code "int") "的值的domain, 那么"
      (&= $X (setE $bottom $0 $1 (&- $1) $..h)) ". " $X "上的序非常简单: " (&sqsube $y $x) "当且仅当" (&= $y $bottom) "或者"
      (&= $y $x) ", 所以整数" $x "的静态部分" $y "必定要么是空的, 要么是" $x "本身. 这反映了整数是" (Em "原子值") "这一事实.")
   (P $X "上有无穷多个投影. 例如, 对于每个整数" $i ", 都有一个投影将" $i "映射至自身而将其他一切映射至" $bottom ".")
   (P "然而, 对于绑定时间分析, " $X "上只有两个投影特别有用: " $ABS "和" $ID ", 其中对于所有" (&in $x $X) ","
      (MB (EqT (list (split2 $ABS $x) $bottom) (list (split2 $ID $x) $x)))
      (Em "缺失 (absent)") "投影" $ABS "说" $x "没有任何部分是静态的, 而" (Em "恒等 (identity)") "投影" $ID "说整个" $x
      "都是静态的. 显然, " $ABS "和" $ID "恰好就是Scheme0绑定时间分析 (" (SecRef "5.2") ") 中的绑定时间" $D "和" $S ".")
   (P "和其他函数一样, 投影上的序按照惯例是逐点定义的. 因此" (&sqsub $ABS $ID) ", 这恰好与" (setE $S $D) "上的序" (&< $S $D)
      (Em "相反") ", 也与抽象解释中的通常情形形成对照, 在那里较小的抽象值信息更多. 不过, 这一差异纯粹是形式上的. 我们只需记住, "
      (Em "较大") "的静态投影比较小的" (Em "更好") " (信息更多).")
   (P "通常, 一个domain上只有少数几个投影, 例如上面的" $ABS "和" $ID ", 对于绑定时间分析是有用的. 这些" (Q "有用") "的投影在这里称为"
      (Em "可容许的") "静态投影. 我们将边讲边定义可容许的静态投影的集合, 通过对它们所作用的类型的结构进行归纳 (因此需要强类型).")
   (P "我们定义: 原子类型domain上的可容许静态投影是" $ABS "或" $ID ". 因此它对应于先前使用的绑定时间" $D "和" $S "之一.")
   (SSec "15.4.3" "积类型domain上的投影")
   (P "上面的例子表明, 投影可以描述原子值的绑定时间, 但是它们真正的用处在于复合数据, 例如序对, 它们可以是部分静态的.")
   (P "考虑一个" (Em "积类型") ", 例如" (Code "int * bool") ". 如果" $X "和" $Y "是对应于" (Code "int") "和" (Code "bool")
      "的值domain, 那么类型" (Code "int * bool") "的值的domain是"
      (MB (&= (&c* $X $Y) (setI (tu0 $x $y) (&cm (&in $x $X) (&in $y $Y)))) ".")
      "积domain " (&c* $X $Y) "中的值" $v "具有形式" (&= $v (tu0 $x $y)) ", 并且值是逐分量地排序的, 所以" (tu0 $bottom $bottom)
      "是最小元. 该domain上的以下四个投影特别有用:"
      (MB (Boxed "right left" #:cols "solid" #:rows "solid none none none"
                 (list (: $v $=) (tu0 $x $y))
                 (list (: (app $gamma_a $v) $=) (tu0 $bottom $bottom))
                 (list (: (app $gamma_b $v) $=) (tu0 $x $bottom))
                 (list (: (app $gamma_c $v) $=) (tu0 $bottom $y))
                 (list (: (app $gamma_d $v) $=) (tu0 $x $y))))
      "投影" $gamma_a "说没有分量是静态的; " $gamma_b "说左分量是静态的; " $gamma_c "说右分量是静态的; 而" $gamma_d
      "说两者都是静态的. 可以给这四个投影更有表现力的名字" $ABS ", " $LEFT ", " $RIGHT ", 和" $ID ".")
   (P (&c* $X $Y) "上的静态投影常常可以写成" $X "和" $Y "上投影的" (Em "积") ". 也就是说, 每当" $gamma_1 "是" $X "上的投影且" $gamma_2 "是"
      $Y "上的投影, 它们的积" (&c* $gamma_1 $gamma_2) "就是" (&c* $X $Y) "上的投影, 其定义为"
      (MB (&= (: (par0 (&c* $gamma_1 $gamma_2)) $af (tu0 $x $y))
              (tu0 (split2 $gamma_1 $x) (split2 $gamma_2 $y))) ".")
      "特别地, 上面列出的四个投影是"
      (MB (EqT (list $gamma_a (&c* $ABS $ABS))
               (list $gamma_b (&c* $ID $ABS))
               (list $gamma_c (&c* $ABS $ID))
               (list $gamma_d (&c* $ID $ID)))))
   (P "我们定义: 积类型上的可容许静态投影是分量上的可容许投影的" (Em "积") ".")
   (SSec "15.4.4" "数据类型domain上的投影")
   (let* ((SumT (lambda (a b) (&+ (split2 $Intc a) (split2 $Bl b))))
          (g12 (SumT $gamma_1 $gamma_2))
          (gb^ (_^ $gamma $b $prime)))
     (list
      (P "考虑非递归的数据类型"
         (CodeB "datatype union = Int of int | Bl of bool")
         "其中" (Code "Int") "和" (Code "Bl") "是该数据类型的" (Em "构造子") "或" (Em "标签") ". 如果" $X "和" $Y "是对应于类型"
         (Code "int") "和" (Code "bool") "的值domain, 那么对应于" (Code "union") "的值domain是带标签的和domain"
         (MB (&= (SumT $X $Y)
                 (&union (setE $bottom) (setI (app $Intc $x) (&in $x $X)) (setI (app $Bl $y) (&in $y $Y)))) ".")
         "和domain的值" $v "要么是" $bottom ", 要么具有形式" (&= $v (app $Intc $x)) "和" (&= $v (app $Bl $y)) "之一. 新的值" $bottom
         "小于所有其他值, 相同形式的两个值以第二个分量来比较, 而不同形式的值不可比较. 和domain上有五个特别有用的投影:"
         (let ((row (lambda (g . x*) (list* (: (app g $v) $=) $bottom x*))))
           (MB (Boxed "right center center center" #:cols "solid" #:rows "solid none none none none"
                      (list (: $v $=) $bottom (app $Intc $x) (app $Bl $y))
                      (row $gamma_a $bottom $bottom)
                      (row $gamma_b (app $Intc $bottom) (app $Bl $bottom))
                      (row $gamma_c (app $Intc $x) (app $Bl $bottom))
                      (row $gamma_d (app $Intc $bottom) (app $Bl $y))
                      (row $gamma_e (app $Intc $x) (app $Bl $y)))))
         "投影" $gamma_a "说值没有任何部分是静态的; " $gamma_b "说标签是静态的, 但其他都不是; " $gamma_c "说标签是静态的, 并且如果标签是"
         $Intc ", 那么参数也是静态的; " $gamma_d "说标签是静态的, 并且如果标签是" $Bl ", 那么参数是静态的; 而" $gamma_e
         "说整个值是静态的. 因此" $gamma_a "和" $gamma_e "其实是和domain上的" $ABS "和" $ID ", 而" $gamma_b "的一个合适的名字是" $TAG ".")
      (P "注意, " (Code "union") "类型上存在其他投影, 例如满足" (&= (app gb^ (app $Intc $x)) (app $Intc $bottom)) "和"
         (&= (app gb^ (app $Bl $y)) $bottom) "的" gb^ ". 然而, 这样的投影不大可能作为绑定时间而有用, 因为特化器不容易利用诸如" $Intc
         "的静态标签, 除非" (Em "所有") "标签都是静态的.")
      (P (SumT $X $Y) "上的一些投影可以写成" $X "和" $Y "上投影的" (Em "和") ". 每当" $gamma_1 "是" $X "上的投影且" $gamma_2 "是" $Y
         "上的投影, 它们带标签的和" g12 "就是" (SumT $X $Y) "上的投影, 其定义为"
         (MB (EqT (list (app (par0 g12) $bottom) $bottom)
                  (list (app (par0 g12) (app $Intc $x)) (split2 $Intc (par0 (split2 $gamma_1 $x))))
                  (list (app (par0 g12) (app $Bl $y)) (split2 $Bl (par0 (split2 $gamma_2 $y))))))
         "上面的投影" $gamma_a "不能写成投影的和, 但是其他四个可以:"
         (MB (EqT (list $gamma_a $ABS)
                  (list $gamma_b (SumT $ABS $ABS))
                  (list $gamma_c (SumT $ID $ABS))
                  (list $gamma_d (SumT $ABS $ID))
                  (list $gamma_e (SumT $ID $ID)))))
      (P "我们定义: 数据类型上的可容许静态投影是" $ABS ", 或者构造子的参数类型上的可容许投影的" (Em "和") ".")
      (P "构造子" (&cm $c_1 $..h $c_n) "上的投影" (&cm $gamma_1 $..h $gamma_n) "的和写作" $sum-c ".")))
   (SSec "15.4.5" "递归数据类型domain上的投影")
   (let* ((ListT (lambda (a b) (&+ $Nil (split2 $Cons (par0 (&c* a b))))))
          (Cn (lambda (a b) (appl $Cons a b)))
          (k0 (&= $k $0)))
     (list
      (P "考虑" (Em "递归数据类型")
         (CodeB "datatype intlist = Nil | Cons of (int * intlist)")
         "它定义整数列表的类型. 它与上一小节的数据类型定义相当类似, 除了递归: " (Code "intlist") "被用来定义其自身这一事实.")
      (P "如果改写成" (Code "datatype intlist = " $mu "T. Nil | Cons of (int * T)") ", 我们就可以使用递归运算符" $mu
         "来强调递归. 如果" $X "是对应于" (Code "int") "的值domain, 那么对应于" (Code "intlist")
         "的值domain是递归定义的domain {译注: 原文此处的" (Code "int") "写作" (Code "Int") ", 应为笔误.}"
         (MB (&= (Mu $V (ListT $X $V)) (Union k0 $inf (app (^ $F $k) (setE $bottom)))) ",")
         "其中" (&= (app $F $V) (ListT $X $V)) ". 也就是说, 该类型的值是"
         (setE $bottom $Nil (Cn $bottom $bottom) (Cn $1 $bottom) (Cn $1 $Nil) (Cn $1 (Cn $2 $Nil)) $..h)
         ", 即类型" (Code "int") "的值的有限和部分列表.")
      (P "在递归定义的domain上有三个特别有用的投影:"
         (let ((v^ (^ $v $prime)))
           (MB (Boxed "right center center center" #:cols "solid" #:rows "solid none none"
                      (list (: $v $=) $bottom $Nil (Cn $x v^))
                      (list (: (app $gamma_a $v) $=) $bottom $bottom $bottom)
                      (list (: (app $gamma_b $v) $=) $bottom $Nil (Cn $bottom (Ap $gamma_b v^)))
                      (list (: (app $gamma_c $v) $=) $bottom $Nil (Cn $x (Ap $gamma_c v^))))))
         "投影" $gamma_a "说值没有任何部分是静态的; " $gamma_b "说标签是静态的, 并且列表尾部中有" $gamma_b "那么多是静态的; 而" $gamma_c
         "说标签, 列表头部, 以及列表尾部中" $gamma_c "那么多是静态的. 因此" $gamma_a "是递归定义的domain上的" $ABS ". 投影" $gamma_b
         "说标签是静态的, 并且对于列表尾部也同样成立, 所以整个列表的" (Em "结构") "必定是已知的. 因此" $gamma_b "的一个合适的名字是" $STRUCT
         ". 注意, 当结构是静态的时, 特别地, 列表的" (Em "长度") "在部分求值期间将是已知的. 投影" $gamma_c
         "说标签和列表头部是静态的, 并且对于列表尾部也同样成立, 所以一切都是静态的. 形式地说, " (&= $gamma_c $ID) ", 即递归定义的domain上的恒等函数.")
      (P "当考虑递归定义的数据类型上的投影时, 我们要求它们是像上面的" $gamma_b "和" $gamma_c "那样的" (Em "均匀投影")
         ". 它们必须以与对待整个列表相同的方式来对待类型为" (Code "intlist") "的递归分量" --
         "我们只想考虑在数据结构的每个递归层次上都相同的绑定时间性质.")
      (P (Code "intlist") "上的非" $ABS "均匀投影具有形式" (Mu $gamma (ListT $gamma^ $gamma)) ", 其定义为"
         (MB (&= (Mu $gamma (ListT $gamma^ $gamma)) (Sqcup k0 $inf (app (^ $G $k) $ABS))) ",")
         "其中" (&= (app $G $gamma) (ListT $gamma^ $gamma)) ", 而" $gamma^ "是类型" (Code "int")
         "上的投影. {译注: 原文的" (app (^ $G $k) $ABS) "写作" (app $G $ABS) ", 应为笔误.}")
      (P "上面的投影" $gamma_b "和" $gamma_c "的确具有这种形式:"
         (MB (EqT (list $gamma_a $ABS)
                  (list $gamma_b (Mu $gamma (ListT $ABS $gamma)))
                  (list $gamma_c (Mu $gamma (ListT $ID $gamma)))))
         "注意, " $ABS "和" $ID "恰好是分量类型" (Code "int") "上的可容许静态投影.")
      (P "我们定义: 递归数据类型上的可容许静态投影是" $ABS ", 或者分量上的可容许投影的" (Em "均匀和")
         ". 这就完成了可容许投影的归纳定义.")))
   (SSec "15.4.6" "一个例子: 关联表")
   (P "在" (SecRef "10.6.1") "中, 我们考虑了一个构建关联表的Scheme函数" (Code "mkenv") ", 关联表即(名字, 值)序对的列表. "
      "{译注: 原文此处及本小节末尾写作第10.5.5节, 应为笔误.} 我们还看到了如何使用文法来说所有名字分量都是静态的, 而值分量不是. "
      "在有类型语言中, 关联表将属于一个递归数据类型"
      (CodeB "datatype assoc = End | More of ((name * value) * assoc)")
      "其中" (Code "name") "和" (Code "value") "是名字和值的类型, 假设它们是原子的. 这些分量类型 (" (Code "name") "和"
      (Code "value") ") 上的可容许投影是" $ABS "和" $ID ", 而" (Code "name * value") "上的可容许投影是" (SecRef "15.4.3") "中展示的"
      $ABS ", " $RIGHT ", " $LEFT ", 和" $ID ".")
   (let ((A (lambda (x) (Mu $gamma (&+ $End (split2 $More (par0 (&c* x $gamma))))))))
     (P "遵循关于递归数据类型的小节, 我们使用" (Code "assoc") "类型上的以下五个均匀投影:"
        (MB (EqT (list $gamma_a $ABS)
                 (list $gamma_b (A $ABS))
                 (list $gamma_c (A $LEFT))
                 (list $gamma_d (A $RIGHT))
                 (list $gamma_e (A $ID))))
        "投影" (&= $gamma_a $ABS) "说没有任何东西是静态的; " $gamma_b "说结构是静态的; " $gamma_c "说结构和所有" (Code "name")
        " (即左) 分量是静态的; " $gamma_d "说结构和所有" (Code "value") " (即右) 分量是静态的; 而" (&= $gamma_e $ID)
        "说一切都是静态的. " $gamma_b ", " $gamma_c ", 和" $gamma_d "的合适的名字是" $STRUCT ", " $sl ", 和" $sr "."))
   (P (Code "mkenv") "的结果的绑定时间, 在" (SecRef "10.6.1") "中由文法描述, 现在可以简单地描述为" $sl
      ". {译注: 原文将上一段中的" $sl "和" $sr "写反了, 此处也写作" $sr ". 这里依照" $gamma_c "和" $gamma_d "的定义以及"
      (SecRef "15.6") "的用法改正.}")
   (Sec "15.5" "基于投影的绑定时间分析")
   (P "我们已经引入了投影, 并展示了它们如何描述有类型语言中部分静态数据的绑定时间. 现在我们概述这样一种语言的单变的基于投影的绑定时间分析. 这一分析应该与"
      (SecRef "5.2") "中的Scheme0绑定时间分析相比较.")
   (SSec "15.5.1" "示例语言PEL")
   (P "示例语言是Launchbury的PEL (" (Q "部分求值语言") "). 程序由数据类型定义和简单类型的一阶函数定义构成. "
      "每个函数恰好有一个参数 (它可以是元组):"
      (CodeB "datatype T" (Sub "1") " = ...
...
datatype T" (Sub "m") " = ...

fun f" (Sub "1") " x" (Sub "1") " = e" (Sub "1") "
...
and f" (Sub "n") " x" (Sub "n") " = e" (Sub "n"))
      "表达式的句法由" (FigRef "15.6") "给出.")
   ((Fig "15.6" "PEL的句法, 一个有类型的一阶函数式语言.")
    (let ((E (Bnf "Expr")) (Ma (Bnf "Match")) (Co (Bnf "Constr")) (Va (Bnf "Var")) (sp (Mtext "&nbsp;")))
      (MB (Tab #:attr* '((columnspacing "0.6em 0.6em 2.5em")) "left center left left"
               (list E $::= Va (Mtext "变量"))
               (list "" $\| (: (Tt "(") E (Mo ",") $..h (Mo ",") E (Tt ")")) (Mtext "元组"))
               (list "" $\| (: Co sp E) (Mtext "构造子应用"))
               (list "" $\| (: (Bnf "FuncName") sp E) (Mtext "函数应用"))
               (list "" $\| (: (K "case ") E (K " of ") Ma $..h Ma) (Mtext "分情况表达式"))
               (list Ma $::= (: Co sp Va (K " => ") E) (Mtext "情况匹配"))))))
   (SSec "15.5.2" "绑定时间分析映射")
   (P "令" $FuncName "是函数名的集合, " $Var "是变量名的集合, 而" $Proj "是 (所有类型上的) 可容许投影的集合. 该绑定时间分析使用两个映射" $psi
      "和" $tau "来计算第三个, 即单变划分" $sigma ", 其中"
      (MB (Tab "left center left center left"
               (list $psi $: $FunEnv $= (&-> $Fun (@-> $Proj $Proj)))
               (list $tau $: $BTEnv $= (&-> $Var $Proj))
               (list $sigma $: $Monodivision $= (&-> $Fun $Proj))))
      "当投影" $gamma "描述" :f "的参数中有多少是静态的时, " (Ap (par0 (Ap $psi :f)) $gamma) "是描述" :f
      "的结果中有多少是静态的投影; " (Ap $tau :x) "描述变量" :x "的值中有多少是静态的; 而" (par0 (Ap $sigma :f)) "描述" :f
      "的参数中有多少是静态的.")
   (P "将这与Scheme0绑定时间分析相比较. " $tau "的作用是相同的: 描述变量的绑定时间. Scheme0绑定时间分析不需要" $psi "映射, 因为" :f
      "的结果的绑定时间可以安全地等同于其参数的绑定时间. 如果参数是静态的, 那么结果当然也是静态的; "
      "而如果参数是动态的, 那么可以安全地假设结果也是动态的.")
   (P "另一方面, Scheme1绑定时间分析 (" (SecRef "15.3") ") 的确使用一个" $psi
      "映射. 这是因为在Scheme1中, 函数的结果可能是动态的, 尽管其参数是静态的. 原因在于Scheme1允许" (Em "部分静态函数")
      ": 参数可以是具有动态的自由变量的(部分)静态lambda.")
   (SSec "15.5.3" "绑定时间分析函数")
   (P "PEL的基于投影的绑定时间分析由两个函数" $B_pe "和" $B_pv "构成, 类似于Scheme0绑定时间分析中的" $B_e "和" $B_v ". 也就是说, "
      (Bpe :e) "是描述" :e "的值中有多少是静态的投影, 而" (Bpv :e) "是描述在" :e "中出现的" :g "的应用里" :g
      "的参数中有多少是静态的投影. 函数" $B_pe "如" (FigRef "15.7") "所示, 而" $B_pv "如" (FigRef "15.8") "所示.")
   (P "在图中, " (&in (bra0 (To :x $gamma)) $BTEnv) "将" :x "映射至" $gamma "而将其他一切映射至" $ABS ", 而"
      (: $tau (bra0 (To :x $gamma))) "表示将" $tau "更新为把" :x "映射至" $gamma ".")
   (let* ((tup-e (K "(" :e_1 "," $..h "," :e_m ")"))
          (ce (K (_ :c $i) " e"))
          (cs (K "case e of " (_ :c $1) " " (_ :x $1) "=>" :e_1 " | " $..h " | " (_ :c $n) " " (_ :x $n) "=>" :e_n))
          (up (lambda (v) (par0 (: $tau (bra0 (To (_ :x $i) v))))))
          (Case (lambda (r1 r2)
                  (Ind 2 (Lines (: (K "case ") (Bpe :e) (K " of"))
                                (Tab "right left center left"
                                     (list "" $sum-c (Tt "=>") r1)
                                     (list $\| $ABS (Tt "=>") r2))))))
          (bpv (lambda (v) (Sem $B_pv :e_i $psi (up v) :g))))
     (list
      ((Fig "15.7" "PEL的绑定时间分析函数" $B_pe ".")
       (MB (Lines (&: (Sem $B_pe :e) (&-> $FunEnv $BTEnv $Proj))
                  (EqT (list (Bpe :x) (Ap $tau :x))
                       (list (Bpe tup-e) (&c* (Bpe :e_1) $..c (Bpe :e_m)))
                       (list (Bpe ce)
                             (&+ (split2 (_ :c $1) $ID) $..c (split2 (_ :c $i) (par0 (Bpe :e))) $..c
                                 (split2 (_ :c $m) $ID)))
                       (list (Bpe (K "f e")) (split2 (par0 (Ap $psi :f)) (par0 (Bpe :e)))))
                  (: (Bpe cs) $=)
                  (Case (Sqcap i=1 $n (Sem $B_pe :e_i $psi (up $gamma_i))) $ABS))))
      ((Fig "15.8" "PEL的绑定时间传播函数" $B_pv ".")
       (MB (Lines (&: (Sem $B_pv :e) (&-> $FunEnv $BTEnv $FuncName $Proj))
                  (EqT (list (Bpv :x) $ID)
                       (list (Bpv tup-e) (&sqcap (Bpv :e_1) $..h (Bpv :e_m)))
                       (list (Bpv ce) (Bpv :e))
                       (list (Bpv (K "f e")) (&sqcap (Bpe :e) (Bpv :e)) (If (&= :f :g)))
                       (list #f (Bpv :e) $otherwise))
                  (: (Bpv cs) $=)
                  (Case (&sqcap (Bpv :e) (par0 (Sqcap i=1 $n (bpv $gamma_i))))
                        (&sqcap (Bpv :e) (par0 (Sqcap i=1 $n (bpv $ABS))))))))))
   (P "{译注: 原文" (FigRef "15.8") "中函数应用的情形只有第一个等式, 没有写出条件" (&= :f :g)
      ", 这里依照" $B_pv "的含义补全; 分情况表达式的两个分支中" (Sem $B_pv :e_i) "也漏掉了最后的参数" :g ".}")
   (SSec "15.5.4" "安全性")
   (P "当" :e "是具有自由变量" :x "的表达式时, 令" (Sem $Eval :e (bra0 (To :x $v))) "表示在" :x "绑定到值" $v "的情况下对" :e
      "求值的(标准)结果. 而且, 回忆当" $sigma "是一个划分时, " (par0 (Ap $sigma :f)) "表示" :f "的形式参数的静态部分.")
   (let ((sf (par0 (Ap $sigma :f))) (sg (par0 (Ap $sigma :g))))
     (list
      (P "我们定义" $sigma "是一个" (Em "安全划分") ", 如果每当函数" :f "的体包含一个函数调用" (Code "(g e)") ","
         (CodeB "fun f x = ... (g e) ...")
         "那么对于每个值" $v "都有"
         (MB (&= (split2 sg (par0 (Sem $Eval :e (bra0 (To :x (Ap sf $v))))))
                 (split2 sg (par0 (Sem $Eval :e (bra0 (To :x $v)))))) ".")
         "这个等式说: 为了计算" :g "的参数" :e "的静态部分" sg ", 我们只需要" :f "的参数" :x "的值的静态部分" (Ap sf $v) ".")
      (P "Launchbury证明了他的基于投影的分析是安全的, 并且安全性等价于" (Em "均匀同余性") " (见" (SecRef "4.4.1") ").")))
   (SSec "15.5.5" "PEL程序的绑定时间分析")
   (P "该分析的目的是确定一个划分" $sigma ", 它将每个函数映射至其参数的一个静态投影. 为了安全, 划分" $sigma "必须满足等式"
      (MB (EqT (list (Ap (par0 (Ap $psi :f)) $gamma) (Sem $B_pe :body $psi (bra0 (To :x $gamma)))
                     (Txt "对于每个函数&nbsp;" (K "f x = body")))
               (list (Ap $sigma :f)
                     (Sqcap i=1 $n (Sem $B_pv :body_i $psi (bra0 (To (_ :x $i) (Ap $sigma :f_i))) :f))
                     (Txt "对于每个函数&nbsp;" (K "f x = body")))))
      "{译注: 原文第二个等式的右边漏掉了一个右方括号和最后的参数" :f ".}")
   (P "这些等式的任何解都是一个安全划分. 回忆较大的静态投影信息更多, 这意味着最大解是信息最多的. 这解释了上面对最大下界" $sqcap "的使用.")
   (Sec "15.6" "描述动态数据")
   (P "静态投影描述一个值的静态部分, 但是动态部分又是什么呢? 在部分求值期间, 我们" (Em "使用") "静态部分, 而将动态部分" (Em "留在")
      "剩余程序中. 初看起来, " (Em "投影的补") "似乎提供了描述动态数据的恰当机制.")
   (P "令" (&: (&cm $gamma $gamma^) (&-> $X $X)) "是" $X "上的投影. 如果对于所有" (&in $x $X) "有"
      (&= (&sqcup (Ap $gamma $x) (Ap $gamma^ $x)) $x) ", 那么" $gamma^ "是" $gamma "的一个" (Em "补") " (反之亦然).")
   (P "当" $gamma "是描述" $x "的静态部分的静态投影时, 其补" $gamma^ "应当描述" $x "的动态部分. 它们合在一起如预期地描述了整个" $x ". 补"
      $gamma^ "并不是唯一确定的. 为了使动态数据尽可能少, 补应该尽可能小. 要求补是一个可容许投影 (如同" (SecRef "15.4.1")
      "中的静态投影那样) 确保存在一个最小的补.")
   (P "为了刻画最小的补如何描述动态数据, 再次考虑" (Code "assoc") "的例子 (" (SecRef "15.4.6") "), 并假设静态投影是" $sl
      ", 它说结构是静态的, 且所有名字分量都是静态的. 最小的补是投影" $sr ", 它将一个(名字, 值)序对的列表映射至一个只包含值分量的列表. "
      "这个补说结构和值分量是动态的. 这是一个有用的结果: 它意味着只有值列表, 而非名字分量, 将出现在剩余程序所处理的数据结构中.")
   (P "然而, 对于" (SecRef "15.4.4") "中的数据类型" (Code "union") ", 结果就没有这么好了. 假设静态投影是" $TAG
      ", 它说标签是已知的. 那么最小的补是" $ID ", 它说整个值都是动态的, 这意味着标签" (Code "Int") "和" (Code "Bl")
      "仍将出现在剩余程序中.")
   (P "更仔细地观察" (Code "assoc") "的例子就会发现, 它也不够完美. 也就是说, 当静态投影是" $sl
      "时, 结构是已知的, 因而列表的长度是已知的, 但是补" $sr "说结构和长度是动态的. 这阻止了在剩余程序中将列表替换为其分量构成的元组.")
   (P "总之, 静态投影及其补给出了将一个值分解为其静态和动态成分的一种有用但并非最优的分解.")
   (P "为了改进这一点, Launchbury不是用补, 而是用静态投影的" (Em "逆像") "或者说" (Em "纤维")
      "来描述动态数据. 这允许一种精确的分解, 其形式为动态数据的domain的 (在可能的静态值上的) " (Em "依赖和")
      ". 此外, 这给出了剩余函数的类型的刻画, 以及一种系统的元数提升方法, 因为它允许在剩余程序中进行变量拆分和标签移除 "
      (Cites '(167 "第5章")) ".")
   (Sec "15.7" "总结")
   (P "本章的主题是自动程序分析: 如何在" (Em "不") "实际执行程序的情况下获得关于其执行的信息. 我们呈现了抽象解释: 一种系统的程序分析技术, 并将Scheme0绑定时间分析 (来自"
      (SecRef "5.2") ") 重新视为抽象解释. 我们呈现了闭包分析, 它产生关于高阶语言中函数应用的信息, "
      "并用它将一阶的Scheme0绑定时间分析扩展为高阶的Scheme1绑定时间分析. 最后, 我们呈现了Launchbury的针对部分静态数据的基于投影的绑定时间分析.")
   (Sec "15.8" "练习")
   ((Ex "15.1") "构造一个检测可重复变量和可丢弃变量的程序分析 (可重复性和可丢弃性的概念可以用来控制展开, 见" (SecRef "5") ").")
   ((Ex "15.2") "修改" (SecRef "5.2") "中呈现的绑定时间分析, 以计算多变划分. 指出对于domain, 分析函数" $B_e "和" $B_v
                ", 同余性要求, 寻找最佳划分的策略等等的必要改变 (如果有的话).")
   ((Ex "15.3") "考虑程序"
                (CodeB "(define (f xs)
  (sum (map (lambda (x) (+ x 1)) xs)))
(define (sum ys)
  (if (null? ys) 0 (+ (car ys) (sum (cdr ys)))))
(define (map g zs)
  (if (null? zs)
      '()
      (cons (g (car zs)) (map g (cdr zs)))))")
                (Ol (Li "假设" (Code "xs") "是静态的, 对函数" (Code "f") "进行闭包分析和绑定时间分析.")
                    (Li "现在假设程序还包含函数定义"
                        (CodeB "(define (h ws) (map (lambda (w) w) ws))")
                        "其中" (Code "ws") "是动态的. 重做" (Code "f") "的闭包分析和绑定时间分析, 并评论其结果.")))
   ((Ex "15.4") "将闭包分析应用于Y组合子.")
   ((Ex "15.5") "将闭包分析应用于" (SecRef "8") "中的lambda演算解释器.")
   ((Ex "15.6") "对于没有部分静态结构的单变绑定时间分析, 只包含" $S "和" $D "的抽象值domain是显然的选择. "
                "解释为什么当部分静态结构也必须处理时, 没有" (Q "显然的选择") ".")))
