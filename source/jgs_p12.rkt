#lang racket
(provide jgs_p12)
(require "jgs_defs.rkt")
(define $approx (Mo "&asymp;"))
(define $setminus (Mo "&setminus;"))
(define-infix*
  (&approx $approx))
(define $hole (Mi "_"))
(define $fo (It "firstorder"))
(define $exp (It "exp"))
(define $exp_1 (_ $exp $1))
(define $exp_2 (_ $exp $2))
(define $NNn (^ $N:script $n))
(define $RRn (^ $R:script $n))
(define $w-> (Mover $w (Mo "&rarr;")))
(define :up (Tt "up"))
(define :peval (Tt "peval"))
(define :fs (Tt "fs"))
(define :p-gen (Tt "p-gen"))
(define :Pgm (Tt "Pgm"))
(define :p^ (^ :p $prime))
;(Ul_ t) underlines a type, (UlX t L) is the type of L-programs denoting values of type t
(define (UlX t L) (_ (Uline t) L))
(define alphaS (UlX $alpha :S))
(define deltaS (UlX $delta :S))
(define (App. f . x*) (apply (&split 1) f x*))
(define (Phi p) (_ $phi p))
(define (Phi^ p n) (_^ $phi p n))
(define (Tup . x*) (: (Tt "&lt;") (apply &cm x*) (Tt "&gt;")))
(define (Sem t) (app $T:script t))
(define (TT x) (: $T:script (&db0 x)))
(define (dseq) (: (_ :d $1) $..h (_ :d $n)))
;(M "f t_1...t_n") is typewriter code as mathematics: _ and ^ give scripts (one character or {...}),
;' is a prime, ... an ellipsis, % is theta, => a double arrow; {:g} is a typewriter script
(define (script s)
  (cond ((regexp-match #rx"^:(.*)$" s) => (lambda (m) (Tt (cadr m))))
        ((regexp-match #rx"^(.)_(.)$" s) => (lambda (m) (_ (script (cadr m)) (script (caddr m)))))
        ((regexp-match? #rx"^[a-z][a-z][a-z]+$" s) (It s))
        (else
         (apply : (map (lambda (c)
                         (define t (string c))
                         (cond ((char-numeric? c) (Mn t))
                               ((char=? c #\,) $cm)
                               (else (It t))))
                       (string->list s))))))
(define rx-token
  #px"^(?:(\\.\\.\\.)|(=>)|(%)|([A-Za-z0-9]+)('*)(?:_(\\{[^}]*\\}|.))?('*)(?:\\^(\\{[^}]*\\}|.))?|(\\][ ]?)\\^\\{([a-z]+)\\}|(.))")
(define (strip s) (if (regexp-match? #rx"^{" s) (substring s 1 (- (string-length s) 1)) s))
(define (M str)
  (define (esc s)
    (string-replace (string-replace s "&" "&amp;") "<" "&lt;"))
  (define (flush buf r)
    (if (string=? buf "") r (cons (Tt (string-replace (esc buf) " " "&nbsp;")) r)))
  (let iter ((s str) (buf "") (r '()))
    (if (string=? s "")
        (apply : (reverse (flush buf r)))
        (apply
          (lambda (all dots arr theta word p1 sub p2 sup close csup other)
           (define rest (substring s (string-length all)))
           (define primes (string-length (string-append (or p1 "") (or p2 ""))))
           (define $p (case primes ((0) #f) ((1) $prime) (else (Mo "&Prime;"))))
           (cond (dots (iter rest "" (cons $..h (flush buf r))))
                 (arr (iter rest "" (cons $rArr (flush buf r))))
                 (theta (iter rest "" (cons $theta (flush buf r))))
                 (close (iter rest "" (cons (^ (Tt "]") (It csup)) (flush buf r))))
                 (other (iter rest (string-append buf other) r))
                 (else
                  (define b (and sub (script (strip sub))))
                  (define e (or $p (and sup (script (strip sup)))))
                  (if (or b e)
                      (iter rest ""
                            (cons (cond ((and b e) (_^ (Tt word) b e))
                                        (b (_ (Tt word) b))
                                        (else (^ (Tt word) e)))
                                  (flush buf r)))
                      (iter rest (string-append buf word) r)))))
          (regexp-match rx-token s)))))
(define-syntax-rule (MLines str ...) (MB (Lines (M str) ...)))
(define $Out (Rm "Out"))
(define $Pending (Rm "Pending"))
(define $Program (Rm "Program"))
(define $Make_new (Rm "Make_new"))
(define $make_new (Rm "make_new"))
(define $empty-set (Mi "{}"))
(define $blank (Mtext "&nbsp;"))
(define $init (M "L_{initial} -> T_{initial}"))
(define (Bk s) (Mtext s #:attr* '((mathvariant "bold"))))
(define $while (Bk "while"))
(define $do (Bk "do"))
(define $forall. (Bk "forall"))
(define $let (Bk "let"))
(define $in. (Bk "in"))
(define $if. (Bk "if"))
(define $then. (Bk "then"))
(define $else. (Bk "else"))
(define $where (Bk "where"))
(define $result (Bk "result is"))
(define Sp (&split 1))
(define (Eqs . row*)
  (apply Tab #:attr* '((columnspacing "0.4em 0.4em")) "left center left" row*))
;tables of rule sets: (Rules (name "{left" "-> right" comment) ...)
(define (Rules . row*)
  (MB (apply Tab #:attr* '((columnspacing "0.4em 0.4em 1em 2em")) "left center left left left"
             (map (lambda (r)
                    (list (car r) $= (M (cadr r)) (M (caddr r))
                          (if (null? (cdddr r)) "" (cadddr r))))
                  row*))))
(define (Prog . row*)
  (MB (apply Tab #:attr* '((columnspacing "1em")) "left"
             (map (lambda (r) (map M r)) row*))))
;inline diagram
(define (Inl w h . svg*)
  (keyword-apply Svg '(#:attr*)
                 `(((width ,(n2s w)) (height ,(n2s h)) (stroke "black")
                    (style "vertical-align: middle; margin: 0 0.3em")))
                 (Defs arrow-head) svg*))
;a commuting square: nodes at the four corners with the given widths
(define (Square nw ne sw se wl wr top bottom left-label right-label note1 note2)
  (define xl 170)
  (define xr 470)
  (define (node x y w s)
    (G (:rect (- x (/ w 2)) (- y 20) w 40 #:rx 18)
       (:math x y #:w w s)))
  (diagram 740 270
           (node xl 50 wl nw) (node xr 50 wr ne)
           (node xl 220 wl sw) (node xr 220 wr se)
           (:seg (+ xl (/ wl 2)) 50 (- xr (/ wr 2) 3) 50 #:arrow? #t)
           (:seg (+ xl (/ wl 2)) 220 (- xr (/ wr 2) 3) 220 #:arrow? #t)
           (:seg xl 70 xl 197 #:arrow? #t)
           (:seg xr 70 xr 197 #:arrow? #t)
           (:math 335 32 #:w 80 top)
           (:math 335 202 #:w 80 bottom)
           (:math (+ xl 8) 135 #:anchor "start" #:w 130 left-label)
           (:math (+ xr 8) 135 #:anchor "start" #:w 80 right-label)
           (:math 560 50 #:anchor "start" #:w 160 note1)
           (:math 560 220 #:anchor "start" #:w 160 note2)))
(define $abc (par0 (&-> (&c* $alpha $beta) $gamma)))
(define $bc (par0 (&-> $beta $gamma)))
(define $ab (par0 (&-> $alpha $beta)))
(define $ac (par0 (&-> $alpha $gamma)))
(define a->b (&-> $alpha $beta))
(define b->c (&-> $beta $gamma))
;types of mix
(define (MixT r s) (&-> (Uline (&-> r s)) r (Uline s)))
(define :mix~ (den :mix))
(define (Colon e t) (&: e t))
(define jgs_p12
  (list
   (Ch "16" "更广阔的视角")
   (P "程序特化的可能性, 以" (Em "s-m-n性质") "之名, 是由Kleene, Rogers和其他人发展起来的可计算性 (或递归函数) "
      "理论的基石之一 " (Cites 149 226) ". 我们首先把递归函数论的基本假设与本书所研究的编程语言概念联系起来.")
   (P "另一种视角是将部分求值视为一种" (Em "程序文本上的") "操作, 其实现了把多参数函数的某些参数"
      (Q "冻结") "为固定值这一" (Em "数学") "操作. 这引出了对于符号操作的更一般的讨论, 以及一种新颖的类型系统的发展, "
      "其能够描述解释器, 编译器, 部分求值器的类型.")
   (Sec "16.1" "与递归函数论的关系")
   (P "部分递归函数已被广泛地研究过了, 所用的框架与我们自己的非常相似, 只是函数的参数, 结果和程序的编码通常取自自然数"
      (&= $N:script (setE $0 $1 $2 $..h)) ".")
   (P "20世纪30年代提出的各种各样的形式化, 作为定义所有可计算部分函数的类的候选, 结果都是等价的. 这引出了著名的"
      (Em "Church-Turing论题") ". 令" (_ :p $i) "是所有Turing机器的一个标准枚举"
      (&cm (_ :p $0) (_ :p $1) (_ :p $2) $..h) "中的第" $i "个Turing机器. 对于每个" (&>= $i $0) ", 令"
      (&: (Phi $i) (&-> $N:script $N:script)) "是" (_ :p $i) "所计算的部分函数. 论题: 一个部分函数"
      (&: $f (&-> $N:script $N:script)) "是可计算的, " (Em "当且仅当") "对于某个" $i ", 其等于" (Phi $i) ".")
   (P "递归函数论以更抽象的方式开始: 不是假设程序的一个枚举" (&cm (_ :p $0) (_ :p $1) (_ :p $2) $..h)
      ", 而是仅仅假设对于每个" (&>= $i $0) "给定了一个部分函数" (&: (Phi $i) (&-> $N:script $N:script))
      ", 其满足下面给出的自然条件.")
   (P "如果我们把第" $i "个Turing机器" (Q "程序") "等同于其数字索引" $i
      ", 那么与我们的框架的第一个相似之处就是直接的. 这样给定的Turing机器枚举定义了一种编程语言, 其数据域为"
      (&= :D $N:script) ", 语义函数为" (&: (den $hole :L) (&-> $N:script $N:script $N:script)) ", 其中"
      (&= (App. (den (_ :p $i) :L) :d) (app (Phi $i) :d)) ". 这可以扩展到多参数函数, 即定义部分的" $n "元函数"
      (&: (Phi^ $i $n) (&-> $NNn $N:script)) "为"
      (MB (&= (appl (Phi^ $i $n) $x_1 $..h $x_n) (app (Phi $i) (Tup $x_1 $..h $x_n))))
      "其中" (Tup $hole $..h $hole) "是一个一对一的" (Q "元组化函数") ", 其为自然数的每个" $n "元组指派一个唯一的自然数"
      (Fn "二元组化函数或者说配对函数的一个例子是" (&= (Tup $x $y) (&d* (^ $2 $x) (par0 (&+ (&d* $2 $y) $1))))
          ". 这显然是可计算的, 而且容易看出" $x "和" $y "可从" (&= $z (Tup $x $y)) "可计算地抽取出来.")
      ". 当参数个数从上下文来看是清楚的时候, 就省略" (Phi^ $i $n) "的上标.")
   (P "实际上, 配对就足够了, 因为元组可由反复的配对形成: 定义" (Tup $x_1 $x_2 $..h $x_n) "为"
      (Tup $x_1 (: (Tt "&lt;") $x_2 $cm $..h $cm (Tup (_ $x (&- $n $1)) $x_n) $..h (Tt "&gt;"))) ".")
   (P "我们现在回过头来用" :D "表示Lisp列表的集合. " :D "当然对于形成序对封闭, 而且" :D
      "中的任何序对都可以被唯一地分解为其成分, 这给出了配对函数的效果. 此外, 程序" (Em "就是") :D
      "的元素, 因此完全避开了借助往往复杂的Gödel编号方案为每个程序指派一个数字索引来枚举程序的必要.")
   (P "Rogers给出的以下定义刻画了足以独立于任何特定计算模型来发展可计算性理论的性质 " (Cites 226)
      ". 我们的版本的不同之处仅在于使用" :D "而不是传统的" $N:script ".")
   (P "编程语言" (&= $phi (den $hole)) "被称为一个" (Em "可接受编程系统") ", 如果其满足以下条件:"
      (Ol (Li (Em "完全性性质") ": 对于任何能行可计算的部分函数" (&: $psi (&-> :D :D)) ", 存在一个程序"
              (&in :p :D) "使得" (&= (Phi :p) $psi) ".")
          (Li (Em "通用函数性质") ": 存在一个" (Em "通用程序") (&in :up :D) "使得对于任何程序" (&in :p :D) ", "
              (&= (appl (Phi :up) :p :x) (app (Phi :p) :x)) "对于所有" (&in :x :D) "成立.")
          (Li (Em "s-m-n函数性质") ": 对于任何自然数" (&cm $m $n) ", 存在一个可计算函数" (&in (_^ $s $n $m) :D)
              "使得对于任何程序" (&in :p :D) "和任何输入"
              (&in (tu0 (_ :x $1) $..h (_ :x $m) (_ :y $1) $..h (_ :y $n)) :D)
              (MB (&= (appl (Phi^ :p (&+ $m $n)) (_ :x $1) $..h (_ :x $m) (_ :y $1) $..h (_ :y $n))
                      (appl (Phi^ (appl (_^ $s $n $m) :p (_ :x $1) $..h (_ :x $m)) $n)
                            (_ :y $1) $..h (_ :y $n)))))))
   (P "这些性质对应于相当熟悉的编程概念. 完全性是说这种语言是" (Q "Turing强大")
      "的, 因而至少和任何其他计算形式体系一样强. 通用函数性质相当于该语言的自解释器或元循环解释器的存在性, "
      "而s-m-n函数性质不过是断言部分求值的可能性.")
   (P "为了看出这一点, 令" (&= $m $n $1) ". 既然" (_^ $s $1 $1) "是可计算的, 根据性质1必然存在一个计算它的程序" :mix
      ", 于是" (&= (_^ $s $1 $1) (den :mix)) ". 省略上下标之后, 上面的最后一个等式就变成了"
      (MB (&= (appl (Phi :p) :x :y) (app (Phi (appl (Phi :mix) :p :x)) :y)))
      "其不过是换了个样子的" (Q (Code "mix") "等式") ".")
   (P "Turing机器的s-m-n性质的标准证明本质上使用了一种" (Em "从不")
      "获得效率的平凡构造, 但是对于递归函数论的目的而言这就足够了. 然而, 效率在应用中是非常重要的, "
      "因此部分求值可以被视为对于s-m-n定理的高效实现的追求.")
   (P "显然, 我们在前面各章研究过的每种语言都是可接受编程系统.")
   (P "递归函数论对于自然数的传统用法是简单, 抽象而优雅的, 但是涉及高昂的计算代价: "
      "所有的程序结构和非数字数据都必须借助Gödel数编码, 而且操作必须在编码的值上进行. 令"
      (Em "程序和数据") "具有相同的形式使得该理论可以在没有Gödel编号这一技巧的情况下得到发展. "
      "当进行诸如证明Kleene的s-m-n定理和第二递归定理所需的那种递归论构造时, 这是一个显著的优势, "
      "并且会导致更快的构造出来的程序.")
   (Sec "16.2" "解释器, 编译器, 部分求值器的类型")
   (Hd "编程语言中的高层操作")
   (P "自计算的最初几年以来, 抽象层次越来越高的编程语言不断演化, 而那时编程语言不过是反映计算机体系结构的符号代码. "
      "由于更高层次的基本操作, 现代函数式语言允许在编程时采用数学式的思维风格, 例如使用函数复合, 部分函数应用, 集合概括, "
      "以及模式匹配. 这是可能的, 因为这些操作都在数学的所谓" (Q "可构造")
      "的部分之中, 已知应用于可计算的参数时会给出可计算的结果.")
   (P "数学对象上的许多操作可以由符号表达式上的对应操作忠实地实现. 经典地说, 代数操作被用来更高效地组织算术计算" --
      "之所以可能, 是因为代数抽象但正确地描述了数上的具体操作. 在数字计算机上, 符号操作由文本对象, 即程序及其子表达式刻画. 术语"
      (Q "符号计算") "常常指在计算机上实现的代数操作, 但是可以更宽泛地解释为描述本书的整个主题"
      (Fn "这些材料的许多来自 " (Cites 132) ".") ".")
   (Hd "函数和程序上的操作")
   (P "(数学)函数上的两种有用的操作是:"
      (Ul (Li $f "和" $g "的" (Em "复合") ", 如" (SecRef "2") "那样, 记作" (: $f $\; $g) "或者" (&compose $g $f) ".")
          (Li (appl $f $x $y) "的" (Em "函数特化") ", 例如通过将" $x (Q "冻结") "为固定的值" $a "得到单参数函数"
              (&= (app (_ $f (: $\| (&= $x $a))) $y) (appl $f $a $y)) ".")))
   (P "程序上对应的符号操作 (具体起见, 假定它们是用" $lambda "演算编写的):")
   (Hd "符号复合")
   (P "表达式" (_ $e $f) "和" (_ $e $g) "的" (Em "符号复合") "可以是表达式"
      (: $lambda $x (Mo ".") (app (_ $e $g) (app (_ $e $f) $x)))
      ". {译注: 原文此处将" (_ $e $g) "写作" $g ", 应为笔误.}")
   (Hd "部分求值")
   (P "函数" $f "对于" (&= $x $a) "的特化可以符号地实现为程序" (: $lambda $y (Mo ".") (appl (_ $e $f) $a $y))
      ". 在递归函数论的上下文中这就是Kleene的s-m-n定理 " (Cites 149 226) ", 而其高效实现当然就是本书的主题.")
   (Hd "程序上的高效操作")
   (P "上面的符号操作虽然是可计算的, 但是并不会导致特别高效的程序. 例如, 上面的实现函数复合的程序"
      (: $lambda $x (Mo ".") (app (_ $e $g) (app (_ $e $f) $x)))
      "并不比依次运行构成它的两个程序更快. 本书的一个主要主题是实现数学操作的程序操作的" (Em "高效") "实现.")
   (P (SecRef "17") "中的去森林化符号地实现了函数复合, 而部分求值当然是函数特化的一种符号实现.")
   (Hd "数据类型和程序类型")
   (P "如何才能描述符号表达式上的操作的类型呢? (例如)一个符号复合算子接受分别计算"
      (&: $f (&-> $A $B)) "和" (&: $g (&-> $B $C)) "的程序" (_ :p $f) "和" (_ :p $g) ", 产生计算"
      (&: (: $f $\; $g) (&-> $A $C)) "的程序" :q ". 同一个符号复合器都能工作, " (Em "独立于") (&cm $A $B $C)
      ". 因此, 一个符号操作在某种意义上应该对于其参数的类型是多态的 " (Cites 185) ".")
   (P "一个更微妙的问题是从程序文本" :p "过渡到其被视为语言" :X "的程序时所指称的函数" (den :p :X) "时所发生的"
      (Q "层次转移") ". 为了符号地描述这一点, 我们假定给定了一集固定的编程语言, 通称为" :X
      ", 并按照以下句法扩展通常的类型概念:"
      (MB (: (&: $t (It "type")) $::= (Sp (UlX $t :X) $\| $fo $\| (&c* $t $t) $\| (&-> $t $t)))))
   (P "类型" $fo "描述" :D "中的值, 例如S-表达式, 而函数类型和积则如通常那样. 对于每个语言" :X "和类型" $t
      ", 我们有一个类型" (UlX $t :X) ", 意即所有指称类型" $t "的值的" :X "程序的类型. 例如, 原子" (Code "1066") "具有类型" $fo
      ", 而Scheme程序" (Code "(quote 1066)") "具有类型" (UlX $fo (Tt "Scheme")) ".")
   ((Fig "16.1" "用于封闭表达式的一些类型推断规则.")
    (MB (Tab #:attr* '((columnspacing "4em") (rowspacing "1.2em")) "left"
             (list (Rule #f (&: $exp (UlX $t :X)) (&: (den $exp :X) $t))
                   (Rule #f (&: $exp_1 (&-> $t_2 $t_1)) (&: $exp_2 $t_2) (&: (app $exp_1 $exp_2) $t_1)))
             (list (Rule #f $blank (&: (It "firstordervalue") $fo))
                   (Rule #f (&: $exp (UlX $t :X)) (&: $exp $fo))))))
   (P "当所讨论的语言是标准的实现语言 (总是称为" :L ") 时, 下标" :X "常常会被省略.")
   (Hd "类型的语义")
   (P "类型表达式" $t "的意义是一个集合" (Sem $t) ", 其定义如下, 其中" (bra0 (&-> $A $B)) "是从" $A "到" $B "的所有函数的集合:"
      (MB (Eqs (list (Sem $fo) $= :D)
               (list (Sem (&-> $t_1 $t_2)) $= (bra0 (&-> (Sem $t_1) (Sem $t_2))))
               (list (Sem (&c* $t_1 $t_2)) $=
                     (setI (tu0 (_ $v $1) (_ $v $2)) (&cm (&in (_ $v $1) (Sem $t_1)) (&in (_ $v $2) (Sem $t_2)))))
               (list (Sem (UlX $t :X)) $= (setI (&in :p :D) (&in (den :p :X) (Sem $t)))))))
   (Hd "多态")
   (P "我们也允许书写含有" (Em "类型变量") (&cm $alpha $beta $gamma $..h) "的" (Em "多态") "类型表达式. "
      "这样一个多态类型总是被理解为代表从其一致地将类型变量替换为无变量的类型表达式而得到的所有" (Em "单态实例")
      "的集合. 为了强调这一点, 我们常常会(非形式化地)对于类型变量进行全称量化, 例如"
      (: $forall $alpha (Mo ".") (par0 (&-> $alpha $alpha))) ". 替换类型变量的结果被称为该多态类型的一个" (Em "实例") ".")
   (Hd "类型推断规则")
   (P (FigRef "16.1") "包含了一些足以推断程序运行 (即封闭表达式的求值) 所涉及的类型的规则. 注意到类型为" (UlX $t :X) "的对象" :p
      "是程序文本, 因而" (Em "其自身") "就是" :D "中的一个值, 即" (UlX $t :X) "代表" :D "的一个子集. 另一方面, " :p "的意义"
      (den :p :X) "可以是任何值, 例如一个高阶函数.")
   (Hd "程序等价")
   (P "能够说明两个程序" (&in (&cm :p :q) $D) "何时在计算上等价是重要的. 近年来发展出了两种观点, "
      (Em "语义等价") "和" (Em "观察等价") " " (Cites 244 219)
      (Fn "称一个指称语义相对于一个操作语义是" (Em "完全抽象的") ", 如果观察等价和语义等价是相同的.")
      ". 这两个概念在我们的框架里都有意义, 定义如下. 令" (&in (&cm :p :q) $D) ". 那么, " :p "和" :q "是"
      (Ul (Li (Em "语义等价的") ", 如果" (&= (den :p) (den :q)))
          (Li (Em "观察等价的") ", 如果" (&approx (den :p) (den :q)) ", 其中我们定义" (&approx $f $g)
              "的意思是对于所有" (&>= $n $0) "和所有" (&in (&cm (_ :d $1) $..h (_ :d $n)) $D) "和" (&in :d $D) ","
              (MB (: (par0 (&= (: $f (dseq)) :d)) (Mtext "&nbsp;当且仅当&nbsp;") (par0 (&= (: $g (dseq)) :d)))))))
   (P "第一个定义更容易表述, 但是可以论证说第二个在实践中更为相关. 理由在于, 确立第一个需要验证一个语义函数domain的两个元素之间的相等性. "
      "这可能是一项棘手的任务, 而且如果语义函数" (den $hole) "不是完全抽象的, 从计算的角度来说就过于严格了.")
   (P "第二个定义是Plotkin, Milner和其他人所研究的观察等价的一个版本, 限制于一阶的应用式上下文. "
      "其只涉及原则上可以通过在一阶输入上运行程序并观察其一阶输出或不终止行为来加以验证的断言.")
   (SSec "16.2.1" "高效的符号复合")
   (P "符号复合可以被描述为" (FigRef "16.2") "中的图的交换性, 其中" (&cm $alpha $beta $gamma)
      "取遍所有类型. 我们现在列出符号复合的一些例子, 并讨论在计算上节省了什么.")
   (Hd "向量空间和矩阵乘法")
   (P "设" (&cm $M $N) "是(例如)实数" $R:script "上的" (&c* $n $n) "矩阵. 每个都确定了一个线性变换, 例如"
      (&: (den $M) (&-> $RRn $RRn)) ". 如果" (&d* $M $N) "是它们的矩阵积, 那么"
      (MB (&= (app (den (&d* $M $N)) $w->) (app (den $M) (app (den $N) $w->))))
      "这个复合的线性变换可以用两种方式中的任意一种计算:"
      (Ul (Li "先将" $N "然后将" $M "应用于" $w-> ", 花费时间" (: $2 (^ $n $2)) "; 或者")
          (Li "先将" $M "和" $N "相乘 (按照通常的算法时间为" (^ $n $3) "), 然后将结果应用于" $w-> " (时间为" (^ $n $2) ").")))
   (P "可以问: 如果节省了什么的话, 那么是什么呢? 回答是: 如果目标只是变换单一的向量, 那么什么也没有节省, 因为第二种时间总是超过第一种. "
      "然而, 如果有多于" $n "个向量需要变换, 那么就有净节省, 因为矩阵积只需要计算一次.")
   (P "寓意: 像矩阵乘法这样熟悉的操作可以被想成是符号复合, 而且复合可以节省计算时间.")
   (P "高效符号复合的其他例子包括: 两个" (Em "有穷状态转换器") "可以被组合为一个没有中间符号的转换器这一事实; "
      (SecRef "17") "所见的" (Em "去森林化") "; 以及" (Em "derivor") "或者" (Em "属性耦合文法")
      "的复合. 后两者可以被自动地用来将多遍编译器的诸阶段组合为单一阶段.")
   ((Fig "16.2" "符号复合.")
    (Square (&c* (Uline $ab) (Uline $bc)) (Uline $ac) (&c* $ab $bc) $ac 210 110
            (Uline (Mo ";")) (Mo ";") (&c* (den $hole) (den $hole)) (den $hole) "句法复合" "语义复合"))
   (SSec "16.2.2" "符号函数特化=部分求值")
   (P "将一个二参数函数" (&: (appl $f $x $y) (&-> (&c* $alpha $beta) $gamma)) "特化 (也称" (Em "限制") ") 于" (&= $x $a)
      "给出了函数" (&= (app (_ $f (: $\| (&= $x $a))) $y) (appl $f $a $y)) ". 因此, 函数特化具有多态类型"
      (MB (&: :fs (&-> (&c* $abc $alpha) $bc)))
      "部分求值是对应于函数特化的符号操作. 用" (&= :peval (den :mix)) "代表部分求值函数, 其正确性由"
      (FigRef "16.3") "中的图的交换性表达. 部分求值具有多态类型"
      (MB (&: :peval (&-> (&c* (Uline $abc) $alpha) (Uline $bc)))))
   ((Fig "16.3" "函数特化和部分求值.")
    (Square (&c* (Uline $abc) $alpha) (Uline $bc) (&c* $abc $alpha) $bc 190 110
            :peval :fs (&c* (den $hole) (Mtext "恒等")) (den $hole) "" ""))
   (Hd "部分求值的重新定义")
   (P "通过以" (Em "curry化") "的形式书写所涉及的函数, " :peval "的描述既可以简化也可以推广"
      (Fn "函数上著名的" (Q "curry") "同构是" (&simeq (par0 (&-> $alpha $bc)) (par0 (&-> (&c* $alpha $beta) $gamma))) ".")
      ". 这给出了" :peval "的一个新的多态类型:"
      (MB (&: :peval (&-> (Uline (&-> $alpha $bc)) $alpha (Uline b->c))))
      "其是一个更一般的多态类型的实例:"
      (MB (&: :peval (MixT $rho $sigma)))
      "为了保持我们对于可观察的值的强调, 我们将要求" $rho "是一个一阶类型 (即" (It "base") "或者一个类型" (UlX $t :L) ").")
   (P "评注. " :peval "的第二个输入是一个类型" $rho "的" (Em "值") ", 而不是一个值的" (Em "表示")
      ". 在实践中, 特别是当" :peval "是用一种强类型语言编写的时候, 可能需要处理表示而不是直接处理值. "
      "我们忽略这个方面, 部分是因为记号上的复杂性, 部分是因为在处理表示的表示的表示的...时, 表示的使用很快就会导致大小爆炸的问题. "
      "Launchbury处理过这个问题 " (Cites 169) ", 而且其也出现在" (SecRef "11") "中.")
   (Hd (Code "mix") "等式再探")
   (P (&in :mix $D) "是一个" (Em "部分求值器") ", 如果对于所有" (&in (&cm :p :a) $D) ","
      (MB (&approx (App. (den :p) :a) (den (App. (den :mix) :p :a))))
      "因此, 对于任何" (&+ $n $1) "个一阶值" (&cm :d (_ :d $1) $..h (_ :d $n)) ", 我们有"
      (&= (App. (den :p) :a (dseq)) :d) "当且仅当"
      (&= (App. (den (App. (den :mix) :p :a)) (dseq)) :d) ".")
   (SSec "16.2.3" "编译器和解释器的类型")
   (P "类似地, " (SecRef "3.1.1") "中的解释器和编译器的定义可以被优雅地重新陈述, 而且比以前稍微更一般一点:")
   (diagram 460 70
            (:ibox 110 7 :S :L)
            (:math 150 35 #:anchor "start" #:w 300
                   (: $= (setI :int (&approx (den :s :S) (App. (den :int :L) :s))))))
   (P "以及")
   (diagram 460 70
            (:tee 30 7 :S :T :L)
            (:math 155 35 #:anchor "start" #:w 300
                   (: $= (setI :comp (&approx (den :s :S) (den (App. (den :comp :L) :s) :T))))))
   (Hd "解释器可以被赋予类型吗?")
   (P "设我们有语言" :L "的一个解释器" :up ", 并且是用同一语言编写的" -- "即一个通用程序或自解释器. 根据定义, " :up
      "必须对于任何" :L "程序" :p "满足" (&approx (den :p) (App. (den :up) :p)) ". 因此, 随着" :p "取遍所有" :L "程序, "
      (App. (den :up) :p) "可以具有" (Em "任何") "程序可表达的类型. 一个困难的问题出现了: 可以非平凡地定义" :up "的类型吗"
      (Fn "在经典的可计算性理论中这个问题根本不会出现, 因为只有一种数据类型, 即自然数, 而所有程序都指称其上的函数. "
          "另一方面, 计算机科学家不愿意将所有数据编码为数, 因而要求具有变化的输入, 输出和数据类型的程序.") "?")
   (P "对于这个问题的传统回应是用一种" (Em "无类型") "语言编写解释器, 例如Scheme. "
      "这有一个缺点, 即难以验证解释器正确地实现了其输入语言的类型系统 (如果有的话). 理由在于有两类可能的错误: "
      "由被解释的程序中的错误所引起的, 以及由写得很糟的解释器所引起的. 没有类型系统的话, 就难以将一类解释时错误与另一类区分开来.")
   (Hd "良类型的语言处理器")
   (P "给定一个指称某个类型" $t "的值的源" :S "程序, 一个" :S "解释器应该返回一个类型为" $t
      "的值. 从同一个源程序, 一个编译器应该产生一个目标语言程序, 其" :T "指称等同于其源程序的" :S "指称. "
      "这与日常经验相符" -- "编译器是一种保持意义的程序变换, 对于其输入程序的类型不敏感 (只要其" (Em "确实是")
      "良类型的). 类似的要求适用于部分求值器.")
   (P "一个良类型的解释器需要具有许多类型: 每个可能的输入程序类型一个. 因此, 为了满足这些定义, 我们必须舍弃类型的"
      (Em "唯一性") ", 并允许解释程序的类型不由其句法唯一确定.")
   (P "编译器必须满足类似的要求. 一个例子: " (: $lambda :x (Mo ".") :x) "对于所有类型" $t "具有类型"
      (&-> (UlX $t :L) (UlX $t :L)) ". 因此, 其是从" :L "到" :L "的一个平凡但良类型的编译函数. (此后我们省略下标" :L ".)")
   (P "一个良类型的部分求值器可以应用于任何接受至少一个一阶输入的程序" :p ", 连同" :p "的第一个输入的值" :a ". 设" :p "具有类型"
      (Uline (&-> $rho $sigma)) ", 其中" $rho "是一阶的而" (&in :a (den $rho)) ". 那么, " (App. (den :mix) :p :a)
      "是一个程序" (_ :p :a) ", 其结果类型为" $sigma ", 即" (App. (den :p) :a) "的类型. 因此, " (_ :p :a) "具有类型"
      (Uline $sigma) "."
      (Ol (Li "解释器" (: :int $in)
              (Inl 32 60 (:ibox 2 2 :S :L))
              "是" (Em "良类型的") ", 如果其具有类型" (: $forall $alpha (Mo ".") (Uline (&-> alphaS $alpha)))
              (Fn "作为推论, " (den :int :L) "具有类型" (: $forall $alpha (Mo ".") (&-> alphaS $alpha))
                  ", 也就是说对于每个类型" $t "具有类型" (&-> (UlX $t :S) $t) ".") ".")
          (Li "编译器" (: :comp $in)
              (Inl 116 60 (:tee 2 2 :S :T :L))
              "是" (Em "良类型的") ", 如果其具有类型"
              (: $forall $alpha (Mo ".") (Uline (&-> alphaS (UlX $alpha :T)))) ".")
          (Li "部分求值器" :mix "是" (Em "良类型的") ", 如果其具有类型"
              (: $forall $rho (Mo ".") $forall $sigma (Mo ".") (Uline (MixT $rho $sigma)))
              ", 其中" $rho "取遍一阶类型.")))
   (P "评注. 良类型的解释器的定义假定了所有可观察的" :S "类型也是" :L "类型. 因此, 其没有考虑对" :S "值进行编码的可能性.")
   (SSec "16.2.4" "自应用和类型")
   (P "涉及自应用的定义常常(而且正当地)引起对于其良类型性的担忧. 我们在这里表明, " :mix "生成的编译器和目标程序 (甚至还有" :cogen
      ") 的自然类型可以从" (FigRef "16.1") "的少数几条类型规则推导出来. 令" (&: :source alphaS) "是一个指称类型" $alpha
      "的值的" :S "程序.")
   (Hd "第一个二村投影")
   (P "我们希望找到" (&= :target (App. (den :mix) :int :source)) "的类型. 以下推断的结论是目标程序具有类型"
      (&= (Uline $alpha) (UlX $alpha :L)) ", 即其是一个与源程序具有相同类型的" :L "程序. 这个推断只使用了" (FigRef "16.1")
      "的规则和多态变量的实例化."
      (MB (Rule #f
                (Rule #f
                      (Rule #f
                            (Rule #f (&: :mix (Uline (MixT $rho $sigma)))
                                  (&: :mix~ (MixT $rho $sigma)))
                            (&: :mix~ (MixT alphaS $alpha)))
                      (&: :int (Uline (&-> alphaS $alpha)))
                      (&: (App. :mix~ :int) (&-> alphaS (Uline $alpha))))
                (&: :source alphaS)
                (&: (App. :mix~ :int :source) (Uline $alpha)))))
   (Hd "第二个二村投影")
   (P "先前的推断表明" (App. :mix~ :int) "具有一个编译" (Em "函数") "的类型, 尽管其不是一个编译器" (Em "程序")
      ". 我们现在希望找到" (&= :compiler (App. :mix~ :mix :int)) "的类型. 事实证明, 从一个比" :int "的类型更一般的类型"
      (Uline a->b) "的程序" :p "开始, 在记号上更简单."
      (MB (Rule #f
                (Rule #f
                      (Rule #f
                            (Rule #f (&: :mix (Uline (MixT $rho $sigma)))
                                  (&: :mix~ (MixT $rho $sigma)))
                            (&: :mix~ (&-> (Uline (MixT $alpha $beta)) (Uline a->b)
                                           (Uline (&-> $alpha (Uline $beta))))))
                      (&: :mix (Uline (MixT $alpha $beta)))
                      (&: (App. :mix~ :mix) (&-> (Uline a->b) (Uline (&-> $alpha (Uline $beta))))))
                (&: :p (Uline a->b))
                (&: (App. :mix~ :mix :p) (Uline (&-> $alpha (Uline $beta)))))))
   (Hd "一些有趣的代换实例")
   (P "编译器可由第二个二村投影生成: " (&= :compiler (App. :mix~ :mix :int)) ". " :int "的类型是"
      (Uline (&-> deltaS $delta)) ", 是上面指派给" :p "的类型的一个实例. 根据同样的代换, 我们有"
      (&: :compiler (Uline (&-> deltaS (Uline $delta)))) ". 而且, " $delta "是任意选取的, 因此如所期望的那样, "
      (&: (den :compiler) (: $forall $delta (Mo ".") (&-> deltaS (Uline $delta)))) ".")
   (Hd "编译器生成器的类型")
   (P "甚至" :cogen "也可以由完全相同的技术赋予一个类型, 即"
      (Uline (&-> (Uline a->b) (Uline (&-> $alpha (Uline $beta)))))
      "; 但是这棵树相当复杂. " :cogen "的类型的一个代换实例是解释器的类型到编译器的类型的转换.")
   (P "因此, " (den :cogen) "的类型是" (&-> (Uline a->b) (Uline (&-> $alpha (Uline $beta))))
      ", 其看起来像是恒等函数的类型(!), 只是带有一些下划线. 然而, 其有着实质的不同, 因为其描述了程序生成. 具体来说"
      (Ol (Li (den :cogen) "将一个二输入程序" :p "变换为另一个程序" :p-gen ", 使得对于任何" (&in :a $D))
          (Li (&= :p^ (App. (den :p-gen) :a)) "是一个程序, 其")
          (Li "对于任何" (&in (&cm (_ :d $1) $..h (_ :d $n)) $D) "计算"
              (MB (&approx (App. (den :p^) (dseq)) (App. (den :p) :a (dseq))))))
      "甚至可以将函数" (den :cogen) "描述为" (Em "currying的一个内涵版本")
      ", 其作用于程序文本而不是函数. 顺着这个思路, " (den :cogen) "的类型具有一个代换实例"
      (MB (&: (den :cogen) (&-> (Uline (&-> $alpha $bc)) (Uline (&-> $alpha (Uline b->c)))))))
   (P "在大多数高阶语言中, 只需要对于一个类型为" (par0 (&-> (&c* $alpha $beta) $gamma)) "的程序文本进行平凡的修改就可以得到一个类型为"
      (par0 (&-> $alpha $bc)) "的变体, 并且具有相同的 (或者更好的) 计算复杂度. 因此, 可以容易地构造一个变体" (^ :cogen $prime)
      ", 其首先在其程序输入上进行这种修改, 然后在结果上运行" :cogen ". " (^ :cogen $prime) "所计算的函数将具有类型:"
      (MB (&: (den (^ :cogen $prime))
              (&-> (Uline (&-> (&c* $alpha $beta) $gamma)) (Uline (&-> $alpha (Uline b->c))))))
      "这恰好就是curry变换的类型, 加上一些下划线.")
   (Sec "16.3" "一些研究问题")
   ((Ex "16.1") "非形式化地验证一个具有整数和布尔数据的简单解释器的类型正确性.")
   ((Ex "16.2") (FigRef "16.1") "不包含任何用以推导出程序具有形式为" (UlX $t :L) "的类型的" (Em "引入")
                "规则. 问题: 对于一种固定的编程语言, 找到适合于表明给定的程序具有给定的类型的类型推断规则.")
   ((Ex "16.3") "对于一种熟悉的语言, 例如" $lambda
                "演算, 表述一集类型推断规则, 其足够一般以验证各种编译器, 解释器和部分求值器的类型正确性.")
   ((Ex "16.4") "为这些类型找到一种合适的模型论 (domain, 理想, 等等). 之前给出的类型语义使用普通的集合, 但是出于计算的目的, domain最好是"
                $omega "代数的, 并且程序所操纵的值应该只取遍可计算的元素.")
   (Ch "17" "程序变换")
   (P "自John McCarthy的开创性论文 " (Cites 180) " 以来, 程序变换已被研究多年. Burstall和Darlington设计了一种被广泛引用的方法 "
      (Cites 43) ", 而他们和许多其他人开发了计算机辅助的变换系统. 他们的方法可以达成渐近的(超线性)加速, "
      "与我们在部分求值中所见的常数加速形成对比. 这种系统的一个反复出现的问题是不完全的自动化, "
      "这导致用户需要阅读 (并评估其效率!) 未完全变换的程序.")
   (P "部分求值可以被视为Burstall和Darlington的" (Q "折叠/展开")
      "方法论的一个自动化的实例. 我们描述他们的框架, 并使用他们的方法论表达一个简单的自动在线部分求值器. 我们也描述Wadler的"
      (Q "无树变换器") ". 这是Turchin的" (Q "超编译") "的一种应用, 也是折叠/展开变换的另一个自动化的实例.")
   (Sec "17.1" "一种带有模式匹配的语言")
   (P "为了呈现的简单和优雅, 我们使用一种基于模式匹配的程序形式, 假定所有数据都是结构化的. "
      (FigRef "17.1") "展示了该语言的句法, " (FigRef "17.2") "则展示了其语义. 这里一个程序是一集形式为" (Code "L -> R")
      "的" (Em "重写规则") ", 用于变换树状结构的值.")
   (Hd "额外的句法限制")
   (P "函数名, 构造子名和变量名两两不相交; 规则" (Code "L -> R") "右侧的每个变量必须也出现在其左侧" (Code "L") "之中; 以及"
      (Em "左线性") ": 没有变量在同一个左侧之中出现两次.")
   ((Fig "17.1" "模式匹配语言的句法.")
    (MB (Tab #:attr* '((columnspacing "1.5em 1em 1em 3em")) "left left center left left"
             (list (M "Pgm :") (Mtext "程序") $::= (M "Defn_1...Defn_n") "")
             (list (M "Defn :") (Mtext "函数规则") $::= (M "L -> R") "")
             (list (M "L :") (Mtext "左侧") $::= (M "f P_1...P_n") "")
             (list (M "P :") (Mtext "模式") $::= (Sp :x $\| (M "c P_1...P_n")) "")
             (list (M "t,s,R :") (Mtext "项") $::= :x "")
             (list "" "" $\| (M "f t_1...t_n") (Mtext "函数调用"))
             (list "" "" $\| (M "c t_1...t_n") (Mtext "构造项"))
             (list (M "f,g,... :") (Mtext "函数名") "" "" "")
             (list (M "x,y,... :") (Mtext "变量") "" "" "")
             (list (M "c,... :") (Mtext "构造子") "" "" ""))))
   (SSec "17.1.1" "语义")
   (P "语义可以非形式化地陈述如下: 设给定一个程序" :p "和一个" (Em "基项") :t
      ", 即包含构造子和函数名但是没有变量的项. 首先, 在" :t "中选取任意的函数调用" (M "f t_1...t_n")
      ", 连同" :p "中的一条其模式匹配" (M "t_1...t_n") "的函数规则" (M "f P_1...P_n -> R") ". 于是, 在将适当的项代换"
      :f "的模式变量之后, " :t "中的调用" (M "f t_1...t_n") "被所选规则的右侧" :R "替换. 只要项中还有函数调用, 就可以这样做.")
   (P "为了使得这个想法具体, 我们引入一些概念. 一个" (Em "代换") $theta "是一个从变量到基项的映射. 项" (M "%t")
      "代表将项" :t "中的每个变量" :X "替换为" (M "%X") "的结果. (这是非常简单的, 因为项没有诸如" $lambda
      "这样的定义局部作用域的算子.) 项" (M "%t") "被称为" :t "的一个" (Em "实例") ". 另一种说法是, " (M "t'") (Em "匹配") :t
      ", 如果其是" :t "的一个实例.")
   (P "一个" (Em "上下文") "是一个项" (Code "t[]") ", 其恰有一个" (Code "[]") " (一个" (Q "洞")
      ") 的出现, 位于另一个项可以合法出现的地方, 例如" (Code "(f (g [] Nil) Nil)") ". 作为一种特殊情形, "
      (Code "[]") "自身也是一个上下文. 此外, 我们令" (M "t[t']") "代表将" (Code "t[]") "中" (Code "[]") "的出现替换为"
      (M "t'") "的结果. 因此, 书写" (M "u = t[t']") "就指出了" (M "t'") "在" :u "中的一个特定出现, 而" (M "t[t'']")
      "是将" :u "中的那个" (M "t'") "替换为" (M "t''") "的结果.")
   (P (FigRef "17.2") "定义了断言" (M "t => t'") ", 意即" :t "可以按照上面非形式化描述的那样重写为" (M "t'") ".")
   (Hd "确定性")
   (P (M "t = t'[t'']") "中的项" (M "t''") "被称为一个" (Em "可约式") ", 如果其可由" (Q "函数调用")
      "语义规则3重写. 此外, 称" :t "处于" (Em "规范形式") ", 如果其不包含可约式. 归约" (M "t => ...")
      "在两个方面可以是非确定性的:"
      (Ol (Li "项" :t "可能包含数个可约式; 或者")
          (Li "一个可约式可能可由多于一条程序重写规则归约.")))
   (P "对于 (1), lambda演算和许多函数式语言的" (Em "合流性质")
      "确保了没有两个终止的计算序列会产生不同的结果. 尽管如此, 计算机实现仍然必须采取某种确定性的策略. "
      "一种常见的方法是通过将规则1的适用性限制于特定的上下文来选择一个" (Q "注意点")
      ", 也就是重新定义上下文的概念以选择项" :t "至多一种分解为形式" (M "t'[t'']") "的方式, 其中" (M "t''") "是一个可约式.")
   (P "对于 (2), 许多实现按照程序规则书写的顺序应用规则, 直到在注意点处找到匹配. 另一种方法是仅当没有两条规则"
      (M "L->R") "和" (M "L'->R'") "的左侧具有公共实例" (&= (M "%L") (: (Msup $theta $prime) (M "L'"))) "时才接受一个程序为良形式的.")
   (P "我们采用后者, 以避免关于当只有部分数据可用时规则可以按何种顺序应用的棘手讨论.")
   ((Fig "17.2" "重写语义.")
    (MB (Tab #:attr* '((columnspacing "2em") (rowspacing "0.8em")) "left"
             (list (Mtext "1. 上下文") (Rule #f (M "t' => t''") (M "t[t'] => t[t'']")))
             (list (Mtext "2. 传递性") (Rule #f (M "t => t', t' => t''") (M "t => t''")))
             (list (Mtext "3. 函数调用") (Rule #f (&in (M "L -> R") :Pgm) (M "%L => %R"))))))
   (Hd "按值调用语义")
   (P "这可以通过将上下文规则限制为以下规则来定义:"
      (MB (: (Mtext "(值上下文)") $quad (Rule #f (M "t' => t''") (M "t[t']^{in} => t[t'']^{in}")))))
   (P "这里" (M "t[t']^{in}") "代表一个" (Em "最左最内") "上下文, 意即" (M "t'")
      "是一个不包含子调用的调用, 并且其左边没有完整的调用. 因此, 构造子子项之中的调用会被求值, "
      "而函数参数在执行代换之前会被完全求值. 显然, 任何包含一个可约式 (即不处于规范形式) 的项也包含一个处于值上下文中的可约式.")
   (Hd "惰性求值")
   (P "这是按名调用的一种变体, 在函数式语言中被大量使用. 其特征在于用户定义的函数" (Em "和数据构造子")
      "都不对其参数求值, 除非需要, 例如为了执行匹配或者为了打印程序的最终输出. 其由如下限制上下文规则来定义:"
      (MB (: (Mtext "(惰性上下文)") $quad (Rule #f (M "t' => t''") (M "t[t']^{lazy} => t[t'']^{lazy}"))))
      "其中" (M "t[t']^{lazy}") "代表一个具有子项" (M "t'") "的项, 该子项不包含在任何构造子之中, 并且没有调用始于其左边. "
      "注意到一个项可能包含一个或更多的可约式, 但仍然没有处于惰性上下文中的可约式 (正如下一个例子).")
   (P "因此, 求值尽可能地由外向内进行. " (M "c E_1...E_n") "的构造子成分根本不被求值, 而函数参数在执行代换之前不被求值"
      (Fn "在实践中, 实现使用" (Q "按需调用") "以避免重复的子计算. 这并不改变程序的意义, 只是改变其效率.")
      ". 只有存在对于更多输出的需求时 (例如来自打印程序), 才会出现进一步的归约. 以下是一个例子. "
      "最后一行中的调用不会被进一步求值, 除非有外部的需求."
      (MLines "append [append (Cons A Nil) (Cons B Nil)]^{lazy} (Cons C Nil) =>"
              "[append (Cons A (append Nil (Cons B Nil)))]^{lazy} (Cons C Nil) =>"
              "Cons A (append (append Nil (Cons B Nil)) (Cons C Nil))"))
   (P "以下例子说明了惰性语义会为那些使用按值调用将会循环的程序指派有意义的结果. 这里, "
      (Code "ones") "直觉上是一个" (Code "1") "的无穷列表, 而" (Code "take u v") "返回" (Code "v") "的前" $n "个元素, 其中"
      $n "是列表" (Code "u") "的长度."
      (CodeB "f n  -> take n ones
ones -> Cons 1 ones

take Nil ys  -> Nil
take (Cons x xs) (Cons y ys) -> Cons y (take xs ys)"))
   (P "在以下例子中, 惰性求值在第一行之后停止. 为了说明, 我们假定打印程序需求整个输出, 反复强迫对构造子参数求值:"
      (MB (Tab #:attr* '((columnspacing "0.4em")) "left"
               (list (M "f (Cons A (Cons B Nil))") $rArr (M "Cons 1 (take (Cons B Nil) ones)"))
               (list "" $rArr (M "Cons 1 (Cons 1 (take Nil ones))"))
               (list "" $rArr (M "Cons 1 (Cons 1 Nil)")))))
   (Sec "17.2" "折叠/展开变换")
   (P "Burstall和Darlington所用的变换 " (Cites 43) " 展示在" (FigRef "17.3") "中, 其表明了如何将新规则添加到给定的集合"
      :Pgm ". 变换" (Q "定义") "允许引入一条新的函数规则, 或者可以扩展一个既有的定义, 从而使得程序在比以前更多的输入上有定义. "
      (Q "实例化") "允许特化一条既有的规则. " (Q "展开") "就像" (Q "函数调用")
      "语义规则一样, 在执行所需的代换之后, 将函数定义的调用替换为其右侧. " (Q "折叠") "则做相反的事情.")
   (Hd "限制")
   (P "如果过于自由地使用, " (FigRef "17.3") "的变换可能会导致不一致的或者形式糟糕的程序. " (Q "定义")
      "的限制确保了新定义的函数值不会与旧的冲突. 实例化" (Em "总是")
      "会导致重叠, 但是不会与既有的定义冲突. 因此, 变换后的程序可能包含许多重叠的规则, "
      "所以可以执行最后一遍以移除不需要的或者不可达的规则来得到一个完全而极小的集合.")
   (P "最后, 我们将" (Q "实例化") "和" (Q "折叠") "变换限制为" (Em "仅当") "结论是如" (FigRef "17.1")
      "所定义的规则时才能应用. 特别地, 这禁止了在左侧之中引入重复的变量或者嵌套的函数调用, 或者在右侧之中引入在左侧找不到的变量.")
   ((Fig "17.3" "程序变换.")
    (MB (Tab #:attr* '((columnspacing "2em") (rowspacing "0.9em")) "left"
             (list (Mtext "(定义)")
                   (Rule #f (Txt :Pgm "不包含满足" (M "L") "与" (M "L'") "重叠的规则" (M "L -> R"))
                         (&in (M "L' -> R'") :Pgm)))
             (list (Mtext "(实例化)")
                   (Rule #f (&in (M "L->R") :Pgm) (&in (M "%L -> %R") :Pgm)))
             (list (Mtext "(展开)")
                   (Rule #f (: (&in (M "L->R") :Pgm) (Mtext "&nbsp;且&nbsp;") (&in (M "L' -> R'[%L]") :Pgm))
                         (&in (M "L' -> R'[%R]") :Pgm)))
             (list (Mtext "(折叠)")
                   (Rule #f (: (&in (M "L->R") :Pgm) (Mtext "&nbsp;且&nbsp;") (&in (M "L' -> R'[%R]") :Pgm))
                         (&in (M "L' -> R'[%L]") :Pgm))))))
   (SSec "17.2.1" "例子")
   (P (FigRef "17.3") "以完全自由的方式添加规则, 因此在讨论自动化这些变换的方法之前, 我们先给出一些例子. 一种常见的使用模式:"
      (Ol (Li "设计一个新的" (Em "定义") ", 然后")
          (Li (Em "实例化") "它以使得能够")
          (Li "在各个地方" (Em "展开") ", 随后")
          (Li "将所得的规则" (Em "折叠") "进更早的规则之中."))
      "设计新的定义需要最多的创造力, 因而其有时被称为一个" (Q "eureka")
      "步骤. 这个循环可以重复, 随后是最后一个阶段, 移除冗余的或者不可达的规则以得到一个完全而不重叠的集合.")
   (Hd "双重append")
   (P "以下带有模式匹配的程序定义了" (Code "h") ":"
      (CodeB "1. h us vs ws  -> append (append us vs) ws
2. append Nil ys          ->  ys
3. append (Cons x xs) ys  ->  Cons x (append xs ys)")
      "并且遍历其第一个参数" (Code "us") "两次. 为了将其变换为一个更高效的单遍程序, 我们将" (Code "h")
      "的定义实例化两次, 随后是一些展开, 而最后是折叠, 如下所示."
      (CodeB "4. h Nil vs ws         -> append (append Nil vs) ws       (1,2)
5. h (Cons u us) vs ws -> append(append (Cons u us)vs) ws (1,3)")
      "展开最内的" (Code "append") "调用给出"
      (CodeB "6. h Nil vs ws         -> append vs ws                     (4,2)
7. h (Cons u us) vs ws -> append (Cons u(append us vs)) ws (5,3)")
      "而展开其中最外的调用给出"
      (CodeB "8. h (Cons u us) vs ws -> Cons u (append(append us vs) ws) (7,3)")
      "最后, 以" (Code "h") "的原始定义折叠给出"
      (CodeB "9. h (Cons u us) vs ws -> Cons u (h us vs ws)              (8,1)")
      "选取一个极小的完全集合给出了想要的程序, 其只遍历" (Code "h") "的第一个参数一次:"
      (CodeB "6.   h Nil vs ws           ->  append vs ws
9.   h (Cons u us) vs ws   ->  Cons u (h us vs ws)
2.   append Nil ys         ->  ys
3.   append (Cons x xs) ys ->  Cons x (append xs ys)"))
   (Hd "关于自动化的初步想法")
   (P "上面的例子遵循" (Q "定义, 实例化, 展开, 折叠")
      "这个循环, 而一些特征提示了如何使得这个过程更加完全地自动化. 设我们将变换过程想成是从一个程序和一条" (Q "感兴趣的规则")
      (M "L_{initial} -> R_{initial}") "开始, 并且我们将原始程序与新构造的规则分开.")
   (P "在例子中, 我们从感兴趣的规则开始, 并添加新规则, 然后又依次处理这些新规则. 自然可以用一个由已被选中加以注意的规则构成的集合"
      (Em "Pending") ", 连同一个由已被添加到变换后的程序的完成了的规则构成的集合" (Em "Out") "来描述这一点. 在刚才所见的例子中, 最初"
      (&= $Pending (cur0 (M "h us vs ws -> append(append us vs)ws"))) ", 而" (&= $Out $empty-set) ".")
   (P "变换处理Pending中的规则. 有的会导致新的定义, 其被添加到Pending以供进一步处理, 而其他的则立即被添加到Out, "
      "以出现在最终的变换后的程序中. 我们还没有描述核心的问题: 新的定义是如何设计出来的. 在后面的节中将会看到两种特殊的变换算法, "
      "一种用于部分求值, 一种用于去森林化, 而且每种都有自己的定义策略. 然而, 据我们所知, 还没有人成功地将完整的折叠/展开范式自动化.")
   (Hd "Fibonacci")
   (P "将同样的方法应用于一个计算第" $n "个Fibonacci数的指数时间程序会产生更加戏剧性的加速. 简单起见, " $n
      "使用构造子表示为" (M "0+1+1...+1") ", 其中二元构造子" (Code "+") "以中缀记号书写. 这个例子遵循"
      (Q "定义, 实例化, 展开, 折叠") "这个循环, 但是要更有创造性一点."
      (CodeB "1.  fib x   -> f x
2.  f 0     -> 0
3.  f 0+1   -> 0+1
4.  f n+1+1 -> f(n+1) + f(n)")
      "首先由一个所谓的" (Q "eureka!") "步骤引入一条新的规则" (Code "5") ", 将其实例化两次, 然后展开一些" (Code "f")
      "调用. 这里" (Code "(_,_)") "是一个序对构造子, 以" (Q "外缀") "记号书写."
      (CodeB "5.  g x   ->  (f(x+1),f(x))
6.  g 0   ->  (f(0+1),f(0))  -> (0+1,0)
7.  g x+1 ->  (f(x+1+1),f(x+1))
8.  g x+1 ->  (f(x+1) + f(x), f(x+1))")
      "调用" (Code "f(x+1)") "出现了两次, 这提示了一个新的定义以消除公共子表达式:"
      (CodeB "9.  h (u,v) -> (u + v, u)")
      "先以" (Code "h") "的定义折叠, 然后以原始的" (Code "g") "的定义折叠, 给出:"
      (CodeB "10.  g x+1 ->  h(f(x+1), f(x))
11.  g x+1 ->  h(g(x))")
      "最后的变换是用" (Code "g") "来表达" (Code "fib") ":"
      (CodeB "12.  snd (u, v)        ->  v
13.  snd (f(x+1),f(x)) ->  f(x)
14.  snd (g(x))        ->  f(x)
15.  fib x ->  snd(g(x))")
      "选取一个极小的完全集合给出了变换后的程序:"
      (CodeB "15.  fib x   ->  snd(g(x))
 6.  g 0     ->  (0+1,0)
11.  g x+1   ->  h(g(x))
 9.  h (u,v) ->  (u + v, u)")
      "出现了一项重大的改进, 因为变换后的程序的运行时间从指数的减少到了线性的, 假定要么是按值调用, 要么是按需调用求值.")
   (SSec "17.2.2" "正确性")
   (P "对于一般的优化, 感兴趣的规则就只是对程序的主函数的调用, 正如上面的例子. 对于部分求值, 我们感兴趣的是"
      (Em "函数特化") ", 因此感兴趣的规则是一个赋予某些静态输入以值的调用, 例如" (M "f_{5,7} y z -> f 5 7 y z") ".")
   (P "正确性意味着, 任何对于" (M "L_{initial}") "的调用在变换后的程序中给出的结果与在原始程序中恰好相同. "
      "对于某些目的, 这可以被放宽, 从而一个变换后的程序是可接受的, 如果其" (Em "至少")
      "在原始程序终止的所有输入上终止, 并且在这些输入上给出相同的回答. "
      "更难接受的是变换后的程序" (Em "更少") "终止, 而如果其给出不同的回答, 那就相当不可接受了.")
   (P "对于正确性的完整讨论超出了本书的范围; 形式化的处理见Kott和Courcelle " (Cites 154 63)
      ". 直觉上, 展开是正确的, 因为其遵循重写规则所描述的执行, 而定义和实例化不会出错. 另一方面, 折叠实际上是在"
      (Q "逆向运行程序") ", 这在某些情况下可能会导致丧失终止性. 为了看出这一点, 考虑规则" (Code "f x -> x+1") ". 这里项"
      (Code "x+1") "可以被折叠进同一条规则的左侧, 产生" (Code "f x -> f x")
      ". 这是一个平凡地完全且不重叠的程序, 但是永远不会终止.")
   (P "在按值调用之下, 展开可能会增加终止性, 一个例子是"
      (CodeB "f x   ->  g x (h x)
g u v ->  u+1
h y   ->  h y")
      "其中展开" (Code "g") "调用产生" (Code "f x -> x+1") ". 这对于所有" (Code "x") "都会终止, 尽管原始程序在按值调用之下"
      (Em "从不") "终止.")
   (SSec "17.2.3" "引导程序变换")
   (P (FigRef "17.3") "的规则是高度非确定性的, 特别是关于作出新的定义和实例化. 我们看到, 必须小心避免改变程序的终止性质. "
      "另一方面, 可以实现可观的收益, 例如将Fibonacci程序从指数时间改进为线性时间.")
   (P "在本节中, 我们描述一种一般的目标导向的变换方法. 其首先会被特化以产生一个简单的在线部分求值器, "
      "之后则会给出一种移除中间数据结构的方式, 例如" (SecRef "17.2.1") "的" (Q "双重append") "中的情况.")
   (Hd "一种确定性变换的方法")
   (P "除了原始程序之外, 这种方法还使用两个规则集合: " (Em "Out") ", 即到目前为止已被添加到变换后的程序的规则; 以及"
      (Em "Pending") ", 即一个由尚未被处理的规则构成的集合. 最初Pending只有一条目标规则, 代表在未刻画的输入上对程序的调用. "
      "Pending中的每条规则具有形式" (Code "L -> R") ", 其中项" (Code "R")
      "以某个在符号地执行原始程序时得到的项作为一个实例. (这本质上与Turchin的" (Em "基本格局") "相同 " (Cites 263) ".) "
      (Code "L") "定义了一个新的函数, 其将出现在变换后的程序中.")
   (P "Pending中的规则一次处理一条, 有时会导致新的规则被添加到Out或Pending. 当不剩下未处理的规则时, 算法停止. "
      "一条非形式化的算法不变量: 规则集合" (&cup $Out $Pending) "与原始程序" :Pgm "的意义是一致的. 完成之后, Out就是变换后的程序.")
   (P "我们隐式地假定" (Em "变量名标准化") ", 从而Pending和Out永远不会包含仅在左侧变量的名字上有所不同的规则"
      (M "L -> R") "和" (M "L' -> R'") ". 一般的方法如下:"
      (Ol (Li "模拟程序的计算, 使用变量代表未知的值. 允许所有可能的程序输入.")
          (Li "在每个阶段寻找一个" (Em "潜在的可约式") ". 如果变量不足以继续模拟, 那么以所有可能相关的方式实例化它们.")
          (Li "只要可能就展开可约式. 理由: 在变换时完成的计算不需要在变换后的程序中完成.")
          (Li (Em "不") "展开的理由:"
              (Ul (Li "所选的语义不会展开.")
                  (Li "当前的调用格局以前见过. 过于自由地展开可能会导致变换时的循环. 一种适当的响应是" (Em "特化") "或"
                      (Em "记忆化") ", 即生成代码来调用以前见过的格局 (一个折叠步骤)"
                      (Fn "这可以被称为一种" (I "déjà vu") "策略.") ".")
                  (Li "没有充分的信息来判定哪条规则将会应用于可约式. 响应: 作出一个新的函数定义" (M "f P_1...P_n -> B")
                      "; 将潜在的可约式折叠为对" (Code "f") "的调用; 并且如2中那样实例化新的规则以考虑所有可能的规则匹配.")))))
   (Sec "17.3" "由折叠/展开进行的部分求值")
   (P "以下是当前语言的一个简单的在线部分求值器的概要, 其具有之前用过的一种控制策略: 只要没有动态测试出现就展开, "
      "并且特化对于以前见过的格局的调用. 我们假定按值调用语义, 正如前面各章的部分求值器.")
   (Hd "一个部分求值算法")
   (P "算法展示在" (FigRef "17.4") "中. 其从一条初始的目标规则" (M "L_0 -> R_0") "开始, 其中" (M "R_0")
      "通常是一个应用于一些常量和一些基项的函数名. 注意点是最左最内的调用, 而添加到Pending的规则具有形式"
      (M "... -> f P_1...P_n") ", 其中在右侧的基本格局中, 每个" (M "P_i") "要么是一个变量, 要么是一个基项.")
   (P "在一个调用" (M "f t_1...t_n") "中, 如果参数" (M "t_i") "不包含变量, 那么其将被归约, 直到知道其值" (M "t_i'")
      " (其可能是或者包含一个调用). 这为在某些" (M "t_i") "求值为基项的情况下通过定义创建" (Code "f")
      "的一个特化版本铺平了道路. 实例化是为了确保完全性" -- "即所有可能适用的规则也会得到处理.")
   ((Fig "17.4" "由折叠/展开进行的部分求值.")
    (MB (Lines
         (Mtext "主程序")
         (: (&:= $Out $empty-set) $\;)
         (: (&:= $Pending (cur0 $init)) $\;)
         (Sp $while (Txt $exist "一条未标记的规则" (&in (M "L_0->R_0") $Pending)) $do)
         (Ind 1.5 (Txt "标记它;"))
         (Ind 1.5 (Sp $forall. (Txt (&in (M "L -> R") $Program) "以及" (&cm $theta (_ $theta $0)))
                      (Bk "such that") (&= (M "%L") (: (_ $theta $0) (M "R_0"))) $do))
         (Ind 3 (Txt "将" (: (_ $theta $0) (M "L_0 -> ") (TT (M "%R"))) "添加到Out;"))
         $blank
         (Txt $T:script "的定义")
         (Eqs (list (TT :x) $= :x)
              (list (TT (M "c t_1...t_n")) $= (: (M "c ") (TT (M "t_1")) $..h (TT (M "t_n"))))
              (list $blank "" "")
              (list (TT (M "f t_1...t_n")) $= ""))
         (Ind 3 (Sp $let (&cm (&= (M "u_1") (TT (M "t_1"))) $..h (&= (M "u_n") (TT (M "t_n")))) $in.))
         (Ind 3 (Sp $let (&= (tu0 (_ $theta $0) (M "L_0->R_0")) (app $Make_new (M "f u_1...u_n"))) $in.))
         (Ind 3 (Sp $if. (&in (M "L_0 -> R_0") $Pending) $then. (: (_ $theta $0) (M "L_0")) $else.))
         (Ind 3 (Sp $if. (Txt $exist "规则" (&in (M "L -> R") :Pgm) "和" $theta "满足" (&= (M "%L") (M "f u_1...u_n")))
                    $then. (TT (M "%R")) $else.))
         (Ind 4.5 (Txt "将" (M "L_0 -> R_0") "添加到Pending;"))
         (Ind 4.5 (Sp $result (: (_ $theta $0) (M "L_0"))))
         $blank
         (Txt $Make_new "的定义")
         (Sp (&= (app $Make_new (M "f t_1...t_n")) (tu0 $theta (M "g x_{i1}...x_{im}->f s_1...s_n"))) $where)
         (Ind 1.5
              (Lines
               (Eqs (list (M "s_i") $= (Sp $if. (Txt (M "t_i") "是基项") $then. (M "t_i") $else. (M "x_i")))
                    (list (: $theta (par0 (M "f s_1...s_n"))) $= (M "f t_1...t_n")))
               (Txt :g "是一个新的函数名, 只依赖于" :f "和那些是基项的" (M "s_i"))
               (&= (setE (_ $i $1) $..h (_ $i $m)) (setI $i (Txt (M "t_i") "不是基项"))))))))
   (Hd "解释")
   (P "用部分求值的术语来说, 我们假定初始的调用格局包含一些是基项的参数和一些变量. 没有因展开而被重写的变量保持不变, 而构造子的参数会被变换.")
   (P "函数" (TT $hole) "展开一个调用, 只要静态可用的信息足以看出要应用哪条规则. "
      "当需要动态信息时, 在部分求值时就没有左侧会匹配, 于是创建一条新的规则. " (Q "Make_new")
      "的效果是创建一个新的函数, 其特化于当前调用的所有那些是基项的参数. 因此, 只要遇到动态测试就会创建新的函数, 这是我们以前见过的一种策略.")
   (P "用折叠/展开的术语来说, Pending只包含新函数的定义" (M "L_0 -> R_0") ", 要么是初始的那个, 要么是当没有左侧匹配当前格局时在"
      (TT $hole) "中设计出来的那些.")
   (P "在主程序中, 条件" (&in (M "L -> R") $Program) "和" (&= (M "%L") (: (_ $theta $0) (M "R_0"))) "推出规则"
      (: (_ $theta $0) (M "L_0 -> %R")) "可由实例化和展开得到.")
   (P "添加到Out的规则是由" (: (_ $theta $0) (M "L_0 -> %R")) "通过应用函数" (TT $hole)
      "得到的, 其要么进一步展开, 要么以一个其定义已被放在Pending中的函数折叠.")
   (P "因此, 每个步骤都遵循Burstall和Darlington的规则之一. 可以看出Out将会是一个完全而不重叠的集合, 只要原始程序是这样的.")
   (Hd "例子")
   (P "我们将Ackermann函数" (Code "ack m n") "特化于" (Code "m") "的静态值, 书写" (M "1,2,...") "而不是" (M "0+1,0+1+1,...")
      ". 初始的规则是" (M "a_2 x -> ack 2 x") ", 而原始程序是"
      (CodeB "ack 0 n     ->  n+1
ack m+1 0   ->  ack m 1
ack m+1 n+1 ->  ack m (ack m+1 n)")
      "应用上面的算法依次构造"
      (MB (Tab #:attr* '((columnspacing "0.4em 0.4em 2em")) "left center left left"
               (list $Pending $= (cur0 (M "a_2 x -> ack 2 x")) (Mtext "初始"))
               (list $Out $= (cur0 (M "a_2 0 -> 3")) (Txt "将" :x "匹配为" :0 ", 完全求值"))
               (list $Pending $= (cur0 (M "a_1 y -> ack 1 y,...")) (Txt "将" :x "匹配为" (M "n+1") ", 添加函数" (M "a_1")))
               (list $Out $= (cur0 (M "a_2 n+1 -> a_1 (a_2 n),...")) (Mtext "调用新的函数"))
               (list $Out $= (cur0 (M "a_1 0 -> 2,...")) (Txt "将" :x "匹配为" :0 ", 完全求值"))
               (list $Out $= (cur0 (M "a_1 n+1 -> (a_1 n)+1,...")) (Txt "由" (M "a_1 n+1 -> ack 0 (ack 1 n)"))))))
   (Hd "最后的评注")
   (P "因此, 至少有一种部分求值算法可以使用折叠/展开变换来表达. 我们希望读者能够看出, "
      "前面各章的更复杂的离线算法也可以被视为Burstall和Darlington的方法的实例.")
   (P "这个方案是确定性的, 并且折叠以充分有纪律的方式进行以避免丧失终止性. 另一方面, 其遭受着在之前的部分求值器中见过的三个弱点:"
      (Ul (Li "其可能会增加终止性, 因为某些展开会在按值调用语义不会这样做的时候进行.")
          (Li "部分求值可能会产生无穷多的剩余规则, 或者在基本值上计算时可能会不产出地循环.")
          (Li "子计算可能会被重复.")))
   (Sec "17.4" "超编译和去森林化")
   (P (Em "超编译") " (在" (Q "受监督的编译") "的意义上) 是一种由Valentin Turchin于20世纪70年代在苏联发展的程序变换技术. "
      "出于数个理由, 本书对其感兴趣:"
      (Ul (Li "历史的: 看起来Turchin以及独立地Beckman等人最先意识到第三个二村投影会产生一个程序生成器的生成器 (Futamura只描述了前两个) "
              (Cites 263 92 19) ".")
          (Li "哲学的: 超编译是" (Q "元系统跃迁") "这一非常一般的概念的一种具体体现 " (Cites 266 98) ".")
          (Li "能力: 超编译既可以进行部分求值, 也可以移除中间数据结构, 正如" (SecRef "17.2.1") "的" (Q "双重append") "例子所见.")))
   (P "另一方面, 完全一般的超编译还没有在没有手工注解的情况下被自应用过, 部分是因为关于终止性的问题.")
   (P "Turchin的工作只是在近年来才在西方得到赏识 " (Cites 267)
      ". 其早期的论文是用俄文写的, 并且是用西方读者不熟悉的函数式语言Refal表达的. 许多重要的想法和洞察可以追溯到20世纪70年代, "
      "但是那项工作有一些未了结之处, 例如语义并不总是被精确地保持.")
   (P "Wadler的" (Q "去森林化") " " (Cites 274)
      " 具有更坚实的语义基础, 可以被视为超编译对于惰性语言的一种有限的应用. 在本节中, "
      "我们将呈现在我们的构想之中是Turchin和Wadler的想法的本质的东西, 也使用一种惰性函数式语言.")
   (Hd "一个例子")
   (P "之前使用无穷列表的程序, 其初始规则为" (Code "f n -> take n ones") ", 具有一个不能立即展开的调用. 实例化" (Code "n") "并展开"
      (Code "ones") "产生可被重写的规则:"
      (CodeB "f Nil          -> take Nil ones
f (Cons x xs)  -> take (Cons x xs) (Cons 1 ones)")
      "展开" (Code "take") "调用产生:"
      (CodeB "f Nil          -> Nil
f (Cons x xs)  -> Cons 1 (take xs ones)")
      "包含了格局" (Code "take xs ones") ", 而其已经见过了. 这可以被折叠回" (Code "f") "以产生一个更简单和更快的程序:"
      (CodeB "f Nil          -> Nil
f (Cons x xs)  -> Cons 1 (f xs)"))
   (Hd "非形式化的解释")
   (P "模拟计算以考虑到对于任何" (Code "n") "的" (Code "f n") "中的所有构造子. 为了找到最外的构造子, 有必要找到"
      (Code "take n ones") "的最外构造子. 第一条" (Code "take") "规则需要将" (Code "n") "实例化为" (Code "Nil")
      ", 而第二条需要将" (Code "n") "实例化为" (Code "Cons x xs") "再加上对" (Code "ones") "的一次展开. 不会对" (Code "ones")
      "进行进一步的展开, 因为这将不会忠实地建模惰性求值.")
   (Hd "一项句法限制")
   (P "如果我们假定只有两种函数定义形式, 要么是" (Code "h") "函数, 要么是" (Code "g") "函数, 那么程序变换算法就更容易表达. "
      (Q "通用") "字母" (Code "f") "将代表这两种形式中的任意一种."
      (MB (Tab #:attr* '((columnspacing "2em")) "left"
               (list (M "h x_1...x_n -> R_{:h}") (Mtext "一条规则, 没有模式匹配"))
               (list $blank "")
               (list (: (M "g P_1 x_1...x_n -> ") (_ :R (: :g $1))) (Mtext "一个规则集合, 仅在"))
               (list $..h (Mtext "第一个参数上进行模式匹配"))
               (list (: (M "g P_m x_1...x_n -> ") (_ :R (: :g $m))) "")))
      "其中每个" (M "P_i = c_i y_1...y_{p_i}") "是一个只有一层构造子深的" (Em "简单模式")
      ". Augustsson描述了如何在不改变其语义的情况下将一个任意的程序转换为这种形式, "
      "即便是重叠的规则由从上到下的规则应用来解决 " (Cites 15) ".")
   (P "注意到" (Code "append") "具有" (Code "g") "形式. 使用无穷列表的程序需要一点重写以符合这两种形式 (其中" (Code "f") "和"
      (Code "ones") "是形式" (Code "h") "的函数):"
      (CodeB "f n  -> take n ones
ones -> Cons 1 ones

take Nil ys          ->  Nil
take (Cons x xs) ys  ->  u ys xs

u (Cons y ys) xs     ->  Cons y (take xs ys)"))
   (Hd "惰性上下文")
   (P "如之前所定义的那样, 它们只能具有以下形式. 为了用于变换, 我们为带有自由变量的项添加了一个子句."
      (Ol (Li (M "g_1(g_2...(g_n [h t_1...t_m] t_1^n...t_{m_n}^n)...)t_1^1...t_{m_1}^1") " " (par0 (&>= $n $0)) ", 或者")
          (Li (M "g_1(g_2...[g_n (c t_1...t_m) t_1^n...t_{m_n}^n]...)t_1^1...t_{m_1}^1") " " (par0 (&>= $n $1)) ", 或者")
          (Li (M "g_1(g_2...[g_n v t_1^n...t_{m_n}^n])...)t_1^1...t_{m_1}^1") " " (par0 (&>= $n $0)))))
   (Hd "解释")
   (P "一个调用" (M "h t_1...t_n") "可以立即被重写, 而一个调用" (M "g t_0t_1...t_n") "强迫对" (M "t_0")
      "求值, 以便在重写可以进行之前把其最外的构造子带" (Q "到表面") ". 因此, " (Q "注意点") "可以出现在一个" (Code "g")
      "调用的嵌套之中, 正如所有三种情形所见.")
   (P "对于程序变换, 情形1和2可以立即展开. 情形3不能, 但是可以定义一个以3为其右侧的新函数, 并实例化" (Code "v") "以允许"
      (M "g_n") "调用被重写.")
   (Hd "简短形式")
   (P "我们书写" (M "e[f t_0t_1...t_n]") "以表示所有三种上下文形式, 因此" (M "e[] = g_1(g_2...[]...)...)...)") ".")
   (SSec "17.4.1" "一个变换算法")
   (P "由以下策略, 在程序的一部分中产生而在另一部分中消费的中间数据结构可以被完全消除. 这种模式在" (SecRef "17.2.1") "的"
      (Q "双重append") "中见过, 其说明了将多遍算法的诸阶段组合起来. 换言之, 这种规约对于" (Em "符号函数复合") "是好的.")
   (P "这个过程是自动的, 并且保持惰性语义, 但是其第一个版本并不会在所有程序上终止. 在说明其如何 (以及为什么) 工作之后, 我们讨论保证终止性的方法.")
   (Hd "去森林化")
   (P "规则集合Pending和Out在" (FigRef "17.5") "中的使用就像在部分求值算法中那样. 我们现在论证该算法保持惰性语义, 基于以下假设:"
      (Ol (Li "全局的: 程序在任何输入上的输出的任何部分都可能被需求; 以及")
          (Li "局部的: 求值只进行到知道一个值的最外构造子为止."))
      "全局假设确保变换后的程序会覆盖所有可能的运行时情形. 程序被系统地处理, 生成新的规则以覆盖所有可能输入上的计算. 根据1, 对于所有可能匹配的"
      (Code "g") "规则, 实例化处于惰性上下文" (M "e[g v ...]") "中的变量" (Code "v") ". 如此得到的构造" (M "c t_1...t_n")
      "的成分可以被进一步处理, 因为" (M "t_1...t_n") "的值可能被需求.")
   ((Fig "17.5" "由折叠/展开进行的去森林化.")
    (MB (Lines
         (Mtext "主程序")
         (: (&:= $Out $empty-set) $\;)
         (: (&:= $Pending (cur0 $init)) $\;)
         (Sp $while (Txt $exist "一条未标记的规则" (&in (M "g' v x_1...x_m -> e[g v t_1...t_n]") $Pending)) $do)
         (Ind 1.5 (Txt "标记它;"))
         (Ind 1.5 (Sp $forall. (&in (M "g P v_1...v_n -> R") $Program) $do))
         (Ind 3 (Txt "将" (: (M "g' P x_1...x_m -> ") (TT (M "(e[g P t_1...t_n])"))) "添加到Out;"))
         $blank
         (Txt $T:script "的定义")
         (Eqs (list (TT :x) $= :x)
              (list (TT (M "c t_1...t_n")) $= (: (M "c ") (TT (M "t_1")) $..h (TT (M "t_n"))))
              (list $blank "" "")
              (list (TT (M "e[h t_1...t_n]")) $= ""))
         (Ind 1.5 (Sp $let (Txt "规则" (&in (M "L -> R") :Pgm) "满足" (&= (M "%L") (M "h t_1...t_n")))
                      $in. (TT (M "e[%R]"))))
         $blank
         (: (TT (M "e[g(c t_1'...t_m')t_1...t_n]")) $=)
         (Ind 1.5 (Sp $let (Txt "规则" (&in (M "L -> R") :Pgm) "满足" (&= (M "%L") (M "g(c t_1'...t_m')t_1...t_n")))
                      $in. (TT (M "e[%R]"))))
         $blank
         (: (TT (M "e[g v t_1...t_n]")) $=)
         (Ind 3 (Sp $let (&= (M "L_0->R_0") (app $make_new (M "e[g v t_1...t_n]"))) $in.))
         (Ind 3 (Sp $if. (&in (M "L_0->R_0") $Pending) $then. (M "L_0") $else.))
         (Ind 4.5 (Txt "将" (M "L_0->R_0") "添加到Pending;"))
         (Ind 4.5 (Sp $result (M "L_0")))
         $blank
         (Txt $Make_new "的定义")
         (Sp (&= (app $Make_new (M "e[g v t_1...t_n]")) (M "g' v x_1...x_m -> e[g v t_1...t_n]")) $where)
         (Ind 1.5 (Txt (M "g'") "是一个新的函数名, 只依赖于" (M "e[g v t_1...t_n]") ", 并且"))
         (Ind 1.5 (&= (setE (M "x_1") $..h (M "x_m"))
                      (: (app (Rm "FreeVariables") (M "e[g v t_1...t_n]")) $setminus (setE :v)))))))
   (P "{译注: 在图17.5的第四条等式中, 原文将" (M "%L") "等于的项写作" (M "e[g(c t_1'...t_m')t_1...t_n]")
      ", 多出了上下文" (Code "e[]") ", 应为笔误.}")
   (P "假设2推出展开和实例化" (Em "只") "可以在被惰性求值强迫时进行. 根据1, 一个不在另一个调用之中的调用可以被展开, "
      "即便是在一个构造子项之中. 对于一个最外的" (Code "g") "调用" (M "(g (h...)...)") ", 需要" (Code "h") "的值以便确定哪条"
      (Code "g") "规则可以应用. 因此, " (Code "h") "调用可以在变换时展开.")
   (P "总结一下, 当不可能展开最外的调用时, 该算法就按照能够继续的需要, 在第一个" (Code "g")
      "参数中进行实例化或者展开调用. 结果是一个带有调用格局" (M "e[g v t_1...t_n]") "的程序, 可能是嵌套的. 对于" (Code "v")
      "的适当实例化, 为每个格局作出新的函数定义, 并且程序被折叠以引用新的函数. 终止性要求这些格局的数目是有穷的" -- "这在实践中经常发生.")
   (SSec "17.4.2" "达成有穷性")
   (P "上面的算法常常显著地改进程序. 我们已经仔细注意保持该语言的惰性语义, 但是存在着问题: 其在某些源程序上无限地循环, "
      "并且可能会因为重复的计算而使得程序变慢. 我们简要讨论这些问题和一些解决它们的方法.")
   (Hd "由句法限制达成的有穷性")
   (P "Wadler的" (Q "去森林化") "算法类似于上面的算法, 并且已被证明在应用于" (Em "无树") "程序时既会终止, 也不会降低执行速度 "
      (Cites 274 86) ", 而无树程序由一些限制性的句法条件定义. 运行时间不退化还要求规则是" (Em "右线性")
      "的, 意即没有模式变量在一条规则的右侧被使用多于一次.")
   (P "Wadler的变换规则, 以及上面的算法, 在某些非无树的程序上也会成功, 并且会改进某些非线性的程序. "
      "一个最近被证明的结果 (尚未发表) 是, 只要应用于无树程序, 上面的算法就会终止并产生相同的结果.")
   (P "在文献中, 句法条件的放宽以两种方式进行. Wadler定义了" (Q "刻痕标记 (blazing)")
      ", 这是一种识别程序中处理非树状数据 (例如整数) 的部分的方式, 并且只要求未被标记的部分是无树的和线性的. Chin有一种"
      (Q "仅变量") "要求, 其比Wadler的条件要稍微宽松一些 " (Cites 45) ". 此外, Chin设计了一种类型系统以将" (Q "刻痕标记")
      "扩展到任意的程序, 从而程序中的每个项都被注解为无树的或者非无树的. 结果是任何程序都可以得到处理; "
      "但是这种注解方案相当保守, 使得许多上面的算法可以优化的项没有得到变换.")
   (Hd "由泛化达成的有穷性")
   (P (FigRef "17.5") "的算法" (Q "可能会出错") ", 即对于无穷多的" (Code "t") "将规则" (M "g' v x_1...x_m -> t")
      "添加到Pending或Out. 一般而言, 右侧具有形式"
      (MB (M "t = g_1(...(g_n[g v t_1...t_n]...)...)"))
      "因此问题在于无界深的调用嵌套. 说明该问题的一个具体例子是" (Q "展平") "程序 (" (Code "a") "是之前的" (Q "append") "):"
      (Prog '("g (Leaf x)" "->" "Cons x Nil")
            '("g (Branch t_1 t_2)" "->" "a (g t_1) (g t_2)")
            '("a Nil ys" "->" "ys")
            '("a (Cons x xs) ys" "->" "Cons x (a xs ys)"))
      "其返回一棵二叉树的所有叶子的列表. {译注: 原文最后一条规则的左侧漏掉了参数" (Code "ys") ", 下面的注解版本亦然.} "
      (FigRef "17.5") "的算法首先构造"
      (Rules (list $Pending "{g_0 x" "-> g x}")
             (list $Out "{g_0(Leaf x)" "-> Cons x Nil}")
             (list $Pending "{g_1 t_1 t_2" "-> a (g t_1) (g t_2),...}")
             (list $Out "{g_0(Branch t_1 t_2)" "-> g_1 t_1 t_2,...}")
             (list $Out "{g_1(Leaf x)t_2" "-> Cons x (g_0 t_2),...}")
             (list $Out "{g_1(Branch t_1 t_2)t_3" "-> g_2 t_1 t_2 t_3,...}")
             (list $Pending "{g_2 t_1 t_2 t_3" "-> a(a(g t_1)(g t_2)) (g t_3),...}"))
      "函数" (M "g_0") "具有一个参数, " (M "g_1") "具有两个, " (M "g_2") "具有三个, 等等, 因此变换不会终止.")
   (P "对此的一种自然的解决方案是" (Em "泛化") ", 即添加更少且更一般的新定义. 一种方式是扩展句法以包括"
      (Q (: (Mtext "项") $::= (Tt "gen(t)")))
      ". (" (Code "gen") "不是一个构造子, 并且在标准语义中应被忽略.) 在上面的例子中, " (M "t_1") "将不会被实例化为"
      (Code "Leaf x") "和" (M "Branch t_1 t_2") ".")
   (P "为了说明, 设我们将程序注解为"
      (Prog '("g (Leaf x)" "->" "Cons x Nil")
            '("g (Branch t_1 t_2)" "->" "a gen(g t_1) (g t_2)")
            '("a Nil ys" "->" "ys")
            '("a (Cons x xs) ys" "->" "Cons x (a xs ys)"))
      "带有泛化地应用" (FigRef "17.5") "的过程如下:"
      (Rules (list $Pending "{g_0 x" "-> g x}")
             (list $Out "{g_0(Leaf x)" "-> Cons x Nil}")
             (list $Pending "{g_1 t_1 t_2" "-> a gen(g t_1) (g t_2),...}")
             (list $Out "{g_0(Branch t_1 t_2)" "-> g_1 (g_0 t_1) t_2,...}")
             (list $Out "{g_1 Nil t_2" "-> g_0 t_2,...}")
             (list $Out "{g_1(Cons x xs) t_2" "-> Cons x (g_1 xs t_2),...}"))
      "因此, 变换后的程序是:"
      (Prog '("g_0 (Leaf x)" "->" "Cons x Nil")
            '("g_0 (Branch t_1 t_2)" "->" "g_1 (g_0 t_1) t_2")
            '("g_1 Nil t_2" "->" "g_0 t_2")
            '("g_1 (Cons x xs) t_2" "->" "Cons x (g_1 xs t_2)")))
   (Hd "如何进行泛化?")
   (P "对于这个问题还没有确定的回答. Turchin有一种精巧的在线方法, 其相当复杂, 部分是因为所变换的语言是Refal " (Cites 269) ".")
   (P "当前的研究涉及一种离线方法, 对程序进行预处理以找出在何处放置泛化注解. 想法是构造一个文法, "
      "其能够生成由上面的算法进行变换时可能会出现的所有格局. 该文法将是有穷的, 即便变换会无限地继续下去. "
      "一旦构造了该文法, 就可以对其进行分析以识别无穷性的来源, 看出在何处放置" (Code "gen(_)")
      "注解, 以及如何解释它们以使得变换只会创建有穷多的格局.")
   (Sec "17.5" "练习")
   ((Ex "17.1") "使用" (FigRef "17.4") "所描述的算法, 相对于" (Code "n = 5") "和未知的" (Code "x")
                "对幂程序进行部分求值. 初始的规则是" (M "power_{:5} x -> power 5 x") ", 而原始程序是"
                (CodeB "1. power 0 x   -> 1
2. power n+1 x -> x * power n x"))
   ((Ex "17.2") "使用同样的算法对以下程序进行部分求值. 这次相对于" (Code "xs = [a,b]") ", " (Code "zs = [c,d]")
                "以及未知的" (Code "ys") ". 初始的规则是" (M "aa_{:abcd} ys -> append (append [a,b] ys) [c,d]") ", 而原始程序是"
                (CodeB "1. append Nil ys         -> ys
2. append (Cons x xs) ys -> Cons x (append xs ys)"))
   ((Ex "17.3") "应用Burstall和Darlington的方法 (如" (SecRef "17.2.1") ") 来改进以下程序:"
                (CodeB "1. f xs -> rev (db xs) Nil

2. db Nil         -> Nil
3. db (Cons y ys) -> Cons (2*y) (db ys)

4. rev Nil ws         -> ws
5. rev (Cons v vs) ws -> rev vs (Cons v ws)"))
   ((Ex "17.4") "将" (FigRef "17.5") "所描述的去森林化算法应用于以下表达式: " (Code "flip (flip tree)") "和"
                (Code "(sum (map square (upto 1 n)))") ", 带有以下定义:"
                (CodeB "1. flip (Leaf a)     -> (Leaf a)
2. flip (Branch x y) -> Branch (flip x) (flip y)

3. upto m n -> if (m > n) then Nil else (Cons m (upto m+1 n))

4. sum Nil         -> 0
5. sum (Cons x xs) -> x + (sum xs)

6. square Nil         -> Nil
7. square (Cons x xs) -> Cons (x*x) (square xs)

8. map f Nil         -> Nil
9. map f (Cons x xs) -> Cons (f x) (map f xs)"))))
