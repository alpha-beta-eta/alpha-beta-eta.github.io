#lang racket
(provide jgs_p2)
(require "jgs_defs.rkt")
(define :NN $N:script)
(define :ZZ $Z:script)
(define :BB $B:script)
(define :ID (Mi "ID" #:attr* '((mathvariant "script"))))
(define $->t (Mover $-> (Mi "t")))
(define $dcolon (Mo "::"))
(define-infix*
  (&->t $->t)
  (&dcolon $dcolon)
  (&bar $\|))
(define sp (&split 1))
(define $And (Mtext "&nbsp;且&nbsp;"))
(define-syntax-rule (define-it* (id str) ...)
  (begin
    (define id (It str))
    ...))
(define-it*
  ($square "square") ($sum^ "sum") ($add "add") ($power "power") ($twice "twice") ($plus "plus")
  ($red "red") ($green "green") ($blue "blue") ($true^ "true") ($false^ "false")
  ($not^ "not") ($Inttag "Inttag") ($Booltag "Booltag")
  ($As "As") ($as^ "as") ($nil^ "nil") ($cons^ "cons") ($hd "hd") ($tl "tl")
  ($Se "Se") ($atom "atom") ($Basetype "Basetype")
  ($Nexp "Nexp") ($Int "Int") ($Add "Add") ($Mul "Mul"))
(define (F i) (_ $f (Mn (n2s i))))
(define $n-1 (&- $n $1))
(define $m+n (&+ $m $n))
(define $m-n (&- $m $n))
(define $a_1 (_ $a $1))
(define $a_2 (_ $a $2))
(define $b_1 (_ $b $1))
(define $b_2 (_ $b $2))
(define $b_n (_ $b $n))
(define $A* (^ $A (Mo "*")))
(define $emptylis (Mrow $lb0 $rb0))
(define $emptyset^ (Mrow $lc0 $rc0))
(define (As i) (_ $As i))
(define (J e t) (&: (: $tau $vdash e) t))
(define $k_1 (_ $k $1))
(define $k_i (_ $k $i))
(define $k_n (_ $k $n))
(define $t_i1 (_ $t (: $i $1)))
(define $t_iki (_ $t (: $i $k_i)))
(define $v_i1 (_ $v (: $i $1)))
(define $v_iki (_ $v (: $i $k_i)))
(define $t_ij (_ $t (: $i $j)))
(define $sumtype
  (&bar (sp (_ $C $1) (&c* (_ $t (: $1 $1)) $..h (_ $t (: $1 $k_1))))
        $..c
        (sp (_ $C $n) (&c* (_ $t (: $n $1)) $..h (_ $t (: $n $k_n))))))
(define border* '((border "1") (cellpadding "4") (cellspacing "0")))
(define (FunRow i a b)
  (define (Val x) (if x x $bottom))
  (Row (F i)
       (&= (app (F i) $red) (Val a))
       (&= (app (F i) $green) (Val b))))
;two-column case analysis
(define (curl . row*) (: $lc (apply Tab #:attr* '((columnspacing "1em")) "left left" row*)))
;the next set in the iterative construction of lists
(define (Step i)
  (&cup (cur0 $emptylis)
        (setI (&dcolon $a $as^) (&in $a $A) $And (&in $as^ (As i)))))
(define jgs_p2
  (list
   (PartH "I" "编程语言的基本概念")
   (Ch "2" "函数, 类型, 和表达式")
   (P "在本章中, 我们将" (Em "数学") "函数与能够在Pascal, Lisp, Scheme, ML或Miranda这样的编程语言中"
      "定义的函数联系起来. 我们也以一种独立于算法概念或编程概念的方式引入相关的数学思想.")
   (P "重要的是要理解, " (Em "程序") "和" (Em "函数") "是两个不同的领域. 一个是程序文本的句法世界, "
      "其中包含符号, 命令, 表达式, 等等. 它们可以按相当任意的方式来解释, 全凭编程语言设计者的一时兴致 (例如, "
      (Q (Code "+")) "可以表示加法, 集合的并, 制表符跳格, 或者字符串拼接). "
      "另一个则是数学函数, 集合等等构成的, 人们理解得相对清楚的世界.")
   (P "然而, 这两个世界之间存在着联系. 在一个方向上, 数学概念可以用来阐明程序的意义, "
      "指称语义就是这么做的 " (Cites 241 256) ". 在另一个方向上, 有些编程语言是为模拟数学概念而设计的. 例如, "
      (SecRef "3") "引入的迷你编程语言中有两个分别基于lambda记号和递归方程. "
      (SecRef "3") "还引入了一个简单的命令式语言, 它并不直接基于数学思想.")
   (Sec "2.1" "函数")
   (P "非形式地说, 一个数学函数是两个集合的元素之间的一个关系: "
      "这个关系将第一个集合的每个元素恰好与第二个集合的一个元素联系起来. 更形式地说, 回忆一下, 两个集合"
      $A "和" $B "的" (Em "笛卡尔积") (&c* $A $B) "是集合"
      (MB (&= (&c* $A $B) (setI (tu0 $a $b) (&in $a $A) $And (&in $b $B))) ".")
      "一个从" $A "到" $B "的" (Em "全函数") $f " (写作" (&: $f (&->t $A $B)) ") 形式上是" (&c* $A $B)
      "的一个子集, 具有以下性质:"
      (Ol (Li (: $forall (&in $a $A) $quad $forall (&in (&cm $b $b^) $B)) ": "
              (&in (tu0 $a $b) $f) "且" (&in (tu0 $a $b^) $f) "可推出" (&= $b $b^) ".")
          (Li (: $forall (&in $a $A) $quad $exists (&in $b $B)) "使得" (&in (tu0 $a $b) $f) ".")))
   (P "性质1是说" $f "是" (Em "单值的") ", 意即" $A "中的每个" $a "至多被映射到" $B "中的一个" $b
      ". 这个" $b "通常写作" (app $f $a) "或者就写" (ap $f $a) ". 性质2是说" $f "是" (Em "全的") ", 意即" $A
      "中的每个" $a "至少被映射到" $B "中的一个" $b ". 换言之, " (app $f $a) "对于" $A "中的每个" $a "都有定义.")
   (P "在计算机科学中, 我们经常遇到对于某些参数没有定义的函数. 一个从" $A "到" $B "的" (Em "部分函数") $f
      " (写作" (&: $f (&-> $A $B)) ") 是" (&c* $A $B) "的一个满足性质1, 但不一定满足性质2的子集" $f
      ". 一个自然的例子是将程序的输入映射到相应输出的函数. "
      "对于任何使程序陷入无限循环的输入, 这个函数都没有定义. 我们将使用记号"
      (MB (&= (app $f $a) $bottom))
      " (其中" $bottom "称为" (Em "bottom") ") 来表明" (app $f $a) "没有定义, 即" $f "不包含形如" (tu0 $a $b)
      "的序对. 有时" $bottom "会被当作一个特殊的值来对待. 因此, 可以将一个部分函数" (&: $f (&-> $A $B))
      "视为一个可能产生未定义值" $bottom "的全函数, 也就是说, "
      (&: $f (&->t $A (@ (&+ $B (setE $bottom))))) ".")
   (P "注意, 每个全函数也是部分函数, 而反过来则不成立.")
   (Hd "例子")
   (P "设集合" $X "和" $Y "分别有" $x "个和" $y "个元素. 容易看出, 从" $X "到" $Y "总共有" (^ $y $x)
      "个不同的全函数. 此外, 从" $X "到" $Y "必定有" (^ (@ (&+ $y $1)) $x) "个不同的部分函数 (要明白这一点, 可以将"
      (Q "未定义") "想成特殊的值" $bottom "). 例如, 如果" (&= $X (setE $red $green)) "而"
      (&= $Y (setE $red $blue)) ", 那么"
      (Ul (Li "从" $X "到" $Y "的全函数的集合是: " (setE (F 1) (F 2) (F 3) (F 4)) ";")
          (Li "从" $X "到" $Y "的部分函数的集合是: "
              (apply setE (map F (range 1 10))) ";"))
      "其中函数" (&cm (F 1) $..h (F 9)) "定义如下:")
   (CTable #:attr* border*
           (FunRow 1 $red $red)
           (FunRow 2 $red $blue)
           (FunRow 3 $blue $red)
           (FunRow 4 $blue $blue)
           (FunRow 5 $red #f)
           (FunRow 6 $blue #f)
           (FunRow 7 #f $red)
           (FunRow 8 #f $blue)
           (FunRow 9 #f #f))
   (Hd "函数的相等")
   (P "两个函数" (&: (&cm $f $g) (&-> $A $B)) "是" (Em "相等的") ", 写作" (&= $f $g) ", 如果"
      (MB (: $forall (&in $a $A) $. $quad (&= (app $f $a) (app $g $a))) ".")
      "注意, 对于部分函数" $f "和" $g "以及" (&in $a $A) ", 这意味着要么" (app $f $a) "和" (app $g $a)
      "都没有定义 (" $bottom "), 要么都有定义且相等.")
   (Hd "函数的复合")
   (P "两个函数" (&: $f (&-> $A $B)) "和" (&: $g (&-> $B $C)) "的" (Em "复合") "是满足对于任意" (&in $a $A) "都有"
      (&= (app (@ (&compose $g $f)) $a) (app $g (app $f $a))) "的函数"
      (&: (&compose $g $f) (&-> $A $C)) ".")
   (Hd "有限函数和更新")
   (P "当" (&in (&cm $a_1 $..h $a_n) $A) "且" (&in (&cm $b_1 $..h $b_n) $B) "时, 记号"
      (li0 (&\|-> $a_1 $b_1) $..h (&\|-> $a_n $b_n)) "表示满足以下条件的部分函数" (&: $g (&-> $A $B)) ":"
      (MB (&= (app $g $x)
              (curl (list $b_i (Txt "如果对于某个&nbsp;" $i "&nbsp;有&nbsp;" (&= $x $a_i)))
                    (list $bottom (Txt "如果对于所有&nbsp;" $i "&nbsp;有&nbsp;" (&!= $x $a_i))))))
      "当" (&: $f (&-> $A $B)) "是一个部分函数时, 记号"
      (: $f (li0 (&\|-> $a_1 $b_1) $..h (&\|-> $a_n $b_n))) "表示满足以下条件的部分函数" (&: $g (&-> $A $B)) ":"
      (MB (&= (app $g $x)
              (curl (list $b_i (Txt "如果对于某个&nbsp;" $i "&nbsp;有&nbsp;" (&= $x $a_i)))
                    (list (app $f $x) (Txt "如果对于所有&nbsp;" $i "&nbsp;有&nbsp;" (&!= $x $a_i))))))
      "它被称为以" (li0 (&\|-> $a_i $b_i)) (Em "更新") $f "的结果 (也称" (Em "覆盖") ").")
   (Hd "函数和算法")
   (P "Pascal, Lisp, Scheme或ML这样的编程语言中所用的术语" (Q "函数") "与数学概念并不相同. 第一个原因是, Pascal的"
      (Q "函数声明") "指定了一个" (Em "算法") ", 即一个计算所声明的函数的配方. 以下是一个计算" $n "的阶乘" (&fact $n)
      "的示例算法, 以Pascal编写:"
      (CodeB "function fac(n:integer):integer;
begin
    if n = 0 then fac := 1 else fac := n * fac(n - 1)
end")
      "另一方面, 一个数学函数" $f "只是一个有序对的集合. 例如, "
      (MB (&= (app $f $n) (Txt $pi "&nbsp;的十进制展开的第&nbsp;" $n "&nbsp;位数字")))
      "指定了自然数上的一个良定义的函数, 尽管它没有说" (Em "如何") "对于给定的自然数" $n "计算" (app $f $n) ".")
   (P "第二个区别在于, Pascal定义的" (Q "函数") "甚至不必是单值的. 例如, 考虑以下函数声明:"
      (CodeB "var global:integer;
function f(a:integer):integer;
begin
    global := global + 1;
    f := a + global
end")
      "反复执行调用" (Code "f(1)") "可能每次都返回不同的值, 因为每次调用都会改变变量" (Code "global") "的值.")
   (Sec "2.2" "编程语言中的类型")
   (P "就本书而言, 一个" (Em "类型") "可以被视为" (Em "一个值的集合")
      ". 由于从旧的值构建新的值有许多方式, 这个概念并不平凡, 接下来的几节将讨论其中的若干种. "
      "对于类型的更精细的处理涉及偏序和domain论, 就像在指称语义中那样; "
      "但是, 将类型视为值的集合对于本书的大部分内容而言已经足够了, 只在最后某些章中有短暂的例外.")
   (SSec "2.2.1" "积类型和函数类型")
   (P "如果" $f "是一个从" $A "到" $B "的部分函数, 我们就写" (&: $f (&-> $A $B)) ", 并说" $f "具有" (Em "类型")
      (&-> $A $B) ". 例如, " (&= (app $f $n) (&fact $n)) "具有类型" (&-> :NN :NN) ", 其中"
      (&= :NN (setE $0 $1 $2 $..h)) "是自然数集. 更一般地, 我们可以构成一些简单的" (Em "类型表达式")
      ". 每个类型表达式都表示一个值的集合, 由以下规则得到:"
      (Ol (Li "各种标准集合的名字是类型表达式, 包括"
              (Ul (Li (&= :NN (setE $0 $1 $2 $..h)) ", " (Em "自然数") "的集合;")
                  (Li (&= :ZZ (setE $..h (&- $2) (&- $1) $0 $1 $2 $..h)) ", " (Em "整数") "的集合;")
                  (Li (&= :BB (setE $true^ $false^)) ", " (Em "布尔值") "的集合, 也称为" (Em "真值") ";")
                  (Li :ID ", 所有" (Em "标识符") "的集合 (以字母开头的由字母或数字构成的有限字符串).")))
          (Li "如果" (&cm $A_1 $..h $A_n) "是类型 (集合), 那么" (&c* $A_1 $..c $A_n) "是"
              (&cm $A_1 (_ $A $2) $..h) "和" $A_n "的" (Em "笛卡尔积") ".")
          (Li "如果" $A "和" $B "是类型 (集合), 那么"
              (Ul (Li (&-> $A $B) "是从" $A "到" $B "的" (Em "部分函数") "的集合;")
                  (Li (&->t $A $B) "是从" $A "到" $B "的" (Em "全函数") "的集合."))))
      "一个函数" (&: $f (&-> $A $B)) "是" (Em "高阶的") ", 如果" $A "或" $B "是函数类型. 如果" $A "和" $B
      "都不是函数类型, 那么" $f "是" (Em "一阶的") ".")
   (Hd "函数定义及其类型的一些例子")
   (P "以下是函数定义及其适当类型的若干例子. 注意, 同一个定义可能与多个类型相容, 例如下面的" $square "可以被赋予类型"
      (&-> :ZZ :ZZ) ", " (&-> :NN :NN) ", 或者" (&->t :NN :NN) ".")
   (CTable #:attr* border*
           (Row (B "函数定义") (B "类型"))
           (Row (&= (app $square $x) (^ $x $2)) (&: $square (&->t :NN :NN)))
           (Row (&= (app $g $n)
                    (Txt "若&nbsp;" (&= $n $0) "&nbsp;则&nbsp;" $1 "&nbsp;否则&nbsp;" (: $n $* (app $g $n-1))))
                (&: $g (&->t :NN :NN)))
           (Row (&= (appl $h $m $n) $m+n) (&: $h (&->t (&c* :NN :NN) :NN)))
           (Row (&= (appl $k $m $n) (tu0 $m+n $m-n)) (&: $k (&->t (&c* :ZZ :ZZ) (&c* :ZZ :ZZ))))
           (Row (&= (appl $sum^ $f $x) (&+ (app $f $0) (app $f $1) $..c (app $f $x)))
                (&: $sum^ (&->t (&c* (@ (&->t :NN :NN)) :NN) :NN)))
           (Row (Span (&= (app $add $n) $p) ", 其中" (&= (app $p $x) (&+ $x $n)))
                (&: $add (&->t :NN (@ (&->t :NN :NN)))))
           (Row (Span (&= (app $power $n) $q) ", 其中" (&= (app $q $x) (^ $x $n)))
                (&: $power (&->t :NN (@ (&->t :NN :NN)))))
           (Row (&= (app (app $twice $f) $x) (app $f (app $f $x)))
                (&: $twice (&->t (@ (&-> :NN :NN)) (@ (&-> :NN :NN))))))
   (P "上面的列表包含:"
      (Ol (Li "一个递归定义的函数" $g " (注意" (app $g $n) "是" $n "的阶乘);")
          (Li "以结构化数据为参数和结果的函数" (&cm $h $k) ";")
          (Li "一个以函数为参数的函数" $sum^ ".")))
   (P "函数箭头向右结合, 所以" (&-> $A (@ (&-> $B $C))) "可以缩写为" (&-> $A $B $C) ". 如果"
      (&: $f (&-> $A $B $C)) ", 那么对于任意" (&in $a $A) "都有" (&: (app $f $a) (&-> $B $C)) ", 所以" $f
      "是一个产生函数的函数. 函数应用向左结合, 所以" (sp $f $a $b) "表示" (app (@ (app $f $a)) $b) ", 假定"
      (&: $f (&-> $A $B $C)) ", " (&in $a $A) ", " (&in $b $B) ".")
   (Hd "高阶函数")
   (P "一个" (Em "高阶") "函数是以函数为参数, 或者 (在被应用时) 返回函数作为结果的函数. 上面定义的函数"
      $sum^ ", " $add ", " $power "和" $twice "都是高阶的. 例如, " (app $add $1) "是给定任意参数" $x "时返回"
      (&+ $x $1) "的函数; 而" (app $power $2) "是" (Q "平方函数") ", 所以"
      (MB (Calc (list (app (app $add $1) $7) $8)
                (list (app (app $power $2) $7) (Mn "49"))))
      "高阶函数" $twice "以一个函数作为它的第一个参数, 并产生一个函数作为其结果. 例如, " (app $twice $square)
      "是将其参数升至四次幂的函数" $j ":"
      (MB (&= (app $twice $square) $j) $cm (Side "其中&nbsp;" (&= (app $j $x) (^ (@ (^ $x $2)) $2) (^ $x $4))) "."))
   (Hd "柯里化函数")
   (P "将上面的函数" $add "与熟悉的加法函数" (&= (appl $plus $x $y) (&+ $x $y)) "进行比较. 它们的关系如下:"
      (MB (Lines (: (&: $plus (&->t (@ (&c* :NN :NN)) :NN)) (Side "且") $quad
                    (&: $add (&->t :NN (@ (&->t :NN :NN)))))
                 (&= (sp $add $x $y) (appl $plus $x $y))))
      "区别在于" $plus "同时接受它的两个参数, 而" $add "可以应用于单个参数, 因而是一个产生函数的函数. 我们说" $add "是"
      $plus "的" (Em "柯里化") "版本. 术语" (Q "curry") "源自数理逻辑学家H.B. Curry的名字. "
      "这一想法也被归功于M. Sch&ouml;nfinkel (1924).")
   (Hd "积类型和函数类型的编程记号")
   (P "我们已经讨论了作为数学对象的函数, 以及用来描述它们的类型记号. 现在我们来看它们在两种编程语言中是如何实现的.")
   (Hd "Pascal")
   (P "Pascal是一种静态类型的命令式编程语言 " (Cites 127) ", 具有内建的积类型. 声明"
      (CodeB "var T: record
           a:A; b:B
       end")
      "将变量" (Code "T") "声明为由" (Code "a") "和" (Code "b") "构成的序对; 其类型是类型" (Code "A") "和" (Code "B")
      "的笛卡尔积. 在Pascal中, " (Code "T") "的分量由" (Em "选择子") "引用为" (Code "T.a") "和" (Code "T.b") ".")
   (P "Pascal也具有内建的函数类型和函数调用. 声明"
      (CodeB "function f(a1:A1, a2:A2,..., an:An) : B;
  ...
  a1 := f1(x+1,3);      (* call f1 *)
  ...
  f := ...              (* return value of f *)
end")
      "定义了一个函数" (&: $f (&-> (&c* $A_1 $..c $A_n) $B)) ". 参数" (Code "a1") ", " $..h ", " (Code "an")
      "可以具有任意可定义的类型, 包括函数, 所以上面见过的" $sum^ "可以直接在Pascal中编程. 然而, 结果类型" (Code "B")
      "受到Pascal的严格限制 (只能是指针类型或标量类型). 因此, 函数" $k " (其结果是一个序对) 以及函数" $add "和" $power
      " (它们的结果是函数) 不能直接在Pascal中表达, 但是" $sum^ "和" $twice "可以.")
   (Hd "ML")
   (P "Standard ML是一种静态类型的函数式编程语言 " (Cites 185) ". ML大量使用" (Em "模式匹配")
      "来操纵序对或列表这样的结构化值. 声明"
      (CodeB "fun f (x: int, y: int) = abs(x - y) &lt; 2")
      "声明了一个函数" (Code "f") ", 其(单个)参数是一个整数的序对, 其结果是一个布尔值. 函数" (Code "f") "的参数具有积类型"
      (Code "int * int") ", 对应于上面的" (&c* :ZZ :ZZ) ". 函数" (Code "f") "的结果类型是" (Code "bool")
      ", 对应于上面的" :BB ". 这个结果类型在程序中没有显式给出, 但是可以自动推断出来.")
   (P "ML允许求值为序对的表达式, 这在Pascal中是办不到的. 一个示例表达式是: " (Code "(x-1,x+1)") ".")
   (P "ML像对待任何其他种类的值一样对待函数, 并且对于函数的参数类型和结果类型没有限制. "
      "因此, 上面所有的示例函数都可以直接在ML中定义. 产生函数的函数" $add "在ML中由"
      (CodeB "fun add (x: int) (y: int) = x + y")
      "定义, 于是" (Code "add(1)") "表示" (Q "加一") "函数.")
   (Hd "Scheme")
   (P "Scheme是一种函数式语言 " (Cites 49) ", 与Lisp相关, 并且是动态类型的. "
      "因此, 一般而言, 一个表达式的类型直到运行时才能确定. Scheme中的原子值有数字" (Code "4.5") "和原子" (Code "'foo")
      ". 所谓的" (Em "S-表达式") "用来构建复合数据结构. 一个序对" (tu0 $a $b) "可以表示为S-表达式"
      (Code "'(" (I "a") " . " (I "b") ")") ", 或者也可以表示为" (Code "'(" (I "a") " " (I "b") ")") ".")
   (P "Scheme具有函数定义, 但是没有模式匹配. 将函数 (或运算符) " (Code "f") "应用于参数" (Code "a") "以前缀形式写作"
      (Code "(f a)") ". 因此, 上面展示的函数" (Code "f") "在Scheme中由"
      (CodeB "(define (f x y) (&lt; (abs (- x y)) 2))")
      "定义.")
   (SSec "2.2.2" "类型推断")
   (P "当" $x "是一个变量而" $t "是一个类型时, 我们写" (&: $x $t) "来表明" $x "的值属于类型" $t ".")
   (P "我们说一个表达式是" (Em "良类型的") ", 如果这个表达式中的所有运算符和函数都被应用于合适类型的参数. 当" $e
      "是一个表达式时, 我们写" (&: $e $t) "来表明" $e "是良类型的, " (Em "并且") $e "的值具有类型" $t ". 例如, "
      (&: (&+ $3 $5) :NN) ".")
   (P "现在假设" $e "是一个包含变量" $x "的出现的表达式, 比如说" (&+ $x $x) ". 那么, " $e "的类型只能在关于" $x
      "的类型的某些" (Em "假设") "之下确定. 这样的假设由一个" (Em "类型环境")
      (&= $tau (li0 (&\|-> $x $t) $..h)) "来表示, 它将" $x "映射到其类型, 所以" (&= (ap $tau $x) $t) ".")
   (P "断言" (Q "每当" (&: $x :NN) ", 就有" (&: (&+ $x $x) :NN)) "写作:"
      (MB (&: (: (li0 (&\|-> $x :NN)) $vdash (&+ $x $x)) :NN) ".")
      "更一般地, 记号" (J $e $t) "被称为一个" (Em "判断") ", 其意思是" (Q "在类型环境" $tau "中, 表达式" $e
                                                                      "是良类型的, 并且具有类型" $t) ".")
   (P "类型推断往往基于一集" (Em "类型推断规则") ", 语言中的每种表达式形式各有一条. "
      "对于作为变量出现的表达式, 我们有断言:"
      (MB (&: (: $tau (li0 (&\|-> $x $t)) $vdash $x) $t))
      "因为一个变量出现的类型是由类型环境确定的. (回忆一下, " (: $tau (li0 (&\|-> $x $t))) "是与" $tau
      "相同的函数, 除了它将" $x "映射到" $t ".)")
   (P "现在考虑表达式" (sp $not^ $e) ", 其值是其子表达式" $e "的值的否定. 如果子表达式" $e "是良类型的并且具有类型" :BB
      ", 那么整个表达式是良类型的并且具有类型" :BB ". 这由以下推断规则来表达, 其中横线上方的部分称为" (Em "前提") ":"
      (MB (Rule #f (J $e :BB) (J (sp $not^ $e) :BB)))
      "现在考虑表达式" (&+ $e_1 $e_2) ", 它是两个子表达式" $e_1 "和" $e_2
      "的和. 如果每个子表达式都是良类型的并且具有类型" :ZZ ", 那么整个表达式是良类型的并且具有类型" :ZZ
      ". 这由一条具有两个前提的推断规则来表达:"
      (MB (Rule #f (J $e_1 :ZZ) (J $e_2 :ZZ) (J (&+ $e_1 $e_2) :ZZ)))
      "现在考虑构建序对的表达式" (tu0 $e_1 $e_2) ". 如果" $e_1 "具有类型" $t_1 "而" $e_2 "具有类型" $t_2
      ", 并且两者都是良类型的, 那么序对" (tu0 $e_1 $e_2) "是良类型的并且具有类型" (&c* $t_1 $t_2) ":"
      (MB (Rule #f (J $e_1 $t_1) (J $e_2 $t_2) (J (tu0 $e_1 $e_2) (&c* $t_1 $t_2))))
      "当" $f "是一个类型为" (&-> $t $t^) "的函数, " $e "是一个类型为" $t
      "的(参数)表达式, 并且两者都是良类型的, 那么应用" (app $f $e) "是良类型的并且具有类型" $t^ ":"
      (MB (Rule #f (J $f (&-> $t $t^)) (J $e $t) (J (app $f $e) $t^)))
      "使用类型推断规则, 一个复杂表达式的类型可以从类型环境" $tau "中所持有的(关于变量类型的)假设推断出来.")
   (P "例如, 当" (&= $tau (li0 (&\|-> $m :ZZ) (&\|-> $n :ZZ))) "时, 推断"
      (MB (Rule #f
                (Rule #f (J $m :ZZ) (J $n :ZZ) (J $m+n :ZZ))
                (Rule #f (J $m :ZZ) (J $n :ZZ) (J $m-n :ZZ))
                (J (tu0 $m+n $m-n) (&c* :ZZ :ZZ))))
      "表明" (tu0 $m+n $m-n) "具有类型" (&c* :ZZ :ZZ) ". 推断树中的结点是通过将推断规则中的类型" $t ", " $t_1
      "和" $t_2 "实例化为" :ZZ "而得到的.")
   (P "再举一个例子, 当" (&= $tau (li0 (&\|-> $f (&-> :NN :NN)) (&\|-> $x :NN))) "时, 以下推断"
      (MB (Rule #f
                (J $f (&-> :NN :NN))
                (Rule #f (J $f (&-> :NN :NN)) (J $x :NN) (J (app $f $x) :NN))
                (J (app $f (app $f $x)) :NN)))
      "表明" (app $f (app $f $x)) "具有类型" :NN ". 因此, 如果上面的函数" $twice "的参数具有类型" (&-> :NN :NN) "和"
      :NN ", 那么它的结果具有类型" :NN ".")
   (SSec "2.2.3" "和类型")
   (P "两个或多个集合的和是带标签的值的集合. 一个" (Em "带标签的值") "写成将一个" (Em "标签")
      "应用于一个值. 例如, 如果" $Inttag "和" $Booltag "是标签, 那么" (app $Inttag (Mn "17")) "和"
      (app $Booltag $false^) "是属于和类型"
      (MB (&bar (sp $Inttag :ZZ) (sp $Booltag :BB)))
      "的值. 标签也称为" (Em "构造子") ".")
   (P "一般的和类型具有以下形式, 其中" $C_i "是标签 (或者说构造子):"
      (MB $sumtype)
      "其中" (&>= $n $1) ", 所有的" (&>= $k_i $0) ", 并且所有的构造子" $C_i "必须各不相同. 属于这个类型的一个值是形如"
      (appl $C_i $v_i1 $..h $v_iki) "的一个" (Em "构造") ", 其中"
      (&: $v_i1 $t_i1) ", " $..h ", " (&: $v_iki $t_iki) ". 上面的和类型表示以下的值的集合:"
      (MB (Union (&= $i $1) $n
                 (setI (appl $C_i (_ $v $1) $..h (_ $v $k_i))
                       (&: (_ $v $j) $t_ij)
                       (Side "对于&nbsp;" (&= $j (&cm $1 $..h $k_i))))) ".")
      "注意, 属于像" (&c* :NN (@ (&c* :BB :BB))) "这样的积类型的所有值都必须具有相同的结构, 即"
      (tu0 $n (tu0 $b_1 $b_2)) ", 而一个和类型的值可以具有不同的结构. 然而, 具有相同构造子的所有值都必须具有相同的结构.")
   (Hd "和类型的编程记号")
   (P "在Pascal中, 和类型可以由" (Em "变体记录") "来表达, 使用一个枚举类型来存放标签 (例如上面的" $Inttag "和"
      $Booltag "). 第一个例子可以写成:"
      (CodeB "type tag = (Inttag, Booltag);
     sum = record
             case t : tag of
                 Inttag  : ( N : integer);
                 Booltag : ( B : boolean)
             end")
      "在ML中, 记号更接近于上面所展示的:"
      (CodeB "datatype sum = Inttag of int | Booltag of bool

fun f1 (Inttag (n))  =  Inttag(1 - n)
|   f1 (Booltag (b)) =  Booltag(not b)")
      "由于编程语言Scheme是动态类型的, 它没有定义和类型的记号. 然而, 在" (SecRef "2.3.4")
      "中我们会展示和类型在Scheme中的一种编码.")
   (Sec "2.3" "递归数据类型")
   (P "我们定义类型的最后一种方式是通过递归类型方程. 以这种方式定义的值的集合被称为一个" (Em "数据类型")
      ". 一个方程将类型" $T "定义为一个和类型"
      (MB (&= $T $sumtype))
      "其中类型表达式" $t_ij "可以包含" $T "以及其他类型的名字. 和之前一样, 所有的构造子必须各不相同.")
   (P "由于数据类型本质上是一个和类型, 它的值不必都具有相同的形式. 由于它可以是递归的, 它的值可以任意大.")
   (P "熟悉的数据类型的例子包括搜索树, 博弈树, 以及编程语言中的表达式. "
      "我们从一种简单且广泛使用的特殊情形开始: 列表的类型, 即由来自给定基类型的元素构成的有限序列.")
   (SSec "2.3.1" "列表类型")
   (P "描述编程语言时, 人们经常需要长度并非静态确定的值的序列. 典型的例子有程序的输入文件和输出文件, 以及程序文本. "
      "对于这样的应用, " (Em "列表类型") "是有用的.")
   (P "令" $A "是一个类型 (集合). 那么, " $A "的元素的" (Em "有限列表") "的集合是由下式定义的数据类型" $As ":")
   (MBN "2.1" (&= $As (&bar $nil^ (sp $cons^ (&c* $A $As)))))
   (P "其中" $nil^ "和" $cons^ "是构造子. 这个定义是说, " $As "的一个元素要么是" $nil^ ", 要么具有形式"
      (appl $cons^ $a $as^) ", 其中" $a "具有类型" $A "而" $as^ "具有类型" $As
      ". 也就是说, 一个有限列表要么是空列表" $nil^ ", 要么是非空的, 并且具有一个类型为" $A "的第一个元素 (头部) " $a
      ", 以及一个尾部" $as^ ", 而它又必须是一个由" $A "的元素构成的列表.")
   (P $A "的元素的有限列表的类型常被称为" $A* ". 例如, 包含7, 9和13的列表写作"
      (appl $cons^ $7 (appl $cons^ $9 (appl $cons^ (Mn "13") $nil^))) ", 具有类型" (^ :ZZ (Mo "*"))
      ". {译注: 原文此处写作" (Q "the list containing 9 and 13") ", 漏掉了7.} 通常使用更方便的记号"
      (li0 $7 $9 (Mn "13")) ":"
      (Ol (Li "依次包含" (&cm $a_1 $a_2 $..h $a_n) "的列表写作"
              (MB (li0 $a_1 $a_2 $..h $a_n))
              "而不是" (appl $cons^ $a_1 (appl $cons^ $a_2 $..h (: (appl $cons^ $a_n $nil^) $..h)))
              ", 对于" (&>= $n $0) ", 其中所有的" (&: $a_i $A) ".")
          (Li "空列表写作" $emptylis "而不是" $nil^ ".")
          (Li "构造子" (Q $cons^) "可以写成中缀形式" (Q $dcolon) ", 使得"
              (MB (&= (&dcolon $a (li0 $a_1 $a_2 $..h $a_n)) (li0 $a $a_1 $a_2 $..h $a_n)) ".")
              "{译注: 原文的等号左边多了一个右括号.}")
          (Li "中缀构造子" (Q $dcolon) "向右结合, 所以"
              (MB (&= (&dcolon $a_1 (@ (&dcolon $a_2 (@ (: (&dcolon $..c (@ (&dcolon $a_n $nil^))) $..c)))))
                      (&dcolon $a_1 $a_2 $..c $a_n $nil^)) "."))
          (Li "运算符" (&: $hd (&-> $A* $A)) "和" (&: $tl (&-> $A* $A*)) "由下式定义:"
              (MB (Calc (list (app $hd (li0 $a_1 $a_2 $..h $a_n)) $a_1 (Txt "条件是&nbsp;" (&!= $n $0)))
                        (list (app $tl (li0 $a_1 $a_2 $..h $a_n)) (li0 $a_2 $..h $a_n)
                              (Txt "条件是&nbsp;" (&!= $n $0))))))))
   (Hd "列表类型的编程记号")
   (P "由于Pascal没有用于操纵列表的内建声明或操作, 列表必须使用指针来编码, 这需要非常小心.")
   (P "ML使用的基本上就是上面的中缀记号" (Code "::") "和方括号列表记号" (Code "[7,9,13]") ". 类型" $A* "写作"
      (Code "A list") ", 其中ML类型" (Code "A") "表示集合" $A
      ". 模式匹配的使用使得程序简单而紧凑. 例如, 一个列表的长度由以下程序计算:"
      (CodeB "fun length nil       = 0
  | length (_ :: xs) = 1 + length xs")
      "Scheme使用S-表达式来表示列表, 将空列表" $nil^ "写成" (Code "()") ", 将上面的示例列表写成" (Code "'(7 9 13)")
      ". 函数" $hd "和" $tl "在Scheme中称为" (Code "car") "和" (Code "cdr") ".")
   (P "事实上, Scheme的S-表达式大致对应于递归数据类型:")
   (MBN "2.2" (&= $Se (&bar (Mrow $lp0 $rp0) (sp $cons^ (&c* $Se $Se)) (sp $atom $Basetype))))
   (P "只是" $Basetype "值上的构造子" $atom "被省略了. 将一个构造子" (Code "C") "应用于一个值" (Code "a") "写成函数应用"
      (Code "(C a)") ", 所以上面所展示的列表实际上是" (Code "(cons 7 (cons 9 (cons 13 nil)))") "的缩写.")
   (SSec "2.3.2" "递归数据类型定义的意义")
   (P "对于类型方程 (例如定义列表类型的方程" (EqRef "2.1") ") 的意义 (或者说语义) 达成一致是重要的. "
      "如果我们将类型视为值的集合, 那么自然会将" $\| "解释为集合的并" $cup ", 将" $nil^ "解释为单元素集合" (setE $nil^)
      ". 于是, 这个方程断言两个集合相等:")
   (MBN "2.3" (&= $As (&cup (setE $nil^)
                            (setI (appl $cons^ $a $as^) (&in $a $A) $And (&in $as^ $As)))))
   (P "我们定义, 由类型方程" (EqRef "2.1") "所指定的集合" $As "是作为方程" (EqRef "2.3") "的解的最小集合.")
   (P "方程" (EqRef "2.3") "的最小集合解可以迭代地构造出来, 从空集" (&= (As $0) $emptyset^) "开始. 例如, 如果" $A
      "表示集合" (setE $1 $2) ", 那么"
      (MB (Calc (list (As $0) $emptyset^)
                (list (As $1) (Step $0))
                (list #f (setE $emptylis))
                (list (As $2) (Step $1))
                (list #f (setE $emptylis (li0 $1) (li0 $2)))
                (list (As $3) (Step $2))
                (list #f (setE $emptylis (li0 $1) (li0 $2) (li0 $1 $1) (li0 $1 $2) (li0 $2 $1) (li0 $2 $2)))
                (list (As $4) $..h)))
      "注意, " (As $1) "包含所有长度小于1的列表, " (As $2) "包含所有长度小于2的列表, 等等. 所有有限列表的集合" $As
      "显然是所有这些集合的并: " (&= $As (&cup (As $0) (As $1) (As $2) $..h)) ".")
   (SSec "2.3.3" "句法树")
   (P "递归数据类型常被用来表示程序片段, 例如算术表达式. 例如, 由整数常量以及运算符" $Add "和" $Mul
      " (代表加法和乘法) 构建的算术表达式的集合可以由数据类型" $Nexp "来表示:"
      (MB (&= $Nexp (&bar (sp $Int :NN) (sp $Add (&c* $Nexp $Nexp)) (sp $Mul (&c* $Nexp $Nexp)))) ".")
      "例如, 算术表达式" (Code "5+(6*7)") "可以由" $Nexp "值"
      (appl $Add (app $Int $5) (appl $Mul (app $Int $6) (app $Int $7)))
      "来表示. 将这个值画成一棵树可以使其结构更加明显:")
   (diagram 300 250
            (:math 140 20 $Add)
            (:seg 134 32 80 86) (:seg 146 32 200 86)
            (:math 74 98 $Int) (:math 206 98 $Mul)
            (:seg 74 110 74 138) (:math 74 150 $5)
            (:seg 200 110 162 150) (:seg 212 110 250 150)
            (:math 156 162 $Int) (:math 256 162 $Int)
            (:seg 156 174 156 202) (:seg 256 174 256 202)
            (:math 156 214 $6) (:math 256 214 $7))
   (P "这被称为表达式" (Code "5+(6*7)") "的一棵" (Em "抽象句法树") " (或者就称为" (Em "句法树")
      "). 此外, 用来表示程序片段的递归数据类型常被称为一个" (Em "抽象句法") ".")
   (P "递归数据类型定义类似于上下文无关文法的产生式规则. 然而, 一个文法描述的是符号的线性串的集合, "
      "而一个递归数据类型定义描述的是树的集合, 其中每棵子树都由一个构造子标记.")
   (Hd "句法树的编程记号")
   (P "Pascal没有刚才所给出的那种意义上的递归声明, 所以所有的结构操纵都必须借助于指针来完成.")
   (P "ML有一个与上面非常相似的数据类型概念. 算术表达式的类型可以如下定义, 连同一个对表达式求值的函数:"
      (CodeB "datatype nexp =
    Int of int          (* Constant       *)
  | Add of nexp * nexp  (* Addition       *)
  | Mul of nexp * nexp  (* Multiplication *)

fun neval (Int n)       = n
  | neval (Add(e1, e2)) = (neval e1) + (neval e2)
  | neval (Mul(e1, e2)) = (neval e1) * (neval e2)")
      "上面的" $Nexp "元素在ML中写成" (Code "nexp") "数据类型的一个元素, 就是"
      (Code "Add(Int 5, Mul(Int 6, Int 7))") ".")
   (SSec "2.3.4" "在Scheme中编码递归数据类型")
   (P "在Scheme中, 人们不能声明递归数据类型. 然而, 有一种标准的方式使用Scheme的(动态类型的)列表来编码它们.")
   (P "一个带标签的值" (appl $C (_ $v $1) $..h (_ $v $n)) "表示为Scheme列表"
      (sp (: (Tt "(") :C) (_^ $v $1 $prime) $..h (: (_^ $v $n $prime) (Tt ")")))
      ". 这个列表的第一个元素是表示构造子的Scheme原子" (Code "C") ", 剩下的元素" (_^ $v $i $prime)
      "是构造子的参数" (_ $v $i) "的表示.")
   (P "例如, " (app $Inttag (Mn "17")) "表示为" (Code "(Inttag 17)") ". 此外, 上面所展示的" $Nexp "值在Scheme中编码为"
      (CodeB "(Add (Int 5) (Mul (Int 6) (Int 7)))")
      "对带标签的值" $v "的模式匹配被编码为对其标签的一系列测试. 由于标签是编码中的第一个元素, 它可以由"
      (Code "(car " (I "v") ")") "提取出来. 第一个和第二个构造子参数可以由" (Code "(car (cdr " (I "v") "))") "和"
      (Code "(car (cdr (cdr " (I "v") ")))") "提取出来, 它们可以缩写为" (Code "(cadr " (I "v") ")") "和"
      (Code "(caddr " (I "v") ")") ".")
   (P "使用这种编码, 上面以ML展示的函数" (Code "neval") "可以在Scheme中如下编写:"
      (CodeB "(define (neval v)
  (if (equal? (car v) 'Int)
      (cadr v)
      (if (equal? (car v) 'Add)
          (+ (neval (cadr v)) (neval (caddr v)))
          (if (equal? (car v) 'Mul)
              (* (neval (cadr v)) (neval (caddr v)))
              (error)
))))")
      "在实践中, 数字上的标签通常会被省去, 写" (Code "5") "而不是" (Code "(Int 5)")
      ". 于是, 模式匹配利用了这样的事实, 即Scheme中有一个谓词" (Code "number?")
      ", 它将数字与所有其他的值区分开来. 类似地, 源程序变量" (Code "x") "通常就表示为Scheme原子" (Code "x")
      ", 而不是, 比如说, " (Code "(Var x)") ". 于是, 模式匹配利用了Scheme谓词" (Code "atom?") ".")
   (P "我们在后面的章里会频繁使用递归数据类型和模式匹配的这种编码. "
      "然而, 由于模式匹配改善了程序的可读性并缩短了程序的长度, 我们将允许自己在伪Scheme程序中自由地使用它, "
      "尽管这会引入某种歧义. 我们的意图是, 一位有经验的程序员能够像上面那样, 通过以一系列测试来替换模式匹配, "
      "将伪Scheme程序转换为真正的Scheme程序.")
   (Sec "2.4" "总结")
   (P "在本章中, 我们引入了以下供后续使用的概念和术语:"
      (Ul (Li "算法和程序, 以及它们与函数的区别;")
          (Li "两个集合的笛卡尔积" (&c* $A $B) ";")
          (Li "从集合" $A "到集合" $B "的全函数的集合" (&->t $A $B) ";")
          (Li "从集合" $A "到集合" $B "的部分函数的集合" (&-> $A $B) ";")
          (Li "有限函数和更新的记号 (" (: $f (li0 (&\|-> $x $v))) ");")
          (Li "作为可能的数据值的集合的类型;")
          (Li "带有构造子的和数据类型;")
          (Li "带有构造子的递归定义的数据类型;")
          (Li "作为递归定义的数据类型的特殊情形的抽象句法;")
          (Li "递归数据类型在Scheme中的一种编码.")))
   (Sec "2.5" "练习")
   ((Ex "2.1")
    "讨论数学函数" (&: $f (&-> $A $B)) "与以下编程概念之间的关系:"
    (Ol (Li "Pascal中的数组;")
        (Li "数据库中的关系;")
        (Li "Pascal中的函数.")))
   ((Ex "2.2")
    "给出一个例子来说明类型" (&-> $A (@ (&-> $B $C))) "和类型" (&-> (@ (&-> $A $B)) $C) "之间的区别.")
   ((Ex "2.3")
    "类型" (&-> $A (@ (&-> $B $C))) "和" (&-> (&c* $A $B) $C)
    "相似但不相同. 对于这种相似性给出一个直觉性的解释. 你能定义一个ML函数" (Code "uncurry") ", 使得每当" (Code "f")
    "是一个类型为" (@ (&-> $A (@ (&-> $B $C)))) "的函数时, " (Code "uncurry f") "是相应的类型为"
    (&-> (&c* $A $B) $C) "的函数吗?")
   ((Ex "2.4")
    "使用类型推断规则来表明, 当参数" $m "和" $n "都具有类型" :ZZ "时, 表达式" (appl $k $m $n) "具有类型" (&c* :ZZ :ZZ)
    ". {译注: 原文在" (Q "arguments m and n") "之后多了一个" $k ".}")
   ((Ex "2.5")
    "定义一个叶子为整数的二叉树的递归数据类型" (Code "Bintree") ". 定义一个类型为" (&-> (Tt "Bintree") :ZZ) "的函数"
    (Code "add") ", 使得" (Code "add(tree)") "计算" (Code "tree") "中所有叶子的和.")
   ((Ex "2.6")
    "哪个集合具有最多的成员:"
    (MB (Calc (list (Rm "Fun") (setI $f (Txt $f "&nbsp;是一个部分函数:&nbsp;" (&-> :NN :NN))))
              (list (Rm "Prog") (setI $p (Txt $p "&nbsp;是一个定义了函数&nbsp;" (&-> :NN :NN) "&nbsp;的Pascal程序"))))))
   ))
