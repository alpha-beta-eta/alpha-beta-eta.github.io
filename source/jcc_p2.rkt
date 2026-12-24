#lang racket
(provide jcc_p2)
(require "jcc_defs.rkt")
;local notation
(define $Vars (Tt "Vars"))
(define $Expressions (Tt "Expressions"))
(define $Commands (Tt "Commands"))
(define $Programs (Tt "Programs"))
(define $bar (Mo "|"))
(define :M-programs (Progs :M))
(define :L-programs (Progs :L))
(define :S-programs (Progs :S))
(define :T-programs (Progs :T))
(define :L-data (Data :L))
(define :M-data (Data :M))
(define :S-data (Data :S))
(define :T-data (Data :T))
(define :L-data_⊥ (Datab :L))
(define :d_0 (_ :d $0))
(define :d_1 (_ :d $1))
(define :d_2 (_ :d $2))
(define :d_n (_ :d $n))
(define :d_n-1 (_ :d (&- $n $1)))
(define :e_1 (_ :e $1))
(define :e_2 (_ :e $2))
(define :e_m (_ :e $m))
(define :p_s (_ :p :s))
(define dots (Mo "&ctdot;"))
(define $sigma_0^p (_^ $sigma $0 :p))
(define $sigma1 (Msup $sigma $prime))
(define $sigma2 (Msup $sigma (Mo "&Prime;")))
(define (Eval e) (: (app* $EE e) $sigma))
(define (app* f e) (: f (&db0 e)))
(define Store^p (^ (Rm "Store") :p))
(define $l:len $l)
(define ($nil^ x) (^ :nil x))
(define $WHILE^1op (^ (Rm "WHILE") (: $1 (It "op"))))
(define $PP:prop (Mi "&Pscr;"))
(define $NN:num (Mi "&Nscr;"))
;(d0.(d1.(...(dn-1.(dn.nil))...)))
(define nested-list
  (Pair :d_0 (Pair :d_1 (Pair dots (Pair :d_n-1 (Pair :d_n :nil))))))
(define nested-list-reversed
  (Pair :d_n (Pair :d_n-1 (Pair dots (Pair :d_1 (Pair :d_0 :nil))))))
;C |- s -> s'
(define (Exec C s t) (: C $vdash (&-> s t)))
(define (Upd . x*) (bra0 (apply &cm x*)))
;typewriter program text with underlining, juxtaposed with small spaces
(define (Seq . x*) (apply split4 (map (lambda (x) (if (string? x) (Tt x) x)) x*)))
(define (U s) (Uline (if (string? s) (Tt s) s)))
(define (Side-by-side . x*)
  (CTable #:attr* '((cellpadding "8")) (apply Row x*)))
(define (Grammar . row*)
  (apply Tab #:attr* '((columnspacing "0.8em 0.8em 0.8em 2em")) "left center left center left left" row*))
(define (Alts . x*) (map (lambda (x) (list $ $ $ $bar x $)) x*))
(define (Eqs . row*)
  (apply Tab "left center left"
         (map (lambda (r) (list (car r) $= (cadr r))) row*)))
;binary trees: a tree is a leaf (string) or a list of (dx left right); every level is 34 lower
(define (tree-edges t x y)
  (if (string? t)
      (list (:math x (+ y 10) #:w 20 #:h 20 (Tt t)))
      (let ((xl (- x (car t))) (xr (+ x (car t))) (yb (+ y 34)))
        (append (list (:seg x y (+ xl 2) (- yb 2) #:arrow? #t)
                      (:seg x y (- xr 2) (- yb 2) #:arrow? #t))
                (tree-edges (cadr t) xl yb)
                (tree-edges (caddr t) xr yb)))))
;a commuting square: corners tl tr bl br, labels top bottom left right
(define (Square tl tr bl br top bottom left right)
  (diagram 300 140
           (:math 70 24 #:w 90 tl) (:math 230 24 #:w 90 tr)
           (:math 70 118 #:w 90 bl) (:math 230 118 #:w 90 br)
           (:seg 112 24 186 24 #:arrow? #t) (:seg 112 118 186 118 #:arrow? #t)
           (:seg 70 38 70 102 #:arrow? #t) (:seg 230 38 230 102 #:arrow? #t)
           (:math 150 10 #:w 80 top) (:math 150 104 #:w 80 bottom)
           (:math 54 71 #:w 24 left) (:math 246 71 #:w 24 right)))
(define ch2-a
  (list
   (Ch "2" "WHILE语言")
   (P "引论一章中的概念, 例如" (Q "有效可计算的") ", 是不精确的, 因为它们依赖于对" (Q "有效过程")
      "这个概念的直觉性理解. 现在我们呈现一个计算模型, 或者说编程语言, 称为WHILE, 它在全书中都会用到. "
      "在后续各章里, 我们将" (Q "有效过程") "与" (Q "WHILE程序") "等同起来, "
      "从而精确地定义前一章的那些直觉性概念.")
   (P "看起来, 我们是为了避免直觉性论证的含糊而走向了相反的极端, 选择了" (Em "一个") "过于简单, "
      "以至于无法真实地刻画现实计算的计算模型. 后面的章节将论证情况并非如此, "
      "方法是证明WHILE与各种其他计算模型的等价性.")
   (P "WHILE语言恰到好处地混合了表达力和简单性. " (Em "表达力") "是重要的, "
      "因为我们将呈现许多把" (Em "程序当作数据对象") "来处理的算法, 其中一些相当复杂. "
      "WHILE的数据结构特别适合于此, 并且远比绝大多数计算理论教材所用的自然数方便. "
      (Em "简单性") "是必不可少的, 因为我们将证明许多关于程序及其行为的定理. "
      "这就排除了使用更大, 更强的语言的可能, 因为关于它们的证明必然会过于复杂而难以理解.")
   (P (SecRef "2.1") "描述WHILE的句法, 并非形式地描述程序的语义. " (SecRef "2.2") "精确地描述语义. "
      (SecRef "2.3") "表明相等性测试可以不失一般性地限制于原子值, 每次这样的测试花费常量时间. "
      "这一点之后在讨论时间有界的计算时会用到.")
   (Sec "2.1" "WHILE数据和程序的句法")
   (P (SecRef "2.1.1") "到" (SecRef "2.1.2") "描述WHILE的数据结构和程序的句法. " (SecRef "2.1.3")
      "借助一个详尽的例子非形式地解释WHILE程序的语义. " (SecRef "2.1.4") "关心的是WHILE中的条件语句和真值, "
      (SecRef "2.1.5") "和" (SecRef "2.1.6") "展示如何在WHILE中用数字和列表进行计算. 最后, " (SecRef "2.1.7")
      "描述一种有用的宏记号.")
   (SSec "2.1.1" "作为数据值的二叉树")
   (P "回忆一下我们在" (SecRef "1.4.5") "中使用的Pascal的" (Em "理想化") "子集, 其中可以用数字进行计算. "
      "{原注: 我们称其为" (Q "理想化的") ", 是因为它具有" (Em "所有") "自然数" (&cm $0 $1 $2 $..h)
      "的表示, 而不只是, 比如说, 0到65535.} "
      "它具有将任意数字赋给一个变量的命令, 以及将一个变量增一和减一的命令.")
   (P "WHILE语言与之非常相似, 但是有一个非常重要的不同之处: 该语言不是用" (Em "数字")
      "进行计算, 而是用由一个有限集合构建的特定的" (Em "树") "进行计算. 例如, "
      (Code "a") "和" (Code "(a.c)") "以及" (Code "(a.(b.c))") "都是由集合" (setE :a :b :c) "构建的树. 对象"
      (&cm :a :b :c) "被称为" (Em "原子(定义)") ", 因为与例如" (Code "(a.c)")
      "不同, 它们不能再被划分为子部分. 我们之所以称这些对象为" (Q "树")
      ", 是因为它们可以用图形表示成以原子为叶标签的树, 见" (FigRef "2.1") ".")
   ((Fig "2.1" "线性记号和图形记号下的两棵树.")
    (apply diagram 460 200
           (:math 110 186 #:w 180 (Tt "((a.((b.e).c)).d)"))
           (:math 330 186 #:w 200 (Tt "(a.((b.(c.e)).(d.e)))"))
           (append
            (tree-edges '(34 (34 "a" (34 (34 "b" "e") "c")) "d") 110 10)
            (tree-edges '(34 "a" (46 (28 "b" (24 "c" "e")) (20 "d" "e"))) 310 10))))
   (P (B "论原子的数目. ") "在Turing对计算的分析中, 所有的计算都基于对来自一个字母表的符号的操纵. "
      "此外, 他论证了不应使用无限大的符号字母表, 因为这会导致相差任意小的符号. "
      "一个结论是, 我们不应该允许WHILE程序中有无界数目的原子.")
   (P "事实上, " (Em "只有一个原子") "就够了, 从今往后我们称它为" :nil ". 原因在于, 任何使用比如说三个原子"
      (&cm :a :b :c) "的计算, 完全可以改用三棵相异的二叉树来代替它们, 例如用" (Code "(nil.nil)") "代替" :a
      ", 用" (Code "(nil.(nil.nil))") "代替" :b ", 用" (Code "((nil.nil).nil)") "代替" :c ".")
   (P "在非形式的例子中, 为了人类的可读性, 我们经常会使用" :nil "以外的更多原子, 就像" (FigRef "2.1")
      "中那样, 但是在形式定义中我们只使用" :nil "这一个原子.")
   (P "形式地, 我们如下定义树的集合" $DD ".")
   ((Definition "2.1.1")
    "树的集合" $DD "定义如下:"
    (Ol (Li "原子" :nil "是" $DD "的一个元素;")
        (Li "每当" :d_1 "和" :d_2 "是" $DD "的元素, " (Pair :d_1 :d_2) "也是; 并且")
        (Li $DD "是满足前两点的最小集合.")))
   ((Definition "2.1.2")
    "由"
    (MB (&= (&abs :d)
            (Choice0
             ($1 (: (Mtext "若") (&in :d $A)))
             ((&+ (&abs :d_1) (&abs :d_2)) (: (Mtext "若") (&= :d (Pair :d_1 :d_2)))))))
    "定义的函数" (func (&abs $bull) $DD $NN) "表示数据值" (&in :d $DD) "的" (Em "大小") ".")
   (P "在" (FigRef "2.1") "中, 左边的值的大小为5, 右边的值的大小为6.")
   (SSec "2.1.2" "WHILE程序的句法")
   (P "WHILE中类似于" (SecRef "1.4.5") "的理想化Pascal子集里数字上的增一操作的, 是将两棵树" :d_1 "和" :d_2
      "组合成一棵树" (Pair :d_1 :d_2) "的操作. 这个操作被称为" (Em "cons") " (" (Q "construct")
      "的缩写). WHILE中类似于数字上的减一操作的, 是将一棵树" (Pair :d_1 :d_2) "分解为子树" :d_1 "和" :d_2
      "的两个操作. 它们分别被称为" (Em "head") "和" (Em "tail") ". 还有一个测试" $DD "的元素的相等性的操作.")
   ((Definition "2.1.3")
    "令" (&= $Vars (setE (_ :V $0) (_ :V $1) $..h)) "是相异的变量. 我们使用约定"
    (&in (&cm :d :e :f $..h) $DD) "和" (&in (&cm :X :Y :Z $..h) $Vars)
    ". 那么, WHILE的句法由以下文法给出:"
    (MB (apply Grammar
               (append
                (list (list $Expressions $ni (&cm :E :F) $::= :X (Txt "(对于" (&in :X $Vars) ")"))
                      (list $ $ $ $bar :d (Txt "(对于原子" :d ")")))
                (Alts (Tt "cons E F") (Tt "hd E") (Tt "tl E") (Tt "=? E F"))
                (list (list $Commands $ni (&cm :C :D) $::= (Tt "X := E") $))
                (Alts (Tt "C; D") (Tt "while E do C"))
                (list (list $Programs $ni :P $::= (Tt "read X; C; write Y") $)))))
    "这里的" :X "和" :Y "是不必相异的" (Em "输入变量") "和" (Em "输出变量") ".")
   (P "我们使用缩进来指明" (Code "while") "和其他命令的作用域. 例如, 考虑以下两个命令:"
      (Side-by-side (CodeB "while E do
  C;
D") (CodeB "while E do
  C;
  D"))
      "左边的命令只要" :E "为真就重复执行" :C ", 并在" :E "变为假时执行一次" :D
      " (一个表达式为真或为假的意义之后会变得清楚). 右边的命令只要" :E "为真, 就重复地先执行" :C "再执行" :D ".")
   (P "我们也使用花括号来指明作用域, 所以以上两个命令也可以写成" (Code "{while E do C}; D") "和"
      (Code "while E do {C;D}") ". 类似地, 我们使用圆括号来明确表达式中的作用域, 例如"
      (Code "cons (hd (tl X)) Y") ".")
   (P "注意一个程序总是期望恰好" (Em "一个") "输入. 比如说, 一个有两个输入的程序可以表达为一个期望一个形如" (Pair :d :e)
      "的输入的函数: {原注: 注释写成" (Code "(* ... *)") "的形式, 和Pascal中一样.}"
      (CodeB "read X;         (* X is (d.e) *)
  Y := hd X;    (* Y is d     *)
  Z := tl X;    (* Z is e     *)
  C;
write Y"))
   (SSec "2.1.3" "非形式的语义")
   (P "现在我们解释一个反转列表的简单程序的语义, 它展示了WHILE的绝大多数方面.")
   ((Example "2.1.4")
    "考虑以下程序" (Code "reverse") ":"
    (CodeB "read X;
  Y := nil;
  while X do
    Y := cons (hd X) Y;
    X := tl X;
write Y")
    (P "该程序由一个" (Code "read") "命令, 一个" (Em "体") ", 以及一个" (Code "write") "命令构成. 想法在于, 某个" (Em "输入")
       (&in :d $DD) "被赋给变量" :X ", 然后" (Em "执行") "体. 在执行过程中的任何时刻, 每个变量都绑定到" $DD
       "的一个元素; 某一时刻所有这样的绑定的全体是一个" (Em "存储") ". 最初, " :X "绑定到输入" (&in :d $DD)
       ", 而程序中的所有其他变量绑定到" :nil ". 如果体的执行终止, 那么最后绑定到" :Y "的值" (&in :e $DD) "就是" (Em "输出") ".")
    (P "对于" (Code "reverse") ", 如果" :X "最初绑定到输入" (MB nested-list)
       "那么当执行到达最后的" (Code "write") "命令时, " :Y "绑定到" (MB nested-list-reversed)
       "而" $DD "的后一个元素就是输出.")
    (P "为了将一个变量, 比如说" :Y ", 绑定到某个" (&in :f $DD) ", 可以使用" (Em "赋值") (Code "Y:=f")
       ". 所以第二行将" :nil "赋给" :Y ". {原注: 因为所有变量最初都绑定到" :nil
       ", 所以这个命令是多余的. 然而, 经常发生的情况是, 人们将某个" (&in :f $DD)
       "赋给一个变量, 却从不使用其初始值" :nil ". 因此, 如果" (Em "确实") "想要使用初始值" :nil
       ", 在程序中写上一个显式的赋值" (Code "Y := nil") "是良好的编程实践.}")
    (P "更一般地, 每个表达式" :E (Em "求值") "为某个" (&in :e $DD) ", 而" (Code "Z := E") "将这个" :e "赋给" :Z
       ". 具体来说, " :E "求值为" :e ". 作为另一个例子, 如果" :E "求值为" :e "而" :F "求值为" :f ", 那么"
       (Code "cons E F") "求值为" (Pair :e :f) ". 此外, 如果" :E "求值为" (Pair :e :f) ", 那么" (Code "hd E") "和"
       (Code "tl E") "分别求值为" :e "和" :f ". 最后, 一个变量" :Z "求值为它当前所绑定的值.")
    (P "如果" :E "和" :F "求值为相同的值, 那么表达式" (Code "=? E F") "求值为" (Code "true") ", 否则求值为"
       (Code "false") ". 因此, " (Code "=? (nil.nil) (nil.nil)") "求值为" (Code "true") ", 而"
       (Code "=? (nil.nil) nil") "求值为" (Code "false") ".")
    (P "回到我们的程序, 接下来发生的事情是执行始于第三行的" (Code "while") "命令. 命令" (Code "while E do C")
       "的意义如下. 如果" :E "求值为" :nil ", 就前进到" (Code "while E do C") "之后的命令. 在这个例子里, 这是命令"
       (Code "write Y") ". 然而, 如果" :E "求值为" :nil "以外的东西, 就执行" :C ", 然后再次测试" :E "是否求值为" :nil
       ". 这次测试的结果可能与第一次不同, 因为出现在" :E "中的变量可能已经被命令" :C "赋了新值. 如果" :E "求值为" :nil
       ", 就去往下一个命令, 否则执行" :C "并再次测试" :E ", 以此类推.")
    (P "所以在示例程序中, 只要" :X "没有绑定到" :nil ", 命令" (Code "Y := cons (hd X) Y; X := tl X")
       "就会依次执行. 在这两个命令中的第一个之前, " :X "绑定到" (Pair :e :d) " (否则执行就会前进到"
       (Code "write") "命令), 而" :Y "绑定到某个" :f ". 在第一个命令之后, " :Y "绑定到" (Pair :e :f)
       ", 而在第二个命令之后, " :X "绑定到" :d ".")
    (P "如果我们将值" nested-list "想成是一个" (Em "列表") (&cm :d_0 :d_1 $..h :d_n-1 :d_n)
       ", 那么该程序反转列表; 更多关于列表的内容见" (SecRef "2.1.5") "."))
   (SSec "2.1.4" "真值和if-then-else")
   (P "从前面的例子可以明显看出, 每当在测试中对表达式求值时, 应该把" :nil "想成" (Q "假") ", 把" $DD
      "的任何其他元素想成" (Q "真") ". 这种直觉如此占据主导, 以至于我们将其明确写成一个定义:")
   ((Definition "2.1.5")
    "我们使用以下缩写:"
    (MB (Eqs (list :false :nil) (list :true (Tt "(nil.nil)")))))
   (P (B "条件命令和布尔表达式. ") "现在我们看到, 单靠" (Code "while") "命令就可以表达条件命令.")
   ((Example "2.1.6")
    "以下复合命令执行" :C "当且仅当" :E "求值为" (Code "true") ". 变量" :Z "必须选得与现有的变量不同."
    (CodeB "Z := E;               (*  if E then C *)
while Z do { Z := false; C };")
    (P "下一个语句在" :E "求值为" (Code "true") "时执行" (Code "C1") ", 否则执行" (Code "C2") "."
       (CodeB "Z := E;            (*  if E then C1 else C2 *)
W := true;
while Z do { Z := false; W := false; C1 };
while W do { W := false; C2 };")))
   (P "相同的想法也可以应用于表达式, 而不只是命令, 从而表达合取" (Code "E and F") ", 析取" (Code "E or F")
      ", 否定" (Code "not E") ", 等等.")
   (SSec "2.1.5" "列表")
   (P "正如从" (SecRef "2.1.3") "的例子中可以看到的, " $DD
      "的元素有时具有难以阅读的深层嵌套的括号; 要句法分析一个像" (Code "((a.(b.nil)).((d.(e.nil)).nil))")
      "这样的元素, 人们不得不求助于数括号.")
   (P "这种嵌套经常具有某种规则的结构, 因为我们经常将元素" (&cm :d_0 :d_1 $..h :d_n-1 :d_n) "的一个" (Em "列表")
      "表达为树" nested-list ". 例如, " (Code "(a.(b.nil))") "表示由元素" (&cm :a :b)
      "构成的列表. 因此, 对于这种形式有一种简短的记号会特别方便. 于是想法是用记号" (Lst :d_0 dots :d_n) "表示树"
      nested-list ". 那么, 树" (Code "(a.(b.nil))") "可以用简短记号写成" (Code "(a b)") ", 而作为另一个例子, 树"
      (Code "((a.(b.nil)).((d.(e.nil)).nil))") "可以写成" (Code "((a b) (d e))") ".")
   (P "这在以下定义中引入.")
   ((Definition "2.1.7")
    (&in :d $DD) "的" (Em "列表表示") (U :d) "是由字母表" (setE :nil (Tt "(") (Tt ".") (Tt ")"))
    "中的符号构成的字符串, 其递归定义如下:"
    (MB (&= (U :d)
            (Choice0
             (:d (Txt "若" :d "是一个原子"))
             ((Lst (U :d_1) dots (U :d_n))
              (Txt "若" (&= :d (Pair :d_1 (Pair :d_2 (Pair dots (Pair :d_n :nil))))))))))
    "我们称" (Lst :d_1 dots :d_n) "是一个长度为" (&= (app $l:len :d) $n) "的" (Em "列表") "; " :nil
    "是长度为0的空列表. 一般而言, 对于" $DD "的任何元素都可以归纳地计算出一个长度:"
    (MB (Eqs (list (app $l:len :nil) $0)
             (list (app $l:len (Pair :d_1 :d_2)) (&+ $1 (app $l:len :d_2))))))
   (P "注意到" $DD "的每个元素都恰有一个列表表示. 从今往后, 我们将省略下划线, 并以列表形式书写所有的值. "
      (FigRef "2.2") "给出了" $DD "中元素及其列表表示的一些例子.")
   ((Fig "2.2" "一些树及其列表表示.")
    (CTable #:attr* '((border "1") (cellpadding "4"))
            (Row (Span $DD "中的值" :d) "表示" (&abs :d) (app $l:len :d))
            (Row (Code "nil") (Code "nil") "1" "0")
            (Row (Code "(a.(b.nil))") (Code "(a b)") "3" "2")
            (Row (Code "(a.((b.(c.nil)).(d.nil)))") (Code "(a (b c) d)") "6" "3")
            (Row (Code "((a.(((b.nil).nil).nil)).nil)") (Code "((a ((b))))") "6" "1")))
   (P "前面小节中的第一个例子现在可以表达为, 该程序反转列表: 如果" :X "最初绑定到输入" (Lst :d_0 dots :d_n)
      ", 那么当执行到达最后的" (Code "write") "命令时, " :Y "绑定到" (Lst :d_n dots :d_0) ".")
   (SSec "2.1.6" "数字")
   (P "WHILE只有一个原子, 那么我们如何用数字进行计算呢? 一个想法是用一个长度为" $n "的列表来表示数字" $n ".")
   ((Definition "2.1.8")
    "定义" (&= (U $n) ($nil^ $n)) ", 其中"
    (MB (Tab "left center left center left"
             (list ($nil^ $0) $= :nil $= (Tt "()"))
             (list ($nil^ (&+ $n $1)) $= (Pair :nil ($nil^ $n)) $=
                   (par0 (__ (__ (split4 :nil $..h :nil) (Mo "&UnderBrace;"))
                             (Txt (&+ $n $1) "个"))))))
    "并令" (&= $NN:num (setI (U $n) (&in $n $NN))) ". " $NN:num "的元素被称为" (Em "数码") ".")
   (P "为了方便, 我们将省略下划线, 简单地写" (&cm (Tt "0") (Tt "1") (Tt "2") $..h) "以代替"
      (&cm (U $0) (U $1) (U $2) $..h) "或者" (&cm ($nil^ $0) ($nil^ $1) ($nil^ $2) dots)
      ". 根据这个定义中的表示, " (Code "while E do C") "意味着: 只要" :E "不求值为0, 就执行" :C
      ". 作为两个非常简单的例子, " (Em "后继") "函数和" (Em "前驱") "函数由以下程序计算:"
      (Side-by-side (CodeB "read X; (* succ *)
  Y := cons nil X;
write Y") (CodeB "read X;  (* pred *)
  Y:=tl X;
write Y"))
      "这里是一个将两个数相加的程序 (注意" (Code "XY") "是单独一个变量, 其值是一个序对):"
      (CodeB "read XY; (* add X Y *)
  X := hd XY;
  Y := tl XY;
  while X do
    Y := cons nil Y;
    X := tl X;
write Y")
      "练习中考察了更多用数字进行计算的程序.")
   (SSec "2.1.7" "句法糖: 一些有用的宏记号")
   (P "我们引入一些编程上的简写手段来增加程序文本对于人类的可读性. 第一个几乎是平凡的: 令" (Code "skip")
      "是一个没有效果的命令, 比如说" (Code "X:=X") ".")
   (P (B "构造列表的两种记号. ") "表达式" (Seq "list" (_ :E $1) dots (_ :E $n)) "将用作"
      (MB (Seq "cons" (_ :E $1)
               (par0 (Seq "cons" (_ :E $2) dots
                          (par0 (Seq "cons" (_ :E (&- $n $1)) (par0 (Seq "cons" (_ :E $n) :nil)))) dots))))
      "的简写, 对于任意的" (&in $n $NN) ". 如果每个列表" (_ :E $i) "的值为" (_ :d $i) ", 那么它的值为"
      (Lst :d_1 :d_2 dots :d_n-1 :d_n) ".")
   (P "表达式" (Seq "cons*" (_ :E $1) dots (_ :E $n)) "将用作"
      (MB (Seq "cons" (_ :E $1)
               (par0 (Seq "cons" (_ :E $2) dots
                          (par0 (Seq "cons" (_ :E (&- $n $1)) (_ :E $n))) dots))))
      "的简写, 对于任意的" (&in $n $NN) ". (这与前者略有不同, 即最后不添加" :nil ", 这使得它在扩展一个已经存在的列表时比"
      (Code "list") "更有用.) 如果对于" (&<= $1 (&< $i $n)) ", 每个列表" (_ :E $i) "的值为" (_ :d $i) ", 并且列表"
      (_ :E $n) "的值为" (Lst :e_1 :e_2 dots :e_m) ", 那么它的值为"
      (Lst :d_1 :d_2 dots :d_n-1 :e_1 :e_2 dots :e_m) ".")
   (P (B "内联过程展开. ") "注意在将两个数相加的例子里, 程序借助" (Code "cons") "和" (Code "tl")
      "表达式显式地分别对" :X "和" :Y "进行了减一和增一. {译注: 原文此处写作" (Q "incremented and decremented X and Y, respectively")
      ", 次序颠倒, 应为笔误.} " (Code "add") "的一种更抽象的表述隐藏了实现数字的特定方式, 其为:"
      (CodeB "read XY; (* add X Y *)
  X := hd XY;
  Y := tl XY;
  while X do
    Y := succ Y;
    X := pred X;
write Y")
      "其中我们允许" (Code "add") "程序使用" (Code "succ") "和" (Code "pred")
      "程序. 严格来说, 我们还没有解释如何才能允许这样做. 本小节就来做这件事.")
   (P "给定一个程序" :p ", 我们将允许一个程序" :q "使用命令" (Code "B := p A") ". 意义如下. 设" :p
      "中的输入变量和输出变量分别是" :X "和" :Y ". 现在制作" :p "的体的一个副本" (Code "pp") ", 其中" :X "和" :Y "分别被替换为" :A
      "和" :B ", 并且其中所有变量都经过重命名, 使得除了" :A "和" :B "之外, " (Code "pp") "的变量都不出现在" :q
      "中. 然后在" :q "中将命令" (Code "B := p A") "替换为" (Code "pp") "的体.")
   ((Example "2.1.9")
    "考虑以下程序" (Code "append") ", 对于输入" (Pair :d :e) ", 其中" (&= :d (Lst :d_1 dots :d_n)) "且"
    (&= :e (Lst :e_1 dots :e_m)) ", 它计算" (Lst :d_1 dots :d_n :e_1 dots :e_m) "."
    (CodeB "read X;                   (* X is (d.e) *)
  A := hd X;              (* A is d *)
  Y := tl X;              (* Y is e *)
  B := reverse A;         (* B is d reversed *)
  while B do
    Y := cons (hd B) Y;
    B := tl B;
write Y                   (* Y is list d with e appended *)")
    "显式写出来, 该程序是:"
    (CodeB "read X;                   (* X is (d.e) *)
  A := hd X;              (* A is d *)
  Y := tl X;              (* Y is e *)
  B := nil;               (* B becomes d reversed *)
  while A do
    B := cons (hd A) B;
    A := tl A;
  while B do
    Y := cons (hd B) Y;
    B := tl B;
write Y                   (* Y is list d with e appended *)"))
   (P "我们也将允许用名字代表命令的序列. 因此从现在开始, 程序可以自由地使用条件语句.")))
(define ch2-b
  (list
   (Sec "2.2" "WHILE程序的语义")
   (P "回忆一下引论一章中算法和它们所计算的数学函数之间的重要区别. 本节我们展示如何用WHILE中的任何程序来定义一个从"
      $DD "到" $DD "的部分函数. 这种解释只不过是对" (SecRef "2.1.3") "中所提及的非形式语义的精确陈述.")
   (P (SecRef "2.2.1") "形式化" (ERef "例子" "2.1.4") "中提到的" (Em "存储") "的概念. " (SecRef "2.2.2") "到"
      (SecRef "2.2.3") "接着形式化同样在" (ERef "例子" "2.1.4") "中提到的对表达式的" (Em "求值") "和对命令的"
      (Em "执行") "的概念. 最后, " (SecRef "2.2.4") "将这些碎片拼合起来.")
   (SSec "2.2.1" "存储")
   (P "记号" (Upd (&\|-> $x_1 $d_1) $..h (&\|-> $x_n $d_n)) "表示有限函数" $f ", 其满足" (&= (app $f $x_i) $d_i)
      ". 记号" (: $f (Upd (&\|-> $x $d))) "表示函数" $g ", 其满足" (&= (app $g $x) $d) ", 并且对于" (&!= $y $x) "有"
      (&= (app $g $y) (app $f $y)) ". 更多信息见附录中的" (SecRef "A.3.6") ".")
   ((Definition "2.2.1")
    "给定一个程序" (&= :p (Tt "read X; C; write Y")) "."
    (Ol (Li (app $Vars :p) "表示出现在" :p "中的所有变量的集合.")
        (Li :p "的一个" (Em "存储") $sigma "是一个从" (app $Vars :p) "到" $DD "的元素的函数. " :p
            "的所有存储的集合, 即集合" (&-> (app $Vars :p) $DD) ", 被称为" Store^p ".")
        (Li "对于输入" (&in :d $DD) "的" (Em "初始存储") (&in (app $sigma_0^p :d) Store^p) "是:"
            (MB (Upd (&\|-> :X :d) (&\|-> (_ :Z $1) :nil) $..h (&\|-> (_ :Z $m) :nil)) ",")
            "其中" (&= (app $Vars :p) (setE :X (_ :Z $1) $..h (_ :Z $m))) ". 注意如果" :Y "和" :X
            "不同, 那么" :Y "是" (_ :Z $i) "中的一个.")))
   (SSec "2.2.2" "表达式的求值")
   (P "给定一个包含表达式" :E "中变量的值的存储" $sigma ", 函数" $EE "将" :E "和" $sigma "映射到" :E "所表示的" $DD "中的值"
      (&= (Eval :E) :d) ". 例如, 如果" (&= $sigma (Upd (&\|-> :X (Tt "(nil.nil)")) (&\|-> :Y :nil))) ", 那么"
      (&= (Eval (Tt "cons X Y")) (Tt "((nil.nil).nil)")) ".")
   ((Definition "2.2.2")
    "函数" (func $EE (Tt "Expression") (@-> Store^p $DD)) "定义如下:"
    (MB (Eqs
         (list (Eval :X) (app $sigma :X))
         (list (Eval :d) :d)
         (list (Eval (Tt "cons E F")) (Pair (Eval :E) (Eval :F)))
         (list (Eval (Tt "hd E"))
               (Choice0 (:e (Txt "若" (&= (Eval :E) (Pair :e :f)))) (:nil (Mtext "否则"))))
         (list (Eval (Tt "tl E"))
               (Choice0 (:f (Txt "若" (&= (Eval :E) (Pair :e :f)))) (:nil (Mtext "否则"))))
         (list (Eval (Tt "=? E F"))
               (Choice0 (:true (Txt "若" (&= (Eval :E) (Eval :F)))) (:false (Mtext "否则")))))))
   (SSec "2.2.3" "命令的执行")
   (P "给定一个存储" $sigma ", 关系" (Exec :C $sigma $sigma1) "表达了在存储" $sigma "中执行命令" :C "之后新的存储是"
      $sigma1 "这一事实. (如果命令" :C "在给定的存储" $sigma "中不终止, 那么就没有" $sigma1 "满足"
      (Exec :C $sigma $sigma1) ".) 例如,"
      (MB (Exec (Tt "X:=cons X Y") (Upd (&\|-> :X :nil) (&\|-> :Y :nil))
                (Upd (&\|-> :X (Tt "(nil.nil)")) (&\|-> :Y :nil))) "."))
   ((Definition "2.2.3")
    "定义关系" (&sube (Exec $bull $bull $bull) (&c* (Tt "Command") Store^p Store^p))
    "为满足以下条件的最小关系:"
    (MB (Tab #:attr* '((columnspacing "1em")) "left left"
             (list (Exec (Tt "X:=E") $sigma (: $sigma (Upd (&\|-> :X :d)))) (Txt "若" (&= (Eval :E) :d)))
             (list (Exec (Tt "C;D") $sigma $sigma2)
                   (Txt "若" (Exec :C $sigma $sigma1) "且" (Exec :D $sigma1 $sigma2)))
             (list (Exec (Tt "while E do C") $sigma $sigma2)
                   (Txt "若" (&cm (&!= (Eval :E) :nil) (Exec :C $sigma $sigma1)
                                  (Exec (Tt "while E do C") $sigma1 $sigma2))))
             (list (Exec (Tt "while E do C") $sigma $sigma) (Txt "若" (&= (Eval :E) :nil))))))
   (SSec "2.2.4" "WHILE程序的语义")
   (P "如果程序终止, 那么函数" (&db0 $bull) "将一个程序" :p "和输入值" :d "映射到" $DD "中的一个值"
      (&= (app (den :p) :d) :e) ". (如果程序不终止, 那么就没有" (&in :e $DD) "满足" (&= (app (den :p) :d) :e)
      ".) 做法是, 在初始存储" (app $sigma_0^p :d) " (如" (ERef "定义" "2.2.1") "中那样) 中执行" :C
      ", 并写出在执行" :C "所产生的新存储" $sigma1 "中绑定到" :Y "的值" (app $sigma1 :Y) ".")
   ((Definition "2.2.4")
    "WHILE程序的语义是函数"
    (MB (func (den $bull :WHILE) (Tt "Program") (@-> $DD $DDb)))
    "对于" (&= :p (Tt "read X; C; write Y")) ", 其定义为:"
    (MB (&= (app (den :p :WHILE) :d) :e) (Side "若" (Exec :C (app $sigma_0^p :d) $sigma) "且" (&= (app $sigma :Y) :e) "."))
    "在不太可能引起混淆时, 我们写" (den :p) "以代替" (den :p :WHILE) ". 如果没有" :e "满足" (&= (app (den :p) :d) :e)
    ", 那么" :p "在" :d "上" (Em "循环") "; {原注: 在这种情况下, 我们写" (&= (app (den :p) :d) $bottom)
    ", 这与部分函数的惯例一致.} 否则, " :p "在" :d "上" (Em "终止") ". 我们也说" :p (Em "计算") (den :p) ".")
   (P "给定程序的精确语义, 就可以严格地证明诸如" (&= (app (den (Tt "reverse")) (split4 :d_1 dots :d_n)) (Lst :d_n dots :d_1))
      "这样的性质, 见练习.")
   (SSec "2.2.5" "计算语义值")
   (P "给定一个程序" :p "和一个使得" :p "不循环的输入" :d ", 我们如何能找到相应的输出" (app (den :p) :d) "呢? 根据"
      (ERef "定义" "2.2.4") ", 我们必须找到一个存储" $sigma "使得" (Exec :C (app $sigma_0^p :d) $sigma) ", 然后查找"
      :Y "在" $sigma "中的值.")
   (P "给定某个" :C "和存储" $sigma_0 ", 我们如何解决找到一个" $sigma "使得" (Exec :C $sigma_0 $sigma)
      "这个问题呢? 可以如下应用" (ERef "定义" "2.2.3") "中的规则来完成."
      (Ul (Li "如果" :C "具有形式" (Code "C;D") ", 我们首先解决找到一个" $sigma1 "使得" (Exec :C $sigma_0 $sigma1)
              "的问题, 然后解决找到一个" $sigma2 "使得" (Exec :D $sigma1 $sigma2) "的问题, 之后我们可以使用"
              (&= $sigma $sigma2) ".")
          (Li "如果" :C "具有形式" (Code "X := E") ", 我们计算" (&= (: (app* $EE :E) $sigma_0) :d) ", 那么" $sigma
              "与" $sigma_0 "相同, 除了" (&\|-> :X :d) ".")
          (Li "如果" :C "具有形式" (Code "while E do C") ", 我们计算" (&= (: (app* $EE :E) $sigma_0) :d) ". 如果" :d "是"
              :nil ", 那么" $sigma "就是" $sigma_0 ". 否则, 首先解决找到一个" $sigma1 "使得" (Exec :C $sigma_0 $sigma1)
              "的问题, 然后解决找到一个" $sigma2 "使得" (Exec (Tt "while E do C") $sigma1 $sigma2)
              "的问题, 之后我们可以使用" (&= $sigma $sigma2) ".")))
   (Sec "2.3" "相等性与原子相等性的对比")
   (P "就像" (SecRef "1.2.1") "中Turing的分析那样, 人们可以反对我们使用树比较运算符" (Code "=?") ", 理由是它不够"
      (Q "原子") ". 对此的反驳是展示如何不用" (Code "=?") "来测试一般的相等性.")
   (P "以下程序假定给定的输入是一个序对" (Pair :d :e) ", 并测试它们的相等性:"
      (CodeB "read X;
 GO := true; Y := false;
 while GO do
  if D then
    D1 := hd D; D2 := tl D;
    if D1 then
      if E then
        E1 := hd E; E2 := tl E;
        if E1 then
          D := cons (hd D1) (cons (tl D1) D2);
          E := cons (hd E1) (cons (tl E1) E2)
        else GO := false
      else GO := false
    else
      if E then
        if (hd E) then GO := false
        else
          D := tl D;  E := tl E
      else GO := false
  else
    if E then GO := false
    else
      Y := true; GO := false;
write Y")
      "{译注: 原文漏掉了" (Code "read X;") "之后的初始化" (Code "D := hd X; E := tl X;")
      ", 另外对" :D "和" :E "赋值的两行中各多出一个右括号, 这里已去掉.}")
   (P "关于这个程序的正确性, 有必要说几句话. 首先, 终止性由每次执行" (Code "while")
      "循环的体时某个特定的数都会变小这一事实来保证; 这在一道练习中处理.")
   (P "假定值" :d "和" :e "已经被赋给程序变量" :D "和" :E ". 最初, " :Y "被设为最常见的输出值" (Code "false") ".")
   (P "情形1: 如果测试的" (Q "级联") (Code "if D") ", " (Code "if D1") ", " (Code "if E") ", " (Code "if E1")
      "全都为真, 那么" :d "和" :e "具有形式" (Pair (Pair (_ :d 11) (_ :d 12)) :d_2) "和"
      (Pair (Pair (_ :e 11) (_ :e 12)) :e_2) ". 在这种情况下, " :D "和" :E "被重新赋值为"
      (Pair (_ :d 11) (Pair (_ :d 12) :d_2)) "和" (Pair (_ :e 11) (Pair (_ :e 12) :e_2))
      ", 然后重复循环. 显然, " :D "和" :E "的新值相等当且仅当原来的值相等.")
   (P "接下来的两种情形, 即情形2和3, 都会失败, 因为" :d "具有形式" (Pair (Pair (_ :d 11) (_ :d 12)) :d_2) ", 但是" :e
      "分别具有形式" (Pair :nil :e_2) "或" :nil ". 那么这两个值不可能相等, 所以通过设置" (Code "GO := false")
      "且不改变" :Y "来终止循环. 情形4也会失败: " :d "具有形式" (Pair :nil :d_2) ", 但是" :e "具有形式"
      (Pair (Pair (_ :e 11) (_ :e 12)) :e_2) ".")
   (P "如果执行进入情形5, 那么" :d "和" :e "具有形式" (Pair :nil :d_2) "和" (Pair :nil :e_2) ". 要使" :d "和" :e "相等, "
      :d_2 "和" :e_2 "必须相等. 因此, " :D "和" :E "被重新赋值为" :d_2 "和" :e_2 ", 然后重复循环.")
   (P "如果执行进入情形6, 那么" :d "和" :e "具有形式" (Pair :nil :d_2) "和" :nil ", 这会失败.")
   (P "如果执行进入情形7, 那么" :d "和" :e "具有形式" :nil "和" (Pair :e_1 :e_2) ", 所以循环终止, 输出为" (Code "false")
      ". 在最后的情形8中, " :d "和" :e "都是" :nil ", 比较通过将输出变量" :Y "设为" (Code "true") "而成功终止.")
   (SSec "2.3.1" "更多的句法糖")
   (P (B "重写规则: ") "以上嵌套的" (Code "if") "命令的逻辑不容易跟上 (必须给它们加上括号). "
      "一种方便且更紧凑的形式是将嵌套的" (Code "if") "写成一个" (Em "重写规则") "的序列, 其形式为"
      (Code "rewrite [X1, X2,...,Xn] by Rule1;...;Rulem") ". 这里每个" (Code "Xi") "是一个变量, 而一条规则"
      (Code "Rulej") "可以具有以下两种形式之一:"
      (Ol (Li (Code "[pat1,...,patn] &rArr; [E1,...,En]") ", 或者")
          (Li (Code "[pat1,...,patn] &rArr; C;")))
      "其中每个" (Code "pati") "是一个由新变量用" :nil "和树构造子" (Q ".") "构建的" (Em "模式") ", 而" :C "是一个命令.")
   (P "非形式的语义: 如果变量" (Code "X1, X2,...,Xn") "的当前值匹配模式" (Code "pat1,...,patn")
      " (按从左到右的顺序), 那么应用该规则. 如果规则具有第一种形式, " (Code "Ei") "是一个为变量" (Code "Xi")
      "赋予新值的表达式. 如果是第二种形式, " :C "是一个可以改变" (Code "Xi") "的命令. 右边的表达式" (Code "E1,...,En")
      "或者命令" :C "可以包含对出现在模式中的变量的引用, 不过不能在" (Code ":=") "的左边.")
   (P "举个例子, 以上算法可以用重写规则表达为:"
      (CodeB "read X;
 GO := true; Y := false;

 while GO do
  rewrite [D, E] by

 [((D11.D12).D2), ((E11.E12).E2)]&rArr;[(D11.(D12.D2)), (E11.(E12.E2))]
 [ ((D11.D12).D2), (nil.E2) ]    &rArr; GO := false;
 [ ((D11.D12).D2), nil ]         &rArr; GO := false;
 [ (nil.D2), ((E11.E12).E2) ]    &rArr; GO := false;
 [ (nil.D2), (nil.E2) ]          &rArr; [ D2, E2 ]
 [ (nil.D2),    nil   ]          &rArr; GO := false;
 [ nil,       (E1.E2) ]          &rArr; GO := false;
 [ nil,         nil   ]          &rArr; Y := true; GO := false;

write Y;")
      "这样的规则很容易展开成嵌套的" (Code "if") "命令. 例如, 第一条规则会自然地展开成:"
      (CodeB "if D then
  if (hd D) then
    if E then
      if (hd E) then
        D := cons (hd (hd D)) (cons (tl (hd D)) (tl D));
        E := cons (hd (hd E)) (cons (tl (hd E)) (tl E))")
      "而倒数第二条规则会展开成:"
      (CodeB "if D then skip
else
  if E then
    if (hd E) then skip
    else
      GO := false")
      "{译注: 这段代码只在" (Code "(hd E)") "为假时才执行" (Code "GO := false") ", 而模式" (Code "(E1.E2)")
      "对" (Code "(hd E)") "并无限制.}")
   (P (B (Code "case") "语句: ") "一个类似的增进可读性的构造是" (Code "case") "语句, 其句法为"
      (CodeB "case E of
pat1 &rArr; C1;
...
patn &rArr; Cn;")
      "同样, 这会展开成一个嵌套的" (Code "if") "语句的序列, 而命令" (Code "C1,...,Cn")
      "可以包含对出现在模式中的变量的引用 (不过不能在" (Code ":=") "的左边).")
   (H3 "练习")
   ((Ex "2.1")
    "编写一个WHILE程序, 其以" :d "为输入, 返回" :d "中从左到右的原子的列表. 例如, 对于"
    (Code "d=((a.b).(a.(c.d)))") ", 该程序应该产生" (Code "(a b a c d)") " (即"
    (Code "(a.(b.(a.(c.(d.nil)))))") "). {译注: 原文中" :d "的值漏掉了最后一个右括号.}")
   ((Ex "2.2")
    "编写一个WHILE程序, 其期望一个形如" (Lst :d_1 dots :d_n) "的输入 (一个值的列表), 并去除原子" :nil
    "的相邻出现. 例如, 如果输入是" (Code "(nil (nil) nil nil ((nil)) nil)") ", 该程序应该产生"
    (Code "(nil (nil) nil ((nil)) nil)") ". {译注: 原文中这两个列表的括号不匹配.}")
   ((Ex "2.3")
    "令" (&= $sigma (setE (&\|-> :X (Tt "(nil.nil)")))) ", " :C "为" (Code "while X do X:=X") ", 证明没有" $sigma1
    "满足" (Exec :C $sigma $sigma1) ".")
   ((Ex "2.4")
    "给定" (Code "d = (a b c)") ", 令" (Code "p = read X; C; write Y") "为" (SecRef "2.1.3") "中的" (Code "reverse")
    "程序. 找到一个" $sigma "使得" (Exec :C (app $sigma_0^p :d) $sigma) ". 详细解释" $sigma "是如何计算的. {译注: 原文此处写作"
    $sigma_0^p ", 漏掉了参数" :d ".}")
   ((Ex "2.5")
    "证明" (&= (app (den (Tt "reverse")) (split4 :d_1 dots :d_n)) (Lst :d_n dots :d_1)) ". " (Em "提示:") " 对" $n
    "进行归纳. {原注: 归纳法的介绍见" (SecRef "A.6") ".}")
   ((Ex "2.6")
    "* 这关乎" (SecRef "2.3") "中测试相等性的一般程序. 考虑由下式定义的权重函数" (func $w $DD $NN) ":"
    (MB (&= (app $w :d) (&- (&abs :d) (app $r :d))) ",")
    "其中"
    (MB (Eqs (list (app $r :nil) $1)
             (list (app $r (Pair :d_1 :d_2)) (&+ $1 (app $r :d_2)))))
    (app $r :d) "是" :d "的右脊柱的长度."
    (P (B "练习: ") "首先, 论证这个函数在" (SecRef "2.3")
       "的相等性测试程序的每次循环中都会减小. 然后找到相等性测试程序的运行时间的一个上界."))
   ((Ex "2.7")
    "证明一个值" (&in :d $DD) "的大小" (&abs :d) "可以在时间" (app $O (&abs :d)) "内计算. 提示: 修改" (SecRef "2.3")
    "中测试相等性的程序, 使得它将" :d "与自身比较, 并且每次在" :d "中找到一个新的" (Q ".") "时就将一个计数器" ($nil^ $n) "增一.")
   (H3 "参考文献")
   (P "WHILE的数据结构与Scheme和LISP的数据结构非常相似. Kent Dybvig的书 " (Cites 41)
      " 是一本好的Scheme引论. WHILE语言的语义在本质上是一种自然语义, 正如人们会在编程语言语义的引论性教材中找到的那样, "
      "例如Schmidt的书 " (Cites 158) " 或者Nielson和Nielson的书 " (Cites 136) ".")
   (P "其他一些关于可计算性和复杂度的教材使用与WHILE非常相似的语言, 但是在大多数情况下所用的数据结构是数字, 而不是树 "
      (Cites 97 164) ". 作者在哥本哈根已经在教学中使用结构化数据和结构化程序有好几年了. 将树限制于单个原子"
      :nil "的想法归功于Klaus Grue " (Cites 57) ". 同样的WHILE语言也用于文章 " (Cites 78)
      ", 其包含本书后面出现的若干结果和定义.")))
(define ch3-a
  (list
   (Ch "3" "程序作为数据对象")
   (P "在本章中, 我们关心以其他程序为数据的程序. 这要求程序是数据域的一部分; 我们在" (SecRef "3.2")
      "展示如何做到这一点. 然后我们在" (SecRef "3.3") "到" (SecRef "3.6") "研究三种以其他程序为输入的程序: 编译器, "
      "解释器, 以及特化器. 本章以" (SecRef "3.7") "中的几个简单的编译例子作结.")
   (P "一个" (Em "编译器") "是一个程序变换器, 它接受一个程序并将其翻译为一个等价的程序, 可能是用另一种语言写成的. 一个"
      (Em "解释器") "接受一个程序及其输入数据, 并返回将该程序应用于该输入的结果. 一个" (Em "程序特化器")
      "与编译器一样是一个程序变换器, 但是有两个输入. 第一个输入是一个期望两个输入" (&cm :X :Y) "的程序" :p
      ". 程序特化器的另一个输入是" :X "的一个值" :s ". 特化器的效果是构造一个期望一个输入" :Y "的新程序" :p_s
      ". 在输入" :d "上运行" :p_s "的结果应与在输入" :s "和" :d "上运行" :p "的结果相同.")
   (P "我们强调这些程序类型的原因在于, 可计算性理论中的许多证明都或显式或隐式地牵涉到构造一个解释器, 编译器, 或者特化器.")
   (P "首先我们在" (SecRef "3.1") "定义什么构成了一个编程语言.")
   (Sec "3.1" "编程语言和模拟")
   ((Definition "3.1.1")
    "一个" (Em "编程语言") :L "由以下资料构成:"
    (Ol (Li "两个集合, " :L-programs "和" :L-data ";")
        (Li "一个函数" (func (den $bull :L) :L-programs (@-> :L-data :L-data_⊥)) "."))
    "这里" (den $bull :L) "是" :L "的" (Em "语义函数") ", 它将每个" :L "-程序" (&in :p :L-programs)
    "与一个相应的部分函数" (func (den :p :L) :L-data :L-data_⊥) "联系起来."
    (P "如果" (&sube :L-programs :L-data) ", 我们从今往后将称" :L "具有" (Em "程序作为数据") ". 另外, 如果"
       (&sube (&c* :L-data :L-data) :L-data) ", 我们将称" :L "具有" (Em "配对") "."))
   (P "根据这个定义, 我们已经见过一个编程语言的例子, 即WHILE语言, 其" (&= (Data :WHILE) $DD) ", 而" (Progs :WHILE)
      "如" (ERef "定义" "2.1.3") "所述. WHILE具有配对 (" $DD "上的" (Q "cons")
      "运算符), 并且我们很快就会看到如何将WHILE程序表示为" $DD "中的值.")
   (P "更多的编程语言会在之后的章节中见到. 和WHILE的情形一样, 每当" :L "从上下文来看是清楚的时候, 我们将从记号"
      (den $bull :L) "中省去" :L ".")
   (P "设想某人有一台机器语言为" :M "的计算机. 如何才可能运行用另一种语言" :L
      "写成的程序呢? 我们将分两步回答这个问题. 首先, 我们说明语言" :M "能够模拟任意的" :L "-程序是什么意思. (实际上, 这是说" :M "至少和"
      :L "一样具有" (Em "表达力") ".) 其次, 我们将展示" :M "可以" (Em "如何") "模拟" :L ", 有两种不同的方式: 编译和解释.")
   ((Definition "3.1.2")
    "设" (&= :L-data :M-data) ". 语言" :M (Em "可以模拟") "语言" :L ", 如果对于每个" (&in :p :L-programs) "都存在一个" :M
    "-程序" :q "使得对于所有的" (&in :d :L-data) "我们有"
    (MB (&simeq (app (den :p :L) :d) (app (den :q :M) :d)) ".")
    "等价地: " :M "可以模拟" :L "当且仅当存在一个全函数" (func $f :L-programs :M-programs) "使得对于所有的" :L "-程序"
    :p "有" (&= (den :p :L) (den (app $f :p) :M)) "."
    (P "语言" :L (Em "等价于") "语言" :M ", 记作" (&equiv :L :M) ", 如果语言" :L "和语言" :M "可以互相模拟."))
   (P "这个定义表达了" :L "和" :M "可以计算相同的函数这一事实; 但是它并没有断言存在任何" (Em "构造性")
      "的方式来获得一个等价于给定" :L "-程序的" :M "-程序. 本章的剩余部分关心的是如何可计算地完成模拟, 要么通过翻译 "
      "(应用一个编译函数), 要么通过解释. 然而, 首先我们需要一种将程序视为数据对象的方式.")
   (Sec "3.2" "在" $DD "中表示WHILE程序")
   (P "我们之前给出了" (Progs :WHILE) "和" (Data :WHILE) "的句法. 设我们想要将一个WHILE程序作为输入交给另一个WHILE程序. "
      "目前这是不可能的, 仅仅是因为" (Progs :WHILE) "的元素不是" (Data :WHILE) "中的对象. 因此, 我们现在为WHILE程序给出一种"
      (Em "程序作为数据表示") ".")
   ((Definition "3.2.1")
    "令" (Code "{:=, ;, while, var, quote, cons, hd, tl, =?, nil}") "表示" $DD
    "的10个相异的元素. WHILE程序" :p "的表示" (U :p) "由" (FigRef "3.1") "中所示的映射定义: {原注: 回忆一下"
    (&= $Vars (setE (_ :V $0) (_ :V $1) $..h)) ". 虽然我们经常使用" :X "和" :Y "来表示" $Vars "的任意元素, 但是在" (U $bull)
    "的定义中, 知道所要编码的变量的下标会很方便. 我们假定没有程序包含下标高于其输出变量的变量.}"
    (MB (func (U $bull) (Progs :WHILE) (Data :WHILE)) ",")
    "其中我们使用" (SecRef "2.1.5") "到" (SecRef "2.1.6") "的列表和数字记号.")
   ((Fig "3.1" "将WHILE程序映射到其数据表示.")
    (let ((V (lambda (i) (_ :V i))) (var (lambda (i) (Lst :var i))))
      (MB (Eqs
           (list (U (Seq "read" (: (V $i) (Tt ";")) "C; write" (V $j))) (Lst (var $i) (U :C) (var $j)))
           (list (U "C;D") (Lst (Tt ";") (U :C) (U :D)))
           (list (U "while E do C") (Lst :while (U :E) (U :C)))
           (list (U (: (V $i) (Tt ":=E"))) (Lst (Tt ":=") (var $i) (U :E)))
           (list (U (V $i)) (var $i))
           (list (U :d) (Lst :quote :d))
           (list (U "cons E F") (Lst :cons (U :E) (U :F)))
           (list (U "hd E") (Lst :hd (U :E)))
           (list (U "tl E") (Lst :tl (U :E)))
           (list (U "=? E F") (Lst :=? (U :E) (U :F)))))))
   (P "例如, 如果" :X "和" :Y "分别是变量" (_ :V $1) "和" (_ :V $2) ", 那么写作"
      (CodeB "read X;
  Y := nil;
  while X do
     Y := cons (hd X) Y;
     X := tl X
write Y;")
      "的程序将会被翻译为" $DD "中的值:"
      (CodeB "(
  (var 1)
  (; (:= (var 2) (quote nil))
     (while (var 1)
       (; (:= (var 2) (cons (hd (var 1)) (var 2)))
          (:= (var 1) (tl (var 1))))))
  (var 2)
)"))
   (P "为了可读性, 书写程序时我们将继续使用原本的句法, 但是应该理解, 每当一个程序" :p "是另一个程序的输入时, "
      "我们心里所想的是相应的表示" (U :p) ".")
   (P "类似的想法也可以用于其他语言" :L ", 尽管如果" :L-data "像在古典可计算性教材中那样是自然数的集合, "
      "那么将程序编码为数据就会更难.")
   (Sec "3.3" "编译")
   (P "设我们给定了三个编程语言:"
      (Ul (Li "一个" (Em "源语言") :S ",")
          (Li "一个" (Em "目标语言") :T ", 以及")
          (Li "一个" (Em "实现语言") :L "."))
      "一个从" :S "到" :T "的编译器" (&in :comp :L-programs) "有一个输入: 一个要被编译的" (Em "源程序") (&in :p :S-programs)
      ". 用输入" :p "运行该编译器 (在一台" :L "-机器上) 必须产生另一个程序" :target ", 使得在一台" :T "-机器上运行" :target
      "与在一台" :S "-机器上运行" :p "具有相同的效果.")
   (P "如果源语言和目标语言具有相同的数据表示" (&= :S-data :T-data)
      ", 那么这最容易描述 (和完成), 因为可以简单地要求对于所有的输入" :d "有"
      (&simeq (app (den :source :S) :d) (app (den :target :T) :d)) ".")
   (SSec "3.3.1" "不改变数据表示的编译")
   ((Definition "3.3.1")
    "设"
    (Ul (Li (&= :S-data :T-data) ", 并且")
        (Li (&sube (&union :S-programs :T-programs) :L-data) ". {原注: 换言之: 语言" :S "和" :T
            "具有将程序作为" :L-data "的元素的表示.}"))
    "那么:"
    (Ol (Li "一个全函数" (func $f :L-data :L-data) "是一个从" :S "到" :T "的" (Em "编译函数") ", 当且仅当对于每个"
            (&in :p :S-programs) "有" (&in (app $f :p) :T-programs) "且" (&= (den :p :S) (den (app $f :p) :T)) ".")
        (Li "一个" :L "-程序" :comp "是一个从" :S "到" :T "的" (Em "编译器") ", 如果" (den :comp :L) "是一个编译函数.")))
   (P "注意我们谨慎地区分了编译函数和编译器, 即编译程序. 详细写出来, 一个编译函数" $f
      "满足对于所有的" (&in :p :S-programs) "和所有的" (&in :d :S-data) ":"
      (MB (&simeq (app (den :p :S) :d) (app (den (app $f :p) :T) :d)))
      "(其中两边都可以是未定义的, 见" (SecRef "A.3.3") ").")
   (P "如果语言" :T (Em "可以模拟") "语言" :S ", 那么根据定义存在一个从" :S "到" :T "的全编译函数. 另一方面, 一个"
      (Em "编译器") :comp "是一个" :L "-程序, 其意义是一个编译函数. 对于每个" (&in :p :S-programs) "和每个"
      (&in :d (&= :S-data :T-data)) ", 它必须满足"
      (MB (&simeq (app (den :p :S) :d) (app (den (app (den :comp :L) :p) :T) :d)) "."))
   (SSec "3.3.2" "TI-图")
   (P "我们使用符号"
      (CTable (Row (diagram 120 64 (:tee 4 4 :S :T :L))
                   (Lines
                    (: $= (setI :comp (: $forall (&in :p :S-programs) (Mo ",") $forall (&in :d :S-data) (Mo ".")
                                         (&simeq (app (den :p :S) :d)
                                                 (app (den (app (den :comp :L) :p) :T) :d))))))))
      "来表示用" :L "写成的从" :S "到" :T "的编译器的集合. 设我们给定了一集" :S-programs
      ", 性质未指明. 这个集合可以表示为"
      (diagram 40 62 (:progs 6 2 :S)))
   (P "如果我们还有一个用" :L "写成的从源语言" :S "到目标语言" :T "的编译器" :comp ", 那么我们就可以进行翻译, 如以下的图所描述的:"
      (diagram 420 134
               (:progs 126 4 :S) (:tee 154 32 :S :T :L) (:progs 266 4 :T)
               (:math 116 32 #:anchor "end" #:w 116 (Span "源程序" $in))
               (:math 304 32 #:anchor "start" #:w 116 (Span $ni "目标程序"))
               (:math 210 101 #:w 30 $in) (:math 210 119 #:w 80 "编译器")))
   (P "在本书中, 编译最常由非形式的构造来描述, 而如果使用这样的图, 我们可以将上面的实现语言" :L "替换为" :H
      ", 指明" (Q "人类") ". 事实上, 我们的所有编程语言翻译在原则上都可以自动化, "
      "但是达到那种细节层次更适合编程语言课程, 而不是理论课程.")
   (P "另一方面, 解释器, 以" (Em "通用程序") "之名, 将得到更加形式化的处理. 它们在复杂度理论和可计算性理论的定理中都扮演着核心角色. "
      "因为它们的结构和运行时间如此重要, 所以若干解释器将以程序的形式给出相当多的细节.")
   (SSec "3.3.3" "改变数据表示的编译")
   (P "为了比较具有不同种类的输入/输出数据的机器所做的计算, 我们定义一种方式, "
      "使得一个数据集上的 (可能是部分的) 函数可以由另一个集合上的函数来表示. 这是" (Q "交换图")
      "的概念到某些箭头表示部分函数的情形的自然推广.")
   ((Definition "3.3.2")
    "给定集合" (&cm $A $B) ", 一个从" $A "到" $B "的" (Em "编码") "是一个一对一的全函数" (func $c $A $B) ". 一个部分函数"
    (func $g $B (_ $B $bottom)) "通过编码" $c (Em "实现") "部分函数" (func $f $A (_ $A $bottom)) ", 如果对于所有的"
    (&in $a $A) ":"
    (Ol (Li (&!= (app $f $a) $bottom) "可推出" (&= (app $g (app $c $a)) (app $c (app $f $a))))
        (Li (&= (app $f $a) $bottom) "可推出" (&= (app $g (app $c $a)) $bottom))))
   (P "直觉上: 在以下的图中, 每当其最上面的箭头的一个实例" (&: $f (&\|-> $a (app $f $a)))
      "有定义时, 就存在一个相应的有定义的底部箭头的实例" (&: $g (&\|-> (app $c $a) (app $c (app $f $a))))
      ". 此外, 其最上面的箭头的任何未定义的实例" (&: $f (&\|-> $a $bottom)) "对应于底部箭头的一个未定义的实例"
      (&: $g (&\|-> (app $c $a) $bottom)) ". " $g "在" $c "的值域之外的值上的行为与这个定义无关."
      (Square $A $A $B $B $f $g $c $c))
   ((Definition "3.3.3")
    "设"
    (Ul (Li "给定了一个编码" (func $c :S-data :T-data) ", 并且")
        (Li (&sube (&union :S-programs :T-programs) :L-data) "."))
    (Ol (Li (func $f :L-data :L-data) "是一个" (Em "相对于编码" $c "的编译函数") ", 如果对于每个" (&in :p :S-programs)
            ", " (den (app $f :p) :T) "通过" $c "实现" (den :p :S) ".")
        (Li "一个" :L "-程序" :comp "是一个从" :S "到" :T "的" (Em "关于编码" $c "的编译器") ", 如果" (den :comp :L)
            "是一个相对于" $c "的编译函数.")))
   (P "这个定义的第一部分相当于以下的图的广义交换性."
      (Square :S-data :S-data :T-data :T-data (den :p :S) (den (app $f :p) :T) $c $c))
   (Sec "3.4" "解释")
   (P "设我们给定了两个编程语言:"
      (Ul (Li "一个" (Em "实现语言") :L ", 以及")
          (Li "一个" (Em "源语言") :S "."))
      :S-programs "的一个解释器" (&in :int :L-programs) "以一个序对" (Pair :p :d) "为输入, 其中" (&in :p :S-programs)
      "是一个程序, 而" (&in :d :S-data) "是其输入数据. 在一台" :L "-机器上用输入" (Pair :p :d)
      "运行该解释器, 必须产生与在一台" :S "-机器上用输入" :d "运行" :p "相同的结果. 通常, 以解释方式运行" :p
      "的时间显著大于直接运行它的时间; 之后我们会回到这个话题.")
   (SSec "3.4.1" "不改变数据表示的解释")
   ((Definition "3.4.1")
    "假定语言" :S "具有程序作为数据和配对, 并且" (&= :L-data :S-data) ". 那么:"
    (Ol (Li "一个部分函数" (func $i :L-data :L-data_⊥) "是" :S "的一个" (Em "解释函数") ", 如果对于所有的"
            (&in :p :S-programs) "和" (&in :d :S-data) ":"
            (MB (&simeq (app $i (: :p pair-dot :d)) (app (den :p :S) :d)) "."))
        (Li :L "-程序" :int "是" :L "中" :S "的一个" (Em "解释器") ", 如果" (den :int :L) "是" :S "的一个解释函数.")))
   (P "我们使用符号"
      (CTable (Row (diagram 40 62 (:ibox 6 2 :S :L))
                   (: $= (setI :int (: $forall (&cm :p :d) (Mo ".")
                                       (&simeq (app (den :p :S) :d) (app (den :int :L) (: :p pair-dot :d))))))))
      "来表示用" :L "写成的" :S "的所有解释器的集合.")
   (SSec "3.4.2" "一个解释的例子: 直线布尔程序")
   (P "在这个例子中, 一个源程序是一个命令的线性序列, 这些命令由" (Code "true") "和布尔变量" (&cm (_ :X $0) $..h (_ :X $n))
      "使用布尔运算" (Q "and") "和" (Q "not") "构建. 非形式的句法由以下文法定义:"
      (MB (Tab "left center left"
               (list (Tt "Program") $::=
                     (Seq "read" (: (_ :X $0) (Tt ";")) (_ :I $1) (_ :I $2) dots (: (_ :I $m) (Tt ";")) "write" (_ :X $0)))
               (list :I $::= (Seq (_ :X $i) ":= true"))
               (list $ $bar (Seq (_ :X $i) ":=" (_ :X $j) "and" (_ :X $k)))
               (list $ $bar (Seq (_ :X $i) ":= not" (_ :X $j)))))
      "一个程序表示可以用以下文法写成" $DD "的一个元素 (其中" (Code ":=true") ", " (Code ":=and") ", " (Code ":=not")
      "是" $DD "中相异的值). 对于" (&in $i $NN) ", 我们使用" (ERef "定义" "2.1.8") "的数字记号" ($nil^ $i) "."
      (MB (Tab "left center left"
               (list (Tt "Program") $::= (Lst (: (_ :I $1) (Tt ";")) (: (_ :I $2) (Tt ";")) dots (_ :I $m)))
               (list :I $::= (Seq "(:=true X)" $bar "(:=and X Y Z)" $bar "(:=not X Y)"))
               (list (&cm :X :Y :Z) $::= (Seq ($nil^ $0) $bar ($nil^ $1) $bar ($nil^ $2) $bar $..h)))))
   (P (FigRef "3.2") "展示了布尔程序的一个解释器. 解释: 存储"
      (&= $sigma (Upd (&\|-> (_ :X $0) :d_0) dots (&\|-> (_ :X $n) :d_n))) "将表示为一个列表" (Lst :d_0 :d_1 dots :d_n)
      ". 两个辅助函数在下一节中给出细节: " (Code "lookup") ", 给定存储和" $i "作为参数, 它找到值" (_ :d $i) "; 以及"
      (Code "update") ", 它为变量" (_ :X $i) "赋一个新的值. 运算符" (Code "and") "和" (Code "not") "已在"
      (SecRef "2.1.4") "中定义.")
   (P "该解释器首先使用" (Code "update") "将输入值" :d "绑定到变量" (_ :X $0) ", 从而初始化存储. 然后它重复地根据程序的剩余部分" :P
      "中第一条指令的形式进行分派, 并执行查找或更新以实现该语言的三种命令形式. 在" (Code "case") "命令之后, " :P
      "被重新赋值为当前指令之后的部分; 所以" :P "一直减小到空为止.")
   (P "一旦最后一个命令被执行, 就在最终的存储中查找" (_ :X $0) "的值并将其写出.")
   ((Fig "3.2" "布尔程序的一个解释器.")
    (CodeB "read PD;                 (* Input = program and value of X0     *)
P := hd PD; D := tl PD;  (* Extract program and data from PD    *)
Store := update 0 D nil; (* Initialize store: X0 equals D       *)

while P do
 { case hd P of          (* First instruction of remainder of P *)

    (:=true X)       &rArr; Store := update X true Store;

    (:=and X Y Z)    &rArr; V := (lookup Y Store) and (lookup Z Store);
                        Store :=  update X V Store;

    (:=not X Y)      &rArr; V := not (lookup Y Store);
                        Store :=  update X V Store;

  P := tl P };           (* Remove first instruction            *)

V := lookup 0 Store;
write V"))
   (P (B "用于存放和取出的辅助函数"))
   (P "设" (Lst :d_0 $..h :d_n) "是一个长度为" (&+ $n $1) "的列表, 而" :j "表示一个在0和" $n "之间的数码" $j
      ". 我们如何执行赋值" (: (Tt "X:=") (_ :d $j)) "呢? 这由以下命令序列完成, 其中变量" :J "包含数码" :j ", 而"
      (Code "Store") "包含列表" (Lst :d_0 $..h :d_n) ". 注意在执行这些命令之后, " (Code "Store") "和" :J "具有它们原来的值."
      (CodeB "T := Store;    (* X := lookup J Store *)
K := J;
while K do     (* Remove the first i elements from a copy of Store *)
  K := pred K;
  T := tl T;
X := hd T;"))
   (P "反过来, 给定一个列表" (Lst :d_0 $..h :d_n) ", 一个值" :d ", 以及一个数字" $j ", 我们如何计算更新后的列表"
      (Lst :d_0 $..h (_ :d (&- $j $1)) :d (_ :d (&+ $j $1)) $..h :d_n) "呢? 这可以由以下程序完成, 它假定列表在"
      (Code "Store") "中, 数字在" :J "中, 而值" :d "在" :V "中."
      (CodeB "T := nil;                   (* Store := update J V Store      *)
K := J;
while K do                  (* Net effect is to set           *)
  T := cons (hd Store) T;   (* T     = (dj-1 ... d0) and      *)
  Store := tl Store;        (* Store = (dj dj+1 ... dn)       *)
  K := pred K;
Store := cons V (tl Store); (* Store = (d dj+1 ... dn)        *)
while T do                  (* Replace d0 d1... dj-1 on Store *)
  Store := cons (hd T) Store;
  T := tl T;"))))
(define ch3-b
  (list
   (Sec "3.5" "组合编译器图和解释器图的方式")
   (P "像前面那样的图, 以及由若干解释器块, 编译器块, 或者其他块拼在一起的更复杂的图, 可以被认为描述了一次或多次" (Q "计算机运行")
      ". 例如, 设一个Lisp系统由一个用Sun RISC机器代码 (称其为" :M ") 写成的解释器以解释方式处理. 机器代码本身由中央处理器 (称其为"
      :C ") 处理, 所以牵涉两个层次的解释, 正如" (FigRef "3.3") "所描述的.")
   ((Fig "3.3" "具有两个解释层次的程序执行的图.")
    (diagram 40 176 (:progs 6 4 :L) (:ibox 6 60 :L :M) (:ibox 6 116 :M :C)))
   (P "假定某些语言是" (Em "可直接执行的") "; 通常是一种机器语言" :T ", 或者一种已经有编译器或解释器可用的实现语言" :L
      ". 那么, 一个由若干TI-图组成的" (Em "复合图") "被定义为是可直接执行的, 当且仅当其中每个" (Q "最底部的")
      "图都是用一种可执行的语言实现的.")
   (P "为了有意义, 一个图必须是" (Q "良形的") ", 即满足一些自然的约束:"
      (Ol (Li "所有出现在图中最底部的语言都必须是可执行的 (要么因为它们是机器语言, 要么因为已知其实现存在, 尽管没有在图中展示).")
          (Li "让我们定义语言" :L (Em "匹配") "语言" :M ", 记作" (&sqsube :L :M) ", 意思是任何" :L "-程序也是一个" :M
              "-程序, 并且具有相同的语义. 一个特殊情形: " (&sqsube :L :L) ", 也就是说, 任何语言都匹配自身.")
          (Li "第二条约束是, 任何具有以下两种形式之一的子图:"
              (diagram 400 122
                       (:progs 40 4 (Tt "S1")) (:ibox 40 60 :S :L)
                       (:progs 180 4 (Tt "S2")) (:tee 208 32 :S :T :L) (:progs 320 4 (Tt "T2")))
              "必须满足:"
              (MB (&cm (&sqsube (Tt "S1") :S) (&sqsube (Tt "S2") :S)) (Side "且") $quad (&sqsube :T (Tt "T2")) "."))))
   (Sec "3.6" "特化")
   (P "再次设我们给定了三个编程语言:"
      (Ul (Li "一个" (Em "源语言") :S ",")
          (Li "一个" (Em "目标语言") :T ", 以及")
          (Li "一个" (Em "实现语言") :L "."))
      "一个" (Em "程序特化器") "被给予一个" :S "-程序" :p "以及其输入数据的一部分" :s ". 其效果是构造一个" :T "-程序" :p_s
      ", 当给予" :p "的剩余输入" :d "时, 它产生的结果将与" :p "在给定两个输入时本会产生的结果相同. 我们保留" :S "和" :T
      "是不同语言的可能性, 尽管我们将要求" (&= :S-data :T-data) ", 即我们只考虑不改变数据表示的特化.")
   (P "因此我们可以把特化想成是一种" (Em "分阶段变换") ". 程序" :p "的计算并不是在" (Pair :s :d)
      "上一次性完成的, 而是分成两个阶段. 第一个阶段是一个程序变换, 给定" :p "和" :s ", 它产生一个特化的程序" :p_s
      "作为输出. 在第二个阶段, 程序" :p_s "以单个输入" :d "运行" -- "见" (FigRef "3.4")
      ". {原注: 记号: 数据值在椭圆中, 而程序在方框中. 特化的程序" :p_s "首先被视为数据, 然后被视为代码, 因此它被两者包围. "
      "此外, 单箭头指明程序的输入数据, 双箭头指明输出. 因此" :spec "有两个输入, 而" :p_s "只有一个; 并且" :p_s "是" :spec "的输出.} 特化的程序"
      :p_s "是正确的, 如果以" :p "的剩余输入数据的任何值" :d "来运行它, 产生的结果都与" :p "在给定" :s "和剩余输入数据" :d
      "两者时本会产生的结果相同.")
   ((Fig "3.4" "一个程序特化器.")
    (diagram 500 330
             ;subject program
             (:rect 235 10 124 44 #:rx 22)
             (:math 297 32 #:w 120 (Span "被特化程序" :p))
             (:seg 297 54 297 86 #:arrow? #t)
             ;specializer
             (:rect 241 90 112 58)
             (:math 297 109 #:w 110 "程序特化器") (:math 297 130 #:w 110 (Q :spec))
             ;stage 1
             (:rect 90 98 98 42 #:rx 21)
             (:math 139 119 #:w 96 (Span "阶段1输入" :s))
             (:seg 188 119 237 119 #:arrow? #t)
             ;double arrow
             (:seg 294 148 294 202 #:arrow? #t) (:seg 300 148 300 202 #:arrow? #t)
             ;specialized program
             (:rect 235 206 124 56) (:rect 235 206 124 56 #:rx 27)
             (:math 297 234 #:w 120 (Span "特化的程序" :p_s))
             ;stage 2
             (:rect 90 213 98 42 #:rx 21)
             (:math 139 234 #:w 96 (Span "阶段2输入" :d))
             (:seg 188 234 231 234 #:arrow? #t)
             ;output
             (:seg 359 231 384 231 #:arrow? #t) (:seg 359 237 384 237 #:arrow? #t)
             (:rect 388 213 98 42 #:rx 21)
             (:math 437 234 #:w 90 "输出")
             ;legend
             (:rect 20 290 50 22 #:rx 11) (:math 80 301 #:anchor "start" #:w 60 "= 数据")
             (:rect 160 290 50 22) (:math 220 301 #:anchor "start" #:w 60 "= 程序")))
   ((Definition "3.6.1")
    "假定" :S "具有配对, " :S "和" :T "具有程序作为数据, 并且" (&= :S-data :L-data :T-data) ". 那么:"
    (Ol (Li "一个全函数" (func $f :L-data :L-data) "是一个从" :S "到" :T "的" (Em "特化函数") ", 当且仅当对于所有的"
            (&in :p :S-programs) "和" (&in (&cm :s :d) :S-data) "有" (&in (app $f (: :p pair-dot :s)) :T-programs) "且"
            (MB (&simeq (app (den :p :S) (: :s pair-dot :d)) (app (den (app $f (: :p pair-dot :s)) :T) :d)) ".")
            "{译注: 原文此处写作" (&in :d :S-data) "和" (&in (app $f (: :p pair-dot :d)) :T-programs) ", 应为笔误.}")
        (Li :L "-程序" :spec "是一个从" :S "到" :T "的" (Em "特化器") ", 如果" (den :spec :L) "是一个特化函数. 具体来说,"
            (MB (&simeq (app (den :p :S) (: :s pair-dot :d))
                        (app (den (app (den :spec :L) (: :p pair-dot :s)) :T) :d)) "."))))
   ((Theorem "3.6.2")
    "语言" :M "可以模拟语言" :L ", 如果要么存在一个从" :L "到" :M "的编译器, 要么存在一个从" :M "到" :M
    "的特化函数并且存在一个用" :M "写成的" :L "的解释器.")
   ((proof)
    "如果存在一个用" :T "写成的从" :L "到" :M "的编译器" :comp ", 这是立即的, 因为函数" (den :comp :T) "满足"
    (ERef "定义" "3.1.2") ". 此外, 如果" :L "可以由" :M "解释, 那么根据" (ExRef "3.1") "存在一个从" :L "到" :M "的编译器.")
   (Sec "3.7" "两个简单的编译例子")
   (P "在本节中, 我们考虑WHILE的一些片段, 并借助翻译表明这些片段在某种意义上与整个语言一样具有表达力. "
      "第一小节限制一个程序可以使用的变量的数目, 第二小节限制表达式的大小.")
   (SSec "3.7.1" :I "语言: 单变量WHILE程序")
   (P :I "是与WHILE相同的语言, 只不过其程序只包含一个变量" :X ", 它也同时用于输入和输出. 任何WHILE程序都可以翻译成一个具有相同语义的"
      :I "程序.")
   ((Definition "3.7.1")
    :I "的句法由" (FigRef "3.5") "的文法给出. 程序语义如" (SecRef "2.2") "中那样.")
   ((Fig "3.5" :I "语言的句法.")
    (MB (apply Grammar
               (append
                (list (list $Expressions $ni (&cm :E :F) $::= :X $))
                (Alts :nil (Tt "cons E F") (Tt "hd E") (Tt "tl E"))
                (list (list $Commands $ni (&cm :C :D) $::= (Tt "X := E") $))
                (Alts (Tt "C; D") (Tt "while E do C"))
                (list (list $Programs $ni :P $::= (Tt "read X; C; write X") $))))))
   ((Example "3.7.2")
    "回忆一下以下反转列表的程序:"
    (CodeB "read X;
  Y := nil;
  while X do
    Y := cons (hd X) Y;
    X := tl X;
write Y")
    (P "该程序有两个变量. 为了将其转换为一个等价的单变量程序, 把两者" (Q "打包") "成一个" (Code "A=(cons X Y)")
       ". 每当我们在某个表达式中需要" :X "时, 我们取" (Code "(hd A)") ", 每当我们需要" :Y "时, 我们取" (Code "(tl A)")
       ". 每当我们希望将" :E "赋给" :X "时, 我们将" (Code "cons E (tl A)") "赋给" :A ", 每当我们希望将" :E "赋给" :Y
       "时, 我们将" (Code "cons (hd A) E") "赋给" :A ". 于是我们得到以下程序."
       (CodeB "read A;
  A := cons A nil;       (* now A = cons X Y *)
  while (hd A) do
    A := cons (hd A) (cons (hd (hd A)) (tl A));
    A := cons (tl (hd A)) (tl A);
  A:= tl A;                       (* write X *)
write A")))
   (P "对于一般的翻译, 我们将通过" (Code "cons") "把变量" (Code "X1, ..., Xn") "打包在一起, 形成一个列表"
      (Seq "(X1" dots "Xn)") ". 通过打包成平衡树而不是列表, 可以获得更高效的翻译后的程序.")
   ((Definition "3.7.3")
    "定义" (&= (: (^ :tl $0) :E) :E) "和" (&= (: (^ :tl (&+ $i $1)) :E) (: (^ :tl $i) (par0 (Seq "tl" "E"))))
    ". 给定一个具有输入变量" (Code "X1") "和输出变量" (Code "X2") "的程序" :p ", 应用定义于" (FigRef "3.6") "的变换" (U :p) ".")
   ((Proposition "3.7.4")
    (U $bull) "是一个从WHILE到" :I "的编译函数.")
   ((Fig "3.6" "从WHILE到" :I "的变换规则.")
    (MB (Eqs
         (list (U "read X1; C; write X2")
               (Lines (Seq "read A; A := cons A nil;" (: (U :C) (Tt ";")))
                      (Tt "A := hd (tl A); write A")))
         (list (U "C1 ; C2") (Seq (U "C1") ";" (U "C2")))
         (list (U "while E do C") (Seq "while" (U :E) "do" (U :C)))
         (list (U "Xi := E")
               (Lines (Seq "A := cons" (_ :T $1) (par0 (Seq $..h (par0 (Seq "cons" (_ :T $n) "nil")) $..h)))
                      (Txt "其中" (&= (_ :T $i) (U :E)) "且" (&cm (&= (_ :T $j) (U "Xj")) (&!= $j $i)))))
         (list (U "Xi") (Seq "hd" (par0 (Seq (^ :tl (&- $i $1)) :A))))
         (list (U :d) :d)
         (list (U "cons E1 E2") (Seq "cons" (U "E1") (U "E2")))
         (list (U "hd E") (Seq "hd" (U :E)))
         (list (U "tl E") (Seq "tl" (U :E)))
         (list (U "=? E1 E2") (Seq "=?" (U "E1") (U "E2"))))))
   (SSec "3.7.2" "限制于一个运算符")
   ((Definition "3.7.5")
    "如下限制WHILE程序的句法, 得到" $WHILE^1op "."
    (MB (split16
         (apply Tab "left center left"
                (list :E $::= :X)
                (map (lambda (s) (list $ $bar (Tt s))) '("d" "cons X Y" "hd X" "tl X" "=? X Y")))
         (Tab "left center left"
              (list :C $::= (Tt "X := E"))
              (list $ $bar (Tt "C1 ; C2"))
              (list $ $bar (Tt "while X do C"))
              (list :P $::= (Tt "read X; C; write Y"))))))
   (P "注意在赋值中, 表达式最多可以包含一个运算符, 而在" (Code "while")
      "循环中, 被测试的表达式必须完全不包含运算符. 语义和运行时间与WHILE程序的相同.")
   (P "任何WHILE程序" :p "都可以翻译成一个具有相同语义的" $WHILE^1op "程序. 问题在于将复杂的表达式和" (Code "while")
      "测试分解为简单的. 这可以通过引入新变量和赋值语句来系统地完成.")
   ((Example "3.7.6")
    "程序"
    (CodeB "read XY;
  X := hd XY;
  Y := tl XY;
  while (hd X) do
     Y := cons (hd X) (cons (tl Y) (hd Y));
     X := tl X ;
write Y")
    "可以翻译为:"
    (CodeB "read XY;
  X := hd XY;
  Y := tl XY;
  Z := hd X;
  while Z do
     A := hd X;
     B := tl Y;
     C := hd Y;
     D := cons B C;
     Y := cons A D;
     X := tl X;
     Z := hd X;
write Y"))
   (P "我们使用非形式的句法来陈述一般的翻译, 但是显然它可以通过之前引入的表示来表达.")
   ((Definition "3.7.7")
    "给定一个程序" :p ", 通过递归地应用" (FigRef "3.7") "中给出的规则来构造变换后的程序" (U :p) ". 变量"
    (Code "Y, Y1, Y2") "是新鲜的变量, 每次使用包含它们的规则时都重新选取.")
   ((Fig "3.7" "从WHILE到单运算符形式的变换规则.")
    (MB (Eqs
         (list (U "read X; C; write Y") (Seq "read X;" (U :C) "; write Y"))
         (list (U "C1 ; C2") (Seq (U "C1") ";" (U "C2")))
         (list (U "while E do C") (Seq (U "Y:=E") "; {while Y do" (U :C) ";" (: (U "Y:=E") (Tt "}"))))
         (list (U "Z:=Y") (Tt "Z:=Y"))
         (list (U "Z:=d") (Tt "Z:=d"))
         (list (U "Z:=cons E1 E2") (Seq (U "Y1:=E1") ";" (U "Y2:=E2") "; Z:=cons Y1 Y2"))
         (list (U "Z:=hd E") (Seq (U "Y:=E") "; Z:=hd Y"))
         (list (U "Z:=tl E") (Seq (U "Y:=E") "; Z:=tl Y"))
         (list (U "Z:= (=? E1 E2)") (Seq (U "Y1:=E1") ";" (U "Y2:=E2") "; Z:= (=? Y1 Y2)")))))
   ((Proposition "3.7.8")
    (U $bull) "是一个从WHILE到" $WHILE^1op "的编译函数.")
   ((proof) "见练习.")
   (H3 "练习")
   ((Ex "3.1")
    "展示如果给定了一个用" :L "写成的" :S "-解释器和一个" :L "-特化器, 如何能够从" :S-programs "编译到" :L-programs
    ". 陈述关于各种输入域和输出域之间关系的恰当假设.")
   ((Ex "3.2") "证明" (ERef "命题" "3.7.4") ".")
   ((Ex "3.3") "证明" (ERef "命题" "3.7.8") ".")
   ((Ex "3.4")
    "能否将任意一个WHILE程序编译成一个等价的, 只有一个变量" (Em "并且") "每个命令只有一个运算符的程序, 即能否结合"
    (ERef "命题" "3.7.8") "和" (ERef "命题" "3.7.4") "的结果?"
    (P "一个部分的回答: 解释当结合这两种编译时会发生什么. 一个完整的回答: 确立这样的编译是可能的 (通过一个构造) "
       "或者是不可能的 (通过一个证明). {原注: 提示, 以防答案是否定的: 为了表明并非" :L-programs "中的每个程序都可以由某个" :M
       "-程序模拟, 只需给出一个" (Em "性质") (app $PP:prop $f) "使得 a) " (app $PP:prop (den :p :M)) "对于所有的"
       (&in :p :M-programs) "成立, 即" $PP:prop "被可由任何" :M "-程序计算的每个函数满足; 并且 b) 展示一个" :L "-程序" :q
       "使得" (den :q :L) "不满足性质" $PP:prop ".")
    (P "这种方法需要三件事: 首先, 找到一个合适的性质" $PP:prop "; 其次, 表明它对于由任何" :M
       "-程序所计算的每个函数都成立; 第三, 找到一个" :L "-程序" :q ", 其所计算的函数不满足性质" $PP:prop ".}"))
   (H3 "参考文献")
   (P "对编译器和解释器的实践和理论研究构成了计算机科学的一个分支. 对解释器的介绍可以在 " (Cites 93)
      " 中找到. 对编译器技术的一个好的介绍可以在 " (Cites 3) " 中找到. 编译器图和解释器图归功于Bratman " (Cites 18)
      ". 如前所述, 解释, 编译, 以及特化都在可计算性理论和复杂度理论中扮演着重要的角色, 我们将在适当的时候更多地谈论所有这三类程序.")
   (P "对特化器的实践研究是计算机科学的又一个分支, 也被称为" (Em "部分求值") ", 例如见教材 " (Cites 89)
      " 或者综述文章 " (Cites 87) ".")))
(define jcc_p2 (append ch2-a ch2-b ch3-a ch3-b))
