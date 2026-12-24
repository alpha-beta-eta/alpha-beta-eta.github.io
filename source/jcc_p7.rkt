#lang racket
(provide jcc_p7)
(require "jcc_defs.rkt")
;local notation
(define (N^ k) (^ $NN k))
(define (D^ k) (^ $DD k))
(define $xn (^ (Oline $x) $n))
(define $n+1 (&+ $n $1))
(define $sF (Mi "&Fscr;"))
(define $approx (Mo "&approx;"))
(define $lam (Mo "&lambda;" #:attr* '((lspace "0") (rspace "0"))))
(define (Fn x body) (: $lam x $. body))
;the minimum operator: (Mu t body) is mu t (body), (Mu. t g) is mu t.g
(define (Mu t . body) (: $mu t (apply par0 body)))
(define (Mu. t . g) (: $mu t $. (apply : g)))
;function applied to a pair, with one pair of parentheses
(define (ApP f a b) (ap f (Pair a b)))
(define (ApT f a b c) (ap f (par0 (: a pair-dot b pair-dot c))))
(define (Map0 . x*) (bra0 (apply &cm x*)))
(define (to a b) (&\|-> a b))
(define (If c t e)
  (split4 (Rm "if") c (Rm "then") t (Rm "else") e))
(define (If2 c1 t1 c2 t2 e)
  (split4 (Rm "if") c1 (Rm "then") t1 (Rm "else if") c2 (Rm "then") t2 (Rm "else") e))
(define (g-rhs g)
  (par0 (If2 (&= $n $0) $0 (&= $n $1) (app g $1) (&+ (app g (&- $n $2)) $2))))
(define $I^ (^ :I $uarr))
(define $i^ (^ :i $uarr))
(define (den^ p) (den p $uarr))
(define $univ (It "univ"))
(define $specf (It "spec"))
(define $compose (It "compose"))
(define $init (It "init"))
(define $ins (It "ins"))
(define $nxt (It "nxt"))
(define $stp (It "stp"))
(define $zig (It "zig"))
(define $zag (It "zag"))
(define $pr (It "pr"))
(define $pr1 (_ $pr $1))
(define $kfix (Rm "kfix"))
(define $rfix (Rm "rfix"))
(define :univ (Tt "univ"))
(define :up (Tt "up"))
(define :ulm (Tt "ulm"))
(define :compose (Tt "compose"))
(define $gp (It "gp"))
(define (phi_ i) (_ $phi i))
(define (phi n i) (_^ $phi i n))
(define $smn (_^ $s $n $m))
(define $s11 (_^ $s $1 $1))
(define (Angs . x*) (ang0 (apply &cm x*)))
(define $gi (_ $g $i))
(define $gk (_ $g $k))
(define (sub^ x i) (_^ x i $prime))
(define $g_2^ (_ $g $2))
(define $g_3^ (_ $g $3))
(define (prod-form . x*) (apply &cdot x*))
(define $pk (_^ $p (&+ $k $2) (_ $v $k)))
(define $LM (func $g (Progs :L) (Progs :M)))
;inverse, primed programs
(define (Inv0 f) (^ f $-1))
(define :p^ (^ :p $prime))
(define :q^ (^ :q $prime))
;the two halves of figure 14.3; a crossbar marks the arrow that has no source program
(define (zigzag case1?)
  (define top 34)
  (define bot 90)
  (define (up x) (:seg x bot (+ x 42) top #:arrow? #t))
  (define (down x) (:seg x top (+ x 42) bot #:arrow? #t))
  (define (bar-up x) (:seg (+ x 14) 57 (+ x 28) 67))
  (define (bar-down x) (:seg (+ x 14) 67 (+ x 28) 57))
  (define label (if case1? (&= (app $f :p) (app $g :p)) (&= (app $f :p) (app (Inv0 $h) :p))))
  (define (sq x y l) (G (:rect (- x 10) (- y 10) 20 20) (:math x y #:w 20 l)))
  (define (at x y . l) (apply :math x y #:w 120 l))
  (apply diagram 480 126
         (sq 40 top :L) (sq 40 bot :M) (:seg 40 (+ top 10) 40 (- bot 13) #:arrow? #t) (at 24 62 $g)
         (sq 456 top :L) (sq 456 bot :M) (:seg 456 (- bot 10) 456 (+ top 13) #:arrow? #t) (at 472 62 $h)
         (:seg 60 top 415 top) (:seg 60 bot 415 bot)
         (if case1?
             (list (up 78) (bar-up 78) (down 120) (at 120 20 :p) (at 162 108 label)
                   (up 234) (bar-up 234) (down 276) (up 318) (down 360) (at 360 20 :p) (at 390 108 label))
             (list (down 78) (bar-down 78) (up 120) (at 162 20 :p) (at 120 108 label)
                   (down 234) (bar-down 234) (up 276) (down 318) (up 360) (at 402 20 :p) (at 360 108 label)))))
(define ch13
  (list
   (Ch "13" "基于数的可计算性理论")
   (P "人们使用一个与我们的框架非常相似的框架对部分递归函数作了广泛的研究, 只是其中函数的参数, 结果和程序描述都取自自然数集"
      (&= $NN (setE $0 $1 $2 $..h))
      ". 这个得到深入研究的领域被称为" (Em "递归函数") "或可计算性理论, 自1930年代以来由Kleene, Rogers, Church, Turing和其他人发展起来 "
      (Cites 100 155 23 170) ".")
   (P "1930年代提出了各种各样的形式化, 作为定义自然数上所有可计算部分函数的类的候选者, 而它们后来都被证明是等价的. "
      "这些候选者包括Turing机器; lambda演算 (Church); 原始递归函数定义加上极小化 (Gödel, Kleene); 递归方程组 (Gödel); "
      "以及字符串或项重写规则的系统 (Post, Markov).")
   (P "这种想法的汇流 " (Cites 51) " 引出了著名的" (Em "Church-Turing-Kleene论题") ": 一个部分函数" (func $f $NN $NNb)
      "是有效可计算的, " (Em "当且仅当") "它可由某个Turing机器计算 (因而也可在任何其他形式系统中计算).")
   (P "递归函数论的两块基石是通用函数的存在性, 以及程序特化函数 (后者以" (Em "s-m-n性质") "之名为人所知) 的存在性, 它们都是部分递归的. "
      "正如我们已经看到的, 这两个概念在计算机科学中都非常自然.")
   (P (B "Gödel数与作为数据对象的程序.") " 我们的方法与经典方法不同, 在我们的框架中程序" (Em "是") "数据值, 因而不必以自然数的形式编码. "
      "为了提供一个参照, 我们简要概述经典递归函数论的起始假设; 由于它完全基于自然数, "
      "所以必须将程序和非数值的数据结构 (例如" $n "元组) 编码为自然数.")
   (P "在" $NN "和Lisp数据结构的集合" $DD "之间可以作一个直接的类比. 在我们的框架中程序" (Em "是") $DD "的元素, "
      "于是完全避开了用往往很复杂的Gödel编号方案为每个程序指定一个数值索引来枚举程序的需要.")
   (Sec "13.1" "部分递归函数的类")
   (P "对可计算性概念的一个重要的早期形式化是" (Em "部分递归") "函数或" $mu (Em "-递归") "函数的类, "
      "它主要由Kleene定义并系统地加以研究, 不过已经隐含在Gödel更早的开创性工作之中 " (Cites 54 98 100)
      ". 这是一个纯粹数学的刻画, 几乎没有计算方面的内容: 部分递归函数被定义为包含某些初始函数, "
      "并在若干种函数运算下封闭的最小函数类. 为了完整, 也为了与可计算性理论中的其他工作相联系, "
      "我们证明这个类等价于计数器机器可计算的函数.")
   (P "本章所用的lambda记号定义于" (SecRef "A.3.8") ". 一个缩写: 我们用" $xn "代表元组"
      (&cm $x_1 $..h $x_n) "或" (tu0 $x_1 $..h $x_n) ".")
   (Sec "13.2" $mu "-递归函数")
   (P "这个类是分阶段定义的, 从一个更简单的函数类开始, 其中的函数全都是全函数.")
   (SSec "13.2.1" "原始递归函数")
   ((Definition "13.2.1")
    "函数" $g "由" $f "通过" (Em "显式变换") "得到, 如果存在" (&cm (_ $e $1) $..h (_ $e $n))
    ", 其中每个要么是" $NN "中的常量, 要么是变量" $x_i ", 使得对于所有" (∈ (^ (Oline $x) $m) $NN)
    (MB (&= (appl $g $x_1 $..h (_ $x $m)) (appl $f (_ $e $1) $..h (_ $e $n)))))
   ((Definition "13.2.2")
    "如果" (func $f (N^ $k) $NNb) ", 且对于" (&= $i (&cm $1 $..h $k)) "有" (func $gi (N^ $n) $NNb)
    ", 那么" (func $h (N^ $n) $NNb) "由" (&cm $f $g_1 $..h $gk) "通过" (Em "复合") "定义, 当且仅当对于所有" (∈ $xn $NN)
    (MB (&= (app $h $xn)
            (Choice0
             ((appl $f (app $g_1 $xn) $..h (app $gk $xn))
              (Txt "若每个&nbsp;") (&!= (app $gi $xn) $bottom))
             ($bottom (Txt "若某个&nbsp;") (&= (app $gi $xn) $bottom)))))
    "{译注: 原文将" $h "的定义域写作" (N^ $k) ", 应为笔误.}")
   ((Definition "13.2.3")
    "函数" (func $h (N^ $n+1) $NNb) "由" (func $f (N^ $n) $NNb) "和" (func $g (N^ (&+ $n $2)) $NNb)
    "通过" (Em "原始递归") "定义, 当且仅当对于所有" (∈ $xn $t $NN)
    (MB (Tab #:attr* '((columnspacing "0.3em 0.3em 1.5em")) "right center left left"
             (list (appl $h $0 $xn) $= (app $f $xn) "")
             (list (appl $h (&+ $t $1) $xn) $= (appl $g $t (appl $h $t $xn) $xn)
                   (Txt "若&nbsp;" (&!= (appl $h $t $xn) $bottom)))
             (list (appl $h (&+ $t $1) $xn) $= $bottom (Txt "否则")))))
   ((Definition "13.2.4")
    "函数" $f "是" (Em "原始递归的") ", 如果它可以由基本函数" (Fn $x $0) "和" (Fn $x (&+ $x $1))
    "通过有限次应用显式变换, 复合和原始递归得到.")
   (P "一个简单的归纳表明每个原始递归函数都是全函数. 不过, 原始递归和显式变换的运算既可以应用于全函数, 也可以应用于部分函数.")
   (SSec "13.2.2" "原始递归性与CM可计算性")
   (P "回忆" (ERef "定义" "8.6.1") ".")
   ((Theorem "13.2.5")
    (Ol (Li "函数" (Fn $x $0) "和" (Fn $x (&+ $x $1)) "是CM可计算的.")
        (Li "如果" $f "是CM可计算的, 那么由" $f "通过显式变换得到的任何函数" $g "也是CM可计算的.")
        (Li "如果" (&cm $f $g_1 $..h $gk) "是CM可计算函数, 那么它们的复合也是.")
        (Li "如果" (&cm $f $g) "是CM可计算函数, 而函数" $h "由它们通过原始递归定义, 那么" $h "也是CM可计算的."))
    "因此任何原始递归函数都是CM可计算的.")
   ((proof)
    "第1部分: 函数" (Fn $x $0) "可由唯一的命令为" (Code "X0 := 0") "的程序计算, 而" (Fn $x (&+ $x $1))
    "可由命令" (Code "X0 := X1 + 1") "计算."
    (P "第2部分: 给定计算" $f "的程序" :q ", 在其命令部分之前加上直接的代码, 将存储"
       (Map0 (to $1 $x_1) $..h (to $m (_ $x $m))) "变换为存储"
       (Map0 (to $1 (_ $e $1)) $..h (to $n (_ $e $n)))
       ". {译注: 原文此处的" $m "与" $n "写反了, 与" (ERef "定义" "13.2.1") "不符, 应为笔误.}")
    (P "第3部分: 容易. 给定计算" (&cm $f $g_1 $..h $gk) "的程序, 将计算" (app $g_1 $xn) "并存入" (Code "X1")
       "的代码, 计算" (app $g_2^ $xn) "并存入" (Code "X2") "的代码, ..., 计算" (app $gk $xn) "并存入" (Code "Xk")
       "的代码连接起来, 后面接上计算" (app $f (^ (Oline $x) $k))
       "的代码. 可能需要一些变量重命名和复制, 使得程序" $g "和" $f "的内部变量互不冲突, 也不与"
       (Code "X1") ", ..., " (Code "Xk") "冲突.")
    (P "第4部分留作" (ExRef "13.1") "."))
   (SSec "13.2.3" $mu "-递归性的定义")
   (P "在下面的表达式" (Mu $y (&= (app $f $y) $0)) "中, 算子" $mu " (读作" (Q "minimum") ") 指定了一次搜索, "
      "以找到参数值" $y "的一个值使得" (&= (app $f $y) $0) ", 也就是令给定函数" $f "的值为零.")
   ((Definition "13.2.6")
    "函数" (func $h (N^ $n) $NNb) "由" (func $g (N^ $n+1) $NN) "通过" (Em "极小化") "定义, 当且仅当对于所有" (∈ $xn $NN)
    (MB (Tab #:attr* '((columnspacing "0.3em 0.3em 1.5em")) "right center left left"
             (list (app $h $xn) $= $t (Txt "若&nbsp;" (∈ $t $NN) "&nbsp;是使得&nbsp;" (&= (appl $g $t $xn) $0) "&nbsp;的最小数"))
             (list (app $h $xn) $= $bottom (Txt "否则")))))
   (P "记号: 我们将函数" $h "简写为" (Mu $t (&= (appl $g $t $xn) $0)) ", 甚至" (Mu. $t $g) ".")
   ((Definition "13.2.7")
    "函数" $f "是" $mu (Em "-递归的") ", 如果它可以由基本函数" (Fn $x $0) "和" (Fn $x (&+ $x $1))
    "通过有限次应用显式变换, 复合, 原始递归以及应用于" (Em "全") "函数的极小化得到.")
   (P $mu "-递归函数不必是全函数. 注意" (ERef "定义" "13.2.7") "仅将极小化应用于全函数" $g ". 根据Rice定理 ("
      (SecRef "5.4") "), 从定义" $g "的程序出发, 这一性质是不可判定的, 所以" (ERef "定义" "13.2.7")
      "并没有自然地定义一个编程语言 (也见" (ExRef "13.2") ", " (ExRef "13.4") ").")
   (Sec "13.3" $mu "-递归性与CM可计算性的等价性")
   ((Lemma "13.3.1")
    "如果" (func $g (N^ $n+1) $NN) "是一个CM可计算的全函数, 那么" (Mu $t (&= (appl $g $t $xn) $0)) "是一个CM可计算函数.")
   ((proof)
    "给定计算" (appl $g $t $xn) "的程序" :p ", 下面的程序将计算" (Mu $t (&= (appl $g $t $xn) $0)) ":"
    (CodeB "read X1, ..., Xn;
   T := 0;
   R := p T X1 ... Xn;  (* Apply p to 0,1,2... until it yields 0 *)
while R do
   { T := T + 1; R := p T X1 ... Xn };
write T                 (* Write T when (if) that first happens *)"))
   ((Corollary "13.3.2")
    "每个" $mu "-递归函数" (func $f (N^ $n) $NNb) "都是CM可计算的.")
   ((Theorem "13.3.3")
    "一个函数" (func $f (N^ $n) $NNb) "是" $mu "-递归的, 当且仅当它是CM可计算的.")
   ((proof)
    (Q "仅当") "是" (ERef "推论" "13.3.2") ". 对于" (Q "当") "我们只给出一个概要, 因为它在技术上相当复杂, "
    "而且偏离了本书的要点: 使用诸如" $DD "这样的结构化数据集合会显著简化可计算性理论和复杂度理论中的许多构造. "
    "概要地说, " (Q "当") "的部分证明如下."
    (P "起点是一个计算" $f "的CM程序" :p ". 令" (&= :p (: (_ :I $1) $..h (_ :I $m))) ", 并设它有变量" (Code "X0") ", ..., " (Code "Xk")
       ", 其中" (&<= $n $k) ". 我们假定输入经由变量" (Code "X1") ", ..., " (Code "Xn") ", 而输出是" (Code "X0") "的最终值.")
    (Ol (Li "一个CM状态" (&= $s (tu0 $ell $sigma)) ", 其中"
            (&= $sigma (Map0 (to $0 (_ $v $0)) (to $1 (_ $v $1)) $..h (to $k (_ $v $k))))
            ", 由数"
            (MB (&= (Oline $s) (prod-form (^ $2 $ell) (^ $3 (_ $v $0)) (^ $5 (_ $v $1)) $..h $pk)))
            "表示, 其中" (_ $p $i) "是第" $i "个素数 (对于任何" (&> $i $0) "). {译注: 原文将" $sigma "中的" (to $1 (_ $v $1)) "写作"
            (to $1 (_ $v $0)) ", 应为笔误.}")
        (Li "证明函数"
            (&= (app $init $xn) (prod-form (^ $2 $1) (^ $3 $0) (^ $5 $x_1) $..h (_^ $p (&+ $n $2) $x_n)))
            "是原始递归的.")
        (Li "对于" (&= $ell (&cm $1 $..h $m)) ", 证明下面的单指令" (Em "存储变换函数") "是原始递归的:"
            (MB (split8 (&= (app (_ $ins $ell) (Oline $s)) (Oline (^ $s $prime))) (Txt "当且仅当")
                        (func (_ :I $ell) $s (^ $s $prime)))))
        (Li "证明下面的状态转移函数是原始递归的:"
            (MB (&= (app $nxt $s)
                    (Choice0
                     ((app (_ $ins $ell) $s) (Txt "若&nbsp;")
                                             (&= $s (prod-form (^ $2 $ell) (^ $3 (_ $v $0)) $..h)) (Txt "&nbsp;且&nbsp;") (&<= $ell $m))
                     ($0 (Txt "若&nbsp;") (&> $ell $m))))))
        (Li "证明" $t "步状态转移函数" (&= (appl $stp $t $s) (app (^ $nxt $t) $s)) " (即" $stp "是" $nxt "与自身复合" $t "次) 是原始递归的. "
            "{译注: 原文写的是" (Q (Span $stp "与自身复合" $t "次")) ", 应为笔误.}")
        (Li "显然函数" (&= (app $g $x) (Mu $t (&= (appl $stp $t $s) $0))) "是" $mu "-递归的.")
        (Li "最后, 立即可得"
            (MB (split8 (&= (app $f $x) $y) (Txt "其中")
                        (&= (appl $stp (&- (app $g $x) $1) $s)
                            (prod-form (^ $2 $ell) (^ $3 $y) $..h $pk))))
            "这是" $mu "-递归的, 因为它是一些原始递归函数与原始递归的" $stp "的复合."))
    "这类构造的细节可见 " (Cites 34 37) ".")
   (Sec "13.4" "WHILE语言的Kleene范式定理")
   (P "可以使用数据集合" $DD ", 对WHILE语言进行与" (SecRef "13.2") "平行的发展, 其中使用" $DD "的一个标准枚举"
      (&cm (_ :d $0) (_ :d $1) $..h) ", 例如" (ERef "引理" "5.7.1") "中的那个. 我们省略细节, 因为它们与上面关于CM语言的内容完全类似.")
   ((Definition "13.4.1")
    "令" (func $f (D^ $n+1) $DD) "是一个WHILE可计算的全函数. 部分函数"
    (func (Mu $t (&= (appl $f $t $xn) :true)) (D^ $n) $DDb) "定义为"
    (MB (&= (Mu $t (&= (appl $f $t $xn) :true))
            (Choice0
             ((_ :d $i) (Txt "若&nbsp;") $i (Txt "&nbsp;是使得&nbsp;") (&= (appl $f (_ :d $i) $xn) :true) (Txt "&nbsp;的最小索引"))
             ($bottom (Txt "否则")))))
    "{译注: 原文将" $f "的陪域写作" $NN ", 并将条件写作" (&= (appl $f $t $xn) :true) ", 应为笔误. 下一引理中的陪域同此.}")
   ((Lemma "13.4.2")
    "如果" (func $f (D^ $n+1) $DD) "是WHILE可计算的全函数, 那么" (Mu $t (&= (appl $f $t $xn) :true))
    "是一个WHILE可计算的部分函数.")
   ((proof)
    "给定计算" $f "的程序" :p ", 以及如" (ERef "引理" "5.7.1") "中的" (Code "start") ", " (Code "next") ", " (Code "New")
    ", 下面的程序将计算" (Mu $t (&= (appl $f $t $xn) :true)) ":"
    (CodeB "read X1, ..., Xn; start;
R := p New X1 ... Xn;
while not R do
  { next; R := p New X1 ... Xn };
write New")
    "{译注: 原文最后一行写作" (Code "write Y") ", 应为笔误.}")
   (P "下面的结果很有趣, 因为它表明" (Em "所有") "递归函数都可以用一种统一的方式表示. 直觉上, 它说的是选择要计算的函数" $f
      "相当于选择下面的常量" :p ". 此外, 对输入" :d "进行计算相当于搜索使得函数" (appl $T :p :d :c) "取值" :true "的唯一的" :c
      "; 而读出结果是通过应用一个非常简单的函数" $U "完成的.")
   (P "这本质上就是 " (Cites 100) " 中的Kleene范式定理, 但由于我们使用了结构化数据, 这一结果要更强一些.")
   ((Theorem "13.4.3")
    "存在一个全函数" (func $U $DD $DD) "和一个WHILE可计算的全函数" (appl $T :p :d :c) "使得"
    (Ol (Li "对于所有" (∈ :p :d $DD) ", 至多存在一个" (∈ :c $DD) "使得" (&= (appl $T :p :d :c) :true) ".")
        (Li "一个部分函数" (func $f $DD $DDb) "是递归的" (Em "当且仅当") "存在一个" (∈ :p $DD) "使得对于所有" (∈ :d $DD)
            (MB (&= (app $f :d) (app $U (Mu :c (&= (appl $T :p :d :c) :true)))))))
    "此外, " $U "在常数时间内是WHILE可计算的, 而" $T "在线性时间内是WHILE可计算的.")
   ((proof)
    "假定" (&cm $T $U) "是递归的, 第2部分的" (Q "当") "由" (ERef "定理" "13.2.5") "和" (ERef "定理" "13.3.3") "的WHILE版本得到."
    (P "对于" (Q "仅当") ", 我们必须找到所描述的" (&cm $T $U) ". 设对于某个程序" :p "有" (&= $f (den :p))
       " (为了记号简单, 假定只有一个参数" (&= $x $x_1) "). 不失一般性, " :p "只有一个变量" :X " (根据" (SecRef "3.7.1") ").")
    (P "回忆前面见过的针对单变量WHILE程序的通用程序" (Code "u1var") ". 由它构造一个我们称为" :q "的程序, 并定义"
       (&= (appl $T :p :d :c) (ApT (den :q) :p :d :c)) ". 想法是, " :q "会像" (Code "u1var") "那样模拟" (app (den :p) :d)
       "的计算, 但与此同时它会检查参数" :c "是其计算的一个正确的" (Q "迹") ".")
    (P "更具体地说, 考虑通用程序" (Code "u1var") "在" $r "次迭代内终止的情况. 令" (_ (Tt "Val") $i) "是" (Code "u1var") "的变量"
       (Code "Val") ", " (Code "Stk") ", " (Code "Cd") "在" (Code "u1var") "的while循环的第" $i "次迭代之前的值, 并将" (Code "u1var")
       "在输入" :d "上的" (Em "逆向迹") "定义为"
       (&= :c (Lst (_ (Tt "Val") $r) $..h (_ (Tt "Val") $1) (_ (Tt "Val") $0))) ".")
    (P "现在, 程序" :q "为:"
       (CodeB "read PDC;                       (* Input is (program.data.c)       *)
Cd    := cons (hd PDC) nil;     (* Control stack = (program.nil)   *)
Val   := hd (tl PDC);           (* The value of X                  *)
Stk   := nil;                   (* Computation stack empty         *)
Flag  := true;                  (* Trace is OK so far              *)
Trace := reverse (tl (tl PDC)); (* Computation trace               *)
while Trace &ne; nil do
{ if hd Trace &ne; Val then Flag := false;       (* Trace mismatch *)
  Trace := tl Trace;
  STEP };
if Cd &ne; nil then Flag := false;
write Flag"))
    (P "首先, 程序" :q "是终止的, 因为while循环使" (Code "Trace") "减小, 所以" $T "是一个WHILE递归函数.")
    (P "程序" :q "在输入" (par0 (: :p pair-dot :d pair-dot :c)) "上首先将" :c "的反转" (Lst (_ (Tt "Val") $0) (_ (Tt "Val") $1) $..h (_ (Tt "Val") $r))
       "存入变量" (Code "Trace") ". 然后它一步一步地模拟" :p ", 沿途检查" (Code "Trace") "是否与" (Code "u1var") "赋给" :X
       "的值一致. 如果" :p "在输入" :d "上终止, 那么" (Code "u1var") "在" (Pair :p :d) "上终止, 所以在输入"
       (par0 (: :p pair-dot :d pair-dot (Lst (_ (Tt "Val") $r) $..h (_ (Tt "Val") $1) (_ (Tt "Val") $0))))
       "上, " :q "的while循环将以" (&= (Tt "Cd") :nil) "终止. 因此" (&= (ApT (den :q) :p :d :c) :true) "且"
       (MB (&= (Mu :c (&= (appl $T :p :d :c) :true))
               (Lst (_ (Tt "Val") $r) $..h (_ (Tt "Val") $1) (_ (Tt "Val") $0)))))
    (P "此外, 如果" (&= (app (den :p) :d) $bottom) ", 那么对于所有" :c "有" (&= (appl $T :p :d :c) :false) ". 显然"
       (&!= (app (den :p) :d) $bottom) "当且仅当" (&= (appl $T :p :d :c) :true) ", 其中" :c "是" :p "在输入" :d "上的迹.")
    (P "最后, 如果我们令" (&= (app $U :c) (app (It "hd") :c)) ", 以返回" :p "赋给其变量" :X
       "的最终值, 那么定理得证. 显然这在常数时间内是可计算的; 而计算" $T "的时间与计算迹" :c "的长度成正比."))
   (H3 "练习")
   ((Ex "13.1") "证明CM可计算函数的类在原始递归下封闭.")
   ((Ex "13.2") "解释为什么用于证明" (ERef "定理" "13.3.3") "或" (ERef "引理" "13.4.2") "的构造, 在" $f "是" (Em "部分")
                "可计算函数时, 不一定能表明部分函数" (Mu. $y $f) "是递归的.")
   ((Ex "13.3") "使用" (ERef "引理" "5.7.1") "中的枚举" (&cm (_ :d $0) (_ :d $1) $..h) ", 以自然的方式将" $mu "扩展到" $DD
                "上的函数. 然后证明当" $f "是部分的WHILE可计算函数时, " (Mu. $t (&= (appl $f $t :p :d) :nil))
                "可能是不可计算的. 提示: 如果" (&= $t :true) ", 或者" (&!= $t :true) "且" (: (app (den :p) :d) $darr) ", 则令"
                (&= (appl $f $t :p :d) :true) ", 否则令其无定义.")
   ((Ex "13.4") "* 使用上一练习证明当" $f "是部分的CM可计算函数时, " (Mu. $t (&= (appl $f $t $x) $0)) "可能是不可计算的.")
   ((Ex "13.5") "* (Hilbert的选择函数.) 定义" (: $g $approx (: $epsilon $y $. (appl $f $x $y))) "成立, 如果对于所有" $x
                ", 每当存在某个" $y "使得" (&= (appl $f $x $y) $0) ", 就有" (&= (appl $f $x (app $g $x)) $0) ". 换言之, "
                (app $g $x) "产生" (: $exists $y $. (&= (appl $f $x $y) $0)) "为真的" (Em "某个") "见证, 但不一定像" (Mu $y (&= (appl $f $x $y) $0))
                "的情形那样是最小的那个."
                (P "证明如果" $f "是部分可计算的, 那么存在一个部分可计算的部分函数" $g "满足" (: $g $approx (: $epsilon $y $. (appl $f $x $y)))
                   ". 提示: 如" (ERef "定理" "5.5.1") "中那样使用交错执行 (dovetailing). {译注: 原文此处将" (appl $f $x $y) "写作" (appl $P $x $y) ", 应为笔误.}"))
   (H3 "参考文献")
   (P "关于递归函数的经典著作有Kleene, Davis和Rogers的书 " (Cites 100 33 155) ". 较新的著作包括Davis等人的一本更新的书 " (Cites 37)
      ", 以及Sommerhalder和van Westrhenen的书 " (Cites 164) ", 后者的范围与本书相似.")))
(define ch14a
  (list
   (Ch "14" "可计算性的更抽象的方法")
   (P "对于前面关于递归的处理, 人们可能会提出异议, 理由是它借助递归来解释递归的语言构造, 例如在" (SecRef "2.2") "或" (FigRef "9.1")
      " (或" (SecRef "12.1.2") ") 中. 一种非递归地处理递归的方法已经通过例子给出: " (SecRef "12.1.2") "中的" (Q "句法展开") ".")
   (P "本章从另外两种不同的非递归地处理递归的方法开始. 第一种借助泛函的不动点, 其中递归定义被看作是定义了一个从某些部分函数到其他部分函数的映射. "
      "第二种借助" (Q "自反程序") ": 归功于Kleene的" (Q "第二递归定理") ".")
   (P "它们之间的关系: 可以证明句法展开给出的语义与泛函的最小不动点相同; 并且其效果可由自反程序达成. 证明可见 " (Cites 114 155)
      ", 但超出了本书的范围.")
   (P "本章最后的部分关心的是独立于模型的可计算性方法. 既然" (SecRef "8") "的健壮性结果暗示所有计算模型都是等价的, 这便成了一个流行的现代起点. "
      "的确, 出现在本章末尾的一个结果就是Rogers同构定理: 给定任意两个编程语言" :L "和" :M " (其数据为" $NN
      "), 存在一个从" :L "-程序到" :M "-程序的可计算同构 (一个一对一的映上函数), 它不改变所计算的函数.")
   (Sec "14.1" "由语义处理递归: 泛函的不动点")
   (P "在本节中, 我们描述一种定义递归定义的函数的含义的方法, 即所谓的" (Q "不动点语义") ".")
   (P "首先是一个例子: 考虑递归定义"
      (MBN "14.1" (&= (app $f $n) (par0 (If (&= $n $0) $1 (: $n $* (app $f (&- $n $1)))))))
      "它意在定义一个函数" (func $f $NN $NNb) ". 对应于该定义的一个Pascal程序是:"
      (CodeB "function f(n:integer):integer;
begin
   if n = 0 then f := 1 else f := n * f(n - 1)
end"))
   (P "于是自然产生了这样的问题: 像" (EqRef "14.1") "这样的递归方程定义了什么样的数学函数" (func $f $NN $NNb) "?")
   (P "这个问题相当于" (Q "如何解释一个递归定义?") " 这是一个绝非平凡的问题, 因为递归函数是用其自身来定义的, 而自指的问题以制造哲学难题而声名狼藉.")
   (P "一个回答: 像" (EqRef "14.1") "这样的递归方程所定义的函数通常被取作该方程所定义的" (Em "泛函") $sF "的" (Em "最小不动点")
      ". 现在我们来定义并澄清这些术语.")
   (P (B "由递归方程定义的函数的唯一性"))
   (P "阶乘函数是唯一满足" (EqRef "14.1") "的函数. 然而, 一个方程有多于一个解也是可能发生的. 例如, 考虑方程"
      (MBN "14.2" (&= (app $g $n) (g-rhs $g)))
      "其中" (func $g $NN $NNb) ". {译注: 原文此处写作" (func $f $NN $NNb) ", 应为笔误.} 它由" (&= (app $g $n) $n)
      "满足. 另一方面, 它也由许多其他函数满足, 例如"
      (&= (app $g $n) (split4 (Rm "if") $n (Rm "even then") $n (Rm "else") (&+ $n (Mn "100"))))
      ". 原因在于: 对于" (app $g $1) "的值没有约束.")
   (P "在满足一个递归方程的所有可能的函数之中, 我们应该选取哪一个作为它的" (Q "含义") ", 即由该递归定义所定义的唯一函数? 我们希望"
      (Ul (Li (Q "含义") "总是存在;")
          (Li "它是无歧义的; 并且")
          (Li "它是一个可计算函数 (尽管或许是部分的), 只要方程中的运算本身是可计算的.")))
   (P "首先, 我们定义" (Q "函数" (func $g $NN $NNb) "满足方程" (EqRef "14.2")) "这一陈述的含义.")
   ((Definition "14.1.1")
    "函数" $g "满足" (EqRef "14.2") ", 如果" (&simeq $g (^ $g $prime))
    " {原注: 回忆" (&simeq $g (^ $g $prime)) "当且仅当对于所有" (∈ $n $NN) ", 或者" (app $g $n) "和" (app (^ $g $prime) $n)
    "都无定义 (" $bottom "), 或者二者都在" $NN "中且相等.}, 其中" (^ $g $prime) "定义为"
    (MBN "14.3" (&= (app (^ $g $prime) $n) (g-rhs $g))))
   (P "注意这个定义是非递归的, 因为" (^ $g $prime) "是用" $g "而不是用其自身来定义的. 方程" (EqRef "14.3") "定义了一个从" $g "到"
      (^ $g $prime) "的变换. 函数变换器通常称为" (Em "泛函") ", 于是可以写, 例如, " (&= (^ $g $prime) (app $sF $g)) ", 其中" $sF
      "是由" (EqRef "14.3") "定义的泛函. 在这种情况下" $sF "的类型是" (&-> (@ (&-> $NN $NNb)) (@ (&-> $NN $NNb))) ", 并定义为"
      (MB (Lines (Txt (&= (app $sF $g) (^ $g $prime)) ", 其中")
                 (&= (app (^ $g $prime) $n) (g-rhs $g)))))
   (P "举一个例子, " $sF "将函数" (&= (app $g_3^ $n) (^ $n $2)) "变换为"
      (MB (Lines (Txt (&= (app $sF $g_3^) (sub^ $g $3)) ", 其中")
                 (&= (app (sub^ $g $3) $n)
                     (par0 (If2 (&= $n $0) $0 (&= $n $1) (^ $1 $2) (&+ (^ (@ (&- $n $2)) $2) $2)))))))
   (P "因此满足方程" (EqRef "14.2") "就相当于断言" (&= $g (app $sF $g)) ". 这样的函数被称为" $sF "的一个" (Em "不动点")
      ". 因此我们的目标是选取一个满足" (&= $g (app $sF $g)) "的唯一的可计算函数" $g "作为标准解释.")
   (P "一些例子 (其中我们用" $def= "表示" (Q "根据" $g "的定义相等") "):"
      (Ol (Li "断言: " $g_1 "满足" (EqRef "14.2") ", 其中" (&def= (app $g_1 $n) $n) ". 我们通过考虑"
              (&= $n $0) ", " (&= $n $1) "和" (&> $n $1) "这几种情形来表明这一点. 首先, "
              (: (&def= (app $g_1 $0) $0) $= (par0 (split4 (Rm "if") (&= $0 $0) (Rm "then") $0 (Rm "else") $..h)))
              ". 现在设" (&= $n $1) ". 那么平凡地有"
              (MB (: (&def= (app $g_1 $1) $1) $=
                     (par0 (If2 (&= $1 $0) $0 (&= $1 $1) (app $g_1 $1) $..h))))
              "最后, 设" (&> $n $1) ". 那么"
              (MB (Lines (: (app $g_1 $n) $def= $n $= (&+ (&- $n $2) $2) $def= (&+ (app $g_1 (&- $n $2)) $2) $=)
                         (g-rhs $g_1))))
          (Li (EqRef "14.2") "也由" (&def= (app $g_2^ $n) (par0 (split4 (Rm "if") $n (Rm "even then") $n (Rm "else") $bottom)))
              "满足. 再次分情形论证, 对于" (&<= $n $1) "方程" (EqRef "14.2") "平凡地为真. 如果" (&> $n $1) "是偶数, 那么"
              (MB (Lines (: (app $g_2^ $n) $def= $n $= (&+ (&- $n $2) $2) $def= (&+ (app $g_2^ (&- $n $2)) $2) $=)
                         (g-rhs $g_2^)))
              "而如果" (&> $n $1) "是奇数, 那么"
              (MB (Lines (: (app $g_2^ $n) $def= $bottom $= (&+ $bottom $2) $def= (&+ (app $g_2^ (&- $n $2)) $2) $=)
                         (g-rhs $g_2^))))
          (Li (EqRef "14.2") "不由" (&def= (app $g_3^ $n) (^ $n $2)) "满足, 因为"
              (: $4 $= (app $g_3^ $2) $!= $2 $= (app (sub^ $g $3) $2)) ".")))
   (P (B "泛函的不动点.") " 在所有可能的不动点之中, 总会有一个是" (Em "最少定义的") -- "即满足" (&simeq $g (app $sF $g))
      "但对于尽可能多的" $n "值有" (&= (app $g $n) $bottom) "的那一个. 它自然地被称为" $sF "的" (Em "最小不动点") ".")
   (P "终于得到了我们的标准解释: 递归方程" (&= $f (app $sF $f)) "的效果是将" $f "定义为" $sF "的" (Em "最小不动点") ".")
   (P (B "例子.") " 方程" (EqRef "14.1") "的最小不动点是其唯一的不动点: " (&= (app $f $n) (&fact $n)) ". 关于" $g "的方程的最小不动点是函数:"
      (MB (&= (app $g $n) (split4 (Rm "if") $n (Rm "is odd then") $bottom (Rm "else") $n)))
      "对应于" $f "和" $g "的递归方程的自然的Pascal程序恰好具有这些解. 所以传统的Pascal实现是正确的, 因为它计算这些方程的最小不动点. "
      "如何计算最小不动点呢? 我们从数值分析中的一个类比开始.")
   (P (B "一阶方程的不动点.") " 考虑一个形如" (&= $x (app $h $x)) "的方程, 其中" $x "在实数上变化, 例如"
      (MB (&= $x (&- (Mn "0.5") (^ $x $2))))
      "其中" (&= (app $h $x) (&- (Mn "0.5") (^ $x $2))) ". 这样的方程通常可以由" (Em "不动点迭代") "求解: 解是序列"
      (&cm (_ $x $0) (app $h (_ $x $0)) (app $h (app $h (_ $x $0))) $..h) "的极限 (如果存在), 其中" (_ $x $0) "是对" $x
      "的初始近似. 如果" (&= (_ $x $0) $0) ", 我们得到"
      (MB (&cm (&= (_ $x $0) $0)
               (&= $x_1 (app $h (_ $x $0)) (&- (Mn ".5") (_^ $x $0 $2)))
               (&= (_ $x $2) (app $h $x_1) (&- (Mn ".5") (_^ $x $1 $2)))
               $..h))
      "求值, 我们得到"
      (MB (&cm (&= (_ $x $0) $0) (&= $x_1 (Mn ".5")) (&= (_ $x $2) (Mn ".25")) (&= (_ $x $3) (Mn ".4375")) (&= (_ $x $4) (Mn ".3086")) $..h))
      "其极限为解" (&= $x (: (Mn "0.366") $..h) (&/ (@ (&+ $-1 (Msqrt $3))) $2))
      ". {译注: 原文将" (_ $x $4) "也写作" (_ $x $3) ", 应为笔误.}")
   (P "关于" $h "的简单条件保证了收敛, 即序列" (&cm (_ $x $0) (app $h (_ $x $0)) (app $h (app $h (_ $x $0))) $..h) "的极限存在. 这种"
      (Em "不动点迭代") "的方法在数值分析中被广泛使用, 例如用于求解矩阵方程.")
   (P (B "计算泛函的最小不动点"))
   (P "类似地, 最小不动点可以作为函数的无穷序列" (&= (&cm $f_0 $f_1 (_ $f $2) $..h) (&cm $f_0 (app $sF $f_0) (app $sF (app $sF $f_0)) $..h))
      "的极限得到, 其中"
      (MB (split8 (&= (app $f_0 $n) $bottom) (Txt "对于所有") (&= $n (&cm $0 $1 $2 $..h))))
      "使用这一方案, 我们可以验证方程"
      (MB (&= (app $f $n) (par0 (If (&= $n $0) $1 (: $n $* (app $f (&- $n $1)))))))
      "的最小不动点是" (&= (app $f $n) (&fact $n)) ". 其计算见下表. 该方案每次构造一行, 其中" $f_0 "如上所给. 关于" (_ $f (&+ $i $1))
      "的那一行由前一行通过"
      (MB (&= (app (_ $f (&+ $i $1)) $n) (app (app $sF (_ $f $i)) $n)
              (par0 (If (&= $n $0) $1 (: $n $* (app (_ $f $i) (&- $n $1)))))))
      "构造. {译注: 原文中间的项写作" (app $sF (_ $f $i)) ", 漏掉了参数" $n ".}")
   (CTable #:attr* '((border "1") (cellpadding "5"))
           (Row $i (_ $f $i) (&= $n $0) (&= $n $1) (&= $n $2) (&= $n $3) (&= $n $4) (&cm (&= $n $5) $..h))
           (Row $0 $f_0 $bottom $bottom $bottom $bottom $bottom (&cm $bottom $..h))
           (Row $1 $f_1 $1 $bottom $bottom $bottom $bottom (&cm $bottom $..h))
           (Row $2 (_ $f $2) $1 $1 $bottom $bottom $bottom (&cm $bottom $..h))
           (Row $3 (_ $f $3) $1 $1 $2 $bottom $bottom (&cm $bottom $..h))
           (Row $4 (_ $f $4) $1 $1 $2 $6 $bottom (&cm $bottom $..h))
           (Tr (Td #:attr* '((colspan "8") (style "text-align: center")) $..v))
           (Row $inf $f $1 $1 $2 $6 (Mn "24") (&cm (Mn "120") $..h)))
   (P (B "评注.")
      (Ol (Li "函数" $f_0 "是对" $sF "的最小不动点的初始的 (而且非常差的) 近似, 而" (&cm $f_1 (_ $f $2) $..h) "是逐次更好的近似.")
          (Li "单个的函数" (_ $f $i) "很可能" (Em "不") "是不动点 (表中的那些就不是). 但" (&cm $f_0 $f_1 (_ $f $2) $..h)
              "的极限将总是存在, 并且将总是" $sF "的最小不动点.")
          (Li "更精确地说, 对于所有" $i "有" (&sqsube (_ $f $i) (_ $f (&+ $i $1))) ", 其中" (&sqsube $f $g) "当且仅当对于所有" (∈ $x $NN)
              ", 或者" (&= (app $f $x) $bottom) ", 或者" (∈ (&= (app $f $x) (app $g $x)) $NN) ". 极限是 (关于偏序" (Mi "&sqsube;")
              ") 使得对于所有" $i "有" (&sqsube (_ $f $i) $f) "的最小函数" $f ".")
          (Li "这一方案在原则上以及作为定义是行得通的, 但对于实际的实现, 人们会使用更高效的方法来计算相同的值. 例如, 只需计算最终答案所需要的那些"
              (app $f $x) "的值.")))
   (P (B "理论基础.") " 将这一非形式的讨论置于坚实的基础之上需要一些数学" (Q "机制") ", 例如 " (Cites 114 158) " 中所呈现的. 那里表明, 只要泛函" $sF
      "是" (Q "连续") "的 (其意义不同于分析中的连续), 最小不动点就总是存在, 并且上面的序列" (&cm $f_0 $f_1 (_ $f $2) $..h)
      "总是收敛到它. 幸运的是, 人们使用变量, 常量, 测试, 函数调用以及连续的基本函数 (例如+, *和" (Q "if-then-else")
      ") 所能写出的任何递归函数定义都定义了一个连续的泛函.")
   (P (B "相互递归.") " 很容易推广这一方法, 为由相互递归定义的一集函数赋予含义, 即计算部分函数集合的笛卡尔积上的泛函的最小不动点. "
      "(在Scott的domain理论中, 这被扩展到各种其他的" (Q "domain构造子") ", 见 " (Cites 158) ".) 举一个例子, "
      (MB (Tab "right center left"
               (list (app $f $n) $= (par0 (If (&= $n $0) (It "true") (app $g (&- $n $1)))))
               (list (app $g $n) $= (par0 (If (&= $n $0) (It "false") (app $f (&- $n $1)))))))
      "定义了函数" (func (&cm $f $g) $NN $BB) ", 使得对于偶数" $n "有" (&= (app $f $n) (It "true")) ", 对于奇数" $n "有" (&= (app $f $n) (It "false"))
      ", 而对于偶数" $n "有" (&= (app $g $n) (It "false")) ", 对于奇数" $n "有" (&= (app $g $n) (It "true")) ".")
   (Sec "14.2" "由句法处理递归: Kleene和Rogers的递归定理")
   (SSec "14.2.1" "定理和一些应用")
   (P "Kleene的" (Em "第二递归定理") " " (Cites 100) " 本质上保证了由自指的或" (Q "自反") "的算法所定义的函数的可计算性. 有了这种能力, "
      "就可以将递归作为一种特殊情形来模拟, 而不必将其作为内置的语言构造. 因此该定理给出了为递归语言构造赋予含义的另一种方法. "
      "递归定理在递归函数论, 独立于机器的计算复杂度和学习理论中有许多应用 " (Cites 14 19)
      ". 它对于任何计算所有部分递归函数, 使得s-m-n定理成立且存在通用程序的编程语言都有效. 这样的语言被称为部分递归函数的一个"
      (Q "可接受枚举") " (Rogers " (Cites 155) "), 本章后面将讨论它.")
   (P "我们首先证明递归定理对于" :I "语言的一个扩展成立. 证明是直接的, 并且产生的程序比传统构造 " (Cites 100 155)
      " 所给出的高效得多. 在" (SecRef "14.3") "中将表明它对于所有可接受枚举都成立, 因而对于所有合理的编程语言都成立.")
   (P "首先是一些提供动机的讨论.")
   (P (B "定理及其应用"))
   (P "对于一个尚未指定的语言" :L ", Kleene版本的递归定理可以陈述如下. 证明将在后面给出, 届时我们还将讨论其存在性得到证明的那些程序的效率.")
   ((Theorem "14.2.1")
    "(Kleene第二递归定理.) 对于任何" :L "-程序" :p ", 存在一个" :L "-程序" :q "使得对于所有输入" (∈ :d (Data :L)) "有"
    (MB (&= (app (den :q) :d) (ApP (den :p) :q :d))))
   (P "典型地, " :p "的第一个输入是一个程序, " :p "可以按照它认为合适的方式将其应用于各种参数, 对其变换, 计时, 或作其他处理. 该定理实际上说" :p "可以将" :q
      "视为" (Em "它自己的文本") ", 从而允许自指的程序.")
   (P "Rogers有这个定理的另一个版本, 它给出了对于某些应用更为方便的另一种观点. 它本质上说每个可计算的全程序变换都有一个"
      (Q "句法不动点") ": 一个含义在该变换下不变的程序" :p ".")
   ((Theorem "14.2.2")
    "(Rogers递归定理.) 对于任何可计算的全函数" (func $f (Data :L) (Data :L)) ", 存在一个程序" :q "使得在" (Data :L) "中的所有输入上"
    (MB (&simeq (den :q) (den (app $f :q)))))
   (P "第一个应用是证明存在这样一个程序" :q ", 无论输入是什么, 它都产生自己的文本作为输出" -- "这是一个受人喜爱的 (且非平凡的) 编程入门练习.")
   (P (B "例子1:") " " (Em "一个自复制程序, 使用Kleene的定理.") " 令程序" :p "对于所有" (&cm :r :d) "满足" (&= (ApP (den :p) :r :d) :r)
      ". 令" :q "是由" (ERef "定理" "14.2.1") "给出的程序, 我们有"
      (MB (&= (app (den :q) :d) (ApP (den :p) :q :d) :q)))
   (P (B "例子2:") " " (Em "一个自复制程序, 使用Rogers的版本.") " 令显然可计算的函数" $f " (非形式地) 定义为"
      (MB (split8 (&= (app $f :p) (Txt "程序")) (Tt "\"read X; Y := p; write Y\"")))
      "显然" (&simeq (den :q) (den (app $f :q))) "蕴涵" (&= (app (den :q) :d) (app (den (app $f :q)) :d) :q) ", 正如所需.")
   (P (B "例子3:") " " (Em "递归的消除, 使用Kleene的版本.") " 令" (&= :L :I) ". 考虑可计算的全函数" (func (den :p) $DD $DD) ", 其定义为"
      (MB (&= (ApP (den :p) :q :x)
              (bra0 (split4 (Tt "if") (&= :x :0) (Tt "then") :1 (Tt "else") (: :x (Mo "*") (app (den :q) (Tt "tl x")))))))
      "其中假定" :x "是一个数码" (^ :nil $n) ", 如" (SecRef "2.1.6") "中那样. 对" :q "的调用可以编程为调用"
      (app (den :i) (Pair :q (par0 (Tt "tl x")))) ", 其中" :i "是针对" :I "-程序的通用程序. 根据" (ERef "定理" "14.2.1") ", 存在一个"
      (Q "不动点") "程序" :e "具有性质"
      (MB (Tab "right center left"
               (list (app (den :e) :x) $= (ApP (den :p) :e :x))
               (list "" $= (bra0 (split4 (Tt "if") (&= :x :0) (Tt "then") :1 (Tt "else") (&cdot :x (app (den :i) (Pair :e (par0 (&- :x :1))))))))
               (list "" $= (bra0 (split4 (Tt "if") (&= :x :0) (Tt "then") :1 (Tt "else") (&cdot :x (app (den :e) (&- :x :1))))))))
      "因此, 并未显式使用递归而找到的" :e "就是阶乘函数. 更一般地, Kleene的定理蕴涵任何可接受的编程系统都" (Q "在递归下封闭") ".")
   (P "其他例子, 包括涉及计算时间的Blum加速定理, 出现于" (SecRef "20") ".")
   (SSec "14.2.2" :I "的一个自反扩展的证明")
   (P "我们对于递归定理的最初证明是间接的, 只适用于扩展了" :I "的一个" (Q "自反") "的编程语言.")
   (P "令" $I^ "是语言" :I "的一个扩展, 其句法如" (FigRef "14.1") "所示. 这是一种抽象句法; 如" (SecRef "4.2") "中那样将"
      (Code "*") "和" (Code "univ") "编码为由" :nil "构造的树, 就得到一种具体句法.")
   (P "非形式语义: 表达式" (Code "*") "的值是当前正在执行的程序的文本. 表达式" (Code "univ(E, F)") "的值是" (app (den :e) :f)
      "的值, 其中" :e "是" :E "的值, " :f "是" :F "的值. 用文字来说: 对" :E "的求值预期产生一个程序文本. 然后以" :F
      "的值作为输入运行这个程序, 而这次运行的结果就是" (Code "univ(E, F)") "的值. 更形式化一些:")
   ((Definition "14.2.3")
    $I^ "语言有" (&sub (Progs $I^) $DD) ", 而" (Progs $I^) "是将由" (FigRef "14.1") "的文法所生成的程序唯一地编码为" $DD
    "的元素的结果. 其语义函数定义为:"
    (MB (&= (app (den^ :p) :v) (ApP (den $i^ :I) :p :v)))
    "其中" $i^ "是" (SecRef "4.2") "中" :I "的自解释器, 修改之处是将" (Code "STEP") "宏替换为" (FigRef "14.2") "中的扩展.")
   ((Fig "14.1" $I^ "语言的抽象句法.")
    (MB (Tab #:attr* '((columnspacing "0.8em 0.8em 0.8em 0.8em")) "left center left center left"
             (list (Tt "Expressions") $ni (&cm :E :F) $::= :X)
             (list "" "" "" $\| (split4 :nil $\| (Tt "cons E F") $\| (Tt "hd E") $\| (Tt "tl E")))
             (list "" "" "" $\| (Tt "*"))
             (list "" "" "" $\| (Tt "univ(E1, E2)"))
             (list (Tt "Commands") $ni (&cm :C :D) $::= (split4 (Tt "X := E") $\| (Tt "C ; D") $\| (Tt "while E do C")))
             (list (Tt "Programs") $ni :P $::= (Tt "read X; C; write X")))))
   (P "注意" $i^ "是一个" :I "-程序; 因此任何" $I^ "-程序都可以被高效地编译为" :I ". {译注: 原文此处将" (Q $I^ "-程序") "写作" (Q $i^ "-程序") ", 应为笔误.}")
   (P "解释器" $i^ "如何工作: 在解释过程中, 被解释的程序在" :i "的变量" :P "中总是可用的. 其值就是为" (Code "*")
      "计算出的值, 正如在" (Code "case") "语句的第一个新的部分中所见. 对于其余部分, 回忆" (SecRef "4.1.1") "中表达式求值和命令执行的不变量.")
   (P "对表达式" (Code "univ(E1, E2)") "的处理是首先保存变量" :X "的当前值" (Code "Vl") ", 然后对" (Code "E1") "和" (Code "E2")
      "求值. 这是由将" (Code "E1") ", " (Code "E2") "和" (Code "douniv") "压入控制栈" (Code "Cd") "的那个case部分完成的. 一旦得到它们的值"
      (Code "V1") ", " (Code "V2") " (在计算栈" (Code "St") "上是逆序的), " (Code "Cd") "以" (Code "douniv") "开头的情形就适用了. 它将"
      (Code "Vl") "替换为" (Code "V2") ", 并将" (Code "V1") "压入" (Code "Cd") ". 根据" (SecRef "4.1.1")
      "的命令执行不变量, 这将实现程序" (Code "V1") "在输入" (Code "V2") "上的执行. 一旦这完成了, 程序运行的结果就存储在变量" (Code "Vl") "中. "
      (Code "Cd") "以" (Code "clean") "开头的情形通过以下方式重新建立表达式不变量: 将" (Code "Vl") "压入" (Code "St") "; 将" (Code "Vl")
      "重置为它先前的值 (保存在" (Code "Cd") "上); 并继续执行程序的其余部分.")
   (P (Em "评注") ": 在一个" :I "-程序上运行解释器" $i^ "会比直接运行同一个" :I "-程序慢. 然而, 代价只是额外一层解释的开销" -- "并不令人望而却步, 即便对于使用"
      (Code "*") "和" (Code "univ") "的程序也是如此. 要点在于, 调用" (Code "univ") "并不引起新的一层解释, 而只是通过用栈模拟递归调用, 继续使用当前解释器的设施. "
      "因此避免了" (SecRef "6.2") "中提到的解释开销的相乘.")
   ((Fig "14.2" (Code "STEP") "宏的自反扩展.")
    (CodeB "    case Cd, St of
...
((hd E).Cd),       St           &rArr;  Cd:= cons* E dohd Cd;
(dohd.Cd),         (T.St)       &rArr;  St:= cons (hd T) St;
...
((*).Cd),          St           &rArr;  St:= cons P St;
((univ E1 E2).Cd), St           &rArr;  Cd:= cons* E1 E2 douniv Cd;
(douniv.Cd),       (V2.(V1.St)) &rArr;  Cd:= cons* V1 clean Vl Cd; Vl:= V2;
(clean.Old.Cd),    St           &rArr;  St:= cons Vl St; Vl:= Old;
...
((; C1 C2).Cd),    St           &rArr;  Cd:= cons* C1 C2 Cd;
..."))
   (P "现在我们直接用" $I^ "来编写上面的两个例子.")
   (P (B "例子1:") " 一个自复制程序. 令" :q "是下面的程序, 以抽象句法的形式给出:"
      (CodeB "read X;
X := *;
write X")
      "在任何输入上运行这个程序都会产生" :q "作为输出.")
   (P (B "例子2:") " 非递归的命令式语言中的递归计算. 阶乘函数由下面的" $I^ "-程序计算:"
      (CodeB "read x;
if x = 0
then Answer := 1
else { Temp := x - 1; Answer := x &middot; univ(*, Temp) };
write Answer"))
   ((Theorem "14.2.4") "Kleene和Rogers的递归定理对于" (&= :L $I^) "成立.")
   ((proof)
    "Kleene的定理: 对于任意的" $I^ "-程序" (&= :p (Tt "read X; C; write Y")) ", 令" :q "是下面的" $I^ "-程序:"
    (CodeB "read D;
X := cons * D;
C;
write Y")
    "对于任何" (∈ :d $DD) ", " :q "首先将" (Pair :q :d) "赋给" :X ", 然后写出" (&= (ApP (den^ :p) :q :d) (app (den^ :q) :d)) "."
    (P "Rogers的定理: 给定满足" (&= $f (den^ :p)) "的" $I^ "-程序" :p ", 令" :q "是" $I^ "-程序:"
       (CodeB "read D;
Tem := p *;
Y := univ(Tem, D);
write Y")
       "对于任何" (∈ :d $DD) ", " (&= (app (den^ :q) :d) (app (den^ :r) :d)) ", 其中" (&= :r (app (den^ :p) :q) (app $f :q)) ". 因此"
       (&= (den^ :q) (den^ (app $f :q))) "."))))
(define ch14b
  (list
   (Sec "14.3" "一种独立于模型的可计算性方法")
   (P "Turing机器可计算性通常以如下方式数学地表达: 从所有Turing机器的一个标准枚举" (&cm (_ :p $0) (_ :p $1) (_ :p $2) $..h)
      "开始. 令" (_ :p $i) "是列表中的第" $i "个Turing机器, 对于每个" (&>= $i $0) "可以将" (func (phi_ $i) $NN $NNb) "定义为" (_ :p $i)
      "所计算的部分函数.")
   (P "如果我们将第" $i "个Turing机器与其数值索引" $i "等同起来 (" $i "通常称为该Turing机器" (Q "程序") "的" (Em "Gödel数")
      "), 那么它与本书框架的相似之处就是立即的. 于是该枚举定义了一个编程语言, 其数据域为" $NN ", 语义函数为"
      (func (den (Mi "_") :TM) $NN (@ (&-> $NN $NNb))) ", 其中" (&= (app (den $i :TM) :d) (app (phi_ $i) :d))
      ". 通过将" $n "元部分函数" (func (phi $n $i) (N^ $n) $NNb) "定义为"
      (MB (&= (appl (phi $n $i) $x_1 $..h $x_n) (app (phi_ $i) (Angs $x_1 $..h $x_n))))
      "可以将其扩展到多参数函数, 其中" (Angs (Mi "_") $..h (Mi "_")) "是一个可计算的一对一的全" (Q "元组函数") ", 它为每个自然数的" $n
      "元组指定一个唯一的自然数. 当参数的个数从上下文来看是清楚的时候, 就省略" (phi $n $i) "的上标.")
   (P "二元组函数或配对函数的一个例子是" (&= (Angs $x $y) (&cdot (^ $2 $x) (^ $3 $y))) ", 已见于" (FigRef "8.4")
      ". 实际上, 配对就足够了, 因为元组可以由重复配对形成: 将" (Angs $x_1 (_ $x $2) $..h $x_n) "定义为"
      (Angs $x_1 (Angs (_ $x $2) (: $..h (Angs (_ $x (&- $n $1)) $x_n) $..h))) ".")
   (P "较为晚近的递归函数论, 例如Rogers " (Cites 155) " 所表述的, 甚至从更抽象的地方开始: 不是从程序的枚举" (&cm (_ :p $0) (_ :p $1) (_ :p $2) $..h)
      "开始, 而是直接假定对于每个" (&>= $i $0) "都给定了一个部分函数" (func (phi_ $i) $NN $NNb) ". 因此起点是一元部分递归函数的一个枚举"
      (&cm (phi_ $0) (phi_ $1) (phi_ $2) $..h) ", 要求其满足某些自然的条件. 下面给出的定义抓住了足以发展可计算性理论的那些性质, 而这种发展完全独立于任何特定的计算模型.")
   (P "其根本的主题是尽可能避免程序的显式构造, 所以根本没有程序的形式定义; 程序仅仅是这个标准枚举中的一个" (Em "索引") ". "
      "人们使用非形式的算法概要, 并随意诉诸Church-Turing论题, 来确立可计算性.")
   (P "这种方法强调用数和数学函数表达的" (Em "外延性质") ", 而不是程序的" (Em "内涵") "性质, 例如程序的外观, 时间效率或存储消耗.")
   (P "不过, 我们的目标有些不同, 这部分是因为我们从计算机科学出发, 其中程序的确切本质及其内涵性质是主要关心的事情. "
      "比起探索不可计算性的外围区域, 我们对于用程序高效地解决问题更感兴趣. 尽管如此, 这两种观点之间的相互作用是迷人的, 非常值得研究, "
      "因为外延的观点关注所要解决的问题" (Em "是什么") " (计算函数, 判定集合的成员资格, 等等), 而内涵的观点关注" (Em "如何")
      "由以可测量的时间和存储使用量运行的具体程序解决它们. 另一种描述方式是问题" (Em "规约") "与借助程序的问题" (Em "求解") "之间的区别.")
   (SSec "14.3.1" "递归函数的可接受枚举")
   (P "在下面的定义中, 一个" $n "元函数" (func $f (N^ $n) $NNb) "被认为是有效可计算的, 当且仅当对于某个有效可计算的全元组函数"
      (Angs $x_1 (_ $x $2) $..h $x_n) ", 存在一个一元的有效可计算的" (func $g $NN $NNb) "使得对于任何" (∈ $x_1 $..h $x_n $NN)
      (MB (&= (appl $f $x_1 $..h $x_n) (app $g (Angs $x_1 (_ $x $2) $..h $x_n)))))
   (P "为了简洁, 我们也会写" (: $x pair-dot $y) "来代替" (Angs $x $y) ". 此后, 当一个在" $NN "上变化的值显然指代一个用作程序的索引时, 我们将其写成打字机字体, 例如"
      :p ", 否则写成数学风格, 例如" $p ".")
   ((Definition "14.3.1")
    "部分递归函数的一个序列" (&cm (phi_ $0) (phi_ $1) (phi_ $2) $..h) "被定义为一个" (Em "可接受枚举") " " (Cites 155) ", 如果它满足以下条件:"
    (Ol (Li (Em "Turing完全性") ": 对于任何有效可计算的部分函数" (func $f $NN $NNb) ", 存在一个索引" (∈ :p $NN) "使得" (&= (phi_ :p) $f) ".")
        (Li (Em "通用函数性质") ": " (Em "通用函数") (func $univ (&c* $NN $NN) $NNb) "是可计算的, 其中对于任何" (∈ :p $x $NN) "有"
            (&= (appl $univ :p $x) (app (phi_ :p) $x)) ".")
        (Li (Em "s-m-n函数性质") ": 对于任何自然数" (&cm $m $n) ", 存在一个可计算的全函数" (func $smn (N^ (&+ $m $1)) $NN)
            "使得对于任何索引" (∈ :p $NN) "和任何输入" (∈ (tu0 $x_1 $..h (_ $x $m) (_ $y $1) $..h (_ $y $n)) (N^ (&+ $m $n)))
            (MB (&= (appl (phi (&+ $m $n) :p) $x_1 $..h (_ $x $m) (_ $y $1) $..h (_ $y $n))
                    (appl (phi $n (appl $smn :p $x_1 $..h (_ $x $m))) (_ $y $1) $..h (_ $y $n)))))))
   (P "这些性质对应于相当熟悉的编程概念. 完全性说的是该语言是" (Q "Turing强大") "的, 因而根据Church-Turing论题至少与任何其他计算形式系统一样强.")
   (P "根据完全性性质, 必然存在一个索引" (∈ :up $NN) "使得对于任何" (∈ :p :x $NN) "有" (&= (ApP (den :up) :p :x) (appl $univ :p :x))
      ". 根据通用函数性质, 程序" :up "是一个" (Em "通用程序") ", 使得对于任何索引" (∈ :p $NN) "和所有" (∈ :x $NN) "有"
      (&= (appl (phi_ :up) :p :x) (appl $univ :p :x) (app (phi_ :p) :x)) ". 而这可以重新表达为" (&= (ApP (den :up) :p :x) (app (den :p) :x))
      ", 所以" :up "是如" (ERef "定义" "3.4.1") "中那样的自解释器.")
   (P "最后, s-m-n函数性质断言了程序特化 (也称为部分求值) 的可能性. 为了看出这一点, 令" (&= $m $n $1) ". 既然" $s11
      "是可计算的, 根据性质1必然存在一个计算它的程序" :spec ", 所以" (&= $s11 (den :spec)) ". 省略一些下标和上标之后, 上面最后的方程变成:"
      (MB (&= (appl (phi_ :p) :x :y) (app (phi_ (appl (phi_ :spec) :p :x)) :y)))
      "它可以重新表达为" (&= (ApP (den :p) :x :y) (app (den (ApP (den :spec) :p :x)) :y)) ", 与" (ERef "定义" "3.6.1") "相同. 此外, 使用配对函数, 一个"
      (&+ $m $n) "元函数可以通过一系列单参数的特化, 对于其前" $m "个参数进行特化.")
   (P "显然我们迄今为止研究过的任何语言都可以通过适当地为其程序编号, 用来定义一个可接受的函数枚举.")
   ((Theorem "14.3.2") "语言" :I "定义了一个可接受枚举.")
   ((proof)
    "令" (&cm (_ :d $0) (_ :d $1) $..h) "如" (ERef "引理" "5.7.1") "中那样枚举" $DD ", 并定义" (func (phi_ $i) $NN $NNb) "为"
    (MB (split8 (&= (app (phi_ $i) $n) $m) (Txt "若") (&= (app (den (_ :d $i) :I) (^ :nil $n)) (^ :nil $m)) (Txt "否则") $bottom))
    "根据Church-Turing论题, 将" $i "映到" (_ :d $i) "以及反过来的函数显然都是可计算的.")
   (P "使用这种方法的一个简单结果是, " (Em "符号函数复合") "在任何定义了可接受枚举的语言中都是可能的. 这推广了" (ERef "定理" "13.2.5")
      "的结果, 即符号函数复合可以对CM程序进行.")
   ((Theorem "14.3.3")
    "给定任何可接受枚举" $phi ", 存在一个全递归函数" (func $compose (N^ $2) $NN) "使得对于任何索引" (&cm :p :q) "和" (∈ $x $NN)
    (MB (&= (app (phi_ (appl $compose :p :q)) $x) (app (phi_ :p) (app (phi_ :q) $x)))))
   ((proof)
    "根据Church-Turing论题, 函数" (app (phi_ $i) (app (phi_ $j) $x)) "是可计算的; 我们的任务是用一种" (Em "统一的") "方法为它找到一个索引. 首先, 将" $f "定义为"
    (MB (&= (appl $f :p :q $x) (app (phi_ :p) (app (phi_ :q) $x)) (appl $univ :p (appl $univ :q $x))))
    "(等式由通用性成立). 根据Church-Turing论题, 这个三元函数是可计算的, 所以根据Turing完全性有某个索引" :r ". 于是所需的函数是"
    (&= $compose (phi_ :compose)) ", 其中" (&= :compose (appl (_^ $s $1 $2) :r :p :q)) ". 或者, 这也可以只使用单参数特化完成: "
    (&= :compose (appl $s11 (appl $s11 :r :p) :q)) ".")
   (P (B "评注"))
   (P "尽管从计算的观点来看非常自然, 但并不保证" (Em "任意") "的部分递归函数序列" (&cm (phi_ $0) (phi_ $1) (phi_ $2) $..h)
      "都满足这些条件. 例如, 设索引" $i "对应于在所有有限自动机的一份列表中的位置, 而" (app (phi_ $i) $x) "是将第" $i "号有限自动机应用于表示为比特串的输入" $x
      "的结果. 这不满足Turing完全性, 因为众所周知有限自动机不能计算所有可计算函数. 类似地, 存在这样的枚举, 它拥有部分递归的通用函数但没有部分递归的s-m-n函数, 或者反过来, 或者两者都没有 "
      (Cites 113) ", " (Cites 155) ".")
   (SSec "14.3.2" "重访Kleene和Rogers的定理")
   ((Theorem "14.3.4")
    "Kleene的递归定理对于所有可接受枚举" $phi "成立: 对于任何程序" (∈ :p $NN) ", 存在一个程序" (∈ :e $NN) "使得"
    (&= (app (phi_ :e) $x) (appl (phi_ :p) :e $x)) ". 我们称这样的" :e "为" :p "的一个" (Em "Kleene不动点") ".")
   ((proof)
    "根据s-m-n性质, 存在一个有效可计算函数" (func $specf $NN $NN) "使得对于任何程序" (∈ :p $NN) ", "
    (&= (appl (phi_ :p) $y $x) (app (phi_ (appl $specf :p $y)) $x)) "成立. 显然可以构造一个程序" (∈ :q $NN) "使得对于任何" (&cm $x $y) ":"
    (MB (&= (appl (phi_ :q) $y $x) (appl (phi_ :p) (appl $specf $y $y) $x)))
    "令" :e "是程序" (appl $specf :q :q) ". 那么我们有"
    (MB (&= (appl (phi_ :p) :e $x) (appl (phi_ :p) (appl $specf :q :q) $x) (appl (phi_ :q) :q $x)
            (app (phi_ (appl $specf :q :q)) $x) (app (phi_ :e) $x))))
   (P (Em "评注") ": 这个证明是Kleene在他的框架中作为lambda演算的" (Q "由Y组合子进行的归约") "的一种实现而设计的. 仔细的检查会揭示出一种相似性, 区别只是这里需要使用通用函数和s-m-n函数.")
   ((Theorem "14.3.5")
    "(第二递归定理, Rogers的版本 (1967)) 对于任何以程序作为输入的可计算函数" $f " (一个" (Em "程序变换") "), 存在一个不动点程序, 即一个" (∈ :n $NN) "使得每当"
    (app $f :n) "有定义时, 就有"
    (MB (&= (app (phi_ :n) $x) (app (phi_ (app $f :n)) $x)))
    "对于一个满足" (&= (phi_ :p) $f) "的程序" :p ", 这个" :n "被称为" :p "的一个" (Em "Rogers不动点") ".")
   (P "非形式地, 这是说任何可计算的程序变换器都有一个" (Q "句法不动点") ", 即一个含义在该变换下不变的程序" :n ". 可能相关的应用包括密码学.")
   (P "Rogers版本的递归定理的直接证明比Kleene版本的证明要更复杂一些, 见 " (Cites 155)
      ". 由于下面的命题, 这两个看似不同的定理具有同等的能力, 其意思是, 有了找到Kleene不动点的能力, 就也可以找到Rogers不动点, 反之亦然.")
   ((Lemma "14.3.6") (Em "Rogers蕴涵Kleene") ": " (ERef "定理" "14.3.5") "和s-m-n性质蕴涵" (ERef "定理" "14.3.4") ".")
   ((Lemma "14.3.7") (Em "Kleene蕴涵Rogers") ": " (ERef "定理" "14.3.4") "与通用函数性质一起蕴涵" (ERef "定理" "14.3.5") ".")
   ((proof)
    (ERef "引理" "14.3.6") ": 给定" :p ", 令" (&= (app $f :n) (appl $specf :p :n)) " (我们使用s-m-n定理). 那么根据" (ERef "定理" "14.3.5")
    ", 对于所有" $x "我们有所需的:"
    (MB (&= (app (phi_ :n) $x) (app (phi_ (app $f :n)) $x) (app (phi_ (appl $specf :p :n)) $x) (appl (phi_ :p) :n $x)))
    (P (ERef "引理" "14.3.7") ": 令" $f "是任何可计算的程序变换. 根据应用于通用函数和" $f "的Church-Turing论题, 存在一个程序" $gp "使得当"
       (∈ :q $NN) "且" (app $f :q) "有定义时, " (&= (appl (phi_ $gp) :q $x) (app (phi_ (app $f :q)) $x)) ". 根据" (ERef "定理" "14.3.4")
       ", 程序" $gp "有一个不动点, 即存在一个" :e "满足" (&= (app (phi_ :e) $x) (appl (phi_ $gp) :e $x) (app (phi_ (app $f :e)) $x))
       ". 因此" :e "是变换" $f "的一个Rogers不动点程序."))
   (P "在" (ERef "定理" "14.3.4") "和" (ERef "引理" "14.3.7") "的证明中, 不动点是以一种统一的方式得到的. 因此第二递归定理可以稍作推广:")
   ((Proposition "14.3.8")
    "存在可计算的全函数" (func (&cm $kfix $rfix) $NN $NN) "使得对于任何程序" (∈ $p $NN) ", " (&cm (app $kfix $p) (app $rfix $p)) "分别是"
    $p "的Kleene不动点和Rogers不动点.")
   (SSec "14.3.3" "与关于" $I^ "的不动点定理的关系")
   (P "与" (ERef "定理" "14.2.4") "的结果相比, 刚刚证明的结果的一个优点是, 它们对于" (Em "任何") "定义了可接受枚举的编程语言都成立. 特别地, 它们对于" :I
      "以及" $I^ "成立, 甚至对于Turing机器也成立.")
   (P "然而, 一个缺点是, 两个不动点定理中任何一个的所有非平凡的应用似乎都需要通用程序. 如果在实践中执行上面所见的关于"
      (ERef "定理" "14.3.4") "和" (ERef "定理" "14.3.5") "的构造, 所得的程序" :e "或" :n "会低效得不可接受. 例如, " (Cites 62)
      " 报告了计算阶乘" (&fact $n) "的若干实验. 由Kleene或Rogers的方法构造的每个程序, 其运行时间都大于" $n
      "的指数. 原因在于, 照字面执行上面的构造会导致为了计算" (&fact $n) "而使用" $n "个解释层次, 其中每一层都由一个解释下一层的通用程序构成.")
   (P "然而, " (ERef "定理" "14.2.4") "的" (Q "自反") "的构造只需要近似于" $n "的线性时间来计算" (&fact $n)
      ", 因为始终只涉及一个解释层次. 关于实验和不动点算法效率的更多细节可见 " (Cites 78 62) ".")
   (Sec "14.4" "Rogers同构定理")
   (P "Rogers的非凡定理是说, 在" (Em "任意两个") "定义了" $NN "上部分递归函数的可接受枚举的编程语言" (&cm :L :M) "之间存在一个" (Em "编译双射")
      ": 即可计算的, 保持含义的, 一对一且映上的编译全函数. 证明包含若干步骤:"
      (Ol (Li "一个简单的证明, 表明存在一个从" (Progs :L) "到" (Progs :M) "的保持含义的可计算全函数 (反之亦然). 第2步通过加上" (Q "一对一")
              "加强了这一点, 第4步表明编译器可以是严格递增的, 而第5步完成证明.")
          (Li "构造一个对于其第二个参数是一对一的特化器. 后果: 第1步的编译器可以做成一对一的.")
          (Li "证明一个" (Q "填充引理") ": 每个程序都可以被变换为一个等价的程序, 其大小可以要多大有多大.")
          (Li "证明第3步的后果:"
              (Ol #:attr* '((type "a"))
                  (Li "存在一个严格单调的编译器" $LM ", 意即对于任何" :L "-程序" :p "有" (&< (app $g :p) (app $g (&+ :p $1))) ".")
                  (Li "存在一个严格单调的编译器" (func $h (Progs :M) (Progs :L)) ".")))
          (Li "使用取自Cantor-Bernstein定理 {原注: 这个定理是说, 如果存在两个一对一的函数" (&cm (func $f $A $B) (func $g $B $A)) ", 那么在" $A "和" $B
              "之间存在一个同构 (一个一对一的映上函数).} 的一个证明的方法, 将" $g "和" $h "合并, 产生所需的一对一的编译器.")))
   (P (B "记号约定.") " 为了减少记号上的开销, 我们此后假定" (&cm :L :M) "和匿名的" $phi "都是部分递归函数的可接受枚举, 所以对于每个语言, 自然数既用作程序又用作数据, "
      "每个都是Turing完全的, 并且每个都有自己的通用函数和单参数特化函数. 对于" :L ", 将这些函数分别称为" (_ $univ :L) "和" (_ $specf :L)
      ", 并将计算它们的" :L "-程序称为" (_ :univ :L) "和" (_ :spec :L) "; 如果我们想要强调编程语言的观点, 我们可以写"
      (app (den :p :L) :d) "来代替" (appl (_ $univ :L) :p :d) ". 语言" :M "以类似方式处理; 而枚举" $phi "有函数" $univ "或"
      (app (den (Mi "_")) (Mi "_")) ", " $specf ", 以及程序: " :univ "和" :spec ".")
   (P "尽管所有的程序集合和数据集合都等于" $NN ", 我们有时仍写, 例如, " (Q :L "-程序" :p) ", 以帮助读者弄清所讨论的是哪个语言.")
   ((Proposition "14.4.1")
    "存在一个可计算的全函数" (func $r (Progs :L) (Progs :M)) "使得对于任何" (∈ :p (Progs :L)) "有" (&= (den :p :L) (den (app $r :p) :M)) ".")
   ((proof)
    "函数" (_ $univ :L) "是部分递归的, 所以根据Turing完全性, 存在一个" :M "-程序" :ulm "满足" (&= (den :ulm :M) (_ $univ :L)) ". 考虑函数"
    (&= (app $r :p) (ApP (_ $specf :M) :ulm :p)) ". 它当然是可计算的全函数. 此外, 它是一个从" :L "到" :M "的编译器, 因为"
    (MB (&= (app (den :p :L) :d) (ApP (_ $univ :L) :p :d) (ApP (den :ulm :M) :p :d) (app (den (ApP (_ $specf :M) :ulm :p) :M) :d))))
   (P (B "用递归定理求解以程序为未知数的方程"))
   (P "递归定理的两种形式都相当于可计算的" (Em "方程求解") ", 其中的" (Q "未知数") "是程序. 对于Kleene的版本: 给定一个程序" :p ", 我们希望找到一个" :q
      "使得对于所有数据" :d ", 方程" (&= (ApP (den :p) :q :d) (app (den :q) :d)) "成立. 对于Rogers的版本: 给定一个可计算函数" $f
      ", 我们希望找到一个" :q "使得方程" (&= (den :q) (den (app $f :q))) "成立 (两个输入-输出函数的相等).")
   (P "这一想法是下面的构造的基础.")
   ((Theorem "14.4.2")
    "令" $h "是一个全递归函数, " $specf "是一个" (Em "s-1-1") "函数. 存在一个" $i "使得对于所有" $x "有" (&= (den (app $h $x)) (den (appl $specf $i $x)))
    ", 并且" (appl $specf $i $x) "作为" $x "的函数是一对一的.")
   ((proof)
    "如果" (appl $specf $i $x) "作为" $x "的函数是一对一的, 就称" $i "为一个" (Q "1-1特化索引") ". 我们表述一个具有自由变量" $i "的方程, 使得任何解" $i
    "都是一个1-1特化索引, 并且对于所有" $x "满足" (&= (den (app $h $x)) (den (appl $specf $i $x))) ". 该方程为:"
    (MB (&= (appl (den $i) $j $y)
            (Choice0
             ($0 (Txt "若对于某个&nbsp;") (&< $k $j) (Txt "&nbsp;有&nbsp;") (&= (appl $specf $i $j) (appl $specf $i $k)))
             ($1 (Lines (Txt "若对于所有&nbsp;" (&< $k $j) "&nbsp;有&nbsp;" (&!= (appl $specf $i $j) (appl $specf $i $k)) ", 并且")
                        (Txt "对于某个满足&nbsp;" (&<= (&< $j $k) $y) "&nbsp;的&nbsp;" $k "&nbsp;有&nbsp;" (&= (appl $specf $i $j) (appl $specf $i $k)))))
             ((app (den (app $h $j)) $y) (Txt "否则")))))
    "这是递归定义的, 因为程序" $i "在两边都有使用. 尽管如此, 右边显然是" (&cm $i $j $y) "的可计算函数 (Church-Turing!), 所以存在一个程序" $r "使得"
    (appl (den $r) $i $j $y) "等于右边的值. 定义" (&= (app $f $i) (appl $specf $r $i)) ". 那么" (&= (den $i) (den (app $f $i))) "当然是表达该方程的另一种方式."
    (P "根据Rogers版本的递归定理 (因为" $f "显然是可计算的全函数), " (&= (den $i) (den (app $f $i))) "有一个解" $i ". 现在我们表明" $i "是一个1-1特化索引, 并且对于所有" $x
       "有" (&= (den (app $h $x)) (den (appl $specf $i $x))) ". 首先, 为了导出矛盾, 设" $i (Em "不") "是一个1-1特化索引. 考虑使得对于某个"
       (&> (^ $j $prime) $k) "有" (&= (appl $specf $i (^ $j $prime)) (appl $specf $i $k)) "的最小的" $k ", 并令" $j "是对于这个" $k "最小的这样的"
       (^ $j $prime) ". 那么对于任何" $y "我们有"
       (MB (&= (app (den (appl $specf $i $j)) $y) (appl (den $i) $j $y) $0))
       "而对于所有" (&>= $y $j) "我们有"
       (MB (&= (app (den (appl $specf $i $k)) $y) (appl (den $i) $k $y) $1))
       "这与" (&= (appl $specf $i $j) (appl $specf $i $k)) "矛盾. 因此" $i "必然是一个1-1特化索引, 所以" (appl $specf $i $x) "作为" $x
       "的函数是一对一的. 但这蕴涵方程的前两种情形 (产生0和1) 永远不可能适用, 所以对于所有" $y "有"
       (&= (app (den (appl $specf $i $x)) $y) (appl (den $i) $x $y) (app (den (app $h $x)) $y)) ", 正如所需."))
   (P "关于这个定理的计算方面的评注: 方程的前两个部分只是用来检测对于" (appl $specf $i $x) "的一对一性质的可能违反, 但正如刚刚论证的, " (Em "每个") "解" $i
      " (对于参数" $x ") 都必然是一对一的. 上面的前两种情形对于任何" (&cm $j $y) "永远不可能适用, 这似乎有些悖论意味; 但这些情形" (Em "必须")
      "出现, 否则递归定理就不会产生具有所需性质的程序" $i ".")
   (P "研究两个程序" (app $h $x) "和" (appl $specf $i $x) "的相对效率会是有趣的. 若没有方程的前两个部分, 就可以计算"
      (&= (appl (den $i) $j $y) (appl $univ (app $h $j) $y)) ", 代价不太高. 不过, 看来在" $k "的值上搜索所带来的额外开销可能是可观的.")
   ((Proposition "14.4.3")
    "存在一个一对一的可计算的全函数" (func $r (Progs :L) (Progs :M)) "使得对于任何" (∈ :p (Progs :L)) "有" (&= (den :p :L) (den (app $r :p) :M)) ".")
   ((proof)
    "令" $h "是" (ERef "命题" "14.4.1") "所给出的全递归编译函数. 给定这个" $h ", 令" $i "是" (ERef "定理" "14.4.2") "中的索引. 那么"
    (&= (app $r :p) (appl $specf $i :p)) "是所需的一对一编译函数, 因为" (&= (den (app $h :p)) (den (appl $specf $i :p))) ".")
   (P (B "程序填充"))
   (P "直觉上很清楚, 通过添加无用的指令, 可以将任何程序变换为另一个任意大但等价的程序. 这就是下面内容的实质. 评注: " (Q "任意大但等价")
      "这一条件由以下事实简洁而抽象地表达: 函数" $pi "是一对一的, 并且对于所有" :d "我们有" (&= (den :p :CM) (den (appl $pi :p :d) :CM)) " (请对此稍作思考).")
   ((Lemma "14.4.4")
    (Em "填充引理.") " 对于任何定义了可接受枚举的语言" :L ", 存在一个一对一的可计算的全函数" (func $pi (&c* $NN $NN) $NN) "使得对于每个" (∈ :p :d $NN) "有"
    (&= (den :p :L) (den (appl $pi :p :d) :L)) ".")
   ((proof)
    "考虑" (SecRef "14.3") "中的配对函数" (&= (appl $pr $x $y) (Angs $x $y)) ", 并令" $pr1 "是其 (可计算的) 左逆, 所以对于任何" (∈ $x $y $NN) "有"
    (&= $x (app $pr1 (Angs $x $y))) ". 在" (ERef "定理" "14.4.2") "中选取" (&= $h $pr1) " (并省略上标), 我们得到一个程序索引" $i "使得对于所有" $z "有"
    (&= (den (app $pr1 $z)) (den (appl $specf $i $z))) ". 根据" $specf "的定义, 这蕴涵对于任何" (&cm :p :d) "有"
    (MB (&= (den :p) (den (app $pr1 (Angs :p :d))) (den (appl $specf $i (Angs :p :d)))))
    "根据" (ERef "定理" "14.4.2") ", 函数" (&= (appl $pi :p :d) (appl $specf $i (Angs :p :d))) "是可计算的全函数, 并且对于" (Angs :p :d) "是一对一的.")
   (P "使用填充, 我们现在可以加强" (ERef "命题" "14.4.3") ", 使得编译函数是严格单调的.")
   ((Proposition "14.4.5")
    "存在一个可计算的全函数" $LM "使得对于" (∈ :p (Progs :L)) "有" (&= (den :p :L) (den (app $g :p) :M)) ", 并且对于所有" :p "有"
    (&< $0 (app $g :p) (app $g (&+ :p $1))) ".")
   ((proof)
    "令" $r "是" (ERef "命题" "14.4.3") "中的一对一函数, " $pi "是刚刚构造的填充函数. 将" $g "定义如下:"
    (MB (Tab "right center left"
             (list (app $g $0) $= (appl $pi (app $r $0) (: (Rm "min") (setI $y (&> (appl $pi (app $r $0) $y) $0)))))
             (list (app $g (&+ :p $1)) $=
                   (appl $pi (app $r (&+ :p $1)) (: (Rm "min") (setI $y (&> (appl $pi (app $r (&+ :p $1)) $y) (app $g :p))))))))
    "函数" $g "只是取一个由" $r "从" :L "编译到" :M "的程序, 并将其充分地" (Q "填充") "以超过" $g "自己在更小参数上的所有值. 它显然是可计算的.")
   (P "最后是我们这一系列推导的关键:")
   ((Theorem "14.4.6")
    "存在一个一对一, 映上且可计算的全函数" (func $f (Progs :L) (Progs :M)) "使得对于" (∈ :p (Progs :L)) "有" (&= (den :p :L) (den (app $f :p) :M)) ".")
   ((proof)
    "令" $LM "和" (func $h (Progs :M) (Progs :L)) "是" (ERef "命题" "14.4.5") "中的编译函数, 使得" (&= (den :p :L) (den (app $g :p) :M)) ", "
    (&= (den :q :M) (den (app $h :q) :L)) ", 并且对于所有" (&cm :p :q) "有" (&< $0 (app $g :p) (app $g (&+ :p $1))) "和"
    (&< $0 (app $h :q) (app $h (&+ :q $1))) "."
    (P "两个函数都是一对一的, 并且" (&< :p (app $g :p)) "和" (&< :q (app $h :q)) "; 这些将是下面的构造中的关键性质. 一对一性质确保" (Inv0 $g) "和" (Inv0 $h)
       "是部分函数; 二者的单调性蕴涵它们的逆也是可计算的.")
    (P "将函数" (func $zig (Progs :L) (setE :true :false)) ", " (func $zag (Progs :M) (setE :true :false)) "和" $f "定义如下:"
       (MB (Tab "right center left"
                (list (app $zig :p) $= (If (: $exists :q $. (&= (app $h :q) :p)) (app $zag :q) :true))
                (list (app $zag :q) $= (If (: $exists :p $. (&= (app $g :p) :q)) (app $zig :p) :false))
                (list (app $f :p) $= (If (app $zig :p) (app $g :p) (app (Inv0 $h) :p))))))
    (P "如果" $zig "的参数 (它总是一个" :L "-程序) 不在" $h "的值域中, 就返回" :true ". 如果它在" $h "的值域中, " $zig "就将其参数向后追溯一步, 并应用" $zag
       ". 对称地, 如果" $zag "的" :M "-程序参数不在" $g "的值域中, 它就返回" :false ", 否则它借助" $zig "向后追溯.")
    (P (FigRef "14.3") "展示了它们如何工作. 给定" :L "-程序" :p ", 由" (&cm $g $h) "给出的直接祖先的链被向后追溯, 直到找到一个程序, 如果链从" :L "开始, 它在" $h
       "的值域之外, 如果链从" :M "开始, 它在" $g "的值域之外. (在图中, 处于值域之外由箭头上的横杠标记.) 在第一种情形中" (&= (app $f :p) (app $g :p))
       ", 而在第二种情形中" (&= (app $f :p) (app (Inv0 $h) :p)) ".")
    ((Fig "14.3" "由Cantor-Bernstein构造得到的同构.")
     (P "情形1: " (&= (app $zig :p) :true)) (zigzag #t)
     (P "情形2: " (&= (app $zig :p) :false)) (zigzag #f))
    (P "注意" (&cm $zig $zag) "都是全函数, 因为" (&cm (Inv0 $g) (Inv0 $h)) "是递减的. {译注: 原文此处写作" (&cm $g $h) "递减, 应为笔误.} 此外, " (app $f :p)
       "总是有唯一定义的. 如果" (&= (app $zig :p) :true) ", 这是明显的, 因为" (&= (app $f :p) (app $g :p)) ". 另一种情形是" (&= (app $zig :p) :false)
       ", 它 (通过检查" $zig "的定义可知) 只有当" :p "在" $h "的值域中时才会发生, 此时" (app $f :p) "是" (app (Inv0 $h) :p) "的唯一值.")
    (P "我们现在必须表明" $f "是一个可计算同构, 并且是全函数. 由上面的评注, 应该清楚" $f "是递归的全函数.")
    (P (B "映上.") " 令" (∈ :q (Progs :M)) ". 值" (app $zag :q) "要么是" :true "要么是" :false ". 如果是" :true ", 那么对于某个满足" (&= (app $zig :p) :true)
       "的" (∈ :p (Progs :L)) "有" (&= :q (app $g :p)) ". {译注: 原文此处将" (∈ :p (Progs :L)) "写作" (∈ :q (Progs :L)) ", 应为笔误.} 这蕴涵"
       (&= (app $f :p) :q) ". 如果" (app $zag :q) "是" :false ", 那么" (&= (app $zig (app $h :q)) (app $zag :q) :false) ", 这蕴涵"
       (&= (app $f (app $h :q)) (app (Inv0 $h) (app $h :q)) :q) ". 因此所有" :M "-程序都在" $f "的值域中.")
    (P (B "一对一.") " 设" (&= (app $f :p) (app $f :p^)) ". 按照" $f "的定义, 对于每一个都有两种可能性 (上面的" (Q "then") "或" (Q "else")
       "分支), 给出四种组合. 第一种: 如果" (&= (app $f :p) (app $g :p)) "且" (&= (app $f :p^) (app $g :p^)) ", 那么" (&= (app $g :p) (app $g :p^))
       ", 这蕴涵" (&= :p :p^) ", 因为" $g "是一对一的. 第二种: 如果" (&= (app $f :p) (app (Inv0 $h) :p)) "且" (&= (app $f :p^) (app (Inv0 $h) :p^)) ", 那么"
       (&= (app (Inv0 $h) :p) (app (Inv0 $h) :p^)) ", 这蕴涵" (&= :p :p^) ", 因为" $h "是单值函数. {译注: 原文在第二种情形中除" (app $f :p) "和" (app $f :p^)
       "之外均将" (&cm :p :p^) "写作" (&cm :q :q^) ", 应为笔误.}")
    (P "第三种可能性: " (&= (app $f :p) (app $g :p)) "且" (&= (app $f :p^) (app (Inv0 $h) :p^)) ", 根据" $f "的定义, 这只有当" (&= (app $zig :p) :true) "且"
       (&= (app $zig :p^) :false) "时才会发生. 但这是不可能的, 因为" (&= :p^ (app $h (app $f :p^)) (app $h (app $f :p)) (app $h (app $g :p))) ", 这蕴涵"
       (&= (app $zig :p) (app $zig :p^)) ". 第四种可能性是一样的, 只是" :p "和" :p^ "的角色互换."))
   (H3 "练习")
   ((Ex "14.1") "直接构造一个自复制的WHILE程序, 使得对于所有" :d "有" (&= (app (den :p) :d) :p) ".")
   (H3 "参考文献")
   (P "Manna的书 " (Cites 114) " 对于递归的不动点处理有着清晰而初等的论述, 这是一个在指称语义中从更抽象的观点来处理的主题 " (Cites 162 158)
      ". 递归定理最初归功于Kleene " (Cites 100) ", 而Rogers在 " (Cites 155) " 中给出了涉及程序变换的另一种形式. 同构定理来自 " (Cites 154)
      "; 我们的证明改编自 " (Cites 113) ".")))
(define jcc_p7 (append ch13 ch14a ch14b))
