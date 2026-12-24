#lang racket
(provide proofs_and_types_ch11)
(require SMathML "proofs_and_types_defs.rkt")
(define Conv (plain-entry "约定" "convention"))
(define $->:compact (set-compact $->))
(define $c*:compact (set-compact $c*))
(define $+:compact (set-compact $+))
(define-infix*
  (Arr $->:compact)
  (Prod $c*:compact)
  (Eqv $~))
(define-@lized-op*
  (@Arr Arr))
(define (x: T) (^ $x T))
(define (y: T) (^ $y T))
;(Lam2 T S t) is lambda x^T. lambda y^S. t, (TLam2 T S t) has Lambda X. in front
(define (Lam2 T S t) (LAM (x: T) (LAM (y: S) t)))
(define (@Lam2 T S t) (@ (Lam2 T S t)))
(define (TLam2 T S t) (TLAM $X (Lam2 T S t)))
(define (@TLam2 T S t) (@ (TLam2 T S t)))
(define (Num n) (Mover #:attr* '((accent "true")) n $OverBar))
(define $n+1 (: $n $+:compact $1))
(define $n:num (Num $n))
(define $0:num (Num $0))
(define $n+1:num (Num $n+1))
;delta x. u y. v t and nabla X. x. w t
(define (Case x u y v . t*)
  (apply Ap $delta (: x $. u) (: y $. v) t*))
(define $nabla (Mo "&nabla;"))
(define (Open X x w) (: $nabla X $. x $. w))
(define (iota1 t) (ap $iota^1 t))
(define (iota2 t) (ap $iota^2 t))
(define eps:U (_ $epsilon $U))
(define (From1 x n) (&cm (_ x $1) $..h (_ x n)))
(define $u1-un (From1 $u $n))
(define List:u (tu0 $u_1 $..h $u_n))
(define List:u2 (tu0 $u_2 $..h $u_n))
(define $k:i (_ $k $i))
(define (T^i j) (_^ $T j $i))
(define $y1:S1 (_^ $y $1 $S_1))
(define $yn:Sn (_^ $y $n $S_n))
(define (Occurrences x n)
  (Munder (Munder x (Mo "&UnderBrace;")) (Txt n "次出现")))
(define List:nil (Sf "nil"))
(define List:cons (Sf "cons"))
(define List:tail (Sf "tail"))
(define List:reverse (Sf "reverse"))
(define List:Nil (Sf "Nil"))
(define List:Cons (Sf "Cons"))
(define List:append (Mo "@"))
(define Int:pred (Sf "pred"))
(define Tree:couple (Sf "couple"))
(define Tree:collect (Sf "collect"))
(define Tree:Collect (Sf "Collect"))
(define (ListOf U) (Ap Type:List U))
(define X->X (Arr $X $X))
(define U->U (Arr $U $U))
(define proofs_and_types_ch11
  (list
   (Chap "11" "系统F")
   (P "系统" $sysF " " (Cite* "Gir71") " 是作为简单类型化演算的扩展出现的, 它通过添加一种对类型进行抽象的运算而得到. "
      "这种运算极其强大, 特别地, 所有通常的数据类型 (整数, 列表, 等等) 都是可定义的. "
      "这一系统是在证明论的背景下引入的 " (Cite* "Gir71") ", 但是它在计算机科学中也被独立地发现了 "
      (Cite* "Reynolds") ".")
   (P "这里陈述的是该系统最原始的版本: 它基于蕴涵和全称量化. "
      "我们将满足于定义这个系统, 并给出其表达能力的一些例证.")
   (Sec "11.1" "演算")
   (P (Em "类型") "是从" (Em "类型变量") (&cm $X $Y $Z $..h) "出发, 借助两种运算定义的:"
      (Ol (Li "如果" $U "和" $V "是类型, 那么" (Arr $U $V) "是一个类型.")
          (Li "如果" $V "是一个类型, 而" $X "是一个类型变量, 那么" (PI $X $V) "是一个类型.")))
   (P "形成" (Em "项") "的模式有五种:"
      (Ol (Li (Em "变量") ": 类型为" $T "的" (&cm (^ $x $T) (^ $y $T) (^ $z $T) $..h) ",")
          (Li (Em "应用") ": 类型为" $V "的" (Ap $t $u) ", 其中" $t "的类型为" (Arr $U $V)
              ", 而" $u "的类型为" $U ",")
          (Li (Em $lambda "-抽象") ": 类型为" (Arr $U $V) "的" (LAM (x: $U) $v) ", 其中" (x: $U)
              "是一个类型为" $U "的变量, 而" $v "的类型为" $V ",")
          (Li (Em "全称抽象") ": 如果" $v "是一个类型为" $V "的项, 那么我们可以形成类型为" (PI $X $V)
              "的" (TLAM $X $v) ", 只要变量" $X "在" $v "的自由变量的类型中都不是自由的.")
          (Li (Em "全称应用") " (有时被称为" (Em "提取") "): 如果" $t "是一个类型为" (PI $X $V)
              "的项, 而" $U "是一个类型, 那么" (Ap $t $U) "是一个类型为" (subst $V $U $X) "的项.")))
   (P "除了对于应用/" $lambda "-抽象的通常的" (Em "转换") "之外, 还有一个转换是对于另外一对模式的:"
      (MB (&~> (Ap (@TLAM $X $v) $U) (subst $v $U $X))))
   (Conv "我们将不带括号地写" (Arr $U_1 $U_2 (: $..h $U_n) $V) "来表示"
         (MB (Arr $U_1 (@ (Arr $U_2 (: $..h (@Arr $U_n $V) $..h)))))
         "类似地, 用" (Ap $f $u_1 $u_2 $..h $u_n) "来表示"
         (Ap (@ (: $..h (@ (Ap (@Ap $f $u_1) $u_2)) $..h)) $u_n) ".")
   (Sec "11.2" "评论")
   (P "首先让我们来说明全称抽象中对于变量的限制: 如果我们可以形成" (TLAM $X (x: $X))
      ", 那么这个表达式中的自由变量" $x "的类型会是什么呢? 另一方面, 我们" (Em "可以") "形成类型为"
      (PI $X X->X) "的" (TLAM $X (LAM (x: $X) (x: $X))) ", 它是任意类型的恒等.")
   (P "对于" (Q $PI) "类型的朴素解释是, 一个类型为" (PI $X $V) "的对象是一个函数, 它将每个类型" $U
      "关联于一个类型为" (subst $V $U $X) "的对象.")
   (P "这种解释碰上了一个" (Em "大小") "的问题: 为了理解" (PI $X $V) ", 有必要知道" (Em "所有") "的"
      (subst $V $U $X) ". 但是在所有的" (subst $V $U $X)
      "之中, 有一些 (一般来说) 比我们试图建模的类型更加复杂, 例如" (subst $V (PI $X $V) $X)
      ". 所以这种朴素解释中存在着循环, 人们可以预料最坏的事情会发生. 事实上, 一切都行得通, "
      "但是该系统对于非逻辑性质的修改极其敏感.")
   (P "尽管如此, 我们可以使得定义在" (Em "所有") "类型上的函数这个想法更加精确(一点): 在某种意义上, "
      "一个全称类型的函数必须是" (Q "均匀的") ", 即在所有的类型上做相同的事情. " $lambda
      "-抽象可以容纳一定剂量的非均匀性, 例如我们可以分情况定义一个函数 (if ... then ... else). "
      "这样一种定义对于全称抽象而言是不可想象的: 一个全称类型的对象在不同类型上所取的值必须本质上是"
      (Q "相同的") " (见第" (SecRef "A.1.3") "小节). 还有待于通过适当的语义考虑来使得这种模糊的直觉变得精确.")
   (Sec "11.3" "简单类型的表示")
   (P $sysF "的趣味很大一部分在于可以在其中定义常用的类型; 我们将把本章余下的部分都用于此.")
   (Ssec "11.3.1" "布尔值")
   (P "我们将" Type:Bool " (不是系统" $sysT "的那个) 定义为" (PI $X (Arr $X $X $X)) ", 连同"
      (MB (split32 (&def= Bool:T (TLam2 $X $X $x))
                   (&def= Bool:F (TLam2 $X $X $y))))
      "并且如果" (&cm $u $v $t) "的类型分别为" (&cm $U $U Type:Bool) ", 那么我们定义类型为" $U
      "的" (Ap Bool:Elim $u $v $t) "为"
      (MB (&def= (Ap Bool:Elim $u $v $t) (Ap $t $U $u $v))))
   (P "让我们来计算" (Ap Bool:Elim $u $v Bool:T) "和" (Ap Bool:Elim $u $v Bool:F) ":"
      (MB (Calc (list (Ap Bool:Elim $u $v Bool:T) $= (Ap (@TLam2 $X $X $x) $U $u $v))
                (list "" $~> (Ap (@Lam2 $U $U $x) $u $v))
                (list "" $~> (Ap (@LAM (y: $U) $u) $v))
                (list "" $~> $u))))
   (P (MB (Calc (list (Ap Bool:Elim $u $v Bool:F) $= (Ap (@TLam2 $X $X $y) $U $u $v))
                (list "" $~> (Ap (@Lam2 $U $U $y) $u $v))
                (list "" $~> (Ap (@LAM (y: $U) (y: $U)) $v))
                (list "" $~> $v))))
   (Ssec "11.3.2" "类型的积")
   (P "我们定义" (&def= (Prod $U $V) (PI $X (Arr (@Arr $U $V $X) $X))) ", 连同"
      (MB (&def= (Pair $u $v) (TLAM $X (LAM (x: (Arr $U $V $X)) (Ap $x $u $v))))))
   (P "投影定义如下:"
      (MB (split32 (&def= (pi1 $t) (Ap $t $U (@Lam2 $U $V $x)))
                   (&def= (pi2 $t) (Ap $t $V (@Lam2 $U $V $y))))))
   (P "让我们来计算" (pi1 (Pair $u $v)) "和" (pi2 (Pair $u $v)) ":"
      (MB (Calc (list (pi1 (Pair $u $v)) $=
                      (Ap (@TLAM $X (LAM (x: (Arr $U $V $X)) (Ap $x $u $v))) $U (@Lam2 $U $V $x)))
                (list "" $~> (Ap (@LAM (x: (Arr $U $V $U)) (Ap $x $u $v)) (@Lam2 $U $V $x)))
                (list "" $~> (Ap (@Lam2 $U $V $x) $u $v))
                (list "" $~> (Ap (@LAM (y: $V) $u) $v))
                (list "" $~> $u))))
   (P (MB (Calc (list (pi2 (Pair $u $v)) $=
                      (Ap (@TLAM $X (LAM (x: (Arr $U $V $X)) (Ap $x $u $v))) $V (@Lam2 $U $V (y: $V))))
                (list "" $~> (Ap (@LAM (x: (Arr $U $V $V)) (Ap $x $u $v)) (@Lam2 $U $V $y)))
                (list "" $~> (Ap (@Lam2 $U $V $y) $u $v))
                (list "" $~> (Ap (@LAM (y: $V) $y) $v))
                (list "" $~> $v))))
   (P "注意到" (&~> (Pair (pi1 $t) (pi2 $t)) $t) "并不成立, 即使我们允许"
      (&~> (LAM (x: $U) (Ap $t $x)) $t) "和" (&~> (TLAM $X (Ap $t $X)) $t) ".")
   (Ssec "11.3.3" "空类型")
   (P "我们可以定义" (&def= Type:Emp (PI $X $X)) ", 连同" (&def= (Ap eps:U $t) (Ap $t $U)) ".")
   (Ssec "11.3.4" "和类型")
   (P "如果" (&cm $U $V) "是类型, 那么我们可以定义"
      (&def= (&+ $U $V) (PI $X (Arr (@Arr $U $X) (@Arr $V $X) $X))) ".")
   (P "如果" (&cm $u $v) "的类型为" (&cm $U $V) ", 那么我们定义类型为" (&+ $U $V) "的" (iota1 $u) "和"
      (iota2 $v) "为"
      (MB (split16 (&def= (iota1 $u) (TLam2 (Arr $U $X) (Arr $V $X) (Ap $x $u)))
                   (&def= (iota2 $v) (TLam2 (Arr $U $X) (Arr $V $X) (Ap $y $v))))))
   (P "如果" (&cm $u $v $t) "的类型分别为" (&cm $U $U (&+ $R $S)) ", 那么我们定义类型为" $U "的"
      (Case $x $u $y $v $t) "为"
      (MB (&def= (Case $x $u $y $v $t) (Ap $t $U (@LAM (x: $R) $u) (@LAM (y: $S) $v))))
      "{译注: 原文此处写作" (Ap $t $U (@LAM (x: $U) $u) (@LAM (y: $V) $v))
      ", 但是" $t "的类型为" (&+ $R $S) ", 而且下面的计算里也是" (x: $R) "和" (y: $S) ", 应为笔误.}")
   (P "让我们来计算" (Case $x $u $y $v (@ (iota1 $r))) ":"
      (MB (Calc (list (Case $x $u $y $v (@ (iota1 $r))) $=
                      (Ap (@TLam2 (Arr $R $X) (Arr $S $X) (Ap $x $r)) $U
                          (@LAM (x: $R) $u) (@LAM (y: $S) $v)))
                (list "" $~> (Ap (@Lam2 (Arr $R $U) (Arr $S $U) (Ap $x $r))
                                 (@LAM (x: $R) $u) (@LAM (y: $S) $v)))
                (list "" $~> (Ap (@LAM (y: (Arr $S $U)) (Ap (@LAM (x: $R) $u) $r))
                                 (@LAM (y: $S) $v)))
                (list "" $~> (Ap (@LAM (x: $R) $u) $r))
                (list "" $~> (subst $u $r $x))))
      "类似地, " (&~> (Case $x $u $y $v (@ (iota2 $s))) (subst $v $s $y)) ".")
   (P "另一方面, 这种翻译并没有解释与和类型相关联的交换转换, 或者说次级转换; 相同的评论也适用于类型" Type:Emp
      ", 还适用于类型" Type:Bool ", 它具有和的结构, 并且可以为其写出交换规则.")
   (Ssec "11.3.5" "存在类型")
   (P "如果" $V "是一个类型, 而" $X "是一个类型变量, 那么我们可以定义"
      (MB (&def= (SIGMA $X $V) (PI $Y (Arr (@PI $X (@Arr $V $Y)) $Y)))))
   (P "如果" $U "是一个类型, 而" $v "是一个类型为" (subst $V $U $X) "的项, 那么我们定义类型为"
      (SIGMA $X $V) "的" (Pair $U $v) "为"
      (MB (&def= (Pair $U $v) (TLAM $Y (LAM (x: (PI $X (Arr $V $Y))) (Ap $x $U $v))))))
   (P "对应于" $SIGMA "的引入, 有一个消去: 如果" $w "的类型为" $W ", " $t "的类型为" (SIGMA $X $V)
      ", " $X "是一个类型变量, " $x "是一个类型为" $V "的变量, 并且" $X "在" $w
      "的自由变量的类型中仅有的自由出现都在" $x "的类型中, 那么我们可以形成类型为" $W "的"
      (Ap (Open $X $x $w) $t) " (" $w "中的" $X "和" $x "的出现被这一构造所约束):"
      (MB (&def= (Ap (Open $X $x $w) $t) (Ap $t $W (@TLAM $X (LAM (x: $V) $w))))))
   (P "让我们来计算" (Ap (@ (Open $X $x $w)) (Pair $U $v)) ":"
      (MB (Calc (list (Ap (@ (Open $X $x $w)) (Pair $U $v)) $=
                      (Ap (@TLAM $Y (LAM (x: (PI $X (Arr $V $Y))) (Ap $x $U $v))) $W
                          (@TLAM $X (LAM (x: $V) $w))))
                (list "" $~> (Ap (@LAM (x: (PI $X (Arr $V $W))) (Ap $x $U $v))
                                 (@TLAM $X (LAM (x: $V) $w))))
                (list "" $~> (Ap (@TLAM $X (LAM (x: $V) $w)) $U $v))
                (list "" $~> (Ap (@LAM (x: (subst $V $U $X)) (subst $w $U $X)) $v))
                (list "" $~> (subst (subst $w $U $X) $v (x: (subst $V $U $X))))))
      "这就给出了一条转换规则, 例如它曾出现在该系统的原始版本之中.")
   (Sec "11.4" "自由结构的表示")
   (P "我们已经翻译了一些简单的类型; 我们将继续翻译一些归纳类型: 整数, 树, 列表, 等等. "
      "毫无疑问, 可能性是无穷无尽的, 我们将会先给出这类问题的一般解答, 然后再特化到更具体的情形.")
   (Ssec "11.4.1" "自由结构")
   (P "令" $Theta:normal "是一集由以下东西生成的形式表达式:"
      (Ul (Li "一些作为起点的原子" (From1 $c $k) ";")
          (Li "一些使得我们可以从旧的" $Theta:normal "-项构建新的" $Theta:normal "-项的函数. 最简单的情形是从"
              $Theta:normal "到" $Theta:normal "的一元函数, 但是我们也可以设想从"
              (&cm $Theta:normal $Theta:normal $..h $Theta:normal) "到" $Theta:normal
              "的多个参数的函数. 于是, 这些函数具有类型"
              (Arr $Theta:normal $Theta:normal $..h $Theta:normal $Theta:normal)
              ". 将0元的情形 (常量) 包括在内, 我们就有了" $n "个参数的函数, 其中可能" (&= $n $0) ".")))
   (P $Theta:normal "也可以在其构造中利用辅助的类型; 例如, 我们可以将一个类型" $U "嵌入" $Theta:normal
      "之中, 这将给出一个从" $U "到" $Theta:normal "的函数. 还可能有更加复杂的情况. 以由类型为" $U
      "的对象形成的列表为例. 我们有一个常量 (空列表), 并且可以通过以下运算构建列表: 如果" $u "是一个类型为"
      $U "的对象, 而" $t "是一个列表, 那么" (Ap List:cons $u $t) "是一个列表. 我们在这里有了一个从"
      (&cm $U $Theta:normal) "到" $Theta:normal "的函数.")
   (P "但是还有更加戏剧性的可能性. 以具有分支类型" $U "的良基树为例. 这样一个结构是一片叶子, 或者由一个"
      $U "-索引的树族复合而成: 因此, 在这种情形下, 我们必须考虑一个类型为"
      (Arr (@Arr $U $Theta:normal) $Theta:normal) "的函数.")
   (P "现在让我们转向一般的情形. 结构" $Theta:normal "将由有限数目的函数 (" (Em "构造子") ") "
      (From1 $f $n) "来描述, 它们的类型分别为" (From1 $S $n) ". 类型" $S_i "本身必须具有特定的形式"
      (MB (&= $S_i (Arr (T^i $1) (T^i $2) (: $..h (T^i $k:i)) $Theta:normal)))
      "其中" $Theta:normal "在诸" (T^i $j) "中只正出现 (在第" (SecRef "5.2.3") "小节的意义下).")
   (P "我们将隐含地要求" $Theta:normal "是由诸" $f_i "生成的自由结构, 也就是说" $Theta:normal
      "的每个元素都以" (Em "唯一") "的方式由诸" $f_i "的一连串应用所表示.")
   (P "为此, 我们将" $Theta:normal "替换为一个变量" $X " (我们将继续用" $S_i "来表示"
      (subst $S_i $X $Theta:normal) "), 并引入:"
      (MB (&= $T (PI $X (Arr $S_1 $S_2 (: $..h $S_n) $X))))
      "我们将会看到, " $T "很有资格表示" $Theta:normal ".")
   (Ssec "11.4.2" "构造子的表示")
   (P "我们必须为每个类型" (subst $S_i $T $X) "找到一个对象" $f_i ". 换言之, 我们正在寻找一个函数" $f_i
      ", 它取" $k:i "个类型为" (subst (T^i $j) $T $X) "的参数, 并返回一个类型为" $T "的值.")
   (P "令" (From1 $x $k:i) "是" $f_i "的参数. 因为" $X "在" (T^i $j) "中" (Em "正") "出现, 所以由"
      (MB (&= (Ap $h_i $x) (Ap $x $X $y1:S1 $..h $yn:Sn))
          (Side "(其中" (&cm $X (From1 $y $n)) "是参数)"))
      "定义的类型为" (Arr $T $X) "的典范函数" $h_i "诱导了一个从" (subst (T^i $j) $T $X) "到" (T^i $j)
      "的函数" (: (T^i $j) (bra0 $h_i)) ", 它依赖于" (&cm $X (From1 $y $n))
      ". 这个函数可以被形式地定义, 但是通过例子我们将会看得清楚得多.")
   (P "最后, 对于" (&= $j (&cm $1 $..h $k:i)) ", 我们置"
      (&= $t_j (Ap (: (T^i $j) (bra0 $h_i)) $x_j)) ", 并定义"
      (MB (&= (Ap $f_i $x_1 $..h (_ $x $k:i))
              (TLAM $X (: (LAM $y1:S1 $..h) (LAM $yn:Sn (Ap $y_i $t_1 $..h (_ $t $k:i))))))))
   (Ssec "11.4.3" "归纳")
   (P "我们可以构造的类型为" $T "的对象是否的确只有那些由诸" $f_i "生成的对象, 这个问题是困难的; 回答是"
      (Em "肯定的") ", 几乎是! 我们将在第" (SecRef "15.1.1") "小节回到这个问题.")
   (P "这一事实的一个初步迹象是可以通过对于" $Theta:normal "的构造进行归纳来定义函数. 我们从一个类型" $U
      "和类型为" (subst $S_i $U $X) " (" (&= $i (&cm $1 $..h $n)) ") 的函数" (From1 $g $n)
      "出发. 我们想要定义一个类型为" (Arr $T $U) "的函数" $h ", 其满足:"
      (MB (&= (Ap $h (@Ap $f_i $x_1 $..h (_ $x $k:i))) (Ap $g_i $u_1 $..h (_ $u $k:i)))
          (Side "其中" (&= $u_j (Ap (: (T^i $j) (bra0 $h)) $x_j)) ",&nbsp;" (&= $j (&cm $1 $..h $k:i)))))
   (P "为此, 我们置" (&= (Ap $h $x) (Ap $x $U $g_1 $..h $g_n)) ", 那么前面的等式显然得到满足.")
   (P "归纳类型的这种表示受到了Martin-Löf的一份1970年的手稿的启发.")
   (Sec "11.5" "归纳类型的表示")
   (P "第" (SecRef "11.3") "节给出的所有定义 (除了存在类型) 都是我们在第" (SecRef "11.4")
      "节所描述的东西的特殊情形: 它们并不是从帽子里变出来的."
      (Ol (Li (Em "布尔") "类型有两个常量, 于是这将给出类型为布尔的" $f_1 "和" $f_2 ": 所以"
              (&= $S_1 $S_2 $X) "且" (&= Type:Bool (PI $X (Arr $X $X $X))) ". 很容易表明" Bool:T "和"
              Bool:F "的确就是第" (SecRef "11.4") "节所定义的0元函数, 并且归纳运算不是别的, 正是" Bool:Elim ".")
          (Li (Em "积") "类型有一个两个参数的函数" $f_1 ", 一个参数的类型为" $U ", 另一个参数的类型为" $V
              ". 所以我们有" (&= $S_1 (Arr $U $V $X)) ", 这解释了该翻译. 序对函数很好地契合于第"
              (SecRef "11.4") "节的一般情形, 但是两个投影超出了这种处理的范围: 事实上, 它们比机械地应用第"
              (SecRef "11.4") "节所得到的间接的模式更容易处理.")
          (Li (Em "和") "类型有两个函数 (典范注入), 所以" (&= $S_1 (Arr $U $X)) "且" (&= $S_2 (Arr $V $X))
              ". 第" (SecRef "11.3.4") "小节的解释忠实地匹配了一般的模式.")
          (Li (Em "空") "类型什么也没有, 所以" (&= $n $0) ". 函数" eps:U "的确是它的归纳算子.")))
   (P "现在让我们转向一些更加复杂的例子.")
   (Ssec "11.5.1" "整数")
   (P "整数类型有两个函数: 类型为整数的" Int:Zero "和从整数到整数的" Int:Succ ", 这给出了" (&= $S_1 $X) "和"
      (&= $S_2 X->X) ", 所以"
      (MB (&def= Type:Int (PI $X (Arr $X (@ X->X) $X)))))
   (P "在类型" Type:Int "中, 整数" $n "将由"
      (MB (&= $n:num
              (TLam2 $X X->X
                     (Ap (Occurrences (Ap $y (: $lp0 $y) (: $lp0 $y) $..h (: $lp0 $y)) $n)
                         (: $x $rp0 $..h $rp0 $rp0)))))
      "表示.")
   (P "通过交换" $S_1 "和" $S_2 ", 我们可以用变体"
      (MB (PI $X (Arr (@ X->X) (@ X->X))))
      "来表示" Type:Int ", 这给出了本质上相同的东西. 在这种情形下, " $n
      "的解释是直接的: 它是一个函数, 将任意的类型" $U "和类型为" U->U "的函数" $f "关联于函数" $f^n
      ", 即" $f "迭代" $n "次.")
   (P "让我们写出基本的函数:"
      (MB (split16 (&def= Int:Zero (TLam2 $X X->X $x))
                   (&def= (Ap Int:Succ $t) (TLam2 $X X->X (Ap $y (@Ap $t $X $x $y))))))
      "当然, 我们有" (&= Int:Zero $0:num) "和" (&~> (Ap Int:Succ $n:num) $n+1:num) ".")
   (P "至于归纳算子, 它事实上就是" (Em "迭代子") Int:It ", 其取一个类型为" $U "的对象和一个类型为" U->U
      "的函数, 并返回一个类型为" $U "的结果:"
      (MB (Calc (list (Ap Int:It $u $f $t) $= (Ap $t $U $u $f)))))
   (P (MB (Calc (list (Ap Int:It $u $f Int:Zero) $= (Ap (@TLam2 $X X->X $x) $U $u $f))
                (list "" $~> (Ap (@Lam2 $U U->U $x) $u $f))
                (list "" $~> (Ap (@LAM (y: U->U) $u) $f))
                (list "" $~> $u))))
   (P (MB (Calc (list (Ap Int:It $u $f (@Ap Int:Succ $t)) $=
                      (Ap (@TLam2 $X X->X (Ap $y (@Ap $t $X $x $y))) $U $u $f))
                (list "" $~> (Ap (@Lam2 $U U->U (Ap $y (@Ap $t $U $x $y))) $u $f))
                (list "" $~> (Ap (@LAM (y: U->U) (Ap $y (@Ap $t $U $u $y))) $f))
                (list "" $~> (Ap $f (@Ap $t $U $u $f)))
                (list "" $= (Ap $f (@Ap Int:It $u $f $t))))))
   (P (&~> (Ap Int:It $u $f $n+1:num) (Ap $f (@Ap Int:It $u $f $n:num)))
      "并不成立, 但是这两个项都归约至"
      (MB (Ap (Occurrences (Ap $f (: $lp0 $f) (: $lp0 $f) $..h (: $lp0 $f)) $n+1)
              (: $u $rp0 $..h $rp0 $rp0)))
      "所以至少有" (Eqv (Ap Int:It $u $f $n+1:num) (Ap $f (@Ap Int:It $u $f $n:num)))
      ", 其中" (Q $~) "是" (Q $~>) "的等价闭包. 事实上, " (Q $~>)
      "满足Church-Rosser性质, 因此两个项是等价的当且仅当它们归约至一个公共的项.")
   (P "既然谈到了这个主题, 就让我们来说明如何根据" (Em "迭代") "来定义" (Em "递归") ". 令" $u "的类型为" $U
      ", " $f "的类型为" (Arr $U Type:Int $U) ". 我们构造类型为"
      (Arr (Prod $U Type:Int) (Prod $U Type:Int)) "的" $g "为"
      (MB (&= $g (LAM (x: (Prod $U Type:Int))
                      (Pair (Ap $f (@ (pi1 $x)) (@ (pi2 $x))) (Ap Int:Succ (pi2 $x)))))))
   (P "特别地, " (&~> (Ap $g (Pair $u $n:num)) (Pair (Ap $f $u $n:num) $n+1:num)) ". 所以, 如果"
      (Eqv (Ap Int:It (Pair $u $0:num) $g $n:num) (Pair $t_n $n:num)) ", 那么:"
      (MB (Eqv (Ap Int:It (Pair $u $0:num) $g $n+1:num)
               (Ap $g (@Ap Int:It (Pair $u $0:num) $g $n:num))
               (Ap $g (Pair $t_n $n:num))
               (Pair (Ap $f $t_n $n:num) $n+1:num))))
   (P "最后, 考虑" (&def= (Ap Int:Elim $u $f $t) (ap $pi^1 (@Ap Int:It (Pair $u $0:num) $g $t)))
      ". 我们有:"
      (MB (split32 (Eqv (Ap Int:Elim $u $f $0:num) $u)
                   (Eqv (Ap Int:Elim $u $f $n+1:num)
                        (Ap $f (@Ap Int:Elim $u $f $n:num) $n:num)))))
   (P "递归的第二个等式仅由值所满足, 即对于每个" $n "分别成立. 我们毫不隐瞒这是系统" $sysF
      "的一个缺陷. 事实上, 如果我们编程前驱函数"
      (MB (split32 (&= (Ap Int:pred Int:Zero) Int:Zero)
                   (&= (Ap Int:pred (@Ap Int:Succ $x)) $x)))
      "那么第二个等式将只对于形式为" $n:num "的" $x "得到满足, 这意味着程序将参数" $x "完全分解为"
      (Ap Int:Succ Int:Succ Int:Succ $..h Int:Succ Int:Zero) ", 然后去掉最后一个符号" Int:Succ
      "将其重构. 当然, 转而移除第一个会更加经济!")
   (Ssec "11.5.2" "列表")
   (P $U "是一个类型, 我们想要形成类型" (ListOf $U) ", 其对象是类型为" $U "的有限序列" List:u
      ". 我们有两个函数:"
      (Ul (Li "类型为" (ListOf $U) "的序列" (: $lp0 $rp0) ", 因而" (&= $S_1 $X) ";")
          (Li "将一个类型为" $U "的对象" $u "和一个序列" List:u "映射为" (tu0 $u $u_1 $..h $u_n)
              "的函数. 所以" (&= $S_2 (Arr $U $X $X)) ".")))
   (P "机械地应用一般的模式, 我们得到"
      (MB (Calc (list (ListOf $U) $def= (PI $X (Arr $X (@Arr $U $X $X) $X)))
                (list List:nil $def= (TLam2 $X (Arr $U $X $X) $x))
                (list (Ap List:cons $u $t) $def=
                      (TLam2 $X (Arr $U $X $X) (Ap $y $u (@Ap $t $X $x $y))))))
      "所以序列" List:u "由"
      (MB (TLam2 $X (Arr $U $X $X)
                 (Ap $y $u_1 (@Ap $y $u_2 (: $..h (@Ap $y $u_n $x) $..h)))))
      "表示, 将" $y "替换为" List:cons ", " $x "替换为" List:nil ", 我们认出它就是"
      (MB (Ap List:cons $u_1 (@Ap List:cons $u_2 (: $..h (@Ap List:cons $u_n List:nil) $..h))))
      "这最后一个项可以通过归约" (Ap List:u (@ (ListOf $U)) List:nil List:cons) "得到.")
   (P "列表的行为与整数的行为非常相似. 特别地, 我们有列表上的迭代: 如果" $W "是一个类型, " $w "的类型为" $W
      ", " $f "的类型为" (Arr $U $W $W) ", 那么对于类型为" (ListOf $U) "的" $t ", 我们可以定义类型为" $W
      "的项" (Ap Int:It $w $f $t) "为"
      (MB (&def= (Ap Int:It $w $f $t) (Ap $t $W $w $f)))
      "其满足"
      (MB (split32 (&~> (Ap Int:It $w $f List:nil) $w)
                   (&~> (Ap Int:It $w $f (@Ap List:cons $u $t))
                        (Ap $f $u (@Ap Int:It $w $f $t))))))
   (Exa (Ul (Li "对于所有形式为" List:u "的" $t ", " (&~> (Ap Int:It List:nil List:cons $t) $t) ".")
            (Li "如果" (&= $W (ListOf $V)) ", 其中" $V "是另一个类型, 并且"
                (&= $f (Lam2 $U $W (Ap List:cons (@Ap $g $x) $y))) ", 其中" $g "的类型为" (Arr $U $V)
                ", 那么很容易看出"
                (MB (&~> (Ap Int:It List:nil $f List:u)
                         (tu0 (Ap $g $u_1) $..h (Ap $g $u_n))))
                "{译注: 原文此处将" $f "中" $y "的类型写作" (ListOf $W) ", 但是" $f "的类型应为"
                (Arr $U $W $W) ", 故" $y "的类型应为" $W ", 即" (ListOf $V) ", 应为笔误.}")))
   (P "使用积类型, 我们可以得到一个递归算子 (按值的):"
      (MB (Calc (list (Ap Int:Elim $v $f List:nil) $~ $v)
                (list (Ap Int:Elim $v $f List:u) $~
                      (Ap $f $u_1 List:u2 (@Ap Int:Elim $v $f List:u2)))))
      "其中" $v "的类型为" $V ", 而" $f "的类型为" (Arr $U (ListOf $U) $V $V)
      ". 例如, 这使得我们能够以与前驱类似的方式, 定义通过移除首元素 (如果有的话) 而对列表进行的截断:"
      (MB (split32 (&= (Ap List:tail List:nil) List:nil)
                   (&= (Ap List:tail (@Ap List:cons $u $t)) $t)))
      "其中第二个等式只对于形式为" List:u "的" $t "得到满足.")
   (P "作为练习, 请通过迭代定义:"
      (Ul (Li (Em "拼接") ": "
              (&= (: List:u List:append (tu0 $v_1 $..h $v_m))
                  (tu0 $u_1 $..h $u_n $v_1 $..h $v_m)))
          (Li (Em "反转") ": " (&= (Ap List:reverse List:u) (tu0 $u_n $..h $u_1)))))
   (P (ListOf $U) "依赖于" $U ", 但是我们所给出的定义事实上对于" $U "是均匀的, 所以我们可以定义"
      (MB (Tab #:attr* '((columnspacing "0.4em 0.4em 1em")) "right center left left"
               (list List:Nil $= (TLAM $X (: List:nil (bra0 $X)))
                     (Txt "类型为" (PI $X (ListOf $X))))
               (list List:Cons $= (TLAM $X (: List:cons (bra0 $X)))
                     (Txt "类型为" (PI $X (Arr $X (ListOf $X) (ListOf $X))))))))
   (Ssec "11.5.3" "二叉树")
   (P "我们感兴趣的是有限二叉树. 为此, 我们有两个函数:"
      (Ul (Li "仅由其根构成的树, 所以" (&= $S_1 $X) ";")
          (Li "由两棵树构造一棵树, 所以" (&= $S_2 (Arr $X $X $X)) "."))
      (MB (Calc (list Type:Bintree $def= (PI $X (Arr $X (@Arr $X $X $X) $X)))
                (list List:nil $def= (TLam2 $X (Arr $X $X $X) $x))
                (list (Ap Tree:couple $u $v) $def=
                      (TLam2 $X (Arr $X $X $X)
                             (Ap $y (@Ap $u $X $x $y) (@Ap $v $X $x $y)))))))
   (P "于是, 树上的迭代由" (&def= (Ap Int:It $w $f $t) (Ap $t $W $w $f)) "定义, 其中" $W "是一个类型, " $w
      "的类型为" $W ", " $f "的类型为" (Arr $W $W $W) ", 而" $t "的类型为" Type:Bintree ". 它满足:"
      (MB (split32 (&~> (Ap Int:It $w $f List:nil) $w)
                   (&~> (Ap Int:It $w $f (@Ap Tree:couple $u $v))
                        (Ap $f (@Ap Int:It $w $f $u) (@Ap Int:It $w $f $v))))))
   (Ssec "11.5.4" "分支类型为" $U "的树")
   (P "有两个函数:"
      (Ul (Li "仅由其根构成的树, 所以" (&= $S_1 $X) ";")
          (Li "由一族树" (_ (par0 $t_u) (&in $u $U)) "构造一棵树, 所以"
              (&= $S_2 (Arr (@Arr $U $X) $X)) "."))
      (MB (Calc (list (Ap Type:Tree $U) $def= (PI $X (Arr $X (@Arr (@Arr $U $X) $X) $X)))
                (list List:nil $def= (TLam2 $X (Arr (@Arr $U $X) $X) $x))
                (list (Ap Tree:collect $f) $def=
                      (TLam2 $X (Arr (@Arr $U $X) $X)
                             (Ap $y (@LAM (^ $z $U) (Ap $f $z $X $x $y))))))))
   (P "(超限) 迭代由" (&def= (Ap Int:It $w $h $t) (Ap $t $W $w $h)) "定义, 其中" $W "是一个类型, " $w
      "的类型为" $W ", " $h "的类型为" (Arr (@Arr $U $W) $W) ", 而" $t "的类型为" (Ap Type:Tree $U)
      ". {译注: 原文此处将" $h "写作" $f ", 将" (Ap Type:Tree $U) "写作" Type:Bintree
      ", 应为笔误.} 它满足:"
      (MB (split32 (&~> (Ap Int:It $w $h List:nil) $w)
                   (&~> (Ap Int:It $w $h (@Ap Tree:collect $f))
                        (Ap $h (@LAM (x: $U) (Ap Int:It $w $h (@Ap $f $x))))))))
   (P "注意到" Type:Bintree "可以被当作具有布尔分支类型的树的类型来处理, 而无需实质性的改动.")
   (P "正如我们可以在" (ListOf $U) "中对" $U "进行抽象, 对于树而言同样的事情也是可能的. 这种抽象的潜力很好地展现了"
      $sysF "的模块性: 例如, 我们可以定义模块" (&= Tree:Collect (TLAM $X (: Tree:collect (bra0 $X))))
      ", 之后可以通过指定类型" $X "来使用它. 当然, 我们会在更加复杂的情形中看到这样做的价值: "
      "我们只编写一次程序, 但是它可以在各种各样的情况下被应用 (插入到其他模块之中).")
   (Sec "11.6" "Curry-Howard同构")
   (P $sysF "中的类型不是别的, 正是在" (Em "二阶") "进行量化的命题, 而我们已经为箭头建立的同构可以扩展到这些量词:"
      (MB (split32 (LRule $forall2I (Ded $A) (All $X $A))
                   (LRule $forall2E (Ded (All $X $A)) (subst $A $B $X))))
      "它们恰好对应于全称抽象和全称应用.")
   (P "如果类型为" $A "的" $t "表示演绎中位于" $forall2I "之上的部分, 那么" (TLAM $X $t)
      "表示整个演绎. 正如我们在这里可以看到的, 自然演绎中对于变量的通常限制 (" $X
      "在假设中不是自由的) 恰好对应于对形成全称抽象的限制.")
   (P "类似地, " $forall2E "对应于对类型" $B "的应用. 为了完全精确, 在" $X "不出现在" $A
      "中的情形下, 我们应该指明被代入的是什么" $B ".")
   (P "转换规则" (&~> (Ap (@TLAM $X $v) $U) (subst $v $U $X)) "恰好对应于我们对于自然演绎所想要的:"
      (MB (split16 (LRule $forall2E (LRule $forall2I (Ded $A) (All $X $A)) (subst $A $B $X))
                   (Mtext "转换为")
                   (Ded (subst $A $B $X)))))
   ))
