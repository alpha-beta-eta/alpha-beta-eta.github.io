#lang racket
(provide hott_rijke_p13)
(require SMathML "hott_rijke_defs.rkt")
;local notation
(define-sf*
  ($W:sf "W")
  ($tree "tree")
  ($sup:sf "sup")
  ($arity "arity")
  ($component "component")
  ($symbol:sf "symbol")
  ($is-constant "is-constant")
  ($is-empty "is-empty")
  ($Prop "Prop")
  ($refl-htpy "refl-htpy")
  ($refl-Eq "refl-Eq")
  ($equiv-eq "equiv-eq")
  ($eq-htpy "eq-htpy")
  ($is-small "is-small")
  ($node "node")
  ($bin-tree "bin-tree")
  ($Bin-Tree "Bin-Tree")
  ($ind-bool "ind-bool")
  ($hom:sf "hom"))
(define (WT A B) (appl $W:sf A B))
(define $WAB (WT $A $B))
(define $WAB^ (WT $A^ $B^))
(define (Tree x a) (appl $tree x a))
(define $Wfe (WT $f $e))
(define (Wfe x) (app $Wfe x))
(define $ind_W (_ $ind $W:sf))
(define $Eq_W (_ $Eq $W:sf))
(define $refl-Eq_W (_ $refl-Eq $W:sf))
(define $is-constant_W (_ $is-constant $W:sf))
(define $Prop_U (_ $Prop $Universe))
(define $tr_B (_ $trp $B))
(define $fib_f (_ $fib $f))
(define $fib_Wfe (_ $fib $Wfe))
(define (const x) (_ $const x))
(define (Inv_ e x) (_^ e x $-1))
(define $T2 (_ $T:bold $2))
(define $BS_2 (_ (It "BS") $2))
(define $dash (Mo "&ndash;"))
(define (Br2 a b) (bra0 (&cm a b)))
(define (Neg x) (: $neg x))
(define (NegNeg x) (: $neg $neg x))
(define $surj (Mo "&twoheadrightarrow;"))
(define $Box (Mo "&#9633;" #:attr* '((lspace "0") (rspace "0"))))
(define $BoxP (: $Box $P))
(define $prec (Mo "&prec;"))
(define $preceq (Mo "&preceq;"))
(define $npreceq (Mo "&npreceq;"))
(define-infix*
  (&prec $prec)
  (&preceq $preceq)
  (&npreceq $npreceq)
  (&bull $bull)
  (&surj $surj))
;(a)(b)... list whose labels start at the k-th letter
(define (EnumFrom k . li*)
  (keyword-apply
   Ul '(#:attr*) '(((style "list-style: none")))
   (for/list ((li (in-list li*)) (n (in-naturals k)))
     `(,(car li) ,(cadr li) ,(format "(~a) " (integer->char (+ 96 n))) . ,(cddr li)))))
(define (Fa b . body) (: (_ $forall (@ b)) (apply : body)))
(define (Exs b . body) (: (_ $exists (@ b)) (apply : body)))
;multisets
(define $U+ (^ $Universe $+))
(define $MU (_ $MM $Universe))
(define $MV (_ $MM $V:script))
(define $MU+ (_ $MM $U+))
(define $YU (_ $YY $Universe))
(define (MSet t . ctx*) (cur0 (: t (Mo "|") (apply &cm ctx*))))
(define $is-small_U (_ $is-small $Universe))
(define $is-small_MU (_ $is-small $MU))
(define $is-small_MV (_ $is-small $MV))
(define $SmallV (Sigma (Ty $X $MV) (app $is-small_MU $X)))
(define $SmallU (Sigma (Ty $Y $MU) (app $is-small_MV $Y)))
(define $fxA (MSet (app $f $x) (Ty $x $A)))
(define $gyB (MSet (app $g $y) (Ty $y $B)))
(define $x_n-1 (_ $x (&- $n $1)))
(define $x0..n (&cm $x_0 $..h $x_n))
(define $An (appl $A_n $x_0 $..h $x_n-1))
;polynomial functors
(define $P_AB (_ $P (&cm $A $B)))
(define (PAB x) (app $P_AB x))
(define $muX (_ $mu $X))
(define $muY (_ $mu $Y))
(define (Hom a b) (appl $hom:sf a b))
(define $Rk (appl $R:script $A $B))
;proof of the elementhood induction
(define $i^:h (app $i^ $h))
(define (WxP x body) (Pi (Ty x $WAB) body))
(define $BoxPy->Py (WxP $y (&-> (app $BoxP $y) (app $P $y))))
(define hott_rijke_p13
  (list
   (H2. "一般的归纳类型" #:id "ch-20")
   (P "本书中我们见过的大多数归纳类型都只有有限个构造子, 并且构造子的元数也都是有限的. "
      "例如, 类型" $NN "有两个构造子: 一个常量" $0_NN "和一个一元构造子" $succ_N
      ". 然而, 拥有非有限多个构造子, 而且构造子可能具有非有限的元数, 这并没有什么不可以. "
      "W-类型是一般的归纳类型, 它们有一个由构造子构成的类型, 而构造子的元数是类型. "
      "因此, W-类型由构造子的符号的类型" $A ", 以及" $A "上的一个类型族" $B
      "来指定, 其中" $B "指定了这些符号所代表的构造子的元数.")
   (P "W-类型的一个例子是有限分叉有根树的类型. 这个归纳类型对每个有限类型" $X
      "都有一个元数为" $X "的构造子. 换言之, 一棵有限分叉有根树是把有限多棵有限分叉有根树"
      "接到一个根上得到的. 因此, 根本身就是一棵有限分叉树, 它由空类型所对应的0元构造子得到; "
      "而如果我们有任意一个有限的有限分叉有根树族, 就可以把它们全部接到一个新的根上, "
      "从而把它们合成一棵有限分叉有根树.")
   ;section 20.1
   (H3. "良基树的类型" #:id "sec-20.1")
   ((Definition #:id "e-20.1.1")
    "考虑" $A "上的一个类型族" $B ". " (B "W-类型") $WAB "定义为一个归纳类型, 它带有构造子"
    (MB (Ty $tree (Pi (Ty $x $A) (&-> (@ (&-> (app $B $x) $WAB)) $WAB))) ".")
    "W-类型" $WAB "的归纳原理断言, 对于" $WAB "上的任意类型族" $P
    ", 任意依赖函数"
    (MB (Ty $h (Pi (Ty $x $A) (Pi (Ty $alpha (&-> (app $B $x) $WAB))
                                  (&-> (pare (Pi (Ty $y (app $B $x)) (app $P (app $alpha $y))))
                                       (app $P (Tree $x $alpha)))))))
    "{译注: 原文此处写作" (app $P (app $alpha $x)) ", 应为" (app $P (app $alpha $y))
    ".} 都确定一个依赖函数"
    (MB (Ty (app $ind_W $h) (Pi (Ty $x $WAB) (app $P $x))))
    "它满足判断相等"
    (MB (&jeq (appl $ind_W $h (Tree $x $alpha))
              (appl $h $x $alpha (Lam $y (appl $ind_W $h (app $alpha $y))))) ".")
    "W-类型的元素称为" (B "(良基)树") ".")
   ((Remark #:id "e-20.1.2")
    "有些作者把W-类型的构造子写作" $sup:sf ". 然而, 把" (Tree $a $alpha)
    "看作以" (Ty $y (app $B $a)) "为指标的元素族" (app $alpha $y)
    "的上确界, 这种直觉有些误导, 因为" (Tree $a $alpha) "并不满足上确界的定义性质.")
   ((Remark #:id "e-20.1.3")
    "当我们通过W-类型的归纳原理定义一个依赖函数"
    (MB (Ty $f (Pi (Ty $x $WAB) (app $P $x))))
    "时, 我们常常用模式匹配来展示这个定义. 这样的定义于是展示为"
    (MB (&:= (app $f (Tree $x $alpha))
             (appl $h $x $alpha (Lam $y (app $f (app $alpha $y))))) ",")
    "它包含了通过W-类型的归纳原理进行构造所需的全部信息. "
    "用模式匹配给出定义的优点是, 它们直接展示了所定义的函数的定义性判断相等.")
   ((Remark #:id "e-20.1.4")
    "对于任意" (Ty $x $A) ", 函数"
    (MB (Ty (app $tree $x) (&-> (@ (&-> (app $B $x) $WAB)) $WAB)))
    "接受一个以" (Ty $y (app $B $x)) "为指标的元素族" (Ty (app $alpha $y) $WAB)
    ", 并把它们汇集成一个元素" (Ty (Tree $x $alpha) $WAB) ". 由于元素" (Tree $x $alpha)
    "是由以" (Ty $y (app $B $x)) "为指标的" $WAB "的元素族" (app $alpha $y)
    "构造出来的, 我们说类型" (app $B $x) "是" (Tree $x $alpha) "的" (B "元数")
    ". 换言之, 有一个函数"
    (MB (Ty $arity (&-> $WAB $Universe)))
    "它由" (&:= (app $arity (Tree $x $alpha)) (app $B $x)) "给出. 元素" (Ty $x $A)
    "是运算" (Ty (app $tree $x) (&-> (@ (&-> (app $B $x) $WAB)) $WAB))
    "的" (B "符号") ". 注意, 可能有许多不同的符号" (Ty (&cm $x $y) $A)
    ", 使得运算" (app $tree $x) "和" (app $tree $y) "具有等价的元数, 即使得"
    (&simeq (app $B $x) (app $B $y)) "."
    (Br)
    "此外, " (Tree $x $alpha) "的" (B "分量") "是以" (Ty $y (app $B $x))
    "为指标的元素" (Ty (app $alpha $y) $WAB) ". 换言之, 我们有"
    (MB (Ty $component (Pi (Ty $w $WAB) (&-> (app $arity $w) $WAB))) ",")
    "它由" (&:= (app $component (Tree $x $alpha)) $alpha) "给出."
    (Br)
    "在" (app $B $x) "为空的特殊情形中, 以" (Ty $y (app $B $x)) "为指标的元素族"
    (Ty (app $alpha $y) $WAB) "恰好只有一个. 因此, 任何使得" (app $B $x)
    "为空的" (Ty $x $A) "都在W-类型" $WAB "中诱导出一个常量. 更确切地说, 如果给定一个映射"
    (Ty $h (&-> (app $B $x) $emptyT)) ", 那么我们可以定义" (B "常量")
    (MB (&:= (app $c_x $h) (Tree $x (&circ $ex-falso $h))) ".")
    "使得类型" (app $arity $w) "为空的元素" (Ty $w $WAB) "称为" $WAB "的" (B "常量")
    ". {译注: 原文此处和下面的定义中写作" (app $B (app $arity $w)) ", 但" (app $arity $w)
    "已经是一个类型, 应为" (app $arity $w) ".} 换言之, 谓词"
    (MB (Ty $is-constant_W (&-> $WAB $Prop_U)))
    "由" (&:= (app $is-constant_W $w) (app $is-empty (app $arity $w))) "定义."
    (Br)
    "另一方面, 如果每个类型" (app $B $x) "都有居留元, 那么就没有这样的常量, "
    "而我们将在下面的命题中看到, 在这种情形下W-类型" $WAB "是空的.")
   ((Proposition #:id "e-20.1.5")
    "考虑" $A "上的一个类型族" $B ". 那么以下条件等价:"
    (Enum "i"
          (Li "对每个" (Ty $x $A) ", 类型" (app $B $x) "是非空的.")
          (Li "W-类型" $WAB "是空的."))
    "特别地, 如果每个" (app $B $x) "都有居留元, 那么" $WAB "是空的.")
   ((proof)
    "为了证明 (i) 推出 (ii), 假设对每个" (Ty $x $A) ", " (NegNeg (@ (app $B $x)))
    "成立. 我们的目标是构造一个函数" (Ty $f (&-> $WAB $emptyT))
    ". 根据W-类型的归纳原理, 只需构造一个类型为"
    (MB (Pi (Ty $x $A) (Pi (Ty $alpha (&-> (app $B $x) $WAB))
                           (&-> (pare (Pi (Ty $y (app $B $x)) $emptyT)) $emptyT))))
    "的函数. 这个类型判断相等于类型"
    (MB (Pi (Ty $x $A) (Pi (Ty $alpha (&-> (app $B $x) $WAB)) (NegNeg (@ (app $B $x))))) ",")
    "因此我们由对每个" (Ty $x $A) ", " (NegNeg (@ (app $B $x)))
    "都成立这一假设得到所需的函数."
    (Br)
    "为了证明 (ii) 推出 (i), 假设" $WAB "是空的, 并设" (Ty $x $A) ". 为了证明"
    (NegNeg (@ (app $B $x))) "成立, 假设" (Neg (@ (app $B $x)))
    "成立. 换言之, 假设有一个函数" (Ty $h (&-> (app $B $x) $emptyT))
    ". 那么我们就有常量元素" (Ty (app $c_x $h) $WAB)
    ". 这是不可能的, 因为我们已经假设" $WAB "是空的.")
   ((Example #:id "e-20.1.6")
    "考虑" $bool "上的类型族" $P ", 它由"
    (MB (split16 (&:= (app $P $bfalse) $emptyT) (Txt "和") (&:= (app $P $btrue) $unit)))
    "给出. 我们断言W-类型" (&:= $N (WT $bool $P)) "等价于" $NN
    ". 其想法是, " (WT $bool $P) "的构造子" $tree
    "分裂成一个零元构造子, 其符号为" $bfalse ", 元数为" (&jeq (app $P $bfalse) $emptyT)
    ", 以及一个一元构造子, 其符号为" $btrue ", 元数为" (&jeq (app $P $btrue) $unit) "."
    (Br)
    "更形式地, 我们由"
    (MB (split16 (&:= $z (Tree $bfalse $ex-falso)) (Txt "和")
                 (&:= (app $s $x) (Tree $btrue (const $x)))))
    "定义零元素" (Ty $z $N) "和后继函数" (Ty $s (&-> $N $N))
    ". 这样, 我们就得到一个函数" (Ty $f (&-> $NN $N)) ", 它满足"
    (&jeq (app $f $0_NN) $z) "和" (&jeq (app $f (app $succ_N $n)) (app $s (app $f $n)))
    ". 它的逆" (Ty $g (&-> $N $NN)) "通过W-类型的归纳原理定义为"
    (MB (Tab "right center left"
             (list (app $g (Tree $bfalse $alpha)) $:= $0_NN)
             (list (app $g (Tree $btrue $alpha)) $:= (app $succ_N (app $g (app $alpha $star))))))
    "由这些定义立即可知, 对所有" (Ty $n $NN) "有" (&= (app $g (app $f $n)) $n)
    ". 剩下要对所有" (Ty $x $N) "构造一个identification "
    (Ty (app $p $x) (&= (app $f (app $g $x)) $x))
    ". 这样的identification是归纳地构造的. 首先, 由于对任意" (Ty $alpha (&-> $emptyT $N))
    "都有" (&= $ex-falso $alpha) ", 有一个identification"
    (MB (Ty (app $p (Tree $bfalse $alpha)) (&= (Tree $bfalse $ex-falso) (Tree $bfalse $alpha))) ".")
    "其次, 由于对任意映射" (Ty $alpha (&-> $unit $N)) "都有"
    (&= (const (app $alpha $star)) $alpha) ", 有一个identification"
    (MB (Ty (app $p (Tree $btrue $alpha))
            (&= (Tree $btrue (const (app $alpha $star))) (Tree $btrue $alpha))) ".")
    "这就完成了等价" (&simeq $NN $N) "的构造.")
   ((Example #:id "e-20.1.7")
    "考虑" $bool "上的类型族" $B ", 它由"
    (MB (split16 (&:= (app $B $bfalse) $emptyT) (Txt "和") (&:= (app $B $btrue) $bool)))
    "给出. 那么W-类型" (WT $bool $B) "等价于" (B "定向二叉有根树")
    "的类型, 也就是带有构造子"
    (MB (Tab "right center left"
             (list $node $: $T2)
             (list (Br2 $dash $dash) $: (&-> $T2 (@ (&-> $T2 $T2))))))
    "的归纳类型. 我们把等价" (&simeq $T2 (WT $bool $B)) "的构造留作"
    (ExRef "20.1" "(a)") ". 我们之所以把" $T2
    "的元素称为定向二叉有根树, 是因为在形如" (Br2 $T_1 $T_2)
    "的树中, 我们一眼就能看出哪个分支在左边, 哪个分支在右边.")
   ((Example #:id "e-20.1.8")
    "考虑类型" (&:= $A (&+ $unit $BS_2)) ", 其中" $BS_2
    "是2-元素类型的类型. 我们用模式匹配定义" $A "上的族" $B ":"
    (MB (Tab "right center left"
             (list (app $B (app $inl $x)) $:= $emptyT)
             (list (app $B (app $inr $X)) $:= $X)))
    "对于" $A "和" $B "的这种选取, W-类型" $WAB "就是" (B "二叉有根树")
    "的类型. 我们也可以把二叉有根树的类型表示为带有以下构造子的归纳类型:"
    (MB (Tab "right center left"
             (list $node $: $Bin-Tree)
             (list $bin-tree $: (Pi (Ty $X $BS_2) (&-> (^ $Bin-Tree $X) $Bin-Tree)))))
    "定向二叉有根树的类型和二叉有根树的类型之间有一个重要的质的区别. "
    "给定两棵不同的定向二叉有根树" $T_1 "和" $T_2 ", 两棵定向二叉有根树"
    (Br2 $T_1 $T_2) "和" (Br2 $T_2 $T_1) "也是不同的. 另一方面, 给定两棵二叉有根树"
    $T_1 "和" $T_2 ", 二叉有根树"
    (MB (Lines (appl $bin-tree $bool (appl $ind-bool $T_1 $T_2))
               (appl $bin-tree $bool (appl $ind-bool $T_2 $T_1))))
    "总是可以等同起来. 用" (ExRef "19.10") "的术语来说, " $Bin-Tree "的构造子" $bin-tree
    "可以等价地描述为" $Bin-Tree "上的一个交换二元运算.")
   ((Example #:id "e-20.1.9")
    "W-类型" (WT $NN $Fin) "是" (B "定向有限分叉有根树") "的类型. 另一方面, 我们把"
    (B "(无定向的)有限分叉有根树") "的类型定义为W-类型" (WT $FF $T:script)
    ". 定向和无定向的有限分叉有根树的类型之间的质的区别, "
    "与定向和无定向的二叉有根树的类型之间的质的区别是类似的. "
    "在定向有限分叉有根树的类型中, 我们记录了分支的次序, "
    "而在无定向的有限分叉有根树的类型中, 在相差一个置换的意义下具有相同分支的树之间有identification.")
   ;section 20.2
   (H3. "W-类型的观察相等" #:id "sec-20.2")
   (P "每个元素" (Ty $x $WAB) "都有符号" (Ty (app $symbol:sf $x) $A) "和一族分量"
      (Ty (app $component $x) (&-> (app $B (app $symbol:sf $x)) $WAB))
      ". 因此, 我们有一个映射"
      (MB (Ty $eta (&-> $WAB (Sigma (Ty $x $A) (@ (&-> (app $B $x) $WAB))))))
      "它由" (&:= (app $eta $x) (tu0 (app $symbol:sf $x) (app $component $x))) "给出.")
   ((Proposition #:id "e-20.2.1")
    "映射" (Ty $eta (&-> $WAB (Sigma (Ty $x $A) (@ (&-> (app $B $x) $WAB)))))
    "是一个等价.")
   ((proof)
    "我们由" (&:= (appl $epsilon $x $alpha) (Tree $x $alpha)) "定义"
    (MB (Ty $epsilon (&-> (pare (Sigma (Ty $x $A) (@ (&-> (app $B $x) $WAB)))) $WAB)) ".")
    $epsilon "是" $eta "的逆这一事实很容易得出.")
   (P "我们有一个等价"
      (MB (&simeq $WAB (Sigma (Ty $x $A) (@ (&-> (app $B $x) $WAB)))) ".")
      "这一事实提示了一种刻画" $WAB "的相等类型的方法. 事实上, 任何等价都是嵌入, 因此我们也有"
      (MB (&simeq (@ (&= $x $y)) (@ (&= (app $eta $x) (app $eta $y)))) ".")
      "后者是一个" Σ "-类型中的相等类型, 它可以被刻画为相等类型的" Σ
      "-类型. 因此我们在" $WAB "上定义如下的观察相等关系.")
   ((Definition #:id "e-20.2.2")
    "设" $A "和每个" (app $B $x) "都在" $Universe "中. 我们递归地定义一个二元关系"
    (MB (Ty $Eq_W (&-> $WAB $WAB $Universe)))
    "如下:"
    (MB (&:= (appl $Eq_W (Tree $x $alpha) (Tree $y $beta))
             (Sigma (Ty $p (&= $x $y))
                    (Pi (Ty $z (app $B $x))
                        (&= (app $alpha $z) (app $beta (appl $tr_B $p $z))))))))
   ((Theorem #:id "e-20.2.3")
    $WAB "上的观察相等关系" $Eq_W "是自反的, 并且对每个" (Ty (&cm $x $y) $WAB) ", 典范映射"
    (MB (&-> (@ (&= $x $y)) (appl $Eq_W $x $y)))
    "是一个等价.")
   ((proof)
    "元素" (Ty (app $refl-Eq_W $x) (appl $Eq_W $x $x)) "递归地定义为"
    (MB (&:= (app $refl-Eq_W (Tree $x $alpha)) (tu0 (_ $refl $x) (_ $refl-htpy $alpha))) ".")
    "这个自反性的证明诱导出典范映射" (&-> (@ (&= $x $y)) (appl $Eq_W $x $y))
    ". 为了证明它对每个" (Ty (&cm $x $y) $WAB)
    "都是等价, 我们应用相等类型的基本定理, 据此只需证明对每个" (Ty $x $WAB) ", 类型"
    (MB (Sigma (Ty $y $WAB) (appl $Eq_W $x $y)))
    "是可缩的. 收缩中心是序对" (tu0 $x (app $refl-Eq_W $x))
    ". 对于收缩, 我们必须构造一个函数"
    (MB (Ty $h (Pi (Ty $y $WAB) (Pi (Ty $p (appl $Eq_W $x $y))
                                    (&= (tu0 $x (app $refl-Eq_W $x)) (tu0 $y $p))))) ".")
    "根据W-类型的归纳原理, 只需定义"
    (MB (Ty (appl $h (Tree $y $beta) (tu0 $p $H))
            (&= (tu0 $x (tu0 $refl $refl-htpy)) (tu0 $y (tu0 $p $H)))) ".")
    "{译注: 原文此处写作" $:= ", 但右边是一个类型, 应为" $: ".} "
    "这里我们对" (Ty $p (&= $x $y)) "进行identification消去, 接着对同伦"
    (Ty $H (&htpy $alpha $beta)) "进行同伦归纳. 因此, 只需构造一个identification"
    (MB (&= (tu0 $x (tu0 $refl $refl-htpy)) (tu0 $x (tu0 $refl $refl-htpy))) ",")
    "而这由自反性即得.")
   ((Theorem #:id "e-20.2.4")
    "考虑类型" $A "上的一个类型族" $B ", 并设" (Ty $k $TT) "是一个截断层级. 如果" $A
    "是一个" (@ (&+ $k $1)) "-类型, 那么" $WAB "也是.")
   ((proof)
    "设" $A "是一个" (@ (&+ $k $1)) "-类型. 为了证明" $WAB "是一个" (@ (&+ $k $1))
    "-类型, 我们必须证明它的相等类型都是" $k "-类型. 证明是对" (Ty (&cm $x $y) $WAB)
    "进行归纳. 对于" (&jeq $x (Tree $a $alpha)) "和" (&jeq $y (Tree $b $beta))
    ", 我们有等价"
    (MB (&simeq (@ (&= (Tree $a $alpha) (Tree $b $beta)))
                (Sigma (Ty $p (&= $a $b))
                       (Pi (Ty $z (app $B $a))
                           (&= (app $alpha $z) (app $beta (appl $tr_B $p $z)))))))
    "注意, 由" $A "是" (@ (&+ $k $1)) "-类型的假设, 类型" (&= $a $b) "是一个" $k
    "-类型. 此外, 由归纳假设, 类型" (&= (app $alpha $z) (app $beta (appl $tr_B $p $z)))
    "是一个" $k "-类型. 因此, 所展示的等价右边的类型是一个" $k "-类型, 这就完成了证明.")
   ;section 20.3
   (H3. "W-类型的函子性" #:id "sec-20.3")
   ((Definition #:id "e-20.3.1")
    "考虑" $A "上的一个类型族" $B ", 以及" $A^ "上的一个类型族" $B^
    ". 此外, 考虑一个映射" (Ty $f (&-> $A^ $A)) ", 以及一个以" (Ty $x $A^) "为指标的等价族"
    (MB (Ty $e_x (&simeq (app $B^ $x) (app $B (app $f $x)))) ".")
    "那么我们归纳地定义W-类型之间的映射" (Ty $Wfe (&-> $WAB^ $WAB)) "如下:"
    (MB (&:= (Wfe (Tree $x $alpha))
             (Tree (app $f $x) (&circ $Wfe $alpha (Inv_ $e $x)))) ".")
    "{译注: 原文此处写作" (WT $f $g) ", 应为" $Wfe ".}")
   ((Lemma #:id "e-20.3.2")
    "对于W-类型的任意态射" (Ty $Wfe (&-> $WAB^ $WAB)) ", 以及任意"
    (Ty (Tree $x $alpha) $WAB) ", 有一个等价"
    (MB (&simeq (app $fib_Wfe (Tree $x $alpha))
                (&c* (app $fib_f $x) (Pi (Ty $b (app $B $x)) (app $fib_Wfe (app $alpha $b))))) "."))
   ((proof)
    "首先注意, 根据" (Ref "e-20.2.3") "中对" $WAB "的相等类型的刻画, 纤维"
    (app $fib_Wfe (Tree $x $alpha)) "与类型"
    (MB (Lines (Sigma (Ty $x^ $A^) (Sigma (Ty $alpha^ (&-> (app $B^ $x^) $WAB^))
                                          (Sigma (Ty $p (&= (app $f $x^) $x)) (Mrow))))
               (Ind 4 (Pi (Ty $b (app $B (app $f $x^)))
                          (&= (Wfe (app $alpha^ (app (Inv_ $e $x^) $b)))
                              (app $alpha (appl $tr_B $p $b)))))))
    "之间有一个等价. 通过重新排列" Σ "-类型, 我们看到这个类型等价于类型"
    (MB (Lines (Sigma (Ty (tu0 $x^ $p) (app $fib_f $x))
                      (Sigma (Ty $alpha^ (&-> (app $B^ $x^) $WAB^)) (Mrow)))
               (Ind 4 (Pi (Ty $b (app $B (app $f $x^)))
                          (&= (Wfe (app $alpha^ (app (Inv_ $e $x^) $b)))
                              (app $alpha (appl $tr_B $p $b)))))))
    "因此, 只需对每个" (Ty (tu0 $x^ $p) (app $fib_f $x)) "证明类型"
    (MB (Sigma (Ty $alpha^ (&-> (app $B^ $x^) $WAB^))
               (Pi (Ty $b (app $B (app $f $x^)))
                   (&= (Wfe (app $alpha^ (app (Inv_ $e $x^) $b)))
                       (app $alpha (appl $tr_B $p $b))))))
    "等价于类型" (Pi (Ty $b (app $B $x)) (app $fib_Wfe (app $alpha $b)))
    ". 由于我们有一个identification " (Ty $p (&= (app $f $x^) $x)) "和一个等价"
    (Ty (_ $e $x^) (&simeq (app $B^ $x^) (app $B (app $f $x^))))
    ", 由此可知上面的类型等价于类型"
    (MB (Sigma (Ty $alpha^ (&-> (app $B $x) $WAB^))
               (Pi (Ty $b (app $B $x)) (&= (Wfe (app $alpha^ $b)) (app $alpha $b)))) ".")
    "根据" Π "对" Σ "的分配律, 即根据" (Ref "e-13.2.1") ", 这个类型等价于类型"
    (MB (Pi (Ty $b (app $B $x)) (Sigma (Ty $w $WAB^) (&= (Wfe $w) (app $alpha $b)))) ",")
    "这就完成了证明.")
   ((Theorem #:id "e-20.3.3")
    "考虑W-类型的一个态射" (Ty $Wfe (&-> (WT $A^ $B^) $WAB)) ". 如果映射"
    (Ty $f (&-> $A^ $A)) "是" $k "-截断的, 那么映射" $Wfe "也是. 特别地, 如果" $f
    "是等价或嵌入, 那么" $Wfe "也是. {译注: 原文此处把两个映射写作"
    (Ty $Wfe (&-> $WAB (WT $A^ $B^))) "和" (Ty $f (&-> $A $A^))
    ", 方向与" (Ref "e-20.3.1") "相反, 应为笔误.}")
   ((proof)
    "设映射" $f "是" $k "-截断的. 我们将递归地证明W-类型上的态射" $Wfe "的纤维是"
    $k "-截断的. 我们在" (Ref "e-20.3.2") "中看到有一个等价"
    (MB (&simeq (app $fib_Wfe (Tree $x $alpha))
                (&c* (app $fib_f $x) (Pi (Ty $b (app $B $x)) (app $fib_Wfe (app $alpha $b))))) ".")
    "由假设, 类型" (app $fib_f $x) "是" $k "-截断的, 而由归纳假设, 每个类型"
    (MB (app $fib_Wfe (app $alpha $b)))
    "都是" $k "-截断的, 所以断言成立.")
   ;section 20.4
   (H3. "W-类型上的属于关系" #:id "sec-20.4")
   (P "W-类型" $WAB "的元素是由以某个" (Ty $x $A) "的类型" (app $B $x) "为指标的"
      $WAB "的元素族构造出来的. 更确切地说, 对于每个" (Ty (Tree $x $alpha) $WAB)
      ", 我们有一个以" (Ty $y (app $B $x)) "为指标的元素族"
      (MB (Ty (app $alpha $y) $WAB) ".")
      "因此, 对每个" (Ty $y (app $B $x)) ", 我们可以说" (app $alpha $y) "在"
      (Tree $x $alpha) "中. 更抽象地, 我们可以在" $WAB "上定义一个属于关系.")
   ((Definition #:id "e-20.4.1")
    "给定一个W-类型" $WAB ", 以及一个既包含" $A "又包含族" $B "中每个类型的宇宙"
    $Universe ", 我们定义一个取值为类型的关系"
    (MB (Ty $in (&-> $WAB $WAB $Universe)) ",")
    "它由" (&:= (@ (&in $x (Tree $a $alpha)))
                (Sigma (Ty $y (app $B $a)) (&= (app $alpha $y) $x))) "给出.")
   (P "利用" $WAB "上的属于关系, 我们可以把归纳原理重新表述为一种或许更容易辨认的形式:")
   ((Theorem #:id "e-20.4.2")
    "对于" $WAB "上的任意类型族" $P ", 有一个函数"
    (MB (Ty $i (&-> (pare (WxP $x (&-> (pare (WxP $y (&-> (@ (&in $y $x)) (app $P $y))))
                                       (app $P $x))))
                    (pare (WxP $x (app $P $x))))))
    "{译注: 原文此处的上式右端写作" (Pi (Ty $x $X) (app $P $x)) ", 应为"
    (Pi (Ty $x $WAB) (app $P $x)) ".} 它带有一个identification"
    (MB (&= (appl $i $h $x) (appl $h $x (Lam $y (Lam $e (appl $i $h $y))))))
    "对每个" (Ty $h (WxP $x (&-> (pare (WxP $y (&-> (@ (&in $y $x)) (app $P $y)))) (app $P $x))))
    "以及每个" (Ty $x $WAB) "成立.")
   ((proof)
    "对于" $WAB "上的任意类型族" $P ", 我们首先定义" $WAB "上的一个新的类型族" $BoxP
    ", 它由"
    (MB (&:= (app $BoxP $x) (WxP $y (&-> (@ (&in $y $x)) (app $P $y)))))
    "给出. 族" (app $BoxP $x) "带有一个映射"
    (MB (Ty $eta (&-> (pare (WxP $x (app $P $x))) (pare (WxP $x (app $BoxP $x))))))
    "它由" (&:= (appl $eta $f $x $y $e) (app $f $y)) "给出. 反过来, 对于每个"
    (Ty $h $BoxPy->Py) ", 有一个映射"
    (MB (Ty (app $epsilon $h) (&-> (pare (WxP $y (app $BoxP $y))) (pare (WxP $x (app $P $x))))))
    "它由" (&:= (appl $epsilon $h $g $x) (appl $h $x (app $g $x)))
    "给出. 注意, 归纳原理现在可以表述为"
    (MB (Ty $i (&-> (pare $BoxPy->Py) (pare (WxP $x (app $P $x))))) ",")
    "而计算规则断言"
    (MB (&= (appl $i $h $x) (appl $h $x (appl $eta (app $i $h) $x))) ".")
    "在证明归纳原理之前, 我们先证明一个中间断言: 有一个函数"
    (MB (Ty $i^ (&-> (pare $BoxPy->Py) (pare (WxP $x (app $BoxP $x))))))
    "它对每个" (Ty $h $BoxPy->Py) ", 以及每对带有" (Ty $e (&in $y $x)) "的"
    (Ty (&cm $x $y) $WAB) ", 都带有一个identification"
    (MB (Ty (appl $j^ $h $x $y $e) (&= (appl $i^ $h $x $y $e) (appl $h $y (appl $i^ $h $y)))) ".")
    $i^ "和" $j^ "都用模式匹配定义:"
    (MB (Tab "right center left"
             (list (appl $i^ $h (Tree $a $f) (app $f $b) (tu0 $b $refl)) $:=
                   (appl $h (app $f $b) (appl $i^ $h (app $f $b))))
             (list (appl $j^ $h (Tree $a $f) (app $f $b) (tu0 $b $refl)) $:= $refl)))
    "现在我们定义" (&:= (app $i $h) (appl $epsilon $h $i^:h)) ". 注意我们有判断相等"
    (MB (Tab "right center left"
             (list (appl $i $h $x) $jeq (appl $epsilon $h $i^:h $x))
             (list "" $jeq (appl $h $x (appl $i^ $h $x)))))
    "和"
    (MB (Tab "right center left"
             (list (appl $h $x (Lam $y (Lam $e (appl $i $h $y)))) $jeq
                   (appl $h $x (Lam $y (Lam $e (appl $epsilon $h $i^:h $y)))))
             (list "" $jeq (appl $h $x (Lam $y (Lam $e (appl $h $y (appl $i^ $h $y))))))))
    "因此计算规则由identification"
    (MB (Lines (Ty (app (_ $ap (app $h $x))
                        (app $eq-htpy (Lam $y (app $eq-htpy (appl $j^ $h $x $y)))))
                   (Mrow))
               (Ind 4 (&= (appl $h $x (appl $i^ $h $x))
                          (appl $h $x (Lam $y (Lam $e (appl $h $y (appl $i^ $h $y)))))))))
    "满足.")
   ;section 20.5
   (H3. "外延W-类型" #:id "sec-20.5")
   (P "人们很容易认为, 一个元素" (Ty $w $WAB) "完全由那些带有证明" (&in $z $w) "的元素"
      (Ty $z $WAB) "确定. 然而, 情况未必如此. 例如, 一个W-类型" $WAB "可能有"
      (Em "两个") "一元构造子, 比如当" (&:= $A (&+ $unit $bool)) ", 且" $A "上的族" $B "由"
      (MB (Tab "right center left"
               (list (app $B (app $inl $x)) $:= $emptyT)
               (list (app $B (app $inr $y)) $:= $unit)))
      "给出时. 如果我们把" $WAB "的两个一元构造子记作" $f "和" $g
      ", 那么我们看到, 对于任意元素" (Ty $w $WAB) ", 元素"
      (MB (split16 (&:= $u (Tree (app $inr $bfalse) (const $w))) (Txt "和")
                   (&:= $v (Tree (app $inr $btrue) (const $w)))))
      "都只含有元素" $w ". 然而, 元素" $u "和" $v "在" $WAB "中是不同的.")
   (P "类似的情况也发生在定向二叉有根树的类型中. 给定两棵二叉有根树" $S "和" $T
      ", 有两种方式把" $S "和" $T "组合成一棵新的二叉树: 我们有" (Br2 $S $T) "和"
      (Br2 $T $S) ". 两者都恰好含有元素" $S "和" $T
      ", 但它们是不同的. 尽管如此, 有许多重要的W-类型, 其中的元素" $w
      "由元素" (&in $z $w) "唯一确定. 这样的W-类型称为外延的.")
   ((Definition #:id "e-20.5.1")
    "如果典范映射"
    (MB (&-> (@ (&= $x $y)) (Pi (Ty $z $WAB) (&simeq (@ (&in $z $x)) (@ (&in $z $y))))))
    "是一个等价, 我们就说W-类型" $WAB "是" (B "外延的") ".")
   (P "在下面的定理中, 我们给出有居留元的外延W-类型的一个精确刻画.")
   ((Theorem #:id "e-20.5.2")
    "考虑一个有居留元的W-类型" $WAB ". 那么以下条件等价:"
    (Enum "i"
          (Li "W-类型" $WAB "是外延的.")
          (Li "族" $B "是" (B "泛等的") ", 意思是对每个" (Ty (&cm $x $y) $A) ", 映射"
              (MB (Ty $tr_B (&-> (@ (&= $x $y)) (@ (&simeq (app $B $x) (app $B $y))))))
              "是一个等价.")))
   ((Remark #:id "e-20.5.3")
    "注意, 如果W-类型" $WAB "是空的, 那么它空虚地是外延的. 然而, 我们在"
    (Ref "e-20.1.5") "中看到, " $A "上任何由有居留元的类型构成的族" $B
    "都会产生一个空的W-类型" $WAB ", 所以如果" $WAB "是空的, 就没有希望证明" $B
    "是一个泛等的族."
    (Br)
    "我们还注意到, " $A "上的类型族" $B "是泛等的当且仅当映射" (Ty $B (&-> $A $Universe))
    "是一个嵌入. 换言之, " (Ref "e-20.5.2") "中的断言是: 一个有居留元的W-类型" $WAB
    "是外延的当且仅当" $B "是" $Universe "的子宇宙" $A "上的典范类型族.")
   ((proof)
    "我们首先证明 (ii) 等价于如下性质:"
    (Ul #:attr* '((style "list-style: none"))
        (Li "(ii&prime;) 对每个" (Ty $x $WAB) "和每个" (Ty $y $A) ", 映射"
            (MB (Ty $tr_B (&-> (@ (&= (app $symbol:sf $x) $y))
                               (@ (&simeq (app $B (app $symbol:sf $x)) (app $B $y))))))
            "是一个等价."))
    "显然, (ii) 推出 (ii&prime;). 对于逆命题, 我们使用" $WAB
    "有居留元这一假设. 由于 (ii) 中的性质是一个命题, 我们可以假设有一个元素" (Ty $w $WAB)
    ". 利用" $w ", 我们对每个" (Ty $x $A) "得到元素"
    (MB (Ty (Tree $x (const $w)) $WAB) ".")
    (Tree $x (const $w)) "的符号是" $x ", 因此 (ii&prime;) 成立这一假设推出映射"
    (&-> (@ (&= $x $y)) (@ (&simeq (app $B $x) (app $B $y))))
    "是一个等价. 这就证明了 (ii) 等价于 (ii&prime;). 剩下要证明 (i) 等价于 (ii&prime;)."
    (Br)
    "设" (Ty $x $WAB) ". 根据相等类型的基本定理, W-类型" $WAB "是外延的当且仅当对任意"
    (Ty $x $WAB) ", 全空间"
    (MB (Sigma (Ty $y $WAB) (Pi (Ty $z $WAB) (&simeq (@ (&in $z $x)) (@ (&in $z $y))))))
    "是可缩的. 当" $x "具有" (Tree $a $alpha) "的形式时, 类型" (&in $z $x)
    "恰好就是纤维" (app (_ $fib $alpha) $z) ". 利用这一观察, 我们看到上面的类型等价于类型"
    (MBL "(&lowast;)"
         (Sigma (Ty $b $A) (Sigma (Ty $beta (&-> (app $B $b) $WAB))
                                  (Pi (Ty $z $WAB) (&simeq (app (_ $fib $alpha) $z)
                                                           (app (_ $fib $beta) $z))))) ".")
    "由" (ExRef "13.15" "(c)") "可知, 这个类型等价于类型"
    (MB (Sigma (Ty $y $A) (Sigma (Ty $beta (&-> (app $B $y) $WAB))
                                 (Sigma (Ty $e (&simeq (app $B $x) (app $B $y)))
                                        (&htpy $alpha (&circ $e $beta))))) ".")
    "注意, 对任意等价" (Ty $e (&simeq (app $B $x) (app $B $y))) ", 类型"
    (Sigma (Ty $beta (&-> (app $B $y) $WAB)) (&htpy $alpha (&circ $e $beta)))
    "都是可缩的. 因此, 上面的类型是可缩的当且仅当类型"
    (MB (Sigma (Ty $y $A) (&simeq (app $B $x) (app $B $y))))
    "是可缩的, 而这又成立当且仅当对所有" (Ty $y $A) ", 映射"
    (&-> (@ (&= $x $y)) (@ (&simeq (app $B $x) (app $B $y)))) "都是等价.")
   ((Example #:id "e-20.5.4")
    (Ref "e-20.1.6") "中的类型" $N ", " (Ref "e-20.1.8") "中的二叉有根树的类型, 以及"
    (Ref "e-20.1.9") "中的有限分叉有根树的类型, 都是外延W-类型的例子. 另一方面, "
    (Ref "e-20.1.7") "中的定向二叉有根树的类型和" (Ref "e-20.1.9")
    "中的定向有限分叉有根树的类型都不是外延的.")
   ;section 20.6
   (H3. "类型论中的Russell悖论" #:id "sec-20.6")
   (P "Russell悖论告诉我们, 不可能有一个由所有集合构成的集合. 如果有这样一个集合" $S
      ", 那么我们就可以构成集合"
      (MB (&:= $R (cur0 (: (&in $x $S) (Mo "|") (&!in $x $x)))) ",")
      "对它我们有" (&<-> (&in $R $R) (&!in $R $R))
      ", 矛盾. 为了在类型论中重现Russell悖论, 我们首先回顾类型论的判断" (Ty $a $A)
      "与集合论的命题" (&in $x $y) "之间的一个关键差别. 尽管判断" (Ty $a $A)
      "在类型论中扮演着与属于关系类似的角色, 类型与它们的元素是根本不同的实体, "
      "而在Zermelo-Fraenkel集合论中只有集合, 并且对任意两个集合" $x "和" $y
      "都可以构成命题" (&in $x $y) ". 在类型论中, 宇宙上没有类似于属于关系的关系.")
   (P "然而, 我们在" (Ref "sec-20.4") "中已经看到, 可以在任意W-类型上定义一个属于关系. "
      "{译注: 原文此处写作Section 20.5, 但属于关系是在20.4节定义的.} "
      "我们将利用W-类型" (WT $Universe $T:script)
      "上的这个属于关系推导出一个类似于Russell悖论的悖论, 并且我们将看到" $Universe
      "不能等价于" $Universe "中的一个类型.")
   (P "类型" (WT $Universe $T:script)
      "还拥有许多进一步的结构. 事实上, 它可以用来在类型论中编码构造性集合论. "
      "然而, 它与通常的集合论有一个显著的差别: 属于关系是取值为类型的. 换言之, "
      (&in $x $y) "成立的方式可能有许多种. 因此类型" (WT $Universe $T:script)
      "也称为" (B "多重集") "的类型. 它首先由Aczel在 [1] 中研究, 在 [11] 中得到改进, "
      "而在泛等数学的框架中, Gylterud在 [14] 中对它进行了广泛的研究.")
   ((Definition #:id "e-20.6.1")
    "考虑一个带有泛类型族" $T:script "的宇宙" $Universe ". 我们定义类型"
    (MB (&:= $MU (WT $Universe $T:script)) ",")
    $MU "的元素称为" (B "" $Universe "中的多重集") ". 我们把形如" (Tree $A $f)
    "的" $Universe "中的多重集写成"
    (MB $fxA ".")
    "更一般地, 给定上下文" (&cm (Ty $x_0 $A_0) $..h (Ty $x_n $An))
    "中的一个元素" (Ty (appl $t $x0..n) $MU) ", 其中每个" $A_i "都在" $Universe
    "中, 我们把形如"
    (MB (app $tree (tu0 (: (Sigma (Ty $x_0 $A_0) $..c) $An)
                        (Lam (tu0 $x0..n) (appl $t $x0..n)))))
    "的" $Universe "中的多重集写成"
    (MB (MSet (appl $t $x0..n) (Ty $x_0 $A_0) $..h (Ty $x_n $An)) ".")
    (Br)
    "给定" $Universe "中的多重集" (&jeq $X $fxA) ", " $X "的" (B "基数") "是类型" $A
    ", 而" $X "的" (B "元素") "是对每个" (Ty $x $A) "的" $Universe "中的多重集"
    (app $f $x) "."
    (Br)
    "用多重集的记号, 属于关系" (Ty $in (&-> $MU $MU $U+)) "由"
    (MB (&jeq (@ (&in $X $gyB)) (Sigma (Ty $y $B) (&= (app $g $y) $X))))
    "定义. 换言之, 多重集" $X "在一个形如" $gyB "的多重集中, 当且仅当" $X
    "带有一个元素" (Ty $y $B) "和一个identification " (&= (app $g $y) $X)
    ". 由" (Ref "e-20.5.2") "和泛等公理, 多重集的W-类型是外延的.")
   (P "回忆" (Ref "e-17.1.3") ": 对于宇宙" $Universe ", 如果类型" $A "带有一个类型为"
      (MB (&:= (app $is-small_U $A) (Sigma (Ty $X $Universe) (&simeq $A $X))))
      "的元素, 我们就说" $A "是(本质上)" $Universe "-小的. 本节的目标是通过Russell悖论证明宇宙"
      $Universe "不是" $Universe "-小的, 即不可能有一个带有等价" (&simeq $Universe $U)
      "的类型" (Ty $U $Universe) ". 我们将对多重集使用一个类似的小性条件.")
   ((Definition #:id "e-20.6.2")
    "设" $Universe "和" $V:script "是宇宙. 如果类型" $A "是" $Universe "-小的, 并且" $V:script
    "中的每个多重集" (app $f $x) "都是" $Universe "-小的, 我们就说" $V:script "中的多重集"
    $fxA "是" (B "" $Universe "-小的") ". 换言之, 类型族"
    (MB (Ty $is-small_MU (&-> $MV (&sqcup $V:script $U+))))
    "由"
    (MB (&:= (app $is-small_MU $fxA)
             (&c* (app $is-small_U $A) (Pi (Ty $x $A) (app $is-small_MU (app $f $x))))))
    "递归地定义.")
   (P "在重现Russell悖论之前, 我们需要小性的相当多的性质. 我们从一个简单的引理开始.")
   ((Lemma #:id "e-20.6.3")
    "考虑" $V:script "中的一个" $Universe "-小的多重集" $fxA ", 并设" $B "是" $A
    "上的一个由" $Universe "-小的类型构成的族. 那么多重集"
    (MB (MSet (app $f $x) (Ty $x $A) (Ty $y (app $B $x))))
    "也是" $Universe "-小的.")
   ((proof)
    "如果多重集" $fxA "是" $Universe "-小的, 那么类型" $A "是" $Universe "-小的. 由" $B
    "是" $Universe "-小类型的族这一假设, 以及" $Universe "-小类型对" Σ
    "-类型的形成封闭这一事实, 可知类型"
    (MB (Sigma (Ty $x $A) (app $B $x)))
    "是" $Universe "-小的. 此外, 由于每个" (app $f $x) "都是" $Universe "-小的, 我们得出多重集"
    (MSet (app $f $x) (Ty $x $A) (Ty $y (app $B $x))) "是" $Universe "-小的.")
   (P "下面这个引理的主要目的是要知道, 当属于关系应用于" $Universe
      "-小的多重集时, 它取值于" $Universe "-小的类型. 我们将用泛等公理来证明这一事实.")
   ((Proposition #:id "e-20.6.4")
    "考虑两个泛等宇宙" $Universe "和" $V:script ", 并设" $X "和" $Y "是" $V:script "中的" $Universe
    "-小的多重集. 我们作出两个断言:"
    (Enum "i"
          (Li "类型" (&= $X $Y) "是" $Universe "-小的.")
          (Li "类型" (&in $X $Y) "是" $Universe "-小的.")))
   ((proof)
    "对于第一个断言, 设" (&jeq $X $fxA) ", 并设" (&jeq $Y $gyB)
    ". 证明是通过归纳进行的. 借助" (Ref "e-20.2.3") "可知, 类型" (&= $X $Y) "等价于类型"
    (MB (Sigma (Ty $p (&= $A $B)) (Pi (Ty $x $A) (&= (app $f $x) (app $g (appl $equiv-eq $p $x))))) ".")
    "{译注: 原文这里和下面都写作" (app $g (app $equiv-eq $p)) ", 漏掉了参数" $x ".} "
    "类型" (&= $A $B) "是" $Universe "-小的, 因为它等价于类型" (&simeq $A $B) ", 而后者是"
    $Universe "-小的. 因此, 只需证明对每个" (Ty $p (&= $A $B)) ", 类型"
    (MB (Pi (Ty $x $A) (&= (app $f $x) (app $g (appl $equiv-eq $p $x)))))
    "是" $Universe "-小的. 这里我们进行identification消去, 而由归纳假设, 类型"
    (Pi (Ty $x $A) (&= (app $f $x) (app $g $x))) "是" $Universe
    "-小类型的积. 这就完成了第一个断言的证明."
    (Br)
    "对于第二个断言, 设" (&jeq $Y $gyB) ". 那么类型"
    (MB (Sigma (Ty $y $B) (&= (app $g $y) $X)))
    "是以一个" $Universe "-小类型为指标的" $Universe "-小类型的依赖和, 它也是" $Universe
    "-小的.")
   (P $V:script "中的多重集" $fxA "是" $Universe "-小的这一条件提示, " $Universe "中有一个与之"
      (Q "等价") "的多重集.")
   ((Definition #:id "e-20.6.5")
    "给定两个宇宙" $Universe "和" $V:script ", 我们归纳地定义从" $V:script "中的" $Universe "-小多重集到"
    $Universe "中的多重集的一个" (B "包含函数")
    (MB (Ty $i (&-> (pare $SmallV) $MU)) ",")
    "它由"
    (MB (&:= (app $i $fxA) (MSet (app $i (app $f (app (^ $e $-1) $y))) (Ty $y $B))))
    "给出, 其中" $fxA "是任意这样的多重集: 类型" $A "带有一个到" $Universe
    "中某个" $B "的等价" (Ty $e (&simeq $A $B)) ", 并且对每个" (Ty $x $A) ", " $V:script
    "中的多重集" (app $f $x) "是" $Universe "-小的.")
   ((Proposition #:id "e-20.6.6")
    "从" $V:script "中的" $Universe "-小多重集到" $Universe "中的多重集的包含函数" $i
    "满足以下性质:"
    (Enum "i"
          (Li "对于" $V:script "中的每个" $Universe "-小的多重集" $X ", " $Universe "中的多重集"
              (app $i $X) "是" $V:script "-小的.")
          (Li "诱导映射"
              (MB (&-> (pare $SmallV) (pare $SmallU)))
              "是一个等价."))
    "因此, 包含函数" $i "是一个嵌入.")
   ((proof)
    "为了看出对于" $V:script "中的每个" $Universe "-小多重集" $fxA ", " (app $i $fxA)
    "都是" $V:script "-小的, 注意, " $fxA "是" $Universe "-小的这一假设给了我们一个等价"
    (Ty $e (&simeq $A $B)) ", 以及对每个" (Ty $x $A) "的一个元素"
    (Ty (app $H $x) (app $is-small_MU (app $f $x))) ". 类型" $B "是" (app $i $fxA)
    "的指标类型, 而" $B "是" $V:script "-小的, 因为它等价于" $V:script "中的类型" $A
    ". 此外, 由归纳假设, 每个多重集" (app $i (app $f (app (^ $e $-1) $y))) "都是" $V:script
    "-小的. 这就完成了第一个断言的证明."
    (Br)
    "因此我们有包含函数"
    (MB (split8 (pare $SmallV)
                (Munderover (Mo "&leftrightarrows;" #:attr* '((stretchy "true") (minsize "3em")))
                            (sm $i) (sm $i))
                (pare $SmallU)))
    "为了看出映射" $i "和" $i "是互逆的, 只需证明" (&= (app $i (app $i $X)) $X)
    ". 这可以由下面的计算通过归纳得出, 其中我们假设有一个到" $Universe "中的某个" $B
    "的等价" (Ty $e (&simeq $A $B)) "."
    (MB (Tab "right center left"
             (list (app $i (app $i $fxA)) $jeq
                   (app $i (MSet (app $i (app $f (app (^ $e $-1) $y))) (Ty $y $B))))
             (list "" $jeq
                   (MSet (app $i (app $i (app $f (app (^ $e $-1) (app $e $x))))) (Ty $x $A)))
             (list "" $= (MSet (app $i (app $i (app $f $x))) (Ty $x $A)))
             (list "" $= (: $fxA $period))))
    "对于最后一个断言, 注意我们已经把" $i "分解为一个等价后接一个嵌入"
    (MB (&-> (pare $SmallV) (pare $SmallU) $MU) ",")
    "{译注: 原文此处最后一项写作" $MV ", 应为" $MU ".} 因此" $i "是一个嵌入.")
   (P "此外, 嵌入" $i "在多重集上的属于关系上诱导出等价.")
   ((Proposition #:id "e-20.6.7")
    "考虑" $Universe "中的一个多重集" $X "和" $V:script "中的一个多重集" $Y ". 此外, 设" $X
    "是" $V:script "-小的, 并且" $Y "是" $Universe "-小的. 那么我们有"
    (MB (&simeq (@ (&in (app $i $X) $Y)) (@ (&in $X (app $i $Y)))) "."))
   ((proof)
    "设" (&jeq $X $fxA) ", " (&jeq $Y $gyB) ". 由" $Y "是" $Universe
    "-小的这一假设, 我们有一个到" $Universe "中的类型" $B^ "的等价" (Ty $e (&simeq $B $B^))
    ". 于是我们有等价"
    (MB (Tab "right center left"
             (list (&in (app $i $X) $gyB) $jeq (Sigma (Ty $y $B) (&= (app $g $y) (app $i $X))))
             (list "" $simeq (Sigma (Ty $y $B) (&= (app $i (app $g $y)) $X)))
             (list "" $simeq (Sigma (Ty $y^ $B^) (&= (app $i (app $g (app (^ $e $-1) $y^))) $X)))
             (list "" $jeq (: (&in $X (app $i $Y)) $period)))))
   (P "现在我们差不多可以重现Russell悖论了. 我们还需要一个要素: 泛树, 即由"
      $Universe "中所有多重集构成的多重集.")
   ((Definition #:id "e-20.6.8")
    "设" $Universe "是一个宇宙. 我们把" $U+ "中的多重集"
    (MB (&:= $YU (MSet (app $i $X) (Ty $X $MU))))
    "定义为" (B "泛树") $YU ", 其中" (Ty $i (&-> $MU $MU+)) "是由" $Universe
    "中每个多重集都是" $U+ "-小的这一事实给出的, 从" $Universe "中的多重集到" $U+
    "中的多重集的包含.")
   ((Proposition #:id "e-20.6.9")
    "考虑两个宇宙" $Universe "和" $V:script ", 并设" $Universe "以及每个" (Ty $X $Universe)
    "都是" $V:script "-小的. 那么泛树" $YU "也是" $V:script "-小的.")
   ((proof)
    "为了证明泛树" (MSet (app $i $X) (Ty $X $MU)) "是" $V:script "-小的, 我们首先必须证明类型"
    $MU "是" $V:script "-小的. 这可以由一个更一般的事实得出: " $V:script
    "-小类型构成的子宇宙对W-类型的形成封闭. 事实上, 如果类型" $A "是" $V:script "-小的, 并且对每个"
    (Ty $x $A) ", " (app $B $x) "是" $V:script "-小的, 那么我们有一个到" $V:script "中的类型" $A^
    "的等价" (Ty $alpha (&simeq $A $A^)) ", 并且对每个" (Ty $x^ $A^) ", 我们有一个到"
    $V:script "中的类型的等价" (&simeq (app $B (app (^ $alpha $-1) $x^)) (app $B^ $x^))
    ". 这些等价诱导出一个到类型" $WAB^ "的等价"
    (MB (&simeq $WAB $WAB^) ",")
    "而" $WAB^ "在" $V:script "中. 这就证明了" $MU "是" $V:script "-小的."
    (Br)
    "剩下要证明, 对每个" (Ty $X $MU) ", " $U+ "中的多重集" (app $i $X) "是" $V:script
    "-小的. 等价地, 我们必须证明" $Universe "中的每个多重集" $X "都是" $V:script
    "-小的. 这由递归得出: 给定一个多重集" $fxA ", 由假设类型" $A "是" $V:script
    "-小的, 而由归纳假设, 多重集" (app $f $x) "是" $V:script "-小的.")
   (P "我们终于准备好运用" (B "Russell悖论")
      "来证明一个泛等宇宙不能等价于它所包含的任何类型.")
   ((Theorem #:id "e-20.6.10")
    "考虑一个泛等宇宙" $Universe ". 那么" $Universe "不可能是" $Universe "-小的.")
   ((proof)
    "假设" $Universe "是" $Universe "-小的, 并考虑" $U+ "中的多重集"
    (MB (&:= $R (MSet (app $i $X) (Ty $X $MU) (Ty $H (&!in $X $X)))) ",")
    "其中" (Ty $i (&-> $MU $MU+)) "是由" $Universe "中每个多重集都是" $U+
    "-小的这一事实给出的, 从" $Universe "中的多重集到" $U+ "中的多重集的包含."
    (Br)
    "首先, 我们注意到" $R "是" $Universe "-小的. 这由" (Ref "e-20.6.3")
    "得出, 这里用到了由" (Ref "e-20.6.9") "可知泛树" (MSet (app $i $X) (Ty $X $MU))
    "是" $Universe "-小的这一事实, 以及由" (Ref "e-20.6.4") "可知" (&in $X $X) "是"
    $Universe "-小的这一事实."
    (Br)
    "由于" $R "是" $Universe "-小的, 有一个多重集" (Ty $R^ $MU) "使得"
    (&= (app $i $R^) $R) ". 现在可知"
    (MB (Tab "right center left"
             (list (&in $R $R) $simeq
                   (Sigma (Ty $X $MU) (Sigma (Ty $H (&!in $X $X)) (&= (app $i $X) $R))))
             (list "" $simeq (Sigma (Ty $X $MU) (Sigma (Ty $H (&!in $X $X)) (&= $X $R^))))
             (list "" $simeq (&!in $R^ $R^))
             (list "" $simeq (: (&!in $R $R) $period))))
    "在第二步中我们用到了" (Ref "e-20.6.6") ", 我们在那里证明了" $i
    "是一个嵌入, 而在最后一步中我们用到了" (Ref "e-20.6.7")
    ". 现在我们得到了一个矛盾, 因为由" (ExRef "4.3" "(a)")
    "可知, 没有类型(逻辑上)等价于它自己的否定.")
   (H3 "习题")
   ((Ex "20.1")
    (Enum "a"
          (Li "设" (Ty $B (&-> $bool $Universe)) "是" (Ref "e-20.1.7")
              "中定义的类型族. 构造一个等价"
              (MB (&simeq $T2 (WT $bool $B)) "."))
          (Li "证明" (WT $bool $B) "不是外延的.")))
   ((Ex "20.2")
    "证明对于任意泛等宇宙" $Universe ", 不存在带有满射" (&surj $Universe $U)
    "的类型" (Ty $U $Universe) ".")
   ((Ex "20.3")
    "对于" $A "上的类型族" $B ", 设每个" (app $B $x) "都是空的. 证明类型" $WAB
    "等价于类型" $A ".")
   ((Ex "20.4")
    (Enum "a"
          (Li "证明对于任意类型" $A "上的任意类型族" $B ", " $WAB "上的属于关系" $in
              "是反自反的.")
          (Li "利用上一个事实以及" (Ref "e-20.6.7") ", 给出不存在带有等价"
              (&simeq $Universe $U) "的类型" (Ty $U $Universe) "这一事实的第二个证明.")))
   ((Ex "20.5")
    "对于每个" (Ty $x $WAB) ", 设" (Ty (&< $x (@ $dash)) (&-> $WAB $Universe))
    "是由以下构造子归纳生成的类型族:"
    (MB (Tab "right center left"
             (list $i $: (WxP $y (&-> (@ (&in $x $y)) (@ (&< $x $y)))))
             (list $j $: (Pi (Ty (&cm $y $z) $WAB)
                             (&-> (@ (&in $y $z)) (@ (&-> (@ (&< $x $y)) (@ (&< $x $z)))))))))
    (Enum "a"
          (Li "证明取值为类型的关系" $< "是传递的和反自反的.")
          (Li "设类型" $WAB "有居留元, 并设存在一个元素" (Ty $a $A) "使得" (app $B $a)
              "有居留元. 证明以下条件等价:"
              (Enum "i"
                    (Li "对所有" (Ty (&cm $x $y) $WAB) ", 类型" (&< $x $y) "是一个命题.")
                    (Li "对所有" (Ty (&cm $x $y) $WAB) ", 类型" (&in $x $y) "是一个命题.")
                    (Li "类型" $A "是一个集合, 并且对所有" (Ty $a $A) ", 类型" (app $B $a)
                        "是一个命题."))
              "因此, 一般而言, " $< "并不是一个取值为命题的关系.")
          (Li "证明" $WAB "满足以下" (B "强归纳原理") ": 对于" $WAB
              "上的任意类型族" $P ", 如果有一个函数"
              (MB (Ty $h (WxP $x (&-> (pare (WxP $y (&-> (@ (&< $y $x)) (app $P $y))))
                                       (app $P $x)))) ",")
              "那么就有一个函数" (Ty $f (WxP $x (app $P $x))) ", 它带有一个identification"
              (MB (&= (app $f $x) (appl $h $x (Lam $y (Lam $p (app $f $y))))))
              "对所有" (Ty $x $WAB) "成立.")
          (Li "证明不可能有元素序列" (Ty $x (&-> $NN $WAB)) ", 使得对所有" (Ty $n $NN)
              "都有" (&< (_ $x (&+ $n $1)) $x_n) ".")))
   ((Ex "20.6")
    "(Awodey, Gambino, Sojakova [2]) 对于" $A "上的任意类型族" $B ", "
    (B "多项式自函子") $P_AB "按"
    (MB (&:= (PAB $X) (Sigma (Ty $x $A) (^ $X (app $B $x)))) ",")
    "作用于类型, 并把映射" (Ty $h (&-> $X $Y)) "映到映射"
    (MB (Ty (PAB $h) (&-> (PAB $X) (PAB $Y))))
    "它由" (&:= (appl $P_AB $h (tu0 $x $alpha)) (tu0 $x (&circ $h $alpha)))
    "定义. 此外, 有一个典范映射"
    (MB (&-> (@ (&htpy $h $h^)) (@ (&htpy (PAB $h) (PAB $h^)))))
    "它把同伦" (Ty $H (&htpy $h $h^)) "映到同伦" (Ty (PAB $H) (&htpy (PAB $h) (PAB $h^))) "."
    (Br)
    "如果类型" $X "带有一个映射"
    (MB (Ty $mu (&-> (PAB $X) $X)) ",")
    "就说" $X "带有多项式自函子" $P_AB "的一个" (B "代数结构") ". 因此, 多项式自函子"
    $P_AB "的" (B "代数") "是序对" (tu0 $X $mu) ", 其中" $X "是一个类型, 而"
    (Ty $mu (&-> (PAB $X) $X)) ". 注意, 由" (Ref "e-20.2.1") ", " $WAB "带有" $P_AB
    "的一个代数结构."
    (Br)
    "给定多项式自函子" $P_AB "的两个代数" $X "和" $Y ", 如果映射" (Ty $h (&-> $X $Y))
    "带有一个同伦, 见证正方形"
    (CD 260 150
        `((px . ,(N 60 30 (PAB $X) #:w 60))
          (py . ,(N 200 30 (PAB $Y) #:w 60))
          (x . ,(N 60 120 $X #:w 20))
          (y . ,(N 200 120 $Y #:w 20)))
        (E 'px 'py (sm (PAB $h)) #:side 1)
        (E 'px 'x (sm $muX) #:side 1)
        (E 'py 'y (sm $muY) #:side -1)
        (E 'x 'y (sm $h) #:side -1))
    "交换, 我们就说" $h "带有一个" (B "代数同态结构") ". 因此, " $P_AB
    "的代数同态的类型" (Hom (tu0 $X $muX) (tu0 $Y $muY)) "定义为"
    (MB (&:= (Hom (tu0 $X $muX) (tu0 $Y $muY))
             (Sigma (Ty $h (&-> $X $Y)) (&htpy (&circ $h $muX) (&circ $muY (PAB $h))))) ".")
    (Enum "a"
          (Li "对于任意" (Ty (&cm (tu0 $x $alpha) (tu0 $y $beta)) (PAB $X)) ", 构造一个等价"
              (MB (&simeq (@ (&= (tu0 $x $alpha) (tu0 $y $beta)))
                          (Sigma (Ty $p (&= $x $y)) (&htpy $alpha (&circ $beta (app $tr_B $p))))) "."))
          (Li "对于" $P_AB "的代数的任意两个态射"
              (Ty (&cm (tu0 $f $K) (tu0 $g $L)) (Hom (tu0 $X $muX) (tu0 $Y $muY)))
              ", 构造一个等价"
              (MB (&simeq (@ (&= (tu0 $f $K) (tu0 $g $L)))
                          (Sigma (Ty $H (&htpy $f $g))
                                 (&htpy (&bull $K (@ (&cdot $muY (PAB $H))))
                                        (&bull (@ (&cdot $H $muX)) $L)))) "."))
          (Li "证明带有在" (Ref "e-20.2.1") "中构造的典范" $P_AB "-代数结构" $epsilon
              "的W-类型" $WAB "是一个" (B "(同伦)初始" $P_AB "-代数") ", 意思是对每个"
              $P_AB "-代数" (tu0 $X $mu) ", 类型"
              (MB (Hom (tu0 $WAB $epsilon) (tu0 $X $mu)))
              "是可缩的.")))
   ((Ex "20.7")
    "考虑" (B "秩比较关系") (Ty $preceq (&-> $WAB (@ (&-> $WAB $Prop_U))))
    ", 它由"
    (MB (&:= (@ (&preceq (Tree $a $alpha) (Tree $b $beta)))
             (Fa (Ty $x (app $B $a)) (Exs (Ty $y (app $B $b))
                                          (&preceq (app $alpha $x) (app $beta $y))))))
    "递归定义. 如果" (&preceq $x $y) "成立, 我们就说" $x "的" (B "秩低于") $y
    ". 此外, 我们由"
    (MB (&:= (@ (&prec $x $y)) (Exs (&in $z $y) (&preceq $x $z))))
    "定义" $WAB "上的" (B "严格秩比较关系") $prec ". 如果" (&prec $x $y) "成立, 我们就说"
    $x "的" (B "秩严格低于") $y "."
    (Enum "a"
          (Li "证明秩比较关系定义了" $WAB "上的一个预序, 即证明" $preceq
              "是自反的和传递的. 此外, 证明以下性质, 其中" $< "是" (ExRef "20.5")
              "中定义的" $WAB "上的严格序:"
              (Enum "i"
                    (Li (&<-> (@ (&preceq $x $y))
                              (Fa (&< $x^ $x) (Exs (&< $y^ $y) (&preceq $x^ $y^)))))
                    (Li (&-> (@ (&< $x $y)) (@ (&preceq $x $y))))
                    (Li (&-> (@ (&< $x $y)) (@ (&npreceq $y $x))))
                    (Li (&<-> (app $is-constant_W $x) (Fa (Ty $y $WAB) (&preceq $x $y))) ".")))
          (Li "证明" $WAB "上的关系" $prec "是" $WAB
              "上的一个严格序, 即证明它是反自反的和传递的. 此外, 证明以下性质:"
              (Enum "i"
                    (Li (&-> (@ (&< $x $y)) (@ (&prec $x $y))))
                    (Li (&-> (@ (&prec $x $y)) (@ (&preceq $x $y))))
                    (Li (Fa (&preceq $y $y^) (Fa (&preceq $x^ $x)
                                                 (&-> (@ (&prec $x $y)) (@ (&prec $x^ $y^))))) "."))))
    "由于" $preceq "定义了" $WAB "上的一个预序, 由此可知预序" (tu0 $WAB $preceq)
    "有一个" (ExRef "18.6") "意义下的偏序集反射. 我们将把"
    (MB (Ty $eta (&-> (tu0 $WAB $preceq) (tu0 $Rk $preceq))))
    "写作" (tu0 $WAB $preceq) "的偏序集反射及其商映射. 我们把偏序集"
    (tu0 $Rk $preceq) "称为W-类型" $WAB "的" (B "秩偏序集") "."
    (EnumFrom 3
          (Li "证明如果每个" (app $B $x) "都是有限的, 那么秩偏序集" (tu0 $Rk $preceq)
              "要么是空偏序集, 要么是只有一个元素的偏序集, 要么同构于偏序集"
              (tu0 $NN $<=) ".")
          (Li "证明严格序" $prec "可以扩张为" $Rk "上的一个具有以下性质的关系" $prec ":"
              (Enum "i"
                    (Li "对每个" (Ty (&cm $x $y) $WAB) ", 我们有"
                        (&<-> (@ (&prec $x $y)) (@ (&prec (app $eta $x) (app $eta $y)))) ".")
                    (Li "对每个" (Ty (&cm $x $y) $Rk) ", 我们有"
                        (&-> (@ (&prec $x $y)) (@ (&preceq $x $y))) ".")
                    (Li "关系" $prec "在" $Rk "上是传递的和反自反的."))
              "我们将把严格有序集" (tu0 $Rk $prec) "称为W-类型" $WAB "的"
              (B "(严格)秩") ".")
          (Li "如果对于" $X "上的任意命题族" $P ", 蕴涵"
              (MB (&-> (pare (Fa (Ty $x $X) (&-> (pare (Fa (&< $y $x) (app $P $y))) (app $P $x))))
                       (Fa (Ty $x $X) (app $P $x))))
              "成立, 就说一个" (B "严格有序集") (tu0 $X $<) ", 即带有一个取值为命题的传递且反自反的关系"
              $< "的集合" $X ", 是" (B "良基的") ". 证明" $WAB "的秩" (tu0 $Rk $prec) "是良基的.")
          (Li "如果对任意" (Ty (&cm $x $y) $X) ", 逻辑等价"
              (MB (&<-> (@ (&= $x $y)) (Fa (Ty $z $X) (&<-> (@ (&< $z $x)) (@ (&< $z $y))))))
              "成立, 就说一个严格有序集" (tu0 $X $<) "是" (B "外延的") ". 证明" $WAB "的秩"
              (tu0 $Rk $prec) "是外延的.")))
   ))
