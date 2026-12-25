#lang racket
(provide introduction_to_logical_relations_p3)
(require SMathML "introduction_to_logical_relations_defs.rkt")
;svg helpers
(define (:math x y #:anchor [anchor "middle"] #:w [w 160] #:h [h 30] . x*)
  (define x0 (case anchor (("start") x) (("end") (- x w)) (else (- x (/ w 2)))))
  (define justify (case anchor (("start") "flex-start") (("end") "flex-end") (else "center")))
  `(foreignObject ((x ,(number->string x0)) (y ,(number->string (- y (/ h 2))))
                   (width ,(number->string w)) (height ,(number->string h)))
                  (div ((style ,(string-append
                                 "display: flex; align-items: center; height: 100%; white-space: nowrap; justify-content: "
                                 justify)))
                       . ,x*)))
(define (Svg* w h . svg*)
  `(svg ((width ,(number->string w)) (height ,(number->string h))
         (viewBox ,(format "0 0 ~a ~a" w h))
         (style "display: block; margin: auto"))
        (defs ()
              (marker ((id "ilr-arrow") (viewBox "0 0 10 10") (refX "9") (refY "5")
                       (markerWidth "7") (markerHeight "7") (orient "auto-start-reverse"))
                      (path ((d "M0,0 L10,5 L0,10 z")))))
        . ,svg*))
(define (:path d #:arrow? [arrow? #f])
  `(path ((d ,d) (fill "none") (stroke "black") (stroke-width "1.2")
          . ,(if arrow? '((marker-end "url(#ilr-arrow)")) '()))))
(define (:ln x1 y1 x2 y2)
  `(line ((x1 ,(number->string x1)) (y1 ,(number->string y1))
          (x2 ,(number->string x2)) (y2 ,(number->string y2))
          (stroke "black") (stroke-width "1"))))
(define (:tick x y) (:ln x (- y 5) x (+ y 5)))
;local notation
(define $MuT (Mu $alpha $tau))
(define $a->a (&-> $alpha $alpha))
(define $MuA (Mu $alpha $a->a))
(define $unr (Sb $tau (&/ $MuT $alpha)))
(define $k-j (k- $j))
(define $k-i (k- $i))
(define $k-j1 (k- $j_1))
(define $k-i-1 (k- $i $1))
(define $j+1 (&+ $j $1))
(define $k+1 (&+ $k $1))
(define $j-i (&- $j $i))
(define $tau1->tau2 (&-> $tau_1 $tau_2))
(define $refT (RefT $tau))
(define (Cf h e) (Conf h e))
(define (Wl W l) (app W l))
(define (XiW W l) (Xi (Wl W l)))
(define $Lgx (Lam $x (Ap $not $x)))
(define $xvx (Lam $x $e))
(define (Pt k x) (tu0 k x))
(define $ge (app $gamma $e))
(define $dge (Deref $ge))
(define $rge (RefE $ge))
(define $foldge (FoldE $ge))
(define $h:lv (ext $h^^ $l $v))
(define $W:l (ext $W^^ $l (app $xi^-1 (VV $tau))))
(define $int->int (&-> $Int $Int))
(define $refInt (RefT $int->int))
(define $tref (RefT $tau))
(define $knotfn (Lam $n $Int (@ (Ap (Deref $x) $0))))
(define $knotfn:l (Lam $n $Int (@ (Ap (Deref $l) $0))))
(define $Lknot (Lam $x (RefT (@ $tau)) (Ap $Landins $knot)))
(define $Lknot:app (Ap (@ $Lknot) (@ (RefE $dummy))))
(define $hl:d (ext $h $l $dummy))
(define $hl:k (ext $h $l $knotfn:l))
(define (Cx . b*) (apply &cm b*))
(define $x:ref (&: $x $tref))
(define (Vx ctx j) (Vd (&sc ctx $emp) j))
(define introduction_to_logical_relations_p3
  (list
   (H2. "递归类型与步索引" #:id "recursive-types")
   (P "考虑无类型" $lambda "演算中的如下程序:"
      (MB (&= Ω (Ap (@ (Lam $x (Ap $x $x))) (@ (Lam $x (Ap $x $x))))))
      Ω "的求值的第一小段是一次" $beta "归约, 接着是一次代换, 在那时我们又回到了" Ω
      ". 换言之, " Ω "的求值发散. 此外, 不可能给" Ω
      "指派一个类型 (同样, 感兴趣的读者可以试着指派一个类型来验证这一点). "
      "它不能被指派一个类型, 这一点很难让人感到意外, 因为我们之前证明了简单类型" $lambda
      "演算是强规范化的, 所以如果我们能给" Ω "指派一个类型, 那么它就不会发散.")
   (P "为了给" Ω "定型, 我们需要递归类型. 如果我们能够给" Ω "定型, 那么我们就没有强规范化 (因为"
      Ω "不是强规范化的). 借助递归类型, 我们可以给本质上是归纳的结构定型, 例如列表, 树和流. "
      "在一个类ML的语言中, 树类型的声明看起来是这样的:"
      (CodeB "type tree = Leaf
          | Node of int * tree * tree")
      "在Java中, 我们可以定义一个树类, 它有一个int字段和两个用于子树的tree字段:"
      (CodeB "class Tree {
  int value;
  Tree left, right;
}")
      "换言之, 我们可以在常见的编程语言中定义树, 但在" $lambda
      "演算中却无法定义它们. 让我们通过考虑定义树需要哪些性质, 来尝试为递归类型找到一个合理的定义. "
      "我们想要一个类型, 它可以要么是一个结点, 要么是一片叶子. 叶子可以用unit来表示 "
      "(在我们的树中, 叶子不携带任何信息), 而结点是一个int和若干树的积. 我们用和类型把这两个构造放在一起:"
      (MB (&= $tree (&+ $unit (@ (&c* $Int $tree $tree)))))
      "这正是我们想要的, 但这个定义就其本身而言不是良基的. 我们在定义类型" $tree ", 但" $tree
      "出现在定义的右边, 这使得它是循环的. 我们不写" $tree ", 而是使用一个类型变量" $alpha ":"
      (MB (Tab "right center left"
               (list $alpha $= (&+ $unit (@ (&c* $Int $alpha $alpha))))
               (list $ $= (&+ $unit (@ (&c* $Int (@ (&c* $Int $alpha $alpha)) (@ (&c* $Int $alpha $alpha))))))
               (list $ $..v $)))
      "上面这些等式的所有边都是相等的, 而且它们都是树. 我们可以继续下去, 得到一个无穷的方程组. "
      "如果我们不断地把" $alpha "的定义代换进" $alpha
      ", 我们就会不断得到越来越大的类型. 所有这些类型都是树, 而且它们都是有限的. "
      "如果我们对这个过程取极限, 那么最终就得到一棵无穷的树, 而这棵树就是我们在概念上心中所想的那棵树. "
      "所以我们需要的是上面这个方程的不动点.")
   (P "让我们定义一个我们想为之寻找不动点的递归函数:"
      (MB (&= $F (Lam (&: $alpha $type) (&+ $unit (@ (&c* $Int $alpha $alpha))))))
      "我们想要不动点, 而按照定义, 它是满足如下条件的" $t
      (MB (&= $t (app $F $t)))
      "所以我们想要"
      (MB (&= $tree (app $F $tree)))
      "这个函数的不动点写作:"
      (MB (Mu $alpha (app $F $alpha)))
      "这里" $mu "是一个不动点类型构造子. 由于上面这个东西按定义就是不动点, 它应当等于把" $F
      "应用于它所得的结果:"
      (MB (&= (Mu $alpha (app $F $alpha)) (app $F (Mu $alpha (app $F $alpha)))))
      "现在让我们把" (app $F $alpha) "代换为" $tau ", 使它看起来更像类型一些."
      (MB (&= $MuT (app $F $MuT)))
      "右边其实就是" $tau ", 只不过其中的" $alpha "被代换成了" $MuT
      " {译注: 原文写作" (Q "τ with μα. τ substituted with τ")
      ", 最后的" $tau "应为" $alpha ".}:"
      (MB (&= $MuT $unr))
      "我们把递归类型" $MuT "引入我们的语言. 有了递归类型, 我们可以把视角转移到展开的版本" $unr
      ", 也可以收缩回原来的类型. 把类型展开称为" (Code "unfold") ", 收缩称为" (Code "fold") "."
      (Svg* 340 100
            (:math 70 50 #:w 80 $MuT)
            (:math 260 50 #:w 120 $unr)
            (:path "M 95 38 Q 165 0 225 34" #:arrow? #t)
            (:math 165 12 #:w 80 $unfold:tt)
            (:path "M 225 64 Q 165 100 95 66" #:arrow? #t)
            (:math 165 88 #:w 80 $fold:tt))
      "有了递归类型, 我们现在可以定义我们的树类型了:"
      (MB (: $tree $=def (Mu $alpha (&+ $unit (@ (&c* $Int $alpha $alpha)))))))
   (P "当我们处理一个递归类型时, 我们需要能够打开这个类型并使用" $mu "之下的任何东西. 假设我们有一个类型为"
      $tree "的表达式" $e ". 我们需要能够分辨它是一片叶子还是一个结点. 为此, 我们需要窥视" $mu
      "之下的东西, 这是用" (Code "unfold") "来完成的. " (Code "unfold")
      "给我们一个表达式, 其类型被展开了一层. 也就是说, 是同一个表达式, 但其中的" $alpha "被代换成了"
      $tree "的定义, 并且外层的" (: $mu $alpha $.) "被去掉了. 外层的" (: $mu $alpha $.)
      "没有了之后, 我们就可以对和类型进行匹配, 以找出它是一片叶子还是一个结点. "
      "当我们处理完这个类型之后, 我们可以把它" (Code "fold") "回去, 得到原来的树类型."
      (MB (Tab #:attr* '((rowspacing "0.4em")) "center"
               (list (&= $tree (Mu $alpha (&+ $unit (@ (&c* $Int $alpha $alpha))))))
               (list (: $fold:tt (Mo "&udarr;" #:attr* '((lspace "0.4em") (rspace "0.4em"))) $unfold:tt))
               (list (&+ $unit (@ (&c* $Int (@ (Mu $alpha (&+ $unit (@ (&c* $Int $alpha $alpha)))))
                                       (@ (Mu $alpha (&+ $unit (@ (&c* $Int $alpha $alpha))))))))))))
   (P "这一类递归类型被称为" (Em "同构递归类型") ", 因为在" $MuT "与它的展开" $unr "之间存在一个同构.")
   (H3. (: "带有递归类型的简单类型" $lambda "演算") #:id "stlc-mu")
   (P "带有递归类型的STLC的句法定义如下:"
      (MB (Gram (list $tau $::= (Alt $..h $MuT))
                (list $e $::= (Alt $..h (FoldE $e) (UnfoldE $e)))
                (list $v $::= (Alt $..h (FoldE $v)))
                (list $E $::= (Alt $..h (FoldE $E) (UnfoldE $E)))))
      "此外, 加入如下的求值规则:"
      (MB (Rl #f (&-> (UnfoldE (@ (FoldE $v))) $v)))
      "最后, 加入如下的定型判断:"
      (Rules
       (split16
        (Rl (RLabel "T-Fold") (Vd Γ (&: $e $unr)) (Vd Γ (&: (FoldE $e) $MuT)))
        (Rl (RLabel "T-Unfold") (Vd Γ (&: $e $MuT)) (Vd Γ (&: (UnfoldE $e) $unr)))))
      "这一扩展使我们能够为整数列表定义一个类型:"
      (MB (: (Ap $Int $list) $=def (Mu $alpha (&+ $unit (@ (&c* $Int $alpha))))))
      "在带有递归类型的" $lambda "演算中, " Ω "函数具有类型"
      (&-> (@ (Mu $alpha $a->a)) (@ (Mu $alpha $a->a)))
      ". 不过, 我们确实需要稍微改写它, 因为它应用了一个在" $mu "之下找到的函数, 所以它必须先把它展开:"
      (MB (&= Ω (Lam $x (Mu $alpha $a->a) (Ap (@ (UnfoldE $x)) $x))))
      "确实可以给这个版本的" Ω "定型:"
      (MB (Rl #f
              (Rl #f
                  (Rl #f
                      (Rl #f (Vd (&: $x $MuA) (&: $x $MuA)))
                      (Vd (&: $x $MuA) (&: (UnfoldE $x) (&-> $tau_2 (@ $MuA)))))
                  (Rl #f (Vd (&: $x $MuA) (&: $x $tau_2)))
                  (Vd (&: $x $MuA) (&: (Ap (@ (UnfoldE $x)) $x) $MuA)))
              (Vd0 (&: Ω (&-> (@ $MuA) (@ $MuA))))))
      "其中" (&= $tau_2 $MuA) ".")
   (H3. "一个步索引的逻辑谓词" #:id "step-indexed")
   (P "作为构造值解释的一次天真的初次尝试, 我们可以试试:"
      (MB (&= (VV $MuT) (setI (FoldE $v) (&in (UnfoldE (@ (FoldE $v))) (EE $unr)))))
      "我们可以稍微简化一下这个定义; 首先我们使用" (UnfoldE (@ (FoldE $v))) "归约到" $v
      "这一事实. 接着我们使用" $v "必须是一个值这一事实, 以及我们希望" $v "在" $unr
      "的表达式解释中这一事实. 通过展开表达式解释的定义, 我们得出只需要求" $v
      "在同一个类型的值解释中即可. 经过这些简化, 我们得到如下定义:"
      (MB (&= (VV $MuT) (setI (FoldE $v) (&in $v (VV $unr)))))
      "然而, 这不是一个良基的定义. 值解释是在类型上归纳地定义的, 但" $unr
      "并不是一个在结构上比" $MuT "更小的类型.")
   (P "为了解决这个问题, 我们用一个自然数" $k "来索引解释, 我们把它写作:"
      (MB (&= (VVk $k $tau) (setI $v $..h)))
      "因此" (&in $v (VVk $k $tau)) "读作" (Q $v "在" $k "步内属于" $tau "的解释.")
      " 我们按如下方式来解读它: 给定一个值, 它是一个" $k
      "步或更少步的求值的一部分 (意思是, 这个值被填进一个程序上下文, 并且所得的表达式求值不到" $k
      "步), 那么这个值将具有类型" $tau ". 如果我们在一个求值超过" $k
      "步的程序上下文中使用同一个值, 那么我们可能会注意到这个值并不具有类型" $tau
      ", 这意味着我们可能会卡住. 这给了我们一个近似的保证.")
   (P "我们把步数用作一个归纳的度量, 以使我们的定义是良基的. "
      "也就是说, 我们首先在步索引上归纳地定义解释, 然后在类型结构上进行内层的归纳. "
      "让我们从把步索引加到我们现有的值解释上开始:"
      (MB (Tab "right center left"
               (list (VVk $k $bool) $= (en0 $true:tt $false:tt))
               (list (VVk $k $tau1->tau2) $=
                     (setI (Lam $x $tau_1 $e)
                           (Fa (&<= $j $k) (Fa (&in $v (VVk $j $tau_1)) (&in (Sb1 $e $v $x) (EEk $j $tau_2))))))))
      $true:tt "和" $false:tt "对于任何" $k "都在" $bool "的值解释中, 所以对于任何" $k ", "
      $true:tt "和" $false:tt "看起来都会具有类型" $bool ". 为了说明如何理解" $tau1->tau2
      "的值解释, 请考虑如下的时间线:"
      (Svg* 680 110
            (:math 20 20 #:anchor "start" #:w 140 $lambda "时间线")
            (:ln 130 70 640 70)
            (:tick 160 70) (:tick 360 70) (:tick 450 70)
            (:path "M 600 70 L 640 70" #:arrow? #t)
            (:math 160 48 #:w 150 (Ap (@ (Lam $x $tau_1 $e)) $e_2))
            (:math 405 48 #:w 220 (&-> (Ap (@ (Lam $x $tau_1 $e)) $v) (Sb1 $e $v $x)))
            (:math 640 48 #:w 80 (Q "未来"))
            (:math 160 92 #:w 40 $k)
            (:math 360 92 #:w 60 $j+1)
            (:math 450 92 #:w 40 $j)
            (:math 620 92 #:w 40 $0))
      "这里我们从索引" $k "开始, 而随着我们运行程序, 我们用掉步数, 直到我们在某个时刻到达0并用完步数. "
      "假设我们在第" $k "步有一个" $lambda "抽象的应用. 这个" $lambda
      "抽象已经准备好被应用了, 但应用可能不会立即发生. " $beta
      "归约发生在参数是一个值的时候, 但应用的参数可能是一个非值的表达式, 即"
      (Ap (@ (Lam $x $tau_1 $e)) $e_2) ". 把" $e_2
      "归约到一个值需要若干步, 而我们没有办法知道它将需要多少步. 我们所能做的就是假设把" $e_2
      "求值到" $v "已经用掉了若干步, 所以我们还剩下" $j+1 "步. 在这个时候, 我们可以进行" $beta
      "归约, 这意味着我们得到了" (Sb1 $e $v $x) ", 还剩下" $j "步.")
   (P "我们现在可以定义" $MuT "的值解释了:"
      (MB (&= (VVk $k $MuT) (setI (FoldE $v) (Fa (&< $j $k) (&in $v (VVk $j $unr))))))
      "这个定义几乎与我们上面提出的那个相同, 只是带上了步索引. 为了使定义是良基的, 我们要求" $j
      (Em "严格") "小于" $k ". 我们不为类型变量" $alpha
      "定义值解释, 因为我们还没有多态. 目前我们唯一有类型变量的地方是在" $MuT
      "中, 但在解释中我们立即封闭了" $mu "之下的" $tau ", 所以我们永远不会遇到自由的类型变量.")
   (P "最后, 我们定义表达式解释:"
      (MB (&= (EEk $k $tau)
              (setI $e (Fa (&< $j $k) (Fa $e^ (&==> (&conj (&->^ $j $e $e^) (Irred $e^))
                                                  (&in $e^ (VVk $k-j $tau))))))))
      "为了说明这里发生了什么, 考虑如下的时间线:"
      (Svg* 320 115
            (:math 105 18 #:w 160 (: $e $-> $-> $-> $-> $e^))
            (:ln 40 45 260 45)
            (:tick 40 45) (:tick 170 45)
            (:path "M 230 45 L 280 45" #:arrow? #t)
            (:math 40 64 #:w 40 $k)
            (:math 170 64 #:w 60 $k-j)
            (:math 270 64 #:w 40 $0)
            (:path "M 40 78 Q 40 88 60 88 L 95 88 Q 105 88 105 98 Q 105 88 115 88 L 150 88 Q 170 88 170 78")
            (:math 105 106 #:w 40 $j))
      "我们从一个表达式" $e "开始, 然后走" $j "步, 到达表达式" $e^ ". 在这时, 如果" $e^
      "是不可归约的, 那么它必须在" $tau "的" $k-j "步的值解释中. 正如上面所解释的, "
      "步索引是一种近似, 只有当我们还剩下步数时, 我们才能确定一个值具有给定的类型. "
      "换言之, 如果我们允许表达式解释用完所有的步数, 那么关于这个值我们就说不出任何有意义的东西.")
   (P "我们还需要把类型环境的解释提升到步索引的版本:"
      (MB (Tab "right center left"
               (list (GGk $k $emp) $= (en0 $empty))
               (list (GGk $k (Ext Γ $x $tau)) $=
                     (setI (ext $gamma $x $v) (&conj (&in $gamma (GGk $k Γ)) (&in $v (VVk $k $tau)))))))
      "我们现在可以把语义类型安全性的定义提升为一个带有步索引的定义."
      (MB (: (Mo:Vd Γ (&: $e $tau)) $=def
             (Fa (&>= $k $0) (Fa (&in $gamma (GGk $k Γ)) (&in $ge (EEk $k $tau))))))
      "为了真正证明类型安全性, 我们分两步来做. 首先我们陈述并证明基本定理:")
   ((Theorem* #:id "thm-mu-fp")
    (B "[基本性质]") " 若" (Vd Γ (&: $e $tau)) ", 则" (Mo:Vd Γ (&: $e $tau)) ".")
   (P "当我们证明了基本性质之后, 我们证明它蕴涵类型安全性, 即"
      (MB (&==> (Mo:Vd $emp (&: $e $tau)) (Safe $e)))
      "由于我们定义逻辑谓词的方式, 这第二步的证明应当是平凡的.")
   (P "困难的部分是证明基本性质. 这个证明需要一个引理, 它是说值解释是单调的, "
      "即如果一个值在某一步上在值解释中, 那么对于任何更小的步, 它也在其中.")
   ((Lemma* #:id "lem-mono")
    (B "[单调性]") " 若" (&in $v (VVk $k $tau)) "且" (&<= $j $k) ", 则" (&in $v (VVk $j $tau)) ".")
   ((proof)
    "对" $tau "分情形证明."
    (Br)
    (Case (&= $tau $bool) ", 假设" (&in $v (VVk $k $bool)) "以及" (&<= $j $k) ", 那么我们需要证明"
          (&in $v (VVk $j $bool)) ". 由于" (&in $v (VVk $k $bool)) ", 我们知道要么" (&= $v $true:tt)
          ", 要么" (&= $v $false:tt) ". 如果我们假设" (&= $v $true:tt)
          ", 那么我们立即就得到了我们想要证明的东西, 因为对于任何" $j ", " $true:tt "都在"
          (VVk $j $bool) "中. " (&= $v $false:tt) "的情形也同样如此.")
    (Br)
    (Case (&= $tau $tau1->tau2) ", 假设" (&in $v (VVk $k $tau1->tau2)) "以及" (&<= $j $k)
          ", 那么我们需要证明" (&in $v (VVk $j $tau1->tau2)) ". 由于" $v "是" (VVk $k $tau1->tau2)
          "的一个成员, 我们可以得出对于某个" $e "有" (&= $v (Lam $x $tau_1 $e)) ". 由"
          (&in $v (VVk $j $tau1->tau2)) "的定义, 我们需要证明"
          (MB (Fa (&<= $i $j) (Fa (&in $v^ (VVk $i $tau_1)) (&in (Sb1 $e $v^ $x) (EEk $i $tau_2)))))
          "假设" (&<= $i $j) "以及" (&in $v^ (VVk $i $tau_1)) ", 那么我们需要证明"
          (&in (Sb1 $e $v^ $x) (EEk $i $tau_2)) ".")
    (P "由假设, 我们有" (&in $v (VVk $k $tau1->tau2)) ", 它给我们"
       (MB (Fa (&<= $n $k) (Fa (&in $v^ (VVk $n $tau_1)) (&in (Sb1 $e $v^ $x) (EEk $n $tau_2)))))
       "由传递性, " (&<= $j $k) "以及" (&<= $i $j) ", 我们得到" (&<= $i $k) ". 我们把这一点与"
       (&in $v^ (VVk $i $tau_1)) "一起使用, 得到" (&in (Sb1 $e $v^ $x) (EEk $i $tau_2))
       ", 这正是我们需要证明的.")
    (Case (&= $tau $MuT)
          " {译注: 原文此处写作" (Mu $alpha $x) ", 应为" $MuT ".}, 假设" (&in $v (VVk $k $MuT))
          "以及" (&<= $j $k) ", 那么我们需要证明" (&in $v (VVk $j $MuT)) ". 由" (&in $v (VVk $k $MuT))
          " {译注: 原文此处写作" (VVk $k $tau) ".}, 我们得出必定存在一个" $v^ "使得"
          (&= $v (FoldE $v^)) ". 现在假设" (&< $i $j) "并证明" (&in $v^ (VVk $i $unr)) ". 由"
          (&< $i $j) "和" (&<= $j $k) ", 我们可以得出" (&< $i $k) ". 我们把它与"
          (MB (: (Fa (&< $n $k) (&in $v^ (VVk $n $unr))) $cm))
          "一起使用, 后者是我们由" (&in $v (VVk $k $MuT)) "得到的, 从而得到" (&in $v^ (VVk $i $unr)) "."))
   ((proof)
    (B "(基本性质, " (Ref "thm-mu-fp") ")") " 对定型推导进行归纳."
    (Br)
    (Case (RN "T-Fold") ",")
    (Br)
    "假设"
    (MB (Vd Γ (&: (FoldE $e) $MuT)))
    "我们需要证明"
    (MB (Mo:Vd Γ (&: (FoldE $e) $MuT)))
    "于是假设我们有" (&>= $k $0) "以及" (&in $gamma (GGk $k Γ))
    " {译注: 原文此处写作" (GGk $k $MuT) ", 应为" (GGk $k Γ) ".}, 那么我们需要证明"
    (&in (app $gamma (FoldE $e)) (EEk $k $MuT)) ", 这相当于证明" (&in $foldge (EEk $k $MuT)) "."
    (P "于是假设" (&< $j $k) ", 并且" (&->^ $j $foldge $e^) "以及" (Irred $e^) ", 那么我们需要证明"
       (&in $e^ (VVk $k-j $MuT)) ". 由于我们已经假设了" $foldge
       "归约到某个不可归约的东西, 而这个语言的操作语义是确定性的, 我们知道" $ge
       "必定已经求值到了某个不可归约的东西. 因此我们知道" (&->^ $j_1 $ge $e_1) ", 其中"
       (&<= $j_1 $j) "并且" (Irred $e_1) ". 现在我们使用我们的归纳假设:"
       (MB (Mo:Vd Γ (&: $e $unr)))
       "我们用" $k "和" (&in $gamma (GGk $k Γ)) "实例化它, 得到" (&in $ge (EEk $k $unr))
       ". 然后我们可以再用" $j_1 "和" $e_1 "实例化它, 得到" (&in $e_1 (VVk $k-j1 $unr)) ".")
    (P "现在让我们退后一步, 看看发生了什么:"
       (MB (Tab "right center left"
                (list $foldge (->^ $j_1) (FoldE $e_1))
                (list $ $equiv (FoldE $v_1))
                (list $ $equiv $e^)))
       "我们从一个" $foldge "开始, 它用了" $j_1 "步到达" (FoldE $e_1)
       ". 我们刚刚证明了这个" $e_1 "实际上是一个值, 因为它在" (VVk $k-j1 $unr)
       "的值解释中. 为了提醒我们" $e_1 "是一个值, 从此我们把它称为" $v_1 ". 我们进一步知道" $foldge
       "在" $j "步内归约到" $e^ ", 并且" $e^ "是不可归约的. 我们可以进一步得出" (&= $e^ (FoldE $v_1))
       "以及" (&= $j $j_1) ", 因为这个语言是确定性的, 并且" (FoldE $v_1)
       "是不可归约的 (因为它是一个值). 我们的证明义务是证明" (&in (&= $e^ (FoldE $v_1)) (VVk $k-j $MuT))
       ". 为了证明这一点, 假设我们有" (&< $l $k-j) " (由于" (&= $j $j_1) ", 这也给出" (&< $l $k-j1)
       "). 那么我们需要证明" (&in $v_1 (VVk $l $unr)) ", 我们由单调性引理, 使用假设"
       (&in $v_1 (VVk $k-j1 $unr)) "以及" (&< $l $k-j1) "得到这一结果."))
   (P (Ref "stlc-mu") "中的" $list "类型用到了和类型. 和类型是对这个语言的一个直接的扩展. "
      "值解释的扩展会是:"
      (MB (&= (VVk $k (&+ $tau_1 $tau_2))
              (&cup (setI (Ap $inl $v_1) (&in $v_1 (VVk $k $tau_1)))
                    (setI (Ap $inr $v_2) (&in $v_2 (VVk $k $tau_2))))))
      "取决于分情形是否应当耗费一步, 我们可以直接使用" $k ", 也可以使用减去一之后的" $k
      ". 无论哪种方式, 定义都是良基的.")
   (H3. "练习" #:id "ex-mu")
   (Ol (Li "完成基本性质 (" (Ref "thm-mu-fp") ") 的证明中的" $lambda "抽象和应用的情形.")
       (Li "在值解释的定义被调整为如下的情况下, 试着证明单调性引理:"
           (MB (&= (VVk $k $tau1->tau2)
                   (setI (Lam $x $tau_1 $e)
                         (Fa (&in $v (VVk $k $tau_1)) (&in (Sb1 $e $v $x) (EEk $k $tau_2))))))
           "这会失败, 但看看它是如何失败的是很有教益的."))
   (H2. "引用与世界" #:id "references")
   (P "本章并不基于Amal Ahmed在OPLSS '15上的讲座, 所以读者将只能将就着使用这份讲义.")
   (H3. "带有引用的STLC" #:id "stlc-ref")
   (P "为了向STLC加入引用, 我们加入分配新引用, 对现有引用进行赋值, 以及对现有引用解引用的手段:"
      (MB (Gram (list $tau $::= (Alt $..h $refT))
                (list $e $::= (Alt $..h (RefE $e) (Assign $e $e) (Deref $e) $l))
                (list $E $::= (Alt $..h (RefE $E) (Assign $E $e) (Assign $v $E) (Deref $E)))
                (list $v $::= (Alt $..h $l))))
      "表达式" (RefE $e) "分配一个新的单元, 其初始值由" $e "指定. 表达式" (Assign $e $e)
      "对一个现有的引用进行赋值. 表达式" (Deref $e) "对一个现有的引用解引用. 我们还向语言中加入位置"
      $l ". 位置是对堆的引用.")
   (P "为了对引用建模, 我们需要向我们的语言中加入存储或者说堆. 我们的堆" $h
      "就是一个从位置Location到语言的值的有限部分映射:"
      (MB (&: $h (&rharu:fin $Location $Value)))
      "这是对真实的堆的一个合理的模型: 这个映射包含所有已分配的位置. "
      "任何真实的程序都只会分配有限数量的内存, 而我们有无穷多个可用的堆单元, "
      "所以我们不必担心内存耗尽.")
   (P "我们还需要更新操作语义, 使得在求值期间堆是可用的. 我们把步进关系更新为格局上的一个部分关系, "
      "其中格局是一个堆和一个表达式的序对."
      (MB (&-> (Cf $h $e) (Cf $h^ $e^)))
      "语言的纯归约就是STLC的所有归约. 这些归约是纯的, 因为它们不对堆做出改变."
      (MB (Rl #f (&-> $e $e^) (&-> (Cf $h (Fill $E $e)) (Cf $h (Fill $E $e^)))))
      "对于与堆交互的三种新方式中的每一种, 我们都引入一个非纯的归约, 即一个操纵堆或者与堆交互的归约."
      (Rules
       (Rl (RLabel "E-Alloc") (&!in $l (Dom $h))
           (&-> (Cf $h (Fill $E (RefE $v))) (Cf (ext $h $l $v) (Fill $E $l))))
       (Rl (RLabel "E-Assign") (&in $l (Dom $h))
           (&-> (Cf $h (Fill $E (Assign $l $v))) (Cf (ext $h $l $v) (Fill $E $v))))
       (Rl (RLabel "E-Deref") (&in $l (Dom $h))
           (&-> (Cf $h (Fill $E (Deref $l))) (Cf $h (Fill $E (app $h $l)))))))
   (P "分配" (RefE $v) "在堆上分配一个新的位置" $l ", 其初始值为" $v
      ". 这个位置必须是新的, 意思是堆之前没有使用过这个位置. 此外, 我们不在表层语言中暴露位置 "
      "(这由类型系统来强制), 所以分配是获得位置的唯一方式. 赋值" (Assign $l $v) "更新堆, 使位置" $l
      "指向" $v ". 这里赋值的结果是被赋的值, 但它常常只是unit值 (我们没有选择这样做, "
      "因为我们还没有引入unit值). 最后, " (Deref $l) "对位置" $l "解引用, 这意味着它在堆中查找" $l
      "所指代的值.")
   (P "引入了堆之后, 我们还必须修改一些在前面的章节中反复出现的定义. 其中一个这样的定义是irred:"
      (MB (Iff (Irred $h $e) (: $nexist (&cm $h^ $e^) $. (&-> (Cf $h $e) (Cf $h^ $e^)))))
      "对于除了位置以外的每一个新表达式, 我们向类型系统中引入一条新的定型规则:"
      (Rules
       (split16
        (Rl (RLabel "T-Alloc") (Vd Γ (&: $e $tau)) (Vd Γ (&: (RefE $e) $refT)))
        (Rl (RLabel "T-Assign") (Vd Γ (&: $e_1 $refT)) (Vd Γ (&: $e_2 $tau))
            (Vd Γ (&: (Assign $e_1 $e_2) $tau))))
       (Rl (RLabel "T-Deref") (Vd Γ (&: $e $refT)) (Vd Γ (&: (Deref $e) $tau))))
      "我们还引入良类型的堆的概念:"
      (MB (: (Vd Γ (&: $h Σ)) (Mtext "&nbsp;iff&nbsp;")
             (: $lc (Lines (&conj (&= (Dom $h) (Dom Σ)) $)
                           (Fa (&in $l (Dom $h)) (Vd (&sc Σ Γ) (&: (app $h $l) (app Σ $l)))))))))
   (H3. "带有引用的STLC的性质" #:id "stlc-ref-props")
   (P "定义了语言之后, 我们退后一步, 考虑这个语言具有哪些性质.")
   (Dl (Dt "操作语义是非确定性的:")
       (Dd "在归约规则" (RN "E-Alloc") "中, 我们只要求" $l
           "是一个不在堆的定义域中的新位置. 然而, 它可以是任何新的位置, 这就是非确定性的原因. "
           "通过让分配保持不完全确定, 我们的系统可以处理分配的不同的真实实现. "
           "非确定性的一个缺点是, 我们不能在证明中依赖确定性 (而我们之前这样做过).")
       (Dt "求值可能卡住:")
       (Dd "赋值和解引用的归约规则要求位置在堆中. 如果情况不是这样, 那么求值就卡住了. "
           "思考这一点的一种方式是把它看作一个内存错误. 我们没有提供表达位置的表层语言, "
           "所以要获得一个引用, 就必须分配它, 这意味着 (但愿) 应当没有办法获得一个对尚未分配的内存的引用.")
       (Dt "只有堆上的变更:")
       (Dd "我们引入变更的唯一地方是在堆上. 用" $lambda "表达式绑定的变量仍然不能被修改.")
       (Dt "同一内存单元中的值保持同一类型:")
       (Dd "类型系统强制了这样一个不变式: 内存单元总是存储同一类型的值.")
       (Dt "递归:")
       (Dd "这个语言具有递归, 这也许会让人感到意外, 因为它既没有递归类型, 也没有不动点算子. "
           "然而, 递归可以通过堆, 用一种称为Landin之结 [Landin, 1964] 的技术来实现."
           (P "我们用如下的程序来演示这一技术"
              (CodeB "(let x = ref (\\ y : int. y) in
   x := (\\ n : int. (!x 0));
   !x) 0")
              "它通过堆进行递归而发散. 我们用ML风格写了这个程序, 但它可以写成我们这里所呈现的语言中的一个良类型的表达式 "
              "(见" (Href "#appendix-a" "附录A") ") (假设对整数做了平凡的扩展). "
              "这个程序首先分配一个新的引用, 并以一个哑值作为默认值. 具体来说, 选择这个哑值, "
              "是为了让它具有我们实际想要存储的值的类型 (在这里, 这个哑值是整数上的恒等函数), "
              "除此之外这个函数是什么并不重要. 这个引用存储在变量" (Code "x")
              "中. 接下来, 程序把我们实际感兴趣的函数赋给" (Code "x") ". 这个函数对" (Code "x")
              "解引用, 得到一个函数, 并把它应用于0. 这个函数接受一个整数作为参数, 以便具有正确的类型. "
              "当这个函数实际被应用的时候, " (Code "x")
              "所指代的位置将包含这个函数本身, 所以它会反复地调用自己. 为了启动递归, 程序对" (Code "x")
              "解引用, 这得到我们刚刚描述的那个函数, 并把结果应用于0.")
           (P "这个例子应当能让人对如何使用Landin之结来模拟不动点算子有一个概念, 而不动点算子给出了一般递归.")))
   (H3. "逻辑谓词" #:id "ref-lp")
   (P "在本节中, 我们定义一个逻辑关系, 用它来证明带有引用的STLC的类型安全性.")
   (P "我们将不得不处理一些新的东西, 但主要的事情是如何在值解释中解释位置. 解释当然看起来会是这样的"
      (MB (: (&= (VV $refT) (setI $l $..h)) $cm))
      "但我们应当对位置要求什么呢? 为了回答这个问题, 我们应当考虑引用类型的东西的消去形式, 也就是解引用. "
      "对一个位置解引用会得到存储在堆的那个位置中的值, 所以那个值应当在值解释中, 即"
      (&in (app $h $l) (VV $tau)) ". 然而, 值解释在其解释中并不考虑堆, 所以我们不能直接写出这个. "
      "我们可以试着用一个堆来索引值解释, 但我们感兴趣的并不只是相对于一个堆的安全性. "
      "相反, 我们需要一个堆的语义模型.")
   (P "堆的语义模型被称为" (Em "世界") ". 它规定了在一个给定的位置可以期望找到什么样的值. "
      "我们稍后将详细定义世界, 但目前我们只假设一个世界是一个从位置到值谓词的函数. "
      "我们用一个世界来索引我们的值解释, 即"
      (MB (: (&= (VW $refT $W) (setI $l $..h)) $cm))
      "回到消去形式, 我们仍然不能表达某个特定位置上的堆的内容必须在值解释中. "
      "不过, 我们可以对世界允许在某个特定位置上有什么施加限制. 具体来说, 我们希望确保, 如果一个位置"
      $l "在值解释中, 那么" $l "只能解引用出尊重安全性的值. 这可以通过要求世界只允许尊重安全性的值驻留在位置"
      $l "上来做到. 尊重安全性的值恰恰就是值解释所刻画的东西, 所以我们要求世界中位置" $l
      "上的谓词等于值解释."
      (MB (: (&= (VW $refT $W) (setI $l (&conj (&in $l (Dom $W)) (&= (Wl $W $l) (VV $tau))))) $cm))
      "这恰恰就是我们希望用作引用类型的值解释的定义, 但不幸的是我们不能使用它. "
      "问题在于世界的定义域不可能存在. 为了看出原因, 我们需要退后一步, "
      "考虑到目前为止我们在定义值解释时都做了些什么. 在前面的章节中定义的值解释, "
      "都是值上所有谓词的空间中的元素. 我们把这样的空间称为" (Em "语义类型")
      "的空间. 例如在" (Ref "type-safety") "中, 语义类型的空间" $T "是" (app $Pred $Value)
      ". 我们现在想要的值解释是以世界为索引的, 所以它需要来自一个不同的语义类型的空间, 即"
      (MB (&= $T (&-> $World (app $Pred $Value))))
      "世界是一个从位置到安全的值的函数. 安全的值的谓词在语义类型的空间中, 所以世界的定义域是"
      (MB (&= $World (&rharu:fin $Location $T)))
      "如果我们把" $T "内联到" $World "的定义中, 我们得到"
      (MB (&= $World (&rharu:fin $Location (@ (&-> $World (app $Pred $Value))))))
      "这是一个没有解的递归domain方程. 这意味着我们不能使用所提出的值解释的定义, "
      "因为这个定义所需要的世界并不存在. 所提出的定义行不通, 这也许并不让人意外. "
      "毕竟, 这个语言在其属性上与带有递归类型的STLC相似. 当我们为那个语言定义逻辑关系时, "
      "我们不得不引入步索引来近似值的解释. 在我们所提出的定义中, 我们没有任何类似步索引的东西, "
      "如果在这里我们没有它也能应付, 那反倒会有点让人意外.")
   (P "直觉上, 对domain方程中的循环性的解决办法似乎与递归类型的那个相似. "
      "我们不使用递归domain方程的精确解, 而是使用一个近似解. 构造这样一个解超出了本讲义的范围, "
      "所以我们只给出理解其余部分所必需的定义. 下面是这个近似解:"
      (MB (&: $xi (&cong $T:hat (: $later (@ (&-->:mon (@ (&rharu:fin $Location $T:hat)) (app $UPred $Value)))))))
      "(暂且忽略" $later ") 它使我们能够定义世界的定义域"
      (MB (&= $World (&rharu:fin $Location $T:hat)))
      "并最终把语义类型的空间定义为"
      (MB (&= $T (&-->:mon $World (app $UPred $Value)))))
   (P "为了得到一个近似, 我们在一个度量上进行近似. 在这里, 度量就是步数. "
      "这意味着我们的谓词应当用一个自然数来作步索引, 这就是UPred出场的地方. "
      "UPred定义了某个定义域上的步索引的, 向下封闭的谓词"
      " {原注: " (app $UPred $Value)
      "就是我们为带有递归类型的STLC的逻辑谓词挑选值解释时所在的那个语义类型的空间}:"
      (MB (&= (app $UPred $Value)
              (setI (&sube $A (&c* $NN $Value))
                    (Fa (&in (tu0 $n $v) $A) (Fa (&<= $m $n) (&in (tu0 $m $v) $A)))))))
   (P "由于这种近似, 等式只在我们还剩下步数的时候才成立. 当我们用完步数时, "
      "我们就再也无法把元素彼此区分开来, 一切保证都失效了. 这样的等式是一个" $k "-相等: "
      (=^ $k) ". " $k "-相等具有一些令人联想到带有递归类型的STLC的步索引逻辑关系 ("
      (: $mu (Mi "LR")) ") 的性质: 在" (: $mu (Mi "LR"))
      "中, 步索引是我们在观察到一个值不具有某个类型之前可以走的步数. 这意味着当我们到达零步时, "
      "一切都会在" (: $mu (Mi "LR")) "中. 类似地, 对于" $k "-相等, " (=^ $0) "是全关系. 对于"
      (: $mu (Mi "LR")) ", 我们有一个引理, 它说值解释是向下封闭的. 这里我们要求" $k
      "-相等是向下封闭的, 即" (&sube (=^ $k+1) (=^ $k))
      " {译注: 原文此处写作" (&sube (=^ $k) (=^ $k+1)) ", 方向写反了; 本章练习1中的写法是正确的.}.")
   (P "由于与集合相关的基数问题, 我们无法求解原来的domain方程. 在某种意义上, "
      (&rharu:fin $NN $T) "实在是太大了. 事实上, 为了求解递归domain方程, "
      "我们离开熟悉的集合的空间, 进入一个不同的空间. 这个空间可以被看作是带有额外结构的集合的空间. "
      "这个结构与步索引相关, 而这个空间中的一切都必须保持这一结构. 我们提到这一点, "
      "是因为构成我们的逻辑谓词的所有定义都在这个新空间中, 这意味着它们必须保持空间所添加的结构. "
      "在我们的证明中, 我们也必须确保这一结构得到保持, 有时我们会不加说明地这样做. "
      "证明中也会不加说明地使用这一结构的某些部分. 我们不会证明我们的定义具有必要的结构, "
      "而是把它留作本章末尾的一个练习.")
   (P "在domain方程中, 还有几件事我们没有提到. 第一件是, 语义类型的空间是相对于世界的单调函数. "
      "在本章的后面, 我们会给出这些函数相对于其单调的那个预序, 以及为什么我们希望它们是单调的一些直觉. "
      "我们稍后会把这一点陈述为一个引理, 但我们也会注意到, 世界所映射到的所有谓词都必须相对于世界是单调的. "
      "第二件是, 递归domain方程的解是一个同构" $xi
      ". 这意味着我们的定义将使用" $xi "在两边之间移动. 这也是一个技术细节, "
      "但我们把它包括进来, 以便我们的定义是正确的. 第三件也是最后一件事, 是那个黑色三角形, 称为"
      (Em "later") ". 递归domain方程中later的目的, 是使它之下的那个结构化集合的空间足够小, 以使解存在. "
      "实际上, later使它之下的所有" $k "-相等都降低一步. later对于递归domain方程的解的构造是很重要的, "
      "但这超出了本章的范围 (我们推荐感兴趣的读者参考Birkedal和Bizjak [2014]).")
   (P "我们现在可以为UPred定义" $k "-相等了.")
   ((Definition* #:id "def-cut")
    "对于" (&in $B (app $UPred $A)) "以及" (&in $k $NN)
    (MB (: (Cut $B $k) $=def (setI (&in (tu0 $n $a) $B) (&< $n $k)))))
   ((Definition* #:id "def-k-eq")
    "对于" (&in (&cm $B $C) (app $UPred $A)) "以及" (&in $k $NN)
    (MB (: (&=^ $k $B $C) (Mtext "&nbsp;iff&nbsp;") (&= (Cut $B $k) (Cut $C $k)))))
   (P "也就是说, 如果两个谓词在所有步数小于" $k "的元素上都相等, 那么它们就是" $k "-相等的.")
   (P "我们现在可以陈述引用类型的值解释了:"
      (MB (: (&= (VW $refT $W)
                 (setI (tu0 $k $l) (&conj (&in $l (Dom $W)) (&=^ $k (XiW $W $l) (VV $tau)))))
             $cm))
      "这几乎与我们最先提出的那个定义相同. 唯一的区别是谓词是步索引的 "
      "(这里我们使用一个显式的步数, 但它本质上与我们对递归类型所做的相同), 并且它使用的是"
      $k "-相等而不是通常的相等.")
   (P "我们还需要看一看值解释的其余部分. 就像在所有其他的逻辑谓词和逻辑关系中一样, "
      "布尔值总是安全的, 所以我们只需要为它加上一个步索引, 以与其余的定义保持一致"
      (MB (&= (VW $bool $W) (setI (&cm (tu0 $k $true:tt) (tu0 $k $false:tt)) (&in $k $NN))))
      "对于函数类型, 我们可以从一个与我们对递归类型所用的类似的定义开始:"
      (MB (&= (VW $tau1->tau2 $W)
              (setI (tu0 $k (Lam $x $e))
                    (Fa (&<= $j $k) (Fa (&in (tu0 $j $v) (VW $tau_1 $W))
                                        (&in (tu0 $j (Sb1 $e $v $x)) (EW $tau_2 $W)))))))
      "回忆一下, 我们考虑所有的" (&<= $j $k) ", 是因为" $lambda
      "抽象的应用可能不会立即发生. 具体来说, 参数可能是一个在应用能够发生之前需要先求值到一个值的表达式. "
      "在这个语言中, 对表达式求值可能有副作用. 它可能会给某些位置赋予新的值, 只要这些值在值解释中, "
      "这就没有问题; 它也可能分配新的引用, 这对应于向堆中加入新的位置. 由于位置分配的非确定性, "
      "我们不能静态地 (即在执行之前) 说出什么类型的值将被存储在堆上的什么地方, "
      "所以世界需要用这一信息来动态地更新. 为此, 我们构造一个刻画新位置的分配的未来世界关系.")
   ((Definition* #:id "def-future")
    (B "[未来世界]") " 对于世界" $W "和" $W^ ":"
    (MB (: (&sqsupe $W^ $W) (Mtext "&nbsp;iff&nbsp;")
           (&conj (&supe (Dom $W^) (Dom $W)) (Fa (&in $l (Dom $W)) (&= (Wl $W^ $l) (Wl $W $l))))))
    "对于" (&sqsupe $W^ $W) ", 我们说" $W^ "是" $W "的一个未来世界.")
   (P "未来世界关系是外延的, 意思是一个未来世界除了可能的扩展之外, 在一切方面都与过去的世界保持相同. "
      "我们用它来完成我们的值解释, 方法是说参数应当在一个未来世界中是有效的, "
      "这意味着它可能已经分配了新的位置."
      (MB (&= (VW $tau1->tau2 $W)
              (curb (: (tu0 $k (Lam $x $e))
                       (Mo "|" #:attr* '((stretchy "true") (symmetric "true")))
                       (Lines (: (Fa (&cm (&sqsupe $W^ $W) (&<= $j $k) (&in (tu0 $j $v) (VW $tau_1 $W^))) $))
                              (Ind 2 (&in (tu0 $j (Sb1 $e $v $x)) (EW $tau_2 $W^))))))))
      "一般来说, 如果一个值相对于一个世界是安全的, 那么即使在堆发生变化的情况下, 它也应当保持安全. "
      "例如, 如果我们有一个安全的位置" $l ", 即一个在值解释中的位置, "
      "那么它的安全性不应当受到新位置的分配的影响. 我们应当仍然只能用" $l
      "解引用出安全的值. 由于未来世界关系对堆的变化进行建模, 我们希望我们的值解释相对于未来世界是单调的, "
      "这样安全的值对于新引用的分配就是有韧性的.")
   (P "表达式解释看起来也会像带有递归类型的STLC的逻辑谓词中的那个. 也就是说, "
      "如果一个表达式归约到一个不可归约的表达式, 那么后者必须在值解释中. 然而在这个语言中, "
      "走求值步骤的是格局而不是表达式, 所以我们需要指明表达式是相对于哪个堆来求值的. "
      "为此, 我们简单地取任何满足这个世界的堆. 为了让一个堆满足一个世界, 它应当具有世界所规定的那些位置; "
      "并且对于堆中所有的位置, 它都应当包含一个世界所允许的值.")
   ((Definition* #:id "def-heap-sat")
    (B "[堆满足]") " 对于堆" $h "和世界" $W ", 我们有"
    (MB (: (Hs $h $k $W) (Mtext "&nbsp;iff&nbsp;")
           (&conj (&= (Dom $h) (Dom $W))
                  (Fa (&in $l (Dom $h)) (&in (tu0 $k (app $h $l)) (app (XiW $W $l) $W))))))
    "当" (Hs $h $k $W) "时, 我们说: " $h " (" $k "-)满足" $W ".")
   (P "未来世界关系是一个偏序 (练习). 有了这个定义, 我们就准备好陈述表达式解释了:"
      (MB (: (&in (tu0 $k $e) (EW $tau $W)) (Mtext "&nbsp;iff&nbsp;")
             (: $lc (Tab "center"
                         (list (: (Fa (&cm (&<= $j $k) (&< $i $j) $h $h^ $e^ (&sqsupe $W^ $W)) $)))
                         (list (&conj (Hs $h $j $W^) (&->^ $i (Cf $h $e) (Cf $h^ $e^)) (Irred $h^ $e^)))
                         (list $==>)
                         (list (Ex (&sqsupe $W^^ $W^)
                                   (&conj (Hs $h^ $j-i $W^^) (&in (tu0 $j-i $e^) (VW $tau $W^^)))))))))
      "注意对于结果堆" $h^ ", 应当存在" $W
      "的某个未来世界, 使得" $h^ "满足那个世界. 这意味着在求值期间, 表达式只能做出与它开始求值时所在的堆相一致的分配.")
   (P "照例, 我们需要定型上下文的一个解释. 它以一种直接的方式定义, 即用世界和步索引来提升那个简单的定义:"
      (MB (Tab "right center left"
               (list (GW $empty $W) $::= (en0 (tu0 $k $empty)))
               (list (GW (Ext Γ $x $tau) $W) $::=
                     (setI (tu0 $k (ext $gamma $x $v))
                           (&conj (&in (tu0 $k $v) (VW $tau $W)) (&in (tu0 $k $gamma) (GW Γ $W)))))))
      "最后, 我们可以陈述语义类型安全性了:"
      (MB (: (Mo:Vd Γ (&: $e $tau)) (Mtext "&nbsp;iff&nbsp;")
             (Fa (&cm $W (&>= $k $0) (&in (tu0 $k $gamma) (GW Γ $W)))
                 (&in (tu0 $k $ge) (EW $tau $W))))))
   (H3. "安全性证明" #:id "ref-safety")
   (P "安全性证明具有与前面我们证明安全性的那些章节中相同的结构. 我们确实需要若干引理来完成证明. "
      "我们把这些引理的证明留作练习.")
   (P "首先, 我们需要我们的逻辑谓词相对于世界是单调的.")
   ((Lemma* #:id "lem-world-mono")
    (B "[世界单调性]") " 对于" (&sqsupe $W^ $W) ", 我们有"
    (Ul (Li "若" (&in (tu0 $k $v) (VW $tau $W)) ", 则" (&in (tu0 $k $v) (VW $tau $W^)) ";")
        (Li "若" (&in (tu0 $k $e) (EW $tau $W)) ", 则" (&in (tu0 $k $e) (EW $tau $W^)) ";")
        (Li "若" (&in (tu0 $k $gamma) (GW Γ $W)) ", 则" (&in (tu0 $k $gamma) (GW Γ $W^)) ".")))
   (P "注意并不是我们所有的定义相对于未来世界都是单调的. 具体来说, 堆满足就不是单调的, "
      "因为那将是毫无意义的. 如果堆满足是单调的, 那么一个堆就将不得不应付那些要求分配的位置比它所拥有的更多的世界.")
   (P "我们还需要确保我们的定义是向下封闭的. 这令人联想到" (Ref "recursive-types") "中的"
      (Ref "lem-mono") " (我们在这里不把它称为单调性, 以免与世界单调性混淆). 例如, 如果一个值在索引"
      $k "上在值解释中, 那么对于任何更小的步数, 它也应当在其中.")
   ((Lemma* #:id "lem-down")
    (B "[向下封闭性]") " 对于" (&<= $j $k)
    (Ul (Li "若" (&in (tu0 $k $v) (VW $tau $W)) ", 则" (&in (tu0 $j $v) (VW $tau $W)) ";")
        (Li "若" (&in (tu0 $k $e) (EW $tau $W)) ", 则" (&in (tu0 $j $e) (EW $tau $W)) ";")
        (Li "若" (&in (tu0 $k $gamma) (GW Γ $W)) ", 则" (&in (tu0 $j $gamma) (GW Γ $W)) ";")
        (Li "若" (Hs $h $k $W) ", 则" (Hs $h $j $W) ".")))
   (P "最后, 我们需要一个代换引理, 用于基本性质的证明中的" (RN "T-Abs") "情形.")
   ((Lemma* #:id "lem-ref-subst")
    "令" $e "是句法上良构的, " $v "是一个封闭的值, " $gamma "是一个由封闭值构成的代换, 其中" $x
    "没有被映射, 那么"
    (MB (&equiv (app $gamma (Sb1 $e $v $x)) (app (ext $gamma $x $v) $e))))
   (P "我们现在可以陈述并证明基本性质了.")
   ((Theorem* #:id "thm-ref-fp")
    (B "[基本性质]")
    (MB (&==> (Vd Γ (&: $e $tau)) (Mo:Vd Γ (&: $e $tau)))))
   ((proof)
    "对定型推导进行归纳. 在所有的情形中, " (&= $k $0) "的情形都空洞地成立, 因为不存在" (&< $j $0) "."
    (Br)
    (Case (RN "T-True") ", 令" $W ", " (&> $k $0) "以及" (&in (tu0 $k $gamma) (GW Γ $W)) "给定, 并证明:"
          (MB (&in (tu0 $k $true:tt) (EW $bool $W)))
          "为此, 令" (&< $j $k) ", " $h ", " $h^ "和" $e^ "给定, 使得"
          (Ul (Li (Hs $h $j $W) ",")
              (Li (&->^ $j (Cf $h $true:tt) (Cf $h^ $e^)) ", 并且")
              (Li (Irred $h^ $e^) "."))
          "由求值关系, 必定有" (&= $j $0) ", " (&= $h^ $h) "以及" (&= $e^ $true:tt) ". 现在挑选"
          (&= $W^ $W) ". 由假设我们有" (Hs $h $j $W) ", 这是我们需要证明的两件事之一. "
          "我们必须证明的另一件事是" (&in (tu0 $k $true:tt) (VW $bool $W))
          " {译注: 原文此处写作" (&in (tu0 $k $true:tt) (EW $bool $W)) ", 但按表达式解释的定义, "
          "这里需要的是值解释.}. 这由值解释的定义立即得出, 因为布尔值总是在其中.")
    (Br)
    (Case (RN "T-False") ", 与" (RN "T-True") "的情形类似.")
    (Br)
    (Case (RN "T-Var") ", 同样与" (RN "T-True") "的情形类似, 但为了论证"
          (&in (tu0 $k (app $gamma $x)) (EW $tau $W)) ", 我们使用假设"
          (&in (tu0 $k $gamma) (GW Γ $W)) "以及" (Vd Γ (&: $x $tau)) ".")
    (P (Case (RN "T-Deref") ", 令" $W ", " (&> $k $0) "以及" (&in (tu0 $k $gamma) (GW Γ $W))
             "给定, 并证明:"
             (MB (&in (tu0 $k $dge) (EW $tau $W)))
             "为此, 令" (&< $j $k) ", " $h ", " $h^ "和" $e^ "给定, 使得"
             (Ul (Li (Hs $h $j $W) ",")
                 (Li (&->^ $j (Cf $h $dge) (Cf $h^ $e^)) ", 并且")
                 (Li (Irred $h^ $e^) "."))
             "由所假设的求值, 要么被解引用的表达式" $ge "卡住了, 要么它求值到某个值, 即"
             (Ol (Li (&->^ $j (Cf $h $ge) (Cf $h^^ $e^^)) "并且" (Irred $h^^ $e^^) ", 对于某个" $h^^
                     "以及非值" $e^^ ".")
                 (Li (&->^ $i (Cf $h $ge) (Cf $h^^ $v)) ", 对于某个" $h^^ ", 值" $v ", 以及" (&< $i $j) "."))
             "在情形1中, 我们使用我们的归纳假设: " (Mo:Vd Γ (&: $e $refT)) ". 由此我们得出对于某个" $W^
             "有" (&in (tu0 $k-j $e^^) (VW $refT $W^)) ", 这意味着" $e^^ "是一个值, 与它是非值相矛盾."))
    (P "在情形2中, 我们使用同一个归纳假设, 得到"
       (Ul (Li (Hs $h^^ $k-i $W^^) "以及")
           (Li (&in (tu0 $k-i $v) (VW $refT $W^^))))
       "其中" (&sqsupe $W^^ $W) ". 由值解释的定义, 这意味着对于某个位置" $l "有" (&= $v $l)
       ". 现在解引用可以发生了, 即"
       (MB (&-> (Cf $h^^ $l) (Cf $h^^ (app $h^^ $l))))
       "堆只包含值, 所以" (Cf $h^^ (app $h^^ $l)) "必定是不可归约的. 由于我们考虑的是所假设的求值, 必定有"
       (&= $h^ $h^^) "以及" (&= $e^ (app $h^ $l)) ". 我们现在想要挑选表达式关系所需的世界. 我们的选择需要满足"
       (Hs $h^ $k-j $W^) "以及" (&sqsupe $W^ $W) ". 由于解引用没有改变堆, 而我们假设了" $h^^ "在" $W^^
       "下的堆满足, 我们可以简单地挑选" (&= $W^ $W^^) ". 然而, 所假设的堆满足是针对步数" $k-i
       "的, 但我们需要的是针对更小的步数" $k-j "的, 即" (Hs $h^ $k-j $W^)
       ". 一般来说, 当我们需要针对某个特定步数的某个东西时, 只需针对一个更大的步数证明它即可, 因为结果将由"
       (Ref "lem-down") "得出, 在这里也是如此.")
    (P "剩下要证明" (&in (tu0 $k-j (app $h^ $l)) (VW $tau $W^))
       ". 也就是说, 从堆中解引用出来的值是安全的. 为了证明这一点, 我们需要如下两点:"
       (Ul (Li "由" (Hs $h^ $k-i $W^) ", 我们得到" (&in (tu0 $k-i (app $h^ $l)) (XiW $W^ $l)) ".")
           (Li "由" (&in (tu0 $k-i $l) (VW $refT $W^)) ", 我们得到" (&=^ $k-i (XiW $W^ $l) (VV $tau)) "."))
       "由此, 我们得出" (&in (tu0 $k-i-1 (app $h^ $l)) (VW $tau $W^))
       " {译注: 原文此处写作" (VW $tau $W) ", 应为" (VW $tau $W^) ".} "
       "(记住" $k "-相等是用" $k "-截断来定义的, 而后者去掉了一步). 我们知道" (&< $i $j) ", 所以"
       (&<= $k-j $k-i-1) ", 于是所要的结果由" (Ref "lem-down") "得出.")
    (Case (RN "T-Alloc") ", 令" $W ", " (&> $k $0) "以及" (&in (tu0 $k $gamma) (GW Γ $W))
          "给定, 并证明:"
          (MB (&in (tu0 $k $rge) (EW $refT $W)))
          "为此, 令" (&< $j $k) ", " $h ", " $h^ "和" $e^ "给定, 使得"
          (Ul (Li (Hs $h $j $W) ",")
              (Li (&->^ $j (Cf $h $rge) (Cf $h^ $e^)) ", 并且")
              (Li (Irred $h^ $e^) "."))
          "{译注: 原文第二条写作" (&->^ $j (Cf $h $dge) (Cf $h^ $e^)) ", 应为从" (RN "T-Deref")
          "情形照抄过来时留下的笔误.} 由所假设的求值, 必定是如下情形之一"
          (Ol (Li (&->^ $j (Cf $h $ge) (Cf $h^^ $e^^)) "并且" (Irred $h^^ $e^^) ", 对于某个" $h^^
                  "以及非值" $e^^ ".")
              (Li (&->^ $i (Cf $h $ge) (Cf $h^^ $v)) ", 对于某个" $h^^ ", 值" $v ", 以及" (&< $i $j) "."))
          "在情形1中, 我们使用我们的归纳假设: " (Mo:Vd Γ (&: $e $tau)) ". 这给出对于某个" $W^ "有"
          (&in (tu0 $k-j $e^^) (VW $tau $W^)) ", 这意味着" $e^^ "是一个值, 与它不是值相矛盾.")
    (P "在情形2中, 我们使用同一个归纳假设, 得到"
       (Ul (Li (Hs $h^^ $k-i $W^^) "以及")
           (Li (&in (tu0 $k-i $v) (VW $tau $W^^))))
       "其中" (&sqsupe $W^^ $W) " {译注: 原文第二条写作" (VW $refT $W^^) ", 但这里的归纳假设是关于类型"
       $tau "的, 应为" (VW $tau $W^^) ".}. 既然" $e "已经被求值到一个值, 分配就可以发生了. 因此, 下一个求值步骤是"
       (MB (: (&-> (Cf $h^^ (RefE $v)) (Cf (ext $h^^ $l $v) $l))
              (Side "对于" (&!in $l (Dom $h^^)))))
       "{译注: 原文此处的左边写作" (Cf $h^^ $v) ", 漏掉了" $ref:tt ".} "
       "由于我们刚刚一直在看所假设的求值, 而这个表达式是不可归约的, 必定有" (&= $e^ $l) "以及"
       (&= $h^ $h:lv) ". 现在我们需要为表达式解释挑选世界. 在求值的最后一步中, 堆上分配了一个新的位置, "
       "所以我们不能挑选所假设的世界" $W^^ ", 因为它没有提到这个位置. 不过, 我们确实用它作为我们的世界的基础, 挑选"
       (&= $W^ $W:l) ", 即我们允许" $tau "的值解释中的任何东西驻留在位置" $l " (注意由于技术上的原因我们需要应用"
       $xi^-1 " -- 它可以放心地忽略). 这意味着我们需要证明如下几点"
       (Ul (Li (&sqsupe $W^ $W)
               (P "由" $sqsupe "的传递性, 只需证明" (&sqsupe $W^ $W^^) ", 因为我们已经知道"
                  (&sqsupe $W^^ $W) ". 直觉上, 这由" $W^ "用" $l "扩展了" $W^^ "这一事实得出. 由假设"
                  (&!in $l (Dom $h^^)) "以及" (Hs $h^^ $k-i $W^^) ", 我们知道" $l "不在" $W^^ "的定义域中."))
           (Li (Hs $h:lv $k-j $W^)
               (P "由上面的论证, 我们知道" $l "不在" $h^^ "的定义域中, 并且" (&= (Dom $h^^) (Dom $W^^))
                  ", 所以由我们定义" $W^ "的方式, 容易得出" (&= (Dom $h:lv) (Dom $W^)) ".")
               (P "取" (&in $l^ (Dom $W^)) ". 我们需要考虑两种情形:"
                  (Ul (Li (&= $l^ $l) ": 在这一情形下, 我们必须证明"
                          (&in (tu0 $k-j (app $h:lv $l)) (app (XiW $W^ $l) $W^)) ", 即"
                          (&in (tu0 $k-j $v) (VW $tau $W^)) ", 这由假设和" (Ref "lem-down") "得出.")
                      (Li (&!= $l^ $l) ": 这由" (Hs $h^^ $k-i $W^^) "以及" (XiW $W^^ $l)
                          "相对于世界是单调的这一事实得出 (为了看出必定如此, 看一看递归domain方程).")))
               "{译注: 第二种情形中的" (XiW $W^^ $l) "按文意应为" (XiW $W^^ $l^) ".}")
           (Li (&in (tu0 $k-i-1 $l) (VW $refT $W^))
               (P "这相当于证明" (&=^ $k-i-1 (&= (XiW $W^ $l) (Xi (app $xi^-1 (VV $tau)))) (VV $tau))
                  " {译注: 原文此处写作" (XiW $W $l) ", 应为" (XiW $W^ $l) ".}, 这是成立的, "
                  "因为如果它们相等, 那么当我们把它们限制到索引小于" $k-i-1
                  "的所有东西上时, 它们也相等.")))))
   (P "我们把上面这个证明中其余的情形留作练习.")
   (P "我们在前面章节中使用的安全性谓词需要在这个设定下稍作改变, 使它把堆考虑在内"
      (MB (Iff (Safe $e)
               (Fa (&cm $h^ $e^)
                   (&==> (&->* (Cf $empty $e) (Cf $h^ $e^))
                         (&disj (ValP $e^) (Ex (&cm $h^^ $e^^) (&-> (Cf $h^ $e^) (Cf $h^^ $e^^))))))))
      "我们现在证明标准的" (Q "第二个引理") ", 它说逻辑谓词足以证明安全性.")
   ((Lemma* #:id "lem-ref-adequacy")
    (MB (&==> (Mo:Vd $empty (&: $e $tau)) (Safe $e))))
   ((proof)
    "假设" (Mo:Vd $empty (&: $e $tau)) ", 并令" $h ", " $h^ ", " $e^ "给定, 使得"
    (&->* (Cf $h $e) (Cf $h^ $e^)) ". 按" (Irred $h^ $e^) "分情形进行."
    (Br)
    (Case (: $neg (Irred $h^ $e^)) ": 在这一情形下, 由irred的定义可知存在" $h^^ "和" $e^^ "使得"
          (&-> (Cf $h^ $e^) (Cf $h^^ $e^^)) ".")
    (Br)
    (Case (Irred $h^ $e^) ": 假设完成所假设的求值需要" $k "步, 即" (&->^ $k (Cf $empty $e) (Cf $h^ $e^))
          ". 现在使用假设" (Mo:Vd $empty (&: $e $tau)) ", 得到" (&in (tu0 $k+1 $e) (EW $tau $empty))
          ". 如果我们把这一点与所假设的求值, " (Irred $h^ $e^) "以及" (Hs $empty $k $empty)
          " (平凡地成立) 这一事实一起使用, 那么我们就得到" (&sqsupe $W^ $empty) ", 使得" (Hs $h^ $1 $W^)
          "并且" (&in (tu0 $1 $e^) (VW $tau $W^)) ". 这意味着" $e^ "确实是一个值."
          " {译注: 原文此处两次把" $e^ "写成了" $e ".}"))
   (P "现在证明类型安全性就是一件简单的事了.")
   ((Theorem* #:id "thm-ref-safe")
    (B "[带有引用的STLC是类型安全的]") " 若" (Vd $empty (&: $e $tau)) ", 则" (Safe $e) ".")
   ((proof)
    "由" (Ref "thm-ref-fp") "和" (Ref "lem-ref-adequacy") "得出.")
   (H3. "练习" #:id "ex-ref")
   (Ol (Li "验证" (app $UPred $A) "上的" $k "-相等满足必要的性质. 也就是说"
           (Ul (Li (=^ $0) "是全关系, 即" (Fa (&in (&cm $a $a^) (app $UPred $A)) (&=^ $0 $a $a^)) ".")
               (Li (&sube (=^ $k+1) (=^ $k)) ", 即"
                   (Fa (&in (&cm $a $a^) (app $UPred $A)) (&==> (&=^ $k+1 $a $a^) (&=^ $k $a $a^)))))
           (P $k "-相等还必须满足如下这个在上面的陈述中被省略了的性质"
              (MB (Fa (&in (&cm $a $a^) (app $UPred $A))
                      (&==> (@ (Fa (&in $k $NN) (&=^ $k $a $a^))) (&= $a $a^)))))
           "也就是说, 如果两个元素对任何索引都彼此近似, 那么它们事实上应当相等.")
       (Li "验证未来世界关系是一个偏序. 也就是说, 对于世界" $W ", " $W^ "和" $W^^
           ", 验证它满足如下三条性质"
           (Ul (Li "自反性: " (&sqsupe $W $W))
               (Li "反对称性: 若" (&sqsupe $W^ $W) "且" (&sqsupe $W $W^) ", 则" (&= $W $W^))
               (Li "传递性: 若" (&sqsupe $W^ $W) "且" (&sqsupe $W^^ $W^) ", 则" (&sqsupe $W^^ $W))))
       (Li "证明未来世界单调性引理, 即" (Ref "lem-world-mono") ".")
       (Li "证明向下封闭性引理, 即" (Ref "lem-down") ".")
       (Li "证明代换引理, 即" (Ref "lem-ref-subst") ".")
       (Li "在求解递归domain方程的那个空间中, 函数必须保持所添加的结构, 即步索引. 具体来说, "
           "所有的函数都必须是" (Em "非扩张的") ". 一个函数如果保持" $k "-相等, 它就是非扩张的, 即"
           (&: $f (&-> $X $Y)) "是非扩张的, 如果如下条件成立"
           (MB (Fa (&in (&cm $x $x^) $X)
                   (Fa (&in $k $NN) (&==> (&=^ $k $x $x^) (&=^ $k (app $f $x) (app $f $x^))))))
           "注意第一个" $k "-相等是为" $X "中的元素定义的, 而第二个" $k "-相等是为" $Y
           "中的元素定义的. 必须被保持的正是这些" $k
           "-相等. 值解释是递归domain方程在其中求解的那个空间的一个函数. 证明情况确实如此.")
       (Li "证明" (Ref "thm-ref-fp") "的其余情形, 即" (RN "T-Assign") ", " (RN "T-Abs") ", "
           (RN "T-App") "和" (RN "T-If") "."))
   (H3. "延伸阅读" #:id "further-reading")
   (P "我们推荐感兴趣的读者阅读讲义Logical Relations and References [Skorstengaard, 2015] 作为延伸阅读. "
      "它包含: 为了便于呈现而在这里省略的一些重要细节, 一个更有表达力的语言, "
      "它允许一些有趣的例子, 但也需要一种不同类型的世界, 以及一个逻辑关系而不是谓词. "
      "本章与那份讲义有一些重叠.")
   (H2 "致谢")
   (P "按照惯例, 作者要为这类文档中的任何以及所有错误承担责任. 然而, 我不. "
      "如果你发现了任何不对的地方, 请告诉我, 好让我弄清楚以下诸位中谁该为此负责: "
      "Amal Ahmed, Mathias Høier, Morten Krogh-Jespersen, Kent Grigo, 以及Kristoffer Just Andersen.")
   (H2 "参考文献")
   (Ul (Li "Benjamin C. Pierce. Types and Programming Languages. The MIT Press, 1st edition, 2002. "
           "ISBN 0262162091, 9780262162098.")
       (Li "Philip Wadler. Theorems for free! In Proceedings of the Fourth International Conference on "
           "Functional Programming Languages and Computer Architecture, FPCA '89, pages 347–359, "
           "New York, NY, USA, 1989. ACM. ISBN 0-89791-328-0. doi: 10.1145/99370.99404. URL "
           (Href "http://doi.acm.org/10.1145/99370.99404" "http://doi.acm.org/10.1145/99370.99404") ".")
       (Li "John C. Mitchell and Gordon D. Plotkin. Abstract types have existential type. "
           "ACM Trans. Program. Lang. Syst., 10(3):470–502, July 1988. ISSN 0164-0925. "
           "doi: 10.1145/44501.45065. URL "
           (Href "http://doi.acm.org/10.1145/44501.45065" "http://doi.acm.org/10.1145/44501.45065") ".")
       (Li "Peter J. Landin. The mechanical evaluation of expressions. The Computer Journal, 6(4):308–320, 1964.")
       (Li "Lars Birkedal and Aleš Bizjak. A Taste of Categorical Logic " -- " tutorial notes. "
           (Href "http://cs.au.dk/~birke/modures/tutorial/categorical-logic-tutorial-notes.pdf"
                 "http://cs.au.dk/~birke/modures/tutorial/categorical-logic-tutorial-notes.pdf")
           ", 2014.")
       (Li "Lau Skorstengaard. Logical Relations and References. "
           (Href "http://cs.au.dk/~lask/references-main.pdf" "http://cs.au.dk/~lask/references-main.pdf")
           ", 2015."))
   (H2 "附录A: Landin之结")
   (P #:attr* '((id "appendix-a"))
      "在这一部分中, 我们展示"
      (CodeB "(let x = ref (\\ y : int. y) in
   x := (\\ n : int. (!x 0));
   !x) 0")
      "在" (Ref "references") "所呈现的带有引用的语言中的一个实现. 我们还演示了它如何导致递归.")
   (P "首先我们定义如下几个小部件:"
      (MB (Tab "right center left"
               (list $dummy $= (Lam (&: $x $Int) $x))
               (list $Landins $= (Lam (&: $y $int->int) (Deref $x)))
               (list $knot $= (Assign $x $knotfn))))
      "程序的实现是"
      (MB (Ap (@ $Lknot:app) $0))
      "它确实能通过类型检查, 正如下面的类型推导树所展示的 (令" (&= $tau $int->int) "):")
   (Rules
    (Rl #f
        (Rl #f
            (Rl #f (Vx $x:ref (&: $x $tref)))
            (Rl #f
                (Rl #f
                    (Rl #f
                        (Rl #f (Vx (Cx $x:ref (&: $n $Int)) (&: $x $tref)))
                        (Vx (Cx $x:ref (&: $n $Int)) (&: (Deref $x) $tau)))
                    (Rl #f (Vx (Cx $x:ref (&: $n $Int)) (&: $0 $Int)))
                    (Vx (Cx $x:ref (&: $n $Int)) (&: (Ap (Deref $x) $0) $Int)))
                (Vx $x:ref (&: $knotfn $tau)))
            (Vx $x:ref (&: (Assign $x $knotfn) $tau)))
        (Vx $x:ref (&: $knot $tau)))
    (Rl #f
        (Rl #f
            (Rl #f
                (Rl #f
                    (Rl #f
                        (Rl #f (Vx (Cx $x:ref (&: $y $tau)) (&: $x $tref)))
                        (Vx (Cx $x:ref (&: $y $tau)) (&: (Deref $x) $tau)))
                    (Vx $x:ref (&: $Landins (&-> $tau $tau))))
                (Dv (Vx $x:ref (&: $knot $tau)))
                (Vx $x:ref (&: (Ap $Landins $knot) $tau)))
            (Vd00 (&: (Lam $x $tref (Ap $Landins $knot)) (&-> $tref $tau))))
        (Rl #f
            (Rl #f
                (Rl #f (Vx (&: $x $Int) (&: $x $Int)))
                (Vd00 (&: $dummy $int->int)))
            (Vd00 (&: (RefE $dummy) $tref)))
        (Vd00 (&: $Lknot:app $tau)))
    (Rl #f
        (Dv (Vd00 (&: $Lknot:app $tau)))
        (Rl #f (Vd00 (&: $0 $Int)))
        (Vd00 (&: (Ap (@ $Lknot:app) $0) $Int))))
   (P "为了看出这个表达式如何发散, 我们首先考虑应用的左边, 结在那里被准备好:"
      (MB (Tab "left"
               (list (Cf $h $Lknot:app))
               (list (Ind 2 $-> (Cf $hl:d (Ap (@ $Lknot) $l))))
               (list (Ind 2 $-> (Cf $hl:d (Sb (@ (Ap $Landins $knot)) (&/ $l $x)))))
               (list (Ind 2 $equiv (Cf $hl:d (Ap (Sb $Landins (&/ $l $x)) (@ (Assign $l $knotfn:l))))))
               (list (Ind 2 $-> (Cf $hl:k (Ap (Sb $Landins (&/ $l $x)) (@ $knotfn:l)))))
               (list (Ind 2 $-> (Cf $hl:k (Deref $l))))
               (list (Ind 2 $-> (Cf $hl:k $knotfn:l)))))
      "结准备好之后, 把它应用于0来激活它"
      " {译注: 原文此处写作" (Q "With the not prepared") ", 应为" (Q "With the knot prepared") ".}"
      (MB (Tab "left"
               (list (Cf $h (Ap (@ $Lknot:app) $0)))
               (list (Ind 2 $->* (Cf $hl:k (Ap (@ $knotfn:l) $0))))
               (list (Ind 2 $-> (Cf $hl:k (@ (Ap (Deref $l) $0)))))
               (list (Ind 2 $-> (Cf $hl:k (@ (Ap (@ $knotfn:l) $0)))))
               (list (Ind 2 $-> (Cf $hl:k (@ (Ap (Deref $l) $0)))))
               (list (Ind 2 $-> (Cf $hl:k (@ (Ap (@ $knotfn:l) $0)))))
               (list (Ind 2 $-> (Cf $hl:k (@ (Ap (Deref $l) $0)))))
               (list (Ind 2 $-> (Cf $hl:k (@ (Ap (@ $knotfn:l) $0)))))
               (list (Ind 2 $-> $..h))))
      "执行不断地在两个格局之间交替, 所以它发散了.")
   ))
