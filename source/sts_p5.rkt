#lang racket
(provide sts_p5)
(require "sts_defs.rkt")
;local notation
(define (pt l v) (&\|-> l v))
(define $int*int (&c* $int $int))
(define $euclid (Rm "euclid"))
(define $mod (Rm "mod"))
(define $gcd (Rm "gcd"))
(define $div (Kw "div"))
(define (Div: a b) (split2 a $div b))
(define $even (Sf "even"))
(define $P^ (&prime $P))
(define $Q^ (&prime $Q))
(define $ell_2:l (_ $ell $2))
(define (P: x) (app $P x))
(define (Q: x) (app $Q x))
(define (R: x) (app $R x))
(define $x:X (&: $x $X))
(define $y:X (&: $y $X))
(define $HT (Ht $P $e $v (Q: $v)))
(define (FixE f x e) (: (split2 $fix:k f x) $. e))
(define $fixfxe (FixE $f $x $e))
(define $num* (Mo "&#8727;"))
(define $fib (Sf "fib"))
(define $fib:r (Rm "fib"))
(define $n:r (Rm "n"))
(define $fac (Rm "fac"))
(define $n-1 (&- $n $1))
(define $n-2 (&- $n $2))
(define $n-1:n (Num $n-1))
(define $n-2:n (Num $n-2))
(define $2:n (Num 2))
(define $42:n (Num 42))
(define $F_n:n (Num (_ $F $n)))
(define $F_n-1:n (Num (_ $F $n-1)))
(define $F_n-2:n (Num (_ $F $n-2)))
(define $n>1 (&> $n $1))
(define (v= x) (&= $v x))
(define (w= x) (&= $w x))
(define $chain (Rm "chain"))
(define (Chain a b) (appl $chain a b))
(define (Chain_ n a b) (appl (_ $chain n) a b))
(define $cycle (Rm "cycle"))
(define $swap (Rm "swap"))
(define $e_own (_ $e (Sf "own")))
(define $None (Sf "None"))
(define $Some (Sf "Some"))
(define $nil (Sf "nil"))
(define $skip (Kw "skip"))
(define $list:p (Rm "list"))
(define (LP v l) (appl $list:p v l))
(define $xs (It "xs"))
(define $ys (It "ys"))
(define $xr (It "xr"))
(define $:: (Mo "::"))
(define (&:: a b) (: a $:: b))
(define $++ (Mo "++" #:attr* '((lspace "0.2em") (rspace "0.2em"))))
(define (&++ a b) (: a $++ b))
(define $app:r (Rm "app"))
(define (LetD x e1 e2) (split2 $let:k (&:= x e1) $in:k e2))
(define (LetL x e1) (split2 $let:k (&:= x e1) $in:k))
(define (NewE . x*) (apply appl $new:k x*))
(define $h_in (_ $h (It "in")))
(define $h_out (_ $h (It "out")))
(define (BigSep i P) (: (_ (Mo "&#8727;" #:attr* '((mathsize "1.6em"))) i) P))
(define (Blue . x*)
  (keyword-apply Mrow '(#:attr*) '(((mathcolor "blue"))) x*))
(define (Asn P) (Blue (cur0 P)))
(define (step a b) (&->pure a b))
(define $matchL (split2 $match:k $x $with:k))
;rows of Defs for a function defined by matching on None/Some r
(define (MatchD lhs none some)
  (list (list lhs $:= $matchL)
        (list $ $ (Ind 1 (split2 $\| $None $=> none)))
        (list $ $ (Ind 1 (split2 $\| (Ap $Some $r) $=> some)))
        (list $ $ $end:k)))
(define $ax (tu0 $a $x))
(define (LetR e) (LetD $ax (Deref $r) e))
(define $mod:spec
  (Ht (&conj (&>= $a $0) (&> $b $0)) (appl $mod $a $b) $c
      (∃ (&>= $k $0) (&conj (&= $a (&+ (&d* $b $k) $c)) (: $0 $<= $c $< $b)))))
(define $euclid:spec
  (Ht (&conj (&>= $a $0) (&>= $b $0)) (appl $euclid $a $b) $c (appl $gcd $a $b $c)))
(define sts_p5
  (list
   (H2. "程序逻辑" #:id "sec-5")
   ((Figure* #:id "fig-1")
    "我们在下文中所考虑的语言的句法."
    (MB (Gram
         (list "项" $e (Alt $x $v $fixfxe (Ap $e_1 $e_2) (Bop $e_1 $o $e_2) (If $e_1 $e_2 $e_3)))
         (list "" $ $\| (Alt (tu0 $e_1 $e_2) (Proj $1 $e) (Proj $2 $e) (Inj $1 $e) (Inj $2 $e)))
         (list "" $ $\| (Match $e_1 $x $e_2 $y $e_3))
         (list "值" $v (Alt $fixfxe $n:n (tu0 $v_1 $v_2) (Inj $1 $v) (Inj $2 $v) $true:k $false:k)))))
   (P "对于到目前为止的每一种语言, 我们都首先定义其操作语义, 然后使用操作语义来对语言的项进行推理. "
      "现在我们转向一种不同的方法, 其有时被称为" (Em "公理语义")
      ": 公理语义以程序逻辑的形式为程序赋予意义, 而程序逻辑是一集我们可以用来模块化地对程序进行推理的规则.")
   (P (RI "为什么要用公理语义?") "与基于操作语义和类型的语言模型相对, 公理语义的目标是组合性的" (Em "程序验证")
      ". 例如, 考虑验证计算最大公约数的Euclid算法:"
      (MB (Defs
           (list (appl $euclid $a $b) $:=
                 (If (&== $b $0) $a (appl $euclid $b (appl $mod $a $b))))
           (list (appl $mod $a $b) $:= (&- $a (: (@ (Div: $a $b)) $num* $b)))))
      "在基于类型的逻辑关系中, 我们至多可以将这两个函数的类型都定为" (&-> $int*int $int) ". 但是即便对于类型"
      (&-> $int*int $int) ", 我们也有这样的问题: 当" (&= $b $0) "时, " (Div: $a $b)
      "可能会卡住. 那么我们要如何对这两个函数说出任何有用的东西呢? 有了程序逻辑 (即公理语义), 我们就可以给出这些函数的组合性的"
      (Em "规约") ". 例如, 我们可以将规约表达为" (Em "Hoare三元组") ":"
      (MB $mod:spec)
      (MB $euclid:spec)
      "其中" $gcd "是一个谓词, 其表达了" $c "是" $a "和" $b "的最大公约数. 这样的三元组" $HT "表达了如果" (Em "前条件") $P
      "为真, 那么" $e "将会执行到一个满足" (Em "后条件") (Q: $v) "的值" $v
      " (如果它终止的话). 正如我们将在下面看到的, 当我们证明这样的三元组时, 我们会得知一些信息 (例如来自情况区分的信息), "
      "而我们可以用这些信息来为之后的推理步骤 (例如" $mod "的应用) 提供正当性.")
   (H3. "Hoare逻辑" #:id "sec-5.1")
   (P "我们从程序逻辑的典范例子开始: " (Em "Hoare逻辑") " " (Cites 5) ". 在我们的设定中, 我们讨论一种Hoare逻辑, 其Hoare三元组"
      $HT "针对的是一种扩展的" $lambda "演算的项, 其如" (Ref "fig-1")
      "所示. {原注: 由于我们考虑的是" $lambda "演算而不是命令式语言 (更传统的Hoare逻辑表述考虑的是后者), "
      "我们的语言中没有显式的变量赋值. 相应地, 我们的前条件和后条件不包含" (Em "变量赋值")
      ", 而且我们使用代换而不是更新前条件和后条件.} 我们的逻辑具有以下的命题:"
      (MB (Gram (list "命题" (&cm $P $Q $R)
                      (Alt $phi (∃ $x (P: $x)) (∀ $x (P: $x)) (&conj $P $Q) (&disj $P $Q)))))
      "其中" $phi "是一个任意的元层次命题 (例如" $True ", " $False ", " (&< $n $0) ", 或者" (app $even $k)
      "). {原注: 在Rocq机械化中, 我们可以在这里包含任何Rocq层次的命题, 其写作"
      (: (Mo "&ulcorner;") $phi (Mo "&urcorner;")) ".}")
   (JHead "命题的证明规则" (&vdash $P $Q))
   (Rules
    (Rule "Refl" (&vdash $P $P))
    (Rule "Trans" (&vdash $P $Q) (&vdash $Q $R) (&vdash $P $R))
    (Rule "Pure" $phi (&vdash $P $phi))
    (Rule "FromPure" (&vdash $P $phi) (&=> $phi (@ (&vdash $P $Q))) (&vdash $P $Q))
    (Rule "AndElimL" (&vdash (&conj $P $Q) $P))
    (Rule "AndElimR" (&vdash (&conj $P $Q) $Q))
    (Rule "AndIntro" (&vdash $P $Q) (&vdash $P $R) (&vdash $P (&conj $Q $R)))
    (Rule "OrIntroL" (&vdash $P (&disj $P $Q)))
    (Rule "OrIntroR" (&vdash $Q (&disj $P $Q)))
    (Rule "OrElim" (&vdash $P $R) (&vdash $Q $R) (&vdash (&disj $P $Q) $R))
    (Rule "AllIntro" (∀ $x:X (@ (&vdash $P (Q: $x)))) (&vdash $P (∀ $x:X (Q: $x))))
    (Rule "AllElim" $y:X (&vdash (@ (∀ $x:X (P: $x))) (P: $y)))
    (Rule "ExistIntro" $y:X (&vdash $P (Q: $y)) (&vdash $P (∃ $x:X (Q: $x))))
    (Rule "ExistElim" (∀ $x:X (@ (&vdash (P: $x) $Q))) (&vdash (∃ $x:X (P: $x)) $Q)))
   (P "这里, 我们用" (Q $=>) "来记" (Em "元层次") "的蕴涵. (你可以将其想成Rocq的蕴涵.)")
   ((Exercise* #:id "ex-61")
    "推导一些常见的证明原理:"
    (Rules
     (Rule "Weakening" (&vdash $P $R) (&vdash (&conj $P $Q) $R))
     (Rule "True" (&vdash $P $True))
     (Rule "False" (&vdash $False $P))
     (Rule "AndComm" (&vdash (&conj $P $Q) (&conj $Q $P)))
     (Rule "OrComm" (&vdash (&disj $P $Q) (&disj $Q $P)))
     (Rule "AllComm" (&vdash (∀ $x $y (appl $P $x $y)) (∀ $y $x (appl $P $x $y))))
     (Rule "ExComm" (&vdash (∃ $x $y (appl $P $x $y)) (∃ $y $x (appl $P $x $y))))))
   (JHead "Hoare规则" $HT)
   (Rules
    (Rule "Value" (Ht (P: $v) $v $w (P: $w)))
    (Rule "Consequence" (&vdash $P^ $P) (@ (∀ $v (&vdash (Q: $v) (app $Q^ $v)))) $HT
          (Ht $P^ $e $v (app $Q^ $v)))
    (Rule "Bind" $HT (∀ $v (Ht (Q: $v) (Plug $K $v) $w (R: $w))) (Ht $P (Plug $K $e) $w (R: $w)))
    (Rule "Pure" (&vdash $P $phi) (&=> $phi $HT) $HT)
    (Rule "Exists" (∀ $x:X (Ht (P: $x) $e $v (Q: $v))) (Ht (∃ $x:X (P: $x)) $e $v (Q: $v)))
    (Rule "PureStep" (step $e_1 $e_2) (Ht $P $e_2 $v (R: $v)) (Ht $P $e_1 $v (R: $v))))
   (JHead "纯步骤" (step $e_1 $e_2))
   (Rules
    (Rule #f (step $e_1 $e_2) (step (Plug $K $e_1) (Plug $K $e_2)))
    (step (&+ $n:n $m:n) (Num (&+ $n $m)))
    (step (&- $n:n $m:n) (Num (&- $n $m)))
    (Rule #f (&!= $m $0) (step (Div: $n:n $m:n) (Num (&/ $n $m))))
    (Rule #f (&= $n $m) (step (&== $n:n $m:n) $true:k))
    (Rule #f (&!= $n $m) (step (&== $n:n $m:n) $false:k))
    (step (Ap (@ $fixfxe) $v) (Subst $e $fixfxe $f $v $x))
    (step (: $n:n $num* $m:n) (Num (&d* $n $m)))
    (step (If $true:k $e_1 $e_2) $e_1)
    (step (If $false:k $e_1 $e_2) $e_2)
    (step (Match (Inj $1 $v) $x $e_1 $y $e_2) (Subst $e_1 $v $x))
    (step (Proj $1 (tu0 $v_1 $v_2)) $v_1)
    (step (Match (Inj $2 $v) $x $e_1 $y $e_2) (Subst $e_2 $v $y))
    (step (Proj $2 (tu0 $v_1 $v_2)) $v_2))
   (P "{译注: 原文" (_ $inj:k $2) "情形的规则中, 右侧写作" (Subst $e_2 $v $x) ", 但该分支所绑定的变量是" $y ".}")
   ((Exercise* #:id "ex-62")
    "传统上, Hoare逻辑的呈现不带有规则" (RN "PureStep") ". 作为替代, 遵循" (Em "公理风格")
    ", 其呈现带有针对所有语言联结词的结构规则. 推导以下的结构规则:"
    (Rules
     (Rule "Rec" (Ht $P (Subst $e $fixfxe $f $v $x) $w (Q: $w)) (Ht $P (Ap (@ $fixfxe) $v) $w (Q: $w)))
     (Rule "IsNeq" (Ht (&!= $n $m) (&== $n:n $m:n) $v (v= $false:k)))
     (Rule "Sub" (Ht $True (&- $n:n $m:n) $v (v= (Num (&- $n $m)))))
     (Rule "Add" (Ht $True (&+ $n:n $m:n) $v (v= (Num (&+ $n $m)))))
     (Rule "IfFalse" (Ht $P $e_2 $v (Q: $v)) (Ht $P (If $false:k $e_1 $e_2) $v (Q: $v)))))
   ((Exercise* #:id "ex-63")
    "推导以下针对带有纯前条件的Hoare三元组的规则:"
    (Rules
     (Rule "PurePre" (split2 (Ht $phi $e $v (Q: $v)) (Mo "&Longleftrightarrow;")
                             (@ (&=> $phi (Ht $True $e $v (Q: $v))))))))
   (P (RI "程序验证") "我们使用" $HT "的规则来验证Fibonacci函数的以下实现:"
      (MB (FixE $fib:r $n:r
                (If (&== $n:r $0:n) $0:n
                    (If (&== $n:r $1:n) $1:n
                        (&+ (app $fib:r (&- $n:r $1:n)) (app $fib:r (&- $n:r $2:n))))))))
   ((Lemma* #:id "e-75")
    (Ht (&>= $n $0) (Ap $fib $n:n) $v (v= $F_n:n)) ", 其中" (_ $F $n) "是第" $n "个Fibonacci数.")
   ((proof)
    "根据" (RN "PurePre") ", 令" (&>= $n $0) ". 我们通过对于" $n "进行强归纳来证明"
    (Ht $True (Ap $fib $n:n) $v (v= $F_n:n)) ". 基本情形由" (Ref "e-76") "得出, 而递归情形由" (Ref "e-77") "得出.")
   ((Lemma* #:id "e-76")
    (Ht $True (Ap $fib $0:n) $v (v= $0)) "且" (Ht $True (Ap $fib $1:n) $v (v= $1)) ".")
   ((Exercise* #:id "ex-64") "证明" (Ref "e-76") ".")
   ((Lemma* #:id "e-77")
    (Rules
     (Rule #f
           (Ht $True (app $fib $n-1:n) $v (v= $F_n-1:n))
           (Ht $True (app $fib $n-2:n) $v (v= $F_n-2:n))
           (Ht $n>1 (Ap $fib $n:n) $v (v= $F_n:n)))))
   ((proof)
    "根据" (RN "PurePre") ", 令" $n>1 ". 通过执行若干个纯步骤 (例如" $if:k "表达式的条件), 剩下要证明"
    (Ht $True (&+ (app $fib $n-1:n) (app $fib $n-2:n)) $v (v= $F_n:n)) ". 我们用" (RN "Bind") "绑定"
    (app $fib $n-2:n) ", 并使用我们关于递归调用的假设. 剩下要证明"
    (Ht (v= $F_n-2:n) (&+ (app $fib $n-1:n) $v) $w (w= $F_n:n)) ", 于是根据" (RN "PurePre") "即"
    (Ht $True (&+ (app $fib $n-1:n) $F_n-2:n) $w (w= $F_n:n)) ". 类似地, 我们对带有" $n-1:n
    "的递归调用求值, 于是我们剩下要证明" (Ht $True (&+ $F_n-1:n $F_n-2:n) $w (w= $F_n:n))
    ", 其可由一个纯步骤和规则" (RN "Value") "得出.")
   ((Exercise* #:id "ex-65")
    (B "[老派] ") "证明"
    (Rules
     (Rule #f
           (Ht $True (Ap $fib $n-1:n) $v (v= $F_n-1:n))
           (Ht $True (Ap $fib $n-2:n) $v (v= $F_n-2:n))
           (Ht $n>1 (Ap $fib $n:n) $v (v= $F_n:n))))
    "而" (Em "不") "使用规则" (RN "PureStep") ", 作为替代, " (Em "只") "使用你之前所推导的结构规则. {译注: 原文第二个前提的后条件漏掉了" (: $v $=) ".}")
   ((Example* #:id "e-78")
    (B "[Euclid] ") "我们也可以验证上面所给出的" $euclid "函数的规约:"
    (MB $mod:spec)
    (MB $euclid:spec)
    (P $mod "的规约可以使用Hoare三元组的规则和标准的数学推理来直接验证. " $euclid "的规约通过对于" (&>= $b $0)
       "进行强归纳来证明. 我们对" $b "进行情况分析, 最终得到一个基本情形和归纳步骤:"
       (Rules (Ht $True (Ap $euclid (Num $a) $0:n) $v (v= $a)))
       (Rules
        (Rule #f
              (∀ $c (Ht (: $0 $<= $c $< $b) (Ap $euclid (Num $b) (Num $c)) $d (appl $gcd $b $c $d)))
              (Ht (&conj (&> $b $0) (&>= $a $0)) (Ap $euclid (Num $a) (Num $b)) $c (appl $gcd $a $b $c))))
       "对于归纳步骤, 我们将归纳假设用于" $mod "的结果, 然后运用性质"
       (&<=> (appl $gcd $b $c $d) (appl $gcd (&+ (&d* $b $k) $c) $b $d)) "."))
   ((Exercise* #:id "ex-66")
    "令"
    (MB (&:= (split2 $fix:k $fac $n:r)
             (If (&== $n:r $0:n) $1:n (: $n:r $num* (app $fac (&- $n:r $1:n))))) ".")
    "证明" $fac "计算阶乘函数: " (Ht (&>= $n $0) (Ap $fac $n:n) $v (v= (Num (&fact $n)))) ".")
   (H3. "分离逻辑" #:id "sec-5.2")
   (P "我们在上面所见到的Hoare逻辑是相当有限的, 因为它只能用来对纯的函数式程序进行推理. "
      "为了支持对于带有堆的程序进行更具表达力的推理, 我们现在转向Hoare逻辑的一个后继者: " (Em "分离逻辑") " " (Cites 10)
      ". {原注: 传统上, Hoare逻辑是为命令式语言设计的. 相应地, 它们以变量赋值的形式内建了对于程序状态进行推理的支持. "
      "然而, 它们没有使内存位置成为一等值, 因此其表达能力不及支持嵌套引用和链表的分离逻辑.}")
   (P "我们扩展我们的命题, 项, 以及值:"
      (MB (Gram
           (list "命题" (&cm $P $Q $R) (Alt $..c (pt $ell $v) (&sep $P $Q)))
           (list "项" $e (Alt $..c (NewE $e) (Store $e_1 $e_2) (Deref $e)))
           (list "值" $v (Alt $..c $ell))))
      "命题" (pt $ell $v) " (读作" (Q $ell "指向" $v) ") 断言位置" $ell "当前存储着值" $v ". 命题" (&sep $P $Q) "称为"
      (Em "分离合取") ". 与合取类似, 它断言" $P "和" $Q "都为真. 使它特别的" -- "也是分离逻辑的标志性特征" --
      "在于它确保" $P "和" $Q "由堆的" (Em "不相交") "的部分所满足. 也就是说, 命题" (&sep (pt $ell $v) (pt $ell $w))
      "为假 (即便" (&= $v $w) "), 因为两个合取支并不指涉堆的分离的部分. 相应地, 命题"
      (&sep (pt $ell $v) (pt $ell^ $w)) "确保了" (&!= $ell $ell^) "且" (pt $ell $v) "且" (pt $ell^ $w) ".")
   (JHead "命题的证明规则" (&vdash $P $Q))
   (Rules
    (Rule "SepWeaken" (&vdash (&sep $P $Q) $P))
    (Rule "SepTrue" (&vdash $P (&sep $P $True)))
    (Rule "SepComm" (&vdash (&sep $P $Q) (&sep $Q $P)))
    (Rule "SepSplit" (&vdash $P $P^) (&vdash $Q $Q^) (&vdash (&sep $P $Q) (&sep $P^ $Q^)))
    (Rule "SepAssoc" (&dashvdash (&sep $P (@ (&sep $Q $R))) (&sep (@ (&sep $P $Q)) $R)))
    (Rule "ExistsSep" (&vdash (&sep (@ (∃ $x:X (P: $x))) $Q) (@ (∃ $x:X (&sep (P: $x) $Q)))))
    (Rule "PointstoSep" (&vdash (&sep (pt $ell $v) (pt $ell $w)) $False))
    (Rule "PointstoAnd" (&vdash (&conj (pt $ell $v) (pt $ell $w)) (&= $v $w))))
   (P "我们用" (&dashvdash $P $Q) "作为" (&vdash $P $Q) "且" (&vdash $Q $P) "的简写.")
   ((Exercise* #:id "ex-67")
    "推导以下的证明规则:"
    (Rules
     (Rule "PointstoDisj" (&vdash (&sep (pt $ell $v) (pt $ell^ $w)) (&!= $ell $ell^)))
     (Rule "SepExists" (&dashvdash (&sep (@ (∃ $x:X (P: $x))) $Q) (@ (∃ $x:X (&sep (P: $x) $Q)))))))
   ((Example* #:id "e-79")
    (B "[链] ") "使用分离合取, 我们可以简洁地表达引用链的概念:"
    (MB (Defs
         (list (Chain $ell $r) $:= (∃ (&> $n $0) (Chain_ $n $ell $r)))
         (list (Chain_ $0 $ell $r) $:= (&= $ell $r))
         (list (Chain_ (&+ $n $1) $ell $r) $:= (∃ $t (&sep (pt $ell $t) (Chain_ $n $t $r))))))
    (P "让我们来看一条简单的链:"
       (MB (&vdash (&sep (pt (_ $ell $2) (_ $ell $3)) (pt (_ $ell $1) (_ $ell $2)) (pt (_ $ell $3) (_ $ell $4)))
                   (Chain (_ $ell $1) (_ $ell $4))) ".")
       "我们也可以确立链的一些简单的性质:"
       (MB (Defs
            (list (pt $ell $r) $vdash (Chain $ell $r))
            (list (&sep (pt $ell $r) (Chain $r $t)) $vdash (Chain $ell $t))
            (list (&sep (Chain $ell $r) (Chain $r $t)) $vdash (Chain $ell $t))
            (list (&sep (Chain $ell $r) (Chain $ell $t)) $vdash $False)
            (list (&sep (Chain $ell $r) (Chain $r $ell)) $vdash (app $cycle $ell))))
       "其中" (&:= (app $cycle $ell) (Chain $ell $ell)) "."))
   ((Exercise* #:id "ex-68") "证明链的这些性质.")
   ((Exercise* #:id "ex-69")
    (B "[尴尬的环] ") "你能证明" (&vdash (app $cycle $ell) (∃ $r (&sep (Chain $ell $r) (Chain $r $ell)))) "吗?")
   (JHead "分离逻辑规则" $HT)
   (P "我们用以下的分离逻辑证明规则来扩展我们的Hoare证明规则."
      (Rules
       (Rule "Frame" $HT (Ht (&sep $P $R) $e $v (&sep (Q: $v) $R)))
       (Rule "New" (Ht $True (New $v) $w (∃ $ell (&sep (&= $w $ell) (pt $ell $v)))))
       (Rule "Store" (Ht (pt $ell $v) (Store $ell $w) $blank (pt $ell $w)))
       (Rule "Load" (Ht (pt $ell $v) (Deref $ell) $w (&sep (&= $w $v) (pt $ell $v)))))
      "注意, " (RN "Frame") "完全不关心其所应用于的表达式" $e "是什么, 而所有其他的规则 (即" (RN "New") ", " (RN "Store")
      "和" (RN "Load") ") 都是结构性的: 它们只适用于特定形式的表达式. 在这四条规则之中, 规则" (RN "Frame")
      "最值得关注: 它是分离逻辑的核心. 既然分离合取" (&sep $P $R) "表达了" $P "和" $R "断言的是关于堆的"
      (Em "不相交") "部分的事实, 我们就知道, 如果" $e "只需要堆的" $P "部分, 那么" $R "保持不变, 并且在" $e "执行之后再次成立.")
   ((Exercise* #:id "ex-70")
    "对于" (&:= (Assert $e) (If $e $unit (Ap $0:n $0:n))) ", 证明如果" (Ht $P $e $v (v= $true:k)) ", 那么"
    (Ht $P (Assert $e) $v (v= $unit)) ".")
   (P (RI "所有权推理") "让我们再稍微多谈一会儿框架规则. 它所封装的是分离逻辑的所谓" (Q "所有权推理")
      ". 其想法是, 断言" (pt $ell $v) "表达了对于位置" $ell "的" (Q "所有权") ". 拥有一个位置" $ell
      "意味着没有其他的程序部分可以操纵它. 例如, 在三元组"
      (Ht (pt $ell $0:n) (Ap $f (tu0 $ell $ell^)) $blank (pt $ell $42:n)) "中, 函数" $f "在调用期间"
      (Q "拥有") $ell ", 并且它可以确信没有其他的程序部分 (即便是在并发的设定中) 会干涉" $ell ". 此外, 从三元组"
      (Ht (pt $ell $0:n) (Ap $f (tu0 $ell $ell^)) $blank (pt $ell $42:n)) "我们知道, " $f (Em "只")
      "需要当前堆中的位置" $ell -- "所有其他位置的所有权都可以用框架规则绕过这个函数调用而得到保留. 例如, 我们可以验证以下程序:"
      (MB (&:= $e_own (LetD $x (NewE $0:n) (LetD $y (NewE $42:n)
                                                (Seq (appl $f $x $y) (Assert (&== (Deref $x) (Deref $y)))))))))
   ((Lemma* #:id "e-80") (Ht $True $e_own $blank $True) ".")
   (sketch
    "对于这条引理在纸面上的证明, 我们使用一种针对Hoare三元组的典型证明风格. 我们将在每一行之前/之后成立的断言写在花括号中 "
    "(并且我们对于位置使用与变量相同的名字):"
    (MB (Lines
         (Asn $True)
         (LetL $x (NewE $0:n))
         (Asn (pt $x $0:n))
         (LetL $y (NewE $42:n))
         (Asn (&sep (pt $x $0:n) (pt $y $42:n)))
         (: (appl $f $x $y) $sc)
         (Asn (&sep (pt $x $42:n) (pt $y $42:n)))
         (Assert (&== (Deref $x) (Deref $y)))
         (Asn (&sep (pt $x $42:n) (pt $y $42:n)))
         (Asn $True)))
    (P "注意, 我们在这里多次使用规则" (RN "Frame") ": 第一次使用它时, 我们将" (pt $x $0:n) "的所有权作为框架绕过" $y
       "的分配. 虽然框架规则的这次使用或许不是非常有趣, 但是第二次使用则是有趣的. 第二次使用框架规则时, 我们将" (pt $y $42:n)
       "的所有权作为框架绕过对" $f "的调用. 我们如何知道" $y "没有被" $f "改变呢? 答案是, " $f
       "在其前条件中只要求" (pt $x $0:n) "的所有权 (尽管它也接受" $y "作为参数), 因而" $e_own "可以保留" (pt $y $42:n)
       "的所有权: 我们可以将其作为框架绕过这个函数调用. 因此, 之后的" $assert:k "会成功也就不是非常令人惊讶了."))
   ((Exercise* #:id "ex-71")
    "通过证明"
    (MB (Ht (&sep (pt $ell $v) (pt $r $w)) (appl $swap $ell $r) $blank (&sep (pt $ell $w) (pt $r $v))))
    "来验证函数"
    (MB (&:= (appl $swap $x $y) (LetD $t (Deref $x) (Seq (Store $x (Deref $y)) (Store $y $t)))) "."))
   (P (RI "充分性") "如果我们验证了像" $swap "或" $fib:r "这样的函数, 那么我们实际上证明了" (Em "什么")
      "? 以下的充分性陈述可以为这个问题提供一些启发:")
   ((Statement* #:id "e-81")
    (B "[纯充分性] ") "如果" (Ht $True $e $v (app $phi $v)) "且" (&~>* (tu0 $e $h) (tu0 $e^ $h^)) ", 那么"
    (tu0 $e^ $h^) "可以走一步, 或者对于某个满足" (app $phi $v) "的" $v "有" (&= $e^ $v) ".")
   (P "直觉上, 这条陈述是说" $e "永远不会卡住, 并且如果它最终终止了, 那么其值满足后条件. "
      "为了对操纵堆的程序进行推理, 我们可以使用以下的加强版本:")
   ((Statement* #:id "e-82")
    (B "[充分性] ") "如果"
    (MB (Ht (BigSep (&in (pt $ell $v) $h_in) (pt $ell $v)) $e $v
            (∃ $h_out (&sep (@ (BigSep (&in (pt $ell $w) $h_out) (pt $ell $w))) (appl $phi $v $h_out)))))
    "且" (&supe $h $h_in) "且" (&~>* (tu0 $e $h) (tu0 $e^ $h^)) ", 那么" (tu0 $e^ $h^)
    "可以走一步, 或者对于某个" $v "有" (&= $e^ $v) ", 并且对于某个满足" (appl $phi $v $h_out) "的" $h_out "有"
    (&supe $h^ $h_out) ".")
   (P (RI "链表的例子") "让我们转向我们的第一个较大的例子: 验证一个链表实现. 我们递归地定义一个值" $v "表示列表" $xs "是什么意思:"
      (MB (Defs
           (list (LP $v $nil) $:= (&= $v $None))
           (list (LP $v (&:: $x $xr)) $:=
                 (∃ $ell $w (&sep (&= $v (app $Some $ell)) (pt $ell (tu0 $x $w)) (LP $w $xr))))))
      "这里, 我们用" $None "作为" (Inj $1 $unit) "的记号, 而用" $Some "作为" (_ $inj:k $2)
      "的记号. 对于列表的这种表示, 我们可以定义一系列标准的列表函数:"
      (MB (apply
           Defs
           (append
            (list (list (: (Rm "new") $af $unit) $:= $None)
                  (list (appl (Rm "cons") $a $x) $:= (LetD $r (NewE $a $x) (app $Some $r))))
            (MatchD (app (Rm "head") $x) $skip (LetR $a))
            (MatchD (app (Rm "tail") $x) $skip (LetR $x))
            (MatchD (app (Rm "len") $x) $0:n (LetR (&+ (app (Rm "len") $x) $1:n)))
            (MatchD (appl $app:r $x $y) $y
                    (LetR (Seq (Store $r (tu0 $a (appl $app:r $x $y))) (Ap $Some $r)))))))
      "我们来验证追加函数:")
   ((Lemma* #:id "e-83")
    (Ht (&sep (LP $v $xs) (LP $w $ys)) (appl $app:r $v $w) $u (LP $u (&++ $xs $ys))) ".")
   ((proof)
    "通过对于" $xs "进行归纳. 在" (&= $xs $nil) "的情形中, 我们需要证明"
    (MB (Ht (&sep (&= $v $None) (LP $w $ys)) (appl $app:r $v $w) $u (LP $u $ys)) ".")
    "在" (&= $xs (&:: $x $xr)) "的情形中, 给定归纳假设"
    (MB (∀ $v (Ht (&sep (LP $v $xr) (LP $w $ys)) (appl $app:r $v $w) $u (LP $u (&++ $xr $ys)))) ",")
    "我们需要证明"
    (MB (HtL (&sep (@ (∃ $ell $u (&sep (&= $v (app $Some $ell)) (pt $ell (tu0 $x $u)) (LP $u $xr)))) (LP $w $ys))
             (appl $app:r $v $w) $u
             (LP $u (&:: $x (@ (&++ $xr $ys))))))
    "两种情形都可通过审慎地应用规则得出.")
   ((Exercise* #:id "ex-72")
    "验证其余的链表函数:"
    (Rules
     (Ht $True (: (Rm "new") $af $unit) $v (LP $v $nil))
     (Ht (LP $v $xs) (appl (Rm "cons") $x $v) $u (LP $u (&:: $x $xs)))
     (Ht (LP $v (&:: $x $xs)) (app (Rm "head") $v) $w (&= $w $x))
     (Ht (LP $v (&:: $x $xs)) (app (Rm "tail") $v) $w (LP $w $xs))
     (Ht (LP $v $xs) (app (Rm "len") $v) $w (&sep (&= $w (Num (&abs $xs))) (LP $v $xs)))))
   ((Exercise* #:id "ex-73")
    (Rm "tail") "函数的规约可以加强. 你可能会想到的一种规约如下:"
    (MB (Ht (LP $v (&:: $x $xs)) (app (Rm "tail") $v) $w (&sep (LP $v (&:: $x $xs)) (LP $w $xs))) ".")
    "这个规约为真吗? 如果是, 那么证明这个规约. 如果不是, 那么解释为什么, 试着找出另一个有效的规约, 并证明它.")))
