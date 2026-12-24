#lang racket
(provide sgdt_p5)
(require SMathML "sgdt_defs.rkt")
;proof of a named result: (ProofOf (Ref "e-8.21") ...)
(define ((ProofOf . name) . x*)
  (keyword-apply
   Div '(#:attr*) '(((class "proof")))
   (apply B (append name (list "的证明.")))
   " " `(,@x* ,Q.E.D.)))
;presheaves  and ideals
(define (Psh A) (Mover A (Mo "&#x2C6;" #:attr* '((stretchy "true"))) #:attr* '((accent "true"))))
(define $Idl (It "Idl"))
(define (Idl A) (app $Idl A))
(define $Ord (It "Ord"))
(define (Ord a) (app $Ord a))
(define $a:bf (Bf "a"))
(define $simeq (Mo "&simeq;"))
(define-infix* (&simeq $simeq))
(define $pstar (^ $p (Mi "*")))
(define (Pstar X) (ap $pstar X))
(define $pre (It "pre"))
(define $nextpre (^ $next $pre))
(define (Nextpre a) (_^ $next a $pre))
(define $Vee (Mo "&Vee;" #:attr* '((largeop "true"))))
(define (Join . x*) (apply : $Vee x*))
(define $darr:pre (Mo "&darr;" #:attr* '((form "prefix") (lspace "0") (rspace "0.1em"))))
(define (Down k) (: $darr:pre k))
(define $int:s (Mo "&int;" #:attr* '((largeop "false"))))
(define (Elts I) (: $int:s I))
(define $Hom (Rm "Hom"))
(define (Hom C X Y) (appl (_ $Hom C) X Y))
(define (Comp a . x*) (apply appl (_ $comp a) x*))
(define (Pre C sub) (Mmultiscripts C (Mprescripts) sub (Mrow)))
(define $LC (Pre $CC $Later:id))
(define $pC (Pre $CC $pstar))
(define $Ec $E:script)
(define (Slice C I) (: C (Mo "/") I))
(define (Lim sub x) (: (Munder (Mo "lim") sub) x))
(define (Prod sub x) (: (Munder $prod sub) x))
(define $beta^^ (&Prime $beta))
(define (Pi_ . x*) (_ $pi (apply : (add-between x* $cm))))
(define (Phi_ x) (_ $phi x))
(define (X_ x) (_ $X x))
(define $Pbar (Bar $P))
(define $fhat (Hat $f))
(define (Res x n) (Restr x n))
(define (labeled-arr l) (^^ $--> l))
(define $pa (ap $p $a))
(define $pb (ap $p $b))
(define (pp x) (app $p x))
(define $lt-alpha (&< $beta $alpha))
(define (iso-word x) (Span x "-同构"))
(define sgdt_p5
  (list
   (H2. "一类守卫递归的模型" #:id "sec-8")
   (P "本章的目的是建立一大类守卫递归依赖类型的模型, 其中包括我们的主要例子topos " $Sc
      ". 这需要证明局部压缩函子的不动点的存在性. " $Sc "这一特殊情形, 连同"
      (Ref "sec-7") "的结果, 证明了" (Ref "e-4.5") ".")
   (P "我们所考虑的这类模型是带有良基的基的完备Heyting代数上的层. "
      "在本章中, 我们假定读者对完备Heyting代数以及其上的层的基础知识有一定了解 "
      (Cites "27") ".")
   ((Definition #:id "e-8.1")
    "一个偏序" $A "是" (Em "良基的") ", 如果不存在无穷下降序列"
    (&> $a_0 $a_1 $a_2 $..h) ".")
   (P "这里" (&> $a $a^) "照例表示" (&>= $a $a^) "且" (&!= $a $a^)
      ". 注意任意森林都是良基的.")
   ((Definition #:id "e-8.2")
    "令" $A "是一个偏序, 并令" (&sube $K $A) ". 那么称" $K "是" $A "的一个" (Em "基")
    ", 如果每个" (&in $a $A) "都是它下方的所有基元素的最小上界, 即"
    (&= $a (Join (setI (&in $k $K) (&<= $k $a)))) ".")
   ((Example #:id "e-8.3")
    "如果" $K "是一个良基偏序, 那么由" $K "的向下封闭子集构成的理想完备化" (Idl $K)
    "是一个完备Heyting代数, 并且集合" (setI (Down $k) (&in $k $K)) "是一个良基的基, 其中"
    (&= (Down $k) (setI (&in $k^ $K) (&<= $k^ $k))) ".")
   (P "在下文中, 我们保留" $a "和" $b "表示" $A "的元素, " $k "表示" $K "中的元素. " $A
      "中" $a "上的一个筛" $B "不过是" (setI (&in $b $A) (&<= $b $a))
      "的一个向下封闭子集, 如果" (&= (Join $B) $a) ", 就称它是覆盖的. 如果" $A
      "是一个完备Heyting代数, 那么这就定义了一个Grothendieck拓扑, 相应的层范畴" (Sh $A)
      "是由满足如下条件的预层" $X "构成的完全子范畴: 对于所有的" (&sube $B $A) ", "
      (_ (@ (&-> (app $X (Join $B)) (app $X $b))) (&in $b $B))
      "都是一个极限锥. 我们回忆下面这个众所周知的事实.")
   ((Proposition #:id "e-8.4")
    "如果" $A "是一个偏序, 那么" (&simeq (Sh (Idl $A)) (Psh $A)) ".")
   ((proof)
    "这个等价把" (Psh $A) "中的" $X "映到" (Lam $B (Lim (&in $b $B) (app $X $b)))
    " (我们把这个层记作" (Bar $X) "), 并把" (Sh (Idl $A)) "中的" $Y "映到"
    (Lam $a (app $Y (Down $a))) ".")
   (P (Ref "e-8.4") "和" (Ref "e-8.3") "合起来说明, 我们所考虑的这一般的一类模型包括所有形如"
      (Psh $A) "的topos, 其中" $A "是一个良基偏序, 特别地包括" $Sc "的所有切片.")
   ((Theorem #:id "e-8.5")
    "令" $A "是一个带有良基的基的完备Heyting代数. 那么" (Sh $A)
    "是守卫递归依赖类型的一个模型. 特别地, " $Sc ", 以及实际上任意形如" (Psh $A)
    "的topos (其中" $A "是一个良基偏序), 都是守卫递归依赖类型的模型.")
   (P "Di Gianantonio和Miculan " (Cites "10") " 实质上证明了: 如果" $A
      "是一个带有良基的基的拓扑空间的开集的集合, 那么" (Sh $A) "是守卫递归" (Em "项")
      "的一个模型; 这里我们把他们的结果扩展到守卫递归" (Em "类型")
      ", 此外还考虑了更一般的模型 (不一定来自拓扑空间).")
   ((Theorem #:id "e-8.6")
    "令" $A "是一个带有良基的基的完备Heyting代数, 并令" $CC "是一个" (Sh $A)
    "-充实范畴. 如果" $CC "是完备的 (确切地说, " $CC
    "的外化在通常的意义下是完备的), 那么它是压缩完备的.")
   (P "注意, 上面对" $CC "所假定的完备性概念是通常的概念 (而不是充实意义下的完备性概念).")
   (P "在本章余下的部分中, 我们证明" (Ref "e-8.6") "和" (Ref "e-8.5") ". 我们首先证明"
      (Sh $A) "模拟了守卫递归项.")
   (H3* "为递归项建模" #:id "sec-8.1")
   (P "遵循 " (Cites "10") ", 我们给出如下定义.")
   ((Definition #:id "e-8.7")
    "定义" (Em "前驱") "映射" (&: $p (&-> $A $A)) "为"
    (MB (&= (app $p $a) (Join (setI (&in $k $K) (&< $k $a)))) ".")
    "前驱映射在" $A "上的预层范畴上诱导出一个自函子; 按照标准记号, 我们把这个函子记作"
    (&: $pstar (&-> (Psh $A) (Psh $A))) ", 定义为"
    (&= (app $pstar $X) (&compose $X $p)) ". 我们定义"
    (&: $Later:id (&-> (Sh $A) (Sh $A))) "为" (&= (Later $X) (app $a:bf (Pstar $X)))
    ", 其中" $a:bf "是相伴层函子. 对于所有的层" $X ", 定义"
    (&: $nextpre (&-> $X (Pstar $X))) "为"
    (&= (app (Nextpre $a) (&in $x (app $X $a))) (Res $x (app $p $a)))
    ", 并定义" (&: (&= $next (app $a:bf $nextpre)) (&-> $X (Later $X))) ".")
   (P "注意"
      (MBN "8.1" (&= $next (&compose $eta $nextpre)))
      "其中" $eta "是伴随" (&dashv $a:bf $I) "的单位, 而" (&: $I (&-> (Sh $A) (Psh $A)))
      "是层到预层的包含. 这一点可以通过对等式两边应用" $a:bf "看出, 因为" $a:bf
      "固定层之间的映射, 并且" (app $a:bf $eta) "是恒等.")
   ((Remark #:id "e-8.8")
    "在" $Later:id "的定义中使用相伴层函子" $a:bf "是必要的, 因为" (Pstar $X)
    "未必是一个层. 例如, 考虑" $A "是一个二元集合" (setE $a $b)
    "的幂集的情形. 那么一个层就是满足" (&= (app $X $empty) $1) "和"
    (&= (app $X (setE $a $b)) (&c* (app $X (setE $a)) (app $X (setE $b))))
    "的预层" $X ". 映射" $p "为"
    (MB (Tab #:attr* '((columnspacing "4em")) "center center"
             (list (&= (app $p $empty) $empty) (&= (app $p (setE $a)) $empty))
             (list (&= (app $p (setE $b)) $empty) (&= (app $p (setE $a $b)) (setE $a $b)))))
    "因此" (&= (app (Pstar $X) (setE $a $b)) (app $X (setE $a $b))) ", 但"
    (&= (app (Pstar $X) (setE $a)) (app (Pstar $X) (setE $b)) $1) ", 特别地, " (Pstar $X)
    "一般不是一个层. 另一方面, " (&= (Later $X) $1) ".")
   ((Lemma #:id "e-8.9")
    "函子" $Later:id "保持有限极限.")
   (P "现在我们来证明上面" $Later:id "的定义推广了" (Ref "sec-4.2") "中" $Sc "的切片上"
      $Later:id "的定义, 见下面的" (Ref "e-8.11") ". 为此我们先需要一个引理:")
   ((Lemma #:id "e-8.10")
    "令" $A "是一个偏序. 复合"
    (MB (: (Psh (Idl $A)) (labeled-arr $a:bf) (Sh (Idl $A)) (labeled-arr $simeq) (Psh $A)))
    "把" $P "映到" (Lam $b (app $P (Down $b))) ". 换言之, "
    (&= (app (ap $a:bf $P) (Down $b)) (app $P (Down $b))) ".")
   ((proof)
    "由于" $a:bf "是包含的左伴随, 所求的复合是函子" (&\|-> $P $Pbar)
    "的左伴随, 而容易验证引理中的函子满足这一条件.")
   ((Proposition #:id "e-8.11")
    "令" $I "是" $Sc "的一个对象. 复合"
    (MB (: (&simeq (Psh (Elts $I)) (Sh (Idl (Elts $I))))
           (labeled-arr $Later:id)
           (&simeq (Sh (Idl (Elts $I))) (Psh (Elts $I)))))
    "(我们也把它称为" $Later:id ") 与" (Ref "sec-4.2") "中定义的" (LaterI $I) "一致.")
   ((proof)
    "我们计算"
    (MB (Eqs (list (appl (Later $P) $n $i) $= (app (Later $Pbar) (Down (tu0 $n $i))))
             (list "" $= (app (@ (ap $a:bf (Pstar $Pbar))) (Down (tu0 $n $i))))
             (list "" $= (app (@ (Pstar $Pbar)) (Down (tu0 $n $i))))
             (list "" $= (app $Pbar (app $p (Down (tu0 $n $i)))))))
    "现在, 容易看出, 如果" (&= $n $1) ", 那么" (&= (app $p (Down (tu0 $n $i))) $empty)
    ", 从而" (&= (appl (Later $P) $1 $i) (app $Pbar $empty) $1) ", 否则"
    (MB (Eqs (list (app $Pbar (app $p (Down (tu0 $n $i)))) $=
                   (app $Pbar (Down (tu0 (&- $n $1) (Res $i (&- $n $1))))))
             (list "" $= (appl $P (&- $n $1) (Res $i (&- $n $1))))))
    "由此即得结论.")
   (P "利用良基的基, 我们可以在" $A "上进行良基归纳推理, 如下面这个简单的引理所示.")
   ((Lemma #:id "e-8.12")
    "令" (app $phi $a) "是" $A "上的一个谓词. 如果"
    (MB (: $forall (&in $a $A) $dot
           (&-> (@ (Forall (list $k $K) (&-> (&< $k $a) (app $phi $k))))
                (app $phi $a))))
    "那么" (app $phi $a) "对于" $A "中所有的" $a "成立.")
   ((proof)
    "首先用良基归纳得出" (app $phi $k) "对于所有的" (&in $k $K)
    "成立, 然后再次利用该条件得出" (app $phi $a) "对于所有的" $a "成立.")
   (P "现在我们的目标是证明任意态射" (&: $f (&-> (Later $X) $X))
      "都有唯一的不动点. 由于相伴层函子是层到预层的包含的左伴随, 这样的态射与预层态射"
      (&: $fhat (&-> (Pstar $X) $X)) " (其中" (&= $fhat (&compose $f $eta))
      ") 一一对应, 我们先来构造后一种形式的态射的不动点.")
   ((Lemma #:id "e-8.13")
    "令" $X "是一个层, 并令" (&: $f (&-> (Pstar $X) $X)) "以及" (&in $a $A)
    ". 那么存在唯一的族" (_ (@ $x_b) (&<= $b $a)) "使得"
    (Ol (Li "对于所有的" (&<= $b $a) ", " (&= (Res $x_a $b) $x_b) ";")
        (Li "对于所有的" (&<= $b $a) ", " (&= (app $f_b (_ $x $pb)) $x_b) ".")))
   ((proof)
    "证明利用" (Ref "e-8.12") "对" $a "进行良基归纳. 于是假设引理对于所有的" (&< $k $a)
    "成立, 即对于任意" (&< $k $a) ", 都存在唯一满足要求的族"
    (_ (@ (_ $x (&cm $k $b))) (&<= $b $k)) ". 注意, 由唯一性, 如果" (&<= $b $k^ $k)
    ", 那么" (&= (_ $x (&cm $k $b)) (_ $x (&cm $k^ $b))) ", 因此对于任意" (&< $b $a)
    ", 我们可以把" $x_b "定义为族" (_ (@ (_ $x (&cm $k $k))) (&<= $k $b))
    "的唯一粘合. 这给了我们一个相容族" (_ (@ $x_b) (&< $b $a)) ", 即当" (&< $b^ $b)
    "时, " (&= (_ $x $b^) (Res $x_b $b^)) ". 为了看出这个族对于所有的" (&< $b $a)
    "也满足 (2), 注意只需证明对于所有的" (&<= $k $b) ", "
    (&= (Res (app $f_b (_ $x $pb)) $k) $x_k) ". 而"
    (MB (Eqs (list (Res (app $f_b (_ $x $pb)) $k) $= (app $f_k (_ $x (ap $p $k))))
             (list "" $= $x_k)))
    "因为族" (_ (@ (_ $x (&cm $k $b))) (&<= $b $k)) "满足 (2)."
    (P "只剩下用一个分量" $x_a "来扩展这个族. 根据层条件, 在" (app $X (app $p $a))
       "中存在唯一的" $y "使得" (&= (Res $y $b) $x_b) ". 定义" (&= $x_a (app $f_a $y))
       ". 我们必须验证扩展后的族" (_ (@ $x_b) (&<= $b $a)) "满足这些条件, 而剩下要证明的只有"
       (&= $b $a) "的情形.")
    (P "对于 (1), 我们必须证明对于所有的" (&< $b $a) ", " (&= (Res $x_a $b) $x_b) "."
       (MB (Eqs (list (Res $x_a $b) $= (Res (app $f_a $y) $b))
                (list "" $= (app $f_b (Res $y $pb)))
                (list "" $= (app $f_b (_ $x $pb)))
                (list "" $= $x_b))))
    (P "对于 (2), 我们按" (&= $a $pa) "与否分情况讨论 (使用经典推理). 如果" (&< $pa $a)
       ", 那么" (&= $y (_ $x $pa)) ", 证毕. 如果" (&= $a $pa)
       ", 那么根据层条件, 只需证明对于所有的" (&< $b $a) ", "
       (&= (Res (app $f_a $x_a) $b) $x_b) ". 而"
       (MB (Eqs (list (Res (app $f_a $x_a) $b) $= (app $f_b (Res (@ (app $f_a $y)) (pp $b))))
                (list "" $= (app $f_b (app (_ $f (pp $b)) (Res $y (ap $p (pp $b))))))
                (list "" $= (app $f_b (app (_ $f (pp $b)) (_ $x (ap $p (pp $b))))))
                (list "" $= (app $f_b (_ $x $pb)))
                (list "" $= $x_b))))
    "对于唯一性的证明, 我们必须证明上面定义的" $x_a "给出了" (_ (@ $x_b) (&< $b $a))
    "的满足这些条件的唯一扩展. 我们再次按" (&= $pa $a) "或" (&< $pa $a)
    "分情况讨论. 在第一种情况下, (1) 连同层条件给出唯一性, 而在第二种情况下给出唯一性的是 (2).")
   ((Theorem #:id "e-8.14")
    "如果" $A "是一个带有良基的基的完备Heyting代数, 那么" (Sh $A)
    "的每个切片都是守卫递归项的一个模型.")
   ((proof)
    "根据" (Ref "e-6.3") ", 只需证明" (Sh $A)
    "是守卫递归项的一个模型, 为此剩下要证明的是: 如果" (&: $f (&-> (Later $X) $X))
    ", 那么存在唯一的" (&: (app $fix $f) (&-> $1 $X)) "使得"
    (&= (&compose $f $next (app $fix $f)) (app $fix $f)) "."
    (P "首先考虑" (&: (&compose $f $eta) (&-> (Pstar $X) $X)) ". 由" (Ref "e-8.13")
       "给出的族" (_ (@ $x_b) (&<= $b (Join $A))) "定义了一个映射"
       (&: (app $fix $f) (&-> $1 $X)) ": 要得到" (Psh $A)
       "中的一个映射所需的自然性条件就是 (1), 而 (2) 陈述的是"
       (MBN "8.2" (&= (&compose $f $eta $nextpre (app $fix $f)) (app $fix $f)))
       "根据 (8.1), 它等价于" (&= (&compose $f $next (app $fix $f)) (app $fix $f))
       ". 事实上我们看到, 给出一个满足 (8.2) 的映射" (&: (app $fix $f) (&-> $1 $X))
       "与给出一个族" (_ (@ $x_b) (&<= $b (Join $A))) "是一回事, 因此" (Ref "e-8.13")
       "中的唯一性陈述表明" (&: (app $fix $f) (&-> $1 $X)) "是唯一这样的映射."))
   (H3* "层模型中的递归类型" #:id "sec-8.2")
   (P "在证明了" (Sh $A) "模拟守卫递归项之后, 我们现在证明它模拟守卫递归依赖类型. "
      "我们先证明" (Ref "e-8.6") ", 然后说明" (Ref "e-8.5") "如何由它推出. 因此在下文中, 令"
      $CC "是一个完备的" (Sh $A) "-充实范畴.")
   (P "在技术发展中, 使用预层和" $pstar "比使用层和" $Later:id
      "更简单, 因此我们首先用" $pstar "来重新表述局部压缩性的定义. 注意, 我们可以像定义"
      $LC "那样定义" $pC ", 只是用" $pstar "代替" $Later:id ". 这给了我们一个" (Psh $A)
      "-充实范畴, 而不是一个" (Sh $A) "-充实范畴. 任意" (Sh $A) "-充实范畴也是"
      (Psh $A) "-充实的, 因此特别地, " $CC "和" $LC "是" (Psh $A) "-充实的. 存在一个由"
      (Psh $A) "-充实函子构成的交换图")
   (CD 260 150
       `((C . ,(N 40 30 $CC #:w 20))
         (pC . ,(N 200 30 $pC #:w 30))
         (LC . ,(N 200 125 $LC #:w 30)))
       (E 'C 'pC $nextpre #:d 13)
       (E 'C 'LC $next #:side 1 #:d 13)
       (E 'pC 'LC $eta #:side -1 #:d 12))
   (P "下面的引理告诉我们, 可以转而使用" $pstar "和预层, 而不是" $Later:id "和层.")
   ((Lemma #:id "e-8.15")
    "一个充实函子" (&: $F (&-> $CC $CC)) "是局部压缩的, 当且仅当存在一个" (Psh $A)
    "-充实函子" (&: $H (&-> $pC $CC)) "使得" (&= (&compose $H $nextpre) $F) ".")
   ((proof)
    "如果" $F "是局部压缩的, 并且" $G "是它的一个见证, 我们可以通过把" $G "与" $eta
    "预复合来构造" $H ". 反之, 给定上述的" $H ", 我们可以通过对" $H "的每个hom作用应用"
    $a:bf "来构造" $G ".")
   (P "现在假设" (&: $F (&-> $CC $CC)) "是局部压缩的. 我们将通过一个足够大的归纳来为" $F
      "构造一个不动点. 为了确定归纳的高度, 我们首先通过对" $a "的良基归纳, 给" $A
      "的每个元素" $a "指派一个序数. 我们使用序数 (而不只是" $A
      "的元素), 是为了在构造" $F "的不动点时得到一个线性的图来取极限.")
   ((Definition #:id "e-8.16")
    "对于每个" (&in $a $A) ", 定义序数"
    (&= (Ord $a) (ap (Rm "sup") (setI (&+ (Ord $k) $1) (&conj (&< $k $a) (&in $k $K)))))
    ".")
   ((Lemma #:id "e-8.17")
    (Ref "e-8.16") "定义了一个保序映射" (&: (Ord $-) (&-> $A (Ord (Join $A))))
    ". 如果" (&< $k $a) "且" (&in $k $K) ", 那么" (&< (Ord $k) (Ord $a)) ".")
   (P "我们将使用" (&: $p (&-> (Ord (Join $A)) (Ord (Join $A)))) ", 它定义为"
      (&= (app $p $alpha) (Join (setI $beta (&< $beta $alpha)))) ".")
   (P "在下文中, 我们在记号上区分序数和" $A "的元素: 前者用希腊字母, 后者用拉丁字母.")
   (P "接下来我们推广" (Ref "e-2.15") "中" $n "-同构的概念. 回忆一下, " $CC "中的一个态射"
      (&: $f (&-> $X $Y)) "与" (Sh $A) "中的一个态射" (&-> $1 (Hom $CC $X $Y))
      "是一回事, 而后者又与一个族" (_ (@ $f_a) (&in $a $A)) "是一回事, 其中"
      (&in $f_a (_ (Hom $CC $X $Y) $a)) ", 并且对于所有的" $a "和" (&<= $b $a) "有"
      (&= (Res $f_a $b) $f_b) ". 我们称" $f_a "是一个同构, 如果存在"
      (&in $g_a (_ (Hom $CC $X $Y) $a)) "使得" (&= (Comp $a $f_a $g_a) (_ $id $a)) "且"
      (&= (Comp $a $g_a $f_a) (_ $id $a)) ". 在下文中, 我们将把" (Comp $a $g_a $f_a)
      "简写为" (&compose $f_a $g_a) ".")
   ((Definition #:id "e-8.18")
    "令" (&: $f (&-> $X $Y)) "是" $CC "中的一个态射, 令" (&in $a $A) ", 并令" $alpha
    "是一个序数. 我们称" $f "是一个" (Em $a "-同构") ", 如果对于所有的" (&<= $b $a)
    ", 分量" $f_b "都是同构. 我们称" $f "是一个" (Em $alpha "-同构")
    ", 如果对于所有满足" (&<= (Ord $b) $alpha) "的" $b ", 它都是一个" $b "-同构.")
   ((Lemma #:id "e-8.19")
    "令" (&: $F (&-> $CC $CC)) "是局部压缩的, 并假设对于所有的" (&< $b $a) ", "
    (&: $f (&-> $X $Y)) "都是一个" $b "-同构. 那么" (ap $F $f) "是一个" $a
    "-同构. 作为推论, 如果对于所有的" $lt-alpha ", " $f "都是一个" $beta "-同构, "
    "或者等价地, 如果" $f "是一个" (app $p $alpha) "-同构, 那么" (ap $F $f) "是一个"
    $alpha "-同构.")
   ((proof)
    "用" (Ref "e-8.15") "中的等价条件来表述局部压缩性的假设, 我们得到映射"
    (&: (_ $H (&cm $X $Y)) (&-> (Pstar (Hom $CC $X $Y)) (Hom $CC (ap $F $X) (ap $F $Y))))
    ", 使得"
    (MB (&= (_ (@ (ap $F $f)) $b) (app $H_b (_ $f (pp $b)))))
    $H "上的函子性条件是" (Psh $A) "中的交换图. 它们相当于要求对于" $A
    "中的每个" $b "都成立下面的等式"
    (MBN "8.3" (&= (app $H_b (&compose (_ $f (pp $b)) (_ $g (pp $b))))
                   (&compose (app $H_b (_ $f (pp $b))) (app $H_b (_ $g (pp $b))))))
    (MBN "8.4" (&= (app $H_b (_ $id (pp $b))) (_ $id $b)))
    "现在, 假设对于所有的" (&< $b $a) ", " (&: $f (&-> $X $Y)) "都是一个" $b
    "-同构. 定义" (_^ $f (pp $a) $-1) "为" (_ (@ (_^ $f $b $-1)) (&< $b $a))
    "的唯一粘合. 那么" (_^ $f (pp $a) $-1) "是" (_ $f (pp $a)) "的逆: 要证明"
    (&= (&compose (_^ $f (pp $a) $-1) (_ $f (pp $a))) (_ $id (pp $a)))
    ", 只需证明对于所有的" (&< $b $a) ", "
    (&= (Res (@ (&compose (_^ $f (pp $a) $-1) (_ $f (pp $a)))) $b) (_ $id $b))
    ", 而由于复合与限制交换, 这是显然的."
    (P "因此对于所有的" (&<= $b (pp $a)) ", " $f_b "都有逆" (_^ $f $b $-1)
       ", 特别地, 对于所有的" (&<= $b $a) ", " (_ $f (pp $b))
       "都有逆. 于是等式 (8.3) 和 (8.4) 说明, 对于所有的" (&<= $b $a) ", "
       (app $H_b (_^ $f (pp $b) $-1)) "是" (_ (app $F $f) $b) "的逆.")
    (P "对于最后一个陈述, 假设对于所有的" $lt-alpha ", " $f "都是一个" $beta
       "-同构, 并假设" (&<= (Ord $a) $alpha) ". 我们必须证明" (ap $F $f) "是一个" $a
       "-同构. 根据我们刚刚证明的, 只需证明对于所有的" (&< $b $a) ", " $f "都是一个" $b
       "-同构, 而为此, 根据层性质, 只需证明对于所有的" (&< $k $a) ", " (&in $k $K) ", "
       $f "都是一个" $k "-同构. 而这是成立的, 因为" (&<= (&< (Ord $k) (Ord $a)) $alpha)
       "."))
   ((Remark #:id "e-8.20")
    "与本文会议版本 " (Cites "4")
    " 中所用的定义相比, 局部压缩函子的定义被加强了, 引入这一加强是为了使" (Ref "e-8.19")
    "在这里所用的较弱的" $a "-同构概念下也成立. 如果没有" $H
    "的函子性要求, 等式 (8.3) 只对" $next "的像中的族" (_ (@ $f_b) (&<= $b (pp $a))) ", "
    (_ (@ $g_b) (&<= $b (pp $a))) "成立, 即那些能扩展为族" (_ (@ $f_b) (&<= $b $a)) ", "
    (_ (@ $g_b) (&<= $b $a)) "的族.")
   (P "我们通过良基归纳, 对每个" (&<= $alpha (Ord (Join $A))) "构造一个" $CC "对象"
      (X_ $alpha) "以及映射"
      (MB (split8 (&: (Phi_ $alpha) (&-> (app $F (X_ $alpha)) (X_ $alpha)))
                  (Mtext "以及")
                  (&: (Pi_ $alpha $beta) (&-> (X_ $alpha) (X_ $beta)))
                  (Txt "对于" (&< $beta $alpha))))
      "其构造为"
      (MB (&= (X_ $alpha) (Lim $lt-alpha (app $F (X_ $beta)))))
      "以及"
      (MB (Tab #:attr* '((columnspacing "0.3em")) "right center left"
               (list (Pi_ $alpha $beta) $:
                     (: (Lim (&< $beta^ $alpha) (app $F (_ $X $beta^)))
                        (labeled-arr (_ $pi $beta))
                        (app $F (X_ $beta))
                        (labeled-arr (Phi_ $beta))
                        (X_ $beta)))
               (list (Phi_ $alpha) $:
                     (: (app $F (Lim $lt-alpha (app $F (X_ $beta))))
                        (labeled-arr (app $F (: (_ $lim $lt-alpha) (Phi_ $beta))))
                        (app $F (Lim $lt-alpha (@ (X_ $beta))))
                        $-->
                        (Lim $lt-alpha (app $F (X_ $beta)))))))
      "确切地说, 每个" $alpha "都是一个有序集, 因而可以看作一个范畴. 我们把" (X_ $alpha)
      "定义为一个以" $alpha "为索引的图的极限, 这个图把不等式" (&< (&<= $beta^ $beta) $alpha)
      "映到" (&: (app $F (Pi_ $beta $beta^)) (&-> (app $F (X_ $beta)) (app $F (_ $X $beta^))))
      ".")
   ((Theorem #:id "e-8.21")
    "每个" (Pi_ $alpha $beta) "都是一个" $beta "-同构, 每个" (Phi_ $alpha) "都是一个"
    $alpha "-同构. 特别地, "
    (&: (Phi_ (Ord (Join $A))) (&-> (app $F (X_ (Ord (Join $A)))) (X_ (Ord (Join $A)))))
    "是一个同构.")
   (P "在给出证明之前, 我们记下下面这个简单的引理.")
   ((Lemma #:id "e-8.22")
    "令" (&> $alpha $beta) ", 并令" (_ (@ (_ $Y $beta^)) (&< $beta^ $alpha))
    "是一个以" $alpha "(看作一个范畴) 为索引的图. 由图的包含给出的态射"
    (&-> (Lim (&< $beta^ $alpha) (_ $Y $beta^)) (Lim (&< (&<= $beta $beta^) $alpha) (_ $Y $beta^)))
    "是一个同构.")
   ((Lemma #:id "e-8.23")
    (&<= $alpha (Join (setI $gamma (&< (ap $p $gamma) $alpha)))))
   ((proof)
    "回忆一下, 对于序数, " (&< $beta $gamma) "等价于" (&in $beta $gamma) ", 因此"
    (&= (app $p $gamma) (: (__ (Mo "&bigcup;") (&in $beta $gamma)) $beta))
    ". 对于这个引理, 我们必须证明: 如果" (&in $x $alpha) ", 那么也有"
    (&in $x (: (__ (Mo "&bigcup;") (&in (ap $p $gamma) $alpha)) $gamma))
    ", 即存在一个" $gamma "使得" (&in $x $gamma) "并且"
    (&in (@ (: (__ (Mo "&bigcup;") (&in $beta $gamma)) $beta)) $alpha) ". 取"
    (&= $gamma (setI $beta (&<= $beta $x))) ".")
   ((ProofOf (Ref "e-8.21"))
    "定理通过对" $alpha "归纳来证明, 但归纳假设必须用下面两个陈述来加强."
    (Ol (Li "对于所有的" $lt-alpha ", 投影"
            (MB (&: (_ $pi $beta) (&-> (Lim (&< $beta^ $alpha) (_ $X $beta^)) (X_ $beta))))
            "是一个" $beta "-同构.")
        (Li "对于所有的" $lt-alpha "以及所有满足" (&<= (ap $p $gamma) $beta) "的" $gamma ", 投影"
            (MB (&: (_ $pi $beta) (&-> (Lim (&< $beta^ $alpha) (app $F (_ $X $beta^)))
                                       (app $F (X_ $beta)))))
            "是一个" $gamma "-同构. 特别地, 每个" (_ $pi $beta) "都是一个" $beta "-同构."))
    (P "现在我们给出归纳证明的归纳步骤, 依次证明归纳假设的每一部分.")
    (P "对于 (1), 首先注意根据" (Ref "e-8.22") ", 我们可以把极限"
       (Lim (&< $beta^ $alpha) (_ $X $beta^)) "替换为"
       (Lim (&< (&<= $beta $beta^) $alpha) (_ $X $beta^)) ". 根据归纳假设, 对于"
       (&< (&<= $beta $beta^^) $beta^ $alpha) ", 所有形如"
       (&: (Pi_ $beta^ $beta^^) (&-> (_ $X $beta^) (_ $X $beta^^))) "的态射都是" $beta
       "-同构. 因此极限" (Lim (&< (&<= $beta $beta^) $alpha) (_ $X $beta^)) "是一个由" $beta
       "-同构构成的图的极限. 由于极限是逐点计算的, 投影都是" $beta "-同构.")
    (P "对于 (2), 我们类似地推理, 并根据" (Ref "e-8.19") "得出每个"
       (app $F (Pi_ $beta^ $beta^^)) "都是一个" $gamma "-同构. 因此在这种情况下, 极限"
       (Lim (&< (&<= $beta $beta^) $alpha) (app $F (_ $X $beta^))) "是一个由" $gamma
       "-同构构成的图的极限, 并且每个投影" (_ $pi $beta) "都是一个" $gamma "-同构.")
    (P "现在考虑" (&= (Pi_ $alpha $beta) (&compose (Phi_ $beta) (_ $pi $beta)))
       "的情形. 根据上面的 (2) 和归纳假设, 它是一个" $beta "-同构.")
    (P "现在我们来证明" (Phi_ $alpha) "是一个" $alpha "-同构. 考虑下面的交换图")
    (CD 380 150
        `((tl . ,(N 70 30 (Lim (&< $beta^ $alpha) (app $F (_ $X $beta^))) #:w 90 #:h 36))
          (tr . ,(N 310 30 (Lim (&< $beta^ $alpha) (@ (_ $X $beta^))) #:w 80 #:h 36))
          (bl . ,(N 70 125 (app $F (X_ $beta)) #:w 50))
          (br . ,(N 310 125 (X_ $beta) #:w 24)))
        (E 'tl 'tr (: (_ $lim (&< $beta^ $alpha)) (_ $phi $beta^)) #:d 14 #:lw 110)
        (E 'tl 'bl (_ $pi $beta) #:side 1 #:d 14)
        (E 'tr 'br (_ $pi $beta) #:side 1 #:d 14)
        (E 'bl 'br (Phi_ $beta) #:side 1 #:d 13))
    (P "由于 (1) 和 (2) 说明两个投影" (_ $pi $beta) "都是" $beta "-同构, 并且根据归纳假设"
       (Phi_ $beta) "是一个" $beta "-同构, 所以" (: (_ $lim (&< $beta^ $alpha)) (_ $phi $beta^))
       "也必定是一个" $beta "-同构. 由于这对于所有的" $lt-alpha "都成立, 根据"
       (Ref "e-8.19") ", " (app $F (: (_ $lim $lt-alpha) (Phi_ $beta))) "也必定是一个"
       $alpha "-同构.")
    (P "现在, 考虑图")
    (CD 340 150
        `((tl . ,(N 70 30 (app $F (Lim (&< $beta^ $alpha) (_ $X $beta^))) #:w 90 #:h 36))
          (tr . ,(N 260 30 (Lim (&< $beta^ $alpha) (app $F (_ $X $beta^))) #:w 90 #:h 36))
          (br . ,(N 260 125 (app $F (X_ $beta)) #:w 50)))
        (E 'tl 'tr #f)
        (E 'tl 'br (app $F (_ $pi $beta)) #:side 1 #:d 16 #:dashed? #t)
        (E 'tr 'br (_ $pi $beta) #:side -1 #:d 14))
    "只剩下证明竖直的映射是一个" $alpha "-同构. 根据归纳假设 (2), 对于任意满足"
    (&<= (ap $p $gamma) $beta) "的" $gamma ", 映射" (app $F (_ $pi $beta)) "和" (_ $pi $beta)
    "都是" $gamma "-同构. 由于这对于所有的" $beta "都成立, 竖直的映射是一个"
    (Join (setI $gamma (&< (ap $p $gamma) $alpha))) "-同构, 我们根据" (Ref "e-8.23")
    "得出结论.")
   ((ProofOf (Ref "e-8.6"))
    "我们必须证明任意局部压缩自函子" (&: $F (&-> $CC $CC)) "都有一个不动点, 而"
    (Ref "e-8.21") "给出了这样一个不动点.")
   (P "对于" (Ref "e-8.5") ", 剩下要证明的是" (Sh $A)
      "的任意切片都是守卫递归类型的一个模型. 我们利用" (Sh $A) "的切片都是" (Sh $A)
      "-充实的这一事实, 把它归结到" (Ref "e-8.6") ". 实际上, 这对于任意局部笛卡尔闭范畴"
      $Ec "都成立, 因为可以取对象" (Prod (&: $i $I) (Exp (_ $X $i) (_ $Y $i)))
      "作为从" (_ $p $X) "到" (_ $p $Y) "的hom对象 (使用与" (Ref "e-6.7")
      "中相同的内部语言记号). 由于每个切片" (Slice $Ec $I)
      "也是自充实的, 这给了我们两种可能的局部压缩性概念. 下一个引理陈述了二者之间的一种关系.")
   ((Lemma #:id "e-8.24")
    "令" $Ec "是守卫递归项的一个局部笛卡尔闭模型, 并令"
    (&: $F (&-> (Slice $Ec $I) (Slice $Ec $I))) "是一个函子. 如果" $F "在"
    (Slice $Ec $I) "-充实的意义下是局部压缩的, 那么它在" $Ec
    "-充实的意义下也是局部压缩的.")
   ((proof)
    "由假设得到" $F "的一个" (Slice $Ec $I) "-充实, 它是如下的复合"
    (MB (: (Exp (_ $p $X) (_ $p $Y))
           (labeled-arr $next)
           (LaterOn $I (@ (Exp (_ $p $X) (_ $p $Y))))
           (labeled-arr (_ $G (&cm (_ $p $X) (_ $p $Y))))
           (Exp (_ $p (ap $F $X)) (_ $p (ap $F $Y)))))
    "于是" (Ref "e-6.7") "告诉我们, 每个" (Prod (&: $i $I) (_ $F (&cm (_ $X $i) (_ $Y $i))))
    "在" $Ec "-充实的意义下都是压缩的. 为了证明" $F "在" $Ec
    "-充实的意义下是局部压缩的, 必须验证导出的压缩性见证与复合和恒等交换, 而这由"
    (Ref "e-6.7") "中所用的态射"
    (&-> (Later (Prod (&: $i $I) (_ $X $i))) (Prod (&: $i $I) (Later (_ $X $i))))
    "的自然性得出.")
   ((ProofOf (Ref "e-8.5"))
    "我们已经证明了 (" (Ref "e-8.14") ") " (Sh $A)
    "的每个切片都是守卫递归项的一个模型. 剩下要证明的是: 任意在" (Slice (Sh $A) $I)
    "-充实意义下局部压缩的函子" (&: $F (&-> (Slice (Sh $A) $I) (Slice (Sh $A) $I)))
    "都有一个不动点. 由于" (Sh $A) "是完备的 " (CiteX "27" ", Prop. III.4.4")
    ", 它的切片" (Slice (Sh $A) $I) "也是完备的, 因此所要求的结论由" (Ref "e-8.6") "和"
    (Ref "e-8.24") "得出.")
   ))
