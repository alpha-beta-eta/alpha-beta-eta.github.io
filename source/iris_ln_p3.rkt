#lang racket
(provide iris_ln_p3)
(require SMathML "iris_ln_defs.rkt")
;local notation
(define $par:k (Kw "par"))
(define $spawn:k (Kw "spawn"))
(define $join:k (Kw "join"))
(define $Some (Mi "Some" #:attr* '((mathvariant "normal"))))
(define $None (Mi "None" #:attr* '((mathvariant "normal"))))
(define (Some x) (Ap $Some x))
(define $blank (Mi "_"))
(define $parallel (Mo "&parallel;"))
(define-infix*
  (&par $parallel))
(define $InvName (Sf "InvName"))
(define $GhostName (Sf "GhostName"))
(define $uplus (Mo "&#x228E;"))
(define $setminus (Mo "&setminus;"))
(define-infix*
  (&uplus $uplus)
  (&setminus $setminus))
(define (Tok s) (Mi s #:attr* '((mathvariant "normal"))))
(define $S:tok (Tok "S"))
(define $F:tok (Tok "F"))
(define $T:tok (Tok "T"))
(define $Sg (Own $S:tok $gamma))
(define $Fg (Own $F:tok $gamma))
(define $ext (Mo "&prcue;"))
(define $iff (Mo "&Longleftrightarrow;"))
(define $varepsilon (Mi "&varepsilon;"))
(define-infix*
  (&ext $ext)
  (&iff $iff))
(define (HtE P e v Q) (HtM $E:script P e v Q))
;ℓ ← !ℓ + 1
(define $incr (Store $ell (&+ (Deref $ell) $1)))
(define (Par e1 e2) (&par e1 e2))
;invariant diagram
(define (fo x y w h . x*)
  `(foreignObject ((x ,(number->string (exact->inexact (- x (/ w 2))))) (y ,(number->string (exact->inexact (- y (/ h 2)))))
                   (width ,(number->string w)) (height ,(number->string h)))
                  (div ((style "display: flex; align-items: center; justify-content: center; height: 100%; white-space: nowrap"))
                       . ,x*)))
(define (brace x1 x2 y d color #:dash? [dash? #f])
  (define m (exact->inexact (/ (+ x1 x2) 2)))
  (define r 10)
  `(path ((d ,(format "M ~a ~a Q ~a ~a ~a ~a L ~a ~a Q ~a ~a ~a ~a Q ~a ~a ~a ~a L ~a ~a Q ~a ~a ~a ~a"
                      x1 y x1 (+ y d) (+ x1 r) (+ y d) (- m r) (+ y d) m (+ y d) m (+ y d d)
                      m (+ y d) (+ m r) (+ y d) (- x2 r) (+ y d) x2 (+ y d) x2 y))
          (fill "none") (stroke ,color)
          ,@(if dash? '((stroke-dasharray "2 3")) '()))))
(define (inv-diagram opened?)
  (define olive "#c8c27a")
  (define red "#ff5555")
  (define blue "#a0a0ff")
  (define cw 56)
  (define x0 10)
  (define y0 160)
  (define colors
    (list olive red "white" red blue blue "white"
          (if opened? red olive) (if opened? red olive) "white"))
  (define (cx i) (+ x0 (* i cw)))
  `(svg ((width "600") (height "350") (viewBox "0 0 600 350"))
        ,@(for/list ((c colors) (i (in-naturals)))
            `(rect ((x ,(number->string (cx i))) (y ,(number->string y0))
                    (width ,(number->string cw)) (height "14")
                    (fill ,c) (stroke "black"))))
        ,@(for/list ((i '(2 6 9)))
            (fo (+ (cx i) (/ cw 2)) (+ y0 6) cw 14 $..c))
        (rect ((x "8") (y "8") (width "60") (height "22") (fill ,olive)))
        ,(fo 38 19 60 22 $I_1)
        (line ((x1 "38") (y1 "30") (x2 "38") (y2 "144") (stroke ,olive)))
        ,(brace (cx 0) (cx 1) y0 -8 olive)
        ,(if opened?
             `(rect ((x "428") (y "8") (width "60") (height "22") (fill "none")
                     (stroke ,olive) (stroke-dasharray "2 3")))
             `(rect ((x "428") (y "8") (width "60") (height "22") (fill ,olive))))
        ,(fo 458 19 60 22 $I_2)
        (line ((x1 "458") (y1 "30") (x2 "458") (y2 "144") (stroke ,olive)
               ,@(if opened? '((stroke-dasharray "2 3")) '())))
        ,(brace (cx 7) (cx 9) y0 -8 olive #:dash? opened?)
        ,(brace (cx 1) (cx 2) (+ y0 14) 8 red)
        ,(brace (cx 3) (cx 4) (+ y0 14) 8 red)
        ,(brace (cx 4) (cx 6) (+ y0 14) 8 blue)
        (path ((d ,(format "M ~a ~a C ~a 280, ~a 300, 140 320" (+ (cx 1) (/ cw 2)) 190 (+ (cx 1) (/ cw 2)) 140))
               (fill "none") (stroke ,red)))
        (path ((d ,(format "M ~a ~a C ~a 280, 180 300, 160 320" (+ (cx 3) (/ cw 2)) 190 (+ (cx 3) (/ cw 2))))
               (fill "none") (stroke ,red)))
        (line ((x1 ,(number->string (cx 5))) (y1 "190") (x2 ,(number->string (cx 5))) (y2 "320")
               (stroke ,blue)))
        ,@(if opened?
              (list (brace (cx 7) (cx 9) (+ y0 14) 8 red)
                    `(path ((d ,(format "M ~a 190 C ~a 260, 300 300, 190 331" (cx 8) (cx 8)))
                            (fill "none") (stroke ,red))))
              '())
        (rect ((x "130") (y "320") (width "60") (height "22") (fill ,red)))
        ,(fo 160 331 60 22 $P_1)
        (rect ((x ,(number->string (- (cx 5) 30))) (y "320") (width "60") (height "22") (fill ,blue)))
        ,(fo (cx 5) 331 60 22 $P_2)))
(define (sf-diagram)
  `(svg ((width "260") (height "70") (viewBox "0 0 260 70"))
        (defs () (marker ((id "arr-sf") (markerWidth "10") (markerHeight "10") (refX "9") (refY "5")
                          (orient "auto"))
                         (path ((d "M 0 0 L 10 5 L 0 10") (fill "none") (stroke "black")))))
        (circle ((cx "35") (cy "35") (r "22") (fill "none") (stroke "black")))
        ,(fo 35 35 30 30 $S:tok)
        (circle ((cx "225") (cy "35") (r "22") (fill "none") (stroke "black")))
        ,(fo 225 35 30 30 $F:tok)
        (line ((x1 "57") (y1 "35") (x2 "202") (y2 "35") (stroke "black") (marker-end "url(#arr-sf)")))))
;section 8.4
(define (Upd0 P) (: $fupd P))
(define $vs $upd)
(define-infix*
  (&vs $vs))
(define (OwnT a γ) (Own (&: a $M:script_i) γ))
(define (Corei a) (_ (&abs a) $i))
(define (Frac a b) (~ a b))
(define $half (Frac $1 $2))
(define $gammabar (OverBar $gamma))
(define (G1 x) (Own x $gamma_1))
(define (G2 x) (Own x $gamma_2))
(define $I3 (appl $I $gamma_1 $gamma_2 $n))
(define $Ib (appl $I $gamma $gammabar $n))
(define (Gray x) `(mstyle ((mathcolor "gray")) ,x))
(define (Red x) `(mstyle ((mathcolor "red")) ,x))
(define (Sum A) (: (_ $sum (&in $i A)) $a_i))
(define $bigsep (Mo "&#x2731;"))
(define (BigSep sub x) (: (_ $bigsep sub) x))
(define $1..k (setE $1 $..h $k))
(define $1..q (setE $1 $..h $q))
(define $A^^ (&Prime $A))
(define $? (Mi "?"))
(define $Ex (It "Ex"))
(define $QQ_01 (_ $QQ (Mn "01")))
(define (Mopt M) (_ M $?))
;e_1 || (e_2 || ... (e_{k-1} || e_k) ...)
(define $nested
  (: $lp0 $e_1 $parallel $lp0 $e_2 $parallel $..c $lp0 (_ $e (&- $k $1)) $parallel $e_k
     $rp0 $..c $rp0 $rp0))
(define $nestedq
  (: $lp0 (_ $e $q) $parallel $lp0 (_ $e (&- $q $1)) $parallel $..c $lp0 $e_2 $parallel $e_1
     $rp0 $..c $rp0 $rp0))
(define $sep (Mo "," #:attr* '((rspace "0.5em"))))
(define $post26
  (: $exists (&sube $A $1..k) $sep (&!= $A $empty) $conj (&= $v (&+ $n (Sum $A)))))
(define iris_ln_p3
  (list
   (H2. "并发: 不变式与幽灵状态" #:id "sec-8")
   (P "在本章中, 我们终于要扩展逻辑, 使其支持对并发程序的推理. "
      "实现这一点的两个关键要素是" (Em "不变式") "和" (Em "幽灵状态")
      ". 不变式用来让不同的线程访问相同的资源, 但是以一种受控的方式; "
      "幽灵状态则用来记录验证程序所需的额外信息, 例如不同程序变量之间的关系. "
      "尽管幽灵状态在顺序的场景中就已经有用了, "
      "但与不变式结合起来时, 它会变得强大得多, 表达力也强得多.")
   (P "首先我们引入并行复合构造" $par:k
      ", 借助它来引出并介绍不变式和幽灵状态. 之后我们会为" $fork:k
      "原语给出一条规则, 并由它导出" $par:k
      "构造的规则. 不过这一推导需要更高级的概念, 所以我们把它推迟到下一章. "
      "本章用" $par:k "而不用" $fork:k
      "的主要原因是, 它是一个更高层的构造, 在小的引导性例子中更容易使用.")
   (H3* (: $par:k) "构造" #:id "sec-8.1")
   (P "利用" $fork:k "原语, 我们可以实现一个" (Q "par")
      "构造: 它接受两个表达式" $e_1 "和" $e_2
      ", 并行地运行它们, 等待两者都结束, 然后返回由" $e_1 "和" $e_2
      "求值所得的值构成的序对. 首先给出辅助方法spawn和join. "
      "我们使用句法糖: 用" $None "表示" (Ap $inj_1 $unit) ", 用"
      (Some $x) "表示" (Ap $inj_2 $x) ".")
   (P "方法" $spawn:k "接受一个函数并在另一个线程中运行它, "
      "但它也会分配一个引用单元. 这个单元将保存运行所给函数的结果. 方法"
      $join:k "一直等待, 直到所给位置上的值对某个值" $x "而言是" (Some $x)
      ", 即直到标志被设置."
      (MB (Tab "right left"
               (list (&:= $spawn:k "")
                     (: (Lam $f (Let $c (Alloc $None)
                                     (Seq (ap $fork:k (par0 (Store $c (app $Some (Ap $f $unit)))))
                                          $c)))))
               (list (&:= $join:k "")
                     (Prog (split2 $rec:k (&:= (Ap $f $c) (split2 $match:k (Deref $c) $with:k)))
                           (Ind 4 (Tab "left left left"
                                       (list "" (Some $x) (: $=> $x))
                                       (list $\| $None (: $=> (app $f $c)))))
                           (Ind 4 $end:k))))))
   (P "利用这些项, 我们可以如下实现" $par:k "."
      (MB (Tab "right left"
               (list (&:= $par:k "")
                     (Prog (: $lambda $f_1 $f_2 $. (split2 $let:k (&:= $h (Ap $spawn:k $f_1)) $in:k))
                           (Ind 2 (split2 $let:k (&:= $v_2 (Ap $f_2 $unit)) $in:k))
                           (Ind 2 (split2 $let:k (&:= $v_1 (app $join:k $h)) $in:k))
                           (Ind 2 (tu0 $v_1 $v_2))))))
      "最后, 我们为par构造定义新的中缀记号. 它把所给的表达式包装成thunk:"
      (MB (&:= (Par $e_1 $e_2)
               (: (app $par:k (Lam $blank $e_1)) (par0 (Lam $blank $e_2))))))
   (P "用文字来说, 这些函数做的是下面的事情. 我们派生一个新线程, 在其中运行函数"
      $f_1 ". 在当前线程中, 我们执行" $f_2 ", 然后等待" $f_1
      "结束 (即对" $join:k "的调用). 于是记号" (Par $e_1 $e_2)
      "就是对par的一层包装. 我们之所以需要把表达式做成thunk, "
      "是因为我们的语言是传值调用的. 如果我们把表达式" $e_1 "和" $e_2
      "直接传给par, 那么它们会在传给spawn" (Em "之前")
      "就在当前线程中被求值, 这就违背了par的本意.")
   (P $parallel "构造满足下面的规约, 我们将在" (Ref "sec-8.8")
      "中由原语" (Fork (Mrow)) "的规约导出它."
      (MB (Rule "Ht-par"
                (&vdash $S (Ht $P_1 $e_1 $v $Q_1))
                (&vdash $S (Ht $P_2 $e_2 $v $Q_2))
                (&vdash $S (Ht (&* $P_1 $P_2) (Par $e_1 $e_2) $v
                               (: $exists $v_1 $v_2 $. (&* (&= $v (tu0 $v_1 $v_2))
                                                           (Subst $Q_1 $v_1 $v)
                                                           (Subst $Q_2 $v_2 $v)))))))
      "这条规则说的是: 如果" $e_1 "和" $e_2 "的足迹" (Em "不相交")
      ", 我们就可以并行地运行它们, 而且在这种情况下可以分别验证这两个部分. "
      "因此这条规则有时也被称为" (Em "不相交并发规则") ".")
   (P "利用迄今为止引入的概念, 我们可以验证简单的并发程序的例子, "
      "也就是线程之间不进行通信的那些程序. 我们赶紧指出, "
      "这样的程序中有许多重要的例子. 例如列表排序算法, 像快速排序和归并排序, "
      "其中的递归调用作用在不相交的元素列表上.")
   ((Exercise #:id "e-8.1")
    "证明下面的规约."
    (MB (Ht (&* (&\|-> $ell_1 $n) (&\|-> $ell_2 $m))
            (Seq (@ (Par $e_1 $e_2)) (&+ (Deref $ell_1) (Deref $ell_2)))
            $v (&= $v (&+ $n $m $2))))
    "其中对于" (&in $i (setE $1 $2)) ", " $e_i "是程序"
    (Store (_ $ell $i) (&+ (Deref (_ $ell $i)) $1)) ".")
   (P "然而, " (RN "Ht-par") "规则不足以验证任何修改共享位置的并发程序. "
      "例如, 我们不能用它来证明"
      (MBL "(13)" (Ht (&\|-> $ell $n) (Seq (@ (Par $e $e)) (Deref $ell)) $v (&>= $v $n)))
      "其中" $e "是程序" $incr ". 这里的问题在于, 我们无法拆分谓词"
      (&\|-> $ell $n) "以分给两个子计算.")
   (P "注意, 我们不能指望证明"
      (MB (Ht (&\|-> $ell $n) (Seq (@ (Par $e $e)) (Deref $ell)) $v (&= $v (&+ $n $2))))
      "因为命令" $incr "不是原子的: 两个线程可能都先读取存储在" $ell
      "中的值, 即" $n ", 然后都写回值" (&+ $n $1) ".")
   (P "我们最多只能指望证明"
      (MBL "(14)" (Ht (&\|-> $ell $n) (Seq (@ (Par $e $e)) (Deref $ell)) $v
                      (&disj (&= $v (&+ $n $1)) (&= $v (&+ $n $2)))))
      "然而这个规约比 (13) 难证明得多. 为了避免一下子引入太多概念, "
      "我们先集中描述证明 (13) 所需的概念. 在引入了必要的概念之后, 我们会在"
      (Ref "e-8.31") "中回过头来证明规约 (14).")
   (P "我们需要的是在两个并行运行的线程之间" (Em "共享") "谓词"
      (&\|-> $ell $n) "的能力. " (Em "不变式")
      "使这种共享成为可能: 它们是持续的资源, 因而可以复制, "
      "从而可以在多个线程之间共享.")
   (H3* "不变式" #:id "sec-8.2")
   (P "为了引入不变式, 我们需要向逻辑中加入一个不变式名字的类型" $InvName
      ". 不变式与名字相关联, 名字用来确保我们不会把一个不变式打开不止一次. "
      "我们稍后会解释为什么需要这一点.")
   (P "我们向逻辑中加入一个新的项" (Inv $P $iota) ", 它应当读作"
      (Em "名为") $iota "的不变式" $P ", 或者" (Em "与名字") $iota (Em "相关联")
      "的不变式" $P ".")
   (P "这个新构造的定型规则如下."
      (MB (Rule #f (GJd (&: $P $Prop)) (GJd (&: $iota $InvName))
                (GJd (&: (Inv $P $iota) $Prop))))
      "也就是说, 我们可以用任意命题和任意名字构造一个不变式. 特别注意, "
      "我们可以构造" (Em "嵌套的不变式") ", 例如形如"
      (Inv (Inv $P $iota) $iota^) "的项.")
   (P "不变式的规则列在" (Ref "fig-8")
      "中. 如上所述, 我们需要确保不把同一个不变式打开不止一次 (关于允许把一个不变式打开两次会出什么问题, 见"
      (Ref "e-8.3") "). 为此, 我们需要给Hoare三元组标注一个无穷的不变式名字集合"
      $E:script ". 这个集合标明了允许我们使用的不变式; 见规则"
      (RN "Ht-inv-open") ". 如果Hoare三元组上没有标注, 那么"
      (&= $E:script $InvName) ", 即所有不变式名字的集合. "
      "按照这一约定, 之前所有的规则仍然有效.")
   (P "Hoare三元组加上不变式名字之后, 就需要把带有不同不变式名字集合的Hoare三元组联系起来. "
      "为此我们只有一条规则:"
      (MB (Rule "Ht-mask-weaken"
                (&vdash $S (HtM (_ $E:script $1) $P $e $v $Q))
                (&sube (_ $E:script $1) (_ $E:script $2))
                (&vdash $S (HtM (_ $E:script $2) $P $e $v $Q))))
      "这条弱化规则允许我们添加更多的不变式名字. 直觉上它是可靠的, "
      "因为如果我们被" (Em "允许") "使用更多的不变式, 那么当然可以证明更多的规约.")
   (P "现在我们解释不变式的规则.")
   (P (B "不变式是持续的 ")
      "不变式的根本性质是它们可以被不同的线程共享. "
      "在Iris中陈述这一性质的确切方式是: 不变式是持续的 (规则"
      (RN "Inv-persistent") ").")
   (P (B "分配不变式 ") "不变式分配规则"
      (MB (Rule "Ht-inv-alloc"
                (Txt $E:script "无穷")
                (&vdash (&conj $S (: $exists (&in $iota $E:script) $. (Inv $P $iota)))
                        (HtE $Q $e $v $R))
                (&vdash $S (HtE (&* (Later $P) $Q) $e $v $R))))
      "有如下的解释. 为了验证程序" $e ", 其中通常会包含" $fork:k
      "或并行复合" $parallel ", 我们想要在不同线程之间共享由" $P
      "描述的资源. 为此, 我们把这些资源交给一个不变式, 即我们失去了资源"
      $P ", 但得到了一个不变式" (Inv $P $iota) ", 其中" $iota "是"
      (Em "某个") "名字. 我们只能指定" $iota
      "来自某个无穷的名字集合, 仅此而已. 当我们想使用多个不变式时, 就需要选择"
      $E:script "的能力. 我们希望不同的不变式有不同的名字, "
      "这样就可以同时打开多个不变式; 见下文对" (RN "Ht-inv-open")
      "规则的解释.")
   (P "不变式是持续的, 所以把资源交给不变式并非没有代价. "
      "代价在于不变式只能以一种受限的方式使用, 即通过不变式打开规则.")
   (P (B "Hoare三元组的足迹读法 ")
      "引入不变式之后, " (Ref "sec-4") "中提到的Hoare三元组的"
      (Q "最小足迹") "读法必须加以细化. 现在, 运行程序" $e
      "所需的资源要么可以在三元组" (Ht $P $e $v $Q) "的前条件" $P
      "中, 要么可以由一个或多个不变式管理. 因此我们会经常证明形如"
      (Ht $True $e $v $Q) "的三元组 (对于某个" $Q
      "), 其中" $e "访问由不变式管理的共享状态. 见" (Ref "e-8.4")
      ", 特别是其中三元组 (15) 的证明.")
   (P "我们可以用图形描绘这种情形, 如下所示."
      (Center (inv-diagram #f))
      "堆 (以及其他资源) 被分成两部分: 一部分是两个线程各自拥有的局部状态 "
      "(第一个线程拥有资源" $P_1 ", 第二个线程拥有资源" $P_2
      "), 另一部分是由不变式拥有的共享状态 (在这里是" $I_1 "和" $I_2
      "). 各个线程可以利用下文将要看到的不变式打开规则, 访问由不变式拥有的状态, "
      "并临时把它转移到自己的局部状态中. 因此, 例如, 如果第一个线程打开了不变式"
      $I_2 ", 我们可以把状态描绘如下."
      (Center (inv-diagram #t))
      "不变式拥有的资源被临时转移到了第一个线程的局部状态中. "
      "这就是不变式打开规则的实质.")
   (P (B "使用不变式 ") "不变式打开规则"
      (MB (Rule "Ht-inv-open"
                (Txt $e "是原子表达式")
                (&vdash (&conj $S (Inv $P $iota))
                        (HtE (&* (Later $P) $Q) $e $v (&* (Later $P) $R)))
                (&vdash (&conj $S (Inv $P $iota))
                        (HtM (&uplus $E:script (setE $iota)) $Q $e $v $R))))
      "是获取由不变式管理的资源的唯一途径. 这条规则说的是: 如果我们知道不变式"
      (Inv $P $iota) "存在, 我们就可以" (Em "临时地")
      ", 在一个原子步内, 获取这些资源. 正是因为这条规则, "
      "我们才需要给Hoare三元组标注不变式名字的集合" $E:script
      ". 这个集合包含允许我们打开的那些不变式的名字. 我们把" $E:script
      "称为" (Em "掩码") ". 特别地, 我们不能把同一个不变式打开两次 "
      "(关于允许把一个不变式打开两次会出什么问题的例子, 见" (Ref "e-8.3") ").")
   (P "注意, 读者也许会感到困惑: 我们明明可以只用下面这条规则, "
      "为什么还需要不变式名字的集合呢?"
      (MB (Rule #f
                (Txt $e "是原子表达式")
                (&vdash $S (Ht (&* (Later $P) $Q) $e $v (&* (Later $P) $R)))
                (&vdash (&conj $S (Inv $P $iota)) (Ht $Q $e $v $R))))
      "这条规则在打开不变式时去掉了关于它的知识. 原因在于, "
      "这样做并不能阻止以嵌套的方式打开不变式, 因为不变式断言"
      (Inv $P $iota) "是持续的. 因此, 由刚才提到的规则, 我们可以很容易地导出"
      (MB (Rule #f
                (Txt $e "是原子表达式")
                (&vdash (&conj $S (Inv $P $iota)) (Ht (&* (Later $P) $Q) $e $v (&* (Later $P) $R)))
                (&vdash (&conj $S (Inv $P $iota)) (Ht $Q $e $v $R))))
      "而这会导致矛盾, 如" (Ref "e-8.3") "所示.")
   (P "将项" $e "限制为" (Em "原子") "表达式也是必不可少的; 见"
      (Ref "e-8.6") ". 如果表达式" $e "在一个执行步内归约到一个值, 那么它就是"
      (Em "原子的") ".")
   (P (B "已有的Hoare三元组规则 ")
      "已有的Hoare三元组规则, 例如" (Ref "fig-5")
      "中的那些, 在任意掩码下都仍然有效, 但规则的前提和结论必须标注同一个掩码. 例如, 规则"
      (RN "Ht-beta") "变为"
      (MB (Rule "Ht-beta"
                (&vdash $S (HtE $P (Subst $e $v $x) $u $Q))
                (&vdash $S (HtE $P (Ap (@ (Lam $x $e)) $v) $u $Q))))
      "其中" $E:script "是任意的不变式掩码.")
   (P (Ref "fig-8") "中的规则以后会被大大地" (Em "推广") "和" (Em "简化")
      ", 但为此我们需要一些还没有引入的概念.")
   (P "在继续给出一个例子之前, 我们还需要一条规则, 即一条更强的框架规则, "
      "它只在某些情况下适用. 之所以需要这条规则, 是因为打开不变式只能在"
      (Em "later") "才获得对资源的访问.这是必不可少的: 否则逻辑就会是不一致的, "
      "不过这一事实的证明还不是我们现在力所能及的"
      " {原注: 这一性质的确切陈述和证明可以在 " (Cites 8)
      " 中找到, 不过它用到了我们还没有引入的概念.}.")
   (P "更强的框架规则如下"
      (MB (Rule "Ht-frame-atomic"
                (Txt $e "是原子表达式")
                (&vdash $S (Ht $P $e $v $Q))
                (&vdash $S (Ht (&* $P (Later $R)) $e $v (&* $Q $R)))))
      "这条规则之所以有用, 是因为不变式通常会包含类似" (&\|-> $ell $v)
      "的东西, 再加上一些关于" $v "的额外事实, 而表达式" $e
      "要么读取位置" $ell ", 要么写入位置" $ell
      ". 这条规则与不变式打开规则结合起来, 使我们在读取了值之后, "
      (Em "现在") "就能得到关于" $v "的事实 (注意后条件中的" $R
      "上没有" $later ").")
   ((Exercise #:id "e-8.2")
    (B "(Later False) ")
    "我们经常会用不变式来告诉我们某些情形是不可能的. 例如, "
    "不变式常常会编码一个迁移系统, 比如编码一个通信协议, "
    "而不同的线程会持有一些令牌, 用来保证迁移系统只能处于某些状态, "
    "比如说某条消息还没有被发送. 因此我们" (Em "现在")
    "会有一些资源, 它们与不变式所持有的资源不相容. "
    "但不变式要到" (Em "later") "才把那些资源给我们, 因而矛盾也要到later才出现. 使用"
    (RN "Ht-frame-atomic") "证明下面的三元组."
    (MB (split16 (Ht0 (Later (@ $False)) (Store $ell $v) (Bind $v $Q))
                 (Ht0 (Later (@ $False)) (Deref $ell) (Bind $v $Q))
                 (Ht0 (Later (@ $False)) (Alloc $v) (Bind $v $Q))))
    (MB (Ht0 (Later (@ $False)) (CAS $ell $v_1 $v_2) (Bind $v $Q)))
    "并用它们导出下面的规则."
    (MB (Rule "Ht-later-false"
              (Txt $e "是原子表达式")
              (Ht0 (Later (@ $False)) $e (Bind $v $Q))))
    "提示: 使用" (RN "Ht-csq") ", 以及" $False "蕴涵一切和" $later
    "是单调的这两个事实 (规则" (RN "later-mono") ").")
   ((Figure* #:id "fig-8")
    "不变式的规则."
    (MB (Rules
         (list (Rule "Inv-persistent" (&vdash (Inv $P $iota) (Pers (Inv $P $iota))))
               (Rule "Ht-inv-alloc"
                     (Txt $E:script "无穷")
                     (&vdash (&conj $S (: $exists (&in $iota $E:script) $. (Inv $P $iota)))
                             (HtE $Q $e $v $R))
                     (&vdash $S (HtE (&* (Later $P) $Q) $e $v $R)))))
     )
    (MB (Rule "Ht-inv-open"
              (Txt $e "是原子表达式")
              (&vdash (&conj $S (Inv $P $iota))
                      (HtE (&* (Later $P) $Q) $e $v (&* (Later $P) $R)))
              (&vdash (&conj $S (Inv $P $iota))
                      (HtM (&uplus $E:script (setE $iota)) $Q $e $v $R)))))
   ((Example #:id "e-8.3")
    (B "(打开一个不变式两次会导致不一致) ")
    "这个例子展示了把一个不变式打开不止一次会带来的问题. 假设不变式打开规则"
    (RN "Ht-inv-open") "没有把名字" $iota
    "从可打开的不变式集合中去掉, 即假设这条规则是"
    (MB (Rule #f
              (Txt $e "是原子表达式")
              (&vdash (&conj $S (Inv $P $iota))
                      (HtM (&uplus $E:script (setE $iota)) (&* (Later $P) $Q) $e $v (&* (Later $P) $R)))
              (&vdash (&conj $S (Inv $P $iota))
                      (HtM (&uplus $E:script (setE $iota)) $Q $e $v $R))))
    "那么我们就可以导出下面这个荒谬的三元组."
    (MB (Ht (&\|-> $ell $0) (Deref $ell) $v (&= $v $3)) ".")
    "事实上, 利用不变式分配规则" (RN "Ht-inv-alloc") ", 我们只需证明"
    (MB (&vdash (: $exists (&in $iota $InvName) $. (Inv (&\|-> $ell $0) $iota))
                (Ht $True (Deref $ell) $v (&= $v $3))) ".")
    "打开不变式一次, 我们需要证明"
    (MB (&vdash (Inv (&\|-> $ell $0) $iota)
                (Ht (Later (@ (&\|-> $ell $0))) (Deref $ell) $v
                    (&conj (&= $v $3) (Later (@ (&\|-> $ell $0)))))) ".")
    "再打开一次, 我们需要证明"
    (MB (&vdash (Inv (&\|-> $ell $0) $iota)
                (Ht (Later (@ (&* (&\|-> $ell $0) (&\|-> $ell $0)))) (Deref $ell) $v
                    (&conj (&= $v $3) (Later (@ (&* (&\|-> $ell $0) (&\|-> $ell $0))))))) ".")
    "由于" (&* (&\|-> $ell $0) (&\|-> $ell $0)) "等价于" $False
    ", 我们可以用" (RN "Ht-later-false") "来证明这个三元组."
    (P "因此, 不能允许把同一个不变式打开两次."))
   ((Example #:id "e-8.4")
    "现在我们有足够的规则来证明规约 (13) 了."
    (MB (Ht (&\|-> $ell $n) (Seq (@ (Par $e $e)) (Deref $ell)) $v (&>= $v $n)) ".")
    "我们从分配一个不变式开始. 人们也许首先会猜测不变式是" (&\|-> $ell $n)
    ". 然而这行不通, 因为位置" $ell "上的值确实会改变, 所以它并不是"
    (Em "不变的") ". 从技术上说, 我们可以看到, 为了使用不变式打开规则, "
    "我们需要重新建立不变式 (即后条件中的" (Later $P) ")."
    (P "相反, 我们使用更弱的谓词"
       (&= $I (: $exists $m $. (&conj (&>= $m $n) (&\|-> $ell $m))))
       ", 它是一个不变式. 为了证明 (13), 我们首先用" (RN "Ht-inv-alloc")
       "分配不变式" $I ". 由于" (&\|-> $ell $n) "蕴涵" $I ", 从而也蕴涵"
       (Later $I) ", 我们可以借助推论规则" (RN "Ht-csq") "做到这一点.")
    (P "因此我们需要对某个" $iota "证明"
       (MBL "(15)" (&vdash (Inv $I $iota) (Ht $True (Seq (@ (Par $e $e)) (Deref $ell)) $v (&>= $v $n)))))
    (P "利用导出的顺序复合规则" (RN "Ht-seq") ", 我们需要证明下面两个三元组"
       (MB (Lines (: (&vdash (Inv $I $iota) (Ht $True (@ (Par $e $e)) $blank $True)) ".")
                  (: (&vdash (Inv $I $iota) (Ht $True (Deref $ell) $v (&>= $v $n))) "."))))
    (P "我们证明第一个; 在证明它的过程中, 我们也需要证明第二个三元组. 利用规则"
       (RN "Ht-par") ", 第一个三元组的证明归结为证明"
       (MB (&vdash (Inv $I $iota) (Ht $True $e $blank $True)))
       "其中, 回忆一下, " $e "是项" $incr
       ". 注意我们现在不能打开不变式, 因为表达式" $e "不是原子的.")
    (P "利用bind规则, 我们首先证明"
       (MB (&vdash (Inv $I $iota) (Ht $True (Deref $ell) $v (&>= $v $n))) ".")
       "注意这正是上面提到的顺序复合规则的第二个前提. 为了证明这个三元组, "
       "我们使用不变式打开规则" (RN "Ht-inv-open") ", 于是剩下要证明的是"
       (MB (HtM (&setminus $InvName (setE $iota)) (Later $I) (Deref $ell) $v
                (&conj (&>= $v $n) (Later $I))) "."))
    (P "将规则" (RN "Ht-frame-atomic") "与规则" (RN "Ht-load")
       "以及结构规则一起使用, 我们得到"
       (MB (HtM (&setminus $InvName (setE $iota)) (Later $I) (Deref $ell) $v
                (&conj (&= $v $m) (&>= $m $n) (&\|-> $ell $m))) ".")
       "由此很容易导出所需的三元组.")
    (P "为了证明bind规则的第二个前提, 我们需要证明"
       (MB (&vdash (Inv $I $iota)
                   (: $forall $m $. (Ht (&>= $m $n) (Store $ell (@ (&+ $m $1))) $blank $True))) ".")
       "为此, 我们再次使用不变式打开规则和" (RN "Ht-frame-atomic") "."))
   ((Exercise #:id "e-8.5")
    "详细证明这个所声称的规约.")
   (P "证明到此结束.")
   ((Example #:id "e-8.6")
    (B "(" (RN "Ht-inv-open") "中对原子表达式的限制是必要的.) ")
    "不变式打开规则中对原子表达式的限制是必要的. 考虑下面的程序, 称之为" $e
    (MB (Par (@ (Seq (Store $ell $4) (Store $ell $3))) (Deref $ell)))
    "以及不变式" (&= $I (&\|-> $ell $3)) ". 假设规则" (RN "Ht-inv-open")
    "不限制表达式" $e "为原子的. 那么我们就可以分配不变式" (Inv $I $iota)
    ", 然后使用规则" (RN "Ht-par") ". 没有原子性的限制, 很容易证明 (练习!)"
    (MB (&vdash (Inv $I $iota) (Ht $True (Seq (Store $ell $4) (Store $ell $3)) $blank $True)))
    "以及"
    (MB (&vdash (Inv $I $iota) (Ht $True (Deref $ell) $v (&= $v $3))))
    "因此, 由" (RN "Ht-par") ", 我们得出"
    (MB (Ht (&\|-> $ell $3) $e $v (&= $v (tu0 $unit $3))) ".")
    "然而, 序对" (tu0 $unit $4) "也是执行" $e "的一个可能结果 "
    "(第二个线程可能恰好在第一个线程把" $ell "设为" $4
    "之后读取它). 因此, 相对于编程语言的操作行为, 这个逻辑将不是可靠的.")
   (H3* "初窥幽灵状态" #:id "sec-8.3")
   (P "规约 (13) 比实际的操作行为要弱. 下面的规约"
      (MBL "(16)" (Ht (&\|-> $ell $n) (Seq (@ (Par $e $e)) (Deref $ell)) $v (&>= $v (&+ $n $1))))
      "是可靠的, 其中" $e "仍是程序" $incr
      ". 然而我们迄今为止引入的逻辑不允许我们证明它. "
      "不变式使我们能够让资源对不同的线程可用, 但恰恰因为它们被不同的线程共享, "
      "由它们管理的资源需要被保持, 即不变式在每一步执行之后都必须重新建立. "
      "因此, 例如, 当不变式是" (&\|-> $ell $n) "时, 位置" $ell
      "必须总是指向值" $n ".")
   (P "我们可以通过使用诸如" (&disj (&\|-> $ell $n) (&\|-> $ell (@ (&+ $n $1))))
      "这样的不变式来允许状态改变. 然而, 利用目前为止引入的概念, "
      "我们无法得到这样一个不变式: 它能保证一旦" (&\|-> $ell (@ (&+ $n $1)))
      "成立, 位置" $ell "就再也不会指向" $n ".")
   (P "表达这一点的一种方式是使用" (Em "幽灵状态")
      ". 在Iris中, 幽灵状态是另一种原始资源, 类似于指向谓词. "
      "同一概念的其他名称有" (Em "辅助状态") ", " (Em "逻辑状态") "或"
      (Em "抽象状态") ", 用以与" (Em "具体状态")
      "相对照, 后者是具体的程序配置, 即一个堆和一个线程池.")
   (P "Iris支持对幽灵状态的统一处理, 但在本小节中, 我们先从更具体的方式开始, "
      "只引入恰好足以证明规约 (16) 的幽灵状态.")
   (P "为了使用幽灵状态, 我们给Iris扩充一个新的类型" $GhostName
      ", 它的元素是" (Em "幽灵名字") ", 我们通常记作" $gamma
      ". 幽灵名字应当被看作类似于堆中的具体位置, "
      "只不过它们针对的是程序的抽象状态. 因此幽灵名字有时也被称为幽灵变量. "
      "幽灵名字上没有特殊的操作. 幽灵名字只能通过幽灵名字分配来引入, "
      "我们将在下面解释这一点.")
   (P "为了证明 (16), 我们需要两个额外的原始资源命题, 它们以" $GhostName
      "为索引: " $Sg "和" $Fg ". 它们满足下面的基本性质:"
      (MB (split16
           (Rule "F-duplicable" (&vdash $Fg (&* $Fg $Fg)))
           (Rule "S-S-incompatible" (&vdash (&* $Sg $Sg) $False))
           (Rule "S-F-incompatible" (&vdash (&* $Sg $Fg) $False))))
      "考虑这些命题的方式是: " $Sg "是" (Q "开始")
      "令牌. 不变式将从这个" (Q "状态") "开始. 命题" $Fg "是"
      (Q "完成") "令牌. 一旦不变式处于这个状态, 它就再也不能回到状态" $Sg ".")
   (P "从概念上讲, 这些令牌用来编码下面的迁移系统."
      (Center (sf-diagram)))
   (P "此外, 我们还需要把这些令牌与Hoare三元组联系起来的规则:"
      (MB (split16
           (Rule "Ht-token-alloc"
                 (&in $T:tok (setE $S:tok $F:tok))
                 (&vdash $S (Ht0 (: $exists $gamma $. (&* (Own $T:tok $gamma) $P)) $e (Bind $v $Q)))
                 (&vdash $S (Ht $P $e $v $Q)))
           (Rule "Ht-token-update-pre"
                 (&vdash $S (Ht (&* $Fg $P) $e $v $Q))
                 (&vdash $S (Ht (&* $Sg $P) $e $v $Q)))
           (Rule "Ht-token-update-post"
                 (&vdash $S (Ht $P $e $v (&* $Sg $Q)))
                 (&vdash $S (Ht $P $e $v (&* $Fg $Q)))))))
   (P "利用这些规则, 我们现在来证明 (16). 我们选取的不变式是下面这个谓词, 它以"
      (&in $gamma $GhostName) "为参数."
      (MB (&= (app $I $gamma)
              (: $exists $m $. (&* (&\|-> $ell $m)
                                   (pare (&disj (@ (&conj $Sg (&>= $m $n)))
                                                (@ (&conj $Fg (&>= $m (@ (&+ $n $1)))))))))))
      "其思想如上所述. 不变式可以处于两个" (Q "状态")
      ". 它将在第一个状态中被分配, 带着" (Q "开始") "令牌S, 因为我们知道当前存储在"
      $ell "中的值至少是" $n ". 然后, 当一个线程增加存储在" $ell
      "中的值时, 我们将更新不变式, 使它处于" (Q "完成")
      "状态. 这种使用特殊的幽灵状态令牌和析取在不变式中编码关于程序执行的信息的模式是很典型的, "
      "以后我们还会看到更多.")
   ((Example #:id "e-8.7")
    "那么, 让我们开始证明. 我们首先使用规则" (RN "Ht-token-alloc") "加上"
    (RN "Ht-exist") ", 于是需要证明"
    (MB (Ht0 (&* $Sg (&\|-> $ell $n)) (Seq (@ (Par $e $e)) (Deref $ell))
             (Bind $v (&>= $v (&+ $n $1)))) ".")
    "然后我们再次使用顺序复合规则" (RN "Ht-seq") ", 但这一次中间命题不是"
    $True ", 而是" $Fg ", 即我们证明下面两个三元组"
    (MBL "(17)" (Ht0 (&* $Sg (&\|-> $ell $n)) (Par $e $e) (Bind $v $Fg)))
    (MBL "(18)" (: (Ht0 $Fg (Deref $ell) (Bind $v (&>= $v (&+ $n $1)))) "."))
    "我们从证明第一个三元组开始. 首先使用不变式分配规则"
    (RN "Ht-inv-alloc") ". 由于" (&* $Sg (&\|-> $ell $n)) "蕴涵"
    (app $I $gamma) ", 通过应用推论规则" (RN "Ht-csq")
    ", 这是允许的. 因此我们需要证明"
    (MB (&vdash (Inv (app $I $gamma) $iota) (Ht0 $True (Par $e $e) (Bind $v $Fg))) ".")
    "由于" (&* $Fg $Fg) "蕴涵" $Fg
    ", 只需 (由推论规则) 使用并行复合规则" (RN "Ht-par") "并证明"
    (MB (&vdash (Inv (app $I $gamma) $iota) (Ht0 $True $e (Bind $v $Fg))) ".")
    "同样, 利用bind规则, 我们首先需要证明"
    (MB (&vdash (Inv (app $I $gamma) $iota) (Ht $True (Deref $ell) $v (&>= $v $n))) ".")
    (P "练习!")
    (P "对于bind规则的另一个前提, 我们现在需要证明"
       (MB (&vdash (Inv (app $I $gamma) $iota)
                   (Ht0 (&>= $m $n) (Store $ell (@ (&+ $m $1))) (Bind $blank $Fg))) "."))
    (P "为了打开不变式, 我们需要一个原子表达式. 我们使用规则" (RN "Ht-bind-det")
       ", 利用规则" (RN "Ht-op") "把" (&+ $m $1)
       "求值为一个值. 然后我们打开不变式, 在使用规则" (RN "Ht-disj")
       "和其他结构规则之后, 我们需要证明下面两个三元组"
       (MB (Lines (&vdash (Inv (app $I $gamma) $iota)
                          (Ht0 (Later (@ (&conj (&* (&\|-> $ell $m) $Sg) (&>= $m $n))))
                               (Store $ell (@ (&+ $m $1)))
                               (Bind $blank (&* (Later (app $I $gamma)) $Fg))))
                  (&vdash (Inv (app $I $gamma) $iota)
                          (Ht0 (Later (@ (&conj (&* (&\|-> $ell $m) $Fg) (&>= $m (@ (&+ $n $1))))))
                               (Store $ell (@ (&+ $m $1)))
                               (Bind $blank (&* (Later (app $I $gamma)) $Fg)))))))
    (P "我们只证明第一个, 把第二个留作练习. 不过我们要指出, " $Fg
       "的可复制性是必不可少的.")
    (P "利用规则" (RN "Ht-frame-atomic") "和" (RN "Ht-store")
       ", 我们导出下面的蕴涵."
       (MB (&vdash (Inv (app $I $gamma) $iota)
                   (Ht0 (Later (@ (&conj (&* (&\|-> $ell $m) $Sg) (&>= $m $n))))
                        (Store $ell (@ (&+ $m $1)))
                        (Bind $v (&conj (&= $v $unit) (&* (&\|-> $ell (@ (&+ $m $1))) $Sg) (&>= $m $n)))))))
    (P "接着使用" (RN "Ht-token-update-post") ", 我们得到"
       (MB (&vdash (Inv (app $I $gamma) $iota)
                   (Ht0 (Later (@ (&conj (&* (&\|-> $ell $m) $Sg) (&>= $m $n))))
                        (Store $ell (@ (&+ $m $1)))
                        (Bind $v (&conj (&= $v $unit) (&* (&\|-> $ell (@ (&+ $m $1))) $Fg) (&>= $m $n))))))
       "由此很容易导出所需的三元组: 使用" (RN "F-duplicable") "制造" $Fg
       "的另一个副本. 其中一个副本用来重新建立不变式" (app $I $gamma)
       ", 另一个留在后条件中.")
    (P "为了完成这个例子的证明, 我们现在需要证明 (18)"
       (MB (&vdash (Inv (app $I $gamma) $iota)
                   (Ht0 $Fg (Deref $ell) (Bind $v (&>= $v (&+ $n $1)))))))
    (P "利用不变式打开规则" (RN "Ht-inv-open") "以及结构规则, 我们需要证明"
       (MB (Lines (&vdash (Inv (app $I $gamma) $iota)
                          (Ht0 (&* $Fg (Later (@ (&conj (&* (&\|-> $ell $m) $Sg) (&>= $m $n)))))
                               (Deref $ell)
                               (Bind $v (&conj (&>= $v (@ (&+ $n $1))) (Later (app $I $gamma))))))
                  (&vdash (Inv (app $I $gamma) $iota)
                          (Ht0 (&* $Fg (Later (@ (&conj (&* (&\|-> $ell $m) $Fg) (&>= $m (@ (&+ $n $1)))))))
                               (Deref $ell)
                               (Bind $v (&conj (&>= $v (@ (&+ $n $1))) (Later (app $I $gamma)))))))))
    (P "由" (RN "S-F-incompatible") ", 第一个三元组的前条件等价于"
       (Later $False) ", 也就是说, 这种情形是" (Em "不可能的") ", 由"
       (RN "Ht-later-false") "可知这个三元组成立. 第二个三元组我们留作练习.")
    (P "概括一下, 证明的高层思想是: 不变式可以处于两个" (Q "状态")
       ". 它从我们知道" $ell "处的值至少为" $n
       "的状态开始, 然后在递增时, 我们迁移到一个新的状态, 同时也得到一个新的令牌, 即我们在后条件中得到"
       $Fg ". 之后再次打开不变式时, 这个令牌就用来判断我们处于哪种情形."))
   (H3* "幽灵状态" #:id "sec-8.4")
   (P "上一节中使用的幽灵状态相当" (Em "ad hoc")
      ". 如果每遇到一个新例子, 我们都必须用新的原始命题扩展逻辑, "
      "那么对每一次这样的扩展, 我们都需要重新建立一致性. 这是站不住脚的. "
      "因此, 在本节中我们发展一个非常一般的资源概念. "
      "它不是Iris所支持的最一般的资源概念, 但最终的推广相当技术化, "
      "我们把它推迟到后面的章节. Iris关于这一资源概念的一致性将在后面的章节中证明. "
      "本节描述的资源概念对于绝大多数程序验证来说已经足够了. "
      "然而, 对于逻辑的某些更高级的用法, 例如用Iris对精化进行推理, "
      "或者在基础逻辑之上构建Iris程序逻辑时, 它是不够的.")
   (P "为了定义资源的概念, 我们需要回顾一些概念和事实.")
   ((Definition #:id "e-8.8")
    "一个" (Em "交换半群") "是一个集合" $M:script "连同一个函数"
    (&: (par0 $d*) (&-> (&c* $M:script $M:script) $M:script))
    ", 称为" (Em "运算") ", 使得该运算满足结合律和交换律."
    (P "如果存在一个元素" $varepsilon " (称为单位元), 它是运算 " (par0 $d*)
       " 的中性元, 即对所有" (&in $m $M:script) ", 性质"
       (&= (&d* $m $varepsilon) (&d* $varepsilon $m) $m)
       "都成立, 那么交换半群就称为" (Em "交换幺半群") ".")
    (P "集合" $M:script "称为该半群 (相应地, 幺半群) 的" (Em "载体") "."))
   (P "每个半群都可以做成一个预序, 只需把" (Em "扩张序") (&ext $a $b) "定义为"
      (MB (&iff (&ext $a $b) (: $exists $c $sep (&= $b (&d* $a $c)))) ".")
      "用文字来说, " (&ext $a $b) "当" (Em $a "是" $b "的一部分") ".")
   ((Exercise #:id "e-8.9")
    "证明对任意半群" $M:script ", 关系" $ext
    "都是传递的. 证明它是自反的, 当且仅当对每个元素" $a "都存在元素"
    (&in $b $M:script) "使得" (&= (&d* $a $b) $a) ". 由此得出: 若"
    $M:script "是交换幺半群, 则" $ext "是自反的.")
   (P "某些种类的交换半群和幺半群可以很好地充当资源的抽象模型. "
      "资源可以用运算来组合. 交换律和结合律表达的是资源组合的顺序无关紧要. "
      "幺半群的单位元表示空资源, 它在许多实例中都存在.")
   (P "最后, 我们还需要能够表达某些资源不能组合在一起. "
      "这可以用许多方式实现. 我们选择的方式是有一个由所谓" (Em "有效元素")
      "构成的子集" $V:script ". 因此, 就目前而言, 我们的资源概念是如下定义的资源代数"
      " {原注: 一般而言, Iris中的资源可以是所谓" (Q "相机") " (camera) 的元素, "
      "相机是" (Em "资源代数") "的推广. 它们给资源添加了额外的"
      (Em "近似信息") ", 这是最高级的应用所需要的, "
      "然而绝大多数程序验证只需要" (Q "离散相机")
      ", 也就是我们在这些讲义中称为资源代数的东西.}.")
   ((Definition #:id "e-8.10")
    (B "(资源代数) ")
    "一个" (Em "资源代数") "是一个交换半群" $M:script
    ", 连同一个由称为" (Em "有效") "的元素构成的子集"
    (&sube $V:script $M:script) ", 以及一个称为" (Em "核") "的"
    (Em "部分") "函数" (&: (&abs $d*) (&-> $M:script $M:script)) "."
    (P "有效元素的集合需要具有闭包性质"
       (MB (&=> (&in (&d* $a $b) $V:script) (&in $a $V:script)) ",")
       "即, 如果" $x "是有效的, 那么" $x "的每个子部分也都是有效的.")
    (P "核需要具有下列性质."
       (MB (Tab "right center left"
                (list (Txt (&abs $a) "有定义") $=> (&= (&d* (&abs $a) $a) $a))
                (list (Txt (&abs $a) "有定义") $=> (&= (&abs (&abs $a)) (&abs $a)))
                (list (Txt (&conj (&ext $a $b) (&abs $a)) "有定义") $=>
                      (Txt (&abs $b) "有定义" (&conj $ (&ext (&abs $a) (&abs $b))))))))
    (P "如果" $M:script "是一个以" $varepsilon
       "为单位元的交换幺半群, 并且下列性质成立, 那么资源代数就是" (Em "有单位元的") "."
       (MB (split16 (&in $varepsilon $V:script) (: (&= (&abs $varepsilon) $varepsilon) "."))))
    (P "特别地, " (&abs $varepsilon) "是有定义的."))
   (P "资源代数的核旨在成为这样一个函数: 它对每个元素刻画出其"
      (Q "可复制的部分") ". 有时这样的可复制部分并不存在, "
      "因此我们允许核是一个部分函数; 我们将在下面看到一些这样的例子.")
   ((Exercise #:id "e-8.11")
    "证明对任意资源代数" $M:script "以及任意元素" (&in $a $M:script)
    ", " $a "的核如果有定义, 那么是可复制的, 即对任意" $a ", 证明"
    (MB (: (Txt (&abs $a) "有定义") $=> (&= (&d* (&abs $a) (&abs $a)) (&abs $a))) "."))
   ((Exercise #:id "e-8.12")
    "证明在有单位元的资源代数中, 核总是有定义的. 提示: 对任意元素" $a ", "
    (&ext $varepsilon $a) ".")
   ((Example #:id "e-8.13")
    "有单位元的资源代数的一个典型例子是堆的资源代数. 更确切地说, "
    "这个资源代数的载体是堆的集合加上一个额外的元素, 记作" $bottom
    ", 它用来定义不相容的堆的组合. 堆的组合是不交并, 如果两个堆不是不相交的, "
    "那么它们的组合就定义为" $bottom ". " $bottom "与任何其他元素组合都得到"
    $bottom ". 核是常值函数, 把每个元素映射到空堆, 空堆就是该资源代数的单位元. "
    "每个堆都是有效的, 唯一无效的元素是" $bottom ".")
   ((Example #:id "e-8.14")
    "现在我们给出一个以后会用到的例子, 其中的核是非平凡的. "
    "(它与" (Em "一致构造") "密切相关, 我们以后也会用到后者.) 给定一个集合"
    $X ", 资源代数的载体是集合" (&union $X (setE $bottom)) ", 其中" $bottom
    "是某个不在" $X "中的元素. 运算 " (par0 $d*)
    " 由下面的规则定义. 非平凡的组合只有"
    (MB (&= (&d* $m $m) $m))
    "其他情况 (当" $m "和" $n "不同时) 下" (&= (&d* $m $n) $bottom)
    ". 核可以定义为恒等函数, 除了" $bottom
    "以外的每个元素都是有效的. 之所以可以把核定义为恒等函数, "
    "是因为该资源代数的每个元素都是可复制的.")
   ((Example #:id "e-8.15")
    (B "(自然数的有限子集) ")
    "这个资源代数的载体是自然数的有限子集的集合加上一个额外的元素" $bottom
    ". 运算是不交并, 即:"
    (MB (&= (&d* $x $y)
            (Choice0 ((&union $x $y) (Txt "若" (&= (&cap $x $y) $empty)))
                     ($bottom (Txt "否则")))))
    (P "这个运算的单位元是" $empty
       ". 有效元素是所有自然数的有限子集, 核运算把每个有效元素都映射到" $empty "."))
   ((Example #:id "e-8.16")
    "如果我们取资源代数" $M "的载体为" (setE $S:tok $F:tok $bottom)
    ", 乘法定义为" (&= (&d* $F:tok $F:tok) $F:tok) ", 其他情况下"
    (&= (&d* $x $y) $bottom) ", 那么借助上面给出的规则, 我们就可以恢复上一节中作为公设给出的规则"
    (RN "F-duplicable") " {译注: 原文此处及下文把这条规则的名字写作ftok-duplicable, 应为笔误.}, " (RN "S-S-incompatible") "和" (RN "S-F-incompatible")
    ". 资源代数" $M "的核总是没有定义的.")
   ((Example #:id "e-8.17")
    (B "(分数的资源代数) ")
    "一个常用的资源代数是分数的资源代数" $QQ_01
    ". 它的载体是 (严格) 正有理数" $q "的集合, 以加法为运算. "
    "然而有效元素只是那些小于或等于" $1 "的" $q ", 即"
    (&= $V:script (setI $q (: $0 $< $q $<= $1)))
    ". 核总是没有定义的.")
   ((Example #:id "e-8.18")
    (B "(独占资源代数) ")
    "给定一个集合" $X ", 独占资源代数" (app $Ex $X) "以集合" $X
    "加上一个额外的元素" $bottom "为载体. 运算定义为对所有" $x "和" $y "都有"
    (&= (&d* $x $y) $bottom) ". 核是处处无定义的函数, 有效元素是" $X
    "的元素, 即该资源代数中除" $bottom "以外的每个元素."
    (P "这个资源代数看起来也许不太有意思. 事实上, 它确实会出现在某些程序的验证中, "
       "不过它也可以用作其他资源代数的构件, 如下面的练习所示."))
   (P "下面的例子是一些通用的构造. 它们用各种较小的资源代数组合出新的资源代数. "
      "这使得构建验证所需的更复杂的资源概念变得更容易, 因为许多基础设施可以复用. "
      "然而, 要习惯于按照较小的资源代数来思考所需资源代数的分解, 确实需要一些练习. "
      "我们希望读者能通过完成这些讲义其余部分中的验证示例, 对此获得一些直觉.")
   ((Example #:id "e-8.19")
    (B "(资源代数的积) ")
    "如果" $M:script_1 "和" $M:script_2 "是资源代数, 其核分别为" (_ (&abs $d*) $1) "和"
    (_ (&abs $d*) $2) ", 有效元素集分别为" $V:script_1 "和" $V:script_2
    ", 那么我们可以构造积资源代数" (_ $M:script $c*)
    ". 它的载体是积" (&c* $M:script_1 $M:script_2) ", 运算按分量定义为"
    (MB (&= (&d* (tu0 $a $b) (tu0 $a^ $b^)) (tu0 (&d* $a $a^) (&d* $b $b^))))
    "有效元素的集合为"
    (MB (&= (_ $V:script $c*) (setI (tu0 $a $b) (&cm (&in $a $V:script_1) (&in $b $V:script_2)))) ".")
    "核同样按分量定义为"
    (MB (&= (_ (&abs (tu0 $a $b)) $c*)
            (Choice0 ((tu0 (_ (&abs $a) $1) (_ (&abs $b) $2))
                      (Txt "若" (_ (&abs $a) $1) "和" (_ (&abs $b) $2) "都有定义"))
                     ((Mtext "无定义") (Txt "否则")))))
    "容易看出 (练习!), 如果两个资源代数都是有单位元的, 那么积资源代数也是有单位元的."
    (P "这个积的例子可以推广到任意多个资源代数的积."))
   ((Example #:id "e-8.20")
    (B "(有限映射资源代数) ")
    "设" (tu0 $M:script $V:script (&abs $d*)) "是一个资源代数. 我们可以构造一个新的资源代数"
    (&fin $NN $M:script) ", 它的载体是从" $NN "到" $M:script
    "的定义域有限的部分函数的集合, 运算定义为"
    (MB (&= (app (@ (&d* $f $g)) $n)
            (Choice0 ((&d* (app $f $n) (app $g $n)) (Txt "若" (app $f $n) "和" (app $g $n) "都有定义"))
                     ((app $f $n) (Txt "若" (app $f $n) "有定义而" (app $g $n) "无定义"))
                     ((app $g $n) (Txt "若" (app $g $n) "有定义而" (app $f $n) "无定义"))
                     ((Mtext "无定义") (Txt "否则")))))
    "有效的有限映射的集合为"
    (MB (&= (_ $V:script (&fin $NN $M:script))
            (setI $f (: $forall $n $sep (&=> (Txt (app $f $n) "有定义")
                                             (&in (app $f $n) $V:script))))))
    "核定义为"
    (MB (&= (app (@ (_ (&abs $f) (&fin $NN $M:script))) $n)
            (Choice0 ((&abs (app $f $n)) (Txt "若" (app $f $n) "和" (&abs (app $f $n)) "都有定义"))
                     ((Mtext "无定义") (Txt "否则")))))
    "注意, " (&fin $NN $M:script) "总是一个" (Em "有单位元的")
    "资源代数, 它的单位元是处处无定义的有限部分函数.")
   ((Exercise #:id "e-8.21")
    "证明当限制在有效元素上时, 资源代数" (&fin $NN (app $Ex $Val))
    "与" (Ref "e-8.13") "中描述的有单位元的堆资源代数是一样的. 更确切地说, 证明"
    (&fin $NN (app $Ex $Val))
    "的有效元素恰好是堆, 并且它们的组合, 如果是有效元素的话, 恰好与堆的组合相同.")
   ((Example #:id "e-8.22")
    (B "(选项资源代数) ")
    "给定任意资源代数 (不一定有单位) " $M:script ", 我们定义有单位元的资源代数"
    (Mopt $M:script) ". 它的载体是集合" $M:script "加上一个新元素" $?
    ". " $M:script "的元素上的运算是继承来的, 此外我们再规定"
    (&= (&d* $? $x) (&d* $x $?) $x) ", 即" $? "是单位元. 有效元素的集合是"
    $M:script "的有效元素集合再加上" $? ". 最后, 核运算定义为"
    (MB (Tab "right left"
             (list (_ (&abs $?) (Mopt $M:script)) (: $= $?))
             (list (_ (&abs $x) (Mopt $M:script))
                   (: $= (Choice0 ((&abs $x) (Txt "若" (&abs $x) "有定义"))
                                  ($? (Txt "否则"))))))))
   (P (B "用资源代数扩展Iris ")
      "有了这些概念, 我们就可以用一个一般的资源概念, 即单个有单位元的资源代数, 来扩展Iris. "
      "严格地说, 逻辑是用一族选定的资源代数" $M:script_i
      "来扩展的, 我们让这一族保持开放, 以便在验证具体例子需要时添加新的资源代数. "
      "我们把资源代数及其元素, 核函数, 以及元素有效这一性质, "
      "作为新的类型和新的项加入逻辑, 连同关于这些运算的所有等式. "
      "除此之外, 我们还加入幽灵名字的概念. 它们用来指称同一资源代数元素的多个不同实例, "
      "类似于堆中不同的位置用来容纳不同的值.")
   (P "于是我们用下列构造扩展逻辑"
      (MB (split16
           (Rule #f (GJd (&: $a $M:script_i)) (Txt (Corei $a) "有定义") (GJd (&: (Corei $a) $M:script_i)))
           (Rule #f (GJd (&: $a $M:script_i)) (GJd (&: (&in $a $V:script_i) $Prop)))
           (Rule #f (&in $gamma $GhostName) (GJd (&: $a $M:script_i)) (GJd (&: (OwnT $a $gamma) $Prop)))))
      "前两个不言自明, 它们把资源代数的概念内化到逻辑中, 即它们使我们能够在逻辑中对资源代数的元素进行推理. "
      "最后一条规则引入了一个新构造, 即" (Em "幽灵所有权断言") (OwnT $a $gamma)
      ", 当资源代数" $M:script_i "可以从上下文中看清时, 我们把它写成" (Own $a $gamma)
      ". 这个断言说的是我们拥有一个名为" $gamma "的幽灵资源" $a "的实例.")
   (P "幽灵所有权断言的规则如下."
      (MB (split16
           (Rule "Own-op" (&dashvdash (&* (OwnT $a $gamma) (Own (&: $b $M:script_i) $gamma))
                                      (Own (&: (&d* $a $b) $M:script_i) $gamma)))
           (Rule "Own-valid" (&vdash (OwnT $a $gamma) (&in $a $V:script_i)))))
      "最后一条规则说明了核为什么有用, 它与持续模态相关, 是逻辑中的下面这条定律."
      (MB (Rule "Persistently-core"
                (GJd (&: $a $M:script_i)) (Txt (Corei $a) "有定义")
                (&vdash (OwnT $a $gamma) (Pers (Own (&: (Corei $a) $M:script_i) $gamma))))))
   (P (B "幽灵更新 ")
      "现在我们考虑如何更新幽灵资源. 这种能力将用来让幽灵状态随着程序的执行而演化. "
      "当幽灵状态改变时, 重要的是它要保持有效 -- Iris始终维持这样一个不变式: "
      "由所有线程的贡献组合而得的幽灵状态是良定义的且有效的, "
      "即所有线程的所有贡献都是相容的. 我们把维持这个不变式的状态改变称为"
      (Em "保框更新") ".")
   ((Definition #:id "e-8.23")
    (B "(保框更新) ")
    "对于任意以" $V:script "为有效元素集的资源代数" $M:script
    ", 我们定义一个关系, 即" (Em "保框更新") (&~> $a $B) ", 其中"
    (&in $a $M:script) ", 而" (&sube $B $V:script) "是有效元素的一个"
    (Em "非空") "子集. 它说的是: 任何与" $a "相容的元素都与" $B "中的"
    (Em "某个") "元素相容. 确切地说,"
    (MB (Rule "frame-preserving-update"
              (&iff (&~> $a $B)
                    (: $forall (&in $x $M:script) $sep
                       (&=> (&in (&d* $a $x) $V:script)
                            (: $exists (&in $b $B) $sep (&in (&d* $b $x) $V:script))))))
        ".")
    "如果" $B "是单元素集" (setE $b) ", 我们把" (&~> $a (setE $b)) "写作" (&~> $a $b) ".")
   (P "为了支持在逻辑中修改幽灵状态, 我们引入一个新的" (Em "更新模态")
      (Upd0 $P) ", 它与保框更新相关联. 更新模态的定型规则和基本公理见"
      (Ref "fig-9") ". 其直觉是: 如果从资源" $r "出发, 我们可以做一次保框更新, "
      "得到某个满足" $P "的" $r^ ", 那么" (Upd0 $P) "对" $r
      "成立. 因此更新模态" (Upd0 $P) "提供了一种方式, 让我们在逻辑内部谈论: 对我们"
      (Em "确实") "拥有的资源执行一次更新之后, 我们" (Em "可以")
      "拥有的资源.有了对" (Upd0 $P) "的这一直觉性的读法, " (Ref "fig-9")
      "中的定律应当是合理的. 例如, 公理" (RN "upd-frame") "成立, 因为如果" $r "满足"
      (&* $P (Upd0 $Q)) ", 那么" $r "可以拆分成" $r_1 "和" $r_2 ", 其中" $r_1 "在"
      $P "中而" $r_2 "在" (Upd0 $Q) "中, 后者意味着" $r_2
      "可以以保框的方式被更新为" $Q "中的某个" (_ $r^ $2) ", 即"
      (&~> $r_2 (_ $r^ $2)) ". 但这样也就有"
      (&~> (&= $r (@ (&d* $r_1 $r_2))) (@ (&d* $r_1 (_ $r^ $2))))
      ", 从而" (&in $r (Upd0 (@ (&* $P $Q)))) ".")
   ((Figure* #:id "fig-9")
    "更新模态的定律."
    (MB (Rules
         (list (Rule #f (GJd (&: $P $Prop)) (GJd (&: (Upd0 $P) $Prop)))
               (Rule "upd-mono" (&vdash $P $Q) (&vdash (Upd0 $P) (Upd0 $Q)))
               (Rule "upd-intro" (&vdash $P (Upd0 $P)))
               (Rule "upd-idemp" (&vdash (Upd0 (Upd0 $P)) (Upd0 $P)))
               (Rule "upd-frame" (&vdash (&* $P (Upd0 $Q)) (Upd0 (@ (&* $P $Q)))))))))
   ((Exercise #:id "e-8.24")
    "证明下列导出规则."
    (Ol (Li (MB (Rule #f (&vdash $P_1 $Q_1) (&vdash $P_2 (Upd0 $Q_2))
                      (&vdash (&* $P_1 $P_2) (Upd0 (@ (&* $Q_1 $Q_2)))))))
        (Li (MB (Rule "upd-sep" (&vdash $P_1 (Upd0 $Q_1)) (&vdash $P_2 (Upd0 $Q_2))
                      (&vdash (&* $P_1 $P_2) (Upd0 (@ (&* $Q_1 $Q_2)))))))
        (Li (MB (Rule "upd-bind" (&vdash $P_2 (Upd0 $Q)) (&vdash (&* $P_1 $Q) (Upd0 $R))
                      (&vdash (&* $P_1 $P_2) (Upd0 $R)))))))
   ((Remark #:id "e-8.25")
    "注意, 规则" (RN "upd-bind") "是一种bind规则或let规则. 事实上, 把规则"
    (RN "upd-bind") "与类ML语言中let构造的定型规则作比较也许会有启发"
    (MB (Rule #f (GJd (&: $e_1 $tau)) (GJd (&: $x $tau) (&: $e_2 $sigma))
              (GJd (&: (Let $x $e_1 $e_2) $sigma))))
    "区别在于, 由于使用了分离合取, 我们需要把证明" (Upd0 $Q)
    "所需的资源与证明" (Upd0 $R) "所需的资源分开. 因此在证明" (Upd0 $R)
    "时我们不能再使用" $P_2 ". 相反, " (RN "upd-bind")
    "与带有仿射或线性类型系统的语言中的let规则非常接近."
    (P "下面的练习表明, 如果向逻辑中加入一条更标准的类let规则, "
       "那么更新模态就会变得弱得多."))
   ((Exercise #:id "e-8.26")
    "证明如果把规则"
    (MB (Rule #f (&vdash $P (Upd0 $Q)) (&vdash (&* $P $Q) (Upd0 $R)) (&vdash $P (Upd0 $R))))
    "加入逻辑, 那么对任意" $R ", 下面的规则都是可导出的."
    (MB (Rule #f (&vdash (&* $P $P) $False) (&vdash $P (Upd0 $R))))
    "特别地, 对于满足" (&vdash (&* $P $P) $False) "的" $P ", 有"
    (&vdash $P (Upd0 $False)) ".")
   (P "更新模态使我们能够分配和更新幽灵资源, 如下列规则所说明的."
      (MB (split16
           (Rule "Ghost-alloc" (&in $a $V:script)
                 (&vdash $True (Upd0 (: $exists $gamma $. (Own $a $gamma)))))
           (Rule "Ghost-update" (&~> $a $b)
                 (&vdash (Own $a $gamma) (Upd0 (Own $b $gamma)))))))
   (P "最后, 我们把更新模态与Hoare三元组联系起来. 其想法是: "
      "幽灵状态是在证明过程中用来记录辅助事实的抽象状态. "
      "因此我们应当能够在Hoare三元组的前条件和后条件中更新幽灵状态, "
      "因为程序能否安全运行以及它的返回值, 只取决于物理状态.")
   (P "做到这一点的一种统一方式是推广推论规则" (RN "Ht-csq")
      ". 我们首先把" (Em "视图转移") (&vs $P $Q) "定义为"
      (MB (&= (&vs $P $Q) (Pers (@ (&=> $P (Upd0 $Q))))))
      "于是推广后的推论规则为"
      (MB (Rule "Ht-csq-vs"
                (Txt $S "是持续的")
                (&vdash $S (&vs $P $P^))
                (&vdash $S (Ht $P^ $e $v $Q^))
                (&vdash $S (: $forall $u $. (&vs (Subst $Q^ $u $v) (Subst $Q $u $v))))
                (&vdash $S (Ht $P $e $v $Q)))))
   ((Exercise #:id "e-8.27")
    "由刚才引入的推论规则导出之前的推论规则.")
   ((Exercise #:id "e-8.28")
    "导出下列规则."
    (Ul (Li (MB (Rule #f (&in $a $V:script)
                      (&vdash $P (Upd0 (pare (&* (pare (: $exists $gamma $. (Own $a $gamma))) $P)))))))
        (Li (MB (Rule #f (&in $a $V:script)
                      (: $vdash (&vs $P (&* (pare (: $exists $gamma $. (Own $a $gamma))) $P)))))))
    (P "特别地, 对所有有效的" $a ", 我们有"
       (&vs $True (: $exists $gamma $. (Own $a $gamma)))
       ", 并且如果" (&~> $a $b) ", 那么" (&vs (Own $a $gamma) (Own $b $gamma)) "."))
   ((Exercise #:id "e-8.29")
    "对" (Ref "e-8.16") "中的资源代数, 导出上一节中所用的关于开始令牌和完成令牌的其余规则. 即证明规则"
    (RN "Ht-token-update-post") ", " (RN "Ht-token-update-pre") "和"
    (RN "Ht-token-alloc") ".")
   ((Exercise #:id "e-8.30")
    (B "(在后条件中分配不变式) ")
    "我们经常需要在后条件中分配一个不变式, 这时使用下面的可导出规则."
    (MB (Rule "Ht-inv-alloc-post"
              (Txt $E:script "无穷")
              (&vdash $S (HtE $P_2 $e $v $Q))
              (&vdash $S (_ (Ht0 (&* (@ (Later $P_1)) $P_2) $e
                                 (: $v $. (&conj $Q (: $exists (&in $iota $E:script) $. (Inv $P_1 $iota)))))
                            $E:script))))
    "利用" (RN "Ht-inv-alloc") ", 不变式是持续的这一事实, 以及上面引入的推广后的推论规则, 导出这条规则.")
   ((Example #:id "e-8.31")
    "在这个例子中, 我们展示如何利用资源代数进行稍微复杂一些的推理, 来证明并行递增例子中的规约 (14). "
    "我们将使用两个资源代数: " (Ref "e-8.17") "中定义的分数资源代数, 以及在"
    (Ref "e-8.16") "中定义, 在" (Ref "e-8.7") "中演示过的, 编码具有状态S和F的迁移系统的资源代数."
    (P "证明的过程与" (Ref "e-8.7") "中的证明类似, 只是不变式不同. 我们将要使用的不变式是"
       (MB (Tab "right left"
                (list (&= $I3 "") (&disj (&* (&\|-> $ell $n) (G1 $S:tok)) $))
                (list "" (&disj (&* (&\|-> $ell (@ (&+ $n $1))) (G1 $F:tok) (G2 $half)) $))
                (list "" (&* (&\|-> $ell (@ (&+ $n $2))) (G1 $F:tok) (G2 $1))))))
    (P "也就是说, 我们实质上是在编码一个具有三个状态的迁移系统. 令牌F和S用来区分初始状态与其余状态, "
       "而分数" $half "和" $1 "可以看作从初始状态到达当前状态所需付出的代价. 我们可以把它描绘如下"
       (Center
        `(svg ((width "440") (height "80") (viewBox "0 0 440 80"))
              (defs () (marker ((id "arr-sf3") (markerWidth "10") (markerHeight "10") (refX "9") (refY "5")
                                (orient "auto"))
                               (path ((d "M 0 0 L 10 5 L 0 10") (fill "none") (stroke "black")))))
              (circle ((cx "40") (cy "45") (r "28") (fill "none") (stroke "black")))
              ,(fo 40 45 56 30 (tu0 $S:tok $0))
              (circle ((cx "220") (cy "45") (r "32") (fill "none") (stroke "black")))
              ,(fo 220 45 60 40 (pare (&cm $F:tok $half)))
              (circle ((cx "400") (cy "45") (r "28") (fill "none") (stroke "black")))
              ,(fo 400 45 56 30 (tu0 $F:tok $1))
              (line ((x1 "68") (y1 "45") (x2 "187") (y2 "45") (stroke "black") (marker-end "url(#arr-sf3)")))
              (line ((x1 "253") (y1 "45") (x2 "371") (y2 "45") (stroke "black") (marker-end "url(#arr-sf3)")))
              ,(fo 128 22 30 36 $half)
              ,(fo 312 22 30 36 $half))))
    (P "迁移上的资源也可以看作来自环境. 为了从一个状态迁移到另一个状态, 环境必须放弃"
       (G2 $half) "的所有权, 并把它转移给不变式.")
    (P "有了这个不变式, 让我们着手证明规约"
       (MB (Ht (&\|-> $ell $n) (Seq (@ (Par $e $e)) (Deref $ell)) $v
               (&disj (&= $v (&+ $n $1)) (&= $v (&+ $n $2)))) "."))
    (P "我们从分配两份幽灵状态开始. 利用规则" (RN "Ghost-alloc")
       "以及推广后的推论规则, 我们对某个" $gamma_1 "和" $gamma_2 "分配"
       (G1 $S:tok) "和" (G2 $1) ". 因此我们需要证明"
       (MB (Ht0 (&* (G1 $S:tok) (G2 $1) (&\|-> $ell $n)) (Seq (@ (Par $e $e)) (Deref $ell))
                (Bind $v (&disj (&= $v (&+ $n $1)) (&= $v (&+ $n $2))))) "."))
    (P "利用不变式分配规则, 我们通过把"
       (MB (&* (G1 $S:tok) (&\|-> $ell $n)))
       "转移到不变式中来分配不变式, 这意味着我们需要对某个" $iota "证明"
       (MB (&vdash (Inv $I3 $iota)
                   (Ht0 (G2 $1) (Seq (@ (Par $e $e)) (Deref $ell))
                        (Bind $v (&disj (&= $v (&+ $n $1)) (&= $v (&+ $n $2))))))))
    (P "现在, 利用规则" (RN "Ht-seq") "我们分别验证两个部分, 即证明下面两个三元组"
       (MB (Lines (&vdash (Inv $I3 $iota) (Ht0 (G2 $1) (@ (Par $e $e)) (Bind $blank (G1 $F:tok))))
                  (: (&vdash (Inv $I3 $iota)
                             (Ht0 (G1 $F:tok) (Deref $ell)
                                  (Bind $v (&disj (&= $v (&+ $n $1)) (&= $v (&+ $n $2))))))
                     "."))))
    (P "第二个三元组的证明与" (Ref "e-8.7") "中的完全类似, 所以这里略去. 为了证明第一个三元组, "
       "我们首先使用规则" (RN "Own-op") "得到"
       (MB (&iff (G2 $1) (&* (G2 $half) (G2 $half))))
       "以及"
       (MB (&iff (G1 $F:tok) (&* (G1 $F:tok) (G1 $F:tok))))
       "因此第一个三元组等价于"
       (MB (&vdash (Inv $I3 $iota)
                   (Ht0 (&* (G2 $half) (G2 $half)) (@ (Par $e $e))
                        (Bind $blank (&* (G1 $F:tok) (G1 $F:tok))))))
       "这意味着我们可以使用并行复合规则" (RN "Ht-par") ", 于是需要证明"
       (MB (&vdash (Inv $I3 $iota) (Ht0 (G2 $half) $e (Bind $blank (G1 $F:tok)))) "."))
    (P "回忆一下, " $e "是程序" $incr ". 利用规则" (RN "Ht-bind")
       ", 我们证明下面两个蕴涵."
       (MBL "(19)" (&vdash (Inv $I3 $iota)
                           (Ht0 (G2 $half) (Deref $ell)
                                (Bind $v (&* (pare (&disj (&= $v $n) (&* (&= $v (@ (&+ $n $1))) (G1 $F:tok))))
                                             (G2 $half))))))
       (MBL "(20)" (&vdash (Inv $I3 $iota)
                           (: $forall $v $.
                              (Ht0 (&* (pare (&disj (&= $v $n) (&* (&= $v (@ (&+ $n $1))) (G1 $F:tok))))
                                       (G2 $half))
                                   (Store $ell (&+ $v $1))
                                   (Bind $blank (G1 $F:tok)))))))
    (P "注意我们选择在读到" (&+ $n $1) "的情形下在后条件中加入的" (G1 $F:tok) "令牌. 与"
       (Ref "e-8.7") "中一样, 这对证明第二个三元组是必不可少的: 由于" (G1 $F:tok)
       "是可复制的, 这使我们能够" (Em "记住") "不变式已经不再处于初始状态. 然后, 在存储时, "
       "我们就可以排除这样一种不可能的情形: 我们存储" (&+ $n $2) " (从而必定读到了"
       (&+ $n $1) "), 而不变式却仍处于初始状态" (G1 $S:tok)
       " (在这种情形下我们将无法重新建立不变式, 因为我们只有一份" (G2 $half)
       "分数). 由于在这种情形下我们同时拥有S和F令牌 (它们不相容), 我们将能够得出矛盾.")
    (P "我们首先证明 (19), 从打开不变式" $I3 "开始. 于是我们在前条件中得到"
       (MB (&* (Later (pare (&disj (&* (&\|-> $ell $n) (G1 $S:tok))
                                   (&* (&\|-> $ell (@ (&+ $n $1))) (G1 $F:tok) (G2 $half))
                                   (&* (&\|-> $ell (@ (&+ $n $2))) (G1 $F:tok) (G2 $1)))))
               (G2 $half)))
       "利用逻辑的分配律以及" (RN "Own-op") ", 它化简为"
       (MB (Lines (&disj (&* (Later (pare (&* (&\|-> $ell $n) (G1 $S:tok)))) (G2 $half)) $)
                  (&disj (&* (Later (pare (&* (&\|-> $ell (@ (&+ $n $1))) (G1 $F:tok) (G2 $half)))) (G2 $half)) $)
                  (Later (pare (&* (&\|-> $ell (@ (&+ $n $2))) (G1 $F:tok) (G2 (Frac $3 $2))))))))
    (P "由" (RN "Own-valid") "以及唯一有效的分数是不大于" $1
       "的那些这一事实, 最后一个析取项等价于" (Later $False)
       ". 利用析取规则" (RN "Ht-disj") ", 我们需要再证明三个三元组, 它们的后条件都是"
       (MB (&* (pare (&disj (&= $v $n) (&* (&= $v (@ (&+ $n $1))) (G1 $F:tok))))
               (G2 $half) (Later $I3)))
       "前条件则分别对应于上面的三个析取项. 最后一个最容易, 直接由" (RN "Ht-later-false")
       "得出. 前两个我们留作练习, 因为它们是我们已经见过多次的规则的直接应用."))
   ((Exercise #:id "e-8.32")
    "证明下面两个三元组."
    (MB (Lines
         (Ht0 (&* (Later (pare (&* (&\|-> $ell $n) (G1 $S:tok)))) (G2 $half))
              (Deref $ell)
              (Bind $v (&* (pare (&disj (&= $v $n) (&* (&= $v (@ (&+ $n $1))) (G1 $F:tok))))
                           (G2 $half) (Later $I3))))
         (Ht0 (&* (Later (pare (&* (&\|-> $ell (@ (&+ $n $1))) (G1 $F:tok) (G2 $half)))) (G2 $half))
              (Deref $ell)
              (Bind $v (&* (pare (&disj (&= $v $n) (&* (&= $v (@ (&+ $n $1))) (G1 $F:tok))))
                           (G2 $half) (Later $I3)))))))
   (P "现在让我们转而证明规约 (20). 利用" $forall "引入规则, " $* "对"
      $disj "的分配律以及" (RN "Ht-disj") ", 这意味着要证明两个规约."
      (MBL "(21)" (&vdash (Inv $I3 $iota)
                          (Ht0 (&* (&= $v $n) (G2 $half)) (Store $ell (&+ $v $1)) (Bind $blank (G1 $F:tok)))))
      (MBL "(22)" (&vdash (Inv $I3 $iota)
                          (Ht0 (&* (&= $v (@ (&+ $n $1))) (G1 $F:tok) (G2 $half))
                               (Store $ell (&+ $v $1)) (Bind $blank (G1 $F:tok)))))
      "我们证明第一个, 第二个留作练习. 利用" (RN "Ht-persistently")
      "和普通的等式推理, 第一个三元组等价于"
      (MB (&vdash (Inv $I3 $iota) (Ht0 (G2 $half) (Store $ell (&+ $n $1)) (Bind $blank (G1 $F:tok))))))
   (P "严格地说, 我们首先需要用bind规则把" (&+ $n $1)
      "计算为一个值, 但这完全是直接的, 所以我们就假定已经这样做了. "
      "然后我们打开不变式, 化简之后, 在前条件中得到"
      (MB (&disj (Later (pare (&* (&\|-> $ell $n) (G1 $S:tok) (G2 $half))))
                 (Later (pare (&* (&\|-> $ell (@ (&+ $n $1))) (G1 $F:tok) (G2 $1))))
                 (Later (pare (&* (&\|-> $ell (@ (&+ $n $2))) (G1 $F:tok) (G2 (Frac $3 $2)))))))
      "和之前一样, 最后一个析取项等价于" (Later $False) ", 相应的三元组由"
      (RN "Ht-later-false") "得出. 因此, 利用" (RN "Ht-disj") ", 我们需要证明下面两个规约."
      (MBL "(23)" (Ht0 (Later (pare (&* (&\|-> $ell $n) (G1 $S:tok) (G2 $half))))
                       (Store $ell (&+ $n $1))
                       (Bind $blank (&* (G1 $F:tok) (Later $I3)))))
      (MBL "(24)" (Ht0 (Later (pare (&* (&\|-> $ell (@ (&+ $n $1))) (G1 $F:tok) (G2 $1))))
                       (Store $ell (&+ $n $1))
                       (Bind $blank (&* (G1 $F:tok) (Later $I3))))))
   (P "我们证明第一个, 第二个留作练习. 我们采用前向推理, 先使用"
      (RN "Ht-load") "和" (RN "Ht-frame-atomic") "得到"
      (MBL "(25)" (Ht0 (Later (pare (&* (&\|-> $ell $n) (G1 $S:tok) (G2 $half))))
                       (Store $ell (&+ $n $1))
                       (Bind $blank (&* (&\|-> $ell (&+ $n $1)) (G1 $S:tok) (G2 $half)))))
      "然后我们利用" (&~> $S:tok $F:tok) "这一事实, 连同规则" (RN "Ghost-update")
      "和" (RN "upd-frame") ", 得到"
      (MB (&vs (pare (&* (&\|-> $ell (&+ $n $1)) (G1 $S:tok) (G2 $half)))
               (pare (&* (&\|-> $ell (&+ $n $1)) (G1 $F:tok) (G2 $half)))))
      "此外, " (&= $F:tok (&d* $F:tok $F:tok)) ", 因而" (RN "Own-op") "给出"
      (&vs (G1 $F:tok) (pare (&* (G1 $F:tok) (G1 $F:tok)))) ", 合起来我们就有"
      (MB (&vs (pare (&* (&\|-> $ell (&+ $n $1)) (G1 $S:tok) (G2 $half)))
               (: (pare (&* (&\|-> $ell (&+ $n $1)) (G1 $F:tok) (G1 $F:tok) (G2 $half))) ".")))
      "显然" (&vs (&* (&\|-> $ell (&+ $n $1)) (G1 $F:tok) (G2 $half)) (Later $I3))
      ", 从而我们有"
      (MB (&vs (pare (&* (&\|-> $ell (&+ $n $1)) (G1 $S:tok) (G2 $half)))
               (pare (&* (G1 $F:tok) (Later $I3)))))
      "于是最终, 由 (推广后的) 推论规则, 我们由 (25) 得到了 (23), 正如所需.")
   ((Exercise #:id "e-8.33")
    "按照上面演示的类似推理, 证明规约 (24) 和 (22).")
   (P "这个证明有些复杂, 与之前的例子 (特别是" (Ref "e-8.7")
      ") 相比, 关键的新要点也许读者不容易看出. 这个例子中新的推理方式的关键在于对分数"
      $half "的使用, 以及我们如何把它从一个线程的所有权转移到不变式的所有权. "
      "从技术上看, 这一点可以从下面的事实中看出: 如果在读取" (Deref $ell)
      "时不变式处于状态" (&* (&\|-> $ell $n) (G1 $S:tok)) ", 那么写入之后它处于状态"
      (&* (&\|-> $ell (@ (&+ $n $1))) (G1 $F:tok) (Red (G2 $half)))
      ". 类似地, 如果读取时不变式处于状态"
      (&* (&\|-> $ell (@ (&+ $n $1))) (G1 $F:tok) (Red (G2 $half)))
      ", 那么写入之后它处于状态"
      (&* (&\|-> $ell (@ (&+ $n $2))) (G1 $F:tok) (Red (G2 $1)))
      ". 最后, 我们利用了线程一开始拥有" (G2 $half)
      "这一事实, 来排除我们在写入之前已经读到值" (&+ $n $2)
      "的可能性, 即排除不变式处于状态"
      (&* (&\|-> $ell (@ (&+ $n $2))) (G1 $F:tok) (Red (G2 $1))) "的可能性.")
   ((Exercise #:id "e-8.34")
    "对于与上一个例子中相同的程序" $e ", 定义一个不变式, 使你能够证明下面的规约"
    (MB (Ht (&\|-> $ell $n) (Seq (@ (Par (@ (Par $e $e)) $e)) (Deref $ell)) $v
            (&disj (&= $v (&+ $n $1)) (&= $v (&+ $n $2)) (&= $v (&+ $n $3)))) "."))
   ((Example #:id "e-8.35")
    "这个例子是并行递增例子" (Ref "e-8.31") "的推广. 我们将证明的规约不是针对固定数目的线程, "
    "而是针对任意数目的线程向一个位置做加法. 我们还把它推广为每个线程可以加任意的数, 而不只是"
    $1 ". 这会更有意思一些, 因为该位置上可能的结果值不只是"
    (&cm (&+ $n $1) (&+ $n $2) $..h (&+ $n $k))
    ", 而是这些线程所加的数的任意组合. 我们将会看到, 这使我们无法使用与上一个例子相同的推理. "
    "相反, 我们给出另一种组合追踪状态的资源代数 (多个S-F实例) 的方法, "
    "它同时也是不用分数资源代数来证明" (Ref "e-8.31") "的规约的另一种方法."
    (P "这个例子的另一个新的方面是, 我们给出一个归纳构造的程序的规约, "
       "即由任意多个嵌套线程组成的程序. 我们将在证明中看到, "
       "在拥有关于这些线程的不变式的同时对线程列表做归纳, 并不是平凡的.")
    (P "对于要加上数" (&cm $a_1 $..h $a_k) "的" $k "个线程, 程序和规约如下:"
       (MBL "(26)" (Ht (&\|-> $ell $n) (Seq $nested (Deref $ell)) $v $post26))
       "其中" (&= $e_i (Store $ell (&+ (Deref $ell) $a_i))) ".")
    (P "证明的结构与" (Ref "e-8.31") "中的相同: 我们将有一个管理位置" $ell
       "的不变式, 它可以处于不同的状态, 在逻辑上表示哪些线程已经做出了贡献. "
       "人们也许以为我们可以像两个线程的例子那样用分数来进行, 只不过不是用分数"
       $half ", 而是每个线程得到与其贡献相对应的分数, 即线程" $j "得到"
       (Frac $a_j (: (_ $sum (&= $i (&cm $1 $..h $k))) $a_i))
       ", 而收集到不变式中的分数将表示加到该位置上的量. 然而这行不通, "
       "因为例如我们将无法区分加上一个" $a_i "与两次加上" (Frac $a_i $2)
       ". 这将允许表示现实中不可能出现的和.")
    (P "幸运的是, 事实证明问题要简单得多, 我们甚至不需要分数. "
       "我们真正想追踪的是一个线程是否已经做出了贡献, 以排除一个线程的数被贡献两次的可能性. "
       "这可以用" (Ref "e-8.16") "中具有状态S和F的二状态迁移系统来实现, "
       "我们在之前的并行递增证明中也用过它. 我们将简单地使用这个资源代数的" $k
       "个实例, 每个线程一个. 我们用幽灵名字" (&= $gammabar (&cm $gamma_1 $..h $gamma_k))
       "来区分它们. 此外, 我们将 -- 与之前一样 -- 使用同一个迁移系统来编码执行的全局状态, "
       "即我们处于开始状态S还是终止状态F. 这个实例由幽灵名字" $gamma
       "表示. 根据这一想法, 我们的不变式如下:"
       (MB (&= $Ib (&disj (&* (&\|-> $ell $n) $Sg)
                          (: $exists (&sube $A $1..k) $sep (&!= $A $empty) $conj
                             (&* (&\|-> $ell (&+ $n (Sum $A)))
                                 (BigSep (&in $i $A) (Own $F:tok $gamma_i))
                                 $Fg))))))
    (P "不变式可以处于两个状态. 第一个状态由令牌" $Sg
       "表示, 与只有两个线程的例子中相同: 该位置上的值没有改变, 因为还没有线程写入该位置. "
       "第二个状态由令牌" $Fg "表示, 它表示程序所有可能的终止状态, "
       "即所有线程都已执行完毕, 因而至少有一个线程的贡献必定已经加到了" $ell
       "上. 对于每个其数包含在和中的线程, 我们另外还有线程特有的终止状态令牌"
       (Own $F:tok $gamma_i) ". 这使我们能够排除这样一种不可能的情形: "
       "一个线程在做出贡献时, 它的数已经是和的一部分了.")
    (P "现在让我们展示如何利用这个不变式证明规约 (26). 我们从分配幽灵状态开始: 全局的"
       $Sg "令牌和线程特有的" (Own $S:tok $gamma_i) "令牌. 于是需要证明的规约是"
       (MB (Lines (cur0 (&* (&\|-> $ell $n) $Sg (BigSep (&in $i $1..k) (Own $S:tok $gamma_i))))
                  (Ind 1 (Seq $nested (Deref $ell)))
                  (cur0 (Bind $v $post26))))
       "这使我们能够在开始状态中分配不变式, 剩下要证明的是"
       (MB (&vdash (Inv $Ib $iota)
                   (Lines (cur0 (BigSep (&in $i $1..k) (Own $S:tok $gamma_i)))
                          (Ind 1 (Seq $nested (Deref $ell)))
                          (cur0 (Bind $v $post26))))))
    (P "和往常一样, 我们使用顺序复合规则来证明两个三元组:"
       (MBL "(27)" (&vdash (Inv $Ib $iota)
                           (Ht0 (BigSep (&in $i $1..k) (Own $S:tok $gamma_i)) $nested (Bind $blank $Fg))))
       (MBL "(28)" (&vdash (Inv $Ib $iota) (Ht0 $Fg (Deref $ell) (Bind $v $post26))))
       "按照与" (Ref "e-8.7") "和" (Ref "e-8.31")
       "中相同的模式, 对于程序的并行部分的后条件, 我们选择" $Fg
       "令牌的所有权. 这足以在第二个三元组中读取该位置时得到我们最终的后条件, "
       "因为这个令牌蕴涵不变式必定处于终止状态. 这一部分与之前的证明完全类似, "
       "所以我们把证明 (28) 留作练习.")
    (P "为了证明主要部分 (27), 我们需要单个线程的规约, 然后可以把它们组合起来证明整个程序:"
       (MBL "(29)" (&vdash (Inv $Ib $iota) (Ht0 (Own $S:tok $gamma_i) $e_i (Bind $blank $Fg))))
       "也就是说, 给定不变式和线程特有的" (Own $S:tok $gamma_i) "令牌, 执行" $e_i
       "之后, 我们将拥有全局的" $Fg "令牌. 这个令牌 -- 从不变式的终止状态中获得 -- "
       "表示这样一个事实: 执行任意一个线程之后, 存储在" $ell
       "中的值是一个可能的最终值. 注意这里我们不需要" (Own $F:tok $gamma_i)
       "令牌; 它们只在不变式中使用.")
    (P "有了这个规约, 证明 (27) 似乎是平凡的: 我们反复使用" (RN "Ht-par")
       ", 最终会得到" $k "个" $Fg "令牌, 其中一个就足以满足所需的后条件. "
       "然而要注意, 形式上我们必须对线程的数目" $k "使用归纳来证明这一点. "
       "直接这样做是行不通的, 因为" $k "也出现在不变式中, 即出现在幽灵名字的列表"
       (&= $gammabar (&cm $gamma_1 $..h $gamma_k))
       "中. 这意味着归纳假设将使用一个不同的不变式 (对于线程"
       (&cm $1 $..h (&- $k $1)) "), 从而" (RN "Ht-par")
       "规则的两个前提的蕴涵左边将会不同, 我们就会卡住. 解决办法是保持关于"
       (Em "所有") "线程的列表的不变式, 同时对尚未考虑的线程列表的一个后缀做归纳 "
       "(对于这些线程, 必定有一个" (Own $S:tok $gamma_i)
       "令牌, 而一开始这些线程恰好是所有的线程). 注意, " (RN "Ht-par")
       "规则允许我们按任意顺序考虑 (证明) 线程. 直觉上我们之所以可以这样做, "
       "是因为不变式中关于某些线程的命题对所有线程也成立 "
       "(如果结果值是来自" (Em "某些") "线程的子集的贡献之和, 那么它也是来自"
       (Em "所有") "线程的子集的贡献之和). 从技术上讲, 这之所以行得通, "
       "是因为单个线程的规约 (29) 及其证明只谈论这单个线程, 与其他线程无关. "
       "形式上, 我们不证明 (27), 而是对任意" (&<= $q $k) "证明下面的三元组:"
       (MBL "(30)" (&vdash (Inv $Ib $iota)
                           (Ht0 (BigSep (&in $i $1..q) (Own $S:tok $gamma_i)) $nestedq (Bind $blank $Fg)))))
    (P "于是归纳就是直接的了. 基本情形" (&= $q $1) "恰好是" (&= $i $1)
       "时的规约 (29). 在归纳情形中, 归纳假设给出" (&- $q $1) "时的规约 (30), 而关于"
       (_ $e $q) "的规约仍然是 (29) (取" (&= $i $q) "), 于是我们可以使用"
       (RN "Ht-par") "规则得到 (30), 只是后条件是" (&* $Fg $Fg)
       ", 我们利用" (RN "Ht-csq") "把它化简为" $Fg ". 对于" (&= $q $k)
       ", 我们便由 (30) 得到了 (27).")
    (P "最后我们来证明最关键的部分, 即利用不变式证明单个线程的规约 (29). 回忆一下, 线程"
       $e_j "是程序" (Store $ell (&+ (Deref $ell) $a_j)) ". 利用" (RN "Ht-bind")
       "规则, 我们证明下面两个蕴涵:"
       (MBL "(31)" (&vdash (Inv $Ib $iota)
                           (Lines (cur0 (Own $S:tok $gamma_j))
                                  (Ind 1 (Deref $ell))
                                  (cur0 (Bind $v (&* (Own $S:tok $gamma_j)
                                                     (pare (&disj (&= $v $n)
                                                                  (: $exists (&sube $A (&setminus $1..k (setE $j))) $sep
                                                                     (&!= $A $empty) $conj
                                                                     (&* (&= $v (&+ $n (Sum $A)))
                                                                                       (BigSep (&in $i $A) (Own $F:tok $gamma_i)) $Fg))))))))))
       (MBL "(32)" (&vdash (Inv $Ib $iota)
                           (: $forall $v $.
                              (Lines (cur0 (&* (Own $S:tok $gamma_j)
                                               (pare (&disj (&= $v $n)
                                                            (: $exists (&sube $A (&setminus $1..k (setE $j))) $sep
                                                               (&!= $A $empty) $conj
                                                               (&* (&= $v (&+ $n (Sum $A)))
                                                                                 (BigSep (&in $i $A) (Own $F:tok $gamma_i)) $Fg))))))
                                     (Ind 1 (Store $ell (&+ $v $a_j)))
                                     (cur0 (Bind $blank $Fg)))))))
    (P "其想法是: 如果我们读到的值包含了来自某些线程的贡献, "
       "我们就要记住不变式处于相应的状态. 这在 (31) 中是通过令牌" $Fg "以及对所有贡献"
       $a_i "包含在所读到的值中的" $i "的令牌" (Own $F:tok $gamma_i)
       "来做到的. 此外, 同样重要的是要包含这样一个事实: " $a_j
       "不是所读到的和的一部分, 这一点不可能不成立, 因为当前线程还没有写入. "
       "我们将看到, 这在 (32) 的证明中是需要的. 为了证明 (31), 我们打开不变式"
       $Ib ", 在前条件中得到两个析取项. 利用" (RN "Ht-disj")
       "规则, 我们需要证明两个三元组:"
       (MB (Lines (cur0 (&* (Own $S:tok $gamma_j) (Later (@ (&* (&\|-> $ell $n) $Sg)))))
                  (Ind 1 (Deref $ell))
                  (cur0 (Bind $v (&* (Own $S:tok $gamma_j)
                                     (pare (&disj (&= $v $n)
                                                  (: $exists (&sube $A (&setminus $1..k (setE $j))) $sep
                                                     (&!= $A $empty) $conj
                                                     (&* (&= $v (&+ $n (Sum $A)))
                                                                       (BigSep (&in $i $A) (Own $F:tok $gamma_i)) $Fg))))
                                     (Later $Ib))))))
       (MB (Lines (cur0 (&* (Own $S:tok $gamma_j)
                            (Later (pare (: $exists (&sube $A $1..k) $sep (&!= $A $empty) $conj
                                            (&* (&\|-> $ell (&+ $n (Sum $A)))
                                                (BigSep (&in $i $A) (Own $F:tok $gamma_i))
                                                $Fg))))))
                  (Ind 1 (Deref $ell))
                  (cur0 (Bind $v (&* (Own $S:tok $gamma_j)
                                     (pare (&disj (&= $v $n)
                                                  (: $exists (&sube $A (&setminus $1..k (setE $j))) $sep
                                                     (&!= $A $empty) $conj
                                                     (&* (&= $v (&+ $n (Sum $A)))
                                                                       (BigSep (&in $i $A) (Own $F:tok $gamma_i)) $Fg))))
                                     (Later $Ib))))))
       " {译注: 原文这两个三元组后条件中的" (BigSep (&in $i $A) (Own $F:tok $gamma_i))
       "写作" (BigSep (&in $i $A) (Own $F:tok $gamma_j)) ", 应为笔误.} "
       "第一个三元组很容易得到: 通过" (RN "Ht-csq")
       "选取后条件中左边的析取项以及不变式的第一个状态, 然后应用" (RN "Ht-frame-atomic")
       "和" (RN "Ht-load") ". 对于第二个三元组, 我们使用" (RN "Ht-csq") ", 然后用"
       (RN "Ht-disj") "来区分前条件中" (&in $j $A) "和" (&!in $j $A)
       "两种情形. " (&!in $j $A) "的三元组与第一个三元组类似地得出 (因为这时我们有"
       (&sube $A (&setminus $1..k (setE $j))) "). 然而在这里, 我们必须通过"
       (RN "F-duplicable") "复制令牌" (Own $F:tok $gamma_j) "和" $Fg
       ", 因为我们需要一个副本用于真正的后条件 (它使我们能够" (Q "记住")
       "不变式的状态以备后用), 另一个副本用于重新建立不变式. 前条件中带有" (&in $j $A)
       "的三元组实际上表示一种不可能的情形, 正如所预期的. 我们通过把" (Own $S:tok $gamma_j)
       "令牌与" (Own $F:tok $gamma_j) "令牌 (我们拥有它, 因为假定了" (&in $j $A)
       ") 结合起来得到矛盾: 由" (RN "S-F-incompatible") ", 我们在前条件中得到"
       (Later $False) ", 由" (RN "Ht-later-false") "可知这个三元组成立. 这样我们就证明了 (31).")
    (P "我们接着证明bind规则的第二部分, 即写入部分的规约 (32). 利用规则" (RN "Ht-disj")
       ", 我们需要对" $v "的两种不同的值证明两个三元组. 对于每一种, 我们都要打开不变式, 并利用"
       (RN "Ht-disj") "证明两个三元组. 总之, 我们需要证明下面四个三元组 (其中证明不需要的部分用灰色表示):"
       (MBL "(33)" (Lines (cur0 (&* (Own $S:tok $gamma_j) (Later (@ (&* (&\|-> $ell (Gray $n)) $Sg)))))
                          (Ind 1 (Store $ell (&+ $n $a_j)))
                          (cur0 (Bind $blank (&* (Own $F:tok $gamma_j) $Fg (Later $Ib))))))
       (MBL "(34)" (Lines (cur0 (&* (Own $S:tok $gamma_j)
                                    (Later (pare (: (Gray (: $exists (&sube $A $1..k) $sep (&!= $A $empty) $conj
                                                          (&* (&\|-> $ell (&+ $n (Sum $A)))
                                                              (BigSep (&in $i $A) (Own $F:tok $gamma_i)))))
                                                 $* $Fg)))))
                          (Ind 1 (Store $ell (&+ $n $a_j)))
                          (cur0 (Bind $blank (&* (Own $F:tok $gamma_j) $Fg (Later $Ib))))))
       (MBL "(35)" (Lines (: $forall (&sube $A (&setminus $1..k (setE $j))) $sep (&!= $A $empty) $.)
                          (cur0 (&* (Own $S:tok $gamma_j) (BigSep (&in $i $A) (Own $F:tok $gamma_i)) $Fg
                                    (Later (@ (&* (&\|-> $ell (Gray $n)) $Sg)))))
                          (Ind 1 (Store $ell (&+ $n (Sum $A) $a_j)))
                          (cur0 (Bind $blank (&* (Own $F:tok $gamma_j) $Fg (Later $Ib))))))
       (MBL "(36)" (Lines (: $forall (&sube $A (&setminus $1..k (setE $j))) $sep (&!= $A $empty) $.)
                          (cur0 (&* (Own $S:tok $gamma_j) (BigSep (&in $i $A) (Own $F:tok $gamma_i)) $Fg
                                    (Later (pare (: (Gray (: $exists (&sube $A^ $1..k) $sep (&!= $A^ $empty) $conj
                                                          (&* (&\|-> $ell (&+ $n (: (_ $sum (&in $i $A^)) $a_i)))
                                                              (BigSep (&in $i $A^) (Own $F:tok $gamma_i)))))
                                                 $* $Fg)))))
                          (Ind 1 (Store $ell (&+ $n (Sum $A) $a_j)))
                          (cur0 (Bind $blank (&* (Own $F:tok $gamma_j) $Fg (Later $Ib)))))))
    (P "对每个三元组, 我们首先使用bind规则计算二元运算的值.")
    (P "前两个三元组表示从该位置读到" $n "的情形. 在第一个中, 我们在开始状态下打开不变式以便写入, "
       "而在第二个中不变式已经处于某个终止状态. 在这两个三元组中, 我们都使用"
       (RN "Ht-token-update-pre") "把前条件中的" (Own $S:tok $gamma_j) "更新为"
       (Own $F:tok $gamma_j) ", 在第一个中我们还需要把全局的" $Sg "令牌更新为" $Fg
       ", 这在第二个中是不必要的, 因为不变式已经处于相应的状态并提供了这个令牌. "
       "在两种情形下, 我们都想在" (&= $A (setE $j))
       "的终止状态中重新建立不变式. 为此, 我们通过" (RN "F-duplicable") "复制令牌"
       (Own $F:tok $gamma_j) "和" $Fg ", 通过" (RN "Ht-csq")
       "选择不变式中相应的析取项, 使用" (RN "Ht-frame-atomic") ", 然后通过"
       (RN "Ht-store") "得到这个三元组.")
    (P "第三个三元组表示一种不可能的情形: 如果我们之前从终止状态读到了一个值, "
       "那么不变式就不可能处于开始状态. 我们可以通过把不变式的" $Sg
       "令牌与我们在读取时记住的" $Fg "令牌结合起来, 在前条件中得到" (Later $False)
       ", 从而证明这个三元组.")
    (P "第四个三元组表示这样一种情形: 我们读到的值已经包含了来自其他线程的一些贡献. "
       "因此不变式必定处于某个终止状态 (我们刚刚排除了另一种情形), 但它可以是一个不同的终止状态 "
       "(由我们不使用的集合" $A^ "表示). 对于读取得到的和, 我们加上" $a_j
       ", 所以需要用集合" (&= $A^^ (&union $A (setE $j)))
       "所表示的和来重新建立不变式. 注意, 这必须是不交并, 这一点是必不可少的, "
       "否则我们会得到一个不同的和. 这就是为什么在用bind规则为 (32) 选择前条件时, 我们需要要求"
       (&!in $j $A) ". 为了证明这个三元组, 我们把当前线程的" (Own $S:tok $gamma_j)
       "更新为" (Own $F:tok $gamma_j) ". 这样我们就对所有" (&in $i $A^^) "都有了"
       (Own $F:tok $gamma_i) "令牌 (因为我们在读取时从" $A
       "中记住了它们), 这恰好是不变式所需要的. 其余部分由" (RN "Ht-csq") ", "
       (RN "Ht-frame-atomic") "和" (RN "Ht-store") "得出.")
    (P "至此我们完成了 (32) 的证明, 从而证明了我们对并行加法例子的规约.")
    (P "概括一下, 这个例子展示了我们如何利用S-F状态迁移系统资源代数的多个实例, "
       "来追踪多个线程的进展, 同时追踪全局的不变式状态. "
       "此外我们还展示了如何为任意数目的线程证明规约, 其中有一个不变式管理所有这些线程的逻辑状态."))
   ((Exercise #:id "e-8.36")
    "在" (Ref "e-8.35") "中, 我们考虑了" $k
    "个线程对一个位置的并行的, 非原子的加法. 假设我们有一个原语, "
    "它以原子的方式把一个数加到一个位置上, 那么程序的规约会如何改变? "
    "能证明这个规约的不变式会是什么样子? 提示: 看一看" (Ref "e-8.15") ".")
   ))
