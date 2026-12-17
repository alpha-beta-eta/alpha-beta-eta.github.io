#lang racket
(provide iris_ln_p8)
(require SMathML "iris_ln_defs.rkt")
;names
(define |$lambda_ref,conc| (_ $lambda (Mtext "ref,conc")))
(define $Fmrc (_ (Sf "F") (&cm $mu (It "ref") (It "conc"))))
(define $lfp (Mi "lfp"))
(define $gfp (Mi "gfp"))
(define $grd (Mi "grd"))
(define $Seq (Mi "Seq"))
(define $isList (Mi "isList"))
(define $MList (Mi "MList"))
(define $GList (Mi "GList"))
(define $IList (Mi "IList"))
(define $CoIList (Mi "CoIList"))
(define $inc (Kw "inc"))
(define $hd (Mi "hd"))
(define $xs (Mi "xs"))
(define $ls (Mi "ls"))
(define $ls^ (&prime $ls))
(define $Node (Mi "Node"))
(define $Stream (Mi "Stream"))
(define $Edge (Mi "Edge"))
(define $:: (Mo "::"))
(define $nil (bra0 $))
(define (LaterN n P) (: (^ $later n) P))
(define $twoSteps (It "twoSteps"))
;the language F_{mu,ref,conc}
(define $fold:k (Kw "fold"))
(define $unfold:k (Kw "unfold"))
(define (FoldE e) (Ap $fold:k e))
(define (Unfold e) (Ap $unfold:k e))
(define $tapp (Mo "&lowbar;"))
(define (TApp e) (split2 e $tapp))
(define (TLam e) (Ap Λ e))
(define $Types (It "Types"))
(define $refT (Sf "ref"))
(define (TRef t) (app $refT t))
(define $refTi (It "ref"))
(define $EqType (Sf "EqType"))
(define (EqType t) (app $EqType t))
(define (TJX X G e t) (: X $\| G $vdash (&: e t)))
(define (TJ G e t) (TJX Ξ G e t))
(define (MuT X t) (: $mu X $. t))
(define (AllT X t) (: $forall X $. t))
(define $tp (Mtext "tp"))
(define $->tp (_ $-> $tp))
(define $->tp* (_^ $-> $tp (Mo "*")))
(define (Cfg . x*) (tu0 (car x*) (apply &\; (cdr x*))))
(define $Safe (It "Safe"))
(define (Safe e) (app $Safe e))
(define $vecarr (Mo "&rarr;" #:attr* '((stretchy "false"))))
(define (Vec x) (^^ x $vecarr))
(define $vvec (Vec $v))
(define $vvec^ (Vec $v^))
(define $xv (Vec $x))
(define $e_1v (Vec $e_1))
(define $e_2v (Vec $e_2))
(define $ev (Vec $e))
(define $e^^ (&Prime $e))
(define $cdotc (Mi "&middot;"))
(define (Lab l x)
  (Mtable #:attr* '((columnalign "left") (rowspacing "0.1em"))
          (Mtr (Mtd (label-of l)))
          (Mtr (Mtd x))))
;semantic interpretation
(define (Sem jd sub [sup #f])
  (if sup (_^ (&db0 jd) sub sup) (_ (&db0 jd) sub)))
(define (SV t [d Δ] [X Ξ]) (Sem (&vdash X t) d))
(define (SE t [d Δ] [X Ξ]) (Sem (&vdash X t) d $E:script))
(define (SG G [d Δ] [X Ξ]) (Sem (&vdash X G) d $G:script))
(define $DXP (&cm Δ (&\|-> $X Ψ)))
(define $XiX (&cm Ξ $X))
(define $persistent (Sf "persistent"))
(define (Persistent x) (app $persistent x))
(define (WpQ e Q) (split2 $wp e (cur0 Q)))
(define (WpEQ e Q) (split2 (_ $wp $E:script) e (cur0 Q)))
(define $evx (Subst $e $vvec $xv))
(define $NL (: $N:script $. $ell))
(define $refinv (Inv (∃ $w (&* (&\|-> $ell $w) (app (SV $tau) $w))) $NL))
(define $refpost (Bind $x (∃ $ell (&conj (&= $x $ell) $refinv))))
(define $recf (Rec $f $x $evx))
(define (SubstM e v* x*) (: e (bra0 (&/ (apply &cm v*) (apply &cm x*)))))
;binary model
(define $bul (Mo "&#x25CF;" #:attr* '((rspace "0"))))
(define $cir (Mo "&#x25CB;" #:attr* '((rspace "0"))))
(define $res (Mi "res"))
(define $fpfnOf (Mi "fpfnOf"))
(define $SpecConf (Mi "SpecConf"))
(define $SpecCtx (Mi "SpecCtx"))
(define $gamma^_h (_ (&prime $gamma) $h))
(define $gamma^_tp (_ (&prime $gamma) (It "tp")))
(define $mapsto_s (_ $\|-> $s))
(define $Mapsto (Mo "&#x2907;"))
(define $Mapsto_s (_ $Mapsto $s))
(define $Auth (It "Auth"))
(define $Ex (It "Ex"))
(define $<=_log (_ $<= (It "log")))
(define $Bigor (Mo "&Vee;" #:attr* '((largeop "true") (movablelimits "false"))))
;svg
(define (num->str x) (if (integer? x) (number->string x) (real->decimal-string x 1)))
(define (A* . kv)
  (let loop ((kv kv))
    (cond ((null? kv) '())
          ((not (cadr kv)) (loop (cddr kv)))
          (else (cons (list (car kv) (if (number? (cadr kv)) (num->str (cadr kv)) (cadr kv)))
                      (loop (cddr kv)))))))
(define (:math x y #:anchor [anchor "middle"] #:w [w 160] #:h [h 30] #:size [size #f] . x*)
  (define x0 (case anchor (("start") x) (("end") (- x w)) (else (- x (/ w 2)))))
  (define justify (case anchor (("start") "flex-start") (("end") "flex-end") (else "center")))
  `(foreignObject ,(A* 'x x0 'y (- y (/ h 2)) 'width w 'height h)
                  (div ((style ,(string-append
                                 "display: flex; align-items: center; height: 100%; "
                                 "white-space: nowrap; justify-content: " justify
                                 (if size (format "; font-size: ~apx" size) ""))))
                       . ,x*)))
(define (:path d #:dash [dash #f])
  `(path ,(A* 'd d 'fill "none" 'stroke "black" 'stroke-width 1 'stroke-dasharray dash
              'marker-end "url(#graph-arrow)")))
(define (:circle cx cy r)
  `(circle ,(A* 'cx cx 'cy cy 'r r 'fill "white" 'stroke "black")))
(define graph.svg
  (let ()
    (define r 20)
    (define (cx n) (+ 70 (* 95 n)))
    (define (cy m) (+ 190 (* 85 m)))
    (define ax 70) (define ay 95)
    (define (node n m)
      (list (:circle (cx n) (cy m) r)
            (:math (cx n) (cy m) #:w 40 #:size 11 (appl $B (Mn (number->string n)) (Mn (number->string m))))))
    (define (edge-from-A n)
      (define dx (- (cx n) ax)) (define dy (- (cy 0) ay))
      (define len (sqrt (+ (* dx dx) (* dy dy))))
      (define ux (/ dx len)) (define uy (/ dy len))
      (list (:path (format "M ~a ~a L ~a ~a"
                           (num->str (+ ax (* r ux))) (num->str (+ ay (* r uy)))
                           (num->str (- (cx n) (* r ux))) (num->str (- (cy 0) (* r uy)))))
            (:math (+ ax (* 0.45 dx) (if (= n 0) -10 4)) (+ ay (* 0.45 dy) -8) #:w 20 #:size 12 $F)))
    (define (down n m)
      (list (:path (format "M ~a ~a L ~a ~a" (cx n) (+ (cy m) r) (cx n) (- (cy (+ m 1)) r)))
            (:math (+ (cx n) 10) (/ (+ (cy m) (cy (+ m 1))) 2) #:w 20 #:size 12 $F)))
    (define dotx (cx 4))
    `(svg ,(A* 'viewBox "0 0 480 580" 'width 480
               'style "display: block; margin: 1em auto; max-width: 100%; height: auto;")
          (defs ()
                (marker ,(A* 'id "graph-arrow" 'viewBox "0 0 10 10"
                             'refX 10 'refY 5 'markerWidth 8 'markerHeight 8
                             'markerUnits "userSpaceOnUse" 'orient "auto")
                        (path ((d "M 0 1 L 10 5 L 0 9 z") (fill "black")))))
          ,(:path (format "M ~a ~a C ~a ~a ~a ~a ~a ~a" (- ax 12) (- ay 16) (- ax 45) (- ay 70)
                          (+ ax 45) (- ay 70) (+ ax 12) (- ay 16)))
          ,(:math ax (- ay 66) #:w 20 #:size 12 $T)
          ,(:circle ax ay r)
          ,(:math ax ay #:w 30 #:size 13 $A)
          ,@(append* (for/list ((n 4)) (edge-from-A n)))
          ,(:path (format "M ~a ~a Q ~a ~a ~a ~a" (+ ax r) (- ay 4) (- dotx 80) (- ay 10) (- dotx 5) (- (cy 0) 12))
                  #:dash "2 3")
          ,(:math (- dotx 70) (- ay 12) #:w 20 #:size 12 $F)
          ,@(append* (for*/list ((n 4) (m (+ n 1))) (node n m)))
          ,@(append* (for*/list ((n 4) (m n)) (down n m)))
          ,@(append* (for/list ((m 4))
                       (list (:math dotx (cy m) #:w 20 $..d)
                             (:path (format "M ~a ~a L ~a ~a" dotx (+ (cy m) 12) dotx (- (cy (+ m 1)) 12))
                                    #:dash "2 3")
                             (:math (+ dotx 10) (/ (+ (cy m) (cy (+ m 1))) 2) #:w 20 #:size 12 $F))))
          ,(:math dotx (cy 4) #:w 20 $..d))))
(define iris_ln_p8
  (list
   (H2. "论归纳, 余归纳与守卫递归谓词" #:id "sec-16")
   (P "在标准的高阶逻辑中, 人们可以通过所谓的" (Em "高阶定义")
      "来定义归纳谓词和余归纳谓词. 在本章中, 我们展示如何在Iris中也做到这一点, "
      "并讨论归纳谓词, 余归纳谓词与守卫递归谓词之间的关系.")
   (P "本章可以整个跳过; 事实上, 我们收录本章只是" (Q "出于一般兴趣")
      ", 并让读者为更高级的应用做好准备 (例如, 归纳谓词可以用来" (Em "定义")
      "一种全最弱前条件 (total weakest precondition) 的概念, "
      "它适用于推理" (Em "完全") "正确性, 而不是这些讲义所考虑的, "
      "可以用守卫递归定义出来的" (Em "部分") "正确性 " (Cites 8) ").")
   (P "在本章余下的部分中, 我们固定一个Iris类型" $tau ", 并考虑如何定义"
      $tau "上的谓词, 即类型为" (&-> $tau $Prop)
      "的函数. 我们先给出一个多少有些非正式的预览, 然后给出一个更系统的形式化论述; "
      "为简洁起见, 我们省略了大部分证明, 把它们作为有趣的练习留给读者"
      "{原注: Iris在Coq中的形式化证明可以在随附的Coq文件" (Code "fixpoint.v")
      "中找到.}.")
   (P (B "预览 ")
      "我们已经见过两种定义" $tau "上谓词的方式, 现在来回顾一下. 首先, 回忆"
      (Ref "sec-4") "中定义的谓词" $isList ". 我们在那里解释过, "
      (Ap $isList $l $xs) "把一个编程语言的值" $l "与一个由值构成的数学序列"
      $xs "联系起来, 即" $isList "的类型为" (&-> $Val (app $Seq $Val) $Prop)
      ", 并且它是通过对数学序列" $xs "归纳来定义的. 注意: "
      (app $Seq $Val) "是标准数学序列的一个Iris" (Em "类型")
      ", 我们用它来定义新的谓词" $isList ". 那么, 如果我们并不关心" $l
      "表示的是哪个数学序列, 而只想表达" $l
      "是一个表示某个未知元素序列的链表, 该怎么办呢? 当然, 我们可以定义一个新的谓词"
      (&: $MList (&-> $Val $Prop)) ", 令"
      (&= (Ap $MList $l) (: $exists $xs $. (Ap $isList $l $xs)))
      ". 但我们也可以通过守卫递归来定义一个谓词, 令"
      (MB (&= $GList
              (: $mu (&: $phi (&-> $Val $Prop)) $.
                 (Lam $l (&disj (&= $l (Ap $inj_1 $unit))
                                (∃ $hd $x $l^
                                   (&* (&= $l (app $inj_2 $hd))
                                       (&\|-> $hd (tu0 $x $l^))
                                       (Later (app $phi $l^))))))))
          ".")
      "注意" $GList "是良定义的, 因为" $phi "(只)出现在later模态" $later
      "之下. 直觉上, 如果" $l "是空列表, 或者" $l
      "指向一个由头元素和尾元素构成的序对, 并且尾元素" (Em "之后") "满足" $GList ", 那么"
      (app $GList $l) "成立.")
   (P "由于" (Ref "sec-4") "中所有的链表操作在访问链表的尾部时总要走一步, "
      "这个定义也能让我们证明链表操作的安全性.")
   ((Exercise #:id "e-16.1")
    "用" $GList "证明下面的Hoare三元组, 它表达的是" (Ref "sec-4")
    "中的递增函数是安全的:"
    (MB (: $forall $l $. (Ht (Ap $GList $l) (Ap $inc $l) $v
                             (&conj (&= $v $unit) (Ap $GList $l)))))
    "使用Löb归纳, 并注意我们是如何去掉从" $GList "的定义中得到的later模态的.")
   (P "现在我们来仔细看看" $GList "的定义, 并把它改写如下. 首先, 定义函数"
      (&: $F (&-> (@ (&-> $Val $Prop)) (@ (&-> $Val $Prop)))) "为"
      (MB (&= (app $F $phi)
              (Lam $l (&disj (&= $l (Ap $inj_1 $unit))
                             (∃ $hd $x $l^
                                (&* (&= $l (app $inj_2 $hd))
                                    (&\|-> $hd (tu0 $x $l^))
                                    (app $phi $l^))))))
          ".")
      "{译注: 原文此处写作" (&= (app $F $phi) (: $l $= $..h))
      ", 漏掉了" (: $lambda $l $.) ".} 于是" (&= $GList (: $mu $phi $. (app $F (Later $phi))))
      ". 但由于" $phi "在" (app $F $phi) "中只" (Em "正") "出现, 函数"
      (&: $F (&-> (@ (&-> $Val $Prop)) (@ (&-> $Val $Prop))))
      "实际上是一个" (Em "单调") "函数, 因此它有最小不动点和最大不动点 -- "
      "我们将在下文中定义单调性的含义, 并证明这样的最小和最大不动点确实存在. "
      $F "的最小不动点是一个归纳谓词; 事实上, " (Em "我们所说的归纳谓词, 就是定义为某个单调函数的最小不动点的谓词")
      ". 同样, " $F "的最大不动点是一个余归纳谓词; 事实上, "
      (Em "我们所说的余归纳谓词, 就是定义为某个单调函数的最大不动点的谓词") ".")
   (P "因此, 我们也可以把谓词" $IList "定义为" $F "的最小不动点, 把谓词"
      $CoIList "定义为" $F "的最大不动点. 这样我们就有了三个候选的形式定义, "
      "它们都对应于直觉上的链表谓词. 在这个特定的情形中, 就这三个谓词而言, "
      "归纳的" $IList "和余归纳的" $CoIList "谓词是重合的 (在"
      (&dashvdash $IList $CoIList) "的意义下), 并且与守卫递归的谓词" $GList
      "密切相关 (在" (&vdash $CoIList $GList) "且若" (&vdash $True $GList) "则"
      (&vdash $True $CoIList) "的意义下). 这一点并非完全显而易见, "
      "但可以借助Iris的模型来证明; 它依赖于以下事实: 编程语言的值和堆是有限的, 并且由于使用了"
      $* ", " $F "的定义不允许堆中出现环. 然而, 一般来说, (由同一个单调算子得到的) "
      "归纳谓词, 余归纳谓词与守卫递归谓词并不相同; 我们将在下文中给出一个说明这些差异的例子. "
      "为此, 我们将完全在Iris的" (Em "逻辑") "中工作, 即不需要理解Iris的语义. "
      "不过, 在开始更形式化的论述之前, 我们要赶紧指出守卫递归谓词与归纳/余归纳谓词之间的一个关键区别: "
      "要定义守卫递归谓词, 我们不需要要求诱导出的函数" $F
      "是单调的; 只要递归变量 (上面的变量" $phi ") 出现在later模态" $later
      "之下, 这个谓词就是良定义的. 我们在" (Ref "sec-18")
      "中利用这种灵活性来定义递归类型的逻辑关系解释. "
      "(关于依赖于这种灵活性的程序验证例子, 参见iCap逻辑中的事件循环例子 " (Cites 16)
      " -- iCap是Iris的前身.)")
   (P (B "关于完全格上不动点定理的背景 ")
      "为了理解下面的高阶定义, 回忆一下完全格上的Tarski不动点定理是有帮助的 "
      "(详尽的入门论述参见 " (Cites 2) "): 设" $L "是一个完全格, " $f "是" $L
      "上的单调函数. 那么" $f "有一个最小不动点, 它由"
      (: (Mo "&Intersection;") (setI $phi (&<= (Ap $f $phi) $phi)))
      "给出, 即所有前不动点 (prefixed point) 的交; 还有一个最大不动点, 它由"
      (: (Mo "&Union;") (setI $phi (&<= $phi (Ap $f $phi))))
      "给出, 即所有后不动点 (postfixed point) 的并. 考虑" $L "是某个给定集合"
      $X "的幂集的特殊情形, 即" (&= $L (&-> $X $Prop)) ", 且序" $<=
      "是子集序. 在这种情形下, 最小不动点由例如"
      (: (Mo "&Intersection;") (setI $phi (: $forall $x $. (&=> (Ap $f $phi $x) (Ap $phi $x)))))
      "给出. 在高阶逻辑中可以证明, 这个公式在高阶逻辑中的写法, 即"
      (: $forall $phi $. (&=> (@ (: $forall $x $. (&=> (Ap $f $phi $x) (Ap $phi $x)))) $phi))
      ", 当" $f "单调时是"
      (&: $f (&-> (@ (&-> $X $Prop)) (@ (&-> $X $Prop))))
      "的一个不动点. 类似地, 可以基于Tarski的最大不动点公式, "
      "得到最大不动点的高阶逻辑定义. 在我们的情形中, 对于Iris资源逻辑, "
      "我们将使用持续模态来确保单调性, 前不动点和后不动点这些概念不依赖于任何资源.")
   (P (B "更系统的论述 ")
      "设" $tau "是一个Iris类型, 并设"
      (&: $F (&-> (@ (&-> $tau $Prop)) (@ (&-> $tau $Prop))))
      "是" $tau "上谓词类型上的一个自函数.")
   ((Definition #:id "e-16.2")
    "我们说" $F "是" (Em "单调") "的, 如果对于所有" (&: (&cm $phi $psi) (&-> $tau $Prop))
    ", 都有"
    (MB (&=> (Pers (@ (: $forall $x $. (&wand (Ap $phi $x) (Ap $psi $x)))))
             (: $forall $x $. (&wand (Ap $F $phi $x) (Ap $F $psi $x))))
        "."))
   ((Definition #:id "e-16.3")
    "设" (&: $F (&-> (@ (&-> $tau $Prop)) (@ (&-> $tau $Prop))))
    "是单调的. 我们定义" (&: (Ap $lfp $F) (&-> $tau $Prop)) ", "
    (&: (Ap $gfp $F) (&-> $tau $Prop)) "和" (&: (Ap $grd $F) (&-> $tau $Prop)) "如下:"
    (MB (Tab "right center left"
             (list (Ap $lfp $F) $=
                   (: $lambda (&: $x $tau) $. $forall (&: $phi (&-> $tau $Prop)) $.
                      (&=> (Pers (@ (: $forall $x $. (&wand (Ap $F $phi $x) (Ap $phi $x)))))
                           (Ap $phi $x))))
             (list (Ap $gfp $F) $=
                   (: $lambda (&: $x $tau) $. $exists (&: $phi (&-> $tau $Prop)) $.
                      (&conj (Pers (@ (: $forall $x $. (&wand (Ap $phi $x) (Ap $F $phi $x)))))
                             (Ap $phi $x))))
             (list (Ap $grd $F) $=
                   (: $mu (&: $phi (&-> $tau $Prop)) $. (app $F (Later $phi)))))))
   (P "正如名字所示, " (Ap $lfp $F) "是" $F "的最小不动点, " (Ap $gfp $F) "是"
      $F "的最大不动点, 而" (Ap $grd $F) "是由" $F
      "定义的守卫递归谓词. 后者是根据定义得到的, 而最小和最大不动点的性质则需要证明. "
      "我们现在用一系列引理精确地陈述这些断言, 证明它们是很有启发性的. "
      "我们把证明留给读者作为练习. 如上所述, 我们所说的" (Em "由" $F "定义的归纳谓词")
      "是指" (Ap $lfp $F) ", 而" (Em "由" $F "定义的余归纳谓词") "是指" (Ap $gfp $F) ".")
   ((Lemma #:id "e-16.4")
    (B "(在可证性的意义下, " (Ap $lfp $F) "是" $F "的不动点).")
    (MB (: $forall $x $. (&dashvdash (Ap $F (@ (Ap $lfp $F)) $x) (Ap $lfp $F $x)))))
   ((Lemma #:id "e-16.5")
    (B "(归纳原理).") " 对于所有" (&: $phi (&-> $tau $Prop)) ","
    (MB (&wand (Pers (@ (: $forall $y $. (&wand (Ap $F $phi $y) (Ap $phi $y)))))
               (: $forall $x $. (&wand (Ap $lfp $F $x) (Ap $phi $x))))
        "."))
   ((Lemma #:id "e-16.6")
    (B "(强归纳原理).") " 对于所有" (&: $phi (&-> $tau $Prop)) ","
    (MB (&wand (Pers (@ (: $forall $y $.
                           (&wand (Ap $F (@ (Lam $x (&conj (Ap $phi $x) (Ap $lfp $F $x)))) $y)
                                  (Ap $phi $y)))))
               (: $forall $x $. (&wand (Ap $lfp $F $x) (Ap $phi $x))))
        "."))
   ((Lemma #:id "e-16.7")
    (B "(在可证性的意义下, " (Ap $gfp $F) "是" $F "的不动点).")
    (MB (: $forall $x $. (&dashvdash (Ap $F (@ (Ap $gfp $F)) $x) (Ap $gfp $F $x))) "."))
   ((Lemma #:id "e-16.8")
    (B "(余归纳原理).") " 对于所有" (&: $phi (&-> $tau $Prop)) ","
    (MB (&wand (Pers (@ (: $forall $y $. (&wand (Ap $phi $y) (Ap $F $phi $y)))))
               (: $forall $x $. (&wand (Ap $phi $x) (Ap $gfp $F $x))))
        "."))
   (P "为了更好地从直觉上理解归纳谓词, 余归纳谓词和守卫递归谓词以及它们之间的关系, "
      "我们考虑一个例子, 即下面这个无穷图" $G "中的可达性.")
   graph.svg
   (P "图" $G "是某个由图构成的" (Em "类型") "的元素, 这种图的结点为" $A "或"
      (appl $B $n $m) " (其中" (&<= $m $n) "), 边上标有布尔值" $T "或" $F
      ". 我们假定这种图的类型在Iris中可用, 就像我们假定有限数学序列的类型可用一样, 参见"
      (Ref "sec-4") ". 我们还假定结点的类型可用, 并记作" $Node
      ". 此外, 我们假定有一个数学流 (有限或无限序列) 的Iris类型可用; 我们用"
      (app $Stream $B) "表示布尔值流的类型, 其中" (&= $B (setE $T $F)) ", 用"
      $nil "表示空流, 用" (: $l $:: $ls) "表示头为" $l "尾为" $ls "的流.")
   (P "现在我们考虑定义图" $G "中可达性的不同方式. 具体来说, 我们将定义一些谓词, "
      "它们表达的是: 从某个特定结点出发, 一个布尔值流在" $G
      "中是可达的. (例如, 看上面" $G "的图, 由于从结点" $A "到" $A
      "有一个标有" $T "的环, 直觉上很清楚, 由" $T "构成的常值无限流从" $A
      "出发是可达的.) 因此我们关心的是类型" (&= $tau (&c* $Node (app $Stream $B)))
      "上的谓词.")
   (P "现在考虑下面的函数"
      (&: $F (&-> (@ (&-> (&c* $Node (app $Stream $B)) $Prop))
                  (@ (&-> (&c* $Node (app $Stream $B)) $Prop))))
      ":"
      (MB (&= (Ap $F $psi)
              (: $lambda (tu0 $x $ls) $.
                 (&disj (&= $ls $nil)
                        (∃ $y $l $ls^
                           (&conj (&= $ls (: $l $:: $ls^))
                                  (appl $Edge $G $x $y $l)
                                  (Ap $psi $y $ls^)))))))
      "其中" (appl $Edge $G $x $y $l) "表示图" $G "中有一条从结点" $x "到结点"
      $y "的标签为" $l "的边.")
   ((Lemma #:id "e-16.9")
    $F "是单调的.")
   (P "由于" $F "是单调的, " $F "的最小不动点" (Ap $lfp $F) "和最大不动点"
      (Ap $gfp $F) "都存在, 守卫递归谓词" (Ap $grd $F)
      "也存在. 它们各自定义了一种可达性的概念.")
   ((Lemma #:id "e-16.10")
    (MB (: $forall (&: $x $tau) $. (&vdash (Ap $lfp $F $x) (Ap $gfp $F $x) (Ap $grd $F $x))) "."))
   (P "下面的引理表达的是: 归纳的可达性概念只包含有限路径.")
   ((Lemma #:id "e-16.11")
    "设" $ls "是一个由常值" $T "或常值" $F "构成的" (Em "有限")
    "序列. 那么" (Ap $lfp $F (tu0 $A $ls)) "成立.")
   ((Lemma #:id "e-16.12")
    "设" $ls "是一个由常值" $T "或常值" $F "构成的" (Em "无限")
    "序列, 并设" $n "是任意结点. 那么" (Ap $lfp $F (tu0 $n $ls)) "不成立 (即"
    (&vdash (Ap $lfp $F (tu0 $n $ls)) $False) ").")
   (P "下面的引理表达的是: 余归纳的可达性概念不仅包含有限路径, 也包含无限路径.")
   ((Lemma #:id "e-16.13")
    "设" $ls "是由常值" $T "构成的" (Em "无限") "序列. 那么"
    (Ap $gfp $F (tu0 $A $ls)) "成立.")
   ((Lemma #:id "e-16.14")
    "设" $ls "是由常值" $F "构成的" (Em "无限") "序列, 并设" $n "是任意一个"
    $B "结点. 那么" (Ap $gfp $F (tu0 $n $ls)) "不成立 (即"
    (&vdash (Ap $gfp $F (tu0 $n $ls)) $False) ").")
   ((Lemma #:id "e-16.15")
    "设" $ls "是由常值" $F "构成的" (Em "无限") "序列, 并设" $n
    "是任意结点. 那么" (Ap $gfp $F (tu0 $n $ls)) "不成立 (即"
    (&vdash (Ap $gfp $F (tu0 $n $ls)) $False) ").")
   (P "直觉上, 下面的引理刻画了守卫递归谓词是" (Q "在极限下封闭")
      "的: 由" (Ref "e-16.10") "和" (Ref "e-16.11") ", 每条由常值" $F
      "构成的有限路径都属于守卫递归的可达性概念; 这一点被用来证明下面的引理, "
      "它说的是极限, 即由常值" $F "构成的" (Em "无限")
      "序列, 也属于守卫递归的可达性概念.")
   ((Lemma #:id "e-16.16")
    "设" $ls "是由常值" $F "构成的" (Em "无限") "序列. 那么"
    (Ap $grd $F (tu0 $A $ls)) "成立.")
   (P "最后我们指出, 守卫递归谓词实际上是唯一的 (我们在" (Ref "sec-6.2")
      "中没有给出表达这一点的证明规则), 而这恰恰是因为它们在极限点处的行为"
      "由有限近似处的情况所决定.")
   (H2. "later模态与计算步" #:id "sec-17")
   (P "在解释later模态和最弱前条件时, 我们曾非正式地说明, "
      "later模态与计算的物理步 (即编程语言的小步操作语义中的步) 联系在一起. "
      "形式上, 这一点可以从最弱前条件的实际定义中看出来, "
      "这些讲义中没有给出这个定义, 但可以在 " (Cites 8)
      " 中找到. 尽管如此, 在逻辑之内, 即只用我们目前见过的东西, "
      "来考察这种联系是很有启发性的. 为了说明这种联系, "
      "在本章中我们考察一个只在若干计算步之内安全, 即不会卡住的程序的例子, "
      "并看看在Iris中关于这样的程序能证明什么. 不过首先, "
      "我们来仔细看看如何在Iris中形式地陈述一个命题在一定数量的步之内成立.")
   (P "在Iris的形式语言中, 我们把一个命题在若干步之内成立形式化如下:")
   ((Definition #:id "e-17.1")
    "给定命题" $P ", 我们说" $P "在" $k "步之内成立, 当且仅当下面的式子成立:"
    (MBL (Txt "(" $P "在" $k "步之内成立)")
         (&vdash (LaterN $k $False) $P)))
   (P "这在直觉上是说得通的: 如果在假设" $False "在" $k "步之后成立的情况下"
      $P "成立, 那么" $P "必定在" $k "步之内成立. 此外, 对于命题" $P ", 我们有"
      (MBL (Mtext "(63)")
           (Txt (: $vdash $P) "成立, 当且仅当对于" (Em "任意") $k "都有"
                (&vdash (LaterN $k $False) $P) "成立")))
   (P "这在直觉上同样说得通: " $P "成立, 当且仅当它在任意多步之内成立. "
      "上面的陈述 (63) 中" (Em "仅当") "的方向是平凡的. 而" (Em "当")
      "的方向则不然. 它可以相当容易地 (留作练习) 从下面的式子得出:"
      (MBL (Mtext "(64)") (: $vdash (: $exists $k $. (LaterN $k $False)))))
   (P "上面的陈述 (64) 乍一看可能有点令人惊讶, 但它实际上在逻辑上等价于"
      (RN "L&ouml;b") "归纳. 不过在证明这一点之前, 我们先来思考一下 (64) "
      "的直觉含义. 它说的是存在一个数" $k ", 使得" $False "在" $k
      "步之后成立. 回忆一下, Iris是一个步索引的 (step-indexed) 逻辑, 其中"
      (: $vdash $P) "的直觉含义是: 对于任意" $j ", " $P "在" $j
      "步之内成立. 带着这种直觉, (64) 本质上是说: 对于任意" $j
      ", 下面的陈述在" $j "步之内成立: 存在一个数" $k ", 使得" $False "在"
      $k "步之后成立. 由于我们只考虑陈述" (Q "存在一个数" $k "...")
      "在" $j "步之内为真, 我们只需取" $k "为任意大于" $j
      "的数即可. 那么, 根据定义, 我们并不关心" $k
      "步之后会发生什么, 因为那已经超出了我们所关心的" $j
      "步. 这里的关键之处在于存在量词在我们的步索引逻辑中的解释. "
      "它允许我们针对所考虑的不同步数选取不同的" $k
      ". 深入而彻底地思考下面这个定理的证明背后的直觉含义, "
      "应当能揭示我们刚才讨论的关于 (64) 为何成立的直觉推理.")
   ((Remark #:id "e-17.2")
    "注意, 陈述 (64) 成立, 即" (: $vdash (: $exists $k $. (LaterN $k $False)))
    ", 并不意味着确实存在某个数" $n "使得" (: $vdash (LaterN $n $False))
    "成立. 这里的关键在于, 存在量词可以根据当前的步索引实例化为不同的自然数. "
    "对于任何固定的" $n ", 命题" (: $vdash (LaterN $n $False))
    "都不可能成立 (即不可能对所有步索引都成立), 因为对于任何固定的" $n
    ", 它对大于" $n "的步索引都不成立.")
   ((Theorem #:id "e-17.3")
    "陈述 (64) 等价于" (RN "L&ouml;b") "归纳原理.")
   ((proof)
    (P (B "[(64)" (Em "可由") (RN "L&ouml;b") (Em "推出") "] ")
       "我们需要证明" (: $vdash (: $exists $k $. (LaterN $k $False)))
       ". 由" (RN "L&ouml;b") "归纳, 只需证明"
       (&vdash (Later (: $exists $k $. (LaterN $k $False))) (: $exists $k $. (LaterN $k $False)))
       ". 现在, 我们可以使用规则" (RN "&#x25B7;-&exist;")
       ". 因此, 我们要证明"
       (&vdash (: $exists $k $. (LaterN (&+ $k $1) $False)) (: $exists $k $. (LaterN $k $False)))
       ". 然后我们把存在量词消去为自然数" $l ", 剩下要证明的是"
       (&vdash (LaterN (&+ $l $1) $False) (: $exists $k $. (LaterN $k $False)))
       ". 我们只需取" $k "为" (&+ $l $1) "或任何比它大的数, 即可完成证明.")
    (P (B "[(64)" (Em "推出") (RN "L&ouml;b") "] ")
       "我们需要在给定" (&vdash (&conj $Q (Later $P)) $P) "的情况下证明"
       (&vdash $Q $P) ". 现在, 由 (64), 我们可以把"
       (: $exists $k $. (LaterN $k $False))
       "加入我们的假设, 因为我们假定它成立. 因此只需证明"
       (&vdash (&conj $Q (: $exists $k $. (LaterN $k $False))) $P)
       ". 我们把存在量词消去为自然数" $l ", 剩下要证明的是"
       (&vdash (&conj $Q (LaterN $l $False)) $P) ". 我们对" $l
       "进行归纳. 基本情形是平凡的: 我们要证明" (&vdash (&conj $Q $False) $P)
       ". 对于归纳情形, 我们可以假设 (归纳假设) "
       (&vdash (&conj $Q (LaterN $l $False)) $P) ", 并要证明"
       (&vdash (&conj $Q (LaterN (&+ $l $1) $False)) $P)
       ". 现在, 由我们一开始的假设 (" (RN "L&ouml;b") "的前件), 我们有"
       (&vdash (&conj $Q (Later $P)) $P) ". 因此, 为完成证明, 只需证明"
       (&vdash (&conj $Q (LaterN (&+ $l $1) $False)) (&conj $Q (Later $P)))
       ". 显然" (&vdash (&conj $Q (LaterN (&+ $l $1) $False)) $Q)
       "成立. 所以我们只需证明"
       (&vdash (&conj $Q (LaterN (&+ $l $1) $False)) (Later $P))
       ". 我们通过把" $Q "放到later模态之下来弱化它. 也就是说, 我们需要证明"
       (&vdash (&conj (Later $Q) (LaterN (&+ $l $1) $False)) (Later $P))
       ". 又由于later与合取可交换 (" (RN "later-&and;") "), 我们只需证明"
       (&vdash (Later (@ (&conj $Q (LaterN $l $False)))) (Later $P))
       ". 最后, 可以应用规则" (RN "later-mono") ", 剩下要证明的是"
       (&vdash (&conj $Q (LaterN $l $False)) $P)
       ". 这恰好就是我们的归纳假设 (即我们对" $l "所做的归纳), 证明到此完成."))
   (P "总结一下, 我们目前所见的内容, 是用逻辑的形式语言刻画了我们在思考Iris中的步索引时"
      "直觉上所想的东西. 当我们只证明" $k "步之内的事情时, 命题"
      (LaterN $k $False) "成立. 当我们在Iris中证明命题" $P
      "时, 本质上是在证明对任意" $k ", 命题" $P "在" $k "步之内成立 (63). "
      "而且总存在一个步索引" $k ", 使得我们只证明" $k "步之内的事情 (64). "
      "注意, 后面这个直觉本质上告诉我们, " (RN "L&ouml;b")
      "归纳之所以成立, 是因为我们可以对步索引进行归纳; 这, 即对步索引进行归纳, "
      "正是在Iris的模型中证明" (RN "L&ouml;b") "归纳原理可靠的方法 " (Cites 8) ".")
   (P "现在, 我们来考虑下面这个" (Em "不") "安全的程序. 它会崩溃, 即卡住, "
      "但只在两步计算之后."
      (MB (split2 $let:k (&= $twoSteps (Ap (@ (Lam $x (If $x $2 (&+ $3 $x)))) $false:k))))
      "由于Iris把计算的物理步 (在小步操作语义的意义下) 与逻辑步, "
      "即later模态, 联系在一起, 我们应当能够证明下面的式子:"
      (MB (: $vdash (Ht (LaterN $2 $False) $twoSteps $x $False)))
      "而我们确实能够做到. 在应用对应于函数应用这一步的规则" (RN "Ht-beta")
      "之后, 我们需要证明"
      (MB (: $vdash (Ht (Later $False) (If $false:k $2 (&+ $3 $false:k)) $x $False)))
      "现在我们可以使用条件语句的规则" (RN "Ht-If") ", 剩下要证明的是"
      (MB (: $vdash (Ht (&* $False (&= $false:k $true:k)) (&+ $3 $false:k) $x $False)))
      "以及"
      (MB (: $vdash (Ht (&* $False (&= $false:k $false:k)) (&+ $3 $false:k) $x $False)))
      "它们都是空洞地成立的. 注意在这个证明中, 后条件是无关紧要的, "
      "因为在我们所考虑的两步计算之内, 程序从不终止.")
   (H2. "案例研究: 类型与抽象: Iris中的逻辑关系" #:id "sec-18")
   (P "本章仍在撰写之中. 它紧密地基于 " (Cites 17) "; 事实上, 本章的大部分内容"
      "经作者许可直接取自 " (Cites 17) ".")
   (P "到目前为止, 我们一直用Iris来给用" (Em "无类型") "编程语言"
      |$lambda_ref,conc| "编写的程序作规约和推理. 在本章中, 我们将考虑一门"
      (Em "有类型") "的编程语言" $Fmrc ", 并展示如何用Iris给出" $Fmrc
      "的类型的语义解释.")
   (P "用Reynolds " (Cites 14) " 的话说, 类型系统" (Q "是一种用于强制实施抽象层次的句法规范")
      ". 类型系统的基本性质之一是类型可靠性, 即" (Q "句法上良类型的程序不会出错")
      " " (Cites 12) ". 这些讲义前面考虑的性质都集中在单个程序的性质上, "
      "与之不同, 类型可靠性是一种语言性质: 它是依赖于整个编程语言的操作语义和类型系统的性质, "
      "并且对于一门编程语言, 人们一劳永逸地证明它. 证明类型可靠性有不同的方法, "
      "最著名的是基于进展引理和保持引理的句法方法 (教科书式的论述参见例如 "
      (Cites 13 4) "), 以及语义方法, 后者给出类型的一个语义模型, "
      "并证明任何句法上良类型的程序都属于其类型的语义解释.")
   (P "语义方法的一个优点是, 它为句法类型系统所强制实施的不变式给出了一个语义说明. "
      "这意味着它允许人们把句法上良类型的程序与语义上 (但不一定句法上) 良类型的程序"
      (Em "组合") "起来. 这在实践中很重要, 因为大多数实际的静态类型编程语言"
      "都包含某种与句法上并非良类型的程序交互的机制 (例如通过外部函数调用接口, 或通过"
      (Q "unsafe") "构造 []). {译注: 原文此处的文献引用为空.}")
   (P "使用进展引理和保持引理的句法方法的一个优点是, 它能很好地扩展到高级的类型系统, "
      "包括非直谓多态, 递归类型和一般引用类型. 相比之下, 语义方法常被提及的一个难点是, "
      "为高级类型系统定义语义解释并不平凡 (因为语义模型需要支持递归定义和非直谓的不变式).")
   (P "在本章中我们表明, " (Em "通过把类型解释为Iris命题, 给出类型的语义解释是直接的")
      ", 并证明所有句法上良类型的程序都属于相应的语义解释. "
      "此外, 我们还可以用Iris来证明句法上并非良类型的程序在语义上是良类型的.")
   (P "关键在于, 我们可以利用Iris的特性, 例如不变式, 持续性, "
      "以及用守卫递归定义谓词的可能性, 来给出" $Fmrc
      "所有类型的解释的一个简单的归纳定义, 其中包括非直谓多态类型, "
      "递归类型和一般引用类型这些有挑战性的类型. 我们在" (Ref "sec-18.2")
      "中关注类型可靠性.")
   (P "语义方法的另一个优点是, 它可以推广为给出类型的" (Em "关系解释")
      ", 这对于证明上下文精化和数据抽象结果很有用. 众所周知, "
      "用来证明上下文精化的关系模型同样不易构造. 此外, "
      "要构造足够强大的关系模型, 使人们能够证明以非常不同的方式使用状态和并发的程序之间的关系, "
      "是特别有挑战性的. 然而, 借助Iris, 我们可以应对这两个挑战. 事实上, 在 "
      (Cites 17) " 中, 通过把类型解释为Iris关系, 也定义了" $Fmrc
      "的类型的关系解释. 此外, 该文表明这种关系解释的表达力足以证明有挑战性的程序精化的例子. "
      "例如, 该文证明了一个细粒度的并发栈模块是一个粗粒度栈模块的上下文精化. "
      "鉴于到目前为止我们只用Iris对单个程序进行推理, "
      "我们也能用Iris来关联两个不同的程序, 这也许有些令人惊讶. 因此, 在"
      (Ref "sec-18.3") "中, 我们概述如何做到这一点的关键思想. "
      "不过, 我们不给出关系模型的完整描述, 而是请读者参阅 " (Cites 17) ".")
   (H3* (: "语言" $Fmrc) #:id "sec-18.1")
   (P $Fmrc "大体上与" |$lambda_ref,conc|
      "相同, 主要的例外是它是一门有类型的语言. 我们有与之前相同的所有值和表达式, 外加少量新增的构造:"
      (Ul (Li $fold:k "和" $unfold:k "分别是递归类型的折叠 (fold) 和展开 (unfold) 表达式.")
          (Li Λ "是类型层面的lambda抽象.")))
   (P (B "句法")
      (MB (Tab #:attr* '((columnspacing "1.5em 0.5em 0.5em")) "left right center left"
               (list $Val $v $::= (&\| $..c (FoldE $v) (TLam $e)))
               (list $Expr $e $::= (&\| $..c (FoldE $e) (Unfold $e) (TLam $e) (TApp $e)))
               (list $ECtx $E $::= (&\| $..c (FoldE $E) (Unfold $E) (TApp $E)))
               (list $Types $tau $::= (&\| $X $unitType $NN $BB (&-> $tau $tau) (AllT $X $tau)
                                          (&c* $tau $tau) (&+ $tau $tau) (MuT $X $tau)
                                          (Ap $refTi $tau))))))
   (P "我们有与" |$lambda_ref,conc| "相同的归约, 外加下面两条纯归约:"
      (MB (Tab "right left"
               (list (TApp (@ (TLam $e))) (: (^^ $~> $pure) $e))
               (list (Unfold (@ (FoldE $v))) (: (^^ $~> $pure) $v)))))
   (P "由于最弱前条件是根据操作语义定义的, 我们得到与" (Ref "fig-10")
      "中相同的wp规则, 外加下面两条规则, 它们对应于我们的两条新归约:"
      (MB (split16
           (Lab "wp-Tlam" (&vdash (Later (WpEQ $e Φ)) (WpEQ (TApp (@ (TLam $e))) Φ)))
           (Lab "wp-fold" (&vdash (Later (WpEQ $v Φ)) (WpEQ (Unfold (@ (FoldE $v))) Φ))))))
   (P "为了使" $Fmrc "成为一门有类型的语言, 我们自然需要一些定型规则. "
      "这些规则相当标准 (参见 " (Cites 13 4) "), 见" (Ref "fig-14") ".")
   (P "我们的目标是证明类型安全, 因此我们需要一个安全性的概念. 这里我们将使用下面的定义:")
   (P (B "安全性 ")
      "我们说程序" $e "是安全的, 记作" (Safe $e) ", 如果它不会卡住. 更详细地说, "
      $e "是安全的, 如果对于" $e "或" $e "的某个子线程求值得到的所有表达式" $e^
      ", " $e^ "要么是一个值, 要么可以通过一个头部步 (head step) 或派生一个线程来进一步求值. "
      "形式上定义如下:"
      (MB (Tab "left"
               (list (: (Safe $e) $defeq
                        (: $forall (&cm $e^ $e_1v $e_2v $sigma) $.
                           (&=> (: (tu0 $empty $e) $->tp* (Cfg $sigma $e_1v $e^ $e_2v)) $))))
               (list (Ind 3 (&disj (&in $e^ $Val)
                                   (@ (: $exists (&cm $e^^ $sigma^) $.
                                         (: (Cfg $sigma $e_1v $e^ $e_2v) $->tp
                                            (Cfg $sigma^ $e_1v $e^^ $e_2v))))
                                   $)))
               (list (Ind 3 (@ (: $exists (&cm $e^^ $sigma^ $e_3) $.
                                  (: (Cfg $sigma $e_1v $e^ $e_2v) $->tp
                                     (Cfg $sigma^ $e_1v $e^^ $e_2v $e_3)))))))))
   ((Figure* #:id "fig-14")
    $Fmrc "的定型规则."
    (MB (Rules
         (list (Rule "T-var" (&in (&: $x $tau) Γ) (TJ Γ $x $tau))
               (Rule "T-Unit" (TJ Γ $unit $unitType))
               (Rule "T-Nat" (TJ Γ $n $NN))
               (Rule "T-Bool" (&in $v (setE $true:k $false:k)) (TJ Γ $v $BB)))))
    (MB (Rules
         (list (Rule "T-rec" (TJ (&cm Γ (&: $x $tau) (&: $f (&-> $tau $tau^))) $e $tau^)
                     (TJ Γ (Rec $f $x $e) (&-> $tau $tau^)))
               (Rule "T-app" (TJ Γ $e_1 (&-> $tau $tau^)) (TJ Γ $e_2 $tau)
                     (TJ Γ (Ap $e_1 $e_2) $tau^)))))
    (MB (Rules
         (list (Rule "T-tlam" (TJX $XiX Γ $e $tau) (TJ Γ (TLam $e) (AllT $X $tau)))
               (Rule "T-tapp" (TJ Γ $e (AllT $X $tau)) (TJ Γ (TApp $e) (Subst $tau $tau^ $X)))
               (Rule "T-fold" (TJ Γ $e (Subst $tau (MuT $X $tau) $X))
                     (TJ Γ (FoldE $e) (MuT $X $tau))))))
    (MB (Rules
         (list (Rule "T-if" (TJ Γ $e $BB) (TJ Γ $e_i $tau) (&in $i (setE $1 $2))
                     (TJ Γ (If $e $e_1 $e_2) $tau))
               (Rule "T-pair" (TJ Γ $e_1 $tau_1) (TJ Γ $e_2 $tau_2)
                     (TJ Γ (tu0 $e_1 $e_2) (&c* $tau_1 $tau_2))))))
    (MB (Rules
         (list (Rule "T-proj" (TJ Γ $e (&c* $tau_1 $tau_2)) (&in $i (setE $1 $2))
                     (TJ Γ (Proj $i $e) $tau_i))
               (Rule "T-inj" (TJ Γ $e $tau_i) (&in $i (setE $1 $2))
                     (TJ Γ (Ap $inj_i $e) (&+ $tau_1 $tau_2))))))
    (MB (Rules
         (list (Rule "T-match" (TJ Γ $e (&+ $tau_1 $tau_2)) (TJ (&cm Γ (&: $x $tau_i)) $e_i $tau_3)
                     (&in $i (setE $1 $2))
                     (TJ Γ (split2 $match:k $e $with:k (Ap $inj_i $x) $=> $e_i $end:k) $tau_3)))))
    (MB (Rules
         (list (Rule "T-unfold" (TJ Γ $e (MuT $X $tau))
                     (TJ Γ (Unfold $e) (Subst $tau (MuT $X $tau) $X)))
               (Rule "T-alloc" (TJ Γ $e $tau) (TJ Γ (Alloc $e) (TRef $tau)))
               (Rule "T-load" (TJ Γ $e (TRef $tau)) (TJ Γ (Deref $e) $tau)))))
    (MB (Rules
         (list (Rule "T-store" (TJ Γ $e_1 (TRef $tau)) (TJ Γ $e_2 $tau)
                     (TJ Γ (Store $e_1 $e_2) $unitType))
               (Rule "T-fork" (TJ Γ $e $tau) (TJ Γ (Fork $e) $unitType)))))
    (MB (Rules
         (list (Rule "T-CAS" (TJ Γ $e_1 (TRef $tau)) (TJ Γ $e_2 $tau) (TJ Γ $e_3 $tau)
                     (EqType $tau)
                     (TJ Γ (CAS $e_1 $e_2 $e_3) $BB)))))
    (MB (Rules
         (list (Lab "EqTyp-unit" (EqType $unitType))
               (Lab "EqTyp-nat" (EqType $NN))
               (Lab "EqTyp-bool" (EqType $BB))
               (Lab "EqTyp-ref" (EqType (TRef $tau)))))))
   (H3* "一元逻辑关系" #:id "sec-18.2")
   (P "在本节中, 我们为" $Fmrc "定义一个一元逻辑关系模型, 并用它来证明类型可靠性定理. "
      "也就是说, 我们为每个类型定义一个逻辑关系. 我们证明每个良类型的程序都属于其类型的关系. "
      "此外, 我们证明属于某个类型的逻辑关系的程序具有良定义的行为, 即它们不会卡住. "
      "类型可靠性定理是这两个事实的直接推论.")
   (P "我们分三个阶段定义逻辑关系. 首先, 我们通过对类型归纳, 为一个类型的"
      (Em "闭") "值定义一个关系. 然后, 我们用值关系来定义" (Em "闭")
      "表达式上的关系. 直觉上, 一个闭表达式属于类型" $tau
      "的关系, 如果它是一个计算, 其结果是一个属于类型" $tau
      "的值关系的值. 最后, 我们基于上面的表达式关系和值关系, 为 (开) 表达式定义"
      (Em "逻辑关系") ".")
   (P $Fmrc "具有多态性. 因此, 类型可以有自由类型变量. 于是, 我们用一个映射" Δ
      "给闭值和闭表达式上的关系加上索引, 这个映射为每个自由类型变量指派一个语义类型 "
      "(一个值关系). 也就是说, 对于每个类型" $tau ", 我们定义值关系"
      (&: (SV $tau) (&-> $Val $Prop)) ", 其中" (&: Δ (&-> Ξ $Val $Prop))
      ". 类型的值关系的完整定义见" (Ref "fig-15")
      ". 我们将在下文中详细讨论它们. 在此之前, 我们先讨论值关系如何扩展到闭表达式上的表达式关系, "
      "进而扩展到开表达式上.")
   (P "直觉上, 一个闭表达式属于类型" $tau "的表达式关系, 如果它计算出的结果属于类型"
      $tau "的值关系. 我们用最弱前条件定义表达式关系"
      (&: (SE $tau) (&-> $Expr $Prop)) ", 如下:"
      (MB (: (app (SE $tau) $e) $defeq (WpQ $e (SV $tau)))))
   (P "为了形式地定义开表达式的逻辑关系, 我们首先为定型上下文定义一个关系"
      (SG $cdotc) ". 直觉上, 一列值" $vvec
      "属于定型上下文" Γ "的关系, 如果" $vvec "中的每个值都属于" Γ
      "中与之对应的类型的值关系. 定型上下文关系的形式定义如下. 这里" $epsilon
      "是空的值列表."
      (MB (Tab "right center left"
               (list (app (SG $cdotc) $epsilon) $defeq $top)
               (list (appl (SG (&cm Γ (&: $x $tau))) $vvec $w) $defeq
                     (&* (app (SG Γ) $vvec) (app (SV $tau) $w))))))
   (P "设" (&cm Ξ Γ $e) "和" $tau "满足: " $e "的所有自由变量都在" Γ
      "的定义域中, 并且" Γ "或" $tau "中出现的所有自由类型变量都在" Ξ
      "中. 那么, 我们写" (: Ξ $\| Γ $vDash (&: $e $tau)) "来表示在定型上下文" Γ "和"
      Ξ "下, 表达式" $e "属于类型" $tau "的逻辑关系. 这个关系定义如下:"
      (MB (: Ξ $\| Γ $vDash (&: $e $tau) $defeq
             (: $forall (&cm Δ $vvec) $. (&vdash (app (SG Γ) $vvec) (app (SE $tau) $evx))))))
   (P "类型的值关系见" (Ref "fig-15") ". " $Fmrc
      "的类型系统的一个重要方面是它是直觉主义的, 即值 (例如函数参数) 可以被多次使用. "
      "因此, 所有类型的值关系都是" (Em "持续的")
      ", 从而是可复制的, 这一点至关重要. " (Ref "fig-15")
      "中的持续模态和附加条件" (Persistent Ψ) "就是为了确保值关系的持续性而加上的.")
   (P "类型变量的值关系由" Δ "给出. 一个值属于单位类型的关系, 如果它是" $unit
      ". 一个值属于自然数类型的关系, 如果它就是一个自然数; 布尔值的情形类似. "
      "一个值属于积类型的关系, 如果它是一个序对, 其分量分别属于各自类型的值关系. "
      "另一方面, 和类型" (&+ $tau $tau^) "的值要么是属于" $tau
      "的关系的值, 要么是属于" $tau^ "的关系的值. 递归类型的值关系是用Iris的守卫递归谓词定义的. "
      "一个值属于递归类型的关系, 如果它的形式为" (FoldE $w) ", 并且值" $w
      (Em "在计算的一步之后") "属于该递归类型的关系. 不过要注意, "
      "展开一个折叠的值需要一步计算. 一个内存位置属于引用类型" (TRef $tau)
      "的关系, 如果它" (Em "不变地") "存储着一个属于" $tau "的值关系的值.")
   ((Figure* #:id "fig-15")
    $Fmrc "的类型的一元值关系."
    (MB (Tab "right center left"
             (list (SV $X) $defeq (app Δ $X))
             (list (app (SV $unitType) $v) $defeq (&= $v $unit))
             (list (app (SV $NN) $v) $defeq (: $exists (&in $n $NN) $. (&= $v $n)))
             (list (app (SV $BB) $v) $defeq (&in $v (setE $true:k $false:k)))
             (list (app (SV (&c* $tau_1 $tau_2)) $v) $defeq
                   (∃ $v_1 $v_2 (&* (&= $v (tu0 $v_1 $v_2)) (app (SV $tau_1) $v_1) (app (SV $tau_2) $v_2))))
             (list (app (SV (&+ $tau_1 $tau_2)) $v) $defeq
                   (: (__ $Bigor (&in $i (setE $1 $2)))
                      (∃ $w (&* (&= $v (Ap $inj_i $w)) (app (SV $tau_i) $w)))))
             (list (app (SV (&-> $tau $tau^)) $v) $defeq
                   (Pers (pare (: $forall $w $. (&wand (app (SV $tau) $w) (app (SE $tau^) (Ap $v $w)))))))
             (list (app (SV (MuT $X $tau)) $v) $defeq
                   (: $mu Ψ $. (∃ $w (&conj (&= $v (FoldE $w)) (Later (app (SV $tau $DXP) $w))))))
             (list (app (SV (AllT $X $tau)) $v) $defeq
                   (Pers (pare (: $forall Ψ $. (&=> (Persistent Ψ) (app (SE $tau $DXP $XiX) (TApp $v)))))))
             (list (app (SV (TRef $tau)) $v) $defeq
                   (∃ $ell (&conj (&= $v $ell) $refinv))))))
   (P "一个值" $v "属于函数类型" (&-> $tau $tau^) "的关系, 如果每当把" $v
      "应用于一个属于" $tau "的关系的值" $w "时, 所得的表达式" (Ap $v $w)
      "都属于" $tau^ "的" (Em "表达式") "关系. 一个值属于类型" (AllT $X $tau)
      "的关系, 如果在被实例化时, 所得的" (Em "表达式") "属于" $tau
      "的表达式关系, 其中" $X "的解释取为任意一个" (Em "持续的") "谓词.")
   ((Lemma #:id "e-18.1")
    "设" $tau "是一个类型, 它的所有自由类型变量都出现在" Ξ "中. 此外, 设" $X
    "是一个满足" (&!in $X Ξ) "的类型变量, 并设" Δ "是" Ξ
    "中类型变量的一个解释. 那么"
    (MB (&dashvdash (app (SV $tau) $v) (app (SV $tau $DXP $XiX) $v)))
    "对于任意谓词" Ψ "和值" $v "成立.")
   ((proof) "对" $tau "的结构归纳.")
   ((Lemma #:id "e-18.2")
    "设" Γ "是一个定型上下文, 它的所有自由类型变量都出现在" Ξ "中. 此外, 设" $X
    "是一个满足" (&!in $X Ξ) "的类型变量, 并设" Δ "是" Ξ
    "中类型变量的一个解释. 那么"
    (MB (&dashvdash (app (SG Γ) $vvec) (app (SG Γ $DXP $XiX) $vvec)))
    "对于任意谓词" Ψ "和值的序列" $vvec "成立.")
   ((proof) "利用" (Ref "e-18.1") ", 对" Γ "的长度归纳.")
   ((Theorem #:id "e-18.3")
    (B "(一元逻辑关系的基本定理).") " 所有良类型的项都属于逻辑关系."
    (MB (Txt "若" $quad (TJ Γ $e $tau) $quad "则" $quad (: Ξ $\| Γ $vDash (&: $e $tau)))))
   ((proof)
    "对定型推导归纳. 所有情形都可以由" (Ref "sec-14.1")
    "中给出的最弱前条件的推理规则得出. 这里我们给出这个证明的几个情形."
    (Ul
     (Li "情形" (RN "T-alloc") ": 在这一情形中, 给定" (&: Δ (&-> Ξ $Val $Prop))
         "以及一列满足" (app (SG Γ) $vvec) "的值" $vvec ", 我们需要在假设"
         (MBL (Mtext "(65)") (WpQ $evx (SV $tau)))
         "的情况下证明下面的式子成立:"
         (MB (WpQ (Alloc $evx) $refpost))
         "我们把规则" (RN "wp-bind") "与上面的假设 (65) 一起使用. 因此, 我们需要证明: 给定某个满足"
         (MBL (Mtext "(66)") (app (SV $tau) $v))
         "的任意值" $v ", 我们有"
         (MB (WpQ (Alloc $v) $refpost))
         "我们接着应用规则" (RN "wp-alloc") ", 它要求我们证明:"
         (MB (Later (: $forall $ell^ $. (&wand (&\|-> $ell^ $v) (WpQ $ell^ $refpost)))))
         "这很容易由规则" (RN "wp-val") "和" (RN "Inv-alloc")
         "以及上面的假设 (66) 得出.")
     (Li "情形" (RN "T-rec") ": 在这一情形中, 给定" (&: Δ (&-> Ξ $Val $Prop))
         "以及一列满足" (app (SG Γ) $vvec) "的值" $vvec ", 我们需要在假设"
         (MBL (Mtext "(67)")
              (: $forall (&cm $v $u) $.
                 (&wand (&* (app (SV $tau) $v) (app (SV (&-> $tau $tau^)) $u))
                        (WpQ (SubstM (@ $evx) (list $v $u) (list $x $f)) (SV $tau^)))))
         "的情况下证明下面的式子成立:"
         (MB (WpQ $recf (Bind $x (Pers (pare (: $forall $w $. (&wand (app (SV $tau) $w)
                                                                     (app (SE $tau^) (Ap $x $w)))))))))
         "由规则" (RN "wp-val") ", 只需证明"
         "{原注: 我们可以引入持续模态, 因为所有的假设都是持续的.}:"
         (MB (: $forall $w $. (&wand (app (SV $tau) $w) (app (SE $tau^) (Ap (@ $recf) $w)))))
         "注意调用递归函数的操作语义. 表达式"
         (MB (Ap (@ $recf) $w))
         "在一步计算中归约为表达式"
         (MB (SubstM (@ $evx) (list $w $recf) (list $x $f)))
         "因此, 如果我们知道" (app (SV (&-> $tau $tau^)) $recf)
         "成立, 就可以用上面的假设 (67) 完成证明. 然而, 这恰恰是我们要证明的, "
         "但关键在于我们只在" (Em "一步计算之后")
         "才需要它, 直觉上这是因为递归调用只能发生在函数体内, 即在当前调用之后. "
         "因此, 为完成证明, 我们使用Löb规则. 于是我们可以假设下面的Löb归纳假设 (IH)."
         (MBL (Mtext "(IH)")
              (Later (: $forall $w $. (&wand (app (SV $tau) $w) (app (SE $tau^) (Ap (@ $recf) $w))))))
         "我们用规则" (RN "wp-rec") "完成证明, 它要求我们对某个满足"
         (app (SV $tau) $w) "的任意值" $w "证明下面的式子:"
         (MB (Later (WpQ (SubstM (@ $evx) (list $w $recf) (list $x $f)) (SV $tau^))))
         "这很容易由我们的假设以及上面的Löb归纳假设 (IH) 得出.")
     (Li "情形" (RN "T-tlam") ": 在这一情形中, 给定" (&: Δ (&-> Ξ $Val $Prop))
         "以及一列满足" (app (SG Γ) $vvec) "的值" $vvec ", 我们需要在假设"
         (MBL (Mtext "(68)")
              (: $forall Ψ $. (&vdash (app (SG Γ $DXP $XiX) $vvec) (WpQ $evx (SV $tau^ $DXP $XiX)))))
         "的情况下证明下面的式子成立:"
         (MB (WpQ (TLam $evx)
                  (Bind $x (Pers (pare (: $forall Ψ $. (&=> (Persistent Ψ)
                                                            (app (SE $tau $DXP $XiX) (TApp $v)))))))))
         "由于" (TLam $evx) "是一个值, 我们使用规则" (RN "wp-val")
         ". 因此, 对于某个满足" (Persistent Ψ) "的任意但固定的" Ψ
         ", 只需证明下面的式子:"
         (MB (app (SE $tau $DXP $XiX) (TApp (@ (TLam $evx)))))
         "注意这里我们可以引入持续模态, 因为我们的假设都没有断言任何所有权. "
         "展开上面公式中的表达式关系可知, 我们需要证明:"
         (MB (WpQ (TApp (@ (TLam $evx))) (SV $tau $DXP $XiX)))
         "为了证明这一点, 我们应用规则" (RN "wp-Tlam") ", 结果需要证明:"
         (MB (Later (WpQ $evx (SV $tau $DXP $XiX))))
         "最后, 我们可以借助假设 (68) 完成证明. 我们只需在已有"
         (app (SG Γ) $vvec) "的情况下证明" (app (SG Γ $DXP $XiX) $vvec)
         ". 而这由" (Ref "e-18.2") "得出.")))
   ((Lemma #:id "e-18.4")
    (B "(一元逻辑关系的充分性).") " 设" $e "是一个满足" (app (SE $tau) $e)
    "的表达式. 那么" $e "是安全的, 即" (Safe $e) ".")
   ((proof) "这个引理是充分性定理的直接推论, 参见 " (Cites 8) ".")
   ((Theorem #:id "e-18.5")
    (B "(一元逻辑关系的可靠性).") " " $Fmrc "的所有闭的良类型程序都是安全的:"
    (MB (Txt "若" $quad (TJX $cdotc $cdotc $e $tau) $quad "则" $quad (Safe $e))))
   ((proof)
    "由一元逻辑关系的基本定理, 即" (Ref "e-18.3") ", 我们知道"
    (MB (: $cdotc $\| $cdotc $vDash (&: $e $tau)))
    "展开一元逻辑关系的定义, 我们得到"
    (MB (: $forall (&cm Δ $vvec) $.
           (&vdash (app (SG $cdotc Δ $cdotc) $vvec) (app (SE $tau Δ $cdotc) $evx))))
    "我们取" (&= Δ $empty) "和" (&= $vvec $epsilon) ", 这给出"
    (MB (&vdash (app (SG $cdotc $empty $cdotc) $epsilon)
                (app (SE $tau Δ $cdotc) (Subst $e $epsilon $epsilon))))
    "它立即化简为" (app (SE $tau Δ $cdotc) $e) ". 由" (Ref "e-18.4")
    "{译注: 原文此处写作Theorem 18.4, 实为引理.}, 我们得到" (Safe $e) ", 这正是所要证的.")
   (P "本章给出的逻辑关系模型是模块化的. 例如, 一个类型为" (&-> $tau $tau^)
      "的良类型函数 (由基本定理, 它属于逻辑关系) 可以应用于任何属于" $tau
      "的逻辑关系的表达式, 而结果属于" $tau^
      "的逻辑关系. 另一方面, 我们的逻辑关系模型是用无类型表达式来定义的. "
      "这意味着我们的逻辑关系模型可以用来证明混合了良类型代码与无类型代码的程序的安全性, "
      "只要我们证明无类型代码是" (Em "语义上良类型的")
      ", 即无类型代码属于相应类型的逻辑关系. 作为一个" (Em "不")
      "是良类型但在语义上是良类型的程序的例子, 考虑下面的程序:"
      (MB (Prog (: Λ Λ $lp0
                   (Lam $f (Lam $x (Lam $g (Lam $y
                     (split2 $let:k (&:= $l (Alloc $true:k)) $in:k
                             (Seq (Fork (Store $l $false:k)) $)))))))
                (Ind 10 (If (Deref $l)
                            (Seq (Ap (Mi "waitfor") $l) (Store $l $x) (Ap $inj_1 (par0 (Ap $f $l))))
                            (: (Seq (Store $l $y) (Ap $inj_2 (par0 (Ap $g $l))))
                               $rp0)))))
      "其中"
      (MB (: (Mi "waitfor") $defeq (Rec $f $x (If (Deref $x) (Ap $f $x) $unit)))))
   (P "这个程序在句法上不具有类型"
      (MB (: $forall $X $. $forall $Y $.
             (&-> (@ (&-> (TRef $X) $X)) $X (@ (&-> (TRef $Y) $Y)) $Y (&+ $X $Y))))
      "但它在" (Em "语义上")
      "具有这个类型. 这个程序分配一个布尔引用, 并用它来非确定性地调用" $f "或" $g
      ". 在每种情况下, 它都会先把已经分配好的引用改为适当类型的给定值, "
      "再把它传给所选的函数. 如果决定调用第一个函数, 即另一个线程在竞争中没有成功, "
      "它就会等待另一个线程结束. 这是为了确保写入引用" $l "的另一个线程不会在之后的某个时刻破坏"
      $l "的内容. 尽管这个程序在句法上不是良类型的, 但可以证明上面的程序在语义上具有给定的类型. "
      "因此, 这个程序可以" (Em "安全地") "与任何其他具有兼容类型的 (句法上或语义上) "
      "良类型程序链接.")
   (H3* "上下文精化的二元逻辑关系" #:id "sec-18.3")
   (P "在 " (Cites 17) " 中, 作者还为" $Fmrc
      "定义了一个二元逻辑关系模型, 并证明了逻辑相关蕴涵上下文精化.")
   (P "一元情形中的许多思想可以沿用到二元情形, 例如, 二元的值解释是一元值解释的直接修改. "
      "然而, 表达式解释则相当不同: 在一元情形中, 使用一个简单的最弱前条件定义就足够了, "
      "但现在, 在二元情形中, 难点在于找到一种方法把两个 (不同的) 表达式联系起来. "
      "在本节中, 我们概述如何定义关系模型的关键思想. "
      "我们不给出二元逻辑关系的完整定义, 而是请读者参阅 " (Cites 17) ".")
   (P "在关系模型中, 目标是定义一个逻辑关系, 使得如果" $e "与" $e^ "逻辑相关, 那么"
      $e "在上下文中精化" $e^ ". 我们常把" (Q "在左边") "的表达式" $e
      "称为实现方的表达式, 把" (Q "在右边") "的表达式" $e^
      "称为规约方的表达式. 为了定义关系模型, 我们需要一种方法来指称规约方"
      (Q "即将执行") "的程序 (的堆和不同线程). 两个表达式相关的直觉定义如下:")
   (Blockquote
    (P (Em "一个表达式" $e " (实现方) 与一个表达式" $e^ " (规约方) 相关, 如果我们有:"))
    (MB (Tab "left"
             (list (: $forall (&cm $j $K) $.
                      (&wand (Q "线程" $j "即将执行" (Plug $K $e^)) $)))
             (list (Ind 2 (WpQ $e (: $exists $v^ $. (Q "线程" $j "即将执行" (Plug $K $v^)))))))))
   (P $e "与" $e^ "之间的这个关系读作: 如果在规约方, 线程" $j
      "即将在某个求值上下文" $K "下执行" $e^ ", 并且" $e "归约为一个值, 那么存在一个值"
      $v^ ", 使得规约方即将执行" (Plug $K $v^) ". 换言之, 每当" $e
      "归约为一个值时, 我们就知道" $e^ "也已经归约为" $v^
      ". 显式地对执行规约方的线程" $j "进行量化, 是为了支持线程局部的推理. "
      "我们对表达式即将在其下执行的求值上下文" $K
      "进行量化, 是为了支持关于求值上下文的模块化推理.")
   (P "现在的目标是能够形式化" (Q "线程" $j "即将执行" (Plug $K $e^))
      ". 为此, 我们首先定义幺半群:"
      (MB (Tab "right center left"
               (list (RLabel "Heap") $defeq (app $Auth (&fin $Loc (@ (app $Ex $Val)))))
               (list (RLabel "Tpool") $defeq (app $Auth (&fin $NN (@ (app $Ex $Expr))))))))
   (P "令" (&cm $gamma^_h $gamma^_tp) "分别为" (RLabel "Heap")
      "{原注: 注意这与用来定义标准的" $\|-> "谓词的资源代数是同一个. "
      "因此我们现在有它的两个实例, 一个是" $gamma_h
      ", 用于跟踪实现方的堆, 另一个是" $gamma^_h ", 用于跟踪规约方的堆.}"
      "和" (RLabel "Tpool") "的实例, 我们现在定义下面的命题:"
      (MB (Tab "right center left"
               (list (appl $SpecConf $sigma $ev) $defeq
                     (&* (Own (: $bul (app $res $sigma)) $gamma^_h)
                         (Own (: $bul (app $fpfnOf $ev)) $gamma^_tp)))
               (list (: $ell $mapsto_s $v) $defeq (Own (: $cir (bra0 (&\|-> $ell $v))) $gamma^_h))
               (list (: $j $Mapsto_s $e) $defeq (Own (: $cir (bra0 (&\|-> $j $e))) $gamma^_tp))))
      "其中"
      (MB (: (appl $fpfnOf $e_1 $..h $e_n) $defeq
             (setI (tu0 $i $e_i) (&<= $1 $i $n)))))
   (P "这里" $rho "是一个配置, 即由堆和线程池构成的序对" (tu0 $sigma $ev)
      ". 直觉是, " (app $SpecConf $rho) "是规约方所处的 (唯一的) 配置. 命题"
      (: $j $Mapsto $e) "和" (: $ell $mapsto_s $v)
      "只是规定了对规约方一个线程的执行或一个内存位置的独占所有权. "
      "自然, 这要求这些命题是独占的.")
   (P "此外, 我们使用下面的不变式来表达规约方处于从某个初始配置可达的配置中:"
      (MB (: (app $SpecCtx $rho) $defeq
             (Inv (∃ $rho^ (&conj (app $SpecConf $rho^) (: $rho $->tp* $rho^)))
                  (: $N:script $. (It "sc")))))
      "有了这些工具, 就可以把表达式关系定义为:"
      (MB (Tab "left"
               (list (: (appl (SE $tau) $e $e^) $defeq
                        (: $forall (&cm $rho $j $K) $.
                           (&wand (&* (app $SpecCtx $rho) (: $j $Mapsto (Plug $K $e^))) $))))
               (list (Ind 6 (WpQ $e (Bind $v (∃ $v^ (&* (: $j $Mapsto (Plug $K $v^))
                                                        (appl (SV $tau) $v $v^))))))))))
   (P "上面的表达式关系说的是, " $e "和" $e^
      "是相关的, 如果下面的条件成立: 对于任何即将在某个求值上下文" $K "下执行" $e^
      "的线程" $j ", 求值" $e "都是安全的, 并且每当" $e "归约为一个值" $v
      "时, 我们就知道" $e^ "也已经在线程" $j "中, 在求值上下文" $K
      "下, 被求值为某个值" $v^ ". 此外, 我们知道" $v "和" $v^
      "将作为关联" $e "和" $e^ "的那个类型的值而相关. 因此, 本质上, 两个表达式" $e "和"
      $e^ "在类型" $tau "上相关, 如果每当" $e "归约为一个值时, " $e^
      "也归约为一个值 (无论它是在什么情况下被求值的), 并且所得的值在类型" $tau "上相关.")
   (P "现在可以为" $Fmrc "定义二元逻辑关系, 记作"
      (: Ξ $\| Γ $vDash (&: (: $e $<=_log $e^) $tau)) ", 如下:"
      (MB (: Ξ $\| Γ $vDash (&: (: $e $<=_log $e^) $tau) $defeq
             (: $forall (&cm $vvec $vvec^ Δ) $.
                (&vdash (appl (SG Γ) $vvec $vvec^)
                        (appl (SE $tau) $evx (Subst $e^ $vvec^ $xv))))))
      "其中" $xv "是" Γ "的定义域.")
   (P "关于值关系的定义, 以及该逻辑关系在证明有挑战性的上下文精化中的应用, 参见 "
      (Cites 17) ".")
   ))
