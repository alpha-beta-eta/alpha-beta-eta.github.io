#lang racket
(provide cats_for_pl_p8)
(require "cats_for_pl_defs.rkt")
;local notation
(define $ell (Mi "&ell;"))
(define $ell^ (&prime $ell))
(define $ell_1 (_ $ell $1))
(define $ell_2 (_ $ell $2))
(define $lowast (Mi "&lowast;"))
(define $_ (Mi "_"))
(define $Rel (Bf "Rel"))
(define $Var (Mi "Var"))
(define $Val (Mi "Val"))
(define $Int (Mi "Int"))
(define $Sh (Mi "Sh"))
(define $colim (Mi "colim"))
(define $im (Mi "im"))
(define $d*:id (Mi "&middot;"))
(define $<=:id (Mi "&le;"))
(define $sigma_1^ (_prime $sigma $1))
(define $sigma_2^ (_prime $sigma $2))
(define $~_l (_ $~ $ell))
(define $~_L (_ $~ $L))
(define $~_R (_ $~ $R))
(define $simeq (Mo "&simeq;"))
(define $!sub (Mo "&nsub;"))
(define-infix*
  (&~_l $~_l)
  (&~_L $~_L)
  (&~_R $~_R)
  (&simeq $simeq)
  (&!sub $!sub))
(define (Sh X) (app $Sh X))
(define (Open X) (app $OOOO X))
(define $f^* (^ $f $lowast))
(define $f_* (_ $f $lowast))
(define $i^* (^ $i $lowast))
(define $i_* (_ $i $lowast))
(define $j^* (^ $j $lowast))
(define $j_* (_ $j $lowast))
(define $f^-1 (inv $f))
(define $i^-1 (inv $i))
(define $i^*F (: $i^* $F))
(define $i_*i^* (&compose $i_* $i^*))
(define $*set (setE $lowast))
;restriction f|_A
(define $bar (Mo "|" #:attr* '((stretchy "false") (lspace "0") (rspace "0"))))
(define (Res f A) (: f (_ $bar A)))
(define (Fam x i I) (_ (setE x) (∈ i I)))
;upward closure
(define $up (Mo "&uarr;" #:attr* '((form "prefix") (stretchy "false") (lspace "0") (rspace "0"))))
(define (Up . x*) (apply : $up x*))
;security policies, the subspaces P_<l> and P_.<l>, and the two monads
(define (Pol l) (ang0 l))
(define $Pol (Pol $ell))
(define $bul:id (Mi "&bull;"))
(define $rArr:id (Mi "&rArr;"))
(define (P_ l) (_ $P (Pol l)))
(define (P. l) (_ $P (: $bul:id (Pol l))))
(define $P_l (P_ $ell))
(define $P.l (P. $ell))
(define (Trans A #:l [l $ell]) (&rArr (Pol l) A))
(define (Seal A #:l [l $ell]) (&blackbullet (Pol l) A))
(define $Trans (: $Pol $rArr:id))
(define $Seal (: $Pol $bul:id))
(define $eta_=> (_ $eta $rArr:id))
(define $eta_* (_ $eta $bul:id))
(define $bool (Pid "bool"))
(define (pushout B A C) (: B (_ $sqcup A) C))
;links to the solutions and exercises of this chapter
(define (SolE n) (ERef "解答" n))
(define (ExE n) (link (string-append "ex-19-" n) "练习" n))
;a pair of parallel arrows labelled p and q
(define $pq
  (Tab #:attr* '((rowspacing "0")) "center"
       (list (^^ $--> $p)) (list (^^ $--> $q))))
(define (Equalizer A e B C)
  (: (Func A e B) $sp $pq $sp C))
(define $sp (Mspace #:attr* '((width "0.3em"))))
(define (wide x) (: $sp x $sp))
(define $~:id (Mi "&Tilde;"))
(define (mon l) (app (: (@ $i_*i^*) $A) (P_ l)))
;two commuting squares with an isomorphism sign between them
;nodes: top left, top right, bottom left, bottom right; labels: top, left, right, bottom
;w1* w2* are the node widths, d the horizontal distance
(define (two-squares n* m* l* k* #:w1 [w1* '(46 20 18 84)] #:w2 [w2* '(46 20 18 40)] #:d [d 150])
  (define (square n* w* x0 k)
    (for/list ((n (in-list n*)) (w (in-list w*)) (i (in-naturals)))
      (cons (+ k i) (N (+ x0 (* d (modulo i 2))) (if (< i 2) 30 110) n #:w w))))
  (define (edges k l*)
    (list (E k (+ k 1) (car l*)) (E k (+ k 2) (cadr l*) #:side 1 #:d 16)
          (E (+ k 1) (+ k 3) (caddr l*) #:d 16) (E (+ k 2) (+ k 3) (cadddr l*) #:side 1)))
  (define x (+ 70 d 58))
  (apply CD (+ x 52 d 50) 140
         `((iso . ,(N x 70 $cong #:w 20)) ,@(square n* w1* 70 0) ,@(square m* w2* (+ x 52) 4))
         (append (edges 0 l*) (edges 4 k*))))
(define seal-nodes
  `((pa . ,(N 60 30 (&c* $P_l $A) #:w 60)) (a . ,(N 200 30 $A #:w 16))
    (p . ,(N 60 110 $P_l #:w 34)) (s . ,(N 200 110 (Seal $A) #:w 44))))
;A --f--> B --g--> C with a curved composite h above; w1 w2 w3 are node widths, d the arrow length
(define (row-diagram A B C f g h w1 w2 w3 d)
  (define x1 (+ 20 (/ w1 2)))
  (define x2 (+ x1 (/ w1 2) d (/ w2 2)))
  (define x3 (+ x2 (/ w2 2) d (/ w3 2)))
  (define c (n2s (/ (+ x1 x3) 2)))
  (CD (+ x3 (/ w3 2) 20) 120
      `((a . ,(N x1 95 A #:w w1)) (b . ,(N x2 95 B #:w w2)) (c . ,(N x3 95 C #:w w3)))
      (E 'a 'b f) (E 'b 'c g)
      (Draw (:path (format "M ~a 80 Q ~a -10 ~a 80" (n2s x1) c (n2s x3)) #:arrow? #t)
            (:math (/ (+ x1 x3) 2) 20 #:w 90 #:h 24 h))))
(define (colored c x) (Span #:attr* `((style ,(string-append "color: " c))) x))
(define (blue n) (colored "deepskyblue" (Bf n)))
(define (orange n) (colored "darkorange" (Bf n)))
(define cats_for_pl_p8
  (list
   (H2. #:id "ch-19" "范畴论的无干扰性")
   (P (Note "本章由Bex Golovanov撰写.")
      "无干扰性是形式化安全中的一种性质, 用以确立私有信息相对于公开信息的安全性. "
      "本质上, 如果公开可观察的操作不依赖于私有信息, 那么一个程序/语言/协议就满足无干扰性; "
      "使用私有数据的行为对于公开数据没有可区分的影响.")
   (P "这个性质非常强, 而且几乎总是太强了. 人们可能会因此想要研究用于推理无干扰性的不同模型, "
      "以期得到一个弱化的 (但仍然形式化的) 版本. 正如本学期开始时所提到的, "
      "理解一个问题的答案很少会是将其范畴化. 但是何不试一试呢?")
   (P "在本章中, 我们探索Sterling和Harper通过层语义处理无干扰性的方法, 见他们的题为"
      (I "Sheaf Semantics of Termination-Insensitive Noninterference") "的论文. "
      (Note "我们不涉及任何与终止, 敏感性或其缺失有关的内容. "
            "我们的探索也仅限于论文的第6页和第7页, 以及第12页上的一个观察, "
            "我们将在本章末尾证明它."))
   (P "本章中的范畴论主要是层论的; 内容几乎完全自足. "
      "资料来源和补充读物可见于这份课程讲义, MacLane和Moerdijk的"
      (I "Sheaves in Geometry and Logic") "的第I章和第II章, Emily Riehl的"
      (I "Category Theory in Context") ", 当然还有ncatlab.org.")
   (H3. #:id "sec-19.1" "信息流基础")
   (P "本节介绍一些围绕信息流的形式推理的术语和基本想法. 我们从" (Em "安全格")
      "的概念开始. 最简单的形式是集合" (&= $LLLL (setE $L $H)) ", 其中" (&<= $L $H)
      ", " $L "代表低安全性 (或者说公开) 数据, 而" $H "代表高安全性 (或者说秘密) 数据.")
   (P "就编程而言, 思考这个格的一种方式是用某个" (∈ $ell $LLLL) "来" (Q "标记") "变量, 例如"
      $x_L "表示" $x "是一个低安全性变量. 这种标记可以用" (Em "安全类型")
      "实现. 例如, 如果我们想要在这个框架里谈论具有类型" $Int "的" $x_L ", 我们会说" $x
      "具有类型" (_ $Int $L) ", 其中" (_ $Int $L) "代表公开的整数.")
   (P "在处理信息流时, 理想情况下我们希望对于公开 (可观察) 数据的使用不会透露任何关于秘密数据的信息. "
      "这一点最强的陈述是要求公开数据永不依赖于秘密数据, 通常称为无干扰性.")
   ((Def "86" (list $ell "-等价"))
    "令" (func $L $Var $LLLL) "是从变量" $x "到安全格" $LLLL "的元素" $ell "的一个" (Em "标记") "." (Br)
    "一个状态" (func $sigma $Var $Val) "将变量映射到值. 两个状态" (&cm $sigma $sigma^)
    "是" (Em $ell "-等价的") ", 记作" (&~_l $sigma $sigma^) ", 如果对于所有" (&<= $ell^ $ell)
    ", 若" (&= (app $L $x) $ell^) ", 则" (&= (app $sigma $x) (app $sigma^ $x))
    ". 这个要求等价于对于所有" $x "有" (&<= (app $L $x) $ell)
    ", 我们可以将其解释为" $x "是" (Q "相对于" $ell "公开的") ". "
    (TNote "确切地说, 这个要求等价于对于所有满足" (&<= (app $L $x) $ell) "的" $x
           "有" (&= (app $sigma $x) (app $sigma^ $x)) "."))
   ((Def "87" "无干扰性")
    "一个程序" $alpha "满足" (Em "无干扰性") ", 如果对于任意的状态" (&cm $sigma_1 $sigma_2)
    ", 只要" (&~_L $sigma_1 $sigma_2) "并且" (Func $sigma_1 $alpha $sigma_1^) ", "
    (Func $sigma_2 $alpha $sigma_2^) ", 就有" (&~_L $sigma_1^ $sigma_2^)
    ". 如果初始状态在所有公开的值上一致, 那么相应的后状态也应该在所有公开的值上一致.")
   (P "令" $Rel "是以集合为对象, 以关系" (&sube $~_R (&c* $A $B)) "为态射" (&~_R $A $B)
      "的范畴. 我们可以将" $ell "-等价想成是" $Rel "中的一个态射, 其中" (&~_l $sigma $sigma^)
      "的意思是" (: (∈ (tu0 $sigma $sigma^) $~_l) $sube (&c* $Sigma $Sigma^))
      ", 而" (&cm $Sigma $Sigma^) "是状态的集合. 既然函数" (func $f $A $B) "可以表示为图像"
      (&sube $f (&c* $A $B)) ", 其中如果" (&= (app $f $a) $b) "就有" (∈ (tu0 $a $b) $f)
      ", 我们可以认为函数也是关系, 所以" (func $alpha $Sigma $Sigma^) "也是" $Rel "中的一个态射.")
   (P "于是, 无干扰性可以理解为要求以下的图交换:"
      (CD 240 130
          (grid 150 80 #:x0 45 #:y0 30 #:w 24
                `((a ,$sigma_1) (b ,$sigma_2))
                `((c ,$sigma_1^) (d ,$sigma_2^)))
          (E 'a 'b $~_l) (E 'b 'a) (E 'c 'd $~_l) (E 'd 'c)
          (E 'a 'c $alpha #:side 1) (E 'b 'd $alpha)))
   (P "这个性质也称为" $sigma_1 "和" $sigma_2 "相对于公开的值是" (Em "不可区分的") ".")
   (P "这个不可区分性性质等价于要求任何从某个类型" $tau_H "到类型" $tau_L
      "的映射都是常值的. 这个定义的一种刻画如下:")
   ((Env "命题" "19.1.1")
    "对于任意的封闭函数" (!- $d*:id (&: $f (&-> $tau_H $tau_L))) ", 存在一个封闭的"
    (!- $d*:id (&: $v $tau_L)) "使得" (&simeq $f (Lam $_ $v)) ", 意即" $f
    "观察 (外延) 等价于一个取常值" $v "的函数.")
   (H3. #:id "sec-19.2" "范畴论背景大杂烩")
   (P "在本节中, 我们解释理解Sterling和Harper的构造所需的各种各样的范畴论概念.")
   (H4. #:id "sec-19.2.1" "格与逻辑")
   ((Def "88" "格")
    "一个格" $LLLL "是一个具有所有的" (Em "交") "和" (Em "并") "的偏序集."
    (Ul (Li "两个元素" (∈ $l $k $LLLL) "有一个" (Em "交") ", 如果存在一个" (∈ $m $LLLL)
            "使得" $m "是" $l "和" $k "的最大下界. 对称地, " (Em "并") "是最小上界.")
        (Li "具有所有的交和并意味着对于格中的任意一对元素, 你都可以找到一个最大下界以及一个最小上界. "
            "这个性质也可以表述为具有所有的二元积和所有的二元余积."))
    "一个具有" $Zero "和" $One " (唯一的始对象和终对象) 的格具有所有的有限极限和所有的有限余极限.")
   (P "直觉主义命题逻辑可以被想成是一个" (Em "Heyting代数") $H ", 它是一个具有" $Zero "和" $One
      "的格, 并且对于每一对" (&cm $x $y) "都有一个指数对象" $y^x ", 通常写作" (&rArr $x $y)
      ". 析取和合取分别是并和交, 分别以始对象" $Zero "和终对象" $One "为单位元. 也就是说, "
      (MB (split4 (: (&= (&disj $x $Zero) $x) $cm) (&= (&conj $x $One) $x)) "."))
   (P "一个" (Em "分配格") "是这样一个格, 其中"
      (MB (&= (&conj $x (@disj $y $z)) (&disj (@conj $x $y) (@conj $x $z))))
      "对于所有" (∈ $x $y $z $LLLL) "成立. 这个恒等式也蕴涵着其对偶, "
      (&= (&disj $x (@conj $y $z)) (&conj (@disj $x $y) (@disj $x $z))) ".")
   (P "指数对象" (&rArr $x $y) "对应于蕴涵. 用上述语言写出我们通常的图,"
      (CD 220 120
          `((a . ,(N 50 24 (&conj $z $x) #:w 44)) (b . ,(N 50 96 (&conj $y^x $x) #:w 50))
            (c . ,(N 170 96 $y #:w 16)))
          (E 'a 'b) (E 'a 'c) (E 'b 'c))
      "我们可以用以下条件刻画" $y^x "或者说" (&rArr $x $y) ":"
      (MB (split4 (&<= (&conj $z $x) $y) $<==> (&<= $z (&rArr $x $y))))
      "我们可以将" (&rArr $x $y) "解释为满足" (&<= (&conj $z $x) $y) "的" $z
      "的最小上界. Heyting代数中的否定可以用" (Q "蕴涵荒谬") "的方式定义:"
      (MB (&:= (: $neg $x) (&rArr $x $Zero)))
      "根据我们对于" $rArr:id "的定义, 这意味着"
      (MB (split4 (&<= $y (: $neg $x)) $<==> (&= (&conj $y $x) $Zero)) ",")
      "这里我们有的是" (Mi "=") "而不是" (Mi "&le;") ", 因为" $Zero "是始对象. "
      (Note "对于" (Q "什么是拓扑?") "这个问题的一个另类的 (被诅咒的) 回答是: 拓扑" (Em "就是")
            "你在其上定义层的东西, 而层" (Em "就是") "你在其上定义上同调的东西, "
            "所以你真正应该问的问题是, 什么是上同调?"))
   ((Def "89" "拓扑")
    "集合" $X "上的一个" (Em "拓扑") "可以定义为由" $X "的子集构成的一个集合" $TTTT
    ", 其元素称为" (B "开集") ", 并且满足以下公理:"
    (Ol (Li "空集和" $X "自身属于" $TTTT ".")
        (Li $TTTT "的成员的任意并属于" $TTTT ".")
        (Li $TTTT "的任意有限个成员的交属于" $TTTT ".")))
   (P "对于一个拓扑空间" $X ", " $X "的所有开集的集合, 记作" (Open $X)
      ", 构成了一个Heyting代数. 这意味着我们可以用任意的拓扑空间" $X
      "来为直觉主义命题演算建模, 办法是查看相关联的集合" (Open $X) ".")
   ((Def "90" "格的特殊子集")
    (Ul (Li "偏序集" (tu0 $PPPP $<=:id) "上的一个" (Em "上集") $U "是向上封闭的: 如果"
            (∈ $x $U) "且" (&<= $x $z) ", 那么" (∈ $z $U) ".")
        (Li "对称地, " $PPPP "上的一个" (Em "下集") $U "是向下封闭的: 如果" (∈ $x $U) "且"
            (&<= $z $x) ", 那么" (∈ $z $U) ".")
        (Li $PPPP "上的一个" (Em "滤子") $FFFF "是一个上集, 并且满足额外的条件: "
            $FFFF "的每个有限子集在" $FFFF "中都有一个下界 (滤子在有限交下封闭). "
            (Note "作为一个" (Em "不是") "滤子的上集的例子, 考虑12的因子按照整除排序构成的格. 由"
                  (&= $U (setE $4 $6 (Mn "12"))) "定义的上集不是滤子, 因为4和6的交 (在这种情况下是gcd) 是2, "
                  "它不包含在" $U "之中. 与之形成对比的是, " (setE $6 (Mn "12")) "满足滤子的要求."))))
   ((Env "例子" "19.2.1")
    "回忆一下, 自然数" $NN "在整除性下构成一个偏序集, 以下是60的因子的Hasse图, "
    "其中蓝色的数字是由6生成的上集的元素 (在这种情况下这个上集也是一个滤子), "
    "而橙色的是由10生成的下集的元素."
    (CD 260 290
        `((n60 . ,(N 130 20 (blue "60") #:w 24))
          (n12 . ,(N 70 80 (blue "12") #:w 24)) (n20 . ,(N 130 80 (Mn "20") #:w 24))
          (n30 . ,(N 190 80 (blue "30") #:w 24))
          (n4 . ,(N 40 142 $4 #:w 24)) (n6 . ,(N 100 142 (blue "6") #:w 24))
          (n10 . ,(N 160 142 (orange "10") #:w 24)) (n15 . ,(N 220 142 (Mn "15") #:w 24))
          (n2 . ,(N 70 204 (orange "2") #:w 24)) (n3 . ,(N 130 204 $3 #:w 24))
          (n5 . ,(N 190 204 (orange "5") #:w 24))
          (n1 . ,(N 130 268 (orange "1") #:w 24)))
        (E 'n60 'n12 #:head? #f) (E 'n60 'n20 #:head? #f) (E 'n60 'n30 #:head? #f)
        (E 'n12 'n4 #:head? #f) (E 'n12 'n6 #:head? #f)
        (E 'n20 'n4 #:head? #f) (E 'n20 'n10 #:head? #f)
        (E 'n30 'n6 #:head? #f) (E 'n30 'n10 #:head? #f) (E 'n30 'n15 #:head? #f)
        (E 'n4 'n2 #:head? #f) (E 'n6 'n2 #:head? #f) (E 'n6 'n3 #:head? #f)
        (E 'n10 'n2 #:head? #f) (E 'n10 'n5 #:head? #f)
        (E 'n15 'n3 #:head? #f) (E 'n15 'n5 #:head? #f)
        (E 'n2 'n1 #:head? #f) (E 'n3 'n1 #:head? #f) (E 'n5 'n1 #:head? #f)))
   ((Def "91" "Alexandroff拓扑")
    (Em "Alexandroff拓扑") "是预序集的底层集合上的一个自然的拓扑, 其中开集是上集. "
    (Note "(伏笔): 如果我们将偏序集" $PPPP "上的滤子" $FFFF "按照包含关系排序, "
          "那么滤子的集合就成为一个偏序集. "
          "这将意味着这里可以定义一个Alexandroff拓扑, 由滤子的上集构成."))
   (P "让我们检查一下这个定义满足开集的公理.")
   ((Env "命题" "19.2.2")
    "偏序集" $PPPP "的上集满足以下公理:"
    (Ol (Li "空集和" $PPPP "自身是上集.")
        (Li "上集在任意并下封闭.")
        (Li "上集在有限交下封闭.")))
   (Proof
    (Ol (Li $empty:set "是上集, 这空洞地成立; 没有元素需要检查. 对于" $PPPP ", 设"
            (∈ $x $PPPP) "且" (&<= $x $y) ". 那么" (∈ $y $PPPP) ", 因为" $PPPP "就是整个集合.")
        (Li "令" (Fam $U_i $i $I) "是一集上集. 我们希望证明" (Union (∈ $i $I) $U_i)
            "是一个上集. 设" (∈ $x (Union (∈ $i $I) $U_i)) "且" (&<= $x $y)
            ". 那么对于某个" (∈ $j $I) "有" (∈ $x $U_j) ". " $U_j "是上集且" (&<= $x $y)
            ", 所以" (∈ $y $U_j) ". 那么" (∈ $y (Union (∈ $i $I) $U_i))
            ", 所以上集的任意并也是一个上集.")
        (Li "令" (&cm $U $V) "是上集. 我们想要证明" (&cap $U $V) "是一个上集. 设"
            (∈ $x (&cap $U $V)) "且" (&<= $x $y) ". 那么" (∈ $x $U) "且" (∈ $x $V) ". 既然" $U
            "和" $V "都是上集且" (&<= $x $y) ", 我们有" (∈ $y $U) "和" (∈ $y $V) ". 那么"
            (∈ $y (&cap $U $V)) "! 所以上集在有限交下也是封闭的.")))
   (H4. #:id "sec-19.2.2" "层")
   (P "在关于层语义的那一章里, 我们定义了" (Em "覆盖结构") " (coverage), 它被定义为"
      "具有共同陪域" $c "的态射族和" $CCCC "的对象" $c "之间的一个关系" $T ". 如果一个族"
      (setE (func $f_i $c_i $c)) "和对象" $c "处于" $T "之中, 那么" (setE (func $f_i $c_i $c))
      "就是" $c "的一个" $T "-覆盖. " $T "应满足的条件可见于前述的那一章. "
      "对于这些态射族的一般直觉是将其想成是用" $f_i "的像来划分对象" $c "的一种方式.")
   ((Def "92" "实际上, 什么是层?")
    "令" $CCCC "是一个带有覆盖结构" $T "的范畴. 对于任意的对象" (∈ $A $CCCC)
    ", 我们有一个由某个" $I "索引的" $T "-覆盖" (Fam (func $a_i $A_i $A) $i $I) ". " $CCCC
    "上的一个预层" $F "是一个层, 如果它对于" (Em "任意") "的" $T "-覆盖满足两个额外的条件:"
    (Ol (Li (Em "局部性") ": 对于任意的" (∈ $f $g (app $F $A)) ", 如果对于所有" (∈ $i $I) "有"
            (&= (Res $f $A_i) (Res $g $A_i)) ", 那么" (&= $f $g) ". 记号" (Res $f $A_i)
            "等价于应用" (app (app $F $p_i) $f) ", 其中" $p_i "是态射" (&-> $A_i $A) "." (Br)
            "如果两个元素局部地 (在覆盖的每个部分上) 一致, 那么它们处处一致. "
            "我们也可以将其想成是能够将任意的" (∈ $f (app $F $A)) "划分为" (Q "其各部分之和")
            ", 其中的部分对应于" $A "的一个任意的覆盖.")
        (Li (Em "粘合") ": 令" (∈ $f (app $F $A)) ". 对于任意的" (∈ $i $j $I) ", 在"
            (app $F (: $A_i (_ $c* $A) $A_j)) "中我们有"
            (&= (app (app $F $pi_i) (Res $f $A_i)) (app (app $F $pi_j) (Res $f $A_j)))
            ", 其中" $pi_i "是投影" (&-> (&c* $A_i $A_j) $A_i) ", " $pi_j "是对于" $A_j
            "的投影, 而" (: $A_i (_ $c* $A) $A_j) "是" $A "沿着" $a_i "和" $a_j "的拉回. "
            (TNote "原文此处写作沿着" (Res $f $A_i) "和" (Res $f $A_j) ", 应为笔误.") (Br)
            "如果" $CCCC "是一个具有交的预序, 这可以简化为: 对于任意的" (∈ $x (&cap $A_i $A_j))
            ", 我们有" (&= (split2 (Res $f $A_i) $x) (split2 (Res $f $A_j) $x)) "."
            (Ul (Li "考虑" (app $F $A) "映射到函数的集合的情形. 在这种情况下, 上述定义的一个等价定义"
                    "可能更有" (Q "粘合") "的意味, 它是说: 对于任意的" (func $f_i $A_i $A) "和"
                    (func $f_j $A_j $A) ", 如果对于" (∈ $a (&cap $A_i $A_j)) "有"
                    (&= (app $f_i $a) (app $f_j $a)) ", 那么存在唯一的" $f "使得"
                    (&= (Res $f $i) $f_i) "和" (&= (Res $f $j) $f_j)
                    ". 也就是说, 当我们有两个在其交上一致的映射时, 我们可以将它们"
                    (Q "粘合") "在一起以得到另一个映射.")))))
   ((Env "命题" "19.2.3")
    "令" $CCCC "是一个带有覆盖结构的范畴, 而" (func $F (op $CCCC) $Set)
    ". 对于任意的" (∈ $A $CCCC) ", 对于" $A "的任意覆盖" (setE (func $a_i $A_i $A))
    ", " $F "是一个层当且仅当" $F "满足等化子图"
    (MB (Equalizer (app $F $A) $e (prod (∈ $i $I) (app $F $A_i))
                   (prod (∈ $i $j $I) (app $F (&cap $A_i $A_j)))) ",")
    "其中" (&= (app $p $f_i) (Res $f_i (&cap $A_i $A_j))) "而"
    (&= (app $q $f_i) (Res $f_j (&cap $A_i $A_j))) ".")
   (P "以下是对于上述命题为何为真的简要概述:")
   ((Env "引理" "19.2.4")
    $e " (或者任意的等化映射) 是一个单态射. 反之, 与余等化子相关联的态射是一个满态射. "
    "这些都不太难证明." (Br)
    "可参见" (SolE "19.4.4") ".")
   (P (Ul (Li "既然" $F "映射到" $Set ", " $e "也是单射. 我们可以将" $e "想成是将某个"
              (∈ $f (app $F $A)) "加以划分的映射, 即" (&= (app $e $f) (Fam (Res $f $A_i) $i $I))
              ". 那么局部一致, 即" (&= (Res $f $A_i) (Res $g $A_i)) ", 就等价于说"
              (&= (app $e $f) (app $e $g)) ". " $e "的单射性给出" (&= $f $g) ".")
          (Li $F "是等化子意味着" (app $F $A) "仅由那些满足"
              (&= (app (&compose $p $e) $f) (app (&compose $q $e) $f)) "的" $f "构成. 我们保证有"
              (&= (Res (@ (Res $f $A_i)) (&cap $A_i $A_j)) (Res (@ (Res $f $A_j)) (&cap $A_i $A_j)))
              ", 这等价于说对于所有" (∈ $x (&cap $A_i $A_j)) "有"
              (&= (split2 (Res $f $A_i) $x) (split2 (Res $f $A_j) $x)) ".")))
   ((Def "93" "拓扑词汇")
    (Ul (Li "令" $U "是某个具有拓扑" $TTTT "的" $S "的开子集. 由某个" $I "索引的开集族"
            (&= $C (Fam $U_i $i $I))
            "是" $U "的一个" (Em "开覆盖") ", 当且仅当" (&= (Union (∈ $i $I) $U_i) $U) ". "
            (TNote "原文此处将" (Fam $U_i $i $I) "的下标写作" (∈ $i $i) ", 应为笔误."))
        (Li $S "的一族开子集" (Fam $B_i $i $I) "构成" $TTTT "的一个" (Em "基")
            ", 当且仅当对于任意的开集" (&sub $U $S)
            ", " (TNote "原文此处漏掉了" (Q "开") "字.") "存在某个" (&sub $J $I) "使得" (Fam $B_i $i $J) "是" $U "的一个开覆盖. 也就是说, "
            $TTTT "的任意元素 (开集) 都可以表示为基元素的某个子集的并.")))
   (P "对于一个空间" $S ", 覆盖的拓扑定义对应于" (Open $S) "上的一个覆盖结构, "
      "其中的态射族是包含映射. 回忆一下, " (Open $S) "表示" $S
      "的开集的集合, 它在包含关系下构成一个偏序集 (实际上是一个Heyting代数).")
   (P "像上面那样取" $C "为" $U "的一个开覆盖, 我们可以将" $C "写成" (Fam (&@-> $U_i $U) $i $I) ".")
   ((Def "94" "子终层")
    "固定一个范畴" $CCCC "."
    (Ul (Li "给定一个函子" $F ", 函子" $G "是" $F "的一个" (Em "子函子") ", 如果对于所有"
            (∈ $C $CCCC) "有" (&sube (app $G $C) (app $F $C)) ". 如果" $F "是" $CCCC
            "上的一个层, 那么" $G "是一个" (Em "子层") ", 当且仅当对于" $CCCC "的每个开的" $U
            "和每个元素" (∈ $f (: $F $U)) ", 以及每个开覆盖" (&= $U (Union $U_i)) ", 都有"
            (∈ $f (: $G $U)) "当且仅当对于所有" $i "有" (∈ (Res $f $U_i) (: $G $U_i)) ".")
        (Li "终层是" (Sh $CCCC) "的终对象" $One ". 一个" (Em "子终层") $F "是" $One
            "的一个子层. " $F "是一个子函子, 意味着对于所有" (∈ $C $CCCC) "有"
            (: (: $F $C) $sube (&= (: $One $C) $1)) ". 这意味着" (: $F $C) "只能要么是" $1
            ", 要么是" $empty:set ".")))
   ((Env "命题" "19.2.5")
    "范畴" (Sh $CCCC) "中的一个层" $F "的" (Em "子对象") "同构于" $F "的一个子层.")
   (Proof "见MacLane和Moerdijk的" (I "Sheaves in Geometry and Logic") "的第II.3节.")
   ((Env "定理" "19.2.6")
    "对于任意的空间" $X ", 存在一个偏序集之间的同构"
    (MB (&cong (Open $X) (app (_ (Mi "Sub") (Sh $X)) $One)) "."))
   (Proof
    $rArr:id (Br)
    "给定" $X "的任意开集" $W ", 按照以下方式在开集" $U "上定义一个函子" $S_W ": 如果" (&sube $U $W) ", 那么"
    (&= (app $S_W $U) $1) ", 否则为" $empty:set ". 回忆一下, 对于所有开集" $U "有"
    (&= (: $One $U) $1) ". 令" (setE $V_i) "是" $U "的一个任意的覆盖. 如果对于所有" $i "有"
    (&= (app $S_W $V_i) $1) ", 那么" (&sube (Union $V_i) $W) ", 意味着" (&sube $U $W) ", 所以"
    (&= (app $S_W $U) $1) ". 对于另一个方向, 如果" (&= (app $S_W $U) $1) ", 所有" (&sube $V_i $U)
    ", 所以对于所有" $i "有" (&= (app $S_W $V_i) $1) ". 于是, 我们可以看到" $S_W "是" $One "的一个子层." (Br)
    (Mi "&lArr;") (Br)
    "令" $S "是" $One "的一个子层. 那么每个" (app $S $U) "必然要么是" $1 ", 要么是" $empty:set
    ". 如果" (&= (app $S $U) $1) "且" (&sube $V $U) ", 而" $S "要求有一个态射"
    (&-> (app $S $U) (app $S $V)) ", 即" (&-> $1 (app $S $V)) ", 那么就得出" (app $S $V)
    "非空, 因而" (&= (app $S $V) $1) ". 根据等化子条件, 如果" (setE $V_i) "是" $U
    "的一个开覆盖并且对于所有" $i "有" (&= (: $S $V_i) $1)
    ", " (TNote "原文此处写作" (&= (: $S $U_i) $1) ", 应为笔误.") "那么" (&= (: $S $U) $1) "." (Br)
    "定义" (&= $W (Union (setI (∈ $U (Open $X)) (&= (: $S $U) $1))))
    ". 那么根据等化子条件, 我们有" (&= (: $S $U) $1) "当且仅当" (&sube $U $W) ". 于是我们有"
    (&= $S $S_W) ", 所以我们有双射" (&<==> $W $S_W) ".")
   (H4. #:id "sec-19.2.3" "特殊的层函子")
   (P "Sterling和Harper的信息流模型的关键基于以下的单子定义:")
   (P (Q "对于任意的子空间" (&sub $Q $P) ", 一个层" (∈ $A (Sh $P)) "可以被限制于" $Q
         ", 即" (∈ (Res $A $Q) (Sh $Q)) ", 然后再次延拓到" $P ". 这个复合定义了" (Sh $P)
         "上的一个" (Em "幂等") "单子, 我们可以将其解释为从" $P "中移除任何不能从" $Q "看到的数据.") " "
      (Note "一个单子" $T "是幂等的, 如果" (&= $T^2 $T) " (即" $mu "是同构)."))
   (P "这个构造是层的一个一般得多的性质的特化, 我们需要做一些工作来定义它.")
   ((Def "95")
    "令" (&cm $X $Y) "是拓扑空间. 一个函数" (func $f $X $Y) "是" (Em "连续的")
    ", 如果对于每个开集" (&sube $V $Y) ", 原像" (app $f^-1 $V) "在" $X "中是开的.")
   ((Ex "1" #:id "ex-19-1")
    "在Alexandroff拓扑中, 所有的单调映射都是连续的." (Br)
    "见" (SolE "19.4.1") ".")
   ((Def "96" "直像层函子")
    "给定一个连续的" $f ", " $X "上的每个层" $F "都产生" $Y "上的一个层" (: $f_* $F)
    ", 对于" $Y "中的开集" $V "由" (&= (: (@ $f_* $F) $V) (app $F (: $f^-1 $V)))
    "定义. 本质上, " (: $f_* $F) "是复合函子"
    (MB (Func (op (Open $Y)) $f^-1 (op (Open $X)) $F $Set))
    "这个层称为" $F "在" $f "下的" (Em "直像") ". 映射" (func $f_* (Sh $X) (Sh $Y))
    "是层范畴之间的一个函子. "
    (Note "在测度论/拟Borel空间那一讲中, 我们简要讨论过一个测度沿着一个可测映射的推前 (pushforward): "
          (&= (app $mu_B $b) (app $mu_A (app $f^-1 $b))) ", 其中" $f^-1
          "是原像. 我们可以类似地将" $mu_B "想成是复合函子"
          (Func (_ $Sigma $B) $f^-1 (_ $Sigma $A) $mu_A (li0 $0 $1)) ", 这里我们也许会想要将" $mu_B
          "记作" (: $f_* $mu_A) ", 并说" $f_* "是概率测度的一个函子."))
   (P "一个连续的" (func $f $X $Y) "也诱导了一个函子" (func $f^* (Sh $Y) (Sh $X)) ", 其中" $Y
      "上的每个层" $G "产生" $X "上的一个层" (: $f^* $G) ". 我们通常不能像定义" $f_* "那样简单地定义"
      $f^* " (逆像函子), 因为我们不知道" (app $f $U) "是不是开的 (连续性只给我们关于原像的信息).")
   (P "首先我们有一般而吓人的定义 (尽管不是最一般的, 因为我们假定层定义在拓扑空间上):")
   ((Def "97" "逆像层函子")
    "令" (func $f $X $Y) "是拓扑空间之间的一个连续映射. 对于" $Y "上的任意的层" $G ", 我们定义" $X "上的"
    (Em "逆像") "层" (: $f^* $G) "为预层"
    (&\|-> $U (: (_ $colim (&supe $V (app $f $U))) (app $G $V)))
    "的" (Em "层化") ", 其中" $U "是" $X "中任意的开集, 而余极限取遍" $Y "的所有包含" (app $f $U)
    "的开集" $V ". "
    (TNote "原文此处将" (app $G $V) "写作" (app $G $U) ", 将余极限写作极限, 应为笔误."))
   (P "对我们来说幸运的是, 我们在本章中关心的仅有的连续映射是包含映射. "
      "以下是一些粗略/非形式化的推理, 说明当" (&sube $X $Y) "是开集时, 为什么对于开的"
      (&sube $U $X) "有" (&= (app $i^*F $U) (app $F $U)) "."
      (Ul (Li "当" (&sube $X $Y) "是开集时, 任何开的" (&sube $U $X) "在" $Y "中也是开的.")
          (Li (app $F $U) "应该是" (app $F $V) "的余极限, 其中" (&supe $V (&= (app $i $U) $U))
              ", 因为" $U "显然是包含" $U "的集合的最大下界 (极限), 所以对偶地, " (app $F $U)
              "应该是满足" (&supe $V $U) "的" (app $F $V) "的最小上界 (余极限), 因为" $F "是反变的.")
          (Li "那么" (&= (app $i^*F $U) (app $F $U)) ", 而当然" $F "是一个层, 所以对于开的" $U ", "
              (app $i^*F $U) "自动满足层条件.")))
   (P "如果" $X "不是开的, 我们就有了更加复杂的情形, 其中开的" (&sube $U $X)
      "不能保证在" $Y "中是开的.")
   (P "如果我们在这样一个拓扑" $TTTT "中工作, 其中空间" $Y "的每个 (不必是开的) 子集" $V
      "都有一个最小的开集" (&sube $U $Y) "使得" (&sube $V $U) ", 那么"
      (&= (app $i^*F $V) (app $F $U)) ". 让我们将" $V "的这个最小开集" $U "记作" (app $o $V)
      ". 为了让" $i^*F "满足层条件, 我们需要覆盖" (Q "表现良好") ", 也就是说, 对于"
      (&= (Union $j $V_j) $V) ", 我们需要" (&= (Union $j (app $o $V_j)) (app $o $V))
      ". 一般来说这是没有保证的.")
   (P "然而, 在本章中我们将只考虑Alexandroff拓扑. 在这个拓扑中开集是上集, 所以对于任意的集合" $V
      ", 我们有" (&= (app $o $V) (Up $V)) ", 其中" (Up $V) "表示" $V "的向上闭包, 基本上就是将" $V
      "变成一个上集. 向上闭包" (Mi "&uarr;") "尊重并/对于并分配, 也就是说"
      (&= (Union $j (Up $V_j)) (Up (Union $j $V_j)))
      ". 所以我们不需要操心对任何东西进行层化!")
   ((Env "定理" "19.2.7")
    "如果" (func $f $X $Y) "是一个连续映射, 那么将" $Y "上的每个层" $G "送至其在" $X
    "上的逆像 (原像) 的函子" $f^* "是直像函子" $f_* "的左伴随:"
    (MB (split4 (: (Sh $X) $sp (Tab #:attr* '((rowspacing "0")) "center"
                               (list (^^ $--> $f_*)) (list (__ $<-- $f^*))) $sp (Sh $Y) $cm)
                (&dashv $f^* $f_*)) "."))
   (Proof "见MacLane和Moerdijk的" (I "Sheaves in Geometry and Logic") "的第II.9节.")
   (P "收录" (ERef "定理" "19.2.7") "是为了指出" (&compose $f_* $f^*) "是" (Sh $Y)
      "上的一个单子. 特别地, 当" (&sub $X $Y) "而" $f "是包含映射" $i "时, 我们有一个由"
      $i_*i^* "给出的单子. 正是这个复合定义了Sterling等人的幂等单子.")
   (P "包含映射" (&: $i (&@-> $Q $P)) "的原像定义为" (&= (app $i^-1 $V) (&cap $V $Q)) ", 其中" $V "是" $P
      "的一个开子集. 有了这个, 让我们对于任意的包含计算这个单子. 固定一个层" $F "和" $P "中的开集" $V "."
      (MB (deriv (app (app $i_* $i^*F) $V)
                 (app (@ $i^*F) (: $i^-1 $V))
                 (app (@ $i^*F) (&cap $V $Q)))))
   (P "回忆一下, 在我们的特殊情形中, 对于子空间" $Q "中的开集" $U ", 函子" $i^* "按照"
      (&= (app $i^*F $U) (app $F (Up $U))) "行事, 其中" (Up $U) "是" $U "在" $P
      "中的向上闭包. 当" $Q "在" $P "中是开的时, " (&= (app $i^*F $U) (app $F $U)) ".")
   (P "对于任意的层" $F ", " (&= (app $F $empty:set) $1)
      ". 我们可以从等化子定义中看出这一点, 在这种情况下" $F
      "是空图的等化子, 而这恰恰是终对象.")
   (P "如果" (&!= (&cap $V $Q) $empty:set) ", 那么"
      (&= (app (app $i_* $i^*F) $V) (app $F (Up (@ (&cap $V $Q))))) ". 如果"
      (&= (&cap $V $Q) $empty:set) ", 那么" (&= (app (app $i_* $i^*F) $V) $1) ".")
   (H4. #:id "sec-19.2.4" "推出")
   (P "令" $X "是一个拓扑空间, " $Y "是" $X "中的一个开集. Sterling等人定义的单子之一是由"
      (&: $i (&@-> (&setminus $X $Y) $X)) "定义的复合" $i_*i^* ". 作者们提到这个单子" $i_*i^*
      "可以等同于一个推出构造"
      (MB (&: (pushout $Y (&c* $Y (@ $dummy)) (@ $dummy)) (&-> (Sh $X) (Sh $X))) ",")
      "这里" $Y "被当作子终层, 其中如果" (&sube $U $Y) "就有" (&= (app $Y $U) $1) ", 否则为"
      $empty:set ". 这个构造对于之后的无干扰性证明很关键, "
      "所以我们给出一些关于推出如何运作/表现的直觉.")
   (P "推出是拉回的对偶, 但是要弄明白这究竟是什么意思并不是很直觉. "
      "我们可以试着通过盯着" $Set "中的图来搞清楚它:"
      (CD 280 220
          `((a . ,(N 50 30 $A #:w 20)) (b . ,(N 140 30 $B #:w 20))
            (c . ,(N 50 105 $C #:w 20)) (p . ,(N 140 105 $P #:w 20))
            (x . ,(N 225 180 $X #:w 20)))
          (E 'a 'b $f) (E 'a 'c $g #:side 1) (E 'b 'p $i_B #:dashed? #t) (E 'c 'p $i_C #:side 1 #:dashed? #t)
          (E 'b 'x $h #:bend -50 #:d 14) (E 'c 'x $k #:side 1 #:bend 50 #:d 10)
          (E 'p 'x (: $!in:exists $u) #:d 18 #:dashed? #t)))
   (P "其中" $P "是带有满足" (&= (&compose $i_C $g) (&compose $i_B $f)) "的态射" (&cm $i_C $i_B)
      "的最小对象, 即对于所有" (∈ $a $A) "有"
      (&= (app $i_C (app $g $a)) (app $i_B (app $f $a)))
      ". 那么我们可以看到这个限制只是针对" $f "和" $g "的像的; 对于"
      (&cm (&!in $b (app $im $f)) (&!in $c (app $im $g))) ", 我们没有任何相等性条件. 这些映射"
      (&cm $i_B $i_C) "典范地是模去由" $f "和" $g "给出的关系的" (Em "商映射") ", 意思是它们将"
      (&cm (∈ $b $B) (∈ $c $C)) "映射到等价类" (∈ (li0 $b) (li0 $c) $P) ", 带有这个额外的等价条件.")
   (P "所以, 我们可以将这个方块的交换性解释为, 对于存在一个" $a "使得"
      (&cm (&= (app $f $a) $b) (&= (app $g $a) $c)) "的" (&cm $b $c) ", 我们要求"
      (&= (app $i_B $b) (li0 $b) (li0 $c) (app $i_C $c)) ".")
   (P "在" $Set "中, " $P "是一个" (Q $B "和" $C "的无交并的商") ", 也可以写成"
      (&/ (&sqcup $B $C) $~:id) ", "
      (TNote "原文此处两处均将" (&cm $B $C) "写作" (&cm $A $B) ", 应为笔误.")
      "其中" $~:id "是由上面详述的限制生成的等价关系, 即某个" $~:id "满足: 当"
      (: $exists (∈ $a $A)) "使得" (&cm (&= (app $f $a) $b) (&= (app $g $a) $c)) "时有" (&~ $b $c)
      ". 推出本质上将" $f "和" $g "的像坍缩为" $P "中的等价类. 我们给出几个" $Set "中的例子.")
   ((Env "例子" "19.2.8" "积的推出")
    "令" (&cm $B $C) "是非空集合."
    (two-squares (list (&c* $B $C) $B $C (pushout $B (&c* $B $C) $C))
                 (list (&c* $B $C) $B $C $*set)
                 (list $pi_1 $pi_2 $i_B $i_C)
                 (list $pi_1 $pi_2 $i_B $i_C))
    "根据积的定义, 对于每个" (∈ $b $B) "和每个" (∈ $c $C) ", 都存在一个" (∈ $a $A) ", 即" (tu0 $b $c)
    ", 使得" (&= (app $pi_1 (tu0 $b $c)) $b) "且" (&= (app $pi_2 (tu0 $b $c)) $c) ". 那么" $B
    "的每个元素都与" $C "的每个元素处于同一个等价类中, 并且根据相等性的传递性, " $B
    "的每个元素都处于同一个等价类中, " $C "的每个元素也是如此. 那么" $P "只有一个等价类, 所以" $P
    "是一个单元素集, 因而同构于终对象.")
   ((Env "例子" "19.2.9" (list "始对象" $0 "的推出"))
    "回忆一下, 如果一个范畴具有终对象和拉回, 那么它就具有积. 这是其对偶, 即"
    (Q "始对象和推出蕴涵余积") "."
    (two-squares (list $0 $B $C (pushout $B $0 $C))
                 (list $0 $B $C (&sqcup $B $C))
                 (list $! $! $i_B $i_C)
                 (list $! $! $i_B $i_C)
                 #:w1 '(18 20 18 60) #:w2 '(18 20 18 52))
    "空集是" $Set "中的始对象. 不存在" (&cm $b $c) "使得"
    (&cm (&= (app $f $a) $b) (&= (app $g $a) $c)) ", 因为不存在" (∈ $a (&cong $A $empty:set))
    ". 那么每个" $b "和" $c "都是相异的, 结果就是" $B "和" $C "的无交并." (Br)
    "回到我们的积的例子, 设" $B "是空的而" $C "是非空的. 积" (&c* $B $C) "同构于" $0
    ", 所以我们会得到" (&= (&sqcup $B $C) (&sqcup $empty:set $C) $C) ". 如果" $B "和" $C
    "都是空的, 那么自然推出也会是空的.")
   (P "让我们看看推出对于预层表现如何. 令"
      (∈ $F $G (bra0 (&\; (op $CCCC) $Set))) ".")
   ((Env "例子" "19.2.10" (list (&c* $F $G) "的推出"))
    "这个例子很有趣, 因为它不会自动坍缩为" $*set
    ". 函子由其在对象上如何作用定义, 所以对于某个" (∈ $A $CCCC) ", 我们有"
    (CD 400 140
        `((a . ,(N 80 30 (app (@c* $F $G) $A) #:w 86)) (b . ,(N 290 30 (app $F $A) #:w 40))
          (c . ,(N 80 110 (app $G $A) #:w 40))
          (d . ,(N 290 110 (pushout (app $F $A) (app (@c* $F $G) $A) (app $G $A)) #:w 160)))
        (E 'a 'b (_ $pi (: $1 $A))) (E 'a 'c (_ $pi (: $2 $A)) #:side 1 #:d 18)
        (E 'b 'd $i_B #:dashed? #t) (E 'c 'd $i_C #:side 1 #:dashed? #t))
    "其中投影映射现在是自然变换, 也是逐分量定义的. 回忆一下, "
    (&cong (app (@c* $F $G) $A) (&c* (app $F $A) (app $G $A)))
    ". 我们最终得到推出的3种 (其实是4种) 情况:"
    (Ol (Li (app $F $A) "和" (app $G $A) "非空. 那么我们有典型的积-推出, 所以在这种情况下我们的确得到"
            $1 "或者说" $*set ".")
        (Li (app $F $A) "非空而" (app $G $A) "为空. 那么"
            (&= (&c* (app $F $A) (app $G $A)) $empty:set) ". 始对象的推出给出"
            (&= (&sqcup (app $F $A) (app $G $A)) (&sqcup (app $F $A) $empty:set) (app $F $A))
            ". 对于" (app $F $A) "为空而" (app $G $A) "非空, 我们有一个对称的情况.")
        (Li (app $F $A) "和" (app $G $A) "为空. 这产生"
            (&= (&sqcup $empty:set $empty:set) $empty:set) ".")))
   (P "层要稍微复杂一些. 如果我们像上面那样计算层" (&cm $S $P) "的积的推出, "
      "我们可以将结果逐点定义为一个预层, 但不能保证这个预层满足层条件. "
      (Note "对此的一般解决方案是对计算出的预层推出进行" (Em "层化") ", 这目前超出了本章的范围."))
   (H3. #:id "sec-19.3" "无干扰性的层语义 (将一切汇集起来)")
   (P "我们现在已经准备好谈论这篇论文的一些核心想法了. 本节的高潮将是对一种形式的无干扰性的证明, "
      "其中层被解释为类型.")
   (P "固定一个在有限交下封闭的安全级别的偏序集" $PPPP ".")
   ((Def "98")
    (Ul (Li "一个" (Em "抽象行为") $x "是偏序集" $PPPP "上的一个滤子. 我们可以将其解释为" $x
            "表示一个行为被允许的安全级别."
            (Ul (Li "例如, 由" $M "生成的滤子会包含" $H "和" $top
                    ", 这刻画了中安全性的信息/行为可以在更高的安全级别上使用.")))
        (Li "一个" (Em "安全策略") $U "是" $PPPP "中的一个下集. 记号" (!- $U $x) "读作"
            (Q $U "允许" $x) ", 意思是" (&!= (&cap $U $x) $empty:set) "."
            (Ul (Li "考虑偏序集" (setE (&<= $L $M $H)) ". 假设我们有一个由" $M "生成的安全策略: 它包含"
                    $L "和" $M ", 可以被理解为表示这样的安全级别, 在其" (Em "之上")
                    "某个信息/行为是被允许的. 或者说, 是这个行为不被允许的集合.")))))
   ((Def "99")
    "作者们将" $P "定义为这样的拓扑空间, 其中点是抽象行为, 而开集具有形式"
    (setI $x (!- $U $x)) ".")
   ((Ex "2" #:id "ex-19-2")
    "用开集的公理证明这些集合是开的." (Br)
    "见" (SolE "19.4.2") ".")
   (P "每个安全级别" (∈ $ell $PPPP) "都代表着一个形式为" (setI (∈ $a $PPPP) (&<= $a $ell))
      "的安全策略" $Pol ". 相应的" $P "的开子空间 (" (setI $x (!- $Pol $x)) ") 记作" $P_l
      ". 补集" (&setminus $P $P_l) "记作" $P.l ".")
   ((Env "命题" "19.3.1")
    "谓词" (&!= (&cap $Pol $x) $empty:set) "等价于" (∈ $ell $x) ".")
   (P "为了看出上述命题, 设" $Pol "和" $x "有某个非空的交. 那么存在某个" (∈ $k $Pol) "使得" (∈ $k $x)
      ". 既然" (∈ $k $Pol) ", 这就意味着" (&<= $k $ell) ". 既然" $x "是一个滤子, 因而是向上封闭的, 又因为"
      (&>= $ell $k) "且" (∈ $k $x) ", 我们有" (∈ $ell $x) ". 另一个方向是立即的, 因为" (∈ $ell $Pol)
      ", 所以" (∈ $ell $x) "显然蕴涵着非空的交.")
   ((Env "命题" "19.3.2")
    "令" (Pol $ell_1) "和" (Pol $ell_2) "是满足" (&< $ell_1 $ell_2) "的安全策略. 那么"
    (&sub (P_ $ell_1) (P_ $ell_2)) ".")
   (Proof
    "令" $x "是" (P_ $ell_1) "中的一个抽象行为, 即" $PPPP "上的一个满足"
    (&!= (&cap (Pol $ell_1) $x) $empty:set) "的滤子. 那么存在这个交中的某个" $y ", 意味着" (∈ $y $x) "且"
    (&<= $y $ell_1) ". 既然" (&< $ell_1 $ell_2) "而偏序集具有传递性, " (&< $y $ell_2) ", 这意味着"
    (∈ $y (Pol $ell_2)) ". 那么" (∈ $y (&cap $x (Pol $ell_2))) ", 所以" (∈ $x (P_ $ell_2)) ".")
   (H4. #:id "sec-19.3.1" "层解释")
   (P "在本小节中, 我们解析Sterling等人的陈述: "
      (Q "我们的意图是将依赖核心演算的每个类型解释为抽象行为的空间" $P
         "上的一个层. 为了看出为什么这种解释作为安全信息流的基础是合理的, 我们注意到" $P
         "上的一个层与偏序集" $PPPP "上的一个预层是一回事") "."
      (Ul (Li "在这个上下文中, 依赖核心演算 (dependency core calculus) 唯一相关的地方在于, "
              "它是一个带类型的编程语言, 其中的类型可以用来自某个偏序集的安全级别加以标注.")
          (Li "这个陈述假定" $PPPP "上的预层解释已经被理解为建模信息流的一个合理基础, "
              "所以让我们快速论证一下这一点:"
              (Ul (Li "考虑" $PPPP "上的预层范畴. 它对于信息流有一个自然的表示: 对于每个安全级别" $ell
                      ", 我们有一个集合" (app $F $ell) "表示在安全级别" $ell
                      "下哪些数据是可见的. 既然预层是反变函子, 对于" $PPPP "中的每个" (&<= $k $ell)
                      ", 我们得到一个态射" (&-> (app $F $ell) (app $F $k))
                      ", 这展示了将信息限制为较低安全级别上的信息.")))
          (Li "现在我们有这样的注记: " $P "上的一个层与偏序集" $PPPP "上的一个预层是" (Q "一回事")
              ". 这听起来像是一个双射.")))
   ((Env "定理" "19.3.3")
    "预层范畴" (app $Psh $PPPP) "和层范畴" (Sh $P) "之间存在一个双射.")
   (P "回忆一下, 我们手头的拓扑空间" $P "具有形式为" (setI $x (!- $U $x)) "的开集, 其中" $U "是一个下集, "
      $x "是一个滤子, 而" (!- $U $x) "的意思是" (&!= (&cap $U $x) $empty:set)
      ". 注意到开集是由" $PPPP "的下集定义的, 所以我们将其记作" $O_U ", 其中" $U
      "是所选的下集. 现在我们有一系列的引理.")
   ((Env "引理" "19.3.4")
    "族" (Fam $P_l $ell $PPPP) "是" $P "上的拓扑的一个基.")
   (Proof
    "我们知道根据定义, 每个" (&= $P_l (setI $x (!- $Pol $x))) "都是开的." (Br)
    "令" $U "是" $PPPP "的一个下集, "
    (TNote "原文此处写作上集, 应为笔误.")
    "而" $O_U "是" $P "的相应的开集, 所以"
    (&= $O_U (setI $x (&!= (&cap $x $U) $empty:set))
        (setI $x (&: (: $exists (∈ $ell $U)) (∈ $ell $x))))
    ". 我们可以将其变换为"
    (MB (&= (Union (∈ $ell $U) (setI $x (∈ $ell $x)))
            (Union (∈ $ell $U) (setI $x (!- $Pol $x)))
            $O_U) ",")
    "其中第二个表达式来自" (ERef "命题" "19.3.1") ". 所以, 我们有一族由" $PPPP
    "的某个子集索引的形式为" $P_l "的非空开集 (因为上述并中的某些集合自然会是空的), 使得它们的并等于" $P
    "中的" $O_U ".")
   ((Env "引理" "19.3.5")
    "令" (∈ $ell $k $PPPP) ". 我们断言" (&= (&cap $P_l (P_ $k)) (P_ (&conj $ell $k))) ".")
   (Proof
    "注意到对于任意的" (∈ $ell $k $PPPP) ", 我们都有" (&conj $ell $k) ", 因为" $PPPP
    "在有限交下封闭. 设我们有某个" (∈ $x (P_ (&conj $ell $k))) ", 意味着" (∈ (&conj $ell $k) $x)
    ". 既然" $x "是向上封闭的而" (&conj $ell $k) "是" $ell "和" $k "的交, 立即得出" (∈ $ell $x) "且"
    (∈ $k $x) ", 意味着" (∈ $x (&cap $P_l (P_ $k))) "." (Br)
    "对于另一个方向, 我们从" (∈ $ell $x) "且" (∈ $k $x) "开始. 既然" $x "是一个滤子, " $x
    "的任意有限子集在" $x "中都有一个下界. 将" (setE $ell $k) "考虑为我们的子集, 设我们有某个下界"
    (∈ $q $x) ". 根据交的定义, " (&<= $q (&conj $ell $k)) ", 所以" (∈ (&conj $ell $k) $x) ", 意味着"
    (∈ $x (P_ (&conj $ell $k))) ". 这个推理也告诉我们偏序集上的滤子在有限交下封闭.")
   ((Env "引理" "19.3.6")
    $P "上的任意的层都由其在基" (Fam $P_l $ell $PPPP) "上的值确定. "
    (Note "MacLane和Moerdijk中有另一个 (也许更优雅的) 定理展示了与" (ERef "引理" "19.3.6")
          "相同的性质: 令" $BBBB "是空间" $X "上的拓扑的一个基. 限制函子" (&-> (Sh $X) (Sh $BBBB))
          "是一个范畴等价. 他们将证明留作给读者的练习."))
   (Proof
    "固定" $P "上的某个层" $F ", 并令" $O_U "是" $P "中的开集. 存在某个子集" (&sub $QQQQ $PPPP) "使得"
    (&= $O_U (Union (∈ $ell $QQQQ) $P_l)) ", 所以" (Fam $P_l $ell $QQQQ) "是" $O_U "的一个覆盖. "
    (TNote "原文此处写作" $U "的一个覆盖, 应为笔误.")
    "既然" $F "是一个层, 它必然满足"
    (MB (Equalizer (app $F $O_U) $e (prod (∈ $ell $QQQQ) (app $F $P_l))
                   (prod (∈ $ell $k $QQQQ) (app $F (&cap $P_l (P_ $k))))) ",")
    "它等于"
    (MB (Equalizer (app $F $O_U) $e (prod (∈ $ell $QQQQ) (app $F $P_l))
                   (prod (∈ $ell $k $QQQQ) (app $F (P_ (&conj $ell $k))))) ".")
    "那么为了计算" $F "在" $O_U "上的行为以使得层条件得到满足, 我们只需要知道" $F
    "在基上如何作用, 因为我们已经用基元素改写了图的其余部分.")
   (P "好了, 现在我们已经准备好证明" (ERef "定理" "19.3.3") "了!")
   (Proof
    (Ol (Li (&-> (app $Psh $PPPP) (Sh $P)) ": 令" $E "是" $PPPP "上的一个预层. 我们将用" $E
            "来定义" $P "上的一个层" $F ". 对于基元素, 我们有自然的行为: "
            (&:= (app $F $P_l) (app $E $ell)) ". "
            (Note "在这个定义之后我们也可以就此结束, 因为我们有了" $F
                  "在基上的唯一定义, 而那个更花哨的定理是说" (app $F $BBBB) "等价于" (app $F $P)
                  ", 其中" $BBBB "是" $P "的一个基.") (Br)
            "正如我们在上面所展示的, 当我们将" (app $F $O_U)
            "设为所选覆盖是基元素的图的等化子时, 所有其他的开集便立即随之而来. "
            "注意到这可以扩展到任意的覆盖, 因为每个开集自身都可以写成基元素的并, "
            "所以无论如何我们总是可以将一个覆盖归约到其基元素." (Br)
            $F "也保持了所有对于预层的要求: 设" (&sub $P_l (P_ $k)) ". 我们已经展示过这蕴涵着"
            (&<= $ell $k) ". 那么我们有一个限制态射" (&-> (app $E $k) (app $E $ell))
            ", 而根据定义这产生一个限制态射" (&-> (app $F (P_ $k)) (app $F $P_l)) ". 将" (app $F $O_U)
            "定义为给定的图的等化子给出了我们想要的层条件, 正如" (ERef "命题" "19.2.3") "中所概述的那样.")
        (Li (&-> (Sh $P) (app $Psh $PPPP)) ": 对于所有" (∈ $ell $PPPP) ", 将" (app $E $ell) "设为"
            (app $F $P_l) ". " (TNote "原文此处写作" (app $F (_ $P $ell)) ", 应为笔误."))))
   (H4. #:id "sec-19.3.2" "透明单子和封存单子")
   (P "这些透明单子和封存单子恰恰是" $i_*i^* "的实例, 正如" (SecRef "19.2.3") "所定义的那样.")
   ((Def "100")
    (Ol (Li (Em "透明单子") (Trans $A) "将" $A "替换为它在策略" $Pol "下可以被看到的那部分. 如果我们定义"
            (&: $i (&@-> $P_l $P)) ", 复合" $i_*i^* "定义了单位" (func $eta_=> (Sh $P) (Sh $P)) ", 其中"
            (&\|-> $A (@ (Trans $A))) ". 当单位在" $A "处是一个同构时, 我们说" $A "是"
            (Em $Pol "-透明的") ".")
        (Li (Em "封存单子") (Seal $A) "从" $A "中移除它在策略" $Pol "下可以被看到的那部分. 如果我们定义"
            (&: $i (&@-> (&setminus $P $P_l) $P)) ", 复合" $i_*i^* "定义了单位"
            (func $eta_* (Sh $P) (Sh $P)) ", 其中" (&\|-> $A (@ (Seal $A))) "."
            (Ul (Li "封存单子可以构造为推出" (pushout $P_l (&c* $P_l $A) $A) ". 当单位在" $A
                    "处是一个同构时, 我们说" $A "是" (Em $Pol "-封存的") ".")))))
   ((Env "命题" "19.3.7")
    "Sterling等人宣称透明单子" (Q "就是") "函数空间" (^ $A $P_l) ", 即"
    (&cong (^ $A $P_l) (@ (Trans $A))) ". 我们将对于" $P "中的开集" $Y "这一一般情形概述一个证明. "
    (Note "你可能注意到我们将开的空间" $P_l " (以及一般的" $Y ") 当作一个层. 回忆一下"
          (ERef "定理" "19.2.6") ", 它证明了Sterling等人的陈述, 即" $P "的一个开集与一个子终层是"
          (Q "一样的") "."))
   (Proof
    "(概述)" (Br)
    "令" (&: $j (&@-> $Y $P)) ", 而" $A "是" $P "上的一个层. 我们想要" (&cong (: $j_* $j^* $A) $A^Y)
    ". " (Open $X) "上的层的指数对象的一个定义是"
    (MB (&cong (app $A^Y $U) (appl $Hom (Res $Y $U) (Res $A $U))))
    "其中" (&cm (Res $Y $U) (Res $A $U)) "是限制到" $U "的子集上的层. 既然如果" (&sube $V (&cap $U $Y))
    "就有" (&= (app (Res $Y $U) $V) $1) ", 否则为" $empty:set ", 任何态射 (自然变换) "
    (&-> (Res $Y $U) (Res $A $U)) "都由" (&sube $V (&cap $U $Y)) "刻画." (Br)
    "令" $alpha "是一个自然变换, 而" $alpha_V "是与" (&sube $V (&cap $U $Y)) "相关联的分量, 即"
    (&: $alpha_V (&-> (app (Res $Y $U) $V) (&= (app (Res $A $U) $V) (app $A $V))))
    ". 这简化为" (func $alpha_V $1 (app $A $V)) ". 对于任意的对象" $A ", " (appl $Hom $1 $A) "和" $A
    "之间都存在一个自然同构, 所以" $alpha_V "自然同构于" (app $A $V) ". 子集" $V "构成"
    (&cap $U $Y) "的一个覆盖, 所以我们应该能够将" $alpha "的非平凡分量 (即"
    (Res $alpha (&cap $U $Y)) ") 粘合起来以得到" (app $A (&cap $U $Y)) ". 那么我们有"
    (eqn* ((appl $Hom (Res $Y $U) (Res $A $U)) $cong
           (appl $Hom (Res $Y (&cap $U $Y)) (Res $A (&cap $U $Y))))
          ($ $cong (setI (app $A $V) (&sube $V (&cap $U $Y))))
          ($ $cong (app $A (&cap $U $Y))))
    "在" (SecRef "19.2.3") "中, 我们展示了对于" (&: $j (&@-> $Y $P)) "有"
    (&= (app (: $j_* $j^* $A) $U) (app $A (&cap $U $Y))) ", 所以我们有"
    (&cong (: $j_* $j^* $A) $A^Y) ".")
   (P "给定空间" $P "和任意的" (∈ $Pol $P) ", 定义透明单子" $Trans "的子空间是" $P_l
      ", 而定义封存单子" $Seal "的子空间是" $P.l ".")
   (P "闭集被定义为开集的补集. 一个开集的补集也是开的 (称为既开又闭的集合) 是罕见的. 注意到" $P.l
      "不能保证是开的" -- "这就是" (DefRef "97")
      "的那些关于Alexandroff拓扑的附加说明派上用场的地方. 也就是说, 对于每个开的" (∈ $U $P.l)
      ", 我们有" (&= (app $i^*F $U) (app $F (Up $U))) ", 其中" (Up $U) "是" $U "在" $P "中的向上闭包.")
   ((Env "例子" "19.3.8")
    "让我们固定" (&:= $PPPP (setE (&sub $L $M $H $top))) "." (Br)
    $PPPP "上只有四个滤子, 所以我们可以将其全部写出来:"
    (eqn* ($p_0 $= (setE $L $M $H $top))
          ($p_1 $= (setE $M $H $top))
          ($p_2 $= (setE $H $top))
          ($p_3 $= (setE $top)))
    "从这里出发, 我们也可以枚举" $P "上的主开集:"
    (eqn* ((P_ $L) $= (setE $p_0))
          ((P_ $M) $= (setE $p_0 $p_1))
          ((P_ $H) $= (setE $p_0 $p_1 $p_2))
          ((P_ $top) $= (setE $p_0 $p_1 $p_2 $p_3)))
    "为了更好地了解这些单子是如何运作的, 我们将明确地推演" (Trans $A #:l $M) "和" (Seal $A #:l $M)
    "是什么样子的."
    (Ol (Li (Trans $A #:l $M) "是由" (&: $i (&@-> (P_ $M) $P)) "的逆像和直像的复合定义的单子."
            (eqn* ((mon $L) $= (&= (app $A (&cap (P_ $L) (P_ $M))) (app $A (P_ $L))))
                  ((mon $M) $= (&= (app $A (&cap (P_ $M) (P_ $M))) (app $A (P_ $M))))
                  ((mon $H) $= (&= (app $A (&cap (P_ $H) (P_ $M))) (app $A (P_ $M))))
                  ((mon $top) $= (&= (app $A (&cap (P_ $top) (P_ $M))) (app $A (P_ $M))))))
        (Li (Seal $A #:l $M) "是由" (&: $i (&@-> (P. $M) $P)) "的逆像和直像的复合定义的单子. "
            (TNote "原文在以下的式子中将" (P. $M) "写作" $P.l ", 应为笔误.")
            (eqn* ((mon $L) $= (&= (app $A (Up (@ (&cap (P_ $L) (P. $M))))) (app $A $empty:set) $1))
                  ((mon $M) $= (&= (app $A (Up (@ (&cap (P_ $M) (P. $M))))) (app $A $empty:set) $1))
                  ((mon $H) $= (&= (app $A (Up (@ (&cap (P_ $H) (P. $M)))))
                                   (app $A (Up (@ (setE $p_2)))) (app $A (P_ $H))))
                  ((mon $top) $= (&= (app $A (Up (@ (&cap (P_ $top) (P. $M)))))
                                     (app $A (Up (@ (setE $p_2 $p_3)))) (app $A (P_ $top)))))
            "这与直觉相一致, 即在级别" $Pol "上封存会保留所有比" $ell (Q "更高")
            "的数据, 但是坍缩所有处于" $ell "或者比" $ell (Q "更低") "的数据/使其不可区分.")))
   ((Ex "3" #:id "ex-19-3")
    "作者们提到封存单子也有一个推出构造. 检查在主开集 (" $P_l ", 其中" (∈ $ell $PPPP) ") 处对"
    (pushout (P_ $M) (&c* (P_ $M) $A) $A) "求值与包含映射的直像和逆像的复合相一致." (Br)
    "(提示: 使用" (ERef "例子" "19.2.10") "; 不要操心层化)" (Br)
    "见" (SolE "19.4.3") ".")
   ((Env "命题" "19.3.9")
    "一个" $Pol "-封存的层的" $Pol "-透明的部分是平凡的, 即"
    (&cong (@ (Trans (@ (Seal $A)))) $*set) ".")
   (Proof
    "让我们展开上述表达式中的" $Trans "的定义:"
    (MB (&= (app (app $i_* (app $i^* (Seal $A))) $V)
            (app (@ (app $i^* (Seal $A))) (: $i^-1 $V))
            (app (@ (app $i^* (Seal $A))) (&cap $V $P_l))
            (app (@ (Seal $A)) (&cap $V $P_l))))
    "我们知道" (&sub (&cap $V $P_l) $P_l) ", 所以从我们上面的计算中我们可以看到, 对于任意的" (∈ $V $P)
    "有" (&= (app (@ (Seal $A)) (&cap $V $P_l)) $*set) ".")
   (H4. #:id "sec-19.3.3" "无干扰性")
   (P "我们成功抵达了!")
   (P "无干扰性性质将由常值的定义来表示. 也就是说, 如果我们有一个从较高安全性到较低安全性的态射, "
      "那么如果这个态射是常值的, 它就满足无干扰性.")
   (P "回忆一下, 我们的目标是将这些层视为类型: 我们可以将" (app $A $U) " (其中" (&sub $U $P) ") 想成是类型"
      $A "的数据, 它带有某些相关联的安全限制/许可. 如果我们说一个态射" (func $f $A $B)
      "是常值的, 这意味着" $f "的行为不会透露任何关于类型" $A "的数据的信息.")
   ((Env "定理" "19.3.10")
    "任何映射" (&-> (Seal $A) $bool) "都是常值的.")
   (Proof
    "布尔层" $bool "给每个开集指派布尔值的集合" (setE $true $false) "." (Br)
    "让我们看看当我们应用" (Trans $bool) "时会发生什么. 对于任意的开集" (∈ $V $P) ", 这求值为"
    (&= (app $bool (&cap $P_l $V)) (setE $true $false)) ". "
    (TNote "原文此处写作" (app $bool (: $P_l $V)) ", 应为笔误.")
    "根据函数外延性, 对于所有" $ell "有" (&= (@ (Trans $bool)) $bool) ", 所以对于所有" $ell ", " $bool "都是"
    $Pol "-透明的, 意味着" (&cong (@ (Trans $bool)) $bool) "." (Br)
    "单位" (&: $eta_=> (&-> (Mi "Id") (@ (Trans $_)))) "是一个自然变换, 所以以下的图交换:"
    (two-squares (list (Seal $A) $bool (Trans (@ (Seal $A))) (Trans $bool))
                 (list (Seal $A) $bool $*set $bool)
                 (list $f $eta_=> $eta_=> $g)
                 (list $f $eta_=> $eta_=> $g)
                 #:w1 '(46 36 104 80) #:w2 '(46 36 28 36) #:d 180)
    "左边的图来自" (ERef "命题" "19.3.9") "以及对于所有" $ell ", " $bool "都是" $Pol
    "-透明的这一事实. "
    (TNote "由此得到的似乎应该是右边的图.") " 这简化为"
    (CD 230 120
        `((a . ,(N 50 28 (Seal $A) #:w 44)) (b . ,(N 175 28 $bool #:w 36)) (c . ,(N 175 98 $*set #:w 28)))
        (E 'a 'b $f) (E 'a 'c $! #:side 1) (E 'c 'b $g #:side 1))
    "既然" $f "经由终对象分解, " $f "必然是常值的.")
   (P "既然" $bool "是一个常值层, 它本质上是公开的. 所以, 上述定理陈述的是, 从任何类型的" $Pol
      "封存的数据到" $bool "的映射不会透露任何关于这个" (Q "更安全的") "数据的信息.")
   ((Env "定理" "19.3.11")
    "态射" (&-> (Seal $A) $B) "与在" $Pol "下限制为一个常值函数的态射" (&-> $A $B) "一一对应.")
   (Proof
    "我们将" (Q "在" $Pol "下限制") "理解为" (Q "在" $Pol "透明单子的应用之下") ". 回忆一下, " $eta_*
    "指的是封存的单位."
    (Ol (Li "从" (func $f (Seal $A) $B) "开始." (Br)
            "我们可以使用封存单子的推出定义来得到以下的图:"
            (CD 330 140
                `(,@seal-nodes (b . ,(N 300 110 $B #:w 16)))
                (E 'pa 'a) (E 'pa 'p) (E 'p 's) (E 'a 's $eta_*)
                (E 'a 'b $f^ #:d 17) (E 's 'b $f))
            "其中" $f^ "被定义为" (&compose $f $eta_*) ". 基于我们对于在" $Pol "下限制的理解, 我们想要看看"
            (Trans $f^) ", 即映射" (&-> (@ (Trans $A)) (@ (Trans $B))) ", 表现如何, 所以实际上我们只关心"
            (row-diagram $A (Seal $A) $B $eta_* $f $f^ 16 44 16 70)
            "我们现在使用" $Trans "的函子性以得到以下的图交换:"
            (row-diagram (Trans $A) (Trans (@ (Seal $A))) (Trans $B)
                         (Trans $eta_*) (Trans $f) (Trans $f^) 62 106 62 86)
            "这简化为"
            (row-diagram (Trans $A) $*set (Trans $B) $! (Trans $f) (Trans $f^) 62 28 62 80)
            "所以, 既然" (Trans $f^) "经由终对象分解, 它必然是常值的, 意味着由" (&compose $f $eta_*)
            "定义的" $f^ "在" $Pol "下限制为一个常值函数.")
        (Li "从一个使得" (Trans $f^) "为常值的" (func $f^ $A $B) "开始." (Br)
            "我们再次想要观察" (Seal $A) "的推出图:"
            (CD 330 140
                `(,@seal-nodes (b . ,(N 300 110 $B #:w 16)))
                (E 'pa 'a) (E 'pa 'p) (E 'p 's) (E 'a 's $eta_*)
                (E 'a 'b $f^ #:d 17))
            "注意我们没有已定义的从" (Seal $A) "到" $B "的箭头. 根据推出的泛性质, 如果我们有态射"
            (&-> $A $B) "和" (&-> $P_l $B) ", 那么存在唯一的态射" (&-> (Seal $A) $B)
            "使得一切都很美好等等. 为了得到一个态射" (&-> $P_l $B) ", 我们使用" $f^ "在" $Pol "下为常值的假设." (Br)
            (Trans $f^) "为常值意味着对于任意的" (∈ $x (@ (Trans $A))) ", 我们有"
            (&= (app (@ (Trans $f^)) $x) $c) ", 其中" (∈ $c (@ (Trans $B))) "是某个常量. "
            (ERef "命题" "19.3.7") "是说透明单子同构于函数空间" (^ $A $P_l)
            " (其中开集被当作子终层), 所以这个常量" $c "同构于一个映射" (&-> $P_l $B)
            ", 所以我们可以补全我们的图以得到"
            (CD 330 220
                `(,@seal-nodes (b . ,(N 300 190 $B #:w 16)))
                (E 'pa 'a) (E 'pa 'p) (E 'p 's) (E 'a 's $eta_*)
                (E 'a 'b $f^ #:bend -55 #:d 16) (E 'p 'b $c #:side 1 #:bend 50 #:d 10)
                (E 's 'b (: $! $f) #:dashed? #t))
            "对于每个在" $Pol "下限制为常值函数的" (func $f^ $A $B) ", 都存在唯一的"
            (func $f (Seal $A) $B) ".")))
   (P "上述定理的无干扰性直觉是, 如果我们有一个依赖于封存的 (秘密的, 私有的, 等等) 数据的映射, "
      "那么当我们试图采取一个" (Q "较不安全的") "视角时, 这个映射的行为是不可区分的.")
   (H3. #:id "sec-19.4" "解答")
   ((Env "解答" "19.4.1")
    (ExE "1") "的解答:" (Br)
    "令" $U "在" $Y "中是开的. 那么" $U "是一个上集, 意味着如果" (∈ $a $U) "且" (&<= $a $b) ", 那么"
    (∈ $b $U) ". 设我们有" (∈ $x (app $f^-1 $U)) "和" (∈ $y $X) "使得" (&<= $x $y)
    ". 我们希望证明" (∈ $y (app $f^-1 $U)) "." (Br)
    "既然" (∈ $x (app $f^-1 $U)) ", 我们知道" (∈ (app $f $x) $U) ". 根据单调性, 我们知道"
    (&<= (app $f $x) (app $f $y)) ", 意味着" (∈ (app $f $y) $U) ". 那么" (∈ $y (app $f^-1 $U)) ", 所以"
    (app $f^-1 $U) "是一个上集, 因而是开的.")
   ((Env "解答" "19.4.2")
    (ExE "2") "的解答:"
    (Ol (Li "空集除了是一个上集之外, 也是一个下集 (出于同样的空洞的原因). 那么我们可以写出集合"
            (&= (setI $x (&!= (&cap $x $empty:set) $empty:set)) $empty:set)
            ", 所以空集符合这个刻画. 现在我们来看" (setI $x (&!= (&cap $x $PPPP) $empty:set)) ", "
            (TNote "原文此处将" $PPPP "写作" $P ", 应为笔误.")
            "而这实际上包含了每个" $x ", 因为每个" $x "都是非空的, 所以这个集合等于" $P ".")
        (Li "任意并: 我们想要将" (Union (∈ $i $I) (setI $x (!- $U_i $x))) "写成" (setI $x (!- $? $x))
            ". 某个" $x^ "处于这个并之中意味着什么? 意味着存在某个" $U_j "使得"
            (&!= (&cap $x^ $U_j) $empty:set) ", 这意味着存在某个" $y "使得" (∈ $y $x^) "且" (∈ $y $U_j)
            ". 所以我们可以将其重新表述为, " $x "处于任意并之中, 如果存在某个" (∈ $j $I) "和" (∈ $y $x) "使得"
            (∈ $y $U_j) ". 某个" $j "的存在性可以改述为要求存在某个" (∈ $y $x) "使得"
            (∈ $y (Union (∈ $i $I) $U_i)) ". 那么这等价于某个" (∈ $y (&cap $x (Union (∈ $i $I) $U_i)))
            "的存在性, 所以我们可以将任意并改写为"
            (MB (curb (: $x $\| (&!= (&cap $x (Union (∈ $i $I) $U_i)) $empty:set))) ".")
            (TNote "原文此处漏掉了" (Q (&!= (Mi "&hellip;") $empty:set)) ".")
            "下集的任意并也是一个下集" -- "证明与上集的情形非常类似, 如果你不信服, 可以自己证明. "
            "所以, 我们得到这些集合在任意并下封闭.")
        (Li "有限交: 类似地, 我们可以将" (&cap $O_V $O_U) "改写为" (setI $x (!- (@ (&cap $U $V)) $x))
            ", 而下集在有限交下也是封闭的.")))
   ((Env "解答" "19.4.3")
    (ExE "3") "的解答:" (Br)
    "我们将把" (Seal $A #:l $M) "计算为" (&c* (P_ $M) $A) "的推出. 我们将使用" (ERef "例子" "19.2.10")
    ", 它是针对预层的. 因为这个空间" (Sh $P) "特别好, 在计算逐点的值之后我们不必进行任何花哨的层化. "
    "回忆一下, " (P_ $M) "被当作一个子终层, 所以例如既然" (&!sub (P_ $H) (P_ $M)) ", " (P_ $M) "应用于"
    (P_ $H) "将会是" $empty:set ". 另一方面, " (P_ $M) "和" (P_ $L) "都是" (P_ $M) "的子集, 所以应用返回"
    $1 "." (Br)
    "以下是应用这个单子得到的值:"
    (eqn* ((app (@ (Seal $A #:l $M)) (P_ $L)) $= $1)
          ((app (@ (Seal $A #:l $M)) (P_ $M)) $= $1)
          ((app (@ (Seal $A #:l $M)) (P_ $H)) $= (app $A (P_ $H)))
          ((app (@ (Seal $A #:l $M)) (P_ $top)) $= (app $A (P_ $top)))))
   ((Env "解答" "19.4.4")
    (ERef "引理" "19.2.4") "的解答 (概述)" (Br)
    "令" $e "是" (: $A (Munderover $rrarr (wide $q) (wide $p)) $B) "的一个等化子映射. 我们想要证明" $e
    "是一个单态射, 意思是对于任意的" (&cm (func $f $C $E) (func $g $C $E)) " (其中" $E "是" $e "的定义域), "
    (TNote "原文此处写作" (&cm (func $f $C $A) (func $g $C $A)) ", 应为笔误.")
    "如果我们有" (&= (&compose $e $f) (&compose $e $g)) ", 这蕴涵着" (&= $f $g) ". 所以, 设"
    (&= (&compose $e $f) (&compose $e $g)) "." (Br)
    "根据等化子的性质, 我们知道" (&= (&compose $p $e) (&compose $q $e)) ", 所以我们可以得到"
    (&= (&compose $p $e $f) (&compose $q $e $f)) ". 那么" (&compose $e $f) "也等化" $p "和" $q ". "
    (TNote "原文此处写作" (&compose $e $f) "是" $p "和" $q "的一个等化子, 应为笔误.")
    "根据泛性质, 存在唯一的" $u "使得" (&= (&compose $e $u) (&compose $e $f)) ", 而" $u
    "的唯一性给出" (&= $u $f $g) ", 所以我们有" (&= $f $g) "." (Br)
    "余等化子" $==> "满态射的推理非常类似.")
   ))
