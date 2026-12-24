#lang racket
(provide proofs_and_types_ch8)
(require SMathML "proofs_and_types_defs.rkt")
(define (Ol:i . html*)
  (keyword-apply Ol '(#:attr*) '(((type "i"))) html*))
(define $iff:text (Txt "当且仅当"))
(define $hs (Mspace #:attr* '((width "0.35em"))))
(define $simeq (Mo "&sime;"))
(define-infix* (&simeq $simeq))
(define $ni (Mo "&ni;"))
(define $!<=B (_ (Mo "&nle;") (Rm "B")))
(define $circ (Mi "&compfn;"))
(define $a_circ (_ $a $circ))
(define $a_circ^ (_^ $a $circ $prime))
(define $a_1^ (_prime $a $1))
(define $a_2^ (_prime $a $2))
(define $a^^ (&Prime $a))
(define $beta^^ (&Prime $beta))
(define $x^^ (&Prime $x))
(define $a_i_0 (_ $a $i_0))
(define $set-t (setE $tt:bold))
(define $set-f (setE $ff:bold))
(define $AAAA_fin (_ $AAAA (It "fin")))
(define $PF:script (Scr "PF"))
(define $A&B (&with $AAAA $BBBB))
(define $A->B (&-> $AAAA $BBBB))
(define (Compr x . P*)
  (cur0 (: x $: (apply : P*))))
(define (Tilde f)
  (Mover #:attr* '((accent "true")) f (Mo "&tilde;")))
(define (Dot n)
  (Mover #:attr* '((accent "true")) n (Mo "&dot;")))
(define (DirI e) (DirUnion (&in $i $I) e))
(define (DirU e) (: $dirUnion e))
(define (F: a) (app $F a))
(define (F:: a b) (appl $F a b))
(define (F1 a b) (appl $F_1 a b))
(define (F3 a b) (appl $F_3 a b))
(define (F0 a b) (appl $F_0 a b))
;square of inclusions, arrows pointing upwards
(define (pullback top left right bottom)
  (diagram
   260 190
   (:math 130 14 #:w 90 top)
   (:math 50 95 #:w 80 left)
   (:math 210 95 #:w 80 right)
   (:math 130 176 #:w 90 bottom)
   (:seg 64 80 110 30 #:arrow? #t)
   (:seg 196 80 150 30 #:arrow? #t)
   (:seg 110 160 64 110 #:arrow? #t)
   (:seg 150 160 196 110 #:arrow? #t)))
(define proofs_and_types_ch8
  (list
   (Chap "8" "Coherence空间")
   (P "指称语义最早的工作是由" (Cite* "Scott69") "针对无类型" $lambda "演算作出的, 自那以后已有大量的著述. "
      "他的进路以" (Em "连续性") "为特征, 即保持定向并 (join). 在本章中, 我们引入一种新型的domain论, 其中我们还拥有 (并且保持) "
      "有上界的族的交 (meet) (" (Em "拉回") "). 这种性质被称为" (Em "稳定性") ", 最初是由" (Cite* "Berry")
      "为了尝试给出" (Em "顺序") "算法的一种语义刻画而引入的. 我们将会发现, 这种语义非常适合系统" $sysF
      ", 并且会将我们引向线性逻辑.")
   (Sec "8.1" "一般想法")
   (P "指称语义的基本想法是用相等 (一种静态的概念) 来解释归约 (一种动态的概念). 换一种说法, 我们对演算的不变量建模. "
      "话虽如此, 模型与模型之间却大有不同: 自Gödel (1930) 以来, 人们就知道如何将模型构造为极大一致扩张. "
      "这当然不是我们所指的东西, 因为它没有给出任何" (Em "信息") ".")
   (P "我们心里想的, 毋宁说是从字面上接受那种朴素的解释" -- "即类型" (&-> $U $V) "的一个对象是从" $U "到" $V
      "的一个函数" -- "然后看看我们能否赋予" (Q "函数") "一词以合理的意义. 以这种方式看待事情, "
      "我们试图避免执迷于完备性, 而是去寻找简单的几何想法.")
   (P "首先浮现于脑海的想法如下:"
      (Ul (Li "类型 = 集合.")
          (Li (&-> $U $V) "是从" $U "到" $V "的所有(集合论意义下的)函数的集合.")))
   (P "这种解释固然很好, 但是它什么也没有解释. 计算上有意思的对象就这样淹没在了集合论函数的海洋里. "
      "函数空间也很快会变得极其庞大.")
   (P "Kreisel有以下想法 (遗传有效运算):"
      (Ul (Li "类型 = " $NN "上的部分等价关系.")
          (Li (&-> $U $V) "是满足如下条件的部分递归函数" $f "(的编码)的集合: 如果" (split2 $x $U $y) ", 那么"
              (split2 (app $f $x) $V (app $f $y)) ". 这个集合服从等价关系:"
              (MB (split32 (split2 $f (@-> $U $V) $g)
                           $iff:text
                           (: $forall (&cm $x $y) $hs
                              (@=> (split2 $x $U $y)
                                   (split2 (app $f $x) $V (app $g $y)))))))))
   (P "这更紧密地贴合我们试图建模的计算范式" -- "似乎有点太过紧密了, 因为事实上它所做的几乎不外乎是用句法自身来解释句法, "
      "只是差了一些乏味的编码.")
   (P "Scott的想法要好得多:"
      (Ul (Li "类型 = 拓扑空间.")
          (Li (&-> $U $V) " = 从" $U "到" $V "的连续函数.")))
   (P "可是, 众所周知, 拓扑并不太适合于构造函数空间. 我们应该在什么时候说一列函数收敛" --
      "逐点地, 还是在某种意义上一致地? {原注: 对于这个问题最常见的 (但绝不是普遍的) 回答是使用" (Em "紧开")
      "拓扑, 其中一个函数落在某个基本开集之中, 是指当它限制于某个指定的紧集时, 它的值落在某个指定的开集之中. "
      "这种拓扑只有当空间是局部紧的 (每个点都有一个由紧邻域构成的基) 时才表现良好, "
      "而且即便如此, 函数空间本身也未必是局部紧的.}")
   (P "为了解决这些问题, Scott不得不对他的拓扑空间施加严厉的限制, 而这些限制已经远离了拓扑学的传统几何精神. "
      "{原注: 然而, 存在着一种关于拓扑的逻辑观点, 它已经在计算机科学的语境下由"
      (Cite* "Abr88" "ERobinson" "Smyth" "Vickers") "作了阐述.} "
      "事实上, 他的空间其实只是带有定向并的偏序集: 拓扑是一个附带的特征. "
      "因此, 我们自然会问自己, 拓扑直觉本身是否或许就是错误的, 并去寻找别的东西.")
   (Sec "8.2" "Coherence空间")
   (P "一个" (Em "coherence空间") "是一个满足以下条件的(由集合构成的)集合" $AAAA ": {原注: 法文文本中使用的术语是"
      (I "espace cohérent") ", 而且Plotkin确实也曾使用" (I "coherent") "一词来指称这个二元条件. 然而, "
      (I "coherent space") "是一种已经确立的 (尽管有些古怪的) 用法, 指的是具有由紧开集构成的基的空间, 也称为"
      (Em "谱空间") ". 因此, 这个术语在翻译中作了修改.}"
      (Ol:i (Li "向下封闭性: 如果" (&in $a $AAAA) "且" (&sub $a^ $a) ", 那么" (&in $a^ $AAAA) ".")
            (Li "二元完备性: 如果" (&sub $M $AAAA) "且如果"
                (: $forall (∈ $a_1 $a_2 $M) $hs (@ (&in (&union $a_1 $a_2) $AAAA)))
                ", 那么" (&in (Union $M) $AAAA) ".")))
   (P "特别地, 我们有" (Em "未定义对象") ", " (&in $empty $AAAA) ".")
   (P "读者可以把coherence空间看成是一个" (Q "domain") " (按照包含来偏序); 如此看来, 它是" (Em "代数的")
      " (任何集合都是其有限子集的定向并), 并且满足二元条件 (ii), 因此")
   (diagram
    470 84
    (:math 40 14 $set-t)
    (:math 120 14 $set-f)
    (:math 80 70 $empty)
    (:seg 47 28 72 58)
    (:seg 113 28 88 58)
    (:math 280 14 (setE $0))
    (:math 340 14 (setE $1))
    (:math 400 14 (setE $2))
    (:math 446 14 #:w 40 $..c)
    (:math 280 70 $empty)
    (:seg 280 28 280 58)
    (:seg 334 28 289 60)
    (:seg 390 28 294 64))
   (P "是 (非常基本的) coherence空间, 分别称为" Coh:Bool "和" Coh:Int ", 但是")
   (diagram
    240 150
    (:math 40 14 (setE $1 $2))
    (:math 120 14 (setE $0 $2))
    (:math 200 14 (setE $0 $1))
    (:math 40 82 (setE $0))
    (:math 120 82 (setE $1))
    (:math 200 82 (setE $2))
    (:math 120 138 $empty)
    (:seg 48 28 112 68)
    (:seg 56 28 184 72)
    (:seg 112 28 48 68)
    (:seg 128 28 192 68)
    (:seg 184 28 56 72)
    (:seg 192 28 128 68)
    (:seg 48 96 109 131)
    (:seg 120 96 120 126)
    (:seg 192 96 131 131))
   (P "不是. 然而, 我们将会看到, 将coherence空间看成是无向图要更好一些.")
   (Ssec "8.2.1" "Coherence空间的网")
   (P "考虑" (: (Web $AAAA) $def= (Union $AAAA) $= (Compr $alpha (&in (setE $alpha) $AAAA))) ". " (Web $AAAA)
      "的元素被称为" (Em "token") ", 而token之间的" (Em "模" $AAAA "相干关系") "由"
      (MB (split32 (: (&coh $alpha $alpha^) (Mod $AAAA))
                   $iff:text
                   (&in (setE $alpha $alpha^) $AAAA)))
      "定义, 它是一个自反对称关系, 因而配备了" $coh "的" (Web $AAAA) "是一个图, 被称为" $AAAA "的" (Em "网") ".")
   (P "例如, " Coh:Bool "的网由token " $tt:bold "和" $ff:bold "构成, 它们是不相干的; 类似地, " Coh:Int "的网是一个"
      (Em "离散图") ", 其点是整数. 我们称这样的domain是" (Em "平坦的") ".")
   (P "Coherence空间的网的构造是coherence空间与(自反对称)图之间的一个双射. 从网出发, 我们通过下式恢复coherence空间:"
      (MB (&hArr (&in $a $AAAA)
                 (&conj (&sub $a (Web $AAAA))
                        (: $forall (∈ $alpha_1 $alpha_2 $a) $hs
                           (@ (&coh $alpha_1 $alpha_2) (Mod $AAAA)))))))
   (P "因此, 用图论的术语来说, 一个点恰好就是一个" (Em "团") ", 即一个完全子图.")
   (Ssec "8.2.2" "解释")
   (P "我们的目标是用一个coherence空间" $AAAA "来解释一个类型, 并用" $AAAA "的一个点 (" (Web $AAAA)
      "的相干子集, 一般是无限的: 我们用" $AAAA_fin "表示" (Em "有限") "点的集合) 来解释这个类型的一个项.")
   (P "为了以有效的方式处理" $AAAA "的点, 有必要引入一个" (Em "有限逼近") "的概念. " (&in $a $AAAA) "的一个逼近元是"
      $a "的任意一个子集" $a^ ". Coherence空间的条件 (i) 保证了逼近元仍然在" $AAAA "之中. 最重要的是, "
      $a "有足够多的" (Em "有限") "逼近元:"
      (Ul (Li $a "是其有限逼近元的集合的并.")
          (Li "有限逼近元的集合" $I "是" (Em "定向的") ". 换言之,"
              (Ol:i (Li $I "非空 (" (&in $empty $I) ").")
                    (Li "如果" (∈ $a^ $a^^ $I) ", 那么可以找到" (&in $a $I) "使得" (&sub (&cm $a^ $a^^) $a)
                        " (取" (&= $a (&union $a^ $a^^)) ").")))))
   (P "这来源于以下想法:"
      (Ul (Li "一方面, 我们有" $AAAA "的" (Em "真正的") " (或者说" (Em "全的") ") 对象. 例如, 在" Coh:Bool "中有单元素集合"
              $set-t "和" $set-f ", 在" Coh:Int "中有" (setE $0) ", " (setE $1) ", " (setE $2) ", 等等.")
          (Li "另一方面, 我们有逼近元, 在所考虑的两种过分简单的情形中, " $empty "是其唯一的例子. 它们是" (Em "部分") "对象.")))
   (P "添加部分对象的意义与递归论中的大致相同, 在那里我们从全函数转向部分函数: 例如, 我们给整数 (由单元素集合表示) 添上"
      (Q "未定义的") $empty ".")
   (P "然而, 我们不应该太过看重这种最初的直觉. 例如, 试图确定一个任意的coherence空间" $AAAA
      "的全的点就是误入歧途. 人们或许会认为" $AAAA "的全的点是极大点, 即满足"
      (MB (&=> (: $forall (&in $alpha (Web $AAAA)) $hs
                  (@ $forall (&in $alpha^ $a) $hs (&coh $alpha $alpha^) (Mod $AAAA)))
               (&in $alpha $a)))
      "的点, 而它们也的确是" -- "在简单的情形下 (整数, 布尔值, 等等). 然而, 我们想要在作为复杂类型的解释的coherence空间中定义全性, "
      "使用与可归约性的公式 (见第" (SecRef "6.1") "节) 类似的公式. 这些公式的逻辑复杂度越来越高, "
      "{原注: 一个公式的逻辑复杂度本质上由量词交替的次数决定. 特别地, 我们说一个公式"
      (: $forall $x $. $exists $x^ $. $forall $x^^ $. $..h (appl $P $x $x^ $x^^ $..h)) " (其中" $P
      "是一个原始递归谓词) 具有逻辑复杂度" (_^ $PI $n $0) ", 其中" $n "是量词的数目. 类似地, "
      (: $exists $x $. $forall $x^ $. $exists $x^^ $. $..h (appl $P $x $x^ $x^^ $..h)) "具有逻辑复杂度"
      (_^ $SIGMA $n $0) ".} 而且完全不可预测, 然而极大性的概念却令人绝望地始终是" (_^ $PI $2 $0)
      "的, 因此我们不能指望二者会重合. 事实上, 对于任何给定的coherence空间, 都有许多种全性的概念, 正如对于同一个类型有许多"
      (Em "可归约性候选") " (第" (SecRef "14") "章) 一样. 事实上, 语义把一切都变成了部分的, 而全的对象在其中有点迷失了.")
   (P "从" $AAAA "到" $BBBB "的函数将被看成是由其逼近元唯一地定义的函数, 并且以这种方式是" (Q "连续的")
      ". 这里可以使用一种拓扑的语言, 其中" $AAAA "的子集" (Compr $a (&sub $a_circ $a)) " (对于有限的" $a_circ
      ") 是开的. 然而, 在Scott风格的domain论之中, domain之间的函数恰好就是对于这种拓扑连续的那些函数, 而这里将不再如此.")
   (Sec "8.3" "稳定函数")
   (P "给定两个coherence空间" $AAAA "和" $BBBB ", 一个从" $AAAA "到" $BBBB "的函数" $F "是" (Em "稳定的") ", 如果:"
      (Ol:i (Li (&=> (&in (&sub $a^ $a) $AAAA) (&sub (F: $a^) (F: $a))))
            (Li (&= (F: (DirI $a_i)) (DirI (F: $a_i))) " (定向并)")
            (Li (&=> (&in (&union $a_1 $a_2) $AAAA)
                     (&= (F: (&cap $a_1 $a_2)) (&cap (F: $a_1) (F: $a_2))))
                " (" (B "St") ")")))
   (P "第一个条件是说" $F "保持逼近: 如果我们在开始时提供更多的信息 (" $a "而不是" $a^
      "), 那么我们最后就会得到更多的回报. 换一种说法, " $F "只使用关于其参数的" (Em "正面") "信息.")
   (P "第二个条件陈述了连续性:"
      (MB (&= (F: $a)
              (DirU (Compr (F: $a_circ) (&cm (&sub $a_circ $a) (Txt $a_circ "有限"))))))
      "(ii) 的这一特殊情形事实上与其等价.")
   (P "若将一个coherence空间看成是一个范畴, 其中从" $a^ "到" $a "的态射是包含" (&sub $a^ $a)
      ", 那么第一个条件陈述了稳定函数是一个" (Em "函子") ", 而第二个条件陈述了它保持" (Em "滤过余极限")
      ". 这两个条件在拓扑的背景下完全是我们所熟悉的; 最后一个条件" -- "稳定性这一性质本身" --
      "则不再如此, 它没有明显的拓扑意义. 乍看之下它有点古怪, 但是用范畴的话来说, 它只是在说拉回")
   (pullback (&union $a_1 $a_2) $a_1 $a_2 (&cap $a_1 $a_2))
   (P "必须得到保持. 我们的意图是, 这应该对于任何有上界的集合" (setE $a_1 $a_2 $..h)
      "成立, 而不仅仅是有限的集合, 但是在强有限逼近 (即这样的事实: 用作逼近的元素之下只有有限多个元素, "
      "这在Scott的理论中一般并不成立) 的背景下, 我们不需要这么说.")
   (P "让我们给出一个例子以表明" $a_1 "和" $a_2 "之间相干这一假设不能去掉. 我们想要能够将从" $NN "到" $NN
      "的所有函数都表示为从" Coh:Int "到" Coh:Int "的稳定函数, 特别是" (&= (app $f $0) (app $f $1) $0) ", "
      (&= (app $f (&+ $n $2)) $1) ". 这迫使" (&= (F: (setE $0)) (F: (setE $1)) (setE $0)) ", "
      (&= (F: (setE (&+ $n $2))) (setE $1)) ", 并且根据单调性, " (&= (F: $empty) $empty) ". 现在, "
      (: (&= (F: (&cap (setE $0) (setE $1))) (F: $empty) $empty) $!= (&cap (F: (setE $0)) (F: (setE $1))))
      "; 拯救我们的是" $0 "和" $1 "的不相干性, 它使得" (&!in (&union (setE $0) (setE $1)) Coh:Int) ".")
   (P "我们将会看到, 这一性质在某些情形下迫使" (Em "最小") "逼近元存在, 只需取一个有上界的集合的交.")
   (Ssec "8.3.1" "平坦空间上的稳定函数")
   (P "让我们来看看从" Coh:Int "到" Coh:Int "的稳定函数" $F ":"
      (Ul (Li "如果" (&= (F: $empty) (setE $n)) ", 那么对于所有" (&in $a Coh:Int) ", " (&= (F: $a) (setE $n)) ".")
          (Li "否则的话, " (&= (F: $empty) $empty) ": 我们考虑部分函数" $f ", 它恰好在满足"
              (&!= (F: (setE $n)) $empty) "的整数" $n "上有定义, 在这种情况下我们令"
              (&= (setE (app $f $n)) (F: (setE $n))) ", 并且我们记" (&= $F (Tilde $f)) ".")))
   (P "因此, 我们找到了:"
      (Ul (Li (Q "天生的") "常函数" (Dot $n) ": " (&= (app (Dot $n) $a) (setE $n)) ";")
          (Li "函数" (Tilde $f) ", 其中包括" (Q "常函数") (&= (app (Tilde $f) $empty) $empty) ", "
              (&= (app (Tilde $f) (setE $m)) (setE $n)) ", 它们与前者的区别仅仅在于" $empty "处的值.")))
   (Ssec "8.3.2" "并行或")
   (P "让我们来寻找从" (&cm Coh:Bool Coh:Bool) "到" Coh:Bool "的所有表示析取的二元稳定函数, 所谓表示析取, 是指对于用"
      $tt:bold "和" $ff:bold "对" $alpha "和" $beta "作出的每种代换, 都有"
      (&= (F:: (setE $alpha) (setE $beta)) (setE (&disj $alpha $beta))) ".")
   (P "当" (&sub $a^ $a) "且" (&sub $b^ $b) "时, 我们必须有" (&sub (F:: $a^ $b^) (F:: $a $b)) ". 特别地, 如果"
      (&= (F:: $empty $empty) $set-t) " (或者" $set-f "), 那么" $F "恒取值" $tt:bold " (或者" $ff:bold
      "), 而这是不可能的. 类似地, 我们有" (&= (F:: $set-f $empty) (F:: $empty $set-f) $empty) ", 因为"
      (&= (&sub (F:: $set-f $empty) (F:: $set-f $set-t)) $set-t) "且"
      (&= (&sub (F:: $set-f $empty) (F:: $set-f $set-f)) $set-f) ".")
   (P (&= (F:: $set-t $empty) $set-t) "是可能的, 但是这样的话" (&= (F:: $empty $set-t) $empty)
      ": 的确, 如果我们对于两个参数写下第三个条件:"
      (MB (&=> (&conj (&in (&union $a_1 $a_2) Coh:Bool) (&in (&union $b_1 $b_2) Coh:Bool))
               (&= (F:: (&cap $a_1 $a_2) (&cap $b_1 $b_2))
                   (&cap (F:: $a_1 $b_1) (F:: $a_2 $b_2)))))
      "并将其应用于" (&= $a_1 $set-t) ", " (&= $a_2 $empty) ", " (&= $b_1 $empty) ", " (&= $b_2 $set-t) ", 那么"
      (&= (F:: $empty $set-t) $set-t) "就会给出" (&= (F:: $empty $empty) $set-t) ".")
   (P "根据对称性, 我们得到了两个函数:"
      (Ul (Li (&= (F1 $set-t $empty) (F1 $set-t $set-t) (F1 $set-t $set-f) (F1 $set-f $set-t) $set-t))
          (Li (&= (F1 $set-f $set-f) $set-f))
          (Li (&= (F1 $empty $empty) (F1 $set-f $empty) (F1 $empty $set-t) (F1 $empty $set-f) $empty)))
      "以及" (&= (appl $F_2 $a $b) (F1 $b $a)) ".")
   (P "还剩下另一个解:"
      (Ul (Li (&= (F3 $set-t $set-t) (F3 $set-f $set-t) (F3 $set-t $set-f) $set-t))
          (Li (&= (F3 $set-f $set-f) $set-f))
          (Li "其他情形下为" $empty ".")))
   (P "稳定性条件被用来排除以下情形:"
      (Ul (Li (&= (F0 $set-t $empty) (F0 $empty $set-t) $set-t))))
   (P "我们对这个例子有什么不满呢? 它违反了" (Em "最小数据") "原理: 我们有" (&= (F0 $set-t $set-t) $set-t)
      "; 我们试图为参数的序对" (&cm $set-t $set-t) "找到一个已经能给出" $set-t "的最小逼近元; 现在, 可供我们使用的有"
      (&cm $empty $set-t) "和" (&cm $set-t $empty) ", 它们都是极小的 (" (&cm $empty $empty) "行不通) 且互不相同.")
   (P "当然, 知道对于这种问题我们总是有一个特别的 (" (Em "最小的") ") 解 (而不是许多" (Em "极小的")
      "解), 从根本上简化了大量的计算.")
   (Sec "8.4" "两个coherence空间的直积")
   (P "一个将" (&cm $AAAA $BBBB) "映射到" $CCCC "的二元函数" $F "是稳定的, 如果:"
      (Ol:i (Li (&=> (&conj (&in (&sub $a^ $a) $AAAA) (&in (&sub $b^ $b) $BBBB))
                     (&sub (F:: $a^ $b^) (F:: $a $b))))
            (Li (&= (F:: (DirI $a_i) (DirUnion (&in $j $J) $b_j))
                    (DirUnion (&in (tu0 $i $j) (&c* $I $J)) (F:: $a_i $b_j)))
                " (定向并)")
            (Li (&=> (&conj (&in (&union $a_1 $a_2) $AAAA) (&in (&union $b_1 $b_2) $BBBB))
                     (&= (F:: (&cap $a_1 $a_2) (&cap $b_1 $b_2))
                         (&cap (F:: $a_1 $b_1) (F:: $a_2 $b_2))))
                " {译注: 原文此处将" (&cap $b_1 $b_2) "写作" (&cap $b $b_2) ", 应为笔误.}")))
   (P "同样地, 我们定义任意多个参数的稳定性. 注意到, 尽管分别" (Em "连续")
      "足以推出联合连续, 两个参数的稳定性却等价于对每个参数分别稳定, 再加上保持拉回")
   (pullback (tu0 $a $b) (tu0 $a $b^) (tu0 $a^ $b) (tu0 $a^ $b^))
   (P "(其中" (&in (&sub $a^ $a) $AAAA) "且" (&in (&sub $b^ $b) $BBBB) ") 这一附加条件.")
   (P "我们想要避免研究两个 (或者更多) 变量的稳定函数, 因此将其归约为一元的情形. 为此, 我们将引入两个coherence空间的"
      (Em "(直)积") $A&B ". 这个记号来自线性逻辑.")
   (P "如果" $AAAA "和" $BBBB "是两个coherence空间, 我们按照以下方式定义" $A&B ":"
      (MB (&= (Web $A&B)
              (&+ (Web $AAAA) (Web $BBBB))
              (&union (&c* (setE $1) (Web $AAAA)) (&c* (setE $2) (Web $BBBB)))))
      (MB (Tab #:attr* '((columnspacing "1.5em") (rowspacing "0.8em")) "left"
               (list (: (&coh (tu0 $1 $alpha) (tu0 $1 $alpha^)) (Mod $A&B))
                     (Txt "当且仅当" (&coh $alpha $alpha^) (Mod $AAAA)))
               (list (: (&coh (tu0 $2 $beta) (tu0 $2 $beta^)) (Mod $A&B))
                     (Txt "当且仅当" (&coh $beta $beta^) (Mod $BBBB)))
               (list (: (&coh (tu0 $1 $alpha) (tu0 $2 $beta)) (Mod $A&B))
                     (Txt "对于所有" (&in $alpha (Web $AAAA)) "和" (&in $beta (Web $BBBB)))))))
   (P "特别地, " $A&B "的点 (" (Web $A&B) "的相干子集) 可以唯一地写成"
      (&union (&c* (setE $1) $a) (&c* (setE $2) $b)) ", 其中" (&in $a $AAAA) ", " (&in $b $BBBB)
      ". 请读者证明这是范畴意义下的积 (在下一章定义解释的时候, 我们会回到这一点上来).")
   (P "给定一个从" (&cm $AAAA $BBBB) "到" $CCCC "的稳定函数" $F ", 我们按照下式定义一个从" $A&B "到" $CCCC "的函数" $G ":"
      (MB (&= (app $G (&union (&c* (setE $1) $a) (&c* (setE $2) $b))) (F:: $a $b)))
      $G "是稳定的, 这是立即的; 反过来, 相同的公式从一个稳定的一元函数" $G "定义了一个稳定的二元函数" $F
      ", 并且这两种变换互逆.")
   (Sec "8.5" "函数空间")
   (P "我们以" (Q "类型 = coherence空间") "这一想法开始. 前一节定义了coherence空间的一种积, 它对应于类型的积, "
      "但是我们要怎么处理箭头呢? 我们想要将" $A->B "定义为从" $AAAA "到" $BBBB
      "的稳定函数的集合, 但是它并没有被呈现为一个coherence空间. 因此, 我们将会给出稳定函数的集合的一种特定的表示, "
      "以使其成为一个coherence空间.")
   (Ssec "8.5.1" "稳定函数的迹")
   (Lem "令" $F "是一个从" $AAAA "到" $BBBB "的稳定函数, 并令" (&in $a $AAAA) ", " (&in $beta (F: $a)) "; 那么"
        (Ol:i (Li "可以找到有限的" (&sub $a_circ $a) "使得" (&in $beta (F: $a_circ)) ".")
              (Li "如果" $a_circ "在 (i) 的解之中被选取为对于包含是极小的, 那么" $a_circ "是" (Em "最小的")
                  ", 并且特别地是" (Em "唯一的") ".")))
   (Pf (Ol:i (Li "记" (&= $a (DirI $a_i)) ", 其中" $a_i "是" $a "的有限子集. 那么" (&= (F: $a) (DirI (F: $a_i)))
                 ", 并且如果" (&in $beta (F: $a)) ", 那么对于某个" (&in $i_0 $I) ", " (&in $beta (F: $a_i_0)) ".")
             (Li "设" $a_circ "是极小的, 并令" (&sub $a^ $a) "满足" (&in $beta (F: $a^)) ". 那么"
                 (&in (&sub (&union $a_circ $a^) $a) $AAAA) ", 因此" (&in (&union $a_circ $a^) $AAAA) "且"
                 (&in $beta (&= (&cap (F: $a_circ) (F: $a^)) (F: (&cap $a_circ $a^)))) ". 既然" $a_circ
                 "是极小的, 这就迫使" (&sub $a_circ (&cap $a_circ $a^)) " {译注: 原文此处写作"
                 (&sub $a_circ (&union $a_circ $a^)) ", 应为笔误.}, 因此" (&sub $a_circ $a^) ", 从而" $a_circ "的确是"
                 (Em "最小的") ". 换一种说法, 我们说过我们意图让稳定性指的是" (Em "任意") "有上界的族的交, 而这里我们只是在取满足"
                 (&in $beta (F: $a^)) "的有限的" (&sub $a^ $a) "的交.")))
   (P (Em "迹") (Tr* $F) "是满足以下条件的序对" (tu0 $a_circ $beta) "的集合:"
      (Ol:i (Li $a_circ "是" $AAAA "的一个有限点, 且" (&in $beta (Web $BBBB)))
            (Li (&in $beta (F: $a_circ)))
            (Li "如果" (&sub $a^ $a_circ) "且" (&in $beta (F: $a^)) ", 那么" (&= $a^ $a_circ) ".")))
   (P (Tr* $F) "通过公式"
      (MB (split16 (@ (Bf "App"))
                   (&= (F: $a) (Compr $beta $exists (&sub $a_circ $a) $hs (&in (tu0 $a_circ $beta) (Tr* $F))))))
      "唯一地决定了" $F ", 这可以由引理立即得到. 特别地, 函数" (&\|-> $F (Tr* $F)) "是一一的.")
   (P "例如, 考虑第" (SecRef "8.3.2") "小节中引入的从" (&with Coh:Bool Coh:Bool) "到" Coh:Bool "的稳定函数" $F_1
      ". 它的迹" (Tr* $F_1) "的元素是:"
      (MB (split32 (tu0 (setE (tu0 $1 $tt:bold)) $tt:bold)
                   (tu0 (setE (tu0 $1 $ff:bold) (tu0 $2 $tt:bold)) $tt:bold)
                   (tu0 (setE (tu0 $1 $ff:bold) (tu0 $2 $ff:bold)) $ff:bold)))
      "我们可以将其读作规格说明:"
      (Ul (Li "如果第一个参数为" (Em "真") ", 那么结果为" (Em "真") ";")
          (Li "如果第一个参数为" (Em "假") "而第二个为" (Em "真") ", 那么结果为" (Em "真") ";")
          (Li "如果第一个参数为" (Em "假") "而第二个为" (Em "假") ", 那么结果为" (Em "假") ".")))
   (Ssec "8.5.2" "函数空间的表示")
   (Prop "当" $F "取遍从" $AAAA "到" $BBBB "的稳定函数时, 它们的迹给出了一个coherence空间的点, 这个coherence空间记作" $A->B ".")
   (Pf "让我们按照以下方式定义coherence空间" $CCCC ": " (&= (Web $CCCC) (&c* $AAAA_fin (Web $BBBB))) " (" $AAAA_fin
       "是" $AAAA "的有限点的集合), 其中" (&coh (tu0 $a_1 $beta_1) (tu0 $a_2 $beta_2)) (Mod $CCCC) ", 如果"
       (Ol:i (Li (&=> (&in (&union $a_1 $a_2) $AAAA) (: (&coh $beta_1 $beta_2) (Mod $BBBB))))
             (Li (&=> (&conj (&in (&union $a_1 $a_2) $AAAA) (&!= $a_1 $a_2))
                      (: (&!= $beta_1 $beta_2) (Mod $BBBB)))))
       (P "在第" (SecRef "12.3") "节中, 我们将会看到一种更加对称的写法.")
       (P "如果" $F "是稳定的, 那么根据构造, " (Tr* $F) "是" (Web $CCCC) "的一个子集. 我们来验证"
          (tu0 $a_1 $beta_1) "和" (&in (tu0 $a_2 $beta_2) (Tr* $F)) "模" $CCCC "的相干性:"
          (Ol:i (Li "如果" (&in (&union $a_1 $a_2) $AAAA) ", 那么"
                    (&sub (setE $beta_1 $beta_2) (F: (&union $a_1 $a_2))) ", 因此"
                    (&coh $beta_1 $beta_2) (Mod $BBBB) ".")
                (Li "如果" (&= $beta_1 $beta_2) "且" (&in (&union $a_1 $a_2) $AAAA) ", 那么将引理应用于"
                    (&in $beta_1 (F: (&union $a_1 $a_2))) "就给出" (&= $a_1 $a_2) ".")))
       (P "反过来, 令" $f "是" $CCCC "的一个点. 我们通过以下公式定义一个从" $AAAA "到" $BBBB "的函数:"
          (MB (split16 (@ (Bf "App"))
                       (&= (F: $a) (Compr $beta $exists (&sub $a_circ $a) $hs (&in (tu0 $a_circ $beta) $f)))))
          (Ol:i (Li $F "是单调的: 立即可得.")
                (Li "如果" (&= $a (DirI $a_i)) ", 那么根据单调性, " (&sub (DirI (F: $a_i)) (F: $a))
                    ". 反过来, 如果" (&in $beta (F: $a)) ", 这意味着存在一个有限的" $a^ ", " (&sub $a^ $a) ", 使得"
                    (&in $beta (F: $a^)) "; 但是既然" (&sub $a^ (DirI $a_i)) ", 那么对于某个" $k "我们有" (&sub $a^ $a_k)
                    " (这就是为什么" $I "被选取为定向的!), 因此" (&in $beta (F: $a_k)) ", 从而相反方向的包含得以确立.")
                (Li "如果" (&in (&union $a_1 $a_2) $AAAA) ", 那么根据单调性, "
                    (&sub (F: (&cap $a_1 $a_2)) (&cap (F: $a_1) (F: $a_2))) ". 反过来, 如果"
                    (&in $beta (&cap (F: $a_1) (F: $a_2))) ", 这意味着对于某些适当的" (&sub $a_1^ $a_1) "和"
                    (&sub $a_2^ $a_2) ", " (∈ (tu0 $a_1^ $beta) (tu0 $a_2^ $beta) $f) ". 但是" (tu0 $a_1^ $beta) "和"
                    (tu0 $a_2^ $beta) "是相干的, 并且" (&in (&sub (&union $a_1^ $a_2^) (&union $a_1 $a_2)) $AAAA) ", 因此"
                    (&= $a_1^ $a_2^) ", " (&sub $a_1^ (&cap $a_1 $a_2)) "且" (&in $beta (F: (&cap $a_1 $a_2))) ".")
                (Li "我们差点忘了证明" $F "将" $AAAA "映射到" $BBBB "之中: 对于" (&in $a $AAAA) ", " (F: $a) "是" (Web $BBBB)
                    "的一个子集, 而我们同样有必要证明它的相干性! 现在, 如果" (∈ $beta^ $beta^^ (F: $a))
                    ", 这意味着对于适当的" (&sub (&cm $a^ $a^^) $a) ", " (∈ (tu0 $a^ $beta^) (tu0 $a^^ $beta^^) $f)
                    "; 但是这样的话" (&in (&sub (&union $a^ $a^^) $a) $AAAA) ", 因此, 既然" (tu0 $a^ $beta^) "和"
                    (tu0 $a^^ $beta^^) "是相干的, 那么" (&coh $beta^ $beta^^) (Mod $BBBB) ".")))
       (P "最后, 很容易检查这些构造是互逆的."))
   (P "事实上, 相同的应用公式也出现在Scott的domain论 " (Cite* "Scott76") " 之中, 但是相应的" (Q "迹") "的概念要更加复杂.")
   (Ssec "8.5.3" "Berry序")
   (P "作为一个coherence空间, " $A->B "自然地按照包含排序. 于是, " $A->B "与从" $AAAA "到" $BBBB
      "的稳定函数之间的双射诱导了一个序关系:"
      (MB (split32 (&<=B $F $G) $iff:text (&sub (Tr* $F) (Tr* $G))))
      "事实上, " (Em "Berry序") $<=B "由下式给出:"
      (MB (split32 (&<=B $F $G)
                   $iff:text
                   (: $forall (∈ $a^ $a $AAAA) $hs
                      (@=> (&sub $a^ $a) (&= (F: $a^) (&cap (F: $a) (app $G $a^))))))))
   (Pf "如果" (&<=B $F $G) ", 那么对于所有" $a ", " (&sub (F: $a) (app $G $a)) " (取" (&= $a $a^) "). 令"
       (&in (tu0 $a $beta) (Tr* $F)) "; 那么" (&in $beta (&sub (F: $a) (app $G $a))) ". 我们试图证明"
       (&in (tu0 $a $beta) (Tr* $G)) ". 令" (&sub $a^ $a) "满足" (&in $beta (app $G $a^)) "; 那么"
       (&in $beta (&= (&cap (F: $a) (app $G $a^)) (F: $a^))) ", 这迫使" (&= $a^ $a) "."
       (P "反过来, 如果" (&sub (Tr* $F) (Tr* $G)) ", 那么很容易看出对于所有" $a ", " (&sub (F: $a) (app $G $a))
          ". 特别地, 如果" (&sub $a^ $a) ", 那么" (&sub (F: $a^) (&cap (F: $a) (app $G $a^))) ". 现在, 如果"
          (&in $beta (&cap (F: $a) (app $G $a^))) ", 那么可以找到" (&sub $a_circ $a) ", " (&sub $a_circ^ $a^) "使得"
          (MB (: (tu0 $a_circ $beta) $in (&sub (Tr* $F) (Tr* $G)) $ni (tu0 $a_circ^ $beta)))
          "因此" (tu0 $a_circ $beta) "和" (tu0 $a_circ^ $beta) "是相干的, 并且既然"
          (&in (&sub (&union $a_circ $a_circ^) $a) $AAAA) ", 我们就有" (&= $a_circ $a_circ^) ", 且"
          (&in $beta (&sub (&= (F: $a_circ^) (F: $a_circ)) (F: $a^))) "."))
   (P "作为一个例子, 很容易看出 (使用" $<=B "的刻画之一) " (: $F_3 $!<=B $F_1) " (见第" (SecRef "8.3.2")
      "小节), 尽管对于所有" (∈ $a $b Coh:Bool) ", " (&sub (F3 $a $b) (F1 $a $b)) ". 也请读者证明恒等函数是极大的.")
   (P "Berry序是说, 对于" (&with (@-> $AAAA $BBBB) $AAAA) "中的" (&sub $a^ $a) ", 求值保持" (Em "拉回")
      " (参见第" (SecRef "8.4") "节中的那个)")
   (pullback (tu0 $G $a) (tu0 $G $a^) (tu0 $F $a) (tu0 $F $a^))
   (P "因此, 这恰好就是为了使求值稳定, 我们在" $A->B "上所需要的那个序关系.")
   (Ssec "8.5.4" "部分函数")
   (P "让我们通过计算" (&-> Coh:Int Coh:Int) "来看看这种构造是如何运作的. 我们有"
      (&simeq (_ Coh:Int (It "fin")) (&union $NN (setE $empty))) "且" (&= (Web Coh:Int) $NN) ", 因此"
      (&simeq (Web (&-> Coh:Int Coh:Int)) (&c* (@ (&union $NN (setE $empty))) $NN)) ", 其中"
      (Ol:i (Li (&coh (tu0 $n $m) (tu0 $n^ $m^)) ", 如果" (&=> (&= $n $n^) (&= $m $m^)))
            (Li (&coh (tu0 $empty $m) (tu0 $empty $m))))
      "而其他情形下均不相干. 这是表示部分函数的coherence空间与表示" (Q "天生的") "常函数的空间的" (Em "直和")
      " (见第" (SecRef "12.1") "节). 让我们忽略后一部分而专注于由条件 (i) 在网" (&c* $NN $NN) "上定义的空间" $PF:script ".")
   (P $PF:script "上的序关系是什么呢? 那么, " (&in $f $PF:script) "是一个由序对" (tu0 $n $m) "构成的集合, 满足如果"
      (∈ (tu0 $n $m) (tu0 $n $m^) $f) ", 那么" (&= $m $m^) ", 而这恰恰是部分函数的通常的" (Q "图")
      "表示. 既然Berry序就对应于包含, 它就是部分函数上通常的扩张序.")
   (P "在Berry序下, 部分函数" (Tilde $f) "和天生的常函数" (Dot $n) "是不可比较的. 然而, " (Em "逐点地")
      ", 对于任何不取零以外的值的部分函数, 我们都有" (&< (Tilde $f) (Dot $0))
      ", 而这样的部分函数有无限多个. 我们的语义的一个优点在于, 它避免了这种" (Em "紧")
      "对象之下有无限多个对象的现象. {原注: 拓扑中的紧性概念纯粹是序论的: 如果对于某个" (Em "定向") "集" $I ", "
      (&<= $a (DirU $I)) ", 那么对于某个" (&in $b $I) ", " (&<= $a $b)
      ". 除了Scott的domain论之外, 它还在环论中作为Noether性出现, 在泛代数中作为有限可表现性出现.}")
   (P "Berry序的另一个后果出现在一个更简单的类型上: 在函数空间" (&-> Coh:Sgl Coh:Sgl) "之中, 其中" Coh:Sgl
      "是恰有一个token的coherence空间 (第" (SecRef "12.6") "节). 在逐点(Scott)序下, 恒等函数在" (Q "天生的") "常函数"
      (setE (Mi "&bull;")) "之下, 而在Berry序下它们是不可比较的. 这意味着, 与Scott语义不同, 在稳定语义中, "
      "一个测试程序有可能在恒等函数 (它读取其输入) 上成功, 却在常函数 (它不读取输入) 上失败.")
   ))
