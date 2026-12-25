#lang racket
(provide domain_theory_p5)
(require SMathML "domain_theory_defs.rkt")
;local notation
(define $id (Sf "id"))
(define $im (Sf "im"))
(define (Im f) (app $im f))
(define $Kc (Sf "K"))
(define (Kc D) (app $Kc D))
(define $apply (Sf "apply"))
(define $Curry (Sf "Curry"))
(define (Curry f) (app $Curry f))
(define $inl (Sf "inl"))
(define $inr (Sf "inr"))
(define $up (Tt "up"))
(define $bilim (Sf "bilim"))
(define $dom:sf (Sf "dom"))
(define $codom:sf (Sf "codom"))
(define $bang (Mo "!" #:attr* '((lspace "0") (rspace "0"))))
(define $bot! (: $bot $bang))
(define (Bot C) (_ C $bot))
(define (Bot! C) (_ C $bot!))
(define $DCPO (Cat "DCPO"))
(define $CONT (Cat "CONT"))
(define $ALG (Cat "ALG"))
(define $Ccat (Cat "C"))
(define $I:cat (Cat "I"))
(define $dunion (Mo "&#8845;"))
(define $csum (Mo "&oplus;"))
(define $smash (Mo "&otimes;"))
(define $mt (Mo "&sqcap;"))
(define $leftrightharpoons (Mo "&#8651;"))
(define-infix*
  (&dunion $dunion)
  (&csum $csum)
  (&smash $smash)
  (&mt $mt))
(define (Comp . x*) (apply &compose x*))
;a calculation whose rows carry their own relation: (Calc* (list lhs rel rhs) ...)
(define (Calc* . row*)
  (apply Tab #:attr* '((columnspacing "0.3em")) "right center left"
         (map (lambda (r) (list (or (car r) "") (cadr r) (caddr r))) row*)))
(define (Fam x i) (_ (@ x) i))
(define (Arr f a b) (&: f (&-> a b)))
;embedding projection pair  e: D <=> E : p
(define (EP e D E p) (: (&: e (: D $leftrightharpoons E)) (Mo ":") p))
(define $mn (: $m $n))
(define (_mn x) (_ x (: $m $n)))
(define (Sub2 x a b) (_ x (: a b)))
(define $n<=m (&<= $n $m))
(define $n<=m-in-N (&<= $n (&in $m $NN)))
(define $D_n (_ $D $n))
(define $D_m (_ $D $m))
(define $e_mn (_ $e (: $m $n)))
;the expanding sequence ⟨(D_n)_{n∈N}, (e_mn: D_n → D_m)_{n≤m∈N}⟩
(define ExpSeq
  (tupa0 (_ (@ $D_n) (&in $n $NN))
         (_ (@ (Arr $e_mn $D_n $D_m)) $n<=m-in-N)))
(define (Tuple x i I) (tupa0 (: x (Mo ":") (&in i I))))
(define (Tup-n x) (Tuple (_ x $n) $n $NN))
(define (k>= . x*) (&>= $k (apply &cm x*)))
(define $check (Mtext "&check;"))
(define (Cell s) (Td #:attr* '((style "text-align: center; padding: 0 0.6em")) s))
(define (SumRow label . c*)
  (apply Tr (Td #:attr* '((style "text-align: right; padding-right: 0.8em")) label)
         (map (lambda (c) (Cell (case c ((+) (Mtext "+")) ((v) $check) (else "")))) c*)))
(define (Hd . x*)
  (Th #:attr* '((style "font-size: smaller; padding: 0 0.6em")) (apply Span x*)))
;figure 8: the coalesced sum of two pointed dcpo's
(define fig-8
  (diagram 300 110
           (:path "M 10 10 L 130 10 L 150 100 Z")
           (:path "M 170 10 L 290 10 L 150 100 Z")))
;figure 9: an expanding sequence of finite domains
(define (open x y) (:node (* x 0.4) (* y 0.4)))
(define (closed x y) (:dot (* x 0.4) (* y 0.4)))
(define (ed x1 y1 x2 y2) (:seg (* x1 0.4) (* y1 0.4) (* x2 0.4) (* y2 0.4)))
(define fig-9
  (apply
   diagram 540 128
   (append
    (list (ed 305 298 140 175) (ed 305 298 470 175)
          (ed 720 298 595 258) (ed 595 258 553 175) (ed 720 298 637 217) (ed 637 217 553 175)
          (ed 720 298 678 175) (ed 720 298 760 135)
          (ed 720 298 760 217) (ed 760 217 885 175) (ed 720 298 843 258) (ed 843 258 885 175)
          (ed 1133 298 1008 258) (ed 1008 258 968 175) (ed 1133 298 1050 217) (ed 1050 217 968 175)
          (ed 1133 298 1091 175) (ed 1133 298 1175 133)
          (ed 1133 298 1175 217) (ed 1175 217 1298 175) (ed 1133 298 1256 258) (ed 1256 258 1298 175)
          (ed 1091 175 1050 93) (ed 1091 175 1091 93) (ed 1091 175 1133 93)
          (ed 1175 133 1133 50) (ed 1175 133 1160 50) (ed 1175 133 1190 50) (ed 1175 133 1222 50))
    (list (open 58 298)
          (closed 305 298) (open 140 175) (open 470 175)
          (closed 720 298) (closed 553 175) (closed 885 175)
          (open 595 258) (open 637 217) (open 678 175) (open 760 135) (open 760 217) (open 843 258)
          (closed 1133 298) (closed 968 175) (closed 1298 175)
          (closed 1008 258) (closed 1050 217) (closed 1175 217) (closed 1256 258)
          (closed 1091 175) (closed 1175 133)
          (open 1050 93) (open 1091 93) (open 1133 93)
          (open 1133 50) (open 1160 50) (open 1190 50) (open 1222 50)))))
(define domain_theory_p5
  (list
   (H3. "有穷构造" #:id "sec-3.2")
   (P "在这一节中, 我们将介绍几种把domain组合在一起的基本方式, 以便从简单的结构构建出复杂的结构. "
      "我们感兴趣的是这些构造的三个方面. 第一个方面只是序论上的定义, 以及我们停留在dcpo和"
      "Scott连续函数之内的证明. 第二个方面是这样一个问题: 构造如何以基的方式来描述, "
      "以及近似原理能否得以保留. 最后, 第三个方面是构造具有什么样的泛性质的问题. "
      "这是范畴论的观点. 由于本手册包含一个关于范畴论的章节 [Poi92] (特别是第2章), "
      "我们无需在这里重复那些论证, 来说明为什么这是看待这些类型构造子的一种富有成果而又富有启发的方式.")
   (P "然而, 我们感兴趣的范畴有好几个, 而一个构造在不同的背景下可能扮演不同的角色. "
      "因此, 让我们列出在这一点上看起来适合作为" (Em "论域") "的那些范畴. 首先是" $DCPO
      ", 即" (Ref "sec-2.1") "中引入的由dcpo和Scott连续函数构成的范畴. "
      "我们可以限制对象, 只取连续domain, 或者更特殊地, 只取代数domain. 这样我们就得到了"
      $DCPO "的满子范畴" $CONT "和" $ALG ". 其中每一个都可以通过要求对象具有底元素来进一步限制 ("
      (Ref "e-2.1.19") "告诉了我们为什么会有兴趣这样做), 由此得到范畴" (Bot $DCPO) ", "
      (Bot $CONT) "和" (Bot $ALG) ". 每个对象中有一个特异点, 这暗示着态射应该保持它们. "
      "但是这在语义中并不真正合适; 严格函数与某种特定的求值策略绑在一起. "
      "对于我们而言, 这意味着还有另一串范畴, " (Bot! $DCPO) ", " (Bot! $CONT) "和" (Bot! $ALG)
      ", 其中对象具有底元素, 而态射是严格且Scott连续的. 最后, 我们可以把连续domain和代数domain的"
      "(极小)基的大小限制为可数的. 我们用前缀" (Q (: $omega "-")) "来表示这一点.")
   (H4* "笛卡尔积" #:id "sec-3.2.1")
   ((Definition #:id "e-3.2.1")
    "两个dcpo" $D "和" $E "的" (B "笛卡尔积") "由下列数据给出:"
    (MB (Lines (&cm (&= (&c* $D $E) (setI (tupa0 $x $y) (&cm (&in $x $D) (&in $y $E)))) "")
               (Txt (&sqsube (tupa0 $x $y) (tupa0 $x^ $y^)) "&nbsp;当且仅当&nbsp;"
                    (&sqsube $x $x^) "&nbsp;并且&nbsp;" (&sqsube $y $y^) "."))))
   (P "这不过是通常的集合的积, 再加上逐坐标的序. 通过归纳, 我们可以为有穷非空的一族dcpo定义笛卡尔积. "
      "对于空指标集上的积, 我们把结果定义为一个固定的单元素dcpo " $II ".")
   ((Proposition #:id "e-3.2.2")
    "dcpo的笛卡尔积是一个dcpo. 上确界和下确界是逐坐标计算的.")
   (P "每个积" (&c* $D $E) "都伴随着两个投影:"
      (MB (split8 (Arr $pi_1 (&c* $D $E) $D) (Mtext "和") (Arr $pi_2 (&c* $D $E) $E)) "."))
   (P "这两个投影总是满射, 但是只有当" $D "和" $E "有底时它们才是上伴随. "
      "因此, 这里与" (Ref "sec-3.1.4") "有一点小小的不匹配. 给定一个dcpo " $F
      "以及连续函数" (Arr $f $F $D) "和" (Arr $g $F $E) ", 我们把从" $F "到" (&c* $D $E)
      "的中介态射记作" (tupa0 $f $g) ". 它把" (&in $x $F) "映射为" (tupa0 (app $f $x) (app $g $x)) ".")
   ((Proposition #:id "e-3.2.3")
    "投影和中介态射是连续的.")
   (P "如果" (Arr $f $D $D^) "和" (Arr $g $E $E^) "是Scott连续的, 那么中介映射"
      (&: (tupa0 (Comp $f $pi_1) (Comp $g $pi_2)) (&-> (&c* $D $E) (&c* $D^ $E^)))
      "也是如此. 它的常用记号是" (&c* $f $g) ". 由于我们的构造是完全显式的, 这样我们就在"
      $DCPO "上定义了一个二元函子.")
   ((Proposition #:id "e-3.2.4")
    "令" $D "和" $E "是dcpo."
    (Ol (Li "一个元组" (tupa0 $x $y) "在" (&c* $D $E) "中逼近一个元组" (tupa0 $x^ $y^)
            "当且仅当" $x "在" $D "中逼近" $x^ "并且" $y "在" $E "中逼近" $y^ ".")
        (Li "如果" $B "和" $B^ "分别是" $D "和" $E "的基, 那么" (&c* $B $B^) "是"
            (&c* $D $E) "的一个基.")
        (Li (&c* $D $E) "是连续的当且仅当" $D "和" $E "是连续的.")
        (Li (&= (Kc (&c* $D $E)) (&c* (Kc $D) (Kc $E))) ".")))
   (P "笛卡尔积的范畴论方面相当令人满意; 在每种情况下它都是一个范畴论意义上的积. "
      "但是我们还能说得更多.")
   ((Lemma #:id "e-3.2.5")
    "令" $Ccat "是" $DCPO "或" (Bot! $DCPO) "的一个具有有穷积的满子范畴. "
    "那么这些积同构于笛卡尔积.")
   (P "在一个受限的背景下, 这首先是在 [Smy83a] 中被观察到的. 一般的证明可以在 [Jun89] 中找到.")
   (P "一个并不能从一般的范畴论或拓扑考虑中得出的有用性质如下.")
   ((Lemma #:id "e-3.2.6")
    "一个函数" (Arr $f (&c* $D $E) $F) "是连续的当且仅当它对每个变量分别是连续的.")
   ((proof)
    "假设" (Arr $f (&c* $D $E) $F) "是分别连续的. 那么" $f "是单调的, 因为给定"
    (&sqsube (tu0 $x $y) (tu0 $x^ $y^)) ", 我们可以填入" (tu0 $x $y^)
    "并两次使用逐坐标的单调性. 对于连续性也是一样: 如果" (&sube $A (&c* $D $E)) "是定向的, 那么"
    (MB (Calc (list (DJoin (&in (tu0 $x $y) $A) (appl $f $x $y))
                    (DJoin (&in $x (app $pi_1 $A)) (DJoin (&in $y (app $pi_2 $A)) (appl $f $x $y))))
              (list #f (DJoin (&in $x (app $pi_1 $A)) (appl $f $x (DJoin (&in $y (app $pi_2 $A)) $y))))
              (list #f (appl $f (DJoin (&in $x (app $pi_1 $A)) $x) (DJoin (&in $y (app $pi_2 $A)) $y)))
              (list #f (: (app $f (DJoin $A)) "."))))
    "这就证明了有意思的那个方向.")
   (H4* "函数空间" #:id "sec-3.2.2")
   (P "我们已经在" (Ref "sec-2.1.6") "中引入了函数空间. 它由两个dcpo之间的所有连续函数构成, "
      "按逐点排序. 我们知道它也是一个dcpo. 与这个构造相联系的第一个态射是"
      (&cm (&: $apply (&-> (&c* (Fun $D $E) $D) $E)) (&\|-> (tupa0 $f $x) (app $f $x)))
      ". 它是连续的, 因为它对每个参数分别连续: 对第一个参数, 是因为函数的定向上确界是逐点计算的, "
      "对第二个参数, 是因为" (Fun $D $E) "只包含连续函数.")
   (P "第二个标准态射是把一个二元函数重新排列为两个一元函数之组合的运算. 也就是说, 如果" $f
      "把" (&c* $D $E) "映射到" $F ", 那么" (&: (Curry $f) (&-> $D (Fun $E $F)))
      "就是这样的映射, 它把" (&in $d $D) "指派为一个函数, 而这个函数把" (&in $e $E)
      "指派为元素" (appl $f $d $e) ". 由于" (Ref "e-3.2.6") ", " (Curry $f)
      "是一个连续函数. 而出于完全一般的理由, 我们有" $Curry "本身是从" (Fun (&c* $D $E) $F)
      "到" (Fun $D (Fun $E $F)) "的连续运算. 另一个派生的运算是复合, 它是从"
      (&c* (Fun $D $E) (Fun $E $F)) "到" (Fun $D $F) "的连续运算.")
   (P "所有这些都表明, 连续函数空间是" $DCPO "中的指数对象. 把笛卡尔积和函数空间放在一起, "
      "我们就证明了" $DCPO "是笛卡尔闭的.")
   (P "我们通过令" (&= (app (appl (Fun $d* $d*) $f $g) $h) (Comp $g $h $f))
      "把函数空间构造变成一个从" (&c* (Op $DCPO) $DCPO) "到" $DCPO "的函子, 其中"
      (Arr $f $D^ $D) ", " (Arr $g $E $E^) ", 而" $h "是" (Fun $D $E) "的一个元素.")
   ((Figure* #:id "fig-8")
    "两个有底dcpo的合并和."
    fig-8)
   (P "与积的情况一样, 我们可以证明指数对象的选择或多或少是强加给我们的. "
      "这同样首先是由Smyth在上面提到的文献中注意到的.")
   ((Lemma #:id "e-3.2.7")
    "令" $Ccat "是" $DCPO "的一个笛卡尔闭满子范畴. " $Ccat "的两个对象" $D "和" $E
    "的指数对象同构于" (Fun $D $E) ".")
   (P "现在让我们转向函数空间中的近似这一主题. 读者应该做好迎接深深失望的准备: "
      "即便对于代数domain, 函数空间上的近似序也可能是空的! (" (Ref "e-3.3.12")
      "(11) 讨论了一个例子.) 这一事实连同" (Ref "e-3.2.5") "和" (Ref "e-3.2.7")
      "蕴涵着, " $CONT "和" $ALG "都不是笛卡尔闭的. 补救这一情形的唯一办法是转向更受限的domain类. "
      "这将是" (Ref "sec-4") "的主题.")
   (H4* "合并和" #:id "sec-3.2.3")
   (P "在集合范畴中, 余积由无交并给出. 这对于dcpo同样适用, 而且关于它实在没有什么有意思的东西需要证明. "
      "我们把它记作" (&dunion $D $E) ".")
   (P "然而, 无交并破坏了具有最小元这一性质, 而这又是证明每个函数都有不动点 ("
      (Ref "e-2.1.19") ") 所不可缺少的. 因此人们寻找能够保留有底性的无交并替代品, "
      "但是, 当然, 我们不能指望像笛卡尔积或函数空间那样的干净的范畴论刻画. (另见"
      (Ref "e-3.3.12") "(12).) 事实上, [HP90] 中已经证明, 在一个非退化的范畴中, "
      "我们不能同时拥有笛卡尔闭性, 不动点性质和余积.")
   (P "所以现在让我们把注意力限制在有底的dcpo上. 把一族这样的dcpo放在一起的一种方式是把它们的底元素等同起来. "
      "这被称为" (Em "合并和") ", 记作" (&csum $D $E) ". " (Ref "fig-8") "说明了这一运算. " (&csum $D $E)
      "中不同于" (_ $bot (&csum $D $E)) "的元素带有一个标签, 指明它们来自哪里. 我们把它们写成"
      (tu0 (&: $x $i)) ", " (&in $i (en0 $1 $2)) "的形式.")
   ((Proposition #:id "e-3.2.8")
    "有底dcpo的合并和是一个有底的dcpo.")
   (P "各个dcpo可以以显然的方式注入到和之中:"
      (MB (&= (app $inl $x)
              (Choice0 ((&cm (tu0 (&: $x $1)) "") (&!= $x (_ $bot $D)))
                       ((&cm (_ $bot (&csum $D $E)) "") (&= $x (_ $bot $D)))))
          ";")
      "以及"
      (MB (&= (app $inr $x)
              (Choice0 ((&cm (tu0 (&: $x $2)) "") (&!= $x (_ $bot $E)))
                       ((&cm (_ $bot (&csum $D $E)) "") (&= $x (_ $bot $E)))))
          "."))
   (P "和的泛性质只在严格函数的范围内成立:")
   ((Proposition #:id "e-3.2.9")
    "有底dcpo的合并和是" (Bot! $DCPO) ", " (Bot! $CONT) "以及" (Bot! $ALG) "中的余积.")
   (P "一旦我们接受了对保持底元素的函数的限制, 如何把合并和变成一个函子就很清楚了.")
   (H4* "压缩积和严格函数空间" #:id "sec-3.2.4")
   (P "很清楚, 在" (Bot! $DCPO) "中, 指数对象的候选者不是完整的函数空间, 而是从" $D "到" $E
      "的严格连续函数构成的集合" (SFun $D $E) ". 然而, 它与" (Bot! $DCPO)
      "中的积并不协调, 而正如我们已经看到的, 后者必须是笛卡尔积. 如果我们考虑所谓的"
      (Em "压缩积") ", 我们就确实得到了一个匹配. 它的定义与笛卡尔积类似, 但是所有至少包含一个底元素的元组"
      "都被等同起来. 常用的记号是" (&smash $D $E) ".")
   (P "我们把检验压缩积和严格函数空间使得" (Bot! $DCPO) "成为一个幺半闭范畴的工作留给读者.")
   (H4* "提升" #:id "sec-3.2.5")
   (P "在集合论上, " (Em "提升") "是给一个dcpo添加一个新的底元素的简单运算. 应用于" $D
      ", 得到的结构记作" (_ $D $bot) ". 显然, 连续性或者代数性不会因此受到任何损害.")
   (P "与之相关联的是映射" (&: $up (&-> $D (_ $D $bot))) ", 它把每个" (&in $x $D)
      "映射为" (_ $D $bot) "中与之同名的元素.")
   (P "提升在范畴论上的意义源于这样一个事实: 它是从" (Bot! $DCPO) "到" $DCPO
      "的包含函子的左伴随. (其中一个态射" (Arr $f $D $E) "的提升是把" (_ $D $bot)
      "的新底元素映射为" (_ $E $bot) "的新底元素.)")
   (H4* "小结" #:id "sec-3.2.6")
   (P "为了便于查阅, 让我们把到目前为止考察过的构造编成一张表. 一个" (Q $check)
      "表示该范畴在相应的构造下封闭, 一个" (Q "+")
      "则表示此外该构造分别扮演着积, 指数对象或余积这一预期的范畴论角色. "
      "注意, 对于本节所考虑的构造, 是否限制(极小)基的大小并没有区别.")
   (CTable
    #:attr* '((style "margin: auto; border-collapse: collapse; border-top: 1px solid; border-bottom: 1px solid"))
    (Tr (Th) (Hd $DCPO) (Hd (Bot $DCPO)) (Hd (Bot! $DCPO)) (Hd $CONT " " $ALG)
        (Hd (Bot $CONT) " " (Bot $ALG)) (Hd (Bot! $CONT) " " (Bot! $ALG)))
    (SumRow (&c* $D $E) '+ '+ '+ '+ '+ '+)
    (SumRow (Fun $D $E) '+ '+ 'v #f #f #f)
    (SumRow (&dunion $D $E) '+ #f #f '+ #f #f)
    (SumRow (&smash $D $E) #f 'v 'v #f 'v 'v)
    (SumRow (SFun $D $E) #f 'v '+ #f #f #f)
    (SumRow (&csum $D $E) #f 'v '+ #f 'v '+)
    (SumRow (_ $D $bot) 'v 'v 'v 'v 'v 'v))
   (H3. "无穷构造" #:id "sec-3.3")
   (P "上一节中的积和和构造都有无穷的对应物. 一般而言, 只要我们只关心收敛的问题, 它们就运作良好, "
      "但是在近似序方面它们会引起问题. 一个有穷偏序集的无穷幂可能不是代数的, 这一事实就是例证. "
      "无论如何, 这些运算在语义中用处不大. 有意思得多的是在一个极限过程中逐步构建一个domain的想法. "
      "这就是本节的主题.")
   (H4* "极限和余极限" #:id "sec-3.3.1")
   (P "我们的极限构造要以范畴论的方式来理解, 因此关于动机和一般结果, 我们再一次参考 [Poi92]. "
      "下面是一些基本定义. 范畴" $Ccat "中的一个" (Em "图") "由一个从小范畴" $I:cat "到" $Ccat
      "的函子给出. 我们可以有些草率但更具体地把一个图描述为一个序对"
      (tupa0 (_ (@ $D_i) (&in $i $O)) (_ (@ (Arr $f_j (_ $D (app $d $j)) (_ $D (app $c $j)))) (&in $j $M)))
      ", 它由一族对象和一族" (Em "连接态射") "组成. 于是图的形状就编码在指标集" $O
      " (对应于" $I:cat "的对象) 和" $M " (对应于" $I:cat "的态射) 之中, 以及映射"
      (&: (&cm $d $c) (&-> $M $O)) "之中, 它们对应于" $I:cat "上的" $dom:sf "和" $codom:sf
      "映射. 丢失的是关于" $I:cat "中复合的信息. 在我们感兴趣的情形中, 这不是问题. "
      "这样一个图上的一个" (Em "锥") "由一个对象" $D "和一族态射"
      (_ (@ (Arr $f_i $D $D_i)) (&in $i $O)) "给出, 使得对于所有的" (&in $j $M) "我们有"
      (&= (Comp $f_j (_ $f (app $d $j))) (_ $f (app $c $j)))
      ". 一个锥是" (Em "极限的") ", 如果对于每个其他的锥" (tupa0 $E (_ (@ $g_i) (&in $i $O)))
      ", 都恰有一个态射" (Arr $f $E $D) "使得对于所有的" (&in $i $O) ", "
      (&= $g_i (Comp $f_i $f)) ". 如果" (tupa0 $D (_ (@ $f_i) (&in $i $O)))
      "是一个极限锥, 那么" $D "就被称为" (Em "极限") ", 而这些" $f_i "被称为" (Em "极限态射")
      ". 对偶的概念是" (Em "余锥") ", " (Em "余极限") "和" (Em "余极限态射") ".")
   ((Theorem #:id "e-3.3.1")
    $DCPO "具有任意图的极限.")
   ((proof)
    "证明遵循一般的范畴论原理. 我们把图"
    (tupa0 (_ (@ $D_i) (&in $i $O)) (_ (@ (Arr $f_j (_ $D (app $d $j)) (_ $D (app $c $j)))) (&in $j $M)))
    "的极限描述为所有" $D_i "的积中由一些特定元素构成的集合, 即所谓的" (Em "交换元组") "."
    (MB (&= $D (setI (&in (Tuple $x_i $i $O) (prod (&in $i $O) $D_i))
                     (: $forall (&in $j $M) $. (&= (_ $x (app $c $j)) (app $f_j (_ $x (app $d $j))))))))
    (P "极限对象上的序是从积继承来的, 也就是说, 元组是逐坐标排序的. 它也是一个dcpo, "
       "因为所有的" $f_j "都是Scott连续的, 所以交换元组的逐坐标上确界也是交换的. 这也证明了限制在"
       $D "上的投影" (&: $pi_j (&-> (prod (&in $i $O) $D_i) $D_j))
       "是连续的. 它们给了我们把" $D "补全为一个锥所需要的映射.")
    (P "给定任何其他的锥" (tupa0 $E (_ (@ (Arr $g_i $E $D_i)) (&in $i $O)))
       ", 我们通过" (&= (app $h $x) (Tuple (app $g_i $x) $i $O)) "来定义中介态射"
       (Arr $h $E $D) ". 同样, 显然这是良定义的和连续的, 并且它是唯一可能的选择."))
   (P "我们也有对偶的结果:")
   ((Theorem #:id "e-3.3.2")
    $DCPO "具有任意图的余极限.")
   (P "这首先是在 [Mar77] 中, 以及在一个有些不同的背景下在 [Mes77] 中被注意到的. "
      "证明它的最简单的方法是, 仿照 [HS73] 的定理23.14把它归约到完备性. 这出现在 [LS81] 中. "
      "对余极限的更细致的分析出现在 [Fie92] 中. 在那里也处理了保持代数性的问题.")
   ((Theorem #:id "e-3.3.3")
    $DCPO "是笛卡尔闭的, 完备的并且余完备的.")
   ((Theorem #:id "e-3.3.4")
    (Bot! $DCPO) "是幺半闭的, 完备的并且余完备的.")
   (P "那么, 对象具有最小元但态射不必保持它们的" (Bot $DCPO)
      "又如何呢? 事实是, 对于这个范畴, 完备性和余完备性都不成立. 另一方面, "
      "在大多数情况下, 它是指称语义的正确背景. 由于这种不匹配, 我们常常必须求助于元素层面上的详细证明, "
      "而不能简单地应用一般的范畴论原理. 尽管如此, 让我们写下" (Bot $DCPO) "的一个好的性质:")
   ((Theorem #:id "e-3.3.5")
    (Bot $DCPO) "是笛卡尔闭的.")
   (H4* "极限-余极限重合" #:id "sec-3.3.2")
   (P "如果我们过渡到domain, 也就是过渡到" $CONT "或" $ALG
      ", 上一小节的定理就完全失效了. 为了对极限和余极限得到更好的结果, "
      "我们必须同时限制图的形状和所用的连接态射.")
   (P "为了说明动机, 让我们看一条由domain构成的链" (&cm $D_1 $D_2 $..h) ", 其中每个" $D_n "都是"
      (_ $D (&+ $n $1)) "在" (Ref "sec-3.1.4") "的意义下的子domain. 再次采用那一节的生动语言, 我们可以把"
      (_ $D (&+ $n $1)) "的点想成是从" $D_n "的点中生长出来的, 后者是花蕾, 包含着在后来的阶段中才会看到的叶子和花朵. "
      (Ref "fig-9") "展示了一个例子, 希望它能给人以启发. 直觉告诉我们, 在这样的情形中, 通过给" $D_n
      "的并添加极限点就可以找到一个结构良好的极限, 并且如果这些" $D_n "是代数的, 那么极限也是代数的.")
   ((Figure* #:id "fig-9")
    "由有穷domain构成的一个扩张序列."
    fig-9)
   ((Definition #:id "e-3.3.6")
    "范畴" $DCPO "中的一个图" ExpSeq "被称为一个" (B "扩张序列") ", 如果满足下列条件:"
    (Ol (Li "每个" (Arr $e_mn $D_n $D_m) "都是一个嵌入. (相应的投影" (_^ $e (: $m $n) (Mo "*"))
            "我们记作" (_ $p (: $n $m)) ".)")
        (Li (: $forall (&in $n $NN) $. (&= (_ $e (: $n $n)) (_ $id $D_n))) ".")
        (Li (: $forall (&<= $n $m (&in $k $NN)) $.
               (&= (_ $e (: $k $n)) (Comp (_ $e (: $k $m)) $e_mn))) ".")))
   (P "注意, 由于下伴随决定上伴随, 反之亦然, 只要" (&<= $n $m (&in $k $NN)) ", 我们就有"
      (&= (_ $p (: $n $k)) (Comp (_ $p (: $n $m)) (_ $p (: $m $k)))) ".")
   (P "事实证明, 与一般的情形相反, 一个扩张序列的余极限可以通过相应的投影轻松地计算出来.")
   ((Theorem #:id "e-3.3.7")
    "令" ExpSeq "是" $DCPO "中的一个扩张序列. 定义一个对象" $D "为"
    (MB (&cm (&= $D (setI (&in (Tup-n $x) (prod (&in $n $NN) $D_n))
                          (: $forall (&<= $n (&in $m $NN)) $. (&= $x_n (app (_ $p (: $n $m)) $x_m)))))
             ""))
    "定义投影" (&: $p_m (&-> $D $D_m)) "为" (&\|-> (Tup-n $x) $x_m) ", "
    "并定义嵌入" (&: $e_m (&-> $D_m $D)) "为"
    (&\|-> $x (Tuple (DJoin (k>= $n $m) (app (Comp (_ $p (: $n $k)) (_ $e (: $k $m))) $x)) $n $NN))
    ". {原注: 在" $e_m "的定义中, 定向上确界"
    (DJoin (k>= $n $m) (app (Comp (_ $p (: $n $k)) (_ $e (: $k $m))) $x))
    "可以替换为" (app (Comp (_ $p (: $n $k)) (_ $e (: $k $m))) $x) ", 其中" $k "是"
    (en0 $n $m) "在" $NN "中的" (Em "任意") "上界. 然而, 这实际上会使得证明写起来更加麻烦.}"
    (P "那么:")
    (Ol (Li "映射" (tu0 $e_m $p_m) ", " (&in $m $NN) ", 构成嵌入投影对, 并且"
            (&= (DJoin (&in $m $NN) (Comp $e_m $p_m)) (_ $id $D)) "成立.")
        (Li (tupa0 $D (_ (@ $p_n) (&in $n $NN))) "是图"
            (tupa0 (_ (@ $D_n) (&in $n $NN)) (_ (@ (_ $p (: $n $m))) $n<=m-in-N))
            "的一个极限. 如果" (tupa0 $C (_ (@ $g_n) (&in $n $NN)))
            "是另一个锥, 那么从" $C "到" $D "的中介映射由" (&= (app $g $x) (Tuple (app $g_n $x) $n $NN))
            "或者" (&= $g (DJoin (&in $n $NN) (Comp $e_n $g_n))) "给出.")
        (Li (tupa0 $D (_ (@ $e_n) (&in $n $NN))) "是图"
            (tupa0 (_ (@ $D_n) (&in $n $NN)) (_ (@ (_ $e (: $m $n))) $n<=m-in-N))
            "的一个余极限. 如果" (tupa0 $E (_ (@ $f_n) (&in $n $NN)))
            "是另一个余锥, 那么从" $D "到" $E "的中介映射由"
            (&= (app $f (Tup-n $x)) (DJoin (&in $n $NN) (app $f_n $x_n)))
            "或者" (&= $f (DJoin (&in $n $NN) (Comp $f_n $p_n))) "给出.")))
   ((proof)
    "我们已经在" (Ref "e-3.3.1") "中证明了, 图" (tupa0 (@ $D_n) (@ (_ $p (: $n $m))))
    "的一个极限由" (tupa0 $D (@ $p_n)) "给出, 并且中介态射具有(第一个)所假定的形式."
    (P "对于其余部分, 让我们首先证明函数" $e_m "是良定义的, 即" (&= $y (app $e_m $x))
       "是一个交换元组. 假设" (&<= $n $n^) ". 那么我们有"
       (MB (Calc (list (app (_ $p (: $n $n^)) (_ $y $n^))
                       (app (_ $p (: $n $n^)) (DJoin (k>= $n^ $m) (app (Comp (_ $p (: $n^ $k)) (_ $e (: $k $m))) $x))))
                 (list #f (DJoin (k>= $n^ $m) (app (Comp (_ $p (: $n $n^)) (_ $p (: $n^ $k)) (_ $e (: $k $m))) $x)))
                 (list #f (DJoin (k>= $n^ $m) (app (Comp (_ $p (: $n $k)) (_ $e (: $k $m))) $x)))
                 (list #f (: $y_n "."))))
       "由于一般结合律, 并且由于定义中只涉及Scott连续映射, 指派" (&\|-> $x (app $e_m $x))
       "是Scott连续的.")
    (P "接下来, 让我们检验" $e_m "和" $p_m "构成一个e-p对."
       (MB (Calc* (list (app (Comp $e_m $p_m) (Tup-n $x)) $= (app $e_m $x_m))
                  (list #f $= (Tuple (DJoin (k>= $n $m) (app (Comp (_ $p (: $n $k)) (_ $e (: $k $m))) $x_m)) $n $NN))
                  (list #f $= (Tuple (DJoin (k>= $n $m) (app (Comp (_ $p (: $n $k)) (_ $e (: $k $m)) (_ $p (: $m $k))) $x_k)) $n $NN))
                  (list #f $sqsube (Tuple (DJoin (k>= $n $m) (app (_ $p (: $n $k)) $x_k)) $n $NN))
                  (list #f $= (Tup-n $x))))
       "以及"
       (&= (app (Comp $p_m $e_m) $x)
           (app $p_m (Tuple (DJoin (k>= $n $m) (app (Comp (_ $p (: $n $k)) (_ $e (: $k $m))) $x)) $n $NN))
           (DJoin (&>= $k $m) (app (Comp (_ $p (: $m $k)) (_ $e (: $k $m))) $x))
           $x)
       ".")
    (P "更仔细的分析表明, " (Comp $e_m $p_m) "会使元组" (Tup-n $x) "中所有满足" (&<= $n $m)
       "的那些元素保持不变:"
       (MB (Calc (list (app $p_n (app (Comp $e_m $p_m) (Tup-n $x)))
                       (&= $..h (DJoin (k>= $n $m) (app (Comp (_ $p (: $n $k)) (_ $e (: $k $m)) (_ $p (: $m $k))) $x_k))))
                 (list #f (DJoin (k>= $n $m) (app (Comp (_ $p (: $n $m)) (_ $p (: $m $k)) (_ $e (: $k $m)) (_ $p (: $m $k))) $x_k)))
                 (list #f (&= (DJoin (k>= $n $m) (app (Comp (_ $p (: $n $m)) (_ $p (: $m $k))) $x_k))
                              (DJoin (k>= $n $m) $x_n)
                              $x_n))))
       "这证明了诸" (Comp $e_m $p_m) ", " (&in $m $NN) ", 加起来是恒等映射, 正如 (1) 中所述. "
       "利用这一点, 我们很容易得到把" $D "看作极限时到" $D "的中介映射的第二个表示: "
       (&= $g (Comp $id $g) (DJoin (&in $m $NN) (Comp $e_m $p_m $g)) (DJoin (&in $m $NN) (Comp $e_m $g_m))) ".")
    (P "剩下要证明" $D "作为余极限的泛性质. 为此, 令" (tupa0 $E (_ (@ $f_n) (&in $n $NN)))
       "是扩张序列上的一个余锥. 我们必须检验" (&= $f (DJoin (&in $n $NN) (Comp $f_n $p_n)))
       "在上确界是对一个定向集取的这一意义上是良定义的. 所以令" (&<= $n $m) ". 我们得到"
       (&sqsube (&= (Comp $f_n $p_n) (Comp $f_m (_ $e (: $m $n)) (_ $p (: $n $m)) $p_m)) (Comp $f_m $p_m))
       ". "
       "它与余极限映射交换, 因为"
       (MB (Calc (list (Comp $f $e_m) (DJoin (&>= $n $m) (Comp $f_n $p_n $e_m)))
                 (list #f (DJoin (&>= $n $m) (Comp $f_n $p_n $e_n (_ $e (: $n $m)))))
                 (list #f (&= (DJoin (&>= $n $m) (Comp $f_n (_ $e (: $n $m))))
                              (DJoin (&>= $n $m) $f_m)
                              $f_m)))))
    (P "我们还必须证明" $f "没有其他的选择. 同样, (1) 中的等式派上了用场: 令" $f^
       "是任意一个中介态射. 它必须满足" (&= (Comp $f^ $e_m) $f_m) ", 所以"
       (&= (Comp $f^ $e_m $p_m) (Comp $f_m $p_m)) ". 在两边取上确界就得到"
       (&= $f^ (DJoin (&in $m $NN) (Comp $f_m $p_m))) ", 这正是" $f "的定义."))
   (P "这一事实, 即扩张序列的余极限典范同构于相应的对偶图的极限, 被称为" (Em "极限-余极限重合")
      ". 它是domain论的基本工具之一, 在递归domain方程的求解中扮演着最为突出的角色, 见" (Ref "sec-5")
      ". 由于这一重合, 我们今后也会说一个扩张序列的" (Em "双极限") ", 并把它记作"
      (: $bilim (tupa0 (@ $D_n) (@ $e_mn))) ".")
   (P "我们可以以两种方式推广" (Ref "e-3.3.7") "; 我们可以把" $NN "替换为一个任意的定向集 "
      "(在这种情况下我们会说一个" (Em "扩张系统") "), 并且我们可以使用一般的Scott连续伴随来代替e-p对. "
      "第一个推广是无害的, 不需要在证明中做任何重大的调整. 从现在起我们会自由地使用它. "
      "另一方面, 第二个推广相当有意思. 通过从嵌入过渡到不再是单射的下伴随, "
      "我们允许domain在我们沿着指标集前进时不仅增长, 而且收缩. 因此, 在某个阶段看起来不同的点, "
      "可能在后来的阶段被认出是相同的. 感兴趣的读者会在练习中找到这方面数学理论的一个纲要. "
      "就正文而言, 我们必须提醒自己, 这一推广至今还没有在语义中找到任何应用.")
   (P "前面那个定理的第 (1) 部分给出了双极限的一个刻画:")
   ((Lemma #:id "e-3.3.8")
    "令" (tupa0 $E (_ (@ $f_n) (&in $n $NN))) "是扩张序列" ExpSeq
    "的一个余锥. 它是余极限的, 当且仅当, 第一, 存在Scott连续函数" (&: $g_n (&-> $E $D_n))
    ", 使得每个" (tu0 $f_n $g_n) "都是一个e-p对, 并且, 第二, "
    (&= (DJoin (&in $n $NN) (Comp $f_n $g_n)) (_ $id $E)) "成立.")
   ((proof)
    "必要性是" (Ref "e-3.3.7") "的第 (1) 部分. 对于充分性, 我们证明在那里构造的双极限" $D
    "同构于" $E ". 我们已经有了映射" (Arr $f $D $E) "和" (Arr $g $E $D) ", 因为" $D
    "是双极限. 它们分别与极限态射和余极限态射交换. 所以让我们检验它们复合起来是恒等映射:"
    (MB (Calc (list (app (Comp $f $g) $x) (app $f (Tuple (app $g_n $x) $n $NN)))
              (list #f (DJoin (&in $n $NN) (app (Comp $f_n $g_n) $x)))
              (list #f $x)))
    "以及"
    (MB (Calc (list (Comp $g $f) (Comp (@ (DJoin (&in $n $NN) (Comp $e_n $g_n)))
                                       (@ (DJoin (&in $m $NN) (Comp $f_m $p_m)))))
              (list #f (DJoin (&in $n $NN) (Comp $e_n $g_n $f_n $p_n)))
              (list #f (: (&= (DJoin (&in $n $NN) (Comp $e_n $p_n)) (_ $id $D)) ".")))))
   (P "我们注意到, 在证明中我们只在第一个计算中用到了条件"
      (&= (DJoin (&in $n $NN) (Comp $f_n $g_n)) (_ $id $E)) ". 没有它, 我们仍然得到" $f "和" $g
      "构成一个e-p对. 因此我们有:")
   ((Proposition #:id "e-3.3.9")
    "令" (tupa0 $E (_ (@ $f_n) (&in $n $NN))) "是扩张序列" ExpSeq "上的一个余锥, 其中这些" $f_n
    "都是嵌入. 那么这个序列的双极限是" $E "的一个子domain.")
   (P "换言之:")
   ((Corollary #:id "e-3.3.10")
    "一个扩张序列的双极限也是以嵌入 (投影) 为态射的dcpo受限范畴中的余极限 (极限).")
   (H4* "domain的双极限" #:id "sec-3.3.3")
   ((Theorem #:id "e-3.3.11")
    "令" ExpSeq "是一个扩张序列, 并令" (tupa0 $D (_ (@ $e_n) (&in $n $NN))) "是它的双极限."
    (Ol (Li "如果所有的" $D_n "都是(" $omega ")连续的, 那么" $D "也是. 如果对于每个" $D_n
            "都给定了基" (^ $B $n) ", " (&in $n $NN) ", 那么" $D "的一个基由"
            (Union (&in $n $NN) (app $e_n (^ $B $n))) "给出.")
        (Li "如果所有的" $D_n "都是(" $omega ")代数的, 那么" $D "也是, 并且"
            (&= (Kc $D) (Union (&in $n $NN) (app $e_n (Kc $D_n)))) ".")))
   ((proof)
    "给定一个元素" (&in $x $D) ", 我们首先证明"
    (Union (&in $n $NN) (app $e_n (_^ $B (app $p_n $x) $n))) "是定向的. 为此, 只需证明对于所有的"
    (&<= $n (&in $m $NN)) "以及每个" (&in $y (_^ $B (app $p_n $x) $n)) ", 都存在"
    (&in $y^ (_^ $B (app $p_m $x) $m)) "使得" (&sqsube (app $e_n $y) (app $e_m $y^))
    ". 好, 因为" $y "逼近" (app $p_n $x) ", 并且因为嵌入保持近似序, 我们有"
    (&sqsube (&ll (app $e_mn $y) (&= (app $e_mn (app $p_n $x)) (app $e_mn (app (Comp (_ $p (: $n $m)) $p_m) $x))))
             (app $p_m $x))
    ". 由于" (&= (app $p_m $x) (DJoin (_^ $B (app $p_m $x) $m))) ", 某个"
    (&ll $y^ (app $p_m $x)) "位于" (app $e_mn $y) "之上. 这蕴涵"
    (&sqsube (&= (app $e_n $y) (app $e_m (app $e_mn $y))) (app $e_m $y^)) "."
    (P "集合" (Union (&in $n $NN) (app $e_n (_^ $B (app $p_n $x) $n))) "给回了" $x ", 因为"
       (MB (&= $x (DJoin (&in $n $NN) (app (Comp $e_n $p_n) $x))
               (DJoin (&in $n $NN) (app $e_n (DJoin (_^ $B (app $p_n $x) $n))))
               (DJoin (&in $n $NN) (DJoin (app $e_n (_^ $B (app $p_n $x) $n))))
               (DJoin (Union (app $e_n (_^ $B (app $p_n $x) $n)))))
           ".")
       "由于诸" $e_n "是下伴随, 它完全由" $x "的逼近元构成."))
   ((Exercise #:id "e-3.3.12")
    (Ol (Li "令" $D "是一个连续domain, 并令" (Arr $f $D $D) "是一个幂等的Scott连续函数. 证明在"
            $f "的像中" (&ll (app $f $x) (app $f $y)) "成立当且仅当在" $D "中存在"
            (&ll $z (app $f $y)) "使得" (&sqsube (app $f $x) (app $f $z) (app $f $y)) ". 在" $D
            "是代数的情况下, 得出结论: " (Im $f) "的一个元素" $x "是紧的当且仅当存在"
            (&in $c (_ (Kc $D) (app $f $x))) "使得" (&= (app $f $c) (app $f $x)) ".")
        (Li "令" $p "是一个具有有穷像的核算子. 证明" (Im $p) "包含于" (Kc $D) ", 并且" $p
            "本身在" (Fun $D $D) "中是紧的.")
        (Li "[Hut92] 一条链" $C "被称为" (B "序稠密的") ", 如果它有不止一个元素, 并且对于每一对"
            (&sqsub $x $y) "都存在" (&in $z $C) "使得" (&sqsub $x $z $y) "."
            (Ol #:attr* '((type "a"))
                (Li "令" $C "是带有最小元的代数domain " $D "中由紧元构成的一条序稠密的链. 考虑函数"
                    (&= (app $g $x) (Join (setI (&in $c $C) (&sqsub $c $x))))
                    ". 证明它是连续的并且位于恒等映射之下. 给出一个例子来说明" $g
                    "不必是幂等的. 证明" (&= $h (Comp $g $g)) "是幂等的, 因而是一个核算子. 最后, 证明"
                    $h "的像不是代数的 (根据" (Ref "e-3.1.4") ", 它必定是连续的).")
                (Li "反过来, 令" $f "是代数dcpo " $D "上的一个连续且幂等的函数, 使得它的像不是代数的. 证明"
                    (Kc $D) "包含一条序稠密的链.")
                (Li "一个代数domain被称为" (B "投影稳定的") ", 如果" $D
                    "上的每个投影都具有代数的像. 得出结论: 一个带有底的代数domain是投影稳定的当且仅当"
                    (Kc $D) "不包含序稠密的链.")))
        (Li "令" (EP $e $D $E $p) "是" $sqcap "-半格之间的一个嵌入投影对. 证明" (Im $e) "是" $E
            "中的一个下集当且仅当对于" $E "中所有的" (&sqsube $x $y) ", 我们有"
            (&= (app $e (app $p $x)) (&mt (app $e (app $p $y)) $x)) ".")
        (Li "对于任意的偏序集, 表述并证明" (Ref "e-3.1.13") "的一个推广.")
        (Li "为无穷积表述" (Ref "e-3.2.4") "的一个类似物. 按如下方式进行: 首先限制到有底的dcpo. "
            "接下来找一个(无底的)有穷偏序集的例子, 它具有一个非代数的无穷幂. "
            "这应该给了你足够的直觉来尝试一般的情形.")
        (Li "一个dcpo可以关于Scott拓扑被看作一个拓扑空间. 给定两个dcpo, 我们可以在" $DCPO
            "中构造它们的积. 证明积上的Scott拓扑不必是积拓扑, 但是如果其中一个因子是连续domain, "
            "那么这两个拓扑就是重合的.")
        (Li "构造一个例子, 说明" (Ref "e-3.2.6") "对于无穷积不成立.")
        (Li "在一个任意的笛卡尔闭范畴中把" $Curry "和复合导出为映射.")
        (Li "令" $Ccat "是" $DCPO "的一个笛卡尔闭满子范畴. 令" (Cat "R-C") "是" $DCPO
            "的满子范畴, 其对象是" $Ccat "的对象的收缩核. 证明" (Cat "R-C") "是笛卡尔闭的.")
        (Li "令" (^ $ZZ (Mo "&minus;")) "是带有通常序的负整数. 证明" (Fun (^ $ZZ (Mo "&minus;")) (^ $ZZ (Mo "&minus;")))
            "上的近似序是空的. 找一个有底的代数dcpo, 在其中发生类似的效应.")
        (Li "证明" (Bot $DCPO) "没有余积.")
        (Li "证明" $CONT "并非对于所有的态射对都具有等化子. (提示: 首先说服自己, " $CONT
            "中的极限如果存在, 那么具有与在" $DCPO "中计算时相同的底层dcpo.)")
        (Li "用笛卡尔积, 无交并, 压缩积以及和的无穷对应物来补充" (Ref "sec-3.2.6")
            "中的表. 注意, 对于这些构造, 基的基数确实起作用, 所以你必须为" (: $omega "-" $CONT)
            "等添加列.")
        (Li "证明到一个扩张序列的双极限之中的嵌入可以更具体地由"
            (&= (app $e_m $x) (Tup-n $x)) "给出, 其中"
            (MB (&= $x_n (Choice0 ((&cm (app (_ $p (: $n $m)) $x) "") (&< $n $m))
                                  ((&cm (app (_ $e (: $n $m)) $x) "") (&>= $n $m))))
                ".")
            "为扩张系统找一个类似的描述.")
        (Li "对定向指标集和Scott连续伴随重做" (Ref "sec-3.3.2") ". 下面是有意思的几点:"
            (Ol #:attr* '((type "a"))
                (Li "极限-余极限重合, 即" (Ref "e-3.3.7") ", 逐字成立.")
                (Li (Ref "e-3.3.8") "中给出的双极限的刻画是不够的. 它陈述的是" $E
                    "不得包含多余的元素. 现在我们还需要说" $E "不能把太多的元素等同起来.")
                (Li "给定一个带有伴随的扩张系统" (tupa0 (@ $D_i) (@ (_ $l (: $j $i))))
                    ", 我们可以通过令"
                    (&= (_ $D^ $i) (Im (DJoin (&>= $k $i) (Comp (_ $u (: $i $k)) (_ $l (: $k $i))))))
                    "过渡到商domain " (_ $D^ $i) ". 证明原来的伴随在限制和余限制到这些"
                    (_ $D^ $i) "上之后成为e-p对, 并且它们定义了同一个双极限.")))
        (Li "令" (: $R $D) "是dcpo " $D "上的Scott连续幂等元构成的空间. 应用上一个练习来证明, 在"
            (: $R $D) "中" (&= (DJoin (&in $i $I) $r_i) $r) "蕴涵"
            (&cong (app $bilim (Im $r_i)) (Im $r))
            " (其中连接伴随是通过把收缩限制到各自的像上而给出的).")
        (Li "证明连续domain的双极限上的Scott拓扑是各个domain之积上的积拓扑的限制.")))
   ))
