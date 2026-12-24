#lang racket
(provide sgdt_p4)
(require SMathML "sgdt_defs.rkt")
;page-local notation for §6-7
(define $Ec $E:script)
(define (Sl I) (: $Ec (Mo "/" #:attr* '((lspace "0") (rspace "0"))) I))
(define (Arr l) (Mover $--> l))
(define $prod:op (Mo "&prod;" #:attr* '((largeop "false"))))
(define $sum:op (Mo "&sum;" #:attr* '((largeop "false"))))
(define $coprod:op (Mo "&coprod;" #:attr* '((largeop "false"))))
(define (Prod i . x*) (apply : (_ $prod:op i) x*))
(define (Coprod i . x*) (apply : (_ $coprod:op i) x*))
(define (Sum i . x*) (apply : (_ $sum:op i) x*))
(define $iI (&: $i $I))
(define (Pull u) (^ u (Mo "*")))
(define $next* (Pull $next))
(define $cod (Rm "cod"))
(define $Sub (Rm "Sub"))
(define $prev (Rm "prev"))
(define $Prop (Rm "Prop"))
(define $Hom (Rm "Hom"))
(define (Hom C X Y) (appl (_ $Hom C) X Y))
(define $Fix:rm (Rm "Fix"))
(define $Ear:sub (lambda (I) (Msub (prefix-op "&#x25C0;") I)))
(define (EarlierOn I X) (: ($Ear:sub I) X))
(define $EarlierI:id (lambda (I) (_ $Earlier:id I)))
(define $Earr (^ $Ec $->))
;▸C: the enriched category with later hom-objects
(define $lt:pre (Mo "&#x25B8;" #:attr* '((lspace "0") (rspace "0"))))
(define (LC C) (: $lt:pre C))
(define (Tilde G) (Mover G (Mo "~" #:attr* '((stretchy "true")))))
(define (WTilde x) (Mover x (Mo "&#x02DC;" #:attr* '((stretchy "true")))))
(define $muF (: $mu $F))
(define (proof-of what . x*)
  (keyword-apply
   Div '(#:attr*) '(((class "proof")))
   (B what "的证明.") " " `(,@x* ,Q.E.D.)))
;a diagram followed by an equation label
(define (Labeled n cd)
  (Div
   #:attr* '((style "display: flex; align-items: center; justify-content: center; gap: 1em"))
   cd (Span (format "(~a)" n))))
(define (Prod-iI . x*) (apply Prod $iI x*))
(define (&vdash a b) (: a $vdash b))
(define sgdt_p4
  (list
   (H2. "守卫递归项的一般模型" #:id "sec-6")
   (P "介绍了具体的模型" $Sc "之后, 我们现在转向守卫递归的一般模型. "
      "我们给出守卫递归的模型是什么的一个公理化定义, 并在" (Ref "sec-8")
      "中表明" $Sc "只是一大类模型中的一个.")
   (P "我们首先定义守卫递归项的模型这一概念, 并证明这类模型在取切片下封闭. "
      "这个结果不仅本身就有意义, 而且也是证明" (Ref "sec-8")
      "的一般模型能模拟守卫递归依赖类型所需要的.")
   ((Definition #:id "e-6.1")
    "一个" (Em "守卫递归项的模型") "是一个带有有限积的范畴" $Ec
    ", 连同一个自函子" (&: $Later:id (&-> $Ec $Ec)) "和一个自然变换"
    (&: $next (&-> $id $Later:id)) ", 使得"
    (Ul (Li "对于每个态射" (&: $f (&-> (Later $X) $X)) ", 都存在唯一的态射"
            (&: $h (&-> $1 $X)) "使得" (&= (&compose $f $next $h) $h) ";")
        (Li $Later:id "保持有限极限.")))
   ((Lemma #:id "e-6.2")
    "如果" $Ec "模拟了守卫递归项, 那么" $Later:id "是强的.")
   ((proof)
    "利用" $next "可以把" $Later:id "的一个强度定义为复合"
    (MB (&: (&compose $cong (&c* $next $id))
            (&-> (&c* $X (Later $Y)) (&c* (Later $X) (Later $Y))
                 (Later (@ (&c* $X $Y)))))
        "."))
   (P "压缩态射的概念以及" (Ref "e-2.3") "和" (Ref "e-2.4")
      "可以直接推广到目前的设定.")
   ((Theorem #:id "e-6.3")
    "如果" $Ec "是一个局部笛卡尔闭的守卫递归项的模型, 那么" $Ec "的每个切片也是.")
   (P "为了证明" (Ref "e-6.3") ", 我们必须首先说明如何把" $Later:id
      "推广到切片. 我们的做法是把" (Ref "e-4.3") "的拉回图取作" (LaterOn $I $X)
      "的定义. 换言之, 我们把" (LaterI $I) "定义为复合"
      (MBN "6.1" (: (Sl $I) (Arr $Later:id) (Sl (Later $I)) (Arr $next*) (Sl $I)))
      "其中第一个函子把" (&: $p_X (&-> $X $I)) "映到"
      (&: (app $Later:id $p_X) (&-> (Later $X) (Later $I)))
      ", 第二个函子由沿着" $next "的拉回给出. 回忆一下, " $next* "有一个左伴随"
      (_ $coprod:op $next) ", 它把" (&: $p_Y (&-> $Y $I)) "映到"
      (&compose $next $p_Y) ", 因而" $next* "保持极限. 容易看出 (6.1) 的第一个函子也保持有限极限, 因为"
      $Later:id "保持有限极限, 于是我们有:")
   ((Lemma #:id "e-6.4")
    "函子" (&: (LaterI $I) (&-> (Sl $I) (Sl $I))) "保持有限极限.")
   (P "我们在" $I "上的切片中定义" (&: (_ $next $I) (&-> $p_Y (_ $p (LaterOn $I $Y))))
      ", 如下图所示")
   (CD 360 230
       `((Y . ,(N 50 25 $Y #:w 20))
         (LIY . ,(N 150 130 (LaterOn $I $Y) #:w 40))
         (LY . ,(N 300 130 (Later $Y) #:w 40))
         (I . ,(N 150 205 $I #:w 20))
         (LI . ,(N 300 205 (Later $I) #:w 40)))
       (E 'Y 'LY $next #:side -1 #:d 12 #:dashed? #t)
       (E 'Y 'LIY)
       (E 'Y 'I $p_Y #:side 1 #:d 12)
       (E 'LIY 'LY)
       (E 'LIY 'I (_ $p (LaterOn $I $Y)) #:side -1 #:d 24 #:pos 0.62 #:lw 60)
       (E 'LY 'LI (: $Later $p_Y) #:side -1 #:d 22)
       (E 'I 'LI $next)
       (Pullback 205 152))
   (P "容易证明" (_ $next $I) "是一个自然变换.")
   (P "下面的命题陈述了" $Later:id
      "定义了一个纤维化的函子, 因而可以在" $Ec "的依赖类型论中充当一个类型构造子.")
   ((Proposition #:id "e-6.5")
    "对于" $Ec "中的每个" (&: $u (&-> $J $I)) ", 下面的图在同构意义下交换"
    (CD 260 140
        `((a . ,(N 60 25 (Sl $I) #:w 36))
          (b . ,(N 200 25 (Sl $I) #:w 36))
          (c . ,(N 60 115 (Sl $J) #:w 36))
          (d . ,(N 200 115 (Sl $J) #:w 36)))
        (E 'a 'b (LaterI $I) #:d 12) (E 'c 'd (LaterI $J) #:d 12)
        (E 'a 'c (Pull $u) #:side 1 #:d 14) (E 'b 'd (Pull $u) #:side -1 #:d 14))
    "因此, 函子族" (_ (@ (LaterI $I)) (&in $I $Ec)) "定义了上域纤维化上的一个纤维化自函子.")
   ((proof)
    "我们可以把这个图写成如下的复合."
    (CD 400 140
        `((a . ,(N 50 25 (Sl $I) #:w 36))
          (b . ,(N 190 25 (Sl (Later $I)) #:w 50))
          (c . ,(N 340 25 (Sl $I) #:w 36))
          (d . ,(N 50 115 (Sl $J) #:w 36))
          (e . ,(N 190 115 (Sl (Later $J)) #:w 50))
          (f . ,(N 340 115 (Sl $J) #:w 36)))
        (E 'a 'b $Later:id #:d 12) (E 'b 'c $next* #:d 12)
        (E 'd 'e $Later:id #:d 12) (E 'e 'f $next* #:d 12)
        (E 'a 'd (Pull $u) #:side 1 #:d 14)
        (E 'b 'e (Pull (@ (Later $u))) #:side -1 #:d 30)
        (E 'c 'f (Pull $u) #:side -1 #:d 14))
    "左边的方块交换是因为" $Later:id "保持拉回, 右边的方块则由" $next "的自然性方块得到.")
   ((Proposition #:id "e-6.6")
    $next "态射族定义了一个从上域纤维化上的纤维化恒等函子到" $Later:id
    "的纤维化自然变换:"
    (CD 300 170
        `((a . ,(N 50 50 $Earr #:w 30))
          (b . ,(N 250 50 $Earr #:w 30))
          (c . ,(N 150 150 $Ec #:w 20)))
        (E 'a 'b $id #:shift -14 #:d 12)
        (E 'a 'b $Later:id #:shift 14 #:side 1 #:d 12)
        (Draw (:math 150 50 #:w 80 (: (Mo "&dArr;") $next)))
        (E 'a 'c $cod #:side 1 #:d 14)
        (E 'b 'c $cod #:side -1 #:d 14)))
   ((proof)
    "纤维化函子之间的纤维化自然变换就是分量都是垂直态射的自然变换. "
    $next "的分量显然是垂直的, 但我们必须证明" $next "定义了全范畴" $Earr
    "上的两个函子之间的一个自然变换. 于是考虑" $Earr "中从" (&-> $Y $I) "到"
    (&-> $X $J) "的一个态射, 并把它写成复合"
    (CD 320 140
        `((Y . ,(N 40 25 $Y #:w 20))
          (fX . ,(N 160 25 (: (Pull $f) $X) #:w 36))
          (X . ,(N 280 25 $X #:w 20))
          (I . ,(N 160 115 $I #:w 20))
          (J . ,(N 280 115 $J #:w 20)))
        (E 'Y 'fX $g #:d 12) (E 'fX 'X (Bar $f) #:d 12)
        (E 'Y 'I #:head? #t) (E 'fX 'I) (E 'X 'J) (E 'I 'J $f #:d 12)
        (Pullback 190 52))
    "即一个垂直态射" $g "与一个笛卡尔态射" (Bar $f) "的复合. 我们必须验证" $next
    "关于" (Bar $f) "和" $g "的自然性图. 关于" $g "的自然性不过是" $next
    "作为函子" (&-> (Sl $I) (Sl $I)) "的自然性, 而关于" (Bar $f)
    "的自然性可以通过追图来验证, 我们将其略去.")
   (P "剩下要证明的是切片中不动点的存在性 (和唯一性). "
      "我们的做法是把它们归约为整体的不动点. 在下一个引理中, 我们使用内部语言的记号, 用"
      (Prod-iI $X_i) "表示函子"
      (MB (: (Sl $I) (Arr (_ $prod:op (&: $! (&-> $I $1)))) (Sl $1) (Arr $cong) $Ec))
      "作用在对象" (&: $p_X (&-> $X $I)) "上的结果, 其中" (_ $prod:op (&: $! (&-> $I $1)))
      "是" (Pull $!) "的右伴随, 并且对把同一个函子作用在态射上的结果使用类似的记号.")
   ((Lemma #:id "e-6.7")
    "设" (&: $f (&-> $p_X $p_Y)) "是切片" (Sl $I) "中的一个压缩态射. 那么"
    (&: (Prod-iI $f_i) (&-> (Prod-iI $X_i) (Prod-iI $Y_i))) "是" $Ec
    "中的一个压缩态射. 因此, " (Sl $I) "中任意压缩的自同态都有唯一的不动点.")
   ((proof)
    "由假设得到一个" $g "使得" (&= $f (&compose $g $next)) ", 由此我们可以推出"
    (Prod-iI $f_i) "的一个分解"
    (MB (: (Prod-iI $X_i) (Arr (Prod-iI $next)) (Prod-iI (Later $X_i))
           (Arr (Prod-iI $g_i)) (Prod-iI $Y_i)))
    "为了证明" (Prod-iI $f_i) "是压缩的, 只需证明三角形"
    (Labeled
     "6.2"
     (CD 340 150
         `((a . ,(N 50 25 (Prod-iI $X_i) #:w 50))
           (b . ,(N 280 25 (Prod-iI (Later $X_i)) #:w 60))
           (c . ,(N 165 125 (Later (Prod-iI $X_i)) #:w 60)))
         (E 'a 'b (Prod-iI $next) #:d 14)
         (E 'a 'c $next #:side 1 #:d 12)
         (E 'c 'b)))
    "交换. 用" $pi_i "表示项"
    (&vdash $iI (&: (Lam (list $x (Prod-iI $X_i)) $x_i) $X_i))
    ", 那么 (6.2) 的伴随对应可以在"
    $Ec "的内部语言中表达为"
    (MB (&vdash (: $iI $cm (&: $x (Prod-iI $X_i)))
                (&: (&= (app (&compose (app $Later:id $pi_i) $next) $x)
                        (app (&compose $next $pi_i) $x))
                    (app $Later:id $X_i))))
    "这不过是" $next "的自然性. 内部语言中的这个概要可以转化为一个形式化的图式论证."
    (P "现在容易看出, 如果" $f "是一个自同态, 那么整体意义下" (Prod-iI $f_i)
       "的不动点与切片中" $f "的不动点之间存在一一对应."))
   (proof-of
    (Ref "e-6.3")
    "我们已经看到, " $Ec "的每个切片都有一个自函子" (LaterI $I) "和一个自然变换"
    (&: $next (&-> $id (LaterI $I))) ", 并且我们已经看到" (LaterI $I) "保持有限极限 ("
    (Ref "e-6.4") "). " (Ref "e-6.7") "给出了所需的不动点的存在性.")
   (H3* (: "一个左伴随于" $Later:id "的函子") #:id "sec-6.1")
   (P "在我们的模型" $Sc "中, 函子" $Later:id "有一个左伴随" $Earlier:id ", 它把预层"
      (MB (: (app $X $1) $<- (app $X $2) $<- (app $X $3) $<- $..h))
      "映到预层"
      (MB (: (app $X $2) $<- (app $X $3) $<- (app $X $4) $<- $..h) "."))
   (P "此外, " $Earlier:id "保持极限, 因此" (&dashv $Earlier:id $Later:id) "定义了一个从"
      $Sc "到自身的几何态射, 事实上是一个嵌入. 因此, 按 (6.1) 定义的" (LaterI $I)
      "有一个左伴随" ($EarlierI:id $I) ", 因为" $next* "有一个左伴随"
      (_ $sum:op $next) ", 而且" (&: $Later:id (&-> (Sl $I) (Sl (Later $I))))
      "有一个左伴随, 其定义是把" (&: $p_X (&-> $X (Later $I))) "映到它的伴随对应"
      (&-> (Earlier $X) $I) ".")
   (P "尽管" $Earlier:id "保持极限, " ($EarlierI:id $I)
      "却并不保持. 最简单的反例是" (Sl $I) "的终对象" (_ $id $I) ", 它被映到"
      (&: $next (&-> $I (Later $I))) "的伴随对应" (&: $prev (&-> (Earlier $I) $I))
      ". 所以特别地, " (&dashv ($EarlierI:id $I) (LaterI $I)) "并不定义一个几何态射.")
   (P "我们选择不把" $Earlier:id "作为守卫递归模型的基本结构的一部分, 因为" $Sc "中的"
      $Earlier:id "并不定义一个纤维化的函子, 因而不能在基于依赖类型论的内部语言中使用. "
      "为了看清这一点, 注意如果" (&: $f (&-> $J $I)) ", 那么"
      (&cong (EarlierOn $J (app (Pull $f) (_ $id $I)))
             (&= (app ($EarlierI:id $J) (_ $id $J)) (_ $prev $J)))
      "而" (&= (: (Pull $f) (app ($EarlierI:id $I) (_ $id $I))) (: (Pull $f) (_ $prev $I)))
      ", 这两者一般来说并不同构.")
   (P "还要注意" $Later:id "并不保持依赖积, 即图"
      (CD 260 140
          `((a . ,(N 60 25 (Sl $J) #:w 36))
            (b . ,(N 200 25 (Sl $J) #:w 36))
            (c . ,(N 60 115 (Sl $I) #:w 36))
            (d . ,(N 200 115 (Sl $I) #:w 36)))
          (E 'a 'b (LaterI $J) #:d 12) (E 'c 'd (LaterI $I) #:d 12)
          (E 'a 'c (_ $prod:op $u) #:side 1 #:d 16) (E 'b 'd (_ $prod:op $u) #:side -1 #:d 16))
      "一般来说并不交换. 原因在于, 对上图中所有函子取左伴随所得到的图, "
      "就是陈述" $Earlier:id "是纤维化函子的那个图, 而我们刚刚已经说明了它并不交换.")
   (H3* "谓词上的一个运算" #:id "sec-6.2")
   (P "现在我们假设" $Ec "是一个模拟守卫递归的topos, 我们将看到如何在" $Ec
      "中得到Löb归纳原理.")
   (P "如我们所见, " (_ $Later:id $X) "保持极限, 因而保持单态射, 于是对于所有的" $X
      "都定义了一个映射" (&: $later:id (&-> (app $Sub $X) (app $Sub $X)))
      ", 容易看出它是保序的. 项" (Next $X) "验证了" (&<= $m (Lt $m)) ". 作为"
      (Ref "e-6.5") "的一个推论, 这个族对" $X
      "是自然的, 于是根据通常的Yoneda论证, 它对应于命题上的一个运算"
      (&: $later:id (&-> Ω Ω)) ". 我们现在着手证明下面的定理.")
   ((Theorem #:id "e-6.8")
    (B "[Löb归纳]") " 推理原理" (Forall (list $p $Prop) (&-> (@ (&-> (Lt $p) $p)) $p))
    "在" $Ec "中有效.")
   (P "为了证明这个定理, 我们需要几个引理. 第一个引理把"
      (&: $later:id (&-> (app $Sub $X) (app $Sub $X))) "的作用描述为特征映射上的作用.")
   ((Lemma #:id "e-6.9")
    "令" (&: $m (&-> $M $X)) "是一个单态射, " (&: $chi_m (&-> $X Ω))
    "是它的特征映射. 那么" (&compose $succ (Later $chi_m) $next) "是" (app $later:id $m)
    "的特征映射, 其中" (&: $succ (&-> (Later Ω) Ω)) "是单态射"
    (&: (Later $Top) (&-> (Later $1) (Later Ω))) "的特征映射.")
   ((proof)
    "考虑图"
    (CD 520 140
        `((lm . ,(N 50 25 (Lt $m) #:w 30))
          (LM . ,(N 190 25 (Later $M) #:w 30))
          (L1 . ,(N 330 25 (Later $1) #:w 30))
          (one . ,(N 470 25 $1 #:w 16))
          (X . ,(N 50 115 $X #:w 20))
          (LX . ,(N 190 115 (Later $X) #:w 30))
          (LO . ,(N 330 115 (Later Ω) #:w 30))
          (O . ,(N 470 115 Ω #:w 16)))
        (E 'lm 'LM) (E 'LM 'L1) (E 'L1 'one)
        (E 'X 'LX $next #:d 12) (E 'LX 'LO (Later $chi_m) #:d 12)
        (E 'LO 'O $succ #:d 12)
        (E 'lm 'X) (E 'LM 'LX (Later $m) #:side 1 #:d 20)
        (E 'L1 'LO (Later $Top) #:side 1 #:d 20) (E 'one 'O $Top #:side 1 #:d 12)
        (Pullback 82 52) (Pullback 222 52) (Pullback 362 52))
    "所有的方块都是拉回, 因而外面的方块也是拉回, 这就证明了该引理.")
   (P $X "的子对象对应于态射" (&-> $X Ω) ", 而后者又对应于" (Exp $X Ω)
      "的整体元素. 作为" (Ref "e-6.9") "的一个推论, 子对象上的运算" $later:id
      "对应于把整体元素与把" $chi_m "映到" (&compose $succ (Later $chi_m) $next)
      "的态射" (&-> (Exp $X Ω) (Exp $X Ω))
      "复合. 由于这个态射是压缩的, 它有唯一的不动点.")
   ((Corollary #:id "e-6.10")
    "令" $m "是" $X "的一个子对象. 如果" (&<= (app $later:id $m) $m) ", 那么" $m
    "是最大子对象.")
   (proof-of
    (Ref "e-6.8")
    "这个原理用Joyal-Kripke语义来证明, 见 " (CiteX "26" ", Thm 8.4")
    ". 利用所引定理的第 (7) 项和第 (6) 项, 只需证明: 对于任意的" $X "和任意的"
    (&: $f (&-> $X Ω)) ", 如果映射"
    (Lam (list $x $X) (&-> (Lt (app $f $x)) (app $f $x)))
    "穿过" (&: $Top (&-> $1 Ω)) "分解, 那么" $f
    "也是如此. 用子对象而不是可表映射来表达这一点, 我们必须证明: 对于" $X
    "的任意子对象" $m ", 如果" (&-> (Lt $m) $m) "是最大子对象, 那么" $m
    "也是. 而" (&-> (Lt $m) $m) "是最大的当且仅当" (&<= (Lt $m) $m) ", 因此这个原理由"
    (Ref "e-6.10") "得出.")
   (H2. "守卫递归类型的一般模型" #:id "sec-7")
   (P "在本章中, 我们表述守卫递归模型中递归类型的最一般的存在性定理. "
      "此外, 我们利用不动点的唯一性, 结合Freyd的代数紧性理论 " (CiteR "15" "17")
      ", 把求解一般的递归domain方程的问题归约为求解协变的domain方程的问题.")
   (P "首先注意, 我们的具体模型" $Sc "上的局部压缩函子的" (Ref "e-2.12")
      "可以一字不差地搬到守卫递归项的一般笛卡尔闭模型" $Ec "上.")
   ((Definition #:id "e-7.1")
    "一个" (Em "守卫递归类型的模型") "是一个笛卡尔闭的守卫递归项的模型 (在"
    (Ref "e-6.1") "的意义下) " $Ec ", 使得每个局部压缩函子" (&: $F (&-> $Ec $Ec))
    "都有一个 (同构意义下的) 不动点. 一个守卫递归" (Em "依赖")
    "类型的模型是一个局部笛卡尔闭范畴, 它的所有切片都是守卫递归类型的模型.")
   (P "作为上述定义的理由, 我们将证明, 局部压缩的协变函子的不动点给出了一般的 (局部压缩的) "
      "混合变型函子的不动点. 事实上, 我们不仅对" $Ec "上的函子, 而且更一般地对" $Ec
      "-充实范畴上的函子陈述并证明这一点. 这与关于" $O "-范畴 " (Cites "35")
      " (在完备偏序中充实的范畴) 中递归类型的经典工作, 以及关于" $M "-范畴 " (Cites "9")
      " (在完备有界超度量空间中充实的范畴) 中递归类型的较新工作是一致的.")
   (P "回忆一下, 一个" $Ec "-充实范畴" $CC "是一族对象, 连同: 对于" $CC
      "的每一对对象" (&cm $X $Y) ", 一个" $Ec "-对象" (Hom $CC $X $Y)
      ", 以及满足与范畴论中态射复合规则相对应的交换图 " (Cites "24") " 的复合态射"
      (&-> (&c* (Hom $CC $X $Y) (Hom $CC $Y $Z)) (Hom $CC $X $Z)) "和态射"
      (&: (Quote (_ $id $X)) (&-> $1 (Hom $CC $X $X)))
      ". 对每个充实范畴" $CC ", 我们可以联系上一个通常意义下的范畴, 它的对象与" $CC
      "相同, 从" $X "到" $Y "的态射集合是从" $1 "到" (Hom $CC $X $Y) "的所有" $Ec
      "-态射. 这个范畴称为" $CC "的" (Em "外化") ". 给定一个通常意义下的范畴" $CC
      ", 如果存在一个外化为" $CC "的" $Ec "-充实范畴, 我们就说它是" $Ec
      "-充实的. 任何笛卡尔闭范畴" $CC "都是自充实的: 可以取" (Hom $CC $X $Y) "为指数"
      (Exp $X $Y) ".")
   (P "局部压缩函子的概念很容易推广到" $Ec "-充实范畴: 如果" $CC "是" $Ec
      "-充实的, 考虑" $Ec "-充实范畴" (LC $CC) ", 它的对象与" $CC "相同, hom-对象为"
      (&= (Hom (LC $CC) $X $Y) (Later (Hom $CC $X $Y))) ", 复合由复合"
      (MB (&cong (&c* (Later (Hom $CC $X $Y)) (Later (Hom $CC $Y $Z)))
                 (: (Later (@ (&c* (Hom $CC $X $Y) (Hom $CC $Y $Z))))
                    (Arr (Later (@ $comp))) (Later (Hom $CC $X $Z)))))
      "给出, 恒等由" (&: (&compose $next (Quote $id)) (&-> $1 (Later (Hom $CC $X $X))))
      "给出. 注意" (&cong (LC (@ (&c* $CC $DD))) (&c* (LC $CC) (LC $DD))) "以及"
      (&cong (LC (@ (Op $CC))) (Op (@ (LC $CC)))) ". 自然变换" $next "定义了一个充实函子 "
      (Cites "24") " " (&-> $CC (LC $CC)) ", 它在对象上的作用是恒等, 在态射上的作用由"
      (&: $next (&-> (Hom $CC $X $Y) (Later (Hom $CC $X $Y)))) "给出.")
   ((Definition #:id "e-7.2")
    "一个充实函子" (&: $F (&-> $DD $CC)) "是" (Em "局部压缩的")
    ", 如果它可以分解为充实函子的复合"
    (MB (: $DD (Arr $next) (LC $DD) $--> $CC)))
   (P "把" (Ref "e-7.2") "特化到" $Sc "作为自充实范畴的情形, 就得到" (Ref "e-2.12") ".")
   ((Lemma #:id "e-7.3")
    (Ol (Li "如果" (&: $F (&-> $BB $CC)) "和" (&: $G (&-> $CC $DD)) "是充实函子, 并且" $F
            "或" $G "是局部压缩的, 那么" (: $G $F) "也是局部压缩的.")
        (Li "如果" (&: $F (&-> $CC $DD)) "和" (&: $G (&-> $CC^ $DD^)) "是局部压缩的, 那么"
            (&: (&c* $F $G) (&-> (&c* $CC $CC^) (&c* $DD $DD^))) "也是.")
        (Li "令" (&: $H (&-> (&c* $BB $CC) $DD)) "是充实的, 并设充实函子范畴" (Exp $CC $DD)
            "存在. 那么" $H "在第一个变量上是局部压缩的, 当且仅当"
            (&: (Hat $H) (&-> $BB (Exp $CC $DD))) "是局部压缩的.")))
   ((Definition #:id "e-7.4")
    "一个" $Ec "-充实范畴" $CC "是" (Em "压缩完备的") ", 如果任意局部压缩函子"
    (&: $F (&-> $CC $CC)) "都有一个不动点, 即一个对象" $X "使得" (&cong (: $F $X) $X) ".")
   (P "同构" (&cong (: $F $X) $X) "是" $CC "的外化中的一个同构. 类似地, 记号"
      (&: $f (&-> $X $Y)) "总是指" $CC "的外部版本中的态射.")
   (P "现在我们可以陈述主定理了. 它用到了在" (Ref "sec-4.3") "中定义的混合变型函子" $G
      "的对称化" (Tilde $G) ". 证明在一小串引理之后给出.")
   ((Theorem #:id "e-7.5")
    "令" $Ec "是一个守卫递归项的模型, " $CC "是" $Ec "-充实且压缩完备的, 并令"
    (&: $F (&-> (^ (@ (&c* (Op $CC) $CC)) (&+ $n $1)) $CC)) "在第" (&+ $n $1)
    "个变量对上是局部压缩的. 那么存在唯一的 (同构意义下) "
    (&: (: $Fix:rm $F) (&-> (^ (@ (&c* (Op $CC) $CC)) $n) $CC)) "使得"
    (&cong (&compose $F (ang0 (: $id $cm (WTilde (: $Fix:rm $F))))) (: $Fix:rm $F))
    ". 此外, 如果" $F "在所有变量上都是局部压缩的, 那么" (: $Fix:rm $F)
    "也是. 特别地, 如果" $Ec "是一个守卫递归类型的模型, 那么上述陈述对于" (&= $CC $Ec) "成立.")
   ((Lemma #:id "e-7.6")
    "令" $CC "是" $Ec "-充实的, " (&: $F (&-> $CC $CC)) "是一个局部压缩函子. 如果"
    (&cong $X (app $F $X)) ", 那么这个同构的两个方向给出了" $F "在" $X
    "上的一个始代数结构和一个终余代数结构. 特别地, 如果" (&cong (app $F $X) $X) "且"
    (&cong (app $F $Y) $Y) ", 那么" (&cong $X $Y) ".")
   ((proof)
    "给定一个同构" (&: $f (&-> (: $F $X) $X)) "和另一个代数" (&: $g (&-> (: $F $Z) $Z))
    ", " (&: $h (&-> $X $Z)) "是一个代数同态当且仅当图"
    (CD 240 150
        `((FX . ,(N 60 35 (: $F $X) #:w 30))
          (FZ . ,(N 180 35 (: $F $Z) #:w 30))
          (X . ,(N 60 125 $X #:w 20))
          (Z . ,(N 180 125 $Z #:w 20)))
        (E 'FX 'FZ (: $F $h) #:d 12) (E 'X 'Z $h #:d 12)
        (E 'X 'FX (^ $f $-1) #:side -1 #:d 18) (E 'FZ 'Z $g #:side -1 #:d 12))
    "交换, 即当且仅当" $h "是映射" (&\|-> $h (&compose $g (app $F $h) (^ $f $-1)))
    "的一个不动点, 而这个映射是" (Hom $CC $X $Z)
    "上的一个压缩自同态 (因为" $F "是局部压缩的). 由于这个映射恰好有一个不动点, "
    "我们得出结论: 从" $f "到" $g "恰好有一个代数同态. 关于终余代数的论证是类似的.")
   (P "在" $Ec "中还有一个态射, 它计算从始代数出发的唯一的中介同态.")
   ((Lemma #:id "e-7.7")
    "令" $CC "和" $F "如" (Ref "e-7.6") "中所设, 并令" (&: $f (&-> (: $F $X) $X))
    "是一个同构. 对于任意" $Z ", 都存在一个态射"
    (&: $k (&-> (Hom $CC (: $F $Z) $Z) (Hom $CC $X $Z))) ", 使得"
    (Forall (list $g (Hom $CC (: $F $Z) $Z))
            (&= (&compose (app $k $g) $f) (&compose $g (app $F (app $k $g)))))
    "在" $Ec "的内部语言中成立.")
   ((proof)
    "把" $k "定义为映射" (&-> (&c* (Hom $CC (: $F $Z) $Z) (Hom $CC $X $Z)) (Hom $CC $X $Z))
    "的不动点, 这个映射把" (&cm $g $h) "映到" (&compose $g (: $F $h) (^ $f $-1)) ".")
   ((Lemma #:id "e-7.8")
    "令" (&cm $CC $DD) "是" $Ec "-充实范畴, 并令" (&: $F (&-> (&c* $DD $CC) $CC))
    "是充实的, 且在第二个变量上是局部压缩的. 如果对于" $DD "中所有的" $X ", 函子"
    (&: (appl $F $X $-) (&-> $CC $CC)) "都有始代数, 那么存在一个" $Ec "-充实函子"
    (&: $muF (&-> $DD $CC)) ", 它把" $X "映到始代数的载体. 此外, 如果" $F
    "在第一个变量上是局部压缩的, 那么" $muF "是局部压缩的.")
   ((proof)
    "函子" $muF "被定义为 (照通常的做法) 把" (&: $f (&-> $X $Y)) "映到使下图交换的唯一的"
    (app $muF $f)
    (Labeled
     "7.1"
     (CD 520 140
         `((a . ,(N 110 25 (appl $F $X (app $muF $X)) #:w 90))
           (b . ,(N 440 25 (app $muF $X) #:w 50))
           (c . ,(N 110 115 (appl $F $X (app $muF $Y)) #:w 90))
           (d . ,(N 300 115 (appl $F $Y (app $muF $Y)) #:w 90))
           (e . ,(N 440 115 (app $muF $Y) #:w 50)))
         (E 'a 'b) (E 'c 'd (appl $F $f $id) #:d 12) (E 'd 'e)
         (E 'a 'c (appl $F $X (app $muF $f)) #:side 1 #:d 52 #:lw 100)
         (E 'b 'e (app $muF $f) #:side -1 #:d 28)))
    "现在, " $muF "的充实结构是这样得到的: 把" $f "映到 (7.1) 底行的复合的态射"
    (&-> (Hom $DD $X $Y) (Hom $CC (appl $F $X (app $muF $Y)) (app $muF $Y)))
    "与" (Ref "e-7.7") "的态射复合起来. 在" $F
    "在两个变量上都局部压缩的情形下, 这个复合态射的第一段是压缩的, 因此" $muF
    "成为局部压缩的.")
   (P "回忆一下, " (&: $G (&-> (&c* (Op $CC) $CC) $CC)) "的一个" (Em "始双代数") "是"
      (Tilde $G) "的一个始代数 " (CiteR "15" "17") ".")
   ((Lemma #:id "e-7.9")
    "令" $CC "是" $Ec "-充实的, 并令" (&: $G (&-> (&c* (Op $CC) $CC) $CC))
    "是一个局部压缩函子. 如果" (&cong (appl $G $X $Y) $Y) "且" (&cong (appl $G $Y $X) $X)
    ", 那么序对" (tu0 $X $Y) "连同这些同构构成" $G "的一个始双代数. 特别地, "
    (tu0 $X $Y) "是同构意义下唯一具有这一性质的. 此外" (&cong $X $Y) ".")
   ((proof)
    "如果" $G "是局部压缩的, 那么" (Tilde $G) "也是. 因此" (Ref "e-7.6") "证明了"
    (tu0 $X $Y) "是一个始双代数. 为了证明" (&cong $X $Y) ", 注意该引理的假设关于" $X
    "和" $Y "是对称的, 所以我们可以应用刚刚证明的结论, 得出" (tu0 $Y $X)
    "是一个始双代数. 根据始双代数的唯一性, " (&cong (tu0 $X $Y) (tu0 $Y $X)) ".")
   (P "现在我们可以给出本章中所承诺的主定理和命题的证明了.")
   (proof-of
    (Ref "e-7.5")
    "首先考虑" (&= $n $0) "的情形. 回忆" (Ref "e-7.8") "中的函子"
    (&: $muF (&-> (Op $CC) $CC)) ", 它把" $X "映到" (appl $F $X $-)
    "的唯一不动点. 定义" $Z "为函子" (&\|-> $X (appl $F (app $muF $X) $X))
    "的唯一不动点, 并定义" (&= $W (app $muF $Z)) ". 那么"
    (&cong (&= (appl $F $W $Z) (appl $F (app $muF $Z) $Z)) $Z) "并且"
    (&= (appl $F $Z $W) (&cong (appl $F $Z (app $muF $Z)) (&= (app $muF $Z) $W)))
    ", 于是可以应用" (Ref "e-7.9") ", 给出" $F "的唯一解, 并证明了" (&cong $W $Z) "."
    (Br)
    "在" (&!= $n $0) "的一般情形下, 应用" (Ref "e-7.8") "即得函子" (: $Fix:rm $F) ".")
   (P (Ref "e-4.6") "的陈述和证明可以一字不差地从" $Sc "的情形搬到" $Ec
      "是一个守卫递归依赖类型模型的一般情形.")
   ))
