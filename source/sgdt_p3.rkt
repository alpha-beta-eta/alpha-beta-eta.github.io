#lang racket
(provide sgdt_p3)
(require SMathML "sgdt_defs.rkt")
;slices, elements, presheaf categories
(define $slash (Mo "/" #:attr* '((lspace "0") (rspace "0"))))
(define (Sl I) (: $Sc $slash I))
(define (SlOp I) (Op (@ (Sl I))))
(define $int:s (Mo "&int;" #:attr* '((largeop "false") (rspace "0.1em"))))
(define (Int X) (: $int:s X))
(define (WH x) (Mover x (Mo "&#x2C6;" #:attr* '((stretchy "true"))) #:attr* '((accent "true"))))
(define (Wt x) (Mover x (Mo "~" #:attr* '((stretchy "true"))) #:attr* '((accent "true"))))
(define $simeq (Mo "&simeq;"))
(define-infix* (&simeq $simeq))
(define $ast (Mo "*" #:attr* '((lspace "0") (rspace "0"))))
(define (Star u) (^ u $ast))
(define $u* (Star $u))
(define $FixR (Rm "Fix"))
(define (FixR F) (: $FixR F))
(define $Cat:bf (Bf "Cat"))
(define $ast:id (Mi "&lowast;"))
;vectors and signed variables
(define (Vec x) (Mover x (Mo "&rarr;" #:attr* '((stretchy "false"))) #:attr* '((accent "true"))))
(define $Xv (Vec $X))
(define $Yv (Vec $Y))
(define $fv (Vec $f))
(define $gv (Vec $g))
(define $xv (Vec $x))
(define $sigmav (Vec $sigma))
(define $fv^ (Vec (&prime $f)))
(define $gv^ (Vec (&prime $g)))
(define $idv (Vec $id))
(define $pl (Mo "+"))
(define (Neg x) (_ x $-))
(define (Pos x) (_ x $pl))
(define Γ^ (&prime Γ))
(define $Gamma^^ (&Prime Γ))
(define $phiv (Mi "&phiv;"))
(define (St . x*) (if (null? x*) $st (_ $st (car x*))))
(define (Sta sub f g) (appl (St sub) f g))
(define (St0 f g) (appl $st f g))
;judgements
(define $Type:id $Type)
(define (OfType x t) (&: x t))
(define (Ty x) (&: x $Type))
(define-infix* (&vdash $vdash))
(define (Ent G . x*) (&vdash G (apply : x*)))
(define (Rule . j*) (apply &rule j*))
(define (Ax0 j) (~ #:attr* '((displaystyle "true")) $ j))
(define $Ctx:id $Ctx)
(define (Pi i I s) (: (Munder $prod (&: i I)) s))
(define (Sigma i I s) (: (Munder $sum (&: i I)) s))
;sigma'(X-, Y-) etc.
(define (Ap2 f a b) (appl f a b))
(define $Xm (Neg $Xv))
(define $Ym (Neg $Yv))
(define $Xp (Pos $Xv))
(define $Yp (Pos $Yv))
(define (Card x) (&abs x))
(define (Subst a b) (bra0 (: a $slash b)))
(define (SemR x) (_ (Sem x) $rho))
(define $SemG (SemR Γ))
(define (SlG) (Sl $SemG))
(define $Fam:S (app $Fam $Sc))
(define $half (~ $1 $2))
(define $tS (: (Mi "t") $Sc))
(define sgdt_p3
  (list
   (H2. "依赖类型" #:id "sec-4")
   (P "由于" $Sc "是一个topos, 它不仅模拟了简单类型论之上的高阶逻辑, 也模拟了依赖类型论之上的高阶逻辑. "
      "本章的目的是为用对应于" $Later:id
      "以及守卫递归类型的类型构造子扩展依赖类型论提供语义基础, "
      "不过我们把这样一个类型论的详细句法表述推迟到以后的论文中.")
   (P "回忆一下, 上下文中的依赖类型是在切片范畴中解释的, "
      "{原注: 目前我们遵循惯例, 忽略与上域纤维化中代换的解释有关的相干性问题, "
      "因为有多种方法可以避免这些问题, 例如 " (Cites "19")
      ". 关于这个问题的更多内容见本章末尾.} "
      "特别地, 类型" (Ent Γ $A) "被解释为" (Sl (Sem Γ))
      "的一个对象. 因此, 为了用对应于" $Later:id
      "的类型构造子扩展依赖类型论的解释, 我们必须把" $Later:id "的定义扩展到切片范畴.")
   (H3* "切片范畴的具体描述" #:id "sec-4.1")
   (P "在定义" (&: (LaterI $I) (&-> (Sl $I) (Sl $I))) "之前, 我们先给出切片范畴"
      (Sl $I) "的一个具体描述.")
   (P "我们首先回顾偏序上的预层的元素范畴的构造. 对于偏序" $B ", 我们用" (WH $B)
      "表示" $B "上的预层范畴, 即从" (Op $B) "到" $Set "的函子和自然变换构成的范畴.")
   ((Definition #:id "e-4.1")
    "令" $B "是一个偏序集, " $X "是" $B "上的一个预层. 定义" $X "的" (Em "元素")
    "偏序集为" (&= (Int $X) (setI (tu0 $b $x) (&conj (&in $b $B) (&in $x (app $X $b)))))
    ", 其序定义为: " (&<= (tu0 $b $x) (tu0 $c $y)) "当且仅当" (&<= $b $c) "且"
    (&= (Restr $y $b) $x) ".")
   (P "注意, 如果把这个构造应用于" $Sc "的一个对象" $X ", 就得到一个森林" (Int $X)
      ": 根是" (app $X $1) "的元素, 根的子结点是" (app $X $2)
      "的元素, 依此类推. 事实上, 任何森林都具有" (Int $X) "的形式, 其中" $X "是" $Sc
      "中的某个对象.")
   ((Proposition #:id "e-4.2")
    "令" $B "是一个偏序集, " $I "是" $B "上的一个预层. 那么"
    (&simeq (: (WH $B) $slash $I) (WH (Int $I))) ".")
   ((proof)
    "这是层论中的一个标准定理 " (CiteX "27" ", Ex. III.8")
    ", 我们只回顾等价的一个方向. 切片范畴" (: (WH $B) $slash $I) "的一个对象"
    (&: (_ $p $X) (&-> $X $I)) "对应于这样一个预层, 它把" (&in (tu0 $b $i) (Int $I))
    "映到" (app (^ (_ (@ (_ $p $X)) $b) $-1) $i) ".")
   (P "因此我们得出结论: " $Sc "的切片具有森林上的预层的形式.")
   (H3* (: "把" $Later:id "推广到切片") #:id "sec-4.2")
   (P "函子" $Later:id "有一个从" $Sc "到任意森林" (Int $I)
      "上的预层的简单推广: 如果" $X "是" (Int $I) "上的预层, 那么"
      (MB (&= (appl (LaterOn $I $X) $n $i)
              (: $lc (Tab "left left"
                          (list $1 (Txt "若" (&= $n $1)))
                          (list (appl $X (&- $n $1) (Restr $i (&- $n $1)))
                                (Txt "若" (&> $n $1))))))))
   (P "在" (Ref "sec-8") "中我们将看到如何把它进一步推广.")
   (P "映射" (&: (Next $X) (&-> $X (LaterOn $I $X))) "由" (WH (Int $I))
      "中如下的自然变换表示:"
      (MB (Eqs (list (app (_ $next (tu0 $1 $i)) $x) $= $ast:id)
               (list (app (_ $next (tu0 (&+ $n $1) $i)) $x) $=
                     (Restr $x (tu0 $n (Restr $i $n)))))))
   (P "不动点组合子也可以推广到切片. 实际上, 如果" (WH (Int $I)) "中的" (&: $f (&-> $X $X))
      "是压缩的, 意思是存在一个" (&: $g (&-> (LaterOn $I $X) $X)) "使得"
      (&= $f (&compose $g $next)) ", 那么我们可以如下构造" $f
      "的一个不动点 (即一个自然变换" (&-> $1 $X) "):"
      (MB (Eqs (list (_ $x (tu0 $1 $i)) $= (app (_ $g (tu0 $1 $i)) $ast:id))
               (list (_ $x (tu0 (&+ $n $1) $i)) $=
                     (: (app (_ $g (tu0 (&+ $n $1) $i)) (_ $x (tu0 $n (Restr $i $n)))) ".")))))
   (P "这一构造可以推广为一个不动点组合子"
      (&: (Fix $X) (&-> (@ (&-> (LaterOn $I $X) $X)) $X)) ", 它满足" (Ref "e-2.4")
      "中所描述的全局不动点算子的那些性质.")
   ((Proposition #:id "e-4.3")
    "令" (&: (_ $p $Y) (&-> $Y $I)) "是" (Sl $I) "的一个对象. 存在一个映射"
    (&-> (LaterOn $I $Y) (Later $Y)) ", 使得下图是一个拉回."
    (CD 300 150
        `((LIY . ,(N 70 25 (LaterOn $I $Y)))
          (LY . ,(N 230 25 (Later $Y)))
          (I . ,(N 70 120 $I #:w 16))
          (LI . ,(N 230 120 (Later $I))))
        (E 'LIY 'LY) (E 'LIY 'I (_ $p (LaterOn $I $Y)) #:side 1 #:d 30)
        (E 'LY 'LI (Later (_ $p $Y)) #:side 1 #:d -26)
        (E 'I 'LI $next)
        (Pullback 100 55)))
   (P "我们也可以把" (Ref "e-4.3") "中的拉回图当作" (LaterI $I)
      "的定义, 事实上在" (Ref "sec-6") "中我们对守卫递归模型的公理化处理中正是这样做的.")
   (P "上面的定义使我们可以把" $Later:id "看作依赖类型上的类型构造子, 解释为"
      (&= (Sem (Ent Γ (Later $A))) (app (LaterI (Sem Γ)) (Sem (Ent Γ $A))))
      ". 下面的命题表明, " $Later:id "的这一解释关于代换表现良好.")
   ((Proposition #:id "e-4.4")
    "对于" $Sc "中的每个" (&: $u (&-> $J $I)) ", 存在一个自然同构"
    (&cong (&compose $u* (LaterI $I)) (&compose (LaterI $J) $u*))
    ". 因此, 函子族" (_ (@ (LaterI $I)) (&in $I $Sc))
    "定义了上域纤维化上的一个纤维化自函子. 此外, " $next
    "定义了一个从上域纤维化上的纤维化恒等函子到" $Later:id "的纤维化自然变换.")
   (P "我们指出, 每个" (LaterI $I) "都有一个左伴随, 但在" (Ref "sec-6.1")
      "中我们证明了这族左伴随与重索引不交换. 因此, 它并不定义一个表现良好的依赖类型构造子.")
   (H3* "递归依赖类型" #:id "sec-4.3")
   (P "由于" $Sc "的切片是笛卡尔闭的, " (Ref "e-2.12")
      "中的强函子和局部压缩函子的概念在切片中也有意义. 因此我们可以表述" (Ref "e-2.14")
      "推广到" $Sc "的所有切片的一个版本. 下一个定理就是这样做的, "
      "并且进一步推广到带参数的domain方程, 这是为嵌套递归类型建模所必需的一步.")
   (P "为了陈述这个定理, 回忆一下函子" (&: $F (&-> (^ (@ (&c* (Op $CC) $CC)) $n) $CC))
      "的对称化" (&: (Wt $F) (&-> (^ (@ (&c* (Op $CC) $CC)) $n) (&c* (Op $CC) $CC)))
      ", 它定义为" (&= (appl (Wt $F) $Xv $Yv) (ang0 (&cm (appl $F $Yv $Xv) (appl $F $Xv $Yv))))
      ".")
   ((Theorem #:id "e-4.5")
    "令" (&: $F (&-> (^ (@ (&c* (SlOp $I) (Sl $I))) (&+ $n $1)) (Sl $I)))
    "是强的, 并且在第" (&+ $n $1) "个变量对上是局部压缩的. 那么存在唯一的 (同构意义下)"
    (MB (&: (FixR $F) (&-> (^ (@ (&c* (SlOp $I) (Sl $I))) $n) (Sl $I))))
    "使得" (&cong (&compose $F (ang0 (&cm $id (Wt (FixR $F))))) (FixR $F))
    ". 此外, 如果" $F "在所有变量上都是局部压缩的, 那么" (FixR $F) "也是.")
   (P "我们把这个定理的证明推迟到" (Ref "sec-8")
      ", 在那里我们对更广的一类范畴和函子证明递归domain方程解的存在性.")
   (P "可以证明, 由" (Ref "e-4.5") "得到的不动点是Freyd " (CiteR "15" "17")
      " 意义下的始双代数. 这一泛性质把始代数和终余代数推广到混合变型函子, "
      "并且可以用来证明混合的归纳/余归纳原理 " (Cites "31") ".")
   (P "递归类型的形成关于代换表现良好:")
   ((Proposition #:id "e-4.6")
    "如果"
    (CD 360 140
        `((a . ,(N 100 25 (^ (@ (&c* (SlOp $I) (Sl $I))) (&+ $n $1)) #:w 140))
          (b . ,(N 290 25 (Sl $I) #:w 30))
          (c . ,(N 100 115 (^ (@ (&c* (SlOp $J) (Sl $J))) (&+ $n $1)) #:w 140))
          (d . ,(N 290 115 (Sl $J) #:w 30)))
        (E 'a 'b $F) (E 'c 'd $G)
        (E 'a 'c $u* #:side 1 #:d 14) (E 'b 'd $u* #:side -1 #:d 14))
    "在同构意义下交换, 那么"
    (CD 360 140
        `((a . ,(N 100 25 (^ (@ (&c* (SlOp $I) (Sl $I))) $n) #:w 140))
          (b . ,(N 290 25 (Sl $I) #:w 30))
          (c . ,(N 100 115 (^ (@ (&c* (SlOp $J) (Sl $J))) $n) #:w 140))
          (d . ,(N 290 115 (Sl $J) #:w 30)))
        (E 'a 'b (FixR $F)) (E 'c 'd (FixR $G))
        (E 'a 'c $u* #:side 1 #:d 14) (E 'b 'd $u* #:side -1 #:d 14))
    "也在同构意义下交换.")
   (P "目前, 我们对" (Ref "e-4.6") "的证明以唯一不动点的存在性为前提, 即我们证明的是: 如果"
      (FixR $F) "和" (FixR $G) "存在, 那么它们使得所要求的图在同构意义下交换.")
   ((proof)
    "注意, " (&compose (FixR $G) $u*) "是同构意义下唯一满足"
    (MB (&cong (appl $G (appl $u* $Xv $Yv) (appl (Wt $H) $Xv $Yv)) (appl $H $Xv $Yv)))
    "的" $H ". {译注: 原文此式左边多了一个右括号, 这里已删去.} 现在,"
    (MB (Eqs (list (appl $G (appl $u* $Xv $Yv)
                         (appl (@ (Wt (&compose $u* (FixR $F)))) $Xv $Yv))
                   $cong
                   (appl $G (appl $u* $Xv $Yv) (app $u* (appl (Wt (FixR $F)) $Xv $Yv))))
             (list "" $cong (app $u* (appl $F $Xv $Yv (appl (Wt (FixR $F)) $Xv $Yv))))
             (list "" $cong (: $u* (appl (Wt (FixR $F)) $Xv $Yv)))))
    "因此我们得出结论" (&cong (: $u* (appl (FixR $F) $Xv $Yv)) (appl (FixR $G) (appl $u* $Xv $Yv)))
    ".")
   (H3* "带守卫递归的高阶依赖类型论" #:id "sec-4.4")
   (P "在本节中, 我们勾勒一个把守卫递归类型与依赖类型结合起来的类型论, 并解释如何在" $Sc
      "中可靠地解释它. 由于这个类型论是标准的高阶依赖类型论的扩展, "
      "而后者可以在任意topos中解释, 我们专注于对守卫递归的扩展, "
      "而关于高阶依赖类型论及其在topos中的解释的细节, 请参考 " (Cites "23")
      ". 本节意在说明上面的语义结果可以如何从类型论的角度来理解; "
      "我们把对该类型论的句法方面的全面研究留作未来的工作.")
   (P "递归类型很自然地用类型变量来表述, 因此我们允许类型包含类型变量. "
      "于是我们的类型判断处在上下文" Γ "之中, 上下文可以用下面的规则来形成"
      (MB (split16 (Ax0 (OfType (tu0) $Ctx))
                   (Rule (Ent Γ (Ty $tau)) (OfType (tu0 Γ (&: $x $tau)) $Ctx))
                   (Rule (OfType Γ $Ctx) (OfType (tu0 Γ (Ty $X)) $Ctx)))))
   (P "类型变量可以用规则"
      (MB (: (Rule (OfType Γ $Ctx) (Ent Γ (Ty $X))) $quad (&in (Ty $X) Γ)))
      "作为类型引入. 依赖类型论的交换规则应当加以扩展, 使得当" $X "不出现在" $sigma
      "中时, 类型变量" $X "可以与项变量" (&: $x $sigma) "交换.")
   (P "依赖积, 依赖和以及子集类型以通常的方式添加到类型论中 " (Cites "23")
      ", 不过我们还添加了一个称为" $Later:id "的特殊类型构造子, 它的作用就像一个函子. 规则是"
      (MB (split16 (Rule (Ent Γ (Ty $tau)) (Ent Γ (Ty (Later $tau))))
                   (Rule (Ent Γ (&: $M (&-> $sigma $tau)))
                         (Ent Γ (&: (app $Later:id $M) (&-> (Later $sigma) (Later $tau)))))))
      "并且外部相等规则包括表达" $Later:id "的函子性的等式. 此外, 对于同一上下文中的每一对类型"
      (&cm $sigma $tau) ", 我们添加一个类型为"
      (&-> (&c* (Later $sigma) (Later $tau)) (Later (@ (&c* $sigma $tau))))
      "的项, 以及陈述它是"
      (&: (ang0 (&cm (app $Later:id $pi_1) (app $Later:id $pi_2)))
          (&-> (Later (@ (&c* $sigma $tau))) (&c* (Later $sigma) (Later $tau))))
      "的逆的等式.")
   (P "自然变换" $next "如下引入:"
      (MB (Rule (Ent Γ (Ty $tau)) (Ent Γ (&: (_ $next $tau) (&-> $tau (Later $tau))))))
      "再加上陈述" (_ $next $tau) "关于" $tau "是自然的相等规则 (即"
      (&= (&compose (_ $next $sigma) $u) (&compose (app $Later:id $u) (_ $next $tau)))
      "). 我们省略不动点项的项形成规则.")
   (P "现在我们引入函子性压缩的概念, 它将被用作确保递归类型良形性的条件. "
      "这个定义是局部压缩这一语义概念的句法重述.")
   (P "一个类型" $tau "在" $Xv "上是函子性的, 如果有某种方式把" $Xv "中的变量在" $tau
      "中的出现划分为正出现和负出现, 使得" $tau
      "成为一个可以在类型论中表达的函子. 在上文以及下面的精确定义中, 我们用向量" $Xv
      "表示类型变量的向量, 用" (&: $xv $sigmav) "表示形如"
      (: (&: $x_1 $sigma_1) $..h (&: $x_n $sigma_n)) "的类型假设的向量. 形如"
      (&: $fv (&-> $Xv $Yv)) "的假设意指" (&cm (&: $f_1 (&-> $X_1 $Y_1)) $..h (&: $f_n (&-> $X_n $Y_n)))
      ".")
   ((Definition #:id "e-4.7")
    "令" (Ent (&cm Γ (Ty $Xv)) (Ty $tau)) "是一个有效的类型判断. 我们称" $tau "在" $Xv
    "上是" (Em "函子性的") ", 如果存在另外某个类型判断"
    (Ent (&cm Γ (Ty $Xv) (Ty $Yv)) (Ty $tau^)) "以及一个项"
    (MB (Ent (&cm Γ $Xm $Ym $Xp $Yp (&: $fv (&-> $Xp $Xm)) (&: $gv (&-> $Ym $Yp)))
             (&: (St0 $fv $gv) (&-> (Ap2 $tau^ $Xm $Ym) (Ap2 $tau^ $Xp $Yp)))))
    " (这里" (Ap2 $tau^ $Xm $Ym) "是" (: $tau^ (Subst (&cm $Xm $Ym) (&cm $Xv $Yv)))
    "的简写), 使得" (&= (Ap2 $tau^ $Xv $Xv) $tau) ", 并且" $st "在如下意义下是函子性的: "
    (&= (St0 $idv $idv) $id) ", "
    (&= (St0 (&compose $fv $fv^) (&compose $gv^ $gv))
        (&compose (St0 $fv^ $gv^) (St0 $fv $gv)))
    ".")
   (P $tau "在" $Xv "上是压缩函子性的这一定义与此类似, 只不过强度" (St0 $fv $gv)
      "必须对" (&: $fv (Later (@ (&-> $Xp $Xm)))) ", " (&: $gv (Later (@ (&-> $Ym $Yp))))
      "定义. 为了使函子性有意义, 我们把复合"
      (MB (: (&c* (Later (@ (&-> $X $Y))) (Later (@ (&-> $Y $Z))))
             (^^ $--> $cong)
             (Later (@ (&c* (@ (&-> $X $Y)) (@ (&-> $Y $Z)))))
             (^^ $--> (Later (@ $comp)))
             (Later (@ (&-> $X $Z)))))
      "应用于" (&prime $f) "和" $f "的结果记作" (&compose (&prime $f) $f) ".")
   ((Definition #:id "e-4.8")
    "令" (Ent (&cm Γ (Ty $Xv)) (Ty $tau)) "是一个有效的类型判断. 我们称" $tau "在" $Xv
    "上是" (Em "压缩函子性的") ", 如果存在另外某个类型判断"
    (Ent (&cm Γ (Ty $Xv) (Ty $Yv)) (Ty $tau^)) "以及一个项"
    (MB (Ent (&cm Γ $Xm $Ym $Xp $Yp (&: $fv (Later (@ (&-> $Xp $Xm)))) (&: $gv (Later (@ (&-> $Ym $Yp)))))
             (&: (St0 $fv $gv) (&-> (Ap2 $tau^ $Xm $Ym) (Ap2 $tau^ $Xp $Yp)))))
    "使得" (&= (Ap2 $tau^ $Xv $Xv) $tau) ", 并且" $st "在如下意义下是函子性的: "
    (&= (St0 $idv $idv) $id) ", "
    (&= (St0 (&compose $fv $fv^) (&compose $gv^ $gv))
        (&compose (St0 $fv^ $gv^) (St0 $fv $gv)))
    ".")
   ((Lemma #:id "e-4.9")
    "如果" $tau "在" $Xv "上是压缩函子性的, 那么它在" $Xv "上也是函子性的.")
   (P "现在我们给出递归类型的引入规则"
      (MB (: (Rule (Ent (&cm Γ (Ty $X)) (Ty $tau)) (Ent Γ (Ty (Mu $X $tau))))
             $quad (Txt $tau "在" $X "上是压缩函子性的"))))
   (P "和往常一样, 有相关的项构造子" (: $fold:sf $M) "和" (: $unfold:sf $M)
      ", 它们在递归类型与其展开之间起中介作用, 另外还有表达" $fold:sf "和" $unfold:sf
      "互为逆的等式.")
   (P "在" $Xv "上压缩函子性的类型非常丰富, 这可以从下面的命题看出. " (Ref "e-4.10")
      "陈述得很紧凑, 其中有些条目实际上包含两个陈述. 例如, 第(4)条陈述的是: 如果"
      $sigma "是函子性的, 那么" (Pi $i $I $sigma) "和" (Sigma $i $I $sigma)
      "也是; 如果" $sigma "是压缩函子性的, 那么" (Pi $i $I $sigma) "和" (Sigma $i $I $sigma)
      "也是.")
   ((Proposition #:id "e-4.10")
    "令" $Xv "是类型变量, " (&cm $sigma $tau) "是类型."
    (Ol (Li "任何类型变量" $X "在" $Xv "上都是函子性的;")
        (Li "如果" $Xv "不出现在" $sigma "中, 那么" $sigma "在" $Xv "上是压缩函子性的;")
        (Li "如果" $sigma "和" $tau "都在" $Xv "上是(压缩)函子性的, 那么"
            (&-> $sigma $tau) "和" (&c* $sigma $tau) "也是;")
        (Li "如果" $sigma "在" $Xv "上是(压缩)函子性的, 并且" $Xv "不出现在" $I "中, 那么"
            (Pi $i $I $sigma) "和" (Sigma $i $I $sigma) "都在" $Xv "上是(压缩)函子性的;")
        (Li "如果" $sigma "在" $Xv "上是(压缩)函子性的 (由" $sigma^ "和" (St $sigma)
            "见证), 并且" $phiv "是" $sigma^ "上的一个谓词, 使得"
            (MB (&-> (app (_ $phiv (&cm $Xm $Ym)) $x)
                     (app (_ $phiv (&cm $Xp $Yp)) (app (St0 $fv $gv) $x))))
            "那么" (setI (&: $x $sigma) (app (: $phiv (Subst $Xv $Yv)) $x))
            "在" $Xv "上是(压缩)函子性的.")
        (Li "如果" $sigma "在" $Xv "上是函子性的, 那么" (Later $sigma) "在" $Xv
            "上是压缩函子性的.")))
   (P "第(5)条用到了记号" (_ $phiv (&cm $Xm $Ym)) ", 它表示"
      (: $phiv (Subst (&cm $Xm $Ym) (&cm $Xv $Yv))) ".")
   ((proof)
    "证明是从类型表达式构造函子的标准构造, 我们只展示几个例子. 对于(3), 如果" $sigma^
    "和" $tau^ "连同" (St $sigma) "和" (St $tau) "见证了" $sigma "和" $tau
    "是函子性的, 那么" (&-> (Ap2 $sigma^ $Yv $Xv) $tau^) "连同如下定义的"
    (Sta (&-> $sigma $tau) $fv $gv)
    (MB (Lam (list $h (&-> (Ap2 $sigma^ $Ym $Xm) (Ap2 $tau^ $Xm $Ym)))
             (&compose (Sta $tau $fv $gv) $h (Sta $sigma $gv $fv))))
    "见证了" (&-> $sigma $tau) "是函子性的."
    (P "对于(4), 假设给了我们一个类型" $sigma^ "以及一个项"
      (MB (Ent (&cm Γ (&: $i $I) $Xm $Ym $Xp $Yp (&: $fv (&-> $Xp $Xm)) (&: $gv (&-> $Ym $Yp)))
               (&: (Sta $sigma $fv $gv) (&-> (Ap2 $sigma^ $Xm $Ym) (Ap2 $sigma^ $Xp $Yp)))))
      "我们可以把" (Sta (Pi $i $I $sigma) $fv $gv) "定义为"
      (MB (Lam (list $x (Pi $i $I (Ap2 $sigma^ $Xm $Ym)))
                  (Lam (list $i $I)
                       (app (Sta $sigma $fv $gv) (app $x $i)))))
      "(这里用到了前面提到的交换规则.)")
    (P "对于第5条, 假设恰好是证明" (Sta $sigma $fv $gv) "限制为如下类型的项所需的条件"
      (MB (&-> (setI (&: $x (Ap2 $sigma^ $Xm $Ym)) (app (_ $phiv (&cm $Xm $Ym)) $x))
               (setI (&: $x (Ap2 $sigma^ $Xp $Yp)) (app (_ $phiv (&cm $Xp $Yp)) $x))))))
   (P "为了允许" (Em "嵌套") "递归类型, 需要证明: 如果" $sigma "在" $Xv "上是函子性的, 并且在"
      $Y "上是压缩函子性的, 那么" (Mu $Y $sigma) "在" $Xv
      "上是函子性的. 在上面所勾勒的类型论中这是不可证的, 因为一般来说"
      (Sta (Mu $Y $sigma) $fv $gv)
      "是不可定义的, 但正如我们在勾勒该类型论的解释时将看到的, 把"
      (St (Mu $Y $sigma)) "连同适当的等式作为常项添加进去是安全的, 这样嵌套递归类型实际上就可以被定义.")
   ((Remark #:id "e-4.11")
    "递归类型良定义性的规则之所以复杂, 是因为子集类型, 它要求显式地提及句法上的强度" $st
    ". 另一种做法是, 可以给出一个关于良定义递归类型的简单文法, 它不包括子集类型, "
    "但包括不提及" $st "的嵌套递归类型, 然后说明如何通过在模型中归纳地构造压缩强度来解释它们. "
    "我们选择上面的方法, 是因为它更有表达力, 而且正如" (Ref "sec-3.3")
    "所说明的, 子集类型在应用中是需要的.")
   (H3* "解释类型论" #:id "sec-4.5")
   (P "开类型" (Ent Γ (Ty $sigma))
      "的解释是相对于一个环境定义的, 该环境把" Γ
      "中的类型变量映到语义类型, 即切片范畴中的对象. 确切地说, 如果" Γ "具有"
      (&cm Γ^ (Ty $X) $Gamma^^) "的形式, 那么" $rho "应当把" $X "映到"
      (Sl (_ (Sem Γ^) $rho^)) "的一个对象, 其中" $rho^ "是" $rho "在" Γ^
      "的类型变量上的限制. 开类型的解释是用归纳法定义的, 其中大部分情形与依赖类型论的通常解释 "
      (Cites "23") " 完全相同, 我们只提及新的情形. 类型变量引入的解释定义为"
      (&= (Sem (Ent (&cm Γ^ (Ty $X) $Gamma^^) (Ty $X)))
          (app (_^ $p (&cm Γ Γ^) $ast) (app $rho $X)))
      ", 其中" (_ $p (&cm Γ Γ^)) "表示投影" (&-> $SemG (_ (Sem Γ^) $rho))
      ". " $Later:id "的解释定义为"
      (&= (Sem (Ent Γ (Ty (Later $sigma)))) (app (LaterI $SemG) (Sem (Ent Γ (Ty $sigma)))))
      ". {译注: 原文此处等式右边写作" (app (LaterI $SemG) (Sem (Ent Γ (Ty (Later $sigma)))))
      ", 应为笔误.}")
   (P "对于递归类型的解释, 注意对于每个在" $Xv "上函子性的类型"
      (Ent (&cm Γ $Xv) (Ty $sigma)) ", 以及每个把" Γ
      "中的自由类型变量映到语义类型的环境" $rho ", 都可以定义一个类型为"
      (MB (&: (SemR $sigma)
              (&-> (^ (@ (&c* (Op (Sl $SemG)) (Sl $SemG))) (Card $Xv)) (Sl $SemG))))
      "的强函子, 方法如下. 假设" $sigma "的函子性如" (Ref "e-4.7") "中那样由" $sigma^ "和"
      $st "见证, 那么" (SemR $sigma) "在对象上的作用由" $sigma^ "的解释定义. 给定"
      (Sl $SemG) "的对象" (&cm (Neg (Vec $A)) (Pos (Vec $A)) (Neg (Vec $B)) (Pos (Vec $B)))
      ", " $st "的解释是" (Sl $SemG) "中如下类型的一个态射"
      (MB (&-> (&c* (^ (_ $A (&cm $- $1)) (_ $A (&cm $pl $1))) $..c
                    (^ (_ $A (&cm $- $n)) (_ $A (&cm $pl $n)))
                    (^ (_ $B (&cm $pl $1)) (_ $B (&cm $- $1))) $..c
                    (^ (_ $B (&cm $pl $n)) (_ $B (&cm $- $n))))
               (^ (appl (SemR $sigma) (Pos (Vec $A)) (Pos (Vec $B)))
                  (appl (SemR $sigma) (Neg (Vec $A)) (Neg (Vec $B))))))
      "其中的积和指数都是切片" (Sl $SemG) "中的积和指数. " $st "的解释定义了"
      (SemR $sigma) "的强度, 由此可以按通常的方式导出" (SemR $sigma) "在态射上的作用.")
   (P "类似地, 如果" $sigma "在前" $n "个类型变量上是函子性的, 而在最后一个上是压缩函子性的, "
      "那么见证" $st "的解释定义了一个在最后一个变量上局部压缩的强函子, 因此我们可以利用"
      (Ref "e-4.5") "给出的不动点来定义"
      (&= (SemR (Mu $X $tau)) (app $FixR (SemR $tau))) ".")
   (P "这里有一个良定义性的问题, 因为" (SemR $sigma) "的不动点先验地可能依赖于" $sigma^
      "和" $st "的选取. 然而, " (Ref "e-4.5") "中不动点的唯一性保证了即使对于不同的选取, 所得的"
      (SemR $sigma) "也是同构的. 通常, " $sigma "带有由" (Ref "e-4.10") "给出的" $sigma^
      "和" $st "的典范选取.")
   (P "如前所述, 为了在类型论中允许嵌套递归类型, 我们需要添加形如"
      (Sta (Mu $Y $sigma) $fv $gv) "的常项. 在勾勒了类型论的解释之后, "
      "我们现在可以看到这样做是安全的: " (Sta (Mu $Y $sigma) $fv $gv) "可以用"
      (: $FixR (SemR $sigma)) "的强度来解释, 而后者由" (Ref "e-4.5") "保证存在.")
   (H3* "论相干性" #:id "sec-4.6")
   (P "在上文中, 我们在上域纤维化中工作并忽略了相干性问题, 即上域纤维化以及解释类型论所需的相关纤维化函子都不是分裂的. "
      "把切片" (Sl $I) "具体表示为" (Int $I) "上的预层的另一个好处是, 后者产生一个分裂的模型. "
      "其想法是构成一个分裂的索引范畴" (&: $P (&-> $Sc (Op $Cat:bf))) ", 它在" $I
      "上的纤维由" (&= (app $P $I) (WH (Int $I))) "给出, 重索引" (app $P (&: $u (&-> $I $J)))
      "由" (&= (appl (app (app $P $u) $X) $n $i) (app $X (app $u_n $i)))
      "给出. 通过对" $P "作Grothendieck构造 " (Cites "23") ", 我们得到一个分裂纤维化"
      (&-> $Fam:S $Sc) ", 它等价于上域纤维化. 然后用这个纤维化来解释没有自由类型变量的类型和项, 并用分裂的纤维化函子"
      (MB (&-> (^ (@ (&c* (Op (_ $Fam:S (Sem Γ))) (_ $Fam:S (Sem Γ)))) (Card Θ))
               (_ $Fam:S (Sem Γ))))
      "来解释开类型" (Ent Γ (Ty $tau)) ". 最后, 我们检验用于解释依赖类型论的那些纤维化构造 "
      "(例如重索引的右伴随) 是分裂的, 并且" $Later:id "以及递归类型的构造也是分裂的. "
      "后者本质上归结为这样一个观察: " (Ref "sec-8")
      "中始代数的实际构造是逐纤维进行的, 因而被重索引严格地 (on-the-nose) 保持. 我们省略更多细节.")
   (H2. "与度量空间的关系" #:id "sec-5")
   (P "令" $CBUlt "是完备有界超度量空间和非扩张映射的范畴. 在 " (CiteR "5" "8") ", "
      (Cites "34") " 中只使用了那些同时也是二分的空间: 一个度量空间是" (Em "二分的")
      ", 如果所有非零距离都具有" (^ $2 (&- $n)) "的形式, 其中" $n "是某个自然数, "
      (&>= $n $0) ". 令" $BiCBUlt "是" $CBUlt "由二分空间构成的完全子范畴, 令" $BiUlt
      "是所有二分超度量空间 (必然是有界的) 的范畴.")
   (P "令" $tS "是" $Sc "由全对象构成的完全子范畴.")
   ((Proposition #:id "e-5.1")
    $BiUlt "与" $Sc "之间有一个伴随, 它限制为" $tS "与" $BiCBUlt "之间的一个等价, 如下图所示:"
    (CD 320 180
        `((tS . ,(N 80 25 $tS #:w 24))
          (S . ,(N 240 25 $Sc #:w 16))
          (B . ,(N 80 150 $BiCBUlt #:w 60))
          (U . ,(N 240 150 $BiUlt #:w 40)))
        (E 'S 'tS #:shift 9) (E 'tS 'S #:shift 9)
        (E 'B 'tS #:shift -12) (E 'tS 'B #:shift -12)
        (E 'U 'S #:shift -12) (E 'S 'U #:shift -12)
        (E 'U 'B #:shift 9) (E 'B 'U #:shift 9)
        (Draw (:math 160 26 $Top #:w 20)
              (:math 81 88 $cong #:w 20)
              (:math 214 88 $F #:w 20)
              (:math 241 88 $dashv #:w 20)
              (:math 160 151 $bot #:w 20))))
   ((proof #:n "概要")
    "函子" (&: $F (&-> $BiUlt $Sc)) "定义如下. 一个空间" (&in (tu0 $X $d) $BiUlt)
    "产生一族带索引的等价关系, 由" (&<=> (: $x (_ $= $n) $x^) (&<= (appl $d $x $x^) (^ $2 (&- $n))))
    "给出, 它可以被看作一个预层: 在索引" $n "处, 它是商" (: $X $slash (@ (_ $= $n)))
    ", 例如参见 " (Cites "10") ". 可以检验" $F "事实上映入" $tS ", 并且" $F
    "有一个映入" $BiCBUlt
    "的右伴随. 这个右伴随把一个可变集合映到该可变集合族的极限上的一个度量空间; "
    "这个度量表达极限中的元素在多大层次上一致. 从" $BiUlt "到" $BiCBUlt
    "的左伴随由Cauchy完备化给出.")
   ((Proposition #:id "e-5.2")
    $BiCBUlt "中的一个态射在度量意义下是压缩的, 当且仅当它在" $Sc "的内部意义下是压缩的.")
   (P $Sc "上的later算子对应于超度量空间中乘以" $half ", 空空间除外. 具体地说, 对于所有非空的"
      $X ", " (app $F (: $half $X)) "同构于" (app $Later:id (: $F $X))
      ". 对于超度量空间, 守卫递归domain方程解的存在性的表述必须把空空间作为特殊情形来考虑. "
      "而在" $Sc "中, 我们不必这样做, 因为" $Later:id "在空集上表现得比" $half "更好.")
   ))
