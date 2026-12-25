#lang racket
(provide domain_theory_p8)
(require SMathML "domain_theory_defs.rkt")
;local notation for chapter 6
(define (Comp . x*) (apply &compose x*))
(define (Ov x) (Mover x $OverBar))
(define (Alg x) (Munder x $UnderBar))
(define $E. $E:script)
(define (TS X) (app (_ $T Σ) X))
(define $FB (Mi "FB" #:attr* '((mathvariant "italic"))))
(define $ext (Sf "ext"))
(define (Ext g) (app $ext g))
(define $sqsim (Munder (Mo "&sqsube;") (Mo "&sim;" #:attr* '((stretchy "false")))))
(define $prec (Mo "&prec;"))
(define $precs (Msup (Mo "&prec;") (Mi "s")))
(define $approx (Mo "&approx;"))
(define $sqsim:id (Mi "&sqsube;"))
(define-infix*
  (&sqsim $sqsim)
  (&prec $prec)
  (&precs $precs)
  (&approx $approx))
(define $slash (Mo "/" #:attr* '((lspace "0") (rspace "0"))))
(define (Sb b a) (: b $slash a))
(define (Subst t . ba*) (: t (apply li0 ba*)))
(define (KK D) (app (Sf "K") D))
(define $uplus (Mo "&uplus;"))
(define-infix* (&uplus $uplus))
(define (PP X D) (app (^ (Sf "P") X) D))
(define (Bot C) (_ (Cat C) (: $bot (Mo "!"))))
(define (Pf B) (app (_ $PPP $f) B))
(define (Cx M) (app (Sf "Cx") M))
(define (PCxf B) (app (_ $PPP (: (Sf "Cx") $cm $f)) B))
(define $R:sf (Sf "R"))
(define (EM r) (Msub r (Mi "EM")))
(define $llEM (EM $wb))
(define $sqsubeEM (EM $sqsube))
(define $=EM (EM $=))
(define-infix* (&llEM $llEM) (&sqsubeEM $sqsubeEM) (&=EM $=EM))
(define (Cls t) (bra0 t))
(define (Sub_ r x) (Msub r (Mi x)))
(define (PLf B) (app (_ $PPP (: (Mi "L") $cm $f)) B))
(define (PUf B) (app (_ $PPP (: (Mi "U") $cm $f)) B))
(define (Cl A) (app (Sf "Cl") A))
(define $id (Sf "id"))
(define (Lens D) (app (Sf "Lens") D))
(define $sqsubeTEM (Msub $sqsube (Mi "TEM")))
(define (Hp x) (^ x (Mi "H")))
(define (Sp x) (^ x (Mi "S")))
(define (CatSE C) (appl (Cat C) Σ $E.))
(define (Seq f . x*) (apply appl f x*))
;(CalcR (list lhs rel rhs) (list #f rel rhs) ...)
(define (CalcR . row*)
  (apply Tab #:attr* '((columnspacing "0.3em")) "right center left"
         (map (lambda (r) (list (or (car r) "") (cadr r) (caddr r))) row*)))
(define (Rul label . x*) (apply Li (B label) " " x*))
;the adjunction picture of 6.1.2
(define adjunction-6.1.2
  (CD 560 150
      `((D . ,(N 130 25 $D)) (FD . ,(N 250 25 (app $F $D) #:w 40))
        (A . ,(N 250 125 $A))
        (FD2 . ,(N 380 25 (Alg (app $F $D)) #:w 40))
        (A2 . ,(N 380 125 (Alg $A))))
      (E 'D 'FD $eta) (E 'D 'A $g #:side 1) (E 'FD 'A (Ext $g) #:side -1 #:lw 60 #:d 28)
      (E 'FD2 'A2 (: $exist $! (Ext $g)) #:side -1 #:lw 80 #:d 34)
      (Draw (:seg 315 10 315 140 #:dashed? #t)
            (:math 40 75 #:w 70 (Cat "CONT"))
            (:math 490 75 #:w 100 (CatSE "CONT")))))
(define square-6.1.7
  (CD 220 150
      `((D . ,(N 50 25 $D)) (FD . ,(N 170 25 (app $F $D) #:w 40))
        (E . ,(N 50 125 $E)) (FE . ,(N 170 125 (app $F $E) #:w 40)))
      (E 'D 'FD (_ $eta $D)) (E 'D 'E $g #:side 1) (E 'FD 'FE (app $F $g) #:d 22)
      (E 'E 'FE (_ $eta $E))))
;figure 13
(define fig-13
  (Hasse 280 200
         '((177 175 128 125) (177 175 223 125) (128 125 105 102) (105 102 82 79)
           (82 79 128 32) (105 102 176 32) (128 125 223 32)
           (223 125 128 32) (223 125 176 32) (223 125 223 32))
         '((177 175) (128 125) (223 125) (105 102) (82 79)
           (128 32) (176 32) (223 32) (34 32))
         (:math 58 55 $..d)
         (:math 95 32 $..h)
         (:math 18 32 $c)
         (:math 64 79 $c_3) (:math 87 105 $c_2) (:math 110 130 $c_1)
         (:math 128 15 $a_3) (:math 176 15 $a_2) (:math 223 15 $a_1)
         (:math 241 125 $a) (:math 193 182 $bot)))
;figure 14, coordinates measured at 400 dpi and scaled by 0.4
(define (f14 x y) (list (* 0.4 x) (- (* 0.4 y) 20)))
(define fig-14
  (let* ((B1 (f14 363 118)) (B2 (f14 441 118)) (W (f14 520 118))
         (LB (f14 127 275)) (LW (f14 283 275)) (RB (f14 598 275)) (RW (f14 756 275))
         (Ba (f14 363 433)) (Wb (f14 520 433))
         (edge (lambda (p q) (:seg (car p) (cadr p) (car q) (cadr q))))
         (box (lambda (x0 y0) (let ((p (f14 x0 y0))) (:rect (car p) (cadr p) (* 0.4 252) (* 0.4 93) #:rx 18)))))
    (apply diagram 340 180
           (append
            (list (box 316 72) (box 80 229) (box 552 229) (box 316 386))
            (map (lambda (e) (edge (car e) (cadr e)))
                 (list (list LB B1) (list LW B1) (list LW B2) (list LW W) (list B1 RW) (list B2 RW)
                       (list W RW) (list B2 RB) (list LB Ba) (list LB Wb) (list LW Wb)
                       (list RB Ba) (list RB Wb) (list RW Wb)))
            (map (lambda (p) (:dot (car p) (cadr p) #:r 3.5)) (list B1 B2 LB RB Ba))
            (map (lambda (p) (:node (car p) (cadr p) #:r 3.5)) (list W LW RW Wb))
            (list (:math (* 0.4 425) (- (* 0.4 433) 20) $a))))))
(define part-6.1a
  (list
   (H2. "等式理论" #:id "sec-6")
   (P "在上一章中, 我们看到了如何在domain上构建初始代数. 一个自然的问题是, 我们是否也能容纳等式, "
      "即关于等式理论构造自由代数. 在泛代数中, 这是通过把初始代数或项代数对定义等式所生成的同余关系"
      "取商来完成的, 我们将会看到, 对于domain我们也可以用类似的方式进行. 在这一方法中, 基将扮演重要的角色.")
   (P "上一章的技术, 即在一个迭代过程中生成所需的代数, 在这里不再适用. 这一断言的形式证明可以在 "
      "[AT89] 的第III.3节中找到, 但是这个结果是相当直觉的: 回忆一下, 一个" $F "-代数"
      (&: $alpha (&-> (app $F $A) $A)) "通过给出关于" $A "上基本运算的信息来编码" $A
      "上的代数结构, 其中" (app $F $A) "是每个基本运算的输入domain之和. 称一个等式是" (Em "平坦的")
      ", 如果被等同的每一个项都恰好包含一个运算符号. 例如, 一个二元运算的交换性由一个平坦等式表达, "
      "而结合性则不是. 平坦等式可以被纳入" $F "-代数的概念之中, 办法是把两个运算在其上相等的输入在"
      (app $F $A) "中只包含一次. 对于非平坦的等式, 这样的技巧是行不通的. 我们需要的不仅仅是基本运算, "
      "而是对" $A "上所有项运算的描述. 在这种情况下, " (app $F $A) "就必须是" $A
      "上的自由代数, 而这正是我们想要构造的对象!")
   (P "因此, " $F "-代数并不是对等式理论建模的合适的范畴概念. 正确的形式化应当是单子和Eilenberg-Moore代数.")
   (P "我们将在本章的第一节中证明dcpo和连续domain上自由代数的存在性. 对于前者, 我们使用伴随函子定理 "
      "(例如见 [Poi92]); 对于后者, 我们把自由代数的基构造为项代数的一个商.")
   (P "在研究非确定性语言时, 语义中会出现等式理论. 它们通常包含一个交换, 结合且幂等的二元运算, "
      "代表一个程序可能选取的两个分支的并. 相关的代数以" (Q "幂domain")
      "之名为人所知, 它们一直是细致研究的对象. 我们将在第二节中介绍它们的一些理论.")
   (H3. "一般技术" #:id "sec-6.1")
   (H4* "自由dcpo代数" #:id "sec-6.1.1")
   (P "让我们回忆一下泛代数的基本概念, 以便确定本章的记号. 一个" (B "签名")
      (&= Σ (tupa0 Ω $alpha)) "由一个运算符号的集合" Ω "以及一个映射" (&: $alpha (&-> Ω $NN))
      "组成, 后者给每个运算符号指派一个 (有穷的) 元数. 一个" (B (: Σ "-代数"))
      (&= (Alg $A) (tupa0 $A $I)) "由一个载体集" $A "和运算符号的一个解释" $I
      "给出, 意思是对于" (&in $f Ω) ", " (app $I $f) "是从" (^ $A (app $alpha $f)) "到" $A
      "的一个映射. 我们也写作" (_ $f $A) "甚至" $f "来表示被解释的运算符号, 并说" $A "上的运算" $f
      ". 两个" Σ "-代数" (Alg $A) "和" (Alg $B) "之间的一个" (B "同态") "是一个与运算交换的映射"
      (&: $h (&-> $A $B)) ":"
      (MB (: $forall (&in $f Ω) $. $quad
             (&= (app $h (appl (_ $f $A) $a_1 $..h (_ $a (app $alpha $f))))
                 (appl (_ $f $B) (app $h $a_1) $..h (app $h (_ $a (app $alpha $f))))))))
   (P "我们把集合" $X "上关于签名" Σ "的项代数记作" (Alg (TS $X)) ". 它具有这样的泛性质: 从" $X
      "到" $A "的每个映射 (其中" (&= (Alg $A) (tupa0 $A $I)) "是一个" Σ
      "-代数) 都可以唯一地扩张为一个同态" (&: (Ov $h) (&-> (Alg (TS $X)) (Alg $A)))
      ". 令" $V "是一个固定的可数集合, 我们把它的元素称为" (Q "变量") ". " (TS $V)
      "的元素对被用来编码等式. 称一个等式" (&= $tau_1 $tau_2) "在一个代数"
      (&= (Alg $A) (tupa0 $A $I)) "中成立, 如果对于每个映射" (&: $h (&-> $V $A)) "我们都有"
      (&= (app (Ov $h) $tau_1) (app (Ov $h) $tau_2)) ". 序对"
      (tupa0 (app (Ov $h) $tau_1) (app (Ov $h) $tau_2)) "也被称为等式" (&= $tau_1 $tau_2)
      "的一个实例. 由一个集合" (&sube $E. (&c* (TS $V) (TS $V)))
      "中的每个等式都在其中成立的" Σ "-代数构成的类记作" (CatSE "Set") ".")
   (P "这里我们感兴趣的是" (Em "dcpo代数") ", 其特征性质是载体集配备了一个序关系使之成为一个dcpo, "
      "并且每个运算都是Scott连续的. 自然地, 我们也要求同态是Scott连续的. 由于有了序, "
      "我们也可以纳入不等式. 所以从现在起, 我们让一个序对"
      (&in (tupa0 $tau_1 $tau_2) (&sube $E. (&c* (TS $V) (TS $V))))
      "代表不等式" (&sqsube $tau_1 $tau_2) ". 我们使用记号" (CatSE "DCPO")
      "来表示签名" Σ "上满足" $E. "中不等式的所有dcpo代数构成的类. 对于它们我们有:")
   ((Proposition #:id "e-6.1.1")
    "对于每个签名" Σ "和每个不等式的集合" $E. ", 类" (CatSE "DCPO")
    "连同Scott连续同态构成一个完备范畴.")
   ((proof)
    "不难验证" (CatSE "DCPO") "在积和等化子下封闭, 二者都像通常情形那样定义.")
   (P "这就证明了我们拥有伴随函子定理的一个要素, 即一个完备范畴" (CatSE "DCPO")
      "以及一个保持所有极限的 (遗忘) 函子" (&: $U (&-> (CatSE "DCPO") (Cat "DCPO")))
      ". 另一个要素是所谓的解集条件. 对于这一设定, 它说的是每个dcpo只能生成集合那么多个互不同构的dcpo代数. "
      "情况确实如此: 给定一个dcpo" $D "和一个连续映射" (&: $i (&-> $D $A)) ", 其中" $A
      "是一个dcpo代数" (Alg $A) "的载体集, 我们分两个阶段来构造由" (app $i $D) "生成的" (Alg $A)
      "的dcpo子代数. 在第一阶段, 我们令" $S "是由" (app $i $D) "生成的" (Alg $A)
      "的 (通常的) 子代数. 它的基数以一个依赖于" $D "和" Ω "的基数的表达式为界. 然后我们向" $S
      "中添加定向子集的所有上确界, 直到得到dcpo" $A "的一个子dcpo" (Ov $S) ". 因为我们要求了" $A
      "上的运算是Scott连续的, " (Ov $S) "仍然是一个子代数. 这个论证中的关键一步是, " (Ov $S)
      "的基数以" (^ $2 (&abs $S)) "为界, 正如我们在" (Ref "e-2.3.9") "(34)中要求你证明的那样. 总之, 给定" Σ
      ", " (Ov $S) "的基数有一个依赖于" (&abs $D) "的界, 因此只有一集不同的dcpo代数的余地. 于是我们证明了:")
   ((Theorem #:id "e-6.1.2")
    "对于每个签名" Σ "和每个不等式的集合" $E. ", 遗忘函子" (&: $U (&-> (CatSE "DCPO") (Cat "DCPO")))
    "有一个左伴随."
    (P "等价地: 对于每个dcpo" $D ", " $D "上关于" Σ "和" $E. "的自由dcpo代数存在."))
   (P "这一小节的技术相当稳健, 在 [Nel81] 中它被用来证明在比定向完备性更一般的收敛概念下自由代数的存在性. "
      "然而, 这不是我们感兴趣的方向, 我们现在转向连续domain.")
   (H4* "自由连续domain代数" #:id "sec-6.1.2")
   (P "我们迄今为止遇到的由被逼近的dcpo, 或者说domain, 构成的范畴都不是完备的. 无穷积和等化子都可能不存在. "
      "因此我们不能依赖伴随函子定理. 虽然这会导致一个更技术性的证明, 但是也会有一个明显的好处: "
      "我们将获得关于所构造的自由代数之基的明确信息, 这可能帮助我们找到其他的描述. 对于dcpo的情形, "
      "这样的具体表示相当复杂, 见 [Nel81, ANR82].")
   (P "我们把载体构成连续domain的dcpo代数的范畴记作" (CatSE "CONT") ", 并称之为 (连续) "
      (Em "domain代数") ". 同样有显然的遗忘函子" (&: $U (&-> (CatSE "CONT") (Cat "CONT")))
      ". 为了让记号易于掌控, 我们将尽量不提及" $U ", 特别地, 在对象上我们将用" $A "表示"
      (app $U (Alg $A)) ", 在态射上不区分" $h "和" (app $U $h) ". 让我们写下我们的证明将要依据的伴随性条件:"
      adjunction-6.1.2)
   (P "用文字来说: 假设签名" Σ "和不等式的集合" $E. "已经固定. 那么给定一个连续domain" $D
      ", 我们必须构造一个dcpo代数" (Alg (app $F $D)) ", 其载体集" (app $F $D)
      "是一个连续domain, 以及一个Scott连续函数" (&: $eta (&-> $D (app $F $D))) ", 使得"
      (Alg (app $F $D)) "满足" $E. "中的不等式, 并且对于任何这样的domain代数" (Alg $A)
      "和Scott连续映射" (&: $g (&-> $D $A)) ", 都有唯一的Scott连续同态"
      (&: (Ext $g) (&-> (Alg (app $F $D)) (Alg $A))) "使得" (&= (Comp (Ext $g) $eta) $g)
      ". (把这与" (Ref "e-3.1.9") "作比较可能会有所启发.)")
   (P (B "补注: ") "事实上, 下面所证明的是, 自由" (Em "domain") "代数对于所有的" (Em "dcpo")
      "代数也是自由的, 换言之, " (Cat "CONT") "与" (CatSE "CONT")
      "之间的伴随 (在同构的意义下) 是" (Ref "e-6.1.2") "中建立的" (Cat "DCPO") "与" (CatSE "DCPO")
      "之间的伴随的限制.")
   (P "解决这个问题的想法是显式地用基来工作 (参见" (Ref "sec-2.2.6") "). 所以假设我们已经为连续domain" $D
      "固定了一个基" (tupa0 $B $ll:id) ". 我们将为所需的自由domain代数" (Alg (app $F $D))
      "构造一个抽象基" (tupa0 $FB (Mi "&prec;")) ". 底层集合" $FB "由" $B "上所有项的集合"
      (TS $B) "给出. 在" $FB "上我们有两个自然的序关系. 第一个记作" $sqsim
      ", 它由定义性的不等式集合" $E. "诱导. 我们可以用一个演绎系统的形式给出精确的定义:")
   (P "公理:"
      (Ul (Rul "(A1)" (&sqsim $t $t) "对于所有的" (&in $t $FB) ".")
          (Rul "(A2)" (&sqsim $s $t) ", 如果这是" $E. "中某个不等式的一个实例.")))
   (P "规则:"
      (Ul (Rul "(R1)" "如果" (&in $f Ω) "是一个" $n "元函数符号, 并且"
               (&cm (&sqsim $s_1 $t_1) $..h (&sqsim $s_n $t_n)) ", 那么"
               (&sqsim (Seq $f $s_1 $..h $s_n) (Seq $f $t_1 $..h $t_n)) ".")
          (Rul "(R2)" "如果" (&sqsim $s $t) "并且" (&sqsim $t $u) ", 那么" (&sqsim $s $u) ".")))
   (P "关系" $sqsim "是 [Sto88] 的术语中的" (Q "最小可代换预序")
      ". 它是同余关系概念向预序情形的显然推广, 事实上, " (tupa0 $FB (Munder $sqsube:id (Mo "&sim;")))
      "是" $B "上的自由预序代数. 相关的等价关系我们记作" $approx ". 商集" (_ $FB $approx)
      "由" $sqsim "排序, 它是" $B "上的自由有序代数.")
   (P "现在让我们转向" $FB "上的第二个关系, 即由" $B "上的近似序产生的那个关系. 我们令"
      (&precs $t $t^) ", 如果" $t "和" $t^ "具有相同的结构, 并且对应的常量由" $wb
      "相关联. 形式上, " $precs "由如下演绎系统给出:")
   (P "公理:"
      (Ul (Rul "(A)" (&precs $a $b) ", 如果在" $B "中" (&ll $a $b) ".")))
   (P "规则:"
      (Ul (Rul "(R)" "如果" (&in $f Ω) "是一个" $n "元函数符号, 并且"
               (&cm (&precs $s_1 $t_1) $..h (&precs $s_n $t_n)) ", 那么"
               (&precs (Seq $f $s_1 $..h $s_n) (Seq $f $t_1 $..h $t_n)) ".")))
   (P "我们的第一个观察是, " $precs "满足插值公理:")
   ((Proposition #:id "e-6.1.3")
    (tupa0 $FB $precs) "是一个抽象基.")
   ((proof)
    "由于" $precs "只关联具有相同结构的项, 它是一个传递关系这一点相当显然. 对于插值公理, 假设对于一个有穷集合"
    (&sube $M $FB) "的所有元素" $s ", " (&precs $s $t) "都成立. 对于常量" $a "在" $t
    "中的每一次出现, 令" $M_a "是在项" (&in $s $M) "中出现在同一位置的常量构成的集合. 由于" $M_a
    "是有穷的, 并且根据" $precs "的定义" (&ll $M_a $a) "成立, 我们可以找到介于" $M_a "和" $a
    "之间的插值元素" $a^ ". 令" $t^ "是把所有常量替换为相应插值元素后所得的项. 这是一个在关系" $precs
    "中介于" $M "和" $t "之间进行插值的项.")
   (P "现在的问题是如何把" $sqsim "和" $precs "结合起来. 我们以" (Ref "e-2.2.2") "(2)为指导. 如果不等式告诉我们"
      $t_1 "应当位于" $s_1 "之下, 并且" $s_2 "应当位于" $t_2 "之下, 而且" $s_1 "逼近" $s_2
      ", 那么就应当有" $t_1 "逼近" $t_2 ". 因此我们把" $FB "上的近似序" $prec "定义为"
      (Comp $sqsim $precs $sqsim) "的传递闭包. 下面这些多少有些技术性的性质将在自由代数定理中发挥作用:")
   ((Proposition #:id "e-6.1.4")
    (Ol (Li (Comp $precs $sqsim) "包含于" (Comp $precs $sqsim $precs) ".")
        (Li "对于每对" (&in (&<= $n $m) $NN) ", 我们有"
            (&sube (^ (@ (Comp $sqsim $precs $sqsim)) $n) (^ (@ (Comp $sqsim $precs $sqsim)) $m)) ".")))
   ((proof)
    "(1) 假设" (&precs $s (&sqsim $t $u)) ". 令" (&sube $C $B) "是在" (&sqsim $t $u)
    "的推导中出现的所有常量的集合. 对于每个" (&in $c $C) ", 令" $M_c "是在" $s "中出现在与" $c "在"
    $t "中出现的位置相同之处的常量构成的集合. 当然, " $c "可能根本不在" $t "中出现; 在这种情况下" $M_c
    "将是空的. 如果它出现了若干次, 那么" $M_c "可以包含不止一个元素. 无论如何, " $M_c "是有穷的并且"
    (&ll $M_c $c) "成立. 令" $c^ "是介于" $M_c "和" $c "之间的一个插值元素. 现在我们把" (&sqsim $t $u)
    "的推导中的每个常量" $c "替换为相应的常量" $c^ ", 就得到了公式" (&sqsim $t^ $u^)
    "的一个有效推导. (关键在于, 一个不等式的实例被变换成了同一个不等式的实例.) 由构造可以直接看出"
    (&precs $s (&sqsim $t^ (&precs $u^ $u))) "成立."
    (P "(2) 利用 (1) 以及" $sqsim "的自反性, 我们得到"
       (MB (&sube (Comp $sqsim $precs $sqsim)
                  (Comp $sqsim (@ (Comp $precs $sqsim $precs)))
                  (Comp $sqsim $precs $sqsim $sqsim $precs $sqsim))
           "."))
    "一般情形由归纳法得出.")
   ((Lemma #:id "e-6.1.5")
    (tupa0 $FB (Mi "&prec;")) "是一个抽象基.")
   ((proof)
    "传递性是内建的, 所以只剩下考察插值公理. 对于一个有穷集合" $M ", 令" (&prec $M $t)
    ". 由" $prec "的定义, 对于每个" (&in $s $M) ", 我们得到一个项的序列"
    (&sqsim $s (&precs (^ $s $1) (&sqsim (^ $s $2) (: $..h (&sqsim "" (&precs (^ $s (&- (app $n $s) $1)) (&sqsim (^ $s (app $n $s)) $t)))))))
    ". 正如我们在前一个命题中所证明的, 最后两步可以替换为"
    (&precs (^ $s (&- (app $n $s) $1)) (&sqsim (^ $s $prime) (&precs (^ $s (Mo "&Prime;")) $t)))
    ". 所有" (^ $s (Mo "&Prime;")) "构成的集合是有穷的, 根据" (Ref "e-6.1.3")
    ", 我们可以在它和" $t "之间找到一个插值项" $t^ ". 由于" $sqsim "的自反性, 我们有"
    (&prec $M $t^ $t) ".")
   (P "所以我们可以取" (tupa0 $FB (Mi "&prec;")) "的理想完备化作为" $D
      "上自由代数的载体集, 并且由" (Ref "e-2.2.22") "我们知道这是一个连续domain. " (Ref "sec-2.2.6") "的技术也帮助我们补上其余部分. "
      (app $F $D) "上的运算是逐点定义的: 如果" (&cm $A_1 $..h $A_n) "是理想, 并且" (&in $f Ω)
      "是一个" $n "元函数符号, 那么我们令" (appl (_ $f (app $F $D)) $A_1 $..h $A_n) "是由"
      (setI (Seq $f $t_1 $..h $t_n) (&cm (&in $t_1 $A_1) $..h (&in $t_n $A_n)))
      "生成的理想. 我们需要知道这个集合是定向的. 如果" $FB "上的运算关于" $prec
      "是单调的, 这就会得出. 所以假设给定一个运算符号" (&in $f Ω) "以及序对"
      (&cm (&prec $s_1 $t_1) $..h (&prec $s_n $t_n)) ". 根据定义, 每个序对都转化为一个序列"
      (&sqsim $s_i (&precs (_^ $s $i $1) (&sqsim (_^ $s $i $2) (: $..h (&precs "" (&sqsim (_^ $s $i (app $m $i)) $t_i))))))
      ". 现在我们利用" (Ref "e-6.1.4") "(2) 把所有这些序列延长到相同的长度" $m
      ". 然后我们就可以一步一步地应用" $f ", 交替使用规则 (R1) 和 (R):"
      (MB (Tab "right center left"
               (list (&sqsim (Seq $f $s_1 $..h $s_n) (Seq $f (_^ $s $1 $1) $..h (_^ $s $n $1)))
                     $precs (&sqsim (Seq $f (_^ $s $1 $2) $..h (_^ $s $n $2)) $..h))
               (list $..h $precs (: (&sqsim (Seq $f (_^ $s $1 $m) $..h (_^ $s $n $m)) (Seq $f $t_1 $..h $t_n)) ".")))))
   (P "利用" (Ref "e-2.2.24") "之后的说明, 我们推出以这种方式定义的运算" (_ $f (app $F $D))
      "是Scott连续函数. 于是" (Alg (app $F $D)) "是一个连续domain代数. 生成domain" $D
      "通过" $B "到" $FB "的单调包含的扩张" $eta "嵌入到" (app $F $D) "之中.")
   ((Theorem #:id "e-6.1.6")
    (Alg (app $F $D)) "是一个连续domain代数, 并且是" $D "上关于" Σ "和" $E.
    "的自由连续dcpo代数.")
   ((proof)
    "我们已经知道了第一部分. 对于第二部分, 我们必须证明" (Alg (app $F $D)) "满足" $E.
    "中的不等式, 并且它关于" (CatSE "DCPO") "中的所有对象具有泛性质."
    (P "对于不等式, 令" (&in (tupa0 $tau_1 $tau_2) $E.) "并且令" (&: $h (&-> $V (app $F $D)))
       "是一个映射. 它给每个变量指派" $FB "中的一个理想. 我们必须证明" (app (Ov $h) $tau_1) "是"
       (app (Ov $h) $tau_2) "的子集. 正如我们刚刚看到的, 理想" (app (Ov $h) $tau_1)
       "由形如" (app (Ov $k) $tau_1) "的项生成, 其中" $k "是一个从" $V "到" $FB
       "的映射, 使得对于每个变量" (&in $x $V) "有" (&in (app $k $x) (app $h $x))
       ". 所以假设对于这样一个" $k "有" (&prec $s (app (Ov $k) $tau_1)) ". 那么"
       (&sqsim (app (Ov $k) $tau_1) (app (Ov $k) $tau_2)) "是项代数"
       (&= (Alg $FB) (Alg (TS $B))) "中该不等式的一个实例, 于是我们知道"
       (&prec $s (app (Ov $k) $tau_2)) "也成立. 项" (app (Ov $k) $tau_2) "属于"
       (app (Ov $h) $tau_2) ", 这同样是因为" (Alg (app $F $D)) "上的运算是逐点定义的. 所以如所愿, "
       (&in $s (app (Ov $h) $tau_2)) ".")
    (P "为了建立泛性质, 假设给定了一个连续映射" (&: $g (&-> $D $A)) ", 其中" (Alg $A) "是一个满足"
       $E. "中不等式的dcpo代数. " $g "在集合" (&sube $B $D) "上的限制有一个到预序代数"
       (tupa0 $FB (Munder $sqsube:id (Mo "&sim;"))) "的唯一单调扩张" (Ov $g) ". 我们想要证明" (Ov $g)
       "也保持" $precs ". 对于公理" (&precs $a $b) ", 这一点是清楚的, 因为" $g "在"
       (tupa0 $B $ll:id) "上是单调的. 对于规则 (R), 我们利用" (Ov $g) "是一个同态并且" (Alg $A)
       "上的运算是单调的:"
       (MB (CalcR (list (app (Ov $g) (Seq $f $s_1 $..h $s_n)) $=
                        (appl (_ $f $A) (app (Ov $g) $s_1) $..h (app (Ov $g) $s_n)))
                  (list #f $sqsube (appl (_ $f $A) (app (Ov $g) $t_1) $..h (app (Ov $g) $t_n)))
                  (list #f $= (: (app (Ov $g) (Seq $f $t_1 $..h $t_n)) ".")))))
    (P "合起来, 这说明" (Ov $g) "把" $FB "上的近似序" $prec "转化为" $A "上的" $sqsube
       ", 因此它可以被扩张为理想完备化" (app $F $D) "上的一个同态" (Ext $g) ". " (Ext $g)
       "的唯一性是显然的. 我们需要证明的是, " (Ext $g) "限制到" $B "上等于" $g
       ", 因为" (Ref "e-2.2.24") "给出的不是一个扩张, 而只是一个最佳近似. 尽管如此, 我们在这里仍能证明这一点, 因为" $g
       "来自" $D "上一个连续映射的限制. " $D "的一个元素" $d "在" (app $F $D) "中表示为理想"
       (app $eta $d) ", 由于我们第二个演绎系统的公理, 它至少包含" (&= $B_d (&cap $B (WDown $d)))
       "的全部. 所以我们有: "
       (&= (app (Ext $g) (app $eta $d))
           (&sqsupe (DJoin (app (Ov $g) (app $eta $d)))
                    (&= (DJoin (app (Ov $g) $B_d)) (DJoin (app $g $B_d)) (app $g $d))))
       "."))
   ))
(define part-6.1b
  (list
   ((Theorem #:id "e-6.1.7")
    "对于任何签名" Σ "和不等式的集合" $E. ", 遗忘函子" (&: $U (&-> (CatSE "CONT") (Cat "CONT")))
    "有一个左伴随" $F ". 它分别等价于" (Ref "e-6.1.2") "中的左伴随向" (Cat "CONT") "和" (CatSE "CONT")
    "的限制和余限制."
    (P "换言之: 自由连续domain代数存在, 并且它们关于dcpo代数也是自由的."))
   (P "左伴随函子在态射上的作用是这样得到的: 给一个连续函数" (&: $g (&-> $D $E)) "指派扩张"
      (Comp (_ $eta $E) $g) "的那个同态."
      square-6.1.7)
   (P "我们想要证明" $F "是局部连续的 (" (Ref "e-5.2.3") "). 为此, 让我们首先看一看从映射到其扩张的过渡.")
   ((Proposition #:id "e-6.1.8")
    "指派" (&\|-> $g (Ext $g)) ", 作为从" (Fun $D $A) "到" (Fun (app $F $D) $A)
    "的映射, 是Scott连续的.")
   ((proof)
    "根据" (Ref "e-2.2.25") ", 只需对" $g "在" $D "的基" $B "上的限制证明这一点就够了. 令" $G
    "是一族从" $B "到" $A "的定向的单调映射, 并令" (&in $t $FB) "是一个其中出现常量"
    (&in (&cm $a_1 $..h $a_n) $B) "的项. 我们计算:"
    (MB (Calc (list (app (Ov (DJoin $G)) $t)
                    (Subst $t (Sb (app (DJoin $G) $a_1) $a_1) $..h (Sb (app (DJoin $G) $a_n) $a_n)))
              (list #f (DJoin (&in $g $G) (Subst $t (Sb (app $g $a_1) $a_1) $..h (Sb (app $g $a_n) $a_n))))
              (list #f (: (DJoin (&in $g $G) (app (Ov $g) $t)) ","))))
    "其中我们用" (Subst $t (Sb $b_1 $a_1) $..h (Sb $b_n $a_n)) "表示把" $a_i "的每次出现都替换为"
    $b_i "所得的项. 先限制, 再同态扩张, 再扩张到理想完备化, 给出了一个连续函数的序列"
    (&-> (Fun $D $A) (MFun $B $A) (MFun $FB $A) (Fun (app $F $D) $A)) ", 它等于" $ext ".")
   (P "笛卡尔闭范畴可以看作是Hom函子可以被内化的范畴. 前面的命题表述了自由构造的一个类似的封闭性质: "
      "如果自由构造可以被限制到一个笛卡尔闭范畴上, 那么相关的单子以及随之而来的自然变换就可以被内化. "
      "这个概念由Anders Kock引入 [Koc70, Koc72]. 最近通过Eugenio Moggi的工作 [Mog91], 它以"
      (Q "计算单子") "之名引起了很大的兴趣.")
   ((Theorem #:id "e-6.1.9")
    "对于任何签名" Σ "和不等式的集合" $E. ", 复合" (Comp $U $F) "是" (Cat "CONT") "上的一个局部连续函子.")
   ((proof)
    (Comp $U $F) "在态射上的作用是与" (_ $eta $E) "的复合和" $ext "的组合.")
   (P "如果" (&: $e (&-> $D $E)) "是一个嵌入, 那么我们可以相当具体地描述" $F ", 相应地"
      (Comp $U $F) ", 的作用. " (app $F $D) "的一个基元素是某个项" $s "的等价类. 它在" (app $F $e)
      "下的像是项" $s^ "的等价类, 后者是把" $s "中的所有常量替换为它们在" $e "下的像而得到的.")
   (P "如果我们从一个代数domain" $D "出发, 那么我们可以选择紧元的集合" (KK $D) "作为它的基. "
      (KK $D) "上的近似序就是从" $D "继承来的序关系, 特别地, 它是自反的. 由此可知, 在" $FB
      "上构造出的近似序" $prec "也是自反的, 因此" (tupa0 $FB (Mi "&prec;"))
      "的理想完备化是一个代数domain. 这给出了:")
   ((Theorem #:id "e-6.1.10")
    "对于任何签名" Σ "和不等式的集合" $E. ", 从" (CatSE "ALG") "到" (Cat "ALG")
    "的遗忘函子有一个左伴随.")
   (P "最后, 让我们看一看把生成domain" $D "映入自由代数的" $eta
      ", 并研究它何时是单射的问题. 我们所能说的是, 如果单射性不成立, 那么它就完全不成立:")
   ((Proposition #:id "e-6.1.11")
    "对于任何不等式理论, 从一个dcpo" $D "到" $D "上的自由代数" (Alg (app $F $D)) "的典范映射" $eta
    "是反射序的, 当且仅当存在这个理论的一个dcpo代数" (Alg $A) ", 其载体dcpo" $A "是非平凡有序的.")
   ((proof)
    "假设存在一个dcpo代数" (Alg $A) ", 它包含两个元素" (&sqsub $a $b) ". 令" $D "是任意的dcpo, 而"
    (&!sqsube $x $y) "是两个不同的元素. 我们可以定义一个从" $D "到" $A "的连续映射" $g
    ", 通过令"
    (MB (&= (app $g $d) (Choice0 ($a (Txt "若" (&sqsube $d $y) ";"))
                                 ($b (Txt "否则.")))))
    "把" $x "与" $y "分开. 由于" $g "等于" (Comp (Ext $g) $eta) ", 其中" (Ext $g) "是从"
    (Alg (app $F $D)) "到" (Alg $A) "的唯一同态, 不可能有" (&sqsube (app $eta $x) (app $eta $y)) "成立."
    (P "反过来是平凡的, 因为" $eta "必须是单调的."))
   (H4* "最小元和严格代数" #:id "sec-6.1.3")
   (P "我们已经好几次遇到严格函数了. 因此, 在这一背景下也研究自由代数的问题似乎是值得的. "
      "但是一个严格代数应该是什么呢? 关于对这样一个代数上的运算要求什么, 有好几种可能性:"
      (Ol (Li "一个运算作用于若干参数, 其中之一为底时, 返回底.")
          (Li "一个运算作用于恒为底的向量时, 返回底.")
          (Li "一个元数大于0的运算作用于恒为底的向量时, 返回底.")))
   (P "幸运的是, 我们将很快看到, 可以对此不作决定. 我们所需要的只是:")
   ((Definition #:id "e-6.1.12")
    "一个" (B "严格dcpo代数") "是一个载体集包含最小元的dcpo代数. 严格代数之间的一个" (B "严格同态")
    "是一个保持最小元的Scott连续同态.")
   (P "对于有底的dcpo, 自由严格dcpo代数的存在性可以像以前一样通过伴随函子定理来建立. "
      "对于有底的domain, 前一小节的构造可以通过给第一个演绎系统添加一条公理来调整:"
      (Ul (Rul "(A3)" (&sqsim $bot $t) "对于所有的" (&in $t $FB) ".")))
   (P "于是我们有:")
   ((Theorem #:id "e-6.1.13")
    "自由严格dcpo代数和自由严格domain代数存在, 也就是说, 遗忘函子"
    (MB (Tab "right right center left"
             (list "" (appl (Bot "DCPO") Σ $E.) $--> (: (Bot "DCPO") ","))
             (list "" (appl (Bot "CONT") Σ $E.) $--> (: (Bot "CONT") ","))
             (list (Mtext "以及") (appl (Bot "ALG") Σ $E.) $--> (Bot "ALG"))))
    "都有左伴随.")
   (P "让我们回到严格运算的问题. 解决办法是, 我们可以向签名中添加一个零元运算" $0
      ", 并向" $E. "中添加不等式" (&sqsube $0 $x) ", 而不改变自由代数. 由于公理 (A3), 我们有"
      (&sqsim $bot $0) ", 而由于新的不等式, 我们有" (&sqsim $0 $bot)
      ". 因此新的运算必须被解释为底元素. 在签名中显式地拥有底的好处是, 我们现在可以表述关于运算严格性的等式了. "
      "例如, 开头提到的第一种可能性可以通过向" $E. "添加不等式"
      (MB (&sqsube (appl $f $x_1 $..h (_ $x (&- $i $1)) $0 (_ $x (&+ $i $1)) $..h (_ $x (app $alpha $f))) $0))
      "来强制实现, 其中" $f "取遍所有元数为正的运算符号, 而" (&<= $1 $i (app $alpha $f))
      ". 于是相应的自由代数由一般定理得知存在.")
   (P "更成问题的是" (_ (Cat "DCPO") $bot) " (相应地, " (_ (Cat "CONT") $bot) "和"
      (_ (Cat "ALG") $bot) ") 的情形. 生成dcpo中最小元的存在性并不蕴涵自由代数中最小元的存在性 ("
      (Ref "e-6.2.23") "(2)). 没有它, 我们就无法在domain方程中利用局部连续性. 此外, 即使自由代数有最小元, "
      $eta "也未必是严格的 (" (Ref "e-6.2.23") "(3)). 如果我们把注意力限制在" (Ref "sec-4") "中展示的任何一个"
      "笛卡尔闭范畴上, 也会出现同样的现象. 原因在于, 我们要求范畴的对象具有特殊的结构, "
      "但却允许不保持这一结构的态射. 因此, 如果对于某个特定的代数理论, 一般构造可以被限制和余限制到这些子范畴之一, "
      "那总是一个有趣的事实. 如果一般构造不能给出正确的对象, 那么可能就需要一个不同的构造. "
      "Karel Hrbacek针对Plotkin幂domain进行过若干次这样的尝试, 但是只有以改变连续代数之间的态射为代价, "
      "才获得了一个令人满意的解决方案, 见 [Hrb87, Hrb89, Hrb88].")
   (P "从更积极的方面说, 我们可以说:")
   ((Proposition #:id "e-6.1.14")
    "如果自由函子把有穷的有底偏序集映为有穷的有底偏序集, 那么它可以限制和余限制到双有限domain上.")
   ))
(define part-6.2a
  (list
   (H3. "幂domain" #:id "sec-6.2")
   (H4* "凸幂domain或Plotkin幂domain" #:id "sec-6.2.1")
   ((Definition #:id "e-6.2.1")
    (B "凸") "或" (B "Plotkin幂理论") "由一个带有一个二元运算" $uplus "的签名以及如下等式定义:"
    (Ol (Li (&= (&uplus $x $y) (&uplus $y $x)) " (交换性)")
        (Li (&= (&uplus (@ (&uplus $x $y)) $z) (&uplus $x (@ (&uplus $y $z)))) " (结合性)")
        (Li (&= (&uplus $x $x) $x) " (幂等性)"))
    "运算" $uplus "被称为" (B "形式并") "."
    (P "关于这个理论的一个dcpo代数被称为一个" (B "dcpo半格") ". 一个dcpo" $D "上的自由dcpo半格被称为"
       $D "的" (B "Plotkin幂domain") ", 记作" (PP (Mi "P") $D) "."))
   (P "每个半格都可以通过令"
      (MB (: (&<= $x $y) (Side "若") $quad (&= (&uplus $x $y) $y)) ".")
      "而配备一个序. 于是形式并就成为所得有序集中的并. 在一个dcpo半格上, 这个序与domain的序关系不大, "
      "并且不是我们关注的焦点.")
   (P "集合" $X "上的自由半格由" $X "的所有非空有穷子集构成的集合给出, 其中形式并被解释为集合的实际并. "
      "这给出了具有基" $B "的连续domain" $D "上Plotkin幂domain的另一种描述的前一半. 它的基" $FB
      ", 即我们构造为" $B "上项代数的那个东西, 被" $approx "划分为等价类, " $approx "是从" $sqsim
      ", 也就是从定义等式导出的等价关系. 这些等价类与" $B "的有穷子集一一对应. 事实上, 给定" $FB
      "中的一个项, 由于结合性和交换性, 我们可以重新排列它, 并且由于幂等性, 我们可以确保每个常量只出现一次.")
   (P "记得我们把" $FB "上的近似序" $prec "设定为" (Comp $sqsim $precs $sqsim)
      "的传递闭包. 这样我们就确保了" $FB "中的一个理想只包含关于" $approx
      "的完整的等价类. 因此我们可以把" $FB "替换为" $B "的有穷子集构成的集合" (Pf $B)
      ", 其中我们给一个项" (&in $t $FB) "关联上出现在" $t "中的常量构成的集合" (Cls $t) ".")
   (P "现在让我们也把近似序转移到新的基上.")
   ((Definition #:id "e-6.2.2")
    "配备了一个关系" $R:sf "的集合的两个子集" $M "和" $N "处于" (B "Egli-Milner关系")
    "之中, 记作" (: $M (EM $R:sf) $N) ", 如果下面两个条件都满足:"
    (MB (Lines (: $forall (&in $a $M) $quad $exist (&in $b $N) $. $quad (: $a $R:sf $b))
               (: $forall (&in $b $N) $quad $exist (&in $a $M) $. $quad (: $a $R:sf $b ".")))))
   (P "这里我们谈论的是" (tupa0 $B $ll:id) "的有穷子集, 所以我们用" $llEM "表示" $B
      "的有穷子集之间的Egli-Milner关系. 让我们建立" (Pf $B) "上的" $llEM "与" $FB "上的" $prec
      "之间的联系. 首先, 如果" (&precs $s $t) ", 那么根据定义, " $t "中的每个常量都与" $s
      "中一个逼近它的常量相匹配, 反之亦然. 这恰恰就是" (&llEM (Cls $s) (Cls $t))
      "的条件. 由于" $llEM "是传递的, 我们发现一般而言" (&prec $s $t) "蕴涵" (&llEM (Cls $s) (Cls $t))
      ". 反过来, 如果" $B "的两个有穷子集" (&= $M (en0 $a_1 $..h $a_m)) "和"
      (&= $N (en0 $b_1 $..h $b_n)) "由" $llEM "相关联, 那么我们可以构建项" $s "和" $t
      ", 使得" (&= (Cls $s) $M) ", " (&= (Cls $t) $N) ", 并且" (&precs $s $t)
      "成立. 这是按如下方式完成的. 对于每个" (&in $a_i $M) ", 令" (_ $b (app $j $i)) "是" $N
      "中使得" (&ll $a_i (_ $b (app $j $i))) "的一个元素, 而对于每个" (&in $b_j $N) ", 令"
      (_ $a (app $i $j)) "是" $M "中使得" (&ll (_ $a (app $i $j)) $b_j) "的一个元素. 然后我们可以令"
      (MB (Tab "right center left"
               (list (&= $s (@ (&uplus $a_1 $..h $a_m))) $uplus
                     (@ (&uplus (_ $a (app $i $1)) $..h (_ $a (app $i $n)))))
               (list (Txt "以及" (&= $t (@ (&uplus (_ $b (app $j $1)) $..h (_ $b (app $j $m))))))
                     $uplus (: (@ (&uplus $b_1 $..h $b_n)) "."))))
      )
   (P "我们证明了:")
   ((Theorem #:id "e-6.2.3")
    "具有基" (tupa0 $B $ll:id) "的连续domain" $D "的Plotkin幂domain由"
    (tupa0 (Pf $B) $llEM) "的理想完备化给出.")
   (P "这一刻画的一个直接推论是, 有穷的有底偏序集的Plotkin幂domain仍然是有穷且有底的. 根据"
      (Ref "e-6.1.14") ", 双有限domain的Plotkin幂domain仍然是双有限的. 这几乎是我们能得到的最好结果了. "
      "Plotkin幂构造肯定会破坏类格的所有性质, 见" (Ref "e-6.2.23") "(8). 另一方面, 它也不是完全杂乱无章的, "
      "这是指并非每个有穷偏序集都是某个其他偏序集的幂domain的子domain. 这在 [Nüß92] 中得到了证明.")
   (P "从项到有穷集合的过渡大大缩小了幂domain的基的规模. 然而, 仍然有可能得到一个更为精简的表示. "
      "我们只对代数domain介绍这一点. 对于连续domain, 类似的处理是可能的, 但是不那么直觉. "
      "记得代数domain的抽象基是预序集.")
   ((Definition #:id "e-6.2.4")
    "对于预序集" (tupa0 $B $sqsube:id) "的一个子集" $M ", 令其" (B "凸包") (Cx $M) "定义为"
    (MB (setI (&in $a $B) (: $exist (&in (&cm $m $n) $M) $. $quad (&sqsube $m $a $n))) ".")
    "与其凸包重合的集合被称为" (B "凸的") ".")
   (P "下列性质很容易验证:")
   ((Proposition #:id "e-6.2.5")
    "令" (tupa0 $B $sqsube:id) "是一个预序集, 而" (&cm $M $N) "是" $B "的子集."
    (Ol (Li (&= (Cx $M) (&cap (Up $M) (Down $M))) ".")
        (Li (&sube $M (Cx $M)) ".")
        (Li (&= (Cx (Cx $M)) (Cx $M)) ".")
        (Li (&==> (&sube $M $N) (&sube (Cx $M) (Cx $N))) ".")
        (Li (&=EM $M (Cx $M)) ".")
        (Li (&=EM $M $N) "当且仅当" (&= (Cx $M) (Cx $N)) ".")))
   (P (B "补注: ") "在 (5) 和 (6) 中, 我们用记号" (Q $=EM) "作为" (Q (&cap $sqsubeEM (EM $sqsupe)))
      "的缩写; 它不是6.2.2中定义的相等的" (Mi "EM") "版本 (那不过就是幂集上的相等而已).")
   (P "虽然" (tupa0 (Pf (KK $D)) (EM $sqsube:id)) "只是一个预序集, 但前一命题的 (5) 和 (6) "
      "提示了如何把它替换为一个有序集. 把" (KK $D) "的有穷生成的凸子集构成的集合写作" (PCxf (KK $D))
      ", 我们有:")
   ((Proposition #:id "e-6.2.6")
    "代数domain" $D "的Plotkin幂domain同构于" (tupa0 (PCxf (KK $D)) (EM $sqsube:id)) "的理想完备化.")
   (P "这解释了另一个术语" (Q "凸幂domain") ". 我们将在下面的6.2.3中使这一描述更加精确.")
   (P "关于如何在语义中使用Plotkin幂domain的例子, 我们请读者参阅 [HP79, Abr91a].")
   (H4* "单侧幂domain" #:id "sec-6.2.2")
   ((Definition #:id "e-6.2.7")
    "如果给Plotkin幂理论添加不等式"
    (MB (&sqsube $x (&uplus $x $y)))
    "那么我们就得到" (B "Hoare") "或者" (B "下幂理论") ". 这个理论的代数被称为" (B "膨胀半格")
    ". 一个dcpo" $D "上的自由膨胀半格被称为" $D "的" (B "下") "或者" (B "Hoare幂domain") ", 记作"
    (PP (Mi "H") $D) "."
    (P "类似地, 关于不等式"
       (MB (&sqsupe $x (&uplus $x $y)))
       "的术语是" (B "上") "或者" (B "Smyth幂domain") ", " (B "紧缩半格") ", 以及" (PP (Mi "S") $D) "."))
   (P "新不等式的一个推论是, 在Hoare幂理论的情形中, 半格的序与domain的序重合. 对于Smyth幂理论, "
      "半格的序是domain的序的逆. 这迫使这些幂domain具有额外的结构.")
   ((Proposition #:id "e-6.2.8")
    (Ol (Li "任何dcpo的Hoare幂domain都是一个格, 它具有所有非空上确界和有界下确界. 上确界运算由形式并给出.")
        (Li "任何dcpo的Smyth幂domain都具有二元下确界. 它们由形式并给出.")))
   (P "遗憾的是, 二元下确界的存在性并不能迫使一个domain落入" (Ref "sec-4") "的某个笛卡尔闭范畴之中. "
      "我们将在下一小节中再次讨论这个问题.")
   (P "让我们也来研究由连续domain" $D "的一个给定的基" (tupa0 $B $ll:id) "所导出的这些幂domain的基. "
      "发展过程与Plotkin幂理论的情形如出一辙. 由等式诱导的等价关系和新的不等式都没有改变, 所以我们可以再次把"
      $FB "替换为" $B "的有穷子集构成的集合" (Pf $B) ". 区别完全在于" (Pf $B) "上相关的预序.")
   ((Proposition #:id "e-6.2.9")
    "对于一个基" (tupa0 $B $ll:id) "的有穷子集" $M "和" $N ", 在Hoare幂理论的情形中我们有"
    (MB (: (&sqsim $M $N) (Side "当且仅当") $quad (&sube $M (Down $N))))
    "而对于Smyth幂理论我们有"
    (MB (: (&sqsim $M $N) (Side "当且仅当") $quad (&sube $N (Up $M))) "."))
   ))
(define part-6.2b
  (list
   (P "在没有什么困难的情况下, 我们可以得到如下联系"
      (MB (: (: $s (Sub_ $prec "H") $t) (Side "当且仅当") $quad
             (: $forall (&in $a (Cls $s)) $quad $exist (&in $b (Cls $t)) $. $quad (&ll $a $b))))
      "以及"
      (MB (: (: $s (Sub_ $prec "S") $t) (Side "当且仅当") $quad
             (: $forall (&in $b (Cls $t)) $quad $exist (&in $a (Cls $s)) $. $quad (&ll $a $b ".")))))
   (P "所以每个单侧理论都由Egli-Milner序的一半刻画. 把它们写作" (Sub_ $wb "H") "和" (Sub_ $wb "S")
      ", 我们可以表述:")
   ((Theorem #:id "e-6.2.10")
    "令" $D "是一个具有基" (tupa0 $B $ll:id) "的连续domain."
    (Ol (Li $D "的Hoare幂domain同构于" (tupa0 (Pf $B) (Sub_ $wb "H")) "的理想完备化.")
        (Li $D "的Smyth幂domain同构于" (tupa0 (Pf $B) (Sub_ $wb "S")) "的理想完备化.")))
   (P "对于代数domain, 在两种情形中我们都可以把" (Pf $B) "上的预序替换为一个有序集.")
   ((Proposition #:id "e-6.2.11")
    "对于预序集" (tupa0 $B (Mi "&le;")) "的子集" $M "和" $N ", 我们有"
    (Ol (Li (: $M (Sub_ $= "H") (Down $M)) ",")
        (Li (: $M (Sub_ $<= "H") $N) "当且仅当" (&sube (Down $M) (Down $N)) ","))
    "以及"
    (Ol #:attr* '((start "3"))
        (Li (: $M (Sub_ $= "S") (Up $M)) ",")
        (Li (: $M (Sub_ $<= "S") $N) "当且仅当" (&supe (Up $M) (Up $N)) ".")))
   (P "把" $B "的有穷生成的下子集构成的集合写作" (PLf $B) ", 把" $B "的有穷生成的上子集构成的集合写作"
      (PUf $B) ", 我们有:")
   ((Proposition #:id "e-6.2.12")
    "令" $D "是一个代数domain."
    (Ol (Li $D "的Hoare幂domain" (PP (Mi "H") $D) "同构于" (tupa0 (PLf (KK $D)) (Mi "&sube;"))
            "的理想完备化.")
        (Li $D "的Smyth幂domain" (PP (Mi "S") $D) "同构于" (tupa0 (PUf (KK $D)) (Mi "&supe;"))
            "的理想完备化.")))
   (P "由这一描述, 通过" (Ref "e-6.1.14") "我们可以推出双有限domain的Smyth幂domain仍然是双有限的. "
      "由于紧缩半格无论如何都有二元下确界, 我们得出结论: 双有限domain的Smyth幂domain实际上是一个bc-domain. "
      "更一般的陈述见" (Ref "e-6.2.15") ".")
   (H4* "拓扑表示定理" #:id "sec-6.2.3")
   (P "这一小节的目标是把我们迄今为止见过的幂domain直接描述为给定domain的某些子集构成的空间, "
      "而不借助于基和理想完备化. 我们将会看到, 一旦允许自己使用拓扑方法, " (Ref "e-6.2.6") "和"
      (Ref "e-6.2.12") "的刻画就可以很好地推广.")
   ((Theorem #:id "e-6.2.13")
    "连续domain" $D "的Hoare幂domain同构于由" $D "的所有非空Scott闭子集构成的格. 形式并被解释为实际的并.")
   ((proof)
    "令" (tupa0 $B $ll:id) "是" $D "的一个基. 我们与" (Ref "e-6.2.10")
    "的表示建立一个同构. 给定" (PP (Mi "H") $D) "中一个由有穷集合构成的理想" $I ", 我们把它映为"
    (&= (app (Hp $phi) $I) (Cl (Union $I))) ", 即所有这些集合之并的Scott闭包. 反过来, 对于一个非空的Scott闭集"
    $A ", 我们令" (&= (app (Hp $psi) $A) (Pf (&cap (WDown $A) $B))) ", 即由逼近" $A
    "中某个元素的基元素构成的有穷集合的集合. 我们首先验证" (app (Hp $psi) $A) "确实是关于"
    (Sub_ $wb "H") "的一个理想. 它当然是非空的, 因为假设了" $A "包含元素. 给定" (&cap (WDown $A) $B)
    "的两个有穷子集" $M "和" $N ", 我们可以应用插值公理, 得到有穷子集" $M^ "和" $N^ ", 使得"
    (&llEM $M $M^) "并且" (&llEM $N $N^) ". 于是" $M "和" $N "关于" (Sub_ $wb "H") "的一个上界由"
    (&union $M^ $N^) "给出. 同样清楚的是, " (&cap (WDown $A) $B) "的Scott闭包又给出" $A
    ", 因为" $D "的每个元素都是基元素的定向上确界. 因此" (&= (Comp (Hp $phi) (Hp $psi)) $id)
    ". 从一个理想" $I "出发, 我们必须证明可以从" (app (Hp $phi) $I) "得回它. 所以令" (&in $M $I)
    ". 由" $I "的圆性 (见" (Ref "e-2.2.21") "之前的讨论), 存在另一个有穷集合" (&in $M^ $I) "使得"
    (: $M (Sub_ $wb "H") $M^) ". 所以对于每个" (&in $a $M) ", 都有" (&in $b $M^) "使得" (&ll $a $b)
    ". 由于" $I "的所有元素都包含于" (app (Hp $phi) $I) ", 我们有" $a "属于"
    (&cap (WDown (app $phi $I)) $B) ". 反过来, 如果" $a "是" (&cap (WDown (app $phi $I)) $B)
    "的一个元素, 那么" (&cap (WUp $a) (app $phi $I)) "不是空的, 因此必定与" (Union $I) "相交, 因为"
    (&setminus $D (WUp $a)) "是闭的. 于是集合" (en0 $a) "在" (Sub_ $wb "H") "序之下位于" $I
    "的某个元素之下. 这些同构的单调性是平凡的, 于是表示得证."
    (P "形式并作用于两个理想时返回由构成它们的集合之并所组成的理想. 在这个同构之下, "
       "这一运算被转化为闭子集的并."))
   (P "这个定理不仅对连续domain成立, 而且对所有的dcpo甚至所有的" (_ $T $0) "空间都成立. 关于这一点见 [Sch93]. "
      "如果我们向Hoare幂理论添加一个零元运算" $e "以及等式"
      (MB (&= (&uplus $e $x) (&uplus $x $e) $x) ",")
      "那么我们也可以得到由所有闭集构成的完整的完备格. 或者, 我们可以取关于Hoare幂理论的严格自由代数. "
      "如果domain有最小元, 那么这些调整就不是必要的, Hoare幂domain的一个最小元是" (en0 $bot)
      ". 然而, 同态将只保持非空的上确界.")
   (P "Smyth幂domain的刻画建立在" (Ref "sec-4.2.3") "所展开的材料之上. 特别地, 回忆一下, 连续domain中的Scott紧饱和集"
      "有一个由开邻域构成的Scott开滤子, 并且" (_ $sigma $D) "中的每个Scott开滤子都以这种方式产生.")
   ((Theorem #:id "e-6.2.14")
    "连续domain" $D "的Smyth幂domain同构于由" $D "的非空Scott紧饱和子集构成的集合"
    (&setminus (_ $kappa $D) (en0 $empty)) ", 按反向包含排序. 形式并被解释为并.")
   ((proof)
    "令" (tupa0 $B $ll:id) "是" $D "的一个基. 我们证明" (&setminus (_ $kappa $D) (en0 $empty))
    "同构于" (&= (PP (Mi "S") $D) (app $Idl (tupa0 (Pf $B) (Sub_ $wb "S")))) ". 给定一个理想" $I
    ", 我们令" (app (Sp $phi) $I) "为" (Intersect (&in $M $I) (Up $M)) ". 根据" (Ref "e-4.2.14") ", 这构成了一个从"
    (PP (Mi "S") $D) "到" (&setminus (_ $kappa $D) (en0 $empty)) "的单调映射. 在另一个方向上, 我们给一个紧饱和集"
    $A "指派由所有满足" (&sube $A (WUp $M)) "的有穷集合" (&sube $M $B) "构成的集合" (app (Sp $psi) $A)
    ". 为什么这是一个理想呢? 对于" $A "的每个开邻域" $O ", 我们可以找到包含于" $O "中的基元素的一个有穷集合"
    $M ", 使得" (&sube $A (WUp $M)) ", 因为" $A "是紧的, 并且" (&= $O (Union (&in $b (&cap $O $B)) (WUp $b)))
    " (" (Ref "e-2.3.6") "). 于是给定" (app (Sp $psi) $A) "中的两个有穷集合" $M "和" $N
    ", 它们的一个上界就是任何满足" (&sube $A (WUp $P) (&cap (WUp $M) (WUp $N))) "的这种有穷集合" $P
    ". 显然, " (Sp $psi) "是单调的, 因为" (&setminus (_ $kappa $D) (en0 $empty)) "配备的是反向包含."
    (P "让我们证明" (Comp (Sp $psi) (Sp $phi)) "是" (PP (Mi "S") $D) "上的恒等映射. 对于" (&in $M $I)
       ", 令" (&in $M^ $I) "在" (Sub_ $wb "S") "序下位于" $M "之上. 那么"
       (&sube (app (Sp $phi) $I) (Up $M^) (WUp $M)) ", 因此" $M "属于" (app (Comp (Sp $psi) (Sp $phi)) $I)
       ". 反过来, 正如我们在" (Ref "e-4.2.14") "中已经看到的, " (app (Sp $phi) $I) "的每个邻域都包含某个满足"
       (&in $M $I) "的" (Up $M) ". 所以如果" (app (Sp $phi) $I) "包含于" (WUp $N) "中, 其中"
       (&sube $N $B) "是某个有穷集合, 那么在" $I "中存在" $M "和" $M^ ", 使得" (&sube $M (WUp $N))
       "并且" (: $M (Sub_ $wb "S") $M^) ". 因此" (: $N (Sub_ $wb "S") $M^) ", 并且" $N "属于" $I ".")
    (P "复合" (Comp (Sp $phi) (Sp $psi)) "显然是恒等映射, 因为我们刚刚看到, 紧集的每个邻域都包含一个有穷生成的邻域, "
       "并且每个饱和集都是它的邻域之交.")
    (P "关于形式并的断言之所以成立, 是因为在幂集上并与交完全分配:"
       (MB (Calc (list (app (Sp $phi) (&uplus $I $J)) (Intersect (&in (&cm $M $I) (&in $N $J)) (Up (@ (&union $M $N)))))
                 (list #f (Intersect (&in (&cm $M $I) (&in $N $J)) (@ (&union (Up $M) (Up $N)))))
                 (list #f (&union (Intersect (&in $M $I) (Up $M)) (Intersect (&in $N $J) (Up $N))))
                 (list #f (: (&union (app (Sp $phi) $I) (app (Sp $phi) $J)) "."))))))
   (P "对于这个定理, 连续性是不可或缺的. 任意dcpo上自由紧缩半格的刻画尚不为人知. "
      "感兴趣的读者可以参阅 [Hec90, Hec93a] 和 [Sch93] 中关于这个公开问题的讨论.")
   ((Corollary #:id "e-6.2.15")
    "有底的凝聚domain的Smyth幂domain是一个bc-domain.")
   ((proof)
    "两个紧饱和集" $A "和" $B "被另一个紧饱和集" $C "所界, 意思就是" (&sube $C (&cap $A $B))
    ". 在这种情况下, " (&cap $A $B) "不是空的. 根据凝聚性的定义本身, 它是紧饱和的.")
   (P "现在让我们转向Plotkin幂domain. 一个由" $llEM "排序的有穷集合构成的理想" $I
      ", 会生成关于两个更粗的序" (Sub_ $wb "H") "和" (Sub_ $wb "S") "的理想. 因此我们可以给" $I
      "关联一个Scott闭集" (&= (app (Hp $phi) $I) (Cl (Union $I))) "以及一个紧饱和集"
      (&= (app (Sp $phi) $I) (Intersect (&in $M $I) (Up $M)))
      ". 然而, 并非每个这样的序对都以这种方式产生; Plotkin幂domain并不简单地就是两个单侧幂domain的积. "
      "我们将能够在两种特殊情形中刻画它们: 对于可数基的domain, 以及对于凝聚domain. 一般的情形则相当无望, "
      "正如" (Ref "e-6.2.23") "(11) 所说明的. 在两种特殊情形中, 我们都想要证明" $I "被交集"
      (&= (app $phi $I) (&cap (app (Hp $phi) $I) (app (Sp $phi) $I)))
      "忠实地表示. 在第一种情形中, 我们需要Egli-Milner序的如下弱化:")
   ((Definition #:id "e-6.2.16")
    "对于一个dcpo" $D ", 我们令" (Lens $D) "是" $D "的所有这样的非空子集构成的集合, 它们作为一个Scott闭子集与一个紧饱和子集的交而产生. "
    (Lens $D) "的元素我们称为" (B "透镜") ". 在" (Lens $D) "上, 我们用"
    (MB (: (: $K $sqsubeTEM $L) (Side "若") $quad (&sube $L (Up $K)) (Side "且") $quad (&sube $K (Cl $L))) ".")
    "来定义" (B "拓扑Egli-Milner序") $sqsubeTEM ".")
   ))
(define (Ph x) (app $phi x))
(define (HPh x) (app (Hp $phi) x))
(define (SPh x) (app (Sp $phi) x))
(define part-6.2c
  (list
   ((Proposition #:id "e-6.2.17")
    "令" $D "是一个dcpo."
    (Ol (Li "每个透镜都是凸的并且是Scott紧的.")
        (Li "透镜" $L "的一个典范表示由" (&cap (Up $L) (Cl $L)) "给出.")
        (Li "拓扑Egli-Milner序在" (Lens $D) "上是反对称的.")))
   ((proof)
    "凸性是清楚的, 因为每个透镜都是一个下集与一个上集的交. 透镜" (&= $L (&cap $C $U))
    " (其中" $C "是闭的, 而" $U "是紧饱和的) 的一个开覆盖, 可以通过把" $C "的补集加入覆盖而扩充为" $U
    "的一个覆盖. 这就证明了紧性. 由于所有的Scott开集都是向上封闭的, 一个集合" $A "的紧性蕴涵" (Up $A)
    "的紧性. 利用凸性, 我们得到" (&= $L (&sube (&cap (Up $L) (Down $L)) (&cap (Up $L) (Cl $L))))
    ", 而利用布尔代数我们计算出" (&= (Up $L) (&sube (Up (@ (&cap $C $U))) (&= (Up $U) $U)))
    "以及" (&= (Cl $L) (&sube (Cl (&cap $C $U)) (&= (Cl $C) $C))) ", 于是"
    (&sube (&cap (Up $L) (Cl $L)) (&= (&cap $U $C) $L)) ". 那么如果" (: $K (Msub $= (Mi "TEM")) $L)
    ", 我们就有" (&= (Up $K) (Up $L)) "以及" (&= (Cl $K) (Cl $L)) ". 由此得出" $K "与" $L "相等.")
   (P "在证明表示定理之前, 我们还需要透镜" (Ph $I) "的另一种描述.")
   ((Lemma #:id "e-6.2.18")
    "令" $D "是一个具有基" $B "的连续domain, 并令" $I "是" (tupa0 (Pf $B) $llEM) "中的一个理想. 那么"
    (&= (Ph $I) (setI (DJoin $A) (Txt (&sube $A (Union $I)) "定向, 并且对于所有的" (&in $M $I) "有"
                                      (&!= (&cap $A $M) $empty)))) ".")
   ((proof)
    "右边集合的元素显然属于" (Union $I) "的Scott闭包. 它们也包含于" (SPh $I) "中, 因为对于每个"
    (&in $M $I) ", " (DJoin $A) "都位于" (&cap $A $M) "中的某个元素之上."
    (P "反过来, 令" (&in $x (Ph $I)) "并且令" (&in $a (&= $A (&cap (WDown $x) $B)))
       ". 集合" (WUp $a) "是Scott开的, 因此必定与某个" (&in $M $I) "相交. 由" $I "的圆性, 我们得到"
       (&in $M^ $I) "使得" (&llEM $M $M^) ". 集合" (&union $M (en0 $a)) "也逼近" $M^
       ", 因此它包含于" $I "中. 所以" (&in $a (Union $I)) ". 此外, 给定任意的" (&in $M $I)
       ", 再令" (&in $M^ $I) "使得" (&llEM $M $M^) ". 那么" $x "位于" $M^ "的某个元素之上, 因为"
       (&sube (Ph $I) (Up $M^)) ", 因此对于某个" (&in $m $M) ", " (&ll $m $x) "成立."))
   ((Theorem #:id "e-6.2.19")
    "令" $D "是一个" (: $omega "-连续") "domain. Plotkin幂domain" (PP (Mi "P") $D) "同构于"
    (tupa0 (Lens $D) $sqsubeTEM) ". 形式并被解释为并之后再取拓扑凸闭包.")
   ((proof)
    "令" (tupa0 $B $ll:id) "是" $D "的一个可数基. 我们已经定义了映射" (&: $phi (&-> (PP (Mi "P") $D) (Lens $D)))
    ". 在另一个方向上, 我们取函数" $psi ", 它给一个透镜" $K "指派集合"
    (&cap (app (Hp $psi) (Cl $K)) (app (Sp $psi) (Up $K)))
    ". 在能够证明这些映射构成一对同构之前, 我们需要以下关于从" (Ph $I) "重建" (HPh $I) "和" (SPh $I) "的信息."
    (P "1. " (&= (SPh $I) (Up (Ph $I))) ": 由于" (SPh $I) "是一个包含" (Ph $I)
       "的上集, 只有一个包含关系可能有疑问. 令" (&in $x (SPh $I)) "并且"
       (&= $I^ (setI (&cap $M (Down $x)) (&in $M $I))) ". 首先, " $I^ "中的每个集合都是非空的; 其次, 只要"
       (&llEM $M $N) ", 我们就有" (: (&cap $M (Down $x)) (Sub_ $wb "S") (&cap $N (Down $x)))
       ". 在连续domain" (HPh $I) "中计算" (SPh $I^) ", 给出一个位于" $x "之下并包含于透镜" (Ph $I) "中的非空集合.")
    (P "2. " (&= (HPh $I) (Cl (Ph $I))) ": 同样, 只有一个包含关系需要论证. 我们证明"
       (&cap (WDown (HPh $I)) $B) "的每个元素都属于" (Down (Ph $I)) ". 给定一个逼近" (HPh $I)
       "中某个元素的基元素" $a ", 我们已经知道它属于" (Union $I) ". 令" (&in $M $I) "是某个包含" $a
       "的集合. 利用基的可数性, 我们可以假设" $M "可以扩展为" $I "中的一条共尾链 (" (Ref "e-2.2.13") "): "
       (: (&= $M $M_0) $llEM $M_1 $llEM $M_2 $llEM $..h)
       ". 于是König引理告诉我们, 可以找到一条元素的链" (: (&= $a $a_0) $wb $a_1 $wb $a_2 $wb $..h)
       ", 其中" (&in $a_n $M_n) ". {译注: 原文此处写作" (&in $a_n $A_n) ", 应为笔误.} 上确界"
       (&= $x (DJoin (&in $n $NN) $a_n)) "属于" (Ph $I) "并且位于" $a "之上.")
    (P "3. " $phi "是单调的: 令" (&sube $I $I^) "是" (tupa0 (Pf $B) $llEM)
       "中的两个理想. 较大的理想导致较大的下集" (HPh $I^) "和较小的上集" (SPh $I^)
       ". 利用1和2, 我们可以对相应的透镜计算:"
       (MB (Lines (: (&sube (Ph $I) (HPh $I) (&= (HPh $I^) (Cl (Ph $I^)))) ",")
                  (: (&sube (Ph $I^) (SPh $I^) (&= (SPh $I) (Up (Ph $I)))) ".")))
       "所以如所愿, " (: (Ph $I) $sqsubeTEM (Ph $I^)) ".")
    (P "4. " $psi "的单调性由构造以及拓扑Egli-Milner序的一半得出: 如果我们假设"
       (: $K $sqsubeTEM $L) ", 那么" (&sube $K (Up $M)) "蕴涵" (&sube $L (Up $M)) ".")
    (P "5. " (&= (Comp $phi $psi) $id) ": 给定一个透镜" (&= $L (&cap $C $U)) ", 我们显然有"
       (&supe (SPh (app $psi $L)) $L) ". 利用" $D "的连续性以及" $L "的紧性, 我们推出"
       (SPh (app $psi $L)) "必定等于" (Up $L) ". 每个逼近" $L "中某个元素的基元素都出现在" (app $psi $L)
       "的某个集合中, 因此" (&= (HPh (app $psi $L)) (Cl $L)) "是清楚的. 于是上面的" (Ref "e-6.2.17")
       "蕴涵" (app (Comp $phi $psi) $L) "给回" $L ".")
    (P "6. " (&= (Comp $psi $phi) $id) ": 给定一个理想" $I ", 我们知道每个" (&in $M $I) "都在"
       (&supe (WUp $M) (Ph $I)) "的意义上覆盖透镜" (Ph $I) ". 所以" $M "包含于" (app (Sp $psi) (Ph $I))
       "中. 根据 (2), 我们也有" $M "包含于" (app (Hp $psi) (Cl (Ph $I))) "中. 反过来, 如果对于一个由包含于"
       (WDown (Ph $I)) "中的基元素构成的有穷集合" $M "有" (&supe (WUp $M) (Ph $I))
       ", 那么根据Hofmann-Mislove定理 (" (Ref "e-4.2.14") "), 对于某个" (&in $N $I) "我们有" (&supe (WUp $M) $N)
       ". 对于这个" $N ", 我们有" (: $N (Sub_ $wb "S") $M) ". 另一方面, " $M "的每个元素" $a
       "都逼近某个" (&in $x (Ph $I)) ", 因此属于某个" (&in $N_a $I) ". 所以" $N "以及" $I
       "中所有" $N_a "的一个上界在" $llEM "下位于" $M "之上, 这就表明" $M "必定属于" $I ".")
    (P "7. 在单侧幂domain的表示定理中, 我们已经证明了形式并转化为实际的并. 我们把这一点组合到凸的情形中:"
       (MB (Calc (list (Ph (&uplus $I $J)) (&cap (HPh (&uplus $I $J)) (SPh (&uplus $I $J))))
                 (list #f (&cap (@ (&union (HPh $I) (HPh $J))) (@ (&union (SPh $I) (SPh $J)))))
                 (list #f (&cap (@ (&union (Cl (Ph $I)) (Cl (Ph $J)))) (@ (&union (Up (Ph $I)) (Up (Ph $J))))))
                 (list #f (: (&cap (Cl (&union (Ph $I) (Ph $J))) (Up (@ (&union (Ph $I) (Ph $J))))) "."))))))
   (P "注意, 我们只在证明" (HPh $I) "可以从" (Ph $I) "复原时用到了基的可数性. 一般而言, 这是不对的. "
      (Ref "e-6.2.23") "(11) 讨论了一个例子.")
   (P "用拓扑闭包代替向下闭包也是必要的, 正如" (Ref "fig-13") "中的例子所示. 在那里, 集合" (&= $A (Up $a))
      "是一个透镜, 但是它的向下闭包不是Scott闭的, 缺少了" $c ". 集合" (&union $A (en0 $c))
      "也是一个透镜. 它在拓扑Egli-Milner序下位于" $A "之下, 但在普通的Egli-Milner序下则不然. 两个透镜"
      (en0 $bot) "与" $A "之并的凸闭包不是一个透镜, 必须加上" $c ".")
   ((Figure* #:id "fig-13")
    "一个代数domain, 其中拓扑Egli-Milner序与普通的Egli-Milner序不重合."
    fig-13)
   (P "如果我们过渡到凝聚domain (" (Ref "sec-4.2.3") "), 就能得到一个更好的表示定理. (注意, " (Ref "fig-13") "中的例子不是凝聚的, 因为集合"
      (en0 $c_1 $a) "有无穷多个极小上界, 违反了" (Ref "e-4.2.17") "中的条件.) 我们首先观察到, 透镜总是Lawson闭集. "
      "如果domain是凝聚的, 那么这就蕴涵它们也是Lawson紧的. 紧性将使我们可以用向下闭包来代替拓扑闭包.")
   ((Lemma #:id "e-6.2.20")
    "令" $L "是连续domain" $D "的一个Lawson紧子集. 那么" (Down $L) "是Scott闭的.")
   ((proof)
    "令" $x "是" $D "中一个不属于" (Down $L) "的元素. 对于每个" (&in $y $L) ", 存在" (&ll $b_y $x)
    "使得" (&!sqsube $b_y $y) ". 集合" (&setminus $D (Up $b_y)) "是Lawson开的并且包含" $y
    ". 由紧性, 有穷多个这样的集合就覆盖了" $L ". 令" $b "是相应的那些逼近" $x "的基元素的一个上界. 那么"
    (WUp $b) "是" $x "的一个不与" $L "相交的开邻域. 因此" (Down $L) "是闭的.")
   ((Corollary #:id "e-6.2.21")
    "凝聚domain的透镜恰好就是凸的Lawson紧子集. 对于它们, 拓扑Egli-Milner序与Egli-Milner序重合.")
   ((Theorem #:id "e-6.2.22")
    "令" $D "是一个凝聚domain. " $D "的Plotkin幂domain同构于" (tupa0 (Lens $D) (EM $sqsube:id))
    ". 形式并被解释为并之后再取凸闭包.")
   ((proof)
    "与" (Ref "e-6.2.19") "的证明相比, 那些没有被前面的推论处理的差别涉及第2部分. 我们必须证明"
    (&= (Cl (Ph $I)) (Down (Ph $I))) "包含" (&cap (WDown (HPh $I)) $B)
    "的全部. 在存在凝聚性的情况下, 这可以通过Hofmann-Mislove定理 (" (Ref "e-4.2.14") ")来完成. 下集" (HPh $I)
    "本身是一个连续domain. 对于" (&cap (WDown (HPh $I)) $B) "的一个元素" $a
    ", 我们考察上集构成的滤向族" (&= $J (setI (&cap (Up $a) (Up $M)) (&in $M $I)))
    ". 其中的每一个都是非空的, 因为" $a "属于某个" (&in $M $I) ", 并且由于凝聚性, 它们是紧饱和的. 因此"
    (Intersect $J) "是非空的. 它也包含于" (Ph $I) "中, 并且位于" $a "之上.")
   ))
(define (Olt type . li*) (keyword-apply Ol '(#:attr*) `(((type ,type))) li*))
(define $prec^ (Msup (Mo "&prec;") $prime))
(define $lolli (Mo "&#8888;"))
(define part-6.2d
  (list
   (H4* "超空间与概率幂domain" #:id "sec-6.2.4")
   (P "在我们对幂domain的讲述中, 我们强调了它们是关于某些 (不) 等式理论的自由代数这一特点. "
      "从这类代数的一般存在性定理出发, 我们导出了作为子集之集合的具体表示. 这是Matthew Hennessy和Gordon Plotkin "
      "在 [HP79] 中首先在domain论领域中提出的方法, 但它在代数语义中有着相当长的传统 (例如见 [NR85]). "
      "然而, 这并不是人们可以采取的唯一视角. 人们也可以就其本身来研究domain的子集的某些集合. 在拓扑学中, "
      "对所谓" (Q "超空间") "的这种研究是一个由来已久的传统, 始于Felix Hausdorff [Hau14] 和Leopold Vietoris "
      "[Vie21, Vie22]. 这也是这一主题在语义中开始的方式, 而且事实上它还在继续发展. 即使找不到等式刻画, "
      "或者只能在受限的背景下找到等式刻画, 一个超空间也可能是有趣的. 这方面最近的例子是Peter Buneman "
      "结合关系数据库的一般理论所引入的集合domain [BDW88, Gun92a, Hec90, Puh93, Hec91, Hec93b]. "
      "虽然从domain论的观点看它们相当自然, 但它们的等式刻画 (对其中一些确实存在) 相当古怪, "
      "并不能给我们多少洞见. 超空间方法在" (Ref "sec-7.3") "中以逻辑形式发展.")
   (P "我们还应该提到定义幂domain构造的概率版本的各种尝试, 见 [SD80, Mai85, Gra88, JP89, Jon90]. "
      "(顺便一提, 这些构造不能被限制到代数domain上; 由于必须使用单位区间" (li0 $0 $1)
      ", 更广的连续domain概念是不可避免的.) 在某种意义上它们确实有一个等式描述, 但这超出了本章技术的范围.")
   (P "于是人们可以抽象地追问什么构成一个幂domain构造, 并在这样一个定义之上建立理论. [Hec90, Hec91] "
      "采取了这种方法. 这项工作最显著的特点是, 在这一视角下, 许多已知的幂domain也在一种精确的意义上是典范的. "
      "然而, 这种 (非常自然的) 典范性表述如何与语义中的关切联系起来, 至今仍不清楚.")
   ((Exercise #:id "e-6.2.23")
    (Ol (Li "对于" (Ref "e-6.1.6") "的证明, 我们也可以给" $FB "配备" (Comp $precs $sqsim)
            "的传递闭包. 证明:"
            (Olt "a"
                 (Li "这个关系" $prec^ "满足插值公理.")
                 (Li "一般而言, " $prec^ "不同于" $prec ".")
                 (Li (tupa0 $FB (Mi "&prec;")) "与" (tupa0 $FB (Msup (Mi "&prec;") $prime))
                     "的理想完备化是同构的. (利用" (Ref "e-2.3.9") "(27).)")
                 (Li $prec "相对于" $prec^ "的优点是什么?")))
        (Li "在" $E. "为空的情形下, 对任意的domain" $D "和任意的签名" Σ "描述其自由domain代数.")
        (Li "建立一个代数理论, 使得它的所有dcpo代数都有最小元, 但嵌入" $eta "不是严格的.")
        (Li "令" (tupa0 Σ $E.) "是通常的群 (或者布尔代数) 等式理论. 证明关于这个理论的任何dcpo代数都是平凡有序的. "
            "由此得出结论: 自由构造把生成dcpo的每个连通分支都坍缩为一个点.")
        (Li "给定签名" Σ "和" (&prime Σ) "以及不等式的集合" $E. "和" (&prime $E.) ", 我们称序对"
            (tupa0 Σ $E.) "是" (tupa0 (&prime Σ) (&prime $E.)) "的一个" (B "约化") ", 如果"
            (&sube Σ (&prime Σ)) "并且" (&sube $E. (&prime $E.)) ". 在这种情况下, 存在一个显然的从"
            (appl (Cat "C") (&prime Σ) (&prime $E.)) "到" (appl (Cat "C") Σ $E.) "的遗忘函子, 其中"
            (Cat "C") "是本章所考虑的任何一个范畴. 证明" (Ref "e-6.1.2") "和" (Ref "e-6.1.7")
            "的一般技术足以证明这个函子有一个左伴随.")
        (Li "类似地, 证明部分domain代数可以被自由地完备化.")
        (Li "令" (Alg $A) "是一个代数domain上的自由domain代数. 每个运算作用于" $A
            "的紧元时都返回一个紧元, 这是真的吗?")
        (Li "令" (&= $D (en0 (&sqsube $bot (&cm $a $b) $top))) "是四元格 (" (Ref "fig-1") "), 并令"
            (&= $E (&c* $D $D)) ". 集合" (en0 (tupa0 $bot $a) (tupa0 $bot $b)) "和"
            (en0 (tupa0 $a $bot) (tupa0 $b $bot)) "是" $E "的Plotkin幂domain的元素. 证明它们有两个极小上界. 由于"
            (en0 (tupa0 $top $top)) "是一个顶元素, " (PP (Mi "P") $E) "不是一个L-domain.")
        (Li "Plotkin幂domain在" (Cat "F-B") "上封闭吗? 这里" (Cat "F-B")
            "是这样一个范畴, 其对象是有穷 (但不一定有底) 偏序集的双极限.")
        (Li "定义" (: (_ (PP (Mi "H") $D) $bot) $lolli $E) "与" (Fun $D $E) "之间的一个自然同构, 其中"
            $D "是任意的连续domain, " $E "是一个完备格, 而" (: $. $lolli $.)
            "表示保持所有上确界的函数构成的集合 (按逐点排序).")
        (Li "我们想要构造一个代数domain" $D ", " (Ref "e-6.2.19") "无法推广到它上面. " $D
            "的紧元被排列在一些有穷集合中, 这些集合已经在Egli-Milner序下构成一个定向族, 生成理想" $I
            ". 对于" (Pf $RR) " (实数的有穷幂集, 或者任何其他不可数集合的有穷幂集) 的每个元素, 我们取一个有穷集合, "
            "并且如果" (&sube $alpha $beta $RR) ", 我们将有" (&llEM (_ $M $alpha) (_ $M $beta))
            ". 所以我们可以按照" $alpha "的基数把这些" (_ $M $alpha) "排成层. 每个" (_ $M $alpha)
            "包含一个" (Q "白") "元素和" (&fact (&abs $alpha)) "个" (Q "黑") "元素. 如果"
            (: $alpha (Mo "&subne;") $beta) ", 那么" (_ $M $alpha) "的白元素位于" (_ $M $beta)
            "的每个元素之下. 关于黑元素之间的序, 看相邻的层. " $beta "有" (&abs $beta) "个基数为"
            (&- (&abs $beta) $1) "的子集. 我们把" (_ $M $beta) "的" (&fact (&abs $beta)) "个黑元素划分为"
            (&abs $beta) "个基数为" (&fact (@ (&- (&abs $beta) $1))) "的类. 所以我们可以让" (_ $M $beta)
            "的一个下邻居的黑元素恰好位于这些类之一中同样多的黑元素之下. (想法是没有两个黑元素有上界.) "
            (Ref "fig-14") "展示了所得有序集" (KK $D) "的一小部分. 建立关于这个domain的以下事实:"
            (Olt "a"
                 (Li "在一个黑元素之上只有黑元素, 在一个白元素之下只有白元素.")
                 (Li (Olt "i"
                          (Li (KK $D) "中的一个理想至多能从每个集合中包含一个黑元素.")
                          (Li "一个理想在每一层中至多能包含一个黑元素.")
                          (Li "一个理想至多能包含可数多个黑元素.")))
                 (Li (Olt "i"
                          (Li "与所有集合都相交的理想必定包含所有的白元素.")
                          (Li "如果一个理想包含一个黑元素, 那么它包含最小的黑元素" $a ".")
                          (Li "如果一个与所有集合都相交的理想包含" $a ", 那么它必定包含" $a
                              "以及第一层中不可数多个白元素的上界. 这些上界必定构成一个不可数集合, 并且只由黑元素组成.")))
                 (Li "从b-iii与c-iii之间的矛盾得出结论: " (^ $K $D) "中只有一个理想与所有集合都相交, 即白元素构成的理想"
                     $W ". 因此, " (Ph $I) "恰好包含一个元素, 设为" $b ". 证明" (Down $b) "等于"
                     (&union $W (en0 $b)) ", 并且它是Scott闭的. 因此它远远没有包含"
                     (&= (Union $I) (^ $K $D)) "的所有元素.")
                 (Li "更进一步, 通过证明我们出发时的理想" $I "没有上界, 来证明" $D "的透镜甚至不是定向完备的.")))
        (Li "(R. Heckmann) 从Hoare幂理论中去掉幂等性, 研究关于这个理论的自由domain代数. "
            "如果生成domain是有穷的, 它们就不再是有穷的了. 证明四元格 (" (Ref "fig-1") ") 上的自由代数既不是双有限的, 也不是L-domain.")))
   ((Figure* #:id "fig-14")
    "一个代数domain的一部分, 在其上" (Ref "e-6.2.19") "不成立."
    fig-14)
   ))
(define domain_theory_p8
  (append part-6.1a part-6.1b part-6.2a part-6.2b part-6.2c part-6.2d))
