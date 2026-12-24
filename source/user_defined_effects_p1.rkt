#lang racket
(provide user_defined_effects_p1)
(require SMathML "user_defined_effects_defs.rkt")
;figure 1: existing and conjectured macro translations
(define (num x) (number->string (exact->inexact x)))
(define (:node x y s)
  `(text ((x ,(num x)) (y ,(num y)) (text-anchor "middle")
          (dominant-baseline "central") (font-size "13") (font-variant "small-caps"))
         ,s))
(define (:tarrow x1 y1 x2 y2 #:dash? [dash? #f] #:cross? [cross? #f] #:star? [star? #f] #:hook? [hook? #f])
  (define mx (/ (+ x1 x2) 2))
  (define my (/ (+ y1 y2) 2))
  `(g ()
      (line ((x1 ,(num x1)) (y1 ,(num y1))
             (x2 ,(num x2)) (y2 ,(num y2))
             (stroke "black") (stroke-width "1")
             ,@(if dash? '((stroke-dasharray "4 3")) '())
             (marker-end "url(#ude-head)")
             ,@(if hook? '((marker-start "url(#ude-hook)")) '())))
      ,@(if cross?
            `((text ((x ,(num mx)) (y ,(num my)) (text-anchor "middle")
                     (dominant-baseline "central") (font-size "12"))
                    "&times;"))
            '())
      ,@(if star?
            `((text ((x ,(num mx)) (y ,(num (- my 9))) (text-anchor "middle")
                     (dominant-baseline "central") (font-size "13"))
                    "&lowast;"))
            '())))
(define fig1-svg
  `(svg ((width "640") (height "190") (viewBox "0 0 640 190")
         (style "display: block; margin: auto"))
        (defs ()
              (marker ((id "ude-head") (markerWidth "8") (markerHeight "8") (refX "7") (refY "4")
                       (orient "auto") (markerUnits "userSpaceOnUse"))
                      (path ((d "M0,1 L7,4 L0,7") (fill "none") (stroke "black"))))
              (marker ((id "ude-hook") (markerWidth "8") (markerHeight "10") (refX "4") (refY "5")
                       (orient "auto") (markerUnits "userSpaceOnUse"))
                      (path ((d "M4,1 A3,3 0 0 0 4,7") (fill "none") (stroke "black")))))
        ,(:node 40 25 "del")
        ,(:node 40 165 "mon")
        ,(:node 180 95 "eff")
        ,(:node 340 95 "typed eff")
        ,(:node 460 25 "typed del")
        ,(:node 460 165 "typed mon")
        ;untyped translations
        ,(:tarrow 32 40 32 150)
        ,(:tarrow 48 150 48 40)
        ,(:tarrow 160 88 60 32 #:star? #t)
        ,(:tarrow 60 22 165 82)
        ,(:tarrow 160 102 60 158 #:star? #t)
        ,(:tarrow 60 168 165 108)
        ;inclusions of the typed fragments
        ,(:tarrow 420 25 65 25 #:hook? #t)
        ,(:tarrow 300 95 200 95 #:hook? #t)
        ,(:tarrow 420 165 65 165 #:hook? #t)
        ;typed translations
        ,(:tarrow 452 40 452 150)
        ,(:tarrow 468 150 468 40 #:dash? #t #:cross? #t)
        ,(:tarrow 355 80 425 30 #:cross? #t)
        ,(:tarrow 445 42 378 92 #:dash? #t #:cross? #t)
        ,(:tarrow 355 110 425 160 #:cross? #t)
        ,(:tarrow 445 148 378 98 #:dash? #t #:cross? #t)
        ;legend
        (text ((x "580") (y "20") (text-anchor "middle") (font-size "12") (text-decoration "underline")) "状态")
        (text ((x "580") (y "45") (text-anchor "middle") (font-size "12")) "已确立")
        ,(:tarrow 535 55 625 55)
        (text ((x "580") (y "80") (text-anchor "middle") (font-size "12")) "不存在")
        ,(:tarrow 535 90 625 90 #:cross? #t)
        (text ((x "580") (y "115") (text-anchor "middle") (font-size "12")) "猜想")
        ,(:tarrow 535 125 625 125 #:dash? #t #:cross? #t)
        (text ((x "580") (y "145") (text-anchor "middle") (font-size "12")) "不存在")))
;figure 2: MAM syntax
(define fig2
  (split16
   (Gram
    (list (: $V $cm $W) "::=" "" "值")
    (list "" "" $x "变量")
    (list "" "|" $unit "单位值")
    (list "" "|" (tu0 $V_1 $V_2) "序对")
    (list "" "|" (Inj $ell $V) "变体")
    (list "" "|" (Thunk $M) "thunk"))
   (Gram
    (list (: $M $cm $N) "::=" "" "计算")
    (list "" "" (CaseOf $V (Clause (tu0 $x_1 $x_2) $M)) "积匹配")
    (list "" "|" (CaseOf $V (_ (cur0 (Clause (Inj $ell_i $x_i) $M_i)) $i)) "变体匹配")
    (list "" "|" (Force $V) "强制")
    (list "" "|" (Ret $V) "返回者")
    (list "" "|" (Seq $x $M $N) "定序")
    (list "" "|" (Lam $x $M) "抽象")
    (list "" "|" (Ap $M $V) "应用")
    (list "" "|" (CPair $M_1 $M_2) "序对")
    (list "" "|" (Prj $i $M) "投影"))))
;figure 3: MAM operational semantics
(define fig3-frames
  (Gram
   (list $P:cal "::=" (: (Seq $x $hole $N) $bar (Ap $hole $V) $bar (Prj $i $hole)) "纯帧")
   (list $F:cal "::=" $P:cal "计算帧")
   (list $C:cal "::=" (: $hole $bar (Plug $C:cal (Plug $F:cal $hole))) "求值上下文")
   (list $H:cal "::=" (: $hole $bar (Plug $H:cal (Plug $P:cal $hole))) "纯上下文")))
(define fig3-red
  (Rule (&~>b $M $M^)
        (&~> (Plug $C:cal $M) (Plug $C:cal $M^))))
(define fig3-beta
  (Tab #:attr* '((columnspacing "0.8em 3em 0.8em")) "left right left right"
       (list (Txt "(" $times ")")
             (&~>b (CaseOf (tu0 $V_1 $V_2) (Clause (tu0 $x_1 $x_2) $M))
                   (Subst* $M $V_1 $x_1 $V_2 $x_2))
             (Txt "(" $U ")")
             (&~>b (Force (Thunk $M)) $M))
       (list (Txt "(+)")
             (&~>b (CaseOf (Inj $ell $V) (cur0 (: $..h (Clause (Inj $ell $x) $M) $..h)))
                   (Subst $M $V $x))
             (Txt "(" $-> ")")
             (&~>b (Ap (par0 (Lam $x $M)) $V) (Subst $M $V $x)))
       (list (Txt "(" $F ")")
             (&~>b (Seq $x (Ret $V) $M) (Subst $M $V $x))
             (Txt "(&amp;)")
             (&~>b (Prj $i (CPair $M_1 $M_2)) $M_i))))
;the negation function of Example 1
(define not-body
  (CaseOf $b (curb (Tab "left"
                        (list (Clause (Ap $inj_True $x) (Ret (par0 (Ap $inj_False $unit)))))
                        (list (: $cm (Clause (Ap $inj_False $x) (Ret (par0 (Ap $inj_True $unit))))))))))
;figure 4: user-defined boolean state
(define fig4a
  (: $toggle $=
     (curb (Lines (: (Seq $x (Force $get) (Mrow)))
                  (: $y $<-: (Ap (Force $not) $x) $semi)
                  (: (Ap (Force $put) $y) $semi)
                  (Ret $x)))))
(define fig4b-left
  (Tab "left center left"
       (list $get $= (Thunk (Lam $s (tu0 $s $s))))
       (list $put $= (Thunk (Lam $s^ (Lam (Mi "_") (tu0 $unit $s^)))))
       (list $runState $= (Lam $c (Lam $s (Ap (Force $c) $s))))))
(define fig4b-right
  (: $toggle $=
     (curb (Lines (: (Lam $s (: (tu0 $x $s) $<-: (Ap (Force $get) $s) $semi)))
                  (: $y $<-: (Ap (Force $not) $x) $semi)
                  (: (tu0 (Mi "_") $s) $<-: (Ap (Force $put) $y $s) $semi)
                  (Ret (tu0 $x $s))))))
;figure 5: MAM kinds and types
(define fig5
  (split16
   (Gram
    (list $E "::=" "" "效应")
    (list "" "" $emptyset "纯效应")
    (list $K "::=" "" "种类")
    (list "" "|" $Eff "效应")
    (list "" "|" $Val:k "值")
    (list "" "|" (Comp $E) "计算")
    (list "" "|" $Context "环境"))
   (Gram
    (list (: $A $cm $B) "::=" "" "值类型")
    (list "" "" $alpha "类型变量")
    (list "" "|" $1 "单位")
    (list "" "|" (&times $A_1 $A_2) "积")
    (list "" "|" (_ (Variant (Ap $ell_i $A_i)) $i) "变体")
    (list "" "|" (UT $E $C) "thunk"))
   (Gram
    (list (: $C $cm $D) "::=" "" "计算类型")
    (list "" "" (Fr $A) "返回者")
    (list "" "|" (&-> $A $C) "函数")
    (list "" "|" (&amp $C_1 $C_2) "积")
    (list (Txt "环境:") "" "" "")
    (list Θ "::=" (&cm $alpha_1 $..h $alpha_n) "")
    (list (: Γ $cm Δ) "::=" (&cm (: $x_1 $: $A_1) $..h (: $x_n $: $A_n)) ""))))
;figure 6: MAM kind and type system
(define (KjV A) (Kj Θ A $Val:k))
(define (KjC C) (Kj Θ C (Comp $E)))
(define fig6
  (RLines
   (split16 (: (FH "效应种类判断") $quad (Boxed (Kj Θ $E $Eff)))
            (: (FH "上下文种类判断") $quad (Boxed (Kj Θ Γ $Context))))
   (split16 (Rule (Kj Θ $emptyset $Eff))
            (Rule (_ (bra0 (Kj Θ (app Γ $x) $Val:k)) (&in $x (app $Dom Γ)))
                  (Kj Θ Γ $Context)))
   (: (FH "值种类判断") $quad (Boxed (Kj Θ $A $Val:k)))
   (split16 (Rule (&in $alpha Θ) (KjV $alpha))
            (Rule (KjV $1))
            (Rule (KjV $A_1) (KjV $A_2) (KjV (&times $A_1 $A_2))))
   (split16 (Rule (_ (bra0 (KjV $A_i)) $i) (KjV (_ (Variant (Ap $ell_i $A_i)) $i)))
            (Rule (KjC $C) (KjV (UT $E $C))))
   (: (FH "计算种类判断") $quad (Boxed (Kj Θ $C (Comp $E))) $quad (par0 (Kj Θ $E $Eff)))
   (split16 (Rule (KjV $A) (KjC (Fr $A)))
            (Rule (KjV $A) (KjC $C) (KjC (&-> $A $C)))
            (Rule (Kj Θ $C_1 (Comp $E)) (Kj Θ $C_2 (Comp $E)) (KjC (&amp $C_1 $C_2))))
   (: (FH "值类型判断") $quad (Boxed (Vj Θ Γ $V $A)) $quad
      (par0 (&cm (Kj Θ Γ $Context) (: $A $: $Val:k))))
   (split16 (Rule (&in (par0 (: $x $: $A)) Γ) (Vj Θ Γ $x $A))
            (Rule (Vj Θ Γ $unit $1))
            (Rule (Vj Θ Γ $V_1 $A_1) (Vj Θ Γ $V_2 $A_2)
                  (Vj Θ Γ (tu0 $V_1 $V_2) (&times $A_1 $A_2))))
   (split16 (Rule (Vj Θ Γ $V $A_i)
                  (Vj Θ Γ (Inj $ell_i $V) (_ (Variant (Ap $ell_i $A_i)) $i)))
            (Rule (Cj Θ Γ $E $M $C)
                  (Vj Θ Γ (Thunk $M) (UT $E $C))))
   (: (FH "计算类型判断") $quad (Boxed (Cj Θ Γ $E $M $C)) $quad
      (par0 (&cm (Kj Θ Γ $Context) (: $E $: $Eff) (: $C $: (Comp $E)))))
   (split16 (Rule (Vj Θ Γ $V (&times $A_1 $A_2))
                  (Cj Θ (&cm Γ (: $x_1 $: $A_1) (: $x_2 $: $A_2)) $E $M $C)
                  (Cj Θ Γ $E (CaseOf $V (Clause (tu0 $x_1 $x_2) $M)) $C))
            (Rule (Vj Θ Γ $V (_ (Variant (Ap $ell_i $A_i)) $i))
                  (_ (bra0 (Cj Θ (&cm Γ (: $x_i $: $A_i)) $E $M_i $C)) $i)
                  (Cj Θ Γ $E (CaseOf $V (_ (cur0 (Clause (Inj $ell_i $x_i) $M_i)) $i)) $C)))
   (split16 (Rule (Vj Θ Γ $V (UT $E $C)) (Cj Θ Γ $E (Force $V) $C))
            (Rule (Vj Θ Γ $V $A) (Cj Θ Γ $E (Ret $V) (Fr $A)))
            (Rule (Cj Θ Γ $E $M (Fr $A)) (Cj Θ (&cm Γ (: $x $: $A)) $E $N $C)
                  (Cj Θ Γ $E (Seq $x $M $N) $C)))
   (split16 (Rule (Cj Θ (&cm Γ (: $x $: $A)) $E $M $C)
                  (Cj Θ Γ $E (Lam $x $M) (&-> $A $C)))
            (Rule (Cj Θ Γ $E $M (&-> $A $C)) (Vj Θ Γ $V $A)
                  (Cj Θ Γ $E (Ap $M $V) $C)))
   (split16 (Rule (Cj Θ Γ $E $M_1 $C_1) (Cj Θ Γ $E $M_2 $C_2)
                  (Cj Θ Γ $E (CPair $M_1 $M_2) (&amp $C_1 $C_2)))
            (Rule (Cj Θ Γ $E $M (&amp $C_1 $C_2))
                  (Cj Θ Γ $E (Prj $i $M) $C_i)))))
;example 7 and plugged contexts
(define (Ctx2 . x*) (pare (apply Lines x*)))
(define (Tuple . x*) (angb (apply &cm x*)))
(define $cdot $cdot:e)
(define ex6-l (Ctx2 (: (Seq $x (Ap (Force $not) $True:l) (Mrow))) (Ap (Force $not) $x)))
(define ex6-r (Ctx2 (: (Seq $x (Ret $False:l) (Mrow))) (Ap (Force $not) $x)))
(define $runState-toggle-s (Ap (Force $runState) $toggle $s))
(define ex7-l
  (Ctx2 (: (Seq $u $True:l (Mrow)))
        (: (Seq $s (Ap (Force $not) $u) (Mrow)))
        $runState-toggle-s))
(define ex7-r
  (Ctx2 (: (Seq $u $True:l (Mrow)))
        (: (Seq $s (Ap (Force $not) $u) (Mrow)))
        (: (Seq $y (Ap (Force $not) $s) (Mrow)))
        (Ret (tu0 $s $y))))
(define ex7-q
  (Ctx2 (: (Seq $y (Ap (Force $not) $s) (Mrow)))
        (Ret (tu0 $s $y))))
(define (XiJ Th G E P Q X)
  (: Ξ (bra0 (: Th $semi0 G (_ $vdash E) (&cm P Q) $: X))))
(define $X:pl $X:cal)
(define (PlugX M) (Plug $X:pl M))
;figure 7: MAM denotational semantics for types
(define fig7
  (RLines
   (split16
    (Tab "left"
         (list (FH "效应"))
         (list (&:= (Den $emptyset) (Ang $Id $id $id))))
    (Tab "left"
         (list (FH "值类型") (&:= (Den (&times $A_1 $A_2)) (&times (Den $A_1) (Den $A_2))))
         (list (&:= (Den $alpha) (app $theta $alpha))
               (&:= (Den (_ (Variant (Ap $ell_i $A_i)) $i))
                    (: (_ (Mo "&bigcup;") $i) (&times (cur0 $ell_i) (Den $A_i)))))
         (list (&:= (Den $1) (cur0 $star))
               (&:= (Den (UT $E $C)) (Carrier (Den $C))))))
   (FH "计算类型")
   (Tab "left"
        (list (&:= (Den (Fr $A)) (: $F (Den $A)))
              (&:= (Den (&-> $A $C))
                   (Ang (^ (Carrier (Den $C)) (Den $A))
                         (: $lambda $f $c $a $. $c (^ $>>= $C) $lambda $x $. (Ap $f $x $a)))))
        (list (&:= (Den (&amp $C_1 $C_2))
                   (Ang (&times (Carrier (Den $C_1)) (Carrier (Den $C_2)))
                         (: $lambda $f $c $. (Ang (: $c (^ $>>= $C_1) (par0 (&compose $pi_1 $f)))
                                                   (: $c (^ $>>= $C_2) (par0 (&compose $pi_2 $f)))))))
              ""))))
;figure 8: MAM denotational semantics for terms
(define (Upd* g . xa*)
  (: g (bra0 (apply &cm (let loop ((l xa*))
                          (if (null? l) '()
                              (cons (: (car l) $mapsto:s (cadr l)) (loop (cddr l)))))))))
(define (Dg x) (app (Den x) $gamma))
(define fig8
  (RLines
   (FH "值项")
   (Tab #:attr* '((columnspacing "2em")) "left left left"
        (list (&:= (Dg $x) (app $pi_x $gamma))
              (&:= (Dg $unit) $star)
              (&:= (Dg (tu0 $V_1 $V_2)) (Ang (Dg $V_1) (Dg $V_2))))
        (list (&:= (Dg (Inj $ell $V)) (Ang $ell (Dg $V)))
              (&:= (Dg (Thunk $M)) (Dg $M))
              ""))
   (FH "计算项")
   (Tab #:attr* '((columnspacing "2em")) "left left"
        (list (&:= (Dg (CaseOf $V (Clause (tu0 $x_1 $x_2) $M)))
                   (app (Den $M) (Upd* $gamma $x_1 $a_1 $x_2 $a_2)))
              (: (Mtext "其中") $quad (&= (Dg $V) (Ang $a_1 $a_2))))
        (list (&:= (Dg (CaseOf $V (_ (cur0 (Clause (Inj $ell_i $x_i) $M_i)) $i)))
                   (app (Den $M_j) (Upd $gamma $x_j $a_j)))
              (: (Mtext "其中") $quad (&= (Dg $V) (Ang $ell_j $a_j))))
        (list (&:= (Dg (Force $V)) (Dg $V)) ""))
   (Tab #:attr* '((columnspacing "2em")) "left left"
        (list (&:= (Dg (Ret $V)) (app $return (Dg $V)))
              (&:= (Dg (Seq $x $M $N))
                   (&>>= (Dg $M) (: $lambda $a $. (app (Den $N) (Upd $gamma $x $a))))))
        (list (&:= (Dg (Lam $x $M)) (: $lambda $a $. (app (Den $M) (Upd $gamma $x $a))))
              (&:= (Dg (Ap $M $V)) (app (par0 (Dg $M)) (Dg $V))))
        (list (&:= (Dg (CPair $M_1 $M_2)) (Ang (Dg $M_1) (Dg $M_2)))
              (&:= (Dg (Prj $i $M)) (app $pi_i (Dg $M)))))))
(define user_defined_effects_p1
  (list
   (H2 "摘要")
   (P "我们比较用户定义计算效应的三种编程抽象的表达力: Plotkin和Pretnar的效应处理器, "
      "Filinski的单子反射, 以及定界控制. 这一比较使得对每种编程抽象的相对表达力的讨论可以精确地进行. "
      "它也表明了用户定义效应的相对表达力对一些看似正交的语言特性十分敏感. "
      "我们给出三个演算, 每种抽象一个, 它们都扩展了Levy的call-by-push-value. "
      "对每个演算, 我们给出句法, 操作语义, 一个自然的类型与效应系统, "
      "并且对效应处理器和单子反射给出一个集合论的指称语义. "
      "我们建立了它们基本的元理论性质: 安全性, 终止性, 以及在适用的情况下的可靠性和充分性. "
      "利用Felleisen的宏翻译概念, 我们证明这些抽象可以相互宏表达, 并说明了哪些翻译保持可类型化性. "
      "我们利用单子演算的充分的有限集合论指称语义证明了, 无论是单子反射还是定界控制, "
      "都无法在保持可类型化性的前提下宏表达效应处理器. "
      "只要对类型系统作简单的改动, 例如加入多态或归纳类型, 我们的论证就不再成立. "
      "我们还用Abella对我们的工作作了机械化的形式化, 作为补充.")
   (H2. "引言" #:id "sec-intro")
   (P "我们应该如何比较用户定义效应的各种抽象?")
   (P "处理计算效应 (例如文件, 终端和网络I/O, 随机数生成, 内存分配与修改) 的方式, "
      "在不同的函数式编程语言之间各不相同. Scheme和ML这样的严格语言允许这些效应出现在任何地方, "
      "而Haskell这样的语言则限制效应的使用.")
   (P "对于把计算效应纳入一门语言之所以要保持谨慎, 原因之一是这样做可能意味着放弃"
      $lambda "演算的一些最基本的性质, 例如引用透明性和合流性. "
      "失去这些性质会导致Haskell这样的惰性语言中出现不可预测的行为, 使推理程序的行为变得更难, "
      "并且限制了公共子表达式消除或代码移动这类保持正确性的变换的适用范围.")
   (P "单子 (Moggi, 1989; Spivey, 1990; Wadler, 1990) 是把效应纳入惰性语言的公认抽象. "
      "最近, Bauer &amp; Pretnar (2015) 提出使用代数效应与处理器 (Plotkin &amp; Pretnar, 2009) "
      "来组织带有用户定义效应的程序. 在这种方法中, 程序员首先声明一些代数运算, "
      "作为她将用来引发效应的句法构造, 这类似于声明新的异常. "
      "然后, 她定义效应处理器, 描述如何处理这些运算, 这类似于异常处理器. "
      "在异常发生后, 控制立即转移到外围的处理器而不会恢复; 与此不同, "
      "在运算之后, 计算可以在同一位置继续. 为了支持恢复, 处理器可以访问效应被调用之处的延续. "
      "因此, 代数效应与处理器提供了一种形式的定界控制. "
      "定界控制算子长期以来一直被用来编码效应 (Danvy, 2006). "
      "这类控制算子有许多变体, 它们之间的相互关系很微妙 (Shan, 2007), 并且往往只以民间知识的形式存在. "
      "在这里, 我们关注一对特定的算子: shift-zero和dollar (Materzok &amp; Biernacki, 2012), "
      "它们用简单类型来定型 {原注: 但既没有回答类型修改 (Asai, 2009; Kobori " "et al." ", 2016), "
      "也没有回答类型多态 (Asai &amp; Kameyama, 2007).}, 其操作语义和类型系统与效应处理器和单子最为接近.")
   (P "我们研究用户定义效应的三种不同抽象: 效应处理器, 单子, 以及定界控制算子. "
      "我们的目标是使语言设计者能够就每种抽象的相对表达力进行精确而有依据的讨论. "
      "为了比较它们, 我们以一个函数式-命令式编程的理想化演算, 即call-by-push-value (CBPV) (Levy, 2003) 为基础, "
      "用这三种抽象分别扩展它, 并配上各自相应的自然类型系统. "
      "然后我们通过严格地比较和分析这些演算来评估每种抽象的表达力.")
   (P "我们使用Felleisen的宏可表达性概念 (1991): 当一门编程语言" $L "被某个特性扩展时, "
      "如果存在一个从" (^ $L $+) "到" $L "的局部的, 句法导向的翻译 (即宏翻译), 并且它保持" $L
      "中的特性不变, 我们就说扩展后的语言" (^ $L $+) "是宏可表达的. "
      "Felleisen引入这一概念来研究Turing完全的演算的相对表达力, "
      "因为在这类上下文中, 宏可表达性比基于可计算性的表达力概念更加敏感. "
      "我们把Felleisen的方法改造到这样一种情形: 一个基础演算" $L "的一个扩展" (_^ $L $1 $+)
      "在同一基础演算" $L "的另一个扩展" (_^ $L $2 $+) "中是宏可表达的. "
      "这样做使我们能够形式化地比较用户定义效应的各种不同抽象的表达力.")
   (P "首先, 我们证明, 若不考虑类型, 这三种抽象都可以用彼此宏表达, 由此给出六个宏翻译. "
      "其中一些翻译以不那么严格的形式已为人所知, 或者已经发表, 或者是民间知识. "
      "其中一个翻译, 即在定界控制中宏表达效应处理器, 改进了先前的具体实现 (Kammar " "et al."
      ", 2013), 后者依赖于一个存放效应处理器栈的全局高阶内存单元. "
      "从单子反射到效应处理器的翻译是新的.")
   ((Figure* #:id "fig-1")
    "已有的和猜想的宏翻译. 标有" $lowast "的箭头是新的无类型直接翻译."
    fig1-svg)
   (P "我们还考察这些翻译是否保持可类型化性, 以及相反的情况: "
      "某些良类型程序的翻译是否不可类型化. 这种不可类型化性对类型系统特性的精确选择十分敏感. "
      "我们证明从定界控制到单子反射的翻译保持可类型化性. "
      "处理器类型系统与单子反射和定界控制的类型系统之间在表达力上可能存在差别, "
      "这是Kammar &amp; Pretnar (2017) 最近提出的, 他们给出了一个把" (Em "定界动态状态")
      "翻译到效应处理器演算中的直接的, 保持可类型化性的宏翻译, "
      "而已有的使用单子和定界控制的翻译则需要更复杂的技巧 (Kiselyov " "et al." ", 2006). "
      "我们证明不存在从效应处理器到单子反射的保持可类型化性的宏翻译. "
      "这一证明依赖于单子演算的指称语义. 这个集合论指称语义及其对于Filinski的多单子元语言 (2010) "
      "的充分性是另一项民间知识, 我们在这里把它形式化. "
      "我们猜想, 一个类似的证明 (尽管需要更多数学上的技巧) 可以用来证明"
      "不存在从单子演算到效应处理器的保持可类型化性的宏翻译. "
      "为此, 我们给带有类型与效应系统的效应处理器演算一个充分的集合论语义, "
      "并指出了一个单子演算会违反的关键语义不变量.")
   (P (Ref "fig-1") "总结了我们的贡献和猜想的结果. 无类型的演算出现在左边, 它们的有类型片段出现在右边. "
      "有类型演算之间没有标记的箭头表示相应的无类型演算之间的宏翻译保持可类型化性. "
      "标有" $lowast "的箭头是新的无类型直接翻译. 标有" (Q "不存在") "的箭头表示在这两个演算之间"
      (Em "不") "存在宏翻译, 甚至不存在只对良类型程序有定义的部分宏翻译.")
   (P "这些不可表达性结果对每个演算中特性的精确组合十分敏感. "
      "例如, 用归纳类型和原始递归扩展基础演算会在我们的不存在性论证中造成缺口, "
      "而且我们猜想用各种形式的多态扩展这些演算会使我们的无类型翻译保持可类型化性. "
      "事实上, Piróg " "et al." " (2019) 在我们工作的基础上, 最近证明了在一个多态的"
      (Em "按值调用") $lambda "演算的分别用效应处理器和定界控制扩展的版本之间, "
      "确实存在有类型的宏翻译. 除了标准的数据类型多态之外, 他们还依赖于多态运算 (Kammar "
      "et al." ", 2013) 以及一种新形式的回答类型多态 (Asai &amp; Kameyama, 2007). "
      "Kiselyov &amp; Sivaramakrishnan (2018) 在他们把效应处理器有类型地嵌入一个通用定界延续库的工作中, "
      "也观察到需要某种形式的回答类型多态. 为了避免在实践中实现回答类型多态, "
      "他们依赖于一种基于泛类型的编码.")
   (P "给每个演算添加特性会模糊各个抽象之间的区别. 这种敏感性意味着, "
      "在一门完整的语言中, 例如Haskell, OCaml或Scheme, 不同的抽象在实践中往往是等价的 (Schrijvers "
      "et al." ", 2019). 它也告诉我们, 有意义的相对表达力结果必须在一个严格的框架 (例如形式演算) 中陈述, "
      "在那里确切的假设和特性都是明确的. 完整的图景还远未完成, 但我们的工作为描绘它奠定了基础.")
   (P "我们用Abella证明助手 (Gacek, 2008, 2009) 中的机械化形式化来补充我们的纸笔证明, "
      "形式化的是我们工作中更偏句法的方面. 具体来说, 对每个演算, "
      "我们形式化了一个Wright &amp; Felleisen风格的进展-保持安全性定理 (1994), 以及我们的翻译的正确性定理.")
   (P "本文是先前一篇论文 (Forster " "et al." ", 2017) 的修订和扩展版本. 核心贡献如下:"
      (Ul (Li "用于效应处理器, 单子反射和定界控制的形式演算的句法和语义, 每个演算都扩展一个共同的CBPV核心, "
              "以及它们的元理论:"
              (Ul (Li "效应处理器和单子反射的集合论指称语义;")
                  (Li "效应处理器和单子反射的指称可靠性与充分性证明;")
                  (Li "单子反射的终止性证明 (其他演算的终止性证明见于已有的工作);")))
          (Li "三个无类型演算之间的六个宏翻译, 以及其中三个翻译的变体;")
          (Li "在Abella中形式化地机械化的元理论 {原注: "
              (Href "https://github.com/matijapretnar/proofs" "https://github.com/matijapretnar/proofs")
              "}, 包括:"
              (Ul (Li "进展定理和保持定理;")
                  (Li "无类型演算之间的翻译; 以及")
                  (Li "以形式化的模拟结果表述的它们的正确性证明;")))
          (Li "从定界控制到单子反射的宏翻译的可类型化性保持; 以及")
          (Li "一个证明, 说明不存在从效应处理器到单子反射或定界控制的保持可类型化性的宏翻译."))
      "此外, 本文用以下新的贡献扩展了这些贡献:"
      (Ul (Li "对Abella中的机械化元理论的扩展, 包括:"
              (Ul (Li "种类系统的形式化;")
                  (Li "到定界延续的翻译的变体; 以及")
                  (Li "可类型化性保持的证明;")))
          (Li "一份使用Abella的经验报告,"))
      "同时还更新了相关工作, 并对元理论的展开以及终止性, 充分性和不存在性证明中涉及的技术细节作了更多解释. "
      (Ref "tab-1") "总结了我们的元理论结果以及它们的Abella形式化的覆盖情况.")
   ((Table* #:id "tab-1")
    "元理论总结."
    (P (B "核心元理论"))
    (CTable
     #:attr* '((cellpadding "4"))
     (Row "" MAM EFF MON DEL)
     (Row "安全性" (Span "✓" (Ref "thm-mam-safety")) (Span "✓" (Ref "thm-eff-safety"))
          (Span "✓" (Ref "thm-mon-safety")) (Span "✓" (Ref "thm-del-safety")))
     (Row "终止性" (Ref "thm-mam-termination") (Ref "thm-eff-termination")
          (Ref "thm-mon-termination") (Ref "cor-del-termination"))
     (Row "组合性" (Ref "thm-mam-compositionality") (Ref "thm-eff-compositionality")
          (Ref "thm-mon-compositionality") "")
     (Row "可靠性" (Ref "thm-mam-soundness") (Ref "thm-eff-soundness") (Ref "thm-mon-soundness") "")
     (Row "充分性" (Ref "thm-mam-adequacy") (Ref "thm-eff-adequacy") (Ref "thm-mon-adequacy") "")
     (Row "有限指称性质" "" "" (Ref "lem-finite-denotation") "")
     (Row "延续单子" "" "" (Ref "lem-cont") ""))
    (P (B "模拟结果"))
    (CTable
     #:attr* '((cellpadding "4"))
     (Row "源 \\ 目标" EFF MON DEL)
     (Row EFF "" (Span "✓" (Ref "thm-eff-mon")) (Span "✓" (Ref "thm-eff-del")))
     (Row MON (Span "✓" (Ref "thm-mon-eff")) "" (Span "✓" (Ref "thm-mon-del")))
     (Row DEL (Span "✓" (Ref "thm-del-eff")) (Span "✓" (Ref "thm-del-mon")) ""))
    (P (B "其他翻译结果"))
    (CTable
     #:attr* '((cellpadding "4"))
     (Row (Span (TYPED DEL) "&rarr;" (TYPED MON) ": 可类型化性保持") (Span "✓" (Ref "thm-del-mon-typed")))
     (Row (Span (TYPED EFF) "&rarr;" (TYPED DEL) " &amp; " (TYPED EFF) "&rarr;" (TYPED MON) ": 不可表达性")
          (Ref "thm-nonexistence"))))
   (P "本文其余部分的结构如下. 第2–5章依次给出核心演算以及它分别用效应处理器, 单子反射和定界控制所作的扩展, "
      "连同它们的元理论性质 (" (Ref "tab-1") "). " (Ref "sec-macro")
      "给出这些演算之间的宏翻译, 它们的正确性, 以及可类型化性保持. " (Ref "sec-abella")
      "报告我们使用Abella机械化证明的经验. " (Ref "sec-conclusion") "总结全文并概述进一步的工作.")
   (P "我们在" (Ref "sec-macro") "中比较各种抽象的表达力. 我们的正面翻译结果出现在第6.1–6.6节, "
      "它们只依赖于第2–5章的第1–4部分. " (Ref "sec-nonexistence")
      "的负面翻译结果依赖于更技术性的指称元理论 (第2–5章的第5–6部分), 初读时可以跳过.")
   (H2. "核心演算: " MAM #:id "sec-mam")
   (P "我们寻求一个函数式-命令式演算, 在其中效应和高阶特性能良好地相互作用. "
      "Levy的CBPV演算正合要求 (2003): 它使我们能够统一地处理按值调用和按名调用求值策略, "
      "使理论上的展开对类ML语言和类Haskell语言都适用. 在CBPV中, 求值顺序是显式的, "
      "并且它把计算效应与高阶特性结合起来的方式给出了更简单的程序逻辑推理原则 (Plotkin &amp; Pretnar, 2008; "
      "Kammar &amp; Plotkin, 2012). 我们用类型系统扩展CBPV, 得到Kammar &amp; Plotkin的多伴随中间语言 (2012) "
      "的一个不含效应运算和强制转换的变体. 我们把得到的演算称为" (Em "多伴随元语言") " (" MAM "). "
      "之后, 第3–5章各自为每一种用户定义效应概念引入" MAM "的一个不同扩展.")
   ((Figure* #:id "fig-2")
    MAM "的句法."
    (MB fig2))
   (H3. "句法" #:id "sec-mam-syntax")
   (P (Ref "fig-2") "给出" MAM "的原始项句法, 它区分值项" $V " (数据) 和计算项" $M " (程序). "
      "我们令" (&cm $P $Q) "取遍值项和计算项的并集. 我们假定有一个可数的变量集合, 用" (&cm $x $y $..h)
      "表示其中的元素, 还有一个可数的变体构造子字面量集合, 用" $ell "表示其中的元素. "
      "单位值, 积和有限变体/和都是标准的. 一个计算可以被挂起为一个thunk " (Thunk $M)
      ", 后者可以被到处传递. 积和变体用标准的模式匹配构造来消去. "
      "在消去变体时, 抽象地讨论时我们使用元组记号, 如图中那样; 具体地讨论时使用逗号分隔的列表, "
      "如下面的例子那样. thunk可以被强制, 以恢复它们的执行. 一个计算可以简单地返回一个值, "
      "两个计算可以定序, 就像Haskell的" (Code "do") "记法那样. 函数计算对值进行抽象, 并可以被应用于值. "
      "为了把一个函数" (Lam $x $M) "作为数据传递, 必须先把它挂起为一个thunk " (Thunk (Lam $x $M))
      ". 为完整起见, 我们也包含了CBPV的二元计算积, 它涵盖了按名调用语言中从积的投影.")
   ((Example* #:id "ex-not")
    "把布尔值表示为变体, 我们可以如下定义否定:"
    (MB (&= $not (cur0 (: $lambda $b $. not-body)))))
   ((Figure* #:id "fig-3")
    MAM "的操作语义."
    (MB (split16 (Tab "left" (list (FH "帧与上下文")) (list fig3-frames))
                 (Tab "left" (list (: (FH "归约") $quad (Boxed (&~> $M $M^)))) (list fig3-red))))
    (MB (Tab "left"
             (list (: (FH "Beta归约") $quad (Boxed (&~>b $M $M^))))
             (list fig3-beta))))
   (H3. "操作语义" #:id "sec-mam-op")
   (P (Ref "fig-3") "给出" MAM "的标准结构化操作语义, 采用Felleisen &amp; Friedman (1987) 的风格. "
      "为了尽可能地复用核心定义, 我们把语义重构为" $beta "归约规则和单独一条同余规则. "
      "和往常一样, 一个" $beta "归约归约一对相匹配的引入形式和消去形式.")
   (P "我们通过" (Em "计算帧") "来分解求值上下文的定义. 在" MAM "中, 计算帧由" (Em "纯帧")
      "构成, 即纯计算的消去帧. 对每个扩展, 我们将添加另一种带效应的计算帧. "
      "我们用" $hole "表示每个帧或上下文中的洞, 它标明哪个项应该先求值, "
      "并以标准方式定义把帧和项代入洞 (" (&cm (Plug $C:cal (Plug $F:cal $hole)) (Plug $C:cal $M)) "). "
      "之后, 在每个演算中, 我们将利用" (Em "纯上下文") "来捕获延续, 即从一个控制算子延伸到最近的定界符的纯帧栈. "
      "任何项都至多能以一种方式分解为一个求值上下文和一个可" $beta "归约的项, 这使得语义是确定性的.")
   ((Example* #:id "ex-not-red")
    "在这个语义下, 我们有以下三步归约:"
    (MB (Tab "right left"
             (list (Ap (Force $not) (par0 (Ap $inj_True $unit)))
                   (: (__ $~> (Txt "(" $U ")"))
                      (Ap (par0 (: $lambda $b $. not-body)) (par0 (Ap $inj_True $unit)))))
             (list "" (: (__ $~> (Txt "(" $-> ")"))
                         (CaseOf (Ap $inj_True $unit)
                                 (curb (Tab "left"
                                            (list (Clause (Ap $inj_True $x) (Ret (par0 (Ap $inj_False $unit)))))
                                            (list (: $cm (Clause (Ap $inj_False $x) (Ret (par0 (Ap $inj_True $unit)))))))))))
             (list "" (: (__ $~> (Txt "(+)")) (Ret (par0 (Ap $inj_False $unit))))))))
   (P (B "语法糖.") " 我们在模式匹配构造中使用嵌套模式. 我们把变体构造子缩写为它们的标签, 并省略单位值, 例如"
      (&:= $True:l (Ap $True:l $unit) (Ap $inj_True $unit))
      ". 我们允许消去构造作用于任意的计算, 而不仅仅是值, 方法是 (例如) 对某个新鲜的" $x "令"
      (&:= (Ap $M $N) (Seq $x $N (Ap $M $x)))
      ", 这给出一种更可读的 (尽管是按值调用的) 外观.")
   ((Example* #:id "ex-state-mam")
    "作为贯穿全文的例子, 我们在每个演算中表达布尔状态. " (Ref "fig-4")
    "(a) 给出了我们希望写出的代码, 它翻转状态并返回原来的状态值. " (Ref "fig-4")
    "(b) 给出了我们如何在" MAM "中通过一个标准的状态传递变换做到这一点. 然后我们以初始值"
    $True:l "运行" $toggle ", 得到预期的结果:"
    (MB (&~>* (Ap (Force $runState) $toggle $True:l) (Ret (tu0 $True:l $False:l))))
    "这个变换" (Em "不是") "一个从" MAM "的带全局状态的扩展到" MAM "的宏翻译. 除了" $put "和" $get
    "的定义以外, 它还在" $toggle "的整个结构中全局地传递状态, 改变了核心的" MAM "构造. 例如, "
    (Seq $x $M $N) "变成了" (Seq (tu0 $x $s) $M^ $N^) ". 第3–5章中的每一种用户定义效应抽象"
    "都提供了一种不同的宏表达状态的手段.")
   ((Figure* #:id "fig-4")
    "用户定义的布尔状态."
    (MB (split16 (Tab "center" (list fig4a) (list (Txt "(a)")))
                 (Tab "center" (list (split16 fig4b-left fig4b-right)) (list (Txt "(b)"))))))
   ((Figure* #:id "fig-5")
    MAM "的种类和类型."
    (MB fig5))
   (H3. "类型与效应系统" #:id "sec-mam-types")
   (P (Ref "fig-5") "给出" MAM "的类型和效应. 作为三个具有不同效应概念的演算的核心演算, "
      MAM "是纯的, 唯一共有的效应是空效应" $emptyset ".")
   (P "我们包含了一个种类系统, 这在传统的CBPV中是不需要的, 在那里值和计算之间的上下文无关的区分保证了类型是良构的. "
      "与CBPV不同的两点是效应的种类, 以及用种类良好的效应" $E "对计算种类的细化. "
      "其他可用的种类是标准的值种类, 以及一个用于良构环境 (不含类型依赖) 的种类.")
   (P "我们的类型系统包含取遍值类型的类型变量, 即种类为" $Val:k "的类型 (在" (Ref "sec-mon")
      "中我们用它们来参数化地定义单子). 简单类型, 有限积和变体是标准的CBPV值类型. "
      "thunk类型带有效应标注. 计算类型包括" (Em "返回者") (Fr $A) ", 即返回一个类型为" $A
      "的值的计算, 类似于Haskell中的单子类型" (Code "Monad m ⇒ m a")
      ". 函数是计算, 并且只接受值作为参数. 为完整起见, 我们包含了CBPV的计算积, "
      "它刻画了按名调用语言中通过投影进行的积消去.")
   (P "为了保证可能含有类型变量的类型是种类良好的, 我们使用列表记号表示的类型环境, 它表示类型变量的有限集合. "
      "因此类型环境" (&:= Θ (&cm $alpha_1 $beta $alpha_2)) "实际上是集合"
      (&= Θ (SetE $alpha_1 $alpha_2 $beta)) ". 类似地, 我们对值环境也使用列表记号, "
      "值环境是从变量名的有限集合到" (Em "值") "类型集合的函数. 因此值环境"
      (&:= Γ (&cm (: $x $: $alpha) (: $f $: (&-> $alpha (Fr $alpha))))) "的定义域是"
      (&= (app $Dom Γ) (SetE $x $f)) ".")
   ((Example* #:id "ex-bit")
    "布尔值的值类型" $bit "由" (Variant (Ap (Sf "False") $1) $cm (Ap (Sf "True") $1)) "给出.")
   ((Figure* #:id "fig-6")
    MAM "的种类和类型系统."
    (MB fig6))
   (P (Ref "fig-6") "给出种类系统和类型系统. 唯一的效应 (" $emptyset ") 是种类良好的. "
      "类型变量必须出现在当前类型环境中, 并且它们总是值类型. "
      "其余的值类型和计算类型以及环境都有直接的结构性种类条件. "
      "类型为" $C "的" $E "-计算的thunk要求类型" $C "是种类良好的, 这包括了" $E
      "是种类良好的效应这一附加条件. 这个种类系统具有这样的性质: 每个有效的种类判断都有唯一的推导. "
      "值类型判断断言, 在一个类型变量环境中, 一个值项在一个良构环境下具有一个良构的值类型.")
   (P "简单类型的规则是直接的. 注意效应标注是如何在" $E "-计算类型判断和" $E "-thunk的类型之间移动的. "
      "计算类型判断的附加条件断言, 在一个类型变量环境下, 对于一个良构的效应" $E
      ", 一个计算项在一个良构环境下具有一个良构的" $E "-计算类型. "
      "变量, 值积与计算积, 变体以及函数的规则是直接的. "
      "thunk化和强制的规则保证计算的效应标注与thunk的效应标注一致. "
      $return "的规则允许我们在任何效应标注下返回一个值, 这产生了一个" (Em "可能") "效应系统: "
      "效应标注指明哪些效应可能发生, 而不规定任何特定的效应" (Em "必须") "发生. "
      "定序的规则来自于我们省略任何形式的效应强制, 子效应或效应多态的选择: 三个效应标注必须一致. "
      "更复杂的效应系统允许更大的灵活性 (Katsumata, 2014). 我们把这类扩展的精确处理留给以后的工作.")
   ((Example* #:id "ex-types-mam")
    (Ref "fig-4") "(b) 中的值具有以下类型:"
    (MB (split16
         (Tab "left"
              (list (: $not $: (U0 (&-> $bit (Fr $bit)))))
              (list (: $get $: (U0 (&-> $bit (Fr (par0 (&times $bit $bit)))))))
              (list (: $put $: (U0 (&-> $bit $bit (Fr (par0 (&times $bit $bit))))))))
         (Tab "left right"
              (list (: $toggle $:) (U0 (&-> $bit (Fr (par0 (&times $bit $bit))))))
              (list (: $runState $:) (: $U0 (par0 (&-> (U0 (&-> $bit (Fr (par0 (&times $bit $bit)))))
                                                        $bit (Fr (par0 (&times $bit $bit))))))))))
    "正如预期.")
   (H3. "操作元理论" #:id "sec-mam-op-meta")
   (P "我们现在来建立" MAM "的基本性质.")
   ((Theorem* #:id "thm-mam-safety")
    "(" MAM "安全性) " "良类型的程序不会出错: 对于所有封闭的" MAM "返回者"
    (Cj Θ (Mrow) $emptyset $M (Fr $A)) ", 要么对某个" (Cj Θ (Mrow) $emptyset $N (Fr $A))
    "有" (&~> $M $N) ", 要么对某个" (Vj Θ (Mrow) $V $A) "有" (&= $M (Ret $V)) ".")
   (P "我们已经用Abella把标准的归纳式进展-保持证明机械化了.")
   (P "我们现在来扩展已有的CBPV终止性结果 (Doczkal, 2007; Doczkal &amp; Schwinghammer, 2009). "
      "我们说一个项" $M (Em "发散") ", 并记作" (: $M $~>inf) ", 如果对每个" (&in $n $NN)
      "都存在某个" $N "使得" (: $M (^ $~> $n) $N) ". 因为操作语义是确定性的, " $N
      "是唯一的, 并且如果对所有" (&<= $1 $i $n) "有" (: $M (^ $~> $i) $N_i) ", 那么对所有"
      (&< (&<= $1 $i) $n) "有" (&~> $N_i (_ $N (&+ $i $1))) ". 当" (: $M $~/>inf) "时, 我们说" $M
      (Em "不发散") ".")
   ((Theorem* #:id "thm-mam-termination")
    "(" MAM "终止性) " "不存在无穷的归约序列: 对于所有" MAM "项"
    (Cj (Mrow) (Mrow) $emptyset $M (Fr $A)) ", 我们有" (: $M $~/>inf)
    ", 并且存在唯一的某个" (Vj (Mrow) (Mrow) $V $A) "使得" (&~>* $M (Ret $V)) ".")
   ((proof)
    "我们使用Tait的方法 (1967), 即一个一元逻辑关系, 来建立全性. 具体来说, "
    "我们定义类型的一个 (一元) 关系解释, 并建立一个基本引理. 完整的定义遵循逻辑结构, 除了以下情形. "
    "为了在返回者" (Fr $A) "上定义关系, 我们需要一个单子提升. 我们使用Hermida的博士论文 (1993) 中的提升, "
    "它被定义为包含那些在所有封闭代换下都归约为一个返回值的返回者. Forster " "et al."
    " (2019) 此后在Coq中形式化了一个类似的CBPV终止性证明; 更多细节见他们的稿件 (第6页的图12).")
   (P "我们定义" MAM "项的上下文等价, 我们将用它来陈述我们的不可表达性结果 ("
      (Ref "thm-nonexistence") "). 首先, 我们定义" (Em "基本类型") "这一子类:"
      (MB (: (Txt "(基本类型)") $quad
             (: $G (Mo "::=") $1 $bar (&times $G_1 $G_2) $bar (_ (Variant (Ap $ell_i $G_i)) $i)))))
   (P "我们还引入一些方便的记号约定. 为了统一起见, 我们令类型" $X "同时取遍值类型和" $E
      "-计算类型, 并回忆短语" (&cm $P $Q) "同时取遍值项和计算项. 形如" (Cj Θ Γ $E $P $X)
      "的判断是元判断, 当" (&= $P $V) "时它取遍值判断" (Vj Θ Γ $V $X) " (此时" (&= $E $emptyset)
      "), 当" (&= $P $M) "时它取遍" $E "-计算判断" (Cj Θ Γ $E $M $X) ".")
   (P "标准的下一步是定义良类型的" (Em "程序上下文") (PlugX $hole) "--即含有零个, 一个或多个"
      (Em "洞") "的项, 洞记作" $hole ", 不要与总是恰好含有一个洞的求值上下文" (Plug $C:cal $hole)
      "混淆. 直接定义程序上下文及其类型判断是直接的, 但繁琐而冗长. "
      "这样一个定义会有四种判断, 取决于洞接受的是值还是计算, 以及整个上下文是值类型还是计算类型. "
      "就我们的目的而言, 我们可以利用一个民间流传的简化办法, 它依赖于以下观察.")
   (P "我们只是间接地需要程序上下文" (PlugX $hole) ", 用来填入两个具有适当类型的项" (&cm $P $Q)
      ", 得到两个分量具有相同类型的序对" (Ang (PlugX $P) (PlugX $Q)) ". 考虑所有这样的序对的集合:"
      (MB (&:= (: Ξ (bra0 (&cm $P $Q)))
               (SetB (Ang (PlugX $P) (PlugX $Q))
                     (PlugX $hole) (Mtext "&nbsp;是一个良类型的外围上下文"))) "."))
   ((Example* #:id "ex-plug")
    "取" (&:= $P (par0 (Ap (Force $not) $True:l))) "和" (&:= $Q (par0 (Ret $False:l)))
    ", 我们希望在集合" (: Ξ (bra0 (&cm (par0 (Ap (Force $not) $True:l)) (par0 (Ret $False:l)))))
    "中包含:"
    (MB (split16 (angb (&cm (Lines (: (Seq $x (Ap (Force $not) $True:l) (Mrow))) (Ap (Force $not) $x))
                            (Lines (: (Seq $x (Ret $False:l) (Mrow))) (Ap (Force $not) $x))))
                 (Ang (Thunk (Ap (Force $not) $True:l)) (Thunk (Ret $False:l))))))
   (P "为了定义" $P "和" $Q "的上下文等价, 我们对" (: Ξ (bra0 (&cm $P $Q)))
      "中所有封闭的基本返回者" (Fr $G) "的序对" (Ang $M $N) "进行量化, 并要求" $M "和" $N
      "归约到相同的值. 因此, 除了把" $M "和" $N "配成对之外, 我们还需要知道它们共同的类型" $X
      " (当它们是计算时还有效应" $E "), 它们的自由变量及其类型, 即一个环境" Γ ", 以及含有" $X "和" Γ
      "中自由变量的类型环境" Θ ". 然而, 我们在任何地方都不需要提及我们把它们填入的上下文" (PlugX $hole)
      ". 由于除了" $P "和" $Q "以外我们还需要知道" (&cm Θ Γ $E) "和" $X ", 我们将不定义"
      (: Ξ (bra0 (&cm $P $Q))) ", 而是定义" (XiJ Θ Γ $E $P $Q $X) ".")
   (P "此外, " $P "和" $Q "可能是开项, 可能引发效应, 而且外围上下文可能捕获它们的某些自由变量. "
      "因此, 我们不仅考虑填充后的上下文的序对, 还考虑元组" (Ang Θ Γ $E $M $N $C) ", 其中"
      (Cj Θ Γ $E (&cm $M $N) $C) "是分别用" $P "和" $Q "填充一个上下文而产生的计算项, "
      "类似地还有元组" (Ang Θ Γ $V $W $A) ", 其中" (Vj Θ Γ (&cm $V $W) $A)
      "是值项. 然后我们就可以对其中" Θ "和" Γ "为空, 并且" (&= $C (Fr $G))
      "是基本返回者类型的元组进行量化, 因为它们代表封闭的基本上下文.")
   (P "为了给出完整的定义, 我们还需要一些额外的标准辅助定义. 我们说环境" Γ^ (Em "扩展")
      "了环境" Γ ", 并记作" (&>= Γ^ Γ) ", 如果" Γ^ "作为从标识符到值类型的部分函数扩展了" Γ
      ", 即" (&sube (app $Dom Γ) (app $Dom Γ^)) ", 并且对所有" (&in (par0 (: $x $: $A)) Γ)
      ", 我们有" (&in (par0 (: $x $: $A)) Γ^) ". 考虑在相同环境" (&cm Θ_0 Γ_0)
      "下具有相同类型" $C_0 "的任意两个计算, 即" (Cj Θ_0 Γ_0 $E_0 $M_0 $C_0) "和"
      (Cj Θ_0 Γ_0 $E_0 $N_0 $C_0) ". 定义" (XiJ Θ_0 Γ_0 $E_0 $M_0 $N_0 $C_0)
      "为具有以下闭包性质的最小集合:"
      (Ul (Li "对于所有满足" (&>= Γ^ Γ_0) "的" (&supe Θ^ Θ_0) "和" (Kj Θ^ Γ^ $Context)
              ", 我们有" (&in (Ang Θ^ Γ^ $E_0 $M_0 $N_0 $C_0) Ξ) ";")
          (Li Ξ "在类型规则下封闭, 例如:"
              (Ul (Li "对于所有" (&in (Ang Θ Γ $E $M $N $C) Ξ) ", 我们也有"
                      (&in (Ang Θ Γ (Thunk $M) (Thunk $N) (UT $E $C)) Ξ)
                      " {原注: 在类型规则下封闭使得" Ξ "中既要包含代表计算判断的元组, 也要包含代表值判断的元组.};")
                  (Li "对于所有" (&in (&cm (Ang Θ Γ $V_1 $W_1 $A_1) (Ang Θ Γ $V_2 $W_2 $A_2)) Ξ)
                      ", 我们也有:"
                      (MB (&in (angb (&cm Θ Γ (tu0 $V_1 $V_2) (tu0 $W_1 $W_2) (&times $A_1 $A_2))) Ξ)))))
          (Li "等等.")))
   ((Example* #:id "ex-plug-2")
    "回到" (Ref "ex-plug") ", 我们有:"
    (MB (Lines (Tuple $cdot $cdot $emptyset ex6-l ex6-r (Fr $bit))
               (Ang $cdot $cdot (Thunk (Ap (Force $not) $True:l)) (Thunk (Ret $False:l)) (U0 $bit))))
    "都在集合" (XiJ $cdot $cdot $emptyset (par0 (Ap (Force $not) $True:l)) (par0 (Ret $False:l)) (Fr $bit))
    "中. 作为涉及开项和类型变量的例子, 取元组:"
    (MB (Tuple $alpha $cdot $emptyset ex7-l ex7-r (Fr (par0 (&times $bit $bit)))))
    "它来自集合:"
    (MB (: Ξ (bra0 (: $alpha $semi0 (: $s $: $bit) (_ $vdash $emptyset)
                        (&cm (par0 $runState-toggle-s) ex7-q) $: (Fr (par0 (&times $bit $bit))))))))
   (P "按照这一定义的动机, 我们把" (XiJ Θ_0 Γ_0 $E_0 $M_0 $N_0 $C_0) "的每个元组的分量"
      (Ang $M $N) "称为" (Em "用" $M_0 "和" $N_0 "填充的上下文") ". 我们将用记号"
      (Ang (PlugX $M_0) (PlugX $N_0)) "表示这样用" $M_0 "和" $N_0
      "填充的上下文, 但要强调, 我们并没有单独定义上下文" (PlugX $-) ", 而只定义了填充后的上下文.")
   (P "现在我们说" (Cj Θ_0 Γ_0 $E_0 (&cm $M_0 $N_0) $C_0) "是" (Em "上下文等价的") ", 如果对于所有:"
      (MB (&in (Ang $cdot $cdot $emptyset (PlugX $M_0) (PlugX $N_0) (Fr $G))
               (XiJ Θ_0 Γ_0 $E_0 $M_0 $N_0 $C_0)))
      "以及" $V ", 我们有:"
      (MB (&<=> (&~>* (PlugX $M_0) (Ret $V)) (&~>* (PlugX $N_0) (Ret $V)))))
   (P "我们类似地定义值的上下文等价. 当" $P "和" $Q "上下文等价时, 我们记"
      (Cj Θ Γ $E (&simeq $P $Q) $X) ".")
   (H3. "指称语义" #:id "sec-mam-den")
   (P MAM "有一个直接的集合论指称语义. 先给出核心演算的语义可以简化我们后面的叙述. "
      "为此, 我们首先回顾以下关于单子的既定事实, 它们已特化并具体化到集合论的设定中.")
   (P "一个" (Em "单子") "是一个三元组" (Ang $T:r $return $>>=) ", 其中" $T:r "给每个集合" $X
      "指派一个集合" (: $T:r $X) ", " $return "给每个集合" $X "指派一个函数"
      (: (^ $return $X) $: (&-> $X (: $T $X))) ", " $>>= "给每个函数" (: $f $: (&-> $X (: $T:r $Y)))
      "指派它的" (Em "Kleisli扩张") ": 一个函数" (: $>>= $f $: (&-> (: $T:r $X) (: $T:r $Y)))
      ", 并且这三个指派满足" (Em "单子律") ", 其中约定" (: $>>= $f) "是一个后缀算子:"
      (MB (split16 (&= (par0 (&>>= (par0 (Ap $return $x)) $f)) (app $f $x))
                   (&= (par0 (&>>= $a (^ $return $X))) $a)
                   (&= (par0 (&>>= (par0 (&>>= $a $f)) $g))
                       (&>>= $a (par0 (: $lambda $x $. (par0 (&>>= (Ap $f $x) $g))))))))
      "对所有" (: $f $: (&-> $X (: $T $Y))) ", " (&in $x $X) ", " (&in $a (: $T $X)) ", 以及"
      (: $g $: (&-> $Y (: $T $Z))) ".")
   ((Example* #:id "ex-cont-monad")
    "(见Moggi 1989) 设" $R "为任意集合. " (Em $R "-延续单子") "由以下给出:"
    (MB (split16 (&:= (: $K_R $X) (^ $R (par0 (^ $R $X))))
                 (&:= (Ap $return $x) (: $lambda $k $: (^ $R $X) $. (app $k $x)))
                 (&:= (par0 (&>>= $m $f))
                      (: $lambda $k $: (^ $R $Y) $. (Ap $m (par0 (: $lambda $x $: $X $. (Ap $k (par0 (Ap (par0 (Ap $f $x)) $k))))))))))
    "众所周知, 这些定义满足单子律.")
   (P "按照Marmolejo &amp; Wood (2010), 单子" (Ang $T:r $return $>>=) "的一个" (Em $T "-代数")
      "是一个序对" (&= $C (Ang (Carrier $C) (^ $>>= $C))) ", 其中" (Carrier $C) "是一个集合, 称为"
      (Em "载体") ", 而" (^ $>>= $C) "给每个函数" (: $f $: (&-> $X (Carrier $C))) "指派它的"
      (Em "Kleisli扩张") (: (^ $>>= $C) $f $: (&-> (: $T $X) (Carrier $C))) ", 满足:"
      (MB (split16 (&= (pare (: (par0 (Ap $return $x)) (^ $>>= $C) $f)) (app $f $x))
                   (&= (pare (: (par0 (&>>= $a $g)) (^ $>>= $C) $f))
                       (: $a (^ $>>= $C) (par0 (: $lambda $y $. (par0 (: (app $g $y) (^ $>>= $C) $f))))))))
      "对所有具有适当类型的" (&in $x $X) ", " (: $f $: (&-> $X (Carrier $C))) ", "
      (&in $a (: $T $Y)) "以及" (: $g $: (&-> $Y (: $T $X))) ".")
   ((Example* #:id "ex-free-alg")
    "对每个集合" $X ", 序对" (&:= (: $F $X) (Ang (: $T $X) $>>=)) "构成一个" $T "-代数, 称为"
    (Em $X "上的自由" $T "-代数") ".")
   ((Example* #:id "ex-pare")
    "(Paré定理 1974) 令" (&:= $2:bold (SetE $True:l $False:l)) "为布尔值的集合. 对每个集合" $Y
    ", 幂集" (: $P:cal $Y) "是" $2:bold "-延续单子的一个代数的载体. 对每个函数"
    (: $f $: (&-> $X (: $P:cal $Y))) "和元素" (&in $a (^ $2:bold (par0 (^ $2:bold $X))))
    ", 我们指派子集:"
    (MB (&:= (par0 (&>>= $a $f))
             (SetB (&in $y $Y)
                   (&= (Ap $a (pare (: $lambda $x $: $X $.
                                       (LBrace (list $True:l (&in $y (app $f $x)))
                                               (list $False:l (Mtext "否则"))))))
                       $True:l))))
    "于是" (Ang (: $P:cal $Y) $>>=) "是一个" $K_2 "-代数.")
   ((Figure* #:id "fig-7")
    MAM "关于类型的指称语义."
    (MB fig7))
   (P "我们用一个指派" $theta "把" MAM "的语义参数化, 它把集合" (app $theta $alpha) "指派给" Θ
      "中的每个类型变量" $alpha ". 给定这样一个类型变量指派" $theta ", 我们给每个"
      (Ul (Li "效应: 指派一个单子" (Den (Kj Θ $E $Eff)) ", 记作"
              (Ang (_ $T:r (Den $E)) (^ $return (Den $E)) (^ $>>= (Den $E))) ";")
          (Li "值类型: 指派一个集合" (Den (Kj Θ $A $Val:k)) ";")
          (Li $E "-计算类型: 指派一个" (_ $T:r (Den $E)) "-代数" (Den (Kj Θ $C (Comp $E))) "; 以及")
          (Li "上下文: 指派集合" (&:= (Den (Kj Θ Γ $Context))
                                     (: (_ (Mo "&prod;") (&in $x (app $Dom Γ))) (Den (app Γ $x)))) ".")))
   (P (Ref "fig-7") "在类型的结构上定义了标准的集合论语义. 纯效应指称恒等单子, "
      "它把每个集合映到自身, 并且什么也不做地扩张一个函数. "
      "后面各章中的扩展语言会把更复杂的单子指派给其他效应. 类型变量的语义使用作为参数给出的类型指派. "
      "单位类型总是指称单元素集. 积类型和变体类型指称相应的集合论运算, 即笛卡尔积和无交并, "
      "因此空变体类型" (&:= $0 (cur0 (Mrow))) "指称空集. 类型为" $C "的" $E "-计算的thunk类型指称"
      (_ $T:r (Den $E)) "-代数" (Den $C) "的载体. " $A "-返回者的" $E "-计算类型指称自由" (Den $E)
      "-代数. 函数类型和积类型指称函数集合和序对集合上众所周知的代数结构 (Barr &amp; Wells, 1985, 定理4.2).")
   (P "项可以有多个类型, 例如函数" (Lam $x (Ret $x)) "有类型" (&-> $1 (: $F $1)) "和"
      (&-> $0 (: $F $0)) ", 并且类型判断可以有多类型的推导. 因此我们给出一个Curry风格的语义 (Reynolds, 1998), "
      "为类型判断推导而不是为项定义语义函数. 为了可读性, 我们常常写" (Den0 $P) "而省略" $P "的类型推导.")
   (P "项的语义函数由一个把集合指派给类型变量的指派" $theta "参数化. 它给每个良类型推导指派:"
      (Ul (Li "值项: 一个函数" (: (Den (Vj Θ Γ $V $A)) $: (&-> (Den Γ) (Den $A))) "; 以及")
          (Li $E "-计算项: 一个函数" (: (Den (Cj Θ Γ $E $M $C)) $: (&-> (Den Γ) (Carrier (Den $C))))
              ".")))
   (P (Ref "fig-8") "在推导的结构上定义了标准的集合论语义. 每个定义都接受一个" (Em "环境")
      (&in $gamma (Den Γ)) ".")
   (P "我们从值开始. 变量的语义在这个环境中查找相应的值. 单位值指称单元素集" (Den0 $1)
      "中唯一的元素. 值的序对指称它们的指称的序对. 变体构造子指称把值与构造子标签配对而得到的到无交并中的内射. "
      "thunk化指称计算所指称的载体中的元素.")
   ((Figure* #:id "fig-8")
    MAM "关于项的指称语义."
    (MB fig8))
   (P "转到计算, 每个模式匹配指称通过对被匹配值的指称进行分情况讨论而定义的函数. "
      "强制一个值指称把它在代数载体中的指称当作一个计算. 返回一个值指称把单子的单位作用于该值的指称. "
      "定序的语义使用由代数结构给出的Kleisli扩张函数"
      (: (par0 (: (^ $>>= (Den0 $C)) $f)) $: (&-> (: $T $X) (Carrier (Den0 $C))))
      ". 函数抽象指称集合论的函数定义, 应用指称集合论的求值. 序对项和投影项指称集合论的配对和投影.")
   (H3. "指称元理论" #:id "sec-mam-den-meta")
   (P "我们现在来展开我们的指称语义的基本性质. 我们的目标是建立语义的" (Em "充分性")
      ": 在相同假设下具有相等指称的良类型项是观察等价的. 在我们的集合论设定中, "
      "使用以下组合性定理和可靠性定理的证明方法是成熟的:")
   ((Theorem* #:id "thm-mam-compositionality")
    "(" MAM "组合性) " "一个项的意义只依赖于它的子项的意义: 对于"
    (XiJ Θ Γ $E $P $Q $X) "中所有用" $P "和" $Q "填充的" MAM "上下文"
    (Ang (PlugX $P) (PlugX $Q)) ", 若" (&= (Den0 $P) (Den0 $Q)) ", 则"
    (&= (Den0 (PlugX $P)) (Den0 (PlugX $Q))) ".")
   ((proof)
    "对填充后的上下文的集合" Ξ "作直接的归纳.")
   (P "为了能够表述我们在" (Ref "sec-macro") "中的模拟结果, 我们采用一个放宽的模拟变体: 令" $~>c
      "为包含" $~>b "且在项形成构造下封闭的最小关系, 因而它也包含" $~> ", 并令" $simeq_c
      "为包含" $~>b "的最小同余关系.")
   ((Theorem* #:id "thm-mam-soundness")
    "(" MAM "可靠性) " "归约保持语义: 对于每一对良类型的" MAM "项"
    (Cj Θ Γ $E (&cm $P $Q) $X) ", 若" (&simeq_c $P $Q) ", 则" (&= (Den0 $P) (Den0 $Q))
    ". 特别地, 对于每个基本类型的良类型封闭项" (Cj (Mrow) (Mrow) $emptyset $P (Fr $G))
    ", 若" (&~>* $P (Ret $V)) ", 则" (&= (Den0 $P) (Den0 $V)) ".")
   ((proof)
    "首先, 通过计算每条规则两边的指称来验证" $~>b "保持语义. 然后, 取任意一个" $beta "归约"
    (&~>b $M $N) ", 并考虑一对填充后的上下文" (Ang (PlugX $M) (PlugX $N)) ". 因为" $~>b
    "保持语义, 由组合性可得" (&= (Den0 (PlugX $M)) (Den0 (PlugX $N))) ". 因此, " $~>c
    "包含于指称等价之中, 而指称等价也是一个同余, 因此" $simeq_c "蕴涵指称等价.")
   (P "现在可以推出语义是充分的:")
   ((Theorem* #:id "thm-mam-adequacy")
    "(" MAM "充分性) " "指称等价蕴涵上下文等价: 对于所有良类型的" MAM "项"
    (Cj Θ Γ $E (&cm $P $Q) $X) ", 若" (&= (Den0 $P) (Den0 $Q)) ", 则" (&simeq $P $Q) ".")
   (P "回忆" (Ref "sec-mam-op-meta") "中统一处理值和计算的约定 "
      "{译注: 原文此处写作" (Q "第17页") ", 但这一约定实际上出现在第11页, 即本译文的"
      (Ref "sec-mam-op-meta") ".}. 在这一约定下, 充分性定理对值项和计算项都成立.")
   ((proof)
    "考虑任意两个指称等价的项" $P "和" $Q ", 一个用它们填充的封闭基本上下文"
    (Ang (PlugX $P) (PlugX $Q)) ", 并假设" (&~>* (PlugX $P) (Ret $V)) ". 由组合性 ("
    (Ref "thm-mam-compositionality") "), " (PlugX $P) "和" (PlugX $Q) "具有相等的指称. 由安全性 ("
    (Ref "thm-mam-safety") ") 和终止性 (" (Ref "thm-mam-termination") "), 对某个值" (Ret $V^)
    "有" (&~>* (PlugX $Q) (Ret $V^)) ". 于是由可靠性 (" (Ref "thm-mam-soundness") "):"
    (MB (&= (Den0 (Ret $V)) (Den0 (PlugX $P)) (Den0 (PlugX $Q)) (Den0 (Ret $V^))))
    "最后验证对于基本返回者, 指称相等蕴涵句法相等, 即可得出结论.")
   (P "作为推论, 我们得出我们的操作语义是行为良好的: 对于所有良类型的计算"
      (Cj Θ Γ $E (&cm $M $M^) $C) ", 若" (&~>c $M $M^) ", 则" (&simeq $M $M^) ".")
   ))
