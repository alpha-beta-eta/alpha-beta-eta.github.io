#lang racket
(provide cats_for_pl_p11)
(require "cats_for_pl_defs.rkt")
;local notation
;this chapter is an embedded document with its own numbering, so every id is prefixed with "a-"
(define (AEnv kind n [title #f])
  (Env kind n title #:id (string-append "a-e-" n)))
(define (ADef n [title #f])
  (Def n title #:id (string-append "a-def-" n)))
(define (AEx n)
  (Ex n #:id (string-append "a-ex-" n)))
(define (AEq n . exp*)
  (Div #:attr* `((id ,(string-append "a-eq-" n)))
       (apply MBL (format "(~a)" n) exp*)))
(define (AERef kind n) (link (string-append "a-e-" n) kind n))
(define (ADefRef n) (link (string-append "a-def-" n) "定义" n))
(define (AExRef n) (link (string-append "a-ex-" n) "练习" n))
(define (AEqRef n) (link (string-append "a-eq-" n) "式(" n ")"))
(define $Bonchi (link "a-bib-bonchi" "Bonchi et al. 2014"))
(define $Bezhanishvili (link "a-bib-bezhanishvili" "Bezhanishvili et al. 2012"))
(define (ABib id . html*)
  (keyword-apply
   P '(#:attr*) `(((id ,(string-append "a-bib-" id)) (style "padding-left: 2em; text-indent: -2em"))) html*))
(define (Boxed . html*)
  (keyword-apply Span '(#:attr*) '(((style "border: 1.5px solid; padding: 0.15em 0.5em"))) html*))
;fonts
(define $Set (Bf "Set"))
(define $Hom (Bf "Hom"))
(define-font* Sf
  ($Ob "Ob")
  ($inv "inv")
  ($assoc "assoc")
  ($natrec "natrec")
  ($inl "inl")
  ($inr "inr")
  ($suc "suc")
  ($cons "cons")
  ($nil "nil")
  ($head "head")
  ($tail "tail")
  ($fst "fst")
  ($Init "Init")
  ($Term "Term")
  ($rev "rev")
  ($fwd "fwd")
  ($bwd "bwd")
  ($DA "DA")
  ($rDA "rDA")
  ($oDA "oDA")
  ($mDA "mDA"))
(define-font* Pid
  ($a:tt "a")
  ($b:tt "b")
  ($c:tt "c"))
(define $dot:id (Mi "&sdot;"))
(define $dot (@ $dot:id))
(define $+:id (Mi "+"))
(define $and:id (Mi "&and;"))
(define $or:id (Mi "&or;"))
(define $not:id (Mi "&not;"))
(define $! (Mi "!"))
(define $:== (Mo ":&equiv;"))
(define-infix*
  (&:== $:==)
  (&hook (Mo "&hookrightarrow;")))
;algebras
(define $FX (app $F $X))
(define $FY (app $F $Y))
(define $FR (app $F $R))
(define $Ff (app $F $f))
(define $FFX (app $F (app $F $X)))
(define $F! (app $F $!))
(define $Falpha (app $F $alpha))
(define $a! (&compose $alpha $!))
(define $!a (&compose $! $alpha))
(define $idFX (_ $id $FX))
(define $inv_X (_ $inv $X))
(define $inv_Y (_ $inv $Y))
(define $list (&+ $1 (&c* $A $X)))
(define $Falg (Span $F "-代数"))
(define $Fcoalg (Span $F "-余代数"))
(define (Inv x) (^ x (&- $1)))
;coalgebras
(define $nu_Y (_ $nu $Y))
(define $nu_R (_ $nu $R))
(define $pi_X (_ $pi $X))
(define $pi_Y (_ $pi $Y))
(define $A^N (^ $A $NN))
(define $seq0 (tu0 $a_0 $a_1 $a_2 $..h))
(define $seq1 (tu0 $a_1 $a_2 $..h))
(define $id*f (&c* $id $f))
(define $id*g (&c* $id $g))
;automata
(define $Sigma (Rm "&Sigma;"))
(define $Q^S (^ $Q $Sigma))
(define $Sigma* (^ $Sigma $*))
(define $Sigma^2 (^ $Sigma $2))
(define $Sigma^3 (^ $Sigma $3))
(define $2^S* (^ $2 $Sigma*))
(define $algQ (&+ $1 (&c* $Sigma $Q)))
(define $coalgQ (&c* $2 $Q^S))
(define $Q^ (&prime $Q))
(define $q^ (&prime $q))
(define $delta^ (&prime $delta))
(define $i^ (&prime $i))
(define $F^ (&prime $F))
(define $other (tu0 $Q^ $delta^ $i^ $F^))
(define-syntax-rule (define-sub* (id x y) ...)
  (begin (define id (_ x y)) ...))
(define-sub*
  ($Q_Init $Q $Init) ($delta_Init $delta $Init) ($i_Init $i $Init) ($F_Init $F $Init)
  ($Q_Term $Q $Term) ($delta_Term $delta $Term) ($i_Term $i $Term) ($F_Term $F $Term)
  ($delta_Q $delta $Q) ($i_Q $i $Q) ($F_Q $F $Q)
  ($delta_Q^ $delta $Q^) ($i_Q^ $i $Q^) ($F_Q^ $F $Q^)
  ($DA_L $DA $LLLL) ($rDA_L $rDA $LLLL) ($oDA_L $oDA $LLLL) ($mDA_L $mDA $LLLL)
  ($eta_Q^ $eta $Q^) ($epsilon_Q $epsilon $Q)
  ($1_I $1 $I) ($1_R $1 $R)
  ($1_X $1 $X) ($1_Y $1 $Y))
(define $op:id (Sf "op"))
(define $revL (app $rev $LLLL))
(define (DAop X) (_^ X $revL $op:id))
(define $2: (OverBar $2))
(define $P* (^ $PPPP (Mi "&ast;")))
(define $P*op (^ $PPPP (: (Mi "&ast;") $op:id)))
(define (Pow X) (app $PPPP X))
(define (HomS A B) (appl (_ $Hom $Set) A B))
(define (Hom A B) (appl $Hom A B))
(define (LamT x T M) (: $lambda (@ (&: x T)) $. M))
(define $etaI (: $I $eta))
(define $etaR (: $R $eta))
(define $epsI (: $epsilon $I))
(define $epsR (: $epsilon $R))
(define (At x q) (_ (@ x) q))
;diagrams
;(Sq top-left top-right bottom-left bottom-right top left right bottom)
(define (Sq tl tr bl br t l r b #:dx [dx 120] #:w [w 50] #:wr [wr w] #:ld [ld 24] #:rd [rd 22])
  (CD (+ dx 200) 134
      `((a . ,(N 100 30 tl #:w w)) (b . ,(N (+ 100 dx) 30 tr #:w wr))
        (c . ,(N 100 104 bl #:w w)) (d . ,(N (+ 100 dx) 104 br #:w wr)))
      (E 'a 'b t) (E 'a 'c l #:side 1 #:d ld)
      (E 'b 'd r #:d rd) (E 'c 'd b #:side 1)))
;two parallel lines
(define (:equal x1 y1 x2 y2)
  (define n (vec* 2 (let ((u (vec-normalize (vec (- x2 x1) (- y2 y1)))))
                      (vec (- (vec-y u)) (vec-x u)))))
  (define p (pt x1 y1))
  (define q (pt x2 y2))
  (G (:line (pt+ p n) (pt+ q n))
     (:line (pt+ p (vec* -1 n)) (pt+ q (vec* -1 n)))))
(define (:marker id color size)
  `(marker ((id ,id) (viewBox "0 0 10 10") (refX "5") (refY "5")
            (markerWidth ,(n2s size)) (markerHeight ,(n2s size)) (orient "auto-start-reverse"))
           (path ((d "M 0 2 L 6 5 L 0 8 z") (fill ,color) (stroke ,color)))))
;a quadratic curve, drawn in one of the three styles black, gray, red
(define (:curve x1 y1 cx cy x2 y2 #:hook [hook #f] #:style [style 'black])
  (define-values (color width marker)
    (case style
      ((red) (values "#f43" "3" "a-arrow-red"))
      ((gray) (values "#aaa" "1" "a-arrow-gray"))
      (else (values "black" "1" "arrow-head"))))
  (define u (vec-normalize (vec (- cx x1) (- cy y1))))
  (define k (if hook (* 6 hook) 0))
  (G `(path ((d ,(format "M ~a ~a Q ~a ~a ~a ~a"
                         (n2s x1) (n2s y1) (n2s cx) (n2s cy) (n2s x2) (n2s y2)))
             (fill "none") (stroke ,color) (stroke-width ,width)
             (marker-end ,(format "url(#~a)" marker))))
     (if hook
         `(path ((d ,(format "M ~a ~a A 3 3 0 0 ~a ~a ~a"
                             (n2s x1) (n2s y1) (if (> hook 0) 0 1)
                             (n2s (- x1 (* k (vec-y u)))) (n2s (+ y1 (* k (vec-x u))))))
                 (fill "none") (stroke ,color)))
         (G))))
;the adjunction sign, whose bar faces the right adjoint in the direction (dx, dy)
(define (:adj x y dx dy)
  (define u (vec-normalize (vec dx dy)))
  (define n (vec (- (vec-y u)) (vec-x u)))
  (define c (pt x y))
  (define foot (pt+ c (vec* 4 u)))
  (G (:line (pt+ c (vec* -5 u)) foot)
     (:line (pt+ foot (vec* 6 n)) (pt+ foot (vec* -6 n)))))
;the diamond of adjunctions centred at (x, y)
(define (:diamond x y top left right bottom R O
                  #:style [style 'black] #:w [w 60]
                  #:R1 [R1 style] #:R2 [R2 style] #:label? [label? #t])
  (define (P dx dy) (values (+ x dx) (+ y dy)))
  (define (C x1 y1 cx cy x2 y2 #:hook [hook #f] #:style [s style])
    (:curve (+ x x1) (+ y y1) (+ x cx) (+ y cy) (+ x x2) (+ y y2) #:hook hook #:style s))
  (define (L dx dy s content)
    (:math (+ x dx) (+ y dy) #:w 50 #:h 26 #:color (if (eq? s 'red) "#f43" #f) content))
  (G (C -131 -16 -115 -100 -36 -118 #:hook -1)
     (C 131 -16 115 -100 36 -118 #:hook 1)
     (C -8 -106 -42 -44 -100 -15 #:style R1)
     (C 8 -106 42 -44 100 -15)
     (C -131 16 -115 100 -38 118)
     (C -8 106 -44 46 -100 15 #:hook 1)
     (C 8 106 44 46 100 15 #:hook -1)
     (C 131 16 115 100 38 118 #:style R2)
     (:adj (- x 76) (- y 62) 1 1)
     (:adj (+ x 76) (- y 62) 1 -1)
     (:adj (- x 76) (+ y 62) 1 -1)
     (:adj (+ x 76) (+ y 62) 1 1)
     (L -30 -38 R1 R) (L 30 -38 style O)
     (L -115 94 style O) (L 117 94 R2 R)
     (:math x (- y 122) #:w w top)
     (:math (- x 133) y #:w w left)
     (:math (+ x 133) y #:w w right)
     (:math x (+ y 122) #:w w bottom)))
;automata
(define (:state x y content #:final? [final? #f])
  (G (:circle x y 26)
     (if final? (:circle x y 22) (G))
     (:math x y #:w 40 content)))
(define cats_for_pl_p11
  (list
   (H2. #:id "ch-21" "代数与自动机")
   (P "Michael Zhang")
   (H3 #:attr* '((id "a-sec-1")) "1 代数")
   (P "在代数中有许多有趣的结构可供研究, 例如群, 环, 向量空间等等. "
      "如果我们看看一些常见代数结构的定义:"
      (Ul (Li "一个群是一个满足某些公理的元组" (tu0 $G $dot:id (Inv (@ $dummy))) ".")
          (Li "一个环是一个满足某些公理的元组" (tu0 $R $+:id $dot:id) ".")
          (Li "一个布尔代数是一个满足某些公理的元组" (tu0 $B $and:id $or:id $not:id) "."))
      "它们看起来都有点似曾相识" -- "一个载体, 通常是一个集合, "
      "后面跟着该载体上的一些运算, 满足一些公理. "
      "寻找一个涵盖所有这些结构的抽象或许会有用处.")
   (P "为了更容易地思考泛代数的抽象, 我们一开始将把工作集中在集合范畴" $Set
      "之中. 所以, 我们的载体将是" $Set "中的某个对象.")
   (P "现在, 考虑一个自函子" (func $F $Set $Set)
      ". 它有两个部分: 对于对象的作用, 这不过是一个集合函数; 以及对于态射的作用. "
      "如果我们取" $X "为输入的载体集合, 那么" $FX "本质上就是对可以用" $X
      "进行的运算的" (Em "输入") "的表示. 然后, 我们有一个态射" (func $alpha $FX $X)
      ", 称为" (Em "结构") "映射, 它定义了运算如何进行.")
   (P "例如:"
      (Ul (Li "群的单位元不依赖于任何东西, 所以我们说" (&= $FX $1)
              ", 于是态射" (func $alpha $1 $X) "不过是选出单位元, 没有其他的输入.")
          (Li "群的逆运算是一个集合函数" (&-> $X $X) ". 这翻译到我们的框架中就是" (&= $FX $X)
              ", 因而在这种情况下" (func $alpha $X $X) ".")
          (Li "群运算是一个二元的集合函数" (func $dot (&c* $X $X) $X)
              ". 我们有" (&= $FX (&c* $X $X)) ", 所以态射" (func $alpha (&c* $X $X) $X)
              "具有正确的类型.")))
   (P "但是, 这些仍然只是群的定义的各个独立的部分. 我们必须以某种方式将它们结合起来. "
      "单独一个态射" (func $alpha $FX $X) "必须表示你可能在群上采取的所有动作. "
      "一种答案是取" (&= $FX (&uplus $1 $X (&c* $X $X))) ", 其中" $uplus
      "是集合的无交并运算. 这通常写成" (&= $FX (&+ $1 $X (&c* $X $X)))
      ", 因为我们很快就会将" $Set "中的无交并推广为任意范畴中的余积.")
   (P "所以, 我们结合而成的态射" (func $alpha $FX $X)
      "本质上让我们可以选择想要进行哪种运算, 以及每种运算是如何实现的. "
      "到这里应该很清楚, 每个函子" $F "都可能有多个" (func $alpha $FX $X)
      ". 这对应于这样的概念, 即存在多个群, 多个环, 多个布尔代数, 等等.")
   (P "当然, 既然" $F "是一个函子, 它也必须具有对于态射的作用. 在"
      (&= $FX (&+ (&c* $A $X) $B)) "的情况下, 将函子应用于一个态射, 即"
      (ap $F (pare (Func $X $f $Y))) ", 其类型将是"
      (Func (&+ (&c* $A $X) $B) $Ff (&+ (&c* $A $Y) $B))
      ". 将" $Ff "想成是态射" (Func (&c* $A $X) $f_1 (&c* $A $Y)) "和"
      (Func $B $f_2 $B) "的余积或许会有帮助. "
      (TNote "原文此处将" $f_1 "和" $f_2 "的下标排在了箭头的下方, 应为笔误.")
      "对于我们将要研究的情形, 这常常是成立的, 因为常见代数的许多函子的确展现出这种性质. "
      "然而, 一般情况下它未必成立, 代数的范畴论框架允许在不同分量之间进行混合的函子. "
      "尽管如此, 我们在这份讲义的余下部分仍将使用记号" (&= $Ff (&+ $f_1 $f_2)) ".")
   ((ADef "1.1" (list $F "-代数"))
    "令" $CCCC "是一个环境范畴. 一个" $Falg "是一个序对" (tu0 $X (func $alpha $FX $X))
    ", 其中" (∈ $X (app $Ob $CCCC)) ", " $F "是一个自函子" (&-> $CCCC $CCCC)
    ", 而" (func $alpha $FX $X) ".")
   (P "这还没有涵盖群的所有性质. 我们还缺少结合律和逆元律. "
      "不幸的是, 函子" $F "主要处理的是代数中运算的类型, 也称为" (Q "签名")
      ", 所以额外的定律必须单独加以要求. "
      (Note "有另一种不同的构造, 它从一个单子生成代数, 可以把拥有这些额外的公理也囊括进来, "
            "但我们在这里不会真的去探索它.")
      "例如, 我们将群定义如下:")
   (Div
    #:attr* '((class "definition"))
    "一个群是由签名"
    (AEq "1" (&= $FX (&+ $1 $X (&c* $X $X))))
    "定义的" $Falg ", 其各个分量命名为" (li0 $e $inv $dot) ", 使得以下的图交换:"
    (CD 480 150
        `((a . ,(N 100 34 (&c* $X (@c* $X $X)) #:w 96)) (b . ,(N 380 34 (&c* (@c* $X $X) $X) #:w 96))
          (c . ,(N 100 114 (&c* $X $X) #:w 48)) (x . ,(N 240 114 $X #:w 18)) (d . ,(N 380 114 (&c* $X $X) #:w 48)))
        (Draw (:equal 154 34 326 34) (:math 240 20 $assoc))
        (E 'a 'c (tu0 $id $dot:id) #:side 1 #:d 28) (E 'b 'd (tu0 $dot:id $id) #:d 28)
        (E 'c 'x $dot #:side 1) (E 'd 'x $dot))
    (CD 400 150
        `((a . ,(N 70 34 $X #:w 18)) (b . ,(N 200 34 (&c* $X $X) #:w 48)) (c . ,(N 330 34 $X #:w 18))
          (d . ,(N 70 114 $1 #:w 18)) (x . ,(N 200 114 $X #:w 18)) (e . ,(N 330 114 $1 #:w 18)))
        (E 'a 'b (tu0 $id (_ $inv $R)) #:d 15) (E 'c 'b (tu0 (_ $inv $L) $id) #:side 1 #:d 15)
        (E 'a 'd $! #:side 1) (E 'b 'x $dot #:side 1 #:d 16) (E 'c 'e $!)
        (E 'd 'x $e #:side 1) (E 'e 'x $e))
    (CD 400 150
        `((a . ,(N 60 34 (&c* $1 $X) #:w 48)) (b . ,(N 200 34 (&c* $X $X) #:w 48)) (c . ,(N 340 34 (&c* $X $1) #:w 48))
          (x . ,(N 200 120 $X #:w 18)))
        (E 'a 'b (tu0 $e $id) #:d 15) (E 'c 'b (tu0 $id $e) #:side 1 #:d 15)
        (E 'b 'x $dot #:side 1 #:d 16)
        (Draw (:equal 84 50 184 113) (:equal 316 50 216 113)))
    (TNote "原文第二个图底部的两个态射标为" $id ", 但它们是选出单位元的态射" (func $e $1 $X)
           ", 应为笔误."))
   (P "原来, 当我们考虑由" $Falg "本身构成的范畴时, 会出现一些有趣的" $Falg
      ". 但在到达那里之前, 我们必须先定义什么是" $Falg "的态射. "
      "按照范畴论的惯例, 一个" $Falg "不过是一个底层的载体加上一些额外的数据. "
      "因此, 我们将态射定义为载体之间的函数, 连同数据之间的融贯性的证明:")
   ((ADef "1.2" (list $F "-代数态射"))
    "令" (tu0 $X $alpha_X) "和" (tu0 $Y $alpha_Y) "是范畴" $CCCC "中的两个" $Falg
    ". 那么, 一个" $F "-代数态射是一个态射" (func $f $X $Y) ", 使得以下的图交换:"
    (Sq $FX $X $FY $Y $alpha_X $Ff $f $alpha_Y #:wr 18 #:rd 13))
   ((AEx "1.1")
    "验证" $Falg "构成一个范畴.")
   (P "现在, 让我们在由上述每个群运算生成的" $Falg "的语境下解释这个交换方块."
      (Ul (Li "在单位元的情况下, 我们关注的" $FX "的分量是" (&= $FX $1) ". 所以" $FX "和" $FY
              "都求值为" $1 ", 于是" (&-> $FX $FY) "只能是" $1
              "上唯一的恒等态射. 因此, 左边坍缩了, 我们得到一个三角形:"
              (CD 260 134
                  `((a . ,(N 70 30 $1 #:w 18)) (b . ,(N 180 30 $X #:w 18)) (c . ,(N 180 108 $Y #:w 18)))
                  (E 'a 'b $alpha_X) (E 'b 'c $f) (E 'a 'c $alpha_Y #:side 1 #:d 18))
              "将其翻译到群论之中, 这意味着我们对" $alpha_Y " (即选出" $Y
              "的群单位元的函数) 的选择, 必须与将" $f "作用于" $X
              "的群单位元的结果一致. 换言之, 群同态保持单位元.")
          (Li "在逆元的情况下, " (&= $FX $X) ", 所以我们有下面的图:"
              (Sq $X $X $Y $Y $inv_X $f $f $inv_Y #:w 18 #:ld 13 #:rd 13)
              "这翻译成" (&= (&compose $inv_Y $f) (&compose $f $inv_X))
              ", 用代数的写法就是说, 对于任意的" (∈ $x $X) ", 必有"
              (&= (Inv (app $f $x)) (app $f (Inv $x))) ". 换言之, 群同态保持逆元.")
          (Li "在二元运算" $dot "的情况下, 我们有" (&= $FX (&c* $X $X))
              ", 所以我们有下面的图 (回忆一下" $F "对于态射的作用的定义):"
              (Sq (&c* $X $X) $X (&c* $Y $Y) $Y (_ $dot $X) (tu0 $f $f) $f (_ $dot $Y)
                  #:wr 18 #:ld 26 #:rd 13)
              "将其翻译到代数之中, 我们有"
              (&= (app $f (: $x (_ $d* $X) $y)) (: (app $f $x) (_ $d* $Y) (app $f $y)))
              ", 这就是群同态的主要性质.")))
   (P "如你所见, 只要用具体的群性质来实例化我们的" $F
      "-代数态射定律, 群同态的各种性质便自然而然地得出了.")
   (H4 #:attr* '((id "a-sec-1.1")) "1.1 始" $F "-代数与归纳")
   (P "我们之前说过, " $FX "构造出供" $alpha "使用的输入数据. 但这是一个相当抽象的描述. "
      "为了看一个如何使用它的例子, 考虑函子" (&= $FX (&+ $1 $X)) ". 我们可以通过给出一个"
      (func $alpha $FX $X) "来定义一个" $Falg ". 展开其类型, 我们得到" (func $alpha (@+ $1 $X) $X)
      ", 它可以分情形定义:"
      (Ul (Li (func $alpha_1 $1 $X))
          (Li (func $alpha_X $X $X))))
   (P "设我们手里有一个" (tu0 $X $alpha) ", 它在" (&= $FX (&+ $1 $X)) "的" $Falg
      "范畴中是始对象. 始对象的定义性质在于, 存在从这个" $Falg "到任何其他" $Falg "的一个"
      (link "a-def-1.2" "态射") ", 使得方块交换. 这个态射通常称为" (B "catamorphism") ".")
   (P "例如, 考虑任何其他的" $Falg (func $beta (@+ $1 $Y) $Y) ", 以及相应的"
      (li0 $beta_1 $beta_Y) ". 那么, 存在一个" (Em "唯一") "的" (func $f $X $Y)
      ", 使得这个方块交换:"
      (Sq (&+ $1 $X) $X (&+ $1 $Y) $Y $alpha $Ff $f $beta #:wr 18 #:rd 13)
      "其中" $Ff "分情形定义:"
      (Ul (Li "对于和的左侧情形, 有一个态射" (&-> $1_X $1_Y))
          (Li "对于和的右侧情形, 有一个态射" (&-> $X $Y)))
      "这个方块迫使" $f "尊重" $Falg "结构.")
   (P "在某种意义上, 上面展示的始" (tu0 $X $alpha) "代表了自然数" $NN ", "
      (TNote "原文此处写作" (tu0 $F $alpha) ", 应为笔误.")
      "而唯一态射" $f "就是自然数递归子. 回忆一下, 自然数递归子看起来大概是这样的:"
      (AEq "2" (&: $natrec (&-> (@ (&: $y_0 $Y)) (@ (func $y_s $Y $Y)) (@-> $NN $Y))))
      "如果我们将" $y_0 "的类型改为" (&-> $1_Y $Y)
      " (这是等价的, 它只是一个忽略输入的函数), 那么应该很清楚, 输入" $y_0 "和" $y_s
      "代表了" $beta "的两种情形. 所以实际上, 我们可以将其重新表述为: 给定"
      (func $beta (&+ $1 $Y) $Y) ", 即你试图产生的" $Falg
      "的定义, 你将得到唯一的态射" (&-> $NN $Y) ", 因为它是由方块所强制的.")
   ((AEx "1.1.1")
    "证明" $natrec "是使得上述方块交换的唯一态射.")
   (P "我们在这里是对自然数定义了" $natrec
      ", 但唯一的catamorphism就是递归子这一想法对于任意的" $Falg "都成立.")
   ((ADef "1.1.1" "递归子")
    "给定某个函子" $F "和一个始" $Falg (tu0 $X $alpha) ", 递归子是到任何其他" $Falg
    (tu0 $Y $beta) "的唯一" $F "-代数态射.")
   (P "这也可以推广到其他具有代数形状的结构. 事实上, " $Falg "一般可以构造归纳数据类型. "
      "例如, " $A "类型的列表就是" (&= $FX $list) ". 那么, 这个范畴中的始对象就是由以下内容定义的序对"
      (tu0 $X $alpha) ":"
      (Ul (Li $X "是所有类型为" $A "的有限列表的集合.")
          (Li (func $alpha $list $X) "则对输入分情形定义:"
              (Ul (Li "在" (app $inl $star) "的情况下, 只需输出空列表.")
                  (Li "在" (appl $inr $a $x) "的情况下, 输出头为" $a "而尾为" $x "的列表.")))))
   ((AEx "1.1.2")
    "用函子定义一些其他常见的代数结构.")
   (P "所以, 如果没有始性, 我们拥有的只不过是一个用来构造具有这种形状的一般对象的公式. "
      "但是, 没有什么真正迫使对象具有余积的形状, 或者表现良好. "
      "事实上, 始性强制了结构映射" $alpha "的自相似性, 这一点我们将在下一节看到.")
   (H4 #:attr* '((id "a-sec-1.2")) "1.2 Lambek定理")
   (P $FX "的结构与" $X "本身之间似乎有某种平行关系. 例如, 结构映射" (func $alpha $FX $X)
      "似乎恰好可以分成与" $X "本身相同的几种情形. 事实证明, 这个结构映射本身就是一个同构.")
   ((AEnv "定理" "1.2.1" "Lambek定理")
    "给定某个函子" $F "和某个" $Falg (tu0 $X $alpha) ". 如果" (tu0 $X $alpha)
    "是始对象, 那么" $alpha "是一个同构.")
   (Proof
    "我们从结构映射"
    (CD 220 50
        `((a . ,(N 50 30 $FX)) (b . ,(N 170 30 $X #:w 18)))
        (E 'a 'b $alpha))
    "开始, 它在" $Falg "的范畴中是始对象. 让我们来" (Q "使用") "这个始性, 办法是想出另一个"
    $Falg ", 作为它映射到的目标. 我们将用" $! "来表示catamorphism" -- "即从始" $Falg "出发的唯一态射."
    (Sq $FX $X $? $? $alpha $F! $! $? #:wr 18 #:rd 13)
    "我们将选择再次应用" $F "所定义的那个特定的" $Falg ":"
    (Sq $FX $X $FFX $FX $alpha $F! $! $Falpha #:w 64 #:dx 140 #:rd 13)
    "如果我们在底部再接上一个同义反复的方块, 就得到:"
    (CD 340 214
        `((a . ,(N 100 30 $FX)) (b . ,(N 240 30 $X #:w 18))
          (c . ,(N 100 107 $FFX #:w 64)) (d . ,(N 240 107 $FX))
          (e . ,(N 100 184 $FX)) (f . ,(N 240 184 $X #:w 18)))
        (E 'a 'b $alpha) (E 'a 'c $F! #:side 1 #:d 22) (E 'b 'd $!)
        (E 'c 'd $Falpha) (E 'c 'e $Falpha #:side 1 #:d 22) (E 'd 'f $alpha)
        (E 'e 'f $alpha #:side 1))
    "然后, 我们可以利用复合将方块" (Q "压扁") ", 并利用" $F "的函子性将"
    (&compose $Falpha $F!) "化简为" (app $F $a!) ":"
    (Sq $FX $X $FX $X $alpha (app $F $a!) $a! $alpha #:wr 18 #:ld 38 #:rd 26)
    "这恰恰就是" (link "a-def-1.2" $F "-代数态射的图") ", 表明" $a! "是从" $Falg (tu0 $X $alpha)
    "到其自身的态射. 既然从始对象出发的态射是唯一的, 我们知道它必须与恒等态射重合, 所以"
    (&= $a! (Id $X)) "." (Br)
    "这是我们证明的前一半. 剩下要证明的是" (&= $!a $idFX) ". 利用" (&= $a! (Id $X))
    "这一结果, 将" $F "应用于两边, 得到" (&= (app $F $a!) (app $F (Id $X)))
    ", 根据函子性, 这给出了" (&= (&compose $Falpha $F!) $idFX) ". 但是, 看看上面的这个方块:"
    (Sq $FX $X $FFX $FX $alpha $F! $! $Falpha #:w 64 #:dx 140 #:rd 13)
    "我们知道" (&= (&compose $Falpha $F!) $!a) ". 因此, " (&= $!a $idFX)
    ", 而" $alpha "是一个同构, 其逆为" $! ".")
   (P "既然" $alpha "本质上定义了由" $FX "所定义的归纳类型的" (Q "构造子")
      ", Lambek定理的一个推论就是所有的构造子都是可逆的. 例如, 我们可以导出一个" $suc
      "的逆函数, 它接受任意的" (app $suc $n) "并产生" $n ".")
   ((AEx "1.2.1")
    "证明对于任意的对象" $A ", 函子" (&= $FX (&c* $A $X)) "在" $Set
    "中没有非空的始代数. 用日常语言来说, 这是什么意思?")
   (P (Em "应用Lambek定理.") " 再次考虑列表的例子, " (&= $FX $list)
      ". 让我们用Lambek定理来导出始" $Falg ". 首先, Lambek定理告诉我们, 对于始代数而言, 必然有"
      (&cong $X $FX) ". 因此, " (&cong $X $list) ". 既然这是一个不动点, 我们可以开始展开" $X
      ", 看看会发生什么:"
      (AEq "3"
           (Tab "right center left"
                (list $X $cong $list)
                (list $ $cong (&+ $1 (&c* $A (@ $list))))
                (list $ $cong (&+ $1 (&c* $A (@+ $1 (&c* $A (@ $list))))))
                (list $ $cong $..h)
                (list $ $cong (&+ $1 (@c* $A $1) (@c* $A $A $1) (@c* $A $A $A $1) $..h))
                (list $ $cong (&+ $1 $A $A^2 $A^3 $..h))))
      "这是对于所有" $n "的" $A "的" $n "重积的并, 也就恰好是" $A "中所有长度为" $n
      "的序列的集合.")
   (H3 #:attr* '((id "a-sec-2")) "2 余代数")
   (P "我们知道, 在范畴论中将箭头反转就可以免费得到对偶的概念. "
      "将代数对偶化, 我们就得到余代数. 让我们从定义开始, 然后试着从中提取一些直觉.")
   ((ADef "2.1" (list $F "-余代数"))
    "令" $CCCC "是一个环境范畴. 一个" $Fcoalg "是一个序对" (tu0 $X $nu) ", 其中"
    (∈ $X (app $Ob $CCCC)) ", " $F "是一个自函子" (&-> $CCCC $CCCC) ", 而" (func $nu $X $FX) ".")
   (P "照例, 我们还必须定义态射:")
   ((ADef "2.2" (list $F "-余代数态射"))
    "令" (tu0 $X $nu_X) "和" (tu0 $Y $nu_Y) "是范畴" $CCCC "中的两个" $Fcoalg
    ". 那么, 一个" $F "-余代数态射是一个态射" (func $f $X $Y) ", 使得以下的图交换:"
    (Sq $X $FX $Y $FY $nu_X $f $Ff $nu_Y #:w 18 #:wr 50 #:ld 13 #:rd 25))
   (P "在代数中, 我们有这样的直觉, 即为态射" $alpha "构造某种" (Q "输入数据")
      ", 然后它代表" $X "的构造子. 与此类似, 我们想要将余代数想成从" $X
      "映出的函数, 给我们一些可能涉及" $X "的" (Em "单步") "观察数据.")
   (P "让我们来看一个或许可以巩固这种直觉的例子. 我们再次暂时在集合范畴中工作, 所以令" $X
      "是一个集合. 考虑自函子" (&= $FX $list) ". 在代数中, 这对应于类列表结构的签名.")
   (P "现在我们将看到类列表的东西的对偶是什么. 为了完成" $Fcoalg "的定义, 我们需要一个类型为"
      (func $nu $X $FX) "的结构映射, 将其展开就是" (func $nu $X $list)
      ". 在代数中, 结构映射的作用是将结构消耗为单独一个" $X ", 而在这里, " $nu "则将" $X
      "展开为其可观察的数据.")
   (P "我们的直觉告诉我们, " $X "应该是类似列表的. 所以, 设" $nu "进行情形分析, 看看我们的列表是"
      $cons "还是" $nil ". 在" $cons "的情况下, 我们返回" (&c* $A $X) ", 即分开的头和尾. 在" $nil
      "的情况下, 我们返回" $1 ". 所以, 之前的" $Falg "是在" (Em "构造") "一个列表, 而现在我们的"
      $Fcoalg "本质上是从一个列表" (Em "映出") ".")
   (P "与代数的版本相比, 这个版本可以说是将对列表的观察公理化了, 而不是构造出确切的列表结构. "
      "我们假定列表作为一个神秘对象存在, 并且能够将其分解为一个元素和" (Q "流的剩余部分")
      ", 后者仍然是那个神秘对象.")
   (P "对于余代数, 我们也有Lambek定理的一个版本:")
   ((AEnv "定理" "2.3" "余代数的Lambek定理")
    "给定某个函子" $F "和某个" $Fcoalg (tu0 $X $nu) ". 如果" (tu0 $X $nu)
    "是终对象, 那么" $nu "是一个同构.")
   ((AEx "2.1")
    "证明" (AERef "定理" "2.3") ".")
   (P "当然, 对于余代数式的列表, 我们也可以设想这样一种情况, 即有一个定义不断地返回"
      (&c* $A $X) "一侧的元素, 而从不返回" $1
      ". 在这种情况下, 列表将永远不会结束. 我们无法用以代数方式定义的数据来表述这个类型 ("
      (AExRef "1.2.1") "), 但对于以余代数方式定义的余数据 (codata), 这完全是允许的. "
      "事实上, 我们甚至可以规定流" (Em "不可能") "结束. 在这种情况下, 我们只需要使用签名函子"
      (&= $FX (&c* $A $X)) ", 选择不包含额外的" $1
      ". 对于推理像服务器这样被设计为永远运行并持续响应输入的应用, 这是有用的. "
      "在下一节中, 我们将讨论终" $Fcoalg "和余归纳.")
   (H4 #:attr* '((id "a-sec-2.1")) "2.1 余归纳与双模拟")
   (P "回忆一下, 终对象具有从每个其他对象到它的态射. 这些态射通常称为" (B "anamorphism")
      ". 为了看一个例子, 让我们再次在" $Set "中工作, 使用流函子, 其中" (&= $FX (&c* $A $X))
      ", " $A "是某个类型. 这表示元素类型为" $A "的流.")
   (P "我们可以用" (AERef "定理" "2.3") "来导出终余代数应该是什么样子. 从" (&cong $X (&c* $A $X))
      "开始, 我们可以展开若干次以得到" (&cong $X (&c* $A $A $A $..h))
      ". 这是" $A "与自身的无尽的积, 与函数空间" (&-> $NN $A)
      "是一样的. 我们也可以用函数的指数记号将其写作" $A^N ".")
   (P "接下来是定义结构映射" (func $nu_X $X (&c* $A $X))
      ". 当然, 我们在这件事上其实也没有选择" -- "它必须由终性条件得出. "
      "一个显然的选择是, 就取出头和尾, 然后将其作为序对返回.")
   ((ADef "2.1.1")
    "由" (&= $FX (&c* $A $X)) "定义的终" $Fcoalg "的结构映射是"
    (AEq "4"
         (Tab "right center left"
              (list $nu_X $: (&-> $X (&c* $A $X)))
              (list (ap $nu_X (@ $seq0)) $= (&cm $a_0 $seq1)))))
   (P "但是, 这个选择行得通吗? 我们必须检查所有的规则都得到了满足.")
   ((AEnv "引理" "2.1.2")
    "对于任意的" $Fcoalg (tu0 $Y $nu_Y) ", 存在一个态射"
    (func $f (tu0 $Y $nu_Y) (tu0 $X $nu_X)) ".")
   (Proof
    "首先, 我们必须证明对于任意的" (tu0 $Y $nu_Y) ", 的确存在一个" (func $f $Y $X)
    ". 我们的做法是从" $nu_Y "生成一个" $a "的序列. 首先, 从" (∈ $y $Y) "开始, 运行"
    (app $nu_Y $y) "以得到" (&: $y_1 (&c* $A $Y)) ". 我们将取第一个元素"
    (&: (app $head $y_1) $A) "作为第一个观察, 并保留其余的部分, 即" (&: (app $tail $y_1) $Y)
    ". 然后, 我们可以重复这个过程, 运行" (app $nu_Y (app $tail $y_1)) "以得到"
    (&: $y_2 (&c* $A $Y)) ". "
    (TNote "原文此处写作" (app $nu_Y $y_1) ", 应为笔误. 另外, 下文" (AEqRef "7") "中的" $y_1
           "指的是这里的" (app $tail $y_1) ".")
    "不断重复这个过程, 我们最终就会得到一个" $a "的无穷序列, 可以将其写作"
    (&cm $a_0 $a_1 $a_2 $..h) ". 我们将称之为" $Y "的" (Em "行为")
    ". 注意, 我们不需要依赖于" $Y "的结构是什么." (Br)
    "现在, 我们需要验证我们选择的" $f "对于之前定义的所有条件而言是表现良好的. 让我们重温"
    (ADefRef "2.2") "中的交换方块:"
    (Sq $Y (&c* $A $Y) $A^N (&c* $A $A^N) $nu_Y $f $Ff $nu_X #:w 24 #:wr 56 #:ld 13 #:rd 25)
    "将其翻译为等式, 我们得到:"
    (AEq "5" (&= (&compose $nu_X $f) (&compose $Ff $nu_Y)))
    "首先, 注意必有" (&= $Ff $id*f) ". 这是由于" $F "的函子性, 类似于我们之前的" $F
    "必须是一个余积. 所以实际上, 我们有:"
    (AEq "6" (&= (&compose $nu_X $f) (&compose (@ $id*f) $nu_Y)))
    "这要求我们证明" $nu_Y "的确产生了我们在" $nu_X "中所操纵的列表的头元素. 更直白地说, 如果我们有"
    (∈ $y $Y) ", 那么" (app $f (app $tail (app $nu_Y $y))) "必须产生与直接取" (app $f $y)
    "的尾部相同的东西. 根据定义, 这就是成立的. 用元素详细写出来, 我们有:"
    (AEq "7"
         (Tab "right center left"
              (list (app $nu_X (app $f $y)) $= (ap (@ $id*f) (@ (app $nu_Y $y))))
              (list (ap $nu_X (@ $seq0)) $= $)
              (list (&cm $a_0 $seq1) $= $)
              (list $ $= (ap (@ $id*f) (@ (app $nu_Y $y))))
              (list $ $= (appl (@ $id*f) $a_0 $y_1))
              (list $ $= (&cm $a_0 (app $f $y_1)))))
    "如上所述, " $y_1 "不过是" $y "之后的下一个序列, 所以" $f "会由它产生" (&cm $a_1 $a_2 $..h)
    ". 所以, 这个交换方块没有问题.")
   ((AEnv "引理" "2.1.3")
    (AERef "引理" "2.1.2") "中定义的态射" $f "是唯一的.")
   (P "为此, 我们需要使用与之前不同的一种推理. 我们将不得不使用" (B "余归纳")
      ", 它与归纳对偶, 非常适合处理像流这样的余数据.")
   (Proof
    "设我们有尊重方块的" (func $g $Y $A^N) ". 我们想要证明" (&= $f $g) ". 从外延上说, 这意味着" $f
    "和" $g "作为函数在所有输入上产生相同的输出. 现在, " $g "是一个未知的函数, 但它具有形状"
    (&-> $Y $A^N) ", 所以我们知道它产生一个" $a "的无穷流. 此外, 我们知道:"
    (Sq $Y (&c* $A $Y) $A^N (&c* $A $A^N) $nu_Y $g $id*g $nu_X #:w 24 #:wr 56 #:ld 13 #:rd 28)
    "它说的是" (&= (&compose $nu_X $g) (&compose (@ $id*g) $nu_Y)) ". 这意味着至少由" $g
    "产生的序列的第一个元素必须是由" $nu_Y "选出的. 否则, "
    (app $id (app $head (app $nu_Y $y))) "就不会产生与" (app $head (app $nu_X (app $g $y)))
    "相同的结果. 因此, 序列的第一个元素必须是" (app $head (app $nu_Y $y)) "." (Br)
    "然后, 关于序列的尾部, 我们想要余归纳地论证它必须遵循相同的形状. 具体来说, 令"
    (&= (app $nu_Y $y) (tu0 $a_0 $y^)) ". 沿着右上的路径, 我们可以看到结果的尾部是" (app $g $y^)
    ". 既然" $g "是未知的, 我们还不能真正说出这是什么, 但我们可以看看左下的路径, "
    "它告诉我们结果的尾部必须是" (app $tail (app $g $y)) ", 因为提醒一下, 我们的" $nu_X
    "正是将一个序列" $A^N "分成其" $head "和" $tail "两个部分. 这告诉我们"
    (&= (app $g $y^) (app $tail (app $g $y))) ", 而这正是我们所期望的." (Br)
    "所以, 将这与" $f "放在一起, 我们知道" (app $head (app $f $y)) "和" (app $head (app $g $y))
    "的结果都是" (app $fst (app $nu_Y $y)) ". 所以, " (app $f $y) "和" (app $g $y)
    "在这个部分上是一致的. 对于尾部, 我们知道" (&= (app $tail (app $g $y)) (app $g $y^))
    ". 原来, 由于我们定义" $f "的方式, 这对于" $f "也成立: "
    (&= (app $tail (app $f $y)) (app $f $y^)) ". 因此, 要确定是否有"
    (&= (app $tail (app $f $y)) (app $tail (app $g $y))) ", 只需证明"
    (&= (app $f $y^) (app $g $y^)) ". 但既然" $y^ "与" $y "恰好是自相似的, 根据余归纳, 我们知道"
    (&= (app $f $y^) (app $g $y^)) ".")
   (P "在上面的证明中, 我们使用函数外延性来证明" $f "和" $g "相等. 但是, 为了证明两个余代数是"
      (Q "相同") "的, 使用一种较弱的等价概念往往更为方便. 一个经典的例子是自动机, "
      "我们将在后面的章节看到更多关于它的内容. 两个自动机刻画相同的语言 (产生相同的转移), "
      "却有着不同的, 无法调和的状态, 这是完全合理的. 为此, 我们将引入双模拟.")
   ((ADef "2.1.4" "流的双模拟")
    "令" (tu0 $X $nu_X) "和" (tu0 $Y $nu_Y) "是" $Fcoalg ", 其中" (&= $FX (&c* $A $X)) ". 令" $R
    "是" $X "和" $Y "之间的一个关系" -- "具体来说, " (&sub $R (&c* $X $Y)) ". " $R "是一个"
    (B "双模拟") ", 当且仅当对于任意的" (∈ (tu0 $x $y) $R) ":"
    (AEq "8" (&conj (&= (app $head $x) (app $head $y))
                    (∈ (tu0 (app $tail $x) (app $tail $y)) $R))))
   (P "此时, 我们说" $X "和" $Y "是" (B "双模拟等价的")
      ". 这看起来有点像我们在唯一性证明中所作的推理的一个更一般化的版本, 只是相等被换成了关系" $R
      ". 但是, 这种推理仍然是特定于流的, 而且相对来说是特设的. "
      "我们不希望非得为每个想要分析的类型都制定任意的双模拟条件.")
   (P "事实证明, 如果我们把所有专门与流有关的东西都抽象掉, 就可以得到一个更加一般的双模拟概念.")
   ((ADef "2.1.5" "Aczel-Mendler双模拟")
    "令" $CCCC "是一个具有积的范畴, 而" (func $F $CCCC $CCCC) "是一个自函子. 令"
    (tu0 $X $nu_X) "和" (tu0 $Y $nu_Y) "是" $Fcoalg ". 令" $R "是积对象" (&c* $X $Y)
    "的一个子对象, 带有投影态射" $pi_X "和" $pi_Y ", 使得存在一个态射" (func $nu_R $R $FR)
    ", 使得以下的图交换:"
    (CD 380 140
        `((x . ,(N 60 30 $X #:w 18)) (r . ,(N 190 30 $R #:w 18)) (y . ,(N 320 30 $Y #:w 18))
          (fx . ,(N 60 108 $FX)) (fr . ,(N 190 108 $FR)) (fy . ,(N 320 108 $FY)))
        (E 'r 'x $pi_1 #:side 1) (E 'r 'y $pi_2)
        (E 'x 'fx $nu_X #:side 1 #:d 16) (E 'r 'fr $nu_R #:d 16) (E 'y 'fy $nu_Y #:d 16)
        (E 'fr 'fx (app $F $pi_1) #:d 16) (E 'fr 'fy (app $F $pi_2) #:side 1 #:d 16)))
   (P "让我们快速地在之前的" (ADefRef "2.1.4") "的语境下再来理解一下这个定义. 我们有某个关系" $R
      ", 它是积的一个子对象. 这恰好对应于" (&sub $R (&c* $X $Y))
      ". 对此的粗略解释是, 在当前状态下, " $X "和" $Y "通过" $R "相关联.")
   (P "然后, 我们有对象" $FR ", 它是积通过" $F "的提升. 所以对于流而言, 既然"
      (&= $FX (&c* $A $X)) ", 我们有" (&sub $FR (&c* (@c* $A $X) (@c* $A $Y)))
      ". 注意, 这个部分完全由具体的" $F "与关系的相互作用所决定. 提升操作" $nu_R
      "不过是在左右两侧逐分量地调用" $head "和" $tail ". 然后, 投影算子" (app $F $pi_1)
      "会分别抓取各个分量并将它们变成一个积, 而" (app $F $pi_2) "则为" $FY "做相应的事情.")
   (P "和之前一样, 交换方块本质上迫使我们采取这种逐分量的动作.")
   ((AEx "2.1.1")
    "对于任意的" $F ", " $Falg "的范畴都有始对象吗? 对于任意的" $F ", " $Fcoalg "的范畴都有终对象吗?")
   (H3 #:attr* '((id "a-sec-3")) "3 自动机")
   (P "到目前为止, 我们一直在大量地与流打交道, 所以从这里开始, 我们将引入一些更丰富的余代数, "
      "它们在其他领域中有应用. 自动机是余代数在实践中的一个经典例子. 从高层次来看, "
      "一个自动机就是一个状态机, 它具有状态以及状态之间的转移. 它有" (Q "接受")
      "状态的概念, 这种状态允许机器以成功作为响应. 这常常用于识别语言, "
      "例如编译器开发中的语法分析, 但也用于网络协议和硬件状态机.")
   (P "我们将会看到如何用代数和余代数来抽象自动机, "
      "然后用我们的定义详细推演Brzozowski最小化算法的一个推广, "
      "以便看到如何利用代数与余代数的对偶性来实现最小化. 让我们从自动机的形式定义开始.")
   ((ADef "3.1" "确定性自动机")
    "对于某个字母表" $Sigma ", 一个" (B "确定性自动机 (DA)") "是一个四元组"
    (tu0 $Q $delta $i $F) ":"
    (Ul (Li $Q ", 一个状态的集合")
        (Li (func $delta (&c* $Q $Sigma) $Q) ", 一个转移映射")
        (Li (∈ $i $Q) ", 一个初始状态")
        (Li (&sube $F $Q) ", 终止状态")))
   (P "从视觉上, 我们可以像这样表示一个自动机:"
      (diagram 440 190
               (:math 40 100 #:w 50 "开始")
               (:arrow (pt 64 100) (pt 107 100))
               (:state 136 100 $q_0) (:state 256 100 $q_1) (:state 376 100 $q_2 #:final? #t)
               (:arrow (pt 162 100) (pt 227 100)) (:math 195 87 #:w 20 $b:tt)
               (:arrow (pt 282 100) (pt 347 100)) (:math 315 87 #:w 20 $c:tt)
               (:path "M 243 77.5 C 222 30 290 30 270.5 75" #:arrow? #t) (:math 256 28 #:w 20 $b:tt)
               (:path "M 156 117 Q 256 185 353.5 119" #:arrow? #t) (:math 256 165 #:w 20 $a:tt))
      "这幅图表示的形式的自动机定义为"
      (tu0 (setE $q_0 $q_1 $q_2) (setE $a:tt $b:tt $c:tt) $delta $q_0 (setE $q_2))
      ", 其中" $delta "进行如下映射:"
      (Ul (Li (&\|-> (tu0 $a:tt $q_0) $q_2))
          (Li (&\|-> (tu0 $b:tt $q_0) $q_1))
          (Li (&\|-> (tu0 $b:tt $q_1) $q_1))
          (Li (&\|-> (tu0 $c:tt $q_1) $q_2))
          (Li "所有其他的状态组合都会归结为一个隐式的" (Q "错误") "状态 (它也会在" $Q
              "之中), 它只有回到自身的转移. 它不出现在终止状态的集合" $F
              "之中. 在这份讲义中, 我们实际上可以放心地忽略它的存在, "
              "不过在形式上我们应该在心中记下这种出错的行为, 因为" $delta "不是一个部分函数.")))
   (P "双圆圈意味着" $q_2 "是一个终止状态, 换言之, " (∈ $q_2 $F)
      ". 这个自动机将识别这样一个语言, 它由恰好为" (Code "a") "的字符串, 或者任意非零个" (Code "b")
      "后跟一个" (Code "c") "的字符串构成. 这通常用简练的正则表达式句法写成" (Code "a|(b+)c") ".")
   (P "形式地说, 一个语言" $LLLL "不过是一系列由字母表" $Sigma
      "中的符号构成的字符串. 一个自动机" (B "识别") "一个语言, 如果对于该语言中的每个字符串" $s
      ", 让" $s "在自动机中运行都会得到一个终止状态.")
   (P "还有一种允许非确定性转移的变体" -- "例如, 它会允许同一个状态有多个带有相同转移的箭头. "
      "这种机器称为" (Em "非确定性") "自动机.")
   ((ADef "3.2" "非确定性自动机")
    "对于某个字母表" $Sigma ", 一个" (B "非确定性自动机") "是一个四元组"
    (tu0 $Q $delta $i $F) ":"
    (Ul (Li $Q ", 一个状态的集合")
        (Li (Boxed (func $delta (&c* $Q $Sigma) (Pow $Q)) ", 一个转移映射"))
        (Li (∈ $i $Q) ", 一个初始状态")
        (Li (&sube $F $Q) ", 终止状态")))
   (P $delta "是与DA的定义唯一的不同之处. 它不再只转移到一个状态, 而是可能转移到任意数目的状态. "
      "如果沿着字符串的符号有某一条路径能够导致接受, "
      "那么非确定性自动机就会接受语言中的这个字符串.")
   (P "传统上, 人们会使用像幂集构造这样的算法将非确定性自动机转换为确定性的, "
      "其中你要考虑经过某个特定的转移后可能得到的所有状态的集合. "
      "也有一些直接对非确定性自动机进行求值而无需先进行转换的方法, "
      "因为转换可能会使得所得的DA中的状态发生爆炸 (" (app $O (^ $2 $n)) ").")
   (P "在本节中, 我们将考虑一个关于自动机的特定问题: 在某种意义上, 一个NFA可能不是最小的. "
      "例如, 考虑这个自动机:"
      (diagram 440 130
               (:state 40 90 $q_0 #:final? #t) (:state 160 90 $q_1) (:state 280 90 $q_2) (:state 400 90 $q_3)
               (:arrow (pt 66 90) (pt 131 90)) (:math 99 77 #:w 20 $a:tt)
               (:arrow (pt 186 90) (pt 251 90)) (:math 219 77 #:w 20 $a:tt)
               (:arrow (pt 306 90) (pt 371 90)) (:math 339 77 #:w 20 $a:tt)
               (:path "M 378 76 Q 220 -8 65 75" #:arrow? #t) (:math 220 20 #:w 20 $a:tt))
      "你可以很容易地想象将所有这些状态坍缩为单独一个结点. 由于这个原因, "
      "有好几种最小化算法. 一个著名的算法归功于Brzozowski, 它先将NFA反转, "
      "用幂集构造将其确定化, 然后再次将其反转. 在接下来的这一节中, 我们将考察 (" $Bonchi
      ") 的一种范畴论方法, 以表明为什么这是可行的, 具体来说是针对确定性自动机的情形.")
   (H4 #:attr* '((id "a-sec-3.1")) "3.1 自动机的范畴")
   (P "为了将自动机范畴化, 我们首先必须确定一个范畴. 我们希望对象是自动机, 所以我们必须定义一些态射.")
   ((ADef "3.1.1" "自动机态射")
    "对于某个字母表" $Sigma ", 两个自动机" (tu0 $Q_1 $delta_1 $i_1 $F_1) "和"
    (tu0 $Q_2 $delta_2 $i_2 $F_2) "之间的态射定义为一个函数" (func $f $Q_1 $Q_2)
    ", 使得以下条件成立:"
    (Ul (Li $f "与转移映射交换, 或者换言之, 对于任意的" (∈ $s $Sigma) ", 这个方块交换:"
            (Sq $Q_1 $Q_2 $Q_1 $Q_2 $f (appl $delta_1 $dummy $s) (appl $delta_2 $dummy $s) $f
                #:w 24 #:ld 34 #:rd 34))
        (Li $f "保持初始状态, 或者换言之" (&= (app $f $i_1) $i_2))
        (Li $f "保持终止状态, 或者换言之, 对于所有" (∈ $q $F_1) "有" (∈ (app $f $q) $F_2))))
   (P "因此, 我们可以构成一个DA的范畴:")
   ((ADef "3.1.2" (list "确定性自动机的范畴" $DA_L))
    "对于某个字母表" $Sigma "和该字母表上的语言" $LLLL ", 范畴" $DA_L "定义为这样的范畴, 其中:"
    (Ul (Li "对象是识别语言" $LLLL "的DA")
        (Li "态射如" (ADefRef "3.1.1") "中所定义")))
   (P "范畴本身由语言" $LLLL "参数化, 这一点很重要, 因为态射需要保持语言. "
      "如果不是这样, 那么我们根本就不可能有始对象或终对象" -- "这本质上会要求所有的自动机都识别相同的语言, "
      "而情况并非如此. 这样的范畴仍然存在, 并且事实上" $DA_L
      "就是那个范畴的一个子范畴, 但它对我们没有用处.")
   ((Env "评注")
    "我们可以从范畴论上将DA" (Em "既") "刻画为代数, 又刻画为余代数. 作为代数, 它使用签名函子"
    (AEq "9" (&= (app $F $Q) $algQ))
    "为了将自动机表示为代数, 我们需要一个类型为" (func $alpha $algQ $Q) "的结构映射. "
    (&-> $1 $Q) "的部分代表初始状态, 因为它不接受输入, 而" (&-> (&c* $Sigma $Q) $Q)
    "是转移映射的类型" -- "它接受一个转移符号和一个状态, 并输出下一个状态." (Br)
    "作为余代数, 它可以用以下签名函子来刻画:"
    (AEq "10" (&= (app $F $Q) $coalgQ))
    "对于余代数的情形, 我们需要一个结构映射" (func $nu $Q $coalgQ) ". 对于任意的输入状态"
    (∈ $q $Q) ", 输出的" $Q^S "部分代表输入状态可以转移到的所有可能的状态, 而" $2
    "指的是每个状态上的一个标签, 如果该状态是终止状态, 它就被赋值为" $1 ", 否则就被赋值为" $0 ".")
   (H4 #:attr* '((id "a-sec-3.2")) "3.2 自动机的最小性")
   (P "接下来, 让我们考虑" $DA_L "的始对象和终对象. 我们想要确定某个自动机, 它识别" $LLLL
      ", 并且具有到每个其他自动机的态射. 有一个相当平凡的" (Q "最大")
      "对象可以让我们做到这一点, 那就是将每一个可能的单词都添加为一个状态.")
   (P "形式地说, 让我们定义这个自动机:")
   ((ADef "3.2.1" (list $DA_L "的始对象"))
    "定义始自动机" $Init "如下:"
    (Ul (Li $Q_Init "定义为" $Sigma* ", 即字母表" $Sigma "上的所有字符串的集合")
        (Li (func $delta_Init (&c* $Q $Sigma) $Q) "不过是将当前运行到的状态的字符串与转移符号拼接起来")
        (Li $i_Init "是对应于空字符串的状态")
        (Li $F_Init "是对应于" $LLLL "中所有字符串的状态")))
   (P "当然, 我们必须证明它的确是始对象.")
   ((AEnv "定理" "3.2.2")
    "上面描述的自动机是" $DA_L "中的始对象.")
   (Proof
    "考虑某个其他的自动机" $other ". 我们必须定义一个从" $Init "到这个自动机的态射." (Br)
    "首先, 定义" (func $f $Q_Init $Q^) ". 对于每个状态" (∈ $q $Q_Init) ", 都有一个相应的字符串"
    (∈ $s $Sigma*) ". 我们将定义" $f "通过运行" $Q^ "来将" $s "映射到" $Q^ "中的一个状态"
    -- "换言之, 从" $i^ "开始, 对" $s "的每个符号用" $delta^
    "对其进行变换, 然后返回它最终落在的状态." (Br)
    "我们必须证明" $f "与转移映射交换, 或者换言之, 对于任意的符号" (∈ $t $Sigma) ":"
    (AEq "11" (&= (&compose $f (appl $delta_Init $dummy $t)) (&compose (appl $delta^ $dummy $t) $f)))
    "令" (∈ $q $Q_Init) "是" $Init "中的一个任意的状态, 而" (∈ $s $Sigma*)
    "是相应的字符串. 那么, 我们试图证明的是"
    (&= (app $f (appl $delta_Init $q $t)) (appl $delta^ (app $f $q) $t)) ". 既然" $delta_Init
    "是由拼接定义的, 在左边我们有" (&= (app $f (appl $delta_Init $q $t)) (app $f (&+ $s $t)))
    ". 既然" $f "不过是迭代地运行" $delta^ ", " (Em "根据") $f (Em "的定义") "这其实就是成立的." (Br)
    "证明" $f "也保持初始状态和终止状态是平凡的." (Br)
    "为了证明" $f "是唯一的这样的态射, 假设有" (func $g $Q_Init $Q^) ". 我们需要证明对于任意的状态" $q
    ", 有" (&= (app $f $q) (app $g $q)) ". 既然状态与所有的字符串" $Sigma*
    "一一对应, 对字符串进行归纳. 对于空字符串, 相应的状态是初始状态, "
    "而根据对自动机态射的要求, 它是被保持的. 因此, "
    (&= (app $f $i_Init) (app $g $i_Init) $i^) "." (Br)
    "对于归纳情形, 假设" (&= (app $f $q) (app $g $q)) ". 然后, 对于任意的符号" (∈ $t $Sigma)
    ", 找出对应于拼接" (&+ $s $t) "的状态 (再次令" $s "是对应于" $q "的字符串). 我们必须证明"
    (&= (app $f (&+ $s $t)) (app $g (&+ $s $t))) ". 根据交换方块, 我们可以将这个性质改写为"
    (&= (appl $delta^ (app $f $q) $t) (appl $delta^ (app $g $q) $t)) ". 既然根据归纳假设有"
    (&= (app $f $q) (app $g $q)) ", 等式两边是相同的.")
   (Proof
    #:name "另一种证明"
    "注意, 自动机具有代数的行为. 用" (AERef "定理" "1.2.1") "推出结构映射" (&-> $algQ $Q)
    "必须是一个同构, 所以:"
    (AEq "12" (&cong $Q $algQ))
    "将其展开, 我们得到"
    (&cong $Q (&+ $1 (&c* $Sigma (@+ $1 (&c* $Sigma (@+ $1 (&c* $Sigma $..h)))))))
    ", 它可以化简为" (: (&+ $1 $Sigma $Sigma^2 $Sigma^3) $..h) ". 这恰好就是" $Sigma*
    -- "取自字母表的所有长度的所有字符串. "
    (Note "事实上, 这种方法可以用来导出始自动机. 我直到写完前一个证明之后才意识到这一点... "
          "不过, 我还是把原来的证明留了下来, 因为它实际上定义了态射所需的函数."))
   (P "这个态射的大致设计是, 对于某个任意的自动机" $Q ", 我们运行" $Sigma*
      "中每个可能的字符串, 看看通过" $Q "能够到达哪些状态, 并将其刻画在单独一个函数" $f "之中.")
   (P "我们特别感兴趣的是每个状态都可达的自动机. 这意味着状态之中没有冗余"
      -- "如果你有某个不是终止状态的冗余状态, 那么仅仅运行" $delta
      "直到完成就会完全错过那个状态, 从而将其排除在从始自动机出发的态射的像之外. "
      "我们用以下定义来刻画这一点:")
   ((ADef "3.2.3" "可达自动机")
    "一个自动机" $Q "是" (B "可达的") ", 如果从始自动机出发的唯一态射" (&-> $Init $Q)
    "是一个满态射.")
   (P "在集合中, 满态射 (集合函数) 刻画了满射性的概念, 这意味着陪域的每个元素都有一个原像. "
      "既然自动机本质上是带有更多结构的集合, 一个态射是满的也就刻画了相同的概念, "
      "在自动机中这对应于每个状态都被态射所到达. "
      "如果这个性质对于从始自动机出发的态射成立 (记住, 它会让每个可能的字符串在自动机中运行), "
      "我们就知道每个状态都被用到了, 这便刻画了我们想要的可达性.")
   (P "在余代数的一侧有类似的构造. 我们可以想象一个终自动机, 它具有从任何其他自动机进入它的态射. "
      "对于某个任意的自动机" $Q ", 我们会设想态射的结果应该是对" $Q "中状态的某种" (Em "观察")
      ". 所以, 终自动机应该是关于" $DA_L "中所有可能的自动机的一种总体的观察.")
   ((ADef "3.2.4" (list $DA_L "中的终对象"))
    "终自动机" $Term "定义为:"
    (Ul (Li $Q_Term "是" $Sigma* "的所有可能的子集的集合. 这代表对于这个字母表而言可能被识别的所有语言.")
        (Li (func $delta_Term (&c* $Q $Sigma) $Q) "将每个" (∈ (tu0 $q $s) (&c* $Q $Sigma))
            "映射到代表消耗前缀" $s "之后语言的剩余部分的状态. 这也称为" (Em "Brzozowski导数") ".")
        (Li $i_Term "是语言" $LLLL ".")
        (Li $F_Term "是所有包含空字符串" $epsilon "的语言的集合.")))
   (P "盯着这个定义看, 你或许多少能理解为什么它可以刻画所有的观察, "
      "但让我们通过实际证明终性来将其具体化.")
   ((AEnv "定理" "3.2.5")
    "上面描述的自动机是" $DA_L "中的终对象.")
   (Proof
    "这个证明与始对象的证明大体上是一脉相承的. 因此, 为了简洁起见, 我们将跳过其中的一些部分. "
    "相信我就好&#128521;." (Br)
    "考虑某个其他的自动机" $other ". 我们现在将定义" (func $f $Q^ $Q_Term) ". 对于任意的状态"
    (∈ $q $Q^) ", 我们将考虑与" $Q^ "具有相同的状态和转移, 但以" $q
    "为初始状态的自动机. 这个自动机所识别的语言将是一个字符串的集合, 它是" $Sigma*
    "的一个子集. " (TNote "原文此处写作" $2^S* "的子集, 应为笔误.") "这个语言就是" $f "的输出." (Br)
    "验证" $f "保持初始状态和终止状态以及转移映射, 这个练习留给读者.")
   ((AEx "3.2.1")
    "验证" $f "满足作为一个" $DA_L "-态射的要求.")
   (Proof
    #:name "另一种证明"
    "和之前一样, 注意到" $DA_L "是余代数式的, 并使用" (AERef "定理" "2.3") ". 结构映射"
    (func $nu $Q $coalgQ) "必须是一个同构, 所以:"
    (AEq "13" (&cong $Q $coalgQ))
    "将其展开, 我们得到"
    (AEq "14"
         (let* ((dots (@ $..h))
                (in (&c* $2 (^ dots $Sigma)))
                (2^S (^ $2 $Sigma)) (2^S2 (^ $2 $Sigma^2)) (2^S3 (^ $2 $Sigma^3)))
           (Tab "right center left"
                (list $Q $cong (&c* $2 (^ (pare (&c* $2 (^ (pare in) $Sigma))) $Sigma)))
                (list $ $= (&c* $2 2^S (^ (pare in) $Sigma^2)))
                (list $ $= (&c* $2 2^S 2^S2 (^ dots $Sigma^3)))
                (list $ $= (&c* $2 2^S 2^S2 2^S3 $..h))
                (list $ $= (^ $2 (&+ $1 $Sigma $Sigma^2 $Sigma^3 $..h)))
                (list $ $= $2^S*))))
    "因此, " $2^S* "就是终自动机的状态空间.")
   (P "这个态射的大致设计是, 在" $Term "之中, 我们将自动机映射到它所识别的语言. 在这个意义上, "
      "这个态射刻画了所有可能被自动机识别的字符串的行为.")
   (P "这刻画了另一个重要的性质, 即每个状态都是相异的. 如果没有这个性质, "
      "你可能会有两个识别相同后缀语言的状态. 那就不怎么最小了. 就最小性而言, "
      "我们特别关心的是没有可以直接合并的重复状态. 这可以由可观察性的定义来刻画, 它与"
      (ADefRef "3.2.3") "对偶:")
   ((ADef "3.2.6" "可观察自动机")
    "一个自动机" $Q "是" (B "可观察的") ", 如果进入终自动机的唯一态射" (&-> $Q $Term)
    "是一个单态射.")
   (P "再次与集合作比较, 一个集合函数是单的, 如果它是单射性的, "
      "或者说相异的输入映射到相异的输出. 因此, " $DA_L
      "中的一个态射是单的, 如果它将相异的输入状态映射到相异的输出状态. "
      "如果我们的输出状态是终自动机, 那么两个状态映射到同一个输出状态就意味着它们识别相同的语言, "
      "而这就意味着它们是重复的.")
   (P "将这些放在一起, 我们终于可以定义什么是最小自动机了:")
   ((ADef "3.2.7" "最小自动机")
    "一个自动机" $Q "是" (B "最小的") ", 如果它既是" (link "a-def-3.2.3" "可达的") "又是"
    (link "a-def-3.2.6" "可观察的") ".")
   (P "可达性强制没有状态可以被删除, 而可观察性强制没有状态可以被合并, "
      "至少是在不改变所识别的语言的情况下. "
      "这些是在不改变语言的前提下缩减自动机的仅有的两种方式. "
      "这个断言可以由以下事实来辩护: 上面使用的最小化的定义, "
      "与通过满-单分解定义的余代数的最小化定义相吻合 (" $Bezhanishvili ").")
   (P "在计算方面, 可达性的算法计算相当平凡" -- "只需遍历状态机并收集所有访问过的状态. "
      "另一方面, 可观察性要求按等价类取商, 而这涉及基本上" (Em "每个")
      "状态的一个难以计算的性质. 在实践中, 像Hopcroft算法这样的算法通过增量地比较状态并边走边取商来对此进行优化.")
   (H4 #:attr* '((id "a-sec-3.3")) "3.3 反转自动机")
   (P "Brzozowski最小化算法的关键在于反转自动机. 这里的直觉是, 如果可达性更加直接, "
      "我们就应该以它为目标. 然后, 我们可以找到某种对偶化性质, "
      "它允许我们以某种方式将一个自动机的可达性转移为反转语言的可观察性, 然后" (Em "再次")
      "使用可达性, 以在相同的语言上得到两个想要的性质.")
   (P "实际的反转过程等于是反转转移映射的箭头, 并交换初始状态和终止状态. "
      "注意, 通常当你对一个确定性自动机这样做的时候, 它会变成一个" (Em "非确定性")
      "的自动机. 这是因为可能有多个终止状态, 但只有一个初始状态. 当你将其反转时, "
      "你就有了若干个初始状态. 该算法要求你接下来通过幂集构造使得这个非确定性自动机成为确定性的.")
   (P "我们将探索一种将反转和取幂集合二为一的构造. 首先, 考虑我们想要的输出是什么形状, "
      "因为在我们逐步逼近解答时, 这将引导我们的类型检查. 我们从确定性自动机的范畴" $DA_L
      "出发, 试图得到某种接受每个对象并获得反转自动机的方式.")
   (P "注意到反转自动机必然会识别反转语言. 所以, 输出将是一个识别" $revL "的自动机, 换言之是"
      (_ $DA $revL) "中的一个对象! 这使得我们必须给出一个具有如下签名的" (Em "函子") ":"
      (AEq "15" (&-> $DA_L (_ $DA $revL))))
   (P "一如既往, 我们需要找到一个函子, 因为支配态射的规则会将对象的映射方式限制为只有表现良好的映射. "
      "否则, 我们可能会产生某些退化的映射. 正如我们稍后将看到的, 这还会给我们带来更多的好处.")
   (P "是时候定义对于对象的作用了. 对于某个任意的对象" (∈ $Q $DA_L)
      ", 我们想要产生反转自动机. 我们可以从我们期望的" $delta_Q^ ", 即变换后的自动机的" $delta
      "开始. 它应该是某种反转函数, 所以我们应该取" $delta_Q "的原像:"
      (AEq "16" (&:== $delta_Q^ (&\|-> (tu0 $q $s) (setI (∈ $q^ $Q) (&= (appl $delta $q^ $s) $q)))))
      "但是, 这通不过类型检查. 其结果是一个集合, 因为在旧的" $delta "之下可能有多个" $q^
      "映射到同一个" $q ". 这意味着我们的状态空间从根本上需要是" $Q "的幂集. 在那种情况下, "
      $delta_Q^ "的类型将需要是" (&-> (&c* (Pow $Q) $Sigma) (Pow $Q))
      ". 我们可以将函数更新为这样:"
      (AEq "17" (&:== $delta_Q^ (&\|-> (tu0 $q $s) (setI (∈ $q^ $Q) (∈ (appl $delta $q^ $s) $q)))))
      "现在, 我们基本上可以填上其余的定义了:"
      (Ul (Li $Q^ "的状态空间是" (Pow $Q))
          (Li $delta_Q^ "已在上面定义")
          (Li $i_Q^ "是包含" $Q "中所有终止状态的集合")
          (Li $F_Q^ "是包含" $Q "中初始状态的集合")))
   (P "见证奇迹的时刻到了. 函数" $delta_Q "本质上是一个集合上的函数. 尽管它做的是"
      (&-> (&c* $Q $Sigma) $Q) ", 但这等价于" (&-> $Q (@-> $Sigma $Q)) ", 也就是" (&-> $Q $Q^S)
      ". 而在我们的反转语言中, " $delta_Q^ "的类型是" (&-> (&c* (Pow $Q) $Sigma) (Pow $Q))
      ", 这与" (&-> (Pow $Q) (^ (Pow $Q) $Sigma)) "是一样的.")
   (P (B "这恰恰就是反变幂集函子的行为!"))
   (P "让我们后退一步, 逐步导向这个洞见. 如果我们只考虑集合范畴" $Set ", " (Em "幂集函子")
      (func $PPPP $Set $Set) "将每个集合" $X "映射到其幂集" (Pow $X)
      ". 特别地, 对于态射, 它的类型为"
      (&: (ap $PPPP (pare (Func $X $f $Y))) (&-> (Pow $X) (Pow $Y))) ". 对于" $X
      "的任意子集, 它应用限制于该子集上的" $f ", 以得到一个作为" $Y "的子集的像.")
   (P "还有一个反变的版本, 我们将其记作" (func $P* (op $Set) $Set)
      ". 特别地, 对于态射的作用的类型为"
      (&: (ap $P* (pare (Func $X $f $Y))) (&-> (Pow $Y) (Pow $X))) ". 这个作用将" $Y
      "的一个子集映射到" $f "下的" (Em "原像") ", 它是" $X "的一个子集.")
   (P "这恰恰就是我们的" $delta_Q^
      "所做的事情! 从本质上说, 我们想要的变换就是对自动机的每个分量施行反变幂集函子. "
      (TNote "原文此处写作协变幂集函子 (covariant powerset functor), 应为笔误.")
      "我们可以通过构造一个遗忘函子" (func $U $DA_L $Set)
      "来将这个想法具体化, 它不过是取出状态的集合, 并忘掉所有其他的结构. 然后, 我们可以清楚地看到:"
      (AEq "18" (Func (app $U $Q) $P* (app $U $Q^)))
      "这里我们引入反变幂集函子的一个强大的性质:")
   ((AEnv "引理" "3.3.1")
    "反变幂集函子" $P* "是其自身的对偶函子" $P*op "的左伴随.")
   (Proof
    "反变幂集函子是" (func $P* (op $Set) $Set) ". 其对偶函子将是" (func $P*op $Set (op $Set))
    ". 这等于是要证明对于任意的" (∈ (&cm $X $Y) $Set) ":"
    (AEq "19"
         (Tab "right center left"
              (list (appl (_ $Hom (op $Set)) (app $P* $X) $Y) $cong (HomS $X (app $P*op $Y)))
              (list (HomS $Y (app $P* $X)) $cong (HomS $X (app $P*op $Y)))))
    (TNote "原文此处第一行左边的下标写作" $Set ", 应为笔误. 另外, 在此式以及本证明之后的图中, "
           "作为左伴随的" $P* "的类型都是" (&-> $Set (op $Set)) ", 与上文所写的方向相反.")
    "而实际上, " $P* "和" $P*op "对于集合具有相同的作用, 即将其变为它们的幂集. "
    (TNote "原文此处写作" $P* "和" $P* ", 应为笔误.") "所以实际上, 我们试图证明的是:"
    (AEq "20" (&cong (Hom $Y (Pow $X)) (Hom $X (Pow $Y))))
    "我们可以通过创建一个双射来证明这一点. 首先是正向: 定义"
    (func $fwd (Hom $Y (Pow $X)) (Hom $X (Pow $Y))) "为函数"
    (LamT $f (&-> $Y (Pow $X)) (LamT $x $X (setI (∈ $y $Y) (∈ $x (app $f $y))))) ". "
    (Note "抱歉突然用起了lambda记号, 我需要暂时在行内看到参数的类型...") (Br)
    "然后, 定义逆向"
    (func $bwd (Hom $X (Pow $Y)) (Hom $Y (Pow $X))) "为函数"
    (LamT $g (&-> $X (Pow $Y)) (LamT $y $Y (setI (∈ $x $X) (∈ $y (app $g $x))))) "." (Br)
    "很容易证明这两个互逆的映射复合成恒等映射:"
    (let* ((L (lambda (p) (LamT $y $Y (setI (∈ $x $X) p))))
           (S (setI (∈ $y $Y) (∈ $x (app $f $y)))))
      (AEq "21"
           (Tab "right center left"
                (list (: $forall $f $. $quad $f) $= (app $bwd (app $fwd $f)))
                (list $ $= (L (∈ $y (ap (app $fwd $f) (@ $x)))))
                (list $ $= (L (∈ $y (ap (@ (LamT $x $X S)) (@ $x)))))
                (list $ $= (L (∈ $y S)))
                (list $ $= (L (∈ $x (app $f $y))))
                (list $ $= (LamT $y $Y (app $f $y)))
                (list $ $= $f))))
    (TNote "原文此处第五行和第六行的末尾有多余的右花括号, 应为笔误.")
    "而另一个方向是:"
    (let* ((L (lambda (p) (LamT $x $X (setI (∈ $y $Y) p))))
           (S (setI (∈ $x $X) (∈ $y (app $g $x)))))
      (AEq "22"
           (Tab "right center left"
                (list (: $forall $g $. $quad $g) $= (app $fwd (app $bwd $g)))
                (list $ $= (L (∈ $x (ap (app $bwd $g) (@ $y)))))
                (list $ $= (L (∈ $x (ap (@ (LamT $y $Y S)) (@ $y)))))
                (list $ $= (L (∈ $x S)))
                (list $ $= (L (∈ $y (app $g $x))))
                (list $ $= (LamT $x $X (app $g $x)))
                (list $ $= $g)))))
   (P (AERef "引理" "3.3.1") "本质上说的是反变幂集函子是自对偶的. 现在的策略是: "
      "如果我们能以某种方式将这种自对偶性提升到" $DA_L "之中, 我们就能够得到一个运算, "
      "它将可达自动机变为可观察自动机, 反之亦然.")
   (P "我们将设计一个称为" $2: "的函子, 它是自对偶的, 并且使得这个图交换:"
      (CD 340 200
          `((a . ,(N 90 50 $DA_L #:w 40)) (b . ,(N 240 50 (DAop $DA) #:w 64 #:h 34))
            (c . ,(N 90 150 $Set #:w 40)) (d . ,(N 240 150 (op $Set) #:w 64)))
          (E 'a 'b $2: #:shift -8 #:bend -10 #:dashed? #t #:d 14)
          (E 'b 'a (^ $2: $op:id) #:shift -8 #:bend -10 #:dashed? #t #:d 14)
          (E 'c 'd $P* #:shift -8 #:bend -10 #:d 14)
          (E 'd 'c $P*op #:shift -8 #:bend -10 #:d 14)
          (E 'a 'c $U #:side 1) (E 'b 'd $U)
          (Draw (:adj 160 50 0 1) (:adj 160 150 0 1)))
      "这本质上将" $P* "的自对偶性提升到了" $DA_L "之中. 论文 (" $Bonchi
      ") 指出这种提升是泛型地成立的.")
   ((ADef "3.3.2" "自对偶幂集函子提升")
    "定义函子" (func $2: $DA_L (DAop $DA)) "如下:"
    (Ul (Li "对于对象的作用: " (app $2: $Q) "将反变幂集函子应用于自动机的所有分量:"
            (Ul (Li $Q "被变换为状态的幂集" (Pow $Q))
                (Li $delta_Q "被变换为" (AEqRef "17") "中所描述的原像映射. 注意, 这识别的是反转语言.")
                (Li $i_Q "被变换为所有终止状态的集合")
                (Li $F_Q "被变换为所有初始状态的集合")))
        (Li "对于态射的作用将一个态射" (Func $Q_1 $f $Q_2) "映射到其逆映射"
            (Func (Pow $Q_2) (app (OverBar $PPPP) $f) (Pow $Q_1)))))
   (Proof
    "为简洁起见省略. 完整的证明见 (" (link "a-bib-bonchi" "Bonchi et al. 2014, Proposition 9.1") ").")
   (H4 #:attr* '((id "a-sec-3.4")) "3.4 (余)反射子范畴")
   (P "为了看到所有这些机制是如何汇集到一起的, 我们将引入" $DA_L "的一些子范畴:"
      (Ul (Li $rDA_L "是" $DA_L "中" (Em "仅由") "可达自动机构成的范畴")
          (Li $oDA_L "是" $DA_L "中" (Em "仅由") "可观察自动机构成的范畴")
          (Li $mDA_L "是" $DA_L "中" (Em "仅由") "最小自动机构成的范畴"))
      "既然最小自动机是那些既可达又可观察的自动机, 那么" $mDA_L "必然也同时是" $rDA_L "和" $oDA_L
      "的子范畴. 这意味着子范畴关系可以表示为一种菱形图:"
      (CD 340 210
          `((t . ,(N 170 20 $DA_L #:w 40)) (l . ,(N 50 105 $rDA_L #:w 46))
            (r . ,(N 290 105 $oDA_L #:w 46)) (b . ,(N 170 190 $mDA_L #:w 50)))
          (E 'l 't #:hook? #t) (E 'r 't #:hook? #t) (E 'b 'l #:hook? #t) (E 'b 'r #:hook? #t))
      "它们之间的箭头代表包含函子. 事实上, 这些是一种特殊的子范畴, 称为" (Em "反射") " (以及"
      (Em "余反射") ") 子范畴. 对于反射子范畴, 这意味着包含函子有一个左伴随. 对偶地, "
      "对于余反射子范畴, 这意味着包含函子有一个右伴随. 让我们来看看为什么这是成立的.")
   ((AEnv "定理" "3.4.1")
    $rDA_L "是" $DA_L "的一个余反射子范畴. 换言之, 设" (&: $I (&hook $rDA_L $DA_L))
    "是包含函子, 则存在一个函子" (func $R $DA_L $rDA_L) "使得"
    (AEq "23" (&dashv $I $R)))
   (Proof
    "关于对象上的作用, 假设我们在处理一个对象" (&: $Q $DA_L) ". 我们希望构造一个函子" $R
    ", 它是" $I "的右伴随." (Br)
    "为此, 我们必须首先定义" $R ", 然后构造一个单位" (&: $eta (&=> (Id $rDA_L) (&compose $R $I)))
    "和一个余单位" (&: $epsilon (&=> (&compose $I $R) (Id $DA_L)))
    ", 它们满足下面的三角恒等式. "
    (TNote "原文此处写作triangle inequalities (三角不等式), 应为笔误. 本证明末尾处亦然.")
    "既然我们要找的函子接受一个可能带有不可达状态的自动机, 并将其变为与它最接近的可达近似, "
    "最显然的做法就是直接丢弃所有不可达的状态. 使用我们上面用来定义可达性的机制, 我们可以说"
    (app $R $Q) "取的是态射" (&-> $Init $Q) "的像. "
    (TNote "原文此处写作陪域 (codomain), 应为笔误.")
    "因此, " $R "显然是可达的, 并且位于" $rDA_L "之中." (Br)
    "接下来, 定义单位: 对于某个" (&: $Q^ $rDA_L) ", 我们必须定义"
    (func $eta_Q^ $Q^ (app $R (app $I $Q^))) ". 我们可以将其定义为" (Em "恒等")
    "态射, 因为这个往返在两个方向上都是空操作." (Br)
    "对于余单位, 对于某个" (&: $Q $DA_L) ", 我们必须定义" (func $epsilon_Q (app $I (app $R $Q)) $Q)
    ". 既然" (app $R $Q) "包含的是" $Q "的状态中可达的那个子集, 它实际上就是一个子集. 所以, "
    $epsilon_Q "可以就是一个子集包含 (注意, 与上面不同, " (app $I (app $R $Q)) "可能是与" $Q
    "不同的对象)." (Br)
    "让我们检查一下我们对于单位和余单位的定义满足三角恒等式:"
    (CD 480 140
        `((a . ,(N 60 34 $I #:w 14)) (b . ,(N 170 34 (: $I $R $I) #:w 34)) (c . ,(N 170 116 $I #:w 14))
          (d . ,(N 290 34 $R #:w 14)) (e . ,(N 400 34 (: $R $I $R) #:w 38)) (f . ,(N 400 116 $R #:w 14)))
        (E 'a 'b $etaI #:double? #t #:d 15) (E 'b 'c $epsI #:double? #t #:d 18)
        (E 'a 'c $1_I #:double? #t #:side 1 #:d 16)
        (E 'd 'e $etaR #:double? #t #:d 15) (E 'e 'f $epsR #:double? #t #:d 18)
        (E 'd 'f $1_R #:double? #t #:side 1 #:d 16))
    "对于第一个三角形, 我们可以将其用等式写成:"
    (AEq "24" (&= (&compose $epsI $etaI) $1_I))
    "用我们的" (&: $Q^ $rDA_L) "来实例化它:"
    (AEq "25"
         (Tab "center"
              (list (&= (&compose (At $epsI $Q^) (At $etaI $Q^)) (At $1_I $Q^)))
              (list (&= (Func (app $I $Q^) (At $etaI $Q^) (app $I (app $R (app $I $Q^)))
                              (At $epsI $Q^) (app $I $Q^))
                        (Func (app $I $Q^) (At $1_I $Q^) (app $I $Q^))))))
    "我们已经将" $eta "定义为空操作, 所以左侧的" (At $etaI $Q^) "是恒等. 既然" $epsilon
    "是一个子集包含, 对于可达自动机, " (At $epsI $Q^) (Em "也") "是恒等. 因此, 恒等复合恒等就是恒等." (Br)
    "对于第二个三角形, 我们可以将其用等式写成:"
    (AEq "26" (&= (&compose $epsR $etaR) $1_R))
    "用" (&: $Q $DA_L) "来实例化它:"
    (AEq "27"
         (Tab "center"
              (list (&= (&compose (At $epsR $Q) (At $etaR $Q)) (At $1_R $Q)))
              (list (&= (Func (app $R $Q) (At $etaR $Q) (app $R (app $I (app $R $Q)))
                              (At $epsR $Q) (app $R $Q))
                        (Func (app $R $Q) (At $1_R $Q) (app $R $Q))))))
    "同样, " $eta "是空操作, 所以左侧是恒等. 右侧从可达的变到可达的, 所以子集包含" $epsilon
    "在这里默认就被限制为恒等." (Br)
    "两个三角恒等式都没有问题, 所以我们的伴随就定义好了.")
   (P "类似地, 对于" $oDA_L ":")
   ((AEnv "定理" "3.4.2")
    $oDA_L "是" $DA_L "的一个反射子范畴. 换言之, 设" (&: $I (&hook $oDA_L $DA_L))
    "是包含函子, 则存在一个函子" (func $O $DA_L $oDA_L) "使得"
    (AEq "28" (&dashv $O $I)))
   ((AEx "3.4.1")
    "证明" (AERef "定理" "3.4.2") ". 证明应该看起来基本上就是" (AERef "定理" "3.4.1") "的证明的对偶化.")
   (P $rDA_L "的相应的伴随函子称为" $R ", 它将输入范畴中的自动机限制为其可达的子集. 类似地, "
      $oDA_L "的相应的伴随函子称为" $O ", 它将" (Em "其") "输入范畴中的自动机限制为其可观察的子集. "
      "然后在底部, " $mDA_L "既是" $rDA_L "的反射子范畴, 又是" $oDA_L "的余反射子范畴. "
      (TNote "原文此处将" $rDA_L "和" $oDA_L "的次序写反了, 与下图不符, 应为笔误.")
      "让我们更新菱形图, 以看到这些新的函子:"
      (diagram 380 290
               (:diamond 190 145 $DA_L $rDA_L $oDA_L $mDA_L $R $O)))
   (P "最后, 由于我们的自对偶函子" $2: ", 我们有一个" $rDA_L "和" $oDA_L
      "之间的函子, 它将可达自动机反射为" (Em "反转") "语言中的可观察自动机. "
      "因此, 我们最终的最小化态射不过是一系列函子的串接:"
      (diagram 860 310
               (Defs (:marker "a-arrow-gray" "#aaa" 6) (:marker "a-arrow-red" "#f43" 4))
               (:diamond 190 155 $DA_L $rDA_L $oDA_L $mDA_L $R $O #:style 'gray #:R1 'red)
               (:diamond 660 155 (DAop $DA) (DAop $rDA) (DAop $oDA) (DAop $mDA)
                         (^ $R $op:id) (^ $O $op:id) #:style 'gray #:R2 'red #:w 76)
               (:rect 164 19 52 28) (:rect 159 263 62 28)
               (:curve 84 150 425 110 755 149 #:style 'red)
               (:math 425 112 #:w 40 #:color "#f43" $2:)
               (:curve 620 282 420 300 228 282 #:style 'red)
               (:math 420 303 #:w 40 #:h 14 #:color "#f43" (^ $2: $op:id))))
   ((AEnv "定理" "3.4.3" "Brzozowski最小化算法")
    "函子"
    (AEq "29" (func (@compose (^ $2: $op:id) (^ $R $op:id) $2: $R) $DA_L $mDA_L))
    "将确定性自动机最小化.")
   (Proof
    "由于函子的构造方式, 我们可以" (Q "免费") "得到以下两个性质 (忽略构造函子所花费的所有工作):"
    (Ul (Li "这一系列函子保持所识别的语言 (注意下标" $LLLL ")")
        (Li "所得的自动机是最小的 (根据" $mDA_L "的定义)"))
    "因此, 定理由构造即成立.")
   (H3 #:attr* '((id "a-sec-4")) "4 练习")
   (P "以下是分布在这篇讲解各处的一些练习的列表."
      (Ul (Li (AExRef "1.1"))
          (Li (AExRef "1.1.1"))
          (Li (AExRef "1.1.2"))
          (Li (AExRef "1.2.1"))
          (Li (AExRef "2.1"))
          (Li (AExRef "2.1.1"))
          (Li (AExRef "3.2.1"))
          (Li (AExRef "3.4.1"))))
   (H3 #:attr* '((id "a-bib")) "参考文献")
   (ABib "bezhanishvili"
         "Bezhanishvili, Nick, Clemens Kupke, and Prakash Panangaden. 2012. "
         (Q "Minimization via Duality.") " In " (I "Logic, Language, Information and Computation")
         ", edited by Luke Ong and Ruy de Queiroz, " (I "Logic, Language, Information and Computation")
         ". Springer. https://doi.org/"
         (Href "https://doi.org/10.1007/978-3-642-32621-9_14" "10.1007/978-3-642-32621-9_14") ".")
   (ABib "bonchi"
         "Bonchi, Filippo, Marcello M. Bonsangue, Helle H. Hansen, Prakash Panangaden, "
         "Jan J. M. M. Rutten, and Alexandra Silva. 2014. "
         (Q "Algebra-Coalgebra Duality in Brzozowski's Minimization Algorithm.") " "
         (I "ACM Transactions on Computational Logic") " 15 (1): 1-29. https://doi.org/"
         (Href "https://doi.org/10.1145/2490818" "10.1145/2490818") ".")
   ))
