#lang racket
(provide cats_for_pl_p6)
(require "cats_for_pl_defs.rkt")
;local notation
(define $Omega $Omega:normal)
(define $Gamma $Gamma:normal)
(define $Gamma^ (&prime $Gamma))
(define $FinSet^* (^ $FinSet (Mi "&lowast;")))
(define $FinSet_par (_ $FinSet (Rm "par")))
(define $FinInj (Sf "FinInj"))
(define $FinInj^op (op $FinInj))
(define $C^op (op $CCCC))
(define $W^op (op $W))
(define $Formula (Sf "Formula"))
(define $Sky (Sf "Sky"))
(define $Sky:sort (Pid "Sky"))
(define $tru (It "true"))
(define $! (Mi "!"))
(define $NN_-> (_ $NN (Mo "&rarr;")))
(define $NN_<- (_ $NN (Mo "&larr;")))
(define $dummy_1 (_ $dummy $1))
(define $dummy_2 (_ $dummy $2))
(define $eta_1 (_ $eta $1))
(define $eta_2 (_ $eta $2))
(define $eta_3 (_ $eta $3))
(define $x_1:v (_ $x $1))
(define $x_2:v (_ $x $2))
(define $y_1:v (_ $y $1))
(define $y_2:v (_ $y $2))
(define $m^* (^ $m (Mi "&lowast;")))
(define $<=_X (_ $<= $X))
(define $<=_Y (_ $<= $Y))
(define $c_i:v (_ $c $i))
(define $c_ij (_ $c (: $i $j)))
(define $f_i:v (_ $f $i))
(define $f_ij (_ $f (: $i $j)))
(define $f^_j (_^ $f $j $prime))
(define $c^_j (_^ $c $j $prime))
(define $c^_i (_^ $c $i $prime))
(define $c^^ (^ $c (Mo "&Prime;")))
(define $chi_A (_ $chi $A))
(define $chi_j (_ $chi $j))
(define $chi_alpha (_ $chi $alpha))
(define $varphi_1 (_ $varphi $1))
(define $varphi_n (_ $varphi $n))
(define $C/X (: $CCCC $/ $X))
(define $T/F (setE $top $bottom))
(define $world-before (Mtext "以前"))
(define $world-recently (Mtext "近来"))
(define $world-now (Mtext "现在"))
(define $-inf (: (Mo "&minus;" #:attr* '((form "prefix"))) $inf))
(define $neginf-1 (tu0 $-inf $1))
(define $0-inf (tu0 $0 $inf))
;operators used as identifiers
(define $<=:id (Mi "&le;"))
(define $sube:id (Mi "&sube;"))
(define $vdash:id (Mi "&vdash;"))
(define $=>:id (Mi "&rArr;"))
(define $-\|\|- (Mo "&dashv;&vdash;"))
(define $conj:id (Mi "&and;"))
(define $disj:id (Mi "&or;"))
(define $exists:id (Mi "&exist;"))
(define $forall:id (Mi "&forall;"))
(define (<=X a b) (: a $<=_X b))
(define (<=Y a b) (: a $<=_Y b))
(define ($-family x I*) (_ (setE x) I*))
(define i∈I (∈ $i $I))
;the family {f_i : c_i -> c}_{i in I}
(define $cover (_ (setE (&: $f_i:v (&-> $c_i:v $c))) i∈I))
(define (@alpha x) (app $alpha x))
(define (@gamma x) (app $gamma x))
(define (powerset A) (app (Mi "&weierp;") A))
(define (forall-in . x*) (: $forall (apply split2 x*) $.))
(define $f->c (Func $c^ $f $c))
(define $g->c (Func $c^^ $g $c^))
(define $implication-sieve
  (setI $f->c
        (Txt "对于所有&nbsp;" $g->c ", 如果&nbsp;" (∈ (&compose $f $g) (deno $varphi))
             "&nbsp;那么&nbsp;" (∈ (&compose $f $g) (deno $psi)))))
(define-infix*
  (&hook-> (Mo "&rarrhk;")))
(define $red "#d62728")
(define $blue "#1f3fd0")
;a colored arrow from (x1, y1) to (x2, y2), curved if a control point is given
(define (Arr color x1 y1 x2 y2 [cx (/ (+ x1 x2) 2)] [cy (/ (+ y1 y2) 2)])
  (define tip (pt x2 y2))
  (define u (vec-normalize (pt- tip (pt cx cy))))
  (define n (vec (- (vec-y u)) (vec-x u)))
  (define back (pt+ tip (vec* -7 u)))
  (define h1 (pt+ back (vec* 3.5 n)))
  (define h2 (pt+ back (vec* -3.5 n)))
  (define (s p) (format "~a ~a" (n2s (pt-x p)) (n2s (pt-y p))))
  (G (:path (format "M ~a ~a Q ~a ~a ~a ~a" (n2s x1) (n2s y1) (n2s cx) (n2s cy) (n2s x2) (n2s y2))
            #:color color)
     (:path (format "M ~a L ~a L ~a" (s h1) (s tip) (s h2)) #:color color)))
(define (Dash x1 x2 y)
  (:path (format "M ~a ~a H ~a" (n2s x1) (n2s y) (n2s x2)) #:dashed? #t))
;an adjoint pair F : C -> D, G : D -> C
(define (adjoint-pair C D F G)
  (CD 170 76
      `((c . ,(N 30 38 C #:w 20)) (d . ,(N 140 38 D #:w 20)))
      (E 'c 'd F #:shift -5 #:bend -16) (E 'd 'c G #:shift -5 #:bend -16)))
(define (abstraction-picture gamma?)
  (apply
   CD 540 275
   `((C . ,(N 130 18 $CCCC #:w 30)) (A . ,(N 430 18 $AAAA #:w 30))
     (c012 . ,(N 130 70 (Mn "012") #:w 30))
     (c01 . ,(N 40 128 (Mn "01") #:w 24)) (c02 . ,(N 130 128 (Mn "02") #:w 24))
     (c12 . ,(N 220 128 (Mn "12") #:w 24))
     (c0 . ,(N 40 192 $0 #:w 16)) (c1 . ,(N 130 192 $1 #:w 16)) (c2 . ,(N 220 192 $2 #:w 16))
     (cb . ,(N 130 254 $bottom #:w 20))
     (a? . ,(N 430 95 $? #:w 20))
     (ae . ,(N 370 165 (Mtext "偶") #:w 24)) (ao . ,(N 490 165 (Mtext "奇") #:w 24))
     (ab . ,(N 430 235 $bottom #:w 20)))
   (append
    (map (lambda (e) (E (car e) (cdr e) #:head? #f))
         '((c012 . c01) (c012 . c02) (c012 . c12)
           (c01 . c0) (c01 . c1) (c02 . c0) (c02 . c2) (c12 . c1) (c12 . c2)
           (c0 . cb) (c1 . cb) (c2 . cb)
           (a? . ae) (a? . ao) (ae . ab) (ao . ab)))
    (if gamma?
        (list (Draw (Arr $red 416 90 154 67 290 35)
                    (Arr $red 358 154 150 122 300 66)
                    (Arr $red 480 180 144 199 380 222)
                    (Arr $red 416 239 146 256)))
        '()))))
;the base category 0 -> 1 -> 2 -> ... of a balloon diagram
(define (base-category x0 x1 x2 x3 y)
  (define (seg a b) (Arr "black" (+ a 16) y (- b 16) y))
  (G (:math x0 y $0) (:math x1 y $1) (:math x2 y $2) (:math x3 y $..c)
     (seg x0 x1) (seg x1 x2) (seg x2 x3)))
(define mono-picture
  (diagram
   560 270
   (:math 50 45 $Q) (:math 50 150 $P)
   (:ellipse 150 46 18 30) (:ellipse 280 45 17 26) (:ellipse 400 45 17 26)
   (:math 150 34 $1) (:math 150 58 $2) (:math 280 45 $1) (:math 400 45 $1)
   (:math 490 45 $..c) (:math 490 150 $..c)
   (Arr "black" 272 45 160 35) (Arr "black" 392 45 290 45)
   (:ellipse 150 150 27 44) (:ellipse 280 149 25 38) (:ellipse 400 150 27 44)
   (:math 150 125 $a) (:math 150 150 $b) (:math 150 175 $c)
   (:math 280 135 $a) (:math 280 163 $b)
   (:math 400 123 $c) (:math 400 150 $d) (:math 400 177 $e)
   (Arr "black" 271 136 161 127) (Arr "black" 271 163 161 152)
   (Arr "black" 391 124 291 135) (Arr "black" 391 150 291 161) (Arr "black" 391 177 291 166)
   (Arr $red 143 34 141 122 95 80) (Arr $red 158 58 158 144 200 104)
   (Arr $red 287 47 286 127 318 90) (Arr $red 407 47 407 115 440 84)
   (Dash 20 540 214)
   (:math 50 245 $NN_->) (base-category 150 280 400 490 245)))
;three copies of the set of truth values, whose top is at y
(define (omega-balloons x* y)
  (define (row k) (+ y (list-ref '(26 50 74 98) k)))
  (apply
   G
   (append
    (for/list ((x (in-list x*)))
      (G (:ellipse x (+ y 50) 30 72)
         (:math x y $..v)
         (:math x (row 0) $3) (:math x (row 1) $2) (:math x (row 2) $1) (:math x (row 3) $top)))
    (for/list ((x (in-list x*)) (x^ (in-list (cdr x*))))
      (define (a k l d) (Arr "black" (- x^ 9) (row k) (+ x 10) (+ d (row l))))
      (G (a 0 1 0) (a 1 2 0) (a 2 3 -3) (a 3 3 4))))))
(define omega-picture
  (diagram
   560 220
   (:math 50 80 (: $Omega $=))
   (omega-balloons '(150 280 400) 28)
   (:math 490 80 $..c)
   (Dash 20 540 164)
   (base-category 150 280 400 490 194)))
(define true-picture
  (diagram
   560 290
   (:math 50 32 $One) (:math 50 145 $Omega)
   (:circle 150 32 22) (:circle 280 32 22) (:circle 400 32 22)
   (:dot 150 32) (:dot 280 32) (:dot 400 32)
   (:math 490 32 $..c) (:math 490 145 $..c)
   (omega-balloons '(150 280 400) 100)
   (Arr $red 146 32 141 193 75 110)
   (Arr $red 276 32 272 168 220 105)
   (Arr $red 396 32 392 145 344 95)
   (Dash 20 540 236)
   (base-category 150 280 400 490 266)))
(define sky-picture
  (let ()
    (define (mark x y w)
      `(rect ((x ,(n2s (- x (/ w 2)))) (y ,(n2s (- y 11))) (width ,(n2s w)) (height "22")
              (fill "#ffff99") (stroke "none"))))
    (define green "#6aa84f")
    (define (ell y)
      `(ellipse ((cx "340") (cy ,(n2s y)) (rx "190") (ry "44") (fill "none") (stroke ,green))))
    (define (words y . l)
      (apply G (map (lambda (x s) (:math x y #:w 90 s)) '(240 340 440) l)))
    (diagram
     550 350
     (mark 440 50 40)
     (mark 240 175 40) (mark 340 175 40)
     (mark 240 300 40) (mark 340 300 40)
     (ell 50) (ell 175) (ell 300)
     (:math 60 50 "以前") (:math 60 175 "近来") (:math 60 300 "现在")
     (words 50 "晨星" "昏星" "土星")
     (words 175 "金星" "土星" "冥王星")
     (words 300 "金星" "土星" "不是行星")
     (Arr "black" 60 68 60 157) (Arr "black" 60 193 60 282)
     (Arr "black" 238 64 238 160) (Arr "black" 332 64 252 160) (Arr "black" 432 64 348 160)
     (Arr "black" 240 190 240 285) (Arr "black" 340 190 340 285) (Arr "black" 440 190 440 285))))
(define cats_for_pl_p6
  (list
   (H2. #:id "ch-13" "伴随")
   (Ul
    (Li "到目前为止, 我们主要关注的是刻画单个范畴的性质. "
        "现在让我们拓宽视野, 更细致地讨论" (Em "范畴之间") "的关系.")
    (Li "首先, 让我们研究两个范畴之间可能具有的最强的关系: 两个范畴" (Em "等价")
        "是什么意思? 遵循来自集合同构的直觉, 我们会想要设计两个范畴之间的两个函子, "
        "它们表现得就像互逆一样.")
    (Li "为了给出这个定义, 我们需要一种谈论函子的等价的方式:"
        ((Def "54" "函子的自然同构")
         "令" $CCCC "和" $DDDD "是范畴, " (&: (&cm $F $G) (&-> $CCCC $DDDD))
         "是函子. 那么, 如果存在一个自然变换" (&: $alpha (&=> $F $G))
         ", 其分量都是同构, 就称" $F "和" $G "是" (Em "自然同构的") ", 记作" (&cong $F $G) "."))
    (Li "现在, 要给出一个范畴等价, 我们必须证明它们之间存在一对函子" $F "和" $G
        ", 其复合自然同构于每个范畴上的恒等函子:"
        ((Def "55" "范畴等价")
         "令" $CCCC "和" $DDDD "是范畴. 那么, 如果存在两个函子" (func $F $CCCC $DDDD)
         "和" (func $G $DDDD $CCCC) ", 满足" (&cong (&compose $F $G) (Id $DDDD))
         "和" (&cong (&compose $G $F) (Id $CCCC)) ", 就称" $CCCC "等价于" $DDDD
         ", 记作" (&cong $CCCC $DDDD) ", 其中" (Id $CCCC) "和" (Id $DDDD) "分别是" $CCCC
         "和" $DDDD "上的恒等函子. "
         (TNote "原文此处写作" (func $G $CCCC $DDDD) ", " (&cong (&compose $F $G) (Id $CCCC))
                "和" (&cong (&compose $G $F) (Id $DDDD)) ", 应为笔误.")))
    (Li "有一些令人惊讶的范畴等价值得思考:"
        ((Env "命题" "13.0.1")
         "有限带点集合 (pointed set) 的范畴" $FinSet^* "等价于有限集合与部分函数的范畴"
         $FinSet_par ".")
        (P "这个等价背后的直觉很有意思. 首先让我们找出构成这个等价的函子. 令"
           (func $F $FinSet_par $FinSet^*) ". 它在对象上的作用是直接的: "
           (&= (app $F $X) (tu0 (&uplus $X (setE $star)) $star))
           ", 也就是说, " $F "将一个集合" $X "送至一个带点集合, 即给" $X
           "扩充了某个元素" $star ", 并以" $star "为基点. "
           "它在态射上的作用则很有意思. 令" (func $f $X $Y)
           "是一个部分函数. 那么, 我们定义:"
           (eqn* ((app $F $f) $: (&-> (tu0 (&uplus $X (setE $star)) $star)
                                      (tu0 (&uplus $Y (setE $star)) $star)))
                 ($ $= (&\|-> $x (Cases (list $star (Txt "如果&nbsp;" (app $f $x) "&nbsp;未定义"))
                                        (list (app $f $x) (Txt "否则")))))))
        (P "直觉上, " $star "代替了" $X "的那个使得" $f "没有定义的子集. 逆" $G
           "也是直接的: 它在对象上的作用是忘掉 (移除) 基点, "
           (&= (app $G (tu0 $X $star)) (&setminus $X $star))
           ". 而它在态射上的作用将基点映射到未定义:"
           (eqn* ((app $G $g) $: (&-> (&setminus $X $star) (&setminus $Y $star)))
                 ($ $= (&\|-> $x (Cases (list $bottom (Txt "如果&nbsp;" (&= (app $g $x) $star)))
                                        (list (app $g $x) (Txt "否则")))))))
        (P "现在, 证明存在一个自然同构" (&: $alpha (&=> (&compose $F $G) (Id $FinSet^*)))
           ". 这并不太难, 是一个不错的练习. 它需要证明存在一个" $FinSet^* "同构"
           (&cong (tu0 $X $a) (tu0 (&uplus (@ (&setminus $X $a)) $star) $star)) "."))
    (Li "范畴等价一旦出现便非常强大, 但是这个条件往往太强了. 这个概念的一个自然的弱化是"
        (Em "伴随") ", 即范畴之间的函子的序对, 它们是一种形式的" (Q "弱等价") ".")
    (Li "这里自然的弱化概念如下. 令" $CCCC "和" $DDDD "是范畴, "
        (func $F $CCCC $DDDD) "和" (func $G $DDDD $CCCC)
        "是函子. 那么, 伴随不要求" $F "和" $G
        "的往返自然同构于恒等函子, 而只要求存在某对自然变换:"
        (MBN "13.1" (split16 (&: $eta (&=> (Id $CCCC) (&compose $G $F)))
                             (&: $varepsilon (&=> (&compose $F $G) (Id $DDDD)))))
        "自然变换" $eta "被称为伴随的" (B "单位") ", " $varepsilon "被称为" (B "余单位")
        ", 函子" $F "被称为" (B "左伴随") ", 而函子" $G "被称为" (B "右伴随") ".")
    (Li "为了让这些自然变换构成伴随, 我们还要对它们施加一条相干性 (coherence) 要求. "
        "但是, 在此之前, 让我们先在简单的预序范畴中考察这个" (Q "弱等价")
        "的概念, 以理解它的含义, 然后再对一般的范畴给出伴随函子的完整定义."))
   (H3. #:id "sec-13.1" "预序范畴的伴随: Galois连接")
   (Ul
    (Li "和往常一样, 先在预序范畴中研究新的范畴论定义, 以获得关于它们的序论直觉, "
        "然后再推广至任意两个对象之间可以有多于一个态射的一般情形, 这种做法非常有用.")
    (Li "令" (&cm (tu0 $X (_ $<=:id $X)) (tu0 $Y (_ $<=:id $Y))) "是预序. 回忆一下, "
        (Em "单调映射") "是一个尊重预序的函数" (func $f $X $Y) ", 即如果"
        (<=X $x_1:v $x_2:v) ", 那么" (<=Y (app $f $x_1:v) (app $f $x_2:v))
        ". 回忆一下, 预序范畴之间的函子恰是单调映射.")
    (Li "让我们在这个情形下解释伴随的定义. 首先, 让我们给出两个预序范畴之间的两个示例函子:"
        (diagram 330 122
                 (:math 25 25 $DDDD) (:math 25 97 $CCCC)
                 (:math 110 25 $A) (:math 200 25 $B) (:math 290 25 $C)
                 (:math 110 97 $1) (:math 200 97 $2) (:math 290 97 $3)
                 (Arr "black" 124 25 187 25) (Arr "black" 214 25 277 25)
                 (Arr "black" 122 97 189 97) (Arr "black" 212 97 279 97)
                 (Arr $blue 107 83 107 39) (Arr $blue 189 92 113 40 122 86)
                 (Arr $blue 280 88 207 39)
                 (Arr $red 121 37 193 84) (Arr $red 213 29 286 83 280 40) (Arr $red 294 39 294 83))
        "这里我们用蓝色画出了" (func $F $CCCC $DDDD) ", 用红色画出了" (func $G $DDDD $CCCC) ".")
    (Li "让我们检查一下这些函子是否满足我们目前所见的伴随要求. 首先, 让我们试着找到一个自然变换"
        (&: $eta (&=> (Id $CCCC) (&compose $G $F))) ", 从而找到一个单位. 那么, " $eta "是"
        $CCCC "中的一个" $CCCC "-索引的态射族:"
        (MB (split16 (&= $eta_1 (&-> $1 $2)) (&= $eta_2 (Id $2)) (&= $eta_3 (Id $3))))
        "我们也可以构建余单位, 它是" $DDDD "中的一个" $DDDD "-索引的态射族:"
        (MB (split16 (&= (_ $varepsilon $A) (Id $A)) (&= (_ $varepsilon $B) (Id $B))
                     (&= (_ $varepsilon $C) (&-> $B $C))))
        "直觉上, 这两个自然变换刻画了沿着" $F "和" $G "往返一趟之后会发生什么. 单位" $eta
        "是在说, 在先沿着" $F "再沿着" $G "往返一趟之后, 我们必须到达一个比出发处"
        (Q "更高的地方") "; 对偶地, 余单位" $varepsilon "是在说, 在先沿着" $G "再沿着" $F
        "往返一趟之后, 我们必须到达一个比出发处" (Q "更低的地方") ".")
    (Li "现在我们可以逆向推导出对于伴随" $F "和" $G
        "的单位和余单位的序论理解. 这种关系在序论中有一个名字:"
        ((Def "56" "Galois连接")
         "令" (tu0 $X (_ $<=:id $X)) "和" (tu0 $Y (_ $<=:id $Y)) "是预序, 并令"
         (func $alpha $X $Y) "和" (func $gamma $Y $X) "是单调函数. 那么, 如果对于所有"
         (∈ $x $X) "和" (∈ $y $Y) "都有"
         (MB (split8 (&<= $x (@gamma (@alpha $x))) (Mtext "且") (&<= (@alpha (@gamma $y)) $y)) ",")
         "就称" $alpha "和" $gamma "构成一个" (Em "Galois连接") "."))
    (Li "暂停片刻, 体会一下Galois连接与逆有多么接近. 如果上面的" $gamma "和" $alpha
        "互逆, 那么这的确就是逆.")
    (Li "上述定义的一个等价定义是, 对于所有" (&cm (∈ $x $X) (∈ $y $Y)) ", 都有:"
        (MBN "13.2" (Txt (&<= (@alpha $x) $y) "&nbsp;当且仅当&nbsp;" (&<= $x (@gamma $y))))
        "练习: 为什么这个等价成立?")
    (Li "一个编程语言的例子: Galois连接在定义抽象解释器时很重要. 映射" $alpha "被称为"
        (Em "抽象函数") " (abstraction function), " $gamma "被称为" (Em "具体化函数")
        " (concretization function), 而" $alpha "左伴随于" $gamma "."))
   (H4. #:id "sec-13.1.1" "伴随保持结构")
   (Ul
    (Li "伴随的一个重要性质是, 左伴随保持余极限, 而右伴随保持极限. "
        "这个性质对于Galois连接当然也成立, 所以让我们先看看它在那个情形下的含义:"
        ((Env "定理" "13.1.1")
         "令" (tu0 $X $<=:id) "和" (tu0 $Y $<=:id) "是完备偏序 (即它们都具有所有的交和并), 并令"
         (func $alpha $X $Y) "和" (func $gamma $Y $X) "是单调函数, 其中" $alpha "左伴随于"
         $gamma ". 那么, 对于任意的" (∈ (&cm $x_1:v $x_2:v) $X) ", 我们有:"
         (MBN "13.3" (&= (@alpha (&sqcup $x_1:v $x_2:v)) (&sqcup (@alpha $x_1:v) (@alpha $x_2:v))))
         (TNote "原文此式左边写作" (@alpha (&sqcup $x_1:v $x_1:v)) ", 应为笔误.")
         "并且, 对于任意的" (∈ (&cm $y_1:v $y_2:v) $Y) ", 我们有:"
         (MBN "13.4" (&= (@gamma (&sqcap $y_1:v $y_2:v)) (&sqcap (@gamma $y_1:v) (@gamma $y_2:v)))))
        (Proof
         "让我们证明左伴随保持并; "
         (TNote "原文此处写作" (Q "交 (meets)") ", 应为笔误.")
         "另一个是不错的练习. 根据单调性, "
         (&<= (&sqcup (@alpha $x_1:v) (@alpha $x_2:v)) (@alpha (&sqcup $x_1:v $x_2:v)))
         ". 所以, 我们需要证明"
         (&<= (@alpha (&sqcup $x_1:v $x_2:v)) (&sqcup (@alpha $x_1:v) (@alpha $x_2:v)))
         ". 我们将使用" (EqRef "13.2") "来证明这一点. 令" (&= $m (&sqcup $x_1:v $x_2:v))
         ", " (&= $m^* (&sqcup (@alpha $x_1:v) (@alpha $x_2:v))) ". 那么,"
         (MB (&xhArr (&<= (@alpha $m) $m^*) (&<= $m (@gamma $m^*))) ".")
         "接着处理右边, 我们利用" $gamma "是单调的这一事实来构建一个中间的不等式:"
         (MB (&<= (&sqcup (@gamma (@alpha $x_1:v)) (@gamma (@alpha $x_2:v)))
                  (@gamma (&sqcup (@alpha $x_1:v) (@alpha $x_2:v)))) ".")
         "所以, 如果我们能够证明"
         (&<= (&sqcup $x_1:v $x_2:v) (&sqcup (@gamma (@alpha $x_1:v)) (@gamma (@alpha $x_2:v))))
         ", 我们就完成了. 这可以直接从伴随的闭包性质得出: 对于所有的" $x ", 都有"
         (&<= $x (@gamma (@alpha $x))) ".")))
   (H3. #:id "sec-13.2" "预序的伴随, 续")
   (P (Note "来自John的讲课的笔记.")
      (Ul
       (Li "回忆一下Galois连接的例子:"
           (abstraction-picture #f))
       (Li "我们定义了一对函数" (func $alpha $CCCC $AAAA) "和" (func $gamma $AAAA $CCCC)
           ", 其中" $alpha "左伴随于" $gamma ". "
           (TNote "原文此处写作" (func $gamma $DDDD $CCCC) ", 应为笔误.")
           "我们定义了如下的示例" $gamma " (以红色显示):"
           (abstraction-picture #t))
       (Li "为了得到伴随的一般定义, "
           (TNote "原文此处写作" (Q "预序的一般定义") ", 应为笔误.")
           "我们将研究" $alpha "和" $gamma "的性质. 我们会希望我们关于伴随的一般定义能够保持"
           (Em "所有") "这些结构.")
       (Li "给定" $gamma "的这个定义, 我们想要" $alpha "具有什么性质? 在某种意义上, 它是我们能够做出的"
           (Em "最精确的抽象") ".")
       (Li "例如, 我们可以定义一个非常不精确的, 实在糟糕的" $alpha ". 比如说, 我们可以令"
           (&= (app $alpha (Mi "_")) $?) ". 但是, 如果我们这样做, 那么" $alpha "就"
           (Em "不会是一个伴随") ".")
       (Li "我们希望" $alpha "具有一系列有趣的性质, 从而使得它在某种意义上是" (Q "最精确的") ":"
           (Ol (Li (@alpha $c) "是满足" (&<= $c (@gamma $a)) "的最小的" (∈ $a $AAAA) ".")
               (Li (@gamma $a) "是满足" (&<= (@alpha $c) $a) "的最大的" (∈ $c $CCCC) ".")
               (Li "对于所有" (∈ $a $AAAA) "和" (∈ $c $CCCC) ", " (&<= (@alpha $c) $a)
                   "当且仅当" (&<= $c (@gamma $a)) ".")))
       (Li "这些趣闻不只是趣闻而已: 它们事实上是伴随的" (Em "等价定义") " (至少对于预序而言)."
           ((Env "定理" "13.2.1")
            "令"
            (adjoint-pair $CCCC $AAAA $alpha $gamma)
            "是一对函子. 那么以下条件等价:"
            (Ol (Li (&dashv $alpha $gamma) ".")
                (Li "对于任意的" (∈ $c $CCCC) ", " (@alpha $c) "是满足" (&<= $c (@gamma $a))
                    "的最小的" (∈ $a $AAAA) ".")
                (Li "对于任意的" (∈ $a $AAAA) ", " (@gamma $a) "是满足" (&<= (@alpha $c) $a)
                    "的最大的" (∈ $c $CCCC) ".")
                (Li "对于所有" (∈ $a $AAAA) "和" (∈ $c $CCCC) ", " (&<= (@alpha $c) $a)
                    "当且仅当" (&<= $c (@gamma $a)) "."))))
       (Li "这将是一个大证明. 首先我们将证明 (1) 可以推出 (2) 和 (3). "
           "然后我们将证明 (2) 和 (3) 都可以推出 (4). "
           "最后, 我们将证明 (4) 可以推出 (1), 从而得到以下强连通图:"
           (CD 160 130
               `((n1 . ,(N 80 16 $1 #:w 14)) (n2 . ,(N 30 65 $2 #:w 14))
                 (n3 . ,(N 130 65 $3 #:w 14)) (n4 . ,(N 80 114 $4 #:w 14)))
               (E 'n1 'n2) (E 'n1 'n3) (E 'n2 'n4) (E 'n3 'n4) (E 'n4 'n1)))
       (Li "(1) 推出 (3): 假设" (&dashv $alpha $gamma) ". 那么根据定义有"
           (&<= (@alpha (@gamma $a)) $a) ". 所以只剩下证明" (@gamma $a) "是满足" (&<= (@alpha $c) $a)
           "的最大的" $c ". 假设" (∈ $c $CCCC) "使得" (&<= (@alpha $c) $a) ". 需要证明"
           (&<= $c (@gamma $a)) ". 根据" $gamma "单调, 有"
           (MB (&<= (@gamma (@alpha $c)) (@gamma $a)) ".")
           "根据伴随的定义, " (&<= $c (@gamma (@alpha $c))) ", 这就完成了证明.")
       (Li "(1) 推出 (2): 与上一情形类似.")
       (Li "(2) 推出 (4) 的证明."
           (P "假设对于任意的" (∈ $c $CCCC) ", " (@alpha $c) "是满足" (&<= $c (@gamma $a))
              "的最小的" (∈ $a $AAAA) ". 想要证明对于所有" (∈ $a $AAAA) ", " (∈ $c $CCCC)
              ", " (&xhArr (&<= (@alpha $c) $a) (&<= $c (@gamma $a))) ".")
           (P (@ $=>:id) ": 我们有" (&<= (@alpha $c) $a) ", 需要证明" (&<= $c (@gamma $a))
              ". 根据单调性, 我们有" (&<= (@gamma (@alpha $c)) (@gamma $a)) ". 根据假设, "
              (&<= $c (@gamma (@alpha $c))) ". "
              (Note "注意: 这里不能诉诸伴随的往返性质. 这是等价条件 (2) 中的假设."))
           (P (@ (Mi "&lArr;")) ": 我们有" (&<= $c (@gamma $a)) ". 想要" (&<= (@alpha $c) $a)
              ". 既然" (@alpha $c) "是满足" (&<= $c (@gamma $a^)) "的最小的" $a^ ", 而" $a
              "就是一个这样的" $a^ ", 那么必然有" (&<= (@alpha $c) $a) "."))
       (Li "(4) 推出 (1) 的证明. 如果对于所有" (&cm (∈ $a $AAAA) (∈ $c $CCCC)) "都有"
           (&<= (@alpha $c) $a) "当且仅当" (&<= $c (@gamma $a)) ", 那么对于所有"
           (&cm (∈ $a $AAAA) (∈ $c $CCCC)) "都有" (&<= (@alpha (@gamma $a)) $a) "和"
           (&<= $c (@gamma (@alpha $c))) "."
           (P "首先, 证明" (&<= (@alpha (@gamma $a)) $a) ". 根据假设, 这成立当且仅当"
              (&<= (@gamma $a) (@gamma $a)) ", 而后者平凡地成立. 另一边是相同的."))
       (Li "定义一些有用的记号: 集合" (&= (&darr $c $gamma) (setI $a (&<= $c (@gamma $a))))
           "和" (&= (&darr $alpha $a) (setI $c (&<= (@alpha $c) $a)))
           ". 那么前面的定理可以重新表达为"
           (MB (Tab "right left"
                    (list $ (&dashv $alpha $gamma))
                    (list $xhArr (@ (forall-in $c) (&= (@alpha $c) (app $min (&darr $c $gamma)))))
                    (list $xhArr (@ (forall-in $a) (&= (@gamma $a) (app $max (&darr $alpha $a)))))
                    (list $xhArr (@ (forall-in $a $c)
                                    (&xhArr (&<= (@alpha $c) $a) (&<= $c (@gamma $a)))))))
           (TNote "原文第三行中的" (@gamma $a) "写作" (@gamma $c) ", 应为笔误."))))
   (H3. #:id "sec-13.3" "推广到预序之外")
   (Ul
    (Li "我们想要一个伴随的一般定义, 它推广了上述四个条件的等价性.")
    (Li "为此, 我们首先要更形式化地处理这个向下的箭头.")
    (Li "令" $CCCC "和" $AAAA "是范畴. 那么, 对于一个对象" (∈ $c $CCCC) ", 范畴"
        (&darr $c $G) "是这样一个范畴, 其对象是对于每个对象" (∈ $a $AAAA) "的态射"
        (&-> $c (app $G $a)) ". "
        (Note "这是" (Em "逗号范畴") " (comma category) 的一个实例, 它也解释了我们在上一节中为集合"
              (&darr $c $gamma) "和" (&darr $alpha $a) "所选用的记号.")
        "态射是交换三角形:"
        (CD 210 130
            `((c . ,(N 40 25 $c #:w 14)) (a . ,(N 150 25 (app $G $a) #:w 40))
              (b . ,(N 150 105 (app $G $a^) #:w 44)))
            (E 'c 'a $f) (E 'c 'b $f^ #:side 1) (E 'a 'b (app $G $g) #:d 24))
        "其中" (Func $c $f (app $G $a)) "和" (Func $c $f^ (app $G $a^)) "是两个对象.")
    (Li "既然我们有了一个范畴, 我们就有了一个可以在范畴论中推广的" (Q "最小元素")
        "的概念. 这意味着: 性质 (2) 的范畴论推广将是, 对于所有对象" (∈ $c $CCCC)
        ", 范畴" (&darr $c $G) "都有一个始对象."
        (P "这是" (Em "伴随的一个定义") "."))
    (Li "推广 (3) 时, 我们需要构建一个范畴" (&darr $F $a) ". 对于对象" $c "和态射" $f
        ", 这个范畴具有对象" (Func (app $F $c) $f $a) ". 那么, " (&darr $F $a)
        "中的一个态射仍然是一个三角形:"
        (CD 210 130
            `((c . ,(N 45 25 (app $F $c) #:w 40)) (a . ,(N 160 25 $a #:w 14))
              (b . ,(N 45 105 (app $F $c^) #:w 44)))
            (E 'c 'a $f) (E 'b 'a $f^ #:side 1) (E 'b 'c)))
    (Li "令"
        (adjoint-pair $CCCC $AAAA $F $G)
        "最后, 推广 (1) 有点棘手. 令" (&: $eta (&=> $id (&compose $G $F))) ", "
        (&: $epsilon (&=> (&compose $F $G) $id)) ". 那么, 我们有" (Em "相干条件")
        " (coherence condition). "
        (Note "相干条件的想法本质上就是" (Q "从预序推广到范畴时, 你添加到定义中的等式")
              ". 在这里, 我们通过单位引入了在" $CCCC "和" $AAAA
              "之间往来的额外方式. 如果我们不小心的话, 这可能会给我们的范畴添加许多额外的态射. "
              "所以, 相干条件限制了态射的这种增殖. 思考一下没有这些相干条件会发生什么是有益的; "
              "最容易看出的是, 范畴" (&darr $c $G) "中的始性会遭到破坏."))
    (Li "最后一个推广是 (4). 用范畴论的话来说, 这是说对于所有" (∈ $c $CCCC) "和" (∈ $a $AAAA)
        ", 都有在" $a "和" $c "上自然的"
        (&cong (appl $AAAA (app $F $c) $a) (appl $CCCC $c (app $G $a))) "."
        (P (Q "在" $a "和" $c "上自然")
           "是什么意思? 嗯, 我们需要两个具有相容的定义域的函子. "
           "直觉: 取定义声称是自然的所有那些东西, 并" (Q "在它们上面戳一个洞")
           ". 以下是这些洞: "
           (func (appl $AAAA (app $F $dummy_1) $dummy_2) (&c* $C^op $AAAA) $Set) "和"
           (func (appl $CCCC $dummy_1 (app $G $dummy_2)) (&c* $C^op $AAAA) $Set)
           ". 那么, 这个定义是说这两个函子之间必须存在一个自然同构."))
    (Li "将所有这些定义打包在一起:"
        ((Def "57" "伴随")
         "令"
         (adjoint-pair $CCCC $DDDD $F $G)
         "是一对函子. 那么, 如果以下等价定义中的任意一个成立, 就称函子" $F
         (Em "左伴随") "于" $G ", 记作" (&dashv $F $G) ":"
         (Ul
          (Li (Em "单位和余单位") ": 存在一对自然变换"
              (&: $eta (&=> (Id $CCCC) (&compose $G $F))) "和"
              (&: $varepsilon (&=> (&compose $F $G) (Id $DDDD))) ", 它们满足" (Em "三角恒等式") ":"
              (CD 460 125
                  `((f . ,(N 30 25 $F #:w 14)) (fgf . ,(N 150 25 (: $F $G $F) #:w 36))
                    (f2 . ,(N 150 102 $F #:w 14))
                    (g . ,(N 280 25 $G #:w 14)) (gfg . ,(N 400 25 (: $G $F $G) #:w 38))
                    (g2 . ,(N 400 102 $G #:w 14)))
                  (E 'f 'fgf (: $F $eta) #:double? #t)
                  (E 'fgf 'f2 (: $varepsilon $F) #:double? #t #:d 20)
                  (E 'f 'f2 (_ $1 $F) #:double? #t #:side 1 #:d 16)
                  (E 'g 'gfg (: $eta $G) #:double? #t)
                  (E 'gfg 'g2 (: $G $varepsilon) #:double? #t #:d 20)
                  (E 'g 'g2 (_ $1 $G) #:double? #t #:side 1 #:d 16))
              (TNote "原文第二个三角形中的" (: $eta $G) "和" (: $G $varepsilon) "分别写作"
                     (: $G $eta) "和" (: $varepsilon $G) ", 应为笔误."))
          (Li (Em "hom集的自然同构") ": 对于任意的对象" (∈ $c $CCCC) "和" (∈ $d $DDDD)
              ", 存在一个同构:"
              (MB (&cong (appl $DDDD (: $F $c) $d) (appl $CCCC $c (: $G $d))) ",")
              "它" (Em "在" $c "和" $d "上是自然的") ", 即以下两个函子之间存在一个自然同构:"
              (CD 270 96
                  `((c . ,(N 50 48 (&c* $C^op $DDDD) #:w 60)) (s . ,(N 230 48 $Set #:w 26)))
                  (E 'c 's (appl $DDDD (: $F $dummy) $dummy) #:shift -6 #:bend -18)
                  (E 'c 's (appl $CCCC $dummy (: $G $dummy)) #:shift 6 #:bend 18 #:side 1)))
          (Li (Em "始性条件") ": 对于每个对象" (∈ $c $CCCC) ", 范畴" (&darr $c $G)
              "都有一个始对象.")
          (Li (Em "终性条件") ": 对于每个对象" (∈ $d $DDDD) ", 范畴" (&darr $F $d)
              "都有一个终对象.")))))
   (H3. #:id "sec-13.4" "例子")
   (Ul
    (Li "范畴" $CCCC "具有终对象, 当且仅当存在一个具有右伴随的函子" (func $F $CCCC $1) " (" $1
        "是单对象范畴)."))
   (H2. #:id "ch-14" "初等topos")
   (P (Note "本章在很大程度上基于 " (Cites 21) " 的第32章和第33章. 本章仍在撰写之中.")
      (Ul
       (Li (Em "topos") "是一个其内语言类似于集合论的范畴. 如果你愿意, 你可以把它想成是"
           (Q "数学的" (Code "#lang")) ": 它给出了所有数学符号的一种内在于某个范畴的重新解释, 比如"
           (&cm $conj:id $disj:id $exists:id $forall:id $=>:id) ", 集合构造记号, 等等.")
       (Li "我们到目前为止讨论过的许多范畴" -- "预层范畴, " $G "-集合的范畴, 有限转移系统的范畴" --
           "都是topos的例子.")
       (Li "今天我们将讨论初等topos, 也就是其内语言为直觉主义高阶逻辑的topos. "
           "这意味着排中律和选择公理在这些topos中可能不成立 (即像" (&neg (&neg $varphi))
           "这样的逻辑陈述可能并不蕴涵" $varphi ").")
       (Li "为此, 我们将研究" (Em "子集") "这一关键的集合论关系, 它是两个对象之间的一种特殊关系, "
           "说的是一个对象是另一个对象的" (Em "部分") ". 一旦掌握了子集的范畴化 (categorification), "
           "我们就将用它来定义其他的逻辑联结词.")))
   (H3. #:id "sec-14.1" "对象的部分")
   (Ul
    (Li "回忆一下单态射的定义, 它是包含映射 (或者说单射函数) 的范畴化. 来自作业:"
        ((Def "58" "单态射")
         "令" $CCCC "是一个范畴. 态射" (Func $X $f $Y) "是一个" (Em "单态射")
         ", 如果对于任意的态射"
         (CD 170 66
             `((z . ,(N 30 33 $Z #:w 16)) (x . ,(N 140 33 $X #:w 16)))
             (E 'z 'x $g_1 #:shift -4) (E 'z 'x $g_2 #:shift 4 #:side 1))
         "若" (&= (&compose $f $g_1) (&compose $f $g_2)) "则" (&= $g_1 $g_2)
         ". 这个性质称为" $f "的" (Em "左消去") ". 单态射通常用钩状箭头画出, 就像"
         (&hook-> $X $Y) "这样."))
    (Li "在作业中我们看到, 在有限集合的范畴中, 一个函数是单射当且仅当它是单态射. "
        "单射标识子集, 所以单态射将标识子对象.")
    (Li "单态射给了我们一个自然的子集的范畴化的概念, 它将被称为" (Em "对象的部分") ":"
        ((Def "59" "对象的部分")
         "令" $CCCC "是一个范畴, " $X "是" $CCCC "中的一个对象. 那么, 如果存在一个单态射"
         (&hook-> $Y $X) ", 就称" $Y "是" $X "的一个" (Em "部分") ".")))
   (H3. #:id "sec-14.2" "子对象分类子")
   (Ul
    (Li "子对象分类子是特征函数的范畴化."
        ((Def "60" "特征函数")
         "令" $S "是一个集合, " (&sube $A $S) ". 那么, " $A "的" (Em "特征函数") ", 记作"
         (func $chi_A $S $T/F) ", 是函数: "
         (TNote "原文此处写作" (func $chi_A $A $T/F) ", 应为笔误.")
         (MB (&= $chi_A (&\|-> $x (Cases (list $top (Txt "如果&nbsp;" (∈ $x $A)))
                                         (list $bottom (Txt "否则"))))))))
    (Li "直觉上, 特征函数应该与它们定义于其上的子集构成双射. 我们可以如下看出这一点. "
        "假设我们在有限集合的范畴中有下图:"
        (CD 230 120
            `((s . ,(N 40 98 $S #:w 16)) (o . ,(N 160 22 (setE $star) #:w 30))
              (t . ,(N 160 98 $T/F #:w 50)))
            (E 'o 't $tru #:d 22) (E 's 't $chi_A))
        "定义" (&: $tru (&\|-> $star $top)) ". 那么, 存在一个集合" $B ", 它是沿着态射" $tru
        "和" $chi_A "的拉回, 并且这个集合" $B "必然同构于" $A ". "
        (TNote "原文此处写作沿着态射" (func $! $B $star) "和" $chi_A "的拉回, 应为笔误; "
               $! "是拉回所得方块的上边."))
    (Li "这个设置自然地引出了一个范畴论定义:"
        ((Def "61" "子对象分类子")
         "令" $CCCC "是一个具有终对象的范畴, " $Omega "是" $CCCC "中的一个对象. 那么, 态射"
         (func $tru $One $Omega) "被称为" $CCCC "的一个" (Em "子对象分类子")
         ", 如果对于每个单态射" (&: $j (&hook-> $U $X)) ", 都存在唯一的态射"
         (func $chi_j $X $Omega) ", 称为" (Em $j "所表示的子对象的分类态射") ", 使得下图:"
         (CD 210 122
             `((u . ,(N 50 22 $U #:w 16)) (o . ,(N 150 22 $1 #:w 14))
               (x . ,(N 50 100 $X #:w 16)) (w . ,(N 150 100 $Omega #:w 16)))
             (E 'u 'o $!) (E 'u 'x $j #:hook? #t) (E 'o 'w $tru #:d 22) (E 'x 'w $chi_j))
         "是一个沿着" $chi_j "和" $tru "的拉回. "
         (TNote "原文此处写作沿着" $chi_j "和" $! "的拉回, 应为笔误.")
         "在这种情况下, 对象" $Omega "被称为" (Em "真值对象") "."))
    (Li "在有限集合的范畴中, 二元素集" $T/F "是真值对象, 而映射" (func $tru (setE $star) $T/F)
        "是子对象分类子. "
        (TNote "原文此处写作" (func $tru (setE $star) $top) ", 应为笔误."))
    (Li "子对象分类子在不同的范畴里可以有趣得多! 让我们看一个例子."
        ((Def "62" "树topos")
         "考虑以下称为" $NN_-> "的范畴:"
         (CD 390 44
             `((a . ,(N 30 22 $0 #:w 14)) (b . ,(N 110 22 $1 #:w 14)) (c . ,(N 190 22 $2 #:w 14))
               (d . ,(N 270 22 $3 #:w 14)) (e . ,(N 350 22 $..h #:w 20)))
             (E 'a 'b) (E 'b 'c) (E 'c 'd) (E 'd 'e))
         (Em "树topos") "是" $NN_-> "上的预层的范畴, 记作" (app $Psh $NN_->) ". "
         (TNote "原文此处将" (Q $NN_-> "上的预层") "中的" $NN_-> "写作" $NN_<-
                ", 下面第一幅图中的标签也是如此, 应为笔误.")))
    (Li "我们还没有定义什么是topos, 所以就把上述内容当作一种特殊的预层范畴的定义吧. "
        "不过, 让我们看看这个范畴中的子对象分类子是什么. 首先, 让我们看看单态射长什么样. "
        "以下是单态射的一个例子:"
        mono-picture
        "红色箭头是一个自然变换" (&=> $Q $P)
        ", 其中自然变换的每个分量都是一个单射函数. 与有限集合中的情况类似, 预层范畴中的一个自然变换"
        (&: $alpha (&=> $P $Q)) "是单态射, 当且仅当每个分量都是单射.")
    (Li "这个范畴的对象可以被想成是" (Q "在特定时刻为真的事实的集合") ". 它们将对应于"
        (Em "Kripke模型") ", 而单态射将对应于Kripke子世界.")
    (Li "现在我们可以思考真值对象了. 它是这样的:"
        omega-picture
        "形式化地说, " $Omega "是一个预层, 它将每个对象映射到集合"
        (setE $top $1 $2 $..c) ", 并将每个态射映射到前驱函数, 该函数将" $1 "映射到" $top
        ", 将" $top "映射到" $top ". 直觉上, 把每个集合的每个元素想成是表示"
        (Q "直到某事为真的步数") ". 按照这种直觉, 一个非零值表示某事在特定的时间步为假.")
    (Li "给定这个真值对象, 我们可以这样设计子对象分类子: 取每个时间步, "
        "并将其映射到该时间步剩余的" (Q "燃料") "的步数:"
        true-picture)
    (Li "让我们使用这个真值对象来找出上述" $alpha "的分类态射. 我们需要找到一个态射"
        (Func $P $chi_alpha $Omega) ".")
    (Li "仅仅是子对象分类子的存在, 就已经迫使你的范畴以类似于集合的方式行事. 一个例子: "
        "每个具有子对象分类子的范畴都是" (Em "平衡的")
        " (balanced), 意思是如果两个对象之间存在满态射和单态射, 那么它们是同构的. "
        "这就像在集合中一样, 那里单射和满射的存在蕴涵了同构."))
   (H3. #:id "sec-14.3" "广义元素")
   (P "重要的图像: 子对象分类子给了我们集合构造记号的一种解释. "
      (Note "将" (app $varphi $x) "想成是一个带有类型为" $X "的自由变量的开项.")
      (CD 300 130
          `((s . ,(N 80 22 (setI (∈ $x $X) (app $varphi $x)) #:w 110)) (o . ,(N 240 22 $1 #:w 14))
            (x . ,(N 80 105 $X #:w 16)) (w . ,(N 240 105 $Omega #:w 16)))
          (E 's 'o) (E 's 'x #:hook? #t) (E 'o 'w $tru #:d 22) (E 'x 'w (app $varphi $x))))
   (P "我们可以说" (Em $X "的一个元素满足" $varphi) ", 如果我们能够找到一个态射" $x_0
      ", 使得下图交换:"
      (CD 400 130
          `((s . ,(N 180 22 (setI (∈ $x $X) (app $varphi $x)) #:w 110)) (o . ,(N 340 22 $1 #:w 14))
            (z . ,(N 30 105 $1 #:w 14))
            (x . ,(N 180 105 $X #:w 16)) (w . ,(N 340 105 $Omega #:w 16)))
          (E 's 'o) (E 's 'x #:hook? #t) (E 'o 'w $tru #:d 22) (E 'x 'w (app $varphi $x))
          (E 'z 's) (E 'z 'x $x_0)))
   (P "这往往太强了, 例如在Kripke语义中. 于是广义元素登场:")
   (P "我们说" (&entail $U $varphi) " (读作" (Q $U "力迫" $varphi) ").")
   (H3. #:id "sec-14.4" "Kripke-Joyal语义")
   (Ul
    (Li "Kripke-Joyal语义给了我们一幅在topos内部工作的完整图景.")
    (Li "如果你熟悉分离逻辑的论文, 那么这些看起来会非常眼熟."))
   (H3. #:id "sec-14.5" "初等topos")
   (Ul
    (Li "Kripke-Joyal语义告诉我们需要我们的范畴支持哪些特性, 这就是初等topos:"
        ((Def "63" "初等topos")
         "一个范畴" $CCCC "是初等topos, 当且仅当它具有积, 余积, 指数对象, 始对象, 终对象, "
         "真值对象, 并且满足对于每个对象" $X ", 切片范畴" $C/X "都具有积."))
    (Li "每个预层范畴都是初等topos (!!)."))
   (H2. #:id "ch-15" "层语义")
   (P (Note "本章在很大程度上基于Alex Simpson的这份笔记: "
            (Href "https://alexksimpson.github.io/Talks/TutorialOnSheafSemantics.pdf"
                  "https://alexksimpson.github.io/Talks/TutorialOnSheafSemantics.pdf") ".")
      "上次我们提到, 层充当了" (Q "数学的hash-lang")
      ". 更精确地说, 这意味着层提供了" (Em "高阶直觉主义逻辑")
      "的一种模型. 在这个逻辑中可以表达大量的数学; 作为一个粗略的近似, "
      "想想在Rocq中使用Prop (并且不用Inductive) 能写下什么, 或者在Isabelle/HOL中能表达什么. "
      "这个逻辑的标准模型将命题解释为经典的真值 (要么真, 要么假), "
      "而每个层范畴则提供了一种非标准的解释, 事实证明它往往便于对PL中出现的情形进行建模. "
      "本章精简地呈现了层得以做到这一点的关键想法. "
      "我们不去涵盖完整的高阶直觉主义逻辑, 而将只涵盖直觉主义命题逻辑:"
      (MB (&::= (&cm $varphi $psi)
                (Alt $top $bottom (&conj $varphi $psi) (&disj $varphi $psi)
                     (&=> $varphi $psi) $a)) ".")
      "这个逻辑由通常的直觉主义逻辑联结词, 再加上某个原子命题" $a "的集合构成.")
   (P "最终我们将会看到如何使用所谓的" (Em "层语义")
      "来解释这个逻辑. 我们将循序渐进, 首先谈论Kripke语义, 然后是预层语义.")
   (H3. #:id "sec-15.1" "Kripke语义")
   (P "Kripke语义关心的是描述随时间变化的信念. 例如, 在过去, 我们相信夜空中有3个天体: "
      "一颗晨星和一颗昏星. 然后, 近来我们得知晨星和昏星事实上都是金星, "
      "并且发现了像土星和冥王星这样的新行星."
      sky-picture)
   (P "我们可以用一个推广的真值集合来解释直觉主义命题逻辑的联结词, 从而描述这种情况. "
      "Kripke语义的关键想法是引入一个" (Em "可能世界") "的集合" $W
      ", 其元素表示知识的状态. 这些知识的状态按照一个" (Em "可及关系") $<=:id
      "形成偏序; 关系" (&<= $w $w^) " (读作" (Q "世界" $w^ "是从" $w "可及的")
      ") 表示知识的状态" $w "可以演化为" $w^ "这样的情况. 对于上面的行星例子, 我们可以将" $W
      "设为三元素集" (setE $world-before $world-recently $world-now) ", 其序为"
      (&<= $world-before $world-recently $world-now) ".")
   (P "每个命题" $varphi "都被解释为" $W "的一个子集, 它给出了" $varphi
      "在其中成立的可能世界的集合. 对于这种解释而言, 至关重要的是" (Em "单调性")
      "这一性质, 它建模了知识随时间稳定这一事实: 如果" $varphi "在世界" $w
      "中成立, 那么它也在从" $w "可及的所有世界中成立. 直觉主义命题逻辑的Kripke语义如下."
      (eqn* ((deno $dummy) $: (&-> $Formula (powerset $W)))
            ((deno $top) $= $W)
            ((deno $bottom) $= $empty:set)
            ((deno (&conj $varphi $psi)) $= (&cap (deno $varphi) (deno $psi)))
            ((deno (&disj $varphi $psi)) $= (&cup (deno $varphi) (deno $psi)))
            ((deno (&=> $varphi $psi)) $=
             (setI $w (Txt "对于所有&nbsp;" (&>= $w^ $w) ", 如果&nbsp;" (∈ $w^ (deno $varphi))
                           "&nbsp;那么&nbsp;" (∈ $w^ (deno $psi)))))))
   (P "在这些定义当中, " $=>:id "的解释是最有趣的. 一种朴素的解释是, " (&=> $varphi $psi)
      "在世界" $w "中成立当且仅当" (∈ $w (deno $varphi)) "蕴涵" (∈ $w (deno $psi))
      ". 这种解释在这里不是有效的, 因为它不能满足单调性.")
   (P "这些语义的设计使得你对于直觉主义命题逻辑的证明规则具有可靠的解释: 如果"
      (!- $varphi_1 $..c $varphi_n $psi) ", 那么"
      (&sube (&cap (deno $varphi_1) $..c (deno $varphi_n)) (deno $psi)) ", 其中" $vdash:id
      "是直觉主义的句法蕴涵. 在这种意义上, Kripke语义提供了命题逻辑的通常规则的一种"
      (Q "领域特定的重新解释") ", 其中每个公式" $varphi "都指称偏序集" $W "的一个单调子集"
      (deno $varphi) ".")
   (P "作为这种重新解释的一个例子, 考虑按照" (Em "反向") "包含来排序的偏序集" $NN
      ", 于是如果自然数" $n "比" $m (Em "更小") ", 那么" $n "是从" $m
      "可及的. 这给出了用于" (Em "步进索引") "的一种直觉主义命题逻辑的语义. "
      (Note (Cites 12) " Derek Dreyer, Amal Ahmed, and Lars Birkedal. "
            "Logical step-indexed logical relations. In "
            (I "2009 24th Annual IEEE Symposium on Logic In Computer Science")
            ", pages 71&ndash;80. IEEE, 2009."))
   (H3. #:id "sec-15.2" "预层语义")
   (P "预层语义将Kripke语义中的偏序集" (tu0 $W $<=:id) "推广至范畴" $CCCC ". 元素" (∈ $w $W)
      "被推广至" $CCCC "的对象" $c ", 而可及关系" (&>= $w^ $w) "被推广至态射" (func $f $c^ $c)
      ". 关于这个推广, 有两点值得注意. 首先, 现在任意给定的两个对象之间可以有多个这样的态射"
      $f "; 直觉上, 这就像是传统Kripke语义的一种推广, 其中从一个世界去往另一个世界可以有多种不同的"
      (Q "方式") ". 其次, 这里发生了一点方向上的反转: 可及关系" (&>= $w^ $w) "变成了态射"
      (&-> $c^ $c) "的存在. 这种方向的反转与这样一个事实有关, 即范畴" $CCCC
      "上的预层是反变的; 也就是说, 是函子" (&-> $C^op $Set) ".")
   (P "预层语义不将每个公式解释为" $W "的一个单调子集, 而是将每个公式解释为" $CCCC
      "上的一个所谓的" (Em "筛") ".")
   ((Def "64")
    "范畴" $CCCC "上的一个" (Em "筛") "是" $CCCC "中的态射的一个汇集" $S
    ", 它在前复合下封闭, 其含义是如果" $f->c "在" $S "中, 那么对于任意的态射" $g->c ", "
    (Func $c^^ $g $c^ $f $c) "也在" $S "中.")
   (P "直觉上, 一个包含态射" $f->c "的筛" $S "表示这样一个命题" $varphi ": 如果当前处于世界" $c
      ", 那么在通过" $f "转移到世界" $c^ "时, " $varphi "将变为真. 要求" $S
      "在前复合下封闭提供了单调性的一种推广.")
   (P (Em "预层语义") "是Kripke语义的相应推广, 其中命题被解释为筛:"
      (eqn* ((deno $dummy) $: (&-> $Formula (setE (Txt $CCCC "&nbsp;上的筛"))))
            ((deno $top) $= (Txt $CCCC "&nbsp;中所有态射的集合"))
            ((deno $bottom) $= $empty:set)
            ((deno (&conj $varphi $psi)) $= (&cap (deno $varphi) (deno $psi)))
            ((deno (&disj $varphi $psi)) $= (&cup (deno $varphi) (deno $psi)))
            ((deno (&=> $varphi $psi)) $= $implication-sieve))
      "就像在Kripke语义中一样, Kripke逻辑的预层语义也会使得直觉主义逻辑的蕴涵有效.")
   (P "以下命题验证了预层语义的确推广了偏序集的情形.")
   ((Env "命题" "15.2.1")
    "对于任意的偏序集" (tu0 $W $<=:id) ", " $W "的单调子集与" $W^op "上的筛是相同的, 其中" $W
    "被视为一个瘦范畴, 并且预层语义与Kripke语义一致.")
   (P "特别地, 步进索引逻辑的Kripke语义对应于通常的自然数偏序集" (tu0 $NN $<=:id)
      "做成的瘦范畴的预层语义. (注意, 与上一节不同, 这个偏序集里的自然数是按通常的方式排序的. "
      "预层语义中出现的" (Sf "op") "自动执行了我们在上一节中手动完成的序关系的反转.)")
   (P "一个更有趣的例子是名字生成的预层语义. 我们将把有限单射的范畴" $FinInj^op
      "取作我们的索引范畴. 对象是有限集合" $Gamma ", hom是单射函数" (&-> $Gamma $Gamma^)
      ". 直觉上, 这表示了名字如何随时间变化: 一个单射函数" (&-> $Gamma $Gamma^)
      "将可用名字的集合从" $Gamma "扩充到" $Gamma^ ", 同时还可能顺便对" $Gamma
      "中的变量进行重命名.")
   (P "在由此得到的预层语义中, 命题" $varphi "的解释" (deno $varphi) "是满足以下条件的重命名"
      (func $r $Gamma $Gamma^) "的集合: 当" $Gamma^ (Q "可用") "时" $varphi
      "成立, 也就是说, " $Gamma "被改写为某个使得" $varphi "有效的新上下文" $Gamma^ ".")
   (P "注意到这是" (Em "证明相关的") " (proof-relevant), 其含义是所执行的替换的种类是重要的: "
      "可以有许多单射" (&-> $Gamma $Gamma^)
      ". 和往常一样, 这里有趣的情形是蕴涵, 它可以直接从上面的Kripke语义中读出.")
   (H3. #:id "sec-15.3" "层")
   (P "至此我们已经谈到了大多数常见的PL应用. 预层语义能让你走得很远: 需要用到层的情况并不那么常见.")
   (P "预层语义和Kripke语义非常适合建模一个命题在" (Em "何时") "变为真, 而层则非常适合建模一个命题在"
      (Em "何处") "变为真. 层不将索引范畴" $CCCC "的对象" $c "解释为知识的状态, 而是将其解释为"
      (Em "空间") "; 态射" (func $f $c^ $c) "表示" (Em "子空间包含") ", 它将一个较小的空间" $c^
      "映射到一个较大的空间" $c "之中. 于是, 层语义建模了一个给定的命题在其中为真的空间. "
      "在这种空间性的解读之下, Kripke语义和预层语义的单调性要求仍然是有意义的: 如果一个命题在空间"
      $c "中成立, 那么直觉上人们仍然会期望它在由某个包含" (func $f $c^ $c) "选出的子空间" $c^
      "中成立. 但是, 层语义所提供的空间设定增添了一个额外的转折, "
      "它不存在于预层语义和Kripke语义所提供的更具时间性的解读中: 一族" (Q "子空间")
      ($-family (&: $f_i:v (&-> $c^_i $c)) i∈I) "有可能联合起来" (Em "覆盖") "空间" $c ".")
   (P "层语义所提供的空间解释影响了析取的解读. 析取的Kripke/预层解读是说, "
      (&disj $varphi $psi) "在空间" $w "上成立, 如果要么" $varphi "在整个" $w "上成立, 要么" $psi
      "在整个" $w "上成立. 但是还有第三种可能性: 或许" $varphi "在" $w "的某一块" $w_1
      "上成立, 而" $psi "在" $w "的某一块" $w_2 "上成立, 并且" (&cm $w_1 $w_2) "一起覆盖了" $w ".")
   (P "将" (Q "空间") "解释为" (Q $RR "的子集") ", 将" (Q "包含")
      "解释为子集包含, 就给出了一个简单的例子. 这些空间连同它们的包含关系构成了一个瘦范畴"
      (powerset $RR) ". 在这个设定下, 具有共同陪域" $U "的态射族是" $RR "的子集的族"
      (_ (@ (_ $U $i)) i∈I) ", 其中对于所有" i∈I "都有" (&sube (_ $U $i) $U)
      ". 那么, 我们很自然地会说, 如果这样一个族的并为" $U ", 即" (&= (: (_ $Union $i) (_ $U $i)) $U)
      ", 它就" (Em "覆盖") "了" $U ". 对应于这种覆盖概念的层语义将每个命题" $varphi "解释为" $RR
      "的子集的一个汇集" (deno $varphi) "; 如果" (Q $varphi "在" $U "中处处为真") ", 那么子集" $U
      "就在" (deno $varphi) "中. 例如, 我们可以定义一个原子命题" $varphi "为" (Q "小于一")
      ", 其解释" (deno $varphi) "是" $RR "的包含于" $neginf-1 "的所有那些子集" $U
      "的汇集, 以及一个原子命题" $psi "为" (Q "大于零") ", 其解释" (deno $psi) "是包含于" $0-inf
      "的所有那些子集的汇集. 现在考虑析取" (&disj $varphi $psi) ". 直觉上, 这个命题应该在" $RR "中"
      (Em "处处") "成立, 因为每个实数要么小于一, 要么大于零: 我们应该期望"
      (&= (deno (&disj $varphi $psi)) (deno $top)) ", 即" $RR
      "的所有子集的集合. 但是, 预层语义是说"
      (&= (deno (&disj $varphi $psi)) (&cup (deno $varphi) (deno $psi)))
      ", 它仅由" $RR "的那些要么包含于" $neginf-1 "要么包含于" $0-inf
      "的子集构成. 层语义通过考虑到" $0-inf "和" $neginf-1 "构成了" $RR "的一个" (Em "覆盖")
      "这一事实来纠正这一点: 在层语义下, 析取" (&disj $varphi $psi) "在" $RR "的一个子集" $U
      "上成立, 如果存在" $U "的由两个子空间" (&cm $U_1 $U_2) "构成的覆盖" (&= $U (&cup $U_1 $U_2))
      ", 使得" $varphi "在" $U_1 "上成立而" $psi "在" $U_2 "上成立.")
   (P "更一般地, 层语义由一个称为" (Em "覆盖结构") " (coverage) 的关系" $T
      "参数化, 它说明具有共同陪域" $c "的一族给定的态射" $cover "何时算作" $c "的一个覆盖.")
   ((Def "65")
    "范畴" $CCCC "上的一个" (Em "覆盖结构") "是具有共同陪域" $c "的态射族和" $CCCC "的对象" $c
    "之间的一个关系" $T ". 如果" $T "将一个族" $cover "与一个对象" $c "联系起来, 我们就说" $cover
    "是" $c "的一个" (Em $T "-覆盖") ". 关系" $T "必须满足以下性质:"
    (Ul (Li "自反性: 对于每个对象" $c ", 单元素集" (setE (&: (Id $c) (&-> $c $c))) "都在" $T "中.")
        (Li "传递性: 如果" $cover "在" $T "中, 并且对于每个" i∈I ", 都存在" $T "中的一个族"
            ($-family (&: $f_ij (&-> $c_ij $c_i:v)) (∈ $j (_ $J $i))) ", 那么族"
            ($-family (&: (: $f_i:v $f_ij) (&-> $c_ij $c)) (&cm i∈I (∈ $j (_ $J $i))))
            "在" $T "中.")
        (Li "稳定性: 如果" $cover "在" $T "中, 并且" (func $g $c^ $c) "是映入" $c
            "的一个任意的态射, 那么存在一个族"
            ($-family (&: $f^_j (&-> $c^_j $c^)) (∈ $j $J)) ", 使得每个" (: $g $f^_j)
            "都通过某个" $f_i:v "分解; 也就是说, 对于每个" (∈ $j $J) ", 都存在一个" i∈I
            ", 使得对于某个" $g^ "有" (&= (: $g $f^_j) (: $f_i:v $g^)) ". "
            (TNote "原文此处写作" (&= (: $g (_ $f $j)) (: $f_i:v $g^)) ", 应为笔误."))))
   (P "这些覆盖结构的条件最好被直观地想象成画作树的态射族上的封闭条件. "
      "自反性是说, 只带有一个恒等态射的平凡的树算作一个覆盖; "
      "传递性是说, 一族覆盖树可以被嫁接到另一棵覆盖树上以形成一棵新的覆盖树; "
      "稳定性是说, 一棵覆盖树可以沿着态射" (func $g $c^ $c) "被" (Q "拉回") ".")
   (P "手里有了覆盖结构的定义, 直觉主义命题逻辑的层语义如下."
      (eqn* ((deno $dummy) $: (&-> $Formula (setE (Txt $CCCC "&nbsp;上的筛"))))
            ((deno $top) $= (Txt $CCCC "&nbsp;中所有态射的集合"))
            ((deno $bottom) $= (setI (func $f $c^ $c)
                                     (Txt $empty:set "&nbsp;是&nbsp;" $c^ "&nbsp;的一个&nbsp;" $T "-覆盖")))
            ((deno (&conj $varphi $psi)) $= (&cap (deno $varphi) (deno $psi)))
            ((deno (&disj $varphi $psi)) $=
             (setI (func $f $c^ $c)
                   (Txt "存在&nbsp;" $c^ "&nbsp;的一个&nbsp;" $T "-覆盖&nbsp;"
                        ($-family (&: $f_i:v (&-> $c_i:v $c^)) i∈I)
                        ", 使得对于所有&nbsp;" $i "&nbsp;有&nbsp;"
                        (∈ (: $f $f_i:v) (deno $varphi)) "&nbsp;或&nbsp;"
                        (∈ (: $f $f_i:v) (deno $psi)))))
            ((deno (&=> $varphi $psi)) $= $implication-sieve))
      (TNote (deno $bottom) "的定义在原文中写作" $empty:set "是" $c "的一个" $T "-覆盖, 应为笔误.")
      "和预层语义一样, 这个语义将每个命题解释为筛. 但是, 层语义满足一个额外的不变量. "
      "层语义所产生的每个筛都是所谓的" (Em $T "-封闭的")
      "; 我们在这里省略其形式化的定义, 但直觉上这是说, 如果一个命题对于一个覆盖族的每个分量都成立, "
      "那么它对于被覆盖的空间也成立.")
   (P "覆盖结构的例子:"
      (Ul
       (Li $RR "的子集的覆盖的概念构成了" (tu0 (powerset $RR) $sube:id)
           " (视为瘦范畴) 上的一个覆盖结构.")
       (Li "我们可以在命题公式的范畴" $Formula "上放置一个覆盖结构, 它规定, 如果"
           (: (&disj $varphi_1 $..c $varphi_n) $-\|\|- $varphi) ", 那么有限集合"
           (&cm $varphi_1 $..h $varphi_n) "覆盖公式" $varphi
           ". 直觉上, 这种覆盖结构的概念对应于将公式解释为模型的集合时所得到的覆盖概念.")
       (Li "对于范畴" $FinInj^op ", 有一种更为奇异的覆盖结构的概念, 它是通过宣布任意单元素集都是覆盖"
           "来给出的 (也就是说, 对于任意的" (&cm $Gamma $Gamma^ $r) ", "
           (setE (func $r $Gamma $Gamma^)) "覆盖" $Gamma "). 这个覆盖结构对应于一个被称为"
           (Em "Schanuel topos") "的层范畴, 并产生了一种层语义, 它可以用来谈论由"
           (Em "名义集合") " (nominal set) 所建模的名字生成. "
           (Note (Cites 30) " Andrew M Pitts. "
                 (I "Nominal sets: Names and symmetry in computer science")
                 ". Cambridge University Press, 2013."))))
   (H4. #:id "sec-15.3.1" "范畴在哪里?")
   (P "有人可能已经注意到, 预层或层的范畴在上述任何内容中都没有发挥作用. "
      "这是因为我们将讨论限制在了命题逻辑. 从命题逻辑转向一阶逻辑, 需要解释上下文中的公式"
      (!- $Gamma $varphi) ", 而这又需要解释上下文" $Gamma ", 并升级公式的语义以包含替换"
      (∈ $gamma (deno $Gamma)) ". 事实证明, 这种升级需要将每个" (deno $Gamma)
      "解释为一个预层 (在预层语义中) 或层 (在层语义中).")
   (P "我们简要地勾勒一下这种解释是如何运作的. 回忆一下之前的行星图. 将这幅图侧过来, "
      "我们就得到一幅位于范畴" $W^op "之上的气球图, 其中" $W "是偏序集"
      (&<= $world-before $world-recently $world-now) ". 这幅气球图定义了" $W^op "上的一个预层" $Sky
      ", 其元素建模了我们关于夜空中的天体的观念随时间的变化. "
      "这个预层可以充当一个一阶直觉主义逻辑的基本种类 (sort) " $Sky:sort "的解释. 那么, 逻辑谓词"
      (!- (&: $x $Sky:sort) (app $varphi $x))
      "指称子预层: 例如, 图中以黄色高亮显示的点描绘了与谓词" $varphi
      "相对应的一个子预层, 该谓词挑出了那些直至今日都被认为是行星的天体.")
   ))
