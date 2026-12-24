#lang racket
(provide cats_for_pl_p4)
(require "cats_for_pl_defs.rkt")
;local notation
(define $Eq (Sf "Eq"))
(define $func (Mi "func"))
(define $LHS (Rm "LHS"))
(define $RHS (Rm "RHS"))
(define $12 (Mn "12"))
(define $ZZ_3 (_ $ZZ $3))
(define $bul:id (Mi "&bull;"))
(define $<=:id (Mi "&le;"))
(define $C-set (: $CCCC (Mtext "-索引集合")))
(define $C-func (: $CCCC (Mtext "-索引函数")))
(define $npre (Mo "&npre;"))
(define-infix* (&npre $npre))
(define $rrarr (Mo "&rrarr;" #:attr* '((stretchy "false"))))
(define (Hat x)
  (Mover #:attr* '((accent "true")) x (Mo "&Hat;" #:attr* '((stretchy "false")))))
(define $g:hat (Hat $g))
(define $p:hat (Hat $p))
(define FxG (&c* $F $G))
(define @FxG (@ FxG))
(define <f.g> (tupa0 $f $g))
(define Eqfg (appl $Eq $f $g))
(define UxU (&c* $Unit $Unit))
;components of an indexed function, e.g. (alpha_ X)
(define (alpha_ X) (_ $alpha X))
(define (beta_ X) (_ $beta X))
(define (func_ A) (_ (app $func $p) A))
;P X, P f
(define (P: x) (: $P x))
(define (@P: x) (@ (P: x)))
;(yo X)(A)
(define (yo@ X . A*) (apply app (@ (Yo X)) A*))
(define (dotP q f) (: q (_ (Mo "&sdot;") $P) f))
(define (Elem . x*) (apply : $int x*))
;[a : A |- M : B]
(define (Class a A M B) (bra0 (!- (&: a A) (&: M B))))
;A with two parallel arrows to B, for use inside a line
(define (Parallel A f g B)
  (define (pad x) (: (Mspace #:attr* '((width "0.3em"))) x (Mspace #:attr* '((width "0.3em")))))
  (: A (__ (^^ $rrarr (pad f)) (pad g)) B))
;numbered diagram
(define (CDN n svg)
  (Div #:attr* `((id ,(string-append "eq-" n)) (style "position: relative"))
       svg
       (Div #:attr* '((style "position: absolute; right: 0; top: 50%; transform: translateY(-50%)"))
            (format "(~a)" n))))
;coloured curves with arrow heads of the same colour
(define (color-head color)
  `(marker ((id ,(string-append "p4-head-" color))
            (refX "5") (refY "5") (markerWidth "8") (markerHeight "10") (orient "auto"))
           (path ((d "M 0 2 L 6 5 L 0 8 z") (fill ,color) (stroke "none")))))
(define color-heads
  `(defs () ,@(map color-head '("red" "blue" "green"))))
(define (:curve color d #:dashed? [dashed? #f])
  `(path ((d ,d) (fill "none") (stroke ,color)
          (marker-end ,(format "url(#p4-head-~a)" color))
          ,@(if dashed? '((stroke-dasharray "5 4")) '()))))
(define (:dashed-line x1 x2 y)
  (:path (format "M ~a ~a H ~a" x1 y x2) #:dashed? #t))
(define (:dir x1 y1 x2 y2) (:arrow (pt x1 y1) (pt x2 y2)))
;a naturality square; a b on top, c d below
(define (square a b c d top left right bottom
                #:w [w 50] #:dx [dx 130] #:left-side [side -1] #:ld [ld 26] #:rd [rd 26])
  (CD (+ dx 170) 115
      (grid dx 66 #:x0 85 #:y0 24 #:w w `((a ,a) (b ,b)) `((c ,c) (d ,d)))
      (E 'a 'b top) (E 'a 'c left #:side side #:d ld)
      (E 'b 'd right #:d rd) (E 'c 'd bottom #:side 1)))
(define (down x) (: (Mo "&darr;" #:attr* '((form "prefix") (stretchy "false") (lspace "0") (rspace "0"))) x))
(define (equalizer-diagram X)
  (CD 310 65
      (grid 100 0 #:x0 50 #:y0 34 #:w 18 `((e ,X) (a ,$A) (b ,$B)))
      (E 'e 'a $h) (E 'a 'b $f #:shift -4) (E 'a 'b $g #:shift 4 #:side 1)))
(define cats_for_pl_p4
  (list
   (H2. #:id "ch-7" "Yoneda II: 索引集合论")
   (P "在上一章中, 我们看到了以范畴的对象为索引的函数的一个重要例子, "
      "它们构成了PL-积的分量. 这种以范畴的对象为索引的集合与函数的想法, "
      "在编程语言和范畴论中无处不在. 本章我们将花一些时间, 就这些构造本身来探索它们.")
   (P "你所熟悉的许多集合论概念都有" $CCCC "-索引的类似物:"
      (let ((cell (lambda (rule? . x*)
                    (keyword-apply
                     Td '(#:attr*)
                     `(((style ,(string-append "text-align: center; padding: 0.2em 0.8em"
                                               (if rule? "; border-bottom: 1px solid" "")))))
                     x*))))
        (Table
         #:attr* '((style "margin: auto; border-collapse: collapse; border-top: 1.5px solid; border-bottom: 1.5px solid"))
         (Tr (cell #t (B "普通")) (cell #t $CCCC (B "-索引")) (cell #t (B "直觉")))
         (Tr (cell #f "集合") (cell #f $CCCC "-索引集合") (cell #f "集合内部的一份" $CCCC "的拷贝"))
         (Tr (cell #f "函数") (cell #f $CCCC "-索引函数") (cell #f "多态函数"))
         (Tr (cell #f "笛卡尔积") (cell #f $CCCC "-索引积") (cell #f "尊重" $CCCC "-索引的笛卡尔积"))
         (Tr (cell #f "...") (cell #f) (cell #f)))))
   (P "我们将大量使用这些类比. 但在此之前, 以下是" $CCCC "-索引集合的正式定义: "
      (Note "用上你的类型检查器! 这些复合" $compose
            "中有些是态射的复合, 有些是函数的复合."))
   ((Def "17" (list $CCCC "-索引集合"))
    "对于范畴" $CCCC ", 一个" $CCCC "-索引集合" $F "是:"
    (Ul (Li "对于" $CCCC "中的每个对象" $X ", 有集合" (app $F $X) ", 它们构成一个集合族.")
        (Li "对于" $CCCC "中的每个态射" (Func $X $f $Y) ", 有函数"
            (func (app $F $f) (app $F $Y) (app $F $X))
            ", 满足以下两条" (Em "函子性性质") ":"
            (Ul (Li "保持恒等: " (&= (app $F (Id $X)) (Id (app $F $X))) ";")
                (Li "保持复合: 对于所有" (Func $X $f $Y $g $Z) ", 都有"
                    (&= (app $F (&compose $g $f)) (&compose (app $F $f) (app $F $g))) ".")))))
   (P $CCCC "-索引集合也称为" (B "预层") ". "
      (Note "我们很快就会看到, " $CCCC "-索引集合是一种称为" (Em "函子")
            "的一般现象的实例. 函子可以被想成是范畴之间的保持结构的映射.")
      "让我们看一些" $CCCC "-索引集合的例子:"
      (Ul (Li "考虑一个有" $1 "个对象" $bul:id "和一个恒等态射" $id "的范畴:"
              (CDN "7.1"
                   (CD 200 70 `((s . ,(N 100 58 $bul:id #:w 14 #:h 14)))
                       (Loop 's $id #:size 32)))
              "这个范畴的每个" $CCCC "-索引集合" $F "都是一个集合: 例如, 我们可以有"
              (&= (app $F $bul:id) (setE $a $b)) ". 由恒等的保持, 必有"
              (&= (app $F $id) (Id (setE $a $b))) ". 既然只有一个态射, 复合的保持是平凡的.")
          (Li "接下来, 让我们探索在一个更有趣的索引范畴上" $CCCC
              "-索引集合是什么样子, 这个范畴有两个对象, 每个对象各有一个恒等态射:"
              (CDN "7.2"
                   (CD 220 75 `((x . ,(N 65 60 $X #:w 16 #:h 18)) (y . ,(N 155 60 $Y #:w 16 #:h 18)))
                       (Loop 'x (Id $X) #:size 32) (Loop 'y (Id $Y) #:size 32)))
              "在这种情况下, 一个" $CCCC "-索引集合对应于一对集合. 例如, "
              (&= (app $F $X) (setE $a $b)) "而" (&= (app $F $Y) (setE $c $d))
              ". 和之前一样, 恒等的保持意味着" $F "将恒等映射到恒等.")
          (Li "现在让我们看一个不那么平凡的索引范畴的例子, 它带有一个非恒等的态射:"
              (CDN "7.3"
                   (CD 220 75 `((x . ,(N 65 60 $X #:w 16 #:h 18)) (y . ,(N 155 60 $Y #:w 16 #:h 18)))
                       (Loop 'x (Id $X) #:size 32) (Loop 'y (Id $Y) #:size 32) (E 'x 'y $f)))
              "在这个范畴中, 一个" $CCCC "-索引集合" $F "同样将两个对象映射到" $2
              "个集合, 例如" (&= (app $F $X) (setE $a $b)) "和" (&= (app $F $Y) (setE $c $d))
              ". 但是现在, " $F "必须对态射" $f "有一个作用: 我们可以选取任意的函数"
              (func (app $F $f) (app $F $Y) (app $F $X))
              ". 注意, 这里函数的方向与索引范畴中态射的方向相反. 例如, 我们可以选取"
              (&= (app $F $f) (&\|-> $x $a)) ". 所以, 这个范畴上的" $CCCC
              "-索引集合对应于" (Em "集合之间的函数") "." (Br)
              "将" $CCCC "-索引集合" $F "可视化为" (Q "气球") "图可能会很方便: (1) 在"
              $CCCC "中的每个对象" $X "上方, 画出集合" (app $F $X) "的一个图像; (2) 对于"
              $CCCC "中的每个态射" (Func $X $f $Y) ", 画出函数"
              (func (app $F $f) (app $F $Y) (app $F $X)) "的内部图像. "
              (TNote "原文此处写作" (func $f $Y $X) ", 应为笔误.")
              "例如, 我们可以将上面的" $F "画成以下的气球图:"
              (CD 250 185
                  `((x . ,(N 70 145 $X #:w 16 #:h 18)) (y . ,(N 180 145 $Y #:w 16 #:h 18)))
                  (Draw (:math 70 16 (app $F $X)) (:math 180 16 (app $F $Y))
                        (:ellipse 70 74 28 42) (:ellipse 180 74 28 42)
                        (:math 70 58 #:w 20 $b) (:math 70 90 #:w 20 $a)
                        (:math 180 58 #:w 20 $d) (:math 180 90 #:w 20 $c)
                        (:dir 171 60 82 86) (:dir 171 91 82 91)
                        (:math 125 55 (app $F $f)))
                  (E 'x 'y $f #:side 1)
                  (Loop 'x #:dir 'down #:size 22) (Loop 'y #:dir 'down #:size 22)))))
   (P "到了这里, 再考虑几个" $CCCC "-索引集合的情形也许是很好的练习. 特别地, "
      "对于以下这个有" $3 "个对象的范畴, 试着画出一个气球图来展示一个" $CCCC "-索引集合的例子:"
      (CDN "7.4"
           (CD 260 175
               `((a . ,(N 55 115 $A #:w 18 #:h 18)) (b . ,(N 130 60 $B #:w 18 #:h 18))
                 (c . ,(N 205 115 $C #:w 18 #:h 18)))
               (E 'a 'b $f) (E 'b 'c $g) (E 'a 'c $h)
               (Loop 'b $id #:size 32) (Loop 'a $id #:dir 'down #:size 32)
               (Loop 'c $id #:dir 'down #:size 32))))
   (H3. #:id "sec-7.1" $CCCC "-索引函数")
   (P "接下来, 让我们定义" $CCCC "-索引函数的概念, 它的行为应该类似于"
      (Q "多态函数") ": "
      (Note "我们很快就会看到, " $CCCC "-索引函数是一种称为函子" $F "和" $G "之间的"
            (Em "自然变换") "的一般现象的实例."))
   ((Def "18" (list $CCCC "-索引函数"))
    "给定一个范畴" $CCCC "和两个" $CCCC "-索引集合" $F "和" $G ", 一个" $CCCC "-索引函数"
    (&: $alpha (&=> $F $G)) "是一族函数" (func (alpha_ $X) (app $F $X) (app $G $X))
    ", 其中" $X "是" $CCCC "的对象, 它们满足以下" (Em "自然性条件") ": 对于任意的"
    $CCCC "态射" (Func $X $f $Y) ", 都有"
    (&= (&compose (alpha_ $X) (app $F $f)) (&compose (app $G $f) (alpha_ $Y)))
    ". 这个自然性条件可以可视化为一个交换方块:"
    (square (app $F $Y) (app $G $Y) (app $F $X) (app $G $X)
            (alpha_ $Y) (app $F $f) (app $G $f) (alpha_ $X)))
   (P "让我们再次过一遍" $CCCC "-索引函数的一些例子, 以便对它们的行为有所体会.")
   (P "回到" (EqRef "7.1") "中只有一个对象的范畴, " $CCCC
      "-索引函数就只是集合之间的函数. 具体来说, 设" (&= (app $F $bul:id) (setE $a $b))
      "而" (&= (app $G $bul:id) (setE $c $d)) ". 那么, 存在一个" $CCCC "-索引函数" $alpha
      ", 其中" (func (alpha_ $bul:id) (app $F $bul:id) (app $G $bul:id))
      "是一个函数. 自然性约束的满足多少有些平凡, 但值得作为练习检查一下. 注意, 这里" $alpha
      "有" $4 "种可能的选择, 集合" (app $F $bul:id) "和" (app $G $bul:id)
      "之间每个可能的函数对应一种.")
   (P "一个有趣得多的情形是" (EqRef "7.3") "中有" $2 "个对象且其间有一个态射的范畴. "
      "我们可以通过画一个" (Q "堆叠的气球图") "来可视化这个范畴中一个特定的" $CCCC
      "-索引函数" $alpha "的数据:"
      (CDN "7.5"
           (CD 390 345
               `((x . ,(N 120 300 $X #:w 16 #:h 18)) (y . ,(N 260 300 $Y #:w 16 #:h 18)))
               (Draw color-heads
                     (:math 120 16 (app $G $X)) (:math 260 16 (app $G $Y))
                     (:ellipse 120 75 26 44) (:ellipse 260 75 26 44)
                     (:math 120 60 #:w 20 $w) (:math 120 92 #:w 20 $z)
                     (:math 260 50 #:w 20 $m) (:math 260 75 #:w 20 $n) (:math 260 100 #:w 20 $o)
                     (:dir 250 51 133 57) (:dir 250 75 133 60) (:dir 250 100 133 64)
                     (:math 190 38 (app $G $f))
                     (:math 120 157 (app $F $X)) (:math 260 157 (app $F $Y))
                     (:ellipse 120 216 26 42) (:ellipse 260 216 26 42)
                     (:math 120 200 #:w 20 $b) (:math 120 232 #:w 20 $a)
                     (:math 260 200 #:w 20 $d) (:math 260 232 #:w 20 $c)
                     (:dir 250 203 132 229) (:dir 250 233 132 233)
                     (:math 190 200 (app $F $f))
                     (:curve "red" "M 109 60 C 40 90 40 210 108 232")
                     (:curve "red" "M 109 92 C 72 110 72 185 108 200")
                     (:curve "red" "M 271 50 C 365 80 365 215 272 232")
                     (:curve "red" "M 271 75 C 330 90 330 190 272 197")
                     (:curve "red" "M 271 100 C 306 115 306 185 272 203")
                     (:math 38 148 #:color "red" (alpha_ $X))
                     (:math 360 145 #:color "red" (alpha_ $Y)))
               (E 'x 'y $f #:side 1)
               (Loop 'x #:dir 'down #:size 22) (Loop 'y #:dir 'down #:size 22))))
   (P "在这幅图中, 我们有" (&= (app $G $X) (setE $w $z)) ", " (&= (app $G $Y) (setE $m $n $o))
      ", " (&= (app $F $X) (setE $b $a)) ", " (&= (app $F $Y) (setE $c $d))
      ". 那么, 一个特定的" $CCCC "-索引函数" (&: $alpha (&=> $G $F)) "是一族函数"
      (func (alpha_ $X) (app $G $X) (app $F $X)) "和" (func (alpha_ $Y) (app $G $Y) (app $F $Y))
      "; " $alpha "的这样一种选择的例子以红色画出. 为了检查这是" $alpha
      "的一种合法选择, 我们需要检查它满足自然性条件, 即"
      (&= (&compose (app $F $f) (alpha_ $Y)) (&compose (alpha_ $X) (app $G $f))) ". "
      (TNote "原文此处写作"
             (&= (&compose (app $F $f) (alpha_ $y)) (&compose (alpha_ $X) (app $G $F)))
             ", 应为笔误.")
      "为了检查这一点, 我们可以玩" (Q "双指游戏") ": 将你的手指放在" (app $G $Y)
      "的每个特定元素上, 沿着它可以走的两条可能的路径移动, 并确保你的手指最终落在"
      (app $F $X) "中的同一处. 例如, 跟随元素" $m ", 我们有" (&= (app (alpha_ $Y) $m) $c)
      ", 然后" (&= (app (app $F $f) $c) $a) "; 在另一条路径上, 我们有"
      (&= (app (app $G $f) $m) $w) ", 以及" (&= (app (alpha_ $X) $w) $a)
      ". 所以, 对于如何处理" $m ", 这两条路径意见一致, 而" (app $G $Y)
      "中起始元素的所有其他选择也是如此.")
   (P "到了这里, 对于" (EqRef "7.5") "中所示的" $CCCC "-索引集合" $F "和" $G
      ", 试着找出所有可能的" (&: $alpha (&=> $G $F)) "是一个很好的练习.")
   (H3. #:id "sec-7.2" $CCCC "-索引集合的范畴 (预层范畴)")
   (P "到了这里, 你也许嗅到了某种范畴论的气息: 对于任意的范畴" $CCCC
      ", 是否可以形成一个范畴, 其对象是所有可能的" $CCCC "-索引集合, 其态射是所有可能的"
      $CCCC "-索引函数? 确实可以, 但要表明这一点需要以下事实:"
      (Ul (Li "正如集合论中有恒等函数一样, " $CCCC "-索引集合论中也有恒等的" $CCCC
              "-索引函数. 对于每个" $CCCC "-索引集合" $P ", 存在一个" $CCCC "-索引函数"
              (&: (Id $P) (&=> $P $P)) ", 由"
              (&= (Id $P $X) (pare (Func (app $P $X) (Id (app $P $X)) (app $P $X))))
              "定义. 自然性条件相当于以下图的交换性. "
              (TNote "原文的图中将" $P "写作" $F ", 应为笔误.")
              (square (app $P $Y) (app $P $Y) (app $P $X) (app $P $X)
                      (Id (app $P $Y)) (app $P $f) (app $P $f) (Id (app $P $X)) #:left-side 1))
          (Li $CCCC "-索引函数也可以复合: " (&: $alpha (&=> $Q $R)) "和"
              (&: $beta (&=> $P $Q)) "的复合, 记作" (&: (&compose $alpha $beta) (&=> $P $R))
              ", 由" (&= (_ (@compose $alpha $beta) $X) (&compose (alpha_ $X) (beta_ $X)))
              "定义. 自然性条件相当于以下图的交换性. "
              (TNote "原文的图中将" (&cm $P $Q $R) "写作" (&cm $F $G $H) ", 应为笔误.")
              (CD 420 115
                  (grid 130 66 #:x0 70 #:y0 24
                        `((a ,(app $P $Y)) (b ,(app $Q $Y)) (c ,(app $R $Y)))
                        `((a^ ,(app $P $X)) (b^ ,(app $Q $X)) (c^ ,(app $R $X))))
                  (E 'a 'b (beta_ $Y)) (E 'b 'c (alpha_ $Y))
                  (E 'a^ 'b^ (beta_ $X) #:side 1) (E 'b^ 'c^ (alpha_ $X) #:side 1)
                  (E 'a 'a^ (app $P $f) #:d 26) (E 'b 'b^ (app $Q $f) #:d 26)
                  (E 'c 'c^ (app $R $f) #:d 26))))
      "由此我们可以断定以下定义是良形式的: "
      (Note "严格来说, 这个定义违反了我们最初的范畴定义 (" (DefRef "1")
            ") 中的某些基数限制. 不必担心; 最初的范畴定义可以加以调整以容纳这一事实, "
            "而不会使我们迄今为止所做的任何事情失效."))
   ((Def "19" (list $CCCC "-索引集合的范畴"))
    "令" $CCCC "是一个范畴. 那么, " (Em $CCCC "-索引集合的范畴") "是这样的范畴, 其对象是"
    $CCCC "-索引集合, 其态射是" $CCCC "-索引函数, 其中恒等态射和态射的复合如上定义.")
   (P "这个范畴也称为" (B $CCCC "上的预层范畴") ". 一般来说, " $CCCC
      "-索引集合论看起来有点像是" (Q "形状为" $CCCC) "的集合论. " $CCCC
      "-索引集合的范畴具有极其丰富的结构: 事实上, 它是一种称为" (Em "topos")
      "的东西, 我们稍后会回到这个概念. 就目前而言, 关于这个范畴, "
      "我们能说的最令人兴奋的事情是它是笛卡尔闭的, 这意味着它具有积. 让我们来表明这个事实:")
   ((Env "定理" "7.2.1")
    "令" $CCCC "是一个范畴. 那么, " $CCCC "上的预层范畴具有积.")
   (Proof
    "我们使用熟悉的涉及积的泛性质的内部论证来证明这一点. 我们首先确定一个候选的" $CCCC
    "-索引集合, 然后证明它满足" $CCCC "上的预层范畴中积的泛性质:"
    ((Def "20" (list $CCCC "-索引积"))
     "给定一个范畴" $CCCC "和两个" $CCCC "-索引集合" $F "和" $G ", " $F "和" $G "的"
     $CCCC "-索引积是由以下内容定义的" $CCCC "-索引集合" FxG ":"
     (Ul (Li "在对象" (∈ $X $CCCC) "上, "
             (&= (app @FxG $X) (&c* (app $F $X) (app $G $X))) ".")
         (Li "在态射" (Func $X $f $Y) "上, " (app @FxG $f) "是函数"
             (&-> (&c* (app $F $Y) (app $G $Y)) (&c* (app $F $X) (app $G $X)))
             ", 由"
             (&= (app @FxG $f)
                 (&\|-> (tu0 $x $y) (tu0 (app (app $F $f) $x) (app (app $G $f) $y))))
             "定义."))
     "与" FxG "相伴的有" $CCCC "-索引函数" (&: $pi_1 (&=> FxG $F)) "和"
     (&: $pi_2 (&=> FxG $G)) ", 定义如下:"
     (MB (Tab "right center left"
              (list (_ $pi (&cm $1 $X)) $: (&-> (app @FxG $X) (app $F $X)))
              (list $ $= (&\|-> (tu0 $x $y) $x))))
     "以及"
     (MB (Tab "right center left"
              (list (_ $pi (&cm $2 $X)) $: (&-> (app @FxG $X) (app $G $X)))
              (list $ $= (&\|-> (tu0 $x $y) $y)))))
    (P "首先我们需要表明" FxG "是一个" $CCCC "-索引集合:"
       (Ul (Li (Em "保持恒等") ":"
               (MB (deriv (app @FxG (Id $X))
                          (&\|-> (tu0 $a $b)
                                 (tu0 (app (Id (app $F $X)) $a) (app (Id (app $G $X)) $b)))
                          (&\|-> (tu0 $a $b)
                                 (appl (Id (&c* (app $F $X) (app $G $X))) $a $b))
                          (Id (&c* (app $F $X) (app $G $X))))))
           (Li (Em "保持复合") ": 对于态射" (Func $X $f $Y $g $Z) ":"
               (MB (Tab #:attr* '((columnspacing "0.4em 0.4em 2em"))
                        "right center left left"
                        (list (app @FxG (&compose $g $f)) $=
                              (&\|-> (tu0 $a $b)
                                     (tu0 (app (app $F (&compose $g $f)) $a)
                                          (app (app $G (&compose $g $f)) $b)))
                              (Mtext "定义"))
                        (list $ $=
                              (&\|-> (tu0 $a $b)
                                     (tu0 (app (@compose (app $F $f) (app $F $g)) $a)
                                          (app (@compose (app $G $f) (app $G $g)) $b)))
                              (Txt $F "和" $G "的函子性"))
                        (list $ $=
                              (&\|-> (tu0 $a $b)
                                     (appl (bra0 (&compose (app @FxG $f) (app @FxG $g))) $a $b))
                              (Mtext "定义"))
                        (list $ $= (&compose (app @FxG $f) (app @FxG $g)) $))))))
    (P "我们还需要表明" $pi_1 "和" $pi_2 "是" $CCCC "-索引函数. 令" (Func $X $f $Y) "是"
       $CCCC "中的一个态射. 那么, 我们必须表明以下自然性图是交换的:"
       (square (app @FxG $Y) (app $F $Y) (app @FxG $X) (app $F $X)
               (_ $pi (&cm $1 $Y)) (app @FxG $f) (app $F $f) (_ $pi (&cm $1 $X))
               #:w 90 #:dx 170 #:ld 42))
    (P "我们可以通过简单的计算来表明这一点. 令" (∈ (tu0 $a $b) (app @FxG $Y)) ". 那么, "
       (&= (appl (bra0 (&compose (app $F $f) (_ $pi (&cm $1 $Y)))) $a $b) (app (app $F $f) $a))
       ". 至于另一条路径, 我们有" (bra0 (app @FxG $f)) "应用于" (tu0 $a $b) "是序对"
       (tu0 (app (app $F $f) $a) (app (app $G $f) $b)) ", "
       (TNote "原文此处写作" (tu0 (app (app $F $f) $a) (app (app $F $f) $b)) ", 应为笔误.")
       "所以" (&compose (_ $pi (&cm $1 $X)) (bra0 (app @FxG $f))) "应用于" (tu0 $a $b)
       "是第一个分量" (app (app $F $f) $a) ". 相同的论证对于" (_ $pi (&cm $2 $X)) "也成立.")
    (P "接下来, 我们需要表明" (tu0 FxG $pi_1 $pi_2) "满足积的泛性质. 设有一个" $CCCC
       "-索引集合" Γ ", 带有" $CCCC "-索引函数" (&: $f (&=> Γ $F)) "和"
       (&: $g (&=> Γ $G)) ". 那么, 我们必须表明存在唯一的" $CCCC "-索引函数"
       (&: <f.g> (&=> Γ FxG)) ", 使得相关的图是交换的. 让我们将"
       (&: <f.g> (&=> Γ FxG)) "定义为:"
       (MB (Tab "right center left"
                (list (_ <f.g> $X) $: (&-> (app Γ $X) (app @FxG $X)))
                (list $ $= (&\|-> $a (tu0 (app (_ $f $X) $a) (app (_ $g $X) $a))))))
       "这个定义的自然性由" $f "和" $g "的自然性得出: 对于" $CCCC "的任意态射"
       (Func $Y $s $X) ", 我们有"
       (MB (&= (&compose (app @FxG $s) (_ <f.g> $X)) (&compose (_ <f.g> $Y) (app Γ $s))))
       "因为对于任意的输入" (∈ $a (app Γ $X)) ", 都有"
       (MB (Tab #:attr* '((columnspacing "0.4em 0.4em 2em"))
                "right center left left"
                (list (app $LHS $a) $=
                      (appl (bra0 (app @FxG $s)) (app (_ $f $X) $a) (app (_ $g $X) $a))
                      (Txt (_ <f.g> $X) "的定义"))
                (list $ $=
                      (tu0 (app (app $F $s) (app (_ $f $X) $a))
                           (app (app $G $s) (app (_ $g $X) $a)))
                      (Txt (app @FxG $s) "的定义"))
                (list $ $=
                      (tu0 (app (_ $f $Y) (app (app Γ $s) $a))
                           (app (_ $g $Y) (app (app Γ $s) $a)))
                      (Txt $f "和" $g "的自然性"))
                (list $ $= (app (_ <f.g> $Y) (app (app Γ $s) $a)) (Txt (_ <f.g> $Y) "的定义"))
                (list $ $= (app $RHS $a) $)))
       (TNote "原文在上面第三行中将" (_ $g $Y) "写作" (_ $g $X) ", 应为笔误.")
       "接下来, 对于任意的索引对象" $X ", 我们有以下等式, 这就确立了相关的积的图是交换的:"
       (MB (&cm (&= (&compose (_ $pi (&cm $1 $X)) (_ <f.g> $X)) (_ $f $X))
                (: $quad (&= (&compose (_ $pi (&cm $2 $X)) (_ <f.g> $X)) (_ $g $X)))) "."))
    "最后, 剩下的就是表明" <f.g> "的唯一性. 这可由函数外延性立即得出: 如果" <f.g>
    "要对于所有" $X "满足" (&= (&compose (_ $pi (&cm $1 $X)) (_ <f.g> $X)) (_ $f $X)) "和"
    (&= (&compose (_ $pi (&cm $2 $X)) (_ <f.g> $X)) (_ $g $X))
    ", 那么它必须如上定义.")
   (H2. #:id "ch-8" "Yoneda III: 可表性")
   (P "Yoneda引理的关键想法是, " $CCCC "的一份拷贝生活在与之对应的预层范畴之中. "
      "这使得来自" $CCCC "-索引范畴 (正如我们已经描述过的, 它具有极其丰富的结构) "
      "的想法, 定义和直觉" -- "包括积, 指数对象等等" -- "能够反射回索引范畴" $CCCC "之中.")
   (H3. #:id "sec-8.1" "可表对象")
   (P "要理解这幅图景, 我们的第一步是想出一种将范畴" $CCCC
      "注入其预层范畴的方式. 以下是一个令人费解的定义, 它解释了如何做到这一点:")
   ((Def "21" (list $X "处的可表" $CCCC "-索引集合"))
    (Em $X "处的可表" $CCCC "-索引集合") "记作" (Yo $X) " (读作" (Q "yo " $X) "), 由"
    (MB (Tab "right center left"
             (list (yo@ $X $A) $= (appl $CCCC $A $X))
             (list (yo@ $X (func $s $A^ $A)) $: (&-> (yo@ $X $A) (yo@ $X $A^)))
             (list $ $= (&\|-> (@ (func $f $A $X))
                               (@ (func (&compose $f $s) $A^ $X))))))
    "定义. "
    (TNote "原文在第二行中写作" (&-> (@ (Yo $A)) (@ (Yo $A^))) ", 应为笔误."))
   (P "乍看之下, 这个定义很难拆解. 所以我们将花一些时间在它上面. 对于" (Yo $X)
      ", 你应该有的直觉是, 它是" (Q "范畴" $CCCC "中对象" $X "的外部视角")
      ". 让我们从画一个气球图来描绘这样一个可表对象开始. 考虑以下的示例范畴:"
      (CDN "8.1"
           (CD 300 110
               (append (grid 100 70 #:x0 50 #:y0 24 #:w 22
                             `((x1 ,$X_1) (x2 ,$X_2) (x3 ,$X_3))
                             `(#f (z ,$Z) #f)))
               (E 'x1 'x2 $g_1) (E 'x2 'x3 $g_2)
               (E 'x1 'z $f_1) (E 'x2 'z $f_2) (E 'x3 'z $f_3))))
   (P "让我们画一个气球图来可视化" (Yo $Z) ":"
      (CD 540 440
          `((x1 . ,(N 200 345 $X_1 #:w 22)) (x2 . ,(N 300 345 $X_2 #:w 22))
            (x3 . ,(N 400 345 $X_3 #:w 22)) (z . ,(N 300 415 $Z #:w 22)))
          (Draw (:math 110 26 #:w 80 (app (Yo $Z) $X_1))
                (:math 300 22 #:w 80 (app (Yo $Z) $X_2))
                (:math 450 22 #:w 80 (app (Yo $Z) $X_3))
                (:math 236 285 #:w 80 (app (Yo $Z) $Z))
                (:ellipse 110 100 75 58) (:ellipse 300 95 42 58)
                (:ellipse 450 95 30 58) (:ellipse 300 239 32 58)
                (:math 110 75 #:w 100 (&compose $f_3 $g_2 $g_1))
                (:math 110 103 #:w 80 (&compose $f_2 $g_1))
                (:math 110 131 $f_1)
                (:math 300 76 (&compose $f_3 $g_2)) (:math 300 110 #:w 30 $f_2)
                (:math 450 95 #:w 30 $f_3) (:math 300 242 #:w 40 (Id $Z))
                (:dir 272 76 154 76) (:dir 286 110 136 104)
                (:dir 438 93 329 79)
                (:dir 282 232 122 136) (:dir 300 228 300 123) (:dir 316 230 443 107)
                (:math 221 61 #:w 80 (app (Yo $Z) $g_1))
                (:math 385 68 #:w 80 (app (Yo $Z) $g_2))
                (:math 172 200 #:w 80 (app (Yo $Z) $f_1))
                (:math 334 166 #:w 80 (app (Yo $Z) $f_2))
                (:math 422 175 #:w 80 (app (Yo $Z) $f_3))
                (:dashed-line 20 520 315))
          (E 'x1 'x2 $g_1) (E 'x2 'x3 $g_2)
          (E 'x1 'z $f_1) (E 'x2 'z $f_2) (E 'x3 'z $f_3)))
   (P "为了建立直觉, 你应该将" (Yo $Z) "想成是在描述" (Q $CCCC "中每个其他对象对于" $Z "的视角")
      ". 进一步拆解:"
      (Ul (Li "让我们先看" (Yo $Z) "在" $Z "上的作用. 展开定义, 我们有:"
              (MB (&= (yo@ $Z $Z) (appl $CCCC $Z $Z) (setE (Id $Z))))
              "所以, 多少有些空洞地, 我们可以说: " (Q $Z "对于自身的视角是恒等态射")
              ". 而对于" $X_1 ", 我们有:"
              (MB (&= (yo@ $Z $X_1) (appl $CCCC $X_1 $Z)
                      (setE $f_1 (&compose $f_2 $g_1) (&compose $f_3 $g_2 $g_1))))
              "这稍微有趣一些: 我们会说, "
              (Q $X_1 "对于" $Z "有" $3 "个视角: (1) 经由态射" $f_1 "; (2) 沿着"
                 (&compose $f_2 $g_1) "; (3) 沿着" (&compose $f_3 $g_2 $g_1)) ".")
          (Li "现在让我们看在态射上的作用. 它们将对应于" (Q "视角的变换")
              ". 让我们检视" (Yo $Z) "在态射" $f_1 "上的作用:"
              (MB (Tab "right center left"
                       (list (yo@ $Z (func $f_1 $X_1 $Z)) $: (&-> (yo@ $Z $Z) (yo@ $Z $X_1)))
                       (list $ $= (&= (&\|-> (Id $Z) (&compose (Id $Z) $f_1)) $f_1))))
              (TNote "原文在第一行中写作" (&-> (Yo $Z) (Yo $X_1)) ", 在第二行中将" (Id $Z)
                     "写作" (Id $z) ", 应为笔误.")
              "人们可以将其理解为: " (Q "要从" $X_1 "对于" $Z "的视角移动到" $Z "对于" $Z
                                 "的视角, 就沿着态射" $f_1 "走")
              ". 多少更有趣的是, 我们还可以通过与态射" $g_1 "进行前复合 (precompose), 在"
              $X_1 "和" $X_2 "之间变换视角:"
              (MB (Tab "right center left"
                       (list (yo@ $Z (func $g_1 $X_1 $X_2)) $:
                             (&-> (yo@ $Z $X_2) (yo@ $Z $X_1)))
                       (list $ $=
                             (: $lc (Tab "left"
                                         (list (&\|-> $f_2 (&compose $f_2 $g_1)))
                                         (list (&\|-> (&compose $f_3 $g_2)
                                                      (&compose $f_3 $g_2 $g_1)))))))))))
   (H4. #:id "sec-8.1.1" "整除性范畴中的可表对象")
   (P "让我们考虑在一个熟悉的范畴中可表对象是什么样子, 以便更好地体会它们的性质. "
      "考虑自然数的以下子集, 按整除性排序:"
      (CD 400 215
          `((n12 . ,(N 260 20 $12 #:w 20)) (n6 . ,(N 180 75 $6 #:w 16)) (n2 . ,(N 100 132 $2 #:w 16))
            (n3 . ,(N 260 132 $3 #:w 16)) (n5 . ,(N 345 132 $5 #:w 16)) (n1 . ,(N 260 195 $1 #:w 16)))
          (E 'n6 'n12 $f) (E 'n2 'n6 $d) (E 'n3 'n6 $e) (E 'n1 'n2 $c) (E 'n1 'n3 $b)
          (E 'n1 'n5 $a)))
   (P "让我们考虑这个范畴中每个元素的可表对象. 首先让我们检视" (Yo $12)
      ". 我们可以计算它在对象上的作用:"
      (MB (Tab #:attr* '((columnspacing "0.4em 0.4em 2em 0.4em 0.4em 2em 0.4em 0.4em"))
               "right center left right center left right center left"
               (list (yo@ $12 $12) $= (setE (Id $12))
                     (yo@ $12 $6) $= (setE $f)
                     (yo@ $12 $3) $= (setE (&compose $f $e)))
               (list (yo@ $12 $2) $= (setE (&compose $f $d))
                     (yo@ $12 $1) $= (setE (&compose $f $d $c))
                     (yo@ $12 $5) $= (: $lc0 $rc0)))))
   (P "注意, 在这个范畴中任意" $2 "个对象之间至多有" $1 "个态射 (即, 我们有态射"
      (&= (&compose $f $d $c) (&compose $f $e $b)) ", 所以我们只将其中的" $1 "个纳入"
      (yo@ $12 $1) "). 所以, 每个集合" (yo@ $12 $X) "要么是单元素集 (意味着"
      (&pre $X $12) "), 要么是空集 (意味着" (&npre $X $12) "). "
      (TNote "原文此处写作" (Q "每个可表对象" (Yo $X)) ", 应为笔误.")
      (Yo $12)
      "在态射上的作用并不复杂; 让我们通过展开定义来看看它是什么:"
      (MB (Tab "right center left"
               (list (yo@ $12 $c) $: (&-> (yo@ $12 $2) (yo@ $12 $1)))
               (list $ $= (&\|-> (@compose $f $d) (&compose (@compose $f $d) $c))))))
   (P "在这种情况下我们看到, 要将视角从" $1 "变换到" $2 ", 我们应该与态射" $c
      "进行前复合. 由此, 我们可以观察到, 存在单独一个态射" (&-> (Yo $Y) (Yo $X))
      "当且仅当" $CCCC "中存在一个态射" (&-> $Y $X) ". "
      (TNote "原文此处写作" (&-> $X $Y) ", 应为笔误."))
   (P "现在, 让我们仔细检视可表对象" (Yo $12)
      "的结构, 并试着对它所包含的数据获得一个更全局的图景. 我们可以用以下的气球图来总结"
      (Yo $12) ", 其中我们将每个对象替换为它的气球:"
      (let (($s (setE $star)))
        (CD 400 215
            `((n12 . ,(N 260 20 $s #:w 26)) (n6 . ,(N 180 75 $s #:w 26))
              (n2 . ,(N 100 132 $s #:w 26)) (n3 . ,(N 260 132 $s #:w 26))
              (n5 . ,(N 345 132 (: $lc0 $rc0) #:w 20)) (n1 . ,(N 260 195 $s #:w 26)))
            (E 'n12 'n6) (E 'n6 'n2) (E 'n6 'n3) (E 'n2 'n1) (E 'n3 'n1) (E 'n5 'n1))))
   (P "我们看到, 其中有一个" $star "的对象的集合恰是那些在序中位于" $12
      "处或" $12 "以下的对象. 这个对象的集合在序理论中有一个名字: 它称为" $12 "的"
      (B "主理想") ". 正式地说:")
   ((Def "22" "主理想")
    "令" (tu0 $X $<=:id) "是一个预序. 那么, 一个元素" (∈ $a $X) "的" (B "主理想")
    ", 记作" (down $a) ", 是" $X "中所有小于等于" $a "的元素的最小集合, 即"
    (&= (down $a) (setI (∈ $x $X) (&<= $x $a))) ".")
   (P "所以, 我们可以总结: 可表对象" (Yo $12) "就是主理想" (down $12)
      ", 即它所包含的信息恰好与" $12 "的主理想所包含的信息一样多. "
      "一般来说, 对于任意由预序形成的范畴, 一个元素的可表对象都是该预序中的一个主理想. "
      "这个序理论的观点为以下直觉提供了一些启发, 即一个元素的可表对象是"
      (Q "在这个范畴中观察该元素的所有方式") ". 人们可以想象从所有其他对象" (Q "向上凝望")
      "元素" $X ": 那么, " (Yo $X) "就是" $X "下方能够看见它的所有观察点.")
   (H3. #:id "sec-8.2" "STLC中的可表对象")
   (P "到目前为止, 我们一直在研究瘦范畴中的可表对象, 在那里, "
      "以主理想来理解它们的含义是一种非常令人愉快的序理论理解. "
      "让我们看一个对象之间有多于" $1 "个态射的范畴中的可表对象的例子. 回忆一下" $stlc "的语法:"
      (MBL (@ $stlc)
           (Gram (list (&cm $A $B) $::= (Alt $Unit (&c* $A $B) (&-> $A $B)))
                 (list (&cm $M $N) $::=
                       (Alt $unit (Cons $M $N) (Fst $M) (Snd $M) (Lam $x $M) (App $M $N) $x)))))
   (P "回忆一下以等式取商的简单类型lambda演算项的范畴:")
   ((Def "23" "范畴STLC")
    "简单类型lambda演算项的范畴 (" $stlc ") 是这样的范畴, 其中:"
    (Ul (Li "对象是类型" $A ";")
        (Li "态射" (&-> $A $B) "是项的等价类" (Class $x $A $e $B)
            ", 其中相等由" $beta "和" $eta "定律的等式理论给出;")
        (Li "复合由替换给出:"
            (MB (&= (&compose (Class $b $B $N $C) (Class $a $A $M $B))
                    (Class $a $A (Subst $N $M $b) $C))))
        (Li "恒等态射是项的类" (Class $a $A $a $A) ".")))
   (P "让我们看看这个范畴中的可表对象. 例如, 可表对象" (Yo (@ UxU))
      "是什么样子? 考虑一个具体的例子:"
      (MB (Tab "right center left"
               (list (app (Yo (@ UxU)) $Unit) $=
                     (cur0 (Txt "从类型为&nbsp;" $Unit "&nbsp;的项观察类型为&nbsp;" UxU "&nbsp;的项的方式")))
               (list $ $= (setI (Class $a $Unit $M UxU) (Txt $M "是一个stlc项")))
               (list $ $= (setE (Class $a $Unit (Cons $a $a) UxU)))))
      (TNote "原文在最后一行中漏掉了集合的花括号."))
   (P "在以上的情形中, 集合" (app (Yo (@ UxU)) $Unit) "只有" $1
      "个元素: 这是我们对于类型的选择所带来的一个巧合. 直觉上, 对于两个类型" $A "和" $B
      ", 可表对象" (yo@ $B $A) "是所有类型为" (&-> $A $B) "的项" $M
      "的等价类的集合. 那么, 自然地, 在态射上的作用"
      (&: (yo@ $X (func $f $A $B)) (&-> (yo@ $X $B) (yo@ $X $A)))
      "应该是将观察点从" $A "变换到" $B "的方式, "
      (TNote "原文此处写作" (&: (yo@ $X (func $f $A $B)) (&-> (Yo $B) (Yo $A))) ", 应为笔误.")
      "即:"
      (MB (Tab "right center left"
               (list (yo@ $X (Class $a $A $M $B)) $: (&-> (yo@ $X $B) (yo@ $X $A)))
               (list $ $= (&\|-> (Class $b $B $N $X)
                                 (&compose (Class $b $B $N $X) (Class $a $A $M $B))))
               (list $ $= (&\|-> (Class $b $B $N $X) (Class $a $A (Subst $N $M $b) $X)))))
      (TNote "原文在后两行中将" $M "写作" $O ", 应为笔误."))
   (P "请仔细检查以上等式中的所有类型.")
   (H3. #:id "sec-8.3" "可表性")
   (P "一个范畴可以有许多" $CCCC "-索引集合, 但可表对象由于它们与索引范畴的关系而非常特殊. "
      "正如范畴论中惯常的那样, 我们关心的不是特定的对象, "
      "而是在同构的意义下的对象的等价类, 我们在此将这个概念正式化:")
   ((Def "24" (list $CCCC "-索引集合的同构"))
    "两个" $CCCC "-索引集合" (&cm $P $Q) "是" (Em "同构的") ", 如果存在" $CCCC "-索引函数"
    (&: $alpha (&=> $P $Q)) "和" (&: $beta (&=> $Q $P)) ", 使得"
    (&= (&compose $alpha $beta) (Id $Q)) "且" (&= (&compose $beta $alpha) (Id $P)) ".")
   (P "有了这个定义, 我们就可以精确地刻画与索引范畴紧密相连的" $CCCC "-索引集合的集合:")
   ((Def "25" "可表性")
    "一个" $CCCC "-索引集合" $P "是" (Em "可表的") ", 如果对于" $CCCC "的某个对象" $X
    ", 存在一个同构" (: $alpha $: $P $~= (Yo $X) $: $beta) ".")
   ((Env "命题" "8.3.1")
    $FinSet "-索引集合" (&c* (Yo $X) (Yo $Y)) "是可表的.")
   (Proof
    "对于任意的有限集合" $A ", 存在一个集合的同构"
    (MB (&: (alpha_ $A)
            (&cong (appl $FinSet $A (&c* $X $Y))
                   (&c* (appl $FinSet $A $X) (appl $FinSet $A $Y)))) ".")
    "具体来说, " (alpha_ $A) "是将一个" (∈ $f (appl $FinSet $A (&c* $X $Y))) "送至"
    (&: (tu0 (&compose $pi_1 $f) (&compose $pi_2 $f))
        (&c* (appl $FinSet $A $X) (appl $FinSet $A $Y)))
    "的函数. "
    (TNote "原文此处第二个分量中" $pi_2 "之后多了一个逗号.")
    "其逆由" (&= (appl (beta_ $A) $f $g) (tupa0 $f $g)) "定义. 可以检查" $alpha "和"
    $beta "都满足自然性条件. 因此" (&c* $X $Y) "表示了" (&c* (Yo $X) (Yo $Y)) ".")
   (P "可表性是范畴的内部视角与外部视角之间的桥梁: 它让我们能够将" $CCCC
      "上的预层范畴的性质反射回" $CCCC
      "自身之中. 具体来说, 在下一章中, 我们将使用完整的Yoneda引理来表明:")
   ((Env "定理" "8.3.2")
    "令" (&cm $P $A $B) "是范畴" $CCCC "中的对象. 那么, " $P "是" $A "和" $B
    "的积, 当且仅当它表示了预层范畴中的积" (&c* (Yo $A) (Yo $B)) ".")
   (P "我们不会在此证明这个定理" -- "它是Yoneda引理的一个直接推论, "
      "而我们现在已经准备好欣赏Yoneda引理了" -- "但人们可以将这个定理理解为: 一个对象" $P
      "在内部是" $A "和" $B "的积, 当且仅当它在外部表现得像一个积.")
   (H2. #:id "ch-9" "Yoneda IV: 泛构造, 泛元素与泛性质")
   (P "现在我们已经准备好欣赏Yoneda引理了:")
   ((Env "定理" "9.0.1" "婴儿Yoneda")
    "令" $CCCC "是一个范畴, " $X "是" $CCCC "中的一个对象, " $P "是一个" $CCCC
    "-索引集合. 那么, 存在一个双射对应: "
    (Note "这称为" (Q "婴儿Yoneda引理") ", 因为完整的Yoneda引理进一步规定了这个同构满足"
          "额外的自然性条件. 不过, 婴儿Yoneda引理仍然相当强, 而且证明起来容易得多.")
    (MB (&cong (cur0 (: $C-func "&nbsp;" (&=> (Yo $X) $P))) (app $P $X))))
   (P "乍看之下, 这个定理极其神秘, 因为它规定了两个看起来非常不同的东西之间有非常强的关系. "
      "让我们通过将Yoneda引理实例化到一个特定的范畴和" $CCCC
      "-索引集合, 慢慢地拆解它, 以真正理解发生了什么. 让我们考虑一个有" $3 "个对象的有限范畴:"
      (CDN "9.1"
           (CD 260 50 (grid 90 0 #:x0 40 #:y0 30 #:w 18 `((x ,$X) (y ,$Y) (z ,$Z)))
               (E 'x 'y $f) (E 'y 'z $g))))
   (P "现在, 让我们定义一个简单的" $CCCC "-索引集合" $P ":"
      (MB (split16 (&= (app $P $X) (setE $a $b)) (&= (app $P $Y) (setE $c $d))
                   (&= (app $P $Z) (setE $e $h))))
      (MB (split16 (&= (app $P $f)
                       (: $lc (Tab "left" (list (&\|-> $c $a)) (list (&\|-> $d $b)))))
                   (&= (app $P $g)
                       (: $lc (Tab "left" (list (&\|-> $e $c)) (list (&\|-> $h $c))))))))
   (P "继续拆解数据, 我们可以定义" (Yo $Z) ", 它也是一个" $CCCC "-索引集合:"
      (MB (split16 (&= (yo@ $Z $Z) (setE (Id $Z))) (&= (yo@ $Z $Y) (setE $g))
                   (&= (yo@ $Z $X) (setE (&compose $g $f)))))
      (MB (split16 (&= (yo@ $Z $f) (&\|-> $g (&compose $g $f)))
                   (&= (yo@ $Z $g) (&\|-> (Id $Z) $g)))))
   (P "接下来, 让我们枚举自然变换" (&=> (Yo $Z) $P)
      ". 如果Yoneda引理为真, 那么我们没有太多工作要做: 我们知道应该"
      (Em "只有两个这样的自然变换") ", 因为" (app $P $Z) "中只有两个元素. "
      (TNote "原文此处将" (Yo $Z) "和" (app $P $Z) "分别写作" (Yo $X) "和" (app $P $X)
             ", 应为笔误.")
      "让我们在一个气球图上枚举它们:"
      (CD 520 300
          `((x . ,(N 160 280 $X #:w 18)) (y . ,(N 290 280 $Y #:w 18)) (z . ,(N 420 280 $Z #:w 18)))
          (Draw color-heads
                (:math 45 62 $P) (:math 45 190 (Yo $Z))
                (:ellipse 160 62 30 42) (:ellipse 290 62 30 42) (:ellipse 420 62 30 42)
                (:ellipse 160 190 34 30) (:ellipse 290 190 34 30) (:ellipse 420 190 34 30)
                (:math 160 47 #:w 20 $a) (:math 160 78 #:w 20 $b)
                (:math 290 47 #:w 20 $c) (:math 290 78 #:w 20 $d)
                (:math 420 47 #:w 20 $e) (:math 420 78 #:w 20 $h)
                (:math 160 190 (&compose $g $f)) (:math 290 190 #:w 30 $g)
                (:math 420 190 #:w 40 (Id $Z))
                (:curve "green" "M 279 47 L 172 47") (:curve "green" "M 279 78 L 172 78")
                (:curve "green" "M 409 47 L 303 47") (:curve "green" "M 409 77 L 303 51")
                (:dir 279 190 185 190) (:dir 404 190 301 190)
                (:curve "red" "M 435 182 C 470 160 466 105 432 82")
                (:curve "red" "M 298 180 C 326 150 326 80 301 56")
                (:curve "red" "M 138 182 C 105 150 105 75 148 50")
                (:curve "blue" #:dashed? #t "M 408 180 C 370 150 370 85 408 54")
                (:curve "blue" #:dashed? #t "M 282 180 C 262 150 262 85 281 57")
                (:curve "blue" #:dashed? #t "M 166 180 C 184 150 184 85 168 56")
                (:math 480 130 #:w 30 #:color "red" $alpha_1)
                (:math 363 128 #:w 30 #:color "blue" $alpha_2)
                (:dashed-line 20 500 245))
          (E 'x 'y $f) (E 'y 'z $g))
      (TNote "原文的图中将" (&compose $g $f) "写作" (&compose $f $g) ", 应为笔误."))
   (P "这里我们分别以红色实线和蓝色虚线画出了两个可能的自然变换" $alpha_1 "和" $alpha_2
      ". 现在, 让我们用手指追踪这个气球图中可能的路径, 以此来理解为什么Yoneda引理成立. "
      "回忆一下双指规则: 一个" $CCCC "-索引函数" (&=> (Yo $Z) $P)
      "满足自然性条件, 如果从" (Yo $Z)
      "的任意气球中的任意元素开始, 你的两根手指沿着所有可能的路径同步移动. "
      "所以, 让我们从" (&= (yo@ $Z $Z) (setE (Id $Z))) "开始. "
      (TNote "原文此处将气球写作" (Yo $X) ", 并写作" (&= (Yo $Z) (setE (Id $Z))) ", 应为笔误.")
      "让我们一起玩双指游戏来设计两个可能的自然变换:"
      (Ul (Li "你的左手手指移动到" $g ". 你的右手手指可以去哪里? 它可以去" $e "或者" $h
              ". 所以, 选择" $h ", 于是我们在设计" $alpha_1 ". " (Em "其余的移动都是被迫的")
              ": 你的右手手指现在必须移动到" $c ", 然后移动到" $a
              ". 你的左手手指也是被迫的: 它必须移动到" $g ", 然后移动到" (&compose $g $f) ". "
              (TNote "原文此处写作" (&compose $f $g) ", 应为笔误.")
              "现在, 所有其他的决定都是被迫的, 我们可以填好" $alpha_1
              ", 使得所有的移动都和谐一致.")
          (Li "接下来, 我们可以选择将右手手指移动到" $e ", 于是我们在设计" $alpha_2 ". "
              (Em "同样, 所有的移动都是被迫的") ": 右手手指跟随" $P "中的函数, 而左手手指跟随"
              (Yo $Z) "中的函数. 然后, 我们被迫选择每个" $alpha
              ", 使其恰好与这些手指的移动对齐: 在每一步, " $alpha "都只有一种选择.")))
   (P "注意发生了什么: 因为在这个例子中, " (yo@ $Z $Z) "中只有单独一个元素, 所以对于"
      (app $P $Z) "中每个可能的元素, 必定" (Em "恰有" $1 "个") "自然变换. 自然性是施加于"
      $alpha "的一个非常强的约束!")
   (P "所以, 现在但愿已经相当清楚了, 如果" (Id $Z) "是" (yo@ $Z $Z)
      "的唯一元素, 那么婴儿Yoneda引理为真, 因为一个自然变换的整个作用由它在" $Z
      "的恒等态射上的作用决定. "
      (TNote "原文此处将" (yo@ $Z $Z) "写作" (Yo $Z) ".")
      "但是, 如果" (yo@ $Z $Z) "中有多于一个态射呢?")
   (P "关键在于, " (app (alpha_ $Z) (Id $Z)) "的选择完全决定了" $alpha "在所有其他态射"
      (&-> $Z $Z) "上的作用. "
      (TNote "原文此处将" (app (alpha_ $Z) (Id $Z)) "和" $alpha "分别写作" (yo@ $Z (Id $Z))
             "和" (Yo $Z) ", 应为笔误.")
      "让我们直观地看看这一点. 假设我们的索引范畴是与模" $3
      "加法下的自然数相对应的幺半群, 即范畴" $ZZ_3 ". 这个范畴有单独一个对象" $star "和" $3
      "个态射: 恒等态射" $0 ", 以及态射" $1 "和" $2 ", 连同规定了"
      (&cm (&= (&compose $1 $1) $2) (&= (&compose $1 $2) $id)
           (&= (&compose $2 $2) $1) (&= (&compose $2 $1) $id))
      "的等式. 让我们将其中一些数据可视化:"
      (CD 570 420
          `((s . ,(N 285 305 $star #:w 14 #:h 14)))
          (Draw color-heads
                (:math 285 18 (app $P $1)) (:math 285 163 #:w 80 (yo@ $star $1))
                (:math 95 82 (app $P $star)) (:math 460 82 (app $P $star))
                (:math 85 210 #:w 80 (yo@ $star $star)) (:math 475 210 #:w 80 (yo@ $star $star))
                (:ellipse 170 82 26 58) (:ellipse 400 82 26 58)
                (:ellipse 170 210 26 44) (:ellipse 400 210 26 44)
                (:math 170 44 #:w 20 $a) (:math 170 69 #:w 20 $b)
                (:math 170 94 #:w 20 $c) (:math 170 119 #:w 20 $d)
                (:math 400 44 #:w 20 $a) (:math 400 69 #:w 20 $b)
                (:math 400 94 #:w 20 $c) (:math 400 119 #:w 20 $d)
                (:dir 181 44 388 68) (:dir 181 69 388 93) (:dir 181 94 388 46)
                (:dir 181 119 388 119)
                (:math 170 184 #:w 20 $0) (:math 170 210 #:w 20 $1) (:math 170 236 #:w 20 $2)
                (:math 400 184 #:w 20 $0) (:math 400 210 #:w 20 $1) (:math 400 236 #:w 20 $2)
                (:dir 181 184 388 209) (:dir 181 210 388 235) (:dir 181 236 388 186)
                (:curve "red" "M 159 184 C 125 155 125 75 157 47")
                (:dashed-line 30 540 280))
          (Loop 's $0 #:dir 'down #:size 30) (Loop 's $1 #:dir 'down #:size 64)
          (Loop 's $2 #:dir 'down #:size 98)))
   (P "这里我们画出了一个任意的" $CCCC "-索引集合" $P "以及它在态射" $1
      "上的作用, 并且任意地选定了" $CCCC "-索引函数" $alpha_1 "将" $0 "映射到" $a
      ". 注意, 我们为同一个对象画了两次气球; 这只是为了可视化的目的.")
   (P "现在, 关键在于: " (Em $alpha "的这个选择是否完全决定了" $alpha "在"
                         (yo@ $star $star) "的所有其他元素上的行为?")
      " 确实如此! 观察: 由自然性, 我们有"
      (&= (&compose (app $P $1) $alpha) (&compose $alpha (yo@ $star $1)))
      ". 这给了我们一个唯一地定义了" $alpha "的约束系统. 观察:"
      (MB (Tab "right left"
               (list $ (&= (app (@compose (app $P $1) $alpha) $0) $b
                           (app (@compose $alpha (yo@ $star $1)) $0)))
               (list $=> (&= $b (app $alpha (app (@ (yo@ $star $1)) $0))))
               (list $=> (&= $b (app $alpha $1)))))
      "类似的一串逻辑让我们可以推导出" (&= (app $alpha $2) $c) ". 注意这里发生了什么: "
      $P "是一个函子, 所以它必须" (Q "表现得像这个幺半群")
      ": 即, 它有相同的等式和态射复合. 在这里, 对" (app $alpha $0) "的选择就是"
      (Em "从" $P "中挑出一个表现得像恒等的元素") ".")
   (P "现在, 我们如何看出恰有" $4 "个自然变换" (&: $alpha (&=> (Yo $star) $P))
      "呢? 让我们看看" $P ". 既然" $P "是一个函子, 它在其陪域中就有" $ZZ_3
      "的拷贝. 我们可以看到两份拷贝: 子集" (setE $a $b $c) "是一份精确的拷贝" -- "元素"
      (&cm $a $b $c) "对应于不同的数, 而" $alpha "将挑选一个任意的" $0 "点" -- "而子集"
      (setE $d) "是一份退化的拷贝, 只有单独一个数" $0 ". 所以, 有" $3 "个自然变换将" $0
      "送至" (setE $a $b $c) ", 每个都挑选了不同的" $0 "点, 并且有" $1 "个到" (setE $d)
      "的自然变换, 它将" (yo@ $star $star) "的所有元素都送至" $d ".")
   (H3. #:id "sec-9.1" "证明婴儿Yoneda引理")
   (P (Note "感谢Bex Golovanov为接下来两个小节所做的课堂笔录.")
      "现在我们已经准备好证明" (ERef "定理" "9.0.1") "了. 令" $CCCC "是一个范畴, " $P "是一个"
      $CCCC "-索引集合, " $X "是" $CCCC "中的一个对象. 那么, 我们需要构造一个双射:"
      (CD 440 125
          `((l . ,(N 150 62 (cur0 (: $C-func "&nbsp;" (&=> (Yo $X) $P))) #:w 200))
            (r . ,(N 370 62 (app $P $X))))
          (Draw (:path "M 200 46 Q 285 6 352 44" #:arrow? #t)
                (:path "M 352 80 Q 285 118 200 78" #:arrow? #t)
                (:math 280 13 $g) (:math 280 111 $func))))
   (P "这个双射对应的陈述实际上是什么意思? 我们有某个" $func ", 给定一个" (∈ $p (P: $X))
      ", 它可以构造出一个自然变换" (&: $alpha (&=> (Yo $X) $P)) "; 还有某个" $g
      ", 它可以从给定的自然变换中提取出" $p "."
      (Ol (Li "从" (∈ $p (P: $X)) "构造自然变换"
              (Ul (Li "给定一个" (∈ $p (P: $X)) ", 我们通过一族函数" (func_ $A) "定义了"
                      (app $func $p) ", 其中" (app $func $p) "是一个自然变换. 我们可以将"
                      (func_ $A) "想成是" (app $func $p) "的分量, 其中对于" $CCCC
                      "中的每个对象" $A ", 分量" (func_ $A) "从" (yo@ $X $A) "映射到"
                      (app $P $A) "."
                      (MB (Tab "right center left"
                               (list (func_ $A) $: (&-> (yo@ $X $A) (P: $A)))
                               (list $ $ (&\|-> $f (app (@P: $f) $p)))))
                      "其中" (func $f $A $X) ". "
                      (TNote "原文此处写作" (func $f $A (Yo $X)) ", 应为笔误.")
                      "根据定义, 元素" $p "具有类型" (P: $X) ", 并且" $P "是反变的, 所以"
                      (P: $f) "将" (P: $X) "映射到" (P: $A) ", 从而给出我们想要的陪域.")
                  (Li (app $func $p) "的自然性. 令" (func $g $B $A)
                      ". 我不是很想论证这一点, 但以下就是那个方块:"
                      (square (yo@ $X $A) (app $P $A) (yo@ $X $B) (app $P $B)
                              (func_ $A) (yo@ $X $g) (app $P $g) (func_ $B)
                              #:w 74 #:dx 180 #:left-side 1 #:ld 38))))
          (Li "从自然变换得到" $p
              (Ul (Li "我们是如何从某个给定的自然变换" $alpha "中提取出" (∈ $p (P: $X))
                      "的? 我们知道" (alpha_ $X) "映射" (&-> (yo@ $X $X) (P: $X))
                      ", 所以将" (alpha_ $X) "应用于" (Id $X) "会给我们" (P: $X)
                      "的一个元素, 我们可以设" (&:= $p (app (alpha_ $X) (Id $X))) ".")
                  (Li "现在我们需要表明" (&= (alpha_ $A) (func_ $A)) ". 既然" (alpha_ $A)
                      "作用于" (yo@ $X $A) "的元素, 只需表明对于每个"
                      (∈ $f (appl $CCCC $A $X)) "都有"
                      (&= (app (alpha_ $A) $f) (app (func_ $A) $f) (app (@P: $f) $p)) ". "
                      (TNote "原文此处中间一项写作" (func_ $A) ", 漏掉了参数" $f "."))
                  (Li "我们有" (&= (app (@P: $f) $p) (app (@P: $f) (app (alpha_ $X) (Id $X))))
                      ". 我们将使用" $alpha "的自然性. 具体来说, "
                      (&= (&compose (P: $f) (alpha_ $X)) (&compose (alpha_ $A) (yo@ $X $f))) "."
                      (square (yo@ $X $X) (app $P $X) (yo@ $X $A) (app $P $A)
                              (alpha_ $X) (yo@ $X $f) (app $P $f) (alpha_ $A)
                              #:w 74 #:dx 180 #:left-side 1 #:ld 38)
                      (TNote "原文的图中将右侧的" (app $P $X) "和" (app $P $A) "分别写作"
                             (app $P $A) "和" (app $P $B) ", 应为笔误.")
                      (MB (deriv (app (@P: $f) (app (alpha_ $X) (Id $X)))
                                 (app (@compose (P: $f) (alpha_ $X)) (Id $X))
                                 (app (@compose (alpha_ $A) (yo@ $X $f)) (Id $X))
                                 (app (alpha_ $A) (app (yo@ $X $f) (Id $X)))
                                 (app (alpha_ $A) (&compose (Id $X) $f))
                                 (app (alpha_ $A) $f)))
                      (TNote "原文在这里将" (&compose (P: $f) (alpha_ $X)) "写作"
                             (&compose (P: $f) (alpha_ $A)) ", 将" (&compose (Id $X) $f) "写作"
                             (&compose (Id $x) $f) ", 应为笔误.")
                      "所以" (&= (app (@P: $f) $p) (app (alpha_ $A) $f)) ", 我们完成了!")))))
   ((Env "评注" "9.1.1")
    "通过定义" (app $func $p) "如何作用于每个对象" $A "来定义某个自然变换"
    (&:= $alpha (app $func $p)) ", 就像是" $alpha "的一个" (Q "逐点") "的定义. "
    (TNote "原文此处将" (app $func $p) "写作" (app $f $p) ", 应为笔误."))
   (H3. #:id "sec-9.2" "元素范畴")
   ((Def "26" "元素范畴")
    "令" $P "是一个" $CCCC "-索引集合. " $P "的" (Em "元素范畴") ", 记作"
    (: (_ $int $CCCC) $P) ", 是一个范畴, 其中:"
    (Ol (Li "对象: 序对" (tu0 $X (∈ $p (P: $X))) ".")
        (Li "态射: 从" (tu0 $X (∈ $p (P: $X))) "到" (tu0 $Y (∈ $q (P: $Y)))
            "的态射是" $CCCC "中满足" (&= (app (@P: $f) $q) $p) "的态射" (func $f $X $Y)
            ". 或者写成" (&= (dotP $q $f) $p)
            ". 这个元素范畴的一个态射是来自原范畴的一个态射, 并带有保持" (P: $X) "的点的"
            (Em "额外") "结构."))
    "复合与恒等的定义可由" $CCCC "中的定义立即得出, 外加保持点的限制. "
    "要表明所需的范畴性质成立是相对简单的.")
   ((Env "命题" "9.2.1")
    "设" $CCCC "-索引集合" $P "可由" $X "表示. 存在一个称为" (Em $P "-泛元素") "的"
    (∈ $u (P: $X)) ", 它满足以下泛性质: 对于" $CCCC "的任意对象" Γ "和任意的"
    (∈ $g (P: Γ)) ", 存在唯一的" (func $g:hat Γ $X) "使得" (&= $g (dotP $u $g:hat))
    ". 或者写成" (&= $g (app (@P: $g:hat) $u)) ".")
   ((Env "命题" "9.2.2")
    "一个" $CCCC "-索引集合" $P "是可表的, 如果对于" $CCCC "的某个对象" $X "有"
    (&cong $P (Yo $X)) ". 设" $P "是可表的. 那么存在一个" (Em "泛元素") (∈ $u (P: $X))
    ", 并且" $u "是" $P "的" (Em "元素范畴") "中的一个终对象.")
   ((Env "例子" "9.2.3" "终预层的元素范畴")
    "对于任意的范畴" $CCCC ", " $CCCC "上的预层范畴有一个终对象" $One ", 定义为:"
    (MB (Tab "right center left"
             (list (app $One $X) $= (setE $star))
             (list (app $One (Func $X $h $Y)) $= (&\|-> $star $star))))
    "元素范畴" (Elem $One) "的对象是" (tu0 $X $p) ", 其中" (&= $p $star) "而" $X "是" $CCCC
    "的对象; 其态射是" (Func (tu0 $X $p) $h (tu0 $Y $q)) ", 其中"
    (&= (app (app $One $h) $q) $p) "; "
    (TNote "原文此处写作" (&= (app (app $F $h) $p) $q) ", 应为笔误.")
    "这种点的保持显然是平凡地得到满足的, 因为" (&= $p $q $star) ". 所以, 我们可以断定"
    (&= (Elem $One) $CCCC) ", 即" $CCCC "上的预层范畴的终对象的元素范畴就是原来的范畴" $CCCC ". "
    (TNote "原文此处写作" (Q $CCCC "中的终对象") ", 应为笔误."))
   (P "我们从" (ERef "命题" "9.2.1")
      "得到了我们希望这些神秘的泛元素满足的泛性质的定义. 我们可以将这个定义想成是在陈述, "
      "我们可以将任意的" (∈ $g (P: Γ)) " (对于任意的" Γ ") " (Q "分解") "为" $u
      "和唯一的" $g:hat ". "
      (TNote "这里和下一段的" (ERef "命题" "9.2.1") ", 原文都引作9.2.2, 应为笔误."))
   (P (∈ $u (app $P $X)) "是" $P "的元素范畴中的终对象是什么意思? "
      "是说任意的对象都有唯一的态射映射到" (tu0 $X $u) ". 明确地说, 对于任意的"
      (tu0 $A (∈ $p (P: $A))) ", 存在唯一的映射" (func $f $A $X) "使得"
      (&= (app (@P: $f) $u) $p) " (或者" (&= $p (dotP $u $f)) "). 这看起来与"
      (ERef "命题" "9.2.1") "中给出的泛性质非常相似" -- "我们可以将任意的"
      (∈ $p (P: $A)) (Q "分解") "为" $f "和" $u ".")
   (P "我们如何从Yoneda引理得到" (ERef "命题" "9.2.2") "呢? 以下是关键的想法:"
      (Ul (Li $X "表示" $P "意味着我们有" (Yo $X) "和" $P "之间的一个同构. 这个同构是一个"
              $CCCC "-索引函数, 我们已经知道它通常称为自然变换. "
              "所以严格来说, 我们有一个双射的自然变换 (一个自然同构?).")
          (Li "Yoneda引理说, 对于每个自然变换" (&=> (Yo $X) $P) ", 我们都应该有一个相应的"
              (∈ $u (P: $X)) ", 从中我们可以构造出所说的变换. 这意味着" (Yo $X) "和" $P
              "之间的自然同构有一个" (Em "相应的") (∈ $u (P: $X)) " (这个记号带有提示性).")
          (Li "令" $alpha "表示自然同构" (&=> (Yo $X) $P) ". 因为" $alpha "是双射的, 并且"
              $alpha "可以逐分量地定义, 所以对于每个对象" $A ", 每个" (alpha_ $A)
              "也必须是双射的. 于是考虑这个双射" (func (alpha_ $A) (yo@ $X $A) (P: $A)) ". "
              (TNote "原文此处将" $-> "写作" $=> ", 应为笔误.")
              "由满射性, 对于任意的" (∈ $p (P: $A)) ", 存在" (yo@ $X $A) "中的某个" $p:hat
              "使得" (&= (app (alpha_ $A) $p:hat) $p) ". 由单射性, 这个" $p:hat "是唯一的.")
          (Li "我们如何将这个" $p:hat "与我们所确定的相应的" (∈ $u (P: $X))
              "联系起来? (看看我们在婴儿Yoneda的证明中是如何构造自然变换" (alpha_ $A) "的.)")
          (Li "从Yoneda引理我们知道, 我们有一个定义为一族函数" (func_ $A) "的函数"
              (app $func $p) ", 其中" (func_ $A) "将" $p "映射到分量" (alpha_ $A)
              ". 具体来说, " (alpha_ $A) "被定义为取" (yo@ $X $A) "的元素, 例如某个"
              (func $f $A $X) ", 并将它们映射到" (&= (app (@P: $f) $p) (dotP $p $f)) ", 即"
              (P: $A) "的元素. 那么我们知道" (&= (app (alpha_ $A) $p:hat) (dotP $u $p:hat))
              "且" (&= (app (alpha_ $A) $p:hat) $p) ", 这意味着" (&= $p (dotP $u $p:hat)) "!")))
   (H3. #:id "sec-9.3" "计算一个泛性质")
   (P "让我们将所有这些想法汇集起来, 以找出范畴中的一个对象, 它将一个" $CCCC "-索引集合"
      (Em "内部化") ". 这是Yoneda引理的一个本质性的应用: 有时候, "
      "通过对象在外部的行为来描述它们要更容易, "
      "而Yoneda引理让我们能够将那些外部描述带回到范畴的对象. 让我们用这个想法来计算"
      (Em "等化子") "的泛性质.")
   ((Def "27" "等化子")
    (Parallel $A $f $g $B) "的一个等化子是以下" $CCCC
    "-索引集合的一个表示, 它在对象上的作用为:"
    (MB (&= (app Eqfg $X)
            (setI (Func $X $p $A) (&= (&compose $f $p) (&compose $g $p)))))
    "而在态射上的作用通过前复合进行:"
    (MB (Tab "right center left"
             (list (app Eqfg (Func $X $h $Y)) $: (&-> (app Eqfg $Y) (app Eqfg $X)))
             (list $ $= (: (par0 (: (Func $Y $p $A) $\| (&= (&compose $f $p) (&compose $g $p))))
                           $\|->))
             (list $ $ (Ind 1 (par0 (: (Func $X $h $Y $p $A) $\|
                                       (&= (&compose $f $p $h) (&compose $g $p $h))))))))
    (TNote "原文此处将" (app Eqfg (Func $X $h $Y)) "写作" (app $Eq (Func $X $h $Y))
           ", 漏掉了" (tu0 $f $g) "."))
   (P "从这个外部定义出发, 我们可以通过计算元素范畴" (Elem Eqfg)
      "中的一个终对象, 来计算等化子的内部定义的泛性质. 让我们计算一下它是什么. 对象是序对"
      (tu0 $X $p) ", 其中" (Func $X $p $A) "且" (&= (&compose $f $p) (&compose $g $p))
      " (即" (∈ $p (app Eqfg $X)) "). 从" (tu0 $X $p) "到" (tu0 $Y $q) "的态射是一个" $CCCC
      "-态射" (Func $X $h $Y) ", 满足" (&= (app (app Eqfg $h) $q) $p) ". 展开"
      (&= (app (app Eqfg $h) $q) (&compose $q $h)) ", "
      (TNote "原文此处等式的左边写作" (app Eqfg $h) ", 漏掉了参数" $q ".")
      "我们有" (&= (&compose $q $h) $p) ".")
   (P "现在, 对于这个元素范畴中的对象是什么样子, 我们有了一个更清晰的图景. "
      "它们恰是对象的这种配置:"
      (equalizer-diagram $E))
   (P "假设我们在这个元素范畴中有另一个对象:"
      (equalizer-diagram $Q))
   (P "那么, 元素范畴中的态射是态射" (Func $Q $f $E) ":"
      (CD 310 125
          `((e . ,(N 50 34 $E #:w 18)) (a . ,(N 150 34 $A #:w 18)) (b . ,(N 250 34 $B #:w 18))
            (q . ,(N 50 105 $Q #:w 18)))
          (E 'e 'a $h) (E 'a 'b $f #:shift -4) (E 'a 'b $g #:shift 4 #:side 1)
          (E 'q 'e $f) (E 'q 'a))
      (TNote "原文此处将" $E "在正文中写作" $P ", 在图中写作" $R ", 应为笔误.")
      "其中上图是交换的. 我们将元素范畴" (Elem Eqfg) "中的终对象称为等化子. "
      "由此, 我们终于可以计算出等化子的内部定义: 它是这个元素范畴中的终对象.")
   ((Env "命题" "9.3.1")
    "令" (tu0 $E (Func $E $p $A)) "是" (Parallel $A $f $g $B) "的一个等化子. 那么, "
    (&cong (Yo $E) Eqfg) ".")
   ))
