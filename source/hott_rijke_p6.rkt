#lang racket
(provide hott_rijke_p6)
(require SMathML "hott_rijke_defs.rkt")
;local notation
(define-sf*
  ($neg-bool "neg-bool")
  ($neg-neg-bool "neg-neg-bool")
  ($refl-htpy "refl-htpy")
  ($inv-htpy "inv-htpy")
  ($concat-htpy "concat-htpy")
  ($assoc-htpy "assoc-htpy")
  ($assoc:sf "assoc")
  ($left-unit-htpy "left-unit-htpy")
  ($right-unit-htpy "right-unit-htpy")
  ($left-inv-htpy "left-inv-htpy")
  ($right-inv-htpy "right-inv-htpy")
  ($right-unit "right-unit")
  ($sec "sec")
  ($retr "retr")
  ($has-inverse "has-inverse")
  ($pred "pred")
  ($neg:sf "neg")
  ($reflexive-Eq "reflexive-Eq")
  ($pair-eq "pair-eq")
  ($eq-pair "eq-pair")
  ($inv:sf "inv")
  ($concat^ "concat&prime;")
  ($is-finitely-cyclic "is-finitely-cyclic")
  ($ev-pt "ev-pt")
  ($ind-sing "ind-sing")
  ($comp-sing "comp-sing")
  ($Eq-fib "Eq-fib")
  ($is-coh-invertible "is-coh-invertible")
  ($nat-htpy "nat-htpy")
  ($Prop "Prop"))
(define $PiB (Pi (Ty $x $A) (app $B $x)))
(define $SigmaB (Sigma (Ty $x $A) (app $B $x)))
(define $id_A (_ $id $A))
(define $id_B (_ $id $B))
(define $A^^ (&Prime $A))
(define $B^^ (&Prime $B))
(define $S^1:bold (^ $S:bold $1))
(define $Prop_U (_ $Prop $Universe))
(define $nsimeq (Mo "&nsime;"))
(define (Refl x) (_ $refl x))
(define (Ap f p) (app (_ $ap f) p))
(define (TrP . x*) (apply appl (_ $trp $B) x*))
(define (Fib f y) (app (_ $fib f) y))
(define (EqFib f s t) (appl (_ $Eq-fib f) s t))
(define $Eq_S (_ $Eq Σ))
(define (EqS s t) (appl $Eq_S s t))
(define $refl-Eq_S (_ $reflexive-Eq Σ))
(define (NegNeg b) (app $neg-bool (app $neg-bool b)))
(define $negneg (&circ $neg-bool $neg-bool))
;whiskering h · H, distinct from concatenation
(define $wh (Mo "&sdot;"))
(define-infix*
  (&wh $wh))
;juxtaposed composites such as fgf
(define (Fx . f*) (apply : f*))
(define (Eqs #:attr* [attr* '()] . row*)
  (keyword-apply Tab '(#:attr*) (list attr*) "right center left" row*))
;chains of identifications (Chain a p b q c ...): a = b by p, = c by q, ...
(define (Chain a . p+b*)
  (let iter ((p+b* p+b*) (lhs a) (result '()))
    (if (null? p+b*)
        (apply Tab "right center left left" (reverse result))
        (iter (cddr p+b*) (Mrow)
              (cons (list lhs $= (cadr p+b*) (Side "由" (car p+b*))) result)))))
;labelled arrows in a line
(define (->by l) (^^ (Mo "&rarr;" #:attr* '((stretchy "true"))) (sm l)))
;labels placed beside an edge, justified towards it
(define (:lab x y w justify . x*)
  `(foreignObject ((x ,(n2s (- x (/ w 2))))
                   (y ,(n2s (- y 12)))
                   (width ,(n2s w))
                   (height "24"))
                  (div ((style ,(string-append
                                 "display: flex; align-items: center; height: 100%; white-space: nowrap; justify-content: "
                                 justify)))
                       . ,x*)))
;(E= from to label): an identification drawn as a double line
(define ((E= from to label #:side [side -1] #:d [d 11] #:lw [lw 90]) tbl)
  (define a (hash-ref tbl from))
  (define b (hash-ref tbl to))
  (define p (pt (node-x a) (node-y a)))
  (define q (pt (node-x b) (node-y b)))
  (define u (vec-normalize (pt- q p)))
  (define n (vec (- (vec-y u)) (vec-x u)))
  (define start (pt+ p (vec* (box-gap a u) u)))
  (define end (pt+ q (vec* (- (box-gap b u)) u)))
  (define mid (pt-lerp start end 1/2))
  (define vertical? (< (abs (vec-x u)) 1e-9))
  (define lp (pt+ mid (vec* (* side (if vertical? (+ 5 (/ lw 2)) d)) n)))
  (define justify
    (cond ((not vertical?) "center")
          ((< (pt-x lp) (pt-x mid)) "flex-end")
          (else "flex-start")))
  (G (:line (pt+ start (vec* 1.5 n)) (pt+ end (vec* 1.5 n)))
     (:line (pt+ start (vec* -1.5 n)) (pt+ end (vec* -1.5 n)))
     (if label
         (:lab (pt-x lp) (pt-y lp) lw justify label)
         (G))))
;commuting triangle a -ab-> b, a -ac-> c, b -bc-> c
(define (Triangle a b c ab ac bc #:wa [wa 30] #:wb [wb 30] #:dx [dx 60])
  (CD (+ 80 (* 2 dx)) 110
      `((a . ,(N 40 20 a #:w wa))
        (b . ,(N (+ 40 (* 2 dx)) 20 b #:w wb))
        (c . ,(N (+ 40 dx) 90 c #:w 30)))
      (E 'a 'b (sm ab))
      (E 'a 'c (sm ac) #:side 1)
      (E 'b 'c (sm bc))))
;square of identifications: tl = tr on top, tl = bl on the left, tr = br on the right, bl = br at the bottom
(define (IdSquare tl tr bl br top left right bottom
                  #:x0 [x0 110] #:dx [dx 160] #:w [w 70] #:lw [lw 100] #:tw [tw 120])
  (CD (+ x0 dx lw 10) 110
      `((tl . ,(N x0 20 tl #:w w))
        (tr . ,(N (+ x0 dx) 20 tr #:w w))
        (bl . ,(N x0 90 bl #:w w))
        (br . ,(N (+ x0 dx) 90 br #:w w)))
      (E= 'tl 'tr (sm top) #:lw tw)
      (E= 'tl 'bl (sm left) #:side 1 #:lw lw)
      (E= 'tr 'br (sm right) #:lw lw)
      (E= 'bl 'br (sm bottom) #:side 1 #:lw tw)))
;the two whiskering situations
(define whiskering.svg
  (let ()
    (define (:curve x1 x2 bend)
      `(path ((d ,(format "M ~a 40 Q ~a ~a ~a 40" x1 (/ (+ x1 x2) 2) (+ 40 bend) x2))
              (fill "none")
              (stroke-width "1px")
              (marker-end "url(#arrow-head)"))))
    (define (:two-cell x1 x2)
      (G (:curve x1 x2 -30) (:curve x1 x2 30) (:math (/ (+ x1 x2) 2) 40 #:w 20 (sm $dArr))))
    (diagram 540 80
             (:math 20 40 #:w 20 $A) (:two-cell 32 108) (:math 120 40 #:w 20 $B)
             (:arrow (pt 132 40) (pt 208 40)) (:math 220 40 #:w 20 $C)
             (:math 320 40 #:w 20 $A) (:arrow (pt 332 40) (pt 408 40)) (:math 420 40 #:w 20 $B)
             (:two-cell 432 508) (:math 520 40 #:w 20 $C))))
(define hott_rijke_p6
  (list
   (H2 "第II部分 数学的泛等基础" #:attr* '((id "part-2")))
   (P "泛等基础计划是这样一种处理数学的途径: 在依赖类型论中形式化数学, "
      "并使用同伦解释和泛等公理. 类型论的同伦解释完全接纳了这样的想法: "
      "一个类型的任意两个元素之间都有一个identification的" (Em "类型")
      ", 正如一个拓扑空间中任意两点之间都有一个它们之间的路径的" (Em "空间")
      ". 这一想法最早由Awodey和Warren在 [3] 中, 以及Voevodsky独立地在 [25] 中探索. "
      "借助下表概述的类型论的同伦解释, 我们把类型看作空间, "
      "把类型族看作纤维化, 把identification看作路径.")
   (SimpleTable
    ((Em "类型论") (Em "同伦论"))
    ("类型" "空间")
    ("依赖类型" "纤维化")
    ("元素" "点")
    ("依赖对类型" "全空间")
    ("相等类型" "路径纤维化"))
   (P "Voevodsky的泛等公理刻画了类型论中宇宙的相等类型, "
      "它断言对于宇宙" $Universe "中的任意两个类型" $A "和" $B ", 我们有一个等价"
      (MB (&simeq (@ (Eq $Universe $A $B)) (@ (&simeq $A $B))) ".")
      "换言之, 类型的identification等价于类型的等价. 泛等公理的一个推论是, "
      "数学中许多种同构的对象, 例如同构的群或同构的环, 都可以被等同起来.")
   (P "等价的概念以一种适合类型论的同伦解释的方式, 把集合同构的概念推广到了类型论. "
      "等价的类型在一切实际用途上都是相同的, 正如在日常数学中同构的对象实际上是相同的. "
      "根据泛等公理, 同构的对象会被等同起来.")
   (P "然而, 把同构的对象等同起来这一非形式的做法, 在技术上与数学的集合论基础是不一致的. "
      "例如, Zermelo-Fraenkel集合论的外延公理推出存在许多不同的单元素集"
      (cur0 $x) ". 所有这些单元素集都是同构的, 所以泛等公理会把它们等同起来, "
      "而这在Zermelo-Fraenkel集合论中是不一致的. "
      "因此, 假定泛等公理标志着我们与数学的集合论基础的决定性分离.")
   (P "由于泛等公理刻画了宇宙的相等类型, 理解刻画任意给定类型的相等类型这一一般任务就很重要. "
      "我们在" (Ref "sec-5.5") "讨论" $refl "的唯一性时已经作出了一个关键的观察: 对于任意"
      (Ty $a $A) ", 类型"
      (MB (Sigma (Ty $x $A) (&= $a $x)))
      "是可缩的. 可缩类型是同伦意义下的单点类型, 即它们是这样的类型" $A
      ": 它配备了一个点" (Ty $a $A) ", 使得对每个" (Ty $x $A) "都有" (&= $a $x)
      ". 我们在" (Ref "e-5.5.1") "中看到, 所有从" $a
      "出发的路径的全空间就是这样一个类型, 所以它是可缩类型的一个例子. "
      "相等类型的基本定理断言, " $A "上带有" (Ty $b (app $B $a))
      "的类型族" $B "具有可缩的全空间"
      (MB $SigmaB)
      "当且仅当对所有" (Ty $x $A) "都有" (&simeq (@ (&= $a $x)) (app $B $x))
      ". 相等类型的基本定理可以用来刻画我们将遇到的几乎任何类型的相等类型. "
      "由于只有在我们也清楚地理解了一个类型的相等类型时, 才算完全理解了这个类型, "
      "所以刻画相等类型是同伦类型论学者的核心任务之一, 而基本定理 ("
      (Ref "e-11.2.2") ") 是主要的工具.")
   (P "并非所有类型都有非常复杂的相等类型. 例如, 有些类型具有其所有相等类型都可缩的性质. "
      "例如, 类型" $emptyT "和" $unit "满足这个条件. "
      "因此这种类型的任意两个项都可以被等同起来, 所以在这个意义上它们是证明无关的. "
      "对于这种类型, 唯一要紧的是它是否有一个项作为居留元. "
      "类似地, 命题演算或一阶逻辑中的命题也是如此. 因此我们把这种类型称为命题, "
      "并且我们看到, 命题作为某些类型出现在类型论中.")
   (P "其次, 有一些类型, 其相等类型是命题. 换言之, 这种类型的相等类型具有证明无关的性质. "
      "我们在集合论中就熟悉这种情形, 因为集合论中的相等是一个命题. "
      "因此我们把这种类型称为集合. 类型" $NN ", " $ZZ "和" (_ $Fin $k) "都是集合的例子.")
   (P "现在很清楚, 出现了一个层级: 在层级的底部我们有可缩类型; "
      "然后是命题, 其相等类型是可缩的; 在命题之后是集合, 其相等类型是命题. "
      "把集合定义为截断层级" $0 "的类型之后, 我们定义: 如果一个类型的相等类型是截断层级" $k
      "的, 那么它是截断层级" (&+ $k $1) "的. 对于" (&>= $k $1) ", 截断层级" $k
      "的类型也被称为" $k "-类型或" $k "-群胚.")
   (P "截断层级的这个谱系归功于Voevodsky, 他认识到, 在类型论中形式化数学时, "
      "指明自己工作所在的截断层级是很重要的. 例如, 大多数数学发生在截断层级" $0
      ", 即集合的层级. 群, 环, 偏序集等等都是集合层级的对象. 另一方面, 范畴是截断层级"
      $1 ", 即" $1 "-群胚层级的对象. 这是因为范畴中的两个对象如果同构就被认为是相等的, "
      "而范畴中任意两个对象之间有一个同构的集合.")
   (P "相等类型的基本定理和关于截断层级的基本事实, 都是在不假定任何公理的情况下证明的. "
      "换言之, 它们是第I部分中介绍的Martin-Löf依赖类型论的定理. 特别地, "
      "依赖类型论的规则足以刻画" Σ "-类型和自然数类型的相等类型, 也足以证明余积的不交性. "
      "然而, 仍然缺少两个重要的相等类型的刻画: " Π "-类型的和宇宙的. "
      "对于这两种情形, 我们需要公理:"
      (Enum "i"
            (Li "对于任意两个依赖函数" (Ty (&cm $f $g) $PiB) ", 把" (Refl $f)
                "映到常值同伦的典范映射"
                (MB (&-> (@ (&= $f $g)) (@ (&htpy $f $g))))
                "是一个等价.")
            (Li "对于宇宙" $Universe "中的任意两个类型" $A "和" $B ", 把" (Refl $A)
                "映到恒等等价的典范映射"
                (MB (&-> (@ (&= $A $B)) (@ (&simeq $A $B))))
                "是一个等价."))
      "函数外延性公理 (i) 刻画了" Π "-类型的相等类型, 而泛等公理 (ii) 刻画了宇宙的相等类型.")
   (P "加上函数外延性公理和泛等公理, 我们几乎就完整地规定了数学的泛等基础. "
      "唯一缺少的成分是商. 为了得到商, 我们将再公设两条公理:"
      (Ul #:attr* '((style "list-style: none"))
          (Li "(iii) 我们将假定每个类型" $A "都有一个命题截断.")
          (Li "(iv) 我们将假定类型论的替换公理."))
      "命题截断是最简单的一种商, 它把类型" $A "中的所有元素等同起来. 换言之, 类型" $A
      "的命题截断是一个命题" (&norm $A) ", 它为真当且仅当" $A
      "有居留元. 利用命题截断, 我们可以构造一个映射的同伦像. 于是, 类型" $A
      "关于等价关系" $R "的商可以构造为" $R "的所有等价类的类型, 即构造为映射"
      (Ty $R (&-> $A (@ (&-> $A $Prop_U)))) "的像. 有了商的这个构造, 我们立即得到一个满射"
      (Ty $q (&-> $A (&/ $A $R))) ", 并且由泛等公理可以推出这个商是有效的, 即对于任意"
      (Ty (&cm $x $y) $A) ", 我们有"
      (MB (&simeq (@ (&= (app $q $x) (app $q $y))) (appl $R $x $y)) "."))
   (P "然而, 这个构造并不保证商" (&/ $A $R) "相对于宇宙" $Universe
      "是小的, 因为它被构造为类型" (&-> $A $Prop_U)
      "的一个子类型. 这就是我们假定替换公理的原因, 它将推出商" (&/ $A $R)
      "是本质上小的. 本质上小的类型是等价于某个小类型的类型, 而替换公理断言, 如果"
      (Ty $f (&-> $A $B)) "是从一个本质上小的类型" $A "到一个相等类型都本质上小的类型" $B
      "的映射, 那么" $f "的像也是本质上小的. 替换公理在类型论中的作用, "
      "类似于替换公理在Zermelo-Fraenkel集合论中的作用: 确保商是小的.")
   (P "本部分有两个目标. 第一个目标是完整地描述数学的泛等基础及其最重要的概念. "
      "第二个目标是展示我们如何从泛等的观点出发开始做普通的数学. "
      "因此, 我们展示如何利用函数外延性推导出自然数的强归纳原理; "
      "我们利用我们对命题的定义和命题截断, 在泛等数学中给出逻辑的一种新解释; "
      "我们展示Cantor对角线论证在泛等数学中如何运作; "
      "我们还引入有限类型, 二项类型, 集合商, 以及所有群构成的泛等类型. "
      "在本部分的最后, 我们给出Russell悖论的一个变体, 它表明对于任意泛等宇宙"
      $Universe ", 不可能有等价于" $Universe "的类型" (Ty $U $Universe)
      ". 我们希望, 在看过这些熟悉的例子之后, 你将能够从泛等的观点出发做你自己的数学.")
   ;chapter 9
   (H2. "等价" #:id "ch-9")
   (P "在本章中我们将定义类型的等价. 然而, 对于如何定义一个映射是等价这一条件, "
      "我们必须稍加小心. 事实证明, 成为等价是映射的一个" (Em "性质")
      ", 而不是映射上的一个" (Em "结构") ", 这一点很重要. 换言之, 我们希望这样来定义类型"
      (MB (app $is-equiv $f))
      "使得我们能够证明类型" (app $is-equiv $f) "是一个" (Em "命题")
      ". 命题将在" (Ref "ch-12") "中定义, 而在" (Ref "ch-13") "中我们将能够证明"
      (app $is-equiv $f) "确实是一个命题.")
   (P "事实证明, 如果我们天真地在函数" $f "有一个逆时把它定义为等价, 那么我们将无法证明"
      (app $is-equiv $f) "是一个性质. 因此我们将说, " $f
      "是一个等价, 如果它有分开的左逆和右逆. 这看起来也许有些奇怪, "
      "但当我们以这种方式定义等价时, 我们将能够证明" (app $is-equiv $f) "是一个性质.")
   (H3. "同伦" #:id "sec-9.1")
   (P "在类型论中, 我们构造函数之间的identification的能力非常有限. "
      "下面的例子说明了这样一种情形: 尽管两个映射逐点相等, "
      "类型论却没有提供任何规则来构造它们之间的identification.")
   ((Remark #:id "e-9.1.1")
    "考虑布尔类型上的否定函数" (Ty $neg-bool (&-> $bool $bool)) ", 它是在"
    (ExRef "4.2") "中定义的. 类型论没有提供任何手段来证明"
    (MB (&= $negneg $id) ".")
    "我们所能做的最好的事情是, 对于任意" (Ty $b $bool) ", 构造一个identification"
    (MB (Ty (app $neg-neg-bool $b) (&= (NegNeg $b) $b)) ".")
    "事实上, " $neg-neg-bool "是用" $bool "的归纳原理定义的:"
    (MB (Eqs (list (app $neg-neg-bool $btrue) $:= (Refl $btrue))
             (list (app $neg-neg-bool $bfalse) $:= (Refl $bfalse))))
    "因此我们看到, 虽然我们不能把" $negneg "与" $id "等同起来, 但我们可以定义"
    $negneg "和" $id "的值之间的一个" (Em "逐点identification") ".")
   (P (Ref "e-9.1.1") "中的观察是类型论中一个一般现象的实例: 构造两个映射的值之间的"
      (Em "逐点identification") ", 往往比构造这两个映射之间的identification容易得多. "
      "事实上, 映射相同的通行概念就是逐点identification的概念. "
      "由于它们如此重要, 我们将给它们一个名字, 称之为" (Em "同伦") ".")
   ((Definition #:id "e-9.1.2")
    "设" (Ty (&cm $f $g) $PiB) "是两个依赖函数. 从" $f "到" $g "的" (B "同伦")
    "的类型被定义为逐点identification的类型, 即我们定义"
    (MB (&:= (&htpy $f $g) (Pi (Ty $x $A) (&= (app $f $x) (app $g $x)))) "."))
   ((Example #:id "e-9.1.3")
    "根据" (Ref "e-9.1.1") ", 我们有一个同伦"
    (MB (Ty $neg-neg-bool (&htpy $negneg $id)) "."))
   ((Remark #:id "e-9.1.4")
    "例如, 我们将用同伦来表达图的交换性. 例如, 我们说一个三角形"
    (Triangle $A $B $X $h $f $g)
    "是" (B "交换的") ", 如果它配备了一个同伦" (Ty $H (&htpy $f (&circ $g $h)))
    ". 类似地, 我们说一个正方形"
    (CD 200 120
        `((a . ,(N 40 20 $A #:w 20))
          (a^ . ,(N 160 20 $A^ #:w 20))
          (b . ,(N 40 100 $B #:w 20))
          (b^ . ,(N 160 100 $B^ #:w 20)))
        (E 'a 'a^ (sm $g))
        (E 'a 'b (sm $f) #:side 1)
        (E 'a^ 'b^ (sm $f^))
        (E 'b 'b^ (sm $h) #:side 1))
    "是交换的, 如果它配备了一个同伦" (&htpy (&circ $h $f) (&circ $f^ $g)) ".")
   (P "注意, 同伦的类型" (&htpy $f $g)
      "是对依赖函数定义的, 而且同伦的类型本身是一个依赖函数类型. "
      "因此, 同伦的定义是这样设置的: 我们也可以考虑同伦" (Em "之间")
      "的同伦, 甚至还可以考虑这些更高阶的同伦之间的进一步的同伦. 更具体地说, 如果"
      (Ty (&cm $H $K) (&htpy $f $g)) "是两个同伦, 那么它们之间的同伦"
      (&htpy $H $K) "的类型就是类型"
      (MB (Pi (Ty $x $A) (&= (app $H $x) (app $K $x))) "."))
   (P "由于同伦是逐点的identification, 我们可以利用相等类型的群胚结构来定义同伦的群胚结构. "
      "不过在这种情形下, 我们把群胚律陈述为" (Em "同伦") "和" (Em "同伦之间的同伦")
      ", 而不是identification.")
   ((Definition #:id "e-9.1.5")
    "对于" $A "上的任意类型族" $B ", 我们定义同伦上的运算"
    (MB (Eqs (list $refl-htpy $: (Pi (Ty $f $PiB) (&htpy $f $f)))
             (list $inv-htpy $: (Pi (Ty (&cm $f $g) $PiB)
                                    (&-> (@ (&htpy $f $g)) (@ (&htpy $g $f)))))
             (list $concat-htpy $: (Pi (Ty (&cm $f $g $h) $PiB)
                                       (&-> (@ (&htpy $f $g))
                                            (@ (&-> (@ (&htpy $g $h)) (@ (&htpy $f $h)))))))))
    "它们逐点地定义为"
    (MB (Eqs (list (app $refl-htpy $f) $:= (Lam $x (Refl (app $f $x))))
             (list (app $inv-htpy $H) $:= (Lam $x (Inv (app $H $x))))
             (list (appl $concat-htpy $H $K) $:= (Lam $x (&cdot (app $H $x) (app $K $x))))))
    "我们常把" (app $inv-htpy $H) "写成" (Inv $H) ", 把" (appl $concat-htpy $H $K)
    "写成" (&cdot $H $K) ".")
   ((Proposition #:id "e-9.1.6")
    "同伦满足群胚律:"
    (Enum "i"
          (Li "同伦的连接在同伦意义下是结合的, 即对于任意同伦" (Ty $H (&htpy $f $g))
              ", " (Ty $K (&htpy $g $h)) "和" (Ty $L (&htpy $h $i)) ", 有一个同伦"
              (MB (Ty (appl $assoc-htpy $H $K $L)
                      (&htpy (&cdot (@ (&cdot $H $K)) $L) (&cdot $H (@ (&cdot $K $L))))) "."))
          (Li "同伦在同伦意义下满足左单位律和右单位律, 即对于任意同伦" $H ", 有同伦"
              (MB (Eqs (list (app $left-unit-htpy $H) $:
                             (&htpy (&cdot (_ $refl-htpy $f) $H) $H))
                       (list (app $right-unit-htpy $H) $:
                             (&htpy (&cdot $H (_ $refl-htpy $g)) $H)))))
          (Li "同伦在同伦意义下满足左逆律和右逆律, 即对于任意同伦" $H ", 有同伦"
              (MB (Eqs (list (app $left-inv-htpy $H) $:
                             (&htpy (&cdot (Inv $H) $H) (_ $refl-htpy $g)))
                       (list (app $right-inv-htpy $H) $:
                             (&htpy (&cdot $H (Inv $H)) (_ $refl-htpy $f))))))))
   ((proof)
    "同伦" (appl $assoc-htpy $H $K $L) "逐点地定义为"
    (MB (&:= (appl $assoc-htpy $H $K $L $x)
             (appl $assoc:sf (app $H $x) (app $K $x) (app $L $x))) ".")
    "其他同伦也类似地逐点定义.")
   (P "除了群胚运算及其定律之外, 我们偶尔还需要" (Em "须化")
      " (whiskering) 运算. 须化运算是允许我们把同伦与函数复合的运算. "
      "我们需要它的情形有两种:"
      whiskering.svg)
   ((Definition #:id "e-9.1.7")
    "我们定义同伦上的如下" (B "须化") "运算:"
    (Enum "i"
          (Li "假设对于两个函数" (Ty (&cm $f $g) (&-> $A $B)) "有" (Ty $H (&htpy $f $g))
              ", 并设" (Ty $h (&-> $B $C)) ". 我们定义"
              (MB (Ty (&:= (&wh $h $H) (Lam $x (Ap $h (app $H $x))))
                      (&htpy (&circ $h $f) (&circ $h $g))) "."))
          (Li "假设" (Ty $f (&-> $A $B)) ", 并且对于两个函数" (Ty (&cm $g $h) (&-> $B $C))
              "有" (Ty $H (&htpy $g $h)) ". 我们定义"
              (MB (Ty (&:= (&wh $H $f) (Lam $x (app $H (app $f $x))))
                      (&htpy (&circ $g $f) (&circ $h $f))) "."))))
   (H3. "双可逆映射" #:id "sec-9.2")
   (P "我们用同伦来定义映射" $f "的截面和收缩, 以及定义映射" $f "是等价是什么意思.")
   ((Definition #:id "e-9.2.1")
    "设" (Ty $f (&-> $A $B)) "是一个函数."
    (Enum "i"
          (Li $f "的" (B "截面") "的类型被定义为类型"
              (MB (&:= (app $sec $f) (Sigma (Ty $g (&-> $B $A)) (&htpy (&circ $f $g) $id_B))) ".")
              "换言之, " $f "的一个" (B "截面") "是一个配备了同伦"
              (&htpy (&circ $f $g) $id) "的映射" (Ty $g (&-> $B $A)) ".")
          (Li $f "的" (B "收缩") "的类型被定义为类型"
              (MB (&:= (app $retr $f) (Sigma (Ty $h (&-> $B $A)) (&htpy (&circ $h $f) $id_A))) ".")
              "如果映射" (Ty $f (&-> $A $B)) "有一个收缩, 我们也说" $A "是" $B "的一个"
              (B "收缩核") ".")
          (Li "我们说函数" (Ty $f (&-> $A $B)) "是一个" (B "等价")
              ", 如果它既有截面又有收缩, 即如果它配备了一个类型为"
              (MB (&:= (app $is-equiv $f) (&c* (app $sec $f) (app $retr $f))))
              "的元素. 我们把从" $A "到" $B "的所有等价的类型"
              (Sigma (Ty $f (&-> $A $B)) (app $is-equiv $f)) "记作" (&simeq $A $B)
              ". 对于任意等价" (Ty $e (&simeq $A $B)) ", 我们把" (Inv $e) "定义为"
              $e "的截面.")))
   ((Remark #:id "e-9.2.2")
    "如这里所定义的等价可以看作一个" (Em "双可逆映射")
    ", 因为它配备了分开的左逆和右逆. 明确地说, 如果" $f "是一个等价, 那么就有"
    (MB (Tab #:attr* '((columnspacing "4em")) "left left"
             (list (Ty $g (&-> $B $A)) (Ty $h (&-> $B $A)))
             (list (Ty $G (&htpy (&circ $f $g) $id_B)) (Ty $H (&htpy (&circ $h $f) $id_A))))))
   ((Example #:id "e-9.2.3")
    "对于任意类型" $A ", 恒等函数" (Ty $id (&-> $A $A))
    "是一个等价, 因为它是它自己的截面, 也是它自己的收缩.")
   ((Example #:id "e-9.2.4")
    "由于我们在" (Ref "e-9.1.1") "中看到布尔类型上的否定函数"
    (Ty $neg-bool (&-> $bool $bool)) "是它自己的逆, 由此可知" $neg-bool "是一个等价.")
   ((Example #:id "e-9.2.5")
    "根据" (ExRef "5.6") ", " $ZZ "上的后继函数和前驱函数都是等价. 此外, 对于每个"
    (Ty $k $ZZ) ", 函数"
    (MB (&\|-> $x (&+ $x $k)))
    "是从" $ZZ "到" $ZZ "的一个等价. 这由" (ExRef "5.7") "中证明的" $ZZ
    "上的群律得出. 事实上, " (&\|-> $x (&+ $x $k)) "的逆是映射"
    (&\|-> $x (&+ $x (@ (: $- $k)))) ". 最后, 由" $ZZ "上的群律也可以推出映射"
    (&\|-> $x (: $- $x)) "是一个等价."
    (Br)
    "对有限类型同样如此: 映射" (_ $succ $k) ", " (_ $pred $k) ", "
    (app (_ $add $k) $x) "和" (_ $neg:sf $k) "都是" (_ $Fin $k) "上的等价.")
   ((Remark #:id "e-9.2.6")
    "更一般地, 如果" $f "在以下意义下" (B "有逆") ": 我们有一个函数"
    (Ty $g (&-> $B $A)) ", 它配备了同伦" (&htpy (&circ $f $g) $id_B) "和"
    (&htpy (&circ $g $f) $id_A) ", 那么" $f "是一个等价. 我们记"
    (MB (&:= (app $has-inverse $f)
             (Sigma (Ty $g (&-> $B $A))
                    (&c* (@ (&htpy (&circ $f $g) $id_B)) (@ (&htpy (&circ $g $f) $id_A))))) ".")
    "然而, 我们" (Em "没有") "把等价定义为有逆的函数. 原因是我们希望成为等价是一个"
    (Em "性质") ", 而不是映射" $f "上的一个非平凡的结构. 这一事实需要函数外延性公理, "
    "不过我们已经可以说, 如果映射" $f "是一个等价, 那么它在同伦意义下只有一个截面, "
    "也只有一个收缩 (见" (ExRef "13.4") ").")
   (P "另一方面, 类型" (app $has-inverse $f) "事实证明在同伦论的意义上是复杂的. 在"
      (ExRef "22.5") "中我们将看到, 圆周上的恒等函数"
      (Ty (_ $id $S^1:bold) (&-> $S^1:bold $S^1:bold)) "是这样一个映射的例子, 它满足"
      (MB (&simeq (app $has-inverse (_ $id $S^1:bold)) $ZZ) "."))
   (P "尽管" (app $is-equiv $f) "和" (app $has-inverse $f)
      "可能是截然不同的类型, 但它们之间有来回的映射. 我们已经在" (Ref "e-9.2.6")
      "中看到有一个映射"
      (MB (&-> (app $has-inverse $f) (app $is-equiv $f)) ".")
      "下面的命题给出了反方向的蕴涵.")
   ((Proposition #:id "e-9.2.7")
    "任何是等价的映射" (Ty $f (&-> $A $B)) "都可以被赋予可逆映射的结构, 即有一个映射"
    (MB (&-> (app $is-equiv $f) (app $has-inverse $f)) "."))
   ((proof)
    "首先, 对于任意具有右逆" $g "和左逆" $h "的等价" $f ", 我们构造一个同伦"
    (Ty $K (&htpy $g $h)) ". 对于任意" (Ty $y $B) ", 我们有"
    (MB (Chain (app $g $y) (Inv (app $H (app $g $y))) (app (Fx $h $f $g) $y)
               (Ap $h (app $G $y)) (app $h $y)))
    "换言之, 同伦" (Ty $K (&htpy $g $h)) "被定义为"
    (&cdot (Inv (@ (&wh $H $g))) (@ (&wh $h $G)))
    ". 利用同伦" $K ", 我们能够证明" $g "也是" $f "的左逆. 对于" (Ty $x $A)
    ", 我们有identification"
    (MB (Chain (app (Fx $g $f) $x) (app $K (app $f $x)) (app (Fx $h $f) $x)
               (app $H $x) $x)))
   ((Corollary #:id "e-9.2.8")
    "等价的逆仍然是一个等价.")
   ((proof)
    "设" (Ty $f (&-> $A $B)) "是一个等价. 由" (Ref "e-9.2.7") "可知" $f
    "的截面也是一个收缩. 因此截面本身是一个可逆映射, 其逆为" $f ". 所以它是一个等价.")
   ((Example #:id "e-9.2.9")
    "类型和经典数学中的集合一样, 满足余积和积的通常定律, 例如单位律, 交换律和结合律. "
    "这些定律被表述为等价:"
    (MB (Tab #:attr* '((columnspacing "4em")) "center center"
             (list (&simeq (&+ $emptyT $B) $B)
                   (&simeq (&+ $A $emptyT) $A))
             (list (&simeq (&+ $A $B) (&+ $B $A))
                   (&simeq (&+ (@ (&+ $A $B)) $C) (&+ $A (@ (&+ $B $C)))))
             (list (&simeq (&c* $emptyT $B) $emptyT)
                   (&simeq (&c* $A $emptyT) $emptyT))
             (list (&simeq (&c* $unit $B) $B)
                   (&simeq (&c* $A $unit) $A))
             (list (&simeq (&c* $A $B) (&c* $B $A))
                   (&simeq (&c* (@ (&c* $A $B)) $C) (&c* $A (@ (&c* $B $C)))))
             (list (&simeq (&c* $A (@ (&+ $B $C))) (&+ (@ (&c* $A $B)) (@ (&c* $A $C))))
                   (&simeq (&c* (@ (&+ $A $B)) $C) (&+ (@ (&c* $A $C)) (@ (&c* $B $C)))))))
    "所有这些等价都是以类似的方式构造的: 来回的映射以及所需的同伦都是用归纳法构造的, "
    "或者更有效率地, 用模式匹配构造. 例如, 为了证明笛卡尔积从左边对余积分配, 我们如下构造映射"
    (MB (Eqs (list $alpha $: (&-> (&c* $A (@ (&+ $B $C))) (&+ (@ (&c* $A $B)) (@ (&c* $A $C)))))
             (list $beta $: (&-> (&+ (@ (&c* $A $B)) (@ (&c* $A $C))) (&c* $A (@ (&+ $B $C)))))))
    (MB (Tab #:attr* '((columnspacing "0.3em 0.3em 3em 0.3em 0.3em"))
             "right center left right center left"
             (list (appl $alpha $x (app $inl $y)) $:= (appl $inl $x $y)
                   (app $beta (appl $inl $x $y)) $:= (tu0 $x (app $inl $y)))
             (list (appl $alpha $x (app $inr $z)) $:= (appl $inr $x $z)
                   (app $beta (appl $inr $x $z)) $:= (tu0 $x (app $inr $z)))))
    "然后同伦" (Ty $G (&htpy (&circ $alpha $beta) $id)) "和"
    (Ty $H (&htpy (&circ $beta $alpha) $id)) "定义为"
    (MB (Tab #:attr* '((columnspacing "0.3em 0.3em 3em 0.3em 0.3em"))
             "right center left right center left"
             (list (app $G (appl $inl $x $y)) $:= $refl
                   (appl $H $x (app $inl $y)) $:= $refl)
             (list (app $G (appl $inr $x $z)) $:= $refl
                   (appl $H $x (app $inr $z)) $:= $refl)))
    "我们鼓励读者至少写出其中几个等价的定义.")
   ((Example #:id "e-9.2.10")
    "笛卡尔积的定律可以推广到任意的" Σ "-类型. 例如, 吸收律和单位律如下:"
    (MB (Tab #:attr* '((columnspacing "4em")) "center center"
             (list (&simeq (Sigma (Ty $x $emptyT) (app $B $x)) $emptyT)
                   (&simeq (Sigma (Ty $x $A) $emptyT) $emptyT))
             (list (&simeq (Sigma (Ty $x $unit) (app $B $x)) (app $B $star))
                   (&simeq (Sigma (Ty $x $A) $unit) $A))))
    "注意, 右吸收律和右单位律与笛卡尔积的右吸收律和右单位律完全相同. "
    "然而, 左吸收律和左单位律是用" $emptyT "上和" $unit "上的类型族" $B
    "表述的, 因此它们稍微更一般一些."
    (Br)
    "交换律不能推广到" Σ "-类型. 另一方面, 结合律可以用两种方式表达:"
    (MB (Eqs (list (Sigma (Ty $w $SigmaB) (app $C $w))
                   $simeq
                   (Sigma (Ty $x $A) (Sigma (Ty $y (app $B $x)) (app $C (appl $pair $x $y)))))
             (list (Sigma (Ty $w $SigmaB) (appl $C (app $pr_1 $w) (app $pr_2 $w)))
                   $simeq
                   (Sigma (Ty $x $A) (Sigma (Ty $y (app $B $x)) (appl $C $x $y))))))
    "{译注: 原文第一个等价的右边写作" (Sigma (Ty $y $B) (app $C (appl $pair $x $y)))
    ", 应为" (Sigma (Ty $y (app $B $x)) (app $C (appl $pair $x $y))) ".} "
    "在第一个等价中, 结合律是用" $SigmaB "上的类型族" $C
    "陈述的, 而在第二个中, 它是用以" (Ty $x $A) "和" (Ty $y (app $B $x))
    "为指标的类型族" (appl $C $x $y) "陈述的."
    (Br)
    "最后, 我们注意到" Σ "也对余积分配. 换言之, 有以下两个等价:"
    (MB (Eqs (list (Sigma (Ty $x $A) (&+ (app $B $x) (app $C $x)))
                   $simeq
                   (&+ (pare $SigmaB) (pare (Sigma (Ty $x $A) (app $C $x)))))
             (list (Sigma (Ty $w (&+ $A $B)) (app $C $w))
                   $simeq
                   (&+ (pare (Sigma (Ty $x $A) (app $C (app $inl $x))))
                       (pare (Sigma (Ty $y $B) (app $C (app $inr $y)))))))))
   ((Remark #:id "e-9.2.11")
    "我们没有陈述任何涉及函数类型或依赖函数类型的定律, 因为证明它们需要函数外延性原理.")
   (H3. "刻画" Σ "-类型的相等类型" #:id "sec-9.3")
   (P "在本节中, 我们把" Σ "-类型的相等类型刻画为相等类型的" Σ
      "-类型. 刻画相等类型是同伦类型论学者日常执行的任务, "
      "所以我们将遵循这种刻画的一般步骤:"
      (Enum "i"
            (Li "首先, 我们在感兴趣的类型" $A "上定义一个二元关系"
                (Ty $R (&-> $A $A $Universe)) ". 这个二元关系意在与它的相等类型等价.")
            (Li "然后我们通过构造一个类型为"
                (MB (Pi (Ty $x $A) (appl $R $x $x)))
                "的依赖函数, 来证明这个二元关系是自反的.")
            (Li "利用自反性, 我们将证明对于每个" (Ty (&cm $x $y) $A) ", 有一个典范映射"
                (MB (&-> (@ (&= $x $y)) (appl $R $x $y)))
                "这个映射就是利用" $R "的自反性, 通过路径归纳构造的.")
            (Li "最后, 必须证明对每个" (Ty (&cm $x $y) $A) ", 映射"
                (MB (&-> (@ (&= $x $y)) (appl $R $x $y)))
                "是一个等价."))
      "最后一步通常是最困难的, 我们将在" (Ref "ch-11")
      "中改进处理这一步的方法, 在那里我们建立相等类型的基本定理.")
   (P "在本节中, 我们考虑" $A "上的一个类型族" $B ". 给定两个对"
      (MB (Ty (&cm (tu0 $x $y) (tu0 $x^ $y^)) $SigmaB) ",")
      "如果我们有一条路径" (Ty $alpha (&= $x $x^)) ", 那么我们可以先把" $y "沿着"
      $alpha "传送, 再把" (Ty $y (app $B $x)) "与" (Ty $y^ (app $B $x^))
      "比较, 即我们考虑相等类型"
      (MB (&= (TrP $alpha $y) $y^) ".")
      "因此, 如果有一个identification" (Ty $alpha (&= $x $x^)) "和一个identification"
      (Ty $beta (&= (TrP $alpha $y) $y^)) ", 那么把" (tu0 $x $y) "看作与" (tu0 $x^ $y^)
      "相同是合理的. 在下面的定义中, 我们把这个想法变成" Σ "-类型上的一个二元关系.")
   ((Definition #:id "e-9.3.1")
    "我们将定义一个关系"
    (MB (Ty $Eq_S (&-> (pare $SigmaB) (pare $SigmaB) $Universe)))
    "其定义为"
    (MB (&:= (EqS $s $t)
             (Sigma (Ty $alpha (&= (app $pr_1 $s) (app $pr_1 $t)))
                    (&= (TrP $alpha (app $pr_2 $s)) (app $pr_2 $t)))) "."))
   ((Lemma #:id "e-9.3.2")
    "关系" $Eq_S "是自反的, 即我们可以构造"
    (MB (Ty $refl-Eq_S (Pi (Ty $s $SigmaB) (EqS $s $s))) "."))
   ((Construction)
    "元素" $refl-Eq_S "是通过对" (Ty $s $SigmaB) "做" Σ
    "-归纳构造的. 因此, 只需构造一个类型为"
    (MB (Pi (Ty $x $A) (Pi (Ty $y (app $B $x)) (Sigma (Ty $alpha (&= $x $x)) (&= (TrP $alpha $y) $y)))))
    "的依赖函数. 这里我们取" (Lam $x (Lam $y (tu0 (Refl $x) (Refl $y)))) ".")
   ((Definition #:id "e-9.3.3")
    "考虑" $A "上的一个类型族" $B ". 那么对于任意" (Ty (&cm $s $t) $SigmaB)
    ", 我们通过路径归纳定义一个映射"
    (MB (Ty $pair-eq (&-> (@ (&= $s $t)) (EqS $s $t))))
    "取" (&:= (app $pair-eq (Refl $s)) (app $refl-Eq_S $s)) ".")
   ((Theorem #:id "e-9.3.4")
    "设" $B "是" $A "上的类型族. 那么对于每个" (Ty (&cm $s $t) $SigmaB) ", 映射"
    (MB (Ty $pair-eq (&-> (@ (&= $s $t)) (EqS $s $t))))
    "是一个等价.")
   ((proof)
    "反方向的映射"
    (MB (Ty $eq-pair (&-> (EqS $s $t) (@ (&= $s $t)))))
    "是通过反复的" Σ "-归纳定义的. 通过对" $s "和" $t "做" Σ
    "-归纳, 我们看到只需定义一个映射"
    (MB (Ty $eq-pair (&-> (pare (Sigma (Ty $p (&= $x $x^)) (&= (TrP $p $y) $y^)))
                          (@ (&= (tu0 $x $y) (tu0 $x^ $y^))))) ".")
    "这种类型的映射同样是通过" Σ "-归纳定义的. 因此只需定义一个类型为"
    (MB (Pi (Ty $p (&= $x $x^)) (&-> (@ (&= (TrP $p $y) $y^)) (@ (&= (tu0 $x $y) (tu0 $x^ $y^))))))
    "的依赖函数. 这样的依赖函数通过双重路径归纳定义, 它把" (tu0 (Refl $x) (Refl $y))
    "送到" (Refl (tu0 $x $y)) ". 这就完成了函数" $eq-pair "的定义."
    (Br)
    "接下来, 我们必须证明" $eq-pair "是" $pair-eq "的一个截面. 换言之, 对于每个"
    (Ty (tu0 $alpha $beta) (Sigma (Ty $alpha (&= $x $x^)) (&= (TrP $alpha $y) $y^)))
    ", 我们必须构造一个identification"
    (MB (&= (app $pair-eq (appl $eq-pair $alpha $beta)) (tu0 $alpha $beta)) ".")
    "我们先对" $alpha "做路径归纳, 再对" $beta
    "做路径归纳. 于是我们的目标变成构造一个类型为"
    (MB (&= (app $pair-eq (appl $eq-pair (Refl $x) (Refl $y))) (tu0 (Refl $x) (Refl $y))))
    "的identification. 根据" $eq-pair "的定义, 我们有"
    (&jeq (appl $eq-pair (Refl $x) (Refl $y)) (Refl (tu0 $x $y))) ", 而根据" $pair-eq
    "的定义, 我们有" (&jeq (app $pair-eq (Refl (tu0 $x $y))) (tu0 (Refl $x) (Refl $y)))
    ". 因此我们可以取" (Refl (tu0 (Refl $x) (Refl $y))) "来完成同伦"
    (&htpy (&circ $pair-eq $eq-pair) $id) "的构造."
    (Br)
    "为了完成证明, 我们必须证明" $eq-pair "是" $pair-eq
    "的一个收缩. 换言之, 对于每个" (Ty $p (&= $s $t)) ", 我们必须构造一个identification"
    (MB (&= (app $eq-pair (app $pair-eq $p)) $p) ".")
    "我们对" (Ty $p (&= $s $t)) "做路径归纳, 所以只需构造一个identification"
    (MB (&= (appl $eq-pair (Refl (app $pr_1 $s)) (Refl (app $pr_2 $s))) (Refl $s)) ".")
    "现在我们对" (Ty $s $SigmaB) "做" Σ "-归纳, 所以只需构造一个identification"
    (MB (&= (appl $eq-pair (Refl $x) (Refl $y)) (Refl (tu0 $x $y))) ".")
    "由于" (appl $eq-pair (Refl $x) (Refl $y)) "计算为" (Refl (tu0 $x $y))
    ", 我们可以直接取" (Refl (Refl (tu0 $x $y))) ".")
   (H3 "习题")
   ((Ex "9.1")
    "证明函数"
    (MB (Eqs (list $inv:sf $: (&-> (@ (&= $x $y)) (@ (&= $y $x))))
             (list (app $concat $p) $: (&-> (@ (&= $y $z)) (@ (&= $x $z))))
             (list (app $concat^ $q) $: (&-> (@ (&= $x $y)) (@ (&= $x $z))))
             (list (app (_ $trp $B) $p) $: (&-> (app $B $x) (app $B $y)))))
    "都是等价, 其中" (&:= (appl $concat^ $q $p) (&cdot $p $q)) ". 明确地给出它们的逆.")
   ((Ex "9.2")
    (Enum "a"
          (Li "利用" (ExRef "6.2" " (c)") "证明对于任意" (Ty $b $bool) ", 常值函数"
              (Ty (_ $const $b) (&-> $bool $bool)) "不是一个等价.")
          (Li "证明" (: $bool $nsimeq $unit) ".")
          (Li "证明对于任意" (Ty $k $NN) ", " (: $NN $nsimeq (_ $Fin $k)) ".")))
   ((Ex "9.3")
    (Enum "a"
          (Li "考虑两个函数" (Ty (&cm $f $g) (&-> $A $B)) "和一个同伦"
              (Ty $H (&htpy $f $g)) ". 那么"
              (MB (&<-> (app $is-equiv $f) (app $is-equiv $g)) "."))
          (Li "证明对于任意两个同伦的等价" (Ty (&cm $e $e^) (&simeq $A $B))
              ", 它们的逆也是同伦的.")))
   ((Ex "9.4")
    "考虑一个交换三角形"
    (Triangle $A $B $X $h $f $g)
    "其中" (Ty $H (&htpy $f (&circ $g $h))) "."
    (Enum "a"
          (Li "假设映射" $h "有一个截面" (Ty $s (&-> $B $A)) ". 证明三角形"
              (Triangle $B $A $X $s $g $f)
              "是交换的, 并且" $f "有截面当且仅当" $g "有截面.")
          (Li "假设映射" $g "有一个收缩" (Ty $r (&-> $X $B)) ". 证明三角形"
              (Triangle $A $X $B $f $h $r)
              "是交换的, 并且" $f "有收缩当且仅当" $h "有收缩.")
          (Li "(等价的" (B "3-for-2性质") ".) 证明如果函数"
              (MB (split16 (: $f ",") (: $g ",") $h))
              "中的任意两个是等价, 那么第三个也是. "
              "由此得出, 等价的任何截面和任何收缩都仍然是等价.")))
   ((Ex "9.5")
    (Enum "a"
          (Li "设" $A "和" $B "是类型, 并设" $C "是以" (Ty $x $A) ", " (Ty $y $B)
              "为指标的类型族. 构造一个等价"
              (MB (&simeq (pare (Sigma (Ty $x $A) (Sigma (Ty $y $B) (appl $C $x $y))))
                          (pare (Sigma (Ty $y $B) (Sigma (Ty $x $A) (appl $C $x $y))))) "."))
          (Li "设" $A "是一个类型, 并设" $B "和" $C "是" $A "上的类型族. 构造一个等价"
              (MB (&simeq (pare (Sigma (Ty $u $SigmaB) (app $C (app $pr_1 $u))))
                          (pare (Sigma (Ty $v (Sigma (Ty $x $A) (app $C $x))) (app $B (app $pr_1 $v))))) "."))))
   ((Ex "9.6")
    "回忆" (Ref "e-4.4.2") "中提到余积具有一个" (B "函子作用") ", 即对于每个"
    (Ty $f (&-> $A $A^)) "和每个" (Ty $g (&-> $B $B^)) ", 我们有一个映射"
    (MB (Ty (&+ $f $g) (&-> (@ (&+ $A $B)) (@ (&+ $A^ $B^)))) ".")
    (Enum "a"
          (Li "证明" (&htpy (&+ $id_A $id_B) (_ $id (&+ $A $B))) ".")
          (Li "证明对于任意两对可复合的函数"
              (MB (split16 (: $A (->by $f) $A^ (->by $f^) $A^^)
                           (Mtext "和")
                           (: $B (->by $g) $B^ (->by $g^) $B^^)))
              "有一个同伦" (&htpy (&+ (@ (&circ $f^ $f)) (@ (&circ $g^ $g)))
                                 (&circ (@ (&+ $f^ $g^)) (@ (&+ $f $g)))) ".")
          (Li "证明如果" (Ty $H (&htpy $f $f^)) "且" (Ty $K (&htpy $g $g^)) ", 那么有一个同伦"
              (MB (Ty (&+ $H $K) (&htpy (@ (&+ $f $g)) (@ (&+ $f^ $g^)))) "."))
          (Li "证明如果" $f "和" $g "都是等价, 那么" (&+ $f $g) "也是. (这个命题的逆命题也成立, 见"
              (ExRef "11.7") ".)")))
   ((Ex "9.7")
    (Enum "a"
          (Li "对于任意两个映射" (Ty $f (&-> $A $A^)) "和" (Ty $g (&-> $B $B^))
              ", 构造一个映射"
              (MB (Ty (&c* $f $g) (&-> (&c* $A $B) (&c* $A^ $B^))) "."))
          (Li "证明" (&htpy (&c* $id_A $id_B) (_ $id (&c* $A $B))) ".")
          (Li "证明对于任意两对可复合的函数"
              (MB (split16 (: $A (->by $f) $A^ (->by $f^) $A^^)
                           (Mtext "和")
                           (: $B (->by $g) $B^ (->by $g^) $B^^)))
              "有一个同伦" (&htpy (&c* (@ (&circ $f^ $f)) (@ (&circ $g^ $g)))
                                 (&circ (@ (&c* $f^ $g^)) (@ (&c* $f $g)))) ".")
          (Li "证明如果" (Ty $H (&htpy $f $f^)) "且" (Ty $K (&htpy $g $g^)) ", 那么有一个同伦"
              (MB (Ty (&c* $H $K) (&htpy (@ (&c* $f $g)) (@ (&c* $f^ $g^)))) "."))
          (Li "证明对于任意两个映射" (Ty $f (&-> $A $A^)) "和" (Ty $g (&-> $B $B^))
              ", 以下各条等价:"
              (Enum "i"
                    (Li "映射" (&c* $f $g) "是一个等价.")
                    (Li "有函数"
                        (MB (Eqs (list $alpha $: (&-> $B (app $is-equiv $f)))
                                 (list $beta $: (&-> $A (app $is-equiv $g))))))))))
   ((Ex "9.8")
    "构造等价"
    (MB (Eqs (list (_ $Fin (&+ $k $l)) $simeq (&+ (_ $Fin $k) (_ $Fin $l)))
             (list (_ $Fin (&i* $k $l)) $simeq (&c* (_ $Fin $k) (_ $Fin $l))))))
   ((Ex "9.9")
    "一个映射" (Ty $f (&-> $X $X)) "被称为" (B "有限循环的")
    ", 如果它配备了一个类型为"
    (MB (&:= (app $is-finitely-cyclic $f)
             (Pi (Ty (&cm $x $y) $X) (Sigma (Ty $k $NN) (&= (app (^ $f $k) $x) $y)))))
    "的元素."
    (Enum "a"
          (Li "证明任何有限循环映射都是等价.")
          (Li "证明对于任意" (Ty $k $NN) ", " (Ty $succ (&-> (_ $Fin $k) (_ $Fin $k)))
              "是有限循环的.")))
   ;chapter 10
   (H2. "可缩类型和可缩映射" #:id "ch-10")
   (P "可缩类型是在identification的意义下只有一个元素的类型. 换言之, "
      "可缩类型是配备了一个点, 以及这个点与任意点之间的identification的类型.")
   (P "我们可以把可缩类型看作同伦意义下的单点类型, 而我们确实证明了单位类型是可缩类型的一个例子. "
      "此外, 我们证明可缩类型满足一个与单位类型的归纳原理非常相似的归纳原理.")
   (P "具有单独一个构造子的归纳类型的另一个例子, 是具有固定起点" (Ty $a $A)
      "的identification " (Ty $p (&= $a $x)) "的类型. 要指定这样一个identification, "
      "我们必须给出它的终点" (Ty $x $A) "以及identification " (Ty $p (&= $a $x))
      ", 而路径归纳原理断言, 为了证明关于所有这样的identification的某件事, 只需在终点为"
      $a "且路径为" (Refl $a) "的情形下证明这件事. 这提示我们, 所有起点为" (Ty $a $A)
      "的路径的全空间"
      (MB (Sigma (Ty $x $A) (&= $a $x)))
      "是可缩的. 这一重要事实将在" (Ref "e-10.1.4")
      "中证明, 它是相等类型的基本定理 (" (Ref "ch-11") ") 的基础.")
   (P "接下来, 我们引入映射" (Ty $f (&-> $A $B)) "的" (Em "纤维") ". " $f "在"
      (Ty $b $B) "处的纤维由配备了identification " (Ty $p (&= (app $f $a) $b))
      "的元素" (Ty $a $A) "的类型构成. 换言之, " $f "在" $b "处的纤维是" $f "在" $b
      "处的原像. 在" (Ref "e-10.3.5") "和" (Ref "e-10.4.6")
      "中, 我们证明一个映射是等价当且仅当它的纤维是可缩的. "
      "映射的纤维可缩这一条件, 类似于集合论中双射, 或者说一一对应的概念.")
   (H3. "可缩类型" #:id "sec-10.1")
   ((Definition #:id "e-10.1.1")
    "我们说一个类型" $A "是" (B "可缩的") ", 如果它配备了一个类型为"
    (MB (&:= (app $is-contr $A) (Sigma (Ty $c $A) (Pi (Ty $x $A) (&= $c $x)))))
    "的元素. 给定一个对" (Ty (tu0 $c $C) (app $is-contr $A)) ", 我们称" (Ty $c $A)
    "为" $A "的" (B "收缩中心") ", 称" (Ty $C (Pi (Ty $x $A) (&= $c $x)))
    "为" $A "的" (B "收缩") ".")
   ((Remark #:id "e-10.1.2")
    "假设" $A "是一个可缩类型, 其收缩中心为" $c ", 收缩为" $C ". 那么" $C
    "的类型(判断地)等于类型"
    (MB (&htpy (_ $const $c) $id_A) ".")
    "换言之, 收缩" $C "是从常值函数到恒等函数的一个" (Em "同伦") ".")
   ((Example #:id "e-10.1.3")
    "容易看出单位类型是可缩的. 对于收缩中心, 我们取" (Ty $star $unit)
    ". 然后我们用" $unit "的归纳原理定义一个收缩" (Pi (Ty $x $unit) (&= $star $x))
    ". 应用归纳原理, 只需构造一个类型为" (&= $star $star)
    "的identification, 为此我们直接取" (Refl $star) ".")
   ((Theorem #:id "e-10.1.4")
    "对于任意" (Ty $a $A) ", 类型"
    (MB (Sigma (Ty $x $A) (&= $a $x)))
    "是可缩的.")
   ((proof)
    "对于收缩中心, 我们取"
    (MB (Ty (tu0 $a (Refl $a)) (Sigma (Ty $x $A) (&= $a $x))) ".")
    "收缩是在" (Ref "e-5.5.1") "中构造的.")
   (H3. "单点归纳" #:id "sec-10.2")
   (P "可缩类型是同伦意义下的单点类型. 事实上, 可缩类型的每个元素都可以与收缩中心等同起来. "
      "因此我们可以为可缩类型证明一个与单位类型的归纳原理相似的归纳原理.")
   ((Definition #:id "e-10.2.1")
    "假设" $A "配备了一个元素" (Ty $a $A) ". 那么我们说" $A "满足" (B "单点归纳")
    ", 如果对于" $A "上的每个类型族" $B ", 由" (&:= (app $ev-pt $f) (app $f $a))
    "定义的映射"
    (MB (Ty $ev-pt (&-> (pare $PiB) (app $B $a))))
    "有一个截面. 换言之, 如果" $A "满足单点归纳, 那么对于" $A "上的任意类型族" $B
    ", 我们有一个函数和一个同伦"
    (MB (Eqs (list (_ $ind-sing $a) $: (&-> (app $B $a) $PiB))
             (list (_ $comp-sing $a) $: (&htpy (&circ $ev-pt (_ $ind-sing $a)) $id)))))
   ((Example #:id "e-10.2.2")
    "注意, 单点归纳原理与单位类型的归纳原理几乎相同, 区别在于, " $A "的单点归纳中的"
    (Q "计算规则") "是用一个" (Em "identification")
    "而不是用判断相等陈述的. 对于" $unit "上的每个类型族" $B ", 单位类型" $unit
    "配备了一个函数"
    (MB (Ty (_ $ind $unit) (&-> (app $B $star) (Pi (Ty $x $unit) (app $B $x)))) ".")
    "根据计算规则, 它对于每个" (Ty $b (app $B $star)) "满足判断相等"
    (&jeq (appl (_ $ind $unit) $b $star) $b) ". 因此, 我们得到同伦"
    (MB (Ty (Lam $b (Refl $b)) (&htpy (&circ $ev-pt (_ $ind $unit)) $id)) ",")
    "于是我们得出结论: 单位类型满足单点归纳.")
   ((Theorem #:id "e-10.2.3")
    "设" $A "是一个类型. 以下各条等价:"
    (Enum "i"
          (Li "类型" $A "是可缩的.")
          (Li "类型" $A "配备了一个元素" (Ty $a $A) ", 并且满足单点归纳.")))
   ((proof)
    "假设" $A "是可缩的, 其收缩中心为" $a ", 收缩为" $C
    ". 首先我们注意到, 不失一般性, 我们可以假设" $C "配备了一个identification "
    (Ty $p (&= (app $C $a) (Refl $a))) ". 要看出这一点, 注意我们总可以由"
    (MB (&:= (app $C^ $x) (&cdot (Inv (app $C $a)) (app $C $x))) ",")
    "定义一个新的收缩" $C^ ", 根据在" (Ref "e-5.2.5") "中构造的左逆律, 它满足这个要求."
    (Br)
    "为了证明" $A "满足单点归纳, 设" $B "是" $A "上的一个类型族, 并假设我们有"
    (Ty $b (app $B $a)) ". 我们的目标是定义"
    (MB (Ty (app (_ $ind-sing $a) $b) $PiB) ".")
    "设" (Ty $x $A) ". 由于我们有一个identification " (Ty (app $C $x) (&= $a $x))
    ", 以及" (app $B $a) "中的一个元素" $b ", 我们可以把" $b "沿着路径" (app $C $x)
    "传送, 得到"
    (MB (Ty (&:= (appl (_ $ind-sing $a) $b $x) (TrP (app $C $x) $b)) (app $B $x)) ".")
    "因此, 函数" (app (_ $ind-sing $a) $b) "被定义为依赖函数"
    (Lam $x (TrP (app $C $x) $b)) ". 现在我们必须证明"
    (&= (appl (_ $ind-sing $a) $b $a) $b) ". 于是我们有identification"
    (MB (Chain (TrP (app $C $a) $b)
               (Ap (Lam $omega (TrP $omega $b)) $p)
               (TrP (Refl $a) $b)
               (Refl $b)
               $b))
    "这表明计算规则得到满足, 从而完成了" $A "满足单点归纳的证明."
    (Br)
    "反过来, 假设" (Ty $a $A) "并且" $A "满足单点归纳. 我们的目标是证明" $A
    "是可缩的. 对于收缩中心, 我们取元素" (Ty $a $A) ". 把单点归纳应用于"
    (&:= (app $B $x) (&= $a $x)) ", 我们得到映射"
    (MB (Ty (_ $ind-sing $a) (&-> (&= $a $a) (Pi (Ty $x $A) (&= $a $x)))) ".")
    "因此" (app (_ $ind-sing $a) (Refl $a)) "是一个收缩.")
   (H3. "可缩映射" #:id "sec-10.3")
   ((Definition #:id "e-10.3.1")
    "设" (Ty $f (&-> $A $B)) "是一个函数, 并设" (Ty $b $B) ". " $f "在" $b "处的"
    (B "纤维") "被定义为类型"
    (MB (&:= (Fib $f $b) (Sigma (Ty $a $A) (&= (app $f $a) $b))) "."))
   (P "换言之, " $f "在" $b "处的纤维是被" $f "映到" $b "的" (Ty $a $A)
      "的类型. 我们可以把纤维看作一个点的原像的类型论版本.")
   (P "有一个纤维的相等类型的刻画会很有用. 为了把" (Fib $f $y) "中的任意"
      (tu0 $x $p) "和" (tu0 $x^ $p^) "等同起来, 我们可以先构造一个identification "
      (Ty $alpha (&= $x $x^)) ". 然后我们得到一个三角形"
      (CD 200 110
          `((a . ,(N 40 20 (app $f $x) #:w 34))
            (b . ,(N 160 20 (app $f $x^) #:w 38))
            (c . ,(N 100 90 $y #:w 20)))
          (E= 'a 'b (sm (Ap $f $alpha)))
          (E= 'a 'c (sm $p) #:side 1)
          (E= 'b 'c (sm $p^)))
      "所以我们可以考虑identification "
      (Ty $beta (&= $p (&cdot (Ap $f $alpha) $p^)))
      "的类型. 我们将证明所有identification " (&= (tu0 $x $p) (tu0 $x^ $p^))
      "的类型等价于这种对" (tu0 $alpha $beta) "的类型.")
   ((Definition #:id "e-10.3.2")
    "设" (Ty $f (&-> $A $B)) "是一个映射, 并对某个" (Ty $y $B) ", 设"
    (Ty (&cm (tu0 $x $p) (tu0 $x^ $p^)) (Fib $f $y)) ". 那么我们定义"
    (MB (&:= (EqFib $f (tu0 $x $p) (tu0 $x^ $p^))
             (Sigma (Ty $alpha (&= $x $x^)) (&= $p (&cdot (Ap $f $alpha) $p^)))) "."))
   (P "关系" (Ty (_ $Eq-fib $f) (&-> (Fib $f $y) (Fib $f $y) $Universe))
      "是一个自反关系, 因为我们有"
      (MB (Ty (Lam (tu0 $x $p) (tu0 (Refl $x) (Refl $p)))
              (Pi (Ty (tu0 $x $p) (Fib $f $y)) (EqFib $f (tu0 $x $p) (tu0 $x $p)))) "."))
   ((Proposition #:id "e-10.3.3")
    "考虑一个映射" (Ty $f (&-> $A $B)) ", 并设" (Ty $y $B) ". 由" (_ $Eq-fib $f)
    "的自反性诱导的典范映射"
    (MB (&-> (@ (&= (tu0 $x $p) (tu0 $x^ $p^))) (EqFib $f (tu0 $x $p) (tu0 $x^ $p^))))
    "对于任意" (Ty (&cm (tu0 $x $p) (tu0 $x^ $p^)) (Fib $f $y)) "是一个等价.")
   ((proof)
    "反方向的映射"
    (MB (&-> (EqFib $f (tu0 $x $p) (tu0 $x^ $p^)) (@ (&= (tu0 $x $p) (tu0 $x^ $p^)))))
    "很容易通过" Σ "-归纳, 然后两次路径归纳来定义. "
    "见证这个反方向的映射确实既是右逆又是左逆的同伦, 也类似地通过归纳构造.")
   (P "现在我们来定义可缩映射的概念.")
   ((Definition #:id "e-10.3.4")
    "我们说函数" (Ty $f (&-> $A $B)) "是" (B "可缩的") ", 如果它配备了一个类型为"
    (MB (&:= (app $is-contr $f) (Pi (Ty $b $B) (app $is-contr (Fib $f $b)))))
    "的元素.")
   ((Theorem #:id "e-10.3.5")
    "任何可缩映射都是等价.")
   ((proof)
    "设" (Ty $f (&-> $A $B)) "是一个可缩映射. 利用每个" (Fib $f $y)
    "的收缩中心, 我们得到依赖函数"
    (MB (Ty (Lam $y (tu0 (app $g $y) (app $G $y))) (Pi (Ty $y $B) (Fib $f $y))) ".")
    "于是我们得到映射" (Ty $g (&-> $B $A)) "和一个同伦"
    (Ty $G (Pi (Ty $y $B) (&= (app $f (app $g $y)) $y))) ". 换言之, 我们得到了" $f
    "的一个截面."
    (Br)
    "剩下要构造" $f "的一个收缩. 取" $g "作为我们的收缩, 我们必须证明"
    (Pi (Ty $x $A) (&= (app $g (app $f $x)) $x)) ". 注意, 由于" $g "是" $f
    "的截面, 我们得到一个identification "
    (Ty $p (&= (app $f (app $g (app $f $x))) (app $f $x))) ". 因此可知"
    (Ty (tu0 (app $g (app $f $x)) $p) (Fib $f (app $f $x))) ". 此外, 由于"
    (Fib $f (app $f $x)) "是可缩的, 我们得到一个identification "
    (Ty $q (&= (tu0 (app $g (app $f $x)) $p) (tu0 $x (Refl (app $f $x)))))
    ". 这个identification的基路径" (Ap $pr_1 $q) "是一个类型为"
    (&= (app $g (app $f $x)) $x) "的identification, 这正是所需的.")
   (H3. "等价是可缩映射" #:id "sec-10.4")
   (P "在" (Ref "e-10.4.6") "中, 我们将证明" (Ref "e-10.3.5")
      "的逆命题, 即我们将证明任何等价都是可缩映射. 我们将分两步来做这件事.")
   (P "首先我们引入一个新的概念, 即" (Em "相干可逆映射")
      ", 对于这种映射, 我们可以容易地证明它们有可缩的纤维. 然后我们证明任何等价都是相干可逆映射.")
   (P "回忆一下, 可逆映射是一个配备了" (Ty $g (&-> $B $A)) "和同伦"
      (MB (split16 (Ty $G (&htpy (&circ $f $g) $id)) (Mtext "和")
                   (Ty $H (&htpy (&circ $g $f) $id))))
      "的映射" (Ty $f (&-> $A $B)) ". 然后我们注意到, " (&wh $G $f) "和" (&wh $f $H)
      "都是同一类型"
      (MB (&htpy (&circ $f $g $f) $f))
      "的同伦. 相干可逆映射是这样的可逆映射: 有一个进一步的同伦"
      (&htpy (&wh $G $f) (&wh $f $H)) ".")
   ((Definition #:id "e-10.4.1")
    "考虑一个映射" (Ty $f (&-> $A $B)) ". 我们说" $f "是" (B "相干可逆的")
    ", 如果它配备了"
    (MB (Lines (Ty $g (&-> $B $A))
               (Ty $G (&htpy (&circ $f $g) $id))
               (Ty $H (&htpy (&circ $g $f) $id))
               (Ty $K (&htpy (&wh $G $f) (&wh $f $H)))))
    "我们把四元组" (tu0 $g $G $H $K) "的类型记作" (app $is-coh-invertible $f) ".")
   (P "尽管我们还会在其他一些场合遇到相干可逆映射的概念, "
      "但下面的命题是我们考虑它的主要动机.")
   ((Proposition #:id "e-10.4.2")
    "任何相干可逆映射都有可缩的纤维.")
   ((proof)
    "考虑一个配备了"
    (MB (Lines (Ty $g (&-> $B $A))
               (Ty $G (&htpy (&circ $f $g) $id))
               (Ty $H (&htpy (&circ $g $f) $id))
               (Ty $K (&htpy (&wh $G $f) (&wh $f $H)))))
    "的映射" (Ty $f (&-> $A $B)) ", 并设" (Ty $y $B) ". 我们的目标是证明" (Fib $f $y)
    "是可缩的. 对于收缩中心, 我们取" (tu0 (app $g $y) (app $G $y))
    ". 为了构造一个收缩, 只需构造一个类型为"
    (MB (Pi (Ty $x $A) (Pi (Ty $p (&= (app $f $x) $y))
                           (EqFib $f (tu0 (app $g $y) (app $G $y)) (tu0 $x $p)))))
    "的依赖函数. 通过对" (Ty $p (&= (app $f $x) $y))
    "做路径归纳, 只需构造一个类型为"
    (MB (Pi (Ty $x $A) (EqFib $f (tu0 (app $g (app $f $x)) (app $G (app $f $x)))
                              (tu0 $x (Refl (app $f $x))))))
    "的依赖函数. 根据" (_ $Eq-fib $f) "的定义, 我们必须为每个" (Ty $x $A)
    "构造一个identification " (Ty $alpha (&= (app $g (app $f $x)) $x))
    ", 并配备一个进一步的identification"
    (MB (&= (app $G (app $f $x)) (&cdot (Ap $f $alpha) (Refl (app $f $x)))) ".")
    "这样的依赖函数被构造为" (Lam $x (tu0 (app $H $x) (app $K^ $x))) ", 其中同伦"
    (Ty $H (&htpy (&circ $g $f) $id)) "由假设给出, 而同伦"
    (MB (Ty $K^ (Pi (Ty $x $A) (&= (app $G (app $f $x))
                                   (&cdot (Ap $f (app $H $x)) (Refl (app $f $x)))))))
    "定义为"
    (MB (&:= $K^ (&cdot $K (Inv (app $right-unit-htpy (&wh $f $H))))) "."))
   (P "我们的下一个目标是证明, 对于任意配备了"
      (MB (split16 (: (Ty $g (&-> $B $A)) ",") (: (Ty $G (&htpy (&circ $f $g) $id)) ",")
                   (Mtext "和") (Ty $H (&htpy (&circ $g $f) $id))))
      "的映射" (Ty $f (&-> $A $B)) ", 我们可以把同伦" $G "改进为一个新的同伦"
      (Ty $G^ (&htpy (&circ $f $g) $id)) ", 使得有一个进一步的同伦"
      (MB (&htpy (&wh $f $H) (&wh $G^ $f)) "."))
   (P "注意, 这种情形类似于" (Ref "e-10.2.3") "的证明中的情形, 在那里我们改进了收缩"
      $C ", 使它满足" (&= (app $C $c) $refl) ". 额外的相干性"
      (&htpy (&wh $f $H) (&wh $G^ $f)) "随后被用于证明等价的纤维是可缩的.")
   ((Definition #:id "e-10.4.3")
    "设" (Ty (&cm $f $g) (&-> $A $B)) "是函数, 并考虑" (Ty $H (&htpy $f $g)) "以及" $A
    "中的" (Ty $p (&= $x $y)) ". 我们定义identification"
    (MB (Ty (appl $nat-htpy $H $p)
            (&= (&cdot (Ap $f $p) (app $H $y)) (&cdot (app $H $x) (Ap $g $p)))))
    "{译注: 原文此处写作" (&:= (appl $nat-htpy $H $p)
                              (&= (&cdot (Ap $f $p) (app $H $y)) (&cdot (app $H $x) (Ap $g $p))))
    ", 按上下文应为类型标注" $: ".} "
    "它见证了正方形"
    (IdSquare (app $f $x) (app $g $x) (app $f $y) (app $g $y)
              (app $H $x) (Ap $f $p) (Ap $g $p) (app $H $y)
              #:x0 80 #:dx 120 #:w 30 #:lw 60 #:tw 80)
    "是交换的. 这个正方形也被称为同伦" $H "在" $p "处的" (B "自然性方块") ".")
   ((Construction)
    "通过对" $p "做路径归纳, 只需构造一个identification"
    (MB (&= (&cdot (Ap $f (Refl $x)) (app $H $x)) (&cdot (app $H $x) (Ap $g (Refl $x)))) ".")
    "由于" (&jeq (Ap $f (Refl $x)) (Refl (app $f $x))) "且"
    (&jeq (Ap $g (Refl $x)) (Refl (app $g $x))) ", 并且由于"
    (&jeq (&cdot (Refl (app $f $x)) (app $H $x)) (app $H $x)) ", 我们看到路径"
    (Inv (app $right-unit (app $H $x))) "具有所断言的类型.")
   ((Definition #:id "e-10.4.4")
    "考虑" (Ty $f (&-> $A $A)) "和" (Ty $H (&htpy $f $id_A)) ". 对于任意" (Ty $x $A)
    ", 我们构造一个identification " (&= (app $H (app $f $x)) (Ap $f (app $H $x))) ".")
   ((Construction)
    "根据同伦关于identification的自然性, 正方形"
    (IdSquare (app (Fx $f $f) $x) (app $f $x) (app $f $x) $x
              (app $H (app $f $x)) (Ap $f (app $H $x)) (app $H $x) (app $H $x)
              #:x0 100 #:dx 130 #:w 34 #:lw 90 #:tw 80)
    "交换. 这就给出了所需的identification " (&= (app $H (app $f $x)) (Ap $f (app $H $x))) ".")
   ((Lemma #:id "e-10.4.5")
    "设" (Ty $f (&-> $A $B)) "是一个配备了逆的映射, 即考虑"
    (MB (Lines (Ty $g (&-> $B $A))
               (Ty $G (&htpy (&circ $f $g) $id))
               (Ty $H (&htpy (&circ $g $f) $id))))
    "那么有一个同伦" (Ty $G^ (&htpy (&circ $f $g) $id)) ", 它配备了一个进一步的同伦"
    (MB (Ty $K (&htpy (&wh $f $H) (&wh $G^ $f))) ".")
    "因此我们得到一个映射" (&-> (app $has-inverse $f) (app $is-coh-invertible $f)) ".")
   ((proof)
    "对于每个" (Ty $y $B) ", 我们把identification " (app $G^ $y) "构造为连接"
    (MB (Chain (app (Fx $f $g) $y)
               (Inv (app $G (app (Fx $f $g) $y)))
               (app (Fx $f $g $f $g) $y)
               (Ap $f (app $H (app $g $y)))
               (app (Fx $f $g) $y)
               (app $G $y)
               $y))
    "为了构造一个同伦" (&htpy (&wh $f $H) (&wh $G^ $f)) ", 只需证明对于每个" (Ty $x $A)
    ", 正方形"
    (IdSquare (app (Fx $f $g $f $g $f) $x) (app (Fx $f $g $f) $x)
              (app (Fx $f $g $f) $x) (app $f $x)
              (app $G (app (Fx $f $g $f) $x)) (Ap $f (app $H (app (Fx $g $f) $x)))
              (Ap $f (app $H $x)) (app $G (app $f $x))
              #:x0 130 #:dx 200 #:w 64 #:lw 110 #:tw 100)
    "交换. 回忆在" (Ref "e-10.4.4") "中我们有"
    (&= (app $H (app (Fx $g $f) $x)) (Ap (Fx $g $f) (app $H $x)))
    ". 利用这个identification, 我们看到只需证明正方形"
    (IdSquare (app (Fx $f $g $f $g $f) $x) (app (Fx $f $g $f) $x)
              (app (Fx $f $g $f) $x) (app $f $x)
              (app (@ (&wh $G $f)) (app (Fx $g $f) $x)) (Ap (Fx $f $g $f) (app $H $x))
              (Ap $f (app $H $x)) (app (@ (&wh $G $f)) $x)
              #:x0 130 #:dx 200 #:w 64 #:lw 110 #:tw 100)
    "交换. 现在我们注意到, 这恰好是同伦" (Ty (&wh $G $f) (&htpy (Fx $f $g $f) $f))
    "的一个自然性方块, 它根据" (Ref "e-10.4.3") "交换.")
   (P "现在我们把这些部分组合起来, 得出任何等价都有可缩的纤维.")
   ((Theorem #:id "e-10.4.6")
    "任何等价都是可缩映射.")
   ((proof)
    "我们在" (Ref "e-10.4.2") "中看到, 任何相干可逆映射都是可缩映射. 此外, 根据"
    (Ref "e-9.2.7") ", 任何等价都具有可逆映射的结构, 而根据" (Ref "e-10.4.5")
    ", 任何可逆映射都是相干可逆的.")
   (P "下面的推论与" (Ref "e-10.1.4") "非常相似, 后者断言类型"
      (Sigma (Ty $x $A) (&= $a $x)) "是可缩的. 然而, 我们尚未确立等价"
      (&simeq (@ (&= $a $x)) (@ (&= $x $a)))
      "诱导全空间上的等价. 不过, 利用等价是可缩映射这一事实, 我们可以给出一个直接的证明.")
   ((Corollary #:id "e-10.4.7")
    "设" $A "是一个类型, 并设" (Ty $a $A) ". 那么类型"
    (MB (Sigma (Ty $x $A) (&= $x $a)))
    "是可缩的.")
   ((proof)
    "根据" (Ref "e-9.2.3") ", 恒等函数是一个等价. 因此, 根据" (Ref "e-10.4.6")
    ", 恒等函数的纤维是可缩的. 注意, " (Sigma (Ty $x $A) (&= $x $a)) "恰好是"
    $id_A "在" (Ty $a $A) "处的纤维.")
   (H3 "习题")
   ((Ex "10.1")
    "证明如果" $A "是可缩的, 那么对于任意" (Ty (&cm $x $y) $A) ", 相等类型"
    (&= $x $y) "也是可缩的.")
   ((Ex "10.2")
    "假设" $A "是" $B "的一个收缩核. 证明"
    (MB (&-> (app $is-contr $B) (app $is-contr $A)) "."))
   ((Ex "10.3")
    (Enum "a"
          (Li "证明对于任意类型" $A ", 映射" (Ty (_ $const $star) (&-> $A $unit))
              "是一个等价当且仅当" $A "是可缩的.")
          (Li "应用" (ExRef "9.4") "证明对于任意映射" (Ty $f (&-> $A $B))
              ", 如果三个断言"
              (Enum "i"
                    (Li $A "是可缩的")
                    (Li $B "是可缩的")
                    (Li $f "是一个等价"))
              "中的任意两个成立, 那么第三个也成立.")))
   ((Ex "10.4")
    "证明对于所有" (&!= $k $1) ", " (_ $Fin $k) "都不是可缩的.")
   ((Ex "10.5")
    "证明对于任意两个类型" $A "和" $B ", 以下各条等价:"
    (Enum "i"
          (Li $A "和" $B "都是可缩的.")
          (Li "类型" (&c* $A $B) "是可缩的.")))
   ((Ex "10.6")
    "设" $A "是一个可缩类型, 其收缩中心为" (Ty $a $A) ". 此外, 设" $B "是" $A
    "上的一个类型族. 证明映射"
    (MB (Ty (&\|-> $y (tu0 $a $y)) (&-> (app $B $a) $SigmaB)))
    "是一个等价.")
   ((Ex "10.7")
    "设" $B "是" $A "上的一个类型族, 并考虑投影映射"
    (MB (Ty $pr_1 (&-> (pare $SigmaB) $A)) ".")
    (Enum "a"
          (Li "证明对于任意" (Ty $a $A) ", 映射"
              (MB (Ty (Lam (tu0 (tu0 $x $y) $p) (TrP $p $y))
                      (&-> (Fib $pr_1 $a) (app $B $a))))
              "是一个等价.")
          (Li "证明以下各条等价:"
              (Enum "i"
                    (Li "投影映射" $pr_1 "是一个等价.")
                    (Li "对每个" (Ty $x $A) ", 类型" (app $B $x) "是可缩的.")))
          (Li "考虑一个依赖函数" (Ty $b $PiB) ". 证明以下各条等价:"
              (Enum "i"
                    (Li "映射"
                        (MB (Ty (Lam $x (tu0 $x (app $b $x))) (&-> $A $SigmaB)))
                        "是一个等价.")
                    (Li "对每个" (Ty $x $A) ", 类型" (app $B $x) "是可缩的.")))))
   ((Ex "10.8")
    "对于任意映射" (Ty $f (&-> $A $B)) ", 构造一个等价"
    (Ty $e (&simeq $A (Sigma (Ty $y $B) (Fib $f $y)))) "和一个同伦"
    (Ty $H (&htpy $f (&circ $pr_1 $e))) ", 它见证了三角形"
    (Triangle $A (Sigma (Ty $y $B) (Fib $f $y)) $B $e $f $pr_1 #:wb 90 #:dx 80)
    "交换. 投影" (Ty $pr_1 (&-> (pare (Sigma (Ty $y $B) (Fib $f $y))) $B))
    "有时也被称为" $f "的" (B "纤维化替换")
    ", 因为在类型论的同伦解释中, 第一投影映射是纤维化.")
   ))
