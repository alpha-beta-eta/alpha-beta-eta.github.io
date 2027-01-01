#lang racket
(provide planner_p11)
(require "planner_defs.rkt")
;figures: coordinates are taken from the page images, then shifted by (dx, dy)
(define (Shift dx dy . svg*)
  `(g ((transform ,(format "translate(~a ~a)" dx dy))) . ,svg*))
(define (:poly #:close? [close? #f] . p*)
  (:path (string-append
          "M " (string-join (map (lambda (p) (format "~a ~a" (car p) (cadr p))) p*) " L ")
          (if close? " Z" ""))))
(define (:num x y n)
  (:math x y #:w 30 (Mn (number->string n))))
;a row of cubes whose top faces are numbered from n; (x, y) is the top left corner of the first front face
(define (:stick x y n k)
  (define w 84)
  (define h 80)
  (define d 58)
  (define x1 (+ x (* k w)))
  `(g ()
      ,(:rect x y (* k w) h)
      ,(:poly (list x y) (list (+ x d) (- y d)) (list (+ x1 d) (- y d))
              (list (+ x1 d) (+ y (- h d))) (list x1 (+ y h)))
      ,(:seg x1 y (+ x1 d) (- y d))
      ,@(append*
         (for/list ((i (in-range 1 k)))
           (define xi (+ x (* i w)))
           (list (:seg xi y xi (+ y h))
                 (:seg xi y (+ xi d) (- y d)))))
      ,@(for/list ((i (in-range k)))
          (:num (+ x (* i w) 70) (- y 29) (+ n i)))))
(define (:codes x y . str*)
  `(g () ,@(for/list ((s str*) (i (in-naturals)))
             (:code x (+ y (* i 20)) s))))
;n short strokes across the segment p--q at the ratio t
(define (:ticks p q t n)
  (match-define (list x1 y1) p)
  (match-define (list x2 y2) q)
  (define l (sqrt (+ (sqr (- x2 x1)) (sqr (- y2 y1)))))
  (define ux (/ (- x2 x1) l))
  (define uy (/ (- y2 y1) l))
  `(g ()
      ,@(for/list ((i n))
          (define s (+ (* t l) (* 6 (- i (/ (- n 1) 2)))))
          (define x (+ x1 (* s ux)))
          (define y (+ y1 (* s uy)))
          (:seg (r1 (- x (* 9 uy))) (r1 (+ y (* 9 ux)))
                (r1 (+ x (* 9 uy))) (r1 (- y (* 9 ux)))))))
(define (r1 x) (/ (round (* 10.0 x)) 10.0))
;n radial strokes across an arc with the given centre and radius; the angle a is in degrees
(define (:radial c r a n)
  (match-define (list x y) c)
  `(g ()
      ,@(for/list ((i n))
          (define b (* (/ pi 180) (+ a (* 7 (- i (/ (- n 1) 2))))))
          (:seg (r1 (+ x (* (- r 8) (cos b)))) (r1 (- y (* (- r 8) (sin b))))
                (r1 (+ x (* (+ r 8) (cos b)))) (r1 (- y (* (+ r 8) (sin b))))))))
(define (Pn x n) (_ x (Mn (number->string n))))
(define (Item str . html*)
  (apply Li (C str) html*))
(define $angle (Mo "&ang;" #:attr* '((lspace "0") (rspace "0"))))
(define planner_p11
  (list
   (Ch "6" "再论PLANNER")
   (Sec "6.1" "PLANNER的例子")
   (SSec "6.1.1" "伦敦桥")
   (P "大多数时候我们根据陈述的理由来决定要擦除哪些陈述. 如果我们擦除陈述" $a ", 而陈述" $b "依赖于陈述" $a
      ", 因为" $a "是" $b "的理由的一部分, 那么我们大概就想要擦除陈述" $b ". 有时决定是根据其他标准做出的. "
      "例如, 设想我们小心地从一摞砖块中抽走最底下的砖块. 我们将假定每块砖块都是单位长度. 陈述"
      (C "[at |brick| |place| |height|]") "将被定义为意指砖块" (C "|brick|") "在地点" (C "|place|")
      "处, 高度为" (C "|height|") ". 设我们有以下定理:")
   (Cb "
[at brick1 here 0]
[at brick2 here 1]
[at brick3 here 2]

<define london's-bridge
  <erasing
    [[<brick> brick other-brick]
     [<place> place]
     [<integer> height]]
    [at _brick _place _height]
    <erase
      [at _other-brick .place <add1 .height>]
      [¬use¬ <?>]>
    ;\"erase the fact that there is another brick
      in the place above brick\"
    <assert [at .other-brick .place .height]>
    ;\"assert that it is where
      brick used to be\">>
")
   (P "因而在" (C "<erase [at brick1 here 0]>") "之后, 我们将有" (C "[at brick2 here 0]") "和"
      (C "[at brick3 here 1]") ". 塔中上面的砖块全都下落了一层. 以上例子来自S. Papert提出的一个建议.")
   (SSec "6.1.2" "类比")
   (SSec "6.1.2.1" "简单类比")
   (P "我们的下一个例子说明了PLANNER所使用的模式导向的演绎系统与" $omega "阶量词演算相比的有用之处. "
      "我们感兴趣的是诸如Tom Evans所探索的那种简单类比. 给定对象" (C "a1") "与对象" (C "a2") "有某种关系, 并且对象"
      (C "c1") "与对象" (C "c2") "有同样的关系, 问题是要推断出" (C "a1") "类比于" (C "c1")
      ". 我们在定理" (C "pair") "中使用谓词" (C "test-analogous")
      "来记录我们认为两个对象可能是类似的, 并且我们想要对此加以检查. 设我们给予PLANNER以下定理:")
   (Cb "
[inside a1 a2]
[inside c1 c2]
[a-object a1]
[a-object a2]
[c-object c1]
[c-object c2]

<define pair
  <consequent pair
    [[<object> a c]
     [<functor> predicate]
     [{?} argsa1 argsa2 argsc1 argsc2]]
    [analogous ?a ?c ?predicate]
    <unique>
    ;\"the current goal must be unique\"
    <cond
      [<current? [test-analogous ?a ?c]>
       ;\"if a and c are test-analogous then
         we are done\"
       <.pair done>
       ;\"exit .pair with done\"]>
    <current [a-object ?a]>
    <current [c-object ?c]>
    ;\"find an a-object and a c-object\"
    <assert [test-analogous .a .c ?predicate]>
    <current [?predicate !_argsa1 .a !_argsa2]>
    <current [.predicate !_argsc1 .c !_argsc2]>
    ;\"find a predicate in which both a and
      c are arguments\"
    <cond
      [<is? <non []> .argsa1>
       <goal [corresponding-analogous
              .argsa1
              .argsc1
              .predicate]>]>
    <cond
      [<is? <non []> .argsa2>
       <goal [corresponding-analogous
              .argsa2
              .argsc2
              .predicate]>]>
    ;\"show that the other arguments are analogous\"
    <assert [analogous .a .c .predicate]>>>

<define chop-off-another
  <consequent
    [[<object> a c]
     [{?} aa cc]
     [<functor <?> <?>> predicate]]
    [corresponding-analogous [?a ??aa] [?c ??cc] ?predicate]
    <cond
      [<current? [test-analogous ?a ?c ?predicate]>
       ;\"if a and c are currently test-analogous then
         we only have to look at
         the rest of the elements\"]
      [¬\"else\"
       <current [analogous ?a ?c ?predicate]>]>
    <cond
      [<is? <non []> .aa>
       <current [corresponding-analogous
                 ?aa
                 ?cc
                 ?predicate]>]>>>
")
   (P "{译注: " (C "chop-off-another") "的声明在原文中写作" (C "[<object> a b]") "和" (C "[{?} aa bb]")
      ", 而定理中实际使用的标识符是" (C* "a" "c" "aa") "和" (C "cc") ", 应为笔误.}")
   (P "因而如果我们要求PLANNER求值" (C "<goal [analogous a1 ?x inside]>") ", 那么" (C "x") "将会按照以下行动记录被绑定到"
      (C "c1") ":")
   (Cb "
<goal [analogous a1 ?x inside]>
  enter pair
  a gets the value a1
  c gets the value ?x
  predicate gets the value inside
  <unique>
    <current [test-analogous a1 ?c inside]>
    FAIL
  <current [a-object a1]>
  <current [c-object ?c]>
node 1
  c gets the value c2
x gets the value c2
  <temporary [test-analogous a1 c2 inside]>
  <current [inside a1 a2]>
  <current [inside c1 c2]>
  <goal [corresponding-analogous [a2] [] inside]>
    enter chop-off-another
    FAIL
  FAIL
node 1; note that this node appears above
  c gets the value c1
x gets the value c1
  <temporary [test-analogous a1 c1 inside]>
  <current [inside c1 c2]>
  <goal [corresponding-analogous [a2] [c2] inside]>
    enter chop-off-another
    a gets the value a2
    c gets the value c2
      <current [test-analogous a2 c2 inside]>
      FAIL
    <current [analogous a2 c2]>
      enter pair
      a gets the value a2
      c gets the value c2
      <unique>
        <current [test-analogous a2 c2 inside]>
        FAIL
      <current [a-object a2]>
      <current [c-object c2]>
      <temporary [test-analogous a2 c2 inside]>
      <current [inside a1 a2]>
      <current [inside c1 c2]>
      <goal [corresponding-analogous [a1] [c1] inside]>
        enter chop-off-another
        a gets the value a1
        c gets the value c1
        <current [test-analogous a1 c1]>
        succeed
")
   (P "{译注: 最后一个" (C "corresponding-analogous") "在原文中拼作" (C "correspoinding-analogous") ", 应为笔误.}")
   (P "在执行求值的过程中, 以下额外的事实将会得到确立: " (C "[analogous a1 c1 inside]") "和"
      (C "[analogous a2 c2 inside]") ". 读者或许会觉得尝试用一阶量词演算来表述以上问题是件有趣的事.")
   (SSec "6.1.2.2" "结构类比")
   (P "寻找类似的证明和方法的过程在定理证明中扮演着一个非常重要的角色. "
      "例如, 半群中单位元的唯一性的证明和逆元的唯一性的证明是紧密相关的. 定义如下:")
   (Cb "
[equivalent [identity e] [equal [* a e] [* e a] a]]
[implies
  [identity e]
  [equivalent [inverse b1 b] [equal [* b1 b] [* b b1] e]]]
")
   (P "如果" (C "e") "和" (C "e'") "是单位元, 那么我们有" (C "[equal e [* e e'] e']") ". 如果" (C "a1") "和"
      (C "a1'") "是" (C "a") "的逆元, 那么我们有" (C "[equal a1 [* a1' a a1] a1']")
      ". {译注: 原文此处最后一项写作" (C "a1") ", 应为笔误.} 这一类比的一般形式是" (C "[equal w _string w']") ", 其中"
      (C ".string") "代数地化简为" (C "w") "和" (C "w'")
      ". 在许多情形下, 类比是通过构造找到的. 也就是说, 问题求解器四处寻找或许能够用类似的技术解决的问题. "
      "换言之, 我们将有一种求解方法, 它在寻找一个它能够解决的问题! 既然我们已经找到了一种用来证明各种各样的元素唯一的技术, "
      "就让我们四处寻找一个我们的技术可以应用的类似问题. 我们发现半群中的零元定义如下:")
   (Cb "[equivalent [zero z] [equal [* a z] [* z a] z]]")
   (P "设" (C "z") "和" (C "z'") "是零元, 我们发现" (C "[equal z [* z z'] z']")
      ". 有效地使用类比来求解问题的一个主要问题在于, 决定何时以及在何种细节层次上尝试类比是非常困难的. "
      "另一个问题是, 类比常常只在一个相当抽象的层次上成立, 绝不能把它推得太远. 考虑以下两个算法:")
   (Cb "
<define number-of-atoms
  [function [x]
    <cond
      [<empty? .x>
       0]
      [<is? !=atom .x>
       1]
      [¬\"else\"
       <+ <number-of-atoms <1 .x>>
          <number-of-atoms <rest .x>>>]>]>

<define list-of-atoms
  [function [x]
    <cond
      [<empty? .x>
       []]
      [<is? !=atom .x>
       [.x]]
      [¬\"else\"
       <append <list-of-atoms <1 .x>>
               <list-of-atoms <rest .x>>>]>]>
")
   (P "函数" (C "number-of-atoms") "和" (C "list-of-atoms")
      "是精确地类似的. 在大多数情形下, 两个函数远不会如此相似. 其中一个的想法只有极少数会用在另一个之中. "
      "结构类比也可以通过过程抽象来构造 (见" (SecRef "7") "). Bledsoe提出, 类似的证明的又一个例子可在Schwartz不等式中找到:")
   (Cb "
<nondecreasing
  <expt
    <+ <* <x 1> <y 1>>
       <* <x 2> <y 2>>>
    2>
  <*
    <+ <expt <x 1> 2>
       <¬ <x 2> 2>>
    <+ <¬ <y 1> 2>
       <¬ <y 2> 2>>>>

<nondecreasing
  <expt
    <sigma
      1
      n
      <function [i]
        <expt <* <x .i> <y .i>> 2>>>
    2>
  <*
    <sigma
      1
      n
      <function [i]
        <expt <x .i> 2>>>
    <sigma
      1
      n
      <function [i]
        <expt <y .i> 2>>>>>

<nondecreasing
  <expt <integral <* x y>> 2>
  <*
    <integral <expt f 2>>
    <integral <¬ g 2>>>>
")
   (P "{译注: 第二个式子的开头在原文中拼作" (C "nodecreasing") ". 其中第一个和式的被加项按照Schwartz不等式应该是"
      (C "<* <x .i> <y .i>>") ", 不应再取平方; 第三个式子中的" (C* "x" "y") "与" (C* "f" "g") "应该是相同的函数. 这两处保持原样.}")
   (SSec "6.1.3" "数学归纳")
   (P "我们可以用以下方式来表述整数上的数学归纳原理:")
   (Cb "
<define induction
  <consequent [p]
    [for-all _p]
    <temprog [[n <arbitrary <integer>>]]
      <goal !'<.p 0>>
      <assert !'<.p .n>>
      <goal !'<.p !'<+ .n 1>>>>
    <assert [for-all .p]>>>
")
   (P "如果给定了事实" (C "[= <+ 0 0> 0]") "和")
   (Cb "
<clause [x y]
  [= <+ ?y <+ ?x 1>>
     <+ <+ ?y ?x> 1>]>
")
   (P "那么我们就能够确立")
   (Cb "[for-all <function [n] [= <+ 0 ?n> ?n]>]")
   (P "以下定理将对S表达式进行归纳:")
   (Cb "
<define expr-induction
  <consequent
    [p]
    [for-all _p]
    <temprog
      [[a <arbitrary <atom>>]]
      <goal !'<.p .a>>>
    <temprog
      [[car <arbitrary <expr>>]
       [cdr <arbitrary <expr>>]]
      <assert !'<.p .car>>
      <assert !'<.p .cdr>>
      <goal !'<.p !'<cons .car .cdr>>>>
    <assert [for-all .p]>>>
")
   (P "{译注: 第一个" (C "arbitrary") "在原文中拼作" (C "arbitary") ", 应为笔误.}")
   (P "我们想要尝试不用存在量词. 我们可以将其消去, 在断言中代之以Skolem函数, 在目标中代之以PLANNER标识符. "
      "寻找归纳证明的问题在形式上等同于用" (Q "罐装循环") "来综合程序的问题. 过程抽象的过程 (这在"
      (SecRef "7") "中解释) 有一个类似物, 即" (Q "归纳抽象") " (从不用归纳而完整写出的示例证明中找到归纳证明).")
   (SSec "6.1.4" "描述")
   (SSec "6.1.4.1" "结构描述")
   (P "PLANNER可以用来从部分的或者纲要性的描述中找到对象. 陈述" (C "[perpendicular [line _a _b] [line _c _d]]")
      "将被定义为意指直线" (C "[line .a .b]") "和" (C "[line .c .d]") "是垂直的. MATCHLESS函数" (C "<ASSIGNED? arg>")
      "测试标识符" (C "arg") "是否有值. 我们将采用这样的约定, 即" (C "[glued a b]") "意指砖块" (C "a") "和" (C "b")
      "粘在一起, 而" (C "[orthogonal [line |a| |b|] [line |c| |d|]]") "意指砖块" (C "|a|") "和" (C "|b|")
      "的中心之间的连线正交于砖块" (C "|c|") "和" (C "|d|")
      "的中心之间的连线. 一个三角块 (three-corner) 定义为三块砖块连接在一起的组合, 其中有两块彼此处于对角位置. "
      "图1展示了一个三角块. 换言之, 以下是三角块的一个描述:")
   (Cb "
<define find-three-corner
  <consequent
    [[<brick> a b c]]
    [three-corner ?a ?b ?c]
    <goal [glued ?a ?b]>
    <prog again []
      <goal [glued .a <all <non .b> ?c>]>
      <goal [orthogonal [line .a .b] [line .a .c]]>
      <cond
        [<or?
           &<goal [glued .a <all <non .b> <non .c>>]>
           &<goal [glued .b <non .a>]>
           &<goal [glued .c <non .a>]>>
         <fail <> again>]>>>>
")
   (Fig
    (diagram
     440 920
     (Shift
      -260 -145
      (:poly #:close? #t '(323 277) '(407 277) '(407 357) '(323 357))
      (:poly '(323 277) '(443 158) '(609 158) '(609 240) '(550 298) '(467 298) '(407 357))
      (:seg 407 277 526 158)
      (:seg 383 218 550 218)
      (:seg 467 218 467 298)
      (:seg 550 218 550 298)
      (:seg 550 218 609 158)
      (:num 395 249 1)
      (:num 452 190 2)
      (:num 537 189 3))
     (:label 20 236 "一个三角块:" #:anchor "start")
     (:codes 120 258 "[cube 1]" "[cube 2]" "[cube 3]")
     (:codes 240 258 "[glued 1 2]" "[glued 2 3]")
     (:stick 12 408 4 4)
     (:label 20 512 "一根棍子:" #:anchor "start")
     (:codes 120 534 "[cube 4]" "[cube 5]" "[cube 6]" "[cube 7]")
     (:codes 240 534 "[glued 4 5]" "[glued 5 6]" "[glued 6 7]")
     (:stick 50 708 8 3)
     (:label 20 812 "另一根棍子:" #:anchor "start")
     (:codes 120 834 "[cube 8]" "[cube 9]" "[cube 10]")
     (:codes 240 834 "[glued 8 9]" "[glued 9 10]"))
    "图1")
   (P "这一描述可以以显然的方式用来寻找三角块. 陈述" (C "[stick _a _b]") "定义为意指" (C ".a") "和" (C ".b")
      "是一列砖块的两端的砖块, 而" (C "[between _a _b _c]") "定义为意指砖块" (C ".b") "在砖块" (C ".a") "和" (C ".c")
      "之间. 棍子 (stick) 的例子展示在图1中.")
   (Cb "
<define find-stick
  <consequent
    [[<brick> a b] [!=fix n]]
    [stick ?a ?b _n]
    <current [brick ?a]>
    <current [brick ?b]>
    <goal [stick-segment .a .b <- .n 2>]>
    <assert [stick .a .b .n]>>>

<define find-stick-segment
  <consequent find
    [[<brick> x y w] [!=fix n]]
    [stick-segment ?x ?y _n]
    <cond
      [<is? <neg> .n>
       <fail>]
      [&<goal [glued ?w ?x]>
       <goal [orthogonal
              [line .x .w]
              [line .x ?y]]>
       <fail>]
      [&<goal [glued ?x ?y]>
       <cond
         [<and?
            <goal [glued ?w ?y]>
            <goal [orthogonal
                   [line .y .w]
                   [line .y .x]]>>
          <fail>]>
       <.find t>
       ;\"exit .find with t\"]>
    <goal [glued ?w .x]>
    <goal [between .x .w .y]>
    <goal
      [stick-segment .w .y <- .n 1>]
      [¬use¬ find-stick-segment <?>]>>>
")
   (SSec "6.1.4.2" "构造描述的实例")
   (P "给定一个结构 (例如一根棍子) 的描述, 我们希望能够导出建造该结构的一般方法. "
      "从描述导出这种一般构造方法的问题是非常困难的. 在这个情形下, 我们可以使用函数" (C "<GLUE face1 face2>") " (它将"
      (C "face1") "的值粘到" (C "face2") "的值上) 和产生一块新砖块的函数" (C "new-brick") "来构造一根长度为" (C "n")
      "而两端为" (C "x") "和" (C "y") "的棍子.")
   (Cb "
<define make-stick
  <consequent make
    [[<brick> x y w] [!=fix n]]
    [make-stick _x _y _n]
    <cond
      [<is? <less 3> .n>
       <glue [bottom .x] [top .y]>
       <.make t>
       ;\"exit .make with t\"]>
    <is _w <new-brick>>
    <glue [bottom .x] [top .w]>
    <goal [make-stick _w _y <- .n 1>]>>>
")
   (SSec "6.1.4.3" "场景的描述")
   (P "S. Papert提出, 定理证明的技术或许可以应用于分析三维砖块的二维投影的问题. 在本节中我们将给出该问题的一个形式定义. "
      "Adolpho Guzman开发了一个尝试求解这种问题的程序 (叫做SEE). "
      "许多人求解这种问题的办法是在头脑中构造一个符号性的三维场景, 它在光学上投影回给定的二维输入. "
      "我们将砖块定义为三维空间中一个连通的不透明开区域, 它由有限数目的平面所围成, 并且如果两个平面相交, 那么它们必须是正交的. "
      "此外, 砖块的补集也要求是连通的. 因而砖块允许有孔洞. 一个三维场景是砖块的一种布置, 其中没有两块砖块相交. "
      "一个二维场景是平面上一集直线. 一个二维投影是一个三维场景到一个平面上的光学投影. 对于一个关于三维场景的陈述" $p
      "和一个二维场景" $r ", 如果对于所有投影到" $r "的三维场景" $t ", " $p "对于" $t "都为真, 我们就说" $p "对于" $r
      "是有效的. 对于一个二维场景" (Pn $r 0) "和一个语言" $l ", 如果" (Pn $r 0) "是两个三维场景" (Pn $t 1) "和" (Pn $t 2)
      "的投影, 而" $l "中存在一个句子" (Pn $p 0) "在" (Pn $t 1) "中为真而在" (Pn $t 2) "中为假, 我们就说" (Pn $r 0) "对于" $l
      "是有歧义的. 有若干原始谓词应该被包括在用于场景分析的语言之中:")
   (Ul
    (Item "[parallel x y]" "意指" (C "x") "和" (C "y") "是平行的.")
    (Item "[coplanar x y]" "意指" (C "x") "和" (C "y") "是共面的.")
    (Item "[normal plane1 directed-linesegment]" "意指" (C "plane1") "的法线沿" (C "directed-linesegment") "的方向.")
    (Item "[restricted plane1 pt1 pt2 pt3]" "意指" (C "plane1") "的法线被限制在角" (C "pt1 pt2 pt3") "之内.")
    (Item "[same-brick region1 region2]" "意指" (C "region1") "和" (C "region2") "是同一块砖块的部分.")
    (Item "[adjacent region1 region2]" "意指" (C "region1") "和" (C "region2") "是同一块砖块的以直角相交的区域.")
    (Item "[convex region1 region2]" "意指" (C "region1") "和" (C "region2")
          "是同一块砖块的以直角相交而构成一个凸体的区域.")
    (Item "[concave region1 region2]" "意指" (C "region1") "和" (C "region2")
          "是同一块砖块的以直角相交而构成一个凹体的区域.")
    (Item "[element x y]" "意指" (C "x") "是" (C "y") "的一个元素.")
    (Item "[in-front-of brick1 brick2]" "意指" (C "brick1") "在" (C "brick2") "的前面.")
    (Item "[resting-on brick1 brick2]" "意指" (C "brick1") "搁在" (C "brick2") "上.")
    (Item "[on-top-of brick1 brick2]" "意指" (C "brick1") "在" (C "brick2") "的顶上.")
    (Item "[subset x y]" "意指" (C "x") "是" (C "y") "的一个子集.")
    (Item "[coordinates point1 coord1]" "意指" (C "point1") "具有三维坐标" (C "coord1") "."))
   (P "以下关于例1的陈述是有效的, 这可以通过考虑各平面的法线可能的位置, 并推导后果直至发现矛盾来看出.")
   (Cb "
[normal a [direction 7 13]]
[normal b [direction 12 13]]
[convex a b]
[convex a c]
[convex b c]
[normal c [direction 10 13]]
[normal d [direction 7 4]]
[normal e [direction 2 4]]
[convex d e]
[normal f [direction 3 4]]
[convex d f]
[convex e f]
[normal h [direction 16 18]]
[normal g [direction 15 16]]
[convex g h]
")
   (Fig
    (diagram
     460 345
     (Shift
      -222 -180
      (:poly '(330 354) '(251 458) '(282 498) '(567 498) '(654 395) '(622 354) '(560 354))
      (:seg 330 354 431 354)
      (:seg 330 354 358 395)
      (:seg 282 498 358 395)
      (:seg 358 395 654 395)
      (:seg 433 498 505 395)
      (:poly '(466 395) '(384 294) '(442 208) '(494 208) '(590 304) '(535 395))
      (:poly '(442 208) '(525 303) '(590 304))
      (:seg 525 303 466 395)
      (:seg 519 284 531 262 #:arrow? #t)
      (:seg 489 316 458 316 #:arrow? #t)
      (:seg 521 334 538 355 #:arrow? #t)
      (:seg 335 407 307 407 #:arrow? #t)
      (:seg 373 388 388 365 #:arrow? #t)
      (:seg 400 430 416 451 #:arrow? #t)
      (:seg 611 388 625 371 #:arrow? #t)
      (:seg 602 400 616 418 #:arrow? #t)
      (:math 510 255 #:w 24 $A)
      (:math 445 317 #:w 24 $B)
      (:math 524 362 #:w 24 $C)
      (:math 310 422 #:w 24 $D)
      (:math 398 379 #:w 24 $E)
      (:math 392 448 #:w 24 $F)
      (:math 558 440 #:w 24 $G)
      (:math 600 379 #:w 24 $H)
      (:num 239 462 1)
      (:num 276 511 2)
      (:num 326 343 3)
      (:num 365 408 4)
      (:num 432 511 5)
      (:num 511 408 6)
      (:num 465 408 7)
      (:num 426 367 8)
      (:num 374 295 9)
      (:num 442 196 10)
      (:num 498 196 11)
      (:num 606 306 12)
      (:num 536 290 13)
      (:num 583 342 14)
      (:num 627 342 15)
      (:num 668 396 16)
      (:num 541 408 17)
      (:num 570 511 18)))
    "例1")
   (Fig
    (diagram
     380 245
     (Shift
      -247 -645
      (:poly #:close? #t '(295 733) '(265 823) '(322 878) '(352 788))
      (:poly '(295 733) '(387 733) '(408 789) '(500 877))
      (:seg 352 788 408 789)
      (:poly '(322 878) '(572 878) '(608 786) '(563 730) '(522 730))
      (:poly #:close? #t '(387 733) '(424 657) '(522 730) '(489 808))
      (:seg 489 808 500 877)
      (:poly '(522 730) '(537 786) '(500 877))
      (:seg 537 786 608 786)
      (:seg 337 798 312 798 #:arrow? #t)
      (:seg 366 821 385 838 #:arrow? #t)
      (:seg 372 777 379 752 #:arrow? #t)
      (:seg 480 748 477 722 #:arrow? #t)
      (:seg 463 800 457 820 #:arrow? #t)
      (:seg 500 803 517 817 #:arrow? #t)
      (:seg 566 780 574 760 #:arrow? #t)
      (:seg 569 795 585 814 #:arrow? #t)
      (:math 308 818 #:w 24 $A)
      (:math 402 840 #:w 24 $B)
      (:math 356 760 #:w 24 $C)
      (:math 444 795 #:w 24 $D)
      (:math 455 730 #:w 24 $E)
      (:math 515 790 #:w 24 $F)
      (:math 554 765 #:w 24 $G)
      (:math 551 833 #:w 24 $H)))
    "例2 {译注: 原图没有标出顶点的编号, 而下文关于例2的陈述用到了这些编号.}")
   (P "以下关于例1的陈述是可满足的:")
   (Cb "
[and
  [resting-on [brick a b c] [brick e f d]]
  [resting-on [brick a b c] [brick g h]]]
")
   (P "以下关于例2的陈述是有效的:")
   (Cb "
[convex a c]
[convex a b]
[convex b c]
[normal a [direction 12 14]]
[normal c [direction 3 14]]
[convex g h]
[normal g [direction 5 6]]
[normal h [direction 8 6]]
[not [adjacent c d]]
[not [adjacent b d]]
[convex d e]
[convex e f]
[convex d f]
[normal e [direction 4 13]]
[normal d [direction 9 13]]
[normal f [direction 11 13]]
")
   (P "以下关于例2的陈述是可满足的:")
   (Cb "
[and
  [same-region c g]
  [same-region b h]
  [same-brick a b c g h]]
")
   (P "点的三维坐标是通过使用不止一台摄像机观察场景或者使用焦点图来获得的. 在我们将" (C "coordinates")
      "作为一个原始谓词的情形下, 三维场景的投影的定义必须修改以包括所有被投影的顶点的三维坐标. "
      "在我们拥有被投影的顶点的三维坐标的情形下, 如果两个平面以锐直角 (acute right angle) 相交, 我们就能够推断它们是同一块砖块的部分. "
      "既然被观察的对象可能远得无法获得精确的坐标, 所以应该开发一个不使用坐标的演绎系统. "
      "最低限度, 一个用于分析二维投影的硬核演绎系统应该是一致的, 并且每个有效的陈述都应该是可证明的. "
      "也就是说, 该系统的每个定理都应该是可满足的 (至少存在一个满足该定理的解释). "
      "对于可满足性问题的兴趣来源于这样的事实, 即在现实世界中某些解释远比其他解释更有可能. "
      "要测试可满足性的陈述必须尽可能地强, 以便提供有意义的测试. "
      "尽管连接规则在数学上非常优雅, 但是以其当前的形式, 它们并没有充分地表示光学投影规则的语义. Guzman的程序的价值在于, "
      "它提供了关于哪些区域在关系" (C "same-brick") "下是可满足的猜想. 然而, 这个程序的缺陷在于它没有任何明确的光学知识. "
      "我们会提倡一种更多地使用演绎来测试句子的有效性或可满足性的方法. 句子相对于任何给定投影的可满足性和有效性问题都是可判定的, "
      "因为实闭域的理论是可判定的. 应该开发高效的算法来测试一个给定的句子在一个投影中是否有效或者可满足.")
   (SSec "6.1.4.4" "两个集合的交的幂集是其幂集的交")
   (P "以下例子是由W. Bledsoe提出的. 证明两个集合的交的幂集是其幂集的交. 我们将使用" (C "cap") "作为交的同义词.")
   (Cb "
<define extensionality-conse
  <consequent [[<set> x y]]
    [= ?x ?y]
    <goal [subset ?x ?y]>
    <goal [subset ?y ?x]>
    <assert [= .x .y]>>>

<define element-power-conse
  <consequent [[<set> x a]]
    [element ?x [power ?a]]
    <goal [subset ?x ?a]>
    <assert [element .x [power .a]]>>>

<define element-power-ant
  <antecedent [[<set> x a]]
    [element ?x [power ?a]]
    <assert [subset ?x ?a]>>>

<define subset-cap-conse
  <consequent [[<set> a b c]]
    [subset ?c [cap ?a ?b]]
    <goal [subset ?c ?a]>
    <goal [subset ?c ?b]>
    <assert [subset .c [cap .a .b]]>>>

<define subset-cap-ant
  <antecedent [[<set> a b c]]
    [subset _c [cap _a _b]]
    <assert [subset .c .a]>
    <assert [subset .c .b]>>>

<define subset-cap-conse
  <consequent [[<set> a b c]]
    [subset ?c [cap ?a ?b]]
    <goal [subset ?c ?a]>
    <goal [subset ?c ?b]>
    <assert [subset .c [cap .a .b]]>>>

<define element-cap-ant
  <antecedent [x [<set> a b]]
    [element _x [cap _a _b]]
    <assert [element .x .a]>
    <assert [element .x .b]>>>

<define element-cap-conse
  <consequent [x [<set> a b]]
    [element ?x [cap ?a ?b]]
    <goal [element ?x ?a]>
    <goal [element ?x ?b]>
    <assert [element ?x [cap ?a ?b]]>>>

<define subset-conse
  <consequent [[<set> a b]]
    [subset _a ?b]
    <temprog [x <arbitrary <?>>]
      <assert [element .x .a]>
      <goal [element .x .b]>>
    <assert [subset .a .b]>>>
")
   (P "{译注: 原文将" (C "subset-cap-conse") "重复写了两遍; " (C "element-cap-conse") "的第二个目标在原文中写作"
      (C "[element ?a ?b]") ", 应为笔误.}")
   (P "我们现在可以设立证明该定理的目标:")
   (Cb "
<goal [= [cap [power a1] [power a2]]
         [power [cap a1 a2]]]>
")
   (P "这个目标将会产生以下行动记录:")
   (Cb "
enter extensionality-conse
  x becomes [cap [power a1] [power a2]]
  y becomes [power [cap a1 a2]]
  <goal [subset [cap [power a1] [power a2]] [power [cap a1 a2]]]>
  enter subset-conse
    a becomes [cap [power a1] [power a2]]
    b becomes [power [cap a1 a2]]
    x becomes g1
    <assert [element g1 [cap [power a1] [power a2]]]>
    enter element-cap-ant
      x becomes g1
      a becomes [power a1]
      b becomes [power a2]
      <assert [element g1 [power a1]]>
      enter element-power-ant
        <assert [subset g1 a1]>
      <assert [element g1 [power a2]]>
      enter element-power-ant
        <assert [subset g1 a2]>
    <goal [element g1 [power [cap a1 a2]]]>
    enter element-power-conse
      x becomes g1
      a becomes [cap a1 a2]
      <goal [subset g1 [cap a1 a2]]>
      enter subset-cap-conse
        c becomes g1
        a becomes a1
        b becomes a2
        <goal [subset g1 a1]>
        <goal [subset g1 a2]>
        <assert [subset g1 [cap a1 a2]]>
    <assert [element g1 [power [cap a1 a2]]]>
  <assert [subset [cap [power a1] [power a2]] [power [cap a1 a2]]]>
  <goal [subset [power [cap a1 a2]] [cap [power a1] [power a2]]]>
  enter subset-conse
    a becomes [power [cap a1 a2]]
    b becomes [cap [power a1] [power a2]]
    x becomes g2
    <assert [element g2 [power [cap a1 a2]]]>
    enter element-power-ant
      x becomes g2
      a becomes [cap a1 a2]
      <assert [subset g2 [cap a1 a2]]>
      enter subset-cap-ant
        c becomes g2
        a becomes a1
        b becomes a2
        <assert [subset g2 a1]>
        <assert [subset g2 a2]>
    <goal [element g2 [cap [power a1] [power a2]]]>
    enter element-cap-conse
      x becomes g2
      a becomes [power a1]
      b becomes [power a2]
      <goal [element g2 [power a1]]>
      enter element-power-conse
        x becomes g2
        a becomes a1
        <goal [subset g2 a1]>
      <goal [element g2 [power a2]]>
      enter element-power-conse
        x becomes g2
        a becomes a2
        <goal [subset g2 a2]>
      <assert [element g2 [cap [power a1] [power a2]]]>
    <assert [subset [power [cap a1 a2]] [cap [power a1] [power a2]]]>
  <assert [= [power [cap a1 a2]] [cap [power a1] [power a2]]]>
")
   (P "{译注: 进入" (C "subset-cap-ant") "之后的" (C "c becomes g2") "在原文中写作" (C "x becomes g2")
      "; 最后一次进入" (C "element-power-conse") "之后的两个" (C "a2") "在原文中写作" (C "a1") ". 应该都是笔误.}")
   (SSec "6.1.5" "自然语言的语义")
   (P "尽管给PLANNER的问题通常是以一种完全形式化的, 精确的, 无歧义的句法来措辞的, 但我们往往不会发现语义也同样是良定义的. 如果我们说"
      (C "[[very happy] john]") "而不是" (Q "John is very happy.")
      ", 我们并不会因此就使得快乐这一概念对于机器而言不那么含糊. "
      "然而, 让问题求解器拥有这样的概念是方便的, 尽管它们并没有得到严格的定义. "
      "语义歧义和澄清的问题可能需要任意数量的计算才能充分地解决. 例如, 考虑以下的简单例子, 它展示了如何借助于"
      (Q "现实世界") "的知识来消除语义歧义:")
   (Cb "
<assert [is-smaller-than hand [pig pen]]>

<assert
  <define example-of-bar-hillel
    <antecedent [[<object> x y]]
      [in _x _y]
      <cond
        [<is? pen .x>
         <goal [is-smaller-than ?y [pig pen]]>
         <assert [in [fountain pen] .y]>]>>>>
")
   (P "现在如果我们断言" (C "[in pen hand]") ", PLANNER就会得出结论说" (C "[in [fountain pen] hand]")
      "为真, 因为手比猪圈小. {译注: 英文的pen既可以指钢笔 (fountain pen), 也可以指围栏 (如pig pen, 即猪圈).} "
      "困扰着大多数已经写出的回答英语问题的程序的重要困难之一在于, 它们试图同时解决两个非常难的问题. "
      "首先, 它们必须弄懂英语的句法; 其次, 一旦它们" (Q "理解") "了问题, 它们还需要强大的问题求解能力来回答它. "
      "有歧义的情形应该根据演绎来解决, 而不是根据某种诸如" (Q "语义记忆") "这样的连接方案. "
      "就目前而言, PLANNER为求解形式语言中的问题提供了精巧的机制. 可以编写一个程序 (或许就用PLANNER?) 来将英语翻译成用于问题求解的PLANNER定理. "
      "反过来, 我们可以尝试将PLANNER定理翻译成简单的自然语言. 令人惊讶的是, 翻译成自然语言可能会非常笨拙, "
      "因为自然语言缺乏PLANNER的许多描述性和过程性的原语.")
   (SSec "6.1.6" "驴桥定理")
   (Fig
    (diagram
     320 340
     (Shift
      -340 -335
      (:poly #:close? #t '(501 367) '(378 577) '(622 577))
      (:math 501 352 #:w 24 $A)
      (:math 374 592 #:w 24 $B)
      (:math 626 592 #:w 24 $C)
      (:math 500 625 #:w 240 "已知:&nbsp;" (&= (: $A $B) (: $A $C)))
      (:math 500 653 #:w 240 "证明:&nbsp;" (&= (: $angle $A $B $C) (: $angle $A $C $B)))))
    "驴桥定理 (the pons asinorum)")
   (P "我们想要展示驴桥定理 (即等腰三角形的底角相等) 的" (Q "简单得令人困惑")
      "的证明如何能够非常简单地在PLANNER中完成. 我们将使用以下记号:")
   (Ul
    (Item "[length |p1| |p2|]" "表示从点" (C "|p1|") "到" (C "|p2|") "的长度")
    (Item "[angle |x| |y| |z|]" "表示以点" (C "|y|") "为其顶点的角" (C "|x| |y| |z|")))
   (P "我们使用了四个PLANNER定理. 它们是平面Euclid几何中的公理的过程类似物.")
   (Cb "
<define side-angle-side
  <consequent [x1 x2 x3 y1 y2 y3]
    [congruent [?x1 ?x2 ?x3] [?y1 ?y2 ?y3]]
    <unique>
    <goal [= [length ?x1 ?x2] [length ?y1 ?y2]]>
    <goal [= [angle ?x1 ?x2 ?x3] [angle ?y1 ?y2 ?y3]]>
    <goal [= [length ?x2 ?x3] [length ?y2 ?y3]]>>>

<define equal-angle
  <consequent [p1 p2 p3 w]
    [= [angle ?p1 ?p2 ?p3] ?w]
    <unique>
    <goal [= [angle ?p3 ?p2 ?p1] ?w]>>>

<define equal
  <consequent [x y]
    [= ?x ?y]
    <unique>
    <or
      <match ?x ?y>
      <goal [= ?y ?x]>>>>

<define angles-by-congruence
  <consequent [p1 p2 p3 q1 q2 q3]
    [= [angle ?p1 ?p2 ?p3] [angle ?q1 ?q2 ?q3]]
    <unique>
    <goal
      [congruent
       [?p1 ?p2 ?p3]
       [?q1 ?q2 ?q3]]>>>
")
   (Fig
    (diagram
     510 190
     (Shift
      -215 -275
      (:poly '(273 296) '(234 424) '(363 370))
      (:poly '(545 335) '(614 447) '(687 335))
      (:dot 273 296 #:r 4)
      (:dot 234 424 #:r 4)
      (:dot 363 370 #:r 4)
      (:dot 545 335 #:r 4)
      (:dot 614 447 #:r 4)
      (:dot 687 335 #:r 4)
      (:ticks '(273 296) '(234 424) 0.35 1)
      (:ticks '(363 370) '(234 424) 0.35 2)
      (:ticks '(545 335) '(614 447) 0.4 1)
      (:ticks '(687 335) '(614 447) 0.36 2)
      ;radius 60 about x2, radius 56 about y2
      (:path "M 251.5 366.6 A 60 60 0 0 1 289.3 400.8")
      (:radial '(234 424) 60 48 3)
      (:path "M 584.6 399.3 A 56 56 0 0 1 644.6 400.1")
      (:radial '(614 447) 56 90 3)
      (:math 256 288 #:w 30 (Pn $x 1))
      (:math 232 444 #:w 30 (Pn $x 2))
      (:math 383 372 #:w 30 (Pn $x 3))
      (:math 529 324 #:w 30 (Pn $y 1))
      (:math 698 322 #:w 30 (Pn $y 3))
      (:math 632 453 #:w 30 (Pn $y 2))))
    "边-角-边: "
    (Cx "[CONGRUENT [x" (Sub "1") " x" (Sub "2") " x" (Sub "3") "] [y" (Sub "1") " y" (Sub "2") " y" (Sub "3") "]]")
    " {译注: 原图此处第二个三角形写作" (Cx "[y" (Sub "3") " y" (Sub "2") " y" (Sub "1") "]")
    ", 与图中的标记以及定理" (C "side-angle-side") "不符, 应为笔误.}")
   (Fig
    (diagram
     220 200
     (Shift
      -318 -680
      (:poly '(363 705) '(405 847) '(489 723))
      (:dot 363 705 #:r 4)
      (:dot 405 847 #:r 4)
      (:dot 489 723 #:r 4)
      (:path "M 386.3 783.7 A 66 66 0 0 1 440 791.5" #:arrow? #t)
      (:path "M 431.9 807.2 A 48 48 0 0 0 394.5 800.3" #:arrow? #t)
      (:math 342 695 #:w 30 (Pn $p 1))
      (:math 408 866 #:w 30 (Pn $p 2))
      (:math 513 725 #:w 30 (Pn $p 3))))
    "等角: "
    (Cx "[EQUAL [ANGLE p" (Sub "1") " p" (Sub "2") " p" (Sub "3") "] [ANGLE p" (Sub "3") " p" (Sub "2") " p" (Sub "1") "]]"))
   (Center "几何定理的图示")
   (P "设我们有一个等腰三角形" (: $A $B $C) ", 其中" (: $A $B) "的长度等于" (: $A $C) "的长度. 我们可以将其输入为:")
   (Cb "<assert [= [length A B] [length A C]]>")
   (P "目标是证明角" (: $A $B $C) "等于角" (: $A $C $B) ":")
   (Cb "<goal [= [angle A B C] [angle A C B]]>")
   (P "确立该目标的一个行动记录是:")
   (Cb "
enter angles-by-congruence
p1 becomes A
p2 becomes B
p3 becomes C
q1 becomes A
q2 becomes C
q3 becomes B
<goal [congruent [A B C] [A C B]]>
  enter side-angle-side
  p1 becomes A
  p2 becomes B
  p3 becomes C
  q1 becomes A
  q2 becomes C
  q3 becomes B
  <goal [= [length A B] [length A C]]> is easy since it is in the data base
  <goal [= [angle B A C] [angle C A B]]>
    enter equal-angle
    p1 becomes B
    p2 becomes A
    p3 becomes C
    w becomes [angle C A B]
    <goal [= [angle C A B] [angle C A B]]>
      enter equal
      x becomes [angle C A B]
      y becomes [angle C A B]
  <goal [= [length A C] [length A B]]>
    enter equal
    x becomes [length A C]
    y becomes [length A B]
      <goal [= [length A B] [length A C]]> succeeds by looking in the data base
")
   (P "{译注: 第一行的" (C "angles-by-congruence") "在原文中写作" (C "angle-by-congruence")
      ", 应为笔误. 此外, 行动记录与上面的定理并不完全吻合: " (C "side-angle-side") "的标识符是" (C* "x1" "x2" "x3" "y1" "y2") "和"
      (C "y3") ", 并且要得到记录中的三个子目标, 全等目标应该是" (C "[congruent [B A C] [C A B]]") ". 这里保持原样.}")
   (P "Ira Goldstein实现了一个类似于Gelernter的几何定理证明器.")
   (Sec "6.2" "当前的问题与未来的工作")
   (P "PLANNER会从高效的并行处理能力中大大受益. 如果系统能够并行地处理它的目标, 那么它就会运行得更快. "
      "一个目标经常会在沿着其路径进行了短暂的计算之后就失败. 并行性的使用会使我们能够让许多目标失败, "
      "这样我们就可以更多地采用逐步求精的策略. 我们想要在尝试满足一个提出的子目标的同时执行尝试否决它的计算. "
      "许多计算并行地执行会比串行地执行快得多. 例如, 我们能够在正比于" (C "<* <log n> <log n>>") "的时间内确定一个具有" $n
      "个节点的图是否连通. 人们很早就知道, 如果禁止函数" (C* "rplaca" "rplacd") "和" (C "setq")
      ", 那么使用参数的并行求值的LISP计算是确定的. 我们可以对PLANNER施加一集类似的限制. "
      "另一种方法是将明确的并行性引入控制结构. 我们用" (Q (C "|<")) "和" (Q (C ">")) "界定元素的并行调用, 用" (Q (C "|{"))
      "和" (Q (C "}")) "界定段的并行调用. 一个并行的函数调用将起到分叉的作用, 其中创建一个进程来执行该函数调用, "
      "而另一个则继续进行正常次序的求值. 例如, 在" (C "<+ |<* 3 4> <+ 7 8>>") "中, 我们可以将" (: $3 (Mo "*") $4) "与"
      (&+ $7 $8) "并行地计算. 复制函数可以加速一个正比于处理器数目的倍数:")
   (Cb "
<define copy
  [function [x]
    <cond
      [<is? <monadic> .x>
       .x]
      [¬\"else\"
       [|<copy <1 .x>> {copy <rest .x>}]]>]>
")
   (P "然而, 我们仍然会有在并行进行的计算分支之间通信的问题. 这在一定程度上是并行进程之间共享一个带索引的全局数据库的问题. "
      "我们会需要标准的" (C "lock") "和" (C "unlock") "原语以及对于赋值的无限制的使用, 以便使各个计算保持同步. "
      "但是如果我们允许使用" (C "lock") "和" (C "unlock") "并且无限制地使用赋值, 那么程序就可能变得不确定. "
      "关于一个程序所能证明的最重要的性质之一就是它是确定的.")
   (P "PLANNER逻辑是一种介于经典逻辑 (例如量词演算和直觉主义逻辑) 和递归函数 (以lambda演算和Post产生式来表示) 之间的混合物. "
      "PLANNER逻辑的语义最自然的是由过程的性质来动态地定义. 量词演算的语义可以由可能世界的集合论模型来定义. 量词演算的逻辑是"
      (Em "保守") "的, 其意义在于, 如果一个句子" $S "可从一个句子的集合" $M "推出, 那么" $S "可从" $M
      "的任意超集推出. 由于它能够有测试世界状态的条件表达式, PLANNER逻辑" (Em "不是") "保守的. {译注: 这里的" (Q "保守")
      " (conservative) 即今天所说的" (Q "单调") " (monotonic).} 这在经典逻辑学家之中引起了恐慌, "
      "因为许多关于经典逻辑的优雅定理对于PLANNER逻辑并不成立. 必须保守这一限制在问题求解中是相当严苛的. 设有三个立方体"
      $A ", " $B "和" $C "放在一张桌子上. 设想要在地点" $P "处建造一座两个立方体高的塔. 所构造的计划可能是拿起" $A
      ", 将其放在" $P "处, 然后将" $B "放在它的顶上. 如果在构造计划的过程中我们推断出立方体" $A
      "被铁水粘在了桌子上, 我们就会想要改变我们的计划, 用立方体" $B "和" $C "来搭塔. "
      "但是, 根据普通逻辑的保守性质, 原来的计划必须仍然有效. 绕过这一点的唯一办法似乎是将某种特殊的内部状态引入量词演算的演绎机制之中. "
      "推荐是PLANNER中非保守行为的另一个来源. 例如, 我们可能不允许Zorn引理在一个证明中使用超过一次. PLANNER逻辑和量词逻辑都是"
      (Em "紧致") "的, 其意义在于一个计算 (证明) 只依赖于有限数目的表达式. 与量词演算相比, PLANNER似乎在以下方面更加强大:")
   (Ul
    (Li "控制结构")
    (Li "模式匹配")
    (Li "擦除")
    (Li "世界的局部状态"))
   (P "在定理证明和代数操作之间有着有趣的平行之处. 这两个领域在化简, 表达式的等价性, 中间表达式膨胀以及人机交互这些议题上面临着类似的问题. "
      "这种平行还延伸到领域相关的知识与效率之间的权衡. 在任何特定的情形下, 定理都不必允许PLANNER退回到它的默认条件. "
      "有时会发生这样的情况, 即一个问题的启发式非常好, 并且证明顺利地进行, 直到几乎最后的时刻. "
      "然后程序卡住了, 并退回到默认条件以尝试勉强完成证明. 另一方面, 程序也可能在尝试起步时摸索一阵子, "
      "然后抓住一个定理, 它知道如何以冗长但万无一失的计算来了结这个问题. "
      "PLANNER的设计是为了用于这样的场合, 即人们拥有大量相互关联的过程 (定理), 它们或许对于求解某个问题有用, "
      "并且还拥有求解该问题的一般计划. 这种语言有助于选择过程来精化计划, "
      "并在万一事情并不完全按照计划进行时以灵活的方式依次尝试这些过程. PLANNER以语言的形式来表述这一事实, "
      "迫使我们更加系统地思考问题求解所需要的原语. 我们不相信计算机能够不使用强大的控制结构而证明深刻的数学定理. "
      "我们也不相信计算机能够求解困难的问题, 如果它们的领域相关的知识仅限于目标和方法之间的联系的有限状态差异表. "
      "差异表可以平凡地由PLANNER中的条件表达式来模拟.")
   (H4 "对于PLANNER而言困难的问题")
   (P "如果有读者能够提出或许难以自然地纳入当前形式系统的问题类型, 我们将不胜感激. "
      "PLANNER意在成为一种用于创造和描述问题求解策略的良好语言. 目前它在广义栈纪律的限制之下运作. "
      "通过放松这一限制, 我们可以使得该语言完全可重启, 但在效率上要付出必须对栈进行垃圾回收的可观代价.")
   (P "速度: PLANNER在快速的通用计算机上运行得最好. 然而, 有两种特殊的硬件会是有用的. "
      "Alan Kay指出, 特殊的散列码硬件可以使得函数" (C "GET") "和" (C "PUT")
      "对于节点而言与索引硬件对于向量而言一样快. 其次, 如果我们有一条经掩码装入 (load thru mask) 的指令, 那么我们就可以加速监视. "
      "如果适当的监视位被置位, 那么该指令就会中断. 以上两种指令大概都应该被微编码.")
   (P "存储: 快速的随机访问存储总是不够的. 此外, PDP-10的18位地址空间是不够用的. 我们需要更大的地址空间用于以下目的:")
   (Ul
    (Li "垃圾回收")
    (Li "数据空间 (尤其是栈) 之间的喘息空间")
    (Li "回溯")
    (Li "动态链接"))
   (P "展开定义: 在尝试证明定理时, 我们负担不起将每个项都替换为其定义. 然而, 在几乎每个定理的证明之中, "
      "都有必要将某些项替换为它们的定义. 必须开发领域相关的方法来在每种情形下做出决定.")
   (P "创建PLANNER定理: 我们需要确定何时构造PLANNER定理是可取的, 而不是在运行时动态地将它们链接起来. "
      "目前我们只有少数几个非平凡的构造出来的定理的例子. 我们可以从行动记录的函数抽象以及从构造定理的纲要性证明的尝试中生成一些. "
      "其他的则是作为简单问题的答案而生成的. 例如, 如果我们问计算机它会如何将所有绿黄相间的小砖块放进红盒子里, 那么它可能会回答:")
   (Cb "
<for [[<face> face1 face2] [<brick> brick]]
     [[¬\"current\" [small-brick _brick]]]
  <current [face _face1 .brick]>
  <current [color .face1 green]>
  <current [face _face2 .brick]>
  <current [color .face2 yellow]>
  <pick-up .brick>
  <carry-to [above [red box]]>
  <drop>>
")
   (P "Terry Winograd开发了一个将英语翻译成PLANNER定理的程序. "
      "一个可以尝试的有趣实验是修改一个国际象棋程序, 使其除了返回局面的符号描述之外还返回一个PLANNER程序. "
      "想法在于, 这个PLANNER程序将会表示在对手可能采取的各种走法的情况下所要采取的行动计划. "
      "William Henneman研究了在王兵残局中进行规划的一些可能性. 就目前的技术水平而言, 这个问题似乎非常困难, 但并非不可能.")
   (P "任意的约束: 使用过程作为语义基础要求我们解决使过程形式系统更加面向目标的问题. "
      "量词演算是非常面向目标的, 但在尝试引入过程性知识时遭受着成长的阵痛.")
   (P "PLANNER定理的操作: PLANNER为操作能够置于析取范式的定理提供了一个灵活的计算基础. "
      "我们需要加深我们的理解, 以便我们能够同样自如地对PLANNER定理执行类似的操作.")
   (P "逐步求精: 我们需要更多地利用这样一种推理风格, 即我们根据解必须具有的必要条件来构造求解一个问题的计划, 尝试执行该计划, "
      "找出它为什么行不通, 然后再次尝试. 这种风格常常用在国际象棋中, 其中几乎相同的博弈树会被过上好几遍; "
      "每一遍都对哪些因素与解相关有着更深的理解.")
   (P "断言的垃圾回收: 已经被断言的陈述在不再可能有用时应该自动消失. 不幸的是, 由于一些逻辑上的问题以及PLANNER的检索系统, "
      "我们难以实现完全自动的垃圾回收. 该语言的" (C "erase")
      "原语提供了一种摆脱不想要的陈述的方式. 如果被断言的陈述出现在某个进程的局部状态之中而不是全局数据库之中, 那么它将会自动消失.")
   (P "同时的目标: 我们经常发现自己需要同时满足几个目标. 我们通常尝试这样来完成这件事, 即选择其中一个目标首先尝试达成. "
      "然而, 在处理该目标时, 我们应该将该目标所必须满足的其他约束记在心上. "
      "一种解决方案是将所要处理的目标作为一个列表来传递, 其第一个元素是该目标, 而其后续的元素是必须同时满足的其他目标.")
   (P "非构造性证明: 进行反证的最自然的方式是尝试预先计算出最终将会产生矛盾的陈述. 方法是找到一个陈述" (C "S") "使得" (C "S")
      "可证明并且" (C "[not S]") "可证明. 更确切地说, 我们计算出一个陈述" (C "S") ", 令" (C "S") "为一个目标, 然后令"
      (C "[not S]") "为一个目标. Bob Boyer指出, 在数学中如果目标是证明" (C "S")
      ", 那么如果在证明的任意时刻主目标归约为证明" (C "[not S]") "这一子目标, 则反证就可以完成了.")
   (P "领域的模型: 设" $M "是后件为" $C "的假设集合" $H "的一个模型. 使用构造性逻辑, 目标" $C "的一个子目标" $S
      "将会被否决, 如果能够表明它不为" $M "所满足. 否决常常是根据一个模型做出的. "
      "例如, 在Zermelo-Fraenkel集合论的直觉模型之中, 所有下降的元素链都是有限的并且终止于空集. 此外, 每个集合都有一个序数秩. "
      "因而序数构成了集合论的脊梁. " (C "[+ A B]") " (其中" (C "A") "和" (C "B") "是序数) 的直觉意义是" (C "A") "与"
      (C "B") "的拼接. " (C "[* A B]") "的直觉意义是将" (C "A") "与其自身拼接" (C "B")
      "次. 如果两个序数具有相同的序型, 那么它们就是相等的. 因而在直觉上我们会预期" (C "[= [+ 1 omega] omega]")
      "为真. 每个充分发展的数学领域都是围绕着由直觉模型, 简单例子和过程构成的一个复合体建立起来的. "
      "公理集合的构造是为了尝试严格地把握和勾画这个复合体的各个部分. "
      "判断一个定理的重要性的最重要的标准之一是它在多大程度上阐明了该领域的复合体. 这些复合体必须被机械化. "
      "我们的结论是, 深刻的数学定理不太可能由一个统一证明过程仅从公理和定义得到证明. "
      "一个基于模型归结的统一证明过程并没有提供将一个领域的复合体机械化的手段. 模型归结是一种决定归结哪些子句的策略. "
      "将一个领域的复合体机械化远不只是简单地修剪证明树. 此外, 子句常常在一个模型中为假, 即便它们与正在寻找的证明无关. "
      "为了给一个关于序数的假陈述寻找反例, 人们经常使用的一种方式是尝试从众所周知的序数构造出反例. 一些众所周知的序数是"
      $1 ", " $2 ", " $3 ", " $omega
      ", 最小的不可数序数, 等等. 因而在为" (Q "小于一个给定的序数的极限序数只有有限多个")
      "这一陈述寻找反例时, 我们只需走到" (C "[* omega omega]") "就够了.")
   ))
