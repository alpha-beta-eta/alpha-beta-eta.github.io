#lang racket
(provide cats_for_pl_p5)
(require "cats_for_pl_defs.rkt")
;local notation
(define (hat x) (Mover #:attr* '((accent "true")) x (Mo "&Hat;")))
(define (tilde x) (Mover #:attr* '((accent "true")) x (Mo "&tilde;")))
(define $f:hat (hat $f))
(define $x:hat (hat $x))
(define $D:tilde (tilde $D))
(define $bull (Mi "&bull;"))
(define $two (split8 $bull $bull))
(define $squig (Mo "&zigrarr;"))
(define $dot (Mo "&sdot;"))
(define $dot:id (Mi "&sdot;"))
(define $tensor:id (Mi "&otimes;"))
(define $times:id (Mi "&times;"))
(define $+:id (Mi "+"))
(define $q? (Mtext "?"))
(define (al x) (_ $alpha x))
(define (be x) (_ $beta x))
(define (rh x) (_ $rho x))
(define (&dot . x*) (apply : (add-between x* $dot)))
(define (@dot . x*) (@ (apply &dot x*)))
(define $Point (Sf "Point"))
(define $Cone (Sf "Cone"))
(define $CoCone (Sf "CoCone"))
(define $loop (Sf "loop"))
(define (FunCat C D) (: $lb0 C (Mo ";") D $rb0))
(define $PshC (FunCat (op $CCCC) $Set))
(define $<=:id (Mi "&le;"))
(define (Le X x y) (: x (_ $<= X) y))
(define (Fam x [I $IIII]) (_ (@ x) (∈ $i I)))
(define (Tup2 a b) (ang0 (&cm a b)))
(define (DeltaAt X i) (app (app $Delta X) i))
(define $D:i (app $D $i))
(define $D:j (app $D $j))
(define $D:f (app $D $f))
;X with a pair of parallel arrows to Y
(define (Parallel X f g Y)
  (: X (Munderover (Mo "&rrarr;" #:attr* '((minsize "1.6em") (stretchy "true")))
                   (: (Mspace #:attr* '((width "0.5em"))) g (Mspace #:attr* '((width "0.5em"))))
                   f)
     Y))
;coloured arrows
(define red "#d23c3c")
(define blue "#1f86d1")
(define orange "#c98a00")
(define (color-head id color)
  (Marker
   #:attr*
   `((id ,id) (viewbox "0 0 10 10") (refX "5") (refY "5")
              (markerWidth "6") (markerHeight "6") (orient "auto-start-reverse"))
   (Path #:attr* `((d "M 0 2 L 6 5 L 0 8 z") (stroke ,color) (fill ,color)))))
(define color-heads
  (Defs (color-head "p5-red" red) (color-head "p5-blue" blue) (color-head "p5-orange" orange)))
(define (:carrow color d)
  `(path ((d ,d) (fill "none") (stroke ,color)
                 (marker-end ,(format "url(#p5-~a)"
                                      (cond ((equal? color red) "red")
                                            ((equal? color blue) "blue")
                                            (else "orange")))))))
;string diagrams, read from bottom to top
(define (wire x1 y1 x2 y2)
  (if (= x1 x2)
      (:line (pt x1 y1) (pt x2 y2))
      (let ((m (/ (+ y1 y2) 2)))
        (:path (format "M ~a ~a C ~a ~a ~a ~a ~a ~a"
                       (n2s x1) (n2s y1) (n2s x1) (n2s m) (n2s x2) (n2s m) (n2s x2) (n2s y2))))))
(define (sbox x y [label #f] #:w [w 26] #:h [h 22])
  (G (:rect (- x (/ w 2)) (- y (/ h 2)) w h)
     (if label (:math x y #:w w #:h h #:size 14 label) (G))))
(define (dbox x y w h)
  (G #:attr* '((stroke-dasharray "4 3") (stroke "#666")) (:rect x y w h)))
(define (lab x y label) (:math x y #:w 40 #:h 22 #:size 14 label))
;a box with one wire below and one wire above
(define (mor x y label #:len [len 20] #:in [in #f] #:out [out #f])
  (G (sbox x y label)
     (wire x (- y 11) x (- y 11 len))
     (wire x (+ y 11) x (+ y 11 len))
     (if out (lab (+ x 13) (- y 6 len) out) (G))
     (if in (lab (+ x 13) (+ y 6 len) in) (G))))
;one leg of a copy node, leaving (x, y) sideways and ending at (x1, y1)
(define (leg x y x1 y1)
  (:path (format "M ~a ~a Q ~a ~a ~a ~a"
                 (n2s x) (n2s y) (n2s x1) (n2s y) (n2s x1) (n2s y1))))
(define (copy x y #:d [d 18] #:h [h 28] #:stem [stem 32])
  (G (:dot x y #:r 3.5)
     (if (> stem 0) (wire x y x (+ y stem)) (G))
     (leg x y (- x d) (- y h))
     (leg x y (+ x d) (- y h))))
(define (discard x y stem)
  (G (:dot x y #:r 3.5) (wire x y x (+ y stem))))
(define (eqsign x y) (:math x y #:w 24 $=))
(define (LawTable . row*)
  (apply CTable #:attr* '((border "1") (cellpadding "8") (cellspacing "0"))
         row*))
;the finite categories used in the pictures of chapter 10
(define (finC oy p)
  (list (cons (string->symbol (format "~aY" p)) (N 50 (+ oy 40) $Y #:w 14 #:h 16))
        (cons (string->symbol (format "~aZ" p)) (N 120 (+ oy 40) $Z #:w 14 #:h 16))
        (cons (string->symbol (format "~aX" p)) (N 92 (+ oy 105) $X #:w 14 #:h 16))
        (cons (string->symbol (format "~aZ^" p)) (N 345 (+ oy 40) $Z #:w 14 #:h 16))
        (cons (string->symbol (format "~aW^" p)) (N 345 (+ oy 105) $W #:w 14 #:h 16))))
(define (finC-arrows oy p)
  (define (s x) (string->symbol (format "~a~a" p x)))
  (list (E (s 'Y) (s 'Z) $g)
        (E (s 'X) (s 'Y) $f)
        (E (s 'X) (s 'Z) $h #:side 1)
        (E (s 'W^) (s 'Z^) $k #:side 1)
        (Draw (:rect 20 oy 130 130) (:rect 300 oy 90 130))))
;a square over the arrow f: X -> Y
(define (balloon rows)
  (define n (length rows))
  (define H (* 70 n))
  (CD 260 (+ H 70)
      `(,@(apply append
                 (for/list ((r (in-list rows)) (i (in-naturals)))
                   (list (cons (list i 'l) (N 60 (+ 28 (* 70 i)) (: (car r) $X)))
                         (cons (list i 'r) (N 200 (+ 28 (* 70 i)) (: (car r) $Y))))))
        (x . ,(N 60 (+ H 45) $X #:w 30)) (y . ,(N 200 (+ H 45) $Y #:w 30)))
      (E 'x 'y $f)
      (lambda (tbl)
        (apply G
               (append
                (for/list ((r (in-list rows)) (i (in-naturals)))
                  ((E (list i 'l) (list i 'r) (: (car r) $f)) tbl))
                (for/list ((r (in-list rows)) (i (in-naturals)) #:when (cadr r))
                  (G ((E (list (+ i 1) 'l) (list i 'l) (cadr r) #:d 20) tbl)
                     ((E (list (+ i 1) 'r) (list i 'r) (caddr r) #:side 1 #:d 20) tbl))))))))
(define cats_for_pl_p5
  (list
   (H2. #:id "ch-10" "函子与自然变换")
   (P "我们已经准备好拓宽我们的范畴论视野和语言, 开始将两个范畴相互比较了. "
      "我们将会看到, 在我们迄今为止的Yoneda引理之旅中遇到的一些概念" --
      "特别是" $CCCC "-索引集合和" $CCCC "-索引函数的函子性和自然性" --
      "是范畴论中称为函子和自然变换的更一般的现象的特殊情形.")
   (H3. #:id "sec-10.1" "函子")
   (P "函子是范畴之间的保持结构的映射:")
   ((Def "28" "函子")
    "给定两个范畴" $CCCC "和" $DDDD ", 一个" (Em "从" $CCCC "到" $DDDD "的函子" $F)
    ", 记作" (func $F $CCCC $DDDD) ", 由以下部分构成:"
    (Ul (Li "一个" (Q "对象上的作用") ", 即一个函数, 它将" $CCCC "的每个对象" $X
            "送至" $DDDD "的一个对象" (app $F $X) ";")
        (Li "一个" (Q "态射上的作用") ", 即一个函数, 它将" $CCCC "的每个态射"
            (Func $X $f $Y) "送至" $DDDD "的一个态射"
            (Func (app $F $X) (app $F $f) (app $F $Y)) ","))
    "使得以下的" (Em "函子性条件") "得到满足:"
    (Ul (Li "保持恒等: 对于" $CCCC "的所有对象" $X ", 都有"
            (&= (app $F (Id $X)) (Id (app $F $X))) ".")
        (Li "保持复合: 对于" $CCCC "的所有可复合的态射对"
            (Func $X $f $Y $g $Z) ", 都有"
            (&= (app $F (&compose $g $f)) (&compose (app $F $g) (app $F $f))) ".")))
   (P "直觉上, 如果有一个函子" (func $F $CCCC $DDDD) ", 那么就有一个"
      (Q $DDDD "之内的" $CCCC "的抽象副本") ".")
   (H4. #:id "sec-10.1.1" "函子的例子")
   (P "最简单的函子的例子是两个有限范畴之间的函子. "
      "考虑以下的两个有限范畴" $CCCC "和" $DDDD "之间的函子的例子: "
      (Note "一个好练习: 从" $CCCC "到" $DDDD "有多少个函子?")
      (apply CD 410 185
             (append (finC 20 "c")
                     `((C . ,(N 85 172 $CCCC)) (D . ,(N 345 172 $DDDD))))
             (append
              (finC-arrows 20 "c")
              (list (Draw color-heads
                          (:carrow red "M 54 48 C 110 -8 250 -4 332 52")
                          (:carrow red "M 134 58 L 330 60")
                          (:carrow red "M 106 126 L 328 125")
                          (:math 225 112 #:w 30 #:color red $F))))))
   (P "函子" (func $F $CCCC $DDDD) "用红色画出; 我们在此只展示了它在对象上的作用. "
      "明确写出来, 我们有:"
      (MB (split16 (&= (app $F $Y) $Z) (&= (app $F $X) $W) (&= (app $F $Z) $Z)))
      "这个对象上的作用决定了态射上的作用. 情况并不总是如此; "
      $CCCC "和" $DDDD "中的两个对象之间可能有不止一个态射, "
      "在这种情况下, 可能需要选择映射到哪些态射. 但在这里, 情况很简单, 我们可以断定:"
      (MB (Lines (split16 (&= (app $F (Id $Y)) (Id $Z)) (&= (app $F (Id $X)) (Id $W))
                          (&= (app $F (Id $Z)) (Id $Z)))
                 (split16 (&= (app $F $g) (Id $Z)) (&= (app $F $f) $k) (&= (app $F $h) $k)
                          (&= (app $F (&compose $g $f)) $k))))
      (TNote "原文此处写作" (&= (app $F (Id $X)) (Id $Z)) ", 应为笔误, 因为"
             (&= (app $F $X) $W) "."))
   (P "我们需要检查函子性得到满足. 显然, 保持恒等是满足的. "
      "唯一值得检查的有意思的情形是复合的性质, 即"
      (&= $k (app $F (&compose $g $f)) (&compose (app $F $g) (app $F $f))
          (&compose (Id $Z) $k) $k) ".")
   (P "和往常一样, 对于表示预序的范畴之间的函子是什么样子, 获得一些直觉是有用的. "
      "它们将对应于单调函数:")
   ((Def "29" "单调函数")
    "令" (tu0 $X (_ $<=:id $X)) "和" (tu0 $Y (_ $<=:id $Y)) "是预序. 那么, 一个函数"
    (func $f $X $Y) "被称为" (Em "单调的") ", 如果对于任意满足" (Le $X $x_1 $x_2) "的"
    (∈ (&cm $x_1 $x_2) $X) ", 都有" (Le $Y (app $f $x_1) (app $f $x_2)) ".")
   (P "现在, 让我们看看预序之间的函子是如何对应于单调函数的. 令" $CCCC "和" $DDDD
      "是对应于预序的范畴, 并令" (func $F $CCCC $DDDD) "是这两个范畴之间的一个函子. "
      "那么, " $F "的函子性要求, 对于" $CCCC "中的任意态射" (Func $X $f $Y)
      ", 都存在一个态射" (Func (app $F $X) (app $F $f) (app $F $Y)) ". "
      (TNote "原文此处的函子写作" (&: $F (&=> $CCCC $DDDD)) ", 态射写作"
             (Func (app $F $X) $f (app $F $Y)) ", 应为笔误.")
      "这恰好就是单调性的要求: 从序论的角度来考虑, 态射" $f "表示" (&<= $X $Y)
      "; 类似地, 态射" (app $F $f) "表示" (&<= (app $F $X) (app $F $Y)) ".")
   (H3. #:id "sec-10.2" "自然变换")
   (P "自然变换是函子之间的保持结构的映射:")
   ((Def "30" "自然变换")
    "给定两个范畴" $CCCC "和" $DDDD ", 以及两个函子" (func (&cm $F $G) $CCCC $DDDD)
    ", 一个" (Em "从" $F "到" $G "的自然变换" $alpha) ", 记作" (&: $alpha (&=> $F $G))
    ", 由一个函数构成, 它将" $CCCC "的每个对象" $X "送至" $DDDD "的一个" (Em "态射")
    (Func (app $F $X) (al $X) (app $G $X)) ", 使得以下的" (Em "自然性条件")
    "得到满足: 对于" $CCCC "的每个态射" (Func $X $f $Y) ", 以下的方块交换:"
    (CD 260 120
        `((a . ,(N 60 25 (: $F $X))) (b . ,(N 200 25 (: $G $X)))
          (c . ,(N 60 95 (: $F $Y))) (d . ,(N 200 95 (: $G $Y))))
        (E 'a 'b (al $X)) (E 'c 'd (al $Y) #:side 1)
        (E 'a 'c (: $F $f) #:side 1 #:d 18) (E 'b 'd (: $G $f) #:d 18))
    "换言之, 对于所有的" (Func $X $f $Y) ", 都有"
    (&= (&compose (al $Y) (: $F $f)) (&compose (: $G $f) (al $X))) ".")
   (P "让我们考虑有限范畴之间的两个函子" $F "和" $G "以及一个自然变换"
      (&: $alpha (&=> $F $G)) ":"
      (apply CD 560 400
             (append (finC 35 "g") (finC 215 "f")
                     `((C . ,(N 85 375 $CCCC)) (D . ,(N 345 375 $DDDD))))
             (append
              (finC-arrows 35 "g") (finC-arrows 215 "f")
              (list (Draw color-heads
                          (:carrow blue "M 54 63 C 110 15 250 12 332 66")
                          (:carrow blue "M 134 73 L 329 74")
                          (:carrow blue "M 106 141 C 180 135 270 112 330 84")
                          (:math 225 14 #:w 30 #:color blue $G)
                          (:carrow red "M 54 243 C 110 195 250 192 332 246")
                          (:carrow red "M 134 253 L 329 254")
                          (:carrow red "M 106 321 L 328 320")
                          (:math 225 335 #:w 30 #:color red $F)
                          (:carrow orange "M 360 249 C 425 235 425 95 362 82")
                          (:carrow orange "M 360 257 C 485 245 485 82 363 74")
                          (:carrow orange "M 360 321 C 590 300 590 66 363 66")
                          (:math 425 165 #:w 30 #:color orange (al $Y))
                          (:math 471 165 #:w 30 #:color orange (al $Z))
                          (:math 550 190 #:w 30 #:color orange (al $X))))))
      "将这幅图中的数据拆解开来, 我们有" (&= (al $Y) (Id $Z)) ", "
      (&= (al $Z) (Id $Z)) ", 以及" (&= (al $X) $k) ". "
      (TNote "原文此处的图和正文分别将这三个分量写作" (&cm (al $X) (al $Z) (al $W))
             ", 应为笔误: 自然变换的分量由" $CCCC "的对象索引, 而" (&= (app $F $X) $W)
             "且" (&= (app $G $X) $Z) ".")
      "现在我们可以对于每个态射检查自然性方块:"
      (Ul (Li "对于" $f "进行检查: 我们需要证明"
              (&= (&compose (al $Y) (app $F $f)) (&compose (app $G $f) (al $X)))
              ". 代入之后, 这就是" (&= (&compose (Id $Z) $k) (&compose (Id $Z) $k)) ".")))
   (H4. #:id "sec-10.2.1" "自然变换的更多例子")
   (P "回想一下" $CCCC "-索引函数. 我们将其画成方块, 其中有两个堆叠在一起的气球图. "
      "将自然性条件想成是对这种图的抽象或许会有所帮助, 其中气球被替换成了" $DDDD "的对象: "
      (balloon (list (list $G (al $X) (al $Y)) (list $F #f #f))))
   ((Def "31" "恒等自然变换")
    "令" (func $F $CCCC $DDDD) "是两个范畴" (&cm $CCCC $DDDD) "之间的一个函子. 恒等自然变换"
    (&: (Id $F) (&=> $F $F)) "由" (&= (Id $F $X) (Id (app $F $X)))
    "定义. 自然性由以下的" (Q "抽象气球图") "验证:"
    (balloon (list (list $F (Id (: $F $X)) (Id (: $F $Y))) (list $F #f #f))))
   ((Def "32" "自然变换的复合")
    "给定" (&: $alpha (&=> $F $G)) "和" (&: $beta (&=> $G $H)) ", 复合"
    (&: (&compose $beta $alpha) (&=> $F $H)) "由"
    (&= (_ (@compose $beta $alpha) $X) (&compose (be $X) (al $X)))
    "定义. 自然性由以下的" (Q "抽象气球图") "验证:"
    (balloon (list (list $H (be $X) (be $Y)) (list $G (al $X) (al $Y)) (list $F #f #f))))
   (P (B "例子")
      (Ul (Li "设有预序" (&cm $X $Y) "之间的两个函子" (func (&cm $F $G) $X $Y)
              ", 也就是两个单调函数. 至多存在一个自然变换" (&: $alpha (&=> $F $G))
              ", 它存在当且仅当对于所有的" (∈ $x $X) "都有" (&<= (app $F $x) (app $G $x)) ".")
          (Li "烧脑的例子: 存在一个恒等函子" (func $id $FinSet $FinSet)
              ". 一个自然变换" (&: $alpha (&=> $id $id)) "是什么样子的? "
              "想想多态: 直觉上, " $alpha "必然具有类型"
              (Q (: $forall $X $. (appl $FinSet (app $id $X) (app $id $X))))
              ", 也就是" (Q (: $forall $X $. (&-> $X $X)))
              ". 这暗示着" $alpha "就是恒等, 即对于" $FinSet "的所有对象" $X "都有"
              (&= (al $X) (Id $X)) ". 的确, 我们可以验证这能从" $alpha "是自然的得出, 如下."
              (Ul (Li "令" $X "是" $FinSet "的一个任意的对象. 我们将证明" (al $X) "是"
                      $X "上的恒等函数.")
                  (Li "根据函数外延性, 只需证明对于所有的" (∈ $x $X) "都有"
                      (&= (app (al $X) $x) $x) ".")
                  (Li "固定任意的" (∈ $x $X) ". 我们在一次作业中看到, " $x "对应于一个" $FinSet
                      "态射" (func $x:hat $1 $X) ", 其中" $1 "是" $FinSet
                      "的终对象 (也就是单点集). 现在, 根据" $alpha "的自然性, 以下的方块交换:"
                      (CD 240 120
                          `((a . ,(N 50 25 $X #:w 26)) (b . ,(N 190 25 $X #:w 26))
                            (c . ,(N 50 95 $1 #:w 26)) (d . ,(N 190 95 $1 #:w 26)))
                          (E 'a 'b (al $X)) (E 'c 'd (al $1) #:side 1)
                          (E 'c 'a $x) (E 'd 'b $x #:side 1))
                      "因为" $1 "是终对象, 所以只能有一个态射" (&-> $1 $1) ", 即恒等. 因此"
                      (&= (al $1) (Id $1)) ". 于是这个方块坍缩为以下的三角形:"
                      (CD 240 120
                          `((a . ,(N 50 25 $X #:w 26)) (b . ,(N 190 25 $X #:w 26))
                            (c . ,(N 50 95 $1 #:w 26)))
                          (E 'a 'b (al $X)) (E 'c 'a $x) (E 'c 'b $x #:side 1))
                      "而现在这个三角形表达了" (&= (app (al $X) $x) $x)
                      "这一事实, 而这恰好就是要证明的.")))))
   (H3. #:id "sec-10.3" "函子范畴")
   ((Def "33" "函子范畴")
    "令" $CCCC "和" $DDDD "是范畴. 假设"
    (Ol (Li "从" $CCCC "到" $DDDD "的所有函子构成一个集合;")
        (Li "对于任意两个函子" (func (&cm $F $G) $CCCC $DDDD) ", 从" $F "到" $G
            "的所有自然变换构成一个集合."))
    "那么存在一个" (Em "函子范畴") ", 记作" (FunCat $CCCC $DDDD) ", "
    (TNote "原文此处写作" (FunCat $F $G) ", 应为笔误.") "其"
    (Ul (Li "对象是从" $CCCC "到" $DDDD "的函子;")
        (Li "从" $F "到" $G "的态射是自然变换" (&: $alpha (&=> $F $G)) "."))
    "恒等态射是恒等自然变换, 而复合是自然变换的复合.")
   (P (B "例子")
      (Ul (Li "正如你所看到的, 这个定义有一些小小的集合论上的麻烦. 我们之后会回到这一点.")
          (Li (^ $FinSet $loop) "是一个函子范畴! 它是函子范畴" (FunCat $CCCC $FinSet)
              ", 其中" $CCCC "是这样一个范畴, 它有一个对象" $star ", 一个特殊的非恒等态射" $f
              ", 以及所有可以由其形成的复合 (也就是对于" (∈ $n $NN) "的" (^ $f $n)
              "). (换言之, " $CCCC "是从自然数在加法下的幺半群" (tu0 $NN $+:id $0) "得到的范畴.)")
          (Li (^ $FinSet (&-> $bull $bull)) ", 即有限函数的范畴, 是一个函子范畴! 它是"
              (FunCat (@-> $bull $bull) $FinSet) ", 其中" (&-> $bull $bull)
              "是具有两个对象以及它们之间的一个非恒等箭头的范畴.")
          (Li "正如你所看到的, 函子范畴有点像" (Q "图的范畴")
              ": 函子范畴的对象看起来像是形状由定义域范畴给出的图. "
              "请记住这一点; 它之后还会出现 (极限和余极限).")
          (Li "你可能会好奇: " $CCCC "-索引集合构成一个函子范畴吗? 先记住这个想法...")))
   (H3. #:id "sec-10.4" "完全的和忠实的函子")
   (P "我们提到过, 一个函子" (func $F $CCCC $DDDD) "确保在" $DDDD "之内有一个" $CCCC
      "的抽象副本. 但是, 如果我们想要让" $CCCC "的" (Em "更多") "内容在" $DDDD
      "之内可见, 该怎么办呢? " (TNote "原文此处的后一个" $DDDD "写作" $CCCC ", 应为笔误.")
      "我们可以通过强制要求函子不坍缩任何结构来引出更多的结构.")
   (P "注意到对于每个函子" (func $F $CCCC $DDDD) "以及" $CCCC "中的每对对象" (&cm $X $Y)
      ", 你都会得到一个函数" (&-> (appl $CCCC $X $Y) (appl $DDDD (: $F $X) (: $F $Y))) "."
      (Ul (Li "一个函子是" (Em "完全的") ", 如果这个函数是满射: 对于" $DDDD "中的任意态射"
              (Func (: $F $X) $f:hat (: $F $Y)) ", 都存在" $CCCC "中的一个态射"
              (Func $X $f $Y) "使得" (&= $f:hat (app $F $f)) ".")
          (Li "一个函子是" (Em "忠实的") ", 如果这个函数是单射: 对于" $CCCC "中的任意态射"
              (func (&cm $f $g) $X $Y) ", 如果作为" $DDDD "中的态射" (&-> (: $F $X) (: $F $Y))
              "有" (&= (: $F $f) (: $F $g)) ", 那么" (&= $f $g) "."))
      "特别地, 如果一个函子是" (Em "完全且忠实的") ", 那么每个函数"
      (&-> (appl $CCCC $X $Y) (appl $DDDD (: $F $X) (: $F $Y)))
      "都是双射, 这表明对于" $CCCC "的所有对象" (&cm $X $Y) "都有"
      (&cong (appl $DDDD (: $F $X) (: $F $Y)) (appl $CCCC $X $Y)) ".")
   (H3. #:id "sec-10.5" "集合的范畴")
   (P "与" (DefRef "2") "平行的朴素定义: 范畴" $Set "由以下部分构成:"
      (Ul (Li "对象: 所有集合的集合")
          (Li "态射: 元组" (tu0 $A $f $B) ", 其中" (&cm $A $B) "是集合, 而"
              (func $f $A $B) "是一个函数"))
      "显然这个定义行不通: 不存在所有集合的集合. "
      "我们终于不得不直面迄今为止被我们扫到地毯下面的集合论细枝末节. "
      "Russell有一个著名的证明, 即所有集合的总体并不构成一个集合; 它" (Q "太大了")
      ". 我们将采用一种在做高度范畴化的事情时已成为标准的出路: 假定存在一个"
      (Q "非常大的集合") ", 它包含" (Q "足够多的集合, 以至于看起来就像所有集合的集合")
      ". 这样的一个集合称为一个" (Em "Grothendieck宇宙")
      ". 我们在此不会给出正式的定义; 理解这些细节并不是必要的. "
      (Note "如果你感到好奇, 请参阅"
            (Href "https://ncatlab.org/nlab/show/Grothendieck+universe"
                  "nLab上关于Grothendieck宇宙的页面") ".")
      "就我们的目的而言, 唯一要紧的是每个Grothendieck宇宙" $UUUU "都是ZFC的一个模型, 因此"
      (Q "看起来就像所有集合的集合") ". 从现在开始, 我们假定以下公理.")
   ((Env "公理" "10.5.1")
    "存在一个Grothendieck宇宙" $UUUU ".")
   (P "集合" $UUUU "将集合的世界一分为二:"
      (Ul (Li "一边是满足" (∈ $X $UUUU) "的集合" $X ". 这些集合" (Q "小到足以装进" $UUUU)
              ", 即所谓的" (Em $UUUU "-小的") "集合.")
          (Li "另一边是满足" (&!in $X $UUUU) "的集合" $X ". 这些集合" (Q "太大而装不下")
              ", 即所谓的" (Em $UUUU "-大的") "集合.")))
   (P "关键点在于, 尽管我们不能定义" (Em "所有") "集合的范畴, 但是我们可以定义"
      (Em $UUUU "-小的") "集合的范畴.")
   ((Def "34" (list "(" $UUUU "-小的)集合的范畴"))
    $Set "是这样一个范畴, 其"
    (Ul (Li "对象是" $UUUU "的元素, 也就是" $UUUU "-小的集合;")
        (Li "从" $X "到" $Y "的态射是函数" (func $f $X $Y) ".")))
   (P "正如集合可以是" $UUUU "-小的或者" $UUUU "-大的, 范畴也是如此. "
      "实际上, 范畴的" (Q "小") "有三个层级. 首先, 一个范畴可以完美地装进宇宙" $UUUU "之中.")
   ((Def "35")
    "一个范畴" $CCCC "是" (Em $UUUU "-小的") ", 如果其对象的集合和态射的集合都是" $UUUU "-小的.")
   (P "更一般地, 一个范畴可能太大而装不进" $UUUU ", 但可能对于任意两个对象, 这两个对象之间的"
      (Em "态射") "的总体确实装得进" $UUUU
      ". 直觉上, 这就像是在说, 如果你放大来看两个给定对象之间的态射, 那么这个范畴是" $UUUU
      "-小的; 因此这个条件被称为" (Q "局部") "小.")
   ((Def "36")
    "一个范畴" $CCCC "是" (Em $UUUU "-局部小的") ", 如果对于每对对象" (&cm $X $Y) ", 集合"
    (appl $CCCC $X $Y) "都是" $UUUU "-小的.")
   (P "最后, 如果一个范畴既不是小的, 也不是局部小的, 那么它就是" $UUUU "-大的.")
   (H4. #:id "sec-10.5.1" "作为范畴的索引集合论")
   (P "现在我们可以证明" $CCCC "-索引集合构成一个范畴, 只要我们取" $Set "为" $UUUU
      "-小的集合的范畴, 并且" $CCCC "是局部" $UUUU "-小的.")
   ((Def "37" (list $CCCC "-索引集合的范畴"))
    "令" $CCCC "是一个局部" $UUUU "-小的范畴. 那么" $CCCC
    "-索引集合以及它们之间的函数构成一个函子范畴" $PshC ".")
   ((Env "命题" "10.5.2")
    "令" $CCCC "是一个局部" $UUUU "-小的范畴. Yoneda嵌入定义了一个函子"
    (func $yo $CCCC $PshC) ", 并且这个函子是完全且忠实的.")
   (Proof
    "令" $X "和" $Y "是对象. 为了证明" $yo "是完全且忠实的, 我们必须证明"
    (&cong (appl $CCCC $X $Y) (appl $PshC (Yo $X) (Yo $Y))) "."
    (P "令" $X "和" $Y "是对象. 那么, 通过特化婴儿Yoneda引理, 我们有"
       (&cong (setE (&: $alpha (&=> (Yo $X) (Yo $Y)))) (app (app $yo $Y) $X))
       ". 根据函子范畴的定义, 我们立即得到"
       (&= (setE (&: $alpha (&=> (Yo $X) (Yo $Y)))) (appl $PshC (Yo $X) (Yo $Y)))
       "; 而根据" $yo "的定义, 我们有" (&= (app (app $yo $Y) $X) (appl $CCCC $X $Y)) "."))
   (H2. #:id "ch-11" "幺半范畴")
   (P (Note "感谢Jialu Bao的这一讲, 以及Shubh Agrawal的这些课堂笔记."))
   (H3. #:id "sec-11.1" "范畴化幺半群")
   (P "到目前为止, 我们一直在与使用定型规则规定的有类型PL打交道. "
      "我们使用范畴为其赋予语义, 并使用图来描绘这些范畴. "
      "现在我们将讨论带有资源的PL, 使用" (Em "幺半范畴")
      "为其赋予语义, 并使用弦图来描绘它们.")
   (P "首先, 让我们回忆一下幺半群的定义:")
   ((Def "38" "幺半群")
    "一个三元组" (tu0 $M $dot:id $e) "是一个幺半群, 如果它满足:"
    (Ol (Li (B "结合性") ": " (: $forall (∈ (&cm $x $y $z) $M) $.
                              (&= (&dot (@dot $x $y) $z) (&dot $x (@dot $y $z)))))
        (Li (B "单位元") ": " (: $forall (∈ $x $M) $.
                              (&= (&dot $e $x) $x (&dot $x $e))))))
   (P "我们已经见过一种范畴化幺半群的方式: 构造一个范畴, 它有一个对象, "
      "并且对于幺半群的每个元素有一个态射. 于是幺半群运算对应于顺序复合, "
      "而幺半群公理对应于范畴公理.")
   (P "如果我们换一种方式来范畴化幺半群, 即让" (Em "对象")
      "构成一个幺半群, 并且让幺半群运算对应于某种并行复合的概念, 那会怎么样呢? "
      "这样的范畴称为" (Em "幺半范畴") ". 幺半范畴是一个范畴" $CCCC "连同一个称为张量积的运算"
      $tensor:id "以及一个特异的对象" $I ". 于是公理被编码为相应的对象之间的某种关系. 正式地说:")
   ((Def "39" "幺半范畴")
    "一个范畴" $CCCC "是一个幺半范畴, 如果:"
    (Ol (Li "存在一个双函子" (func $tensor:id (&c* $CCCC $CCCC) $CCCC) ";")
        (Li "存在自然同构:"
            (Ul (Li (&: (al (&cm $A $B $C))
                        (&=> (&tensor $A (@tensor $B $C)) (&tensor (@tensor $A $B) $C))))
                (Li (&: (_ $lambda $A) (&=> (&tensor $I $A) $A)))
                (Li (&: (rh $A) (&=> $A (&tensor $A $I))))))
        (Li "使得以下的图交换: "
            (TNote "图中的" $alpha "和" $rho "的方向与上面第2条给出的方向相反, "
                   "应当理解为那里的同构的逆.")
            (CD 760 135
                `((a . ,(N 90 28 (&tensor (@ (&tensor (@tensor $A $B) $C)) $D) #:w 150))
                  (b . ,(N 380 28 (&tensor (@ (&tensor $A (@tensor $B $C))) $D) #:w 150))
                  (c . ,(N 660 28 (&tensor $A (@ (&tensor (@tensor $B $C) $D))) #:w 150))
                  (d . ,(N 90 110 (&tensor (@tensor $A $B) (@tensor $C $D)) #:w 150))
                  (e . ,(N 660 110 (&tensor $A (@ (&tensor $B (@tensor $C $D)))) #:w 150)))
                (E 'a 'b (&tensor (al (&cm $A $B $C)) (Id $D)) #:lw 120 #:d 15)
                (E 'b 'c (al (&cm $A (&tensor $B $C) $D)) #:lw 120 #:d 15)
                (E 'a 'd (al (&cm (&tensor $A $B) $C $D)) #:side -1 #:d 42 #:lw 100)
                (E 'c 'e (&tensor (Id $A) (al (&cm $B $C $D))) #:side 1 #:d 52 #:lw 100)
                (E 'd 'e (al (&cm $A $B (&tensor $C $D))) #:side 1 #:lw 120 #:d 15))
            (CD 460 130
                `((a . ,(N 70 28 (&tensor (@tensor $A $I) $B) #:w 100))
                  (b . ,(N 390 28 (&tensor $A (@tensor $I $B)) #:w 100))
                  (c . ,(N 230 110 (&tensor $A $B) #:w 60)))
                (E 'a 'b (al (&cm $A $I $B)) #:d 15)
                (E 'a 'c (&tensor (rh $A) (Id $B)) #:side 1 #:d 32)
                (E 'b 'c (&tensor (Id $A) (_ $lambda $B)) #:side -1 #:d 32)))))
   (P "这些图交换的条件通常简称为" (Q "相干条件")
      " (coherence conditions). 其直觉在于, 这三个自然同构需要彼此之间良好地相互作用, "
      "也就是说, 如果我们在对象之间取任意两条路径, 那么它们都是等价的. "
      "证明这两个图交换就足以证明" (Em "相干定理")
      " (coherence theorem), 它使得上述的概念变得精确.")
   (P "让我们来定义这个定义中的其他一些术语:")
   ((Def "40" "双函子")
    "一个从积范畴" (&c* $CCCC $CCCC) "到" $CCCC "的函子.")
   ((Def "41" "自然同构")
    "自然同构: 一个自然变换" (&: $eta (&=> $F $G)) "是一个自然同构, 如果对于每个对象"
    (∈ $X $CCCC) ", 分量" (_ $eta $X) "都是一个同构. 更具体地说, 对于" $CCCC "中的每个"
    (func $f $X $Y) ", 我们有以下的图:"
    (CD 280 200
        `((a . ,(N 60 45 (app $F $X))) (b . ,(N 220 45 (app $G $X)))
          (c . ,(N 60 155 (app $F $Y))) (d . ,(N 220 155 (app $G $Y))))
        (E 'a 'b (_ $eta $X) #:shift -5 #:bend -26 #:d 12)
        (E 'b 'a (_^ $eta $X $-1) #:shift -5 #:bend -26 #:d 14)
        (E 'c 'd (_ $eta $Y) #:shift -5 #:bend -26 #:d 12)
        (E 'd 'c (_^ $eta $Y $-1) #:shift -5 #:bend -26 #:d 14)
        (E 'a 'c (app $F $f) #:side 1 #:d 24) (E 'b 'd (app $G $f) #:side -1 #:d 24)))
   (P "有了这些, 我们现在可以定义如何将一个幺半群" (tu0 $M $dot:id $e) "变成一个幺半范畴:"
      (Ul (Li "对象是" $M "的元素.")
          (Li "态射只有每个对象上的恒等态射.")
          (Li "张量积" (&tensor $a $b) "是幺半群运算" (&dot $a $b) ".")
          (Li "态射上的张量积" (&tensor $f $g) "是平凡的, 因为" $f "和" $g
              "都是恒等态射; 因此, 我们有"
              (&= (&tensor (Id $A) (Id $B)) (Id (&tensor $A $B))) ".")
          (Li "我们必须证明" $tensor:id "定义了一个函子. 根据上述定义, 它显然尊重恒等. "
              "证明它尊重复合就相当于证明以下等式: "
              (&= (&compose (@tensor $f_1 $f_2) (@tensor $g_1 $g_2))
                  (&tensor (@compose $f_1 $g_1) (@compose $f_2 $g_2)))
              ". 它成立是因为所有的态射都是恒等态射.")
          (Li "根据幺半群公理, 我们需要在其间定义自然变换的那些对象恰好是相等的, "
              "所以我们只需将这些变换的每个分量定义为恒等.")))
   (H3. #:id "sec-11.2" "弦图")
   (P "在弦图中, 我们用线来表示对象, 用盒子来表示态射 (包括恒等态射). "
      "顺序复合对应于用线将盒子连接起来. 对象的张量积对应于将线彼此并排放置, "
      "而态射的张量积就是将盒子彼此并排放置. "
      (TNote "原文此处写作" (Q "线的张量积") ", 应为笔误.")
      "幺半单位对应于一条不必画出的" (Q "幻影线") "."
      (LawTable
       (Row (B "概念") (B "弦图"))
       (Row (Span "对象" $X)
            (diagram 60 50 (wire 30 5 30 45) (lab 42 36 $X)))
       (Row (Span "态射" (func $f $X $Y))
            (diagram 70 80 (mor 35 40 $f #:in $X #:out $Y)))
       (Row (Span "张量" (&tensor $X $Y))
            (diagram 90 50 (wire 25 5 25 45) (lab 37 36 $X) (wire 55 5 55 45) (lab 67 36 $Y)))
       (Row (Span "张量" (&tensor $f $g))
            (diagram 120 80 (mor 30 40 $f #:in $X #:out $Y) (mor 80 40 $g #:in $Z #:out $W)))
       (Row (Span "单位" $I)
            (diagram 80 50 (dbox 15 8 50 34)))
       (Row (Span "恒等态射" (Id $X))
            (diagram 150 80 (mor 30 40 $id #:in $X #:out $X)
                     (:math 78 40 #:w 30 "或")
                     (wire 115 12 115 68) (lab 127 58 $X)))))
   (P "许多定律对应于关于图的极其直觉性的事实:"
      (LawTable
       (Row (B "对象的同构") (B "图的相等"))
       (Row (&cong (&tensor $I $X) $X (&tensor $X $I))
            (diagram 230 80
                     (dbox 10 10 26 44) (wire 50 8 50 56) (lab 50 68 $X)
                     (eqsign 80 32) (wire 110 8 110 56) (lab 110 68 $X)
                     (eqsign 140 32) (wire 170 8 170 56) (lab 170 68 $X)
                     (dbox 184 10 26 44)))
       (Row (&cong (&tensor (@tensor $X $Y) $Z) (&tensor $X (@tensor $Y $Z)))
            (diagram 260 85
                     (dbox 12 6 48 52) (wire 26 10 26 54) (wire 46 10 46 54) (wire 80 6 80 58)
                     (lab 26 72 $X) (lab 46 72 $Y) (lab 80 72 $Z)
                     (eqsign 120 32)
                     (wire 160 6 160 58) (dbox 180 6 48 52) (wire 194 10 194 54) (wire 214 10 214 54)
                     (lab 160 72 $X) (lab 194 72 $Y) (lab 214 72 $Z))))
      (Br)
      (LawTable
       (Row (B "态射的相等") (B "图的相等"))
       (Row (&= (&compose (@compose $f $g) $h) (&compose $f (@compose $g $h)))
            (diagram 200 175
                     (wire 50 4 50 21) (sbox 50 32 $f) (wire 50 43 50 70) (sbox 50 81 $g)
                     (wire 50 92 50 125) (sbox 50 136 $h) (wire 50 147 50 170)
                     (dbox 26 12 48 90)
                     (eqsign 100 84)
                     (wire 150 4 150 27) (sbox 150 38 $f) (wire 150 49 150 80) (sbox 150 91 $g)
                     (wire 150 102 150 127) (sbox 150 138 $h) (wire 150 149 150 170)
                     (dbox 126 70 48 90)))
       (Row (&= (&compose $id $f) $f (&compose $f $id))
            (diagram 240 120
                     (wire 40 8 40 24) (sbox 40 35 $id) (wire 40 46 40 70) (sbox 40 81 $f)
                     (wire 40 92 40 110)
                     (eqsign 80 58)
                     (mor 120 58 $f)
                     (eqsign 160 58)
                     (wire 200 8 200 24) (sbox 200 35 $f) (wire 200 46 200 70) (sbox 200 81 $id)
                     (wire 200 92 200 110)))
       (Row (&= (&tensor (@tensor $f $g) $h) (&tensor $f (@tensor $g $h)))
            (diagram 340 80
                     (dbox 10 14 84 52) (mor 32 40 $f #:len 24) (mor 72 40 $g #:len 24)
                     (mor 120 40 $h #:len 24)
                     (eqsign 165 40)
                     (mor 210 40 $f #:len 24)
                     (dbox 236 14 84 52) (mor 258 40 $g #:len 24) (mor 298 40 $h #:len 24))))
      (TNote "表中第一行的弦图, 原文自下而上依次画作" (&cm $f $g $h)
             ", 与弦图自下而上阅读的约定以及表中第二行不符, 应为笔误, 这里改为自下而上依次为"
             (&cm $h $g $f) "."))
   (P "在任何幺半范畴中, 我们都有" (Q "生成对象和生成态射")
      "的概念, 它们不能被分解为其他对象的张量积; 于是整个范畴由取所有可能的张量积形成.")
   (H3. #:id "sec-11.3" "例子: 实数")
   (P "考虑被视为范畴的实数的预序. 我们可以将对象上的张量积定义为加法, 并将幺半单位定义为" $0
      ". 给定两个态射" (&cm (&-> $n_1 $n_2) (&-> $m_1 $m_2)) ", 其张量积是态射"
      (&-> (&+ $n_1 $m_1) (&+ $n_2 $m_2)) ", 根据加法的单调性, 我们知道它是存在的. "
      "和幺半群的例子类似, 自然同构的每个分量都是恒等, 因为相应的对象是相等的.")
   (P "我们也可以使用弦图来证明关于这个预序的事实. 这里, 我们有表示"
      (&<= (&+ $v $x) $y) ", " (&<= (&+ $w $u) (&+ $x $z)) ", "
      (&<= $t (&+ $v $w)) "的证明的图. 然后我们可以将这些盒子用线连接起来, 以得到"
      (&<= (&+ $t $u) (&+ $y $z)) "的一个证明:"
      (diagram 480 240
               ;v + x <= y
               (sbox 40 80 #:w 36 #:h 30) (wire 40 65 40 35) (lab 40 23 $y)
               (wire 32 95 32 122) (lab 32 134 $v) (wire 48 95 48 122) (lab 48 134 $x)
               ;w + u <= x + z
               (sbox 125 80 #:w 36 #:h 30) (wire 117 65 117 35) (lab 117 23 $x)
               (wire 133 65 133 35) (lab 133 23 $z)
               (wire 117 95 117 122) (lab 117 134 $w) (wire 133 95 133 122) (lab 133 134 $u)
               ;t <= v + w
               (sbox 210 80 #:w 36 #:h 30) (wire 202 65 202 35) (lab 202 23 $v)
               (wire 218 65 218 35) (lab 218 23 $w)
               (wire 210 95 210 122) (lab 210 134 $t)
               ;the composite
               (sbox 350 58 #:w 44 #:h 24) (wire 350 46 350 25) (lab 350 13 $y)
               (sbox 400 118 #:w 60 #:h 24) (wire 415 106 415 25) (lab 415 13 $z)
               (sbox 345 180 #:w 44 #:h 24) (wire 345 192 345 215) (lab 345 227 $t)
               (:path "M 333 168 C 306 135 306 105 338 70") (lab 301 119 $v)
               (wire 362 70 385 106) (lab 387 86 $x)
               (wire 357 168 385 130) (lab 385 154 $w)
               (wire 415 130 415 215) (lab 415 227 $u)))
   (H3. #:id "sec-11.4" "例子: 笛卡尔范畴")
   (P "如果" $CCCC "具有积" $times:id "和终对象" $T ", 那么这就构成了一个幺半范畴, 其中"
      (&= $tensor:id $times:id) "而" (&= $I $T) ".")
   (P "结合性的自然同构在作业1中证明过了: "
      (&= $alpha (Tup2 (Tup2 $pi_1 (&compose $pi_1 $pi_2)) (&compose $pi_2 $pi_2)))
      ". 我们也有" (&= $lambda $pi_2) "和" (&= $rho (Tup2 (Id $A) $star)) ". "
      (TNote "原文此处写作" (&= $lambda $pi_1) "和" (&= $rho (Tup2 $star (Id $A)))
             ", 与" (DefRef "39") "中" $lambda "和" $rho "的类型不符, 应为笔误."))
   (P "从有类型PL的视角来看, 我们曾经有操作积和终对象的规则. "
      "然后我们可以使用这些规则来构造更复杂的项. 例如, 我们可能会问, 给定项"
      (!- (&: $x $A) (&: $M $B)) "和"
      (!- (&: (Tup2 $x $y) (&c* $A $B)) (&: $N $C)) ", 我们如何构造一个项" $T "使得"
      (!- (&: $x $A) (&: $T $C)) "? 我们可以用我们的项语言做到这一点. "
      "我们也可以用弦图做到这一点:"
      (diagram 400 210
               (sbox 40 100 $M #:w 34 #:h 34) (wire 40 83 40 50) (lab 40 38 $B)
               (wire 40 117 40 150) (lab 40 162 $A)
               (sbox 140 100 $N #:w 38 #:h 34) (wire 140 83 140 50) (lab 140 38 $C)
               (wire 131 117 131 150) (lab 131 162 $A) (wire 149 117 149 150) (lab 149 162 $B)
               (sbox 300 55 $N #:w 38 #:h 30) (wire 300 40 300 18)
               (sbox 335 110 $M #:w 32 #:h 26) (wire 310 70 335 97) (lab 340 80 $B)
               (:dot 305 158 #:r 3.5) (wire 305 158 305 185) (lab 305 197 $A)
               (leg 305 158 335 123)
               (:path "M 305 158 C 270 156 270 110 290 70") (lab 265 105 $A)))
   (P "这么做需要一个" (Em "复制") "运算, 它允许我们复制" $A ".")
   (H3. #:id "sec-11.5" "附加结构")
   (H4. #:id "sec-11.5.1" "对称性")
   (P "注意到在给出的两个例子中, 张量积都是交换的. 使此成立的范畴称为" (Em "对称幺半范畴")
      ", 它们配备有一个附加的自然变换" (&: $gamma (&=> (&tensor $A $B) (&tensor $B $A)))
      ". 我们得到以下定律:"
      (diagram 460 150
               (wire 30 10 60 70) (wire 60 10 30 70) (wire 30 70 60 130) (wire 60 70 30 130)
               (eqsign 90 70)
               (wire 120 10 120 130) (wire 145 10 145 130)
               ;naturality
               (wire 250 10 290 75) (wire 290 10 250 75)
               (wire 250 75 250 130) (sbox 290 92 #:w 24 #:h 22) (wire 290 75 290 81)
               (wire 290 103 290 130)
               (eqsign 330 70)
               (wire 370 130 410 65) (wire 410 130 370 65)
               (wire 410 65 410 10) (sbox 370 48 #:w 24 #:h 22) (wire 370 65 370 59)
               (wire 370 37 370 10)))
   (H4. #:id "sec-11.5.2" "复制与丢弃")
   (P "为了编码我们期望在带有序对和单位的STLC中有的所有相同的运算, 我们需要一个复制运算. "
      "复制运算是对于每个" $A "的一个态射" (&-> $A (&tensor $A $A))
      ". 一般而言, 幺半范畴并不总是有复制运算. 这对应于将幺半范畴视为表示资源的直觉" --
      "如果我们的资源可以被复制, 那么我们的范畴就会有一个复制子 (copier). 如果不能, 那就没有.")
   (P "通常, 当我们有一个复制运算时, 我们也有一个丢弃运算" (&-> $A $I)
      ". 这些运算将满足以下规则:"
      (diagram 460 380
               ;coassociativity
               (copy 45 80 #:d 20 #:h 28) (wire 25 52 25 18)
               (copy 65 52 #:d 16 #:h 34 #:stem 0)
               (eqsign 105 70)
               (copy 165 80 #:d 20 #:h 28) (wire 185 52 185 18)
               (copy 145 52 #:d 16 #:h 34 #:stem 0)
               ;cocommutativity
               (copy 290 75 #:d 15 #:h 20 #:stem 37)
               (wire 275 55 305 18) (wire 305 55 275 18)
               (eqsign 335 70)
               (copy 380 65 #:d 18 #:h 47 #:stem 47)
               ;copying a tensor
               (copy 45 190 #:d 20 #:h 40) (lab 45 236 (&tensor $X $Y))
               (eqsign 95 185)
               (G (:dot 145 190 #:r 3.5) (wire 145 190 145 222) (lab 145 236 $X)
                  (leg 145 190 128 150) (leg 145 190 188 150))
               (G (:dot 178 190 #:r 3.5) (wire 178 190 178 222) (lab 178 236 $Y)
                  (leg 178 190 152 150) (leg 178 190 212 150))
               ;counit
               (copy 290 190 #:d 18 #:h 34) (:dot 272 156 #:r 3.5)
               (eqsign 330 185)
               (wire 355 150 355 222)
               (eqsign 380 185)
               (copy 420 190 #:d 18 #:h 34) (:dot 438 156 #:r 3.5)
               ;discarding a tensor
               (discard 45 295 45) (lab 45 354 (&tensor $X $Y))
               (eqsign 95 318)
               (discard 145 295 45) (lab 145 354 $X)
               (discard 178 295 45) (lab 178 354 $Y)))
   (H2. #:id "ch-12" "极限与余极限")
   (P "到目前为止, 我们一直在构建一部" (Q "范畴论词典")
      ", 它收录了范畴可能具有的, 使其成为编程语言的有用模型的结构. "
      "范畴论的积让我们可以建模编程语言中的积, 指数对象让我们可以建模高阶函数. "
      "极限与余极限将这些想法推向极致: 我们将会看到, "
      "一个具有极限和余极限的范畴拥有丰富的泛构造词汇, 积和指数对象不过是其中的特殊情形. "
      "极限与余极限的用处在于其一般性, 既体现在它们给你的构造的种类上, "
      "也体现在它们的刻画方式上. 我们将会看到, 极限会由于某些函子的存在而被" (Em "保持")
      "或者" (Em "创造") ", 这使得我们能够以相对较少的工作来刻画大量的范畴论结构.")
   (P "作为极限如何推广积的一个例子, 令"
      (MB (&= $Point (setE (&: $x $RR) (&: $y $RR) (&: $z $RR))))
      "这引出了索引积的想法.")
   ((Def "42" "索引积")
    "令" (Fam $X_i $I) "是范畴" $CCCC "的一个" $I "-索引的对象族. " (Fam $X_i $I) "的一个"
    (Em "索引积") "由一个对象" $P "和一个态射族" (Fam (func $pi_i $P $X_i) $I)
    "构成, 满足以下的泛性质: 对于任意的对象" $Y "和任意的态射族" (Fam (func $f_i $Y $X_i) $I)
    ", 都存在唯一的态射" (func (_ (ang0 $f_i) (∈ $i $I)) $Y $P) ", 使得对于" $I "中所有的"
    $i "都有" (&= (&compose $pi_i (_ (ang0 $f_i) (∈ $i $I))) $f_i) ".")
   (P "尽管记录通常是有限的, 索引积的定义对于无限积也同样适用. 例如,")
   ((Env "命题" "12.0.1")
    $1 "是自然数在整除关系下的范畴中" (_ (@ $k) (∈ $k $NN)) "的索引积.")
   (P "更一般地, 预序中的索引积就像下确界.")
   (P "索引积在某种意义上是映入一个对象元组的" (Q "最大的") "方式. 例如, " $Point
      "的积是填补这个图中的问号的" (Q "最大的") "方式:"
      (CD 280 115
          `((p . ,(N 140 20 $q? #:w 20)) (a . ,(N 40 95 $RR #:w 26))
            (b . ,(N 140 95 $RR #:w 26)) (c . ,(N 240 95 $RR #:w 26)))
          (E 'p 'a $q? #:side 1) (E 'p 'b $q? #:side -1 #:d 10) (E 'p 'c $q? #:side -1))
      "类似地, " $1 "是填补这个图中的问号的" (Q "最大的") "方式:"
      (CD 380 115
          `((p . ,(N 140 95 $q? #:w 20)) (a . ,(N 40 20 $1 #:w 26))
            (b . ,(N 140 20 $2 #:w 26)) (c . ,(N 240 20 $3 #:w 26)) (d . ,(N 340 20 $..h #:w 26)))
          (E 'p 'a $q? #:side -1) (E 'p 'b $q? #:side -1 #:d 10) (E 'p 'c $q? #:side -1)
          (E 'p 'd $q? #:side 1)))
   (P "所有这些图都是" (Q "离散的")
      ": 它们仅由对象构成, 没有态射将其连接. 更一般地, 我们可以问, "
      "是否有可能找到映入一个由对象和态射共同构成的任意的图的最大的方式. 这称为一个"
      (Em "极限") ".")
   (P "为了更精确地说明这一点, 给出图是什么的正式定义会很有用:")
   ((Def "43" "图")
    "对于两个范畴" $IIII "和" $CCCC ", 一个" (Em "形状为" $IIII "的图") "是一个函子"
    (func $F $IIII $CCCC) ". 范畴" $IIII "称为这个" (Em "图的形状") ".")
   (P "一个图的形状通常是一个只有少量对象和态射的简单范畴. 例如, 我们可以考虑"
      (&= $IIII $two) "; 那么, 某个范畴" $CCCC "中形状为" $IIII "的图会挑选出" $CCCC
      "中的一对对象. 以下是图的一个简单例子:"
      (CD 260 270
          `((I . ,(N 40 45 $IIII)) (C . ,(N 40 190 $CCCC))
            (P . ,(N 150 155 $P #:w 18 #:h 16)) (X . ,(N 115 220 $X #:w 18 #:h 16))
            (Y . ,(N 185 220 $Y #:w 18 #:h 16)))
          (E 'P 'X $f #:side 1 #:d 11) (E 'P 'Y $g #:side -1 #:d 11)
          (Draw color-heads
                (:ellipse 150 45 70 32) (:dot 115 52 #:r 3) (:dot 185 52 #:r 3)
                (:math 115 34 #:w 30 $L) (:math 185 34 #:w 30 $R)
                (:ellipse 150 190 90 68)
                (:carrow red "M 113 60 C 92 105 88 160 106 208")
                (:carrow red "M 187 60 C 208 105 212 160 194 208")
                (:math 220 98 #:w 30 #:color red $D))))
   (P "极限的核心想法在于, 它是" (Q "映入一个图") "的最大的方式. 将其形式化的方法是通过"
      (Em "锥") "的概念:")
   ((Def "44" "锥")
    "令" (func $D $IIII $CCCC) "是范畴" $CCCC "中一个形状为" $IIII "的图. " $D "上的一个"
    (Em "锥") "是一个序对" (tu0 $P $p) ", 其中" $P "是" $CCCC "的一个对象, 而" $p
    "是一个态射族" (Fam (func $p_i $P $D:i)) ", 使得对于" $IIII "的所有态射" (func $f $i $j)
    "都有" (&= (&compose $D:f $p_i) $p_j) ".")
   (P "在考虑其中带有态射的更有意思的形状之前, 让我们先对于形状" (&= $IIII $two)
      "的简单的图来理解这个定义. 在上面的例子图中, 元组" (tu0 $P $p) "是一个锥, 其中"
      (&= (_ $p $L) $f) "而" (&= (_ $p $R) $g) ".")
   (P "锥构成一个范畴:")
   ((Def "45" "锥的态射")
    "令" (func $D $IIII $CCCC) "是范畴" $CCCC "中一个形状为" $IIII "的图. 令" (tu0 $P $p) "和"
    (tu0 $Q $q) "是" $D "上的两个锥. 一个" (Em "从" (tu0 $P $p) "到" (tu0 $Q $q) "的锥的态射")
    "是一个态射" (func $f $P $Q) ", 使得对于所有的" (∈ $i $IIII) "都有"
    (&= $p_i (&compose $q_i $f)) ".")
   (P "锥的态射可以被可视化为一种三维棱柱:"
      (CD 300 215
          `((P . ,(N 45 25 $P #:w 22)) (Q . ,(N 255 25 $Q #:w 22))
            (i . ,(N 150 105 $D:i #:w 40)) (j . ,(N 150 190 $D:j #:w 40)))
          (E 'P 'Q $f) (E 'P 'i $p_i #:side -1) (E 'Q 'i $q_i #:side 1)
          (E 'P 'j $p_j #:side 1 #:d 14) (E 'Q 'j $q_j #:side -1 #:d 14) (E 'i 'j))
      "在这个棱柱的底部, 我们画出了图" $D "的一部分. 棱柱的" (Q "左下面") "是锥" (tu0 $P $p)
      "; " (Q "右下面") "是锥" (tu0 $Q $q) ". 一个从" (tu0 $P $p) "到" (tu0 $Q $q)
      "的锥的态射是一个如图所示的态射" (func $f $P $Q) ", 它使得棱柱中所有的三角形交换.")
   (P "考察图" $D "的特定选择可以恢复我们之前画的那些种类的图形. 例如, 设" $D "是两个对象" $X "和"
      $Y "上的离散的图. 于是一个锥" (tu0 $P $p) "是一个具有如下形状的图:"
      (CD 260 110
          `((P . ,(N 130 20 $P #:w 24)) (X . ,(N 40 90 $X #:w 24)) (Y . ,(N 220 90 $Y #:w 24)))
          (E 'P 'X $p_1 #:side 1) (E 'P 'Y $p_2 #:side -1))
      "而一个从这样的锥" (tu0 $P $p) "到另一个锥" (tu0 $Q $q) "的态射是一个具有如下形状的图:"
      (CD 280 185
          `((P . ,(N 40 25 $P #:w 22)) (Q . ,(N 240 25 $Q #:w 22))
            (i . ,(N 140 95 $X #:w 22)) (j . ,(N 140 165 $Y #:w 22)))
          (E 'P 'Q $f) (E 'P 'i $p_i #:side -1) (E 'Q 'i $q_i #:side 1)
          (E 'P 'j $p_j #:side 1 #:d 14) (E 'Q 'j $q_j #:side -1 #:d 14))
      "现在想象抓住对象" $P "并" (Q "将其向右上方拖动") ", 直到它与涉及" (&cm $Q $X $Y)
      "的三角形处于同一平面:"
      (CD 300 240
          `((P . ,(N 230 25 $P #:w 22)) (Q . ,(N 145 95 $Q #:w 22))
            (i . ,(N 60 160 $X #:w 22)) (j . ,(N 60 220 $Y #:w 22)))
          (E 'P 'Q $f #:side -1)
          (E 'P 'i $p_i #:side 1 #:bend 50 #:shift 7)
          (E 'Q 'i $q_i #:side 1)
          (E 'Q 'j $q_j #:side -1)
          (E 'P 'j $p_j #:side -1 #:bend -80 #:shift -7))
      "希望这个图看起来很眼熟: 在相差一个旋转的意义下, 它就是我们在考察积的泛性质时画的那种图.")
   (P "合在一起, 一个图" $D "上的锥以及它们之间的态射构成一个范畴:")
   ((Def "46" "锥的范畴")
    "令" (func $D $IIII $CCCC) "是范畴" $CCCC "中一个形状为" $IIII "的图. " $D
    "上的锥的范畴, 记作" (app $Cone $D) ", 是这样一个范畴, 其对象是" $D
    "上的锥, 其态射是锥的态射. (因为锥的态射只不过是满足特定性质的" $CCCC
    "的态射, 所以锥的态射的复合以及锥的恒等态射的定义都继承自" $CCCC "中的复合与恒等.)")
   (P "锥的范畴的设计使其能够刻画映入一个图的所有方式. 回忆一下我们的动机, "
      "即一个极限应该是映入一个图的最大的方式. 这暗示了我们的最终定义: 一个范畴中" (Q "最大的")
      "对象是终对象.")
   ((Def "47" "极限")
    "令" (func $D $IIII $CCCC) "是范畴" $CCCC "中一个形状为" $IIII "的图. " $D "的一个"
    (Em "极限") "是" (app $Cone $D) "中的一个终对象.")
   (P "现在我们可以看出, 积是如何作为形状" (&= $IIII $two)
      "的锥的范畴中的终对象的. 在这个范畴中, 对象看起来像是这样: "
      (TNote "原文此处之后没有给出图."))
   (H3. #:id "sec-12.1" "极限的例子")
   (P "我们已经在作业中见过两个极限的例子了."
      (Ul (Li "给定两个态射" (: (Func $X $f $Z) (^^ $<- (: (Mspace #:attr* '((width "0.3em"))) $g
                                                       (Mspace #:attr* '((width "0.3em"))))) $Y)
              ", " (Em "拉回") "是映入" (&cm $f $g)
              "的最大的方式, 换言之即填补这个图中的问号的最大的方式:"
              (CD 240 120
                  `((a . ,(N 50 25 $q? #:w 24)) (b . ,(N 190 25 $Y #:w 24))
                    (c . ,(N 50 95 $X #:w 24)) (d . ,(N 190 95 $Z #:w 24)))
                  (E 'a 'b $q?) (E 'a 'c $q? #:side 1) (E 'b 'd $g) (E 'c 'd $f #:side 1))
              "明确地说, 一个拉回是一个三元组" (tu0 $W $p $q) ", 其中" (func $p $W $X) "且"
              (func $q $W $Y) "且" (&= (: $f $p) (: $g $q))
              ", 满足以下的泛性质: 对于任意其他的三元组" (tu0 $W^ $p^ $q^) ", 其中"
              (func $p^ $W^ $X) "且" (func $q^ $W^ $Y) "且" (&= (: $f $p^) (: $g $q^))
              ", 都存在唯一的态射" (func $w $W^ $W) "使得" (&= (: $p $w) $p^) "且"
              (&= (: $q $w) $q^) ". "
              (TNote "下图中左侧的弯箭头, 原文标作" $q ", 应为笔误, 这里改为" $p^ ".")
              (CD 320 210
                  `((o . ,(N 45 30 $W^ #:w 24)) (a . ,(N 150 105 $W #:w 24))
                    (b . ,(N 280 105 $Y #:w 24)) (c . ,(N 150 185 $X #:w 24))
                    (d . ,(N 280 185 $Z #:w 24)))
                  (E 'o 'a $w) (E 'a 'b $q) (E 'a 'c $p #:side 1) (E 'b 'd $g)
                  (E 'c 'd $f #:side 1)
                  (E 'o 'b $q^ #:bend -55 #:shift -6) (E 'o 'c $p^ #:side 1 #:bend 55 #:shift 6)))
          (Li "给定两个态射" (Parallel $X $f $g $Y) ", 它们的" (Em "等化子") "是映入" (&cm $f $g)
              "的最大的方式, 换言之即填补这个图中的问号的最大的方式:"
              (CD 260 125
                  `((p . ,(N 130 20 $q? #:w 24)) (X . ,(N 40 95 $X #:w 24))
                    (Y . ,(N 220 95 $Y #:w 24)))
                  (E 'p 'X $q? #:side 1) (E 'p 'Y $q? #:side -1)
                  (E 'X 'Y $f #:shift -4) (E 'X 'Y $g #:side 1 #:shift 4))
              "明确地说, 等化子是一个三元组" (tu0 $W $p $q) ", 其中" (func $p $W $X) "且"
              (func $q $W $Y) "且" (&= (: $f $p) $q) "且" (&= (: $g $p) $q)
              ", 满足以下的泛性质: 对于任意其他的三元组" (tu0 $W^ $p^ $q^) ", 其中"
              (func $p^ $W^ $X) "且" (func $q^ $W^ $Y) "且" (&= (: $f $p^) $q^) "且"
              (&= (: $g $p^) $q^) ", 都存在唯一的" (func $w $W^ $W) "使得"
              (&= (: $p $w) $p^) "且" (&= (: $q $w) $q^) "."
              (CD 300 200
                  `((o . ,(N 150 22 $W^ #:w 24)) (p . ,(N 150 95 $W #:w 24))
                    (X . ,(N 50 170 $X #:w 24)) (Y . ,(N 250 170 $Y #:w 24)))
                  (E 'o 'p $w)
                  (E 'p 'X $p #:side 1) (E 'p 'Y $q #:side -1)
                  (E 'X 'Y $f #:shift -4) (E 'X 'Y $g #:side 1 #:shift 4)
                  (E 'o 'X $p^ #:side 1 #:bend 55 #:shift 6)
                  (E 'o 'Y $q^ #:side -1 #:bend -55 #:shift -6))
              "这个定义可以稍微简化一下: 注意到在三元组" (tu0 $W $p $q) "中, 态射" $q
              "被迫为" (: $f $p) ". 所以可以等价地说, 一个等化子是一个满足"
              (&= (: $f $p) (: $g $p)) "的二元组" (tu0 $W $p)
              ", 它满足这样的泛性质: 对于任意其他的满足" (&= (: $f $p^) (: $g $p^)) "的"
              (tu0 $W^ $p^) ", 都存在唯一的" (func $w $W^ $W) "使得" (&= (: $p $w) $p^)
              "且" (&= (: $q $w) $q^) ". "
              (TNote "原文此处写作" (&= (: $w $p) $p^) "和" (&= (: $w $q) $q^)
                     ", 复合的顺序反了, 应为笔误.")
              (CD 320 120
                  `((o . ,(N 40 22 $W^ #:w 24)) (p . ,(N 40 92 $W #:w 24))
                    (X . ,(N 160 92 $X #:w 24)) (Y . ,(N 280 92 $Y #:w 24)))
                  (E 'o 'p $w #:side 1) (E 'o 'X $p^) (E 'p 'X $p #:side 1)
                  (E 'X 'Y $f #:shift -4) (E 'X 'Y $g #:side 1 #:shift 4))))
      "等化子看起来像是一个精化类型:"
      (MB (split8 (Txt (Parallel $X $f $g $Y) "&nbsp;的等化子")
                  $squig
                  (setI (&: $x $X) (&= (app $f $x) (app $g $x)))))
      "拉回看起来像是一个" (Q "纤维积") ":"
      (let ()
        (define (hatch x y)
          (G #:attr* `((stroke ,blue))
             (:line (pt (+ x 2) (+ y 38)) (pt (+ x 12) (+ y 48)))
             (:line (pt (+ x 2) (+ y 26)) (pt (+ x 24) (+ y 48)))
             (:line (pt (+ x 2) (+ y 14)) (pt (+ x 36) (+ y 48)))
             (:line (pt (+ x 2) (+ y 2)) (pt (+ x 48) (+ y 48)))
             (:line (pt (+ x 14) (+ y 2)) (pt (+ x 48) (+ y 36)))
             (:line (pt (+ x 26) (+ y 2)) (pt (+ x 48) (+ y 24)))
             (:line (pt (+ x 38) (+ y 2)) (pt (+ x 48) (+ y 12)))))
        (diagram 370 320
                 ;g : Y -> Z
                 (:math 30 18 #:w 24 $Z) (:math 120 18 #:w 24 $Y)
                 (:arrow (pt 104 18) (pt 46 18)) (:math 75 8 #:w 24 #:h 20 $g)
                 (:line (pt 120 40) (pt 120 190))
                 (:dot 30 65) (:dot 30 115) (:dot 30 165)
                 (:path "M 120 40 L 38 65 L 120 90 L 38 115 L 120 140 L 38 165 L 120 190")
                 ;f : X -> Z
                 (:math 335 215 #:w 24 $X) (:math 335 295 #:w 24 $Z)
                 (:arrow (pt 335 230) (pt 335 278)) (:math 349 254 #:w 24 $f)
                 (:line (pt 145 215) (pt 295 215))
                 (:dot 170 295) (:dot 220 295) (:dot 270 295)
                 (:path "M 145 215 L 170 287 L 195 215 L 220 287 L 245 215 L 270 287 L 295 215")
                 ;the pullback
                 (:rect 145 140 50 50) (hatch 145 140)
                 (:rect 195 90 50 50) (hatch 195 90)
                 (:rect 245 40 50 50) (hatch 245 40)
                 (:math 300 116 #:w 100 #:color blue (Span (&cm $f $g) "的拉回")))))
   (P "有一种定义锥的等价方式, 它需要多一点点的机制.")
   ((Def "48")
    "给定范畴" $CCCC "的一个对象" $X ", 以及一个任意的范畴" $IIII ", "
    (Em "从" $IIII "到" $CCCC "的在" $X "处的常函子") ", 记作" (func (app $Delta $X) $IIII $CCCC)
    ", 是这样定义的函子: 在" $IIII "的对象" $i "上为" (&= (DeltaAt $X $i) $X)
    ", 在态射上为" (&= (DeltaAt $X (Func $i $f $j)) (Id $X)) ".")
   ((Env "命题" "12.1.1")
    (func $D $IIII $CCCC) "上的一个锥等价于一个序对" (tu0 $P $alpha) ", 其中" $P "是" $CCCC
    "的一个对象, 而" $alpha "是一个自然变换" (&=> (app $Delta $P) $D) ".")
   (Proof
    "展开定义, 自然变换" $alpha "是一个" $IIII "-索引的态射族"
    (Fam (func (al $i) (DeltaAt $P $i) $D:i)) ", 对于" $IIII "的所有态射" (Func $i $f $j)
    "都满足以下的自然性方块:"
    (CD 300 120
        `((a . ,(N 80 25 (DeltaAt $P $i) #:w 60)) (b . ,(N 230 25 $D:i #:w 40))
          (c . ,(N 80 95 (DeltaAt $P $j) #:w 60)) (d . ,(N 230 95 $D:j #:w 40)))
        (E 'a 'b (al $i)) (E 'c 'd (al $j) #:side 1)
        (E 'a 'c (DeltaAt $P $f) #:side 1 #:d 36) (E 'b 'd $D:f #:d 24))
    "但是根据" (app $Delta $P) "的定义, 有" (&= (DeltaAt $P $i) (DeltaAt $P $j) $P) "且"
    (&= (DeltaAt $P $f) (Id $P))
    ". 因此, 这个交换方块中左边的箭头是恒等, 而这个方块可以坍缩为以下的三角形, 它必须对于" $IIII
    "中所有的" (Func $i $f $j) "交换:"
    (CD 220 160
        `((P . ,(N 40 80 $P #:w 24)) (i . ,(N 150 20 $D:i #:w 40)) (j . ,(N 150 140 $D:j #:w 40)))
        (E 'P 'i (al $i)) (E 'P 'j (al $j) #:side 1) (E 'i 'j $D:f #:d 24))
    "因此, 自然变换" (&: $alpha (&=> (app $Delta $P) $D)) "相当于一个态射族"
    (Fam (func (al $i) $P $D:i)) ", 满足对于" $IIII "中所有的" (Func $i $f $j) "都有"
    (&= (&compose $D:f (al $i)) (al $j)) "的性质. 这恰好就是作为" $D "上的一个锥的性质.")
   (P "上次我们通过Yoneda引理看到, 一个" $CCCC "-索引集合" $P "的一个表示等价于"
      (: $int $P) "中的一个终对象, 其中" (: $int $P) "是" $P
      "的元素范畴. 这一事实提供了极限的一个有趣的等价定义:")
   ((Env "命题" "12.1.2")
    "令" $IIII "是一个" $UUUU "-小的范畴. 图" (func $D $IIII $CCCC) "的一个极限等价于由"
    (MB (&= (app $P $X) (Txt "自然变换&nbsp;" (&=> (app $Delta $X) $D) "&nbsp;的集合")))
    "定义的" $CCCC "-索引集合" $P "的一个表示.")
   (Proof
    $CCCC "-索引集合" $P "的设计使得" $D "上的锥的范畴等价于" $P
    "的元素范畴. 因此, 具有一个终锥就是具有这个元素范畴中的一个终对象, 而这等价于具有"
    $P "的一个表示.")
   (H4. #:id "sec-12.1.1" "一些重要的事实")
   ((Def "49" "极限的保持")
    "令" $CCCC "和" $DDDD "是范畴, 令" (func $F $CCCC $DDDD) ", 并令" (func $D $IIII $CCCC)
    "是" $CCCC "中的一个图. 设" $D "在" $CCCC "中具有极限" (tu0 $P $p) ". 那么, 函子" $F
    (Em "保持") "这个极限, 如果" $DDDD "中的图" (&= $D:tilde (&compose $F $D)) "具有极限"
    (tu0 (app $F $P) (Fam (func (app $F $p_i) (app $F $P) (app $F $D:i)))) ". "
    (TNote "原文此处的态射写作" (func (app $F $p_i) $P $D:i) ", 应为笔误. " (DefRef "50") "亦然."))
   ((Env "命题" "12.1.3")
    "Yoneda嵌入保持极限.")
   (P "如果" (DefRef "49") "的逆命题成立, 我们就说一个函子" (Em "反射") "极限.")
   ((Def "50" "极限的反射")
    "令" $CCCC "和" $DDDD "是范畴, 令" (func $F $CCCC $DDDD) ", 并令" (func $D $IIII $CCCC)
    "是" $CCCC "中的一个图. 令" (tu0 $P $p) "是" $CCCC "中的一个形状为" $D "的锥, 并设"
    (&= $D:tilde (&compose $F $D)) "在" $DDDD "中具有极限"
    (tu0 (app $F $P) (Fam (func (app $F $p_i) (app $F $P) (app $F $D:i))))
    ". 我们说这个极限被" (Em "反射") "到" $CCCC "中, 如果锥" (tu0 $P $p) "是" $CCCC
    "中的极限锥.")
   ((Env "命题" "12.1.4")
    "任何完全且忠实的函子都反射极限.")
   (H3. #:id "sec-12.2" "每个极限都是积的等化子")
   (P "我们已经见过两个重要的简单的图的例子: 没有非恒等态射的离散的图, "
      "以及恰有两个对象且其间恰有两个态射的等化子图. 它们单独来看都足够简单, "
      "但有趣而强大的是, " (Em "所有的极限都可以由这两种简单的图构建出来") ":")
   ((Env "定理" "12.2.1")
    "每个极限都是一个索引积的一个等化子.")
   (P "因此, 一个具有索引积和等化子的范畴具有所有的极限.")
   (H3. #:id "sec-12.3" "余极限")
   (P "余极限的本质基本上就是将极限的所有箭头的方向反转. 这乍看起来很简单, "
      "但令人惊讶的是, 余极限的行为与极限大不相同. 让我们快速地陈述相关的定义:")
   ((Def "51" "余锥")
    "令" (func $D $IIII $CCCC) "是范畴" $CCCC "中一个形状为" $IIII "的图. " $D "上的一个"
    (Em "余锥") "是一个序对" (tu0 $P $p) ", 其中" $P "是" $CCCC "的一个对象, 而" $p
    "是一个态射族" (Fam (func $p_i $D:i $P)) ", 使得对于" $IIII "的所有态射" (func $f $i $j)
    "都有" (&= (&compose $p_j $D:f) $p_i) ". "
    (TNote "原文此处写作" (&= (&compose $p_i $D:f) $p_j) ", 应为笔误."))
   ((Def "52" "余锥的态射")
    "令" (func $D $IIII $CCCC) "是范畴" $CCCC "中一个形状为" $IIII "的图. 令" (tu0 $P $p) "和"
    (tu0 $Q $q) "是" $D "上的两个余锥. 一个"
    (Em "从" (tu0 $P $p) "到" (tu0 $Q $q) "的余锥的态射")
    "是一个态射" (func $f $P $Q) ", 使得对于所有的" (∈ $i $IIII) "都有"
    (&= (&compose $f $p_i) $q_i) ".")
   (P "那么, 一个图" $D "的余锥的范畴记作" (app $CoCone $D) ", 与锥的范畴" (app $Cone $D)
      "的情形类似. " (TNote "原文从此处到" (DefRef "53") "将图写作" $DDDD
                          ", 这里与前文统一为" $D ".")
      "现在我们可以陈述余极限的定义:")
   ((Def "53" "余极限")
    "令" (func $D $IIII $CCCC) "是" $CCCC "中一个形状为" $IIII "的图. " $D "的一个" (Em "余极限")
    "是一个在" (app $CoCone $D) "中为始对象的余锥" (tu0 $P $p) ".")
   (P "有限集合中的两个例子:"
      (Ul (Li "余积, 最终成为" (Q "带标签的并") " (tagged unions).")
          (Li "余等化子不幸的是要棘手得多. 它最终成为一种" (Q "广义的商") ".")))
   ))
