#lang racket
(provide basic_cat.html)
(require SMathML "todo.rkt")
(define (&&= & x y)
  (&= (& x) (& y)))
(define $space:8ex (&space 8))
(define (wrap x)
  (: $space:8ex x $space:8ex))
(define $ker (Mi "ker"))
(define (&ker f) (app $ker f))
(define (ARROW . arg*)
  (apply : (map-toggle
            #f (curry ^^ $->)
            arg*)))
(define $exist! (Mo "&exist;!"))
(define (indexed s i I)
  (_ (@ (_ s i)) (∈ i I)))
(define $UnderBrace (Mo "&UnderBrace;"))
(define (UnderBrace X Y)
  (__ X (__ $UnderBrace Y)))
(define $phiv (Mi "&phiv;"))
(define $phiv^ (&prime $phiv))
(define (poly F x)
  (ap F (bra0 x)))
(define (make-cat str)
  (Mi str #:attr* '((mathvariant "script"))))
(define (make-cat0 str)
  (Mi str #:attr* '((mathvariant "bold"))))
(define catA (make-cat "A"))
(define Grp (make-cat0 "Grp"))
(define Ring (make-cat0 "Ring"))
(define Top (make-cat0 "Top"))
(define $Vect (make-cat0 "Vect"))
(define (Vect k) (_ $Vect k))
(define (&catA A B)
  (appl catA A B))
(define $ob (Mi "ob"))
(define (&ob A) (app $ob A))
(define $id (Mi "1"))
(define (&id A) (_ $id A))
(define $indiscrete $I)
(define (&indiscrete S)
  (app $indiscrete S))
(define $discrete $D)
(define (&discrete S)
  (app $discrete S))
(define Arrow
  (case-lambda
    ((f A B) (&: f (&-> A B)))
    ((A B) (&-> A B))))
(define $.*
  (set-compact (Mo ".")))
(define $o*
  (Mo "&otimes;" #:attr* '((largeop "false"))))
(define $->hk (Mo "&rarrhk;"))
(define-infix*
  (&->hk $->hk)
  (&o* $o*)
  (&.* $.*))
;diagrams
(define (diagram width height . svg*)
  (keyword-apply
   Svg
   '(#:attr*)
   `(((width ,(n2s width))
      (height ,(n2s height))
      (stroke "black")
      (style "display: block; margin: auto;")))
   (Defs arrow-head)
   svg*))
(define (:math p #:anchor [anchor "middle"] #:w [w 60] #:h [h 30] . x*)
  (define x (pt-x p))
  (define x0 (case anchor (("start") x) (("end") (- x w)) (else (- x (/ w 2)))))
  (define justify (case anchor (("start") "flex-start") (("end") "flex-end") (else "center")))
  `(foreignObject ((x ,(n2s x0))
                   (y ,(n2s (- (pt-y p) (/ h 2))))
                   (width ,(n2s w))
                   (height ,(n2s h)))
                  (div ((style ,(string-append
                                 "display: flex; align-items: center; height: 100%; "
                                 "white-space: nowrap; justify-content: "
                                 justify)))
                       . ,x*)))
(define (:edge from to #:start-gap [start-gap 18] #:end-gap [end-gap 18] #:dash? [dash? #f])
  (define u (vec-normalize (pt- to from)))
  (define line
    (:arrow (pt+ from (vec* start-gap u))
            (pt+ to (vec* (- end-gap) u))))
  (if dash? (set-attr* line 'stroke-dasharray "2 3") line))
(define (universal-diagram S i FS X f-kind
                           #:reverse? [reverse? #f]
                           #:source-kind [source-kind "函数"]
                           #:source-gap [source-gap 18])
  (define pS (pt 70 40))
  (define pF (pt 240 40))
  (define pX (pt 240 160))
  (define (edge from to #:start-gap [start-gap 18] #:end-gap [end-gap 18] #:dash? [dash? #f])
    (if reverse?
        (:edge to from #:start-gap end-gap #:end-gap start-gap #:dash? dash?)
        (:edge from to #:start-gap start-gap #:end-gap end-gap #:dash? dash?)))
  (diagram
   400 200
   (:math pS S)
   (:math pF #:w 80 FS)
   (:math pX (: $forall X))
   (edge pS pF #:start-gap source-gap #:end-gap 30)
   (:math (pt 155 26) i)
   (edge pS pX #:start-gap (+ source-gap 2) #:end-gap 22)
   (:math (pt 145 118) #:anchor "end" #:w 120 $forall source-kind $f)
   (edge pF pX #:dash? #t)
   (:math (pt 252 100) #:anchor "start" #:w 140 $exist! f-kind (OverBar $f))))
(define UMP:basis.svg
  (universal-diagram $S $i $V $W "线性"))
(define UMP:discrete.svg
  (universal-diagram $S $i (&discrete $S) $X "连续"))
(define UMP:indiscrete.svg
  (universal-diagram $S $i (&indiscrete $S) $X "连续" #:reverse? #t))
(define UMP:tensor.svg
  (universal-diagram (&c* $U $V) $b $T $W "线性"
                     #:source-kind "双线性" #:source-gap 30))
(define tensor-iso.svg
  (let ((pUV (pt 90 140))
        (pT (pt 240 40))
        (pT^ (pt 240 140))
        (pT2 (pt 240 240)))
    (diagram
     400 280
     (:math pUV (&c* $U $V))
     (:math pT $T)
     (:math pT^ $T^)
     (:math pT2 $T)
     (:edge pUV pT #:start-gap 30)
     (:math (pt 155 78) $b)
     (:edge pUV pT^ #:start-gap 38 #:end-gap 20)
     (:math (pt 168 126) $b^)
     (:edge pUV pT2 #:start-gap 30)
     (:math (pt 155 205) $b)
     (:edge pT pT^)
     (:math (pt 252 90) #:anchor "start" $j)
     (:edge pT^ pT2)
     (:math (pt 252 190) #:anchor "start" $j^))))
(define (DiagramL label d)
  (Span #:attr* '((style "display: flex; align-items: center"))
        (Span #:attr* '((style "flex: 1; visibility: hidden")) label)
        d
        (Span #:attr* '((style "flex: 1; text-align: right")) label)))
(define basic_cat.html
  (TnTmPrelude
   #:title "基本范畴论"
   #:css "styles.css"
   (H1. "基本范畴论")
   (H2. "引论" #:auto? #f)
   (P "范畴论以鸟瞰的视角看待数学. "
      "从高空望去, 细节变得不可见, "
      "但我们能发现在地面上无法察觉的模式. "
      "两个数的最小公倍数为何与两个向量空间的直和相似? "
      "离散拓扑空间, 自由群和分式域有什么共同之处? "
      "我们将找到这些问题以及许多类似问题的答案, "
      "看到你也许从未见过的数学模式.")
   (P "本书最重要的概念是" (Em "泛性质")
      ". 你在数学中走得越远, "
      "尤其是在纯数学中, 遇到的泛性质就越多. "
      "我们将用大部分时间研究这一概念的各种表现形式.")
   (P "和数学的所有分支一样, "
      "范畴论有自己的专门语汇, 我们会边学边认识它们. "
      "不过, 由于泛性质这一概念如此重要, "
      "我将用这篇引言借助例子来解释它, 完全不用术语.")
   (P "我们的第一个泛性质例子非常简单.")
   ((Example)
    "令" $1 "代表一个仅有一个元素的集合. "
    "(这个集合具体是什么并不重要.) 那么, "
    $1 "具有以下性质:"
    (Blockquote
     "对于所有的集合" $X ", 存在从" $X
     "到" $1 "的唯一映射 (map).")
    "在此上下文之中, 词汇" (Q "map") ", "
    (Q "mapping") ", " (Q "function")
    "表达的都是同一东西.")
   (P "诚然如此. 令" $X "是一个集合. 之所以"
      (Em "存在") "一个映射" (Arrow $X $1)
      ", 是因为我们可以对于每个" (∈ $x $X)
      "取" (app $f $x) "为" $1
      "的这个单一元素而定义" (Arrow $f $X $1)
      ". 这就是" (Em "唯一") "的映射"
      (Arrow $X $1) ", 鉴于并无其他选择: "
      "任何映射" (Arrow $X $1)
      "都必须将" $X "的每个元素送往" $1
      "的这个单一元素.")
   (P "形式为" (Q "存在唯一的什么什么满足某种条件")
      "的语述在范畴论中是常见的. "
      "这种语述的意思是有一个且仅有一个"
      "什么什么满足这个条件. "
      "为了证明存在性的部分, "
      "我们需要表明至少有一个. "
      "为了证明唯一性的部分, "
      "我们需要表明至多有一个; "
      "换言之, 任意两个满足这个条件的"
      "什么什么都应该是相等的.")
   (P "这样的性质称为" (Q "泛在的 (universal)")
      ", 因其陈述了被描述对象 (目前的情形是集合"
      $1 ") 相对于其所生活的整个宇宙 "
      "(目前的情形是集合的宇宙) 的联系. "
      "该性质以语述" (Q "对于所有的集合" $X)
      "起始, 因而诉说了关于" $1 "和每个集合"
      $X "之间的关系的什么, 即存在从"
      $X "到" $1 "的唯一映射.")
   ((Example #:id "ZZ-is-initial")
    "这个例子牵涉环, 而在本书之中环总是拥有一个乘法恒元, "
    "称之为" $1 ". 类似地, 环同态应理解为保持乘法恒元." (Br)
    "环" $ZZ "具有以下性质: 对于所有的环" $R
    ", 存在唯一的同态" (Arrow $ZZ $R) ".")
   (P "为了证明存在性, 令" $R "是一个环. "
      "按照以下方式定义一个函数"
      (Arrow $phiv $ZZ $R) ":"
      (MB (&= (app $phiv $n)
              (Choice0
               ((UnderBrace (&+ $1 $..c $1) $n)
                ", 如果" (&> $n $0))
               ($0 ", 如果" (&= $n $0))
               ((&- (app $phiv (&- $n)))
                ", 如果" (&< $n $0)))))
      "一系列初等的检查可以确认" $phiv
      "的确是一个同态.")
   (P "为了证明唯一性, 令" $R "是一个环而"
      (Arrow $psi $ZZ $R)
      "是一个同态. 我们将表明" $psi
      "就等于刚才定义的同态" $phiv
      ". 既然同态保持乘法恒元, 那么"
      (&= (app $psi $1) $1)
      ". 既然同态保持加法, 我们有"
      (MB (&= (app $psi $n)
              (app $psi (UnderBrace (&+ $1 $..c $1) $n))
              (UnderBrace
               (&+ (app $psi $1) $..c (app $psi $1)) $n)
              (UnderBrace (&+ $1 $..c $1) $n)
              (app $phiv $n)))
      "对于所有的" (&> $n $0)
      "成立. 既然同态保持零元, 那么"
      (&= (app $psi $0) $0 (app $phiv $0))
      ". 最后, 既然同态保持逆元, 那么对于"
      (&< $n $0) ", 我们有"
      (&= (app $psi $n)
          (&- (app $psi (&- $n)))
          (&- (app $phiv (&- $n)))
          (app $phiv $n)) ".")
   (P "关键在于, 满足一个给定泛性质的对象本质上只有一个. "
      (Q "本质上") "一词的意思是, "
      "满足同一泛性质的两个对象未必字面上相等, "
      "但它们总是同构的. 例如:")
   ((Lemma #:id "initial-ring-is-unique")
    "令" $A "是一个具有以下性质的环: 对于所有的环" $R
    ", 存在唯一的同态" (Arrow $A $R)
    ". 那么, 我们有" (&cong $A $ZZ) ".")
   ((proof)
    "让我们称具有该性质的环为" (Q "始的 (initial)")
    ". 引理给出了" $A "为始环这一条件, "
    "并且我们在" (Ref "ZZ-is-initial")
    "中证明了" $ZZ "是一个始环." (Br)
    "既然" $A "是始的, 那么存在唯一的同态"
    (Arrow $phiv $A $ZZ) ". 既然" $ZZ
    "是始的, 那么存在唯一的同态"
    (Arrow $phiv^ $ZZ $A) ". 既然"
    (Arrow (&compose $phiv^ $phiv) $A $A)
    "是一个同态, 恒等映射"
    (Arrow (&id $A) $A $A)
    "也是一个同态; 鉴于" $A
    "是一个始环, 我们有"
    (&= (&compose $phiv^ $phiv) (&id $A))
    ". (这由始性的唯一性推出, 取" (Q $R)
    "为" $A ".) 类似地, 我们有"
    (&= (&compose $phiv $phiv^) (&id $ZZ))
    ". 于是, " $phiv "和" $phiv^
    "是互逆的, 因而定义了" $A "和" $ZZ
    "之间的一个同构.")
   (P "这个证明和环几乎没有什么关系. "
      "它其实属于一个更高的一般性层次. "
      "为了恰当地理解这一点, "
      "也为了更充分地传达泛性质的思想, "
      "考虑一些更复杂的例子会有所帮助.")
   ((Example)
    "令" $V "是一个向量空间, 并以"
    (indexed $v $s $S) "为其一个基. "
    "(例如, 如果" $V "是有限维的, "
    "那么我们或许会取"
    (&= $S (setE $1 $..h $n))
    ".) 如果" $W "是另一个向量空间, "
    "我们可以通过描述基元素的走向来刻画从"
    $V "到" $W "的线性映射. 因此, 对于任意的"
    $W ", 存在一个自然的"
    (MB "线性映射" (&-> $V $W))
    "和"
    (MB "函数" (&-> $S $W))
    "之间的一一对应. 这是因为, "
    "任何定义于基元素之上的函数都可以唯一地延拓为"
    $V "上的一个线性映射.")
   (P "让我们重述这最后一句话. "
      "定义一个函数" (Arrow $i $S $V)
      "为" (&= (app $i $s) $v_s)
      ". 那么, " $V "连带着" $i
      "具有以下泛性质:"
      UMP:basis.svg
      "这个图表的含义是对于所有的向量空间" $W
      "和所有的函数" (Arrow $f $S $W)
      ", 都存在唯一的线性映射"
      (Arrow (OverBar $f) $V $W) "使得"
      (&= (&compose (OverBar $f) $i) $f)
      ". 符号" $forall "的意思是" (Q "for all")
      ", 符号" $exist! "的意思是"
      (Q "there exists a unique") ".")
   (P "另一言称"
      (Q (&= (&compose (OverBar $f) $i) $f))
      "的方式为"
      (Q "对于所有的" (∈ $s $S) ", "
         (&= (app (OverBar $f) $v_s)
             (app $f $s)))
      ". 于是, 这个图表断言了每个定义于基元素之上的函数"
      $f "都可以唯一地延拓为定义在整个" $V
      "上的线性映射" (OverBar $f)
      ". 换言之, 函数"
      (eqn*
       ((cur0 (: "线性映射" (Arrow $V $W)))
        $-> (cur0 (: "函数" (Arrow $S $W))))
       ((OverBar $f)
        $\|->
        (&compose (OverBar $f) $i)))
      "是一个双射.")
   ((Example)
    "给定一个集合, 我们可以给" $S
    "装备以" (B "离散拓扑")
    "来构建拓扑空间" (&discrete $S)
    ": 所有的子集都是开集. "
    "以此拓扑, 从" $S "到空间" $X
    "的任意映射均为连续映射." (Br)
    "让我们重述这句话. 定义函数"
    (Arrow $i $S (&discrete $S))
    "为" (&= (app $i $s) $s)
    ", 那么" (&discrete $S) "连带着" $i
    "具有以下泛性质:"
    UMP:discrete.svg
    "换言之, 对于所有的拓扑空间" $X
    "和所有的函数" (Arrow $f $S $X)
    ", 存在唯一的连续映射"
    (Arrow (OverBar $f) (&discrete $S) $X)
    "满足" (&= (&compose (OverBar $f) $i) $f)
    ". 连续映射" (OverBar $f) "和" $f
    "是相同的东西, 除了我们"
    "将其视为拓扑空间之间的连续映射, "
    "而非仅仅是集合之间的函数.")
   (P "你可能会感到似乎泛性质太过平凡, "
      "以至于很难有深刻的意蕴. "
      "但是, 如果我们改变"
      (&discrete $S) "的定义"
      -- "例如, 从离散拓扑变成indiscrete拓扑, "
      "那么这个性质就不成立了. "
      "indiscrete拓扑的开集仅有"
      $empty "和" $S ". 所以说, "
      "这个性质的确有言称关于离散拓扑的什么东西. "
      "它说的是所有自离散空间出发的映射都是连续的.")
   (P "诚然如此, 给定" $S
      ", 这个泛性质唯一地确定了"
      (&discrete $S) "和" $i
      " (或者应该说, 同构意义下唯一; "
      "不过, 谁又会索求更多呢?) "
      "这个证明类似于之前的"
      (Ref "initial-ring-is-unique")
      "或者之后的引理7.")
   ((Example #:id "bilinear-map")
    "给定向量空间" (&cm $U $V $W)
    ", 一个" (B "双线性映射")
    (Arrow $f (&c* $U $V) $W)
    "是一个函数" $f
    ", 其对于每个变量都是线性的:"
    (eqn*
     ((appl $f $u (&+ $v_1 (&i* $lambda $v_2)))
      $= (&+ (appl $f $u $v_1)
             (&i* $lambda (appl $f $u $v_2))))
     ((appl $f (&+ $u_1 (&i* $lambda $u_2)) $v)
      $= (&+ (appl $f $u_1 $v)
             (&i* $lambda (appl $f $u_2 $v)))))
    "其中" (∈ $u $u_1 $u_2 $U) ", "
    (∈ $v $v_1 $v_2 $V) ", 而"
    $lambda "是一个标量. "
    "双线性映射的一个典型例子是标量积 (或者说点积), "
    "其是一个实向量空间的双线性映射:"
    (eqn*
     ((&c* $RR^n $RR^n) $-> $RR)
     ((tu0 $u:bold $v:bold)
      $\|-> (&.* $u:bold $v:bold)))
    "向量积 (叉积) "
    (Arrow (&c* $RR^3 $RR^3) $RR^3)
    "也是双线性的.")
   (P "令" $U "和" $V "是向量空间. 事实上存在"
      (Q "一个从" (&c* $U $V) "出发的泛双线性映射")
      ". 换言之, 存在一个特定的向量空间" $T
      "和一个特定的双线性映射"
      (Arrow $b (&c* $U $V) $T)
      ", 其具有以下泛性质:"
      (DiagramL "(1)" UMP:tensor.svg)
      "粗略地说, 这个性质言称的是自" (&c* $U $V)
      "出发的双线性映射一一对应于从"
      $T "出发的线性映射.")
   (P "即便并不知道这样的" $T "和" $b
      "的确存在, 我们也可以立即证明该泛性质"
      "在同构意义下唯一地确定了" $T "和" $b
      ". 这个证明本质上和"
      (Ref "initial-ring-is-unique")
      "相同, 但是看起来更为复杂, "
      "鉴于更为复杂的泛性质.")
   ((Lemma #:id "tensor-product-is-unique")
    "令" $U "和" $V "是向量空间. 设"
    (Arrow $b (&c* $U $V) $T) "和"
    (Arrow $b^ (&c* $U $V) $T^)
    "都是自" (&c* $U $V)
    "出发的泛双线性映射, 那么"
    (&cong $T $T^)
    ". 更为精确地说, 存在唯一的同构"
    (Arrow $j $T $T^) "使得"
    (&= (&compose $j $b) $b^) ".")
   (P "在接下来的证明中, " (Q "双线性")
      ", " (Q "线性") ", 乃至" (Q "向量空间")
      "是什么意思, 其实都无关紧要. "
      "难的是把逻辑理清楚. 做到这一点之后, "
      "你应该能看出, 实际上只有一种可能的证明. "
      "例如, 要利用这个泛性质, "
      "我们就必须选取某个从"
      (&c* $U $V) "出发的双线性映射" $f
      ". 眼前只有两个: " $b "和" $b^
      ", 我们在适当的地方分别使用它们.")
   ((proof)
    "在图表(1)中, 取"
    (ARROW (&c* $U $V) $f $W) "为"
    (ARROW (&c* $U $V) $b^ $T^)
    ". 这给出了一个线性映射"
    (Arrow $j $T $T^) ", 其满足"
    (&= (&compose $j $b) $b^)
    ". 类似地, 使用" $b^
    "的泛性, 我们可以得到一个线性映射"
    (Arrow $j^ $T^ $T) "满足"
    (&= (&compose $j^ $b^) $b) "."
    tensor-iso.svg
    "既然" (Arrow (&compose $j^ $j) $T $T)
    "是一个线性映射满足"
    (&= (&compose (@compose $j^ $j) $b) $b)
    ", 而且恒等映射" (Arrow (&id $T) $T $T)
    "也是线性的并且满足"
    (&= (&compose (&id $T) $b) $b)
    ", 那么根据" $b "的泛性质的唯一性部分, "
    "我们有" (&= (&compose $j^ $j) (&id $T))
    ". (这里我们将图表(1)的" (Q $f)
    "取为" $b ".) 类似地, "
    (&= (&compose $j $j^) (&id $T^))
    ". 因此, " $j "是一个同构.")
   (P "在" (Ref "bilinear-map")
      "之中, 我们陈述了给定向量空间"
      $U "和" $V ", 存在序对" (tu0 $T $b)
      "满足图表(1)所示的泛性质. "
      "我们刚才证明了本质上只有一个这样的序对"
      (tu0 $T $b) ". 这个向量空间" $T
      "被称为" $U "和" $V "的" (B "张量积")
      ", 记作" (&o* $U $V)
      ". 张量积在代数中非常重要. "
      "其将对于双线性映射的研究归约为对于线性映射的研究, "
      "因为一个自" (&c* $U $V)
      "出发的双线性映射本质上和自" (&o* $U $V)
      "出发的线性映射是相同的.")
   (P "然而, 张量积在本书中并不重要. "
      "我们从中获得的真正教益在于我们可以讨论"
      (Em "the") "张量积, 而不仅是" (Em "a")
      "张量积, 原因是" (Ref "tensor-product-is-unique")
      ". 这是适用于满足某个泛性质的任意东西的一般要义.")
   (P "一旦你明白了某个对象的泛性质, "
      "那么往往忘记其构造方式也并无所害. "
      "例如, 如果你浏览一堆代数书籍, "
      "那么可能会看到数种不同的构造两个向量空间的张量积的方式. "
      "但是一旦你证明了张量积满足泛性质, 那么你就可以忘记构造. "
      "泛性质道尽了一切你该知道的, "
      "因为其在同构意义下唯一地确定了对象.")
   ((Example)
    "令" (Arrow $theta $G $H) "是一个群同态. 与"
    $theta "相关联的是以下图表:"
    (MBL "(2)" (&ker $theta)
         (^^ $->hk (wrap $iota)) $G
         (__^^ $rrarr (wrap $epsilon) (wrap $theta)) $H)
    "其中" $iota "是从" (&ker $theta)
    "到" $G "的嵌入 (inclusion), 而"
    $epsilon "是平凡同态. " (Q "嵌入")
    "的意思是对于所有的" (∈ $x (&ker $theta))
    "都有" (&= (app $iota $x) $x) ", 而"
    (Q "平凡") "的意思是对于所有的" (∈ $g $G)
    "都有" (&= (app $epsilon $g) $1)
    ". 符号" $->hk "经常用于嵌入; "
    "其是子集符号" $sub "和箭头的组合." (Br)
    "进入" $G "的映射" $iota "满足"
    (&&= (λ (f) (&compose f $iota))
         $theta $epsilon)
    ", 并且对此性质是泛的. "
    "练习要求你将此陈述精确化.")
   (P "以下是我们对于泛性质的最终例子.")
   ((Example)
    "取一个拓扑空间, 其由两个开子集所覆盖: "
    (&= $X (&union $U $V))
    ". 嵌入映射的图表"
    todo.svg
    "在拓扑空间和连续映射的世界里具有一个泛性质, "
    "所示如下:"
    todo.svg
    "这个图表的含义是对于" $Y
    ", " $f "和" $g "满足"
    (&= (&compose $f $i)
        (&compose $g $j))
    ", 存在唯一的连续映射"
    
    )
   (H3. "练习" #:auto? #f)
   ((Exercise)
    "令" $S "是一个集合. " (B "indiscrete")
    "拓扑空间" (&indiscrete $S)
    "是这样的空间, 其点集为" $S
    ", 而仅有的开集是" $empty "以及"
    $S "自身. 仿照例子5, 找出一个由空间"
    (&indiscrete $S) "所满足的泛性质.")
   ((answer)
    "其图表和例子5类似, 但是箭头都反转了."
    UMP:indiscrete.svg)
   ((Exercise)
    "固定一个群同态" (Arrow $theta $G $H)
    ". "
    )
   ((Exercise)
    "验证图表(3)所示的泛性质.")
   ((Exercise)
    "以" (poly $ZZ $x) "记" $ZZ
    "上的单变元多项式环."
    (Ol #:attr* '((type "a"))
        (Li "证明对于所有的环" $R "和所有的" (∈ $r $R)
            ", 存在唯一的环同态"
            (Arrow $phiv (poly $ZZ $x) $R)
            "使得" (&= (app $phiv $x) $r) ".")
        (Li ""
            )
        )
    )
   ((Exercise)
    
    )
   ((Exercise)
    
    )
   ((Exercise)
    
    )
   (H2. "范畴, 函子, 自然变换")
   (P "范畴是由相互关联的对象构成的一个系统. "
      "这些对象并非孤立存在: "
      "有某种对象之间的映射的概念, "
      "把它们联系在一起. " (Q "对象")
      "的典型例子是" (Q "群") "和" (Q "拓扑空间")
      ", 相应地, " (Q "映射") "的典型例子分别是"
      (Q "同态") "和" (Q "连续映射")
      ". 我们会看到许多例子, 也会了解到, "
      "有些范畴的风格与刚才提到的这两个截然不同. "
      "事实上, 范畴论中的" (Q "映射")
      "完全不必像你最熟悉的那种意义上的映射.")
   (P "范畴本身也是数学对象. "
      "考虑到这一点, 存在一个良好的"
      (Q "范畴之间的映射")
      "的概念也就不足为奇了. 这样的映射称为函子. "
      "也许更令人惊讶的是, 还存在第三个层次: "
      "我们可以谈论函子之间的映射, 它们称为自然变换. "
      "于是, 自然变换就是范畴之间的映射之间的映射.")
   (P "事实上, 正是想把自然变换的概念形式化, 才催生了范畴论. "
      "到20世纪40年代初, 代数拓扑的研究者已经开始使用"
      (Q "自然变换") "这一说法, 但只是非形式地使用. "
      "两位数学家Samuel Eilenberg和"
      "Saunders Mac Lane看到需要一个精确的定义. "
      "但在定义自然变换之前, 他们必须先定义函子; "
      "而在定义函子之前, 他们又必须先定义范畴. "
      "这门学科就这样诞生了.")
   (P "如今, 范畴论的用途已远远超出代数拓扑. "
      "它的触角伸入了纯粹数学的大多数分支. "
      "它们也延伸到应用数学的某些领域; 也许最值得注意的是, "
      "范畴论已经成为计算机科学某些分支中的标准工具. "
      "应用数学不只是应用微分方程!")
   (H3. "范畴")
   ((Definition)
    "一个" (B "范畴") catA "由以下资料构成:"
    (Ul (Li "一个" (B "对象") "的合集" (&ob catA) ";")
        (Li "对于每个" (∈ $A $B (&ob catA))
            ", 一个从" $A "到" $B "的" (B "映射")
            "或者说" (B "箭头") "或者说" (B "态射")
            "的合集" (&catA $A $B) ";")
        (Li "对于每个" (∈ $A $B $C (&ob catA))
            ", 一个函数"
            (eqn*
             ((&c* (&catA $B $C)
                   (&catA $A $B))
              $-> (&catA $A $C))
             ((tu0 $g $f)
              $\|-> (&compose $g $f)))
            "我们称之为" (B "复合") ";")
        (Li "对于每个" (∈ $A (&ob catA))
            ", 一个" (&catA $A $A) "的元素"
            (&id $A) ", 我们称之为" $A
            "上的" (B "恒等态射") "."))
    "其满足以下公理:"
    (Ul (Li (B "结合律") ": 对于每个"
            (∈ $f (&catA $A $B)) "和"
            (∈ $g (&catA $B $C)) "以及"
            (∈ $h (&catA $C $D))
            ", 我们有"
            (associate &compose $h $g $f) ";")
        (Li (B "恒元律") ": 对于每个"
            (∈ $f (&catA $A $B)) ", 我们有"
            (&= (&compose $f (&id $A)) $f
                (&compose (&id $B) $f)) ".")))
   ((Remark)
    
    )
   ((Example)
    
    )
   (H3. "函子")
   (H3. "自然变换")
   ))