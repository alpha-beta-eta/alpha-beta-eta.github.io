#lang racket
(provide basic_cat.html)
(require SMathML "todo.rkt")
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
(define-infix*
  (&.* $.*))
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
      todo.svg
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
    todo.svg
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
   ((Example)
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
   (P "令" $U "和" $V "是向量空间. "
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
    
    )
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