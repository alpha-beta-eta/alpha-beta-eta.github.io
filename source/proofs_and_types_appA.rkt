#lang racket
(provide proofs_and_types_appA)
(require SMathML "proofs_and_types_defs.rkt")
;symbols
(define $sime (Mo "&sime;"))
(define $project (Mo "&#8722;&#9655;"))
;not enlarged in displayed formulae
(define $oplus:small (Mo "&oplus;" #:attr* '((largeop "false"))))
(define-infix*
  (&sime $sime)
  (&oplus:small $oplus:small)
  (&project $project))
(define $Gem (Bf "Gem"))
(define $Gem^n (^ $Gem $n))
(define $App:bold (Bf "App"))
(define $LInt (Sf "LInt"))
(define $bullet (Mi "&bull;"))
(define $bullet- (OverBar $bullet))
(define $SIGMA:total (Rm "&#10762;"))
(define (SIGMA* X T) (: $SIGMA:total X $. T))
(define (@SIGMA* X T) (@ (SIGMA* X T)))
(define $Id (ScrName "I" "d"))
(define (Id A) (^ $Id A))
(define (NN A) (: $neg $neg A))
(define (Map f A B) (&: f (&-> A B)))
(define (Emb e A B) (&: e (&embed A B)))
(define (AmSum A B) (: B (_ $+ A) B))
(define (SetOf x . P*) (cur0 (: x $: (apply : P*))))
(define (down a) (: $darr a))
(define $X->X (&-> $X $X))
(define $Bool:body (PI $X (&-> $X $X $X)))
;decorated letters
(define (pos x) (^ x $+))
(define (neg x) (^ x $-))
(define $AAAA^ (&prime $AAAA))
(define $AAAA^^ (&Prime $AAAA))
(define $BBBB^ (&prime $BBBB))
(define $CCCC^ (&prime $CCCC))
(define $AAAA_1 (_ $AAAA $1))
(define $AAAA_2 (_ $AAAA $2))
(define $AAAA_i (_ $AAAA $i))
(define $AAAA_n (_ $AAAA $n))
(define $AAAA:seq (Seq $AAAA))
(define $AAAA^:seq (Seq $AAAA^))
(define $BBBB:seq (Seq $BBBB))
(define $SSSS:seq (Seq $SSSS))
(define $U:seq (Seq $U))
(define $X:seq (Seq $X))
(define $Y:seq (Seq $Y))
(define $b:seq (Seq $b))
(define $e:seq (Seq $e))
(define $x:seq (Seq $x))
(define $alpha- (OverBar $alpha))
(define $beta- (OverBar $beta))
(define $gamma- (OverBar $gamma))
(define $delta- (OverBar $delta))
(define (sub-i x) (_ x $i))
(define (sub-j x) (_ x $j))
(define (sub-k x) (_ x $k))
(define (sub-m x) (_ x $m))
(define (sub-1 x) (_ x $1))
(define (sub-2 x) (_ x $2))
(define $i+1 (&+ $i $1))
(define $j+1 (&+ $j $1))
(define $k-1 (&- $k $1))
(define $XX:list (&cm $X_1 $..h (_ $X $n)))
(define $AAAA:list (&cm $AAAA_1 $..h $AAAA_n))
(define $i:range (&= $i (&cm $1 $..h $k)))
;semantics; (SemA t x ...) is [[t]](x)...
(define (App1 f . x*) (foldl (lambda (x f) (app f x)) f x*))
(define (SemA t . x*) (apply App1 (Sem t) x*))
(define (Sem* t) (appl (Sem t) $AAAA_1 $..h $AAAA_n))
(define (WebT A) (Web (app $TTTT A)))
(define (WebSem A) (Web (SemA $T A)))
(define $tau_Ab (_ $tau (Pair $AAAA $beta)))
(define (OPair u v) (OverBar (Pair u v)))
(define $Uni:Id (PI $X $X->X))
(define $Uni:Emp (PI $X $X))
(define $notnotU (NN $UUUU))
(define proofs_and_types_appA
  (list
   (App "A" "系统" $sysF "的语义")
   (P "Paul Taylor著")
   (P "在这个附录里, 我们将用coherence空间给出系统" $sysF "的一种语义. 特别地, 我们将借助一种"
      (Q "迹") "来解释全称抽象, 并表明主要等式和次要等式成立. 我们将考察系统" $sysF "的项以怎样的方式在所有类型上是"
      (Q "均匀") "的. 最后, 我们将尝试计算一些全称类型, 例如" (&= Type:Emp $Uni:Emp) ", "
      (&= (Sf "Sgl") $Uni:Id) ", " (&= Type:Bool $Bool:body) "和"
      (&= Type:Int (PI $X (&-> $X (@ $X->X) $X))) ".")
   (Sec "A.1" "全称类型的项")
   (Ssec "A.1.1" "有限逼近")
   (P "我们在第" (SecRef "11.2") "节里已经说过, 全称类型" (PI $X $T) "的一个项" (TLAM $X $t)
      "意在成为一个函数, 它给任意的类型" $U "指派类型" (subst $T $U $X) "的一个项" (subst $t $U $X)
      ". 特别地, " (TLAM $X (LAM $x $x)) "的解释应该是这样的函数, 它给任意的coherence空间" $AAAA
      "指派恒等函数(的迹), 即"
      (MB (&= (Id $AAAA)
              (SetOf (tu0 (en0 $alpha) $alpha) (&in $alpha (Web $AAAA))))))
   (P "但是, 我们有一个" (Em "大小") "的问题: coherence空间构成一个真类, 那么这怎么可能是一个合法的函数呢?")
   (P "我们可以按照与处理函数时相同的方式来解决这个问题, 即要求每个domain都可以表达为有限domain的一个"
      (Q "极限") ". 然后, 根据连续性, 我们就可以从一个全称项在有限domain处的值导出它在任意domain处的值. "
      "既然在同构的意义下只存在可数多个有限domain, 这个函数就是由一个" (Em "集合") "定义的" --
      "只要我们确保它在同构的domain处的值 (沿着这些同构) 相等.")
   (Ssec "A.1.2" "饱和domain")
   (P "有一种常见但却具有误导性的替代方案. 我们选取一个" (Q "大的") "domain " $Omega
      ", 它在类型上的所有相关运算之下是饱和的, 并将我们的domain " $AAAA "的概念限制为" $Omega "的"
      (Q "子domain") ". 于是, 例如, 如果" $AAAA "是这样的一个子domain, 那么我们要求" (&-> $AAAA $AAAA)
      "也是一个子domain; 特别地, " (&-> $Omega $Omega) "是一个子domain. 那么, 恒等作为" (&-> $Omega $Omega)
      "的一个元素, 而" (&-> $Omega $Omega) "又被等同于" $Omega "的一个子空间, 就是" $Omega
      "的一个元素. Scott的" (: $PPPP $omega) "模型 " (Cite* "Scott76") " 是这种进路的一个著名例子, 而 "
      (Cite* "Koymans") " 将其作为无类型" $lambda "演算的模型的一种概念详细地考察了它. {原注: 作为练习, "
      "请读者构造一个可数的coherence空间, 使得任何其他的可数coherence空间都可以刚性地嵌入其中 ("
      (SecRef "A.3.1") ").}")
   (P "然而, 除了并非所有的domain都得到了表示这一事实以外, 这种进路还有若干陷阱."
      (Ul (Li "在集合论里, 元素和类型的概念是混同的, 而在这里我们必须区分作为" (Q "元素的宇宙") "的" $Omega
              "和某个其元素可以充当类型的名字的domain " $VVVV -- "一个" (Q "类型的宇宙") ".")
          (Li "仅仅构造这样一个" $VVVV ", 使得每个domain都由" $VVVV "的一个点命名, "
              "是不够好的: 这就像是递归函数的" (Q "按值") "解释. 我们需要的是, 每个" (Em "可变")
              "domain都由类型" $VVVV "的一个(具有相同自由变量的)项来命名. 显然的选择是domain和嵌入的"
              (Em "范畴") ", 但这不是我们的domain中的一个. 然而, 用一个domain来" (Q "覆盖")
              "它是可能的, 尽管为此所需要的技术 (它们在 " (Cite* "Tay86") " 的第5.6节中得到了阐述) 比" $Omega
              "的构造要困难得多.")
          (Li "同构的类型可以由" $VVVV "的不同元素表示, 而没有什么东西迫使全称项在这样的元素处的值相等. "
              "这意味着第" (SecRef "A.1.1") "小节末尾处关于有限逼近的条件被违反了, 全称类型的点要远远多于句法中"
              "相应的项, 而且像" (TLAM $X (LAM $x $x)) "这样的简单的项的解释是非常不经济的.")
          (Li "用嵌入的范畴作为" $VVVV "来给系统" $sysF ", 以及更一般地给构造理论 (Theory of Constructions) "
              "建立模型是可能的, 正如 " (Cite* "CGW87") " 和 " (Cite* "HylPit")
              " 中所做的那样, 但是Jung已经表明, 并非对于当前使用的所有domain范畴这都是可能的.")))
   (P "在第三条评论里, 真正失效的东西是项在所有类型上的" (Q "均匀性") ".")
   (Ssec "A.1.3" "均匀性")
   (P "正是由于" (Q "均匀性") ", 我们所呈现的模型才具有其非常经济的形式. 我们将必须相对于" (Q "子空间")
      "来详细处理均匀性, 但是首先让我们考虑, 要求类型上的一个构造相对于该类型" (Em "与其自身")
      "的所有同构, 即" (Em "置换") ", 是均匀的, 会有怎样的后果. 以常见的几何概念为例, "
      "这个构造必须是球的球心, 圆锥的轴, 诸如此类. 群的一个在自同构之下(作为集合)不变的子群被称为"
      (Em "特征") "子群. 自同构越多, 一个" (Q "均匀的") "构造所受到的约束就越强. 一般而言, 某个东西是均匀的, 如果它是"
      (Q "独特的") -- "由只有它自己才满足的某个性质所描述. 在我们的情形下, 我们想要它可以由句法的一个项" (Em "定义")
      " (参见第" (SecRef "11.2") "节), 而在这个附录的最后一节里, 我们将考察这在多大程度上是真的.")
   (P "通过按需制造自同构, 我们可以从这个条件中获得力量. 一种非常粗糙的构造就足够了: 我们取一个domain与其自身的和 "
      "(或者是提升和, 或者是在某个子domain上的合并和), 它显然具有一种" (Q "左右")
      "对称性. (我们将在下一节里说明我们所说的子domain是什么意思.) 给定一个子空间包含"
      (&sub $AAAA $BBBB) ", " (AmSum $AAAA $BBBB) "的一个" (Q "均匀的")
      "元素既不能位于这个和的左边部分, 也不能位于右边部分" -- "它必须位于公共的子空间" $AAAA
      "之中. 这就是那头驴子的难题, 它因为无法在左右等距且同样诱人的两堆干草之间作出选择而饿死.")
   (P "域有一个类似的性质 (" (Em "可分性") "), 它是Galois理论的基础: 给定一个子域包含" (&sub $K $L)
      ", 存在一个更大的域" (&sub $L $M) "使得" $M "的那些(逐点地)固定" $K "的自同构" (Em "只") "固定" $K
      ". 对于域而言, " $M "是" (Em "正规闭包") -- "一个比我们的" (AmSum $AAAA $BBBB) "更加复杂的构造.")
   (P "相对于自同构的均匀性是任何函子式理论的特色, 包括Scott的理论. 然而, 对于这样的理论, 我们相对于子domain只有一种"
      (Em "次") "均匀性: 一个全称项在" $AAAA "处的值只需" (Em "小于") "它在" $BBBB "处的值 (其中"
      (&sub $AAAA $BBBB) "). 正是" (Em "稳定性") "条件使得上述可分性性质派上了用场: " $AAAA "是" $BBBB "在"
      (AmSum $AAAA $BBBB) "中的两个副本的交, 因而根据稳定性, 全称项在" $AAAA "处的值必须等于它在" $BBBB
      "处的(诸)值的(诸)投影(的交). 因此, coherence空间模型是" (Em "均匀的") ".")
   (P "我们将在第" (SecRef "A.4.1") "小节里把这个模糊的论证精确化.")
   (Sec "A.2" "刚性嵌入")
   (P "为了使" (Q "有限逼近") "的想法有意义, 我们必须将子domain或者domain的逼近的概念形式化.")
   (P "Scott的domain论中所使用的想法是" (Em "嵌入投影对") "的想法, 即" (Emb $e $AAAA $BBBB) "和"
      (&: $p (&project $BBBB $AAAA)) ", 满足" (&= (_ $1 $AAAA) (: $p $e)) "和"
      (&<= (: $e $p) (_ $1 $BBBB)) ". {原注: 有理由将前者弱化为" (&<= (_ $1 $AAAA) (: $p $e))
      ". 我们可以认为一个domain是比另一个domain更好的逼近, 如果它能够表达更多的数据, 而这产生了一个嵌入. "
      "然而, 我们也可以认为一个domain是较差的, 如果它的表示在后来被证明是相同的东西之间作出了" (Q "先验")
      "的区分, 而这样的一种比较就具有这种更一般的形式. 另一方面, 极限与余极限的重合以及其他重要的构造, "
      "例如" $PI "类型和" $SIGMA "类型, 仍然有效. 然而, 对于" (Em "刚性") "伴随, "
      (&= (_ $1 $AAAA) (: $p $e)) "是" (Em "被迫的") ", 因为恒等在Berry序中是极大的.} 后一个复合是幂等的, 并被称为"
      $BBBB "上的一个" (Em "余闭包") ".")
   (P "我们可以使用这些函数来定义什么时候" $AAAA "的一个元素" $a (Q "小于") $BBBB "的一个元素" $b
      " (但是反之不行), 即如果在" $AAAA "中有" (&<= $a (ap $p $b)) ", 或者等价地, 在" $BBBB "中有"
      (&<= (ap $e $a) $b) ". {原注: 实际上, " $<= "不是一个偏序而是一个范畴, 因为它依赖于" $e
      ". 将其应用于一个函子" $TTTT ", 我们得到一个范畴, 其对象是序对" (tu0 $AAAA $b) ", 其中"
      (&in $b (app $TTTT $AAAA)) ", 而其态射以这种方式由嵌入给出; 这被称为" $TTTT "的" (Em "全范畴") "或者"
      (Em "Grothendieck纤维化") ", 记作" (SIGMA* $X $TTTT) ".}")
   (P "对于coherence空间, 我们将使用同样的想法, 只是现在" $e "必须是稳定的 (" $p "已经是稳定的), "
      "并且不等式" (&<=B (: $e $p) (_ $1 $BBBB)) "必须在Berry序中成立. 现在, " $e "是线性的, 并将" $AAAA
      "等同于" $BBBB "的一个" (Em "向下封闭") "的子集; 它也保持并反射原子和相干关系. 因此, 我们可以用它在网上的限制来表示它, "
      "而这个限制是一个" (Em "图嵌入") ". 这就为以下的记号滥用提供了辩护: 用" (ap $e $alpha) "表示满足"
      (&= (ap $e (en0 $alpha)) (en0 $beta)) "的唯一token " $beta ", 从而使得我们能够将" $e "视为网之间的一个函数.")
   (P $e "和" $p "的迹是"
      (MB (Calc (list (Tr* $e) $=
                      (SetOf (Pair (en0 $alpha) (ap $e $alpha)) (&in $alpha (Web $AAAA))))
                (list (Tr* $p) $=
                      (SetOf (Pair (en0 (ap $e $alpha)) $alpha) (&in $alpha (Web $AAAA)))))))
   (P "对于一个图嵌入" (Emb $e (Web $AAAA) (Web $BBBB)) ", 我们经常将" (Map $e $AAAA $BBBB) "写作" (pos $e)
      ", 而将" (Map $p $BBBB $AAAA) "写作" (neg $e) ".")
   (P "出于教学上的目的, 将一个一一的函数 (例如一个刚性嵌入) 看成是一个同构后跟一个包含往往更容易: "
      "同构将数据的名字改为其在目标中的值, 而包含则是由被表示的值构成的集合的包含. 在我们的情形下, 我们既可以对于点"
      (&in $a $AAAA) "这样做, 也可以对于token " (&in $alpha (Web $AAAA)) "这样做.")
   (P "那么, 请注意到对于包含而言, 嵌入就是恒等, 而投影就是限制:"
      (MB (split32 (&= (app $e $a) $a)
                   (&= (app $p $b) (&cap $b (Web $AAAA))))))
   (Ssec "A.2.1" "箭头的函子性")
   (P "使用映射的序对来作逼近的原因在于, 我们需要使得函数空间在其第一个参数上是函子性的 (正的): 如果" $AAAA^
      "逼近" $AAAA ", 那么我们需要" (&-> $AAAA^ $BBBB) "逼近" (&-> $AAAA $BBBB) ", 而不是反过来.")
   (P "的确, 如果" (Emb $e $AAAA^ $AAAA) "且" (Emb $f $BBBB^ $BBBB) ", 那么我们有"
      (&: (&-> $e $f) (&embed (@-> $AAAA^ $BBBB^) (@-> $AAAA $BBBB))) ", 由"
      (MB (Calc (list (App1 (pos (@-> $e $f)) $t^ $a) $=
                      (app (pos $f) (app $t^ (ap (neg $e) $a))))
                (list (App1 (neg (@-> $e $f)) $t $a^) $=
                      (app (neg $f) (app $t (ap (pos $e) $a^))))))
      "给出, 其中" (&in $a $AAAA) ", " (&in $a^ $AAAA^) ", " (Map $t $AAAA $BBBB) "而" (Map $t^ $AAAA^ $BBBB^)
      ". (我们将不等式的检查留给读者.)")
   (P "回忆一下, " (&-> $AAAA $BBBB) "的token具有形式" (tu0 $a $beta) ", 其中" $a "是" (Web $AAAA)
      "的一个团 (有限的相干子集), 而" $beta "是" (Web $BBBB) "的一个token. 如果"
      (Emb $e (Web $AAAA^) (Web $AAAA)) "和" (Emb $f (Web $BBBB^) (Web $BBBB))
      "是刚性嵌入, 那么在" (&-> $AAAA^ $BBBB^) "的token " (tu0 $a^ $beta^)
      "上的效果就是从头到尾作相应的重命名, 即" (tu0 (ap (pos $e) $a^) (ap $f $beta^)) ".")
   (P "特别地, " (Id $AAAA^) "的token " (tu0 (en0 $alpha^) $alpha^) "被映射为"
      (tu0 (en0 (ap $e $alpha^)) (ap $e $alpha^)) ", 因而恒等在以下意义上是均匀的:"
      (MB (&= (Id $AAAA^) (&cap (Id $AAAA) (Web (&-> $AAAA^ $AAAA^)))))
      "其中" (&embed $AAAA^ $AAAA) "是一个子空间.")
   (P "coherence空间和刚性嵌入" -- "或者等价地, 图 (" (Em "G") "raphs) 和嵌入 (" (Em "em") "beddings)" --
      "构成一个范畴" $Gem ", 而我们已经表明" $-> "是一个从" (&cm $Gem $Gem) "到" $Gem "的二元" (Em "协变") "函子.")
   (Sec "A.3" "类型的解释")
   (P "我们可以用这个将" $sysF "的任意具有" $n "个自由类型变量" $XX:list "的类型" $T "表达为一个函子"
      (Map (Sem $T) $Gem^n $Gem) ", 如下:"
      (Ol (Li "如果" $T "是一个常类型, 那么我们给它指派一个coherence空间" $TTTT ", 并且"
              (MB (&= (Sem* $T) $TTTT))
              "任何态射都被映射为" $TTTT "上的恒等.")
          (Li "如果" $T "是变量" (sub-i $X) ", 那么该函子是第" $i "个投影"
              (MB (&= (Sem* (sub-i $X)) $AAAA_i))
              "在态射上也是类似的.")
          (Li "如果" $T "是" (&-> $U $V) ", 而" $U "和" $V "已经被解释为函子" (Sem $U) "和" (Sem $V) ", 那么"
              (MB (&= (Sem* (&-> $U $V)) (&-> (Sem* $U) (Sem* $V))))
              "它在态射上的值如前一节末尾所给出的那样.")))
   (P "这个定义尊重用类型" (&cm $U_1 $..h (_ $U $n)) "对于变量" $XX:list "的代换: "
      (&= (Sem (subst $T (sub-i $U) (sub-i $X)))
          (appl (Sem $T) (Sem $U_1) $..h (Sem (_ $U $n)))) ".")
   (P "由于函子性, 我们立即知道如果" (&sime $AAAA^ $AAAA) ", 那么" (&sime (SemA $T $AAAA^) (SemA $T $AAAA))
      ". 出于教学上的理由, 作以下假定是方便的: 如果" (&sub $AAAA^ $AAAA) "是一个" (Em "子空间")
      ", 那么诱导的嵌入" (&embed (SemA $T $AAAA^) (SemA $T $AAAA)) "也是一个" (Em "子空间") "包含.")
   (Ssec "A.3.1" "全称类型的token")
   (P "这种解释是" (Em "连续的") ": 如果" (&in $beta (WebSem $AAAA)) ", 那么存在一个有限的子空间"
      (&embed $AAAA^ $AAAA) "使得" (&in $beta (WebSem $AAAA^)) ". (用范畴论的话来说, 我们会说这个函子保持"
      (Em "滤过余极限") ".) 这意味着, 和第" (SecRef "A.1.1")
      "小节一样, 我们可以将注意力限制于有限的coherence空间. 对于任意的coherence空间" $AAAA ","
      (MB (&= (WebSem $AAAA)
              (DirUnion (cur0 (: (WebSem $AAAA^) $: (&embed $AAAA^ $AAAA) (Txt "&nbsp;有限")))))))
   (P "但是不仅如此, 它还是" (Em "稳定的") ":"
      (MB (Txt "如果" (&sub (&cm $AAAA^ $AAAA^^) $AAAA) "且"
               (&in $beta (&cm (WebSem $AAAA^) (WebSem $AAAA^^)))
               ", 那么" (&in $beta (WebSem (&cap $AAAA^ $AAAA^^)))))
      "也就是说, 这个函子保持" (Em "拉回") ". {原注: 和" $-> "的" (Em "连续性") "一样, 这由" (Em "极限与余极限的重合")
      "得出: 对于刚性嵌入的一个拉回, 相应的投影构成一个推出, 而如果这出现在一个" $->
      "的左边, 那么它就又被变回嵌入的一个拉回. 然而, 这对于等化子不成立.} 对于一个稳定函数, 如果我们知道"
      (&in $beta (app $f $a)) ", 那么存在一个最小的" (&sub $a^ $a) "使得" (&in $beta (app $f $a^))
      ". 我们在这里有一个类似的性质: {原注: 这个类比论证在某些方面是误导性的, 因为即便是对于一个连续函子" $TTTT ", 纤维化"
      (&-> (SIGMA* $X $TTTT) $Gem) "也是稳定的.} 如果" (&in $beta (WebSem $AAAA)) ", 那么存在一个最小的子空间"
      (&embed $AAAA^ $AAAA) "满足" (&in $beta (WebSem $AAAA^)) ".")
   (P "因此, " (SemA $T $AAAA) "的token " $beta "内在地携带着一个特定的有限子空间" (&sub $AAAA^ $AAAA)
      ", 即" $beta "能够在其上得到定义的最小的子空间. 不难看出, 就网而言, 这不过就是在" $beta "的表达式中出现的token "
      $alpha "的集合. 于是, 例如, 在" (&= $beta (tu0 (en0 $alpha) $alpha)) "中出现的唯一token是" $alpha
      ", 而相应的有限空间是" Coh:Sgl ", 其网是一个单元素集合" (en0 $bullet) ".")
   (P "我们之后将会看到, 序对" (Pair $AAAA $beta) "充当" (Sem (PI $X $T)) "的(潜在)token, 其中"
      (&in $beta (WebSem $AAAA)) ", 并且没有真子空间" (&embed $AAAA^ $AAAA) "满足" (&in $beta (WebSem $AAAA^))
      ". 如果" (&sime $AAAA $AAAA^) ", 那么token " (Pair $AAAA^ $beta^) "等价于" (Pair $AAAA $beta) ", 其中" $beta^
      "是" $beta "在诱导的同构" (&sime (SemA $T $AAAA) (SemA $T $AAAA^))
      "之下的像. 这些token牵涉序对, 有限(枚举)集和有限图, 因而它们总共至多只有可数多个; 因此, 用一个可数的coherence空间来指称"
      $sysF "的任意类型将是可能的.")
   (P "我们可以按照如下方式从这些token计算" (WebSem $AAAA) ". 对于每个嵌入" (Emb $e $AAAA^ $AAAA) "和每个token "
      (&in $beta (WebSem $AAAA^)) ", 我们有一个token " (&in (SemA $T $e $beta) (WebSem $AAAA))
      ". 然而, 可能存在若干个这样的嵌入 (因而这个token也有若干个副本, 它们必须是相干的), 这一事实给"
      (Web (Sem (PI $X $T))) "的token带来了额外的(均匀性)条件. 例如, 我们将会看到" (Pair Coh:Sgl $bullet) "不是"
      (Sem $Uni:Emp) "的一个token.")
   (Ssec "A.3.2" "token的线性记号")
   (P "我们可以使用第" (SecRef "12") "章里引入的线性逻辑来为token " $beta
      "选取一种良好的记号, 并表达其上的条件. 回忆一下"
      (MB (&sime (&-> $AAAA $BBBB)
                 (&lpop (Ofc $AAAA) $BBBB)
                 (Dual (@tensor (Ofc $AAAA) (Dual $BBBB)))))
      "其中"
      (Ul (Li (Ofc $AAAA) "的token是" (Web $AAAA) "的团 (有限的完全子图), 而两个团是相干的, 当且仅当它们的并是一个团; "
              "我们将团写成枚举集.")
          (Li (Dual $BBBB) "是" $BBBB "的线性否定, 其网是" $BBBB "的网的补图; 将其token写成" $beta-
              "是方便的. 那么, " (&coh $beta- (OverBar $beta^)) "当且仅当" (&incoh $beta $beta^) "; 这避免了说"
              (Q "mod " $BBBB) "或者" (Q "mod " (Dual $BBBB)) ".")
          (Li (Web (&tensor $CCCC $DDDD)) "是" (Web $CCCC) "和" (Web $DDDD) "的图积; 其token是序对"
              (Pair $gamma $delta) ", 而它与" (Pair (&prime $gamma) (&prime $delta)) "相干, 当且仅当"
              (&coh $gamma (&prime $gamma)) "且" (&coh $delta (&prime $delta)) ".")))
   (P "因此, 恒等" (TLAM $X (LAM (^ $x $X) $x)) "的token被写成"
      (MB (Pair Coh:Sgl (OPair (en0 $bullet) $bullet-))))
   (P "在这种记号下, 容易看出我们可以如何赋予短语" (Q (: $alpha) "在" (: $beta) "中正(或者负)出现")
      "以意义. 非形式地说, 一个特定的出现是正的还是负的, 取决于它上方的横线是偶数条还是奇数条.")
   (P "我们可以得到一个非常有用的判据, 以判断一个潜在的token是否真的可以出现.")
   (Lem "令" (&in $alpha (Web $AAAA)) "且" (&in $beta (WebSem $AAAA)) ". 通过给" (Web $AAAA)
        "添加一个额外的token " $alpha^ "来定义一个coherence空间" (pos $AAAA) ", " $alpha^ "与(除了" $alpha
        "以外的)其他token之间具有和" $alpha "相同的相干关系, 并且与" $alpha "相干. 存在两个刚性嵌入"
        (&embed $AAAA (pos $AAAA)) " (其中" $alpha "分别被映射为" $alpha "和" $alpha^ "), 于是用"
        (&in (&cm $beta $beta^) (WebSem (pos $AAAA))) "表示" $beta "在这些嵌入之下的像. {译注: 原文此处写作"
        (&in (&cm $beta $beta^) (pos (Web $AAAA))) ", 应为笔误.} 类似地, 我们有" (&embed $AAAA (neg $AAAA))
        ", 其中" (&incoh $alpha^ $alpha) ". 那么"
        (Ul (Li "如果" $alpha "不在" $beta "中出现, 那么在" (SemA $T (pos $AAAA)) "和" (SemA $T (neg $AAAA))
                "中都有" (&= $beta $beta^) ".")
            (Li "如果" $alpha "正出现但不负出现, 那么在" (SemA $T (pos $AAAA)) "中有" (&coh $beta $beta^)
                ", 而在" (SemA $T (neg $AAAA)) "中有" (&incoh $beta $beta^) ".")
            (Li "如果它负出现但不正出现, 那么反过来的情形成立.")))
   (Pf "对于类型" $T "进行归纳.")
   (P "我们将会看到, 全称项" (TLAM $X $t) "的均匀性迫使" (ap $e_1 $beta) "和" (ap $e_2 $beta)
      "要么都出现在" (Web (SemA $t $AAAA)) "中 (因而是相干的), 要么都不出现在其中, 这里"
      (Pair $AAAA^ $beta) "是" $T "的一个token, 而" (Emb (&cm $e_1 $e_2) $AAAA^ $AAAA) "是两个嵌入. {译注: 原文此处的" $AAAA^
      "误排为斜体的" $A^ ", 第" (SecRef "A.4.1") "小节里也有两处" $AAAA "误排为斜体的" $A ", 均已改正.} 实际上, "
      (Pair $AAAA^ $beta) "是一个token, 当且仅当这成立. 由此我们得到以下简单的推论.")
   (Cor "如果" (Pair $AAAA $beta) "是" (Sem (PI $X $T)) "的一个token, 并且" (&in $alpha (Web $AAAA))
        ", 那么" $alpha "在" $beta "中" (Em "既") "正出现又负出现." Q.E.D.)
   (P "这个推论不是" (Pair $AAAA $beta) "成为" (Sem (PI $X $T))
      "的一个token的充分条件, 但它是确定某些简单的全称类型的一个非常有用的判据.")
   (Ssec "A.3.3" "三个最简单的类型")
   (P $X->X "的任何token都具有形式" (Pair $AAAA (OPair $a $alpha-)) ", 其中只有token " $alpha "正出现, 因而"
      (&= $a (en0 $alpha)) ". 因此, 这个类型唯一的token就是前面给出的那个, 并且" (&sime (Sem $Uni:Id) Coh:Sgl)
      ". 这意味着类型" $X->X "唯一的均匀函数就是恒等和未定义的函数.")
   (P (&= $T $X) "的情形甚至更加简单. " $AAAA "的任何token都不能负出现, 因而根本就没有token: "
      (&sime (Sem $Uni:Emp) Coh:Emp) "具有空的网, 并且只有完全未定义的项" $empty
      ". 其原因在于, 如果一个项对于所有类型都被均匀地定义, 那么它就必须与任何项都相干; "
      "既然存在不相干的项, 它就必须是平凡的.")
   (P "显然, 任何具有domain论性质的" $sysF "的模型都不能排除未定义的函数, 这只是因为" $empty
      "在语义上是可定义的. 对于更高的类型, 这导致了与第" (SecRef "8.2.2") "小节里相同的逻辑复杂性.")
   (P "不幸的是, 即便接受了部分性, coherence空间的行为也不像我们可能希望的那样. 考虑"
      (MB (&= Type:Bool $Bool:body))
      "的解释, 其token具有形式" (Pair Coh:Sgl (OPair $a (Pair $b $bullet-))) ", 使得"
      (&= (&cup $a $b) (en0 $bullet)) ". 这所允许的不是两个而是" (Em "三个") "(不相干的)解:"
      (MB (split16
           (Pair Coh:Sgl (OPair (en0 $bullet) (Pair $empty $bullet-)))
           (Pair Coh:Sgl (OPair (en0 $bullet) (Pair (en0 $bullet) $bullet-)))
           (Pair Coh:Sgl (OPair $empty (Pair (en0 $bullet) $bullet-)))))
      "其中第一个和最后一个表示" $tt:bold "和" $ff:bold ".")
   (P "中间的那个是" (Em "交") ". 尽管它在系统" $sysF
      "中是不可定义的, 但是它可以被认为是这样的程序: 它读入两个token流, 并输出两者共有的那些token. 它是一个均匀的"
      (Em "线性") "函数" (&lpop (&tensor $X $X) $X) ", 而" $tt:bold "和" $ff:bold "是线性的"
      (&lpop (&with $X $X) $X) ", 因为它们只使用其参数之一. 因此, 我们可以通过考虑" (Q "线性布尔值")
      (MB (PI $X (&lpop (&with $X $X) $X)))
      "来消除交.")
   (P "从语义上说, 这个" (Em "双") "线性函数就是二元的交, 它在我们的domain中是可以均匀地定义的, 因为这些domain是有界完备的 "
      "(具有有上界的点集的并). 因此, 有人可能会想象, 如果我们扩张我们的domain类以包括Jung的" (Q "L-domain")
      ", 它就不再是可定义的了. 在L-domain中, 对于每个点" (&in $a $AAAA) ", 集合"
      (&def= (down $a) (SetOf $a^ (&<= $a^ $a)))
      "是一个完备格. 不幸的是, 就像Hydra一样, " (Q "交") "函数只是变得更加复杂了: 我们可以将" (appl $m $a $b)
      "定义为集合" (SetOf $c (&cm (&<= $c $a) (&<= $c $b))) "在" (down $a) "中的并. 只要我们只考虑这样的domain, 即在格"
      (down $a) "中二元的交对于任意的并分配, 那么" (&: $m (&lpop (&tensor $AAAA $AAAA) $AAAA))
      "就是双线性的, 并且在我们所定义的意义下是均匀的. 通过迭代它, 我们会得到" $Bool:body "的无限多个额外的点" --
      "只不过情况比这还要糟糕, 因为原先的大小问题又再次出现, 而我们甚至再也不能在语义中构成多态类型了! "
      "{原注: 这两个迄今未发表的观察是由本附录的作者在本书的初版之后作出的.}")
   (Sec "A.4" "项的解释")
   (P "在概述了记号之后, 我们现在将解释项, 并用coherence空间给出" $sysF "的形式语义.")
   (P "回忆一下, 一个具有" $n "个自由类型变量" $XX:list "的类型" $T "由一个稳定函子" (Map (Sem $T) $Gem^n $Gem)
      "解释. 令" $t "是类型" $T "的一个项, 具有类型为" (&cm $U_1 $..h (sub-m $U)) "的自由变量"
      (&cm (sub-1 $x) $..h (sub-m $x)) ", 其中诸" $U:seq "的自由变量包括在诸" $X:seq "之中. 那么, " $t
      "同样给" $Gem^n "中的每个" $n "元组" $AAAA:seq "和每个" $m "元组" (&in (sub-j $b) (SemA (sub-j $U) $AAAA:seq))
      "指派一个点" (&in $c (SemA $T $AAAA:seq)) ". 当然, 函数" (&\|-> $b:seq $c)
      "必须是稳定的, 而我们可以通过将" $t "替换为" (LAM $x:seq $t) ", 并将" $T "替换为"
      (&-> $U_1 $..h (sub-m $U) $T) ", 使得" (&= $m $0) ", 从而简化问题. 我们必须考虑当我们变动诸" $AAAA_i
      "时会发生什么.")
   (Ssec "A.4.1" "可变coherence空间")
   (P "令" (Map $TTTT $Gem $Gem) "是任意的稳定函子, 而" (&in (app $tau $AAAA) (app $TTTT $AAAA))
      "是点的一个选取. 令" (Emb $e $AAAA^ $AAAA) "是一个刚性嵌入; 我们想要使得" $tau "相对于它是" (Q "单调的")
      ". 我们可以使用第" (SecRef "A.3.1") "小节的想法来做到这一点: 我们想要"
      (MB (&<= (app $tau $AAAA^) (app (neg (app $TTTT $e)) (app $tau $AAAA))))
      "而当嵌入是子空间包含时, 它就变成了"
      (MB (&sub (app $tau $AAAA^) (&cap (app $tau $AAAA) (WebT $AAAA^))) "."))
   (P "我们将使用可分性性质来表明, 稳定性在这里迫使等式成立. 以下的引理归功于Eugenio Moggi.")
   (Lem "令" (Emb $e $AAAA^ $AAAA) "是一个刚性嵌入. 令" (AmSum $AAAA^ $AAAA) "是这样的coherence空间, 其网由"
        (Web $AAAA) "的两个不相干的副本构成, 并且子图" (Web $AAAA^) "被等同起来. 那么, " $AAAA "具有两个到"
        (AmSum $AAAA^ $AAAA) "之中的典范刚性嵌入, 并且它们的交是" $AAAA^ "." Q.E.D.)
   (P $tau "是一个从" $Gem "出发的稳定函数意味着什么呢? 我们还没有给出陪域, {原注: 它是我们在第"
      (SecRef "A.3.1") "小节里遇到的全范畴" (SIGMA* $X (app $TTTT $X)) ".} 但是我们仍然可以使用对于"
      (Emb $e $AAAA $BBBB) "将" (&<= $a $b) "定义为" (&<= $a (ap (neg $e) $b)) "来算出交. 将" $AAAA "在"
      (AmSum $AAAA^ $AAAA) "里的两个副本记作" $AAAA_1 "和" $AAAA_2 ", 它们的交是" $AAAA^ ".")
   (P "使用不等式的" (Q "投影") "形式, " (Pair $AAAA^^ $beta) "在交之中, 当且仅当"
      (MB (Tab "center"
               (list (&sub $AAAA^^ (&cap $AAAA_1 $AAAA_2)))
               (list (: $beta $in (&= (&cap (app $tau $AAAA_1) (WebT $AAAA^^))
                                      (&cap (app $tau $AAAA) (WebT $AAAA^^)))))
               (list (: $beta $in (&= (&cap (app $tau $AAAA_2) (WebT $AAAA^^))
                                      (&cap (app $tau $AAAA) (WebT $AAAA^^)))))))
      "因此, 在" $AAAA_1 "和" $AAAA_2 "处的值的交就是"
      (MB (&cap (app $tau $AAAA) (WebT $AAAA^)) ".")
      "根据稳定性, 这必须是在" $AAAA^ "处的值. 这就证明了以下的命题.")
   (Prop "令" $tau "是可变coherence空间" (appl $TTTT $X_1 $..h (_ $X $n)) "的一个对象, 而"
         (Emb (sub-i $e) (_prime $AAAA $i) $AAAA_i) "是刚性嵌入. 那么"
         (MB (&= (app $tau $AAAA^:seq) (&cap (app $tau $AAAA:seq) (WebT $AAAA^:seq))))
         "{原注: 注意到这个等式只对于" (Em "类型") "变量成立, 而对于在普通domain上的依赖不成立.} 而且的确, 如果"
         $tau "满足这个条件, 那么它是稳定的." Q.E.D.)
   (Ssec "A.4.2" "token的相干性")
   (P "实际上, 这个引理告诉我们的还要稍多一些. " (&= $BBBB (AmSum $AAAA^ $AAAA)) "具有一个自同构" $e ", 它交换" $AAAA
      "的两个副本. 它必须固定" (app $tau $BBBB) ", 因而如果" (&in $beta (Tr* (app $tau $BBBB))) ", 那么"
      (ap $e $beta) "也在这个迹之中, " (Em "因此必须与" $beta "相干") ". 于是,")
   (Lem "令" (&in $beta (WebT $AAAA)) ", 而" (Emb (&cm $e_1 $e_2) $AAAA $BBBB) "是两个嵌入. 那么在"
        (app $TTTT $BBBB) "中有" (&coh (ap $e_1 $beta) (ap $e_2 $beta)) ". {译注: 原文此处写作在" $BBBB "中, 应为笔误.}" Q.E.D.)
   (P "其逆成立:")
   (Lem "令" (&in $beta (WebT $AAAA)) "满足 (i) " $AAAA "对于" $beta "是极小的, 并且 (ii) " $beta "在" $AAAA
        "到另一个domain之中的任意一对嵌入之下具有相干的像. 那么, 存在类型" $TTTT "的一个对象" $tau_Ab
        ", 它在" (app $TTTT $BBBB) "处的值是"
        (MB (SetOf (App1 $TTTT $e $beta) (Emb $e $AAAA $BBBB)) ",")
        "而且它是" (Em "原子的") ", 即没有非平凡的子对象." Q.E.D.)
   (P "为了测试这个条件, 我们只需要考虑大小至多为" (Web $AAAA) "的两倍的图, 因而, 确定" (Pair $AAAA $beta)
      "是否满足这个条件, 只需要一个有限的计算. {原注: 尽管它看起来会是" (^ (Web $AAAA) $2)
      "的指数级的.} 对于任何给定的类型, 这些token是递归可枚举的. 因为" $tau_Ab "是原子的, 所以对于"
      (PI $X (app $TTTT $X)) "我们必须只有" (Em "一个") "token, 因而对于任何满足" (&= (ap $e $beta) $beta^) "的"
      (&: $e (&sime $AAAA $AAAA^)) ", " (Pair $AAAA $beta) "和" (Pair $AAAA^ $beta^) "都被等同起来.")
   (P "我们仍然必须说明什么时候这些token是相干的.")
   (let ((A1b1 (Pair $AAAA_1 $beta_1)) (A2b2 (Pair $AAAA_2 (sub-2 $beta))))
     (Lem "令" (&in $beta_1 (WebT $AAAA_1)) "和" (&in (sub-2 $beta) (WebT $AAAA_2)) "各自满足这些条件. 那么, 在每个coherence空间"
          $BBBB "处都有" (&coh (app (_ $tau A1b1) $BBBB) (app (_ $tau A2b2) $BBBB)) ", 当且仅当对于每对嵌入"
          (Emb $e_1 $AAAA_1 $CCCC) ", " (Emb $e_2 $AAAA_2 $CCCC) ", 我们有"
          (&coh (App1 $TTTT $e_1 $beta_1) (App1 $TTTT $e_2 (sub-2 $beta))) ". {译注: 原文此处写作"
          (&coh (App1 $TTTT $e_1 $beta) (App1 $TTTT $e_2 $beta)) ", 应为笔误.}" Q.E.D.))
   (P "最终, 这使得我们能够计算任意的可变coherence空间的全称抽象.")
   (Prop "令" (Map $TTTT $Gem $Gem) "是一个稳定函子. 那么, 它的全称抽象" (PI $X (app $TTTT $X))
         "是这样的coherence空间, 其token是满足以下条件的序对" (Pair $AAAA $beta) "的等价类:"
         (Ul (Li (&in $beta (WebT $AAAA)))
             (Li $AAAA "对此是极小的, 即如果" (&sub $AAAA^ $AAAA) "且" (&in $beta (WebT $AAAA^)) ", 那么"
                 (&= $AAAA^ $AAAA) " (因而" $AAAA "是有限的).")
             (Li "对于任意两个刚性嵌入" (Emb (&cm $e_1 $e_2) $AAAA $BBBB) ", 我们在" (app $TTTT $BBBB) "中有"
                 (MB (&coh (App1 $TTTT $e_1 $beta) (App1 $TTTT $e_2 $beta)) "."))
             (Li (Pair $AAAA $beta) "被等同于" (Pair $AAAA^ $beta^) ", 当且仅当" (&: $e (&sime $AAAA $AAAA^))
                 "且" (&= (App1 $TTTT $e $beta) $beta^) " (因而" (Web $AAAA) "可以被取为" $NN "的一个子集).")
             (Li (Pair $AAAA $beta) "与" (Pair $AAAA^ $beta^) "相干, 当且仅当对于每对嵌入" (Emb $e $AAAA $BBBB)
                 "和" (Emb (&prime $e) $AAAA^ $BBBB) ", 我们有"
                 (&coh (App1 $TTTT $e $beta) (App1 $TTTT (&prime $e) $beta^)) ".")))
   (Pf (PI $X (app $TTTT $X)) "是一个coherence空间, 因为如果任意的" (Pair $AAAA $beta) "在一个点中出现, 那么整个"
       $tau_Ab "也在其中出现, 而这些东西的任意相干的并都产生一个均匀的元素.")
   (P "我们应该证明, 如果" (Map $TTTT (&c* $Gem $Gem) $Gem) "是稳定的, 那么" (Map (PI $X $TTTT) $Gem $Gem)
      "也是稳定的, 还应该检查正负判据仍然有效.")
   (Ssec "A.4.3" $sysF "的解释")
   (P "让我们通过完整地列出" $sysF "的coherence空间语义来进行总结. 具有" $n "个自由变量" $X:seq "的" (Em "类型") $U
      "被解释为一个稳定函子" (Map (Sem $U) $Gem^n $Gem) ", 如第" (SecRef "A.3") "节所述, 并附加以下子句"
      (Ol #:attr* '((start "4"))
          (Li "如果" (&= $U (PI $X $T)) ", 那么" (SemA $U $AAAA:seq) "的网如前面的命题所给出的那样, 其中"
              (&= (app $TTTT $X) (appl (Sem $T) $AAAA:seq $X)) ". 由" (Emb $e:seq $AAAA^:seq $AAAA:seq)
              "诱导的嵌入将" (SemA $U $AAAA^:seq) "的token映射为将其中的" (_prime $alpha $i) "替换为"
              (ap (sub-i $e) (_prime $alpha $i)) "所得的相应token.")))
   (P "具有" $m "个类型为" $U:seq "的自由变量" $x:seq "的类型" $T "的" (Em "项") $t " (" (&cm $T $U:seq)
      "的自由类型变量是" $X:seq ") 被解释为给每个" $AAAA:seq "指派一个稳定函数"
      (MB (&: (SemA $t $AAAA:seq)
              (&-> (&with (SemA $U_1 $AAAA:seq) $..h (SemA (sub-m $U) $AAAA:seq)) (SemA $T $AAAA:seq))))
      "使得对于" (Emb $e:seq $AAAA^:seq $AAAA:seq) "和" (&in (sub-j $b) (SemA (sub-j $U) $AAAA:seq)) ", "
      (Em "均匀性等式") "成立:"
      (MB (&= (app (neg (SemA $T $e:seq)) (SemA $t $AAAA:seq $b:seq))
              (app (SemA $t $AAAA^:seq) (app (neg (SemA $U:seq $e:seq)) $b:seq))) "."))
   (P "具体说来,"
      (Ol (Li (Em "变量") (sub-j $x) "由第" $j "个积投影解释."
              (MB (&= (SemA (sub-j $x) $AAAA:seq $b:seq) (sub-j $b))))
          (Li (Em $lambda "抽象") (LAM $x $u) "的解释借助迹由" $u "的解释给出:"
              (MB (&= (SemA (LAM $x $u) $AAAA:seq $b:seq)
                      (SetOf (OPair $c $delta-)
                             (&in $delta (appl (SemA $u $AAAA:seq) $b:seq $c))
                             (Txt ", 其中" $c "是极小的")))))
          (Li (Em "应用") (Ap $u $v) "使用第" (SecRef "8.5.2") "小节的公式 (" $App:bold ") 来解释:"
              (MB (&= (SemA (Ap $u $v) $AAAA:seq $b:seq)
                      (SetOf $delta
                             (Exi (&sub $c (SemA $v $AAAA:seq $b:seq))
                                  (&in (OPair $c $delta-) (SemA $u $AAAA:seq $b:seq)))))))
          (Li (Em "全称抽象") (TLAM $X $v) "也由一个" (Q "迹") "给出:"
              (MB (&= (SemA (TLAM $X $v) $AAAA:seq $b:seq)
                      (SetOf (bra0 (Pair $CCCC $delta))
                             (&in $delta (app (appl (Sem $v) $AAAA:seq $CCCC) $b:seq))
                             (Txt ", 其中" $CCCC "是极小的"))))
              "其中" (bra0 (Pair $CCCC $delta)) "表示等价类: 每当" (&: $e (&sime $CCCC $CCCC^)) "且"
              (&= (app (app (appl (Sem $v) $AAAA:seq $e) $b:seq) $delta) (&prime $delta)) "时, "
              (Pair $CCCC $delta) "就被等同于" (Pair $CCCC^ (&prime $delta)) ".")
          (Li (Em "全称应用") (Ap $t $U) "由一个应用公式给出:"
              (MB (&= (SemA (Ap $t $U) $AAAA:seq $b:seq)
                      (SetOf $delta
                             (Exi (Emb $e $CCCC (SemA $U $AAAA:seq))
                                  (&in (bra0 (Pair $CCCC $delta)) (SemA $t $AAAA:seq $b:seq)))))))))
   (P "转换规则得到满足, 因为它们相当于" (PI $X (app $TTTT $X)) "的对象和" $TTTT "的可变对象之间的双射 "
      "(我们需要证明一个类似于第" (SecRef "9.2") "节中的那个的代换引理).")
   (Sec "A.5" "例子")
   (Ssec "A.5.1" "Of course")
   (P "我们的目标是计算我们在第" (SecRef "11.3") "节里用系统" $sysF "解释的那些简单类型的coherence空间指称, 即"
      (Em "积") "类型, " (Em "和") "类型与" (Em "存在") "类型. 它们本质上都是从" (PI $X (&-> (@-> $UUUU $X) $X))
      "导出的, {原注: " (Sem Type:Bool) "也是一个特殊情形, 如果我们在一个具有余积的范畴里允许将二元离散偏序集 "
      "(不是一个coherence空间) 作为domain " $UUUU ". 我们即将考虑的其他三个例子借助于恒等式"
      (&sime (&-> $UUUU $VVVV $X) (&-> (@c* $UUUU $VVVV) $X)) ", "
      (&sime (&c* (@-> $AAAA $X) (@-> $BBBB $X)) (&-> (@+ $AAAA $BBBB) $X)) "和"
      (&sime (PI $X (@-> (app $VVVV $X) $Y)) (&-> (@SIGMA* $X (app $VVVV $X)) $Y))
      "导出.} 所以我们将详细考虑它, 之后只是简单地陈述其他结果.")
   (P "即便有像" $UUUU "这样的常量, 正负判据仍然有效, 因而这个类型的一个token具有形式"
      (MB (Pair Coh:Sgl (OPair (SetOf (OPair (sub-i $u) $bullet-) $i:range) $bullet-)))
      "其中诸" (sub-i $u) "取遍" $UUUU "的有限团, 即" (Ofc $UUUU) "的token. 然而, 尽管只有一个token, 即" $bullet-
      ", 可以用来标记诸" (sub-i $u) ", 但是它可以重复出现; 因此, 该token由" (Ofc $UUUU)
      "的token的一个有限(两两不相干的)集合给出.")
   (P "换言之, 就指称而言,"
      (MB (&= (&sime (PI $X (&-> (@-> $UUUU $X) $X))
                     (Dual (@ (Ofc (@ (Dual (@ (Ofc $UUUU))))))))
              (Whynot (Ofc $UUUU))))
      "我们 (以一种轻微的滥用) 将其称为" $notnotU ".")
   (P "程序"
      (MB (Pair Coh:Sgl (OPair (en0 (OPair (sub-1 $u) $bullet-) (OPair (sub-2 $u) $bullet-)) $bullet-)))
      "在类型" $AAAA "处并给定稳定函数" (Map $f $UUUU $AAAA) "时的效果是, 检查迹" (Tr* $f) "并输出那些使得"
      (Pair (sub-1 $u) $alpha-) (Em "和") (Pair (sub-2 $u) $alpha-) (Em "都") "在其中的token " $alpha
      ". 这推广了我们在" (Sem Type:Bool) "中发现的交.")
   (P "将" $empty "添加到" $UUUU "中, 显然是系统" $sysF "的domain模型的一个不可避免的特征, 因为一个类型为" $notnotU
      "的程序没有终止的义务.")
   (P "看起来稍微有点奇特的是, 我们可以有" $UUUU "的两个有限的点 (或者说团) " (&<= (sub-1 $u) (sub-2 $u))
      ", 它们产生了类型" $notnotU "的" (Em "原子的") "token (在某些函数上, 一个会输出" $alpha
      "而另一个不会, 而在另一些函数上则相反). 这是" (Em "稳定") "解释和" (Em "Berry") "序的一个后果, "
      "而Berry序要比逐点序弱得多, 因为对于函数的测试不仅仅是数据" $u "对于输出" $alpha "是否" (Em "充分")
      " (如同在Scott的domain论中那样), 而且还有它是否" (Em "必要") "; 我们已经在第" (SecRef "8.5.4")
      "小节里评论过这一点.")
   (P "现在我们可以容易地计算积类型, 和类型与存在类型."
      (MB (&sime (PI $X (&-> (@-> $UUUU $VVVV $X) $X))
                 (NN (@with $UUUU $VVVV))
                 (Whynot (@tensor (Ofc $UUUU) (Ofc $VVVV)))))
      "其中我们将" $tensor "看作" (Q "线性合取") "."
      (MB (&sime (PI $X (&-> (@-> $UUUU $X) (@-> $VVVV $X) $X))
                 (NN (@+ $UUUU $VVVV))
                 (Whynot (@ (&oplus:small (Ofc $UUUU) (Ofc $VVVV))))))
      "注意到 (除了" (Q $whynot) "之外) 这就是我们在第" (SecRef "12") "章里最终选定的那种和."
      (MB (&sime (PI $Y (&-> (@PI $X (@-> $VVVV $Y)) $Y))
                 (NN (@SIGMA* $X $VVVV))))
      "其中, 对于一个可变类型" (Map $TTTT $Gem $Gem) ", " (SIGMA* $X (app $TTTT $X)) "是我们在第"
      (SecRef "A.3.1") "小节里遇到的全范畴.")
   (Ssec "A.5.2" "自然数")
   (P "最后, 让我们应用我们的技术来计算"
      (MB (&= Type:Int (PI $X (&-> $X (@ $X->X) $X))))
      "的指称. 回忆一下, 除了" $sysF "的项以外, 我们已经遇到过未定义的项" $bottom "和二元的交" $conj
      ". 我们将会看到, 当我们试图对于这个类型的token进行分类时, 线性逻辑又再次出现了.")
   (P "用" (Q "线性") "类型构造子来说, 我们必须考虑"
      (MB (Dual (@tensor (Ofc $AAAA)
                         (Ofc (@ (Dual (@tensor (Ofc $AAAA) (Dual $AAAA)))))
                         (Dual $AAAA))))
      "其token具有形式"
      (MB (OPair $a (Pair (SetOf (OPair (sub-i $b) (OverBar (sub-i $gamma))) $i:range) $delta-)) ".")
      "使用" (Q "正负") "判据, 我们必须有"
      (MB (&= (Web $AAAA)
              (&cup (en0 $delta) (Cup (&= $i $1) $k (sub-i $b)))
              (&cup $a (en0 (sub-1 $gamma) $..h (sub-k $gamma)))) "."))
   (P "最简单的情形是" (&= $k $0) ", 因而" (&= $a (en0 $delta)) ". 这给出了数码" (OverBar $0)
      ", 它被解释为将起始值复制到输出, 而忽略转移函数的程序. " Type:Int "的相应的token不过就是"
      (MB (Pair Coh:Sgl (OPair (en0 $bullet) (Pair $empty $bullet-))) ".")
      "交这一现象 (在最简单的情形下) 表现为token"
      (MB (Pair Coh:Sgl
                (OPair (en0 $alpha) (Pair (en0 (OPair (en0 $alpha) $alpha-)) $alpha-))))
      "但是类似的潜在token"
      (MB (Pair (&coh $alpha $beta)
                (OPair (en0 $alpha) (Pair (en0 (OPair (en0 $beta) $beta-)) $alpha-))))
      "(尽管它通过了正负判据) 实际上并不是这个类型的一个有效token.")
   (P "转向句法并找出数码" (OverBar $1) "的token, 要更加富有启发性. 使用第" (SecRef "A.4.3") "小节来计算"
      (Sem (TLAM $X (LAM $x (LAM $y (Ap $y $x))))) ", 我们得到形式为"
      (MB (Pair $AAAA (OPair $a (Pair (en0 (OPair $a $gamma-)) $gamma-))))
      "的token, 其中" (Web $AAAA) "由团" $a "和token " $gamma "构成."
      (Ul (Li "如果" (&= $a $empty) ", 那么我们有这样的程序, 它忽略起始值流以及转移函数流上的所有东西, "
              "只有其值的" (Q "常值") "部分除外, 而这一部分被复制到输出.")
          (Li "如果" $a "具有" $m "个元素, 那么该程序读入转移函数的那个恰好读其输入" $m
              "次的部分, 并将其应用于起始值 (它读了" $m "次). " (Em "但是,"))
          (Li "如果" (&in $gamma $a) ", 那么该程序只输出转移函数的结果中包含在输入里的那个部分.")
          (Li "如果" (&!in $gamma $a) ", 那么它只输出" (Em "不") "包含在输入里的那个部分. " (Em "但是,"))
          (Li "如果" (&coh $gamma $alpha) ", 其中" $alpha "取遍团" $a "的" $m "个token中的" $r "个, 那么" $gamma
              "只在输入和输出以这种方式相干的那些情形下才被输出.")))
   (P "所以, 即便是数码" (OverBar $1) "也是一头非常复杂的野兽: 它相当于将转移函数分解为一个" (Q "多项式") ", 其第" $m
      "项恰好读其输入" $m "次. 它还根据输入和输出之间的关系进一步分解这些项.")
   (P "显然, 随着我们考虑更大的数码, 这些复杂之处会成倍增加. 连同" $empty "和交一起, 它们是否提供了" Type:Int
      "的token的一个完全的分类呢? " (&-> Type:Int Type:Int) "看起来又是什么样子呢?")
   (Ssec "A.5.3" "线性数码")
   (P "我们可以尝试通过考虑自然数的一种类似于线性布尔值的线性版本来给这种混乱带来一些秩序."
      (MB (&= $LInt (PI $X (&lpop $X (@-> (@lpop $X $X) $X)))))
      "(我们留下了一个经典蕴涵!) 这样做的效果是将" $a "替换为" (en0 $alpha) ", 并将" (sub-i $b) "替换为"
      (en0 (sub-i $beta)) ", 那么正负判据给出了"
      (MB (&= (Web $AAAA)
              (en0 $alpha (sub-1 $gamma) $..h (sub-k $gamma))
              (en0 $beta_1 $..h (sub-k $beta) $delta)))
      "它们不必是互异的. 除了由相干性给出的无向图结构以外, 配对" (OPair (sub-i $beta) (OverBar (sub-i $gamma)))
      "还在" $AAAA "上诱导了一个" (Q "转移关系") ".")
   (P (Em "线性数码") (OverBar $k) "由形式为"
      (MB (&cm (&= $alpha (sub-1 $gamma)) (&= $beta_1 (sub-2 $gamma)) $..h
               (&= (_ $beta $k-1) (sub-k $gamma)) (&= (sub-k $beta) $delta)))
      "的token构成, 仅受制于" (&<==> (&coh (sub-i $alpha) (sub-j $alpha)) (&coh (_ $alpha $i+1) (_ $alpha $j+1)))
      -- "所以它们仍然有相当多! 更一般地, 转移关系保持相干性, 反射不相干性, 并且包含一条从" $alpha "经由任意给定的token到"
      $delta "的路径. 请读者验证这一刻画, 并确定什么时候两个这样的token是相干的.")
   (Sec "A.6" "全domain")
   (P "正如我们已经说过的那样, domain论的解释必然会引入像" $empty "这样的部分元素, 而在coherence空间的情形下还会引入"
      (Q "交") "运算. 然而, 我们可以使用一种与我们用于可归约性和可实现性的方法类似的方法, 来尝试摆脱这些东西.")
   (P "和前面的两种情形一样, 我们允许" (Em "任意的") "子集" (&sub $RRRR $AAAA) "作为coherence空间" $AAAA "的一个"
      (Em "全性候选") ". 那么"
      (Ol (Li "如果" $RRRR "是" $AAAA "的一个全性候选, 而" $SSSS "是" $BBBB "的一个全性候选, 那么我们用"
              (&-> $RRRR $SSSS) "表示类型" (&-> $AAAA $BBBB) "的所有满足"
              (&=> (&in $a $RRRR) (&in (ap $f $a) $SSSS)) "的对象" $f "的集合.")
          (Li "如果" (: $T (bra0 (&cm $X $Y:seq))) "是一个具有自由变量" $X "和" $Y:seq "的类型, 而" $SSSS:seq
              "是coherence空间" $BBBB:seq "的全性候选, 那么" (&in $f (PI $X (: $T (bra0 $SSSS:seq)))) ", 即" $f
              "对于coherence空间" (SemA (PI $X $T) $BBBB:seq) "是全的, 如果对于每个空间" $AAAA "和"
              (appl (Sem $T) $AAAA $BBBB:seq) "的每个候选" $RRRR ", 我们有"
              (&in (app $f $AAAA) (: $T (bra0 (&cm $RRRR $SSSS:seq)))) ".")))
   (P "和可归约性以及可实现性一样, 对于封闭类型没有参数性遗留下来.")
   (P "这一主题在 " (Cite* "Gir85") " 中得到了更广泛的讨论, 我们仅从中引用以下结果:")
   (Prop "如果" $t "是封闭类型" $T "的一个封闭项, 那么" (Sem $t) "是全的." Q.E.D.)
   (Prop Type:Bool "和" Type:Int "的指称中的全对象恰好是真值和数码." Q.E.D.)
   ))
