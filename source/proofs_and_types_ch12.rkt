#lang racket
(provide proofs_and_types_ch12)
(require SMathML "proofs_and_types_defs.rkt")
(define (Eps U) (_ $epsilon U))
(define (iota1 t) (ap $iota^1 t))
(define (iota2 t) (ap $iota^2 t))
(define (@iota1 t) (@ (iota1 t)))
(define (@iota2 t) (@ (iota2 t)))
;(DELTA x u y v t) is the case analysis of t
(define (DELTA x u y v . t*)
  (apply split2 $delta (: x $. u) (: y $. v) t*))
(define (@DELTA . x*) (@ (apply DELTA x*)))
(define DELTA:eta
  (lambda t* (apply DELTA $x (@iota1 $x) $y (@iota2 $y) t*)))
(define $E:elim (Sf "E"))
(define (small-op op) (set-attr* op 'largeop "false"))
(define $dsum (small-op $oplus))
(define $tens (small-op $tensor))
(define $amalg (Mo "&#x2A3F;"))
(define-infix*
  (&amalg $amalg)
  (&dsum $dsum)
  (&tens $tens)
  (&simeq (Mo "&sime;")))
(define-@lized-op*
  (@amalg &amalg)
  (@tens &tens)
  (@coh &coh))
(define $amalg^1 (^ (Rm "&#x2A3F;") $1))
(define $amalg^2 (^ (Rm "&#x2A3F;") $2))
(define $Inj (ScrName "I" "nj"))
(define $Inj^1 (^ $Inj $1))
(define $Inj^2 (^ $Inj $2))
(define $Lin (ScrName "L" "in"))
(define $Delin (ScrName "D" "elin"))
(define $Trlin (ScrName "T" "rlin"))
(define (Lin F) (app $Lin F))
(define $Lin:cond (@ (Bf "Lin")))
(define $St:cond (@ (Bf "St")))
(define Coh:Int+ (^ Coh:Int $+))
(define Coh:Int< (^ Coh:Int $<))
(define $a_o (_ $a (Mo "&#x2218;")))
(define $a^^ (&Prime $a))
(define (SetOf x . P*) (cur0 (: x $: (apply Txt P*))))
(define (OverTilde x) (Mover #:attr* '((accent "true")) x (Mo "&#x2DC;")))
(define (OverRing x) (Mover #:attr* '((accent "true")) x (Mo "&#x2DA;")))
(define $0:bold (Mn "0" #:attr* '((mathvariant "bold"))))
(define $1:bold (Mn "1" #:attr* '((mathvariant "bold"))))
(define $b1 (setE $1))
(define $b2 (setE $2))
(define $Bdual (Dual $BBBB))
(define $Adual (Dual $AAAA))
(define (CohMod A x y) (: (&coh x y) (Mod A)))
(define (IncohMod A x y) (: (&incoh x y) (Mod A)))
(define proofs_and_types_ch12
  (list
   (Chap "12" "和的coherence语义")
   (P "这里我们考虑第" (SecRef "10") "章所引入的" Type:Emp "和" $+ " (对应于" $bottom "和" $disj
      ") 的指称语义.")
   (P Type:Emp "自然地被解释为网为空的coherence空间" Coh:Emp ", 而" (Eps $U)
      "的解释立即随之得出. {原注: 熟悉范畴论的读者应该注意到" Type:Emp (Em "不是")
      "一个始对象. 在任何合理的domain范畴中这都是意料之中的事情, 因为在一个每个对象都有居民的"
      "非退化的笛卡尔闭范畴中不可能存在始对象 (如果有不动点的话, 每个对象就都有居民). 而对于线性逻辑, 这个问题就消失了, "
      "因为我们并不要求一个" (Em "笛卡尔") "闭范畴.}")
   (P "另一方面, 和则提出了一些微妙的问题. 当" $AAAA "和" $BBBB "是两个coherence空间时, "
      "只有一种显然的和的概念, 即下面所引入的" (Em "直和") ". 不幸的是, " $delta
      "模式没有得到解释. 这一反对意见对于其他种类的语义也成立, 例如Scott domain.")
   (P "在考察并拒绝了若干蒙混凑合的替代方案之后, 我们又被引回到原来的解决方案, 它对于" (Em "线性")
      "函数 (即保持并的函数) 是行得通的, 于是我们得到了和类型的一种表示:"
      (MB (&dsum (Ofc $AAAA) (Ofc $BBBB)))
      "正是这个分解成为了线性逻辑的起源: 运算" $dsum " (直和) 和" $ofc
      " (线性化) 实际上本身就是逻辑运算.")
   (Sec "12.1" "直和")
   (P "和类型的问题来源于不可能借助直和来定义解释:"
      (MB (&= (Web (&dsum $AAAA $BBBB))
              (&+ (Web $AAAA) (Web $BBBB))
              (&cup (&c* $b1 (Web $AAAA)) (&c* $b2 (Web $BBBB)))))
      (MB (Tab #:attr* '((columnspacing "0")) "left left"
               (list (CohMod (&dsum $AAAA $BBBB) (tu0 $1 $alpha) (tu0 $1 $alpha^))
                     (: (Side "如果&nbsp;") (CohMod $AAAA $alpha $alpha^)))
               (list (CohMod (&dsum $AAAA $BBBB) (tu0 $2 $beta) (tu0 $2 $beta^))
                     (: (Side "如果&nbsp;") (CohMod $BBBB $beta $beta^)))))
      "其他情况则为不相干.")
   (P "从domain论的角度来说, 这相当于取无交并, 并将元素" $empty "等同起来, 所以它有时被称为"
      (Em "融合和") ".")
   (P "如果我们定义从" $AAAA "到" (&dsum $AAAA $BBBB) "的(稳定)函数" $Inj^1 "和从" $BBBB "到"
      (&dsum $AAAA $BBBB) "的(稳定)函数" $Inj^2 "为"
      (MB (split32
           (&= (app $Inj^1 $a) (&c* $b1 $a))
           (&= (app $Inj^2 $b) (&c* $b2 $b))))
      "那么coherence空间" (&dsum $AAAA $BBBB) "的每个对象都可以写成" (app $Inj^1 $a) " (对于某个"
      (&in $a $AAAA) ") 或者" (app $Inj^2 $b) " (对于某个" (&in $b $BBBB)
      "). 这种表达是唯一的, 除了空集的情形: " (&= $empty (ap $Inj^1 $empty) (ap $Inj^2 $empty))
      ". 分解的这种非唯一性使得我们不可能由两个稳定函数, 即从" $AAAA "到" $CCCC "的" $F "和从" $BBBB "到" $CCCC
      "的" $G ", 来分情况地定义一个函数"
      (MB (split32
           (&= (app $H (app $Inj^1 $a)) (app $F $a))
           (&= (app $H (app $Inj^2 $b)) (app $G $b))))
      "的确, 对于参数" $empty "这会失败, 因为" (app $F $empty) "没有理由等于" (app $G $empty) ".")
   (Sec "12.2" "提升和")
   (P "第一种解决方案是给" (Web (&dsum $AAAA $BBBB)) "添加两个" (Em "标签") $1 "和" $2 "以形成"
      (&amalg $AAAA $BBBB) ": " $1 "与诸" (tu0 $1 $alpha) "相干, 但不与诸" (tu0 $2 $beta)
      "相干, 类似地" $2 "与诸" (tu0 $2 $beta) "相干, 但不与诸" (tu0 $1 $alpha) "相干.")
   (P "然后我们可以定义:"
      (MB (split32
           (&= (app $amalg^1 $a) (&cup $b1 (app $Inj^1 $a)))
           (&= (app $amalg^2 $b) (&cup $b2 (app $Inj^2 $b))))))
   (P "现在, 从" $F "和" $G "出发, 分情况定义是可能的:"
      (MB (split32
           (&= (app $H (app $amalg^1 $a)) (app $F $a))
           (&= (app $H (app $amalg^2 $b)) (app $G $b))))
      (MB (: (&= (app $H $c) $empty) (Side "如果&nbsp;") (&= (&cap $c (setE $1 $2)) $empty)))
      "换言之, 为了知道是否" (&in $gamma (app $H $c)) ", 我们在" $c "里寻找标签" $1 "或" $2
      ", 然后如果我们找到了一个 (比如说" $1 "), 我们就写下" (&= $c (app $amalg^1 $a)) ", 并询问是否"
      (&in $gamma (app $F $a)) ". {译注: 原文此处写作" (&in $gamma (app $G $a)) ", 应为笔误.}")
   (P "这种解决方案解释了标准转换模式:"
      (MB (split32
           (&~> (DELTA $x $u $y $v (@iota1 $r)) (subst $u $r $x))
           (&~> (DELTA $x $u $y $v (@iota2 $s)) (subst $v $s $y))))
      "然而, 项" (DELTA:eta $z) "的解释" $H ", 其由"
      (MB (split32
           (&= (app $H (app $amalg^1 $a)) (app $amalg^1 $a))
           (&= (app $H (app $amalg^2 $b)) (app $amalg^2 $b))))
      (MB (: (&= (app $H $c) $empty) (Side "如果&nbsp;") (&= (&cap $c (setE $1 $2)) $empty)))
      "定义, 并不总是满足" (&= (app $H $c) $c) ". 事实上, 只有对于形如" (app $amalg^1 $a) ", "
      (app $amalg^2 $b) "或者" $empty "的" $c ", 这个等式才得到满足.")
   (P "另一方面, 交换转换确实成立: 令" (&\|-> $t (Ap $E:elim $t)) "是一个消去, 具有形式" (pi1 $t)
      ", 或" (pi2 $t) ", 或" (Ap $t $w) ", 或" (Ap (Eps $U) $t) ", 或" (DELTA $x^ $u^ $y^ $v^ $t)
      ". 我们想要验证" (Ap $E:elim (@DELTA $x $u $y $v $t)) "和"
      (DELTA $x (@Ap $E:elim $u) $y (@Ap $E:elim $v) $t) "具有相同的解释. 在 (语义上) " $t "是"
      (ap $amalg^1 $a) "的情形下, 这两个表达式给出" (app (Sem (Ap $E:elim $u)) $a) ". 在"
      (&= (&cap $c (setE $1 $2)) $empty) "的情形下, 我们一方面得到" (app $E $empty) ", 其中" $E
      "是对应于" $E:elim "的稳定函数, 而另一方面得到" $empty "; 但是容易看出, 在所涉及的所有情形下都有"
      (&= (app $E $empty) $empty) " (" $E "是" (Em "严格的") ").")
   (P "话虽如此, 存在一个没有得到解释的等式 (无论它多么次要), 就意味着我们必须拒绝这种语义. "
      "即便我们不确定如何使用它, 等式"
      (MB (&= (DELTA:eta $t) $t))
      "在析取的隐含对称性中起着作用. 再说一次, 我们不是在不惜任何代价地寻找一个模型, "
      "而是在寻找一个令人信服的模型. 为此, 即便是次要的联结词 (例如" $disj
      ") 和边缘性的等式也是宝贵的, 因为它们显露出句法和语义之间的一些不协调之处. "
      "通过尝试分析这种不协调, 我们可以希望找到隐藏在句法之中的某些性质.")
   (Ssec "12.2.1" "dI-domain")
   (P "有一个简单的解决方案, 但是它要求放弃coherence空间: 让我们干脆说, 在" (&amalg $AAAA $BBBB)
      "中我们只考虑诸如" (ap $amalg^1 $a) ", " (ap $amalg^2 $b) "和" $empty "这样的对象. "
      "根据前文所述, 一切都会正常运作, 但是如此得到的结构不再是一个coherence空间: 的确, 如果"
      (&in $alpha (Web $AAAA)) ", 那么" (&= (ap $amalg^1 $alpha) (setE $1 (tu0 $1 $alpha))) "出现在"
      (&amalg $AAAA $BBBB) "中, 但是其子集" (setE (tu0 $1 $alpha)) "却没有.")
   (P "事实上, 我们看到有必要给" (Em "相干") "的想法添加一个" (Em "偏序关系") ", 这里是"
      (&< $1 (tu0 $1 $alpha)) ", " (&< $2 (tu0 $2 $beta)) ". 我们感兴趣的是空间的那些" (Em "向下封闭")
      "的相干子集: 如果" (: (&< $alpha^ $alpha) $in $a) ", 那么" (&in $alpha^ $a) ". 根据"
      (Cite* "Winskel") ", token应该被看作" (Q "事件") ", 其中相干规定了两个事件什么时候" (Em "可以")
      "共存, 而偏序" (&< $alpha^ $alpha) "是说, 如果事件" $alpha "出现, 那么事件" $alpha^ "也" (Em "必须")
      "出现. 这被称为一个" (Em "事件结构") "; " (Cite* "CGW86") "刻画了由此产生的空间, 它们恰好就是"
      (Cite* "Berry") "原来的" (Em "dI-domain") ".")
   (P "作为一个例子, 我们可以重新定义我们在第" (SecRef "9.3.2") "小节碰到过的" (Em "惰性自然数") Coh:Int+
      ". 显然, 对于" (&< $p $q) "我们想要" (&< (^ $p $+) $q) "和" (&< (^ $p $+) (^ $q $+))
      "; 于是我们可以表明, 相应的dI-domain" Coh:Int< "的点恰好就是诸" (OverTilde $p) ", " (OverRing $p)
      ", " $empty "和" (OverTilde $inf) ". 这三个空间满足" (Em "domain方程")
      (MB (split32
           (&simeq Coh:Int (&dsum Coh:Sgl Coh:Int))
           (&simeq Coh:Int+ (&dsum Coh:Sgl (@with Coh:Sgl Coh:Int+)))
           (&simeq Coh:Int< (&amalg Coh:Emp Coh:Int<))))
      "其中" Coh:Sgl "是恰有一个token的coherence空间 (第" (SecRef "12.6")
      "节). 这可以被用作定义归纳数据类型的另一种方式.")
   (P "这种解释所造成的损害是有限的, 因为我们可以要求对于所有的" (&in $alpha (Web $AAAA)) ", 由"
      (&< $alpha^ $alpha) "构成的集合是有限的, 这确保了有限集的向下闭包总是有限的, "
      "于是我们就免于我们对于Scott domain的反对意见之一.")
   (P "从语义上说, 这种解释没有什么别的可挑剔的, 它能够解释所有合理的构造. 但是另一方面, "
      "它迫使我们离开coherence空间的类, 并且使用了一个损害系统的概念简洁性的序关系.")
   (P "这将我们引向寻找某种别的东西, 它确实能够保持这个类. 代价将是和的一种更加复杂的解释 "
      "(尽管我们基本上只是把和当作我们的语义想法的试金石才对它感兴趣), 但是我们会得到一个新颖的想法作为回报: "
      (Em "线性") ".")
   (P "我们将要给出的解释显然不是结合的. 有趣的是, Winskel的解释也不是: 的确, 如果"
      (&cm $AAAA $BBBB $CCCC) "是被看作事件结构 (带有平凡的序关系) 的coherence空间, 那么"
      (&amalg (@amalg $AAAA $BBBB) $CCCC) "和" (&amalg $AAAA (@amalg $BBBB $CCCC)) "并不相同:")
   (diagram 600 220
            (:math 50 20 #:w 90 (tu0 $1 (tu0 $1 $alpha)))
            (:math 140 20 #:w 90 (tu0 $1 (tu0 $2 $beta)))
            (:seg 50 35 50 65)
            (:seg 140 35 140 65)
            (:math 50 80 (tu0 $1 $1))
            (:math 140 80 (tu0 $1 $2))
            (:math 230 80 (tu0 $2 $gamma))
            (:seg 60 95 86 125)
            (:seg 130 95 104 125)
            (:seg 230 95 230 125)
            (:math 95 140 $1)
            (:math 230 140 $2)
            (:math 140 190 #:w 160 (&amalg (@amalg $AAAA $BBBB) $CCCC))
            (:math 370 80 (tu0 $1 $alpha))
            (:math 460 20 #:w 90 (tu0 $2 (tu0 $1 $beta)))
            (:math 550 20 #:w 90 (tu0 $2 (tu0 $2 $gamma)))
            (:seg 460 35 460 65)
            (:seg 550 35 550 65)
            (:math 460 80 (tu0 $2 $1))
            (:math 550 80 (tu0 $2 $2))
            (:seg 370 95 370 125)
            (:seg 470 95 496 125)
            (:seg 540 95 514 125)
            (:math 370 140 $1)
            (:math 505 140 $2)
            (:math 460 190 #:w 160 (&amalg $AAAA (@amalg $BBBB $CCCC))))
   (Sec "12.3" "线性")
   (P "我们已经说过, 运算" (&\|-> $t (Ap $t $u)) "是严格的, 即保持" $empty ". 比这更好的是, 它是"
      (Em "线性的") ". 现在让我们来看看这可以意味着什么. 令" $E "是从" (&-> $AAAA $BBBB) "到" $BBBB
      "的函数, 其由"
      (MB (&= (app $E $f) (app $f $a)))
      "定义, 其中" $a "是" $AAAA "的一个给定对象.")
   (P "让我们来算出" (Tr* $E) ": 我们必须找到所有的" (&in $beta (app $E $f)) ", 其中" $f "是极小的. 现在, "
      (: $beta $in (&= (app $E $f) (app $f $a))) "当且仅当存在某个" (&sub $a_o $a) "使得"
      (&in (tu0 $a_o $beta) $f) ". 所以极小的" $f "是单元素集" (setE (tu0 $a_o $beta)) ", 其中"
      (&sub $a_o $a) ", " $a_o "有限, 而" (Tr* $E) "的对象具有形式"
      (MB (: (tu0 (setE (tu0 $a_o $beta)) $beta)
             (Side "其中&nbsp;") (&cm (&in $beta (Web $BBBB)) (&sub $a_o $a) $a_o) (Mtext "有限") ".")))
   (P "一个从" $AAAA "到" $BBBB "的稳定函数" $F "是" (Em "线性的") ", 恰好就是说" (Tr* $F) "由序对"
      (tu0 (setE $alpha) $beta) "构成, 其中" (&in $alpha (Web $AAAA)) "而" (&in $beta (Web $BBBB)) ".")
   (Ssec "12.3.1" "借助保持性的刻画")
   (P "让我们来看看线性函数的一些性质.")
   (Ol #:attr* '((type "i"))
       (Li (&= (app $F $empty) $empty) ". 的确, 要有" (&in $beta (app $F $empty)) ", 我们就需要"
           (&sub $a_o $empty) "使得" (&in (tu0 $a_o $beta) (Tr* $F)) "; 但是" (&= $a_o $empty)
           ", 所以它不可能是一个单元素集.")
       (Li "如果" (&in (&cup $a_1 $a_2) $AAAA) ", 那么"
           (&= (app $F (&cup $a_1 $a_2)) (&cup (app $F $a_1) (app $F $a_2))) ". 显然, "
           (&sub (&cup (app $F $a_1) (app $F $a_2)) (app $F (&cup $a_1 $a_2))) ". 反过来, 如果"
           (&in $beta (app $F (&cup $a_1 $a_2))) ", 那就意味着存在某个" (&sub $a^ (&cup $a_1 $a_2)) "使得"
           (&in (tu0 $a^ $beta) (Tr* $F)) "; 但" $a^ "是一个单元素集, 所以要么" (&sub $a^ $a_1)
           ", 在这种情形下" (&in $beta (app $F $a_1)) ", 要么" (&sub $a^ $a_2) ", 在这种情形下"
           (&in $beta (app $F $a_2)) "."))
   (P "这些性质刻画了线性的稳定函数; 的确, 如果" (&in $beta (app $F $a)) ", 其中" $a "是极小的, 那么" $a
      "必然是一个单元素集:")
   (Ol #:attr* '((type "i"))
       (Li (&= (app $F $empty) $empty) ", 所以" (&!= $a $empty) ".")
       (Li "如果" (&= $a (&cup $a^ $a^^)) ", 那么" (&= (app $F $a) (&cup (app $F $a^) (app $F $a^^)))
           ", 所以" (&in $beta (app $F $a^)) "或者" (&in $beta (app $F $a^^)) "; 因此, 如果" $a
           "不是一个单元素集, 那么我们就可以找到一个分解" (&= $a (&cup $a^ $a^^)) ", 而这与" $a "的极小性相矛盾."))
   (P "性质(i)和(ii)与对于滤过并的保持结合为" $Lin:cond ":"
      (MB (Tab "center"
               (list (: (Mtext "如果&nbsp;") (&sub $A $AAAA) (Mtext ", 并且对于所有&nbsp;")
                        (&in (&cm $a_1 $a_2) $A) (Mtext "都有&nbsp;") (&in (&cup $a_1 $a_2) $AAAA) $cm))
               (list (: (Mtext "那么&nbsp;")
                        (&= (app $F (Cup $A)) (Cup (SetOf (app $F $a) (&in $a $A)))))))))
   (P "注意到这个条件符合coherence空间的精神, 而coherence空间必须对于两两有界的并封闭. 因此, 我们可以通过" $Lin:cond "和"
      $St:cond "来定义从" $AAAA "到" $BBBB "的" (Em "线性稳定函数") ":"
      (MB (: (Mtext "如果&nbsp;") (&in (&cup $a_1 $a_2) $AAAA) (Mtext ", 那么&nbsp;")
             (&= (app $F (&cap $a_1 $a_2)) (&cap (app $F $a_1) (app $F $a_2)))))
      $F "的单调性是" $Lin:cond "的一个推论.")
   (Ssec "12.3.2" "线性蕴涵")
   (P "为了给出借助保持性的刻画, 我们偏离了迹. 回到迹上来, 如果我们知道" $F "是线性的, 那么我们就可以丢弃"
      (Tr* $F) "中的单元素集符号:"
      (MB (&= (app $Trlin $F)
              (SetOf (tu0 $alpha $beta) (&in $beta (app $F $alpha))))))
   (P "当" $F "取遍从" $AAAA "到" $BBBB "的稳定线性函数时, 所有的" (app $Trlin $F)
      "构成的集合形成了一个coherence空间" (&lpop $AAAA $BBBB) " (" (Em "线性蕴涵") "), 其中"
      (&= (Web (&lpop $AAAA $BBBB)) (&c* (Web $AAAA) (Web $BBBB))) ", 并且"
      (CohMod (&lpop $AAAA $BBBB) (tu0 $alpha $beta) (tu0 $alpha^ $beta^)) ", 如果")
   (Ol #:attr* '((type "i"))
       (Li (&=> (CohMod $AAAA $alpha $alpha^) (CohMod $BBBB $beta $beta^)))
       (Li (&=> (IncohMod $BBBB $beta $beta^) (IncohMod $AAAA $alpha $alpha^))))
   (P "其中我们引入了缩写:"
      (MB (: (IncohMod $AAAA $alpha $alpha^) (Side "表示&nbsp;") (&neg (@coh $alpha $alpha^))
             (Mtext "&nbsp;或者&nbsp;") (&= $alpha $alpha^)))
      "即" (Em "不相干") ".")
   (P "我们立即可以看出线性蕴涵的本质性质: " (Em "反对称性") ". 如果对于一个coherence空间" $AAAA
      ", 我们定义空间" $Adual " (" (Em "线性否定") ") 为"
      (MB (&= (Web $Adual) (Web $AAAA)))
      (MB (: (CohMod $Adual $alpha $alpha^) (Side "当且仅当") $quad (IncohMod $AAAA $alpha $alpha^)))
      "那么映射" (&\|-> (tu0 $alpha $beta) (tu0 $beta $alpha)) "是从" (&lpop $AAAA $BBBB) "到"
      (&lpop $Bdual $Adual) "的一个同构. 换言之, "
      (CohMod (&lpop $AAAA $BBBB) (tu0 $alpha $beta) (tu0 $alpha^ $beta^)) "当且仅当"
      (CohMod (&lpop $Bdual $Adual) (tu0 $beta $alpha) (tu0 $beta^ $alpha^)) ".")
   (P "这意味着什么呢? 一个稳定函数取" $AAAA "的一个输入并返回" $BBBB "的一个输出. 当该函数是线性的时候, "
      "这个过程可以被对偶地看作从" $BBBB "的一个输出 (即" $Bdual "的一个输入) 返回" $AAAA "的一个输入 (即"
      $Adual "的一个输出). 所以, 线性蕴涵引入了一种对称形式的函数依赖, 参数和结果的角色的对偶性由"
      (Em "线性否定") (&\|-> $AAAA $Adual) "所表达. 这类似于线性代数中的转置 (而不是求逆).")
   (P "为了使这有实际意义, 我们必须表明线性并不是一种例外的现象, 而我们将能够对称化这些函数性的情形.")
   (Sec "12.4" "线性化")
   (P "令" $AAAA "是一个coherence空间. 我们可以定义空间" (Ofc $AAAA) " (" (Q "of course " (: $AAAA)) ") 为"
      (MB (&= (Web (Ofc $AAAA)) (_ $AAAA (It "fin")) (SetOf (&in $a $AAAA) $a "有限")))
      (MB (: (CohMod (Ofc $AAAA) $a_1 $a_2) (Side "当且仅当") $quad (&in (&cup $a_1 $a_2) $AAAA))))
   (P "与" (Ofc $AAAA) "相关联的基本函数是"
      (MB (: (&\|-> $a (Ofc $a)) $= (SetOf $a_o (&cm (&sub $a_o $a) $a_o) "有限")))
      "其从" $AAAA "到" (Ofc $AAAA) ". 这个函数是稳定的, 但远非线性的!")
   (P "关于" (Ofc $AAAA) "的有趣之处在于, " (&-> $AAAA $BBBB) "等于" (&lpop (@ (Ofc $AAAA)) $BBBB)
      ", 这是容易表明的. 换言之, " (Em "只要我们改变源空间") ", 每个稳定函数都是线性的!")
   (P "让我们通过引入一些记号来将此精确化:"
      (Ul (Li "如果" $F "是从" $AAAA "到" $BBBB "的稳定函数, 我们由"
              (&= (app $Trlin (Lin $F)) (Tr* $F)) "定义一个从" (Ofc $AAAA) "到" $BBBB "的线性稳定函数"
              (Lin $F) ". 我们有:"
              (MB (&= (app (Lin $F) (Ofc $a)) (app $F $a)))
              "的确, 如果" (&in $beta (app $F $a)) ", 那么对于某个" (&sub $a_o $a) ", 我们有"
              (: (tu0 $a_o $beta) $in (&= (Tr* $F) (app $Trlin (Lin $F)))) "; 但是" (&in $a_o (Ofc $a))
              ", 所以" (&in $beta (app (Lin $F) (Ofc $a))) ". 类似地, 如果"
              (&in $beta (app (Lin $F) (Ofc $a))) ", 我们可以看出" (&in $beta (app $F $a)) ".")
          (Li "如果" $G "是从" (Ofc $AAAA) "到" $BBBB "的线性函数, 我们定义一个从" $AAAA "到" $BBBB
              "的稳定函数" (app $Delin $G) "为:"
              (MB (&= (app (app $Delin $G) $a) (app $G (Ofc $a)))))))
   (P "容易看出" $Lin "和" $Delin "是互逆的运算, {原注: 从范畴论的角度来说, 这是说" $ofc
      "是从coherence空间和" (Em "线性") "映射到coherence空间和" (Em "稳定") "映射的遗忘函子的左伴随.} 而且特别地, 等式"
      (&= (app (Lin $F) (Ofc $a)) (app $F $a)) "刻画了" (Lin $F) ".")
   (P "现在我们可以非常清楚地看到可逆性对于普通的蕴涵是如何运作的:"
      (MB (: (&= (&-> $AAAA $BBBB) (&lpop (Ofc $AAAA) $BBBB)) (Mo "&sime;")
             (&= (&lpop $Bdual (Dual (@ (Ofc $AAAA)))) (&lpop $Bdual (Whynot (@ $Adual))))))
      (MB (: (Mtext "其中&nbsp;") (&def= (Whynot $CCCC) (Dual (@ (Ofc (@ (Dual $CCCC))))))))
      "换言之, (非线性)蕴涵是可逆的, 但是这需要一些复杂的构造, 它们与我们出发时的函数直觉没有任何联系.")
   (P "所有这些都在将我们引向岔路, 引向线性逻辑, 而我们将只限于完成对于和的解释.")
   (Sec "12.5" "线性化的和")
   (P "我们定义" (&= (&amalg $AAAA $BBBB) (&dsum (Ofc $AAAA) (Ofc $BBBB))) ", 并以显然的方式定义:"
      (MB (split32
           (&= (ap $amalg^1 $a) (&c* $b1 (Ofc $a)))
           (&= (ap $amalg^2 $b) (&c* $b2 (Ofc $b))))))
   (P "分情况定义不再是一个问题: 如果" $F "是从" $AAAA "到" $CCCC "的稳定函数, 而" $G "是从" $BBBB "到" $CCCC
      "的稳定函数, 那么定义从" (&amalg $AAAA $BBBB) "到" $CCCC "的" $H "为"
      (MB (split32
           (&= (app $H (&c* $b1 $A)) (app (Lin $F) $A))
           (&= (app $H (&c* $b2 $B)) (app (Lin $G) $B))))
      "这在" $empty "处没有冲突, 因为" (Lin $F) "和" (Lin $G) "是线性的, 于是" (&= (app $H $empty) $empty) ".")
   (P "这种解释并不特别经济, 但是它的优点在于利用了直和, 而不是任何更不易理解的考虑. 最重要的是, "
      "它暗示了和的一种分解, 这种分解显露出更加原始的运算: 我们在箭头的分解中所发现的" (Q (: $ofc))
      ", 以及作为和的真正析取性部分的" (Q (: $dsum)) ".")
   (P "让我们来检查我们想要解释的那些等式.")
   (P "如果" $F ", " $G "和" $a "是" (: $u (bra0 $x)) ", " (: $v (bra0 $y)) "和" $r "的解释, 那么"
      (DELTA $x $u $y $v (@iota1 $r)) "的解释是" (app (Lin $F) (Ofc $a)) ", 它等于" (subst $u $r $x)
      "的解释" (app $F $a) ". 类似地, 我们将解释转换"
      (&~> (DELTA $x $u $y $v (@iota2 $s)) (subst $v $s $y)) ".")
   (P "现在我们转向等式" (&= (DELTA:eta $t) $t) ". 首先, 我们看到"
      (&= (app (Lin $amalg^1) $A) (&c* $b1 $A)) ", 因为它是" (&= (app $F (Ofc $a)) (&c* $b1 (Ofc $a)))
      "的唯一线性解" $F ". 特别地, 如果" $t "被解释为" (&c* $b1 $A) ", 那么" (DELTA:eta $t) "被解释为"
      (&= (app (Lin $amalg^1) $A) (&c* $b1 $A)) ", 而类似地, 如果" $t "被解释为" (&c* $b2 $B) ", 那么"
      (DELTA:eta $t) "被解释为" (&= (app (Lin $amalg^2) $B) (&c* $b2 $B)) ".")
   (P "最后, 交换转换具有形式"
      (MB (&~> (Ap $E:elim (@DELTA $x $u $y $v $t))
               (DELTA $x (@Ap $E:elim $u) $y (@Ap $E:elim $v) $t)))
      "其中" $E:elim "是一个消去. " (Em "在每种情形下") ", 容易看出相应的函数" $E "都是" (Em "线性的")
      ". 所以, 只需证明如果" $E "是线性的, 那么由" (&compose $E $F) "和" (&compose $E $G)
      "分情况定义的函数是" (&compose $E $H) ", 其中" $H "由" $F "和" $G "分情况定义. 但是, 这是"
      (MB (&= (Lin (&compose $E $F)) (&compose $E (Lin $F))))
      " (以及类似的" (&= (Lin (&compose $E $G)) (&compose $E (Lin $G))) ") 的一个推论, 而它立即由"
      (Lin (&compose $E $F)) "的刻画得出.")
   (P "在交换转换的解释中, 消去是线性的这一点当然至关重要.")
   (P "直和是直积的对偶:"
      (MB (&= (Dual (@with $AAAA $BBBB)) (&dsum $Adual $Bdual)))
      "与" $dsum "打交道当然比与" (: $amalg) "打交道更有意思, 前者与" $with
      "有着简单的关系, 而后者的行为相当糟糕.")
   (Sec "12.6" "张量积和单位元")
   (P "直和构成了两个coherence空间的网的无交并, 那么图的积的意义是什么呢?")
   (P "我们定义" (&tens $AAAA $BBBB) "为这样的coherence空间, 其token是序对" (Pair $alpha $beta) ", 其中"
      (&in $alpha (Web $AAAA)) "而" (&in $beta (Web $BBBB)) ", 带有相干关系"
      (MB (: (CohMod (&tens $AAAA $BBBB) (Pair $alpha $beta) (Pair $alpha^ $beta^))
             (Side "当且仅当") $quad (CohMod $AAAA $alpha $alpha^) (Mtext "&nbsp;且&nbsp;")
             (CohMod $BBBB $beta $beta^)))
      "这被称为" (Em "张量积") ". 张量积的对偶 (线性否定) 被称为" (Em "par") "或者" (Em "张量和") ":"
      (MB (&= (Dual (@tens $AAAA $BBBB)) (&par $Adual $Bdual)))
      "将其与" (Em "线性蕴涵") "相比较, 我们有"
      (MB (&= (&lpop $AAAA $BBBB) (&par $Adual $BBBB) (Dual (@tens $AAAA $Bdual)))))
   (P "最后, 四个结合性的二元运算" $dsum ", " $with ", " $tens "和" $par "各有一个单位元, 分别被称为"
      $0:bold ", " $top ", " $1:bold "和" $bottom " (见第" (SecRef "B.2")
      "节). 然而, 对于coherence空间而言它们两两重合:"
      (Ul (Li (&= $0:bold $top Coh:Emp) ", 其中" (&= (Web Coh:Emp) $empty))
          (Li (&= $1:bold $bottom Coh:Sgl) ", 其中" (&= (Web Coh:Sgl) (setE (set-compact $bull))) ".")))
   (P "对于coherence空间和稳定映射而言, 其中哪一个是" (Em "终对象") "? 对于线性映射呢? 这些类型与自然演绎中的"
      (Em "荒谬") "和" (Em "重言式") "有何联系?")
   ))
