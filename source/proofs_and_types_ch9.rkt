#lang racket
(provide proofs_and_types_ch9)
(require SMathML "proofs_and_types_defs.rkt")
(define $hs (Mspace #:attr* '((width "0.35em"))))
(define $circ (Mi "&compfn;"))
(define $a_circ (_ $a $circ))
(define $set-t (setE $tt:bold))
(define $set-f (setE $ff:bold))
(define $A->B (&-> $AAAA $BBBB))
(define $U->V (&->0 $U $V))
(define $U*V (: $U (set-compact $c*) $V))
(define (Compr x . P*)
  (cur0 (: x $: (apply : P*))))
(define (Tilde f)
  (Mover #:attr* '((accent "true")) f (Mo "&tilde;")))
(define (Ring p)
  (Mover #:attr* '((accent "true")) p (Mo "&ring;")))
(define (DirU e) (: $dirUnion e))
;semantic counterparts of the constructors
(define $Pair (ScrName "P" "air"))
(define $App (ScrName "A" "pp"))
(define $PI^1 (^ $PI $1))
(define $PI^2 (^ $PI $2))
(define $S:sem (Scr "S"))
(define $O:sem (Scr "O"))
(define $T:sem (Scr "T"))
(define $F:sem (Scr "F"))
(define $D:sem (Scr "D"))
(define Coh:Int+ (^ Coh:Int $+))
(define $a:seq (Seq $a))
(define $x:seq (Seq $x))
(define $s:seq (Seq $s))
(define $inf~ (Tilde $inf))
(define $p~ (Tilde $p))
(define (Plus p) (^ p $+))
(define $p-1+ (Plus (@- $p $1)))
(define $S1-n (&cm (Sem $S_1) $..h (Sem $S_n)))
(define proofs_and_types_ch9
  (list
   (Chap "9" $sysT "的指称语义")
   (P "第" (SecRef "8") "章的构造为我们已经考虑过的系统提供了一种良好的指称语义.")
   (Sec "9.1" "简单类型化演算")
   (P "我们在这里打算解释基于" $-> "和" $c* "的简单类型化演算. 其基本想法在于:"
      (Ul (Li $lambda "抽象将一个函数" (@ (&\|-> $x (substs $t $x))) "转变为一个对象;")
          (Li "应用将类型为" $U->V "的一个对象" $t "关联于一个函数" (&\|-> $u (Ap $t $u)) ".")))
   (P "换言之, 应用和" $lambda "抽象是两个互逆的运算, 它们将类型为" $U->V "的对象与从" $U "到" $V "的函数等同起来.")
   (P "因此, 我们将按照以下方式解释它们:"
      (Ul (Li $lambda "抽象由将从" $AAAA "到" $BBBB "的一个稳定函数映射为它的迹 (" $A->B "的一个点) 的运算解释;")
          (Li "应用由将" $A->B "的一个点映射为以其为迹的那个函数的运算解释.")))
   (Ssec "9.1.1" "类型")
   (P "设我们已经为每个原子类型" $S_i "固定了一个coherence空间" (Sem $S_i) "; 那么, 对于每个类型" $T ", 我们按照以下方式定义"
      (Sem $T) ":"
      (MB (split32 (&= (Sem $U*V) (&with (Sem $U) (Sem $V)))
                   (&= (Sem $U->V) (&-> (Sem $U) (Sem $V))))))
   (Ssec "9.1.2" "项")
   (P "如果" (substs $t $x_1 $..h $x_n) "是类型为" $T "的一个项, 依赖于类型为" $S_i "的自由变量" $x_i " (其中某些" $x_i
      "可能实际上并不在" $t "中出现), 那么我们将其关联于一个从" $S1-n "到" (Sem $T) "的" $n "元稳定函数" (Sem $t) ":")
   (Ol (Li (&= (substs $t $x_1 $..h $x_n) $x_i) ": 那么" (&= (appl (Sem $t) $a_1 $..h $a_n) $a_i)
           "; 这个函数的稳定性是立即的.")
       (Li (&= $t (Pair $u $v)) "; 可供我们使用的有从" $S1-n "分别到" (Sem $U) "和" (Sem $V) "的函数" (Sem $u) "和" (Sem $v)
           ". 考虑从" (&cm (Sem $U) (Sem $V)) "到" (&with (Sem $U) (Sem $V)) "的稳定二元函数" $Pair ", 其由"
           (MB (&= (appl $Pair $a $b) (&union (&c* (setE $1) $a) (&c* (setE $2) $b))))
           "定义. 我们令"
           (&= (appl (Sem $t) $a_1 $..h $a_n)
               (appl $Pair (appl (Sem $u) $a_1 $..h $a_n) (appl (Sem $v) $a_1 $..h $a_n)))
           " {译注: 原文此处将" (appl (Sem $v) $a_1 $..h $a_n) "写作" (appl (Sem $v) $b_1 $..h $b_n)
           ", 应为笔误.}; 这个函数仍然是稳定的.")
       (Li (&= $t (pi1 $w)) "或者" (&= $t (pi2 $w)) ". 这里我们又与以下两个稳定函数之一进行复合:"
           (MB (split32 (&= (app $PI^1 $c) (Compr $alpha (&in (tu0 $1 $alpha) $c)))
                        (&= (app $PI^2 $c) (Compr $beta (&in (tu0 $2 $beta) $c))))))
       (Li (&= $t (LAM $x $v)) "; 根据假设, 我们已经有一个从" (&cm (Sem (Seq $S)) (Sem $U)) "到" (Sem $V) "的"
           (@+ $n $1) "元稳定函数" (Sem $v) "; 特别地, 对于固定的" $a:seq ", 函数" (&\|-> $b (appl (Sem $v) $a:seq $b))
           "从" (Sem $U) "到" (Sem $V) "是稳定的, 因此可以定义"
           (&= (app (Sem $t) $a:seq) (Tr* (&\|-> $b (appl (Sem $v) $a:seq $b)))) "."
           (P "检查" (Sem $t) "是稳定的是一个无聊但直接的练习. 例如, 在" (&= $n $1) "的情形下, 我们必须表明, 如果" $F
              "是从" (&with $AAAA $BBBB) "到" $CCCC "的一个稳定函数, 那么它按照下式诱导了一个从" $AAAA "到"
              (&-> $BBBB $CCCC) "的稳定函数" $G ":"
              (MB (&= (app $G $a) (Tr* (&\|-> $b (app $F (appl $Pair $a $b))))))
              "于是" $G "自身也有一个迹, 对此我们将仅仅给出公式:"
              (MB (&= (Tr* $G)
                      (Compr (tu0 $a (tu0 $b $gamma)) (&in (tu0 (appl $Pair $a $b) $gamma) (Tr* $F)))))
              "这不是一个证明, 但是它应该足以使我们信服!"))
       (Li (&= $t (Ap $w $u)) ", 其中" $w "的类型为" $U->V ", " $u "的类型为" $U "; 我们按照下式定义从"
           (&cm (Sem $U->V) (Sem $U)) "到" (Sem $V) "的函数" $App ":"
           (MB (&= (appl $App $f $a)
                   (Compr $beta $exists (&sub $a_circ $a) $hs (&in (tu0 $a_circ $beta) $f))))
           $App "是稳定的, 这是立即的; 因此我们定义"
           (&= (app (Sem $t) $s:seq) (appl $App (app (Sem $w) $s:seq) (app (Sem $u) $s:seq))) "."))
   (P "作为练习, 可以计算" $Pair ", " $PI^1 ", " $PI^2 ", " $App "以及第4条中将" $F "变为" $G "的函数的迹.")
   (Sec "9.2" "解释的性质")
   (P "本质上, 正如我们已经说过的, 转换变成了指称相等: 如果" (&~> $t $u) ", 那么" (&= (Sem $t) (Sem $u))
      ". 为了表明这一点, 我们使用:"
      (MB (split32 (&= (app $PI^1 (appl $Pair $a $b)) $a)
                   (&= (app $PI^2 (appl $Pair $a $b)) $b)
                   (&= (appl $App (Tr* $F) $a) (app $F $a)))))
   (P "最后一个公式要与一个代换性质结合起来使用: 考虑" (substs $v $x:seq (&/ (substs $u $x:seq) $y))
      "; 可以将其关联于两个稳定函数:"
      (Ul (Li "通过计算这个项的解释;")
          (Li "通过构造" (@+ $n $1) "元函数" (appl (Sem $v) $a:seq $b) "和" $n "元函数" (app (Sem $u) $a:seq) ", 然后构造"
              (appl (Sem $v) $a:seq (app (Sem $u) $a:seq)) "."))
      "这样得到的两个函数是相等的, 这可以毫无困难地 (但是多么无聊啊!) 通过对" $v "进行归纳来证明.")
   (P "这一性质是这样使用的 (略去辅助变量):"
      (MB (&= (Sem (Ap (@LAM $x $v) $u))
              (appl $App (Tr* (&\|-> $a (app (Sem $v) $a))) (Sem $u))
              (app (Sem $v) (Sem $u))
              (Sem (subst $v $u $x)))))
   (P "事实上, 那些我们不断遇到却没有认真对待的次要等式也得到了满足:"
      (MB (split32 (&= (appl $Pair (app $PI^1 $c) (app $PI^2 $c)) $c)
                   (&= (Tr* (&\|-> $a (appl $App $f $a))) $f))))
   (P "从范畴的角度来说, 我们所表明的是, " $with "和" $-> "是一个" (Em "笛卡尔闭范畴")
      "的积和指数, 其对象是coherence空间, 而态射是稳定映射. 然而, 我们忘了一件事: 复合! 不过, 很容易表明"
      (&compose $G $F) "的迹是"
      (MB (Compr (tu0 (&union $a_1 $..h $a_k) $gamma)
                 (&in (tu0 (setE $beta_1 $..h $beta_k) $gamma) (Tr* $G)) $cm $hs
                 (&in (&cm (tu0 $a_1 $beta_1) $..h (tu0 $a_k $beta_k)) (Tr* $F))))
      "其中" $F "和" $G "分别是从" $AAAA "到" $BBBB "和从" $BBBB "到" $CCCC
      "的稳定函数. {译注: 原文此处将公式中的" (Tr* $F) "和" (Tr* $G) "写颠倒了, 应为笔误.}")
   (Sec "9.3" "Gödel的系统")
   (Ssec "9.3.1" "布尔值")
   (P "我们将用" Coh:Bool "来解释类型" Type:Bool ":"
      (MB (split32 (: (Sem Bool:T) $= $T:sem $def= $set-t)
                   (: (Sem Bool:F) $= $F:sem $def= $set-f))))
   (P (Ap Bool:Elim $u $v $t) "使用一个从" $AAAA ", " $AAAA ", " Coh:Bool "到" $AAAA "的三元稳定函数" $D:sem
      "来解释, 其由"
      (MB (split32 (&= (appl $D:sem $a $b $empty) $empty)
                   (&= (appl $D:sem $a $b $set-t) $a)
                   (&= (appl $D:sem $a $b $set-f) $b)))
      "定义, 因此我们令" (&= (Sem (Ap Bool:Elim $u $v $t)) (appl $D:sem (Sem $u) (Sem $v) (Sem $t))) ".")
   (P "特别地, Gödel的系统的项可以由稳定函数来解释这一事实使得定义" (Em "并行或") "是不可能的. 的确, 如果等式"
      (MB (split32 (&~> (Ap $t (Pair Bool:T $x)) Bool:T)
                   (&~> (Ap $t (Pair $x Bool:T)) Bool:T)
                   (&~> (Ap $t (Pair Bool:F Bool:F)) Bool:F)))
      "在" $sysT "中有一个解, 那么我们就会有"
      (MB (split32 (&= (appl (Sem $t) $T:sem $empty) $T:sem)
                   (&= (appl (Sem $t) $empty $T:sem) $T:sem)
                   (&= (appl (Sem $t) $F:sem $F:sem) $F:sem)))
      "而这对应于第" (SecRef "8.3.2") "小节中称为" $F_0 "的那个不稳定的函数.")
   (Ssec "9.3.2" "整数")
   (P "解释" Type:Int "的显然的想法是前一章中引入的coherence空间" Coh:Int ":"
      (MB (split32 (: (Sem Int:Zero) $= $O:sem $def= (setE $0))
                   (: (&= (Sem (Ap Int:Succ $t)) (app $S:sem (Sem $t)))
                      (Side "其中") $quad (&= (app $S:sem $empty) $empty) $cm $hs
                      (&= (app $S:sem (setE $n)) (setE (&+ $n $1)))))))
   (P "这种解释只能" (Em "按值") "工作; 的确, 很容易找到" $u "和" $v "使得"
      (MB (split32 (&~> (Ap Int:Elim $u $v Int:Zero) Bool:T)
                   (&~> (Ap Int:Elim $u $v (@Ap Int:Succ $x)) Bool:F)))
      "如果" $F "是解释" (&\|-> $x (Ap Int:Elim $u $v $x)) "的函数, 那么这就迫使"
      (MB (split32 (&= (app $F $O:sem) $set-t)
                   (&= (app $F (app $S:sem $empty)) $set-f)))
      "但是" (&sub (&= (app $S:sem $empty) $empty) $O:sem) ", 矛盾.")
   (P Coh:Int "出了什么问题呢? 如果我们将" $S:sem "应用于" $empty " (空的信息), 我们又会得到" $empty
      ", 然而我们知道更多的东西, 即我们有一个" (Em "后继") -- "这一条信息很可能就足以进行一个递归步骤.")
   (P "因此, 我们必须修正我们的解释, 添加" (Plus $0) "以表示" (Q "是一个后继") "这一信息, 即某个" (: $> $0)
      "的东西, 更一般地, 添加" (Plus $p) "以表示某个大于" $p "的东西. 让我们通过"
      (&= (Web Coh:Int+) (setE $0 (Plus $0) $1 (Plus $1) $..h)) "来定义" Coh:Int+
      " {原注: 这些" (Em "惰性自然数") "比通常的那些惰性自然数要复杂得多, 后者构成的不是coherence空间而是dI-domain (第"
      (SecRef "12.2.1") "小节). 区别在于, 我们允许在没有" (Plus $0) "的情况下有token " (Plus $1)
      ", 尽管很难看出这可能意味着什么.}, 其中:"
      (MB (split32 (Txt (&coh $p $q) "当且仅当" (&= $p $q))
                   (Txt (&coh (Plus $p) $q) "当且仅当" (&< $p $q))
                   (: (&coh (Plus $p) (Plus $q)) (Side "对于所有") $hs (&cm $p $q)))))
   (P "为了看看这一切是如何运作的, 让我们来寻找极大点. 如果" (&in $a Coh:Int+) "是极大的, 那么要么:"
      (Ul (Li "某个" (&in $p $a) "; 那么" $a "不包含其他的" $q ", 也不包含任何满足" (&<= $p $q) "的" (Plus $q) ". 因此"
              (: (&sub $a $p~) $def= (setE (Plus $0) $..h $p-1+ $p)) "; 但是这个集合是相干的, 并且既然" $a
              "是极大的, 它就必须等于" $p~ ".")
          (Li $a "不包含任何" $p "; 那么" (: (&sub $a $inf~) $def= (setE (Plus $0) (Plus $1) (Plus $2) $..h))
              ", 而后者是相干的, 因此" $a "等于这个无限集.")))
   (P "解释如下:"
      (MB (split32 (&= $O:sem (setE $0))
                   (&= (app $S:sem $a)
                       (&union (setE (Plus $0))
                               (Compr (&+ $i $1) (&in $i $a))
                               (Compr (Plus (@+ $i $1)) (&in (Plus $i) $a))))))
      "特别地, 数码" (&= (OverBar $p) (Ap (^ Int:Succ $p) Int:Zero)) "将由" $p~ "解释.")
   (P "剩下的是解释递归: 给定一个coherence空间" $AAAA ", 一个点" (&in $o $AAAA) "和一个从" (&cm $AAAA Coh:Int+) "到" $AAAA
      "的稳定函数" $F ", 我们将构造一个从" Coh:Int+ "到" $AAAA "的稳定函数" $G ", 其满足:"
      (MB (split32 (&= (app $G $O:sem) $o)
                   (&= (app $G (app $S:sem $a)) (appl $F (app $G $a) $a))
                   (Txt (&= (app $G $a) $empty) ", 如果" (&!in (&cm $0 (Plus $0)) $a)))))
   (P $G "实际上在" Coh:Int+ "的有限点上是良定义的; 很容易表明它是单调的, 因而可以扩张为无限点上的一个连续函数, 而且的确是稳定函数. 特别地, "
      (&= (app $G $inf~) (DirU (Compr (app $G (app (^ $S:sem $n) $empty)) (&in $n $NN)))) ".")
   (P "事实上, 如果" (&sub $a^ $a) "是具有以下形式的最大子集:"
      (Ul (Li (&= $p~ (setE (Plus $0) $..h $p-1+ $p) (Ap (^ $S:sem $p) $O:sem)) ", 或者")
          (Li (: (Ring $p) $def= (setE (Plus $0) (Plus $1) $..h $p-1+) $= (Ap (^ $S:sem $p) $empty))))
      "那么" (&= (app $G $a^) (app $G $a)) " (假定" $F "具有这一性质), 因此 (根据归纳) " $sysT
      "的任何项的语义只要涉及" $p "或者" (Plus $p) ", 就也会涉及" (setE (Plus $0) $..h $p-1+) ".")
   (P "作为练习, 可以试着直接计算一个从" Coh:Int+ "到" Coh:Int+ "的表示前驱的稳定函数.")
   (Ssec "9.3.3" "无穷和不动点")
   (P "对象" $inf~ "扮演着什么角色呢? 我们看到它是后继的一个不动点: " (&= (app $S:sem $inf~) $inf~)
      ". 可以试着将它连同" (Em "不收敛的") "重写规则" (&~> $inf (Ap Int:Succ $inf)) "一起添加到" $sysT
      "的句法之中. 通过使用迭代子, 我们看到"
      (MB (&~> (Ap Int:It $u $v $inf) (Ap $v (@Ap Int:It $u $v $inf))))
      "因此" $inf "与递归结合起来, 就使得我们可以触及" (Em "不动点") (Sf "Y") ".")
   (P "在指称语义中, 每当" (Pair $a $alpha) "出现在" $f "(的解释)的迹之中, 而且团" $a "出现在" (Ap (Sf "Y") $f)
      "的解释之中时, token " $alpha "就出现在" (Ap (Sf "Y") $f)
      "的解释之中. 毫不奇怪, 这是一个递归定义, 它是通过将" $f "反复应用于" $empty "得到的. 因此, " (Sf "Y")
      "自身的解释的token可以用有限树来描述.")
   (P "我们在这里的目的不是讨论不动点 (一般递归) 的编程应用, 这个想法目前对于类型系统来说还相当陌生, "
      "尽管指称语义能够非常好地容纳它. 但是从根本上说, 这意味着什么呢?")
   ))
