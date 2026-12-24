#lang racket
(provide cats_for_pl_p7)
(require "cats_for_pl_defs.rkt")
;local notation
(define $T:pl (Pid "T"))
(define $pure (Pid "pure"))
(define $Maybe (Pid "Maybe"))
(define $Dist (Pid "Dist"))
(define $fail (Pid "fail"))
(define $amb (Pid "amb"))
(define $log:pl (Pid "log"))
(define $get_b (_ (Pid "get") $b))
(define $put_b (_ (Pid "put") $b))
(define (T: A) (split2 $T:pl A))
(define (Pure M) (split2 $pure M))
(define (Bind x M N) (: (&<- x M) $\; N))
(define (IfFlip p a b) (split2 $if (app $flip p) a b))
(define $strength (Rm "strength"))
(define $inl (Sf "inl"))
(define $inr (Sf "inr"))
(define $free (Sf "free"))
(define $forgetful (Sf "forgetful"))
(define $FinSet^* (^ $FinSet $*))
(define $pset (Mi "&weierp;"))
(define $pset^2 (^ $pset $2))
(define $T^2 (^ $T $2))
(define $T^3 (^ $T $3))
(define $Tmu (: $T $mu))
(define $muT (: $mu $T))
(define $Teta (: $T $eta))
(define $etaT (: $eta $T))
(define $eta_A (_ $eta $A))
(define $eta_V (_ $eta $VVVV))
(define $eta_X (_ $eta $X))
(define $mu_A (_ $mu $A))
(define $mu_V (_ $mu $VVVV))
(define $mu_X (_ $mu $X))
(define $A_i (_ $A $i))
(define $e_Dist (_ $e $Dist))
(define $ExpDist (_ (Sf "Exp") $Dist))
(define $e_1 (_ $e $1))
(define $e_2 (_ $e $2))
(define $e_3 (_ $e $3))
(define $p_1 (_ $p $1))
(define $p_2 (_ $p $2))
(define $p_3 (_ $p $3))
(define $p_12 (_ $p (Mn "12")))
(define $p_23 (_ $p (Mn "23")))
(define $I01 (|[]| $0 $1))
(define $c_i (_ $c $i))
(define $c_i^ (_^ $c $i $prime))
(define $x_i (_ $x $i))
;c[x], a term of a formal series
(define (Tm: c x) (: c (bra0 x)))
(define $c1x1 (Tm: (_ $c $1) (_ $x $1)))
(define $cnxn (Tm: (_ $c $n) (_ $x $n)))
(define (Inner k)
  (&+ (Tm: (_ $c (: $1 k)) (_ $x $1)) $..c (Tm: (_ $c (: $n k)) (_ $x $n))))
;realizability
(define $dot:id (Mi "&sdot;"))
(define $PAS (tu0 $A $dot:id))
(define $down (Mi "&darr;"))
(define $up (Mi "&uarr;"))
(define (Down x) (: x (Mspace #:attr* '((width "0.2em"))) $down))
(define (Up x) (: x (Mspace #:attr* '((width "0.2em"))) $up))
(define (Terms A) (app $T A))
(define $FV (Mi "FV"))
(define $simeq (Mo "&simeq;"))
(define-infix* (&simeq $simeq))
(define $K:pl (Pid "K"))
(define $S:pl (Pid "S"))
(define $B:pl (Pid "B"))
(define $I:pl (Pid "I"))
(define $CL (: $CC $LL))
(define $K_1 (_ $KKKK $1))
(define $unit:asm (Mi "&#120793;"))
(define (Car X) (: $lv0 X $rv0))
(define (Tot X) (: $ld0 X $rd0))
(define $carX (Car $X))
(define $carY (Car $Y))
(define $carZ (Car $Z))
(define (Forces X) (_ (Mi "&Vdash;") X))
(define (Real r X x) (: r (_ $Vdash X) x))
(define (Asm: X) (tu0 (Car X) (Forces X)))
(define (Per: X) (_ (Mi "&approx;") X))
(define (Rel r X s) (: r (_ $approx X) s))
(define (Class r X) (_ (bra0 r) (Per: X)))
(define $AsmA (app (Sf "Asm") $AA))
(define $ModA (app (Sf "Mod") $AA))
(define $PerA (app (Sf "Per") $AA))
(define $r^ (&prime $r))
(define $t^ (&prime $t))
(define $p^ (&prime $p))
(define $nabla (Mi "&nabla;"))
(define $nabla_A (_ $nabla $AA))
(define (Nab X) (: $nabla X))
(define $r_top (_ $r $top))
(define $r_bot (_ $r $bottom))
(define $a_0 (_ $a $0))
(define $a_n (_ $a $n))
(define $a_n-1 (_ $a (&- $n $1)))
(define $x_0 (_ $x $0))
(define $x_1 (_ $x $1))
(define $x_n (_ $x $n))
(define $t_1 (_ $t $1))
(define $t_2 (_ $t $2))
(define (Some x P) (: $exists x $. P))
(define (CiteAt n loc)
  (Span "[" (link (format "bib-~a" n) (format "~a" n)) ", " loc "]"))
(define cats_for_pl_p7
  (list
   (H2. #:id "ch-16" "单子")
   (P "单子广泛用于在函数式程序中组织带有效应的计算. "
      (Note "单子不过是自卷饼 (endoburrito) 范畴上的一个幺半群.")
      "例如, 我们可以有一个小的函数式编程语言, 带有一个单子式的类型形成子" $T:pl ":"
      (MBN "16.1"
           (Gram
            (list (&cm $A $B) $::= (Alt $Unit (&c* $A $B) (&-> $A $B) (T: $A)))
            (list (&cm $M $N) $::=
                  (Alt $unit (Cons $M $N) (Fst $M) (Snd $M) (Lam $x $M) (App $M $N) $x))
            (list $ $\| (Alt (Pure $M) (Bind $x $M $N))))))
   (P "语法" (Pure $M) "将一个纯计算" (Em "提升") "为一个单子式的计算, 而语法"
      (Bind $x $M $N) "是" (Em "单子绑定") " (monadic bind), 它使得在单子内部进行计算成为可能. "
      "要理解这些语法形式的用法, 最好是通过它们的定型判断:"
      (MB (Rules (Rule #f (G!- (&: $M $A)) (G!- (&: (Pure $M) (T: $A))))
                 (Rule #f (G!- (&: $M (T: $A)))
                       (!- Γ (&: $x $A) (&: $N (T: $B)))
                       (G!- (&: (Bind $x $M $N) (T: $B)))))))
   (P "如果你用Haskell编过程, 那么你对单子的例子应该相当熟悉. 一个简单的例子是" (Code "Maybe")
      "单子, 它允许你用这样的值编程, 其要么是" (Code "Nothing") ", 要么是" (Code "Just")
      "一个值. 这使得它成为实现部分函数并将其按顺序组合起来的一种方便的模式, "
      "正如以下Haskell代码所展示的那样:")
   (CodeB "divide :: Double -> Double -> Maybe Double
divide a 0 = Nothing
divide a b = Just $ a / b

my_computation :: Double -> Maybe Double
my_computation x = do
  div1 &lt;- divide 10 x;
  div2 &lt;- divide 20 x;
  divide div1 div2")
   (P "现在让我们考虑单子的指称语义. 我们从类型形成子" (T: $A) "开始. "
      (TNote "原文此处写作" (T: $M) ", 应为笔误.")
      "我们通常将类型的解释想成是" (Q "一个由行为像是某个类型的值构成的空间")
      ", 其中我们使用泛性质来刻画行为像是一个类型意味着什么. "
      "透过这个视角来看, 单子是一种新奇而令人兴奋的生物: 它" (Em "接受一个类型") $A
      " (所以它是高阶的), 并产生一个" (Em "新的类型") (deno (T: $A)) ", 而" $A
      "就生活在其中. 这感觉起来非常有函子的味道. "
      "我们可以将这种直觉与指称语义应该组合式地定义这一要求结合起来, 从而得出结论, "
      (deno $T:pl) (Em "是一个函子") ":"
      (MBN "16.2" (&= (deno (T: $A)) (app (deno $T:pl) (deno $A)))))
   (P "具体来说, 设我们在某个笛卡尔闭范畴" $CCCC "中解释我们的小型高阶语言. 那么, "
      (deno $T:pl) "是一个" (Em "自函子") (func (deno $T:pl) $CCCC $CCCC)
      ", 即一种特殊的函子, 它从一个范畴到其自身. 理解" $T
      "是什么的一种方式在于, 它将元素映射到" (Em "广义元素")
      ", 这些广义元素被赋予了单子的额外结构. "
      (Note (Cites 1) "对于单子的这种动机, 即" (Q "范畴的广义元素") ", 有非常好的讨论."))
   (P "像往常一样, 我们还不知道函子" (deno $T:pl) "必须具有什么样的性质; "
      (TNote "原文此处写作" (deno (T: $A)) ", 应为笔误.")
      "为了看出这些性质, 我们需要根据单子的使用方式对其进行逆向工程. 让我们从考察"
      (Code "pure") "开始. 按照我们将定型判断翻译为态射的惯常做法, 我们可以断定"
      (deno (G!- (&: (Pure $M) (T: $A)))) "必然具有类型"
      (&-> (deno Γ) (app (deno $T:pl) (deno $A)))
      ". 我们需要构造这个态射. 我们知道如何接近它: " (deno (&: $M $A)) "具有类型"
      (&-> (deno Γ) (deno $A)) ". 但是, 我们还需要一个额外的态射以从" $A "到达" (T: $A)
      ": 这被称为单子在" (deno $A) "处的" (Em "单位") ", 并将记作" (_ $eta (deno $A)) ":"
      (MB (&= (deno (G!- (&: (Pure $M) (T: $A))))
              (Func (deno Γ) (deno $M) (deno $A)
                    (_ $eta (deno $A)) (app (deno $T:pl) (deno $A))))))
   (P "在Haskell中, " $eta "被称为" (Code "pure") "或者" (Code "return")
      ". 值得注意的是, 在Haskell中, " (Code "pure") "是一个类型为" (Code "a -> m a")
      "的多态函数, 对于某个单子" (Code "m") "和类型参数" (Code "a")
      ". 这是一个多态函数, 所以将" $eta "想成是一个" (Em "自然变换")
      (&: $eta (&=> (Id $CCCC) $T)) "是合理的.")
   (CodeB "class Functor m => Monad m where
  return :: alpha -> m alpha
  join :: m (m alpha) -> m alpha")
   (P "解释绑定:"
      (MB (let ((G (deno Γ)) (T^ (lambda (x) (app (deno $T:pl) x))))
            (define skip (Mphantom G))
            (Tab "right center left"
                 (list (&db (Rule #f (G!- (&: $M (T: $A)))
                                  (!- Γ (&: $x $A) (&: $N (T: $B)))
                                  (G!- (&: (Bind $x $M $N) (T: $B)))))
                       $: (&-> G (T^ (deno $B))))
                 (list $ $= (Func G (tupa0 $id (deno $M)) (&c* G (T^ (deno $A)))))
                 (list $ $ (Func skip $strength (T^ (&c* G (deno $A)))))
                 (list $ $ (Func skip (T^ (deno $N)) (T^ (T^ (deno $B)))))
                 (list $ $ (Func skip $mu (T^ (deno $B))))))))
   (H3. #:id "sec-16.1" "有什么问题?")
   (Blockquote (Q "单子不过是自函子范畴上的一个幺半群, 有什么问题?"))
   (P "我们已经看到了单子由以下几个部分构成: (1) 一个自函子" (func $T $CCCC $CCCC)
      "; (2) 一个" (Em "单位") "自然变换" (&: $eta (&=> (Id $CCCC) $T))
      "; (3) 一个" (Em "乘法") " (或者说" (Em "join") ") 自然变换" (&: $mu (&=> $T^2 $T))
      ". 像往常一样, 这些特殊的态射必须满足某些定律才能有融贯的行为. "
      "具体说来, 这两个自然变换需要满足自然的" (Em "幺半群定律")
      ". 回忆一下幺半群的定义:")
   ((Def "66" "幺半群")
    "一个" (Em "幺半群") "是一个三元组" (tu0 $X (Mi "&bull;") $e) ", 其中" $X
    "是一个集合, " (Mi "&bull;") "是一个" (Em "乘法运算符")
    (func (Mi "&bull;") (&c* $X $X) $X) ", 而" (∈ $e $X) "是一个专用的" (Em "单位元")
    ", 满足: (1) " (Em "结合性") ": 对于任意的" (∈ $a $b $c $X) ", 都有"
    (&= (&blackbullet $a (@ (&blackbullet $b $c))) (&blackbullet (@ (&blackbullet $a $b)) $c))
    "; 以及 (2) 单位性: 对于任意的" (∈ $a $X) ", 都有"
    (&= (&blackbullet $a $e) (&blackbullet $e $a) $a) ".")
   (P "单子将满足幺半群定律的范畴论类比: 单位自然变换" $eta
      "必须表现得像幺半群的单位元, 而乘法自然变换" $mu
      "必须表现得像幺半群的乘积. 让我们首先考察结合性. "
      "这个要求可以由以下的交换方块刻画:"
      (Div #:attr* '((id "eq-16.3"))
           (CD 380 130
               `((a . ,(N 120 24 $T^3 #:w 24)) (b . ,(N 230 24 $T^2 #:w 24))
                 (c . ,(N 120 104 $T^2 #:w 24)) (d . ,(N 230 104 $T #:w 24))
                 (n . ,(N 345 64 "(16.3)")))
               (E 'a 'b $Tmu #:double? #t #:d 15) (E 'a 'c $muT #:double? #t #:side 1 #:d 20)
               (E 'b 'd $mu #:double? #t #:d 16) (E 'c 'd $mu #:double? #t #:side 1 #:d 16))))
   (P "这个方块中有一些陌生的记号: 自然变换" $Tmu "由自然变换" $mu "和函子" $T
      "复合而得. 具体来说, 自然变换" $Tmu "具有分量"
      (func (_ (@ $Tmu) $A) (app $T^3 $A) (app $T^2 $A)) ", 其由" $T "和" $mu
      "的每个分量复合而得, 即" (&= (_ (@ $Tmu) $A) (&compose $T $mu_A)) ". " $muT
      "的定义是类似的.")
   (P "对于单子的自然变换的下一个要求是" $eta "表现得像幺半群的单位元. 这由以下的交换图刻画:"
      (Div #:attr* '((id "eq-16.4"))
           (CD 420 140
               `((a . ,(N 60 24 $T #:w 24)) (b . ,(N 170 24 $T^2 #:w 24))
                 (c . ,(N 280 24 $T #:w 24)) (d . ,(N 170 114 $T #:w 24))
                 (n . ,(N 385 68 "(16.4)")))
               (E 'a 'b $etaT #:double? #t #:d 15) (E 'c 'b $Teta #:double? #t #:side 1 #:d 15)
               (E 'b 'd $mu #:double? #t #:d 14)
               (E 'a 'd (Id $T) #:double? #t #:side 1 #:d 18)
               (E 'c 'd (Id $T) #:double? #t #:d 18))))
   (P "这个图有两个面, 每个面刻画了单位性要求之一. 左边的三角形断言"
      (&= (&compose $mu $etaT) (Id $T)) ", 而右边的三角形断言"
      (&= (&compose $mu $Teta) (Id $T)) "; "
      (TNote "原文此处将两个三角形写作square, 应为笔误.")
      "这些等式自然地对应于幺半群的单位律. 这些等式合在一起定义了单子:")
   ((Def "67" "单子")
    "令" $CCCC "是一个范畴. " $CCCC "上的一个" (Em "单子") "是一个三元组" (tu0 $T $eta $mu)
    ", 其中" (func $T $CCCC $CCCC) "是一个自函子, " (&: $eta (&=> (Id $CCCC) $T)) "是"
    (Em "单位") "自然变换, 而" (&: $mu (&=> $T^2 $T)) "是一个" (Em "乘法")
    " (或者说" (Em "join") ") 自然变换, 满足" (EqRef "16.3") "中的结合律和"
    (EqRef "16.4") "中的单位律.")
   (H3. #:id "sec-16.2" "单子的例子")
   (H4. #:id "sec-16.2.1" "Maybe单子")
   (P (Em "Maybe单子") "往往是人们在Haskell中遇到的第一个单子的例子. 直觉上, 类型"
      (split2 $Maybe $A) "表示行为像是" $A "的值, 但是扩展了成为" (Q "无") "的选项."
      (Ul (Li "令" (func $F $FinSet $FinSet) "是一个函子:"
              (Ul (Li "在对象上的作用: " (&\|-> $A (&uplus $A (setE $star))))
                  (Li "在态射" (func $f $A $B) "上的作用:"
                      (MB (&= (app $F $f)
                              (&\|-> $a
                                     (Cases (list (split2 $inl (app $f $x))
                                                  (Side "如果&nbsp;" (&= $a (split2 $inl $x))))
                                            (list (split2 $inr $star)
                                                  (Side "如果&nbsp;" (&= $a (split2 $inr $star)))))))))))
          (Li "单位" (&: $eta (&=> (Id $FinSet) $F)) "的分量直接将" $A "嵌入" (app $F $A) ":"
              (MB (Tab "right center left"
                       (list $eta_A $: (&-> (app (Id $FinSet) $A) (app $F $A)))
                       (list $ $= (&\|-> $x (split2 $inl $x))))))
          (Li "乘法" (func $mu (^ $F $2) $F) "将两个嵌套的专用元素" $star
              "合并为一个, 并将嵌套展平.")))
   (H4. #:id "sec-16.2.2" "幂集单子")
   (P (Em "幂集单子") "由以下部分定义:"
      (Ul (Li (Em "幂集函子") (func $pset $FinSet $FinSet) "是一个单子, 它将每个有限集合" $A
              "送至由其所有子集构成的集合" (setI $A_i (&sube $A_i $A)) ".")
          (Li "单位" (&: $eta (&=> (Id $FinSet) $pset))
              "的分量将元素映射至包含它的单元素集:"
              (MB (Tab "right center left"
                       (list $eta_A $: (&-> $A (app $pset $A)))
                       (list $ $= (&\|-> $a (setE $a)))))
              (TNote "原文此处写作将集合映射至包含它的单元素集, 公式为" (&= $eta_A (setE $A))
                     ", 应为笔误."))
          (Li "乘法" (&: $mu (&=> $pset^2 $pset)) "的分量" (Q "展开双重幂集") ":"
              (MB (Tab "right center left"
                       (list $mu_A $: (&-> (app $pset (app $pset $A)) (app $pset $A)))
                       (list $ $= (&\|-> $SSSS (Union (∈ $A $SSSS) $A)))))
              (TNote "原文此处" $mu_A "的类型中的箭头写作" $=> ", 应为笔误."))))
   (H3. #:id "sec-16.3" "来自伴随的单子")
   (P "一个令人惊讶的事实: 所有的伴随都构成单子, 并且所有的单子都来自一个伴随对!")
   (P "让我们先来看看每个伴随如何构成一个单子:")
   ((Env "命题" "16.3.1")
    "考虑函子" (func $F $CCCC $DDDD) "和" (func $G $DDDD $CCCC) ", 其中" (&dashv $F $G)
    ". 那么, 存在伴随的单位" (&: $eta (&=> (Id $CCCC) (&compose $G $F))) "和余单位"
    (&: $varepsilon (&=> (&compose $F $G) (Id $DDDD))) ". "
    (TNote "原文此处余单位写作" $nu ", 但下文使用的是" $varepsilon ".")
    "那么, 存在一个单子" (tu0 $T $eta $mu) ":"
    (Ul (Li "自函子" $T "由往返" (&= $T (&compose $G $F)) "给出.")
        (Li "单位由伴随的单位给出.")
        (Li "乘法" (&: $mu (&=> (&compose $G $F $G $F) (&compose $G $F))) "由"
            (&= $mu (&compose $G $varepsilon $F)) "给出.")))
   (H4. #:id "sec-16.3.1" "来自自由/遗忘伴随的Maybe单子")
   (Ul (Li "考虑范畴" $FinSet "和" $FinSet^* ".")
       (Li "存在一个被称为" (Em "遗忘函子") "的函子" (func $forgetful $FinSet^* $FinSet)
           ", 它" (Q "忘记了专用元素") ". "
           (TNote "原文此处写作" (Sf "forget") ", 但下文使用的是" $forgetful "."))
       (Li "存在一个函子" (func $free $FinSet $FinSet^*) ", 它添加一个专用元素.")
       (Li "存在一个伴随" (&dashv $free $forgetful) ".")
       (Li "往返" (&compose $forgetful $free) "恰是我们之前为Maybe单子构造的单子" $F ". "
           (TNote "原文此处写作" (&compose $free $forgetful) ", 应为笔误.")))
   (H4. #:id "sec-16.3.2" "列表单子")
   (Ul (Li "列表单子: 集合与幺半群之间的自由/遗忘伴随. 单位是单元素列表的构造; join是连接."))
   (P "例子: 带点集合和普通集合之间的自由" $dashv "遗忘伴随是" (Code "Maybe") "单子.")
   (H2. #:id "ch-17" "用语法建模效应")
   (P "单子在计算机科学以及处理效应的语言思想中有着广泛的应用. "
      "前一章展示了如何解释单子式的类型, 但是这如何刻画了" (Em "带有效应的")
      "计算这一概念, 当时并不十分清楚. 这里我们的目标是阐明单子与其" (Em "Kleisli范畴")
      "之间的联系, 从而使得这一点变得清楚. Kleisli范畴可以被想成是所建模的效应的一种语法表示. "
      "对于范畴" $CCCC "上的任何特定的单子" $T ", 该单子都将作为" $CCCC
      "与其Kleisli范畴之间的一个伴随而出现.")
   (P "我们可以从使用微型语言刻画效应开始, 这些微型语言只捕获计算中带有效应的片段. "
      "例如, 我们可以使用以下的微型文法来表示在有限概率单子" $Dist "之下发生的计算:"
      (MB (&::= $e_Dist (Alt (app $pure $v) (IfFlip $p $e_1 $e_2)))))
   (P "这个语法极其精简: 它没有任何特性, 除了能够引用值" $v
      ", 或者根据一个随机的布尔值进行分支, 该布尔值为真的概率是" $p
      ". 由这个文法可以形成的所有项的集合以值" $v "的集合为参数: 对于每个值的集合" $VVVV
      ", 我们把由" $e_Dist "生成的, 所用的值取自" $VVVV "的所有项的集合记作" (app $ExpDist $VVVV) ".")
   (P "像往常一样, 给定一个语言, 刻画其等价是有用的. 这是一个设计问题: 你, 作为效应的设计者, "
      "必须决定哪些带有效应的程序应该具有相同的行为. 从这个角度来看, 有一些等式是相当自然的:"
      (MB (Tab #:attr* '((rowspacing "1em")) "center"
               (list (Rule "(Drop)" (&equiv (IfFlip $p $e $e) $e)))
               (list (Rule "(Swap)" (&equiv (IfFlip $p $e_1 $e_2) (IfFlip (&- $1 $p) $e_2 $e_1))))
               (list (Rules (Rule "(Then)" (&equiv (IfFlip $1 $e_1 $e_2) $e_1))
                            (Rule "(Else)" (&equiv (IfFlip $0 $e_1 $e_2) $e_2)))))))
   (P "上述等式刻画了自然的推理原则. 但是, 这是否就是刻画所必需的" (Em "全部")
      "等式呢? 以下是两个微型的带有效应的程序的例子, 它们应该是等价的, 但目前还不是:"
      (let ((ret (lambda (x) (@ (Pure x)))))
        (MB (split8 (IfFlip (&/ $1 $2) (@ (IfFlip (&/ $1 $3) (ret $top) (ret $bottom))) (ret $bottom))
                    $?equiv
                    (IfFlip (&/ $1 $6) (ret $top) (ret $bottom))))))
   (P "这引出了又一个等式, 它刻画了这种效应的所有等价:"
      (MB (Rule "(Assoc)"
                (&= (&+ $p_1 $p_2 $p_3) $1) (&= $p_12 (&+ $p_1 $p_2)) (&= $p_23 (&+ $p_2 $p_3))
                (&equiv (IfFlip (&+ $p_1 $p_2) (@ (IfFlip (&/ $p_1 $p_12) $e_1 $e_2)) $e_3)
                        (IfFlip $p_1 $e_1 (@ (IfFlip (&/ $p_2 $p_23) $e_2 $e_3)))))))
   (P "现在我们有了一个微型语言, 它" (Em "只") "捕获分配随机量并根据其进行分支的效应. "
      "使用这个微型语言, 我们可以将采样作为集合范畴" $Set
      "上的一个单子附加进来. 回忆一下, 值在" $VVVV "中的概率计算的集合" (app $ExpDist $VVVV)
      "以一个集合" $VVVV "为参数. 这可以用来定义一个自函子" (func $D $Set $Set) ":"
      (MB (Lines (func $D $Set $Set)
                 (&= (app $D $VVVV) (: (app $ExpDist $VVVV) (_ $/ (Mi "&equiv;"))))
                 (&= (app $D (func $f $VVVV (&prime $VVVV)))
                     (&\|-> $e (Subst $e (app $f $v) $v))))))
   (P "这个函子在态射上的作用将一个函数" $f "送至这样一个函数, 它使用" $f
      "将给定的计算" $e "中的每个值" $v "替换为" (app $f $v) ".")
   (P "这个自函子" $D "构成一个单子. 单位" $eta "由从值到计算的强制转换定义:"
      (MB (Lines (func $eta_V $VVVV (app $D $VVVV))
                 (&= (app $eta_V $v) (app $pure $v)))))
   (P "乘法由" (Em "替换") "定义: 给定一个产生计算的计算" $e ", 乘法" (app $mu $e)
      "是在" (Q "展平") $e "的语法树:"
      (MB (Lines (func $mu_V (app $D (app $D $VVVV)) (app $D $VVVV))
                 (&= (app $mu_V (app $pure $v)) $v)
                 (&= (app $mu_V (IfFlip $p $e_1 $e_2))
                     (IfFlip $p (app $mu_V $e_1) (app $mu_V $e_2))))))
   (P "注意在第一种情形里, " (Q "值") $v "是" (app $D $VVVV)
      "的一个元素. 如果将计算想成是抽象语法树, 那么这个乘法运算将一棵由树构成的树展平为一棵普通的树. "
      "可以验证单子定律得到满足; 它们对应于人们会期望树的展平所具有的性质.")
   (P "有限概率分布单子" (func $DDDD $Set $Set) "将集合" $X "送至满足"
      (&= (: (_ $sum (∈ $x $X)) (app $mu $x)) $1) "的有限支撑的函数" (func $mu $X $I01) "的集合.")
   (P "作为更方便的记号, 我们可以将" $X "上的一个概率分布描述为一个" (Em "形式级数")
      ": 一个分布" (func $mu $X $I01) "可以写成一个表达式" (&+ $c1x1 $..c $cnxn)
      ", 其中" (∈ $c_i $I01) "是满足" (&= (: (_ $sum $i) $c_i) $1) "的实数, 而每个"
      (bra0 $x_i) "是一个" (Em "形式参数") " (即一个变量). "
      "形式级数上有一个自然的等价关系, 其由合并形式参数的系数给出:"
      (MB (&equiv (&+ $c1x1 $..c (Tm: $c_i $x_i) (Tm: $c_i^ $x_i) $..c $cnxn)
                  (&+ $c1x1 $..c (Tm: (@+ $c_i $c_i^) $x_i) $..c $cnxn)))
      (TNote "原文此处等式两边的最后一项" $cnxn "之前均漏掉了加号.")
      "形式级数的其他等式是由加法和乘法的交换律与结合律给出的自然的等价.")
   (P "现在我们可以给出" $DDDD "的单位和乘法自然变换:"
      (Ul (Li "单位" (&: $eta (&=> (Id $Set) $DDDD)) "具有分量" (func $eta_X $X (app $DDDD $X))
              ", 它将所有的概率质量放置在单独一个点上: " (&= (app $eta_X $x) (Tm: $1 $x)) ".")
          (Li "乘法" (&: $mu (&=> (^ $DDDD $2) $DDDD)) "以如下方式合并概率分布:"
              (MB (Tab "right center left"
                       (list $mu_X $: (&-> (: $DDDD (app $DDDD $X)) (app $DDDD $X)))
                       (list $ $= (@ (&+ (Tm: (_ $c $1) (Inner $1)) $..c (Tm: (_ $c $n) (Inner $n)))))
                       (list $ $\|-> (@ (&+ (: (_ $c $1) (@ (Inner $1))) $..c
                                            (: (_ $c $n) (@ (Inner $n))))))))
              (TNote "原文此处" (bra0 (_ $x $n)) "均写作" (: $x (bra0 $n)) ", 应为笔误."))))
   ((Env "命题" "17.0.1")
    "单子" $D "和" $DDDD "是同构的; 也就是说, 存在一个自然同构" (&cong $D $DDDD)
    ", 它分别与" $D "和" $DDDD "的单位和乘法运算交换.")
   (P "提纲:"
      (Ul (Li "从刚刚发生的事情到" (Q "Kleisli范畴是单子的语法描述") "."
              (Ul (Li "盘点一下" $D "和" $DDDD "所发生的事情: 从概率的一种语法描述开始, "
                      "我们恢复出了有限支撑的概率质量函数 (PMF).")
                  (Li "Plotkin和Power的想法, 受到了Moggi使用单子的提议的启发: "
                      "这是一个更一般地建模效应的配方: 从一个语法描述开始, "
                      "添加人们期望应该成立的等式, 然后试着看看会得出什么样的数学对象 (参见代数效应).")
                  (Li "例子:"
                      (Ul (Li "失败: " (&::= $e (Alt $v $fail)) ". 这恢复出了Maybe单子.")
                          (Li "非确定性: " (&::= $e (Alt $v (appl $amb $e_1 $e_2)))
                              ". 这恢复出了有限非空幂集单子.")
                          (Li "日志: " (&::= $e (Alt $v (: (app $log:pl $s) $\; $e)))
                              " (其中" $s "取自某个字符串的集合). 这恢复出了writer单子.")
                          (Li "全局状态 (一个布尔值): "
                              (&::= $e (Alt $v (Bind $x $get_b (app $e $x)) (: $put_b $\; $e)))
                              ". 这恢复出了状态单子, 如果你努力寻找正确的等式的话. "
                              (Note "Gordon Plotkin and John Power. "
                                    "Notions of computation determine monads. In "
                                    (I "International Conference on Foundations of Software Science "
                                       "and Computation Structures")
                                    ", pages 342&ndash;356. Springer, 2002."))))))
          (Li "这种从语法开始的方法本质上就是泛代数 (universal algebra). "
              "一个不错的结果是我们可以使用来自泛代数的结果来研究效应. "
              "我们现在来看一个例子: 单子的Kleisli范畴这一想法."
              (Ul (Li "Kleisli范畴的定义. 态射" (&-> $VVVV (: $T $WWWW))
                      "就像是替换, 展示了如何将每个值" $VVVV "变换为一个项" (: $T $WWWW) ".")
                  (Li "例子: 对于Dist, Kleisli态射是转移矩阵. "
                      "在连续的情形下, Kleisli态射是Markov核.")
                  (Li "例子: 对于Maybe, Kleisli态射是部分函数.")))
          (Li "给定一个单子, 找出其Kleisli范畴以及相应的伴随.")
          (Li "Kleisli单子建模了按值调用的计算. 泛代数展示了如何建模按名调用: Eilenberg-Moore, "
              "从" (Q "微型语言的模型") "的角度来看.")))
   (H2. #:id "ch-18" "可实现性")
   (P (Note "本章由Mingtong Lin撰写. 它在很大程度上基于 " (Cites 4)
            ". 对于读者, 我们只假定其熟悉之前的章节.")
      "可实现性起源于Kleene " (Cites 18) ", 作为Heyting算术的一种语义. 在这篇文章中, "
      "Kleene从构造主义者和直觉主义者的角度将逻辑陈述称为" (Q "不完整的传达") "和"
      (Q "部分判断") ", 以此作为这一概念的动机. 例如, 一个命题" (Q $A "蕴涵" $B)
      "在以直觉主义的方式解释时, 是对另一个陈述的不完整的传达, 后者给出了一个一般的过程: "
      "当收到使" $A "完整的信息时, 它就找出使" $B
      "完整的信息. 换言之, Kleene在寻找逻辑陈述的计算内容. 为了实现这一点, "
      "Kleene呈现了一种用部分递归函数编码这些信息的方法. "
      (Note "以Gödel数的形式, 如果你在Wikipedia上搜索" (Q "realizability") ", 得到的就是这个.")
      "于是, 我们可以说某个递归函数" (Em "实现")
      "了一个陈述, 作为该陈述的一种直觉主义的真之概念.")
   (P "在PL研究的语境下, 看待可实现性的更加相关的方式是由一个推广了的问题引出的: "
      (Q "给定一个数学结构, 其实现应该是什么样子的?") " " (Cites 4)
      " 对于可实现性的这种解释在编译器正确性的领域中备受关注 " (Cites 5 29)
      ", 因为它自然地在实现与规范之间建立了一种关系. 此外, 我们将使用"
      $lambda "演算的一种推广作为我们的实现子, 而不是以Gödel数表示的部分递归函数; "
      "这种推广允许应用是部分定义的, 它就是" (Em "部分组合代数")
      " (partial combinatory algebra), 或者说PCA. 但是, 在定义PCA之前, "
      "让我们首先引入一种作为其基础的更加一般的结构, 即" (Em "部分应用式结构")
      " (partial applicative structure), 或者说PAS. "
      (Note "对于PAS, PCA和组合完全性的讨论大部分取自 " (Cites 15) "."))
   ((Def "68" "部分应用式结构 (PAS)")
    "一个" (Em "部分应用式结构") $PAS "是一个集合" $A ", 其配备了一个" (Em "部分的") "二元运算:"
    (MB (&: $dot:id (&-/> (&c* $A $A) $A)))
    "对于" (∈ $f $a $A) ", 如果" (∈ (tu0 $f $a) (app $dom $dot:id)) ", 我们就写"
    (Down (&d* $f $a)) ", 否则写" (Up (&d* $f $a)) ". 有时人们可能会省略" $dot:id
    ", 而只用" (: $f $a) "来表示" (&d* $f $a) ". 应用是左结合的, 就像在" $lambda
    "演算中那样, 所以" (: $a $b $c) "表示" (: (@ $a $b) $c) ".")
   (P "PAS的定义揭示了组合式结构的一个关键特征. 考虑" (∈ $f $a $A) "以及应用" (&d* $f $a)
      ", 元素" $f "充当函数, 而元素" $a "充当参数. 换言之, 程序 (函数) 和数据 (参数) "
      "生活在同一个领域之中, 并且以相同的方式表示.")
   (P "运用我们从" $lambda "演算中得来的直觉, PAS定义了一个类似于" $lambda "应用的运算, 但是"
      $lambda "抽象又如何呢? 为了谈论它们, 我们首先需要引入变量.")
   ((Def "69" "项 (PAS)")
    "令" (&= $V (setE $x_0 $x_1 $..h)) "是一个由新鲜变量构成的可数集, " $A "上的" (Em "项")
    "的集合, 记作" (Terms $A) ", 是满足以下条件的最小集合:"
    (Ul (Li "如果" (∈ $x $V) ", 那么" (∈ $x (Terms $A)) ";")
        (Li "如果" (∈ $a $A) ", 那么" (∈ $a (Terms $A)) ";")
        (Li "如果" (∈ $t_1 $t_2 (Terms $A)) ", 那么" (∈ (&d* $t_1 $t_2) (Terms $A)) ".")))
   (P "对于自由变量和替换, 我们将使用来自" $lambda "演算的熟悉的记号.")
   ((Env "记号" "18.0.1")
    (app $FV $t) "表示项" (∈ $t (Terms $A)) "中的自由变量的集合. 如果"
    (&= (app $FV $t) $empty:set) ", 那么项" $t "是" (Em "封闭的") ".")
   ((Env "记号" "18.0.2")
    (Subst $t $a $x) "表示" (Q "将项" $t "中的" $x "替换为" $a) ", 和" $lambda "演算中完全一样.")
   (P "不幸的是, 我们仍然不能得到像" $lambda "抽象这样的东西, 但究竟是哪里出了问题呢?")
   ((Env "例子" "18.0.3")
    "令" (&:= $A (setE $1 $2)) "而" (&: $dot:id (&-/> (&c* $A $A) $A)) "是自然数的乘法. "
    (TNote "原文此处写作" (func $dot:id (&c* $A $A) $A) ", 但这个运算是部分的, 应为笔误.")
    "当然, 我们能够在我们的PAS " $PAS "中写出" $A "的元素的平方:"
    (MB (Lines (Down (&d* $1 $1)) (Up (&d* $2 $2))))
    "现在, 设我们想要对求平方的运算进行抽象, 我们立即会尝试写下一个项" (∈ $t (Terms $A)) "满足"
    (MB (&= $t (&d* $x $x)) ".")
    "接着, 我们需要我们的PAS中的一个行为像是" $t "的元素" (∈ $f $A)
    ", 这样我们才能真正应用它以得到任意的" $a "的平方:"
    (MB (&= (&d* $f $a) (Subst $t $a $x) (&d* $a $a)) ".")
    "然而, 通过检视可知, " $A "中没有元素能够胜任.")
   (P "以上例子揭示了这样一种差异, 即给定一个项" (∈ $t (Terms $A)) ", 我们可能无法在" $A
      "中找到一个行为像它的元素. 为了填补这个空隙, 我们应该首先形式化对于部分函数来说"
      (Q "行为像") "一般意味着什么.")
   ((Def "70" "Kleene相等")
    (Em "Kleene相等") "确立了部分函数之间的相等. 给定一个参数, 要么两个函数都是未定义的, "
    "要么两者都有定义, 并且它们在该参数上的值一致. 我们用" (&simeq $f $g) "表示Kleene相等. "
    (Note "不幸的是, Kleene相等的记号与范畴等价的记号相冲突. 在整个这一章中, 我们将把"
          $simeq "专门留给Kleene相等."))
   (P "于是, 我们就能够陈述拥有一个行为像是特定的项" $t "的元素" (∈ $a $A) "意味着什么了.")
   ((Def "71" "可表性")
    "令" (∈ $t (Terms $A)) "是一个满足" (&sube (app $FV $t) (setE $x_0 $..h $x_n)) "的项, 而"
    (∈ $f $A) "是" $A "的一个元素, 我们说" $f (Em "表示") $t ", 如果对于所有的"
    (∈ $a_0 $..h $a_n $A) ":"
    (Ul (Li (Down (&d* $f $a_0 $..h $a_n-1)))
        (Li (&simeq (: $t (bra0 (&cm (&/ $a_0 $x_0) $..h (&/ $a_n $x_n))))
                    (&d* $f $a_0 $..h $a_n))))
    "用话来说, " $f "在前" $n "个参数上是一个全函数, 而作为一个" (&+ $n $1) "元部分函数, " $f
    "等于" $t ".")
   (P "当一个项" $t "可表时 (即由" $A "中的一个或更多个元素所表示), 我们就有了" $t "在" $A
      "中的内化. 换言之, 如果所有的项" (∈ $t (Terms $A)) "都是可表的, "
      "我们就总能找到至少一个元素来编码我们想要的抽象 (例如" (ERef "例子" "18.0.3")
      "中的平方运算).")
   ((Def "72" "组合完全性")
    "一个PAS " $PAS "是" (Em "组合完全的") ", 如果每个项" (∈ $t (Terms $A)) "都可以由某个"
    (∈ $a $A) "表示.")
   ((Env "评注" "18.0.4")
    "从递归论的角度来看, PAS的定义抽象了" (Em "枚举定理") " " (Cites 19) " 的概念: "
    (Note "注意PAS不一定是" (Em "通用的") ", 因此我们指的不是" (Em "utm定理") ".")
    "令" $A "为" $NN " (Gödel数), 并定义" $dot:id "为通用函数" $Phi ", 我们就有"
    (&:= (&d* $f $a) (appl $Phi $f $a)) "." (Br)
    "反过来, 组合完全性对应于" (Em "smn定理") ". 因此, 组合完全性的一个等价的定义是: 对于一个项"
    (∈ $t (Terms $A)) "和一个变量" $x ", 存在一个项" $t^ "使得" (&!in $x (app $FV $t^)) "且"
    (Down $t^) ", 并且对于所有的" (∈ $a $A) "满足"
    (&simeq (&d* $t^ $a) (Subst $t $a $x)) ".")
   ((Def "73" "部分组合代数 (PCA)")
    "一个PAS " $PAS "被称为一个" (Em "部分组合代数") ", 如果它是组合完全的. "
    (Note "定义PCA的通常方式是说一个PCA是一个带有" (∈ $K:pl $S:pl $A)
          "的PAS. 这种简化归功于Curry " (Cites 10) ", 被称为" (Em "括号抽象")
          " (bracket abstraction) 算法. 对于PCA的语境下的更多相关细节, 见 " (Cites 25) "."))
   ((Env "命题" "18.0.5")
    "一个PAS " $PAS "是组合完全的, 当且仅当存在" (∈ $K:pl $S:pl $A) "使得对于所有的"
    (∈ $a $b $c $A) ":"
    (Ul (Li (&= (&d* $K:pl $a $b) $a) ", 并且")
        (Li (&simeq (&d* $S:pl $a $b $c) (&d* (@d* $a $c) (@d* $b $c))) "且"
            (Down (&d* $S:pl $a $b)) ". "
            (TNote "原文此处右边写作" (&d* (@d* $a $b) (@d* $b $c)) ", 应为笔误."))))
   ((Env "事实" "18.0.6")
    "第一Kleene代数" $K_1 ", 组合逻辑" $CL "和无类型" $lambda "演算" $Lambda "都是PCA.")
   (P "有了PCA的语言可用, 我们现在可以回到对可实现性的讨论了.")
   ((Def "74" "装配")
    "一个PCA " $PAS "上的一个" (Em "装配") $X "是一个序对" (Asm: $X) ", 其中" $carX
    "是底层集合, 而" (Forces $X) "是" $A "和" $carX "之间的一个关系, 使得对于每个"
    (∈ $x $carX) ", 都存在一个" (∈ $r $A) "满足" (Real $r $X $x) ". 我们将" (Real $r $X $x)
    "读作" (Q $r "实现" $x) ".")
   (P "装配要求每个" (∈ $x $carX) "都由某个" (∈ $r $A)
      "实现, 但是对于它们的对应并没有任何约束. 因此, 一个" (∈ $x $carX) "可以由" $A
      "中的一个或更多个实现子所实现, 而一个" (∈ $r $A) "也可以实现" $carX "中的一个或更多个元素. "
      (Note "John总是有这么一句评论: " (Q "当你向Amal询问可实现性时, 她很可能会告诉你它不过就是"
                                         (Em "二元逻辑关系") ".")
            " 的确, 一个等价的表述是将可实现性关系视为子集: "
            (&sube (Forces $X) (&c* (_ $A $tau) $carX))
            ". 注意我们刚刚给我们的PCA偷偷塞进了类型 (由于篇幅不足, 我们不打算讨论有类型的PCA "
            (Cites 23 24) "). 那么, 我们可以将可实现性关系写成一个二元" $VVVV "关系: "
            (∈ (tu0 $r $x) (: $VVVV (deno $tau))) "."))
   ((Def "75" "跟踪子")
    "对于同一个PCA " $PAS "上的两个装配" (Asm: $X) "和" (Asm: $Y) ", 以及一个函数"
    (func $f $carX $carY) ", " $f "的一个" (Em "跟踪子") " (tracker) 是一个元素" (∈ $t $A)
    ", 使得对于每个" (Real $a $X $x) ", 我们都有" (Down (&d* $t $a)) "和"
    (Real (&d* $t $a) $Y (app $f $x)) ". 我们说" $f "由" $t (Em "实现") " (或者说"
    (Em "跟踪") ").")
   ((Def "76" "装配映射")
    "一个PCA " $AA "上的装配" $X "和" $Y "之间的一个" (Em "装配映射") (&-> $X $Y) "是一个序对"
    (tu0 $f $t) ", 其中" (func $f $carX $carY) ", 而" (∈ $t $A) "跟踪" $f ".")
   ((Def "77" (list "装配范畴" (Sf "Asm")))
    "一个PCA " (&= $AA $PAS) "上的装配构成一个范畴" $AsmA ", 其中:"
    (Ul (Li "对象是" $AA "上的装配" (&= $X (Asm: $X)) ";")
        (Li "态射是装配映射;")
        (Li "对于两个态射" (tu0 $f $t) "和" (tu0 $g $t^) ", 其中" (func $f $carX $carY) "而"
            (func $g $carY $carZ) ", 复合被定义为"
            (MB (&= (&compose (tu0 $g $t^) (tu0 $f $t))
                    (tu0 (&compose $g $f) (&d* $B:pl $t^ $t))) ",")
            "其中" (&:= (∈ $B:pl $A) (&d* $S:pl (@d* $K:pl $S:pl) $K:pl)) ";")
        (Li "恒等态射由序对" (tu0 $id $I:pl) "给出, 其中" $id "是恒等函数, 而"
            (&:= (∈ $I:pl $A) (&d* $S:pl $K:pl $K:pl)) ".")))
   (P "上述定义中所用的组合子" $B:pl "并不在组合逻辑的标准的" (Pid "SKI")
      "基之中, 但它是一个用于复合的方便的组合子:"
      (MB (&simeq (&d* $B:pl $g $f $x) (&d* $g (@d* $f $x))) "."))
   ((Env "例子" "18.0.7" (list "单位装配" $unit:asm))
    $AA "上的" (Em "终") "装配" $unit:asm "是" (tu0 (setE $star) (Forces $unit:asm))
    ", 其中对于所有的" (∈ $r $A) ", 我们有平凡的可实现性关系" (Real $r $unit:asm $star)
    ". 单位装配" $unit:asm "是" $AsmA "中的终对象.")
   (P "之前, 我们说过一个实现子" (∈ $a $A) "可以实现" $carX
      "中的不止一个元素, 这在某些情况下并不理想. 因此, 我们引入装配的一个受限版本, "
      "其中没有两个元素共享同一个实现子.")
   ((Def "78" "朴素集")
    "一个" (Em "朴素") "装配" $X ", 也被称为一个" (Em "朴素集") " (modest set), "
    "是一个其中元素不共享实现子的装配. 也就是说, 对于任意两个" (∈ $x $y $carX) ", 如果一个"
    (∈ $r $A) "同时实现了" $x "和" $y ", 那么我们有" (&= $x $y) ".")
   ((Env "事实" "18.0.8")
    "一个PCA " $AA "上的朴素集构成" $AsmA "的一个完全子范畴" $ModA ".")
   ((Env "命题" "18.0.9")
    $AsmA "和" $ModA "都是笛卡尔闭的. 证明留给读者作为练习 (" (CiteAt 4 "第3.6章")
    " 中有其中一些证明).")
   ((Def "79" "部分等价关系 (PER)")
    "给定一个朴素集" $X ", 我们可以在" $A "上诱导出一个" (Em "部分等价关系") (Per: $X)
    ", 当" $r "和" $r^ "实现了同一个元素" (∈ $x $carX) "时, 它将两者关联起来:"
    (MB (&<==> (Rel $r $X $r^)
               (Some (∈ $x $carX) (&conj (Real $r $X $x) (Real $r^ $X $x)))) "."))
   ((Def "80" "全实现子")
    "一个实现子" (∈ $r $A) "是" (Em "全的") ", 如果" (Rel $r $X $r) ". 全实现子的集合记作"
    (&= (Tot $X) (setI (∈ $r $A) (Rel $r $X $r))) ". 每个" (∈ $r (Tot $X)) "确定了等价类"
    (&= (Class $r $X) (setI (∈ $a $A) (Rel $r $X $a))) ".")
   (P "全实现子这个名字令人迷惑" -- "它并不是计算意义上的" (Q "部分")
      "的反面. 将上述定义中的另一个实现子" $r^ "换成又一个" $r ", 定义就归约为:"
      (MB (&<==> (Rel $r $X $r) (Some (∈ $x $carX) (Real $r $X $x))) ",")
      "这相当于是说" $r "实现了" $carX "中的某个东西, 因而不是" $A "中的某个语法上的" (Q "垃圾")
      ". 一个全实现子" $r "当然可以实现一个部分函数, 例如整数除法. 然而, " (&/ $n $0)
      "的实现子不是全的, 因为" (&/ $n $0) "不在" $carX "之中.")
   ((Env "例子" "18.0.10")
    "让我们考虑某个PCA " $AA "上的朴素装配" (&= $B (tu0 (setE $top $bottom) (Forces $B)))
    ", 以及诱导出的PER " (Per: $B) ". 全实现子的集合" (Tot $B) "包含那些实现了" (Car $B)
    "中的某个东西的实现子, 即对于所有的" (∈ $r (Tot $B)) ", 要么" (Real $r $B $top) ", 要么"
    (Real $r $B $bottom) ". " (TNote "原文此处写作" (∈ $r (Car $B)) ", 应为笔误.")
    "那么, 我们有以下两个等价类:"
    (MB (Tab "right center left left"
             (list (Class $r_top $B) $= (setI (∈ $r $A) (Rel $r_top $B $r))
                   (Side "其中&nbsp;" (Real $r_top $B $top)))
             (list (Class $r_bot $B) $= (setI (∈ $r $A) (Rel $r_bot $B $r))
                   (Side "其中&nbsp;" (Real $r_bot $B $bottom)))))
    "注意, 因为" $B "是朴素的, 所以" (Class $r_top $B) "和" (Class $r_bot $B) "是不相交的.")
   ((Def "81" "外延实现子")
    "给定两个PER " (Per: $X) "和" (Per: $Y) ", 它们之间的一个" (Em "外延实现子") "是一个"
    (∈ $p $A) ", 使得对于所有的" (∈ $r $r^ $A) ", 如果" (Rel $r $X $r^) ", 那么"
    (Down (App $p $r)) ", " (Down (App $p $r^)) ", 并且" (Rel (App $p $r) $Y (App $p $r^))
    ". 外延实现子" $p "和" $p^ "是" (Em "等价的") ", 当" (Rel $r $X $r^) "蕴涵"
    (Rel (App $p $r) $Y (App $p^ $r^)) ".")
   ((Env "评注" "18.0.11")
    "因此, 外延实现子" (Q "将相关的输入送至相关的输出") ", 其中的关系由朴素集诱导而来.")
   ((Env "例子" "18.0.12")
    "让我们考虑" $B "与其自身之间的一个外延实现子. 我们在上面已经讨论过了" $B
    "的全实现子的集合和等价类." (Br)
    "外延实现子" $p "的一个例子是将输入送至同一个等价类中的输出: 如果输入在" (Class $r_top $B)
    "中, 那么输出也在" (Class $r_top $B) "中, 反之亦然. "
    (TNote "原文此处后一个等价类写作" (Class $r_bot $B) ", 应为笔误.")
    "如果我们的" $AA "是" $lambda "演算, 那么我们可以免费得到" (Down (App $p $r)) "和"
    (Down (App $p $r^)) ", 因为两个" $lambda "项的应用总是有定义的. 一个合格的" $p "是恒等函数"
    (Lam $x $x) ", 其外延性条件平凡地为真.")
   ((Env "记号" "18.0.13")
    "对于由朴素集" $X "诱导出的PER, 人们通常不写" (Per: $X) ", 而是直接用" $X
    "来表示它. 这个约定略有歧义, 但还算合理, 因为其对应是一一的.")
   ((Env "评注" "18.0.14")
    "注意在对外延实现子的讨论中, 我们没有提到" $carX "中的什么东西由" $p
    "所实现. 这与我们在定义跟踪子时所做的有着根本性的不同, 在那里我们说" (func $f $carX $carY)
    "由" $t "实现. 事实上, 在我们对PER的整个讨论之中, 底层集合" $carX
    "只在最开始定义PER本身时出现过." (Br)
    "这标志着一种根本性的视角转变. 在装配的视角下, 我们将" (Q "实现") " (实现子) 与" (Q "规范")
    " (" $carX "中的数学对象) 关联起来. 在PER的视角下, 我们将实现与实现关联起来, "
    "方法是通过一个PER对它们取商.")
   ((Def "82" (list "PER范畴" $PerA))
    "PER和外延实现子的等价类构成一个范畴" $PerA ", 其中:"
    (Ul (Li "对象是" $AA "上的PER " $X ";")
        (Li "态射" (&-> $X $Y) "是外延实现子的等价类" (func (bra0 $p) $X $Y) ";")
        (Li "对于两个态射" (func (bra0 $p) $X $Y) "和" (func (bra0 $q) $Y $Z) ", 复合被定义为"
            (MB (&= (&compose (bra0 $q) (bra0 $p)) (bra0 (&compose $q $p))) ",")
            "其中" (bra0 (&compose $q $p)) "被定义为" (bra0 (&d* $B:pl $q $p)) ";")
        (Li "恒等态射是" $I:pl ".")))
   ((Env "命题" "18.0.15")
    "范畴" $ModA "和" $PerA "是等价的. "
    (Note "关于等价性证明的细节, 参考 " (CiteAt 4 "第3.3.3章") ". "
          "这个证明在 " (Cites 7) " 中还有一个Agda机械化."))
   ((Def "83" "一致装配")
    "令" $X "是一个集合而" $AA "是一个PCA, " (Em "一致装配") " (uniform assembly) (或者说"
    (Em "常装配") ")"
    (MB (&= (: $nabla_A $X) (tu0 $X (Forces (: $nabla_A $X)))))
    "是其中的元素被" (Q "一致地实现") "的装配. 也就是说, 对于所有的" (∈ $r $A) "和" (∈ $x $X) ":"
    (MB (Real $r (: $nabla_A $X) $x) "."))
   ((Env "记号" "18.0.16")
    "在没有歧义的时候, 我们将" (: $nabla_A $X) "写作" (Nab $X) ".")
   ((Env "事实" "18.0.17")
    "一个PCA " $AA "上的一致装配构成" $AsmA "的一个完全子范畴.")
   ((Env "命题" "18.0.18")
    "单位装配" $unit:asm "是一致的.")
   (P "在一个一致装配" (Nab $X) "中, 每个" (∈ $x $X) "都由每个" (∈ $r $A)
      "实现, 这意味着可实现性条件是平凡的, 而实现子对于" $X "中的元素" (Em "不提供任何信息")
      ". 想一想跟踪子: 通常来说, " $f "的一个跟踪子" $t
      "需要小心地维护这样的条件, 即当应用于一个实现了" $f "的某个合法输入" $x
      "的参数时, 它应该实现结果" (app $f $x) ". 但是在一致装配之中, 条件坍缩为仅要求"
      (Down (&d* $t $a)) ", 因为它保证会实现" (app $f $x) ". 在这种意义上, " (Nab $X)
      "没有任何计算内容.")
   ((Env "命题" "18.0.19")
    "给定一个PCA " $AA "上的一个装配" $X "和一个一致装配" (Nab $Y) ", 每个函数" (&-> $carX $Y)
    "都是一个装配映射" (&-> $X (Nab $Y)) ".")
   (Proof
    "对于一个函数" (func $f $carX $Y) ", 我们将其与一个平凡的跟踪子" $I:pl "配对, 其中对于所有的"
    (∈ $a $A) ", " (&d* $I:pl $a) "总是有定义的.")
   ((Def "84" (list "一致装配函子" $nabla))
    "令" (func $nabla $Set $AsmA) "是如下定义的函子:"
    (Ul (Li "在对象上, 它将一个集合" $X "送至一致装配" (Nab $X) ";")
        (Li "在" $Set "的态射" (func $f $X $Y) "上, " (&= (Nab $f) $f) ".")))
   ((Env "命题" "18.0.20")
    "函子" $nabla "是完全忠实的.")
   ((Env "命题" "18.0.21")
    "一个装配" $X "是一致的, 当且仅当它同构于某个" (Nab $Y) ". 因此, 函子" $nabla_A
    "到一个PCA " $AA "上的一致装配的完全子范畴是本质满的.")
   ((Env "推论" "18.0.22")
    "一个PCA " $AA "上的一致装配的范畴等价于" $Set ".")
   ((Def "85" (list "遗忘函子" Γ))
    "令" (func Γ $AsmA $Set) "是如下定义的遗忘函子:"
    (Ul (Li "在对象上, " (&= (: Γ $X) $carX) ";")
        (Li "在装配映射" (func (tu0 $f $t) $X $Y) "上, " (&= (appl Γ $f $t) $f) ".")))
   ((Env "命题" "18.0.23")
    "遗忘函子" Γ "左伴随于一致装配函子" $nabla ".")
   (Proof
    "回忆一下, 自然变换" (&: $eta (&=> (Id $AsmA) (: $nabla Γ))) "和"
    (&: $epsilon (&=> (: Γ $nabla) (Id $Set))) "是伴随的单位和余单位."
    (let ((idX (Id $carX)) (idS (tu0 (Id $S) $I:pl)))
      (Ul (Li "对于任意的" (∈ $X $AsmA) ", 单位的分量" (func $eta_X $X (: $nabla Γ $X))
              "由装配映射" (tu0 idX $I:pl) "定义, 其中" $I:pl "是一个平凡的跟踪子.")
          (Li "对于任意的" (∈ $S $Set) ", 余单位的分量"
              (func (_ $epsilon $S) (: Γ $nabla $S) $S) "由恒等函数" (Id $S) "给出.")
          (Li "证明" (&= (&compose (: $epsilon Γ) (: Γ $eta)) (Id Γ)) ": 对于一个装配"
              (∈ $X $AsmA) ","
              (MB (&= (_ (@compose (: $epsilon Γ) (: Γ $eta)) $X)
                      (&compose (_ $epsilon (: Γ $X)) (app Γ $eta_X))
                      (&compose idX idX) idX) "."))
          (Li "证明" (&= (&compose (: $nabla $epsilon) (: $eta $nabla)) (Id $nabla))
              ": 对于一个集合" (∈ $S $Set) ","
              (MB (&= (_ (@compose (: $nabla $epsilon) (: $eta $nabla)) $S)
                      (&compose (app $nabla (_ $epsilon $S)) (_ $eta (: $nabla $S)))
                      (&compose idS idS) idS) ".")))))
   ))
