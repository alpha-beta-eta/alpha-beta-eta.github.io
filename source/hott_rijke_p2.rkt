#lang racket
(provide hott_rijke_p2)
(require SMathML "hott_rijke_defs.rkt")
;local notation
(define-sf*
  ($add-zero "add-zero")
  ($add-succ "add-succ")
  ($mul:sf "mul")
  ($min:sf "min")
  ($max:sf "max")
  ($pt "pt")
  ($is-empty "is-empty")
  ($in-pos "in-pos")
  ($in-neg "in-neg")
  ($pred "pred")
  ($neg:sf "neg")
  ($ev-pair "ev-pair")
  ($ind-bool "ind-bool")
  ($neg-bool "neg-bool")
  ($list "list")
  ($nil "nil")
  ($cons "cons")
  ($fold-list "fold-list")
  ($map-list "map-list")
  ($length-list "length-list")
  ($sum-list "sum-list")
  ($product-list "product-list")
  ($concat-list "concat-list")
  ($flatten-list "flatten-list")
  ($reverse-list "reverse-list"))
(define $add_N (_ $add $NN))
(define $add^_N (_^ $add $NN $prime))
(define $add-zero_N (_ $add-zero $NN))
(define $add-succ_N (_ $add-succ $NN))
(define $mul_N (_ $mul:sf $NN))
(define $min_N (_ $min:sf $NN))
(define $max_N (_ $max:sf $NN))
(define $succ_Z (_ $succ $ZZ))
(define $pred_Z (_ $pred $ZZ))
(define $add_Z (_ $add $ZZ))
(define $neg_Z (_ $neg:sf $ZZ))
(define $mul_Z (_ $mul:sf $ZZ))
(define $-1_Z (_ $-1 $ZZ))
(define $ind_1 (_ $ind $unit))
(define $ind_0 (_ $ind $emptyT))
(define $ind_+ (_ $ind $+))
(define $ind_S (_ $ind Σ))
(define $ind_x (_ $ind $c*))
(define $pt_x (_ $pt $x))
(define $p_-1 (_ $p $-1))
(define $p_-S (_ $p (: $- $S)))
(define G^ (&prime Γ))
(define (Tilde x) (Mover #:attr* '((accent "true")) x (Mo "~")))
(define $q~ (Tilde $q))
(define $b~ (Tilde $b))
(define $blank (Mi "&ndash;"))
(define (Not x) (&neg x))
(define (NN x) (Not (Not x)))
(define (Sn x) (app $succ_N x))
(define (ListT A) (app $list A))
;∏_(n:ℕ) P(n) → P(succ_N(n))
(define (StepT P) (Pi (Ty $n $NN) (&-> (app P $n) (app P (Sn $n)))))
(define $PinP (Pi (Ty $n $NN) (app $P $n)))
(define $SigmaAB (Sigma (Ty $x $A) (app $B $x)))
;rows of a definition by pattern matching or of a list of equalities
(define (DefTab . row*)
  (apply Tab "right center left"
         (map (lambda (r) (list (car r) $:= (cadr r))) row*)))
(define (Eqs . row*)
  (apply Tab "right center left"
         (map (lambda (r) (list (car r) $jeq (cadr r))) row*)))
(define (Typs . row*)
  (apply Tab "right center left"
         (map (lambda (r) (list (car r) $: (cadr r))) row*)))
(define hott_rijke_p2
  (list
   ;chapter 3
   (H2. "自然数" #:id "ch-3")
   (P "自然数的集合是数学中最重要的对象. 我们引用Bishop的" (Q "构造主义宣言")
      " (Constructivist Manifesto), 也就是" (I "Foundations of Constructive Analysis")
      " [7] 的第一章, 他在其中生动地说明了自然数对于数学的重要性.")
   (Blockquote
    (P (Q "数学的首要关切是数, 而这意味着正整数. "
          "我们对数的感受, 就像Kant对空间的感受一样. "
          "正整数及其算术是由我们的智能的本性所预设的, "
          "并且我们忍不住相信, 也是由一般意义上的智能的本性所预设的. "
          "从单位这一原始概念, 添加一个单位这一概念, "
          "以及数学归纳的过程出发, 发展出正整数的理论, 这是完全令人信服的. "
          "用Kronecker的话来说, 正整数是上帝创造的. "
          "如果Kronecker说正整数是上帝为了人类 (以及其他有限的存在者) 的福祉而创造的, "
          "他就表达得更好了. 数学属于人类, 而不属于上帝. "
          "我们对那些对于有限的人类没有描述性意义的正整数性质不感兴趣. "
          "当一个人证明某个正整数存在时, 他应当展示如何找到它. "
          "如果上帝有他自己的数学需要做, 就让他自己去做吧.")))
   (P "在同一章稍后的地方, 他接着说:")
   (Blockquote
    (P (Q "以正整数为基础, 编织出由越来越多的集合和越来越多的函数构成的网, "
          "我们就得到了数学的基本结构: 有理数系, 实数系, 欧几里得空间, "
          "复数系, 代数数域, Hilbert空间, 经典群, 等等. "
          "大多数数学都是在这些结构的框架内完成的. 一切都依附于数, "
          "而每个数学陈述最终表达的都是这样的事实: "
          "如果我们在正整数的集合中进行某些计算, 我们就会得到某些结果.")))
   (H3. "自然数类型的形式规定" #:id "sec-3.1")
   (P (B "自然数") "的类型" $NN "是归纳类型的原型例子. "
      "我们为自然数的类型假定的规则分为四组, 就像" Π "-类型的规则一样:"
      (Enum "i"
            (Li "形成规则, 它断言类型" $NN "可以被形成.")
            (Li "引入规则, 它们提供零元素" $0_NN "和后继函数" $succ_N ".")
            (Li "消去规则. 这条规则是" $NN "的归纳原理的类型论版本.")
            (Li "计算规则, 它们断言消去规则的任何应用在" $NN "的构造子"
                $0_NN "和" $succ_N "上的行为都符合预期.")))
   (H4 $NN "的形成规则")
   (P "类型" $NN "由" (B (Span $NN "-形成")) "规则形成"
      (MB (Rule (RN $NN "-form") $ (Jdg (IsType $NN))) ".")
      "换言之, 我们假定" $NN "是空上下文中的一个类型.")
   (H4 $NN "的引入规则")
   (P "与Bishop的评论中的正整数集合不同, Peano的第一条公理假定" $0
      "是一个自然数. " $NN "的引入规则为它配备了" (B "零元素") "和"
      (B "后继函数") "."
      (MB (Rules (Rule #f $ (Jdg (Ty $0_NN $NN)))
                 (Rule #f $ (Jdg (Ty $succ_N (&-> $NN $NN)))))))
   ((Remark #:id "e-3.1.1")
    "类型论中的每个元素总是自带其类型. 因此在类型论中, 所有元素都有可能具有"
    (Em "唯一") "的类型. 所以一般来说, 好的做法是确保每个元素都被赋予唯一的名字, "
    "而在计算机证明助手中的形式化数学里, 这甚至是必须的. 例如, 元素" $0_NN
    "的类型是" $NN ", 它并不同时也是" $ZZ "的元素. "
    "{译注: 原文此处写作" (Q "it is not also a type of " $ZZ)
    ", 意思应为" $0_NN "并不同时具有类型" $ZZ ".} "
    "这就是我们在下标中给项" $0_NN "和" $succ_N "标注它们的类型的原因. 整数的类型"
    $ZZ "将在下一章介绍, 它将配备一个零元素" $0_ZZ "和一个后继函数" $succ_Z ".")
   (H4 $NN "的归纳原理")
   (P "自然数的经典归纳原理告诉我们, 对于" $NN "上的谓词" $P ", 要证明"
      (: (_ $forall (@ (&in $n $NN))) (app $P $n))
      "成立需要做什么. 回忆一下, 集合" $X "上的谓词" $P "只不过是一个关于任意的"
      (&in $x $X) "的命题" (app $P $x) ". 例如, 断言" (Q $n "能被五整除")
      "是自然数上的一个谓词.")
   (P "在依赖类型论中, 我们可以把" $NN "上的类型族" $P "看作" $NN
      "上的谓词. 因此, " $NN "的类型论归纳原理是用" $NN "上的类型族" $P "表述的:"
      (MB (Rule (RN $NN "-ind")
                (Lines (Jdg Γ (Ty $n $NN) (IsType (app $P $n)))
                       (Jdg Γ (Ty $p_0 (app $P $0_NN)))
                       (Jdg Γ (Ty $p_S (StepT $P))))
                (Jdg Γ (Ty (appl $ind_N $p_0 $p_S) $PinP))))
      "换言之, " $NN "的类型论归纳原理告诉我们, 要构造一个依赖函数" $PinP
      "需要做什么. 就像在经典归纳原理中一样, 给定" $NN "上的类型族" $P
      ", 有两样东西要构造: 在" (B "基础情形") "中, 我们需要构造一个元素"
      (Ty $p_0 (app $P $0_NN)) "; 在" (B "归纳步骤") "中, 我们需要对所有"
      (Ty $n $NN) "构造一个类型为" (&-> (app $P $n) (app $P (Sn $n))) "的函数.")
   ((Remark #:id "e-3.1.2")
    "我们也可以把" $NN "的归纳原理表述为如下推理规则"
    (MB (Rule #f (Jdg Γ (Ty $n $NN) (IsType (app $P $n)))
              (Jdg Γ (Ty $ind_N (&-> (app $P $0_NN)
                                     (pare (&-> (pare (StepT $P)) $PinP)))))) ".")
    "换言之, 对于" $NN "上的任意类型族" $P ", 都有一个" (Em "函数") $ind_N
    ", 它接受两个参数, 一个用于基础情形, 一个用于归纳步骤, 并返回" $P
    "的一个截面. 我们断言这条规则与上面的规则" (RN $NN "-ind") "是"
    (Em "可相互推导的") "."
    (Br)
    "要看出我们确实能从规则" (RN $NN "-ind") "得到这样一个函数, 我们使用泛元素. 首先, 令"
    G^ "为上下文"
    (MB (Ctx Γ (Ty $p_0 (app $P $0_NN)) (Ty $p_S (StepT $P))) ".")
    "由弱化, 我们得到"
    (MB (Lines (Jdg G^ (Ty $n $NN) (IsType (app $P $n)))
               (Jdg G^ (Ty $p_0 (app $P $0_NN)))
               (Jdg G^ (Ty $p_S (StepT $P)))))
    "因此, " $NN "的归纳原理为我们提供了一个依赖函数"
    (MB (Jdg G^ (Ty (appl $ind_N $p_0 $p_S) $PinP)) ".")
    "现在我们进行两次" $lambda "-抽象, 在原来的上下文" Γ "中得到一个函数"
    (MB (Ty $ind_N (&-> (app $P $0_NN) (pare (&-> (pare (StepT $P)) $PinP)))))
    "这表明我们可以从规则" (RN $NN "-ind") "定义出函数" $ind_N
    ". 反过来, 我们也可以从把" $ind_N "表述为函数的那条规则推导出规则"
    (RN $NN "-ind") ". 我们的结论是, " (Q "正式的") "规则" (RN $NN "-ind")
    "和把" $ind_N "表述为函数的规则确实是可相互推导的.")
   (H4 $NN "的计算规则")
   (P $NN "的计算规则假定依赖函数"
      (MB (Ty (appl $ind_N $p_0 $p_S) $PinP))
      "在应用于" $0_NN "或一个后继时的行为符合预期. "
      "归纳原理中的每一步都有一条计算规则, 分别涵盖基础情形和归纳步骤.")
   (P "基础情形的计算规则是"
      (MB (Rule #f
                (Lines (Jdg Γ (Ty $n $NN) (IsType (app $P $n)))
                       (Jdg Γ (Ty $p_0 (app $P $0_NN)))
                       (Jdg Γ (Ty $p_S (StepT $P))))
                (Jdg Γ (Ty (&jeq (appl $ind_N $p_0 $p_S $0_NN) $p_0) (app $P $0_NN)))) ".")
      "归纳步骤的计算规则与基础情形的计算规则有相同的前提:"
      (MB (Rule #f $..h
                (Jdg Γ (Ty $n $NN)
                     (Ty (&jeq (appl $ind_N $p_0 $p_S (Sn $n))
                               (appl $p_S $n (appl $ind_N $p_0 $p_S $n)))
                         (app $P (Sn $n))))) ".")
      "自然数的类型" $NN "的形式规定到此就完成了.")
   (H3. "自然数上的加法" #:id "sec-3.2")
   (P $NN "的类型论归纳原理可以用来完成" $NN "上运算的所有常见构造, "
      "并推导出关于自然数的所有熟悉的性质. 然而, 其中许多性质还需要"
      "Martin-Löf依赖类型论的另外一些成分. 例如, 传统上用归纳法证明三角数可以通过"
      (MB (&= (&+ $1 $..c $n) (% (&i* $n (@ (&+ $n $1))) $2)))
      "计算, 这个证明在类型论中是类似的, 但要陈述这个等式就需要相等类型. "
      "我们将在" (Ref "ch-5") "介绍相等类型. "
      "在完整地规定Martin-Löf依赖类型论中形成类型的所有方式之前, "
      "我们能对自然数做的事情有些受限, 但在现阶段, 我们可以定义" $NN
      "上的一些熟悉的运算. 在本节中, 我们给出通过对" $NN "归纳来构造"
      (B "加法运算") "的类型论构造, 以及完整的推导树.")
   ((Definition #:id "e-3.2.1")
    "我们定义一个函数"
    (MB (Ty $add_N (&-> $NN (@ (&-> $NN $NN)))))
    "它满足规定"
    (MB (Eqs (list (appl $add_N $m $0_NN) $m)
             (list (appl $add_N $m (Sn $n)) (Sn (appl $add_N $m $n)))))
    "我们通常把" (appl $add_N $m $n) "写成" (&+ $m $n) ".")
   ((Construction)
    "我们将通过对第二个变量归纳来构造二元运算" (Ty $add_N (&-> $NN (@ (&-> $NN $NN))))
    ". 换言之, 我们将构造一个元素"
    (MB (Jdg (Ty $m $NN) (Ty (app $add_N $m) (&-> $NN $NN))) ".")
    "因此, 我们工作所在的上下文" Γ "是" (Ty $m $NN) ". 我们对上下文"
    (Ty $m $NN) "中以" (Ty $n $NN) "为指标的类型族" (&:= (app $P $n) $NN)
    "使用" $NN "的归纳原理. 因此, 我们需要构造"
    (MB (Lines (Jdg (Ty $m $NN) (Ty (app $add-zero_N $m) $NN))
               (Jdg (Ty $m $NN) (Ty (app $add-succ_N $m) (&-> $NN (@ (&-> $NN $NN)))))))
    "以得到"
    (MB (Jdg (Ty $m $NN) (Ty (&:= (app $add_N $m)
                                  (appl $ind_N (app $add-zero_N $m) (app $add-succ_N $m)))
                             (&-> $NN $NN))) ".")
    "上下文" (Ty $m $NN) "中的元素" (Ty (app $add-zero_N $m) $NN)
    "当然被定义为" (Ty $m $NN) ", 即由泛元素给出, 因为加零应当就是恒等函数. "
    "要看出函数" (Ty (app $add-succ_N $m) (&-> $NN (@ (&-> $NN $NN))))
    "应当如何定义, 我们看一下" (app $add_N $m) "应用于后继时的规定:"
    (MB (&jeq (appl $add_N $m (Sn $n)) (Sn (appl $add_N $m $n))) ".")
    "这告诉我们应当定义"
    (MB (&jeq (appl $add-succ_N $m $n $x) (Sn $x)) ",")
    "因为有了这个定义, 我们就会有"
    (MB (Tab "right center left"
             (list (appl $add_N $m (Sn $n)) $jeq
                   (appl $ind_N (app $add-zero_N $m) (app $add-succ_N $m) (Sn $n)))
             (list $ $jeq (appl $add-succ_N $m $n (appl $add_N $m $n)))
             (list $ $jeq (Sn (appl $add_N $m $n)))))
    "构造" $add-succ_N "的形式推导如下:"
    (MB (Rule #f
              (Rule #f
                    (Rule #f
                          (Rule #f $ (Jdg (IsType $NN)))
                          (Rule #f
                                (Rule #f $ (Jdg (IsType $NN)))
                                (Rule #f $ (Jdg (Ty $succ_N (&-> $NN $NN))))
                                (Jdg (Ty $n $NN) (Ty $succ_N (&-> $NN $NN))))
                          (Jdg (Ty $m $NN) (Ty $n $NN) (Ty $succ_N (&-> $NN $NN))))
                    (Jdg (Ty $m $NN) (Ty (Lam $n $succ_N) (&-> $NN (@ (&-> $NN $NN))))))
              (Jdg (Ty $m $NN) (Ty (&:= (app $add-succ_N $m) (Lam $n $succ_N))
                                   (&-> $NN (@ (&-> $NN $NN)))))) ".")
    "我们把这个推导与" $NN "的归纳原理结合起来, 完成加法的构造:"
    (MB (Rule #f
              (Rule #f
                    (Rule #f $..v (Jdg (Ty $m $NN) (Ty (&:= (app $add-zero_N $m) $m) $NN)))
                    (Rule #f $..v (Jdg (Ty $m $NN) (Ty (app $add-succ_N $m)
                                                       (&-> $NN (@ (&-> $NN $NN))))))
                    (Jdg (Ty $m $NN) (Ty (appl $ind_N (app $add-zero_N $m) (app $add-succ_N $m))
                                         (&-> $NN $NN))))
              (Jdg (Ty $m $NN) (Ty (&:= (app $add_N $m)
                                        (appl $ind_N (app $add-zero_N $m) (app $add-succ_N $m)))
                                   (&-> $NN $NN)))) ".")
    "于是, 所断言的判断相等由" $NN "的计算规则得出.")
   ((Remark #:id "e-3.2.2")
    "由" $NN "的计算规则可得"
    (MB (split16 (&jeq (&+ $m $0_NN) $m)
                 (Txt "以及")
                 (&jeq (&+ $m (Sn $n)) (Sn (&+ $m $n)))) ".")
    "这个定义的一个简单推论是" (&jeq (Sn $n) (&+ $n $1))
    ", 正如人们所预期的那样. 然而, 我们目前给出的规则还不足以同时得出"
    (&jeq (&+ $0_NN $n) $n) "和" (&jeq (&+ (Sn $m) $n) (Sn (&+ $m $n)))
    ". 事实上, 依赖类型论及其归纳类型并没有提供任何手段来证明这样的判断相等."
    (Br)
    "尽管如此, 一旦我们在" (Ref "ch-5") "中引入了" (Em "相等类型")
    ", 我们就能够把" (&+ $0_NN $n) "与" $n (Em "等同") "起来, 并把"
    (&+ (Sn $m) $n) "与" (Sn (&+ $m $n)) "等同起来. 见"
    (Ref "e-5.6.1") "和" (Ref "e-5.6.2") ".")
   (H3. "模式匹配" #:id "sec-3.3")
   (P "注意, 在" (Ref "e-3.2.1") "中, 我们陈述了" $add_N "是一个类型为"
      (&-> $NN (@ (&-> $NN $NN))) "的函数, 它满足规定"
      (MB (Eqs (list (appl $add_N $m $0_NN) $m)
               (list (appl $add_N $m (Sn $n)) (Sn (appl $add_N $m $n)))))
      "这样的规定足以完全刻画函数" (app $add_N $m) ", 因为它假定了"
      (app $add_N $m) "在" $NN "的构造子上的行为. 因此, 以如下方式递归地给出"
      $add_N "的定义是方便的:"
      (MB (DefTab (list (appl $add_N $m $0_NN) $m)
                (list (appl $add_N $m (Sn $n)) (Sn (appl $add_N $m $n))))))
   (P "更一般地, 如果我们想要通过对" $n "归纳, 用"
      (MB (Lines (Ty $p_0 (app $P $0_NN))
                 (Ty $p_S (StepT $P))))
      "来定义一个依赖函数" (Ty $f $PinP) ", 那么我们可以写下"
      (MB (DefTab (list (app $f $0_NN) $p_0)
                (list (app $f (Sn $n)) (appl $p_S $n (app $f $n)))))
      "来给出这个定义. 当" $f "的定义以这种方式给出时, 我们说" $f "是通过对变量"
      $n "的" (B "模式匹配") "定义的. 要看出通过模式匹配定义的" $f
      "被完全规定了, 我们必须从" $f "的定义中用到的表达式" (appl $p_S $n (app $f $n))
      "恢复出依赖函数"
      (MB (Ty $p_S (StepT $P)) ".")
      "这当然可以通过把表达式" (appl $p_S $n (app $f $n)) "中项" (app $f $n)
      "的所有出现替换为一个新鲜变量" (Ty $x (app $P $n)) "来做到. 换言之, 当"
      (appl $p_S $n (app $f $n)) "的一个子表达式" (Em "匹配") (app $f $n)
      "时, 我们就把这个子表达式替换为" $x ". 这就是" (Em "模式匹配")
      "这个名字的由来. 许多计算机证明助手都内置了模式匹配机制, "
      "因为它是给出递归定义的一种简洁的方式. 通过模式匹配给出定义的另一个优点是, "
      "定义对象所依据的判断相等立即就显示出来了. "
      "这些判断相等就是关于所定义的对象所知道的全部, "
      "而证明关于它的事情往往就归结为找到一种应用这些判断相等的方式.")
   (P "模式匹配也可以用于更复杂的情形, 例如通过对多个变量的模式匹配, "
      "或通过迭代的模式匹配来定义函数. 例如, " $NN
      "上的加法的另一种定义可以通过对两个变量的模式匹配给出:"
      (MB (DefTab (list (appl $add^_N $0_NN $0_NN) $0_NN)
                (list (appl $add^_N $0_NN (Sn $n)) (Sn $n))
                (list (appl $add^_N (Sn $m) $0_NN) (Sn $m))
                (list (appl $add^_N (Sn $m) (Sn $n)) (Sn (Sn (appl $add^_N $m $n))))))
      "{译注: 原文最后一行漏掉了一个右括号.} "
      "通过迭代的模式匹配给出定义的一个例子是" (B "Fibonacci函数")
      (Ty $F (&-> $NN $NN)) ". 这个函数定义为"
      (MB (DefTab (list (app $F $0_NN) $0_NN)
                (list (app $F $1_NN) $1_NN)
                (list (app $F (Sn (Sn $n))) (&+ (app $F (Sn $n)) (app $F $n)))))
      "然而, 由于" (app $F (Sn (Sn $n))) "的定义同时用到了" (app $F (Sn $n))
      "和" (app $F $n) ", 如何用" $NN "的通常的归纳原理给出" $F
      "并不是一目了然的. 用" $NN "的通常的归纳原理找出Fibonacci数列的一个定义, "
      "是一个很好的谜题, 我们把它留作" (ExRef "3.5") ".")
   (H3 "习题")
   ((Ex "3.1")
    (Enum "a"
          (Li "定义" (B "乘法") "运算"
              (MB (Ty $mul_N (&-> $NN (@ (&-> $NN $NN)))) "."))
          (Li "定义类型为" (&-> $NN (@ (&-> $NN $NN))) "的" (B "幂函数")
              (&\|-> (&cm $n $m) (^ $m $n)) ".")))
   ((Ex "3.2")
    "定义二元的" (B "min") "和" (B "max") "函数"
    (MB (Ty (&cm $min_N $max_N) (&-> $NN (@ (&-> $NN $NN)))) "."))
   ((Ex "3.3")
    (Enum "a"
          (Li "定义" (B "三角数")
              (MB (&+ $1 $..c $n) "."))
          (Li "定义" (B "阶乘") "运算" (&\|-> $n (&fact $n)) ".")))
   ((Ex "3.4")
    "对任意" (Ty (&cm $n $k) $NN) "定义" (B "二项式系数") (comb $n $k)
    ", 并确保当" (&< $n $k) "时" (&jeq (comb $n $k) $0) ".")
   ((Ex "3.5")
    "用" $NN "的归纳原理把" (B "Fibonacci数列") "定义为一个满足以下等式的函数"
    (Ty $F (&-> $NN $NN)) ":"
    (MB (Eqs (list (app $F $0_NN) $0_NN)
             (list (app $F $1_NN) $1_NN)
             (list (app $F (Sn (Sn $n))) (&+ (app $F (Sn $n)) (app $F $n))))))
   ((Ex "3.6")
    "用两种方式把向下取整的除以二定义为一个函数" (&-> $NN $NN)
    ": 先通过模式匹配, 再直接用" $NN "的归纳原理.")
   ;chapter 4
   (H2. "更多的归纳类型" #:id "ch-4")
   (P "在上一章中, 我们介绍了自然数的类型. 许多其他类型也可以作为归纳类型引入. "
      "在本章中, 我们将通过例子看到这是如何做到的. 我们将把单位类型, 空类型, "
      "余积, 依赖对类型和笛卡尔积作为归纳类型引入, "
      "而在下一章中, 相等类型将作为一个归纳类型族被引入.")
   (P "从本章开始, 我们也将开始使用一种更非形式化的风格. "
      "归纳类型将通过用依赖函数类型上的运算来描述它们的构造子和归纳原理而得到规定, "
      "这与我们将如何使用它们联系得更紧密, 但我们不会把形式规则展示出来. "
      "对读者来说, 通过陈述形式规则来形式地规定本章中至少一部分归纳类型, "
      "是一个很好的练习.")
   (H3. "一般的归纳类型的想法" #:id "sec-4.1")
   (P "就像自然数的类型一样, 其他归纳类型也由它们的" (Em "构造子") ", 一个"
      (Em "归纳原理") ", 以及它们的" (Em "计算规则") "来规定:"
      (Enum "i"
            (Li "构造子说明归纳类型配备了什么样的结构. "
                "在一个归纳类型的规定中, 可以有任意有限多个构造子, 甚至根本没有构造子.")
            (Li "归纳原理规定了为构造归纳类型上任意一个类型族的截面"
                "所应当提供的数据. 归纳原理的想法总是一样的: 为了定义一个依赖函数"
                (Ty $f (Pi (Ty $x $A) (app $B $x))) ", 必须规定" $f "在" $A
                "的构造子上的行为.")
            (Li "计算规则断言归纳地定义的截面在构造子上与定义该截面时所用的数据一致. "
                "因此, 每个构造子都有一条计算规则.")))
   (P "由于任何归纳地定义的函数都完全由它在构造子上的行为所决定, "
      "我们同样可以通过模式匹配来给出这样的归纳定义. "
      "因此, 对每个归纳类型, 我们也将规定如何通过模式匹配给出定义.")
   (H3. "单位类型" #:id "sec-4.2")
   (P "归纳类型的一个直接的例子是" (Em "单位类型") ", 它只有一个构造子. "
      "它的归纳原理类似于自然数上的归纳中仅仅基础情形的部分.")
   ((Definition #:id "e-4.2.1")
    "我们把" (B "单位类型") "定义为一个类型" $unit ", 它配备了一个项"
    (MB (Ty $star $unit) ",")
    "并满足如下归纳原理: 对于以" (Ty $x $unit)
    "为指标的任意类型族" (app $P $x) ", 都有一个函数"
    (MB (Ty $ind_1 (&-> (app $P $star) (Pi (Ty $x $unit) (app $P $x)))))
    "使得计算规则"
    (MB (&jeq (appl $ind_1 $p $star) $p))
    "成立. 或者, 用" (Ty $p (app $P $star)) "通过归纳对依赖函数"
    (Ty $f (Pi (Ty $x $unit) (app $P $x))) "所作的定义可以通过模式匹配给出为"
    (MB (&:= (app $f $star) $p) "."))
   (P "归纳原理的一个特殊情形出现在" $P "实际上并不依赖于" $unit
      "的时候. 如果给定一个类型" $A ", 那么我们可以先弱化它, 得到" $unit
      "上取值为" $A "的常值族. 然后单位类型的归纳原理提供了一个函数"
      (MB (Ty $ind_1 (&-> $A (@ (&-> $unit $A)))) ".")
      "换言之, 由单位类型的归纳原理, 我们对每个" (Ty $x $A) "得到一个函数"
      (Ty (&:= $pt_x (app $ind_1 $x)) (&-> $unit $A)) ".")
   (H3. "空类型" #:id "sec-4.3")
   (P "空类型是归纳类型的一个退化的例子. 它" (Em "不")
      "配备任何构造子, 因此也没有计算规则. 归纳原理仅仅断言任何类型族都有一个截面. "
      "换言之: 如果我们假设空类型有一个项, 那么我们就可以证明任何东西.")
   ((Definition #:id "e-4.3.1")
    "我们把" (B "空类型") "定义为满足如下归纳原理的类型" $emptyT
    ": 对于以" (Ty $x $emptyT) "为指标的任意类型族" (app $P $x) ", 都有一个项"
    (MB (Ty $ind_0 (Pi (Ty $x $emptyT) (app $P $x))) "."))
   (P "对于任意类型" $A ", 我们有一个函数"
      (MB (Ty (&:= $ex-falso $ind_0) (&-> $emptyT $A)) ",")
      "这同样是归纳原理的一个特殊情形. 事实上, 要得到这个函数, 先弱化" $A
      ", 得到" $emptyT "上取值为" $A "的常值族, 然后归纳原理就给出所需的函数. 函数"
      $ex-falso "可以在推导出矛盾之后用来得出任何结论, 因为"
      (I "ex falso quodlibet") ". {译注: 拉丁语, 意为从谬误可推出任何事物.}")
   (P "我们还可以用空类型来定义类型上的否定运算.")
   ((Definition #:id "e-4.3.2")
    "对于任意类型" $A ", 我们定义" $A "的" (B "否定") "为"
    (MB (&:= (Not $A) (&-> $A $emptyT)) "."))
   (P "如果类型" $A "配备了一个类型为" (Not $A) "的元素, 我们也说" $A
      "是" (B "空的") ". 因此, 我们也定义"
      (MB (&:= (app $is-empty $A) (&-> $A $emptyT)) "."))
   ((Remark #:id "e-4.3.3")
    "由于" (Not $A) "是从" $A "到" $emptyT "的函数的类型, " (Not $A)
    "的证明是这样给出的: 假设" $A "成立, 然后构造空类型的一个元素. 换言之, 我们通过假设"
    $A "并推导出矛盾来证明" (Not $A) ". 这种证明技术被称为" (B "否定的证明") "."
    (Br)
    "否定的证明不应与反证法的证明相混淆. "
    "尽管否定的证明中也要推导出矛盾, 但在逻辑中, 命题" $P
    "的" (B "反证法证明") "是这样一种论证: 在证明了" (Not $P) "推出矛盾之后, 我们得出结论"
    $P "成立. 换言之, 反证法的证明使用了逻辑步骤" (&=> (NN $P) $P)
    ", 这一步骤也被称为" (B "双重否定消去") "."
    (Br)
    "然而, 在类型论中, 请注意类型" (NN $A) "是函数"
    (MB (&-> (@ (&-> $A $emptyT)) $emptyT))
    "的类型. 这个类型与类型" $A "本身大不相同, 而且根据类型论中给定的规则, "
    "除非对类型" $A "知道得更多, 否则不可能构造出一个函数" (&-> (NN $A) $A)
    ". 换言之, 在用反证法证明" $A "中存在一个元素之前, 必须先构造一个函数"
    (&-> (NN $A) $A) ", 而这究竟是否可能取决于具体的类型" $A ". 在"
    (ExRef "4.3" "(d)") "中, 我们将看到一种确实可以构造出函数" (&-> (NN $A) $A)
    "的情形. 不过在实践中, 我们很少会用到双重否定消去.")
   (P "在下面的命题中, 我们说明如何使用否定的类型论定义.")
   ((Proposition #:id "e-4.3.4")
    "对于任意两个类型" $P "和" $Q ", 都有一个函数"
    (MB (&-> (@ (&-> $P $Q)) (@ (&-> (Not $Q) (Not $P)))) "."))
   ((proof)
    "所需的函数通过" $lambda "-抽象来定义, 所以我们从假设有一个函数"
    (Ty $f (&-> $P $Q)) "开始. 然后我们必须构造一个函数" (&-> (Not $Q) (Not $P))
    ", 它同样通过" $lambda "-抽象来构造. 我们假设有" (Ty $q~ (Not $Q))
    ". 由" (Not $Q) "的定义, 我们看到" $q~ "是一个函数" (&-> $Q $emptyT)
    ". 现在我们必须构造一个类型为" (Not $P) "的项, 它是函数" (&-> $P $emptyT)
    "的类型. 我们再应用一次" $lambda "-抽象, 于是假设" (Ty $p $P) ". 现在我们有"
    (MB (Lines (Ty $f (&-> $P $Q))
               (Ty $q~ (&-> $Q $emptyT))
               (Ty $p $P)))
    "而我们的目标是构造空类型的一个项."
    (Br)
    "由于我们有" (Ty $f (&-> $P $Q)) "和" (Ty $p $P) ", 我们得到"
    (Ty (app $f $p) $Q) ". 此外, 我们有" (Ty $q~ (&-> $Q $emptyT)) ", 所以我们得到"
    (Ty (app $q~ (app $f $p)) $emptyT) ". 证明到此就完成了. 我们构造出的函数是"
    (MB (Ty (Lam $f (Lam $q~ (Lam $p (app $q~ (app $f $p)))))
            (&-> (@ (&-> $P $Q)) (@ (&-> (Not $Q) (Not $P))))) "."))
   (P "我们把构造相应的自然演绎树留给读者, 这棵树形式地构造出一个函数"
      (MB (&-> (@ (&-> $P $Q)) (@ (&-> (Not $Q) (Not $P)))) "."))
   (H3. "余积" #:id "sec-4.4")
   ((Definition #:id "e-4.4.1")
    "令" $A "和" $B "为类型. 我们把" (B "余积") (&+ $A $B) "定义为配备了"
    (MB (Typs (list $inl (&-> $A (&+ $A $B)))
              (list $inr (&-> $B (&+ $A $B)))))
    "的类型, 它满足如下归纳原理: 对于以" (Ty $x (&+ $A $B))
    "为指标的任意类型族" (app $P $x) ", 都有一个项"
    (MB (Ty $ind_+ (&-> (pare (Pi (Ty $x $A) (app $P (app $inl $x))))
                        (pare (&-> (pare (Pi (Ty $y $B) (app $P (app $inr $y))))
                                   (Pi (Ty $z (&+ $A $B)) (app $P $z)))))))
    "使得计算规则"
    (MB (Eqs (list (appl $ind_+ $f $g (app $inl $x)) (app $f $x))
             (list (appl $ind_+ $f $g (app $inr $y)) (app $g $y))))
    "成立. 或者, 用" (Ty $f (Pi (Ty $x $A) (app $P (app $inl $x)))) "和"
    (Ty $g (Pi (Ty $y $B) (app $P (app $inr $y))))
    "通过归纳对依赖函数" (Ty $h (Pi (Ty $x (&+ $A $B)) (app $P $x)))
    "所作的定义可以通过模式匹配给出为"
    (MB (DefTab (list (app $h (app $inl $x)) (app $f $x))
              (list (app $h (app $inr $y)) (app $g $y))))
    "有时我们把函数" (appl $ind_+ $f $g) "写成" (bra0 (&cm $f $g))
    ". 两个类型的余积有时也被称为" (B "无交并") ".")
   (P "由余积的归纳原理, 对任意类型" $X ", 我们得到一个函数"
      (MB (Ty $ind_+ (&-> (@ (&-> $A $X))
                          (@ (&-> (@ (&-> $B $X)) (@ (&-> (&+ $A $B) $X)))))))
      "注意, 余积的归纳原理的这个特殊情形与一阶逻辑中析取的消去规则非常相似: 如果"
      $P ", " $P^ "和" $Q "是命题, 那么我们有"
      (MB (&-> (@ (&-> $P $Q)) (@ (&-> (@ (&-> $P^ $Q)) (@ (&-> (&disj $P $P^) $Q))))) ".")
      "事实上, 我们可以把" (Em "命题看作类型")
      ", 并把项看作它们的构造性证明. 在类型论的这种解释下, 余积确实就是析取.")
   ((Remark #:id "e-4.4.2")
    "余积的归纳原理的一个简单应用, 为每个" (Ty $f (&-> $A $A^)) "和"
    (Ty $g (&-> $B $B^)) "给出一个映射"
    (MB (Ty (&+ $f $g) (&-> (&+ $A $B) (&+ $A^ $B^))) ".")
    "事实上, 映射" (&+ $f $g) "定义为"
    (MB (DefTab (list (app (@ (&+ $f $g)) (app $inl $x)) (app $inl (app $f $x)))
              (list (app (@ (&+ $f $g)) (app $inr $y)) (app $inr (app $g $y))))))
   ((Proposition #:id "e-4.4.3")
    "考虑两个类型" $A "和" $B ", 并假设" $B "是空的. 那么有一个函数"
    (MB (&-> (@ (&+ $A $B)) $A) "."))
   ((Remark #:id "e-4.4.4")
    "换言之, 对于任意两个类型" $A "和" $B ", 都有一个函数"
    (MB (&-> (app $is-empty $B) (@ (&-> (@ (&+ $A $B)) $A))) ".")
    "类似地, 对于任意两个类型" $A "和" $B ", 都有一个函数"
    (MB (&-> (app $is-empty $A) (@ (&-> (@ (&+ $A $B)) $B))) "."))
   ((proof)
    "我们将用余积" (&+ $A $B) "的归纳原理构造函数" (&-> (@ (&+ $A $B)) $A)
    ". 因此, 我们必须构造两个函数:"
    (MB (Typs (list $f (&-> $A $A))
              (list $g (&-> $B $A))))
    "函数" $f "简单地定义为恒等函数" (Ty $id (&-> $A $A))
    ". 回忆一下, 我们已经假设了" $B "是空的, 所以我们有一个函数"
    (Ty $b~ (&-> $B $emptyT)) ". 此外, 我们总是有函数"
    (Ty $ex-falso (&-> $emptyT $A)) ". 因此, 我们可以定义"
    (&:= $g (&circ $ex-falso $b~)) "来完成证明.")
   (H3. "整数的类型" #:id "sec-4.5")
   (P "整数的集合通常定义为集合" (&c* $NN $NN) "的商, 所用的等价关系为"
      (MB (&:= (@ (&htpy (tu0 $n $m) (tu0 $n^ $m^)))
               (@ (&= (&+ $n $m^) (&+ $n^ $m)))) ".")
      "我们还没有引入用来考虑identification的类型" (&= (&+ $n $m^) (&+ $n^ $m))
      "的相等类型, 但更重要的是, Martin-Löf的依赖类型论中没有商类型. "
      "我们要到" (Ref "ch-18") "才会讨论商类型, 那时我们已经假定了泛等公理和命题截断, "
      "因为我们将用泛等公理和命题截断来定义商类型并推导出它们的基本性质. "
      "尽管如此, 整数的类型在没有集合商的依赖类型论中也是可定义的, "
      "只是我们不得不满足于一个更朴素的, 用余积定义的整数版本.")
   ((Definition #:id "e-4.5.1")
    "我们把" (B "整数") "定义为类型" (&:= $ZZ (&+ $NN (@ (&+ $unit $NN))))
    ". 整数的类型配备了正整数和负整数的包含函数"
    (MB (Tab "left left"
             (list (&:= $in-pos (&circ $inr $inr)) (: $: (&-> $NN $ZZ)))
             (list (&:= $in-neg $inl) (: $: (&-> $NN $ZZ)))))
    "以及常量"
    (MB (DefTab (list $-1_Z (app $in-neg $0))
              (list $0_ZZ (app $inr (app $inl $star)))
              (list $1_ZZ (app $in-pos $0)))))
   (P "把整数定义为余积" (&+ $NN (@ (&+ $unit $NN))) "可以图示如下:"
      (CD 300 170
          `((one . ,(N 140 20 $unit))
            (n1 . ,(N 230 20 $NN))
            (n2 . ,(N 70 85 $NN))
            (onen . ,(N 180 85 (&+ $unit $NN) #:w 50))
            (z . ,(N 120 150 $ZZ)))
          (E 'one 'onen #f)
          (E 'n1 'onen #f)
          (E 'n2 'z #f)
          (E 'onen 'z #f)))
   ((Remark #:id "e-4.5.2")
    "整数的类型完全是由归纳类型搭建起来的. 因此, 可以推导出一个专门为类型" $ZZ
    "量身定做的归纳原理, 它可以用来定义" $ZZ "上的基本运算, 例如后继映射, 加法和乘法. "
    "这个归纳原理断言, 对于" $ZZ "上的任意类型族" $P ", 我们可以递归地定义一个依赖函数"
    (Ty $f (Pi (Ty $k $ZZ) (app $P $k))) ":"
    (MB (DefTab (list (app $f $-1_Z) $p_-1)
              (list (app $f (app $in-neg (Sn $n))) (appl $p_-S $n (app $f (app $in-neg $n))))
              (list (app $f $0_ZZ) $p_0)
              (list (app $f $1_ZZ) $p_1)
              (list (app $f (app $in-pos (Sn $n))) (appl $p_S $n (app $f (app $in-pos $n))))))
    "其中" (&cm $p_-1 $p_-S $p_0 $p_1) "和" $p_S "的类型分别是"
    (MB (Typs (list $p_-1 (app $P $-1_Z))
              (list $p_-S (Pi (Ty $n $NN) (&-> (app $P (app $in-neg $n))
                                               (app $P (app $in-neg (Sn $n))))))
              (list $p_0 (app $P $0_ZZ))
              (list $p_1 (app $P $1_ZZ))
              (list $p_S (Pi (Ty $n $NN) (&-> (app $P (app $in-pos $n))
                                              (app $P (app $in-pos (Sn $n)))))))))
   ((Definition #:id "e-4.5.3")
    "我们用" (Ref "e-4.5.2") "的归纳原理定义整数上的" (B "后继函数")
    (Ty $succ_Z (&-> $ZZ $ZZ)) ", 取"
    (MB (DefTab (list (app $succ_Z $-1_Z) $0_ZZ)
              (list (app $succ_Z (app $in-neg (Sn $n))) (app $in-neg $n))
              (list (app $succ_Z $0_ZZ) $1_ZZ)
              (list (app $succ_Z $1_ZZ) (app $in-pos $1_NN))
              (list (app $succ_Z (app $in-pos (Sn $n))) (app $in-pos (Sn (Sn $n)))))))
   (H3. "依赖对类型" #:id "sec-4.6")
   (P "给定" $A "上的一个类型族" $B ", 我们可以考虑由项构成的对" (tu0 $a $b)
      ", 其中" (Ty $a $A) "且" (Ty $b (app $B $a)) ". 注意" $b
      "的类型依赖于对中的第一个项. 因此我们把这样的对称为" (B "依赖对")
      ". 这种依赖对的类型是由依赖对生成的归纳类型.")
   ((Definition #:id "e-4.6.1")
    "考虑" $A "上的一个类型族" $B ". " (B "依赖对类型") " (或" (B (Span Σ "-类型"))
    ") 定义为归纳类型" $SigmaAB ", 它配备了一个" (B "配对函数")
    (MB (Ty $pair (Pi (Ty $x $A) (pare (&-> (app $B $x) (Sigma (Ty $y $A) (app $B $y)))))) ".")
    $SigmaAB "的归纳原理断言, 对于以"
    (Ty $p $SigmaAB) "为指标的任意类型族" (app $P $p) ", 都有一个函数"
    (MB (Ty $ind_S (&-> (pare (Pi (Ty $x $A) (Pi (Ty $y (app $B $x)) (app $P (appl $pair $x $y)))))
                        (pare (Pi (Ty $z $SigmaAB) (app $P $z))))))
    "满足计算规则"
    (MB (&jeq (appl $ind_S $g (appl $pair $x $y)) (appl $g $x $y)) ".")
    "或者, 用一个函数" (Ty $g (Pi (Ty $x $A) (Pi (Ty $y (app $B $x)) (app $P (tu0 $x $y)))))
    "通过归纳对依赖函数" (Ty $f (Pi (Ty $z $SigmaAB) (app $P $z)))
    "所作的定义可以通过模式匹配给出为"
    (MB (&:= (app $f (appl $pair $x $y)) (appl $g $x $y)) ".")
    "我们通常把" (appl $pair $x $y) "写成" (tu0 $x $y) ".")
   (P Σ "-类型的归纳原理可以用来定义投影函数.")
   ((Definition #:id "e-4.6.2")
    "考虑一个类型" $A "和" $A "上的一个类型族" $B "."
    (Enum "i"
          (Li (B "第一投影映射")
              (MB (Ty $pr_1 (&-> (pare $SigmaAB) $A)))
              "归纳地定义为"
              (MB (&:= (appl $pr_1 $x $y) $x) "."))
          (Li (B "第二投影映射") "是一个依赖函数"
              (MB (Ty $pr_2 (Pi (Ty $p $SigmaAB) (app $B (app $pr_1 $p)))) ",")
              "归纳地定义为"
              (MB (&:= (appl $pr_2 $x $y) $y) "."))))
   ((Remark #:id "e-4.6.3")
    "如果我们想通过" Σ "-归纳构造一个函数"
    (MB (Ty $f (Pi (Ty $z $SigmaAB) (app $P $z))) ",")
    "那么我们可以假设一个由" (Ty $x $A) "和" (Ty $y (app $B $x))
    "组成的对" (tu0 $x $y) ", 而我们的目标是构造一个类型为" (appl $P $x $y)
    "的元素. 因此, " Σ "-类型的归纳原理是" (B "curry化运算")
    "的逆, curry化是程序设计语言理论中一个熟悉的概念, 它由函数"
    (MB (Ty $ev-pair (&-> (pare (Pi (Ty $z $SigmaAB) (app $P $z)))
                          (pare (Pi (Ty $x $A) (Pi (Ty $y (app $B $x)) (appl $P $x $y)))))))
    "给出, 这个函数由" (&\|-> $f (Lam $x (Lam $y (appl $f $x $y))))
    "给出. 因此, 归纳原理" $ind_S "也被称为" (B "反curry化运算") ".")
   (P Σ "-类型的一个常见的特殊情形出现在" $B "是" $A "上的常值族的时候, 即" $B
      "只是一个用" $A "弱化过的类型的时候. 在这种情形下, 类型"
      (Sigma (Ty $x $A) $B) "是由" (Ty $x $A) "和" (Ty $y $B) "组成的"
      (Em "普通") "对" (tu0 $x $y) "的类型, 其中" $y "的类型不依赖于" $x
      ". 由" (Ty $x $A) "和" (Ty $y $B) "组成的普通对" (tu0 $x $y) "的类型当然就是"
      $A "和" $B "的" (Em "积") ". 所以我们看到, 积类型作为" Σ
      "-类型的特殊情形出现, 就像函数类型被定义为" Π "-类型的特殊情形一样.")
   ((Definition #:id "e-4.6.4")
    "考虑两个类型" $A "和" $B ". 我们把" $A "和" $B "的" (B "(笛卡尔)积")
    (&c* $A $B) "定义为"
    (MB (&:= (&c* $A $B) (Sigma (Ty $x $A) $B)) "."))
   ((Remark #:id "e-4.6.5")
    "由于" (&c* $A $B) "被定义为一个" Σ "-类型, 笛卡尔积也满足" Σ
    "-类型的归纳原理. 在这个特殊情形中, " (&c* $A $B) "的归纳原理断言, 对于"
    (&c* $A $B) "上的任意类型族" $P ", 都有一个函数"
    (MB (Ty $ind_x (&-> (pare (Pi (Ty $x $A) (Pi (Ty $y $B) (appl $P $x $y))))
                        (pare (Pi (Ty $z (&c* $A $B)) (app $P $z))))))
    "它满足计算规则"
    (MB (&jeq (appl $ind_x $g (tu0 $x $y)) (appl $g $x $y)) ".")
    "投影映射的定义与" Σ "-类型的投影映射类似. 当我们把类型看作命题时, "
    (&c* $A $B) "被解释为" $A "和" $B "的合取.")
   (H3 "习题")
   ((Ex "4.1")
    (Enum "a"
          (Li "定义前驱函数" (Ty $pred_Z (&-> $ZZ $ZZ)) ".")
          (Li "定义群运算"
              (MB (Typs (list $add_Z (&-> $ZZ (@ (&-> $ZZ $ZZ))))
                        (list $neg_Z (&-> $ZZ $ZZ)))))
          (Li "定义乘法运算" (Ty $mul_Z (&-> $ZZ (@ (&-> $ZZ $ZZ)))) ".")))
   ((Ex "4.2")
    (B "布尔类型") "定义为一个归纳类型" $bool ", 它配备了"
    (MB (split16 (Ty $bfalse $bool) (Txt "和") (Ty $btrue $bool)) ".")
    "布尔类型的归纳原理断言, 对于以" (Ty $x $bool) "为指标的任意类型族"
    (app $P $x) ", 都有一个项"
    (MB (Ty $ind-bool (&-> (app $P $bfalse)
                           (pare (&-> (app $P $btrue) (Pi (Ty $x $bool) (app $P $x)))))))
    "使得计算规则"
    (MB (Eqs (list (appl $ind-bool $p_0 $p_1 $bfalse) $p_0)
             (list (appl $ind-bool $p_0 $p_1 $btrue) $p_1)))
    "成立."
    (Enum "a"
          (Li "构造" (B "布尔否定") "函数" (Ty $neg-bool (&-> $bool $bool)) ".")
          (Li "构造" (B "布尔合取") "运算"
              (Ty (&conj $blank $blank) (&-> $bool (@ (&-> $bool $bool)))) ".")
          (Li "构造" (B "布尔析取") "运算"
              (Ty (&disj $blank $blank) (&-> $bool (@ (&-> $bool $bool)))) ".")))
   ((Ex "4.3")
    "令" $P "和" $Q "为类型. 我们把" (B "双向蕴涵") "的类型"
    (&c* (@ (&-> $P $Q)) (@ (&-> $Q $P))) "写作" (&<-> $P $Q)
    ". 利用" (Not $P) "被定义为从" $P "到空类型的函数的类型" (&-> $P $emptyT)
    "这一事实, 给出本题中各个构造性重言式的类型论证明."
    (Enum "a"
          (Li "证明"
              (Enum "i"
                    (Li (Not (@ (&c* $P (Not $P)))))
                    (Li (Not (@ (&<-> $P (Not $P)))) ".")))
          (Li "构造" (B "双重否定单子") "的结构中的以下映射:"
              (Enum "i"
                    (Li (&-> $P (NN $P)))
                    (Li (&-> (@ (&-> $P $Q)) (@ (&-> (NN $P) (NN $Q)))))
                    (Li (&-> (@ (&-> $P (NN $Q))) (@ (&-> (NN $P) (NN $Q)))) ".")))
          (Li "证明以下经典定律的双重否定成立:"
              (Enum "i"
                    (Li (NN (@ (&-> (NN $P) $P))))
                    (Li (NN (@ (&-> (@ (&-> (@ (&-> $P $Q)) $P)) $P))))
                    (Li (NN (@ (&+ (@ (&-> $P $Q)) (@ (&-> $Q $P))))))
                    (Li (NN (@ (&+ $P (Not $P)))) ".")))
          (Li "证明"
              (Enum "i"
                    (Li (&-> (@ (&+ $P (Not $P))) (@ (&-> (NN $P) $P))))
                    (Li (&<-> (NN (@ (&-> $Q $P)))
                              (@ (&-> (@ (&+ $P (Not $P))) (@ (&-> $Q $P))))) ".")))
          (Li "证明以下重言式, 它们表明" (Not $P) ", " (&-> $P (NN $Q)) "和"
              (&c* (NN $P) (NN $Q)) "是" (B "双重否定稳定的") ":"
              (Enum "i"
                    (Li (&-> (Not (NN $P)) (Not $P)))
                    (Li (&-> (NN (@ (&-> $P (NN $Q)))) (@ (&-> $P (NN $Q)))))
                    (Li (&-> (NN (@ (&c* (@ (NN $P)) (@ (NN $Q)))))
                             (&c* (@ (NN $P)) (@ (NN $Q)))) ".")))
          (Li "证明"
              (Enum "i"
                    (Li (&<-> (NN (@ (&c* $P $Q))) (&c* (@ (NN $P)) (@ (NN $Q)))))
                    (Li (&<-> (NN (@ (&+ $P $Q))) (Not (@ (&c* (Not $P) (Not $Q))))))
                    (Li (&<-> (NN (@ (&-> $P $Q))) (@ (&-> (NN $P) (NN $Q)))) ".")))))
   ((Ex "4.4")
    "对于任意类型" $A ", 我们可以把" $A "的元素的列表的类型" (ListT $A)
    "定义为带有构造子"
    (MB (Typs (list $nil (ListT $A))
              (list $cons (&-> $A (@ (&-> (ListT $A) (ListT $A)))))))
    "的归纳类型."
    (Enum "a"
          (Li "写出" (ListT $A) "的归纳原理和计算规则.")
          (Li "令" $A "和" $B "为类型, 假设" (Ty $b $B) ", 并考虑一个二元运算"
              (Ty $mu (&-> $A (@ (&-> $B $B)))) ". 定义一个函数"
              (MB (Ty (app $fold-list $mu) (&-> (ListT $A) $B)))
              "它从" (&:= (appl $fold-list $mu $nil) $b) "开始迭代运算" $mu ".")
          (Li "对任意两个类型" $A "和" $B ", 定义运算"
              (MB (Ty $map-list (&-> (@ (&-> $A $B)) (@ (&-> (ListT $A) (ListT $B))))) "."))
          (Li "定义一个函数" (Ty $length-list (&-> (ListT $A) $NN)) ".")
          (Li "定义函数"
              (MB (Typs (list $sum-list (&-> (ListT $NN) $NN))
                        (list $product-list (&-> (ListT $NN) $NN))))
              "其中" $sum-list "把一个自然数列表中的所有元素相加, 而"
              $product-list "取它们的乘积.")
          (Li "定义一个函数"
              (MB (Ty $concat-list (&-> (ListT $A) (@ (&-> (ListT $A) (ListT $A))))))
              "它把" $A "的元素的任意两个列表连接起来.")
          (Li "定义一个函数"
              (MB (Ty $flatten-list (&-> (ListT (ListT $A)) (ListT $A))))
              "它把一个由" $A "的元素的列表构成的列表中的所有列表连接起来.")
          (Li "定义一个函数" (Ty $reverse-list (&-> (ListT $A) (ListT $A)))
              ", 它把任意列表中元素的次序反过来.")))
   ))
