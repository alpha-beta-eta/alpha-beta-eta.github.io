#lang racket
(provide introduction_to_logical_relations_p2)
(require SMathML "introduction_to_logical_relations_defs.rkt")
;local notation
(define (Strike . x*)
  (Menclose #:attr* '((notation "horizontalstrike") (mathcolor "red")) (apply : x*)))
(define (Red . x*)
  (Mstyle #:attr* '((mathcolor "red")) (apply : x*)))
(define (SetB x . row*)
  (curb (: x (Mo "|" #:attr* '((stretchy "true") (symmetric "true"))) (apply Lines row*))))
(define (Str s) (Tt (string-append "&quot;" s "&quot;")))
(define (DGE j) (VdDG Δ Γ j))
(define $tau^^ (ppr $tau))
(define $Gamma:pr (pr Γ))
(define (r1 x) (app $rho_1 x))
(define (r2 x) (app $rho_2 x))
(define (g1 x) (app $gamma_1 x))
(define (g2 x) (app $gamma_2 x))
(define (Close1 e) (r1 (g1 e)))
(define (Close2 e) (r2 (g2 e)))
(define $Fa:a.t (Fa $alpha $tau))
(define $a->a (&-> $alpha $alpha))
(define $a->bool (&-> $alpha $bool))
(define $Fa:a->a (Fa $alpha $a->a))
(define $Fa:a->bool (Fa $alpha $a->bool))
(define $t^/a (&/ $tau^ $alpha))
(define $t:t^/a (Sb $tau $t^/a))
(define $rho:a (ext $rho $alpha (tu0 $tau_1 $tau_2 $R)))
(define $r1t^ (r1 $tau^))
(define $r2t^ (r2 $tau^))
(define $rho:a^ (ext $rho $alpha (tu0 $r1t^ $r2t^ (VVr $tau^ $rho))))
(define $ttR (bra0 (&\|-> $alpha (tu0 $tau $tau $R))))
(define $ibR (bra0 (&\|-> $alpha (tu0 $Int $bool $R))))
(define (InRho . x*) (en0 (apply &cm x*)))
(define $LamA (LAM $alpha $e_1))
(define $1:int (Num 1))
(define $impl1 (Pair $1:int (Lam $x $Int (&= $x $0))))
(define $impl2 (Pair $true:tt (Lam $x $bool (Ap $not $x))))
(define $tau:ex (Ex $alpha (&c* $alpha (@ $a->bool))))
(define $ab (&c* $alpha (@ $a->bool)))
(define $e1:pack (Pack* $Int $impl1 $tau))
(define $e2:pack (Pack* $bool $impl2 $tau))
(define (Vx x t j) (VdDG $emp (&: x t) j))
(define (Ap2 f a) (Ap (@ f) a))
(define $sndp (Ap $snd:tt $p))
(define $fstp (Ap $fst:tt $p))
(define introduction_to_logical_relations_p2
  (list
   (H2. "全称类型和关系代换" #:id "universal")
   (P "在前面的章节中, 我们考虑了一元的性质, 即安全性和终止性, "
      "而现在我们把注意力转向关系性质, 特别是程序等价. "
      "一般来说, 我们使用逻辑关系而不是谓词来证明关系性质. "
      "程序等价是一种关系性质, 所以我们将需要一个逻辑关系.")
   (P "我们将考虑System F这个语言, 它是带有全称类型的STLC. "
      "全称类型使我们能够编写泛型函数. 例如, 假设我们有一个对整数列表进行排序的函数:"
      (MB (&: $sortint:tt (&-> (Ap $list $Int) (Ap $list $Int))))
      "这个函数接受一个整数列表并返回排好序的列表. 假设我们现在想要一个对字符串列表进行排序的函数"
      (Code "sortstring") ". 我们不必为此实现一个全新的排序函数, 而是可以从"
      (Code "sortint") "中把负责排序的泛型代码提取出来, 做成一个泛型函数. "
      "一个泛型排序函数的类型签名会是:"
      (MB (&: $sort:tt (Fa $alpha (&-> (&c* (@ (Ap $list $alpha)) (@ (&-> (&c* $alpha $alpha) $bool)))
                                       (Ap $list $alpha)))))
      "这个泛型排序函数接受一个类型, 一个该类型元素的列表, 以及一个比较给定类型的两个元素的比较函数"
      " {译注: 原文此处写作" (Q "compares to elements") ", 应为" (Q "compares two elements")
      "的笔误.}. 排序函数的结果是一个按照比较函数排好序的列表. 这个函数的一个应用的例子可以是"
      (MB (Ap (TAp $sort:tt $Int) (tu0 (Num 3) (Num 7) (Num 5)) $<:tt))
      "而用string类型实例化的sort, 如果给了它一个整数列表, 就不会是一个良类型的实例化."
      (MB (Ap (TAp $sort:tt $string) (Strike (tu0 (Num 3) (Num 7) (Num 5)))
              (Red (tu0 (Str "a") (Str "c") (Str "b"))) $string<:tt))
      "这里用列表" (tu0 (Num 3) (Num 7) (Num 5))
      "的应用不是良类型的, 但如果我们改用一个字符串列表, 那么它就能通过类型检查.")
   (P "我们希望用这样一种函数来扩展简单类型" $lambda "演算: 它们对类型进行抽象, 就像"
      $lambda "抽象" (Lam $x $tau $e) "对项进行抽象一样. 我们通过引入一个类型抽象来做到这一点:"
      (MB (LAM $alpha $e))
      "这个函数对类型" $alpha "进行抽象, 这使得" $e "可以依赖于" $alpha ".")
   (H3. "System F (带有全称类型的STLC)" #:id "system-f")
   (P "我们按如下方式扩展STLC, 得到System F:"
      (MB (Gram (list $tau $::= (Alt $..h $Fa:a.t))
                (list $e $::= (Alt $..h (LAM $alpha $e) (TAp $e $tau)))
                (list $v $::= (Alt $..h (LAM $alpha $e)))
                (list $E $::= (Alt $..h (TAp $E $tau)))))
      "新的求值规则:"
      (MB (Rl #f (&-> (TAp (@ (LAM $alpha $e)) $tau) (Sb $e (&/ $tau $alpha)))))
      "类型环境:"
      (MB (&::= Δ (Alt $emp Δα)))
      "类型环境由类型变量组成, 并且假定它们是互不相同的类型变量. 也就是说, 只有当"
      (&!in $alpha (Dom Δ)) "时, 环境" Δα "才是良构的"
      " {原注: 我们不给" $alpha "标注种类, 因为这个语言中只有一个种类.}. "
      "随着类型环境的加入, 我们把定型判断的形式更新如下"
      (MB (Vd (&cm Δ Γ) (&: $e $tau)))
      "现在我们需要良构类型的概念. 如果" $tau "相对于" Δ "是良构的, 那么我们写:"
      (MB (Vd Δ $tau))
      "我们这里不给出形式化的规则, 但它们相当于" (&sube (app $FTV $tau) Δ) ", 其中"
      (app $FTV $tau) "是" $tau "中自由类型变量的集合.")
   (P "我们进一步引入良构定型上下文的概念. 如果出现在" Γ
      "的值域中的所有类型都是良构的, 那么这个上下文就是良构的."
      (MB (Iff (Vd Δ Γ) (Fa (&in $x (Dom Γ)) (Vd Δ (app Γ $x)))))
      "对于任意的类型判断" (Vd (&cm Δ Γ) (&: $e $tau)) ", 我们有一个不变式: " $tau
      "在" Δ "中是良构的, 并且" Γ "在" Δ "中是良构的. 旧的定型系统修改为使用新形式的定型判断之后, "
      "看起来是这样的:")
   (Rules
    (split16
     (Rl (RLabel "T-False") (DGE (&: $false:tt $bool)))
     (Rl (RLabel "T-True") (DGE (&: $true:tt $bool))))
    (split16
     (Rl (RLabel "T-Var") (&= (app Γ $x) $tau) (DGE (&: $x $tau)))
     (Rl (RLabel "T-If")
         (DGE (&: $e $bool)) (DGE (&: $e_1 $tau)) (DGE (&: $e_2 $tau))
         (DGE (&: (IfE $e $e_1 $e_2) $tau))))
    (Rl (RLabel "T-Abs")
        (VdDG Δ (Ext Γ $x $tau_1) (&: $e $tau_2))
        (DGE (&: (Lam $x $tau_1 $e) (&-> $tau_1 $tau_2))))
    (Rl (RLabel "T-App")
        (DGE (&: $e_1 (&-> $tau_2 $tau))) (DGE (&: $e_2 $tau_2))
        (DGE (&: (Ap $e_1 $e_2) $tau))))
   (P "注意唯一改变的地方是在判断的环境中加入了" Δ
      ". 我们进一步用如下两条规则扩展定型规则, 以处理我们新的语言构造:"
      (Rules
       (split16
        (Rl (RLabel "T-TApp")
            (DGE (&: $e $Fa:a.t)) (Vd Δ $tau^)
            (DGE (&: (TAp $e $tau^) $t:t^/a)))
        (Rl (RLabel "T-TAbs")
            (VdDG Δα Γ (&: $e $tau))
            (DGE (&: (LAM $alpha $e) $Fa:a.t))))))
   (H3. "System F的性质: 免费定理" #:id "free-theorems")
   (P "在System F中, 某些类型揭示了具有该类型的函数的行为. 让我们考虑类型为"
      $Fa:a->a "的项. 回忆" (Ref "logical-relations")
      ", 它必须是恒等函数. 我们现在可以把这一点表述为一个定理:")
   ((Theorem* #:id "thm-free-id")
    "若以下各条均成立"
    (Ul (Li (Vd00 (&: $e $Fa:a->a)))
        (Li (Vd0 $tau))
        (Li (Vd00 (&: $v $tau))))
    "那么"
    (MB (&->* (Ap (TAp $e $tau) $v) $v)))
   (P "这是这个语言中的一个免费定理. " (Ref "logical-relations")
      "中的另一个免费定理是关于类型为" $Fa:a->bool
      "的表达式的. 所有具有这个类型的表达式都必须是常函数. 我们同样可以把这一点表述为一个定理:")
   ((Theorem* #:id "thm-free-const")
    "若以下各条均成立"
    (Ul (Li (Vd00 (&: $e $Fa:a->bool)))
        (Li (Vd0 $tau))
        (Li (Vd00 (&: $v_1 $tau)))
        (Li (Vd00 (&: $v_2 $tau))))
    "那么"
    (MB (&approx:ctx (Ap (TAp $e $tau) $v_1) (Ap (TAp $e $tau) $v_2))))
   (P "{原注: 我们还没有定义" $approx:ctx ". 目前只需知道, 它把行为上相同的程序视为相等.} "
      "我们甚至可以允许用不同的类型来实例化这个类型抽象:")
   ((Theorem* #:id "thm-free-const2")
    "若以下各条均成立"
    (Ul (Li (Vd00 (&: $e $Fa:a->bool)))
        (Li (Vd0 $tau_1))
        (Li (Vd0 $tau_2))
        (Li (Vd00 (&: $v_1 $tau_1)))
        (Li (Vd00 (&: $v_2 $tau_2))))
    "那么"
    (MB (&approx:ctx (Ap (TAp $e $tau_1) $v_1) (Ap (TAp $e $tau_2) $v_2))))
   (P "我们之所以得到这些免费定理, 是因为这些函数并不知道参数的类型, 这意味着它们没有办法检视参数. "
      "函数只能把它的参数当作一个未知的" (Q "团块")
      "来对待, 所以它别无选择, 只能每次都返回同一个值.")
   (P "现在的问题是: 我们如何证明这些免费定理? 后两个定理都在谈论程序等价, "
      "所以首选的证明技术是逻辑关系. 第一个定理没有提到程序等价, 但它同样可以用逻辑关系来证明.")
   (H3. "上下文等价" #:id "contextual-equivalence")
   (P "为了定义上下文等价, 我们首先定义程序上下文的概念. 程序上下文是一个恰好带有一个洞的完整程序:"
      (MB (Tab "right center left"
               (list $C $::= (Alt $hole (IfE $C $e $e) (IfE $e $C $e) (IfE $e $e $C)))
               (list $ $\| (Alt (Lam $x $tau $C) (Ap $C $e) (Ap $e $C) (LAM $alpha $C) (TAp $C $tau)))))
      "例如,"
      (MB (Lam $y $bool $hole))
      "是一个上下文, 其中的洞是" $lambda "抽象的体.")
   (P "我们需要上下文定型的概念. 为简单起见, 我们只针对简单类型" $lambda
      "演算引入它. 上下文定型写作:"
      (MB (Rl #f (Vd Γ (&: $e $tau)) (Vd $Gamma:pr (&: (Fill $C $e) $tau^))
              (&: $C (&==> (@ (Vd Γ $tau)) (@ (Vd $Gamma:pr $tau^))))))
      "这意味着对于任何在" Γ "下类型为" $tau "的表达式" $e ", 如果我们把它嵌入" $C
      ", 那么嵌入的结果在" $Gamma:pr "下的类型是" $tau^ ". 对于我们那个上下文的例子, 我们会有"
      (MB (&: (Lam $y $bool $hole)
              (&==> (@ (Vd (&: $y $bool) $bool)) (@ (Vd $emp (&-> $bool $bool))))))
      "因为这个上下文的洞可以用任何类型为" $bool "且其中自由出现变量" $y
      "的表达式来填充. 这样的一个表达式可以是" (IfE $y $false:tt $true:tt) ", 因为"
      (Vd (&: $y $bool) (&: (IfE $y $false:tt $true:tt) $bool))
      ". 当上下文中的洞用这样一个表达式填充后, 它就是封闭的, 并且具有类型" (&-> $bool $bool)
      ". 例如, 如果我们用上面的表达式填充这个例子上下文, 我们有"
      (MB (Vd $emp (&: (Lam $y $bool (IfE $y $false:tt $true:tt)) (&-> $bool $bool)))))
   (P "非形式地说, 我们希望上下文等价表达这样的意思: 两个表达式无论被填进什么程序上下文, "
      "都给出同样的结果. 换言之, 当没有程序上下文能够观察到两个表达式在行为上的任何差异时, "
      "这两个表达式就是上下文等价的. 由于这个原因, 上下文等价也被称为观察等价. "
      "洞必须用一个类型正确的项来填充, 所以我们用洞的类型来标注这个等价, "
      "这意味着两个上下文等价的表达式必须具有那个类型."
      (MB (Iff (DGE (&: (&approx:ctx $e_1 $e_2) $tau))
               (Fa (&: $C (&==> (@ (DGE $tau)) (@ (Vd00 $bool))))
                   (@ (&<==> (Dn (Fill $C $e_1) $v) (Dn (Fill $C $e_2) $v))))))
      "这个定义假定了" $e_1 "和" $e_2 "在指定的上下文下具有类型" $tau
      ". 注意从上下文定型我们得知, 用任何项填充后的" $C
      "都必须是封闭的, 这保证了它可以被求值. 此外, 我们要求填充后的上下文具有类型" $bool
      ". 如果我们允许填充后的上下文是函数类型的, 那么" (Fill $C $e_1) "和" (Fill $C $e_2)
      "所产生的两个函数就必须是等价的. 当然, 对于只是一个洞的那个程序上下文, 这也必须成立, "
      "因为我们需要判定" $e_1 "和" $e_2
      "的行为是否相同, 而这恰恰是我们试图用上下文等价来定义的东西"
      " {原注: 在非终止的语言中, 上下文等价的定义只提到终止性, 而不提产生的值是否相等. "
      "对于非终止的语言, 这是有道理的, 因为如果一个上下文能够区分两个表达式, "
      "那么很容易构造另一个上下文, 它在填入其中一个表达式时终止, 而在填入另一个时发散.}.")
   (P "上下文等价可以用来论证一个程序的正确性. 例如, 假设我们有一个栈的两种实现, "
      "一种用数组实现, 另一种用列表实现. 如果我们能证明这两种实现是上下文等价的, "
      "那么我们就可以在任何上下文中使用任一种栈实现, 并得到同样的结果. "
      "特别是, 如果其中一种栈实现是高度优化过的, 那么我们会希望使用那种实现. "
      "然而, 这种高度优化的程序是否做了它们应该做的事, 并不总是清楚的. "
      "为了论证这一点, 我们可以实现一个栈的参考实现或者说规约实现, "
      "它比较慢, 但只要检视其实现, 就很容易看出它的行为像一个栈. "
      "高度优化的栈实现与规约实现之间的上下文等价的证明, 可以看作是" (Em "相对于")
      "规约的正确性证明.")
   (P "在下一部分中, 我们将引入一个逻辑关系, 使得"
      (MB (&==> (DGE (&: (&approx:LR $e_1 $e_2) $tau)) (DGE (&: (&approx:ctx $e_1 $e_2) $tau))))
      "也就是说, 我们希望证明逻辑关系相对于上下文等价是可靠的.")
   (P "如果我们能够证明上述可靠性, 那么我们就可以相对于" $approx:LR
      "陈述我们的免费定理, 并作为推论得到相对于" $approx:ctx
      "的结果. 事实上, 直接证明上下文等价是非常困难的, 因为证明必须考虑每一个可能的程序上下文. "
      "这样的证明会是通过归纳进行的, 但" $lambda "抽象的情形会非常困难.")
   (H3. "System F的一个逻辑关系" #:id "lr-system-f")
   (P "在本节中, 我们为System F构造逻辑关系, 以便证明" (Ref "free-theorems")
      "中的免费定理. 我们在定义一个关系, 所以值解释由序对组成. "
      "值关系中的所有序对都必须是封闭且良类型的:"
      (MB (&= (VV $tau) (setI (tu0 $v_1 $v_2)
                              (&conj (Vd00 (&: $v_1 $tau)) (Vd00 (&: $v_2 $tau)) $..h))))
      "为简洁起见, 在定义值关系的其余部分时, 我们让这一点保持隐含. 作为初次尝试, "
      "我们以在前面章节中构造逻辑谓词的同样方式, 天真地构造逻辑关系:"
      (MB (Tab "right center left"
               (list (VV $bool) $= (en0 (tu0 $true:tt $true:tt) (tu0 $false:tt $false:tt)))
               (list (VV (&-> $tau $tau^)) $=
                     (curb (Lines (: (tu0 (Lam $x $tau $e_1) (Lam $x $tau $e_2)) $\|)
                                  (Ind 4 (Fa (&in (tu0 $v_1 $v_2) (VV $tau))
                                             (&in (tu0 (Sb1 $e_1 $v_1 $x) (Sb1 $e_2 $v_2 $x))
                                                  (EE $tau^)))))))))
      "函数类型的值解释是基于逻辑关系的口号来定义的: " (Q "相关的输入得到相关的输出.")
      " 如果我们选择使用相等的输入而不是相关的输入, 那么我们的定义就会比必要的更加严格.")
   (P "在前面的章节中, 我们没有为类型变量定义值解释, 所以让我们试着在不定义那一部分的情况下继续推进.")
   (P "下一个类型是" $Fa:a.t ". 当我们定义值解释时, 我们考虑消去形式, 在这里就是类型应用 (参见"
      (Ref "categories") "中的指导原则). 在继续之前, 让我们重温" (Ref "thm-free-const2")
      ", 即" (Ref "free-theorems")
      "的最后一个免费定理. 在这个免费定理中, 有一些重要的地方需要注意. 首先, 我们希望能够把"
      Λ "项应用于不同的类型, 所以我们在值解释中将不得不挑选两个不同的类型. 此外, 在" $lambda
      "抽象的情形中, 我们挑选的是相关的值, 所以也许我们在这里也应该挑选相关的类型. "
      "然而, 我们并没有相关类型的概念, 而且这个定理也没有把两个类型关联起来, "
      "所以关联它们终究可能不是一个好主意. 记着这几点, 我们首次尝试构造" $Fa:a.t "的值解释:"
      (MB (&= (VV $Fa:a.t)
              (setI (tu0 (LAM $alpha $e_1) (LAM $alpha $e_2))
                    (Fa (&cm $tau_1 $tau_2)
                        (&in (tu0 (Sb $e_1 (&/ $tau_1 $alpha)) (Sb $e_2 (&/ $tau_2 $alpha)))
                             (EE (Sb $tau (&/ (Mi "?") $alpha))))))))
      "现在的问题是, 要在什么类型下关联这两个表达式. 我们需要用某个类型代换"
      (Mi "?") ", 但如果我们使用" $tau_1 "或" $tau_2
      "中的任何一个, 那么对于两个表达式中的一个, 良类型性的要求就会被破坏. "
      "解决办法是对每个类型变量都记下我们本想代换进去的两个类型, 即" $tau_1 "和" $tau_2
      ". 这意味着我们让" $alpha "在" $tau
      "中保持自由, 但我们可以用记下的类型来封闭它, 以满足逻辑关系的良类型性要求. "
      "为此, 我们引入一个" (Em "关系代换") ", 它为每个自由类型变量记下相关的类型:"
      (MB (&= $rho (en0 (&\|-> $alpha_1 (tu0 $tau_11 $tau_12)) $..h)))
      "我们通过在解释中传递关系代换来使其可用. 例如, 对于类型抽象, 我们有:"
      (MB (&= (VVr $Fa:a.t $rho)
              (setI (tu0 (LAM $alpha $e_1) (LAM $alpha $e_2))
                    (Fa (&cm $tau_1 $tau_2)
                        (&in (tu0 (Sb $e_1 (&/ $tau_1 $alpha)) (Sb $e_2 (&/ $tau_2 $alpha)))
                             (EEr $tau (ext $rho $alpha (tu0 $tau_1 $tau_2))))))))
      "注意这个定义现在是如何以" $rho "为参数的, 同时也注意" $rho "在被传给表达式解释之前, "
      "是如何用把" $alpha "映射到" $tau_1 "和" $tau_2 "来扩展的. 这意味着" $alpha "在" $tau
      "中是自由的, 这又意味着我们需要在值解释中解释类型变量:"
      (MB (&= (VVr $alpha $rho)
              (setI (tu0 $v_1 $v_2) (: (&= (app $rho $alpha) (tu0 $tau_1 $tau_2)) $..h))))
      "然而, 大问题是: 这些值应当怎样关联? 为了找到答案, 我们再次求助于" (Ref "thm-free-const2")
      ". 在这个定理中, 表达式" $e "在被应用于不同的类型和值时与它自身上下文相关. 也就是说, "
      (Ap (TAp $e $tau_1) $v_1) "与" (Ap (TAp $e $tau_2) $v_2) "上下文等价, 这意味着" $e
      "必须以相同的方式对待" $v_1 "和" $v_2 ". 这暗示着" $v_1 "和" $v_2 "应当以某种方式在类型"
      $alpha "下相关. 为了在值解释中做到这一点, 我们在类型抽象的解释中挑选一个关系" $R
      ". 关系" $R "关联类型为" $tau_1 "和" $tau_2
      "的值, 在免费定理的例子中, 这将使我们能够关联" $v_1 "和" $v_2 ". 关系的一个例子会是"
      (&= $R_ex (en0 (tu0 $1:int $true:tt)))
      ". 当我们解释一个类型变量" $alpha "时, 我们需要这样一个关系, 所以我们让" $R
      "成为关系代换的一部分. 例如, 如果我们为" $alpha "挑选了" $R_ex
      "并让它成为关系代换的一部分, 那么关系代换就会具有"
      (ext $rho $alpha (tu0 $Int $bool $R_ex)) "的形式, 其中" $rho
      "是之前的关系代换. 在类型变量的解释中, 我们只需在关系代换中查找" $R
      ", 并要求这些值在这个关系中相关. 记着这一点, 我们更新类型抽象的解释:"
      (MB (&= (VVr $Fa:a.t $rho)
              (SetB (tu0 (LAM $alpha $e_1) (LAM $alpha $e_2))
                    (: (Fa (&cm $tau_1 $tau_2 (&in $R (RelT $tau_1 $tau_2))) $))
                    (&in (tu0 (Sb $e_1 (&/ $tau_1 $alpha)) (Sb $e_2 (&/ $tau_2 $alpha)))
                         (EEr $tau $rho:a)))))
      "{译注: 原文这里的" (RelT $tau_1 $tau_2) "之后多了一个字母" $n ", 应为排版笔误.} "
      "现在关系代换也用" $R "来扩展了, 并且我们要求" $R "属于" (RelT $tau_1 $tau_2)
      ". 也就是说, " $tau_1 "和" $tau_2 "必须是封闭的类型"
      " {译注: 原文此处写作" (Q "closed values") ", 应为" (Q "closed types")
      "的笔误.}, 并且" $R "只关联良类型的封闭值."
      (MB (&= (RelT $tau_1 $tau_2)
              (SetB (&in $R (app $P:script (&c* $Val:it $Val:it)))
                    (&conj (Vd0 $tau_1) (Vd0 $tau_2) $)
                    (Fa (&in (tu0 $v_1 $v_2) $R) (&conj (Vd0 (&: $v_1 $tau_1)) (Vd0 (&: $v_2 $tau_2)))))))
      "对于" $R_ex ", 我们有" (&in $R_ex (RelT $Int $bool)) ", 因为" $Int "和" $bool
      "是封闭的类型, 而" $1:int "和" $true:tt "分别是类型为" $Int "和" $bool
      "的封闭值 {译注: 原文此处写作" (Q "of type int and true")
      ", 应为" (Q "of type int and bool") "的笔误.}. 在类型变量" $alpha
      "的解释中, 我们要求这对值在为那个类型变量挑选的关系中相关. 也就是说, 它们必须在我们解释"
      $Fa:a.t "时挑选的那个关系下相关:"
      (MB (&= (VVr $alpha $rho)
              (setI (tu0 $v_1 $v_2) (&conj (&= (app $rho $alpha) (tu0 $tau_1 $tau_2 $R))
                                           (&in (tu0 $v_1 $v_2) $R)))))
      "为方便起见, 我们引入如下记号: 给定"
      (MB (&= $rho (en0 (&\|-> $alpha_1 (tu0 $tau_11 $tau_12 $R_1))
                        (&\|-> $alpha_2 (tu0 $tau_21 $tau_22 $R_2)) $..h)))
      "定义如下的投影:"
      (MB (Tab "right center left"
               (list $rho_1 $= (en0 (&\|-> $alpha_1 $tau_11) (&\|-> $alpha_2 $tau_21) $..h))
               (list $rho_2 $= (en0 (&\|-> $alpha_1 $tau_12) (&\|-> $alpha_2 $tau_22) $..h))
               (list $rho_R $= (en0 (&\|-> $alpha_1 $R_1) (&\|-> $alpha_2 $R_2) $..h))))
      "注意现在" $rho_1 "和" $rho_2 "是类型代换, 所以我们写" (r1 $tau) "来表示把" $tau
      "中所有在这个代换中提到的类型变量都代换为相应的类型之后的结果. "
      "现在我们可以用一种更简洁的方式写出类型变量的值解释:"
      (MB (&= (VVr $alpha $rho) (app $rho_R $alpha))))
   (P "我们还需要把" $rho "加到值解释的其他部分中. 此外, 由于我们现在解释的是开放类型, "
      "我们要求关系中的值对在用关系代换封闭后的类型下是良类型的. 所以所有的值解释都具有如下形式"
      (MB (&= (VVr $tau $rho) (setI (tu0 $v_1 $v_2)
                                    (&conj (Vd00 (&: $v_1 (r1 $tau))) (Vd00 (&: $v_2 (r2 $tau))) $..h))))
      "我们还需要封闭函数中变量的类型标注, 所以我们的值解释最终成为:"
      (MB (Tab "right center left"
               (list (VVr $bool $rho) $= (en0 (tu0 $true:tt $true:tt) (tu0 $false:tt $false:tt)))
               (list (VVr (&-> $tau $tau^) $rho) $=
                     (curb (Lines (: (tu0 (Lam $x (r1 $tau) $e_1) (Lam $x (r2 $tau) $e_2)) $\|)
                                  (Ind 4 (Fa (&in (tu0 $v_1 $v_2) (VVr $tau $rho))
                                             (&in (tu0 (Sb1 $e_1 $v_1 $x) (Sb1 $e_2 $v_2 $x))
                                                  (EEr $tau^ $rho)))))))))
      "上面的难题解决之后, 其余的定义就相当直接了. 表达式解释定义如下:"
      (MB (&= (EEr $tau $rho)
              (SetB (tu0 $e_1 $e_2)
                    (&conj (Vd00 (&: $e_1 (r1 $tau))) (Vd00 (&: $e_2 (r2 $tau))) $)
                    (Ex (&cm $v_1 $v_2)
                        (&conj (&->* $e_1 $v_1) (&->* $e_2 $v_2) (&in (tu0 $v_1 $v_2) (VVr $tau $rho)))))))
      "在System F中, 环境扩展了一个类型上下文" Δ
      " {译注: 原文此处写作" Γ ", 从下文看应为" Δ ".}, 所以我们需要它的一个解释."
      (MB (Tab "right center left"
               (list (DD $emp) $= (en0 $empty))
               (list (DD Δα) $= (setI $rho:a (&conj (&in $rho (DD Δ)) (&in $R (RelT $tau_1 $tau_2)))))))
      "类型上下文的解释就是上下文中变量的关系代换. 我们还需要定型上下文" Γ
      "的一个解释, 就像我们在前面章节中所拥有的那样."
      (MB (Tab "right center left"
               (list (GGr $emp $rho) $= (en0 $empty))
               (list (GGr (Ext Γ $x $tau) $rho) $=
                     (setI (ext $gamma $x (tu0 $v_1 $v_2))
                           (&conj (&in $gamma (GGr Γ $rho)) (&in (tu0 $v_1 $v_2) (VVr $tau $rho)))))))
      "我们在" Γ "的解释中需要关系代换, 因为现在" $tau
      "可能含有自由类型变量. 我们为" $gamma "的投影引入一个方便的记号, 类似于我们为" $rho
      "所做的那样:"
      (MB (&= $gamma (en0 (&\|-> $x_1 (tu0 $v_11 $v_12)) (&\|-> $x_2 (tu0 $v_21 $v_22)) $..h)))
      "定义投影如下:"
      (MB (Tab "right center left"
               (list $gamma_1 $= (en0 (&\|-> $x_1 $v_11) (&\|-> $x_2 $v_21) $..h))
               (list $gamma_2 $= (en0 (&\|-> $x_1 $v_12) (&\|-> $x_2 $v_22) $..h)))))
   (P "我们现在准备好定义两个项何时是逻辑相关的了. 我们以与已经定义过的逻辑谓词类似的方式来定义它. "
      "首先我们挑选" $rho "和" $gamma
      "来封闭表达式, 然后我们要求封闭之后的表达式在所讨论的类型的表达式解释下相关"
      " {原注: 从现在起, 我们去掉逻辑相关的项的上标, 只写" $approx "}:"
      (MB (: (DGE (&: (&approx $e_1 $e_2) $tau)) $=def
             (: $lc (Lines (&conj (DGE (&: $e_1 $tau)) $)
                           (&conj (DGE (&: $e_2 $tau)) $)
                           (: $forall (&in $rho (DD Δ)) $cm (&in $gamma (GGr Γ $rho)) $.)
                           (Ind 1 (&in (tu0 (Close1 $e_1) (Close2 $e_2)) (EEr $tau $rho)))))))
      "定义了逻辑关系之后, 要证明的第一件事就是基本性质:")
   ((Theorem* #:id "thm-f-fp")
    (B "[基本性质]") " 若" (DGE (&: $e $tau)) ", 则" (DGE (&: (&approx $e $e) $tau)) ".")
   (P "这个定理也许看起来有点平淡, 但它实际上相当强. 在逻辑关系的定义中, " Δ "和" Γ
      "可以看作是从需要在表达式中被替换的占位符出发的映射. 当我们选择" $rho "和" $gamma
      "时, 我们可以挑选不同的类型和项放进表达式中, 这可以给出两个非常不同的程序.")
   (P "在一些表述中, 这也被称为参数性引理. 它甚至可能不使用我们这里所用的等价的简写记号来陈述.")
   (P "我们使用若干" (Em "相容性引理")
      "来证明这个定理. 每个相容性引理都对应于一条定型规则, 本质上证明了该定理的归纳证明中的一个情形.")
   (H3. "相容性引理" #:id "compatibility")
   (P "我们为每一条定型规则陈述一个相容性引理. 每个引理都对应于基本性质 (" (Ref "thm-f-fp")
      ") 的归纳证明中的一个情形, 所以这个定理将直接由相容性引理得出. "
      "我们把相容性引理陈述为规则, 以展示它们与定型规则之间的联系"
      " {译注: 原文在第1至3条中把上下文写作" (&sc Γ Δ) ", 与其余各处的" (&sc Δ Γ)
      "不一致, 这里统一为后者.}:"
      (MB (Tab #:attr* '((rowspacing "1.2em") (columnspacing "1.5em") (rowalign "bottom"))
               "right center"
               (list (Mtext "1.") (Rl #f (DGE (&: (&approx $true:tt $true:tt) $bool))))
               (list (Mtext "2.") (Rl #f (DGE (&: (&approx $false:tt $false:tt) $bool))))
               (list (Mtext "3.") (Rl #f (DGE (&: (&approx $x $x) (app Γ $x)))))
               (list (Mtext "4.") (Rl #f (DGE (&: (&approx $e_1 $e_2) (&-> $tau^ $tau)))
                                      (DGE (&: (&approx $e_1^ $e_2^) $tau^))
                                      (DGE (&: (&approx (Ap $e_1 $e_1^) (Ap $e_2 $e_2^)) $tau))))
               (list (Mtext "5.") (Rl #f (VdDG Δ (Ext Γ $x $tau) (&: (&approx $e_1 $e_2) $tau^))
                                      (DGE (&: (&approx (Lam $x $tau $e_1) (Lam $x $tau $e_2)) (&-> $tau $tau^)))))
               (list (Mtext "6.") (Rl #f (DGE (&: (&approx $e_1 $e_2) $Fa:a.t)) (Vd Δ $tau^)
                                      (DGE (&: (&approx (TAp $e_1 $tau^) (TAp $e_2 $tau^)) $t:t^/a)))))))
   (P "这里省略了" $if:tt "的规则. 此外请注意, 有些引理比我们实际需要的更一般. "
      "以表达式应用的相容性引理为例. 为了证明基本性质, 我们实际上只需要在等价的两边有相同的表达式. "
      "然而, 推广的版本也可以用来证明逻辑关系相对于上下文等价是可靠的.")
   (P "我们在这里证明类型应用的相容性引理, 其余的证明留给读者. "
      "为了证明类型应用的相容性引理, 我们将需要如下引理")
   ((Lemma* #:id "lem-compositionality")
    (B "[组合性]") " 若"
    (Ul (Li (Vd Δ $tau^))
        (Li (Vd Δα $tau))
        (Li (&in $rho (DD Δ)))
        (Li (&= $R (VVr $tau^ $rho))))
    "那么"
    (MB (&= (VVr $t:t^/a $rho) (VVr $tau (ext $rho $alpha (tu0 $r1t^ $r2t^ $R))))))
   (P "这个引理是说: 在" $tau "中句法地用某个类型代换" $alpha
      "然后再解释它, 与语义地用这个类型代换" $alpha "是一样的. 为了证明这个引理, 我们将需要证明"
      (&in (VVr $tau $rho) (RelT (r1 $tau) (r2 $tau)))
      ", 鉴于我们定义值解释的方式, 这相当容易.")
   ((proof)
    (B "(相容性, 第6条)")
    " {译注: 原文写作" (Q "Compatibility, Lemma 6")
    ", 指的是上面相容性引理列表中的第6条, 而非引理6.} "
    "我们想要证明的是"
    (MB (Rl #f (DGE (&: (&approx $e_1 $e_2) $Fa:a.t)) (Vd Δ $tau^)
            (DGE (&: (&approx (TAp $e_1 $tau^) (TAp $e_2 $tau^)) $t:t^/a))))
    "所以我们假设"
    (Ul (Li "(1) " (DGE (&: (&approx $e_1 $e_2) $Fa:a.t)))
        (Li "(2) " (Vd Δ $tau^)))
    "按照我们对逻辑关系的定义, 我们需要证明三件事:"
    (Ol #:attr* '((type "i"))
        (Li (DGE (&: (TAp $e_1 $tau^) $t:t^/a)))
        (Li (DGE (&: (TAp $e_2 $tau^) $t:t^/a)))
        (Li (Fa (&in $rho (DD Δ))
                (Fa (&in $gamma (GGr Γ $rho))
                    (&in (tu0 (Close1 (TAp $e_1 $tau^)) (Close2 (TAp $e_2 $tau^)))
                         (EEr $t:t^/a $rho))))))
    "前两条由 (1) 的良类型性部分连同 (2) 以及相应的定型规则得出. 所以只剩下要证明iii."
    (P "假设我们有" (&in $rho (DD Δ)) "和" (&in $gamma (GGr Γ $rho)) ". 那么我们需要证明:"
       (MB (&in (tu0 (Close1 (TAp $e_1 $tau^)) (Close2 (TAp $e_2 $tau^))) (EEr $t:t^/a $rho)))
       "由" $E:script "关系的定义, 我们需要证明这两个项分别走到两个相关的值. "
       "我们把这个目标记在心里, 把注意力转向 (1). 由定义, 它给我们:"
       (MB (Fa (&in $rho (DD Δ)) (Fa (&in $gamma (GGr Γ $rho))
                                     (&in (tu0 (Close1 $e_1) (Close2 $e_2)) (EEr $Fa:a.t $rho)))))
       "如果我们用我们的" $rho "和" $gamma "来实例化它, 那么我们得到"
       (MB (&in (tu0 (Close1 $e_1) (Close2 $e_2)) (EEr $Fa:a.t $rho)))
       "这意味着" $e_1 "和" $e_2 "求值到某个值" $v_1 "和" $v_2 ", 其中"
       (&in (tu0 $v_1 $v_2) (VVr $Fa:a.t $rho)) ". 这意味着" $v_1 "和" $v_2
       "必须具有类型" $Fa:a.t ". 由此我们知道" $v_1 "和" $v_2 "是类型抽象, 所以必定存在"
       $e_1^ "和" $e_2^ "使得" (&= $v_1 (LAM $alpha $e_1^)) "以及" (&= $v_2 (LAM $alpha $e_2^))
       ". 现在我们可以用两个类型和一个关系来实例化" (&in (tu0 $v_1 $v_2) (VVr $Fa:a.t $rho))
       ". 我们选择" $r1t^ "和" $r2t^ "作为实例化的两个类型, 选择" (VVr $tau^ $rho)
       "作为关系 {原注: 这里我们使用" (&in (VVr $tau $rho) (RelT (r1 $tau) (r2 $tau)))
       "来说明把值解释用作我们的关系是合理的.}. 这给我们"
       (MB (&in (tu0 (Sb $e_1^ (&/ $r1t^ $alpha)) (Sb $e_2^ (&/ $r2t^ $alpha)))
                (EEr $tau $rho:a^))))
    (P "为方便起见, 我们记" (&= $rho^ $rho:a^) ". 由" $E:script "关系的定义, 我们知道"
       (Sb $e_1^ (&/ $r1t^ $alpha)) "和" (Sb $e_2^ (&/ $r2t^ $alpha)) "分别求值到某个值"
       $v_1f "和" $v_2f ", 其中" (&in (tu0 $v_1f $v_2f) (VVr $tau $rho^))
       " {译注: 原文这里把类型写作" (r1 $tau) "和" (r2 $tau) ", 应为" $r1t^ "和" $r2t^ ".}.")
    (P "让我们退后一步, 看看我们都做了什么. 我们已经论证了如下的求值发生了"
       (MB (Tab "right left"
                (list (TAp (app $rho_i (app $gamma_i $e_i)) (app $rho_i $tau^))
                      (: $->* (TAp (@ (LAM $alpha $e_i^)) (app $rho_i $tau^))))
                (list $ (: $-> (Sb $e_i^ (&/ (app $rho_i $tau^) $alpha))))
                (list $ (: $->* $v_if))))
       "其中" (&= $i (&cm $1 $2)) ". 中间的那一步由类型应用归约所保证. "
       "其余的步骤由我们上面的证明所保证. 如果我们进一步注意到"
       (&equiv (app $rho_i (app $gamma_i (TAp $e_i $tau^))) (TAp (app $rho_i (app $gamma_i $e_i)) (app $rho_i $tau^)))
       ", 那么我们就证明了我们目标中的两个表达式确实求值到两个值, 并且它们是相关的. 更确切地说, 我们有:"
       (MB (&in (tu0 $v_1f $v_2f) (VVr $tau $rho^)))
       "但这并不完全是我们希望它们在其下相关的那个关系. 不过我们很幸运, 可以应用组合性引理 ("
       (Ref "lem-compositionality") ") 来得到"
       (MB (&in (tu0 $v_1f $v_2f) (VVr $t:t^/a $rho)))
       "这意味着它们在我们所需要的关系下相关."))
   (P "我们把作为参数性的推论而得出的定理称为免费定理. " (Ref "free-theorems")
      "中的定理就是免费定理的例子. 接下来我们将证明" (Ref "thm-free-id")
      ": 所有类型为" $Fa:a->a "的表达式都必须是恒等函数. 这个定理甚至说任何具有这个类型的函数都会终止. "
      "然而, 这是平凡的, 因为System F是一个终止的语言"
      " {原注: 关于这一点的更多内容, 见Benjamin Pierce的Types and Programming Languages [Pierce, 2002].}. "
      "在一个非终止的语言, 例如带有递归类型的System F中, 我们会陈述一个更弱的定理, "
      "其中表达式只需在终止时是恒等函数. 也就是说, 发散也是可以接受的行为.")
   ((proof)
    (B "(" (Ref "thm-free-id") ")") " 由基本性质以及" $e "的良类型性, 我们知道"
    (Vd $emp (&: (&approx $e $e) $Fa:a->a)) ". 由定义, 这给我们"
    (MB (Fa (&in $rho (DD Δ)) (Fa (&in $gamma (GGr Γ $rho))
                                  (&in (tu0 (Close1 $e) (Close2 $e)) (EEr $Fa:a->a $rho)))))
    "我们用一个空的" $rho "和一个空的" $gamma "来实例化它, 得到"
    (&in (tu0 $e $e) (EEr $Fa:a->a $empty)) ". 由" $E:script "的定义, 我们知道" $e
    "求值到某个值" $F "并且" (&in (tu0 $F $F) (VVr $Fa:a->a $empty)) ". 由于" $F
    "是一个类型为" $Fa:a->a "的值, 我们知道对于某个" $e_1 "有" (&= $F (LAM $alpha $e_1))
    ". 现在用类型" $tau "两次以及关系" (&= $R (en0 (tu0 $v $v))) " (注意: "
    (&in $R (RelT $tau $tau)) ") 来实例化" (&in (tu0 $F $F) (VVr $Fa:a->a $empty))
    ". 这给我们" (&in (tu0 (Sb $e_1 (&/ $tau $alpha)) (Sb $e_1 (&/ $tau $alpha))) (EEr $a->a $ttR)) "."
    (P "让我们从证明中稍作休息. 在很大程度上, 免费定理的证明只是定义的展开. "
       "然而, 为了让定义对得上, 正确地挑选关系" $R
       "是很重要的, 这使得它成为证明中一个重要的非平凡部分. 在这个证明中挑选关系之前, "
       "我们基于想要证明的定理挑选了两个类型. 在定理中, 我们用" $tau "实例化" $e ", 所以我们在证明中挑选了"
       $tau ". " $R "也是同样: 在定理中, " $v "是定义域为" $alpha
       "的函数的参数, 所以我们挑选了单元素关系" (en0 (tu0 $v $v))
       ". 挑选正确的关系需要一些功夫, 但定理的陈述可以指导这一决定. 最后, 如果你不确定该为"
       $R "挑选什么, 就试一试某个东西, 看看行不行得通. 如果行不通, 那么你可以简单地挑选一个新的关系, "
       "而你甚至可能已经学到了某些能指导你下一次挑选的东西. 休息结束.")
    (P "由" (&in (tu0 (Sb $e_1 (&/ $tau $alpha)) (Sb $e_1 (&/ $tau $alpha))) (EEr $a->a $ttR))
       ", 我们知道" (Sb $e_1 (&/ $tau $alpha)) "求值到某个值" $g "并且"
       (&in (tu0 $g $g) (VVr $a->a $ttR)) ". 由" $g "的类型, 我们知道它必须是一个" $lambda
       "抽象, 所以对于某个表达式" $e_2 "有" (&= $g (Lam $x $tau $e_2)) ". 现在用"
       (&in (tu0 $v $v) (VVr $alpha $ttR)) "实例化" (&in (tu0 $g $g) (VVr $a->a $ttR))
       ", 得到" (&in (tu0 (Sb1 $e_2 $v $x) (Sb1 $e_2 $v $x)) (EEr $alpha $ttR))
       ". 由此我们知道" (Sb1 $e_2 $v $x) "走到某个值" $v_f "并且"
       (&in (tu0 $v_f $v_f) (VVr $alpha $ttR)) ". 我们有" (&equiv (VVr $alpha $ttR) $R)
       ", 所以" (&in (tu0 $v_f $v_f) $R) ", 这意味着" (&= $v_f $v) ", 因为" (tu0 $v $v)
       "是" $R "中唯一的序对.")
    (P "现在让我们退后一步, 考虑我们在上面证明了什么."
       (MB (Tab "right left"
                (list (Ap (TAp $e $tau) $v) (: $->* (Ap (TAp $F $tau) $v)))
                (list $ (: $equiv (Ap (TAp (@ (LAM $alpha $e_1)) $tau) $v)))
                (list $ (: $-> (Ap (@ (Sb $e_1 (&/ $tau $alpha))) $v)))
                (list $ (: $->* (Ap $g $v)))
                (list $ (: $equiv (Ap (@ (Lam $x $tau $e_2)) $v)))
                (list $ (: $-> (Sb1 $e_2 $v $x)))
                (list $ (: $->* $v_f))
                (list $ (: $equiv $v))))
       "首先我们论证了" (TAp $e $tau) "走到某个" $F ", 并且" $F "是一个类型抽象"
       (LAM $alpha $e_1) ". 然后我们进行了类型应用, 得到" (Sb $e_1 (&/ $tau $alpha))
       ". 接着我们论证了这会走到某个形如" (Lam $x $tau $e_2) "的" $g ", 这进一步使我们能够做一次"
       $beta "归约, 得到" (Sb1 $e_2 $v $x) ". 然后我们论证了这会归约到" $v_f ", 而它与" $v
       "相同. 总而言之, 我们论证了" (&->* (Ap (TAp $e $tau) $v) $v) ", 这正是我们想要的结果."))
   (H3. "练习" #:id "ex-f")
   (Ol (Li "证明如下的免费定理:"))
   ((Theorem* #:id "thm-free-cps")
            "若" (Vd00 (&: $e (Fa $alpha (@ (&-> (@ (&-> $tau $alpha)) $alpha)))))
            "且" (Vd00 (&: $k (&-> $tau $tau_k))) ", 则"
            (MB (Vd00 (&: (&approx (Ap (TAp $e $tau_k) $k)
                                   (app $k (Ap (TAp $e $tau) (Lam $x $tau $x))))
                          $tau_k))))
   (P "这个定理是Philip Wadler [Wadler, 1989] 的Theorems For Free中一个定理的简化版本.")
   (H2. "存在类型" #:id "existential")
   (P "在本章中, 我们用存在类型来扩展STLC, 并展示如何为这个语言构造一个逻辑关系.")
   (P "存在类型令人联想到Java的接口. 它描述了某些功能, 但略去了实现. "
      "一个存在类型的实现必须提供该类型中所规定的函数和常量. "
      "这意味着同一个存在类型可以有许多不同的实现. 当一个存在类型被使用时, "
      "使用者在不知道实际实现的情况下, 与所暴露出来的常量和函数进行交互.")
   (P "以栈为例. 我们会期望一个栈具有如下的函数:"
      (Dl (Dt (Code "mk")) (Dd "创建一个新的栈.")
          (Dt (Code "push")) (Dd "把一个元素放到栈顶. 它接受一个栈和一个元素, 并返回结果栈.")
          (Dt (Code "pop")) (Dd "移除栈顶的元素. 它接受一个栈, 返回新的栈以及从中弹出的元素.")))
   (P "一个接口会定义上述签名, 然后你再去实现它"
      " {原注: 有一篇著名的论文, 是Mitchell和Plotkin [Mitchell and Plotkin, 1988] 在88年发表的"
      "Abstract Data Types Have Existential Type. 标题说明了一切.}. "
      "如果我们想为栈写一个接口, 它看起来会是这样的 (这只是提示性的, 所以使用的是非形式化的记号):"
      (MB (&= $stack (: $exists $alpha $.
                        (Tab "left"
                             (list (: $la0 (&: $mk:tt (&-> $unit $alpha)) $cm))
                             (list (: (&: $push:tt (&-> (&c* $alpha $Int) $alpha)) $cm))
                             (list (: (&: $pop:tt (&-> $alpha (&c* $alpha $Int))) $ra0))))))
      "其中" $alpha "是实际实现中所使用的栈的类型. 这意味着" (Code "mk")
      "是一个接受unit并返回一个栈的函数. " (Code "push") "函数接受一个栈和一个元素并返回一个栈. 最后, "
      (Code "pop") "函数接受一个栈, 返回一个栈和一个元素. " $stack "类型隐藏了所有的" $alpha
      " {译注: 原文此处漏了动词, 这里按文意补上" (Q "隐藏了") ".}, 这意味着客户看不到栈的实际类型, "
      "因而无法知道它实际上是怎样实现的.")
   (P "我们以与书写全称类型类似的方式, 形式化地书写存在类型:"
      (MB (Ex $alpha $tau))
      "这里的" $tau "与栈的例子中的记录相同. 接口只是一个类型, 所以现在我们需要定义如何实现一个存在类型的东西. "
      "如果我们要实现栈接口, 那么我们会实现一个应当被一起使用的函数的包. 它看起来可能是这样的 "
      "(同样只是提示性的):"
      (MB (: (Rm "pack") (Mspace #:attr* '((width "0.3em")))
             (Tab "left"
                  (list (: (Ap $array (bra0 $Int)) $cm))
                  (list (: $la0 (Lam $x (Mi "_") $..h) $cm))
                  (list (: (Ind 0.6 (Lam $x (Mi "_") $..h)) $cm))
                  (list (: (Ind 0.6 (Lam $x (Mi "_") $..h)) $ra0)))))
      "这里" (Ap $array (bra0 $Int)) "是我们想要用于具体实现的类型, 而函数的记录是使用"
      (Ap $array (bra0 $Int)) "来实现栈的具体实现.")
   (P "存在类型对客户隐藏了实现, 但这并不意味着它们都相同. 例如, 一个" $stack "实现可以用" $Int
      "作为" $alpha ". 在这种情形下, " (Code "mk") "可以返回0, " (Code "push") "会丢弃" $Int
      "参数, 而" (Code "pop") "只是返回由它的" $alpha "参数构成的一个序对, 在这里它是一个" $Int
      "参数. 这个实现显然不符合我们心目中的栈, 但它具有正确的类型. "
      "我们会期望所有符合栈的接口实现在观察上行为相同. 也就是说, 我们会期望它们是上下文等价的. "
      "我们希望使用一个逻辑关系来建立上下文等价.")
   (H3. "带有存在类型的STLC" #:id "stlc-exists")
   (P "加到语言中的句法是" (Code "pack") "和" (Code "unpack") ": 我们简要地介绍对句法和语义的扩充:"
      (MB (Gram (list $tau $::= (Alt $..h (Ex $alpha $tau)))
                (list $e $::= (Alt $..h (Pack $tau $e $alpha $tau) (Unpack $alpha $x $e $e)))
                (list $v $::= (Alt $..h (Pack $tau $v $alpha $tau)))
                (list $E $::= (Alt $..h (Pack $tau $E $alpha $tau) (Unpack $alpha $x $E $e)))))
      "新的包用" (Code "pack") "来构造, 这使它成为存在类型的引入形式. 一个包由一个" (Em "见证类型")
      "和存在类型的一个实现组成. 包用" (Code "unpack") "来打开, 这使得客户可以使用包中的组成部分. 这使"
      (Code "unpack") "成为消去形式. 这两个新构造之间的交互由如下的求值规则来表达:"
      (MB (Rl #f (&-> (Unpack $alpha $x (Pack $tau^ $v $alpha $tau) $e)
                      (Sb (Sb $e (&/ $tau^ $alpha)) (&/ $v $x)))))
      "定型判断的形式保持不变, 但我们加入如下两条规则:"
      (Rules
       (Rl #f (DGE (&: $e $t:t^/a)) (Vd Δ $tau^)
           (DGE (&: (Pack $tau^ $e $alpha $tau) (Ex $alpha $tau))))
       (Rl #f (DGE (&: $e_1 (Ex $alpha $tau))) (VdDG Δα (Ext Γ $x $tau) (&: $e_2 $tau_2)) (Vd Δ $tau_2)
           (DGE (&: (Unpack $alpha $x $e_1 $e_2) $tau_2)))))
   (P "直觉上, " (Code "pack") "的定型规则是说, 给定存在类型的一个实现, 当把见证类型代入"
      $alpha "时, 这个实现必须是良类型的. 它告诉我们代换进去的是什么类型. 在" (Code "unpack")
      "的定型规则中, 重要的是" $alpha "在" $tau_2 "中不自由出现, 这由" (Vd Δ $tau_2)
      "来保证. 这确保了包确实隐藏了见证类型. 见证类型可以用" (Code "unpack")
      "在一定的作用域内从包中取出. 如果" $alpha "可以从那个作用域中返回出去, "
      "那么它就会暴露给外部世界, 这就违背了隐藏它的目的. " (Code "unpack") "表达式取出" $e_1
      "的组成部分, 并把它们称为" $alpha "和" $x ". 这两个组成部分接着可以在" (Code "unpack")
      "表达式的体" $e_2 "中使用, 但使用时用的是" (Code "unpack") "给它们起的别名.")
   (H3. "例子" #:id "exists-example")
   (P "在本章的其余部分中, 我们将使用如下的例子: 取这个存在类型"
      (MB (&= $tau $tau:ex))
      "以及如下两个我们暂且声称具有类型" $tau "的表达式"
      (MB (Tab "right center left"
               (list $e_1 $= $e1:pack)
               (list $e_2 $= $e2:pack)))
      "其中" $Int "和" $bool "分别是" (Em "见证类型")
      ". 我们进一步声称这两个" $tau "的实现是等价的, 而我们在本文中的目标就是证明这一点.")
   (P "我们首先通过构造它们的类型推导树, 来验证这两个表达式确实是良类型的并且具有类型" $tau ":"
      (Rules
       (Rl #f
           (Rl #f
           (Rl #f (Vd00 (&: $1:int $Int)))
           (Rl #f
               (Rl #f
                   (Rl #f (Vx $x $Int (&: $x $Int)))
                   (Rl #f (Vx $x $Int (&: $0 $Int)))
                   (Vx $x $Int (&: (&= $x $0) $bool)))
               (Vd00 (&: (Lam $x $Int (&= $x $0)) (&-> $Int $bool))))
           (Vd00 (&: $impl1 (&c* $Int (@ (&-> $Int $bool))))))
           (Rl #f (Vd0 $Int))
           (Vd00 (&: $e1:pack $tau)))
       (Rl #f
           (Rl #f
           (Rl #f (Vd00 (&: $true:tt $bool)))
           (Rl #f
               (Rl #f
                   (Rl #f (Vx $x $bool (&: $x $bool)))
                   (Vx $x $bool (&: (Ap $not $x) $bool)))
               (Vd00 (&: (Lam $x $bool (Ap $not $x)) (&-> $bool $bool))))
           (Vd00 (&: $impl2 (&c* $bool (@ (&-> $bool $bool))))))
           (Rl #f (Vd0 $bool))
           (Vd00 (&: $e2:pack $tau)))))
   (P "要使用一个包, 客户必须先用" (Code "unpack") "打开它. 例如, 有人可能会尝试如下的" (Code "unpack") ":"
      (MB (Unpack $alpha $p $e_1 (Ap (@ $sndp) (Num 5))))
      "然而, 这样使用" (Code "unpack") "暴露了" $e_1 "的内部工作方式. 特别是, 它暴露了" $e_1
      "使用整数作为内部表示. 存在类型本应隐藏这一信息, 使实现不透明, 但在这里显然并非如此. 这个"
      (Code "unpack") "表达式甚至在句法上是良构的, 但它不是良类型的. " $e_1 "中的见证类型" $Int
      "在定型规则中并没有被" (Code "unpack") "所暴露. 这意味着" (Code "unpack")
      "的体应当以抽象的方式使用见证类型, 即它应当使用" $alpha ". 当我们为这个" (Code "unpack")
      "表达式定型时, " (@ $sndp) "接受一个类型为" $alpha
      "的参数; 但在上面的表达式中, 我们给了它某个类型为" $Int
      "的东西 (如果你看不出问题所在, 试着构造类型推导树). 这意味着我们只能提供" (@ $fstp)
      "作为参数, 即"
      (MB (Lines (: (Unpack $alpha $p $e_1 $))
                 (Ind 1 (Strike (Ap (@ $sndp) (Num 5))))
                 (Ind 1 (Ap (@ $sndp) (@ $fstp)))))
      "毫不意外, " $e_2 "也只能以完全相同的方式使用:"
      (MB (Lines (: (Unpack $alpha $p $e_2 $))
                 (Ind 1 (Ap (@ $sndp) (@ $fstp)))))
      "如果我们把" (@ $fstp) " (或者就此而言, " (@ $sndp) ") 作为" (Code "unpack")
      "的体返回, 也无法通过类型检查, 因为" (Code "unpack") "的体中不能有自由的" $alpha ".")
   (P "我们现在可以非形式地论证为什么" $e_1 "和" $e_2 "是观察等价的. 在两个表达式中, 都只有一个类型为"
      $alpha "的值. 在" $e_1 "中它是" $1:int ", 在" $e_2 "中它是" $true:tt
      ". 这意味着它们将是仅有的相关的值, 即我们将定义" (&= $R (en0 (tu0 $1:int $true:tt)))
      ". 正如我们非形式地论证过的, 它们是这两个函数能够接受的仅有的参数. "
      "这意味着我们可以很容易地找到它们可能返回的值: 在" $e_1 "中它是"
      (&-> (Ap (@ (Lam $x $Int (&= $x $0))) $1:int) $false:tt) ", 在" $e_2 "中它是"
      (&-> (Ap (@ (Lam $x $bool (Ap $not $x))) $true:tt) $false:tt)
      " {译注: 原文这两个" $lambda "抽象写作" (Q (: $lambda $x $: (&= $x $0) $. $)) "和"
      (Q (: $lambda $x $: (Ap $not $x) $. $)) ", 漏掉了参数的类型标注而把体放到了冒号之后, 这里按"
      $e_1 "和" $e_2 "的定义改正.}. 从包中暴露出来的唯一的值是" $false:tt
      ". 如果这一断言成立, 那么客户就不可能把这两个包彼此区分开来.")
   (H3. "逻辑关系" #:id "exists-lr")
   (P "为了形式地论证上一节中的" $e_1 "和" $e_2
      "是上下文等价的, 我们需要一个逻辑关系. 为此, 我们扩展之前的逻辑关系, 使它也解释"
      (Ex $alpha $tau) ". 我们所关联的值具有"
      (tu0 (Pack $tau_1 $v_1 $alpha $tau) (Pack $tau_2 $v_2 $alpha $tau))
      "的形式, 并且我们的第一直觉一如既往地应当是去看消去形式, 所以我们想要考虑"
      (Unpack $alpha $x (Pack $tau_i $v_i $alpha $tau) $e_i) ", 其中" (&= $i (&cm $1 $2))
      ". 现在, 关联两个体会很诱人, 但我们会遇到一个与全称类型类似的问题. 如果我们关联两个体, "
      "那么我们应该在什么类型下关联它们? 我们得到的类型可能比我们正在解释的类型更大, "
      "这给我们带来良基性的问题. 所以类比地, 我们不要求两个" (Code "unpack")
      "表达式有相关的体. 相反, 我们在某个关系下关联" $v_1 "和" $v_2 ":"
      (MB (&= (VVr (Ex $alpha $tau) $rho)
              (curb (Lines (: (tu0 (Pack* (r1 $tau_1) $v_1 (r1 (Ex $alpha $tau)))
                                   (Pack* (r2 $tau_2) $v_2 (r2 (Ex $alpha $tau))))
                              $\|)
                           (Ind 4 (: $exists (&in $R (RelT (r1 $tau_1) (r2 $tau_2))) $.
                                     (&in (tu0 $v_1 $v_2)
                                          (VVr $tau (ext $rho $alpha (tu0 (r1 $tau_1) (r2 $tau_2) $R)))))))))))
   (P "这个关系原来在某种程度上与全称类型的那个关系对偶. 我们不说"
      (: $forall (&cm $tau_1 $tau_2 $R)) ", 而说" (: $exists (&cm $tau_1 $tau_2 $R))
      ", 但由于我们直接从值中得到" $tau_1 "和" $tau_2
      ", 所以我们在定义中省略了它们. 我们还在" $tau "上关联这两个值, 并用我们为" $alpha
      "所拥有的类型扩展关系代换. 注意我们使用" $rho "来封闭我们所关联的两个值中的类型变量.")
   (P "有了对值解释的这一扩展, 我们就准备好证明" $e_1 "和" $e_2
      "是逻辑相关的了. 我们重用之前定义的逻辑等价的定义. 我们希望证明的是:")
   ((Theorem* #:id "thm-exists")
    (MB (Vd00 (&: (&approx $e_1 $e_2) $tau:ex))))
   ((proof)
    "在空环境下, 这相当于证明" (&in (tu0 $e_1 $e_2) (EEr $tau:ex $empty))
    ". 为了证明这一点, 我们需要确立" $e_1 "和" $e_2
    "求值到某个值, 并且这两个值在同样的类型和关系代换下相关. 表达式" $e_1 "和" $e_2 "是"
    (Code "pack") "表达式, 所以它们已经是值了. 换言之, 只需证明"
    (&in (tu0 $e_1 $e_2) (VVr $tau:ex $empty)) ". 我们现在需要挑选一个关系, 并证明这两个实现在"
    $ab "下相关, 即"
    (MB (&in (tu0 $impl1 $impl2) (VVr $ab $ibR)))
    "我们挑选" (&= $R (en0 (tu0 $1:int $true:tt)))
    "作为关系. 两个元组相关, 如果它们的分量相关"
    " {原注: 我们为逻辑谓词定义过这一点, 但没有为逻辑关系定义过.}. 换言之, 我们需要证明如下两点:"
    (Ol (Li (&in (tu0 $1:int $true:tt) (VVr $alpha $ibR)))
        (Li (&in (tu0 (Lam $x $Int (&= $x $0)) (Lam $x $bool (Ap $not $x))) (VVr $a->bool $ibR))))
    "{译注: 原文第1条的下标排印错乱, 写作" (Q (: $empty (bra0 (: $\|-> $alpha)) (tu0 $Int $bool $R)))
    ", 这里改为与第2条一致的" $ibR ".} "
    "第1条相当于证明" (&in (tu0 $1:int $true:tt) $R) ", 这是成立的. 为了证明2, 假设"
    (&in (tu0 $v_1 $v_2) (VVr $alpha $ibR)) ", 这与" (&in (tu0 $v_1 $v_2) $R) "相同. 由于我们对"
    $R "的选择, 我们有" (&= $v_1 $1:int) "以及" (&= $v_2 $true:tt) ". 现在我们需要证明"
    (&in (tu0 (&= $v_1 $0) (Ap $not $v_2)) (EEr $bool $ibR))
    ". 这意味着我们需要证明这两个表达式求值到在" $bool "下相关的两个值. " (&= $v_1 $0) "求值到"
    $false:tt ", 因为" $v_1 "是" $1:int ", 而" (Ap $not $v_2) "也求值到" $false:tt ", 因为"
    (&= $v_2 $true:tt) ". 剩下要证明" (&in (tu0 $false:tt $false:tt) (VVr $bool $ibR))
    ". 对于基本类型, 值解释关联相等的值, 所以这确实成立.")
   ))
