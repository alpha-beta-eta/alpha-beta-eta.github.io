#lang racket
(provide sts_p3)
(require "sts_defs.rkt")
;local notation
(define (L id . x*)
  (keyword-apply A '(#:attr*) `(((href ,(string-append "#" id)))) x*))
(define L:bind (L "e-44" "绑定"))
(define L:exp (L "e-45" "展开之下的封闭性"))
(define L:val (L "e-46" "值包含"))
(define L:mono (L "ex-41" "单调性"))
(define $A->B (&-> $A $B))
(define $muA (Mu $alpha $A))
(define $Amu (Subst $A $muA $alpha))
(define $lamxe (Lam $x $e))
(define $e1e2 (Ap $e_1 $e_2))
(define $list:t (Sf "list"))
(define $nil (Sf "nil"))
(define $cons (Sf "cons"))
(define $approx (Mo "&approx;"))
(define (RollT A E) (Ap (_ $roll:k A) E))
(define (UnrollT A E) (Ap (_ $unroll:k A) E))
(define $D->D (&-> $D $D))
(define $lam:k (Sf "lam"))
(define (LamD x e) (: (split2 $lam:k x) $. e))
(define $app:k (Sf "app"))
(define (AppD a b) (appl $app:k a b))
(define $Omega:n (Mi "&Omega;" #:attr* '((mathvariant "normal"))))
(define $cast (Sf "cast"))
(define $O:d (Sf "O"))
(define $AB (&cm $A $B))
(define $fixAB (_ $fix:k $AB))
(define $fixfxe (: (split2 $fixAB $f $x) $. $e))
(define $R_A (_ $R $A))
(define $U_A (_ $U $A))
(define $CVal (It "CVal"))
(define $not~> (Mo "&rarrw;&#x338;"))
(define $g^ (&prime $g))
(define $gamma^ (&prime $gamma))
(define $k^ (&prime $k))
(define $i^ (&prime $i))
(define $j_1 (_ $j $1))
(define $k-j (&- $k $j))
(define $k+j (&+ $k $j))
(define $j-1 (&- $j $1))
(define $j-2 (&- $j $2))
(define $i-1 (&- $i $1))
(define $k-j1 (&- $k $j_1))
(define $j-j1 (&- $j $j_1))
(define (&~>^ j a b) (: a (^ $~> j) b))
(define (kv k e) (tu0 k e))
(define (inV k v A) (&in (kv k v) (VVd A)))
(define (inE k e A) (&in (kv k e) (EEd A)))
(define (inG k g G) (&in (kv k g) (GGd G)))
(define (g e) (app $gamma e))
(define $da->t (@ (&cm $delta (&\|-> $alpha $tau))))
(define (Dy e A) (DTys Δ Γ e A))
(define (Dt e A) (DGTy Δ Γ e A))
(define $Gx:A (Upd Γ $x $A))
(define $Gxt (&cm Γ (&: $x $A)))
(define $Gfx (&cm Γ (&: $f $A->B) (&: $x $A)))
(define $mynil (Sf "mynil"))
(define $mycons (Sf "mycons"))
(define $mylistcase (Sf "mylistcase"))
(define $LIST (Rm "LIST"))
(define $MyList (Rm "MyList"))
(define $ggx (Lam $x (Ap $g^ $g^ $x)))
(define $gex (Ap $gamma (Subst $e $ggx $f)))
(define $Lgex (Lam $x $gex))
(define $letZ (Let $f (Lam $x (Ap $g $g $x)) $lamxe))
(define $dk (&cm $delta (inG $k $gamma Γ)))
(define sts_p3
  (list
   (H2. "递归类型" #:id "sec-3")
   (P "我们用递归类型来扩展我们的语言. 这些类型允许我们编码熟悉的递归数据结构, 以及用它们编程所需的递归函数. "
      "一个熟悉的例子是整数列表的类型:"
      (MB (: $list:t $approx (&+ $One (&c* $int $list:t))) ".")
      "{译注: 原文此处写作" (&+ $One (&c* $A $list:t)) ", 但既然所说的是整数列表, " $A "应为" $int ".} "
      "因为" $list:t "提及其自身, 所以它是一个递归类型. 我们在这里使用" $approx ", 是因为我们并不会将" $list:t
      (Em "定义") "为右侧. 然而, 它们将会是同构的.")
   (P "为了支持这样的类型, 我们引入一个新的类型构造子和两个见证递归类型与其" (Q "定义") "之间的同构的构造."
      (MB (Gram
           (list "类型" $AB (Alt $..h $muA))
           (list "源项" $E (Alt $..h (RollT $muA $E) (UnrollT $muA $E)))
           (list "运行时项" $e (Alt $..h (Roll $e) (Unroll $e)))
           (list "(运行时)值" $v (Alt $..h (Roll $v)))
           (list "求值上下文" $K (Alt $..h (Roll $K) (Unroll $K))))))
   (JHead "Church风格的定型" (Dt $E $A))
   (Rules
    $..h
    (Rule "roll" (Dt $E $Amu) (Dt (RollT $muA $E) $muA))
    (Rule "unroll" (Dt $E $muA) (Dt (UnrollT $muA $E) $Amu)))
   (JHead "Curry风格的定型" (Dt $e $A))
   (Rules
    $..h
    (Rule "roll" (Dt $e $Amu) (Dt (Roll $e) $muA))
    (Rule "unroll" (Dt $e $muA) (Dt (Unroll $e) $Amu)))
   (JHead "上下文操作语义" (&~>b $e_1 $e_2))
   (Rules
    $..h
    (Rule "unroll" (&~>b (Unroll (@ (Roll $v))) $v)))
   (P "注意, " $roll:k "和" $unroll:k "见证了" $muA "与" $Amu "之间的同构.")
   (P "有了这套机制, 我们现在就能够定义" $list:t "及其构造子如下."
      (MB (Defs
           (list $list:t $:= (Mu $alpha (&+ $One (&c* $int $alpha))))
           (list $ $approx (Subst (@ (&+ $One (&c* $int $alpha))) $list:t $alpha))
           (list $ $= (&+ $One (&c* $int $list:t)))
           (list $nil $:= (RollT $list:t (@ (Inj $1 $unit))))
           (list (appl $cons $h $t) $:= (RollT $list:t (@ (Inj $2 (Pair $h $t))))))))
   ((Exercise* #:id "ex-36") "证明列表的这个定义满足所期望的定型规则.")
   (P "有人可能会好奇, 为什么我们不将" $list:t "当作等价于其展开. 文献中有两种处理递归类型的方法."
      (Abc
       (Li (B "等价") "递归类型 (equi-recursive type)." (Br)
           "这种方法使得递归类型与其 (可能) 无限的展开的集合" (B "等价") ". 虽然这对于程序员而言可能更加方便, "
           "但是它也显著地使语言的元理论复杂化了. 原因在于, 为了应对无限的展开, 等价的概念必须是余归纳的.")
       (Li (B "同构") "递归类型 (iso-recursive type)." (Br)
           "这是我们在这里所采取的方法. 它使得递归类型与其展开" (B "同构")
           ". 虽然看起来它将折叠和展开的负担加给了程序员, 但是在实践中这可以被隐藏起来 (而且的确被隐藏起来了). "
           "它不会使元理论复杂化 (太多).")))
   ((Exercise* #:id "ex-37") "扩展类型安全性的证明 (即进展和保持) 以处理递归类型.")
   (H3. "无类型lambda演算" #:id "sec-3.1")
   (P "递归类型允许我们编码无类型" $lambda "演算. 这里的关键想法是, 与其将其想成" (Q "无类型 (untyped)")
      "的, 不如将其想成" (Q "单类型 (uni-typed)") "的. 我们将这个类型称为" $D " (代表"
      (Em "动态 (dynamic)") ").")
   (P "为了将宿主语言和要被编码的语言清晰地区分开来, 我们为抽象和应用引入新的记号. 这些构造应该满足以下的定型规则和归约规则."
      (Rules
       (Rule #f (GTy (&cm Γ (&: $x $D)) $e $D) (GTy Γ (LamD $x $e) $D))
       (Rule #f (GTy Γ $e_1 $D) (GTy Γ $e_2 $D) (GTy Γ (AppD $e_1 $e_2) $D))
       (Rule #f (&~> $e_2 $e_2^) (&~> (AppD $e_1 $e_2) (AppD $e_1 $e_2^)))
       (Rule #f (Ty $v_2 $D) (&~> $e_1 $e_1^) (&~> (AppD $e_1 $v_2) (AppD $e_1^ $v_2)))
       (Rule #f (&~>* (AppD (LamD $x $e) $v) (Subst $e $v $x)))))
   (P "从应用的定型规则来看, 显然我们将不得不以某种方式从" $D "转换到" $D->D ". 我们选择"
      (: $D $approx $D->D) ", 即"
      (MB (&:= $D (Mu $alpha (&-> $alpha $alpha))) ".")
      "有了这个, 其余的定义都是直接的."
      (MB (Defs
           (list (LamD $x $e) $:= (RollT $D (@ (LamT $x $D $e))))
           (list (AppD $e_1 $e_2) $:= (Ap (@ (Unroll $e_1)) $e_2))))
      "这些定义遵守以上所给出的定型规则. 剩下要证明归约规则也成立. 这里, 最有趣的情况是beta归约的情况."
      (MB (: (AppD (LamD $x $e) $v) $=
             (Ap (@ (Unroll (@ (Roll (@ $lamxe))))) $v) $~>
             (Ap (@ $lamxe) $v) $~> (Subst $e $v $x))))
   (P "现在我们可以证明我们带有递归类型的语言拥有一个良类型的发散项. 为此, 我们定义一个归约到其自身的项"
      $Omega:n "."
      (MB (Defs
           (list (&: $omega $D) $:=
                 (&= (LamD $x (AppD $x $x)) (Roll (@ (Lam $x (Ap (@ (Unroll $x)) $x))))))
           (list (&: $Omega:n $D) $:=
                 (: (AppD $omega $omega) $= (Ap (@ (Unroll $omega)) $omega) $~>
                    (Ap (@ (Lam $x (Ap (@ (Unroll $x)) $x))) $omega) $~>
                    (Ap (@ (Unroll $omega)) $omega) $= $Omega:n)))))
   ((Exercise* #:id "ex-38")
    (B "[继续roll下去] ") "使用课堂上所引入的" $roll:k "和" $unroll:k "原语来编码" (Em "有类型的")
    "不动点. 具体来说: 设给定了在" Δ "中良形式的类型" $A "和" $B "."
    (P "定义一个值形式" $fixfxe ", 其满足以下规则:"
       (Rules
        (Rule #f (DGTy Δ $Gfx $e $B) (Dt $fixfxe $A->B)))
       "{译注: 原文结论中的" $vdash "误作冒号.} "
       "并且 (当" $A ", " $B "封闭时)"
       (MB (&~>* (Ap (@ $fixfxe) $v) (Subst $e $fixfxe $f $v $x)) ".")))
   (H3. (Span "Girard的类型转换算子 (" (Q "J") ")") #:id "sec-3.2")
   (P "现在我们将证明, 我们可以通过其他的, 可能令人惊讶的手段来获得发散" -- "乃至编码一个不动点组合子. 我们假定一个类型转换算子" $cast "和一个默认值算子" $O:d
      ", 它们具有以下的类型和语义. (从技术上来说, 我们必须改变运行时项和基本归约规则, 使得其中带有类型. "
      "我们不会在这里详细写出这一改变.)"
      (Rules
       (&: $cast (∀ $alpha (∀ $beta (&-> $alpha $beta))))
       (&: $O:d (∀ $alpha $alpha))
       (Rule #f (&= $A $B) (&~> (Ap $cast (ang0 $A) (ang0 $B) $v) $v))
       (Rule #f (&!= $A $B) (&~> (Ap $cast (ang0 $A) (ang0 $B) $v) (TAp $O:d $B)))
       (&~> (TAp $O:d $int) $0:n)
       (&~> (TAp $O:d $A->B) (Lam $x (TAp $O:d $B)))
       (&~> (TAp $O:d (∀ $alpha $A)) (LAMT $alpha (TAp $O:d $A)))))
   (P "我们再次编码无类型" $lambda "演算. 这一次, 我们选取" (&:= $D (∀ $alpha (&-> $alpha $alpha)))
      ". 只需要对于类型" $D "模拟上一节的" $roll:k "和" $unroll:k "就足够了."
      (MB (Defs
           (list (_ $unroll:k $D) $:= (LamT $x $D (TAp $x $D)))
           (list (_ $roll:k $D) $:=
                 (LamT $f $D->D
                       (LAMT $alpha (Ap $cast (ang0 $D->D) (ang0 (&-> $alpha $alpha)) $f))))))
      "剩下要检查" (Unroll (@ (Roll $v))) "的归约规则."
      (MB (Defs
           (list (UnrollT $D (@ (RollT $D $v))) $~>
                 (UnrollT $D (@ (LAMT $alpha (Ap $cast (ang0 $D->D) (ang0 (&-> $alpha $alpha)) $v)))))
           (list $ $~>* (&~> (Ap $cast (ang0 $D->D) (ang0 $D->D) $v) $v)))))
   ((Exercise* #:id "ex-39")
    "使用Girard的类型转换算子来编码" $roll:k "和" $unroll:k "原语. 具体来说: 设给定了一个类型" $A
    "使得对于某个" Δ "有" (Vd (&cm Δ $alpha) $A) "."
    (P "将" $muA "编码为一个类型" $R_A ", 连同引入形式" $roll:k "和消去形式" $unroll:k ", 其满足以下性质, 其中"
       (&:= $U_A (Subst $A $R_A $alpha)) ":"
       (MB (Lines
            (Vd Δ $R_A)
            (DGTy Δ $empty (_ $roll:k $A) (&-> $U_A $R_A))
            (DGTy Δ $empty (_ $unroll:k $A) (&-> $R_A $U_A))))
       "并且, 如果" $A "是封闭的, 那么"
       (MB (&~>* (UnrollT $A (@ (RollT $A $v))) $v) ".")))
   (H3. "语义模型: 步索引" #:id "sec-3.3")
   (P "在本节中, 我们想要为我们最新的类型系统 (包括递归类型) 开发一个语义模型. 显然, 我们将不再能够使用这个模型来证明终止性, "
      "因为我们已经看到我们现在可以写出发散的良类型项. 然而, 正如我们在" (Ref "sec-2.8")
      "对于语义存在类型的讨论中所看到的, 即便一个语义模型不证明终止性, 它也可以是有帮助的: 我们可以用它来证明像"
      (Rm "MyBit") "和" (Rm "MySum") "这样的非良类型的代码实际上在语义上是良类型的, 因而从良类型的代码中使用它们是安全的.")
   (P "然而, 当我们试图朴素地为递归类型定义值关系时, 立即就会清楚地看到我们有一个问题: " (VVd $A)
      "的递归出现中的类型并没有变小. 为了缓解这个问题, 我们诉诸" (Em "步索引") "的技术 " (Cites 2 1)
      ". 核心的想法是用" (Q "程序可能执行的计算步数") "来索引我们的关系 (特别是, " (VVd $A) "和" (EEd $A)
      "). 这一直觉并不完全正确, 但已经足够接近了.")
   (P (VVd $A) "现在是一个同时关于自然数" (&in $k $NN) "和封闭值" $v "的谓词. 直觉上, " (inV $k $v $A)
      "意味着没有哪个在类型" $A "处使用" $v "的良类型程序会在" $k "步 (或更少步) 之内" (Q "出错")
      ". 这一直觉也解释了为什么我们希望这些关系对于步索引是" (Em "单调的") "或者说" (Em "向下封闭的")
      ": 如果" (inV $k $v $A) ", 那么" (∀ (&<= $j $k) (inV $j $v $A)) ".")
   (P "我们将需要一个新的概念, 即一个程序经过" $k "步终止于某个最终的项:")
   (JHead "步索引的终止性" (&~>k $k $e $e^))
   (Rules
    (Rule #f (∀ $e^ (: $e $not~> $e^)) (&~>k $0 $e $e))
    (Rule #f (&~> $e $e^) (&~>k $k $e^ $e^^) (&~>k (&+ $k $1) $e $e^^)))
   (P "判断" (&~>k $k $e $e^) "意味着" $e "经过" $k "步归约到" $e^ ", 而且" $e^
      "是不可归约的. 注意, 与求值关系" (&down $e $v) "不同, " $e^ (Em "不必是一个值") ". "
      (&~>k $k $e $e^) "所说的不过是" $e "在" $k "步之后将停止计算, 并且最终成为项" $e^
      ". 它可能是卡住了 (即已经崩溃), 也可能是到达了一个值.")
   (P "在证明步索引的语义可靠性时, 我们将依赖于几条陈述归约关系基本性质的引理.")
   ((Exercise* #:id "ex-40") "证明以下陈述 (" (Ref "e-40") ", " (Ref "e-41") "和" (Ref "e-42") ").")
   ((Lemma* #:id "e-40") "如果" (Plug $K $e) "是一个值, 那么" $e "也是.")
   ((Lemma* #:id "e-41")
    "如果" $e "不是一个值, 并且" (&~> (Plug $K $e) $e^) ", 那么存在" $e^^ "使得" (&= $e^ (Plug $K $e^^))
    "且" (&~> $e $e^^) ".")
   ((Lemma* #:id "e-42")
    "如果" (&~>k $k (Plug $K $e) $e^) ", 那么存在" (&<= $j $k) "和" $e^^ "使得" (&~>k $j $e $e^^) "且"
    (&~>k $k-j (Plug $K $e^^) $e^) ".")
   (P "现在我们可以定义我们的语义模型.")
   (JHead "语义类型" (&in $tau $SemType))
   (MB (Defs
        (list $SemType $:=
              (setI (&in $tau (app $P:script (&c* $NN $CVal)))
                    (∀ (&in (kv $k $v) $tau) (∀ (&< $j $k) (&in (kv $j $v) $tau)))))
        (list $CVal $:= (setI $v (: $v (Mtext "&nbsp;封闭"))))))
   (JHead "值关系" (VVd $A))
   (MB (Defs
        (list (VVd $alpha) $:= (app $delta $alpha))
        (list (VVd $int) $:= (cur0 (kv $k $n:n)))
        (list (VVd $A->B) $:=
              (curb (Lines
                     (: (kv $k $lamxe) $\| (&conj (&in (@ $lamxe) $CVal) $))
                     (Ind 1 (∀ (&<= $j $k) $v
                               (&=> (inV $j $v $A) (inE $j (Subst $e $v $x) $B)))))))
        (list (VVd (∀ $alpha $A)) $:=
              (setI (kv $k (LAM $e))
                    (&conj (&in (@ (LAM $e)) $CVal)
                           (∀ (&in $tau $SemType) (&in (kv $k $e) (EEd $A $da->t))))))
        (list (VVd (∃ $alpha $A)) $:=
              (setI (kv $k (Pack $v))
                    (∃ (&in $tau $SemType) (&in (kv $k $v) (VVd $A $da->t)))))
        (list (VVd $muA) $:=
              (setI (kv $k (Roll $v)) (∀ (&< $j $k) (inV $j $v $Amu))))))
   (JHead "表达式关系" (EEd $A))
   (MB (&:= (EEd $A)
            (setI (kv $k $e)
                  (∀ (&< $j $k) $e^ (&=> (&~>k $j $e $e^) (inV $k-j $e^ $A))))) ".")
   (JHead "上下文关系" (GGd Γ))
   (MB (&:= (GGd Γ)
            (setI (kv $k $gamma)
                  (&conj (&= (Dom $gamma) (Dom Γ))
                         (∀ (&in (&: $x $A) Γ) (inV $k (g $x) $A))))) ".")
   (JHead "语义定型" (Dy $e $A))
   (MB (&:= (@ (Dy $e $A))
            (∀ $delta (∀ (inG $k $gamma Γ) (inE $k (g $e) $A)))) ".")
   (P "注意, 值关系和表达式关系是相互递归定义的, 其首先对于步索引进行归纳, 然后对于类型进行归纳.")
   (P "此外, 注意新的模型可以很好地应对非确定性的归约. 在旧的模型中, 确定性的假设基本上内建于" $E:script
      "之中: 我们要求表达式求值到" (Em "某个") "良形式的值. 倘若存在非确定性, 那么就可能发生这样的情况: "
      "某些非确定性分支发散或者卡住, 只要其中有一个分支最终成为值即可. 新的模型一般而言可以很好地应对非确定性: "
      $E:script "的定义基于" (Em "所有") "满足" $searr:k
      "的表达式, 也就是说, 它考虑到了程序可能进行计算的任何方式. 我们不再关心终止性. 如果程序在" (Em "任何")
      "非确定性的执行中于" $k "步之后卡住, 那么它就不可能在步索引" (&+ $k $1)
      "处的表达式关系之中. 既然语义定型要求在" (Em "所有")
      "步索引处都处于关系之中, 这就意味着语义上良类型的程序不可能卡住.")
   ((Definition* #:id "e-43")
    (B "[安全性] ") "一个程序" $e "是" (Em "安全的") ", 如果它不会卡住, 也就是说, 如果对于所有满足"
    (&~>k $k $e $e^) "的" $k "和" $e^ ", " $e^ "都是一个值.")
   (P "根据这个定义, 显然所有语义上良类型的程序都是安全的. 既然模型不再证明终止性, "
      "那么安全性就是我们仍然需要一个语义模型的首要动机: 正如我们在" (Ref "sec-2.8")
      "中所看到的, 有一些程序不是良类型的, 但是多亏了存在类型所提供的抽象, 它们仍然是" (Em "安全的")
      ". 记住, " (Q "卡住") "是我们对于崩溃的程序的语义进行建模的方式, 所以这一切真正关乎的是证明我们的程序"
      (Em "不会崩溃") ". 即便对于缺乏终止性保证的语言, 证明这一点也是一个值得追求的目标.")
   ((Exercise* #:id "ex-41")
    (B "[单调性] ") "证明值关系" (VVd $A) "和表达式关系" (EEd $A) "对于步索引都是单调的:"
    (Ul (Li "如果" (inV $k $v $A) ", 那么" (∀ (&<= $j $k) (inV $j $v $A)) ".")
        (Li "如果" (inE $k $e $A) ", 那么" (∀ (&<= $j $k) (inE $j $e $A)) ".")))
   (P "关于这个语义模型, 我们所证明的第一条也是非常重要的引理如下:")
   ((Lemma* #:id "e-44")
    (B "[绑定] ") "如果" (inE $k $e $A) ", 并且"
    (∀ (&<= $j $k) (∀ $v (&=> (inV $j $v $A) (inE $j (Plug $K $v) $B))))
    ", 那么" (inE $k (Plug $K $e) $B) ".")
   ((proof)
    (Outline
     $G0
     (G (Ls (Span "(i) " (inE $k $e $A))
            (Span "(ii) " (∀ (&<= $j $k) (∀ $v (&=> (inV $j $v $A) (inE $j (Plug $K $v) $B))))))
        (inE $k (Plug $K $e) $B))
     (G (Span "设" (&< $j $k) ", " (&~>k $j (Plug $K $e) $e^)) (inV $k-j $e^ $B))
     (N "根据" (Ref "e-42") ", 存在" $e_1 "和" (&<= $j_1 $j) "使得" (&~>k $j_1 $e $e_1) "且"
        (&~>k $j-j1 (Plug $K $e_1) $e^) ".")
     (N "根据(i), " (inV $k-j1 $e_1 $A) ".")
     (N "根据(ii), " (inE $k-j1 (Plug $K $e_1) $B) ".")
     (N "由" (&~>k $j-j1 (Plug $K $e_1) $e^) ", 我们得到"
        (inV (&- $k $j_1 (@ $j-j1)) $e^ $B) ", 于是我们就完成了证明.")))
   (P (Ref "e-44") "让我们能够将子表达式直接变为值, 如果我们知道这些子表达式处于关系之中的话. "
      "在证明复合的项是语义上良类型的时, 这是极其有帮助的.")
   (P "接下来, 我们将重新证明一条我们已经为语义模型的最初版本所确立的引理: 展开之下的封闭性. "
      "应该指出的是, 这条引理依赖于归约关系的确定性.")
   ((Lemma* #:id "e-45")
    (B "[展开之下的封闭性] ") "如果" $e "在" $j "步中确定性地归约, 并且如果" (&~>^ $j $e $e^) "且"
    (inE $k $e^ $A) ", 那么" (inE $k+j $e $A) ".")
   ((proof)
    (Outline
     $G0
     (G (Ls (Span "(i) " $e "在" $j "步中确定性地归约.")
            (Span "(ii) " (&~>^ $j $e $e^))
            (Span "(iii) " (inE $k $e^ $A)))
        (inE $k+j $e $A))
     (G (Span "设" (&< $i $k+j) "且" (&~>k $i $e $e^^)) (inV (&- $k+j $i) $e^^ $A))
     (N "根据(i)和(ii), " (&~>k (&- $i $j) $e^ $e^^) ".")
     (N "我们有" (&< (&- $i $j) $k) ".")
     (N "因此, 根据(iii), " (inV (&- $k (@ (&- $i $j))) $e^^ $A) ", 于是我们就完成了证明.")))
   ((Lemma* #:id "e-46")
    (B "[值包含] ") "如果" (inV $k $e $A) ", 那么" (inE $k $e $A) ".")
   (sketch "那么, " $e "是一个值, 所以对于" (&~>k $j $e $e^) "进行反演给出" (&= $j $0) "且" (&= $e^ $e) ".")
   (P "这些引理在我们的下一条定理中将会极其有帮助.")
   ((Theorem* #:id "e-47")
    (B "[语义可靠性] ") "如果" (Dt $e $A) ", 那么" (Dy $e $A) ".")
   ((proof)
    "我们再次通过对于" (Dt $e $A) "进行归纳, 然后使用相容性引理. 我们在" (Ref "e-48") ", " (Ref "e-49")
    ", " (Ref "e-50") "和" (Ref "e-51") "中证明几条相容性引理.")
   ((Lemma* #:id "e-48")
    (B "[lambda抽象的相容性; 参见" (RN "lam") "] ")
    (Rules (Rule #f (Vd Δ $A) (DTys Δ $Gx:A $e $B) (Dy $lamxe $A->B))))
   ((proof)
    (Outline
     $G0
     (G (Ls (Span "(i) " (Vd Δ $A)) (Span "(ii) " (DTys Δ $Gx:A $e $B))) (Dy $lamxe $A->B))
     (G (Span "令" $dk) (inE $k (g $lamxe) $A->B))
     (G "" (inE $k (Lam $x (g $e)) $A->B))
     (G "" (Span "根据" L:val ", " (inV $k (Lam $x (g $e)) $A->B)))
     (G (Span "设" (&<= $j $k) "且" (inV $j $v $A)) (inE $j (g (Subst $e $v $x)) $B))
     (G (Span "令" (&:= $gamma^ (Upd $gamma $x $v))) (inE $j (app $gamma^ $e) $B))
     (G "" (Span "根据(ii), " (inG $j $gamma^ $Gxt)))
     (G (Span "设" (&in (&: $y $C) (@ $Gxt))) (inV $j (app $gamma^ $y) $C))
     (Sub (Span "情形: " (&in (&: $y $C) Γ) ", 于是" (&in $y (app $dom $gamma)))
          (N "我们有" (&= (app $gamma^ $y) (g $y)) ", 并且根据假设有" (inV $k (g $y) $C) ".")
          (N "根据" L:mono ", " (inV $j (g $y) $C) "."))
     (Sub (Span "情形: " (&= $y $x) "且" (&= $C $A))
          (N "我们有" (&= (app $gamma^ $x) $v) ", 并且根据假设有" (inV $j $v $A) "."))))
   ((Lemma* #:id "e-49")
    (B "[函数应用的相容性; 参见" (RN "app") "] ")
    (Rules (Rule #f (Dy $e_1 $A->B) (Dy $e_2 $A) (Dy $e1e2 $B))))
   ((proof)
    (Outline
     $G0
     (G (Ls (Span "(i) " (Dy $e_1 $A->B)) (Span "(ii) " (Dy $e_2 $A))) (Dy $e1e2 $B))
     (G (Span "(iii) 令" $dk) (inE $k (g $e1e2) $B))
     (G "" (inE $k (Ap (@ (Ap $gamma $e_1)) (@ (Ap $gamma $e_2))) $B))
     (N "根据(ii), " (inE $k (Ap $gamma $e_2) $A))
     (G (Ls (Span "设" (&<= $j $k) ", " (inV $j $v_2 $A))
            (Span "根据" L:bind ", 取" (&= $K (Ap (@ (Ap $gamma $e_1)) $hole))))
        (inE $j (Ap (@ (Ap $gamma $e_1)) $v_2) $B))
     (N "根据(i)和(iii), " (inE $k (Ap $gamma $e_1) $A->B))
     (N "根据" L:mono ", " (inE $j (Ap $gamma $e_1) $A->B))
     (G (Ls (Span "设" (&<= $i $j) ", " (inV $i $v_1 $A->B))
            (Span "根据" L:bind ", 取" (&= $K (Ap $hole $v_2))))
        (inE $i (Ap $v_1 $v_2) $B))
     (N "将其展开, 我们得到" (&= $v_1 $lamxe) "以及")
     (N "(iv) " (∀ (&<= $i^ $i) (&=> (inV $i^ $v $A) (inE $i^ (Subst $e $v $x) $B))))
     (G "" (inE $i (Ap (@ $lamxe) $v_2) $B))
     (G "" (Span "根据" L:exp "以及" (RN "beta") "的确定性, " (inE $i-1 (Subst $e $v_2 $x) $B)))
     (G "" (Span "根据(iv), " (inV $i-1 $v_2 $A)))
     (N "根据" (VVd $A) "的" L:mono ", 我们就完成了证明.")))
   ((Lemma* #:id "e-50")
    (B "[" $roll:k "的相容性; 参见" (RN "roll") "] ")
    (Rules (Rule #f (Dy $e $Amu) (Dy (Roll $e) $muA))))
   ((proof)
    (Outline
     $G0
     (G (Span "(i) " (Dy $e $Amu)) (Dy (Roll $e) $muA))
     (G (Span "令" $dk) (inE $k (g (Roll $e)) $muA))
     (G "" (inE $k (Roll (@ (Ap $gamma $e))) $muA))
     (N "根据(i), " (inE $k (Ap $gamma $e) $Amu))
     (G (Ls (Span "设" (&<= $j $k) ", " (inV $j $v $Amu))
            (Span "根据" L:bind ", 取" (&= $K (Roll $hole))))
        (inE $j (Roll $v) $muA))
     (G "" (Span "根据" L:val ", " (inV $j (Roll $v) $muA)))
     (G (Span "设" (&< $i $j)) (inV $i $v $Amu))
     (N "根据" L:mono ", 我们就完成了证明.")))
   ((Lemma* #:id "e-51")
    (B "[" $unroll:k "的相容性; 参见" (RN "unroll") "] ")
    (Rules (Rule #f (Dy $e $muA) (Dy (Unroll $e) $Amu))))
   ((proof)
    (Outline
     $G0
     (G (Span "(i) " (Dy $e $muA)) (Dy (Unroll $e) $Amu))
     (G (Span "令" $dk) (inE $k (g (Unroll $e)) $Amu))
     (G "" (inE $k (Unroll (@ (Ap $gamma $e))) $Amu))
     (N "根据(i), " (inE $k (Ap $gamma $e) $muA))
     (G (Ls (Span "设" (&<= $j $k) ", " (inV $j $v $muA))
            (Span "根据" L:bind ", 取" (&= $K (Unroll $hole))))
        (inE $j (Unroll $v) $Amu))
     (G (Ls (Span "由" (inV $j $v $muA) ", 对于某个" $v^ "有" (&= $v (Roll $v^)))
            (Span "以及(ii) " (∀ (&< $i $j) (inV $i $v^ $Amu))))
        (inE $j (Unroll (@ (Roll $v^))) $Amu))
     (Sub (Span "情形: " (&= $j $0))
          (N "根据" (EE $d*) "的定义, 这是平凡的."))
     (Sub (Span "情形: " (&> $j $0) " (我们将走一步)")
          (G "" (Span "根据" L:exp "以及" (RN "unroll") "的确定性, " (inE $j-1 $v^ $Amu)))
          (G "" (Span "根据" L:val ", " (inV $j-1 $v^ $Amu)))
          (N "我们通过取" (&= $i $j-1) "应用(ii)得出结论."))))
   (P (RI "评注") "注意" $unroll:k "的情形是如何关键地依赖于我们能够走一步的. 从" $v "是一个安全的值, 我们得到" $v^ (Em "在")
      (&< $i $j) (Em "步之内") "是安全的. 这对于确保我们的模型是良基的至关重要: 因为类型可能会变大, 所以步索引必须变小. "
      "倘若我们构建的是一个没有对应于" $roll:k "和" $unroll:k "的显式强制转换的等价递归类型系统, 那么我们就需要" $v^ "在" $j
      "步之内是安全的, 于是我们就会卡在证明之中. 但是多亏了强制转换, 这里走了一步, 于是我们可以使用我们关于" $v^ "的假设.")
   ((Exercise* #:id "ex-42")
    "和类型的步索引值关系" -- "不出所料地" -- "定义如下:"
    (MB (&:= (VVd (&+ $A $B))
             (&cup (setI (kv $k (Inj $1 $v)) (inV $k $v $A))
                   (setI (kv $k (Inj $2 $v)) (inV $k $v $B)))) ".")
    "以此为基础, 证明" (_ $inj:k $i) "和" $case:k "的定型规则的语义可靠性.")
   ((Exercise* #:id "ex-43")
    "考虑以下描述列表接口的存在类型:"
    (MB (&:= (app $LIST $A)
             (: $exists $alpha $.
                (curb (Defs
                       (list $mynil $: (&cm $alpha $))
                       (list $mycons $: (&cm (&-> $A $alpha $alpha) $))
                       (list $mylistcase $:
                             (∀ $beta (&-> $alpha $beta (@ (&-> $A $alpha $beta)) $beta))))))))
    (P "这个接口的一种可能的实现将一个列表" (li0 $v_1 $v_2 $..h $v_n) "及其长度" $n "表示为嵌套的序对"
       (Pair $n (Pair $v_1 (Pair $v_2 (Pair $..h (: (Pair $v_n $unit) $..h)))))
       ". 我们的语言中没有能够表达这一点的类型, 但是当隐藏在上述接口背后时, 这种表示可以以类型安全的方式使用. "
       $mynil "和" $mycons "的实现如下:"
       (MB (Defs
            (list $mynil $:= (Pair $0:n $unit))
            (list $mycons $:=
                  (Lam* (list $a $l) (Pair (&+ $1:n (Proj $1 $l)) (Pair $a (Proj $2 $l)))))))
       "{译注: 原文正文此处将" $mycons "误作" (Sf "myconst") ".} "
       (Abc
        (Li "实现" $mylistcase "使得"
            (MB (Defs
                 (list (Ap $mylistcase (ang0 $) $mynil $v $f) $~>* $v)
                 (list (Ap $mylistcase (ang0 $) (@ (Ap $mycons $a $l)) $v $f) $~>* (Ap $f $a $l))))
            "其中" $a ", " $l ", " $v ", " $f "是值." (Br)
            "你可以假定有一个测试整数相等性的运算:"
            (Rules
             (Rule #f (Dt $e_i $int) (Dt (&== $e_1 $e_2) $bool))
             (Rule #f (&~>b (&== $n:n $n:n) $true:k))
             (Rule #f (&!= $n $m) (&~>b (&== $n:n $m:n) $false:k))))
        (Li "为什么除了那一堆嵌套的序对之外, 我们还必须存储列表的总长度?")
        (Li "证明你的代码永远不会崩溃. 为此, 证明对于任意封闭的" $A ", 你的实现" (app $MyList $A)
            "是语义上良类型的:"
            (MB (∀ $k (&in (kv $k (app $MyList $A)) (VV (app $LIST $A)))) ".")))
       "你将需要序对的值关系的定义, 其如下所示:"
       (MB (&:= (VVd (&c* $A $B))
                (setI (kv $k (Pair $v_1 $v_2)) (&conj (inV $k $v_1 $A) (inV $k $v_2 $B)))) ".")))
   (H3. "非良类型但安全的Z组合子的奇案" #:id "sec-3.4")
   (P "我们已经见过了良类型的不动点组合子" $fixfxe ". 在本节中, 我们将考察一个与之密切相关的组合子, 其称为" $Z
      ". 固定一个表达式" $e "并定义"
      (MB (Defs
           (list $Z $:= (Lam $x (Ap $g $g $x)))
           (list $g $:= (Lam $r (Let $f (Lam $x (Ap $r $r $x)) $lamxe)))))
      $Z "在我们的语言中没有类型, 因为它可以用来在不使用递归类型的情况下写出发散的项. 在这种意义上, 它与"
      $assert:k "指令类似 (假定我们确保断言最终总是为真). 然而, " $Z
      "是一个完全安全的运行时表达式, 它归约而不会卡住:"
      (MB (Defs
           (list (Ap $Z $v) $~> (Ap $g $g $v))
           (list $ $~> (Ap (@ $letZ) $v))
           (list $ $~> (Ap (@ (Lam $x (Subst $e $Z $f))) $v))
           (list $ $~> (Subst $e $Z $f $v $x)))))
   (P "我们将用来证明" $Z "安全的方式极为奇特. 在证明中的某一处, 我们会遇到看起来像是循环的东西: "
      "在证明某个表达式安全的过程中, 证明义务归结为证明同一个表达式是安全的. 看起来我们似乎毫无进展. "
      "然而, 步索引并不相同. 事实上, 在证明过程中, 我们将会走若干步, 而这减小了最终目标的步索引. "
      "走出这一难题的办法是, 通过启动一个对于步索引的归纳, 干脆假定该表达式在所有更低的步索引处都是安全的. "
      "这项技术称为Löb归纳, 在本课程的稍后部分, 我们将看到为什么它赢得了这个特别的名字, 而不只是叫作自然归纳.")
   (P "为了发挥Löb归纳的全部威力, 我们最终会将其应用于本身是函数的表达式. 在这些情况下, 我们的目标经常会是"
      (&in (kv $k $lamxe) (VV $A->B)) ". 然而, 我们的Löb归纳假设却会是" (&in (kv $k^ $lamxe) (EE $A->B))
      ". 为了利用归纳假设, 我们需要一种从" (EE $A->B) "到" (VV $A->B) "的方法. 这是一条相当平凡的引理.")
   ((Exercise* #:id "ex-44") "证明以下引理 (" (Ref "e-52") ").")
   ((Lemma* #:id "e-52")
    "如果" (inE $k $lamxe $A->B) "且" (&in (@ $lamxe) $CVal) ", 那么" (inV $k $lamxe $A->B) ".")
   (P "在我们进入" $Z "的安全性证明之前, 我们首先再引入一条有帮助的引理, 它将使我们的日子更好过. "
      "它提取了应用的相容性引理的核心.")
   ((Lemma* #:id "e-53")
    (B "[语义应用] ") "如果" (inE $k $e_1 $A->B) "且" (inE $k $e_2 $A) ", 那么" (inE $k $e1e2 $B) ".")
   (P "最后, 我们着手进行" $Z "的安全性的证明.")
   ((Lemma* #:id "e-54")
    (B "[" $Z "是安全的] ")
    (Rules (Rule #f (DTys Δ $Gfx $e $B) (Dy $Z $A->B))))
   ((proof)
    (Outline
     $G0
     (G (Span "(i) " (DTys Δ $Gfx $e $B)) (Dy $Z $A->B))
     (G (Span "令" $dk) (inE $k (Ap $gamma $Z) $A->B))
     (G (Span "置" (&:= $g^ (Lam $r (Let $f (Lam $x (Ap $r $r $x)) (Lam $x (Ap $gamma $e))))))
        (inE $k $ggx $A->B))
     (N "(ii) 根据对于" $k "的强归纳 (Löb归纳), " (∀ (&< $k^ $k) (inE $k^ $ggx $A->B)))
     (G "" (Span "根据" L:val ", " (inV $k $ggx $A->B)))
     (G (Span "设" (&<= $j $k) "且" (inV $j $v_1 $A)) (inE $j (Ap $g^ $g^ $v_1) $B))
     (N "我们应用" (Ref "e-53") ", 并以相反的顺序处理目标.")
     (Sub "(2)"
          (G "" (inE $j $v_1 $A))
          (N "根据" L:val "和假设."))
     (Sub "(1)"
          (G "" (inE $j (Ap $g^ $g^) $A->B))
          (N "有" (&~> (Ap $g^ $g^) (Let $f $ggx (Lam $x (Ap $gamma $e))) $Lgex) ".")
          (G "" (Span "根据" L:exp ", " (inE $j-2 $Lgex $A->B)))
          (G "" (Span "根据" L:val ", " (inV $j-2 $Lgex $A->B)))
          (G (Span "设" (&<= $i $j-2) ", " (inV $i $v_2 $A)) (inE $i (Subst $gex $v_2 $x) $B))
          (G (Span "置" (&= $gamma^ (Upd $gamma $f $ggx $x $v_2))) (inE $i (Ap $gamma^ $e) $B))
          (G "" (Span "通过应用(i), " (inG $i $gamma^ $Gfx)))
          (N "{译注: 原文在" (kv $i $v_2) "和" (kv $i $gamma^) "所属的两个集合的末尾都漏写了" $delta ".}")
          (G (Span "设" (&in (&: $y $C) (@ $Gfx))) (inV $i (app $gamma^ $y) $C))
          (Sub (Span "情形: " (&in (&: $y $C) Γ))
               (G (Span "有" (&= (app $gamma^ $y) (g $y))) (inV $i (g $y) $C))
               (N "由" (inG $k $gamma Γ) ", 我们有" (inV $k (g $y) $C) ".")
               (N "根据" L:mono ", 我们就完成了证明."))
          (Sub (Span "情形: " (&= $y $x) ", " (&= $C $A))
               (G "" (inV $i (app $gamma^ $x) $A))
               (G (Span "有" (&= (app $gamma^ $x) $v_2)) (inV $i $v_2 $A))
               (N "根据假设."))
          (Sub (Span "情形: " (&= $y $f) ", " (&= $C $A->B))
               (G "" (inV $i (app $gamma^ $f) $A->B))
               (G "" (inV $i $ggx $A->B))
               (G "" (Span "根据" (Ref "e-52") ", " (inE $i $ggx $A->B)))
               (N "我们应用我们的Löb归纳假设(ii), 取" (: $k^ $:= $i $<= $j-2 $< $j $<= $k) ".")))))
   (P "本质上, 这个证明所展示的是, 我们可以不费任何功夫就直接假定我们的形式为" (EEd $A) "的目标成立" --
      "但只能在更小的步索引处. 所以, 在我们能够使用归纳假设之前, 我们必须让程序进行一些计算.")))
