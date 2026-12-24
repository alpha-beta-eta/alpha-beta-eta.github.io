#lang racket
(provide user_defined_effects_p3)
(require SMathML "user_defined_effects_defs.rkt")
;local notation
(define (OpCall op V) (Ap op V))
(define $ret:r (Rm "ret"))
(define $ops:r (Rm "ops"))
(define (SupS H s) (^ H s))
(define $H^ret (SupS $H $ret:r))
(define $H^ops (SupS $H $ops:r))
(define $H^dag (SupS $H (Mo "&dagger;")))
(define $H^star (SupS $H $star))
(define (Pat . x*) (apply tu0 x*))
(define (LamP p M) (: $lambda p $. M))
;the generic handler {return x |-> N_ret} (+) {op_i p k |-> N_i}_i with a superscript
(define (HandlerS s)
  (^ (pare (Tab "left"
                (list (Ind 1 (RetC $x $N_ret)))
                (list (: $uplus (_ (cur0 (: (Ap $op_i $p $k) $mapsto: $N_i)) $i)))))
     s))
(define (Def lhs rhs) (&:= lhs rhs))
(define (CaseBlock y . row*)
  (Lines (: $lambda y $. (split2 $case:k y $of:k (Mo "{")))
         (apply Lines (map (lambda (r) (Ind 2 r)) row*))
         (Mo "}")))
(define (CaseBlock0 y . row*)
  (Lines (: y $. (split2 $case:k y $of:k (Mo "{")))
         (apply Lines (map (lambda (r) (Ind 2 r)) row*))))
(define $Ni:t (Tl $N_i))
(define $Nret:t (Tl $N_ret))
(define $Nu:t (Tl $N_u:r))
(define $Nb:t (Tl $N_b:r))
(define $M:t (Tl $M))
(define $N:t (Tl $N))
(define $V:t (Tl $V))
(define $where-T (Where $N_u:r $N_b:r))
(define (Reify* N T) (^ (: $lreify N $rreify) T))
;example of section 6.5
(define reader-ex
  (Reify* (Lines (: (Seq $b (Reflect (Thunk (LamP (Pat $b $f) $b))) (Mrow)))
                 (: (Seq $f (Reflect (Thunk (LamP (Pat $b $f) $f))) (Mrow)))
                 (Ap (Force $f) $b))
          $Reader))
(define reader-monad
  (Lines (: $vdash_k $emptyset $prec $instance-monad
            (par0 (: $alpha $. (&-> (&times $bit (U0 (par0 (&-> $bit (Fr $bit))))) (Fr $alpha)))))
         (Ind 2 (: $where:k (cur0 (: (Ret $x) $= (Lam $e (Ret $x)) $semi))))
         (Ind 4 (: (&>>= $m $f) $= (Lam $e (Seq $x (Ap (Force $m) $e) (Ap (Force $f) $x $e)))
                   (Mo "}") $: $Eff))))
(define user_defined_effects_p3
  (list
   (H2. "宏翻译" #:id "sec-macro")
   (P "Felleisen (1991) 论证了, 通常的可计算性和复杂度归约概念无法刻画通用编程语言的表达力. "
      "Church–Turing论题及其扩展断言, 任何合理地有表达力的计算模型都可以被高效地归约到任何其他合理地有表达力的计算模型. "
      "因此, 用Turing机进行多项式时间归约这一概念过于粗糙, 无法区分两门通用编程语言的表达力. "
      "作为替代, Felleisen引入了" (Em "宏翻译") ": 一种语言扩展的" (Em "局部") "归约 (在它对句法构造是同态的意义上), "
      "并且是" (Em "保守的") " (在它不改变核心语言的意义上). 我们把这一概念改造为共享同一核心的保守扩展之间的局部翻译.")
   (P (B "翻译记号.") " 我们定义从每个源演算S到每个目标演算T的翻译S" "&rarr;" "T. 默认情况下我们假定翻译是无类型的, "
      "在不考虑可类型化性的翻译中记作" EFF ", " MON "和" DEL ". 在保持可类型化性的翻译中 (就" MON
      "而言, 它们还必须遵守单子律), 我们显式地写" (TYPED EFF) ", " (TYPED MON) "和" (TYPED DEL)
      ". 我们允许翻译是" (Em "卫生的") ", 并引入新鲜的绑定出现. 对于所讨论的翻译, 我们记"
      (&\|-> $M $M:t) ". 在每个翻译的定义中, 我们只给出非核心的情形.")
   (P "在六个可能的无类型宏翻译中, 以下四个背后的思想已经出现在文献中: " (Tr: DEL MON) " (Wadler, 1994), "
      (Tr: MON DEL) " (Filinski, 1994), " (Tr: DEL EFF) " (Bauer &amp; Pretnar, 2015), 以及" (Tr: EFF MON)
      " (Kammar et al., 2013). Abella形式化包含了六个翻译各自的模拟结果的证明. 有三个翻译用目标演算形式化地模拟源演算: "
      (Tr: MON DEL) ", " (Tr: DEL EFF) "和" (Tr: MON EFF) ". 其他翻译, 即" (Tr: DEL MON) ", "
      (Tr: EFF DEL) "和" (Tr: EFF MON) ", 在归约过程中会引入挂起的可约式, 这使得严格意义上的模拟不再成立.")
   (P "对于引入挂起的可约式的翻译, 我们使用一个放宽的模拟变体, 即关系" $~>c
      ", 它们是包含" $~> "并在项形成构造下封闭的最小关系. 我们说一个翻译" (&\|-> $M $M:t) "是一个"
      (Em "同余意义下的") "模拟, 如果对源演算中的每个归约" (&~> $M $N) ", 在目标演算中我们有"
      (&~>c+ $M:t $N:t) ". 事实上, 这些挂起的可约式总是通过代入一个变量进行" $beta "归约, 即"
      (&~>c+ (Ap (Force (Thunk (Lam $x $M))) $x) (Lam $x $M)) ", 因此只进行简单的重写.")
   (H3. "把定界延续实现为单子反射 (" (Tr: DEL MON) ")" #:id "sec-del-mon")
   (P "我们改造Wadler对定界控制的分析 (1994), 使用延续单子 (Moggi, 1989):")
   ((Lemma* #:id "lem-cont")
    "对于所有" (Kj Θ $E $Eff) ", " (Kj Θ $C (Comp $E)) ", 我们有以下恰当的单子" $Cont ":"
    (MB (Lines (: Θ $vdash_k $E $prec $instance-monad
                  (par0 (: $alpha $. (UT $E (par0 (&-> $alpha $C))) $-> $C)) $where:k (Mo "{"))
               (Ind 8 (: (Ret $x) $= (Lam $c (Ap (Force $c) $x)) $semi))
               (Ind 8 (&= (&>>= $m $f) (Lam $c (Ap (Force $m) (Thunk (Lam $y (Ap (Force $f) $y $c)))))))
               (Ind 6 (: (Mo "}") $: $Eff)))))
   (P "利用" $Cont ", 我们如下定义宏翻译" (Tr: DEL MON) ":"
      (MB (split16 (&:= (Tl (Shift0 $k $M)) (Reflect (Lam $k $M:t)))
                   (&:= (Tl (Reset $M $x $N)) (Ap (Reify* $M:t $Cont) (Thunk (Lam $x $N:t)))))))
   (P "shift被解释为反射, reset被解释为延续单子中的具体化.")
   ((Theorem* #:id "thm-del-mon")
    "(" (Tr: DEL MON) "正确性) " MON "在同余意义下" "模拟" DEL ":"
    (MB (&==> (&~> $M $N) (&~>c+ $M:t $N:t))))
   (P "唯一的挂起的可约式出现在模拟反射规则的时候, 在那里我们把一个延续代入延续单子的绑定中, 得到一个形如"
      (Thunk (Lam $y (Ap (Thunk (Lam $y $M)) $y $c))) "的项, 我们必须把它归约为"
      (Thunk (Lam $y (Ap $M $c))) ".")
   (P (Tr: DEL MON) "可以扩展为类型层面上的宏翻译:"
      (MB (&:= (Tl (&cm $E $C))
               (: (Tl $E) $prec $instance-monad
                  (pare (: $alpha $. (_ $U (Tl $E)) (pare (&-> $alpha (Tl $C))) $-> (Tl $C)))
                  $Cont))))
   ((Theorem* #:id "thm-del-mon-typed")
    "(" (Tr: DEL MON) "保持可类型化性) 每个良类型的" DEL "短语" (Cj Θ Γ $E $P $X)
    "都被翻译为一个恰当的良类型" MON "短语: " (Cj Θ (Tl Γ) (Tl $E) (Tl $P) (Tl $X)) ".")
   (P "我们利用这一结果来扩展" DEL "的元理论:")
   ((Corollary* #:id "cor-del-termination")
    "(" DEL "终止性) " DEL "中所有良类型的封闭基本返回者都必须归约到唯一的正规形式: 若"
    (Cj (Mrow) (Mrow) $emptyset $M (Fr $G)) ", 则存在" $V "使得" (Vj (Mrow) (Mrow) $V $G) "且"
    (&~>* $M (Ret $V)) ".")
   (H3. "把单子反射实现为定界延续 (" (Tr: MON DEL) ")" #:id "sec-mon-del")
   (P "我们如下定义宏翻译" (Tr: MON DEL) ":"
      (MB (Tab "right left"
               (list (Tl (Reflect $M))
                     (&:= (Mrow) (Shift0 $k (Lam $b (Ap (Force $b) (par0 (&cm (Thunk $M:t) (Thunk (Lam $x (Ap (Force $k) $x $b))))))))))
               (list (Tl (Reify* $M $where-T))
                     (&:= (Mrow) (Ap (Reset $M:t $x (Lam $b $Nu:t)) (Thunk (LamP (Pat $y $f) $Nb:t))))))))
   (P "反射被解释为捕获当前延续并对绑定算子进行抽象, 然后用被反射的计算和一个包裹延续的函数来调用这个绑定算子, "
      "后者保证延续使用同一个绑定算子. 具体化被解释为reset的一次应用. reset的延续包含单子的单位. "
      "我们把这个reset应用于单子的绑定.")
   ((Theorem* #:id "thm-mon-del")
    "(" (Tr: MON DEL) "正确性) " DEL "在同余意义下" "模拟" MON ":"
    (MB (&==> (&~> $M $N) (&~>c+ $M:t $N:t))))
   (P "这个翻译不保持可类型化性, 因为绑定算子可以在不同的类型下使用. 我们猜想 (a) 任何其他宏翻译都会遇到同样的问题, "
      "以及 (b) 按照Piróg et al. (2019) 的思路添加一种形式的回答类型多态, 就足以把这个翻译改造为一个保持可类型化性的翻译.")
   (P "Filinski的从单子反射到定界延续的翻译 (1994) 确实保持可类型化性, 但它是一个全局翻译. "
      "它与我们的翻译很相似, 只是每个绑定的实例都被内联了 (因此绑定不必是多态的).")
   (H4. "使用嵌套定界延续的另一种翻译" #:id "sec-mon-del-alt")
   (P (Tr: MON DEL) "的另一种做法是对反射使用两个嵌套的shift, 对具体化使用两个嵌套的reset:"
      (MB (Tab "right left"
               (list (Tl (Reflect $M))
                     (&:= (Mrow) (: $S0 $k $. $S0 $b $.
                                    (Ap (Force $b)
                                        (par0 (&cm (Thunk $M:t)
                                                   (Thunk (Lam $x (Reset* (Ap (Force $k) $x)
                                                                          (: (Pat $y $f) $. (Ap (Force $b) (Pat $y $f))))))))))))
               (list (Tl (Reify* $M $where-T))
                     (&:= (Mrow) (Reset* (Reset $M:t $x (Shift0 $b $Nu:t)) (: (Pat $y $f) $. $Nb:t)))))))
   (P "在反射的翻译中, 被包裹的延续内部的reset保证了延续中任何后续的反射都被适当地解释: "
      "两个shift已经把单位和绑定从栈中弹出; reset首先把绑定压回栈中, 然后调用" $k
      "隐式地把单位压回栈中. 在具体化的翻译中, 守护着单位的shift在绑定不再需要时对它进行垃圾回收.")
   (P "(我们先前的论文 (Forster et al., 2017) 中有一个错误: "
      (Reset* (Ap (Force $k) $x) (: (Pat $y $f) $. (Ap (Force $b) (Pat $y $f))))
      "曾被写成" (Reset* (Ap (Force $k) $x) (: $z $. (Ap (Force $z) $b))) ".)")
   (H3. "把定界延续实现为效应处理器 (" (Tr: DEL EFF) ")" #:id "sec-del-eff")
   (P "我们如下定义" (Tr: DEL EFF) ":"
      (MB (Tab "right left"
               (list (Tl (Shift0 $k $N)) (&:= (Mrow) (Ap $shift0 (Thunk (Lam $k $N:t)))))
               (list (Tl (Reset $M $x $N))
                     (&:= (Mrow) (Handle $M:t (&uplus (RetC $x $N:t) (OpC $shift0 $p $k (Ap (Force $p) $k)))))))))
   (P "shift被解释为一个运算, reset被解释为一个直接的处理器.")
   ((Theorem* #:id "thm-del-eff")
    "(" (Tr: DEL EFF) "正确性) " EFF "严格地" "模拟" DEL ":"
    (MB (&==> (&~> $M $N) (&~>+ $M:t $N:t))))
   (P "这个翻译不保持可类型化性, 因为在单个reset内部, shift可以在不同的类型下使用. "
      "我们猜想 (a) 任何其他宏翻译都会遇到同样的问题, 以及 (b) 给" EFF "添加多态运算 (Kammar et al., 2013) "
      "就足以保证这个翻译确实保持可类型化性.")
   (P "我们可以把我们的翻译改造为一个全局翻译, 在其中每个shift的静态实例都被解释为一个单独的运算, "
      "从而避免对多态运算的需要.")
   (H3. "把效应处理器实现为定界延续 (" (Tr: EFF DEL) ")" #:id "sec-eff-del")
   (P "我们如下定义" (Tr: EFF DEL) ":"
      (MB (split16
           (&:= (Tl (OpCall $op $V))
                (: $S0 $k $. (Lam $h (Ap (Force $h) (par0 (Ap $inj_op (par0 (&cm $V:t (Thunk (Lam $y (Ap (Force $k) $y $h)))))))))))
           (&:= (Tl (Handle $M $H)) (Ap (Reset* $M:t $H^ret) (Thunk $H^ops)))))
      (MB (&:= (HandlerS $ret:r) (: $x $. (Lam $h $Nret:t))))
      (MB (&:= (HandlerS $ops:r)
               (CaseBlock $y (_ (par0 (Clause (Ap $inj_op_i (Pat $p $k)) $Ni:t)) $i)))))
   (P "运算调用被解释为捕获当前延续并对一个分派器进行抽象, 分派器接收运算的一个编码. "
      "被编码的运算是一个内射, 它的标签是运算的名字, 它包含由运算参数和被捕获延续的一个包裹版本构成的序对, "
      "后者保证同一个分派器在延续中被传递下去.")
   (P "处理被解释为一个reset的应用, 这个reset的延续包含返回子句. 这个reset被应用于一个编码运算子句的分派器函数.")
   ((Theorem* #:id "thm-eff-del")
    "(" (Tr: EFF DEL) "正确性) " DEL "在同余意义下" "模拟" EFF ":"
    (MB (&==> (&~> $M $N) (&~>c+ $M:t $N:t))))
   (P (Tr: EFF DEL) "翻译比Kammar et al.的翻译更简单, 后者使用一个存放处理器栈的全局高阶内存单元 (2013).")
   (P "这个翻译不保持可类型化性, 因为运算的解释需要在它所抽象的分派器的返回类型上是多态的. "
      "我们猜想 (a) 任何其他宏翻译都会遇到同样的问题, 以及 (b) 按照Piróg et al. (2019) "
      "的思路添加一种形式的回答类型多态, 就足以把这个翻译改造为一个保持可类型化性的翻译.")
   (H4. "使用嵌套定界延续的另一种翻译" #:id "sec-eff-del-alt")
   (P "与" (Tr: MON DEL) "翻译类似, " (Tr: EFF DEL) "也有另一种做法, 它对运算使用两个嵌套的shift, 对处理器使用两个嵌套的reset:"
      (MB (split16
           (&:= (Tl (OpCall $op $V))
                (: $S0 $k $. $S0 $h $.
                   (Ap (Force $h) (par0 (Ap $inj_op (par0 (&cm $V:t (Thunk (Lam $x (Reset* (Ap (Force $k) $x) (: $y $. (Ap (Force $h) $y))))))))))))
           (&:= (Tl (Handle $M $H)) (Reset* (Reset* $M:t $H^ret) $H^ops))))
      (MB (&:= (HandlerS $ret:r) (: $x $. (Shift0 $h $Nret:t))))
      (MB (&:= (HandlerS $ops:r)
               (CaseBlock0 $y (: (_ (par0 (Clause (Ap $inj_op_i (Pat $p $k)) $Ni:t)) $i) (Mo "}")))))
      "{译注: 原文此处写作" (Ap (_ $inj (_ $op $1)) (Pat $p $k)) ", 并且漏掉了括号外的下标" $i
      ", 应为笔误; 这里按照" (Ref "sec-eff-del") "中的定义改正.}")
   (P "(我们先前的论文 (Forster et al., 2017) 中有一个错误: "
      (Reset* (Ap (Force $k) $x) (: $y $. (Ap (Force $h) $y))) "曾被写成"
      (Reset* (Ap (Force $k) $x) (: $y $. (Ap (Force $y) $h))) ".)")
   (H3. "把单子反射实现为效应处理器 (" (Tr: MON EFF) ")" #:id "sec-mon-eff")
   (P "我们用一个运算模拟反射, 用一个处理器模拟具体化. 形式地说, 对每个由" $where-T "给出的匿名单子" $T
      ", 我们如下定义" (Tr: MON EFF) ":"
      (MB (split16 (&:= (Tl (Reflect $N)) (Ap $reflect:op (Thunk $N:t)))
                   (&:= (Tl (Reify* $M $T)) (Handle $M:t (Tl $T)))))
      (MB (&:= (Tl $T) (&uplus (RetC $x $Nu:t) (OpC $reflect:op $y $f $Nb:t)))))
   (P "反射被解释为一个reflect运算, 具体化被解释为一个处理器, 它以单子的单位作为返回处理, "
      "以单子的绑定作为reflect运算的实现.")
   ((Theorem* #:id "thm-mon-eff")
    "(" (Tr: MON EFF) "正确性) " EFF "严格地" "模拟" MON ":"
    (MB (&==> (&~> $M $N) (&~>+ $M:t $N:t))))
   (P (Tr: MON EFF) "不保持可类型化性. 例如, 考虑以下类型为" (Fr $bit) "的计算, 它使用下面的环境单子" $Reader ":"
      (MB (Ap reader-ex (par0 (&cm (Ap $inj_true $unit) (Thunk (Lam $b (Ret $b)))))))
      (MB reader-monad))
   (P "它到" EFF "的翻译是不可类型化的: 反射可以出现在任何类型下, 而单个运算是单态的. "
      "我们猜想 (a) 这一观察可以用来证明" (Em "不") "存在宏翻译" (Span (TYPED MON) "&rarr;" (TYPED EFF))
      ", 以及 (b) 给" EFF "添加多态运算 (Kammar et al., 2013) 就足以给这个翻译定型.")
   (H3. "把效应处理器实现为单子反射 (" (Tr: EFF MON) ")" #:id "sec-eff-mon")
   (P "我们如下定义" (Tr: EFF MON) ":"
      (MB (split16
           (&:= (Tl (OpCall $op $V))
                (Reflect (Lam $k (Lam $h (Ap (Force $h) (par0 (Ap $inj_op (par0 (&cm $V:t (Thunk (Lam $y (Ap (Force $k) $y $h))))))))))))
           (&:= (Tl (Handle $M $H)) (Ap (Reify* $M:t $Cont) (Thunk $H^ret) (Thunk $H^ops)))))
      (MB (&:= (HandlerS $ret:r) (Lam $x (Lam $h $Nret:t))))
      (MB (&:= (HandlerS $ops:r)
               (CaseBlock $y (_ (par0 (Clause (Ap $inj_op_i (Pat $p $k)) $Ni:t)) $i)))))
   (P "这个翻译与" (Tr: EFF DEL) "很相似, 只是用延续单子代替了第一级延续.")
   (P "运算调用被解释为使用反射来捕获当前延续并对一个分派器进行抽象, 分派器接收运算的一个编码. "
      "被编码的运算是一个内射, 它的标签是运算的名字, 它包含由运算参数和被捕获延续的一个包裹版本构成的序对, "
      "后者保证同一个分派器在延续中被传递下去.")
   (P "处理被解释为把一个具体化的延续单子计算应用于返回子句和一个编码运算子句的分派器函数.")
   ((Theorem* #:id "thm-eff-mon")
    "(" (Tr: EFF MON) "正确性) " MON "在同余意义下" "模拟" EFF ":"
    (MB (&==> (&~> $M $N) (&~>c+ $M:t $N:t))))
   (P "这个翻译不保持可类型化性, 原因与" (Tr: EFF DEL) "翻译相同: 运算的解释需要在它所抽象的分派器的返回类型上是多态的. "
      "我们猜想 (a) 任何其他宏翻译都会遇到同样的问题, 以及 (b) 给基础演算添加多态就足以把这个翻译改造为一个保持可类型化性的翻译.")
   (H4. "使用自由单子的另一种翻译" #:id "sec-eff-mon-free")
   (P "用延续单子来解释效应处理器的另一种做法是使用自由单子:"
      (MB (split16
           (&:= (Tl (OpCall $op $V))
                (Reflect (Ret (par0 (Ap $inj_op (par0 (&cm $V:t (Lam $x (Ret $x)))))))))
           (&:= (Tl (Handle $M $H)) (: $H^star (Reify* $M:t $H^dag)))))
      (MB (&:= (HandlerS (Mo "&dagger;"))
               (Lines (: $where:k (Mo "{"))
                      (Ind 1 (: (Ret $x) $= (Ret (par0 (Ap $inj_ret $x))) $semi))
                      (Ind 1 (: (&>>= $y $f) $= (split2 $case:k $y $of:k (Mo "{"))))
                      (Ind 4 (Clause (Ap $inj_ret $x) (Ap (Force $f) $x)))
                      (Ind 4 (_ (par0 (Clause (Ap $inj_op_i (Pat $p $k))
                                              (Ret (par0 (Ap $inj_op_i (par0 (&cm $p (Lam $x (&>>= (Ap (Force $k) $x) $f))))))))) $i))
                      (Ind 3 (Mo "}"))
                      (Mo "}"))))
      (MB (&:= (HandlerS $star)
               (Lines (: (&= $h (: $lambda $y $. (split2 $case:k $y $of:k (Mo "{")))))
                      (Ind 2 (Clause (Ap $inj_ret $x) $Nret:t))
                      (Ind 2 (_ (par0 (Clause (Ap $inj_op_i (Pat $p $k^))
                                              (Seq $k (Ret (Thunk (Lam $x (Seq $y (Ap (Force $k^) $x) (Ap (Force $h) $y)))))
                                                   $Ni:t)))
                                $i))
                      (Ind 1 (Mo "}")))))
      "{译注: 原文中" $H^dag "的绑定子句的第一个分支写作" (Clause (Ap $inj_ret $x) (Ap (Force $k) $x))
      ", 但这里并没有绑定" $k ", 按绑定的含义应为" (Ap (Force $f) $x) ", 应为笔误.}")
   (P "自由单子" $H^dag "的绑定运算以及解释自由单子的函数" $h " (即" $H^star
      ") 都是递归的. 鉴于我们处于无类型的设定中, 我们可以直接使用" $Y
      "组合子的一个适当变体来实现递归. 这个翻译不能扩展到有类型的演算, 因为它们不支持递归. "
      "不过, 我们猜想, 如果我们把基础演算扩展为包含归纳数据类型, 它可以被改造为一个有类型的翻译, "
      "因为这些递归函数都是结构递归的.")
   (H3. "不存在性结果" #:id "sec-nonexistence")
   ((Theorem* #:id "thm-nonexistence")
    "以下宏翻译" "不" "存在:"
    (Ul (Li (Span (TYPED EFF) "&rarr;" (TYPED MON)) ", 满足: " (&==> (&~> $M $N) (&simeq $M:t $N:t)) ".")
        (Li (Span (TYPED EFF) "&rarr;" (TYPED DEL)) ", 满足: " (&==> (&~> $M $N) (&simeq $M:t $N:t)) ".")))
   ((proof)
    "我们对第一部分的证明取决于有限指称性质 (" (Ref "lem-finite-denotation")
    "). 反设存在这样一个翻译. 考虑单个效应运算符号" (: $tick $: (&-> $1 $1)) ", 并令"
    (&:= (^ $tick $0) (Ret $unit)) "以及" (&:= (^ $tick (&+ $n $1)) (: (app $tick (Mrow)) $semi (^ $tick $n)))
    ". 所有这些项都具有相同的类型, 并且由所假设的翻译的同态性质, 它们的翻译都具有相同的类型. "
    "由有限指称性质, 其中有两个是观察等价的, 并且由于这是一个宏翻译, 这两个源项在" EFF
    "中也是观察等价的. 但每一对不同的" (^ $tick $n) "项都可以用一个适当的处理器在观察上区分开来. "
    "完整的细节见Forster的论文 (2016). 第二部分由" (Ref "thm-del-mon-typed") "推出.")
   (P "至于剩下的四种可能性, 我们已经看到存在一个保持可类型化性的宏翻译"
      (Span (TYPED DEL) "&rarr;" (TYPED MON)) " (" (Ref "thm-del-mon-typed")
      "), 但我们猜想不存在保持可类型化性的翻译" (Span (TYPED MON) "&rarr;" (TYPED DEL)) ", "
      (Span (TYPED DEL) "&rarr;" (TYPED EFF)) "或" (Span (TYPED MON) "&rarr;" (TYPED EFF)) ".")
   (P "回到无类型的翻译, 我们要强调, 虽然宏表达力刻画了编程语言特性在表达力上的一些直觉性的差别, "
      "但它仍有不尽如人意之处, 因为并非所有宏翻译都具有同等的地位.")
   (P "把到" EFF "的翻译与其他翻译区分开来的一个具体特征是, 它们满足严格的模拟, 而所有其他翻译只满足同余意义下的模拟. "
      "原则上, 这可能会有实际的后果, 因为管理性归约可能被推迟并拖慢计算. 话虽如此, 我们没有具体的证据表明这在实践中是一个问题.")
   (P "考察" EFF "与其他演算之间的翻译, 在一个明显的意义上, 到" EFF "的翻译比从" EFF
      "出发的翻译" (Q "更简单") ". 这一直觉也延伸到Piróg et al. (2019) 的多态类型翻译. "
      "他们从定界延续到效应处理器的翻译只依赖于多态运算这一自然概念, 而反方向的翻译则依赖于一种专门定制的回答类型多态变体. "
      "在我们的设定中, 从" DEL "和" MON "到" EFF "的翻译是直接的, 而从" EFF "到" MON "和" DEL
      "的翻译则带有一种使用延续单子的双重否定翻译的意味, 或者是使用自由单子的深嵌入.")
   ))
