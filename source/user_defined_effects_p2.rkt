#lang racket
(provide user_defined_effects_p2)
(require SMathML "user_defined_effects_defs.rkt")
;local notation
(define $H^ret (^ $H $return))
(define $H^op (^ $H $op))
(define (OpCall op V) (Ap op V))
(define $blank (Mi "_"))
(define (Arity op A B) (: op $: (&-> A B)))
(define (Eff1 op A B) (cur0 (Arity op A B)))
(define (Dg x) (app (Den x) $gamma))
(define $TSigma (_ $T:r Σ))
(define $op_p (_ $op $p))
(define $op_q (_ $op $q))
(define $tickn (^ $tick $n))
(define (LayerT E C T) (Layer E $alpha C T))
(define $Lm (LayerT $E $C $T))
(define $where-T (Where $N_u:r $N_b:r))
(define (XiJ Th G E P Q X)
  (: Ξ (bra0 (: Th $semi0 G (_ $vdash E) (&cm P Q) $: X))))
(define (Subst/ M V x) (: M (bra0 (&/ V x))))
;figure 9: EFF syntax and operational semantics
(define fig9a
  (split16
   (Gram
    (list (: $M $cm $N) "::=" $..h "计算")
    (list "" "|" (OpCall $op $V) "运算调用")
    (list "" "|" (Handle $M $H) "处理构造"))
   (Gram
    (list $H "::=" "" "处理器")
    (list "" "" (RetC $x $M) "返回子句")
    (list "" "|" (&uplus $H (OpC $op $p $k $N)) "运算子句"))))
(define fig9b
  (RLines
   (: (FH "帧与上下文") $quad
      (Gram (list $F:cal "::=" (: $..h $bar (Handle $hole $H)) "计算帧")))
   (FH "Beta归约")
   (Tab #:attr* '((columnspacing "1em")) "left left"
        (list (Txt "(" (It "ret") ")")
              (&~>b (Handle (par0 (Ret $V)) $H) (Subst/ $H^ret $V $x)))
        (list (Txt "(" (It "op") ")")
              (&~>b (Handle (Plug $H:cal (OpCall $op $V)) $H)
                    (Subst* $H^op $V $p
                            (Thunk (Lam $x (Handle (Plug $H:cal (Ret $x)) $H))) $k))))))
;figure 10: boolean state in EFF
(define fig10a
  (Tab "left center left"
       (list $toggle $= (curb (Lines (: (Seq $x (OpCall $get:op $unit) (Mrow))
                                         (Seq $y (Ap (Force $not) $x) (Mrow))
                                         (OpCall $put:op $y) $semi)
                                      (Ret $x))))
       (list $H_ST $= (curb (Tab "left left left"
                                 (list (Ap $return $x) $mapsto: (Lam $s (Ret $x)))
                                 (list (Ap $get:op $blank $k) $mapsto: (Lam $s (Ap (Force $k) $s $s)))
                                 (list (Ap $put:op $s^ $k) $mapsto: (Lam $blank (Ap (Force $k) $unit $s^))))))
       (list $runState $= (Thunk (Lam $c (Handle (Force $c) $H_ST))))))
(define fig10b
  (Lines
   (: $toggle $: (UT $State (Fr $bit)))
   (: $H_ST $: (HType $bit $State $emptyset (&-> $bit (Fr $bit))))
   (: (&= $State (SetE (Arity $get:op $1 $bit) (Arity $put:op $bit $1))) $: $Eff)
   (: $runState $: (U0 (&-> (par0 (UT $State (Fr $bit))) $bit (Fr $bit))))))
;figure 11: EFF kinding and typing
(define (KjV A) (Kj Θ A $Val:k))
(define fig11
  (RLines
   (split16
    (Tab "left"
         (list (FH "种类与类型"))
         (list (Gram (list $E "::=" $..h "效应")
                     (list "" "|" (&uplus (Eff1 $op $A $B) $E) "元数指派")
                     (list $K "::=" $..h "种类")
                     (list "" "|" $Handler "处理器")
                     (list $R "::=" (HType $A $E $E^ $C) "处理器类型"))))
    (Tab "left"
         (list (FH "效应种类判断"))
         (list (Rule (Lines (KjV $A) (KjV $B) (split8 (&notin $op $E) (Kj Θ $E $Eff)))
                     (Kj Θ (&uplus (Eff1 $op $A $B) $E) $Eff)))))
   (split16
    (Tab "left"
         (list (FH "计算类型判断"))
         (list (Rule (&in (par0 (Arity $op $A $B)) $E) (Vj Θ Γ $V $A)
                     (Cj Θ Γ $E (OpCall $op $V) (Fr $B))))
         (list (Rule (Cj Θ Γ $E $M (Fr $A)) (Vj Θ Γ $H (HType $A $E $E^ $C))
                     (Cj Θ Γ $E^ (Handle $M $H) $C))))
    (Tab "left"
         (list (: (FH "处理器种类判断") $quad (Boxed (Kj Θ $R $Handler))))
         (list (Rule (KjV $A) (Kj Θ (&cm $E $E^) $Eff) (Kj Θ $C (Comp $E^))
                     (Kj Θ (HType $A $E $E^ $C) $Handler)))))
   (: (FH "处理器类型判断") $quad (Boxed (Vj Θ Γ $H $R)) $quad
      (par0 (&cm (Kj Θ Γ $Context) (: $R $: $Handler))))
   (Rule (Cj Θ (&cm Γ (: $x $: $A)) $E $M $C)
         (_ (bra0 (Cj Θ (&cm Γ (: $p $: $A_i) (: $k $: (UT $E (par0 (&-> $B_i $C))))) $E $N_i $C)) $i)
         (Vj Θ Γ (&uplus (RetC $x $M) (_ (cur0 (: (Ap $op_i $p $k) $mapsto: $N_i)) $i))
             (HType $A (_ (cur0 (Arity $op_i $A_i $B_i)) $i) $E $C)))))
;figure 12: EFF denotational semantics
(define fig12
  (RLines
   (split16
    (Tab "left"
         (list (FH "效应"))
         (list (&:= (Den $E)
                    (_ $T:r (SetB (: $op_p $: (Den $B))
                                  (&cm (&in (par0 (Arity $op $A $B)) $E) (&in $p (Den $A))))))))
    (Tab "left"
         (list (FH "处理器类型"))
         (list (&:= (Den0 (HType $A $E $E^ $C))
                    (&times (SetB (: (Den0 $E) (Mtext "-代数, 载体为&nbsp;") (Carrier (Den0 $C))))
                            (^ (Carrier (Den0 $C)) (Den0 $A)))))))
   (FH "计算项")
   (Tab "left left"
        (list (&:= (Dg (OpCall $op $V))
                   (: (_ $op (: (Den $V) $gamma)) (_ (Ang (Ap $return $a)) (&in $a (Den $B)))))
              "")
        (list (&:= (Dg (Handle $M $H)) (&>>= (Dg $M) $f))
              (: (Mtext "其中") $quad (&= (app (Den0 $H) $gamma) (Ang $D (: $f $: (&-> (Den0 $A) (Carrier (Den0 $C)))))))))
   (FH "处理器项")
   (Tab "left"
        (list (: (&:= (Dg (&uplus (RetC $x $M) (_ (cur0 (: (Ap $op_i $p $k) $mapsto: $N_i)) $i)))
                      (Ang $D $f))
                 $quad (Mtext "其中") $D (Mtext "的代数结构和") $f (Mtext "由以下给出:")))
        (list (Ind 2 (split16
                      (&:= (: (_ (Den0 $op_q) $D) (_ (Ang $xi_a) $a))
                           (app (Den $N_op) (: $gamma (bra0 (&cm (&/ $q $p) (&/ (_ (Ang $xi_a) $a) $k))))))
                      (&:= (app $f $a) (app (Den $M) (: $gamma (bra0 (&/ $a $x)))))))))))
;figure 13: MON syntax and operational semantics
(define fig13a
  (Gram
   (list (: $M $cm $N) "::=" $..h "计算")
   (list "" "|" (Reflect $N) "反射")
   (list "" "|" (Reify $N $T) "具体化")
   (list $T "::=" "" "单子")
   (list "" "" (: $where:k (cur0 (: (Ret $x) $= $M $semi))) "返回子句")
   (list "" "" (Ind 2.5 (: (&>>= $y $f) $= $N (Mo "}"))) "绑定子句")))
(define fig13b
  (RLines
   (: (FH "帧与上下文") $quad (Gram (list $F:cal "::=" (: $..h $bar (Reify $hole $T)) "计算帧")))
   (FH "Beta归约")
   (: (Mtext "对每个") $quad
      (&= $T (: $where:k (cur0 (: (Lam $x $N_u:r) $semi (Lam $y (Lam $f $N_b:r)))))) (Mtext ":"))
   (Tab #:attr* '((columnspacing "1em")) "left left"
        (list (Txt "(" (It "ret") ")") (&~>b (Reify (Ret $V) $T) (Subst/ $N_u:r $V $x)))
        (list (Txt "(" (It "reflection") ")") (: (Reify (Plug $H:cal (Reflect $N)) $T) $~>b))
        (list "" (Ind 2 (Subst* $N_b:r (Thunk $N) $y
                               (Thunk (par0 (Lam $x (Reify (Plug $H:cal (Ret $x)) $T)))) $f))))))
;figure 14: boolean state in MON
(define fig14a
  (Tab "left center left"
       (list $toggle $= (curb (Lines (: (Seq $x (Force $get) (Mrow))
                                         (Seq $y (Ap (Force $not) $x) (Mrow))
                                         (Ap (Force $put) $y) $semi)
                                      (Ret $x))))
       (list $get $= (Thunk (Reflect (Lam $s (tu0 $s $s)))))
       (list $put $= (Thunk (Lam $s^ (Reflect (Lam $blank (tu0 $unit $s^))))))
       (list $State $= (: $where:k
                          (curb (Tab "left center left"
                                     (list (Ap $return $x) $= (: (Lam $s (tu0 $x $s)) $semi))
                                     (list (&>>= $f $k) $= (: (Lam $s (Seq (tu0 $x $s^) (Ap $f $s) (Mrow)))))
                                     (list "" "" (Ap (Force $k) $x $s^))))))
       (list $runState $= (Thunk (Lam $c (Reify (Force $c) $State))))))
(define fig14b
  (Lines
   (: $toggle $: (UT $State (Fr $bit)))
   (: $get $: (UT $State (Fr $bit)))
   (: $put $: (UT $State (par0 (&-> $bit (: $F $1)))))
   (: $emptyset $prec $instance-monad)
   (Ind 1 (: (par0 (: $alpha $. (&-> $bit (Fr (par0 (&times $alpha $bit)))))) $State $: $Eff))
   (: $runState $: (U0 (&-> (par0 (UT $State (Fr $bit))) $bit (Fr (par0 (&times $bit $bit))))))))
;figure 15: MON kinding and typing
(define $C:b/a (: $C (bra0 (&/ $beta $alpha))))
(define $C:A/a (: $C (bra0 (&/ $A $alpha))))
(define (Lm E T) (Layer E $alpha $C T))
(define fig15
  (RLines
   (: (FH "种类与类型") $quad
      (Gram (list $E "::=" $..h "效应")
            (list "" "|" (Lm $E $T) "分层单子")))
   (: (FH "效应种类判断") $quad
      (Rule (Kj (&cm Θ $alpha) $C (Comp $E)) (: $vdash_m $T $: (Lm $E $T))
            (Kj Θ (Lm $E $T) $Eff)))
   (: (FH "单子类型判断") $quad (Boxed (Mj Θ $T $E)))
   (Ind 2 (Rule (Cj (&cm Θ $alpha) (: $x $: $alpha) $E $N_u:r $C)
                (Cj (&cm Θ $alpha $beta) (&cm (: $y $: (UT $E $C)) (: $f $: (UT $E (par0 (&-> $alpha $C:b/a)))))
                    $E $N_b:r $C:b/a)
                (Lines (: Θ $vdash_m (Where $N_u:r $N_b:r) $:)
                       (Ind 2 (: $E $prec $instance-monad (par0 (: $alpha $. $C)) (Where $N_u:r $N_b:r))))))
   (FH "计算类型判断")
   (split16
    (Rule (Cj Θ Γ $E $N $C:A/a)
          (Cj Θ Γ (Lm $E $T) (Reflect $N) (Fr $A)))
    (Rule (Mj Θ $T (Lm $E $T)) (Cj Θ Γ (Lm $E $T) $N (Fr $A))
          (Cj Θ Γ $E (Reify $N $T) $C:A/a)))))
;figure 16: MON denotational semantics
(define (th/ . ax*)
  (par0 (: $theta (bra0 (apply &cm (let loop ((l ax*))
                                     (if (null? l) '()
                                         (cons (: (car l) $mapsto:s (cadr l)) (loop (cddr l))))))))))
(define fig16
  (split16
   (Tab "left"
        (list (FH "效应"))
        (list (&:= (Den (: $E $prec $instance-monad (par0 (: $alpha $. $C)) $N_u:r $N_b:r))
                   (Ang $T $return $>>=)))
        (list (: (Mtext "其中") $quad
                 (Tab "left left"
                      (list (&:= (: $T $X) (Carrier (_ (Den0 $C) (th/ $alpha $X))))
                            (&:= (^ $return $X) (: (_ (Den0 $N_u:r) (th/ $alpha $X)) $: (&-> $X (: $T $X)))))
                      (list (&:= (^ $>>= (&cm $X $Y))
                                 (: (_ (Den0 $N_b:r) (th/ $alpha_1 $X $alpha_2 $Y))
                                    $: (&-> (: $T $X) (par0 (&-> $X (: $T $Y))) (: $T $Y))))
                            "")
                      (list (Mtext "(假定它们构成一个单子)") "")))))
   (Tab "left"
        (list (FH "单子"))
        (list (&:= (Den0 (Mj Θ $T $E)) (Den0 $E)))
        (list (FH "计算项"))
        (list (&:= (app (Den0 (Reify $N $T)) $gamma) (app (Den0 $N) $gamma)))
        (list (&:= (app (Den0 (Reflect $N)) $gamma) (app (Den0 $N) $gamma))))))
;figure 17: DEL syntax and operational semantics
(define fig17a
  (Gram
   (list (: $M $cm $N) "::=" $..h "计算")
   (list "" "|" (Shift0 $k $M) "shift-0")
   (list "" "|" (Reset $M $x $N) "reset")))
(define fig17b
  (RLines
   (: (FH "帧与上下文") $quad (Gram (list $F:cal "::=" (: $..h $bar (Reset $hole $x $N)) "计算帧")))
   (FH "Beta归约")
   (Tab #:attr* '((columnspacing "1em")) "left left"
        (list (Txt "(" (It "ret") ")") (&~>b (Reset (par0 (Ret $V)) $x $M) (Subst/ $M $V $x)))
        (list (Txt "(" (It "capture") ")") (: (Reset (Plug $H:cal (Shift0 $k $M)) $x $N) $~>b))
        (list "" (Ind 2 (Subst/ $M (Lam $y (Reset (Plug $H:cal (Ret $y)) $x $N)) $k))))))
;figure 18: boolean state in DEL
(define fig18a
  (Tab "left center left"
       (list $toggle $= (curb (Lines (: (Seq $x (Force $get) (Mrow))
                                         (Seq $y (Ap (Force $not) $x) (Mrow))
                                         (Ap (Force $put) $y) $semi)
                                      (Ret $x))))
       (list $get $= (Thunk (Shift0 $k (Lam $s (Ap (Force $k) $s $s)))))
       (list $put $= (Thunk (Lam $s^ (Shift0 $k (Lam $blank (Ap (Force $k) $unit $s^))))))
       (list $runState $= (Thunk (Lam $c (Reset (Force $c) $x (Lam $s $x)))))))
(define fig18b
  (Lines
   (: $toggle $: (UT $State (Fr $bit)))
   (: $get $: (UT $State (Fr $bit)))
   (: $put $: (UT $State (par0 (&-> $bit (: $F $1)))))
   (: $runState $: (U0 (&-> (par0 (UT $State (Fr $bit))) $bit (Fr $bit))))
   (: (&= $State (&cm $emptyset (&-> $bit (Fr $bit)))) $: $Eff)))
;figure 19: DEL kinding and typing
(define fig19
  (RLines
   (split16
    (: (FH "种类与类型") $quad
       (Gram (list $E "::=" $..h "效应")
             (list "" "|" (&cm $E $C) "外围延续类型")))
    (: (FH "效应种类判断") $quad
       (Rule (Kj Θ $E $Eff) (Kj Θ $C (Comp $E))
             (Kj Θ (&cm $E $C) $Eff))))
   (FH "计算类型判断")
   (split16
    (Rule (Cj Θ (&cm Γ (: $k $: (UT $E (par0 (&-> $A $C))))) $E $M $C)
          (Cj Θ Γ (&cm $E $C) (Shift0 $k $M) (Fr $A)))
    (Rule (Cj Θ Γ (&cm $E $C) $M (Fr $A)) (Cj Θ (&cm Γ (: $x $: $A)) $E $N $C)
          (Cj Θ Γ $E (Reset $M $x $N) $C)))))
(define user_defined_effects_p2
  (list
   (H2. "效应处理器: " EFF #:id "sec-eff")
   (P "代数效应与处理器为带有用户定义效应的模块化编程提供了一个基础 (Kammar et al., 2013; Kiselyov et al., 2013; "
      "Bauer &amp; Pretnar, 2015; Hillerström &amp; Lindley, 2016; Leijen, 2017; Lindley et al., 2017). "
      "可编程的效应处理器产生于Plotkin &amp; Power的计算效应的指称理论 (2002), "
      "这一理论研究在单子效应模型的代数展示中使用额外结构所带来的后果. "
      "这一说明通过把产生效应的句法构造作为" (Em "单子的代数运算") " (Plotkin &amp; Power, 2003) 纳入理论, "
      "精化了Moggi的单子说明 (1989): 每个单子都伴随着一集句法运算, 它们的相互作用由一集方程, "
      "即一个代数理论来指定, 而这个代数理论完全确定了这个单子. "
      "为了把异常处理器纳入这一说明, Plotkin &amp; Pretnar (2009) 把异常处理器推广为效应处理器, "
      "它们处理任意的代数效应, 并且遵循Levy的CBPV, 给出了单子的代数的一种计算解释. "
      "通过允许用户声明运算, 效应可以用一种可组合的方式来描述. Bauer &amp; Pretnar (2015) 展示了, "
      "通过为带有这些运算的自由单子定义代数, 用户可以给抽象运算赋予不同的含义, "
      "这类似于Swierstra对自由单子的使用 (2008).")
   (H3. "句法" #:id "sec-eff-syntax")
   (P (Ref "fig-9") "(a) 给出扩展" EFF ", 即Kammar et al.的效应处理器核心演算 (2013). "
      "我们假定有一个属于单独句法类的元素的可数集合, 这些元素称为" (Em "运算名") ", 用" $op
      "表示其中的元素. 对每个运算名" $op ", " EFF "的运算调用构造允许程序员通过传递一个值作为参数, "
      "来调用与" $op "相关联的效应. 运算名是语言所拥有的效应的唯一接口. "
      "处理构造允许程序员使用一个处理器来解释给定返回者计算的运算调用. 处理器由两种子句指定. "
      "一个" (Em "返回子句") "描述如何处理最终的返回值. 一个" (Em "运算子句") "描述如何调用运算"
      $op ". 变量" $p "在运算子句的主体中绑定来自运算调用的值, 它完全类似于异常处理器中的异常变量. "
      "然而, 与异常不同, 更一般的效应 (例如从内存读取或向内存写入) 可以恢复. "
      "因此, 运算子句的主体还可以访问运算调用处的延续" $k ".")
   ((Figure* #:id "fig-9")
    EFF ". (a) 对" (Ref "fig-2") "的句法扩展, (b) 对" (Ref "fig-3") "的操作语义扩展."
    (MB (Tab "center" (list fig9a) (list (Txt "(a)"))))
    (MB (Tab "center" (list fig9b) (list (Txt "(b)")))))
   ((Example* #:id "ex-state-eff")
    (Ref "fig-10") "(a) 在" EFF "中表达用户定义的布尔状态. 处理器" $H_ST
    "以当前状态为参数. 当计算终止时, 我们丢弃这个状态. 当程序调用" $get:op
    "时, 处理器返回当前状态 (" $s ") 并保持它不变. 当程序调用" $put:op
    "时, 处理器返回单位值并把状态更新为新提供的值 (" $s^ ").")
   ((Figure* #:id "fig-10")
    EFF "中用户定义的布尔状态. (a) 项. (b) 类型."
    (MB (split16 (Tab "center" (list fig10a) (list (Txt "(a) 项")))
                 (Tab "center" (list fig10b) (list (Txt "(b) 类型"))))))
   (H3. "操作语义" #:id "sec-eff-op")
   (P (Ref "fig-9") "(b) 给出" EFF "对" MAM "的操作语义的扩展. 计算帧" $F:cal
      "现在包括处理构造, 而纯帧" $P:cal "则不包括, 这使得被处理的计算可以在处理器之下进行" $beta
      "归约. 我们为新加入的构造添加两种" $beta "归约情形. 当处理器内部的返回者计算被完全求值时, "
      "返回子句用返回值继续进行. 当处理器内部的返回者计算需要对一个运算调用求值时, 纯上下文" $H:cal
      "的定义保证了" $H:cal "恰好是由处理器定界的运算调用的延续. 换言之, "
      "它保证了位于可约式根部的处理器是调用栈中离该运算调用最近的处理器. "
      "然后, 与所调用的运算相对应的运算子句用所提供的参数和当前的延续继续进行. "
      "把处理器重新包裹在这个延续外面, 保证了在延续中调用的所有运算调用都以同样的方式被处理.")
   ((Example* #:id "ex-state-eff-run")
    "在这个语义下, " (Ref "fig-10") "中用户定义的状态的行为符合预期:"
    (MB (: (Ap (Force $runState) $toggle $True:l) $~>*
           (Ap (par0 (Handle $True:l $H_ST)) $False:l) $~>* $True:l))
    "更一般地, 处理器" $H_ST "表达了" (Em "动态作用域的") "状态 (Kammar &amp; Pretnar, 2017). "
    "关于状态和其他效应的更多处理器, 见Pretnar的教程 (2015).")
   ((Figure* #:id "fig-11")
    EFF "的种类判断和类型判断 (扩展" (Ref "fig-5") "和" (Ref "fig-6") ")."
    (MB fig11))
   (H3. "类型与效应系统" #:id "sec-eff-types")
   (P (Ref "fig-11") "给出" EFF "对种类系统和类型系统的扩展. " EFF
      "中的效应标注是来自有限签名的函数, 它们给每个运算名指派其参数类型" $A "和返回类型" $B
      ". 我们为处理器类型添加一个新的种类, 它描述处理器能够处理的种类和返回者类型, "
      "以及处理子句的种类和计算类型.")
   (P "在效应的种类判断中, 每个运算的元数指派中的类型必须是值类型. "
      "处理器的种类判断要求所涉及的所有类型和效应都是种类良好的.")
   (P "计算类型判断现在对每个新的计算构造各包含两条额外的规则. "
      "当参数类型和返回类型与效应标注中的元数指派一致时, 一个运算调用是良类型的. "
      "当被处理的计算的类型和效应以及该构造的类型和效应与处理器类型中的类型和效应一致时, "
      "处理构造的一个实例是良类型的. 被处理的运算的集合必须与效应标注中的运算集合严格一致. "
      "绑定到返回值的变量具有处理器类型中的返回者类型. 在每个运算子句中, "
      "被绑定的参数变量具有来自该运算的元数指派的参数类型, 而延续变量的输入类型与该运算的元数指派中的返回类型相匹配. "
      "所有运算子句的总体类型与处理器的计算类型一致. "
      "处理器类型上的第二个效应标注与延续以及运算子句和返回子句的主体上的效应标注相匹配.")
   ((Example* #:id "ex-types-eff")
    (Ref "fig-10") "(b) 给出了布尔状态项的类型.")
   (H3. "操作元理论" #:id "sec-eff-op-meta")
   (P "我们沿用" MAM "的展开方式.")
   ((Theorem* #:id "thm-eff-safety")
    "(" EFF "安全性) 良类型的程序不会出错: 对于所有封闭的" EFF "返回者"
    (Cj Θ (Mrow) $emptyset $M (Fr $A)) ", 要么对某个" (Cj Θ (Mrow) $emptyset $N (Fr $A))
    "有" (&~> $M $N) ", 要么对某个" (Vj Θ (Mrow) $V $A) "有" (&= $M (Ret $V)) ".")
   (P "直接的进展-保持证明在Abella形式化中.")
   ((Theorem* #:id "thm-eff-termination")
    "(" EFF "终止性) 不存在无穷的归约序列: 对于所有" EFF "项"
    (Cj (Mrow) (Mrow) $emptyset $M (Fr $A)) ", 我们有" (: $M $~/>inf)
    ", 并且存在唯一的" (Vj (Mrow) (Mrow) $V $A) "使得" (&~>* $M (Ret $V)) ".")
   (P "证明遵循" (Ref "thm-mam-termination") "的证明, 只是把单子提升换成代数效应的一个民间单子提升 "
      "(Kammar, 2014; Kammar &amp; McDermott, 2018).")
   (P "我们像在" MAM "中一样为" EFF "定义基本类型, 填充后的上下文, " $simeq "和" $simeq_c ".")
   (H3. "指称语义" #:id "sec-eff-den")
   (P "我们现在给出" EFF "的一个集合论指称语义. 首先, 回顾泛代数和范畴代数中的以下概念. 一个"
      (Em "签名") Σ "是一个序对, 它由一个集合" (Carrier Σ) " (我们把它的元素称为" (Em "运算符号")
      ") 和一个从" (Carrier Σ) "出发的函数" (_ $arity Σ) "组成, 后者给每个运算符号"
      (&in $varphi (Carrier Σ)) "指派一个 (可能无穷的) 集合" (app $arity $varphi) ". 当"
      (&in $varphi (Carrier Σ)) "且" (&= (app (_ $arity Σ) $varphi) $A) "时, 我们记"
      (&in (par0 (: $varphi $: $A)) Σ) ". 给定一个签名" Σ "和一个集合" $X ", 我们归纳地构造"
      $X (Em "上的" Σ "-项") "的集合" (: $TSigma $X) ":"
      (MB (split16 (: $t (Mo "::=") $x $bar (: $varphi (_ (Ang $t_a) (&in $a $A))))
                   (par0 (&cm (&in $x $X) (&in (par0 (: $varphi $: $A)) Σ))))))
   (P "指派" $TSigma "与以下指派一起构成一个单子:"
      (MB (split16 (&:= (Ap $return $x) $x)
                   (&:= (&>>= $t $f) (: $t (_ (bra0 (&/ (app $f $x) $x)) (&in $x $X))))
                   (par0 (: $f $: (&-> $X (: $TSigma $Y))))))
      (: $TSigma "-代数") (Ang $C (^ $>>= $C)) "与同一载体上的" (Em Σ "-代数")
      "一一对应. 后者是序对" (Ang $C (Den0 $-)) ", 其中" (Den0 $-) "给每个"
      (&in (par0 (: $varphi $: $A)) Σ) "指派一个从" $C "的元素的" $A "元组到" $C "的函数"
      (: (Den0 $varphi) $: (&-> (^ $C $A) $C)) ". 这个双射由令" (: (^ $>>= $C) $f) "为"
      (: $f $: (&-> $X (Carrier $C))) "到" (: $TSigma $X) "的" Σ "-同态扩张给出:"
      (MB (split16 (&:= (pare (: $x (^ $>>= $C) $f)) (app $f $x))
                   (&:= (pare (: $varphi (_ (Ang $t_a) (&in $a $A)) (^ $>>= $C) $f))
                        (: (Den0 $varphi) (_ (Ang (&>>= $t_a $f)) (&in $a $A)))))))
   ((Figure* #:id "fig-12")
    EFF "的指称语义 (扩展" (Ref "fig-7") "和" (Ref "fig-8") ")."
    (MB fig12)
    (P "{译注: 原文中" (Den $E) "的定义里写作" (: $op_p $: (Den $A)) ", 但运算符号" $op_p
       "的元数应当是返回类型的指称" (Den $B) " (参见下文中" (OpCall $op $V)
       "的指称), 应为笔误.}"))
   (P EFF "的指称语义由以下对" MAM "的指称语义的扩展给出. 给定一个类型变量指派" $theta
      ", 我们给每个处理器类型指派一个序对" (&= (Den (Kj Θ $R $Handler)) (Ang $C $f))
      ", 它由一个代数" $C "和一个到这个代数的载体" (Carrier $C) "的函数" $f "组成.")
   (P (Ref "fig-12") "给出" EFF "如何扩展" MAM "的指称语义. 每个效应" $E
      "产生一个签名, 它的运算符号是" $E "中的运算名, 并用相应参数类型的指称中的一个元素作标记. "
      "这个签名产生效应" $E "所指称的单子. 当" (&= $E $emptyset) "时, 所导出的签名是空的, "
      "并产生恒等单子, 因此这个语义函数扩展了" MAM "的语义. 返回" $A "-值, 使用类型为" $C "的" $E^
      "-计算的" $E "-计算的处理器指称一个序对. 它的第一个分量是载体" (Carrier (Den $C)) "上的一个"
      (Den $E) "-代数结构, 它可能与" (Den $C) "已经拥有的" (Den $E^) "-代数结构毫无关系. "
      "第二个分量是一个从" (Den $A) "到载体" (Carrier (Den $C)) "的函数.")
   (P "在效应类型" $E "下, 其中" (&in (Arity $op $A $B) $E) ", " (OpCall $op $V) "的指称是代数项"
      (: (_ $op (app (Den $V) $gamma)) (_ (Ang $b) (&in $b (Den $B))))
      ". 处理构造的指称使用处理器的指称的第二个分量的Kleisli扩张. "
      "处理器项的指称通过为相关联的签名" Σ "定义一个" Σ "-代数来定义" $TSigma "-代数. "
      $op "的运算子句使我们能够解释与" $op "相关联的每个运算符号. 返回子句的指称给出处理器的第二个分量.")
   (H3. "指称元理论" #:id "sec-eff-den-meta")
   (P "我们重复证明充分性的步骤.")
   ((Theorem* #:id "thm-eff-compositionality")
    "(" EFF "组合性) 一个项的意义只依赖于它的子项的意义: 对于" (XiJ Θ Γ $E $P $Q $X)
    "中所有的良类型填充后的" EFF "上下文对" (_ $M $P) ", " (_ $M $Q) ", 若" (&= (Den0 $P) (Den0 $Q))
    ", 则" (&= (Den0 (_ $M $P)) (Den0 (_ $M $Q))) ".")
   (P "证明与" MAM "的" (Ref "thm-mam-compositionality") "思路相同: 对填充后的上下文作归纳.")
   ((Theorem* #:id "thm-eff-soundness")
    "(" EFF "可靠性) 归约保持语义: 对于每一对良类型的" EFF "项" (Cj Θ Γ $E (&cm $P $Q) $X)
    ", 若" (&simeq_c $P $Q) ", 则" (&= (Den0 $P) (Den0 $Q)) ". 特别地, 对于每个基本类型的良类型封闭项"
    (Cj (Mrow) (Mrow) $emptyset $P (Fr $G)) ", 若" (&~>* $P (Ret $V)) ", 则" (&= (Den0 $P) (Den0 $V)) ".")
   (P "我们的证明与" MAM "的可靠性" (Ref "thm-mam-soundness") "相同, 只是对" $~>b
      "多了两种情形. 我们像对" MAM "那样组合前面的结果:")
   ((Theorem* #:id "thm-eff-adequacy")
    "(" EFF "充分性) 指称等价蕴涵上下文等价: 对于所有良类型的" EFF "项" (Cj Θ Γ $E (&cm $P $Q) $X)
    ", 若" (&= (Den0 $P) (Den0 $Q)) ", 则" (&simeq $P $Q) ".")
   (P "因此, " EFF "也有一个行为良好的操作语义: 对于所有良类型的计算" (Cj Θ Γ $E (&cm $M $M^) $C)
      ", 若" (&~>c $M $M^) ", 则" (&simeq $M $M^) ".")
   (H2. "单子反射: " MON #:id "sec-mon")
   (P "Moggi (1989) 把计算效应概念化为单子, 并用它们给各种不同的效应提供统一的指称语义. "
      "Spivey (1990) 和Wadler (1990) 引入了基于单子的编程抽象, 使得新的效应可以被声明, 并且可以像原生效应一样使用. "
      "例子包括语法分析 (Hutton &amp; Meijer, 1998), 回溯和约束求解 (Schrijvers et al., 2013), "
      "以及机械化推理 (Bulwahn et al., 2008; Ziliani et al., 2015). "
      "现在, 甚至在OCaml {原注: " (Href "http://www.cas.mcmaster.ca/~carette/pa_monad/" "http://www.cas.mcmaster.ca/~carette/pa_monad/")
      "}, Scheme {原注: " (Href "http://okmij.org/ftp/Scheme/monad-in-Scheme.html" "http://okmij.org/ftp/Scheme/monad-in-Scheme.html")
      "} 和C++ (Sinkovics &amp; Porkoláb, 2013) 这样的非纯语言中也有用于单子式编程的库.")
   (P "把单子用作用户定义效应的抽象的语言, 通常会采用其他机制来支持它们--通常是一种重载解析机制, "
      "例如Haskell和Coq中的类型类, 以及OCaml中的函子/隐式参数. 因此, 这类说明并不把单子本身作为一种抽象来研究, "
      "而是与实现细节以及来自所添加机制的概念交织在一起. Filinski关于单子反射的工作 (1994; 1996; 1999; 以及2010) "
      "为把单子纳入编程语言提供了一种更规范的抽象. 在他的演算中, 用户定义的单子是独立存在的.")
   (H3. "句法" #:id "sec-mon-syntax")
   (P (Ref "fig-13") "(a) 给出" MON "的句法. " (Where $N_u:r $N_b:r) "构造在项" $N_u:r "中绑定" $x
      ", 在" $N_b:r "中绑定" $y "和" $f ". 项" $N_u:r "描述单位, 项" $N_b:r
      "描述Kleisli扩张/绑定运算. 我们将在描述" MON "的类型系统时解释关键字" $where:k
      "的选择. 使用单子, 程序员可以把程序写得就好像新的效应是语言原生的一样. "
      "我们把效应看起来是原生的这种编程模式称为效应的" (Em "不透明") "视角. 相反, 当代码可以直接以效应所定义的单子来访问效应的实现时, "
      "就出现了" (Em "透明") "模式. " (Em "反射") "构造" (Reflect $N)
      "允许程序员把以透明模式执行的代码嫁接到以不透明模式执行的代码块中. " (Em "具体化") "构造"
      (Reify $N $T) "把一块不透明的代码变为由效应的实现所得到的结果.")
   ((Figure* #:id "fig-13")
    MON ". (a) 句法 (扩展" (Ref "fig-2") "). (b) 操作语义 (扩展" (Ref "fig-3") ")."
    (MB (split16 (Tab "center" (list fig13a) (list (Txt "(a)")))
                 (Tab "center" (list fig13b) (list (Txt "(b)"))))))
   ((Example* #:id "ex-state-mon")
    (Ref "fig-14") "(a) 使用标准的" $State "单子在" MON "中表达用户定义的布尔状态. 为了表达" $get "和"
    $put ", 我们反射状态单子相应运算的具体定义. 为了运行一个计算, 我们使用具体化来得到计算的单子表示, "
    "即一个状态变换器, 并把它应用于初始状态.")
   ((Figure* #:id "fig-14")
    MON "中用户定义的布尔状态."
    (MB (split16 (Tab "center" (list fig14a) (list (Txt "(a)")))
                 (Tab "center" (list fig14b) (list (Txt "(b)"))))))
   (H3. "操作语义" #:id "sec-mon-op")
   (P (Ref "fig-13") "(b) 描述对操作语义的扩展. " (It "ret") "迁移使用用户定义的单子返回来具体化一个值. "
      "为了解释" (It "reflection") "迁移, 注意纯上下文" $H:cal
      "捕获了反射点处的延续, 它由外围的具体化定界, 并带有效应" $T "的不透明视角. 被反射的计算" $N
      "则以透明的方式看待这个效应. 通过具体化" $H:cal ", 我们可以使用用户定义的单子绑定把两者嫁接在一起.")
   ((Example* #:id "ex-state-mon-run")
    "在这个语义下, 我们有"
    (MB (&~>* (Ap (Force $runState) $toggle $True:l) (Ret (tu0 $True:l $False:l))))
    "正如预期.")
   (P "这个例子符合单子反射通常的使用方式, 但它不如效应处理器的版本灵活, 因为" $get "和" $put
      "是具体的函数而不是抽象的运算, 这意味着我们无法对如何解释它们进行抽象. "
      "用单子反射写出一个可以用不同方式解释的" $toggle "版本是可能的, 但需要更多技巧.")
   ((Figure* #:id "fig-15")
    MON "的种类判断和类型判断 (扩展" (Ref "fig-5") "和" (Ref "fig-6") ")."
    (MB fig15))
   (H3. "类型与效应系统" #:id "sec-mon-types")
   (P (Ref "fig-15") "给出对" MAM "的种类和类型系统的面向单子反射的自然扩展. 效应是单子的栈. "
      "空效应是恒等单子. 一个单子" $T "可以通过"
      (MB (Layer $E $alpha $C (Where $M $N)))
      "被" (Em "分层") "到一个已有的栈" $E "之上. 其意图是, 类型构造子" (: $C (bra0 (&/ $- $alpha)))
      "具有一个由返回的主体" $M "和绑定的主体" $N "给出的相关联的单子结构, 并且可以使用来自栈的其余部分"
      $E "的效应. 为了是种类良好的, " $C "必须是一个" $E "-计算, 并且" $T
      "必须是一个良类型的单子: 返回在被某个值" (: $V $: $A) "代换时应当具有类型" $C:A/a ", 而" $>>=
      "的类型应当是一个Kleisli扩张运算.")
   ((Example* #:id "ex-types-mon")
    (Ref "fig-14") "(b) 给出了布尔状态项的类型.")
   (P "单子及其类型的关键字的选择遵循它们在Haskell中的句法. 然而我们要强调, 我们的演算并不包含类型类机制. "
      "单子的" (Em "类型") "包含返回和绑定的" (Em "项") ", 这意味着我们在类型检查期间必须检查项的相等性, "
      "例如, 以保证我们在对具有兼容效应标注的计算进行定序 (就我们的目的而言, " $alpha "等价已经足够). "
      "需要检查项的相等性, 源于我们选择了结构性的, 匿名的单子--在Haskell中, 单子是"
      (Em "名义上") "给出的, 两个单子当且仅当它们具有完全相同的名字时才是兼容的. "
      "由于我们的单子是结构性的, 返回和绑定运算的主体除了它们的直接参数以外必须是封闭的. "
      "如果允许分层单子的定义包含开项, 那么类型上下文中的类型就会通过thunk中的效应标注而包含这些开项, "
      "这就要求我们支持依赖类型的上下文. 单子抽象是参数化的, 因此自然要求使用类型变量, "
      "正是由于这个原因, 我们在基础演算" MAM "中包含了类型变量. "
      "我们选择让单子是结构性的和封闭的, 主要是为了使它们更接近于其他抽象.")
   (P "我们的演算与Filinski的演算 (2010) 的不同之处在于, 我们的效应定义是局部的和结构性的, "
      "而他的效应定义只允许在顶层对新效应进行名义上的声明. 因为我们不允许返回和绑定的主体包含开项, "
      "这两个演算之间的这一区别是次要的. 因此, 两个演算中的效应定义都是" (Em "静态的")
      ", 并且单子绑定可以在编译时解析. Filinski的演算还包含一个复杂的" (Em "效应基")
      "机制, 它允许一个计算通过反射立即使用来自层级中它下面的任何一层的效应, "
      "而我们的演算只允许反射紧挨着的下一层的效应. 然而, 效应基可以在我们的演算中模拟: "
      "单子栈是静态已知的, 并且借助类型信息, 我们可以插入多个反射算子, 把来自较低层的效应提升到当前层.")
   (H3. "操作元理论" #:id "sec-mon-op-meta")
   (P "我们在Abella形式化中证明了" MON "的Felleisen–Wright安全性:")
   ((Theorem* #:id "thm-mon-safety")
    "(" MON "安全性) 良类型的程序不会出错: 对于所有封闭的" MON "返回者"
    (Cj Θ (Mrow) $emptyset $M (Fr $A)) ", 要么对某个" (Cj Θ (Mrow) $emptyset $N (Fr $A))
    "有" (&~> $M $N) ", 要么对某个" (Vj Θ (Mrow) $V $A) "有" (&= $M (Ret $V)) ".")
   (P "和" EFF "一样, " MON "的基本类型与" MAM "的相同. 虽然我们可以用与" MAM "和" EFF
      "相同的方式定义一个观察等价关系, 但我们不会这样做. 作为编程抽象的单子有一个众所周知的概念上的复杂之处--"
      "用户定义的单子必须遵守" (Em "单子律") ". 这些定律是 (集合论/范畴论) 单子的定义中三个方程的句法对应物. "
      "困难在于要决定这样的项之间的相等意味着什么. 自然的候选是观察等价, 但由于上下文本身可以定义额外的单子, "
      "要这样做并不直接. 给单子律一个可接受的操作解释是一个开放问题. 我们通过给" MON "一个" (Em "部分的")
      "指称语义来回避这个问题.")
   (H3. "指称语义" #:id "sec-mon-den")
   (P "我们如下把" MAM "的指称语义扩展到" MON ". 给定一个类型变量指派" $theta
      ", 如果子推导具有良定义的指称, 并且这些数据确实构成一个集合论单子, 我们就给每个单子类型和效应指派一个单子"
      (&= (Den (Mj Θ $T $E)) (Den (Kj Θ $E $Eff))) ". 因此, 只要一个推导的子推导中至少有一个具有未定义的语义, "
      "该推导的指称就是未定义的. 此外, 种类判断的指称的定义现在依赖于项的指称.")
   (P (Ref "fig-16") "把" MAM "的指称语义扩展到" MON ". 只有当用户定义的类型构造子, 返回和绑定构成一个单子时, "
      "分层单子构造的指称才是良定义的. 对于计算项的指称, 回忆"
      (MB (&= (: (_ $T (Den0 (Lm $E $T))) $X) (Carrier (_ (Den0 $C) (th/ $alpha $X)))))
      "因此, 在语义上, 我们可以把任何服从种类判断" (Kj Θ (Fr $A) (Comp (Lm $E $T))) "的类型为" (Fr $A)
      "的计算看作类型为" $C:A/a "的" $E "-计算.")
   ((Figure* #:id "fig-16")
    MON "的指称语义 (扩展" (Ref "fig-7") "和" (Ref "fig-8") ")."
    (MB fig16))
   (P "把这个语义与Filinski原来的语义 (1994) 作比较, 在那里"
      (MB (split16 (&= (Den0 (Reflect $N)) (&>>= (Den0 $N) $id))
                   (&= (Den0 (Reify $N $T)) (: (^ $return $T) (Den0 $N))))))
   (P "为了解释其中的差别, 要记住我们的演算基于CBPV, 而Filinski原来的演算基于纯的" $lambda
      "演算. 具体来说, Filinski把判断" (: $M $: $A) "解释为" (: $M $: (: $T $A))
      ". 对我们而言, 相应的判断是" (: $M $: (Fr $A)) ". 纯" $lambda
      "演算的语义不会在适当的地方插入单子的返回和绑定, 因此Filinski的翻译显式地插入它们. "
      "相反, CBPV会插入返回和绑定 (如果项是纯的, 它们会相互抵消), 因此" MON "的语义不需要添加它们.")
   (H3. "指称元理论" #:id "sec-mon-den-meta")
   (P "我们定义一个" (Em "恰当推导") "为一个对所有类型变量指派其语义都是良定义的推导, 并定义一个"
      (Em "恰当的项或类型") "为一个具有恰当推导的项或类型. 因此, 当一个项所包含的所有句法单子都指称语义上的集合论单子时, "
      "这个项就是恰当的. 在处理" MON "的有类型片段时, 我们把注意力限制在这样的恰当项上, "
      "因为它们反映了单子的预期含义. 这样做使我们能够对恰当项重现" MAM "和" EFF "的元理论.")
   (P "我们像对" MAM "和" EFF "那样定义" (Em "填充后的恰当上下文") ", 附加要求是所有项都是恰当的. 于是等价关系"
      $simeq "和" $simeq_c "的定义与" MAM "和" EFF "的相同.")
   ((Theorem* #:id "thm-mon-termination")
    "(" MON "终止性) 不存在无穷的归约序列: 对于所有" "恰当的" MON "项"
    (Cj (Mrow) (Mrow) $emptyset $M (Fr $A)) ", 我们有" (: $M $~/>inf)
    ", 并且存在唯一的某个" (Vj (Mrow) (Mrow) $V $A) "使得" (&~>* $M (Ret $V)) ".")
   (P "我们的证明使用Lindley &amp; Stark的" (: $top $top) "提升 (2005).")
   ((Theorem* #:id "thm-mon-compositionality")
    "(" MON "组合性) 语义只依赖于子项的语义: 对于" (XiJ Θ Γ $E $P $Q $X)
    "中所有的良类型填充后的" "恰当" MON "上下文对" (_ $M $P) ", " (_ $M $Q) ", 若"
    (&= (Den0 $P) (Den0 $Q)) ", 则" (&= (Den0 (_ $M $P)) (Den0 (_ $M $Q))) ".")
   (P "证明与" MAM "的相同, 只是对" $~>b "多了两种情形. 类似地, 我们有:")
   ((Theorem* #:id "thm-mon-soundness")
    "(" MON "可靠性) 归约保持语义: 对于每一对良类型的" "恰当" MON "项"
    (Cj Θ Γ $E (&cm $P $Q) $X) ", 若" (&simeq_c $P $Q) ", 则" (&= (Den0 $P) (Den0 $Q))
    ". 特别地, 对于每个基本类型的良类型" "恰当" "封闭项" (Cj (Mrow) (Mrow) $emptyset $P (Fr $G))
    ", 若" (&~>* $P (Ret $V)) ", 则" (&= (Den0 $P) (Den0 $V)) ".")
   (P "我们像对" MAM "和" EFF "那样组合前面的结果:")
   ((Theorem* #:id "thm-mon-adequacy")
    "(" MON "充分性) 指称等价蕴涵上下文等价: 对于所有良类型的" "恰当" MON "项"
    (Cj Θ Γ $E (&cm $P $Q) $X) ", 若" (&= (Den0 $P) (Den0 $Q)) ", 则" (&simeq $P $Q) ".")
   (P "因此, " MON "的" (Em "恰当") "片段也有一个行为良好的操作语义: 对于所有良类型的恰当计算"
      (Cj Θ Γ $E (&cm $M $M^) $C) ", 若" (&~>c $M $M^) ", 则" (&simeq $M $M^) ".")
   (P "与" EFF "相反, " MON "的语义是有限的:")
   ((Lemma* #:id "lem-finite-denotation")
    "(有限指称性质) 对于每个由" "有限" "集合构成的类型变量指派"
    (&= $theta (_ (Ang (_ $X $alpha)) (&in $alpha Θ))) ", 每个恰当的" MON "值类型"
    (Kj Θ $A $Val:k) "和计算类型" (Kj Θ $C (Comp $E)) "都指称有限集合" (Den $A) "和" (Den $C)
    ". {译注: 原文的这两个判断中漏掉了种类" $Val:k "和" (Comp $E) ".}")
   (P EFF "不具有有限指称性质. 例如, 对于效应" (&:= $E (Eff1 $tick $1 $1)) ", 我们有无穷多个不同的"
      $E "-返回者指称:"
      (MB (&= (Carrier (Den (: $vdash_k (: $F $1) $: (Comp $E))))
              (SetB (: $tickn (Den $unit)) (&in $n $NN)))))
   (P "我们的不可表达性证明 (" (Ref "thm-nonexistence") ") 将用到以下事实: (a) 所有这些返回者都可以在"
      EFF "中定义, 以及 (b) 它们在观察上是可区分的.")
   (H2. "定界控制: " DEL #:id "sec-del")
   (P "控制算子在表达用户定义效应 (Danvy, 2006) 以及带有复杂控制流的算法 (Felleisen et al., 1988) "
      "(例如树的边缘比较) 和其他控制机制 (例如协程) 方面有着悠久的历史. "
      "与无界的对应物相比, 定界算子享有更好的元理论 (Felleisen et al., 1988). "
      "在精神上最接近处理器的算子是" $S0 ", 读作" (Q "shift zero") ". 它是由Danvy &amp; Filinski (1990) "
      "作为对延续传递风格 (CPS) 转换的系统研究的一部分而引入的.")
   (H3. "句法" #:id "sec-del-syntax")
   (P (Ref "fig-17") "(a) 给出扩展" DEL ". 我们称之为" (Q "shift") "的构造" (Shift0 $k $M)
      "捕获当前的延续并把它绑定到" $k ", 然后用" $M "替换它. 我们称之为" (Q "reset") "的构造"
      (Reset $M $x $N) "对在" $M "内部由shift捕获的任何延续进行定界. 一旦" $M
      "运行完毕并返回一个值, 这个值就被绑定到" $x ", 然后执行" $N
      ". 对于定界控制的行家, 这个构造有时被称为" (Q "dollar")
      ", 并且它可以宏表达整个CPS层级 (Kiselyov &amp; Shan, 2007; Materzok &amp; Biernacki, 2012).")
   ((Figure* #:id "fig-17")
    DEL ". (a) 句法 (扩展" (Ref "fig-2") "). (b) 操作语义 (扩展" (Ref "fig-3") ")."
    (MB (split16 (Tab "center" (list fig17a) (list (Txt "(a)")))
                 (Tab "center" (list fig17b) (list (Txt "(b)"))))))
   ((Example* #:id "ex-state-del")
    (Ref "fig-18") "(a) 在" DEL "中表达用户定义的布尔状态 (Danvy, 2006, 第1.4节). "
    "这段代码假定最近的reset之外的环境会把它应用于当前存储的状态. 通过shift并对这个状态进行抽象, "
    $get "和" $put "可以访问这个状态并把适当的结果返回给延续. 在运行一个有状态的计算时, "
    "我们在到达最终的返回值时丢弃状态.")
   ((Figure* #:id "fig-18")
    DEL "中用户定义的布尔状态. (a) 项. (b) 类型."
    (MB (split16 (Tab "center" (list fig18a) (list (Txt "(a)")))
                 (Tab "center" (list fig18b) (list (Txt "(b)"))))))
   (H3. "操作语义" #:id "sec-del-op")
   (P (Ref "fig-17") "(b) 中对操作语义的扩展反映了我们的非形式描述. " (It "ret")
      "规则说明, 一旦被定界的计算返回一个值, 这个值就被代入reset计算的剩余部分. 对于" (It "capture")
      "规则, 纯上下文的定义保证了在可约式" (Reset (Plug $H:cal (Shift0 $k $M)) $x $N) "中, " $H:cal
      "里没有介于其间的reset, 因此" $H:cal (Em "就是") "被求值的shift的定界延续. 归约发生后, "
      "延续被重新包裹上reset, 而shift的主体则可以访问外围的延续. 如果我们不把延续重新包裹上reset, "
      "我们就会得到control/prompt-zero算子 (参见Shan 2007和Kiselyov et al. 2005对这两种以及其他无类型定界控制变体之间的宏表达力关系的分析).")
   ((Example* #:id "ex-state-del-run")
    "我们有:"
    (MB (: (Ap (Force $runState) $toggle $True:l) $~>*
           (Ap (Reset $True:l $x (Lam $s $x)) $False:l) $~>* (Ret $True:l)) "."))
   (H3. "类型与效应系统" #:id "sec-del-types")
   (P (Ref "fig-19") "给出对" MAM "的种类和类型系统的面向定界控制的自然扩展. "
      "它基于Danvy和Filinski的描述 (Danvy &amp; Filinski, 1989); 他们最先为定界控制提出了一个类型系统. "
      "效应现在是计算类型的栈, 空效应代表空栈. 这个栈的顶部是当前被定界的延续的返回类型. 因此, 如"
      (Ref "fig-19") "所示, shift从这个栈中弹出最顶上的类型, 并用它来给当前延续定型, "
      "而reset把被定界的返回类型压入栈中.")
   ((Example* #:id "ex-types-del")
    (Ref "fig-18") "(b) 给出了布尔状态项的类型.")
   ((Figure* #:id "fig-19")
    DEL "的种类判断和类型判断 (扩展" (Ref "fig-5") "和" (Ref "fig-6") ")."
    (MB fig19))
   (P "在这个类型系统中, 延续的返回类型在每个reset内部保持固定. "
      "已有的关于定界控制的类型系统的工作 (Kiselyov &amp; Shan 2007给出了相当多的参考文献) "
      "关注的是允许" (Em "回答类型修改") "的类型系统, 因为它们可以表达有类型的printf和类型状态计算 "
      "(如Asai的分析 2009中那样). 我们排除回答类型修改, 以使基本的说明更清晰, 更简单: "
      "带有回答类型修改的类型系统离效应处理器和单子反射的那些众所周知的抽象更远. "
      "我们猜想, 即使有了回答类型修改, 只要我们给效应处理器 (Brady, 2013; Kiselyov, 2016) "
      "和单子反射 (Atkey, 2009) 加上类似的能力, 定界控制的相对表达力也不会改变.")
   (H3. "操作元理论" #:id "sec-del-op-meta")
   (P "我们的Abella形式化建立了:")
   ((Theorem* #:id "thm-del-safety")
    "(" DEL "安全性) 良类型的程序不会出错: 对于所有封闭的" DEL "返回者"
    (Cj Θ (Mrow) $emptyset $M (Fr $G)) ", 要么对某个" (Cj Θ (Mrow) $emptyset $N (Fr $G))
    "有" (&~> $M $N) ", 要么对某个" (Vj Θ (Mrow) $V $G) "有" (&= $M (Ret $V)) ".")
   (P "在下一章中, 我们利用从" DEL "到" MON "的翻译来扩展" DEL "的元理论. 我们像在" MAM
      "中一样定义" DEL "的基本类型, 填充后的上下文, " $simeq "和" $simeq_c ".")
   ))
