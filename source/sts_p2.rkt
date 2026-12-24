#lang racket
(provide sts_p2)
(require "sts_defs.rkt")
;local notation
(define a $alpha)
(define b $beta)
(define (Fa . x*) (apply ∀ x*))
(define (Ex . x*) (apply ∃ x*))
(define $Al.A (∀ a $A))
(define $Al.B (∀ a $B))
(define $Ex.A (∃ a $A))
(define $Ex.B (∃ a $B))
(define $A->B (&-> $A $B))
(define $lamxe (Lam $x $e))
(define $e1e2 (Ap $e_1 $e_2))
(define $Gx:A (Upd Γ $x $A))
(define $Da (&cm Δ a))
(define $BA/a (Subst $B $A a))
(define (DVd D j) (Vd D j))
(define $E^ (&prime $E))
(define (sub-sf x s) (_ x (Sf s)))
(define $E_capt (sub-sf $E "capt"))
(define $A_subst (sub-sf $A "subst"))
(define $FV (Sf "FV"))
(define (FV x) (app $FV x))
;de Bruijn: index n is written with a hat; quantifiers bind no name
(define $hat (Mo "&Hat;" #:attr* '((stretchy "true"))))
(define (Idx n) (^^ (if (number? n) (Mn (number->string n)) n) $hat))
(define $b0 (Idx 0))
(define $b1 (Idx 1))
(define $b2 (Idx 2))
(define $bn (Idx $n))
(define (Al A) (: $forall $. A))
(define (Exi A) (: $exists $. A))
(define $slash (Mo "/"))
(define (Sub1 A B) (: A (bra0 (: B $slash))))        ;A[B/ ]
(define (Inst A s) (: A (bra0 s)))                   ;A[σ]
(define $dot. (Mo "."))
(define (Cons . x*) (apply : (add-between x* $dot.)))
(define $lift (Mo "&uArr;" #:attr* '((form "prefix") (stretchy "false") (lspace "0") (rspace "0.2em"))))
(define (Lift s) (: $lift s))
(define $lift:ren (_ $lift (Sf "ren")))
(define (LiftR d) (split2 $lift:ren d))
(define $ren (Sf "ren"))
(define $S:f (Sf "S"))
(define (Ren d A) (Ap $ren d A))
(define $id:f (Sf "id"))
(define $up (Mo "&uarr;" #:attr* '((form "prefix") (stretchy "false") (lspace "0") (rspace "0.15em"))))
(define (Up x) (: $up x))
(define $unit:t (Sf "unit"))
(define $1+D (&+ $1 Δ))
(define $delta^ (&prime $delta))
;records
(define $lab (It "lab"))
(define (lab_ i) (_ $lab i))
(define (Rcd . x*) (cur0 (apply &cm x*)))
(define (Dot e l) (: e (Mo "." #:attr* '((lspace "0") (rspace "0"))) l))
(define (star x) (^ (@ x) (Mo "*")))
;a record laid out over several rows (list field op rhs)
(define (RcdL . row*)
  (curb (apply Tab "right center left" row*)))
(define (comma x) (: x (Mo ",")))
;Church encodings
(define $zero (Sf "zero"))
(define $succ:c (Sf "succ"))
(define $nat (Sf "nat"))
(define $iter_C (_ (Sf "iter") $C))
(define $list:t (Sf "list"))
(define $Zero (Mn "0" #:attr* '((mathvariant "bold"))))
(define $nil:c (Sf "nil"))
(define $cons:c (Sf "cons"))
(define $head:c (Sf "head"))
(define $tail:c (Sf "tail"))
(define (IfC e1 e2 e3) (split2 (_ $if:k $C) e1 $then:k e2 $else:k e3))
(define $1->C (&-> $One $C))
(define (Thk e) (@ (Lam $unit e)))
(define $a->a->a (&-> a a a))
(define $a->a (&-> a a))
(define $~>*:star $~>*)
;semantic model
(define $CVal (It "CVal"))
(define $VRel (Rm "VRel"))
(define (PP x) (app $P:script x))
(define (ext t) (tu0 $delta (&\|-> a t)))
(define (g e) (app $gamma e))
(define $delta_emp (sub-sf $delta "emp"))
(define $v:hat (^^ $v (Mo "^")))
(define $e:hat (^^ $e (Mo "^")))
(define $f_v (_ $f $v))
(define $gamma^ (&prime $gamma))
(define $closed (Mtext "&nbsp;封闭"))
(define $and:t (Mtext "&nbsp;且&nbsp;"))
;examples
(define $BIT (Rm "BIT"))
(define $MyBit (Rm "MyBit"))
(define $IntBit (Rm "IntBit"))
(define $BoolBit (Rm "BoolBit"))
(define $bit (Rm "bit"))
(define $flip (Rm "flip"))
(define $get (Rm "get"))
(define $zero:l (Sf "zero"))
(define $add2 (Sf "add2"))
(define $toint (Sf "toint"))
(define $even (It "even"))
(define $myinj_1 (_ (Sf "myinj") $1))
(define $myinj_2 (_ (Sf "myinj") $2))
(define $mycase (Sf "mycase"))
(define $SUM (Rm "SUM"))
(define $MySum (Rm "MySum"))
(define $SumSum (Sf "SumSum"))
(define $SUM:AB (appl $SUM $A $B))
(define $f_2 (_ $f $2))
(define $1- (lambda (x) (&- $1:n x)))
(define (bit? x) (Assert (&disj (&== x $0:n) (&== x $1:n))))
(define (FixT A B f x e) (split2 (_ $fix:k (&cm A B)) f (: x $. e)))
(define $BIT:type (∃ a (Rcd (&: $bit a) (&: $flip $a->a) (&: $get (&-> a $bool)))))
(define $if0 (Sf "if0"))
(define (If0 x y) (appl $if0 x y))
(define $v_bad (sub-sf $v "bad"))
;program contexts and equivalences
(define $D^ (&prime Δ))
(define $G^ (&prime Γ))
(define $vdash:DGA (_ $vdash (tu0 (&sc Δ Γ $A))))
(define (PC D G C A) (: (&sc D G) $vdash:DGA (&: C A)))
(define (PC0 C A) (PC $D^ $G^ C A))
(define (T^ e A) (DGTy $D^ $G^ e A))
(define $A^:t (&prime $A))
(define $equiv:ctx (_ $equiv (Rm "ctx")))
(define (&ctxeq x y) (: x $equiv:ctx y))
(define $approx (Mo "&approx;"))
(define (&log x y) (: x $approx y))
(define (CEq x y A) (DGTy Δ Γ (&ctxeq x y) A))
(define (LEq x y A) (DGTy Δ Γ (&log x y) A))
(define (eta x) (app $eta x))
(define $v_1^ (pr_ $v $1))
(define $v_2^ (pr_ $v $2))
(define (vI e . x*) (apply Ap (TAp e) x*))
(define $TF (list $true:k $false:k))
(define $vtf (Ap (TAp $v) $true:k $false:k))
(define part1
  (list
   (H2. "System F: 多态与存在类型" #:id "sec-2")
   (P "我们用多态和存在类型来扩展STLC. 多态在现代 (函数式) 编程语言中十分普遍, 而存在类型则是创建数据抽象的一种方式, "
      "其与类ML语言中的模块有着大致的对应.")
   (H3. "System F" #:id "sec-2.1")
   (MB (Gram
        (list "类型" (&cm $A $B) (Alt $..h $Al.A $Ex.A a))
        (list "类型变量上下文" Δ (Alt $empty $Da))
        (list "源项" $E (Alt $..h (LAMT a $E) (TAp $E $A) (PackT $A $E $Ex.B)))
        (list "" $ $\| (UnpackT $E a $x $E^))
        (list "运行时项" $e (Alt $..h (LAM $e) (TAp $e) (Pack $e) (Unpack $e $x $e^)))
        (list "(运行时)值" $v (Alt $..h (LAM $e) (Pack $v)))
        (list "求值上下文" $K (Alt $..h (TAp $K) (Pack $K) (Unpack $K $x $e)))))
   (JHead "上下文操作语义" (&~>b $e_1 $e_2))
   (Rules
    (Rule "bigBeta" (&~>b (TAp (@ (LAM $e))) $e))
    (Rule "unpack" (&~>b (Unpack (@ (Pack $v)) $x $e) (Subst $e $v $x))))
   (P "因为我们现在要处理类型变量, 所以我们必须处理一种新的上下文: " (Em "类型变量上下文")
      ". 现在定型判断将既带有一个类型变量上下文, 也带有一个" (Q "普通") "的变量上下文. 所有现有的定型规则仍然有效, "
      "其中类型变量上下文在定型规则的所有前提和结论中都相同. 不过, 对于lambda的定型规则, "
      "我们必须确保参数类型在当前的定型上下文中确实是良形式的.")
   (JHead "类型的良形式性" (DVd Δ $A))
   (Rules (Rule #f (&sube (app (Rm "FV") $A) Δ) (DVd Δ $A)))
   (JHead "Church风格的定型" (DGTy Δ Γ $E $A))
   (Rules
    $..h
    (Rule "lam" (DVd Δ $A) (DGTy Δ $Gx:A $E $B) (DGTy Δ Γ (LamT $x $A $E) $A->B))
    (Rule "bigLam" (DGTy $Da Γ $E $A) (DGTy Δ Γ (LAMT a $E) $Al.A))
    (Rule "bigApp" (DGTy Δ Γ $E $Al.B) (DVd Δ $A) (DGTy Δ Γ (TAp $E $A) $BA/a))
    (Rule "pack" (DVd Δ $A) (DGTy Δ Γ $E $BA/a) (@ (DVd Δ $Ex.B))
          (DGTy Δ Γ (PackT $A $E $Ex.B) $Ex.B))
    (Rule "unpack" (DGTy Δ Γ $E $Ex.B) (DGTy $Da (&cm Γ (&: $x $B)) $E^ $C) (DVd Δ $C)
          (DGTy Δ Γ (UnpackT $E a $x $E^) $C)))
   (JHead "Curry风格的定型" (DGTy Δ Γ $e $A))
   (Rules
    $..h
    (Rule "lam" (DVd Δ $A) (DGTy Δ $Gx:A $e $B) (DGTy Δ Γ $lamxe $A->B))
    (Rule "app" (DGTy Δ Γ $e_1 $A->B) (DGTy Δ Γ $e_2 $A) (DGTy Δ Γ $e1e2 $B))
    (Rule "bigLam" (DGTy $Da Γ $e $A) (DGTy Δ Γ (LAM $e) $Al.A))
    (Rule "bigApp" (DGTy Δ Γ $e $Al.B) (DVd Δ $A) (DGTy Δ Γ (TAp $e) $BA/a))
    (Rule "pack" (DVd Δ $A) (DGTy Δ Γ $e $BA/a) (DGTy Δ Γ (Pack $e) $Ex.B))
    (Rule "unpack" (DGTy Δ Γ $e $Ex.B) (DGTy $Da (&cm Γ (&: $x $B)) $e^ $C) (DVd Δ $C)
          (DGTy Δ Γ (Unpack $e $x $e^) $C)))
   (P "{译注: 原文在" (RN "bigApp") "的第一个前提中将" (&sc Δ Γ) "写作" (&cm Δ Γ)
      ", 应为笔误. 后文中de Bruijn版本的同名规则以及" (Ref "e-29") ", " (Ref "e-30")
      "中也有同样的笔误, 皆已改正.}")
   (P (RI "具名绑定子的问题") "在上述System F的定义中, 我们使用字符串 (例如" (&cm a b $gamma $..h)
      ") 来表示类型变量. 虽然这种方法对于人类而言非常直觉, 但是当我们试图在Rocq中机械化System F时, 它就会带来麻烦. "
      "问题又是" (Em "变量捕获") " (见" (Ref "sec-1") "). 类型上的代换" (Subst $A $B a) "具有与项上的代换"
      (Subst $e $e^ $x) "同样的问题: 如果我们朴素地定义" (Subst $A $B a)
      ", 那么当我们插入的类型包含自由变量时 (例如" $a->a "中的" a "), 它就会招致变量捕获.")
   (P "对于项的代换" (Subst $e $e^ $x) "而言, 变量捕获并不是问题, 因为我们通常插入" (Em "封闭") "的表达式" $e^
      ". 事实证明, 对于我们的类型代换而言, 变量捕获将会是一个问题. 为了明白其原因, 考虑以下例子:"
      (MB (&:= $E_capt (TAp (LAMT b (@ (LAMT a (LAMT b (LamT $x (&-> a b) $x))))) b)) ".")
      "直觉上, " $E_capt "应该具有类型" (Fa b $beta^ (&-> (@-> b $beta^) (@-> b $beta^)))
      ", 因为内部的" (TAp (@ (LAMT a $..c)) b) (Q "相互抵消")
      ". 不幸的是, 如果我们试图对于" $E_capt "进行类型检查, 事情就没有那么简单了."
      (MB (Rule #f
                (Rule #f
                      (Rule #f $..v
                            (DGTy b $empty (LAMT a (LAMT b (LamT $x (&-> a b) $x)))
                                  (Fa a b (&-> (@-> a b) (@-> a b)))))
                      (DGTy b $empty (TAp (@ (LAMT a (LAMT b (LamT $x (&-> a b) $x)))) b) $A_subst))
                (&= $A_subst (Subst (@ (∀ b (&-> (@-> a b) (@-> a b)))) b a))
                (DGTy $empty $empty $E_capt (∀ b $A_subst)))))
   (P "在这个推导中, " $A_subst "将会是" (Subst (@ (∀ b (&-> (@-> a b) (@-> a b)))) b a)
      "的结果. 避免捕获的代换会将绑定变量" b "替换为另一个变量 (例如" $beta^ "), 从而得到"
      (&= $A_subst (∀ $beta^ (&-> (@-> b $beta^) (@-> b $beta^))))
      ". 与之相对, 招致捕获的代换, 例如我们在" (Ref "sec-1") "中于项上定义的那个, 则不会进行任何重命名. 因此, 它会得到"
      (&= $A_subst (∀ b (&-> (@-> b b) (@-> b b)))) ".")
   (P "虽然避免捕获的代换对于人类而言非常容易, 但是将其机械化却极其繁琐. 因此, 当我们在Rocq中进行形式推理时, "
      "我们将转而使用一种更易于机械化但可以说更难以为人类所阅读的变量表示来避免这种繁琐: " (Em "de Bruijn索引") ".")
   (H3. "de Bruijn表示" #:id "sec-2.2")
   (P "在" (Em "de Bruijn表示") "中, 变量不是在" (Em "绑定子") " (例如" (&cm (: $lambda $x) (: Λ a) (: $exists a) (: $forall a))
      ") 处绑定的字符串. 相反, 变量是指明它们指向哪一个绑定子的自然数. 更确切地说, 它们解释了我们需要"
      (Q "跳过") "多少个绑定子 (沿着句法树向上走) 才能到达该变量的绑定子. 这个抽象的想法最好通过几个例子来理解:"
      (Ul
       (Li "类型" (∀ a $a->a) "表示为" (Al (&-> $b0 $b0)) ". 在寻找变量" a "的绑定出现时, 我们需要跳过" $0
           "个绑定子, 因为这唯一的类型量词就绑定了它.")
       (Li "类型" (Fa a b (&-> a b)) "表示为" (Al (Al (&-> $b1 $b0))) ". 在寻找" a "的绑定出现时, 我们需要跳过引入"
           b "的量词.")
       (Li "类型" (∀ a (&-> (@ (∃ b (&-> a b))) a)) "表示为" (Al (&-> (@ (Exi (&-> $b1 $b0))) $b0))
           ". 注意项的结构是重要的: " a "的第一次出现被替换为" $b1
           ", 因为它位于一个额外的量词之下, 而第二次出现则不在更多的绑定子之下."))
      "在de Bruijn表示中, 我们的类型是:"
      (MB (: (&cm $A $B) $::= (Alt $..h (Al $A) (Exi $A) $bn))))
   ((Exercise* #:id "ex-17")
    (B "[de Bruijn] ") "在本练习中, 你将对于在不同的表示之间进行翻译获得一些练习."
    (Abc
     (Li "将以下使用具名绑定子的类型翻译为它们的de Bruijn表示."
         (Ul (Li (∀ a a))
             (Li (∀ a $a->a))
             (Li (Fa a b (&-> a (@-> b a) a)))
             (Li (∀ a (&-> (@ (∀ b (&-> b a))) (@ (Fa b $delta (&-> b $delta a))))))
             (Li (Fa a b (&-> (@-> b (@ (∀ a (&-> a b)))) a)))))
     (Li "将以下采用de Bruijn表示的类型翻译为具名表示. 你可以任意选择名字, 但不能有冲突, "
         "因此请确保将所得的类型翻译回de Bruijn表示会再次产生原本的类型."
         (Ul (Li (Al (Al $b0)))
             (Li (Al (@ (Al (&-> $b1 $b0)))))
             (Li (Al (Al (@ (Al (&-> $b1 $b0))))))
             (Li (Al (&-> (@ (Al (&-> $b0 $b1))) (Al (&-> $b0 $b1 $b0)))))))))
   ((Exercise* #:id "ex-18")
    (B "[从具名到de Bruijn] ") "编写一个函数, 将采用具名表示的类型翻译为采用de Bruijn表示的类型. 在"
    (Ref "ex-17") "的例子上测试你的函数." (Br)
    (B "提示:") " 定义一个函数" (Ap (Sf "debruijn") $m $A) ", 其中" $m "是一个跟踪" $A
    "中的自由变量指向哪些de Bruijn索引的映射. 当你移动到绑定子之下时, 你需要更新这个映射.")
   ((Exercise* #:id "ex-19")
    (B "[从de Bruijn到具名] ") "如果我们试图定义一个将采用de Bruijn表示的类型映射到其具名对应物的函数, 我们就会面临一个抉择. "
    "存在多个不同的具名类型映射到相同的de Bruijn表示. 给出两个具有相同de Bruijn表示的具名类型.")
   (P (RI "代换") "现在让我们转向采用de Bruijn表示的类型上的代换. 我们想要用于System F的代换操作记作"
      (Inst $A $sigma) ", 其将" $A "中的自由变量替换为由" (Em "并行") "代换" $sigma "给出的类型. (随后我们将从"
      (Inst $A $sigma) "导出与" (Subst $A $B a) "相对应的一元代换" (Sub1 $A $B) ".) 定义" (Inst $A $sigma)
      "可以机械地完成 (即其定义遵循一个具体的配方), 但它可能会变得有点棘手. 因此, 我们在Rocq中使用一个称为Autosubst "
      (Cites 11) " 的工具, 它为我们定义" (Inst $A $sigma) ", 并为我们提供对其进行推理的策略. 为了" (Em "在原则上")
      "理解发生了什么以及de Bruijn类型如何运作, 我们勾勒如何定义避免捕获的并行代换" (Inst $A $sigma) ".")
   (P "作为垫脚石, 我们先定义一个有缺陷的, " (Em "招致捕获") "的代换操作" (Inst $A $sigma) ":"
      (MB (Defs
           (list (Inst $bn $sigma) $:= (app $sigma $n))
           (list (Inst $int $sigma) $:= $int)
           (list (Inst (@ $A->B) $sigma) $:= (&-> (Inst $A $sigma) (Inst $B $sigma)))
           (list (Inst (@ (Al $A)) $sigma) $:= (Al (Inst $A (Lift $sigma))))
           (list (Inst (@ (Exi $A)) $sigma) $:= (Exi (Inst $A (Lift $sigma))))
           (list (Lift $sigma) $:= (Cons $b0 $sigma))
           (list (Ap (@ (Cons $A $sigma)) $0) $:= $A)
           (list (Ap (@ (Cons $A $sigma)) (@+ $n $1)) $:= (app $sigma $n))))
      "对于变量, 我们只需在映射" $sigma "中查找应当为" $n "插入哪个类型. 有趣的情况是绑定子. 对于像" (Al $A)
      "这样的绑定子, 我们必须改变代换: 我们想要" $A "中的变量" $b0 "保持不变, 因为它绑定到量词" $forall
      ". 对于所有其他的变量, 我们需要将代换移位: 绑定子" $forall "之外的" $b0 "是绑定子之内的" $b1
      ", 所以我们需要用" (app $sigma $0) "而非" (app $sigma $1) "来替换" $b1 ". 这就是提升操作" (Lift $sigma)
      "所做的事情. " (Lift $sigma) "使用所谓的" (Em "cons") " " (Cons $A $sigma) "来将" $b0
      "映射到其自身, 并将代换" $sigma "移位. 为了明白这是合理的, 考虑以下例子: "
      (Inst (@ (Al (&-> $b0 $b1 $b2))) (Cons $bool $int $unit:t $..h))
      ". 如果我们计算这个代换, 那么我们会得到所期望的结果" (Al (&-> $b0 $bool $int)) " (而" (Em "不是")
      (Al (&-> $bool $int $unit:t)) "或者" (Al (&-> $b0 $int $unit:t)) ").")
   (P "正如上文所暗示的, 这个代换仍然有一个根本的缺陷: 它是招致捕获的. 例如, 如果我们将恒等代换"
      (&:= (app $id:f $n) $bn) "应用于" (Al (&-> $b0 $b1)) ", 那么直觉上人们会预期结果是" (Al (&-> $b0 $b1))
      ". 然而, 如果我们对于上述有缺陷的代换计算" (Inst (@ (Al (&-> $b0 $b1))) $id:f) ", 我们会得到"
      (Al (&-> $b0 $b0)) ", 而这显然是错误的! 问题在于, 当我们移动到一个绑定子 (这里是" $forall
      ") 之下时, 我们没有顾及" $sigma "中的类型里的自由变量. 例如, 如果" (&= $sigma $id:f) "在绑定子"
      (Em "之外") "为" $0 "插入" $b0 ", 那么它在绑定子" (Em "之下") "就需要为" $1 "插入" $b1 ".")
   (P "因此, 为了使得" (Inst $A $sigma) "避免捕获, 一旦我们移动到一个绑定子之下, 我们就" (Em "重命名") "代换" $sigma
      "中的所有变量: 如果它们之前指向" $n ", 那么在绑定子之下它们就应该指向" (&+ $n $1) ". 在" (Inst $A $sigma)
      "的定义中, 这一变化由修改" (Lift $sigma) "来反映:"
      (MB (&:= (Lift $sigma) (Cons $b0 (@ (Ren $S:f $sigma)))) ",")
      "其中" (&:= (app (@ (Ren $delta $sigma)) $n) (Ren $delta (@ (Ap $sigma $n)))) "且" (&:= (Ap $S:f $n) (&+ $n $1))
      ".")
   (P "类型上的重命名操作 (带有一个从变量到变量的映射" $delta ") 以与代换类似的方式定义:"
      (MB (Defs
           (list (Ren $delta $bn) $:= (Idx (app $delta $n)))
           (list (Ren $delta $int) $:= $int)
           (list (Ren $delta (@ $A->B)) $:= (&-> (Ren $delta $A) (Ren $delta $B)))
           (list (Ren $delta (@ (Al $A))) $:= (Al (Ren (@ (LiftR $delta)) $A)))
           (list (Ren $delta (@ (Exi $A))) $:= (Exi (Ren (@ (LiftR $delta)) $A)))
           (list (LiftR $delta) $:= (Cons $0 (@ (&compose $S:f $delta))))
           (list (Ap (@ (Cons $n $delta)) $0) $:= $n)
           (list (Ap (@ (Cons $n $delta)) (@+ $m $1)) $:= (app $delta $m))
           (list (Ap (@ (&compose $delta $delta^)) $n) $:= (app $delta (Ap $delta^ $n)))))
      "注意, 当我们以" $lift:ren "移动到一个绑定子之下时, 变量重命名使得变量" $b0
      "保持不变, 并增加所有被重命名的变量 (来自" $delta "). 也就是说, 它 (通过cons) 将" $delta "移动一位, "
      (Em "并且") " (通过" $S:f ") 将其结果增加一. 前者是在绑定子之下替换正确的变量所必需的, 而后者则是为了不搞乱"
      $delta "中的 (自由) 变量指向哪个绑定子.")
   (P "给定避免捕获的并行代换" (Inst $A $sigma) ", 我们可以导出类型系统所需的单点代换"
      (&:= (Sub1 $A $B) (Inst $A (Cons $B $id:f)))
      ". 在类型系统中, 我们经常想要用一个类型替换某个绑定子的变量 (例如在" (RN "bigApp") "的情况下)" --
      "这正是" (Sub1 $A $B) "所做的! 它用" $B "替换变量" $b0 ", 并将" $A "中所有其他的变量减少一, 因为绑定子" $forall
      "已经被移除了. 为了明白这是合理的, 针对例子" (TAp $E $int) "考虑规则" (RN "bigApp") ". 如果"
      (DGTy Δ Γ $E (Al (&-> $b0 $b1))) ", 那么我们就有所期望的" (DGTy Δ Γ (TAp $E $int) (&-> $int $b0)) ", 因为"
      (&= (Sub1 (@-> $b0 $b1) $int) (Inst (@-> $b0 $b1) (Cons $int $id:f)) (&-> $int $b0)) ".")
   ((Exercise* #:id "ex-20")
    (B "[de Bruijn项] ") "对于项, 我们选择了具名表示 (即以字符串作为变量, 而绑定子带有一个变量). "
    "定义项的de Bruijn表示, 并在其上定义一个避免捕获的代换操作.")
   (H3. "带有de Bruijn类型的System F" #:id "sec-2.3")
   (P "在本讲义的其余部分, 我们将假装在带有具名绑定子的普通System F中工作, 因为这会显著地提高可读性. "
      "然而, 由于在Rocq中这样做是不可行的 (由于有缺陷的类型代换), 我们将在Rocq中使用一个带有de Bruijn类型的System F版本. "
      "下面我们精确地说明带有de Bruijn类型的System F是什么样子的."
      (MB (Gram
           (list "类型" (&cm $A $B) (Alt $..h (Al $A) (Exi $A) $bn))
           (list "类型变量上下文" Δ $:= $NN)
           (list "源项" $E (Alt $..h (LAM $E) (TAp $E $A) (PackT $A $E (Exi $B))))
           (list "" $ $\| (split2 $unpack:k $E $as:k (bra0 $x) $in:k $E^))
           (list "运行时项" $e (Alt $..h (LAM $e) (TAp $e) (Pack $e) (Unpack $e $x $e^)))
           (list "(运行时)值" $v (Alt $..h (LAM $e) (Pack $v)))
           (list "求值上下文" $K (Alt $..h (TAp $K) (Pack $K) (Unpack $K $x $e))))))
   (JHead "上下文操作语义" (&~>b $e_1 $e_2))
   (Rules
    (Rule "bigBeta" (&~>b (TAp (@ (LAM $e))) $e))
    (Rule "unpack" (&~>b (Unpack (@ (Pack $v)) $x $e) (Subst $e $v $x))))
   (P "有了de Bruijn类型, 我们的类型变量上下文就变成了自然数. 因为绑定子使用连续的数, "
      "所以我们只需要跟踪所使用的最大类型变量的一个界.")
   (JHead "类型的良形式性" (DVd Δ $A))
   (Rules
    (Rule "wf-int" (DVd Δ $int))
    (Rule "wf-lam" (DVd Δ $A) (DVd Δ $B) (DVd Δ $A->B))
    (Rule "wf-tvar" (: $n $< Δ) (DVd Δ $bn))
    (Rule "wf-tforall" (DVd $1+D $A) (DVd Δ (Al $A)))
    (Rule "wf-texists" (DVd $1+D $A) (DVd Δ (Exi $A))))
   (P "在定型判断中, 当我们向上下文引入新的类型变量时, 我们必须稍加小心. 当我们移动到一个类型绑定子 (即" (: $exists $.) "或" (: $forall $.)
      ") 之下时, 我们会引入新的类型变量. 与代换一样, 当我们移动到一个绑定子之下时, 我们必须小心, "
      "不要搞乱自由变量和它们所指向的绑定子之间的映射 (在这里是在上下文" Γ "中). 也就是说, 变量" $b0
      "现在将指向我们刚刚移动到其下的那个绑定子, 而所有其他的变量都必须增加一. 我们用操作"
      (&:= (Up $A) (Ren $S:f $A)) "来进行这个增加, 并将其逐点地提升到定型上下文" (Up Γ) ".")
   (JHead "Church风格的定型" (DGTy Δ Γ $E $A))
   (Rules
    $..h
    (Rule "lam" (DVd Δ $A) (DGTy Δ $Gx:A $E $B) (DGTy Δ Γ (LamT $x $A $E) $A->B))
    (Rule "bigLam" (DGTy $1+D (Up Γ) $E $A) (DGTy Δ Γ (LAM $E) (Al $A)))
    (Rule "bigApp" (DGTy Δ Γ $E (Al $B)) (DVd Δ $A) (DGTy Δ Γ (TAp $E $A) (Sub1 $B $A)))
    (Rule "pack" (DVd $1+D $A) (DGTy Δ Γ $E (Sub1 $A $B)) (DVd Δ $B)
          (DGTy Δ Γ (PackT $B $E (Exi $A)) (Exi $A)))
    (Rule "unpack" (DGTy Δ Γ $E (Exi $A)) (DGTy $1+D (&cm (@ (Up Γ)) (&: $x $A)) $E^ (Up $B)) (DVd Δ $B)
          (DGTy Δ Γ (split2 $unpack:k $E $as:k (bra0 $x) $in:k $E^) $B)))
   (JHead "Curry风格的定型" (DGTy Δ Γ $e $A))
   (Rules
    $..h
    (Rule "lam" (DVd Δ $A) (DGTy Δ $Gx:A $e $B) (DGTy Δ Γ $lamxe $A->B))
    (Rule "app" (DGTy Δ Γ $e_1 $A->B) (DGTy Δ Γ $e_2 $A) (DGTy Δ Γ $e1e2 $B))
    (Rule "bigLam" (DGTy $1+D (Up Γ) $e $A) (DGTy Δ Γ (LAM $e) (Al $A)))
    (Rule "bigApp" (DGTy Δ Γ $e (Al $B)) (DVd Δ $A) (DGTy Δ Γ (TAp $e) (Sub1 $B $A)))
    (Rule "pack" (DVd $1+D $A) (DGTy Δ Γ $e (Sub1 $A $B)) (DVd Δ $B)
          (DGTy Δ Γ (Pack $e) (Exi $A)))
    (Rule "unpack" (DGTy Δ Γ $e (Exi $A)) (DGTy $1+D (&cm (@ (Up Γ)) (&: $x $A)) $e^ (Up $B)) (DVd Δ $B)
          (DGTy Δ Γ (Unpack $e $x $e^) $B)))
   (H3. "类型安全性" #:id "sec-2.4")
   (P "在本节中, 我们证明System F的类型安全性. 在练习中, 你将扩展这些证明以涵盖存在类型. 正如上文已经说过的, "
      "从现在起我们将继续在纸面上使用具名绑定子, 而只在Rocq中进行形式化工作时使用de Bruijn索引.")
   ((Theorem* #:id "e-23")
    (B "[进展] ") (Ref "e-10") "仍然有效: 如果" (Ty $e $A) ", 那么" $e "是可进展的.")
   ((proof)
    "记住我们是在对于" (Ty $e $A) "进行归纳."
    (P (Case "1:") (RN "bigLam") ", " (&= $e (LAM $e_1)) ". " $e "是一个值.")
    (P (Case "2:") (RN "bigApp") ", " (&= $e (TAp $v)) "且" (Ty $v $Al.B) "." (Br)
       "根据反演 (或者典范形式), 对于某个" $e^ "有" (&= $v (LAM $e^)) ", 而根据" (RN "bigBeta") "和" (RN "ctx")
       "有" (&~> $e $e^) ".")
    (P (Case "3:") (RN "bigApp") ", " (&= $e (TAp $e^)) ", 其中" $e^ "不是一个值." (Br)
       "根据反演和归纳, 我们有" $e^ "是可进展的, 因而存在" $e^^ "使得" (&~> $e^ $e^^) ". 因此我们有"
       (&~> $e (TAp $e^^)) ".")
    (P (Case "4:") (RN "pack") ", " (RN "unpack") ". 见" (Ref "ex-21") "."))
   ((Lemma* #:id "e-24")
    (B "[类型代换] ") "如果" (DGTy $Da Γ $e $A) "且" (DVd Δ $B) ", 那么"
    (DGTy Δ (Subst Γ $B a) $e (Subst $A $B a)) ".")
   (P "严格地说, 我们必须更新复合与分解引理以处理新的求值上下文. 不过, 我们将省略这个平凡的证明.")
   ((Theorem* #:id "e-25")
    (B "[保持] ") (Ref "e-14") "仍然有效: 如果" (Ty $e $A) "且" (&~> $e $e^) ", 那么" (Ty $e^ $A) ".")
   ((proof)
    "保持的证明仍然相同. 我们只需要更新" (Em "基本") "保持 (" (Ref "e-13") ") 的证明."
    (Outline
     $G0
     (Sub (Span "情形: " (RN "bigBeta"))
          (G (Span "有" (&= $e (TAp (@ (LAM $e_1)))) "且" (&= $e^ $e_1)) (Ty $e_1 (Subst $B $C a)))
          (N "根据对于" (Ty $e $A) "的反演, 有" (Ty (LAM $e_1) $Al.B) "使得" (&= $A (Subst $B $C a)) ", "
             (Vd $C) ".")
          (N "根据另一次反演, 有" (DGTy a $empty $e_1 $B) ".")
          (N "根据类型代换, 我们就完成了证明."))
     (Sub (Span "情形: " (RN "unpack"))
          (N "见" (Ref "ex-21") "."))))
   ((Exercise* #:id "ex-21")
    "扩展进展和保持的证明以处理存在类型.")
   ((Exercise* #:id "ex-22")
    (B "[全称之乐] ") "对于本练习以及接下来的练习, 我们在带有积与和的System F中工作."
    (Abc
     (Li "定义函数复合的类型, 并实现它.")
     (Li "定义一个函数, 对于任意的类型" $A ", " $B "和" $C ", 其将类型为" (&-> $A $B $C) "的函数转换为类型为"
         (&-> $B $A $C) "的函数. 给出这个函数的完整的多态类型.")
     (Li "给定类型为" (&-> $A $A^:t) "和" (&-> $B (&prime $B)) "的两个函数, 可以将这些函数" (Q "映射")
         "到积之中, 从而得到一个函数" (&-> (&c* $A $B) (&c* $A^:t (&prime $B)))
         ". 写下这样一个映射函数及其类型.")
     (Li "对于和做同样的事情.")))
   ((Exercise* #:id "ex-23")
    (B "[存在之乐] ") "在你的函数式编程课程中, 你可能见过一个与此非常相似的签名. 这个签名抽象地建模了集合: "
    "应该有一个空集, 单元素集, 以及并集和子集操作."
    (CodeB "signature ISET = sig
  type set
  val empty    : set
  val singleton: int -> set
  val union    : set -> set -> set
  val subset   : set -> set -> bool
end")
    (P "假定我们的语言中有一个原始类型" $bool ", 带有" $true:k "和" $false:k "两个字面量. 我们还需要一个相应的条件表达式"
       (If $e_0 $e_1 $e_2) ". 假定除了加法之外, 我们还有整数上的减法以及比较运算符 ("
       (&cm $= $!= $< $<= $> $>=) "). 此外, 假定我们可以用" (FixT $A $B $f $x $e)
       "来编写任意的递归函数. 其定型规则是"
       (Rules
        (Rule "rec" (GTy (&cm Γ (&: $f $A->B) (&: $x $A)) $E $B)
              (GTy Γ (FixT $A $B $f $x $E) $A->B)))
       "例如, Fibonacci函数可以写成以下这样:"
       (MB (FixT $int $int (It "fib") $x
                 (If (&<= $x $1) $x
                     (&+ (Ap (It "fib") (@ (&- $x (Num 2)))) (Ap (It "fib") (@ (&- $x $1:n))))))
           ".")
       "这个项具有类型" (&-> $int $int) ". 最后, 假定语言具有记录类型. 记录在句法上有点拗口:"
       (MB (Gram
            (list "类型" $A (Alt $..c (cur0 (star (&: $lab $A)))))
            (list "运行时项" $e (Alt $..c (cur0 (star (&:= $lab $e))) (Dot $e $lab)))
            (list "(运行时)值" $v (Alt $..c (cur0 (star (&:= $lab $v)))))
            (list "求值上下文" $K (Alt $..c (Rcd (star (&:= $lab $v)) (&:= $lab $K) (star (&:= $lab $e)))
                                        (Dot $K $lab)))))
       "但是它们的定型规则和原始归约规则与单位类型和二元积的那些规则颇为相似:"
       (Rules
        (Rule "record" (DGTy Δ Γ $e_1 $A_1) $..c (DGTy Δ Γ $e_n $A_n)
              (DGTy Δ Γ
                    (Rcd (&:= (lab_ $1) $e_1) $..h (&:= (lab_ $n) $e_n))
                    (Rcd (&: (lab_ $1) $A_1) $..h (&: (lab_ $n) $A_n))))
        (Rule "project"
              (: (&~>b (Dot (Rcd (&:= (lab_ $1) $v_1) $..h (&:= (lab_ $n) (_ $v $n))) (lab_ $i)) $v_i)
                 (Side "当" (&<= $1 $i $n)))))
       "这里, 元变量" $lab "取遍一个可数的" (Em "标签") "集合 (与变量和类型变量不相交), 而记号" (star $X)
       "表示" $X "的有限列表" (&cm $X_1 (_ $X $2) $..h (_ $X $n)) ". 例如, 记录"
       (MB (&:= $v (Rcd (&:= (Sf "add") (Lam $x (Lam $y (&+ $x $y))))
                        (&:= (Sf "sub") (Lam $x (Lam $y (&- $x $y))))
                        (&:= (Sf "neg") (Lam $x (&- $0:n $x))))))
       "包括成分" (Dot $v (Sf "add")) ", " (Dot $v (Sf "sub")) "和" (Dot $v (Sf "neg"))
       ", 它们分别实现了整数的加法, 减法和取负函数. 我们预设任何记录的成分都具有互不相同的标签. 因此, "
       (Rcd (&:= (Sf "a") $true:k) (&:= (Sf "b") (Rcd (&:= (Sf "a") $false:k))))
       "在句法上是良形式的, 但" (Rcd (&:= (Sf "a") $true:k) (&:= (Sf "a") $false:k))
       "则不是, 因为标签" (Sf "a") "重复了.")
    (P "现在, 让我们用存在类型来编一些程序."
       (Abc
        (Li "定义一个类型" (sub-sf $A "ISET") ", 其对应于以上所给出的签名" (Code "ISET") ".")
        (Li "定义" (sub-sf $A "ISET") "的一个实现, 其中的操作确实做了你在直觉上所预期的事情. 注意你没有列表, "
            "所以你必须找到有限集的某种其他表示. (本练习中棘手的部分是确保子集检查是一个会终止的函数.)")
        (Li "定义一个类型" (sub-sf $A "ISETE") ", 其以一个测试两个集合是否相等的函数来扩展类型" (sub-sf $A "ISET")
            ". 定义一个类型为" (&-> (sub-sf $A "ISET") (sub-sf $A "ISETE")) "的函数, 其通过添加相等函数的一个实现, 将"
            (sub-sf $A "ISET") "的任意一个实现转换为" (sub-sf $A "ISETE") "的一个实现."))))
   (H3. "Church编码" #:id "sec-2.5")
   (P "System F允许我们使用全称类型来编码其他类型. 这些编码称为Church编码.")
   (JHead "空类型")
   (MB (&:= $Zero (∀ a a)))
   (JHead "单位类型")
   (MB (Defs
        (list $One $:= (∀ a $a->a))
        (list $unit $:= (LAM (Lam $x $x)))))
   (JHead "布尔")
   (MB (Defs
        (list $bool $:= (∀ a $a->a->a))
        (list $true:k $:= (LAM (Lam $t (Lam $f $t))))
        (list $false:k $:= (LAM (Lam $t (Lam $f $f))))
        (list (IfC $v $v_1 $v_2) $:= (Ap (TAp $v $C) $v_1 $v_2))
        (list (IfC $e $e_1 $e_2) $:=
              (Ap (@ (Ap (TAp $e $1->C) (Thk $e_1) (Thk $e_2))) $unit))))
   (P (IfC $e $e_1 $e_2) "中的类型" $C "表示" $e_1 "和" $e_2 "的类型, 其也是该表达式的返回类型. 另外注意, "
      $e_1 "和" $e_2 "被" (Q "隐藏") "在一个lambda抽象之下, 以维持按值调用的语义.")
   ((Statement* #:id "e-26")
    (&~>* (If $false:k $e_1 $e_2) $e_2) ".")
   ((proof)
    (MB (Defs
         (list (If $false:k $e_1 $e_2) $:=
               (Ap (@ (Ap (TAp (@ (LAM (Lam $t (Lam $f $f)))) $1->C) (Thk $e_1) (Thk $e_2))) $unit))
         (list $ $~> (Ap (@ (Ap (@ (Lam $t (Lam $f $f))) (Thk $e_1) (Thk $e_2))) $unit))
         (list $ $~>* (Ap (Thk $e_2) $unit))
         (list $ $~> $e_2))))
   (JHead "积类型")
   (MB (Defs
        (list (&c* $A $B) $:= (∀ a (&-> (@-> $A $B a) a)))
        (list (Pair $v_1 $v_2) $:= (LAMT a (LamT $p (&-> $A $B a) (Ap $p $v_1 $v_2))))
        (list (Pair $e_1 $e_2) $:= (Let $x_2 $e_2 (Let $x_1 $e_1 (Pair $x_1 $x_2))))
        (list (Proj $1 $e) $:= (Ap (TAp $e $A) (@ (Lam* (list (&: $x $A) (&: $y $B)) $x))))
        (list (Proj $2 $e) $:= (Ap (TAp $e $B) (@ (Lam* (list (&: $x $A) (&: $y $B)) $y))))))
   (JHead "Church数码")
   (MB (Defs
        (list $nat $:= (∀ a (&-> a (@ $a->a) a)))
        (list $zero $:= (LAMT a (LamT $z a (LamT $s $a->a $z))))
        (list $n:n $:= (LAMT a (LamT $z a (LamT $s $a->a (app (^ $s $n) $z)))))
        (list $succ:c $:=
              (LamT $n $nat (LAMT a (LamT $z a (LamT $s $a->a (Ap $s (@ (Ap (TAp $n a) $z $s))))))))
        (list $iter_C $:=
              (LamT $n $nat (LamT $z $C (LamT $s (&-> $C $C) (Ap (TAp $n $C) $z $s)))))))
   ((Statement* #:id "e-27")
    (&~>* (Ap $iter_C $n:n $z $s) (: (app (^ $s $n) $z) (Mtext "&nbsp;的结果"))) ".")
   ((Exercise* #:id "ex-24")
    (B "[Church编码的和] ") "在System F中为和类型定义一种Church编码."
    (Abc
     (Li "定义类型" (&+ $A $B) "的编码.")
     (Li "实现" (Inj $1 $v) ", " (Inj $2 $v) ", 以及"
         (split2 $match:k $v_0 $with:k (Bind (Inj $1 $x_1) $e_1) $\| (Bind (Inj $2 $x_2) $e_2) $end:k) ".")
     (Li "证明你的编码具有和类型通常的归约行为.")
     (Li "证明你的编码也具有和类型通常的定型规则.")))
   ((Exercise* #:id "ex-25")
    (B "[Church编码的列表] ") "System F中的列表可以Church编码为"
    (MB (&:= (Ap $list:t $A) (∀ a (&-> a (@-> $A a a) a))) ".")
    (Abc
     (Li "实现表示空列表的" $nil:c ", 以及" (Ap $cons:c $v_1 $v_2) ", 其通过将类型为" $A "的" $v_1
         "添加到类型为" (Ap $list:t $A) "的列表" $v_2 "之前来构造一个新的列表.")
     (Li "定义列表的定型规则, 并证明你的编码满足这些规则.")
     (Li "定义一个类型为" (&-> (Ap $list:t $A) (&+ $A $One)) "的函数" $head:c ". 如果" $l "求值到一个头部是" $v
         "的列表, 那么" (Ap $head:c $l) "应该求值到" (Inj $1 $v) "; 如果" $l "求值到" $nil:c ", 则应该求值到"
         (Inj $2 $unit) ". 你不需要验证其正确性.")
     (Li "定义一个类型为" (&-> (Ap $list:t $A) (Ap $list:t $A)) "的函数" $tail:c
         ", 其计算列表的尾部. 你不需要验证其正确性.")))))
(define $dt (ext $tau))
(define $dR (ext $R))
(define $dS (ext $S))
(define $dBit (par0 (&\|-> a $tau)))
(define $VAd (VVd $A))
(define $EAd (EEd $A))
(define $Eb (Subst $B $A a))
(define $x:A (&: $x $A))
(define (GDom . x*) ;dom γ = ... = dom Γ ∧ ∀x : A ∈ Γ. ...
  (let-values (((g* c) (split-at-right x* 1)))
    (&conj (apply &= (map Dom g*)) (∀ (&in $x:A Γ) (car c)))))
(define flip-body (Lam $x (Seq (bit? $x) ($1- $x))))
(define get-body (Lam $x (Seq (bit? $x) (&> $x $0:n))))
(define $S-R (EEd a $dR))
(define $bool:d (EEd $bool))
(define (P2 x y) (tu0 x y))
(define part2
  (list
   (H3. "终止性" #:id "sec-2.6")
   (P "我们扩展语义模型以处理全称类型和存在类型. 朴素的方法 (即在全称和存在的解释中量化于任意的句法类型之上) "
      "并不会产生一个良基的关系. 其原因在于, 代入类型变量的类型很可能比原本的全称或存在类型更大. "
      "作为替代, 我们量化于所谓的语义类型之上. 为了使其奏效, 我们需要引入语义类型代换, 其将类型变量映射到我们的模型中的语义类型 "
      "(我们假定类型代换" $delta "是全的; 对于我们不关心的类型变量, 它们可以指派虚假的语义类型, 例如由所有封闭值构成的语义类型).")
   (JHead "大步语义" (&down $e $v))
   (Rules
    (Rule "bigLambda" (&down (LAM $e) (LAM $e)))
    (Rule "bigApp" (&down $e_1 (LAM $e)) (&down $e $v) (&down (TAp $e_1) $v))
    (Rule "pack" (&down $e $v) (&down (Pack $e) (Pack $v)))
    (Rule "unpack" (&down $e (Pack $v)) (&down (Subst $e^ $v $x) $v^) (&down (Unpack $e $x $e^) $v^)))
   (JHead "语义类型" (&in $tau $SemType))
   (MB (Defs
        (list $SemType $:= (PP $CVal))
        (list $CVal $:= (setI $v (: $v $closed)))))
   (JHead "值关系" $VAd)
   (MB (Defs
        (list (VVd a) $:= (app $delta a))
        (list (VVd $int) $:= (setI $n:n (&in $n $ZZ)))
        (list (VVd $A->B) $:=
              (setI (&in (@ $lamxe) $CVal)
                    (∀ $v (&=> (&in $v $VAd) (&in (Subst $e $v $x) (EEd $B))))))
        (list (VVd $Al.A) $:=
              (setI (&in (@ (LAM $e)) $CVal)
                    (∀ (&in $tau $SemType) (&in $e (EEd $A $dt)))))
        (list (VVd $Ex.A) $:=
              (setI (Pack $v) (∃ (&in $tau $SemType) (&in $v (VVd $A $dt)))))))
   (JHead "表达式关系" $EAd)
   (MB (&:= $EAd (setI $e (∃ $v (&conj (&down $e $v) (&in $v $VAd))))) ".")
   (JHead "上下文关系" (GGd Γ))
   (MB (&:= (GGd Γ) (setI $gamma (GDom $gamma Γ (&in (g $x) $VAd)))) ".")
   (JHead "语义定型" (DTys Δ Γ $e $A))
   (MB (&:= (@ (DTys Δ Γ $e $A)) (∀ $delta (∀ (&in $gamma (GGd Γ)) (&in (g $e) $EAd)))) ".")
   ((Theorem* #:id "e-28")
    (B "[语义可靠性] ") (Ref "e-18") "仍然有效: 如果" (DGTy Δ Γ $e $A) ", 那么" (DTys Δ Γ $e $A) ".")
   ((proof)
    "通过对于" (DGTy Δ Γ $e $A) "进行归纳, 然后使用相容性引理. 现有的情况需要针对带有类型变量代换的扩展模型进行调整. "
    "这是一个直接的练习. 我们在" (Ref "e-29") "和" (Ref "e-30") "中呈现全称类型的情况. 你将在" (Ref "ex-26")
    "中完成存在类型的情况.")
   (P "我们将相容性引理写成推理规则. 这只是一种记法上的手段; 每一条都是从其前提到其结论的蕴涵.")
   ((Lemma* #:id "e-29")
    (B "[类型抽象的相容性; 参见" (RN "bigLam") "] ")
    (Rules (Rule #f (DTys $Da Γ $e $A) (DTys Δ Γ (LAM $e) $Al.A))))
   ((proof)
    (Outline
     $G0
     (G (DTys $Da Γ $e $A) (DTys Δ Γ (LAM $e) $Al.A))
     (G (Span "设" $delta "和" (&in $gamma (GGd Γ))) (&in (g (LAM $e)) (EEd $Al.A)))
     (G "" (Span "根据" (RN "bigLambda") ": " (&in (LAM (g $e)) (VVd $Al.A))))
     (G (Span "设" (&in $tau $SemType)) (&in (g $e) (EEd $A $dt)))
     (N "有: " (&= $delta^ $dt) "是一个类型代换.")
     (G "" (Span "通过应用" (DTys $Da Γ $e $A) ", 我们只需证明" (&in $gamma (GGd Γ $delta^)))))
    (P "为了完成这个证明, 我们使用一个辅助引理, 这里我们不对其进行证明:")
    ((lemma)
     (B "[无聊的引理1] ") "如果" $delta_1 "和" (_ $delta $2) "在" Γ "和" $A "的自由类型变量上一致, 那么"
     (MB (Defs
          (list (VVd $A $delta_1) $= (VVd $A (_ $delta $2)))
          (list (GGd Γ $delta_1) $= (GGd Γ (_ $delta $2)))
          (list (EEd $A $delta_1) $= (EEd $A (_ $delta $2)))))))
   ((Lemma* #:id "e-30")
    (B "[类型应用的相容性; 参见" (RN "bigApp") "] ")
    (Rules (Rule #f (DTys Δ Γ $e $Al.B) (DVd Δ $A) (DTys Δ Γ (TAp $e) $BA/a))))
   ((proof)
    (Outline
     $G0
     (G (Ls (DTys Δ Γ $e $Al.B) (DVd Δ $A)) (DTys Δ Γ (TAp $e) $BA/a))
     (G (Span "设" $delta "是一个类型代换, " (&in $gamma (GGd Γ))) (&in (g (TAp $e)) (EEd $Eb)))
     (G "" (&in (TAp (g $e)) (EEd $Eb)))
     (G "" (∃ $v:hat (&in (&down (TAp (g $e)) $v:hat) (VVd $Eb))))
     (G "" (Span "根据" (RN "bigApp") ": "
                 (∃ $e:hat $v:hat (: (&down (g $e) (LAM $e:hat)) $and:t (&in (&down $e:hat $v:hat) (VVd $Eb))))))
     (G "" (∃ $e:hat (: (&down (g $e) (LAM $e:hat)) $and:t (&in $e:hat (EEd $Eb)))))
     (N "由" (DTys Δ Γ $e $Al.B) ":")
     (N (&in (g $e) (EEd $Al.B)))
     (N "对于某个" $v "有" (&in (&down (g $e) $v) (VVd $Al.B)))
     (N "对于某个" $e^ "有" (&= $v (LAM $e^)) "且" (∀ (&in $tau $SemType) (&in $e^ (EEd $B $dt))))
     (G (Span "取" (&:= $e:hat $e^)) (&in $e^ (EEd $Eb)))
     (G (Span "令" (&:= $tau $VAd) "且" (&:= $delta^ $dt)) (&in $VAd $SemType))
     (G "" (&= (EEd $Eb) (EEd $B $delta^))))
    (P "同样, 为了完成这个证明, 我们依赖于辅助引理:")
    ((lemma)
     (B "[无聊的引理2] ")
     (MB (Defs
          (list (VVd $B (ext $VAd)) $= (VVd $Eb))
          (list (EEd $B (ext $VAd)) $= (EEd $Eb)))))
    ((lemma)
     (B "[无聊的引理3] ") "如果" $delta "是一个类型代换且" (DVd Δ $A) ", 那么" (&in $VAd $SemType) "."))
   ((Exercise* #:id "ex-26")
    "证明存在类型的情况的相容性引理.")
   (H3. "免费定理" #:id "sec-2.7")
   (P "我们的模型允许我们证明若干关于特定全称类型的定理. 这类定理被Wadler " (Cites 13) " 命名为" (Q "免费定理") ".")
   ((example)
    (B "[" (∀ a a) "] ") "我们证明不存在项" $e "使得" (Ty $e (∀ a a)) ".")
   ((proof)
    (Outline
     $G0
     (G (Span "用反证法, 设" (Ty $e (∀ a a))) $bottom)
     (N "对于任意的类型变量" b ", 令" (&:= (app $delta_emp b) $empty) ".")
     (N "根据" (Ref "e-28") ", " (&in $e (EEd (∀ a a) $delta_emp)) ", 于是"
        (&in (&down $e $v) (VVd (∀ a a) $delta_emp)) ".")
     (N "取" (&= $tau $empty) ", 那么" (&= $v (LAM $e^)) "且"
        (&in $e^ (EEd a (par0 (Upd $delta_emp a $empty)))) ".")
     (N "因此, 对于某个" $v^ "有" (&in (&down $e^ $v^) $empty) ".")))
   ((example)
    (B "[" (∀ a $a->a) "] ") "我们证明" (∀ a $a->a) "的所有居留元都是恒等函数, 其意义在于, 给定该类型的一个封闭项" $f
    ", 对于任意的封闭值" $v "我们都有" (&down (vI $f $v) $v) ".")
   ((proof)
    (Outline
     $G0
     (G (Span "设" (Ty $f (∀ a $a->a))) (&down (vI $f $v) $v))
     (N "对于任意的类型变量" b ", 令" (&:= (app $delta_emp b) $empty) ".")
     (N "根据" (Ref "e-28") ", " (&in (&down $f $f_v) (VVd (∀ a $a->a) $delta_emp)) ".")
     (N "取" (&= $tau (cur0 $v)) ".")
     (N "我们有" (&= $f_v (LAM $e^)) "且" (&in $e^ (EEd $a->a (par0 (Upd $delta_emp a $tau)))) ".")
     (N "(我们有时将其写作" (EE (&-> $tau $tau)) ".)")
     (N "由" (&in $v $tau) ", 我们有" (&in (Ap $e^ $v) (EE $tau)) ", 因此" (&down (Ap $e^ $v) $v) ".")
     (N "于是, "
        (: (vI $f $v) $~>* (vI $f_v $v) $= (vI (@ (LAM $e^)) $v) $~> (&down (Ap $e^ $v) $v)) ".")))
   ((Exercise* #:id "ex-27")
    (B "[免费定理I] ") "我们考虑带有积的System F. 对于以下每个类型, 陈述一个对于该类型的所有居留元都成立的性质" $P
    " (" (∀ (&: $f $A) $P) "), 然后证明它. 你的性质应该尽可能地强."
    (Abc
     (Li (Fa a b (&-> a b (&c* a b))))
     (Li (Fa a b (&-> (&c* a b) a)))
     (Li (Fa a b (&-> a b)))))
   ((Exercise* #:id "ex-28")
    (B "[免费定理II] ") "证明以下命题: 给定一个类型为" (∀ a $a->a->a) "的封闭项" $f ", 以及任意两个封闭值" $v_1 "和" $v_2
    ", 我们有" (&down (vI $f $v_1 $v_2) $v_1) "或者" (&down (vI $f $v_1 $v_2) $v_2) ".")
   ((Exercise* #:id "ex-29")
    (B "[免费定理III] ") "设" $A_1 ", " $A_2 "和" $A "都是封闭类型, " $f "是一个类型为"
    (∀ a (&-> (@-> $A_1 $A_2 a) a)) "的封闭项, 而" $g "是一个类型为" (&-> $A_1 $A_2 $A) "的封闭项. 证明如果"
    (&down (vI $f $g) $v) ", 那么" (∃ $v_1 $v_2 (&down (Ap $g $v_1 $v_2) $v)) ". (本质上, 这意味着" $f
    "除了以某些参数调用" $g "之外什么也做不了.)")
   (P (RI "语义模型的局限") "重要的是要注意到, 我们的语义模型在其目前的形式下还不够强, 不足以证明我们的Church编码是"
      (Em "忠实的") "编码, 其意义在于, 我们无法证明我们对于一个类型的值的编码概括了我们对于这些值所期望的行为. "
      "作为例子, 我们来看" $bool "值的编码.")
   (P "对于任意满足" (Ty $v (&= $bool (∀ a $a->a->a))) "的值" $v ", 我们有一个免费定理:")
   ((Statement* #:id "e-31")
    (B "[" $bool "值的免费定理] ")
    (∀ $v_1 $v_2 (∃ $v^ (&in (&down (vI $v $v_1 $v_2) $v^) (cur0 (&cm $v_1 $v_2))))) ".")
   (P (Ref "e-31") "允许我们说" (&in (&down (@ (If $v $v_1 $v_2)) $v^) (cur0 (&cm $v_1 $v_2)))
      ". 这个结果有点弱: 它不保证" (If $v $v_1 $v_2) "的两次执行会求值到相同的值, 因为一次执行可能求值到" $v_1
      ", 而另一次求值到" $v_2 ". 因此, 这个定理不允许我们区分" $true:k "和" $false:k
      "这两个值. 我们实际上想要的是以下更强的引理, 其概括了" $bool "值所期望的行为.")
   ((Statement* #:id "e-32")
    (B "[" $bool "值所期望的行为] ")
    (@ (∀ $v_1 $v_2 (&down (vI $v $v_1 $v_2) $v_1))) "或者" (@ (∀ $v_1 $v_2 (&down (vI $v $v_1 $v_2) $v_2))) ".")
   (P "这个引理陈述的是, " $v "的应用要么总是产生第一个值 (" $then:k "分支), 要么总是产生第二个值 (" $else:k
      "分支). 我们表明, 我们的语义模型强到足以证明" (Ref "e-31") ", 但没有强到足以证明" (Ref "e-32")
      ". 我们通过向我们的语言添加一个扩展来做到这一点, 用这个扩展我们可以构造一个满足" (Ref "e-31") "但违反"
      (Ref "e-32") "的" $bool "值.")
   (P "我们用一个表达式" (If0 $e_1 $e_2) "来扩展语言, 其检查" $e_1 "的结果是否是" $0:n ". 如果是, 那么它返回"
      $0:n ", 否则它返回" $e_2 "的结果:"
      (Rules
       (Rule #f (&~>b (If0 $0:n $v) $0:n))
       (Rule #f (&!= $v $0:n) (&~>b (If0 $v $w) $w))
       (Rule #f (DGTy Δ Γ $e_1 $A) (DGTy Δ Γ $e_2 $A) (DGTy Δ Γ (If0 $e_1 $e_2) $A)))
      "即便有了这个扩展, 类型安全性和基本定理仍然成立. 然而, 我们现在可以构造以下的值:"
      (MB (&:= $v_bad (LAMT a (Lam* (list $x (&: $y a)) (If0 $x $y)))) ".")
      "我们可以看到" $v_bad "具有类型" $bool ", 并且满足" (Ref "e-31") "但不满足" (Ref "e-32") ". 当以" $int
      "实例化并给定参数" $0:n "和" $1:n "时, " $v_bad "返回" $0:n ", 即第一个参数. 与之相对, 当以" $int
      "实例化并给定第一个不为零的两个参数时, " $v_bad "返回第二个参数. 例如, 我们有:"
      (MB (split16 (&~>* (Ap (TAp $v_bad $int) $0:n $1:n) $0:n)
                   (&~>* (Ap (TAp $v_bad $int) $1:n $0:n) $0:n)))
      "因此, 我们的语义模型并不区分不同的" $bool "值. 为了证明我们的Church编码是忠实的编码, 我们需要将我们的模型扩展到对于"
      (Em "关系参数性") "的推理, 它最初由Reynolds " (Cites 9) " 提出.")
   (H3. "存在类型与不变量" #:id "sec-2.8")
   (P "为了证明存在类型可以用来维持不变量, 我们向语言引入一个新的构造: " $assert:k ". 当" $e "不求值到" $true:k "时, "
      (Ap $assert:k $e) "会卡住. 这个构造在句法上不是良类型的, 但是当正确地使用时 (即当有某种保证使得参数永远不会是"
      $false:k "时), 它在语义上是安全的."
      (MB (Gram
           (list "源项" $E (Alt $..h (Ap $assert:k $E)))
           (list "运行时项" $e (Alt $..h (Ap $assert:k $e)))
           (list "求值上下文" $K (Alt $..h (Ap $assert:k $K))))))
   (JHead "上下文操作语义" (&~>b $e_1 $e_2))
   (Rules $..h (Rule "assert-true" (&~>b (Ap $assert:k $true:k) $unit)))
   (P "现在我们可以使用" $assert:k "构造来断言我们的存在类型实现的不变量.")
   (P "考虑以下签名:"
      (MB (&:= $BIT $BIT:type) ".")
      "我们可以按照以下方式实现这个签名:"
      (MB (&:= $MyBit
               (PackT $int
                      (Rcd (&:= $bit $0:n) (&:= $flip (Lam $x ($1- $x))) (&:= $get (Lam $x (&> $x $0:n))))
                      $BIT))
          "."))
   (P "不难看出" $MyBit "实现了该签名, 而且其行为就像一个布尔, 假定" $bit "总是" $1 "或者" $0
      ". 事实上, 我们可以使用语义可靠性 (" (Ref "e-28") ") 和新的" $assert:k "构造来证明情况的确如此.")
   (P "为此, 我们修改" $MyBit ", 以在" $flip "和" $get "中断言不变量:"
      (MB (&:= $MyBit
               (split2 $pack:k
                       (brac (: $int (Mo ",")
                                (RcdL
                                 (list $bit $:= (comma $0:n))
                                 (list $flip $:= (comma flip-body))
                                 (list $get $:= get-body))))
                       $as:k $BIT)))
      "我们将顺序复合" (Seq $e_1 $e_2) "编码为" (Let $x $e_1 $e_2) ", 其中" $x "不在" $e_2
      "中自由出现. 而这又被编码为" (Ap (@ (Lam $x $e_2)) $e_1) ".")
   (P $assert:k "没有定型规则, 所以我们的新实现不是良类型的. 这是因为断言总会成立在静态上并不显然. 我们将必须证明它! "
      "所以我们能够期望的最好的结果是语义安全性: " (: $vDash (&: $MyBit $BIT)) ".")
   ((lemma)
    (B "[语义上安全的布尔] ") (&in $MyBit (VV $BIT)) ".")
   ((proof)
    (Outline
     $G0
     (G "" (&in $MyBit (VV $BIT)))
     (G (Span "取" (&:= $tau (cur0 (&cm $0:n $1:n)))) "")
     (G "" (Ls "只需证明"
               (RcdL
                (list $bit $:= (comma $0:n))
                (list $flip $:= (comma flip-body))
                (list $get $:= get-body))
               (: $in (VVd (Rcd (&: $bit a) (&: $flip $a->a) (&: $get (&-> a $bool))) $dBit))))
     (N "因此, 我们剩下三种情况.")
     (Sub (Span "情形: " $bit)
          (G "" (&= (&in $0:n (VVd a $dBit)) $tau))
          (N "这是真的, 因为" (&in $0:n (cur0 (&cm $0:n $1:n))) "."))
     (Sub (Span "情形: " $flip)
          (G "" (&in (@ flip-body) (VVd $a->a $dBit)))
          (G (Span "设" (&in $v $tau)) "")
          (G "" (&in (@ (Seq (bit? $v) ($1- $v))) (EEd a $dBit)))
          (N "因为" (&in $v $tau) ", 有"
             (: (@ (Seq (bit? $v) ($1- $v))) $~> (@ (Seq $unit ($1- $v))) $~> ($1- $v) $~> (Num (&- $1 $n)))
             ", 其中" (&= $v $n:n) ".")
          (G "" (&= (&in (Num (&- $1 $n)) (VVd a $dBit)) $tau))
          (N "因为" (&in (Num (&- $1 $n)) $tau) ", 我们得出结论."))
     (Sub (Span "情形: " $get)
          (N "通过与上述类似的推理, 我们表明" $assert:k "成功."))))
   (P "注意我们所有的结构性的句法安全规则都可以扩展到语义安全性. 换言之, 如果某段句法上良类型的代码" (Em "使用") "了" $MyBit
      ", 那么整个程序都将是语义上安全的, 因为每条句法定型规则都保持语义安全性. (整个程序不可能是句法上良类型的, 因为它包含"
      $MyBit ".) 这本质上就是我们在证明语义可靠性 (" (Ref "e-28")
      ") 时所证明的东西. 因此, 证明一个像上面那样的实现在语义上是安全的, 意味着使用该实现的任何代码都不能破坏不变量. 如果包含"
      $MyBit "的整个项在语义上是安全的, 那么不变量就会得到维持.")
   (P (RI "注意:") "向语言中添加一个新的原语" $assert:k "本来并非必要. 作为替代, 我们可以将其定义为"
      (MB (Defs
           (list (Ap $assert:k $E) $:= (If $E $unit (Ap $0:n $0:n)))
           (list (Ap $assert:k $e) $:= (If $e $unit (Ap $0:n $0:n)))))
      "显然, 这些定义具有相同的归约行为" -- "并且也具有相同的定型规则, 即没有. 这再次解释了为什么我们必须求助于" (Em "语义")
      "证明来表明坏事, 也就是崩溃 (这里是将" $0:n "当作函数使用), 不会发生.")
   ((Exercise* #:id "ex-30")
    "考虑以下的存在类型:"
    (MB (&:= $A (∃ a (Rcd (&: $zero:l a) (&: $add2 $a->a) (&: $toint (&-> a $int))))))
    "以及以下的实现:"
    (MB (&:= $E
             (PackT $int
                    (Rcd (&:= $zero:l $0:n) (&:= $add2 (Lam $x (&+ $x (Num 2)))) (&:= $toint (Lam $x $x)))
                    $A))
        ".")
    (P "本练习是要证明" $toint "只会产生偶数. 为此, 我们假定存在一个封闭的函数" (&: $even (&-> $int $bool))
       ", 其测试一个数是否是偶数. 假定我们用一个递归算子扩展了我们的演算, 那么我们可以将其定义如下:"
       (MB (Lines
            (: $even $:= (split2 (_ $fix:k (&cm $int $bool)) $f (: $x $.)))
            (Ind 2 (If (&= $x $0:n) $true:k
                       (If (&= $x $1:n) $false:k
                           (If (: $x $< $0:n) (Ap $f (@ (&+ $x (Num 2)))) (Ap $f (@ (&- $x (Num 2))))))))))
       (Abc
        (Li "假定有" (&:= (Assert $e) (If $e $unit (Ap $0:n $0:n))) ". 修改" $E "使得" $toint
            "在返回参数之前断言其为偶数.")
        (Li "使用语义模型证明你的新值是安全的 (即其类型擦除在" (VV $A) "中). 你可以假定" $even
            "如预期那样工作, 但请确保形式地陈述这个假设."))))
   ((Exercise* #:id "ex-31")
    "考虑以下的存在类型, 它为和类型的任意实现提供了一个接口."
    (MB (&:= $SUM:AB
             (∃ a (curb (Tab "right center left"
                             (list $myinj_1 $: (comma (&-> $A a)))
                             (list $myinj_2 $: (comma (&-> $B a)))
                             (list $mycase $: (∀ b (&-> a (@-> $A b) (@-> $B b) b))))))))
    (P "当然, 我们现在可以使用我们内建于语言中的和类型来实现这个类型. 但是, 作为替代, 我们也可以选取一个不同的实现" --
       "一个在某种意义上" (Q "大胆") "的实现, 因为它在句法上不是良类型的. 然而, 多亏了存在类型所提供的抽象, "
       "我们可以确信在运行时不会发生崩溃 (即程序不会卡住).")
    (P "我们将这样一个实现定义如下:"
       (MB (&:= (appl $MySum $A $B)
                (split2 $pack:k
                        (RcdL
                         (list $myinj_1 $:= (comma (Lam $x (Pair $1:n $x))))
                         (list $myinj_2 $:= (comma (Lam $x (Pair (Num 2) $x))))
                         (list $mycase $:=
                               (LAM (Lam* (list $x $f_1 $f_2)
                                          (If (&== (Proj $1 $x) $1:n)
                                              (Ap $f_1 (@ (Proj $2 $x)))
                                              (Ap $f_2 (@ (Proj $2 $x)))))))))))
       "你的任务是表明该实现是安全的: 证明对于所有的封闭类型" $A "和" $B ", 我们有"
       (&in (appl $MySum $A $B) (VV $SUM:AB)) "."))
   (H3. "上下文等价与关系参数性" #:id "sec-2.9")
   (P "我们重新审视证明我们的Church编码是" (Em "完全") "且" (Em "忠实")
      "的编码的问题. 它们是完全的, 意思是编码包括了我们期望作为该类型元素的所有典范形式; 而它们是忠实的, "
      "意思是编码不包括那些行为不像某个典范形式的东西.")
   (P "在" $bool "的特定情况下, 我们想要证明我们对于" $true:k "和" $false:k "的编码的行为确实分别像布尔值" $true:k "和"
      $false:k ". 作为行动计划, 我们想要证明如果" (Ty $v $bool) ", 那么" $v "和"
      (&:= (eta $v) (If $v $true:k $false:k)) "具有相同的行为. 也就是说, 我们证明如果我们"
      (Em "以布尔值预期的使用方式") "使用" $v "来构造另一个布尔, 那么新的表达式应该具有与" $v "相同的行为.")
   (P "为了定义何谓" (Q "行为像") ", 我们引入" (Em "上下文等价") ", 并且, 为了证明它, 引入Reynolds的"
      (Em "关系参数性") " " (Cites 9) ". 注意, 虽然这里我们在System F中工作, 但是这些结果也可以扩展到具有更复杂特性的语言.")
   (P (RI "程序上下文") "为了定义上下文等价, 我们定义" (Em "程序上下文") -- "在任意位置 (甚至在绑定子之下) 带有一个洞的上下文."
      (MB (Gram
           (list "程序上下文" $C
                 (Alt $hole (Ap $C $e) (Ap $e $C) (Lam $x $C) (LAMT a $C) (TAp $C $A) (&+ $C $e) (&+ $e $C)))
           (list "" $ $\| (Alt (Pack $C) (Unpack $C $x $e) (Unpack $e $x $C) $..c))))
      "与求值上下文类似, 程序上下文具有一个填充操作, 其将一个表达式填入洞中, 记作" (Plug $C $e)
      ". 其定义是直接的 (这里不再详细写出).")
   ((Exercise* #:id "ex-32")
    (Abc
     (Li "是否存在不是程序上下文的求值上下文? 如果有, 给出3个例子. 如果没有, 解释为什么没有.")
     (Li "是否存在不是求值上下文的程序上下文? 如果有, 给出3个例子. 如果没有, 解释为什么没有.")
     (Li "是否存在既是程序上下文又是求值上下文的上下文? 如果有, 给出3个例子. 如果没有, 解释为什么没有.")))
   (JHead "程序上下文定型" (PC0 $C $A^:t))
   (Rules
    (Rule "hole" (PC Δ Γ $hole $A))
    (Rule "lam" (PC $D^ (&cm $G^ (&: $x $A_1)) $C $A_2) (PC0 (Lam $x $C) (&-> $A_1 $A_2)))
    (Rule "app-l" (PC0 $C (&-> $A_2 $A^:t)) (T^ $e $A_2) (PC0 (Ap $C $e) $A^:t))
    (Rule "app-r" (PC0 $C $A_2) (T^ $e (&-> $A_2 $A^:t)) (PC0 (Ap $e $C) $A^:t))
    (Rule "bigLam" (PC (&cm $D^ a) $G^ $C $A^:t) (PC0 (LAMT a $C) (∀ a $A^:t)))
    (Rule "bigApp" (PC0 $C (∀ a $A^:t)) (DVd $D^ $A_1) (PC0 (TAp $C $A_1) (Subst $A^:t $A_1 a)))
    (Rule "pack" (PC0 $C (Subst $A^:t $A_1 a)) (DVd $D^ $A_1) (PC0 (Pack $C) (∃ a $A^:t)))
    (Rule "unpackL" (PC0 $C $Ex.B) (DGTy (&cm $D^ a) (&cm $G^ (&: $x $B)) $e^ $D) (DVd $D^ $D)
          (PC0 (Unpack $C $x $e^) $D))
    (Rule "unpackR" (PC (&cm $D^ a) (&cm $G^ (&: $x $B)) $C $D) (T^ $e $Ex.B) (DVd $D^ $D)
          (PC0 (Unpack $e $x $C) $D))
    (Rule "sumL" (PC0 $C $int) (T^ $e $int) (PC0 (&+ $C $e) $int))
    (Rule "sumR" (PC0 $C $int) (T^ $e $int) (PC0 (&+ $e $C) $int)))
   (P "判断" (PC0 $C $A^:t) "本质上是说, 如果" (DGTy Δ Γ $e $A) ", 那么" (T^ (Plug $C $e) $A^:t)
      ". 然而, 与求值上下文" $K "不同, 这次我们" (Em "内涵地") " (即作为一个归纳定义) 定义这个判断. 采用不同定义的原因将在下文中变得清楚.")
   (JHead "上下文等价" (CEq $e_1 $e_2 $A))
   (MB (&:= (@ (CEq $e_1 $e_2 $A))
            (∀ $C (&=> (@ (PC $empty $empty $C $int))
                       (∃ $n (&conj (&down (Plug $C $e_1) $n:n) (&down (Plug $C $e_2) $n:n))))))
       ".")
   (P "{译注: 原文在约束" (PC $empty $empty $C $int) "之后写的是句点, 即将其作为全称量词的限定条件, 这里写作蕴涵.}")
   (JHead "逻辑等价" (LEq $e_1 $e_2 $A))
   (MB (&:= (@ (LEq $e_1 $e_2 $A))
            (∀ $delta (∀ (&in (P2 $gamma_1 $gamma_2) (GGd Γ))
                         (&in (P2 (app $gamma_1 $e_1) (app $gamma_2 $e_2)) $EAd))))
       ".")
   (JHead "表达式关系" $EAd)
   (MB (&:= $EAd
            (setI (P2 $e_1 $e_2)
                  (∃ $v_1 $v_2 (&conj (&down $e_1 $v_1) (&down $e_2 $v_2) (&in (P2 $v_1 $v_2) $VAd)))))
       ".")
   (JHead "值关系" $VAd)
   (MB (Defs
        (list $VRel $:= (PP (&c* $CVal $CVal)))
        (list (VVd a) $:= (app $delta a))
        (list (VVd $int) $:= (cur0 (P2 $n:n $n:n)))
        (list (VVd $A->B) $:=
              (curb (Lines
                     (split2 (&in (P2 (Lam $x_1 $e_1) (Lam $x_2 $e_2)) (&c* $CVal $CVal)) $\|)
                     (Ind 1 (∀ (&in (P2 $v_1 $v_2) $VAd)
                               (&in (P2 (Subst $e_1 $v_1 $x_1) (Subst $e_2 $v_2 $x_2)) (EEd $B)))))))
        (list (VVd $Al.A) $:=
              (setI (&in (P2 (LAM $e_1) (LAM $e_2)) (&c* $CVal $CVal))
                    (∀ (&in $R $VRel) (&in (P2 $e_1 $e_2) (EEd $A $dR)))))
        (list (VVd $Ex.A) $:=
              (setI (P2 (Pack $v_1) (Pack $v_2))
                    (∃ (&in $R $VRel) (&in (P2 $v_1 $v_2) (VVd $A $dR)))))))
   (JHead "上下文关系" (GGd Γ))
   (MB (&:= (GGd Γ)
            (setI (P2 $gamma $gamma^) (GDom $gamma $gamma^ Γ (&in (P2 (g $x) (app $gamma^ $x)) $VAd))))
       ".")
   ((Lemma* #:id "e-33")
    (B "[二元值包含] ") "如果" (&in (P2 $v_1 $v_2) $VAd) ", 那么也有" (&in (P2 $v_1 $v_2) $EAd) ".")
   ((Exercise* #:id "ex-33")
    "证明变量和类型抽象的关系相容性引理. 也就是说, 证明"
    (Rules (Rule #f (&in $x:A Γ) (LEq $x $x $A)))
    "以及"
    (Rules (Rule #f (DGTy $Da Γ (&log $e $e^) $A) (LEq (LAM $e) (LAM $e^) $Al.A))))
   ((Theorem* #:id "e-34")
    (B "[" $approx "相对于" $equiv:ctx "的可靠性] ")
    "如果" (&sube (FV $e_1) (app $dom Γ)) "且" (&sube (FV $e_2) (app $dom Γ)) "且" (LEq $e_1 $e_2 $A)
    ", 那么" (CEq $e_1 $e_2 $A) ".")
   ((proof)
    "设" (PC $empty $empty $C $int) "." (Br)
    "根据相容性 (" (Ref "e-35") "), " (DGTy $empty $empty (&log (Plug $C $e_1) (Plug $C $e_2)) $int) "." (Br)
    "根据充分性 (" (Ref "e-36") "), 我们就完成了证明.")
   ((Lemma* #:id "e-35")
    (B "[相容性] ")
    "如果" (&sube (FV $e_1) (app $dom Γ)) "且" (&sube (FV $e_2) (app $dom Γ)) ", " (LEq $e_1 $e_2 $A)
    "且" (PC0 $C $A^:t) ", 那么" (T^ (&log (Plug $C $e_1) (Plug $C $e_2)) $A^:t) ".")
   ((proof) "通过对于" $C "进行归纳, 然后对于每种情况使用相容性引理.")
   ((Lemma* #:id "e-36")
    (B "[充分性] ") "如果" (&in (P2 $e_1 $e_2) (EE $int)) ", 那么对于某个" $n "有" (&down $e_1 $n:n) "且"
    (&down $e_2 $n:n) ".")
   ((proof) "根据定义.")
   ((Example* #:id "e-37")
    (B "[表示独立性] ")
    (MB (Defs
         (list $BIT $:= $BIT:type)
         (list $IntBit $:=
               (Pack (Rcd (&:= $bit $0:n) (&:= $flip (Lam $x ($1- $x))) (&:= $get (Lam $x (&> $x $0:n))))))
         (list $BoolBit $:=
               (Pack (Rcd (&:= $bit $false:k) (&:= $flip (Lam $x (Ap (Sf "not") $x)))
                          (&:= $get (Lam $x $x)))))))
    (Em "目标:") " " (Ty (&log $IntBit $BoolBit) $BIT) ".")
   ((proof) "取" (&:= $R (cur0 (&cm (P2 $0:n $false:k) (P2 $1:n $true:k)))) ".")
   ((Theorem* #:id "e-38")
    (B "[逻辑关系的基本性质] ") "如果" (GTy Γ $e $A) ", 那么" (GTy Γ (&log $e $e) $A) ".")
   ((proof) "通过对于" $e "进行归纳以及相容性引理.")
   (P "现在我们可以回过头来证明" $bool "是一个完全且忠实的编码.")
   ((Theorem* #:id "e-39")
    "如果" (Ty $e $bool) ", 那么" (Ty (&ctxeq $e (eta $e)) $bool) ".")
   ((proof)
    (Outline
     $G0
     (G (Ty $e $bool) (Ty (&ctxeq $e (eta $e)) $bool))
     (G "" (Span "根据可靠性 (" (Ref "e-34") ") " (Ty (&log $e (eta $e)) $bool)))
     (G (Span "设" $delta "是一个类型代换") (&in (P2 $e (If $e $true:k $false:k)) $bool:d))
     (N "根据基本性质 (" (Ref "e-38") ") 和我们的假设, " (&in (P2 $e $e) $bool:d) ".")
     (N "于是" (&down $e $v) ", 且 (i) " (&in (P2 $v $v) (VVd $bool)) ".")
     (N "另外, " (&in (&down (If $e $true:k $false:k) $b) (cur0 (&cm $true:k $false:k))) ".")
     (G "" (&in (P2 $v $b) (VVd $bool)))
     (G "" (&in (P2 $v $b) (VVd (∀ a $a->a->a))))
     (N "设" (&in $R $VRel) ", " (&in (P2 $v_1 $v_2) $R) ", " (&in (P2 $v_1^ $v_2^) $R) ".")
     (G "" (&in (P2 (vI $v $v_1 $v_1^) (vI $b $v_2 $v_2^)) $S-R))
     (G "" (Span "只需证明"
                 (&in (P2 (vI $v $v_1 $v_1^) (vI (@ (If $v $true:k $false:k)) $v_2 $v_2^)) $S-R)))
     (G "" (&in (P2 (vI $v $v_1 $v_1^) (vI (@ $vtf) $v_2 $v_2^)) $S-R))
     (N "取" (&in (&:= $S (cur0 (&cm (P2 $v_1 $true:k) (P2 $v_1^ $false:k)))) $VRel) ".")
     (N "于是, 根据 (i), " (&in (P2 (vI $v $v_1 $v_1^) $vtf) (EEd a $dS)) ".")
     (N (&down (vI $v $v_1 $v_1^) $v_a) ", " (&down $vtf $v_b))
     (G (&in (P2 $v_a $v_b) $S)
        (Span "只需证明" (&in (P2 $v_a (vI $v_b $v_2 $v_2^)) $S-R)))
     (G- (Span "我们检视" (&in (P2 $v_a $v_b) $S)) "")
     (G "" (&in (P2 $v_1 (vI $true:k $v_2 $v_2^)) $S-R))
     (G- "" (&in (P2 $v_1 $v_2) $R))
     (G "" (&in (P2 $v_1^ (vI $false:k $v_2 $v_2^)) $S-R))
     (G "" (&in (P2 $v_1^ $v_2^) $R))))
   ((Exercise* #:id "ex-34")
    "证明我们在" (Ref "sec-2.5") "中对于自然数的Church编码是完全且忠实的. 也就是说, 证明如果" (Ty $n $nat) ", 那么"
    (Ty (&ctxeq $n (Ap (TAp $n $nat) $zero $succ:c)) $nat) ".")
   ((Exercise* #:id "ex-35")
    "在" (Ref "ex-31") "中, 我们已经将和编码为带标签的序对. 当然, 我们也可以使用原始的和, "
    "以一种平凡的方式来定义该存在类型的一个实例:"
    (MB (&:= (appl $SumSum $A $B)
             (split2 $pack:k
                     (RcdL
                      (list $myinj_1 $:= (comma (Lam $x (Inj $1 $x))))
                      (list $myinj_2 $:= (comma (Lam $x (Inj $2 $x))))
                      (list $mycase $:=
                            (LAM (Lam* (list $x $f_1 $f_2)
                                       (split2 $match:k $x $with:k (Bind (Inj $1 $x_1) (Ap $f_1 $x_1)) $\|
                                               (Bind (Inj $2 $x_2) (Ap $f_2 $x_2)) $end:k))))))))
    "证明这两个实现是上下文等价的, 即"
    (Ty (&ctxeq $SumSum $MySum) $SUM:AB) ".")))
(define sts_p2 (append part1 part2))
