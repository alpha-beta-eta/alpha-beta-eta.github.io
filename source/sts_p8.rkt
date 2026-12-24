#lang racket
(provide sts_p8)
(require "sts_defs.rkt")
;local notation
(define $gamma^ (&prime $gamma))
(define (gh s) (lambda x* (if (null? x*) (_ (Sf s) $gamma) (apply app (_ (Sf s) $gamma) x*))))
(define mono (gh "mono"))
(define lb (gh "lb"))
(define left (gh "left"))
(define right (gh "right"))
(define pending (gh "pending"))
(define shot (gh "shot"))
(define AGM (gh "AGM"))
(define EGM (gh "EGM"))
(define $g:expr (_ $gamma (Rm "expr")))
(define $g:heap (_ $gamma (Rm "heap")))
(define (left:e x) (app (_ (Sf "left") $g:expr) x))
(define (right:e x) (app (_ (Sf "right") $g:expr) x))
(define (EGM:h x) (app (_ (Sf "EGM") $g:heap) x))
(define (timeless P) (app (Sf "timeless") P))
(define $hook (Mo "&hookrightarrow;"))
(define (AMap a b) (: a (_ $hook $gamma) b))              ;fragment of an agreement map
(define $dmap (Mo "&#x2907;"))
(define (EMap a b [g $gamma]) (: a (_ $dmap g) b))        ;fragment of an updatable map
(define (GV q x) (: $gamma (^^ $hook q) x))               ;ghost variable with a fraction
(define (Pt l v) (&\|-> l v))
(define (PtS l v) (: l (_ $\|-> (Rm "s")) v))
(define (TrueV P) (Vd $True P))
(define $Qv (app $Q $v))
(define $wpQ (Wp $e $v $Qv))
(define $n+1 (&+ $n $1))
(define $m+1 (&+ $m $1))
(define $T-N (&setminus $top $N:ns))
;outline rows that use the whole width: W left, R right, W-/R- with a rule below
(define (wide align line? x*)
  (Tr (keyword-apply
       Td '(#:attr*)
       `(((colspan "2")
          (style ,(string-append (if line? "border-bottom: 1px solid; " "")
                                 "text-align: " align "; padding: 0.2em 0.4em;"))))
       x*)))
(define (W . x*) (wide "left" #f x*))
(define (W- . x*) (wide "left" #t x*))
(define (R . x*) (wide "right" #f x*))
(define (R- . x*) (wide "right" #t x*))
(define (Gap x) (: (Mspace #:attr* '((width "0.4em"))) x)) ;separates nested fancy updates
;the Symbol ADT
(define $SYMBOL (Rm "SYMBOL"))
(define $Symbol (Rm "Symbol"))
(define $mkSym (Sf "mkSym"))
(define $check (Sf "check"))
(define (Rec . row*) (curb (apply Tab "right center left" row*)))
(define (mkSymF l)
  (Lam $blank (Let $x (Deref l) (Seq (Store l (&+ $x $1)) $x))))
(define (checkF l) (Lam $x (Assert (&< $x (Deref l)))))
(define (SymRec l)
  (Rec (list $mkSym $:= (: (mkSymF l) (Mo ",")))
       (list $check $:= (checkF l))))
(define $da:tau (&cm $delta (&\|-> $alpha $tau)))
(define $InvN (∃ $n (&sep (Pt $ell $n:n) (mono $n))))
(define $InvN:box (Inv $InvN $N:ns))
(define $1->a (&-> $One $alpha))
(define $a->1 (&-> $alpha $One))
(define $Inv+1 (&sep (Pt $ell (Num $n+1)) (mono $n+1) (lb $n+1)))
(define $InvUse (&sep (Pt $ell $n:n) (mono $n) (lb $m+1) (&<= $m+1 $n)))
(define $w=u (&= $w $unit))
;resource algebras
(define $A:c $A:script)
(define $V:bar (OverBar $V:script))
(define (V_ M) (_ $V:bar M))
(define $? (Mi "?" #:attr* '((mathvariant "normal"))))
(define $??? (Mi "???" #:attr* '((mathvariant "normal"))))
(define $A? (^ $A:c $?))
(define $RAq (tu0 $A:c $d* $V:bar (&abs $blank)))
(define $incl (Mo "&#x227C;"))
(define-infix* (&incl $incl))
(define (&inclM a b [M $M]) (: a (_ $incl M) b))
(define $~~>L (_ $~~> (Sf "L")))
(define-infix* (&~~>L $~~>L))
(define $varepsilon (Mi "&#x3B5;"))
(define $eps_M (_ $varepsilon $M))
(define $a^ (&prime $a))
(define $b^ (&prime $b))
(define $x_f:s (_ $x (Sf "f")))
(define $inval (Mi "&#x21AF;" #:attr* '((mathvariant "normal"))))
(define $plus (Mi "+" #:attr* '((mathvariant "normal"))))
(define $NN+ (tu0 $NN $plus))
(define $NNmax (tu0 $NN $max))
(define $01 (: (Mo "(" #:attr* '((stretchy "false"))) (&cm $0 $1) (Mo "]" #:attr* '((stretchy "false")))))
(define $frac (tu0 $01 $plus))
(define $Ex (It "Ex"))
(define $Ag (It "Ag"))
(define $Auth (It "Auth"))
(define (Ex X) (app $Ex X))
(define (Ag X) (app $Ag X))
(define (Auth X) (app $Auth X))
(define (ex x) (app (Sf "ex") x))
(define (ag x) (app (Sf "ag") x))
(define (Option M) (app (Sf "option") M))
(define $None (Sf "None"))
(define (Some x) (app (Sf "Some") x))
(define (auth a) (: (Mo "&bull;" #:attr* '((form "prefix") (lspace "0") (rspace "0.05em"))) a))
(define (frag a) (: (Mo "&#x25E6;" #:attr* '((form "prefix") (lspace "0") (rspace "0.05em"))) a))
(define $+inv (_ $+ $inval))
(define (&+inv a b) (: a $+inv b))
(define (inj i x) (app (_ $inj:k i) x))
(define (excl M a) (app (if M (_ (Rm "excl") M) (Rm "excl")) a))
(define $M_i (_ $M $i))
(define (bigset x P) (curb (: x (Mo "&vert;" #:attr* '((stretchy "true"))) P)))
(define (MapC x . P*) (bra0 (: x $\| (apply &cm P*))))
(define $infinite (: $G (Mtext "&nbsp;无限")))
;binary logical relation
(define $R:c $R:script)
(define $N_R (_ $N:script (Rm "R")))
(define $RInv (Inv $R:c $N_R))
(define $spec (Sf "spec"))
(define (Spec e) (app $spec e))
(define $ctx (Rm "ctx"))
(define $le:ctx (_ $<= $ctx))
(define (CRef D G a b A) (Vd (&sc D G) (&: (: a $le:ctx b) A)))
(define (LRef D G a b A) (: (&sc D G) $vDash (&: (&preceq a b) A)))
(define $e_1e_2 (Ap $e_1 $e_2))
(define (Sim a b v w Q) (&: (&preceq a b) (cur0 (Bind (&cm v w) Q))))
(define $Qvw (appl $Q $v $w))
(define (SimQ a b) (Sim a b $v $w $Qvw))
(define (WpS e K) (Wp e $v (∃ $w (&sep (Spec (Plug K $w)) $Qvw))))
(define (CtxTy D G A) (tu0 (&sc D G A)))
(define $CtxC (CtxTy Δ Γ $A))
(define $Ctx0 (CtxTy $empty $empty $One))
(define $gg (tu0 $gamma_i $gamma_s))
(define (gi e) (ap $gamma_i e))
(define (gs e) (ap $gamma_s e))
(define $E-N (&setminus $E:mask $N:ns))
(define $E-R (&setminus $E:mask $N_R))
(define $A->B (&-> $A $B))
(define $e_s^ (pr_ $e $s))
(define (Conf e h) (tu0 e h))
(define $e0h0 (Conf $e_0 $h_0))
(define $vw (tu0 $v $w))
(define $Clo (FUpd $E-R $E:mask $True))
(define $Wand (@ (&wand (Later $R:c) $Clo)))
(define $GoalUp (FUpd $E-R $E:mask (Spec $e^)))
(define $EB (EEd $B))
(define (Pairs a b) (tu0 a b))
(define $e_i:C (Plug $C $e_i))
(define $e_s:C (Plug $C $e_s))
(define $RInvC (Inv (_ $R:c (&cm $g:expr $g:heap $e_s:C $h)) $N_R))
(define $Loc (It "Loc"))
(define $Val (It "Val"))
;repeated ghost theories
(define $sync:alloc (TrueV (BUpd (∃ $gamma (&sep (left $x) (right $x))))))
(define $sync:agree (Vd (&sep (left $x) (right $y)) (&= $x $y)))
(define $sync:upd (Vd (&sep (left $x) (right $y)) (BUpd (: (&sep (left $z) (right $z))))))
(define OneShotRules
  (Rules
   (TrueV (BUpd (∃ $gamma (pending))))
   (Vd (pending) (BUpd (shot $x)))
   (Vd (shot $x) (Pers (shot $x)))
   (Vd (&sep (pending) (shot $x)) $False)
   (Vd (&sep (pending) (pending)) $False)
   (Vd (&sep (shot $x) (shot $y)) (&= $x $y))
   (timeless (pending))
   (timeless (shot $x))))
(define AgMapRules
  (Rules
   (TrueV (BUpd (∃ $gamma (AGM $empty))))
   (Vd (&sep (AMap $k $a) (AMap $k $b)) (&= $a $b))
   (Vd (AMap $k $a) (Pers (AMap $k $a)))
   (Rule #f (&= (Look $M $k) $bottom)
         (Vd (AGM $M) (: $upd (&sep (AGM (Upd $M $k $a)) (AMap $k $a)))))
   (Vd (&sep (AGM $M) (AMap $k $a)) (&= (Look $M $k) $a))
   (timeless (AMap $k $a))
   (timeless (AGM $M))))
(define sts_p8
  (list
   (H2. "幽灵状态" #:id "sec-8")
   (P "回忆一下, 在" (Ref "sec-4.7") "中, 我们简要地讨论了要用协议来丰富那里所呈现的逻辑关系需要些什么. "
      "更具体地说, 我们讨论了如何以状态迁移系统的形式向逻辑关系添加" (Em "幽灵状态")
      " (即程序中并不存在, 但对于程序的验证有用的状态). 下面我们将看到如何在Iris中使用幽灵状态 "
      "(不仅仅是以迁移系统的形式).")
   (P "具体起见, 我们考虑一个例子, 即来自" (Ref "sec-4.7") "的Symbol ADT {译注: Symbol ADT实际上出现于"
      (Ref "sec-4.8.1") ".}:"
      (MB (Defs
           (list $SYMBOL $:=
                 (∃ $alpha (Rec (list $mkSym $: (: $1->a (Mo ",")))
                                (list $check $: $a->1))))
           (list $Symbol $:=
                 (Lines
                  (split2 $let:k (&= $c (New $0:n)) $in:k)
                  (split2 $pack:k (angb (: $int (Mo ",") (SymRec $c))) $as:k $SYMBOL))))))
   (P "直觉上, 为了证明Symbol ADT处于我们的逻辑关系之中, 我们会想要建立一个包含引用" $c "的所有权的不变量"
      $I ", 然后为" $alpha "选取由所有当前小于引用" $c "的值的自然数构成的类型. 在Iris中, 我们可以通过使用一种称为"
      (Q "单调增长的自然数") "的幽灵状态来做到这一点.")
   (JHead "单调增长的自然数" (mono $n) (lb $n))
   (P "单调增长的自然数以两个命题" (mono $n) "和" (lb $n) "的形式出现, 它们代表由名字" $gamma
      "联系起来的两份幽灵状态. 幽灵状态" (mono $n) "表达了" $gamma "的当前值为" $n
      ", 而且它只能随着时间增长. 幽灵状态" (lb $n) "是" $gamma "的值的一个下界. 既然" (mono $n)
      "只能增长, 那么随着时间的推移, 它始终都是" $gamma "的值的一个下界. 形式上, 这种关系由以下规则刻画:"
      (Rules
       (Rule "MakeBound" (Vd (mono $n) (&sep (mono $n) (lb $n))))
       (Rule "UseBound" (Vd (&sep (mono $n) (lb $m)) (&>= $n $m)))
       (Rule "BoundPers" (Vd (lb $n) (Pers (lb $n))))
       (Rule "IncreaseVal" (Vd (mono $n) (BUpd (mono $n+1))))
       (Rule "NewMono" (TrueV (BUpd (∃ $gamma (mono $n)))))
       (Rule "MonoTimeless" (timeless (mono $n)))
       (Rule "BoundTimeless" (timeless (lb $n)))))
   (P "规则" (RN "MakeBound") "允许我们从当前值" (mono $n) "创建一个新的下界" (lb $n) ". 规则"
      (RN "UseBound") "则在之后允许我们证明当前值" (mono $n)
      "不小于我们所创建的任何下界" (lb $m) ". {译注: 原文此处写作" (Q "不大于") " (not greater than), 应为笔误.} 规则"
      (RN "BoundPers") "保证了下界" (lb $n) "是持续的. 规则" (RN "IncreaseVal") "和" (RN "NewMono")
      "使用了Iris的一个我们到目前为止还没有讨论过的新模态, 即更新模态" (BUpd $P)
      ", 我们将在下面讨论它. 直觉上, " (RN "IncreaseVal") "是说我们总是可以用一次更新将当前值" (mono $n)
      "增加一. 规则" (RN "NewMono") "允许我们创建一个新的单调增长的自然数" (mono $n)
      ", 其中该规则为我们选取一个 (新鲜的) 名字" $gamma ". 规则" (RN "MonoTimeless") "和" (RN "BoundTimeless")
      "保证了两个新的联结词都是永恒的, 因而易于在不变量中使用.")
   (JHead "更新模态" (BUpd $P))
   (P "直觉上, 更新模态" (BUpd $P) "的意思是, 在 (可能) 对当前的幽灵状态进行一些更新之后, " $P
      "成立. 除了像" (RN "IncreaseVal") "和" (RN "NewMono")
      "这样特定于某种幽灵状态的规则, 更新模态还具有以下结构规则:"
      (Rules
       (Rule "UpdReturn" (Vd $P (BUpd $P)))
       (Rule "UpdBind" (Vd (&sep (@ (BUpd $P)) (@ (&wand $P (BUpd $Q)))) (BUpd $Q)))
       (Rule "UpdWP" (Vd (BUpd $wpQ) $wpQ))))
   (P "有了" (RN "UpdReturn") ", 我们总是可以将当前状态" $P "更新为其自身 (通过什么都不做). 有了" (RN "UpdBind")
      ", 我们可以将两次更新复合成单独一次更新. (这些规则合在一起使得更新模态" (BUpd $P) "成为一个单子.) 有了"
      (RN "UpdWP") ", 我们可以在最弱前条件处执行一次更新. 为了解释这条规则是如何使用的, 先推导出更新模态的一些性质会有所帮助:")
   ((Exercise* #:id "ex-93")
    "证明更新模态的以下导出规则:"
    (Rules
     (Rule "UpdWand" (Vd (&sep (@ (BUpd $P)) (@ (&wand $P $Q))) (BUpd $Q)))
     (Rule "UpdMono" (Vd $P $Q) (Vd (BUpd $P) (BUpd $Q)))
     (Rule "UpdTrans" (Vd (BUpd (BUpd $P)) (BUpd $P)))
     (Rule "UpdFrame" (Vd (&sep $P (BUpd $Q)) (BUpd (@ (&sep $P $Q)))))))
   ((Exercise* #:id "ex-94")
    "推导单调增长的数的以下规则:"
    (Rules (Rule "IncreaseMono" (&<= $n $m) (Vd (mono $n) (BUpd (mono $m))))))
   (P "手头有了这些导出性质, 现在我们来看一个例子, 它展示了如何在最弱前条件的证明过程中更新幽灵状态:")
   ((Lemma* #:id "e-97")
    (MB (Rule #f (&<= $n $m)
              (Vd (@ (&wand (mono $m) $wpQ)) (@ (&wand (mono $n) $wpQ))))))
   ((proof)
    (Outline
     $G1
     (G- (&sep (&<= $n $m) (@ (&wand (mono $m) $wpQ)) (mono $n)) $wpQ)
     (N "根据" (RN "IncreaseMono"))
     (G- (&sep (@ (&wand (mono $m) $wpQ)) (BUpd (mono $m))) $wpQ)
     (N "根据" (RN "UpdWP"))
     (G (&sep (@ (&wand (mono $m) $wpQ)) (BUpd (mono $m))) (BUpd $wpQ))
     (N "由" (RN "UpdWand") "得出")))
   ((Exercise* #:id "ex-95")
    "证明以下导出性质:"
    (MB (Vd (@ (∀ $gamma (&wand (mono $n) $wpQ))) $wpQ) "."))
   (P (RI "Iris证明模式") "上述引理的证明原则上展示了我们如何基于更新模态的基本规则, 使用更新模态来更新幽灵状态. "
      "因为证明中用来更新幽灵状态的模式都与上述证明非常相似, 所以IPM为其提供了一些策略支持. 具体来说, 它提供了策略"
      (Code "iMod \"H\"") ", 如果当前目标是一个最弱前条件, 那么该策略就会从假设" (Code "H")
      "中去除一个更新模态. 事实上, 上述整个证明本质上可以浓缩为" (Code "iMod") "的一次应用: "
      (Code "iMod (increase_mono with \"Hn\") as \"Hm\"") "将幽灵状态" (mono $n) " (在上下文中名为" (Code "Hn")
      ") 更新为" (mono $m) " (在上下文中名为" (Code "Hm") ").")
   (P (RI "Symbol ADT") "让我们回到Symbol ADT. 配备了更新和单调增长的自然数, "
      "我们现在可以沿着上面提到的直觉性论证的思路进行证明了.")
   ((Lemma* #:id "e-98")
    (MB (&in $Symbol (EEd $SYMBOL)) "."))
   ((proof)
    (Outline
     $G1
     (G- "" (Wp $Symbol $v (&in $v (VV $SYMBOL))))
     (G- (Pt $ell $0:n) (: $pack:k (SymRec $ell)))
     (G (&sep (Pt $ell $0:n) (mono $0)) (: $pack:k (SymRec $ell)))
     (W- "根据" (RN "NewMono") "并执行该更新.")
     (G- $InvN:box (: $pack:k (SymRec $ell)))
     (G $InvN:box "")
     (R (: $exists $tau $.
           (Lines (&in (@ (mkSymF $ell)) (: (VV $1->a) $da:tau))
                  (: $sep (&in (@ (checkF $ell)) (: (VV $a->1) $da:tau))))))
     (N "取" (&:= $tau (setI $n:n (lb $n+1))) ".")
     (Sub (Span "情形" $mkSym)
          (G $InvN:box "")
          (R- (&in (@ (mkSymF $ell)) (: (VV $1->a) $da:tau)))
          (G $InvN:box "")
          (R- (Wp (Let $x (Deref $ell) (Seq (Store $ell (&+ $x $1)) $x)) $v (&in $v $tau)))
          (G $InvN "")
          (R- (WpE $T-N (@ (Let $x (Deref $ell) (Seq (Store $ell (&+ $x $1)) $x)))
                   $v (&sep (&in $v $tau) (@ $InvN))))
          (G (&sep (Pt $ell (Num $n+1)) (mono $n)) "")
          (R- (WpE $T-N $n:n $v (&sep (&in $v $tau) (@ $InvN))))
          (N "根据" (Ref "e-97") "和" (RN "MakeBound"))
          (G $Inv+1 "")
          (R- (WpE $T-N $n:n $v (&sep (&in $v $tau) (@ $InvN))))
          (G $Inv+1 (&sep (&in $n:n $tau) (@ $InvN))))
     (Sub (Span "情形" $check)
          (G $InvN:box "")
          (R- (&in (@ (checkF $ell)) (: (VV $a->1) $da:tau)))
          (G- (&sep $InvN:box (&in $v $tau))
              (Wp (@ (Assert (&< $v (Deref $ell)))) $w $w=u))
          (G (&sep (@ $InvN) (&in $v $tau)) "")
          (R- (WpE $T-N (@ (Assert (&< $v (Deref $ell)))) $w (&sep $w=u $InvN)))
          (G (&sep (@ $InvN) (lb $m+1)) "")
          (R- (WpE $T-N (@ (Assert (&< $m:n (Deref $ell)))) $w (&sep $w=u $InvN)))
          (N "根据" (RN "UseBound"))
          (G $InvUse "")
          (R (WpE $T-N (@ (Assert (&< $m:n (Deref $ell)))) $w (&sep $w=u $InvN)))
          (W- "因此, 断言成功")
          (G $InvUse (&sep (&= $unit $unit) $InvN)))))
   ((Exercise* #:id "ex-96")
    "考虑以下循环组合子:"
    (MB (Lines
         (: (Rm "loop_comb") $:= $lambda $f $.)
         (Ind 1.5 (split2 $let:k (&:= $l (Ap $new:k (@ $0:n))) $in:k))
         (Ind 1.5 (split2 $let:k (: (Rm "loop") $:= (Ap $fix:k (Rm "loop") $blank) $.)))
         (Ind 4 (split2 $let:k (&:= $x (Deref $l)) $in:k))
         (Ind 4 (split2 $if:k (app $f (Lam $blank (Deref $l)))))
         (Ind 4 (: (split2 $then:k (Assert (&= (Deref $l) $x))) $sc))
         (Ind 6.5 (: (Store $l (&+ $x $1:n)) $sc))
         (Ind 6.5 (Ap (Rm "loop") $unit))
         (Ind 4 (split2 $else:k (Deref $l)))
         (Ind 1.5 (split2 $in:k (Ap (Rm "loop") $unit)))))
    "证明"
    (DTys $empty $empty (Rm "loop_comb") (&-> (@ (&-> (@ (&-> $One $int)) $bool)) $int))
    ". 直觉上, 函数" $f "接收一个用来得到当前迭代器值的闭包, 然后返回是否继续循环."
    (P "在证明过程中, 我们需要给予传递给" $f "的闭包访问位置" $l "的许可. 但与此同时, 为了处理断言, 我们又需要保留"
       $l "处所存储的值不会改变这一知识. 为此, 一种" (Em "同步") "幽灵状态会很有用.")
    (P "令" $X "是一个固定的类型. " (Em "同步") "幽灵状态的幽灵理论有两个元素" (left (&: $x $X)) "和"
       (right (&: $y $X)) ", 它们总是具有相同的值:"
       (Rules $sync:alloc $sync:agree $sync:upd (timeless (left $x)) (timeless (right $x))))
    (P "我们可以用它来构造一个共享引用, 每个人都可以从中读取, 但是只有一方可以修改. 为此, 我们建立不变量:"
       (MB (&:= (_ $I (&cm $gamma $ell)) (∃ $v (&sep (Pt $ell $v) (left $v)))) ".")
       "修改该引用的独占权利通过" (right $v) "的所有权来传达."))
   ((Exercise* #:id "ex-97")
    (B "[你只有一次机会] ") "让我们考虑以下表达式" $e ":"
    (MB (Lines
         (split2 $let:k (&:= $x (Ap $new:k (@ (Num 42)))) $in:k)
         (: $lambda $f $. (Store $x (Num 1337)) $sc)
         (Ind 1.5 (: (Ap $f $unit) $sc))
         (Ind 1.5 (Assert (&= (Deref $x) (Mn "1337"))))))
    "证明" (DTys $empty $empty $e (&-> (@ (&-> $One $One)) $One))
    ". 在证明过程中, 你会遇到一个问题: 为了验证断言, 我们需要知道" $x "指向值" (Mn "1337")
    ". 但是当我们一开始分配包含" $x
    "的不变量时 (我们不能保留完整的所有权, 因为函数类型的证明要求我们放弃非持续的资源), 它会指向一个不同的值! "
    "这里的想法是, 我们有一个两阶段的系统: 在函数调用之前将" (Mn "1337") "写入" $x "之后, " $x "将总是包含"
    (Mn "1337") ", 而在此之前它的值可能与此不同."
    (P "对于这一迁移, 一种新的" (Em "一次性") "幽灵状态会很有帮助, 它允许我们恰好进行一次这样的迁移, "
       "并在此之后得到一份持续的凭证.")
    (P "令" $X "是一个固定的类型. " (Em "一次性") "幽灵状态的幽灵理论有两个构造子" (pending) "和"
       (shot (&: $x $X)) ". 它们服从以下规则:"
       OneShotRules))
   ((Exercise* #:id "ex-98")
    "我们考虑以下生成" (Q "红色") "和" (Q "蓝色")
    "标签的ADT. 它通过增加一个内部计数器来做到这一点, 每次分配一个新标签时该计数器都会递增. "
    "这保证了红色标签和蓝色标签总是不相交的, 而一个对此进行断言的函数刻画了这一点."
    (MB (Defs
         (list (Rm "Twin") $:= (split2 $let:k (&= $c (New $0:n)) $in:k))
         (list $ $ (Rec (list (Rm "mkRed") $:= (: (mkSymF $c) (Mo ",")))
                        (list (Rm "mkBlue") $:= (: (mkSymF $c) (Mo ",")))
                        (list (Rm "check") $:= (: $lambda (Ap $x $y) $. (Assert (&!= $x $y))))))))
    "证明" (Rm "Twin") "在以下类型处是语义上良类型的:"
    (MB (&:= (Rm "TWIN")
             (∃ $alpha (∃ $beta
                          (Rec (list (Rm "mkRed") $: (: $1->a (Mo ",")))
                               (list (Rm "mkBlue") $: (: (&-> $One $beta) (Mo ",")))
                               (list (Rm "check") $: (&-> (&c* $alpha $beta) $One)))))))
    (P "在证明过程中, 你将不得不选取一个不变量 (用以管理计数器的状态) 以及对两个存在量化的类型的解释. "
       "你需要某种将语义类型与这个不变量联系起来的方式. 为此, " (Em "一致映射") "的理论会很有用, 其带有联结词"
       (AGM $M) "和" (AMap $a $b) ". 它本质上对两个类型" $A "和" $B "之间的一个映射进行建模. (在"
       (Rm "TWIN") "的情况下, " (&= $A $NN) "以及由两个元素构成的类型"
       (&= $B (: (Sf "red") $\| (Sf "blue"))) "会很有用.) " (Em "权威") "元素" (AGM $M) "陈述了完整的映射是"
       $M ", 而持续的" (Em "片段") (AMap $a $b) "陈述了" $M "将" $a "映射到" $b ".")
    (P "它满足以下规则:"
       AgMapRules))
   (H3. "资源" #:id "sec-8.1")
   (P "看到不同的幽灵状态联结词 (即" (mono $n) ", " (lb $m) ", " (shot $x) ", " (pending)
      ", 等等) 自然会引出这样的问题: Iris还提供了哪些其他的幽灵状态? Iris并没有内置若干精选的幽灵理论, "
      "而是内置了一种可扩展的机制来引入和使用幽灵状态. 这一机制的核心是幽灵状态联结词" (Own $a $gamma)
      ", 其表达了对于名为" $gamma "的" (Em "资源") $a " (在下面解释) 的所有权. 然后, 通过选取正确种类的资源, "
      "我们可以从这个幽灵状态联结词导出其他形式的幽灵状态 (例如" (mono $n) "和" (lb $m) ").")
   (P "对于单调增长的自然数, 我们仅仅触及了Iris中幽灵状态的皮毛. 为了理解哪些对象" $a
      "有资格作为资源, 以及相应的幽灵理论 (即关于该资源的幽灵状态的规则) 有哪些规则, "
      "思考幽灵状态与我们逻辑的联结词之间的相互作用是富有启发性的:"
      (Rules
       (Rule "ResAlloc" $??? (Vd (BUpd (∃ $gamma (Own $a $gamma)))))
       (Rule "ResSep" $??? (&dashvdash (&sep (Own $a_1 $gamma) (Own $a_2 $gamma)) (Own $a_3 $gamma)))
       (Rule "ResUpd" $??? (Vd (Own $a $gamma) (BUpd (Own $a^ $gamma))))
       (Rule "ResTimeless" $??? (timeless (Own $a $gamma)))
       (Rule "ResPers" (Vd (Own $a $gamma) (Pers (Own $??? $gamma))))
       (Rule "ResValid" (Vd (Own $a $gamma) $???)))
      "什么时候我们可以分配一份新鲜的带有资源" $a "的幽灵状态" $gamma " (见" (RN "ResAlloc")
      ")? 拥有同一幽灵状态" $gamma "的两份资源" $a_1 "和" $a_2 "意味着什么 (见" (RN "ResSep")
      ")? 资源的哪一部分是持续的, 从而可以自由地复制 (见" (RN "ResPers") ")? 拥有一个资源" $a
      "意味着什么 (见" (RN "ResValid") ")? 什么时候我们可以将资源" $a "更新为" $a^ " (见" (RN "ResUpd")
      ")? 什么时候幽灵状态是永恒的 (见" (RN "ResTimeless") ")?")
   (P "当我们引入新种类的资源时, 我们必须回答上述所有问题. 更具体地说, 为了引入一种新的资源, 我们定义一个所谓的"
      (Em "资源代数") (&= $M $RAq) ". 一个资源代数" (&= $M $RAq) "的元素" (&cm $a $b $c $..h) "取自载体类型"
      $A:c ". 载体类型与二元运算" (@ $d*) "一起形成了一个部分交换幺半群, 它支配着分离合取在该代数的资源上的行为. (元层次的) 谓词"
      $V:bar "囊括了拥有一个资源意味着什么" -- "它必须是一个" (Q "有效") "的资源, 即" (&in $a $V:bar) ". 最后, 核"
      (&abs $blank) "将资源映射到它们的可复制部分 (即, " (&abs $a) "是从" $a
      "中剥离所有不可复制的部分得到的). 目前, 幽灵状态将总是" (Em "永恒的") ". (我们将在" (Ref "sec-9")
      "中回到永恒性的问题.)")
   (JHead "幽灵状态规则" (Own $a $gamma))
   (P "具体来说, 我们从一个资源代数" $RAq "得到以下资源规则:"
      (Rules
       (Rule "ResAlloc" (&in $a $V:bar) (Vd (BUpd (∃ $gamma (Own $a $gamma)))))
       (Rule "ResUpd" (&~~> $a $B)
             (Vd (Own $a $gamma) (BUpd (∃ (&in $b $B) (Own $b $gamma)))))
       (Rule "ResPers" (&!= (&abs $a) $bottom) (Vd (Own $a $gamma) (Pers (Own (&abs $a) $gamma))))
       (Rule "ResSep" (&dashvdash (&sep (Own $a $gamma) (Own $b $gamma)) (Own (&d* $a $b) $gamma)))
       (Rule "ResValid" (Vd (Own $a $gamma) (&in $a $V:bar)))
       (Rule "ResTimeless" (timeless (Own $a $gamma))))
      "我们将在讨论完资源代数的完整定义之后, 于下文讨论更新" (&~~> $a $B) " (用于" (RN "ResUpd")
      "之中) 是如何定义的. 资源代数不能是任意的四元组" $RAq ". 它需要服从额外的规则, 以保证逻辑的可靠性.")
   ((Definition* #:id "e-99")
    (B "[资源代数] ") "一个" (Em "资源代数") " (RA) 是一个满足以下条件的四元组"
    (MB (tu0 $A:c
             (&: (@ $d*) (&-> (&c* $A:c $A:c) $A:c))
             (&: $V:bar (&-> $A:c (It "Prop")))
             (&: (&abs (Mo "&minus;")) (&-> $A:c $A?))) ":")
    (MB (Tab #:attr* '((columnspacing "3em"))
             "left right"
             (list (∀ $a $b $c (&= (&d* (@ (&d* $a $b)) $c) (&d* $a (@ (&d* $b $c)))))
                   (RLabel "(ra-assoc)"))
             (list (∀ $a $b (&= (&d* $a $b) (&d* $b $a))) (RLabel "(ra-comm)"))
             (list (∀ $a (&=> (&in (&abs $a) $A:c) (&= (&d* (&abs $a) $a) $a))) (RLabel "(ra-core-id)"))
             (list (∀ $a (&=> (&in (&abs $a) $A:c) (&= (&abs (&abs $a)) (&abs $a)))) (RLabel "(ra-core-idem)"))
             (list (∀ $a $b (&=> (&conj (&in (&abs $a) $A:c) (&incl $a $b))
                                 (&conj (&in (&abs $b) $A:c) (&incl (&abs $a) (&abs $b)))))
                   (RLabel "(ra-core-mono)"))
             (list (∀ $a $b (&=> (&in (&d* $a $b) $V:bar) (&in $a $V:bar))) (RLabel "(ra-valid-op)"))))
    "其中"
    (MB (Tab #:attr* '((columnspacing "3em"))
             "left right"
             (list (split16 (&:= $A? (&uplus $A:c (setE $bottom)))
                            (: (&d* $x $bottom) $:= (&d* $bottom $x) $:= $x)) $)
             (list (&:= (&incl $a $b) (∃ (&in $c $A:c) (&= $b (&d* $a $c)))) (RLabel "(ra-incl)")))))
   (P (RI "有单位元的资源代数") "有时使用" (Em "有单位元的资源代数") "会很有用, 即带有一个单位元"
      (&: $varepsilon $A:c) "的资源代数, 其满足" (&= (&d* $varepsilon $a) $a) ", " (&in $varepsilon $V:bar) "和"
      (&= (&abs $varepsilon) $varepsilon) ".")
   (P (RI "资源更新") "资源代数的各个组成部分精确地刻画了幽灵状态如何与分离合取" (&sep $P $Q) ", 方框模态"
      (Pers $P) "相互作用, 以及拥有一个资源意味着什么. 但是, 什么时候我们可以将一份幽灵状态更新为另一份呢 (即, 什么时候"
      (&~~> $a $B) "成立)? 事实证明, 我们在定义资源代数时并不能任意选择一个更新关系" (&~~> $a $B)
      ". 相反, 资源代数的更新已经由有效性" $V:bar "和二元运算" (@ $d*)
      "的选择所确定. 为了理解个中缘由, 我们必须更仔细地审视有效性.")
   (P "有效性" (&in $a $V:bar) "刻画了成为资源代数的一个" (Em "有效")
      "元素意味着什么. 例如, 之后我们将看到, 在单调增长的自然数的资源代数中, 由" (&sep (mono $n) (lb $m))
      "给出的资源是有效的当且仅当" (&>= $n $m) ", 而由" (&sep (mono $n) (mono (&prime $n)))
      "给出的资源无论" $n "和" (&prime $n) "如何选择都是无效的 (因为" (mono $n) "像" (Pt $ell $v)
      "一样是独占的, 永远只能有一个). Iris在整个证明过程中隐式地维持着有效性: 我们最初选取一个有效的资源 (通过"
      (RN "ResAlloc") "), 我们在更新资源时 (隐式地) 维持有效性 (通过" (RN "ResUpd")
      "), 而对一个资源的所有权蕴涵着它是有效的 (通过" (RN "ResValid") ").")
   (P "因此, 人们可能会认为我们可以将对于资源" $a "的所有权更新为任意其他有效的资源" $a^
      ". 但是, 情况并非如此. 为了理解个中缘由, 我们考虑一个例子. 设我们拥有幽灵状态" (mono (Mn "42"))
      ". 是什么阻止我们将其更新为" (mono $2) ", 也就是说, 是什么阻止我们违反内建于这种幽灵状态之中的单调性? "
      (mono $2) "背后的资源当然是有效的, 所以从" (mono (Mn "42")) "走到" (mono $2)
      "并没有违反有效性. 但是, 如此一来我们就忽略了幽灵状态" (mono (Mn "42"))
      "存在着我们会违反的潜在" (Em "框架") ". 例如, 程序的其他部分可能正依赖于" (lb (Mn "41")) ", 所以最初"
      (&sep (mono (Mn "42")) (lb (Mn "41"))) "会是有效的. 如果我们然后将" (mono (Mn "42")) "更新为" (mono $2)
      ", 那么名为" $gamma "的幽灵状态就突然变得无效了 (因为" (: $2 (Mo "&nge;") (Mn "41")) ").")
   (P "为了补救这一困境, 我们在" (Em "保框更新") (&~~> $a $B) "的定义中考虑任意的框架:")
   ((Definition* #:id "e-100")
    "我们可以进行一次从" (&in $a $A:c) "到" (&sube $B $A:c) "的" (Em "保框更新") ", 记作" (&~~> $a $B)
    ", 如果"
    (MB (∀ (&in $x_f:s $A?)
           (&=> (&in (&d* $a $x_f:s) $V:bar)
                (∃ (&in $b $B) (&in (&d* $b $x_f:s) $V:bar))))
        ".")
    "我们定义" (&:= (&~~> $a $b) (&~~> $a (setE $b))) ".")
   (P "注意, " $x_f:s "可以是" $bottom ", 所以保框更新也可以应用于" (Em "没有") "框架的元素. 这些元素称为"
      (Em "独占资源") ".")
   (H3. "常见的资源代数" #:id "sec-8.2")
   (P "现在, 让我们为资源代数的定义注入生命. 事实证明, 许多读者可能熟悉的交换幺半群都是资源代数, 我们将在下面讨论它们. "
      "就其自身而言, 这些资源代数 (以及我们将会见到的许多其他资源代数) 可能看起来没有用处, 因为它们没有提供有趣的更新"
      (&~~> $a $b) ". 我们很快就会看到, 尽管如此, 它们却是有用的构件, 可以用来得到具有像单调增长的自然数这样有用的幽灵理论的复合资源代数.")
   (H4. "数" #:id "sec-8.2.1")
   (JHead "自然数加法" $NN+)
   (P "幺半群" $NN+ " (读作" (Q "nat plus") ") 形成了一个有单位元的资源代数:"
      (Rules
       (&:= (&d* $m $n) (&+ $m $n))
       (&:= (&in $m $V:bar) $True)
       (&:= (&abs $n) $0)
       (&:= $varepsilon $0)
       (∀ $m $n (&~~> $m $n))
       (&<=> (&incl $m $n) (&<= $m $n)))
      "注意, 我们在这里并没有定义" (&~~> $m $n) "和" (&incl $m $n) ". 它们的刻画可由其他定义得出.")
   (JHead "自然数最大值" $NNmax)
   (P "幺半群" $NNmax " (读作" (Q "nat max") ") 形成了一个有单位元的资源代数:"
      (Rules
       (&:= (&d* $m $n) (appl $max $m $n))
       (&:= (&in $m $V:bar) $True)
       (&:= (&abs $n) $n)
       (&:= $varepsilon $0)
       (∀ $m $n (&~~> $m $n))
       (&<=> (&incl $m $n) (&<= $m $n))))
   (JHead "分数" $frac)
   (P "正如自然数那样, 正有理数上的加法" (tu0 (^ $QQ $plus) $plus)
      "形成了一个资源代数 (没有单位元). 如果我们限制到区间" $01 ", 那么就会得到一个特别有用的资源代数."
      (Rules
       (&:= (&d* $q_1 $q_2) (&+ $q_1 $q_2))
       (&:= (&in $q $V:bar) (&<= $q $1))
       (&:= (&abs $q) $bottom)
       (&=> (: $0 $< $q_2 $<= $q_1) (&~~> $q_1 $q_2))
       (&<=> (&incl $q_1 $q_2) (&< $q_1 $q_2)))
      "分数没有核 (即" (&= (&abs $q) $bottom) "), 因为正有理数上的加法从来都不是幂等的, 类似地, 它们也没有单位元.")
   ((Exercise* #:id "ex-99")
    "证明" (tu0 $ZZ $plus) "和" (tu0 $NN $min) "是资源代数. 推导关于更新和包含的性质. 它们有单位元吗?")
   (H4. "自由资源代数" #:id "sec-8.2.2")
   (P "接下来, 我们将讨论一些读者很可能还不熟悉的资源代数. 我们可以用它们来为任意的类型" $X
      "配备一个资源代数结构. 就其自身而言, 它们乍看之下可能有些奇怪, 但是之后它们会变得非常有用.")
   (JHead "独占资源代数" (Ex $X))
   (P "第一个资源代数是" (Em "独占资源代数") ". 独占资源代数的载体类型是"
      (&:= (Ex $X) (split2 (ex (&: $x $X)) $\| $inval)) ". 它由独占元素" (ex (&: $x $X)) "和一个无效元素" $inval
      "构成. 它的运算相当简单:"
      (Rules
       (&:= (&d* $a $b) $inval)
       (&:= (&in $a $V:bar) (&!= $a $inval))
       (&:= (&abs $a) $bottom)
       (∀ $x $y (&~~> (ex (&: $x $X)) (ex (&: $y $X))))
       (&<=> (&incl $a $b) (&= $b $inval)))
      "独占资源代数没有单位元.")
   (P "顾名思义, 独占资源代数保证了永远只能有一个资源" (ex (&: $x $X))
      ", 这给予了我们自由更新它的权利 (而不会违反程序的其他部分对于当前幽灵状态的假设). 因此, 这个资源代数类似于指向断言"
      (Pt $ell $v) ", 因为它传达了独占的所有权.")
   (P "我们说一个RA " $A "的元素" $a "是" (Em "独占的") ", 如果对于任意的" $b "有"
      (&!in (@ (&d* $a $b)) $V:bar) " (即, " $a "没有框架). 例如, 独占代数" (Ex $X) "的所有元素都是独占的.")
   ((Exercise* #:id "ex-100")
    "证明一个独占元素" $a "可以更新为任何其他的有效元素: 只要" (&in $b $V:bar) ", 就有" (&~~> $a $b) ".")
   (JHead "一致资源代数" (Ag $X))
   (P (Em "一致代数") "的载体类型是" $X "中元素的有限非空集合:"
      (Rules
       (&:= (Ag $X) (setI (&in $A (app (^ $P:script (Rm "fin")) $X)) (: $A (Mtext "&nbsp;非空"))))
       (&:= (ag $x) (setE $x)))
      "该资源代数的元素上的运算由以下给出:"
      (Rules
       (&:= (&d* $A $B) (&cup $A $B))
       (&:= (&in $A $V:bar) (∃ (&: $x $X) (&= $A (setE $x))))
       (&:= (&abs $A) $A)
       (&<=> (&~~> (ag (&: $x $X)) (ag (&: $y $X))) (&= $x $y))
       (&<=> (&incl $A $B) (&sube $A $B))))
   (P "一致资源代数在某种意义上与独占资源代数相反: 它的元素可以自由地复制, 但作为交换, 我们永远不能更新它们, 正如以下导出性质所示."
      (Rules
       (&= (&d* (ag $x) (ag $x)) (ag $x))
       (&<=> (&in (&d* (ag $x) (ag $y)) $V:bar) (&= $x $y))
       (&<=> (&incl (ag $x) (ag $y)) (&= $x $y)))
      "在这种意义上, 一致资源代数与不变量" (Inv $P $N:ns)
      "相似, 因为它们可以自由地复制, 但没有人能够改变不变量" $P
      "的陈述. {译注: 本句中的" (Q "一致资源代数") "原文只写作" (Q "资源代数") ".}")
   (H4. "权威资源代数" #:id "sec-8.2.3")
   (P "现在让我们转向Iris中使用最为广泛的资源代数之一: " (Em "权威资源代数") (Auth $M)
      ". 这个资源代数的想法是, 对于一个有单位元的资源代数" $M ", 资源代数" (Auth $M) "的元素要么是权威元素" (auth $a)
      ", 要么是片段" (frag $b) ". 这两种元素之间的关系是, 在任意给定的时刻, 所有的片段" (frag $b) "都" (Em "包含")
      "在权威元素" (auth $a) "之中 (即" (&incl $b $a) "). 此外, 只有当权威元素" (auth $a)
      "的相应部分也被更新时, 片段" (frag $b) "才能被更新.")
   (JHead "权威资源代数" (Auth $M))
   (P "载体类型, 其元素, 以及其运算由以下给出:"
      (Rules
       (&:= (Auth $M) (&c* (^ (Ex $M) $?) $M))
       (&:= (auth $a) (tu0 (ex $a) $eps_M))
       (&:= (frag $b) (tu0 $bottom $b))
       (&:= (&d* (tu0 $x $a) (tu0 $y $b)) (tu0 (&d* $x $y) (&d* $a $b)))
       (&:= $V:bar (&cup (setI (tu0 $bottom $b) (&in $b (V_ $M)))
                         (setI (tu0 (ex $a) $b) (&conj (&inclM $b $a) (&in $a (V_ $M))))))
       (&:= $varepsilon (tu0 $bottom $eps_M))
       (&:= (&abs (tu0 $x $a)) (tu0 $bottom (&abs $a))))
      (Auth $M) "的定义可以说多少有些神秘. 但是, 它确实允许我们推导出以下一系列有用的性质:")
   (Center (Em "片段规则"))
   (Rules
    (&= (frag (@ (&d* $a $b))) (&d* (frag $a) (frag $b)))
    (&= (&abs (frag $a)) (frag (&abs $a)))
    (&<=> (&in (frag $a) $V:bar) (&in $a (V_ $M)))
    (&= (frag $eps_M) $varepsilon)
    (&<=> (&incl (frag $a) (frag $b)) (&incl $a $b)))
   (Center (Em "权威元素规则"))
   (Rules
    (&<=> (&in (auth $a) $V:bar) (&in $a (V_ $M)))
    (&<=> (&in (&d* (auth $a) (auth $b)) $V:bar) $False))
   (Center (Em "交互规则"))
   (Rules
    (&<=> (&in (&d* (auth $a) (frag $b)) $V:bar) (&conj (&inclM $b $a) (&in $a (V_ $M))))
    (&=> (&~~>L (tu0 $a $b) (tu0 $a^ $b^))
         (&~~> (&d* (auth $a) (frag $b)) (&d* (auth $a^) (frag $b^)))))
   (P "片段规则表明, 资源代数" $M "通过片段注入" (frag $b) "以一种合理的方式 (即保持原代数的所有性质) 嵌入到资源代数"
      (Auth $M) "之中. 权威元素" (auth $a) "的规则表明, 权威元素注入将" $M
      "的元素作为独占元素嵌入 (即, 永远不可能有两个权威元素). 交互规则是最有趣的规则. "
      "第一条规则是说, 正如上面所解释的那样, 每个片段都必须包含在权威元素之中. "
      "第二条规则陈述了可以同时更新一个片段和权威元素的条件, 即所谓的" (Em "局部更新") ".")
   (JHead "局部更新" (&~~>L (tu0 $a $b) (tu0 $a^ $b^)))
   (P "只要我们能够证明一个" (Em "局部更新") ", 就可以更新一个片段以及权威元素中它的相应部分:"
      (MB (&:= (&~~>L (tu0 $a $b) (tu0 $a^ $b^))
               (∀ (&in $x (^ $M $?))
                  (&=> (&conj (&in $a (V_ $M)) (&= $a (&d* $b $x)))
                       (&conj (&in $a^ (V_ $M)) (&= $a^ (&d* $b^ $x))))))
          "."))
   ((Exercise* #:id "ex-101")
    "从定义出发, 证明如果" (&~~>L (tu0 $a $b) (tu0 $a^ $b^)) ", 那么"
    (&~~> (&d* (auth $a) (frag $b)) (&d* (auth $a^) (frag $b^))) ". 然后推导以下性质:"
    (Abc
     (Li "如果" (&~~>L (tu0 $a $varepsilon) (tu0 $a^ $b)) ", 那么" (&~~> (auth $a) (&d* (auth $a^) (frag $b))) ".")
     (Li "如果" (&~~>L (tu0 $a $varepsilon) (tu0 $a^ $b)) ", 那么" (&~~> (auth $a) (auth $a^)) ".")
     (Li "如果" (&~~>L (tu0 $a $b) (tu0 $a^ $varepsilon)) ", 那么" (&~~> (&d* (auth $a) (frag $b)) (auth $a^)) ".")))
   (P "注意到, 普通的更新" (&~~> $a $B) "只涉及有效性, (因而) 对于我们所见过的某些资源代数是没有用处的, "
      "而局部更新还施加了不涉及有效性的要求 (即关于元素的复合的要求). 因此, 对于我们已经讨论过的资源代数, "
      "我们得到了一些有趣的局部更新规则:"
      (Rules
       (: (Rule #f (&= (&+ $n (&prime $m)) (&+ (&prime $n) $m))
                (&~~>L (tu0 $n $m) (tu0 (&prime $n) (&prime $m)))) $NN+)
       (: (Rule #f (&<= $n $k) (&~~>L (tu0 $n $m) (tu0 $k $k))) $NNmax)))
   (P (RI "单调增长的自然数") "现在我们已经凑齐了所有的拼图, 可以从我们的资源代数组合子来定义单调增长的自然数的幽灵理论了. "
      "我们将使用的资源代数是" (Auth (: $NN (Mo ",") $max)) ". 我们定义:"
      (Rules
       (&:= (mono $n) (&sep (Own (auth $n) $gamma) (Own (frag $n) $gamma)))
       (&:= (lb $n) (Own (frag $n) $gamma)))
      "手头有了这一定义, 我们就可以重新审视单调增长的自然数的幽灵理论的性质. 我们证明:")
   ((Lemma* #:id "e-101")
    (Rules
     (Rule "UseBound" (Vd (&sep (mono $n) (lb $m)) (&>= $n $m)))
     (Rule "BoundPers" (Vd (lb $n) (Pers (lb $n))))))
   ((proof)
    (RN "UseBound") ". 注意到"
    (Vd (&sep (mono $n) (lb $m)) (Own (&d* (auth $n) (frag $n) (frag $m)) $gamma)) ". 因此"
    (&in (&d* (auth $n) (frag $n) (frag $m)) $V:bar) ", 从而" (&in (&d* (auth $n) (frag $m)) $V:bar)
    ". 根据权威资源代数的有效性的定义, 我们得到" (&incl $m $n) "和" (&in $n $V:bar)
    ". {译注: 原文此处写作" (&in $m $V:bar) ", 应为笔误.} 因此, 既然在资源代数" $NNmax "中"
    (&<=> (&incl $m $n) (&<= $m $n)) ", 我们得到" (&<= $m $n) "."
    (P (RN "BoundPers") ". 注意到根据权威资源代数和" $NNmax "资源代数中核的定义, 有"
       (&= (&abs (frag $n)) (frag (&abs $n)) (frag $n)) "."))
   ((Exercise* #:id "ex-102")
    "证明单调增长的自然数的幽灵理论的其余引理:"
    (Rules
     (Rule "MakeBound" (Vd (mono $n) (&sep (mono $n) (lb $n))))
     (Rule "IncreaseVal" (Vd (mono $n) (BUpd (mono $n+1))))
     (Rule "NewMono" (TrueV (BUpd (∃ $gamma (mono $n)))))
     (Rule "MonoTimeless" (timeless (mono $n)))
     (Rule "BoundTimeless" (timeless (lb $n)))))
   (H4. "常见的类型构造子" #:id "sec-8.2.4")
   (P "我们转向一些常见的类型构造子: option, 和, 积, 以及 (有限) 函数, 并展示如何用它们来定义有趣的资源代数.")
   (JHead "Option" (Option $M))
   (P "我们以这样一种方式定义option资源代数, 使得其用一个新的单位元来扩展资源代数" $M "."
      (MB (Defs
           (list (&d* $None $o) $:= $o)
           (list (&d* $o $None) $:= $o)
           (list (&d* (Some $a) (Some $b)) $:= (Some (&d* $a $b)))
           (list (&in $None $V:bar) $:= $True)
           (list (&in (Some $a) $V:bar) $:= (&in $a (V_ $M)))
           (list (&abs $None) $:= $None)
           (list (&abs (Some $a)) $:= (Some (&abs $a)))
           (list $varepsilon $:= $None)))
      "我们推导出关于该资源代数的一些性质:"
      (Rules
       (&<=> (&incl $None $o) $True)
       (&<=> (&incl (Some $a) $o)
             (∃ $b (&conj (&= $o (Some $b)) (@ (&disj (&incl $a $b) (&= $a $b))))))))
   ((Exercise* #:id "ex-103")
    "当我们用一个额外的单位元来扩展一个" (Em "有单位元的") "资源代数时会发生什么? 所得到的资源代数有"
    (Em "两个") "单位元吗?")
   (JHead "和" (&+inv $M_1 $M_2))
   (P "用" (Em "和") "资源代数, 我们可以表达两个资源代数" $M_1 "和" $M_2
      "的一种析取形式. 它的元素可以来自第一个或第二个资源代数 (或者是一个无效元素):"
      (MB (&:= (&+inv $M_1 $M_2)
               (Alt (inj $1 (&: $a_1 $M_1)) (inj $2 (&: $a_2 $M_2)) $inval)) ".")
      "其运算由以下给出:"
      (MB (Defs
           (list (&d* (inj $i $a_i) (inj $i $b_i)) $:= (inj $i (: $a_i (_ $d* $M_i) $b_i)))
           (list (&d* $x $y) $:= $inval (Side "否则"))
           (list $V:bar $:= (&cup (setI (inj $1 $a_1) (&in $a_1 (V_ $M_1)))
                                  (setI (inj $2 $a_2) (&in $a_2 (V_ $M_2)))))
           (list (&abs (inj $i $a_i)) $:= (inj $i (&abs $a_i)))
           (list (&incl (inj $i $a_i) (inj $i $b_i)) $<=> (&inclM $a_i $b_i $M_i))))
      "对于这个资源代数, 我们得到三条有趣的更新规则:"
      (Rules
       (Rule "UpdInj" (&~~> $a_i $B_i) (&~~> (inj $i $a_i) (setI (inj $i $b_i) (&in $b_i $B_i))))
       (Rule "UpdFlipLR" (excl $M_1 $a_1) (&in $a_2 (V_ $M_2)) (&~~> (inj $1 $a_1) (inj $2 $a_2)))
       (Rule "UpdFlipRL" (excl $M_2 $a_2) (&in $a_1 (V_ $M_1)) (&~~> (inj $2 $a_2) (inj $1 $a_1))))
      "其中" (&:= (excl #f $a) (∀ $b (&!in (@ (&d* $a $b)) $V:bar))) "意味着" $a
      "是独占的. 也就是说, 不可能有任何潜在的框架, 因此翻转析取的两边是可靠的. 独占代数有独占元素 (即"
      (excl #f (ex (&: $x $X))) "), 从独占代数导出的各种代数也是如此. 如果一个资源代数有单位元, "
      "那么就没有有趣的独占元素 (即没有有效的独占元素).")
   ((Exercise* #:id "ex-104")
    (B "[积与函数] ") "积和函数的资源代数是直接的逐点提升. 定义它们, 并证明它们形成资源代数. "
    "什么时候它们有单位元? 什么时候它们的元素是独占的?")
   (JHead "有限函数" (&fin $K $M))
   (P "对于一个可数无限集" $K "和一个资源代数" $M ", 有限函数的资源代数" (&fin $K $M) "将" $M
      "的资源代数结构提升到有限映射. 例如, 这一资源代数被用来得到堆的幽灵状态版本. 该资源代数上的运算由以下给出:"
      (MB (Defs
           (list (&d* $h_1 $h_2) $:= (MapC (Pt $k $a) (&in (Pt $k $a) $h_1) (&!in $k (Dom $h_2))))
           (list $ $ (: $cup (MapC (Pt $k $a) (&in (Pt $k $a) $h_2) (&!in $k (Dom $h_1)))))
           (list $ $ (: $cup (MapC (Pt $k (&d* $a $b)) (&in (Pt $k $a) $h_1) (&in (Pt $k $b) $h_2))))
           (list (&in $h $V:bar) $:= (∀ (&in $k (Dom $h)) (&in (app $h $k) (V_ $M))))
           (list (&abs $h) $:= (MapC (Pt $k (&abs $a)) (&in (Pt $k $a) $h) (&!= (&abs $a) $bottom)))
           (list $varepsilon $:= $empty)))
      "我们推导出:"
      (MB (&<=> (&incl $h_1 $h_2)
                (∀ (&in $k (Dom $h_1))
                   (&conj (&in $k (Dom $h_2))
                          (@ (&disj (&= (app $h_1 $k) (app $h_2 $k))
                                    (&incl (app $h_1 $k) (app $h_2 $k))))))))
      (Rules
       (Rule "Alloc" $infinite (&in $a $V:bar)
             (&~~> $empty (setI (bra0 (Pt $k $a)) (&in $k $G))))
       (Rule "Update" (&~~> $a $B)
             (&~~> (Upd $h $k $a) (setI (Upd $h $k $b) (&in $b $B))))))
   (P "注意, 更新规则" (RN "Alloc") "是第一条真正利用了保框更新" (&~~> $a $B) "是从资源代数的一个元素" $a
      "到资源代数的" (Em "一个元素的集合") $B "这一事实的规则. 我们需要一个元素的集合, 因为不存在单独一个键" $k
      "使得" (&~~> $empty (bra0 (Pt $k $a))) ", 毕竟" $k
      "总是可能被用作框架的一部分. 换言之, 既然更新需要保持框架, 选取特定的键就是不可能的, "
      "因为我们无法保证它们还没有被某个框架选取. 但是, 我们可以选取一个元素的集合. 对于每个潜在的框架, 既然该框架是一个"
      (Em "有限") "映射, 那么在" (Em "无限") "集" $G "中就存在某个新鲜的键" $k "不包含于该框架的定义域之中.")
   ((Exercise* #:id "ex-105")
    "使用" (RN "Alloc") "证明:"
    (Rules
     (Rule "Extend" $infinite (&in $a $V:bar)
           (&~~> $h (setI (Upd $h $k $a) (&in $k $G))))))
   (H3. "例子" #:id "sec-8.3")
   (P "现在让我们转向若干例子, 它们展示了我们可以从我们的资源代数导出的有用的幽灵理论.")
   (P (RI "同步幽灵状态") "回忆一下同步幽灵状态的幽灵理论:"
      (Rules $sync:alloc $sync:agree $sync:upd)
      "我们可以从资源代数" (&:= (Sf "Sync") (Auth (Option (Ex $X)))) "导出它.")
   ((Exercise* #:id "ex-106")
    "验证资源代数" (Sf "Sync") "取" (&:= (left $x) (Own (auth (Some (ex $x))) $gamma)) "和"
    (&:= (right $x) (Own (frag (Some (ex $x))) $gamma)) "的确产生了所期望的幽灵理论.")
   (P (RI "带有分数的幽灵变量") "上面所展示的同步幽灵状态可以加以推广: 如果我们不只是想要有两个需要一致的部分"
      (left $x) "和" (right $x) ", 而是想要更多呢? 我们可以使用分数来实现这一点. 具体来说, 考虑以下幽灵理论:"
      (Rules
       (TrueV (BUpd (∃ $gamma (GV $1 $x))))
       (Vd (&sep (GV $q $x) (GV (&prime $q) $y)) (&sep (&= $x $y) (&<= (&+ $q (&prime $q)) $1)))
       (&dashvdash (&sep (GV $q $x) (GV (&prime $q) $x)) (GV (&+ $q (&prime $q)) $x))
       (Vd (GV $1 $x) (BUpd (GV $1 $y))))
      "我们可以用资源代数" (&:= (Sf "GVar") (&c* $frac (Ag $X))) "导出它.")
   (P "我们定义" (&:= (GV $q $x) (Own (tu0 $q (ag $x)) $gamma)) ". 注意, 证明更新规则所需要的更新"
      (&~~> (tu0 $1 (ag $x)) (tu0 $1 (ag $y))) "依赖于这样的事实: 分数" $1 "排除了任何非平凡的框架.")
   ((Exercise* #:id "ex-107")
    "验证资源代数" (Sf "GVar") "的确产生了所期望的带有分数的幽灵变量的幽灵理论.")
   (P (RI "一次性") "再次考虑一次性幽灵理论:"
      OneShotRules
      "我们可以从资源代数" (&:= (Sf "OneShot") (&+inv (Ex $One) (Ag $X))) "导出它.")
   ((Exercise* #:id "ex-108")
    "验证资源代数" (Sf "OneShot") "取" (&:= (pending) (Own (inj $1 (: (Sf "ex") $af $unit)) $gamma)) "和"
    (&:= (shot $x) (Own (inj $2 (ag $x)) $gamma)) "的确产生了所期望的幽灵理论.")
   (P (RI "一致映射") "回忆一下一致映射理论:"
      AgMapRules
      "它可以用资源代数" (&:= (Sf "AgMap") (Auth (&fin $A (Ag $B)))) "导出.")
   ((Exercise* #:id "ex-109")
    "验证资源代数" (Sf "AgMap") "取"
    (&:= (AGM $M) (Own (auth (MapC (Pt $k (ag $v)) (&in (@ (Pt $k $v)) $M))) $gamma)) "和"
    (&:= (AMap $k $a) (Own (frag (bra0 (Pt $k (ag $a)))) $gamma)) "的确产生了所期望的幽灵理论.")
   (P (RI "可更新映射") "我们考虑一致映射理论的一个修改, 其允许在拥有一个片段的所有权时对映射进行更新. "
      "本质上, 用这个代数我们可以对指向联结词进行建模."
      (Rules
       (TrueV (BUpd (∃ $gamma (EGM $empty))))
       (Vd (&sep (EMap $k $a) (EMap $k $b)) $False)
       (Vd (&sep (EGM $M) (EMap $k $a)) (: $upd (&sep (EGM (Upd $M $k $b)) (EMap $k $b))))
       (Rule #f (&= (Look $M $k) $bottom)
             (Vd (EGM $M) (: $upd (&sep (EGM (Upd $M $k $a)) (EMap $k $a)))))
       (Vd (&sep (EGM $M) (EMap $k $a)) (&= (Look $M $k) $a))
       (timeless (EMap $k $a))
       (timeless (EGM $M)))
      "它可以用资源代数" (&:= (Sf "ExMap") (Auth (&fin $A (Ex $B)))) "导出.")
   ((Exercise* #:id "ex-110")
    "验证资源代数" (Sf "ExMap") "取"
    (&:= (EGM $M) (Own (auth (MapC (Pt $k (ex $v)) (&in (@ (Pt $k $v)) $M))) $gamma)) "和"
    (&:= (EMap $k $a) (Own (frag (bra0 (Pt $k (ex $a)))) $gamma))
    "的确产生了所期望的幽灵理论. {译注: 原文后一式右侧写作" (ex $v) ", 应为笔误.}")
   ((Exercise* #:id "ex-111")
    "当我们将资源代数" (Sf "AgMap") "修改为"
    (&:= (Sf "GhostMap") (Auth (&fin $A (: $frac $c* (Ag $B))))) "时, 我们会得到什么样的幽灵理论? 这个理论与"
    (Sf "ExMap") "的理论有何关系?"
    (P (B "挑战:") " 你能想出一种修改过的分数概念, 使你得到一个统领一切的映射代数吗? 即, 一个允许你将"
       (Sf "ExMap") ", " (Sf "AgMap") "和" (Sf "GhostMap")
       "的幽灵理论的推理原理结合起来的代数. (思考一下与分数的积对于一致RA所产生的影响.)"))
   (H3. "高级幽灵状态" #:id "sec-8.4")
   (P "下面我们将讨论幽灵状态和不变量的一个更为高级的应用. 具体来说, 我们将使用它们在我们现有的程序逻辑之上构建一个"
      (Em "二元逻辑关系") ". 我们将定义一个二元逻辑关系" (LRef Δ Γ $e_i $e_s $A) ", 它可以用来证明上下文精化"
      (CRef Δ Γ $e_i $e_s $A) "."
      (MB (Defs
           (list (CRef Δ Γ $e_i $e_s $A) $:=
                 (: $forall (&cm (&: $C (&~> $CtxC $Ctx0)) $h $h^) $.))
           (list $ $ (Ind 1 (&=> (&down (Conf $e_i:C $h) (Conf $unit $h^))
                                 (∃ $h^^ (&down (Conf $e_s:C $h) (Conf $unit $h^^))))))))
      "上下文精化保证了表达式" $e_i "的行为包含于表达式" $e_s "的行为之中. 例如, 可以将" $e_s
      "想成是一个规约程序, 而将" $e_i "想成是实现. 于是, 上下文精化保证了实现 (在任何潜在的上下文中) "
      "都不会有比规约所允许的更多的行为.")
   (P "我们在这里再次使用了 (带类型的) 程序上下文" $C
      ". 在这种情况下, 我们用它们来表达一个潜在的程序的能力, 在这个程序中我们可以将规约表达式" $e_s "替换为实现表达式" $e_i
      ". (在这里我们可以使用单位类型" $One
      ", 因为如果实现返回一个不同的结果, 我们通常可以构造出一个上下文来区分它们. "
      "既然我们的语言有着用于发散程序的各种构造, 那么返回单位值就足够了.) "
      "{译注: 原文此处似乎有缺漏, 句子在" (Q "we can usually construct a context") "之后中断, "
      (Q "来区分它们") "为译者根据上下文所补.}")
   ((Exercise* #:id "ex-112")
    "在类型" (&-> $NN $NN) "处, 函数" (Lam $x (&+ $x $1:n)) "并不在上下文意义上精化函数" (Lam $x (&- $x $1:n))
    ". 通过给出一个能够进行区分的上下文来证明这一点.")
   (H4. "一个二元逻辑关系" #:id "sec-8.4.1")
   (P "为了简化上下文精化的证明, 我们建立一个逻辑关系" -- "这次是在Iris之中. 该逻辑关系的大部分情况都是"
      (Ref "sec-7") "中一元逻辑关系的直接推广:"
      (MB (Defs
           (list (VVd $alpha) $:= (app $delta $alpha))
           (list (VVd $One) $:= (setE (tu0 $unit $unit)))
           (list (VVd $int) $:= (setI (tu0 $n:n $n:n) (&in $n $ZZ)))
           (list (VVd $bool) $:= (setI (tu0 (Num $b) (Num $b)) (&in $b $BB)))
           (list (VVd $A->B) $:=
                 (setI (tu0 $v $v^)
                       (Pers (@ (∀ $w $w^ (&wand (&in (tu0 $w $w^) (VVd $A))
                                                  (&in (tu0 (Ap $v $w) (Ap $v^ $w^)) $EB)))))))
           (list (VVd (∀ $alpha $A)) $:=
                 (setI $vw (Pers (@ (∀ $tau (&in (tu0 (TAp $v) (TAp $w)) (: (EE $A) $da:tau)))))))
           (list (VVd (∃ $alpha $A)) $:=
                 (setI (tu0 (Pack $v) (Pack $w)) (∃ $tau (&in $vw (: (VV $A) $da:tau)))))
           (list (VVd (Mu $alpha $A)) $:=
                 (Mu $tau (setI (tu0 (Roll $v) (Roll $w)) (Later (&in $vw (: (VV $A) $da:tau))))))
           (list (VVd (RefT $A)) $:=
                 (bigset (tu0 $ell $r)
                         (Inv (∃ $v $w (&sep (Pt $ell $v) (PtS $r $w) (&in $vw (VVd $A)))) $N:ns)))
           (list (EEd $A) $:= (setI (tu0 $e $e^) (Sim $e $e^ $v $w (&in $vw (VVd $A)))))
           (list (GGd Γ) $:=
                 (bigset (tu0 $gamma $gamma^)
                         (: (__ (Mo "&#8727;" #:attr* '((mathsize "200%"))) (&= (Look Γ $x) $A))
                            (&in (tu0 (ap $gamma $x) (ap $gamma^ $x)) (VVd $A)))))))
      "最后, 我们定义:"
      (MB (&:= (LRef Δ Γ $e_i $e_s $A)
               (∀ $delta $gamma
                  (Vd (&sep $RInv (&in $gg (GGd Γ)))
                      (&in (tu0 (gi $e_i) (gs $e_s)) (EEd $A))))))
      "其中" $RInv "是一个我们很快就会讨论的不变量 (在" (Ref "sec-8.4.3") "中).")
   (JHead "二元模拟" (SimQ $e $e^))
   (P "现在有趣的问题当然是:")
   (Center (Q "二元模拟" (SimQ $e $e^) "是如何定义的?"))
   (P "在这里, 我们第一次能够真正看到Iris的幽灵状态的威力. 二元模拟 (以及由此延伸的逻辑关系) 定义于Iris的程序逻辑之上, 只是使用了"
      (Em "不变量") "和" (Em "幽灵状态") "的一种巧妙组合 " (Cites 12 4) ":"
      (MB (&:= (SimQ $e $e^) (∀ $K (&wand (Spec (Plug $K $e^)) (WpS $e $K)))) "."))
   (P "让我们首先聚焦于新的联结词来讨论这一定义. 联结词" (Spec $e) " (用于二元模拟之中) 和" (PtS $ell $v)
      " (用于逻辑关系的引用情况之中) 是两种新形式的幽灵状态. 它们被用来将规约程序转变为幽灵状态"
      -- "如果你愿意的话, 也可以说是转变为一个" (Em (Q "幽灵程序")) ". 联结词" (Spec $e)
      "表达了幽灵程序中的表达式当前是" $e ". 联结词" (PtS $ell $v) "表达了幽灵程序中的堆当前在位置" $ell "处存储着值" $v
      ". 我们很快就会讨论该幽灵理论 (及其实现) 的确切细节. 目前, 只需理解如果我们拥有幽灵表达式" (Spec $e)
      "以及一些幽灵堆片段, 那么我们就可以通过更新我们的幽灵状态来让规约程序" (Q "走一步") ". 例如, 如果我们拥有"
      (Spec (Ap (@ (Lam $x $x)) (Num 42))) ", 那么我们可以将源程序更新为" (Spec (Num 42)) ". 类似地, 如果我们拥有"
      (Spec (Deref $ell)) "和" (PtS $ell (Num 42)) ", 那么我们可以将源程序更新为" (Spec (Num 42))
      ", 同时保留我们对" (PtS $ell (Num 42)) "的所有权.")
   (P "配备了用来对于我们的规约程序 (即幽灵程序) 进行推理的联结词, 现在让我们转向二元模拟" (SimQ $e $e^)
      "的定义. 和一元关系的情况一样, 我们需要证明一个最弱前条件" -- "这次是我们的实现" $e
      "的最弱前条件. 这里新的地方在于, 我们" (Em "可以假定") "规约程序是 (处于某个求值上下文" $K "之中的) " $e^
      ". 然后, 我们必须确保到我们执行完" $e "的时候, 我们已经将幽灵程序执行到了一个" $e^ "变成了某个值" $w
      "的状态 (仍处于求值上下文" $K "之中). 最后, " $e "和" $e^ "的结果值需要由" $Q
      "联系起来, 这样我们就可以确保它们是, 例如, 相同的整数.")
   (P "为了让我们自己更加熟悉二元模拟的定义, 我们证明两条我们已经在其他逻辑关系那里遇到过的引理 (形式略有修改):")
   ((Lemma* #:id "e-102")
    (B "[值包含] ") (Vd $Qvw (SimQ $v $w)) ".")
   ((proof)
    (Outline
     $G1
     (G- $Qvw (SimQ $v $w))
     (G (&sep $Qvw (Spec (Plug $K $w))) (WpS $v $K))
     (N "而这由" (RN "Value") "得出.")))
   (let ()
     (define $post (SimQ (Plug $K_1 $v_1) (Plug $K_2 $v_2)))
     (define $prem (Sim $e_1 $e_2 $v_1 $v_2 $post))
     (define $KK2 (Plug $K $K_2))
     ((Lemma* #:id "e-103")
      (B "[绑定] ")
      (MB (Vd $prem (SimQ (Plug $K_1 $e_1) (Plug $K_2 $e_2))) ".")))
   (let ()
     (define $post (SimQ (Plug $K_1 $v_1) (Plug $K_2 $v_2)))
     (define $prem (Sim $e_1 $e_2 $v_1 $v_2 $post))
     (define $KK2 (Plug $K $K_2))
     (define $mid (∃ $v_2 (&sep (Spec (Plug $KK2 $v_2)) $post)))
     ((proof)
      (Outline
       $G1
       (G- $prem (SimQ (Plug $K_1 $e_1) (Plug $K_2 $e_2)))
       (W $prem)
       (W (Spec (Plug $K (Plug $K_2 $e_2))))
       (R- (WpS (Plug $K_1 $e_1) $K))
       (N "既然" (&= (Plug $K (Plug $K_2 $e_2)) (Plug $KK2 $e_2)) ", 我们可以实例化前提.")
       (W (Wp $e_1 $v_1 $mid))
       (R- (WpS (Plug $K_1 $e_1) $K))
       (N "根据" (RN "WpBind"))
       (W $mid)
       (R- (WpS (Plug $K_1 $v_1) $K))
       (N "既然" (&= (Plug $KK2 $v_2) (Plug $K (Plug $K_2 $v_2))) ", 我们可以实例化二元模拟.")
       (W (WpS (Plug $K_1 $v_1) $K))
       (R (WpS (Plug $K_1 $v_1) $K)))
      "{译注: 原文第三个证明状态的上下文写作" (: $wp (Mspace #:attr* '((width "0.3em"))) $e_2) ", 应为笔误.}"))
   (P (RI "幽灵理论") "现在让我们转向幽灵理论. 与我们先前讨论过的幽灵理论相比, 这个幽灵理论有某种特别之处. 其幽灵更新规则"
      (Em "只在存在一个不变量" $RInv "的情况下成立") ". 我们将在" (Ref "sec-8.4.3") "中讨论需要选取哪个命题" $R:c
      "才能使该幽灵理论奏效. 目前, 读者可以将不变量" $RInv "想成是这样一块拼图: 它将幽灵程序联结词" (Spec $e) "和"
      (PtS $ell $v) "与 (规约的) 实际的程序执行联系在一起, 使得对于幽灵状态的更新对应于实际的计算步骤. 我们得到以下幽灵理论:"
      (let ((NE (&sube $N_R $E:mask)))
        (Rules
         (Rule "SourcePure" (&->pure $e $e^) NE
               (Vd (&sep $RInv (Spec $e)) (FUpd1 $E:mask (Spec $e^))))
         (Rule "SourceAlloc" NE
               (Vd (&sep $RInv (Spec (Plug $K (Ap $new:k (@ $v)))))
                   (FUpd1 $E:mask (∃ $ell (&sep (Spec (Plug $K $ell)) (PtS $ell $v))))))
         (Rule "SourceLoad" NE
               (Vd (&sep $RInv (Spec (Plug $K (Deref $ell))) (PtS $ell $v))
                   (FUpd1 $E:mask (&sep (Spec (Plug $K $v)) (PtS $ell $v)))))
         (Rule "SourceStore" NE
               (Vd (&sep $RInv (Spec (Plug $K (Store $ell $v))) (PtS $ell $w))
                   (FUpd1 $E:mask (&sep (Spec (Plug $K $unit)) (PtS $ell $v))))))))
   (P "除了不变量" $RInv ", 这个幽灵理论还有另一个奇特之处. 更新模态带有一个掩码" $E:mask
      ". 使用这个掩码的原因相当简单: 为了与不变量" $RInv "进行交互, 我们需要能够" (Em "打开它")
      ". 用我们到目前为止所讨论的更新" (BUpd $P) ", 打开不变量是不可能的" --
      "我们只能用它们来更新我们的幽灵状态. 为了在更新我们的幽灵状态时还能够与不变量进行交互, Iris提供了一种额外的更新模态"
      -- (Em "花式更新") ".")
   (H4. "花式更新" #:id "sec-8.4.2")
   (P "一般而言, 花式更新的形式为" (FUpd $E:mask_1 $E:mask_2 $P) ". 我们已经见过的更新 (即" (FUpd1 $E:mask $P)
      ") 是一种导出形式" (&:= (FUpd1 $E:mask $P) (FUpd $E:mask $E:mask $P)) ". 花式更新"
      (FUpd $E:mask_1 $E:mask_2 $P) "的想法是, 在更新幽灵状态并且从当前掩码" $E:mask_1 "走到掩码" $E:mask_2 "之后, "
      $P "成立. 更具体地说, 当我们证明一个更新" (FUpd $E:mask_1 $E:mask_2 $P) "时, 我们可以" (Em "打开") "处于" $E:mask_1
      "之中的所有不变量, 进行幽灵状态更新, 然后必须" (Em "关闭") "处于" $E:mask_2 "之中的所有不变量. 例如, 在证明"
      (FUpd $top (&setminus $top $N_R) $P) "时, 我们可以打开" $RInv ", 而在证明"
      (FUpd (&setminus $top $N_R) $top $P) "时, 我们则必须再次关闭" $RInv
      ". {译注: 后一个更新中的" $P "为原文所遗漏.} 让我们通过讨论花式更新模态"
      (FUpd $E:mask_1 $E:mask_2 $P) "的规则来为这一想法注入生命:"
      (Rules
       (Rule "FancyReturn" (Vd $P (FUpd $E:mask $E:mask $P)))
       (Rule "FancyBind"
             (Vd (&sep (@ (FUpd $E:mask_1 $E:mask_2 $P)) (@ (&wand $P (FUpd $E:mask_2 $E:mask_3 $Q))))
                 (FUpd $E:mask_1 $E:mask_3 $Q)))
       (Rule "FancyUpd" (Vd (BUpd $P) (FUpd $E:mask $E:mask $P)))
       (Rule "FancyWp" (Vd (FUpd $E:mask $E:mask (WpE $E:mask $e $v $Qv)) (WpE $E:mask $e $v $Qv)))
       (Rule "FancyTimeless" (timeless $P) (Vd (Later $P) (FUpd $E:mask $E:mask $P)))
       (Rule "FancyInv" (&sube $N:ns $E:mask)
             (Vd (Inv $P $N:ns)
                 (: (FUpd $E:mask $E-N $)
                    (&sep (Later $P) (@ (&wand (Later $P) (FUpd $E-N $E:mask $True)))))))
       (Rule "FancyMaskFrame"
             (Vd (FUpd $E:mask_1 $E:mask_2 $P)
                 (FUpd (&uplus $E:mask_1 $E:mask) (&uplus $E:mask_2 $E:mask) $P)))
       (Rule "FancyIntroMask" (&sube $E:mask_2 $E:mask_1)
             (Vd (FUpd $E:mask_1 $E:mask_1 $P)
                 (FUpd $E:mask_1 $E:mask_2 (Gap (FUpd $E:mask_2 $E:mask_1 $P)))))))
   (P "正如普通的更新模态" (BUpd $P) "那样, 花式更新模态享有return (即" (RN "FancyReturn") ") 和bind (即"
      (RN "FancyBind") ") 规则. 对于花式更新, 掩码在" (RN "FancyBind") "规则中以传递的方式复合: 如果我们可以通过从"
      $E:mask_1 "走到" $E:mask_2 "来达到" $P ", 然后我们可以使用" $P "在掩码" $E:mask_3 "处达到" $Q ", 那么我们就可以直接从"
      $E:mask_1 "走到" $E:mask_3 "处的" $Q ". 规则" (RN "FancyUpd")
      "允许我们将一个更新转变为一个花式更新, 从而允许我们复用我们现有的所有幽灵理论. 规则" (RN "FancyWp")
      "允许我们在一个最弱前条件处消去 (即执行) 一个花式更新. 可以将花式更新" (FUpd1 $E:mask $P)
      "想成是一个收集了对于掩码" $E:mask "中的不变量的若干修改的更新. 当我们到达一个最弱前条件时, 我们可以用"
      (RN "FancyWp") "将它们全部执行. 与先前的幽灵理论 (关于标准更新" (BUpd $P) ") 类似, 规则" (RN "FancyWp")
      "允许我们在我们的目标是一个最弱前条件时, 执行来自我们的幽灵理论 (例如幽灵程序理论) 的更新. 我们很快就会看到这种使用场景的一个例子.")
   (P "规则" (RN "FancyInv") "是最有趣的一条. 与其他规则一起, 我们可以使用这条规则来打开, 修改, 然后再次关闭不变量, "
      "这一切都作为证明一个花式更新" (FUpd $E:mask $E:mask $P) "的一部分. 也就是说, 规则" (RN "FancyInv")
      "允许打开不变量" $N:ns " (只要它的命名空间仍然包含在掩码之中) 以得到" (Later $P)
      ". 此外, 我们得到了一个看起来很滑稽的魔杖" (&wand (Later $P) (FUpd $E-N $E:mask $True))
      ". 一旦我们操作完不变量的内容, 我们就可以使用这个魔杖 (以及关闭更新) 来再次关闭它. 我们很快也会看到这种使用场景的一个例子.")
   (P "在打开一个不变量之后, 从永恒的命题中消去later通常非常有用. 规则" (RN "FancyTimeless")
      "恰好让我们能够这样做 (正如我们将在下面看到的那样).")
   (P "最后, 规则" (RN "FancyMaskFrame") "允许我们将掩码的一部分作为框架 (例如, 以便之后打开" $E:mask
      "中的不变量), 而规则" (RN "FancyIntroMask") "允许我们引入一个中间掩码, 在那里某些不变量可能已经被打开. "
      "最后这两条规则在少数场合有用, 所以我们将它们列在这里. 但是, 因为它们很少使用, 读者不必在它们身上花费多少心思.")
   ((Exercise* #:id "ex-113")
    "证明花式更新模态的以下导出规则:"
    (Rules
     (Rule "FancyWand"
           (Vd (&sep (@ (FUpd $E:mask_1 $E:mask_2 $P)) (@ (&wand $P $Q))) (FUpd $E:mask_1 $E:mask_2 $Q)))
     (Rule "FancyMono" (Vd $P $Q) (Vd (FUpd $E:mask_1 $E:mask_2 $P) (FUpd $E:mask_1 $E:mask_2 $Q)))
     (Rule "FancyTrans"
           (Vd (FUpd $E:mask_1 $E:mask_2 (Gap (FUpd $E:mask_2 $E:mask_3 $P))) (FUpd $E:mask_1 $E:mask_3 $P)))
     (Rule "FancyFrame"
           (Vd (&sep $P (FUpd $E:mask_1 $E:mask_2 $Q)) (: (FUpd $E:mask_1 $E:mask_2 $) (&sep $P $Q))))))
   (P (RI "例子: 执行花式更新") "为了更好地理解我们如何" (Em "使用")
      "带有花式更新的幽灵理论, 让我们讨论一个具体的例子: 在二元模拟中将规约程序推进一个纯步骤.")
   ((Lemma* #:id "e-104")
    (MB (Rule #f (&->pure $e_s $e_s^)
              (Vd (&sep $RInv (SimQ $e_i $e_s^)) (SimQ $e_i $e_s)))))
   ((proof)
    "该证明与" (Ref "e-97") "类似地进行."
    (Outline
     $G1
     (W (&sep $RInv (SimQ $e_i $e_s^) (Spec (Plug $K $e_s))))
     (R- (WpS $e_i $K))
     (N "既然" (&->pure $e_s $e_s^) ", 我们有" (&->pure (Plug $K $e_s) (Plug $K $e_s^)) ".")
     (N "根据" (RN "SourcePure") ", 我们得到:")
     (W (&sep $RInv (SimQ $e_i $e_s^) (FUpd1 $top (Spec (Plug $K $e_s^)))))
     (R- (WpS $e_i $K))
     (N "根据" (RN "FancyWp"))
     (W (&sep $RInv (SimQ $e_i $e_s^) (FUpd1 $top (Spec (Plug $K $e_s^)))))
     (R (FUpd1 $top (WpS $e_i $K)))
     (N "由" (RN "FancyWand") "得出")))
   (P (RI "例子: 证明花式更新") "现在让我们考虑硬币的另一面: " (Em "证明")
      "带有花式更新的幽灵理论. 为此, 让我们讨论证明幽灵程序的幽灵理论中的规则" (RN "SourcePure")
      "这一具体例子. 既然我们还没有定义" $R:c ", 我们在关于" $R:c "的适当假设之下进行证明:")
   ((Lemma* #:id "e-105")
    "设 (1) 如果" (&->pure $e $e^) ", 那么" (Vd (&sep $R:c (Spec $e)) (: $upd (&sep (Spec $e^) $R:c)))
    ", 且 (2) " (timeless $R:c) ". 我们证明:"
    (MB (Rule #f (&sube $N_R $E:mask) (&->pure $e $e^)
              (Vd (&sep $RInv (Spec $e)) (FUpd1 $E:mask (Spec $e^))))))
   ((proof)
    (Outline
     $G1
     (G- (&sep $RInv (Spec $e)) (FUpd1 $E:mask (Spec $e^)))
     (N "根据" (RN "FancyInv") ".")
     (G- (&sep (Spec $e) (: (FUpd $E:mask $E-R $) (&sep (Later $R:c) $Wand))) (FUpd1 $E:mask (Spec $e^)))
     (N "根据" (RN "FancyTrans") ".")
     (G- (&sep (Spec $e) (: (FUpd $E:mask $E-R $) (&sep (Later $R:c) $Wand))) (FUpd $E:mask $E-R (Gap $GoalUp)))
     (N "根据" (RN "FancyWand") ".")
     (G- (&sep (Spec $e) (Later $R:c) $Wand) $GoalUp)
     (N "根据" (RN "FancyTimeless") ", 并使用" $R:c "的永恒性.")
     (G- (&sep (Spec $e) $R:c $Wand) $GoalUp)
     (N "根据假设.")
     (G- (&sep (@ (: $upd (&sep (Spec $e^) $R:c))) $Wand) $GoalUp)
     (N "根据" (RN "FancyUpd") ".")
     (G- (&sep (@ (: $upd (&sep (Spec $e^) $R:c))) $Wand) (BUpd $GoalUp))
     (N "根据" (RN "UpdWand") ".")
     (G- (&sep (@ (&sep (Spec $e^) $R:c)) $Wand) $GoalUp)
     (N "根据" (RN "LaterIntro") ".")
     (G- (&sep (Spec $e^) $Clo) $GoalUp)
     (N "根据" (RN "FancyWand") ".")
     (G (&sep (Spec $e^) $True) (Spec $e^))
     (N "而这是平凡的.")))
   (P "注意, 在最后两步中, 我们使用了那个看起来很滑稽的魔杖. 尽管它的结论看起来像是平凡的, 但实际上正是它的结论允许我们再次"
      (Em "关闭") "不变量 (即, 去除目标中其掩码在增长的那个花式更新). 在打开一个不变量之后, 这个滑稽的魔杖本质上是一个"
      (Q "回调") ", 既然我们已经完成了所有的更新, 我们就可以用它来再次关闭不变量.")
   (P "注意, 在IPM中, 我们有相当多的自动化, 它为我们简化了大部分的掩码处理. 在直觉的层次上, "
      "上述证明中所发生的事情与仅仅使用普通更新非常相似. 在某些地方, 我们必须对更新做一些腾挪, 但在这些场合, Rocq中的IPM会来帮忙.")
   (H4. "幽灵状态模型" #:id "sec-8.4.3")
   (P "既然我们已经见过了幽灵程序的幽灵理论的实际运作, 让我们转向它的模型: 不变量" $RInv "以及幽灵状态联结词" (Spec $e)
      "和" (PtS $ell $v) "的定义. 我们固定规约程序的一个初始格局" $e0h0 ", 并假定规约以操作语义"
      (&~> (Conf $e $h) (Conf $e^ $h^)) "执行. 在这些假设之下, 我们定义:"
      (MB (Defs
           (list $R:c $:= (∃ $e^ $h^ (&sep (&~>* $e0h0 (Conf $e^ $h^)) (left:e $e^) (EGM:h $h^))))
           (list (Spec $e) $:= (right:e $e))
           (list (PtS $ell $v) $:= (EMap $ell $v $g:heap))))
      "{译注: 原文" $R:c "的定义以及" (Ref "e-106") "的证明中写作" (_ (Sf "EGM") $gamma) ", 其中的" $gamma "应为"
      $g:heap ", 译文已经改正.}")
   (P "这一定义的高层想法是, 不变量" $RInv "存储了初始源程序" $e0h0 "到当前格局" (Conf $e^ $h^) "的执行. 然后, 当前表达式"
      $e^ "和当前堆" $h^ "通过幽灵状态" -- "确切地说是幽灵状态" $g:heap "和" $g:expr -- "在不变量之外也变得可用.")
   (P (RI "幽灵理论") "幽灵状态联结词" (left $e) "和" (right $e) "属于" (Em "同步幽灵状态")
      "的理论. 回忆一下, 它们产生自资源代数" (Auth (Option (Ex (Rm "Expr")))) ", 其中"
      (&:= (left $e) (Own (auth (Some (ex $e))) $gamma)) "而"
      (&:= (right $e) (Own (frag (Some (ex $e))) $gamma)) ". 此外, 它们服从以下规则:"
      (Rules $sync:alloc $sync:upd $sync:agree (timeless (left $x)) (timeless (right $x))))
   (P "联结词" (EGM $h) "和" (EMap $ell $v) "属于" (Em "可变堆") "的幽灵理论.")
   (P "回忆一下, 该理论由一个权威堆" (EGM $h) "及其" (Em "可变") "片段" (EMap $ell $v) "构成. 其底层的资源代数是"
      (Auth (&fin $Loc (Ex $Val))) ", 其中"
      (&:= (EGM $h) (Own (auth (MapC (Pt $ell (ex $v)) (&in (Pt $ell $v) $h))) $gamma)) "而"
      (&:= (EMap $ell $v) (Own (frag (bra0 (Pt $ell (ex $v)))) $gamma))
      ". {译注: 后一式中" (Pt $ell (ex $v)) "外的方括号为原文所遗漏.} 该幽灵理论的规则由以下给出:"
      (Rules
       (TrueV (BUpd (∃ $gamma (EGM $h))))
       (Rule #f (&!in $ell (Dom $h))
             (Vd (EGM $h) (: $upd (&sep (EGM (Upd $h $ell $v)) (EMap $ell $v)))))
       (Vd (&sep (EGM $h) (EMap $ell $v)) (&= (app $h $ell) $v))
       (Vd (&sep (EGM $h) (EMap $ell $v)) (: $upd (&sep (EGM (Upd $h $ell $w)) (EMap $ell $w))))
       (timeless (EGM $h))
       (timeless (EMap $ell $v))))
   (P (RI "固定的幽灵名字") "注意, 在我们对于幽灵程序的幽灵理论的定义中 (即在" $R:c ", " (Spec $e) "和" (PtS $ell $v)
      "中), 我们使用了一些固定的名字" $g:expr "和" $g:heap ". 到目前为止我们所见过的幽灵状态名字" $gamma
      "总是在证明过程中动态选取的 (例如, 通过使用" (RN "ResAlloc")
      "). 在这一情况下, 我们不需要同一幽灵理论的多个副本, 所以单独一对幽灵名字就足够了, 我们将它们与初始格局" $e0h0
      "一起固定下来. 就我们到目前为止所讨论过的规则而言, 可以想象名字" $g:expr "和" $g:heap "在一开始就被选取一次 (使用"
      (RN "ResAlloc") "), 然后所有的证明都以幽灵名字和初始格局为参数进行.")
   (P "也就是说, 确切地讲, 我们的逻辑关系的定义需要对初始格局以及用于堆和表达式的幽灵名字进行量化:"
      (MB (Lines
           (: (LRef Δ Γ $e_i $e_s $A) $:=)
           (Ind 1.5
                (: $forall (&cm $g:expr $g:heap $e_0 $h_0 $delta $gamma) $.
                   (Vd (&sep (Inv (_ $R:c (&cm $g:expr $g:heap $e_0 $h_0)) $N_R) (&in $gg (GGd Γ)))
                       (&in (tu0 (gi $e_i) (gs $e_s)) (EEd $A))))))))
   (P (RI "幽灵程序规则") "现在让我们回到" (Ref "sec-8.4.1") "中用于执行幽灵程序的规则. 我们现在手头有了证明它们所需的全部拼图.")
   ((Lemma* #:id "e-106")
    (Rules
     (Rule "SourcePure" (&->pure $e $e^) (&sube $N_R $E:mask)
           (Vd (&sep $RInv (Spec $e)) (FUpd1 $E:mask (Spec $e^))))))
   (let ()
     (define (St e h l r)
       (&sep (&~>* $e0h0 (Conf e h)) (left:e l) (EGM:h h) (right:e r)))
     (define $goal (: $upd (&sep (Spec $e^) $R:c)))
     ((proof)
      "既然" $R:c "平凡地是永恒的, 根据" (Ref "e-105") ", 只需证明:"
      (MB (Txt "如果" (&->pure $e $e^) ", 那么" (Vd (&sep $R:c (Spec $e)) $goal)) ".")
      "我们进行证明:"
      (Outline
       $G1
       (G- (&sep $R:c (Spec $e)) $goal)
       (G- (St $e^^ $h^^ $e^^ $e) $goal)
       (N "使用同步幽灵状态理论的规则, 我们知道" (&= $e^^ $e) ".")
       (G- (St $e $h^^ $e $e) $goal)
       (N "既然" (&->pure $e $e^) ", 我们有" (&~> (Conf $e $h^^) (Conf $e^ $h^^)) ".")
       (G- (St $e^ $h^^ $e $e) $goal)
       (N "通过更新同步幽灵状态.")
       (G (St $e^ $h^^ $e^ $e^) (&sep (Spec $e^) $R:c))
       (N "而这由定义得出."))))
   ((Exercise* #:id "ex-114")
    "证明其余的幽灵程序规则: " (RN "SourceAlloc") ", " (RN "SourceLoad") "和" (RN "SourceStore") ".")
   (H4. "基本性质与充分性" #:id "sec-8.4.4")
   (P "手头有了幽灵理论, 我们可以继续证明基本性质以及在程序上下文之下的封闭性:")
   ((Theorem* #:id "e-107")
    (B "[基本性质] ") "如果" (DGTy Δ Γ $e $A) ", 那么" (LRef Δ Γ $e $e $A) ".")
   ((proof) "通过对于" (DGTy Δ Γ $e $A) "进行归纳, 对于每种情况使用相容性引理.")
   (let ((D^ (&prime Δ)) (G^ (&prime Γ)) (A^ (&prime $A)))
     ((Theorem* #:id "e-108")
      (B "[与程序上下文的相容性] ") "如果" (LRef Δ Γ $e_i $e_s $A) "且" (&: $C (&~> $CtxC (CtxTy D^ G^ A^)))
      ", 那么" (LRef D^ G^ $e_i:C $e_s:C A^) "."))
   ((proof)
    "通过对于" (&: $C (&~> $CtxC (CtxTy (&prime Δ) (&prime Γ) (&prime $A))))
    "进行归纳, 对于每种情况使用相容性引理. {译注: 原文此处将目标写作" $Ctx0 ", 应为笔误.}")
   (P "和我们在前面几章中见过的其他逻辑关系一样, 上述证明依赖于针对每条定型规则的相容性引理. 我们明确地讨论针对函数应用的引理.")
   ((Lemma* #:id "e-109")
    (MB (Rule #f (LRef Δ Γ $e_1 $e_1^ $A->B) (LRef Δ Γ $e_2 $e_2^ $A)
              (LRef Δ Γ $e_1e_2 (Ap $e_1^ $e_2^) $B))))
   (let ()
     (define $goal
       (&in (tu0 (Ap (@ (gi $e_1)) (@ (gi $e_2))) (Ap (@ (gs $e_1^)) (@ (gs $e_2^)))) $EB))
     (define $v_1^ (pr_ $v $1))
     (define $v_2^ (pr_ $v $2))
     (define $s1 (Sim (gi $e_1) (gs $e_1^) $v $w (&in $vw (VVd $A->B))))
     (define $s2 (Sim (gi $e_2) (gs $e_2^) $v $w (&in $vw (VVd $A))))
     ((proof)
      (Outline
       $G1
       (G- (&sep $RInv (&in $gg (GGd Γ))) $goal)
       (W (&sep $RInv
                (&in (tu0 (gi $e_1) (gs $e_1^)) (EEd $A->B))
                (&in (tu0 (gi $e_2) (gs $e_2^)) (EEd $A))))
       (R- $goal)
       (G- (Ls $RInv $s1 $s2) $goal)
       (N "根据" (Ref "e-103") ".")
       (G- (Ls $RInv $s1 (&in (tu0 $v_2 $v_2^) (VVd $A)))
           (&in (tu0 (Ap (@ (gi $e_1)) $v_2) (Ap (@ (gs $e_1^)) $v_2^)) $EB))
       (N "根据" (Ref "e-103") ".")
       (G (Ls $RInv (&in (tu0 $v_1 $v_1^) (VVd $A->B)) (&in (tu0 $v_2 $v_2^) (VVd $A)))
          (&in (tu0 (Ap $v_1 $v_2) (Ap $v_1^ $v_2^)) $EB))
       (N "而这由定义得出."))))
   ((Exercise* #:id "ex-115") "证明其余的相容性引理.")
   (P (RI "充分性") "最后, 现在让我们证明我们的二元逻辑关系可以用来证明上下文精化. 具体来说, 我们证明:")
   ((Theorem* #:id "e-110")
    (B "[" $preceq "相对于" $le:ctx "的相容性] ") "如果" (LRef Δ Γ $e_i $e_s $A) ", 那么"
    (CRef Δ Γ $e_i $e_s $A) ".")
   ((proof)
    "令" (&: $C (&~> $CtxC $Ctx0)) "使得" (&down (Conf $e_i:C $h) (Conf $unit $h^)) ". 那么根据" (Ref "e-108")
    ", 我们有" (: $vDash (&: (&preceq $e_i:C $e_s:C) $One)) ". 我们分配所需的幽灵状态, 使得"
    (MB (TrueV (BUpd (∃ $g:heap $g:expr
                         (&sep (_ $R:c (&cm $g:expr $g:heap $e_s:C $h)) (Spec $e_s:C)))))
        ",")
    "{译注: 原文此式中的" $e_s "写作" $e_2 ", 应为笔误.} 然后将" $R:c "放入一个不变量, 从而得到"
    (MB (TrueV (FUpd1 $top (∃ $g:heap $g:expr (&sep $RInvC (Spec $e_s:C))))) ".")
    "根据" (: $vDash (&: (&preceq $e_i:C $e_s:C) $One)) " (以及不变量的可复制性), 我们于是得到:"
    (MB (TrueV (FUpd1 $top
                       (∃ $g:heap $g:expr
                          (split2 $wp $e_i:C
                                  (curb (Bind $v (∃ $w (&sep $RInvC (Spec $w) (&= $v $w $unit)))))))))
        ".")
    "通过在后条件中打开不变量, 我们推导出:"
    (MB (TrueV (FUpd1 $top
                       (∃ $g:heap $g:expr
                          (Wp $e_i:C $v
                              (∃ $w $h^^ (FUpd1 $top (: (&sep (&~>* (Conf $e_s:C $h) (Conf $w $h^^)) (&= $w $unit)))))))))
        ".")
    "使用Iris的充分性定理的一个轻微的推广, 我们于是可以使用执行"
    (&down (Conf $e_i:C $h) (Conf $unit $h^)) "来达到后条件, 并得到" $e_s "的执行.")
   ((Exercise* #:id "ex-116")
    "正如我们的一元逻辑关系那样, 我们可以使用二元语义模型来对于那些不能简单地由相容性引理得出的结果进行推理, "
    "例如用来证明有趣且非平凡的上下文精化!"
    (P "想出一个你想要证明的有趣的精化, 并验证它. 如果它非平凡地使用了非直谓的不变量, 那么还有加分!"))))
