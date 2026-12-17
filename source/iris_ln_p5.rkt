#lang racket
(provide iris_ln_p5)
(require SMathML "iris_ln_defs.rkt")
(define (Rm s) (Mi s #:attr* '((mathvariant "normal"))))
(define $myrec (Kw "myrec"))
(define $fac (Kw "fac"))
(define $Fk (Kw "F"))
(define $mul (Mo "&lowast;"))
(define $minus:set (Mo "&setminus;"))
(define (:math x y #:w [w 160] #:h [h 30] . x*)
  `(foreignObject ((x ,(number->string (- x (/ w 2)))) (y ,(number->string (- y (/ h 2))))
                   (width ,(number->string w)) (height ,(number->string h)))
                  (div ((style "display: flex; align-items: center; justify-content: center; height: 100%; white-space: nowrap"))
                       . ,x*)))
(define-infix*
  (&def= $defeq)
  (&mul $mul)
  (&minus:set $minus:set))
(define (EqL n . x*) (apply MBL (Mtext (format "(~a)" n)) x*))
(define (Eqn n) (format "(~a)" n))
(define $None (Rm "None"))
(define $Some (Rm "Some"))
(define (Some x) (Ap $Some x))
(define (SomeP . x*) (app $Some (apply &cm x*)))
(define $factorial (Rm "factorial"))
(define (Fact n) (Ap $factorial n))
;the closure stored in the knot
(define (Knot r) (Lam $x (Ap $f (@ (Deref r)) $x)))
(define $Emask $E:script)
(define (InvE P) (∃ (&in $iota $Emask) (Inv P $iota)))
(define $lknot (&\|-> $l (@ (Knot $l))))
;offers, mailboxes, stacks
(define $mk_offer (Rm "mk_offer"))
(define $revoke_offer (Rm "revoke_offer"))
(define $accept_offer (Rm "accept_offer"))
(define $mailbox (Rm "mailbox"))
(define $stack (Rm "stack"))
(define $off (Rm "off"))
(define $offopt (Rm "offopt"))
(define $mb (Rm "mb"))
(define $put (Rm "put"))
(define $get (Rm "get"))
(define $pop (Rm "pop"))
(define $push (Rm "push"))
(define $hd (Mi "hd"))
(define $_ (Mi "_"))
(define $ex (Sf "ex"))
(define $Ex (ap $ex $unit))
(define (Tok γ) (Own $Ex γ))
(define (Stages γ v l) (appl (_ (Sf "stages") γ) v l))
(define (IsOffer γ v) (app (_ (Sf "is_offer") γ) v))
(define (IsMailbox l) (app (Sf "is_mailbox") l))
(define (IsStack v) (app (Sf "is_stack") v))
(define (StackInv l) (app (Sf "stack_inv") l))
(define (Lam_ e) (: $lambda $_ $. e))
(define (Ap0 f) (ap f $unit))
(define $v^^ (&Prime $v))
(define $r^^ (&Prime $r))
(define (NoneOrSome w)
  (&disj (&= w $None)
         (∃ $v^ (&* (&= w (app $Some $v^)) (app Φ $v^)))))
(define (NoneOrSome0 w)
  (&disj (&= w $None)
         (∃ $v^ (&* (&= w (Some $v^)) (app Φ $v^)))))
(define (StackSpec)
  (curb (: $p $. $exists $pop $push $.
           (Tab "left"
                (list (&* (&= $p (tu0 $pop $push)) $))
                (list (&* (Ht $True (Ap0 $pop) $v (NoneOrSome0 $v)) $))
                (list (∀ $v (Ht (app Φ $v) (Ap $push $v) $u (&* (&= $u $unit) $True))))))))
;ticket lock
(define (H4* #:id [id #f] . x*) (apply H4. #:switch? #f #:id id x*))
(define (Red x) (Mrow #:attr* '((mathcolor "red")) x))
(define $ell_o (_ $ell $o))
(define $ell_n (_ $ell $n))
(define $newLock (Rm "newLock"))
(define $acquire (Rm "acquire"))
(define $release (Rm "release"))
(define $wait (Rm "wait"))
(define $isLock (Rm "isLock"))
(define $locked (Rm "locked"))
(define $issued (Rm "issued"))
(define $lockInv (Rm "lockInv"))
(define $GhostName (Sf "GhostName"))
(define (IsLock v P γ) (appl $isLock v P γ))
(define (Locked γ) (app $locked γ))
(define (Issued γ n) (appl $issued γ n))
(define (LockInv γ lo ln P) (appl $lockInv γ lo ln P))
(define $LI (LockInv $gamma $ell_o $ell_n $P))
(define $full (Mo "&#x2022;" #:attr* '((lspace "0") (rspace "0"))))
(define $frag (Mo "&#x2218;" #:attr* '((lspace "0") (rspace "0"))))
(define (Full . x*) (: $full (apply tu0 x*)))
(define (Frag . x*) (: $frag (apply tu0 x*)))
(define $Auth (It "Auth"))
(define $ExRA (It "Ex"))
(define $Pfin (_ $PP (It "fin")))
(define (Upto lo hi) (setE (: $i $\| (: lo $<= $i $< hi))))
(define $tickets (Upto $0 $n))
(define $_post $_)
(define iris_ln_p5
  (list
   (H2. "案例研究: 顺序程序的不变式" #:id "sec-9")
   (P "在本章中, 我们将使用一种称为Landin之结的技术, "
      "在不使用原语" (Rec $f $x $e) "的情况下定义递归函数. "
      "我们改用" (Em "通过存储的递归") ". 首先定义" $myrec ":"
      (MB (&= (Ap $myrec $f)
              (Let $r (Alloc (Lam $x $x))
                   (Seq (Store $r (@ (Knot $r))) (Deref $r))))))
   (P "在给出" $myrec "的规约之前, 我们先试着对Landin之结的工作方式建立一些直觉. "
      "为此, 我们考虑一个实现自然数阶乘的客户端会是什么样子, "
      "以及它如何计算2的阶乘. 首先定义我们要用的" $f ":"
      (MB (&= $Fk (: $lambda $f $. (Lam $x (If (&= $x $0) $1
                                                (&mul $x (@ (Ap $f (@ (&- $x $1))))))))))
      "接着定义"
      (MB (&= $fac (Ap $myrec $Fk)))
      "于是我们有"
      (MB (&= (Ap $fac $2)
              (Let $r (Lam $x $x)
                   (Seq (Store $r (@ (Lam $x (Ap $Fk (@ (Deref $r)) $x))))
                        (Ap (@ (Deref $r)) $2))))))
   (P "现在我们来考虑" (Ap $fac $2) "如何归约. 经过若干步之后, 我们有"
      (&\|-> $r (@ (Lam $x (Ap $Fk (@ (Deref $r)) $x))))
      ", 并且计算按如下方式继续"
      (let* ((K (@ (Lam $x (Ap $Fk (@ (Deref $r)) $x))))
             (Kfac (@ (Lam $x (Ap $fac (@ (Deref $r)) $x)))))
        (MB (Tab "right left"
                 (list (Ap (@ (Deref $r)) $2) (: $~> (Ap K $2)))
                 (list "" (: $~> (Ap $Fk (@ (Deref $r)) $2)))
                 (list "" (: $~> (Ap $Fk K $2)))
                 (list "" (: $~> (Ap (Lam $x (If (&= $x $0) $1 (&mul $x (@ (Ap K (@ (&- $x $1))))))) $2)))
                 (list "" (: $~> (If (&= $2 $0) $1 (&mul $2 (@ (Ap K (@ (&- $2 $1))))))))
                 (list "" (: $~> (&mul $2 (@ (Ap K (@ (&- $2 $1)))))))
                 (list "" (: $~> (&mul $2 (@ (Ap K $1)))))
                 (list "" $..v)
                 (list "" (: $~> (&mul $2 (If (&= $1 $0) $1 (&mul $1 (@ (Ap Kfac (@ (&- $1 $1)))))))))
                 (list "" $..v)
                 (list "" (: $~> (&mul $2 $1 (@ (Ap K $0)))))
                 (list "" (: $~> (&mul $2 (@ (Ap K $0)))))
                 (list "" (: $~> (&mul $2 (@ (Ap $Fk (@ (Deref $r)) $0)))))
                 (list "" $..v)
                 (list "" (: $~> (&mul $2 (If (&= $0 $0) $1 (&mul $0 (Ap K (@ (&- $0 $1))))))))
                 (list "" (: $~> (&mul $2 $1)))
                 (list "" (: $~> $2))))))
   (P "现在应该清楚了, 窍门在于" $r "被映射到一个" $lambda "抽象, "
      (Em "而这个抽象在它的函数体中引用了" $r)
      ". 另一个重要的观察是: " $r "所指向的值在一开始被更新为"
      (Lam $x (Ap $Fk (@ (Deref $r)) $x)) "之后就再也不会改变.")
   (P "我们希望" $myrec "满足的规约是:"
      (MB (Rule "Ht-myrec"
                (Ent (&cm Γ (&: $f $Val) (&: $g $Val))
                     (&conj $S (∀ $y (∀ $v (Ht $P (Ap $g $v) $u $Q))))
                     (∀ $y (∀ $v (Ht $P (Ap $f $g $v) $u $Q))))
                (Ent Γ $S (∀ $y (∀ $v (Ht $P (Ap $myrec $f $v) $u $Q))))))
      "这个规约与" (Ref "sec-4") "中的第一条递归规则相似. "
      "唯一的区别在于这里假定" $f "是一个值, 并且前提中出现的是"
      (Ap $f $g $v) "而不是" (Subst $e $g $f $v $x) ".")
   (P (B "myrec的规约的证明"))
   (P "为了证明Ht-myrec, 我们假设前提"
      (EqL 43 (Ent (&cm Γ (&: $f $Val) (&: $g $Val))
                   (&conj $S (∀ $y (∀ $v (Ht $P (Ap $g $v) $u $Q))))
                   (∀ $y (∀ $v (Ht $P (Ap $f $g $v) $u $Q)))))
      "成立. 由" (RN "Ht-persistently") "和" (RN "&forall;I") ", 我们有"
      (EqL 44 (Ent (&cm Γ (&: $f $Val)) $S
                   (∀ $g (∀ $y (∀ $v (Ht (&* $P (@ (∀ $y (∀ $v (Ht $P (Ap $g $v) $u $Q)))))
                                         (Ap $f $g $v) $u $Q))))))
      "成立.")
   (P "我们要证明的Hoare三元组是"
      (MB (: $forall $y $cm $forall $v $.
             (Ht $P (Ap (@ (: $lambda $f $. (Let $r (Lam $x $x)
                                                 (Seq (Store $r (@ (Knot $r))) (Deref $r)))))
                        $f $v)
                 $u $Q)))
      "我们依次使用两次" (RN "&forall;I") ", 以及" (RN "Ht-beta") ", "
      (RN "Ht-let") ", " (RN "Ht-frame") "和" (RN "Ht-alloc")
      ". 因此只需证明"
      (MB (: $forall $r $.
             (Ht0 (∃ $l (&* $P (&= $l $r) (&\|-> $l (@ (Lam $x $x)))))
                  (Seq (Store $r (@ (Knot $r))) (Ap (@ (Deref $r)) $v))
                  (Bind $u $Q))))
      "由" (RN "&forall;I") ", " (RN "Ht-exist") ", " (RN "&forall;I") "和"
      (RN "Ht-Pre-Eq") ", 只需证明"
      (MB (Ht (&* $P (&\|-> $l (@ (Lam $x $x))))
              (Seq (Store $l (@ (Knot $l))) (Ap (@ (Deref $l)) $v)) $u $Q))
      "现在由" (RN "Ht-seq") ", " (RN "Ht-frame") "和" (RN "Ht-store") ", 只需证明"
      (MB (Ht (&* $P $lknot) (Ap (@ (Deref $l)) $v) $u $Q))
      "于是由" (RN "Ht-bind-det") "和" (RN "Ht-load") ", 只需证明"
      (EqL 45 (Ht (&* $P $lknot) (Ap (@ (Knot $l)) $v) $u $Q))
      "因此由" (RN "Ht-beta") ", " (RN "Ht-bind-det") "和" (RN "Ht-load") ", 只需证明"
      (EqL 46 (Ht (&* $P $lknot) (Ap $f (@ (Knot $l)) $v) $u $Q))
      "从这里该如何继续?")
   (P (B "第一次尝试 -- " (Q "朴素的方法") " ")
      "观察三元组" (Eqn 46) ", 并把它与" (Eqn 43) "中" $vdash
      "右边的三元组比较, 我们看到它们是相似的, 只有以下不同:"
      (Ol (Li "当前三元组的前条件是" (&* $P $lknot) ", 而不仅仅是" $P ";")
          (Li "在" (Eqn 46) "中我们有的是" (Knot $l) ", 而不是" $g ".")))
   (P "关于第1点: 由于" (&=> (&* $P $lknot) $P) ", 根据" (RN "Ht-csq")
      ", 为了证明一个前条件为" (&* $P $lknot)
      "的三元组, 只需证明前条件换成" $P "的同一个三元组.")
   (P "关于第2点: 由于" $g "实际上是由一个" $forall
      "量化的{原注: 见" (Eqn 44) ".}, 如果我们能证明"
      (∀ $y (∀ $v (Ht $P (Ap (@ (Knot $l)) $v) $u $Q))) "成立, 那么由假设"
      (Eqn 43) "成立, 就可以得出" (Ht $P (Ap $f (@ (Knot $l)) $v) $u $Q) ".")
   (P "把这两点结合起来, 我们得到只需证明"
      (EqL 47 (∀ $y (∀ $v (Ht $P (Ap (@ (Knot $l)) $v) $u $Q))))
      "我们依次使用两次" (RN "&forall;I") "以及" (RN "Ht-beta")
      ". 因此只需证明"
      (MB (Ht $P (Ap $f (@ (Deref $l)) $v) $u $Q))
      "现在由" (RN "Ht-bind") ", 我们需要证明"
      (Ol (Li (Ap $f $hole $v) "是一个求值上下文.")
          (Li (Ht $P (Deref $l) $w $R))
          (Li (∀ $w (Ht $R (Ap $f $w $v) $u $Q))))
      "其中" $R "由我们选择. 第1项是显然的, 因为" $f
      "假定是一个值. 对于第2项我们卡住了, 因为前条件中已经不再有"
      (&\|-> $l (@ (Knot $l))) ", 因而我们无法对" $l "解引用.")
   (P (B "第二次尝试 -- " (Q "Löb归纳") " ")
      "在" (Ref "sec-6") "的开头, 我们定义了一个用来定义递归函数的不动点组合子. "
      "在为这个不动点组合子证明规则时, Löb规则起到了关键作用. "
      "既然我们在做类似的事情, 在这里使用Löb归纳也许同样有用.")
   (P "紧接着的难题是: 应该在什么时候应用这条规则? "
      "这条规则需要在某个阶段应用, 而我们稍后会回到这个阶段, "
      "从而可以在那个稍后的时刻使用所得到的假设. "
      "最好的两个位置似乎要么是我们结束的地方" (Eqn 46)
      (MB (Ht (&* $P $lknot) (Ap $f (@ (Knot $l)) $v) $u $Q))
      "要么是再往回一步的" (Eqn 45)
      (MB (Ht (&* $P $lknot) (Ap (@ (Knot $l)) $v) $u $Q))
      "显然, 我们之后不会回到完全相同的代码 (如果是那样, 我们就会无限循环下去). "
      "当我们回到其中任何一个阶段时, 值" $v
      "都会不同, 因此我们当然希望Löb归纳假设对所有值都成立, 而不只是对某一个特定的值成立.")
   (P "在第二种情形中, 这完全不成问题; 我们在一开始使用" (RN "&forall;I")
      "时把" $v "加入了上下文, 因此可以在使用Löb归纳之前使用" (RN "&forall;E")
      ", 从而得到一个足够一般的假设.")
   (P "在第一种情形中, 我们可以对值" $v " (第二个参数) 使用同样的技巧, "
      "但对于" $f "的第一个参数却不能这样做. 看一下第一次尝试中的第3项, "
      "我们似乎很可能也需要考虑" $f "的第一个参数为一般值的情形.")
   (P "因此, 我们决定在第二种情形中使用Löb归纳.")
   (P "我们从" (Eqn 45) "出发. 由" (RN "&forall;E") ", 只需证明"
      (MB (∀ $v (Ht (&* $P $lknot) (Ap (@ (Knot $l)) $v) $u $Q)) ".")
      "因此由Löb归纳, 我们可以假设"
      (Later (@ (∀ $v (Ht (&* $P $lknot) (Ap (@ (Knot $l)) $v) $u $Q))))
      "成立.")
   (P "首先我们用" (RN "&forall;I") "去掉" $forall "量化. 然后依次使用"
      (RN "Ht-beta") ", " (RN "Ht-bind-det") "和" (RN "Ht-load")
      ", 于是只需证明"
      (MB (Ht (&* $P $lknot) (Ap $f (@ (Knot $l)) $v) $u $Q))
      "现在我们像第一次尝试中那样继续. 当到达需要证明" (Eqn 47)
      "的地方时, 我们几乎就能完成证明了. 我们需要证明"
      (MB (∀ $y (∀ $v (Ht $P (Ap (@ (Knot $l)) $v) $u $Q))))
      "而我们有假设{原注: 注意从Löb归纳得到的假设上的" $later
      "已经被去掉了. 原因在于操作语义已经至少走了一步. 具体来说, 可以这样推理: "
      "这个假设是持续的, 因为Hoare三元组是持续的, 并且" $later "与" $pers
      "可交换. 因此我们可以用" (RN "Ht-persistently")
      "把这个假设移进Hoare三元组的前条件. 操作语义每走一步, 我们就可以用"
      (RN "Ht-bind") "绑定这个原子步, 然后用" (RN "Ht-frame-atomic")
      "去掉假设上的" $later ". 由于去掉later之后的假设仍是持续的, 我们可以反方向使用"
      (RN "Ht-persistently") "把它移回我们的假设中.}"
      (MB (∀ $v (Ht (&* $P $lknot) (Ap (@ (Knot $l)) $v) $u $Q)))
      $forall $y "可以用" (RN "&forall;I")
      "去掉, 但这个假设还不够强, 因为它要求前条件中有"
      (&\|-> $l (@ (Knot $l))) ", 而我们并没有. 于是我们又卡住了.")
   (P "如果我们在使用Löb归纳之前就忘掉了" (&\|-> $l (@ (Knot $l)))
      ", 那么就会得到一个更强的假设, 它不要求前条件中有"
      (&\|-> $l (@ (Knot $l))) ". 这时我们的问题会是: 放弃了"
      (&\|-> $l (@ (Knot $l))) "之后, 我们几乎立刻就卡住了: 我们可以从"
      (MB (Ht $P (Ap (@ (Knot $l)) $v) $u $Q))
      "走到"
      (MB (Ht $P (Ap $f (@ (Deref $l)) $v) $u $Q))
      "但随后由于失去了对" $l "解引用的权利, 我们无法再往前走.")
   (P (B "第三次尝试 -- " (Q "不变式") " ")
      "在计算2的阶乘时, 我们注意到这个位置在初始化并被更新一次之后, "
      "就一直指向同一个值, 也就是说, 从那时起它是不变的. "
      "因此我们试着把这一点陈述为一个不变式, 看看事情会怎样发展. "
      "在这次尝试中, 我们看看能否不用Löb归纳就取得成功. 令" $Emask
      "为当前的掩码{原注: 之前我们没有显式地给Hoare三元组标注掩码, "
      "因为我们没有使用任何不变式.}.")
   (P "由于我们有" (&\|-> $l (@ (Knot $l))) ", 因而显然有"
      (Later (@ (&\|-> $l (@ (Knot $l))))) ", 由" (RN "Ht-inv-alloc") ", 只需证明"
      (MB (&vdash (InvE $lknot) (HtM $Emask $P (Ap $f (@ (Knot $l)) $v) $u $Q))))
   (P "我们像第一次尝试中那样继续. 到了之前卡住的地方, 我们现在可以使用"
      (RN "Ht-bind-det") "代替" (RN "Ht-bind")
      ", 因为这一次我们知道对" $l "解引用的结果是什么. 因此我们需要证明"
      (Ol (Li (Ap $f $hole $v) "是一个求值上下文.")
          (Li (&vdash (InvE $lknot) (HtM $Emask $P (Deref $l) $w (&conj (&= $w $z) $R))))
          (Li (&vdash (InvE $lknot) (HtM $Emask (Subst $R $z $w) (Ap $f $z $v) $u $Q))))
      "其中" $z "和" $R "由我们选择. 我们依次考虑每一项:"
      (Ol (Li "同第一次尝试.")
          (Li "由于" (Deref $l) "是原子的, 我们可以使用" (RN "Ht-inv-open")
              ", 于是只需证明"
              (MB (: (InvE $lknot) $vdash
                     (Tab "left"
                          (list (cur0 (&* $P (Later (@ $lknot)))))
                          (list (Ind 1 (Deref $l)))
                          (list (_ (cur0 (Bind $w (&* (&conj (&= $w (Knot $l)) $R)
                                                       (Later (@ $lknot)))))
                                   (&minus:set $Emask (setE $iota)))))))
              "选择" $R "为" $P ", 这个三元组就由" (RN "Ht-frame") "和"
              (RN "Ht-load") "得出.")
          (Li "在第2项中对" $R "作了选择之后, 我们需要证明的三元组是:"
              (MB (&vdash (InvE $lknot) (HtM $Emask $P (Ap $f (@ (Knot $l)) $v) $u $Q)))
              "现在我们又卡住了. " $f "是一个值, " $w
              "也是一个值, 因此下一个归约步将会把" $f "应用于" $w
              ", 但我们对随后会发生什么一无所知.")))
   (P (B "第四次尝试 -- " (Q "不变式 + Löb归纳") " ")
      "在开始第四次尝试之前, 我们先审视一下之前的几次尝试, "
      "看看它们能否为如何继续提供一些线索.")
   (P "在第一次尝试中, 我们差不多只是试图硬推出证明; 这没有成功.")
   (P "在第二次尝试中, 我们试图使用Löb归纳; 这也没有成功. "
      "我们得到的用来处理递归调用的假设, 要么太弱, 要么要以资源"
      (&\|-> $l (@ (Knot $l)))
      "为代价, 而为了到达需要使用这个假设的地方, 这个资源又是必需的.")
   (P "在第三次尝试中, 我们大体上像第一次尝试那样进行, "
      "但试图更聪明一些, 用一个不变式来维持资源" (&\|-> $l (@ (Knot $l)))
      ". 我们比第一次尝试走得更远一些, 但仍然没有办法处理递归调用.")
   (P "由此看来, 我们面临两个主要的挑战:"
      (Ol (Li "处理递归调用.")
          (Li "维持资源" (&\|-> $l (@ (Knot $l))) "."))
      "从第2次尝试看, Löb归纳也许能够处理递归调用; "
      "从第3次尝试看, 使用不变式也许足以维持这个资源.")
   (P "因此在第四次尝试中, 我们决定同时尝试这两种技术. "
      "从与第二次尝试相同的地方开始, 我们需要证明"
      (MB (HtM $Emask (&* $P $lknot) (Ap (@ (Knot $l)) $v) $u $Q))
      "首先我们用" (RN "Ht-inv-alloc") "分配不变式, 因此需要证明"
      (MB (&vdash (InvE $lknot) (HtM $Emask $P (Ap (@ (Knot $l)) $v) $u $Q)))
      "现在我们先使用" (RN "&forall;E") ", 然后使用Löb归纳. 因此我们可以假设"
      (MB (Later (@ (∀ $v (HtM $Emask $P (Ap (@ (Knot $l)) $v) $u $Q)))))
      "像第三次尝试中那样推理, 包括为了对" $l
      "解引用而打开不变式, 我们得到只需证明"
      (MB (&vdash (InvE $lknot) (∀ $y (∀ $v (HtM $Emask $P (Ap (@ (Knot $l)) $v) $u $Q)))))
      "现在这个三元组可以这样得出: 用" (RN "&forall;I") "实例化" (: $forall $y)
      ", 然后使用由Löb归纳得到的假设. 于是, 我们终于成功地证明了" $myrec
      "所要的规约.")
   ((Exercise #:id "e-9.1")
    "如果改为在第二次尝试中讨论的另一种情形上使用Löb归纳, 是否还能证明这个规约? "
    "也就是说, 能否在" (Eqn 43) "以及"
    (MB (Later (@ (∀ $v (HtM $Emask $P (Ap $f (@ (Knot $l)) $v) $u $Q)))))
    "的假设下证明"
    (MB (&vdash (InvE $lknot) (∀ $v (HtM $Emask $P (Ap $f (@ (Knot $l)) $v) $u $Q))))
    "如果可以, 请给出证明.")
   (P (B "客户端: fac"))
   (P "在这一小节中, 我们证明客户端" $fac "确实计算其参数的阶乘. 回忆" $fac "的定义"
      (MB (&= $fac (Ap $myrec $Fk)))
      "其中"
      (MB (&= $Fk (: $lambda $f $. (Lam $x (If (&= $x $0) $1
                                                (&mul $x (@ (Ap $f (@ (&- $x $1))))))))))
      "对于" $fac "的规约, 我们使用自然数阶乘的标准数学定义:"
      (MB (Tab "right center left"
               (list (Fact $0) $equiv $1)
               (list (Fact (@ (&+ $n $1))) $equiv (&mul (@ (&+ $n $1)) (Fact $n)))))
      "现在我们可以把" $fac "的规约陈述为"
      (MB (∀ $n (Ht (&>= $n $0) (Ap $fac $n) $v (&= $v (Fact $n))))))
   (P (B "fac的规约的证明 ")
      "使用Ht-myrec, 只需证明:"
      (MB (Ent (&: $g $Val)
               (∀ $n (Ht (&>= $n $0) (Ap $g $n) $v (&= $v (Fact $n))))
               (∀ $n (Ht (&>= $n $0) (Ap $Fk $g $n) $v (&= $v (Fact $n))))))
      "因此我们假设"
      (MB (∀ $n (Ht (&>= $n $0) (Ap $g $n) $v (&= $v (Fact $n)))))
      "然后需要证明"
      (MB (∀ $n (Ht (&>= $n $0) (Ap $Fk $g $n) $v (&= $v (Fact $n)))))
      "我们用" (RN "&forall;I") "来实例化" $n ". 然后应用两次" (RN "Ht-beta")
      ", 以便把" $Fk "应用于它的参数. 因此只需证明"
      (MB (Ht (&>= $n $0) (If (&= $n $0) $1 (&mul $n (@ (Ap $g (@ (&- $n $1))))))
              $v (&= $v (Fact $n)))))
   ((Exercise #:id "e-9.2")
    "证明上面的三元组, 从而完成这个证明.")
   (H2. "案例研究: 带帮助的栈" #:id "sec-10")
   (P "在本章中, 我们描述如何实现一个带" (Em "帮助") " (也称为" (Em "合作")
      ") 的并发栈并给出它的规约. 这是一个较长的案例研究, "
      "因此我们不详细给出证明, 而只是概述论证并说明要点, 细节相信读者能够补全. "
      "我们希望这个数据结构在并发环境中有用, 并且允许线程之间传递数据: "
      "一些线程可以添加元素, 另一些线程可以移除元素. "
      "因此, 对任何一个线程来说, 这个数据结构看起来都不像一个栈, "
      "即不遵守先进后出的规则. 相反, 从每个线程的角度看, "
      "这个共享的数据结构表现为一个无结构的包 (bag). "
      "从全局的角度看, 这个数据结构表现为一个栈, 而且, "
      "如果只有一个线程使用它, 它就表现为一个栈. "
      "不过, 我们在本章中给出的规约只是一个包的规约, 其中的元素满足给定的谓词. 在"
      (Ref "sec-13.3")
      "中我们讨论一种规约技术, 它可以用来给出更强的规约, "
      "使我们能够更精确地追踪被压入和弹出的元素{原注: 这样一个更强的规约可以在"
      (Href "https://iris-project.org/pdfs/2017-case-study-concurrent-stacks-with-helping.pdf"
            "https://iris-project.org/pdfs/2017-case-study-concurrent-stacks-with-helping.pdf")
      "中找到.}.")
   (P (B "实现 ")
      "我们要实现的抽象数据类型是栈. 因此它有两个操作, push和pop. "
      "我们的数据结构的主要复杂之处在于, push和pop必须是线程安全的. "
      "达到这一点的一种办法是用一个锁来保护对栈的访问, "
      "但当许多线程想要并发地修改栈时, 这种做法粒度太粗, 也太慢.")
   (P "我们改用栈的一种细粒度实现: 它乐观地尝试在不加锁的情况下操作栈, "
      "然后用比较并设置原语来检查是否有其他线程干扰 -- "
      "如果有其他线程干扰, 操作就重新开始. "
      "如果许多线程并发地操作栈, 那么很可能其中一些线程会试图压入元素, "
      "而另一些线程试图弹出元素. 在这种情况下, "
      "我们可以省去真正把元素添加到栈中再立即把它移除的过程. "
      "我们只需把它从一个线程直接传递给另一个线程.")
   (P "这是通过引入一个供线程沿之通信的" (Em "旁路通道")
      "来实现的. 于是, 如果一个线程试图从栈中取得一个元素, "
      "它会先检查旁路通道中是否有一个元素 (我们称之为一个" (Em "提议")
      "). 如果有, 它就接受这个提议; 如果没有, 想要取得元素的线程就改为试图从真正的栈中取得一个元素. "
      "想要压入元素的线程的行为是对偶的; 它会把自己的值暂时作为提议放到旁路通道上, "
      "以免必须去争夺主栈. 这一方案的想法是减少对主原子单元的争用, 从而提高性能. "
      "注意这意味着一个push操作" (Em "帮助") "一个pop操作完成 (反之亦然); "
      "因此我们称这种实现风格使用了" (Em "帮助") "或" (Em "合作")
      "{原注: 在实践中, 旁路通道和帮助的实现要更复杂, "
      "但为了说明验证带帮助的实现所面临的挑战, 这种简单形式的帮助就足够了.}.")
   (H3* "提议的邮箱" #:id "sec-10.1")
   (P "如上所述, 我们将在栈的实现中使用一个旁路通道. "
      "这个旁路通道可以单独实现并给出规约, 这正是我们现在要做的. "
      "旁路通道有以下操作:"
      (Ol (Li "可以用一个初始值" (Em "创建") "一个提议.")
          (Li "可以" (Em "接受") "一个提议, 把提议标记为已被接受, 并返回其底层的值.")
          (Li "提议一旦创建, 就可以被" (Em "撤回")
              ", 这将阻止任何人接受这个提议, 并把底层的值返回给该线程.")))
   (P "当然, 所有这些操作都必须是线程安全的. 也就是说, "
      "必须能够安全地让多个线程同时尝试接受一个提议, "
      "必须能够在一个提议正被接受时撤回它, 等等. "
      "我们选择把一个提议表示为一个元组, 由提议所含的实际值和一个指向整数的引用组成. "
      "底层的整数可以取三个值之一: 0, 1或2. 形如" (tu0 $v $ell) "且"
      (&\|-> $ell $0) "的提议处于初始状态, 此时还没有人尝试接受它, 它也没有被撤回. "
      "有人可以尝试接受这个提议, 在这种情况下他们会用一个" $CAS "把" $ell
      "从0切换到1, 从而使提议进入已接受状态, 即" (tu0 $v $ell) "且"
      (&\|-> $ell $1) ". 撤回几乎完全相同, 只是不从0切换到1, 而是切换到2.")
   (P "由于撤回和接受一个提议都要求提议处于初始状态, "
      "因此恰好只有一次接受或一次撤回能够成功, 不可能有别的情况. "
      "因此, 刻画上述协议的状态转移系统如下所示."
      (Center
       `(svg ((width "300") (height "160") (viewBox "0 0 300 160"))
             (defs () (marker ((id "arr10") (markerWidth "8") (markerHeight "8") (refX "7") (refY "4") (orient "auto"))
                              (path ((d "M0,0 L8,4 L0,8 z") (fill "black")))))
             (circle ((cx "60") (cy "85") (r "25") (fill "none") (stroke "black")))
             (circle ((cx "240") (cy "30") (r "25") (fill "none") (stroke "black")))
             (circle ((cx "240") (cy "135") (r "25") (fill "none") (stroke "black")))
             (path ((d "M78,67 Q130,10 214,30") (fill "none") (stroke "black") (marker-end "url(#arr10)")))
             (path ((d "M78,103 Q130,155 214,135") (fill "none") (stroke "black") (marker-end "url(#arr10)")))
             ,(:math 60 85 #:w 50 (tu0 $hole $0))
             ,(:math 240 30 #:w 50 (tu0 $hole $1))
             ,(:math 240 135 #:w 50 (tu0 $hole $2))
             (text ((x "140") (y "22") (text-anchor "middle") (font-size "14")) "accept")
             (text ((x "140") (y "152") (text-anchor "middle") (font-size "14")) "revoke"))))
   (P "三个方法的代码如下."
      (MB (Tab "right left"
               (list (: $mk_offer $defeq) (Lam $v (tu0 $v (Alloc $0))))
               (list (: $revoke_offer $defeq)
                     (: $lambda $v $. (Prog (split2 $let:k (&:= $u (Proj $1 $v)) $in:k)
                                            (split2 $let:k (&:= $s (Proj $2 $v)) $in:k)
                                            (If (CAS $s $0 $2) (Some $u) $None))))
               (list (: $accept_offer $defeq)
                     (: $lambda $v $. (Prog (split2 $let:k (&:= $u (Proj $1 $v)) $in:k)
                                            (split2 $let:k (&:= $s (Proj $2 $v)) $in:k)
                                            (If (CAS $s $0 $1) (Some $u) $None))))))
      "{译注: 原文的accept_offer漏掉了参数" (: $lambda $v $.) ", 这里补上.}")
   (P "提出一个提议, 立即撤回它, 并在撤回成功时返回其值, "
      "这一模式足够常见, 因此可以把它封装成一个称为" (Em "邮箱")
      "的抽象. 其想法是, 一个邮箱围绕一个包含提议的底层单元来构建, "
      "并提供两个函数: 一个短暂地放出一个新提议然后撤回它, "
      "另一个检查是否有这样一个提议. 代码如下所示. "
      "注意它与上面三个方法在风格上的一点小差别. 创建邮箱时, "
      "它并不返回底层的存储, 而是返回两个操纵这一存储的闭包. "
      "这简化了在栈中使用邮箱的过程, 因为在那里我们一次只有一个邮箱, "
      "但除此之外这并不是什么重要的差别."
      (MB (Prog (: $mailbox $defeq (Lam_ (split2 $let:k (&:= $r (Alloc $None)) $in:k)))
                (Ind 4 (pare
                        (: (pare (Tab "left left"
                                      (list (: $lambda $v $.)
                                            (split2 $let:k (&:= $off (Ap $mk_offer $v)) $in:k))
                                      (list "" (Seq (Store $r (Ap $Some $off))
                                                    (Ap $revoke_offer $off)))))
                           $cm
                           (pare (Tab "left left"
                                      (list (: $lambda $_ $.)
                                            (split2 $let:k (&:= $offopt (Deref $r)) $in:k))
                                      (list "" (Ind 1 (split2 $match:k $offopt $with:k)))
                                      (list "" (Ind 2 (split2 $None $=> $None)))
                                      (list "" (Ind 1 (split2 $\| (Ap $Some $x) $=> (Ap $accept_offer $x))))
                                      (list "" (Ind 1 $end:k)))))))))
      "我们把元组的第一部分称为put方法, 第二部分称为get方法. "
      "注意在实际的实现中, 我们可以根据争用情况, 在put方法中提出提议和撤回提议之间插入一个短暂的延迟, "
      "这样其他线程就有更多机会接受它. 注意如果另一个线程接受了提议, put方法将返回"
      $None ", 否则返回" (Ap $Some $v) ".")
   (H3* "栈的实现" #:id "sec-10.2")
   (P "提议的实现就绪之后, 我们就可以编写并发栈的方法了. "
      "如上所述, 我们将使用邮箱作为提议的旁路通道. pop方法将用get方法检查旁路通道中是否有一个提议, "
      "而push方法将用put方法临时提出一个提议, 并检查所得的值, 看提议是否被接受. "
      "栈的代码如下. 注意这里的写法也与邮箱的风格类似, "
      "用一个构造函数返回两个对应于各操作的闭包, 而不是让各操作分别接受一个栈作为参数."
      (MB (Prog (: $stack $defeq (: $lambda $_ $.))
                (Ind 3 (split2 $let:k (&:= $mb (Ap0 $mailbox)) $in:k))
                (Ind 3 (split2 $let:k (&:= $put (Proj $1 $mb)) $in:k))
                (Ind 3 (split2 $let:k (&:= $get (Proj $2 $mb)) $in:k))
                (Ind 3 (split2 $let:k (&:= $r (Alloc $None)) $in:k))
                (Ind 3 (pare
                        (Prog (split2 $rec:k (&:= $pop (split2 $match:k (Ap0 $get) $with:k)))
                              (Ind 5 (split2 $None $=> (split2 $match:k (Deref $r) $with:k)))
                              (Ind 9 (split2 $None $=> $None))
                              (Ind 8 (split2 $\| (Ap $Some $hd) $=> (split2 $let:k (&:= $h (Proj $1 $hd)) $in:k)))
                              (Ind 13 (split2 $let:k (&:= $t (Proj $2 $hd)) $in:k))
                              (Ind 13 (split2 $if:k (CAS $r (Ap $Some $hd) $t)))
                              (Ind 13 (split2 $then:k (Ap $Some $h)))
                              (Ind 13 (split2 $else:k (Ap0 $pop)))
                              (Ind 8 $end:k)
                              (Ind 4 (split2 $\| (Ap $Some $x) $=> (Ap $Some $x)))
                              (Ind 4 (: $end:k (Mo ",")))
                              (split2 $rec:k (&:= $push (split2 $match:k (Ap0 $put) $with:k)))
                              (Ind 5 (split2 $None $=> $unit))
                              (Ind 4 (split2 $\| (Ap $Some $n) $=> (split2 $let:k (&:= $r^ (Deref $r)) $in:k)))
                              (Ind 9 (split2 $let:k (&:= $r^^ (SomeP $n $r^)) $in:k))
                              (Ind 9 (split2 (If (CAS $r $r^ $r^^) $unit (Ap0 $push))))
                              (Ind 4 $end:k)))))))
   (H3* "包规约" #:id "sec-10.3")
   (P "出于上面说明的原因, 并发栈的规约只刻画栈作为一个" (Em "包")
      "的行为. 特别地, 插入的顺序在规约中没有体现. 栈的规约将与"
      (Ref "e-8.40") "中的包规约十分相似, 因此它将由一个任意的谓词" Φ
      "参数化. 注意由于我们用高阶函数编写了栈, stack方法的规约将涉及嵌套的Hoare三元组, 就像我们在"
      (Ref "sec-4.3") "中见过的那样."
      (MB (: $forall Φ $. (Lines (cur0 $True) (Ind 1 (Ap0 $stack)) (StackSpec)))))
   (P "这个规约的证明并不直接验证它, 而是依赖于几条验证提议和邮箱行为的辅助引理. "
      "通过证明这些简单的子引理, 并发栈的验证就可以尊重我们像上面那样隔离出邮箱所构建的抽象边界.")
   (H3* "验证提议" #:id "sec-10.4")
   (P "验证提议的核心是准确地编码上一节描述的转移系统. 这种编码与我们之前在"
      (Ref "sec-8") "中见过的转移系统的编码十分相似.")
   (P "具体来说, 提议将由一个命题stages来支配, 它编码提议处于三种可能中的哪一种状态. "
      "需要幽灵状态来保证某些转移只对拥有该提议" (Em "所有权")
      "的线程才是可能的. 为此, 我们使用单元素集合上的独占资源代数 ("
      (Ref "e-8.18") "). 我们写" $Ex
      "表示这个资源代数唯一的有效元素. 这个元素将充当一个令牌, "
      "赋予其拥有者从初始状态转移到撤回状态的权利. 编码这个转移系统的命题是"
      (MB (&def= (Stages $gamma $v $ell)
                 (&disj (@ (&* (app Φ $v) (&\|-> $ell $0)))
                        (&\|-> $ell $1)
                        (@ (&* (&\|-> $ell $2) (Tok $gamma)))))))
   (P "定义了这个命题之后, 表示谓词is_offer就触手可及了. "
      "一个提议是一个序对, 由一个包含整数的位置和一个值 (即被提议的值) 组成. "
      "由于多个线程将共享对该提议的访问, 我们使用一个不变式."
      (MB (&def= (IsOffer $gamma $v)
                 (∃ $v^ $ell (&* (&= $v (tu0 $v^ $ell))
                                 (∃ $iota (Inv (Stages $gamma $v^ $ell) $iota)))))))
   (P "注意这两个命题都由一个幽灵名字" $gamma "参数化. 每个" $gamma
      "都应当唯一地对应于一个提议, 并代表提议的创建者对它所拥有的所有权, "
      "即撤回它的权利. 这一点体现在mk_offer的规约中:"
      (MB (∀ $v (Ht (app Φ $v) (app $mk_offer $v) $u
                    (∃ $gamma (&* (Tok $gamma) (IsOffer $gamma $u))))))
      "它读作: 调用mk_offer会分配一个提议, " (Em "同时") "返回" (Tok $gamma)
      ", 后者代表撤回提议的权利. " $Ex
      "代表撤回提议的权利这一事实, 可以从revoke_offer的规约中看出:"
      (MB (: $forall $gamma $cm $v $.
             (Ht (&* (IsOffer $gamma $v) (Tok $gamma)) (app $revoke_offer $v)
                 $u (NoneOrSome $u)))))
   (P "accept_offer的规约与之类似, 只是它不要求拥有" (Tok $gamma)
      ". 这是因为多个线程可能调用" (Code "accept_offer")
      ", 尽管它只会有一次成功返回."
      (MB (: $forall $gamma $cm $v $.
             (Ht (IsOffer $gamma $v) (app $accept_offer $v) $u (NoneOrSome $u))))
      "这些规约的证明基于我们到目前为止所学的内容, 是完全直接的, 因此留给读者.")
   (H3* "验证邮箱" #:id "sec-10.5")
   (P "有了提议的规约, 我们就可以用它们来给出并证明邮箱的规约. "
      "由于创建邮箱返回一个闭包的序对, 邮箱的规约将涉及嵌套的Hoare三元组."
      (EqL 48 (Lines (cur0 $True)
                     (Ind 1 (Ap0 $mailbox))
                     (curb (: $u $.
                            (Tab "left"
                                 (list (: $exists $put $get $.))
                                 (list (&* (&= $u (tu0 $put $get)) $))
                                 (list (&* (∀ $v (Ht (app Φ $v) (app $put $v) $w (NoneOrSome $w))) $))
                                 (list (Ht $True (Ap0 $get) $w (NoneOrSome $w)))))))))
   (P "注意这个规约的证明完全不涉及提议的底层实现, 而只涉及上面描述的规约. "
      "在整个证明中, 我们维持一个不变式, 它支配着包含潜在提议的那个共享的可变单元. "
      "这个不变式强制要求: 当这个单元非空时, 它包含一个提议. 它看起来是这样的"
      (MB (&def= (IsMailbox $ell)
                 (&disj (&\|-> $ell $None)
                        (: $exists $v $gamma $.
                           (&* (&\|-> $ell (app $Some $v)) (IsOffer $gamma $v))))))
      "这刻画了上面描述的非形式的概念: 邮箱要么是空的, 要么包含一个提议. "
      "和上面一样, 我们不给出这个规约的证明, 而是留给读者.")
   (H3* "验证栈" #:id "sec-10.6")
   (P "现在我们转向栈本身的验证. 我们已经在上面给出了所需的规约, "
      "但为了方便读者, 在这里再重复一遍."
      (EqL 49 (: $forall Φ $. (Lines (cur0 $True) (Ind 1 (Ap0 $stack)) (StackSpec)))))
   (P "由于已经验证了邮箱, 在证明这个规约之前只需要做少量额外的准备. "
      "具体来说, 我们需要一个不变式来支配包含栈的那个共享内存单元. "
      "用来构成该不变式的谓词" (IsStack $v)
      "是通过守卫递归定义的, 即满足下式的唯一谓词"
      (MB (&def= (IsStack $v)
                 (&disj (&= $v $None)
                        (∃ $h $t (&* (&= $v (SomeP $h $t)) (app Φ $h)
                                     (Later (IsStack $t)))))))
      "它说明给定列表中的所有元素都满足谓词" Φ
      ". 定义了这个谓词之后, 就可以直接定义一个断言, 强制要求某个位置指向一个栈."
      (MB (&def= (StackInv $ell) (∃ $v^ (&* (&\|-> $ell $v^) (IsStack $v^))))))
   (P "在证明栈的规约的过程中, 我们将分配一个包含这个断言的不变式. "
      "有了这些, 现在就可以着手证明这个规约了.")
   (P "开始证明时, 我们多次使用" (RN "Ht-let")
      "规则, 然后使用内存分配规则以及邮箱的规约, 于是最终需要证明"
      (MB (Lines (cur0 (&\|-> $r $None)) (Ind 1 (tu0 $pop $push)) (StackSpec)))
      "其中" (tu0 $pop $push) "是stack方法体中的两个方法. "
      "我们应当在这样一个上下文中证明它, 其中有"
      (MB (Tab "left"
               (list (∀ $v (Ht (app Φ $v) (app $put $v) $w (NoneOrSome $w))))
               (list (: (Ht $True (Ap0 $get) $w (NoneOrSome $w)) (Mo ",")))))
      "即邮箱的规约. 在验证这些规约之前, 我们先分配一个包含stack_inv的不变式, 这是可以做到的, 因为"
      (&\|-> $r $None) "蕴涵stack_inv. 做完这一步后, 我们来验证第一个方法, "
      "第二个留给读者. 也就是说, 我们来证明"
      (MB (Ht $True (Ap0 $pop) $v (NoneOrSome0 $v)) ",")
      "其中pop当然是stack返回的序对中的第一个方法. "
      "回忆一下, 我们是在一个带有stack_inv以及上面put和get方法的两个规约的上下文中验证它的.")
   (P "由于我们在证明一个递归函数的正确性, 我们用Löb归纳来进行, 假设"
      (MB (Later (Ht $True (Ap0 $pop) $v (NoneOrSome0 $v))) "."))
   (P "利用get方法的规约, 我们考虑两种情形. 如果" (Ap0 $get) "的结果是"
      (Ap $Some $x) ", 我们就完成了, 因为get的规约恰好给出了我们需要的东西. "
      "这对应于这样的事实: 如果旁路通道上有一个提议, 那么我们可以直接接受它并完成. "
      "否则" (Ap0 $get) "的结果是" $None
      ", 我们需要使用不变式来继续证明. 因此我们打开不变式stack_inv以读取"
      (Deref $r) ", 之后根据stack_inv谓词的定义, 我们需要考虑两种情形. 如果栈是空的 ("
      (&\|-> $r $None) "), 我们就完成了, 因为栈是空的, 于是我们返回" $None
      "来表明这一点. 否则我们知道" $r "指向一个序对, 其中" Φ "对" $h "成立, 而" $t
      "满足" (Later (StackInv $t)) ". 为了继续, 我们需要再次打开不变式, "
      "然后再次考虑两种情形."
      (Ul (Li "如果此时" (&\|-> $r $None) ", 那么" $CAS
              "失败, 我们直接使用Löb归纳假设继续.")
          (Li "否则, " (&\|-> $r (SomeP $h^ $t^)) ", 其中" (app Φ $h^) "和"
              (Later (StackInv $t^)) "成立. 如果序对" (tu0 $h^ $t^) "等于"
              (tu0 $h $t) ", 那么" $CAS "成功, 我们就完成了, 因为" (app Φ $h)
              "成立, 并且由于" (StackInv $t) "成立, 我们可以关闭不变式. 否则" $CAS
              "失败, 我们同样由Löb归纳假设完成.")))
   (H2. "案例研究: 票锁" #:id "sec-11")
   (P "我们已经在" (Ref "sec-8.6") "中看到了一个基本自旋锁的规约. "
      "然而, 基本的自旋锁很容易导致线程饥饿. 即便在对调度器作非常强的公平性假设的情况下, "
      "一个线程也可能被无限期地拒绝进入由锁保护的临界区. "
      "这在某些应用中也许可以接受, 但在另一些应用中是不可取的. " (Em "票锁")
      "是一种更精细的自旋锁, 它记录访问临界区的请求顺序. "
      "它通过维护两个表示队列位置的计数器来做到这一点. "
      "第一个计数器是下一个可以进入临界区的队列位置, 第二个是客户端在队列中的位置. "
      "获取锁时, 客户端首先通过递增第二个计数器 (原子地, 使用"
      (Em "原子取加") "操作" $FAA ") 在队列中取得一个位置 (一张" (Em "票")
      "). 然后它一直等待, 直到轮到它进入临界区. "
      "释放锁时, 第一个计数器被递增, 以便让其他等待中的客户端获取锁.")
   (P "因此这类锁的行为就像一个" (Em "先进先出")
      "的队列. 这意味着试图获取锁的线程将按照它们请求的顺序, 更准确地说, "
      "按照它们取得票的顺序获得锁. 然而, 我们在本章中给出的票锁规约并不表达这一性质. "
      "事实上, 我们给票锁的规约与" (Ref "e-8.38")
      "中给自旋锁的规约相同. 公平性是一种" (Em "活性")
      "性质, 并且实际上是系统的一个全局性质, 即不是单个方法的性质, "
      "而这里所介绍的Iris只允许对安全性性质进行推理.")
   (H3* "原子取加操作" #:id "sec-11.1")
   (P "我们给编程语言添加一个原子取加操作, 其形式为" (Ap $FAA $ell $n)
      ", 其中" $ell "是一个存储整数的位置, " $n "是一个整数. "
      "直觉上, 这个原子操作原子地把" $n "加到存储在" $ell
      "中的值上, 并返回操作之前存储在" $ell "中的值. "
      "这一直觉由下面的证明规则刻画:"
      (MB (Rule "Ht-FAA"
                (Ht (Later (&\|-> $ell $n)) (Ap $FAA $ell $m) $u
                    (&* (&= $u $n) (&\|-> $ell (@ (&+ $n $m))))))))
   (H3* "设置" #:id "sec-11.2")
   (P "票锁有三个方法: 用于创建新票锁的newLock, 以及分别用于获取和释放锁的acquire和release. "
      "此外, 还有一个由acquire方法使用的辅助方法wait. "
      "为了让验证更易读, 我们把它写成一个单独的公开方法."
      (MB (Tab "right left"
               (list (: (split2 $let:k (Ap $newLock $unit)) $=)
                     (tu0 (Alloc $0) (Alloc $0)))
               (list (: (split2 $let:k (Ap $acquire $l)) $=)
                     (Let $o (Ap $FAA (@ (Proj $2 $l)) $1) (Ap $wait $o $l)))
               (list (: (split2 $let:k (Ap $wait $n $l)) $=)
                     (split2 $let:k (&:= $o (Deref (@ (Proj $1 $l)))) $in:k))
               (list "" (If (&= $o $n) $unit (Ap $wait $n $l)))
               (list (: (split2 $let:k (Ap $release $l)) $=)
                     (Store (@ (Proj $1 $l)) (&+ (Deref (@ (Proj $1 $l))) $1))))))
   (P "如上所述, 这个锁使用两个可变的计数器: 第一个记录当前谁被允许获取锁, "
      "从而访问由它保护的资源; 第二个记录下一张要发给线程的票. 我们分别称它们为"
      (Em (B "o") "wner") "和" (Em (B "n") "ext") ".")
   (P "在acquire方法中, 我们首先试图取得一张票. 这就是前两行的用意. "
      "然而由于另一个线程可能同时试图取得一张票, 我们需要使用" $FAA
      "来原子地递增计数器, 以取得队列中的一张票. 然后我们用wait方法等待轮到我们访问由锁保护的资源.")
   (P "wait方法" (Em "等待") ", 直到轮到给定的客户端进入临界区. "
      "注意这个方法不需要使用任何同步原语, 因为只有获取了锁的线程才应当释放它, "
      "因此" $n "的值一旦变为" $n "就不会再改变; 这就是票锁模块的所有方法所维持的不变式.")
   (P "类似地, 释放锁 (release方法) 时我们也不需要使用同步原语. "
      "只有处于临界区中的方法才会递增第一个计数器, 因此在读取它的值和写入它之间不会有干扰.")
   (P "正如引言中提到的, 我们可以给这个锁与自旋锁相同的规约. "
      "唯一的增加是wait方法的规约, 以及它所用的辅助断言issued."
      (MB (Prog (: $exists (&: $isLock (&-> $GhostName $Val $Prop $Prop)) $.)
                (: $exists (&: $locked (&-> $GhostName $Prop)) $.)
                (Red (: $exists (&: $issued (&-> $GhostName $Val $Prop)) $.))
                (Ind 2 (: $forall (&cm $P $v $gamma) $.
                          (&=> (IsLock $v $P $gamma) (Pers (IsLock $v $P $gamma)))))
                (: $conj (Ind 1 (∀ $gamma (&=> (&* (Locked $gamma) (Locked $gamma)) $False))))
                (: $conj (Ind 1 (∀ $gamma (&=> (&* (Issued $gamma $n) (Issued $gamma $n)) $False))))
                (: $conj (Ind 1 (∀ $P (Ht $P (Ap $newLock $unit) $v (∃ $gamma (IsLock $v $P $gamma))))))
                (Red (: $conj (Ind 1 (: $forall (&cm $P $v $gamma $n) $.
                                        (Ht (&* (IsLock $v $P $gamma) (Issued $gamma $n))
                                            (appl $wait $n $v) $_post (&* $P (Locked $gamma)))))))
                (: $conj (Ind 1 (: $forall (&cm $P $v $gamma) $.
                                   (Ht (IsLock $v $P $gamma) (app $acquire $v)
                                       $_post (&* $P (Locked $gamma))))))
                (: $conj (Ind 1 (: $forall (&cm $P $v $gamma) $.
                                   (Ht (&* (IsLock $v $P $gamma) $P (Locked $gamma))
                                       (app $release $v) $_post $True)))))))
   (P "抽象谓词" (IsLock $v $P $gamma) "表示值" $v
      " (由两个位置组成的序对) 是一个票锁, 它用与" $gamma
      "相关联的幽灵资源保护着由谓词" $P "描述的资源. 和以前一样, isLock谓词是持续的, "
      "因此不同的线程可以同时使用这个锁.")
   (P "我们先定义所需的资源代数, 不变式和谓词, 再解释我们的选择. 我们使用的资源代数是"
      (app $Auth (&c* (_ (app $ExRA $NN) (Mo "?")) (@ (app $Pfin $NN))))
      ". 这个资源代数的所有构造都已在" (Ref "sec-8.4")
      "中介绍过. 我们在证明中将使用的锁不变式是:"
      (MB (Tab "right left"
               (list (&= $LI (: $exists $o $cm $n $.
                                (&* (&\|-> $ell_o $o) (&\|-> $ell_n $n)
                                    (Own (Full $o $tickets) $gamma))))
                     "")
               (list (: $* (pare (&disj (&* (Own (Frag $o $empty) $gamma) $P)
                                        (Own (Frag $epsilon (setE $o)) $gamma))))
                     (Mo ".")))))
   (P "有了它, 我们按如下方式定义isLock, locked和issued谓词 (其中" $Emask
      "是某个选定的无限的不变式名字集合)"
      (MB (Tab "right left"
               (list (IsLock $v $P $gamma)
                     (: $= (: $exists (&cm $ell_o $ell_n) $cm (&in $iota $Emask) $.
                              (&* (&= $v (tu0 $ell_o $ell_n)) (Inv $LI $iota)))))
               (list (Locked $gamma) (: $= (∃ $o (Own (Frag $o $empty) $gamma))))
               (list (Issued $gamma $n) (: $= (Own (Frag $epsilon (setE $n)) $gamma))))))
   (P "我们的锁不变式记录owner和next两个计数器的值. 由于在使用锁的过程中它们会改变, "
      "因此需要被存在量化. 我们的资源代数中的独占构造表达了这样的事实: "
      "在任何给定时刻只允许一个线程获取或持有锁. 此外, 不变式持有一份权威的幽灵状态, "
      "它既包含owner计数器的值, 也包含一个自然数的子集. 这个集合记录哪些票已经发出. "
      "需要把权威构造和独占构造结合起来, 才能在合并幽灵状态的不同部分时推出相应的值相等. "
      "不变式中的析取直觉上描述的是锁当前是否被获取. 如果左边的析取项成立, "
      "那么持有票号" $o "的线程被允许获取锁, 但还没有这样做. "
      "这也是为什么在这种情况下锁持有谓词" $P "的原因. 如果右边的析取项成立, "
      "那么锁被持有票号" $o "的线程持有.")
   (P "谓词" (Locked $gamma) "表示与幽灵名字" $gamma
      "相关联的锁当前被某个票号锁住. 谓词" (Issued $gamma $n) "说明票号" $n
      "已经发出. 这两个谓词对应于不变式中析取的两边. 其背后的直觉是: "
      "当我们知道locked或issued之一时, 就可以推出析取的另一边当前一定在不变式中, "
      "因为否则合成将是无效的.")
   (H3* "证明" #:id "sec-11.3")
   (P "规约中有五项证明义务. 前三项直接由所选资源代数的性质和相关谓词的定义导出. "
      "isLock谓词是持续的, 因为它是两个持续命题的分离合取. "
      "locked谓词不可复制, 这是由于使用了我们的资源代数中的独占部分. "
      "最后, issued谓词也不可复制, 因为在我们的资源代数中, 两个集合的合成只有在它们不相交时才是有效的.")
   (H4* "newLock" #:id "sec-11.3.1")
   (P "第四项义务是newLock的规约, 因此它将包括幽灵状态和锁不变式的分配. "
      "我们需要证明下面的三元组:"
      (MB (Ht $P (Ap $newLock $unit) $v (∃ $gamma (IsLock $v $P $gamma))) ".")
      "由" (RN "Ht-beta") ", 只需证明:"
      (MB (Ht $P (tu0 (Alloc $0) (Alloc $0)) $v (∃ $gamma (IsLock $v $P $gamma))) ".")
      "我们首先对两处的" (Alloc $0) "各应用一次" (RN "Ht-bind-det")
      "规则. 然后分配幽灵状态"
      (Own (: (@ (Full $0 $empty)) $d* (Frag $0 $empty)) $gamma)
      ". 注意到"
      (&vdash (Own (: (@ (Full $0 $empty)) $d* (Frag $0 $empty)) $gamma)
              (&* (Own (Full $0 $empty) $gamma) (Own (Frag $0 $empty) $gamma)))
      ", 我们就得到了所需的两份幽灵状态. 加上前条件中的" $P
      "以及从两个" (Alloc $0) "得到的两个位置, 我们现在拥有了isLock谓词所需的全部资源, 于是完成.")
   (H4* "wait" #:id "sec-11.3.2")
   (P "下一项证明义务是wait的规约. 我们要证明:"
      (MB (Ht (&* (IsLock $v $P $gamma) (Issued $gamma $n)) (appl $wait $n $v)
              $_post (&* $P (Locked $gamma))))
      "这是一个递归定义, 因此我们使用" (Ref "e-7.4") "中的导出规则, 以及"
      (RN "Ht-beta") "和" (RN "Ht-csq") "规则. 这意味着我们假设:"
      (MB (Ht (&* (Later (IsLock $v $P $gamma)) (Later (Issued $gamma $n))) (appl $wait $n $v)
              $_post (&* $P (Locked $gamma))))
      "并需要证明"
      (MB (Ht (&* (IsLock $v $P $gamma) (Issued $gamma $n))
              (split2 $let:k (&:= $o (Deref (@ (Proj $1 $v)))) $in:k $..h)
              $_post (&* $P (Locked $gamma))))
      "展开isLock谓词, 我们得到具体的一对位置" (&cm $ell_o $ell_n)
      ", 可以用来代换" $v ". 此外, 我们可以把不变式移到上下文中. 在证明的余下部分, 我们用"
      $I "来指代" $LI ", 以使记号更简短. 现在我们使用" (RN "Ht-Proj")
      "规则, 接着使用" (RN "Ht-let-det") "和" (RN "Ht-bind-det") "规则, 中间后条件为"
      (cur0 (Bind $w (&disj (@ (&* (&= $w $n) (Locked $gamma) $P))
                            (@ (&* (&!= $w $n) (Issued $gamma $n))))))
      ". 因此我们首先需要看" (Deref $ell_o) "求值为什么. 为此, 我们需要用"
      (RN "Ht-inv-open") "规则打开不变式, 因为它持有我们所需的" (&\|-> $ell_o $o)
      "这一信息. 然后我们按" (&= $n $o) "是否成立分情况讨论. 在" (&!= $n $o)
      "的情形中, 我们需要证明:"
      (MB (&vdash (Inv $I $iota)
                  (Ht (&* (Later $I) (&!= $n $o) (Issued $gamma $n)) (Deref $ell_o) $w
                      (&* (@ (&disj (@ (&* (&= $w $n) (Locked $gamma) $P))
                                    (@ (&* (&!= $w $n) (Issued $gamma $n)))))
                          (Later $I)))))
      "现在我们可以使用" (RN "Ht-load")
      "规则, 并选择证明后条件中析取的右边, 因为这一信息可以直接从前条件中得到. 在"
      (&= $n $o) "的情形中, 我们需要证明:"
      (MB (&vdash (Inv $I $iota)
                  (Ht (&* (Later $I) (&= $n $o) (Issued $gamma $n)) (Deref $ell_o) $w
                      (&* (@ (&disj (@ (&* (&= $w $n) (Locked $gamma) $P))
                                    (@ (&* (&!= $w $n) (Issued $gamma $n)))))
                          (Later $I)))))
      "我们同样从" (RN "Ht-load")
      "规则开始. 在这种情形中, 我们需要证明析取的左边. 现在我们可以拆开issued和"
      $I ", 并用" $o "替换" $n ". 我们现在拥有的这几份幽灵状态, "
      "只有在前条件中不变式的析取左边当前为真时, 其合成才是有效的, 即我们得到:"
      (MB (&* (&\|-> $ell_o $o) (&\|-> $ell_n $n) (Own (Full $o $tickets) $gamma)
              (Own (Frag $o $empty) $gamma) $P (Own (Frag $epsilon (setE $o)) $gamma)))
      "现在我们可以重新建立不变式, 这一次用的是析取右边的资源. 这样剩下的是: "
      (&* (Own (Frag $o $empty) $gamma) $P) ", 这恰好就是后条件"
      (&* (Locked $gamma) $P) "所需要的.")
   (P "此时剩下的证明义务是:"
      (MB (&vdash (Inv $I $iota)
                  (Ht (&disj (@ (&* (&= $o $n) (Locked $gamma) $P))
                             (@ (&* (&!= $o $n) (Issued $gamma $n))))
                      (If (&= $n $o) $unit (Ap $wait $n $l))
                      $_post (&* $P (Locked $gamma)))))
      "由于前条件是一个析取, 我们将证明这个三元组两次, 分别假设析取的左边和右边. "
      "如果假设析取的左边, 我们需要证明:"
      (MB (&vdash (Inv $I $iota)
                  (Ht (&* (&= $o $n) (Locked $gamma) $P)
                      (If (&= $n $o) $unit (Ap $wait $n $l))
                      $_post (&* $P (Locked $gamma)))))
      "由于前条件给出了if语句的结果, 我们可以直接使用" (RN "Ht-If-True")
      ", 并注意到后条件直接由我们的假设得出, 于是完成. 假设右边, 我们需要证明:"
      (MB (&vdash (Inv $I $iota)
                  (Ht (&* (&!= $o $n) (Issued $gamma $n))
                      (If (&= $n $o) $unit (Ap $wait $n $l))
                      $_post (&* $P (Locked $gamma)))))
      "同样, 前条件给出了if的结果, 因此我们可以使用" (RN "Ht-If-False")
      "规则, 最后需要对递归调用wait进行推理. 这个三元组与我们最外层的假设吻合, "
      "因此我们应用归纳假设 (" (Em "即") (Ref "e-7.4")
      "中规则的前提这一假设), 于是完成.")
   (H4* "acquire" #:id "sec-11.3.3")
   (P "有了wait的规约, 我们现在可以证明acquire的规约了. 我们需要证明下面的三元组:"
      (MB (Ht (IsLock $v $P $gamma) (app $acquire $v) $_post (&* $P (Locked $gamma))))
      "由于acquire在内部使用了wait, 这个规约的证明将用到wait的规约. "
      "注意两个规约的后条件完全相同. 这意味着我们的证明直觉上就是: "
      "从当前的前条件出发, 到达调用wait处wait的前条件, 因为这时就可以应用它的规约而完成证明.")
   (P "我们以与wait相同的方式开始, 因为这里处理的同样是一个递归定义. 于是我们假设:"
      (MB (Ht (Later (IsLock $v $P $gamma)) (app $acquire $v) $_post (&* $P (Locked $gamma))))
      "并要证明:"
      (MB (Ht (IsLock $v $P $gamma)
              (Let $o (Ap $FAA (@ (Proj $2 $v)) $1) (Ap $wait $o $v))
              $_post (&* $P (Locked $gamma))))
      "展开isLock谓词, 我们得到具体的一对位置" (&cm $ell_o $ell_n)
      ", 可以用来代换" $v ". 此外, 我们可以把不变式移到上下文中. 现在我们使用"
      (RN "Ht-let-det") "和" (RN "Ht-Proj") ". 这意味着我们现在需要证明:"
      (MB (&vdash (Inv $LI $iota) (Ht $True (Ap $FAA $ell_n $1) $o (Issued $gamma $o)))))
   (P "由于" $FAA "是原子的, 我们可以打开不变式. 我们可以使用" (RN "Ht-FAA")
      "规则. 此时我们得到" (&\|-> $ell_n (&+ $n $1)) ", 其中" $n
      "是我们打开不变式时" $ell_n "的值. 现在我们可以把权威幽灵状态从"
      (Full $o $tickets) "更新为"
      (: (Full $o (&union $tickets (setE $n))) $d* (Frag $empty (setE $n)))
      ". 做并集运算恰好给出了再次关闭不变式所需的资源. 此外, 剩下的幽灵状态"
      (Frag $empty (setE $n)) "恰好就是" (Issued $gamma $n)
      ", 于是中间目标完成. 此时我们需要证明:"
      (MB (&vdash (Inv $LI $iota)
                  (Ht (Issued $gamma $n) (Ap $wait $n $v) $_post (&* $P (Locked $gamma)))))
      "这正是我们想要到达的地方, 以便应用wait的规约, 它处理了这种情形的其余部分.")
   (H4* "release" #:id "sec-11.3.4")
   (P "最后一项义务是release方法的规约. 我们需要证明下面的三元组:"
      (MB (Ht (&* (IsLock $v $P $gamma) (Locked $gamma) $P) (app $release $v) $_post $True) ".")
      "我们照常从" (RN "Ht-beta") "规则开始. 展开前条件中的isLock谓词, 我们得到两个具体的位置"
      $ell_o "和" $ell_n ", 因此可以用这两者组成的序对代换" $v ". 然后我们两次使用"
      (RN "Ht-Proj") "规则. 此时我们需要证明:"
      (MB (Ht (&* $LI (Locked $gamma) $P) (Store $ell_o (&+ (Deref $ell_o) $1)) $_post $True) ".")
      "现在我们对" (Deref $ell_o) "应用" (RN "Ht-bind-det")
      "规则. 为了对这个表达式进行推理, 我们需要存储在不变式中的信息. "
      "由于从一个位置读取是一个原子操作, 我们可以在这里打开不变式, 这将给我们"
      (MB (&* (&\|-> $ell_o $o) (&\|-> $ell_n $n) (Own (Full $o $tickets) $gamma)
              (@ (&disj (@ (&* (Own (Frag $o $empty) $gamma) $P))
                        (Own (Frag $epsilon (setE $o)) $gamma)))))
      "其中" $o "和" $n "是某些数{译注: 原文此处的集合写作"
      (setE (: $i $\| (: $0 $< $i $<= $n)))
      ", 与锁不变式的定义不符, 应为笔误.}. 既然现在有了" (&\|-> $ell_o $o)
      ", 我们就可以使用" (RN "Ht-load") "规则.")
   (P "展开" (Locked $gamma) "谓词, 我们得到" (Own (Frag $o^ $empty) $gamma)
      ", 其中" $o^ "是某个数. 由于它与权威的那份幽灵状态的合成必须是有效的, 我们得到"
      (&= $o $o^) ", 因此可以用其中一个代换另一个. 现在我们再次关闭不变式.")
   (P "然后我们绑定" (&+ $o $1) ", 使用" (RN "Ht-op") "规则, 剩下需要证明:"
      (MB (Ht (&* $LI (Own (Frag $o $empty) $gamma) $P) (Store $ell_o (@ (&+ $o $1))) $_post $True) "."))
   (P "此时我们可以再次打开不变式, 因为存储一个值是原子的. 和以前一样, "
      "这让我们能够访问所需的位置, 因此可以使用" (RN "Ht-store")
      "规则. 此外我们再次推出幽灵状态中的两个" $o "值必须相同. 除此之外, 我们可以看到我们有"
      (Own (Frag $o $empty) $gamma) ", 这意味着不变式的析取部分必须持有"
      (Own (Frag $epsilon (setE $o)) $gamma) ", 因为否则合成将是无效的.")
   (P "此时我们可以把"
      (MB (: (Own (Full $o $tickets) $gamma) $d* (Own (Frag $o $empty) $gamma)))
      "更新为"
      (MB (: (Own (Full (@ (&+ $o $1)) $tickets) $gamma) $d*
             (Own (Frag (@ (&+ $o $1)) $empty) $gamma))
          ",")
      "然后就可以用这两份幽灵状态连同" $P "再次关闭不变式.")
   (H3* "讨论" #:id "sec-11.4")
   (P "如前所述, 本章介绍的锁基于两个计数器. 在讲义的前面, 我们已经给出了计数器的不同规约, "
      "但票锁的实现和证明并没有利用这些规约, 而是直接涉及计数器的实现. "
      "因此它不是模块化的 -- 理想情况下, 我们应当能够相对于计数器模块的抽象规约来验证票锁. "
      "这一点将在接下来的" (Ref "sec-13") "中进一步讨论.")
   ))
