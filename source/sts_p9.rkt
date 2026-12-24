#lang racket
(provide sts_p9)
(require "sts_defs.rkt")
;local notation
(define $UPred (It "UPred"))
(define (UP M) (app $UPred M))
(define $UPM (UP $M))
(define $V:bar (OverBar $V:script))
(define $M:cal $M:script)
(define $preccurlyeq (Mo "&#x227C;"))
(define-infix* (&incl $preccurlyeq))
(define $na (tu0 $n $a))
(define $nb (tu0 $n $b))
(define $mb (tu0 $m $b))
(define (inP x P) (&in x P))
(define (Set. x p) (setI x p))
(define $x:X (&: $x $X))
(define $Px (app $P $x))
(define $Qx (app $Q $x))
(define $ab (&d* $a $b))
(define $Own:k (Sf "Own"))
(define (OwnG a) (app $Own:k a))
(define $eps (Mi "&varepsilon;"))
(define $Auth (It "Auth"))
(define $Ag (It "Ag"))
(define $Ex (It "Ex"))
(define $mono (Sf "mono"))
(define (Mono i) (app (_ $mono (_ $gamma i)) (_ $n i)))
(define (OwnR a) (Own a $gamma))
(define $PQ (Vd $P $Q))
(define $guarded (Rm "guarded"))
(define $iff:l (Mo "&#x27FA;"))
(define $SI (Rm "SI"))
(define (SI h) (app $SI h))
(define $progress (Rm "progress"))
(define $Val (It "Val"))
(define $Loc (It "Loc"))
(define $gheap (_ $gamma (Rm "heap")))
(define $gen (_ $gamma (Rm "en")))
(define $gdis (_ $gamma (Rm "dis")))
(define $ginv (_ $gamma (Rm "inv")))
(define $ExMap (Sf "ExMap"))
(define $GhostMap (Sf "GhostMap"))
(define $EGM (Sf "EGM"))
(define $=>gh (_ (Mo "&#x2907;") $gheap))
(define $eh (tu0 $e $h))
(define $e^h^ (tu0 $e^ $h^))
(define $Qv (app $Q $v))
(define $Qw (app $Q $w))
(define $Q^ (&prime $Q))
(define (pt v) (&\|-> $ell v))
(define (WpQ e) (Wp e $v $Qv))
(define (WpW e) (Wp e $w $Qw))
(define $E-N (&setminus $E:mask $N:ns))
(define $E12P (FUpd $E:mask_1 $E:mask_2 $P))
(define $EEP (FUpd $E:mask $E:mask $P))
(define $timeless (Sf "timeless"))
(define (Tl P) (app $timeless P))
(define $wsat (Sf "wsat"))
(define $iota:s (SetE $iota))
(define (En a) (Own a $gen))
(define (Dis a) (Own a $gdis))
(define (InvI P) (Inv P $iota))
(define $ag (Sf "ag"))
(define $uplus:s (Mo "&#x228E;" #:attr* '((largeop "false"))))
(define $NNfin (&fin $NN $iProp))
(define $Pow (app $P:script $NN))
(define $Powfin (app (^ $P:script (Rm "fin")) $NN))
(define $Later (Mo "&#x25B6;" #:attr* '((form "prefix") (lspace "0") (rspace "0.1em"))))
(define $falseB (&disj (Later $False) $P))
(define (step a b) (&~> a b))
(define $phi-v (app $phi $v))
(define $bigsep (Mo "&#8727;" #:attr* '((largeop "true") (mathsize "150%"))))
(define (RN* . x*)
  (apply Span (append (add-between (map RN (drop-right x* 1)) ", ")
                      (list "和" (RN (last x*))))))
(define (defcycle inner)
  (MB (Defs
       (list $iProp $:= $UPM)
       (list $M $:= (&c* (tu0 $Pow $uplus:s) (tu0 $Powfin $uplus:s)
                         (app $Auth (&fin $NN (app $Ag inner))))))))
(define sts_p9
  (list
   (H2. "Iris的模型" #:id "sec-9")
   (P "在花费了好几章讨论Iris的特性之后, 本章我们来更仔细地看看Iris的模型. 也就是说, "
      "我们讨论Iris的命题及其联结词是如何定义的. 不幸的是, Iris的完整模型相当繁复, "
      "彻底的讨论超出了本讲义的范围. 取而代之, 我们讨论一个没有非直谓不变量的简化模型 (在"
      (Ref "sec-9.1") "中), 然后勾勒将该简化模型扩展到能够处理非直谓不变量需要些什么 (在"
      (Ref "sec-9.2") "中).")
   (H3. "简化模型" #:id "sec-9.1")
   (P "Iris的模型由两个部分构成: " (Em "程序逻辑") "和" (Em "基础逻辑")
      ". 程序逻辑关心的是程序, 堆, 以及最弱前条件. 基础逻辑对于这些一无所知, 它只关心资源, 资源管理, 以及步索引. "
      "基础逻辑构成了一个简单的基础, 我们在其上构筑程序逻辑.")
   (H4. "基础逻辑" #:id "sec-9.1.1")
   (P "在前面的章节中, 我们一直在使用Iris命题的类型" $iProp ". 在Iris的模型中, " $iProp "得自于一个更一般的构造: "
      (Em "有单位元的资源代数" $M "上的均匀谓词") ", 记作" $UPM ". 如下文所解释的那样, 通过选取一个特定的有单位元的资源代数"
      $M ", 人们可以从" $UPM "得到" $iProp ".")
   (JHead "均匀谓词" $UPM)
   (P "类型" $UPM "由步索引和 (来自" $M "的) 资源上的谓词构成, 这些谓词对于步索引是向下封闭的, 对于资源是向上封闭的:"
      (MB (&:= $UPM
               (setI (&in $P (app $P:script (&cm $NN $M)))
                     (∀ (&in $na $P)
                        (∀ $m $b (&=> (&<= $m $n) (&incl $a $b) (&in $mb $P))))))
          ".")
      "蕴涵关系" $PQ "由以下定义给出"
      (MB (&:= (@ $PQ) (∀ $n $a (&=> (&in $a $V:bar) (&in $na $P) (&in $na $Q)))) ",")
      "而我们将各个联结词定义为:"
      (MB (Defs
           (list $phi $:= (Set. $na $phi))
           (list (&conj $P $Q) $:= (Set. $na (&conj (&in $na $P) (&in $na $Q))))
           (list (&disj $P $Q) $:= (Set. $na (&disj (&in $na $P) (&in $na $Q))))
           (list (∀ $x:X $Px) $:= (Set. $na (∀ $x:X (&in $na $Px))))
           (list (∃ $x:X $Px) $:= (Set. $na (∃ $x:X (&in $na $Px))))
           (list (&sep $P $Q) $:=
                 (Set. $na (∃ $a_1 $a_2 (&conj (&= $a (&d* $a_1 $a_2))
                                               (&in (tu0 $n $a_1) $P) (&in (tu0 $n $a_2) $Q)))))
           (list (&wand $P $Q) $:=
                 (Set. $na (∀ $m $b (&=> (&<= $m $n) (&in $ab $V:bar) (&in $mb $P) (&in (tu0 $m $ab) $Q)))))
           (list (Pers $P) $:= (Set. $na (&in (tu0 $n (&abs $a)) $P)))
           (list (Later $P) $:= (Set. $na (∀ (&< $m $n) (&in (tu0 $m $a) $P))))
           (list (BUpd $P) $:= (Set. $na (&~~> $a (setI $b (&in $nb $P)))))
           (list (OwnG $a) $:= (Set. $nb (&incl $a $b))))))
   (P (RI "可靠性") "有了均匀谓词的定义, 我们就可以证明在前面的章节中遇到过的许多规则:"
      (Rules
       (Rule "Refl" (Vd $P $P))
       (Rule "Trans" $PQ (Vd $Q $R) (Vd $P $R))
       (Rule "Pure" $phi (Vd $P $phi))
       (Rule "FromPure" (Vd $P $phi) (&=> $phi (@ $PQ)) $PQ)
       (Rule "AndElimL" (Vd (&conj $P $Q) $P))
       (Rule "AndElimR" (Vd (&conj $P $Q) $Q))
       (Rule "AndIntro" $PQ (Vd $P $R) (Vd $P (&conj $Q $R)))
       (Rule "OrIntroL" (Vd $P (&disj $P $Q)))
       (Rule "OrIntroR" (Vd $Q (&disj $P $Q)))
       (Rule "OrElim" (Vd $P $R) (Vd $Q $R) (Vd (&disj $P $Q) $R))
       (Rule "AllIntro" (∀ $x:X (@ (Vd $P $Qx))) (Vd $P (∀ $x:X $Qx)))
       (Rule "AllElim" (&: $y $X) (Vd (@ (∀ $x:X $Px)) (app $P $y)))
       (Rule "ExistIntro" (&: $y $X) (Vd $P (app $Q $y)) (Vd $P (∃ $x:X $Qx)))
       (Rule "ExistElim" (∀ $x:X (@ (Vd $Px $Q))) (Vd (∃ $x:X $Px) $Q))
       (Rule "WandIntro" (Vd (&sep $P $Q) $R) (Vd $P (&wand $Q $R)))
       (Rule "WandElim" (Vd $P (&wand $Q $R)) (Vd (&sep $P $Q) $R))
       (Rule "SepWeaken" (Vd (&sep $P $Q) $P))
       (Rule "SepTrue" (Vd $P (&sep $P $True)))
       (Rule "SepComm" (Vd (&sep $P $Q) (&sep $Q $P)))
       (Rule "SepSplit" (Vd $P $P^) (Vd $Q $Q^) (Vd (&sep $P $Q) (&sep $P^ $Q^)))
       (Rule "SepAssoc" (&dashvdash (&sep $P (@ (&sep $Q $R))) (&sep (@ (&sep $P $Q)) $R)))
       (Rule "PersElim" (Vd (Pers $P) $P))
       (Rule "PersMono" $PQ (Vd (Pers $P) (Pers $Q)))
       (Rule "PersPure" (Vd $phi (Pers $phi)))
       (Rule "PersAndSep" (Vd (&conj (@ (Pers $P)) $Q) (&sep (@ (Pers $P)) $Q)))
       (Rule "PersIdemp" (Vd (Pers $P) (Pers (Pers $P))))
       (Rule "PersAll" (Vd (∀ $x:X (Pers $Px)) (Pers (∀ $x:X $Px))))
       (Rule "PersExists" (Vd (Pers (∃ $x:X $Px)) (∃ $x:X (Pers $Px))))
       (Rule "LaterIntro" (Vd $P (Later $P)))
       (Rule "LaterMono" $PQ (Vd (Later $P) (Later $Q)))
       (Rule "Loeb" (Vd (Later $P) $P) (Vd $P))
       (Rule "LaterSep" (&dashvdash (Later (@ (&sep $P $Q))) (&sep (Later $P) (Later $Q))))
       (Rule "LaterExists" (: $X (Mtext "&nbsp;非空"))
             (&dashvdash (Later (@ (∃ $x:X $Px))) (∃ $x:X (Later $Px))))
       (Rule "LaterAll" (&dashvdash (Later (@ (∀ $x:X $Px))) (∀ $x:X (Later $Px))))
       (Rule "LaterPers" (&dashvdash (Later (Pers $P)) (Pers (Later $P))))
       (Rule "UpdReturn" (Vd $P (BUpd $P)))
       (Rule "UpdBind" (Vd (&sep (BUpd $P) (@ (&wand $P (BUpd $Q)))) (BUpd $Q)))))
   ((Exercise* #:id "ex-117")
    "在模型中证明规则"
    (RN* "Refl" "Trans" "Pure" "AndIntro" "ExistElim" "SepSplit" "WandElim" "PersElim" "PersAndSep"
         "LaterIntro" "LaterMono" "Loeb" "UpdReturn" "UpdBind")
    "的可靠性.")
   (P (RI "幽灵状态") "值得注意的是, 上述规则中没有一条以任何形式提及幽灵状态或者资源. 让我们更仔细地看看" $UPM
      "中的资源. 类型" $UPM "所具有的不是幽灵状态联结词" (OwnR $a) ", 而是所有权联结词" (OwnG $a)
      ". 这个所有权联结词享有以下规则:"
      (Rules
       (Rule "OwnEmpty" (Vd $True (OwnG $eps)))
       (Rule "OwnPers" (Vd (OwnG $a) (Pers (OwnG (&abs $a)))))
       (Rule "OwnSep" (&dashvdash (&sep (OwnG $a) (OwnG $b)) (OwnG $ab)))
       (Rule "OwnValid" (Vd (OwnG $a) (&in $a $V:bar)))
       (Rule "OwnUpd" (&~~> $a $B) (Vd (OwnG $a) (BUpd (∃ (&in $b $B) (OwnG $b)))))))
   ((Exercise* #:id "ex-118")
    "在模型中验证" (RN* "OwnEmpty" "OwnPers" "OwnSep" "OwnValid" "OwnUpd") ".")
   (JHead "Iris命题" $iProp)
   (P "从" $UPM "的一般构造, 通过选取一个特定的资源代数, 我们得到Iris命题的类型" $iProp "以及幽灵状态所有权联结词"
      (OwnR $a) ":"
      (MB (&:= $iProp (UP (&fin $NN $M:cal))) ",")
      "其中" $M:cal "组合了我们想要使用的资源代数 (见下文). 通过使用到" $M:cal "的有限映射, 我们可以将幽灵状态与一个名字"
      (&: $gamma $NN) "关联起来, 并拥有同一种幽灵状态的多个实例 (例如" (Mono $1) ", " (Mono $2) "和" (Mono $3) ").")
   (P "为了更好地理解如何用" (OwnG $b) "来定义" (OwnR $a) ", 我们需要说清楚资源代数" $M:cal "是什么. 不幸的是, " $M:cal
      "的精确定义有点棘手 (见 " (Cites 6) "), 因为我们需要将想要使用的所有资源代数组合成单独一个资源代数" $M:cal
      ". 为了仍然能够说明" (OwnR $a) "和" (OwnG $b) "之间的联系, 简单起见, 这里我们只选取一种资源, "
      (&:= $M:cal (appl $Auth $NN (Mi "max"))) ". 对于幽灵状态的这个具体选择, 我们可以定义:"
      (MB (&:= (OwnR $a) (OwnG (bra0 (&\|-> $gamma $a)))) ",")
      "其中" (bra0 (&\|-> $gamma $a)) "是一个单元素映射. 于是, 我们可以证明标准的幽灵状态规则:"
      (Rules
       (Rule "ResAlloc" (&in $a $V:bar) (Vd (BUpd (∃ $gamma (OwnR $a)))))
       (Rule "ResSep" (&dashvdash (&sep (OwnR $a) (OwnR $b)) (OwnR $ab)))
       (Rule "ResPers" (Vd (OwnR $a) (Pers (OwnR (&abs $a)))))
       (Rule "ResValid" (Vd (OwnR $a) (&in $a $V:bar)))
       (Rule "ResUpd" (&~~> $a $B) (Vd (OwnR $a) (BUpd (∃ (&in $b $B) (OwnR $b)))))))
   ((Exercise* #:id "ex-119")
    "验证规则" (RN* "ResAlloc" "ResSep" "ResPers" "ResValid" "ResUpd") ".")
   (P (RI "守卫不动点") "基础逻辑所缺的最后一块是" (Em "守卫不动点") (Mu $x $P)
      ". 这些不动点的一般构造需要一些额外的机制, 我们将在" (Ref "sec-9.2") "中触及. 但是, 对于类型为"
      (&-> $X $UPM) "的不动点, 我们可以勾勒其构造. 对于一个函数"
      (&: $F (&-> (@ (&-> $X $UPM)) (@ (&-> $X $UPM))))
      ", 我们以如下方式定义其不动点的步索引近似:"
      (MB (Defs
           (list (app $f_0 $x) $:= $True)
           (list (app (_ $f (&+ $n $1)) $x) $:= (app (app $F $f_n) $x))
           (list (app $f $x) $:=
                 (setI (tu0 $n $r) (&in (tu0 $n $r) (app (_ $f (&+ $n $1)) $x))))))
      "如果" $F "中的每个递归出现都由一个later守卫, 那么可以证明它在以下意义上是" (Em "受守卫的") ":"
      (MB (Lines
           (: (app $guarded $F) $:= (∀ $g_1 $g_2
                 (Vd (Later (@ (∀ $x (: (app $g_1 $x) $iff:l (app $g_2 $x)))))
                     (∀ $x (: (app (app $F $g_1) $x) $iff:l (app (app $F $g_2) $x))))))))
      "这足以证明不动点方程:")
   ((Lemma* #:id "e-111")
    "如果" $F "是受守卫的, 那么" $f "是一个不动点, 即" (&= (app (app $F $f) $x) (app $f $x)) ".")
   (H4. "程序逻辑" #:id "sec-9.1.2")
   (P "现在让我们转向Iris的" (Em "程序逻辑") ", 我们用基础逻辑的联结词来定义它. 我们从最弱前条件开始.")
   (JHead "最弱前条件" (WpQ $e))
   (P "我们将最弱前条件定义为一个守卫不动点:"
      (MB (Defs
           (list (WpQ $v) $:= (BUpd $Qv))
           (list (WpQ $e) $:=
                 (∀ $h (&wand (SI $h) (BUpd (appl $progress $e $h))))
                 (Side "如果" (&!in $e $Val)))
           (list $ $ (Ind 2 $sep (∀ $e^ $h^ (&wand (step $eh $e^h^)
                                                  (BUpd (Later (@ (&sep (SI $h^) (WpQ $e^)))))))))))
      "在基本情况中, 当参数是一个值" $v "时, 我们需要证明后条件" $Qv " (在可能更新了幽灵状态之后). 否则, 如果" $e
      "是一个真正的表达式, 那么我们可以假设状态解释" (SI $h) " (解释见下文), 并且需要证明两个条件: (1) 当前表达式" $e
      "在堆" $h "中可以取得进展, 其中" (&:= (appl $progress $e $h) (∃ $e^ $h^ (step $eh $e^h^)))
      ", 以及 (2) 对于任意的后继表达式" $e^ "和堆" $h^ ", 我们需要在" (Em "对幽灵状态进行一次更新") "和"
      (Em "一个later") "之后证明最弱前条件和状态解释.")
   (P "两种情况中的更新都确保了当我们证明一个最弱前条件时, 我们总是可以更新我们的幽灵状态. "
      "这些更新对于使用下面的状态解释以及验证依赖于辅助幽灵状态的代码而言是至关重要的.")
   (P "第二种情况中的later确保了最弱前条件可以定义为一个守卫不动点. 此外, 它在我们的程序逻辑中将程序步骤与later联系起来 (即在规则"
      (RN* "LaterPureStep" "LaterNew" "LaterLoad" "LaterStore")
      "中). 事实上, 最弱前条件定义中的这个later正是以下直觉的来源: "
      (Q (Em (Later $P) "意味着" $P "在下一步计算之后成立"))
      ". 更具体地说, 如果在假设" (Later $P) "之下证明一个最弱前条件" (WpQ $e)
      ", 那么在下一步计算之后, 目标就变为" (Later (WpQ $e^)) ". 然后, 我们可以使用规则" (RN "LaterMono") "来移除"
      (WpQ $e^) "前面的later" (Em "以及") (Later $P) "前面的later.")
   (P (RI "状态解释") "状态解释回答了两个问题: (1) " (Q "我们如何能在任意的堆中证明" $e "的进展?") " 以及 (2) "
      (Q "指向断言" (pt $v) "如何与最弱前条件相关?") " 有了状态解释" (SI $h) ", 我们就可以控制在最弱前条件中需要考虑哪些堆"
      $h ". 它就像一个我们在" $e "的整个执行过程中维持的小的不变量 (也就是说, 我们将证明它在最初成立, 并且最弱前条件在每一步都保持它). 我们使用状态解释"
      (SI $h) "来将最弱前条件中的堆" $h "与我们的程序逻辑中的指向断言" (pt $v) "联系起来.")
   (P "为了将" (SI $h) "与" (pt $v) "联系在一起, 我们使用" (Em "幽灵状态") ". 更具体地说, 我们使用资源代数"
      (&:= $ExMap (app $Auth (&fin $Loc (app $Ex $Val)))) ", 并固定一个幽灵名字" $gheap ":"
      (MB (split16 (&:= (SI $h) (app (_ $EGM $gheap) $h))
                   (&:= (@ (pt $v)) (: $ell $=>gh $v))))
      "于是, 从资源代数" $ExMap "我们得到状态解释和指向断言的以下幽灵理论:"
      (Rules
       (Vd (&sep (pt $v) (pt $w)) $False)
       (Vd (&sep (pt $v) (SI $h)) (&= (app $h $ell) $v))
       (Vd (&sep (pt $v) (SI $h)) (BUpd (&sep (pt $w) (SI (Upd $h $ell $w)))))
       (Rule #f (&!in $ell (Dom $h)) (Vd (SI $h) (BUpd (&sep (SI (Upd $h $ell $v)) (pt $v)))))))
   ((Exercise* #:id "ex-120")
    "假设我们在状态解释中使用" $GhostMap "而非" $ExMap ". 是否存在利用了额外的分数的有趣例子?")
   (P (RI "可靠性") "有了状态解释, 我们就可以着手证明程序逻辑的规则的可靠性."
      (Rules
       (Rule "Value" (Vd $Qv (WpW $v)))
       (Rule "Wand" (Vd (&sep (@ (∀ $v (&wand $Qv (app $Q^ $v)))) (WpW $e)) (Wp $e $w (app $Q^ $w))))
       (Rule "WpBind" (Vd (Wp $e $v (WpW (Plug $K $v))) (WpW (Plug $K $e))))
       (Rule "WpUpd" (Vd (BUpd (WpQ $e)) (WpQ $e)))
       (Rule "LaterPureStep" (&->pure $e $e^)
             (Vd (Later (Wp $e^ $v (app $P $v))) (Wp $e $v (app $P $v))))
       (Rule "LaterNew" (Vd (Later (@ (∀ $ell (&wand (pt $v) (app $Q $ell))))) (WpW (app $new:k $v))))
       (Rule "LaterLoad" (Vd (&sep (pt $v) (Later (@ (&wand (pt $v) $Qv)))) (WpW (Deref $ell))))
       (Rule "LaterStore" (Vd (&sep (pt $v) (Later (@ (&wand (pt $w) (: $Q $unit))))) (WpW (Store $ell $w))))))
   (P "规则" (RN* "Value" "Wand" "WpBind" "WpUpd")
      "由最弱前条件的定义得出. 它们完全不关心我们所使用的语言 (除了知道其存在以外), 也不关心我们所选取的状态解释.")
   ((Exercise* #:id "ex-121")
    "证明规则" (RN* "Value" "Wand" "WpBind" "WpUpd") "." (Br)
    (B "提示:") " 其中两条规则需要Löb归纳.")
   (P "规则" (RN* "LaterPureStep" "LaterNew" "LaterLoad" "LaterStore")
      "是特定于语言的. 它们取决于我们对状态解释的具体选择以及语言的构造. 我们将纯步骤" (&->pure $e $e^) "的概念定义为:"
      (MB (Defs
           (list (@ (&->pure $e $e^)) $:= (@ (∀ $h (step $eh (tu0 $e^ $h)))))
           (list $ $conj
                 (@ (∀ $h $h^^ $e^^
                       (&=> (step $eh (tu0 $e^^ $h^^)) (&conj (&= $h^^ $h) (&= $e^^ $e^))))))))
      "第一部分确保了进展, 而第二部分确保了不存在到除" $e^ "以外的表达式的可能步骤.")
   ((Exercise* #:id "ex-122")
    "证明规则" (RN* "LaterPureStep" "LaterNew" "LaterLoad" "LaterStore") ".")
   (H4. "充分性" #:id "sec-9.1.3")
   (P "既然我们已经见过了Iris命题的模型和最弱前条件的模型, 那么还剩下一个有趣的问题: "
      (Q "当我们在Iris中证明蕴涵时, 我们证明了什么?")
      " 为了回答这个问题, 我们将证明一系列的充分性结果, 其可以用来将在Iris中证明的结果提升为元逻辑中关于程序 (及其执行) 的结果. "
      "具体来说, 我们证明以下的充分性结果:")
   ((Lemma* #:id "e-112")
    (B "[程序逻辑的充分性] ") "如果" (: $eh (^ $~> $n) $e^h^) "且"
    (Vd (BUpd (&sep (SI $h) (Wp $e $v $phi-v)))) ", 那么" $e^h^ "要么是可进展的, 要么" $e^ "是一个值" $v "且" $phi-v "成立.")
   ((proof)
    "我们将最弱前条件展开" $n "次, 并在若干个later和更新之下得到关于" $e^ "和" $h^ "的所期望的结果. 于是, 主要结果由"
    (Ref "e-113") "得出.")
   (P "注意, 从技术上来说, 这些定理需要对于为堆选取的幽灵名字" $gheap "进行量化. 简单起见, 我们在这里省略了它.")
   ((Lemma* #:id "e-113")
    (B "[基础逻辑的充分性] ") "如果" (Vd (: (^ (par0 (: $upd $later)) $n) $phi)) ", 那么" $phi "成立.")
   (P "基础逻辑的充分性定理是说, (在可能嵌套的later模态和更新模态之下的) 纯命题在元层次上为真. "
      "从它和程序逻辑的充分性结果 (即" (Ref "e-112") ") 出发, 我们可以推出以下两个推论:")
   ((Theorem* #:id "e-114")
    (B "[安全性] ") "如果" (Ht $True $e $v $phi-v) ", 那么" $e "要么安全地终止于 (可能多个) 使得" $phi-v
    "成立的值" $v ", 要么发散.")
   ((Theorem* #:id "e-115")
    (B "[一致性] ") "证明假是不可能的, 即" (: $True (Mo "&#x22AC;") $False) ".")
   (H3. "完整模型" #:id "sec-9.2")
   (P "值得注意的是, 我们上述的讨论中仍然缺少的是不变量和永恒性如何整合到程序逻辑之中. 原来, "
      "与我们到目前为止所讨论的内容相比, 所添加的是一个 (相对) 局部的变化:")
   (Center (P (Em "我们在最弱前条件的定义中使用花式更新" $E12P ".")))
   (P "因为花式更新 (正如我们将在下文回忆的那样) 对于不变量和永恒性具有内建的支持, 所以最弱前条件将会继承这种支持.")
   (P (RI "整合花式更新") "在高层次上, 将花式更新整合到最弱前条件之中非常简单: 我们将每个更新" (BUpd $P)
      "替换为一个花式更新" $E12P ". 然而, 这个变化意味着我们必须决定想要使用哪些掩码" $E:mask_1 "和" $E:mask_2
      ", 以及想要将它们放在何处. 原来, 就掩码而言, 存在着充分的空间可以作出不同的设计决定, 而且这些决定影响着不变量"
      (Em "何时") "可以打开以及可以打开" (Em "多久") ". 例如, 对于我们一直在使用的最弱前条件"
      (WpE $E:mask $e $v $Qv) ", 所作出的选择是: 不变量可以环绕着整个表达式打开" --
      "从开始直到后条件. 与之相对, 对于一个并发语言, 我们将不得不确保不变量只能打开一步 (否则其他线程可能会观察到不一致的状态).")
   (P "虽然最弱前条件中掩码的选择很重要, 但它" (Em "不会") "是本讲义的焦点. 关于带有花式更新的最弱前条件的构造的更详细的讨论, "
      "我们请读者参考Jung等人 " (Cites 6) ". 取而代之, 在本讲义中, 我们将关注花式更新的模型, 以及它如何允许我们使用不变量和永恒性.")
   (H4. "花式更新" #:id "sec-9.2.1")
   (P "在我们着手讨论花式更新" $E12P "的模型之前, 让我们简短地回忆一下它们的含义和规则. 简而言之, 花式更新" $E12P
      "的想法 (之一) 是, 在" (Em "打开") "所有属于" $E:mask_1 "的不变量, 执行一些幽灵状态更新, 然后" (Em "关闭") "所有属于"
      $E:mask_2 "的不变量之后, " $P "成立. 这一想法也反映在该模态的规则之中:"
      (Rules
       (Rule "FancyInv" (&sube $N:ns $E:mask)
             (Vd (Inv $P $N:ns)
                 (FUpd $E:mask $E-N
                       (&sep (Later $P) (@ (&wand (Later $P) (FUpd $E-N $E:mask $True)))))))
       (Rule "FancyReturn" (Vd $P $EEP))
       (Rule "FancyBind" (Vd (&sep $E12P (@ (&wand $P (FUpd $E:mask_2 $E:mask_3 $Q)))) (FUpd $E:mask_1 $E:mask_3 $Q)))
       (Rule "FancyUpd" (Vd (BUpd $P) $EEP))
       (Rule "FancyMaskFrame"
             (Vd $E12P (FUpd (&uplus $E:mask_1 $E:mask) (&uplus $E:mask_2 $E:mask) $P)))
       (Rule "FancyIntroMask" (&sube $E:mask_2 $E:mask_1)
             (Vd (FUpd $E:mask_1 $E:mask_1 $P) (FUpd $E:mask_1 $E:mask_2 (FUpd $E:mask_2 $E:mask_1 $P))))
       (Rule "FancyTimeless" (Tl $P) (Vd (Later $P) $EEP))
       (Rule "FancyWp" (Vd (FUpd $E:mask $E:mask (WpE $E:mask $e $v $Qv)) (WpE $E:mask $e $v $Qv)))))
   (P "最重要的规则当然是" (RN "FancyInv") ". 规则" (RN "FancyInv") "允许打开不变量" $N:ns
      " (只要其命名空间仍然包含在掩码之中), 我们得到" (Later $P) "以及一种再次关闭该不变量 (即再次恢复掩码) 的方式"
      (@ (&wand (Later $P) (FUpd $E-N $E:mask $True)))
      ". 与其他规则一起, 我们可以使用这条规则来打开, 修改, 然后再次关闭不变量, 而这一切都是证明花式更新" $EEP
      "的一部分. 直觉上, 花式更新" $EEP "收集了我们在证明" $EEP "的过程中所做的所有对" $E:mask
      "中的不变量的更新以及对幽灵状态的更新, 然后, 我们可以通过在一个最弱前条件处执行该花式更新来应用它们.")
   (P "规则" (RN* "FancyReturn" "FancyBind") "是更新模态" (BUpd $P) "的规则的映像, 它们为我们提供了类似的组合性. 规则"
      (RN "FancyUpd") "允许我们将一个更新变为一个花式更新, 规则" (RN "FancyMaskFrame")
      "允许我们框住掩码的一部分 (以便之后打开" $E:mask "中的不变量), 而规则" (RN "FancyIntroMask")
      "允许我们将一个花式更新拆成两个分开的, 带有更小掩码的花式更新. 规则" (RN "FancyTimeless")
      "允许我们消去永恒命题前面的later, 而规则" (RN "FancyWp") "允许我们在一个最弱前条件处消去一个花式更新. "
      "{原注: 与前一节中呈现的简化模型相比, 这条规则需要上文提到的对最弱前条件的定义的变化.}")
   ((Exercise* #:id "ex-123") "推导规则" (RN "TimelessStrip") ".")
   (P (RI "永恒性") "为了讨论花式更新的模型, 我们需要对Iris中的永恒性作些阐明. 直觉上, 一个命题" $P
      "是永恒的, 如果其完整的行为由其在步索引" $0 "处的行为所决定. 用基础逻辑的话来说, 我们将这一性质表达为:"
      (MB (&:= (Tl $P) (@ (Vd (Later $P) $falseB))) ".")
      "该定义是说, " $P "是永恒的, 如果" (Later $P) "要么意味着步索引是" $0 " (左分支), 要么" $P
      "在当前的步索引处就已经成立 (右分支).")
   ((Exercise* #:id "ex-124")
    "为什么我们不能定义" (&:= (Tl $P) (@ (Vd (Later $P) $P))) "?")
   ((Exercise* #:id "ex-125")
    "使用模型的定义证明" $UPM "的以下规则:"
    (Rules
     (Rule "TimelessPure" (Tl $phi))
     (Rule "TimelessOwn" (Tl (OwnG $b)))))
   ((Exercise* #:id "ex-126")
    "推导"
    (Rules
     (Rule "TimelessPers" (Tl $P) (Tl (Pers $P)))
     (Rule "TimelessSep" (Tl $P) (Tl $Q) (Tl (&sep $P $Q)))
     (Rule "TimelessOr" (Tl $P) (Tl $Q) (Tl (&disj $P $Q)))
     (Rule "TimelessAnd" (Tl $P) (Tl $Q) (Tl (&conj $P $Q)))
     (Rule "TimelessAll" (∀ $x (Tl $Px)) (Tl (∀ $x $Px)))
     (Rule "TimelessExists" (∀ $x (Tl $Px)) (Tl (∃ $x $Px))))
    "{译注: 原文中最后两条规则的结论写作" (Tl (∀ $x $P)) "和" (Tl (∃ $x $P)) ", 漏掉了" $P "的参数" $x ".}")
   (P "那么, 当我们证明最弱前条件和花式更新时, 为什么我们可以消去永恒命题的later呢? 原因在于, 我们在Iris中使用的是一个单子的层级: 最弱前条件"
      (WpQ $e) "是用花式更新" $E12P "定义的, 而花式更新又是由更新单子" (BUpd $P) "和" (Em "永恒单子") (Diam $P) "的复合构筑而成的.")
   (P "永恒单子" (&:= (Diam $P) $falseB) "满足以下性质:"
      (Rules
       (Rule "TimelessReturn" (Vd $P (Diam $P)))
       (Rule "TimelessBind" (Vd (&sep (@ (Diam $P)) (@ (&wand $P (Diam $Q)))) (Diam $Q)))
       (Rule "TimelessLater" (Tl $P) (Vd (Later $P) (Diam $P))))
      "正如我们所见, 该逻辑的各种联结词都是永恒的, 而永恒单子允许我们剥去它们的later.")
   ((Exercise* #:id "ex-127") "证明" (RN* "TimelessReturn" "TimelessBind" "TimelessLater") ".")
   (P (RI "花式更新的模型") "有了永恒单子, 我们现在就完全准备好讨论花式更新模态" $E12P "的模型了:"
      (MB (&:= $E12P
               (&wand (&sep $wsat (En $E:mask_1))
                      (BUpd (Diam (@ (&sep $wsat (En $E:mask_2) $P))))))
          "."))
   (P "让我们一步一步地拆解这个定义. 首先, 与" (Ref "sec-4") "中我们的逻辑关系的不变量模型类似, 我们有一个"
      (Em "世界满足") $wsat "的概念 (下文讨论), 它将存储不变量. 而且, 正如之前一样, 世界满足贯穿于我们的证明之中 "
      "(这里是通过花式更新). 除了世界满足以外, 花式更新由针对幽灵状态更新的单子" (BUpd $P) "和针对永恒性的单子" (Diam $P)
      "的复合构成. 因此, 它继承了这两个单子的许多性质. 这个谜题的最后一块是幽灵状态" (En $E:mask)
      ". 这份幽灵状态跟踪哪些不变量当前是关闭的. 我们将在" $wsat "的定义中使用它, 连同一份额外的幽灵状态" (Dis $E:mask)
      ", 来区分打开的和关闭的不变量.")
   ((Exercise* #:id "ex-128")
    "推导规则" (RN* "FancyReturn" "FancyBind" "FancyUpd" "FancyTimeless") ".")
   (P (RI "世界满足的幽灵理论") "在讨论世界满足的模型之前, 让我们转向使不变量和花式更新行得通所需的幽灵理论. 在这个幽灵理论中, 不变量将有一个"
      (Em "名字") (&: $iota $NN) "而不是一个命名空间" $N:ns ". 命名空间不变量得自于"
      (&:= (Inv $P $N:ns) (∃ (&in $iota $N:ns) (InvI $P))) ".")
   (P "世界满足" $wsat "的幽灵理论有三条有趣的规则:"
      (Rules
       (Rule "InvAlloc" (: $E:mask (Mtext "&nbsp;无限"))
             (Vd (&sep $wsat (@ (Later $P))) (BUpd (∃ (&in $iota $E:mask) (&sep (InvI $P) $wsat)))))
       (Rule "InvOpen"
             (Vd (&sep (InvI $P) $wsat (En $iota:s)) (BUpd (&sep (@ (Later $P)) $wsat (Dis $iota:s)))))
       (Rule "InvClose"
             (Vd (&sep (InvI $P) $wsat (@ (Later $P)) (Dis $iota:s)) (BUpd (&sep $wsat (En $iota:s))))))
      "规则" (RN "InvAlloc") "允许我们在拥有" (Later $P) "的情况下分配一个新的不变量" $P ". 规则" (RN "InvOpen")
      "允许我们打开不变量" $iota "并得到" (Later $P) ". 规则" (RN "InvClose") "允许我们通过归还" (Later $P)
      "来关闭不变量" $iota ". 为了使用" (RN "InvOpen") ", 我们需要知道" $iota "当前是启用的, 而我们得回一个令牌"
      (Dis $iota:s) ", 其见证了" $iota "现在是禁用的. 为了使用" (RN "InvClose") ", 我们需要知道" $iota
      "当前是禁用的, 而我们得回一个令牌" (En $iota:s) ", 其见证了" $iota "现在是启用的.")
   (P "针对启用的和禁用的不变量的幽灵状态是不变量名字的集合" $E:mask ", 以" $uplus "作为幺半群运算. 更具体地说, 对于启用的不变量"
      $gen "我们选取资源代数" (tu0 $Pow $uplus:s) ", 而对于禁用的不变量, 我们选取资源代数" (tu0 $Powfin $uplus:s)
      ". 在任意给定的时刻, 我们可以有无限多个启用令牌 (例如以" (En $top) "的形式), 但是只能有有限多个禁用令牌 (即" (Dis $iota:s)
      "), 而这就足够了, 因为任一时刻都只会有有限多个不变量.")
   ((Exercise* #:id "ex-129")
    "推导规则" (RN* "FancyMaskFrame" "FancyIntroMask" "FancyInv") ".")
   (P (RI "有缺陷的世界满足") "有了关于不变量的直觉以及世界满足的幽灵理论, 现在让我们尝试定义它们:"
      (MB (Defs
           (list (InvI $P) $:= (Own (: (Mo "&#x25E6;") (bra0 (&\|-> $iota (app $ag $P)))) $ginv))
           (list $wsat $:=
                 (: $exists (&: $I $NNfin) $.
                    (Own (: $hole (bra0 (: (&\|-> $iota (app $ag $P)) $\| (&in (&\|-> $iota $P) $I)))) $ginv)))
           (list $ $
                 (Ind 2 $sep (_ $bigsep (&in (&\|-> $iota $P) $I))
                      (&disj (@ (&sep (Later $P) (Dis $iota:s))) (@ (En $iota:s)))))))
      "在这个定义中, 我们引入了一份额外的幽灵状态" $ginv ", 其将不变量联结词" (InvI $P) "与世界满足联系起来. 这里的想法是, 我们使用"
      (Em "一致资源代数") "来使" (InvI $P) "中的" $P "与我们在世界满足的定义中所使用的" $P "同步. 而对于每个不变量"
      (&in (&\|-> $iota $P) $I) " (即每个当前已分配的不变量), 我们处于两种状态之一: 要么 (1) 该不变量当前是关闭的, 这意味着我们在世界满足中存储"
      (Later $P) "和" (Dis $iota:s) ", 要么 (2) 该不变量当前是打开的, 这意味着我们在世界满足中只存储令牌" (En $iota:s)
      ". 在任一情况下, 我们都可以促成由" (RN* "InvOpen" "InvClose") "所见证的令牌交换.")
   ((Exercise* #:id "ex-130")
    "推导规则" (RN* "InvAlloc" "InvOpen" "InvClose") ".")
   (P "不幸的是, 这个世界满足的模型是有缺陷的!")
   (H4. "步索引类型" #:id "sec-9.2.2")
   (P "为了理解为什么 (来自" (Ref "sec-9.2.1") "的) 世界满足的模型是有缺陷的, 我们需要仔细地看看所涉及的资源代数. "
      "为了给不变量建模, 我们使用以下三个资源代数:"
      (MB (split8 (tu0 $Pow $uplus:s) (tu0 $Powfin $uplus:s) (app $Auth (&fin $NN (app $Ag $iProp)))))
      "前两个资源代数没有问题, 但是对于第三个我们需要小心. 回忆一下, 对于一个特定的资源代数" $M ", Iris命题" $iProp "的模型是"
      $UPM ". 如果现在我们在资源代数" $M "中提及" $iProp ", 那么我们就构造了一个循环. 具体来说, 暂时忽略同一种幽灵状态的多个副本这一细节, 我们构造了以下的循环:"
      (defcycle $iProp)
      "通过" $M ", 类型" $iProp "在其自身的定义中提及了自身. 而更糟糕的是, 这种形式的循环定义既没有归纳的解, 也没有余归纳的解, 因为"
      $UPM "在一个" (Em "负出现") "中使用了" $M ". 事实上, 大为简化之后, " $UPM "由" (Em $M "的元素的集合") "构成, 其基数严格大于"
      $M "的基数" -- "而" $iProp "的基数不可能大于其自身的基数.")
   (P "那么我们该怎么办? 我们究竟如何才能构筑一个非直谓不变量的模型? 这些问题的答案是" (Em "步索引") ". 除了在" $UPM
      "的定义中使用步索引以外, 我们还必须在我们的类型和资源中使用某种形式的步索引 (类似于针对带有高阶状态的语言的逻辑关系所需要的那种步索引世界).")
   (P (RI "步索引类型和资源") "将步索引应用于类型和资源代数超出了本讲义的范围. 它需要将我们的类型概念推广到"
      (Q (Em "(完备的)有序等价族")) ", 并将我们的资源代数概念推广到" (Q (Em "相机")) ". 粗略的想法是, 相等性" (&= $x $y)
      ", 有效性" $V:bar ", 以及模型的各种其他定义都变得以一个步索引为参数, 而该步索引贯穿于每个构造. 关于详细的描述, 我们请读者参考Jung等人 "
      (Cites 6) ".")
   (P "一旦完成了到步索引类型和资源的推广, 人们就可以引入一个新的类型构造子" (: $Later $A) ", 其所做的大致与命题上的later模态" (Later $P)
      "相同. 而且, 正如存在这些命题的守卫不动点" (Mu $x $P) " (其中递归出现由一个later " (Later $P)
      " 守卫) 一样, 人们可以证明存在这些类型的守卫不动点, 其中每个递归出现都由一个类型层次的later " (: $Later $A)
      " 守卫. 对于Iris, 所得到的可以在步索引的世界中求解的方程 (大致) 是:"
      (defcycle (: $Later $iProp)))
   (P "人们为使用步索引类型所必须付出的代价是, 将" $P "放入" $wsat "的定义而不以" $later "来守卫, 就会是" (Em "不可靠的")
      ". 读者可能已经好奇过, 为什么我们在" $wsat "的定义中包含的是" (Later $P) "而不仅仅是" $P
      ". 答案在于, 如果想要用步索引类型给出一个" $wsat "的模型, 那么只有当" $P "由一个later守卫时, 该模型才是有意义的. "
      "关于世界满足和不变量的更广泛的讨论, 我们再次请读者参考Jung等人 " (Cites 6) ".")))
