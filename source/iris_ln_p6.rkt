#lang racket
(provide iris_ln_p6)
(require SMathML "iris_ln_defs.rkt")
(define |$lambda_ref,conc|
  (_ $lambda (Mtext "ref,conc")))
(define (Rm s) (Mi s #:attr* '((mathvariant "normal"))))
(define (Red . x*) `(mstyle ((mathcolor "red")) . ,x*))
(define-syntax-rule (define-pred* (f $f s) ...)
  (begin (define $f (Rm s)) ...
         (define (f . x*) (apply appl $f x*)) ...))
(define-pred*
  (IsLock $isLock "isLock")
  (Invitation $invitation "invitation")
  (Locked $locked "locked")
  (Issued $issued "issued")
  (LockInv $lockInv "lockInv")
  (StateP $state "state")
  (BothP $both "both")
  (LeftP $left "left")
  (RightP $right "right")
  (NthTrue $nthTrue "nthTrue")
  (Replicate $replicate "replicate")
  (SeqP $seq "seq")
  (LengthP $length "length")
  (Cnt $Cnt "Cnt")
  (CntInv $CntInv "CntInv")
  (IsCounter $isCounter "isCounter")
  (SeqCnt $SeqCnt "SeqCnt")
  (NewCounter $newCounter "newCounter")
  (ReadP $read "read")
  (IncrP $incr "incr")
  (WkIncr $wk_incr "wk_incr")
  (WaitP $wait "wait")
  (IncrTwice $incr_twice "incr_twice")
  (NewLock $newLock "newLock")
  (AcquireP $acquire "acquire")
  (ReleaseP $release "release")
  (ExP $Ex "Ex")
  (AuthP $Auth "Auth"))
(define $array (It "array"))
(define $next (It "next"))
(define $ticket (It "ticket"))
(define $capv (It "cap"))
(define $xs (It "xs"))
(define $xs_i (_ $xs $i))
(define $GhostName (Sf "GhostName"))
(define $InvName (Sf "InvName"))
(define $PropS (Sf "Prop"))
(define $ValS (Sf "Val"))
(define $trueS (Sf "true"))
(define $falseS (Sf "false"))
(define $__ (Mi "_"))
(define $+l (_ $+ (Mi "l")))
(define $alloc_N (_ (Kw "alloc") (Mi "N")))
(define (AllocN a b) (appl $alloc_N a b))
(define $mapsto* (_ $\|-> $*))
(define $hook (Mo "&hookrightarrow;"))
(define $hook* (_ $hook $*))
(define $rem (Mo "rem"))
(define $setminus (Mo "&setminus;"))
(define $Mapsto (Mo "&#x2907;"))
(define $bcirc (Mo "&#x2022;"))
(define $wcirc (Mo "&#x25E6;"))
(define $vs (Mo "&#x21DB;"))
(define $half (% $1 $2))
(define $ell_o (_ $ell $o))
(define $ell_n (_ $ell $n))
(define-infix*
  (&+l $+l)
  (&arr $mapsto*)
  (&hook $hook)
  (&hook* $hook*)
  (&rem $rem)
  (&setminus $setminus)
  (&defeq $defeq))
(define (Opt X) (_ X (Mi "?")))
(define (AuthE . x*) (: $bcirc (apply tu0 x*)))
(define (FragE . x*) (: $wcirc (apply tu0 x*)))
(define (GFrag g q m) (: g (_^ $Mapsto $wcirc q) m))
(define (GFrag1 g m) (: g (_ $Mapsto $wcirc) m))
(define (GAuth g m) (: g (_ $Mapsto $bcirc) m))
(define (GSub g q m) (: g (_ $Mapsto q) m))
(define (VS E P Q) (: P (_ $vs E) Q))
(define $Ec (&setminus $E:script (setE $c)))
(define (VSc P Q) (VS $Ec P Q))
(define $gk (list $gamma $iota $kappa $l $capv $R))
(define (IsLock* . x*) (apply IsLock (if (null? x*) $gk x*)))
(define $tickets (cur0 (: $i $\| (&< (&<= $0 $i) $n))))
(define (Def lhs) (split2 $let:k lhs $=))
(define (:math x y #:w [w 80] #:h [h 30] . x*)
  `(foreignObject ((x ,(number->string (- x (/ w 2))))
                   (y ,(number->string (- y (/ h 2))))
                   (width ,(number->string w))
                   (height ,(number->string h)))
                  (div ((style "display: flex; align-items: center; height: 100%; white-space: nowrap; justify-content: center"))
                       . ,x*)))
(define (:node x y label)
  `(g ()
      (circle ((cx ,(number->string x)) (cy ,(number->string y)) (r "32")
               (fill "none") (stroke "black") (stroke-width "1.2")))
      (text ((x ,(number->string x)) (y ,(number->string y))
             (text-anchor "middle") (dominant-baseline "central")) ,label)))
(define (:arr x1 y1 x2 y2)
  `(line ((x1 ,(number->string x1)) (y1 ,(number->string y1))
          (x2 ,(number->string x2)) (y2 ,(number->string y2))
          (stroke "black") (stroke-width "1.2") (marker-end "url(#abql-arrow)"))))
(define state-diagram
  `(svg ((width "320") (height "230") (viewBox "0 0 320 230"))
        (defs ()
              (marker ((id "abql-arrow") (viewBox "0 0 10 10") (refX "9") (refY "5")
                       (markerWidth "8") (markerHeight "8") (orient "auto-start-reverse"))
                      (path ((d "M 0 1 L 9 5 L 0 9") (fill "none") (stroke "black")))))
        ,(:node 70 50 "打开")
        ,(:node 250 50 "关闭")
        ,(:node 160 180 "开闭")
        ,(:arr 102 50 217 50)
        ,(:arr 230 75 180 155)
        ,(:arr 140 155 90 75)
        ,(:math 95 125 $left)
        ,(:math 228 125 $right)))
(define iris_ln_p6
  (list
   (H2. "案例研究: 基于数组的排队锁" #:id "sec-12")
   (P "基于数组的排队锁 (array-based queuing lock, ABQL) 是一种与票锁密切相关的锁. "
      "ABQL的缓存行为能更好地扩展到大量线程, 代价是空间占用增加, "
      "并且只有在并发线程数量有界时才是安全的. "
      "证明这种锁的安全性时必须对后一点进行建模, "
      "因此ABQL给这类工作带来了独特而有趣的挑战.")
   (P "在本章中, 我们描述基于数组的排队锁及其在" |$lambda_ref,conc|
      "中的实现. 和对其他锁所做的一样, 我们接着给出并证明一个规约, "
      "它表明ABQL是安全的, 因而满足互斥.")
   (H3* #:id "sec-12.1" "数组在" |$lambda_ref,conc| "中")
   (P "正如基于数组的排队锁这个名字所暗示的, 它的实现依赖于数组. "
      "因此我们首先介绍" |$lambda_ref,conc| "如何支持数组.")
   (P "既然我们已经看到如何在" |$lambda_ref,conc|
      "中实现列表, 有人可能会问为什么还需要数组. "
      "关键的区别在于数组提供对数组元素的常数时间随机访问. "
      "除了性能上的好处之外, 这还意味着读写数组中的元素是一个原子表达式.")
   (P "我们需要能够创建给定大小的数组, 访问数组中特定下标处的元素, "
      "以及更新数组中某个下标处的值. 为此, " |$lambda_ref,conc|
      "包含下面这些句法构造:"
      (MB (Tab #:attr* '((columnspacing "0.5em")) "right right center left"
               (list "" $odot $::= (&\| $..c $+l))
               (list $Expr $e $::= (&\| $..c (AllocN $e $e)))
               (list $ECtx $E $::= (&\| $..c (AllocN $E $e) (AllocN $v $E))))))
   (P "为了表示位置" $ell "指向一个与列表" $v "相对应的数组, 我们使用谓词"
      (&arr $ell $v) ", 其定型规则为"
      (MB (Rule #f (GJd (&: $ell (Rm "Val"))) (GJd (&: $v (Ap (Rm "list") (Rm "Val"))))
                (GJd (&: (&arr $ell $v) (Rm "Prop"))))))
   (P "如果" $n "是一个数而" $v "是一个值, 那么" (AllocN $n $v)
      "表示分配一个长度为" $n "的数组, 并把每个下标处都初始化为值" $v
      ". 我们用" (Replicate $n $v) "表示把值" $v "重复" $n
      "次所组成的数学列表. 于是" $alloc_N "的行为由下面的规则刻画:"
      (MB (Rule "Ht-allocN"
                (&vdash $S (Ht $True (AllocN $n $v) $w
                               (∃ $ell (&conj (&= $w $ell) (&arr $ell (Replicate $n $v)))))))))
   (P "对数组进行下标访问时使用" $+l "运算符. 如果" $ell
      "指向一个数组的起始处, 那么" (&+l $ell $i) "是一个指向第" $i
      "个元素 (从" $0 "开始计数) 的值的位置. 如果" $xs
      "是一个数学列表, 我们用记号" $xs_i "表示列表中的第" $i "项."
      (MB (Rule "Ht-load-offset"
                (&vdash $S (Ht (&* (&arr $ell $xs) (&= $xs_i $e))
                               (Deref (@ (&+l $ell $i)))
                               $v (&conj (&= $v $e) (&arr $ell $xs)))))))
   (P "为了更新数组中的元素, 我们把存储运算符与" $+l "结合起来使用."
      (MB (Rule "Ht-store-offset"
                (&vdash $S (Ht (&conj (&arr $ell $xs) (&< $n (LengthP $xs)))
                               (Store (@ (&+l $ell $n)) $v)
                               $v (&conj (&= $v $unit)
                                         (&arr $ell (: $xs (bra0 (&:= $n $v))))))))))
   (P "运算符" $+l "可以看作指针算术, 这样使用数组的方式"
      "与许多低级编程语言实现数组的方式类似. "
      "在Iris中以这种方式处理数组有一个好处: 我们只需添加" $+l
      ", 就可以在数组的上下文中重用读取和存储运算符.")
   (H3* "实现" #:id "sec-12.2")
   (P "看过数组如何工作之后, 我们现在描述ABQL, 并给出它在"
      |$lambda_ref,conc| "中的一个实现.")
   (P "这个锁由一个自然数" (Em "next") "和一个布尔值数组" (Em "array")
      "组成. 这个数表示下一张可用的票, 而数组除一项包含" $true:k
      "之外, 其余每一项都包含" $false:k ". 值" $true:k
      "在数组中的" (Em "下标") "表示当前哪一张票获准进入锁.")
   (P "构造一个ABQL时, 以一个自然数" (Em "cap")
      "为参数, 它规定锁的容量. 然后初始化一个长度为" (Em "cap")
      "的数组, 第一项为" $true:k ", 其余各项都为" $false:k
      ". 表示下一张票的自然数初始设为" $0 ".")
   (P "为了获取锁, 线程使用" $FAA "领取一张票. 原语" $FAA
      "以原子方式返回存储在某个位置的数, 并把一个数加到所存储的值上. "
      "领到的票对锁的容量取模后, 就是数组的一个下标. "
      "在数组的这个下标处的值上自旋, 直到它变为" $true:k
      ", 锁就获取到了.")
   (P "为了释放锁, 把与获取锁时所用的票相对应的那一项从" $true:k
      "更新为" $false:k ". 然后把数组中的下一个下标 (对" (Em "cap")
      "取模) 设为" $true:k ". 这就向下一个线程发出了信号, 表明它可以获取锁了.")
   (P "在实现中, 我们用一个三元组来表示锁. 我们用"
      (tu0 $hole $hole $hole) "作为" (tu0 (tu0 $hole $hole) $hole)
      "的记号, 并略微滥用记号, 让" $pi_1 ", " $pi_2 "和" $pi_3
      "表示以这种方式记出的三元组的投影. 三元组中的第一个元素是数组, 第二个是"
      (Em "next") "这个数, 第三个是数组的长度; 我们之所以存储它, 是因为"
      |$lambda_ref,conc| "中的数组没有求长度的操作. 于是实现如下:"
      (MB (Tab "right left"
               (list (Def (Ap $newLock $capv)) (split2 $let:k (&:= $array (AllocN $false:k $capv)) $in:k))
               (list "" (: (Store (@ (&+l $array $0)) $true:k) $\;))
               (list "" (tu0 $array (Alloc $0) $capv))
               (list (Def (Ap $acquire $l)) (split2 $let:k (&:= $next (Proj $2 $l)) $in:k))
               (list "" (split2 $let:k (&:= $ticket (Ap $FAA $next $1)) $in:k))
               (list "" (: (Ap $wait $l $ticket) $\;))
               (list "" $ticket)
               (list (Def (Ap $wait $l $t)) (split2 $let:k (&:= $array (Proj $1 $l)) $in:k))
               (list "" (split2 $let:k (&:= $i (&rem $t (@ (Proj $3 $l)))) $in:k))
               (list "" (If (Deref (@ (&+l $array $i))) $unit (@ (Ap $wait $l $t))))
               (list (Def (Ap $release $l $o)) (split2 $let:k (&:= $array (Proj $1 $l)) $in:k))
               (list "" (split2 $let:k (&:= $capv (Proj $3 $l)) $in:k))
               (list "" (: (Store (&+l $array (@ (&rem $o $capv))) $false:k) $\;))
               (list "" (Store (&+l $array (@ (&rem (&+ $o $1) $capv))) $true:k)))))
   (H3* "规约" #:id "sec-12.3")
   (P "这个规约可以看作票锁规约的一个扩展. "
      "ABQL特有的重要改动在下面的陈述中用红色标出."
      (MB (Sp
           (list (: $exists (&: $isLock (&-> $GhostName $GhostName $GhostName $ValS $NN $PropS $PropS)) $.) "" "")
           (list (: $exists (&: $locked (&-> $GhostName $GhostName $PropS)) $.) "" "")
           (list (: $exists (&: $issued (&-> $GhostName $NN $PropS)) $.) "" "")
           (list (Red (: $exists (&: $invitation (&-> $GhostName $NN $NN $PropS)) $.)) "" "")
           (list "" (: $forall (&cm $gamma $iota $kappa $l $capv $R) $.)
                 (&=> (IsLock*) (Pers (IsLock*))))
           (list (Red $conj) (Red (: $forall (&cm $iota $n $m $capv) $.))
                 (Red (&<=> (&* (Invitation $iota $n $capv) (Invitation $iota $m $capv))
                            (Invitation $iota (&+ $n $m) $capv))))
           (list $conj (: $forall (&cm $capv $R) $.))
           (list "" (Ind 1 (Ht (&* $R (Red (&< $0 $capv))) (Ap $newLock $capv) $l
                               (: $exists (&cm $gamma $iota $kappa) $.
                                  (&* (IsLock*) (Red (Invitation $iota $capv $capv)))))))
           (list $conj (: $forall (&cm $gamma $iota $kappa $l $capv $R) $.))
           (list "" (Ind 1 (Ht (&* (IsLock*) (Red (Invitation $iota $1 $capv))) (Ap $acquire $l)
                               $o (&* (Locked $gamma $kappa $o) $R))))
           (list $conj (: $forall (&cm $gamma $iota $kappa $l $capv $R) $.))
           (list "" (Ind 1 (Ht (&* (IsLock*) (Issued $gamma $t)) (Ap $wait $l $t)
                               $__ (&* (Locked $gamma $kappa $t) $R))))
           (list $conj (: $forall (&cm $gamma $iota $kappa $l $capv $R) $.))
           (list "" (Ind 1 (Ht (&* (IsLock*) (Locked $gamma $kappa $o) $R) (Ap $release $l $o)
                               $__ (Red (Invitation $iota $1 $capv))))))))
   (P "谓词" (IsLock*) "表示这样的知识: 值" $l "是一个容量为" $capv
      "的锁, 它保护资源" $R ". 由于这个锁要在并发环境中使用, 谓词"
      (Em "isLock") "是持续的, 这和我们之前看到的一样. 谓词"
      (Locked $gamma $kappa $o) "和" (Issued $gamma $t)
      "的作用与它们在票锁中的作用相同.")
   (P (Em "newLock") "的前条件要求创建锁时容量必须大于零. "
      "这是必需的, 因为实现中要对" $capv "取模, 而模零是没有定义的.")
   (P "最大的改动是加入了" (Em "邀请") ". 由于每个等待获取锁的线程"
      "都在数组的某一项上自旋, 而数组的长度是" $capv ", 所以至多有" $capv
      "个线程可以同时尝试获取锁.")
   (P "谓词" (Invitation $iota $n $capv) "表示对" $n "个邀请的所有权, 其中总共存在"
      $capv "个邀请. 创建锁时, 也会构造出" $capv "个邀请, 见" $newLock
      "的后条件. 为了获取锁, 需要一个邀请, 并把它交给锁. "
      "之后当线程释放锁时, 会交还一个邀请, 正如" $release
      "的后条件所示, 这样该线程以后就可以再次获取锁.")
   (P "由于邀请是不可复制的, 我们确保了至多有" $capv
      "个线程可以同时尝试获取锁. 邀请可以拆分和合并, 这意味着对"
      (&+ $n $m) "个邀请的所有权蕴涵对" $n "个和" $m "个邀请的分离的所有权.")
   (H3* "用幽灵状态表示邀请" #:id "sec-12.4")
   (P "邀请谓词用幽灵状态来实现, 所用的资源代数如下. 我们把资源代数的载体定义为"
      (MB (&= $M:script (&union (@ (&c* $NN $NN)) $bottom)) "."))
   (P "序对中的第一个数表示拥有多少个邀请, 第二个数表示总共存在多少个邀请.")
   (P "拥有的邀请不应当多于邀请的总数, 因此有效元素定义为"
      (MB (&= $V:script (cur0 (: (tu0 $n $m) $\| (&<= $n $m)))) "."))
   (P "由于应当能够合并与分离邀请, 我们把运算定义为"
      (MB (&= (&d* (tu0 $a $n) (tu0 $b $m))
              (Choice0 ((tu0 (&+ $a $b) $m) (Txt "若" (&= $n $m)))
                       ($bottom (Mtext "其他情况")))))
      "只有上界相同的邀请合并起来才有意义, 因此如果两个上界不相等, 运算就返回"
      $bottom ". 邀请不应当是可复制的, 为此核函数总是无定义的.")
   (P "有了这个资源代数, 我们现在把邀请定义为"
      (MB (&= (Invitation $gamma $a $n) (Own (tu0 $a $n) $gamma)) "."))
   ((Exercise #:id "e-12.1")
    "证明上面定义的资源代数满足资源代数的定义 (" (Ref "e-8.10")
    ") 中给出的要求.")
   (H3* "规约的实现" #:id "sec-12.5")
   (P "理解了邀请的用途之后, 我们现在可以证明实现满足规约了. 我们采用记号"
      (SeqP $o $i) "表示数的集合" (cur0 (: (&in $n $NN) $\| (&< (&<= $o $n) (&+ $o $i))))
      ", 并定义下面这些谓词:"
      (MB (Tab "right left"
               (list (&= (IsLock*) $) (: $exists (&cm $a $n (&in $delta $epsilon)) $.))
               (list "" (&* (&= $l (tu0 $a $n $capv)) (&< $0 $capv) $))
               (list "" (Inv (LockInv $gamma $iota $kappa $a $capv $n $R) $delta))
               (list (&= (LockInv $gamma $iota $kappa $a $capv $n $R) $) (: $exists (&cm $o $i $xs) $.))
               (list "" (&* (&hook $n (@ (&+ $o $i))) (&hook* $a $xs)
                            (&= (Ap $length $xs) $capv) $))
               (list "" (&* (Invitation $iota $i $capv) (Own (AuthE $o (SeqP $o $i)) $gamma) $))
               (list "" (StateP $gamma $kappa $capv $o $R $xs))
               (list (&= (StateP $gamma $kappa $capv $o $R $xs) $)
                     (: (@ (&* (Own (FragE $o $empty) $gamma) $R (BothP $kappa)
                               (&= $xs (NthTrue $capv (&rem $o $capv)))))
                        $disj))
               (list "" (: (@ (&* (Issued $gamma $o) (RightP $kappa)
                                  (&= $xs (Replicate $falseS $capv))))
                           $disj))
               (list "" (@ (&* (Issued $gamma $o) (LeftP $kappa)
                               (&= $xs (NthTrue $capv (&rem $o $capv))))))
               (list (&= (Issued $gamma $t) $) (Own (FragE $epsilon (setE $t)) $gamma))
               (list (&= (Locked $gamma $kappa $o) $) (&* (Own (FragE $o $empty) $gamma) (RightP $kappa)))))
      "在下面几个小节中, 我们从高层次上描述这些谓词, 并把若干有用而核心的性质"
      "表述为引理, 之后给出证明时会回头引用它们. "
      "希望这能让读者更容易理解各个部分是如何配合在一起的.")
   (H4. "幽灵状态" #:id "sec-12.5.1" #:switch? #f)
   (P "幽灵名为" $gamma "的幽灵状态是用资源代数"
      (AuthP (: (Opt (ExP $NN)) $c* (@ (app (_ $PP (It "fin")) $NN))))
      "定义的. 这与票锁中使用的资源代数相同. 直觉上, 这个资源代数的元素是一个序对, "
      "其中第一个元素可以包含关于" $o "的值的知识, 它表示持有这张票的线程"
      "当前持有或可以获取锁; 第二个元素是关于当前存在哪些票的知识.")
   (P "我们使用" (Em "无交") "并, 这样关于某张票存在的部分知识只能存在一份. "
      "因此我们有下面的引理:")
   ((Lemma #:id "e-12.2")
    "只有一个线程能够知道某张票已经发出."
    (MB (&wand (&* (Own (FragE $epsilon (setE $t)) $gamma)
                   (Own (FragE $epsilon (setE $t)) $gamma))
               $bottom)))
   (P "类似地, 围绕" $o "的值的独占构造保证了这一信息也只能存在一份.")
   ((Lemma #:id "e-12.3")
    "只有一个线程能够拥有关于" $o "的部分信息."
    (MB (&wand (&* (Own (FragE $o $empty) $gamma) (Own (FragE $o $empty) $gamma))
               $bottom)))
   (P "谓词" (LeftP $kappa) ", " (RightP $kappa) "和" (BothP $kappa)
      "是用资源代数" (&c* (Opt (ExP $1)) (Opt (ExP $1)))
      "定义的, 其中" $1 "表示只有一个元素" $unit "的单位资源代数:"
      (MB (split16 (&= (LeftP $kappa) (Own (tu0 $unit $epsilon) $kappa))
                   (&= (RightP $kappa) (Own (tu0 $epsilon $unit) $kappa))
                   (&= (BothP $kappa) (Own (tu0 $unit $unit) $kappa)))
          "."))
   ((Lemma #:id "e-12.4")
    "资源" (BothP $kappa) "可以拆分为" (LeftP $kappa) "和" (RightP $kappa)
    ", 而" (LeftP $kappa) "和" (RightP $kappa) "可以重新合并为" (BothP $kappa) "."
    (MB (Lines (&wand (BothP $kappa) (&* (LeftP $kappa) (RightP $kappa)))
               (&wand (&* (LeftP $kappa) (RightP $kappa)) (BothP $kappa)))))
   ((Lemma #:id "e-12.5")
    "除了" (Ref "e-12.4") "中的那些组合之外, " (LeftP $kappa) ", "
    (RightP $kappa) "和" (BothP $kappa) "的任何其他组合都是无效的.")
   (P "这两条引理都直接由资源代数的定义以及规则" (RN "Own-op") "和"
      (RN "Own-valid") "得出.")
   (H4. #:id "sec-12.5.2" #:switch? #f "谓词" (Em "isLock"))
   (P "谓词" (Em "isLock") "断言" $a "和" $n "的存在, 其中" $a
      "是数组值, 而" $n "是指向下一张票的下标的位置. 等式"
      (&= $l (tu0 $a $n $capv)) "描述了锁的物理表示. 不等式"
      (&< $0 $capv) "用来约束" $capv ", 使我们能用它做带余除法. 最后, "
      (Em "isLock") "包含了我们将在下一小节中描述的不变式.")
   (H4. "不变式" #:id "sec-12.5.3" #:switch? #f)
   (P "不变式" (Em "lockInv") "断言三样东西的存在. 一个自然数" $o
      ", 表示持有这张票的线程当前持有或可以获取锁. 数" $i
      ", 表示当前有多少个线程在等待获取锁. 最后, " $xs
      "是一个布尔值的列表, 对应于数组的当前内容.")
   (P "不变式包含关于" $n "的指向谓词 (来自谓词" (Em "isLock") ")"
      (MB (&hook $n (&+ $o $i)) ".")
      "正如人们所预期的, " $n "指向当前获准进入锁的票与等待锁的线程数之和.")
   (P "在不变式内部, 我们有权威部分"
      (MB (Own (AuthE $o (SeqP $o $i)) $gamma) "."))
   (P "锁总是知道" $o "的值以及所有存在的票. "
      "这里我们相对于票锁中对应的部分作了一个重要的改动. "
      "在票锁中, 票的集合总是从" $0 "开始, 并且只在发出新票时扩大. "
      "在某种意义上, 票在使用之后并没有被" (Q "清理掉")
      ". 对于ABQL, 票的集合从" $o "开始是很重要的. 这意味着每当" $o
      "增大时, 我们都知道所有小于" $o "的票都已不复存在. "
      "因此我们有下面的引理.")
   ((Lemma #:id "e-12.6")
    "由" (Issued $gamma $t) " {译注: 原文此处写作" (Issued $gamma $o)
    ", 与下式及结论中的" $t "不符, 应为笔误.} "
    "和不变式的内容可以得出"
    (&< (&<= $o $t) (&+ $o $i)) ". 更确切地说,"
    (MB (&wand (&* (Own (FragE $epsilon (setE $t)) $gamma)
                   (Own (AuthE $o (SeqP $o $i)) $gamma))
               (&* (Own (FragE $epsilon (setE $t)) $gamma)
                   (Own (AuthE $o (SeqP $o $i)) $gamma)
                   (&< (&<= $o $t) (&+ $o $i))))
        "."))
   (P "这条引理不难证明. 假设拥有这两份幽灵状态. 由" (RN "Own-op") "和"
      (RN "Own-valid") ", 资源代数中这两个元素的积也被拥有, 并且是有效的. "
      "由权威资源代数和无交集合资源代数的定义, 这蕴涵"
      (&sube (setE $t) (SeqP $o $i)) ". 按照" (Em "seq")
      "的定义, 这就意味着我们有引理中的界. "
      "票锁的证明用不到这个更紧的界, 但对于ABQL它是必需的.")
   (P "不变式还包含关于邀请的幽灵状态, 我们已经描述过它. 它在不变式内部以"
      (MB (Invitation $iota $i $capv))
      "的形式使用. 这建立了这样的联系: " $i "是锁所拥有的邀请的个数. 如果当前有"
      $i "个线程在等待锁, 那么锁当前就拥有" $i
      "个邀请. 这对应于规约中的如下做法: 调用" (Em "acquire")
      "时, 线程交出一个邀请, 而调用" (Em "release")
      "时, 邀请被交还. 在此期间, 邀请被" (Q "存放")
      "在锁中. 如前所述, 加入邀请是为了约束可以等待锁的线程数. "
      "事实上, 我们有下面这个关键性质:")
   ((Lemma #:id "e-12.7")
    "不变式中的" (Invitation $iota $i $capv) "确立了不等式" (&<= $i $capv) "."
    (MB (&wand (Invitation $iota $i $capv) (&<= $i $capv))))
   (P "这条引理由邀请的定义, " (RN "Own-valid")
      "以及资源代数有效性的定义得出. 在证明" (Em "wait")
      "的规约时, 这条引理是必不可少的.")
   (H4. #:id "sec-12.5.4" #:switch? #f "锁的" (Em "状态"))
   (P "析取式" (StateP $gamma $kappa $capv $o $R $xs)
      "表示锁的当前状态. 第一个析取支对应于锁处于" (Em "打开")
      "状态, 这个析取支包含资源" $R ", 因为锁在这一状态下拥有该资源. "
      "最后一个析取支对应于锁处于" (Em "关闭")
      "状态. 我们把中间的析取支称为" (Em "开闭")
      ". 它是必需的, 因为释放函数在重新打开锁时分" (Em "两")
      "个原子步进行. 在这两步之间, 锁既不是关闭的, 也不是打开的. "
      "因此这个析取式在" (Em "release") "的证明中至关重要.")
   (Center state-diagram)
   (P "在第一个和第三个析取支中, " (NthTrue $capv (&rem $o $capv))
      "表示一个长度为" $capv "的布尔值数学序列, 除了下标" (&rem $o $capv)
      "处为" $true:k "之外, 每个下标处都是" $false:k ".")
   (H4. #:id "sec-12.5.5" #:switch? #f (Em "issued") "令牌")
   (P "令牌" (Issued $gamma $t) "表示票" $t
      "已经发出这一信息. 这个令牌的关键性质是: 如果拥有资源"
      (Issued $gamma $o) ", 就可以得出锁是打开的.")
   ((Lemma #:id "e-12.8")
    "拥有" (Issued $gamma $o) "就足以得出锁是打开的."
    (MB (&wand (&* (Issued $gamma $o) (StateP $gamma $kappa $capv $o $R $xs))
               (@ (&* (Own (FragE $o $empty) $gamma) $R (BothP $kappa)
                      (&= $xs (NthTrue $capv (&rem $o $capv))))))))
   (P "这是因为按照" (Ref "e-12.2") ", " (Issued $gamma $o)
      "与它自身不相容, 这在" (Em "state") "析取式的" (Em "开闭") "分支和"
      (Em "关闭") "分支中会导致矛盾.")
   (H4. #:id "sec-12.5.6" #:switch? #f "谓词" (Em "locked"))
   (P "谓词" (Locked $gamma $kappa $o) "表示这样的知识: 锁当前被锁住, "
      "同时还有关于" $o "实际是什么的知识. 之所以包含幽灵状态"
      (RightP $kappa) ", 是为了能够得出锁处于" (Em "锁住")
      "状态. 这一点成立, 因为" (Em "打开") "状态包含" (BothP $kappa)
      ", 而" (Em "开闭") "状态包含" (RightP $kappa) ", 按照"
      (Ref "e-12.5") ", 它们都与" (RightP $kappa) "矛盾.")
   ((Lemma #:id "e-12.9")
    "由" (Locked $gamma $kappa $o) "可以得出锁是关闭的."
    (MB (&wand (&* (Locked $gamma $kappa $o) (StateP $gamma $kappa $capv $o $R $xs))
               (&* (Issued $gamma $o) (LeftP $kappa)
                   (&= $xs (NthTrue $capv (&rem $o $capv)))))))
   (H3* "证明" #:id "sec-12.6")
   (P "我们现在为每个函数证明其规约.")
   (H4. #:id "sec-12.6.1" #:switch? #f $newLock "的证明")
   (P "我们只在高层次上勾勒" (Em "newLock")
      "的证明, 因为它相当平凡. 执行" $alloc_N "并用"
      (Store (@ (&+l $array $0)) $true:k) "在第一个下标处写入" $true:k
      "之后, 我们知道返回的值表示一个下标零处为" $true:k ", 其余下标处都为"
      $false:k "的数组. 然后我们可以提供一个相匹配的布尔值序列作为见证, 来确立谓词"
      (Em "isLock") ". 对于" $n ", 我们提供见证" $0
      ". 然后我们必须分配一个不变式以及它所需要的幽灵状态. "
      "这两件事都可以用适当的分配规则和框架来完成. 确立不变式中的"
      (Em "state") "析取式时, 我们证明与锁处于打开状态相对应的那个析取支.")
   (H4. #:id "sec-12.6.2" #:switch? #f $acquire "的证明")
   (P "对于函数" (Em "acquire") ", 我们必须证明下面的规约:"
      (MB (Ht (&* (IsLock*) (Invitation $iota $1 $capv)) (Ap $acquire $l)
              $o (&* (Locked $gamma $kappa $o) $R)))
      "回忆一下, 这个函数由下面的" |$lambda_ref,conc| "代码定义."
      (MB (Tab "right left"
               (list (Def (Ap $acquire $l)) (split2 $let:k (&:= $next (Proj $2 $l)) $in:k))
               (list "" (split2 $let:k (&:= $ticket (Ap $FAA $next $1)) $in:k))
               (list "" (: (Ap $wait $l $ticket) $\;))
               (list "" $ticket))))
   (P "由谓词" (Em "isLock") ", 我们知道" $l "是一个三元组, 并且存在一个位置"
      $n ", 它是这个三元组的第二个元素. 利用这些事实和结构规则, "
      "我们可以单步走过投影和第一个" $let:k "表达式. 现在我们对表达式"
      (Ap $FAA $n $1) "应用绑定规则. 由于" $FAA
      "是一个原子表达式, 我们可以打开锁不变式. 打开锁不变式后, 我们知道存在自然数"
      $o "和" $i ", 使得" $n "指向" (&+ $o $i)
      ". 有了这个指向谓词, 我们可以应用规则" (RN "Ht-faa") ", 之后我们知道"
      (MB (&hook $n (&+ $o $i $1)))
      "并且表达式" (Ap $FAA $n $1) "求值为值" (&+ $o $i) ".")
   (P "我们现在必须关闭不变式, 按照定义, 这意味着我们必须证明:"
      (MB (Lines (: $exists (&cm $o $i $xs) $.
                    (&* (&hook $n (@ (&+ $o $i))) (&hook* $a $xs)
                        (&= (Ap $length $xs) $capv) (Invitation $iota $i $capv) $))
                 (Ind 2 (&* (Own (AuthE $o (SeqP $o $i)) $gamma)
                            (StateP $gamma $kappa $capv $o $R $xs)))))
      "不变式中我们不再拥有的唯一部分是" (&hook $n (&+ $o $i))
      ". 我们现在拥有的是" (&hook $n (&+ $o $i $1))
      ". 因此, 关闭不变式时, 我们必须要么提供" (&+ $o $1) "作为" $o
      "的见证, 要么提供" (&+ $i $1) "作为" $i "的见证. 由于" $o
      "表示当前谁可以进入锁的下标, 而" $i "表示有多少个线程在等待, 所以只有增加"
      $i "才是合理的. 因此我们提供" $o "作为" $o "的见证, 提供"
      (&+ $i $1) "作为" $i "的见证. 对于" $xs
      ", 我们提供与打开不变式时得到的相同的值. 由于我们只改变了" $i
      ", 可以把不变式中不依赖于" $i "的部分框架掉. 指向断言"
      (&hook $n (&+ $o $i $1)) "也可以框架掉, 因为我们挑选" $i
      "时恰好使它与取值并相加之后的指向断言相匹配.")
   (P "为了关闭不变式, 我们现在剩下要证明的是"
      (MB (&* (Invitation $iota (&+ $i $1) $capv)
              (Own (AuthE $o (SeqP $o (&+ $i $1))) $gamma))
          "."))
   (P "从打开不变式我们得到" (Invitation $iota $i $capv) ", 从规约的前条件我们得到"
      (Invitation $iota $1 $capv) ". 我们可以把这两个事实合并, 得到"
      (Invitation $iota (&+ $i $1) $capv) ", 并在后条件中把同样的东西框架掉.")
   (P "为了证明第二项, 我们必须更新打开不变式时得到的权威幽灵状态, 即"
      (AuthE $o (SeqP $o $i)) ". 我们可以把它更新为"
      (&d* (AuthE $o (&union (SeqP $o $i) (setE (&+ $o $i))))
           (FragE $epsilon (setE (&+ $o $i))))
      ". 积的第一部分恰好是关闭不变式所需要的, 第二部分是"
      (Issued $gamma (&+ $o $i)) " {译注: 原文此处及下一段写作"
      (Issued $epsilon (&+ $o $i)) ", 应为笔误.}, 之后调用" (Em "wait") "时会用到它.")
   (P "关闭不变式之后, 我们可以对" $let:k "表达式求值, 然后剩下"
      (MB (: (Ap $wait $l (@ (&+ $o $i))) $\; (&+ $o $i))))
   (P "由于这段代码是两个表达式的顺序组合, 我们应用顺序规则. 我们有谓词"
      (Em "isLock") ", " (Issued $gamma (&+ $o $i)) "以及代码"
      (Ap $wait $l (@ (&+ $o $i))) ". 这符合" $wait
      "的规约, 于是我们应用它. 该规约的后条件给出资源" $R "和"
      (Locked $gamma $kappa (&+ $o $i)) ". 此外, 最后一个表达式求值为"
      (&+ $o $i) ". 这与规约的后条件恰好匹配, 通过框架就完成了证明.")
   (H4. #:id "sec-12.6.3" #:switch? #f $wait "的证明")
   (P "我们现在为函数" (Em "wait") "证明规约."
      (MB (: (Ht (&* (IsLock*) (Issued $gamma $t)) (Ap $wait $l $t)
                 $__ (&* (Locked $gamma $kappa $t) $R)) "."))
      "回忆一下, " (Em "wait") "的实现是"
      (MB (Tab "right left"
               (list (Def (Ap $wait $l $t)) (split2 $let:k (&:= $array (Proj $1 $l)) $in:k))
               (list "" (split2 $let:k (&:= $i (&rem $t (@ (Proj $3 $l)))) $in:k))
               (list "" (If (Deref (@ (&+l $array $i))) $unit (@ (Ap $wait $l $t)))))))
   (P "这个定义是递归的, 因此我们应用规则" (RN "Ht-Rec")
      ", 并假定规约对任何递归调用都成立.")
   (P "由谓词" (Em "isLock") ", 我们知道" $l "是一个三元组, 并且存在一个值" $a
      ", 它是三元组的第一个元素, 以及一个自然数" $capv
      ", 它是三元组的第三个元素. 有了这些信息, 我们可以单步走过投影和"
      $let:k "表达式. 然后我们用绑定规则聚焦于条件"
      (MB (Deref (@ (&+l $array $i))))
      "现在我们打开不变式, 它包含这样的信息: 存在一个" $xs "使得"
      (&hook* $array $xs) ". 为了让这个表达式有意义, 下标必须小于数组的长度. "
      "幸运的是, 我们从不变式知道数组的长度是" $capv ", 而" (&rem $t $capv)
      "必定小于" $capv ". 由此我们可以证明读取表达式求值为一个布尔值" $b ", 其中"
      (MBL (Mtext "(50)") (&= $b (_ $xs (&rem $t $capv)))))
   (P "由于" $b "是布尔值, 它要么是true要么是false, 我们对" $b "进行情况分析.")
   (P "我们首先考虑" (&= $b $falseS) "的情况, 因为它是最简单的情况. 只需证明:"
      (MB (If $false:k $unit (@ (Ap $wait $l $t))))
      "在关闭不变式之前, 我们无法沿着代码向前走. "
      "我们仍然拥有打开不变式时得到的一切, 所以只需用完全相同的值作为见证来关闭不变式. "
      "然后我们应用" (RN "Ht-If-False") ", 剩下的代码是"
      (MB (Ap $wait $l $t))
      "这是对" (Em "wait") "的一次递归调用, 现在我们可以应用之前使用"
      (RN "Ht-Rec") "规则时所假定的规约. 第一种情况就此完成.")
   (P "在第二种情况下, 我们有" (&= $b $trueS)
      ". 直觉上, 我们之所以处于这种情况, 是因为锁是打开的. "
      "不仅锁是打开的, 我们的票" $t "还应当等于现在获准进入锁的那张票, 即" $o
      ". 如果能证明这一点, 我们就有" (Issued $gamma $o) ", 然后就可以用"
      (Ref "e-12.8") "得出锁是打开的.")
   (P "考虑不变式中的" (StateP $gamma $kappa $capv $o $R $xs) "部分:"
      (MB (Lines (: (@ (&* (Own (FragE $o $empty) $gamma) $R (BothP $kappa)
                           (&= $xs (NthTrue $capv (&rem $o $capv)))))
                    $disj)
                 (: (@ (&* (Issued $gamma $o) (RightP $kappa)
                           (&= $xs (Replicate $falseS $capv))))
                    $disj)
                 (: (@ (&* (Issued $gamma $o) (LeftP $kappa)
                           (&= $xs (NthTrue $capv (&rem $o $capv)))))
                    "."))))
   (P "析取式的第二种情况包含等式"
      (MB (&= $xs (Replicate $falseS $capv)))
      "它表明" $xs "是一个只包含false的列表. 这是一个矛盾, "
      "因为我们刚刚在数组的某个下标处读到了true. 具体来说, 我们知道"
      (&= $b $trueS) "且" (&= $b (_ $xs (&rem $t $capv)))
      ". 很容易证明" (&= $xs (Replicate $falseS $capv)) "蕴涵对任何小于" $capv
      "的" $i "都有" (&= $xs_i $falseS) ". 而由于" (&rem $t $capv)
      "必定小于" $capv ", 我们就得到了所要的矛盾.")
   (P "剩下的两种情况都包含等式" (&= $xs (NthTrue $capv (&rem $o $capv)))
      ". 把它与等式 (50) 结合起来, 我们得到"
      (MB (&= (_ (NthTrue $capv (&rem $o $capv)) (&rem $t $capv)) $trueS) "."))
   (P "回忆一下, " (NthTrue $capv (&rem $o $capv)) "表示一个只在下标"
      (&rem $o $capv) "处包含true的列表. 因此上式蕴涵"
      (MBL (Mtext "(51)") (: (&equiv $o $t) $quad (@ (: (Mi "mod") $capv))) "."))
   (P "遗憾的是, 这还不足以证明" (&= $t $o) ". 例如, 仍然可能有"
      (&= $t (&- $o $capv)) "或" (&= $t (&+ $o $capv))
      ". 然而, 考虑到ABQL的工作方式, 这两种情况实际上都不可能发生."
      (Ul (Li "我们永远不可能拿着一张小于" $o "的票. 否则早就轮到我们获取锁了.")
          (Li "我们的票不可能大于" (&+ $o $capv) ". 直觉上, " (&- $t $o)
              "表示当前在排队获取锁时排在我们前面的线程数. 但由于至多有" $capv
              "个线程可以等待锁, 我们在队列中的位置不可能大于" $capv ".")))
   (P "幸运的是, 这两种直觉都已编码在定义中, 并且可以如下证明.")
   (P "我们有" (&= (Issued $gamma $t) (Own (FragE $epsilon (setE $t)) $gamma)) "和"
      (Own (AuthE $o (SeqP $o $i)) $gamma) ". 利用" (Ref "e-12.6") ", 我们有"
      (MB (&< (&<= $o $t) (&+ $o $i)))
      "这表明了上面的第一项, 即" $t "不可能小于" $o ".")
   (P "从打开不变式, 我们有" (Invitation $iota $i $capv) ". 因此我们可以用"
      (Ref "e-12.7") "得出" (&<= $i $capv) ". 与上面的结论放在一起, 我们就有了第二项."
      (MB (&<= (&< $t (&+ $o $i)) (&+ $o $capv)) "."))
   (P "这足以证明" (&= $t $o) ". 细节留作练习.")
   ((Exercise #:id "e-12.10")
    "证明: 给定" (&in (&cm $capv $t $o) $ZZ) ", 其中" (&< $0 $capv) "且"
    (&< (&<= $o $t) (&+ $o $capv)) ", 等式" (&= (&rem $t $capv) (&rem $o $capv))
    "蕴涵" (&= $t $o) ".")
   (P "这意味着在剩下的两种情况中, 我们都有" (Issued $gamma $o)
      ", 并且按照" (Ref "e-12.2") ", 我们现在知道锁必定处于与打开相对应的状态.")
   (P "换句话说, 从打开锁不变式, 我们现在还有" (BothP $kappa) ", 资源" $R
      "以及部分信息" (Own (FragE $o $empty) $gamma) ". 然后我们可以把"
      (BothP $kappa) "拆分为" (LeftP $kappa) "和" (RightP $kappa)
      ". 这意味着我们有" (Issued $gamma $o) ", " (LeftP $kappa)
      ", 并且从打开不变式还有" (&= $xs (NthTrue $capv (&rem $o $capv)))
      ". 这些恰好是证明不变式中析取式的" (Em "关闭")
      "状态所需要的东西. 因此我们可以为" $o ", " $i "和" $xs
      "提供最初得到的相同变量来关闭不变式, 然后进行框架.")
   (P "我们现在已经关闭了不变式, 可以沿着代码进一步向前走. 我们使用规则"
      (RN "Ht-If-True") ", 剩下"
      (MB $unit)
      "因此, 唯一剩下要证明的是后条件. 它包括" $R "和"
      (&= (Locked $gamma $kappa $o) (&* (Own (FragE $o $empty) $gamma) (RightP $kappa)))
      ". 由于这两者我们都从不变式得到了, 它们都可以通过框架得出.")
   (H4. #:id "sec-12.6.4" #:switch? #f $release "的证明")
   (P "在本节中, 我们描述函数" (Em "release") "的规约的证明. 回忆一下规约:"
      (MB (Ht (&* (IsLock*) (Locked $gamma $kappa $o) $R) (Ap $release $l $o)
              $__ (Invitation $iota $1 $capv)))
      "还要回忆一下" (Em "release") "的定义如下."
      (MB (Tab "right left"
               (list (Def (Ap $release $l $o)) (split2 $let:k (&:= $array (Proj $1 $l)) $in:k))
               (list "" (split2 $let:k (&:= $capv (Proj $3 $l)) $in:k))
               (list "" (: (Store (&+l $array (@ (&rem $o $capv))) $false:k) $\;))
               (list "" (Store (&+l $array (@ (&rem (&+ $o $1) $capv))) $true:k)))))
   (P "利用谓词isLock中的事实, 我们可以对两个" $let:k "表达式求值, 剩下"
      (MB (Lines (: (Store (&+l $array (@ (&rem $o $capv))) $false:k) $\;)
                 (Store (&+l $array (@ (&rem (&+ $o $1) $capv))) $true:k))))
   (P "在继续之前, 让我们退一步, 想想证明必须如何进行. "
      "在上面的代码中, 有两个写入数组的存储操作. "
      "由于数组的指向谓词在不变式内部, 我们必须打开不变式两次. "
      "每次打开不变式, 我们都必须考虑不变式中的析取式"
      (StateP $gamma $kappa $capv $o $R $xs) ".")
   (P "由于第一次打开不变式时锁是关闭的, 我们应当能够得出它处于"
      (Em "关闭") "状态. 然后我们把数组中唯一的" $true:k "值设为" $false:k
      ". 因此, 我们必须以" (Em "开闭")
      "状态关闭不变式. 第二次打开不变式时, 我们应当能够得出析取式仍处于"
      (Em "开闭") "状态. 最后, 在最后一个存储操作之后, 我们应当能够以"
      (Em "打开") "状态关闭不变式.")
   (P "我们用绑定规则聚焦于第一个存储操作."
      (MB (Store (&+l $array (@ (&rem $o $capv))) $false:k))
      "现在我们打开不变式, 得到" $o^ ", " $i "和" $xs "的存在, 使得"
      (MB (Lines (&* (&hook $n (@ (&+ $o^ $i))) (&hook* $array $xs)
                     (&= (Ap $length $xs) $capv) $)
                 (&* (Invitation $iota $i $capv) (Own (AuthE $o^ (SeqP $o^ $i)) $gamma)
                     (StateP $gamma $kappa $capv $o^ $R $xs)))))
   (P "由于我们有" (RightP $kappa) ", 可以得出析取式"
      (StateP $gamma $kappa $capv $o^ $R $xs)
      "处于最后一个状态, 因为第一个分支包含" (BothP $kappa) ", 第二个分支包含"
      (RightP $kappa) " -- " "两者与" (RightP $kappa)
      "结合都会导致矛盾. 因此我们额外知道"
      (MB (&* (Issued $gamma $o^) (LeftP $kappa) (&= $xs (NthTrue $capv (&rem $o^ $capv)))) "."))
   (P "关闭不变式时, 我们要证明状态析取式的中间部分, 因此我们的目标是证明"
      (MB (&* (Issued $gamma $o^) (RightP $kappa) (&= $xs (Replicate $falseS $capv))) "."))
   (P "唯一需要花力气的是" (&= $xs (Replicate $falseS $capv))
      ", 因为其他性质都可以框架掉. 幸运的是, 这正是我们期望在单步走过存储操作之后"
      "能够证明的, 因为这个操作本来就是要把数组中唯一的" $true:k "改写为"
      $false:k ". 但请注意, 我们是用值" $o "来设置数组的, 而来自不变式的信息是用"
      $o^ "来描述" $true:k "值在列表中的位置的. 因此我们要证明" $o "和" $o^
      "实际上是相等的. 为此, 我们把前条件中" (Locked $gamma $kappa $o) "谓词里的"
      (Own (FragE $o $empty) $gamma) "与不变式中的"
      (Own (AuthE $o^ (SeqP $o^ $i)) $gamma) "结合起来.")
   (P "现在我们有" (&= $xs (NthTrue $capv (&rem $o^ $capv))) "以及代码"
      (MB (Store (&+l $array (@ (&rem $o $capv))) $false:k))
      "由此我们可以证明后条件" (&= $xs (Replicate $falseS $capv))
      ". 这正是以" (Em "开闭") "状态关闭不变式所需要的. 其余的一切我们都框架掉.")
   (P "现在我们聚焦于下一个存储操作. 我们仍然拥有开始时的那些资源, "
      "只是现在我们拥有的不是" (RightP $kappa) "而是" (LeftP $kappa) ", 代码是"
      (MB (Store (&+l $array (@ (&rem (&+ $o $1) $capv))) $true:k)))
   (P "我们再次打开不变式. 与之前用" (RightP $kappa)
      "来确定锁中析取式的状态类似, 我们现在用" (LeftP $kappa)
      "来确定锁仍处于开闭状态. 因此我们有" (&= $xs (Replicate $falseS $capv)) "和"
      (&hook $array (Replicate $falseS $capv)) ". 执行存储操作之后, 我们就有"
      (MB (&hook $array (NthTrue $capv (&rem (@ (&+ $o $1)) $capv)))))
   (P "现在我们准备最后一次关闭不变式. 以打开状态关闭不变式时, "
      "我们必须提供三个见证并证明下面的式子."
      (MB (Tab "left"
               (list (: $exists (&cm $o $i $xs) $.
                        (&* (&hook $n (@ (&+ $o $i))) (&hook* $a $xs)
                            (&= (Ap $length $xs) $capv) $)))
               (list (Ind 2 (&* (Invitation $iota (@ (&- $i $1)) $capv)
                                (Own (AuthE $o (SeqP $o $i)) $gamma) $)))
               (list (Ind 2 (&* (Own (FragE $o $empty) $gamma) $R (BothP $kappa)
                                (&= $xs (NthTrue $capv (&rem $o $capv)))))))))
   (P "对于" $o ", 我们提供" (&+ $o $1) ", 因为现在我们实际上把数组中的true值向左"
      "移动了一个元素. 对于" $xs ", 我们提供"
      (NthTrue $capv (&rem (@ (&+ $o $1)) $capv)) ". 打开不变式时, " $xs
      "中的每一项都是false, 但我们已经把一项更新为true. 对于" $i
      ", 我们提供" (&- $i $1) ". 之所以这样做, 是因为不变式包含"
      (&hook $n (&+ $o $i)) ", 而由于我们在" $o "的位置上提供了" (&+ $o $1)
      ", 就必须确立" (&hook $n (&+ (@ (&+ $o $1)) $i))
      ". 但我们并没有改变" $n "所指向的东西, 所以我们仍然只有"
      (&hook $n (&+ $o $i)) ". 让这一点成立的唯一办法是用" (&- $i $1) "作为" $i
      "的见证.")
   (P "有了这样选择的见证, 我们可以立刻把" $R
      "和数组的指向谓词框架掉. 关于长度的等式显然成立. 我们通过用"
      (RN "Own-op") "把手中的" (LeftP $kappa) "和" (RightP $kappa)
      "合并起来, 再进行框架, 来证明" (BothP $kappa) ".")
   (P "对于指向谓词, 我们有" (&hook $n (&+ $o $i)) ", 要证明"
      (&hook $n (&+ $o $1 (@ (&- $i $1)))) ". 由于我们处理的是自然数, "
      (&+ (@ (&+ $o $1)) (@ (&- $i $1))) "只有在" $i "大于" $0 "时才等于"
      (&+ $o $i) ". 因此, 如果能证明" $i "大于" $0 ", 我们就有了这个指向谓词.")
   (P "从打开不变式, 我们既有"
      (&= (Issued $gamma $o) (Own (FragE $epsilon (setE $o)) $gamma)) ", 又有"
      (Own (AuthE $o (SeqP $o $i)) $gamma) ". 我们可以用" (RN "Own-op")
      "把它们合并, 然后由规则" (RN "Own-valid") "得出"
      (MB (&d* (FragE $epsilon (setE $o)) (AuthE $o (SeqP $o $i))))
      "是有效的. 由权威资源代数中有效性的定义, 这蕴涵"
      (&in $o (SeqP $o $i)) ". 如果" $i "是" $0 ", 那么" (SeqP $o $i)
      "就是空集, 所以这不可能. 有了这个事实, 我们可以把目标"
      (&hook $n (@ (&+ (@ (&+ $o $1)) (@ (&- $i $1))))) "改写为"
      (&hook $n (&+ $o $i)) ", 然后就可以把它框架掉.")
   (P "注意, 由于我们在关闭不变式时把" $i "的值减了一, 我们只需证明"
      (Invitation $iota (&- $i $1) $capv) ". 另一方面, " (Em "release")
      "的后条件要求我们证明" (Invitation $iota $1 $capv)
      ". 这两者恰好相加吻合. 利用" (RN "Own-op") ", 我们把手中的" $i
      "个邀请拆分为一份带有" $1 "个邀请的幽灵状态和一份带有" (&- $i $1)
      "个邀请的幽灵状态. 然后我们就可以把上述两个目标都框架掉.")
   (P "唯一剩下要证明的是:"
      (MB (&* (Own (AuthE (&+ $o $1) (SeqP (&+ $o $1) (&- $i $1))) $gamma)
              (Own (FragE (&+ $o $1) $empty) $gamma))))
   (P "为此, 我们有打开不变式得到的" (Own (FragE $epsilon (setE $o)) $gamma) "和"
      (Own (AuthE $o (SeqP $o $i)) $gamma) ", 以及原来的前条件中"
      (Locked $gamma $kappa $o) "谓词里的" (Own (FragE $o $empty) $gamma)
      ". 显然我们必须做一次保框更新才能达到目的. 具体来说, 我们需要保框更新"
      (MB (&~> (&d* (FragE $o $empty) (FragE $epsilon (setE $o)) (AuthE $o (SeqP $o $i)))
               (&d* (FragE (&+ $o $1) $empty) (AuthE (&+ $o $1) (SeqP (&+ $o $1) (&- $i $1)))))
          ".")
      "{译注: 原文此式左边多了一个右括号, 已删去.}")
   ((Exercise #:id "e-12.11")
    "证明上面的保框更新.")
   (P "对这个保框更新使用规则" (RN "Ghost-update") ", 我们就完成了"
      (Em "release") "的证明.")
   (H3* "讨论" #:id "sec-12.7")
   (P "我们现在已经完成了ABQL规约的证明, ABQL是一种至多只能被固定数目的参与线程使用的锁. "
      "特别地, 我们看到了如何用邀请这一概念扩展票锁的规约来表达这些限制, "
      "并且我们用一个适合于邀请的资源代数验证了实现满足规约.")
   (H2. "并发模块的模块化规约" #:id "sec-13")
   (P "在前面几章中, 我们看到了若干涉及并发模块规约的例子和案例研究. "
      "特别地, 在" (Ref "sec-8.7") "中, 我们给出了一个简单计数器模块的几种不同的规约. "
      "一般来说, 很难弄清应该给一个(并发)模块什么样的" (Q "正确")
      "规约. 我们常常希望有一个足够一般的规约, 使它能被许多, 理想情况下是"
      (Em "所有可能的") "不同客户端使用. 在本章中, 我们给出一些" (Q "方法论上的建议")
      ", 说明如何为并发模块给出足够一般的模块化规约, 使它们可以被许多不同的客户端实例化. "
      "特别地, 我们给出并发计数器模块的一个新规约, 它" (Em "更加模块化")
      ", 意思是先前给出的规约都可以从它导出 (" (Em "无需参考计数器的代码")
      ", " (Em "只用到抽象谓词")
      "). 此外, 我们还展示计数器模块的这个模块化规约如何让我们给出票锁的一个模块化证明, "
      "即一个只依赖于计数器模块的" (Em "规约") ", 而" (Em "不") "依赖于具体实现的票锁证明. "
      "我们收录本章, 一个显而易见的原因是模块化正是我们一直以来努力追求的关键点, "
      "另一个原因是它给了我们一个额外的机会, 来展示Iris的高阶逻辑如何支持相当高级的模块化规约.")
   (P "我们介绍的方法论是一种" (Em "并发模块的模块化规约的高阶方法")
      ". 它源自 " (Cites 15) ", 而后者基于 " (Cites 6)
      ". 它与TaDa逻辑 " (Cites 1) " 中的逻辑原子性概念密切相关. "
      "其中的例子, 即并发计数器模块和票锁, 来自 " (Cites 3)
      ", 该文用TaDa风格的逻辑原子性对这些例子作了介绍和讨论. "
      "本章旨在作为并发模块的模块化规约这一主题的入门, 进一步的讨论请参阅上述参考文献.")
   (P "我们现在概述这一方法论的总体思想; 一开始理解它也许有点棘手, "
      "所以最简单的做法可能是先快速读一遍这段描述, 然后学习下面的例子, 再回过头来读这段描述.")
   (P "我们考虑带有某种状态以及若干操作该状态的方法的并发模块. "
      "一个具体的例子可以是并发栈模块. 为了给一个并发模块写规约, "
      "我们要决定抽象状态的数学模型应当是什么, 特别是这个模型如何允许共享. "
      "对于并发栈模块, 一个自然的选择是用一个自然数的数学序列来建模栈的抽象状态 "
      "(假设栈的元素就是自然数). 我们将用一个幽灵变量来记录模块抽象状态的内容, "
      "因此对于并发栈, 我们会有一个幽灵资源, 其内容是一个数的数学序列. "
      "现在考虑一个方法的规约. 通常, 它会涉及对模块抽象状态的修改. "
      "例如, 对于并发栈, push方法应当通过把被压入的元素插入到建模栈抽象状态的"
      "数学序列的前端来改变模块的抽象状态.")
   (P "由于我们处在并发环境中, 模块的状态" (Em "何时")
      "改变是有关系的, 而当抽象状态改变时, 客户端通常也必须更新它自己的一些不变式和协议. "
      "然而, 模块当然不可能知道不同的客户端希望在模块的抽象状态改变时如何更新它们的不变式. "
      "因此, 我们用一个视图转移来" (Em "参数化")
      "方法的规约, 这个视图转移 (1) 描述抽象状态应当如何改变, 并且 (2) 描述其他不变式应当如何更新. "
      "其思想是, 当我们证明模块方法的规约时, 就可以用这个视图转移来更新模块的抽象状态; "
      "通常, 我们接着还会证明模块的具体状态与模块的新抽象状态相匹配. "
      "因此, 必须证明模块的抽象状态可以按视图转移所描述的那样改变的, 是模块的"
      (Em "客户端") ", 因为客户端必须提供视图转移的证明. (" (Em "客户端")
      "能够证明模块的抽象状态可以改变, 这也许令人惊讶, 但请注意, 客户端只考虑模块的"
      (Em "抽象状态") ", 它是用幽灵状态记录的 -- " "在证明模块方法的规约时, "
      "我们会证明对模块实际" (Em "具体状态")
      "的修改与抽象状态的改变相匹配.) 由于模块无法知道客户端还有哪些其他不变式, "
      "我们也用旨在描述这些不变式的谓词来参数化规约.")
   (H3* "并发计数器模块的模块化规约" #:id "sec-13.1")
   (P (B "计数器的实现 ")
      "我们将考虑的计数器实现与" (Ref "sec-8.7") "中的相同, 只是我们额外添加了一个"
      (Em "弱增加") " (" $wk_incr ") 方法. 它的定义如下"
      (MB (&= (Ap $wk_incr $ell) (Store $ell (&+ $1 (Deref $ell)))) "."))
   (P "其用意是, 客户端只应当在知道这样做是安全的时候, 即客户端知道只有一个线程会增加计数器时, "
      "才调用弱增加方法. 由于这个增加操作不是原子的"
      " {译注: 原文此句到此为止, 没有说完.}")
   (P (B "计数器抽象状态的资源代数 ")
      "我们用一个自然数来建模计数器的抽象状态. 我们将用一个资源代数来记录计数器模块的抽象状态. "
      "这个资源代数是权威资源代数 (来自" (Ref "e-8.48")
      "), 它建立在分数资源代数 (来自" (Ref "e-8.17")
      ") 与自然数集合" $NN " (计数器抽象状态的模型的类型) 上的一致资源代数 (来自"
      (Ref "e-8.14") ") 之积上. 后两个资源代数之积不是有单位元的资源代数. "
      "为了应用权威资源代数的构造, 我们把这个积包在选项资源代数 (来自"
      (Ref "e-8.22") ") 中. 所得的构造是"
      (AuthP (Opt (@ (&c* (_ $QQ (Mn "01")) $NN)))) ".")
   (P "我们把对片段元素" (FragE $q $m) "的幽灵所有权断言"
      (Own (FragE $q $m) $gamma) "写作" (GFrag $gamma $q $m)
      ", 以反映对这个幽灵所有权断言的直觉读法: " (Q "有一个幽灵堆, 它以分数" $q "把"
      $gamma "映射到" $m)
      ". 特别地, 当分数" $q "为" (% $1 $k) "时, 我们写" (GSub $gamma (% $1 $k) $m)
      ". 当" (&= $q $1) "时, 我们写" (GFrag1 $gamma $m) ". 我们把对权威元素"
      (AuthE $1 $m) "的所有权断言" (Own (AuthE $1 $m) $gamma) "写作"
      (GAuth $gamma $m) ". 验证下面这些蕴涵对所有" (&cm $n $m) "和" (&cm $p $q)
      "都成立, 是一个简单的练习."
      (MBL (Mtext "(52)") (&vdash (&* (GFrag $gamma $q $m) (GFrag $gamma $q $n)) (&= $n $m)))
      (MBL (Mtext "(53)") (&vdash (&* (GFrag $gamma $p $m) (GAuth $gamma $n)) (&= $n $m)))
      (MBL (Mtext "(54)") (&dashvdash (&* (GFrag $gamma $p $m) (GFrag $gamma $q $m))
                                       (GFrag $gamma (&+ $p $q) $m)))
      (MBL (Mtext "(55)") (&vdash (&* (GFrag $gamma $1 $m) (GAuth $gamma $m))
                                  (: $fupd (&* (GFrag $gamma $1 $n) (GAuth $gamma $n))))))
   (P "第一条性质意味着, 每个拥有部分知识 (分数" $q "小于" $1
      ") 的人都对计数器的值意见一致; 第二条性质说明, 任何拥有部分知识的人都与权威部分在计数器的值上意见一致; "
      "第三条性质说明抽象谓词可以如何拆分; 最后一条性质说明, 任何完全拥有计数器片段状态和计数器权威状态的人, "
      "都可以同时更新两者.")
   ((Exercise #:id "e-13.1")
    "证明断言" (GFrag $gamma $q $m) "和" (GAuth $gamma $m) "的上述性质.")
   (P (B "模块化的计数器规约 ")
      "下面我们假定" $E:script "是一个无限的不变式名的集合.")
   (P "模块化的计数器规约如下, 我们在其后解释. 在" $wk_incr "的规约中, " $P "和" $Q
      "遍历Prop, " $v "遍历Val, " $q "遍历分数" (_ $QQ (Mn "01")) ", 而" $m "遍历" $NN "."
      (MB (Sp
           (list (: $exists (&: $Cnt (&-> $ValS $GhostName $InvName $PropS)) $.) "" "")
           (list "" (Pers (@ (∀ $v $gamma $c (&=> (Cnt $v $gamma $c) (Pers (Cnt $v $gamma $c)))))) "")
           (list $conj (HtM $E:script $True (ap $newCounter $unit) $v
                            (: $exists (&cm $gamma $c) $.
                               (&* (Cnt $v $gamma $c) (GFrag $gamma $1 $0)))) "")
           (list $conj (: $forall (&cm $gamma $c $P $Q $v) $.)
                 (: (pare (∀ $m (VSc (@ (&* (GAuth $gamma $m) $P))
                                     (@ (&* (GAuth $gamma $m) (app $Q $m))))))
                    $=>))
           (list "" "" (HtM $E:script (&* (Cnt $v $gamma $c) $P) (ReadP $v)
                            $u (&* (Cnt $v $gamma $c) (app $Q $u))))
           (list $conj (: $forall (&cm $gamma $c $P $Q $v) $.)
                 (: (pare (∀ $m (VSc (@ (&* (GAuth $gamma $m) $P))
                                     (@ (&* (GAuth $gamma (@ (&+ $m $1))) (app $Q $m))))))
                    $=>))
           (list "" "" (HtM $E:script (&* (Cnt $v $gamma $c) $P) (IncrP $v)
                            $u (&* (Cnt $v $gamma $c) (app $Q $u))))
           (list $conj (: $forall (&cm $gamma $c $P $Q $v $q $m) $.)
                 (: (pare (VSc (&* (GAuth $gamma $m) (GFrag $gamma $q $m) $P)
                               (&* (GAuth $gamma (@ (&+ $m $1))) $Q)))
                    $=>))
           (list "" "" (HtM $E:script (&* (Cnt $v $gamma $c) (GFrag $gamma $q $m) $P) (WkIncr $v)
                            $u (&* (&= $u $unit) (Cnt $v $gamma $c) $Q))))))
   (P "其思想是, 抽象谓词" (Cnt $v $gamma $c) "表示" $v
      "代表一个计数器, 其抽象状态保存在幽灵变量" $gamma "中, 并且它使用不变式名" $c
      ". 和往常一样, " (Cnt $v $gamma $c) "是持续的, 这样我们就可以在多个线程之间共享它.")
   (P $newCounter "的后条件说明创建了一个计数器, 而且计数器的抽象状态为" $0
      ". 计数器的客户端获得抽象状态的片段部分的所有权 (" (GFrag $gamma $1 $0)
      "), 这意味着如果客户端得以访问由计数器模块保管的权威部分 (" (GAuth $gamma $0)
      "), 它就可以更新计数器的抽象状态. 片段部分和权威部分一起, 从不同角度表示计数器的抽象状态. "
      "权威部分" (GAuth $gamma $0) "提供抽象状态的" (Em "模块视图") ", 而片段部分"
      (GFrag $gamma $1 $0) "提供抽象状态的" (Em "客户端视图")
      ". 这两个视图必须保持同步. 这意味着计数器模块不能仅凭模块视图就" (Q "自行")
      "更新计数器的抽象状态 (记住, 这一方法论的思想是: 模块无法知道抽象状态改变时应当发生什么, "
      "因此它把更新抽象状态的工作委托给模块的客户端).")
   (P "现在考虑" $incr "的规约. 为了使用这个规约, 客户端必须证明视图转移"
      (MB (∀ $m (VSc (@ (&* (GAuth $gamma $m) $P))
                     (@ (&* (GAuth $gamma (@ (&+ $m $1))) (app $Q $m)))))
          ",")
      "然后它就得到Hoare三元组"
      (HtM $E:script (&* (Cnt $v $gamma $c) $P) (IncrP $v) $u (&* (Cnt $v $gamma $c) (app $Q $u)))
      ". 这个视图转移表达的是" $incr "会把计数器的抽象状态加一; 谓词" $P "和" $Q
      "是全称量化的, 因而可以由客户端实例化, 以协调对客户端所持有的不变式的更新. "
      "这个Hoare三元组表达的是: 如果拥有资源" (Cnt $v $gamma $c) ", 就可以调用" $incr ".")
   (P $read "的规约与" $incr "的规约类似, 只是抽象状态不改变. "
      "尽管抽象状态不改变, 我们仍然用一个视图转移来参数化规约, "
      "因为这将允许客户端在得知计数器的抽象状态时适当地更新它自己的不变式 (根据需要实例化"
      $P "和" $Q "). 我们将在下面展示如何做到这一点的例子.")
   (P "注意, 在" $incr "和" $read "的视图转移中对计数器抽象状态" $m
      "的量化体现了这样一点: 客户端无法知道 (如果计数器被不同的线程共享) 抽象状态是什么 -- "
      "因为其他线程可能并发地调用计数器上的方法.")
   (P "在" $wk_incr "的规约中, 计数器的值" $m
      "在视图转移和Hoare三元组两者之上进行量化. 此外, 为了调用" $wk_incr
      ", 客户端必须拥有计数器抽象状态的片段所有权 (注意Hoare三元组前条件中的"
      (GFrag $gamma $q $m) "); 这体现了这样的思想: 没有其他线程能完全拥有抽象状态, 因此也就不能"
      (Q "在我们脚下") "更新抽象状态, 这与客户端只应当在知道没有其他线程能修改计数器时才调用"
      $wk_incr "的思想相一致. 在" $incr "和" $read "的规约中, 谓词" $Q
      "由计数器的抽象状态参数化 (因为我们事先不知道抽象状态是什么), 但在" $wk_incr
      "的规约中, 谓词" $Q "不必由计数器的抽象状态参数化, 因为客户端已经记录着它 ("
      (GFrag $gamma $q $m) ").")
   (P "最后, 我们对视图转移上的掩码标注作一点说明: 由于掩码是" $Ec
      ", 客户端在证明视图转移时可以使用 (打开和关闭) " $E:script
      "中的所有不变式, 除了计数器模块所用的名为" $c
      "的不变式. 这也是我们用" $c "来参数化" $Cnt
      " (而不是像之前的例子那样把" $c "藏在存在量词后面) 的原因. "
      "(在Coq中, 我们用不变式命名空间来记录这些不变式名, 见" (Ref "sec-14.5") ".)")
   (P (B "证明实现满足模块化的计数器规约 ")
      "我们现在概述计数器实现满足上述模块化规约的证明. "
      "我们自然地使用一个不变式来共享计数器的状态. 这个不变式把计数器的具体值与计数器的抽象状态联系起来, "
      "在这里抽象状态就是与存储在计数器模块的引用中的具体值相同的值"
      " {原注: 一般地, 在这一方法论中, 抽象状态是模块内容的一个适当的数学抽象, "
      "例如并发栈模块的抽象状态可以是一个值的数学序列.}."
      (MB (Tab "right left"
               (list (&= (CntInv $v $gamma) $) (∃ $m (&* (&\|-> $v $m) (GAuth $gamma $m))))
               (list (&= (Cnt $v $gamma $c) $) (Inv (CntInv $v $gamma) $c)))))
   (P "有了抽象谓词" $Cnt "的这个定义, 证明各个方法满足规约并不难. "
      "这里我们只概述" $incr "方法的证明, 其他 (更容易的) 留作练习.")
   (P "对于" $incr ", 我们首先假定给定的视图转移, 然后着手证明Hoare三元组. 为此, 由于"
      $incr "是一个递归函数, 我们照例用Löb归纳来进行. 为了对引用解引用, "
      "我们打开不变式, 然后再次关闭它. 接着我们来到" $CAS
      "指令. 我们打开不变式, 从而得到抽象状态权威部分的所有权, 即对某个" $m "得到"
      (GAuth $gamma $m) ". 有意思的情况是它成功的情况 (否则我们只是再次递归, "
      "因此通过应用Löb归纳假设, 证明就成功了). 在这种情况下, 我们得到引用现在指向"
      (&+ $m $1) " (因为" $CAS "成功了). 现在我们想要应用视图转移, 因此用" $m
      "实例化它, 然后就可以应用它. 我们能这样做, 是因为我们既有" (GAuth $gamma $m)
      "又有" $P " (我们从Hoare三元组的前条件得到" $P "). 由视图转移, 我们得到"
      (GAuth $gamma (@ (&+ $m $1))) "和" (app $Q $m)
      ". 因此, 由于我们现在既有引用指向" (&+ $m $1) ", 又有"
      (GAuth $gamma (@ (&+ $m $1))) ", 就可以关闭计数器不变式, 从而得到所要求的后条件. "
      "总而言之, 需要注意的关键点是: 计数器的抽象状态是通过应用规约所参数化的那个视图转移来更新的.")
   ((Exercise #:id "e-13.2")
    "证明" $newCounter ", " $read "和" $wk_incr "的规约.")
   (H4. "从模块化的计数器规约导出带贡献的计数器" #:id "sec-13.1.1" #:switch? #f)
   (P "在本小节中, 我们勾勒如何用上面的模块化计数器规约来" (Em "导出") (Ref "sec-8.7")
      "中" (Ref "e-8.52") "的带贡献的计数器规约.")
   (P "其思想是像" (Ref "e-8.52") "中那样进行, 只是现在我们必须使用计数器的"
      (Em "抽象状态") " (作为模块化计数器规约的客户端, 这是我们唯一能用的!). 因此我们令"
      $isCounter "为谓词"
      (MB (: (&= (IsCounter $ell $n $gamma_1 $gamma_2 $c $p)
                 (&* (Own (FragE $p $n) $gamma_1)
                     (: $exists (&in $iota $Ec) $.
                        (&* (Inv (∃ $m (&* (GFrag1 $gamma_2 $m) (Own (AuthE $1 $m) $gamma_1))) $iota)
                            (Cnt $ell $gamma_2 $c)))))
             "."))
      "其中我们使用与之前验证带贡献的计数器时相同的权威资源代数. 请注意这与"
      (Ref "e-8.52") "中先前定义的相似之处! 在" $isCounter "的定义中, 谓词"
      (Cnt $ell $gamma_2 $c) "表示" $ell "是一个计数器, 其抽象状态由" $gamma_2
      "记录, 而在不变式中, 我们用" (GFrag1 $gamma_2 $m) "来记录计数器的抽象状态是" $m
      " (注意这个幽灵状态所扮演的角色如何类似于" (Ref "e-8.52") "中" (&\|-> $ell $m)
      "所扮演的角色). 还要注意" (IsCounter $ell $n $gamma_1 $gamma_2 $c $p) "是持续的.")
   (P "有了这个定义, 我们可以证明下面这些规约:"
      (MB (Lines
           (Ht $True (ap $newCounter $unit) $u
               (: $exists (&cm $gamma_1 $gamma_2 $c) $. (IsCounter $u $0 $gamma_1 $gamma_2 $c $1)))
           (: (∀ $p (∀ (&cm $gamma_1 $gamma_2) (∀ $c (∀ $v (: $forall $n $.)))))
              (Ht (IsCounter $v $n $gamma_1 $gamma_2 $c $p) (Ap $read $v)
                  $u (&* (&>= $u $n) (IsCounter $v $n $gamma_1 $gamma_2 $c $p))))
           (: (∀ (&cm $gamma_1 $gamma_2) (∀ $c (∀ $v (: $forall $n $.))))
              (Ht (IsCounter $v $n $gamma_1 $gamma_2 $c $1) (Ap $read $v)
                  $u (&* (&= $u $n) (IsCounter $v $n $gamma_1 $gamma_2 $c $1))))
           (: (∀ $p (∀ (&cm $gamma_1 $gamma_2) (∀ $c (∀ $v (: $forall $n $.)))))
              (Ht (IsCounter $v $n $gamma_1 $gamma_2 $c $p) (Ap $incr $v)
                  $u (&* (&= $u $unit) (IsCounter $v (&+ $n $1) $gamma_1 $gamma_2 $c $p)))))))
   (P "我们勾勒" $incr "的证明, 其他的留作练习. 我们假定前条件, 它给了我们"
      (Cnt $v $gamma_2 $c) ", 这是使用" $incr "的模块化计数器规约所必需的. 我们在"
      $incr "的模块化规约中把" $P "和" $Q "实例化为"
      (&= $P (Own (FragE $p $n) $gamma_1)) "和"
      (&= $Q (Lam $x (Own (FragE $p (&+ $n $1)) $gamma_1)))
      ". 现在我们需要证明视图转移"
      (MB (VSc (&* (GAuth $gamma_2 $m) (Own (FragE $p $n) $gamma_1))
               (&* (GAuth $gamma_2 (@ (&+ $m $1))) (Own (FragE $p (&+ $n $1)) $gamma_1)))
          "."))
   (P "为此, 我们打开不变式" $iota ", 它对某个" $k "给出"
      (&* (GFrag1 $gamma_2 $k) (Own (AuthE $1 $k) $gamma_1))
      ". 由抽象状态资源代数的性质 (53), 我们得出" (&= $k $m) ". 利用 (55), 我们可以把抽象状态"
      (&* (GFrag1 $gamma_2 $k) (GAuth $gamma_2 $k)) "更新为"
      (&* (GFrag1 $gamma_2 (&+ $k $1)) (GAuth $gamma_2 (&+ $k $1)))
      ". 由权威资源代数的性质, 我们还可以把"
      (&* (Own (FragE $p $n) $gamma_1) (Own (AuthE $1 $k) $gamma_1)) "更新为"
      (&* (Own (FragE $p (&+ $n $1)) $gamma_1) (Own (AuthE $1 (&+ $k $1)) $gamma_1))
      ". 有了这些, 我们就可以再次关闭不变式" $iota ". 回忆" (&= $k $m)
      ", 剩下的资源恰好是" (&* (GAuth $gamma_2 (@ (&+ $m $1))) (Own (FragE $p (&+ $n $1)) $gamma_1))
      ", 正是完成视图转移的证明所要求的. "
      "{译注: 原文此处写作" (GFrag1 $gamma_2 (@ (&+ $m $1)))
      ", 按视图转移的结论应为" (GAuth $gamma_2 (@ (&+ $m $1))) ".}")
   (P "既然我们已经证明了视图转移, 现在就得到Hoare三元组"
      (MB (Ht (&* (Cnt $v $gamma_2 $c) (Own (FragE $p $n) $gamma_1)) (IncrP $v)
              $u (&* (&= $u $unit) (Cnt $v $gamma_2 $c) (Own (FragE $p (&+ $n $1)) $gamma_1)))))
   (P "由" $isCounter "的定义, 我们不仅有" (Cnt $v $gamma_2 $c) ", 还有"
      (Own (FragE $p $n) $gamma_1) ". 因此我们从上面的Hoare三元组得出, 我们确实可以调用"
      (IncrP $v) "并得到" (&* (Cnt $v $gamma_2 $c) (Own (FragE $p (&+ $n $1)) $gamma_1))
      ", 它与不变式" $iota "一起足以得出" (IsCounter $v (&+ $n $1) $gamma_1 $gamma_2 $c $p)
      ", 正如所要求的.")
   (H4. "从模块化的计数器规约导出顺序计数器" #:id "sec-13.1.2" #:switch? #f)
   (P "下面是一个只能在顺序上下文中使用的计数器的规约:"
      (MB (Sp
           (list (: $exists (&: $SeqCnt (&-> $ValS $GhostName $InvName $NN $PropS)) $.) "" "")
           (list "" (: $forall $n $.)
                 (Ht $True (ap $newCounter $unit) $v
                     (: $exists (&cm $gamma $c) $. (SeqCnt $v $gamma $c $0))))
           (list $conj (: $forall (&cm $gamma $c $v $n) $.)
                 (Ht (SeqCnt $v $gamma $c $n) (ReadP $v) $u
                     (&* (&= $u $n) (SeqCnt $v $gamma $c $n))))
           (list $conj (: $forall (&cm $gamma $c $v $n) $.)
                 (Ht (SeqCnt $v $gamma $c $n) (IncrP $v) $u
                     (&* (&= $u $n) (SeqCnt $v $gamma $c (&+ $n $1))))))))
   (P "由于表示谓词" (SeqCnt $v $gamma $c $n) (Em "不")
      "是持续的, 它不能被复制, 这意味着我们只能顺序地使用它. "
      "另一方面, 由于我们只能顺序地使用计数器, 我们可以记录计数器的精确值 (而不只是一个下界).")
   (P "通过定义" (&= (SeqCnt $v $gamma $c $n) (&* (Cnt $v $gamma $c) (GFrag1 $gamma $n)))
      ", 我们可以很容易地从模块化计数器规约导出这个规约. 然后, 例如为了导出" $incr
      "的规约, 我们在" $incr "的模块化计数器规约中令" (&defeq $P (GFrag1 $gamma $n))
      "以及" (&defeq $Q (Lam $n (GFrag1 $gamma (@ (&+ $n $1)))))
      ". 请注意我们如何用" (GFrag1 $gamma $n)
      "来记录抽象状态的精确值, 并且在这个定义下, " (SeqCnt $v $gamma $c $n)
      "确实不是持续的.")
   (H3* "票锁的模块化验证" #:id "sec-13.2")
   (P "在本节中, 我们给出" (Ref "sec-11")
      "中票锁的一个模块化实现的模块化证明. 回忆一下, 先前验证过的那个版本的票锁在使用计数器时不是模块化的; "
      "这正是我们现在要改变的. 因此, 我们现在希望验证的票锁实现是:"
      (MB (Tab "right left"
               (list (Def (ap $newLock $unit)) (tu0 (ap $newCounter $unit) (ap $newCounter $unit)))
               (list (Def (Ap $acquire $l)) (split2 $let:k (&:= $n (Proj $2 $l)) $in:k))
               (list "" (Ap $wait (@ (Ap $incr $n)) $l))
               (list (Def (Ap $wait $n $l)) (split2 $let:k (&:= $o (ReadP (Proj $1 $l))) $in:k))
               (list "" (If (&= $n $o) $unit (Ap $wait $n $l)))
               (list (Def (Ap $release $l)) (WkIncr (Proj $1 $l))))))
   (P "请注意对模块化计数器方法的使用, 即这些调用: " $newLock "中的" $newCounter
      ", " $acquire "中的" $incr ", " $wait "中的" $read ", 以及" $release "中的" $wk_incr ".")
   (P "我们希望给这个版本的票锁几乎与之前相同的规约."
      (MB (Sp
           (list (: $exists (&: $isLock (&-> $ValS $PropS $GhostName $GhostName $GhostName
                                            $InvName $InvName $PropS)) $.) "" "")
           (list (: $exists (&: $locked (&-> $GhostName $GhostName $PropS)) $.) "" "")
           (list (: $exists (&: $issued (&-> $GhostName $ValS $PropS)) $.) "" "")
           (list "" (: $forall (&cm $P $v $gamma $gamma_o $gamma_n $c_o $c_n) $.)
                 (&=> (IsLock $v $P $gamma $gamma_o $gamma_n $c_o $c_n)
                      (Pers (IsLock $v $P $gamma $gamma_o $gamma_n $c_o $c_n))))
           (list $conj (: $forall (&cm $gamma $gamma_o) $.)
                 (&=> (&* (Locked $gamma $gamma_o) (Locked $gamma $gamma_o)) $False))
           (list $conj (: $forall $gamma $.)
                 (&=> (&* (Issued $gamma $n) (Issued $gamma $n)) $False))
           (list $conj (: $forall $P $.))
           (list "" (Ind 1 (Ht $P (ap $newLock $unit) $v
                               (: $exists (&cm $gamma $gamma_o $gamma_n $c_o $c_n) $.
                                  (IsLock $v $P $gamma $gamma_o $gamma_n $c_o $c_n)))))
           (list $conj (: $forall (&cm $P $v $gamma $gamma_o $gamma_n $c_o $c_n $n) $.))
           (list "" (Ind 1 (Ht (&* (IsLock $v $P $gamma $gamma_o $gamma_n $c_o $c_n) (Issued $gamma $n))
                               (WaitP $n $v) $v (&* $P (Locked $gamma $gamma_o)))))
           (list $conj (: $forall (&cm $P $v $gamma $gamma_o $gamma_n $c_o $c_n) $.))
           (list "" (Ind 1 (Ht (IsLock $v $P $gamma $gamma_o $gamma_n $c_o $c_n)
                               (AcquireP $v) $v (&* $P (Locked $gamma $gamma_o)))))
           (list $conj (: $forall (&cm $P $v $gamma $gamma_o $gamma_n $c_o $c_n) $.))
           (list "" (Ind 1 (Ht (&* (IsLock $v $P $gamma $gamma_o $gamma_n $c_o $c_n) $P (Locked $gamma $gamma_o))
                               (ReleaseP $v) $__ $True))))))
   (P "如你所见, (与" (Ref "sec-11")
      "中先前的规约相比) 唯一的改动是给抽象谓词和不变式添加了额外的幽灵名和不变式名参数. "
      "这是因为我们使用了模块化计数器规约, 而它也是由幽灵名和不变式名参数化的.")
   (P "为了证明上面的实现满足规约, 我们如下定义抽象谓词:"
      (MB (Tab "right left"
               (list (&= (LockInv $gamma $gamma_o $gamma_n $P) $)
                     (: $exists (&cm $o $n) $.
                        (&* (GSub $gamma_o $half $o) (GFrag1 $gamma_n $n)
                            (Own (AuthE $o $tickets) $gamma))))
               (list "" (: $* (@ (&disj (@ (&* (Own (FragE $o $empty) $gamma)
                                               (GSub $gamma_o $half $o) $P))
                                        (Own (FragE $epsilon (setE $o)) $gamma)))
                           "."))
               (list (&= (IsLock $v $P $gamma $gamma_o $gamma_n $c_o $c_n) $)
                     (: $exists (&cm $ell_o $ell_n (&in $iota $InvName)) $.
                        (&* (&= $v (tu0 $ell_o $ell_n))
                            (Inv (LockInv $gamma $gamma_o $gamma_n $P) $iota))))
               (list "" (&* $ (Cnt $ell_o $gamma_o $c_o) (Cnt $ell_n $gamma_n $c_n)))
               (list (&= (Locked $gamma $gamma_o $gamma_n) $)
                     (∃ $o (&* (Own (FragE $o $empty) $gamma) (GSub $gamma_o $half $o))))
               (list (&= (Issued $gamma $n) $) (Own (FragE $epsilon (setE $n)) $gamma)))))
   (P "与先前非模块化的票锁证明相比, 改动在于我们的定义现在是用抽象的模块化计数器谓词给出的 "
      "(而不是依赖于关于计数器实际实现的信息).")
   (P "与从模块化计数器导出带贡献的计数器时一样, 我们使用抽象状态谓词"
      (GSub $gamma_o $half $o) "和" (GFrag1 $gamma_n $n)
      "来记录所有者计数器和下一个计数器的值. 之所以对所有者计数器和下一个计数器使用不同的分数, "
      "是因为我们希望在释放锁时能对所有者计数器调用" $wk_incr ", 而" $wk_incr
      "的规约在其前条件中要求对相应幽灵状态有一定的片段所有权, 因此我们把" $gamma_o
      "的非权威所有权分成两半, 其中一半保留在不变式的" (Q "基本")
      "部分中, 另一半保留在析取式的左边以及谓词locked中. 记住这个左边对应于锁当前没有被使用的情况, "
      "因此在不变式和谓词中都有这个幽灵资源是合理的, 因为其中只有一个会为真.")
   (H4. "等待循环" #:id "sec-13.2.1" #:switch? #f)
   (P "现在" $wait "方法对所有者计数器调用" $read
      ", 而不是直接读取它的内容, 因此我们现在需要利用计数器模块的" $read
      "规约. 除此之外, 证明遵循与之前相同的结构.")
   (P "回忆一下, 整个方法的直觉是: 我们有一张带有特定号码的票, "
      "并不断读取所有者计数器, 直到它的值与我们票上的号码相符. 当这两个值相符时, "
      "我们" (Q "交上") "我们的票, 并真正获取锁, 这意味着我们需要改变我们的状态. "
      "只要它们不相符, 我们就重新开始, 并且不改变任何状态. 这一直觉对应于计数器模块的"
      $read "规约中" $P "和" $Q "的如下实例化:"
      (MB (Tab "right left"
               (list (&= $P $) (Issued $gamma $n))
               (list (&= $Q $) (Lam $v (@ (&disj (&* (Locked $gamma $gamma_o $gamma_n) $P)
                                                  (Issued $gamma $n))))))))
   (P "注意这里的" $Q "与我们在旧证明中为绑定规则选择的中间后条件相同.")
   (P "这意味着我们需要证明视图转移:"
      (MB (: (∀ $m (VSc (&* (GAuth $gamma_o $m) (Issued $gamma_o $n))
                        (&* (GAuth $gamma_o $m)
                            (@ (&disj (&* (Locked $gamma) $P) (Issued $gamma_o $n))))))
             ".")))
   (P "打开不变式, 我们对某个" $o "得到" (GFrag1 $gamma_o $o)
      ". 和前一节一样, 我们接着得出" (&= $o $m)
      ". 和旧证明中一样, 我们对是否有" (&= $n $o)
      "进行分情况讨论. 如果它们不相同, 我们选择证明" $Q
      "中析取式的右边, 只需再次关闭不变式即可做到. 然而, 如果它们相同, "
      "我们就需要证明可以把抽象状态更新为locked. 这与旧证明中的做法相同, "
      "即先得出不变式中析取式的左边此前必定为真, 然后改用我们的票再次关闭不变式, "
      "从而恰好释放出与locked相对应的资源以及规约的后条件所需的锁资源.")
   (H4. "acquire" #:id "sec-13.2.2" #:switch? #f)
   (P $acquire "规约的证明甚至比" $wait "的证明更接近旧的证明. 现在" $CAS
      "操作被" $incr "方法取代了, 因此我们改为利用它的规约. 我们在计数器模块的" $incr
      "规约中实例化" (&= $P $True) "和" (&= $Q (Lam $v (Issued $gamma_n $v)))
      ", 并且必须证明视图转移"
      (MB (: (∀ $m (VSc (&* (GAuth $gamma_n $m) $True)
                        (&* (GAuth $gamma_n (@ (&+ $m $1))) (Issued $gamma_n $m))))
             ".")))
   (P "打开不变式给了我们对包含某个" $m^ "的" $gamma_n
      "的完全非权威许可, 并且和前面一样, 我们可以得出" (&= $m $m^)
      ". 此外, 我们得到票锁资源的权威部分, 并且可以像之前的证明那样更新它们, 留给我们"
      (Issued $gamma_n $m) ", 正如视图转移的后条件所需要的. "
      "有了这张票, 我们现在可以使用上面" $wait "的规约, 证明就完成了.")
   (H4. "release" #:id "sec-13.2.3" #:switch? #f)
   (P "释放用到了" $wk_incr "方法, 因此我们需要能够提供对" $gamma_o
      "的某种片段所有权. 它包含在谓词locked中, 而后者是我们前条件的一部分. "
      "直觉上, 使用" $wk_incr "而不是" $incr
      "是合理的, 因为只有当前持有锁的线程才被允许调用release. "
      "这在形式规约中的体现方式是: 得到谓词locked的唯一途径是用acquire成功获取锁.")
   (P "我们在计数器模块的" $wk_incr "规约中, 用"
      (&* (Own (FragE $o $empty) $gamma) $R) "实例化" $P ", 用"
      (GSub $gamma_o $half (@ (&+ $m $1))) "实例化" $Q ". " $P "中的" $R
      "是锁所保护的资源, 由于我们持有锁, 我们当前拥有它们. 此时, 我们必须证明视图转移"
      (MB (: (VSc (&* (GAuth $gamma_o $m) (GSub $gamma_o $half $m)
                      (Own (FragE $m $empty) $gamma) $R)
                  (&* (GAuth $gamma_o (@ (&+ $m $1))) (GSub $gamma_o $half (@ (&+ $m $1)))))
             ".")))
   (P "请注意这个规约中" $m "不是全称量化的. 这对应于这样的事实: 我们知道没有其他线程"
      "能改变所有者计数器的值, 因为我们拥有相应幽灵资源的片段所有权. 打开不变式会给我们"
      $gamma_o "的非权威所有权的另一半. 我们再次得出它持有的值必定与" $m
      "相同, 因此我们可以把" $gamma_o "更新为包含" (&+ $m $1)
      ". 对于票锁的幽灵状态, 我们像之前那样进行更新. 然后我们就可以用析取式左边的资源"
      "关闭不变式, 证明完成.")
   (H3* "总结" #:id "sec-13.3")
   (P "上面我们介绍了一种并发模块的模块化规约的高阶方法, 其中方法的规约由视图转移参数化, "
      "这些视图转移表达 (1) 调用方法时模块的抽象状态如何改变, 以及 (2) 模块的抽象状态改变时"
      "客户端的不变式应当如何更新. 我们通过给出计数器的模块化规约来示范这一方法, "
      "并展示了如何用它们来验证票锁的模块化实现. 在配套的Coq示例中, 你可以找到更多的例子, "
      "包括票锁的模块化规约, 以及来自 " (Cites 15) " 的并发包和并发运行器的例子.")
   (P "正如本章引言中提到的, 我们关于并发模块的模块化规约的方法论与TaDa逻辑中的逻辑原子性概念相关. "
      "事实上, 我们到目前为止给出的例子也可以用 " (Cites 9)
      " 中TaDa风格逻辑原子性的Iris形式化来给出规约和进行验证.")
   (P "TaDa方法最初的表述侧重于原子性, 旨在为那些在客户端看来是原子的方法给出逻辑原子的规约. "
      "我们在这里介绍的高阶方法侧重于抽象状态的改变, 因此也适用于逻辑上不是原子的操作. "
      "例如, 考虑下面的操作:"
      (MB (&= (IncrTwice $ell) (Seq (Ap $incr $ell) (Ap $incr $ell))))
      "{译注: 原文此处两次调用之间写作两个分号, 应为笔误.} "
      "这个方法没有单一的线性化点, 所以我们无法给它一个逻辑原子的规约, 这不应令人意外. "
      "然而, 如果我们使用两个视图转移, 每个对应于抽象状态的一次修改, "
      "就可以使用我们的高阶方法. 规约如下:"
      (MB (Tab "left left"
               (list (: $forall (&cm $gamma $P $Q $Q^ $ell) $.)
                     (: (pare (∀ $n (VSc (&* (GAuth $gamma $n) $P)
                                         (&* (GAuth $gamma (@ (&+ $n $1))) (app $Q^ $n)))))
                        $=>))
               (list "" (: (pare (∀ $n (VSc (&* (GAuth $gamma $n) (@ (∃ $m (app $Q^ $m))))
                                            (&* (GAuth $gamma (@ (&+ $n $1))) (app $Q $n)))))
                           $=>))
               (list "" (Ht (&* (Cnt $ell $gamma $c) $P) (IncrTwice $ell)
                            $r (&* (Cnt $ell $gamma $c) (app $Q $r))))))
      "{译注: 原文量词前缀写作" (Q "P, Q, 'Q") ", 应为" (&cm $P $Q $Q^) "的笔误.}")
   (P "话虽如此, 人们也可以用TaDa风格逻辑原子三元组的Iris形式化的一个变体来给出"
      $incr_twice "的规约. 事实上, 这两种方法本质上是等价的.")
   ))
