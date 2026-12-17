#lang racket
(provide iris_ln_p4)
(require SMathML "iris_ln_defs.rkt")
(define (Fn s) (Mi s #:attr* '((mathvariant "normal"))))
(define $isLock (Fn "isLock"))
(define $locked (Fn "locked"))
(define $newLock (Fn "newLock"))
(define $acquire (Fn "acquire"))
(define $release (Fn "release"))
(define $isBag (Fn "isBag"))
(define $bagList (Fn "bagList"))
(define $newBag (Fn "newBag"))
(define $insert (Fn "insert"))
(define $remove (Fn "remove"))
(define $None (Fn "None"))
(define $Some (Fn "Some"))
(define $lock (Fn "lock"))
(define $isCounter (Fn "isCounter"))
(define $newCounter (Fn "newCounter"))
(define $incr (Fn "incr"))
(define $read (Fn "read"))
(define $joinHandle (Fn "joinHandle"))
(define $spawn (Kw "spawn"))
(define $join (Kw "join"))
(define $GhostName (Sf "GhostName"))
(define $InvName (Sf "InvName"))
(define $Kt (Fn "K"))
(define $us (Mi "_"))
(define $xs (It "xs"))
(define (Some x) (Ap $Some x))
(define (IsLock v P g) (appl $isLock v P g))
(define (Locked g) (app $locked g))
(define (IL) (appl $I $ell $P $gamma))
(define (IsBag b) (appl $isBag Φ b))
(define (BagList xs) (appl $bagList Φ xs))
(define (IsCounter . x*) (apply appl $isCounter x*))
(define $auth (Mo "&bull;" #:attr* '((form "prefix") (lspace "0") (rspace "0"))))
(define $frag (Mo "&#x25E6;" #:attr* '((form "prefix") (lspace "0") (rspace "0"))))
(define (Au a) (: $auth a))
(define (Fr a) (: $frag a))
(define $prcue (Mo "&preccurlyeq;"))
(define $par (Mo "&parallel;"))
(define $NNbt (_ $NN (&cm $bottom $top)))
(define $Mbt (_ $M:script (&cm $bottom $top)))
(define $QQ01 (_ $QQ (Mn "01")))
(define $Auth (It "Auth"))
(define (AuthRA M) (app $Auth M))
(define (Opt x) (_ x (Mo "?")))
(define (Cases . row*)
  (: (Mo "{") (apply Tab #:attr* '((columnspacing "2em")) "left left" row*)))
(define (Let:in x e) (split2 $let:k (&:= x e) $in:k))
(define (MatchArms)
  (Tab "left left"
       (list (Ind 1 $None) (: $=> $None))
       (list (: $\| (Ap $Some $p))
             (: $=> (Seq (Store $ell (Proj $2 $p)) (Some (par0 (Proj $1 $p))))))))
(define (HtV ctx P e v Q)
  (Tab "left left"
       (list "" (cur0 P))
       (list (if ctx (: ctx $vdash) "") (Ind 1 e))
       (list "" (cur0 (Bind v Q)))))
(define $Inv (Inv (IL) $iota))
(define-infix*
  (&prcue $prcue)
  (&par $par))
(define (Lbl n) (Mtext (format "(~a)" n)))
(define (EqN n . x*) (apply MBL (Lbl n) x*))
(define (Spec . row*)
  (apply Tab "left left"
         (map (lambda (r) (if (pair? r) (list (car r) (cadr r)) (list "" r))) row*)))
(define $&& $conj)
(define (fo x y w h . x*)
  `(foreignObject ((x ,(number->string (- x (/ w 2)))) (y ,(number->string (- y (/ h 2))))
                   (width ,(number->string w)) (height ,(number->string h)))
                  (div ((style "display: flex; align-items: center; justify-content: center; height: 100%; white-space: nowrap"))
                       . ,x*)))
(define lock-diagram
  `(svg ((width "320") (height "140") (viewBox "0 0 320 140"))
        (defs ()
              (marker ((id "arr-p4") (viewBox "0 0 10 10") (refX "9") (refY "5")
                       (markerWidth "7") (markerHeight "7") (orient "auto-start-reverse"))
                      (path ((d "M 0 1 L 9 5 L 0 9") (fill "none") (stroke "black")))))
        (circle ((cx "65") (cy "60") (r "42") (fill "none") (stroke "black")))
        (circle ((cx "255") (cy "60") (r "33") (fill "none") (stroke "black")))
        (text ((x "65") (y "60") (text-anchor "middle") (dominant-baseline "central")) "未锁定")
        (text ((x "255") (y "60") (text-anchor "middle") (dominant-baseline "central")) "锁定")
        (path ((d "M 98 34 Q 165 -5 228 40") (fill "none") (stroke "black") (marker-end "url(#arr-p4)")))
        (path ((d "M 228 82 Q 165 125 98 88") (fill "none") (stroke "black") (marker-end "url(#arr-p4)")))
        ,(fo 165 125 40 24 $Kt)))
(define iris_ln_p4
  (list
   (H3* "比较并设置原语" #:id "sec-8.5")
   (P "比较并设置原语" (CAS $ell $v_1 $v_2)
      "是一个原子操作, 它在一步之内把位置" $ell "处存储的值与" $v_1
      "进行比较. 如果两者一致, 就把" $v_2 "存入" $ell
      ". 它的操作语义在" (Ref "sec-2") "中定义. 注意"
      (CAS $ell $v_1 $v_2) (Em "不") "等价于"
      (If (&= (Deref $ell) $v_1) (Store $ell $v_2) $unit)
      ", 因为后一个表达式不是原子的, 而且确实不是操作上等价的, "
      "因为在执行" (Store $ell $v_2) "之前, " $ell
      "处的值可能被其他线程修改.")
   (P $CAS "原语是用来构建其他同步原语 (例如锁) 的基本原语, 我们将在"
      (Ref "sec-8.6") "中看到这些同步原语.")
   (P $CAS "的规约如下."
      (MB (Rule "Ht-CAS"
                (Ht (Later (&\|-> $ell $v)) (CAS $ell $v_1 $v_2) $u
                    (&disj (@ (&* (&= $u $true:k) (&= $v $v_1) (&\|-> $ell $v_2)))
                           (@ (&* (&= $u $false:k) (&!= $v $v_1) (&\|-> $ell $v))))))))
   (P "下面这两条导出规则通常用起来更方便."
      (MB (Rule "Ht-CAS-succ"
                (Ht (Later (&\|-> $ell $v_1)) (CAS $ell $v_1 $v_2) $u
                    (&* (&= $u $true:k) (&\|-> $ell $v_2)))))
      (MB (Rule "Ht-CAS-fail"
                (Ht (&* (Later (&\|-> $ell $v)) (Later (@ (&!= $v $v_1))))
                    (CAS $ell $v_1 $v_2) $u
                    (&* (&= $u $false:k) (&\|-> $ell $v))))))
   ((Exercise #:id "e-8.37")
    "从" (RN "Ht-CAS") "导出规则" (RN "Ht-CAS-succ") "和" (RN "Ht-CAS-fail") ".")
   (H3* "例子" #:id "sec-8.6")
   ((Example #:id "e-8.38")
    (B "(自旋锁). ")
    "作为第一个带有共享状态的并发模块的例子, 我们将给出一个自旋锁模块的规约. "
    "这个模块由三个操作构成: isLock, acquire和release, 它们的实现如下:"
    (MB (Prog (split2 $let:k (&= (Ap $newLock $unit) (Alloc $false:k)))
              (split2 $let:k (&= (Ap $acquire $l)
                                 (If (CAS $l $false:k $true:k) $unit (Ap $acquire $l))))
              (split2 $let:k (&= (Ap $release $l) (Store $l $false:k)))))
    "具体来说, 锁是一个布尔标志, 必须以原子方式设置它, 以表明一个线程正在进入临界区. "
    "我们将给出一个抽象的规约, 它不暴露锁的具体实现. "
    "因此, 我们用一个抽象的, 即存在量化的isLock谓词来给出锁上各操作的规约. "
    "我们希望整个模块满足的规约是:"
    (MB (Spec (list "" (: $exists $isLock $: (&-> $Val $Prop $GhostName $Prop) $.))
              (list "" (: $exists $locked $: (&-> $GhostName $Prop) $.))
              (list "" (Ind 1 (Pers (@ (∀ $P $v $gamma
                                          (&=> (IsLock $v $P $gamma)
                                               (Pers (IsLock $v $P $gamma))))))))
              (list $&& (Ind 1 (Pers (@ (∀ $gamma (&=> (&* (Locked $gamma) (Locked $gamma)) $False))))))
              (list $&& (Ind 1 (∀ $P (Ht $P (Ap $newLock $unit) $v (∃ $gamma (IsLock $v $P $gamma))))))
              (list $&& (Ind 1 (∀ $P $v $gamma
                                  (Ht (IsLock $v $P $gamma) (Ap $acquire $v) $us
                                      (&* $P (Locked $gamma))))))
              (list $&& (Ind 1 (∀ $P $v $gamma
                                  (Ht (&* (IsLock $v $P $gamma) $P (Locked $gamma))
                                      (Ap $release $v) $us $True))))))
    "这个规约表明isLock谓词是持续的, 因而是可复制的, "
    "这意味着它可以在多个线程之间共享. 当用newLock方法创建一个新锁时, "
    "客户端得到一个isLock谓词, 其想法是, 由于它是可复制的, "
    "它可以在两个(或更多)线程之间共享, 这些线程将使用这个锁来协调对线程间共享内存的访问. "
    "newLock, acquire和release方法都由一个谓词" $P
    "参数化, 它描述锁所保护的资源. acquire的后条件表达的是: "
    "一旦一个线程获取了锁, 它就获得了对锁所保护的资源的访问 (后条件中的" $P
    "). 此外, 它还得到一个" (Locked $gamma)
    "谓词 (可以把它看作一个令牌), 它表明这个线程是锁的当前所有者 -- "
    "要调用release, 就需要拥有" (Locked $gamma)
    "令牌. 要调用release, 线程需要拥有由" $P
    "描述的资源, 直觉上这些资源随后被转交给锁模块 -- release的后条件不包含"
    $P ". 最后, " (Locked $gamma)
    "令牌是不可复制的, 因为如果它可以复制, "
    "就违背了确保只有拥有锁的线程才能调用release的初衷. "
    "下面我们将讨论锁模块的一个客户端的例子."
    (P "于是我们着手证明自旋锁的实现满足上面的锁模块规约.")
    (P "我们需要幽灵状态来记录锁处于锁定状态还是未锁定状态. "
       "我们使用的资源代数是" (setE $epsilon $bottom $Kt)
       ", 其运算定义为" (&= (&d* $epsilon $x) (&d* $x $epsilon) $x)
       ", 其他情况下" (&= (&d* $x $y) $bottom) ".")
    (P "为了定义isLock谓词, 我们将使用一个不变式 -- "
       "这使我们能够证明isLock谓词是持续的, 正如上面的规约所要求的.")
    (P "我们使用的不变式是:"
       (MB (&= (IL) (&disj (&* (&\|-> $ell $false:k) (Own $Kt $gamma) $P)
                           (&\|-> $ell $true:k)))
           "."))
    (P "借助它, 我们如下定义isLock和locked谓词."
       (MB (Tab "right left"
                (list (IsLock $v $P $gamma)
                      (: $= (: $exists (&in $ell $Loc) $cm (&in $iota $InvName) $.
                               (&conj (&= $v $ell) $Inv))))
                (list (Locked $gamma) (: $= (Own $Kt $gamma))))))
    (P "这个不变式的想法如下. 如果位置" $ell "包含" $false:k
       ", 那么锁是未锁定的. 在这种情况下, 它" (Q "拥有") "资源" $P
       ", 以及令牌" $Kt ". 令牌" $Kt "可以看作" (Q "钥匙")
       ", 释放, 即解锁, 这个锁需要它. 在acquire的后条件中, 我们得到"
       (Locked $gamma) ", 再加上" (Locked $gamma)
       "不可复制这一事实, 我们就能确保只有获取了锁的那个线程才能控制锁的释放, "
       "而且锁只能被释放一次.")
    (P "我们可以把资源代数和不变式想象为在编码下面这个有两个状态的带标签迁移系统."
       (Center lock-diagram)
       "迁移上的标签表示只有当我们拥有令牌" $Kt
       "时, 这个迁移才是有效的, 即只有当我们拥有钥匙时, 才能解锁.")
    (P "现在有五个证明义务, 规约中的每个合取项各一个, 我们依次处理.")
    (P "第一个说的是" (IsLock $v $P $gamma)
       "是持续的. 它确实是持续的, 因为不变式和等式是持续的, "
       "而合取和存在量化保持持续性.")
    (P "第二个说的是" (Locked $gamma) (Em "不") "可复制. 由资源代数的定义, "
       (&= (&d* $Kt $Kt) $bottom) ", 因此这一点成立: 由" (RN "Own-op") "有"
       (&vdash (&* (Own $Kt $gamma) (Own $Kt $gamma)) (Own (&d* $Kt $Kt) $gamma))
       ", 再由" (RN "Own-valid") "就得到" $False ". 由" $vdash
       "的传递性, 我们就完成了.")
    (P "第三个是分配一个新锁的规约, 因此需要分配一个锁不变式. 我们着手证明下面的三元组:"
       (MB (Ht $P (Ap $newLock $unit) $v (∃ $gamma (IsLock $v $P $gamma))))
       "由" (RN "Ht-beta") ", 只需证明"
       (MB (Ht $P (Alloc $false:k) $v (∃ $gamma (IsLock $v $P $gamma))))
       "我们像" (Ref "e-8.28") "中那样用" (RN "Ghost-alloc")
       "分配新的幽灵状态, 使用推论规则, 然后使用" (RN "Ht-exist")
       ". 剩下要证明的是对某个" $gamma "有"
       (MB (Ht (&* (Locked $gamma) $P) (Alloc $false:k) $v (∃ $gamma (IsLock $v $P $gamma))))))
   ((Exercise #:id "e-8.39")
    "证明这一点. (提示: 使用导出的不变式分配规则" (RN "Ht-inv-alloc-post")
    ", 以及上下文为空 (-) 的" (RN "Ht-bind") ".)")
   (P "第四个是acquire操作的规约. 它是一个递归定义, "
      "因此我们使用" (Ref "e-7.4") "中关于递归函数的导出规则. 也就是说, 假定"
      (EqN 37 (∀ $v $P $gamma (Ht (Later (IsLock $v $P $gamma)) (Ap $acquire $v) $us
                                  (&* $P (Locked $gamma)))))
      "我们证明下面的三元组"
      (MB (Ht (IsLock $v $P $gamma)
              (If (CAS $v $false:k $true:k) $unit (app $acquire $v))
              $us (&* $P (Locked $gamma)))
          "."))
   (P "isLock谓词告诉我们, " $v "是一个由不变式管辖的位置" $ell
      ", 我们可以像下面这样把它移到上下文中:"
      (MB (&vdash $Inv
                  (Ht $True (If (CAS $ell $false:k $true:k) $unit (app $acquire $ell))
                      $us (&* $P (Locked $gamma))))))
   (P "接下来我们用" (RN "Ht-bind") "规则对" $CAS
      "表达式求值. 作为中间步骤, 我们着手证明下面的三元组:"
      (MB (&vdash $Inv
                  (Ht $True (CAS $ell $false:k $true:k) $u
                      (&disj (@ (&* (&= $u $true:k) $P (Locked $gamma)))
                             (@ (&= $u $false:k)))))
          "."))
   (P "由于" $CAS "是原子的, 我们用" (RN "Ht-inv-open")
      "打开不变式以获得" $ell ", 只需证明"
      (MB (HtV $Inv (Later (IL)) (CAS $ell $false:k $true:k) $u
               (&* (@ (&disj (@ (&* (&= $u $true:k) $P (Locked $gamma)))
                             (@ (&= $u $false:k))))
                   (IL))))
      "我们对不变式分情况讨论 (使用规则" (RN "Ht-disj")
      "). 在第一种情况下, 我们需要证明"
      (MB (HtV $Inv (Later (@ (&* (&\|-> $ell $false:k) (Locked $gamma) $P)))
               (CAS $ell $false:k $true:k) $u
               (&* (@ (&disj (&* (&= $u $true:k) $P (Locked $gamma))
                             (@ (&= $u $false:k))))
                   (IL))))
      "由" (RN "Ht-csq") ", 只需建立后条件中析取的任意一个选择即可 "
      "(分离合取的左边有一个, 右边也有一个, 隐藏在" (IL) "中). 我们选择"
      (&* (&= $u $true:k) $P (Locked $gamma) (&\|-> $ell $true:k))
      ", 然后由" (RN "Ht-frame") "和" (RN "Ht-CAS-succ") "就完成了.")
   (P "在第二种情况下, 我们证明"
      (MB (HtV $Inv (Later (@ (&\|-> $ell $true:k)))
               (CAS $ell $false:k $true:k) $u
               (&* (@ (&disj (@ (&* (&= $u $true:k) $P (Locked $gamma)))
                             (@ (&= $u $false:k))))
                   (IL))))
      "我们再次加强后条件, 这次加强为"
      (&* (&= $u $false:k) (&\|-> $ell $true:k))
      ", 使用规则" (RN "Ht-CAS-fail") "就完成了.")
   (P "现在我们可以继续使用" (RN "Ht-bind") ", 对" $if:k
      "求值, 剩下的义务是:"
      (MB (&vdash $Inv
                  (Ht (&disj (&* (&= $u $true:k) $P (Locked $gamma)) (&= $u $false:k))
                      (If $u $unit (Ap $acquire $ell))
                      $us (&* $P (Locked $gamma))))))
   (P "我们用" (RN "Ht-disj") "考虑前条件中的两种情况. 在第一种和第二种情况下分别使用"
      (RN "Ht-If-True") "和" (RN "Ht-If-False") ", 剩下下面两个义务:"
      (MB (Lines (&vdash $Inv (Ht (&* $P (Locked $gamma)) $unit $us (&* $P (Locked $gamma))))
                 (&vdash $Inv (Ht $True (Ap $acquire $ell) $us (&* $P (Locked $gamma))))))
      "第一个由单位表达式的规则得出, 第二个由我们的归纳假设 (37) 得出. "
      "这就完成了acquire满足其规约的证明.")
   (P "第五个也是最后一个, 是release操作的规约. 我们着手证明下面的三元组:"
      (MB (Ht (&* (IsLock $v $P $gamma) $P (Locked $gamma)) (Ap $release $v) $us $True)))
   (P "由定义, " (IsLock $v $P $gamma)
      "告诉我们存在一个由不变式管辖的位置, 我们可以把这个位置代入正在求值的表达式中, "
      "并且由" (RN "Ht-beta") "可以展开release的定义:"
      (MB (Ht (&* $Inv $P (Locked $gamma)) (Store $ell $false:k) $us $True)))
   (P "为了执行赋值, 我们必须从不变式中取得作为资源的" $ell
      ", 这通过用" (RN "Ht-inv-open")
      "规则打开不变式来完成. 由于不变式是持续的, 我们可以在打开之前把它移到假设中, "
      "于是剩下下面的三元组:"
      (MB (&vdash $Inv (Ht (&* (Later (IL)) $P (Locked $gamma)) (Store $ell $false:k)
                           $us (Later (IL))))))
   (P "我们根据前条件中" (IL) "的析取考虑两种情况. 第一种情况是"
      (MB (&vdash $Inv (Ht (&* (Later (@ (&* (&\|-> $ell $false:k) (Locked $gamma) $P)))
                               $P (Locked $gamma))
                           (Store $ell $false:k)
                           $us (Later (IL)))))
      "正如上面论证过的, 由于"
      (&vdash (&* (Locked $gamma) (Locked $gamma)) $False)
      ", 这是不一致的. 由" (RN "Ht-later-false")
      "就完成了. 在第二种情况下, 我们需要证明"
      (MB (&vdash $Inv (Ht (&* (Later (@ (&\|-> $ell $true:k))) $P (Locked $gamma))
                           (Store $ell $false:k)
                           $us (Later (IL)))))
      "而在后条件中, 我们由" (RN "Ht-csq") "选择第一个析取项 -- "
      "也就是说, 我们将证明下面的三元组:"
      (MB (&vdash $Inv (Ht (&* (Later (@ (&\|-> $ell $true:k)))
                               (Later (@ (&* $P (Locked $gamma)))))
                           (Store $ell $false:k)
                           $us (&* (Later (@ (&\|-> $ell $false:k)))
                                   (Later (@ (&* (Locked $gamma) $P)))))))
      "它由框架规则和" (RN "Ht-store") "成立.")
   (P "为了展示如何使用锁的规约, 我们在一个示例程序中使用它: "
      "我们实现一个并发的包 (bag), 用自旋锁来保护对一个共享位置的访问, "
      "这个位置包含包中的数据.")
   ((Example #:id "e-8.40")
    (B "(粗粒度并发包). ")
    "实现如下. 回忆一下, 我们用句法糖None表示" (Inj1 $unit)
    ", 用" (Some $x) "表示" (Inj2 $x)
    ". newBag方法分配一个新的引用单元, 它的初始内容为None, 同时分配一个新锁. "
    "这个锁用来在insert和remove方法中保护对该位置的访问. "
    "该位置将始终包含一个值的列表. insert和remove方法插入和移除元素. "
    "remove方法要么返回None (在包为空的情况下), 要么返回" (Some $v)
    ", 其中" $v "是非空列表的头元素."
    (MB (Prog (split2 $let:k (&= $newBag (Ap (: $lambda $us $.) (tu0 (Alloc $None) (Ap $newLock $unit)))))
              (split2 $let:k (&= $insert (: $lambda $x $. $lambda $v $.))
                      (Let:in $ell (Proj $1 $x)))
              (Ind 9 (Let:in $lock (Proj $2 $x)))
              (Ind 9 (: (Ap $acquire $lock) $\;))
              (Ind 9 (: (Store $ell (Some (tu0 $v (Deref $ell)))) $\;))
              (Ind 9 (Ap $release $lock))
              (split2 $let:k (&= $remove (: $lambda $x $.)) (Let:in $ell (Proj $1 $x)))
              (Ind 9 (Let:in $lock (Proj $2 $x)))
              (Ind 9 (: (Ap $acquire $lock) $\;))
              (Ind 9 (split2 $let:k (&= $r (split2 $match:k (Deref $ell) $with:k))))
              (Ind 12 (MatchArms))
              (Ind 12 $end:k)
              (Ind 9 (split2 $in:k (Seq (Ap $release $lock) $r)))))
    "我们希望得到包的一个规约, 使客户端能够在并发的环境中使用它, "
    "其中不同的线程向包中插入元素和从包中移除元素."
    (P "一个较弱但仍然有用的规约如下. 给定一个谓词" Φ
       ", 包中含有满足" (app Φ $x) "的元素" $x
       ". 插入一个元素时, 我们交出资源; 移除一个元素时, "
       "我们得回一个元素, 以及它满足该谓词的知识. 规约是:"
       (MB (Spec (list "" (: $exists $isBag $: (&-> (&c* (@ (&-> $Val $Prop)) $Val) $Prop) $.))
                 (list "" (: $forall (@ (&: Φ (&-> $Val $Prop))) $.))
                 (list "" (Ind 1 (Pers (@ (∀ $b (&=> (IsBag $b) (Pers (IsBag $b))))))))
                 (list $&& (Ind 1 (Ht $True (Ap $newBag $unit) $b (IsBag $b))))
                 (list $&& (Ind 1 (∀ (: $b $u) (Ht (&* (IsBag $b) (app Φ $u))
                                                   (Ap $insert $b $u) $us $True))))
                 (list $&& (Ind 1 (∀ $b (Ht (IsBag $b) (Ap $remove $b) $v
                                            (&disj (&= $v $None)
                                                   (∃ $x (&conj (&= $v (Some $x)) (app Φ $x)))))))))))
    (P "有了这个规约, 调用remove之后我们唯一能知道的是: "
       "如果我们取出了一个元素, 那么返回的元素满足所选的谓词" Φ
       ". 事实上, 给出更强的规约是困难的. 原因在于isBag谓词是可以自由复制的. "
       "而我们确实希望isBag是可复制的, 因为这使我们能够在任意多个线程之间共享它, "
       "进而使我们能够给出并发程序的规约并证明它们. "
       "isBag可复制的后果是, 并发运行的线程都能添加和移除元素, "
       "因此每个线程都无法保证调用remove时会取回哪个特定的元素.")
    (P "现在我们着手证明实现满足规约. isBag谓词定义如下:"
       (MB (&= (IsBag $b)
               (: $exists $ell $v $gamma $.
                  (&conj (&= $b (tu0 $ell $v))
                         (IsLock $v (∃ $xs (&* (&\|-> $ell $xs) (BagList $xs))) $gamma)))))
       "其中bagList由守卫递归定义为满足下式的唯一谓词"
       (MB (&= (BagList $xs)
               (&disj (&= $xs $None)
                      (: $exists $x $. $exists $r $.
                         (&* (&conj (&= $xs (Some (tu0 $x $r))) (app Φ $x))
                             (Later (@ (BagList $r)))))))
           "."))
    (P "设" (&: Φ (&-> $Val $Prop)) "是任意的."))
   ((Exercise #:id "e-8.41")
    "证明对任意" $b ", " (IsBag $b) "是持续的.")
   ((Exercise #:id "e-8.42")
    "证明newBag的规约:"
    (MB (Ht $True (Ap $newBag $unit) $b (IsBag $b)) "."))
   (P "注意, 由于对任意" $b ", " (IsBag $b)
      "都是持续的, 我们可以从上面声称的规约出发, 利用框架规则导出 (练习!) 下面的规约"
      (MB (∀ $b (Ht (IsBag $b) (Ap $remove $b) $v
                    (&* (@ (&disj (&= $v $None) (∃ $x (&conj (&= $v (Some $x)) (app Φ $x)))))
                        (IsBag $b)))))
      "也就是说, 我们不会丢失" $b "是一个包的知识.")
   (P "现在我们来证明remove方法的规约. 我们要证明的是, 对某个值" $b ","
      (MB (Ht (IsBag $b) (Ap $remove $b) $v
              (&disj (&= $v $None) (∃ $x (&conj (&= $v (Some $x)) (app Φ $x)))))))
   (P "由" (IsBag $b) "的定义, 使用" (RN "Ht-exist") ", 然后使用"
      (RN "Ht-persistently") "以及" (RN "Ht-Eq") ", 我们需要对某个" $ell
      ", " $lock "和" $gamma "证明"
      (MB (Ht (IsLock $lock (∃ $xs (&* (&\|-> $ell $xs) (BagList $xs))) $gamma)
              (appl $remove $ell $lock) $u
              (&disj (&= $u $None) (∃ $x (&conj (&= $u (Some $x)) (app Φ $x))))))
      "使用" (RN "Ht-beta") "和" (RN "Ht-let-det") ", 我们把问题归结为证明"
      (MB (Ht (IsLock $lock (∃ $xs (&* (&\|-> $ell $xs) (BagList $xs))) $gamma)
              $e $u
              (&disj (&= $u $None) (∃ $x (&conj (&= $u (Some $x)) (app Φ $x))))))
      "其中" $e "是程序"
      (MB (Prog (: (Ap $acquire $lock) $\;)
                (split2 $let:k (&= $r (split2 $match:k (Deref $ell) $with:k)))
                (Ind 3 (Tab "left left"
                            (list (Ind 1 $None) (: $=> $None))
                            (list (: $\| (Ap $Some $p))
                                  (: $=> (Seq (Store $ell (Proj $2 $p))
                                              (Some (par0 (Proj $1 $p))))))))
                (Ind 3 $end:k)
                (split2 $in:k (Seq (Ap $release $lock) $r)))))
   (P "使用顺序复合规则" (RN "Ht-seq")
      ", 我们把acquire的规约用作第一个三元组, 于是需要证明"
      (MB (Ht (&* (Locked $gamma) (∃ $xs (&* (&\|-> $ell $xs) (BagList $xs))))
              $e^ $u
              (&disj (&= $u $None) (∃ $x (&conj (&= $u (Some $x)) (app Φ $x))))))
      "其中" $e^ "是程序" $e "中acquire之后的部分.")
   (P "利用" $exists "和" $disj "对" $*
      "满足分配律这一事实 (见" (Ref "fig-4") "), 再用" (RN "Ht-exist")
      ", 然后用" (BagList $xs) "的定义以及" (RN "Ht-disj")
      ", 我们考虑两种情况. 第一种情况是"
      (MB (Ht (&* (Locked $gamma) (&\|-> $ell $xs) (&= $xs $None))
              $e^ $u
              (&disj (&= $u $None) (∃ $x (&conj (&= $u (Some $x)) (app Φ $x)))))))
   ((Exercise #:id "e-8.43")
    "证明上面的三元组 (或许可以在看过下面第二种情况的证明之后再做).")
   (P "在第二种情况下, 使用" (Ref "fig-4") "中的规则和" (RN "Ht-exist")
      "之后, 我们得到下面的证明义务."
      (MB (HtL (&* (Locked $gamma) (&\|-> $ell $xs) (&= $xs (Some (tu0 $x $r)))
                  (app Φ $x) (Later (BagList $r)))
              $e^ $u
              (&disj (&= $u $None) (∃ $x (&conj (&= $u (Some $x)) (app Φ $x))))))
      "由" (RN "Ht-Eq") "和推论规则, 它化简为证明"
      (MB (Ht (&* (Locked $gamma) (&\|-> $ell (Some (tu0 $x $r)))
                  (app Φ $x) (Later (BagList $r)))
              $e^ $u
              (∃ $x (&conj (&= $u (Some $x)) (app Φ $x))))
          "."))
   (P "我们使用let规则" (RN "Ht-let-det") ". 对于第一个前提, 我们证明"
      (MB (HtV #f (&* (Locked $gamma) (&\|-> $ell (Some (tu0 $x $r)))
                      (app Φ $x) (Later (BagList $r)))
               (Prog (split2 $match:k (Deref $ell) $with:k)
                     (Tab "left left"
                          (list (Ind 1 $None) (: $=> $None))
                          (list (: $\| (Ap $Some $p))
                                (: $=> (Seq (Store $ell (Proj $2 $p))
                                            (Some (par0 (Proj $1 $p)))))))
                     $end:k)
               $u
               (&* (&conj (&= $u (Some $x)) (&\|-> $ell $r)) (app Φ $x) (Locked $gamma)
                   (BagList $r))))
      "(注意后条件中bagList上的" $later "被省去了). 我们从bind规则开始, 然后使用"
      (RN "Ht-load") "规则, 再使用" (RN "Ht-Match") ", 这意味着我们需要证明"
      (MB (HtV #f (&* (Locked $gamma) (&\|-> $ell (Some (tu0 $x $r)))
                      (app Φ $x) (Later (BagList $r)))
               (Seq (Store $ell (Ap $pi_2 (tu0 $x $r))) (Some (par0 (Ap $pi_1 (tu0 $x $r)))))
               $u
               (&* (&conj (&= $u (Some $x)) (&\|-> $ell $r)) (app Φ $x) (Locked $gamma)
                   (BagList $r))))
      "使用" (RN "Ht-bind") "和" (RN "Ht-Proj") ", 它化简为证明"
      (MB (HtV #f (&* (Locked $gamma) (&\|-> $ell (Some (tu0 $x $r)))
                      (app Φ $x) (Later (BagList $r)))
               (Seq (Store $ell $r) (Some (par0 (Ap $pi_1 (tu0 $x $r)))))
               $u
               (&* (&conj (&= $u (Some $x)) (&\|-> $ell $r)) (app Φ $x) (Locked $gamma)
                   (BagList $r))))
      "使用顺序复合规则, 我们先证明"
      (MB (HtV #f (&* (Locked $gamma) (&\|-> $ell (Some (tu0 $x $r)))
                      (app Φ $x) (Later (BagList $r)))
               (Store $ell $r)
               $us
               (&* (&\|-> $ell $r) (app Φ $x) (Locked $gamma) (BagList $r))))
      "这里使用" (RN "Ht-frame-atomic") "去掉bagList上的" $later
      ". 顺序复合规则的第二个前提, 即三元组"
      (MB (HtV #f (&* (&\|-> $ell $r) (app Φ $x) (Locked $gamma) (BagList $r))
               (Some (par0 (Ap $pi_1 (tu0 $x $r))))
               $u
               (&* (&conj (&= $u (Some $x)) (&\|-> $ell $r)) (app Φ $x) (Locked $gamma)
                   (BagList $r))))
      "则很容易建立. 练习!")
   (P "最后, 我们需要建立规则" (RN "Ht-let-det") "的第二个前提, 也就是证明"
      (MB (HtV #f (&* (&\|-> $ell $r) (app Φ $x) (Locked $gamma) (BagList $r))
               (Seq (Ap $release $lock) (Some $x))
               $u
               (∃ $x (&conj (&= $u (Some $x)) (app Φ $x)))))
      "我们可以使用顺序复合规则以及release的规约, 把资源"
      (&\|-> $ell $r) ", " (Locked $gamma) "和" (BagList $r)
      "交还给锁. 剩下要证明的是"
      (MB (HtV #f (app Φ $x) (Some $x) $u
               (∃ $x (&conj (&= $u (Some $x)) (app Φ $x)))))
      "这是直接的.")
   ((Remark #:id "e-8.44")
    "注意, 即使我们不调用release, 也可以利用弱化, 即规则"
    (&vdash (&* $P $Q) $P)
    ", 证明同样的三元组. 这样的实现确实是安全的, "
    "但我们永远无法从包中移除多于一个元素, 因为我们无法多次获取锁. "
    "这是关于Iris这类仿射程序逻辑的一个一般性观察. "
    "不过, 在Iris中可以给锁模块一个更强的规约, 以确保获取的锁必须被释放, "
    "但这需要更复杂地使用Iris的基础逻辑, 因此我们在这里不深究, "
    "而只关注安全性规约.")
   ((Exercise #:id "e-8.45")
    "证明insert方法的规约:"
    (MB (∀ (: $b $u) (Ht (&* (IsBag $b) (app Φ $u)) (Ap $insert $b $u) $us $True))))
   (H3* "权威资源代数: 计数器模块" #:id "sec-8.7")
   (P "在本节中, 我们将尝试给出一个可以同时被许多不同线程使用的计数器模块的规约. "
      "我们将看到, 为了做到这一点, 我们必须引入一种新的资源代数, 即"
      (Em "权威资源代数") ".")
   (P "规约的第一次尝试如下. 计数器模块有三个方法: newCounter用于创建一个新的计数器, "
      "incr用于增加计数器的值, read用于读取计数器的当前值. "
      "有一个抽象谓词" (IsCounter $v $n) ", 它应当表示" $v
      "是一个当前值为" $n "的计数器. 这个谓词应当是持续的, "
      "以便不同的线程可以同时访问计数器. 因此, " (IsCounter $v $n)
      "不能表示" $n (Em "恰好") "是计数器的值, 而只能表示其下界. "
      "我们之所以能给出下界, 是因为计数器的值只会增加. "
      "特别地, 其他线程只能增加计数器的值, 因此它们永远不会使我们的下界失效.")
   (P "这样一来, incr方法的规约就很直接了: 计数器值的下界增加" $1
      ", 而且increment返回计数器原来的值, 我们知道它的下界."
      (MB (: $forall $v $. $forall $n $.
             (Ht (IsCounter $v $n) (Ap $incr $v) $u
                 (&* (&>= $u $n) (IsCounter $v (&+ $n $1)))))
          ".")
      "按照上面的讨论, 读取计数器的值时, 它可能比我们通过isCounter谓词所知的值更大, "
      "即其他线程可能在我们不知情的情况下增加了它的值."
      (MB (: $forall $v $. $forall $n $.
             (Ht (IsCounter $v $n) (Ap $read $v) $u (&>= $u $n)))))
   (P "我们心目中的计数器实现如下. newCounter方法创建计数器, "
      "它只是一个包含计数器值的位置."
      (MB (&= (Ap $newCounter $unit) (Alloc $0)))
      "incr方法把计数器的值增加" $1 ". 由于"
      (Store $ell (&+ (Deref $ell) $1))
      "不是一个原子操作, 我们像前面的例子中那样使用一个" $CAS "循环."
      (MB (Prog (split2 $rec:k (&:= (Ap $incr $ell) (Let:in $n (Deref $ell))))
                (Ind 6 (Let:in $m (&+ $n $1)))
                (Ind 6 (If (CAS $ell $n $m) $n (Ap $incr $ell)))))
      "最后, read方法只是读取值"
      (MB (&= (Ap $read $ell) (Deref $ell)) "."))
   (P "那么, isCounter谓词应该是什么呢? 第一次尝试可能就是简单的"
      (MB (&= (IsCounter $ell $n) (&\|-> $ell $n)) ".")
      "但这显然行不通, 因为这样的isCounter谓词不是持续的. "
      "第二次尝试可能是把指向断言放进不变式中, 如"
      (MB (&= (IsCounter $ell $n) (: $exists $iota $. (Inv (&\|-> $ell $n) $iota))) "."))
   (P "这离目标更近了一些, 但问题在于" (&\|-> $ell $n)
      "不是所有方法的不变式, 即并非所有方法都维持这个不变式. "
      "特别地, 增加方法就不维持它. 回忆一下, 我们永远不能改变存储在不变式中的断言, "
      "例如, 我们不能把" (Inv (&\|-> $ell $n) $iota) "改为"
      (Inv (&\|-> $ell (@ (&+ $n $1))) $iota)
      ". 一个不变式可以是" (∃ $m (&\|-> $ell $m))
      ", 但这样我们就需要设法把" $m "与isCounter谓词的参数" $n
      "联系起来. 一个想法可能是使用不变式"
      (MB (∃ $m (&conj (&\|-> $ell $m) (&>= $m $n))))
      "从而有"
      (MB (&= (IsCounter $ell $n)
              (: $exists $iota $. (Inv (∃ $m (&conj (&\|-> $ell $m) (&>= $m $n))) $iota)))
          "."))
   (P "这是一个不变式, 但它不够强. 我们无法用这个不变式证明增加方法, "
      "因为我们无法把" (IsCounter $ell $n) "更新为"
      (IsCounter $ell (&+ $n $1))
      ", 因为我们无法改变不变式中的断言. 我们可以得出结论: "
      "任何直接在不变式中提及" $n "的尝试都必然失败, "
      "所以我们需要某种别的方式把真实的计数器值" $m "与下界" $n
      "联系起来. 我们将使用幽灵状态. 想法是, 在不变式中我们将有某个依赖于" $m
      "的幽灵状态, 我们称之为" (Own (Au $m) $gamma)
      ", 而在不变式之外, 我们将在" (IsCounter $ell $n)
      "谓词中保留另一部分幽灵状态. 我们称这部分为" (Own (Fr $n) $gamma)
      ". 让我们看看, 为了能用"
      (EqN 38 (&= (IsCounter $ell $n $gamma)
                  (&* (Own (Fr $n) $gamma)
                      (: $exists $iota $.
                         (Inv (∃ $m (&* (&\|-> $ell $m) (Own (Au $m) $gamma))) $iota)))))
      "作为抽象谓词来验证计数器的例子, 我们需要资源代数满足什么. "
      "首先, 为了验证newCounter方法, 我们需要能够为初始状态"
      (Own (&d* (Au $0) (Fr $0)) $gamma) "分配幽灵状态. 这可以用"
      (RN "Ghost-alloc") "做到, 只要证明当两个数相同时幽灵状态是有效的: "
      (&in (&d* (Au $n) (Fr $n)) $V:script)
      ". 其次, 为了验证read方法, 我们将打开不变式, 经过一些化简后将有"
      (Own (&d* (Au $m) (Fr $n)) $gamma) ", 而我们将要返回的值是" $m
      ". 由此我们应当能够得出" (&>= $m $n) ". 使用" (RN "Own-valid")
      "我们有" (&in (&d* (Au $m) (Fr $n)) $V:script) ", 其中" $V:script
      "是我们试图定义的资源代数的有效元素的集合. 因此我们需要能够从"
      (&in (&d* (Au $m) (Fr $n)) $V:script) "得出" (&>= $m $n)
      ". 接下来, 如果" (IsCounter $ell $n $gamma) "要是持续的, 那么"
      (Own (Fr $n) $gamma) "必须是持续的, 而这只有在"
      (&= (&abs (Fr $n)) (Fr $n)) "时才成立 (见" (RN "Persistently-core")
      "), 其中" (&abs $d*) "是我们正在定义的资源代数的核运算. "
      "特别地, 这意味着对任意" $n ", " (Fr $n) "都必须是可复制的.")
   (P "最后, 我们来看看为了验证incr方法需要什么. 正如我们现在已多次看到的, "
      "当" $CAS "操作成功时, 我们必须更新幽灵状态. 就在" $CAS
      "操作成功之前, 可用的资源有"
      (MB (&* (&\|-> $ell $k) (Own (&d* (Au $k) (Fr $n)) $gamma)))
      "而紧接着之后我们将有"
      (MB (&* (&\|-> $ell (@ (&+ $k $1))) (Own (&d* (Au $k) (Fr $n)) $gamma)) ".")
      "利用这些, 我们需要重新建立不变式, 并得到" (Own (Fr (@ (&+ $n $1))) $gamma)
      ", 以便得出"
      (MB (IsCounter $ell (&+ $n $1) $gamma) ".")
      "做到这一点的唯一方式是用" (RN "Ghost-update")
      "更新幽灵状态. 因此, 有下面的保框更新就足够了"
      (MB (&~> (&d* (Au $k) (Fr $n)) (&d* (Au (@ (&+ $k $1))) (Fr (@ (&+ $n $1))))) "."))
   (P "概括一下, 下面是对我们的资源代数的要求."
      (EqN 39 (&in (&d* (Au $n) (Fr $n)) $V:script))
      (EqN 40 (&= (&abs (Fr $n)) (Fr $n)))
      (EqN 41 (&=> (&in (&d* (Au $m) (Fr $n)) $V:script) (&>= $m $n)))
      (EqN 42 (&~> (&d* (Au $m) (Fr $n)) (&d* (Au (@ (&+ $m $1))) (Fr (@ (&+ $n $1)))))))
   (P "现在我们定义一个资源代数, 使我们能够得到这些性质. 令"
      (&= $M:script (&c* $NNbt $NN)) ", 其中" $NNbt
      "是添加了两个额外元素" $bottom "和" $top
      "的自然数集合. 定义运算" $d* "为"
      (MB (&= (&d* (tu0 $x $n) (tu0 $y $m))
              (Cases (list (tu0 $y (appl $max $n $m)) (Txt "若" (&= $x $bottom)))
                     (list (tu0 $x (appl $max $n $m)) (Txt "若" (&= $y $bottom)))
                     (list (tu0 $top (appl $max $n $m)) (Txt "其他情况")))))
      "容易看出 (练习!), 这使" $M:script
      "成为一个交换半群. 此外它有一个单位元, 即元素" (tu0 $bottom $0) ".")
   (P "对于" (&in (&cm $m $n) $NN) ", 我们用" (Au $m) "表示" (tu0 $m $0)
      ", 用" (Fr $n) "表示" (tu0 $bottom $n)
      ". 利用运算的定义, 显然有" (&= (&d* (Au $m) (Fr $n)) (tu0 $m $n))
      ". 于是性质 (39) 是直接的, 因为" (tu0 $n $n) "的有效性化简为"
      (&>= $n $n) ", 这是平凡的. 因此, 为了得到性质 (41), 我们应当要求: 若对自然数"
      $n "和" $m "有" (&in (tu0 $m $n) $V:script) ", 则" (&>= $m $n)
      ". 此外, 有效元素集合的闭包条件说明, 有效元素的子部分也必须是有效的. 因此, "
      "由于我们希望" (&in (&= (tu0 $n $n) (&d* (Fr $n) (Au $n))) $V:script)
      ", 我们也必须有" (&in (&= (Fr $n) (tu0 $bottom $n)) $V:script)
      ". 考虑到这一点, 我们把有效元素的集合定义为"
      (MB (&= $V:script (setI (tu0 $x $n)
                              (&disj (&= $x $bottom) (&conj (&in $x $NN) (&>= $x $n)))))
          ".")
      "特别注意, 形如" (tu0 $top $n) "的元素" (Em "不")
      "是有效的. 有了这个定义, 我们可以看出性质 (41) 成立.")
   (P "要求 (40) 定义了元素" (Fr $n) "上的核. 把它扩展到整个" $M:script
      ", 使之仍然满足核的所有公理的唯一方式是定义"
      (MB (&= (&abs (tu0 $x $n)) (tu0 $bottom $n)) ".")
      "容易看出, 这个定义使" (tu0 $M:script $V:script (&abs $d*))
      "成为一个有单位元的资源代数.")
   (P "最后, 我们来检查性质 (42). 回忆保框更新的" (Ref "e-8.23")
      ". 设" (&in (tu0 $x $y) $M:script) "使得"
      (&d* (@ (&d* (Au $m) (Fr $n))) (tu0 $x $y))
      "是有效的. 这特别意味着" (&= $x $bottom) "且"
      (&>= $m (appl $max $n $y)) ". 因此"
      (&>= (&+ $m $1) (appl $max (&+ $n $1) $y)) ", 从而"
      (&d* (@ (&d* (Au (@ (&+ $m $1))) (Fr (@ (&+ $n $1))))) (tu0 $x $y))
      "也是有效的, 如所需.")
   (P "特别注意, 为了得出" $x "必须是" $bottom ", "
      (&= (&d* (Au $m) (Au $k)) (tu0 $top $0)) (Em "不")
      "有效是必要的, 这就是我们以这种颇为奇特的方式定义运算的原因.")
   ((Exercise #:id "e-8.46")
    "设" (&: $isCounter (&-> $Val $NN $GhostName $Prop)) "是谓词"
    (MB (&= (IsCounter $ell $n $gamma)
            (&* (Own (Fr $n) $gamma)
                (: $exists $iota $.
                   (Inv (∃ $m (&* (&\|-> $ell $m) (Own (Au $m) $gamma))) $iota))))
        ".")
    "证明上面定义的各方法满足下面的规约."
    (MB (Lines (Ht $True (Ap $newCounter $unit) $u (∃ $gamma (IsCounter $u $0 $gamma)))
               (: $forall $gamma $. $forall $v $. $forall $n $.
                  (Ht (IsCounter $v $n $gamma) (Ap $read $v) $u (&>= $u $n)))
               (: $forall $gamma $. $forall $v $. $forall $n $.
                  (Ht (IsCounter $v $n $gamma) (Ap $incr $v) $u
                      (&* (&>= $u $n) (IsCounter $v (&+ $n $1) $gamma)))))))
   ((Exercise #:id "e-8.47")
    "设" $e "是程序"
    (MB (Let $c (Ap $newCounter $unit) (Seq (@ (&par (Ap $incr $c) (Ap $incr $c))) (Ap $read $c)))
        ".")
    "使用上一个练习中计数器模块的规约, 证明" $e "满足下面的规约."
    (MB (Ht $True $e $v (&>= $v $1)) "."))
   (P (B "一个更精确的计数器规约"))
   (P "给定" (Ref "e-8.46") "中计数器的规约, 上面练习中程序" $e
      "的规约已是可能得到的最强规约. 然而, 从操作上我们知道, 该程序的结果恰好是值"
      $2 ". 用上面那样的isCounter谓词, 我们无法证明这样精确的结果, "
      "原因很简单: isCounter是可以自由复制的, 因此在每个线程中, "
      "我们都不知道是否有其他线程在使用计数器, 从而可能增加它的值.")
   (P "为了给计数器一个更精确的规约, 我们必须记录我们是否是当前唯一能访问计数器的一方, "
      "还是可能有其他线程在使用它. 这可以按下面的方式使用分数来做到. "
      "isCounter将由" $q "参数化, 它表示对计数器的所有权的程度. "
      "如果我们拥有整个计数器, 即" (&= $q $1)
      ", 那么我们就知道它的确切值. 如果我们只拥有它的一部分, 那么我们只知道它的下界. "
      "因此read方法有两个规约."
      (MB (Lines (: $forall $gamma $. $forall $v $. $forall $n $.
                    (Ht (IsCounter $v $n $gamma $1) (Ap $read $v) $u (&= $u $n)))
                 (: $forall $q $. $forall $gamma $. $forall $v $. $forall $n $.
                    (Ht (IsCounter $v $n $gamma $q) (Ap $read $v) $u (&>= $u $n))))))
   (P "增加方法有类似的规约, 只是它由" $q
      "参数化, 而newCounter方法创建的计数器完全归创建它的线程所有.")
   (P "下一个问题是如何共享计数器. 如上所述, isCounter谓词不能是持续的. "
      "相反, 在拆分计数器时, 我们必须记录还有别人也可以使用它. "
      "我们通过给计数器谓词增加一个分数参数" (&in $p (: $lp0 $0 $cm $1 $rb0)) "来做到这一点."
      " 这个分数表示我们对计数器的知识程度. 如果" (&= $p $1)
      ", 我们拥有计数器的全部所有权, 因此可以知道它的确切值. "
      "否则, 和先前的计数器规约一样, 我们只知道它的下界. "
      "利用新的isCounter谓词的下面这个拆分性质"
      (MB (&dashvdash (&* (IsCounter $v $n $gamma $p) (IsCounter $v $m $gamma $q))
                      (IsCounter $v (&+ $n $m) $gamma (&+ $p $q))))
      "我们可以创建计数器, 在不同的线程之间共享它, "
      "然后在所有这些线程都执行完毕后, 合并所有的计数器并读出确切的值.")
   (P "鉴于这条规则, 断言" (IsCounter $v $n $gamma $p)
      "还有另一种读法. 可以把它读作: 这个线程对计数器总值的贡献恰好是" $n
      ". 如果" $p "是" $1 ", 那么这就是唯一的线程, 因此计数器的值恰好是" $n ".")
   (P "为了定义所需的isCounter谓词并证明所需的规约, "
      "我们需要一个与第一个计数器规约所用的类似, 但更复杂的资源代数. "
      "为此, 我们需要把上面定义的资源代数推广为称作"
      (Em "权威资源代数") "的构造.")
   ((Example #:id "e-8.48")
    (B "(权威资源代数). ")
    "给定一个单位元为" $epsilon ", 有效元素集合为" $V:script ", 核为"
    (&abs $d*) "的" (Em "有单位元的") "资源代数" $M:script ", 令"
    (AuthRA $M:script) "是这样的资源代数: 它的载体是集合"
    (&c* $Mbt $M:script) " (回忆一下, " $Mbt "是集合" $M:script
    "加上两个新元素" $bottom "和" $top "), 它的运算定义为"
    (MB (&= (&d* (tu0 $x $a) (tu0 $y $b))
            (Cases (list (tu0 $y (&d* $a $b)) (Txt "若" (&= $x $bottom)))
                   (list (tu0 $x (&d* $a $b)) (Txt "若" (&= $y $bottom)))
                   (list (tu0 $top (&d* $a $b)) (Txt "其他情况")))))
    "核函数定义为 (回忆一下, 在有单位元的资源代数中核是全函数; 见"
    (Ref "e-8.12") ")"
    (MB (&= (_ (&abs (tu0 $x $a)) (AuthRA $M:script)) (tu0 $bottom (&abs $a))))
    "而有效元素的集合是"
    (MB (&= (_ $V:script (AuthRA $M:script))
            (setI (tu0 $x $a)
                  (&disj (&conj (&= $x $bottom) (&in $a $V:script))
                         (&conj (&in $x $M:script) (&in $x $V:script) (&prcue $a $x))))))
    "我们用" (Au $m) "表示" (tu0 $m $epsilon) ", 用" (Fr $n) "表示"
    (tu0 $bottom $n) ".")
   ((Exercise #:id "e-8.49")
    "证明我们在" (Ref "e-8.46") "的计数器规约中使用的资源代数" $M:script
    "恰好是资源代数" (AuthRA (_ $NN (Mtext "max"))) ", 其中"
    (_ $NN (Mtext "max"))
    "是这样的资源代数: 它的载体是自然数集合, 运算是取最大值, "
    "核是恒等函数, 并且所有元素都有效.")
   ((Exercise #:id "e-8.50")
    "对任意" (Em "有单位元的") "资源代数" $M:script ", 证明资源代数"
    (AuthRA $M:script) "的下列性质."
    (Ul (Li (AuthRA $M:script) "有单位元, 单位元为" (tu0 $bottom $epsilon)
            ", 其中" $epsilon "是" $M:script "的单位元")
        (Li "对任意" $x "和" $y ", "
            (&!in (&d* (Au $x) (Au $y)) (_ $V:script (AuthRA $M:script))))
        (Li (&= (&d* (Fr $x) (Fr $y)) (Fr (@ (&d* $x $y)))))
        (Li (&=> (&in (&d* (Au $x) (Fr $y)) $V:script) (&prcue $y $x)))
        (Li "若" (&d* $x $z) "在" $M:script "中有效, 则在" (AuthRA $M:script) "中"
            (MB (&~> (&d* (Au $x) (Fr $y)) (&d* (Au (@ (&d* $x $z))) (Fr (@ (&d* $y $z)))))))
        (Li "若" (&d* $x $z) "在" $M:script "中有效且" (&prcue $w $z)
            ", 则在" (AuthRA $M:script) "中"
            (MB (&~> (&d* (Au $x) (Fr $y)) (&d* (Au (@ (&d* $x $z))) (Fr (@ (&d* $y $w)))))))))
   (P "回忆我们先前使用的isCounter谓词"
      (MB (&= (IsCounter $ell $n $gamma)
              (&* (Own (Fr $n) $gamma)
                  (: $exists $iota $.
                     (Inv (∃ $m (&* (&\|-> $ell $m) (Own (Au $m) $gamma))) $iota))))
          ".")
      "我们希望把表示这个线程拥有多少计数器的分数" $p
      "纳入其中. 我们这样做:"
      (MB (&= (IsCounter $ell $n $gamma $p)
              (&* (Own (Fr (tu0 $p $n)) $gamma)
                  (: $exists $iota $.
                     (Inv (∃ $m (&* (&\|-> $ell $m) (Own (Au (tu0 $1 $m)) $gamma))) $iota))))
          "."))
   (P "于是不变式存储计数器的确切值, 而由于它知道确切值, 分数为" $1
      ". 断言" (Own (Fr (tu0 $p $n)) $gamma)
      "把计数器的实际值与特定线程所知道的值联系起来. 现在, 为了在" $p "为" $1
      "时能够读出计数器的确切值, 我们需要这样的性质: 若"
      (&d* (Au (tu0 $1 $m)) (Fr (tu0 $1 $n))) "有效, 则" (&= $n $m)
      ". 此外, 我们需要这样的性质: 若" (&d* (Au (tu0 $1 $m)) (Fr (tu0 $p $n)))
      "有效, 则" (&>= $m $n) ". 最后, 我们希望得到"
      (&dashvdash (IsCounter $ell (&+ $n $k) $gamma (&+ $p $q))
                  (&* (IsCounter $ell $n $gamma $p) (IsCounter $ell $k $gamma $q)))
      ". 实现所有这些的方法是取资源代数"
      (AuthRA (Opt (@ (&c* $QQ01 $NN)))) ", 其中"
      (Ul (Li $QQ01 "是" (Ref "e-8.17") "中的分数资源代数,")
          (Li $NN "是以" (Em "加法") "为运算, 并且每个元素都有效的自然数资源代数,")
          (Li "而" (Opt (@ (&c* $QQ01 $NN)))
              "是前两者之积上的选项资源代数.")))
   ((Exercise #:id "e-8.51")
    "证明资源代数" (Opt (@ (&c* $QQ01 $NN))) "的下列性质."
    (Ul (Li (&= (&d* (tu0 $p $n) (tu0 $q $m)) (tu0 (&+ $p $q) (&+ $n $m))))
        (Li "若" (&<= $q $1) ", 则" (&prcue (tu0 $p $n) (tu0 $q $m)) "当且仅当"
            (Ul (Li (&<= $p $q) "且" (&<= $n $m)
                    " (其中" $<= "是自然数和有理数上的标准序)")
                (Li "若" (&= $p $1) ", 则" (&= $q $1) "且" (&= $n $m) "."))))
    "并证明资源代数" (AuthRA (Opt (@ (&c* $QQ01 $NN)))) "的下列性质."
    (Ul (Li (&= (&d* (Fr (tu0 $p $n)) (Fr (tu0 $q $m))) (Fr (tu0 (&+ $p $q) (&+ $n $m)))))
        (Li "若" (&d* (Au (tu0 $1 $m)) (Fr (tu0 $p $n))) "有效, 则"
            (&<= $n $m) "且" (&<= $p $1))
        (Li "若" (&d* (Au (tu0 $1 $m)) (Fr (tu0 $1 $n))) "有效, 则" (&= $n $m))
        (Li (&~> (&d* (Au (tu0 $1 $m)) (Fr (tu0 $p $n)))
                 (&d* (Au (tu0 $1 (&+ $m $1))) (Fr (tu0 $p (&+ $n $1))))) ".")))
   (P "利用上一个练习中关于幽灵更新的结果, 下面这个练习是对"
      (Ref "e-8.46") "的直接改编.")
   ((Exercise #:id "e-8.52")
    "设isCounter是谓词"
    (MB (&= (IsCounter $ell $n $gamma $p)
            (&* (Own (Fr (tu0 $p $n)) $gamma)
                (: $exists $iota $.
                   (Inv (∃ $m (&* (&\|-> $ell $m) (Own (Au (tu0 $1 $m)) $gamma))) $iota))))
        ".")
    "首先证明对任意" (&cm $p $q $n) "和" $k ", 我们有"
    (MB (&dashvdash (IsCounter $ell (&+ $n $k) $gamma (&+ $p $q))
                    (&* (IsCounter $ell $n $gamma $p) (IsCounter $ell $k $gamma $q)))
        ".")
    (P "接着证明上面定义的各方法满足下面的规约."
       (MB (Lines (Ht $True (Ap $newCounter $unit) $u (∃ $gamma (IsCounter $u $0 $gamma $1)))
                  (: $forall $p $. $forall $gamma $. $forall $v $. $forall $n $.
                     (Ht (IsCounter $v $n $gamma $p) (Ap $read $v) $u (&>= $u $n)))
                  (: $forall $gamma $. $forall $v $. $forall $n $.
                     (Ht (IsCounter $v $n $gamma $1) (Ap $read $v) $u (&= $u $n)))
                  (: $forall $p $. $forall $gamma $. $forall $v $. $forall $n $.
                     (Ht (IsCounter $v $n $gamma $p) (Ap $incr $v) $u
                         (&* (&>= $u $n) (IsCounter $v (&+ $n $1) $gamma $p))))))))
   (P "使用上一个练习中的规约, 我们现在可以重新审视" (Ref "e-8.47")
      ", 给出它最精确的规约.")
   ((Exercise #:id "e-8.53")
    "设" $e "是程序"
    (MB (Let $c (Ap $newCounter $unit) (Seq (@ (&par (Ap $incr $c) (Ap $incr $c))) (Ap $read $c)))
        ".")
    "使用上一个练习中计数器模块的规约, 证明" $e "满足下面的规约."
    (MB (Ht $True $e $v (&= $v $2)) "."))
   (H3* (Span "通过" (Fork (Mrow)) "实现并行复合") #:id "sec-8.8")
   (P "现在我们可以展示如何从下面这条关于原语" (Fork (Mrow))
      "的规则, 导出我们在" (Ref "sec-8.1") "中直接给出的证明规则" (RN "Ht-par")
      ". 原语" (Fork (Mrow)) "的规则如下."
      (MB (Rule "Ht-fork"
                (&vdash $S (HtM $E:script $P $e $us $True))
                (&vdash $S (HtM $E:script $P (Fork $e) $v (&= $v $unit))))))
   (P "关键之处在于, 我们只要求派生出的线程是安全的, 而不关心它的返回值, "
      "因此前提中的后条件是" $True ".")
   (P "回忆一下" (Ref "sec-8.1") "中并行复合是如何定义的. "
      "它使用两个辅助方法: " $spawn ", 它创建一个新线程以及一个"
      (Q "共享通道") ", 用来在新线程完成时发出信号; 以及" $join
      "方法, 它监听该通道, 直到派生出的线程完成. "
      "这些方法本身也有意义, 因为与单纯的" (Fork (Mrow))
      "不同, 它们使我们能够等待派生出的线程结束. "
      "由于我们使用一个共享通道, 我们将使用一个不变式来允许两个线程访问它.")
   (P "方法" $spawn "以一个函数" $f "为参数. 假设对某些谓词" $P "和"
      (Bind $v $Q) ", " $f "具有下面的规约."
      (MB (Ht $P (Ap $f $unit) $v $Q) "."))
   (P "固定这些参数之后, 我们定义下面的谓词"
      (MB (&defeq (appl $joinHandle $ell $gamma (Bind $v $Q))
                      (&* (Own $unit $gamma)
                          (Inv (&disj (&\|-> $ell $None)
                                      (∃ $x (&* (&\|-> $ell (Some $x)) (app $Q $x)))
                                      (&* (&\|-> $ell $hole) (Own $unit $gamma)))
                               $iota)))
          ".")
      "这里我们使用单元素集合上的独占资源代数 (见" (Ref "e-8.18")
      "). 想法是, " $spawn
      "方法返回这个句柄, 它包含关于派生出的线程的状态的信息. "
      "开始时不变式处于第一个状态, 位置" $ell "指向None. 一旦" $spawn
      "终止, 直觉上不变式将处于第二个状态, 有" (&\|-> $ell (Some $x)) "和"
      (app $Q $x) ".")
   (P "当" $join "方法等待该位置变为" (Some $x) "时, 它将拥有"
      (Own $unit $gamma)
      "令牌, 这使它知道不变式要么处于第一个状态, 要么处于第二个状态. "
      "一旦处于第二个状态, " $join
      "方法将以第三个状态关闭不变式, 把" (Own $unit $gamma)
      "转移进去, 并得到" (app $Q $x) ".")
   ((Exercise #:id "e-8.54")
    "按照上面的描述, 详细证明" $spawn "和" $join "方法的下列规约."
    (RulesB (list
         (Rule "Ht-spawn"
               (Ht $P (Ap $f $unit) $v $Q)
               (Ht $P (app $spawn $f) $ell
                   (∃ $gamma (appl $joinHandle $ell $gamma (Bind $v $Q)))))
         (Rule "Ht-join"
               (Ht (appl $joinHandle $ell $gamma (Bind $v $Q)) (app $join $ell) $v $Q))))
    "利用这些规约, 导出并行复合操作的规约" (RN "Ht-par") ".")
   ))
