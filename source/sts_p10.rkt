#lang racket
(provide sts_p10)
(require "sts_defs.rkt")
;local notation
(define $count (Sf "count"))
(define $e_count (_ $e $count))
(define $e_count^ (_^ $e $count $prime))
(define $inc (Rm "inc"))
(define $par (Mo "&#x2225;" #:attr* '((lspace "0.25em") (rspace "0.25em"))))
(define-infix* (&par $par))
(define $2:n (Num 2))
(define (Call f . x*) (if (null? x*) (: f $unit) (apply appl f x*)))
(define (NewP e) (app $new:k e))
(define $CASe (CAS $e_1 $e_2 $e_3))
(define $mklock (Rm "mklock"))
(define $lock (Rm "lock"))
(define $unlock (Rm "unlock"))
(define $await (Rm "await"))
(define $lock:p (Sf "lock"))   ;the predicate
(define $locked (Sf "locked"))
(define $flip (Sf "flip"))
(define $with:s (Sf "with"))
(define (With l e) (: (app $with:s l) (cur0 e)))
(define (pt l v) (&\|-> l v))
(define (pte v) (pt $ell v))
(define $LP (appl $lock:p $ell $P))
(define $LgP (appl (_ $lock:p $gamma) $ell $P))
(define $Lg (app $locked $gamma))
(define $comparable (Mtext "可比较"))
(define (Cmp x) (: x (Mtext "&nbsp;可比较")))
(define $w:ll (app $lock $ell))
(define $WL (Wp $w:ll $blank $P))
(define $BWL (Pers $WL))
(define (IfL b) (If b $unit $w:ll))
(define $CASl (CAS $ell $false:k $true:k))
(define $Qv (app $Q $v))
(define $~>t (_ $~> $t))
(define-infix* (&~>t $~>t))
(define $++ (Mo "++"))
(define-infix* (&++ $++))
(define $T_l (_ $T $l))
(define $T_r (_ $T $r))
(define $T_f (_ $T $f))
(define (Lst . x*) (bra0 (apply &cm x*)))
(define $eh (tu0 $e $h))
(define $E-N (&setminus $E:mask $N:ns))
(define $T-N (&setminus $top $N:ns))
(define $r01 (&disj (pt $r $0:n) (pt $r $1:n)))
(define $Inv01 (Inv $r01 $N:ns))
(define $v01 (&disj (&= $v $0:n) (&= $v $1:n)))
(define $forkr (Seq (Fork (Store $r $1:n)) (Deref $r)))
(define $lk1 (&disj (pte $true:k) (&sep (pte $false:k) (Later $P))))
(define (Lem-spec) (Ht $LP $w:ll $blank $P))
(define $CHAN (Rm "CHAN"))
(define $Chan (Rm "Chan"))
(define $chan (Rm "chan"))
(define $send (Rm "send"))
(define $receive (Rm "receive"))
(define $COUNTER (Rm "COUNTER"))
(define $Counter (Rm "Counter"))
(define $counter (Rm "counter"))
(define $get (Rm "get"))
(define $mkmutex (Rm "mkmutex"))
(define $acquire (Rm "acquire"))
(define $mutex (Rm "mutex"))
(define $unwrap (Rm "unwrap"))
(define $None (Sf "None"))
(define $Some (Sf "Some"))
(define (Some x) (app $Some x))
(define $await:s (Sf "await"))
(define $CmpXchg (Sf "CmpXchg"))
(define $pi_1 (_ $pi $1))
(define $pi_2 (_ $pi $2))
(define $hookarrow (Mo "&#x21AA;"))
(define (GVar i q n) (: (_ $gamma i) (^^ $hookarrow q) n))
(define $half (&/ $1 $2))
(define (ptP) (: $ell (Mo "&#x21A6;:") $P))
(define $1->a (&-> $One $alpha))
(define $c123 (list $c_1 $c_2 $l))
;the four tokens of the channel proof: red ones are held by the locks, blue ones by the invariant
(define (Tok color i)
  (_ (Mo "&bull;" #:attr* `((form "infix") (lspace "0") (rspace "0") (mathcolor ,color)))
     (Mi (symbol->string i) #:attr* `((mathcolor ,color)))))
(define $s:red (Tok "#c0103c" 's))
(define $s:blue (Tok "#1f4fff" 's))
(define $r:red (Tok "#c0103c" 'r))
(define $r:blue (Tok "#1f4fff" 'r))
(define $c->None (pt $c $None))
(define $c->Some (pt $c (Some $a)))
(define $a-in (&in $a $tau_A))
(define $state1 (&sep $s:blue $r:blue $c->None))
(define $state2 (&sep $s:red $r:blue (∃ $a (&sep $c->Some $a-in))))
(define $state3 (&sep $s:red $r:red (∃ $a (&sep $c->Some $a-in))))
(define $state4 (&sep $s:red $r:blue $c->None))
;the transition system of a channel
(define (n2s x) (number->string x))
(define (:label x y w . x*)
  `(foreignObject ((x ,(n2s (- x (/ w 2)))) (y ,(n2s (- y 15))) (width ,(n2s w)) (height "30"))
                  (div ((style "display: flex; align-items: center; justify-content: center; height: 100%; white-space: nowrap;"))
                       . ,x*)))
(define (:box x y w)
  `(rect ((x ,(n2s (- x (/ w 2)))) (y ,(n2s (- y 17))) (width ,(n2s w)) (height "34")
          (fill "none") (stroke "currentColor"))))
(define (:arc d)
  `(path ((d ,d) (fill "none") (stroke "currentColor") (stroke-width "1.2") (marker-end "url(#sts-chan-arrow)"))))
(define channel-sts
  `(svg ((width "400") (height "170") (viewBox "0 0 400 170"))
        (defs ()
              (marker ((id "sts-chan-arrow") (viewBox "0 0 10 10") (refX "9") (refY "5")
                       (markerWidth "8") (markerHeight "8") (orient "auto"))
                      (path ((d "M 1 1 L 9 5 L 1 9") (fill "none") (stroke "currentColor") (stroke-width "1.5")))))
        ,(:box 95 85 120)
        ,(:label 95 85 120 $c->None)
        ,(:box 295 85 140)
        ,(:label 295 85 140 $c->Some)
        ,(:arc "M 295 68 C 250 30 140 30 95 66")
        ,(:arc "M 95 102 C 140 140 250 140 295 104")
        ,(:label 195 24 120 "接收者")
        ,(:label 195 146 120 "发送者")))
(define sts_p10
  (list
   (H2. "并发" #:id "sec-10")
   (P "到目前为止, 我们所考虑过的所有程序和语言都是" (Em "顺序的")
      ": 始终只有单独一个执行线程. 现在我们将开发对" (Em "并发") "语言和程序进行推理的技术. 在我们深入并发语言 (见"
      (Ref "sec-10.1") "), 针对并发程序的程序逻辑 (见" (Ref "sec-10.2") "), 以及针对并发语言的逻辑关系 (见"
      (Ref "sec-10.3") ") 的细节之前, 我们先从一个具体的例子开始:")
   (P (RI "并发递增") "考虑以下的代码片段, 其" (Em "并发地") "递增一个计数器:"
      (MB (&:= $e_count (Let $r (NewP $0:n) (@ (&par (Call $inc $r) (Call $inc $r))))))
      "其中" (&:= (Call $inc $r) (Store $r (&+ (Deref $r) $1))) ". 表达式" $e_count "创建一个新的引用" $r
      ", 然后" (Em "并行地") "将" $r "的值递增两次. 这里并行地执行两个表达式" $e_1 "和" $e_2 " (即" (&par $e_1 $e_2)
      ") 的意思是, " $e_1 "和" $e_2 "的执行以任意的顺序交错. 例如, 执行可以这样进行: 首先左侧读取" $r " (当前为" $0
      "), 然后右侧读取" $r " (仍然是" $0 "), 然后右侧将" $r "设置为" $1 ", 而最后左侧 (又一次) 将" $r "设置为" $1
      ". 最终, 按照这样的交错, " $r "将存储值" $1 ", 而" (Em "不是") "人们可能希望的值" $2 ".")
   (P "并发程序以任意的交错执行, 这一事实使得对其进行推理出了名地困难, 因为不同的交错可能导致不同的结果. 例如, 执行"
      $e_count "之后的状态可能是" (pt $r $1:n) "也可能是" (pt $r $2:n)
      ", 这取决于我们执行左侧和右侧的顺序. 因为我们并不能预先知道在执行过程中将会选取哪种交错, 所以当我们对" $e_count
      "的行为进行推理时, 我们必须将" (Em "所有的交错") "都考虑在内. 对于一个像" $e_count
      "这么简单的例子, 这可能听起来容易, 但是如果我们设想在一个更大的程序中使用" $e_count ", 那么交错的数目可能很快就会失去控制.")
   (P "在本章中, 我们将基于分离逻辑开发针对并发程序的模块化推理原理. 我们将看到我们如何能够对" $e_count
      "的交错进行推理, 如何模块化地复合并发程序, 以及我们如何能够回到更加顺序化的推理, 例如通过在引用" $r "周围使用锁.")
   (P (RI "关于数据竞争的说明") "对于熟悉用C和Java之类的语言进行并发编程的读者而言, 表达式" $e_count "看起来可能错得离谱: "
      (Em "它有数据竞争") ". 通常来说, 如果两个线程可以访问同一个位置" $ell ", 且其中至少有一个正在写入" $ell ", 人们就称之为"
      (Em "数据竞争") ". 在C和Java之类的语言中, 数据竞争意味着程序的行为变得有些不可预测, 而对于C来说, 甚至是未定义的. 下面我们将使用一种"
      (Em "顺序一致的内存模型") ", 它不禁止数据竞争, 因为要实现锁和信道之类的高层次原语, 就需要数据竞争. 在C和Java之类的语言中, 相应的构造称为"
      (Em "原子变量 (atomics)") ", 其使用方式可以与我们语言中的引用相同. 这些语言中的普通引用, 也就是所谓的" (Em "非原子变量 (non-atomics)")
      ", 为了简单起见, 并没有在我们的语言中建模 (类似地, 我们也没有对弱内存建模).")
   (H3. "一个并发语言" #:id "sec-10.1")
   (P "我们以两个新的构造来扩展我们语言的项:"
      (MB (Gram (list "项" $e (Alt $..c $CASe (Fork $e)))
                (list "求值上下文" $K (Alt $..c (CAS $e_1 $e_2 $K) (CAS $e_1 $K $v_3) (CAS $K $v_2 $v_3)))))
      "操作" $CASe "是一个" (Q "比较并设置 (compare-and-set)") "操作. 它将" $e_1 ", " $e_2 "和" $e_3 "求值为一个位置" $ell
      ", 一个值" $v ", 以及一个值" $w ". 然后, 如果位置" $ell "处的值当前是" $v ", 那么它就将该值替换为值" $w
      ". 比较并设置操作是一个同步原语, 我们可以用它在线程之间通信. 我们会在下文回到它如何支持同步这一问题上来.")
   (P "操作" (Fork $e) "派生出一个执行" $e "的新线程, 并立即返回. 例如, 在执行" (Seq (Fork $e_1) $e_2) "之后, 表达式"
      $e_1 "和" $e_2 "是并行执行的. 派生操作类似于例如类C语言中的" (Sf "spawn") ". 我们将在下文看到如何从派生原语推导出并行联结词"
      (&par $e_1 $e_2) ".")
   (P (RI "操作语义") "为了处理并发, 我们以若干条新的规则和一种新的归约来扩展操作语义:"
      (Rules
       (Rule #f (&= (app $h $ell) $v) (Cmp $v)
             (&~>b (tu0 (CAS $ell $v $w) $h) (tu0 $true:k (Upd $h $ell $w))))
       (Rule #f (&!= (app $h $ell) $v) (Cmp $v)
             (&~>b (tu0 (CAS $ell $v $w) $h) (tu0 $false:k $h)))
       (Rule #f (&~>b $eh (tu0 $e^ $h^)) (&~> (tu0 (Plug $K $e) $h) (tu0 (Plug $K $e^) $h^ (bra0 $))))
       (&~> (tu0 (Plug $K (Fork $e)) $h) (tu0 (Plug $K $unit) $h (Lst $e)))
       (Rule #f (&~> $eh (tu0 $e^ $h^ $T_f))
             (&~>t (tu0 (&++ $T_l (Lst $e) $T_r) $h) (tu0 (&++ $T_l (Lst $e^) $T_r $T_f) $h^)))))
   (P "我们以两条针对比较并设置的规则来扩展基本归约" (&~>b $eh (tu0 $e^ $h^)) " {译注: 原文此处将右侧写作" (tu0 $e $h^)
      ", 应为笔误.}: 如果堆中的值与" $v "相等, 那么我们就替换它, 否则堆保持不变. 比较并设置操作返回一个布尔, 指示其是否成功. 我们想要用比较并设置来比较的值必须是"
      (Em "可比较的") ", 即它们是整数, 布尔, 位置, 单位值, 或者简单的option.")
   (P "此外, 我们扩展上下文归约" $~> ". 之前, 我们只是在一个任意的求值上下文中执行基本归约. 现在, 额外地, 用" (Fork $e)
      "派生出新的线程成为可能. 为了跟踪所派生出的线程, 上下文语义" (&~> $eh (tu0 $e^ $h^ $T)) "走到一个" (Em "三元组")
      ", 其第三个分量是新派生的线程的列表.")
   (P "最后, " (Em "线程池归约") (&~>t (tu0 $T $h) (tu0 $T^ $h^)) "使用上下文语义来归约线程池中的一个任意的表达式. 因此, 线程池归约允许线程之间的"
      (Em "任意交错") ", 因为它并不规定线程执行的顺序.")
   (P (RI "同步与通信") "从习惯于用并发语言编程的人的视角来看, 上述对于我们的顺序语言的扩展可能看起来有点奇怪: 看上去没有" (Em "共享数据")
      "的内建方式 (例如通过锁或信道). 原来, 我们不需要包括这些 (更加用户友好的) 通信原语, 因为我们可以从低层次的"
      (Q "比较并设置") "操作" $CASe "推导出它们. 为了说明这一点, 让我们实现一个" (Q "自旋锁") ":"
      (MB (Defs
           (list (Call $mklock) $:= (app $ref:k $false:k))
           (list (Call $lock $l) $:= (If (CAS $l $false:k $true:k) $unit (Call $lock $l)))
           (list (Call $unlock $l) $:= (Store $l $false:k))))
      "我们可以用" $mklock "创建一个自旋锁, 用" $lock "获取一个锁, 并用" $unlock "再次释放它. 在内部, 锁只是表示为一个到布尔的引用, 使得当有人持有锁时, 该引用为"
      $true:k ", 而当锁可用时为" $false:k ". 为了获取锁, 我们在位置" $ell "上" (Q "自旋") ", 直到它变为" $false:k
      ", 也就是直到锁被释放. 为了释放锁, 我们只需将位置" $ell "设置为" $false:k ".")
   (P "为了让锁的实现是正确的, 我们需要知道两个线程不可能同时获取锁. 这就是我们的同步原语" $CASe "的用武之地: 它检查存储在" $ell "处的值当前是否为"
      $false:k ", 并在同一条指令中将其设置为" $true:k ", 于是其他获取锁的尝试将不会成功. 如果" $CASe
      "不是单独一条指令 (即如果它需要多于一步来执行), 那么我们最终就可能陷入与表达式" $e_count
      "类似的情形, 其中两个线程首先读取, 然后写入一个新的值, 而它们之间没有协调 (或者说同步).")
   (P "通过走低层次的路线, 即包括像比较并设置这样的原语, 而非像锁这样的高层次原语, 我们的工作更接近于现代处理器所提供的指令. 这也意味着我们可以"
      (Em "验证") "自旋锁或者排号锁 (ticket lock) 的实现. 事实上, 存在一整个致力于 (出于性能的原因) 直接使用低层次同步原语来实现数据结构 "
      "(不仅仅是锁) 的领域, 其称为" (Em "细粒度并发") ". 通过直接使用" (Q "比较并设置")
      " (或者类似的原语), 我们保留了验证细粒度并发数据结构的选择, 而与此同时, 也没有放弃使用高层次同步原语的选择 (因为我们可以推导出它们).")
   (P "在自旋锁的实现中, 我们使用了一种形式的" (Q (Em "消息传递"))
      "来通信: 一个线程等待另一个线程以更新状态的形式向其发送一个信号. 我们可以使用相同的模式来实现并行联结词" (&par $e_1 $e_2) ":"
      (MB (Defs
           (list (&par $e_1 $e_2) $:=
                 (Let $r (NewP $false:k)
                      (Seq (Fork (Seq $e_2 (Store $r $true:k))) $e_1 (Call $await $r))))
           (list (Call $await $x) $:= (If (Deref $x) $unit (Call $await $x)))))
      "我们创建一个引用" $r ", 并将" $e_2 "作为一个新线程派生出去. 然后, 我们使用" $r "来发出新线程已经结束的信号, 并 (在执行" $e_1
      "之后) 在原来的线程中等待这个信号. 以这种方式, 我们可以确信, 在第一个线程执行结束时, " $e_2 "的执行也已经完成了.")
   ((Exercise* #:id "ex-131")
    "共享内存和加锁这种范式的一种替代是通过所谓的" (Em "信道") "进行消息传递:"
    (MB (&:= (app $CHAN $A)
             (∃ $alpha (SetE (&: $chan $1->a) (&: $send (&-> $A $alpha $One)) (&: $receive (&-> $alpha $A))))))
    "可以用操作" $chan "来创建一个信道. 可以通过方法" $send "和" $receive "在信道上交换一个类型为" $A "的值. " $send "和" $receive
    "都会等待直到另一方 (即另一个线程) 准备就绪, 然后以一次" (Q "握手") "来传送该值."
    (P "在本练习中, 你的任务是实现信道. 确保如果两个线程试图同时接收一个值, 但是只有一个线程准备好发送, "
       "那么只有一个线程将会接收到该值, 而另一个会等待另一个发送者到来. 类似地, 确保如果两个线程试图同时发送一个值, "
       "但是只有一个线程准备好接收, 那么只有一个线程将会发送该值, 而另一个会等待另一个接收者到来."))
   (H3. "一个并发分离逻辑" #:id "sec-10.2")
   (P "那么, 既然我们的语言中有了并发, 我们如何能够证明关于并发程序的任何东西呢? 原来, 分离逻辑尤其适合用来对并发程序进行推理, "
      "因为对于哪些数据是" (Em "共享的") " (使用不变量) 以及哪些数据是" (Em "独占拥有的")
      " (使用普通的指向断言), 我们已经有了内建的, 细粒度的控制. 为了对并发程序进行推理, 我们以针对新原语的以下规则来扩展我们的逻辑:"
      (Rules
       (Rule "SucCAS" (Cmp $v_1)
             (Vd (&sep (pte $v_1) (Later (@ (&wand (pte $v_2) (app $Q $true:k)))))
                 (Wp (CAS $ell $v_1 $v_2) $v $Qv)))
       (Rule "FailCAS" (&!= $v_1 $v_3) (Cmp $v_1)
             (Vd (&sep (pte $v_3) (Later (@ (&wand (pte $v_3) (app $Q $false:k)))))
                 (Wp (CAS $ell $v_1 $v_2) $v $Qv)))
       (Rule "Fork" (Vd (&sep (Wp $e $blank $True) (Later (: $Q $unit))) (Wp (Fork $e) $v $Qv)))))
   (P (RI "Rocq机械化") "在Rocq中, 原语" $CAS "是从更一般的表达式" $CmpXchg
      "推导出来的, 后者不仅返回比较的结果, 也返回当前的值 (以该值与一个布尔的序对的形式). 我们将总是以CAS的形式使用它: "
      (&:= $CASe (app $pi_2 (appl $CmpXchg $e_1 $e_2 $e_3))) ". 操纵它的策略是" (Code "wp_cmpxchg") ", "
      (Code "wp_cmpxchg_suc") "和" (Code "wp_cmpxchg_fail") ".")
   (P (RI "不变量") "就是这样了" -- "好吧, " (Em "差不多")
      ". 为了支持并发, 我们的逻辑中还有一块需要改变. {原注: 当然, 在该逻辑的模型中, 改变的不仅仅是一条规则. 但是就我们到目前为止所讨论过的规则而言, "
      "只有一条规则需要改变以支持并发.} 在并发的背景下, 不变量打开规则" (RN "InvOpen")
      "不再是可靠的. 在存在其他线程的情况下, 我们不能再假定最弱前条件" (Wp $e $v $Qv) "中的表达式" $e "不受中断地从" $e "执行到一个值" $v
      ", 因此, 我们不能再在整个执行过程中保持不变量打开. 其他线程可能在" $e
      "执行过程中的任意时刻执行. 因而, 我们必须确保它们不能观察到违反不变量的不一致状态. 为了保持可靠, 我们将不变量打开规则修改如下:"
      (Rules
       (Rule "InvOpen"
             (Vd (&sep $P (Later $R)) (WpE $E-N $e $v (&sep (Later $R) $Qv)))
             (&sube $N:ns $E:mask)
             (: $e (Mtext "&nbsp;原子"))
             (Vd (&sep $P (Inv $R $N:ns)) (WpE $E:mask $e $v $Qv))))
      "{译注: 与之前的规则相比, 新增的是前提" (Q (Span $e "原子")) ", 原文将其标为蓝色.} 我们只允许围绕" (Em "原子的") "表达式" $e
      "打开不变量. 一个表达式" $e "是原子的, 如果它以单独一步执行到一个值. 例如, 表达式" (CAS $ell $v $w) ", " (Store $ell $v) "和"
      (Deref $ell) "都是原子的. 因为根据定义, 原子表达式不能被中断 (因为它们是单独的, 原子的一步), 所以我们可以围绕它们打开不变量, 如果需要的话, "
      "可以暂时破坏不变量, 而随后立即将其恢复.")
   (P (RI "例子: 抛硬币") "现在让我们看看我们的新逻辑的实际应用. 作为我们的第一个例子, 我们考虑" (Em "抛硬币")
      " {原注: 注意, 这不是一种密码学上安全的随机数采样技术.}:"
      (MB (&= (Call $flip) (Let $r (NewP $0:n) $forkr)) ".")
      "在抛硬币中, 我们分配一个最初存储" $0 "的引用" $r ". 然后, 我们派生出一个新线程, 其" (Em "最终") "会将" $1 "写入" $r
      ". 随后, 我们对" $r "解引用, 这导致两种可能的结果: 如果派生出的线程已经执行了, 那么结果将是" $1 ", 否则结果将是" $0 ".")
   ((Lemma* #:id "e-116")
    (MB (Ht $True (Call $flip) $v $v01) "."))
   ((proof)
    (Outline
     (G "上下文:" "目标:")
     (G- "" (Wp (Call $flip) $v $v01))
     (G- (pt $r $0:n) $forkr)
     (N "我们分配不变量:")
     (G- $Inv01 $forkr)
     (N "使用" (RN "WpBind") "和" (RN "Fork") ".")
     (G $Inv01 (&sep (Wp (Store $r $1:n) $blank $True) (Wp (Deref $r) $v $v01)))
     (Sub "第一个目标"
          (G- $Inv01 (Wp (Store $r $1:n) $blank $True))
          (N "使用" (RN "InvOpen") " (以及永恒性).")
          (G $r01 (WpE $T-N (Store $r $1:n) $blank $r01))
          (N "由" (RN "Store") "平凡地得出."))
     (Sub "第二个目标"
          (G- $Inv01 (Wp (Deref $r) $v $v01))
          (N "使用" (RN "InvOpen") " (以及永恒性).")
          (G $r01 (WpE $T-N (Deref $r) $v (&sep (@ $v01) (@ $r01))))
          (N "由" (RN "Load") "平凡地得出."))))
   (P (RI "例子: 锁") "对于我们的下一个例子, 我们回到自旋锁的例子:"
      (MB (Defs
           (list (Call $mklock) $:= (app $ref:k $false:k))
           (list (Call $lock $l) $:= (If (CAS $l $false:k $true:k) $unit (Call $lock $l)))
           (list (Call $unlock $l) $:= (Store $l $false:k))))
      "通常来说, 一个锁应当守护某份独占的数据 (例如一个到可变列表的引用), 这份数据在获取锁时" (Q "变得可用")
      " (即我们可以访问它), 而在释放锁时必须归还 (即我们不能再访问它).")
   (P "在Iris中, 我们将用谓词" $LP "来规约一个锁, 其意思是" $ell "是一个守护资源" $P
      " (一个Iris断言) 的锁. 对于锁的这一概念, 我们想要证明以下规约, 其见证了" $P "在" $lock "和" $unlock "之间的交换:"
      (Rules
       (Ht $P (Call $mklock) $v (∃ $ell (&sep (&= $v $ell) $LP)))
       (Lem-spec)
       (Ht (&sep $LP $P) (Call $unlock $ell) $blank $True)))
   (P "人们可以将一个锁" $LP "想成是一个与程序代码绑定在一起的不变量" $P ". 我们用" $lock "打开它, 而随后我们用" $unlock
      "再次关闭它. 当锁是" (Q "打开") "的时候, 我们可以自由地使用 (并破坏) " $P ", 但是在我们想要再次" (Q "关闭")
      "它的时候, 我们必须归还 (并恢复) " $P ". 事实上, 这正是我们对" $LP "的定义:"
      (MB (&:= $LP (Inv (&disj (pte $true:k) (@ (&sep (pte $false:k) $P))) $N:ns)) ".")
      "给定" $LP "的定义, 锁操作的验证是直接的. 我们展示" $lock "的情况.")
   ((Lemma* #:id "e-117")
    (MB (Lem-spec) "."))
   ((proof)
    (Outline
     (G "上下文:" "目标:")
     (G- $LP $WL)
     (N "根据Löb归纳.")
     (G- (&sep $LP (Later $BWL)) $WL)
     (N "执行一步.")
     (G- (&sep $LP $BWL) (IfL $CASl))
     (N "通过在" $CAS "上绑定.")
     (G (&sep $LP $BWL) "")
     (G- "" (Wp $CASl $v (Wp (IfL $v) $blank $P)))
     (N "通过打开不变量.")
     (G (&sep (@ $lk1) $BWL) "")
     (G "" (Wp $CASl $v (&sep (@ (&disj (pte $true:k) (&sep (pte $false:k) $P))) (Wp (IfL $v) $blank $P))))
     (Sub (Span "情形" (pte $true:k) ".")
          (N "根据" (RN "FailCAS") ".")
          (G (&sep (pte $true:k) $BWL) "")
          (G- "" (&sep (@ $lk1) (Wp (IfL $false:k) $blank $P)))
          (G $BWL (Wp (IfL $false:k) $blank $P))
          (N "这是平凡的."))
     (Sub (Span "情形" (&sep (pte $false:k) (Later $P)) ".")
          (N "根据" (RN "SucCAS") ".")
          (G (&sep (pte $true:k) $P $BWL) "")
          (G- "" (&sep (@ $lk1) (Wp (IfL $true:k) $blank $P)))
          (G (&sep $P $BWL) (Wp (IfL $true:k) $blank $P))
          (N "这是平凡的."))))
   ((Exercise* #:id "ex-132")
    "为了简化锁的使用, 我们定义以下的句法糖:"
    (MB (&:= (With $l $e) (Seq (Call $lock $l) (split2 $let:k (&:= $x $e) $in:k (Call $unlock $l)) $x)) ".")
    "验证以下规约:"
    (MB (Vd (&sep (@ (&wand $P (Wp $e $v (&sep $P $Qv)))) $LP) (Wp (With $ell $e) $v $Qv)) "."))
   ((Exercise* #:id "ex-133")
    "在自旋锁的规约中, 如果" $P "不是独占的 (其通常会是独占的), 那么没有什么能够阻止我们释放锁两次. 我们可以通过引入一个独占的令牌"
    (&:= $Lg (Own (: (Sf "ex") $unit) $gamma)) "来强制锁只被释放一次:"
    (Rules
     (Ht $P (Call $mklock) $v (∃ $ell $gamma (&sep (&= $v $ell) $LgP)))
     (Ht $LgP $w:ll $blank (&sep $Lg $P))
     (Ht (&sep $LgP $Lg $P) (Call $unlock $ell) $blank $True))
    "定义" $LgP "并证明上述规则. 此外, 证明:"
    (MB (Ht (&sep $Lg $LgP) (Assert (&== (Deref $ell) $true:k)) $blank $True) ".")
    (B "提示:") " 对于本练习, 可以重用锁操作的规约, 所以你不必重复它们的证明.")
   ((Exercise* #:id "ex-134")
    "有了我们的锁, 我们就可以定义一个互斥锁 (mutex), 其给予对一个内存单元的互斥访问:"
    (MB (Defs
         (list (Call $mkmutex $x) $:= (tu0 (Call $mklock) (NewP $x)))
         (list (Call $acquire $m) $:=
               (Seq (Call $lock (app $pi_1 $m))
                    (tu0 (app $pi_2 $m) (Lam $blank (Call $unlock (app $pi_1 $m))))))))
    "这里的想法是, 获取一个互斥锁会交出一个到其所保护的内存的引用, 以及一个将其再次释放的抽象."
    (P "对于一个恰当定义的谓词" $mutex ", 证明以下规约:"
       (Rules
        (Ht (app $P $x) (Call $mkmutex $x) $m (Call $mutex $m $P))
        (Ht (Call $mutex $m $P) (Call $acquire $m) (tu0 $ell $r)
            (&sep (ptP) (Ht (ptP) (: $r $unit) $blank $True))))
       "其中" (&:= (ptP) (∃ $v (&sep (pte $v) (Ap $P $v)))) "."))
   ((Exercise* #:id "ex-135")
    "自旋锁的实现使用一种形式的信号来在多个线程之间共享" $P "的所有权. 类似的策略也适用于并行联结词" (&par $e_1 $e_2)
    ". 证明并行联结词" (&par $e_1 $e_2) "的以下规约:"
    (Rules
     (Rule "Parallel"
           (Vd (&sep (Wp $e_1 $blank $Q_1) (Wp $e_2 $blank $Q_2))
               (Wp (&par $e_1 $e_2) $blank (&sep $Q_1 $Q_2)))))
    (B "提示:") " 你需要一个带有" (Em "三个") "状态的不变量: 一个初始状态, 一个" $e_2
    "已经执行结束的状态, 以及一个主线程已经确认" $e_2 "终止的最终状态.")
   (P (RI "例子: 并行计数器") "现在让我们回到作为动机的例子" $e_count
      "的并行递增计数器. 我们将要讨论该例子的一个略加修改的版本, 其在最后返回" $r "的值, 并以一个锁来保护对" $r "的访问:"
      (MB (Defs
           (list $e_count^ $:=
                 (split2 $let:k (&= $r (NewP $0:n)) $in:k $let:k (&= $l (Call $mklock)) $in:k))
           (list $ $ (Ind 1 (Seq (@ (&par (Call $inc $l $r) (Call $inc $l $r))) (With $l (Deref $r)))))
           (list (Call $inc $l $r) $:= (With $l (Store $r (&+ (Deref $r) $1)))))))
   (P "在这个例子中, 我们可以第一次看到使用分离逻辑对并发程序进行推理的真正力量. 表达式" $e_count^
      "有无限多种交错, 它们的区别在于哪个线程在何时获取和释放锁" $l " (以及哪个线程先递增). 然而, 这些交错之间没有什么有趣的差异, 因此, 我们可以用单独一个规约来简洁地概括"
      $e_count^ "的行为:"
      (MB (Ht $True $e_count^ $v (&= $v $2:n)) ".")
      "该规约完全隐藏了" $e_count^ "的所有对于外部观察者" (Em "无关紧要") "的实现细节 (包括派生了一个新线程以及分配了引用的事实).")
   ((Lemma* #:id "e-118")
    (MB (Ht $True $e_count^ $v (&= $v $2:n)) "."))
   (sketch
    "对于锁" $l ", 我们使用以下资源:"
    (MB (&:= $P (∃ $n_1 (&: $n_2 $NN)
                   (&sep (pt $r (Num (&+ $n_1 $n_2))) (GVar $1 $half $n_1) (GVar $2 $half $n_2)))) ".")
    "这里, 幽灵变量" (GVar $i $q $n_i) " (来自资源代数" (tu0 (tu0 (: $lp0 (&cm $0 $1) $rb0) $+) (app (It "Ag") $NN))
    ") 表示每个线程" $i "对" $r "的值的贡献. 对于每个线程" $i ", 我们让幽灵变量的一半由锁守护 (即" (GVar $i $half $n_i)
    "), 而将另一半给予线程" $i "."
    (P "在汇合两个线程之后, 我们拥有" (GVar $1 $half $1) "和" (GVar $2 $half $1) ", 因此可以证明" (Deref $r) "的结果将是" $2:n "."))
   ((Exercise* #:id "ex-136")
    "通过以严格的细节扩展证明概要来证明" (Ht $True $e_count^ $v (&= $v $2:n)) ".")
   (H3. "一个并发逻辑关系" #:id "sec-10.3")
   (P "将我们来自" (Ref "sec-7") "的逻辑关系更新到并发, 最值得注意的事情在于没有什么值得注意的. 类型解释" (VVd $A) ", " (EEd $A) "和"
      (GGd $A) "的定义完全保持不变" -- "当然, 除了我们使用并发的最弱前条件这一事实以外. 而且, 我们可以毫无困难地重新证明语义可靠性定理:")
   ((Theorem* #:id "e-119")
    (B "[语义可靠性] ") "如果" (DGTy Δ Γ $e $A) ", 那么" (DTys Δ Γ $e $A) ".")
   ((proof)
    "在针对引用的情况中, 我们只能对于" (Em "原子") "表达式打开不变量, 但是我们的类型系统中的表达式是原子的, 所以证明可以原封不动地沿用. "
    "我们将针对我们的并发原语的新情况留作练习 (见" (Ref "ex-137") ").")
   ((Exercise* #:id "ex-137")
    "证明针对新联结词的以下相容性引理:"
    (Rules
     (Rule #f (DTys Δ Γ $e $One) (DTys Δ Γ (Fork $e) $One))
     (Rule #f (DTys Δ Γ $e_1 (RefT $A)) (DTys Δ Γ $e_2 $A) (DTys Δ Γ $e_3 $A) (Cmp $A)
           (DTys Δ Γ $CASe $bool)))
    "注意在针对" $CAS "的定型规则中, 我们需要确保类型为" $A
    "的值是可比较的, 以确保比较并设置不会卡住. 可比较的类型是整数, 布尔, 单位类型, (到任意类型的) 引用, 以及简单类型的和.")
   (P "比逻辑关系的变化更有趣的是其对于我们的语义定型证明的影响. 并非我们到目前为止所讨论过的每个数据类型在并发存在的情况下都是语义上良类型的. "
      "原因在于, 对于一些语义安全性证明 (例如针对Symbol ADT的), 我们依赖于在" (Em "多步计算")
      "中保持不变量打开. 既然在并发存在的情况下, 我们只能在单独一步中保持不变量打开, 那么这些证明就失效了. 而这是有充分理由的: 如果我们想想例如Symbol ADT, 那么函数"
      (Sf "mkSym") "的并发执行可能导致创建低于计数器值的符号. (我们将想出一个具体的例子留作思考练习.)")
   (P "幸运的是, 即便在并发的背景下, 我们也可以恢复我们的数据结构的证明, 并验证一些有趣的新数据结构. 这里的一个核心方面在于, 如果我们愿意, 我们可以通过使用锁回到顺序推理. "
      "也就是说, 如果一个数据结构恰当地加了锁, 那么在获取锁之后, 我们就是" (Em "临界区之中")
      "唯一的线程, 因此可以依靠顺序推理. 所以, 现在让我们转向我们在并发存在的情况下可以验证的数据结构的有趣例子.")
   (P (RI "例子: 加锁的数据结构") "我们从一个简单的, 加锁的数据结构开始: " (Em "一个冗余计数器")
      ". 在一个冗余计数器中, 我们有两个引用, 它们都存储计数器的值:"
      (MB (Defs
           (list $COUNTER $:=
                 (∃ $alpha (SetE (&: $counter $1->a) (&: $get (&-> $alpha $int)) (&: $inc (&-> $alpha $One)))))
           (list $Counter $:=
                 (: $pack:k
                    (curb
                     (Defs
                      (list (Call $counter) $:= (: (tu0 (NewP $0:n) (NewP $0:n) (Call $mklock)) (Mo ",")))
                      (list (apply Call $get $c123) $:=
                            (With $l (Seq (Assert (&== (Deref $c_1) (Deref $c_2))) (Deref $c_1))))
                      (list (apply Call $inc $c123) $:=
                            (With $l (Seq (Store $c_1 (&+ (Deref $c_2) $1)) (Store $c_2 (Deref $c_1))))))))))))
   ((Lemma* #:id "e-120")
    (MB (DTys $empty $empty $Counter $COUNTER) "."))
   (sketch
    "我们分配两个计数器引用, 并将它们以如下形式存储在锁中:"
    (MB (&:= $P (∃ (&: $n $NN) (&sep (pt $c_1 $n:n) (pt $c_2 $n:n)))) ".")
    "使用锁的规约, 剩下的部分是直接的.")
   ((Exercise* #:id "ex-138")
    "修改Symbol ADT, 使其在操作周围使用锁. 证明有了锁, 它再次是语义上良类型的.")
   (P (RI "例子: 信道") "对于我们的下一个例子, 我们再次来看信道" -- "这次带有一个实现和一个类型系统:"
      (MB (Defs
           (list (app $CHAN $A) $:=
                 (∃ $alpha (SetE (&: $chan $1->a) (&: $send (&-> (&c* $A $alpha) $One)) (&: $receive (&-> $alpha $A)))))
           (list $Chan $:=
                 (: $pack:k (SetE (&= $chan $chan) (&= $send $send) (&= $receive $receive))))))
      "其中信道上的操作如下:"
      (MB (Defs
           (list (Call $chan) $:= (tu0 (Call $mklock) (Call $mklock) (NewP $None)))
           (list (Call $send (tu0 $s $r $c) $a) $:=
                 (: (app $with:s $s)
                    (curb (Lines
                           (: (Assert (&= (Deref $c) $None)) $sc)
                           (: (Store $c (Some $a)) $sc)
                           (: $await:s (cur0 (&= (Deref $c) $None)))))))
           (list (Call $receive $s $r $c) $:=
                 (: (app $with:s $r)
                    (curb (Lines
                           (: $await:s (cur0 (&!= (Deref $c) $None)) $sc)
                           (split2 $let:k (&= $a (Call $unwrap (Deref $c))) $in:k)
                           (: (Store $c $None) $sc)
                           $a))))
           (list (Call $unwrap $o) $:=
                 (split2 $match:k $o $with:k $None $=> (Assert $false:k) $\| (Some $k) $=> $k $end:k))
           (list (: $await:s (cur0 $e)) $:= (Call $await (Lam $blank $e)))
           (list (Call $await $f) $:= (If (: $f $unit) $unit (Call $await $f))))))
   (P "一个信道由两个锁" $s "和" $r "以及一个引用" $c "构成: 锁" $s "是给发送者用的, 锁" $r "是给接收者用的, 而引用" $c
      "是用来交换值的. 发送者将获取发送者锁, 在信道上发送值 (通过写入" $c "), 然后等待一个接收者将其从信道中取出, 然后才返回. 接收者将获取接收者锁, 等待一个值出现在信道上 (通过读取"
      $c "), 然后将其从信道中取出 (向发送者发出交换已经结束的信号), 并返回该值.")
   ((Lemma* #:id "e-121")
    (MB (DTys $empty $empty $Chan $CHAN) "."))
   (P "与往常一样, 我们的目标是证明我们的信道实现是语义上良类型的 (在" (Ref "e-121")
      "中). 该证明有些复杂, 但是不需要任何新的机制. 下面我们将勾勒该证明的高层次想法, 而将完成证明留作练习 (见" (Ref "ex-139")
      "). 让我们从收集一些关于信道实现的观察及其对于我们的证明的后果开始:"
      (Abc
       (Li "发送者和接收者使用" (Em "不同的锁")
           ", 但却作用于相同的底层数据. 因此, 一个发送者可以排除其他发送者并发地对信道数据进行操作, 但是它不会" -- "而且也不应该" --
           "排除一个并发的接收者对数据进行操作. 事实上, 排除接收者会是完全错误的, 因为没有相应的接收者, 发送者就无法取得" (Em "进展") "."
           (P "因此, 我们既不能将" $c "的所有权存储在发送者锁中, 也不能存储在接收者锁中" -- "另一方总是需要访问" $c
              ", 即便没有同时持有两个锁. 因此, 我们将建立一个" (Em "额外的不变量") "来控制" $c "的所有权 (尽管有着可以用来共享所有权的锁"
              $r "和" $s ")."))
       (Li "引用" $c "有两个用途: 首先, 它将数据从发送线程传送到接收线程. 其次, 它起到" (Em "双向信号") "的作用: 发送者使用引用" $c
           "来向接收者发出有一个新值的信号 (接收者正在急切地等待它), 而接收者使用引用" $c
           "来向发送者发出其已经接收到了新值的信号 (发送者正在急切地等待它). 至关重要的是, 在任意给定的时刻谁可以改变" $c
           "有着清晰的次序, 以确保发送者和接收者不会互相妨碍."
           (P "实现从发送者到接收者的单纯的数据交换是简单的: 我们建立一个包含" $c "的所有权的不变量, 使得" $c "要么是" $None
              ", 要么是使得" $a "在语义上具有类型" $A " (下文写作" $a-in ") 的" (Some $a) ". 困难的地方在于两个状态之间的迁移. 例如, 考虑从接收者的视角来看" $c
              "的值如何变化: 最初, " $c "可能存储着" $None ", 而接收者开始自旋. 最终, " $c "将变为" (Some $a)
              ", 而接收者退出循环. 但是, 现在接收者再次读取" $c ", 并期望它" (Em "没有改变") ", 即它必须仍然指向" (Some $a) -- "其间不可能有其他线程进行过干涉. 最后, 接收者通过将"
              $c "更新为" $None "来" (Em "改变") $c ", 这意味着" $c "不会总是保持为" (Some $a)
              ", 而这排除了像一次性例子那样的单调性论证."))))
   (P "最终, 我们想要强制以下的迁移系统:"
      (Center channel-sts)
      "其中只有发送者可以从" $None "走到" (Some $a) ", 而只有接收者可以从" (Some $a) "走到" $None ". 此外, 发送者总是在状态" $c->None
      "中开始和结束, 而接收者可以在两个状态中的任何一个中开始 (和结束).")
   (P "为了编码这个对可能的迁移带有限制的状态迁移系统, 我们使用幽灵状态. 具体来说, 我们使用四个令牌" $s:red ", " $s:blue ", " $r:red "和" $r:blue
      " {译注: 即红色和蓝色的" $s "令牌, 以及红色和蓝色的" $r "令牌, 它们仅以颜色区分.}, 其中每个都是代数" (app (It "Ex") $One)
      "的一个单独的实例. 每个令牌都是独占的 (其意思是, 例如, " (Vd (&sep $s:red $s:red) $False)
      "), 而我们可以轻易地在我们的证明中分配它们. 我们将这些令牌分配如下:"
      (MB (Defs
           (list $P_s $:= $s:red)
           (list $P_r $:= $r:red)
           (list (_ $I $c) $:= (@ $state1))
           (list $ $disj (@ $state2))
           (list $ $disj (@ $state3))
           (list $ $disj (@ $state4)))))
   (P "命题" $P_s "是由发送者锁守护的资源" -- "发送者令牌" $s:red ". 命题" $P_r "是由接收者锁守护的资源" -- "接收者令牌" $r:red
      ". 不变量" (_ $I $c) "是我们在证明中分配的不变量. 它有四个单独的状态和五个迁移:"
      (Ol
       (Li "最初, 我们处于第一个状态" $state1 ", 其中接收者令牌" $r:blue ", 发送者令牌" $s:blue ", 以及" $c "的所有权 (其最初指向" $None
           ") 都存储在不变量中.")
       (Li "从初始状态出发, 发送者可以使用其 (由锁守护的) 令牌" $s:red "来迁移到第二个状态: " $state2
           ". 注意这个迁移对于接收者是不可能的, 因为它并不拥有令牌" $s:red ", 而这是迁移到" (Some $a) "状态所需要的. 事实上, 当发送者拥有" $s:red
           "时, " $c "的值必然总是" $None ", 因为初始状态是唯一相容的状态.")
       (Li "在引用已经由发送者更新之后 {译注: 原文此处写作the source, 应指发送者 (sender).}, 接收者可以迁移到下一个状态: " $state3
           ". 这个迁移对于发送者是不可能的, 因为它没有这个迁移所需要的令牌" $r:red ". 此外, 通过采取这个迁移, 接收者可以确保, 在其再次关闭不变量时, 没有人会从" (Some $a)
           "移动到" $None -- "在" $r:red "被" $r:blue "替换之前, 发送者无法进行任何状态迁移.")
       (Li "随后, 当接收者将" $c "的值设置为" $None "时, 我们迁移到第四个状态: " $state4 ", 而在这个过程中, 我们用" $r:blue "换取" $r:red
           ". 因为接收者取出了" $r:red ", 所以它可以成功地关闭其自己的锁.")
       (Li "最后, 发送者再次被启用, 而在等待" $None "出现在" $c "中之后, 它可以再次将不变量中的" $s:red "替换为" $s:blue ", 从而回到初始状态" $state1
           ". 通过取出" $s:red ", 发送者得回了其自己的锁所需要的令牌.")))
   ((Exercise* #:id "ex-139") "证明" (Ref "e-121") ".")
   (H2 "参考文献")
   (Bib
    (list "A. Ahmed. " (I "Semantics of types for mutable state") ". PhD thesis, Princeton University, 2004.")
    (list "A. W. Appel and D. A. McAllester. An indexed model of recursive types for foundational proof-carrying code. "
          (I "TOPLAS") ", 2001.")
    (list "H. P. Barendregt. " (I "The Lambda Calculus: Its Syntax and Semantics")
          ". North-Holland, 2nd revised edition, 1984.")
    (list "D. Frumin, R. Krebbers, and L. Birkedal. Reloc: A mechanised relational logic for fine-grained concurrency. In "
          (I "LICS") ", 2018.")
    (list "C. A. R. Hoare. An axiomatic basis for computer programming. " (I "CACM") ", 1969.")
    (list "R. Jung, R. Krebbers, J. Jourdan, A. Bizjak, L. Birkedal, and D. Dreyer. "
          "Iris from the ground up: A modular foundation for higher-order concurrent separation logic. " (I "JFP") ", 2018.")
    (list "R. Krebbers, A. Timany, and L. Birkedal. Interactive proofs in higher-order concurrent separation logic. In "
          (I "POPL") ", 2017.")
    (list "P. J. Landin. The Mechanical Evaluation of Expressions. " (I "The Computer Journal") ", 1964.")
    (list "J. C. Reynolds. Types, abstraction and parametric polymorphism. In " (I "IFIP") ", 1983.")
    (list "J. C. Reynolds. Separation logic: A logic for shared mutable data structures. In " (I "LICS") ", 2002.")
    (list "S. Schäfer, T. Tebbi, and G. Smolka. Autosubst: Reasoning with de Bruijn terms and parallel substitutions. In "
          (I "Interactive Theorem Proving") ", 2015.")
    (list "A. Turon, D. Dreyer, and L. Birkedal. Unifying refinement and hoare-style reasoning in a logic for higher-order concurrency. In "
          (I "ICFP") ", 2013.")
    (list "P. Wadler. Theorems for free! In " (I "FPCA") ", 1989."))))
