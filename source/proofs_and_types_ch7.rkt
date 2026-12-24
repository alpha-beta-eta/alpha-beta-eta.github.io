#lang racket
(provide proofs_and_types_ch7)
(require SMathML "proofs_and_types_defs.rkt")
(define (CR n) (Span "(" (B (format "CR ~a" n)) ")"))
(define (&nu t) (app $nu t))
(define $ell (Mi "&ell;"))
(define (&ell t) (app $ell t))
(define (R u v t) (Ap Int:Elim u v t))
(define (@R u v t) (@ (R u v t)))
(define (D u v t) (Ap Bool:Elim u v t))
(define (It: u v t) (Ap Int:It u v t))
(define (S t) (Ap Int:Succ t))
(define (@S t) (@ (S t)))
(define $neg:fun (Sf "neg"))
(define $disj:fun (Sf "disj"))
(define $conj:fun (Sf "conj"))
(define $null:fun (Sf "null"))
(define $pred:fun (Sf "pred"))
(define $it:fun (Sf "it"))
(define (&it f) (app $it:fun f))
(define (&pred t) (app $pred:fun t))
(define (num n) (OverBar n))
(define (z: T) (^ $z T))
(define (z^: T) (^ $z (: $prime T)))
(define (t: x y) (: $t (bra0 (&cm x y))))
(define $Int->Int (&-> Type:Int Type:Int))
(define $=:def (Mover $= $def))
(define $add (@LAM (z: Type:Int) (LAM (z^: Type:Int) (S $z))))
(define proofs_and_types_ch7
  (list
   (Chap "7" "Gödel的系统" $sysT)
   (P "我们已经研究过的那个极其初级的类型系统几乎没有什么表达力. 例如, 我们能够用它来表示整数或者布尔值吗? "
      "如果能的话, 我们能够表示足够多的定义在它们之上的函数吗? 答案显然是" (Em "不能") ".")
   (P "为了获得更强的表达力, 我们无可避免地被引向对于其他模式的考虑: 新的类型, 或者新的项, 往往是两者一起. "
      "所以, 诸如Gödel的系统之类的系统的出现是相当自然的, 我们将会简要地看一看它. 话虽如此, 我们碰上了一个双重的困难:"
      (Ul (Li "从逻辑的角度来看, 像" $sysT "这样的系统是一种倒退: 新的模式并不对应于某个扩展了的逻辑系统中的证明. "
              "特别地, 这使得研究它们变得困难.")
          (Li "通过提出对于表达力的改进, 这些系统暗示了进一步改进的可能性. 例如, 众所周知, " (Code "PASCAL")
              "语言没有内置列表的类型! 所以, 我们被引向无穷无尽的改进, 以便除了布尔值之外还能够考虑整数, 列表, 树, 等等. "
              "当然, 所有这些都是以损害概念上的简单性和模块性为代价的.")))
   (P "系统" $sysF "以一种非常令人满意的方式解决了这些问题, 因为我们将会看到, 添加一个新的逻辑模式就使得我们能够处理"
      "常见的数据类型. 但是首先, 让我们专注于系统" $sysT ", 它已经具有相当可观的表达力.")
   (Sec "7.1" "演算")
   (Ssec "7.1.1" "类型")
   (P "在第" (SecRef "3") "章中, 我们允许给定额外的常量类型; 现在我们将指定两个这样的类型, 即" Type:Int
      " (整数) 和" Type:Bool " (布尔值).")
   (Ssec "7.1.2" "项")
   (P "除了通常的五种模式之外, 还有针对特定常量" Type:Int "和" Type:Bool "的模式. 我们保留了" (Em "引入/消去")
      "的术语, 因为这些模式之后将会出现在" $sysF "之中:"
      (Ol (Li Type:Int (Em "引入") ":"
              (Ul (Li Int:Zero "是一个类型" Type:Int "的常量;")
                  (Li "如果" $t "具有类型" Type:Int ", 那么" (S $t) "具有类型" Type:Int ".")))
          (Li Type:Int (Em "消去") ": 如果" $u ", " $v ", " $t "分别具有类型" $U ", "
              (&-> $U (@-> Type:Int $U)) "和" Type:Int ", 那么" (R $u $v $t) "具有类型" $U ".")
          (Li Type:Bool (Em "引入") ": " Bool:T "和" Bool:F "是类型" Type:Bool "的常量.")
          (Li Type:Bool (Em "消去") ": 如果" $u ", " $v ", " $t "分别具有类型" $U ", " $U "和" Type:Bool
              ", 那么" (D $u $v $t) "具有类型" $U ".")))
   (Ssec "7.1.3" "预期的意义")
   (Ol (Li Int:Zero "和" Int:Succ "分别是零和后继函数.")
       (Li Int:Elim "是一个递归算子: " (&= (R $u $v $0) $u) ", "
           (&= (R $u $v (@+ $n $1)) (Ap $v (@R $u $v $n) $n)) ".")
       (Li Bool:T "和" Bool:F "是真值.")
       (Li Bool:Elim "是操作" (Q "如果 ... 那么 ... 否则 ...") -- "分情况定义: " (&= (D $u $v Bool:T) $u)
           ", " (&= (D $u $v Bool:F) $v) "."))
   (Ssec "7.1.4" "转换")
   (P "除了经典的可约式之外, 我们添加:"
      (MB (split32
           (Calc (list (R $u $v Int:Zero) $~> $u)
                 (list (R $u $v (@S $t)) $~> (Ap $v (@R $u $v $t) $t)))
           (Calc (list (D $u $v Bool:T) $~> $u)
                 (list (D $u $v Bool:F) $~> $v)))))
   (Sec "7.2" "规范化定理")
   (P "在" $sysT "中, 所有的归约序列都是有限的, 并且导向相同的规范形式.")
   (Pf "该结果的一部分是Church-Rosser的扩展; 将对于简单系统的证明扩展至这一更为复杂的情形并不困难. "
       "另一部分是一个强规范化结果, 可归约性非常适合于它 (Tait正是为了" $sysT "而发明这个概念的)."
       (P "首先, " (Em "中性") "的概念得到了扩展: 一个项被称为" (Em "中性的") ", 如果它不具有形式" (Pair $u $v)
          ", " (LAM $x $v) ", " Int:Zero ", " (S $t) ", " Bool:T "或者" Bool:F
          ". 然后, 不需要改变任何东西, 我们相继表明:")
       (Ol (Li Int:Zero ", " Bool:T "和" Bool:F "是可归约的" -- "它们是原子类型的规范项.")
           (Li "如果类型" Type:Int "的" $t "是可归约的 (即强可规范化的), 那么" (S $t) "是可归约的" --
               "这来自于" (&= (&nu (S $t)) (&nu $t)) ".")
           (Li "如果" $u ", " $v ", " $t "是可归约的, 那么" (D $u $v $t) "是可归约的" -- "根据" (CR 1) ", "
               $u ", " $v ", " $t "是强可规范化的, 所以我们可以对于数" (&+ (&nu $u) (&nu $v) (&nu $t))
               "进行归纳推理. 中性的项" (D $u $v $t) "转换为以下项之一:"
               (Ul (Li (D $u^ $v^ $t^) ", 其中" $u ", " $v ", " $t "分别归约为" $u^ ", " $v^ ", " $t^
                       ". 在这种情形下, 我们有"
                       (&< (&+ (&nu $u^) (&nu $v^) (&nu $t^)) (&+ (&nu $u) (&nu $v) (&nu $t)))
                       ", 而根据归纳假设, 这个项是可归约的.")
                   (Li $u "或者" $v ", 如果" $t "是" Bool:T "或者" Bool:F "; 这两个项是可归约的."))
               "我们根据" (CR 3) "得出结论, " (D $u $v $t) "是可归约的.")
           (Li "如果" $u ", " $v ", " $t "是可归约的, 那么" (R $u $v $t) "是可归约的" --
               "这里我们也是进行归纳推理, 只不过是对于" (&+ (&nu $u) (&nu $v) (&nu $t) (&ell $t)) ", 其中" (&ell $t)
               "是" $t "的规范形式的符号数目. 经过一步, " (R $u $v $t) "转换为:"
               (Ul (Li (R $u^ $v^ $t^) ", 其中等等" -- "根据归纳是可归约的.")
                   (Li $u " (如果" (&= $t Int:Zero) ")" -- "可归约的.")
                   (Li (Ap $v (@R $u $v $w) $w) ", 其中" (&= (S $w) $t) "; 既然" (&= (&nu $w) (&nu $t))
                       "且" (&< (&ell $w) (&ell $t)) ", 归纳假设告诉我们" (R $u $v $w) "是可归约的. 因为" $v
                       "和" $w "是可归约的, 所以根据对于" (&-> $U $V) "的定义, " (Ap $v (@R $u $v $w) $w)
                       "是可归约的.")))))
   (P "在最后一种情形中归纳假设的使用是真正本质性的: 在到目前为止对于可归约性的所有使用之中, 这是唯一一次我们真正地"
      "使用了对于可归约性的归纳. 对于其他情形, 行家会看出, 通过以恰当的方式重新表述" (CR 3)
      ", 我们其实不需要对于一个复杂的谓词进行归纳.")
   (Sec "7.3" "表达力: 例子")
   (Ssec "7.3.1" "布尔值")
   (P "典型的例子由逻辑联结词给出:"
      (MB (split32 (&= (app $neg:fun $u) (D Bool:F Bool:T $u))
                   (&= (appl $disj:fun $u $v) (D Bool:T $v $u))
                   (&= (appl $conj:fun $u $v) (D $v Bool:F $u))))
      "例如, " (&~> (appl $disj:fun Bool:T $x) Bool:T) "且" (&~> (appl $disj:fun Bool:F $x) $x)
      "; 但是另一方面, 面对表达式" (appl $disj:fun $x Bool:T) ", 我们就不知道该怎么办了.")
   (P (B "问题. ") "能否定义另一个析取, 使其是对称的?")
   (P "我们将会在第" (SecRef "9.3.1") "小节中借助语义方法看到, 不存在类型"
      (&-> (&cm Type:Bool Type:Bool) Type:Bool) "的项" $G "满足:"
      (MB (split32 (&~> (Ap $G (Pair Bool:T $x)) Bool:T)
                   (&~> (Ap $G (Pair $x Bool:T)) Bool:T)
                   (&~> (Ap $G (Pair Bool:F Bool:F)) Bool:F))))
   (Ssec "7.3.2" "整数")
   (P "首先我们必须表示整数: 选择" (&= (num $n) (Ap (^ Int:Succ $n) Int:Zero)) "来表示整数" $n "是显然的.")
   (P "经典的函数由简单的递推关系定义. 让我们给出加法的例子: 我们必须从我们已经知道的定义等式出发:"
      (MB (split32 (&= (&+ $x Int:Zero) $x)
                   (&= (&+ $x (S $y)) (S (@+ $x $y))))))
   (P "考虑" (&= (t: $x $y) (R $x $add $y)) ":"
      (MB (split32 (&~> (t: $x Int:Zero) $x)
                   (&~> (t: $x (S $y)) (Ap $add (@ (t: $x $y)) $y) (S (t: $x $y)))))
      "这表明我们可以将" (t: $x $y) "取作" (&+ $x $y) "的定义.")
   (P "在这种风格的简单练习之中, 我们可以通过定义乘法, 指数, 前驱等等来自娱自乐.")
   (P "整数上的谓词也可以得到定义, 例如"
      (MB (split32 (&= (app $null:fun Int:Zero) Bool:T)
                   (&= (app $null:fun (S $x)) Bool:F)))
      "给出了"
      (MB (: (app $null:fun $x) $=:def
             (R Bool:T (@LAM (z: Type:Bool) (LAM (z^: Type:Int) Bool:F)) $x)))
      "这使得我们可以将一个特征函数 (类型" Type:Int ") 转变为一个谓词 (类型" Type:Bool ").")
   (P "这些例子都没有认真地使用高阶类型. 然而, 随着递归中所使用的类型的增长, 越来越多的函数变得可以表达. 例如, 如果"
      $f "具有类型" $Int->Int ", 那么我们可以定义类型" $Int->Int "的" (&it $f) ":"
      (MB (split32 (&= (Ap (&it $f) $x)
                       (R (num $1) (@LAM (z: Type:Int) (LAM (z^: Type:Int) (Ap $f $z))) $x))
                   (Txt "(" (Ap (&it $f) (num $n)) "即" (Ap (^ $f $n) (num $1)) ")")))
      "作为一个类型" (&-> (@ $Int->Int) (@ $Int->Int)) "的对象, 函数" $it:fun "是:"
      (MB (LAM (^ $x $Int->Int) (&it $x))))
   (P "容易看出, 通过对于某个合理的函数" $f_0 "进行有限次迭代, 我们可以超过每个原始递归函数. 给定" $n "而返回"
      (Ap (^ $it:fun $n) $f_0) "的函数 (Ackermann函数), 要比所有原始递归函数增长得更快.")
   (P "这种函数很容易在" $sysT "中定义, 只要我们使用对于一个复杂类型的递归, 例如" $Int->Int ": 取"
      (R $f_0 (@LAM (^ $x $Int->Int) (LAM (z: Type:Int) (&it $x))) $y) ", 它对于" (&= $y Int:Zero)
      "规范化为" $f_0 ", 而对于" (num $n) "规范化为" (Ap (^ $it:fun $n) $f_0) ".")
   (P "最后, 让我们注意到, " (R $u $v $t) "中" $v "的第二个参数经常没有得到使用. 我们会更喜欢一个迭代子" Int:It
      "而不是递归子" Int:Elim ", 它应用于类型" $T "的" $u ", 类型" (&-> $T $T) "的" $v ", 以及类型" Type:Int
      "的" $t ", 具有规则:"
      (MB (&~> (It: $u $v (@S $t)) (Ap $v (@ (It: $u $v $t))))))
   (P "满足等式" (&= (&pred Int:Zero) Int:Zero) ", " (&= (&pred (S $x)) $x) "的" (Em "一步前驱")
      "不能使用迭代子来构造: " Int:Elim "是必不可少的. 事实上, 如果我们只有迭代子, 那么我们可以定义相同的函数, "
      "但是一定数量的带有变量的等式消失了. 所以前驱仍然是可定义的, 但是只有当" $t "具有形式" (num $n)
      "时才会满足" (&~> (&pred (S $t)) $t) ", 换言之, " (Em "按值") "满足. 这有点恼人 (特别是对于" $sysF
      "而言, 在那里我们除了迭代子之外将不再拥有任何东西), 因为它表明, 为了计算" (&pred (num $n)) ", 程序要走" $n
      "步, 而这显然是过分的. 我们不知道如何给前驱赋予类型, 除非是在像" $sysT
      "这样的系统之中, 而那里的解决方案明显是ad hoc的.")
   (P "作为练习, 请从" Int:It "和序对来定义" Int:Elim " (仅仅按值). 我们将会在系统" $sysF "中使用它 (见第"
      (SecRef "11.5.1") "小节).")
   (Sec "7.4" "表达力: 结果")
   (Ssec "7.4.1" "典范形式")
   (P "首先是一个问题: 我们有什么保证说" Type:Int "表示了整数, " Type:Bool "表示了布尔值, 等等? 并不是因为我们已经在类型"
      Type:Int "中表示了整数, 这个类型就可以立即声称自己表示了整数. 答案就在以下引理之中:")
   (Lem "令" $t "是一个封闭的规范项:"
        (Ul (Li "如果" $t "具有类型" Type:Int ", 那么" $t "具有形式" (num $n) ".")
            (Li "如果" $t "具有类型" Type:Bool ", 那么" $t "具有形式" Bool:T "或者" Bool:F ".")
            (Li "如果" $t "具有类型" (&c* $U $V) ", 那么" $t "具有形式" (Pair $u $v) ".")
            (Li "如果" $t "具有类型" (&-> $U $V) ", 那么" $t "具有形式" (LAM $x $v) ".")))
   (Pf "对于" $t "的符号数目进行归纳. 如果" $t "是" (S $w) ", 那么应用于" $w "的归纳假设给出了"
       (&= $w (num $n)) ", 所以" (&= $t (num (&+ $n $1))) ". 所以我们假设" $t "不具有形式" Int:Zero ", " Bool:T
       ", " Bool:F ", " (Pair $u $v) "或者" (LAM $x $v) ":"
       (Ul (Li "如果" $t "是" (R $u $v $w) ", 那么归纳假设说的是" $w "具有形式" (num $n) ", 于是" $t "不是规范的.")
           (Li "如果" $t "是" (D $u $v $w) ", 那么根据归纳假设" $w "是" Bool:T "或者" Bool:F ", 于是" $t
               "不是规范的.")
           (Li "如果" $t "是" (ap (^ $pi $i) $w) ", 那么同样地, " $w "具有形式" (Pair $u $v) ", 而" $t
               "不是规范的.")
           (Li "如果" $t "是" (Ap $w $u) ", 那么" $w "具有形式" (LAM $x $v) ", 而" $t "不是规范的.")))
   (Ssec "7.4.2" "可表示函数")
   (P "特别地, 如果" $t "是" $sysT "的一个类型" $Int->Int "的封闭项, 那么它诱导了一个从" $NN "到" $NN "的函数"
      (&abs $t) ", 定义为:"
      (MB (split32 (&= (app (&abs $t) $n) $m) (Mtext "当且仅当") (&~> (Ap $t (num $n)) (num $m))))
      "类似地, 一个类型" (&-> Type:Int Type:Bool) "的封闭项诱导了一个" $NN "上的谓词" (&abs $t) ":"
      (MB (split32 (Txt (app (&abs $t) $n) "成立") (Mtext "当且仅当") (&~> (Ap $t (num $n)) Bool:T))))
   (P "函数" (&abs $t) "显然是可计算的: 规范化算法将" (app (&abs $t) $n) "作为" $n "的函数给出. 所以, 那些在" $sysT
      "中可表示的函数是" (Em "递归的") ". 我们能够刻画这类函数吗?")
   (P "一般来说, 递归函数是使用部分算法来定义的, 这些算法的收敛性没有保证, 但是它们具有全的算法所不具备的良好的封闭性质. "
      "视为一个部分算法, " (&abs $t) "相当于寻找规范形式, 并且在成功的情况下将其写下来. 因此, 规范化定理是一个"
      (Em "程序的证明") ", 它保证了所有从" $sysT "得到的算法的终止性. 那么, 为了证明一个" (Em "固定的") "项" $t
      "的可归约性, 哪些数学原理是必要的呢?")
   (P "我们需要"
      (Ul (Li "能够表达" $t "及其子项的可归约性: 我们必须能够写下有限多个可归约性, 这可以在Peano算术 (" $PA
              ") 中完成.")
          (Li "能够对于这有限多个可归约性谓词进行数学归纳推理; 这同样可以在" $PA
              "中完成, 代价只是一些没有什么重要意义的糟糕编码 (Gödel编码).")))
   (P "总结一下, 终止性在算术中是可证明的: 我们说" (&abs $t) "在" $PA "中是" (Em "可证明全的") ".")
   (P "反过来也是对的: 令" $f "是一个递归函数, 在" $PA "中是可证明全的, 那么我们可以在" $sysT "中找到一个类型"
      $Int->Int "的项, 使得" (&= (app $f $n) (app (&abs $t) $n)) "对于所有" $n "成立. 换言之, 系统" $sysT
      "的表达力是巨大的, 远远超过了在计算机上可行的东西! {原注: 这是在" (Em "复杂度") "的意义上说的. 因此, 例如"
      (Em "超指数") "算法, 比如说切消的证明, 就不是可行的.} 进一步的推广的目标不是增大可表示函数的类, "
      "它已经太大了, 而只是扩大计算给定的简单函数的特定算法的类. 例如, 找到一个前驱在其中表现良好的类型系统.")
   (P "我们不想在这里给出这个逆命题的证明, 因为我们会在第" (SecRef "15.2") "节中考虑 (更加微妙的) 系统" $sysF "的情形.")
   ))
