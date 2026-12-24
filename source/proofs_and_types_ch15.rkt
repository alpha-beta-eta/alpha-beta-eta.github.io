#lang racket
(provide proofs_and_types_ch15)
(require SMathML "proofs_and_types_defs.rkt")
;numerals, and the function |f| represented by f
(define (Num n) (Mover #:attr* '((accent "true")) n $OverBar))
(define $n:num (Num $n))
(define $m:num (Num $m))
(define $f:fun (&abs $f))
(define Int->Int (&->0 Type:Int Type:Int))
(define $X->X (&->0 $X $X))
(define (Lam x X t) (LAM (^ x X) t))
;arithmetic
(define $flat (Mi "&flat;"))
(define $A:bold (Bf "A"))
(define $T_1:pred (_ (Sf "T") $1))
(define $T_1enm (appl $T_1:pred $e $n $m))
(define $Pi02 (_^ $PI $2 $0))
(define $Sigma01 (_^ $SIGMA $1 $0))
(define $negneg (: $neg $neg))
(define consis (Sf "consis"))
(define Nat (Sf "Nat"))
(define (Nat* x) (app Nat x))
(define (Succ x) (Ap Int:Succ x))
(define (S^ n x) (: (^ Int:Succ n) x))
(define $S^nO (S^ $n Int:Zero))
(define $S^mO (S^ $m Int:Zero))
(define $S^n-1O (S^ (&- $n $1) Int:Zero))
(define $S-axiom (&neg (&= (Succ $xi) Int:Zero)))
(define (Forall x) (: $forall x $.))
(define (Exists x) (: $exists x $.))
(define $xi.C (cur0 (: $xi $. $C)))
(define $A:a/xi (subst $A $a $xi))
(define $A:C/X (subst $A $xi.C $X))
(define (A2 x y) (: $A (li0 x y)))
(define $closure (All $eta (@=> (&in $eta $X) (&in (Succ $eta) $X))))
(define $spec (All $xi (@=> (Nat* $xi) (Exi $eta (@conj (Nat* $eta) (A2 $xi $eta))))))
(define $spec_n (Exi $eta (@conj (Nat* $eta) (A2 $S^nO $eta))))
(define $all-exists (All (&in $n $NN) (Exi (&in $m $NN) (A2 $n $m))))
(define $n:ded (Mover #:attr* '((accent "true")) $n (Mo "&breve;")))
(define $m:ded (Mover #:attr* '((accent "true")) $m (Mo "&breve;")))
(define $delta_n (_ $delta $n))
;the coding which removes junk
(define (Cod x)
  (: (Mo "&Lang;" #:attr* '((stretchy "false")))
     x
     (Mo "&Rang;" #:attr* '((stretchy "false")))))
(define (iota T) (_ $iota T))
(define weaken (Sf "weaken"))
(define contract (Sf "contract"))
(define (upto x) (&cm (_ x $1) $..h (_ x $p)))
(define (upto:q x) (&cm (_ x $1) $..h (_ x $q)))
(define proofs_and_types_ch15
  (list
   (Chap "15" "表示定理")
   (P "在本章中, 我们旨在研究系统" $sysF "的" (Q "强度") ", 以期识别出可表示的算法的类. 例如, 如果" $f "是一个类型为"
      Int->Int "的封闭项, 那么它就产生了一个从" $NN "到" $NN "的函数 (在集合论的意义上) " $f:fun ", 即"
      (MB (&~> (app $f $n:num) (Num (app $f:fun $n)))))
   (P "函数" $f:fun "是递归的, 实际上我们有一个计算它的过程, 即:"
      (Ul (Li "写下项" (app $f $n:num) ";")
          (Li "对它进行规范化: 任何规范化策略都能做到这一点, 因为强规范化定理说所有的归约路径都通向(相同的)规范形式;")
          (Li "观察到规范形式是一个数码" $m:num ": 我们已经看到, 这对于系统" $sysT "为真, 而且对于系统" $sysF
              "也是成立的, 正如我们接下来将要表明的那样;")
          (Li "置" (&= (app $f:fun $n) $m) ".")))
   (P "在第一部分中, 通过仔细检查上一章的强规范化证明, 我们将表明" $f:fun "在二阶Peano算术中是"
      (Em "可证明全的") ".")
   (P "在第二部分中, 我们将再次使用Heyting的想法, 本质上是以Martin-Löf的" (Em "可实现性")
      "方法的形式, 来表明其逆命题, 即如果一个函数是可证明全的, 那么它就是可表示的.")
   (Sec "15.1" "可表示函数")
   (Ssec "15.1.1" "数码")
   (Prop "任何类型为" (&= Type:Int (PI $X (&->0 $X (@ $X->X) $X))) "的封闭规范项" $t "都是某个" (&in $n $NN)
         "的" (Em "数码") $n:num ".")
   (Pf (Em "头规范形式") "的概念 (第" (SecRef "3.4") "节) 可以应用于系统" $sysF ", 由此我们推出" $t "必然具有形式"
       (MB (TLAM $X (Lam $x $X (Lam $y $X->X $v))))
       "其中" $v "具有类型" $X ", 因而不可能是一个抽象. 我们通过归纳证明" $v "具有形式"
       (MB (: (Munder (Munder (: $y $lp0 $y $lp0 $y $..h $lp0 $y) (Mo "&UnderBrace;"))
                      (Txt (: $n "") "次出现"))
              (&space 1) $x $rp0 $..h $rp0 $rp0))
       "其中" $n "是一个整数."
       (P "假设" $v "是" (Ap $w $u) "或" (Ap $w $U) ", 其中" (&!= $w $y) ". 既然" $v "是规范的, " $w
          "必然具有形式" (Ap $w^ $u^) "或" (Ap $w^ $U^) ". 但是" $x "和" $y "的类型比" $w^ "的类型更简单, 所以" $w^
          "是一个抽象, 而" $w "是一个可约式: 矛盾. 因此, 要么" $v "是" $x ", 在这种情形下我们的结果对于" (&= $n $0)
          "成立, 要么" $v "是" (Ap $y $v^) ", 而我们将归纳假设应用于类型为" $X "的" $v^ "."))
   (Rmk "如果我们采用的是变体" (PI $X (&->0 (@ $X->X) (@ $X->X)))
        ", 那么我们将会得到几乎相同的结果, 但是" $1 "会额外有一个变体:"
        (MB (TLAM $X (Lam $y $X->X $y))))
   (P "这种现象是句法的小小不完美之处之一. 类似的特征也出现于归纳数据类型, 即类型" $T "的封闭规范形式"
      (Q "几乎") "就是通过组合函数" (_ $f $i) "所得到的项, 但是一般而言只是" (Q "几乎") ".")
   (P "话虽如此, (在道德上)借助" (_ $f $i) "定义的归纳类型的递归模式表明, (在某种有待精确化的意义上) 由"
      (_ $f $i) "所构造的项在其他的项之中是" (Q "稠密的") ". 回到我们最喜爱的话题, "
      "句法似乎过于僵硬, 也过于人为, 以至于不允许对于这样的困难进行令人满意的研究. "
      "毫无疑问, 除非借助于某种操作语义, 否则这些困难就无法解决, "
      "这种操作语义将允许我们把不同的算法等同起来 (或者区分开来), 超出凭借规范化所能做到的程度, "
      "而规范化只不过是对于这种语义的一种近似.")
   (Ssec "15.1.2" "全递归函数")
   (P "让我们回到最初的问题, 那就是刻画可以在" $sysF "中表示的函数. 我们已经看到, 这样的函数是递归的, 即可计算的.")
   (Prop "存在一个不可以在" $sysF "中表示的全递归函数.")
   (Pf "我们将要采用的函数是规范化操作. 我们将形式语言中的项表示为取自某个固定的有限字母表的符号串, "
       "从而也就表示为整数. 那么, 这个函数取一个(由整数表示的)项而产生另一个项. "
       "这个函数对于可以在" $sysF "中表示的函数而言是(在Turing的意义上)通用的, 因而其自身不可能在" $sysF "中表示."
       (P "更确切地说:"
          (Ul (Li (&= (app $N $n) $m) ", 如果" $n "编码了项" $t ", " $m "编码了" $u ", 而" $u "是" $t "的规范形式.")
              (Li (&= (app $N $n) $0) ", 如果" $n "没有编码" $sysF "的任何项.")))
       (P "另一方面, 我们有以下函数:"
          (Ul (Li (&= (appl $A $m $n) $p) ", 如果" (&cm $m $n $p) "是" (&cm $t $u $v) "的编码, 满足"
                  (&= $v (Ap $t $u)) ", 否则的话" (&= (appl $A $m $n) $0) ".")
              (Li (&= (app $sharp $n) $m) ", 如果" $m "编码了" $n:num ".")
              (Li (&= (app $flat $m) $n) ", 如果" $m "是数码" $n:num "的编码, 否则的话" (&= (app $flat $m) $0) ".")))
       (P "现在考虑:"
          (MB (&= (app $D $n) (&+ (app $flat (app $N (appl $A $n (app $sharp $n)))) $1))))
       (P "这当然是一个全递归函数, 但是它不能在" $sysF "中表示. 实际上, 假设类型为" Int->Int "的" $t "表示了" $D
          ", 并令" $n "是" $t "的编码. 那么, " (appl $A $n (app $sharp $n)) "是" (Ap $t $n:num) "的编码, 而"
          (app $N (appl $A $n (app $sharp $n))) "是其规范形式的编码. 但是根据" $t "的定义, "
          (&~> (Ap $t $n:num) (Num (app $D $n))) ", 所以"
          (&= (app $N (appl $A $n (app $sharp $n))) (app $sharp (app $D $n))) "并且"
          (&= (app $flat (app $N (appl $A $n (app $sharp $n)))) (app $D $n)) ", 从而"
          (&= (app $D $n) (&+ (app $D $n) $1)) ": 矛盾.")
       (P "对于任何合理的编码而言, " $A ", " $sharp "和" $flat "显然都可以在" $sysF "中表示, 所以"
          $N "自身" (Em "不") "可以在" $sysF "中表示."))
   (P "当然, 这个结果是递归论中一个非常著名的结果 (归功于Turing) 的变体, "
      "即全递归函数的集合不能由单独一个全递归函数枚举. 特别地, 它适用于满足规范化定理的各种各样的演算, "
      "不论是类型化的还是无类型的.")
   (Ssec "15.1.3" "可证明全函数")
   (P "一个从" $NN "到" $NN "的全的递归函数" $f "被称为在一个算术系统" $A:bold "中是" (Em "可证明全的")
      ", 如果对于某个表示" $f "的算法" $e ", " $A:bold "证明了表达"
      (Q "对于所有" (: $n) ", 程序" (: $e) "在输入" (: $n) "下终止并返回一个整数")
      "的公式. 确切的表述依赖于我们如何在" $A:bold "中形式地书写程序. 例如, 使用Kleene的记号:"
      (MB (Txt $A:bold "&nbsp;证明&nbsp;" (All $n (Exi $m $T_1enm))))
      "其中" $T_1enm "的意思是, 如果给定输入" $n ", 那么程序" $e "终止并输出" $m ". 这本身可以表达为"
      (Exi $m^ (appl $P $n $m $m^)) ", 其中" $P "是一个原始递归谓词, 而" $m^ "是计算的" (Q "抄本")
      ". 使用某种(原始递归的)序对编码, 两个量词" (: (Exists $m) (Exists $m^)) "可以被替换为单独一个量词"
      (Exists $p) " 对于这种确切的表述, 我们不愿说得更为具体, 但是我们注意到终止性由一个" $Pi02
      "公式表达. {原注: 见第57页的脚注.}")
   (P "在第" (SecRef "7.4") "节中, 我们看到可以在" $sysT "中表示的函数在Peano算术" $PA
      "中是可证明全的, 而且逆命题也为真. 这里我们有:")
   (Prop "可以在" $sysF "中表示的函数在" (Em "二阶") "Peano算术" $PA2 "中是可证明全的.")
   (Pf "一个类型为" Int->Int "的对象" $f "产生了一个算法, 其在给定一个整数" $n "时返回" (app $f:fun $n)
       "; 我们已经描述过如何做到这一点了. 现在我们想要表明这个程序终止. 我们利用强规范化定理, "
       "并且通过检查其证明中所运用的数学原理, 我们得到了结果."
       (P "重要的本质上只是" $f "的可归约性 (连同数码的可归约性, 而这是立即的). "
          "我们只使用了有限多个可归约性, 这使得我们免于受到这样的事实的困扰, 即 (和" $sysT
          "中一样) 可归约性并非全局可定义的. 诸可归约性谓词可以通过对于(编码为整数的项的)集合的二阶量化来定义. "
          "我们所使用的数学原理是:"
          (Ul (Li "对于" $f "中所涉及的类型的可归约性谓词的归纳,")
              (Li "概括模式和二阶量化, 它们允许我们从一个带参数的可归约性定义一个可归约性候选.")))
       (P "但是, " $PA2 "恰恰就是带有归纳, 概括和二阶量化的算术系统."))
   (Rmk "让我们简要地指出在一个不太弱的算术系统中可证明全的函数的地位:"
        (Ul (Li "如果" $A:bold "是" $1 "-一致的, 即没有证明任何假的" $Sigma01 "公式 (正如我们希望" $PA ", " $PA2
                "以及Zermelo-Fraenkel的公理化集合论所处的情形), 那么一个对角线论证表明, "
                "存在在" $A:bold "中并非可证明全的全递归函数.")
            (Li "否则的话 (并且请注意, " $A:bold "可以是一致的而不是" $1 "-一致的, 例如"
                (&= $A:bold (&+ $PA (&neg (app consis $PA)))) "), " $A:bold
                "证明了某些实际上是部分函数的递归函数的全性. 它甚至可以证明" (Em "所有")
                "递归函数的全性 (不过是出于错误的理由, 并且是在修改了程序之后).")))
   (Sec "15.2" "从证明到程序")
   (P "该命题的逆命题也为真, 所以我们有:")
   (Thm "可以在" $sysF "中表示的函数" (Em "恰好") "就是那些在" $PA2 "中可证明全的函数.")
   (P (Cite* "Gir71") "中原本的证明使用了一个函数式解释的论证, 它是技术性的, 兴趣有限. "
      "我们在这里将给出一个简单得多的证明, 其受到了" (Cite* "ML70") "的启发.")
   (P "首先, 我们将" $PA2 "替换为其直觉主义版本" $HA2 " (Heyting二阶算术), 它更接近于系统" $sysF
      ". 这是可能的, 因为" (Em "在证明算法的全性方面, " $HA2 "与" $PA2 "一样强") ".")
   (P "实际上, 存在所谓的" (Q "Gödel翻译") ", 它在于将" $negneg "放在" (Q "足够多的地方") ", 使得: 如果" $A "在"
      $PA2 "中可证明, 那么" (^ $A $negneg) "在" $HA2 "中可证明.")
   (P "一个" $Pi02 "公式, 比方说" (All $n (Exi $m $T_1enm)) ", 其" $negneg "-翻译在平凡的等价之下是"
      (MB (All $n (: $negneg (Exi $m $T_1enm))))
      "而标准的证明论考虑表明, 第二个公式在" $HA2 "中可证明, 当且仅当第一个公式在" $HA2 "中可证明.")
   (Ssec "15.2.1" $HA2 "的表述")
   (P "有两种变量:"
      (Ul (Li (&cm $xi $eta $zeta $..h) " (用于整数)")
          (Li (&cm $X $Y $Z $..h) " (用于整数的集合)")))
   (P "我们本可以对于任意的" $n "都有" $n "元谓词变量, 但是为了阐述起见, 我们假定它们是一元的. "
      "我们相当有意地对于" $HA2 "和" $sysF "都使用" $X "作为二阶变量.")
   (P "我们也将会有基本的函数符号, 即" Int:Zero " (" $0 "元) 和" Int:Succ " (一元). 公式将由原子"
      (Ul (Li (&in $a $X) ", 其中" $a "是一个项 (即一个" $S^nO "或者一个" (S^ $n $xi) "), 而" $X "是一个集合变量,")
          (Li (&= $a $b) ", 其中" $a "和" $b "是项,"))
      "借助于" $=> ", " (Forall $xi) ", " (Exists $xi) "和" (Forall $X) "构建. 我们可以用与第" (SecRef "11.3")
      "节相同的方式来定义其他联结词" $conj ", " $disj ", " $bottom "和" (Exists $X) ", 而" (&neg $A) "定义为"
      (&=> $A $bottom) ". 事实上, " (Exists $xi) "也是可定义的, 但是将其作为一个原始的联结词更加方便.")
   (P "对于相等性, 有着显然的(无量词的)公理, 而对于" Int:Succ "我们有:"
      (MB (split32 $S-axiom
                   (&=> (&= (Succ $xi) (Succ $eta)) (&= $xi $eta)))))
   (P "联结词" $=> ", " (Forall $xi) "和" (Exists $xi) "由自然演绎的通常规则 (第" (SecRef "2") "章和第"
      (SecRef "10") "章) 处理, 而" (Forall $X) "由以下规则处理:"
      (MB (split32 (LRule $forall2I (Ded $A) (All $X $A))
                   (LRule $forall2E (Ded (All $X $A)) $A:C/X))))
   (P "在最后一条规则中, " $A:C/X "的意思是我们将所有的原子" (&in $a $X) "都替换为" (subst $C $a $xi)
      " (所以" $xi.C "不是句法的一部分).")
   (P "为了说明这个形式系统 (Takeuti式的二阶) 的强度, 请观察" $forall2E "无非就是原理"
      (MB (&=> (All $X $A) $A:C/X))
      "而且特别地, 取" $A "为可证明的公式"
      (MB (Exi $Y (All $xi (@ (&<=> (&in $xi $X) (&in $xi $Y))))))
      "我们就得到" (Exi $Y (All $xi (@ (&<=> $C (&in $xi $Y))))) ". 因此, " $forall2E "看起来是"
      (Em "概括模式") "的一种变体.")
   (P "请注意, 这里没有归纳模式. 然而, 如果我们定义"
      (MB (&def= (Nat* $xi)
                 (All $X (@=> (&in Int:Zero $X) $closure (&in $xi $X)))))
      "那么容易证明"
      (MB (&=> (&conj (subst $A Int:Zero $xi)
                      (All $eta (@=> (Nat* $eta) (subst $A $eta $xi) (subst $A (Succ $eta) $xi))))
               (All $eta (@=> (Nat* $eta) (subst $A $eta $xi)))))
      "换言之, 只要所有的一阶量词都被相对化于" Nat ", 归纳模式就成立.")
   (Ssec "15.2.2" "从" $HA2 "到" $sysF "的翻译")
   (P "对于" $HA2 "的每个公式" $A ", 我们以如下方式关联" $sysF "的一个类型" (Sem $A) ":")
   (Ol (Li (&= (Sem (&= $a $b)) $S) ", 其中" $S "是" $sysF "的任意一个固定的, 至少具有一个封闭项的类型, 例如"
           (&= $S (PI $X $X->X)) ". 这只不过是说, 相等性没有" (Em "算法内容") ".")
       (Li (&= (Sem (&in $a $X)) $X) " (视为" $sysF "的一个类型变量)")
       (Li (&= (Sem (&=> $A $B)) (&->0 (Sem $A) (Sem $B))))
       (Li (&= (Sem (All $xi $A)) (Sem (Exi $xi $A)) (Sem $A)))
       (Li (&= (Sem (All $X $A)) (PI $X (Sem $A)))))
   (P "正如我们已经说过的, 我们可以" (Em "定义") "其他联结词, 所以例如"
      (MB (&= (Sem (&conj $A $B))
              (PI $X (&->0 (@ (&->0 (Sem $A) (Sem $B) $X)) $X))))
      "其中" $X "不在" $A "或" $B "中自由出现. {译注: 原文将这个类型末尾的" $X "写作" $A ", 应为笔误.}")
   (P "请注意, 一阶变量" (&cm $xi $eta $..h) "在翻译中完全消失了, 所以我们有"
      (&= (Sem $A:a/xi) (Sem $A)) ".")
   (P "请读者验证:"
      (MB (&= (Sem (Nat* $xi)) (PI $X (&->0 $X (@ $X->X) $X)) Type:Int)))
   (P "接下来, 我们必须给出一种类似的翻译, 将从假设(包)" $A_i "到一个" $HA2 "-公式" $A "的演绎" $delta
      "翻译为一个" $sysF "-类型" (Sem $A) "的项" (Sem $delta) ", 其依赖于类型为" (Sem $A_i) "的自由一阶" $sysF
      "-变量" $x_i ". 而且, 这个翻译必须尊重转换规则.")
   (Ol (Li "如果" $delta "只是假设" $A_i ", 那么" (&= (Sem $delta) $x_i) ".")
       (Li "公理被翻译为哑项.")
       (Li $=> "的规则被翻译为" $sysF "中的抽象和应用. 如果选取变量" $y "来对应于假设包" $C ", 而" $delta
           "是从 (" $A_i "和) " $C "到" $B "的一个演绎, 那么当我们添上" $=>I "时, 翻译变为" (LAM $y (Sem $delta))
           ". 反过来, 应用于证明" $C "的" $delta "和证明" (&=> $C $B) "的" $epsilon "的modus ponens (" $=>E
           ") 给出了" (Ap (Sem $epsilon) (Sem $delta)) ". 显然, 转换规则得到了尊重. {译注: 原文此处将" $=> "写作"
           $-> ", 并将" (&=> $C $B) "写作" (&->0 $C $B) ", 应为笔误.}")
       (Li $forallI ", " $forallE "和" $existsI "被翻译为空, 因为" (&= (Sem $A:a/xi) (Sem $A)) ". 对于"
           $existsE ", 如果" $delta "证明了" (Exi $xi $C) ", 而" $epsilon "从" $C "证明了" $D
           ", 那么整个证明被翻译为" (subst (Sem $epsilon) (Sem $delta) $y) ", 其中" $y "对应于假设包" $C
           ", 并且转换再次得到了尊重.")
       (Li "最后, 对于" (^ $forall $2) ", 我们首先注意到"
           (MB (&= (Sem $A:C/X) (subst (Sem $A) (Sem $C) $X)))
           "因而我们可以将" $forall2I "翻译为" (TLAM $X (Sem $delta)) ", 将" $forall2E "翻译为"
           (Ap (Sem $delta) (Sem $C)) ", 并且尊重转换."))
   (Ssec "15.2.3" "可证明全函数的表示")
   (P "在" $HA2 "中, 公式" (Nat* $S^nO) "容许一个(规范的)演绎" $n:ded ", 即"
      (MB (LRule $forall2I
                 (LRule $=>I
                        (LRule $=>I
                               (LRule $=>E
                                      (Ded #:from (bra0 (&in Int:Zero $X)) (&in $S^n-1O $X))
                                      (LRule $forallE
                                             (bra0 $closure)
                                             (&=> (&in $S^n-1O $X) (&in $S^nO $X)))
                                      (&in $S^nO $X))
                               (&=> $closure (&in $S^nO $X)))
                        (&=> (&in Int:Zero $X) $closure (&in $S^nO $X)))
                 (All $X (@=> (&in Int:Zero $X) $closure (&in $S^nO $X)))))
      "其到系统" $sysF "的翻译是" $n:num ".")
   (P "请读者证明以下结论:")
   (Lem $n:ded "是" (Nat* $S^nO) "的唯一的规范演绎." Q.E.D.)
   (P "这个事实与第" (SecRef "15.1.1") "小节类似, 但是其证明更为精细, 因为那些公理 (尤其是否定性的公理" $S-axiom
      ") 先验地有可能在演绎中出现. 我们必须利用" (&= (Succ $a) Int:Zero) "不可证明这个事实 (" $HA2 "的"
      (Em "一致性") ").")
   (P "现在令" (A2 $n $m) "是一个公式, 其表达了这样的事实, 即一个算法在给定输入" $n "时终止, 并且输出"
      (&= $m (app $f $n)) ". 假设我们可以证明"
      (MB $all-exists)
      "所借助的是" $HA2 "中"
      (MB $spec)
      "的一个演绎" $delta ".")
   (P "那么, 我们就得到了一个项" (Sem $delta) ", 其类型为"
      (MB (&= (Sem $spec) (&->0 Type:Int (@c* Type:Int (Sem $A)))))
      "而类型为" Int->Int "的项" (&= $t (LAM $x (app $pi^1 (Ap (Sem $delta) $x))))
      "产生了一个对象, 其保持了以下定理的" (Em "算法内容") ":"
      (MB $all-exists))
   (P "实际上, 对于任意的" (&in $n $NN) ", 演绎"
      (MB (LRule $=>E
                 (Ded #:from $n:ded (Nat* $S^nO))
                 (LRule $forallE
                        (Ded #:from $delta $spec)
                        (&=> (Nat* $S^nO) $spec_n))
                 $spec_n))
      "的规范形式必然以一个引入结尾:"
      (MB (LRule $existsI
                 (Ded #:from $delta_n (&conj (Nat* $S^mO) (A2 $S^nO $S^mO)))
                 $spec_n)))
   (P "现在, 将" $conj1E "应用于" $delta_n ", 我们得到了" (Nat* $S^mO) "的一个演绎, 其翻译 (等价于) "
      (Ap $t $n:num) ". 根据引理, 这个演绎规范化为" $m:ded ", 所以" (Ap $t $n:num) "规范化为" $m:num
      ". 但是" (A2 $S^nO $S^mO) "在" $HA2 "中可证明, 所以它在标准模型中为真, 这意味着" (&= $m (app $f $n))
      ". 于是, 我们就证明了" $f "可以在系统" $sysF "中表示.")
   (P "不幸的是, 我们的证明是错误的: 在第" (SecRef "15.2.2") "小节中解释公理" $S-axiom
      "是不可能的, 原因很简单, 不存在类型为" (&= (Sem $S-axiom) (&->0 $S Type:Emp)) "的封闭项.")
   (P "如果我们给系统" $sysF "加上一个类型为" (&= Type:Emp (PI $X $X)) "的垃圾项" $Omega ", 并将那个有问题的公理解释为"
      (Lam $x $S $Omega) " (" $Omega "的语义类比是" $empty "), 那么一切都运作得完美无缺. 这个垃圾项在"
      (Ap $t $n:num) "的规范化中消失了, 因为我们证明了结果是一个" $m:num
      ", 但是这并不十分漂亮: 留在纯粹的系统" $sysF "之中会更好. 我们将会看到, 从" $t "中消去垃圾确实是可能的.")
   (Ssec "15.2.4" "没有未定义对象的证明")
   (P "我们可以不添加这个垃圾项, 而是通过一种" (Em "编码") "将其解释到纯粹的系统" $sysF
      "之中, 这种编码将每个类型都映射为一个有居留元的类型, 同时保持规范化.")
   (Prop "对于带有垃圾的系统" $sysF "中的任意类型为" Int->Int "的(封闭)项" $t ", 存在纯粹的系统" $sysF "的一个(封闭)项" $t^
         ", 使得如果" (Ap $t $n:num) "规范化为" $m:num ", 那么" (Ap $t^ $n:num) "规范化为" $m:num ".")
   (P "特别地, 如果" $t "表示了一个函数" $f ", 那么" $t^ "亦然, 于是表示定理就(正确地)得到了证明.")
   (Pf "我们归纳地定义:"
       (Ul (Li (&= (Cod $X) $X))
           (Li (&= (Cod (&->0 $U $V)) (&->0 (Cod $U) (Cod $V))))
           (Li (&= (Cod (PI $X $V)) (PI $X (&->0 $X (Cod $V))))))
       "于是:"
       (MB (&= (Cod (subst $T $U $X)) (subst (Cod $T) (Cod $U) $X)))
       (P "如果" $T "是一个带有自由变量" (upto $X) "的类型, 那么我们归纳地定义一个类型为" (Cod $T) "的项" (iota $T)
          ", 其带有类型为" (upto $X) "的自由一阶变量" (upto $x) ":"
          (Ul (Li (&= (iota $X) (^ $x $X)))
              (Li (&= (iota (&->0 $U $V)) (Lam $y (Cod $U) (iota $V)))
                  " (请注意" $y "不在" (iota $V) "中出现)")
              (Li (&= (iota (PI $X $V)) (TLAM $X (Lam $x $X (iota $V))))
                  " (其中" $x "" (Em "可能") "在" (iota $V) "中出现)")))
       (P "特别地, 如果" $T "是封闭的, 那么封闭项" (iota $T) "是" (Cod $T) "的居留元, 例如"
          (MB (: (&= (Cod (PI $X $X)) (PI $X $X->X))
                 (Side "以及") $quad
                 (&= (iota (PI $X $X)) (TLAM $X (Lam $x $X $x))))))
       (P "如果" $t "是一个类型为" $T "的项, 其带有自由类型变量" (upto $X) "和类型为" (upto:q $U) "的自由一阶变量"
          (upto:q $y) ", 那么我们归纳地定义一个类型为" (Cod $T) "的(没有垃圾的)项" (Cod $t) ", 其带有自由类型变量"
          (upto $X) "和类型为" (&cm (upto $X) (Cod $U_1) $..h (Cod (_ $U $q))) "的自由一阶变量"
          (&cm (upto $x) (upto:q $y)) ":"
          (Ul (Li (&= (Cod (^ $y $T)) (^ $y (Cod $T))))
              (Li (&= (Cod (Lam $y $U $v)) (Lam $y (Cod $U) (Cod $v))))
              (Li (&= (Cod (Ap $t $u)) (Ap (Cod $t) (Cod $u))))
              (Li (&= (Cod (TLAM $X $v)) (TLAM $X (Lam $x $X (Cod $v))))
                  " (请注意" $x "可能在" (Cod $v) "中出现)")
              (Li (&= (Cod (Ap $t $U)) (Ap (Cod $t) (Cod $U) (iota $U))))
              (Li (&= (Cod $Omega) (iota Type:Emp) (TLAM $X (Lam $x $X $x))))))
       (P "同样, 读者可以检查以下性质"
          (MB (Calc (list (Cod (subst $t $u (^ $y $U))) $= (subst (Cod $t) (Cod $u) (^ $y (Cod $U))))
                    (list (iota (subst $T $U $X)) $=
                          (subst (subst (iota $T) (Cod $U) $X) (iota $U) (^ $x (Cod $U))))
                    (list (Cod (subst $t $U $X)) $=
                          (subst (subst (Cod $t) (Cod $U) $X) (iota $U) (^ $x (Cod $U))))))
          "它们是保持转换所需要的:"
          (MB (Txt "如果&nbsp;" (&~> $t $u) ", 那么&nbsp;" (&~> (Cod $t) (Cod $u)))))
       (P "现在我们看到"
          (MB (Calc (list (Cod Type:Int) $= (PI $X (&->0 $X $X (@ $X->X) $X)))
                    (list (Cod $n:num) $=
                          (TLAM $X (Lam $x $X (Lam $y $X (Lam $z $X->X (Ap (^ $z $n) $y)))))))))
       (P (MB (: (&~> (Ap weaken $n:num) (Cod $n:num))
                 (Side "以及") $quad
                 (&~> (Ap contract (Cod $n:num)) $n:num))))
       (P "最后, 一个类型为" Int->Int "的带有垃圾的项" $t "可以被替换为没有垃圾的"
          (MB (&= $t^ (Lam $z Type:Int (app contract (Ap (Cod $t) (@Ap weaken $z))))) "."))
       )
   ))
