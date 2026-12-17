#lang racket
(provide iris_gu_p5)
(require SMathML "iris_gu_defs.rkt")
;local notation
(define $UPred (It "UPred"))
(define $T_1 (_ $T $1))
(define $T_n (_ $T $n))
(define $T_i (_ $T $i))
(define $Ag:ra (Sc "Ag"))
(define $Ag0:ra (_ (Sc "Ag") $0))
(define $ag (Ctor "ag"))
(define (Eqn n a b) (: a (^^ $= n) b))
(define $iff (Mo "&Longleftrightarrow;"))
(define (&iff a b) (: a $iff b))
(define (FU E1 E2 P) (FUpd E1 E2 P))
(define $E-i (&setminus $E:cal (SetE $iota)))
(define (U0 P) (FUpd1 $0 P))
(define (U1 P) (FUpd1 $1 P))
(define $mid (Mo "&middot;"))
(define $S:tok (Rm "S"))
(define $F:tok (Rm "F"))
(define (Stok g) (Own $S:tok g))
(define (Ftok g) (Own $F:tok g))
;local notation
(define $mk_oneshot (Tt "mk_oneshot"))
(define $tryset (Tt "tryset"))
(define $check (Tt "check"))
(define $u_a (_ $u $a))
(define $I:inv (Mi "I"))
(define iris_gu_p5
  (list
   (H2. "讨论" #:id "sec-8")
   (H3. "Iris的过往发展" #:id "sec-8.1")
   (P "在本节中, 我们描述本文对Iris的呈现与早先论文 (Jung et al., 2015, 2016; Krebbers et al., 2017a) "
      "中的呈现之间一些值得注意的区别. 本节" (Em "并不") "完整地列出Iris各篇论文之间的区别, 只讨论其中一些我们认为值得讨论的.")
   (P (B "OFE与COFE.") " 本文所描述的Iris模型与Iris 2.0论文 (Jung et al., 2016) 中的模型之间的一个关键区别, "
      "是从COFE转向了OFE. 以前, 我们只使用COFE, 即我们所用的所有OFE都必须满足完备性 (" (RN "ofe-compl")
      "). 然而, 我们最近注意到, 只有两个地方需要完备性:"
      (Ul (Li "America和Rutten的定理 (" (Ref "thm-2") "), 我们在Iris的模型 (" (Ref "sec-4.6")
              ") 中用它构造递归domain方程" (RN "iris") "的解.")
          (Li "Banach不动点定理 (" (Ref "thm-4") "), 我们用它为逻辑中的守卫不动点算子" (: $mu $x $. $P)
              "建模 (" (Ref "sec-5.6") ").")))
   (P "为了使用第一个定理, 唯一需要完备的OFE是" (app $UPred $M) "; 为了使用第二个定理, 唯一需要完备的OFE是"
      (: $T_1 $-> $..h $-> $T_n $-> (app $UPred $M)) ". 无论相机" $M "或OFE " $T_i
      "是否完备, 这些OFE都是完备的. 更精确地说, 即使" $M "不完备, " (app $UPred $M) "也是完备的; 即使" $T
      "不完备, " (&ne $T $U) "也是完备的 (因为极限只是在" $U "中逐点地取).")
   (P "从COFE转向OFE的一个后果是, 我们不再要求相机是完备的, 这又使我们能够为高阶一致相机" $Ag:ra
      "采用一个比以前简单得多的构造. "
      "{原注: 会议论文 (Jung et al., 2016) 甚至没有篇幅给出先前的完整定义, 那个定义只在附录中给出.} "
      "这个新的相机定义还有一个旧定义所不具备的有用性质: 现在, 如果" $T "是离散的 (即步索引的等价就是相等: "
      (: $forall (&cm $x $y $n) $. (&iff (Eqn $n $x $y) (&= $x $y))) "), 那么" (app $Ag:ra $T)
      "也是离散的. 因此, 对像" (app $ag $0) " (在" (app $Ag:ra $ZZ) "中) 这样的幽灵元素的所有权是永恒的: "
      "这是我们在许多证明中都需要的性质. 旧的高阶一致构造不具备这一性质, 所以我们实际上有两个一致构造: "
      "用于永恒的一阶幽灵状态的" $Ag0:ra ", 以及用于高阶幽灵状态的复杂版本的" $Ag:ra ". 本文给出的新"
      $Ag:ra "统一了这两个构造.")
   (P (B "视图转移与花式更新.") " Iris 1.0和2.0 (Jung et al., 2015, 2016) 以 (二元的) 视图转移联结词"
      (VS2 $P $E:cal_1 $E:cal_2 $Q) "作为进行幽灵更新的主要手段, 而Iris 3.0 (Krebbers et al., 2017a) 使用 (一元的) 花式更新模态"
      (FU $E:cal_1 $E:cal_2 $P) ". 值得指出的是, 这只是呈现方式的问题, 并不影响逻辑的表达能力. 正如" (Ref "sec-7.2")
      "中所展示的, 视图转移" (VS2 $P $E:cal_1 $E:cal_2 $Q) "可以用花式更新模态编码为" (&wand $P (FU $E:cal_1 $E:cal_2 $Q))
      ". 也许更出人意料的是, 花式更新模态也可以用视图转移来编码:"
      (MB (&defeq (FU $E:cal_1 $E:cal_2 $P) (: $exists $R $. (&* $R (@ (VS2 $R $E:cal_1 $E:cal_2 $P)))))))
   (P "然而, 撇开呈现方式的选择不谈, Iris 1.0/2.0与3." $x "的视图转移之间实际上存在一些细微的语义区别. 首先, 在Iris 1.0/2.0中, 规则"
      (RN "fup-trans") "有一个附加条件, 限制了可以用哪些掩码来实例化它, 而现在没有了. 其次, 在Iris 1.0/2.0中没有"
      (RN "fup-intro-mask") ", 只能引入掩码不变的视图转移 (即只有" (RN "fup-intro") ": " (&vdash $P (FUpd1 $E:cal $P))
      "). 我们现在之所以能支持" (RN "fup-intro-mask") ", 是因为掩码实际上只是拥有或提供特定" (Em "资源")
      " (即启用令牌) 的语法糖. 而在先前版本的Iris中, 掩码与资源完全分开, 并且以一种相当特设的方式处理.")
   (P "我们对掩码更有原则的处理大大简化了涉及不变式的抽象的构建. 特别地, 回想" (Ref "sec-7.2") "中"
      (RN "inv-access") "的证明: " (&setminus $N:cal (SetE $iota)) "中的不变式其实一直保持启用, 尽管它们从掩码中消失了. 这之所以可能, 是因为"
      (RN "fup-intro-mask") "让我们可以把不变式从掩码中去掉, 稍后再加回来, 而" (Em "无需") "真正打开它们 -- 相当于"
      (Q "隐藏") "了启用的不变式. 在Iris 1.0/2.0中, 不可能这样隐藏不变式. 事实上, 那时无法为带命名空间的不变式证明像"
      (RN "inv-access") "这样简洁的抽象规则; 我们不得不求助于一个复杂得多的引理.")
   (P "值得一提的是, 在基础逻辑之内而不是直接在模型中定义最弱前条件, 不仅带来了概念上的好处, "
      "还带来了一个非常实际的好处: 建立在Iris之上的项目可以定义自己的最弱前条件变体. 例如, Timany等人 (2018) "
      "使用了大步风格而非小步风格的最弱前条件, Iris的Coq开发 (Iris Team, 2017) 还包含一个用于完全程序正确性的最弱前条件版本, "
      "Timany和Birkedal (2018) 为一个带续延的语言使用了一个最弱前条件版本, Tassarotti等人 (2018) "
      "则为随机化算法使用了一个最弱前条件版本.")
   (P (B "与Iris 3.0的区别.") " Iris 3.0 (Krebbers et al., 2017a) 与Iris 3.1 (本文) 之间的区别很小: "
      "为了术语更加一致, " (Q "always模态") $pers "被改名为" (Q "持续模态")
      ". 此外, 我们设法从其余规则导出了先前两条关于持续模态的原始证明规则, 即" (&vdash $True (Pers $True)) "和"
      (&vdash (Pers (@ (&conj $P $Q))) (Pers (@ (&* $P $Q)))) ". 最后, 我们稍微修改了" $UPred
      "的定义, 使它成为单调谓词上的一个商, 而不是先前那个更特设的 (但同构的) 定义.")
   (H3. "朴素的非直谓不变式悖论" #:id "sec-8.2")
   (P "在" (Ref "sec-3.3") "中我们已经看到, 没有later模态 (它是用步索引建模的) 的高阶幽灵状态会导致悖论. "
      "有人也许会说, 逻辑中带着later模态负担太重, 为了高阶幽灵状态付出这样的代价不值得. "
      "然而, 我们将在本节中看到, 即使没有高阶幽灵状态, later模态也起着" (Em "至关重要") "的作用: 非直谓不变式需要它. "
      "事实上, 我们在这里表明, 在访问不变式的规则 (" (RN "inv-access") ") 中省略later会导致矛盾, 即使没有一般的高阶幽灵状态.")
   (P "这回答了一个悬而未决的问题: 所有带非直谓不变式的并发分离逻辑 (Svendsen &amp; Birkedal, 2014; "
      "Jung et al., 2015, 2016) 中都有later模态, 但一直不清楚它仅仅是模型的产物, 还是在某种意义上必不可少. "
      "我们表明, 它确实在某种意义上必不可少.")
   (P "更精确地说, 我们在不使用高阶幽灵状态的情况下证明下面的定理:")
   ((Theorem* #:id "thm-8")
    "假设我们向Iris添加下面这条证明规则:"
    (MB (Rule #f (&in $iota $E:cal)
              (&vdash (Inv $P $iota) (FU $E:cal $E-i (&* $P (@ (&wand $P (FU $E-i $E:cal $True))))))))
    "那么, 如果选取合适的RA, 就有" (&vdash $True (FUpd1 $top $False)) ".")
   (P "注意, 上面这条规则与" (Ref "fig-15") "中的" (RN "inv-access") "相同, " (Em "只不过它没有在" $P "前面加上" $later)
      ".")
   (P "当然, 这并没有证明我们一定要有" $later "模态, 但它" (Em "确实")
      "表明, 人们更希望拥有的那条更强的不变式规则是不可靠的. later模态 (以及步索引) 只是绕开这种不可靠性的一种办法. "
      "不过, 我们并不知道还有别的技术能够得到一个带有同样强大的非直谓不变式的逻辑.")
   (P "这个定理的证明并不依赖花式更新的任何具体定义方式, 只用到花式更新模态的证明规则. "
      "事实上, 这个悖论可以推广到所有版本的Iris (Jung et al., 2015, 2016; Krebbers et al., 2017a), "
      "如下面的定理所示:")
   ((Theorem* #:id "thm-9")
    "假设有一个高阶分离逻辑, 它带有" $pers ", 以及一个带二值掩码的更新模态" (_ $fupd (SetE $0 $1))
    " (可以理解为空掩码和完整掩码), 该更新模态关于分离合取满足强单子规则, 并且满足:"
    (MB (Rule "weaken-mask" (&vdash (U0 $P) (U1 $P))))
    "假设有一个类型" $I:script "和一个命题" (&: (Inv $mid $mid) (&-> $I:script $iProp $iProp)) ", 满足:"
    (MB (Rules
         (list (Rule "inv-alloc" (&vdash $P (U1 (: $exists $iota $. (Inv $P $iota)))))
               (Rule "inv-persist" (&vdash (Inv $P $iota) (Pers (Inv $P $iota)))))
         (list (Rule "inv-open-nolater"
                     (&vdash (&* $P $Q) (U0 (@ (&* $P $R))))
                     (&vdash (&* (Inv $P $iota) $Q) (U1 $R))))))
    "最后, 假设有一个类型" $G:script ", 以及两个以" $G:script "为参数的令牌" (&: (Own $S:tok $mid) (&-> $G:script $iProp)) "和"
    (&: (Own $F:tok $mid) (&-> $G:script $iProp)) ", 满足下面这些性质:"
    (MB (Rules
         (list (Rule "start-alloc" (: $vdash (U0 (: $exists $gamma $. (Stok $gamma)))))
               (Rule "start-finish" (&vdash (Stok $gamma) (U0 (Ftok $gamma)))))
         (list (Rule "start-not-finished" (&vdash (&* (Stok $gamma) (Ftok $gamma)) $False))
               (Rule "finished-dup" (&vdash (Ftok $gamma) (&* (Ftok $gamma) (Ftok $gamma)))))))
    "那么" (&vdash $True (U1 $False)) ".")
   (P "换言之, 这个定理要求逻辑中具备三种要素, 才能导出矛盾:"
      (Ul (Li "一个满足Iris基本更新模态的定律 (" (Ref "fig-11") ") 的更新模态. 这个模态需要一个掩码, "
              "理由与Iris的花式更新模态带掩码的理由相同: 防止同一个不变式被打开两次.")
          (Li "可以" (Em "不带") "later地在更新模态周围打开的不变式.")
          (Li "一个两状态的协议, 其唯一的转移是从第一个状态到最后一个状态. 这正是" (Own $S:tok $mid) "和" (Own $F:tok $mid)
              "所编码的. 证明其实并不依赖这个协议以何种方式提供给逻辑. 例如, 要把这个证明应用于iCAP (Svendsen &amp; Birkedal, 2014), "
              "可以用iCAP内建的对状态转移系统的支持达到同样的效果. 然而, 为了陈述这个定理, 我们必须选定" (Em "某种")
              "表达协议的方式. 我们选的是Iris中常见的基于令牌的方式.")))
   (P "所有版本的Iris都很容易满足第一个和第三个要求: 更新模态" (_ $fupd (SetE $0 $1))
      "可以用花式更新 (Iris 3) 或视图转移 (Iris 1和2), 两状态协议可以通过构造合适的RA (Iris 2和3) 或PCM (Iris 1) 得到. 当然, "
      (RN "inv-open-nolater") "是定理中没有任何版本的Iris满足的那个假设, 而这正是要点所在.")
   (P "证明的思路是构造一个命题, 它 (在某种相当宽松的意义上) 等价于我们在" (Ref "sec-3.3")
      "中为悖论所用的存储命题, 然后以大致相同的方式导出矛盾. 这一构造的全部细节见附录 (Iris Team, 2017).")
   (H3. "Coq中的形式化" #:id "sec-8.3")
   (P "本文中的所有结果, 包括Iris的充分性和可靠性, 以及最弱前条件和不变式这样的导出构造, 都已经用Coq形式化了. "
      "此外, 我们还形式化了Iris中大量导出的并发推理原理. Iris的Coq形式化已被许多项目使用, 例如 "
      "(Kaiser et al., 2017; Swasey et al., 2017; Jung et al., 2018; Timany et al., 2018; Timany &amp; Birkedal, 2018; "
      "Tassarotti &amp; Harper, 2018; Tassarotti et al., 2017; Frumin et al., 2018).")
   (P "Iris的Coq形式化是所谓的" (Em "浅嵌入") " (Wildmoser &amp; Nipkow, 2004). 也就是说, 逻辑联结词被直接定义为命题的语义模型"
      $iProp:sem "上的函数. 这种做法不同于" (Em "深嵌入") " -- 也就是本文所用的那种 -- 后者先定义逻辑的显式句法, "
      "再把句法解释到语义模型中. 在Coq中工作时, 免去先定义句法这一层间接有几个技术上的好处:"
      (Ul (Li "我们可以用Coq的函数来表示对象逻辑中的绑定 (例如逻辑量词中的绑定, 以及最弱前条件的后条件中的绑定), "
              "而不必使用约束变量的显式编码, 如De Bruijn索引.")
          (Li "不必用列表, 自然数, 有限集合, 有限映射等类型来扩展对象逻辑的签名. "
              "浅嵌入使我们可以直接复用元逻辑, 即Coq, 的数据类型.")))
   (P "由于Iris使用的是步索引模型而不是集合论模型, 浅嵌入使用的不是普通的Coq类型和普通的Coq函数, 而是OFE和非扩张函数. "
      "要让浅嵌入的步索引逻辑在实践中可用, 关键是让Coq自动推断给定的Coq类型是OFE, 以及给定的Coq函数是非扩张的. "
      "为此, 我们采用在Iris 2.0论文 (Jung et al., 2016) 中概述过的方法: 用Coq的规范结构机制 (Garillot et al., 2009) "
      "自动处理OFE, 用Coq的setoid机制 (Sozeau, 2009) 自动处理非扩张函数.")
   (P "所有导出构造的证明 (特别是与不变式和最弱前条件相关的一切) 都只用Iris基础逻辑的规则完成, "
      "即不利用Iris在模型中的解释. 为了确保这一点确实成立, 我们让Coq不会把逻辑联结词展开为它们在模型中的定义 (即我们确保了模型是"
      (Em "不透明的") ").")
   (P "为了形式化Iris基础逻辑中的证明, 我们使用了Iris证明模式 (IPM) (Krebbers et al., 2017b), "
      "它为推理分离逻辑命题与我们的模态" $later ", " $bupd "和" $pers
      "的各种有意思的组合 (例如在最弱前条件和花式更新的定义中出现的组合) 提供了策略支持.")

   (H2. "相关工作" #:id "sec-9")
   (P "在" (Ref "sec-9.1") "中, 我们将讨论与Iris 1.0的两大支柱 -- 用户定义的幽灵状态和不变式 -- 相关的工作. "
      (Ref "sec-9.2") "和" (Ref "sec-9.3") "涵盖与Iris 2.0的新特性 -- 高阶幽灵状态以及从PCM到RA/相机的推广 -- 相关的工作. 在"
      (Ref "sec-9.4") "中, 我们将与那些目标和我们的Iris 3.x基础逻辑相似的工作进行比较. 最后, 在" (Ref "sec-9.5")
      "中, 我们讨论为什么Iris是一个仿射/直觉主义的 (而不是线性/经典的) 分离逻辑这一问题.")
   (H3. "用户定义的幽灵状态与不变式" #:id "sec-9.1")
   (P "Iris提供用户定义的幽灵状态的主要手段, 是以一个由用户选择的部分交换幺半群 (PCM) (我们在Iris 2.0中把它推广为一个由用户选择的相机) "
      "为逻辑的参数. 为此目的使用PCM毕竟并不十分令人意外: 自分离逻辑最早的模型起, 人们就一直在使用它们. "
      "因此, 早在Iris 1.0之前, 就有许多不同的模型和逻辑开始使用PCM作为刻画更细粒度的干扰概念的一种方式 "
      "(Krishnaswami et al., 2012; Dinsdale-Young et al., 2013; Ley-Wild &amp; Nanevski, 2013). "
      "特别地, Views框架 (Dinsdale-Young et al., 2013) 使用户能够把幽灵资源 -- 它们由一个用户定义的PCM表示 -- 与物理资源绑定在一起.")
   (P "然而, Views框架的局限在于, 它实际上要求用户预先内建一个把幽灵资源与物理资源绑定在一起的固定不变式, "
      "而没有在那些幽灵资源之上叠加更多不变式的逻辑支持. 与此相对, Iris为用户定义的不变式提供了内建的逻辑支持, "
      "这使得我们能够把 (幽灵的和物理的) 资源相互联系起来. 与此相关, 在Verified Software Toolchain (VST) (Appel, 2014) 中, "
      "人们可以为幽灵状态挑选一个固定的PCM (实际上是一个" (Q "分离代数") "), 并由此构造出一个高阶分离逻辑. "
      "然而, 关于所选幽灵状态的原始规则必须在逻辑的模型中证明, 而在Iris中这些规则可以从少数几条基本证明规则导出.")
   (P "通过不变式把 (幽灵的和物理的) 资源联系起来的想法, 在Iris 1.0之前出现的工作中就已经存在 -- 例如, Pilkiewicz和Pottier关于"
      (Q "单调状态") "的工作 (Pilkiewicz &amp; Pottier, 2011), Jensen和Birkedal关于" (Q "虚构分离逻辑")
      "的工作 (Jensen &amp; Birkedal, 2012), 以及Krishnaswami等人关于" (Q "表面上的子结构类型")
      "的工作 (Krishnaswami et al., 2012). 然而, 所有这些早先的工作都局限于顺序的设定.")
   (P "在并发的设定中, Iris 1.0之前的工作, 如CaReSL (Turon et al., 2013), iCAP (Svendsen &amp; Birkedal, 2014) "
      "和TaDA (da Rocha Pinto et al., 2014), 通常使用一个特定的PCM构造来固定其幽灵状态. "
      "Iris中用户定义的幽灵状态与不变式的结合可以用来编码这些逻辑中的推理模式, 而所用的原始机制和证明规则更为简单.")
   (P "大约在Iris 1.0开发的同一时期, 其他几个逻辑也集成了对用户定义的幽灵状态的支持. 值得注意的是, GPS (Turon et al., 2014) 也使用了PCM, "
      "而FCSL使用了一种称为" (Q "concurroid") "的抽象 (Nanevski et al., 2014).")
   (P "Iris与FCSL在表达能力上一个有意思的区别在于对不变式" (Q "隐藏") "的支持. FCSL支持某种隐藏, "
      "即把某些局部状态转移到一个不变式 (实际上是一个" (Q "concurroid") ") 中的能力, 这个不变式在单个表达式" $e
      "的执行期间强制成立, 而在那之后由该不变式所掌管的状态被交还给局部控制. Iris也可以通过可取消的不变式 (" (Ref "sec-7.1.3")
      ") 支持这样的隐藏. 此外, Iris还允许另一种隐藏, 即隐藏 (嵌套的) Hoare三元组规约所使用的不变式的能力. 例如, "
      (Ref "sec-2") "中的高阶函数" $mk_oneshot "返回两个函数 (" $tryset "和" $check "), 它们的Hoare三元组规约只在不变式" $I:inv
      " (它是在" $mk_oneshot "的执行期间确立的) 之下才是正确的. 由于Iris中的不变式是持续命题, " $I:inv "可以被隐藏, 即它不必侵入"
      $mk_oneshot ", " $tryset "或" $check "的规约. 据我们所知, FCSL不支持这种形式的隐藏.")
   (P "与Iris一样, Cohen等人 (2009) 也力图为并发推理提供一个最小的基础, 但他们的基础是一个幽灵堆和二状态不变式, "
      "而我们的基础是任意的幽灵PCM和单状态不变式. 这两种方法是在为不同的目标做优化. 我们的逻辑是子结构的, "
      "并且支持更有表达力的 -- 例如高阶的 -- 规约. 他们的逻辑则不是, 这使它更适合与像SMT求解器这样的自动验证工具一起使用.")
   (H3. "高阶幽灵状态" #:id "sec-9.2")
   (P "正如我们刚才所见, 一些Iris 2.0之前的逻辑, 如GPS (Turon et al., 2014) 和FCSL (Nanevski et al., 2014), "
      "像Iris 1.0一样支持用户定义的幽灵状态. 然而, 这些逻辑都局限于一阶的幽灵状态, 因为幽灵状态的结构是在逻辑被实例化之前就定义并固定下来的.")
   (P "其他先前的工作使用了一种可以被认为涉及二阶幽灵状态的模型, 例如为了论证它们对动态分配的锁 (Gotsman et al., 2007; "
      "Hobor et al., 2008; Buisse et al., 2011), 区域 (Svendsen &amp; Birkedal, 2014) 或不变式 (Jung et al., 2015) 的使用的合理性. "
      "然而, 这种幽灵状态具有固定的结构, 而不是像相机这样的泛型代数结构的一个实例.")
   (P "在一些Iris 2.0之前的逻辑中, 尽管幽灵状态的结构是固定的, 它有时也可以被巧妙地改造, 以支持一系列证明模式. 例如, "
      "Dodds等人 (2016) 表明, iCAP逻辑 (Svendsen &amp; Birkedal, 2014) 内建的" (Q "协议") "机制可以被改作他用, 以编码命名命题 ("
      (Ref "sec-3.3") "), 而这是它原本并未打算提供的功能. 然而, 这种编码多少有些人为, 必须直接诉诸iCAP的模型来验证, "
      "并且无法推广到支持Iris 2.0 (Jung et al., 2016) 中所引入的一般的高阶幽灵状态.")
   (P "Verified Software Toolchain (VST) (Appel, 2014) 是另一个在资源种类上泛型的逻辑. 它应用" (Q "间接理论")
      " (Hobor et al., 2010) 来求解与" (Ref "sec-4") "中的方程" (RN "iris")
      "非常相似的递归域方程. 尽管VST已被证明支持特定形式的二阶幽灵状态, 但目前还不清楚间接理论与基于COFE的范畴论方法究竟相比如何. "
      "我们相信VST有可能被推广, 以Iris 2.0的方式支持更一般的高阶幽灵状态. 值得注意的是, VST有一种与老化 (步索引) "
      "相容的类PCM结构的概念, 它似乎大致对应于相机.")
   (H3. "PCM的推广" #:id "sec-9.3")
   (P "在先前的工作中, 已经有若干种PCM的推广被提出, 它们具有" (Q "多个单位元") "或者包含一个" (Q "可复制的核") "的概念.")
   (P "Dockins等人 (2009) 引入了" (Q "多单位元分离代数") ", 与PCM不同, 它只要求对任何元素" $a "都存在一个可能各不相同的单位元"
      $u_a ", 满足" (&= (&d* $u_a $a) $a) ". 多单位元分离代数与RA之间的一个显著区别是, 我们把幺半群运算" $d* "和核" (Core $hole)
      "表示为函数, 而他们把这些运算表示为关系. 像我们这样把这些运算当作函数来对待, 使得我们可以进行等式推理, 这使得进行证明更为方便.")
   (P "(可复制的) 核这一术语改编自Pottier, 他在" (Q "单调分离代数") "的上下文中引入了它 (Pottier, 2013). 然而, Pottier的核的公理, "
      "以及其他工作中相关概念的公理 (Turon et al., 2014; Appel, 2014), 与我们的RA概念的公理有些不同. "
      "一些共同的性质出现在这些工作中的大多数之中 (或作为公理, 或作为可容许规则): 核必须产生一个单位元 (" (RN "ra-core-id")
      "), 是幂等的 (" (RN "ra-core-idem") "), 并且是一个同态, 即与复合相容: " (&= (Core (&d* $a $b)) (&d* (Core $a) (Core $b)))
      ". 最后一个性质比我们的单调性公理 (" (RN "ra-core-mono") ") 更强, 因此RA的公理比先前工作所要求的更弱. 事实上, RA是严格更弱的: "
      "我们最重要的RA构造之一, 即状态转移系统 (STS), "
      "{原注: STS的RA, 以及表明其核不是同态的例子, 在我们的技术附录 (Iris Team, 2017) 中有描述.} "
      "具有一个不是同态的核. 这表明, 像先前的工作那样要求核是一个同态, 会排除掉有用的实例.")
   (P "另一个区别在于, 我们的核可以是部分的, 而在先前的工作中它总是一个全函数. 正如" (Ref "sec-3.1")
      "中所讨论的, 部分的核使得从像和这样更简单的构造来复合RA变得更容易.")
   (P "最后, Bizjak和Birkedal (2017) 已经表明, 我们的核的概念恰好就是获得一个性质良好的持续命题概念所需要的东西.")
   (H3. "最小基础逻辑" #:id "sec-9.4")
   (P "在缓解最先进的分离逻辑的模型构造的困难方面, 最值得注意的尝试是Svendsen和Birkedal关于iCAP逻辑的工作 (2014). "
      "他们在树拓扑斯的内部逻辑中定义了iCAP逻辑的模型, 这个内部逻辑包含一个later联结词, 用来以抽象的方式推理步索引, "
      "即步索引不会显式地出现在逻辑联结词在模型中的解释里. 然而, 他们的Hoare三元组模型仍然涉及显式的资源管理, 而我们的不涉及.")
   (P "在另一个极端上, 已经有一些工作在并发分离逻辑中编码二元逻辑关系 (Dreyer et al., 2010; Turon et al., 2013; "
      "Krogh-Jespersen et al., 2017; Krebbers et al., 2017b). 这些对二元逻辑关系的编码依赖于一个外围的分离逻辑, "
      "这个分离逻辑已经包含了大量高层次的概念, 如最弱前条件和视图转移. 与此相对, 我们的目标恰恰是用更简单的术语来定义这些概念.")
   (P "FCSL (Sergey et al., 2015) 采取了与我们的基础逻辑相反的方法. 为了便于在证明助手中推理程序, 他们尽可能地避免在分离逻辑中推理, "
      "而主要在外围逻辑 (在他们的情况下是Coq的逻辑) 中推理. 这要求模型尽可能地保持简单; 特别地, FCSL不使用步索引. "
      "因此, 他们不支持非直谓的不变式, 而我们相信这是Iris的一个重要特性. 例如, 为非直谓类型系统建模 (Krebbers et al., 2017b) "
      "或者为一个可重入的事件循环库建模 (Svendsen &amp; Birkedal, 2014) 都需要它们. 此外, 正如我们在最近的工作 (Krebbers et al., 2017b) "
      "中所表明的, 实际上我们可以在Coq中方便地在分离逻辑里推理, 所以我们的模型的额外复杂性对于我们逻辑的使用者来说几乎是不可见的.")
   (P "Verified Software Toolchain (VST) (Appel, 2014) 是一个框架, 它提供了在Coq中构造带有非直谓不变式支持的复杂高阶分离逻辑的机制. "
      "然而, VST不是一个逻辑, 因此它并不对步索引和资源进行抽象. 因此, 在VST中定义一个程序逻辑仍然需要大量地手动管理这些细节, "
      "而在Iris基础逻辑中定义程序逻辑时这些细节都被抽象掉了. 使用VST构建的逻辑通常为其目的固定一个特定的幽灵状态, "
      "并为这个特定的幽灵状态提供原始规则, 而Iris的设计是让这样的证明规则在单独一个逻辑之内从少数几条基本证明规则导出. "
      "因此, 使用不同幽灵状态的Iris证明可以安全地复合 (" (Ref "sec-3.2") "), 而在不同的VST逻辑中进行的证明未必能够互操作. "
      "此外, VST迄今为止只在顺序推理和粗粒度 (基于锁的) 并发 (Beringer et al., 2014) 的上下文中得到过展示, "
      "而Iris的重点是细粒度的并发.")
   (H3. "仿射与线性分离逻辑" #:id "sec-9.5")
   (P "正如我们在" (Ref "sec-2") "中指出的, Iris是一个仿射的分离逻辑, 意思是我们总是可以丢弃资源 -- 即所有资源都可以被使用至多一次. "
      "形式地说, 这意味着对于每个命题" $P "和" $Q ", 我们有:"
      "{原注: 这由" $True "是分离合取的单位元这一事实得出.} "
      (MB (Laws (list (&* $P $Q) $vdash $P (RLabel "(sep-affine)")))))
   (P "享有上面这条规则的分离逻辑常常被称为" (Q "直觉主义的") ", 因为它们不容许排中律 ("
      (&vdash $True (&disj $P (: $neg $P))) "): 由排中律和" (RN "sep-affine") "可以证明分离合取是退化的, 即对任何" $P "和" $Q "都有"
      (&<=> (&conj $P $Q) (&* $P $Q)) ". 反过来, 不享有规则" (RN "sep-affine") "的分离逻辑常常被称为" (Q "经典的") "或"
      (Q "线性的") ", 因为资源应该被恰好使用一次.")
   (P "读者当然可能会好奇, 为什么Iris是仿射/直觉主义的, 而不是线性/经典的. 这有多种原因:"
      (Ul (Li "包含later模态的逻辑即使是线性的也不容许排中律: 由排中律和L&ouml;b归纳可以证明" $later "是退化的, 即对任何" $P "都有"
              (&<=> (Later $P) $True) ".")
          (Li "线性分离逻辑的传统优势在于对资源更精确的追踪: 不能丢弃资源使我们能够推理资源泄漏的不存在性. 例如, "
              "在传统的经典分离逻辑中, 可以保证已分配的内存都已被释放, 因为我们不能丢弃指向谓词" (&\|-> $ell $v)
              ". 然而, 据我们所知, 对于任何现存的细粒度并发逻辑 (Nanevski et al., 2014; Svendsen &amp; Birkedal, 2014; "
              "da Rocha Pinto et al., 2014), 这一性质都从未被证明过. 此外, 对于带有非直谓不变式的逻辑 (Hobor et al., 2008; "
              "Svendsen &amp; Birkedal, 2014), 尽管它们是线性的, 却有可能把一个不变式存储在" (Q "它自身之中")
              ", 进而有可能泄漏不变式以及它们所包含的所有资源. 因此, 在这些逻辑中, 就追踪资源泄漏而言, 人们并没有从线性性中形式地获得任何东西.")))
   (P "尽管如此, 即使在非直谓的并发分离逻辑中推理时, 线性性也可能是有用的, 例如用来确立精化性质 (Tassarotti et al., 2017), "
      "或者用资源来管理义务 (Bizjak et al., 2018).")
   (H2. "Iris正在进行的和未来的发展" #:id "sec-10")
   (P "在本文中, 我们试图从头开始描绘一幅当今Iris的全面图景, 但这当然不是这一主题的定论. Iris框架在不断地发展之中, "
      "尽管我们并不预期我们所介绍的Iris的基础会有重大的变化, 但我们一直在积极地探索若干扩展, 它们将进一步拓宽Iris的一般性和表达能力.")
   (P "首先, 我们正在探索把线性资源 (" (Ref "sec-9.5") ") 纳入Iris的方式. 我们希望找到Iris的一个合适的推广, "
      "使得Iris的使用者能够控制哪些资源是仿射的, 哪些是线性的, 其思路类似于Cao等人 (2017) 最近的工作. "
      "此外, 我们希望确定需要对非直谓不变式施加哪些限制, 才能使Iris被用来推理资源泄漏的不存在性.")
   (P "在线性性之外, 我们还试验了为那些不依赖于任何资源 (甚至是可复制的资源) 的断言添加一个新的" (Q "朴素模态")
      ". 这样的" (Q "朴素") "断言与更新模态结合时享有更强的证明规则 (Timany et al., 2018). "
      "我们一直在推广我们的Coq基础设施, 即交互式证明模式 (Krebbers et al., 2017b), 以处理更多种类的逻辑 (Krebbers et al., 2018), "
      "这带来了Iris模型的一个更模块化的定义. 最后, 我们以两种方式扩展了最弱前条件: 支持推理可能会卡住的程序, "
      "这在与不可信代码交互的应用中很有用 (Swasey et al., 2017); 以及支持推理完全的程序正确性.")
   (H2 "致谢")
   (P "本研究部分得到了欧洲研究理事会 (ERC) 为" (Q "RustBelt") "项目提供的整合者资助 (Consolidator Grant) 的支持, "
      "该资助来自欧盟地平线2020框架计划 (资助协议编号683289); 并得到了丹麦独立研究理事会自然科学部 (FNU) 的ModuRes Sapere Aude高级资助的支持.")
   (P "我们感谢Philippa Gardner提供的有益反馈, 以及Rose Hoberman的编辑建议. 我们也非常感谢所有为Iris框架的开发, 实现和应用做出贡献的人.")
   (H2 "利益冲突")
   (P "无.")

   (H2 "参考文献")
   (Ul
     (Li "America, Pierre, &amp; Rutten, Jan. (1989). Solving reflexive domain equations in a category of complete metric spaces. " (I "Journal of Computer and System Sciences") ", " (B "39") "(3), 343–375.")
     (Li "Appel, Andrew W. (2001). Foundational proof-carrying code. " (I "Pages 247–256 of: LICS") ".")
     (Li "Appel, Andrew W. (ed). (2014). " (I "Program Logics for Certified Compilers") ". Cambridge University Press.")
     (Li "Appel, Andrew W., &amp; McAllester, David. (2001). An indexed model of recursive types for foundational proof-carrying code. " (I "TOPLAS") ", " (B "23") "(5), 657–683.")
     (Li "Appel, Andrew W., Melliès, Paul-André, Richards, Christopher, &amp; Vouillon, Jérôme. (2007). A very modal model of a modern, major, general type system. " (I "Pages 109–122 of: POPL") ".")
     (Li "Ashcroft, Edward A. (1975). Proving assertions about parallel programs. " (I "Journal of Computer and System Sciences") ", " (B "10") "(1), 110–135.")
     (Li "Beringer, Lennart, Stewart, Gordon, Dockins, Robert, &amp; Appel, Andrew W. (2014). Verified compilation for shared-memory C. " (I "Pages 107–127 of: ESOP") ". LNCS, vol. 8410.")
     (Li "Birkedal, Lars, Støvring, Kristian, &amp; Thamsborg, Jacob. (2010). The category-theoretic solution of recursive metric-space equations. " (I "TCS") ", " (B "411") "(47), 4102–4122.")
     (Li "Birkedal, Lars, Møgelberg, Rasmus Ejlers, Schwinghammer, Jan, &amp; Støvring, Kristian. (2011). First steps in synthetic guarded domain theory: step-indexing in the topos of trees. " (I "Pages 55–64 of: LICS") ".")
     (Li "Bizjak, Aleš, &amp; Birkedal, Lars. (2017). On models of higher-order separation logic. " (I "MFPS") ".")
     (Li "Bizjak, Aleš, Gratzer, Daniel, Krebbers, Robbert, &amp; Birkedal, Lars. (2018). " (I "Iron: Managing obligations in higher-order concurrent separation logic") ". Draft.")
     (Li "Bornat, Richard, Calcagno, Cristiano, O’Hearn, Peter W., &amp; Parkinson, Matthew J. (2005). Permission accounting in separation logic. " (I "Pages 259–270 of: POPL") ".")
     (Li "Boyland, John. (2003). Checking interference with fractional permissions. " (I "Pages 55–72 of: SAS") ". LNCS, vol. 2694.")
     (Li "Brookes, Stephen. (2007). A semantics for concurrent separation logic. " (I "TCS") ", " (B "375") "(1–3), 227–270.")
     (Li "Buisse, Alexandre, Birkedal, Lars, &amp; Støvring, Kristian. (2011). Step-indexed Kripke model of separation logic for storable locks. " (I "ENTCS") ", " (B "276") ", 121–143.")
     (Li "Cao, Qinxiang, Cuellar, Santiago, &amp; Appel, Andrew W. (2017). Bringing order to the separation logic jungle. " (I "Pages 190–211 of: APLAS") ". LNCS, vol. 10695.")
     (Li "Cohen, Ernie, Alkassar, Eyad, Boyarinov, Vladimir, Dahlweid, Markus, Degenbaev, Ulan, Hillebrand, Mark, Langenstein, Bruno, Leinenbach, Dirk, Moskal, Michał, Obua, Steven, Paul, Wolfgang, Pentchev, Hristo, Petrova, Elena, Santen, Thomas, Schirmer, Norbert, Schmaltz, Sabine, Schulte, Wolfram, Shadrin, Andrey, Tobies, Stephan, Tsyban, Alexandra, &amp; Tverdyshev, Sergey. (2009). Invariants, modularity, and rights. " (I "Pages 43–55 of: PSI") ". LNCS, vol. 5947.")
     (Li "da Rocha Pinto, Pedro, Dinsdale-Young, Thomas, &amp; Gardner, Philippa. (2014). TaDA: A logic for time and data abstraction. " (I "Pages 207–231 of: ECOOP") ". LNCS, vol. 8586.")
     (Li "Di Gianantonio, Pietro, &amp; Miculan, Marino. (2002). A unifying approach to recursive and co-recursive definitions. " (I "Pages 148–161 of: TYPES") ". LNCS, vol. 2646.")
     (Li "Dijkstra, Edsger W. (1975). Guarded commands, nondeterminacy and formal derivation of programs. " (I "CACM") ", " (B "18") "(8), 453–457.")
     (Li "Dinsdale-Young, Thomas, Gardner, Philippa, &amp; Wheelhouse, Mark J. (2010a). Abstraction and refinement for local reasoning. " (I "Pages 199–215 of: VSTTE") ". LNCS, vol. 6217.")
     (Li "Dinsdale-Young, Thomas, Dodds, Mike, Gardner, Philippa, Parkinson, Matthew J., &amp; Vafeiadis, Viktor. (2010b). Concurrent abstract predicates. " (I "Pages 504–528 of: ECOOP") ". LNCS, vol. 6183.")
     (Li "Dinsdale-Young, Thomas, Birkedal, Lars, Gardner, Philippa, Parkinson, Matthew J., &amp; Yang, Hongseok. (2013). Views: Compositional reasoning for concurrent programs. " (I "Pages 287–300 of: POPL") ".")
     (Li "Dockins, Robert, Hobor, Aquinas, &amp; Appel, Andrew W. (2009). A fresh look at separation algebras and share accounting. " (I "Pages 161–177 of: APLAS") ". LNCS, vol. 5904.")
     (Li "Dodds, Mike, Feng, Xinyu, Parkinson, Matthew J., &amp; Vafeiadis, Viktor. (2009). Deny-guarantee reasoning. " (I "Pages 363–377 of: ESOP") ". LNCS, vol. 5502.")
     (Li "Dodds, Mike, Jagannathan, Suresh, Parkinson, Matthew J., Svendsen, Kasper, &amp; Birkedal, Lars. (2016). Verifying custom synchronization constructs using higher-order separation logic. " (I "TOPLAS") ", " (B "38") "(2), 4:1–4:72.")
     (Li "Dreyer, Derek, Neis, Georg, Rossberg, Andreas, &amp; Birkedal, Lars. (2010). A relational modal logic for higher-order stateful ADTs. " (I "Pages 185–198 of: POPL") ".")
     (Li "Feng, Xinyu. (2009). Local rely-guarantee reasoning. " (I "Pages 315–327 of: POPL") ".")
     (Li "Feng, Xinyu, Ferreira, Rodrigo, &amp; Shao, Zhong. (2007). On the relationship between concurrent separation logic and assume-guarantee reasoning. " (I "Pages 173–188 of: ESOP") ". LNCS, vol. 4421.")
     (Li "Frumin, Dan, Krebbers, Robbert, &amp; Birkedal, Lars. (2018). ReLoC: A mechanised relational logic for fine-grained concurrency. " (I "Pages 442–451 of: LICS") ".")
     (Li "Fu, Ming, Li, Yong, Feng, Xinyu, Shao, Zhong, &amp; Zhang, Yu. (2010). Reasoning about optimistic concurrency using a program logic for history. " (I "Pages 388–402 of: CONCUR") ". LNCS, vol. 6269.")
     (Li "Garillot, François, Gonthier, Georges, Mahboubi, Assia, &amp; Rideau, Laurence. (2009). Packaging mathematical structures. " (I "Pages 327–342 of: TPHOLs") ". LNCS, vol. 5674.")
     (Li "Gotsman, Alexey, Berdine, Josh, Cook, Byron, Rinetzky, Noam, &amp; Sagiv, Mooly. (2007). Local reasoning about storable locks and threads. " (I "Pages 19–37 of: APLAS") ". LNCS, vol. 4807.")
     (Li "Hobor, Aquinas, Appel, Andrew W., &amp; Zappa Nardelli, Francesco. (2008). Oracle semantics for concurrent separation logic. " (I "Pages 353–367 of: ESOP") ". LNCS, vol. 4960.")
     (Li "Hobor, Aquinas, Dockins, Robert, &amp; Appel, Andrew W. (2010). A theory of indirection via approximation. " (I "Pages 171–184 of: POPL") ".")
     (Li "Iris Team. (2017). " (I "The Iris documentation and Coq development") ". Available on the Iris project website at: " (Href "http://iris-project.org" "http://iris-project.org") ".")
     (Li "Ishtiaq, Samin S., &amp; O’Hearn, Peter W. (2001). BI as an assertion language for mutable data structures. " (I "Pages 14–26 of: POPL") ".")
     (Li "Jensen, Jonas Braband, &amp; Birkedal, Lars. (2012). Fictional separation logic. " (I "Pages 377–396 of: ESOP") ". LNCS, vol. 7211.")
     (Li "Jung, Ralf, Swasey, David, Sieczkowski, Filip, Svendsen, Kasper, Turon, Aaron, Birkedal, Lars, &amp; Dreyer, Derek. (2015). Iris: Monoids and invariants as an orthogonal basis for concurrent reasoning. " (I "Pages 637–650 of: POPL") ".")
     (Li "Jung, Ralf, Krebbers, Robbert, Birkedal, Lars, &amp; Dreyer, Derek. (2016). Higher-order ghost state. " (I "Pages 256–269 of: ICFP") ".")
     (Li "Jung, Ralf, Jourdan, Jacques-Henri, Krebbers, Robbert, &amp; Dreyer, Derek. (2018). RustBelt: Securing the foundations of the Rust programming language. " (I "PACMPL") ", " (B "2") "(POPL), 66:1–66:34.")
     (Li "Kaiser, Jan-Oliver, Dang, Hoang-Hai, Dreyer, Derek, Lahav, Ori, &amp; Vafeiadis, Viktor. (2017). Strong logic for weak memory: Reasoning about release-acquire consistency in Iris. " (I "Pages 17:1–17:29 of: ECOOP") ". LIPIcs, vol. 74.")
     (Li "Kock, Anders. (1970). Monads on symmetric monoidal closed categories. " (I "Archiv der Mathematik") ", " (B "21") "(1), 1–10.")
     (Li "Kock, Anders. (1972). Strong functors and monoidal monads. " (I "Archiv der Mathematik") ", " (B "23") "(1), 113–120.")
     (Li "Krebbers, Robbert, Jung, Ralf, Bizjak, Aleš, Jourdan, Jacques-Henri, Dreyer, Derek, &amp; Birkedal, Lars. (2017a). The essence of higher-order concurrent separation logic. " (I "Pages 696–723 of: ESOP") ". LNCS, vol. 10201.")
     (Li "Krebbers, Robbert, Timany, Amin, &amp; Birkedal, Lars. (2017b). Interactive proofs in higher-order concurrent separation logic. " (I "Pages 205–217 of: POPL") ".")
     (Li "Krebbers, Robbert, Jourdan, Jacques-Henri, Jung, Ralf, Tassarotti, Joseph, Kaiser, Jan-Oliver, Timany, Amin, Charguéraud, Arthur, &amp; Dreyer, Derek. (2018). MoSeL: A general, extensible modal framework for interactive proofs in separation logic. " (I "PACMPL") ", " (B "2") "(ICFP), 77:1–16:30.")
     (Li "Kripke, Saul A. (1965). Semantical analysis of intuitionistic logic I. " (I "Formal systems and recursive functions") ", 92–130.")
     (Li "Krishnaswami, Neelakantan R., Turon, Aaron, Dreyer, Derek, &amp; Garg, Deepak. (2012). Superficially substructural types. " (I "Pages 41–54 of: ICFP") ".")
     (Li "Krogh-Jespersen, Morten, Svendsen, Kasper, &amp; Birkedal, Lars. (2017). A relational model of types-and-effects in higher-order concurrent separation logic. " (I "Pages 218–231 of: POPL") ".")
     (Li "Leino, K. Rustan M. (2010). Dafny: An automatic program verifier for functional correctness. " (I "Pages 348–370 of: LPAR") ". LNCS, vol. 6355.")
     (Li "Leino, K. Rustan M., Müller, Peter, &amp; Smans, Jan. (2009). Verification of concurrent programs with Chalice. " (I "Pages 195–222 of: FOSAD") ". LNCS, vol. 5705.")
     (Li "Ley-Wild, Ruy, &amp; Nanevski, Aleksandar. (2013). Subjective auxiliary state for coarse-grained concurrency. " (I "Pages 561–574 of: POPL") ".")
     (Li "Müller, Peter, Schwerhoff, Malte, &amp; Summers, Alexander J. (2016). Viper: A verification infrastructure for permission-based reasoning. " (I "Pages 41–62 of: VMCAI") ". LNCS, vol. 9583.")
     (Li "Nakano, Hiroshi. (2000). A modality for recursion. " (I "Pages 255–266 of: LICS") ".")
     (Li "Nanevski, Aleksandar, Ley-Wild, Ruy, Sergey, Ilya, &amp; Delbianco, Germán Andrés. (2014). Communicating state transition systems for fine-grained concurrent resources. " (I "Pages 290–310 of: ESOP") ". LNCS, vol. 8410.")
     (Li "O’Hearn, Peter W. (2007). Resources, concurrency, and local reasoning. " (I "TCS") ", " (B "375") "(1), 271–307.")
     (Li "O’Hearn, Peter W., &amp; Pym, David J. (1999). The logic of bunched implications. " (I "Bulletin of Symbolic Logic") ", " (B "5") "(2), 215–244.")
     (Li "O’Hearn, Peter W., Reynolds, John C., &amp; Yang, Hongseok. (2001). Local reasoning about programs that alter data structures. " (I "Pages 1–18 of: CSL") ". LNCS, vol. 2142.")
     (Li "Parkinson, Matthew J. (2010). The next 700 separation logics - (Invited paper). " (I "Pages 169–182 of: VSTTE") ". LNCS, vol. 6217.")
     (Li "Pilkiewicz, Alexandre, &amp; Pottier, François. (2011). The essence of monotonic state. " (I "Pages 73–86 of: TLDI") ".")
     (Li "Pottier, François. (2013). Syntactic soundness proof of a type-and-capability system with hidden state. " (I "JFP") ", " (B "23") "(1), 38–144.")
     (Li "Reynolds, John C. (2000). Intuitionistic reasoning about shared mutable data structure. " (I "Pages 303–321 of: Millennial Perspectives in Computer Science") ".")
     (Li "Reynolds, John C. (2002). Separation logic: A logic for shared mutable data structures. " (I "Pages 55–74 of: LICS") ".")
     (Li "Sergey, Ilya, Nanevski, Aleksandar, &amp; Banerjee, Anindya. (2015). Mechanized verification of fine-grained concurrent programs. " (I "Pages 77–87 of: PLDI") ".")
     (Li "Sozeau, Matthieu. (2009). A new look at generalized rewriting in type theory. " (I "Journal of formalized reasoning") ", " (B "2") "(1), 41–62.")
     (Li "Svendsen, Kasper, &amp; Birkedal, Lars. (2014). Impredicative concurrent abstract predicates. " (I "Pages 149–168 of: ESOP") ". LNCS, vol. 8410.")
     (Li "Swasey, David, Garg, Deepak, &amp; Dreyer, Derek. (2017). Robust and compositional verification of object capability patterns. " (I "PACMPL") ", " (B "1") "(OOPSLA), 89:1–89:26.")
     (Li "Tassarotti, Joseph, &amp; Harper, Robert. (2018). " (I "A separation logic for concurrent randomized programs") ". Draft.")
     (Li "Tassarotti, Joseph, Jung, Ralf, &amp; Harper, Robert. (2017). A higher-order logic for concurrent termination-preserving refinement. " (I "Pages 909–936 of: ESOP") ". LNCS, vol. 10201.")
     (Li "Timany, Amin, &amp; Birkedal, Lars. (2018). " (I "Mechanized relational verification of concurrent programs with continuations") ". Draft.")
     (Li "Timany, Amin, Stefanesco, Léo, Krogh-Jespersen, Morten, &amp; Birkedal, Lars. (2018). A logical relation for monadic encapsulation of state: Proving contextual equivalences in the presence of " (Code "runST") ". " (I "PACMPL") ", " (B "2") "(POPL), 64:1–64:28.")
     (Li "Turon, Aaron, Dreyer, Derek, &amp; Birkedal, Lars. (2013). Unifying refinement and Hoare-style reasoning in a logic for higher-order concurrency. " (I "Pages 377–390 of: ICFP") ".")
     (Li "Turon, Aaron, Vafeiadis, Viktor, &amp; Dreyer, Derek. (2014). GPS: Navigating weak memory with ghosts, protocols, and separation. " (I "Pages 691–707 of: OOPSLA") ".")
     (Li "Vafeiadis, Viktor, &amp; Parkinson, Matthew J. (2007). A marriage of rely/guarantee and separation logic. " (I "Pages 256–271 of: CONCUR") ". LNCS, vol. 4703.")
     (Li "Wildmoser, Martin, &amp; Nipkow, Tobias. (2004). Certifying machine code safety: Shallow versus deep embedding. " (I "Pages 305–320 of: TPHOLs") ". LNCS, vol. 3223."))
   ))
