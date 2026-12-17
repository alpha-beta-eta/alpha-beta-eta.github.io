#lang racket
(provide thunk:formulae_as_types_control.html)
(require SMathML)
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (Cites . x*)
  (define (link n) `(a ((href ,(format "#ref~a" n))) ,(number->string n)))
  (apply Span
         (append (list "[")
                 (apply append (add-between (map (lambda (x) (list (link x))) x*) (list ", ")))
                 (list "]"))))
(define (Bib . bib*)
  (apply Ol
         (for/list ((bib (in-list bib*))
                    (i (in-naturals 1)))
           (keyword-apply Li '(#:attr*) `(((id ,(format "ref~a" i)))) bib))))
(define (Txt . x*)
  (apply : (map (lambda (x) (if (string? x) (Mtext x) x)) x*)))
(define (Tab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define $quad (Mspace #:attr* '((width "1em"))))
(define (Side . x*) (: $quad (apply Txt x*)))
(define split3 (&split 3))
(define Ap (&split 0.5))
(define (Alt . x*) (apply : (add-between x* (Mo "|"))))
(define $bnf (Mo "::="))
(define (Gram lhs . alt*) (: lhs $bnf (apply Alt alt*)))
;terms
(define (Lam x . b*) (: $lambda x $. (apply Ap b*)))
(define (Plug E M) (: E (bra0 M)))
(define $hole (bra0 (Mspace #:attr* '((width "0.3em")))))
(define (Sb M N x) (: M (bra0 (: N (Mo "/") x))))
(define (Cc M) (app $C:script M))
(define (Cc^ a M) (app (^ $C:script a) M))
(define (Ab M) (app $A:script M))
(define (Ab^ a M) (app (^ $A:script a) M))
(define (Kk M) (app $K:script M))
(define $Ks_d (_ $K:script $d))
(define (Kd M) (app $Ks_d M))
(define $c:rm (Mi "c" #:attr* '((mathvariant "normal"))))
(define $Cs_c (_ $C:script $c:rm))
(define (Ccc M) (app $Cs_c M))
(define $eval (Mi "eval"))
(define $eval_v (_ $eval $v))
(define $eval_n (_ $eval $n))
(define (Ev M) (app $eval_v M))
(define (En M) (app $eval_n M))
(define (Pair M N) (ang0 (&cm M N)))
(define $inj (Mi "inj"))
(define (Inj i M) (app (_ $inj i) M))
(define $case:rm (Mi "case"))
(define (Case M F1 F2) (appl $case:rm M F1 F2))
(define (Pi i M) (app (_ $pi i) M))
(define $V^_i (_prime $V $i))
(define $Q^_1 (_prime $Q $1))
(define $Q^_2 (_prime $Q $2))
(define (Q_ i) (_ $Q i))
;languages
(define $ISWIM (Mi "ISWIM" #:attr* '((mathvariant "normal"))))
(define $IS (Mi "IS" #:attr* '((mathvariant "normal"))))
(define $ISWIM_v (_ $ISWIM $v))
(define $ISWIM_n (_ $ISWIM $n))
(define $ISWIM_t (_ $ISWIM $t))
(define $IS_v (_ $IS $v))
(define $IS_n (_ $IS $n))
(define $IS_t (_ $IS $t))
;reductions
(define (St s) (_ $\|-> s))
(define (St* s) (_^ $\|-> s $*))
(define (St+ s) (_^ $\|-> s $+))
(define (Stk s k) (_^ $\|-> s k))
(define $St* (^ $\|-> $*))
(define $St+ (^ $\|-> $+))
(define $bv $beta_v)
(define $bn $beta_n)
(define $tbv (: $t $beta_v))
(define $tC (: $t $C:script))
(define $tA (: $t $A:script))
(define $Cs_e (_ $C:script $e))
(define (Red a s b) (: a s b))
(define (Lbl s) (@ s))
(define $->b (_ $-> $beta))
(define $->b* (_^ $-> $beta $*))
(define $->b+ (_^ $-> $beta $+))
(define $->+ (^ $-> $+))
(define $propto (Mo "&prop;"))
(define (Steps . row*)
  (apply Tab #:attr* '((columnspacing "0.5em")) "right center left" row*))
;types and logic
(define $land (Mo "&and;"))
(define $lor (Mo "&or;"))
(define-infix*
  (&land $land)
  (&lor $lor))
(define (Ng x) (: $neg x))
(define (NN x) (Ng (Ng x)))
(define (≝ a b) (: a $def= b))
(define (All x a) (: $forall x $. a))
(define (Ex x a) (: $exists x $. a))
(define (Ty x a) (^ x a))
(define $a1 $alpha_1)
(define $a2 $alpha_2)
(define $ai $alpha_i)
(define Σ_1 (_ Σ $1))
(define Σ_2 (_ Σ $2))
(define Σ_i (_ Σ $i))
(define $bot_c (_ $bottom $c))
(define $bot_e (_ $bottom $e))
(define (Vd S G a) (: G (_ $vdash S) a))
(define (Vd0 S a) (: (_ $vdash S) a))
(define (Star a) (^ a $*))
(define (Plus a) (^ a $+))
(define (Ar* a) (&-> (@ (&-> (Star a) $o)) $o))
(define (Ar+ a) (&-> (@ (&-> (Plus a) $o)) $o))
;derivations
(define (&rull label . x*)
  (: (apply &rule x*) label))
(define (Dv d j)
  (Mfrac #:attr* '((linethickness "0") (displaystyle "true")) d j))
(define (Stack . x*)
  (apply Tab #:attr* '((rowspacing "0.2em")) "center" (map list x*)))
(define (Dis a) (bra0 a))
;cps
(define (Ov x)
  (Mover #:attr* '((accent "true")) x (Mo "&OverBar;" #:attr* '((stretchy "true")))))
(define (Ov2 x) (Ov (Ov x)))
(define $circ (Mo "&#8728;"))
(define (Ci x) (^ x $circ))
(define (Hs M) (: (Mo "#") M))
(define (OH M) (Ov2 (Hs M)))
(define (Cl M V) (: M $: V))
(define (Psi V) (app Ψ V))
(define $J:rm (Mi "J"))
(define (Jv V) (app $J:rm V))
(define (Eqns . row*)
  (apply Tab "right center left" row*))
(define (Case* . x*) (apply P (B (car x*)) " " (cdr x*)))
(define (thunk:formulae_as_types_control.html)
  (parameterize ([local-entry? #f])
  (TnTmPrelude
   #:title "一种公式即类型的控制概念"
   #:css "styles.css"
   (H1. "一种公式即类型的控制概念")
   (P "Timothy G. Griffin (Rice University计算机科学系). 原文标题为"
      (Q "A Formulae-as-Types Notion of Control")
      ", 发表于POPL 1990 (Proceedings of the 17th ACM SIGPLAN-SIGACT Symposium on "
      "Principles of Programming Languages), 1990年1月. "
      "{原注: 本工作部分得到了DARPA资助CCR-87-20277的支持. 作者现在的地址: "
      "Departamento de Ci&ecirc;ncia da Computa&ccedil;&atilde;o, IMECC &ndash; UNICAMP, "
      "Caixa Postal 6065, 13801 Campinas SP, Brazil. email: griffin@bruc.ansp.br}")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("formulae-as-types / propositions-as-types correspondence" "公式即类型 / 命题即类型对应")
     ("Curry/Howard isomorphism" "Curry/Howard同构")
     ("constructive / classical logic" "构造逻辑 / 经典逻辑")
     ("implicational logic / minimal logic" "推出逻辑 / 极小逻辑")
     ("computational content" "计算内容")
     ("current continuation / control context" "当前延续 / 控制上下文")
     ("first-class labels and jumps" "第一级标签与跳转")
     ("procedural abstraction" "过程抽象")
     ("abort / control (operators)" "中止 / 控制 (算子)")
     ("evaluation context / hole" "求值上下文 / 洞")
     ("context rewrite rule" "上下文重写规则")
     ("left reduction" "左归约")
     ("capture-avoiding substitution" "避免捕获的代换")
     ("natural deduction / derivation" "自然演绎 / 推导")
     ("(un)discharged assumption" "(未)解除的假设")
     ("double negation elimination" "双重否定消除")
     ("law of the excluded middle" "排中律")
     ("pairing / projection / injection / analysis by cases" "配对 / 投影 / 注入 / 分情况分析")
     ("returning / jumping expression" "返回表达式 / 跳转表达式")
     ("(weak) existential type / universal type" "(弱)存在类型 / 全称类型")
     ("embedding" "嵌入")
     ("bookkeeping redex" "簿记可约式")
     ("top-level" "顶层")
     ("downward / upward / rightward context switch" "向下 / 向上 / 向右上下文切换")
     ("strongly normalizing" "强正规化的"))
    'align "center")
   (H2 "摘要")
   (P "编程语言Scheme包含控制构造" (Code "call/cc") ", 它允许访问当前延续 (当前控制上下文). "
      "这实际上为Scheme提供了第一级标签与跳转. 我们表明, 众所周知的公式即类型对应, "
      "也就是把公式" $alpha "的构造性证明与类型为" $alpha "的程序联系起来的对应, "
      "可以推广到带类型的Idealized Scheme. 这一对应令人惊讶之处在于, 它把" (Em "经典")
      "证明与带类型的程序联系了起来. 计算上有意义的" (Q "经典程序") " -- "
      "即类型为" $alpha "的程序, 其中" $alpha "经典地成立, 但不是构造性地成立 -- "
      "的存在性, 通过用标准的经典定义来定义合取, 析取和存在类型来说明. "
      "我们还证明了Idealized Scheme中带类型的项的所有求值都是有穷的.")
   (H2. "引言" #:id "sec-intro")
   (P "公式即类型对应 " (Cites 10 18 8) ", 也称为命题即类型对应或Curry/Howard同构, "
      "把公式" $alpha "的构造性证明与类型为" $alpha "的程序联系起来. "
      "这一对应一直局限于构造逻辑, 因为人们普遍认为, 一般而言经典证明缺乏计算内容. "
      "然而, 本文表明公式即类型对应" (Em "能够") "以一种计算上有意义的方式推广到经典逻辑. "
      "我们将表明, 当计算的概念被推广为包含对当前控制上下文的显式访问时, 经典证明是具有计算内容的.")
   (P "这种计算概念见于编程语言Scheme " (Cites 16) ", 它包含控制构造" (Code "call/cc")
      " {原注: " (Code "call/cc") "是" (Code "call-with-current-continuation")
      "的缩写.}, 提供了对当前延续 (当前控制上下文) 的访问. "
      "这实际上为Scheme提供了第一级标签与跳转, 并使得程序可以比纯函数式程序更加高效. "
      "本文给出的公式即类型对应基于" (Em "Idealized Scheme") "的一个带类型的版本 -- "
      "Idealized Scheme是一个包含类似于" (Code "call/cc") "的算子" $C:script
      "的带类型的ISWIM -- 它由Felleisen等人 " (Cites 3 2 4) " 为推理Scheme程序而开发.")
   (P "第" (Ref "sec-iswim") "章回顾ISWIM, 以及它到带有Felleisen等人的控制算子" $C:script
      "的Idealized Scheme (IS) 的扩展. 粗略地说, " (Cc $M)
      "的求值会抛弃当前控制上下文, 并把" $M "应用于这个上下文的一个过程抽象.")
   (P "第" (Ref "sec-types") "章给出Idealized Scheme的一个带类型的版本, "
      "以及带类型的项与经典推出逻辑的自然演绎证明之间的公式即类型对应. "
      "类型包括类型" $bottom ", 它对应于命题" (Q "假") ". 类型" (&-> $alpha $bottom)
      "简写为" (Ng $alpha) " (" (Q "非" $alpha) "). " $C:script "的应用的类型如下确定. "
      "若" $M "的类型为" (NN $alpha) ", 则" (Cc $M) "的类型为" $alpha
      ". 这条规则对应于消去双重否定的经典推理规则.")
   (P "第" (Ref "sec-conj") "章展示了存在计算上有意义的类型为" $alpha "的带类型IS程序, 其中"
      $alpha "经典地成立, 但不是构造性地成立. 我们将表明, "
      "如果用标准的经典定义来定义合取, 析取和存在类型, 那么配对, 投影, "
      "注入和分情况分析这些运算都可以用" $C:script "来定义.")
   (P "定义经典逻辑有许多等价的方式. 例如, 经典逻辑常常通过向构造逻辑添加排中律"
      (&lor $alpha (Ng $alpha)) "来定义, 以代替双重否定消除. 第" (Ref "sec-em")
      "章表明, 可以给排中律一种操作解释, 它在计算上与" $C:script "的操作解释等价.")
   (P "第" (Ref "sec-cps") "章表明, 众所周知的cps (延续传递风格) 变换对应于从经典逻辑到构造逻辑的一个嵌入. 第"
      (Ref "sec-finite") "章使用一个修改过的cps变换来证明良类型的IS程序的所有求值都是有穷的.")
   (H2. "从ISWIM到Idealized Scheme" #:id "sec-iswim")
   (P "本章回顾Landin的ISWIM的定义, 以及它到Idealized Scheme (IS) 的扩展. "
      "我们给出ISWIM的两个版本: 一个按值调用的版本, 记作" $ISWIM_v
      ", 以及一个按名调用的版本, 记作" $ISWIM_n ". 这两个ISWIM分别产生Idealized Scheme的按值调用版本和按名调用版本, 记作"
      $IS_v "和" $IS_n ".")
   (H3. "按值调用")
   (P "Landin的ISWIM " (Cites 11 12) " 是一个按值调用的语言, 其核心句法由" $lambda "演算的表达式构成,"
      (MB (Gram $N $x (Ap $N $N) (Lam $x $N)))
      "其中" $x "取遍一个无穷的变量集合. ISWIM的操作语义由Landin用SECD机来定义. Plotkin "
      (Cites 14) " 表明这一定义等价于 {原注: 本文忽略常量及其求值.} (部分) 函数" $eval_v ":"
      (Ol (Li (&= (Ev $V) $V) ",")
          (Li (&= (Ev (Ap $M $N)) (Ev (Sb $Q $V $x))) ", 若" (&= (Ev $M) (Lam $x $Q))
              "且" (&= (Ev $N) $V) ".")))
   (P "每个" $V "代表一个" (Em "值") ", 其中值被定义为变量或" $lambda "抽象. 在本文中, 元变量"
      (&cm $V $V_1 $V_2 $..h) "总是取遍值. 记号" (Sb $M $N $x) "表示通常的避免捕获的代换, 即用"
      $N "代换" $M "中" $x "的所有自由出现. 我们将使用记号" $ISWIM_v
      "表示这个按值调用的ISWIM, 以区别于下面定义的按名调用版本" $ISWIM_n ".")
   (P "形如" (Ap (@ (Lam $x $M)) $V) "的表达式称为" $bv "可约式. 函数" $eval_v
      "产生的结果等价于反复归约不在" $lambda "抽象作用域之内的最左最外" $bv
      "可约式所得的结果. Felleisen等人 " (Cites 3 4) " 用" (Em "求值上下文")
      "形式化了这一求值顺序. ISWIM的求值上下文" $E "归纳地定义为"
      (MB (Gram $E $hole (Ap $E $N) (Ap $V $E)) ",")
      "其中" $hole "表示一个" (Q "洞") ". 若" $E "是一个求值上下文, 则" (Plug $E $M)
      "表示把" $M "放进" $E "的洞中所得的项. 不难证明, 任何闭项" $M "要么是一个值, 要么能以"
      (Em "唯一") "的方式写成" (&= $M (Plug $E $R)) ", 其中" $R "是一个" $bv "可约式. 此外, "
      $R "是" $M "中不在" $lambda "抽象之内的最左最外" $bv "可约式. 记号" (: $M $propto (Plug $E $R))
      "表示" (Plug $E $R) "就是" $M "的这个唯一表示. 例如, 若" (&= $E_0 (Ap (@ (Lam $x $M)) $hole))
      "且" (&= $E_1 $hole) ", 则"
      (MB (: (&= (Ap (@ (Lam $x $M)) $V) (Plug $E_0 $V)) $propto (Plug $E_1 (Ap (@ (Lam $x $M)) $V))) ".")
      "{译注: 原文此处两处把" (Lam $x $M) "误写作" (Q "λx, M") ", 已改正.}")
   (P "任何非值的项都能唯一地表示为一个求值上下文与一个" $bv "可约式, 由此产生上下文重写规则"
      (MBL (Lbl (St $bv)) (Red (Plug $E (Ap (@ (Lam $x $M)) $V)) (St $bv) (Plug $E (Sb $M $V $x))) ",")
      "它用求值上下文表达了Plotkin的左归约" (Mover $v $->)
      ". 自反传递闭包" (St* $bv) "可以作为" $ISWIM_v "的一种抽象操作语义, 因为它与" $eval_v "等价.")
   ((Theorem #:id "thm-1")
    (B "[Plotkin " (Cites 14) " 中的定理4] ")
    (&= (Ev $M) $V) "当且仅当" (Red $M (St* $bv) $V)
    ". {译注: 原文此处的引用编号缺失, 写作" (Q "Plotkin??") ".}")
   (P "一个" $ISWIM_v "项" $M (Em "求值为") $V ", 当且仅当" (Red $M (St* $bv) $V) ".")
   (P "求值上下文的记号清楚地刻画了在一个项的求值过程中其子项被求值的方式. (记号"
      (Stk $bv $k) "表示对" (St $bv) "规则的" $k "重应用.)")
   ((Lemma #:id "lem-2")
    (Ol (Li "若" (Red (Plug $E $M) (Stk $bv $k) (Plug $E $N)) ", 则" (Red $M (Stk $bv $k) $N) ".")
        (Li "若" (Red (Plug $E $M) (St* $bv) $V) ", 则存在一个值" $V_0 "使得"
            (: (Plug $E $M) $St* (Plug $E $V_0) (St* $bv) $V) ".")))
   (P "因此, 在一个求值序列"
      (MB (: $M_0 (St $bv) $M_1 (St $bv) $..c (St $bv) $M_i (St $bv) $..c))
      "中的任一点" $i ", 若对于某个非值" $N "有" (&= $M_i (Plug $E $N)) ", 则" $E "必须"
      (Q "等待") $N "求值为一个值, 然后求值序列才能继续进行涉及" $E "的子项的计算. 也就是说, "
      $E "代表" (Em "在" $N "求值之后剩下要做的计算") ". 上下文" $E "称为" $N "在求值序列中这一点上的"
      (Em "延续") " (或" (Em "控制上下文") "). 我们将在下面看到, 求值上下文的记号使得我们能够简洁地刻画操纵延续的算子的操作语义 "
      "(事实上, 这正是它原本的用途 " (Cites 3 2 4 1) ").")
   (P "编程语言Scheme " (Cites 16) " 包含" (Code "call/cc")
      ", 这是一个控制构造, 它为程序提供了对一个代表当前延续 (当前控制上下文) 的过程抽象的直接访问. "
      "Felleisen等人 " (Cites 3 2 4 1) " 提出了ISWIM的一个扩展, 称为Idealized Scheme"
      " {原注: 本文只处理Idealized Scheme中不含赋值的子语言.}, 或IS, "
      "它包含两个操纵控制上下文的构造. IS表达式通过如下扩展ISWIM的文法来定义:"
      (MB (: $N $bnf (Alt $..c (Ab $N) (Cc $N))) ".")
      "算子" $A:script "和" $C:script "分别称为" (Em "中止") "和" (Em "控制")
      ". 在IS中, 任何闭项" $M "要么是一个值, 要么能以唯一的方式写成" (&= $M (Plug $E $R))
      ", 其中" $R "要么是一个" $bv "可约式, 要么" (&= $R (Ab $N)) ", 要么" (&= $R (Cc $N)) ".")
   (P "非形式地说, " (Ab $M) "的求值会丢弃当前控制上下文, 并继续对" $M
      "求值. 这由一条上下文重写规则表达 (其中求值上下文的定义以显然的方式扩展到了IS表达式):"
      (MBL (Lbl (St $A:script)) (Red (Plug $E (Ab $M)) (St $A:script) $M)))
   (P (Cc $M) "的操作语义可以非形式地描述如下. 与" $A:script "一样, " (Plug $E (Cc $M))
      "的求值会抛弃控制上下文" $E ". 然后把项" $M "应用于被抛弃的控制上下文的一个过程抽象. "
      "如果在任意上下文" $E_1 "中以一个值" $V "调用这个过程, 那么" $E_1 "被抛弃, 求值从"
      (Plug $E $V) "处恢复. 这由如下规则表达,"
      (MBL (Lbl (St $C:script)) (Red (Plug $E (Cc $M)) (St $C:script) (Ap $M (Lam $z (Ab (Plug $E $z))))) "."))
   (P "算子" $A:script "可以用" $C:script "定义为"
      (MB (≝ (Ab $M) (Cc (Lam $d $M))) ",")
      "其中" $d "是一个不在" $M "中自由出现的哑变量, 因为"
      (MB (deriv0 (Plug $E (Ab $M))
                  $= (Plug $E (Cc (Lam $d $M)))
                  (St $C:script) (Ap (@ (Lam $d $M)) (Lam $z (Ab (Plug $E $z))))
                  (St $bv) $M)))
   (P "因此, " (Ab $M) "将被当作一个导出构造, 而规则" (St $bv) "和" (St $C:script)
      "将被当作定义IS的操作语义的规则. 记号" (St $u) "表示这两条求值规则的并.")
   (P $C:script "的操作语义与" (Code "call/cc") "的不同之处在于, " $C:script
      "不必返回到它被使用的位置. 如果要把某个版本的" (Code "call/cc") "加入IS, 比如说" $K:script
      ", 那么它将具有求值规则"
      (MBL (Lbl (St $K:script)) (Red (Plug $E (Kk $M)) (St $K:script) (Plug $E (Ap $M (Lam $z (Ab (Plug $E $z)))))) ".")
      "然而, 这一添加并不必要, 因为一个与" $K:script "在计算上等价的算子可以定义为"
      (MBL (Lbl $Ks_d) (≝ (Kd $M) (Cc (Lam $k (Ap $k (@ (Ap $M $k)))))) "."))
   (P $Ks_d "的一个用途是实现一种类似于Common Lisp " (Cites 17) " 中的" (Q "catch/throw")
      "机制. 可以把" (Plug $E_0 (Kd (Lam $j $M))) "的求值看作一个" (Q "catch")
      ", 它用名字" $j "标记当前上下文. 若在" $M "的求值过程中" $j "从未被调用, 或者说从未被"
      (Q "抛向") ", 那么这个表达式" (Q "正常地") "返回. 另一方面, 若在" $M "的求值过程中遇到了"
      $j "的一个应用, 例如" (Plug $E_1 (Ap $j $V)) ", 那么值" $V "被" (Q "抛回") "由" $j
      "标记的位置. 也就是说, 上下文" $E_1 "被抛弃, 求值从" (Plug $E_0 $V)
      "处恢复. 下面说明这是如何用Idealized Scheme的求值规则实现的. 若"
      (&= $Q (Lam $z (Ab (Plug $E_0 $z)))) ", 则"
      (MB (deriv0 (Plug $E_0 (Kd (Lam $j $M)))
                  (St $C:script) (Ap (@ (Lam $k (Ap $k (@ (Ap (@ (Lam $j $M)) $k))))) $Q)
                  (St $bv) (Ap $Q (@ (Ap (@ (Lam $j $M)) $Q)))
                  (St $bv) (Ap $Q (@ (Sb $M $Q $j)))))
      "若" (Red (Sb $M $Q $j) (St* $bv) $V) ", 则求值以如下方式" (Q "正常地") "返回"
      (MB (deriv0 $ (St* $bv) (Ap $Q $V)
                  (St $beta) (Ab (Plug $E_0 $V))
                  (St $A:script) (Plug $E_0 $V)
                  $..c $..c))
      "另一方面, 若最终有一个值被抛出, 则"
      (MB (deriv0 (Ap $Q (@ (Sb $M $Q $j)))
                  (St* $bv) (Plug $E_1 (Ap $Q $V))
                  (St $bv) (Plug $E_1 (Ab (Plug $E_0 $V)))
                  (St $A:script) (Plug $E_0 $V)
                  $..c $..c))
      "这表明上下文" $E_1 "被抛弃, 并且求值以" $V "在恢复了的上下文" $E_0 "中继续.")
   (P "应该注意, 如果把cbv求值上下文重新定义为"
      (MB (Gram $E $hole (Ap $N $E) (Ap $E $V)))
      "从而使函数应用的参数先于函数部分被求值, " $ISWIM_v "的操作语义并不会改变. 然而加入"
      $C:script "之后, 情况就不再如此了. 如果" $M "的求值跳转到上下文" $E_1 ", 而" $N
      "的求值跳转到" $E_2 ", 那么" (Ap $M $N) "的结果将取决于哪个项先被求值.")
   (H3. "按名调用")
   (P "按名调用的ISWIM, 即" $ISWIM_n ", 与按值调用的ISWIM的区别仅在于求值上下文和" $beta
      "规则的定义. 按名调用 (cbn) 求值上下文定义为"
      (MB (Gram $E $hole (Ap $E $N)))
      "而按名调用的" $beta "规则定义为"
      (MBL (Lbl (St $bn)) (Red (Plug $E (Ap (@ (Lam $x $M)) $N)) (St $bn) (Plug $E (Sb $M $N $x))) ",")
      "其中" $E "是一个按名调用的求值上下文. {译注: 原文此处及引理3中把" (St $bn) "写作"
      (St $bv) ", 应为笔误; 第" (Ref "sec-conj") "章用的正是" (St $bn) ".} Plotkin "
      (Cites 14) " 用函数" $eval_n "定义了" $ISWIM_n "的操作语义:"
      (Ol (Li (&= (En $V) $V) ",")
          (Li (&= (En (Ap $M $N)) (En (Sb $Q $N $x))) ", 若" (&= (En $M) (Lam $x $Q))
              ". {译注: 原文此处左边写作" (Ev (Ap $M $N)) ", 应为笔误.}")))
   (P "与按值调用的情形一样, 这一操作语义与上下文重写规则是一致的. "
      "{译注: 原文此处写作" (Q "As in the call-by-name case") ", 应为" (Q "call-by-value") ".}")
   ((Lemma #:id "lem-3")
    (&= (En $M) $V) "当且仅当" (Red $M (St* $bn) $V) ".")
   (P "按名调用的Idealized Scheme, 即" $IS_n ", 是通过向" $ISWIM_n "添加控制算子和求值规则"
      (MBL (Lbl (St $C:script)) (Red (Plug $E (Cc $M)) (St $C:script) (Ap $M (Lam $z (Ab (Plug $E $z))))) ",")
      "得到的, 其中" $E "现在是一个按名调用的求值上下文.")
   (H2. "IS的公式即类型" #:id "sec-types")
   (P "本章发展Idealized Scheme的一个带类型的版本 (" $IS_t "), 以及" $IS_t
      "表达式与经典推出逻辑的一个自然演绎系统之间的公式即类型对应. "
      "对带类型的项求值需要对IS的操作语义作一点小的修改.")
   (P "定义类型表达式" $alpha "为"
      (MB (Gram $alpha $t (&-> $alpha $alpha^)) ",")
      "其中" $t "是一个原子类型集合的成员. 类型表达式也将被读作命题 (公式), 其中"
      (&-> $alpha $beta) "表示" (Q $alpha "推出" $beta) ".")
   (P "ISWIM的句法被修改为给变量标上一个类型表达式: " (Ty $x $alpha) "以及"
      (Lam (Ty $x $alpha) $M) ". 带类型的ISWIM, 记作" $ISWIM_t ", 以与简单类型" $lambda
      "演算相同的方式定义. 变量" (Ty $x $alpha) "的类型为" $alpha "; 若" $M "的类型为"
      (&-> $alpha $beta) "且" $N "的类型为" $alpha ", 则" (Ap $M $N) "的类型为" $beta "; 若"
      $M "的类型为" $beta ", 则" (Lam (Ty $x $alpha) $M) "的类型为" (&-> $alpha $beta)
      ". 记号" (Ty $M $alpha) "表示" $M "的类型为" $alpha ".")
   (P "首先, 我们给出" $ISWIM_t "项与极小逻辑 (" $M:bold ") 的自然演绎证明之间的Curry-Howard同构. "
      "完整的论述请读者参考Prawitz " (Cites 15) ", Stenlund " (Cites 18) " 和Girard "
      (Cites 8) ". 其次, 我们通过为" $C:script "给出一种逻辑上一致的类型确定方式, 把这一对应推广到" $IS_t ".")
   (P "自然演绎推导 (证明) " Σ "是树状结构的对象, 其叶子包含代表假设的公式, "
      "其结点代表推理规则的应用. 结论为" $alpha "的推导" Σ "写作"
      (MB (Dv Σ $alpha))
      "自然演绎推导的系统" $M:bold "由假设" $alpha ", " $-> "消去 (" (: $-> $E) ", 或"
      (Em "modus ponens") ") 推理规则"
      (MB (&rule (Dv Σ_1 (&-> $alpha $beta)) (Dv Σ_2 $alpha) $beta))
      "以及" $-> "引入 (" (: $-> $I) ") 推理规则"
      (MB (&rule (Stack (Dis $alpha) Σ $beta) (&-> $alpha $beta)))
      "生成. 记号"
      (MB (Stack $alpha Σ $beta))
      "表示推导" Σ "中有零个或多个未解除的假设" $alpha "的出现, 而记号"
      (MB (Stack (Dis $alpha) Σ $beta))
      "表示其中一些假设已被解除 (变得不可用).")
   (P "对于每个推导" Σ ", 都有一个对应的类型为" $alpha "的" $ISWIM_t "项" $M
      ", 它通过对" Σ "的结构归纳来定义. 假定" Σ "的假设被划分为一组互不相交的集合, "
      "每个集合与一个唯一的变量相关联. 假设" $alpha "对应于变量" (Ty $x $alpha) ", 其中" $x
      "是与" $alpha "所在的集合相关联的变量. 若"
      (MB (Dv Σ_1 (&-> $alpha $beta)))
      "对应于项" (Ty $M (&-> $alpha $beta)) "且"
      (MB (Dv Σ_2 $alpha))
      "对应于项" (Ty $N $alpha) ", 则"
      (MB (&rule (Dv Σ_1 (&-> $alpha $beta)) (Dv Σ_2 $alpha) $beta))
      "对应于" (Ty (@ (Ap $M $N)) $beta) ". 若"
      (MB (Stack $alpha Σ $beta))
      "对应于" (Ty $M $beta) ", 则"
      (MB (&rule (Stack (Dis $alpha) Σ $beta) (&-> $alpha $beta)))
      "对应于" (Ty (@ (Lam (Ty $x $alpha) $M)) (&-> $alpha $beta))
      ", 只要被解除的假设的集合就是与变量" $x "相关联的集合.")
   (P "现在我们通过为" $C:script "找到一种逻辑上一致的类型确定方式, "
      "把带类型的项与证明之间的对应推广到IS. 让我们从考察" (St $C:script) "规则开始"
      (MBL (Lbl (St $C:script)) (Red (Plug $E (Cc $M)) (St $C:script) (Ap $M (Lam $z (Ab (Plug $E $z))))) "."))
   (P "设" $alpha "和" $beta "是任意的类型. 假设" $E "的类型为" $beta ", 并且" $E
      "中的洞期待一个类型为" $alpha "的项. 给项" (Lam $z (Ab (Plug $E $z))) "以类型"
      (&-> $alpha $beta) "似乎是合理的, 因为对于任何类型为" $alpha "的值" $V ","
      (MB (Red (Ap (@ (Lam $z (Ab (Plug $E $z)))) $V) (St+ $u) (Plug $E $V)) ",")
      "而它的类型为" $beta ". 因此, 由于" (St $C:script) "规则的两边类型都是" $beta ", " $M
      "的类型必须是" (&-> (@ (&-> $alpha $beta)) $beta) ". 于是我们得到" (Cc $M)
      "的如下类型规则: 若" $M "的类型为" (&-> (@ (&-> $alpha $beta)) $beta) ", 则" (Cc $M)
      "的类型为" $alpha ".")
   (P "从这一推导可以得出, 若" $N "是一个类型为" $beta "的闭项, 则" (&= (Ab $N) (Cc (Lam $d $N)))
      "可以被赋予" (Em "任何") "类型" $alpha ". 因此, 如果我们想要一个在把类型读作命题时逻辑上一致的类型系统, "
      $beta "就必须是一个没有证明的命题 (否则每个命题都是可证的). 假定原子类型的集合包含类型"
      $bottom ", 它代表一个空类型, 或者说命题" (Q "假") ". 定义" (Ng $alpha) " (读作" (Q "非" $alpha) ") 为"
      (MBL (Lbl (Ng $alpha)) (≝ (Ng $alpha) (&-> $alpha $bottom)) "."))
   (P "于是我们得到" (Cc $M) "的一种逻辑上一致的类型确定方式: 若" $M "的类型为" (NN $alpha) ", 则"
      (Cc $M) "的类型为" $alpha ". 这就是带类型的Idealized Scheme所用的类型确定方式, "
      "带类型的Idealized Scheme记作" $IS_t ". 为了明确写出项的类型, 这样的" (Cc $M) "实例常常会写成"
      (Cc^ $alpha $M) ".")
   (P "从逻辑的角度看, 若" (Ty $M (NN $alpha)) "对应于推导" Σ ", 则" (Cc^ $alpha $M)
      "对应于双重否定消除的" (Em "经典") "证明规则 (" $bot_c ")"
      (MB (&rule (Dv Σ (NN $alpha)) $alpha))
      "系统" $C:bold "定义为" $M:bold "加上" $bot_c "规则.")
   (P "注意, " (Ab $M) "现在对应于" $bottom "消去的构造性规则 (" $bot_e ")"
      (MB (&rule (Dv Σ $bottom) $alpha))
      "它在" $C:bold "中是可推导的. 记号" (Ab^ $alpha $M) "表示这个项的类型为" $alpha
      ". 构造性的系统" $J:bold "定义为" $M:bold "加上" $bot_e "规则.")
   (P "IS的这种类型确定方式有一个问题. " (St $C:script) "规则只在整个表达式" (Plug $E (Cc $M))
      "的类型为" $bottom "时才适用, 而由于不存在这个类型的闭项, 这条规则是无用的! "
      "为了纠正这一问题, 我们对IS的操作语义作一点小的修改. 基本思想如下. 我们不再用" (St $u)
      "规则对表达式" (Ty $M $alpha) "求值, 而是对表达式" (Cc (Lam (Ty $k (Ng $alpha)) (Ap $k $M)))
      "求值, 并且" (St $u) "的规则只在表达式" (Cc (Lam $k $..c)) "之内应用. 由于" $lambda
      "表达式的体的类型为" $bottom ", 这些规则现在就" (Q "在类型上说得通") "了.")
   (P "形式地, 定义操作语义" (St $t) "为下列规则的并."
      (MB (Tab "right center left"
               (list (Cc (Lam $k (Plug $E (Ap (@ (Lam $x $M)) $V)))) (St $tbv) (Cc (Lam $k (Plug $E (Sb $M $V $x)))))
               (list (Cc (Lam $k (Plug $E (Cc $M)))) (St $tC) (Cc (Lam $k (Ap $M (Lam $z (Ab (Plug $E $z)))))))
               (list (Cc (Lam $k (Ap $k $V))) (St $Cs_e) $V)))
      "最后一条规则附有条件: " $k "不在" $V "中自由出现. 这条规则只是允许在某些计算结束时去掉最外层的"
      $C:script ". 若一个表达式不能应用这些规则中的任何一条, 则称它处于" (St $t) "正规形式.")
   ((definition #:n "1")
    (B "(带类型的项的求值) ")
    "一个闭的" $IS_t "表达式" (Ty $M $alpha) "求值为" $Q ", 若"
    (MB (Red (Cc^ $alpha (Lam (Ty $k (Ng $alpha)) (Ap $k $M))) (St* $t) $Q))
    "且" $Q "处于" (St $t) "正规形式.")
   (P (St $t) "只是对" (St $u) "语义的一点小修改, 这一点由下面的引理陈述.")
   ((Lemma #:id "lem-4")
    "若" (Red (Cc (Lam $k (Ap $k $M))) (St* $u) $V) ", 则" (Red (Cc (Lam $k (Ap $k $M))) (St* $t) $Q)
    ", 其中" $Q "是" $V ", " (Cc (Lam $k (Ap $k $V^))) "或" (Cc (Lam $k $V^)) "之一, 并且"
    (&= $V (Sb $V^ (Lam $x (Ab $x)) $k)) ".")
   (P "换言之, 系统" (St $u) "唯一违反类型的地方, 就是把顶层延续" $k "替换成了" (Lam $x (Ab $x)) ".")
   (P (Q "经典程序") "的类型不能被赋予与" (Q "构造性程序")
      "的类型相同的操作解释. 对应于" (&-> $alpha $beta) "的构造性证明的程序" $M "把类型为" $alpha
      "的输入变成类型为" $beta "的输出. 对于经典程序, 情况就不再如此了, 因为一个表达式的求值不必返回到它被求值的位置, 而可以"
      (Q "跳转") "到别的求值上下文. 在这里给出的类型系统中, 无法通过检查一个表达式的类型来区分"
      (Q "返回表达式") "与" (Q "跳转表达式") ". 因此, 若" $M "是一个类型为" (&-> $alpha $beta)
      "的经典程序, " $N "是一个类型为" $alpha "的经典程序, 我们只知道: 如果" $M "对" $N
      "的应用返回到当前控制上下文, 那么它将以一个类型为" $beta "的 (经典的) 值返回. 注意, "
      $M ", " $N "或者" $M "对" $N "的应用, 其中任何一个的求值都可能导致一次跳转.")
   (H2. "合取, 析取与存在类型" #:id "sec-conj")
   (P "本章展示存在计算上有意义的类型为" $alpha "的" $IS_t "项, 其中" $alpha
      "在经典逻辑中成立, 但在构造逻辑中不成立. 我们将表明, 如果用标准的经典定义来定义合取类型和析取类型, "
      "那么配对, 投影, 注入和分情况分析这些运算都可以用" $C:script "来定义. 本章最后指出, 若把"
      $IS_t "的类型扩展以全称类型" (All (Ty $x $t) (app $alpha $x)) ", 则存在类型"
      (Ex (Ty $x $t) (app $alpha $x)) "可以在" $IS_t "中定义.")
   (H3. "按名调用中的定义")
   (P "合取与析取联结词不能在构造性的 (推出) 逻辑中定义 {原注: 关于这一点的证明, 见Prawitz "
      (Cites 15) " 第59页.} {译注: 原文此处的引用编号缺失.}, 这一事实通过Curry/Howard对应, "
      "与配对, 投影, 注入和分情况分析在简单类型" $lambda "演算中不可定义这一事实相关联. "
      "然而众所周知, 合取与析取联结词可以" (Em "经典地") "用否定和推出定义为"
      (MB (Tab "right center left"
               (list (: $alpha $land $beta) $def= (Ng (@ (&-> $alpha (Ng $beta)))))
               (list (: $alpha $lor $beta) $def= (&-> (Ng $alpha) $beta)))))
   (P "本章余下的部分按如下方式展开. 我们在经典系统" $C:bold "中推导出" $land "和" $lor
      "的引入规则和消去规则, 并研究对应于这些导出规则的" $IS_t
      "项的计算性质. 我们将表明, 这些项可以用于配对, 投影, 注入和分情况分析.")
   (P $land "引入规则"
      (MB (&rull (Lbl (: $land $I)) (Dv Σ_1 $alpha) (Dv Σ_2 $beta) (&land $alpha $beta)))
      "可以在" $C:bold "中推导为"
      (MB (&rule (&rule (&rule (&rule (Dis (&-> $alpha (Ng $beta))) (Dv Σ_1 $alpha) (Ng $beta))
                               (Dv Σ_2 $beta)
                               $bottom))
                 (Ng (@ (&-> $alpha (Ng $beta))))))
      "若" (Ty $M $alpha) "和" (Ty $N $beta) "是对应于推导" Σ_1 "和" Σ_2 "的" $IS_t "项, 则类型为"
      (&land $alpha $beta) "的" $IS_t "项"
      (MB (≝ (Pair $M $N) (Lam (Ty $f (&-> $alpha (Ng $beta))) (Ap $f $M $N))))
      "对应于导出的" $land "引入规则.")
   (P "两条" $land "消去规则"
      (MB (&rull (: (Lbl (: $land $E_i)) ",") (Dv Σ (&land $a1 $a2)) $ai))
      "可以在" $C:bold "中推导为"
      (MB (&rule (&rule (&rule (Dv Σ (Ng (@ (&-> $a1 (Ng $a2)))))
                               (&rule (&rule (&rule (Dis $ai) (Dis (Ng $ai)) $bottom) (Ng $a2))
                                      (&-> $a1 (Ng $a2)))
                               $bottom)
                        (NN $ai))
                 $ai))
      "若类型为" (&land $alpha $beta) "的项" $M "对应于推导" Σ ", 则类型为" $ai "的" $IS_t "项"
      (MB (≝ (Pi $i $M) (Cc (Lam (Ty $j (Ng $ai)) (Ap $M (Lam (Ty $x_1 $a1) (Lam (Ty $x_2 $a2) (Ap $j $x_i))))))))
      "对应于导出的" $land "消去规则.")
   (P "这些项的计算性质的推导是用" (St $u) "规则进行的, 同时应理解为带类型的项要用" (St $t)
      "规则来求值. 这样做只是为了避免在每个项外面包上表达式" (Cc (Lam $k $..c)) "所带来的记号上的杂乱.")
   (P "在计算上, 项" (Pair $M $N) "和" $pi_i "代表配对和投影运算. 也就是说, 我们可以推导出归约规则"
      (MBL (Lbl (St $pi_i)) (Red (Plug $E (Pi $i (Pair $M_1 $M_2))) (St $pi_i) (Plug $E $M_i)) ",")
      "{译注: 原文此处及下文几处把左边的" $pi_i "写作" $pi_1 ", 应为笔误.} 推导如下. 令"
      (&= $Q (Lam $z (Ab (Plug $E $z)))) ", 则"
      (MB (deriv0 (Plug $E (Pi $i (Pair $M_1 $M_2)))
                  (St $C:script) (Ap (Pair $M_1 $M_2) (@ (Lam $x_1 (Lam $x_2 (Ap $Q $x_i)))))
                  (St $bn) (Ap (@ (Lam $x_1 (Lam $x_2 (Ap $Q $x_i)))) $M_1 $M_2)
                  (St+ $bn) (Ap $Q $M_i)
                  (St $bn) (Ab (Plug $E $M_i))
                  (St $A:script) (: (Plug $E $M_i) ".")))
      "因此, 投影是在顶层计算的, 其结果被抛回原来的上下文.")
   (P "转向析取, 引入规则"
      (MB (&rull (: (Lbl (: $lor $I_1)) ",") (Dv Σ $a1) (&lor $a1 $a2)))
      "可以在" $C:bold "中这样推导出来: 若" (Ty $M $a1) "对应于推导" Σ ", 则"
      (MB (≝ (Inj $1 $M) (Lam (Ty $k (Ng $a1)) (app (^ $A:script $a2) (Ap $k $M)))))
      "是一个类型为" (&lor $a1 $a2) "的" $IS_t "项, 它对应于导出的" (: $lor $I_1)
      "规则. {译注: 原文此处写作" (Ty $M $alpha) ", 这里按上下文写作" (Ty $M $a1) ".} 引入规则"
      (MB (&rull (: (Lbl (: $lor $I_2)) ",") (Dv Σ $a2) (&lor $a1 $a2)))
      "可以在" $C:bold "中这样推导出来: 若类型为" $a2 "的项" $M "对应于推导" Σ ", 则"
      (MB (≝ (Inj $2 $M) (Lam (Ty $k (Ng $a1)) $M)))
      "的类型为" (&lor $a1 $a2) ", 它对应于导出的" (: $lor $I_2) "规则. 最后, " $lor "消去规则"
      (MB (&rull (: (Lbl (: $lor $E)) ".") (Dv Σ (&lor $a1 $a2)) (Stack (Dis $a1) Σ_1 $delta)
                 (Stack (Dis $a2) Σ_2 $delta) $delta))
      "可以在" $C:bold "中这样推导出来: 类型为" $delta "的项"
      (MB (≝ (Case $M $F_1 $F_2) (Cc (Lam (Ty $j (Ng $delta)) (Ap $j (@ (Ap $F_2 (@ (Ap $M (Lam $a (Ap $j (@ (Ap $F_1 $a)))))))))))))
      "对应于导出的规则, 其中" (&= $F_i (Lam (Ty $x_i $ai) $M_i)) "对应于推导"
      (MB (&rule (Stack (Dis $ai) Σ_i $delta) (&-> $ai $delta)))
      "其中" (&in $i (cur0 (&cm $1 $2))) ".")
   (P "在计算上, 项" (Inj $i $M) "和" (Case $M $F_1 $F_2) "代表注入和分情况分析运算, 因为对于"
      $IS_n "很容易推导出规则"
      (MBL (Lbl (St (_ $case:rm $i))) (Red (Plug $E (Case (Inj $i $N) $F_1 $F_2)) (St (_ $case:rm $i)) (Plug $E (Ap $F_i $N))) "."))
   (P "通过把析取重新定义为"
      (MB (≝ (&lor $alpha $beta) (&-> (Ng $alpha) (NN $beta))) ",")
      "可以得到更为对称的注入和分情况分析项的定义. 现在注入可以定义为"
      (MB (≝ (Inj $i (Ty $M $ai)) (Lam (Ty $f_1 (Ng $a1)) (Lam (Ty $f_2 (Ng $a2)) (Ap $f_i $M)))))
      "其类型为" (&lor $a1 $a2) ". 分情况分析可以定义为"
      (MB (≝ (Case $M $F_1 $F_2) (Cc (Lam (Ty $j (Ng $delta)) (Ap $M $G_1 $G_2)))) ",")
      "其中" (&= $G_i (Lam $x (Ap $j (@ (Ap $F_i $x))))) ".")
   (H3. "按值调用中的定义")
   (P "与上面一样, 投影的按名调用求值的计算过程为"
      (MB (Red (Plug $E (Pi $i (Pair $M_1 $M_2))) $St+ (Ap (@ (Lam $x_1 (Lam $x_2 (Ap $Q $x_i)))) $M_1 $M_2)) ".")
      "然而现在, 在两个" $beta "可约式能被缩并之前, " $M_1 "和" $M_2
      "都必须分别求值为值" $V_1 "和" $V_2 ". 如果这一点发生了, 那么归约可以继续为"
      (MB (deriv0 $ (St+ $u) (Ap (@ (Lam $x_1 (Lam $x_2 (Ap $Q $x_i)))) $V_1 $M_2)
                  (St $bv) (Ap (@ (Lam $x_2 (Sb (Ap $Q $x_i) $V_1 $x_1))) $M_2)
                  (St+ $u) (Ap (@ (Lam $x_2 (Sb (Ap $Q $x_i) $V_1 $x_1))) $V_2)
                  (St $beta) (Ap $Q $V_i)
                  (St $beta) (Ab (Plug $E $V_i))
                  (St $A:script) (Plug $E $V_i)
                  $..v $..v))
      "因此, " (Plug $E (Pi $i (Pair $M_1 $M_2))) "的求值迫使" $M_1 "和" $M_2
      "都在顶层被求值为值" $V_1 "和" $V_2 ", 然后" $V_i "才被抛回上下文" $E
      ". 不过要注意, 一般而言项" $M_i "不必返回. 作为一个特殊情形, 如果求值从一对值开始, 那么我们有"
      (MB (Red (Plug $E (Pi $i (Pair $V_1 $V_2))) (St+ $u) (Plug $E $V_i)) "."))
   (P "这应当与向" $ISWIM_t "添加配对和投影算子以及求值规则"
      (MBL (Lbl (St $pi_i)) (Red (Plug $E (Pi $i (Pair $M_1 $M_2))) (St $pi_i) (Plug $E $M_i)) ".")
      "的做法作比较. 若" (Red (Plug $E (Pi $i (Pair $M_1 $M_2))) (St $pi_i) (Plug $E $M_i)) ", 则在求值能继续进行涉及"
      $E "的子项的计算之前, " $M_i "必须求值为一个值" $V_i " (由第" (Ref "sec-iswim") "章"
      (Ref "lem-2") "的一个扩展, 使用适当的求值上下文定义). 然而, 经典的定义要求" (Em "两个") $M_1
      "和" $M_2 "都被求值为值.")
   (P "这一计算行为可以通过修改合取的定义来改进. 假设我们把合取定义为"
      (MB (≝ (&land $alpha $beta) (Ng (@ (&-> (@ (&-> $T $alpha)) (Ng (@ (&-> $T $beta))))))) ",")
      "其中" $T "是任何一个存在某个类型为" $T "的闭值" $V "的类型. 把配对和投影定义为"
      (MB (Tab "right center left"
               (list (Pair $M $N) $def= (Lam $f (Ap $f (@ (Lam $t $M)) (@ (Lam $t $N)))))
               (list (Pi $i $M) $def= (Ap (@ (Cc (Lam $j (Ap $M (Lam $x_1 (Lam $x_2 (Ap $j $x_i))))))) $V))))
      "那么就可以用按值调用规则推导出归约"
      (MBL (Lbl (St $pi_i)) (Red (Plug $E (Pi $i (Pair $M_1 $M_2))) (St $pi_i) (Plug $E $M_i)) ","))
   (P "类似地, 上面给出的析取的定义也可以用于按值调用的情形, 但" (Plug $E (Case $M $F_1 $F_2))
      "的求值迫使" (Ap $F_i $M) "在顶层被求值为一个值" $V^_i ", 然后这个值才被抛回上下文" $E ".")
   (P "这一计算行为同样可以修改, 从重新定义析取 (对称的版本) 开始:"
      (MB (Tab "right center left"
               (list (&lor $alpha $beta) $def= (&-> (Ng (@ (&-> $T $alpha))) (NN (@ (&-> $T $beta)))))
               (list (Inj $i (Ty $M $ai)) $def= (Lam (Ty $f_1 (Ng $a1)) (Lam (Ty $f_2 (Ng $a2)) (Ap $f_i (@ (Lam $t $M))))))
               (list (Case $M $F_1 $F_2) $def= (Ap (Cc (Lam (Ty $j (Ng $delta)) (Ap $M $G_1 $G_2))) $V))))
      "其中" (&= $G_i (Lam $x (Ap $j (@ (Lam $t (Ap $F_i (@ (Ap $x $t))))))))
      ". {译注: 原文此处写作" (Q "redefinition of conjunction") ", 应为析取; 第一个式子原文写作"
      (: $neg $lp0 (&-> $T $alpha (NN (@ (&-> $T $beta)))))
      ", 括号不配对, 这里按按名调用一节中对称版本的定义改正.} 用" (St $u) "规则很容易推导出"
      (MB (Red (Plug $E (Case (Inj $1 $N_1) $F_1 $F_2)) (St+ $u) (Ap (@ (Lam $a (Ap $Q (@ (Ap $F_1 $a))))) $N_1)) ",")
      "以及"
      (MB (Red (Plug $E (Case (Inj $2 $N_2) $F_1 $F_2)) (St+ $u) (Ap $Q (@ (Ap $F_2 $N_2)))))
      "假设" $N_i "求值为" $V_i ". 若" (Ap $F_i $V_i) "求值为一个值" $V^_i ", 则在这两种情形下求值都可以继续为"
      (MB (deriv0 $ (St+ $u) (Ap $Q $V^_i)
                  (St $bv) (Ab (Plug $E $V^_i))
                  (St $A:script) (Plug $E $V^_i)
                  $..v $..v)))
   (H3. "存在类型")
   (P "假设" $IS_t "的类型被扩展以全称类型" (All $x $alpha) ", 其中" $x
      "取遍整数项. 从逻辑上说, 这对应于把命题演算扩展为一阶谓词演算. 我们假定类型 (命题) "
      "已经被扩展以包含诸如相等这样的谓词. 若" $M "的类型为" (All $x $alpha) "且" $n
      "是一个整数表达式, 则" (Ap $M $n) "的类型为" (Sb $alpha $n $x) ". 若" $x "不在"
      (Ty $M $alpha) "的任何自由变量的类型中自由出现, 则" (Lam $x $M) "的类型为" (All $x $alpha) ".")
   (P "现在, 存在类型可以用标准的经典定义来定义,"
      (MB (≝ (Ex $x $alpha) (Ng (All $x (Ng (app $alpha $x))))) ".")
      "定义项"
      (MB (≝ $P_1 (Lam $x (Lam (Ty $w (app $alpha $x)) (Lam (Ty $f (All $y (Ng (app $alpha $y)))) (Ap $f $x $w))))))
      "其类型为" (All $x (@ (&-> (app $alpha $x) (Ex $y (app $alpha $y))))) ", 以及"
      (MB (≝ $P_2 (Lam (Ty $p (Ex $x (app $alpha $x)))
                       (Lam (Ty $f (All $x (@ (&-> (app $alpha $x) $beta))))
                            (Cc (Lam (Ty $j (Ng $beta)) (Ap $p (@ (Lam $x (Lam $w (Ap $j (@ (Ap $f $x $w)))))))))))))
      "其类型为" (&-> (Ex $x (app $alpha $x)) (@ (All $x (@ (&-> (app $alpha $x) $beta)))) $beta)
      ". 这些项代表对 (弱) 存在类型进行计算的算子 (例如见 " (Cites 10) "). 对于一个整数值" $n
      ", 类型为" (Sb $alpha $n $x) "的" $V_1 ", 以及类型为" (All $x (@ (&-> (app $alpha $x) $beta)))
      "的" $V_2 ", 可以推导出求值"
      (MB (Red (Plug $E (Ap $P_2 (@ (Ap $P_1 $n $V_1)) $V_2)) (St+ $u) (Ap $Q (@ (Ap $V_2 $n $V_1)))))
      "其中" (&= $Q (Lam $z (Ab (Plug $E $z)))) ". 若" (Ap $V_2 $n $V_1) "求值为一个值" $V
      ", 则这个值被抛回上下文" $E ".")
   (H2. "排中律" #:id "sec-em")
   (P "定义经典逻辑有许多等价的方式. 例如, 经典逻辑常常通过向构造逻辑添加排中律"
      (&lor $alpha (Ng $alpha)) "来定义, 以代替双重否定消除. "
      "本章表明, 可以给排中律一种操作解释, 它在计算上与" $C:script "的操作解释等价.")
   (P "对于任何" $alpha ", 排中律可以在" $C:bold "中推导为"
      (MB (&rule (&rule (&rule (Dis (Ng (@ (&lor $alpha (Ng $alpha)))))
                               (&rule (&rule (&rule (Dis (Ng (@ (&lor $alpha (Ng $alpha)))))
                                                    (&rule (Dis $alpha) (&lor $alpha (Ng $alpha)))
                                                    $bottom)
                                             (Ng $alpha))
                                      (&lor $alpha (Ng $alpha)))
                               $bottom)
                        (NN (@ (&lor $alpha (Ng $alpha)))))
                 (&lor $alpha (Ng $alpha))))
      "这个推导对应于类型为" (&lor $alpha (Ng $alpha)) "的" $IS_t "项"
      (MB (≝ (^ $c:rm $alpha) (Cc (Lam (Ty $j (Ng (@ (&lor $alpha (Ng $alpha)))))
                                     (Ap $j (@ (Inj $2 (Lam (Ty $a $alpha) (Ap $j (@ (Inj $1 $a)))))))))))
      "{译注: 原文此处" $j "的类型写作" (Ng (@ (&lor $alpha $beta))) ", 应为笔误.} 于是用" (St $u)
      "规则很容易推导出" $c:rm "的一条求值规则,"
      (MB (Red (Plug $E $c:rm) (St $c:rm) (Plug $E (Inj $2 (Lam $a (Ap $Q (@ (Inj $1 $a))))))) ",")
      "其中" (&= $Q (Lam $z (Ab (Plug $E $z)))) ". (与上一章一样, 我们使用" (St $u)
      "求值规则来避免记号上的杂乱.)")
   (P "另一种做法是, 假设把带类型的常量" (^ $c:rm $alpha)
      "添加到一个包含注入和分情况分析的扩展的ISWIM中. 注意, 这对应于经典逻辑的另一种形式化, "
      "在其中双重否定消除规则可以推导为"
      (MB (&rule (&lor $alpha (Ng $alpha))
                 (Dis $alpha)
                 (&rule (&rule (Dv Σ (NN $alpha)) (Dis (Ng $alpha)) $bottom) $alpha)
                 $alpha))
      "这个推导对应于" $C:script "的如下导出版本,"
      (MB (≝ (app (_^ $C:script $c:rm $alpha) $M)
             (Case (^ $c:rm $alpha) (Lam (Ty $a $alpha) $a) (Lam (Ty $k (Ng $alpha)) (Ab^ $alpha (Ap $M $k))))) ",")
      "其中" $M "对应于" Σ ". 假设把" (St $c:rm) "当作一条基本的求值规则, 并且求值上下文包含形如"
      (Case $E $M_1 $M_2) "的上下文. 那么" $Cs_c "的求值规则可以推导为"
      (MBL (Lbl (St $Cs_c)) (Red (Plug $E (Ccc $M)) (St $Cs_c) (Ap $M (Lam $z (Ap $Q^ (@ (Inj $1 $z)))))) ",")
      "其中" (&= $Q^ (Lam $z (Ab (Plug $E (Case $z (Lam $a $a) (Lam $k (Ab (Ap $M $k))))))))
      ". 注意, " (St $Cs_c) "在计算上等价于" (St $C:script) "规则, 因为对于任何上下文" $E_1 ","
      (MB (Red (Plug $E_1 (Ap (@ (Lam $z (Ap $Q^ (@ (Inj $1 $z))))) $V)) $St+ (Plug $E $V)) "."))
   (P "对于经典逻辑的其他形式化, 也可以得到类似的结果. 例如, 假设经典逻辑被定义为" $J:bold
      "加上Peirce律"
      (MB (&rule (Dv Σ (&-> (@ (&-> $alpha $beta)) $alpha)) $alpha))
      "这条规则可以按如下方式与" $K:script "的一个带类型的版本 (" $K:script "的定义见第"
      (Ref "sec-iswim") "章) 对应起来. 若" $M "是一个类型为" (&-> (@ (&-> $alpha $beta)) $alpha)
      "的项, 则" (app (_^ $K:script $beta $alpha) $M) "的类型为" $alpha ". 现在" $C:script "可以定义为"
      (MB (≝ (Cc^ $alpha $M) (app (_^ $K:script $bottom $alpha) (Lam (Ty $j (Ng $alpha)) (Ab^ $alpha (Ap $M $j))))) ",")
      "它对应于用" $bot_e "和Peirce律推导出双重否定消除的推导. 于是" (St $C:script) "规则可以用规则"
      (St $bv) ", " (St $A:script) "和" (St $K:script) "推导出来.")
   (H2. "cps变换是一个逻辑嵌入" #:id "sec-cps")
   (P "为包含标签和跳转的语言提供语义的一种常见方法, 是把它翻译到一个把延续显式表示为函数的语言. "
      "这样的翻译常常称为" (Em "延续传递风格") "变换, 或简称" (Em "cps") "变换.")
   (H3. "按值调用的cps")
   (P "无类型" $lambda "表达式的一个cps变换" (Ov $M) "由Fischer " (Cites 7)
      " 引入, 并由Felleisen等人 " (Cites 3) " 推广到包含" $C:script
      "的表达式. 这里定义一个稍作修改的cps变换如下"
      (MB (Eqns (list (Ov $x) $= (Lam $k (Ap $k $x)) ",")
                (list (Ov (Lam $x $M)) $= (Lam $k (Ap $k (@ (Lam $x (Ov $M))))) ",")
                (list (Ov (Ap $M $N)) $= (Lam $k (Ap (Ov $M) (@ (Lam $m (Ap (Ov $N) (@ (Lam $n (Ap $m $n $k)))))))) ",")
                (list (Ov (Cc $M)) $= (Lam $k (Ap (Ov $M) (@ (Lam $m (Ap $m (@ (Lam $z (Lam $d (Ap $k $z))))
                                             (Lam $x (Ab $x))))))) ".")))
      "这一定义与 " (Cites 3) " 中的定义的不同之处在于最后一个子句, 我们在那里用的是"
      (Lam $x (Ab $x)) "而不是" (Lam $x $x) ".")
   (P "虽然cps变换是对无类型表达式定义的, 但它也定义了带类型表达式上的一个变换. 假定有一个特别的类型"
      $o ", 并定义类型上的变换" (Star $alpha) "为"
      (MB (Eqns (list (Star $t) $= (: $t ","))
                (list (Star (@ (&-> $alpha $beta))) $= (: (&-> (Star $alpha) (@ (&-> (Star $beta) $o)) $o) ".")))))
   ((Theorem #:id "thm-5")
    (B "[cps作为带类型的变换] ")
    "若" $M "是一个类型为" $alpha "的" $IS_t "表达式, 则" (Ov $M) "的类型为" (Ar* $alpha) ".")
   (P "这一事实只是把Meyer和Wand " (Cites 13) " 的一个结果从简单类型的项推广到了包含" $C:script "的带类型的项.")
   (P "从经典推出逻辑 (" $C:bold ") 到构造性推出逻辑 (" $J:bold ") 的一个" (Em "嵌入")
      "定义为公式的一个翻译" $alpha^ ", 使得若" $alpha "有一个经典证明, 则" $alpha^ "有一个构造性证明, 其中"
      $alpha "经典地等价于" $alpha^ ". 有意思的是, 如果我们把" $A:script "当作一个基本构造, 那么cps变换就对应于这样一个嵌入.")
   (P "对于" $S:bold "为" $J:bold "或" $C:bold ", 令" (Vd $S:bold Γ $alpha) "表示如下断言: 存在" $alpha
      "的一个" $S:bold "推导, 其所有未解除的假设都在公式集合" Γ "中. 令"
      (&= (Star Γ) (cur0 (: (Star $alpha) (Mo "|") (&in $alpha Γ)))) ". 现在" (Ref "thm-5") "可以用证明的语言重新陈述.")
   ((Theorem #:id "thm-6")
    (B "(cps作为证明变换) ")
    "若" Σ "是对应于" $M "的" (Vd $C:bold Γ $alpha) "的一个证明, 则存在对应于" (Ov $M) "的"
    (Vd $J:bold (Star Γ) (Ar* $alpha)) "的一个证明" (Ov Σ) ".")
   (P "若" (&= $o $bottom) ", 则很容易验证对于所有" $alpha ","
      (MB (Vd0 $C:bold (&<-> $alpha (NN (Star $alpha)))) ",")
      "因此这个翻译对应于一个嵌入 {原注: 作者未能在证明论的文献中找到对这一嵌入的提及.}.")
   (H3. "按名调用的cps")
   (P "Plotkin " (Cites 14) " 定义了cps的一个按名调用版本, 这里把它推广到Idealized Scheme. "
      "{译注: 原文此处的引用编号缺失.}"
      (MB (Eqns (list (Ov2 $x) $= (: $x ","))
                (list (Ov2 (Lam $x $M)) $= (Lam $k (Ap $k (@ (Lam $x (Ov2 $M))))) ",")
                (list (Ov2 (Ap $M $N)) $= (Lam $k (Ap (Ov2 $M) (@ (Lam $m (Ap $m (Ov2 $N) $k))))) ",")
                (list (Ov2 (Cc $M)) $= (Lam $k (Ap (Ov2 $M) (@ (Lam $m (Ap $m (@ (Lam $z (Ap $z (@ (Lam $f (Lam $d (Ap $f $k)))))))
                                              (Lam $x $x)))))) ".")))
      "这个翻译也对应于带类型的项上的一个翻译, 等价地, 对应于经典逻辑到极小逻辑的一个嵌入. "
      "如下定义类型 (公式) 上的翻译" (Plus $alpha) "."
      (MB (Eqns (list (Plus $t) $= (: $t ","))
                (list (Plus (@ (&-> $alpha $beta))) $= (: (&-> (@ (Ar+ $alpha)) (Ar+ $beta)) "."))))
      "{译注: 原文第二个式子中" (Ar+ $alpha) "之后多了一个点号, 应为笔误.}")
   (P "现在可以对按名调用的cps变换陈述与" (Ref "thm-5") "和" (Ref "thm-6")
      "相对应的定理. {译注: 原文此处的定理编号缺失, 按上下文应为定理6.}")
   ((Theorem #:id "thm-7")
    (B "[cbn cps作为带类型的变换] ")
    "若" $M "是一个类型为" $alpha "的" $IS_t "表达式, 则" (Ov2 $M) "的类型为" (Ar+ $alpha) ".")
   ((Theorem #:id "thm-8")
    (B "(cbn cps作为证明变换) ")
    "若" Σ "是对应于" $M "的" (Vd $C:bold Γ $alpha) "的一个证明, 则存在对应于" (Ov2 $M) "的"
    (Vd $M:bold (Plus Γ) (Ar+ $alpha)) "的一个证明" (Ov2 Σ) ".")
   (H2. "求值是有穷的" #:id "sec-finite")
   (P "本章表明, 用良类型的" $IS_t "项进行的所有计算都是有穷的.")
   ((Theorem #:id "thm-9")
    (B "(有穷求值) ")
    "任何良类型的" $IS_t "项" (Ty $M $alpha) "的求值都是有穷的.")
   (P "证明的方法是把" $IS_t "项" $M "翻译为简单类型的" $lambda "项" (&prime $M) ", 使得任何从" $M
      "开始的无穷求值序列都诱导出一个从" (&prime $M) "开始的无穷" $beta "归约序列. 那么, 由于在简单类型"
      $lambda "演算中不存在无穷的" $beta "归约 (例如见 " (Cites 9) "), 也就不可能存在" $IS_t "项的无穷求值.")
   (P "这个翻译的一个明显的候选者是上一章的cps变换. 然而, 正如Plotkin " (Cites 14) " 中提到的, cps变换"
      (Ov $M) "引入了许多" (Q "簿记") "可约式. 这些簿记可约式妨碍了直接把cps变换用作所需的翻译. "
      "为了克服这一问题, 我们定义一个修改过的cps变换" (Ov2 $M) ", 它缩并了许多簿记可约式, 也就是说, "
      (Red (Ov $M) $->b* (Ov2 $M)) ". 这个修改过的cps变换将用作上面所说的翻译.")
   (P "为了这个证明, 算子" $A:script "将被当作基本的, 并且" $IS_t "的求值规则将包括规则"
      (MBL (Lbl (St $tA)) (Red (Cc (Lam $k (Plug $E (Ab $M)))) (St $tA) (Cc (Lam $k $M))) ".")
      "显然, 这一假定不失一般性.")
   (P "本章始终使用下列缩写."
      (MB (Tab "right center left"
               (list $A $def= (: (Lam $x (Ab $x)) ","))
               (list (Jv $V) $def= (: (Lam $z (Lam $d (Ap $V $z))) (Side "(" $z ", " $d "不在" $V "中自由出现),")))
               (list (Ci $M) $def= (: (Lam $k_0 (Sb $M (Jv $k_0) $k)) ".")))))
   (P "定义" (&= (Psi (Ty $x $alpha)) (Ty $x (Star $alpha))) "以及"
      (&= (Psi (Lam (Ty $x $alpha) $M)) (Lam (Ty $x (Star $alpha)) (Ov2 $M))) ". 定义"
      (MB (≝ (Ov2 $M) (Lam $k (@ (Cl $M $k)))) ",")
      "其中" $k "不在" $M "中自由出现. 给定一个类型为" $alpha "的项" $M ", 以及一个类型为"
      (&-> (Star $alpha) $o) "的值" $V ", 通过对" $M "归纳来定义类型为" $o "的项" (Cl $M $V)
      " (假定类型都被适当地选取, 并且新变量都被选取为避免捕获):"
      (Ol (Li (&= (Cl $V_1 $V_0) (Ap $V_0 (Psi $V_1))))
          (Li (&= (Cl (Ap $V_1 $V_2) $V_0) (Ap (Psi $V_1) (Psi $V_2) $V_0)))
          (Li (&= (Cl (Ap $V_1 $N) $V_0) (Cl $N (Lam $n (Ap (Psi $V_1) $n $V_0)))))
          (Li (&= (Cl (Ap $M $V_1) $V_0) (Cl $M (Lam $m (Ap $m (Psi $V_1) $V_0)))))
          (Li (&= (Cl (Ap $M $N) $V_0) (Cl $M (@ (Lam $m (Cl $N (@ (Lam $n (Ap $m $n $V_0)))))))))
          (Li (&= (Cl (Ab $M) $V_0) (Cl $M $A)))
          (Li (&= (Cl (Cc $M) $V_0) (Cl $M (Lam $m (Ap $m (Jv $V_0) $A)))))
          (Li (&= (Cl (Hs (Cc (Lam $j $M))) $V_0) (Sb (@ (Cl $M $A)) (Jv $V_0) $j)) ".")))
   (P "特殊符号#将用于标记一个项的顶层. 这一定义以Plotkin在 " (Cites 14) " 中对" (Cl $M $V)
      "的定义为基础. 然而, 这里定义的" (Cl $M $V) "归约了更多的可约式, 并且被推广到了IS语言.")
   (P "关系" $->b "表示通常的" $beta "归约概念, 而" $->b+ "和" $->b* "分别表示" $->b
      "的传递闭包和自反传递闭包.")
   ((Lemma #:id "lem-10")
    "对于所有" $M ", " (Red (Ov $M) $->b* (Ov2 $M)) ".")
   (P "因此, 若" $M "的类型为" $alpha ", 则" (Ov2 $M) "的类型为" (Ar* $alpha)
      ". 下面的引理说明, 从项" $M "出发的每一个" (St $t) "求值步骤都在项" (OH $M)
      "上诱导出零个或多个" $->b "步骤.")
   ((Lemma #:id "lem-11")
    (Ol (Li "若" (Red $M_0 (St $tbv) $M_1) ", 则" (Red (OH $M_0) $->b+ (OH $M_1)) ".")
        (Li "若" (Red $M_0 (St $tC) $M_1) ", 则" (Red (OH $M_0) $->b* (OH $M_1)) ".")
        (Li "若" (Red $M_0 (St $tA) $M_1) ", 则" (&= (OH $M_0) (OH $M_1)) ".")))
   (P "这个引理的证明需要下面几个引理.")
   ((Lemma #:id "lem-12")
    "对于所有" $M ", 值" $V_0 "和" $V_1 ","
    (MB (&= (Sb (@ (Cl $M $V_0)) (Psi $V_1) $x) (Cl (Sb $M $V_1 $x) (Sb $V_0 (Psi $V_1) $x)))))
   ((proof) "对" $M "归纳.")
   ((Corollary #:id "cor-13")
    "对于所有" $M ", 值" $V ","
    (MB (&= (Sb (Ov2 $M) (Psi $V) $x) (Ov2 (Sb $M $V $x)))))
   ((proof)
    (MB (deriv (Sb (Ov2 $M) (Psi $V) $x)
               (Sb (@ (Lam $k (@ (Cl $M $k)))) (Psi $V) $x)
               (@ (Lam $k (Sb (@ (Cl $M $k)) (Psi $V) $x)))
               (: (@ (Lam $k (Cl (Sb $M $V $x) $k))) (Side "(由引理12)"))
               (: (Ov2 (Sb $M $V $x)) "."))))
   ((Lemma #:id "lem-14")
    "对于所有求值上下文" $E ", 非值" $M ", 以及值" $V ","
    (MB (&= (Cl (Plug $E $M) $V) (Cl $M (^ $V $E))))
    "其中" (^ $V $E) "通过对" $E "归纳定义为"
    (Ol (Li (&= (^ $V $hole) $V) ",")
        (Li (&= (^ $V (Ap $E_1 $N)) (^ (@ (Lam $m (Cl $N (@ (Lam $n (Ap $m $n $V)))))) $E_1)) ",")
        (Li (&= (^ $V (Ap $E_1 $V^)) (^ (@ (Lam $m (Ap $m (Psi $V^) $V))) $E_1)) ",")
        (Li (&= (^ $V (Ap $V^ $E_1)) (^ (@ (Lam $n (Ap (Psi $V^) $n $V))) $E_1)) ".")))
   ((proof) "对" $E "归纳.")
   (P "当一个项" $M "被插入上下文" $E_1 "的洞中时, 可能发生一次" (Em "上下文切换") ". 也就是说, "
      (: (Plug $E_1 $M) $propto (Plug $E_2 $R)) ", 其中" (&!= $E_1 $E_2) ". (注意, 只有当"
      (&= $M $R) "时才有" (&= $E_1 $E_2) ".) 这种情况有三种可能的发生方式. 第一种, 当" $M "不是值且"
      (: $M $propto (Plug $E_3 $R)) ", " (&= $E_2 (Plug $E_1 $E_3)) "时, 发生一次" (Em "向下")
      "的上下文切换. 在这种情形下我们有"
      (MB (&= (Cl (Plug $E_1 $M) $V) (Cl $M (^ $V $E_1)) (Cl (Plug $E_2 $R) (^ $V $E_1)) (Cl $R (^ (@ (^ $V $E_1)) $E_2)))))
   (P "其他的情形出现在" (&= $M $V_0) "是一个值的时候. 若" (&= $E_1 (Plug $E_2 (Ap $V $hole))) "或"
      (&= $E_1 (Plug $E_2 (Ap $hole $V_1))) ", 则" (: (Plug $E_1 $V_0) $propto (Plug $E_2 $R)) "是一次"
      (Em "向上") "的上下文切换. 若" (&= $E_1 (Plug $E_3 (Ap $hole (Plug $E_4 $R)))) ", 则"
      (&= $E_2 (Plug $E_3 (Ap $V_0 $E_4))) ", 这称为一次" (Em "向右")
      "的上下文切换. 在向上或向右的上下文切换的情形下, 对于某个" $V ", " (Plug $E $V_0) (Em "归约到")
      (Cl $R $V) ".")
   ((Lemma #:id "lem-15")
    "对于任何非空上下文" $E_1 ", 若" (: (Plug $E_1 $V_1) $propto (Plug $E_2 $R)) ", 则对于任何值" $V_2 ","
    (MB (Red (Ap (^ $V_2 $E_1) (Psi $V_1)) $->+ (Cl $R (^ $V_2 $E_2))) "."))
   ((proof)
    (P "对" $E_1 "归纳.")
    (Case* "情形1:" (&= $E $hole) ". 平凡.")
    (Case* "情形2:" (&= $E_1 (Ap $E_3 $N)) ". 这需要两个子情形.")
    (Case* "情形2.1:" (&!= $E_3 $hole) ". 这需要两个子情形.")
    (Case* "情形2.1.1:" $N "不是值. 在这种情形下我们有"
           (MB (: (&= (Plug $E_1 $V_1) (Ap (Plug $E_3 $V_1) $N)) $propto (&= (Ap (Plug $E_4 $R) $N) (Plug $E_2 $R))))
           "因此由归纳,"
           (MB (deriv0 (Ap (^ $V_2 $E_1) (Psi $V_1))
                       $= (Ap (^ $V_2 (Ap $E_3 $N)) (Psi $V_1))
                       $= (Ap (^ (@ (Lam $m (@ (Cl $N (@ (Lam $n (Ap $m $n $V_2))))))) $E_3) (Psi $V_1))
                       $->+ (Cl $R (^ (@ (Lam $m (@ (Cl $N (@ (Lam $n (Ap $m $n $V_2))))))) $E_4))
                       $= (Cl $R (^ $V_2 (Ap $E_4 $N)))
                       $= (: (Cl $R (^ $V_2 $E_2)) "."))))
    (Case* "情形2.1.2:" (&= $N $V_3) "是一个值. 在这种情形下我们有"
           (MB (: (&= (Plug $E_1 $V_1) (Ap (Plug $E_3 $V_1) $V_3)) $propto (&= (Ap (Plug $E_4 $R) $V_3) (Plug $E_2 $R))))
           "因此由归纳,"
           (MB (deriv0 (Ap (^ $V_2 $E_1) (Psi $V_1))
                       $= (Ap (^ $V_2 (Ap $E_3 $V_3)) (Psi $V_1))
                       $= (Ap (^ (@ (Lam $m (Ap $m (Psi $V_3) $V_2))) $E_3) (Psi $V_1))
                       $->+ (Cl $R (^ (@ (Lam $m (Ap $m (Psi $V_3) $V_2))) $E_4))
                       $= (Cl $R (^ $V_2 (Ap $E_4 $V_3)))
                       $= (: (Cl $R (^ $V_2 $E_2)) "."))))
    (Case* "情形2.2:" (&= $E_3 $hole) ". 这需要两个子情形.")
    (Case* "情形2.2.1:" $N "不是值. 在这种情形下我们有"
           (MB (: (&= (Plug $E_1 $V_1) (Ap $V_1 $N)) $propto (&= (Ap $V_1 (Plug $E_4 $R)) (Plug $E_2 $R))))
           "因此由归纳和" (Ref "lem-14") ","
           (MB (deriv0 (Ap (^ $V_2 $E_1) (Psi $V_1))
                       $= (Ap (^ $V_2 (Ap $hole $N)) (Psi $V_1))
                       $= (Ap (@ (Lam $m (@ (Cl $N (@ (Lam $n (Ap $m $n $V_2))))))) (Psi $V_1))
                       $-> (Cl $N (@ (Lam $n (Ap (Psi $V_1) $n $V_2))))
                       $= (Cl $R (^ (@ (Lam $n (Ap (Psi $V_1) $n $V_2))) $E_4))
                       $= (Cl $R (^ $V_2 (Ap $V_1 $E_4)))
                       $= (: (Cl $R (^ $V_2 $E_2)) ".")))
           "{译注: 原文此处把" $E_4 "写作" $E_3 ", 与情形2.2的假设" (&= $E_3 $hole) "矛盾, 应为笔误.}")
    (Case* "情形2.2.2:" (&= $N $V_3) "是一个值. 在这种情形下我们有"
           (MB (: (&= (Plug $E_1 $V_1) (Ap $V_1 $V_3)) $propto (Plug $E_2 $R)))
           "其中" (&= $E_2 $hole) "且" (&= $R (Ap $V_1 $V_3)) "."
           (MB (deriv0 (Ap (^ $V_2 $E_1) (Psi $V_1))
                       $= (Ap (^ $V_2 (Ap $hole $V_3)) (Psi $V_1))
                       $= (Ap (@ (Lam $m (Ap $m (Psi $V_3) $V_2))) (Psi $V_1))
                       $-> (Ap (Psi $V_1) (Psi $V_3) $V_2)
                       $= (Cl (Ap $V_1 $V_3) $V_2)
                       $= (: (Cl $R (^ $V_2 $E_2)) "."))))
    (Case* "情形3:" (&= $E_1 (Ap $V_3 $E_3)) ". 这需要两个子情形.")
    (Case* "情形3.1:" (&= $E_3 $hole) ". 在这种情形下我们有"
           (MB (: (&= (Plug $E_1 $V_1) (Ap $V_3 $V_1)) $propto (Plug $E_2 $R)))
           "其中" (&= $E_2 $hole) "且" (&= $R (Ap $V_3 $V_1)) "."
           (MB (deriv0 (Ap (^ $V_2 $E_1) (Psi $V_1))
                       $= (Ap (^ $V_2 (Ap $V_3 $hole)) (Psi $V_1))
                       $= (Ap (@ (Lam $n (Ap (Psi $V_3) $n $V_2))) (Psi $V_1))
                       $-> (Ap (Psi $V_3) (Psi $V_1) $V_2)
                       $= (Cl (Ap $V_3 $V_1) $V_2)
                       $= (: (Cl $R (^ $V_2 $E_2)) "."))))
    (Case* "情形3.2:" (&!= $E_3 $hole) ". 在这种情形下我们有"
           (MB (: (&= (Plug $E_1 $V_1) (Ap $V_3 (Plug $E_3 $V_1))) $propto (&= (Ap $V_3 (Plug $E_4 $R)) (Plug $E_2 $R))))
           "因此由归纳,"
           (MB (deriv0 (Ap (^ $V_2 $E_1) (Psi $V_1))
                       $= (Ap (^ $V_2 (Ap $V_3 $E_3)) (Psi $V_1))
                       $= (Ap (^ (@ (Lam $n (Ap (Psi $V_3) $n $V_2))) $E_3) (Psi $V_1))
                       $->+ (Cl $R (^ (@ (Lam $n (Ap (Psi $V_3) $n $V_2))) $E_4))
                       $= (Cl $R (^ $V_2 (Ap $V_3 $E_4)))
                       $= (: (Cl $R (^ $V_2 $E_2)) ".")))))
   ((Corollary #:id "cor-16")
    (MB (Red (Jv (^ $A $E)) $->b+ (Psi (Lam $z (Ab (Plug $E $z))))) "."))
   ((proof)
    "假设" (: (Plug $E $z) $propto (Plug $E^ $R)) ". 那么我们有"
    (MB (deriv0 (Jv (^ $A $E))
                $= (Lam $z (Lam $d (Ap (^ $A $E) $z)))
                $->b+ (Lam $z (Lam $d (@ (Cl $R (^ $A $E^)))))))
    "另一方面,"
    (MB (deriv0 (Psi (Lam $z (Ab (Plug $E $z))))
                $= (Lam $z (Ov2 (Ab (Plug $E $z))))
                $= (Lam $z (Lam $d (@ (Cl (Ab (Plug $E $z)) $d))))
                $= (Lam $z (Lam $d (@ (Cl (Plug $E $z) $A))))
                $= (: (Lam $z (Lam $d (@ (Cl $R (^ $A $E^))))) "."))))
   ((proof)
    (B "(" (Ref "lem-11") "的证明) ")
    "对于引理的第一部分, 假设"
    (MB (Tab "right center left"
             (list $M_0 $= (: (Cc (Lam $k (Plug $E (Ap (@ (Lam $x $M)) $V)))) ","))
             (list $M_1 $= (: (Cc (Lam $k (Plug $E (Sb $M $V $x)))) "."))))
    "需要考虑两种情形."
    (Case* "情形1:" $M "不是值, 或者" $M "是值且" (&= $E $hole) ". 观察左边, 我们有"
           (MB (deriv0 (OH $M_0)
                       $= (Ci (@ (Cl (Plug $E (Ap (@ (Lam $x $M)) $V)) $A)))
                       $= (Ci (@ (Cl (Ap (@ (Lam $x $M)) $V) (^ $A $E))))
                       $= (Ci (@ (Ap (@ (Lam $x (Ov2 $M))) (Psi $V) (^ $A $E))))
                       $->b (Ci (@ (Ap (Sb (Ov2 $M) (Psi $V) $x) (^ $A $E))))
                       $= (Ci (@ (Ap (Ov2 (Sb $M $V $x)) (^ $A $E))))
                       $= (Ci (@ (Ap (@ (Lam $k_1 (Cl (Sb $M $V $x) $k_1))) (^ $A $E))))
                       $->b (: (Ci (@ (Cl (Sb $M $V $x) (^ $A $E)))) ".")))
           "现在转向右边,"
           (MB (deriv0 (OH $M_1)
                       $= (Ci (@ (Cl (Plug $E (Sb $M $V $x)) $A)))
                       $= (: (Ci (@ (Cl (Sb $M $V $x) (^ $A $E)))) ",")))
           "它与左边相等.")
    (Case* "情形2:" $M "是值且" (&!= $E $hole) ". 假设" (: (Plug $E (Sb $M $V $x)) $propto (Plug $E^ $R)) "."
           (MB (deriv0 (OH $M_0)
                       $->b+ (Ci (@ (Cl (Sb $M $V $x) (^ $A $E))))
                       $= (Ci (@ (Ap (^ $A $E) (Psi (Sb $M $V $x)))))
                       $->b+ (Ci (@ (Cl $R (^ $A $E^))))
                       $= (: (OH $M_1) "."))))
    (P "对于引理的第二部分, 假设"
       (MB (Tab "right center left"
                (list $M_0 $= (: (Cc (Lam $k (Plug $E (Cc $N)))) ","))
                (list $M_1 $= (: (Cc (Lam $k (Ap $N (Lam $z (Ab (Plug $E $z)))))) "."))))
       "观察左边, 我们有"
       (MB (deriv0 (OH $M_0)
                   $= (Ci (@ (Cl (Plug $E (Cc $N)) $A)))
                   $= (Ci (@ (Cl (Cc $N) (^ $A $E))))
                   $= (Ci (@ (Cl $N (Lam $m (Ap $m (Jv (^ $A $E)) $A)))))
                   $->b+ (: (Ci (@ (Cl $N (Lam $m (Ap $m (@ (Psi (Lam $z (Ab (Plug $E $z))))) $A))))) ".")))
       "转向右边, 需要考虑两种情形. 假设" $N "不是值, 那么"
       (MB (deriv0 (OH $M_1)
                   $= (Ci (@ (Cl (Ap $N (Lam $z (Ab (Plug $E $z)))) $A)))
                   $= (: (Ci (@ (Cl $N (Lam $m (Ap $m (Psi (Lam $z (Ab (Plug $E $z)))) $A))))) ",")))
       "左右两边相等. 另一方面, 假设" $N "是一个值. 观察左边, 我们有"
       (MB (Red (OH $M_0) $->b+ (Ci (@ (Ap (Psi $N) (Psi (Lam $z (Ab (Plug $E $z)))) $A)))) ",")
       "而在右边我们有"
       (MB (deriv0 (OH $M_1)
                   $= (Ci (@ (Cl (Ap $N (Lam $z (Ab (Plug $E $z)))) $A)))
                   $= (: (Ci (@ (Ap (Psi $N) (Psi (Lam $z (Ab (Plug $E $z)))) $A))) ",")))
       "它与左边相等.")
    (P "最后, 对于引理的第三部分, 假设"
       (MB (Tab "right center left"
                (list $M_0 $= (: (Cc (Lam $k (Plug $E (Ab $N)))) ","))
                (list $M_1 $= (: (Cc (Lam $k $N)) "."))))
       "在左边我们有"
       (MB (deriv0 (OH $M_0)
                   $= (Ci (@ (Cl (Plug $E (Ab $N)) $A)))
                   $= (Ci (@ (Cl (Ab $N) (^ $A $E))))
                   $= (: (Ci (@ (Cl $N $A))) ",")))
       "它等于" (OH $M_1) ". {译注: 原文此处第一行漏掉了" (Q (: $: $A)) ".}"))
   ((Lemma #:id "lem-17")
    "所有" (St $C:script) "步骤的序列都是有穷的.")
   ((proof)
    "任何" (St $C:script) "步骤的序列都必然具有如下形式"
    (MB (Tab "right center left center left"
             (list $M_0 $propto (Plug $E_1 (Cc $M_1)) (St $C:script) (Ap $M_1 $V_1))
             (list $ $propto (Ap (Plug $E_2 (Cc $M_2)) $V_1) (St $C:script) (Ap $M_2 $V_2))
             (list $ $..c $..c $ $..c)
             (list $ $propto (Ap (Plug (_ $E $i) (Cc $M_i)) (_ $V (&- $i $1))) (St $C:script) (Ap $M_i $V_i))
             (list $ $..c $..c $ $..c)))
    "其中" (&= $V_1 (Lam $z (Ab (Plug $E_1 $z)))) ", "
    (&= (_ $V (&+ $i $1)) (Lam $z (Ab (Ap (Plug (_ $E (&+ $i $1)) $z) $V_i))))
    ". 这个序列必然是有穷的, 因为每个" (_ $M (&+ $i $1)) "都是" $M_i "的真子项, 而所有的项都具有有穷的深度.")
   (P "用本质上相同的论证, 我们可以证明下面的引理.")
   ((Lemma #:id "lem-18")
    "只由" (St $tC) "和" (St $tA) "规则的应用组成的求值序列都是有穷的.")
   (P "现在我们可以证明本章的主要结果.")
   ((proof)
    (B "(" (Ref "thm-9") "的证明) ")
    "令" $M "是一个类型为" $alpha "的带类型IS项. 假设存在一个无穷的求值序列"
    (MB (: (Cc (Lam (Ty $k (Ng $alpha)) $M_0)) (St $t) (Cc (Lam (Ty $k (Ng $alpha)) $M_1)) (St $t) $..c))
    "其中" (&= $M_0 (Ap $k $M)) ". 令" (&= $N_i (Cc (Lam $k $M_i))) "且" (&= $Q_i (OH $N_i))
    ". 那么由"
    (Ref "lem-11") ","
    (MB (: $Q_0 $->b* $Q_1 $->b* $..c))
    "其中只有当从" $Q_i "到" (_ $Q (&+ $i $j)) "的求值子序列只由" (St $tC) "和" (St $tA)
    "步骤组成时, 才可能有" (&= $Q_i (_ $Q (&+ $i $1)) $..c (_ $Q (&+ $i $j)))
    ". 由于由" (Ref "lem-18") "每个这样的子序列都是有穷的, 必然能找到一个无穷的子序列"
    (MB (: $Q_0 $->b+ $Q^_1 $->b+ $Q^_2 $->b+ $..c))
    "然而, 由于" $Q_0 "是良类型的 (类型为" (Ar* $alpha) "), 这与简单类型" $lambda
    "项是强正规化的这一众所周知的事实相矛盾. 因此, 不可能存在从" $M "开始的无穷求值序列.")
   (H2. "结论")
   (P "本文表明, 可以在经典命题逻辑与包含类似于Scheme的" (Code "call/cc")
      "的控制算子的带类型Idealized Scheme之间定义一个公式即类型对应. 然而应该注意, "
      "本文仅仅给出了经典逻辑与Idealized Scheme之间的一个" (Em "形式的")
      "对应. 此时仍然存在这样一个问题: 为什么会有任何对应呢? 是否存在一个支撑这一对应的"
      (Q "更深层的原因") ", 目前还不清楚.")
   (P "[注: 就在这次会议的发表截止日期之前不久, 有人让我注意到了Andrzej Filinski的工作 "
      (Cites 6 5) ". 他的工作或许能为本文所描述的对应提供一个" (Q "更深层的原因")
      ". 然而由于时间不足, 我未能对此进行彻底的研究. Filinski定义了对称" $lambda
      "演算 (SLC), 它对值和延续给出了对称的处理. 然后他发展了这个语言的一个范畴模型, "
      "在其中值和延续是对偶的概念. 控制算子的经典类型在这一设定中似乎是自然地出现的.]")
   (H2. "致谢")
   (P "我要感谢Matthias Felleisen把我引向" (Code "call/cc") ", 花了许多时间耐心地讲解他在这一领域的工作, "
      "并对本文的草稿提出了意见. 我要感谢Bob Harper对本文草稿的意见, 以及他让我注意到了Andrzej Filinski的工作.")
   (H2 "参考文献")
   (Bib
    (list "M. Felleisen. " (I "The calculi of " (_ $lambda $v) "-CS conversion: a syntactic theory of control "
                              "and state in imperative higher-order programming languages")
          ". PhD thesis, Indiana University, 1987. Technical Report No. 226.")
    (list "M. Felleisen and D. Friedman. Control operators, the secd-machine, and the " $lambda "-calculus. In "
          (I "Formal Description of Programming Concepts III") ", pages 131&ndash;141. North-Holland, 1986.")
    (list "M. Felleisen, D. Friedman, E. Kohlbecker, and B. Duba. Reasoning with continuations. In "
          (I "Proceedings of the First Symposium on Logic in Computer Science")
          ", pages 131&ndash;141. IEEE, 1986.")
    (list "M. Felleisen, D. Friedman, E. Kohlbecker, and B. Duba. A syntactic theory of sequential control. "
          (I "Theoretical Computer Science") ", 52(3):205&ndash;237, 1987.")
    (list "A. Filinski. Declarative continuations: An investigation of duality in programming language semantics. In "
          (I "Summer Conference on Category Theory and Computer Science, Manchester, UK")
          ". Springer-Verlag, 1989. to appear in the LNCS series.")
    (list "A. Filinski. Declarative continuations and categorical duality. Master's thesis, "
          "University of Copenhagen, Copenhagen, Denmark, August 1989. DIKU Report 89/11, Computer Science Department.")
    (list "M. J. Fischer. Lambda calculus schemata. In " (I "Proc. ACM Conference on Proving Assertions About Programs")
          ", pages 104&ndash;109, 1972. SIGPLAN Notices 7.1.")
    (list "J.-Y. Girard, P. Taylor, and Y. Lafont. " (I "Proofs and Types") ", volume 7 of "
          (I "Cambridge Tracts in Computer Science") ". Cambridge University Press, 1989.")
    (list "R. J. Hindley and J. Seldin. " (I "Introduction to Combinators and " $lambda "-Calculus")
          ". London Mathematical Society Student Texts. Cambridge University Press, 1986.")
    (list "W. Howard. The formulae-as-types notion of construction. In J. P. Seldin and J. R. Hindley, editors, "
          (I "To H. B. Curry: Essays on Combinatory Logic, Lambda-Calculus, and Formalism")
          ", pages 479&ndash;490. Academic Press, NY, 1980.")
    (list "P. Landin. The mechanical evaluation of expressions. " (I "Computer Journal") ", 6(4), 1964.")
    (list "P. Landin. The next 700 programming languages. " (I "Commun. ACM") ", 9(3):157&ndash;166, 1966.")
    (list "A. R. Meyer and M. Wand. Continuation semantics in typed lambda-calculi (summary). In R. Parikh, editor, "
          (I "Logics of Programs") ", pages 219&ndash;224. Springer-Verlag, 1985. Lecture Notes in Computer Science, Volume 193.")
    (list "G. Plotkin. Call-by-name, call-by-value and the " $lambda "-calculus. "
          (I "Theoretical Computer Science") ", 1:125&ndash;159, 1975.")
    (list "D. Prawitz. " (I "Natural Deduction") ". Almquist and Wiksell, 1965.")
    (list "J. Rees and W. Clinger. The revised" (Sup "3") " report on the algorithmic language scheme. "
          (I "SIGPLAN Notices") ", 21(12):37&ndash;79, 1986.")
    (list "G. L. Steele. " (I "Common Lisp: The Language") ". Digital Press, Bedford, MA, 1984.")
    (list "S. Stenlund. " (I "Combinators, Lambda-Terms and Proof Theory") ". D. Reidel, Dordrecht, Holland, 1972."))
   )))
