#lang racket
(provide thunk:cbpv_siglog.html)
(require SMathML)
(define-Entry*
  (FigEntry "图" "figure"))
;html helpers
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (CTable
      (Tr (Td x) ...)
      ...))))
(define (Row . x*) (apply Tr (map Td x*)))
(define (Hd . html*)
  (keyword-apply Th '(#:attr*) '(((style "text-align: left; white-space: nowrap"))) html*))
(define (Center . html*)
  (keyword-apply Div '(#:attr*) '(((style "text-align: center"))) html*))
;layout
(define (Txt . x*)
  (apply : (map (lambda (x) (if (string? x) (Mtext x) x)) x*)))
(define (Tab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define (Cases . row*)
  (: $lc (apply Tab "left left" row*)))
(define $quad (Mspace #:attr* '((width "1em"))))
(define (Side . x*) (: $quad (apply Txt x*)))
(define sp (&split 1))
(define split2 (&split 2))
(define split16 (&split 16))
(define (Alt . x*)
  (apply split2 (add-between x* $\|)))
;rules
(define (Prems p*)
  (cond ((null? p*) $)
        ((null? (cdr p*)) (car p*))
        (else
         (Tab #:attr* '((rowalign "bottom")
                        (columnspacing "1.5em")
                        (displaystyle "true"))
              "center" p*))))
(define (Inf . j*)
  (let-values (((p* c) (split-at-right j* 1)))
    (~ #:attr* '((displaystyle "true")) (Prems p*) (car c))))
;a rule with a side condition on the right
(define (InfS side . j*)
  (: (apply Inf j*) $quad side))
(define (Rules . r*)
  (MB (apply Tab #:attr* '((rowspacing "1.2em") (displaystyle "true"))
             "center" (map list r*))))
;fonts
(define (Kw s) (Mi s #:attr* '((mathvariant "monospace"))))
(define (Rm s) (Mi s #:attr* '((mathvariant "normal"))))
(define (Sf s) (Mi s #:attr* '((mathvariant "sans-serif"))))
(define (Bf s) (Mi s #:attr* '((mathvariant "bold"))))
;computation types are underlined
(define (Ub x)
  (Munder #:attr* '((accentunder "true"))
          x (Mo "&UnderBar;" #:attr* '((stretchy "true")))))
(define (Vec x)
  (Mover #:attr* '((accent "true"))
         x (Mo "&rarr;" #:attr* '((stretchy "true")))))
(define-syntax-rule (define-kw* (id s) ...)
  (begin
    (define id (Kw s))
    ...))
(define-kw*
  (k:let "let")
  (k:be "be")
  (k:thunk "thunk")
  (k:force "force")
  (k:return "return")
  (k:to "to")
  (k:match "match")
  (k:as "as")
  (k:in "in")
  (k:inl "inl")
  (k:inr "inr")
  (k:rec "rec")
  (k:fold "fold")
  (k:unfold "unfold")
  (k:choose "choose")
  (k:error "error")
  (k:print "print")
  (k:read "read")
  (k:new "new")
  (k:if "if")
  (k:then "then")
  (k:else "else")
  (k:nil "nil")
  (k:letstk "letstk")
  (k:changestk "changestk")
  (k:bool "bool")
  (k:nat "nat")
  (k:loc "loc")
  (k:X "X")
  (k:l "l"))
(define-syntax-rule (define-sf* (id s) ...)
  (begin
    (define id (Sf s))
    ...))
(define-sf*
  (s:let "let")
  (s:be "be")
  (s:match "match")
  (s:as "as")
  (s:inl "inl")
  (s:inr "inr")
  (s:left "left")
  (s:right "right")
  (s:up "up")
  (s:id "id"))
;variables
(define $vx (Rm "x"))
(define $vy (Rm "y"))
(define $vz (Rm "z"))
(define $vf (Rm "f"))
(define $vw (Rm "w"))
(define $ih (Mi "&icirc;"))
(define $iI (&in $i $I))
(define $iN (&in $i $NN))
(define $ihI (&in $ih $I))
(define $ihN (&in $ih $NN))
(define $Γ^ (&prime Γ))
(define $B_ (Ub $B))
(define $C_ (Ub $C))
(define $A_ (Ub $A))
(define $B_^ (Ub $B^))
(define $X_ (Ub k:X))
(define (B_ i) (Ub (_ $B i)))
(define $B_i_ (B_ $i))
(define $B_ih_ (B_ $ih))
(define $A_ih (_ $A $ih))
(define $M_ih (_ $M $ih))
(define $N_ih (_ $N $ih))
(define $l^:tt (&prime k:l))
;operators
(define $Pi:op (Mo "&Pi;"))
(define $~> (Mo "&#8669;"))
(define $Dn (Mo "&dArr;" #:attr* '((stretchy "false"))))
(define $Up (Mo "&uArr;" #:attr* '((stretchy "false"))))
(define $dn (Mo "&darr;"))
(define $err (Mo "&#8623;"))
(define $:: (Mo "::"))
(define $++ (Mo "&#x29FA;"))
(define $dis (Mo "&bull;"))
(define $asgn (Mo ":="))
(define $** (Mo "&lowast;&lowast;"))
(define $ast (Mo "&lowast;"))
(define $hash (Mo "#"))
(define-infix*
  (&Pi $Pi:op)
  (&~> $~>)
  (&Dn $Dn)
  (&dn $dn)
  (&err $err)
  (&:: $::)
  (&++ $++)
  (&dis $dis)
  (&asgn $asgn)
  (&** $**)
  (&ast $ast)
  (&hash $hash))
(define $dot0 (Mo "." #:attr* '((lspace "0") (rspace "0"))))
(define (Left x) (: x $dot0 s:left))
(define (Right x) (: x $dot0 s:right))
;types
(define (Ty F X) (: F $af X))
(define (UT X) (Ty $U X))
(define (FT X) (Ty $F X))
(define (Sum u x) (sum u x))
(define (Prod u x) (prod u x))
(define $SumA (Sum $iI $A_i))
(define $ProdB (Prod $iI $B_i_))
(define (RecT X A) (sp k:rec (: X $.) A))
;terms
(define (Ap . x*) (apply (&split 0.3) x*))
(define (Bind x) (: x $.))
(define (Lam x M) (sp (: $lambda x $.) M))
(define (LamFam M) (_ (: $lambda (par0 (sp (Bind $i) M))) $iI))
(define (Fam x) (_ (par0 x) $iI))
(define (Ret V) (sp k:return V))
(define (Thk M) (sp k:thunk M))
(define (Fo V) (sp k:force V))
(define (To M x N) (sp M k:to (Bind x) N))
(define (ToK x N) (sp k:to (Bind x) N))
(define (LetV x V M) (sp k:let (: (Vec (sp x k:be V)) $.) M))
(define (In i V) (sp (_ k:in i) V))
(define (Match V pat M) (sp k:match V k:as (Bind pat) M))
(define (MatchSum V M) (sp k:match V k:as (Fam (sp (_ k:in $i) (Bind $vx) M))))
(define (Pr a b) (ang0 (&cm a b)))
(define $unit (ang0 $))
(define (Sb M . s*) (: M (apply li0 s*)))
(define (Pg M V) (: V (Mo "&lsquo;" #:attr* '((lspace "0") (rspace "0"))) M))
;judgements
(define (Vd^ s) (^ $vdash (Rm s)))
(define $vd:v (Vd^ "v"))
(define $vd:c (Vd^ "c"))
(define $vd:k (Vd^ "k"))
(define (J G M A) (: G $vdash (&: M A)))
(define (Jv G V A) (: G $vd:v (&: V A)))
(define (Jc G M B) (: G $vd:c (&: M B)))
(define (Jk G K B C) (: G $vd:k (&: K (&==> B C))))
(define (Ext . x*) (apply &cm x*))
(define $Γx:A (Ext Γ (&: $vx $A)))
;semantics
(define (Db x) (&db0 x))
(define (At X w) (: X $af w))
(define (DbW X w) (At (Db X) w))
(define (Res X w x) (_^ (Db X) x w))
(define (Upd rho x a) (: rho (li0 (&\|-> x a))))
(define $bot $bottom)
(define $ctxprod (Prod (&in (par0 (&: $vx $A)) Γ) (Db $A)))
(define (Up x) (app s:up x))
;an arrow stretched to the width of its label plus k em on each side
(define (Pad k l)
  (define m (Mspace #:attr* `((width ,(format "~aem" k)))))
  (: m l m))
(define (Arrow s under? k l)
  ((if under? Munder Mover)
   (Mo s #:attr* '((stretchy "true"))) (Pad k l)))
(define (Rarr l) (Arrow "&rarr;" #f 0.8 l))
(define (Rarr_ l) (Arrow "&rarr;" #t 0.8 l))
(define $se-arr (Mo "&searr;"))
(define $ne-arr (Mo "&nearr;"))
(define $d-arr (Mo "&darr;"))
(define $u-arr (Mo "&uarr;"))
(define $adj:perp (Mo "&perp;"))
(define (CD . row*)
  (apply Tab #:attr* '((rowspacing "0.4em") (columnspacing "0.3em")) "center" row*))
;two parallel arrows X => Y labelled above and below
(define (Par2 X top bot Y)
  (: X (Tab #:attr* '((rowspacing "0")) "center" (list (Rarr top)) (list (Rarr_ bot))) Y))
(define (Adj V F U D)
  (: V
     (Tab #:attr* '((rowspacing "0")) "center"
          (list (Arrow "&rarr;" #f 2.5 F))
          (list $adj:perp)
          (list (Arrow "&larr;" #t 2.5 U)))
     D))
(define (Cat s) (Bf s))
(define $Set (Cat "Set"))
(define $Rel (Cat "Rel"))
(define $Cpo (Cat "Cpo"))
(define $Cppo (_ (Cat "Cppo") (Mo "&multimap;")))
(define $Alg_s (_ (Cat "Alg") $s))
(define $W^op (^ $W:script (Sf "op")))
;worlds
(define (S_ x) (: $S $af x))
(define $x>=w (&>= $x $w))
(define $y>=x (&>= $y $x))
(define $w<=x<=y (&<= $w $x $y))
(define (thunk:cbpv_siglog.html)
  (parameterize ([local-entry? #f])
  (TnTmPrelude
   #:title "Call-By-Push-Value"
   #:css "styles.css"
   (H1. "Call-By-Push-Value")
   (P "Paul Blain Levy (University of Birmingham, 英国). 原文标题为" (Q "Call-By-Push-Value")
      ", 载于ACM SIGLOG News, 第9卷第2期, 第7-29页, 2022年4月.")
   (H2 "翻译术语对照")
   (SimpleTable
    ("英文" "中文")
    ("call-by-value (CBV) / call-by-name (CBN)" "按值调用 / 按名调用")
    ("computational effect / effectful" "计算效应 / 带效应的")
    ("value / computation" "值 / 计算")
    ("value type / computation type" "值类型 / 计算类型")
    ("thunk / force / return" "thunk / 强制 / 返回")
    ("terminal" "终项")
    ("typing context / variable declaration / judgement" "定型上下文 / 变量声明 / 判断")
    ("infinitary / finitary" "无穷的 / 有穷的")
    ("semantic environment / semantic coherence" "语义环境 / 语义相干性")
    ("weakening / substitution" "弱化 / 代换")
    ((Span $beta "-law / " $eta "-law / sequencing law")
     (Span $beta "律 / " $eta "律 / 定序律"))
    ("ground type / observationally equivalent" "基本类型 / 观察等价的")
    ("big-step / medium-step semantics" "大步 / 中步语义")
    ("evaluation relation" "求值关系")
    ("stack / top-level type / configuration" "栈 / 顶层类型 / 格局")
    ("dismantling / concatenation" "拆解 / 拼接")
    ("continuation / pure continuation law" "延续 / 纯延续律")
    ("isorecursive type / divergent" "同构递归类型 / 发散的")
    ("signature / well-founded" "签名 / 良基的")
    ("store / cell / world / state" "存储 / 单元 / 世界 / 状态")
    ("stack variable / stack context" "栈变量 / 栈上下文")
    ("execution value / execution computation" "执行值 / 执行计算")
    ("observational preorder / lifted / strict" "观察预序 / 提升 / 严格的")
    ("(computational) adequacy" "(计算)充分性")
    ("carrier / pointed set" "载体 / 点集")
    ("possible behaviour" "可能行为")
    ("natural / dinatural" "自然的 / 双自然的")
    ("idealized stack" "理想化的栈")
    ("operator-first / operand-first" "运算符优先 / 操作数优先")
    ("fine-grain call-by-value" "细粒度按值调用")
    ("adjunction / left (right) adjoint" "伴随 / 左(右)伴随"))
   (H2 "摘要")
   (P "call-by-push-value (CBPV) 是一种带类型的" $lambda
      "演算, 它在计算效应的研究中起着基础性的作用. 本文意在成为一篇易于理解的导论. "
      "我感谢Mike Mislove和SIGLOG邀请我阐述我最喜爱的课题之一.")
   (H2. "引言" #:id "introduction")
   (H3. "函数式编程的演算: 纯的与带效应的" #:id "calculi")
   (P "编程语言语义学是这样一个领域: 我们在其中研究简单的编程语言或者说演算, "
      "其中每一个都可以有各种形式的数学描述. 首先, " (Em "句法")
      "提供了构造表达式 (类型和项) 的方式, 而程序是一种特殊的项. "
      (Em "操作语义") "规定了如何对程序求值. 与之相对, " (Em "指称语义")
      " (或者说" (Em "模型") ") 为每个表达式 (类型或项) 提供一个" (Q "指称")
      "或者说意义. 它是组合地做到这一点的, 即把构造表达式的每种方式解释为指称上的一个运算. "
      "最后, " (Em "公理理论") ", 例如等式理论, 提供了一种对表达式进行推理的形式方式.")
   (P "在许多值得关注的演算之中, 简单类型" $lambda
      "演算尤为突出. 它可以被看作一种纯函数式编程语言: 当一个程序被求值时, "
      "所发生的一切就是返回结果.")
   (P "然而, 许多值得关注的程序并不是纯函数式的, 因为它们涉及" (Em "计算效应")
      ". 效应可以被定义为添加到函数式程序之中的一种" (Q "命令式特性")
      ", 或者也许更准确地说, 是一条" (Q "给解释器的指令")
      ". 例如: 引发错误; 打印; 交互式输入; 做出不确定的或者概率性的选择; "
      "永远运行下去 (通过迭代或递归); 读写内存; 生成新的存储单元; 保存和恢复执行栈.")
   (P "CBPV是简单类型" $lambda
      "演算的一个变体, 它纳入了计算效应, 从而综合了函数式编程和命令式编程. "
      "它是在我的书和相关论文 [Levy 2004; 2001; 1999; 2006a; 2005] 中被表述和发展的, "
      "建立在大量更早的研究之上, 特别是 [Moggi 1991; Filinski 1996].")
   (P "CBPV的基本原则是区分" (Em "值") "和" (Em "计算")
      ", 函数被归类为计算. 这种区分并不像看上去那么截然, 因为每个计算都对应着一个值, "
      "称为它的" (Em "thunk") ", 它可以在需要的时候被" (Em "强制") " (即执行).")
   (P "CBPV的一个特别之处在于, 它同时" (Em "包含")
      "了带效应的简单类型" $lambda "演算的按值调用 (CBV) 和按名调用 (CBN) 版本. "
      "我所说的" (Q "包含")
      ", 不仅是指CBV和CBN可以被翻译到CBPV之中, 而且是指这些变换保持了所有已知形式的语义. "
      "这包括操作语义和抽象机语义, 也包括使用domain理论, 可能世界, 延续, 博弈等等的指称模型. "
      " {原注: 严格来说, 操作语义只是在不计管理性归约的意义下被保持, "
      "指称语义只是在同构的意义下被保持, 但这些都是小问题.} "
      "这一现象表明, 从语义的观点来看, CBV和CBN简单类型" $lambda
      "演算不过是CBPV的子系统而已.")
   (P "因此, 尽管在1990年代, 把每一项语义研究做两遍 (一遍针对CBV, 一遍针对CBN) 是普遍的做法, "
      "但现在这已经不再必要了. 我们可以只在CBPV中工作, "
      "而这样做能给出一种以前所缺乏的精确而细粒度的理解. 例如, 人们为CBN和CBV发展了博弈模型 "
      "[Hyland and Ong 2000; Nickau 1996; McCusker 2000; Abramsky and McCusker 1998; "
      "Honda and Yoshida 1997], 它们涉及两种走步, 被称为" (Q "提问") "和" (Q "回答")
      ". 它们分别对应于CBPV中的强制运算和返回运算 [Levy 2004, Chapter 8], "
      "而CBN和CBV演算并没有把这两种运算明确表达出来.")
   (P "在CBPV中工作还有其他的优势. 例如, 在有类型递归 (" (Ref "effects")
      ") 的情况下, CBV可以表达简单列表, CBN可以表达惰性列表, 因此CBPV两者都可以表达. "
      " {原注: 在CBV中, 尽管原则上可以用thunk来表达惰性列表, "
      "但是要正确地写出 (例如) 拼接运算, 甚至只是写出它的类型, 都颇具挑战. "
      "亦见 [MacQueen et al. 1998].} "
      "CBPV还提供了编译器可以利用的优化, " (Ref "cbv-cbn") "给出了一个例子.")
   (P "名字" (Q "call-by-push-value")
      "有时受到批评, 因为CBPV本质上并不是关于栈的使用的, 至少不比CBV和CBN更是如此. "
      "我选择这个名字, 是因为在CBN的栈机器 (即所谓的" (Q "Krivine机")
      ") 中, 函数应用会导致一个项被压栈, 而在CBPV的版本中, 它会导致一个值被压栈. "
      "(这在" (Ref "stacks") "中有解释.) 所以, 在另一种历史中, CBN会被称为"
      (Q "call-by-push") ", 那时我们就可以说call-by-push-value结合了call-by-push和call-by-value.")
   (H3. "本文概览" #:id "overview")
   (P "为了铺垫, 我们从对简单类型" $lambda "演算的描述开始 (" (Ref "pure")
      "). 它和被称为" $beta "律与" $eta
      "律的特殊等式一起, 构成了典范的纯函数式编程语言. "
      "其中" (Q "纯") "一词的意思是排除了效应.")
   (P "然后我们转向CBPV, 它修改了简单类型" $lambda "演算以允许纳入效应, 同时保留了所有的"
      $beta "律和" $eta "律. 我们给出句法, 并用一个解释器 ("
      (Ref "values-computations") ") 以及涉及栈项的CK机 (" (Ref "stacks")
      ") 给出操作语义. 我们为各种计算效应给出句法和操作语义 (" (Ref "effects")
      "), 然后为每种扩展给出一个指称模型 (" (Ref "denotational")
      "), 并注意用计算上的想法来启发每个模型. " (Ref "cbv-cbn")
      "介绍CBPV的CBV子系统和CBN子系统, 我们在" (Ref "wrapping-up") "中作结.")
   (H2. "纯函数式编程" #:id "pure")
   (H3. "集合与元素的记号" #:id "notation")
   (P "让我们从一些数学记号开始. 对于集合" $A "和" $B ", 我们用" (&-> $A $B) "或" (^ $B $A)
      "表示从" $A "到" $B "的所有函数的集合. 我们用" (&c* $A $B) "表示集合"
      (setI (Pr $a $b) (&cm (&in $a $A) (&in $b $B))) ", 用" (&+ $A $B) "表示带标签的并"
      (&cup (setI (sp s:inl $a) (&in $a $A)) (setI (sp s:inr $b) (&in $b $B)))
      ", 其中" (&def= (sp s:inl $a) (Pr $0 $a)) "且" (&def= (sp s:inr $b) (Pr $1 $b))
      ". 我们用" $1 "表示单元素集" (en0 $unit) ", 用" $0 "表示空集.")
   (P "我们用" $lambda "表示函数抽象, 例如" (sp (: $lambda (^ $x $NN) $.) (&+ $x $3))
      "是把自然数" $x "映到" (&+ $x $3) "的函数. 并且我们把应用写成并置, 所以"
      (Ap (@ (sp (: $lambda (^ $x $NN) $.) (&+ $x $3))) $5) "是" $8 ".")
   (P "我们用" s:let "表示一列局部定义, 所以"
      (sp s:let (: (tu0 (sp $x s:be $3) (sp $y s:be $4)) $.) (&+ $x $y)) "是" $7
      ". 对于有序对" $x ", 我们用" (Left $x) "表示它的左分量, 用" (Right $x)
      "表示它的右分量. 最后, 我们用" s:match "表示模式匹配, 所以"
      (sp s:match (sp s:inl $8) s:as
          (tu0 (sp s:inl (Bind $x) (&+ $x $2)) (sp s:inr (Bind $y) (&+ $y $3))))
      "是" (Mn "10") ", 而" (sp s:match (Pr $3 $5) s:as (Bind (Pr $x $y)) (&+ $x $y)) "是" $8 ".")
   (H3. "形式句法" #:id "syntax")
   (P "简单类型" $lambda "演算是" (Ref "notation") "所给出的记号的形式化版本. 它的类型如下."
      (MB (: $A $::= (Alt $0 (&+ $A $A) $1 (&c* $A $A) (&-> $A $A))))
      "可以加入额外的" (Q "基类型") ", 但我们不会这样做. "
      "我要强调, 对于我们的目的而言, 所有的类型构造子都同等重要, "
      "尽管有些作者只包含" $-> "而略去或淡化其他的构造子.")
   (P "一个" (Em "变量声明") (&: $vx $A) "由一个变量和一个类型组成. 一个" (Em "定型上下文")
      Γ "是这种声明的一个列表, 其中没有变量被声明超过一次. 判断" (J Γ $M $A)
      "意在表达" $M "是一个类型为" $A "的项, 并且它的自由变量都以适当的类型出现在" Γ
      "之中. 现在让我们来看这个判断的定型规则.")
   (P "变量和局部定义的规则如下:"
      (MB (split16
           (Inf (&in (par0 (&: $vx $A)) Γ) (J Γ $vx $A))
           (Inf (Vec (J Γ $N $A)) (J (Ext Γ (Vec (&: $vx $A))) $M $B)
                (J Γ (LetV $vx $N $M) $B))))
      "其中向量记号" (Vec $b) "代表" (&cm $b_0 $..h (_ $b (&- $n $1))) ". 类型" (&-> $A $B)
      "有一条引入规则"
      (MB (Inf (J $Γx:A $M $B) (J Γ (Lam $vx $M) (&-> $A $B))))
      "和一条消去规则"
      (MB (Inf (J Γ $M (&-> $A $B)) (J Γ $N $A) (J Γ (Ap $M $N) $B)))
      (&+ $A $B) "的引入规则如下:"
      (MB (split16
           (Inf (J Γ $M $A) (J Γ (sp k:inl $M) (&+ $A $B)))
           (Inf (J Γ $M $B) (J Γ (sp k:inr $M) (&+ $A $B)))))
      "而" (&+ $A $B) "和" $0 "的消去规则如下:"
      (MB (split16
           (Inf (J Γ $N (&+ $A $B)) (J $Γx:A $M $C) (J (Ext Γ (&: $vy $B)) $M^ $C)
                (J Γ (sp k:match $N k:as (tu0 (sp k:inl (Bind $vx) $M) (sp k:inr (Bind $vy) $M^))) $C))
           (Inf (J Γ $N $0) (J Γ (sp k:match $N k:as (par0 $)) $C))))
      (&c* $A $B) "和" $1 "的引入规则如下:"
      (MB (split16
           (Inf (J Γ $M $A) (J Γ $N $B) (J Γ (Pr $M $N) (&c* $A $B)))
           (Inf (J Γ $unit $1))))
      "这些类型的消去规则可以用投影给出:"
      (MB (split16
           (Inf (J Γ $M (&c* $A $B)) (J Γ (Left $M) $A))
           (Inf (J Γ $M (&c* $A $B)) (J Γ (Right $M) $B))))
      "或者用模式匹配给出:"
      (MB (split16
           (Inf (J Γ $N (&c* $A $B)) (J (Ext Γ (&: $vx $A) (&: $vy $B)) $M $C)
                (J Γ (Match $N (Pr $vx $vy) $M) $C))
           (Inf (J Γ $N $1) (J Γ $M $C)
                (J Γ (Match $N $unit $M) $C))))
      " {译注: 原文最后一条规则的第二个前提写作" (J (: Γ $cm) $M $C)
      ", 多了一个逗号, 应为笔误.}")
   (H3. "无穷扩展" #:id "infinitary")
   (P "简单类型" $lambda "演算有一个无穷扩展, 它具有以下类型:"
      (MB (: $A $::= (Alt $0 (&+ $A $A) $1 (&c* $A $A) (&-> $A $A)
                          (Sum $iN $A_i) (Prod $iN $A_i))))
      "类型" (Sum $iN $A_i) "具有以下引入规则和消去规则:"
      (MB (split16
           (InfS $ihN (J Γ $M $A_ih) (J Γ (In $ih $M) (Sum $iN $A_i)))
           (Inf (J Γ $N (Sum $iN $A_i)) (_ (par0 (J (Ext Γ (&: $vx $A_i)) $M_i $B)) $iN)
                (J Γ (sp k:match $N k:as (_ (par0 (sp (_ k:in $i) (Bind $vx) $M_i)) $iN)) $B))))
      " {译注: 原文消去规则中的两处下标写作" $iI ", 结论中的类型写作" $B_
      ", 这里按上下文改为" $iN "和" $B ".} "
      "类型" (Prod $iN $A_i) "具有以下引入规则和消去规则:"
      (MB (split16
           (Inf (_ (par0 (J Γ $M_i $A_i)) $iN)
                (J Γ (_ (: $lambda (par0 (sp (Bind $i) $M_i))) $iN) (Prod $iN $A_i)))
           (InfS $ihN (J Γ $M (Prod $iN $A_i)) (J Γ (Ap $M $ih) $A_ih))))
      "此后我们将包含这些额外的类型, 但偏好坚持有穷句法的读者可以忽略它们. 我们把"
      (&def= k:bool (&+ $1 $1)) "和" (&def= k:nat (Sum (&in $n $NN) $1))
      "作为缩写, 并带有通常的常量.")
   (H3. "指称语义: 集合与函数" #:id "sets-functions")
   (P "我们为这个演算配备一个指称语义. 首先, 每个类型" $A "指称一个集合" (Db $A)
      ". 它是通过对" $A "归纳给出的, 使用诸如"
      (MB (&def= (Db (&-> $A $B)) (&-> (Db $A) (Db $B))))
      "这样的子句. 我要强调, 左边的" $-> "是一个形式符号, 而右边的" $->
      "是集合上的一个运算. 每个定型上下文" Γ "也指称一个集合, 由下式给出"
      (MB (&def= (Db Γ) (prod (&in (par0 (&: $vx $A)) Γ) (Db $A))))
      "这个集合的元素被称为一个" (Em "语义" Γ "-环境") ", 因为它为每个变量提供一个元素.")
   (P "最后, 每个项" (J Γ $M $B) "指称一个从" (Db Γ) "到" (Db $B) "的函数. 它写作"
      (Db (J Γ $M $B)) ", 简写为" (Db $M) ", 并且是通过对推导归纳如下定义的:"
      (MB (Tab "left center left"
               (list (Db $vx) $: (&\|-> $rho (app $rho $vx)))
               (list (Db (Lam $vx $M)) $:
                     (&\|-> $rho (sp (: $lambda (&in $a (Db $A)) $.)
                                     (appl (Db $M) $rho (&\|-> $vx $a)))))
               (list (Db (Ap $M $N)) $:
                     (&\|-> $rho (Ap (@ (At (Db $M) $rho)) (@ (At (Db $N) $rho)))))))
      "等等. 严格来说, 我们必须证明" (Em "语义相干性")
      ", 即一个判断" (J Γ $M $B) "的任意两个推导都导致相同的指称这一性质. "
      "或者, 也可以在句法中加入足够的类型标注, 使得推导是唯一的. 此后我们忽略这个问题.")
   (H3. "弱化与代换" #:id "weakening")
   (P "如果" (&sube Γ $Γ^) ", 即" Γ "中的每个声明也出现在" $Γ^ "之中, 那么判断"
      (J Γ $M $A) "蕴涵" (J $Γ^ $M $A) ". " (Em "弱化引理") "通过环境限制从"
      (Db (J Γ $M $A)) "得到" (Db (J $Γ^ $M $A)) ".")
   (P (Em $alpha "等价") "的项, 即仅仅在约束变量的重命名上有所不同的项, "
      "可以被证明具有相同的指称. 此后我们把这样的项等同起来.")
   (P "对于定型上下文" Γ "和" $Γ^ ", 一个" (Em "代换") (&: $k (&-> Γ $Γ^))
      "把每个变量" (&in (par0 (&: $vx $A)) Γ) "送到" (&in (par0 (&: (app $k $vx) $A)) $Γ^)
      ", 并且它指称一个函数" (&: (Db $k) (&-> (Db $Γ^) (Db Γ))) ", 把" $rho "送到"
      (_ (par0 (app $rho (app $k $vx))) (&in (par0 (&: $vx $A)) Γ))
      ". 任何项" (J Γ $M $B) "都给出一个代换后的项" (J $Γ^ (Sb $M $k) $B)
      " {译注: 原文此处的类型写作" $A ", 应为笔误.}, 它就是把" $M
      "中的每个标识符" (&in (par0 (&: $vx $A)) Γ) "替换为" (app $k $vx)
      ", 并避免捕获. " (Em "代换引理") "说的是我们可以通过复合从" (Db $M) "和" (Db $k)
      "得到" (Db (Sb $M $k)) ".")
   (P "这里与范畴论有一个联系, 因为上下文和代换构成一个范畴, 而映射"
      (&\|-> Γ (Db Γ)) "给出了一个从这个范畴到" $Set "的反变函子.")
   (H3. $beta $eta "理论" #:id "beta-eta")
   (P "项之间的两种等式是重要的. 首先, 我们有" $beta
      "律, 它可以被看作一种归约机制. 例如, 这是函数的" $beta "律:"
      (MB (Inf (J Γ $N $A) (J $Γx:A $M $B)
               (J Γ (&= (Ap (@ (Lam $vx $M)) $N) (Sb $M (&/ $N $vx))) $B)))
      " {译注: 原文这里的" $lambda "抽象写作" (: $lambda $vx $. $. $M) ", 多了一个点.} "
      "这是使用投影句法的序对的一条:"
      (MB (Inf (J Γ $M $A) (J Γ $N $B)
               (J Γ (&= (Left (tu0 $M $N)) $M) $A)))
      "这是带标签的项的一条:"
      (MB (Inf (J Γ $N $A) (J $Γx:A $M $C) (J (Ext Γ (&: $vy $B)) $M^ $C)
               (J Γ (&= (sp k:match (sp k:inl $N) k:as
                            (tu0 (sp k:inl (Bind $vx) $M) (sp k:inr (Bind $vy) $M^)))
                        (Sb $M (&/ $N $vx))) $C)))
      " {译注: 原文第三个前提漏掉了" $vdash ".} "
      "还有局部定义的一条:"
      (MB (Inf (Vec (J Γ $N $A)) (J (Ext Γ (Vec (&: $vx $A))) $M $B)
               (J Γ (&= (LetV $vx $N $M) (Sb $M (Vec (&/ $N $vx)))) $B))))
   (P "其次, 我们有" $eta "律, 它可以被看作一种展开机制. 例如, 类型" (&-> $A $B) "的如下"
      $eta "律表达了这一想法: 这个类型的每个东西都是一个" $lambda "抽象:"
      (MB (Inf (J Γ $M (&-> $A $B)) (&hash $vx Γ)
               (J Γ (&= $M (Lam $vx (Ap $M $vx))) (&-> $A $B))))
      "其中新鲜性条件" (: $vx $hash Γ) "的意思是" $vx "不出现在" Γ "中. 类型"
      (&c* $A $B) "的如下" $eta "律 (使用投影句法) 表达了这一想法: 这个类型的每个东西都是一个序对:"
      (MB (Inf (J Γ $M (&c* $A $B))
               (J Γ (&= $M (tu0 (Left $M) (Right $M))) (&c* $A $B))))
      "类型" (&+ $A $B) "的如下" $eta "律表达了这一想法: 这个类型的每个东西都是由"
      k:inl "或" k:inr "构造的:"
      (MB (Inf (J Γ $N (&+ $A $B)) (J (Ext Γ (&: $vz (&+ $A $B))) $M $C) (: (&cm $vx $vy) $hash Γ)
               (J Γ (&= (Sb $M (&/ $N $vz))
                        (sp k:match $N k:as
                            (tu0 (sp k:inl (Bind $vx) (Sb $M (&/ (sp k:inl $vx) $vz)))
                                 (sp k:inr (Bind $vy) (Sb $M (&/ (sp k:inr $vy) $vz))))))
                  $C))))
   (P $beta $eta "理论被定义为包含所有" $beta "律和" $eta "律的最小同余. 我们写"
      (J Γ (&= $M $N) $A) "来表示" $M "和" $N "被等同. 定型上下文" Γ
      "是必不可少的, 因为例如等式" (J (&: $vx $0) (&= (Kw "true") (Kw "false")) k:bool)
      "成立, 但等式" (J $ (&= (Kw "true") (Kw "false")) k:bool) "不成立.")
   (P "我们可以证明" (J Γ (&= $M $N) $A) "对于所有" (&: $k (&-> Γ $Γ^)) "都蕴涵"
      (J $Γ^ (&= (Sb $M $k) (Sb $N $k)) $A) ", 并且也蕴涵" (&= (Db $M) (Db $N)) ".")
   (H2. "引入call-by-push-value" #:id "introducing")
   (H3. "前言" #:id "preface")
   (P "在本章中, 我通过" (Q "从帽子里变出来")
      "的方式介绍CBPV. 我做出这个决定是为了易于理解和简洁, "
      "但它的缺点是要求读者在一定程度上凭信任接受这个演算. 直到" (Ref "cbv-cbn")
      ", 我们才会看到来自CBV和CBN的翻译, 以及它们所产生的语义.")
   (P "(另一种做法更适合那些想要确切知道CBPV为什么被表述成这样的怀疑派读者, "
      "那就是从对CBV和CBN简单类型" $lambda
      "演算的艰苦研究开始, 包括各种句法选项和相关的语义. "
      "对所有这些语义的比较揭示出, 在每一种语义中都出现了同样的运算模式, "
      "而这个模式的组成部分就构成了CBPV. 这个故事相当漫长而复杂, "
      "但它清楚地表明CBPV是一个" (Em "经验地观察到的") "演算.)")
   (P "名字" (Q "call-by-push-value") "在" (Ref "values-computations")
      "中是难以理解的, 因为直到" (Ref "stacks") "我们才会了解到栈.")
   (H3. "值与计算" #:id "values-computations")
   (P "为了介绍CBPV, 我们从" (Em "值") "和" (Em "计算")
      "的区分开始, 前者具有值类型, 后者具有计算类型. CBPV的类型如下给出."
      (MB (Tab "left right left"
               (list (Txt "值类型") (: $A $::=)
                     (Alt (UT $B_) $1 (&c* $A $A) $0 (&+ $A $A) (Sum $iN $A_i)))
               (list (Txt "计算类型") (: $B_ $::=)
                     (Alt (FT $A) (&-> $A $B_) $1_Pi (&Pi $B_ $B_) (Prod $iN $B_i_)))))
      "这包括" $B_ "中的计算的thunk的类型" (UT $B_) ", 以及旨在返回" $A
      "中的一个值的计算的类型" (FT $A) ". 我们用" $c* "表示值类型的乘法, 用" $Pi:op
      "表示计算类型的乘法, 并分别用" $1 "和" $1_Pi "表示它们的单位. 我们把" (&Pi $A_ $B_)
      "看作集合" (en0 s:left s:right) "上的函数的类型, 把" $1_Pi
      "看作空集上的函数的类型. 我们定义类型" (&def= k:bool (&+ $1 $1)) "和"
      (&def= k:nat (Sum $iN $1)) ".")
   (P "与" (Ref "infinitary") "中一样, 无穷联结词" (Sum $iN $) "和" (Prod $iN $)
      "是可选的额外部分, 偏好坚持有穷句法的读者可以忽略它们. 下面是类型句法的一个精简表述:"
      (MB (Tab "left right left"
               (list (Txt "值类型") (: $A $::=)
                     (Alt (UT $B_) $1 (&c* $A $A) (Sum $iI $A_i)))
               (list (Txt "计算类型") (: $B_ $::=)
                     (Alt (FT $A) (&-> $A $B_) (Prod $iI $B_i_)))))
      " {译注: 原文值类型最后一项写作" (Sum $iI (_ $A $NN)) ", 应为笔误.} "
      "其中集合" $I "可以是" $empty "或" (en0 s:left s:right) "或" $NN ". " $I
      "的任何一个选定的元素写作" $ih ".")
   (P "一个" (Em "变量声明") (&: $vx $A) "由一个变量和一个值类型组成. 一个" (Em "定型上下文")
      Γ "是这种声明的一个列表, 其中没有变量被声明超过一次. 定型判断有值的" (Jv Γ $V $A)
      " (其中" $A "是一个值类型) 和计算的" (Jc Γ $M $B_) " (其中" $B_
      "是一个计算类型). 它们由" (Ref "fig-typing") "归纳地定义.")
   ((FigEntry #:id "fig-typing")
    "值" (Jv Γ $V $A) "和计算" (Jc Γ $M $B_) "的CBPV定型规则"
    (Rules
     (split16
      (InfS (&in (par0 (&: $vx $A)) Γ) (Jv Γ $vx $A))
      (InfS (Rm "let") (Vec (Jv Γ $V $A)) (Jc (Ext Γ (Vec (&: $vx $A))) $M $B_)
            (Jc Γ (LetV $vx $V $M) $B_)))
     (split16
      (Inf (Jc Γ $M $B_) (Jv Γ (Thk $M) (UT $B_)))
      (Inf (Jv Γ $V (UT $B_)) (Jc Γ (Fo $V) $B_)))
     (split16
      (Inf (Jv Γ $V $A) (Jc Γ (Ret $V) (FT $A)))
      (Inf (Jc Γ $M (FT $A)) (Jc $Γx:A $N $B_) (Jc Γ (To $M $vx $N) $B_)))
     (split16
      (InfS $ihI (Jv Γ $V $A_ih) (Jv Γ (In $ih $V) $SumA))
      (Inf (Jv Γ $V $SumA) (Jc (Ext Γ (&: $vx $A_i)) $M_i $B_)
           (Jc Γ (MatchSum $V $M_i) $B_)))
     (split16
      (Inf (Jv Γ $unit $1))
      (Inf (Jv Γ $V $1) (Jc Γ $M $B_) (Jc Γ (Match $V $unit $M) $B_)))
     (split16
      (Inf (Jv Γ $V $A) (Jv Γ $V^ $A^) (Jv Γ (Pr $V $V^) (&c* $A $A^)))
      (Inf (Jv Γ $V (&c* $A $A^)) (Jc (Ext Γ (&: $vx $A) (&: $vy $A^)) $M $C_)
           (Jc Γ (Match $V (Pr $vx $vy) $M) $C_)))
     (split16
      (Inf (Fam (Jc Γ $M_i $B_i_)) (Jc Γ (LamFam $M_i) $ProdB))
      (InfS $ihI (Jc Γ $M $ProdB) (Jc Γ (Ap $M $ih) $B_ih_)))
     (split16
      (Inf (Jc $Γx:A $M $B_) (Jc Γ (Lam $vx $M) (&-> $A $B_)))
      (Inf (Jc Γ $M (&-> $A $B_)) (Jv Γ $V $A) (Jc Γ (Ap $M $V) $B_))))
    " {译注: 原文" (Match $V $unit $M) "的定型规则的结论写作" (Jv Γ (Match $V $unit $M) $B_)
    ", 应为" $vd:c ".}")
   (P "一个" (Em "封闭") "项是没有自由变量的项. " (Em "终项") "是形如" (Ret $V) "或"
      (LamFam $M_i) "或" (Lam $vx $M) "的封闭计算. 下面的解释器说明了如何把一个封闭计算"
      (&: $M $B_) "求值为一个终项" (&: $T $B_) "."
      (Ul (Li "求值一个终项" $T ": 返回" $T ".")
          (Li "求值" (LetV $vx $V $M) ": 求值" (Sb $M (Vec (&/ $V $vx))) ".")
          (Li "求值" (To $M $vx $N) ": 首先把" $M "求值为" (Ret $V) ", 然后求值"
              (Sb $N (&/ $V $vx)) ".")
          (Li "求值" (Fo (Thk $M)) ": 求值" $M ".")
          (Li "求值" (MatchSum (In $ih $V) $M_i) ": 求值" (Sb $M_ih (&/ $V $vx)) ".")
          (Li "求值" (Match $unit $unit $M) ": 求值" $M ".")
          (Li "求值" (Match (Pr $V $V^) (Pr $vx $vy) $M) ": 求值"
              (Sb $M (&/ $V $vx) (&/ $V^ $vy)) ".")
          (Li "求值" (Ap $M $ih) ": 首先把" $M "求值为" (LamFam $N_i) ", 然后求值" $N_ih ".")
          (Li "求值" (Ap $M $V) ": 首先把" $M "求值为" (Lam $vx $N) ", 然后求值"
              (Sb $N (&/ $V $vx)) ".")))
   (P (Ref "fig-bigstep") "归纳地定义了一个单值关系" (&Dn $M $T) ", 其中" (&: $M $B_)
      "是一个封闭计算, " (&: $T $B_) "是一个终项. " (&Dn $M $T) "的预期读法是" $M
      "的求值返回" $T ", 所以" $Dn "被称为" (Em "求值") "关系. 它显然是单值的, "
      "并且可以被证明是全的 [Levy 2006a, Proposition 1].")
   ((FigEntry #:id "fig-bigstep")
    "CBPV的大步语义"
    (Rules
     (split16
      (Inf (: (&: $T $B_) (Side "终项")) (&Dn $T $T))
      (Inf (&Dn $M $T) (&Dn (Fo (Thk $M)) $T))
      (Inf (&Dn $M (Ret $V)) (&Dn (Sb $N (&/ $V $vx)) $T) (&Dn (To $M $vx $N) $T)))
     (split16
      (Inf (&Dn (Sb $M (Vec (&/ $V $vx))) $T) (&Dn (LetV $vx $V $M) $T))
      (Inf (&Dn $M $T) (&Dn (Match $unit $unit $M) $T)))
     (split16
      (Inf (&Dn $M (Lam $vx $N)) (&Dn (Sb $N (&/ $V $vx)) $T) (&Dn (Ap $M $V) $T))
      (Inf (&Dn (Sb $M (&/ $V $vx) (&/ $V^ $vy)) $T)
           (&Dn (Match (Pr $V $V^) (Pr $vx $vy) $M) $T)))
     (split16
      (Inf (&Dn $M (LamFam $N_i)) (&Dn $N_ih $T) (&Dn (Ap $M $ih) $T))
      (Inf (&Dn (Sb $M_ih (&/ $V $vx)) $T) (&Dn (MatchSum (In $ih $V) $M_i) $T)))))
   (P "一个" (Em "程序") "是一个类型为" (FT $A) "的封闭计算, 其中" $A "是一个基本类型, 例如"
      k:bool "或" k:nat ". 同样, 程序的" (Q "行为") "的定义将取决于我们所考虑的效应. "
      "当在一个程序中把两个项" (J Γ (&cm $M $N) $A)
      "中的一个替换为另一个不影响该程序的行为时, 就说这两个项是" (Em "观察等价的") ".")
   (P "CBPV等式理论如" (Ref "fig-equations")
      "所示, 所示的等式对于我们所考虑的所有效应都是观察等价. 注意, CBPV满足"
      $+ "类型的" $eta "律 (与CBN不同), 也满足" $-> "类型的" $eta "律 (与CBV不同).")
   ((FigEntry #:id "fig-equations")
    "CBPV的等式律 (省略了定型假设)"
    (Center (B $beta "律"))
    (MB (Tab "right center left"
             (list (LetV $vx $V $M) $= (Sb $M (Vec (&/ $V $vx))))
             (list (To (@ (Ret $V)) $vx $M) $= (Sb $M (&/ $V $vx)))
             (list (Fo (Thk $M)) $= $M)
             (list (MatchSum (In $ih $V) $M_i) $= (Sb $M_ih (&/ $V $vx)))
             (list (Match $unit $unit $M) $= $M)
             (list (Match (Pr $V $V^) (Pr $vx $vy) $M) $= (Sb $M (&/ $V $vx) (&/ $V^ $vy)))
             (list (Ap (LamFam $M_i) $ih) $= $M_ih)
             (list (Ap (@ (Lam $vx $M)) $V) $= (Sb $M (&/ $V $vx)))))
    (Center (B $eta "律"))
    (MB (Tab "right center left"
             (list $V $= (Fo (Thk $V)))
             (list (Sb $M (&/ $V $vz)) $=
                   (sp k:match $V k:as
                       (Fam (sp (_ k:in $i) (Bind $vx) (Sb $M (&/ (In $i $vx) $vz))))))
             (list (Sb $M (&/ $V $vz)) $= (Match $V $unit (Sb $M (&/ $unit $vz))))
             (list (Sb $M (&/ $V $vz)) $= (Match $V (Pr $vx $vy) (Sb $M (&/ (Pr $vx $vy) $vz))))
             (list $M $= (LamFam (Ap $M $i)))
             (list $M $= (Lam $vx (@ (Ap $M $vx))))))
    (Center (B "定序律"))
    (MB (Tab "right center left"
             (list $M $= (To $M $vx (Ret $vx)))
             (list (To (@ (To $P $vx $M)) $vy $N) $= (To $P $vx (@ (To $M $vy $N))))
             (list (Ap (@ (To $P $vx $M)) $ih) $= (To $P $vx (@ (Ap $M $ih))))
             (list (Ap (@ (To $P $vx $M)) $V) $= (To $P $vx (@ (Ap $M $V)))))))
   (H3. "栈" #:id "stacks")
   (P "操作语义有各种各样的形式. 到目前为止我们已经看到了其中两种: 解释器和大步语义. 另一种是"
      (Em "CK机") " [Felleisen and Friedman 1986], 其中C代表" (Q "Computation")
      " (计算), K代表" (Q "stacK")
      " (栈). 其想法是, 一个计算是用一个初始为空的栈来求值的. 当我们求值" $N
      ", 并且 (被解释器) 指示首先求值" $N "的一部分时, 其余部分就被放到栈上, "
      "直到这一求值阶段完成.")
   (P "判断" (Jk Γ $K $B_ $C_) "说的是, 一旦为" Γ "中的标识符提供了值, 栈" $K
      "就可以伴随一个类型为" $B_ "的计算. " (Em "顶层类型") $C_
      "是最初被装载到机器上的计算的类型. (有些读者可能更愿意把" $K "看作一个类型为" $C_
      "的" (Q "求值上下文") ", 带有一个类型为" $B_ "的洞.) 定型规则如" (Ref "fig-stack-typing") "所示.")
   ((FigEntry #:id "fig-stack-typing")
    "栈" (Jk Γ $K $B_ $C_) "的CBPV定型规则"
    (Rules
     (split16
      (Inf (Jk Γ k:nil $C_ $C_))
      (Inf (Jc $Γx:A $M $B_) (Jk Γ $K $B_ $C_)
           (Jk Γ (&:: (ToK $vx $M) $K) (FT $A) $C_)))
     (split16
      (InfS $ihI (Jk Γ $K $B_ih_ $C_) (Jk Γ (&:: $ih $K) $ProdB $C_))
      (Inf (Jv Γ $V $A) (Jk Γ $K $B_ $C_) (Jk Γ (&:: $V $K) (&-> $A $B_) $C_)))))
   (P "CK机本身如" (Ref "fig-ck") "所示. 一个" (Em "格局") (&: (&cm $M $K) $C_)
      "由一个计算类型" $B_ " (我们将其省略), 一个计算" (Jc $ $M $B_) "和一个栈"
      (Jk $ $K $B_ $C_) "组成. 我们用" $~> "表示格局之间的转移关系. 容易看出, 如果"
      (&cm $M $K) "不是终格局, 那么对于唯一的格局" (&: (&cm $N $L) $C_) "有"
      (&~> (&cm $M $K) (&cm $N $L)) ".")
   ((FigEntry #:id "fig-ck")
    "CBPV的CK机"
    (P (B "初始格局") " (用于求值" $M ")")
    (MB (Tab #:attr* '((columnspacing "3em")) "left right" (list $M k:nil)))
    (P (B "转移"))
    (MB (Tab #:attr* '((columnspacing "1em 1.5em 1.5em 1em"))
             "left right center left right"
             (list (LetV $vx $V $M) $K $~> (Sb $M (Vec (&/ $V $vx))) $K)
             (list (To $M $vx $N) $K $~> $M (&:: (ToK $vx $N) $K))
             (list (Ret $V) (&:: (ToK $vx $N) $K) $~> (Sb $N (&/ $V $vx)) $K)
             (list (Fo (Thk $M)) $K $~> $M $K)
             (list (MatchSum (In $ih $V) $M_i) $K $~> (Sb $M_ih (&/ $V $vx)) $K)
             (list (Match (Pr $V $V^) (Pr $vx $vy) $M) $K $~> (Sb $M (&/ $V $vx) (&/ $V^ $vy)) $K)
             (list (Ap $M $ih) $K $~> $M (&:: $ih $K))
             (list (LamFam $M_i) (&:: $ih $K) $~> $M_ih $K)
             (list (Ap $M $V) $K $~> $M (&:: $V $K))
             (list (Lam $vx $M) (&:: $V $K) $~> (Sb $M (&/ $V $vx)) $K)))
    (P (B "终格局") " (产生一个终项" $T ")")
    (MB (Tab #:attr* '((columnspacing "3em")) "left right" (list $T k:nil))))
   (P "到目前为止, 我们一直使用运算符优先的应用记号. 但是我们也可以使用操作数优先的记号, 写"
      (Pg $M $V) "而不是" (Ap $M $V) ", 写" (Pg $M $ih) "而不是" (Ap $M $ih)
      ". 使用这种记号, " (: $lambda $vx) "可以读作" (Q "弹出" $vx) ", 而"
      (Pg $ $V) "可以读作" (Q "压入" $V) ". 同样, " (: $lambda $i) "可以读作"
      (Q "弹出" $i) ", " (Pg $ $ih) "可以读作" (Q "压入" $ih)
      ". 下面这个使用了打印和算术的程序说明了这一点."
      (CodeB "print \"hello0\".
let 3 be x.
let  thunk (
       print \"hello1\".
       &lambda;z.
       print \"we just popped \"z.
       return x + z
     ) be y.
print \"hello2\".
( print \"hello3\".
  7&lsquo;
  print \"we just pushed 7\".
  force y
) to w.
print \"w is bound to \"w.
return w + 5")
      "遵循CK机的转移 (并在必要时对算术表达式求值), 我们打印出以下内容:"
      (CodeB "hello0
hello2
hello3
we just pushed 7
hello1
we just popped 7
w is bound to 10")
      "并最终返回值" (Mn "15") ". 现在我们可以理解CBPV的口号了: " (Q "值存在, 计算行动.")
      " {译注: 原文为" (Q "A value is, a computation does.") "} "
      "下面是从这一视角对各个类型的总结."
      (Ul (Li "类型为" (UT $B_) "的值是一个类型为" $B_ "的计算的thunk.")
          (Li "类型为" $1 "的值是空元组" $unit ".")
          (Li "类型为" (&c* $A $A^) "的值是一个序对, 由一个类型为" $A "的值和一个类型为" $A^
              "的值组成.")
          (Li "类型为" $SumA "的值是一个序对, 由一个标签" $ihI "和一个类型为" $A_ih
              "的值组成.")
          (Li "类型为" (FT $A) "的计算旨在返回一个类型为" $A "的值.")
          (Li "类型为" (&-> $A $B_) "的计算旨在弹出一个类型为" $A "的值, 然后按" $B_ "行事.")
          (Li "类型为" $ProdB "的计算旨在弹出一个标签" $ihI ", 然后按" $B_ih_ "行事. "
              " {译注: 原文此处写作" (&in $ih $B_) ", 应为笔误.}")))
   (P "栈上有三个重要的运算 [Levy 2005]. 首先, " (Jk Γ $K $B_ $C_) "到计算"
      (Jc Γ $M $B_) "之上的" (Em "拆解") "写作" (Jc Γ (&dis $M $K) $C_)
      ". 它通过对" $K "归纳定义如下."
      (MB (Tab "right center left"
               (list (&dis $M k:nil) $def= $M)
               (list (&dis $M (@ (&:: (ToK $vx $N) $K))) $def= (&dis (@ (To $M $vx $N)) $K))
               (list (&dis $M (@ (&:: $ih $K))) $def= (&dis (@ (Ap $M $ih)) $K))
               (list (&dis $M (@ (&:: $V $K))) $def= (&dis (@ (Ap $M $V)) $K))))
      "其次, 栈" (Jk Γ $K $A_ $B_) "和" (Jk Γ $L $B_ $C_) "的" (Em "拼接") "写作"
      (Jk Γ (&++ $K $L) $A_ $C_) ". 它通过对" $K "归纳定义如下."
      (MB (Tab "right center left"
               (list (&++ k:nil $L) $def= $L)
               (list (&++ (@ (&:: (ToK $vx $N) $K)) $L) $def= (&:: (ToK $vx $N) (@ (&++ $K $L))))
               (list (&++ (@ (&:: $ih $K)) $L) $def= (&:: $ih (@ (&++ $K $L))))
               (list (&++ (@ (&:: $V $K)) $L) $def= (&:: $V (@ (&++ $K $L))))))
      "第三, 给定一个栈" (Jk Γ $K $B_ $C_) ", 我们可以为" Γ "中的变量" (Em "代换") "值.")
   (P "从一个" $F "类型出发的栈被称为一个" (Em "延续") ", 而下面这条被称为" (Em "纯延续律") ":"
      (MB (Inf (Jk Γ $K (FT $A) $B_) (Jk Γ $L $B_ $C_)
               (Jk Γ (&= (&++ $K $L) (&:: (ToK $vx (@ (&dis (@ (Ret $vx)) $K))) $L))
                   (FT $A) $C_)))
      "它可以被看作" $F "联结词的一条" $eta "律.")
   (H2. "用各种效应扩展CBPV" #:id "effects")
   (P "到目前为止, 我们只看到了纯的CBPV演算. 现在让我们调整句法和操作语义, 以纳入各种效应.")
   (H3. "带同构递归类型的递归" #:id "recursion")
   (P "除了项层面的变量 (" $vx "), 我们还有值类型变量 (" k:X ") 和计算类型变量 (" $X_
      "). 类型句法扩展如下:"
      (MB (Tab "right center left"
               (list $A $::= (Alt $..c k:X (RecT k:X $A)))
               (list $B_ $::= (Alt $..c $X_ (RecT $X_ $B_)))))
      "只有封闭类型可以用在变量声明或定型判断之中. 项句法扩展如下:"
      (Rules
       (split16
        (Inf (Jc (Ext Γ (&: $vx (UT $B_))) $M $B_) (Jc Γ (sp k:rec (Bind $vx) $M) $B_))
        (Inf (Jv Γ $V (Sb $A (&/ (RecT k:X $A) k:X)))
             (Jv Γ (sp k:fold $V) (RecT k:X $A))))
       (split16
        (Inf (Jv Γ $V (RecT k:X $A)) (Jc (Ext Γ (&: $vx (Sb $A (&/ (RecT k:X $A) k:X)))) $M $B_)
             (Jc Γ (Match $V (sp k:fold $vx) $M) $B_))
        (Inf (Jc Γ $M (Sb $B_ (&/ (RecT $X_ $B_) $X_)))
             (Jc Γ (sp k:fold $M) (RecT $X_ $B_))))
       (split16
        (Inf (Jc Γ $M (RecT $X_ $B_))
             (Jc Γ (sp k:unfold $M) (Sb $B_ (&/ (RecT $X_ $B_) $X_))))
        (Inf (Jk Γ $K (Sb $B_ (&/ (RecT $X_ $B_) $X_)) $C_)
             (Jk Γ (&:: k:unfold $K) (RecT $X_ $B_) $C_))))
      "我们把" (sp k:fold $M) "看作终项, 并把解释器扩展如下:"
      (Ul (Li "求值" (sp k:rec (Bind $vx) $M) ": 求值"
              (Sb $M (&/ (Thk (sp k:rec (Bind $vx) $M)) $vx)) ".")
          (Li "求值" (Match (sp k:fold $V) (sp k:fold $vx) $M) ": 求值" (Sb $M (&/ $V $vx)) ".")
          (Li "求值" (sp k:unfold $M) ": 把" $M "求值为" (sp k:fold $N) ", 然后求值" $N "."))
      $Dn "关系和CK机的转移也相应地扩展. 当一个封闭计算" $M "的执行永远运行下去时, 它就是"
      (Em "发散的") ", 这等价于不存在使得" (&Dn $M $T) "的" $T ". 我们写" (: $M $Up)
      "来表示" $M "发散.")
   (H3. "不确定性" #:id "nondeterminism")
   (P "我们向语言中加入以下定型规则"
      (MB (Inf (Fam (Jc Γ $M_i $B_)) (Jc Γ (sp k:choose (Fam $M_i)) $B_)))
      "根据偏好, 我们可以要求" $I "是" (en0 s:left s:right) ", 或者是" $NN
      ", 或者允许它是任意集合 (在这种情况下项构成一个真类).")
   (P "求值" (sp k:choose (Fam $M_i)) ": 不确定地选择某个" $iI ", 然后求值" $M_i ". "
      $Dn "关系和CK机的转移也相应地扩展. 允许" $I "为空要求我们说求值可以在任何时候死掉.")
   (H3. "错误" #:id "errors")
   (P "令" $E "是一个错误的集合, 例如" (en0 (Rm "CRASH") (Rm "BANG")) ". 我们用定型规则"
      (MB (Inf (Jc Γ (sp k:error $e) $B_)))
      "扩展CBPV, 每个" (&in $e $E) "一条. 求值" (sp k:error $e) ": 停机并打印错误消息" $e
      ". 我们以显然的方式用一个关系" (&err $M $e) "扩展大步语义, 它表示" $M "的求值导致错误"
      $e ".")
   (H3. "打印" #:id "printing")
   (P "令" $A:script "是一个" (Em "字母") "的集合, 例如"
      (en0 (Rm "a") (Rm "b") (Rm "c") (Rm "d") (Rm "e")) ". 我们用定型规则"
      (MB (Inf (Jc Γ $M $B_) (Jc Γ (sp k:print (Bind $c) $M) $B_)))
      "扩展CBPV, 每个" (&in $c $A:script) "一条. 求值" (sp k:print (Bind $c) $M)
      ": 首先打印" $c ", 然后求值" $M ". 我们可以用各种方式给出这个语言的操作语义."
      (Ul (Li "归纳定义的" (Q "大步") "关系具有" (&Dn $M (&cm $m $T)) "的形式, 其中" (&: $M $B_)
              "是一个封闭计算, " (&in $m (^ $A:script $ast)) "是一个字符串, " (&: $T $B_)
              "是终项; 这表示" $M "的求值打印出" $m "并返回" $T ".")
          (Li "归纳定义的" (Q "中步") "关系 [Plotkin and Power 2001] 具有" (&dn $M $S)
              "的形式, 其中" (&: $M $B_) "是一个封闭计算, 而" (&: $S $B_) "要么是终项, 要么具有"
              (sp k:print (Bind $c) $M) "的形式.")
          (Li "对于CK机语义, 注意每个CK格局要么具有" (&cm $T k:nil) "的形式, 其中" $T
              "是终项, 要么具有" (&cm (sp k:print (Bind $c) $M) $K) "的形式, 要么有一个后继.")))
   (H3. "交互输入" #:id "input")
   (P "令" (&= $s (_ (par0 $K_r) (&in $r $R))) "是一个" (Em "签名")
      ", 即一个由集合构成的带指标的族. 对于集合" $A ", " $A "上的一棵" (Em $s "-树")
      "是这样一棵树: 它的每个叶子都标记着某个" (&in $a $A) ", 每个内部结点都标记着某个"
      (&in $r $R) ", 并且有一个以" $K_r "为指标的子结点集合.")
   (P "我们用定型规则"
      (MB (Inf (_ (par0 (Jc Γ $M_k $B_)) (&in $k $K_r))
               (Jc Γ (sp (_ k:in $r) (_ (par0 $M_k) (&in $k $K_r))) $B_)))
      "扩展CBPV, 每个" (&in $r $R) "一条. {译注: 原文结论中的" $vdash "漏掉了上标"
      (Rm "c") ".} 求值" (sp (_ k:in $r) (_ (par0 $M_k) (&in $k $K_r))) ": 首先打印" $r
      "并暂停, 如果用户随后输入了" (&in $k $K_r) ", 就求值" $M_k ". 中步语义和CK机语义的定义与"
      (Ref "printing") "中相同. 大步语义具有" (&Dn $M $t) "的形式, 其中" (&: $M $B_)
      "是一个封闭计算, " $t "是类型为" $B_ "的终项的集合上的一棵良基的" $s "-树.")
   (P "注意, 交互输入同时推广了错误和打印, 因为错误的集合" $E "给出签名"
      (_ (par0 $empty) (&in $e $E)) ", 而字母的集合" $A:script "给出签名"
      (_ (par0 $1) (&in $c $A:script)) ".")
   (H3. "动态生成的存储" #:id "dynamic-store")
   (P "为了让事情保持简单, 让我们假设每个存储单元存放一个布尔值. 我们用表示单元位置的值类型"
      k:loc "以及以下定型规则扩展CBPV."
      (Rules
       (split16
        (Inf (Jv Γ $V k:loc) (Jc (Ext Γ (&: $vx k:bool)) $M $B_)
             (Jc Γ (sp k:read $V k:as (Bind $vx) $M) $B_))
        (Inf (Jv Γ $V k:loc) (Jv Γ $W k:bool) (Jc Γ $M $B_)
             (Jc Γ (sp (&asgn $V (: $W $.)) $M) $B_)))
       (Inf (Jv Γ $V k:bool) (Jc (Ext Γ (&: $vx k:loc)) $M $B_)
            (Jc Γ (sp k:new (&asgn $vx (: $V (Mo ";"))) $M) $B_))
       (Inf (Jv Γ $V k:loc) (Jv Γ $V^ k:loc) (Jc Γ $M $B_) (Jc Γ $M^ $B_)
            (Jc Γ (sp k:if (&= $V $V^) k:then $M k:else $M^) $B_)))
      " {译注: 原文" k:new "规则的结论漏掉了类型" (: $ $: $B_) ".}")
   (P "一个" (Em "世界") "是一个自然数, 表示在给定时刻存在多少个单元. 世界的偏序集记作"
      $W:script ". (这里" $W:script "就是" $NN ", 因为我们只允许一种单元.) " (Em "空世界")
      "是" $0 ". 我们有判断" (: $w $\| (Jv Γ $V $A)) "和" (: $w $\| (Jc Γ $M $B_)) "以及"
      (: $w $\| (Jk Γ $K $B_ $C_)) ", 用于世界" $w "上的项 (" (&= $w $0)
      "的情形给出通常的判断), 并且我们有额外的规则"
      (MB (InfS (: $0 $<= $i (Mo "&lt;") $w) (: $w $\| (Jv Γ (_ k:l $i) k:loc))))
      "对于世界" $w ", 一个" (Em "在" $w "上的状态") "是由" $w
      "个布尔值组成的列表. 大步语义具有" (&Dn (&cm $w $s $M) (&cm $w^ $s^ $T)) "的形式, 其中"
      (Ul (Li $w "是一个世界")
          (Li $s "是一个在" $w "上的状态")
          (Li (&: $M $B_) "是一个在" $w "上的封闭计算")
          (Li $w^ "是一个世界, 满足" (&>= $w^ $w))
          (Li $s^ "是一个在" $w^ "上的状态")
          (Li (&: $T $B_) "是一个在" $w^ "上的终项.")))
   (P "一个" (B (Em "WSC格局")) (&: (&cm $w $s $M) $B_) "由一个世界" $w
      ", 以及在" $w "上的一个状态" $s "和封闭计算" (&: $M $B_) "组成. 类似地, 一个"
      (B (Em "WSCK格局")) (&: (&cm $w $s $M $K) $C_) "由一个世界" $w ", 以及在" $w
      "上的一个状态" $s ", 封闭计算" (&: $M $B_) "和封闭栈" (&: $K (&==> $B_ $C_))
      "组成. 对于世界" $w ", 当" (&<= $w $x) "时, 就说一个WSC格局" (&: (&cm $x $s $M) $B_)
      "或WSCK格局" (&: (&cm $x $s $M $K) $C_) "是" (B (Em "在" $w "上")) "的.")
   (H3. "全局存储" #:id "global-store")
   (P "CBPV的全局存储扩展以同样的方式表述, 只是我们固定世界" $w "并且不允许" k:new
      ". 大步语义具有" (&Dn (&cm $s $M) (&cm $s^ $T)) "的形式, 而我们只说"
      (B (Em "SC格局")) (&: (&cm $s $M) $B_) "和" (B (Em "SCK格局")) (&: (&cm $s $M $K) $C_) ".")
   (H3. "控制效应" #:id "control")
   (P "我们用一条指令" (sp k:letstk $alpha) "和一条指令" (sp k:changestk $alpha)
      "扩展CBPV, 前者的意思是" (Q "令" $alpha "为当前的栈") ", 后者的意思是"
      (Q "把当前的栈换成" $alpha) ". 我们用" (&cm $alpha $beta $..h)
      "表示栈变量, 它们与普通变量不同.")
   (P "一个" (Em "栈变量声明") (&: $alpha $B_) " (非正式地) 说的是" $alpha "是一个从" $B_
      "到某个未指明的类型的栈. 一个" (Em "栈上下文") Δ
      "是这种声明的一个列表, 其中没有栈变量被声明超过一次. 值判断具有"
      (: (Jv Γ $V $A) $\| Δ) "的形式, 计算判断具有" (: (Jc Γ $M $B_) $\| Δ)
      "的形式, 并有以下额外的规则."
      (MB (split16
           (Inf (: (Jc Γ $M $B_) $\| (Ext Δ (&: $alpha $B_)))
                (: (Jc Γ (sp k:letstk (Bind $alpha) $M) $B_) $\| Δ))
           (Inf (&in (par0 (&: $alpha $B_)) Δ) (: (Jc Γ $M $B_) $\| Δ)
                (: (Jc Γ (sp k:changestk (Bind $alpha) $M) $B_^) $\| Δ))))
      " {译注: 原文" k:letstk "规则的结论漏掉了类型" (: $ $: $B_) ", 下面的执行判断中的同一规则也是如此.}")
   (P "为了描述顶层类型为" $C_ "的执行, 我们需要" (Em "执行值") "的判断"
      (: (Jv Γ $V $A) (bra0 $C_) Δ) ", " (Em "执行计算") "的判断"
      (: (Jc Γ $M $B_) (bra0 $C_) Δ) ", 以及栈的判断" (: (Jk Γ $K $B_ $C_) $\| Δ)
      ". 它们的额外规则如下."
      (Rules
       (Inf (&in (par0 (&: $alpha $B_)) Δ) (: (Jk Γ $alpha $B_ $C_) $\| Δ))
       (split16
        (Inf (: (Jc Γ $M $B_) (bra0 $C_) (Ext Δ (&: $alpha $B_)))
             (: (Jc Γ (sp k:letstk (Bind $alpha) $M) $B_) (bra0 $C_) Δ))
        (Inf (: (Jk Γ $K $B_ $C_) $\| Δ) (: (Jc Γ $M $B_) (bra0 $C_) Δ)
             (: (Jc Γ (sp k:changestk (Bind $K) $M) $B_^) (bra0 $C_) Δ))))
      " {译注: 原文这里" k:letstk "规则的前提和结论都写作" $\| Δ
      "的形式, 与上一组规则完全相同; 按上下文, 执行判断的规则应当如这里所写.} "
      "显然" (: (Jc Γ $M $B_) $\| Δ) "蕴涵" (: (Jc Γ $M $B_) (bra0 $C_) Δ) ", 对于值也类似.")
   (P "我们说一个" (Em "CK格局") (&: (&cm $M $K) $C_) "由一个封闭的执行计算"
      (: (&: $M $B_) (bra0 $C_)) "和一个封闭栈" (&: $K (&==> $B_ $C_))
      "组成. 所以任何封闭计算" (&: $M $C_) "都给出一个CK格局" (&: (&cm $M k:nil) $C_)
      ". 额外的转移规则如下."
      (MB (Tab #:attr* '((columnspacing "1em 1.5em 1.5em 1em"))
               "left right center left right"
               (list (sp k:letstk (Bind $alpha) $M) $K $~> (Sb $M (&/ $K $alpha)) $K)
               (list (sp k:changestk (Bind $K) $M) $L $~> $M $K))))
   (H2. "指称语义" #:id "denotational")
   (P "在介绍了CBPV的许多带效应的扩展之后, 让我们为其中的每一个 (概略地) 给出一个指称语义. "
      "这些模型满足等式律, 包括纯延续律.")
   (H3. "递归" #:id "sem-recursion")
   (P "对于用递归扩展的CBPV, 当任何返回" $n "的程序在把" $M "替换为" $N
      "之后仍然返回" $n "时, " (Em "观察预序") "就把两个项" (J Γ (&cm $M $N) $A)
      "联系起来. 这启发了使用偏序集作为指称语义.")
   (P "一个" (Em "cpo") $A "是这样一个偏序集: 其中每个" $omega "-链"
      (&<= $a_0 $a_1 $..c) "都有一个上确界" (Disj (&in $n $NN) $a_n) ". cpo之间的函数"
      (&-> $A $B) "是" (Em "连续的") ", 如果它保持这些上确界 (从而是单调的). 从" $A "到" $B
      "的连续函数的集合按逐点序排列, 记作" (&-> $A $B) ". 一个" (Em "cppo")
      "是一个带有底元素的cpo, 底元素记作" $bot ". 任何cpo " $A "都可以被" (Q "提升")
      "为一个cppo"
      (MB (&def= (_ $A $bot) (&cup (setI (Up $a) (&in $a $A)) (en0 $bot))))
      "它的序与" $A "相同, 只是多了一个底元素.")
   (P "现在来看指称语义. 一个值类型" $A "指称一个cpo " (Db $A) ", 被看作类型为" $A
      "的值的语义domain. 一个计算类型" $B_ "指称一个cppo " (Db $B_) ", 被看作类型为" $B_
      "的计算的语义domain. 具体来说:"
      (MB (Tab "right center left"
               (list (Db (UT $B_)) $def= (Db $B_))
               (list (Db (FT $A)) $def= (_ (Db $A) $bot))
               (list (Db (&-> $A $B_)) $def= (&-> (Db $A) (Db $B_)))))
      "等等. 递归类型 (两种都是) 是用 [Smyth and Plotkin 1982] 中给出的一个方法来解释的; "
      "例如, 这导致类型" (RecT k:X (&c* k:bool k:X)) "指称空cpo.")
   (P "一个定型上下文" Γ "指称cpo " $ctxprod ", 其元素是语义环境. 于是:"
      (Ul (Li "一个值" (Jv Γ $V $A) "指称一个连续函数" (&-> (Db Γ) (Db $A)) ".")
          (Li "一个计算" (Jc Γ $M $B_) "指称一个连续函数" (&-> (Db Γ) (Db $B_)) ".")
          (Li "一个栈" (Jk Γ $K $B_ $C_) "指称一个函数"
              (&: (Db $K) (&-> (&c* (Db Γ) (Db $B_)) (Db $C_)))
              ", 它在第二个参数上是" (Em "严格的") " (即保持" $bot ").")))
   (P "严格性这一性质表达了这样一个事实: 如果" (&: $M $B_) "发散, 那么格局" (&cm $M $K) "也发散.")
   (P "下面是一些语义等式的例子:"
      (MB (Tab "right center left"
               (list (app (Db (Thk $M)) $rho) $def= (app (Db $M) $rho))
               (list (app (Db (Fo $V)) $rho) $def= (app (Db $V) $rho))
               (list (app (Db (Ret $V)) $rho) $def= (Up (app (Db $V) $rho)))
               (list (app (Db (To $M $vx $N)) $rho) $def=
                     (Cases (list (app (Db $N) (Upd $rho $vx $a))
                                  (Txt "若&nbsp;" (&= (app (Db $M) $rho) (Up $a))))
                            (list $bot (Txt "若&nbsp;" (&= (app (Db $M) $rho) $bot)))))
               (list (Db (sp k:rec (Bind $vx) $M)) $def=
                     (: (Disj (&in $n $NN) (app (^ $f $n) $bot))
                        (Side "其中&nbsp;"
                              (&: $f (&\|-> $b (app (Db $M) (Upd $rho $vx $b)))))))))
      "所有CBPV等式律都被满足, 而纯延续律可以从严格性推出.")
   (P "一个关键的结果是指称语义与操作语义的一致性, 这被称为" (Q "计算充分性")
      ". 用" $epsilon "表示空环境, 我们有: " (&Dn $M $T) "蕴涵"
      (&= (At (Db $M) $epsilon) (At (Db $T) $epsilon)) ", 并且" (: $M $Up) "蕴涵"
      (&= (At (Db $M) $epsilon) $bot) ". 此外, 如果我们说一个CK格局" (&: (&cm $M $K) $C_)
      "指称元素" (&in (appl (Db $K) $epsilon (At (Db $M) $epsilon)) (Db $C_)) ", 那么"
      (&~> (&cm $M $K) (&cm $N $L)) "蕴涵" (&= (Db (&cm $M $K)) (Db (&cm $N $L)))
      ", 并且" (: (&cm $M $K) (^ $~> $omega)) "蕴涵" (&= (Db (&cm $M $K)) $bot) ".")
   (H3. "错误, 打印, 交互输入" #:id "sem-errors")
   (P "为了给这些效应以指称语义, 我们使用以下几种带结构的集合."
      (Ul (Li "对于错误: 令" $E "是一个集合. 一个" (B (Em $E "-点集")) "由一个集合" $X
              " (" (B (Em "载体")) ") 和对每个" (&in $e $E) "的一个指定元素" $p_e
              "组成. 在集合" $Y "上, " (B (Em "自由")) "的" $E "-点集是带有显然结构的"
              (&+ $Y $E) ".")
          (Li "对于打印: 令" $A:script "是一个集合. 一个" (B (Em $A:script "-集")) "由一个集合"
              $X " (" (B (Em "载体")) ") 和对每个" (&in $c $A:script) "的一个映射"
              (&: $p_c (&-> $X $X)) "组成. 对于" (&in (&= $m (tu0 $c_0 $..h (_ $c (&- $n $1))))
                                                        (^ $A:script $ast))
              "和" (&in $x $X) ", 我们定义" (&in (&** $m $x) $X) "为右结合的"
              (&ast $c_0 $..c (_ $c (&- $n $1)) $x) ". 在集合" $Y "上, " (B (Em "自由")) "的"
              $A:script "-集是带有显然结构的" (&c* (^ $A:script $ast) $Y)
              ". {译注: 原文此处写作" (Q "free " $A:script "-pointed set")
              ", 应为" (Q "free " $A:script "-set") ".}")
          (Li "对于交互输入: 令" (&= $s (_ (par0 $K_r) (&in $r $R))) "是一个签名. 一个"
              (B (Em $s "-代数")) "由一个集合" $X " (" (B (Em "载体")) ") 和对每个"
              (&in $r $R) "的一个映射" (&: $p_r (&-> (^ $X $K_r) $X)) "组成. 在集合" $Y
              "上, " (B (Em "自由")) "的" $s "-代数是带有显然结构的" $Y "上的良基" $s
              "-树的集合.")))
   (P "让我们描述错误的模型, 其他的模型是类似的. 每个值类型" $A "指称一个集合" (Db $A)
      ", 被看作值" (&: $V $A) "的语义domain, 每个计算类型" $B_ "指称一个" $E "-点集" (Db $B_)
      ", 被看作计算" (&: $M $B_) "的语义domain. 特别地:"
      (Ul (Li (Db (UT $B_)) "是" (Db $B_) "的载体")
          (Li (Db (FT $A)) "是" (Db $A) "上的自由" $E "-点集")
          (Li (Db (&-> $A $B_)) "是" (Prod (&in $a (Db $A)) (Db $B_)) ". "
              " {译注: 原文此处漏掉了" (Db (&-> $A $B_)) "的语义括号.}")))
   (P "一个定型上下文" Γ "指称集合" $ctxprod ", 其元素是语义环境. 于是:"
      (Ul (Li "一个值" (Jv Γ $V $A) "指称一个函数" (&-> (Db Γ) (Db $A)) ". "
              " {译注: 原文此处写作" (J Γ $V $B) "和" (&-> (Db Γ) (Db $B)) ", 应为笔误.}")
          (Li "一个计算" (Jc Γ $M $B_) "指称一个函数" (&-> (Db Γ) (Db $B_)) ".")
          (Li "一个栈" (Jk Γ $K $B_ $C_) "指称一个从" (&c* (Db Γ) (Db $B_)) "到" (Db $C_)
              "的函数, 它在第二个参数上是同态的 (即对于所有" (&in $e $E) "都保持" $p_e ").")))
   (P "要求栈" $K "指称一个同态, 表达了这样一个事实: 如果" (&: $M $B_) "引发错误" $e
      ", 那么格局" (&cm $M $K) "也引发错误" $e ". 关键在于错误不能被" $K "捕获.")
   (P "语义等式从略, 但请注意以下子句:"
      (MB (Tab "right center left"
               (list (Db (Thk $M)) $= (Db $M))
               (list (Db (Fo $V)) $= (Db $V))))
      "同样, 我们有充分性: 如果" (&Dn $M $T) "那么" (&= (Db $M) (Db $T)) ", 并且如果"
      (&err $M $e) "那么" (&= (Db $M) $p_e) ". 这些都可以直接通过归纳证明. 对于打印, 我们有"
      (&Dn $M (&cm $m $T)) "蕴涵" (&= (Db $M) (&** $m (Db $T))) ", 交互输入也类似.")
   (H3. "不确定性" #:id "sem-nondeterminism")
   (P "让我们概略地给出用不确定性扩展的CBPV的指称语义. 一个值类型" $A
      "指称一个集合, 被看作值" (&: $V $A) "的语义domain. 一个计算类型" $B_
      "指称一个集合, 被看作计算" (&: $M $B_) "的" (Em "可能行为") "的语义domain. 具体来说:"
      (MB (Tab #:attr* '((columnspacing "0.3em 0.3em 2em"))
               "right center left left"
               (list (Db (FT $A)) $def= (Db $A)
                     (Txt "因为一个" (&: $ (FT $A)) "的计算可以返回一个" (&: $ $A) "的值."))
               (list (Db (&-> $A $B_)) $def= (&c* (Db $A) (Db $B_))
                     (Txt "因为一个" (&: $ (&-> $A $B_)) "的计算可以弹出一个" (&: $ $A)
                          "的值, 然后表现为一个" (&: $ $B_) "的计算."))
               (list (Db $ProdB) $def= (Sum $iI (Db $B_i_))
                     (Txt "因为一个" (&: $ $ProdB) "的计算可以弹出" $iI
                          ", 然后表现为一个" (&: $ $B_i_) "的计算. {译注: 原文此处的乘积漏掉了"
                          $B_i_ ".}"))
               (list (Db (UT $B_)) $def= (At $P:script (Db $B_))
                     (Txt "因为一个" (&: $ (UT $B_)) "的值在被强制时, 可以展现出一系列"
                          (&: $ $B_) "的可能行为.")))))
   (P "一个定型上下文" Γ "指称集合" (&def= (Db Γ) $ctxprod) ". 于是:"
      (Ul (Li "一个值" (Jv Γ $V $A) "指称一个从" (Db Γ) "到" (Db $A) "的函数.")
          (Li "一个计算" (Jc Γ $M $B_) "指称一个从" (Db Γ) "到" (Db $B_)
              "的关系. 当" $b "是" (Sb $M $rho) "的一个可能行为时, 它被看作把" $rho
              "与" $b "联系起来.")
          (Li "一个栈" (Jk Γ $K $B_ $C_) "指称一个从" (&c* (Db Γ) (Db $B_)) "到" (Db $C_)
              "的关系. 当一个由展现行为" $b "的计算和栈" (Sb $K $rho)
              "组成的CK格局可以展现行为" $c "时, 它被看作把" (tu0 $rho $b) "与" $c "联系起来.")))
   (P "语义等式从略, 但请注意以下子句:"
      (MB (&= (Db (Ret $V)) (Db $V)))
      "这里用到了函数是一种特殊的关系这一事实. 充分性具有如下形式"
      (MB (&= (Db $M) (Cup (&Dn $M $T) (Db $T)))))
   (H3. "全局存储" #:id "sem-global-store")
   (P "我们假设有一个类型为" k:bool "的单元" k:l "和一个类型为" k:nat "的单元" $l^:tt
      ". 所以状态的集合是" (&def= $S (&c* $BB $NN))
      ". 我们为用这些全局单元扩展的CBPV给出的指称语义安排如下."
      (Ul (Li "一个值类型" $A "指称一个集合, 被看作值" (&: $V $A) "的语义domain.")
          (Li "一个计算类型" $B_ "指称一个集合, 被看作SC格局" (&: (&cm $s $M) $B_) "的语义domain.")))
   (P "下面是类型的语义:"
      (MB (Tab #:attr* '((columnspacing "0.3em 0.3em 2em"))
               "right center left left"
               (list (Db (FT $A)) $def= (&c* $S (Db $A))
                     (Txt "因为一个" (&: $ (FT $A)) "的SC格局求值为" (&cm $s (Ret $V))
                          ", 其中" $s "是状态, " (&: $V $A) "是封闭值."))
               (list (Db (&-> $A $B_)) $def= (&-> (Db $A) (Db $B_))
                     (Txt "因为一个" (&: $ (&-> $A $B_)) "的格局弹出一个" (&: $ $A)
                          "的值, 然后相应地表现为一个" (&: $ $B_) "的SC格局."))
               (list (Db $ProdB) $def= (Prod $iI (Db $B_i_))
                     (Txt "因为一个" (&: $ $ProdB) "的SC格局弹出" $iI
                          ", 然后相应地表现为一个" (&: $ $B_i_) "的SC格局."))
               (list (Db (UT $B_)) $def= (&-> $S (Db $B_))
                     (Txt "因为一个值" (&: $V (UT $B_)) "在任何状态" $s
                          "下被强制时, 给出一个SC格局" (&cm $s (Fo $V)) ".")))))
   (P "一个定型上下文" Γ "指称集合" (&def= (Db Γ) $ctxprod) ". 于是:"
      (Ul (Li "一个值" (Jv Γ $V $A) "指称一个函数" (&-> (Db Γ) (Db $A)) ".")
          (Li "一个计算" (Jc Γ $M $B_) "指称一个从" (&c* $S (Db Γ)) "到" (Db $B_)
              "的函数, 它被看作把" (tu0 $s $rho) "送到SC格局" (&cm $s (Sb $M $rho)) ".")
          (Li "一个栈" (Jk Γ $K $B_ $C_) "指称一个从" (&c* (Db Γ) (Db $B_)) "到" (Db $C_)
              "的函数, 它被看作把环境" $rho "和SC格局" (&cm $s $M) "送到SC格局"
              (&cm $s (&dis $M (Sb $K $rho))) ".")))
   (P "同样, 语义等式很容易写出, 并且验证所有的CBPV等式律以及纯延续律. 充分性定理说的是"
      (&Dn (&cm $s $M) (&cm $s^ $T)) "蕴涵"
      (&= (appl (Db $M) $s $epsilon) (appl (Db $T) $s^ $epsilon))
      ", 并且是通过归纳证明的. {译注: 原文右边写作" (appl (Db $T) $s $epsilon)
      ", 但终项是在状态" $s^ "下得到的, 应为笔误.}")
   (H3. "动态生成的全局可见单元" #:id "sem-dynamic-store")
   (P "现在我们发展存储的语义, 以允许动态生成单元. 人们常常认为验证诸如"
      (MB (Tab "right center left left"
               (list $M $= (sp k:new (&asgn $vx (: $V $.)) $M) (Side "(其中" $vx "是新鲜的)"))
               (list (sp k:new (&asgn $vx (: $V $.)) k:new (&asgn $vy (: $W $.)) $M) $=
                     (sp k:new (&asgn $vy (: $W $.)) k:new (&asgn $vx (: $V $.)) $M) $)))
      "这样的等式是可取的. 但这里描述的模型是一个简单的模型, 其中生成的单元是"
      (Q "全局可见的") ", 所以它并不验证这些等式.")
   (P "类型的语义安排如下."
      (Ul (Li "一个值类型" $A "指称一个从" $W:script "到" $Set
              "的函子. 具体展开来说, 对于每个世界" $w ", 我们提供一个集合" (DbW $A $w)
              ", 被看作在" $w "上的" (&: $ $A) "的值的语义domain. 此外, 对于任意世界"
              (&<= $w $x) ", 我们提供一个从" (DbW $A $w) "到" (DbW $A $x) "的函数"
              (Res $A $w $x) ", 因为任何在" $w "上的值也是在" $x
              "上的值. 最后, 对于每个世界" $w ", 图表"
              (MB (Par2 (DbW $A $w) s:id (Res $A $w $w) (DbW $A $w)))
              "交换, 并且对于所有世界" $w<=x<=y ", 图表"
              (MB (CD (list (DbW $A $w) (Rarr (Res $A $w $x)) (DbW $A $x))
                      (list $ (: (Res $A $w $y) $se-arr) (: $d-arr (Res $A $x $y)))
                      (list $ $ (DbW $A $y))))
              "交换.")
          (Li "一个计算类型" $B_ "指称一个从" $W^op "到" $Set
              "的函子. 具体展开来说, 对于每个世界" $w ", 我们提供一个集合" (DbW $B_ $w)
              ", 被看作在" $w "上的" (&: $ $B_) "的WSC格局的语义domain. 对于世界"
              (&<= $w $x) ", 我们提供一个从" (DbW $B_ $x) "到" (DbW $B_ $w) "的函数"
              (Res $B_ $w $x) ", 因为任何在" $x "上的WSC格局也是在" $w
              "上的WSC格局. 最后, 对于每个世界" $w ", 图表"
              (MB (Par2 (DbW $B_ $w) s:id (Res $B_ $w $w) (DbW $B_ $w)))
              "交换, 并且对于所有世界" $w<=x<=y ", 图表"
              (MB (CD (list (DbW $B_ $y) (Rarr (Res $B_ $x $y)) (DbW $B_ $x))
                      (list $ (: (Res $B_ $w $y) $se-arr) (: $d-arr (Res $B_ $w $x)))
                      (list $ $ (DbW $B_ $w))))
              "交换.")))
   (P "对于世界" $w ", 用" (&def= (S_ $w) (^ $BB $w)) "表示在" $w
      "上的状态的集合. 类型的语义如下."
      (MB (Tab #:attr* '((columnspacing "0.3em 0.3em 2em"))
               "right center left left"
               (list (DbW (FT $A) $w) $def= (Sum $x>=w (@ (&c* (S_ $x) (DbW $A $x))))
                     (Txt "因为一个在" $w "上的" (&: $ (FT $A)) "的WSC格局求值为"
                          (&cm $x $s (Ret $V)) ", 其中" $x>=w "是世界, " $s "是状态, "
                          (&: $V $A) "是在" $x "上的封闭值."))
               (list (DbW (&-> $A $B_) $w) $def= (&-> (DbW $A $w) (DbW $B_ $w))
                     (Txt "因为一个" (&: $ (&-> $A $B_)) "的WSC格局弹出一个" (&: $ $A)
                          "的值, 并表现为一个" (&: $ $B_) "的WSC格局."))
               (list (DbW $ProdB $w) $def= (Prod $iI (DbW $B_i_ $w))
                     (Txt "因为一个" (&: $ $ProdB) "的WSC格局弹出" $iI
                          ", 并表现为一个" (&: $ $B_i_) "的WSC格局."))
               (list (DbW (UT $B_) $w) $def= (Prod $x>=w (@ (&-> (S_ $x) (DbW $B_ $x))))
                     (Txt "因为一个在" $w "上的值" (&: $V (UT $B_)) "在任何世界" $x>=w
                          "和在" $x "上的状态" $s "下被强制时, 给出一个在" $x "上的WSC格局"
                          (&cm $x $s (Fo $V)) ".")))))
   (P "一个定型上下文" Γ "指称这样一个函子, 它在世界" $w "上由集合"
      (&def= (DbW Γ $w) (Prod (&in (par0 (&: $vx $A)) Γ) (DbW $A $w)))
      "给出, 该集合的元素是一个语义环境. 于是:"
      (Ul (Li "一个值" (: $w $\| (Jv Γ $V $A)) "指称一个函数族"
              (_ (par0 (&: (DbW $V $x) (&-> (DbW Γ $x) (DbW $A $x)))) $x>=w) ", 它在如下意义上是"
              (Q "自然的") ": 对于任意" $w<=x<=y ", 函数的正方形"
              (MB (CD (list (DbW Γ $x) (Rarr (DbW $V $x)) (DbW $A $x))
                      (list (: (Res Γ $x $y) $d-arr) $ (: $d-arr (Res $A $x $y)))
                      (list (DbW Γ $y) (Rarr_ (DbW $V $y)) (DbW $A $y))))
              "交换. (非正式的解释: 对于在" $x "上的任何" Γ "-环境" $rho
              ", 每条路径都导向在" $y "上的同一个值" (&: (Sb $V $rho) $A) ".)")
          (Li "一个计算" (: $w $\| (Jc Γ $M $B_)) "指称一个函数族"
              (_ (par0 (&: (DbW $M $x) (&-> (&c* (S_ $x) (DbW Γ $x)) (DbW $B_ $x)))) $x>=w)
              ", 其中" (&: (DbW $M $w) (&\|-> (tu0 $s $rho) $b)) "的意思是" $M "在世界" $w
              ", 状态" $s "和环境" $rho "下具有行为" $b ".")
          (Li "一个栈" (: $w $\| (Jk Γ $K $B_ $C_)) "指称一个函数族"
              (_ (par0 (&: (DbW $K $x) (&-> (&c* (DbW Γ $x) (DbW $B_ $x)) (DbW $C_ $x)))) $x>=w)
              ", 它在如下意义上是" (Q "双自然的") ": 对于任意" $w<=x<=y ", 函数的五边形"
              (MB (CD (list $ (: (&c* (DbW Γ $x) (Res $B_ $x $y)) $ne-arr)
                            (&c* (DbW Γ $x) (DbW $B_ $x)) (Rarr (DbW $K $x)) (DbW $C_ $x))
                      (list (&c* (DbW Γ $x) (DbW $B_ $y)) $ $ $ (: $u-arr (Res $C_ $x $y)))
                      (list $ (: (&c* (Res Γ $x $y) (DbW $B_ $y)) $se-arr)
                            (&c* (DbW Γ $y) (DbW $B_ $y)) (Rarr_ (DbW $K $y)) (DbW $C_ $y))))
              "交换. (非正式的解释: 对于在" $x "上的任何" Γ "-环境" $rho "和在" $y
              "上的WSC格局" (&: (&cm $y^ $s $M) $B_) ", 每条路径都导向在" $x
              "上的同一个WSC格局" (&: (&cm $y^ $s (&dis $M (Sb $K $rho))) $C_) ".)")))
   (P "同样, 语义等式很容易写出, 并且验证所有的CBPV等式律以及纯延续律. 充分性定理说的是, 在类型"
      $B_ "上" (&Dn (&cm $w $s $M) (&cm $x $s^ $T)) "蕴涵"
      (&= (appl (DbW $M $w) $s $epsilon)
          (app (Res $B_ $w $x) (appl (DbW $T $x) $s^ $epsilon)))
      ", 并且是通过归纳证明的. {译注: 原文此式的括号不配对, 这里按上下文补全.}")
   (H3. "控制" #:id "sem-control")
   (P "用控制运算符扩展的CBPV的指称语义相当微妙, 我将用一些想象的概念来解释它. "
      "对于任意计算类型" $B_ ", 想象一个从" $B_ "出发的" (Em "理想化的栈") $K
      "的概念, 它没有顶层类型; 这就排除了" k:nil ". 同样, 想象一个" (Em "理想化的CK格局")
      "的概念, 它由一个封闭计算" (&: $M $B_) "和一个从" $B_ "出发的理想化的栈" $K
      "组成. 尽管理想化的栈和CK格局实际上并不存在, 但它们在概念上很有帮助.")
   (P "现在让我们固定一个集合" $R ", 它被看作理想化的CK格局的语义domain. 类型的语义安排如下."
      (Ul (Li "一个值类型" $A "指称一个集合, 被看作类型为" $A "的值的语义domain.")
          (Li "一个计算类型" $B_ "指称一个集合, 被看作从" $B_ "出发的理想化的栈的语义domain.")))
   (P "子句如下."
      (MB (Tab #:attr* '((columnspacing "0.3em 0.3em 2em"))
               "right center left left"
               (list (Db (FT $A)) $def= (&-> (Db $A) $R)
                     (Txt "因为一个从" (FT $A) "出发的理想化的栈" $K "把一个值" (&: $V $A)
                          "转换为一个理想化的CK格局" (&cm (Ret $V) $K) "."))
               (list (Db (&-> $A $B_)) $def= (&c* (Db $A) (Db $B_))
                     (Txt "因为一个从" (&-> $A $B_) "出发的理想化的栈" (&:: $V $K) "由一个值"
                          (&: $V $A) "和一个从" $B_ "出发的理想化的栈" $K "组成."))
               (list (Db $ProdB) $def= (Sum $iI (Db $B_i_))
                     (Txt "因为一个从" $ProdB "出发的理想化的栈" (&:: $ih $K) "由"
                          $ihI "和一个从" $B_i_ "出发的理想化的栈" $K "组成."))
               (list (Db (UT $B_)) $def= (&-> (Db $B_) $R)
                     (Txt "因为一个值" (&: $V (UT $B_)) "在与任何从" $B_ "出发的理想化的栈" $K
                          "一起被强制时, 给出一个理想化的CK格局" (&cm (Fo $V) $K) ".")))))
   (P "一个普通上下文" Γ "指称集合" $ctxprod ", 其元素是一个语义环境. 一个栈上下文" Δ
      "指称集合" (&def= (Db Δ) (Prod (&in (par0 (&: $alpha $B_)) Δ) (Db $B_)))
      ", 其元素可以被称为一个" (Q "理想化的栈环境")
      ". {译注: 原文这个乘积的下标写作" (&in (par0 (&: $alpha $B_)) Γ) ", 应为笔误.} 于是:"
      (Ul (Li "一个值" (: (Jv Γ $V $A) $\| Δ) "指称一个从" (&c* (Db Γ) (Db Δ)) "到"
              (Db $A) "的函数.")
          (Li "一个计算" (: (Jc Γ $M $B_) $\| Δ) "指称一个从" (&c* (Db Γ) (Db Δ) (Db $B_))
              "到" $R "的函数. {译注: 原文此处的判断漏掉了" (: $\| Δ) ".} "
              "直觉上, 给定环境" (&in $rho (Db Γ)) "和" (&in $nu (Db Δ))
              ", 以及一个从" $B_ "出发的理想化的栈" $K ", 我们得到一个理想化的CK格局"
              (&cm (Sb $M (&cm $rho $nu)) $K) ".")
          (Li "一个栈" (: (Jk Γ $K $B_ $C_) $\| Δ) "指称一个从"
              (&c* (Db Γ) (Db Δ) (Db $C_)) "到" (Db $B_)
              "的函数. 直觉上, 给定环境" (&in $rho (Db Γ)) "和" (&in $nu (Db Δ))
              ", 以及一个从" $C_ "出发的理想化的栈" $L ", 我们得到一个从" $B_ "出发的理想化的栈"
              (&++ (Sb $K (&cm $rho $nu)) $L) ".")
          (Li "一个执行值" (: (Jv Γ $V $A) (bra0 $C_) Δ) "指称一个从"
              (&c* (Db Γ) (Db Δ) (Db $C_)) "到" (Db $A) "的函数. 直觉上, 当我们把"
              k:nil "替换为一个从" $C_ "出发的理想化的栈时, " $V "就化为一个普通的值.")
          (Li "类似地, 一个执行计算" (: (Jc Γ $M $B_) (bra0 $C_) Δ) "指称一个从"
              (&c* (Db Γ) (Db Δ) (Db $C_) (Db $B_)) "到" $R "的函数. {译注: 原文此处的判断写作"
              (: Γ $vd:c $M (bra0 $C_) $B_) ", 应为笔误.}")))
   (P "下面是一些关键的语义等式:"
      (MB (Tab "right center left"
               (list (appl (Db (Ret $V)) $rho $nu $k) $= (app $k (appl (Db $V) $rho $nu)))
               (list (appl (Db (Fo $V)) $rho $nu $k) $= (Ap (@ (appl (Db $V) $rho $nu)) $k))
               (list (appl (Db (sp k:letstk (Bind $alpha) $M)) $rho $nu $k) $=
                     (appl (Db $M) $rho (Upd $nu $alpha $k) $k))
               (list (appl (Db (sp k:changestk (Bind $alpha) $M)) $rho $nu $k) $=
                     (appl (Db $M) $rho $nu (app $nu $alpha)))
               (list (appl (Db (&:: $V $K)) $rho $nu $k) $=
                     (Pr (appl (Db $V) $rho $nu) (appl (Db $K) $rho $nu $k)))))
      "最后, 一个CK格局" (&: (&cm $M $K) $C_) "指称一个从" (Db $C_) "到" $R "的函数, 由"
      (MB (&def= (app (Db (&cm $M $K)) $c)
                 (appl (Db $M) $epsilon $epsilon $c (appl (Db $K) $epsilon $epsilon $c))))
      "给出, {译注: 原文右边最内层写作" (Db $K) (tu0 $epsilon $ $epsilon $c)
      ", 多了一个逗号.} 并且转移保持指称. 如果我们取" $R "为" $NN ", 那么对于任何求值为" $n
      "的程序" (&: $M (FT k:nat)) ", 我们可以如下从" (Db $M) "恢复出" $n ":"
      (MB (Tab "right center left"
               (list (appl (Db $M) $epsilon $epsilon (_ s:id $NN)) $=
                     (app (Db (&cm $M k:nil)) (_ s:id $NN)))
               (list $ $= (app (Db (&cm (Ret $n) k:nil)) (_ s:id $NN)))
               (list $ $= $n))))
   (H2. "按值调用与按名调用" #:id "cbv-cbn")
   (P "到目前为止, 我们都是把CBPV作为一个整体来考虑的; 现在让我们转向CBV子系统和CBN子系统. "
      "到CBPV的翻译概述于" (Ref "fig-cbv-cbn") ". 使用一种称为" (Em "jumbo " $lambda "演算")
      " [Levy 2006b] 的特殊句法可以给出更详细的分析. 此外, 来自CBV的翻译可以分两个阶段给出; "
      "中间的演算称为" (Em "细粒度按值调用") " [Levy et al. 2003].")
   (P "由于CBV允许一个应用" (Ap $M $N) "按运算符优先或者操作数优先的方式求值, "
      "我们必须给出两种翻译. 操作数优先的翻译可以在CBPV理论中被" (Q "优化") "为:"
      (MB (To $N $vx (Ap (@ (To $M $vf (Fo $vf))) $vx)))
      "使用" (Mo "&lsquo;") "记号, 这就变成"
      (MB (To $N $vx (Pg (@ (To $M $vf (Fo $vf))) $vx)))
      "它的意思是我们首先求值" $N "并压入结果. 有趣的是, (按值调用的) ML语言的操作数优先版本有一个名为"
      "ZINC的编译器, 它所做的恰恰就是这个 [Leroy 1991], "
      "因此我们对看起来只是编译器技巧的东西有了一个语义上的解释. "
      " {原注: 我感谢Hayo Thielecke让我注意到ZINC的这一特点.}")
   ((FigEntry #:id "fig-cbv-cbn")
    "把CBV和CBN分解到CBPV之中 (部分子句)"
    (CTable
     #:attr* '((style "margin: auto; border-collapse: collapse"))
     (Tr (Hd "CBV类型") (Hd "CBPV值类型"))
     (Row (&+ $A $B) (&+ $A $B))
     (Row (&-> $A $B) (UT (@ (&-> $A (FT $B)))))
     (Tr (Hd (Span "CBV项&nbsp;&nbsp;" (J (Ext (&: $vx $A) (&: $vy $B)) $M $C)))
         (Hd (Span "CBPV计算&nbsp;&nbsp;" (J (Ext (&: $vx $A) (&: $vy $B)) $M (FT $C)))))
     (Row $vx (Ret $vx))
     (Row (sp k:inl $M) (To $M $vx (Ret (sp k:inl $vx))))
     (Row (Lam $vx $M) (Ret (Thk (Lam $vx $M))))
     (Row (Span (Ap $M $N) " (运算符优先)") (To $M $vf (To $N $vx (Ap (@ (Fo $vf)) $vx))))
     (Row (Span (Ap $M $N) " (操作数优先)") (To $N $vx (To $M $vf (Ap (@ (Fo $vf)) $vx))))
     (Tr (Hd "CBN类型") (Hd "CBPV计算类型"))
     (Row (&+ $A_ $B_) (FT (@ (&+ (UT $A_) (UT $B_)))))
     (Row (&-> $A_ $B_) (&-> (UT $A_) $B_))
     (Tr (Hd (Span "CBN项&nbsp;&nbsp;" (J (Ext (&: $vx $A_) (&: $vy $B_)) $M $C_)))
         (Hd (Span "CBPV计算&nbsp;&nbsp;" (J (Ext (&: $vx (UT $A_)) (&: $vy (UT $B_))) $M $C_))))
     (Row $vx (Fo $vx))
     (Row (sp k:inl $M) (Ret (sp k:inl (Thk $M))))
     (Row (Lam $vx $M) (Lam $vx $M))
     (Row (Ap $M $N) (Ap $M (@ (Thk $N))))))
   (P "通过所给出的翻译, 每个CBPV语义都产生一个CBV和CBN的语义, 而在许多情况下这是标准的语义. "
      "例如, 在递归的CBN模型中, 每个类型都指称一个cppo, 并且我们有"
      (MB (Tab "right center left"
               (list (Db (&+ $A_ $B_)) $= (_ (@ (&+ (Db $A_) (Db $B_))) $bot))
               (list (Db (&-> $A_ $B_)) $= (&-> (Db $A_) (Db $B_)))))
      "下面是一些CBV的例子:"
      (MB (Tab #:attr* '((columnspacing "1.5em 0.3em 0.3em"))
               "left right center left"
               (list (Txt "错误") (Db (&-> $A $B)) $= (&-> (Db $A) (@ (&+ (Db $B) $E))))
               (list (Txt "打印") (Db (&-> $A $B)) $= (&-> (Db $A) (@ (&c* (^ $A:script $ast) (Db $B)))))
               (list (Txt "不确定性") (Db (&-> $A $B)) $= (app $P:script (&c* (Db $A) (Db $B))))
               (list (Txt "全局存储") (Db (&-> $A $B)) $= (&-> $S (@ (&-> (Db $A) (@ (&c* $S (Db $B)))))))
               (list (Txt "动态生成的存储") (DbW (&-> $A $B) $w) $=
                     (Prod $x>=w (@ (&-> (S_ $x)
                                          (@ (&-> (DbW $A $x)
                                                  (Sum $y>=x (@ (&c* (S_ $y) (DbW $B $y))))))))))
               (list (Txt "控制") (Db (&-> $A $B)) $=
                     (&-> (@ (&c* (Db $A) (@ (&-> (Db $B) $R)))) $R))))
      "除了动态生成的存储的模型 (它出现在 [Levy 2002] 中) 以外, 这些都与 [Moggi 1991] "
      "中给出的模型相同 (或者同构).")
   (H2. "总结" #:id "wrapping-up")
   (P "本文对CBPV作了一个简短的介绍. 我们看到了各种形式的操作语义, 包括CK机. "
      "我们还给出了各种效应的指称模型, 并用诸如格局, 行为和观察预序这样的计算上的想法来解释它们. "
      "最后, 我们 (概略地) 描述了带效应的简单类型" $lambda
      "演算的CBV和CBN版本如何可以被看作CBPV的子系统. 这使得CBPV成为研究" $lambda
      "演算的许多方面, 特别是与效应有关的方面的一个自然框架.")
   (P "由于本文是面向一般读者的, 它只是把CBPV从帽子里变了出来, 而没有给出" (Em "先验的")
      "理由. 怀疑派的读者可能会反对这一点, 但是 (如" (Ref "preface")
      "中所提到的) 另一种做法是艰苦的: 我们会从仔细研究CBV和CBN的语义开始 "
      "(它们远比CBPV的语义复杂), 然后经验地观察到所有这些模型所共有的CBPV结构.")
   (P "我略去的" $lambda "演算和CBPV故事的另一部分是与范畴论的联系. 粗略地说, "
      $lambda "演算的模型是某种范畴, 而CBPV (带有栈和纯延续律) 的模型则由一个伴随组成, "
      "这个伴随位于解释值类型和值的范畴" $V:script
      "与解释计算类型和栈的另一个范畴" $D:script "之间. 联结词" (: $U (Mo "/") $F)
      "和计算是用伴随结构来解释的. 因此, Moggi [Moggi 1991] 提出用某种带有单子的范畴"
      $V:script "来为效应建模, 而CBPV提供了一幅更精细的图景. 更多细节见 [Levy 2005; 2004].")
   ((FigEntry #:id "fig-adjunctions")
    "CBPV语义中用到的伴随的例子"
    (MB (Tab #:attr* '((rowspacing "1.2em") (columnspacing "4em"))
             "left center"
             (list (Mtext "带效应的设定" #:attr* '((mathvariant "bold"))) (Adj $V:script $F $U $D:script))
             (list (Txt "递归") (Adj $Cpo (Txt "提升") (Txt "包含") $Cppo))
             (list (Txt "交互输入") (Adj $Set (Txt "自由" $s "-代数") (Txt "载体") $Alg_s))
             (list (Txt "不确定性") (Adj $Set (Txt "包含") $P:script $Rel))
             (list (Txt "全局存储") (Adj $Set (&c* $S $-) (&-> $S $-) $Set))
             (list (Txt "动态生成的存储")
                   (Adj (lis $W:script $Set) $ $ (lis $W^op $Set)))
             (list (Txt "控制") (Adj $Set (&-> $- $R) (&-> $- $R) (^ $Set (Sf "op"))))
             (list (Txt $Set "上的单子" $T)
                   (Adj $Set (Txt "自由" $T "-代数") (Txt "载体") (^ $Set $T))))))
   (P (Ref "fig-adjunctions") "中给出了一些例子. 这里我们用" $Cpo
      "表示cpo和连续函数的范畴; 用" $Cppo "表示带点的cpo和严格连续函数的范畴; 用" $Alg_s
      "表示" $s "-代数和同态的范畴; 用" $Rel "表示集合和关系的范畴; 用" (lis $W:script $Set)
      "表示函子" (&-> $W:script $Set) "和自然变换的范畴; 用" (^ $Set $T)
      "表示Eilenberg-Moore " $T "-代数和同态的范畴. 在动态生成的存储的情形下, 左伴随把" $A "送到"
      (_ (par0 (Sum $x>=w (@ (&c* (S_ $x) (At $A $x))))) (&in $w $W:script))
      ", 而右伴随把" $B_ "送到"
      (_ (par0 (Prod $x>=w (@ (&-> (S_ $x) (At $B_ $x))))) (&in $w $W:script))
      ". {译注: 原文最后一式写作" (At $A $x) ", 应为" (At $B_ $x) ".}")
   (P "尽管略去了这些 (以及其他) 高级的话题, 我希望本文所包含的各种各样的语义已经清楚地表明: 正如带有其所有"
      $beta "律和" $eta "律的简单类型" $lambda
      "演算是纯函数式编程的一个基础演算, 带有其等式律的CBPV也是带效应的函数式编程的一个基础演算.")
   (H2 "参考文献")
   (Ul
    (Li "S. Abramsky and G. McCusker. 1998. Call-by-Value Games. In "
        (I "Computer Science Logic: 11th International Workshop Proceedings")
        " (LNCS), M. Nielsen and W. Thomas (Eds.). Springer, 1-17.")
    (Li "M. Felleisen and D. Friedman. 1986. Control operators, the SECD-machine, and the "
        $lambda "-calculus. In " (I "Formal Description of Programming Concepts III")
        ", M. Wirsing (Ed.). North-Holland, 193-217.")
    (Li "A. Filinski. 1996. " (I "Controlling Effects")
        ". Ph.D. Dissertation. School of Computer Science, Carnegie Mellon University, "
        "Pittsburgh, Pennsylvania.")
    (Li "K. Honda and N. Yoshida. 1997. Game Theoretic Analysis of Call-by-Value Computation. In "
        (I "Automata, Languages and Programming, 24th International Colloquium")
        " (LNCS), P. Degano, R. Gorrieri, and A. Marchetti-Spaccamela (Eds.), Vol. 1256. "
        "Springer, Bologna, Italy, 225-236.")
    (Li "J. M. E. Hyland and C.-H. L. Ong. 2000. On Full Abstraction for PCF: I, II, and III. "
        (I "Information and Computation") " 163, 2 (2000), 285-408.")
    (Li "X. Leroy. 1991. " (I "The ZINC experiment: an economical implementation of the ML language")
        ". Technical Report 117. INRIA.")
    (Li "P. B. Levy. 1999. Call-By-Push-Value: a Subsuming Paradigm (Extended Abstract). In "
        (I "Proceedings, Typed " $lambda "-Calculi and Applications")
        " (LNCS), J-Y Girard (Ed.), Vol. 1581. 228-242.")
    (Li "P. B. Levy. 2001. " (I "Call-by-push-value")
        ". Ph.D. Dissertation. Queen Mary, University of London.")
    (Li "P. B. Levy. 2002. Possible World Semantics for General Storage in Call-By-Value. In "
        (I "Proceedings, 16th Annual Conference of the European Assocation for Computer Science Logic (CSL)")
        " (LNCS), J. Bradfield (Ed.), Vol. 2471. Springer, 232-246.")
    (Li "P. B. Levy. 2004. " (I "Call-By-Push-Value. A Functional/Imperative Synthesis") ". Springer.")
    (Li "P. B. Levy. 2005. Adjunction Models For Call-By-Push-Value With Stacks. "
        (I "Theory and Applications of Categories") " 14 (2005), 75-110.")
    (Li "P. B. Levy. 2006a. Call-By-Push-Value: Decomposing Call-By-Value And Call-By-Name. "
        (I "Higher-Order and Symbolic Computation") " 19, 4 (2006), 377-414.")
    (Li "P. B. Levy. 2006b. Jumbo " $lambda "-calculus. In "
        (I "Proc., 33rd International Colloquium on Automata, Languages and Programming")
        " (LNCS), Vol. 4052. Springer, 444-455.")
    (Li "P. B. Levy, A J Power, and H Thielecke. 2003. Modelling environments in call-by-value "
        "programming languages. " (I "Information and Computation") " 185 (2003), 182-210.")
    (Li "D. B. MacQueen, P. Wadler, and W. Taha. 1998. How to add laziness to a strict language "
        "without even being odd. In "
        (I "Proceedings of the 1998 ACM SIGPLAN Workshop on Standard ML")
        ". Association for Computing Machinery, Baltimore, MD, 24-30.")
    (Li "G. McCusker. 2000. Games and Full Abstraction for FPC. "
        (I "Information and Computation") " 160, 1-2 (2000), 1-61.")
    (Li "E Moggi. 1991. Notions of Computation and Monads. "
        (I "Information and Computation") " 93 (1991), 55-92.")
    (Li "H. Nickau. 1996. " (I "Hereditarily Sequential Functionals: A Game-Theoretic Approach to Sequentiality")
        ". Shaker-Verlag. Dissertation, Universit&auml;t Gesamthochschule Siegen.")
    (Li "G. D. Plotkin and J. Power. 2001. Adequacy for Algebraic Effects. In "
        (I "Proceedings of the 4th International Conference on Foundations of Software Science "
           "and Computation Structures (FoSSaCS '01)")
        ". Springer-Verlag, Berlin, Heidelberg, 1-24.")
    (Li "M. Smyth and G. D. Plotkin. 1982. The category-theoretic solution of recursive domain equations. "
        (I "SIAM Journal on Computing") " 11 (1982), 761-783."))
   )))
