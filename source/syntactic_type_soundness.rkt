#lang racket
(provide thunk:syntactic_type_soundness.html)
(require SMathML)
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (Cites . x*)
  (define (link n) `(a ((href ,(format "#ref~a" n))) ,(number->string n)))
  (define (item x)
    (if (pair? x)
        (list (link (car x)) ": " (cadr x))
        (list (link x))))
  (apply Span
         (append (list "[")
                 (apply append (add-between (map item x*) (list ", ")))
                 (list "]"))))
(define (Bib . bib*)
  (apply Ol
         (for/list ((bib (in-list bib*))
                    (i (in-naturals 1)))
           (keyword-apply Li '(#:attr*) `(((id ,(format "ref~a" i)))) bib))))
(define (format-num section index local?)
  (define path (reverse section))
  (cond ((or (eq? (car section) '*)
             (not local?)
             (null? (cdr path)))
         (if index (format "~a" index) #f))
        (else
         (format "~a.~a" (cadr path) (if index index "*")))))
(define-Entry*
  (MainLemma "主引理" "lemma"))
(define (Center . html*)
  (keyword-apply Div '(#:attr*) '(((style "text-align: center"))) html*))
(define (H3* #:id [id #f] . x*) (apply H3. #:switch? #f #:id id x*))
(define (Txt . x*)
  (apply : (map (lambda (x) (if (string? x) (Mtext x) x)) x*)))
(define (Tab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define $quad (Mspace #:attr* '((width "1em"))))
(define (Side . x*) (: $quad (apply Txt x*)))
(define (Stmt . x*) (MB (apply Txt x*)))
(define split1 (&split 1))
(define split4 (&split 4))
(define (Lbl s) (Mtext (string-append "(" s ")") #:attr* '((mathvariant "bold"))))
(define (LblM . x*) (apply Txt $lp0 (append x* (list $rp0))))
(define ((named class zh) . name*)
  (lambda x*
    (keyword-apply Div '(#:attr*) `(((class ,class)))
                   (apply B zh " (" (append name* (list ")."))) " " x*)))
(define named-theorem (named "theorem" "定理"))
(define named-definition (named "definition" "定义"))
(define (LblI s) (Mtext (string-append "(" s ")") #:attr* '((mathvariant "italic"))))
(define (Rules . row*)
  (apply Tab #:attr* '((columnspacing "3em")) "left center" row*))
(define (Grammar . row*)
  (apply Tab #:attr* '((columnspacing "3em")) "left left" row*))
(define (Eqns . row*)
  (apply Tab "right center left" row*))
(define (It s) (Mi s #:attr* '((mathvariant "italic"))))
(define (Kw s) (Mi s #:attr* '((mathvariant "sans-serif"))))
(define (SC s) (Mi s #:attr* '((mathvariant "normal") (style "font-variant: small-caps"))))
;judgments
(define $rhd (Mo "&vrtri;"))
(define (Jd G e t) (: G $rhd e $: t))
(define (Jd0 e t) (: $rhd e $: t))
(define (Upd G x t) (: G (bra0 (&\|-> x t))))
(define (Subst e x v) (Upd e x v))
(define $models $vDash)
(define (Mod . x*) (: $models (apply &: x*)))
(define $:: (Mo "::"))
(define-infix*
  (&models $models)
  (&vdash $vdash)
  (&:: $::))
;terms
(define $let (Kw "let"))
(define $be (Kw "be"))
(define $in_ (Kw "in"))
(define $Ycomb (Kw "Y"))
(define (Let x e1 e2) (split1 $let x $be e1 $in_ e2))
(define (Ap . x*) (apply split1 x*))
(define (Lam x e) (: $lambda x $. e))
(define (Plug C e) (: C (bra0 e)))
(define $hole (Mo "[]"))
(define $wrong (SC "wrong"))
(define $eval (It "eval"))
(define (Eval e) (app $eval e))
(define $Programs (It "Programs"))
(define $Answers (It "Answers"))
(define $Var (It "Var"))
(define $Const (It "Const"))
(define $ClosedVal (It "ClosedVal"))
(define $TypeOf (It "TypeOf"))
(define (TypeOf c) (app $TypeOf c))
(define $TypeCode (It "TypeCode"))
(define $TypeSchemes (It "TypeSchemes"))
(define $CPS (It "CPS"))
(define (CPS e) (app $CPS e))
(define $FV (It "FV"))
(define (FV e) (app $FV e))
(define $FTV (It "FTV"))
(define (FTV e) (app $FTV e))
(define $Dom (Mi "Dom"))
(define (Dom e) (app $Dom e))
(define $Close (It "Close"))
(define (Close t G) (appl $Close t G))
(define $int:t (It "int"))
(define $bool (It "bool"))
(define $real (It "real"))
(define $true:kw (Kw "true"))
(define $fail (Mi "fail" #:attr* '((mathvariant "bold"))))
(define (δ c v) (appl $delta c v))
(define $Wa $W:script)
;domains
(define $otimes (Mo "&otimes;"))
(define $->fin (Mo "&#8692;"))
(define $->p (Mo "&rharu;"))
(define $succ (Mo "&succ;"))
(define $setminus (Mo "&setminus;"))
(define $notin (Mo "&notin;"))
(define-infix*
  (&otimes $otimes)
  (&->fin $->fin)
  (&->p $->p)
  (&succ $succ)
  (&setminus $setminus)
  (&notin $notin))
(define $NN_bottom (_ $NN $bottom))
(define (Den e . x*) (apply : $E:script (&db0 e) x*))
(define (Ideal t) (^ $VV t))
(define (Subset t) (^ $V t))
;reductions
(define $-->> (Mo "&#8608;"))
(define $step (Mo "&longmapsto;"))
(define $steps (Mo "&#10501;"))
(define $nstep (Mo "&longmapsto;&#824;"))
(define $diverge (Mo "&uArr;"))
(define (Diverge e) (: e $diverge))
(define-infix*
  (&-->> $-->>)
  (&step $step)
  (&steps $steps)
  (&nstep $nstep))
(define $v_bold (Mi "v" #:attr* '((mathvariant "bold"))))
(define $beta_v_bold (_ $beta $v_bold))
(define $lambda_v_bold (_ $lambda $v_bold))
;types
(define (All a* t) (: $forall a* $. t))
(define $alpha* (^ $alpha $*))
(define $alpha_1..n (: $alpha_1 $..h $alpha_n))
(define $set_alpha (cur0 (&cm $alpha_1 $..h $alpha_n)))
;derivations
(define (cell x) (if (string? x) (Txt x) x))
(define (R . x*) (map cell x*))
(define (Steps . row*)
  (apply Tab #:attr* '((columnspacing "1.5em 3em")) "left left left" row*))
(define (Chain . row*)
  (apply Tab "right left" (map (lambda (r) (map cell r)) row*)))
(define (Ie x) (Txt "即&nbsp;" x))
(define (Case . x*) (apply P (B "情形") " " x*))
(define (Item n . x*) (apply P "(" (I n) ") " x*))
(define $Γ^ (&prime Γ))
(define $alls (All $alpha_1..n $tau))
(define $Gx (Upd Γ $x $alls))
(define $x^^ (&Prime $x))
(define $e^^ (&Prime $e))
(define $e^_1 (_prime $e $1))
(define $S^-1 (^ $S $-1))
(define $alpha^_1 (_prime $alpha $1))
(define $alpha^_n (_prime $alpha $n))
(define (Upd* G . p*)
  (let loop ((G G) (p* p*))
    (if (null? p*) G (loop (Upd G (car p*) (cadr p*)) (cddr p*)))))
(define $C1 (Close $tau_1 $Gx))
(define $G8 (Upd Γ $x^ $C1))
(define (CaseTable . row*)
  (keyword-apply
   Table '(#:attr*) '(((border "1") (style "margin: auto; border-collapse: collapse; text-align: center")))
   (map (lambda (r)
          (apply Tr (map (lambda (x) (Td #:attr* '((style "padding: 0.2em 1em")) x)) r)))
        row*)))
(define (Cases . row*)
  (: (Mo "{" #:attr* '((stretchy "true")))
     (apply Tab "left left" (map (lambda (r) (map cell r)) row*))))
(define $eval^ (&prime $eval))
;references
(define $ref (Kw "ref"))
(define $deref (Kw "!"))
(define $assign (Kw ":="))
(define $tref (It "ref"))
(define (Ref_ t) (Ap t $tref))
(define (Under x) (__ x $UnderBar))
(define (Pr x v) (ang0 (&cm x v)))
(define (Rho . x*)
  (let-values (((b* e) (split-at-right x* 1)))
    (apply : $rho (append b* (list $. (car e))))))
(define $rho_merge (_ $rho (It "merge")))
(define $rho_lift (_ $rho (It "lift")))
(define $vr (Mi "vr" #:attr* '((mathvariant "bold"))))
(define $r_bold (Mi "r" #:attr* '((mathvariant "bold"))))
(define $-->vr (^^ $--> $vr))
(define $stepvr (^^ $step $vr))
(define $stepsvr (^^ $steps $vr))
(define-infix*
  (&-->vr $-->vr)
  (&stepvr $stepvr)
  (&stepsvr $stepsvr))
(define $eval_vr (_ $eval $vr))
(define $kx (Kw "x"))
(define $ky (Kw "y"))
(define $kz (Kw "z"))
(define $kf (Kw "f"))
(define $kn (Kw "n"))
(define $k+ (Kw "+"))
(define (Kn n) (Kw (number->string n)))
(define (Dr x) (: $deref x))
(define (H4* #:id [id #f] . x*) (apply H4. #:switch? #f #:id id x*))
(define $ualpha (Under $alpha))
(define $AppClose (It "AppClose"))
(define (AppClose t G) (appl $AppClose t G))
(define $ImpTypeVar (It "ImpTypeVar"))
(define $AppTypeVar (It "AppTypeVar"))
(define $Values (It "Values"))
(define (Jdx s G e t) (: G (Mover $rhd (Mi s)) e $: t))
(define (Jdf G e t) (Jdx "f" G e t))
(define (Jdr G e t) (Jdx "r" G e t))
(define (Lbl* s sub) (: (Mtext "(" #:attr* '((mathvariant "bold"))) (_ (Mtext s #:attr* '((mathvariant "bold"))) (It sub))
                        (Mtext ")" #:attr* '((mathvariant "bold")))))
(define $tau^_1 (_prime $tau $1))
(define $tau^_j (_prime $tau $j))
(define $tau^_m (_prime $tau $m))
(define $v^_j (_prime $v $j))
(define $v^_1 (_prime $v $1))
(define $v^_m (_prime $v $m))
(define $x^_1 (_prime $x $1))
(define $x^_n (_prime $x $n))
(define $x^_m (_prime $x $m))
(define $alpha^_i (_prime $alpha $i))
(define $alpha^_m (_prime $alpha $m))
(define $alpha^^_1 (_Prime $alpha $1))
(define $alpha^^_m (_Prime $alpha $m))
(define $Γ^^ (&Prime Γ))
(define (RefEnv G . p*)
  (let loop ((G G) (p* p*))
    (if (null? p*) G (loop (Upd G (car p*) (Ref_ (cadr p*))) (cddr p*)))))
(define $Gref (: (Upd Γ $x_1 (Ref_ $tau_1)) $..h (bra0 (&\|-> $x_n (Ref_ $tau_n)))))
(define $Gi (RefEnv Γ $x_i $tau_i))
(define $th (Rho $theta $e))
(define $1<=i<=n (&<= $1 $i $n))
(define $sup+ (Msup (Mrow) $+))
;exceptions
(define $exception (Kw "exception"))
(define $raise (Kw "raise"))
(define $handle (Kw "handle"))
(define (Exn chi e) (split1 $exception chi $in_ e))
(define (Raise . x*) (apply split1 $raise x*))
(define (Handle e . x*) (apply split1 e $handle x*))
(define $texn (It "exn"))
(define (Exn_ t) (Ap t $texn))
(define $x_bold (Mi "x" #:attr* '((mathvariant "bold"))))
(define $vx (Mi "vx" #:attr* '((mathvariant "bold"))))
(define $stepvx (^^ $step $vx))
(define $stepsvx (^^ $steps $vx))
(define-infix*
  (&stepvx $stepvx)
  (&stepsvx $stepsvx))
(define $eval_vx (_ $eval $vx))
(define $exn_merge (_ (It "exn") (It "merge")))
(define $exn_lift (_ (It "exn") (It "lift")))
(define (LblIs s sub) (Txt $lp0 (_ (It s) (It sub)) $rp0))
(define (K s) (Kw s))
(define $-->vx (^^ $--> $vx))
(define $vrx (Mi "vrx" #:attr* '((mathvariant "bold"))))
(define $stepvrx (^^ $step $vrx))
(define $stepsvrx (^^ $steps $vrx))
(define $eval_vrx (_ $eval $vrx))
(define $-/-> (Mo "&longrightarrow;&#824;"))
(define-infix*
  (&-->vx $-->vx)
  (&stepsvrx $stepsvrx)
  (&-/-> $-/->))
;control
(define $abort (Kw "abort"))
(define $callcc (Kw "callcc"))
(define $-->v (^^ $--> $v_bold))
(define-infix* (&-->v $-->v))
(define $rhd^a (Mover $rhd (Mi "a")))
(define (Jda G e t T) (: G $rhd^a e $: (&cm t T)))
(define (Jda0 e t T) (: $rhd^a e $: (&cm t T)))
(define (Close3 t G T) (appl $Close t G T))
(define (AppClose3 t G T) (appl $AppClose t G T))
(define $sett (cur0 $tau))
(define (thunk:syntactic_type_soundness.html)
  (parameterize ([parameter:format-num format-num])
  (TnTmPrelude
   #:title "类型可靠性的一种句法方法"
   #:css "styles.css"
   (H1. "类型可靠性的一种句法方法")
   (P "Andrew K. Wright, Matthias Felleisen (Department of Computer Science, Rice University). "
      "原文标题为" (Q "A Syntactic Approach to Type Soundness")
      ", Rice Technical Report TR91-160, 1992年6月18日; 将发表于Information and Computation.")
   (P "{原注: 本研究部分地受到美国国防部National Defense Science and Engineering Graduate Fellowship, "
      "NSF资助CCR 89-17022以及Texas资助ARP/ATP-91 #003604-014的支持.}")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("type soundness / sound" "类型可靠性 / 可靠的")
     ("weak / strong soundness" "弱 / 强可靠性")
     ("subject reduction" "主体归约")
     ("subject / predicate (of a deduction)" "主体 / 谓词")
     ("faulty expression" "有错表达式")
     ("type error" "类型错误")
     ("answer" "回答")
     ("notion of reduction" "归约概念")
     ("compatible closure" "相容闭包")
     ("context / hole" "上下文 / 洞")
     ("evaluation context" "求值上下文")
     ("Standardization" "标准化")
     ("type scheme / generalization" "类型模式 / 泛化")
     ("type environment" "类型环境")
     ("principal type" "主类型")
     ("typability" "可类型化性")
     ("ideal (of a domain)" "理想")
     ("separated sum / smash product" "分离和 / smash积")
     ("inclusive predicate" "包含性谓词")
     ("reference cell / destructive assignment" "引用单元 / 破坏性赋值")
     ("store / store typing" "存储 / 存储类型指派")
     ("first-class continuation" "第一级延续")
     ("defunctionalization" "去函数化")
     ("Replacement Lemma" "替换引理"))
    'align "center")
   (H2 "摘要")
   (P "我们提出了一种为Hindley/Milner风格的多态类型系统证明类型可靠性的新方法. "
      "我们的方法的关键在于 (1) 把组合子逻辑中的主体归约定理改造到程序设计语言上, "
      "以及 (2) 使用重写技术来规定语言的语义. "
      "这一方法可以很容易地从多态函数式语言扩展到提供引用, 异常, 延续以及类似特性的命令式语言. "
      "我们用Standard ML核心的一个类型可靠性定理来演示这一技术, "
      "其中包括了对多态异常和延续的第一个类型可靠性证明.")
   (H2. "类型可靠性" #:id "sec:type-soundness")
   (P "程序设计语言的静态类型系统试图防止执行期间出现" (Em "类型错误")
      ". 类型错误的定义依赖于具体的语言和类型系统, 但总是包括把函数用在它没有定义的参数上, "
      "以及试图应用一个非函数. 若良类型的程序不会引起类型错误, 则称一个静态类型系统是"
      (Em "可靠的") "; 带有可靠的静态类型系统的程序设计语言是" (Em "强类型的") " " (Cites 7) ".")
   (P "为显式类型的单态语言设计一个可靠的类型系统是容易的, "
      "但为基于Hindley/Milner风格的多态与类型推断的语言表述一个可靠的类型系统则很微妙 "
      (Cites 6 8 15 17 20 37) ". 尽管在这一框架中对纯函数式语言的处理已经相对清楚了, "
      "但加入引用和异常这样的命令式特性需要极其小心, 而且这类系统的可靠性并不显然. "
      "要使" (Q "这样的系统能够防止类型错误") "这一断言可信, 需要一个形式的可靠性证明, "
      "而且它可能是设计类型系统时的一个关键工具.")
   (P "我们把隐式类型语言的静态类型系统看作一个过滤器, 它从更大的无类型程序的全集中挑选出良类型的程序. "
      "一个部分函数"
      (&: $eval (&-> $Programs (&union $Answers (cur0 $wrong))))
      "定义了无类型程序的语义. 对于求值引起类型错误的程序, 返回的结果是" $wrong
      "; 对于求值不终止的程序, " $eval "无定义. 令" (Jd0 $e $tau) "表示类型系统给程序" $e
      "指派类型" $tau ", 即" $e "是良类型的. 最简单的可靠性性质断言良类型的程序不会产生"
      $wrong " " (Cites 20) ".")
   ((named-definition "弱可靠性")
    "若" (Jd0 $e $tau) ", 则" (&!= (Eval $e) $wrong) ".")
   (P "尽管弱可靠性确立了静态类型系统实现了其防止类型错误的首要目标, "
      "但通常还可以证明一个更强的性质, 它把所产生的回答和程序的类型联系起来. "
      "如果我们把每个类型" $tau "看作指称所有回答的集合" $V "的不同子集" (Subset $tau)
      ", 那么强可靠性断言一个类型为" $tau "的终止程序所产生的回答" $v "是子集" (Subset $tau)
      "的元素.")
   ((named-definition "强可靠性")
    "若" (Jd0 $e $tau) "且" (&= (Eval $e) $v) ", 则" (&in $v (Subset $tau)) ".")
   (P "强可靠性允许语言的实现把值的表示与它的类型关联起来, "
      "从而省去动态类型语言所需要的表示标签. 由于对于任何类型" $tau ", " $wrong
      "都不是" (Subset $tau) "的成员, 弱可靠性可以由强可靠性推出.")
   (P "人们已经投入了大量精力来证明Hindley/Milner风格类型系统及其在程序设计语言Standard ML "
      (Cites 22 23) " 中的实际实现的类型可靠性. 已有的可靠性证明涵盖了函数式片段 " (Cites 20 36)
      ", 包括引用的扩展 " (Cites 6 17 35 37) ", 以及一个包括第一级延续的单态语言 " (Cites 8)
      ". 然而, 已有的证明有若干缺点. 类型可靠性的证明对语言语义的具体表述很敏感" --
      "语义的指称式表述与操作式表述需要不同的技术, 甚至同一个语义框架内的不同语言也需要不同的技术. "
      "两个不同语言的证明很难协调起来, 以证明一个同时包括两者特性的语言的可靠性. "
      "已有的技术很复杂, 得到的证明冗长且容易出错. 关于这类证明的困难, 我们请读者参看Tofte "
      (Cites 37) " 对Damas " (Cites 6) " 关于一个带引用的多态语言的类型可靠性定理的错误证明的讨论.")
   (P "我们提出了一种证明Hindley/Milner风格多态类型系统可靠性的简单方法. "
      "我们的方法基于组合子逻辑中的经典结果" (Em "主体归约") " " (Cites 4) ", 以及作为规定操作语义之手段的"
      (Em "重写") " " (Cites 11 12 13 14) ". 为了演示这一方法, 我们为Standard ML的核心"
      " {原注: Mitchell和Harper把函数式的多态子语言称为ML的" (Em "本质") " " (Cites 24)
      ". 然而, 为引用和异常指派类型的困难 " (Cites 6 17 35 37) " 以及它们不能由函数式核心的机制"
      (Em "表达") " " (Cites 10) " 这一事实表明它们同样重要.} "
      "发展了一个可靠性证明, 它用引用和异常扩展了一个函数式多态语言. "
      "我们还证明了Standard ML带第一级延续的扩展的可靠性. 原则上, 我们的方法可以一致地应用于任何语言; "
      "实践中, 得到的证明冗长但简单, 只需要普通的归纳技术.")
   (P "在下一章中, 我们描述一个带多态类型系统的原型函数式语言, 并讨论以前用来证明类型可靠性的各种方法. "
      (Ref "sec:syntactic-approach") "给出了我们证明类型可靠性的方法的本质; "
      "其余各章为一个具体的函数式语言及其各种扩展发展了说明性的类型可靠性证明.")
   (H2. "以往证明类型可靠性的方法" #:id "sec:previous")
   (P "任何类型可靠性证明都与语言语义的表述紧密相关. 较早的证明依赖于指称语义; "
      "后来的证明使用结构化操作语义. 下面两节从历史的角度简要介绍这些方法. 第三节讨论它们的问题. "
      "我们先简要介绍Hindley/Milner风格类型系统的表述, 以引入我们的记号.")
   (P "我们的原型函数式语言有如下 (抽象) 句法:"
      (MB (&::= $e (&\| $c $x (Lam $x $e) (Ap $e_1 $e_2) (Let $x $e_1 $e_2))))
      "其中" (&in $x $Var) "且" (&in $c $Const) ". 常量 (" $Const ") 既包括数据 (整数, 实数, 布尔值等), "
      "也包括运算 (" (&cm $+ (Mo "&divide;") $conj $disj) "等). 变量 (" $Var ") 是词法作用域的. "
      "并列表示应用, 并且是左结合的; " $lambda "表达式构造传值调用的过程抽象. 在语义上, "
      $let "表达式的行为类似于" (par0 (Ap (par0 (Lam $x $e_2)) $e_1)) ", 把" $e_1 "的值绑定到"
      $e_2 "中的" $x "上; 然而, 类型系统允许" $x "是" (Em "多态的") ": " $e_2 "中" $x
      "的不同出现可以被指派不同的类型.")
   (P "这个语言的一个多态类型系统的类型具有如下形式:"
      (MB (&::= $tau (&\| $iota_1 $..h $iota_n (&-> $tau_1 $tau_2))))
      "其中" (&cm $iota_1 $..h $iota_n) "是像" $int:t "和" $bool
      "这样的基本类型. 类型系统被表述为一个给表达式指派类型的演绎证明系统. 证明系统产生形如"
      (Jd Γ $e $tau) "的结论, 或者说" (Em "类型判断") ", 意为表达式" $e "在类型环境" Γ "中具有类型"
      $tau ". 类型环境是从变量到类型的有限映射, 用于给开表达式指派类型. 定型规则为:"
      (MB (Rules
           (list (Lbl "var") (: (Jd Γ $x $tau) (Side "若") $quad (&= (app Γ $x) $tau)))
           (list (Lbl "const") (: (Jd Γ $c $tau) (Side "若") $quad (&= (TypeOf $c) $tau)))
           (list (Lbl "abs") (&rule (Jd (Upd Γ $x $tau_1) $e $tau_2)
                                    (Jd Γ (Lam $x $e) (&-> $tau_1 $tau_2))))
           (list (Lbl "app") (&rule (Jd Γ $e_1 (&-> $tau_1 $tau_2)) (Jd Γ $e_2 $tau_1)
                                    (Jd Γ (Ap $e_1 $e_2) $tau_2)))
           (list (Lbl "let") (&rule (Jd Γ $e_1 $tau_1) (Jd Γ (Subst $e_2 $x $e_1) $tau_2)
                                    (Jd Γ (Let $x $e_1 $e_2) $tau_2)))))
      "函数" $TypeOf "给常量指派类型. " (Upd Γ $x $tau) "表示映射" Γ "在" $x "处到" $tau
      "的函数式扩展或更新; " (Subst $e $x $e^) "表示在" $e "中用" $e^ "避免捕获地代换" $x ". "
      (Em "程序") "是闭表达式. 如果一个程序" $e "在空类型环境中具有类型" $tau ", 则称它是"
      (Em "良类型的") "; 这时我们写" (Jd0 $e $tau) ".")
   (H3* "基于指称语义的证明" #:id "sec:denotational")
   (P (B "Milner " (Cites 20) ": ")
      "Milner基于无类型表达式语言的指称语义, 为一个像上面那样的函数式语言表述并证明了一个类型可靠性定理. "
      "语义domain是如下自反domain方程的解 " (Cites 32) ":"
      (MB (Eqns (list $VV $= (&oplus $BB_0 $..h $BB_n $FF $WW))
                (list $FF $= (&-> $VV $VV))))
      (&cm $BB_0 $..h $BB_n) "是基本domain (带底元), 例如整数和布尔值; " $FF "是函数domain; "
      $WW "是由单个元素" $wrong "组成的domain; " $oplus "是分离和; " $-> "构造连续函数. "
      "意义函数" $E:script "被构造为给导致类型错误的程序指派指称" $wrong
      ". 为了给带自由变量的表达式指派意义, 意义函数接受一个环境" (&: $rho (&->fin $Var $VV))
      ", 它是从变量到指称值的有限映射.")
   (P "为了确立可靠性, Milner引入了一个语义关系" $models ". 这个关系把每个类型" $tau
      "等同于domain " $VV "的一个" (Em "理想") " " (Ideal $tau) " " (Cites 18)
      ". 理想就是domain在某些运算 (子集以及有限相容子集的最小上界) 下封闭的子集; "
      "每个基本domain都构成一个理想. 如果指称值" (&in $v $VV) "是对应于" $tau "的理想的成员, 则称它"
      (Em "具有") "类型" $tau ", 记作" (Mod $v $tau) ", 即"
      (MB (: (&in $v (Ideal $tau)) (Side "当且仅当") $quad (Mod $v $tau) "."))
      "如果" $rho "的定义域至少和" Γ "的定义域一样大, 而且对于" Γ "的定义域中的每个变量" $x
      "都有" (Mod (app $rho $x) (app Γ $x)) ", 则称环境" $rho (Em "遵从") "类型环境" Γ ", 记作"
      (Mod $rho Γ) ". " (Em "语义可靠性") "定理断言, 如果表达式" $e "在类型环境" Γ "中具有类型" $tau
      ", 并且环境" $rho "遵从" Γ ", 那么" $e "在" $rho "中的指称具有类型" $tau ".")
   ((named-theorem "语义可靠性")
    "若" (Jd Γ $e $tau) "且" (Mod $rho Γ) ", 则" (Mod (Den $e $rho) $tau) ".")
   (P "这个定理通过对" $e "的结构归纳来证明. 把定理限制到闭表达式上就得到了强可靠性.")
   ((named-theorem "强可靠性")
    "若" (Jd0 $e $tau) ", 则" (Mod (Den $e $empty) $tau) ".")
   (P "弱可靠性是" $wrong "不具有任何类型这一事实的推论.")
   ((named-theorem "弱可靠性")
    "若" (Jd0 $e $tau) ", 则" (&!= (Den $e $empty) $wrong) ".")
   (P (B "Damas " (Cites 5 6) ": ")
      "Damas把Milner的结果推广到了一个带引用单元和破坏性赋值的语言. "
      "证明技术源于Milner的技术; 然而, 证明要复杂得多. 指称语义使用如下domain构造:"
      (MB (Eqns (list $VV $= (&oplus $BB_0 $..h $BB_n $FF $LL $WW))
                (list $FF $= (&-> $VV $SS (&otimes $VV $SS)))
                (list $SS $= (^ $VV $*))
                (list $LL $= $NN_bottom)))
      "其中位置domain " $LL "是自然数的平坦domain, " $SS "是存储 (值的序列) 的domain, "
      $otimes "是smash积. 过程接受一个输入值和一个存储, 产生一个结果和一个新的存储. "
      "意义函数同时以存储和环境为参数. 由于存储的存在, 类型不再是" $VV
      "中的理想, 而是从存储类型指派到" $VV "的子集的有限映射."
      " {原注: 这是一种过度简化; 对精确定义感兴趣的读者请参看Damas的学位论文 " (Cites 6) ".} "
      "存储类型指派是从位置到存储在那里的值的类型的有限映射. 由于语义关系 (" $models
      ") 必须涉及存储中的值的类型, 它不能再通过对类型的归纳来定义; "
      "它的存在性必须用一个推广了包含性谓词技术 " (Cites 31) " 的范畴论论证来确立. "
      "语义关系的复杂性使证明变得复杂; 事实上, Tofte发现了Damas的证明中的一个错误, "
      "尽管人们并不认为该定理是错的 " (Cites '(37 "第2页")) ".")
   (P (B "Abadi, Cardelli, Pierce和Plotkin " (Cites 1) ": ")
      "Abadi等人为一个带" (Em "dynamic") "类型及相关运算的函数式语言证明了类型可靠性. "
      "他们关于指称语义的证明与Milner的证明相似, 尽管" (Em "dynamic")
      "值的存在使它变得复杂. 一个" (Em "dynamic") "值是一个序对, 由一个值" $v
      "和一个取自集合" $TypeCode "的标签组成, 这个标签编码了" $v "的类型. domain方程包括一个"
      (Em "dynamic") "值的domain " $DD ":"
      (MB (Eqns (list $VV $= (&oplus $BB_0 $..h $BB_n $FF $DD $WW))
                (list $FF $= (&-> $VV $VV))
                (list $DD $= (&c* $TypeCode $VV))))
      "由于类型码对应于类型, 一个类型码的指称是一个类型. 类型又指称" $VV
      "上的理想, 但由于domain方程中不寻常的元素" $DD ", 要确立类型指称理想, "
      "就需要扩展递归类型的理想模型 " (Cites 18) ". 关于所需不动点在新模型中存在的证明涉及一个度量空间论证, "
      "但它是原来论证的直接扩展. 尽管Abadi等人使用的类型系统不是多态的, "
      "但应当可以扩展这一类型系统和可靠性证明以包括多态.")
   (P (B "Duba, Harper和MacQueen " (Cites 8) ": ")
      "Duba等人提出了若干语言, 它们用Scheme " (Cites 28)
      " 精神的第一级延续扩展了一个单态函数式核心. 他们描述了证明这些语言的类型可靠性的若干方法. "
      "其中一种是关于延续传递的指称语义的, 基于如下domain方程:"
      (MB (Eqns (list $VV $= (&oplus $BB_0 $..h $BB_n $FF $KK))
                (list $FF $= (&-> $VV $KK $AA))
                (list $KK $= (&-> $VV $AA))
                (list $AA $= (&oplus $VV $WW))))
      "其中" $KK "是延续的domain, " $AA "是回答的domain. 意义函数" $E:script
      "同时接受一个环境和一个延续. 两个语义关系分别说明了值" $v "具有类型" $tau
      "是什么意思, 记作" (Mod $v $tau) ", 以及延续" $kappa "接受类型为" $tau
      "的值是什么意思, 记作" (: $models (&:: $kappa $tau))
      ". 这两个关系通过对类型的归纳同时定义. 语义可靠性定理断言, 如果表达式" $e "在类型环境" Γ
      "中具有类型" $tau ", 并且" $rho "遵从" Γ ", 并且延续" $kappa "接受类型为" $tau "的值, 那么" $e
      "在环境" $rho "和延续" $kappa "中的意义不是" $wrong ".")
   ((named-theorem "语义可靠性")
    "若" (Jd Γ $e $tau) "且" (Mod $rho Γ) "且" (: $models (&:: $kappa $tau)) ", 则"
    (&!= (Den $e $rho $kappa) $wrong) ".")
   (P "与纯函数式的情形不同, 语义可靠性定理只断言良类型的程序不会出错 (" $wrong
      ") (弱可靠性), 而没有断言它们会产生预期类型的回答. 为了接近强可靠性, "
      "Duba等人给出了一个基于到简单类型" $lambda "演算的延续传递风格 (CPS) 翻译的论证. "
      "对于基本类型的程序, 一个表达式的指称与它的CPS变换以恒等函数为初始延续时的指称相同, 即"
      (MB (&= (Den $e $empty) (Den (Ap (CPS $e) (par0 (Lam $x $x))) $empty)) "."))
   (P "由于强可靠性对简单类型" $lambda "演算成立, 而对于基本类型的程序, "
      (par0 (Ap (CPS $e) (par0 (Lam $x $x)))) "和" $e
      "具有相同的类型, 所以强可靠性对基本类型的程序成立. 然而, 这一论证不能推广到高阶类型. "
      "更多细节请读者参看他们的论文 " (Cites '(8 "第169页")) ".")
   (H3* "基于结构化操作语义的证明" #:id "sec:sos")
   (P (B "Tofte " (Cites 36 37) ": ")
      "Tofte用结构化操作语义 " (Cites 27) " 重新表述了Milner的函数式语言. "
      "语义被规定为一个演绎证明系统; 演绎的结论" (&vdash $E (&=> $e $v))
      "断言表达式" $e "在值环境" $E "中求值为" $v
      ". 值环境是从变量到操作值的有限映射. 值要么是基本常量, 要么是闭包, 闭包是对"
      $lambda "表达式求值的结果. 可靠性定理同样需要定义操作值与类型之间的语义关系 (" $models
      "). 对于基本常量, 这个关系由函数" $TypeOf "显式规定; 对于闭包, "
      "这个关系通过对类型的归纳以及在类型正确的参数值上的求值来定义. 语义可靠性定理断言, "
      "如果表达式" $e "在类型环境" Γ "中具有类型" $tau ", 并且环境" $E "遵从" Γ ", 并且" $e
      "在环境" $E "中求值为值" $v ", 那么" $v "具有类型" $tau ".")
   ((named-theorem "语义可靠性")
    "若" (Jd Γ $e $tau) "且" (Mod $E Γ) "且" (&vdash $E (&=> $e $v)) ", 则" (Mod $v $tau) ".")
   (P "证明是直接的, 对" (&vdash $E (&=> $e $v)) "的演绎的深度进行归纳. 强可靠性和弱可靠性同前面一样可以推出.")
   (P "Tofte转向结构化操作语义是为了考虑引用. 为此, 他用形如"
      (&vdash (&cm $s $E) (&=> $e (&cm $v $s^)))
      "的结论重新表述了语义, 意为在环境" $E "和存储" $s "中, 表达式" $e "求值为值" $v
      "和新的存储" $s^ ". 语义关系现在涉及存储的内容以及存储类型指派 (" (It "ST")
      "), 即从位置到存储在那里的值的类型的映射. 语义关系"
      (&models (&: $s (It "ST")) (&: $v $tau)) "可以读作" (Q "给定类型为" (It "ST") "的存储" $s ", 值"
      $v "具有类型" $tau) ". 由于存储中的引用之间可能存在环, 这个关系不能通过归纳来定义, "
      "而必须定义为适当空间上一个单调算子的最大不动点. 语义可靠性定理断言, 如果表达式" $e
      "在类型环境" Γ "中具有类型" $tau ", 并且给定类型为" (It "ST") "的存储" $s ", 遵从" Γ "的环境"
      $E ", 以及" $e "求值为" $v "和存储" $s^ ", 那么可以为" $s^ "找到一个类型指派"
      (&prime (It "ST")) ", 使得" $v "具有类型" $tau ".")
   ((named-theorem "语义可靠性")
    "若" (Jd Γ $e $tau) "且" (&models (&: $s (It "ST")) (&: $E Γ)) "且"
    (&vdash (&cm $s $E) (&=> $e (&cm $v $s^))) ", 则存在" (&prime (It "ST")) "使得"
    (&models (&: $s^ (&prime (It "ST"))) (&: $v $tau)) ".")
   (P "这个定理通过对" (&vdash (&cm $s $E) (&=> $e (&cm $v $s^)))
      "的演绎的深度进行归纳来证明. 涉及语义关系的引理用Milner和Tofte为此目的发展的余归纳技术来证明 "
      (Cites 21) ". Leroy和Weis成功地应用Tofte的技术, 证明了多态引用的另一种类型系统的可靠性 "
      (Cites 17) ". Talpin和Jouvelot也应用这一技术证明了一个为引用推断类型, 效应和区域的系统的可靠性 "
      (Cites 35) ".")
   (P (B "Duba, Harper和MacQueen " (Cites 8) ": ")
      "Duba等人还提出了一个关于带延续的单态语言的结构化操作语义的类型可靠性证明. "
      "这个证明是对Tofte的技术的改造; 然而, 语义被大幅重构了, 因为它使用去函数化技术 " (Cites 30)
      " 来显式地表示控制流. 这个语义有两种判断形式. 第一种结论" (&vdash (&\; $E $K) (&=> $e $v))
      "表示表达式" $e "在环境" $E "和延续" $K "中求值为回答" $v ". 第二种结论"
      (&vdash $v (&=> $K $v^)) "表示延续" $K "在值" $v "处求值产生回答" $v^
      ". 和指称的情形一样, 定义了两个语义关系, 分别表示一个值具有一个类型 ("
      (Mod $v $tau) ") 以及一个延续接受一个类型 (" (: $models $K (Mo "::") $tau)
      ") 是什么意思. 和指称的情形一样, 这个定理只确立了弱可靠性.")
   ((named-theorem "语义可靠性")
    "若" (Jd Γ $e $tau) "且" (Mod $E Γ) "且" (: $models $K (Mo "::") $tau) "且"
    (&vdash (&\; $E $K) (&=> $e $v)) ", 则" (&!= $v $wrong) ".")
   (P "在存在不动点算子的情况下这一证明是否仍然成立并不清楚 " (Cites '(8 "第171页"))
      ", 在这个框架中如何得到强可靠性也不清楚.")
   (H3* "讨论" #:id "sec:discussion")
   (P "在上面的每种情形中, 一个语言或一个语言语义的不同表述的可靠性证明都涉及使用不同的证明技术. "
      "这些技术往往互不相关, 所以它们对于证明新语言或新语言特性的可靠性没有提供任何指导. "
      "对一个语言的一个看似微小的扩展可能需要彻底重构它的指称语义或结构化操作语义, "
      "因而可能需要一种全新的方法来重新确立可靠性. 例如, 在向Milner的函数式语言引入引用时, "
      "Damas改变了指称语义的domain方程以容纳一个存储成分, 这就需要一种完全不同的归纳策略. "
      "在引入" (Em "dynamic") "类型时, Abadi等人再次改变了domain方程, 并相应地扩展了类型的理想模型. "
      "为了容纳延续, Duba等人又一次改变了domain方程, 同时也放弃了Milner和Damas发展的工具. "
      "他们用一个单独的论证来确立强可靠性. 在向函数式语言的操作式表述引入引用时, "
      "Tofte改变了语义所得到的判断的形式, 并使用余归纳技术来确立证明. "
      "对于结构化操作语义中的延续, Duba等人彻底改变了语义,"
      " {原注: 此外, 他们把这当作" (Q "向Standard ML加入[延续]将是对语言的实质性改变, 而不是增量式修改的证据")
      " " (Cites '(8 "第170页")) ". 然而, 我们认为这只说明了他们的语义框架有问题.} "
      "再次戏剧性地改变了证明的结构.")
   (P "上面的每个证明都考虑的是对函数式核心带有单个扩展的语言. 很自然会问两个扩展能否合并, "
      "使得两个类型系统的自然并是可靠的. 然而, 由于每个证明都涉及不同的技术, 一般来说不可能合并这些证明. "
      "Tofte关于引用的证明和Duba等人关于延续的证明, 即使忽略Standard ML的其他特性, "
      "也不能直接保证Standard ML的类型系统是可靠的.")
   (H2. "证明类型可靠性的一种句法方法" #:id "sec:syntactic-approach")
   (P "我们的类型可靠性方法基于用" (Em "重写")
      "来对语言语义进行操作式表述. 程序求值的每个中间状态本身都是一个程序, "
      "而程序的求值通过相继的" (Em "归约") "进入新状态来完成: "
      (&step $e_1 $e_2 $..h) ". 归约要么永远继续下去 (" (Diverge $e) "), 要么达到一个不可能再进一步求值的"
      (Em "终态") ": " (&steps $e_1 $e_k) "且" (&nstep $e_k (_ $e (&+ $k $1)))
      ". 这样的终态要么表示一个回答, 要么表示一个类型错误. 因而, 证明类型可靠性就归结为证明良类型的程序只产生良类型的回答.")
   (P "程序设计语言演算, 例如" $lambda "演算, 是规定语言语义的自然选择, 使得求值的每个中间步骤都是一个程序. "
      "Plotkin " (Cites 26) " 说明了一个原型函数式语言的语义如何与" $lambda
      "演算相联系. 关于状态的" $lambda "演算扩展 " (Cites 12 14)
      " 把这一策略推广到带引用及类似构造的语言. 同样地, 控制演算 " (Cites 13 14)
      " 可以被改造来处理异常和第一级延续这样的非局部控制机制.")
   (P "由于求值的中间状态都是程序, 我们可以应用类型系统来为每个状态推出一个类型. "
      "我们证明类型可靠性的策略依赖于关于状态的类型的两个基本观察. "
      "第一个观察是, 每个中间状态都可以被指派与原程序相同的类型, 即归约保持类型:"
      (Stmt "若&nbsp;" (Jd0 $e_1 $tau) "&nbsp;且&nbsp;" (&step $e_1 $e_2) ", 则&nbsp;" (Jd0 $e_2 $tau) ".")
      "在组合子逻辑中, 这一性质称为" (Em "主体归约") " " (Cites 4) ".")
   (P "第二个观察是, 可靠的类型系统不会给作为类型错误来源的不可归约表达式指派类型, 例如"
      (&+ $1 $true:kw) ". 此外, 任何包含这样一个子表达式的表达式都是不可类型化的; "
      "我们称包含这种不可归约子表达式的表达式是" (Em "有错的") ":"
      (Stmt "若&nbsp;" $e "&nbsp;是有错的, 则不存在" $tau "使得" (Jd0 $e $tau) "."))
   (P "这两个观察合起来意味着, 从一个良类型程序可以到达的所有终态都是良类型的回答. "
      "如果" $eval "的定义把有错表达式映到" $wrong ", 那么类型系统就是弱可靠的.")
   (P "由于产生的所有回答都是良类型的程序, 主体归约也确立了强可靠性. "
      "为了陈述回答" $v "位于值的正确子集" (Subset $tau) "之中, 我们使用类型系统本身:"
      (MB (: (&in $v (Subset $tau)) (Side "当且仅当") $quad (Jd0 $v $tau) "."))
      "这就得到了一个基于回答与类型之间的" (Em "句法") "联系的可靠性定理:"
      (Stmt "若&nbsp;" (Jd0 $e $tau) ", 则要么&nbsp;" (Diverge $e) ", 要么&nbsp;" (&steps $e $v)
            "&nbsp;且&nbsp;" (Jd0 $v $tau) ".")
      "同样, 如果" $eval "的定义把有错表达式映到" $wrong ", 就可以推出强可靠性.")
   (P "总之, 证明一个句法可靠性定理包括:"
      (Ul (Li "证明主体归约,")
          (Li "刻画回答和有错表达式, 以及")
          (Li "证明有错表达式是不可类型化的."))
      "无论语言是否包括引用, 异常, 延续或其他特性的某种组合, 证明的结构总是保持不变.")
   (H3* "相关工作" #:id "sec:related")
   (P "Curry和Feys " (Cites 4) " 为组合子逻辑引入了主体归约的概念. 在组合子逻辑的语言中, "
      "结论为" (Jd0 $e $tau) "的演绎中的CL项" $e "称为" (Em "主体") ", 类型" $tau "称为"
      (Em "谓词") ". 主体归约断言演绎的主体的归约保持谓词. 主体归约对CL和" $lambda
      "演算中的项成立 " (Cites 33) ".")
   (P "Mitchell和Plotkin " (Cites 25) " 为二阶多态" $lambda
      "演算的一个变体给出了一个类型保持定理, 即主体归约. 这个语言有显式类型的声明; "
      "在存在这类声明的情况下, 类型保持的证明要简单得多. 他们没有发展类型可靠性定理.")
   (P "除了基于指称的证明之外, Abadi等人 " (Cites 1) " 还给出了一个关于结构化操作语义的" (Em "dynamic")
      "类型可靠性证明. 在他们的结构化操作语义中, 代换是立即进行的: " $lambda
      "表达式求值为自身而不是闭包, 判断中也不包含环境成分. 由于回答是句法上的值, "
      "可以把类型系统应用于回答来证明求值保持定型. 尽管这个证明与我们的主体归约证明相似, "
      "但它推广到引用或延续时显然会涉及与Tofte以及Duba等人的证明相同的困难.")
   (H3* "路线图" #:id "sec:road-map")
   (P "接下来的三章通过证明若干语言的可靠性来演示我们的方法. " (Ref "sec:functional-ml")
      "考虑一个函数式语言, 它与Milner " (Cites 20) " 考虑的语言相似. " (Ref "sec:references-exceptions")
      "考虑一个引用扩展和一个异常扩展, 并说明如何合并这些结果以考虑同时带有两者的语言. "
      "据我们所知, 这是异常的第一个可靠性证明. " (Ref "sec:continuations")
      "演示了一个提供第一级延续的扩展的可靠性, 这是多态语言中延续的第一个强类型可靠性证明. "
      "最后我们讨论我们的技术, 并就把它应用于其他语言给出建议.")
   (H2. "函数式ML" #:id "sec:functional-ml")
   (P "函数式ML是一个应用式语言, 带有常量, 传值调用的高阶函数, 以及一个Hindley/Milner风格的多态类型系统. "
      "函数式ML的演算的一个自然基础是Plotkin的无类型" $lambda_v_bold "演算 " (Cites 26) ".")
   (P "令" $Var "是一个可数的" (Em "变量") "集合, " $Const "是一个" (Em "常量") "集合. 函数式ML的"
      (Em "表达式") "和" (Em "值") "为:"
      (MB (Grammar
           (list (LblI "表达式") (&::= $e (&\| $v (Ap $e_1 $e_2) (Let $x $e_1 $e_2))))
           (list (LblI "值") (&::= $v (&\| $c $x $Ycomb (Lam $x $e))))))
      "其中" (&in $x $Var) "且" (&in $c $Const) ". 表达式的自由变量" (FV $e)
      "和绑定变量照常定义, " $lambda "表达式和" $let "表达式绑定它们的变量. " $let "表达式把"
      $e_2 "中的" $x "绑定, 但不绑定" $e_1 "中的, 即" $let "绑定不是递归的. 不动点组合子" $Ycomb
      "提供递归. 遵循Barendregt " (Cites 2) ", 我们采用如下约定: 在不同的表达式中, "
      "绑定变量总是与自由变量不同, 并且我们把只相差绑定变量的一致重命名的表达式视为相同. "
      $ClosedVal "是没有自由变量的值的集合.")
   (H3* "语义" #:id "sec:fml-semantics")
   (P "函数式ML的演算基于四个关系, 称为" (Em "归约概念") ":"
      (MB (Rules
           (list (LblI "&delta;") (: (&--> (Ap $c $v) (δ $c $v)) (Side "若" (δ $c $v) "有定义")))
           (list (LblM $beta_v_bold) (&--> (Ap (par0 (Lam $x $e)) $v) (Subst $e $x $v)))
           (list (LblI "let") (&--> (Let $x $v $e) (Subst $e $x $v)))
           (list (LblI "Y") (&--> (Ap $Ycomb $v) (Ap $v (par0 (Lam $x (Ap (par0 (Ap $Ycomb $v)) $x)))))))))
   (P "为了从常量的具体集合中抽象出来, 我们只假定存在一个部分函数:"
      (MB (&: $delta (&->p (&c* $Const $ClosedVal) $ClosedVal)))
      "它解释函数常量对闭值的应用并产生闭值. " $beta_v_bold "归约和" (It "let")
      "归约使用代换: 记号" (Subst $e $x $v) "表示在" $e "中用" $v "代换" $x
      "的自由出现, 并根据需要重命名" $v "的绑定变量以避免捕获. " (It "Y") "归约在"
      (par0 (Ap $Ycomb $v)) "周围引入一个抽象, 因为" $v "必须应用于一个值 (根据变量约定, " $x
      "不在" $v "中自由出现).")
   (P "我们把这些关系的并称为" $v_bold ", 或者在没有混淆的危险时简称为" $-->
      ". 归约概念" $v_bold "产生一个归约系统" $-->> ". 关系" $-->> "是" $-->
      "的自反, 传递, 相容闭包:"
      (MB (: (LblM $-->>) $quad
             (split4 (&rule (&--> $e_1 $e_2) (&-->> $e_1 $e_2))
                     (&-->> $e_1 $e_1)
                     (&rule (&-->> $e_1 $e_2) (&-->> $e_2 $e_3) (&-->> $e_1 $e_3))
                     (&rule (&-->> $e_1 $e_2) (&-->> (Plug $C $e_1) (Plug $C $e_2))))))
      "其中"
      (MB (&::= $C (&\| $hole (Ap $C $e) (Ap $e $C) (Let $x $C $e) (Let $x $e $C) (Lam $x $C))) ".")
      "一个" (Em "上下文") " " $C "是一个表达式, 其中有一个子表达式被替换为一个洞, 记作" $hole
      ". 表达式" (Plug $C $e) "是把表达式" $e "放入" $C "的洞中的结果; 这一操作可能涉及" $C
      "对" $e "的自由变量的捕获. 可以把等式系统构造为" $v_bold "的同余闭包, 但它在我们的工作中不起作用.")
   (P "适当地选择" $delta ", 这个演算就满足Church-Rosser性质和标准化性质; "
      "证明是Plotkin关于" $lambda_v_bold "演算的证明 " (Cites 26)
      " 的变体. 由标准化可知, 一个表达式归约到一个值, 当且仅当对抽象之外的最左最外可约式的归约导致一个值. "
      "基于这一想法, 我们可以用这个演算来定义一个求值函数 " (Cites 11) ". 令" $step "是如下关系:"
      (MB (: (LblM $step) $quad
             (&step (Plug $E $e) (Plug $E $e^)) (Side "当且仅当") $quad (&--> $e $e^)))
      "其中"
      (MB (&::= $E (&\| $hole (Ap $E $e) (Ap $v $E) (Let $x $E $e))) ".")
      "特殊的上下文" $E "是" (Em "求值上下文")
      ": 它们保证最左最外归约是整个程序中唯一可应用的归约. 在应用中从左到右求值与Standard ML一致. "
      "与" $C "上下文不同, 把表达式放入求值上下文的洞中时不可能发生捕获, 因为洞不能出现在绑定构造之内. 令"
      $steps "是" $step "的自反传递闭包. 那么部分函数" $eval "对闭表达式" $e "定义为:"
      (MB (: (LblI "eval") $quad (&= (Eval $e) $v) (Side "当且仅当") $quad (&steps $e $v) ".")))
   (P "容易看出, 把一个程序分解为一个" $v_bold "可约式和一个求值上下文的方式是唯一的. "
      "由此可知步进关系 (" $step ") 是一个函数, 因此" $eval "也是一个函数.")
   (H3* "定型" #:id "sec:fml-typing")
   (P "类型系统是一个给表达式指派类型的演绎证明系统. 函数式ML的类型为:"
      (MB (Grammar
           (list (LblI "类型") (&::= $tau (&\| $iota_1 $..h $iota_n $alpha (&-> $tau_1 $tau_2))))))
      "其中" (&cm $iota_1 $..h $iota_n) "是基本常量的基本类型 (" (&cm $int:t $bool $real)
      "等), " $alpha "取值于一个可数的" (Em "类型变量") "集合. 类型变量代表某个固定但未知的类型. 函数类型"
      (&-> $tau_1 $tau_2) "是右结合的.")
   (P "多态类型系统允许变量以一集不同的类型使用. 例如, 如果恒等函数" (Lam $x $x) "被" $let
      "绑定到变量" $f ", 那么" $f "可以作为类型为" (&-> $int:t $int:t) "的函数使用并应用于类型为" $int:t
      "的值, 也可以作为类型为" (&-> $bool $bool) "的函数使用并应用于类型为" $bool "的值. "
      (Em "类型模式") "表示这样的类型集合 (" $alpha* "表示零个或多个互不相同的类型变量):"
      (MB (Grammar
           (list (LblI "类型模式") (&::= $sigma (All $alpha* $tau))))))
   (P "类型或类型模式的自由类型变量" (FTV $sigma) "照常定义, 其中" (All $alpha_1..n $tau)
      "在" $tau "中绑定" $alpha_1 "到" $alpha_n ". 我们把只相差绑定类型变量的一致重命名, "
      "或者只相差绑定出现的重新排序的类型模式视为相同. 我们还把" (All $ $tau) "和" $tau
      "视为相同, 所以类型可以看作没有绑定类型变量的类型模式.")
   (P "类型模式" (All $alpha_1..n $tau) "表示通过在" $tau "中代换" $alpha_1 "到" $alpha_n
      "可以得到的类型的集合. 这由" (Em "泛化") "的概念形式化: 如果对" $sigma
      "的绑定变量存在一个代换得到" $tau ", 则称类型模式" $sigma "泛化类型" $tau ", 记作"
      (&succ $sigma $tau) ". 代换" $S "是一个从类型变量到类型的 (部分) 函数. "
      "代换可以以显然的方式应用于类型; 我们写作" (: $S $tau) ". 类型模式上的代换遵从绑定类型变量, "
      "并且是避免捕获的. 类型的泛化定义为:"
      (MB (: (LblM $succ) $quad
             (&succ (All $alpha_1..n $tau^) $tau) (Side "当且仅当") $quad
             (&= (: $S $tau^) $tau) (Side "且") $quad (&= (Dom $S) $set_alpha)
             (Side "对某个" $S) "."))
      "泛化被推广到类型模式上:"
      (MB (: (LblM $succ) $quad
             (&succ $sigma $sigma^) (Side "当且仅当") $quad (Txt "每当&nbsp;" (&succ $sigma^ $tau)
                                                              "&nbsp;时都有&nbsp;" (&succ $sigma $tau)) "."))
      "一些例子是:"
      (MB (Eqns (list $tau $succ $tau)
                (list (All $alpha (&-> $alpha $alpha)) $succ (&-> $int:t $int:t))
                (list (All (: $alpha_1 $alpha_2) (&-> $alpha_1 $alpha_2)) $succ (&-> $int:t $bool))
                (list (All $alpha (&-> $alpha $alpha)) $succ (&-> $alpha_2 $alpha_2))
                (list (All (: $alpha_1 $alpha_2) (&-> $alpha_1 $alpha_2)) $succ
                      (All $alpha_1 (&-> $alpha_1 $alpha_2)))))
      "泛化是类型模式上的一个偏序.")
   (P "为了给开表达式指派类型, 关于自由变量的类型的假设由" (Em "类型环境") "提供, 记作" Γ
      ". 类型环境是从变量到类型模式的有限映射. 类型环境的自由类型变量" (FTV Γ)
      "是其值域中的类型模式的自由类型变量. 为了陈述和证明各种引理, 逐点地定义类型环境上的代换是方便的, 即"
      (&= (app $S (cur0 (&cm (ang0 (&cm $x_1 $sigma_1)) $..h (ang0 (&cm $x_n $sigma_n)))))
          (cur0 (&cm (ang0 (&cm $x_1 (: $S $sigma_1))) $..h (ang0 (&cm $x_n (: $S $sigma_n))))))
      ".")
   (let ((fig1
          (Rules
           (list (Lbl "var") (: (Jd Γ $x $tau) (Side "若") $quad (&succ (app Γ $x) $tau)))
           (list (Lbl "const") (: (Jd Γ $c $tau) (Side "若") $quad (&succ (TypeOf $c) $tau)))
           (list (Lbl "Y") (Jd Γ $Ycomb (&-> (par0 (&-> (par0 (&-> $tau_1 $tau_2)) $tau_1 $tau_2)) $tau_1 $tau_2)))
           (list (Lbl "abs") (&rule (Jd (Upd Γ $x $tau_1) $e $tau_2)
                                    (Jd Γ (Lam $x $e) (&-> $tau_1 $tau_2))))
           (list (Lbl "app") (&rule (Jd Γ $e_1 (&-> $tau_1 $tau_2)) (Jd Γ $e_2 $tau_1)
                                    (Jd Γ (Ap $e_1 $e_2) $tau_2)))
           (list (Lbl "let") (&rule (Jd Γ $e_1 $tau_1) (Jd (Upd Γ $x (Close $tau_1 Γ)) $e_2 $tau_2)
                                    (Jd Γ (Let $x $e_1 $e_2) $tau_2))))))
     (Div #:attr* '((id "fig1") (style "border-top: 1px solid; border-bottom: 1px solid; padding: 0.5em 0"))
          (MB fig1)
          (MB (: (&= (Close $tau Γ) (All $alpha_1..n $tau)) (Side "其中") $quad
                 (&= $set_alpha (&setminus (FTV $tau) (FTV Γ)))))
          (Center "图1: 函数式ML的定型规则")))
   (P "函数" (&: $TypeOf (&-> $Const $TypeSchemes)) "给每个常量关联一个类型模式. "
      "由于我们没有精确地规定常量的集合, 函数式ML实际上是一类语言, 以集合" $Const "以及函数" $delta
      "和" $TypeOf "为参数. 正如标准化性质和Church-Rosser性质限制了可容许的" $delta "函数的集合, "
      "为了使类型可靠性成立, " (&cm $Const $delta) "和" $TypeOf "的具体选择必须满足一个"
      (Em "可类型化性") "条件. 对于每个" (&cm $c $tau $tau^) "和" $v ","
      (MB (: (LblM $delta "-可类型化性") $quad
             (Tab "left"
                  (list (Txt "若&nbsp;" (&succ (TypeOf $c) (&-> $tau^ $tau)) "&nbsp;且&nbsp;" (Jd0 $v $tau^) ","))
                  (list (Txt "则&nbsp;" (δ $c $v) "&nbsp;有定义且&nbsp;" (Jd0 (δ $c $v) $tau) ".")))))
      "这一条件要求" $delta "对于所有函数类型的常量和类型匹配的参数都有定义, 并且限制了" $delta
      "可以产生的结果的集合. 这暂时排除了像除法这样不是在其输入类型的所有值上都有定义的函数常量.")
   (P "对于函数式ML的表达式" $e ", " (Em "类型判断") " " (Jd Γ $e $tau)
      "是根据图1中的推理规则构造的演绎的结论. 判断" (Jd Γ $e $tau) "读作" (Q "在类型环境" Γ "中, 表达式"
      $e "具有类型" $tau) ". 如果判断中的类型环境是空的, 我们写作" (Jd0 $e $tau) ". 如果表达式" $e
      "是闭的, 并且存在一个判断" (Jd0 $e $tau) ", 则称它是一个" (Em "良类型的程序") ".")
   (P "在这一定型规则的表述中, 对一个表达式只有一条规则可以应用. 因此, "
      "如果存在一个给表达式指派特定类型的演绎, 那么这个演绎是唯一的. "
      "这使得对类型判断的演绎的结构进行归纳的证明, 可以通过对类型判断中的表达式的结构进行情形分析来进行.")
   (P "这个类型系统有一个重要性质: 存在一个算法" $Wa "来判定一个表达式是否具有类型 " (Cites 20)
      ". 给定一个类型环境和一个表达式, 算法计算出一个代换和一个类型. 算法关于类型系统是可靠的 "
      (Cites 20) ", 意思是它只推断出有效的类型指派.")
   ((named-theorem $Wa "的可靠性")
    "[Milner] 若" (&= (tu0 $S $tau) (appl $Wa Γ $e)) "成功, 则" (Jd (: $S Γ) $e $tau) ".")
   (P "算法也是完全的 " (Cites 5) ", 意思是如果一个表达式有一个有效的类型指派, "
      "那么算法会找到一个类型指派. 此外, 算法总是终止.")
   ((named-theorem $Wa "的完全性")
    "[Damas, Milner] 若" (Jd (: $S_1 Γ) $e $tau_1) ", 则" (&= (tu0 $S $tau) (appl $Wa Γ $e))
    "成功, 并且存在" $S^ "使得" (&= (: $S^ (par0 (: $S Γ))) (: $S_1 Γ)) "且"
    (&succ (: $S^ (Close $tau (: $S Γ))) $tau_1) ". 若" (appl $Wa Γ $e) "不成功, 则它以" $fail "停止.")
   (P "证明完全性需要证明如果一个表达式有类型, 那么它有一个" (Em "主") "类型, 所有其他类型都是它的代换实例.")
   ((named-theorem "主类型指派")
    "若" (Jd Γ $e $tau_1) ", 则存在" $tau "使得" (Jd Γ $e $tau) ", 并且每当" (Jd Γ $e $tau_2)
    "时都有" (&succ (Close $tau Γ) $tau_2) ". 称类型" $tau "是" $e "在" Γ "中的" (Em "主") "类型.")
   (P "可靠且完全的算法的存在确立了类型系统的可判定性. 然而, 这仅仅是类型系统的一个性质, "
      "对于类型系统与语言语义之间的关系什么也没说.")
   (H3* "类型可靠性" #:id "sec:fml-soundness")
   (P "我们的类型可靠性证明依赖于主体归约的概念 " (Cites 4)
      ". 主体归约性质断言归约保持表达式的类型. 下面的" (Ref "fml-subject-reduction")
      "把主体归约推广到函数式ML上.")
   (P "仅有主体归约本身并不足以得到类型可靠性. 此外, 我们还必须证明包含类型错误的程序是不可类型化的. "
      "换言之, 如果一个表达式" $e "由于某个类型错误而不可归约, 比如说"
      (par0 (Ap (Kw "/") (Kw "1") (Kw "0")))
      ", 那么类型系统不应能给这个表达式指派类型. 否则, 一个良类型的程序就可能在不违反主体归约的情况下归约到这样一个表达式, "
      "而仍然引起类型错误. 我们把这种带有类型错误的表达式称为" (Em "有错表达式") ", 并证明有错表达式不能被定型.")
   (P "我们不加赘述地使用的一些关于演绎的显然事实是:")
   (Item "i" "若" (Jd Γ (Plug $C $e) $tau) ", 则存在" $Γ^ "和" $tau^ "使得" (Jd $Γ^ $e $tau^) ";")
   (Item "ii" "若不存在" (&cm $Γ^ $tau^) "使得" (Jd $Γ^ $e $tau^) ", 则不存在" (&cm Γ $tau) "使得"
         (Jd Γ (Plug $C $e) $tau) ".")
   (P "这些事实源于 (1) 每种表达式形式恰好有一条推理规则, 以及 (2) 每条推理规则对于其结论中的表达式的每个子表达式都要求一个证明. "
      "关于泛化的若干事实可以从" $Close "的定义推出:")
   (Item "i" "若" (&succ $sigma^ $sigma) ", 则" (&succ (Close $tau_1 (Upd Γ $x $sigma^)) (Close $tau_1 (Upd Γ $x $sigma))) ";")
   (Item "ii" "若" (&notin $x (Dom Γ)) ", 则" (&succ (Close $tau_1 Γ) (Close $tau_1 (Upd Γ $x $sigma))) ".")
   (P "下面的引理断言, 判断" (Jd Γ $e $tau) "的类型环境" Γ "中不在表达式" $e "中自由出现的额外变量可以忽略.")
   ((Lemma #:id "fml-env")
    "若对于所有" (&in $x (FV $e)) "都有" (&= (app Γ $x) (app $Γ^ $x)) ", 则" (Jd Γ $e $tau)
    "当且仅当" (Jd $Γ^ $e $tau) ".")
   (P "我们在函数式ML及其扩展的主体归约证明中使用的一个关键引理是替换引理, 它改编自Hindley和Seldin "
      (Cites '(16 "第181页")) ". 它允许把一个可类型化表达式的某个子表达式替换为另一个相同类型的子表达式, 而不扰动整个表达式的类型.")
   ((Lemma #:id "fml-replacement")
    (B "(替换)") " 若:"
    (Item "i" $D:script "是一个结论为" (Jd Γ (Plug $C $e_1) $tau) "的演绎,")
    (Item "ii" (_ $D:script $1) "是" $D:script "的一个结论为" (Jd $Γ^ $e_1 $tau^) "的子演绎,")
    (Item "iii" (_ $D:script $1) "在" $D:script "中出现在与" $C "中的洞 (" $hole ") 相对应的位置, 并且")
    (Item "iv" (Jd $Γ^ $e_2 $tau^) ",")
    "则" (Jd Γ (Plug $C $e_2) $tau) ".")
   ((proof)
    "我们把演绎看作以结论为根的树. 令" (_ $D:script $2) "是结论为" (Jd $Γ^ $e_2 $tau^)
    "的演绎. 把子树" (_ $D:script $1) "从" $D:script "中剪下, 并替换为" (_ $D:script $2)
    ". 把所得的树中" $e_1 "的所有相关出现替换为" $e_2 ". 那么所得的树是一个结论为"
    (Jd Γ (Plug $C $e_2) $tau) "的有效演绎, 这可以通过对树的高度归纳来证明 " (Cites '(16 "第181页")) ".")
   (P "函数式ML的主体归约断言" $v_bold "的归约保持类型.")
   ((MainLemma #:id "fml-subject-reduction")
    (B "(主体归约)") " 若" (Jd Γ $e_1 $tau) "且" (&--> $e_1 $e_2) ", 则" (Jd Γ $e_2 $tau) ".")
   ((proof)
    "证明根据归约" (&--> $e_1 $e_2) "进行情形分析."
    (Case (&--> (Ap $c $v) (δ $c $v)) ". 由" (B "app") ", 从" (Jd Γ (Ap $c $v) $tau) "可得"
          (Jd Γ $c (&-> $tau^ $tau)) "以及" (Jd Γ $v $tau^) ". 因此由" $delta "-可类型化性条件, "
          (Jd Γ (δ $c $v) $tau) ".")
    (Case (&--> (Ap (par0 (Lam $x $e)) $v) (Subst $e $x $v)) ". 由" (B "app") ", 从"
          (Jd Γ (Ap (par0 (Lam $x $e)) $v) $tau) "我们有" (Jd Γ $v $tau^) "以及"
          (Jd Γ (Lam $x $e) (&-> $tau^ $tau)) ". 由后者及" (B "abs") "可得" (Jd (Upd Γ $x $tau^) $e $tau)
          ". 因此由" (Ref "fml-substitution") ", " (Jd Γ (Subst $e $x $v) $tau) ".")
    (Case (&--> (Let $x $v $e) (Subst $e $x $v)) ". 由" (B "let") ", 从" (Jd Γ (Let $x $v $e) $tau)
          "我们有" (Jd Γ $v $tau^) "以及" (Jd (Upd Γ $x (Close $tau^ Γ)) $e $tau) ". 由于"
          (&= (Close $tau^ Γ) (All $alpha_1..n $tau^)) ", 其中" (&= $set_alpha (&setminus (FTV $tau^) (FTV Γ)))
          ", 由" (Ref "fml-substitution") "我们有" (Jd Γ (Subst $e $x $v) $tau) ".")
    (Case (&--> (Ap $Ycomb $v) (Ap $v (par0 (Lam $x (Ap (par0 (Ap $Ycomb $v)) $x))))) ". 由"
          (B "Y") "和" (B "app") ", 从" (Jd Γ (Ap $Ycomb $v) $tau) ", 其中" (&= $tau (&-> $tau_1 $tau_2)) ", 可得"
          (MB (Steps (R "(1)" (Jd Γ $v (&-> (par0 (&-> $tau_1 $tau_2)) $tau_1 $tau_2)) "")))
          "然后从" (Jd Γ (Ap $Ycomb $v) $tau) ","
          (MB (Steps (R "" (Jd (Upd Γ $x $tau_1) (Ap $Ycomb $v) (&-> $tau_1 $tau_2)) "由引理4.1,")
                     (R "" (Jd (Upd Γ $x $tau_1) (Ap (par0 (Ap $Ycomb $v)) $x) $tau_2) "由app,")
                     (R "" (Jd Γ (Lam $x (Ap (par0 (Ap $Ycomb $v)) $x)) (&-> $tau_1 $tau_2)) "由abs,")
                     (R "" (Jd Γ (Ap $v (par0 (Lam $x (Ap (par0 (Ap $Ycomb $v)) $x)))) (&-> $tau_1 $tau_2))
                        "由app及(1)."))))
    (P "这就完成了证明的要点. 还需要确立若干引理."))
   (P "代换引理是证明涉及代换的归约保持类型的关键.")
   ((Lemma #:id "fml-substitution")
    (B "(代换)") " 若" (Jd $Gx $e $tau^) "且" (&notin $x (Dom Γ)) "且" (Jd Γ $v $tau) "且"
    (&= (&cap $set_alpha (FTV Γ)) $empty) ", 则" (Jd Γ (Subst $e $x $v) $tau^) ".")
   ((proof)
    "我们对" (Jd $Gx $e $tau^) "的证明的长度进行归纳, 并对最后一步进行情形分析."
    (Case (&= $e $c) ". 那么由" (B "const") ", " (&succ (TypeOf $c) $tau^) ", 从而由" (B "const") ", "
          (Jd Γ $c $tau^) ". 于是" (Jd Γ (Subst $c $x $v) $tau^) ", 因为" (&= (Subst $c $x $v) $c) ".")
    (Case (&= $e $x^) ". 若" (&!= $x^ $x) ", 则由" (B "var") ", " (&succ (app Γ $x^) $tau^)
          ", 再由" (B "var") ", " (Jd Γ $x^ $tau^) ". 因此" (Jd Γ (Subst $x^ $x $v) $tau^) ", 因为"
          (&= (Subst $x^ $x $v) $x^) ".")
    (P "若" (&= $x^ $x) ", 则由" (B "var")
       (MB (Tab "left"
                (list (&succ (app $Gx $x) $tau^))
                (list (Ie (: (&succ $alls $tau^) ",")))))
       "即我们可以找到一个定义域为" $set_alpha "的代换" $S "使得" (&= (: $S $tau) $tau^)
       ". 接下来, 由于" (Jd Γ $v $tau) ", 由" (Ref "fml-subst-stable") "我们有" (Jd (: $S Γ) $v (: $S $tau))
       ", 因此" (Jd (: $S Γ) $v $tau^) ". 但" (&= (&cap (Dom $S) (FTV Γ)) $empty) ", 所以"
       (&= (: $S Γ) Γ) ". 此外" (&= (Subst $x $x $v) $v) ", 因此" (Jd Γ (Subst $x $x $v) $tau^) ".")
    (Case (&= $e (Lam $x^ $e_1)) ". 由" (B "abs") ", 从假设" (Jd $Gx (Lam $x^ $e_1) $tau^) "可得"
          (&= $tau^ (&-> $tau_1 $tau_2)) ", 以及"
          (MB (Tab "left"
                   (list (Jd (Upd $Gx $x^ $tau_1) $e_1 $tau_2))
                   (list (Ie (Jd (Upd* Γ $x^ $tau_1 $x $alls) $e_1 $tau_2)) "."))))
    (P "选取一个代换" (&: $S (&-> $set_alpha (cur0 (&cm $alpha^_1 $..h $alpha^_n)))) ", 使得"
       (&cm $alpha^_1 $..h $alpha^_n) ", " (&cm $alpha_1 $..h $alpha_n) "以及" (FTV Γ) "都互不相交. 那么"
       (MB (Steps (R "(2)" (Jd (Upd* Γ $x^ (: $S $tau_1) $x $alls) $e_1 (: $S $tau_2)) "由引理4.5,")
                  (R "(3)" (Jd (Upd Γ $x^ (: $S $tau_1)) $v $tau) "由引理4.1, 以及")
                  (R "(4)" (&= (&cap (FTV (Upd Γ $x^ (: $S $tau_1))) $set_alpha) $empty) "由" $S "的选取.")))
       "因而由归纳假设及 (2), (3) 和 (4), " (Jd (Upd Γ $x^ (: $S $tau_1)) (Subst $e_1 $x $v) (: $S $tau_2))
       ". 由于" $S "是双射, " $S^-1 "存在, 因此"
       (MB (Steps (R "" (Jd (app $S^-1 (Upd Γ $x^ (: $S $tau_1))) (Subst $e_1 $x $v) (app $S^-1 (: $S $tau_2)))
                     "由引理4.5,")
                  (R "" (Ie (Jd (Upd Γ $x^ $tau_1) (Subst $e_1 $x $v) $tau_2)) ".")))
       "但这样一来"
       (MB (Steps (R "" (Jd Γ (Lam $x^ (Subst $e_1 $x $v)) (&-> $tau_1 $tau_2)) "由abs,")
                  (R "" (Ie (Jd Γ (Subst (par0 (Lam $x^ $e_1)) $x $v) (&-> $tau_1 $tau_2))) "."))))
    (Case (&= $e (par0 (Ap $e_1 $e_2))) ". 由" (B "app") "的第一个前提, 从"
          (Jd $Gx (par0 (Ap $e_1 $e_2)) $tau^)
          (MB (Steps (R "" (Jd $Gx $e_1 (&-> $tau_1 $tau^)) "")
                     (R "(5)" (Jd Γ (Subst $e_1 $x $v) (&-> $tau_1 $tau^)) "由归纳假设.")))
          "由" (B "app") "的第二个前提"
          (MB (Steps (R "" (Jd $Gx $e_2 $tau_1) "")
                     (R "(6)" (Jd Γ (Subst $e_2 $x $v) $tau_1) "由归纳假设.")))
          "那么由" (B "app") "及 (5) 和 (6)"
          (MB (Tab "left"
                   (list (Jd Γ (par0 (Ap (Subst $e_1 $x $v) (Subst $e_2 $x $v))) $tau^))
                   (list (Ie (Jd Γ (Subst (par0 (Ap $e_1 $e_2)) $x $v) $tau^)) "."))))
    (Case (&= $e (Let $x^ $e_1 $e_2)) ". 由" (B "let") "的第一个前提"
             (MB (Steps (R "" (Jd $Gx $e_1 $tau_1) "")
                        (R "(7)" (Jd Γ (Subst $e_1 $x $v) $tau_1) "由归纳假设.")))
             "由" (B "let") "的第二个前提"
             (MB (Steps (R "" (Jd (Upd $Gx $x^ $C1) $e_2 $tau^) "")
                        (R "(8)" (Ie (: (Jd (Upd $G8 $x $alls) $e_2 $tau^) ".")) "")))
             "由于" (Jd Γ $v $tau)
             (MB (Steps (R "(9)" (Jd $G8 $v $tau) "由引理4.1.")))
             "现在"
             (MB (Chain
                  (list "" (&cap $set_alpha (FTV $G8)))
                  (list $sube (&cap $set_alpha (par0 (&union (FTV Γ) (FTV $C1)))))
                  (list $= (&cap $set_alpha (FTV $C1)))
                  (list $= (&cap $set_alpha (par0 (&setminus (FTV $tau_1) (par0 (&setminus (FTV $tau_1) (FTV $Gx)))))))
                  (list $= (&cap $set_alpha (FTV $tau_1) (FTV $Gx)))
                  (list $sube (&cap $set_alpha (par0 (&union (FTV Γ) (FTV $alls)))))
                  (list $= (&cap $set_alpha (FTV $alls)))
                  (list $= (&cap $set_alpha (par0 (&setminus (FTV $tau) $set_alpha))))
                  (list $= $empty)))
             "所以由归纳假设及 (8) 和 (9)"
             (MB (Steps (R "" (Jd $G8 (Subst $e_2 $x $v) $tau^) "")
                        (R "" (Jd (Upd Γ $x^ (Close $tau_1 Γ)) (Subst $e_2 $x $v) $tau^) "由引理4.6,")
                        (R "" (Jd Γ (Let $x^ (Subst $e_1 $x $v) (Subst $e_2 $x $v)) $tau^) "由let及(7),")
                        (R "" (Ie (Jd Γ (Subst (par0 (Let $x^ $e_1 $e_2)) $x $v) $tau^)) "."))))
    (P "{译注: 原文最后两行把" $e_1 "误写成了" $v_1 ", 应为笔误.}"))
   (P (Ref "fml-subst-stable") "确立了定型在代换下是稳定的.")
   ((Lemma #:id "fml-subst-stable")
    "若" (Jd Γ $e $tau) "且" $S "是一个代换, 则" (Jd (: $S Γ) $e (: $S $tau)) ".")
   ((proof)
    "证明对" (Jd Γ $e $tau) "的证明的长度进行归纳, 并对最后一步进行情形分析. 这个证明是对Tofte关于一个类似引理的证明 "
    (Cites '(37 "引理4.2")) " 的改造.")
   (P "最后, " (Ref "fml-generalize") "表明泛化类型环境中一个变量的类型不影响演绎的结论.")
   ((Lemma #:id "fml-generalize")
    "若" (Jd (Upd Γ $x $sigma) $e $tau) "且" (&succ $sigma^ $sigma) ", 则" (Jd (Upd Γ $x $sigma^) $e $tau) ".")
   ((proof)
    "证明对" (Jd (Upd Γ $x $sigma) $e $tau) "的证明的长度进行归纳, 并对最后一步进行情形分析. "
    "这个证明是对Damas和Milner关于一个类似引理的证明 " (Cites '(5 "引理1")) " 的改造. 唯一有趣的情形是"
    $let "表达式的情形."
    (Case (&= $e (Let $x^ $e_1 $e_2)) ". 由" (B "let") "的第一个前提"
          (MB (Steps (R "" (Jd (Upd Γ $x $sigma) $e_1 $tau_1) "")
                     (R "(10)" (Jd (Upd Γ $x $sigma^) $e_1 $tau_1) "由归纳假设.")))
          "由" (B "let") "的第二个前提"
          (MB (Steps (R "" (Jd (Upd* Γ $x $sigma $x^ (Close $tau_1 (Upd Γ $x $sigma))) $e_2 $tau) "")
                     (R "" (Jd (Upd* Γ $x $sigma^ $x^ (Close $tau_1 (Upd Γ $x $sigma))) $e_2 $tau) "由归纳假设.")
                     (R "(11)" (Jd (Upd* Γ $x $sigma^ $x^ (Close $tau_1 (Upd Γ $x $sigma^))) $e_2 $tau) "由归纳假设.")))
          "那么由" (B "let") "及 (10) 和 (11), " (Jd (Upd Γ $x $sigma^) (Let $x^ $e_1 $e_2) $tau) "."))
   (P "主体归约的一个推论是标准归约步骤保持类型.")
   ((Corollary #:id "fml-steps")
    "若" (Jd Γ $e_1 $tau) "且" (&steps $e_1 $e_2) ", 则" (Jd Γ $e_2 $tau) ".")
   ((proof)
    "首先, 若" (&step $e_1 $e_2) ", 则" (&= $e_1 (Plug $E $e)) "且" (&= $e_2 (Plug $E $e^)) "且"
    (&--> $e $e^) ", 所以由替换引理, " (Jd Γ $e_2 $tau) ". 然后对归约序列" (&steps $e_1 $e_2)
    "的长度归纳即得结果.")
   (P "主体归约保证, 如果我们从一个可类型化的表达式出发, 那么无论经过什么归约序列, 都不会到达一个不可类型化的表达式. "
      "然而, 这本身并不能得到类型可靠性. 主体归约只是保证可类型化性所蕴涵的任何性质都被归约保持. "
      "我们所寻求的关键性质是可类型化表达式的求值不会" (Em "卡住") ".")
   ((Definition #:id "fml-stuck")
    (B "(卡住的表达式)") " 如果" $e "不是一个值, 并且不存在" $e^ "使得" (&step $e $e^)
    ", 则称表达式" $e "的求值是" (Em "卡住的") ".")
   (P "当然, 一个表达式最终是否归约到一个卡住的表达式不是一个可判定的性质. "
      "我们用一个" (Em "有错") "表达式的集合来近似会卡住的表达式的集合.")
   ((Definition #:id "fml-faulty")
    (B "(有错表达式)") " 函数式ML的" (Em "有错") "表达式是包含一个子表达式" (par0 (Ap $c $v))
    "的表达式, 其中" (δ $c $v) "无定义.")
   (P "其想法是任何有错表达式都" (Em "可能") "卡住, 即性质" (Q "归约到一个有错表达式") "是对"
      (Q "归约到一个卡住的表达式") "的一个保守近似. 因而有错表达式是卡住的表达式的超集. 例如, 表达式"
      (par0 (Ap (par0 (Lam (Kw "y") (Kw "2"))) (par0 (Lam (Kw "x") (Ap (Kw "+") (Kw "1") $true:kw)))))
      "由于子表达式" (par0 (Ap (Kw "+") (Kw "1") $true:kw)) "而是有错的, 但它没有卡住, 因为它归约到"
      (Kw "2") ".")
   (P "求值的行为由下面的引理概括. 令" (Diverge $e) "表示" $e "发散, 即对某个" $e^ "有" (&step $e $e^)
      ", 并且对于所有满足" (&steps $e $e^) "的" $e^ ", 都存在" $e^^ "使得" (&step $e^ $e^^) ".")
   ((Lemma #:id "fml-uniform")
    (B "(一致求值)") " 对于闭的" $e ", 如果不存在" $e^ "使得" (&steps $e $e^) "且" $e^
    "是有错的, 那么要么" (Diverge $e) ", 要么" (&steps $e $v) ".")
   ((proof)
    "对归约序列的长度进行归纳, 我们只需证明: 要么" $e "是有错的, 要么" (&step $e $e^) "且" $e^
    "是闭的, 要么" $e "是一个值. 由" $step "的定义, " (&step $e $e^) "当且仅当" (&= $e (Plug $E $e_1)) ", "
    (&= $e^ (Plug $E $e^_1)) ", 并且" (&--> $e_1 $e^_1) ". (回忆"
    (&::= $E (&\| $hole (Ap $E $e) (Ap $v $E) (Let $x $E $e))) ".) 我们对" $e "的结构进行归纳."
    (Case (&= $e (&cm $c $Ycomb)) "或" (Lam $x $e) ". 那么" $e "是一个值.")
    (Case (&= $e $x) ". 由于" $e "是闭的, 这一情形不可能出现.")
    (Case (&= $e (Let $x $e_1 $e_2)) ". 由关于" $e_1 "的归纳假设, 有三种情形需要考虑. 若" $e_1 "是有错的, 则"
          (Let $x $e_1 $e_2) "是有错的. 若" (&= $e_1 (Plug $E_1 $e^)) "且" (&--> $e^ $e^^) ", 则"
          (&= $e (Plug $E $e^)) ", 其中" (&= $E (Let $x $E_1 $e_2)) "; 因而" (&step $e (Plug $E $e^^))
          ". 否则, 若" $e_1 "是一个值, 则" (&step (Let $x $e_1 $e_2) (Subst $e_2 $x $e_1)) ".")
    (Case (&= $e (par0 (Ap $e_1 $e_2))) ". 由关于" $e_1 "的归纳假设, 有三种情形需要考虑. 若" $e_1
          "是有错的, 则" (par0 (Ap $e_1 $e_2)) "是有错的. 若" (&= $e_1 (Plug $E_1 $e^)) "且" (&--> $e^ $e^^)
          ", 则" (&= $e (Plug $E $e^)) ", 其中" (&= $E (par0 (Ap $E_1 $e_2))) "; 因而" (&step $e (Plug $E $e^^))
          ". 否则, " $e_1 "是一个值. 由关于" $e_2 "的归纳假设, 有三种子情形需要考虑. 若" $e_2 "是有错的, 则"
          (par0 (Ap $e_1 $e_2)) "是有错的. 若" (&= $e_2 (Plug $E_2 $e^)) "且" (&--> $e^ $e^^) ", 则"
          (&= $e (Plug $E $e^)) ", 其中" (&= $E (par0 (Ap $e_1 $E_2))) "; 因而" (&step $e (Plug $E $e^^))
          ". 否则, " $e_1 "和" $e_2 "都是值, 各种可能可以概括如下:")
    (CaseTable
     (list (Span $e_1 " \\ " $e_2) $c (Lam $x $e) $Ycomb $x)
     (list $c (Span $step " 或有错") (Span $step " 或有错") (Span $step " 或有错") $c*)
     (list (Lam $x $e) $step $step $step $c*)
     (list $Ycomb $step $step $step $c*)
     (list $x $c* $c* $c* $c*))
    (P "标有" $c* "的情形不可能出现, 因为表达式不是闭的. 标有" $step "的情形表示这一组合以"
       (&= $E $hole) "归约."))
   (P "为了把有错表达式和可类型化性联系起来, 我们证明没有有错表达式是可类型化的.")
   ((MainLemma #:id "fml-untypable")
    (B "(有错表达式不可类型化)") " 若" $e "是有错的, 则不存在" (&cm Γ $tau) "使得" (Jd Γ $e $tau) ".")
   ((proof)
    "只需证明" $e "中导致" $e "有错的子表达式是不可类型化的. 一般来说, 我们根据子表达式的形式进行情形分析, "
    "但对于函数式ML只有一种情形."
    (P "假设" (par0 (Ap $c $v)) "是有错的, 并且" (Jd Γ (Ap $c $v) $tau) ". 由" (B "app") ", "
       (Jd Γ $c (&-> $tau^ $tau)) "且" (Jd Γ $v $tau^) ". 那么由" $delta "-可类型化性条件, " (δ $c $v)
       "有定义, 但这与" (par0 (Ap $c $v)) "是有错的这一假设相矛盾."))
   (P "由于有错表达式是不可类型化的, 而我们又有类型保持, 所以性质" (Q "不会归约到有错表达式")
      "被可类型化性所蕴涵."
      " {原注: 类型保持本身并不保证类型可靠性. 考虑每个类型都是每个其他类型的子类型的 (平凡) 类型系统. "
      "类型保持成立, 因为" (Em "每个") "表达式都可以被指派每个类型. 然而, 这个系统不能防止类型错误, 因为它不拒绝任何表达式.}")
   ((Theorem #:id "fml-syntactic-soundness")
    (B "(句法可靠性)") " 若" (Jd0 $e $tau) ", 则要么" (Diverge $e) ", 要么" (&steps $e $v) "且" (Jd0 $v $tau) ".")
   ((proof)
    "由一致求值, 要么" (&steps $e $e^) "且" $e^ "是有错的, 要么" (Diverge $e) ", 要么" (&steps $e $v)
    ". 由于" (Jd0 $e $tau) ", 主体归约蕴涵" (Jd0 $v $tau) "以及" (Jd0 $e^ $tau) ". 假设" (&steps $e $e^)
    "且" $e^ "是有错的. 由于有错表达式是不可类型化的, " (Jd0 $e^ $tau) "是一个矛盾, 因此这一情形不可能出现. 因此要么"
    (Diverge $e) ", 要么" (&steps $e $v) "且" (Jd0 $v $tau) ".")
   (P "为了陈述强可靠性和弱可靠性定理, 我们必须有一个区分发散的程序和引起类型错误的程序的求值定义. 令"
      (Em "回答") " (" $a ") 为值或者特殊结果" $wrong ", 并把" $eval^ "定义为:"
      (MB (: (LblI "eval&prime;") $quad
             (&= (app $eval^ $e)
                 (Cases (list $wrong (Txt "若&nbsp;" (&steps $e $e^) "&nbsp;且&nbsp;" $e^ "&nbsp;是有错的;"))
                        (list $v (Txt "若&nbsp;" (&steps $e $v) "."))))))
      "引起类型错误的程序返回特殊的回答" $wrong ". 强可靠性和弱可靠性现在都是句法可靠性的推论.")
   ((Theorem #:id "fml-strong")
    (B "(强可靠性)") " 若" (Jd0 $e $tau) "且" (&= (app $eval^ $e) $a) ", 则" (Jd0 $a $tau) ".")
   ((Theorem #:id "fml-weak")
    (B "(弱可靠性)") " 若" (Jd0 $e $tau) ", 则" (&!= (app $eval^ $e) $wrong) ".")
   (H2. "引用与异常" #:id "sec:references-exceptions")
   (P "除了函数式机制之外, 第一级引用和异常是Standard ML及类似语言最重要的核心程序设计机制. "
      "在本章中, 我们考虑函数式ML的若干扩展. 第一节处理引用ML, 它是函数式ML带引用的扩展. "
      "它使用我们以前关于状态演算" (: $lambda_v_bold (Mtext "-S")) " " (Cites 12 14)
      ", 特别是其面向单元的变体 " (Cites 3) " 的工作. 第二节讨论异常ML, 它是函数式ML带异常的扩展. "
      "它使用我们的控制演算" (: $lambda_v_bold (Mtext "-C")) " " (Cites 13 14)
      " 的一个修改版本, 特别是其带提示符的片段 " (Cites 9) ". 最后一节介绍核心ML, 它同时包括引用和异常.")
   (H3* "引用ML" #:id "sec:reference-ml")
   (P "把" $lambda_v_bold "演算扩展为一个函数与引用的演算, 需要用一种新的表达式和若干新的值 (加下划线者) 来扩展句法:"
      (MB (Grammar
           (list (LblI "表达式") (&::= $e (&\| $v (Ap $e_1 $e_2) (Let $x $e_1 $e_2) (Under (Rho $theta $e)))))
           (list (LblI "值") (&::= $v (&\| $c $x $Ycomb (Lam $x $e) (Under $ref) (Under $deref)
                                               (Under $assign) (Under (Ap $assign $v)))))
           (list "" (&::= (Under $theta) (Under (^ (cur0 (Pr $x $v)) $*)))))))
   (P "表达式" (Rho (Pr $x_1 $v_1) $..h (Pr $x_n $v_n) $e) "在" (&cm $v_1 $..h $v_n) "和" $e "中绑定"
      (&cm $x_1 $..h $x_n) ". 在上面, " $theta "表示一个从变量到值的有限函数, 即我们把" $theta
      "当作一个序对的集合, 其第一个分量互不相同. 我们还把只相差绑定变量的一致重命名的所有" $rho "表达式视为相同.")
   (P "值" (&cm $ref $deref) "和" $assign "是ML中熟悉的运算."
      " {原注: 把" (&cm $ref $deref) "和" $assign "作为值而不是像" (par0 (Ap $ref $e)) ", "
      (par0 (Ap $deref $e)) "和" (par0 (Ap $assign $e_1 $e_2))
      "这样的特殊形式引入, 简化了若干对表达式结构进行归纳的引理的证明. 后一种方法需要重复应用情形中的大部分工作.} "
      $ref "应用于一个值会创建一个包含这个值的引用单元. " $deref
      "应用于一个单元会返回这个单元中包含的值. 二元赋值运算符" $assign
      "对它的两个操作数都求值, 其中第一个必须求值为一个单元, 并把第二个操作数的值赋给这个单元. "
      "由于所有运算都是curry化的, 赋值运算符对一个变量的应用" (Em "是") "一个值. 具体来说, 表达式"
      (par0 (Ap $assign $c)) "可以被看作对单元" $c "进行赋值的一种" (Em "能力") ". 在语义上, " $rho
      "表达式是一个" $let "表达式的缩写:"
      (MB (Tab "left"
               (list (Txt "") (Rho (Pr $x_1 $v_1) $..h (Pr $x_n $v_n) $e))
               (list $equiv (Ap $let $x_1 $be (Ap $ref $u_1) $in_))
               (list (Txt "") (: $quad $..v))
               (list (Txt "") (: $quad (Ap $let $x_n $be (Ap $ref $u_n) $in_)))
               (list (Txt "") (: $quad $quad
                                 (Ap (par0 (Lam (: $y_1 $..h $y_n (_ $y (&+ $n $1))) (_ $y (&+ $n $1))))
                                     (par0 (Ap $assign $x_1 $v_1)) $..h (par0 (Ap $assign $x_n $v_n)) $e)))))
      "其中" (&cm $u_1 $..h $u_n) "是任意的 (类型正确的) 值. 为了简化语义, 我们不这样处理它 " (Cites 14)
      ". 直觉上, 在带命令式赋值语句的程序的归约过程中, " $rho "表达式起着存储片段的作用. 引用单元表示为一个变量; "
      $rho "表达式中的序对" (Pr $x $v) "表示引用单元" $x "包含值" $v ".")
   (H4* "语义" #:id "sec:rml-semantics")
   (P "除了" $v_bold "的归约之外, 引用的归约为:"
      " {原注: 这一语义归功于Crank和Felleisen " (Cites 3) ", 它源于Felleisen和Hieb的工作 " (Cites 14)
      ". 使用重写技术处理状态的类似求值定义也出现在Mason和Talcott的工作中 " (Cites 19) ".}"
      (MB (Rules
           (list (LblI "ref") (&--> (Ap $ref $v) (Rho (Pr $x $v) $x)))
           (list (LblI "deref") (&--> (Rho $theta (Pr $x $v) (Plug $R (Ap $deref $x)))
                                      (Rho $theta (Pr $x $v) (Plug $R $v))))
           (list (LblI "assign") (&--> (Rho $theta (Pr $x $v_1) (Plug $R (Ap $assign $x $v_2)))
                                       (Rho $theta (Pr $x $v_2) (Plug $R $v_2))))
           (list (LblM $rho_merge) (&--> (Rho $theta_1 (Rho $theta_2 $e)) (Rho $theta_1 $theta_2 $e)))
           (list (LblM $rho_lift) (: (&--> (Plug $R (Rho $theta $e)) (Rho $theta (Plug $R $e)))
                                     (Side "若" (&!= $R $hole)))))))
   (P "根据变量约定, 在" (It "ref") "归约中" $x "不在" $v "中自由出现; 在" $rho_merge "中" $theta_1 "和"
      $theta_2 "的定义域不相交; 在" $rho_lift "中" $R "的自由变量与" $theta
      "的定义域不相交. 我们把这五个归约的并称为" $r_bold ". 归约概念" $r_bold "和" $v_bold " ("
      (Em "作必要的修改") "后适用于完整的句法) 构成了一个函数与引用的演算的基础. 我们把它们的并称为" $vr
      ", 并把" $vr "中的一个归约写作" $-->vr ". 扩展的归约概念产生一个归约与等式系统, 其中上下文扩展为:"
      (MB (&::= $C (&\| $hole (Ap $C $e) (Ap $e $C) (Let $x $C $e) (Let $x $e $C) (Lam $x $C)
                       (Rho $theta $C) (Rho $theta (Pr $x $C) $e))) ".")
      "这个演算满足与" $lambda_v_bold "演算相同的基本性质 " (Cites 3) ".")
   (P $r_bold "的定义依赖于一个" $R (Em "上下文") "的集合:"
      (MB (&::= $R (&\| $hole (Ap $R $e) (Ap $v $R) (Let $x $R $e))) ".")
      "在新的归约中使用" $R "上下文, 反映了在程序设计语言中引入副作用之后, 为了使语义确定所需要的额外定序限制. "
      "特别地, 对一个引用单元的创建, 解引用和更新操作必须以线性的方式排序, 这又意味着不同单元上的操作之间要有进一步的顺序. "
      $R "上下文把这一最小的求值顺序构建到那些涉及引用单元及其操作的归约之中; 遵循ML, 我们选择从左到右执行操作.")
   (P "对于" $r_bold "归约, 单元由一个出现在存储片段" $theta "的定义域中的普通变量表示. 当程序通过" $ref
      "创建一个新单元时, " (It "ref") "归约引入一个记录该单元当前值的" $rho "表达式. 解引用运算符" $deref
      "从" (Em "最近的") $rho "表达式 (相对于" $R "上下文) 中选取单元的值. 如果相应的单元被绑定在一个不是最近的"
      $rho "表达式中, 那么中间的" $rho "表达式必须先与外面的合并. 这由" $rho_lift "和" $rho_merge
      "归约来完成, 它们把一个部分存储从" $R "上下文中提升出来, 并与外面的存储合并 (根据变量约定, 单元会被适当地重命名以避免冲突). "
      "赋值在执行所有必要的提升和合并步骤之后, 替换最近的" $rho "表达式中单元的当前值, 并返回所赋的值.")
   (P "例如, 考虑如下表达式:"
      (MB (pare (Tab "left"
                     (list (par0 (Let $kx (Ap $ref (par0 (Lam $kx (Ap $k+ (Dr $kx) (Kn 2)))))
                                      (Ap $assign $kx (par0 (Lam $kx (Ap $k+ (Dr $kx) (Kn 3))))))))
                     (list (par0 (Let $kx (Ap $ref (Kn 2)) (: (par0 (Lam $kz $kx)) (par0 (Ap $assign $kx (Kn 4))))))))))
      "在这个表达式中, 两个赋值可以以任意顺序发生, 而归约系统容许两种可能. 然而, 两个赋值都必须在最外层的应用被归约之前发生. "
      "图2给出了一个可能的归约序列.")
   (let* ((f2 (par0 (Lam $kx (Ap $k+ (Dr $kx) (Kn 2)))))
          (f3 (Lam $kx (Ap $k+ (Dr $kx) (Kn 3))))
          (b2 (Pr $kx (Lam $kx (Ap $k+ (Dr $kx) (Kn 2)))))
          (b3 (Pr $kx f3))
          (y4 (Pr $ky (Kn 4))))
     (Div #:attr* '((id "fig2") (style "border-top: 1px solid; border-bottom: 1px solid; padding: 0.5em 0"))
          (MB (Tab
               #:attr* '((columnspacing "0.5em 2em"))
               "left left left"
               (list (Txt "")
                     (par0 (Ap (par0 (Let $kx (Ap $ref f2) (Ap $assign $kx (par0 f3))))
                               (par0 (Let $kx (Ap $ref (Kn 2)) (: (par0 (Lam $kz $kx)) (par0 (Ap $assign $kx (Kn 4))))))))
                     (Txt ""))
               (list $-->> (Ap (par0 (Rho b2 (Ap $assign $kx (par0 f3))))
                               (par0 (Rho (Pr $kx (Kn 2)) (: (par0 (Lam $kz $kx)) (par0 (Ap $assign $kx (Kn 4)))))))
                     (Txt "2" $c* (It "ref") ", " $rho_lift ", " (It "let")))
               (list $-->> (Ap (par0 (Rho b3 f3))
                               (par0 (Rho (Pr $kx (Kn 2)) (: (par0 (Lam $kz $kx)) (par0 (Ap $assign $kx (Kn 4)))))))
                     (It "assign"))
               (list $-->> (Ap (par0 (Rho b3 f3)) (par0 (Rho (Pr $kx (Kn 4)) $kx)))
                     (Txt (It "assign") ", " $beta_v_bold))
               (list $-->> (Rho b3 y4 (Ap (par0 f3) $ky))
                     (Txt "2" $c* $rho_lift ", " $rho_merge))
               (list $-->> (Rho b3 y4 (Ap $k+ (Dr $ky) (Kn 3)))
                     $beta_v_bold)
               (list $-->> (Rho b3 y4 (Ap $k+ (Kn 4) (Kn 3)))
                     (It "deref"))
               (list $-->> (Rho b3 y4 (Kn 7))
                     $delta)))
          (Center "图2: 归约一个带副作用的程序")))
   (P "上面的演算只约束了" (&cm (It "ref") (It "deref")) "和" (It "assign") "归约的相对顺序. 通过定义扩展的求值上下文:"
      (MB (&::= $E (&\| $hole (Ap $E $e) (Ap $v $E) (Let $x $E $e) (Rho $theta $E))))
      "我们固定了" $v_bold "中的归约以及" (&cm (It "ref") (It "deref")) "和" (It "assign")
      "可以被应用的顺序. 步进函数" $stepvr "照前定义. 要证明" $stepvr
      "是一个函数, 需要一个简单的菱形定理, 因为" $rho_lift "和" $rho_merge "归约发生的顺序是不固定的, 而且"
      $rho_lift "规则中的上下文" $R "是以非确定的方式选取的. 程序求值返回的回答不再仅仅是闭值, "
      "因为一个回答可能是一个引用单元. 回答是值或者包围着值的" $rho "表达式:"
      (MB (Grammar (list (LblI "回答") (: (&::= $a (&\| $v (Rho $theta $v))) "."))))
      "基于这些定义, 求值可以像以前一样定义:"
      (MB (: (LblM $eval_vr) $quad (&= (app $eval_vr $e) $a) (Side "当且仅当") $quad (&stepsvr $e $a) ".")))
   (H4* "定型" #:id "sec:rml-typing")
   (P "在存在多态的情况下为引用单元指派类型并不直接, 因为显然的解法是不可靠的 " (Cites 6 36 37)
      ". 为了给引用单元指派类型, 我们用一个额外的构造子扩展类型的集合:"
      (MB (&::= $tau (&\| $iota_1 $..h $iota_n $alpha (&-> $tau_1 $tau_2) (Under (Ref_ $tau)))))
      "类型" (Ref_ $tau) "是包含类型为" $tau "的值的单元的类型.")
   (P "三个运算符的显然类型由它们的语义指明:"
      (MB (Tab "left"
               (list (Jd Γ $ref (&-> $tau (Ref_ $tau))))
               (list (Jd Γ $deref (&-> (Ref_ $tau) $tau)))
               (list (Jd Γ $assign (&-> (Ref_ $tau) $tau $tau)))))
      "例如, 赋值运算符 (" $assign ") 的第一个参数必须是一个引用单元. 第二个参数必须是一个与单元的类型相匹配的值. "
      "结果与第二个参数具有相同的类型, 因为我们的赋值运算符返回所赋的值. 下面的表达式说明了为什么这种定型是不可靠的:"
      (MB (Tab "left"
               (list (Ap $let $kf $be (Ap $ref (par0 (Lam $ky $ky))) $in_))
               (list (: $quad (Ap (par0 (Lam $kz (Ap $deref $kf $true:kw))) (par0 (Ap $assign $kf (par0 (Lam $kn (Ap $k+ (Kn 1) $kn)))))))))))
   (P "如果绑定到" $kf " {译注: 原文此处写作" $kx ", 但表达式中绑定的是" $kf ", 应为笔误.} 的引用的类型被泛化为" (All $alpha (Ref_ (par0 (&-> $alpha $alpha))))
      ", 那么对于赋值, 这个引用单元可以被看作具有类型" (Ref_ (par0 (&-> $int:t $int:t)))
      ", 而对于解引用, 可以被看作具有类型" (Ref_ (par0 (&-> $bool $bool))) ", 因此这个表达式可以被定型为" $bool
      ". 但对这个表达式求值会导致类型错误:"
      (MB (Tab "left left"
               (list (Txt "") (Ap $let $kf $be (Ap $ref (par0 (Lam $ky $ky))) $in_))
               (list (Txt "") (: $quad (Ap (par0 (Lam $kz (Ap $deref $kf $true:kw))) (par0 (Ap $assign $kf (par0 (Lam $kn (Ap $k+ (Kn 1) $kn))))))))
               (list $-->> (Ap $let $kf $be (Rho (Pr $kx (Lam $ky $ky)) $kx) $in_))
               (list (Txt "") (: $quad (Ap (par0 (Lam $kz (Ap $deref $kf $true:kw))) (par0 (Ap $assign $kf (par0 (Lam $kn (Ap $k+ (Kn 1) $kn))))))))
               (list $-->> (: $rho (Pr $kx (Lam $ky $ky)) $.))
               (list (Txt "") (: $quad (Ap (par0 (Lam $kz (Ap $deref $kx $true:kw))) (par0 (Ap $assign $kx (par0 (Lam $kn (Ap $k+ (Kn 1) $kn))))))))
               (list $-->> (Rho (Pr $kx (Lam $kn (Ap $k+ (Kn 1) $kn))) (Ap $deref $kx $true:kw)))
               (list $-->> (Rho (Pr $kx (Lam $kn (Ap $k+ (Kn 1) $kn))) (Ap $k+ (Kn 1) $true:kw)))))
      "正如Tofte " (Cites 36 37) " 所指出的, 显然的定型的问题在于对存储中的值的类型中自由出现的类型变量进行泛化.")
   (P "Tofte的解法的中心思想是保证唯一可以存储的值是那些在运行时不会被多态地使用的值. 为此, 类型变量被划分为"
      (Em "命令式") "变量和" (Em "应用式") "变量: 前一类类型变量的集合称为" $ImpTypeVar "; 后一类称为" $AppTypeVar
      ". 类型也相应地分类: " (Em "命令式类型") "不能包含任何应用式类型变量. 只有命令式类型的值才能被存储. 当一个值的类型在"
      $let "表达式中被泛化时, 那些可能出现在存储中的值的类型中的类型变量被要求是命令式的, 并且不被泛化.")
   (P "泛化的概念需要适当的改造. 我们仍然有:"
      (MB (: (LblM $succ) $quad
             (&succ (All $alpha_1..n $tau^) $tau) (Side "若") $quad
             (&= (: $S $tau^) $tau) (Side "且") $quad (&= (Dom $S) $set_alpha)
             (Side "对某个" $S) ","))
      "但代换" $S "被要求把命令式类型变量映射到命令式类型. 因而, 如果" $ualpha "是一个命令式类型变量, 我们有:"
      (MB (Tab "right right center left"
               (list (Txt "") (All $ualpha (&-> $ualpha $ualpha)) $succ (&-> $int:t $int:t))
               (list (Txt "且") (All $ualpha (&-> $ualpha $ualpha)) $succ (&-> $ualpha $ualpha))
               (list (Txt "但不是") (All $ualpha (&-> $ualpha $ualpha)) $succ (&-> $alpha $alpha))))
      "因为" $alpha "可能是应用式的 (元变量" $alpha "仍然表示" (Em "任何") "类型变量" -- "命令式的或应用式的).")
   (P "和所有其他为引用指派类型的技术一样, Tofte的系统需要修改" $let "表达式的定型规则. " $let
      "规则根据声明的右手边是否是一个值被拆分为两条规则. 图3给出了新的规则. 第二条规则不对命令式类型变量进行泛化, "
      "因而不会泛化存储中的值的类型. 然而, 如果一个" $let "表达式所绑定的表达式" (Em "是")
      "一个值, 就像第一条规则那样, 那么它的求值不能创建新的单元, 所以对其类型中的命令式类型变量进行泛化不会泛化存储中的值的类型. "
      "Tofte使用术语" (Em "扩张的") "和" (Em "非扩张的") "来表示把表达式分为可能创建新引用的表达式和肯定不创建新引用的表达式的这种句法分类. "
      "和Tofte一样, 我们只把值分类为非扩张的, 但通过把更多的表达式分类为非扩张的, 可以得到更强的类型系统 "
      (Cites 36 37) ".")
   (Div #:attr* '((id "fig3") (style "border-top: 1px solid; border-bottom: 1px solid; padding: 0.5em 0"))
        (MB (Rules
             (list (Lbl* "let" "v") (&rule (Jd Γ $v $tau_1) (Jd (Upd Γ $x (Close $tau_1 Γ)) $e $tau_2)
                                           (Jd Γ (Let $x $v $e) $tau_2)))
             (list (Lbl* "let" "e") (&rule (Jd Γ $e_1 $tau_1) (Jd (Upd Γ $x (AppClose $tau_1 Γ)) $e_2 $tau_2)
                                           (&notin $e_1 $Values)
                                           (Jd Γ (Let $x $e_1 $e_2) $tau_2)))))
        (MB (Tab "right left"
                 (list (&= (Close $tau Γ) (All $alpha_1..n $tau))
                       (: (Side "其中") $quad (&= $set_alpha (&setminus (FTV $tau) (FTV Γ)))))
                 (list (&= (AppClose $tau Γ) (All $alpha_1..n $tau))
                       (: (Side "其中") $quad (&= $set_alpha (&cap (par0 (&setminus (FTV $tau) (FTV Γ))) $AppTypeVar)) "."))))
        (Center "图3: 修改后的" $let "表达式定型规则"))
   (Div #:attr* '((id "fig4") (style "border-top: 1px solid; border-bottom: 1px solid; padding: 0.5em 0"))
        (MB (Rules
             (list (Lbl "ref") (: (Jd Γ $ref (&-> $tau (Ref_ $tau))) (Side "若" $tau "是命令式的")))
             (list (Lbl "deref") (Jd Γ $deref (&-> (Ref_ $tau) $tau)))
             (list (Lbl "assign") (Jd Γ $assign (par0 (&-> (Ref_ $tau) $tau $tau))))
             (list (Lbl "rho") (&rule (Tab "left"
                                           (list (Jd $Gref $e $tau))
                                           (list (: (Jd $Gref $v_i $tau_i) (Side $tau_i "是命令式的") $quad $1<=i<=n)))
                                      (Jd Γ (Rho (Pr $x_1 $v_1) $..h (Pr $x_n $v_n) $e) $tau)))))
        (Center "图4: 引用的附加定型规则"))
   (P "图4给出了引用单元的四条附加定型规则. " $ref "和" $rho "表达式的定型规则保证放入存储中的任何值都具有命令式类型. "
      $deref "和" $assign "的定型规则不需要显式地加以约束, 因为它们的使用已经隐式地受到存储中已有的值的类型的约束.")
   (P "除了函数式ML对常量的定型施加的限制之外, 我们还要求不存在引用类型 (" (Ref_ $tau)
      ") 的常量. 这保证了所有引用类型的值事实上都是引用单元, 并且可以被赋值或解引用. 这一限制在"
      (Ref "rml-untypable") "的证明中用到.")
   (P "新系统给函数式ML表达式指派的类型与旧系统相同. 令" (Mover $rhd (Mi "f"))
      "表示在旧的函数式系统中可证, " (Mover $rhd (Mi "r")) "表示在带引用的系统中可证.")
   ((Proposition #:id "rml-conservative")
    "若" $e "是函数式ML中的一个表达式, 并且" Γ "和" $tau "是纯应用式的, 则" (Jdf Γ $e $tau)
    "当且仅当" (Jdr Γ $e $tau) ".")
   (P "由于函数式ML表达式不包含" $ref "或" $rho "表达式, 为一个表达式定型时不需要选取命令式类型变量, 并且对于应用式类型, "
      $Close "和" $AppClose "产生相同的类型模式.")
   (H4* "引用的类型可靠性" #:id "sec:rml-soundness")
   (P "为了证明扩展语言的类型保持, 我们必须证明扩展到新句法上的归约概念" $v_bold "保持类型, 并且" $r_bold
      "的归约保持类型. 证明扩展的" $v_bold "保持类型, 相当于为扩展系统重新证明" (Ref "sec:fml-soundness")
      "中用到的各个引理. 一般来说, 我们把引理4." (I "n") "的扩展称为引理4." (I "n") $sup+ ". 证明" $r_bold
      "保持类型需要为主体归约的证明中的每个归约添加一个情形. 涉及" $R "上下文的情形使用如下事实:"
      (Stmt "若&nbsp;" (Jd Γ (Plug $R $e) $tau) ", 则&nbsp;" (Jd Γ $e $tau^) ".")
      "类型环境" Γ "在前件和后件中是相同的, 因为" $R "上下文不绑定变量.")
   ((MainLemma #:id "rml-subject-reduction")
    (B "(" $vr "的主体归约)") " 若" (Jdr Γ $e_1 $tau) "且" (&-->vr $e_1 $e_2) ", 则" (Jdr Γ $e_2 $tau) ".")
   ((proof)
    $v_bold "的归约的情形与以前相同, 使用经过适当扩展的替换引理以及经过类似扩展的引理4.1."
    (Case (&--> (Ap $ref $v) (Rho (Pr $x $v) $x)) ". 由" (Jd Γ (Ap $ref $v) $tau) ", 其中"
          (&= $tau (Ref_ $tau^)) "且" $tau^ "是命令式的, 由" (B "ref") "和" (B "app") "得" (Jd Γ $v $tau^)
          ", 由引理4.1" $sup+ "得" (Jd (Upd Γ $x (Ref_ $tau^)) $v $tau^) ". 由于由" (B "var") "有"
          (Jd (Upd Γ $x (Ref_ $tau^)) $x (Ref_ $tau^)) ", 由" (B "rho") "得" (Jd Γ (Rho (Pr $x $v) $x) (Ref_ $tau^)) ".")
    (P "为了满足对" $rho "表达式定型的命令式限制, " $ref "应用必须产生命令式类型的值, 这由" (B "ref") "保证.")
    (Case (&--> (Rho $theta (Pr $x $v) (Plug $R (Ap $deref $x))) (Rho $theta (Pr $x $v) (Plug $R $v)))
          ". 由" (B "rho") ", 从" (Jd Γ (Rho $theta (Pr $x $v) (Plug $R (Ap $deref $x))) $tau)
          (MB (Steps (R "(12)" (Jd $Γ^ $v $tau^) "")))
          "其中" $tau^ "是命令式的, 并且" (&= (app $Γ^ $x) (Ref_ $tau^)) ". 因而" (Jd $Γ^ $x (Ref_ $tau^))
          ", 因此由" (B "deref") "和" (B "app") "得" (Jd $Γ^ (Ap $deref $x) $tau^) ". 由 (12) 及替换"
          $sup+ "引理, 我们有" (Jd Γ (Rho $theta (Pr $x $v) (Plug $R $v)) $tau) ".")
    (Case (&--> (Rho $theta (Pr $x $v_1) (Plug $R (Ap $assign $x $v_2))) (Rho $theta (Pr $x $v_2) (Plug $R $v_2)))
          ". 由" (B "rho") ", 从" (Jd Γ (Rho $theta (Pr $x $v_1) (Plug $R (Ap $assign $x $v_2))) $tau)
          (MB (Steps (R "(13)" (Jd $Γ^ $v_1 $tau^) "")))
          "其中" $tau^ "是命令式的, 并且" (&= (app $Γ^ $x) (Ref_ $tau^)) ". 因而" (Jd $Γ^ $x (Ref_ $tau^))
          ", 并且由" (B "assign") "和" (B "app")
          (MB (Steps (R "" (Jd $Γ^ (Ap $assign $x) (&-> $tau^ $tau^)) "")
                     (R "" (: (Jd $Γ^ (Ap $assign $x $v_2) $tau^) (Side "且") $quad (Jd $Γ^ $v_2 $tau^)) "由app.")))
          "由 (13) 并两次使用替换" $sup+ "引理, 我们有" (Jd Γ (Rho $theta (Pr $x $v_2) (Plug $R $v_2)) $tau) ".")
    (Case (&--> (Rho $theta_1 (Rho $theta_2 $e)) (Rho $theta_1 $theta_2 $e)) ". 由" (B "rho") ", 从"
          (Jd Γ (Rho $theta_1 (Rho $theta_2 $e)) $tau)
          (MB (Steps (R "(14)" (: (Jd $Γ^ (Rho $theta_2 $e) $tau) (Side "且") $quad (Jd $Γ^ $v_i $tau_i)) "")))
          "其中" (&= $theta_1 (: (Pr $x_1 $v_1) $..h (Pr $x_n $v_n))) ", "
          (&= $Γ^ (: (Upd Γ $x_1 (Ref_ $tau_1)) $..h (bra0 (&\|-> $x_n (Ref_ $tau_n))))) ", 并且" $1<=i<=n
          ". 再由" (B "rho")
          (MB (Steps (R "(15)" (: (Jd $Γ^^ $e $tau) (Side "且") $quad (Jd $Γ^^ $v^_j $tau^_j)) "")))
          "其中" (&= $theta_2 (: (Pr $x^_1 $v^_1) $..h (Pr $x^_m $v^_m))) ", "
          (&= $Γ^^ (: (Upd $Γ^ $x^_1 (Ref_ $tau^_1)) $..h (bra0 (&\|-> $x^_m (Ref_ $tau^_m))))) ", 并且"
          (&<= $1 $j $m) ". 由于 (根据变量约定) " (&= (&cap (Dom $theta_1) (Dom $theta_2)) $empty) ","
          (MB (Steps (R "" (: (Jd $Γ^^ $v_i $tau_i) (Side "对于") $quad $1<=i<=n) "由(14),")
                     (R "" (Jd Γ (Rho $theta_1 $theta_2 $e) $tau) "由rho及(15)."))))
    (Case (&--> (Plug $R $th) (Rho $theta (Plug $R $e))) ". 我们有" (Jd Γ (Plug $R $th) $tau)
          ", 并对" $R "的结构进行归纳以证明" (Jd Γ (Rho $theta (Plug $R $e)) $tau) ".")
    (Div #:attr* '((style "margin-left: 2em"))
         (Case (&= $R $hole) ". 那么" (&= (Plug $R $th) (Rho $theta (Plug $R $e))) ".")
         (Case (&= $R (par0 (Ap $R^ $e^))) ". 那么" (Jd Γ (par0 (Ap (Plug $R^ $th) $e^)) $tau) ", 并且由" (B "app")
               (MB (Steps (R "(16)" (Jd Γ (Plug $R^ $th) (&-> $tau^ $tau)) "")
                          (R "(17)" (: (Txt "且&nbsp;") (Jd Γ $e^ $tau^) ".") "")))
               "那么由归纳假设及 (16) 得" (Jd Γ (Rho $theta (Plug $R^ $e)) (&-> $tau^ $tau)) ", 并且由" (B "rho")
               (MB (Steps (R "(18)" (Jd $Gi $v_i $tau_i) "")
                          (R "(19)" (: (Txt "且&nbsp;") (Jd $Gi (Plug $R^ $e) (&-> $tau^ $tau))) "")))
               "其中" (&= $theta (: (Pr $x_1 $v_1) $..h (Pr $x_n $v_n))) "且" $1<=i<=n ". 由于"
               (&notin (&cm $x_1 $..h $x_n) (FV $e^)) ","
               (MB (Steps (R "" (Jd $Gi $e^ $tau^) (Txt "由引理4.1" $sup+ "及(17),"))
                          (R "" (Jd $Gi (Ap (Plug $R^ $e) $e^) $tau) "由app及(19),")
                          (R "" (Jd Γ (Rho $theta (Ap (Plug $R^ $e) $e^)) $tau) "由rho及(18)."))))
         (Case (&= $R (par0 (Ap $v $R^))) ". 与前一情形类似.")
         (Case (&= $R (Let $x $R^ $e^)) ". 那么" (Jd Γ (Let $x (Plug $R^ $th) $e^) $tau) ", 并且由"
               (Lbl* "let" "e")
               (MB (Steps (R "(20)" (Jd Γ (Plug $R^ $th) $tau^) "")
                          (R "(21)" (: (Txt "且&nbsp;") (Jd (Upd Γ $x (AppClose $tau^ Γ)) $e^ $tau) ".") "")))
               "那么由归纳假设及 (20) 得" (Jd Γ (Rho $theta (Plug $R^ $e)) $tau^) ", 并且由" (B "rho")
               (MB (Steps (R "(22)" (Jd $Gi $v_i $tau_i) "")
                          (R "(23)" (: (Txt "且&nbsp;") (Jd $Gi (Plug $R^ $e) $tau^)) "")))
               "其中" (&= $theta (: (Pr $x_1 $v_1) $..h (Pr $x_n $v_n))) ", 并且对于" $1<=i<=n "每个" $tau_i
               "都是命令式的. 由于" (&notin (&cm $x_1 $..h $x_n) (FV $e^)) ","
               (MB (Steps (R "" (Jd (Upd (Upd Γ $x (AppClose $tau^ Γ)) $x_i (Ref_ $tau_i)) $e^ $tau) (Txt "由引理4.1" $sup+ "及(21)"))
                          (R "" (Ie (: (Jd (Upd $Gi $x (AppClose $tau^ Γ)) $e^ $tau) ".")) "")))
               (P (Em "但每个" $tau_i "都是命令式的, 这是由于对" $rho "表达式定型的限制, 因此")
                  (MB (&= (AppClose $tau^ Γ) (AppClose $tau^ $Gi)) "."))
               (P "如果" (Plug $R^ $e) "是扩张的, 那么"
                  (MB (Steps (R "" (Jd (Upd $Gi $x (AppClose $tau^ $Gi)) $e^ $tau) "")
                             (R "" (Jd $Gi (Let $x (Plug $R^ $e) $e^) $tau) (Txt "由" (Lbl* "let" "e") "及(23)"))
                             (R "" (Jd Γ (Rho $theta (Let $x (Plug $R^ $e) $e^)) $tau) "由rho及(22).")))
                  "否则, " (Plug $R^ $e) "是非扩张的, 并且"
                  (MB (Steps (R "" (Jd (Upd $Gi $x (Close $tau^ $Gi)) $e^ $tau) "")
                             (R "" (Jd $Gi (Let $x (Plug $R^ $e) $e^) $tau) (Txt "由" (Lbl* "let" "v") "及(23)"))
                             (R "" (Jd Γ (Rho $theta (Let $x (Plug $R^ $e) $e^)) $tau) "由rho及(22).")))))
         (P "因而由归纳, " (Jd Γ (Rho $theta (Plug $R $e)) $tau) ".")))
   (P "还需要扩展各个引理的证明. 唯一不直接的是代换引理. 和泛化的定义中一样, 下面的证明中的代换" $S
      "被要求把命令式类型变量映射到命令式类型.")
   ((Lemma #:id "rml-substitution")
    (B "(代换)") " 若" (Jdr $Gx $e $tau^) "且" (&notin $x (Dom Γ)) "且" (Jdr Γ $v $tau) "且"
    (&= (&cap $set_alpha (FTV Γ)) $empty) ", 则" (Jdr Γ (Subst $e $x $v) $tau^) ".")
   ((proof)
    "函数式ML的证明中的情形不变, 只是" $let "表达式的情形只在被绑定的表达式是值时适用. "
    "对于扩张的" $let "表达式有一个新情形, 对于附加的句法也有新情形."
    (Case (&= $e (&cm $ref $deref)) "或" $assign ". 在每种情形中, 对于任何" $Γ^ "都有" (Jd $Γ^ $e $tau^)
          ", 因此" (Jd Γ $e $tau^) ". 而且在每种情形中, " (&= (Subst $e $x $v) $e) ", 所以" (Jd Γ (Subst $e $x $v) $tau^) ".")
    (Case (&= $e (Rho $theta $e_1)) ". 由" (B "rho") ", 从" (Jd $Gx (Rho $theta $e_1) $tau^)
          (MB (Tab "left"
                   (list (Jd (RefEnv $Gx $x_i $tau_i) $v_i $tau_i))
                   (list (: (Txt "且&nbsp;") (Jd (RefEnv $Gx $x_i $tau_i) $e_1 $tau^)))))
          "其中" (&= $theta (: (Pr $x_1 $v_1) $..h (Pr $x_m $v_m))) ", " (&cm $x_1 $..h $x_m $x)
          "互不相同, 并且对于" (&<= $1 $i $m) "每个" $tau_i "都是命令式的. 选取一个代换"
          (&: $S (&-> $set_alpha (cur0 (&cm $alpha^_1 $..h $alpha^_n)))) ", 使得" (&cm $alpha^_1 $..h $alpha^_n)
          "是互不相同的类型变量, " (&= (: $S $alpha_i) $alpha^_i) ", 并且"
          (&= (&cap (cur0 (&cm $alpha^_1 $..h $alpha^_n))
                    (par0 (&union $set_alpha (FTV Γ) (FTV $tau^) (: (_ $Union $i) (FTV $tau_i)))))
              $empty)
          ". 那么由引理4.5" $sup+
          (MB (Tab "left"
                   (list (Jd (app $S (RefEnv $Gx $x_i $tau_i)) $v_i (: $S $tau_i)))
                   (list (Ie (Jd (RefEnv $Gx $x_i (: $S $tau_i)) $v_i (: $S $tau_i))))
                   (list (Ie (: (Jd (Upd (RefEnv Γ $x_i (: $S $tau_i)) $x $alls) $v_i (: $S $tau_i)) ".")))))
          "同样由引理4.5" $sup+ ","
          (MB (Tab "left"
                   (list (Jd (app $S (RefEnv $Gx $x_i $tau_i)) $e_1 (: $S $tau^)))
                   (list (Ie (Jd (RefEnv $Gx $x_i (: $S $tau_i)) $e_1 (: $S $tau^))))
                   (list (Ie (: (Jd (Upd (RefEnv Γ $x_i (: $S $tau_i)) $x $alls) $e_1 (: $S $tau^)) ".")))))
          "对每一个应用归纳假设,"
          (MB (Tab "left"
                   (list (Jd (RefEnv Γ $x_i (: $S $tau_i)) (Subst $v_i $x $v) (: $S $tau_i)))
                   (list (: (Txt "且&nbsp;") (Jd (RefEnv Γ $x_i (: $S $tau_i)) (Subst $e_1 $x $v) (: $S $tau^)) "."))))
          "由于" $S "是双射, " $S^-1 "存在; 因此"
          (MB (Tab "left"
                   (list (Jd $Gi (Subst $v_i $x $v) $tau_i))
                   (list (: (Txt "且&nbsp;") (Jd $Gi (Subst $e_1 $x $v) $tau^) "."))))
          "那么由" (B "rho") "得" (Jd Γ (: $rho (Subst $theta $x $v) $. (Subst $e_1 $x $v)) $tau^) ", 因而"
          (Jd Γ (Subst (par0 (Rho $theta $e_1)) $x $v) $tau^) ".")
    (let* ((AC (lambda (t) (AppClose t $Gx)))
           (G24 (Upd $Gx $x^ (AC $tau_1))))
      (Case (&= $e (Let $x^ $e_1 $e_2)) ", 其中" (&notin $e_1 $Values) ". 由" (Lbl* "let" "e") "的第一个前提"
            (MB (Steps (R "" (Jd $Gx $e_1 $tau_1) "")
                       (R "(24)" (Jd Γ (Subst $e_1 $x $v) $tau_1) "由归纳假设.")))
            "由" (Lbl* "let" "e") "的第二个前提"
            (MB (Tab "left"
                     (list (Jd G24 $e_2 $tau^))
                     (list (Ie (: (Jd (Upd (Upd Γ $x^ (AC $tau_1)) $x $alls) $e_2 $tau^) ".")))))
            "选取一个代换"
            (&: $S (&-> (&cap $set_alpha $ImpTypeVar) (cur0 (&cm $alpha^_1 $..h $alpha^_m))))
            ", 使得" (&cm $alpha^_1 $..h $alpha^_m) "是互不相同的命令式类型变量, " $S "是双射, 并且"
            (&= (&cap (cur0 (&cm $alpha^_1 $..h $alpha^_m)) (par0 (&union (FTV Γ) (FTV $tau) $set_alpha))) $empty)
            ". 那么由引理4.5" $sup+
            (MB (Steps (R "" (Jd (app $S (Upd (Upd Γ $x^ (AC $tau_1)) $x $alls)) $e_2 (: $S $tau^)) "")
                       (R "" (Ie (Jd (Upd (Upd Γ $x^ (: $S (AC $tau_1))) $x $alls) $e_2 (: $S $tau^))) "")
                       (R "(25)" (Ie (Jd (Upd (Upd Γ $x^ (AC (: $S $tau_1))) $x $alls) $e_2 (: $S $tau^))) "")))
            "因为" $S "的定义域只包含命令式类型变量. 由" (Jd Γ $v $tau) ", 由于" $x^ "不在" $v "中自由出现,"
            (MB (Steps (R "(26)" (: (Jd (Upd Γ $x^ (AC (: $S $tau_1))) $v $tau) ".") "")))
            "现在,"
            (MB (Chain
                 (list "" (&cap $set_alpha (FTV (Upd Γ $x^ (AC (: $S $tau_1))))))
                 (list $sube (&cap $set_alpha (par0 (&union (FTV Γ) (FTV (AC (: $S $tau_1)))))))
                 (list $= (&cap $set_alpha (FTV (AC (: $S $tau_1)))))
                 (list $= (&cap $set_alpha (FTV (All (: $alpha^^_1 $..h $alpha^^_m) (: $S $tau_1)))))
                 (list $= (&cap $set_alpha (par0 (&setminus (FTV (: $S $tau_1)) (cur0 (&cm $alpha^^_1 $..h $alpha^^_m))))))
                 (list $= $empty)))
            "其中" (&= (cur0 (&cm $alpha^^_1 $..h $alpha^^_m))
                       (&cap (par0 (&setminus (FTV (: $S $tau_1)) (FTV $Gx))) $AppTypeVar))
            ". 由归纳假设及 (25) 和 (26), 可得"
            (MB (: (Jd (Upd Γ $x^ (AC (: $S $tau_1))) (Subst $e_2 $x $v) (: $S $tau^)) "."))
            "由于" $S "是双射, " $S^-1 "存在, 所以由引理4.5" $sup+
            (MB (Tab "left"
                     (list (Jd (app $S^-1 (Upd Γ $x^ (AC (: $S $tau_1)))) (Subst $e_2 $x $v) (app $S^-1 (: $S $tau^))))
                     (list (Ie (: (Jd (Upd Γ $x^ (AC $tau_1)) (Subst $e_2 $x $v) $tau^) ".")))))
            "那么由引理4.6" $sup+
            (MB (Jd (Upd Γ $x^ (AppClose $tau_1 Γ)) (Subst $e_2 $x $v) $tau^))
            "并且由" (Lbl* "let" "e") "及 (24)"
            (MB (Tab "left"
                     (list (Jd Γ (Let $x^ (Subst $e_1 $x $v) (Subst $e_2 $x $v)) $tau^))
                     (list (Ie (: (Jd Γ (Subst (par0 (Let $x^ $e_1 $e_2)) $x $v) $tau^) ".")))))
            "{译注: 原文最后两行把被绑定的变量" $x^ "写成了" $x ", 应为笔误.}")))
   (P "引用ML中的表达式的求值可能由于若干新的原因而卡住. 扩充后的有错表达式定义反映了这一事实.")
   ((Definition #:id "rml-faulty")
    (B "(有错表达式)") " 引用ML的" (Em "有错") "表达式是包含如下形式的子表达式的表达式:"
    (MB (Tab "left"
             (list (Txt (par0 (Ap $c $v)) ", 其中&nbsp;" (δ $c $v) "&nbsp;无定义;"))
             (list (Txt (par0 (Ap $deref $v)) ", 其中&nbsp;" (&notin $v $Var) ";"))
             (list (Txt (par0 (Ap $assign $v)) ", 其中&nbsp;" (&notin $v $Var) "; 或"))
             (list (: (Rho $theta (Pr $x $v_2) (Plug $C (Ap $x $v_1))) "."))))
    )
   (P "和以前一样, 我们有一个一致求值引理, 它断言程序要么产生一个回答, 要么发散, 要么归约到一个有错表达式.")
   ((Lemma #:id "rml-uniform")
    (B "(一致求值)") " 对于闭的" $e ", 如果不存在" $e^ "使得" (&stepsvr $e $e^) "且" $e^ "是有错的, 那么要么"
    (Diverge $e) ", 要么" (&stepsvr $e $a) ".")
   ((proof)
    "证明对归约序列的长度进行归纳, 与函数式ML的证明类似.")
   (P "扩充后的定义中的所有表达式都是不可类型化的.")
   ((MainLemma #:id "rml-untypable")
    (B "(有错表达式不可类型化)") " 若" $e "是有错的, 则不存在" Γ "和" $tau "使得" (Jdr Γ $e $tau) ".")
   ((proof)
    "同样, 只需证明" $e "中导致" $e "有错的子表达式是不可类型化的. 我们根据子表达式的形式进行情形分析, "
    "在每种情形中假设该表达式可以被定型, 并推出矛盾."
    (Case (par0 (Ap $c $v)) ", 其中" (δ $c $v) "无定义. 同函数式ML.")
    (Case (par0 (Ap $deref $v)) ", 其中" (&notin $v $Var) ". 假设" (Jd Γ (Ap $deref $v) $tau) ". 那么由"
          (B "app") "和" (B "deref") "得" (Jd Γ $v (Ref_ $tau)) ", 这意味着" $v "是一个变量 (因为没有其他的值可以具有类型"
          (Ref_ $tau) "), 与假设矛盾.")
    (Case (par0 (Ap $assign $v)) ", 其中" (&notin $v $Var) ". 假设" (Jd Γ (Ap $assign $v) $tau) ". 那么由"
          (B "app") "和" (B "assign") "得" (Jd Γ $v (Ref_ $tau^)) ", 其中" (&= $tau (&-> $tau^ $tau^))
          ", 这意味着" $v "是一个变量, 与假设矛盾.")
    (Case (Rho $theta (Pr $x $v^) (Plug $C (Ap $x $v))) ". 假设" (Jd Γ (Rho $theta (Pr $x $v^) (Plug $C (Ap $x $v))) $tau)
          ". 那么由" (B "rho") "得" (Jd $Γ^ (Plug $C (Ap $x $v)) $tau) ", 其中" (&= (app $Γ^ $x) (Ref_ $tau^))
          ". 由于" (Jd $Γ^^ (Ap $x $v) $tau_2) ", 其中" (&= (app $Γ^ $x) (app $Γ^^ $x)) ", 由" (B "app") "得"
          (Jd $Γ^^ $x (&-> $tau_1 $tau_2)) ", 因此" (&succ (app $Γ^^ $x) (&-> $tau_1 $tau_2)) ". 这与"
          (&= (app $Γ^^ $x) (Ref_ $tau^)) "矛盾."))
   (P "类型可靠性现在像以前一样可以推出.")
   ((Theorem #:id "rml-soundness")
    (B "(引用ML的句法可靠性)") " 若" (: (Mover $rhd (Mi "r")) $e $: $tau) ", 则要么" (Diverge $e) ", 要么"
    (&stepsvr $e $a) "且" (: (Mover $rhd (Mi "r")) $a $: $tau) ".")
   ((proof)
    "与" (Ref "fml-syntactic-soundness") "完全相同, 使用适当扩展的引理.")
   (H3* "异常ML" #:id "sec:exception-ml")
   (P "由于" $delta "-可类型化性, 常量函数必须在其输入类型的" (Em "所有") "值上都有定义. "
      "这就排除了像整数除法或实数除法这样的常量, 它们在类型正确的输入值中除了少数可识别的值之外都有定义. "
      "Standard ML通过引入异常来解决这个问题.")
   (P "我们的异常扩展提供带参数的命名异常, 一种引发异常的手段, 以及一种处理异常的手段. 因而我们的扩展包括三种新的短语:"
      (MB (split4 (: (Exn (: $x_1 $..h $x_n) $e) ",") (: (Raise $e_1 $e_2) ",") (: (Handle $e_3 $e_1 $e_2) ".")))
      "第一种短语把" (&cm $x_1 $..h $x_n) "声明为在" $e "中词法绑定的异常名. 第二种短语要求" $e_1
      "求值为一个异常名, 并以" $e_2 "的值为参数引发这个异常. 参数随着异常一起传播, 并在处理异常的地方被使用. "
      "第三种短语" (Em "首先") "对它的子表达式" $e_1 "和" $e_2 "求值, 并把" $e_2 "的值安装为在" $e_3
      "的求值期间引发的" $e_1 "异常的异常处理器. 子表达式" $e_1 "必须求值为一个异常名, 而" $e_2
      "必须求值为一个接受" $e_1 "异常的参数的函数. 当一个异常被引发时, 控制转移到这种异常的" (Em "动态上")
      "最近的处理器. 处理器函数被应用于异常参数, 应用的结果作为" $handle "短语的结果返回. "
      "如果被引发的异常没有活跃的处理器, 求值以一个" (Q "未处理的异常") "回答终止.")
   (P "为了用异常扩展函数式ML, 我们向句法中添加若干新的短语:"
      (MB (Grammar
           (list (LblI "表达式") (&::= $e (&\| $v (Ap $e_1 $e_2) (Let $x $e_1 $e_2) (Under (Exn $chi $e)))))
           (list (LblI "值") (&::= $v (&\| $c $x $Ycomb (Lam $x $e) (Under $raise) (Under (Handle $e))
                                               (Under (Raise $v)) (Under (Handle $e $v)))))
           (list "" (&::= (Under $chi) (Under (^ $x $*)))))))
   (P "在表达式" (Exn $chi $e) "中, " $chi "中的变量在" $e "中被绑定. 我们把" $chi "当作变量的集合, 并把这些变量称为"
      (Em "异常名") ". 由于" $raise "是一个curry化的二元运算符, " $raise
      "对一个值的应用是一个值, 并被包括在值的句法类中 (就像引用ML中的" $assign "). 同样地, 表达式"
      (Handle $e) "是一个值, 它通过普通的应用接收一个异常名和一个处理器函数. 因此" (Handle $e)
      "对一个值的应用也是一个值.")
   (H4* "语义" #:id "sec:xml-semantics")
   (P "引发和处理异常需要若干新的归约:"
      (MB (Rules
           (list (LblI "raise") (: (&--> (Plug $U (Raise $x $v)) (Raise $x $v)) (Side "若" (&!= $U $hole))))
           (list (LblI "handle") (&--> (Handle (par0 (Raise $x $v_1)) $x $v_2) (Ap $v_2 $v_1)))
           (list (LblI "reraise")
                 (: (&--> (Tab "left"
                               (list (Ap $exception (: $chi $x_1 $x_2) $in_))
                               (list (: $quad (Plug $X (Handle (par0 (Raise $x_1 $v_1)) $x_2 $v_2)))))
                          (Tab "left"
                               (list (Ap $exception (: $chi $x_1 $x_2) $in_))
                               (list (: $quad (Plug $X (Raise $x_1 $v_1))))))
                    (Side) (&!= $x_1 $x_2)))
           (list (LblI "unhandle") (&--> (Handle $v_1 $x $v_2) $v_1))))
      "这些新的归约概念同样依赖于 (两种不同的) 上下文, 以便在引发和处理异常时强制应用采用特定的求值顺序:"
      (MB (Grammar
           (list (LblI "引发") (&::= $U (&\| $hole (Ap $U $e) (Ap $v $U) (Let $x $U $e))))
           (list (LblI "处理") (: (&::= $X (&\| $hole (Ap $X $e) (Ap $v $X) (Let $x $X $e) (Handle $X $x $v))) ".")))))
   (P "当一个异常被引发时, " (It "raise") "归约把异常向外传播, 消除待定的计算. 由于" $U "上下文不包括短语"
      (Handle $U $x $v) ", " (It "raise") "归约只把异常传播到最近的异常处理器. 如果最近的处理器与被引发的异常相匹配, "
      (It "handle") "归约就把处理器函数应用于异常参数. 如果处理器与异常不匹配, " (It "reraise")
      "归约就丢弃这个处理器, 而异常可以继续由" (It "raise") "归约传播. 如果一个受处理器保护的表达式求值为一个值而没有引发异常, "
      (It "unhandle") "归约就丢弃这个处理器.")
   (P $exception "表达式需要两个额外的归约, 与" $rho "表达式的归约相似:"
      " {原注: 由于我们对" $exn_merge "使用了变量约定, 我们的异常和Standard ML中的一样是" (Em "生成性的")
      " " (Cites 22 23) ".}"
      (MB (Rules
           (list (LblIs "exn" "merge") (&--> (Exn $chi_1 (Exn $chi_2 $e)) (Exn (: $chi_1 $chi_2) $e)))
           (list (LblIs "exn" "lift") (: (&--> (Plug $X (Exn $chi $e)) (Exn $chi (Plug $X $e)))
                                         (Side "若" (&!= $X $hole)))))))
   (P "事实上, 唯一的区别在于" $exception "表达式不把任何值绑定到它的变量上. " $exception "表达式的目的是在"
      (It "reraise") "归约中区分不同的异常, 以使求值是确定的. 如果" $x_1 "和" $x_2 "不同, 但只是被" $lambda "绑定或"
      $let "绑定, 那么后续的归约可能把它们代换为同一个被" $exception "绑定的变量, 从而使" (It "raise")
      "归约可以应用. 例如:"
      (MB (Tab "left left"
               (list (Txt "") (Exn $kx (Ap (par0 (Lam $ky (: $lambda $kz $. (Handle (par0 (Raise $ky $v_1)) $kz $v_2)))) $kx $kx)))
               (list $-->> (Exn $kx (Handle (par0 (Raise $kx $v_1)) $kx $v_2)))
               (list $-->> (: (Exn $kx (Ap $v_2 $v_1)) ".")))))
   (P "坚持要求" (It "reraise") "中的" $x_1 "和" $x_2 "是被" $exception "绑定的, 保证了它们指代不同的异常. 归约"
      (It "handle") "不要求它的变量是被" $exception "绑定的, 因为代换必然会把" (It "handle") "可约式中" $x
      "的两个实例替换为同一个异常名.")
   (P "我们用" $x_bold "指代上面引入的六个异常归约. 取" $v_bold " (扩展到完整的句法) 和" $x_bold "的并, 得到"
      $vx ", 即异常ML的归约概念. 把求值上下文扩展为:"
      (MB (&::= $E (&\| $hole (Ap $E $e) (Ap $v $E) (Let $x $E $e) (Exn $chi $E) (Handle $E $x $v))))
      "就可以沿着与以前相同的思路定义步进函数" $stepvx ". " $eval_vx "的回答为:"
      (MB (Grammar (list (LblI "回答") (: (&::= $a (&\| $v (Exn $chi $v) (Exn (: $chi $x) (Raise $x $v)))) ".")))))
   (P "第三种形式的回答是" (Em "未处理的异常") ": 由于处理器是动态绑定的, 在没有为一个异常安装处理器的时候引发这个异常是可能的. 求值定义为:"
      (MB (: (LblM $eval_vx) $quad (&= (app $eval_vx $e) $a) (Side "当且仅当") $quad (&stepsvx $e $a) ".")))
   (P "我们现在可以扩展" $delta "的定义域以容纳像除法这样的函数, 方法是允许" $delta "返回一个引发异常的表达式:"
      " {原注: 通常, 常量函数可能引发的一集异常在一个初始环境中定义; 为了简化陈述, 我们采用另一种方法.}"
      (MB (: (&: $delta (&->p (&c* $Const $ClosedVal)
                             (&union $ClosedVal (cur0 (: (Exn $kx (Raise $kx $v)) (Mo "|") (Txt $v "&nbsp;是闭的"))))))
             ".")))
   (P "像除法这样的函数现在可以在其输入类型的每个元素上都有定义, 只要在其应用没有意义时返回一个异常即可.")
   (H4* "定型" #:id "sec:xml-typing")
   (P "我们用一个额外的类型构造子扩展类型的集合:"
      (MB (&::= $tau (&\| $iota_1 $..h $iota_n $alpha (&-> $tau_1 $tau_2) (Under (Exn_ $tau)))))
      "类型" (Exn_ $tau) "是带有类型为" $tau "的参数的异常的类型.")
   (P "在存在多态的情况下为异常指派类型, 会遇到与为引用指派类型类似的困难. 短语" (Raise $e_1 $e_2) "要求" $e_1
      "是一个类型为" (Exn_ $tau) "的异常, 而" $e_2 "是一个类型与之匹配的参数, 类型为" $tau ". 如果" $e_3
      "具有类型" $tau^ ", 那么短语" (Handle $e_3 $e_1 $e_2) "要求" $e_1 "是一个类型为" (Exn_ $tau) "的异常, 而" $e_2
      "是这种异常的处理器. 处理器必须是一个类型为" (&-> $tau $tau^) "的函数, 因为它以异常参数为输入, 并返回一个代替"
      $e_3 "的值被返回的值. 异常的显然定型允许异常的参数类型是完全多态的, 从而允许如下表达式被定型:"
      " {原注: 常量" (&cm (K "pair") (K "fst")) "和" (K "snd") "提供配对和投影运算.}"
      (MB (Tab "left left"
               (list (Txt "") (Ap $let (K "rh") $be (Exn $kx (Ap (K "pair") (par0 (Ap $raise $kx))
                                                                   (par0 (: $lambda (K "a") $. $lambda (K "b") $.
                                                                            (Handle (par0 (Ap (K "a") (Kn 3))) $kx (K "b"))))))))
               (list (Txt "") (Ap $in_ (par0 (Ap (K "snd") (K "rh")))
                                  (par0 (Lam (K "d") (Ap (par0 (Ap (K "fst") (K "rh"))) $true:kw)))
                                  (par0 (Lam $ky (Ap $k+ (Kn 1) $ky)))))
               (list $-->> (Exn $kx (Ap $k+ (Kn 1) $true:kw))))))
   (P "在这里, 引发和处理同一个" $kx "异常的函数作为一个序对返回, 由一个" $let "表达式绑定到" (K "rh") ", 然后被使用. 在"
      $let "表达式的体中, 表达式" (par0 (Ap $raise $kx)) "具有类型" (&-> $alpha_1 $alpha_2) ", 而"
      (par0 (: $lambda (K "a") $. $lambda (K "b") $. (Handle (par0 (Ap (K "a") (Kn 3))) $kx (K "b"))))
      "具有类型" (&-> (par0 (&-> $int:t $alpha_3)) (par0 (&-> $alpha_1 $alpha_3)) $alpha_3)
      ". 如果异常参数类型" $alpha_1 "被泛化, 那么在" $let "表达式的体中, 一个" $kx "异常可以由"
      (par0 (Ap (K "fst") (K "rh"))) "以一个类型为" $bool "的参数引发, 并被" (par0 (Ap (K "snd") (K "rh")))
      "捕获, 而后者期待的是一个类型为" $int:t "的参数.")
   (P "由于为异常和引用指派类型的问题是相似的, 毫不奇怪, 对函数式表达式的定型规则的同样修改也适用: "
      "类型和类型变量被分类为命令式的或应用式的, 并且" $let "规则根据被绑定的表达式是否是扩张的而被拆分 (见图3). "
      "图5给出了异常的附加定型规则. 同样, 和引用ML一样, 我们要求不存在异常类型 (" (Exn_ $tau) ") 的常量这一附加限制.")
   (Div #:attr* '((id "fig5") (style "border-top: 1px solid; border-bottom: 1px solid; padding: 0.5em 0"))
        (MB (Rules
             (list (Lbl "raise") (Jd Γ $raise (&-> (Exn_ $tau_1) $tau_1 $tau_2)))
             (list (Lbl "handle") (&rule (Jd Γ $e $tau_2)
                                         (Jd Γ (Handle $e) (&-> (Exn_ $tau_1) (par0 (&-> $tau_1 $tau_2)) $tau_2))))
             (list (Lbl "exn") (&rule (: (Jd (: (Upd Γ $x_1 (Exn_ $tau_1)) $..h (bra0 (&\|-> $x_n (Exn_ $tau_n)))) $e $tau)
                                         (Side $tau_i "是命令式的") $quad $1<=i<=n)
                                      (Jd Γ (Exn (: $x_1 $..h $x_n) $e) $tau)))))
        (Center "图5: 异常的附加定型规则"))
   (H4* "异常的类型可靠性" #:id "sec:xml-soundness")
   (P "为了确立异常定型的可靠性, 我们像对引用那样进行: 我们确立" $vx "的类型保持, 并证明异常ML的有错表达式是不可类型化的.")
   ((MainLemma #:id "xml-subject-reduction")
    (B "(" $vx "的主体归约)") " 若" (Jdx "x" Γ $e_1 $tau) "且" (&-->vx $e_1 $e_2) ", 则"
    (Jdx "x" Γ $e_2 $tau) ".")
   ((proof)
    $v_bold "的归约的情形与以前相同."
    (Case (&--> (Plug $U (Raise $x $v)) (Raise $x $v)) ". 由" (B "app") ", 从" (Jd Γ (Plug $U (Raise $x $v)) $tau)
          (MB (Jd Γ (Raise $x $v) $tau^))
          "因此由" (B "app")
          (MB (Steps (R "(27)" (Jd Γ (Raise $x) (&-> $tau_1 $tau_2)) "")
                     (R "(28)" (: (Txt "且&nbsp;") (Jd Γ $v $tau_1)) "")))
          "从 (27)"
          (MB (Steps (R "" (Jd Γ $x (Exn_ $tau_1)) "由app和raise,")
                     (R "" (Jd Γ (Raise $x) (&-> $tau_1 $tau)) "由app和raise,")
                     (R "" (Jd Γ (Raise $x $v) $tau) "由app及(28)."))))
    (Case (&--> (Exn $chi_1 (Exn $chi_2 $e)) (Exn (: $chi_1 $chi_2) $e)) ". 与" (Ref "rml-subject-reduction") "中的"
          $rho_merge "类似.")
    (Case (&--> (Plug $X (Exn $chi $e)) (Exn $chi (Plug $X $e))) ". 与" (Ref "rml-subject-reduction") "中的"
          $rho_lift "类似.")
    (Case (&--> (Handle $v_1 $x $v_2) $v_1) ". 由" (B "handle") "和" (B "app") ", 从" (Jd Γ (Handle $v_1 $x $v_2) $tau)
          "得" (Jd Γ $v_1 $tau) ".")
    (Case (&--> (Handle (par0 (Raise $x $v_1)) $x $v_2) (Ap $v_2 $v_1)) ". 由" (B "handle") ", " (B "app") "和"
          (B "raise") ", 从" (Jd Γ (Handle (par0 (Raise $x $v_1)) $x $v_2) $tau)
          (MB (: (Jd Γ $v_1 $tau^) (Side "且") $quad (Jd Γ $v_2 (&-> $tau^ $tau))))
          "其中" (&= (app Γ $x) (Exn_ $tau^)) ". 那么由" (B "app") "得" (Jd Γ (Ap $v_2 $v_1) $tau) ".")
    (Case (&--> (Tab "left"
                     (list (Ap $exception (: $chi $x_1 $x_2) $in_))
                     (list (: $quad (Plug $X (Handle (par0 (Raise $x_1 $v_1)) $x_2 $v_2)))))
                (Tab "left"
                     (list (Ap $exception (: $chi $x_1 $x_2) $in_))
                     (list (: $quad (Plug $X (Raise $x_1 $v_1))))))
          ". 那么"
          (MB (Steps (R "" (Jd $Γ^ (Handle (par0 (Raise $x_1 $v_1)) $x_2 $v_2) $tau^) "")
                     (R "" (Jd $Γ^ (Handle (par0 (Raise $x_1 $v_1))) (&-> (Exn_ $tau_2) (par0 (&-> $tau_2 $tau^)) $tau^)) "由app,")
                     (R "" (Jd $Γ^ (Raise $x_1 $v_1) $tau^) "由handle,")
                     (R "" (Jd Γ (Exn (: $chi $x_1 $x_2) (Plug $X (Raise $x_1 $v_1))) $tau) (Txt "由替换" $sup+ "."))))
          "随着各个引理的扩展, 异常ML的类型保持的证明就完成了. 这些引理只需对新句法作简单的改造即可成立."))
   (P "异常ML有若干新种类的有错表达式.")
   ((Definition #:id "xml-faulty")
    (B "(有错表达式)") " 异常ML的" (Em "有错") "表达式是包含如下形式的子表达式的表达式:"
    (MB (Tab "left"
             (list (Txt (par0 (Ap $c $v)) ", 其中&nbsp;" (δ $c $v) "&nbsp;无定义,"))
             (list (Txt (par0 (Raise $v)) ", 其中&nbsp;" (&notin $v $Var) ","))
             (list (Txt (par0 (Handle $e $v)) ", 其中&nbsp;" (&notin $v $Var) ", 或"))
             (list (: (Exn (: $chi $x) (Plug $C (Ap $x $v))) ","))))
    "其中"
    (MB (Tab "left"
             (list (&::= $C (&\| $hole (Ap $C $e) (Ap $e $C) (Let $x $C $e) (Let $x $e $C) (Lam $x $C))))
             (list (: $quad (Mo "|") (Exn $chi $C) (Mo "|") (: (Handle $C) ".")))))
    )
   (P "同样, 可以证明一个一致求值引理, 并且可以证明有错表达式是不可类型化的. 异常ML的类型可靠性像以前一样可以推出.")
   ((Theorem #:id "xml-soundness")
    (B "(异常ML的句法可靠性)") " 若" (: (Mover $rhd (Mi "x")) $e $: $tau) ", 则要么" (Diverge $e) ", 要么"
    (&stepsvx $e $a) "且" (: (Mover $rhd (Mi "x")) $a $: $tau) ".")
   (H3* "核心ML" #:id "sec:core-ml")
   (P "我们可以把引用和异常组合到一个语言中, 即核心ML, 它具有Standard ML的所有本质特性. "
      "在组合引用扩展和异常扩展时, 我们必须保证它们以适当的方式相互作用.")
   (H4* "语义" #:id "sec:core-semantics")
   (P "为了组合两个扩展的演算, 引用片段的" $R "上下文必须被扩展以包括来自异常片段的短语; 同样, " $X
      "上下文必须被扩展以包括来自引用片段的短语:"
      (MB (Tab "right left"
               (list $R (&::= $ (&\| $..h (Handle $R $v_1 $v_2))))
               (list $X (&::= $ (&\| $..h (Rho $theta $X))))))
      "短语" (Exn $chi $R) "没有被包括在" $R "中, 这是为了使存储中的异常不会逃出它们的绑定, 即" $exception
      "表达式可以通过" $exn_lift "归约 (以及适当的变量重命名) 穿过" $rho "表达式:"
      (MB (&--> (Rho $theta (Exn (: $chi $x) $e)) (Exn (: $chi $x) (Rho $theta $e))))
      "但反过来不行:"
      (MB (: (&-/-> (Exn (: $chi $x) (Rho $theta (Pr $r $x) $e)) (Rho $theta (Pr $r $x) (Exn (: $chi $x) $e))) "."))
      "如果第二个是一个容许的归约, 那么存储中" $x "的出现就会逃出它的绑定.")
   (P "经过对" $R "和" $X "上下文的这一扩展之后, 完整句法所得到的归约概念为" $vrx ". 用于定义" $stepvrx "和"
      $eval_vrx "的" $E "求值上下文也必须扩展:"
      (MB (&::= $E (&\| $hole (Ap $E $e) (Ap $v $E) (Let $x $E $e) (Handle $E $v_1 $v_2) (Rho $theta $E)
                       (: (Exn $chi $E) "."))))
      "回答为:"
      (MB (: (LblI "回答") $quad
             (Tab "left"
                  (list (&::= $a (: (cur0 (Ap $exception $chi $in_)) (cur0 (: $rho $theta $.)) $v)))
                  (list (: (Mo "|") (cur0 (Ap $exception (: $chi $x) $in_)) (cur0 (: $rho $theta $.)) (Raise $x $v))))))
      "(其中" (cur0 (It "phrase")) "表示" (It "phrase") "可以省略). 核心ML的完整演算可以在附录中找到.")
   (H4* "定型" #:id "sec:core-typing")
   (P "组合两个片段的定型规则是容易的, 因为它们都依赖于把类型分类为命令式或应用式的同一种分类, 并且互不干扰. "
      "核心ML的完整定型规则可以在附录中找到.")
   (H4* "核心ML的类型可靠性" #:id "sec:core-soundness")
   (P "所得演算的类型可靠性要求为扩展的句法和扩展的求值上下文重新确立各个引理和定理. 这些证明都是直接的. "
      "由于两个片段之间的相互作用, 有错表达式的种类出现了组合式的增长: 引用不能被引发或处理; 异常不能被解引用或赋值. "
      "然而, 证明的结构保持不变.")
   ((Definition #:id "core-faulty")
    (B "(有错表达式)") " 核心ML的" (Em "有错") "表达式是包含如下形式的子表达式的表达式:"
    (MB (Tab #:attr* '((columnspacing "3em")) "left left"
             (list (Txt (par0 (Ap $c $v)) ", 其中&nbsp;" (δ $c $v) "&nbsp;无定义;") (Txt ""))
             (list (Txt (par0 (Ap $deref $v)) ", 其中&nbsp;" (&notin $v $Var) ",")
                   (Txt (par0 (Raise $v)) ", 其中&nbsp;" (&notin $v $Var) ","))
             (list (Txt (par0 (Ap $assign $v)) ", 其中&nbsp;" (&notin $v $Var) ",")
                   (Txt (par0 (Handle $e $v)) ", 其中&nbsp;" (&notin $v $Var) ","))
             (list (: (Rho $theta (Pr $x $v_2) (Plug $C (Ap $x $v_1))) ",")
                   (: (Exn (: $chi $x) (Plug $C (Ap $x $v))) ","))
             (list (: (Exn (: $chi $x) (Plug $C (Ap $deref $x))) ",")
                   (: (Rho $theta (Pr $x $v) (Plug $C (Raise $x))) ","))
             (list (: (Exn (: $chi $x) (Plug $C (Ap $assign $x))) ",")
                   (: (Rho $theta (Pr $x $v) (Plug $C (Handle $e $x))) ","))))
    "其中"
    (MB (Tab "left"
             (list (&::= $C (&\| $hole (Ap $C $e) (Ap $e $C) (Let $x $C $e) (Let $x $e $C) (Lam $x $C))))
             (list (: $quad (Mo "|") (Rho $theta $C) (Mo "|") (Rho $theta (Pr $x $C) $e) (Mo "|")
                      (Exn $chi $C) (Mo "|") (: (Handle $C) "."))))))
   (P "和以前一样, 类型可靠性可以由主体归约, 一致求值以及有错表达式不可类型化推出.")
   ((Theorem #:id "core-soundness")
    (B "(核心ML的句法可靠性)") " 若" (: (Mover $rhd (Mi "rx")) $e $: $tau) ", 则要么" (Diverge $e) ", 要么"
    (&stepsvrx $e $a) "且" (: (Mover $rhd (Mi "rx")) $a $: $tau) ".")
   (H2. "控制ML" #:id "sec:continuations")
   (P "在本章中, 我们给出函数式ML的一个提供第一级延续的扩展. 我们的扩展的定型与Duba等人 " (Cites 8)
      " 所描述的相似, 并在Standard ML of New Jersey " (Cites 34) " 中实现. 把这个扩展与核心ML合并是一件简单的事情.")
   (P "控制ML用两个新的构造扩展了函数式ML的句法:"
      (MB (Grammar
           (list (LblI "表达式") (&::= $e (&\| $v (Ap $e_1 $e_2) (Let $x $e_1 $e_2) (Under (Ap $abort $e)))))
           (list (LblI "值") (&::= $v (&\| $c $x $Ycomb (Lam $x $e) (Under $callcc))))))
      "一个" $abort "表达式把它的子表达式求值为一个值, 并把这个值作为程序的结果返回. 当" $callcc "运算符 ("
      (Em "call-with-current-continuation") ") 被应用于一个函数" $f "时, 它捕获当前延续 (或者说程序控制栈) 的一个表示, "
      "把这个延续封装在一个抽象中, 并把" $f "应用于这个抽象. 如果这个抽象之后被应用于一个值, 控制就转移到被捕获的延续.")
   (H3* "语义" #:id "sec:cml-semantics")
   (P "尽管为第一级延续定义演算归约是可能的 " (Cites 13 14) ", 但所得到的演算并不适合我们的问题. "
      "由于我们只关心求值, 我们采用一种更简单的方法 " (Cites 11) ". 我们通过" (Em "直接")
      "扩展步进关系 (" $step ") 来为控制算子给出顶层的求值规则, 即" (Em "程序归约") ":"
      (MB (Rules
           (list (Txt $lp0 (&cm $delta $beta_v_bold (It "let") (It "Y")) $rp0)
                 (: (&step (Plug $E $e) (Plug $E $e^)) (Side "当且仅当") $quad (&-->v $e $e^)))
           (list (LblI "callcc") (&step (Plug $E (Ap $callcc $v)) (Plug $E (Ap $v (par0 (: $lambda $x $. (Ap $abort (Plug $E $x))))))))
           (list (LblI "abort") (&step (Plug $E (Ap $abort $e)) $e))))
      "其中"
      (MB (&::= $E (&\| $hole (Ap $E $e) (Ap $v $E) (Let $x $E $e))) "."))
   (P "在这种风格的语义中, 求值上下文" $E "表示当前延续. " (It "abort") "归约只是丢弃当前延续, 以它的子表达式继续求值. "
      (It "callcc") "归约捕获当前延续, 把它封装在一个函数中, 并把" $callcc "的参数应用于这个函数. 由" $callcc
      "创建的延续是" (Em "中止式的") ": 当被调用时, 它们 (通过" (It "abort") "归约) 丢弃包围它们的应用的延续, 转而安装被捕获的延续. "
      "回答就是值, " $eval "的定义与函数式ML相同.")
   (Div #:attr* '((id "fig6") (style "border-top: 1px solid; border-bottom: 1px solid; padding: 0.5em 0"))
        (CodeB "let product be λx. callcc
                  (λk. letrec p be λz. if nil? z then 1
                                       else if = 0 (car z) then k 0
                                       else * (car z) (p (cdr z))
                       in p x)
in product (cons 2 (cons 3 (cons 0 (cons 5 nil))))")
        (Center "图6: 演示" $callcc "的一个简单用法的程序"))
   (P "图6演示了" $callcc "的一个简单用法. 这个程序计算一列数的乘积, 如果回答是零就不执行任何乘法. 常量"
      (&cm (K "nil") (K "cons") (K "nil?") (K "car")) "和" (K "cdr") "是通常的列表常量和运算. 表达式"
      (: (K "if") $..h (K "then") $..h (K "else") $..h) "和" (: (K "letrec") $..h (K "be") $..h (K "in") $..h)
      "是适当的常量应用的句法糖. 这个程序计算一列数的乘积, 如果回答是零就不执行任何乘法. "
      "程序通过跳出递归, 跳到" (K "product") "的应用的延续, 从而逃离待定的乘法.")
   (H3* "定型" #:id "sec:cml-typing")
   (P "为" $callcc "指派类型的显然方法导致如下规则:"
      (MB (: (Mtext "(na&iuml;ve-callcc)" #:attr* '((mathvariant "bold"))) $quad
             (Jd Γ $callcc (&-> (par0 (&-> (par0 (&-> $tau_1 $tau_2)) $tau_1)) $tau_1)))))
   (P "正如" (It "callcc") "归约所示, " $callcc "接受一个函数, 这个函数的参数是求值上下文的一个过程抽象, 即"
      (Em "延续") ". 如果求值上下文期待一个类型为" $tau_1 "的值, 那么对于任何类型" $tau_2 ", 延续都具有类型"
      (&-> $tau_1 $tau_2) ". 如果" $callcc "的参数忽略这个延续, 它就必须产生一个类型为" $tau_1 "的值, 这意味着"
      $callcc "的参数必须具有类型" (&-> (par0 (&-> $tau_1 $tau_2)) $tau_1) ". 延续的结果类型" $tau_2
      "是任意的, 因为构建在延续中的" $k "的应用保证它永远不会返回.")
   (P "然而, 这种显然的定型是不可靠的, 如下例所示:"
      " {原注: 这个例子的一个变体是Robert Harper和Mark Lillibridge发现的 [sml电子邮件列表, 1991年7月8日]. "
      "尽管Standard ML of New Jersey中被广泛使用的" $callcc "扩展的定型是朴素的, 但过了两年才发现这个问题.}"
      (MB (Tab "left"
               (list (Ap $let $kx $be $callcc
                         (par0 (: $lambda (K "k") $. (Ap (K "pair") (par0 (Lam $kx $kx))
                                                          (par0 (Lam $kf (Ap (K "k") (par0 (Ap (K "pair") $kf (par0 (Lam (K "d") (Kn 5)))))))))))))
               (list (Ap $in_ (par0 (Lam $kz (Ap (K "snd") $kx (par0 (Lam $kx (Ap $k+ $kx (Kn 1)))))))
                         (par0 (Ap (K "fst") $kx $true:kw)))))))
   (P $callcc "应用返回一个类型为" (&c* (par0 (&-> $alpha $alpha)) (par0 (&-> (par0 (&-> $alpha $alpha)) $int:t)))
      "的序对, 由恒等函数和一个应用延续的函数组成. 由于" $alpha "不在类型环境中自由出现, 它被闭包, 于是在" $let
      "表达式的体中, " $kx "具有类型模式" (All $alpha (&c* (par0 (&-> $alpha $alpha)) (par0 (&-> (par0 (&-> $alpha $alpha)) $int:t))))
      ". 在对体求值时, " (Ap (K "fst") $kx) "是多态的恒等函数, 所以它可以有效地应用于" $true:kw
      ". 然后序对的第二个函数被应用于" (par0 (Lam $kx (Ap $k+ $kx (Kn 1)))) ", 这样被调用的延续把" $kx "重新绑定到由"
      (par0 (Lam $kx (Ap $k+ $kx (Kn 1)))) "和" (par0 (Lam (K "d") (Kn 5))) "组成的序对. 对"
      (Ap (K "fst") $kx $true:kw) "的第二次求值导致试图把" (Kn 1) "加到" $true:kw "上.")
   (P "和引用与异常一样, 延续的正确定型建立在把类型分类为命令式或应用式的基础上, 并且需要图3中的" $let
      "定型规则. 正确的定型规则为:"
      (MB (Rules
           (list (Lbl "callcc") (: (Jd Γ $callcc (&-> (par0 (&-> (par0 (&-> $tau_1 $tau_2)) $tau_1)) $tau_1))
                                   (Side "若" $tau_1 "是命令式的.")))
           (list (Lbl "abort") (&rule (Jd Γ $e $tau_1) (Jd Γ (Ap $abort $e) $tau_2)))))
      "一个" $abort "表达式可以具有任何类型, 而不论其子表达式的类型如何, 因为它在被求值时永远不会返回.")
   (H3* "弱类型可靠性" #:id "sec:cml-weak")
   (P "由于" $abort "表达式可以返回任何类型的值, 证明延续扩展的类型可靠性不像前面的扩展那样简单. 例如, 如果" $e
      "是一个类型为" $bool "的表达式, 那么程序:"
      (MB (Ap (K "if") $e (K "then") (Kn 1) (K "else") (par0 (Ap $abort $true:kw))))
      "根据上面的定型规则是可类型化的, 但它根据" $e "是真还是假返回" $int:t "或" $bool
      ". 因而通常意义上的主体归约不成立; 然而, 一个较弱的引理成立, 它断言" (Em "可类型化性") "被保持.")
   ((MainLemma #:id "cml-typability")
    (B "(可类型化性保持)") " 若" (Jd0 $e_1 $tau) "且" (&step $e_1 $e_2) ", 则" (Jd0 $e_2 $tau^) ".")
   ((proof)
    "我们只需考虑" (It "callcc") "和" (It "abort") "归约的附加情形. 其他情形只需从" (Ref "fml-subject-reduction")
    " (函数式ML的主体归约) 改造而来."
    (Case (&step (Plug $E (Ap $abort $e)) $e) ". 那么对于某个" $tau^ "有" (Jd Γ $e $tau^) ". 但由于"
          (Plug $E (Ap $abort $e)) "是闭的, 并且" $E "不绑定变量, " $e "是闭的, 因此" (Jd0 $e $tau^) ".")
    (Case (&step (Plug $E (Ap $callcc $v)) (Plug $E (Ap $v (par0 (: $lambda $x $. (Ap $abort (Plug $E $x)))))))
          ". 从" (Jd0 (Plug $E (Ap $callcc $v)) $tau) "我们有" (Jd0 (Ap $callcc $v) $tau_1) ", 并且由" (B "callcc") "和" (B "app")
          (MB (Steps (R "(29)" (Jd0 $v (&-> (par0 (&-> $tau_1 $tau_2)) $tau_1)) "")))
          "其中" $tau_1 "是命令式的.")
    (P "由于" $E "是闭的, " $x "不在" $E "中自由出现, 我们断言" (Jd (bra0 (&\|-> $x $tau_1)) (Plug $E $x) $tau)
       ". 这一断言的证明对" $E "的结构进行归纳.")
    (Div #:attr* '((style "margin-left: 2em"))
         (Case (&= $E $hole) ". 那么" (&= $tau $tau_1) ", 并且由" (B "var") "得" (Jd (bra0 (&\|-> $x $tau_1)) $x $tau) ".")
         (Case (&= $E (par0 (Ap $E^ $e^))) ". 那么" (Jd0 (par0 (Ap (Plug $E^ (Ap $callcc $v)) $e^)) $tau) ", 并且由" (B "app")
               (MB (Steps (R "(30)" (Jd0 (Plug $E^ (Ap $callcc $v)) (&-> $tau_3 $tau)) "")
                          (R "(31)" (: (Txt "且&nbsp;") (Jd0 $e^ $tau_3)) "")))
               "其中" $tau_3 "是某个类型. 那么由归纳假设及 (30) 得" (Jd (bra0 (&\|-> $x $tau_1)) (Plug $E^ $x) (&-> $tau_3 $tau))
               ". 此外, 由于" (&notin $x (FV $E)) ", 由引理4.1" $sup+ "及 (31) 得" (Jd (bra0 (&\|-> $x $tau_1)) $e^ $tau_3) ". 因此"
               (MB (Steps (R "" (Jd (bra0 (&\|-> $x $tau_1)) (Ap (Plug $E^ $x) $e^) $tau) "由app."))))
         (Case (&= $E (par0 (Ap $v $E^))) ". 与前一情形类似.")
         (Case (&= $E (Let $x^ $E^ $e^)) ". 那么" (Jd0 (Let $x^ (Plug $E^ (Ap $callcc $v)) $e^) $tau) ". 由于"
               (par0 (Ap $callcc $v)) "是扩张的, " (Plug $E^ (Ap $callcc $v)) "是扩张的. 因而由" (Lbl* "let" "e")
               (MB (Steps (R "(32)" (Jd0 (Plug $E^ (Ap $callcc $v)) $tau_3) "")
                          (R "(33)" (: (Txt "且&nbsp;") (Jd (bra0 (&\|-> $x^ (AppClose $tau_3 $empty))) $e^ $tau)) "")))
               "其中" $tau_3 "是某个类型. 那么"
               (MB (Steps (R "(34)" (Jd (bra0 (&\|-> $x $tau_1)) (Plug $E^ $x) $tau_3) "由归纳假设及(32),")))
               "并且"
               (MB (Steps (R "" (Jd (Upd (bra0 (&\|-> $x^ (AppClose $tau_3 $empty))) $x $tau_1) $e^ $tau)
                             (Txt "由引理4.1" $sup+ "及(33)"))
                          (R "" (Ie (: (Jd (Upd (bra0 (&\|-> $x $tau_1)) $x^ (AppClose $tau_3 $empty)) $e^ $tau) ".")) "")))
               (P (Em "由" $tau_1 "是命令式的这一关键限制,")
                  (MB (: (&= (AppClose $tau_3 $empty) (AppClose $tau_3 (bra0 (&\|-> $x $tau_1)))) ","))
                  "因此"
                  (MB (Steps (R "" (Jd (Upd (bra0 (&\|-> $x $tau_1)) $x^ (AppClose $tau_3 (bra0 (&\|-> $x $tau_1)))) $e^ $tau) "")
                             (R "" (Jd (bra0 (&\|-> $x $tau_1)) (Let $x^ (Plug $E^ $x) $e^) $tau)
                                (Txt "由" (Lbl* "let" "e") "及(34).")))))))
    (P "这就完成了断言的证明. 因此"
       (MB (Steps (R "" (Jd (bra0 (&\|-> $x $tau_1)) (Ap $abort (Plug $E $x)) $tau_2) "由abort,")
                  (R "" (Jd0 (par0 (: $lambda $x $. (Ap $abort (Plug $E $x)))) (&-> $tau_1 $tau_2)) "由abs,")
                  (R "" (Jd0 (Ap $v (par0 (: $lambda $x $. (Ap $abort (Plug $E $x))))) $tau_1) "由app及(29)")
                  (R "" (Jd0 (Plug $E (Ap $v (par0 (: $lambda $x $. (Ap $abort (Plug $E $x)))))) $tau) (Txt "由替换" $sup+ "."))))))
   (P "控制ML的有错表达式与函数式ML的相同, 只是扩展到了新的句法上.")
   ((Definition #:id "cml-faulty")
    (B "(有错表达式)") " 控制ML的" (Em "有错") "表达式是包含一个子表达式" (par0 (Ap $c $v)) "的表达式, 其中"
    (δ $c $v) "无定义.")
   (P "和函数式ML一样, 有错表达式是不可类型化的, 一致求值成立. 然而, 由于我们只有可类型化性保持, "
      "我们得到的是句法可靠性的一个较弱的版本, 它不指明回答的类型.")
   ((Theorem #:id "cml-weak-soundness")
    (B "(弱句法可靠性)") " 若" (Jd0 $e $tau) ", 则要么" (Diverge $e) ", 要么" (&steps $e $v) ".")
   ((proof)
    "由一致求值, 要么" (&steps $e $e^) "且" $e^ "是有错的, 要么" (Diverge $e) ", 要么" (&steps $e $v) ". 由于"
    (Jd0 $e $tau) ", 可类型化性保持蕴涵" (Jd0 $v $tau^) "以及" (Jd0 $e^ $tau^) ". 假设" (&steps $e $e^) "且" $e^
    "是有错的. 由于有错表达式是不可类型化的, " (Jd0 $e^ $tau^) "是一个矛盾, 因此这一情形不可能出现. 因此要么"
    (Diverge $e) ", 要么" (&steps $e $v) ".")
   (P "这个较弱的定理确立了弱可靠性, 但不蕴涵强可靠性. 事实上, 如果对" $abort "的使用不加限制, "
      "就不可能预测回答的类型, 正如本节开头的例子所说明的.")
   (H3* "强类型可靠性" #:id "sec:cml-strong")
   (P "考察可类型化性保持的证明可以发现, 除了" (It "abort") "之外的每个归约都保持类型. 特别地, " (It "callcc")
      "归约保持类型, 这表明" $callcc "本身是强可靠的. 为了得到" $callcc "的强可靠性证明, 我们必须从程序员可用的表层语言中去掉"
      $abort ", 但在求值的底层语言中为" (It "callcc") "归约保留它. 由于" $callcc "应用所引入的" $abort
      "表达式具有受限的形状, 它们永远不会返回程序顶层类型以外的值, 不会损害强可靠性.")
   (P "为了确立一个主体归约引理, 我们定义一个增强的类型系统, 它既推断表达式的普通类型, 也推断一个"
      (Em "中止类型") "的集合. 表达式" $e "的中止类型是" $e "中" $abort "表达式的直接子表达式的类型. "
      "增强的系统不允许中止类型被泛化, 从而保证" $abort "的每个句法出现只能产生一种类型的回答. 这一限制排除了如下表达式:"
      (MB (Tab "left"
               (list (Ap $let (K "a") $be (: $lambda $kx $. (Ap $abort $kx))))
               (list (Ap $in_ (K "if") $e (K "then") (Ap (K "a") (Kn 1))))
               (list (: $quad (Ap (K "else") (K "a") $true:kw))))))
   (P "因此, 如果一个良类型的程序中止了, 所产生的回答是程序的中止类型之一. 这个增强系统的类型判断具有形式"
      (: Γ (Mover $rhd (Mi "a")) $e $: (&cm $tau $T)) ", 意为在类型环境" Γ "中, 表达式" $e "具有普通类型" $tau
      "和中止类型" $T ", 其中" $T "是一个类型的集合. 图7给出了增强系统的定型规则.")
   (P "增强的类型系统与我们原来的控制ML类型系统紧密对应. 为" $abort
      "表达式定型的规则是唯一把表达式的普通类型和中止类型联系起来的规则. 在每条公理 ("
      (&cm (B "var") (B "const") (B "Y") (B "callcc")) ") 中, 中止集合完全不受约束; 推理规则只是传播中止集合. "
      $let "表达式规则不对中止类型集合中的类型变量进行泛化, 因此增强的系统不允许" $abort
      "的多态使用, 并且只接受普通系统所接受的表达式的一个子集. 一个对应引理确立了普通系统 (" $rhd
      ") 与增强系统 (" (Mover $rhd (Mi "a")) ") 之间的这种联系.")
   ((Lemma #:id "cml-correspondence")
    (B "(对应)")
    (Item "i" "若" (Jd Γ $e $tau) "且" $e "不包含" $abort "表达式, 则对于任何" $T ", "
          (: Γ (Mover $rhd (Mi "a")) $e $: (&cm $tau $T)) ";")
    (Item "ii" "若" (: Γ (Mover $rhd (Mi "a")) $e $: (&cm $tau $T)) ", 则" (Jd Γ $e $tau) "."))
   ((proof)
    "每个方向的证明都说明了如何从前件的演绎构造后件的演绎. 两个证明都是直接的.")
   (P "增强系统的主体归约确立了归约保持中止类型的集合. 由于" (It "callcc") "归约引入的" $abort
      "表达式具有程序的顶层类型, 主体归约所保持的中止类型集合包括顶层类型.")
   (Div #:attr* '((id "fig7") (style "border-top: 1px solid; border-bottom: 1px solid; padding: 0.5em 0"))
        (MB (Rules
             (list (Lbl "var") (: (Jda Γ $x $tau $T) (Side "若") $quad (&succ (app Γ $x) $tau)))
             (list (Lbl "const") (: (Jda Γ $c $tau $T) (Side "若") $quad (&succ (TypeOf $c) $tau)))
             (list (Lbl "Y") (Jda Γ $Ycomb (&-> (par0 (&-> (par0 (&-> $tau_1 $tau_2)) $tau_1 $tau_2)) $tau_1 $tau_2) $T))
             (list (Lbl "abs") (&rule (Jda (Upd Γ $x $tau_1) $e $tau_2 $T)
                                      (Jda Γ (Lam $x $e) (&-> $tau_1 $tau_2) $T)))
             (list (Lbl "app") (&rule (Jda Γ $e_1 (&-> $tau_1 $tau_2) $T) (Jda Γ $e_2 $tau_1 $T)
                                      (Jda Γ (Ap $e_1 $e_2) $tau_2 $T)))
             (list (Lbl* "let" "v") (&rule (Jda Γ $v $tau_1 $T) (Jda (Upd Γ $x (Close3 $tau_1 Γ $T)) $e $tau_2 $T)
                                           (Jda Γ (Let $x $v $e) $tau_2 $T)))
             (list (Lbl* "let" "e") (&rule (Jda Γ $e_1 $tau_1 $T) (Jda (Upd Γ $x (AppClose3 $tau_1 Γ $T)) $e_2 $tau_2 $T)
                                           (&notin $e_1 $Values)
                                           (Jda Γ (Let $x $e_1 $e_2) $tau_2 $T)))
             (list (Lbl "callcc") (: (Jda Γ $callcc (&-> (par0 (&-> (par0 (&-> $tau_1 $tau_2)) $tau_1)) $tau_1) $T)
                                     (Side "若" $tau_1 "是命令式的")))
             (list (Lbl "abort") (&rule (Jda Γ $e $tau_1 $T) (&in $tau_1 $T)
                                        (Jda Γ (Ap $abort $e) $tau_2 $T)))))
        (MB (Tab "right center left"
                 (list (Close3 $tau Γ $T) $= (All $alpha_1..n $tau))
                 (list (Txt "其中&nbsp;" $set_alpha) $= (&setminus (FTV $tau) (par0 (&union (FTV Γ) (FTV $T)))))
                 (list (AppClose3 $tau Γ $T) $= (All $alpha_1..n $tau))
                 (list (Txt "其中&nbsp;" $set_alpha) $=
                       (&cap (par0 (&setminus (FTV $tau) (par0 (&union (FTV Γ) (FTV $T))))) $AppTypeVar))))
        (Center "图7: 控制ML的增强类型系统"))
   ((MainLemma #:id "cml-subject-reduction")
    (B "(主体归约)") " 若" (Jda0 $e_1 $tau $T) "且" (&in $tau $T) "且" (&step $e_1 $e_2) ", 则"
    (Jda0 $e_2 $tau^ $T) "且" (&in $tau^ $T) ".")
   ((proof)
    "证明按照归约" (&step $e_1 $e_2) "进行情形分析. 每种情形都可以容易地从可类型化性保持的证明中的相应情形改造而来, "
    "只需对必要的引理作直接的改造.")
   (P "有了一致求值, 以及有错表达式 (在普通系统中) 不可类型化这一事实, 我们就得到了不含" $abort
      "的表达式的一个句法可靠性定理.")
   ((Theorem #:id "cml-syntactic-soundness")
    (B "(句法可靠性)") " 若" (Jd0 $e $tau) "且" $e "不包含" $abort "表达式, 则要么" (Diverge $e)
    ", 要么" (&steps $e $v) "且" (Jd0 $v $tau) ".")
   ((proof)
    "由一致求值, 要么" (&steps $e $e^) "且" $e^ "是有错的, 要么" (Diverge $e) ", 要么" (&steps $e $v)
    ". 由于" (Jd0 $e $tau) "且" $e "不包含" $abort "表达式, 由对应引理, " (Jda0 $e $tau $sett)
    ". 于是主体归约蕴涵" (Jda0 $e^ $tau $sett) ". 类似地, " (Jda0 $v $tau $sett) ", 并且由对应引理, "
    (Jd0 $e^ $tau) "且" (Jd0 $v $tau) ". 假设" (&steps $e $e^) "且" $e^ "是有错的. 由于有错表达式是不可类型化的, "
    (Jd0 $e^ $tau) "是一个矛盾, 因此这种情形不可能发生. 所以要么" (Diverge $e) ", 要么" (&steps $e $v) "且"
    (Jd0 $v $tau) ".")
   (H2. "讨论" #:id "sec:discussion-final")
   (P "主体归约是我们证明类型可靠性的方法中的关键引理. 为了证明主体归约, 必须能够为程序的每个中间求值状态指派一个类型. "
      "通过把求值规定为重写, 这最容易做到. 重写可以规定为局部归约, 如我们的核心ML演算, "
      "也可以规定为程序 (或顶层) 重写, 如控制ML.")
   (P "在本文的大部分内容中, 我们用允许局部归约的演算来表述各种语言的语义. 也可以把我们的证明技术用于只规定程序归约 ("
      $step ") 的语义, 如控制ML. 引用ML的这样一种语义稍微简单一些, 因为" (It "ref") ", " $rho_merge "和" $rho_lift
      "归约合并为一个程序归约, 但证明的结构本质上是相同的. 我们关于引用的另一种类型系统的工作使用了这一方法 " (Cites 38)
      ". 我们在本文中选择使用演算, 因为所得到的证明在结构上更规则.")
   (P "在把引用的语义规定为演算时, 我们使用了一种附加的表达式形式, 即" $rho "表达式, 它在ML中并不存在. 如前所述, "
      "无论从语义的角度还是从定型的角度, " $rho "表达式都可以被看作缩写 (" $rho "表达式的定型规则可以从缩写推导出来). "
      "原则上, 可以从句法中消除" $rho "表达式, 但是归约规则中可约式的规定会变得复杂. 另一种做法是把" $rho
      "表达式看作属于求值的状态空间, 而不属于程序员可以编写的程序的语言. 在为程序员使用而给出的定型规则的表述中, "
      $rho "表达式的定型规则可以删去. 然而, 与" $rho "表达式不同, 延续片段的" $abort "表达式不能被看作缩写 " (Cites 10)
      ". 为了得到强可靠性定理, " $abort "表达式必须被看作只属于求值空间, 而不属于程序的句法. 异常片段没有这样的附加表达式.")
   (P "其他用于规定语义的操作或指称技术引入的是附加的语义对象, 如闭包和存储, 而不是附加的表达式形式. "
      "由于类型系统不适用于这样的对象, 陈述和证明强类型可靠性需要引入语义对象与类型之间的一个语义关系 (" $models
      ") (见" (Ref "sec:previous") "). 我们相信引入附加的表达式形式和定型规则是更简单的选择, "
      "并以我们的方法所产生的更简单的证明作为证据.")
   (P "虽然在本文中我们集中于ML的本质方面, 但我们相信我们的技术也能处理静态类型系统的其他特性. "
      "Standard ML包含一种数据类型规定机制, 它允许定义新的类型及相关联的数据构造子. 在编写非平凡的ML程序时, "
      "这一机制是不可或缺的. 子类型, 继承以及记录的类型推断是近来解释面向对象语言的研究工作的一个重点, "
      "因为许多流行的面向对象语言具有不可靠的静态类型系统. Reppy " (Cites 29)
      " 已经用我们的技术成功地处理了并发; 也应该能够处理非确定性和分布式计算. 我们已经用我们的技术证明了引用的另一种类型系统是可靠的 "
      (Cites 38) ". 最后, 也许可以改造我们的技术来证明像Standard ML那样的模块系统的一致性.")
   (H2 "致谢")
   (P "我们感谢Bob Harper指出类型保持在组合子逻辑中称为主体归约, 并感谢Hans Boehm和匿名审稿人对本文早期草稿的意见.")
   (H2 "附录: Standard ML的核心")
   (H3 "句法")
   (MB (Tab "right left"
            (list $e (&::= $ (&\| $v (Ap $e_1 $e_2) (Let $x $e_1 $e_2) (Rho $theta $e) (Exn $chi $e))))
            (list $v (&::= $ (&\| $c $x $Ycomb (Lam $x $e) $ref $deref $assign $raise (Handle $e)
                                  (Ap $assign $v) (Ap $raise $v) (Handle $e $v))))
            (list $theta (&::= $ (^ (cur0 (Pr $x $v)) $*)))
            (list $chi (&::= $ (^ $x $*)))
            (list $a (&::= $ (&\| (: (cur0 (Ap $exception $chi $in_)) (cur0 (: $rho $theta $.)) $v)
                                  (: (cur0 (Ap $exception (: $chi $x) $in_)) (cur0 (: $rho $theta $.)) (Raise $x $v)))))))
   (H3 "语义")
   (MB (Tab "left"
            (list (: (&= (Eval $e) $a) (Side "当且仅当") $quad (&steps $e $a)))
            (list (: (&step (Plug $E $e) (Plug $E $e^)) (Side "当且仅当") $quad (&--> $e $e^)))
            (list (&::= $E (&\| $hole (Ap $E $e) (Ap $v $E) (Let $x $E $e) (Handle $E $v_1 $v_2)
                                (Rho $theta $E) (Exn $chi $E))))))
   (P (I "函数式ML")
      (MB (Rules
           (list (LblM $delta) (: (&--> (Ap $c $v) (δ $c $v)) (Side "若" (δ $c $v) "有定义")))
           (list (LblM $beta_v_bold) (&--> (Ap (par0 (Lam $x $e)) $v) (Subst $e $x $v)))
           (list (LblI "let") (&--> (Let $x $v $e) (Subst $e $x $v)))
           (list (LblM $Y) (&--> (Ap $Ycomb $v) (Ap $v (par0 (Lam $x (Ap (par0 (Ap $Ycomb $v)) $x)))))))))
   (P (I "引用")
      (MB (Rules
           (list (LblI "ref") (&--> (Ap $ref $v) (Rho (Pr $x $v) $x)))
           (list (LblI "deref") (&--> (Rho $theta (Pr $x $v) (Plug $R (Ap $deref $x)))
                                      (Rho $theta (Pr $x $v) (Plug $R $v))))
           (list (LblI "assign") (&--> (Rho $theta (Pr $x $v_1) (Plug $R (Ap $assign $x $v_2)))
                                       (Rho $theta (Pr $x $v_2) (Plug $R $v_2))))
           (list (LblM $rho_merge) (&--> (Rho $theta_1 (Rho $theta_2 $e)) (Rho $theta_1 $theta_2 $e)))
           (list (LblM $rho_lift) (: (&--> (Plug $R (Rho $theta $e)) (Rho $theta (Plug $R $e)))
                                     (Side "若" (&!= $R $hole))))))
      (MB (&::= $R (&\| $hole (Ap $R $e) (Ap $v $R) (Let $x $R $e) (Handle $R $v_1 $v_2)))))
   (P (I "异常")
      (MB (Rules
           (list (LblI "raise") (: (&--> (Plug $U (Raise $x $v)) (Raise $x $v)) (Side "若" (&!= $U $hole))))
           (list (LblI "handle") (&--> (Handle (par0 (Raise $x $v_1)) $x $v_2) (Ap $v_2 $v_1)))
           (list (LblI "reraise")
                 (: (&--> (Tab "left"
                               (list (Ap $exception (: $chi $x_1 $x_2) $in_))
                               (list (: $quad (Plug $X (Handle (par0 (Raise $x_1 $v_1)) $x_2 $v_2)))))
                          (Tab "left"
                               (list (Ap $exception (: $chi $x_1 $x_2) $in_))
                               (list (: $quad (Plug $X (Raise $x_1 $v_1))))))
                    (Side) (&!= $x_1 $x_2)))
           (list (LblI "unhandle") (&--> (Handle $v_1 $x $v_2) $v_1))
           (list (LblIs "exn" "merge") (&--> (Exn $chi_1 (Exn $chi_2 $e)) (Exn (: $chi_1 $chi_2) $e)))
           (list (LblIs "exn" "lift") (: (&--> (Plug $X (Exn $chi $e)) (Exn $chi (Plug $X $e)))
                                         (Side "若" (&!= $X $hole))))))
      (MB (Tab "right left"
               (list $U (&::= $ (&\| $hole (Ap $U $e) (Ap $v $U) (Let $x $U $e))))
               (list $X (&::= $ (&\| $hole (Ap $X $e) (Ap $v $X) (Let $x $X $e) (Handle $X $v_1 $v_2)
                                     (Rho $theta $X)))))))
   (H3 "定型")
   (P (I "函数式ML")
      (MB (Rules
           (list (Lbl "var") (: (Jd Γ $x $tau) (Side "若") $quad (&succ (app Γ $x) $tau)))
           (list (Lbl "const") (: (Jd Γ $c $tau) (Side "若") $quad (&succ (TypeOf $c) $tau)))
           (list (Lbl "Y") (Jd Γ $Ycomb (&-> (par0 (&-> (par0 (&-> $tau_1 $tau_2)) $tau_1 $tau_2)) $tau_1 $tau_2)))
           (list (Lbl "abs") (&rule (Jd (Upd Γ $x $tau_1) $e $tau_2)
                                    (Jd Γ (Lam $x $e) (&-> $tau_1 $tau_2))))
           (list (Lbl "app") (&rule (Jd Γ $e_1 (&-> $tau_1 $tau_2)) (Jd Γ $e_2 $tau_1)
                                    (Jd Γ (Ap $e_1 $e_2) $tau_2)))
           (list (Lbl* "let" "v") (&rule (Jd Γ $v $tau_1) (Jd (Upd Γ $x (Close $tau_1 Γ)) $e $tau_2)
                                         (Jd Γ (Let $x $v $e) $tau_2)))
           (list (Lbl* "let" "e") (&rule (Jd Γ $e_1 $tau_1) (Jd (Upd Γ $x (AppClose $tau_1 Γ)) $e_2 $tau_2)
                                         (&notin $e_1 $Values)
                                         (Jd Γ (Let $x $e_1 $e_2) $tau_2)))))
      (MB (Tab "right left"
               (list (&= (Close $tau Γ) (All $alpha_1..n $tau))
                     (: (Side "其中") $quad (&= $set_alpha (&setminus (FTV $tau) (FTV Γ)))))
               (list (&= (AppClose $tau Γ) (All $alpha_1..n $tau))
                     (: (Side "其中") $quad (&= $set_alpha (&cap (par0 (&setminus (FTV $tau) (FTV Γ))) $AppTypeVar)))))))
   (P (I "引用")
      (MB (Rules
           (list (Lbl "ref") (: (Jd Γ $ref (&-> $tau (Ref_ $tau))) (Side "若" $tau "是命令式的")))
           (list (Lbl "deref") (Jd Γ $deref (&-> (Ref_ $tau) $tau)))
           (list (Lbl "assign") (Jd Γ $assign (par0 (&-> (Ref_ $tau) $tau $tau))))
           (list (Lbl "rho") (&rule (Tab "left"
                                         (list (Jd $Gref $e $tau))
                                         (list (: (Jd $Gref $v_i $tau_i) (Side $tau_i "是命令式的") $quad $1<=i<=n)))
                                    (Jd Γ (Rho (Pr $x_1 $v_1) $..h (Pr $x_n $v_n) $e) $tau))))))
   (P (I "异常")
      (MB (Rules
           (list (Lbl "raise") (Jd Γ $raise (&-> (Exn_ $tau_1) $tau_1 $tau_2)))
           (list (Lbl "handle") (&rule (Jd Γ $e $tau_2)
                                       (Jd Γ (Handle $e) (&-> (Exn_ $tau_1) (par0 (&-> $tau_1 $tau_2)) $tau_2))))
           (list (Lbl "exn") (&rule (: (Jd (: (Upd Γ $x_1 (Exn_ $tau_1)) $..h (bra0 (&\|-> $x_n (Exn_ $tau_n)))) $e $tau)
                                       (Side $tau_i "是命令式的") $quad $1<=i<=n)
                                    (Jd Γ (Exn (: $x_1 $..h $x_n) $e) $tau))))))
   (H2 "参考文献")
   (Bib
    (list "Abadi, M., Cardelli, L., Pierce, B., and Plotkin, G. Dynamic typing in a statically-typed language. "
          (I "ACM Transactions on Programming Languages and Systems") " 13, 2 (1991年4月), 237&ndash;268. 先前发表于: "
          (I "Proceedings of the 16th Annual Symposium on Principles of Programming Languages") " (1989年1月), 213&ndash;227.")
    (list "Barendregt, H. P. " (I "The Lambda Calculus: Its Syntax and Semantics") ", revised ed., vol. 103 of "
          (I "Studies in Logic and the Foundations of Mathematics") ". North-Holland, Amsterdam, 1984.")
    (list "Crank, E., and Felleisen, M. Parameter-passing and the lambda calculus. "
          (I "Proceedings of the 18th Annual Symposium on Principles of Programming Languages") " (1991年1月), 233&ndash;244.")
    (list "Curry, H. B., and Feys, R. " (I "Combinatory Logic, Volume I") ". North-Holland, Amsterdam, 1958.")
    (list "Damas, L., and Milner, R. Principal type schemes for functional programs. "
          (I "Proceedings of the 9th Annual Symposium on Principles of Programming Languages") " (1982年1月), 207&ndash;212.")
    (list "Damas, L. M. M. " (I "Type Assignment in Programming Languages") ". 博士学位论文, University of Edinburgh, 1985.")
    (list "Donahue, J., and Demers, A. Data types are values. "
          (I "ACM Transactions on Programming Languages and Systems") " 7, 3 (1985年7月), 426&ndash;445.")
    (list "Duba, B. F., Harper, R., and MacQueen, D. Typing first-class continuations in ML. "
          (I "Proceedings of the 18th Annual Symposium on Principles of Programming Languages") " (1991年1月), 163&ndash;173.")
    (list "Felleisen, M. The theory and practice of first-class prompts. "
          (I "Proceedings of the 15th Annual Symposium on Principles of Programming Languages") " (1988), 180&ndash;190.")
    (list "Felleisen, M. On the expressive power of programming languages. "
          (I "Science of Computer Programming") " 17 (1991), 35&ndash;75. 初步版本见: "
          (I "Proceedings of the European Symposium on Programming, LNCS 432") " (1990), 134&ndash;151.")
    (list "Felleisen, M., and Friedman, D. P. Control operators, the SECD-machine, and the " $lambda "-calculus. 见 "
          (I "Formal Description of Programming Concepts III") ", M. Wirsing, Ed. Elsevier Science Publishers B.V. "
          "(North-Holland), Amsterdam, 1986, pp. 193&ndash;217.")
    (list "Felleisen, M., and Friedman, D. P. A syntactic theory of sequential state. "
          (I "Theoretical Computer Science") " 69, 3 (1989), 243&ndash;287. 初步版本见: "
          (I "Proceedings of the 14th Annual Symposium on Principles of Programming Languages") ", 1987, 314&ndash;325.")
    (list "Felleisen, M., Friedman, D. P., Kohlbecker, E. E., and Duba, B. A syntactic theory of sequential control. "
          (I "Theoretical Computer Science") " 52, 3 (1987), 205&ndash;237. 初步版本见: "
          (I "Proceedings of the Symposium on Logic in Computer Science") ", 1986, 131&ndash;141.")
    (list "Felleisen, M., and Hieb, R. The revised report on the syntactic theories of sequential control and state. "
          "Tech. Rep. TR-100, Rice University, 1989年6月. 将发表于: " (I "Theoretical Computer Science") ", 1992.")
    (list "Hindley, R. The principal type-scheme of an object in combinatory logic. "
          (I "Transactions of the American Mathematical Society") " 146 (1969年12月), 29&ndash;60.")
    (list "Hindley, R. J., and Seldin, J. P. " (I "Introduction to Combinators and " $lambda "-Calculus")
          ". Cambridge University Press, 1986.")
    (list "Leroy, X., and Weis, P. Polymorphic type inference and assignment. "
          (I "Proceedings of the 18th Annual Symposium on Principles of Programming Languages") " (1991年1月), 291&ndash;302.")
    (list "MacQueen, D. B., Plotkin, G., and Sethi, R. An ideal model for recursive polymorphic types. "
          (I "Proceedings of the 11th Annual Symposium on Principles of Programming Languages") " (1984年1月), 165&ndash;174.")
    (list "Mason, I., and Talcott, C. Programming, transforming, and proving with function abstractions and memories. 见 "
          (I "Proceedings of the International Conference on Automata, Languages, and Programming, LNCS 372")
          " (1989), Springer-Verlag, pp. 574&ndash;588.")
    (list "Milner, R. A theory of type polymorphism in programming. "
          (I "Journal of Computer and System Sciences") " 17 (1978), 348&ndash;375.")
    (list "Milner, R., and Tofte, M. Co-induction in relational semantics. "
          (I "Theoretical Computer Science") " 87 (1991), 209&ndash;220.")
    (list "Milner, R., and Tofte, M. " (I "Commentary on Standard ML") ". MIT Press, Cambridge, Massachusetts, 1991.")
    (list "Milner, R., Tofte, M., and Harper, R. " (I "The Definition of Standard ML")
          ". MIT Press, Cambridge, Massachusetts, 1990.")
    (list "Mitchell, J. C., and Harper, R. The essence of ML. "
          (I "Proceedings of the 15th Annual Symposium on Principles of Programming Languages") " (1988年1月), 28&ndash;46.")
    (list "Mitchell, J. C., and Plotkin, G. D. Abstract types have existential type. "
          (I "ACM Transactions on Programming Languages and Systems") " 10, 3 (1988年7月), 470&ndash;502. 亦发表于: "
          (I "Proceedings of the 11th Annual Symposium on Principles of Programming Languages") ", 1984, 37&ndash;51.")
    (list "Plotkin, G. D. Call-by-name, call-by-value and the lambda-calculus. "
          (I "Theoretical Computer Science") " 1 (1975), 125&ndash;159.")
    (list "Plotkin, G. D. A structural approach to operational semantics. Tech. Rep. DAIMI FN-19, &Aring;rhus University, 1981年9月.")
    (list "Rees, J., and Clinger, W. Revised" (Sup "3") " report on the algorithmic language Scheme. "
          (I "SIGPLAN Notices") " 21, 12 (1986年12月), 37&ndash;79.")
    (list "Reppy, J. H. " (I "Higher-order Concurrency") ". 博士学位论文, Cornell University, 1991.")
    (list "Reynolds, J. Definitional interpreters for higher order programming languages. "
          (I "ACM Conference Proceedings") " (1972), 717&ndash;740.")
    (list "Reynolds, J. C. On the relation between direct and continuation semantics. "
          (I "Proceedings of the International Conference on Automata, Languages, and Programming") " (1974), 141&ndash;156.")
    (list "Scott, D. Data types as lattices. " (I "SIAM Journal of Computing") " 3, 5 (1976), 522&ndash;586.")
    (list "Seldin, J. P. A sequent calculus for type assignment. " (I "Journal of Symbolic Logic") " 42 (1977), 11&ndash;28.")
    (list "Standard ML of New Jersey release notes (version 0.75). AT&amp;T Bell Laboratories, 1991年11月.")
    (list "Talpin, J.-P., and Jouvelot, P. The type and effect discipline. Tech. Rep. EMP-CRI A/206, "
          "Ecole des Mines de Paris, 1991年7月.")
    (list "Tofte, M. " (I "Operational Semantics and Polymorphic Type Inference") ". 博士学位论文, University of Edinburgh, 1987.")
    (list "Tofte, M. Type inference for polymorphic references. "
          (I "Information and Computation") " 89, 1 (1990年11月), 1&ndash;34.")
    (list "Wright, A. K. Typing references by effect inference. 见 "
          (I "Proceedings of the European Symposium on Programming, LNCS 582") " (1992), Springer-Verlag, pp. 473&ndash;491."))
   ))
  )
