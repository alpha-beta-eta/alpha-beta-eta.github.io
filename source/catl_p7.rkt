#lang racket
(provide catl_p7)
(require SMathML "catl_defs.rkt")
;tables are numbered globally, like figures
(define-Entry*
  (TabEntry "表" "table"))
(define Table* (global TabEntry))
;small capitals TYPES, TERMS and the arity arrow ↠
(define (Sc s) (Mi s #:attr* '((mathvariant "normal") (style "font-variant: small-caps"))))
(define $Types (Sc "Types"))
(define $Terms (Sc "Terms"))
(define $tharr (Mo "&#x21A0;"))
(define (&tharr a b) (: a $tharr b))
;judgement forms
(define $type (It "type"))
(define $ctxt (It "ctxt"))
(define $nil (bra0 $))
(define (Cx . x*) (apply Lst x*))
(define (TyJ s G) (split1 (split1 s $type) G))
(define (CtxJ G) (split1 G $ctxt))
(define (TyEq s s^ G) (split1 (&= s s^) G))
(define (Jd J G) (split1 J G))
(define (CM g G G2) (Of g (: G $->0 G2)))
(define (CMEq g g^ G G2) (Of (&= g g^) (: G $->0 G2)))
;primes
(define (Pr3 x) (^ x (Mo "&tprime;")))
(define Γ^^^ (Pr3 Γ))
(define $gamma^^ (Pr2 $gamma))
(define $gamma^^^ (Pr3 $gamma))
(define $gamma_1^ (_^ $gamma $1 $prime))
(define $gamma_2^ (_^ $gamma $2 $prime))
(define $A^^ (Pr2 $A))
(define $X^^ (Pr2 $X))
(define $sigma^^ (Pr2 $sigma))
(define $e^^ (Pr2 $e))
(define $vx (Vec $x))
(define $vx^ (Vec $x^))
;Γ_s, Γ_F
(define Γ_s (_ Γ $s))
(define Γ_F (_ Γ $F))
;example 6.1.5: the theory of categories
(define $obj (It "obj"))
(define $hom (It "hom"))
(define $Idf (It "Id"))
(define $Comp (It "Comp"))
(define (Hm a b) (appl $hom a b))
;classifying category 𝒞ℓ(Th)
(define $Cl (: $C:script (Mi "&ell;")))
(define $ClTh (app $Cl $Th))
;type-categories
(define $ltimes (Mo "&ltimes;"))
(define (Tot X A) (: X $ltimes A))
(define $star (Mo "*"))
(define (Star f) (^ f $star))
(define (PB f A) (: (Star f) A))
(define $Type (It "Type"))
(define (TypeC C X) (app (_ $Type C) X))
(define $Obj (It "Obj"))
(define (ObjC C) (_ $Obj C))
(define $dom (It "dom"))
(define (Dom f) (app $dom f))
(define (Slice C X) (: C (Mo "/") X))
(define $Ee $E:script)
(define $Cat (: $C:script (It "at")))
(define $op (Rm "op"))
(define $Cb (Bf "C"))
(define $Ab (Bf "A"))
(define $Db (Bf "D"))
(define $coprod (Mo "&coprod;"))
(define $mid (Mo "|"))
(define $amp (Mo "&amp;"))
;a commutative square; labels may be #f
(define (Square tl tr bl br top left right bottom
                #:w [w 320] #:wl [wl 140] #:wr [wr 110] #:dl [dl 13] #:dr [dr 13])
  (define x1 (+ 10 (/ wl 2)))
  (define x2 (- w 10 (/ wr 2)))
  (CD w 170
      `((a . ,(N x1 25 tl #:w wl)) (b . ,(N x2 25 tr #:w wr))
        (c . ,(N x1 145 bl #:w wl)) (d . ,(N x2 145 br #:w wr)))
      (E 'a 'b top #:side -1) (E 'a 'c left #:side 1 #:d dl)
      (E 'b 'd right #:side -1 #:d dr) (E 'c 'd bottom #:side 1)))
;a displayed diagram with an equation number on the right
(define (DiagL n d)
  (Table #:attr* '((style "width: 100%"))
         (Tr (Td #:attr* '((style "width: 12%")) "")
             (Td d)
             (Td #:attr* `((style "width: 12%; text-align: right") (id ,(format "eq-~a" n)))
                 (format "(~a)" n)))))
(define (Band s)
  (Tr (Td #:attr* '((colspan "3") (style "text-align: center; border-top: 1px solid; border-bottom: 1px solid")) s)))
(define catl_p7
  (list
   (H2. "依赖类型" #:id "sec-6")
   (P "本章考虑涉及依赖于项的类型的类型论的范畴语义. Martin-Löf类型论 (见 [Nordström "
      (Em "et al.") ", 1990]) 提供了这样一个系统的例子, Girard-Reynolds二阶" $lambda
      "演算 (见 [Girard, 1989]) 也是如此. 这里我们只考虑一个基础的例子, 即" (Ref "sec-2")
      "的代数理论的依赖类型版本. 因此, 类型和项都将从一个函数符号的签名构建起来, "
      "而这些函数符号现在既可以取值为类型, 也可以取值为项. 一旦解释清楚了与这样的"
      (Em "依赖类型代数理论")
      " {原注: Cartmell [1986] 把这样的理论称为" (Q "广义代数的") "理论.} "
      "相对应的范畴框架, 就可以系统地用它来描述任何特定的依赖类型数据类型构造子所需的范畴结构"
      -- "就像我们在" (Ref "sec-3") "中对简单类型所做的那样. 我们只考虑这方面的一个例子, 即"
      (Ref "sec-6.5") "中依赖积的范畴语义.")
   (P "为了解释依赖类型的基本框架, 人们已经提出了若干不同但相互联系的范畴结构, 见Seely [1984], "
      "Cartmell [1986], Taylor [1986], Ehrhard [1988], Streicher [1989, 1991], Hyland和Pitts [1989], "
      "Obtułowicz [1989], Curien [1989]以及Jacobs [1991]. 这反映了这样一个事实: "
      "依赖类型的范畴解释无疑比本章所解释的其他种类的范畴逻辑更加复杂. "
      "这是由于该逻辑中隐含的结构上的复杂性. 一个复杂之处在于, 一般而言, "
      "我们不仅必须考虑(同一类型的)项之间的等式的满足关系, 还必须考虑类型之间的等式的满足关系. "
      "另一个复杂之处在于, 表达式良构性的证明不能与相等性的证明分开, 而且这些证明绝不是唯一的. "
      "因此, 如果我们通过对表达式良构性的推导进行归纳来赋予表达式意义, "
      "那么就必须注意让意义不依赖于特定的推导. 早期对依赖类型的范畴语义的阐述 [Seely, 1984] "
      "倾向于掩盖这一点. 这里我们将采取一种更为小心, 但也必然更为复杂的方法, 它使用的是Cartmell的"
      (Q "带属性的范畴") "概念的一个改编版本" -- "这一概念是他在 [Cartmell, 1986] 中所用的"
      (Q "上下文范畴") "的简化版本. 带属性的范畴是配备了某些用于解释(依赖)类型的额外结构的范畴: "
      "相应地, 对于我们所用的范畴结构, 我们 (在" (Ref "e-6.3.3") "中) 采用更为简洁的术语"
      (Q "类型范畴") ".")
   (P "为了引出类型范畴的概念, 我们将反转" (Ref "sec-2") "和" (Ref "sec-4")
      "所确立的模式: 描述完句法之后, 我们将恰如" (Ref "sec-4.2")
      "那样把它组织成一个范畴, 然后看类型范畴所需的额外结构是如何出现的. "
      "接着我们给出句法在一般的类型范畴中的解释. 这一解释的可靠性 (" (Ref "e-6.4.5")
      ") 依赖于类型范畴的定义中内置的某些" (Q "严格性")
      "条件, 以避免上面提到的与判断良构性的多种证明有关的潜在困难. "
      "我们所给出的类型范畴的例子范围很广, 这表明这些严格性条件在实践中并无限制性. "
      "没有它们的话, 就必须解决相当复杂的相干问题: 见 [Curien, 1990].")
   (H3. "句法方面的考虑" #:id "sec-6.1")
   (P "我们将继续使用在" (Ref "sec-3") "开头引入的简单类型元语言, 其基本元数为"
      $Types "和" $Terms ". 我们假定给定了一个" (Em "签名") " " $Sg
      ", 它由若干集元常量组成:"
      (Ul (Li (Of $s (&tharr (^ $Terms $n) $Types)) ", 称为" $n "元的"
              (Em "取值为类型的函数符号") ";")
          (Li (Of $F (&tharr (^ $Terms $n) $Terms)) ", 称为" $n "元的"
              (Em "取值为项的函数符号")))
      "其中" $n "取遍所有的数. 于是" $Sg "上的对象语言的原始表达式"
      " {原注: 形容词" (Q "原始") "用来强调并非所有表达式都会是即将解释的技术意义上"
      (Q "良构") "的.} "
      "就是从" $Sg "中的符号和一个固定的, 可数无穷的元数为" $Terms "的元变量集合"
      (&= $Var (cur0 (&cm $v_1 $v_2 $..h)))
      "构建起来的元表达式. 特别地, " $Sg "上的原始类型是元数为" $Types "的元表达式, 而"
      $Sg "上的原始项是元数为" $Terms "的元表达式. (" (Ref "sec-2.1")
      "的代数签名还包含函数符号的类型信息. 这里相应的信息将作为依赖类型代数理论的公理的一部分给出, "
      "而不是作为其底层签名的一部分给出.) 在整个" (Ref "sec-6") "中, " $Sg
      "都表示一个上述意义下的固定的签名.")
   ((Definition #:id "e-6.1.1")
    "和以前一样, 一个" (Em "上下文") " " Γ "是一个由(变量, 类型)对组成的有限列表"
    (&= Γ (Lst (Of $x_1 $sigma_1) $..h (Of $x_n $sigma_n)))
    ", 不过现在要服从如下关于变量的条件: 对于每个" (&= $i (&cm $1 $..h $n))
    (MB (: (&sube (app $var $sigma_i) (cur0 (&cm $x_1 $..h (_ $x (&- $i $1)))))
           (Side "且") $quad
           (&!in $x_i (cur0 (&cm $x_1 $..h (_ $x (&- $i $1)))))))
    "其中" (app $var $e) "表示在表达式" $e "中出现的变量的(有限)集合. 因此, 变量" $x_i
    "是互不相同的, 并且每个类型" $sigma_i "只涉及已经在上下文中列出的变量. 上下文的记号约定与"
    (Ref "sec-2.1") "相同; 特别地, " $nil "表示空上下文.")
   (P "我们将要描述的依赖类型等式逻辑的变体包含用于推导若干不同形式的判断的规则, 这些形式列于"
      (Ref "tab-1") "中. " (Q "次要") "判断形式之所以这样称呼, 是因为模去下面给出的依赖类型等式逻辑的规则, "
      "它们事实上可以用主要形式来表达 (参见" (Ref "e-6.1.4") ").")
   ((Table* #:id "tab-1")
    "判断的形式."
    (P "(" Γ "和" Γ^ "是上下文, " $sigma "和" $sigma^ "是原始类型, " $M "和" $M^
       "是原始项, " $gamma "和" $gamma^ "是原始项的有限列表.)")
    (CTable
     #:attr* '((style "border-collapse: collapse") (cellpadding "4"))
     (Row "判断" "预期含义" "限制")
     (Band "主要形式")
     (Row (TyJ $sigma (Cx Γ)) (Span (Q $sigma "是上下文" Γ "中的良构类型"))
          (&sube (app $var $sigma) (app $var Γ)))
     (Row (InCtx $M $sigma (Cx Γ)) (Span (Q $M "是上下文" Γ "中类型为" $sigma "的良构项"))
          (&sube (appl $var $M $sigma) (app $var Γ)))
     (Row (TyEq $sigma $sigma^ (Cx Γ)) (Span (Q $sigma "和" $sigma^ "是上下文" Γ "中相等的(良构)类型"))
          (&sube (appl $var $sigma $sigma^) (app $var Γ)))
     (Row (EqCtx $M $M^ $sigma (Cx Γ))
          (Span (Q $M "和" $M^ "是上下文" Γ "中类型为" $sigma "的相等的(良构)项"))
          (&sube (appl $var $M $M^ $sigma) (app $var Γ)))
     (Band "次要形式")
     (Row (CtxJ Γ) (Span (Q Γ "是良构的上下文")) "")
     (Row (CM $gamma Γ Γ^) (Span (Q $gamma "是从" Γ "到" Γ^ "的上下文态射"))
          (&sube (app $var $gamma) (app $var Γ)))
     (Row (&= Γ Γ^) (Span (Q Γ "和" Γ^ "是相等的(良构)上下文")) (Span Γ "和" Γ^ "长度相等"))
     (Row (CMEq $gamma $gamma^ Γ Γ^) (Span (Q $gamma "和" $gamma^ "是从" Γ "到" Γ^ "的相等的上下文态射"))
          (Span (&sube (appl $var $gamma $gamma^) (app $var Γ)) ", 且" $gamma ", " $gamma^
                "和" Γ^ "长度相等"))))
   ((Definition #:id "e-6.1.2")
    "签名" $Sg "上的一个" (Em "依赖类型代数理论") " " $Th "由以下数据指定."
    (Ul (Li "对于每个取值为类型的函数符号" $s ", 一个判断"
            (MB (TyJ (app $s $vx) (Cx Γ_s)))
            "称为" $s "的" (Em "引入公理") ". 这里" $vx "是上下文" Γ_s
            "的变量的列表, 并且当" $s "的元数为" (&tharr (^ $Terms $n) $Types)
            "时, 它的长度必须为" $n ". " Γ_s "列出了" $s "可以作用于其上的参数的类型.")
        (Li "对于每个取值为项的函数符号" $F ", 一个判断"
            (MB (InCtx (app $F $vx) $sigma_F (Cx Γ_F)))
            "称为" $F "的" (Em "引入公理") ". 同样, " $vx "是上下文" Γ_F
            "的变量的列表, 并且当" $F "的元数为" (&tharr (^ $Terms $n) $Terms)
            "时, 它的长度必须为" $n ". " Γ_F "列出了" $F "可以作用于其上的参数的类型, 而"
            $sigma_F "给出结果的类型 (它可以依赖于这些参数).")
        (Li "一集形如" (EqCtx $M $M^ $sigma (Cx Γ)) "的判断, 称为" $Th "的"
            (Em "项等式公理") ".")
        (Li "一集形如" (TyEq $sigma $sigma^ (Cx Γ)) "的判断, 称为" $Th "的"
            (Em "类型等式公理") ".")))
   (P "给定这样一个理论, " $Th "的" (Em "定理") "就是可以用" (Ref "fig-9") "和"
      (Ref "fig-10") "所示的规则证明的判断. 在这些规则中, " $vx "是上下文" Γ
      "的变量的列表, " $vx^ "是上下文" Γ^ "的变量的列表; 并且假设"
      (&= $gamma (Lst $M_1 $..h $M_n)) "且" (&= $vx (Lst $x_1 $..h $x_n)) ", 那么"
      (Subst $sigma $gamma $vx) "表示在类型" $sigma "中同时把变量" $x_i "代换为项" $M_i
      "的结果. 阅读这些规则时, 不应忘记我们只考虑良构的上下文, 即满足" (Ref "e-6.1.1")
      "中提到的关于变量的条件的上下文. 因此, 例如在推导" (Cx Γ (Of $x $sigma))
      "的规则中, " $x "必然不同于" Γ "中的变量.")
   ((Figure* #:id "fig-9")
    "一般规则."
    (Center "上下文")
    (MB (split8 (Rule (CtxJ $nil))
                (Rule (TyJ $sigma (Cx Γ)) (CtxJ (Cx Γ (Of $x $sigma))))))
    (MB (split8 (Rule (&= $nil $nil))
                (Rule (&= Γ Γ^) (TyEq $sigma (Subst $sigma^ $vx $vx^) (Cx Γ))
                      (&= (Cx Γ (Of $x $sigma)) (Cx Γ^ (Of $x^ $sigma^))))))
    (Center "类型")
    (MB (split8 (Rule (TyJ $sigma (Cx Γ)) (TyEq $sigma $sigma (Cx Γ)))
                (Rule (TyEq $sigma $sigma^ (Cx Γ)) (TyEq $sigma^ $sigma (Cx Γ)))
                (Rule (TyEq $sigma $sigma^ (Cx Γ)) (TyEq $sigma^ $sigma^^ (Cx Γ))
                      (TyEq $sigma $sigma^^ (Cx Γ)))))
    (MB (split8 (Rule (CM $gamma Γ^ Γ) (TyJ $sigma (Cx Γ))
                      (TyJ (Subst $sigma $gamma $vx) (Cx Γ^)))
                (Rule (CMEq $gamma $gamma^ Γ^ Γ) (TyEq $sigma $sigma^ (Cx Γ))
                      (TyEq (Subst $sigma $gamma $vx) (Subst $sigma^ $gamma^ $vx) (Cx Γ^)))))
    (Center "项")
    (MB (split8 (Rule (CtxJ (Cx Γ (Of $x $sigma) Γ^))
                      (InCtx $x $sigma (Cx Γ (Of $x $sigma) Γ^)))
                (Rule (InCtx $M $sigma (Cx Γ)) (TyEq $sigma $sigma^ (Cx Γ))
                      (InCtx $M $sigma^ (Cx Γ)))
                (Rule (EqCtx $M $M^ $sigma (Cx Γ)) (TyEq $sigma $sigma^ (Cx Γ))
                      (EqCtx $M $M^ $sigma^ (Cx Γ)))))
    (MB (split8 (Rule (InCtx $M $sigma (Cx Γ)) (EqCtx $M $M $sigma (Cx Γ)))
                (Rule (EqCtx $M $M^ $sigma (Cx Γ)) (EqCtx $M^ $M $sigma (Cx Γ)))
                (Rule (EqCtx $M $M^ $sigma (Cx Γ)) (EqCtx $M^ $M^^ $sigma (Cx Γ))
                      (EqCtx $M $M^^ $sigma (Cx Γ)))))
    (MB (split8 (Rule (CM $gamma Γ^ Γ) (InCtx $M $sigma (Cx Γ))
                      (InCtx (Subst $M $gamma $vx) (Subst $sigma $gamma $vx) (Cx Γ^)))
                (Rule (CMEq $gamma $gamma^ Γ^ Γ) (EqCtx $M $M^ $sigma (Cx Γ))
                      (EqCtx (Subst $M $gamma $vx) (Subst $M^ $gamma^ $vx) (Subst $sigma $gamma $vx) (Cx Γ^)))))
    (Center "上下文态射")
    (MB (split8 (Rule (CtxJ (Cx Γ)) (CM $nil Γ $nil))
                (Rule (CM $gamma Γ^ Γ) (TyJ $sigma (Cx Γ)) (InCtx $M (Subst $sigma $gamma $vx) (Cx Γ^))
                      (CM (Lst $gamma $M) Γ^ (Cx Γ (Of $x $sigma))))))
    (MB (split8 (Rule (CtxJ (Cx Γ)) (CMEq $nil $nil Γ $nil))
                (Rule (CMEq $gamma $gamma^ Γ^ Γ) (TyJ $sigma (Cx Γ))
                      (EqCtx $M $M^ (Subst $sigma $gamma $vx) (Cx Γ^))
                      (CMEq (Lst $gamma $M) (Lst $gamma^ $M^) Γ^ (Cx Γ (Of $x $sigma)))))))
   ((Figure* #:id "fig-10")
    "关于公理的规则."
    (MB (Lines
         (: (Rule (CtxJ Γ_s) (TyJ (app $s $vx) (Cx Γ_s)))
            (Side "(" $s "有引入公理" (TyJ (app $s $vx) (Cx Γ_s)) ")"))
         (: (Rule (TyJ $sigma_F (Cx Γ_F)) (InCtx (app $F $vx) $sigma_F (Cx Γ_F)))
            (Side "(" $F "有引入公理" (InCtx (app $F $vx) $sigma_F (Cx Γ_F)) ")"))
         (: (Rule (InCtx $M $sigma (Cx Γ)) (InCtx $M^ $sigma (Cx Γ)) (EqCtx $M $M^ $sigma (Cx Γ)))
            (Side "(" (EqCtx $M $M^ $sigma (Cx Γ)) "是一条项等式公理)"))
         (: (Rule (TyJ $sigma (Cx Γ)) (TyJ $sigma^ (Cx Γ)) (TyEq $sigma $sigma^ (Cx Γ)))
            (Side "(" (TyEq $sigma $sigma^ (Cx Γ)) "是一条类型等式公理)."))))
    "{译注: 原文第二条规则的结论写作" (Of (app $F $vx) $sigma_F) ", 漏掉了上下文"
    (Cx Γ_F) ", 这里已补上.}")
   (P (Ref "fig-9") "中的规则是依赖类型等式逻辑的一般规则, 而" (Ref "fig-10")
      "中的规则与" $Th "的特定公理有关. 注意, 这些使用" $Th
      "的公理的规则确实带有前提: 如果这样一条规则的前提永远不能满足, 那么我们就永远无法使用这条公理.")
   ((Definition #:id "e-6.1.3")
    "如果引入公理的那些规则的所有前提都可以从" (Ref "fig-9") "和" (Ref "fig-10")
    "中的规则证明, 那么我们就说依赖类型代数理论" $Th "是" (Em "良构的")
    ". (在这种情况下, 每条公理确实都是" $Th "的定理.)")
   ((Remark #:id "e-6.1.4")
    "在依赖类型理论的表述中, 判断形式" (Q (CM $gamma Γ Γ^))
    "通常并不明确给出. 我们之所以选择让它成为一种" (Q "一等")
    "判断形式, 是因为它使得代换规则的表述在概念上清晰而简洁, 并且因为它将在下一节中"
    "依赖类型代数理论的分类范畴的定义里扮演关键角色. 不过, 从" (Ref "fig-9")
    "中的规则很容易看出, " (Em "这种判断形式, 连同形式" (Q (CMEq $gamma $gamma^ Γ Γ^)) ", "
    (Q (CtxJ Γ)) "和" (Q (&= Γ Γ^)) ", 都等价于形式" (Q (TyJ $sigma (Cx Γ))) ", "
    (Q (InCtx $M $sigma (Cx Γ))) ", " (Q (TyEq $sigma $sigma^ (Cx Γ))) "和"
    (Q (EqCtx $M $M^ $sigma (Cx Γ))) "的实例的有限合取") ".")
   ((Example #:id "e-6.1.5")
    "范畴的理论提供了一个良构的依赖类型代数理论的例子. 其底层签名为:"
    (MB (Tab "right center left"
             (list $obj $: $Types)
             (list $hom $: (&-> (^ $Terms $2) $Types))
             (list $Idf $: (&-> $Terms $Terms))
             (list $Comp $: (: (&-> (^ $Terms (Mn "5")) $Terms) (Mo ".")))))
    "公理如下"
    (MB (Lines
         (TyJ $obj $nil)
         (TyJ (Hm $x $y) (Cx (Of $x $obj) (Of $y $obj)))
         (InCtx (app $Idf $x) (Hm $x $x) (Cx (Of $x $obj)))
         (InCtx (appl $Comp $x $y $z $f $g) (Hm $x $z) (Cx Γ))))
    (MB (EqCtx (appl $Comp $x $x $y (app $Idf $x) $f) $f (Hm $x $y)
               (Cx (Of $x $obj) (Of $y $obj) (Of $f (Hm $x $y)))))
    (MB (EqCtx (appl $Comp $x $y $y $f (app $Idf $y)) $f (Hm $x $y)
               (Cx (Of $x $obj) (Of $y $obj) (Of $f (Hm $x $y)))))
    (MB (Lines
         (: (appl $Comp $x $y $w $f (appl $Comp $y $z $w $g $h)) $=)
         (Ind 2 (split1 (Of (appl $Comp $x $z $w (appl $Comp $x $y $z $f $g) $h) (Hm $x $w))
                        (Cx Δ)))))
    "其中"
    (MB (Tab "right center left"
             (list Γ $def= (Lst (Of $x $obj) (Of $y $obj) (Of $z $obj) (Of $f (Hm $x $y)) (Of $g (Hm $y $z))))
             (list Δ $def= (: (brac (Tab "left"
                                         (list (: (&cm (Of $x $obj) (Of $y $obj) (Of $z $obj) (Of $w $obj)) (Mo ",")))
                                         (list (Ind 1 (&cm (Of $f (Hm $x $y)) (Of $g (Hm $y $z)) (Of $h (Hm $z $w)))))))
                              (Mo ".")))))
    "从这个例子显然可以看出, 函数符号的引入公理 (比如" $Comp
    "的引入公理) 中的形式要求, 即上下文中的所有变量都要作为函数的参数显式地出现, 与非形式的实践并不一致. "
    "关于这个问题的讨论, 见 [Cartmell, 1986, Section 10].")
   ((Remark #:id "e-6.1.6")
    (B "[代换与弱化] ") "一条沿上下文态射进行代换的一般规则可以从" (Ref "fig-9") "和"
    (Ref "fig-10") "中的规则推导出来, 即:"
    (EqL "6.1" (: (Rule (CM $gamma Γ^ Γ) (Jd $J (Cx Γ)) (Jd (Subst $J $gamma $vx) (Cx Γ^))) (Mo ".")))
    "其中" $J "是四种形式" (Q (split1 $e $type)) ", " (Q (&= $e $e^)) ", " (Q (Of $e $e^))
    "或" (Q (Of (&= $e $e^) $e^^)) "之一, 而" $vx "是" Γ "中的变量的列表."
    " {译注: 原文此处写作" (Q (Vec $y) "是" Γ^ "中的变量的列表")
    ", 但规则中代换的是" Γ "的变量" $vx ", 应为笔误.} "
    "它的一个特殊情形是弱化上下文的一般导出规则:"
    (EqL "6.2" (: (Rule (TyJ $sigma (Cx Γ)) (Jd $J (Cx Γ Γ^)) (Jd $J (Cx Γ (Of $x $sigma) Γ^))) (Mo ".")))
    (Ref "fig-9") "中的代换规则还有一些特殊情形, 它们与简单类型等式逻辑的代换规则"
    (EqRef "2.9") "更为接近, 即:"
    (EqRows
     (list "6.3" (Rule (EqCtx $M $M^ $sigma (Cx Γ)) (EqCtx $N $N^ $tau (Cx Γ (Of $x $sigma) Γ^))
                       (EqCtx (Subst $N $M $x) (Subst $N^ $M^ $x) (Subst $tau $M $x)
                              (Cx Γ (Subst Γ^ $M $x)))))
     (list "6.4" (: (Rule (EqCtx $M $M^ $sigma (Cx Γ)) (TyEq $tau $tau^ (Cx Γ (Of $x $sigma) Γ^))
                          (TyEq (Subst $tau $M $x) (Subst $tau^ $M^ $x) (Cx Γ (Subst Γ^ $M $x))))
                    (Mo ".")))))
   (H3. "理论的分类范畴" #:id "sec-6.2")
   (P "现在我们要从依赖类型代数理论" $Th "的句法构造出一个范畴" $ClTh
      ". 事实上, 这一构造本质上与" (Ref "sec-4.2") "中的完全一样. 更准确地说, "
      "那一节中的构造是这里给出的构造在理论只有0元的取值为类型的函数符号时的特殊情形.")
   (P "关于作为" $Th "的定理的判断, 我们将使用以下术语. 如果判断" (CtxJ (Cx Γ)) "是" $Th
      "的定理, 就说" Γ "是一个" (Em $Th "-上下文") "; 如果判断" (&= Γ Γ^) "是" $Th
      "的定理, 就说" $Th "-上下文" Γ "和" Γ^ "是" (Em $Th "-可证相等的") "; 如果判断"
      (CM $gamma Γ Γ^) "是" $Th "的定理, 就说" (CM $gamma Γ Γ^) "是一个"
      (Em $Th "-上下文的态射") "; 最后, 如果" (CMEq $gamma $gamma^ Γ Γ^) "是" $Th
      "的定理, 就说两个" $Th "-上下文态射是" (Em $Th "-可证相等的") ".")
   (P (I $ClTh "的对象. ") "分类范畴的对象的全体是" $Th "-上下文的集合关于"
      $Th "-可证相等这一等价关系的商. 这个定义是有意义的, 因为下面的规则可以从"
      (Ref "fig-9") "和" (Ref "fig-10") "中的规则推导出来."
      (MB (: (split8 (Rule (CtxJ Γ) (&= Γ Γ))
                     (Rule (&= Γ Γ^) (&= Γ^ Γ))
                     (Rule (&= Γ Γ^) (&= Γ^ Γ^^) (&= Γ Γ^^)))
             (Mo ".")))
      "我们一般不在记号上区分一个" $Th "-上下文和它所确定的" $ClTh "的对象.")
   (P (I $ClTh "的态射. ") "给定" $ClTh "中的两个对象, 比方说由" $Th "-上下文" Γ
      "和" Γ^ "所代表, 在分类范畴中从第一个对象到第二个对象的态射的全体就是" $Th
      "-上下文态射" (: Γ $->0 Γ^) "的集合关于" $Th
      "-可证相等这一等价关系的商. 这个定义是有意义的, 因为下面的规则可以从"
      (Ref "fig-9") "和" (Ref "fig-10") "中的规则推导出来."
      (MB (Rule (&= Γ Γ^) (CM $gamma Γ^ Γ^^) (&= Γ^^ Γ^^^) (CM $gamma Γ Γ^^^)))
      (MB (split8 (Rule (CM $gamma Γ Γ^) (CMEq $gamma $gamma Γ Γ^))
                  (Rule (CMEq $gamma $gamma^ Γ Γ^) (CMEq $gamma^ $gamma Γ Γ^))))
      (MB (: (Rule (CMEq $gamma $gamma^ Γ Γ^) (CMEq $gamma^ $gamma^^ Γ Γ^) (CMEq $gamma $gamma^^ Γ Γ^))
             (Mo ".")))
      "我们一般不在记号上区分一个" $Th "-上下文态射和它所确定的" $ClTh "的态射.")
   (P (I $ClTh "中的复合. ") "给定上下文态射" (CM $gamma Γ Γ^) "和" (CM $gamma^ Γ^ Γ^^)
      ", 比方说" (&= $gamma^ (Lst $N_1 $..h $N_m)) "且" (&= (app $var Γ^) $vx^)
      ", 恰如" (Ref "sec-4.2") "中那样定义" (Em "复合") " " (CM (&compose $gamma^ $gamma) Γ Γ^^)
      ", 即:"
      (MB (: (&def= (&compose $gamma^ $gamma)
                    (Lst (Subst $N_1 $gamma $vx^) $..h (Subst $N_m $gamma $vx^)))
             (Mo ".")))
      (Ref "e-6.1.6") "中提到的关于代换的导出规则可以用来证明下面这些关于复合的导出规则是成立的."
      (MB (Rule (CM $gamma Γ Γ^) (CM $gamma^ Γ^ Γ^^) (CM (&compose $gamma^ $gamma) Γ Γ^^)))
      (MB (Rule (CMEq $gamma_1 $gamma_2 Γ Γ^) (CMEq $gamma_1^ $gamma_2^ Γ^ Γ^^)
                (CMEq (&compose $gamma_1^ $gamma_1) (&compose $gamma_2^ $gamma_2) Γ Γ^^)))
      (MB (: (Rule (CM $gamma Γ Γ^) (CM $gamma^ Γ^ Γ^^) (CM $gamma^^ Γ^^ Γ^^^)
                   (CMEq (&compose $gamma^^ (@ (&compose $gamma^ $gamma)))
                         (&compose (@ (&compose $gamma^^ $gamma^)) $gamma) Γ Γ^^^))
             (Mo ".")))
      "由这些规则可知, 分类范畴的态射上诱导出了一个良定义的, 满足结合律的复合运算. "
      "这一复合的恒等态射由" (Em "恒等上下文态射") " " (CM (Id Γ) Γ Γ)
      "诱导, 它们恰如" (Ref "sec-4.2") "中那样定义:"
      (MB (&def= (Id Γ) (Lst $x_1 $..h $x_n)))
      "其中" (&cm $x_1 $..h $x_n) "是" Γ "中列出的变量. 这些上下文态射确实在" $ClTh
      "中诱导出复合的单位元, 因为下面的规则是可推导的."
      (MB (split8 (Rule (CtxJ Γ) (CM (Id Γ) Γ Γ))
                  (Rule (&= Γ Γ^) (CMEq (Id Γ) (Id Γ^) Γ Γ))))
      (MB (: (split8 (Rule (CM $gamma Γ Γ^) (CMEq (&compose $gamma (Id Γ)) $gamma Γ Γ^))
                     (Rule (CM $gamma Γ Γ^) (CMEq (&compose (Id Γ^) $gamma) $gamma Γ Γ^)))
             (Mo "."))))
   (P "这就完成了" $ClTh "作为一个范畴的定义. 现在我们转而考察它具有哪些额外的范畴结构.")
   (H3. "类型范畴" #:id "sec-6.3")
   (P "对于简单类型代数理论, 我们在" (Ref "sec-4")
      "中看到, 相应的分类范畴上的相关范畴结构是有限积. 这里事实证明它是更一般的"
      " {原注: 因为有限积可以由拉回和终对象构造出来.} "
      "性质, 即拥有一个终对象和" (Em "某些") "拉回. 为了解释是哪些拉回, 我们要在" $Th
      "的分类范畴中识别出一类特殊的态射.")
   ((Definition #:id "e-6.3.1")
    "如果" Γ "是一个" $Th "-上下文, 那么" $ClTh "中" (Em Γ "-索引类型")
    "的全体定义为满足" (TyJ $sigma (Cx Γ)) "是" $Th "的定理的类型" $sigma
    "的集合关于如下等价关系的商: " $sigma "和" $sigma^ "等同当且仅当"
    (TyEq $sigma $sigma^ (Cx Γ)) "是" $Th "的定理. 和往常一样, 我们不在记号上区分"
    $sigma "和它所确定的" Γ "-索引类型. 每个这样的" Γ "-索引类型都有一个与之相关联的"
    (Em "投影态射") ", 由如下上下文态射代表"
    (MB (: (&def= (_ $pi $sigma) (Of (Lst $x_1 $..h $x_n) (: (Cx Γ (Of $x $sigma)) $->0 Γ)))
           (Mo ".")))
    "这里" (&cm $x_1 $..h $x_n) "是" Γ "中列出的变量, 而" $x "是任意另一个变量. 注意, "
    (Cx Γ (Of $x $sigma)) "所代表的" $ClTh "中的对象和" (_ $pi $sigma)
    "所代表的态射都与具体选择哪个变量" $x "无关.")
   ((Lemma #:id "e-6.3.2")
    "给定" $ClTh "中的态射" (Arr $gamma Γ^ Γ) "和一个由" $sigma "代表的" Γ "-索引类型, 那么"
    (Square (Cx Γ^ (Of $y (Subst $sigma $gamma $vx))) (Cx Γ (Of $x $sigma)) Γ^ Γ
            (Lst $gamma $y) (_ $pi (Subst $sigma $gamma $vx)) (_ $pi $sigma) $gamma
            #:dl 38 #:dr 18)
    "是" $ClTh "中的一个拉回方块.")
   ((proof)
    "假设给定了" $ClTh "中的" (CM $gamma^ Γ^^ Γ^) "和" (CM $gamma^^ Γ^^ (Cx Γ (Of $x $sigma)))
    ", 满足" (CMEq (&compose $gamma $gamma^) (&compose (_ $pi $sigma) $gamma^^) Γ^^ Γ)
    ". 我们要证明存在唯一的态射" (CM $delta Γ^^ (Cx Γ^ (Of $x^ (Subst $sigma $gamma $vx))))
    ", 满足" (CMEq (&compose (_ $pi (Subst $sigma $gamma $vx)) $delta) $gamma^ Γ^^ Γ^) "和"
    (CMEq (&compose (Lst $gamma $x^) $delta) $gamma^^ Γ^^ (Cx Γ (Of $x $sigma))) ". "
    "由于" (CMEq (&compose $gamma $gamma^) (&compose (_ $pi $sigma) $gamma^^) Γ^^ Γ)
    ", 项的列表" $gamma^^ "必然具有" (Lst (&compose $gamma $gamma^) $N) "的形式, 其中项"
    $N "使得" (InCtx $N (Subst $sigma (&compose $gamma $gamma^) $vx) (Cx Γ^^)) "是" $Th
    "的定理. 由于" (&= (Subst $sigma (&compose $gamma $gamma^) $vx) (Subst $sigma $gamma $vx $gamma^ $vx^))
    " (其中" $vx^ "是" Γ^ "中的变量的列表), 我们得到一个态射"
    (MB (&def= $delta (CM (Lst $gamma^ $N) Γ^^ (Cx Γ^ (Of $x^ (Subst $sigma $gamma $vx))))))
    "满足"
    (MB (Calc (list (&compose (Lst $gamma $x^) $delta) (&compose (Lst $gamma $x^) (Lst $gamma^ $N)))
              (list #f (Lst (&compose $gamma $gamma^) $N))
              (list #f $gamma^^)))
    "以及"
    (MB (Calc (list (&compose (_ $pi (Subst $sigma $gamma $vx)) $delta)
                    (&compose (Lst $vx^) (Lst $gamma^ $N)))
              (list #f $gamma^)))
    "这正是所要求的. 如果" (CM $delta^ Γ^^ (Cx Γ^ (Of $x^ (Subst $sigma $gamma $vx))))
    "是任何另一个这样的态射, 那么由要求" (&= (&compose (_ $pi (Subst $sigma $gamma $vx)) $delta^) $gamma^)
    "可以得出列表" $delta^ "具有" (Lst $gamma^ $N^) "的形式; 再由要求"
    (&= (&compose (Lst $gamma $x^) $delta^) $gamma^^) "进一步可以得出"
    (MB (EqCtx $N^ $N (Subst $sigma $gamma $vx $gamma^ $vx^) (Cx Γ^^)))
    "是" $Th "的定理, 从而" (CMEq $delta^ $delta Γ^^ (Cx Γ^ (Of $x^ (Subst $sigma $gamma $vx))))
    ".")
   (P "上面的引理引出了下面的定义, 它本质上就是Cartmell (未发表的) " (Q "带属性的范畴") "概念.")
   ((Definition #:id "e-6.3.3")
    "一个" (Em "类型范畴") " " $Cc "是一个拥有终对象" $one "并配备了如下结构的范畴:"
    (Ul (Li "对于" $Cc "中的每个对象" $X ", 一个类" (TypeC $Cc $X) ", 其元素称为" $Cc "中的"
            (Em $X "-索引类型") ".")
        (Li "对于" $Cc "中的每个对象" $X ", 一些运算, 它们给每个" $X "-索引类型" $A
            "指派一个对象" (Tot $X $A) ", 称为" $A "的" (Em "全对象") ", 以及一个态射"
            (MB (Arr (_ $pi $A) (Tot $X $A) $X))
            "称为" $A "的" (Em "投影态射") ".")
        (Li "对于" $Cc "中的每个态射" (Arr $f $Y $X) ", 一个运算, 它给每个" $X "-索引类型" $A
            "指派一个" $Y "-索引类型" (PB $f $A) ", 称为" (Em $A "沿" $f "的拉回")
            " {译注: 原文此处写作" (Q "along " $X) ", 应为笔误.} "
            ", 以及一个态射" (Arr (Tot $f $A) (Tot $Y (PB $f $A)) (Tot $X $A))
            ", 使得下图是范畴" $Cc "中的一个拉回方块."
            (DiagL "6.5" (Square (Tot $Y (PB $f $A)) (Tot $X $A) $Y $X
                                 (Tot $f $A) (_ $pi (PB $f $A)) (_ $pi $A) $f
                                 #:w 300 #:wl 100 #:wr 80 #:dl 22))
            "此外, 这些运算还要服从如下" (Em "严格性条件") ":"
            (MB (: (&= (PB (Id $X) $A) $A) (Side "且") $quad
                   (&= (Tot (Id $X) $A) (Id (Tot $X $A)))))
            (MB (: (&= (PB $g (@ (PB $f $A))) (PB (@ (&compose $f $g)) $A)) (Side "且") $quad
                   (&= (&compose (@ (Tot $f $A)) (@ (Tot $g (PB $f $A))))
                       (Tot (@ (&compose $f $g)) $A))
                   (Mo "."))))))
   ((Notation #:id "e-6.3.4")
    "如果" $Cc "是一个类型范畴而" $X "是一个" $Cc "-对象, 那么和往常一样, " (Slice $Cc $X)
    "表示" (Em "切片范畴") ", 其对象是陪域为" $X "的" $Cc "-态射"
    (Arr $f (Dom $f) $X) ", 其态射" (&--> $f $f^) "是满足" (&= (&compose $f^ $g) $f)
    "的" $Cc "-态射" (Arr $g (Dom $f) (Dom $f^)) ". " (Slice $Cc $X)
    "中的恒等态射和复合继承自" $Cc "中的恒等态射和复合. 注意, 对于每个"
    (&in $A (TypeC $Cc $X)) ", 投影态射" (_ $pi $A) "都是切片范畴" (Slice $Cc $X)
    "中的一个对象. 因此, 通过把态射" (&--> $A $A^) "取为" (Slice $Cc $X) "-态射"
    (&--> (_ $pi $A) (_ $pi $A^)) " (恒等态射和复合继承自" (Slice $Cc $X) "), 我们可以把"
    (TypeC $Cc $X) "做成一个范畴 (等价于" (Slice $Cc $X) "的一个满子范畴).")
   ((Proposition #:id "e-6.3.5")
    "依赖类型代数理论" $Th "的分类范畴" $ClTh "是一个类型范畴.")
   ((proof)
    "我们在" (Ref "e-6.3.1") "中为" $ClTh "确定了索引类型和相应投影态射的概念, 并在"
    (Ref "e-6.3.2") "中验证了所要求的形式" (EqRef "6.5") "的拉回方块的存在性. "
    (Ref "e-6.3.3") "中的" (Q "严格性") "条件之所以得到满足, 是因为用项代换变量的通常性质. 最后, 注意"
    $ClTh "确实有一个终对象, 即空上下文" $nil "(的等价类).")
   (P "下面是一些" (Q "自然出现") "的类型范畴的例子.")
   ((Example #:id "e-6.3.6")
    (B "[集合] ") "由集合和函数构成的范畴" $Set "支持类型范畴的结构: 对于每个集合" $X
    ", 我们可以把" $X "-索引类型取为定义域为" $X "的取值为集合的函数. 给定这样一个函数"
    (Arr $A $X $Set) ", 相应的全集合就是无交并"
    (MB (&def= (Tot $X $A)
               (&= (: (_ $coprod (&in $x $X)) (app $A $x))
                   (cur0 (: (tu0 $x $a) $mid (&in $x $X) $amp (&in $a (app $A $x)))))))
    "其投影函数" (_ $pi $A) "由第一投影" (&\|-> (tu0 $x $a) $x) "给出.")
   (P $A "沿函数" (Arr $f $Y $X) "的拉回就是复合"
      (MB (&def= (PB $f $A) (Arr (&compose $A $f) $Y $Set)))
      "它确实给出了" $Set "中所要求的形式" (EqRef "6.5")
      "的拉回方块, 并且满足严格性条件, 其中" (Arr (Tot $f $A) (Tot $Y (PB $f $A)) (Tot $X $A))
      "等于函数" (&\|-> (tu0 $y $a) (tu0 (app $f $y) $a)) ".")
   (P "注意这个例子的如下性质, 它并不是一般的类型范畴所典型具有的: "
      (Em "在" $X "上的双射的意义下, 任何陪域为" $X "的函数" (Arr $f $Y $X)
          "都可以表示为与一个索引类型相关联的投影函数") ":"
      (MB (&= $f (par0 (: $Y (^^ $cong $i) (Tot $X $A) (^^ $--> (_ $pi $A)) $X))))
      "其中" (&= (app $A $x) (cur0 (: (&in $y $Y) $mid (&= (app $f $y) $x))))
      "且" (&= (app $i $y) (tu0 (app $f $y) $y)) ".")
   ((Example #:id "e-6.3.7")
    (B "[常值族] ") "每个有有限积的范畴" $Cc
    "都可以赋予类型范畴的结构, 其中的索引类型是" (Q "常值族") ". 对于" $Cc "中的每个对象" $X
    ", 我们定义" (TypeC $Cc $X) "为" (ObjC $Cc) ", 即" $Cc "的所有对象构成的类. 相应的运算为"
    (MB (Tab #:attr* '((columnspacing "0.3em 0.3em 3em")) "right center left left"
             (list (Tot $X $A) $def= (&c* $X $A) (Txt "(范畴积)"))
             (list (_ $pi $A) $def= (Arr $pi_1 (&c* $X $A) $X) (Txt "(第一投影)."))))
    "给定" $Cc "中的" (Arr $f $Y $X) "和" (&= (&in $A (TypeC $Cc $X)) (ObjC $Cc))
    ", 拉回得到的" $Y "-索引类型" (PB $f $A) "就是对象" $A "本身, 而态射"
    (Arr (Tot $f $A) (Tot $Y (PB $f $A)) (Tot $X $A)) "就是" (&c* $f (Id $A))
    ". 这确实给出了" $Cc "中的一个拉回方块, 即:"
    (Square (&c* $Y $A) (&c* $X $A) $Y $X (&c* $f (Id $A)) $pi_1 $pi_1 $f
            #:w 260 #:wl 80 #:wr 80)
    "并且这些拉回确实满足" (Ref "e-6.3.3") "中的严格性条件. 当一个有有限积的范畴以这种方式被视为类型范畴时, "
    (Ref "sec-2") "中给出的简单类型代数理论的范畴语义本质上就成了下面将要给出的依赖类型理论的语义的一个特殊情形.")
   ((Example #:id "e-6.3.8")
    (B "[topos] ") "下面这个例子是给熟悉" (Em "topos") "概念的读者的 (见" (Ref "sec-7")
    "中的参考文献). 我们可以如下把每个topos " $Ee "做成一个类型范畴. 首先注意" $Ee
    "确实是一个有终对象的范畴. 对于每个对象" (&in $X (ObjC $Ee)) ", 定义" (TypeC $Ee $X)
    "由所有满足" (&in $A (ObjC $Ee)) "且" (Arr $a (&c* $X $A) Ω) "的序对" (tu0 $A $a)
    "组成. 这里" Ω "表示" $Ee "的子对象分类子" (Arr $top $one Ω) "的陪域."
    " {译注: 原文此处写作" (Q "object classifier") ", 但" (Arr $top $one Ω)
    "是子对象分类子.} "
    "给定这样一个" $X "-索引类型, 全对象" (Tot $X (tu0 $A $a)) "由在" $Ee
    "中构造如下拉回方块给出:"
    (DiagL "6.6" (Square (Tot $X (tu0 $A $a)) (&c* $X $A) $one Ω
                         #f #f $a $top #:w 260 #:wl 90 #:wr 70))
    "与" (tu0 $A $a) "相关联的投影态射由复合"
    (MB (: (Of (_ $pi (tu0 $A $a)) (: (Tot $X (tu0 $A $a)) $--> (&c* $X $A) (^^ $--> $pi_1) $X))
           (Mo ".")))
    "定义. 对于任何态射" (Arr $f $Y $X) ", 定义" (PB $f (tu0 $A $a)) "为" $Y
    "-索引类型" (tu0 $A (&compose $a (@ (&c* $f (Id $A))))) ". 拉回方块" (EqRef "6.5")
    "是通过把" (&compose $a (@ (&c* $f (Id $A)))) "的相应拉回经由" (EqRef "6.6")
    "分解而得到的. 拉回方块的初等性质保证了" (Ref "e-6.3.3") "的严格性条件成立, "
    (Em "而不") "需要对" $Ee "所选定的拉回运算作任何相干性假设. 传统上, 依赖类型理论是利用topos所具有的"
    (Em "局部笛卡尔闭结构") "在topos中解释的, 在这种解释中, " $X "-索引类型的范畴" (TypeC $Ee $X)
    " (参见" (Ref "e-6.3.4") ") 就是切片范畴" (Slice $Ee $X) ": 见 [Seely, 1984]. "
    "这样选择索引类型会得到一个" (Q "非严格") "的类型范畴结构, 也就是说, " (Ref "e-6.3.3")
    "的严格性条件必须弱化, 把其中的等式换成相干同构. 这可能会给类型论的解释带来复杂性: 见 [Curien, 1990]. "
    "这里给出的把topos视为类型范畴的方法达到了严格性条件, 并且回避了相干性问题. "
    "鉴于topos对应于直觉主义高阶逻辑中的理论 (参见 [Bell, 1988], [Mac Lane and Moerdijk, 1992]), "
    "这个例子可以作为在高阶谓词逻辑中解释依赖类型理论的基础: 见 [Jacobs and Melham, 1993]. "
    "不过, Hofmann [1995] 最近指出, 利用Bénabou的一个特定构造 (用于产生与给定纤维化等价的分裂纤维化), "
    "可以给" (Em "任意") "局部笛卡尔闭范畴" $Ee "赋予一个更复杂的" $X "-索引类型概念, 使得" $Ee
    "成为一个类型范畴 (支持积类型, 和类型与恒等类型的解释), 并且" (TypeC $Ee $X) "等价于"
    (Slice $Ee $X) " (关于" $X "伪自然地).")
   ((Example #:id "e-6.3.9")
    (B "[分裂纤维化] ") "令" $Cat "表示由小范畴和函子构成的范畴. 我们可以把它变成一个类型范畴, 规定对于每个小范畴"
    $Cb ", " $Cb "-索引类型就是函子" (Arr $Ab (^ $Cb $op) $Cat) ". 相应的全范畴"
    (Tot $Cb $Ab) "由Grothendieck的一个构造给出:"
    (Ul (Li (Tot $Cb $Ab) "的一个对象是一个序对" (tu0 $X $A) ", 其中" $X "是" $Cb
            "的对象, " $A "是" (app $Ab $X) "的对象.")
        (Li (Tot $Cb $Ab) "中从" (tu0 $X $A) "到" (tu0 $X^ $A^) "的一个态射是一个序对"
            (tu0 $x $a) ", 其中" (Arr $x $X $X^) "在" $Cb "中, " (Arr $a $A (app (app $Ab $x) $A^))
            "在" (app $Ab $X) "中. 两个这样的态射" (Arr (tu0 $x $a) (tu0 $X $A) (tu0 $X^ $A^))
            "和" (Arr (tu0 $x^ $a^) (tu0 $X^ $A^) (tu0 $X^^ $A^^)) "的复合由序对"
            (tu0 (&compose $x^ $x) (&compose (app (app $Ab $x) $a^) $a))
            "给出. 对象" (tu0 $X $A) "的恒等态射由" (tu0 (Id $X) (Id $A)) "给出."))
    "投影函子" (Arr (_ $pi $Ab) (Tot $Cb $Ab) $Cb) "在对象和态射上当然都由向第一个坐标的投影给出.")
   (P "索引类型" (Arr $Ab (^ $Cb $op) $Cat) "沿函子" (Arr $F $Db $Cb) "的拉回就是把" $Ab
      "与" $F "复合 (" $F "视为函子" (&--> (^ $Db $op) (^ $Cb $op)) "). 把Grothendieck构造应用于"
      $Ab "和" (&compose $Ab $F) ", 就在范畴" $Cat "中得到一个所要求的形式的拉回方块, 其中"
      (Arr (Tot $F $Ab) (Tot $Db (@ (&compose $Ab $F))) (Tot $Cb $Ab))
      "是在对象和态射上都通过在第一个坐标上应用" $F "来作用的函子.")
   (P "把集合视为离散范畴, " (Ref "e-6.3.6") "的类型范畴与现在这个类型范畴之间有一个包含关系. "
      "与前一个例子不同, 并非" $Cat "中的每个态射都作为某个索引类型的第一投影出现. "
      "那些作为第一投影出现的态射由Grothendieck刻画, 称为" (Q "分裂Grothendieck纤维化")
      ". 顾名思义, 它们是更一般的" (Q "Grothendieck纤维化") "概念的特殊实例" --
      "后者会给出一种更一般的把" $Cat "做成类型范畴的方式, 只不过" (Ref "e-6.3.3") "中的"
      (Q "严格性") "条件不再满足. 关于Grothendieck纤维化在类型论语义中的应用的更多信息, 见 [Jacobs, 1991].")
   ))
