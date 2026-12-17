#lang racket
(provide thunk:expressive_power.html)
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
  (Figure "图" "figure"))
(define ((global E) #:id [id #f])
  (lambda html*
    (parameterize ([local-entry? #f]
                   [separate-class? #t])
      (apply (E #:id id) html*))))
(define Remark* (global Remark))
(define Figure* (global Figure))
(define (H3* #:id [id #f] . x*) (apply H3. #:switch? #f #:id id x*))
(define (Center . html*)
  (keyword-apply Div '(#:attr*) '(((style "text-align: center"))) html*))
(define (Txt . x*)
  (apply : (map (lambda (x) (if (string? x) (Mtext x) x)) x*)))
(define (Tab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define (cell x) (if (string? x) (Txt x) x))
(define (Grammar . row*)
  (apply Tab #:attr* '((columnspacing "0.5em 0.5em 3em")) "right center left left"
         (map (lambda (r) (map cell r)) row*)))
(define (Steps . row*)
  (apply Tab #:attr* '((columnspacing "0.8em 0.8em 3em")) "right center left right"
         (map (lambda (r) (map cell r)) row*)))
(define $quad (Mspace #:attr* '((width "1em"))))
(define (Side . x*) (: $quad (apply Txt x*)))
(define (Item n . x*) (apply P "(" (I n) ") " x*))
(define (FB s) (Mtext s #:attr* (quote ((mathvariant "bold")))))
(define (Lbl . x*) (apply Txt $lp0 (append x* (list $rp0))))
(define (named-div class head . x*)
  (keyword-apply Div '(#:attr*) `(((class ,class))) (B head) " " x*))
(define split1 (&split 1))
(define split3 (&split 3))
(define split16 (&split 16))
(define (It s) (Mi s #:attr* '((mathvariant "italic"))))
(define (Kw s) (Mi s #:attr* '((mathvariant "bold"))))
(define (Sf s) (Mi s #:attr* '((mathvariant "sans-serif"))))
;languages
(define $Ls $L:script)
(define $Ls^ (&prime $Ls))
(define $Ls_0 (_ $Ls $0))
(define $Ls_1 (_ $Ls $1))
(define $Ls_2 (_ $Ls $2))
(define Λ_v (_ Λ $v))
(define Λ_n (_ Λ $n))
(define Λ^t (^ Λ $t))
(define Λ^t_v (_^ Λ $v $t))
(define $Fs (Sf "F"))
(define $Fs_1 (_ $Fs $1))
(define $Fs_n (_ $Fs $n))
(define $Fs_i (_ $Fs $i))
(define $Fs* (&cm $Fs_1 $..h $Fs_n $..h))
(define $Fset (cur0 $Fs*))
(define (Ext L . F*) (: L $+ (cur0 (apply &cm F*))))
(define $setminus (Mo "&setminus;"))
(define (Minus L . F*) (: L $setminus (cur0 (apply &cm F*))))
(define $Exp (Mi "Exp"))
(define $Fm (Mi "Fm"))
(define $Thm (Mi "Thm"))
(define $fv (Mi "fv"))
(define (FV e) (app $fv e))
(define $eval (It "eval"))
(define (Eval L e) (app (_ $eval L) e))
(define (Eval0 e) (app $eval e))
(define φ (Mi "&phiv;"))
(define (Phi e) (app φ e))
(define (Ap1 f . x*) (apply appl f x*))
(define $e_a_i (_ $e $a_i))
(define $e1..ea (&cm $e_1 $..h $e_a))
(define $e1..eai (&cm $e_1 $..h $e_a_i))
(define $FiE (appl $Fs_i $e_1 $..h $e_a_i))
(define $alpha1..n (&cm $alpha_1 $..h $alpha_n))
;relations
(define (Eqv s) (_ $cong s))
(define $ncong (Mo "&ncong;"))
(define (NEqv s) (_ $ncong s))
(define $approx (Munder (Mo "&sqsub;") (Mo "&sim;")))
(define (Apx s) (_ $approx s))
(define $nsube (Mo "&nsube;"))
(define $->fin (Mo "&#8692;"))
(define $notin (Mo "&notin;"))
(define $-->* (^ $--> $*))
(define $-->+ (^ $--> $+))
(define $-->n (^ $--> $n))
(define-infix*
  (&-->* $-->*)
  (&-->+ $-->+)
  (&-->n $-->n)
  (&setminus $setminus)
  (&notin $notin)
  (&vdash $vdash)
  (&->fin $->fin))
(define $slash (Mo "/"))
(define (Subst e . p*)
  (: e (bra0 (apply &cm (let loop ((p* p*))
                           (if (null? p*) '()
                               (cons (: (car p*) $slash (cadr p*)) (loop (cddr p*)))))))))
(define (Jd A e t) (: A $vdash e $: t))
;lambda terms
(define (Pr . x*) (: $lp0 (apply : x*) $rp0))
(define $lam_v (_ $lambda $v))
(define $lam_n (_ $lambda $n))
(define $lam_vn (_ $lambda (&cm $v $n)))
(define (Lv x . e*) (: $lam_v x $. (apply : e*)))
(define (Ln x . e*) (: $lam_n x $. (apply : e*)))
(define (Lm x . e*) (: $lambda x $. (apply : e*)))
(define $Ybold (Kw "Y"))
(define $Yb_n (_ $Ybold $n))
(define $Yb_v (_ $Ybold $v))
(define $YK (Kw "YK"))
(define Ω_n (_ Ω $n))
(define Ω_v (_ Ω $v))
(define $let (Kw "let"))
(define $be (Kw "be"))
(define $in_ (Kw "in"))
(define $let_x (_ $let $x))
(define (Let x e1 e2) (split1 $let x $be e1 $in_ e2))
(define $begin (Kw "begin"))
(define $Cc (Sf "C"))
(define $wedge (Mo "&and;"))
(define $e^^ (&Prime $e))
;scheme
(define (Sx . x*) (: $lp0 (apply split1 x*) $rp0))
(define $empty-par (: $lp0 $rp0))
(define $lambda:kw (Kw "lambda"))
(define (Lam param* body) (Sx $lambda:kw (apply Sx param*) body))
(define (Thunk body) (Sx $lambda:kw $empty-par body))
(define $Bif (Kw "Bif"))
(define $Lif (Kw "Lif"))
(define $cand (Kw "cand"))
(define $callcc (Kw "call/cc"))
(define $abort (Kw "abort"))
(define $set! (Kw "set!"))
(define $letrec (Kw "letrec"))
(define $if:kw (Kw "if"))
(define $s0 (Sf "0"))
(define $s1 (Sf "1"))
(define $s2 (Sf "2"))
(define $zero? (Sf "0?"))
(define $1+ (^ (Sf "1") (Mo "+")))
(define $1- (^ (Sf "1") (Mo "&minus;")))
(define $int? (Sf "int?"))
(define $true:sf (Sf "true"))
(define $false:sf (Sf "false"))
(define $nil:sf (Sf "nil"))
(define $cons$ (Sf "cons$"))
(define $add1 (Sf "add1"))
(define (δ . x*) (apply appl $delta x*))
(define $thn (It "thn"))
(define $els (It "els"))
(define (PS x) (Span (I "PS") "(" x ")"))
(define (PSm x) (: (It "PS") $lp0 x $rp0))
(define $ps (It "ps"))
(define $Lif:sub (It "Lif"))
(define $int?:sub (It "int?"))
(define $set!:sub (It "set!"))
(define $c+a (: $c $+ $a))
(define $dagger (Mi "&dagger;"))
(define (thunk:expressive_power.html)
  (parameterize ([parameter:format-num format-num])
  (TnTmPrelude
   #:title "论编程语言的表达能力"
   #:css "styles.css"
   (H1. "论编程语言的表达能力")
   (P "Matthias Felleisen (Department of Computer Science, Rice University). "
      "原文标题为" (Q "On the Expressive Power of Programming Languages")
      ", 发表于Science of Computer Programming (1991年).")
   (P "{原注: 本研究部分地受到NSF资助CCR 89-17022以及Darpa/NSF资助CCR 87-20277的支持.}")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("expressive power / expressiveness" "表达能力 / 表达力")
     ("expressible / expressibility" "可表达的 / 可表达性")
     ("macro expressibility / macro-express" "宏可表达性 / 宏表达")
     ("weak expressibility" "弱可表达性")
     ("eliminable / eliminability" "可消去的 / 可消去性")
     ("definitional extension" "定义性扩张")
     ("conservative extension / restriction" "保守扩张 / 保守限制")
     ("phrase" "短语")
     ("programming construct / facility" "编程构造 / 编程设施")
     ("operational equivalence / approximation" "操作等价 / 操作近似")
     ("program context / meta-variable" "程序上下文 / 元变量")
     ("syntactic abstraction" "句法抽象")
     ("syntactic sugar" "句法糖")
     ("derived operator / notational abbreviation" "导出运算 / 记号缩写")
     ("language universe" "语言全域")
     ("structure-preserving" "保结构的")
     ("program-ness" "程序性")
     ("juxtaposition" "并置")
     ("evaluation context / redex / stuck" "求值上下文 / 可约式 / 卡住")
     ("non-evaluating constructor" "不求值的构造子")
     ("convergence tester" "收敛测试器")
     ("programming pattern" "编程模式")
     ("Conciseness Conjecture" "简洁性猜想")
     ("comparative schematology / program schema" "比较程序模式学 / 程序模式")
     ("full abstraction" "完全抽象")
     ("folk theorem" "民间定理"))
    'align "center")
   (H2 "摘要")
   (P "编程语言的文献中充斥着关于编程语言相对表达能力的非形式化论断, "
      "但是却没有一个框架能够将这些陈述形式化, 或者从中推导出有意思的推论. "
      "作为朝这个方向迈出的第一步, 我们发展了表达力的一个形式概念, 并研究了它的性质. "
      "为了检验这一理论, 我们分析了一些关于函数式语言的若干扩展之表达能力的广为接受的看法. "
      "基于这些结果, 我们相信我们的系统正确地刻画了许多关于表达力的非形式想法, "
      "并且它构成了在这个方向上进一步研究的基础.")
   (H2. "比较编程语言" #:id "sec-comparing")
   (P "编程语言的文献中充斥着关于编程语言表达能力的非形式化论断. "
      "这些场合下的论证通常断言某些编程构造相对于一个语言是可表达的或是不可表达的. "
      "不幸的是, 编程语言理论并没有为规定和验证这样的陈述提供一个形式框架. "
      "比较一个语言所能表示的可计算函数的集合是无用的, 因为所讨论的语言通常都是通用的; "
      "而其他的度量并不存在. 比较关系的缺失使得人们不可能从关于表达力的论断中得出任何确定的结论, "
      "也不可能用它们来客观地决定是否使用某个编程语言.")
   (P "Landin " (Cites 24) " 最早提出了发展一个比较编程语言的形式框架. "
      "他研究了编程语言与构造之间的关系, 并开始把一些构造归类为" (Q "本质的")
      ", 把另一些归类为" (Q "句法糖") ". 在Landin的意义下, 非本质构造的一个典型例子是具有第一级过程的函数式语言中的"
      $let "表达式. 它在求值一个表达式之前声明并初始化一个新的词法作用域变量. "
      "对于程序员来说, 它存在与否无关紧要, 因为"
      (MB (Txt (Let $x $v $e) "&nbsp;可以表达为&nbsp;"
               (split1 (Kw "apply") (Pr (split1 (Kw "procedure") (Pr $x) $e)) $v)) "."))
   (P "类似地, 如果一个没有goto的类Algol语言有" (Kw "while") "构造而没有" (Kw "repeat")
      "构造, 很少有程序员会认为这是一种损失. 毕竟,"
      (MB (Txt (split1 (Kw "repeat") $s (Kw "until") $e) "&nbsp;可以表达为&nbsp;"
               (split1 (: $s $\;) (Kw "while") (: $neg $e) (Kw "do") $s)) "."))
   (P "其他人, 最著名的是Reynolds " (Cites 36 37) " 以及Steele和Sussman " (Cites 40)
      ", 追随了Landin的榜样. 他们引入了语言的核心这一非形式概念, "
      "并研究了高阶函数式语言的命令式扩展的表达力. Steele和Sussman " (Cites '(40 "29"))
      " 用这样一句评论概括了这类语言特性分类背后的关键想法: "
      "许多编程构造都可以基于句法上局部的, 保持结构和行为的翻译而在一种应用式记号中得到表达, "
      "但是有些构造, 特别是控制语句和赋值, 牵涉到对程序的很大一部分进行复杂的重新表述.")
   (P "在逻辑的领域中, Kleene在他对形式系统的研究中预见了可表达的或者说" (Em "可消去的")
      "句法符号这一想法 " (Cites '(21 "§74")) ". Troelstra " (Cites '(42 "I.2"))
      " 重拾了这项工作, 并引入了进一步的精化与扩展. 粗略地说, 一个核心逻辑的保守扩张的额外符号是可消去的, "
      "如果存在一个从扩张的逻辑到其核心的翻译满足一系列条件. 其中有两个条件对我们的目的而言是重要的. "
      "第一, 这个映射在核心语言的公式上是恒等的, 并且在逻辑联结词上是同态的. "
      "第二, 如果一个公式在扩张中可证, 那么它的翻译在核心中也可证. "
      "显然, 这两个条件蕴涵了这个翻译保持公式的结构, 并且以局部的方式移除符号.")
   (P "通过把关于形式系统之间关系的这些想法改编到编程语言上, "
      "我们得到了一个确定一个编程语言是否能够表达一个编程构造的关系. "
      "更确切地说, 给定两个通用的编程语言, 它们仅相差一集编程构造"
      (cur0 (&cm $c_1 $..h $c_n))
      ", 那么这个关系成立当且仅当这些额外的构造使得较大的语言比较小的语言更富表达力. "
      "这里, " (Q "更富表达力") "的意思是, 把一个含有某个构造" $c_i
      "的出现的程序翻译到较小的语言需要对整个程序进行全局的重组. "
      "初步的分析表明, 这个表达力的度量支持文献中的许多非形式判断. "
      "此外, 我们发现表达能力的增加是以更不" (Q "直觉") "的语义等价关系为代价的. "
      "我们还讨论了将这个度量推广为任意编程语言之间的比较关系的一些尝试.")
   (P "下一章简要回顾可消去符号和定义性扩张这两个逻辑概念. "
      "在随后的几章中, 我们沿着逻辑表达力的思路提出可表达性和表达力的一个形式模型, "
      "研究它的一些性质, 并分析函数式语言的若干扩展的表达能力. "
      "更具体地说, 我们基于可表达性的概念引入我们的表达力形式框架. "
      "我们通过证明一些关于基于" $lambda "演算的语言的示例定理以及一些元定理来演示这些抽象概念. "
      "接着, 我们研究Scheme的一个理想化版本的表达力, "
      "并验证其设计背后的非形式化的表达力哲学 " (Cites 41) ". "
      "在此分析之后, 我们简要推测使用一个更富表达力的语言是如何增加编程的便利性的. "
      "最后, 我们将我们的想法与相关工作进行比较, 并讨论一些开放问题.")
   (H2. "可消去符号与定义性扩张" #:id "sec-eliminable")
   (P "比较形式系统的理论是逻辑研究中的一个边缘话题, 在大多数教科书中几乎没有它的位置. "
      "下面的简短概述总结并改编了Troelstra " (Cites '(42 "I.2"))
      " 对Kleene的工作 " (Cites 21) " 的描述.")
   (P "一个" (Em "形式系统") "是由集合构成的三元组: " (Em "表达式") ", " (Em "公式")
      "和" (Em "定理") ". 第二个集合是第一个的子集, 第三个是第二个的子集. "
      "表达式是从一些非逻辑的和逻辑的算子 (例如" (&cm $wedge $-> $<->)
      "等) 自由生成的 (在项代数的意义下). 公式的集合是表达式集合的一个递归子集, "
      "并且满足某些良构性标准. 定理的集合是公式中被形式系统定义为真的那个子集. "
      "如果" $Ls "是一个形式系统, 那么" (app $Exp $Ls) "是它的表达式集合, "
      (app $Fm $Ls) "是公式集合, " (app $Thm $Ls) "是定理集合; "
      (&vdash $Ls $t) "也意味着" $t "是" $Ls "的一个定理.")
   (P "形式系统" $Ls^ "的一个" (Em "保守扩张") $Ls
      "是这样一个形式系统, 它的表达式是" $Ls^ "上的表达式的一个超集, 由一个更丰富的算子集合生成, "
      "并且它限制在" $Ls^ "的表达式上的公式和定理恰好是" $Ls^ "的公式和定理:"
      (MB (split3 (&= (&cap (app $Fm $Ls) (app $Exp $Ls^)) (: (app $Fm $Ls^) $\;))
                  (&= (&cap (app $Thm $Ls) (app $Exp $Ls^)) (app $Thm $Ls^))) "."))
   (P "一个保守扩张" $Ls "是" $Ls^ "的一个" (Em "定义性扩张")
      ", 如果存在一个映射" (&: φ (&-> (app $Exp $Ls) (app $Exp $Ls^)))
      "满足下列条件:")
   (P (B "F1") " 对每个" (&in $f (app $Fm $Ls)) ", " (&in (Phi $f) (app $Fm $Ls^)) ";")
   (P (B "F2") " 对所有" (&in $f (app $Fm $Ls^)) ", " (&= (Phi $f) $f) ";")
   (P (B "F3") " " φ "在所有逻辑算子上都是同态的;")
   (P (B "F4") " " (&vdash $Ls $t) "当且仅当" (&vdash $Ls^ (Phi $t)) "; 以及")
   (P (B "F5") " " (&vdash $Ls (&<-> $t (Phi $t))) ".")
   (P "Kleene把那些生成扩张的形式系统的额外表达式的符号称为" (Em "可消去的") ".")
   ((Remark* #:id "rem-1")
    (B "(弱可表达性)") " Kleene原本的定义包含条件F4的一个较弱的版本"
    "{译注: 原文此处写作" (Q "Condition 3") ", 应为" (Q "Condition F4") "的笔误.} , 即"
    (P (B (: "F4" $prime)) " 如果" (&vdash $Ls $t) ", 那么" (&vdash $Ls^ (Phi $t)) ".")
    (P "基于条件F5, 假定" $<-> "的通常公理 " (Cites '(21 "§74"))
       ", 可以证明这两个定义是等价的. 正如我们将在下面的若干评注中讨论的那样, "
       "在编程语言的语境下情况并非如此. 相反, 条件" (: "F4" $prime)
       "导出了一个与之不同但相关的语言表达力概念."))
   (H2. "表达力的形式理论" #:id "sec-theory")
   (P "作为朝向编程语言表达力的形式理论的第一步, 我们把可消去符号的逻辑理论改编到编程语言的语境中. "
      "我们发展把编程语言视为形式系统的想法, 并相应地重新解释保守扩张和可消去性的概念. "
      "由于Landin, Reynolds, Steele和Sussman的工作中的许多例子不仅保持了程序的全局结构, "
      "而且保持了被变换的短语的局部结构, 我们第二步考虑一个更严格的可消去性概念. "
      "我们把这第二个概念称为" (Em "宏") "可表达性. 它满足一个额外的约束: "
      "对被消去的短语的变换总是组合式的. 在分别讨论这两个主题的两节中, "
      "我们证明关于编程构造的可消去性和不可消去性的定理, "
      "并把它们应用到一个基于" $lambda "演算的极简原型语言上. "
      "两种可表达性概念都给出了编程语言表达能力的自然的比较度量, 我们在第三节中介绍它们.")
   (H3* "可表达性" #:id "sec-expressibility")
   (P "就像形式系统一样, 编程语言是一个一般语言的子集所构成的系统. "
      "更确切地说, 一个编程语言是一集短语, 其中的一个程序子集, "
      "以及一个确定程序行为的某些方面的语义.")
   ((Definition #:id "def-language")
    "(" (I "编程语言") ") 一个" (Em "编程语言") $Ls "由以下部分组成:"
    (Ul (Li "一集" $Ls "-短语, 它是一个自由生成的抽象语法树 (或者说" (Em "项")
            ") 的集合, 基于可能无穷多个{原注: 我们假定无穷的构造子集合上有足够的结构, "
            "使得短语集合上谓词的可判定性和翻译的递归性能够得到规定. 在下面的例子中, 情况显然如此.} "
            "函数符号" (&cm $Fs $Fs_1 $..h) ", 其元数为" (&cm $a $a_1 $..h) ";")
        (Li "一集" $Ls "-程序, 它是短语集合的一个非空的递归子集; 以及")
        (Li "一个语义" (_ $eval $Ls) ", 它是" $Ls "-程序集合上的一个递归可枚举谓词. "
            "如果" (_ $eval $Ls) "对于一个程序" $P "成立, 那么这个程序" (Em "终止") "."))
    "这些函数符号被称为" (Em "编程构造") "或" (Em "编程设施") ".")
   (P (Ref "def-language") "是对许多现实编程语言的典型规范的一个抽象. "
      "大多数语言具有上下文无关的句法, 但是又通过递归的{原注: 一个值得注意的例外是标准报告 "
      (Cites 35) " 所定义的Scheme, 它只有一个递归可枚举的程序集合: "
      "一个表达式是Scheme程序当且仅当它对于其应用中所有可能的求值顺序都有相同的结果. "
      "我们认为这是一个不幸的反常, 而不是对我们的定义的一个有意思的扩展.} "
      "判定过程施加额外的上下文相关约束. 这类约束的例子有作用域{原注: 尽管大多数语言采用词法作用域, "
      (Ref "def-language") "只是通过从短语集合中递归地选出程序来体现这一事实. "
      "通过语言在一个有类型的lambda演算中的Church编码 " (Cites 7)
      " 显式地包含词法作用域结构, 是一个可行且有意思的替代方案, "
      "但它可能会导致一个略有不同的可表达性和表达力的定义.} "
      "和类型规则, 它们保证名字只在特定的文本片段中出现, 并且只取值于一个受限的值的集合.")
   (P "为了避免对编程语言的集合作出限制性的假设, 这个定义只要求语义观察程序的终止行为. "
      "由于略去了对结果的特征的任何引用, 我们可以考虑带有或不带有可观察数据的编程语言. "
      "对于具有简单输出数据 (即常量或者过程的不透明表示) 的编程语言, "
      "这个定义在许多情况下等价于一个引用程序可观察输出的定义. "
      "若要考虑具有无穷输出的语言, 例如通过命令式的输出语句或者通过潜在无穷的列表, "
      "这个定义需要作一些调整.")
   (P "最后, 上面的编程语言定义还表明, 在某种意义上, 编程语言就是一个形式系统. "
      "短语的集合对应于形式系统的表达式, 程序的集合扮演公式集合的角色, "
      "而终止的程序的集合则相当于定理的集合. 用泛代数的术语来说, "
      "表达式的集合是一个自由项代数的论域 " (Cites 5)
      "; 这个定义没有依赖于更为典型的以等式作限制的代数方法, "
      "而是使用任意的递归谓词来筛选出有意思的程序子集. "
      "与逻辑不同, 编程语言的世界中并不存在像逻辑联结词那样无处不在的构造.")
   ((Figure* #:id "fig-lambda")
    "编程语言" Λ
    (MB (Tab #:attr* '((columnspacing "1em")) "left left"
             (list (FB "短语") "")
             (list "" (Grammar (list $e $::= (: $x $\| $v $\| (Pr $e $e)) (Lbl "表达式"))
                               (list $v $::= (: (Pr (Lv $x $e)) $\| (Pr (Ln $x $e))) (Lbl "值"))))
             (list (FB "程序") "")
             (list "" (Txt $e "是一个程序当且仅当" (&= (FV $e) $empty)))
             (list "" (Txt "其中" (FV $e) "是" $e "中自由变量的集合"))
             (list (FB "语义") "")
             (list "" (Txt (Eval Λ $e) "成立当且仅当对于某个" $v "有" (&-->* $e $v)))
             (list (FB "求值上下文") "")
             (list "" (: $E $::= (: $alpha $\| (Pr (Pr (Lv $x $e)) $E) $\| (Pr $E $e))))
             (list (FB "归约步骤") "")
             (list "" (Steps (list (app $E (: (Pr (Ln $x $e)) $e^)) $--> (app $E (Subst $e $x $e^)) (Lbl $beta))
                             (list (app $E (: (Pr (Lv $x $e)) $v)) $--> (app $E (Subst $e $x $v)) (Lbl (_ $beta $v)))))
             (list "" (Txt "其中" (Subst $e $x $e^) "是将" $e "中所有自由的" $x
                           "替换为" $e^ "的不捕获变量的代换")))))
   (P "我们的编程语言的原型例子是纯" $lambda "演算的语言" Λ " " (Cites 3)
      "的一个变体. " (Ref "fig-lambda") "总结了它的 (具体) 句法和语义. "
      "为了在本章稍后比较按值调用过程和按名调用过程的表达力, 我们给" Λ "扩充一个新的构造子"
      $lam_v ", 并把" $lambda "重命名为" $lam_n ". 更具体地说, " Λ (Em "-短语")
      "由一个变量 (0元构造子) 的集合" (cur0 (&cm $x $y $z $..h))
      "以及两族一元构造子 (每个变量" $x "各一个): "
      (&: (: $lam_v $x) (&--> (It "term") (It "term"))) " (按值调用抽象), "
      (&: (: $lam_n $x) (&--> (It "term") (It "term"))) " (按名调用抽象), "
      "以及一个二元构造子" (&: $d* (&--> (&c* (It "term") (It "term")) (It "term")))
      " (并置) 生成. 下面, " $lam_v "和" $lam_n "表示" (Em "所有") $lambda
      "-构造子的集合. 为了可读性, 我们对" Λ "-项使用具体句法, 并采用" $lambda
      "演算关于其使用的传统约定 " (Cites 3) ".")
   (P "构造子" (: $lam_v $x) "和" (: $lam_n $x) "在它们的项参数中绑定变量" $x
      ". 表达式" $e "中" (Em "自由") "变量的集合" (FV $e) "是在" $e
      "中出现且未被绑定的变量的集合. 如果一个" Λ "-项中的所有变量都是被绑定的, 那么这个项是"
      (Em "封闭的") ". " Λ (Em "-程序") "的集合是封闭短语的集合, "
      "也就是说, 只有一个递归约束将程序与任意短语区分开来.")
   (P Λ "的操作语义反映了诸如" (Span #:attr* '((style "font-variant: small-caps")) "Iswim")
      ", ML和Scheme这样的现实编程语言的语义 " (Cites 34)
      ".{原注: 和通常一样, 这个操作语义与" $lambda "演算的等式理论只有很遥远的联系.} "
      (Ref "fig-lambda") "中语义的规范遵循可扩展操作语义的风格 " (Cites 8 10)
      ", 它很容易改编到下一章中" Λ "的命令式扩展上. 一次求值是程序上的一个按照正规序策略进行的归约步骤序列. "
      "如果程序是一个值 (一个抽象), 那么求值停止. 否则, 归约函数 (唯一地) 把程序分解为一个求值上下文, "
      "也就是一个带有洞 (" $alpha ") 的项, 以及一个可约式, 也就是洞的内容. "
      "一个可约式要么是一个按名调用抽象对一个任意表达式的应用 (" $beta
      "), 要么是一个按值调用抽象对一个值的应用 (" (_ $beta $v) "). 在任一情况下, 归约函数都将可约式"
      (Pr (Pr (Lm $x $b)) $a) "替换为过程体的一个新版本" (Subst $b $x $a)
      ". 然后求值过程重新开始.")
   (P "把标准归约过程概括为程序上的一个谓词, 就得到了" Λ "的操作语义. "
      "一些有用的短语例子是按名调用和按值调用的不动点算子, 它们使得函数的递归定义成为可能:"
      (MB (&= $Yb_n (Pr (Ln $f (Pr (Ln $x $f (Pr $x $x))) (Pr (Ln $x $f (Pr $x $x)))))))
      "以及"
      (MB (&= $Yb_v (Pr (Lv (: $f $x) (Pr (Lv $g $g $g)) (Pr (Lv $x $f (Pr (Lv $x (Pr $g $g) $x)))) $x))) ".")
      "两个简单的发散程序是" (&= Ω_n (: $Yb_n (Pr (Ln $x $x)))) "和"
      (&= Ω_v (: $Yb_v (Pr (Lv (: $x $y) $x $y)) (Pr (Lv $x $x)))) ".")
   (P "为了说明句法约束对程序的影响, 我们还定义" Λ^t ", 它是" Λ "的一个有类型的变体. "
      Λ^t "具有与" Λ "相同的短语集合, 但使用一个类型检查算法来筛选出有效的程序. "
      "一个" Λ^t "程序不仅是封闭的, 而且还能按照" (Ref "fig-lambda-t")
      "中的类型推断系统被类型化为一个整数或者一个整数上的高阶泛函. "
      "从Milner " (Cites 27) " 关于多态的开创性工作很容易得出, 可类型化性对于" Λ^t
      "是一个递归谓词. " Λ^t "-程序的语义与它们的无类型对应物相同.")
   ((Figure* #:id "fig-lambda-t")
    Λ^t
    (MB (Tab #:attr* '((columnspacing "1em")) "left left"
             (list (FB "程序") "")
             (list "" (Txt $e "是一个程序当且仅当它是封闭的并且" (Jd $empty $e $tau)))
             (list (FB "类型") "")
             (list "" (: $tau $::= (: $iota $\| (&--> $tau $tau))))
             (list (FB "类型断言") "")
             (list "" (Txt (&: $A (&->fin (It "Variables") (It "Types"))) $quad "(有穷函数)"))
             (list "" (Txt "其中" (split3 (&= (app (Subst $A $x $tau) $x) $tau)
                                          (&= (app (Subst $A $x $tau) $y) (app $A $y)))
                           $quad "(函数更新)"))
             (list (FB "类型推断") "")
             (list "" (split16 (Txt (Jd $A $x $tau) "&nbsp;若&nbsp;" (&= (app $A $x) $tau))
                               (&rule (Jd (Subst $A $x $tau) $e $tau^)
                                      (Jd $A (: $lam_vn $x $. $e) (&--> $tau $tau^)))
                               (&rule (: (Jd $A $e (&--> $tau^ $tau)) $\;)
                                      (Jd $A $e^ $tau^)
                                      (Jd $A (Pr $e $e^) $tau))))
             (list "" (split16 (Jd $A $Yb_n (&--> (Pr (&--> $tau $tau)) $tau))
                               (Jd $A $Yb_v (&--> (Pr (&--> (Pr (&--> $tau $tau^)) (Pr (&--> $tau $tau^))))
                                                 (Pr (&--> $tau $tau^)))))))))
   (P Λ^t "是" (Em "单态") "语言的一个典型例子: 一个" $lambda
      "-绑定变量的所有出现都具有相同的类型. 因此, " Λ^t "的类型约束排除了像"
      (Lm $x (Pr $x $x)) "这样典型的" Λ "-程序, 以及程序中像" (Pr $x $x)
      "这样的短语. 事实上, 用于定义递归函数的" $Ybold "算子必须被显式地类型化, "
      "因为它通不过其他的类型规则.")
   (P "基于把编程语言解释为形式系统, 定义编程语言的保守扩张的概念是容易的.")
   ((Definition #:id "def-conservative")
    "(" (I "保守扩张与限制") ") 一个编程语言" $Ls "是一个语言" $Ls^ "的" (Em "保守扩张") ", 如果"
    (Ul (Li $Ls^ "的构造子是" $Ls "的构造子的一个子集, 二者的差为" $Fset
            ", 它们不是" $Ls^ "的构造子;")
        (Li $Ls^ "-短语的集合恰好是所有不含" $Fset "中任何构造的" $Ls "-短语构成的子集;")
        (Li $Ls^ "-程序的集合恰好是所有不含" $Fset "中任何构造的" $Ls "-程序构成的子集; 以及")
        (Li $Ls^ "的语义" (_ $eval $Ls^) "是" $Ls "的语义的一个限制, 即对于所有" $Ls^ "-程序" $P
            ", " (Eval $Ls^ $P) "成立当且仅当" (Eval $Ls $P) "成立."))
    "反过来, " $Ls^ "是" $Ls "的一个" (Em "保守限制") ".")
   (P "为了强调限制和扩张在哪些构造子上有所不同, 我们记"
      (&= $Ls^ (Minus $Ls $Fs*)) "以及" (&= $Ls (Ext $Ls^ $Fs*))
      ". 我们也用这个记号表示从句法中减去或者添加设施所得到的自然的限制和扩张 "
      "(前提是相应的语言, 以及在后一种情况下的语义规范, 是存在的).")
   (P "在我们的贯穿全文的例子中, 受限语言" Λ_n "是没有" $lam_v "-抽象的" Λ ", "
      Λ_v "是没有按名调用抽象的" Λ ":"
      (MB (split3 (: (&= Λ_n (&setminus Λ $lam_v)) $\;) (&= Λ_v (&setminus Λ $lam_n))) ".")
      "把上述求值过程限制到" Λ_v "-短语和" Λ_n "-短语上, 分别得到一个按值调用语义和一个按名调用语义. "
      Λ^t "的相应子语言也类似地定义.")
   (P "为了丰富例子的集合, 我们给" Λ "添加一个" $let "构造. 对于每个变量" $x "都有一个二元的"
      $let "构造子: " (&: $let_x (&--> (&c* (It "term") (It "term")) (It "term")))
      ". 与" (: $lambda $x) "一样, " $let_x "绑定它的变量, 具体来说是在第二个子表达式中绑定. "
      (appl $let_x $e $e^) "的具体句法是"
      (MB (Pr (Let $x $e $e^)) ".")
      (Ext Λ $let_x) ", 简记为" (: Λ $+ $let) ", 的语义需要在求值上下文的规范中增加一个子句"
      (MB (: $E $::= (: $..h $\| (Pr (Let $x $E $e)))))
      "并在归约函数中增加一个子句:"
      (MB (Tab #:attr* '((columnspacing "3em")) "left right"
               (list (: (&--> (app $E (Let $x $v $e)) (app $E (Subst $e $x $v))) ".")
                     (Lbl (_ $let $v))))))
   (P "除此之外, " (Ref "fig-lambda") "中语义谓词的定义保持不变. "
      "验证" (: Λ $+ $let) "是" Λ "的一个保守扩张是平凡的.")
   (P "用" $let "扩张" Λ^t "还需要为这个新构造增加一条类型推断规则. "
      "为了获得更大的灵活性, 这条新规则只要求在被抽象的变量的每次出现处, "
      "所命名的子表达式能够被类型化为某个类型:"
      (MB (&rule (: (Jd $A $e $tau) $\;) (Jd $A (Subst $e^ $x $e) $tau^)
                 (Jd $A (Pr (Let $x $e $e^)) $tau^)))
      "{译注: 原文这条规则的第二个前提写作" (Jd $A (Subst $e $x $e^) $tau^)
      ", 与下文" (Ref "prop-let") "的证明不符, 应为笔误.}")
   (P (: Λ^t_v $+ $let) "是ML精神上的多态 " (Cites 27 28 '(43 "43") 44)
      ". 与" $lambda "-绑定变量不同, " $let "-绑定变量可以具有多个类型. 例如, "
      (Pr (Let $x (Pr (Lm $y $y)) (Pr $x $x))) "中的" $x "在概念上取得两个不同的类型: "
      (&--> (Pr (&--> $iota $iota)) (Pr (&--> $iota $iota))) "和"
      (Pr (&--> $iota $iota)) ", 这使得这个表达式尽管含有一个变量的自应用, "
      "仍然是一个合法的程序. 同样容易看出, 这个扩张相对于" Λ^t "是保守的.")
   (P "为了重新解释可消去性这一逻辑概念, 我们需要更加灵活. "
      "在逻辑联结词的意义上不存在无处不在的编程语言特性, 这就引出了一个问题: "
      "从扩张的语言到核心的映射是否应该是同态的, 如果是, 在哪个特性集合上同态. "
      "在这里, 我们回想起上面提到的希望我们的翻译是保结构的这一愿望, "
      "以及翻译的同态性质自然地对应于这一性质的想法. 为了尽可能地保持程序的结构, "
      "我们要求翻译在核心语言的" (Em "所有") "编程设施上都是同态的.")
   ((Definition #:id "def-eliminable")
    "(" (I "可消去性; 可表达的编程构造") ") 设" $Ls "是一个编程语言, 并设" $Fset
    "是它的构造子的一个子集, 使得" (&= $Ls^ (Minus $Ls $Fs*))
    "是一个保守限制. 编程设施" $Fs* (Em "是可消去的") ", 如果存在一个从" $Ls "-短语到"
    $Ls^ "-短语的递归映射" φ "满足下列条件:"
    (P (B "E1") " 对所有" $Ls "-程序" $e ", " (Phi $e) "是一个" $Ls^ "-程序;")
    (P (B "E2") " 对" $Ls^ "的所有设施" $Fs ", "
       (&= (Phi (appl $Fs $e_1 $..h $e_a)) (appl $Fs (Phi $e_1) $..h (Phi $e_a)))
       ", 即" φ "在" $Ls^ "的所有构造上都是同态的; 以及")
    (P (B "E3") " 对所有" $Ls "-程序" $e ", " (Eval $Ls $e) "成立当且仅当"
       (Eval $Ls^ (Phi $e)) "成立.")
    "我们也说" $Ls^ (Em "相对于") $Ls (Em "能够表达设施") $Fs*
    ". 如果从上下文中可以清楚地知道语言全域, 我们就省略这个限定. 我们滥用记号, 写作"
    (&: φ (&--> $Ls $Ls^)) ".")
   (P "这个定义中的条件E2蕴涵了映射" φ "在语言" $Ls^
      "上是恒等的. 它对应于可消去性这一逻辑概念的条件F2和F3. "
      "根据上面把编程语言解释为形式系统的做法, 对" (Ref "sec-eliminable")
      "中条件F4的一种解释要求扩张的语言中一个终止的程序的翻译是受限语言中一个终止的程序. "
      "这恰恰就是条件E3的内容. 最后, 可消去性的逻辑概念的最后一个条件F5, "
      "由于缺少无处不在的编程构造, 在编程语言的语境中没有对应物.")
   ((Remark* #:id "rem-2")
    (B "(弱可表达性)") " 如果使用Kleene原本的条件" (: "F4" $prime)
    " (见上一章中的" (Ref "rem-1") ") 的一个改编版本来代替前述定义中的第三个条件, "
    "我们就得到了一个" (B "弱") "可表达性概念. 修改后的条件具有如下形式:"
    (P (B (: "F3" $prime)) ". 如果" (Eval $Ls $e) "成立, 那么" (Eval $Ls^ (Phi $e)) "成立.")
    (P "这个定义背后的直觉是, 翻译后的短语至少具有与原短语一样多的能力. "
       "这个术语反映了我们的信念: 行为上的" (Em "任何") "差异都应当被记为完全可表达性的失败. "
       "此外, 这个术语也与可表达性蕴涵" (B "弱") "可表达性这一事实相一致."))
   (P "对上述定义的另一种理解是, 翻译把由被消去的符号构造的短语映射为较小语言中观察上不可区分的短语. "
      "换言之, 把原来的短语替换为它的翻译不会影响外围程序的终止行为. "
      "编程语言的两个短语之间的这种关系在语义学中得到了广泛的研究, 被称为"
      (Em "操作") "(或" (Em "观察") ")" (Em "等价") " " (Cites 25 29 33 34)
      ". 在给出操作等价的形式定义之后, 我们就可以刻画编程构造可消去性的充分条件.")
   (P "操作等价关系的形式定义依赖于程序上下文这一辅助概念.")
   ((Definition #:id "def-context")
    "(" (I "上下文; 程序上下文") ") " $Ls "上的一个" $n "元" (Em "上下文")
    (Ap1 $C $alpha_1 $..h $alpha_n) "是一棵基于" $Ls "的构造子以及额外的0元构造子"
    $alpha1..n "自由生成的树, 这些额外的构造子称为" (Em "元变量") ". "
    (Ap1 $C $alpha_1 $..h $alpha_n) "的所有子树也都是" $n "元上下文. 如果"
    (Ap1 $C $alpha_1 $..h $alpha_n) "是一个上下文, 而" (&cm $e_1 $..h $e_n) "是" $Ls
    "中的短语, 那么" (Em "实例") (Ap1 $C $e_1 $..h $e_n) "是" $Ls "中这样一个短语, 它与"
    (Ap1 $C $alpha_1 $..h $alpha_n) "相同, 除了在" $alpha_i "出现的地方它包含短语" $e_i ":"
    (Ul (Li "如果" (&= (Ap1 $C $alpha_1 $..h $alpha_n) $alpha_i) ", 那么"
            (&= (Ap1 $C $e_1 $..h $e_n) $e_i) ", 并且")
        (Li "如果对某个元数为" $a "的" $Fs "有"
            (&= (Ap1 $C $alpha_1 $..h $alpha_n)
                (appl $Fs (Ap1 $C_1 $alpha_1 $..h $alpha_n) $..h (Ap1 $C_a $alpha_1 $..h $alpha_n)))
            ", 那么"
            (&= (Ap1 $C $e_1 $..h $e_n)
                (appl $Fs (Ap1 $C_1 $e_1 $..h $e_n) $..h (Ap1 $C_a $e_1 $..h $e_n)))
            "."))
    (P (Em (: "一个短语" $e "的" $Ls "-程序上下文")) "是一个一元上下文" (app $C $alpha)
       ", 使得" (app $C $e) "是一个程序."))
   (P "对于" Λ_n ", 上下文" (&= (app $C_0 $alpha) (: (Pr (Ln (: $x $y) $alpha)) (Pr (Ln $x $x)) Ω_n))
      "对所有自由变量都在" $x "和" $y "之中的表达式而言是一个程序上下文.")
   (P "由于编程语言的语义谓词只检测程序的终止行为, "
      "我们的操作等价定义比较的是程序的终止行为.{原注: 在许多情况下, "
      "我们的定义等价于更传统的定义, 后者比较程序的终止行为" (Em "以及")
      "结果, 只要结果属于某个" (Em "可观察") "数据的集合.}")
   ((Definition #:id "def-opeq")
    "(" (I "操作等价") ") 设" $Ls "是一个编程语言, " (_ $eval $Ls) "是它的操作语义. "
    $Ls "-短语" $e_1 "和" $e_2 "是" (Em "操作等价的") ", 记作" (: $e_1 (Eqv $Ls) $e_2)
    ", 如果存在同时是" $e_1 "和" $e_2 "的程序上下文的上下文, 并且对于所有这样的上下文"
    (app $C $alpha) ", " (Eval $Ls (app $C $e_1)) "成立当且仅当" (Eval $Ls (app $C $e_2)) "成立.")
   (P "例如, 利用上面的程序上下文" $C_0 ", 可以区分短语" $x "和" $y ". 由于" Ω_n "发散, "
      (&= (app $C_0 $x) (: (Pr (Ln (: $x $y) $x)) (Pr (Ln $x $x)) Ω_n)) "终止, 而"
      (&= (app $C_0 $y) (: (Pr (Ln (: $x $y) $y)) (Pr (Ln $x $x)) Ω_n)) "发散.")
   (P (Ref "fig-opeq") "包含" (: Λ_v $+ $let) "上的操作等价的一个相继式演算, 它在下面的"
      (Ref "prop-let") "中被用到; 这个证明系统类似于Riecke为" Λ_v "的一个有类型版本给出的证明系统 "
      (Cites 38) ". 这个演算从前提 (" Γ ") 证明该语言上的等式, 前提是等式的有穷集合. "
      "它是可靠但不完全的, 即如果" (&vdash $empty (&= $e $e^)) ", 那么" (: $e $cong $e^) ", 但反之不然.")
   ((Remark* #:id "rem-3")
    (B "(弱可表达性)") " 把" (Q "当且仅当") "条件替换为一个单纯的" (Q "如果")
    "条件, 就得到了操作近似的概念, 它对于" (B "弱") "可表达性所起的作用与操作等价对于可表达性所起的作用相同. "
    "更具体地说, 项" $e_1 (Em "操作近似") $e_2 ", 记作" (: $e_1 (Apx $Ls) $e_2)
    ", 如果对于" $e_1 "和" $e_2 "的所有程序上下文" (app $C $alpha) ", 只要" (Eval $Ls (app $C $e_1))
    "成立, " (Eval $Ls (app $C $e_2)) "就成立. " -- " 结合上面的上下文" $C_0 ", 程序上下文"
    (&= (app $C_1 $alpha) (: (Pr (Ln (: $y $x) $alpha)) (Pr (Ln $x $x)) Ω_n))
    "表明" $x "和" $y "互不近似.")
   ((Figure* #:id "fig-opeq")
    (: Λ_v $+ $let) "上的操作等价的一个演算"
    (let ((G Γ) ($Ω Ω))
      (MB (Tab #:attr* '((columnspacing "4em") (rowspacing "1.5em")) "center center center"
               (list (&vdash G (&= (: (Pr (Lv $x $e)) $v) (Subst $e $x $v)))
                     (&vdash G (&= (: $Ω $e) $Ω))
                     (&vdash G (&= (: $e $Ω) $Ω)))
               (list (: (&rule (&vdash G (&= $e $e^))
                               (&vdash G (&= (Lv $x $e) (Lv $x $e^))))
                        (Side "") (&notin $x (FV G)))
                     (&rule (&vdash G (&= $e $e^))
                            (&vdash G (&= (: $e $e^^) (: $e^ $e^^))))
                     (&rule (&vdash G (&= $e $e^))
                            (&vdash G (&= (: $e^^ $e) (: $e^^ $e^)))))
               (list (&vdash G (&= (Pr (Let $x $v $e)) (Subst $e $x $v)))
                     ""
                     (&vdash G (&= (Pr (Let $x $Ω $e)) $Ω)))
               (list ""
                     (: (&rule (&vdash G (&= $e $e^))
                               (&vdash G (&= (Pr (Let $x $e $e^^)) (Pr (Let $x $e^ $e^^)))))
                        (Side "") (&notin $x (FV G)))
                     "")
               (list (&vdash (&cup G (cur0 (&= $e $e^))) (&= $e $e^))
                     ""
                     (&rule #:space 3
                            (: (&vdash (&cup G (cur0 (&= $e $Ω))) (&= $e_1 $e_2)) $\;)
                            (: (&vdash (&cup G (cur0 (&= $e $v))) (&= $e_1 $e_2)) (Side "对所有" $v))
                            (&vdash G (&= $e_1 $e_2))))
               (list (&vdash G (&= $e $e))
                     (&rule (&vdash G (&= $e $e^)) (&vdash G (&= $e^ $e)))
                     (&rule (: (&vdash G (&= $e $e^)) $\;) (&vdash G (&= $e^ $e^^))
                            (&vdash G (&= $e $e^^))))))))
   (P "现在, 把上面关于可消去的编程构造与其翻译之间的联系的想法形式化所需的一切都已就绪. "
      "下面的定理表明, 至少在一定程度上, 从程序中消去可表达的编程构造是一个局部的过程, "
      "并且保持程序结构完好.")
   ((Theorem #:id "thm-eliminable")
    "设" (&= $Ls (Ext $Ls^ $Fs*)) "是" $Ls^ "的一个保守扩张. 如果"
    (&: φ (&--> $Ls $Ls^)) "在" $Ls^ "的所有设施上都是同态的并且保持程序性, "
    "并且对所有" $Fs_i "和所有" $Ls "-表达式" $e1..eai "有"
    (: $FiE (Eqv $Ls) (Phi $FiE)) ", 那么" $Ls^ "能够表达设施" $Fs* ".")
   ((proof)
    "只需证明" φ "满足" (Ref "def-eliminable") "的条件E3. 假设" $P "是一个" $Ls
    "-程序, 使得" (Eval $Ls $P) "成立. 由" $P "的构造, 存在一个上下文"
    (Ap1 $C $alpha_1 $..h $alpha_n) "使得"
    (MB (&= $P (Ap1 $C $p_1 $..h $p_n)))
    "其中" (&cm $p_1 $..h $p_n) "是由" $Fs* "中的某些设施构造的短语的有穷多个最外层出现. 因此, "
    (Ap1 $C $alpha_1 $p_2 $..h $p_n) "是" $p_1 "的一个程序上下文. 由定理的假设得出"
    (MB (Txt (Eval $Ls (Ap1 $C $p_1 $..h $p_n)) "成立当且仅当"
             (Eval $Ls (Ap1 $C (Phi $p_1) $..h $p_n)) "成立") ".")
    "将这一步重复" $n "次就证明了"
    (MB (Txt (Eval $Ls (Ap1 $C $p_1 $..h $p_n)) "成立当且仅当"
             (Eval $Ls (Ap1 $C (Phi $p_1) $..h (Phi $p_n))) "成立") ".")
    "但是, 由于" $C "不包含" $Fs* "中的任何设施,"
    (MB (&= (Ap1 $C (Phi $p_1) $..h (Phi $p_n)) (Phi (Ap1 $C $p_1 $..h $p_n)) (Phi $P)) ".")
    "此外, 由于" $Ls "保守地扩张了" $Ls^ ","
    (MB (Txt (Eval $Ls $P) "成立当且仅当" (Eval $Ls^ (Phi $P)) "成立") ".")
    "这就完成了证明.")
   ((Remark* #:id "rem-4")
    (B "(弱可表达性)") " 即使把操作等价替换为操作近似, 这个定理对于" (B "弱")
    "可表达性仍然成立: 如果" (: $FiE (Apx $Ls) (Phi $FiE)) ", 那么" $Fs* "是" (B "弱") "可消去的.")
   (P "这个定理的一个应用表明, " $let "是可消去构造的一个例子. 对于有类型的情形, "
      "这为" (Q "ML风格的多态在单态语言中是可表达的")
      "这一民间定理提供了一个精确的形式化.{原注: 对这个民间定理的形式化的另一种方法属于Wand "
      (Cites 44) ".} 这两个例子还揭示了有类型与无类型的语言变体之间的一个显著区别. "
      "无类型的" $let "表达式就像引言中所说明的那样只是一个应用的缩写, "
      "而它的有类型对应物则映射为" $let "体的这样一个版本: 其中被抽象的变量的每次出现都被替换为所命名的表达式的一个副本. "
      "产生这种区别的原因是, 在有类型的情形下, 翻译不仅必须保持语义, 还必须保持可类型化性, 才能保持程序性.")
   ((Proposition #:id "prop-let")
    "构造子" $let "在按值调用语言中是可消去的."
    (Item "i" Λ_v "相对于" (: Λ_v $+ $let) "能够表达" $let ".")
    (Item "ii" Λ^t_v "相对于" (: Λ^t_v $+ $let) "能够表达" $let "."))
   ((proof)
    (I "(i)") " 令" (&= (Phi (Let $x $e $e^)) (: (Pr (Lv $x (Phi $e^))) (Phi $e)))
    ". 为了证明这两个短语是操作等价的, 我们对子表达式中" $let "的数目进行归纳. "
    (&cm $e $e^) "在" Λ_v "中的基础情形如下进行. 由同态约束, " (&= (Phi $e) $e) "且"
    (&= (Phi $e^) $e^) ". 由" (Ref "fig-opeq") "中的定律,"
    (MB (&vdash (&= $e Ω) (&= (Pr (Let $x $e $e^)) Ω (: (Pr (Lm $x $e^)) $e))))
    "并且, 对所有值" $v ","
    (MB (&vdash (&= $e $v) (&= (Pr (Let $x $e $e^)) (Subst $e^ $x $v) (: (Pr (Lm $x $e^)) $e))) ",")
    "因此,"
    (MB (: (Pr (Let $x $e $e^)) (Eqv (: Λ $+ $let)) (Pr (Lm $x $e^)) $e) ".")
    "归纳步骤沿同样的思路进行."
    (P (I "(ii)") " 令" (&= (Phi (Let $x $e $e^)) (Pr (Pr (Lv $d (Subst (Phi $e^) $x (Phi $e)))) (Phi $e)))
       ", 其中" $d "不在" $e "或" $e^ "中自由出现. 为了验证这个翻译把程序映射到程序, "
       "只需证明翻译保持隐式的类型指派. 我们对程序中" $let "表达式的数目进行归纳, "
       "并证明在给定一个固定的类型假设集合时, " (Phi $e) "与" $e "具有相同的类型. 假设" $e "和" $e^
       "不含" $let ", 考虑" $let "的一个实例的类型化:"
       (MB (Jd $A (Pr (Let $x $e $e^)) $tau^))
       "其中" $A "和" $tau^ "是某个类型环境和类型. 由推断系统的设置, 对某个" $tau "有" (Jd $A $e $tau)
       "并且" (Jd $A (Subst $e^ $x $e) $tau^) ". 由于由假设有" (&= (Phi $e) $e) "且" (&= (Phi $e^) $e^)
       ", 所以" (Jd $A (Phi $e) $tau) "并且" (Jd $A (Subst (Phi $e^) $x (Phi $e)) $tau^)
       ". 其余部分很容易得出: " (Jd $A (Pr (Lv $d (Subst (Phi $e^) $x (Phi $e)))) (&--> $tau $tau^)) ", 并且"
       (MB (Jd $A (: (Pr (Lv $d (Subst (Phi $e^) $x (Phi $e)))) (Phi $e)) $tau^) ".")
       "{译注: 原文这里和上一个公式中写作" (Subst (Phi $e) $x (Phi $e^))
       ", 与翻译的定义不符, 应为笔误.} 归纳步骤需要一个引理, 它证明如果" (Phi $e) "和" (Phi $e^)
       "分别与" $e "和" $e^ "具有相同的类型, 那么" (Subst (Phi $e) $x (Phi $e^)) "与"
       (Subst $e $x $e^) "具有相同的类型.")
    (P "证明" φ "保持有类型的" $let "-程序的语义遵循与 (i) 相同的模式. 注意到"
       (MB (&vdash (&= $e Ω) (&= (Pr (Let $x $e $e^)) Ω (: (Pr (Lm $d (Subst $e^ $x $e))) Ω)
                                (: (Pr (Lm $d (Subst $e^ $x $e))) $e))))
       "并且, 对所有" $v ","
       (MB (&vdash (&= $e $v) (&= (Pr (Let $x $e $e^)) (Subst $e^ $x $v) (: (Pr (Lm $d (Subst $e^ $x $v))) $v)
                                (: (Pr (Lm $d (Subst $e^ $x $e))) $e))) ".")
       "其余部分是显然的."))
   (P (Ref "thm-eliminable") "的逆不成立. 也就是说, 即使从" $Ls "到" $Ls^
      "的翻译把一个可消去的短语映射为一个在观察上不同的元素, 设施" $Fs* "仍然可能在" $Ls^
      "中是可表达的. 其原因之一是, 程序的集合中可能不包含这样的元素: 其中对某个" $Fs_i ", "
      $FiE "出现在受限语言上的一个上下文中; 在这种情况下, 映射" φ
      "如何翻译这个短语是无关紧要的. 因此, 通过施加一个适当的条件, 我们可以得到一个关于编程构造不可表达性的定理.")
   ((Theorem #:id "thm-nonexpressible")
    "设" (&= $Ls (Ext $Ls^ $Fs*)) "是" $Ls^ "的一个保守扩张. 如果对于所有在" $Ls^
    "的所有设施上都同态的映射" (&: φ (&--> $Ls $Ls^)) ", 都对某些" $Ls "-表达式" $e1..eai
    "以及" $Fs* "中的某个" $Fs_i "有" (: $FiE (NEqv $Ls) (Phi $FiE)) ", 并且存在" $Ls^
    "上的一个上下文" (app $C $alpha) "见证这个不等式, 那么" $Ls^ "不能表达设施" $Fs* ".")
   ((proof)
    "设" (&: φ (&--> $Ls $Ls^)) "是一个在" $Ls^ "的所有设施上都同态的任意映射. 假设"
    (&= (Phi $FiE) $e) ", 并设" (app $C $alpha) "是" $Ls^ "上观察到" $e "与" $FiE
    "之间的操作差异的上下文. 由于" φ "在" $Ls^ "上是同态的,"
    (MB (&= (Phi (app $C $FiE)) (app $C (Phi $FiE)) (app $C $e)) ".")
    "但是, 由假设, " (Eval $Ls (app $C $FiE)) "成立, 而" (Eval $Ls (app $C $e)) "和"
    (Eval $Ls^ (app $C $e)) "不成立 (或者反过来). 这蕴涵, 如果定理的前件成立, "
    "那么没有任何在" $Ls^ "上同态的映射能够满足" (Ref "def-eliminable")
    "的条件E3, 从而编程构造" $Fs* "不可能是可消去的.")
   (P "基于这第一个不可表达性定理, 我们现在可以证明按名调用的" Λ "不能表达按值调用抽象, 反之亦然.")
   ((Proposition #:id "prop-cbn-cbv")
    Λ "同时扩张了" Λ_v "和" Λ_n "."
    (Item "i" Λ_n "相对于" Λ "不能表达" $lam_v ".")
    (Item "ii" Λ_v "相对于" Λ "不能表达" $lam_n "."))
   ((proof)
    "{原注: 由Carolyn Talcott改进.} " (I "(i)") " 根据" Λ_n "的语义, 一个抽象" (Pr (Ln $y $p))
    "对一个参数的应用只能以下列三种方式之一进行:"
    (Ol (Li "它可能对所有参数一致地发散: 每当" (&-->* (: (Pr (Ln $y $p)) $e) $e^)
            ", 总存在一个" $e^^ "使得" (&--> $e^ $e^^) ";")
        (Li "它可能对所有参数一致地收敛到一个值, 包括" Ω_n ": 对所有表达式" $e
            ", 都存在一个值" $v_e "使得" (&-->* (: (Pr (Ln $y $p)) $e) $v_e) ";")
        (Li "它可能首次激活参数: 对某些" (&cm $e_1 $..h $e_k) "有"
            (&-->* (: (Pr (Ln $y $p)) $e) (: $e $e_1 $..h $e_k)) "."))
    "这个辅助论断的证明是对归约序列长度的一个简单归纳. 此外, 容易验证, 每当"
    (&-->* $e $e^) "时, 就有" (&-->* (app $E $e) (app $E $e^)) "."
    (P "设" (Pr (Lv $x $e)) "是" Λ "中一个在应用于某些值时收敛的抽象. 更具体地说, 设" $e "和"
       $v "在" Λ_n "中, 并假设对某个值" $u "有" (&-->* (: (Pr (Lv $x $e)) $v (Pr (Ln $x $x))) $u)
       ". 那么我们断言, " (&= (app $C $alpha) (: (Pr (split1 $alpha $v)) (Pr (Ln $x $x))))
       "就是为了应用" (Ref "thm-nonexpressible") "我们所要寻找的上下文.")
    (P "假设" (&: φ (&--> Λ Λ_n)) "是一个保结构的翻译. 那么" (Phi (Lv $x $e))
       "{译注: 原文此处写作" (Phi (: (_ $lambda $x) $v $. $e)) ", 应为笔误.} 是" Λ_n
       "中的一个值, 或者归约到" Λ_n "中的一个值. 设" (Ln $y $p)
       "是这个值. 由于原来的抽象在应用于某个值时终止, 这个应用的翻译也必须终止. 因此"
       (Ln $y $p) "不能一致地发散. 另一方面, 原像" (Lv $x $e) "在应用于" Ω_n
       "时也发散, 这蕴涵翻译不能一致地收敛. 于是, 设" (&cm $e_1 $..h $e_k) "是满足下式的表达式:"
       (MB (&= (app $C (Phi (Lv $x $e)))
               (&-->* (: (Phi (Lv $x $e)) $v (Pr (Ln $x $x)))
                      (: (Pr (Ln $y $p)) $v (Pr (Ln $x $x)))
                      (: $v $e_1 $..h $e_k (Pr (Ln $x $x))))) ".")
       "令" (&= $e (Ln $x $x)) "以及" (&= $v (Ln $x Ω_n))
       " (它们满足原来的假设), 平凡地可以看出这个程序现在发散. 如果" (&= $k $0)
       "{译注: 原文此处写作" (&= $n $0) ", 应为笔误.} , 那么归约继续为:"
       (MB (: (&--> $..h (: (Pr (Ln $x Ω_n)) (Pr (Ln $x $x))) Ω_n $..h) $\;))
       "否则, 它是:"
       (MB (&--> $..h (: (Pr (Ln $x Ω_n)) $e_1 $..h $e_k (Pr (Ln $x $x)))
                 (: Ω_n $e_2 $..h $e_k (Pr (Ln $x $x))) $..h))
       "也就是说, " (app $C (Lv $x $e)) "收敛到" (Pr (Ln $x $x)) ", 而"
       (app $C (Phi (Lv $x $e))) "发散. 由前面的定理, 我们证明了我们的论断.")
    (P (I "(ii)") " 这部分要简单得多. 取" (&= (app $C $alpha) (Pr $alpha Ω_v)) ", "
       (&= $e (Pr (Ln $x (Pr (Ln $x $x))))) ", 并假设" φ "是一个保结构的翻译. 显然, "
       (Eval0 (app $C (Ln $x (Pr (Ln $x $x))))) "成立, 但是" (app $C (Phi (Pr (Ln $x (Pr (Ln $x $x))))))
       "发散. 因此, 一个保结构的翻译不能保持操作等价, 这就证明了论断."))
   ((Remark* #:id "rem-5")
    (B "(弱可表达性)") " 由" (Ref "rem-4") ", " Λ_n "能够" (B "弱") "表达" $lam_v
    ", 因为" (: (Lv $x $e) (Apx Λ) (Ln $x $e)) ".")
   (P (Ref "thm-nonexpressible") "的一个直接推论是: 如果对于某个带有可消去符号的短语, "
      "在受限语言中不存在与之操作上不可区分的表达式, 那么受限语言的表达力弱于完整的语言. "
      "我们在" (Ref "sec-nonlocal") "中使用这个推论, 而不是完整的定理.")
   ((Corollary #:id "cor-nonexpressible")
    "设" (&= $Ls (Ext $Ls^ $Fs*)) "是" $Ls^ "的一个保守扩张. 如果对于某个" $FiE
    "存在" $Ls^ "上的一个程序上下文" $C ", 但是" $Ls^ "中不存在" $e "使得"
    (: $FiE (Eqv $Ls) $e) ", 那么" $Ls^ "不能表达设施" $Fs* ".")
   (H3* "宏可表达性" #:id "sec-macro")
   (P "尽管可消去编程构造的定义是朝向更好地理解编程语言的形式结构的令人满意的第一步, "
      "它并没有完全说明引言中所讨论的Landin等人 " (Cites 24 36 37 40) " 的理想化的"
      (Q "句法糖") "概念. 在许多情况下, 消去" (Q "句法糖")
      "构造不仅保持了全局的程序结构, 而且还保持了由可消去构造所构建的短语的子表达式的结构.")
   (P "回想引言中的两个例子:"
      (Ol (Li "在具有第一级函数的函数式语言中, " $let
              "表达式只是一个匿名过程立即应用于一个参数的缩写:"
              (MB (Txt (Let $x $v $e) "&nbsp;可以表达为&nbsp;"
                       (split1 (Kw "apply") (Pr (split1 (Kw "procedure") (Pr $x) $e)) $v)) "."))
          (Li "在没有goto的类Algol语言中,"
              (MB (Txt (split1 (Kw "repeat") $s (Kw "until") $e) "&nbsp;可以表达为&nbsp;"
                       (split1 (: $s $\;) (Kw "while") (: $neg $e) (Kw "do") $s)) ".")))
      "在两个例子中, 一个复合短语的翻译都是其子短语的翻译的 (固定的) 复合. "
      "更技术性地说, 一个短语的翻译是受限语言上的一个" (Em "项") " (在泛代数 " (Cites 5)
      " 的意义下) 在子短语的翻译处的求值. 如上所述, 在我们的框架中项对应于上下文; "
      "为清晰起见, 在涉及下面的定义及其用法时, 我们把上下文称为" (Em "句法抽象")
      "{原注: 在类Lisp语言中, 句法抽象被实现为" (Em "宏") " " (Cites 22) "; 逻辑框架把它们称为"
      (Em "记号缩写") " " (Cites 17) ". 等式代数规范的术语 " (Cites 16) " 把句法抽象称为"
      (Em "导出运算") ".} .")
   ((Definition #:id "def-macro")
    "(" (I "宏可消去性; 宏可表达性") ") 设" $Ls "是一个编程语言, 并设" $Fset
    "是它的构造子的一个子集, 使得" (&= $Ls^ (Minus $Ls $Fs*)) "是一个保守限制. 编程设施"
    $Fs* (Em "是宏可消去的") ", 如果它们是可消去的, " (Em "并且") "从" $Ls "到" $Ls^
    "的消去映射" φ "满足下面这个额外的条件:"
    (P (B "E4") " 对于每个" $a "元构造" (&in $Fs $Fset) ", 存在" $Ls^ "上的一个" $a
       "元句法抽象" $A ", 使得"
       (MB (&= (Phi (appl $Fs $e_1 $..h $e_a)) (appl $A (Phi $e_1) $..h (Phi $e_a))) "."))
    "我们也说" $Ls^ (Em "相对于") $Ls (Em "能够宏表达设施") $Fs* ".")
   ((Remark* #:id "rem-6")
    (B "(弱可表达性)") " 如果某些设施是" (B "弱") "可表达的并且满足这个额外的条件, 我们称它们是"
    (B "弱") "宏可表达的.")
   (P "由于宏可表达性是简单可表达性的一个限制, 关于构造的可消去性的" (Ref "thm-eliminable") "需要作一些改编.")
   ((Theorem #:id "thm-macro")
    "设" (&= $Ls (Ext $Ls^ $Fs*)) "是" $Ls^ "的一个保守扩张. 如果"
    (&: φ (&--> $Ls $Ls^)) "在" $Ls^ "的所有设施上都是同态的并且保持程序性, 并且对于"
    $Fs* "中的每个" $Fs_i "都存在一个句法抽象" $A_i ", 使得对所有" $Ls "-表达式" $e1..eai "有"
    (: $FiE (Eqv $Ls) (appl $A_i (Phi $e_1) $..h (Phi $e_a_i))) ", 那么" $Ls^
    "能够宏表达设施" $Fs* ".")
   ((proof)
    "容易看出, 前件中的额外条件恰恰就是把" (Ref "thm-eliminable") "的证明改编为这个更强的结论所需要的.")
   (P "此外, 额外的条件E4允许把这个定理简化为一个不再涉及翻译映射的推论. 这个推论在"
      (Ref "sec-scheme") "中用到.")
   ((Corollary #:id "cor-macro")
    "设" (&= $Ls (Ext $Ls^ $Fs*)) "是" $Ls^ "的一个保守扩张. 如果对于" $Fs* "中的每个" $Fs_i
    "都存在一个句法抽象" $A_i ", 使得对所有" $Ls "-表达式" $e1..eai "有"
    (: $FiE (Eqv $Ls) (appl $A_i $e_1 $..h $e_a_i)) ", 那么" $Ls^ "能够宏表达设施" $Fs* ".")
   (P "由" (Ref "prop-let") ", " Λ_v "能够表达" $let
      ". 简单地检查一下证明就会发现, 两个语言之间的翻译满足这个推论的前件, 因而" $let
      "也是宏可表达的. 然而更重要的是, " (Ref "def-macro")
      "中额外的条件E4还导出了一个关于设施的" (Em "不") "可表达性的更强的元定理. "
      "这个新定理表明, 如果新的编程构造的加入影响了已有的操作等价, 那么它们就增加了语言的表达能力.")
   ((Theorem #:id "thm-opeq")
    "设" (&= $Ls_1 (Ext $Ls_0 $Fs*)) "是" $Ls_0 "的一个保守扩张. 设" (_ $cong $0) "和"
    (_ $cong $1) "分别是" $Ls_0 "和" $Ls_1 "的操作等价关系."
    (Item "i" "如果" $Ls_1 "的操作等价关系限制到" $Ls_0 "表达式上不等于" $Ls_0
          "的操作等价关系, 即" (&!= (_ $cong $0) (Pr (_ $cong $1) $\| $Ls_0)) ", 那么" $Ls_0
          (B "不能") "宏表达设施" $Fs* ".{原注: 一个等价关系到一个更大的语言的扩张, "
          "如果它在旧句法上的限制产生原来的等价关系, 也被称为" (Em "保守的")
          ". 为了避免混淆, 我们在这里不使用这个术语.}")
    (Item "ii" "(i) 的逆不成立. 也就是说, 存在这样的情形: " $Ls_0 "不能表达某些设施" $Fs*
          ", 尽管" $Ls_1 "的操作等价关系限制到" $Ls_0 "上与" $Ls_0 "的操作等价关系相同, 即"
          (&= (_ $cong $0) (Pr (_ $cong $1) $\| $Ls_0)) "."))
   ((proof)
    "设" (_ $eval $0) "和" (_ $eval $1) "分别是" $Ls_0 "和" $Ls_1 "的求值谓词."
    (P (I "(i)") " " $Ls_1 "的受限操作等价关系与" $Ls_0
       "的操作等价关系之间的差异蕴涵存在" $Ls_0 "和" $Ls_1 "中的两个短语" $e "和" $e^
       ", 使得要么" (: $e (_ $cong $0) $e^) "且" (: $e (NEqv $1) $e^) ", 要么"
       (: $e (NEqv $0) $e^) "且" (: $e (_ $cong $1) $e^) ". 对于第一种情形, 设" (app $C $alpha)
       "是" $Ls_1 "上一个能够区分两个短语" $e "和" $e^ "的上下文. 不失一般性, 我们设"
       (MB (Txt (_ $eval $1) "对" (app $C $e) "成立, 但对" (app $C $e^) "不成立") "."))
    (P "现在, 与定理中的论断相反, 假设" $Ls_0 "能够表达设施" $Fs* ". 那么存在一个映射"
       (&: φ (&--> $Ls_1 $Ls_0)) ", 它满足" (Ref "def-eliminable") "和" (Ref "def-macro")
       "的条件E1至E4. 由条件E1和E3, 程序" (app $C $e) "和" (app $C $e^) "在" $Ls_0
       "中有对应物" (Phi (app $C $e)) "和" (Phi (app $C $e^)) ", 它们具有相同的终止行为:"
       (MB (Txt (app (_ $eval $0) (Phi (app $C $e))) "成立, 因为" (app (_ $eval $1) (app $C $e)) "成立"))
       "以及"
       (MB (Tab #:attr* '((columnspacing "3em")) "left right"
                (list (Txt (app (_ $eval $0) (Phi (app $C $e^))) "不成立, 因为"
                           (app (_ $eval $1) (app $C $e^)) "不成立.")
                      (Lbl $dagger)))))
    (P "由条件E2和E4, 程序" (Phi (app $C $e)) "和" (Phi (app $C $e^)) "只能在" $e "和" $e^
       "的有穷多个出现上有所不同. 换言之, 存在" $Ls_0 "上的一个程序上下文" (app $D $alpha) "使得"
       (&= (Phi (app $C $e)) (app $D $e)) "且" (&= (Phi (app $C $e^)) (app $D $e^))
       ": 证明见下面的" (Em "翻译引理") ". 接着, 由假设" (: $e (_ $cong $0) $e^) "得出, "
       (&= (Phi (app $C $e)) (app $D $e)) "和" (&= (Phi (app $C $e^)) (app $D $e^)) "在" $Ls_0
       "中具有相同的终止行为, 即"
       (MB (Txt (app (_ $eval $0) (app $D $e)) "成立当且仅当" (app (_ $eval $0) (app $D $e^)) "成立") ".")
       "但这与上面的事实 (" $dagger ") 矛盾: " (&= (Phi (app $C $e)) (app $D $e)) "收敛而"
       (&= (Phi (app $C $e^)) (app $D $e^)) "发散. 这就完成了第一种情形.")
    (P "对于第二种情形, 假设" (: $e (NEqv $0) $e^) "且" (: $e (_ $cong $1) $e^) ". 这个假设实际上蕴涵"
       (MB (Tab #:attr* '((columnspacing "3em")) "left right"
                (list (Txt "不存在" $Ls_0 "上的上下文能够把" $e "和" $e^ "都补全为程序.")
                      (Lbl $*)))))
    (P "否则, 必定存在一个上下文" (app $C $alpha) "使得" (app (_ $eval $0) (app $C $e)) "成立而"
       (app (_ $eval $0) (app $C $e^)) "不成立. 由于" $Ls_1 "是" $Ls_0 "的保守扩张, "
       (app (_ $eval $1) (app $C $e)) "成立, 而" (app (_ $eval $1) (app $C $e^))
       "不成立, 因此与假设相反, " (: $e (NEqv $1) $e^) ".")
    (P "现在, 再次与定理的论断相反, 假设" $Ls_0 "能够通过一个适当的翻译" (&: φ (&--> $Ls_1 $Ls_0))
       "来表达" $Ls_1 "中的额外设施. 由于" $e "和" $e^ "在" $Ls_1 "中是操作等价的, 必定存在" $Ls_1
       "上的一个上下文" (app $C $alpha) "使得" (app (_ $eval $1) (app $C $e)) "和"
       (app (_ $eval $1) (app $C $e^)) "成立. 由假设, " (app (_ $eval $0) (Phi (app $C $e))) "和"
       (app (_ $eval $0) (Phi (app $C $e^))) "成立. 再次由" (Em "翻译引理")
       ", 两个翻译后的程序是同一个程序上下文" (app $D $alpha) "的实例, 使得"
       (&= (Phi (app $C $e)) (app $D $e)) "且" (&= (Phi (app $C $e^)) (app $D $e^))
       ". 但是由上面的事实 (" $* "), 这样的上下文不可能存在, 于是我们得到了矛盾. "
       "这就完成了论断 (i) 的第二种情形.")
    (P "为了完成论断 (i) 的证明, 我们最后必须证明同态的函数保持程序的结构.")
    (named-div "theorem" "翻译引理."
               (I "设" (&: φ (&--> $Ls_1 $Ls_0)) "是一个满足" (Ref "def-eliminable") "和"
                  (Ref "def-macro") "中条件E1至E4的翻译.")
               "{译注: 原文此处写作" (Q "Conditions (0) through (3)") ", 应指条件E1至E4.} "
               (I "设" (app $C $alpha) "是" $Ls_1 "上的一个上下文. 那么存在" $Ls_0 "上的一个上下文"
                  (app $D $alpha) "使得" (&= (Phi (app $C $e)) (app $D $e)) "且"
                  (&= (Phi (app $C $e^)) (app $D $e^)) "."))
    ((proof #:n " (翻译引理)")
     "证明是对" (app $C $alpha) "的结构进行归纳. 唯一有意思的情形如下. 设对于" $Fs* "中的某个"
     $Fs "有" (&= (app $C $alpha) (appl $Fs (app $C_1 $alpha) $..h (app $C_a $alpha))) ". 那么"
     (MB (&= (Phi (appl $Fs (app $C_1 $e) $..h (app $C_a $e)))
             (appl $A (Phi (app $C_1 $e)) $..h (Phi (app $C_a $e)))))
     "以及"
     (MB (&= (Phi (appl $Fs (app $C_1 $e^) $..h (app $C_a $e^)))
             (appl $A (Phi (app $C_1 $e^)) $..h (Phi (app $C_a $e^)))))
     "{译注: 原文这两个公式的左边各少了一个右括号.} 其中" $A "是由条件E4得到的" $Ls_0
     "上的某个固定的句法抽象. 由归纳假设, 对于" (&<= $1 $i $a) ", 存在上下文" (app $D_i $alpha)
     "使得" (&= (Phi (app $C_i $e)) (app $D_i $e)) "且" (&= (Phi (app $C_i $e^)) (app $D_i $e^))
     ". 但这样一来, " (&= (app $D $alpha) (appl $A (app $D_1 $alpha) $..h (app $D_a $alpha)))
     "就是对应于" (app $C $alpha) "的上下文. 其他情形类似但更容易.")
    (P (Em "翻译引理") "的证明完成了情形 (i) 的证明.")
    (P (I "(ii)") " 我们只概述证明论断 (ii) 的一个例子的构造. 对于另一个更有意思, "
       "也更自然地融入本文的例子, 见" (Ref "sec-nonlocal") "关于Idealized Scheme的控制结构的讨论.")
    (P "对于基础语言, 取带有不动点算子的简单类型" $lambda
       "演算, 其类型要么是基类型, 要么是箭头类型. 由于类型系统的缘故, 不可能为" (Em "任意")
       "类型的值的序对定义典型的" (I "cons") ", " (I "car") "和" (I "cdr")
       "函数. 因此这个简单类型的语言不能" (Em "表达") "这些函数. 另一方面, 同样由于该语言的类型系统, "
       "这些新函数不能被绑定到子语言的短语中的自由变量上, 这蕴涵关于序对 (其分量具有不同的类型) "
       "的这些额外函数不能用来区分简单类型语言中的短语. 由此得出, 配对函数和选择器增加了表达能力, "
       "而又不破坏底层语言的操作等价."))
   (P "基于" (Ref "thm-opeq") ", 我们可以证明子语言" Λ_v "不足以宏表达按名调用抽象, 而" Λ_n
      "不足以宏表达按值调用抽象. 证明利用了论断 (i) 的证明的前一半.")
   ((Proposition #:id "prop-macro-cbn-cbv")
    Λ "同时扩张了" Λ_v "和" Λ_n "."
    (Item "i" Λ_n "相对于" Λ "不能宏表达" $lam_v ".")
    (Item "ii" Λ_v "相对于" Λ "不能宏表达" $lam_n "."))
   (let* ((P1 (: $x (Pr (Ln $y $x (Pr $YK) Ω $y)) (Pr $YK)))
          (P2 (: $x (Pr $x (Pr $YK) Ω) (Pr $YK)))
          (Q1 (: (Lv $f $f (Pr (Lv $x $x))) Ω))
          (Q2 (Lv $f Ω)))
     ((proof)
      "这些论断显然是" (Ref "prop-cbn-cbv") "的推论."
      (P (I "(i)") " 基于前面的元定理, 第一个论断的一个直接证明可以从Ong的一个定理 "
         (Cites '(31 "Thm. 4.1.1")) " 推导出来.{原注: Gordon Plotkin指出了Abramsky " (Cites 1)
         " 和Ong " (Cites 31) " 关于惰性" $lambda "演算的工作, 这纠正了早期草稿中的一个错误.} 考虑短语"
         P1 "和" P2 ". 二者在" Λ_n "的一个充分模型 " (Cites 31) " 中是等价的, 因而是操作等价的:"
         (MB (: P1 (Eqv Λ_n) P2) ".")
         "验证这个等价的操作推理如下. 不论过程" $x "首先求值哪个参数, 表达式" (Pr $YK)
         "最终都会出现在求值上下文的洞中, 这导致程序求值立即终止.")
      (P "在完整的语言" Λ "中, 上述分析不再成立: 按值调用过程能够以一种不影响程序其余部分的方式求值并丢弃表达式"
         (Pr $YK) ". 因此, 上下文"
         (MB (&= (app $C $alpha) (: (Pr (Ln $x $alpha)) (Pr (Lv $x (Pr (Ln $y $y)))))))
         "能够区分这两个短语: " (app $C P1) "终止, 但" (app $C P2) "发散. 由"
         (Ref "thm-opeq") ", " Λ_n "不能表达" $lam_v ".")
      (P (I "(ii)") " 考虑表达式" Q1 "和" Q2 ". 在纯的按值调用设定中, 二者是操作等价的:"
         (MB (: (Lv $f (Pr $f (Pr (Lv $x $x))) Ω) (Eqv Λ_v) Q2) ".")
         "两个抽象都是值; 当应用于一个任意的值时, 二者都发散. 基于" (Ref "fig-opeq")
         "中的证明规则, 一个形式证明是直接的. 然而, 在扩张的语言" Λ "中, 我们可以用上下文"
         (MB (&= (app $C $alpha) (: $alpha (Pr (Lv $x (Pr (Ln $y $x)))))) ".")
         "区分二者. 这个上下文把一个短语应用于这样一个函数: 它吸收第二个参数而不对其求值, "
         "然后返回第一个参数的值. 因此, " (app $C Q1) "终止而" (app $C Q2) "发散, 这证明了从"
         Λ_v "到" Λ "的扩张不保持操作等价关系. 再次由" (Ref "thm-opeq") ", " $lam_n "是不可表达的.")))
   ((Remark* #:id "rem-7")
    (B "(弱可表达性)") " " (Ref "rem-5") "和" (Ref "prop-macro-cbn-cbv") "的证明表明, "
    (Ref "thm-opeq") (Em "不能") "推广到" (B "弱") "可表达性, 因为" Λ_n "能够" (B "弱")
    "宏表达" $lam_v ", 然而" (: (Eqv Λ_n) $nsube (Eqv Λ)) ". 也就是说, "
    "即使在一个不保持操作等价或近似关系的语言扩张的情形下, 受限语言也可能已经能够在弱的意义上表达新的设施.")
   (P "作为" (Ref "thm-opeq") "的第二个应用, 我们证明" Λ^t_v "的多态" $let "构造在" Λ^t "中"
      (Em "不是宏可表达的") ". 一方面, 这个引理确认了多态" $let
      "为单态类型的编程语言增加了表达能力这一民间知识. 它与上面的命题并不矛盾, 那个命题只表明多态"
      $let "在单态语言中是" (Em "可表达的") ". 另一方面, 这个引理提供了一个有意思的设施的例子, "
      "它相对于同一个语言是可表达的但不是宏可表达的. 证明依赖于元定理中论断 (i) 的第二部分.")
   ((Proposition #:id "prop-poly-let")
    Λ^t_v "相对于" (: Λ^t_v $+ $let) "不能宏表达" $let ".")
   (let* ((gxff (Pr (Pr $g $x) (Pr $f $f)))
          (L (: (Pr (Lv $d gxff)) (Pr $g $x))))
     ((proof)
      "考虑表达式" gxff "和" L "{译注: 原文第一个表达式写作" (Q "((gx)(ff)))")
      ", 多了一个右括号.} . 由于二者都包含变量" $f "的一个自应用, 这两个表达式不存在" Λ^t_v
      "程序上下文, 从而这两个程序不可能是操作等价的:"
      (MB (: gxff (NEqv Λ^t) L))
      (P "然而它们的动态行为是相同的. 两个程序之间的区别在于, 第二个程序计算" $g "对" $x
         "的应用两次, 并通过一个空抽象丢弃第一个结果:"
         (MB (&vdash (&= (: $g $x) Ω)
                     (&= (: (Pr $g $x) (Pr $f $f)) (: Ω (Pr $f $f)) Ω
                         (: (Pr (Lv $d gxff)) Ω) L)))
         "以及, 对所有值" $v ","
         (MB (&vdash (&= (: $g $x) $v)
                     (&= (: (Pr $g $x) (Pr $f $f)) (: $v (Pr $f $f)) (: (Pr (Lv $d gxff)) $v) L)) ".")
         "因此, 在扩张的语言中, 变量" $f "可以在一个适当的上下文中被" $let
         "绑定, 这两个程序片段是等价的:"
         (MB (: gxff (Eqv (: Λ^t $+ $let)) L) ".")
         "结合上面的不等式, 这就证明了这个命题.")))
   (P (Ref "prop-macro-cbn-cbv") "和" (Ref "prop-poly-let") "提供了若干对" (Em "通用")
      "编程语言的例子, 我们能够根据我们的表达力标准对它们加以区分. 加上完整的语言" Λ
      ", 它也提供了一个比" Λ_v "和" Λ_n "能够表达" (Em "更多") "东西的语言的例子. "
      "我们已经到了能够形式地区分编程语言的表达能力的地步.")
   (H3* "表达力" #:id "sec-expressiveness")
   (P "两种可表达性概念也是语言与其保守扩张之间的简单比较关系. 对于比较" (Em "任意")
      "的编程语言来说, 这些关系太弱了. 一个解决方案是把我们的抽象编程语言设想为现实编程语言的类的"
      (Em "签名") " (或者泛代数 " (Cites 5) " 意义下的" (Em "类型")
      "). 这样一来, 如果一个签名恰好是另一个签名的保守扩张, 就可以通过比较语言的签名来比较语言. "
      "尽管乍看之下很吸引人, 这个想法只是放宽了句法约束, 使得被比较的语言不必具有相同的句法.")
   (P "另一个解决方案是考虑一个共同的语言全域, 它是两个或更多编程语言的保守扩张. "
      "给定一个固定了若干有意思的编程构造的含义的共同全域, 可表达性的概念可以自然地推广为相对表达能力的概念. "
      "直觉上, 一个编程语言的表达力弱于另一个, 如果后者能够表达前者在语言全域中所能表达的所有设施.")
   ((Definition #:id "def-expressiveness")
    "(" (I "(宏)表达力") ") 设" $Ls_0 "和" $Ls_1 "是" $Ls "的保守语言限制. 我们说" $Ls_1
    (Em "相对于") $Ls (Em "至少与") $Ls_0 (Em "一样(宏)富有表达力") ", 如果每当" $Ls_0
    "包含或者能够(宏)表达一集" (Em (: $Ls "-构造")) "时, " $Ls_1 "也包含或者能够(宏)表达这些额外的设施.")
   (P "表达力关系显然是一个给定的语言框架中的子语言上的预序; 只要到全域的扩张是保守的, "
      "它在第三个参数上也是单调的.")
   ((Theorem #:id "thm-preorder")
    "设" (&cm $Ls_0 $Ls_1 $Ls_2) "是" $Ls "的保守限制, 并设" $Ls "是" $Ls^ "的一个保守限制."
    "{译注: 这里以及下面的" (Q "less expressive than") "应理解为" (Q "表达力至多与...一样")
    ", 即上面定义的预序, 所以译作" (Q "表达力不强于") ".}"
    (Item "i" "相对于" $Ls ", " $Ls_0 "的表达力不强于" $Ls_0 ".")
    (Item "ii" "如果相对于" $Ls ", " $Ls_0 "的表达力不强于" $Ls_1 ", 并且相对于" $Ls ", " $Ls_1
          "的表达力不强于" $Ls_2 ", 那么相对于" $Ls ", " $Ls_0 "的表达力不强于" $Ls_2 ".")
    (Item "iii" "如果相对于" $Ls ", " $Ls_0 "的表达力不强于" $Ls_1 ", 那么相对于" $Ls^ ", "
          $Ls_0 "的表达力不强于" $Ls_1 "."))
   ((proof)
    "证明是一个简单的演算, 基于上面的定义验证各个条件.")
   (P "然而, 对所有语言作一个统一的改变可能会改变表达力关系.")
   ((Theorem #:id "thm-uniform")
    "表达力关系在对语言的统一扩张下不是不变的.")
   ((proof)
    "作为一个简单的例子, 考虑" (&cm Λ Λ_n) "和" Λ_v ", 并回想由" (Ref "prop-cbn-cbv") "和"
    (Ref "prop-macro-cbn-cbv") ", 这两个子语言是不可比较的. 为了证明这个论断, 我们统一地添加一个"
    $begin "构造" (Pr (split1 $begin $e $e)) ", 它依次求值两个表达式, 然后丢弃第一个值. "
    "形式规范需要把求值上下文的集合扩张为"
    (MB (: $E $::= (: $..h $\| (Pr (split1 $begin $E $e)))))
    "并增加一个归约子句:"
    (MB (&--> (app $E (split1 $begin $v $e)) (app $E $e)) ".")
    (P "现在, " (Ext Λ_n $begin) "能够把" (Lv $x $e) "(宏)表达为" (Ln $x (Pr (split1 $begin $x $e)))
       ", 但是" $begin "并没有为" Λ_v "的能力增添任何东西: 毕竟, " (Pr (split1 $begin $e_1 $e_2))
       "在" Λ_v "中可以(宏)表达为" (: (Pr (Lv (: $x $y) $y)) $e_1 $e_2) ". 因此, 在扩张后的设定中, "
       (Ext Λ_n $begin) "比" (Ext Λ_v $begin) "更富表达力.")
    (P "如果新设施已经在语言全域之中, 这个论断仍然成立. 取同样的例子, 并向两个子语言都添加"
       (Lv (: $x $y) $y) ", 即Abramsky " (Cites 1) " 为" Λ_n "给出的收敛测试器" $Cc
       ", 这等价于添加" $begin "."))
   (P "前一定理中的例子形式化了Algol 60把按值调用定义为一个按名调用过程前面再加上一个额外的分程序或语句的缩写 "
      (Cites '(30 "12")) "; 也就是说, 能够定义按值调用的并不是Algol的纯按名调用子集, 而是它的一个包含"
      (Q "严格") "设施的扩张. 因此, 这个定理表明, 使用诸如按名调用能够或不能表达按值调用" (I "等等")
      "这类非形式化的论断是多么危险. 这些论断往往只在特定的语言全域中对于特定的保守语言限制才成立: "
      "在其他的上下文中它们常常毫无效力!")
   ((Figure* #:id "fig-pure-scheme")
    (I "Pure Scheme")
    (MB (Tab #:attr* '((columnspacing "1em")) "left left"
             (list (FB "句法") "")
             (list "" (Grammar (list $c $::= (: $s0 $\| $s1 $\| (Sf "&minus;1") $\| $s2 $\| (Sf "&minus;2") $\| $..h) (Lbl "数码"))
                               (list $f $::= (: $zero? $\| $1+ $\| $1- $\| (Sf "+") $\| (Sf "&minus;")) (Lbl "数值函数"))
                               (list $v $::= (: $c $\| $f) (Lbl "常量"))
                               (list "" "" (: $\| (Lam (list $x $..h) $e)) (Lbl "抽象"))
                               (list $e $::= $v (Lbl "值"))
                               (list "" "" (: $\| $x) (Lbl "变量"))
                               (list "" "" (: $\| (Sx $e $e $..h)) (Lbl "应用"))))
             (list (FB "语义") "")
             (list "" (Txt (Eval0 $e) "成立当且仅当对于某个" $v "有" (&-->* $e $v)))
             (list (FB "求值上下文") "")
             (list "" (: $E $::= (: $alpha $\| (Sx $v $..h $E $e $..h))))
             (list (FB "归约步骤") "")
             (list "" (Steps (list (app $E (Sx $f $v $..h)) $--> (app $E (δ $f $v $..h))
                                   (Txt "若" (δ $f $v $..h) "有定义"))
                             (list (app $E (Sx (Lam (list $x_1 $..h $x_n) $e) $v_1 $..h $v_n)) $-->
                                   (app $E (Subst $e $x_1 $v_1 $..h $..h $x_n $v_n)) "")))
             (list (FB "常量解释") "")
             (list "" (Tab #:attr* '((columnspacing "0.3em 0.3em 3em 0.3em 0.3em 3em 0.3em 0.3em")) "right center left right center left right center left"
                           (list (δ $1+ $n) $= (&+ $n $1) (δ (Sf "+") $n $m) $= (&+ $n $m)
                                 (δ $zero? $0) $= (Lam (list $x $y) $x))
                           (list (δ $1- $n) $= (&- $n $1) (δ (Sf "&minus;") $n $m) $= (&- $n $m)
                                 (δ $zero? $n) $= (Lam (list $x $y) $y))
                           (list "" "" "" "" "" "" "" "" (Txt "对于" (&!= $n $0))))))))
   (H2. (I "Idealized Scheme") "的结构" #:id "sec-scheme")
   (P (I "Pure Scheme") "是一个简单的函数式编程语言. 它有多元的按值调用过程和代数常量. "
      "常量分为基本常量和函数常量. 遵循Plotkin, 我们假定存在一个从函数常量和封闭值到封闭值的部分函数 ("
      $delta "), 它规定了常量在" (I "Pure Scheme") "及其扩展中的行为. 通常, 常量包括整数, 字符, "
      "布尔值以及一些适当的函数; " (Ref "fig-pure-scheme") "包含了" $delta "的相应定义. 为了能够完全理解"
      (I "Idealized Scheme") ", " (I "Pure Scheme") "只包含整数和整数上的一个极小的函数集合, 这些元素在一个像"
      Λ_v "这样的基于" $lambda "演算的语言中都是可表达的.")
   (P (Ref "fig-pure-scheme") "包含了" (I "Pure Scheme") "的完整规范, 它基于上一章风格的归约语义. "
      "Scheme程序满足两个上下文相关的定义: 它们是封闭表达式, 并且不包含带有重复参数名的"
      $lambda:kw "-抽象. 谓词" $eval "对一个程序成立, 如果该程序归约到一个回答, 在" (I "Pure Scheme")
      "的情形下也就是值. 如果" $eval "对一个程序不成立, 那么该程序要么处于无限循环之中, 要么归约过程卡住了."
      "{原注: 尽管这是语义考虑中的常见做法, 一个更现实的规范将不得不考虑引入一个错误机制. "
      "然而, 错误机制实际上会引入额外的表达能力, 这就是我们单独考虑它的原因.} 在" (I "Pure Scheme")
      "中, 一次求值可能因为以下原因而" (Em "卡住") ": 把一个常量符号应用于一个" $lambda
      "-表达式, 把一个数码应用于一个值, 把一个常量函数应用于一个使" $delta "无定义的值, 或者把一个"
      $lambda:kw "-抽象应用于错误数目的参数. 和以前一样, " (I "Pure Scheme")
      "的归约规则构成了" (Ref "fig-opeq") "那种精神的操作等价关系证明系统的基础. 不过为了简洁, "
      "我们将以非形式化的方式进行本章中的大多数证明; 但从证明中应当可以清楚地看出如何将各个步骤形式化. "
      "在下面的各节中, " (_ $cong $ps) "表示" (I "Pure Scheme") "上的操作等价关系; 其他下标对应于"
      (I "Pure Scheme") "的扩展, 应当是不言自明的.")
   (P (I "Idealized Scheme") " " (Cites 11 12 13) " 的主要特征是用类型谓词, 局部分支构造和命令式设施扩展了函数式核心语言"
      (I "Pure Scheme") ":"
      (Ul (Li "用于局部操纵控制的分支表达式,")
          (Li "用于确定值的类型的谓词常量,")
          (Li "用于非局部操纵控制的控制算子, 以及")
          (Li "用于操纵状态变量的赋值语句."))
      "这些扩展反映了这样一种信念: 这些构造增加了语言的表达能力 " (Cites 40 41)
      ". 在本章中, 我们演示如何在我们的形式化宏表达力框架中表述这些信念.")
   (P "第1节同时处理局部控制和类型谓词, 因为这两组构造密切相关. 第2节研究两种不同的控制算子, "
      "一种用于停止程序的执行, 另一种用于处理一般的控制流. 第3节展示命令式赋值如何为核心语言增加表达能力. "
      "最后, 最后一节讨论一个无关的问题: " (I "Pure Scheme") "与所谓的" (Q "惰性")
      "函数式语言, 或者更确切地说, 与带有按名调用数据构造子的按值调用语言之间有什么关系. "
      "我们因此希望调和关于按名调用抽象在" Λ_v "和" (I "Pure Scheme") "中不可表达的"
      (Ref "prop-macro-cbn-cbv") "与" (Q "惰性") "数据构造在高阶的按值语言中可用这一广为接受的信念.")
   (H3* "局部控制与动态类型" #:id "sec-local")
   (P "编程语言的世界知道两种局部分支语句: 基于布尔值的" $if:kw
      "构造, 用于将两个值相互区分开来; 以及Lisp风格的" $if:kw
      "构造, 用于将一个特殊值与所有其他值区分开来. 前者的语义依赖于两个不同的值的存在: "
      $false:sf "和" $true:sf ", 或者" $s0 "和" $s1 ". 假定把求值上下文的集合扩张为"
      (MB (: $E $::= (: $..h $\| (Sx $Bif $E $e $e))) ",")
      "下面两条额外的归约规则刻画了基于真值的" $Bif "的行为:"
      (MB (Steps (list (app $E (split1 $Bif $s1 $e_t $e_f)) $--> (app $E $e_t)
                       (Lbl (: $Bif $. $true:sf)))
                 (list (app $E (split1 $Bif $s0 $e_t $e_f)) $--> (: (app $E $e_f) $.)
                       (Lbl (: $Bif $. $false:sf)))))
      "如果" $Bif "-表达式中的测试值既不是" $s0 "也不是" $s1 ", 那么程序的求值是无定义的, 或者等价地, 这样的"
      $Bif "-表达式在操作上与一个发散的表达式不可区分. 这个扩张显然是保守的; 我们将它称为"
      (PSm $Bif) ".")
   (P "显然, " (I "Pure Scheme") "能够表达这样一个简单的" $Bif ".")
   ((Proposition #:id "prop-bif")
    (I "Pure Scheme") "能够宏表达" $Bif ".")
   ((proof #:n "梗概")
    "这个命题由" (Ref "cor-macro") "得出, 基本上应归功于Landin和Burge " (Cites '(23 "115"))
    ", 他们意识到空的" $lambda:kw "抽象可以用来挂起计算. 考虑句法抽象:"
    (MB (&= (Sx $Bif $alpha $alpha_t $alpha_f)
            (Sx (Lam (list $t $thn $els)
                     (Sx (Sx (Sx $zero? (Sx $1- $t)) $thn (Sx (Sx $zero? $t) $els (Thunk Ω)))))
                $alpha (Thunk $alpha_t) (Thunk $alpha_f))))
    "容易证明这个抽象与" $Bif "是操作等价的. 如果" $alpha "的替换物既不是" $s0 "也不是" $s1
    ", 那么两个表达式都发散. 否则, 两个表达式都选择" $alpha_t "或" $alpha_f
    "的替换物之一, 并消去另一个. 右边通过把两个表达式挂起在0元过程中, 并在作出选择之后调用其中之一来实现这一点.")
   ((Remark* #:id "rem-8")
    (B "(弱可表达性)") " 用" $Bif "和两个不同的新值" $true:sf "和" $false:sf "扩展的"
    (I "Pure Scheme") "将不是宏可消去的. 否则, " φ "将不得不把" $true:sf "映射为" (I "Pure Scheme")
    "中的某个项" $t ", 这蕴涵程序"
    (MB (: (Sx $Bif $true:sf $s1 $s2) ","))
    "和"
    (MB (: (Sx $Bif $t $s1 $s2) ","))
    "映射到同一个像, 即"
    (MB (appl $A $t (Phi $e_1) (Phi $e_2)))
    "其中" $A "是某个固定的句法抽象. 但这样一来翻译就不可能保持程序的行为, 因为第一个程序终止而第二个程序发散."
    (P "显然, " $Bif "仍然是" (B "弱") "可表达的, 因为翻译只会迫使更多的程序终止. 在"
       (I "Pure Scheme") "的一个有类型版本中, 这个问题会消失. 类型系统不会接受一个带有类型错误的"
       $Bif "-表达式的程序. 换一种说法, 由于" (I "Pure Scheme") "的有类型版本接受的程序较少, 表达力命题就更强."))
   (P "Lisp风格的" $if:kw "假定有" (Em "一个") "特殊的值表示" (Em "false") ", 在Lisp中通常叫做"
      $nil:sf ", 而" (Em "所有其他值") "都表示" (Em "true") ". 仍然以" $s0
      "作为false, 归约规则相应地不同于 (" (: $Bif $. $true:sf) ") 和 (" (: $Bif $. $false:sf) "):"
      (MB (Steps (list (Sx $Lif $v $e_t $e_f) $--> (Txt $e_t "&nbsp;对于&nbsp;" (&!= $v $s0))
                       (Lbl (: $Lif $. $v)))
                 (list (Sx $Lif $s0 $e_t $e_f) $--> (: $e_f $.)
                       (Lbl (: $Lif $. $nil:sf))))))
   ((Proposition #:id "prop-lif")
    (I "Pure Scheme") "不能宏表达" $Lif ".")
   (let* ((C (lambda (a) (Sx $Bif (Sx $p (Thunk Ω)) (Sx $Bif (Sx $p $s0) $s1 a) Ω))))
     ((proof #:n "梗概")
      "为了可读性, 我们在" (PSm $Bif) "中进行证明. 由于由" (Ref "prop-bif") ", " $Bif
      "是宏可表达的, 在展开" $Bif "-表达式之后, 项之间的操作等价在" (I "Pure Scheme") "中成立."
      (P "这个命题是" (Ref "thm-opeq") "的一个推论. 有意思的操作等价基于下面这个上下文:"
         (MB (&= (app $C $alpha) (C $alpha)) "."))
      (P "在" (I "Pure Scheme") "中, 这个上下文的 (一个实例的) 求值不可能到达" $alpha
         " (的替换物). 首先, 如果" $p "没有被绑定到一个过程, 求值过程在" $p "对" (Thunk Ω)
         "的第一次调用时就发散. 因此假设" $p "被替换为一个过程. 证明的其余部分对过程的如下性质进行分情况分析: "
         "一个单参数的过程可能 (1) 忽略它的参数并返回一个常量结果, 或者 (2) 把一个常量函数符号应用于它的参数, "
         "或者 (3) 在一个应用的过程位置上使用它的参数. 为了让" (app $C $alpha) "的求值到达" $alpha
         ", 过程必须返回两个不同的结果: 对" (Thunk Ω) "返回" $s1 ", 对" $s0 "返回" $s0
         ". 那么让我们考虑另外两种选择. 一方面, 如果" $p "把" (I "Pure Scheme")
         "中的一个函数常量应用于它的参数, 那么应用" (Sx $p (Thunk Ω)) "发散. 另一方面, 当" $p
         "把它的参数用作过程时, 求值同样在第一个测试位置发散. 简而言之, 要么" $C
         "的求值在第一个测试位置发散, 要么过程" $p "产生一个与其参数无关的结果. "
         "两种情况都蕴涵求值不可能归约" $alpha "的替换物中的可约式.")
      (P "由上可知, " $alpha "代表什么无关紧要. 因此, " (: (app $C $s1) (Eqv $ps) (app $C Ω))
         ". 然而, 在更大的设定" (PSm $Lif) "中, 前面的分析不成立. " (PSm $Lif)
         "上的一个上下文可以把变量" $p "绑定到过程"
         (MB (: (Lam (list $x) (Sx $Lif $x $s0 $s1)) ","))
         "它能够以正确的方式区分参数" $s0 "和" (Thunk Ω) ": "
         (: (app $C $s1) (NEqv $Lif:sub) (app $C Ω)) ".")))
   (P "作为添加" $Lif "的替代方案, 动态类型语言通常包含类型谓词. 为了用一个像" $int?
      "这样的谓词符号扩展" (I "Pure Scheme") ", 只需用下列子句扩展解释函数" $delta ":"
      (MB (Tab "right center left"
               (list (δ $int? $c) $= (Lam (list $x $y) $x))
               (list (δ $int? (Lam (list $..h) $e)) $= (Lam (list $x $y) $y))))
      "同样, 这个扩张" (PSm $int?) "显然是保守的.")
   (P "有了" $int? ", 扩张语言中的程序现在能够有效地检测一个值的类型, 并且事实上, " $int?
      "能够表达" $Lif ". 由此得出" $int? "在" (I "Pure Scheme") "中是不可表达的.")
   ((Proposition #:id "prop-int")
    (I "(i)") " " (I "Pure Scheme") "不能表达" $int? "."
    (P (I "(ii)") " " (PSm $int?) "能够表达" $Lif "."))
   ((proof #:n "梗概")
    "这个证明说明了归约证明在表达力框架中的用法. 首先, " (PSm $int?) (Em "能够宏表达") $Lif ":"
    (MB (: (&= (Sx $Lif $alpha $alpha_t $alpha_f)
               (Sx $Bif (Sx $cand (Sx $int? $alpha) (Sx $zero? (Sx $1- $alpha))) $alpha_t $alpha_f)) ","))
    "其中"
    (MB (&= (Sx $cand $alpha_1 $alpha_2) (Sx $Bif $alpha_1 $alpha_2 $s0)))
    "并且" $Bif "按照上面" (Ref "prop-bif") "中那样表达. 其次, 由于" (PSm $int?) "能够表达" $Lif
    ", 由前一个命题, 它比" (I "Pure Scheme") "更强.")
   (P "逆命题不成立: Lisp风格的" $Lif "能够区分" $s0 "与" (Em "所有")
      "其他值, 但不能把一个任意的整数与过程的类区分开来.")
   ((Proposition #:id "prop-lif-int")
    (PSm $Lif) "不能宏表达" $int? ".")
   (let* ((C^ (&prime $C))
          (C (lambda (a) (Sx $Bif (Sx $p (Thunk Ω)) (Sx $Bif (Sx $p $s1) $s1 a) Ω))))
     ((proof #:n "梗概")
      "证明沿着" (Ref "prop-lif") "的证明的思路进行. 修改后的上下文不再把过程变量" $p "应用于"
      $s0 ", 而是在" $s1 "上调用" $p ":"
      (MB (&= (app C^ $alpha) (C $alpha)) ".")
      "分析使用与上面命题相同的推理, 只有一个例外: 过程的参数现在也可能出现在一个" $Lif
      "-表达式的测试位置上. 和上面一样, 为了让" C^ "的 (一个实例的) 求值到达" $alpha
      " (的替换物), 过程不能调用它的参数, 不能把参数交给一个常量函数, 但可以用一个" $Lif
      "-表达式检测它. 但这无关紧要, 因为" $s1 "和" (Thunk Ω) "都会使" $Lif
      "-表达式选择同一个分支. 因此, " (: (app C^ $s1) (Eqv $Lif:sub) (app C^ Ω)) ", 然而当语言中有"
      $int? "时, 情况就不再如此了: " (: (app C^ $s1) (NEqv $int?:sub) (app C^ Ω)) "."))
   (P "综上所述, 我们看到" (I "Pure Scheme") "能够处理某些但不是所有类型的局部分支决定. 一个简单的布尔值的"
      $if:kw "构造是可表达的. 更典型的Lisp风格的" $if:kw
      "增加了将一个整数值与所有其他值区分开来的表达能力, 而域谓词" $int?
      "则允许区分每个整数值与所有其他值的类.")
   ((Figure* #:id "fig-control")
    "带有控制的" (I "Pure Scheme")
    (MB (Tab #:attr* '((columnspacing "1em")) "left left"
             (list (FB "额外的句法") "")
             (list "" (Grammar (list $e $::= (: $..h $\| (Sx $callcc $e)) (Lbl "延续捕获"))
                               (list "" "" (: $\| (Sx $abort $e)) (Lbl "程序停止"))))
             (list (FB "额外的归约步骤") "")
             (list "" (Steps (list (app $E (split1 $callcc $e)) $-->
                                   (app $E (split1 $e (Lam (list $x) (Sx $abort (app $E $x))))) "")
                             (list (app $E (split1 $abort $e)) $--> $e ""))))))
   (H3* "非局部控制" #:id "sec-nonlocal")
   (P "在非局部控制抽象的语境中出现了一个更有意思的表达力格局. " (I "Idealized Scheme") "有运算"
      $abort "和" $callcc ". 前者放弃当前的求值上下文, 实现了一种简单的错误处理形式. "
      "后者把它的子表达式应用于当前控制状态的一个抽象, 允许对控制流进行几乎任意的操纵. 它的名字代表"
      (Q "call with current continuation") " (以当前延续调用), 因为Scheme的术语仿照指称语义把控制状态的抽象称为"
      (Q "延续") ". " (Ref "fig-control") "规定了带有这两个控制算子的" (I "Pure Scheme")
      "的句法和一个简单的归约语义. 我们把整个扩张称为" (PS "control") "; " (_ $cong $c+a)
      "表示它的操作等价. " (PS "control") "的两个有意思的保守限制是"
      (&= (PSm $abort) (: (Mtext "Pure Scheme" #:attr* '((mathvariant "italic"))) $+ $abort)) "和"
      (&= (PSm $callcc) (: (Mtext "Pure Scheme" #:attr* '((mathvariant "italic"))) $+ $callcc))
      ", 它们各自的操作等价分别为" (_ $cong $a) "和" (_ $cong $c) ".")
   (P "有了" (Ref "fig-control") "的语义, 验证这些扩张在" (I "Pure Scheme")
      "上是保守的是平凡的. 这个语义构成了" $abort "和" $callcc
      "的一个简单的等式演算的基础, 并允许对带有控制运算的程序进行简单的, 类似代数的推理 "
      (Cites 12 13) ". 所有这三个语言都比" (I "Pure Scheme") "更富表达力.")
   ((Proposition #:id "prop-control")
    (I "Pure Scheme") "不能宏表达非局部控制构造: 相对于" (PSm $abort) ", " (PSm $callcc) "和"
    (PS "control") ", " (I "Pure Scheme") "不能宏表达" $abort "或" $callcc ".")
   (let* ((L1 (Lam (list $f) (Sx (Sx $f $s0) Ω)))
          (L2 (Lam (list $f) Ω)))
     ((proof #:n "梗概")
      "证明依赖于" (Ref "thm-opeq") ", 即" $abort "和" $callcc "的加入使" (I "Pure Scheme")
      "上的操作等价失效. 一个典型的例子{原注: 这个例子是理论" (Q "延续")
      "社区中的一个民间定理例子, 但它也被Meyer和Riecke用来论证延续的" (Q "不合理性") " "
      (Cites 26) ".} 是操作等价"
      (MB (: L1 (Eqv $ps) L2) ".")
      "正如在" (Ref "prop-macro-cbn-cbv") " (ii) 的证明中所论证的{译注: 原文此处写作"
      (Q "Proposition 3.15(i)") ", 但相应的论证出现在 (ii) 中.} , 这两个过程在函数式的设定中是等价的: "
      "当应用于一个值时, 二者都发散. 容易验证这个论证在" (I "Pure Scheme") "中仍然成立."
      (P "然而, 有了" $abort "和" $callcc ", 就存在使这个等价失效的上下文. 两个例子是"
         (Sx $alpha (Lam (list $x) (Sx $abort $x))) "和" (Sx $callcc $alpha)
         ". 第一个表达式与这些上下文复合后求值为" $s0 ", 而第二个表达式在同样的上下文中发散:"
         (MB (: L1 (NEqv $x) L2) ".")
         "其中" $x "取遍" (&cm $a $c) "和" $c+a ".")))
   (P "下一个自然的问题是, 这两个控制运算是相关的, 还是提供了不同的设施. 下面的命题表明, 在"
      (I "Idealized Scheme") "中, 这两者实际上是对核心语言表达能力的相互独立的增强."
      "{原注: " $abort "的不可表达性看来是我们对Scheme建模方式的一个人为产物. 一个更现实的Scheme"
      (Em "系统") "模型 (相对于Scheme语义 " (Cites 35) " 而言) 将不得不包括交互循环, 它为控制动作提供了一个定界符 "
      (Cites 9) ". 通过在" (PS "control") "中包括这个定界符的一个适当版本, " $abort
      "就成为可以宏表达的了, 它是" $callcc "与控制定界符的一个组合 " (Cites 39)
      ". 换一种说法, 交互式编程系统实际上为编程语言增加了表达能力. Peter Lee [私人通信] 指出了这一现象的另一个例子: "
      "加入一个read-eval-print循环也会把真正的, 不可消去的多态引入一个像" (: Λ^t $+ $let)
      "这样的语言, 方法是提供带有开放式的体表达式的顶层" $let
      "声明. 这样的交互式编程环境为其底层语言增加了能力这一事实表明, 它们应当作为语言标准的一部分被规定!}")
   ((Proposition #:id "prop-abort-callcc")
    "控制构造" $abort "和" $callcc "不能相互表达:"
    (Item "i" "相对于" (PS "control") ", " (PSm $abort) "不能宏表达" $callcc " " (Cites 39) ".")
    (Item "ii" "相对于" (PS "control") ", " (PSm $callcc) "不能(宏)表达" $abort "."))
   (let* ((C (lambda (a) (Sx $Bif (Sx $f (Lam (list $k) (Sx (Sx $k $s1) Ω)))
                             (Sx $Bif (Sx $f (Lam (list $k) (Sx (Sx $k a) Ω))) $s0 $s1)
                             Ω))))
     ((proof #:n "梗概")
      (I "(i)") " 第一个论断的证明表明" $callcc "破坏了" (PSm $abort) "中的操作等价. 一个典型的例子是"
      (: (app $C $s1) (Eqv $a) (app $C Ω)) ", 其中"
      (MB (&= (app $C $alpha) (C $alpha)))
      "只有当过程" $f "调用它的参数, 并且这次调用能够返回一个结果时, 这两个项才可能不同. 在"
      (PSm $abort) "中这是不可能的, 因为表达式要么产生一个值, 要么发散, 要么中止. 因此, " $f
      "的第一个参数的体" (Lam (list $k) (Sx (Sx $k $s1) Ω)) "要么中止要么发散, 但肯定不能返回一个值. "
      "然而, 加入" $callcc "之后, 一个把" $f "绑定到"
      (MB (Lam (list $x) (Sx $callcc $x)))
      "的上下文能够区分项" (app $C $s1) "与" (app $C Ω) ": " (: (app $C $s1) (NEqv $c+a) (app $C Ω)) "."
      (P (I "(ii)") " 第二个论断是" (Ref "cor-nonexpressible") "的一个推论, 即存在一个带有" $abort
         "表达式的程序, 对它不可能找到一个操作等价的" $callcc "表达式. 这个程序是"
         (Sx (Lam (list $d) Ω) (Sx $abort $s1)) "; 它是" (PSm $callcc) "上的上下文"
         (Sx (Lam (list $d) Ω) $alpha) "与一个" $abort "表达式的复合.")
      (P (PSm $callcc) "中不存在与" (Sx $abort $s1)
         "操作等价的表达式, 这由如下性质得出: 受限语言中的表达式不能消去它们的求值上下文. 更技术性地说, 如果"
         (app $E $e) "是" (PS "control") "上的一个程序, 使得所有" $abort "表达式的出现都具有形式"
         (Sx $abort (app $E $e^)) " (对某个" $e^ "), 那么要么" (&-->* (app $E $e) (app $E $v)) ", 要么"
         (: $e (Eqv $c+a) Ω) ". 这个辅助论断的证明是对下面陈述中的" $n "进行的一个常规归纳:"
         (Blockquote
          (P (I "如果" (&-->n (app $E $e) (app $E $e^)) ", 那么要么 (1) " $e^ "是一个值, 要么 (2) " $e^
                "包含一个卡住的可约式, 要么 (3) 存在一个" $e^^ "使得" (&--> (app $E $e^) (app $E $e^^))
                "并且" (app $E $e^^) "满足上面的条件.")))
         "由于" (PSm $callcc) "上的表达式不包含任何" $abort
         "表达式, 它平凡地满足辅助论断的前件. 因此, 它要么发散, 要么返回一个值, 从而不能与一个"
         $abort "表达式互换而不影响一个" (PS "control") "程序的行为.")
      (P "由包含" (Sx $abort $s1) "的程序的存在以及与之操作等价的表达式的不存在, 得出" (PSm $callcc)
         "在" (PS "control") "中不能表达" $abort ".")))
   (P "前面的命题不仅确立了" (I "Idealized Scheme") "的控制算子之间的形式表达力关系, 而且还为"
      (Ref "thm-opeq") "中的第二个论断提供了一个具体的例子.")
   (named-div "theorem" "定理3.14 (重述)."
              (I "设" (&= $Ls_1 (Ext $Ls_0 $Fs*)) "是" $Ls_0 "的一个保守扩张")
              "{译注: 原文此处写作" (Q "conservative restriction") ", 应为笔误.}"
              (I ". 设" (_ $cong $0) "和" (_ $cong $1) "分别是" $Ls_0 "和" $Ls_1 "的操作等价关系.")
              (Item "ii" (I "(i) 的逆不成立. 也就是说, 存在这样的情形: " $Ls_0 "不能表达某些设施" $Fs*
                            ", 尽管" $Ls_1 "的操作等价关系限制到" $Ls_0 "上与" $Ls_0 "的操作等价关系相同, 即"
                            (&= (_ $cong $0) (Pr (_ $cong $1) $\| $Ls_0)) ".")))
   (let* ((C^ (&prime $C))
          (Abs (lambda (e) (Sx (Lam (list $x) (Sx $abort (Pr $x))) (Thunk e))))
          (Dargs (lambda (f) (appl $D $e (f $e_1) $..h (f $e_n)))))
     ((proof)
      "由前面的命题, 我们知道" (PSm $callcc) "不能表达" $abort ". 为了完成证明, 我们只需证明"
      (PSm $callcc) "的操作等价关系是" (PS "control") "的操作等价关系的一个子集: "
      (&sube (_ $cong $c) (Pr (_ $cong $c+a) $\| (PSm $callcc))) "; 另一个方向是显然的."
      (P "假设" (: $e (NEqv $c+a) $e^) ". 我们证明" (: $e (NEqv $c) $e^) ". 假设有一个上下文" $C
         "能够在" (PS "control") "中区分" $e "和" $e^ ". 如果这个上下文也是" (PSm $callcc)
         "上的一个上下文, 结论是直接的. 否则, " $C "包含若干个" $abort "表达式, 并且存在一个上下文"
         (appl $D $alpha $alpha_1 $..h $alpha_n) "使得"
         (MB (&= (app $C $alpha) (appl $D $alpha (Sx $abort $e_1) $..h (Sx $abort $e_n))) "."))
      (P "现在设" $a "是一个不在" $C "中出现的变量, 并如下定义上下文" (app C^ $alpha)
         "{译注: 原文此处写作" (app C^ $e) ".} :"
         (MB (&= (app C^ $alpha)
                 (Sx (Sx $callcc (Lam (list $a) (Thunk (appl $D $alpha (Sx $a (Thunk $e_1)) $..h (Sx $a (Thunk $e_n))))))))))
      (P "接下来, 我们证明" (Eval0 (app $C $e)) "成立当且仅当" (Eval0 (app C^ $e))
         "成立. 首先, 程序" C^ "经过若干管理性步骤求值为一个中间程序:"
         (MB (&-->+ (app C^ $e) (Dargs Abs)))
         "其次, 由按值调用" $beta "公理的一个推广版本,"
         (MB (: (Abs $e_i) (Eqv $c+a) (: (Sx $abort $e_i) ",")))
         "因此"
         (MB (Dargs Abs))
         "终止当且仅当"
         (MB (&= (Dargs (lambda (e) (Sx $abort e))) (app $C $e)))
         "终止. 同样的分析对程序" (app $C $e^) "成立, 于是我们证明了上下文" (app C^ $alpha) "区分" $e "和"
         $e^ ": " (: $e (NEqv $c) $e^) ".{原注: 从" (app $C $e) "到" (app C^ $e)
         "{译注: 原文此处写作" (app $C $e^) ", 应为笔误.} 的变换不是一个同态的翻译, 因为它改变了程序的顶层结构. "
         "由于这样的翻译可以把一个程序编码为一个整数, 把一个解释器编码为整数上的一个函数, "
         "如果我们允许对程序作这样的全局改变, 一个具有所有可计算函数的受限语言就能够表达任何特性.}")))
   (P "总之, 我们已经证明了在表达能力方面, " (PS "control") "同时扩张了" (PSm $abort) "和" (PSm $callcc)
      ", 而后两者又各自扩张了" (I "Pure Scheme") "本身. 一个有意思的地方是, 从" (PSm $abort) "到"
      (PS "control") "的扩张与从" (PSm $callcc) "到" (PS "control")
      "的扩张在性质上是不同的. 我们预计这一点将成为进一步研究的课题.")
   (H3* "赋值" #:id "sec-assignment")
   (P "对" (I "Pure Scheme") "的最后一个添加是" $set! "构造, 即Scheme形式的赋值语句. 像在传统的类Algol编程语言中一样, "
      $set! "-表达式破坏性地改变一个标识符到一个值的绑定. " (Ref "fig-state") "给出了" (PS "state")
      "的一个简单的归约语义, " (PS "state") "即带有" $set! "和" $letrec " (用于带有初始" (Em "值")
      "的变量的递归声明) 的" (I "Pure Scheme") ". 显然, " (PS "state") "是" (I "Pure Scheme")
      "的一个保守扩张; 新的语义是一个用于推理" (PS "state") "中的操作等价的等式演算的基础 " (Cites 11 12) ".")
   ((Proposition #:id "prop-set")
    (I "Pure Scheme") "不能表达" $set! "和" $letrec ".")
   (let* ((f0 (Sx $f $s0))
          (L (Sx (Lam (list $d) f0) f0)))
     ((proof #:n "梗概")
      "考虑表达式" L ", 它两次包含同一个子表达式" f0 ". 在像" (I "Pure Scheme")
      "这样的函数式语言中, 这两个子表达式返回同一个值 (如果有的话), 并且由于第一个子表达式的值被丢弃, 这个表达式与"
      f0 "是操作等价的:"
      (MB (: L (Eqv $ps) f0) ".")
      "在" (Ref "fig-opeq") "的证明系统中验证这个等价是直接的."
      (P "在扩张的语言中, 这不再成立. 考虑上下文"
         (MB (&= (app $C $alpha) (Sx $letrec (Sx $f (Lam (list $x) (Sx $set! $f (Lam (list $x) Ω)))) $alpha)) ",")
         "它声明了一个过程" $f ". 在第一次应用时, 这个过程修改它的声明, 使得第二次调用导致发散. "
         "因此, 只使用一次该函数的表达式收敛, 但使用两次的表达式发散:"
         (MB (: L (NEqv $set!:sub) f0) "."))))
   ((Figure* #:id "fig-state")
    "带有状态的" (I "Pure Scheme")
    (let* ((LR (lambda (b e) (Sx $letrec b e)))
           (B1 (lambda (x v) (bra0 (split1 x v))))
           (dots (Pr $..h)))
      (MB (Tab #:attr* '((columnspacing "1em")) "left left"
               (list (FB "额外的句法") "")
               (list "" (Grammar (list $e $::= (: $..h $\| (Sx $set! $x $e)) (Lbl "赋值"))
                                 (list "" "" (: $\| (Sx $letrec (Pr (B1 $x $v) $..h) $e)) (Lbl "递归定义"))))
               (list (FB "扩展的语义") "")
               (list "" (Txt (Eval0 $e) "成立当且仅当对于某个" $v "有" (&-->* $e $v) "或"
                             (&-->* (LR $empty-par $e) (LR dots $v))))
               (list (FB "额外的求值上下文") "")
               (list "" (: $E $::= (: $..h $\| (Sx $set! $x $E))))
               (list (FB "额外的归约步骤") "")
               (list "" (Steps
                         (list (LR dots (app $E (Sx $f $v $..h))) $--> (LR dots (app $E (δ $f $v $..h)))
                               (Txt "若" (δ $f $v $..h) "有定义"))
                         (list (LR dots (app $E (split1 (Lam (list $x_1 $..h) $e) $v_1 $..h))) $-->
                               (LR (Pr $..h (B1 $x_i $v_i) $..h) (app $E (Subst $e $x_j $v_j $..h $..h)))
                               (Txt "若" (&cm $x_i $..h) "是可赋值的, 而" (&cm $x_j $..h) "不是可赋值的"))
                         (list (LR (Pr $..h (B1 $x $v) $..h) (app $E $x)) $-->
                               (LR (Pr $..h (B1 $x $v) $..h) (app $E $v)) "")
                         (list (LR (Pr $..h (B1 $x $u) $..h) (app $E (Sx $set! $x $v))) $-->
                               (LR (Pr $..h (B1 $x $v) $..h) (app $E $v)) "")
                         (list (LR (Pr (B1 $x $v) $..h) (app $E (LR (Pr (B1 $y $u) $..h) $e))) $-->
                               (LR (Pr (B1 $x $v) $..h (B1 $y $u) $..h) (app $E $e)) "")))))))
   (P "不出所料, 赋值增加了" (I "Idealized Scheme")
      "的表达能力. 我们不加证明地补充一点: Scheme形式的赋值等价于带有破坏性更新运算但没有域谓词的单元.")
   (H3* "不求值的构造子" #:id "sec-nonevaluating")
   (P "函数式语言常常使用按名调用的参数传递协议, 而不是" (I "Pure Scheme")
      "的按值调用技术. 或者, 这样的语言提供不求值其参数的数据构造子, 比如" (Sf "cons") " "
      (Cites 15) ". 一个广为接受的信念是, 在有高阶过程抽象的情况下, 这样的设施是多余的.")
   ((Figure* #:id "fig-cons")
    (I "Pure Scheme") "(" $cons$ ")"
    (MB (Tab #:attr* '((columnspacing "1em")) "left left"
             (list (FB "求值上下文") "")
             (list "" (: $E $::= (: $alpha $\| (Sx $u $..h $E $e $..h))
                         (Side "其中" (&= $u (&setminus $v (cur0 $cons$))))))
             (list (FB "额外的归约步骤") "")
             (list "" (Steps (list (app $E (split1 (Sx $cons$ $e_1 $e_2) $s1)) $--> (app $E $e_1) "")
                             (list (app $E (split1 (Sx $cons$ $e_1 $e_2) $s2)) $--> (app $E $e_2) ""))))))
   (P "正如上一章所示, 按值调用语言不能表达按名调用抽象. 这个结果在" (I "Pure Scheme")
      "的扩展框架中也成立. 然而, 引入不求值的数据构造子要更微妙一些. 为了更彻底地研究这个问题, 我们考虑"
      (I "Pure Scheme") "的两个不同的保守扩张, 每个都包含一种不同形式的按名调用构造子. 第一个扩张"
      (PS "lazy") "把这个构造子作为一个第一级函数提供:"
      (MB (Grammar (list $v $::= (: $..h $\| $cons$) (Lbl "按名调用的cons"))
                   (list "" "" (: $\| (Sx $cons$ $e $e)) (Lbl "&quot;惰性&quot;值"))))
      "为简单起见, " (Q "惰性") "值是函数, " $s1 "和" $s2 "用作选择器参数. " (Ref "fig-cons")
      "包含了归约关系的相应扩张. 尽管不等价于完整的按名调用抽象, 加入这样一个单一的按名调用原语仍然引入了新的语义能力. "
      "这个陈述的证明很容易从" (Ref "prop-macro-cbn-cbv") "推导出来.")
   (P "第二个扩张" (PS "delayed") "是第一个扩张的一个限制. 不求值的构造子不再是一个第一级函数, 而只以一阶的形式可用:"
      (MB (Grammar (list $v $::= (: $..h $\| (Sx $cons$ $e $e)) (Lbl "&quot;惰性&quot;值"))))
      "归约关系保持不变 (" (Ref "fig-cons") "). 正是这个受限的扩张在" (I "Pure Scheme") "中是可表达的.")
   ((Proposition #:id "prop-cons")
    "相对于" (PS "delayed") ", " (I "Pure Scheme") "能够宏表达" $cons$ ".")
   ((proof)
    "所需的句法抽象是"
    (MB (&= (Sx $cons$ $alpha_1 $alpha_2)
            (Lam (list $s) (Sx $Bif (Sx $zero? (Sx $1- $s)) $alpha_1
                               (Sx $Bif (Sx $zero? (Sx $1- (Sx $1- $s))) $alpha_2 Ω)))))
    "容易验证, 相应的翻译满足原来的函数的归约子句. 结果由" (Ref "cor-macro") "得出.")
   ((Remark* #:id "rem-9")
    (B "(弱可表达性)") " 如果扩张的语言包含惰性值的选择器函数, 那么出于与" $Bif ", " $true:sf
    "和" $false:sf "只是" (B "弱") "可表达的同样的原因 (见" (Ref "rem-8") "), 新的值将只是"
    (B "弱") "可表达的.")
   (H2. "简洁性猜想" #:id "sec-conciseness")
   (P "如果一个编程语言能够表示 (整数上的) 所有可计算函数, 那么对于一个更富表达力的语言中的每个程序, "
      "它都包含一个在功能上等价的对应物. 这就引出了一个问题: 既然在较简单的语言中已经存在等价的程序, "
      "那么用更富表达力的语言编程到底有什么好处? 根据可表达构造的定义, 表达力较弱的语言中的程序, "
      "与更富表达力的语言中功能等价的程序相比, 通常具有全局上不同的结构. "
      "但是, 关于用更富表达力的语言编程, 我们真的就只能说这么多吗?")
   (P "通过研究一些例子, 我们得出了这样的结论: 表达力较弱的语言中的程序会展现出编程模式的重复出现, "
      "而这种面向模式的风格对编程过程是有害的. 为了说明我们的观点, 我们首先给出两个例子. "
      "第一个例子比较完整的Scheme和没有赋值的Scheme的变体中的两个等价程序."
      "{原注: 这个比较是表达力讨论的民间传说的一部分 " (Cites '(24 "165"))
      "; 这个特定的例子改编自我们以前关于赋值的等式语义的论文 " (Cites 11) ".} 考虑下面的程序片段:"
      (CodeB "(let (...
      [TransManager (let (TransCounter 0)
                      (lambda (TransType)
                        (if (counter? TransType)
                            TransCounter
                            (begin
                              (set! TransCounter (add1 TransCounter))
                              BODY))))]
      ...)
  ... (TransManager t1) ...)"))
   (P "这个程序首先把变量" (I "TransManager") "绑定到一个过程, 这个过程处理事务, 同时统计它执行了多少个事务. "
      "这个过程通过在它的私有作用域中分配一个初始值为0的局部变量" (I "TransCounter")
      "来完成计数. 对于随后每个真正的事务, 这个过程都使用一个赋值把" (I "TransCounter")
      "增加1. 有一种适当类型的特殊事务可以查询过去的事务的数目.")
   (P "用" (I "Pure Scheme") " " -- " 或任何其他没有赋值的函数式语言 " --
      " 写的程序必须以不同的方式实现事务计数. 例如, 上面的程序片段将不得不被改写成类似下面的代码:"
      (CodeB "(let (...
      [TransManager (lambda (TransType TransCounter)
                      (if (counter? TransType)
                          TransCounter
                          (cons (add1 TransCounter)
                                BODY)))]
      [TransCounter 0]
      ...)
  ... (let (result (TransManager t1 TransCounter))
        (let ([TransCounter (car result)]
              [ProperResult (cdr result)])
          ...)))"))
   (P "这个函数式版本的程序在与事务管理器过程" (Em "相同") "的作用域中声明一个用于事务计数的变量, "
      "而事务管理器过程现在把计数器的当前值作为一个额外的参数. 在事务完成时, " (I "TransManager")
      "返回一个序对, 其第一个分量是增加后的计数器值, 第二个分量是事务的真正结果. 所有对"
      (I "TransManager") "的调用都把" (I "TransCounter")
      "的当前值作为一个额外的参数传递. 最后, 在每个调用点还有一些额外的代码, 以所需的方式拆解结果.")
   (P "这个函数式版本提供了许多简化代码的机会. 具体来说, 如果事务是一个真正的事务, "
      "事务过程的每个调用点都可以立即更新计数器; 如果事务要求查询以前调用的次数, 调用点可以返回计数器的值:"
      (CodeB "(let (...
      [TransManager (lambda (TransType) BODY)]
      [TransCounter 0]
      ...)
  ... (let (TransCounter (add1 TransCounter))
        (TransManager t1)
        ...))"))
   (P "但是, 即使在尽可能地简化了函数式版本之后, 它也总是包含大量重复出现的" $add1 "表达式, 每个"
      (I "TransManager") "的调用点一个, 分布在整个程序之中.")
   (P "第二个例子涉及控制算子的使用. 设想一个由若干模块组成的大型函数式程序. "
      "这些模块的接口有以 (变体形式的) 参数描述给出的完全形式化的规范. "
      "现在假设由于程序需求的某种扩展, 其中一个模块需要具有停止 (修订后的) 程序执行的能力. "
      "在函数式的设定中, 这个任务是通过把程序的相关部分转换为 (简化的) 延续传递风格来完成的. "
      "具体来说, 每个 (传递地) 使用这个关键模块的函数都把计算的其余部分的一个函数抽象传递给关键模块, "
      "并且它的调用点都处在这样的位置上: 返回之后不需要再做任何工作. 于是, 停止还是继续执行程序的其余部分就取决于关键模块了. "
      "如果需要前者, 模块就丢弃这个额外的参数; 否则, 它就在某个中间结果上调用这个参数. "
      "然而, 这种编程风格要求对原来的, 不会中止的程序作根本性的改变. 首先, 关键模块的接口现在必须表明该模块可能中止程序执行. "
      "其次, 也是更重要的, 与关键模块有联系的函数的每个调用点的代码现在都必须满足特殊的条件. "
      "同样, 和上面的例子一样, 存在其他的替代方案, 但对于其中的每一个, 缺少一个不可表达的设施, 这次是"
      $abort "运算, 都会导致编程模式在整个程序中出现.")
   (P "基于这些例子以及其他具有类似风格的例子, 我们开始相信, "
      "缺乏表达力的主要负面后果是大量用于弥补缺失的, 不可表达的构造的编程模式. "
      "显然, 关于这个问题的一个更具体的猜想必须回答这样一个问题: 哪些程序真正从更大的语言的额外表达能力中受益, "
      "因为并非所有程序都受益. 一个相对朴素的回答是, 改进的程序以一种合理的, 可观察的方式使用不可表达的构造. "
      "一个没有合理地使用赋值的Scheme程序的例子是这样一个函数: 它唯一的赋值语句出现在过程入口处并且影响参数. "
      "对" (Q "可观察的方式") "这一概念的一个更形式化的处理可以是这样的想法: "
      "一个合理地使用了额外特性的程序必须能够被变换为一个能够见证受限语言中的短语之间的操作区别的上下文. "
      "尽管对于" (Q "构造的合理使用") ", 甚至对于" (Q "编程模式")
      ", 都缺少一个好的定义, 我们仍然冒昧地提出下面这个关于使用富有表达力的编程语言的猜想.")
   (named-div "theorem" "简洁性猜想."
              (I "更富表达力的编程语言中以合理的方式使用额外设施的程序, 比表达力较弱的语言中的等价程序包含更少的编程模式."))
   (P "编程模式最令人不安的后果是, 无论对于人类读者还是对于处理程序的程序, 它们都是理解程序的障碍. 在上面的"
      (I "TransManager") "例子中, 只有全局的程序分析才能验证" $add1
      "表达式确实在统计事务的数目. 更糟的是, 对于按名调用函数式设定中的一个延续传递风格的子程序, 存在两种不同的解释: "
      "它可能实现了某种精巧的控制结构, 也可能实现了一个按值调用协议 " (Cites 34)
      ". 只有对延续传递程序片段的细节进行彻底的分析, 才能揭示编程模式出现背后的真正目的. "
      "因此, 使用富有表达力的语言的主要好处似乎在于, 能够用简单的语句把编程模式抽象掉, "
      "并以尽可能简洁的方式陈述程序的目的.")
   (H2. "相关工作" #:id "sec-related")
   (P "定义和比较编程语言表达能力的最早尝试是Chandra, Hewitt, Manna, Paterson等人在七十年代早期和中期关于比较程序模式学的工作 "
      (Cites 6 32) ". 程序模式学研究这样的编程语言: 它们具有一个简单的控制构造集合 (例如" (Kw "while")
      "循环程序或者递归方程), 以及" (Em "未解释的") "常量和函数符号. 和没有算术的谓词逻辑一样, "
      "关于这样的未解释的程序模式, 某些问题是可以判定的. 此外, 这些语言不是通用的, "
      "因此比较基于不同的控制构造集合, 或者基于把一部分函数符号解释为诸如栈, 数组, 队列这样的数据结构上的运算所能计算的函数的集合, 是有意义的. "
      "在有完整算术的情况下, 也就是在有带加法和乘法函数的整数表示的情况下, "
      "这种方法就不再能比较编程语言的表达能力了, 因为一切都可以被编码, 所有函数都变得可计算.")
   (P "第二种方法属于Fortune等人 " (Cites 14)
      ". 他们的基本观察是, 没有构造发散程序的设施的静态类型语言只能编码全可计算函数的一个子集. 例如, 简单类型"
      $lambda "演算语言能够定义初等递归函数, 而该演算的二阶版本则包含" $epsilon_0
      "初等递归函数. 和程序模式学一样, 这种方法关键地依赖于所考虑的语言不是通用的这一事实. "
      "尽管这两种方法阐明了关于数据结构和类型结构的表达力的一些问题, 它们不可能适用于成熟的编程语言, "
      "因为从程序员的角度来看, 把表达力等同于计算能力是没有意思的.")
   (P "最近, Hoare " (Cites 20) " 提出根据编程语言的编程构造所满足的等式和不等式定律来对编程语言进行分类. "
      "他用一系列例子说明了这个想法. 这些定律基于指称语义, 而指称语义相对于操作等价通常是可靠的. "
      "鉴于我们那些把表达力与编程语言中操作等价的有效性联系起来的定理, "
      "这种方法似乎是将语言的表达力形式化或者对其进行比较的一个相关的尝试.")
   (P "Williams " (Cites 45) " 考察了形式系统, 特别是编程语言中语义约定的一整系列形式化技术. "
      "他的工作从形式系统的应用性扩张和定义性扩张的想法开始, 但也考虑了在计算设定中更相关的技术, 例如编译和解释. "
      "Williams研究的目标是比较形式化技术, 而不是研究编程语言的表达力. 他的一些结果可能与我们的工作将来的扩展相关.")
   (P "一项次要的相关工作是对数学模型的完全抽象性质 " (Cites 25 31 33) " 以及函数在" $lambda "演算中的可表示性 "
      (Cites 3 4) " 的研究. 在许多情况下, 一个编程语言的自然的指称模型包含过多的元素, "
      "以至于操作等价的短语具有不同的数学含义. 由于从一个模型反向构造出一个编程语言是相对容易的, "
      "没有完全抽象性质的模型的相等关系直接对应于一个保守扩张的操作等价. 因此, 这样的模型自然地导致不可表达的编程构造的发现. 在"
      $lambda "演算语言的框架中, 这样的设施是不需要所有参数的值就能确定其结果的多参数函数 " (Cites 33 1)
      ". 然而, 对完全抽象的研究并不能提供对语言表达能力的真正洞见. 一方面, 新设施的发现直接依赖于模型的选择. 例如, "
      Λ_n "的一个直接模型需要上面提到的利用确定性并行的设施, 而一个延续模型则导致关于延续的运算以及对这些运算的限制 "
      (Cites 39) ". 另一方面, 由" (Ref "thm-opeq")
      "我们也知道, 操作等价关系的改变只是编程构造不可表达的一个充分条件, 而不是必要条件. 简而言之, "
      "关于完全抽象的研究是对表达力研究的一个有价值的贡献, 但不能取代它 (见" (Ref "prop-macro-cbn-cbv") ").")
   (H2. "迈向形式化的编程语言设计空间" #:id "sec-design-space")
   (P "在前面的几章中, 我们发展了关于比较编程语言表达能力的形式框架的若干想法. 基于文献中的非形式论断, 我们论证了"
      (Blockquote (P "编程语言比较的关键在于限制编程语言之间所允许的翻译的集合."))
      "具体来说, 我们提出"
      (Blockquote (P "语言之间的翻译应当尽可能多地保持程序的结构.")))
   (P "把这个原则应用到保守的语言扩张上, 产生了一系列判定额外的算子是否增加表达能力的标准. 作为一个具体的例子, 我们考虑了"
      (I "Pure Scheme") " (一个简单的函数式编程语言) 的若干语言扩张, 并发现我们的形式化表达力结果与文献中直觉性的想法很接近.")
   (P "比较编程语言的最重要的标准表明, 表达能力的增加可能会破坏程序员可能已经习惯了的核心语言的语义性质 ("
      (Ref "thm-opeq") "). 除了别的以外, 语言扩张使操作定律失效, 这意味着对于核心语言中表达式的语义分析现在需要考虑更多的区别. "
      "另一方面, 使用更富表达力的语言似乎通过使程序更简洁, 更抽象而促进了编程过程 (简洁性猜想). 放在一起, 这个结果说明"
      (Blockquote (P "表达能力的增加与" (Q "自然的") " (数学上吸引人的) 操作等价的集合的缩小相关."))
      "一个有意思的挑战是, 找到语言的富有表达力的扩张, 其额外的设施不使操作定律失效."
      "{原注: 这不应与编译器注解相混淆, 编译器注解也保持操作等价, 但并不增加语言的表达能力, "
      "例如用于指示并行求值机会的future " (Cites 2 19) " 以及函数式语言中的单线程破坏性更新 " (Cites 18) ".}")
   (P "当前的框架只是朝向形式化的编程语言设计空间的第一步. 一方面, 在能够判断我们的比较关系的一般有用性之前, "
      "我们必须更深入地研究它对于任意语言的情况. 另一方面, 我们对语言翻译的限制的集合显然不是比较编程语言的唯一有意思的基础. "
      "存在一整系列可行的限制, 它们产生其他的表达力概念, 这些替代方案也值得探索. 最后, "
      "我们还没有着手解决从表达力论断推导出性质的问题, 但预计将来会这样做. 从长远来看, "
      "我们希望某种语言表达力的理论能够发展成为编程语言设计空间的一个形式理论, "
      "并且这样的理论能够帮助程序员为解决一个问题选择正确的构造集合.")
   (P (B "致谢.") " Dan Friedman坚持认为, 用过程或宏实现来理解新的编程构造, 优于基于解释器的实现, "
      "从而把我的注意力引向了表达力的想法. 与Bruce Duba和Mitchell Wand的交谈为在这个方向上的进一步工作提供了动力. "
      "Bob Harper指出了与逻辑的关系, 这最终导致了现在的形式化. Tim Griffin评论说我最初的方法过于关注宏表达力, "
      "这使我的努力转向了" (Ref "sec-expressibility") "中更宽泛的表达力框架. Hans Boehm, Robert Cartwright, "
      "Dan Friedman, Robert Hieb, John Lamping, Scott Smith, Rebecca Selke, Carolyn Talcott, "
      "Mitchell Wand以及我的许多耐心的研讨班学生对材料的表述提出了许多改进建议. 还要感谢Carl Gunter "
      "(University of Pennsylvania), Peter Lee (Carnegie-Mellon University) 和Carolyn Talcott "
      "(Stanford University) 给了我在把这些想法写成现在的形式之前向更广泛的听众介绍它们的机会. "
      "最后, POPL'88委员会的成员以及ESOP'90和这期Science of Computer Programming特刊的匿名审稿人的意见揭示了早期草稿中的弱点.")
   (H2. "参考文献" #:id "sec-references")
   (P "{译注: 以下条目中的几处拼写错误 (Sankappanavar, Cliffs, computation, Practice) 已直接改正.}")
   (Bib
    (list "Abramsky, S. The lazy " $lambda "-calculus. In " (I "Declarative Programming")
          ", D. Turner (ed). Addison Wesley, 1988, 65–116.")
    (list "Baker, H.G. and C. Hewitt. The incremental garbage collection of processes. In "
          (I "Proceedings of the Symposium on Artificial Intelligence and Programming Languages")
          ". SIGPLAN Notices 12(8), 1977, 55–59.")
    (list "Barendregt, H.P. " (I "The Lambda Calculus: Its Syntax and Semantics")
          ". Revised Edition. Studies in Logic and the Foundations of Mathematics 103. North-Holland, Amsterdam, 1984.")
    (list "Berry, G. Séquentialité de l'évaluation formelle des " $lambda "-expressions. In "
          (I "Proc. 3rd International Colloquium on Programming") ", 1978.")
    (list "Burris, S. and H. P. Sankappanavar. " (I "A Course in Universal Algebra")
          ". Springer Verlag, Berlin, 1981.")
    (list "Chandra, A.K. and Z. Manna. The power of programming features. "
          (I "Journal of Computer Languages") " (Pergamon Press) 1, 1975, 219–232.")
    (list "Church, A. A formulation of the simple theory of types. " (I "Journal of Symbolic Logic")
          " 5(1), 1940, 56–68.")
    (list "Felleisen, M. " (I "The Calculi of Lambda-v-CS-Conversion: A Syntactic Theory of Control and State in Imperative Higher-Order Programming Languages")
          ". 博士论文, Indiana University, 1987.")
    (list "Felleisen, M. The theory and practice of first-class prompts. In "
          (I "Proc. 15th ACM Symposium on Principles of Programming Languages") ", 1988, 180–190.")
    (list "Felleisen, M. and D.P. Friedman. Control operators, the SECD-machine, and the " $lambda
          "-calculus. In " (I "Formal Description of Programming Concepts III")
          ", edited by M. Wirsing. Elsevier Science Publishers B.V. (North-Holland), Amsterdam, 1986, 193–217.")
    (list "Felleisen, M. and D.P. Friedman. A syntactic theory of sequential state. "
          (I "Theor. Comput. Sci.") " 69(3), 1989, 243–287. 初步版本见: "
          (I "Proc. 14th ACM Symposium on Principles of Programming Languages") ", 1987, 314–325.")
    (list "Felleisen, M. and R. Hieb. The revised report on the syntactic theories of sequential control and state. "
          "Technical Report 100, Rice University, 1989年6月. 已被TCS接受.")
    (list "Felleisen, M., D.P. Friedman, E. Kohlbecker, and B. Duba. A syntactic theory of sequential control. "
          (I "Theor. Comput. Sci.") " 52(3), 1987, 205–237. 初步版本见: "
          (I "Proc. Symposium on Logic in Computer Science") ", 1986, 131–141.")
    (list "Fortune, S., D. Leivant, and M. O'Donnell. The expressiveness of simple and second-order type structures. "
          (I "J. ACM") " 30(1), 1980, 151–185.")
    (list "Friedman, D.P. and D.S. Wise. Cons should not evaluate its arguments. In "
          (I "Automata, Languages and Programming") ", S. Michaelson and R. Milner (eds). Edinburgh Univ. Press, 257–284, 1976.")
    (list "Goguen, J., J. Thatcher, and E. Wagner. An initial algebra approach to the specification, correctness, "
          "and implementation of abstract data types. In " (I "Current Trends in Programming Methodology IV")
          ", edited by R. Yeh. Prentice-Hall, Englewood Cliffs, New Jersey, 1979, 80–149.")
    (list "Griffin, T. Notational definition " -- " A formal account. In "
          (I "Proc. Symposium on Logic in Computer Science") ", 1988, 372–383.")
    (list "Guzman, J.C. and P. Hudak. Single-threaded polymorphic lambda-calculus. In "
          (I "Proc. Symposium on Logic in Computer Science") ", 1990, 333–345.")
    (list "Halstead, R. Multilisp: A language for concurrent symbolic computation. "
          (I "ACM Trans. Program. Lang. Syst.") " 7(4), 1985, 501–538.")
    (list "Hoare, C.A.R. The varieties of programming languages. In "
          (I "Proc. International Joint Conference on Theory and Practice of Software Development")
          ". Lecture Notes in Computer Science, Springer Verlag, Berlin, 1989, 1–18.")
    (list "Kleene, S. C. " (I "Introduction to Metamathematics") ", Van Nostrand, New York, 1952.")
    (list "Kohlbecker, E. " (I "Syntactic Extensions in the Programming Language Lisp")
          ". 博士论文, Indiana University, 1986.")
    (list "Landin, P.J. A " $lambda "-calculus approach. In "
          (I "Advances in Programming and Non-numerical Computation")
          ", edited by L. Fox. Pergamon Press, New York, 1966, 97–141.")
    (list "Landin, P.J. The next 700 programming languages. " (I "Commun. ACM") " 9(3), 1966, 157–166.")
    (list "Meyer, A.R. Semantical Paradigms. In " (I "Proc. Symposium on Logic in Computer Science")
          ", 1988, 236–255.")
    (list "Meyer, A.R. and J.R. Riecke. Continuations may be unreasonable. In "
          (I "Proc. 1988 Conference on Lisp and Functional Programming") ", 1988, 63–71.")
    (list "Milner, R. A theory of type polymorphism in programming. " (I "J. Comput. Syst. Sci.")
          " 17, 1978, 348–375.")
    (list "Milner, R., M. Tofte, and R. Harper. " (I "The Definition of Standard ML")
          ". The MIT Press, Cambridge, Massachusetts and London, England, 1990.")
    (list "Morris, J.H. " (I "Lambda-Calculus Models of Programming Languages") ". 博士论文, MIT, 1968.")
    (list "Naur, P. (Ed.). Revised report on the algorithmic language ALGOL 60. "
          (I "Commun. ACM") " 6(1), 1963, 1–17.")
    (list "Ong, L C.-H. Fully abstract models of the lazy lambda-calculus. In "
          (I "Proc. 29th Symposium on Foundation of Computer Science") ", 1988, 368–376.")
    (list "Paterson, M.S. and C.E. Hewitt. Comparative schematology. In "
          (I "Conf. Rec. ACM Conference on Concurrent Systems and Parallel Computation") ", 1970, 119–127.")
    (list "Plotkin, G.D. LCF considered as a programming language. " (I "Theor. Comput. Sci.")
          " 5, 1977, 223–255.")
    (list "Plotkin, G.D. Call-by-name, call-by-value, and the " $lambda "-calculus. "
          (I "Theor. Comput. Sci.") " 1, 1975, 125–159.")
    (list "Rees, J. and W. Clinger (Eds.). The revised" (Sup "3") " report on the algorithmic language Scheme. "
          (I "SIGPLAN Notices") " 21(12), 1986, 37–79.")
    (list "Reynolds, J.C. GEDANKEN " -- " A simple typeless language based on the principle of completeness and the reference concept. "
          (I "Commun. ACM") " 13(5), 1970, 308–319.")
    (list "Reynolds, J.C. The essence of Algol. In " (I "Algorithmic Languages")
          ", edited by de Bakker and van Vliet. North-Holland, Amsterdam, 1981, 345–372.")
    (list "Riecke, J.G. A complete and decidable proof system for call-by-value equalities. In "
          (I "Proc. 17th International Conference on Automata, Languages and Programming")
          ". Lecture Notes in Computer Science, 443. Springer Verlag, Berlin, 1990, 20–31.")
    (list "Sitaram, D. and M. Felleisen. Reasoning with continuations II: Full abstraction for models of control. In "
          (I "Proc. 1990 ACM Conference on Lisp and Functional Programming") ", 1990, 161–175.")
    (list "Steele, G.L., Jr. and G.J. Sussman. Lambda: The ultimate imperative. Memo 353, MIT AI Lab, 1976.")
    (list "Sussman, G.J. and G.L. Steele Jr. Scheme: An interpreter for extended lambda calculus. Memo 349, MIT AI Lab, 1975.")
    (list "Troelstra, A. S. " (I "Metamathematical Investigation of Intuitionistic Arithmetic and Analysis")
          ". Lecture Notes in Mathematics 344. Springer-Verlag, Berlin, 1973.")
    (list "Wand, M. Complete type inference for simple objects. In "
          (I "Proc. Symposium on Logic in Computer Science") ", 1987, 37–44.")
    (list "Wand, M. A types-as-sets semantics for Milner-style polymorphism. In "
          (I "Proc. 11th Symposium on Principles of Programming Languages") ", 1984, 158–164.")
    (list "Williams, J.G. On the formalization of semantic conventions. 草稿版本: 1988年9月. 将发表于"
          (I "Journal of Symbolic Logic") ", 1990."))
   ))
  )
