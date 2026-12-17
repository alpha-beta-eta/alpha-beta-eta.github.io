#lang racket
(provide thunk:bunched_implications.html)
(require SMathML)
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (Txt . x*)
  (apply : (map (lambda (x) (if (string? x) (Mtext x) x)) x*)))
(define (Tab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define split1 (&split 1))
(define split3 (&split 3))
(define split8 (&split 8))
(define split16 (&split 16))
(define (Ap f . x*) (apply split1 f x*))
(define $quad (Mspace #:attr* '((width "1em"))))
(define (Side . x*) (: $quad (apply Txt x*)))
(define (Bold s) (Mi s #:attr* '((mathvariant "bold"))))
;connectives
(define $wand (Mo "&minus;&lowast;"))
(define $ast (Mo "&lowast;"))
(define $lolli (Mo "&multimap;"))
(define $otimes (Mo "&otimes;"))
(define $with (Mo "&amp;"))
(define $bang (set-compact (Mo "!")))
(define $nvdash (Mo "&nvdash;"))
(define $models (Mo "&models;"))
(define $nmodels (Mo "&nvDash;"))
(define $colon0 (set-compact (Mo ":")))
(define $? (Mo "?"))
(define $?- (Mo "?-"))
(define $->C (_ $-> $C:script))
(define-infix*
  (&models $models)
  (&nmodels $nmodels)
  (&vdash $vdash)
  (&colon0 $colon0)
  (&? $?)
  (&?- $?-)
  (&->C $->C)
  (&wand $wand)
  (&ast $ast)
  (&lolli $lolli)
  (&otimes $otimes)
  (&with $with)
  (&nvdash $nvdash))
(define-@lized-op*
  (@wand &wand)
  (@ast &ast)
  (@lolli &lolli)
  (@conj &conj)
  (@disj &disj))
(define (&bang x) (: $bang x))
(define $new (Bold "new"))
(define $forall_new (_ $forall $new))
(define $exists_new (_ $exists $new))
(define $vellip (Mo "&vellip;"))
(define $pl (Mi "p" #:attr* '((mathvariant "normal"))))
(define $cell (Bold "cell"))
(define $Term (Bold "Term"))
(define $Prop (Bold "Prop"))
;bunches
(define $emp (: $lc0 $rc0))
(define $emp_m (_ $emp $m))
(define $emp_a (_ $emp $a))
(define Γ^ (&prime Γ))
(define Δ^ (&prime Δ))
(define (Vd G p) (&vdash G p))
(define (Nvd G p) (&nvdash G p))
;rules
(define (&rull label . x*)
  (: (apply &rule x*) label))
(define (Ax label j)
  (: (~ #:attr* '((displaystyle "true")) (Mrow) j) label))
(define (RuleTab . row*)
  (MB (apply Tab #:attr* '((rowspacing "1.2em") (columnspacing "4em"))
             "center" row*)))
(define (Rules . r*)
  (MB (apply Tab #:attr* '((rowspacing "1.2em")) "center" (map list r*))))
(define (Lb . x*) (apply : x*))
(define (Pr s) (Mi s #:attr* '((mathvariant "italic"))))
(define $Id (Pr "Id"))
(define $Cut (Mi "Cut" #:attr* '((mathvariant "normal"))))
;semantics
(define $Set (Bold "Set"))
(define $op (Mi "op"))
(define $C^op (^ $C:script $op))
(define $Set^C^op (^ $Set $C^op))
(define $D:sc $D:script)
(define $M:sc $M:script)
(define (Hom . x*) (bra0 (apply &cm x*)))
(define (Sem x) (&db0 x))
(define $id (Mi "id" #:attr* '((mathvariant "normal"))))
;proof terms
(define (Ty x A) (&colon0 x A))
(define (Alam x M) (: $alpha x $. M))
(define (Llam x M) (: $lambda x $. M))
;predicate BI
(define (Alt . x*)
  (apply : (add-between x* $\|)))
(define (Ind k . x*) (apply : (Mspace #:attr* `((width ,(format "~aem" k)))) x*))
(define (Qu q x p) (: q x $. p))
(define (Subst p t x) (: p (bra0 (&/ t x))))
(define (QVd X G p) (split1 (@ X) (Vd G p)))
(define (Frc X u m p) (split1 (@ X) (&\| u (&models m p))))
(define (Qy P G) (&?- P G))
(define $u.X (_ $u $X))
(define $u.Y (_ $u $Y))
(define $m.X (_ $m $X))
(define $m.Y (_ $m $Y))
;figure
(define (A* . kv)
  (let loop ((kv kv))
    (cond ((null? kv) '())
          ((not (cadr kv)) (loop (cddr kv)))
          (else (cons (list (car kv) (format "~a" (cadr kv))) (loop (cddr kv)))))))
(define (:math x y #:w [w 40] #:h [h 24] . x*)
  `(foreignObject ,(A* 'x (- x (/ w 2)) 'y (- y (/ h 2)) 'width w 'height h)
                  (div ((style "display: flex; align-items: center; height: 100%; white-space: nowrap; justify-content: center"))
                       . ,x*)))
(define (:path d)
  `(path ,(A* 'd d 'fill "none" 'stroke "black" 'stroke-width 1)))
(define (:rect x y w h)
  `(rect ,(A* 'x x 'y y 'width w 'height h 'fill "white" 'stroke "black")))
(define (Center . x*)
  (keyword-apply Div '(#:attr*) '(((style "text-align: center"))) x*))
(define (Tt s) (Mi s #:attr* '((mathvariant "monospace"))))
(define BlocksWorld
  `(svg ((width "320") (height "180") (viewBox "0 0 320 180"))
        ,(:math 125 12 #:w 60 (Tt "robot"))
        ,(:path "M 125 24 L 125 40 M 80 40 L 170 40 M 80 40 L 80 120 L 95 120 M 170 40 L 170 120 L 155 120")
        ,(:rect 105 90 40 35)
        ,(:math 125 107 (Tt "x"))
        ,(:rect 105 125 40 35)
        ,(:math 125 142 (Tt "y"))
        ,(:rect 200 125 40 35)
        ,(:math 220 142 (Tt "z"))
        ,(:path "M 20 160 L 300 160")))
(define (thunk:bunched_implications.html)
  (parameterize ([local-entry? #f])
  (TnTmPrelude
   #:title "束推出逻辑"
   #:css "styles.css"
   (H1. "束推出逻辑")
   (P "Peter W. O'Hearn和David J. Pym (Queen Mary &amp; Westfield College计算机科学系, University of London). 原文标题为"
      (Q "The Logic of Bunched Implications")
      ", 载于The Bulletin of Symbolic Logic, 第5卷第2期, 1999年6月, 第215–244页. "
      "1998年8月21日收稿, 1998年12月9日修订.")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("bunch / bunched implications" "束 / 束推出")
     ("implication" "推出")
     ("additive / multiplicative" "加性的 / 乘性的")
     ("structural rules / Weakening / Contraction" "结构规则 / 弱化 / 收缩")
     ("sequential natural deduction" "相继式自然演绎")
     ("antecedent / context" "前件 / 上下文")
     ("judgement / premiss" "判断 / 前提")
     ("number-of-uses reading" "使用次数解读")
     ("resource interpretation" "资源解释")
     ("sharing interpretation" "共享解释")
     ("coherent equivalence" "相干等价")
     ("admissible / conservative" "可容许的 / 保守的")
     ("commuting conversion / strongly normalizing" "交换转换 / 强正规化的")
     ("subject reduction" "主体归约")
     ("doubly closed category (DCC)" "双闭范畴 (DCC)")
     ("bicartesian (closed)" "双笛卡尔(闭)的")
     ("symmetric monoidal closed category" "对称幺半闭范畴")
     ("end / co-end" "端 / 余端")
     ("smash product / strict function space" "压缩积 / 严格函数空间")
     ("coherence space / stable map" "相干空间 / 稳定映射")
     ("syntactic control of interference" "干扰的句法控制")
     ("relevant logic" "相关逻辑")
     ("intensional quantifier" "内涵量词")
     ("forcing" "力迫"))
    'align "center")
   (H2 "摘要")
   (P "我们引入了一个逻辑" (B "BI") ", 其中乘性的 (或线性的) 推出与加性的 (或直觉主义的) "
      "推出并存. 命题" (B "BI") "源于对合取与推出之间证明论关系的分析; "
      "它可以看作直觉主义逻辑与乘性直觉主义线性逻辑的合并. "
      (B "BI") "的自然性可以从范畴的角度看出: 命题" (B "BI")
      "的证明的模型由双笛卡尔双闭范畴给出, 也就是那些自由地结合了命题直觉主义逻辑"
      "与命题乘性直觉主义线性逻辑之语义的范畴. "
      "谓词" (B "BI") "除了标准的加性量词之外, 还包括乘性的 (或内涵的) 量词"
      $forall_new "和" $exists_new ", 它们源于在项的层面上 (而不仅是命题的层面上) "
      "对结构规则施加限制. 我们讨论了基于共享的计算解释, 命题层面和谓词层面都有.")
   (H2. "引论")
   (H3. "论对结构规则的限制")
   (P "线性逻辑留下的最持久的印象, 也许远不在于形式系统本身, "
      "而在于它揭示了弱化 (Weakening) 与收缩 (Contraction) 这两条结构规则的计算意义 [15]. "
      "在逻辑上, 去掉它们会使合取分解为" (Em "加性的") " (" $with ") 与"
      (Em "乘性的") " (" $otimes ") 两种形式, 它们可以用如下的相继式自然演绎来表述:"
      (RuleTab
       (list (&rull (Lb $with $I) (Vd Γ $phi) (Vd Γ $psi) (Vd Γ (&with $phi $psi)))
             (&rull (split3 (Side "(" (&= $i (&cm $1 $2)) ")") (: $with $E))
                    (Vd Γ (&with $phi_1 $phi_2)) (Vd Γ $phi_i)))
       (list (&rull (Lb $otimes $I) (Vd Γ $phi) (Vd Δ $psi) (Vd (&cm Γ Δ) (&otimes $phi $psi)))
             (&rull (Lb $otimes $E) (Vd (&cm Γ $phi $psi) $chi) (Vd Δ (&otimes $phi $psi))
                    (Vd (&cm Γ Δ) $chi)))))
   (P "如果我们有弱化规则与收缩规则"
      (MB (split16 (&rull $W (Vd Γ $psi) (Vd (&cm Γ $phi) $psi))
                   (&rull $C (Vd (&cm Γ $phi $phi) $psi) (Vd (&cm Γ $phi) $psi))))
      "那么" $otimes "与" $with "的这些规则定义的是同一个联结词; "
      "但没有它们, 这两个联结词就是不同的.")
   (P "联结词的这种分裂有着悠久的历史 [12], 但线性逻辑生动的"
      (Q "资源解释") "为限制结构规则所开启的可能性赋予了新的视角. "
      "最主要的例子或许是" (Em "使用次数") "解读: "
      "线性推出" (&lolli $phi $psi) "的证明决定了一个恰好" (Em "使用")
      "其参数一次的函数. 线性推出与" $otimes "一样是" (Q "乘性的")
      ", 也就是说, 它在消去规则 (即二元规则) 中把分离的上下文组合起来."
      (MB (split16 (&rull (Lb $lolli $I) (Vd (&cm Γ $phi) $psi) (Vd Γ (&lolli $phi $psi)))
                   (&rull (Lb $lolli $E) (Vd Γ (&lolli $phi $psi)) (Vd Δ $phi)
                          (Vd (&cm Γ Δ) $psi)))))
   (P "然而, 线性逻辑传达的一个重要信息是, 为了得到一个表达力强的系统, "
      "人们不能停留在一个漂亮却弱小的系统里: 以某种方式访问结构规则似乎是至关重要的. "
      "在线性逻辑中, 这是以一种非常特定的方式完成的, 即通过"
      (Q "!") "模态, 它允许把常规的直觉主义 (或加性) 推出" (&-> $phi $psi)
      "恢复为" (&lolli (&bang $phi) $psi) ". 推出的使用次数解读也延伸到了这个模态上, "
      "办法是把" (&bang $phi) "读作" (Q "需要多少个" $phi "就有多少个") ".")
   (P "但请注意这里有一种奇怪的不对称. 去掉结构规则使得合取可以直接分裂为加性与乘性两部分, "
      "而加性推出的处理却用到了一个额外的概念, 即模态. "
      "很自然地会问: 能否像对合取那样, 给出推出的直接分解?")
   (P "答案是肯定的. 特别地, 对结构规则的访问可以用另一种相当不同的方式恢复, "
      "而不涉及模态. 这种概念上的对称性在技术上的代价是, "
      "我们必须使用一种结构更丰富的相继式概念, "
      "这就要求对推出与合取之间的证明论关系作更细致的分析.")
   (P "我们在本文中的目的是探索这条结合乘性推出与加性推出的另一条道路. "
      "我们引入一个逻辑" (B "BI") ", 即" (Em "束推出") "逻辑 "
      "(logic of bunched implications), 给出它的证明论, 证明论的语义, 以及真值语义. "
      "我们也考虑" (Q "资源解释") ", 它们开始揭示所作的某些选择在计算上的后果.")
   (P "在展示这些材料时, 我们将从较高的层次进行: 我们专注于想法而非形式结果; "
      "事实上, 本文根本没有给出任何证明. 我们采用这种方式有两个理由. "
      "首先, 所涉及的材料太过广泛, 无法在这样一篇短文中合理地给出全部细节. "
      "其次, 我们希望这种呈现风格有助于直接揭示" (B "BI")
      "的一些主要特点与性质; 我们觉得, 其中许多特点不必陷入过多的形式细节与证明就能领会. "
      "我们各自的配套论文 [28, 34, 33] 更详细地探讨了" (B "BI")
      "的语义, 证明论及应用的技术方面.")
   (H3. "证明论的引入")
   (P "回想一下, 推出与合取紧密地交织在一起, "
      "至少与用来构成相继式的前件构成运算交织在一起. "
      "这种联系紧密到有时人们说, 引入规则"
      (MB (&rule (Vd (&cm Γ $phi) $psi) (Vd Γ (&-> $phi $psi))))
      "在证明论上可以被看作定义了" $-> "的意义. "
      "无论我们想把这一点推进到什么程度, 显然一个逻辑中的推出的特性"
      "都与逗号或合取的特性结合在一起, 并且在某种意义上由后者决定.")
   (P "如果像" (B "BI") "中那样有两种形式的推出, "
      "那么我们就面临着在引入规则"
      (MB (&rule (Vd (&cm Γ $phi) $psi) (Vd Γ (&? $phi $psi))) ".")
      "中用哪一种的问题. 也就是说, 这条规则的结论" (&? $phi $psi)
      "应该是乘性推出还是加性推出?")
   (P "引入规则与推出之间的联系提示了一条走出这一困境的路: "
      "如果前件构成运算决定了推出的行为, 而我们有两种推出, "
      "那么我们就应该有两种前件构成运算. "
      "于是, 我们假定一个额外的上下文构成运算" (Q ";")
      ", 并规定收缩与弱化对" (Q ";") "可行而对" (Q ",") "不可行. "
      "引入规则于是成为"
      (MB (split16 (&rule (Vd (&cm Γ $phi) $psi) (Vd Γ (&wand $phi $psi)))
                   (Mtext "和")
                   (&rule (Vd (&\; Γ $phi) $psi) (Vd Γ (&-> $phi $psi)))) ".")
      "在这一方案中, 前件不再是序列, 而是以命题为叶子, 内部结点标记为"
      (Q ",") "或" (Q ";") "的树, 简言之, 就是" (Em "束") " (bunch) [13, 6, 36].")
   (P "(题外话: 我们为乘性推出选用了一个不同的符号" $wand ", 以免与" $lolli
      "混淆. 尽管乘性联结词的许多形式性质是相同的, 但它们与加性联结词交织的方式"
      "会产生不同的行为. 特别地, " $lolli "的一些常见解读, 例如使用次数解读, "
      "并不能直接搬到" $wand "上.)")
   (P "用这种方式假定证明规则固然很好, 但由此得到的逻辑有什么意义或重要性呢, 如果有的话? "
      "我们在本文中论证" (B "BI") "具有两种非常自然的语义. "
      "第一种是证明论的语义, 它来自" (Em "双闭范畴") " (doubly closed category, DCC), "
      "其中单个范畴容许两种闭结构, 或者说两种函数空间. "
      "它清楚地显示了" (B "BI") "与线性逻辑的区别, 后者通常要用到两个闭范畴. "
      "我们将在第3.2节和第8章回到这一点.")
   (P "第二种语义是公式的Kripke式语义, 它结合了Kripke对直觉主义逻辑的语义"
      "与Urquhart对乘性直觉主义线性逻辑的语义. 这第二种语义使" (B "BI")
      "更像是一个真正意义上的逻辑. 也就是说, 它提供了一种方式, "
      "把公式读作相对于给定世界或真或假的命题.")
   (P (B "BI") "的资源解释是用" (Em "共享") "的概念来陈述的. "
      "我们在两个领域中解释这一点: 命令式程序设计, 其中" (Q "资源")
      "是计算机存储的一部分; 以及逻辑程序设计, 其中" (Q "资源")
      "指的是出现在答案代换中的变量, 以及它们在证明搜索所走路径上的位置.")
   (P "我们也考虑了乘性量词这个令人头疼的问题. 在" (B "BI") "中, 量词有两类:"
      (MB (Tab #:attr* '((columnspacing "2em")) "left left left"
               (list (Mtext "加性量词") $forall $exists)
               (list (Mtext "乘性量词") $forall_new (: $exists_new $.))))
      "加性量词恰恰就是经典逻辑, 直觉主义逻辑和线性逻辑中的量词. "
      "乘性量词则是新的, 它们是相关逻辑中长期寻求的那种" (Em "内涵") "量词.")
   (P "在本文的大部分篇幅中, 我们专注于命题" (B "BI")
      "; 量词只在第6章和第7章中简要讨论. 但一般的要点在于, "
      "结构上的限制在谓词逻辑的项的层面上与在命题的层面上同样有意义. "
      "量词反映了这一点, 它们在谓词逻辑中产生了一种针对个体或项的指称的"
      (Q "资源敏感性") ". 事实上, 谓词" (B "BI")
      "是一个丰富, 微妙, 并且 (我们认为) 优雅的逻辑, "
      "它在联结词之间作出的区分要比命题" (B "BI")
      "多得多. 然而, 这一理论超出了这篇介绍性文章的范围; 谓词" (B "BI")
      "的细节可以在 [33] 中找到.")
   (H3. "BI的意义")
   (P "我们必须强调, 用来定义和分析" (B "BI")
      "的工具早已存在了一段时间. 一方面, 束已经被用于相关逻辑的相继式演算 [13]; "
      "像" (B "BI") "这样的逻辑的存在本身不会让相关逻辑学者感到惊讶. "
      "另一方面, " (B "BI")
      "的许多范畴论基础 (事后看来) 甚至更早就在Day的一篇经典论文 [10] 中奠定了. "
      "我们在此的主要目的之一是强调语义上的联系, "
      "它为本章所概述的从证明论考虑出发对束结构的非形式推导提供了理论上的辩护.")
   (P (B "BI") "在逻辑上的意义可以说在于其语义的清晰. "
      "DCC直接结合了笛卡尔闭范畴与对称幺半闭范畴, "
      "也就是直觉主义逻辑的模型与乘性直觉主义线性逻辑的模型 [24, 23, 42], "
      "这些结构独立于逻辑而存在于数学之中. 事实上, DCC也是自然地出现的; "
      "见第3章和第3.1节. 类似地, " (B "BI")
      "的Kripke语义是Kripke对直觉主义逻辑的语义与Urquhart对乘性直觉主义线性逻辑的语义"
      "的直接结合. 后一种语义提供了与" (B "BI")
      "的计算意义的联系. 对资源的本性在命题与谓词两个层面上作一番初步的考察, "
      "就会引导人们考虑这类语义. 这一观点在 [34, 33, 32] 中有所讨论.")
   (P "我们将在本文末尾的第8章中更多地谈论与相关逻辑的联系, "
      "在那里我们还会与线性逻辑作详细的比较, 并讨论" (B "BI")
      "在限制使用结构规则的逻辑这一总的背景中的位置.")
   (H2. "命题BI")
   (P "本章中, 我们以相继式自然演绎的形式, "
      "即基于引入规则与消去规则的相继式表述, 给出" (B "BI") ".")
   (P (B "联结词.")
      (MB (Tab #:attr* '((columnspacing "2em")) "left left"
               (list (Mtext "加性联结词") (split3 $1 $conj $-> $bottom $disj))
               (list (Mtext "乘性联结词") (split3 $I $ast $wand))))
      "加性联结词对应于直觉主义逻辑" (B "IL") "的联结词, "
      "而乘性联结词对应于乘性直觉主义线性逻辑 (即" (B "MILL")
      ") 的联结词 (关于这两个系统的背景知识, 请参考 [43]).")
   (P (B "束.")
      (MB (Tab #:attr* '((columnspacing "1em")) "right center left right"
               (list Γ $::= $phi (Mtext "命题假设"))
               (list "" $\| $emp_m (Mtext "乘性单位"))
               (list "" $\| (&cm Γ Γ) (Mtext "乘性组合"))
               (list "" $\| $emp_a (Mtext "加性单位"))
               (list "" $\| (&\; Γ Γ) (Mtext "加性组合."))))
      "我们写" (app Γ Δ) "来表示一个以" Δ "为子树的束. 我们写" (app Γ Δ^)
      "表示把" Δ "换成" Δ^ "之后的类似的树. (因此" (app Γ $-)
      "是一种位置记号, 它表示一棵不完整的树, 可以在它的洞里放进各种树来补全它.) "
      "我们不给出束的更紧凑的表示, 比如说用嵌套的多重集或序列代替二元运算符; "
      "束的真正要点在于让我们把推出处理对. 我们在树上使用一个等价关系, 而不必为表示操心.")
   (P (B "相干等价: ") (&equiv Γ Γ^) ". " $equiv "是束上满足以下条件的最小等价关系:"
      (Ol (Li $emp_a "与" $\; "的交换幺半群方程,")
          (Li $emp_m "与" $cm "的交换幺半群方程,")
          (Li "同余: 若" (&equiv Δ Δ^) ", 则" (&equiv (app Γ Δ) (app Γ Δ^)) "."))
      "注意" (Q ";") "与" (Q ",") "互不分配.")
   (P (B "判断. ") "逻辑后承的形式为"
      (MB (Vd Γ $phi))
      "其中" Γ "是一个束, " $phi "是一个公式. 下面是推导判断的规则.")
   (P (B "恒等与结构.")
      (RuleTab
       (list (Ax $Id (Vd $phi $phi))
             (&rull (: $equiv (Side "(其中" (&equiv Δ Γ) ")"))
                    (Vd Γ $phi) (Vd Δ $phi)))
       (list (&rull $W (Vd (app Γ Δ) $phi) (Vd (app Γ (&\; Δ Δ^)) $phi))
             (&rull $C (Vd (app Γ (&\; Δ Δ)) $phi) (Vd (app Γ Δ) $phi)))))
   (P (B "乘性规则.")
      (RuleTab
       (list (Ax (Lb $I $I) (Vd $emp_m $I))
             (&rull (Lb $I $E) (Vd (app Γ $emp_m) $chi) (Vd Δ $I) (Vd (app Γ Δ) $chi)))
       (list (&rull (Lb $wand $I) (Vd (&cm Γ $phi) $psi) (Vd Γ (&wand $phi $psi)))
             (&rull (Lb $wand $E) (Vd Γ (&wand $phi $psi)) (Vd Δ $phi) (Vd (&cm Γ Δ) $psi)))
       (list (&rull (Lb $ast $I) (Vd Γ $phi) (Vd Δ $psi) (Vd (&cm Γ Δ) (&ast $phi $psi)))
             (&rull (Lb $ast $E) (Vd (app Γ (&cm $phi $psi)) $chi) (Vd Δ (&ast $phi $psi))
                    (Vd (app Γ Δ) $chi)))))
   (P (B "加性规则.")
      (RuleTab
       (list (Ax (Lb $1 $I) (Vd $emp_a $1))
             (&rull (Lb $1 $E) (Vd (app Γ $emp_a) $chi) (Vd Δ $1) (Vd (app Γ Δ) $chi)))
       (list (&rull (Lb $-> $I) (Vd (&\; Γ $phi) $psi) (Vd Γ (&-> $phi $psi)))
             (&rull (Lb $-> $E) (Vd Γ (&-> $phi $psi)) (Vd Δ $phi) (Vd (&\; Γ Δ) $psi)))
       (list (&rull (Lb $conj $I) (Vd Γ $phi) (Vd Δ $psi) (Vd (&\; Γ Δ) (&conj $phi $psi)))
             (&rull (Lb $conj $E) (Vd (app Γ (&\; $phi $psi)) $chi) (Vd Δ (&conj $phi $psi))
                    (Vd (app Γ Δ) $chi)))
       (list (&rull (split3 (Side "(" (&= $i (&cm $1 $2)) ")") (: $disj $I))
                    (Vd Γ $phi_i) (Vd Γ (&disj $phi_1 $phi_2)))
             (&rull (Lb $disj $E) (Vd Γ (&disj $phi $psi))
                    (Vd (app Δ $phi) $chi) (Vd (app Δ $psi) $chi)
                    (Vd (app Δ Γ) $chi)))
       (list "" (&rull (Lb $bottom $E) (Vd Γ $bottom) (Vd Γ $phi)))))
   (P "我们没有在" (B "BI") "中加入乘性析取 (比如fission或par), "
      "不是因为它很直接, 而是因为它并不直接. "
      "这样的析取会自然地伴随一个具有成束的多重结论的演算出现.")
   (P "注意, 加性与乘性的推出, 合取及其单位的引入与消去规则在形式上是相同的. "
      "它们的区别在于所用的前件组合运算. 由于" (Q ";")
      "容许弱化与收缩, 显式维护加性结构的规则是可容许的:"
      (MB (split16 (&rule (Vd Γ (&-> $phi $psi)) (Vd Γ $phi) (Vd Γ $psi))
                   (&rule (Vd Γ $phi) (Vd Γ $psi) (Vd Γ (&conj $phi $psi)))) ".")
      "这些规则能否取代上面更显式的规则, 是一个微妙的问题 [28, 34].")
   ((Lemma #:id "lem-cut")
    (Em "切规则是可容许的:")
    (MB (&rull $Cut (Vd (app Γ $phi) $psi) (Vd Δ $phi) (Vd (app Γ Δ) $psi))))
   (P "注意切的这种表述同时涵盖了束的构造中的" (Q ";") "与" (Q ",")
      "两种情形. " (B "BI") "作为相继式演算 (其中消去规则换成了左规则) 的表述可以在 [34, 33] "
      "中找到, 其中详细给出了它与相继式自然演绎表述的联系, "
      "包括它作为" $alpha $lambda "演算的表述, 切消去以及正规化. "
      "目前, 下面这个基本结果就足够了:")
   ((Proposition #:id "prop-sn")
    (Em (B "BI") "的自然演绎系统关于显然的归约与交换转换是强正规化的. "
        "它还具有主体归约性质."))
   (P (B "BI") "以" (B "MILL") "与" (B "IL") "为子语言; 与它们的确切联系可以陈述如下:")
   ((Proposition #:id "prop-conservative")
    (Ol (Li (Em (B "BI") "是" (B "IL") "的保守扩张. 也就是说, "
                (Vd (&\; $phi_1 $..h $phi_n) $phi) "在" (B "BI") "中可证当且仅当"
                (Vd (&cm $phi_1 $..h $phi_n) $phi) "在" (B "IL")
                "中可证, 其中每个" $phi_i "和" $phi "都是只用加性联结词构造的公式."))
        (Li (Em (B "BI") "是" (B "MILL") "的保守扩张. 也就是说, "
                (Vd (&cm $phi_1 $..h $phi_n) $phi) "在" (B "BI") "中可证当且仅当"
                (Vd (&cm (^ $phi_1 $*) $..h (^ $phi_n $*)) (^ $phi $*)) "在" (B "MILL")
                "中可证, 其中每个" $phi_i "和" $phi "都是只用乘性联结词构造的公式, 而"
                (^ (@ $-) $*) "把" $ast "替换为" $otimes ", 把" $wand "替换为" $lolli "."))))
   (P "重要的一点是, 保守性并不能延伸到" (B "MAILL") ", 即添加了加性合取与析取的"
      (B "MILL") ". 原因在于" (B "BI") "容许加性合取对析取的分配, 我们指的是"
      (Vd (&conj $phi (@disj $psi $chi)) (&disj (@conj $phi $psi) (@conj $phi $chi)))
      "及其逆. 要在" (B "BI") "中证明分配律, 只需使用通常的直觉主义证明即可, "
      "它用到的是" (Q ";") "而不是" (Q ",") ". 另一方面, " (B "MAILL")
      "并不容许分配律. 我们将在第8章回到这一点.")
   (P "从" (B "BI") "的证明论的一种语义中可以直接看出这个命题中的保守性质成立.")
   (H2. "双闭范畴")
   (P "为了解释一个证明论的结构, 给出它的范畴论描述通常是有益的, "
      "其中联结词享有泛性质, 并满足自然性条件. 为了对" (B "BI")
      "做到这一点, 注意" (B "IL") "的证明的语义是用笛卡尔闭范畴给出的, 而"
      (B "MILL") "的则是用对称幺半闭范畴给出的 [24, 23, 42]. "
      "在每种情况下, 推出的引入规则都对应于一个伴随, 其中内hom是一个右伴随: "
      "对" (B "IL") "来说是笛卡尔积的右伴随, 对" (B "MILL") "来说是张量积的右伴随.")
   (P "为了给" (B "BI") "建模, 我们只需要求一个范畴具有为" (Em "同时") "建模"
      (B "MILL") "与" (B "IL") "所需的全部结构.")
   (Blockquote
    (P "一个" (Em "双闭范畴") ", 简称DCC, 是一个配备了两个幺半闭结构的范畴. "
       "如果其中一个闭结构是笛卡尔的, 另一个是对称幺半的, 那么这个DCC称为"
       (Em "笛卡尔的") "; 如果它此外还有有限余积, 则称为" (Em "双笛卡尔的") "."))
   (P "简言之, " (B "BI") "的证明的模型是用双笛卡尔DCC给出的.")
   (P "为了看出DCC结构如何产生束, 考虑两个伴随"
      (MB (split16 (&cong (Hom (&ast $H $E) $F) (Hom $H (&wand $E $F)))
                   (&cong (Hom (&conj $H $E) $F) (Hom $H (&-> $E $F)))))
      "其中" $ast "是一个对称幺半积, " $conj "是一个笛卡尔 (或范畴论的) 积.")
   (P "要在证明论中模仿这些伴随, 人们会希望有一种对应于" $ast
      "的上下文扩张, 以及另一种对应于" $conj "的上下文扩张. 这直接导致了规则"
      (MB (split16 (&rule (Vd (&cm Γ $phi) $psi) (Vd Γ (&wand $phi $psi)))
                   (&rule (Vd (&\; Γ $phi) $psi) (Vd Γ (&-> $phi $psi)))))
      "以及前件的树状结构.")
   (P "假设对于给定的DCC, 我们给每个命题字母指派了一个对象" (Sem $pl)
      ". 我们称之为一个" (Em "解释") ". 任何解释都以显然的方式扩展到每个公式"
      (Sem $phi) ", 并且通过把" (Q ",") "映射到" $ast ", 把" (Q ";")
      "映射到DCC中的" $conj ", 我们可以给每个束指派一个对象" (Sem Γ)
      ". (在我们的记号中, 我们用字母" (&cm $E $F $H)
      "直接指称DCC的对象, 而用" (Sem $phi) "表示由公式决定的对象.)")
   (P "这些解释的一种形式的可靠性与完全性可以陈述如下 [34, 33]:")
   ((Proposition #:id "prop-dcc-complete")
    (Em (Vd Γ $phi) "在" (B "BI") "中可证, 当且仅当对于每个DCC"
        $D:sc "以及" $D:sc "中的每个解释" (Sem $-) ", hom集"
        (: $D:sc (Hom (Sem Γ) (Sem $phi))) "非空."))
   (P "更强的可靠性与完全性概念也是可能的 [34, 33]. "
      "给定命题字母的解释, 判断" (Vd Γ $phi) "的任何" (B "BI")
      "证明都决定了DCC中的一个态射" (&-> (Sem Γ) (Sem $phi))
      ". 更强的形式把这一DCC语义所诱导的相等关系与证明的一个等式理论联系起来.")
   (P "(注: 给推导指派态射的方式应该是显然的, 只是在解释" $disj
      "的消去规则时, 我们需要用到" $ast "与" $conj "对" $disj
      "的分配性. 我们之所以有这一性质, 是因为" (&ast $E (@ $-)) "与"
      (&conj $E (@ $-)) "都是左伴随, 因此保持余积.)")
   (P "现在, " (B "BI") "对" (B "IL")
      "的保守性可以立即从DCC的角度看出. 因为假设" $C:script "是" (B "IL")
      "的一个范畴模型, 即一个双笛卡尔闭范畴. 那么我们可以把它看作一个双笛卡尔DCC, "
      "其中两个闭结构是相同的. 当我们限制到" (B "BI") "的加性片段时, 这表明"
      (B "BI") "证明的指称与" (B "IL") "的模型中的指称完全相同.")
   (P "DCC语义暗示了一些乍看之下不寻常的性质. 特别地, 利用伴随, 从" $E "到" $F
      "的一个态射既可以看作映射" (&-> $I (&wand $E $F)) ", 也可以看作映射"
      (&-> $1 $E $F) "; 事实上, 我们有如下的hom集同构:"
      (MB (&cong (Hom $1 (&-> $E $F)) (Hom $E $F) (Hom $I (&wand $E $F))) ".")
      "在" (B "BI") "中, 这些同构由下面的推导实现:"
      (MB (Tab #:attr* '((rowspacing "1.2em") (columnspacing "3em")) "center center"
               (list (&rule* (Vd $phi $psi) (Vd (&\; $emp_a $phi) $psi) (Vd $emp_a (&-> $phi $psi)))
                     (&rule* (Vd $phi $psi) (Vd (&cm $emp_m $phi) $psi) (Vd $emp_m (&wand $phi $psi))))
               (list (&rule* (split8 (Vd $emp_a (&-> $phi $psi)) (&rule (Vd $phi $phi)))
                             (Vd (&\; $emp_a $phi) $psi) (Vd $phi $psi))
                     (: (&rule* (split8 (Vd $emp_m (&wand $phi $psi)) (&rule (Vd $phi $phi)))
                                (Vd (&cm $emp_m $phi) $psi) (Vd $phi $psi))
                        $.))))
      "尽管这些观察可能会让" $wand "与" $-> "之间的区别显得相当细微, "
      "但这两种推出是不能互相转换的:"
      (MB (split16 (Nvd (&wand $phi $psi) (&-> $phi $psi))
                   (Mtext "和")
                   (: (Nvd (&-> $phi $psi) (&wand $phi $psi)) $.))))
   (P "一个模型的例子将有助于证实这些评论.")
   ((Example #:id "ex-set-set")
    (&c* $Set $Set) "是双笛卡尔闭的, 其余积与笛卡尔闭结构由" $Set
    "中相应的结构逐点定义. 一个对称幺半闭结构由下式给出:"
    (MB (Tab "right center left"
             (list $I $= (tu0 $1 $0))
             (list (&ast (tu0 $E_0 $E_1) (tu0 $F_0 $F_1)) $=
                   (tu0 (&+ (@c* $E_0 $F_0) (@c* $E_1 $F_1))
                        (&+ (@c* $E_0 $F_1) (@c* $E_1 $F_0))))
             (list (&wand (tu0 $E_0 $E_1) (tu0 $F_0 $F_1)) $=
                   (: (tu0 (&c* (@-> $E_0 $F_0) (@-> $E_1 $F_1))
                           (&c* (@-> $E_0 $F_1) (@-> $E_1 $F_0)))
                      $.))))
    "更一般地, 如果" $M:sc "是一个交换幺半群, 被看作一个离散的幺半范畴, 那么"
    (^ $Set $M:sc) "是一个双笛卡尔DCC; 在这个例子中, " $M:sc
    "是二元交换幺半群" (setE $0 $1) ", 运算为模二加法.")
   (P (Ref "ex-set-set") "似乎没有传达任何特别有用的计算思想, "
      "但我们可以用它来作一些评论.")
   (P "1. 它是一个非退化的模型, 因为" $I "不是终对象, " $ast
      "也不是笛卡尔积. 所以DCC的定义并不会以某种方式导致指定结构的坍缩.")
   (P "2. 在这个模型中, 不存在从" $1 "到" $I "的映射.")
   (P "3. " (&= (@-> (tu0 $0 $1) (tu0 $1 $0)) (tu0 $1 $0)) "而"
      (&= (@wand (tu0 $0 $1) (tu0 $1 $0)) (tu0 $0 $1))
      ". 结合" (tu0 $0 $1) "与" (tu0 $1 $0)
      "之间在两个方向上都没有映射这一事实, 这意味着不存在从"
      (@-> (tu0 $0 $1) (tu0 $1 $0)) "到" (@wand (tu0 $0 $1) (tu0 $1 $0))
      "的映射, 反过来也没有, 这证实了上面的评论, 即在束语言的线性版本中, "
      $-> "与" $wand "不能互相转换.")
   (P "4. 不存在函子" (&: $bang (&-> (&c* $Set $Set) (&c* $Set $Set)))
      "容许同构" (&cong (&wand (&bang $E) $F) (&-> $E $F))
      ", 这表明DCC并不只是乔装打扮的线性逻辑的模型. 要看出这一点, 考虑"
      (&= (&-> (tu0 $1 $0) (tu0 $2 $2)) (tu0 $2 $1)) ", 但对于任何" $C
      ", " (&= (&wand $C (tu0 $2 $2)) (tu0 $X $Y)) ", 其中" $X "和" $Y
      "是基数相同的集合. 因此, 无论我们试图选取什么样的" (Q "!") ", "
      (&wand (&bang $E) (tu0 $2 $2)) "都不可能是" (tu0 $2 $1) ".")
   (H3. "Day构造" #:id "sec-day")
   (P "利用Brian Day [10] 的一个一般构造, 我们可以生成一大类" (B "BI")
      "的模型. 他证明了任何幺半 (不一定是闭的) 范畴" (tu0 $C:script $ast $I)
      "都在函子范畴" $Set^C^op "上诱导出一个幺半闭结构, 并且当"
      (tu0 $C:script $ast $I) "是对称幺半的时候, " $Set^C^op "也是对称幺半的.")
   (P "构造如下. 幺半结构的单位" $I "是" (: $C:script (bra0 (&cm $- $I)))
      ". 给定函子" $E "和" $F ", 张量积的公式用余端写出:"
      (MB (&= (ap (@ast $E $F) $Z)
              (: (^ $int (&cm $X $Y)) (&c* (ap $E $X) (ap $F $Y) (: $C:script (bra0 (&cm $Z (&ast $X $Y))))))) ".")
      $wand "的公式用到一个端:"
      (MB (&cong (&= (ap (@wand $E $F) $Z)
                     (: (_ $int $X) $Set^C^op (bra0 (&cm (ap $E $X) (ap $F (@ast $Z $X))))))
                 (: $Set^C^op (bra0 (&cm $E (ap $F (@ast $Z $-)))))) ".")
      (ap (@ast $E $F) $Z) "和" (ap (@wand $E $F) $Z) "的公式对" $Z
      "都是反变的, 它们给出了这些函子的态射部分. "
      "通常可以完全不用余端而给出张量积的显式描述. 事实上, 我们在上面的"
      (&c* $Set $Set) "例子中已经这样做了.")
   (P "对于运用张量积, 有两个观察是有用的. 第一个是我们有一种形式的配对运算: 给定"
      (&in $a (ap $E $X)) "和" (&in $b (ap $F $Y))
      " {译注: 原文此处写作" (&in $b (ap $B $Y)) ", 应为笔误.}"
      ", 我们可以构成一个元素"
      (&in (bra0 (&cm $a $b)) (ap (@ast $E $F) (@ast $X $Y))) ". "
      "为了看出这个元素是如何定义的, 考虑余端" (: (&ast $E $F) (@ $Z))
      "可以描述为五元组" (tu0 $X $Y (&: $f (&->C $Z (&ast $X $Y))) (&in $a (ap $E $X)) (&in $b (ap $F $Y)))
      "的一个商. 于是序对" (bra0 (&cm $a $b)) "就是"
      (tu0 $X $Y (_ $id (&ast $X $Y)) $a $b) "的等价类.")
   (P "第二个是一个表示结果, 它刻画了从张量积出发的映射: 自然变换"
      (&-> (&ast $E $F) $H) "与对" $X "和" $Y "自然的函数族"
      (MB (&-> (&c* (ap $E $X) (ap $F $Y)) (ap $H (@ast $X $Y))))
      "一一对应. 要看出为何如此, 考虑" $wand "的定义, 以及同构"
      (&cong (Hom (&ast $E $F) $H) (Hom $E (&wand $F $H)))
      ": 多重映射的刻画本质上是由" $wand "所迫使的.")
   (P "为了得到" (B "BI") "的模型, 我们可以把乘性的这种结构与" $Set^C^op
      "是双笛卡尔闭的这一标准事实 [24] 结合起来. 有限积是逐点确定的, 来自"
      $Set "中的有限积, 而加性的指数可以表示为"
      (MB (&= (ap (@-> $A $B) $Z) (: $Set^C^op (bra0 (&cm (&conj (: $C:script (bra0 (&cm $- $Z))) $A) $B)))) "."))
   ((Proposition #:id "prop-day")
    "([10]) " (Em "如果" $C:script "是一个对称幺半范畴, 那么" $Set^C^op "是一个双笛卡尔DCC."))
   (P "值得一提的是, Day是在充实范畴的背景下以更大的一般性描述他的结果的, "
      "因此这给了我们比命题中提到的多得多的模型.")
   (P "在另一篇论文 [11] 中, Day还证明了米田嵌入保持闭结构; "
      "这类似于米田嵌入保持CCC结构这一标准事实. 由此我们可以得出结论, " (B "BI")
      "是" (B "MILL") "的保守扩张, 而且同样不仅在可证性的层面上, 也在证明的语义层面上.")
   (H3. "非解释" #:id "sec-non-interp")
   (P "我们已经看到DCC如何揭示" (B "BI")
      "的证明论的一些运作方式: 通过考虑一些不是模型的例子, "
      "它们同样可以用来表明这一理论如何" (Em "不") "运作.")
   (P "首先, CPO (带底元的, " $omega "完备偏序) 容许一些让人联想到" (B "BI")
      "的构造. 如果" $E "和" $F "是CPO, 那么严格函数空间" (&lolli $E $F)
      ", 连续函数空间" (&-> $E $F) ", 压缩积" (&otimes $E $F) "以及笛卡尔积"
      (&c* $E $F) "都是CPO. 然而, 这并没有给我们一个DCC, 因为"
      (tu0 $-> $c* $1) "是连续函数范畴中的笛卡尔闭结构, 而"
      (tu0 $lolli $otimes $I) "给出的是严格连续函数范畴中的幺半闭结构. "
      "DCC要求单个范畴同时容许两种闭结构.")
   (P "CPO的情形涉及两个闭范畴, 这是线性逻辑的典型情形. 例如, 在相干空间模型 [15] 中, "
      "我们有一个幺半的指数" $lolli "和一个笛卡尔的指数" $->
      ", 但前者对于线性映射范畴是闭的, 而后者对于稳定映射范畴是闭的.")
   (P "例如, 相干空间模型对" (B "BI")
      "不适用, 这看起来可能只是一个技术上的奇事, 但其原因却相当深刻, "
      "并且与联结词的" (Q "资源解释") "有关 [28]. 例如, 判断"
      (MB (Vd $emp_m (&wand $phi (@-> (@-> $phi $phi $psi) $psi))))
      "有一个两次使用前提" $phi "的证明:"
      (let* ((G (&\; (Ty $x $phi) (Ty $f (&-> $phi $phi $psi))))
             (left (&rule $vellip (Vd G (Ty (Ap $f $x) (&-> $phi $psi)))))
             (right (&rule $vellip (Vd G (Ty $x $phi))))
             (body (Ap (@ (Ap $f $x)) $x))
             (ty (@-> (@-> $phi $phi $psi) $psi)))
        (MB (&rull (Lb $wand $I)
                   (&rull $equiv
                          (&rull (Lb $-> $I)
                                 (&rull (&cm $C (: $-> $E))
                                        (split8 left right)
                                        (Vd G (Ty (Ap (@ (Ap $f $x)) $x) $psi)))
                                 (Vd (Ty $x $phi) (Ty (Alam $f body) ty)))
                          (Vd (&cm $emp_m (Ty $x $phi)) (Ty (Alam $f body) ty)))
                   (Vd $emp_m (Ty (Llam $x (Alam $f body)) (&wand $phi ty))))))
      "这里我们对证明项使用了一种类似" $lambda "演算的记号, 其中" $alpha
      "表示加性抽象, 而" $lambda "表示乘性 (或线性) 抽象. 在关键的, 位于最上方的那一步, "
      "我们使用了" $-> "消去的可容许规则 (或者等价地, 我们使用" (: $-> $E)
      "后接收缩). 正是在这一步, " $-> "容许在" (@ (Ap $f $x))
      "与它的参数" $x "之间共享的方式显现了出来.")
   (P "这个例子的要点在于, 参数" $x "在一个" $wand "类型的函数的函数体"
      (Ap (@ (Ap $f $x)) $x) "中出现了两次. 这用来说明, 乘性的或者说"
      (Q "线性的") "函数恰好使用其参数一次的想法并不能直接搬到" (B "BI")
      "上. 出于这个原因, 我们选择不采用符号" $lolli "及其往往附带的那些解读来表示"
      (B "BI") "的乘性推出.")
   (P "如果使用次数解读 -- 它常被认为是线性逻辑这类限制收缩的逻辑的特征 -- "
      "不能搬过来, 那么" (B "BI") "的联结词有什么意义呢? 这个判断的依据又是什么?")
   (P "我们可以从两方面回答这些问题. 首先, 我们主张后面给出的Kripke资源语义为"
      (B "BI") "提供了一种自然的基于真值的语义. 我们不必诉诸" $lambda
      "演算来理解它 (尽管我们当然可以这样做). 其次, 尽管" (B "BI")
      "可以用其真值语义来理解, 我们也可以给出一种基于资源的证明解释, "
      "它确实为这些判断提供了依据. 我们称之为 (命题的) " (Em "共享解释") ".")
   (H2. "共享解释, 其一" #:id "sec-sharing")
   (P "先交代一下背景: 背后的想法是函数式程序设计中的数据, 如序对, 函数等等, "
      "但附加了一种内涵的资源概念, 资源可以在计算过程中被访问. "
      "资源是分布式的, 意思是一个值可以访问其中的一部分, 一个也不访问, 或者访问全部.")
   (P "我们专注于两种推出."
      (Ul (Li (&wand $phi $psi) ": 不能与其参数共享资源的函数.")
          (Li (&-> $phi $psi) ": 可以与其参数共享资源的函数.")))
   (P "为了说明联结词的这种非形式解读是如何运作的, 回想一下证明项"
      (Llam $x (Alam $f (Ap (@ (Ap $f $x)) $x)))
      "这个" (Q "不寻常的") "例子, 其中一个乘性假设被使用了两次. "
      "从共享解释的角度来看, 证明项中的子项" (@ (Ap $f $x))
      "被允许与它的参数" $x "共享, 因为" (Ap $f $x) "具有加性函数类型"
      (&-> $phi $psi) ". 这就是为什么" (Ap (@ (Ap $f $x)) $x)
      "是合理的: 并没有要求" $wand "类型的函数的参数只被使用一次, "
      "只要求它不与证明项中的其他变量共享. 共享解释所不允许的那类东西, "
      "是这样一个应用" (Ap (@ (Ap $f $x)) $x) ", 其中" $f "的类型为"
      (&wand $phi $phi $psi) ".")
   (P "这种解读可以直接地推广到其他联结词. 例如, " (&ast $phi $psi)
      "是不共享的序对的类型, 而" (&conj $phi $psi) "是可能共享的序对的类型.")
   (P "共享解释的灵感来自John Reynolds关于干扰的句法控制与Idealized Algol的工作 "
      "([37, 38], 另见相关的 [29]). 这些程序设计语言分别使用仿射的与直觉主义的"
      $lambda "演算, 再加上诸如赋值语句" (&:= $x $e)
      "之类的命令式特性. 演算给出了共享解释中的" (Q "函数式数据")
      ", 而计算机的存储给出了" (Q "内涵的") "成分; 见 [28].")
   (P "对应于这种非形式解读的一个具体模型可以作为Day构造的一个实例得到. 令"
      $I:script "为有限集与单射函数的范畴. 我们把这里的对象" $X
      "看作一个可能世界, 它标识了计算机内存中的一个有限的单元集合. "
      "这些世界被用来刻画共享解释中内涵的部分, 也就是涉及资源而不仅仅是值的那一部分.")
   (P "推出的函子 (的对象部分) 展示了这一语义的基本特征: 给定"
      (&: (&cm $E $F) (&-> $I:script $Set)) ","
      (MB (Tab "right center left"
               (list (ap (@wand $E $F) (@ $X)) $=
                     (: (^ $Set $I:script) (bra0 (&cm (ap $E (@ $-)) (ap $F (@ (&+ $X $-)))))))
               (list (ap (@-> $E $F) (@ $X)) $=
                     (: (^ $Set $I:script) (bra0 (&cm (ap $E (@ (&+ $X $-))) (ap $F (@ (&+ $X $-)))))))))
      "其中" $+ "是" $I:script "上由" $Set "中的无交并给出的那个显然的函子. "
      "注意这些子句是如何直接对应于共享解释的. 对于" $wand ", "
      (ap $E (@ $-)) "中没有" $X "表明一个函数 (它生活在世界" $X
      "中) 与它的参数必须访问不相交的资源. 对于" $-> ", "
      (ap $E (@ (&+ $X $-))) "中出现了" $X
      "表明一个过程可以与它的参数共享存储. 其他联结词的定义与Day构造中一样.")
   (P "通过定义一个扮演存储单元类型之角色的函子" $cell
      ", 我们可以把这些定义与非形式解读进一步联系起来: 它是从" $I:script "到" $Set
      "的包含函子. 在世界" $X "处" $cell "的值" (&= (Ap $cell $X) $X)
      "被看作与那个世界相关联的单元集合.")
   (P "现在, 考虑任意一个元素" (&in $p (ap (&wand $cell (@wand $cell $E)) $X))
      ". " $wand "的定义表明, 对于任意的" $Y "和" (&in $a (Ap $cell $Y)) ", "
      (: $p (bra0 $Y) $a) "是" (ap (@wand $cell $E) (@ (&+ $X $Y)))
      "的一个元素. 进一步展开, 这表明对于任意的" $Z "和" (&in $b (Ap $cell $Z)) ", "
      (&in (: (@ (: $p (bra0 $Y) $a)) (bra0 $Z) $b) (ap $E (@ (&+ $X $Y $Z))))
      ". 关键之处在于" $a "在" $Y "分量中, 而" $b "在" $Z
      "分量中: 所以从合并起来的世界" (&+ $X $Y $Z)
      "的角度来看, 它们必定是不同的单元. {译注: 原文此处写作"
      (Q "a is in the X-component") ", 但按上文" (&in $a (Ap $cell $Y))
      ", " $a "应在" $Y "分量中, 应为笔误.}")
   (P "(题外话: 严格说来, 本章给出的共享解释同样适用于" (B "BI")
      "的仿射变体, 其中" (Q ",") "容许弱化. 就模型而言, " (^ $Set $I:script)
      "是一个仿射DCC, 因为单位" (&= $I (: $I:script (bra0 (&cm $emp $-))))
      "是终对象. 把" $I:script
      "换成有限集与双射的范畴, 就可以得到这个模型的线性变体. "
      "这时联结词的非形式解读要调整为: 加性函数访问与其参数相同的资源.)")
   (P "我们在本章的意图是解释, " (B "BI")
      "的证明存在一种资源解释, 它与如下事实相容: 在" (B "BI")
      " (或其证明项演算) 中, " $wand "类型的函数可以多次使用其参数. "
      "我们已经看到这样的解释是可能的, 并且给出了对应于它的一个具体模型. "
      "我们也暗示了它与命令式程序设计的联系, 但对这种联系的全面研究会让我们离题太远; "
      "更多信息请参考配套论文 [28].")
   (H2. "Kripke资源语义" #:id "sec-kripke")
   (P "到目前为止, 我们是从证明论或类型论的角度来考虑" (B "BI")
      "的, 语义上关注的是证明的解释. 然而, " (B "BI")
      "也可以从模型论的观点来理解, 在这种观点下我们考虑公式的真的概念, "
      "于是公式被看作指称既定意义上的命题. 我们在这里寻找的并不是代数语义, "
      "即 (比如说) 取一个带有足以为乘性联结词建模之结构的Heyting代数; "
      "那只会是DCC语义的一个坍缩版本, 不会提供多少信息.")
   (P "Urquhart [44] 给出了" (B "MILL")
      "的一种更有洞察力的语义. 这种语义使用排列成交换幺半群的可能世界, "
      "Urquhart以对" (Q "信息片段")
      "这一概念的哲学分析来为之辩护. 也回想一下, Kripke给出了" (B "IL")
      "的一种可能世界语义, 它可以理解为使用函子范畴" (^ $Set $P:script)
      ", 其中" $P:script "是一个预序 [22]. 通过在范畴" $Set^C^op
      "中工作 (其中" $C:script "是一个对称幺半范畴), 我们可以得到" (B "BI")
      "的一种直接结合这两种语义的语义. 为简单起见, 我们针对" (&= $C^op $M:sc)
      "是一个偏序交换幺半群的特殊情形来描述它. "
      "(这意味着幺半群的乘法必须是单调的, 但注意它不必由交或并给出, "
      "单位也不必是最小元或最大元.)")
   (P "给定这样一个幺半群" (&= $M:sc (tu0 $M $d* $e $sqsube)) ", " (B "BI")
      "的语义通过一个力迫关系" (&models $m $phi) "来定义, 其中" (&in $m $M)
      "是一个世界, " $phi "是一个公式. 所有的命题都满足直觉主义逻辑中熟悉的单调性质:"
      (Blockquote
       (P "Kripke单调性: " (Em (&models $n $phi) "且" (&sqsube $m $n) "蕴涵"
                               (&models $m $phi) "."))))
   (P "更详细地说, 一个解释必须以与Kripke单调性相容的方式, 为命题变量"
      $pl "指定力迫关系" (&models $m $pl) ". 于是加性联结词的子句为"
      (MB (Tab #:attr* '((columnspacing "1em")) "left left left"
               (list (&models $m $1) "" (Mtext "总是"))
               (list (&models $m (&conj $phi $psi)) (Mtext "当且仅当")
                     (: (&models $m $phi) (Mtext "&nbsp;且&nbsp;") (&models $m $psi)))
               (list (&models $m $bottom) "" (Mtext "从不"))
               (list (&models $m (&disj $phi $psi)) (Mtext "当且仅当")
                     (: (&models $m $phi) (Mtext "&nbsp;或&nbsp;") (&models $m $psi)))
               (list (&models $m (&-> $phi $psi)) (Mtext "当且仅当")
                     (: $forall (&sqsube $n $m)
                        (@ (: (&models $n $phi) (Mtext "&nbsp;蕴涵&nbsp;") (&models $n $psi)))
                        $.))))
      "{译注: 原文第三行写作" (&models $m $0) ", " (B "BI")
      "中没有联结词" $0 ", 按上文的联结词列表应为" $bottom ", 应为笔误.}")
   (P "乘性联结词遵循Urquhart对" (B "MILL") "的语义."
      (MB (Tab #:attr* '((columnspacing "1em")) "left left left"
               (list (&models $m $I) (Mtext "当且仅当") (&sqsube $m $e))
               (list (&models $m (&ast $phi $psi)) (Mtext "当且仅当")
                     (: $exists (&in (&cm $n $n^) $M)))
               (list "" "" (@ (: (&sqsube $m (&d* $n $n^)) (Mtext "&nbsp;且&nbsp;")
                                    (&models $n $phi) (Mtext "&nbsp;且&nbsp;")
                                    (&models $n^ $psi))))
               (list (&models $m (&wand $phi $psi)) (Mtext "当且仅当")
                     (: $forall (&in $n $M)
                        (@ (: (&models $n $phi) (Mtext "&nbsp;蕴涵&nbsp;")
                                 (&models (&d* $n $m) $psi)))
                        $.)))))
   (P "如果幺半群" $M:sc "上的序是离散的, 那么" $ast "和" $I
      "的子句就归结为Urquhart对" (B "MILL") "的语义. " $wand
      "的子句恰恰就是他所使用的那个. 有了这个在范畴" (^ $Set $M:sc)
      "中表述的定义, 我们就可以着手建立可靠性定理与完全性定理, "
      "其中模型存在性结果是通过一个用正规自然演绎构造的项模型来建立的 [34, 33].")
   (P "我们可以用资源来非形式地解读这些子句. 例如, " $ast
      "的公式大致是说, 一个世界力迫一个乘性合取, 当且仅当存在" (Em "那个世界的一种划分")
      ", 把它分成分别力迫公式的各个组成部分的分量. 这种关于划分的叙述暗示了一种意义, "
      "在这种意义上, 乘性的 (或者用相关逻辑的术语来说, 内涵的) 联结词依赖于世界的"
      (Em "内部结构") ". 在此之上, 可以这样理解" $wand "的公式: 如果" $m
      "是函数的代价, " $n "是 (任何) 参数的代价, 那么得到把函数应用于参数之结果的代价就是"
      (&d* $m $n) ". 加性联结词的子句则应当从信息的守恒而非分割的角度来理解. "
      "例如, 要确立一个加性合取, 在证明每个合取支时都可以使用相同的信息.")
   (P "读者也许已经认出了这与Day构造在处理乘性联结词上的相似之处. "
      "这可以精确地表述如下: 给定命题字母的一个解释, 我们可以在" (^ $Set $M:sc)
      "中定义一个对象" (Sem $pl) ", 其中"
      (MB (&= (ap (Sem $pl) $m)
              (Choice0 ((setE $ast) (: (Mtext "若&nbsp;") (&models $m $pl)))
                       ($emp (: (Mtext "若&nbsp;") (&nmodels $m $pl))))))
      "态射部分是显然的. 利用" (^ $Set $M:sc) "的DCC结构, " (Sem $-)
      "可以归纳地扩展到所有公式. 于是两种语义之间的联系可以陈述如下:")
   ((Proposition #:id "prop-kripke-day")
    (Em "对于所有公式" $phi "与世界" $m ", " (ap (Sem $phi) $m) "非空当且仅当"
        (&models $m $phi) "."))
   (P "重要的一点是, 如果" $M:sc "不是连通的, 那么" (ap (Sem (&ast $phi $psi)) $m)
      "可以有不止一个元素; 并非每个" (Sem $phi) "都是" $1
      "的子对象. 因此, Urquhart形式的语义与Day的并不完全相同, "
      "但与之密切相关, 并且可以从中恢复出来 [34, 33].")
   (P "我们认为DCC语义与Kripke资源语义是互补的. DCC提供的是证明论的视角, "
      "强调推出与合取之间的伴随关系. Kripke语义独立地存在, 它强调一种以世界为参数的真的概念. "
      "世界结构可以理解为把关于资源的一些最低限度的假设公理化, "
      "其方式类似于Urquhart的考虑, 但有几处关键的分歧 [34]. "
      "Day构造提供了这两种观点之间的联系.")
   (P "最后再说一点. Urquhart在他的工作中旨在为容许收缩的相关逻辑建模, "
      "为此他加入了一个方程" (&= (&d* $m $m) $m) ". 这导致了与相关逻辑" (B "R")
      "的不匹配: "
      (&wand (@conj (@ (&wand $phi (&disj $psi $chi))) (@wand $psi $chi)) (@wand $phi $chi))
      "在Urquhart的语义中成立, 但在" (B "R")
      "中不可证. 我们这里没有这样的不匹配, 原因有二. 首先, 我们不接受这个方程, 因为"
      (B "BI") "对" (Q ",") "不容许收缩. 其次, 即使我们要给" (B "BI")
      "加上收缩, 我们也不会坚持" (&d* $m $m) "等于" $m
      ", 而只要求大于或等于. 在这方面, 我们的语义与Routley和Meyer的三元关系语义 [14, 36] "
      "相关; 但鉴于Day构造, 沿着Urquhart的路线以交换幺半群为原始概念, 似乎是一个自然的选择.")
   (H2. "量词" #:id "sec-quantifiers")
   (P "谓词版本的" (B "BI") "具有熟悉的直觉主义量词" $forall "和" $exists
      ". 它还具有内涵量词, 这是通过在项的层面上 (而不仅是在命题的层面上) "
      "施加结构上的限制而得到的. 这是用" (Em "变量束")
      "的概念来表述的, 它与命题束是分开的. 我们在这里用谓词" (B "BI")
      "的一个单种类版本来描述这一点.")
   (P (B "变量束. ") $x "用来遍历变量, 而" $X "遍历变量束."
      (MB (: (&::= $X (Alt $x (&\; $X $X) (&cm $X $X) $emp_m $emp_a)) $.))
      "变量束受线性限制的约束: 任何变量在一个束中至多出现一次.")
   (P (B "判断. ") "我们考虑上下文中的项与上下文中的命题, 其句法形式为"
      (MB (split16 (Vd $X (&: $t $Term)) (Mtext "和") (Vd $X (&: $phi $Prop))))
      "它们断言一个项或命题在上下文" $X "中是良构的 [25]. "
      "常项与谓词字母由模式判断给出, 并且与在束逻辑本身中一样, 收缩与弱化对"
      (Q ";") "是允许的, 而对" (Q ",") "则不允许. 我们略去形式定义, 接下来考虑量词.")
   (P "逻辑判断的形式为"
      (MB (QVd $X Γ $phi))
      "它断言" $phi "是" Γ "的后承, 其中相继式中的项与原子谓词根据" $X "是良构的.")
   (P (B "乘性规则.")
      (Rules (&rull (Lb $forall_new $I) (QVd (&cm $X $x) Γ $phi)
                    (QVd $X Γ (Qu $forall_new $x $phi)))
             (&rull (Lb $forall_new $E) (QVd $X Γ (Qu $forall_new $x $phi)) (Vd $Y (&: $t $Term))
                    (QVd (&cm $X $Y) Γ (Subst $phi $t $x)))
             (&rull (Lb $exists_new $I) (QVd (&cm $X $Y) Γ (Subst $phi $t $x)) (Vd $Y (&: $t $Term))
                    (QVd $X Γ (Qu $exists_new $x $phi)))
             (&rull (Lb $exists_new $E) (QVd $X Γ (Qu $exists_new $x $phi))
                    (QVd (&cm $Y $x) (&cm Δ $phi) $psi)
                    (QVd (&cm $X $Y) (&cm Γ Δ) $psi))))
   (P (B "加性规则.")
      (Rules (&rull (Lb $forall $I) (QVd (&\; $X $x) Γ $phi)
                    (QVd $X Γ (Qu $forall $x $phi)))
             (&rull (Lb $forall $E) (QVd $X Γ (Qu $forall $x $phi)) (Vd $X (&: $t $Term))
                    (QVd $X Γ (Subst $phi $t $x)))
             (&rull (Lb $exists $I) (QVd $X Γ (Subst $phi $t $x)) (Vd $X (&: $t $Term))
                    (QVd $X Γ (Qu $exists $x $phi)))
             (&rull (Lb $exists $E) (QVd $X Γ (Qu $exists $x $phi))
                    (QVd (&\; $X $x) (&\; Δ $phi) $psi)
                    (QVd $X (&\; Γ Δ) $psi))))
   (P $forall_new "的引入规则的想法是, 我们可以按通常推出全称量化的方式推出"
      (Qu $forall_new $x $phi) ", 只是变量" $x
      "必须与所有其他变量处于乘性组合之中. 在消去规则中, "
      "我们必须小心, 不能把任意的项代换为" $x ", 而只能代换那些尊重" $x "与"
      $X "中其他变量之间的乘性关系的项. 特别地, " $t "不能包含任何出现在" $X
      "中的这些其他变量; 这一要求由线性限制来实现. 全称引入规则有通常的限制, 即"
      $x "不能出现在" Γ "中; 类似地, 存在消去规则有" $x "不能出现在" Δ "或" $psi
      "中的限制.")
   (P "这些观察的一个推论是, 把" $forall_new "字面上读作" (Q "对所有")
      "并不完全合理. 我们必须考虑到, 在" (Qu $forall_new $x $phi) "中, " $x
      "与其他变量之间的乘性关系必须得到遵守. 就共享解释而言, 我们会把它读作"
      (Q "对所有不与" $phi "中其他变量共享资源的" $x) ", 或者更简短地说, 对所有"
      (Em "新的") " (new) " $x ". " $forall_new
      "这一名称可以认为来自它与Idealized Algol中新的存储变量之间的关系. "
      "类似的考虑也适用于" $exists_new ".")
   (P "重要的是要避免把" $forall_new
      "看作无穷乘性合取的陷阱; 这种想法有时会被提到, 类比于把加性量化看作无穷加性合取的观点. "
      "相反, " $forall_new "与乘性推出" $wand
      "紧密相关, 尽管在受限的情况下也可能有一个与乘性合取相关的版本. "
      "按照 [20] 的思路表述一个同时推广这两者的依赖函数类型, 会是很有趣的.")
   (P "对于加性全称量词, 人们在这里也许会预期消去规则被表述为"
      (MB (&rull (Lb $forall $E) (QVd $X Γ (Qu $forall $x $phi)) (Vd $X (&: $t $Term))
                 (QVd $X Γ (Subst $phi $t $x))))
      "{译注: 原文中这条规则与上面加性规则中的" (: $forall $E)
      "印得完全相同; 译文保留原样.} "
      "如果在项的层面上对" (Q ";")
      "有收缩, 这样的规则就是可容许的. 类似的考虑也适用于加性存在量词.")
   (P "现在我们把Kripke资源语义扩展到量词上. 为此, 我们必须先定义" (Em "环境")
      "的概念, 它指定变量到个体的绑定. 为此, 我们假设给定了" (^ $Set $M:sc)
      "中的一个函子" $D "; 这个函子就是" (Q "个体域")
      ". 与直觉主义逻辑的可能世界语义中一样, 使用函子而不是常集合, "
      "使得在不同的世界中可以存在不同的个体集合.")
   ((Example #:id "ex-nat")
    "考虑自然数在加法下的幺半群" (&= $M:sc (tu0 $N $0 $+ $<=))
    ". 那么可以把" $D "取为把" $n "送到集合" (setE $0 $..h (&- $n $1))
    "的函子, 其态射部分为包含映射. 在这里, 借用共享解释中关于命令式程序设计的说法, "
    "我们可以把集合" (app $D $n) "看作指定了在世界" $n "处活跃的内存位置的集合.")
   (P "继续定义. 给定这样一个函子" $D ", 对于变量束" $X ", 我们可以如下定义"
      (Em "环境函子") (Sem $X) ":"
      (MB (Tab #:attr* '((columnspacing "3em")) "left left"
               (list (&= (Sem $x) $D) "")
               (list (&= (Sem $emp_m) $I) (&= (Sem (&cm $X $Y)) (&ast (Sem $X) (Sem $Y))))
               (list (&= (Sem $emp_a) $1)
                     (: (&= (Sem (&\; $X $Y)) (&conj (Sem $X) (Sem $Y))) $.))))
      "这里右边的" $ast "是Day的张量积, 而" $conj
      "是函子的笛卡尔积. 因此, 每个" (Sem $X) "都是一个函子, 所以当"
      (&sqsube $n $m) "且" (&in $a (ap (Sem $X) $m)) "时, 我们得到一个元素"
      (&in (ap (ap (Sem $X) (@ (&sqsube $n $m))) $a) (ap (Sem $X) $n)) ".")
   (P "谓词" (B "BI") "的力迫关系的形式为"
      (MB (Frc $X $u $m $phi))
      "其中" (&in $m $M) "与前面一样是一个世界, " $phi
      "是一个公式, 可能涉及量词与谓词字母, 而" (&in $u (ap (Sem $X) $m))
      "是在世界" $m "处适合于变量束" $X "的一个" (Em "环境")
      ". (我们在这里强调, 环境是一个集合的元素, 而不是" (^ $Set $M:sc) "中的一个映射.)")
   (P "环境的函子作用使我们可以表述Kripke单调性的一个扩展:"
      (MB (: (Frc $X $u $n $phi) (Mtext "&nbsp;且&nbsp;") (&sqsube $m $n)
             (Mtext "&nbsp;蕴涵&nbsp;")
             (Frc $X (@ (ap (ap (Sem $X) (@ (&sqsube $m $n))) $u)) $m $phi) $.)))
   (P "现在我们来给出量词的语义. 加性量词的语义是标准的, 而乘性量词使用幺半群结构, 如下:"
      (MB (Tab #:attr* '((columnspacing "1em")) "left left left"
               (list (Frc $X $u $m (Qu $forall $x $phi)) (Mtext "当且仅当")
                     (: $forall (&sqsube $n $m) $. $forall (&in $d (ap $D $n)) $.))
               (list "" "" (Frc (&\; $X $x) (tu0 (ap (ap (Sem $X) (@ (&sqsube $n $m))) $u) $d) $n $phi))
               (list (Frc $X $u $m (Qu $exists $x $phi)) (Mtext "当且仅当")
                     (: $exists (&in $d (ap $D $m)) $. (Frc (&\; $X $x) (tu0 $u $d) $m $phi)))
               (list (Frc $X $u $m (Qu $forall_new $x $phi)) (Mtext "当且仅当")
                     (: $forall $n $. $forall (&in $d (ap $D $n)) $.))
               (list "" "" (Frc (&cm $X $x) (bra0 (&cm $u $d)) (&d* $n $m) $phi))
               (list (Frc $X $u $m (Qu $exists_new $x $phi)) (Mtext "当且仅当")
                     (: $exists $n $. $exists (&in $d (ap $D $n)) $.))
               (list "" "" (: (Frc (&cm $X $x) (bra0 (&cm $u $d)) (&d* $n $m) $phi) $.)))))
   (P "在乘性的情形中, 我们使用了Day张量积的配对运算" (bra0 (&cm $u $d))
      " (第" (Ref "sec-day") "节). 在每种情形中, 它都取一个环境"
      (&in $u (ap (Sem $X) $m)) "和一个元素" (&in $d (ap $D $n)) ", 构成元素"
      (&in (bra0 (&cm $u $d)) (ap (@ast (Sem $X) $D) (&d* $m $n)))
      ". (从环境函子的定义可以注意到, 这个函子" (&ast (Sem $X) $D)
      "事实上等于" (Sem (&cm $X $x)) ", 所以这些定义是类型正确的.)")
   (P $forall "与" $forall_new "的区别在于, 前者只在满足" (&sqsube $n $m)
      "的可达世界中考虑元素" (&in $d (ap $D $n))
      ", 而对于后者, 我们看向一个完全分离的世界" $n ", 然后用幺半群运算" $d*
      "把它与" $m "组合起来.")
   (P "乘性存在量词在另一方面也与其加性对应物不同. 来自直觉主义逻辑的加性" $exists
      "常被描述为" (Q "局部的") ", 因为其定义停留在同一个世界, 而对于" $forall
      ", 你要前往可达的世界去寻找元素. 乘性的" $exists_new
      "在寻找一个存在的元素时并不停留在同一个世界, 但也不沿着可达的路线前行; "
      "它跳到一个任意的世界 (无论可达与否) 去寻找一个元素, "
      "然后在由乘性组合形成的环境中考虑所得的公式.")
   (P "如果回到第" (Ref "sec-sharing") "章以及共享解释, 乘性量词与"
      (Q "新性") "的联系就很清楚了. 在共享模型中, 跳到一个与当前世界乘性分离的世界, "
      "保证了所得到的元素不会干扰在当前世界求值的任何标识符. "
      "这种不干扰性质是命令式语言中局部状态的特征性质之一.")
   (P "我们以引论中首次提到的另一点来结束本章. 在个体的层面上引入束结构, "
      "提出了这样一个问题: 这些信息将如何被纳入命题联结词的规则之中. "
      "对于每个联结词, 我们都必须选择在个体的层面上遵循乘性的还是加性的维护方式. "
      "乘性联结词最常见的情形实际上是交叉的情形, 即乘性联结词允许同一个变量在其组成部分之间共享 "
      "(例如, 线性逻辑的谓词版本就采取了这种做法). 在" (B "BI")
      "中, 我们还有更彻底的乘性维护的可能性. 对谓词" (B "BI")
      "的全面讨论超出了本文的范围: 谓词" (B "BI")
      "的细节, 包括它的证明论, 以及在预层与纤维化 (索引) 范畴中的Kripke语义与范畴语义, "
      "可以在 [33] 中找到. 不过, 我们会在下一章以逻辑程序设计为题说明其中的一些要点.")
   (H2. "共享解释, 其二" #:id "sec-sharing-2")
   (P "现在的背景想法是逻辑程序设计, 以证明搜索为原始概念. 同样, "
      "我们有一种内涵的资源概念. 这里的资源是出现在答案代换中的变量. "
      "它们是分布式的, 意思是对变量的访问在证明搜索的过程中会被局限在特定的分支上. "
      "在公式本身的层面上, 这产生了逻辑程序中一种新形式的模块性.")
   (P "逻辑程序设计的证明论解释简单而优雅. 一个" (Em "程序")
      "被表达为相继式的前件 (或上下文) " $P:script ", 而一个" (Em "目标")
      "被表达为后件, 通常是存在量化的. 目标" (Qu $exists $x $G)
      "常以Prolog的风格写作" (app $G $X) ", 其中" $X "被称为" (Q "逻辑变量")
      ". 整个相继式" (Qy $P:script (Qu $exists $x $G))
      "被解释为一个请求, 要求计算一个序对" (tu0 $Phi $sigma) ", 其中" $sigma
      "是" $X "的" (Em "答案代换") ", 而" $Phi "是相继式" (Vd $P:script (ap $G $sigma))
      "的一个" (Em "证明") ".")
   (P "在操作上, 我们必须描述当给定一个目标时如何执行程序. "
      "首先回想一下, 推理规则可以读作从结论到前提的" (Em "归约算子")
      ". (Kleene [21] 针对经典谓词演算的情形解释了这一点.) "
      "这样的算子是证明搜索 (或者说反向链接) 的基本单位, "
      "正如推理规则是演绎 (或者说正向链接) 的基本单位.")
   (P "基于" (Em "目标导向的证明搜索") "的语义在计算上很有吸引力. 固定一个程序"
      $P:script ", 然后非形式地如下进行:"
      (Ul
       (Li "给定一个复合目标" $G ", 我们首先把对应于" $G
      "最外层联结词的引入规则作为归约算子来应用, 以此归约" $G
      ". 这一归约过程不断重复, 直到所有剩下的目标公式都是" (Em "原子的")
      ". 例如, 给定目标" (&conj $G_1 (@-> $G_2 $G_3)) ", 我们构造树"
      (MB (&rull (: (Lb $conj $I) $.)
                 (split8 (&rule $vellip (Qy $P:script $G_1))
                         (&rull (Lb $-> $I)
                                (&rule $vellip (Qy (&\; $P:script $G_2) $G_3))
                                (Qy $P:script (&-> $G_2 $G_3))))
                 (Qy $P:script (&conj $G_1 (@-> $G_2 $G_3)))))
      "注意右上方的那一步把" $G_2 "加入了程序;")
       (Li "给定一个原子目标" $A ", 我们通过一个" (Em "归结")
      "步骤调用程序. 假设程序包含一个形如" (Qu $forall $x (&-> $G $B))
      "的命题, 其中" $B "是原子的, 并且存在一个对" $x "的代换" $sigma "使得"
      (&= (ap $B $sigma) $A) ". 那么我们可以立即着手处理" (Em "子目标")
      (ap $G $sigma) ":"
      (MB (: (&rule (Qy $P:script (ap $G $sigma)) (Qy $P:script $A))
             (Side "(" (Qu $forall $x (&-> $G $B)) "在" $P:script "中, "
                   (&= (ap $B $sigma) $A) ")") $.)))))
   (P "这种操作语义有几个令人满意的特点. 最重要的是, 它" (Em "不是非常非确定性的")
      ", 从而把对回溯的需要减少到可以接受的程度. "
      "关于这一计算模型的更多细节可以在 [27, 35, 26, 17] 中找到.")
   (P "按照这种目标导向策略构造的证明称为" (Em "一致证明")
      " [27, 35]. 一致证明对整个" (B "BI") " (实际上对整个直觉主义逻辑也是如此) "
      "并不是完全的. 例如, 考虑下面这个平凡可证的相继式:"
      (MB (: (Vd (&disj $G $H) (&disj $G $H)) $.))
      "为了看出这个相继式没有一致证明, 考虑" (: $disj $I) "规则:"
      (MB (split16 (&rule (Vd Γ $G) (Vd Γ (&disj $G $H)))
                   (: (&rule (Vd Γ $H) (Vd Γ (&disj $G $H))) $.)))
      "任何归约" (Vd (&disj $G $H) (&disj $G $H)) "右边的尝试都会首先迫使在" $G "与" $H
      "之间作出过早的选择, 例如导致"
      (MB (Vd (&disj $G $H) $G))
      "而这显然是不可证的.")
   (P "然而, 一致证明对于" (B "BI") "的" (Em "子句式遗传Harrop")
      "片段是完全的. 基本的想法是限制允许出现在相继式两边的命题类别, 左边是"
      (Em "程序子句") $P ", 右边是" (Em "目标") $G
      ". 这两个类别 (在这里为简单起见, 我们采用一种简化的形式, 并忽略一些操作上的问题) "
      "通过互归纳定义如下, 其中" $A "遍历原子命题:"
      (MB (Tab #:attr* '((columnspacing "0.5em")) "right left left"
               (list (: (Mtext "程序子句&nbsp;") $P) $::=
                     (Alt $A (Qu $forall $x (&-> $G $A)) (Qu $forall_new $x (&wand $G $A))))
               (list (: (Mtext "目标&nbsp;") $G) $::=
                     (Alt $A (&conj $G $G) (&ast $G $G) (&disj $G $G)))
               (list "" "" (: $\| (Alt (&-> $P $G) (&wand $P $G)) $\|))
               (list "" "" (: $\| (Alt (Qu $exists $x $G) (Qu $exists_new $x $G)) $.)))))
   (P "一个相继式如果具有" (Vd $P:script $G) "的形式, 其中" $P:script
      "是程序子句的束, " $G "是一个目标, 就称它为遗传Harrop相继式. 对于"
      (Qu $forall $x (&-> $G $A)) "和" (Qu $forall_new $x (&wand $G $A))
      "中的每一个, 我们都得到归结步骤的一个版本. 事实上, 也有交叉的情形, 一种是"
      $forall_new "与" $-> "配对, 另一种是" $forall "与" $wand
      "配对. 后一种情形就是线性逻辑所采取的, 因而也是Lolli [18] 与Lygon [17, 35] 所采取的.")
   (P "一致证明对遗传Harrop相继式是完全的, 这一证明最自然地依赖于" (B "BI")
      "作为相继式演算的表述 [34], 其中消去规则被换成了" (Q "左规则")
      ", 它们把联结词引入到相继式的左边. 只要我们把注意力限制在正规证明上, "
      "这样的表述就与自然演绎的表述等价. 这些论证的细节超出了我们目前的范围. "
      "不过, 稍微更详细地考虑归结规则本身会有所帮助. 回想一下, 我们对量词的处理要求向相继式引入一集变量, "
      (QVd $X Γ $G) "表示" $X "是出现在" Γ "和" $G
      "中的一阶变量的集合. 归结显式地使用了这些变量.")
   (P "在谓词" (B "BI") "中, " $wand "的消去规则 [33] 可以换成左规则"
      (MB (: (&rull (Lb $wand $L) (split8 (QVd $X Γ $E) (QVd $Y (&cm Δ $F) $G))
                    (QVd (&cm $X $Y) (&cm Γ (&wand $E $F)) $G))
             $.))
      "类似地, " (: $forall_new $E) "规则可以换成左规则"
      (MB (: (&rull (Lb $forall_new $L) (QVd (&cm $X $x) (&cm Γ (app $E $x)) $F)
                    (QVd $X (&cm Γ (Qu $forall_new $x $E)) $F))
             $.))
      "把这两者合在一起, 再加上一个代换, 乘性子句" (Qu $forall_new $x (&wand $G $A))
      "的归结规则就可以表达为如下的可推导规则:"
      (MBL "(1)"
           (&rull (Pr "Resolution")
                  (split8 (QVd $X Γ $G)
                          (Ax (: $Id (Side "(" (&= (ap $A $sigma) (ap $B $sigma)) ")"))
                              (QVd $Y (ap $A $sigma) (ap $B $sigma))))
                  (QVd (&cm $X $Y) (&cm Γ (Qu $forall_new $y (&wand $G $A))) $B))))
   (P "类似的论证描述了加性子句的情形.")
   (P "加性子句的行为在类Prolog语言中是我们熟悉的, 而" (B "BI")
      "提供的乘性子句则有一种不同的解释, 它解释了逻辑程序设计中的" (Em "局部变量")
      "与" (Em "干扰") ". 一个例子将说明这些想法.")
   (P "考虑著名的" (Q "积木世界") " [40] 的一个简单版本, 其中一只机械臂要操纵积木, "
      "积木在这里标记为" $x ", " $y "和" $z ". 进一步假设我们希望从计算中移除"
      -- "设想它也许是一个建造过程" -- "任何可能有缺陷的部件. 一个可能的程序" $P:script "的草图跟在图后:"
      (Center BlocksWorld)
      (CodeB "empty.         % the robot's arm is empty
clear(X).      % X supports nothing else
support(X).    % X is supported by the ground
on(Y,X).       % Y is on top of X

defect(X).     % X is defective

...

ready *- ...   % the robot's arm is in position and
               % other conditions hold

defect(X) &lt;- remove(X) &amp; clear(X).   % we write &amp; for
                                      % additive conjunction
remove(X) *- empty * ready.

..."))
   (P "这里我们打算让" (Q "remove") "的程序子句中的逻辑变量" $X "不像在类Prolog语言中那样由"
      $forall "量化, 而是由" $forall_new "量化. 假设" (Q "defect") "的子句中的量化是通常的, 类Prolog的"
      $forall ".")
   (P "假设积木" $x "可能有缺陷, 即我们已经到达了子目标" (app (Pr "defect") $x)
      ". 通过以类Prolog的方式调用子句" (Q "defect") ", 我们得到子目标"
      (app (Pr "remove") $x) ". 现在我们准备按照 (1) 中的归结规则所描述的那样调用"
      (Q "remove") "的子句. 代换" $sigma
      "是这个计算的最终答案代换的一个片段, 它把约束变量" $X "替换为" $x
      ", 从而与子目标" (app (Pr "remove") $x) "相匹配. 由于不需要其他变量, 束" $Y
      "是空的. 于是我们得到归结的如下实例:"
      (let ((rm (lambda (a) (app (Pr "remove") a))))
        (MB (&rull (Pr "Resolution")
                   (split8 (QVd $W $P:script $G)
                           (Ax $Id (QVd $x (rm $x) (rm $x))))
                   (QVd (&cm $W $x) (&cm $P:script (Qu $forall_new $X (&wand $G (rm $X))))
                        (rm $x)))))
      "其中" (&= $G (&ast (Pr "empty") (Pr "ready"))) ".")
   (P "由此立即可知, " $x "这块可能有缺陷的积木不能再参与计算, 计算沿着左边的分支向上进行. "
      "如果我们采用的是类Prolog风格的" (Q "remove") ", " $x
      "就可能在左边的分支上留存下来, 从而需要额外的代码来保证它不出现在后续的建造中.")
   (P "因此, 在这种设定下, " $x "的使用对于" (Q "remove") "子句的调用是" (Em "局部的")
      ", 并且" $x "不能被" (Q "remove") "与其他子句共享. 这与加性归结所产生的情形形成对比, "
      "在后者中, (片段的) 答案代换中所用的变量是全局的, 可以共享. 更一般地, 给定两个子句"
      (MB (split16 (Qu $forall_new $x (&wand $G (app $A $x)))
                   (Mtext "和")
                   (Qu $forall_new $x (&wand $G^ (app $A^ $x)))))
      $forall_new "的使用可以解释为强制它们互不干扰, 即由它们的调用所生成的答案代换片段是不相交的. "
      "这种行为部分来自" (: $wand $L) "的形式, 其中变量束" (tu0 $X $Y)
      "被分配到证明搜索的左右两个分支上. 在语义上, 对于" (^ $Set $M:sc)
      "中的模型, 这种行为可以在谓词" (B "BI") "中推出的力迫关系 (的一种情形) 中看到:"
      (MB (Tab #:attr* '((columnspacing "1em")) "left left"
               (list (Frc (&cm $X $Y) (bra0 (&cm $u.X $u.Y)) (&d* $m.X $m.Y) (&wand $G $A))
                     (Mtext "当且仅当"))
               (list (Ind 2 (split1 (: $forall $n) (: $forall $Z) (: $forall (&in $v (ap (Sem $Z) $n)))) (Frc (&cm $Z $Y) (bra0 (&cm $v $u.Y)) (&d* $n $m.Y) $G)) "")
               (list (Ind 6 (Mtext "蕴涵&nbsp;") (: (Frc (&cm $X $Z) (bra0 (&cm $u.X $v)) (&d* $m.X $n) $A) $.)) ""))))
   (P "这里我们要求" (Vd $Y (&: $G $Prop)) "且" (Vd $X (&: $A $Prop))
      ", 并且使用的是Day张量积的配对运算. 在" $G "的子句中使用的环境"
      (&in $v (ap (Sem $Z) $n)) "的任意性, 反映了" $G
      "那一分支的计算上的答案代换仍有待计算这一事实. 因此, 量词的作用是调节变量的作用域. "
      "这同样反映在量词的语义子句中:"
      (MB (Tab #:attr* '((columnspacing "1em")) "left left"
               (list (Frc $X $u $m (Qu $forall_new $x $A)) (Mtext "当且仅当"))
               (list (Ind 4 $forall $n $. $forall (&in $d (ap $F $n)) $.
                          (: (Frc (&cm $X $x) (bra0 (&cm $u $d)) (&d* $n $m) $A) $.)) ""))))
   (P "这里, 实例化后的子句的环境是取整个子句的环境与由归结步骤所确定的代换的解释的Day积而形成的. "
      "这些主题将在 [32] 中进一步展开.")
   (H2. "背景中的BI" #:id "sec-context")
   (P (B "与相关逻辑的关系. ") (B "BI")
      "应当被看作一种相关逻辑, 在这里我们遵循Stephen Read [36], 广义地把"
      (Q "相关逻辑") "理解为指称各种控制结构规则使用的逻辑, 而不一定是那些具有收缩的逻辑. "
      "在这一背景下, 最初催生了束的问题并不涉及推出本身, "
      "而是加性合取对析取的分配 (见 [14]); 也就是说,"
      (MB (Vd (&conj $phi (@disj $psi $chi)) (&disj (@conj $phi $psi) (@conj $phi $chi))))
      "及其逆. 困难在于, 在省略了结构规则的逻辑的标准相继式演算中, 分配律不成立, "
      "而它在主要的相关逻辑" (B "R")
      "中是存在的. 束被用来对结构规则作更细致的处理, 这对于解释分配律是至关重要的.")
   (P $conj "对" $disj
      "的分配律在相关逻辑圈内外一直是争论的来源 (生动的叙述见 [7]). "
      "但就我们的目的而言, 这场争论并不是一个严重的问题. 简单地说, "
      "分配律在Kripke资源语义中是有效的, 我们把这种语义看作一种自然的语义, "
      "并且在由这种语义所辩护的情境中工作时, 我们必须接受分配律. "
      "类似地, 利用" (&conj $E (@ $-))
      "是左伴随这一事实, 分配律在证明的语义中也立即成立. "
      "这并不是说人们在所有情况下都想要分配律; 用线性定型为domain理论提供类型结构 [31] "
      "就是一个不想要分配律的极好例子.")
   (P "从这一历史视角来看, (命题) " (B "BI") "与" (B "R")
      "的关系可以陈述如下: 要从Dunn针对正" (B "R") "的相继式演算"
      (^ (Bold "NR") $+) "得到" (B "BI") ", 首先去掉乘性收缩, 然后加入乘性合取 (fusion) 的单位"
      $I ", 最后加入直觉主义的假" $bottom "与推出" $-> ". 我们相信, " (B "BI")
      "也与Belnap的显示逻辑方案密切相关, 后者给出了一种把几种逻辑混合在一起的方法 [6, 4].")
   (P "虽然我们承认对相关逻辑的这份历史上的亏欠, 但" (B "BI")
      "本可以通过这种方式得到这一" (Em "事实") ", 并不能说明它的" (Em "意义")
      ". 也就是说, 人们究竟为什么会考虑以这种方式修改" (B "R") "的表述呢? "
      "因此, 我们对" (B "BI") "的叙述多少带有一点修正主义的色彩. 在某种意义上, "
      "我们的目的是表明" (B "BI") "以及束本身" (Em "本可以") "从何而来.")
   (P "扼要重述一下, 我们从注意到一种奇怪的不对称性开始. 把合取 (甚至析取, "
      "借助相关逻辑学者的fission或线性逻辑的par) 分解为乘性与加性两个成分, "
      "已经有几十年的历史了, 但对推出的类似的直接分解却一直没有受到重视. "
      "于是, 问一问能否给出这样的分解似乎是很自然的; 毕竟, 推出位于逻辑的最核心. "
      "接着我们论证了, 这个问题连同关于推出的证明论考虑, 如何导致使用两种形式的上下文扩张. "
      "然后, 语义提供了证据, 表明最初的问题是值得问的, "
      "特别是用双闭范畴表述的语义, 它把" (B "BI") "展示为一个自然出现的逻辑.")
   (P "相比之下, 似乎可以公平地说, (除了一些例外 [36, 41]) "
      "束主要是作为相关逻辑学者工作中的一种技术手段出现的. 而从外部看来, 观点往往不那么宽厚. "
      "例如, Došen在他的亚结构逻辑史 [12] 中提到了" (Q "非标准Gentzen系统的复杂之处")
      "和" (Q "技术上不健全的性质") ", 这些评论直接针对成束的形式系统, "
      "或者针对使它们成为必要的那些特点 (比如分配律). 当为了解释某个特定的逻辑而向Gentzen形式系统中"
      "加入额外的常项或联结词时, 在 [4] 中甚至可以看到某种遗憾.")
   (P "然而, 我们要论证的是, 束确实具有良好的概念地位. "
      "人们可以从对合取与推出之间证明论关系的考虑出发得到它们. "
      "另一条也许更有说服力的途径来自双闭范畴, 在那里合取与推出之间的伴随关系不可避免地导向束结构. "
      "从这一观点来看, 束并不是纯技术性的, 也不是特别不健全的; "
      "相反, 在某些情况下, 束结构在语义上是不可避免的.")
   (P "我们还概述了" (B "BI") "如何容许基于共享的" (Q "资源解释")
      ". 我们在这方面的结果更具尝试性, 需要时间来评估其后果. "
      "但我们确实相信应用上有很好的可能性, 其中一些在配套论文以及其他正在撰写的论文中有更详细的描述. "
      "撇开" (B "BI") "的具体内容不谈, 基于束的控制结构规则的方法, "
      "为在程序与规约中控制信息依赖的作用域与动态范围开启了更多的可能性.")
   (P "我们以关于相关逻辑与束的两点一般看法来结束这一部分. 首先, 我们建议, "
      "通过关注范畴论的证明论, 特别是关注前件与逻辑联结词之间的结构关系, "
      "也许可以得到对现有相关逻辑的有用分析, 或者找出有趣的变体. "
      "其次, 其他相关逻辑也许会受益于令人信服的证明 (而不仅仅是公式) 的资源解释. "
      "这样的解释不容易找到, 但有理由相信它们应当不同于那些不基于束的亚结构逻辑的资源解释 "
      "(因为语义性质不同, 分配律就是一个例子).")
   (P (B "与线性逻辑的关系. ")
      "我们已经在引论中承认了线性逻辑的主导性影响; 这里我们想详细讨论几点不同之处. "
      "目的是通过与一个众所周知的系统作比较来帮助理解, "
      "特别是要越过它们之间表面上的相似性 (两种逻辑都结合了乘性推出与加性推出). "
      "比较的对象是带" (Q "!") "的直觉主义线性逻辑, 而不是更小的片段.")
   (P "第一, 赋予联结词的非形式解读是不同的. 线性推出" (&lolli $phi $psi)
      "常被认为是关于只使用参数一次的, 而乘性推出" (&wand $phi $psi)
      "并不容易接受这样的解读. 不过, 共享解释提供了一种联结词的解读, "
      "它与多次使用其参数的" $wand "类型函数的存在是相容的.")
   (P "第二, 束与线性逻辑的某些表述 (例如 [16, 5]) 中所用的分区上下文" (Em "并不")
      "相似. 特别地, " (Q ";") "与" (Q ",") "可以在束中嵌套, 并且" (Q ";")
      " (正如" (Q ",") ") 在逻辑中被内化为一个联结词, 而分区标记" (Q ";")
      "并不以这种方式内化. (线性逻辑中对束的使用, 比如 [39], "
      "似乎并不旨在提供对推出的任何分析. 此外, 这类使用与相关逻辑中先前工作的关系也不清楚.)")
   (P "第三, 线性逻辑容许把" $-> "分解为" (&lolli (&bang $phi) $psi) ", 而" (B "BI")
      "不容许用" $wand "对" $-> "作类似的分解.")
   (P "第四, 与" (B "R") "一样, " (B "BI")
      "是一个分配的逻辑, 其中加性合取对加性析取分配. 线性逻辑不容许分配律.")
   (P "第五, 线性逻辑的范畴模型基于两个闭范畴, 而对于" (B "BI")
      ", 我们使用的证明语义基于带有两个闭结构的单个范畴. 事实上, 从范畴论的观点来看, " (B "BI")
      "表现为一种自然的发展 (这并不是说它是唯一的). 线性逻辑的模型最初是用单个闭范畴加上一个余单子"
      (Q "!") "来描述的 [42]. 后来, 直觉主义结构与线性结构被赋予了同等的地位, "
      "形式是两个分开的闭范畴, 一个是对称幺半的, 另一个是笛卡尔的, 它们之间有函子相连 [8, 5]. "
      (B "BI") "也把线性方面与直觉主义方面置于平等的地位, 但更进一步, 要求这两个闭结构位于同一个范畴中.")
   (P "第六, " (B "BI") "的Tarski式模型以真的概念来解释公式, "
      "它是通过结合直觉主义逻辑与相关逻辑的现有语义而得到的. "
      "我们不知道线性逻辑有什么类似的语义, 能把乘性联结词与加性联结词的标准语义结合起来.")
   (P "第七, 线性逻辑有许多生动的计算解读, 包括: 基于最初的相干空间模型的使用次数解读; "
      "基于严格函数模型的及早求值与惰性求值解读; 证明的并发解读 [1]; "
      "以及逻辑程序设计解释 [35, 18]. 在" (B "BI")
      "相对早期的这些日子里, 我们只有两种相关的计算解读: "
      "一种基于命令式程序设计, 另一种基于逻辑程序设计.")
   (P "第八, " (B "BI") "除了通常的加性量词之外, 还有乘性量词" $forall_new "和"
      $exists_new ". 尽管多年来关于这一话题有不少议论, 我们却一直未能找到一个具有乘性量词的, "
      "已经完整建立起来的谓词逻辑. 也就是说, 除了Ambler只针对存在量词的系统 [2] "
      "(其表述比我们的要复杂一些) 之外, 我们没有找到这样的逻辑. 同样相关的还有 [20] 中的乘性依赖函数类型理论, "
      "以及它的纤维化语义 [19]; 顺便一提, 它可以被看作依赖于一种适合依赖类型论的束.")
   (P (B "致谢. ")
      "我们感谢Pablo Armelin, Guy McCusker, Peter Schroeder-Heister和Edmund Robinson"
      "关于这项工作的有益讨论. 感谢英国EPSRC的部分资助.")
   (H2 "参考文献")
   (Ul
    (Li "[1] S. Abramsky, " (I "Computational interpretations of linear logic")
        ", Theoretical Computer Science, vol. 111 (1993), no. 1–2, pp. 3–57.")
    (Li "[2] S. Ambler, " (I "First order linear logic in symmetric monoidal closed categories")
        ", Ph.D. thesis, University of Edinburgh, 1992.")
    (Li "[3] A. R. Anderson and N. D. Belnap, "
        (I "Entailment: the logic of relevance and necessity, volume I")
        ", Princeton University Press, 1975.")
    (Li "[4] A. R. Anderson, J. M. Dunn, and N. D. Belnap, "
        (I "Entailment: the logic of relevance and necessity")
        ", vol. II, Princeton University Press, 1992.")
    (Li "[5] A. Barber and G. D. Plotkin, " (I "Dual intuitionistic linear logic")
        ", submitted, October 1997.")
    (Li "[6] N. D. Belnap, " (I "Display logic")
        ", Journal of Philosophical Logic, vol. 11 (1982), pp. 375–414.")
    (Li "[7] ———, " (I "Life in the undistributed middle")
        ", Substructural logics (K. Došen and P. Schroeder-Heister, editors), "
        "Oxford University Press, 1993, pp. 31–42.")
    (Li "[8] P. N. Benton, " (I "A mixed linear and non-linear logic: proofs, terms and models")
        ", Proceedings of computer science logic '94, Kazimierz, Poland, "
        "Lecture Notes in Computer Science, no. 933, Springer-Verlag, Berlin, 1995.")
    (Li "[9] S. Brookes, M. Main, A. Melton, and M. Mislove (editors), "
        (I "Mathematical foundations of programming semantics, eleventh annual conference")
        ", Electronic Notes in Theoretical Computer Science, vol. 1, Elsevier Science, 1995, "
        "Tulane University, New Orleans, Louisiana.")
    (Li "[10] B. J. Day, " (I "On closed categories of functors")
        ", Reports of the midwest category seminar (S. Mac Lane, editor), "
        "Lecture Notes in Mathematics, vol. 137, Springer-Verlag, Berlin-New York, 1970, pp. 1–38.")
    (Li "[11] ———, " (I "An embedding theorem for closed categories")
        ", Category seminar, Sydney (G. M. Kelly, editor), Lecture Notes in Mathematics, "
        "no. 420, Springer-Verlag, Berlin-New York, 1974, pp. 55–64.")
    (Li "[12] K. Došen, " (I "A historical introduction to substructural logics")
        ", Substructural logics (K. Došen and P. Schroeder-Heister, editors), "
        "Oxford University Press, 1993, pp. 1–30.")
    (Li "[13] J. M. Dunn, " (I "Consecution formulation of positive R with co-tenability and t")
        ", in [3].")
    (Li "[14] ———, " (I "Relevant logic and entailment")
        ", Handbook of philosophical logic (D. Gabbay and F. Guenthner, editors), vol. III: "
        "Alternatives in Classical Logic, Synthese Library, no. 166, D. Reidel, Dordrecht, "
        "Holland, 1986, pp. 117–224.")
    (Li "[15] J.-Y. Girard, " (I "Linear logic")
        ", Theoretical Computer Science, vol. ? (1987), pp. 1–102.")
    (Li "[16] ———, " (I "On the unity of logic")
        ", Annals of Pure and Applied Logic, vol. 59 (1993), pp. 201–217.")
    (Li "[17] J. A. Harland, D. J. Pym, and M. Winikoff, "
        (I "Programming in Lygon: an overview")
        ", Proceedings of AMAST '96 (Berlin) (M. Wirsing and M. Nivat, editors), "
        "Lecture Notes in Computer Science, no. 1101, Springer-Verlag, 1996, pp. 391–405.")
    (Li "[18] J. S. Hodas and D. Miller, "
        (I "Logic programming in a fragment of intuitionistic linear logic")
        ", Information and Computation, vol. 110 (1994), no. 2, pp. 327–365.")
    (Li "[19] S. S. Ishtiaq and D. J. Pym, "
        (I "Kripke resource models of a dependently-typed, bunched " $lambda "-calculus")
        ", in preparation, available at " (Code "http://www.dcs.qmw.ac.uk/~pym") ".")
    (Li "[20] ———, " (I "A relevant analysis of natural deduction")
        ", Journal of Logic and Computation, vol. 8 (1998), no. 6, pp. 809–838.")
    (Li "[21] S. C. Kleene, " (I "Mathematical logic") ", Wiley and Sons, 1968.")
    (Li "[22] S. A. Kripke, " (I "Semantical analysis of intuitionistic logic I")
        ", Formal systems and recursive functions (J. N. Crossley and M. A. E. Dummett, editors), "
        "North-Holland, Amsterdam, 1965, pp. 92–130.")
    (Li "[23] Y. Lafont, " (I "The linear abstract machine")
        ", Theoretical Computer Science, vol. 59 (1988), pp. 157–180.")
    (Li "[24] J. Lambek and P. J. Scott, " (I "Introduction to higher-order categorical logic")
        ", Cambridge University Press, Cambridge, England, 1986.")
    (Li "[25] P. Martin-Löf, "
        (I "On the meanings of the logical constants and the justifications of the logical laws")
        ", Technical Report 2, Scuola di Specializziazione in Logica Matematica, "
        "Università di Siena, 1982.")
    (Li "[26] D. Miller, " (I "A logical analysis of modules in logic programming")
        ", Journal of Logic Programming, vol. 6 (1989), no. 1 and 2, pp. 79–108.")
    (Li "[27] D. Miller, G. Nadathur, F. Pfenning, and A. Ščedrov, "
        (I "Uniform proofs as a foundation for logic programming")
        ", Annals of Pure and Applied Logic, vol. 51 (1991), pp. 125–157.")
    (Li "[28] P. W. O'Hearn, "
        (I "Resource interpretations, bunched implications and the " $alpha $lambda "-calculus")
        ", in preparation, preliminary version to appear in Typed " $lambda "-calculus and applications, "
        "Lecture Notes in Computer Science, 1999.")
    (Li "[29] P. W. O'Hearn, A. J. Power, M. Takeyama, and R. D. Tennent, "
        (I "Syntactic control of interference revisited")
        ", to appear in Theoretical Computer Science, preliminary version in [9] and in [30].")
    (Li "[30] P. W. O'Hearn and R. D. Tennent (editors), " (I "Algol-like languages")
        ", Birkhäuser, Boston, 1997, two volumes.")
    (Li "[31] G. D. Plotkin, " (I "Type theory and recursion")
        ", slides for Scottfest talk, 1993.")
    (Li "[32] D. J. Pym, " (I "Logic programming with bunched implications")
        ", Electronic Notes in Theoretical Computer Science, vol. 17 (1998), extended abstract. 24 pp.")
    (Li "[33] ———, "
        (I "The semantics and proof theory of the logic of bunched implications, II: predicate BI")
        ", available on the web at " (Code "http://www.dcs.qmw.ac.uk/~pym") ", 1998.")
    (Li "[34] ———, "
        (I "The semantics and proof theory of the logic of bunched implications, I: Propositional BI")
        ", available on the web at " (Code "http://www.dcs.qmw.ac.uk/~pym") ", 1998.")
    (Li "[35] D. J. Pym and J. A. Harland, "
        (I "A uniform proof-theoretic investigation of linear logic programming")
        ", Journal of Logic and Computation, vol. 4 (1994), pp. 175–207.")
    (Li "[36] S. Read, " (I "Relevant logic: a philosophical examination of inference")
        ", Basil Blackwell, 1987.")
    (Li "[37] J. C. Reynolds, " (I "Syntactic control of interference")
        ", Conference record of the fifth annual acm symposium on principles of programming languages "
        "(New York), ACM, January 1978, also in [30], pp. 39–46.")
    (Li "[38] ———, " (I "The essence of Algol")
        ", Algorithmic languages: Proceedings of the international symposium on algorithmic languages "
        "(Amsterdam) (J. W. de Bakker and J. C. van Vliet, editors), North-Holland, October 1981, "
        "also in [30], pp. 345–372.")
    (Li "[39] P. Ruet and F. Fages, "
        (I "Concurrent constraint programming and mixed non-commutative linear logic")
        ", Proceedings of CSL '97 (Berlin), Lecture Notes in Computer Science, no. 1414, "
        "Springer-Verlag, 1997.")
    (Li "[40] E. D. Sacerdoti, " (I "A structure for plans and behaviour")
        ", Elsevier North Holland, 1977.")
    (Li "[41] P. Schroeder-Heister, "
        (I "Structural frameworks, substructural logics and the role of elimination inferences")
        ", Logical frameworks (G. Huet and G. Plotkin, editors), Cambridge University Press, "
        "1991, pp. 385–403.")
    (Li "[42] R. A. G. Seely, "
        (I "Linear logic, *-autonomous categories and cofree coalgebras")
        ", Categories in computer science and logic (Providence, Rhode Island) "
        "(J. W. Gray and A. Scedrov, editors), Contemporary Mathematics, no. 92, "
        "American Mathematical Society, 1989, pp. 371–382.")
    (Li "[43] A. S. Troelstra, " (I "Tutorial on linear logic")
        ", Substructural logics (K. Došen and P. Schroeder-Heister, editors), "
        "Oxford University Press, 1993, pp. 327–355.")
    (Li "[44] A. Urquhart, " (I "Semantics for relevant logics")
        ", this Journal, vol. 49 (1972), pp. 1059–1073."))
   ))
  )
