#lang racket
(provide thunk:cordis_paper_zh.html)
(require SMathML "cordis_paper_diagrams.rkt")
(define split2 (&split 2))
(define-infix*
  (&vdash $vdash))
(define (Judge Γ t T)
  (&vdash Γ (&: t T)))
(define $unit (: $lp0 $rp0))
(define $effect (Mi "effect"))
(define $coeffect (Mi "coeffect"))
(define $get (Mi "get"))
(define $put (Mi "put"))
(define $op (Mi "op"))
(define $handle (Mi "handle"))
(define $with (Mi "with"))
(define split1 (&split 1))
(define (Ind k . x*)
  (apply : (Mspace #:attr* `((width ,(format "~aem" k)))) x*))
(define (Tab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define (Bold s) (Mi s #:attr* '((mathvariant "bold"))))
(define (Sans s) (Mi s #:attr* '((mathvariant "sans-serif"))))
(define $let (Bold "let"))
(define $inkw (Bold "in"))
(define $match (Bold "match"))
(define (Let x v)
  (split1 $let (&= x v) $inkw))
(define $Maybe (Sans "Maybe"))
(define $Nothing (Sans "Nothing"))
(define $Just (Sans "Just"))
(define $Set (Sans "Set"))
(define (Maybe x) (app $Maybe x))
(define (Just x) (app $Just x))
(define (Typed x T) (@: x T))
(define $ast (Mo "*"))
(define $diamond (Mo "&diamond;"))
(define-infix*
  (&diamond $diamond))
(define (∂ x) (: $part x))
(define ∂Γ (∂ Γ))
(define ∂²Γ (: (^ $part $2) Γ))
(define Γ->Γ (&-> Γ Γ))
(define TwoΓ (&c* (par0 Γ->Γ) (par0 Γ->Γ)))
(define $id (Mi "id"))
(define (Id X) (_ $id X))
(define $pr (Mi "pr"))
(define $pr_1 (_ $pr $1))
(define $pr_2 (_ $pr $2))
(define $track (Mi "track"))
(define $track_Γ (_ $track Γ))
(define $recover (Mi "recover"))
(define $recover_Γ (_ $recover Γ))
(define $effect_Γ (_ $effect Γ))
(define $effect^iter_Γ (_^ $effect Γ (Mi "iter")))
(define $𝔗_Γ (_ $T:fraktur Γ))
(define $𝔈_Γ (_ $E:fraktur Γ))
(define $𝔈_∂Γ (_ $E:fraktur ∂Γ))
(define $𝔈*_Γ (_^ $E:fraktur Γ $ast))
(define $𝔈*_∂Γ (_^ $E:fraktur ∂Γ $ast))
(define $𝔍_Γ (_ $I:fraktur Γ))
(define $𝔍*_Γ (_^ $I:fraktur Γ $ast))
(define (TrackΓ f g) (appl $track_Γ f g))
(define (Recover x) (app $recover_Γ x))
(define (Effect e) (app $effect_Γ e))
(define $eta_Γ (_ $eta Γ))
(define $p-> (Mo "&rharu;"))
(define $zigrarr (Mo "&zigrarr;"))
(define $\\ (Mo "&setminus;"))
(define $models (Mo "&models;"))
(define $!models (Mo "&nvDash;"))
(define $simeq (Mo "&simeq;"))
(define $approx (Mo "&approx;"))
(define-infix*
  (&p-> $p->)
  (&zigrarr $zigrarr)
  (&\\ $\\)
  (&models $models)
  (&!models $!models)
  (&simeq $simeq)
  (&approx $approx))
(define-@lized-op*
  (@diamond &diamond)
  (@p-> &p->)
  (@cup &cup)
  (@in &in)
  (@models &models))
(define $epsiv (Mi "&epsiv;"))
(define $Type (Mi "Type"))
(define $dom (Mi "dom"))
(define (Dom x) (app $dom x))
(define $set (Mi "set"))
(define $isolate (Mi "isolate"))
(define $intercept (Mi "intercept"))
(define $notify (Mi "notify"))
(define (Upd s k v) (: s (bra0 (&\|-> k v))))
(define (Lam x t) (: $lambda x $. t))
(define (V_ k) (_ $V:script k))
(define (M_ k) (_ $M:script k))
(define (A_ k) (_ $A:script k))
(define (⊕_ k) (_ $oplus k))
(define (&⊕_ k . x*) (apply (make-infix (⊕_ k) '&⊕_) x*))
(define (Cases . row*)
  (: $lc
     (apply Tab "left left" row*)))
(define (If . x*) (apply : (Mtext "若&nbsp;") x*))
(define Σ^iso (^ Σ (Mi "iso")))
(define Σ^inter (^ Σ (Mi "inter")))
(define $𝔇^inter (^ $D:fraktur (Mi "inter")))
(define $𝔇_Σ (_ $D:fraktur Σ))
(define $𝔈*_Σ (_^ $E:fraktur Σ $ast))
(define $effect_Σ (_ $effect Σ))
(define Γ_∞ (_ Γ $inf))
(define (Lift a) (^ a Σ))
(define $𝔍^A_Σ (_^ $I:fraktur Σ $A:script))
(define (For . x*) (apply : (Mtext "对于&nbsp;") x*))
(define $quad (Mspace #:attr* '((width "1em"))))
(define (Sim S . x*) (apply (make-infix (_ $simeq S) 'Sim) x*))
(define (Approx A . x*) (apply (make-infix (_ $approx A) 'Approx) x*))
(define (Quotient X S) (&/ X (_ $simeq S)))
(define (E^ S) (_^ $E:fraktur Γ S))
(define (I^ S) (_^ $I:fraktur Γ S))
(define $reach (Mi "reach"))
(define (Reach i) (app $reach i))
(define $len (Mi "len"))
(define (𝔐 i) (app $M:fraktur i))
(define $pr_23 (_ $pr (&cm $2 $3)))
(define (∀ x . P*) (apply : $forall x $. P*))
(define (∃ x . P*) (apply : $exists x $. P*))
(define (Set-of x . p*) (cur0 (: x $\| (apply : p*))))
(define $root (Sans "root"))
(define $Inactive (Sans "Inactive"))
(define $Reloading (Sans "Reloading"))
(define $Active (Sans "Active"))
(define $Unloading (Sans "Unloading"))
(define (Reloading i g w) (appl $Reloading i g w))
(define (Active g w) (appl $Active g w))
(define (Unloading g w) (appl $Unloading g w))
(define (Fib . x*) (ang0 (apply &cm x*)))
(define $𝔇_Γ (_ $D:fraktur Γ))
(define $𝔓_Γ (_ $P:fraktur Γ))
(define $ℭ_Γ (_ $C:fraktur Γ))
(define $𝔉_Γ (_ $F:fraktur Γ))
(define $F_γ (_ $F $gamma))
(define $Θ_Γ (_ Θ Γ))
(define (_n x) (_ x $n))
(define (_m x) (_ x $m))
(define (Named f n x) (app (_ f n) x))
(define $installed (Mi "installed"))
(define $provider (Mi "provider"))
(define $target (Mi "target"))
(define $quiet (Mi "quiet"))
(define $relied (Mi "relied"))
(define (Restr x S) (_ (: x $\|) S))
(define (Rule name . j*)
  (: (keyword-apply &rule '(#:space) '(3) j*) $quad (Mtext name)))
(define (Rules . r*)
  (MB (apply Tab #:attr* '((rowspacing "1.2em")) "center" (map list r*))))
(define (FigCaption . x*)
  (keyword-apply P '(#:attr*) '(((style "text-align: center"))) x*))
(define (:state x y name)
  (G `(rect ((x ,(n2s (- x 55))) (y ,(n2s (- y 19))) (width "110") (height "38")
             (rx "8") (fill "#eeeeee") (stroke "#888888")))
     (:math x y #:w 110 #:h 38 name)))
(define (:label x y name)
  `(text ((x ,(n2s x)) (y ,(n2s y)) (text-anchor "middle") (dominant-baseline "central")
          (stroke "none") (font-size "14"))
         ,name))
(define (Row . x*) (apply Tr (map Td x*)))
(define (HRow . x*) (apply Tr (map Th x*)))
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define (^t x) (^ x $t))
(define (^t+1 x) (^ x (&+ $t $1)))
(define (_n^t x) (_^ x $n $t))
(define $step (Mi "step"))
(define $edit (Mi "edit"))
(define (RuleAt name n) (app (Mi name) n))
(define d∪p_n (&cup $d_n $p_n))
(define $𝔍^A_Γ (_^ $I:fraktur Γ $A:script))
(define $prec (Mo "&prec;"))
(define $simeq_K (_ $simeq $K))
(define-infix*
  (&prec $prec)
  (&simeq_K $simeq_K))
(define (CO a b) (: $lb0 (&cm a b) $rp0))
(define $lhd (Mo "&vltri;"))
(define-infix*
  (&lhd $lhd))
(define $omega^* (^ $omega $ast))
(define $m_j+1 (_ $m (&+ $j $1)))
(define (Sn x) (app $S x))
(define (Vn x) (app $V x))
(define (Bn x) (app $B x))
(define (γ′^ x) (^ $gamma (: $prime x)))
(define (^T x) (^ x $T))
(define $Either (Sans "Either"))
(define $Right (Sans "Right"))
(define Kw B)
(define $own (Mi "own"))
(define-infix*
  (&R (Mo "R" #:attr* '((mathvariant "italic")))))
(define (Cites . x*)
  `(span ()
         "["
         ,@(map (lambda (x)
                  (if (regexp-match? #rx"^[0-9]+$" x)
                      `(a ((href ,(string-append "#ref-" x))) ,x)
                      x))
                x*)
         "]"))
(define (Bib n . x*)
  (Tr #:attr* `((id ,(format "ref-~a" n)))
      (Td #:attr* '((style "vertical-align: top; padding-right: 1em; white-space: nowrap"))
          (format "[~a]" n))
      (apply Td x*)))
(define (Url u) `(a ((href ,u)) ,u))
(define (Cmt . x*)
  (keyword-apply Span '(#:attr*) '(((style "color: var(--code-dim)"))) "&#9655; " x*))
(define (Algorithm n title . row*)
  (keyword-apply
   Table
   '(#:attr*)
   `(((id ,(format "alg-~a" n))
      (style ,(string-append "margin: 1em auto; width: 100%; border-collapse: collapse; "
                             "border-top: 1.5px solid; border-bottom: 1.5px solid"))))
   (Tr (Th #:attr* '((colspan "2")
                     (style "text-align: left; font-weight: normal; border-bottom: 1px solid"))
           (B (format "算法~a" n)) " " title))
   row*))
(define (guides k)
  (if (= k 0)
      "padding: 0 0 0 0.3em"
      (format (string-append
               "padding: 0 0 0 ~aem; background: repeating-linear-gradient(to right, "
               "transparent 0 0.6em, #bbb 0.6em calc(0.6em + 1px), "
               "transparent calc(0.6em + 1px) 1.5em) no-repeat 0.3em 0 / ~aem 100%")
              (+ 0.3 (* 1.5 k)) (* 1.5 k))))
(define (Ln n k . x*)
  (Tr (Td #:attr* '((style "width: 2em; text-align: right; padding: 0 0.6em 0 0; font-size: 0.8em"))
          (number->string n))
      (keyword-apply Td '(#:attr*) `(((style ,(guides k)))) x*)))
(define (AlgRef n)
  `(a ((href ,(format "#alg-~a" n))) ,(format "算法~a" n)))
(define (RTable . row*)
  (keyword-apply
   Table
   '(#:attr*)
   `(((style ,(string-append "margin: 1em auto; border-collapse: collapse; "
                             "border-top: 1.5px solid; border-bottom: 1.5px solid"))))
   row*))
(define (R2 #:top? [top? #f] a b)
  (Tr #:attr* (if top? '((style "border-top: 1px solid")) '())
      (Td #:attr* '((style "padding-right: 2em; vertical-align: top")) a)
      (Td b)))
(define (^u x) (^ x $u))
(define (_n^u x) (_^ x $n $u))
(define (_m^t x) (_^ x $m $t))
(define Ψ-chain (@compose (^ Ψ $t_l) $..c (^ Ψ $t_1)))
(define $Ψ^t (^t Ψ))
(define lifecycle.svg
  (diagram
   680 260
   `(circle ((cx "17") (cy "172") (r "13") (fill "#dddddd") (stroke "#888888")))
   (:state 220 172 $Inactive) (:state 418 110 $Reloading)
   (:state 617 172 $Active) (:state 418 233 $Unloading)
   (:edge (pt 17 172) (pt 220 172) #:start-gap 14 #:end-gap 57 #:shift -5)
   (:edge (pt 220 172) (pt 17 172) #:start-gap 57 #:end-gap 14 #:shift -5)
   (:label 97 148 "O-Insert") (:label 97 197 "O-Remove")
   (:path (pt 220 152) (pt 220 110) (pt 360 110)) (:label 293 88 "L-Begin")
   (:path (pt 473 110) (pt 617 110) (pt 617 150)) (:label 545 88 "L-Finish")
   (:edge (pt 418 129) (pt 418 214) #:gap 2) (:label 458 172 "L-Divert")
   (:path (pt 617 191) (pt 617 233) (pt 476 233)) (:label 545 213 "L-Leave")
   (:path (pt 363 233) (pt 220 233) (pt 220 194)) (:label 293 213 "L-Unload")
   `(path ((d "M 405 91 C 375 30, 461 30, 431 89") (fill "none")
           (marker-end "url(#arrow-head)")))
   (:label 418 18 "L-Iter")))
;diagrams
(define track-square.svg
  (diagram
   240 170
   (:math 60 30 Γ) (:math 180 30 Γ)
   (:math 60 135 ∂Γ) (:math 180 135 ∂Γ)
   (:edge (pt 60 30) (pt 180 30)) (:math 120 14 $f)
   (:edge (pt 60 135) (pt 180 135)) (:math 120 155 $f^)
   (:edge (pt 60 135) (pt 60 30) #:gap 16) (:math 35 82 $pr_1)
   (:edge (pt 180 135) (pt 180 30) #:gap 16) (:math 205 82 $pr_1)
   (:2cell (pt 120 45) (pt 120 120)) (:math 148 82 #:w 50 $track)))
(define recover-chain.svg
  (diagram
   420 215
   (:math 40 30 Γ) (:math 150 30 Γ) (:math 260 30 Γ) (:math 370 30 Γ)
   (:math 40 130 ∂Γ) (:math 150 130 ∂Γ) (:math 260 130 ∂Γ) (:math 370 130 ∂Γ)
   (:edge (pt 40 30) (pt 150 30)) (:math 95 12 $f_1)
   (:edge (pt 150 30) (pt 260 30) #:dash? #t)
   (:edge (pt 260 30) (pt 370 30)) (:math 315 12 $f_n)
   (:edge (pt 40 130) (pt 150 130)) (:math 95 150 (_prime $f $1))
   (:edge (pt 150 130) (pt 260 130) #:dash? #t)
   (:edge (pt 260 130) (pt 370 130)) (:math 315 150 (_prime $f $n))
   (:2cell (pt 95 42) (pt 95 115)) (:math 123 80 #:w 50 $track)
   (:2cell (pt 205 42) (pt 205 115)) (:math 233 80 #:w 50 $track)
   (:2cell (pt 315 42) (pt 315 115)) (:math 343 80 #:w 50 $track)
   (:path (pt 370 147) (pt 370 180) (pt 40 180) (pt 40 150))
   (:math 205 197 #:w 80 $recover)))
(define witness-triangle.svg
  (diagram
   300 170
   (:math 50 30 Γ) (:math 250 30 Γ) (:math 150 145 ∂Γ)
   (:edge (pt 50 30) (pt 250 30) #:shift -3) (:math 150 12 $f)
   (:edge (pt 250 30) (pt 50 30) #:shift -3) (:math 150 48 $g)
   (:edge (pt 50 30) (pt 150 145)) (:math 82 100 $e)
   (:edge (pt 150 145) (pt 250 30)) (:math 228 100 $pr_1)
   (:2cell (pt 150 128) (pt 150 60)) (:math 170 95 #:w 30 $pr_2)))
(define two-level.svg
  (diagram
   420 280
   (:math 155 35 #:color dark-red Γ) (:math 370 35 Γ)
   (:math 45 143 #:color dark-red ∂Γ) (:math 262 143 #:color dark-red ∂Γ)
   (:math 155 252 #:color dark-red ∂²Γ)
   (:edge (pt 155 35) (pt 370 35) #:shift -3) (:math 262 17 $f)
   (:edge (pt 370 35) (pt 155 35) #:shift -3) (:math 262 53 $g)
   (:edge (pt 155 35) (pt 262 143) #:color dark-red) (:math 222 72 #:color dark-red $e)
   (:2cell (pt 262 126) (pt 262 64)) (:math 285 100 $pr_2)
   (:edge (pt 262 143) (pt 370 35)) (:math 335 100 $pr_1)
   (:edge (pt 45 143) (pt 262 143) #:shift -3) (:math 200 125 $f^)
   (:edge (pt 262 143) (pt 45 143) #:shift -3) (:math 155 161 $g^)
   (:edge (pt 45 143) (pt 155 252) #:color dark-red) (:math 75 208 #:color dark-red $e^)
   (:2cell (pt 155 235) (pt 155 172)) (:math 178 210 $pr_2)
   (:edge (pt 155 252) (pt 262 143)) (:math 228 212 $pr_1)
   (:2cell (pt 185 70) (pt 95 162) #:color dark-red)
   (:math 112 100 #:color dark-red (Bold "effect"))))
(define (thunk:cordis_paper_zh.html)
  (parameterize ([local-entry? #f])
  (TnTmPrelude
   #:title "一种面向时空可组合性的编程范式"
   #:css "styles.css"
   (H1. "一种面向时空可组合性的编程范式")
   (P "Yifan Shi" (Sup "1,2") ", Wei Zhang" (Sup "1") ", Tianyi Cui" (Sup "2")
      ". 原文标题为" (Q "A Programming Paradigm for Spatiotemporal Composability")
      ", arXiv:2608.25512v1.")
   (P (Sup "1") (B "北京大学") " " (Sup "2") (B "DeepSeek-AI"))
   (H2 "翻译术语对照")
   (CTable
    #:attr* '((border "1"))
    (HRow "英文" "中文")
    (Row "temporal / spatial composability" "时间 / 空间可组合性")
    (Row "dynamic composition" "动态组合")
    (Row "effect / coeffect" "效应 / 余效应")
    (Row "revertible effect" "可撤销效应")
    (Row "reactive coeffect" "响应式余效应")
    (Row "typing context / context type" "类型上下文 / 上下文类型")
    (Row "effect context / coeffect context" "效应上下文 / 余效应上下文")
    (Row "context paradigm" "上下文范式")
    (Row "twisted composition" "扭曲复合")
    (Row "accumulator" "累加器")
    (Row "soundness invariant" "可靠性不变式")
    (Row "effect function / effect iterator" "效应函数 / 效应迭代器")
    (Row "witness" "见证")
    (Row "observational equivalence" "观察等价")
    (Row "coeffect specification" "余效应规约")
    (Row "provision / provider" "提供 / 提供者")
    (Row "isolation / interception" "隔离 / 拦截")
    (Row "isolation realm" "隔离域")
    (Row "support set" "支撑集")
    (Row "component / fiber / registry" "组件 / 纤维 / 注册表")
    (Row "activation / deactivation / retirement" "激活 / 停用 / 退役")
    (Row "orchestration" "编排")
    (Row "quiescence" "静止")
    (Row "confinement" "限域")
    (Row "preservation / progress / confluence" "保持性 / 进展性 / 合流性")
    (Row "vestigial entry" "残留条目")
    (Row "agent harness" "智能体框架")
    (Row "meta-framework" "元框架")
    (Row "component loader" "组件加载器")
    (Row "configuration reconciliation" "配置调和")
    (Row "hot module replacement" "热模块替换"))
   (H2 "摘要")
   (P "现代软件" -- "从插件系统到自演化智能体框架" -- "越来越需要" (Em "动态组合")
      ", 然而其形式基础仍然欠发达. 我们指出这一问题的两个正交维度: " (Em "时间可组合性")
      ", 即在移除一个组件时完全撤销其副作用的能力; 以及" (Em "空间可组合性")
      ", 即声明并响应式地管理组件间依赖的能力. 我们通过把经典的效应和余效应概念提升为运行时机制"
      "来处理这两个维度. 具体而言, 我们形式化了" (Em "可撤销效应")
      ", 其中每个上下文变换都带有一个由运行时持有的逆, 从而在单个组件内部确立时间可组合性. "
      "我们形式化了" (Em "响应式余效应")
      ", 其中每次上下文变化都对照组件的余效应规约进行分类, 以驱动组件的激活与停用, "
      "从而在单个组件内部确立空间可组合性. 接着, 我们把效应上下文和余效应上下文统一为单一的上下文类型, "
      "并让每个效应和余效应都经由它中介, 得到一种我们称为" (Em "上下文范式")
      "的规范; 这种中介诱导出一种观察等价, 在它的意义下, 不同组件的效应交错进行而互不干扰. "
      "把这些机制组合成" (Em "组件")
      "的概念, 我们给出一个动态组合的演算, 其元理论把时空可组合性从单个组件推广到由交错组件构成的整个系统. "
      "我们在" (Em "Cordis")
      "中实现了这些思想, 这是一个时空可组合性的元框架, 它提供一个带有效应追踪和余效应解析的核心库, "
      "以及一个带有配置调和与热模块替换的声明式组件加载器.")
   (H2. "引言" #:id "introduction")
   (P "组合" -- "从较简单的部分组装复杂系统" -- "是软件工程的一项基础原则 " (Cites "1")
      ". 传统上, 组合是" (Em "静态的")
      ": 函数调用, 模块导入和类继承都在编译时解析, 并在整个执行过程中保持不变. "
      "然而, 现代软件越来越需要" (Em "动态") "组合, 即组件在运行时被加载, 卸载和重新配置. "
      "插件架构 " (Cites "2") " 和自演化智能体框架都要求系统能够安全地即时添加和移除功能, "
      "然而当前的实践却诉诸粗粒度的机制 " (Cites "3") ", 它们只能通过重启来重新配置, "
      "丢弃运行时状态. 尽管动态组合的实际重要性日益增长, 与静态组合可用的丰富形式化框架相比, "
      "其理论基础仍然不够成熟.")
   (H3. "可组合性的维度" #:id "dimensions-of-composability")
   (P "为了刻画动态组合的需求, 我们在已被充分研究的组合的代数方面之外, 识别出两个正交的维度:"
      (Ul (Li (B "时间可组合性") "处理" (Em "时间")
              "维度: 移除一个组件时, 该组件对共享环境所做的修改必须被完全且安全地撤回. "
              "这要求追踪组件进行的每一次资源分配, 事件注册和状态变更, "
              "并保证在移除时有序地回收它们.")
          (Li (B "空间可组合性") "处理" (Em "空间")
              "维度: 组件必须能够以结构化且可验证的方式声明, 发现并解析它们彼此之间的依赖. "
              "这要求管理依赖拓扑, 并根据依赖的变化协调组件的生命周期.")))
   (P "在静态的设定下, 时间可组合性归结为词法作用域 (例如"
      "RAII " (Cites "4") ", 括号模式 " (Cites "5") "), 空间可组合性归结为模块导入的解析 "
      (Cites "6") ". 在动态的设定下, 组件在运行时到来和离去, "
      "两个维度都变得困难得多: 时间可组合性必须处理长期存在的, 有状态的, "
      "作用域不受词法限定的效应; 空间可组合性必须处理在执行过程中出现, 消失或改变身份的依赖.")
   (H3. "启发性的例子" #:id "motivating-examples")
   (H4. "插件系统" #:id "plugin-systems")
   (P "插件系统是动态组合的一个典型实例. 我们以Visual Studio "
      "Code (VSCode) 这一使用最广泛的可扩展IDE之一作为代表性的例子.")
   (P (B "时间方面的局限.") " VSCode在一个称为扩展宿主的共享进程中运行所有扩展. "
      "尽管扩展可以被动态安装, 这个宿主却没有提供在运行时卸载单个扩展代码的机制. "
      "一旦某个扩展的" (Code "activate") "函数执行过, 禁用或卸载它就需要重启整个宿主, "
      "影响所有已加载的扩展. 主题, 快捷键绑定和代码片段这类纯声明式的扩展不包含代码, "
      "可以自由移除. 然而, 在安装量排名前100的扩展中, 有87个包含"
      "可执行代码" (Sup "1") ", 因此在移除时需要这样的重启. "
      "尽管VSCode提供了" (Code "deactivate") "钩子, 它只是在宿主进程终止时作为一个优雅"
      "关闭的回调, 因此并不能实现在线移除. 此外, 这个钩子把效应的释放与效应的创建 (在"
      (Code "activate") "中) 分离开来, 违背了关注点的局部性, 使得完整的清理难以验证.")
   (P (B "空间方面的局限.") " VSCode确实提供了" (Code "extensionDependencies")
      "来声明扩展之间的依赖, 但它很少被使用: 在安装量排名前100的扩展中, 只有7个对非内置扩展声明了"
      (Code "extensionDependencies") "." (Sup "1") " 这种稀少反映了扩展API的形态, "
      "它暴露的是固定的, 表层的扩展点, 例如命令, 视图和语言功能. "
      "扩展通过这些扩展点为宿主提供功能, 而不是彼此依赖, 所以扩展间的依赖很少出现. "
      "此外, VSCode的扩展间交互机制不提供任何结构化的契约: 它通过"
      (Code "vscode.extensions.getExtension(...).exports") "把一个扩展的功能暴露给其他扩展, "
      "但返回的值是无类型的 (默认为" (Code "any") "), 所以依赖方无法依靠一个经过检查的接口. "
      "简言之, VSCode把扩展引向宿主提供的一组固定扩展点, "
      "而没有为它们彼此依赖提供安全的, 结构化的方式.")
   (P "这两个局限并非VSCode所独有; 它们普遍地在各种插件系统中反复出现 "
      (Cites "2" ", " "7") ", 区别只在于程度.")
   (P (Small (Sup "1") "数据于2026年6月9日从Visual Studio Code Marketplace获取."))
   (H4. "自演化智能体框架" #:id "self-evolving-agent-harnesses")
   (P "现代AI智能体依赖于运行时的智能体框架 " (Cites "8" "&ndash;" "10") ". 这些系统可能组合"
      "多样的工具套件 " (Cites "11") " 和执行环境, 管控权限与沙箱化, 维护会话状态与持久化, "
      "提供上下文管理与记忆系统 " (Cites "12") ", 编排子智能体与多智能体工作流 " (Cites "13")
      ", 并向用户和自动化流程暴露接口. 未来的框架可能会在持续服务请求的同时, "
      "生成并部署对其自身组件的修改. 由模型合成的可复用工具是组件级自我修改的一个范围更窄的前身 "
      (Cites "14") ". 每一个这样的修改本身都是动态组合的一个实例.")
   (P "由于这些修改持续发生, 且只有有限的人类监督甚至没有, 动态可组合性就变得不可或缺. "
      "没有时间可组合性, 每次自我修改都迫使一次完整的重启, 丢弃所有进程局部累积的状态; "
      "在这样的频率下, 累计的不可用时间变得相当可观, 进行中的任务被反复打断; "
      "更糟的是, 一次有缺陷的自我修改可能使恢复所需的那个进程本身失效. "
      "没有空间可组合性, 每个模块都必须自己检测并适应它所依赖的模块在出现, "
      "消失或改变身份时的变化, 而且只能通过临时性的手段做到这一点; 更糟的是, "
      "一种幼稚的代码替换策略可能悄无声息地破坏依赖方, 或引入只在重新加载时才暴露的循环依赖.")
   (H4. "粗粒度的权宜之计" #:id "the-coarse-grained-workaround")
   (P "动态可组合性较少受到形式化关注的一个原因是, "
      "操作系统和容器编排者已经提供了一种粗粒度的替代品. 操作系统在进程的粒度上提供时间可组合性; "
      "容器编排者 " (Cites "3") " 在服务的粒度上提供空间可组合性. "
      "在实践中, 大多数软件通过诉诸这些粗粒度的机制来容忍细粒度可组合性的缺失: "
      "行为异常的模块通过重启进程来处理, 服务依赖则由容器编排者管理.")
   (P "然而, 这一权宜之计带来了可观的代价. 在时间上, 每次重启都会丢弃所有进程局部累积的状态 "
      "(例如缓存, 连接, 部分完成的计算), 而重建它们需要数秒到数分钟 " (Cites "15")
      "; 在此期间维持可用性需要冗余副本, 为弥补无法恢复单个组件而付出资源开销. "
      "在空间上, 容器级的编排无法表达共享同一地址空间的组件之间的依赖, "
      "并且为本可以是局部函数调用的交互引入了网络开销. 两种机制都在进程和容器的边界上运作, "
      "而现代系统越来越多地在更细的层次上组合. 这种粒度上的错配要求一种组合式的抽象, "
      "在与组件本身相同的层次上管理效应和依赖.")
   (H3. "贡献" #:id "contributions")
   (P "动态可组合性的两个维度分别关乎计算如何" (Em "修改") "以及如何" (Em "依赖")
      "它们的环境. 这两个方向正是" (Em "效应系统") " " (Cites "16" ", " "17") " 和"
      (Em "余效应系统") " " (Cites "18" ", " "19")
      " 所形式化的: 效应为推理环境的修改提供了形式化的词汇, 余效应则为推理环境的需求提供了形式化的词汇. "
      "然而, 现有的表述把推理限制在对词法固定的作用域的编译时分析上, "
      "无法推广到组件在运行时到来和离去的动态场景. "
      "通过把效应提升为一种可撤销的运行时模型, 把余效应提升为一种响应式的依赖解析机制, "
      "我们得到了动态可组合性的一个统一的形式化基础, 它与语言无关, "
      "适用于任何需要动态组合的软件架构. 我们做出了以下贡献:"
      (Ol (Li "我们形式化了" (B "可撤销效应") " (" (Ref "revertible-effects") "): 每个上下文"
              "变换都带有一个由运行时持有的显式的逆, 并且追踪和恢复都保持复合, "
              "因此上下文在组件移除时得以恢复. 这确立了局部时间可组合性.")
          (Li "我们形式化了" (B "响应式余效应") " (" (Ref "reactive-coeffects") "): 组件把它所需的"
              "余效应声明为一个规约, 上下文的每次变化都对照该规约被分类为激活的, 停用的或中性的, "
              "从而驱动组件的激活和停用. 这确立了局部空间可组合性.")
          (Li "我们引入了" (B "上下文范式") " (" (Ref "the-context-paradigm") "): 效应上下文"
              "和余效应上下文被统一为单一的上下文类型, 每个效应和余效应都经由它中介, "
              "而这种中介诱导出一个观察等价, 在其意义下不同组件的效应获得独立性.")
          (Li "我们发展了一个动态组合的演算 (" (Ref "a-calculus-of-dynamic-composition") "), 它把"
              "这两种机制结合成" (B "组件") "这一概念, 并给出它们的操作语义. "
              "元理论进而把时空可组合性从单个组件推广到由交错的组件构成的整个系统.")
          (Li "我们在" (B "Cordis") " (" (Ref "implementation-and-case-study") ") 中实现了这些想法, "
              "它是一个时空可组合性的元框架, 提供了一个以效应追踪和余效应解析实现形式化模型的核心库, "
              "以及一个带有配置调和与热模块替换的声明式组件加载器.")))
   (H2. "预备知识" #:id "preliminaries")
   (P "本章简要概述效应系统与余效应系统" -- "我们工作所依托的两大理论支柱. "
      "我们假定读者熟悉基本的类型论和范畴论; 这里的目的是确定记号, 并引入"
      (Ref "revertible-effects-and-reactive-coeffects") "将要实现为运行时机制的关键抽象.")
   (H3. "效应" #:id "effects")
   (P "在简单类型lambda演算 (STLC) " (Cites "20" ", " "21") " 中, 类型判断"
      (Judge Γ $t $T) "表示项" $t "在上下文" Γ "下具有类型" $T ". "
      (Em "效应系统") "细化类型以描述一个计算可能产生哪些副作用, 得到如下形式的判断"
      (MBL "(1)" (Judge Γ $t (_ $T $effect))))
   (P "这里, 结果类型被标注了效应代数中的一个元素, 它描述计算可能产生哪些副作用, "
      "从而使得对有状态计算的组合式推理成为可能. 这种方法起源于Lucassen和Gifford "
      (Cites "22") ", 他们引入了一个区分类型, 效应和区域的带种类的类型系统, "
      "用来发现并行程序中的调度约束.")
   (P (B "单子的效应.") " Moggi " (Cites "16") " 首先通过单子在范畴论上对计算效应建模; Wadler "
      (Cites "23") " 在Haskell中推广了这一方法. 范畴" $C:script "上的单子"
      (tu0 $T $eta $mu) "把一个有效应的计算封装为类型为" (app $T $A) "的值, 其中"
      (&: $eta (&-> $A (app $T $A))) "提升纯值, "
      (&: $mu (&-> (app $T (app $T $A)) (app $T $A)))
      "串联嵌套的计算. 经典的实例包括Maybe单子 (用于部分性), "
      "State单子 (用于可变状态) 和IO单子 (用于外部交互).")
   (P (B "代数效应.") " Plotkin和Power " (Cites "17" ", " "24") " 证明了代数运算决定单子, "
      "建立了一个使效应接口与其实现解耦的框架. 效应签名" Σ "声明一集运算 "
      "(例如用于状态的" (&: $get (&-> $unit $S)) ", " (&: $put (&-> $S $unit))
      "); 程序可以自由地调用运算, 而不必承诺某种特定的解释. Plotkin和Pretnar "
      (Cites "25") " 随后引入了" (Em "效应处理器")
      ", 它通过提供延续语义来解释运算:"
      (MBL "(2)" (split2 $handle $e $with (cur0 (&\|-> (appl $op $v $kappa) $..h)))))
   (P "处理器接收运算参数" $v "和定界延续"
      $kappa ", 它可以调用这个延续零次, 一次或多次, 从而在一个统一的框架内实现异常, "
      "协程和非确定性 " (Cites "26") ". Koka " (Cites "27" ", " "28") ", Eff " (Cites "29")
      " 和OCaml 5 " (Cites "30") " 等语言以各不相同的设计权衡采纳了代数效应.")
   (H3. "余效应" #:id "coeffects")
   (P "与效应对偶, " (Em "余效应系统") " " (Cites "18" ", " "31") " 充实的是上下文而非类型, "
      "得到如下形式的判断"
      (MBL "(3)" (Judge (_ Γ $coeffect) $t $T)))
   (P "这里, 上下文被标注了余效应代数中的一个元素, 它描述计算对其环境有什么要求, "
      "例如要访问的资源, 要持有的权限, 或要依赖的服务. "
      "效应刻画程序对世界的影响, 而余效应刻画世界对程序的约束.")
   (P (B "余单子的余效应.") " 用余单子来组织依赖上下文的计算这一想法首先由Uustalu和Vene "
      (Cites "32") " 发展, 他们提出对称(半)幺半余单子作为Moggi的单子的效应框架的对偶, "
      "刻画了数据流和属性求值这样的概念. Petricek等人 " (Cites "18") " "
      "在这一基础上提出把余效应作为对上下文依赖性的统一的静态分析. 余单子"
      (tu0 $D $epsilon $delta) "刻画依赖上下文的计算: "
      (&: $epsilon (&-> (app $D $A) $A)) "从上下文中提取当前值, "
      (&: $delta (&-> (app $D $A) (app $D (app $D $A))))
      "为嵌套的访问复制上下文. Environment余单子"
      (&= (app $D $X) (&c* $E $X)) "刻画对一个固定环境" $E
      "的依赖; Stream余单子" (&= (app $D $X) (&-> $NN $X))
      "刻画对时间性数据的依赖.")
   (P (B "分级余效应.") " 为了更细粒度的追踪, " (Em "分级")
      "余效应系统使用一个预序半环" (&= $S:script (tu0 $S $<= $+ $c* $0 $1))
      "作为余效应代数 " (Cites "33") ", 这一做法后来被Gaboardi等人 " (Cites "19")
      " 与分级效应统一起来. " $S "的元素标注每个变量绑定, 以量化它的使用情况: "
      $0 "表示未使用, " $1 "表示线性使用, " $n "表示有界使用, " $inf
      "表示无限制使用. 半环运算以顺序"
      (par0 $c*) "和并行" (par0 $+) "的方式复合余效应, 从而在一个统一的代数框架 "
      (Cites "37") " 内实现精确的资源追踪, 敏感性分析 " (Cites "34") " 和信息流控制 "
      (Cites "35" ", " "36") ".")
   (H3. "与动态可组合性的关系" #:id "relationship-to-dynamic-composability")
   (P "效应系统和余效应系统沿两个互补的方向组织对计算的推理: 效应描述计算如何"
      (Em "修改") "它的环境, 而余效应描述计算如何" (Em "依赖")
      "它的环境. 这两个方向对应于" (Ref "introduction") "中识别出的动态可组合性的两个维度:"
      (Ul (Li (B "时间可组合性") "要求组件对共享环境的修改在卸载时是可撤销的. "
              "相关的效应是那些有状态的效应, 它们持久地变换该环境; "
              "撤销这样的变换要求它容许一个逆.")
          (Li (B "空间可组合性") "要求组件间的依赖被声明并以响应式的方式管理. "
              "这样的依赖正是余效应所刻画的东西, 而管理它们就相当于把每个依赖与环境所提供的东西进行解析.")))
   (P "然而, 经典的效应系统和余效应系统是静态的工具: 效应在词法固定的作用域内被追踪, "
      "并由编译时的处理器消解; 余效应标注则对照执行前就已确定的上下文进行验证. "
      "相比之下, 动态组合要求这些保证对于在运行时到来和离去的组件, "
      "对照持续演化的上下文也能成立. 没有任何固定的词法作用域能够界定一个在部署后才加载的插件; "
      "没有任何编译时的上下文能够预见从运行时配置中涌现的依赖.")
   (P "这促使我们转换视角: 我们不是用更多的标注来扩展静态类型系统, "
      "而是把效应和余效应的概念结构具体化, 使运行时可以直接对它们进行操作, "
      "从而动态地确立这些系统静态地提供的保证.")
   (H2. "可撤销效应与响应式余效应"
        #:id "revertible-effects-and-reactive-coeffects")
   (P "本章把" (Ref "preliminaries") "引入的效应与余效应概念提升为运行时机制, "
      "构建一套动态组合的理论. 核心思想是把承载效应与余效应的" (Em "类型上下文")
      "变为" (Em "上下文类型")
      ", 即把上下文具体化为一等实体的, 可在运行时操作的类型. "
      (Ref "revertible-effects") "把效应建模为一个上下文变换, 并配上一个由运行时持有的"
      "逆, 从而建立局限于单个组件的时间可组合性; " (Ref "reactive-coeffects") "把余效应建模为"
      "一个声明的依赖, 每次上下文变化都要相对于它加以分类, 从而建立相应的空间可组合性. "
      "每种局部保证都止步于其他组件介入之处. 为了得到两者的全局形式, "
      (Ref "the-context-paradigm") "把两种上下文统一为一个, 并引入" (Em "上下文范式")
      ": 每个效应与余效应都经由统一上下文中介, 而这种中介导出观察等价, "
      "此后的每个等式都在它的意义下理解. 接着, " (Ref "attaining-independence")
      "建立效应独立性与余效应交换性, 在此之下, 不同组件的效应可以交错执行而互不干扰.")
   (H3. "可撤销效应" #:id "revertible-effects")
   (P (Em "时间可组合性") "是指能够在运行时加载和卸载组件, 并且在卸载时, "
      "共享环境被恢复到组合之前的状态. 这要求组件对环境所做的每一处修改都既可追踪又"
      "可恢复. 因此, 我们把效应建模为类型为" (&-> Γ (&c* Γ (par0 Γ->Γ))) "的函数: "
      "它作用于当前上下文, 产生修改后的上下文以及一个显式的逆. 提供这个逆使得效应能够"
      "被撤销, 而把它交还给运行时则使得效应可追踪. 我们称这样的效应是" (Em "可撤销的")
      ": 通过在执行过程中复合这些逆, 局部时间可组合性成为一种结构性的保证.")
   (H4. "效应上下文" #:id "effect-context")
   (P "给定任意非纯函数" (&: $f (&zigrarr $X $Y)) ", 我们把它变换为纯的形式"
      (&: $f (&-> (&c* Γ $X) (&c* Γ $Y))) ", 其中" Γ "是上下文类型. 在这一纯形式上, "
      "所有可能的副作用都可以表示为" Γ
      "上的变换: 对任意固定的输入" (&: $x $X) ", 诱导的映射"
      (&: (&\|-> $gamma (app $pr_1 (appl $f $gamma $x))) Γ->Γ)
      "刻画了" $f "的副作用, 而与返回值无关. 因此, "
      Γ "上的效应处于变换幺半群" Γ->Γ "中, 其运算为复合"
      $compose ", 每条幺半群公理都可以直接读作效应的一条性质:"
      (Ul (Li (Em "封闭性") ": 两个效应的顺序复合仍是一个效应;")
          (Li (Em "结合性") ": 复合效应与其加括号的方式无关;")
          (Li (Em "单位元") ": " (Id Γ) ", 即" Γ
              "上的恒等函数, 充当复合的单位元.")))
   (P "为了建模可以被撤销的效应, 我们把每个变换" $f
      "与另一个撤销" $f "的变换" $g "配对, 并称" $g "为" $f "的一个"
      (Em "左逆") ", 全文简称为" (Em "逆")
      ". 撤销是单侧的: 对逆的要求是"
      (&compose $g $f) ", 而从来不是" (&compose $f $g) ". 变换的序对带有"
      "自己的乘法:")
   ((Definition #:id "def-1")
    "定义上下文变换序对的" (Em "扭曲复合") "为"
    (MBL "(4)" (&:= (&compose (tu0 $f_1 $g_1) (tu0 $f_2 $g_2))
                    (tu0 (&compose $f_1 $f_2) (&compose $g_2 $g_1)))))
   (P "与" $compose "本身一样, 左操作数在右操作数之后作用, 而逆以相反的顺序"
      "累积. 它使" (&c* (par0 Γ->Γ) (par0 Γ->Γ))
      "成为一个以" (tu0 (Id Γ) (Id Γ)) "为单位元的幺半群, 即变换幺半群与其反幺半群的"
      "积, 我们称之为" Γ "上的扭曲复合幺半群"
      $𝔗_Γ ".")
   (P "为了在上下文自身之中追踪效应, 我们引入如下定义:")
   ((Definition #:id "def-2")
    "给定上下文" Γ ", 定义它的" (Em "效应上下文") "为:"
    (MBL "(5)" (&:= ∂Γ (&c* Γ (par0 Γ->Γ))))
    "它可以理解为一个序对" (tu0 $gamma $phi) ", 其中:"
    (Ul (Li (&: $gamma Γ) "是当前的上下文状态;")
        (Li (&: $phi Γ->Γ) "是" (Em "累加器") ", 即迄今已执行的效应的逆的复合, "
            "也是把上下文恢复到其初始状态的函数."))
    "特别地, 初始效应上下文可以表示为"
    (tu0 $gamma_0 (Id Γ)) ".")
   (P "我们还把"
      (&= (: $part (par0 ∂Γ)) (&c* ∂Γ (@-> ∂Γ ∂Γ))) "记作" ∂²Γ "; 如此迭代" $part
      "便得到塔" (&cm Γ ∂Γ ∂²Γ $..c) ".")
   (P "由于有累加器" $phi ", 在" ∂Γ
      "上执行的所有效应都可以被追踪, 上下文也可以被恢复. 下面我们给出追踪与恢复的"
      "具体构造.")
   ((Definition #:id "def-3")
    "在上下文函数的序对上定义变换" $track_Γ ":"
    (MBL "(6)" (Tab "left center center center center center center"
                    (list $track_Γ $: TwoΓ $-> ∂Γ $-> ∂Γ)
                    (list $track_Γ $= (tu0 $f $g) $\|-> (tu0 $gamma $phi) $\|->
                          (tu0 (app $f $gamma) (&compose $phi $g))))))
   (P "这个变换把一个前向函数" $f "连同一个候选"
      "逆" $g "转换为效应上下文" ∂Γ "上的一个变换. 把"
      (TrackΓ $f $g) "作用于状态" (tu0 $gamma $phi) ", 会用" $f "变换" $gamma
      ", 并把逆" $g "复合到" $phi "上, 从而在上下文中追踪" $f
      "的效应.")
   ((Theorem #:id "thm-4")
    "对每个" (&in (tu0 $f $g) TwoΓ) ", 记" (&:= $f^ (TrackΓ $f $g))
    "; 则下图交换, 也就是说,"
    (MBL "(7)" (&= (&compose $pr_1 $f^) (&compose $f $pr_1)))
    track-square.svg)
   ((proof)
    "对所有" (&in (tu0 $gamma $phi) ∂Γ) ":"
    (MB (deriv (appl (@compose $pr_1 (TrackΓ $f $g)) $gamma $phi)
               (appl $pr_1 (app $f $gamma) (&compose $phi $g))
               (app $f $gamma)
               (appl (@compose $f $pr_1) $gamma $phi))))
   (P (Ref "thm-4") "保证追踪不触动前向行为: 在"
      "上下文状态上, " (TrackΓ $f $g) "的作用与" $f "相同, 无论它携带的是哪个候选"
      "逆.")
   ((Theorem #:id "thm-5")
    $track_Γ "是从" $𝔗_Γ "到" (&-> ∂Γ ∂Γ) "的幺半群同态. 也就是说,"
    (Ol (Li (&= (TrackΓ (Id Γ) (Id Γ)) (Id ∂Γ)) ";")
        (Li "对所有" (&in (&cm (tu0 $f_1 $g_1) (tu0 $f_2 $g_2)) $𝔗_Γ) ","
            (MBL "(8)" (&= (app $track_Γ (&compose (tu0 $f_1 $g_1) (tu0 $f_2 $g_2)))
                           (&compose (TrackΓ $f_1 $g_1) (TrackΓ $f_2 $g_2)))))))
   ((proof)
    (Ol (Li "单位元被映到单位元, 因为"
            (&= (appl (TrackΓ (Id Γ) (Id Γ)) $gamma $phi)
                (tu0 $gamma (&compose $phi (Id Γ)))
                (tu0 $gamma $phi))
            ".")
        (Li "对于乘法, 任取" (&in (tu0 $gamma $phi) ∂Γ) ":"
            (MB (deriv (appl (@compose (TrackΓ $f_1 $g_1) (TrackΓ $f_2 $g_2)) $gamma $phi)
                       (appl (TrackΓ $f_1 $g_1) (app $f_2 $gamma) (&compose $phi $g_2))
                       (tu0 (app $f_1 (app $f_2 $gamma)) (&compose $phi $g_2 $g_1))
                       (appl (TrackΓ (&compose $f_1 $f_2) (&compose $g_2 $g_1))
                             $gamma $phi))))))
   (P (Ref "thm-5") "保证每次追踪一个序对与一次性追踪它们的"
      "扭曲复合是一致的, 因此一串被追踪的效应可以当作"
      "单个被追踪的效应来推理.")
   ((Definition #:id "def-6")
    "在" ∂Γ "上定义变换" $recover_Γ ":"
    (MBL "(9)" (Tab "left center center center center"
                    (list $recover_Γ $: ∂Γ $-> ∂Γ)
                    (list $recover_Γ $= (tu0 $gamma $phi) $\|->
                          (tu0 (app $phi $gamma) (Id Γ))))))
   (P "这个变换把恢复函数" $phi "作用于当前状态"
      $gamma ", 并把" $phi "重置为恒等函数. 下图说明了在一串效应"
      (&:= (_prime $f $i) (TrackΓ $f_i $g_i)) ", " (&= $i (&cm $1 $..c $n))
      "作用于" ∂Γ "之后, " $recover "如何把上下文恢复到其初始状态:"
      recover-chain.svg)
   (P "该图表明, 被追踪的效应之后再接" $recover ", 会把"
      "初始效应上下文带回它自身. 事实上, 每个追踪步骤都保持恢复的"
      "结果本身, 无论从哪个状态出发:")
   ((Theorem #:id "thm-7")
    "对每个" (&in (tu0 $gamma $phi) ∂Γ) "以及每个满足"
    (&= (app $g (app $f $gamma)) $gamma) "的序对" (tu0 $f $g) ","
    (MBL "(10)" (&= (Recover (appl (TrackΓ $f $g) $gamma $phi))
                    (appl $recover_Γ $gamma $phi))))
   ((proof)
    (MB (deriv (Recover (appl (TrackΓ $f $g) $gamma $phi))
               (appl $recover_Γ (app $f $gamma) (&compose $phi $g))
               (tu0 (app $phi (app $g (app $f $gamma))) (Id Γ))
               (&= (tu0 (app $phi $gamma) (Id Γ)) (appl $recover_Γ $gamma $phi)))))
   (P (Ref "thm-7") "保证一个其逆能撤销它的被追踪效应不会改变"
      "恢复的结果: 在该步之后恢复所得的, 正是在该步之前恢复本会得到的. "
      "恢复只通过量" (app $phi $gamma)
      "来读取一个状态, 因此这一保证相当于保持" (app $phi $gamma) "; 我们把"
      (&= (app $phi $gamma) $gamma_0) "称为" ∂Γ "中状态的" (Em "可靠性不变式")
      ". 特别地, 从初始效应上下文" (tu0 $gamma_0 (Id Γ))
      "出发, 由其逆能撤销它们的被追踪效应所到达的每个状态都满足该"
      "不变式, 而恢复把每个这样的状态带回" (tu0 $gamma_0 (Id Γ)) ".")
   (P "沿一个序列的保持性只需应用一次" (Ref "thm-5") "即可得到. "
      "设" (&cm (tu0 $f_1 $g_1) $..c (tu0 $f_n $g_n)) "从"
      (tu0 $gamma $phi) "出发依次作用, 并把中间的上下文状态记作" (&= $delta_0 $gamma) "和"
      (&= $delta_i (app $f_i (_ $delta (&- $i $1)))) ". "
      "由" (Ref "thm-5") ", 复合"
      (&compose (TrackΓ $f_n $g_n) $..c (TrackΓ $f_1 $g_1)) "是单个追踪步骤, 即扭曲复合"
      (tu0 (&compose $f_n $..c $f_1) (&compose $g_1 $..c $g_n))
      "的" $track_Γ ". 若每个逆都撤销它自己的那一步, 即"
      (&= (app $g_i $delta_i) (_ $delta (&- $i $1)))
      ", 则复合的逆把" $delta_n "带回起点: "
      (&= (app (@compose $g_1 $..c $g_n) $delta_n) $delta_0 $gamma)
      ". 因此扭曲复合在" $gamma "处满足" (Ref "thm-7") "的假设, "
      "应用一次该定理便得到"
      (MBL "(11)" (&= (Recover (appl (@compose (TrackΓ $f_n $g_n) $..c (TrackΓ $f_1 $g_1))
                                     $gamma $phi))
                      (appl $recover_Γ $gamma $phi))))
   (P "满足" (&= (&compose $g $f) (Id Γ)) "的序对在每个状态都满足该假设.")
   (H4. "效应函数" #:id "effect-functions")
   (P "上一小节的" $track "/" $recover "模型有两个局限:"
      (Ol (Li (TrackΓ $f $g) "在看到任何上下文状态之前就固定了" $g ", 因此一个统一的"
              $g "必须在效应所作用的每个状态都满足" (Ref "thm-7") "的假设. "
              "撤销所需的要少一些: 只需要对" $f
              "所作用的那一个状态有一个逆, 而这个逆可以随状态而不同. 逐状态的逆无法"
              "在看到状态之前就固定在参数位置上; 它必须在作用之处被"
              "返回.")
          (Li $recover_Γ "是全有或全无的: 它无法在保留其他效应的同时"
              "选择性地撤销某一个效应.")))
   (P "为了解决这两个问题, 我们分别在输入侧和输出侧"
      "增强这一模型:"
      (Ol (Li "在输入侧, 我们不仅变换" Γ ", 还同时返回一个逆"
              "函数, 使得逆在效应被作用之处提供: "
              (&-> Γ (&c* Γ (par0 Γ->Γ))) ", 即" (&-> Γ ∂Γ) ";")
          (Li "在输出侧, 我们不仅变换" ∂Γ ", 还同时返回一个逆"
              "函数, 使得可以撤销一个效应而保留其他效应: "
              (&-> ∂Γ (&c* ∂Γ (@-> ∂Γ ∂Γ))) ", 即" (&-> ∂Γ ∂²Γ) ".")))
   (P "这两处改动使输入与输出具有相同的形状, 即从一个"
      "上下文到变换后的上下文与一个逆的序对的映射: 输入侧为" (&-> Γ ∂Γ)
      ", 输出侧为" (&-> ∂Γ ∂²Γ) ". 因此一个类型族"
      "就涵盖了两个层次, 我们在每个上下文处把它定义为效应函数"
      "类型" $𝔈_Γ ", 再借助一个见证细化为" $𝔈*_Γ ":")
   ((Definition #:id "def-8")
    "定义效应函数" $𝔈_Γ "与" (Em "被见证的") "效应函数"
    $𝔈*_Γ "为:"
    (MBL "(12)"
         (Tab "left"
              (list (&:= $𝔈_Γ (&-> Γ (&c* Γ (par0 Γ->Γ)))))
              (list (&:= $𝔈*_Γ (@: $e (&-> Γ (&c* Γ (par0 Γ->Γ))))))
              (list (Ind 1.5 $c*
                         (@-> (Typed $gamma Γ) (Typed $delta Γ) (Typed $g Γ->Γ)
                                    (@-> (&= (tu0 $delta $g) (app $e $gamma))
                                               (&= (app $g $delta) $gamma)))))))
    "其中" (app $e $gamma) "产生一个序对" (tu0 $delta $g) ", 表示:"
    (Ul (Li (&: $delta Γ) "是新的上下文;")
        (Li (&: $g Γ->Γ) "是当前效应的逆函数.")))
   (P "见证让每个返回的逆满足一个等式, 即"
      (&= (app $g $delta) $gamma) ": 只要求逆在效应被作用的那个状态"
      "撤销该效应. 因此, " $𝔈*_Γ "的元素可以在每个状态选择一个"
      "不同的逆. 一个满足"
      (&= (&compose $g $f) (Id Γ)) "的单一" $g "同时在每个状态都满足该等式, 因此"
      "指派" (&\|-> (tu0 $f $g) $gamma (tu0 (app $f $gamma) $g))
      "把这样的序对带入" $𝔈*_Γ ", 而" (Ref "thm-11") "表明这一指派"
      "是一个同态. 下面的交换图陈述了同一条件: "
      $e "返回的逆在" $e
      "被作用的那个状态撤销该变换:"
      witness-triangle.svg)
   (P "由于效应函数" $𝔈_Γ "不再是上下文上的自同态, 它们"
      "无法直接复合. 因此我们为效应"
      "复合定义一个新的运算:")
   ((Definition #:id "def-9")
    "给定函数" (&in (&cm $f $g) $𝔈_Γ) ", 定义它们的" (Em "效应复合")
    (&diamond $f $g) "为:"
    (MBL "(13)" (Tab "left center center center center"
                     (list (&diamond $f $g) $: Γ $-> ∂Γ)
                     (list (&diamond $f $g) $= $gamma $\|->
                           (Tab "left"
                                (list (Let (tu0 $delta $s) (app $g $gamma)))
                                (list (Let (tu0 $epsilon $t) (app $f $delta)))
                                (list (tu0 $epsilon (&compose $s $t))))))))
   ((Theorem #:id "thm-10")
    "效应复合把" $𝔗_Γ "的幺半群结构转移到" $𝔈_Γ
    "上. 也就是说,"
    (Ol (Li (tu0 $𝔈_Γ $diamond) "是一个以"
            (&:= $eta_Γ (&\|-> $gamma (tu0 $gamma (Id Γ)))) "为单位元的幺半群;")
        (Li "指派" (&\|-> (tu0 $f $g) $gamma (tu0 (app $f $gamma) $g))
            "是从" $𝔗_Γ "到" $𝔈_Γ "的幺半群同态.")))
   ((proof)
    (Ol (Li "结合律与单位律逐分量地由"
            $compose "的相应定律得出.")
        (Li "记" (&= $e_i (&\|-> $gamma (tu0 (app $f_i $gamma) $g_i))) "; 则"
            (&= (app (@diamond $e_1 $e_2) $gamma)
                (tu0 (app $f_1 (app $f_2 $gamma)) (&compose $g_2 $g_1)))
            ", 这正是" (&compose (tu0 $f_1 $g_1) (tu0 $f_2 $g_2))
            "的像, 而" (tu0 (Id Γ) (Id Γ)) "被映到" $eta_Γ ".")))
   ((Theorem #:id "thm-11")
    "被见证性在效应复合下得以保留, 并且一个统一的逆在每个"
    "状态都构成见证. 也就是说,"
    (Ol (Li $𝔈*_Γ "是" $𝔈_Γ "的子幺半群;")
        (Li (Ref "thm-10") "的同态把每个满足"
            (&= (&compose $g $f) (Id Γ)) "的序对带入" $𝔈*_Γ ".")))
   ((proof)
    (Ol (Li "单位元属于" $𝔈*_Γ ", 因为" (&= (app (Id Γ) $gamma) $gamma)
            ". 对于封闭性, 取" (&in (&cm $f $g) $𝔈*_Γ) "以及任意" (&in $gamma Γ)
            ", 并令" (&cm (&= (tu0 $delta $s) (app $g $gamma))
                          (&= (tu0 $epsilon $t) (app $f $delta)))
            ", 从而" (&= (app (@diamond $f $g) $gamma) (tu0 $epsilon (&compose $s $t)))
            ". 于是" (&= (app $s $delta) $gamma) "且" (&= (app $t $epsilon) $delta)
            ", 因此" (&= (app (@compose $s $t) $epsilon) (app $s $delta) $gamma) ".")
        (Li (&= (&compose $g $f) (Id Γ)) "在每个" $gamma "处给出" (&= (app $g (app $f $gamma)) $gamma)
            ", 因此这样的序对的像在每个状态都被见证.")))
   (P "正如" $track "把" Γ "上的变换序对提升到" ∂Γ "上, 我们定义"
      $effect "把" $𝔈_Γ "提升为" $𝔈_∂Γ ":")
   ((Definition #:id "def-12")
    "定义效应函数变换" $effect_Γ "为:"
    (MBL "(14)" (Tab "left center center center center center center"
                     (list $effect_Γ $: $𝔈_Γ $-> ∂Γ $-> ∂²Γ)
                     (list $effect_Γ $= $e $\|-> (tu0 $gamma $phi) $\|->
                           (Tab "left"
                                (list (Let (tu0 $delta $g) (app $e $gamma)))
                                (list (tu0 (tu0 $delta (&compose $phi $g))
                                           (TrackΓ $g (&compose $pr_1 $e)))))))))
   (P "由于" (Effect $e) "本身就是" $𝔈_∂Γ ", 它所返回的是在上一层次理解的"
      (Ref "def-8") "意义下的逆. 这个逆本身是把效应的两个方向互换后所得序对的"
      $track ". 通常的追踪规则在此再用一次: 撤销效应本身就是一个效应, "
      "它用" $g "变换状态, 而撤销" (Em "它")
      "的方法就是再执行一次原效应, 这正是" (&compose $pr_1 $e)
      "所做的. 因此, 这个逆被复合到交给它的累加器上, 恰如"
      $track "所规定的那样.")
   (P "现在我们可以为" $effect "证明与" $track "类似的性质.")
   ((Theorem #:id "thm-13")
    $effect "保持" $diamond "运算. 也就是说, "
    (: $forall (&in (&cm $f $g) $𝔈_Γ)) ":"
    (MBL "(15)" (&= (&diamond (Effect $f) (Effect $g)) (Effect (&diamond $f $g)))))
   ((proof)
    "任取" (&in (tu0 $gamma $phi) ∂Γ) ", 并令" (&= (tu0 $delta $s) (app $g $gamma))
    "和" (&= (tu0 $epsilon $t) (app $f $delta)) ", 从而"
    (&= (app (@diamond $f $g) $gamma) (tu0 $epsilon (&compose $s $t))) "且"
    (&= (&compose $pr_1 (@diamond $f $g))
        (&compose (@compose $pr_1 $f) (@compose $pr_1 $g)))
    ". 于是"
    (MB (deriv (appl (@diamond (Effect $f) (Effect $g)) $gamma $phi)
               (tu0 (tu0 $epsilon (&compose $phi $s $t))
                    (&compose (TrackΓ $s (&compose $pr_1 $g)) (TrackΓ $t (&compose $pr_1 $f))))
               (tu0 (tu0 $epsilon (&compose $phi $s $t))
                    (TrackΓ (&compose $s $t)
                           (&compose (@compose $pr_1 $f) (@compose $pr_1 $g))))
               (appl (Effect (&diamond $f $g)) $gamma $phi)))
    "其中第一步在" (tu0 $gamma $phi) "处和"
    (tu0 $delta (&compose $phi $s)) "处展开" (Ref "def-12") ", 第二步是" (Ref "thm-5")
    ", 第三步折叠" (Ref "def-12") ".")
   (P "下图展示了两个层次之间的关系. 它的上三角形是"
      $e "的见证条件 (依据" (Ref "def-8") "), 而它的下"
      "三角形则是" $e^ "是否像" $e "那样被见证的问题."
      two-level.svg)
   (P "在两个层次之间, 投影" $pr_1 "把每个提升后的映射与它所"
      "提升的映射联系起来, 正如" (Ref "thm-4") "中对" $track_Γ "所做的那样.")
   ((Theorem #:id "thm-14")
    "设" (&in $e $𝔈_Γ) ", 记" (&:= $f (&compose $pr_1 $e)) ", 并令"
    (&:= $e^ (Effect $e)) ", 其前向映射为" (&:= $f^ (&compose $pr_1 $e^)) ". 则"
    (Ol (Li (&= (&compose $pr_1 $f^) (&compose $f $pr_1)) ";")
        (Li "对每个" (&in (tu0 $gamma $phi) ∂Γ) ", 提升后的逆"
            (&:= $g^ (app $pr_2 (appl $e^ $gamma $phi))) "与在该处被见证的逆"
            (&:= $g (app $pr_2 (app $e $gamma))) "满足"
            (&= (&compose $pr_1 $g^) (&compose $g $pr_1)) ".")))
   ((proof)
    (Ol (Li "由" (Ref "def-12") ", "
            (&= (appl $f^ $gamma $phi) (tu0 (app $f $gamma) (&compose $phi $g)))
            ", 其状态为" (&= (app $f $gamma) (appl (@compose $f $pr_1) $gamma $phi))
            ".")
        (Li "这就是把" (Ref "thm-4") "应用于" (&= $g^ (TrackΓ $g $f)) ".")))
   (P "下三角形是否闭合, 通过计算提升后的逆"
      "返回什么来判定:")
   ((Theorem #:id "thm-15")
    "设" (&in $e $𝔈*_Γ) ", 并记" (&:= $f (&compose $pr_1 $e)) ". 固定"
    (&in (tu0 $gamma $phi) ∂Γ) ", 令" (&= (tu0 $delta $g) (app $e $gamma))
    ", 并把" (Effect $e) "在" (tu0 $gamma $phi) "处的值记作" (tu0 Δ $g^)
    ". 则"
    (MBL "(16)" (&= (app $g^ Δ) (tu0 $gamma (&compose $phi $g $f))))
    "状态被精确地恢复. 累加器也被复原, 当且仅当" (&= (&compose $g $f) (Id Γ))
    ", 这等价于" (&in (Effect $e) $𝔈*_∂Γ)
    "; 并且在任何情况下都有" (&= (app (@compose $phi $g $f) $gamma) (app $phi $gamma))
    ", 因此可靠性不变式得以保持.")
   ((proof)
    "由" (Ref "def-12") ", " (&= Δ (tu0 $delta (&compose $phi $g))) "且"
    (&= $g^ (TrackΓ $g $f)) ", 因此"
    (MB (&= (app $g^ Δ) (tu0 (app $g $delta) (&compose $phi $g $f))
            (tu0 $gamma (&compose $phi $g $f))))
    "这里用到了" (&= (app $g $delta) $gamma) ". 属于" $𝔈*_∂Γ "要求它在每个输入处都"
    "等于" (tu0 $gamma $phi) "; 取" (&= $phi (Id Γ))
    "便把累加器的相等变为" (&= (&compose $g $f) (Id Γ))
    ", 反过来, 这一条件对每个" $phi "都给出累加器的相等"
    ". 最后, " (&= (app (@compose $phi $g $f) $gamma) (app $phi (app $g $delta))
                  (app $phi $gamma)) ".")
   (P "因此, 只有当在" $gamma "处被见证的逆"
      "在每个状态都撤销" $f "时, 下三角形才闭合, 所以" $effect_Γ "不把" $𝔈*_Γ "带入"
      $𝔈*_∂Γ ". 在任何情况下都成立的是在" $gamma "处的一致: "
      (&= (Recover (app $g^ Δ)) (appl $recover_Γ $gamma $phi)) ", 而这正是"
      (Ref "thm-7") "对累加器所假设的全部内容, 因此撤销不会触动恢复的"
      "目标.")
   (H4. "效应迭代器" #:id "effect-iterators")
   (P "组件加载时所依据的不是一个效应, 而是一串效应, 它卸载时"
      "撤销的是整个序列. 按与作用相反的顺序撤销效应"
      "不需要任何额外条件, 因为这样每个逆遇到的都是它"
      "自己的那次作用所产生的状态:")
   ((Theorem #:id "thm-16")
    "设" (&in (&cm $e_1 $..c $e_n) $𝔈*_Γ) "从"
    (tu0 $gamma_0 (Id Γ)) "出发依次作用, 再按相反顺序撤销. 则"
    (Ol (Li "每次撤销都恢复它对应的那次作用所针对的上下文状态;")
        (Li "每个中间状态都满足可靠性不变式.")))
   ((proof)
    "每一步要么是一次作用, 要么是一次撤销. 一次作用把" (tu0 $gamma $phi)
    "带到" (tu0 $delta (&compose $phi $g)) ", 其中" (&= (app $g $delta) $gamma)
    ", 因此由" (Ref "thm-7") "它保持" (app $phi $gamma) ", 而该定理的假设"
    "恰好就是" $𝔈*_Γ "的见证. 按相反顺序撤销时, 交给每个逆的"
    "是它自己的那次作用所产生的状态, 因此由" (Ref "thm-15") ", 这次撤销精确地恢复"
    "之前的状态, 并且同样保持" (app $phi $gamma) "; 这两个"
    "结论都不依赖于逆所接收的累加器.")
   (P "这个序列本身值得具体化. 一个" (Em "效应迭代器")
      "每次执行其中一个效应, 它的每次迭代都产生修改后的"
      "上下文, 一个逆, 以及一个延续:")
   ((Definition #:id "def-17")
    "把效应迭代器" $𝔍_Γ "与" (Em "被见证的") "效应迭代器"
    $𝔍*_Γ "定义为如下递归类型:"
    (MBL "(17)"
         (Tab "left"
              (list (&:= $𝔍_Γ (: $mu $I:fraktur $. (&-> Γ (&c* Γ (par0 Γ->Γ) (Maybe $I:fraktur))))))
              (list (&:= $𝔍*_Γ
                         (: $mu $I:fraktur $.
                            (@: $e (&-> Γ (&c* Γ (par0 Γ->Γ) (Maybe $I:fraktur)))))))
              (list (Ind 1.5 $c*
                         (@-> (Typed $gamma Γ) (Typed $delta Γ) (Typed $g Γ->Γ)
                                    (Typed $o (Maybe $I:fraktur))
                                    (@-> (&= (tu0 $delta $g $o) (app $e $gamma))
                                               (&= (app $g $delta) $gamma)))))))
    "其中" (app $e $gamma) "产生一个三元组" (tu0 $delta $g $o) ", 表示:"
    (Ul (Li $delta "是新的上下文;")
        (Li $g "是当前效应的逆函数;")
        (Li $o "指示延续:"
            (Ul (Li $Nothing "表示迭代终止;")
                (Li (Just $i) "提供下一次迭代.")))))
   (P "见证让每次迭代都满足" (Ref "def-8") "对"
      "单个效应施加的约束, 而被见证的迭代器所产生的延续也仍是被见证的.")
   (P "效应迭代器变换" $effect^iter_Γ "通过递归调用把" $effect_Γ
      "推广到迭代器结构上:")
   ((Definition #:id "def-18")
    "定义效应迭代器变换" $effect^iter_Γ "为:"
    (MBL "(18)"
         (Tab "left center center center center center center"
              (list $effect^iter_Γ $: $𝔍_Γ $-> ∂Γ $-> ∂²Γ)
              (list $effect^iter_Γ $= $i $\|-> (tu0 $gamma $phi) $\|->
                    (Tab "left"
                         (list (Let (tu0 $delta $g $o) (app $i $gamma)))
                         (list (Let $t (TrackΓ $g (&compose $pr_1 $i))))
                         (list (split1 $match $o))
                         (list (Ind 1 (Tab "left left"
                                           (list (: $\| $Nothing $=>)
                                                 (tu0 (tu0 $delta (&compose $phi $g)) $t))
                                           (list (: $\| (Just $i^) $=>)
                                                 (Let (tu0 $s $r)
                                                      (appl (app $effect^iter_Γ $i^)
                                                            $delta (&compose $phi $g))))
                                           (list $ (tu0 $s (&compose $t $r)))))))))))
   (P "在每次迭代中, 逆" $g "按作用顺序被复合到" $phi "上, "
      "因此累加器" (&compose $phi $g_1 $..c $g_k) "在作用时按LIFO"
      "顺序撤销这些效应 (" (Ref "thm-16") "). 由于" $effect^iter_Γ "与" $effect_Γ
      "落在同一个" (&-> ∂Γ ∂²Γ) "中, 迭代器本身就是一个效应, 可以"
      "用在任何能用效应的地方, 而" (Ref "a-calculus-of-dynamic-composition") "把一个组件的整个加载过程看作"
      "一个迭代器. 延续" (Maybe $I:fraktur) "使得在任意两次相继的迭代之间"
      "都有一个边界可用, 在此处上下文就是到目前为止的各次迭代所造成的样子, "
      "而累加器恰好恢复这些迭代, 不多也不少. 在这个意义上, "
      "效应迭代器是一个具体化的定界延续, 即"
      "主流语言通过" (Code "yield") "运算符 " (Cites "38") " 所暴露的结构, 因此这一"
      "模型可以直接映射到它们已经提供的生成器上.")
   (P "普通的效应函数是退化情形: " (&in $e $𝔈_Γ)
      "嵌入为第一次迭代就已产生" $Nothing "的迭代器,"
      (MBL "(19)" (&\|-> $gamma (split1 $let (&= (tu0 $delta $g) (app $e $gamma)) $inkw
                                        (tu0 $delta $g $Nothing)))))
   (P "并且该嵌入把" $𝔈*_Γ "带入" $𝔍*_Γ ", 两个见证要求的是"
      "同一个等式. 下文在迭代器上定义的每个概念, 都通过这一嵌入"
      "在效应函数上理解.")
   (P "这些构造共同构成了" (Em "可撤销效应")
      ": " $𝔈*_Γ "中的每个效应函数都显式地提供它自己的逆, " $effect
      "在" ∂Γ "上追踪效应, 而" $diamond "运算在保持可撤销性的同时复合效应"
      "函数. 它们所提供的是"
      (Em "局部时间可组合性") ", 其局部性在于这一保证是针对单个"
      "组件的效应单独考虑而言的. 我们把它取为如下判据: "
      "对一个组件所作用的每个效应函数序列, 累加器都恢复"
      "它开始时的上下文 (" (Ref "thm-7") "), 并且撤销该序列时交给每个"
      "逆的是它自己的那次作用所针对的状态 (" (Ref "thm-16") "). 加载一个"
      "组件就是运行一个迭代器并把它的逆累积到" $phi
      "中; 卸载它就是应用" $phi ". 该判据遗漏了两件事, 而两者都"
      "在多个组件同时参与时出现: 不按累加器所规定的顺序"
      "撤销, 以及与其他组件的效应交错的序列. 两者都"
      "由独立性提供, 它是对效应的一个条件, 而不是"
      "构造的一个性质 (" (Ref "attaining-independence") ").")
   (H3. "响应式余效应" #:id "reactive-coeffects")
   (P (Em "空间可组合性") "是组件相互声明依赖, 并由系统在运行时解析, 提供和撤回这些依赖的能力. "
      "这要求每当共享上下文发生变化时都重新评估依赖的满足情况, 使得组件在其依赖变得可用时激活, "
      "在依赖被撤回时停用. 因此, 我们把一个组件的依赖建模为一个规约, 并对照该规约把上下文的每个变化"
      "归类为激活的, 停用的或中性的. 对照规约进行归类, 检测出满足情况的变化; "
      "对这一归类作出响应, 驱动激活和停用. 我们把这样的余效应称为"
      (Em "响应式的") ": 通过对上下文变化进行归类并由此驱动激活和停用, "
      "局部空间可组合性成为一种结构性的保证.")
   (H4. "余效应上下文" #:id "coeffect-context")
   (P "传统的控制反转 (IoC) 容器 " (Cites "39") " 通常把依赖建模为简单的键值映射. "
      "本小节把IoC形式化为一个余效应上下文, 它与可撤销效应协同, "
      "为动态组合提供数学基础.")
   ((Definition #:id "def-19")
    "给定类型族" (&: $V:script (&-> $K $Type)) ", 定义"
    (Em "余效应上下文") "为如下依赖部分函数类型:"
    (MBL "(20)" (&:= Σ (&p-> (Typed $k $K) (V_ $k))))
    "其中" (&: $sigma Σ) "是一个有限部分函数, 它给每个"
    (&sube (&in $k (Dom $sigma)) $K) "指派一个类型为" (V_ $k) "的值. 我们记:"
    (Ul (Li (app $sigma $k) "表示应用 (当" (&in $k (Dom $sigma)) "时有定义);")
        (Li (Upd $sigma $k $v) "表示在" $k "处绑定" $v
            "且在其他地方与" $sigma "一致的表;")
        (Li (&\\ $sigma $k) "表示限制 (当" (&in $k (Dom $sigma)) "时有定义);")
        (Li (&in $k (Dom $sigma)) "表示成员关系.")))
   (P "使用类型族" $V:script "保证了每个依赖键" $k
      "都关联到一个特定的值类型" (V_ $k) ", 从而为依赖访问提供静态类型安全. "
      "扩展和限制带有前置条件, 由下面的操作施加: 一个依赖不能被提供两次 (扩展要求" (&!in $k (Dom $sigma))
      "), 也不能在不存在时被撤销 (限制要求" (&in $k (Dom $sigma)) "). "
      "违反前置条件被作为错误报告, 不产生任何转移, 因此描述实际发生的转移的效应代数"
      "原样适用于这些操作. 倾向于把失败内化的读者可以把下文的每个"
      (&p-> Σ Σ) "读作" (&-> Σ (Maybe Σ)) ", 并在" $Maybe "单子中复合 ("
      (Ref "effects") "), 代价是把每个恒等映射替换为操作定义域上的部分恒等映射. "
      "基于这一上下文结构, 我们定义两个核心操作:")
   ((Definition #:id "def-20")
    Σ "上的" $get "和" $set "操作定义为:"
    (MBL "(21)"
         (Tab "left center center center center center center"
              (list $get $: (Typed $k $K) $-> Σ $p-> (V_ $k))
              (list $get $= $k $\|-> $sigma $\|-> (app $sigma $k))
              (list $set $: (&c* (Typed $k $K) (V_ $k)) $-> Σ $p->
                    (&c* Σ (@p-> Σ Σ)))
              (list $set $= (tu0 $k $v) $\|-> $sigma $\|->
                    (tu0 (Upd $sigma $k $v) (Lam $sigma^ (&\\ $sigma^ $k))))))
    "其中" (app $get $k) "以" (&in $k (Dom $sigma)) "为前置条件, " (appl $set $k $v)
    "以" (&!in $k (Dom $sigma)) "为前置条件.")
   (P "值得注意的是, " (appl $set $k $v) "的类型是" $𝔈*_Σ ", 即余效应上下文上的一个效应函数. "
      "因此我们可以直接应用" (Ref "revertible-effects") "的效应机制: "
      $effect_Σ "为依赖注册提供自动的追踪和恢复. "
      "这就是响应式余效应与可撤销效应的协同: 余效应操作是效应, 而效应是可撤销的.")
   (H4. "规约与通知" #:id "specification-and-notification")
   (P "前面的定义描述了单个依赖如何被注册和访问. 然而, 访问一个不存在的依赖是运行时失败. "
      "因此, 一个组件应当只在它声明的所有依赖都存在时才激活, "
      "而不是乐观地访问它们, 并在缺少某个依赖时失败. 这引出两个问题: "
      "一个组件声明的依赖是否被共同满足, 以及当这一状态改变时系统应如何响应. "
      "余效应上下文" Σ "带有一种自然的观察结构, 使这两个问题都易于处理: 对任意余效应规约"
      (&sube $d $K) ", 定义"
      (Em "满足谓词") ":"
      (MBL "(22)" (&:= (&models $sigma $d)
                       (∀ (&in $k $d) (&in $k (Dom $sigma))))))
   (P "这个谓词是可判定的 (因为" (Dom $sigma) "是有限的). 由于对" $sigma
      "的所有修改都经过效应函数 (其逆恢复先前的定义域), "
      "满足情况的变化在每个效应边界处都是可检测的. 这就是响应性的代数基础: "
      "效应系统保证每个余效应变化都被观察到.")
   ((Definition #:id "def-21")
    (Em "余效应规约") "是:"
    (MBL "(23)" (&:= $𝔇_Σ (app $Set $K)))
    "表示一个组件向环境声明的依赖的集合.")
   (P "使这个规约成为响应式的, 是它对状态转移的归类方式. 任何把" $sigma "变换为" $sigma^
      "的效应, 都可以由规约" (&in $d $𝔇_Σ) "按照" $d "的满足状态是否改变来归类:")
   ((Definition #:id "def-22")
    "给定余效应规约" (&sube $d $K) "和状态"
    (&in (&cm $sigma $sigma^) Σ) ", 定义:"
    (MBL "(24)"
         (&:= (appl (_ $notify $d) $sigma $sigma^)
              (Cases (list (Mi "activating")
                           (If (&conj (&!models $sigma $d) (&models $sigma^ $d))))
                     (list (Mi "deactivating")
                           (If (&conj (&models $sigma $d) (&!models $sigma^ $d))))
                     (list (Mi "neutral") (Mtext "否则"))))))
   (P "激活的转移触发组件效应的执行, 这些效应按" (Ref "revertible-effects")
      "所规定的方式被追踪; 停用的转移则通过应用累加器触发恢复. "
      "如此触发的激活和停用在" (Ref "a-calculus-of-dynamic-composition") "中获得其操作语义.")
   (P $set "和" $notify "共同提供的是" (Em "局部空间可组合性")
      ", 其局部性与前面的意义相同, 即这一保证是就单个组件自身的余效应而言的. "
      "我们把它取为如下判据: 组件只在满足其规约的状态下激活, 因此它从不读取不存在的绑定; "
      "并且上下文的每个变化都对照该规约进行归类, 因此满足性的丧失在其发生之处被检测到, "
      "并驱动一次停用. 这两半都可以由上面的定义直接得到: "
      "满足性是在组件将要激活之处检查的前置条件, 而"
      (_ $notify $d) "在每个转移处都有定义; 余效应顺序的一个方向随第一半而来, "
      "即组件只在提供其所声明的键的那些组件之后激活. 该判据遗漏了两件事, "
      "二者都在多个组件同时参与时出现: 只在一个绑定所引起的停用都完成之后才撤回该绑定, "
      "以及在一次激活运行期间保持它所读取的绑定不动. 二者都是对其他组件而不是对正在行动的组件的条件, "
      "因此属于该保证的全局形式, 由"
      (Ref "spatial-composability") "确立.")
   (H4. "隔离与拦截" #:id "isolation-and-interception")
   (P "基本的余效应上下文" Σ "建模的是一张扁平的依赖表. 然而在实践中, "
      "系统可能需要为不同组件把同一个逻辑依赖绑定到不同的值. "
      "本小节用两种机制扩展余效应上下文: "
      (Em "余效应隔离") " (同一个键在不同上下文中解析为不同的值) "
      "和" (Em "余效应拦截") " (依赖访问上的横切行为).")
   (P (B "实现.") " 这两种机制与" $get "和" $set
      "的区别在于它们作用的对象. 一次提供写入每个组件都读取的共享表, "
      "因此它是该表上的一个效应, 并带有一个用于撤回它的逆. 隔离和拦截则调整一个键对某个上下文之下的组件如何被"
      (Em "解析") ", 而让表本身保持原样. 把一个操作定型为效应, 确定了它的"
      (Em "指称") ", 即与一个逆配对的后继状态, 但没有确定它的"
      (Em "实现") ", 后者决定该逆如何执行.")
   ((Definition #:id "def-23")
    "上下文上的一个效应函数允许两种" (Em "实现") ":"
    (Ul (Li (Em "就地") "实现修改上下文并返回一个非平凡的逆; "
            "后继与输入是别名, 恢复时运行该逆来撤销修改.")
        (Li (Em "派生") "实现保持输入不变, 返回一个由它派生的新上下文, "
            "以恒等映射作为其逆; 恢复时丢弃派生的上下文. "
            "由另一个上下文派生的上下文, 正是" (Ref "def-28") "的递归结构所承载的.")))
   (P "在纯函数式的设定下二者重合, 命令式的宿主可以对每个操作任选其一; "
      (Ref "coeffect-operations") "实现了这两种. 隔离和拦截直接采用派生实现: "
      "每个都产生一个新上下文, 其自身的表与继承的表不同, "
      "因此下面把它们各自定型为从上下文到上下文的映射, 而不是效应函数. "
      "共享表中没有任何东西改变, 所以没有需要追踪的效应, 也没有需要" (Ref "def-12")
      "提升的东西, 恢复时丢弃派生的上下文以及它所携带的调整. "
      "在派生的表上赋值会覆盖继承的表在该键处原有的内容, "
      "这就是两个操作都不带前置条件的原因.")
   (P (B "余效应隔离.") " 通过引入" (Em "隔离域")
      ", 余效应隔离允许同一个依赖在不同上下文中绑定到不同的值. "
      "这在多租户系统, 测试环境和组件沙箱中有广泛的应用.")
   ((Definition #:id "def-24")
    "定义带隔离的余效应上下文为:"
    (MBL "(25)" (&:= Σ^iso (&c* (@p-> $K $R) (@p-> (Typed $r $R) (V_ $r)))))
    "它可以表示为一个序对" (tu0 $rho $sigma) ", 其中:"
    (Ul (Li (&: $rho (&p-> $K $R)) "是隔离域表, 给每个被隔离的键指派一个域标识符; "
            "不在" (Dom $rho)
            "中的键解析到它自己的域, 因此我们在那里记" (&= (app $rho $k) $k) " ("
            (&supe $R $K) ");")
        (Li (&: $sigma (&p-> (Typed $r $R) (V_ $r))) "是依赖表, "
            "一个从域标识符到带类型的值的部分依赖函数.")))
   (P "这种两层映射结构把逻辑层与存储层解耦, "
      "使依赖访问能够感知上下文. 访问键" $k "时, 系统首先"
      "解析" (app $rho $k) "得到域标识符" $r ", 然后访问"
      (app $sigma $r) "以获得实际的值.")
   ((Definition #:id "def-25")
    Σ^iso "上的" $get ", " $set "和" $isolate "操作为:"
    (MBL "(26)"
         (Tab "left center center center center center center"
              (list $get $: (Typed $k $K) $-> Σ^iso $p-> (V_ (app $rho $k)))
              (list $get $= $k $\|-> (tu0 $rho $sigma) $\|-> (app $sigma (app $rho $k)))
              (list $set $: (&c* (Typed $k $K) (V_ (app $rho $k))) $-> Σ^iso $p->
                    (&c* Σ^iso (@p-> Σ^iso Σ^iso)))
              (list $set $= (tu0 $k $v) $\|-> (tu0 $rho $sigma) $\|->
                    (tu0 (tu0 $rho (Upd $sigma (app $rho $k) $v))
                         (Lam (tu0 $rho^ $sigma^)
                              (tu0 $rho^ (&\\ $sigma^ (app $rho^ $k))))))
              (list $isolate $: (&c* $K $R) $-> Σ^iso $-> Σ^iso)
              (list $isolate $= (tu0 $k $r) $\|-> (tu0 $rho $sigma) $\|->
                    (tu0 (Upd $rho $k $r) $sigma))))
    "其中" $get "和" $set "带有" (Ref "def-20")
    "的前置条件沿" $rho "搬运后的形式, 即" (&in (app $rho $k) (Dom $sigma)) "和"
    (&!in (app $rho $k) (Dom $sigma)) ". " (appl $isolate $k $r)
    "所派生的上下文把域" $r "指派给" $k ", 并原样继承依赖表, "
    "因此一个已被隔离的键会被重新指派, 而不是被拒绝.")
   (P "余效应隔离机制本质上实现了一个运行时的特设多态系统. "
      "通过隔离域标识符, 同一个依赖键可以在不同上下文中解析为完全不同的值, "
      "并且这种多态可以在运行时动态调整. 与传统的依赖注入相比, "
      "余效应隔离提供了更细粒度的控制, 能够为特定组件定制隔离; "
      $set "仍然是一个效应函数 ("
      (_^ $E:fraktur Σ^iso $ast) "), 因而继承了可撤销性, 而" $isolate
      "则不需要可撤销性, 它派生一个上下文, 而不是写入共享表.")
   (P (B "余效应拦截.") " 第二种机制" (Em "余效应拦截")
      "为依赖访问附加横切的元数据, 在不修改依赖值的情况下添加行为. "
      "这些元数据既可以由上下文携带, 也可以由组件声明, "
      "因此我们同时扩展余效应上下文和余效应规约:")
   ((Definition #:id "def-26")
    "定义带拦截的余效应上下文和规约为:"
    (MBL "(27)"
         (Tab "left"
              (list (&:= Σ^inter (&c* (@-> (Typed $k $K) (M_ $k))
                                      (@p-> (Typed $k $K)
                                                  (@-> (M_ $k) (V_ $k))))))
              (list (&:= $𝔇^inter (&p-> (Typed $k $K) (M_ $k)))))))
   (P "上下文" Σ^inter "是一个序对" (tu0 $iota $sigma) ": " $iota "是安装在上下文自身上的"
      (Em "上下文携带的") "元数据, 默认为空 ("
      (_ $epsiv $k) "); " $sigma "把每个键" $k "映射到一个从元数据" (M_ $k) "到值" (V_ $k)
      "的" (Em "提供者函数") ". 规约" (&in $d $𝔇^inter) "携带" (Em "组件声明的")
      "元数据, 给每个键指派其元数据" (app $d $k) ", 而" (Dom $d)
      "用作依赖集合. 每个键为其元数据配备一个幺半群"
      (tu0 (M_ $k) (⊕_ $k) (_ $epsiv $k)) ": 合并运算" (⊕_ $k)
      "是结合的, 以" (_ $epsiv $k) " (空元数据) 为单位元.")
   ((Definition #:id "def-27")
    Σ^inter "上的" $get ", " $set "和" $intercept "操作为:"
    (MBL "(28)"
         (Tab "left center center center center center center"
              (list $get $: (&c* (Typed $k $K) (M_ $k)) $-> Σ^inter $p-> (V_ $k))
              (list $get $= (tu0 $k $mu) $\|-> (tu0 $iota $sigma) $\|->
                    (app (app $sigma $k) (&⊕_ $k $mu (app $iota $k))))
              (list $set $: (&c* (Typed $k $K) (@-> (M_ $k) (V_ $k))) $-> Σ^inter
                    $p-> (&c* Σ^inter (@p-> Σ^inter Σ^inter)))
              (list $set $= (tu0 $k $psi) $\|-> (tu0 $iota $sigma) $\|->
                    (tu0 (tu0 $iota (Upd $sigma $k $psi))
                         (Lam (tu0 $iota^ $sigma^) (tu0 $iota^ (&\\ $sigma^ $k)))))
              (list $intercept $: (&c* (Typed $k $K) (M_ $k)) $-> Σ^inter $-> Σ^inter)
              (list $intercept $= (tu0 $k $nu) $\|-> (tu0 $iota $sigma) $\|->
                    (tu0 (Upd $iota $k (&⊕_ $k (app $iota $k) $nu)) $sigma))))
    "其中" $get "和" $set "带有" (Ref "def-20")
    "在提供者表上的前置条件, 即" (&in $k (Dom $sigma)) "和"
    (&!in $k (Dom $sigma)) ". " (appl $intercept $k $nu)
    "所派生的上下文把" $nu "合并到在" $k
    "处继承的元数据上, 并原样继承提供者表.")
   (P "当一个规约为" $d "的组件访问键" $k
      "时, 系统求值" (app (app $sigma $k) (&⊕_ $k (app $d $k) (app $iota $k)))
      ": 组件声明的元数据与上下文携带的元数据"
      $iota "合并, 然后把提供者函数应用于结果. 这种合并遵循每个键自身的语义 "
      "(例如标量字段被覆盖, 集合值字段取并), "
      "并且偏向右侧, 因此" (app $iota $k) "优先, 可以覆盖组件的声明, "
      "这让外围的上下文能够在不修改组件的情况下约束该组件如何使用一个余效应 (例如"
      (Ref "access-control-and-sandboxing") ").")
   (H3. "上下文范式" #:id "the-context-paradigm")
   (P (Ref "revertible-effects") "和" (Ref "reactive-coeffects") "各自作用于一个上下文, "
      "前者把它作为效应的载体, 后者把它作为余效应的载体. "
      (Ref "unified-context") "构造一个同时携带二者的统一上下文, 给它的每个键一个操作集合, "
      "并通过约束效应迭代器的阶段 (" (Ref "def-30") ") 确立上下文范式. "
      "随后" (Ref "observational-equivalence") "把操作作为比较的标准: "
      "当没有任何操作序列能区分两个上下文状态时, 它们是观察等价的, 并且"
      (Ref "revertible-effects") "中的每个等式都在这一等价的意义下重新解读.")
   (H4. "统一上下文" #:id "unified-context")
   (P "对上下文" Γ ", 效应上下文" ∂Γ " (" (Ref "revertible-effects")
      ") 提供了更高一层的抽象, 携带上一层的上下文以及该层的累加器 ("
      (Ref "def-2") "). 让这一结构递归, 并与余效应上下文" Σ "结合, 得到如下类型:")
   ((Definition #:id "def-28")
    "上下文类型" Γ_∞ "定义为:"
    (MBL "(29)" (&:= Γ_∞ (: $mu Γ $. (&c* Γ (par0 Γ->Γ) Σ))))
    "其中三个投影是:"
    (Ul (Li Γ ": 当前的上下文状态 (递归的);")
        (Li Γ->Γ ": 累加器, 它撤销本层的效应;")
        (Li Σ ": 携带依赖信息的余效应上下文.")))
   (P "在这一定义下, " $effect "把" (_ $E:fraktur Γ_∞) "映射到自身, 把"
      $part "-塔统一为单个自相似的类型. 余效应上下文" Σ
      "在结构上被整合进来: 依赖操作 (" $set ", " $get ") 作用于" Σ
      ", 而累加器保存它们的逆. 由于" Σ "底下的类型族" $V:script
      "不受约束, 系统需要在组件之间共享的任何状态都可以编码为具有适当值类型的依赖" -- Σ
      "涵盖了所有共享的可变状态, 而不仅仅是组件间的依赖. "
      "组件与其环境之间的每次交互都经过这一个实体.")
   (P "只有在没有别的东西可以经过时, 经过一个实体才构成一种纪律, "
      "因此组件可以对一个绑定的值做什么也必须确定下来. 于是, 一个键携带的不只是一个值类型:")
   ((Definition #:id "def-29")
    "键" $k "处的一个" (Em "余效应") "是一个序对" (tu0 (V_ $k) (A_ $k)) ", 其中"
    (V_ $k) "是" (Ref "def-19") "的值类型, 而" (A_ $k) "是一个"
    (Em "余效应操作") "的集合, 即绑定在" $k
    "处的值向持有它的组件提供的操作. 操作" (&in $a (A_ $k))
    "带有参数类型" $X_a "和结果类型" $B_a
    ", 并且只作用于该值:"
    (MBL "(30)" (&: $a (&-> $X_a (&p-> (V_ $k) (&c* (V_ $k) (@p-> (V_ $k) (V_ $k)) $B_a)))))
    "它的前两个成分构成" (V_ $k) "上的一个效应函数, 按"
    (Ref "def-8") "的要求被见证, 第三个成分是一个" (Em "结果") ". 这些操作在"
    (V_ $k) "上诱导出等价关系" (_ $simeq $k) ", " $k
    "处的值在这一等价的意义下进行比较 (" (Ref "observational-equivalence") "). "
    "操作通过它的" (Em "提升") "作用于余效应上下文"
    (MBL "(31)" (&:= (app (app (Lift $a) $x) $sigma)
                     (split1 $let (&= (tu0 $v $g $b) (app (app $a $x) (app $sigma $k))) $inkw
                             (tu0 (Upd $sigma $k $v)
                                  (Lam $sigma^ (Upd $sigma^ $k (app $g (app $sigma^ $k))))
                                  $b))))
    "它在" (&in $k (Dom $sigma)) "时有定义, 其前两个成分是" Σ "上的一个效应函数.")
   (P "把" $k "的操作定型在" (V_ $k) "上, 正是把它限制在" $k
      "处的绑定上的东西: 提升读写该绑定, 并让其他每个键保持原样, "
      "因此无需额外的附带条件来表达这一点. 在隔离生效之处, 它所触及的绑定是域所解析到的那个绑定 ("
      (Ref "def-24") "), 共享一个域的两个键共享一个绑定. "
      "行为取决于另一个键的操作把那个键的值读入其参数" $X_a ", 而"
      (Ref "specification-and-notification") "的响应式纪律, "
      "在读取该绑定的组件运行期间一直把该绑定保持在原处 (" (Ref "thm-70") "), "
      "值只因那个键的操作而改变. 这个序对还不是余效应的全部: 一旦定义了两个操作的独立性, "
      (Ref "coeffect-commutativity")
      "就用第三个成分补全这个序对, 即一个见证, 证明" (A_ $k) "的操作是两两独立的.")
   (P "一个组件所执行的是一系列阶段, 每个阶段都可以依赖于此前阶段的产出: "
      "或是对某个键所绑定的值的一个操作, 或是对它自己的一个绑定的提供. "
      "具有这种形状, 每次迭代一个阶段的迭代器, 就是这一纪律在效应函数处所取的形式.")
   ((Definition #:id "def-30")
    "对键集" (&sube $P $S $K) ", " (Em "经上下文中介的") "迭代器"
    (appl $𝔍^A_Σ $S $P) "构成" Σ "上满足如下条件的最小迭代器集合: 它包含单位"
    (&\|-> $sigma (tu0 $sigma (_ $id Σ) $Nothing)) ", 并且只要每个指名的延续"
    "是" $Nothing "或某个成员的" $Just ", 就包含"
    (MBL "(32)"
         (Tab #:attr* '((columnspacing "2em")) "left left"
              (list (&\|-> $sigma (split1 $let (&= (tu0 $delta $s $b)
                                                   (app (app (Lift $a) $x) $sigma))
                                          $inkw (tu0 $delta $s $c_b)))
                    (For (&cm (&in $k $S) (&in $a (A_ $k)) (&: $x $X_a)
                              (_ (par0 $c_b) (&in $b $B_a)))))
              (list (&\|-> $sigma (split1 $let (&= (tu0 $delta $s)
                                                   (app (appl $set $k $v) $sigma))
                                          $inkw (tu0 $delta $s $c)))
                    (For (&cm (&in $k $P) (&: $v (V_ $k)) $c))))))
   (P (Em "操作阶段") "执行一个余效应操作, 并根据结果选择接下来的内容, "
      "因此参数可以依赖于已经得到的结果. " (Em "提供阶段")
      "安装一个绑定, 所在的键是任何操作都无法创建的 (操作预设了它所作用的绑定), "
      "并产出" $set "与扩展配对的限制 (" (Ref "def-20") "). "
      "在一个成员中" (Em "出现") "的阶段, 是它自己的阶段以及它的延续所能到达的每个迭代器的阶段.")
   (P "属于这个类, 就是让每次交互都经过上下文中介的形式内容. "
      "落在它之外的是读取任何其他东西的映射, 无论是它不在其上执行任何阶段的键, "
      "还是没有任何键绑定的位置; 从上下文不携带的计数器中获取句柄的分配器属于第二种情况, "
      "一旦该计数器被绑定在它自己的一个键上, 它就成为经上下文中介的.")
   (P (B "层次化组合.") " " Γ_∞ "的递归结构支持层次化的控制: "
      "父上下文聚合多个子层的效应, 形成一个树状的控制结构, "
      "在保持模块性的同时实现统一的跨层管理. " $effect "变换实现了字面意义上的"
      (Q "插拔") "隐喻:"
      (Ul (Li "加载组件对应于执行它的效应 (插入);")
          (Li "卸载组件对应于撤销它的效应 (拔出, "
              "而不影响其他正在运行的组件);")
          (Li "层次结构中不同层级的组件可以独立地加载和卸载; "
              "父上下文聚合并管理其所有子组件的效应, 从而支持任意嵌套的组合.")))
   (H4. "观察等价" #:id "observational-equivalence")
   (P (Ref "revertible-effects") "的恢复保证断言了状态的相等 ("
      (Ref "thm-7") "), 这是一种理想化, 因为物理状态无法恢复到原来的样子. "
      "例如, " (Code "free") "把一个块释放给分配器, 但不会恢复堆在" (Code "malloc")
      "之前的布局; 一个生成式名字也不会被丢弃它的逆所恢复, 因为下一次创建会取得一个新的名字 "
      (Cites "40") ". 因此, "
      (Ref "revertible-effects-and-reactive-coeffects") "的等式要在一个等价关系" $simeq
      "的意义下解读, 而我们把" $simeq "取为一个"
      (Em "观察等价") ": 当没有观察者能区分两个状态时, 它们相关. "
      "比较行为而非表示, 是通向程序等价的公认途径 " (Cites "41")
      ", 而这种比较所产生的关系取决于观察者被给予了什么来工作 " (Cites "42")
      ". 上下文的观察者被给予的是它所携带的余效应, 值的观察者被给予的是其键的操作 ("
      (Ref "def-29") "), 因此每个键处的关系由这些操作生成, "
      "而上下文上的关系由其各个键处的关系组装而成. 这两种构造是本小节的任务, "
      "而按其结果取商, 正是使" (Ref "effect-independence")
      "的独立性得以实现的东西.")
   (P "值的观察者运行其键的操作并读取它们的结果.")
   ((Definition #:id "def-31")
    "设" $V "带有一个" (Ref "def-29") "意义下的操作集合" $A:script
    ". " $A:script "上的一个" (Em "测试") "是一个有限的字, 它的字母是效应函数"
    (app $a $x) "的前向映射和产出的逆, 取遍每个"
    (&in $a $A:script) "和每个参数" (&: $x $X_a) ", 每个字母应用于在它之前的字母所留下的值; "
    "它的" (Em "结果") "是作为前向映射的那些字母在途中产出的结果, "
    "并且在前置条件不成立之处它没有定义. "
    "当" $A:script "上的每个测试都在值" (&: (&cm $v $v^) $V) "两处都有定义或都没有定义, "
    "并在两处产出相同的结果时, 称这两个值是" (Em "不可区分的") ", 记作"
    (Approx $A:script $v $v^) ". 一个键处的等价关系, 就是在它自己的操作下的不可区分性:"
    (MBL "(33)" (&:= (_ $simeq $k) (_ $approx (A_ $k)))))
   (P "称一个操作" (Em "尊重") "一个等价关系, 是指在相关的值处, 它在两处都有定义或都没有定义, "
      "并且在有定义之处产出相关的后继, 把相关的值带到相关的值的逆, 以及相等的结果.")
   ((Lemma #:id "lem-32")
    "每个" (_ $simeq $k) "都是一个被" (A_ $k)
    "的每个操作尊重的等价关系, 并且它是这样的关系中最粗的. 也就是说,"
    (Ol (Li (_ $approx $A:script) "是一个等价关系, 并且" $A:script
            "的每个操作都尊重它;")
        (Li "被" $A:script "的每个操作尊重的每个等价关系都包含于"
            (_ $approx $A:script) ".")))
   ((proof)
    (Ol (Li "测试在有定义性和结果上的一致是自反, 对称且传递的. 设"
            (Approx $A:script $v $v^) ", 并设" (&in $a $A:script)
            "被应用于一个参数. 在一个测试前加上一个字母仍是一个测试, "
            "因此前向映射所到达的值是不可区分的, 任一产出的逆从不可区分的参数所到达的值也是如此; "
            "单字母的测试给出在两处都有定义或都没有定义, 以及结果的相等.")
        (Li "设" $R "是这样一个等价关系, 且" (&R $v $v^) ". 测试的每个字母"
            "都是某个操作的前向映射或产出的逆, 而尊重性把" $R
            "沿二者中的任一个携带下去, 使到达的值保持相关, 并使每个字母处的结果相等. "
            "因此每个测试在" $v "和" $v^ "处都一致.")))
   (P "条款 (2) 同时也是" (_ $simeq $k) "的证明原则: 要使两个值相关, "
      "只需给出一个被这些操作尊重且包含这一对值的等价关系.")
   ((Definition #:id "def-33")
    "称两个余效应上下文在键集" (&sube $S $K) "处相关, 是指它们把" $S
    "中相同的键绑定到相关的值; 称上下文的两个状态相关, 是指它们的余效应投影相关:"
    (MBL "(34)"
         (Tab "left center left"
              (list (Sim $S $sigma $sigma^) $:=
                    (&conj (&= (&cap (Dom $sigma) $S) (&cap (Dom $sigma^) $S))
                           (∀ (&in $k (&cap (Dom $sigma) $S))
                              (Sim $k (app $sigma $k) (app $sigma^ $k)))))
              (list (Sim $S $gamma $gamma^) $:=
                    (Sim $S (_ $sigma $gamma) (_ $sigma $gamma^)))))
    "其中" (_ $sigma $gamma) "表示" $gamma "的余效应投影 ("
    (Ref "def-28") "). 由" (Ref "lem-32") ", 每个" (_ $simeq $k) "都是" (V_ $k)
    "上的等价关系, 因此" (_ $simeq $S) "是余效应上下文上和状态上的等价关系, "
    "三条性质都逐键成立. 当" (&= $S $K) "时省略下标, 于是" $simeq "是这些关系中最细的, 而"
    (_ $simeq $S) "还会忘掉" $S "之外的键.")
   (P "状态中没有任何键绑定的部分由此被忘掉, 而正是忘掉它, 才使"
      (Ref "thm-7") "能够在" $simeq "的意义下被解读: 上面例子中的堆布局和生成式名字, "
      "除非有某个键绑定它们, 都落在这一关系之外. 限制忘掉的更多, 只比较" $S
      "的键所绑定的东西, 而"
      (Ref "a-calculus-of-dynamic-composition") "在每个关于单个组件的论断上, "
      "都取该组件自身的声明所指名的限制来解读 (" (Ref "def-48") "). "
      (Ref "specification-and-notification") "对" $simeq
      "的需要是推出来的, 而不是假定的. 相关的状态有相同的定义域, "
      "因此它们在满足谓词" (&models $sigma $d)
      "上以及在" (Ref "def-22") "的归类" (_ $notify $d)
      "上一致, 而响应性是" (&/ Σ $simeq) "的一个性质.")
   (P "单是处处用" $simeq "替换" $= "还不够, 因为效应函数除了状态还返回一个逆, "
      "而被" $simeq
      "等同的两个状态必须产出同样被" $simeq "等同的逆.")
   ((Definition #:id "def-34")
    (Ref "def-33") "在状态上的关系, 以及每个" (_ $simeq $k)
    "在其键的值上的关系, 是基本情形; 在任何其他基类型上, "
    (_ $simeq $S) "是相等. 该关系沿类型构造子扩展:"
    (MBL "(35)"
         (Tab "left center center left"
              (list (For (&: (&cm $f $g) (&-> $X $Y)) ",") (Sim $S $f $g) $:=
                    (&-> (Typed $gamma $X) (Typed $gamma^ $X)
                         (@-> (Sim $S $gamma $gamma^)
                                    (Sim $S (app $f $gamma) (app $g $gamma^)))))
              (list (For (&: (&cm $a $b) (&c* $X_1 $..c $X_n)) ",") (Sim $S $a $b) $:=
                    (&conj (par0 (Sim $S $a_1 $b_1)) $..c (par0 (Sim $S $a_n $b_n))))
              (list (For (&: (&cm $x $y) (Maybe $X)) ",") (Sim $S $x $y) $:=
                    (Cases (list (Sim $S $z $z^)
                                 (If (&= $x (Just $z)) (Mtext "&nbsp;且&nbsp;")
                                     (&= $y (Just $z^))))
                           (list $top (If (&= $x $y $Nothing)))
                           (list $bottom (Mtext "否则")))))))
   (P "在递归类型上, 这些条款按余归纳的方式解读, " (_ $simeq $S)
      "是满足其展开的最大关系, 与在" $𝔍_Γ
      "上一样. 称一个映射或迭代器" (Em "尊重") (_ $simeq $S)
      ", 是指它与自身相关, 记作" (Sim $S $f $f) ".")
   ((Lemma #:id "lem-35")
    "在映射和迭代器上, " (_ $simeq $S) "是一个部分等价关系: 它是对称且传递的, "
    "因此两个相关的成员各自都尊重它.")
   ((proof)
    "在基类型上, 由" (Ref "def-33") "和"
    (Ref "lem-32") ", " (_ $simeq $S) "是一个等价关系. 对函数而言, 对称性就是基本关系在"
    "输入和输出处的对称性, 而传递性在" (Sim $S $gamma^ $gamma^) "处读取中间的映射"
    ": 由" (Sim $S $f $g) ", " (Sim $S $g $h) "和" (Sim $S $gamma $gamma^)
    "推出" (Sim $S (app $f $gamma) (app $g $gamma^)) "和"
    (Sim $S (app $g $gamma^) (app $h $gamma^)) ", 从而得到"
    (Sim $S (app $f $gamma) (app $h $gamma^)) "; 积按分量继承这两条性质, "
    $Maybe "则按情形继承. 对迭代器而言, 最大关系" $R "的逆" (^ $R $-1) "和复合"
    (&compose $R $R) "仍满足展开, 这由上面两个论证按余归纳方式解读得到, "
    "因此二者都包含于" $R ". 于是由对称性和传递性, "
    (Sim $S $f $g) "给出" (Sim $S $f $f) ", 这就是尊重性.")
   (P "尊重" (_ $simeq $S) "的映射就是下降到" (Quotient Γ $S)
      "的映射, 而被" (_ $simeq $S) "关联的两个映射, 就是在那里下降为同一个映射的两个映射, "
      "由" (Ref "lem-35") ", 它们各自都尊重该关系. 自反性是函数构造子唯一不保持的性质: "
      (Sim $S $f $f) "要求在每一对相关的输入处, 而不仅是在相等的输入处, 都有相关的输出, "
      "因此它恰好在映射能下降之处对该映射成立, 这就是为什么尊重性是一个条件而不是理所当然的. "
      "在两个键集处的尊重性是两个互不蕴涵的条件, "
      "因为" (&sube $simeq (_ $simeq $S)) "同时削弱了假设和结论. "
      "在" $S "之外的某个键上分支的映射就是区分二者的情形, 它尊重" $simeq
      "而不尊重" (_ $simeq $S) ".")
   ((Definition #:id "def-36")
    "定义" (Em "在") (_ $simeq $S) (Em "意义下被见证") "的效应函数为:"
    (MBL "(36)"
         (Tab "left"
              (list (&:= (E^ $S) (&c* (@: $e (&-> Γ (&c* Γ (par0 Γ->Γ))))
                                      (par0 (Sim $S $e $e)))))
              (list (Ind 1.5 $c*
                         (@-> (Typed $gamma Γ) (Typed $delta Γ) (Typed $g Γ->Γ)
                                    (@-> (&= (tu0 $delta $g) (app $e $gamma))
                                               (Sim $S (app $g $delta) $gamma))))))))
   (P "条款" (Sim $S $e $e) "承载了每个成分的尊重性, 它在"
      (Sim $S $gamma $gamma) "处的实例把每个产出的逆关联到其自身. 我们把" (E^ $K) "记作"
      $𝔈*_Γ ", 而把" $simeq "取为" Γ "上的相等就还原出"
      (Ref "def-8") ", 因为每个映射都等于其自身. 键集是组件的声明进入之处: "
      (Ref "a-calculus-of-dynamic-composition") "要求效应函数满足的是在该组件所指名的键处的"
      (E^ $S) " (" (Ref "def-48") ").")
   (P (Ref "effect-iterators") "的迭代器以同样的方式被见证, 它的延续由"
      (Ref "def-34") "比较, 并由递归再次被见证:")
   ((Definition #:id "def-37")
    "定义" (Em "在") (_ $simeq $S) (Em "意义下被见证") "的效应迭代器为:"
    (MBL "(37)"
         (Tab "left"
              (list (&:= (I^ $S)
                         (: $mu $I:fraktur $.
                            (&c* (@: $e (&-> Γ (&c* Γ (par0 Γ->Γ) (Maybe $I:fraktur))))
                                 (par0 (Sim $S $e $e))))))
              (list (Ind 1.5 $c*
                         (@-> (Typed $gamma Γ) (Typed $delta Γ) (Typed $g Γ->Γ)
                                    (Typed $o (Maybe $I:fraktur))
                                    (@-> (&= (tu0 $delta $g $o) (app $e $gamma))
                                               (Sim $S (app $g $delta) $gamma))))))))
   (P (Ref "effect-iterators") "的嵌入把" (E^ $S) "带入" (I^ $S)
      ", 而把" $simeq "取为" Γ "上的相等并取" (&= $S $K)
      ", 就还原出" (Ref "def-17") "中被见证的" $𝔍*_Γ ".")
   ((Lemma #:id "lem-38")
    "把" $𝔈*_Γ "按" (Ref "def-36") "解读, 则"
    (Ref "revertible-effects") "中断言的每个状态等式在把" $= "替换为" $simeq
    "后都成立, 并且从" (tu0 $gamma_0 (Id Γ))
    "可达的每个状态的累加器都尊重" $simeq ". 对替换" $simeq
    "的任何等价关系也是如此, 因为证明除传递性和尊重性外没有用到该关系的任何性质.")
   ((proof)
    "累加器是逆的复合, 每个逆都尊重" $simeq ", 这是" (Ref "def-36") "的条款"
    (&simeq $e $e) "在" (&simeq $gamma $gamma)
    "处的解读; 而尊重" $simeq "的映射的复合也尊重" $simeq
    ", 基本情形是" (Id Γ) ". 于是" (Ref "revertible-effects")
    "的证明原样通过, 尊重性就是把关系带过一个逆的东西: "
    "由" (&simeq (app $g_2 $delta_2) $delta_1) "和"
    (&simeq (app $g_1 $delta_1) $gamma) ", 尊重性给出"
    (&simeq (app (@compose $g_1 $g_2) $delta_2) $gamma) ", 这就是逆的每次复合所走的一步, "
    "而" (Ref "thm-7")
    "的可靠性不变式经由这一步读作" (&simeq (app $phi $gamma) $gamma_0) ".")
   (P (Ref "def-30") "的阶段形状决定了一个成员允许" $simeq
      "的哪些解读, 并随之决定它是否属于被见证的迭代器, "
      "正是这一点使得关于单个组件的论断可以在该组件所指名的键处解读.")
   ((Lemma #:id "lem-39")
    "设" (&in $i (appl $𝔍^A_Σ $S^ $P)) ", 并设" (&sube $S $K) "包含" $i
    "的某个阶段出现于其处的每个键. 则" $i "属于" (_^ $I:fraktur Σ $S) " ("
    (Ref "def-37") "); 特别地, " $i "及其产出的每个逆都尊重"
    (_ $simeq $S) ", 并且见证在相等的意义下成立.")
   ((proof)
    "对" (Ref "def-30") "的构造进行归纳. 单位处处产出其参数, "
    (_ $id Σ) "和" $Nothing ". 在执行"
    (&in $a (A_ $k)) "的操作阶段, 设" (Sim $S $sigma $sigma^) "; 则" (&in $k $S) ", 因此"
    (Sim $k (app $sigma $k) (app $sigma^ $k)) ". " $a "尊重" (_ $simeq $k) " ("
    (Ref "lem-32") "), 因此它在两处都有定义或都没有定义, 并产出"
    (_ $simeq $k) "-相关的值, 相等的结果, 以及把"
    (_ $simeq $k) "-相关的值带到" (_ $simeq $k) "-相关的值的逆, 并且它的提升只读写"
    $k "; 因此所到达的状态是" (_ $simeq $S)
    "-相关的, 逆是" (_ $simeq $S) "-相关的并且尊重" (_ $simeq $S)
    ", 而相等的结果选出同一个延续, 归纳假设适用于它. "
    "在" (&sube (&in $k $P) $S) "处的提供阶段, 前置条件"
    (&!in $k (Dom $sigma)) "在两处都成立或都不成立, 所到达的状态都把" $k
    "绑定到该阶段所携带的那一个值, 并且它产出的限制尊重"
    (_ $simeq $S) ", 因为两个相关的状态以同样的方式绑定" $k ". 每个阶段的见证"
    "都在相等的意义下成立: 操作的逆的提升恢复"
    (Ref "def-29") "所见证的值, 限制撤销扩展 ("
    (Ref "def-20") "), 而相等给出" (_ $simeq $S) ".")
   (P "一个阶段只读取它在其处执行的键, 不读取其他任何东西, 因此只要把" $S
      "取为该成员所指名的键, 假设就得到满足.")
   (H3. "达成独立性" #:id "attaining-independence")
   (P "基于" (Ref "the-context-paradigm") ", 本节给出把局部保证推广到由交错组件构成的系统的"
      "条件. "
      (Ref "effect-independence") "定义这一条件, 即两个效应函数的" (Em "独立性")
      ": 一个的每个变换都与另一个的每个变换交换, 前向映射与产出的逆皆然. "
      (Ref "coeffect-commutativity") "随后把经上下文中介的效应函数的独立性归结为单个余效应上的"
      "交换性, 并用该交换性的见证来精化余效应, 与效应函数的见证相平行.")
   (H4. "效应独立性" #:id "effect-independence")
   (P "在效应自身的应用所产生的状态上撤销它, 是"
      (Ref "thm-16") "所涵盖的; 在其他任意状态上撤销它, 是本小节所涵盖的. 有两种情形需要后者. "
      "一个逆可能在后来的效应仍然存在时被运行, 从运行中的系统里移除一个组件就相当于此; "
      "一个序列也可能交错多个组件的效应, 每个组件持有自己效应的逆, 于是一个组件的逆被另一个"
      "组件的应用隔开. 在这两种情形中, 逆都会遇到一个已被外来效应改动过的状态, 而它是否仍然"
      "撤销它被构造来撤销的东西, 是一个交换的问题: 需要交换的是一个效应能执行的每个变换与另一个"
      "效应能执行的每个变换, 前向映射与产出的逆皆然. 单个累加器解决不了这两种情形中的任何一种, "
      $phi "是一个复合, 它以一种顺序一次性地运行它持有的所有逆.")
   (P "一个迭代器产生多个映射: 它能到达的每次迭代的前向映射, 以及每次迭代在每个上下文状态上"
      "产出的逆. 两个迭代器的交换关联的是这两个集合, 而非两个单独的映射, 下面的定义正是对这些"
      "集合作量化.")
   ((Definition #:id "def-40")
    "对迭代器" (&in $i $𝔍_Γ) ", 令" (Reach $i) "为包含" $i "且在延续下封闭的最小迭代器集合. "
    (Em "变换幺半群") (𝔐 $i) "是" Γ->Γ "中由" (Reach $i) "中每个迭代器的前向映射和产出的逆"
    "生成的子幺半群, " (𝔐 $i) "的" (Em "生成元") "是该生成集的元素:"
    (MBL "(38)"
         (Tab "right center left"
              (list (Reach $i) $:=
                    (Cap
                     (Set-of $S (&conj (&in $i $S)
                                       (∀ (&cm (&in $i^ $S) (&in $gamma Γ))
                                          (&=> (&= (app $i^ $gamma)
                                                   (tu0 $- $- (Just (&Prime $i))))
                                               (&in (&Prime $i) $S)))))))
              (list (𝔐 $i) $:=
                    (ang0 (&cup (Set-of (&compose $pr_1 $i^) (&in $i^ (Reach $i)))
                                (Set-of (app $pr_2 (app $i^ $gamma))
                                        (&cm (&in $i^ (Reach $i)) (&in $gamma Γ)))))))))
   (P "记" (app $len $i) "为" (&abs $C) "在由延续排序的链"
      (&sube $C (Reach $i)) "上的上确界. 通过"
      (Ref "effect-iterators") "的嵌入, 效应函数" $e "处的" (𝔐 $e) "由" $e "的前向映射连同"
      $e "产出的每个逆生成; 由序对" (&in (tu0 $f $g) $𝔗_Γ) "诱导的效应以" $f "和" $g "为"
      "生成元, 它在每个状态上产出的逆都是" $g ".")
   ((Lemma #:id "lem-41")
    "交换在生成元上即可判定, 且" $diamond "不扩大任何变换幺半群. 也就是说,"
    (Ol (Li "若" (𝔐 $e_1) "的每个生成元都与"
            (𝔐 $e_2) "的每个生成元交换, 则" (𝔐 $e_1) "的每个元素都与"
            (𝔐 $e_2) "的每个元素交换;")
        (Li (&sube (𝔐 (&diamond $e_1 $e_2)) (ang0 (&cup (𝔐 $e_1) (𝔐 $e_2)))) ".")))
   ((proof)
    (Ol (Li "与" (𝔐 $e_2) "的每个生成元交换的映射构成"
            Γ->Γ "的一个子幺半群, 因为" (Id Γ) "属于其中, 并且当" $f
            "和" $f^ "属于其中时" (&compose $f $f^) "也属于其中. 由假设, 该子幺半群包含" (𝔐 $e_1)
            "的生成元, 从而包含" (𝔐 $e_1) ". 固定" (&in $f (𝔐 $e_1))
            ", 与" $f "交换的映射同样构成一个子幺半群, 它包含"
            (𝔐 $e_2) "的生成元, 从而包含" (𝔐 $e_2) ".")
        (Li "由" (Ref "def-9") ", " (&diamond $e_1 $e_2) "的前向映射是"
            (&compose (@compose $pr_1 $e_1) (@compose $pr_1 $e_2))
            ", 它在任意状态上产出的逆是" (&compose $s $t) ", 其中" $s
            "由" $e_2 "产出, " $t "由" $e_1 "产出. 因此"
            (𝔐 (&diamond $e_1 $e_2)) "的每个生成元都是两者生成元的复合.")))
   ((Definition #:id "def-42")
    "迭代器" (&in (&cm $i $j) $𝔍_Γ) "是" (Em "独立的") ", 若"
    (Ol (Li "一个的每个变换都与另一个的每个变换交换,"
            (MBL "(39)" (∀ (&cm (&in $f (𝔐 $i)) (&in $g (𝔐 $j)))
                           (&= (&compose $f $g) (&compose $g $f)))))
        (Li "任一个的变换都不扰动另一个所产出的东西, 逆与延续皆然,"
            (MBL "(40)" (∀ (&cm (&in $i^ (Reach $i)) (&in $g (𝔐 $j)) (&in $gamma Γ))
                           (&= (app $pr_23 (app $i^ (app $g $gamma)))
                               (app $pr_23 (app $i^ $gamma)))))
            "并且交换" $i "和" $j "后亦然."))
    "族" (_ (par0 (_ $i $l)) (&in $l $L)) "是" (Em "两两独立的")
    ", 若对每个" (&!= $l $l^) ", " (_ $i $l) "与" (_ $i $l^) "都独立. "
    "一个族可以重复某个迭代器, 而认定一个迭代器与自身独立, 就是认定"
    (𝔐 $i) "是交换的.")
   (P "通过" (Ref "effect-iterators")
      "的嵌入在效应函数上解读时, 条款(2)只比较逆, 因为延续在每个状态上都是" $Nothing
      ", 下面的结果是在效应函数上给出的; " (Ref "a-calculus-of-dynamic-composition")
      "则在迭代器本身上应用该定义. 对于由序对"
      (tu0 $f_1 $g_1) "和" (tu0 $f_2 $g_2) "诱导的效应, 由" (Ref "lem-41")
      "(1), 条款(1)就是四对" (&cm $f_1 $f_2) "; " (&cm $g_1 $g_2) "; "
      (&cm $f_1 $g_2) "; " (&cm $g_1 $f_2) "的交换, 而条款(2)直接成立, 因为诱导的"
      "效应在每个状态上产出同一个逆. 在" $diamond
      "下的交换是另一个性质. " (&= (&diamond $e_1 $e_2) (&diamond $e_2 $e_1))
      "所等同的, 是两种顺序的复合前向映射彼此相等, 以及两种顺序的复合逆彼此相等, "
      "其中每个逆都在其自身应用所产生的状态上进入复合; 而独立性关联的是一个效应的每个变换"
      "与另一个效应的每个变换, 包括一个前向映射与一个外来的逆配对的情形.")
   (P "在独立性之下, 一个逆可以在后来的效应已经改动过的状态上运行, 而它在那里撤回的恰是"
      "它自己的贡献, 别无其他, 无论逆以何种顺序应用:")
   ((Theorem #:id "thm-43")
    "令" (&in (&cm $e_1 $..c $e_n) $𝔈*_Γ) "两两独立, 并从"
    $gamma_0 "起依次应用, 令每个" $g_i "为" $e_i "在其被应用处产出的逆. "
    "在该序列到达的状态上, 以" (cur0 (&cm $1 $..c $n)) "的任一置换的顺序应用这" $n
    "个逆, 会到达" $gamma_0 ".")
   ((proof)
    "记" (&:= $f_i (&compose $pr_1 $e_i)) ", 令"
    (&:= $delta_i (app $f_i (_ $delta (&- $i $1)))) ", 其中" (&:= $delta_0 $gamma_0)
    ", 从而" (&= $g_i (app $pr_2 (app $e_i (_ $delta (&- $i $1))))) ". 固定" $j
    "并记" (&:= (_prime $delta $i)
                (app (@compose $f_i $..c (_ $f (&+ $j $1))) (_ $delta (&- $j $1))))
    "为省略" $e_j "后序列的状态, 从而"
    (&= (_prime $delta $j) (_ $delta (&- $j $1))) ". 对每个满足" (&<= $j $u $n) "的" $u
    ", 以下两个断言成立."
    (P "(1) " (&= $delta_u (app $f_j (_prime $delta $u))) "且"
       (&= (app $g_j $delta_u) (_prime $delta $u)) ". 第一个等式对"
       $u "归纳: 在" (&= $u $j) "时它为" (&= $delta_j (app $f_j (_ $delta (&- $j $1))))
       ", 这正是" $delta_j "的定义; 对于归纳步, "
       (&= (_ $delta (&+ $u $1)) (app (_ $f (&+ $u $1)) $delta_u)
           (app (_ $f (&+ $u $1)) (app $f_j (_prime $delta $u)))
           (app $f_j (app (_ $f (&+ $u $1)) (_prime $delta $u)))
           (app $f_j (_prime $delta (&+ $u $1))))
       ", 其中中间的等号是" (Ref "def-42") "的条款(1)应用于"
       (_ $e (&+ $u $1)) "和" $e_j ", 由于"
       (&> (&+ $u $1) $j) ", 它们是族中不同的效应. 对于第二个等式, 条款(1)把" $g_j
       "穿过在" $e_j "之后应用的前向映射移到外面, 留下" $e_j
       "的见证在它成立的那一个状态上使用:"
       (MB (&= (app $g_j $delta_u)
               (app (@compose $g_j $f_u $..c (_ $f (&+ $j $1))) $delta_j)
               (app (@compose $f_u $..c (_ $f (&+ $j $1)))
                    (app $g_j (app $f_j (_ $delta (&- $j $1)))))
               (_prime $delta $u)))
       "最后一个等号依赖于"
       (&= (app $g_j (app $f_j (_ $delta (&- $j $1)))) (_ $delta (&- $j $1)))
       ", 这正是" (Ref "def-8") "要求" $e_j "在"
       (_ $delta (&- $j $1)) "处具有的见证.")
    (P "(2) 每个满足" (&> $i $j) "的" $e_i "在" (_prime $delta (&- $i $1))
       "处产出的逆, 与它在" (_ $delta (&- $i $1)) "处产出的逆" $g_i "相同: 由(1), 状态"
       (_ $delta (&- $i $1)) "就是" (app $f_j (_prime $delta (&- $i $1))) ", 并且"
       (&in $f_j (𝔐 $e_j)) ", 所以" (Ref "def-42") "对" $e_i "和" $e_j
       "的条款(2)给出" (&= (app $pr_2 (app $e_i (app $f_j (_prime $delta (&- $i $1)))))
                           (app $pr_2 (app $e_i (_prime $delta (&- $i $1))))) ".")
    "定理由对" $n "的向下归纳得出. 设该置换以"
    $j "开头. 由(1), 在" $delta_n "处应用" $g_j "会到达" (_prime $delta $n)
    ", 即省略" $e_j "后的序列所到达的状态; 由(2), 其余效应在那里产出的逆正是手头的"
    $g_i ". 该序列作为子族是两两独立的, 因此归纳假设适用于它以及置换的其余部分; "
    "空序列到达" $gamma_0 ".")
   (P (Ref "temporal-composability") "把这一结论推广到整个系统的迹, 其中其他纤维的步骤"
      "介于一个效应与其撤销之间.")
   (H4. "余效应交换性" #:id "coeffect-commutativity")
   (P (Ref "def-42") "所要求的交换, 由"
      (Ref "lem-38") "是在" $simeq "意义下解读的, 产出的延续则按" (Ref "def-34")
      "比较两个迭代器的方式来比较; 正是这样解读才使它能够达成: 两个操作可以留下被"
      (_ $simeq $k) "等同的值, 而仍算作交换. 对两个操作, 它比对其提升所诱导的效应函数"
      "多要求一件事, 因为操作还会产出一个结果.")
   ((Definition #:id "def-44")
    "操作" $a "和" $a^ "是" (Em "独立的") ", 若它们的提升在每一对参数上都作为效应函数"
    "独立 (" (Ref "def-42") "), 并且任一个的变换都不扰动另一个产出的结果:"
    (MBL "(41)" (∀ (&cm (&: $x $X_a) (&in $g (𝔐 (^ $a (: $prime Σ)))) (&in $sigma Σ))
                   (&= (app (_ $pr $3) (app (app (Lift $a) $x) (app $g $sigma)))
                       (app (_ $pr $3) (app (app (Lift $a) $x) $sigma)))))
    "并且交换" $a "和" $a^ "后亦然; 这里记" (𝔐 (Lift $a))
    "为由各参数上的提升"
    (app (Lift $a) $x) "的前向映射和产出的逆生成的子幺半群, 正如" (Ref "def-40") "生成"
    $M:fraktur "那样. 键" $k "是" (Em "交换的") ", 若" (A_ $k)
    "的任意两个操作都独立, 操作也被认定与自身独立.")
   (P "在不同的键之间, 该条件直接成立.")
   ((Theorem #:id "thm-45")
    "不同键上的操作是独立的.")
   ((proof)
    "设" $a "属于" (A_ $k) ", " $a^ "属于" (A_ $k^) ", 且" (&!= $k $k^)
    ". 由" (Ref "def-29") ", " (𝔐 (Lift $a)) "的每个生成元都形如"
    (&\|-> $sigma (Upd $sigma $k (app $u (app $sigma $k)))) ", 其中" $u "是"
    (V_ $k) "上的映射, 因为它要么是前向映射的提升, 要么是产出的逆的提升; "
    $a^ "在" $k^ "处同理. 两个这样的映射交换, 因为每个只读写一个键, 而两个键不同; "
    (Ref "lem-41") "(1)把交换从生成元推广到两个幺半群. 对于第二个条件, "
    (Lift $a) "在" $sigma "处产出的东西, 逆与结果皆然, 由"
    (app $sigma $k) "决定, 而" (𝔐 (^ $a (: $prime Σ)))
    "的每个生成元都使它保持原样.")
   (P "因此该条件取决于同一个键上的操作对, 而它们的独立性的证明被做成余效应本身的一个"
      "组成部分, 正如逆能撤销的证明是效应函数的组成部分 (" (Ref "def-8") "):")
   ((Definition #:id "def-46")
    "在" $k "处的余效应 (" (Ref "def-29") ") 是" (Em "被见证的") ", 若它携带" $k
    "是交换的 (" (Ref "def-44") ") 这一事实的证明, 作为" (V_ $k) "和" (A_ $k)
    "之外的第三个组成部分.")
   (P "这两个见证是平行的: 每个都证明其消费者原本不得不假设的条件, 在那里是返回的逆能撤销, "
      "在这里是操作交换; 并且每个都在定义被写下的地方提供, 而不是在被使用的地方检查. 由"
      (Ref "thm-45") ", 该证明只涉及"
      $k "的操作, 所以这一义务落在提供该键的组件上, 而不落在任何消费它的组件上; "
      "下面的例子说明如何履行它. 从此以后, 每个余效应都是被见证的, "
      (Ref "a-calculus-of-dynamic-composition") "也这样解读" $K "的每个键.")
   (P "值为条目表的键, 当每次注册都占用一个自己的条目时是交换的, 路由或事件监听器的注册是"
      "代表性的情形. 该操作为它添加的条目取一个标识符, 它产出的逆移除该条目, 所以两次注册"
      "无论注册什么, 都指名两个不同的条目: 两种顺序都留下一张对每个测试回答都相同的表, "
      "并且任一次注册都可以在另一次保留时被撤回. 复制数据类型正是按这一条件设计的, 也正是"
      "出于这个原因给每次添加附上唯一的标签, 而添加和移除只指名裸元素的集合不具备这样的"
      "性质 " (Cites "43") ". 值为有序链的键不是交换的, 因为插在另一个中间件之前的中间件"
      "看到的是不同的请求, 而且两种顺序都不能在不扰动另一个的情况下被撤回.")
   (P "开头例子中的分配器依其接口公开的内容而一分为二. 若它分发的句柄不被该键的任何操作"
      "比较, 就没有测试能观察到它们, 所以" (_ $simeq $k) "在句柄重命名的意义下关联两个堆, "
      "分配是交换的; 重命名是操作所尊重的等价关系, 由"
      (Ref "lem-32") "(2)包含于" (_ $simeq $k) ", 这也是CompCert关联程序与其翻译的"
      "内存状态的方式 " (Cites "44") ". 若地址是按相等比较的结果, 再一次分配的结果就会"
      "区分两种分配顺序, 该键就不是交换的. POSIX在它自己的分配器之间划出同样的界线: "
      (Code "mmap") "可以返回任何未使用的地址, " (Code "creat") "可以分配任何未使用的"
      "inode, 而" (Code "open")
      "被要求返回最小的可用描述符, 正是这一要求本身阻止了两次描述符分配交换 "
      (Cites "45") ".")
   (P (Ref "def-31") "把这些划分中的每一个都变成一个设计选择. "
      (_ $simeq $k) "是在" $k
      "的操作所生成的测试下的不可区分性, 所以公开较少结果的接口容许较少的测试, 从而使该"
      "关系变粗, 而扣留调用者不需要的结果, 可以把一个键从划分的一边带到另一边. "
      "可伸缩交换性规则在POSIX接口上采取同样的做法, 并把交换性解读为通过接口的不可区分性, "
      "而非内部状态的相等 " (Cites "45") ".")
   (P "两个经上下文中介的迭代器 (" (Ref "def-30")
      ") 的独立性只取决于它们的键:")
   ((Theorem #:id "thm-47")
    "令" (&in $i_1 (appl $𝔍^A_Σ $S_1 $P_1)) "且" (&in $i_2 (appl $𝔍^A_Σ $S_2 $P_2))
    ", 满足" (&= (&cap $P_1 $S_2) (&cap $P_2 $S_1) $empty) ", 并令两者的操作都出现于"
    "其上的每个键都是交换的 (" (Ref "def-44") "). 则" $i_1 "与" $i_2
    "是独立的 (" (Ref "def-42") ").")
   ((proof)
    (Reach (_ $i $l)) "所包含的每个迭代器要么是单位, 要么是一个阶段, 其前向映射与产出的逆"
    "就是其头部所执行的操作或" $set "的组成部分, 所以"
    (𝔐 (_ $i $l)) "的生成元属于" (_ $i $l) "中出现的阶段的生成元, 再加上" (_ $id Σ) "."
    (P "对于" (Ref "def-42") "的条款(1), 由" (Ref "lem-41")
       "(1), 只需这些生成元两两交换. 每个生成元都是" (Em "键局部的")
       ": 它只由一个键处的绑定定义 (包括其存在与否), 也只写这一个绑定, 因为它要么是操作的"
       "前向映射或其产出的逆的提升 (" (Ref "def-29") "), 要么是提供阶段所作的扩展, "
       "要么是它产出的限制 (" (Ref "def-20") "). 不同键上的两个键局部映射交换, 因为每个"
       "都使另一个读写的内容保持原样. 这就解决了每一对涉及提供阶段生成元的情形, 因为其键"
       "属于某个" (_ $P $l) ", 从而由假设位于另一成员的所有键之外; 也解决了不同键上的"
       "每一对操作生成元, 这就是" (Ref "thm-45")
       "; 同一个键上的一对操作生成元则由该键的交换性涵盖.")
    "对于条款(2), 取" (&in $i^ (Reach $i_1)) ", " (&in $g (𝔐 $i_2)) "以及"
    (&in $sigma Σ) ". 单位处处产出" (tu0 (_ $id Σ) $Nothing) ". 在" (&in $k $P_1)
    "处的提供阶段, 无论状态如何, 都产出" $k "处的限制及其唯一的延续, 并且它在"
    $sigma "和" (app $g $sigma) "处同样有定义, 因为其前提条件读取的是" $k
    "的存在与否, 而" (𝔐 $i_2) "的每个生成元都使之保持原样. 在" (&in $k $S_1)
    "处的操作阶段产出" (app (Lift $a) $x) "在" (app $sigma $k) "处产出的东西, 即逆与"
    "结果; 若" $k "处没有" $i_2 "的操作出现, 则" (𝔐 $i_2) "的生成元使"
    (app $sigma $k) "保持原样; 若有, 则由假设该键是交换的, 而其操作的独立性逐个应用于"
    $g "的生成元, 就在" (app $g $sigma)
    "处产出同样的逆和同样的结果. 相等的结果选取同一个延续, 所以产出一致.")
   (P "由于每个余效应都是被见证的, " (Ref "thm-47")
      "的交换性假设在每个键上都已提供 (" (Ref "def-46") "), 对一对迭代器只剩下不相交性"
      (&= (&cap $P_1 $S_2) (&cap $P_2 $S_1) $empty) "需要检查; "
      (Ref "a-calculus-of-dynamic-composition") "从两个组件的声明中读出这一不相交性.")
   (P "组件的效应函数是经上下文中介的迭代器沿余效应投影 (" (Ref "def-56")
      ") 的提升, 而独立性可以传递到这一提升, 因为它的变换只移动该投影. "
      (Ref "effect-independence") "留下未决的假设就以这种方式得到满足: 每个余效应的见证"
      "提供了" (Ref "thm-47") "所消耗的交换性, 随之得到的是由组件构成的整个系统的时间"
      "可组合性.")
   (P "这一分解所划分的, 是计算中交换的部分与对顺序敏感的部分. 交换的部分由效应承担: "
      "组件按其任务所需的任意顺序执行它们, " (Ref "thm-43")
      "则按系统方便的任意顺序撤销它们, 任何两个组件都不相互约束. 对顺序敏感的部分由余效应"
      "承担, 因为操作不交换的键, 正是其顺序必须从效应之外强加的键, 而有两处可以强加它. "
      "在一个组件内部, 由累加器强加, 无论效应如何, 都以LIFO顺序撤销 ("
      (Ref "thm-16") "). 在组件之间, 由声明的余效应强加, 一个组件提供另一个组件所声明的"
      "东西, 而提供先于该声明的满足 (" (Ref "specification-and-notification")
      "). 可组合性因此是以组件而非单个效应为粒度获得的, 这正是"
      (Ref "a-calculus-of-dynamic-composition") "所处理的尺度.")
   (P "该定理的一个局限值得指出, 它正是本节开头所依据的假设: 把每个共享位置绑定在一个键上, "
      "是该范式的纪律, 而不是构造的性质, 所以系统无法具体化为余效应的位置, 位于"
      (Ref "system-boundary") "的边界之外, 也随之位于该定理之外.")
   (H2. "动态组合的演算" #:id "a-calculus-of-dynamic-composition")
   (P "本章为" (Ref "revertible-effects-and-reactive-coeffects")
      "的理论给出一个操作语义. 它把运行中的系统分解为" (Em "组件")
      ", 每个组件是由余效应规约, 提供和被见证的效应函数组成的三元组. 组件的实例化是"
      (Em "纤维") ", 演算提供推动它们的规则: 编排规则, 编排者借此插入纤维并使之退役; "
      "以及生命周期规则, 系统借此自发地激活和停用它们. 元理论随后以全局形式确立时间可组合性"
      "和空间可组合性, 即"
      (Ref "revertible-effects-and-reactive-coeffects") "对单个组件读出的保证, 对任意"
      "交错中的每个纤维都成立.")
   (H3. "组件与纤维" #:id "components-and-fibers")
   (P "本节确定规则所作用的对象: " (Em "组件") "; "
      (Em "纤维") ", 即组件的一个实例化, 带有自己的生命周期状态; "
      "以及" (Em "注册表") ", 它持有状态所携带的纤维, 余效应上下文就从中读出.")
   (P (B "组件.") " 组件以三元组给出, 其余效应一侧分为它从环境读取的东西和它向环境"
      "提供的东西.")
   ((Definition #:id "def-48")
    "在同时携带效应和余效应的上下文" Γ " ("
    (Ref "def-28") ") 上的" (Em "组件") "定义为:"
    (MBL "(42)" (&:= $ℭ_Γ (&c* (Typed $d $𝔇_Γ) (Typed $p $𝔓_Γ) (I^ (&cup $d $p)))))
    "表示三元组" (tu0 $d $p $e) ", 其中:"
    (Ul (Li (&: $d $𝔇_Γ) "是" (Ref "def-21")
            "的余效应规约, 声明从环境所需的依赖;")
        (Li (&: $p (&:= $𝔓_Γ (app $Set $K))) "是" (Em "余效应提供")
            ", 声明组件可以提供的余效应键, 并且"
            $p "之外的任何键都不是其效应函数会在其上安装绑定的键;")
        (Li (&: $e (I^ (&cup $d $p))) "是被见证的效应函数, 即一个在"
            (_ $simeq (&cup $d $p)) "意义下 (" (Ref "def-37") ") 被见证的效应迭代器 ("
            (Ref "def-17") "), 定义组件激活时所贡献的效应以及撤回它们的逆; 普通的效应函数"
            "通过" (Ref "effect-iterators") "的嵌入进入."))
    "下标始终取在" Γ "上, 余效应上下文是其投影之一 (" (Ref "def-28") "), 所以"
    (Ref "def-21") "的" $𝔇_Σ "在这里写作" $𝔇_Γ ".")
   (P (B "纤维.") " 一个组件可以被实例化多次, 每个实例化都随时间被激活和停用, 带有自己的"
      "生命周期状态. 我们把这样的实例化称为" (Em "纤维") ". 纤维记录产生它的组件, 它在其下"
      "被实例化的纤维, 它提供的余效应, 以及它处在生命周期的哪个阶段.")
   ((Definition #:id "def-49")
    "固定纤维名的集合" $N:fraktur ". 实例化组件" (&in (tu0 $d $p $e) $ℭ_Γ) "的"
    (Em "纤维") "是一个元组"
    (Fib $d $p $e $pi $sigma $tau $theta) ", 其中"
    (Ul (Li (&: $d $𝔇_Γ) ", " (&: $p $𝔓_Γ) "和" (&: $e (I^ (&cup $d $p)))
            "是" (Ref "def-48") "的余效应规约, 提供和效应函数;")
        (Li (&: $pi (&cup $N:fraktur (cur0 $root))) "是" (Em "父纤维")
            ", 即本纤维在其下被实例化的纤维, 或根标记" $root ";")
        (Li (&: $sigma Σ) "是纤维自己的余效应表 (" (Ref "def-19")
            "), 在激活之前为空, 并在其效应运行时由效应写入;")
        (Li (&: $tau (cur0 (&cm $bottom $top))) "是" (Em "退役") "标志, 在新纤维中为"
            $bottom ", 编排者使该纤维退役后为" $top ";")
        (Li (&: $theta $Θ_Γ) "是" (Em "生命周期状态") ":"
            (MBL "(43)" (&:= $Θ_Γ (&\| $Inactive (Reloading $i $g $omega)
                                       (Active $g $omega) (Unloading $g $omega))))
            "其中" (&: $i (I^ (&cup $d $p))) "是剩余的效应迭代器, "
            (&: $g Γ->Γ) "是目前为止构造的累加器, " (&: $omega (&-> $d $N:fraktur))
            "是" (Em "已提交视图") "."))
    "纤维是" (Em "已安装的") ", 若其生命周期状态携带一个累加器和一个已提交视图:"
    (MBL "(44)" (&:= (Named $installed $n $gamma) (&!= $theta_n $Inactive)))
    "已安装的纤维" (Em "把" $k "解析为" $m) ", 若"
    (&= (app $omega_n $k) $m) ".")
   (P (Em "转移") "是把纤维从一个生命周期状态移到另一个的东西, 在两次转移之间, 纤维停留在"
      "两个" (Em "稳定") "状态之一, "
      $Inactive "或" $Active ", 在前者不贡献任何东西, 在后者贡献其效应. 转移沿两个方向"
      "之一进行: " (Em "激活")
      "执行" $e ", 在上下文上累积副作用; "
      (Em "停用") "应用累加器来恢复上下文. 在真实的运行时中, 转移分布在一段时间区间上, "
      "而不是一步完成, 所以每个方向都有自己的状态, 供纤维在转移运行期间占据: 激活是"
      $Reloading ", 停用是" $Unloading ". 已提交视图"
      $omega "把纤维声明的每个键映到在转移提交时提供该键的纤维的名字. "
      (Ref "the-calculus") "把这四个状态画成一个状态机 (图1), 并给出其边上的规则.")
   (P (B "注册表.") " 状态以名字持有其纤维, 纤维的身份和" (Ref "reactive-coeffects")
      "的余效应上下文都从这一安排中读出.")
   ((Definition #:id "def-50")
    "记" $𝔉_Γ "为" Γ "上的纤维的集合. 状态" (&in $gamma Γ)
    "携带一个" (Em "注册表")
    (MBL "(45)" (&: $F_γ (&p-> $N:fraktur $𝔉_Γ)))
    "即一个有限部分函数, 其父指针构成以" $root
    "为根的树, 再加上" Γ "中不被任何纤维的" $sigma "所指名的其他内容. 我们记"
    (app $gamma $n) "为" (app $F_γ $n) ", 并在状态清楚时, 以下标" $n "简写"
    (app $gamma $n) "的字段, 于是"
    (&cm $d_n $p_n $e_n (_n $pi) $sigma_n $tau_n $theta_n) "是"
    (Ref "def-49") "的字段, " (&cm $g_n $omega_n) "是"
    $theta_n "所携带的累加器和已提交视图; " (&cm (Upd $gamma $theta_n $theta^) (Upd $gamma $n (ang0 $..c)))
    "和" (&\\ $gamma $n) "分别是与" $gamma "相差一个字段, 一个纤维, 以及一个纤维是否"
    "存在的状态.")
   (P "纤维的名字赋予它一个在其自身变化中保持不变的身份: 下面的每条规则都改写一个纤维的"
      "生命周期状态而不动其他纤维, 所以规则必须说明是哪一个; 并且有两个字段指称纤维而非"
      "描述纤维, 即父纤维" $pi "和已提交视图" $omega ". 名字是原子: 没有规则计算名字, "
      "检查其结构, 或以相等之外的任何关系关联两个名字, 引入一个纤维只是取一个尚未使用的"
      "名字. 这是动态创建的局部名字的纪律 " (Cites "40") ", 在这里用于纤维的身份.")
   (P "每个纤维拥有一张表, 意味着余效应上下文是导出的而非存储的: 它是活跃的纤维共同提供的"
      "东西."
      (MBL "(46)" (&:= (_ $sigma $gamma)
                       (Cup (Set-of $sigma_m (&cm (&in $m (Dom $F_γ))
                                                     (&= (_m $theta) (Active $- $-))))))))
   (P "该并集是良定义的, 因为纤维自己的表只持有其提供中的键, "
      (&sube (Dom $sigma_n) $p_n) " (" (Ref "def-48") "), 而不同纤维的提供是不相交的, "
      "因为O-Insert不接纳提供与已有提供相交的纤维 (" (Ref "orchestration")
      "), 所以每个" (&in $k (Dom (_ $sigma $gamma)))
      "恰好位于一个" $Active "纤维的表中, 我们把这个纤维的名字写作"
      (&in (Named $provider $k $gamma) $N:fraktur) ", 并称之为" $k "的" (Em "提供者")
      ". 因此每个键只有一个可能的提供者, 由提供而不是由状态确定. 没有规则直接写表: "
      "纤维所提供的绑定是它自己的效应函数所执行的提供阶段, 这些绑定落在" $sigma_n
      "中, 因而已经是" $e_n "所返回状态的一部分, 并随累加器再次离开; 它在声明的键上执行的"
      "操作作用于其提供者的表所持有的值 (" (Ref "def-56") "). 效应函数由这样的阶段构建, "
      "别无其他, 所以没有键绑定的位置就是没有纤维触及的位置.")
   (P "并集所依赖的不相交性, 是本章与"
      (Ref "isolation-and-interception") "分道扬镳之处, 它简化的是形式化, 而不是它所建模的"
      "系统. " (Ref "def-24") "的隔离让一个键通过域表来解析, 从而两个纤维可以在不同的域中"
      "提供同一个键; 携带域的演算会把不相交性放宽为域内的不相交性, 并相对于声明某键的纤维"
      "所在的域来解析该声明的键 ("
      (Ref "extensions") "给出这种解读). 我们转而在一个共享的域中解读每个键, 而想要一个键"
      "有多个提供者的系统还有两条途径: 域, 以及" (Ref "service-multiplexing")
      "的代理, 即由一个纤维提供该键, 并在向它注册的实现之间分派. 在演算内部, 不相交性限制了"
      "一个组件可以被实例化的次数: 提供非空的组件一次只有一个纤维, 所以下面的多次实例化都是"
      "不提供任何东西的组件的实例化, 这是只消费, 或者只实例化其他组件的组件的常见情形.")
   (P "有了" (_ $sigma $gamma) ", "
      (Ref "specification-and-notification") "的满足关系可以原样适用, " (&models $gamma $d)
      "是" (&models (_ $sigma $gamma) $d) "的简写. 一个键位于"
      (Dom (_ $sigma $gamma)) "中, 当且仅当某个" $Active "纤维已经安装了它, 因为其提供是"
      "它可以安装的键, 而非它已经安装的键, 所以"
      (&models $gamma $d) "已经要求每个声明的键都有一个" $Active
      "提供者. 只对" $Active "纤维取并集, 正是让纤维能够在撤回任何东西之前就停止提供的"
      "原因, " (Ref "lifecycle")
      "将其转化为排序纪律; 它也确定了进行中的转移如何读取: 处于"
      $Reloading "或" $Unloading "的纤维通过它持有的" $omega
      "读取其余效应, 而自己不提供任何余效应, 所以它的转移已经写入的键, 还不是依赖者可以"
      "据以激活的键.")
   (P (Ref "def-48") "的两个声明是同一个"
      (Em "接口") "的两个方向, " $d "是组件从环境读取的东西, " $p
      "是它向环境写入的东西, 而效应函数类型上的上标持有对该接口的见证. 纤维无论其绑定是否"
      "被公开都持有它们, 所以读取见证所用的投影是对同一批表的第二种解读.")
   ((Definition #:id "def-51")
    "记"
    (MBL "(47)" (&:= (_^ $sigma $gamma $S)
                     (Cup (Set-of (Restr $sigma_m $S) (&in $m (Dom $F_γ))))))
    "为注册表在键集" (&sube $S $K) "上记录的绑定, 取遍每个纤维, 而不仅仅是"
    $Active "纤维; 提供的不相交性使之成为函数, 而" (_ $sigma $gamma) "是"
    (_^ $sigma $gamma $K) "在" $Active "纤维上的限制. 这就是本节中" (Ref "def-33")
    "始终在其上解读的余效应投影, 于是" (Sim $S $gamma $delta) "就是"
    (&simeq (_^ $sigma $gamma $S) (_^ $sigma $delta $S)) ", 而" (I^ $S) " ("
    (Ref "def-37") ") 就是在这些键上被见证的效应函数.")
   (P "两个声明的键都是从表中读出的, 而不是从"
      (_ $sigma $gamma) "中, 原因在于见证条件: 转移已写入的绑定在纤维成为" $Active
      "之前就留在纤维的表中, 而该绑定正是逆被要求移除的东西, 所以读取见证所用的投影, "
      "无论纤维的生命周期处于何处, 都必须持有它. 同样的解读使该关系保持在控制字段无法移动它"
      "的地方: 对生命周期状态的写入可以在所有绑定保持原样的情况下把一张表移入或移出"
      (_ $sigma $gamma) ", 而" (_^ $sigma $gamma $S) "只在某个绑定移动时才移动. "
      "见证因此被要求恢复的, 是这两个声明, 别无其他.")
   (H3. "演算" #:id "the-calculus")
   (P "本节给出演算: 九条规则, 生成两个关系. " (Em "编排") "规则以O-为前缀, 写作" (&=> $gamma $delta)
      ", 是编排者可以执行的动作; 其前提说明的是该动作何时合法, 而不是何时发生. "
      (Em "生命周期") "规则以L-为前缀, 写作" (&--> $gamma $delta)
      ", 是系统在其前提成立时无需提示便会采取的一步. 一个步骤序列交错这两种规则. "
      "九条规则中有八条位于图1的边上; O-Retire只写入退役标志, 并且在每个生命周期状态下都适用, "
      "因此它在四个节点上都会是自环, 图中将其省略.")
   lifecycle.svg
   (FigCaption "图1 | 组件生命周期, 其中空节点表示不在注册表中的纤维")
   (H4. "编排" #:id "orchestration")
   (P "插入和退役是仅有的外部输入: 编排者请求某个纤维存在或不再存在, "
      "而从不直接设置其生命周期状态.")
   (Rules
    (Rule "O-Insert"
          (&!in $n (Dom $F_γ)) (&in $pi (&cup (Dom $F_γ) (cur0 $root))) (&in (tu0 $d $p $e) $ℭ_Γ)
          (∀ (&in $m (Dom $F_γ)) (&= (&cap $p $p_m) $empty))
          (&=> $gamma (Upd $gamma $n (Fib $d $p $e $pi $empty $bottom $Inactive))))
    (Rule "O-Retire"
          (&in $n (Dom $F_γ))
          (&=> $gamma (Upd $gamma $tau_n $top)))
    (Rule "O-Remove"
          (&= $tau_n $top) (&= $theta_n $Inactive) (&= $sigma_n $empty)
          (∀ $m (&!= (_m $pi) $n))
          (&=> $gamma (&\\ $gamma $n))))
   (P "O-Retire不以纤维的状态为条件, 因为退役是一个请求, 而执行它的是生命周期规则. "
      "退役与移除分开也是出于同样的原因: 一个仍处于" $Active "的已退役纤维必须先被停用, "
      "过早移除它会丢弃累加器并造成泄漏. 前提"
      (∀ $m (&!= (_m $pi) $n)) "通过先移除子组件再移除其父组件来保持树的良构, 而"
      (&= $sigma_n $empty) "只接纳不持有任何绑定的条目, 使得移除不会丢弃任何绑定: "
      "停用会让条目处于这种状态 (" (Ref "cor-69") "), 而正是这一点让" (Ref "thm-68")
      "可以把移除算作对表没有改变. O-Insert的最后一个前提是施加单一来源纪律的地方: "
      "一个键只有一个可能的提供者, 因为编排者不能接纳第二个声明它的组件.")
   (P (B "实例化.") " 组件可以在安装其效应时实例化另一个组件, "
      "插件宿主在一个插件加载它自己的插件时做的就是这件事. "
      "到目前为止的规则把注册表完全交给编排规则, 所以这样的实例化无处发生. "
      "一个原语为它提供了发生之处.")
   ((Definition #:id "def-52")
    $e_n "的一次迭代可以" (Em "实例化") "一个组件"
    (&in (tu0 $d $p $e) $ℭ_Γ) ". 它不取状态映射, 而是取该组件在"
    (&= $pi $n) "下的O-Insert, 并产出如此实例化的纤维的O-Retire作为其逆. "
    "该规则在O-Insert的新鲜性前提的约束下选取名字, 并把它交给效应函数.")
   (P "逆是退役而不是移除, 原因在于逆必须在它被到达的任何地方都能应用. "
      "O-Remove带有前提, 因此由它构建的逆可能无法应用: 子组件仍处于" $Active
      "的父组件无法运行其累加器, 而且没有规则会移动该子组件, 因为" (Ref "def-53")
      "不读取纤维树. O-Retire唯一的前提是" (&in $n (Dom $F_γ)) ". "
      "它在进行实例化时的状态上留下的条目是已退役的, 处于" $Inactive ", 并持有一个空表, "
      "这正是" (Ref "lem-62") "的残留条目: 它与该纤维不存在的情形只在控制字段上不同, "
      "而没有规则能区分这两者.")
   (P "退役一个子组件会设置" $tau ", 从而使其目标视图变为" $bottom
      ", 之后普通的规则会把它带回" $Inactive ". 父组件不必等待, 因为O-Retire是无条件的, "
      "所以无论子组件是否已经离开, L-Unload都适用于父组件. 孙组件是逐层到达的, "
      "由子组件自己的累加器退役子组件所实例化的东西. " (Ref "thm-73") "同时涵盖了这一级联, "
      "以及" (Ref "lifecycle") "的守卫沿余效应施加的级联.")
   (H4. "生命周期" #:id "lifecycle")
   (P "六条生命周期规则按它们移动纤维的方向划分: 激活把纤维带向它尚未持有的目标视图, "
      "停用把纤维带离一个已不再是其目标的已提交视图.")
   (P (B "目标视图.") " 规则把每个纤维与一个" (Em "目标")
      "比较, 即它是否应当运行, 以及应当针对其依赖的哪一种解析运行. "
      "目标不是纤维自身的性质, 因为纤维声明的键是针对整个状态解析的, "
      "所以它是关于该状态的谓词.")
   ((Definition #:id "def-53")
    $n "在" $gamma "处的" (Em "目标视图") "把每个声明的键映射到其"
    "提供者, 因此是一个全映射" (&-> $d_n $N:fraktur) ", 而当" $n "根本不应运行时, 它是"
    $bottom ":"
    (MBL "(48)" (&:= (Named $target $n $gamma)
                     (Cases (list $bottom (If (&disj $tau_n (&neg (@models $gamma $d_n)))))
                            (list (&\|-> (@in $k $d_n) (Named $provider $k $gamma))
                                  (Mtext "否则"))))))
   (P "当每个纤维都已稳定在其目标视图, 没有转移仍在进行时, 状态是" (Em "静止的") ":"
      (MBL "(49)" (&:= (app $quiet $gamma)
                       (∀ (&in $n (Dom $F_γ))
                          (Cases (list (&= (Named $target $n $gamma) $bottom)
                                       (If (&= $theta_n $Inactive)))
                                 (list (&= (Named $target $n $gamma) $omega_n)
                                       (If (&= $theta_n (Active $- $omega_n))))
                                 (list $bottom (Mtext "否则")))))))
   (P "目标只响应两样东西, 不响应其他任何东西: 退役, 经由" $tau_n
      "; 以及余效应解析, 经由" (&models $gamma $d_n) "和"
      (_ $provider $k) ", 每个声明的键都在" (Ref "components-and-fibers")
      "的那一个共享域上从" (_ $sigma $gamma) "读出.")
   (P (Ref "def-49") "的已提交视图与目标视图类型相同, "
      "生命周期正是通过比较二者来驱动的: " $omega_n "是" $n
      "激活时所针对的解析, " (Named $target $n $gamma) "是它应当针对其运行的解析, "
      "下面的每条规则都依据二者一致或不同而触发. 这就是"
      (Ref "reactive-coeffects") "的响应式纪律: 只要目标视图改变, 就发起一次转移, "
      "无论使它改变的是这两者中的哪一个. 记录提供者而不是值, 才使这种比较可用, "
      "因为否则一个提供相等值的不同纤维会被比较为相等. 组件读取的值是经由视图到达的, "
      "因为提供者的表持有该值, 而实现把这个映射保存在" (Code "fiber.committed")
      "中, 把它的一个哈希保存在" (Code "fiber.target") "中 (" (Ref "component-lifecycle") ").")
   (P (B "激活.") " 一次激活可能依次执行多个效应, 而停用必须撤销它们. 效应迭代器"
      $e_n "建模这样的激活 (" (Ref "effect-iterators") "), 它的每次迭代产出修改后的上下文, "
      "一个逆和一个延续, 而组件的整个激活就是"
      $e_n "的一次运行: L-Begin进入" $Reloading ", L-Iter执行一次迭代, "
      "L-Finish使最后一次迭代落地.")
   (Rules
    (Rule "L-Begin"
          (&= $theta_n $Inactive) (&!= (&= $omega (Named $target $n $gamma)) $bottom)
          (&--> $gamma (Upd $gamma $theta_n (Reloading $e_n (Id Γ) $omega))))
    (Rule "L-Iter"
          (&= $theta_n (Reloading $i $g $omega)) (&= (Named $target $n $gamma) $omega)
          (&= (app $i $gamma) (tu0 $delta $h (Just $i^)))
          (&--> $gamma (Upd $delta $theta_n (Reloading $i^ (&compose $g $h) $omega))))
    (Rule "L-Finish"
          (&= $theta_n (Reloading $i $g $omega)) (&= (Named $target $n $gamma) $omega)
          (&= (app $i $gamma) (tu0 $delta $h $Nothing))
          (&--> $gamma (Upd $delta $theta_n (Active (&compose $g $h) $omega)))))
   (P "每次迭代把新产出的逆复合到累加器上, 得到"
      (&compose $g $h) ", 这遵循" (Ref "def-18") ", 使得累加器按后进先出的顺序"
      "应用这些逆.")
   (P (B "停用.") " 停用可以从生命周期的任一阶段进入: "
      "L-Divert带出转移仍在进行中的纤维, L-Leave则带出"
      "处于" $Active "的纤维. 停用不能一步完成. 一个因其提供者即将离开而被拆除的组件"
      "正在运行它自己的拆除代码, 而这段代码可能恰恰需要正在被撤回的余效应; "
      "关闭一个连接池通常意味着把连接交还给提供它们的东西. 因此, "
      "消费者在其自身停用的整个过程中必须仍能读取该键, 而提供者的撤回必须在此之后才生效, "
      "这为" (Ref "reactive-coeffects") "对依赖与依赖者所要求的顺序赋予了内容. "
      "一步完成的停用会把移除提供和运行逆合在一起, 中间没有可供消费者拆除的间隔. "
      "因此, 下面的规则把决定与行动分开, 而行动受以下条件"
      "守卫.")
   ((Definition #:id "def-54")
    "当另外某个已安装的纤维把一个键解析到纤维" $n "时, 称" $n "在" $gamma "处"
    (Em "被依赖") ":"
    (MBL "(50)" (&:= (Named $relied $n $gamma)
                     (∃ (&cm (&in $m (Dom $F_γ)) (&in $k $d_m))
                        (&conj (&!= $m $n) (Named $installed $m $gamma)
                               (&= (app (_m $omega) $k) $n))))))
   (Rules
    (Rule "L-Divert"
          (&= $theta_n (Reloading $i $g $omega)) (&!= (Named $target $n $gamma) $omega)
          (&disj (&= (tu0 $delta $h) (tu0 $gamma (Id Γ)))
                 (&= (app $i $gamma) (tu0 $delta $h $-)))
          (&--> $gamma (Upd $delta $theta_n (Unloading (&compose $g $h) $omega))))
    (Rule "L-Leave"
          (&= $theta_n (Active $g $omega)) (&!= (Named $target $n $gamma) $omega)
          (&--> $gamma (Upd $gamma $theta_n (Unloading $g $omega))))
    (Rule "L-Unload"
          (&= $theta_n (Unloading $g $omega)) (&neg (Named $relied $n $gamma))
          (&= (app $g $gamma) $delta)
          (&--> $gamma (Upd $delta $theta_n $Inactive))))
   (P "L-Divert可以落在一次转移的任意两个相继的迭代之间, 带着迄今累积的逆把纤维转入"
      $Unloading ", 而不是当场应用这些逆. 若改为途经" $Active ", 就会让该纤维在一步的时长内"
      "提供其余效应, 并迫使其依赖者针对一个已经在离开的组件进行激活. L-Divert的两个选项中, "
      "第一个" (Em "中止") "纤维正持有的迭代, 这只有迭代边界才使之可能, "
      "所以转向可以发生的粒度就是迭代器的粒度; 第二个让该迭代落地, 服务于" (Ref "extensions")
      "所容许的宿主, 在那里进行中的迭代无法被拒绝.")
   (P "L-Leave记录停用的决定而不付诸行动, 这使该纤维停止提供其余效应, "
      "同时保持它自己的已提交视图和其他所有纤维的已提交视图不变. L-Unload应用累加器, "
      "丢弃已提交视图, 并让纤维处于" $Inactive "; 它是演算中唯一应用累加器的规则, "
      "L-Divert会转到这里, 而不是自己应用一个累加器.")
   (P "于是这两个要求由形式的不同部分承担: 消费者的读取由已提交视图承担, "
      "L-Unload在其最后一个动作中才丢弃它; 撤回的推迟由前提" (&neg (Named $relied $n $gamma))
      "承担, 我们称之为" (Em "守卫") ", 它把提供者的撤回推迟到"
      "每个把键解析到" $n "的消费者都已离开为止. 对于L-Divert"
      "从其第一次转移中带出的纤维, 守卫平凡成立, 因为一个从未处于"
      $Active "的纤维不提供任何东西, 也不出现在任何已提交视图中. " (Ref "thm-70")
      "确立了这两个要求.")
   (P "守卫按绑定而不是按纤维施加: " (Named $relied $n $gamma)
      "检验是否有某个已提交视图指名" $n ", 所以一个不声明"
      $n "的任何键的纤维不构成障碍, 一个在另一个域中解析了" $n "的某个键的纤维"
      "也不构成障碍 (" (Ref "isolation-and-interception") "). 在O-Insert的单一来源"
      "纪律下, 按绑定的读法与更粗的检验"
      (∃ (&cm (&!= $m $n) (&in $k $d_m))
         (&conj (Named $installed $m $gamma) (&in $k $p_n)))
      "一致, 因为在那里一个键只有一个可能的提供者.")
   (P "这类守卫通常会死锁. 使它免于死锁的是"
      $Unloading ", 加上" (_ $sigma $gamma) "只是对" $Active
      "纤维的并: 一旦L-Leave或L-Divert标记了" $n ", 它的表就离开"
      (_ $sigma $gamma) ", 于是再没有目标视图能指名" $n ", 而每个曾提交到"
      $n "的消费者自身也正在离开. " (Ref "thm-73") "把这一点变成"
      "守卫总会释放的论断.")
   (P "守卫沿余效应而不是沿纤维树来排定停用的顺序: "
      "父组件可以在其某个子组件仍处于" $Unloading "时运行其逆, 因为"
      $relied "只涉及已提交视图. 因此, 父组件与子组件之间的顺序"
      "比" (Ref "thm-70") "为提供者及其消费者排定的顺序更弱, "
      "而效应在某个共享键处相遇的父组件和子组件, 则改由"
      (Ref "lem-66") "的两两独立性管辖.")
   (P "这些规则是非确定性的: 可能有多个纤维持有与其目标视图不同的已提交视图, "
      "而该关系不规定它们之间的任何顺序. 它们也是" (Em "纯响应式的")
      ", 即没有规则提及调度器; 步骤是规则应用的任意序列, "
      "所以对所有这样的序列证明的定理, 对运行时可能采用的每一种调度策略都成立.")
   (H4. "限域" #:id "confinement")
   (P "有了实例化这一个例外, 就可以给出效应函数所须遵守的纪律. "
      "它限定一次迭代的应用写入什么, 使得应用它的规则为其他每处改变负责; "
      "也限定它读取什么, 使得纤维看到它声明的余效应, 而看不到注册表的更多内容. "
      "限定写入, 才使" (Ref "metatheory") "能把表1读作这些写入的完整清单.")
   ((Definition #:id "def-55")
    "称映射" (&: $f Γ->Γ) "是" (Em "限域于" $n) "的, 若对每个满足" (&in $n (Dom $F_γ))
    "的" (&in $gamma Γ) ", 记" (&= $delta (app $f $gamma)) ", 有"
    (Ol (Li "(" (Em "写入.") ") " (&= (Dom (_ $F $delta)) (Dom $F_γ)) ", 对每个满足"
            (&!= $m $n) "的" (&in $m (Dom $F_γ)) ", "
            (app $delta $m) "与" (app $gamma $m) "至多在"
            (Restr $sigma_m $d_n) "上不同, 并且"
            (app $delta $n) "与" (app $gamma $n) "只在" $sigma "上不同;")
        (Li "(" (Em "读取.") ") 两个在" $sigma_n "上以及在每个" (&in $m (Dom $F_γ))
            "的限制" (Restr $sigma_m $d_n) "上都一致的状态, 被" $f
            "带到在同样这两者上一致的状态."))
    "称效应函数" $e "是" (Em "限域于" $n) "的, 若每个迭代器"
    (&in $i (Reach $e)) "要么实例化一个组件 (" (Ref "def-52") "), 要么"
    "其状态映射" (&compose $pr_1 $i) "和它产出的每个逆都限域于" $n ".")
   (P "一次实例化在它选取的那一个名字处写入O-Insert所写的条目, 此外什么都不写; "
      "它作为逆产出的O-Retire写入该名字的" $tau ", 此外什么都不写. "
      "因此, 这两种应用都不写入已存在纤维的任何控制字段 (除了那一个" $tau
      "), 并且根本不读取任何控制字段.")
   (P "条款(1)允许在纤维自己的表之外写入, 而且恰好只有一种: "
      "声明的键处的值存放在提供者的表中, 所以对其声明的余效应进行操作的组件"
      "会改动提供该余效应的" $m "的" (Restr $sigma_m $d_n)
      ". 条款(2)说明了组件为何也可以读取它声明的值: "
      "一个除" $sigma_n "之外不读取任何表的效应函数将无法使用它"
      "自己的余效应. 它既不能读也不能写的, 是两项声明之外的表, "
      "任何控制字段, 或任何表都不持有的东西, 这使得"
      "组件无法依据它未声明的纤维的生命周期状态进行分支.")
   (P "上下文范式固定了效应函数的形式" -- "一个阶段序列, "
      "每个阶段是一个余效应操作, 一次提供或一次实例化" -- "而限域"
      "是这一形式的一个推论.")
   ((Definition #:id "def-56")
    (Ref "def-30") "的一个阶段" (Em "沿余效应投影提升")
    ": 它作用于在其键处持有绑定的那一个表, 范围是所有纤维, 而不像"
    (Ref "def-51") "读取表时那样只限于" $Active "纤维, 扩展落在执行动作的纤维的表中; "
    "它让状态的其余部分保持原样. "
    $n "的" (Em "经上下文中介的") "迭代器构成" Γ "上迭代器的最小集合" (app $𝔍^A_Γ $n)
    ", 它包含单位元, 并且在每个延续取自"
    $Nothing "和其成员时, 包含三种迭代形式: "
    d∪p_n "的某个键处的操作阶段的提升, " $p_n
    "的某个键处的提供阶段的提升, 以及一次实例化 (" (Ref "def-52") "). 要求每个纤维的效应函数"
    "在该纤维处属于" (app $𝔍^A_Γ $n) ".")
   ((Lemma #:id "lem-57")
    (app $𝔍^A_Γ $n) "的成员限域于" $n ", 并且在" (Ref "def-51") "确定的投影下属于"
    (I^ d∪p_n) " (" (Ref "def-37") "), 这正是"
    (Ref "def-48") "对它所要求的见证.")
   ((proof)
    "关于限域, 对构造进行归纳. 实例化是"
    (Ref "def-55") "划出的例外. 在" $k "处的阶段的提升只写入" $k
    "处的绑定, 此外什么都不写: 在" (&in $k $p_n) "时, 由于各提供不相交, 该绑定位于" $sigma_n
    "中; 在" (&in $k $d_n) "时, 它位于某个"
    (Restr $sigma_m $d_n) "中, 这就是条款(1); 它产出的逆, 即"
    "操作之逆的提升或" (&in $k $p_n) "处的限制, 写入同一绑定, "
    "或者把它从" $sigma_n "中移除. 关于条款(2), 阶段读取其键处的绑定"
    "及其是否存在, 二者都由" $sigma_n "连同诸"
    (Restr $sigma_m $d_n) "决定, 并把它读到的写入同样这两部分."
    (P "关于成员资格, " (Ref "lem-39") "的归纳逐阶段地沿用过来: "
       "在操作阶段或提供阶段, 那里的论证原样适用, 提升"
       "移动的是共同承载" (_^ $sigma $gamma d∪p_n) "的那些表, 正如阶段"
       "移动投影, 而不移动其他东西, 所以在" Σ "上"
       (_ $simeq d∪p_n) "处的尊重和见证, 在"
       (Ref "def-51") "的投影下读作" Γ "上的同样条件; 实例化的迭代添加一个持有空表的条目, "
       "并产出写入一个" $tau "的O-Retire, 二者对"
       (_ $simeq d∪p_n) "都不可见, 因此其条款直接成立."))
   (H3. "元理论" #:id "metatheory")
   (P "本节确立演算的元理论: 每条规则都保持"
      "注册表的良构性 (" (Ref "preservation") "); 时间可组合性和"
      "空间可组合性以其全局形式成立, 一个纤维的保证在其他纤维于其间所做的任何事情之后"
      "依然存在 (" (Ref "temporal-composability") ", "
      (Ref "spatial-composability") "); 系统会达到静止 (" (Ref "progress")
      "); 并且它静止之处, 正是从头加载同一配置会把它留在的地方 ("
      (Ref "confluence") ").")
   (P "下面的每个性质都是步骤序列的性质, 所以我们给步骤编号, "
      "并依该编号读取状态的字段.")
   ((Definition #:id "def-58")
    "用" $t "给步骤编号, 使得" (^t $gamma) "是前" $t
    "个步骤所到达的状态, 并记"
    (MBL "(51)" (&:= (^t $step) (app $r $n)))
    "为在" (^t $gamma) "处采取的步骤: 它所应用的规则" $r " (九条之一), 以及"
    "它应用该规则的名字" (&in $n $N:fraktur) ". 序列从一个满足"
    (&= (Dom (^ $F $0)) $empty) "的" (^ $gamma $0) "开始, 所以每个纤维都是经由O-Insert"
    "产生的, 无论是编排者的O-Insert, 还是某次迭代所取的O-Insert ("
    (Ref "def-52") "). " (^t $gamma) "的字段以上标携带编号, 所以"
    (&cm (_n^t $theta) (_n^t $omega) (_n^t $sigma) (_n^t $g)) "和"
    (_n^t $i) "分别是" $n "在" (^t $gamma) "处的生命周期状态, 已提交视图, 表, 累加器和"
    "剩余迭代器, 而" (^t $F) "和" (^t $sigma)
    "是" (^t $gamma) "本身的注册表和余效应上下文, 即在那里读取的" (Ref "def-50") "的" $F_γ "和"
    (_ $sigma $gamma) ". 谓词以状态为"
    "参数, 其他一切作为下标, 所以"
    (&cm (_n^t $installed) (_n^t $target) (_n^t $relied)) "和" (^t $quiet)
    "是" (Ref "def-49") ", " (Ref "def-53") "和" (Ref "def-54")
    "在" (^t $gamma) "处的谓词. " $n "的一个" (Em "时段") "是一个极大的下标区间"
    (bra0 (&cm $b $u)) ", 在其中" (_n^t $installed) "始终成立. 它在"
    $b "处" (Em "开启") ", 其中" (&> $b $0) "且"
    (&neg (_^ $installed $n (&- $b $1))) ", 空的" (^ $F $0) "使得一开始没有任何纤维"
    "是已安装的; 它在" $u "处" (Em "结束") ", 若" (_^ $installed $n $u)
    "成立而" (_^ $installed $n (&+ $u $1)) "不成立; 最后一个时段不必结束."
    (P (Ref "the-calculus") "的每条规则都以"
       (&--> $gamma (: $delta (bra0 $..c))) "的形状作结论, 其中前提由" $gamma "计算出" $delta
       ", 在它们什么都不计算时就把它留作" $gamma ", 而"
       "方括号编辑注册表中被指名的字段. 这两半分别命名, "
       "二者都是整个" Γ "上的映射. 由作用于" $n "的规则在"
       (^t $gamma) "处采取的步骤的" (Em "状态映射") "是"
       (MBL "(52)" (&:= (^t Ψ)
                        (Cases (list (&compose $pr_1 $i)
                                     (Mtext "在L-Iter, L-Finish和落地的L-Divert处"))
                               (list $g (Mtext "在L-Unload处"))
                               (list (Id Γ) (Mtext "在其他每条规则处")))))
       "其中" $i "和" $g "是" (_n^t $theta)
       "携带的迭代器和累加器, 而" (Em "编辑") (&: (^t $edit) Γ->Γ) "是读作"
       "函数的方括号, 它给其所指名的字段赋予前提在"
       (^t $gamma) "处计算出的值. 因此二者都由" (^t $step) "连同"
       (^t $gamma) "确定, 并在每个状态上都有定义, 正是这一点让" (Ref "thm-68") "和"
       (Ref "lem-78") "能在" (^t $gamma) "之外对它们求值. 每一步分解为"
       (MBL "(53)" (&= (^t+1 $gamma) (app (^t $edit) (app (^t Ψ) (^t $gamma)))))))
   (P "例如, 在L-Unload处, " (^t $edit) "是" (bra0 (&\|-> $theta_n $Inactive))
      ", 而在O-Remove处它是移除" (: $\\ $n) ", 这就是为什么后一半是"
      "编辑而不是赋值. 字段沿同一条缝划分: "
      (Em "表") $sigma_m ", 在创建" $m "的O-Insert"
      "把它设为空之后, 没有" (^t $edit) "写入它; 以及" (Em "控制字段")
      (&cm (_m $theta) (_m $tau) (_m $pi) $d_m $p_m (_m $e)) "连同" (Dom $F_γ)
      ", 除了经由" (Ref "def-52") "的原语之外, 没有" (^t Ψ) "写入它们.")
   (P "规则读取控制字段来决定自己是否适用, 所以用来比较两个"
      "完整状态的关系必须保留它们. 它是注册表上的" (Ref "def-33")
      ", 再合取注册表定义域上的一致以及每个纤维的每个控制"
      "字段上的一致:"
      (MBL "(54)" (Tab "left center left"
                       (list (&simeq $gamma $delta) $:=
                             (&conj (&simeq (_^ $sigma $gamma $K) (_^ $sigma $delta $K))
                                    (&= (Dom $F_γ) (Dom (_ $F $delta)))
                                    (∀ (&cm $n (&in $c (cur0 (&cm $theta $tau $pi $d $p $e))))
                                       (&simeq (app $c (app $gamma $n))
                                               (app $c (app $delta $n)))))))))
   (P "函数类型的字段 (如" $e_n "和" $theta_n "中的" $g ") "
      "按" (Ref "def-34") "比较映射与迭代器的方式比较, 其他"
      "类型的字段按相等比较. 下面的结果在"
      (Ref "def-51") "给出的更粗的读法下比较状态, 涉及每个表时用" (_ $simeq $K) ", 涉及一个纤维的表时用"
      (_ $simeq d∪p_n) ", 而这三者是嵌套的而不是"
      "交错的: " $simeq "蕴涵" (_ $simeq $K) ", " (_ $simeq $K) "在每个" $S "处蕴涵"
      (_ $simeq $S) ". " (Ref "lem-60") "对全部九条规则一次性地"
      "确立了第一点.")
   (P "表1就是把" (Ref "the-calculus") "的九条规则读作这样的写入. "
      "累加器, 已提交视图和剩余迭代器都是"
      $theta_n "的组成部分, 所以第三列也记录对它们的写入, 而那里的" $h
      "指第四列的迭代所产出的逆, 在L-Divert中止该迭代时为" (Id Γ)
      ". 当由迭代器构建的" (^t Ψ) "实例化一个纤维时 ("
      (Ref "def-52") "), 该实例化在它选取的名字处承载O-Insert一行的写入, "
      "而其累加器退役一个纤维的L-Unload承载O-Retire一行的写入. "
      "下面的每一次情况分析都是在表中查找, 其中有五次查找反复出现, 值得命名.")
   (CTable
    #:attr* '((class "rules-table"))
    (HRow "规则" (_n^t $theta) (_^ $theta $n (&+ $t $1)) (^t Ψ) "被编辑的控制字段")
    (Row "O-Insert" "未定义" $Inactive (Id Γ) (Dom $F_γ))
    (Row "O-Retire" "不受约束" "不变" (Id Γ) $tau_n)
    (Row "O-Remove" $Inactive "未定义" (Id Γ) (Dom $F_γ))
    (Row "L-Begin" $Inactive (Reloading $e_n (Id Γ) $omega) (Id Γ) $theta_n)
    (Row "L-Iter" (Reloading $i $g $omega) (Reloading $i^ (&compose $g $h) $omega)
         (&compose $pr_1 $i) $theta_n)
    (Row "L-Finish" (Reloading $i $g $omega) (Active (&compose $g $h) $omega)
         (&compose $pr_1 $i) $theta_n)
    (Row "L-Divert" (Reloading $i $g $omega) (Unloading (&compose $g $h) $omega)
         (Span (Id Γ) "或" (&compose $pr_1 $i)) $theta_n)
    (Row "L-Leave" (Active $g $omega) (Unloading $g $omega) (Id Γ) $theta_n)
    (Row "L-Unload" (Unloading $g $omega) $Inactive $g $theta_n))
   (FigCaption "表1 | 把规则读作对其所作用的纤维" $n "的写入, 其中"
            (^t $step) "是在" $n "处应用的该规则.")
   ((Lemma #:id "lem-59")
    "结合" (Ref "def-55") "阅读表1, 对每一步" $t
    "以及" (^t $gamma) "处存在的所有纤维" (&cm $m $n) ":"
    (Ol (Li "表只在" (^t Ψ) "内部移动: "
            (&!= (_^ $sigma $m (&+ $t $1)) (_^ $sigma $m $t)) "仅当第" $t
            "步作用于" $m ", 或作用于某个满足"
            (&!= (&cap (Dom (_^ $sigma $m $t)) $d_n) $empty) "的" (&!= $n $m) ", 此时两个表"
            "只在" $d_n "的键处的值上不同, 且" (Dom $sigma_m)
            "不变;")
        (Li $omega_n "只在"
            (&= (^t $step) (RuleAt "L-Begin" $n)) "处产生, 只在"
            (&= (^t $step) (RuleAt "L-Unload" $n)) "处消失, 所以" (_n^t $omega)
            "对" $n "的一个时段中的" $t "是常量;")
        (Li (&= (^t Ψ) (_n^t $g)) "仅当" (&= (^t $step) (RuleAt "L-Unload" $n))
            ", 且没有其他步骤把" $g_n "应用到状态上;")
        (Li (&=> (&conj (&neg (_n^t $installed)) (_^ $installed $n (&+ $t $1)))
                 (&= (^t $step) (RuleAt "L-Begin" $n)))
            ", 并且"
            (&=> (&conj (_n^t $installed) (&neg (_^ $installed $n (&+ $t $1))))
                 (&= (^t $step) (RuleAt "L-Unload" $n)))
            ";")
        (Li (&cm (_n $pi) $d_n $p_n) "和" $e_n "随"
            $n "的条目一起产生, 此后不再被写入, 而" $tau_n "是单调的, 只被写为"
            $top ", 且只由O-Retire写入.")))
   ((proof)
    "设第" $t "步在" $n "处应用" $r ". 由" (Ref "def-58") ", 它分解为"
    (&compose (^t $edit) (^t Ψ)) ", 其中" (^t $edit) "写入表1第五列所指名的字段, "
    "此外什么都不写, 而" (^t Ψ) "是" (Id Γ) ", "
    $n "的某次迭代的一次应用, 或者累加器" (_n^t $g) ", 后者是"
    "那些迭代所产出的逆的复合. 由"
    (Ref "lem-57") ", 三者都限域于" $n ", 所以" (^t Ψ) "除了"
    $sigma_n "以及其他表在" $d_n "的键处持有的值 (其定义域"
    "不受影响) 之外, 不写入" (^t $gamma) "处存在的纤维的任何字段, 外加实例化所添加的条目和其逆所写的" $tau
    ". 因此, 这两半划分了所有写入, 每个条款都是"
    "在某个字段处读取这一划分. 第二列和第三列的一种读法用了"
    "两次: " $Inactive "是唯一不携带已提交视图的生命周期状态, L-Begin"
    "是唯一从它出发的规则, L-Unload是唯一通向它的规则, 而其他"
    "每一行都把其前提中的" $omega "原样带入其结论."
    (P "(1) " (^t $edit) "不写入任何表, 因为第五列没有指名任何表, 而"
       (^t Ψ) "在" $sigma_n "之外写入的, 是持有" $d_n "的键处的值的那些表中的"
       "这些值, 定义域不变. 所以" $sigma_m "只能在"
       (^t Ψ) "内部移动, 在执行动作的纤维处, 或在其表所持有的" $d_n "的键处.")
    (P "(2) " $omega_n "是" $theta_n "的组成部分, 而后者只有" (^t $edit)
       "会写入, 且只在该步所作用的纤维处, 所以由上面的读法, " $omega_n
       "在" $n "的L-Begin处产生, 在" $n "的L-Unload处消失"
       ". " $n "的时段是" (_n $installed) "成立的区间, 因而"
       "在其中" $omega_n "始终有定义, 所以这两条规则都不落在其内部.")
    (P "(3) 第四列, 其中累加器只出现在L-Unload处: 其他"
       "规则取前向映射" (&compose $pr_1 $i) "或" (Id Γ) ", 而没有"
       (^t $edit) "会把映射应用到状态上.")
    (P "(4) " (_n $installed) "就是" (&!= $theta_n $Inactive) ", 而由上面的读法, "
       "L-Begin和L-Unload是仅有的前提与结论在"
       $theta_n "是否为" $Inactive "上不同的规则. 作用于某个" (&!= $m $n)
       "的步骤不写入" $theta_n ", 而实例化添加的条目位于"
       (^t $gamma) "处不存在的名字上.")
    "(5) 第五列没有任何一行指名" (&cm $pi $d $p) "或" $e "; 它们"
    "随O-Insert添加的条目一起产生, 由其结论写入, "
    "实例化所取的O-Insert也是如此. 只有O-Retire写入" $tau ", 写为" $top
    ", 无论它是由编排者执行, 还是作为实例化的逆 ("
    (Ref "def-52") "); O-Insert在尚不存在的名字处设置" (&= $tau $bottom) ", "
    "所以没有步骤会把" $tau "恢复为" $bottom ".")
   (P "另外三次查找说明规则看不到什么. 第一次是: 规则只通过"
      "上面的观察读取状态, 所以整个演算可以下降到"
      (&/ Γ $simeq) ".")
   ((Lemma #:id "lem-60")
    (B "(" $simeq "-不变性.)") " 设如上读法下" (&simeq $gamma $gamma^) ". 那么"
    (Ref "the-calculus") "的一条规则在" $gamma "处作用于" $n "时适用, 当且仅当"
    "它在" $gamma^ "处作用于" $n "时适用, 并且两次应用所到达的状态"
    "仍由" $simeq "相关联.")
   ((proof)
    (Ref "the-calculus") "的每个前提属于四类之一, 每一类读取的都是"
    "该关系所保留的组成部分. 把" $theta_n "或" $tau_n
    "与某个模式匹配的前提, 以及O-Remove的前提" (∀ $m (&!= (_m $pi) $n))
    ", 读取控制字段. O-Insert的前提" (&in (tu0 $d $p $e) $ℭ_Γ) "和"
    (∀ $m (&= (&cap $p $p_m) $empty)) "读取" $d ", " $p "和"
    $e ". 提及" (_n $target) "或" (_n $relied) "的前提读取" $tau_n
    ", " (_m $theta) "中的已提交视图, 以及" (Dom (_ $sigma $gamma))
    ", 后者由" (Ref "def-50") "从诸" (_m $theta) "和"
    (Dom $sigma_m) "算出, 而" (Ref "def-33") "只在两个余效应上下文的"
    "定义域一致时才关联它们. 其余前提读取" (Dom $F_γ) ". 两个" $simeq
    "相关的状态具有" $simeq "相关的" (_ $sigma $gamma) ", 因为该关系比较"
    "每个表, 而控制字段决定" (_ $sigma $gamma)
    "并起其中哪些表, 并且任何前提读取值" (app (_ $sigma $gamma) $k)
    "都只是在" (_ $simeq $k) "的意义下读取, 所以没有前提能区分两个" $simeq
    "相关的状态."
    (P "关于结论, " (&= (^t+1 $gamma) (app (^t $edit) (app (^t Ψ) (^t $gamma))))
       ", 由" (Ref "def-58") ". " (^t $edit) "所赋的值是"
       "它所匹配的前提的组成部分, 由上一段以及"
       (Ref "def-37") "的条款" (&simeq $e $e) "在两个状态处相关联, 该条款关联"
       "迭代器在相关状态处产出的三元组. 并且" (^t Ψ) "把" $simeq "相关的状态"
       "带到" $simeq "相关的状态: 它是" (Id Γ) ", " $e_n
       "的一次迭代, 或" $theta_n "中的累加器, 而由" (Ref "lem-57") ", 后两者尊重"
       (_ $simeq d∪p_n) ", 后者由" $simeq "蕴涵, 而"
       "限域让两项声明之外的每个绑定和每个控制"
       "字段保持原样."))
   (P "状态所携带的名字由其中两种观察读取, 即" (Dom $F_γ)
      "和控制字段的索引, 而选取名字的规则可以选取任何"
      "尚未使用的名字 (" (Ref "def-52") "). 因此, 在"
      $simeq "意义下读取下面的结果, 也要求在重命名意义下读取它们, 这就是"
      (Ref "components-and-fibers") "的纪律的兑现.")
   ((Lemma #:id "lem-61")
    (B "(等变性.)") " 设" (&: $chi (&-> $N:fraktur $N:fraktur)) "是一个双射, "
    "并设" (&d* $chi $gamma) "是携带注册表"
    (&compose $F_γ (^ $chi $-1)) "的状态, 其中出现在某个" (_m $pi) "或"
    (_m $omega) "中的每个名字都被替换为它的像. 那么" (&d* $chi $gamma) "是一个状态, 在"
    $gamma "良构时它也良构, 并且" (&= (^t $step) (app $r $n)) "把" (^t $gamma) "带到"
    (^t+1 $gamma) ", 当且仅当" (app $r (app $chi $n)) "把"
    (&d* $chi (^t $gamma)) "带到" (&d* $chi (^t+1 $gamma)) ".")
   ((proof)
    "前提读取名字只是为了把它与另一个名字比较, 无论是直接比较, 如"
    "O-Insert的新鲜性" (&!in $n (Dom $F_γ)) "和O-Remove的"
    (∀ $m (&!= (_m $pi) $n)) ", 还是经由名字的表, 如"
    (_n $target) "和" (_n $relied) "读取诸" (_m $pi) "和" (_m $omega)
    ". 双射保持每个这样的比较. 规则写入的名字只有"
    "O-Insert设置的" $pi "和L-Begin设置的" $omega ", 二者都取自"
    "其前提所读的东西, 所以写入与" $chi "交换; 效应函数根本不写入名字, "
    "只经由" (Ref "def-52") "的原语选取名字, 而"
    (Ref "def-55") "把该原语限定在它所添加的条目上. 良构性 ("
    (Ref "def-63") ") 是四个把名字与名字比较的条件.")
   (P "因此, 一个序列与其重命名以相同的顺序采取相同的规则, "
      "到达只相差" $chi "的状态. 所以, 除实例化所选取的名字外都一致的两个序列"
      "被视为等同, 下面的结果都在"
      "把它们等同起来的重命名意义下阅读.")
   (P "第二次查找是: 除名字之外被剥去一切的条目对规则不可见, "
      "正是这一点让" (Ref "def-52") "能在其恢复的状态中没有某纤维的地方"
      "退役该纤维, 也让" (Ref "lem-79") "能移除被删除的时段所实例化的纤维.")
   ((Lemma #:id "lem-62")
    (B "(残留条目.)") " 当"
    (&cm (&= $tau_n $top) (&= $theta_n $Inactive) (&= $sigma_n $empty)) ", 且没有" $m
    "满足" (&= (_m $pi) $n) "时, 称" $n "在" $gamma "处是" (Em "残留的") "; 残留条目满足"
    (Sim $K $gamma (&\\ $gamma $n)) ". 若" $n "在" $gamma
    "处是残留的, 则对每条规则和每个" (&!= $m $n) ":"
    (Ol (Li "在" $gamma "处作用于" $m "时适用的规则, 在" (&\\ $gamma $n)
            "处作用于" $m "时也适用, 并且两者到达的状态只在" $n
            "处的条目上不同, 该条目仍是残留的;")
        (Li "反之, 在" (&\\ $gamma $n) "处作用于" $m
            "时适用的规则在" $gamma "处也适用, 除非它是选取名字" $n
            "或声称" $p_n "的某个键的O-Insert.")))
   ((proof)
    "残留的" $n "对作用于"
    (&!= $m $n) "的规则的前提所读取的任何观察都没有贡献. 它不处于" $Active ", 所以" $sigma_n "不进入"
    (_ $sigma $gamma) ", " $n "也不是任何键的提供者, 从而"
    (&models $gamma $d_m) "和" (_m $target) "不受影响; " (_n $installed) "不成立, 所以"
    $n "不为" (_m $relied) "贡献任何析取支; 没有" (_ $pi $m^) "指名" $n
    ", 所以" $m "的O-Remove的前提" (∀ $m^ (&!= (_ $pi $m^) $m))
    "不受影响; 而" (&cm $theta_n $tau_n) "和" (_n $pi) "只被"
    "作用于" $n "的规则读取. 条款(2)所排除的两个前提正是移除所"
    "放宽的两个前提, 因为不存在的名字是新鲜的, 不存在的提供与其他任何提供都不相交. 由"
    (Ref "lem-59") ", 作用于" (&!= $m $n) "的规则不写入" $n
    "的任何字段, 除了" $sigma_n "所持有的" $d_m "的键处的值, 而空的"
    $sigma_n "不持有任何这样的值, 所以该条目以残留状态保留下来.")
   (H4. "保持性" #:id "preservation")
   (P (Ref "def-50") "确定了注册表的形状, 在下面的结果能对其有所补充之前, "
      "必须先对照它检查这些规则. 本小节确定"
      "规则所保持的不变式, 其第一个条款就是这一形状, 其余条款"
      "则是那些结果所假定的东西.")
   ((Definition #:id "def-63")
    "当对所有"
    (&in (&cm $m $n) (Dom $F_γ)) "和所有" (&in $k $K) "下列条件成立时, 称注册表" $F_γ "是"
    (Em "良构的") ":"
    (Ol (Li (&in (_n $pi) (&cup (Dom $F_γ) (cur0 $root))) ";")
        (Li (&=> (&!= $m $n) (&= (&cap $p_m $p_n) $empty)) ";")
        (Li (&=> (Named $installed $n $gamma) $omega_n) "在" $d_n
            "上是全映射, 且取值于" (Dom $F_γ) ";")
        (Li (&=> (&conj (Named $installed $n $gamma) (&in $k $d_n) (&= (app $omega_n $k) $m))
                 (Named $installed $m $gamma))
            "."))
    "条款(1)是" (Ref "def-50") "的树, 逐条边地读取, 保证父"
    "指针落在注册表中. 该定义同样要求的无环性不需要"
    "条款, 因为指针所指名的纤维先于指名它的纤维被引入.")
   ((Theorem #:id "thm-64")
    (B "(保持性.)") " 若" (^t $F) "是良构的, 则无论第" $t "步应用哪条规则, "
    (^t+1 $F) "也是良构的. 每个条款在" (^t+1 $gamma)
    "处的成立, 都是由" (^t $gamma) "处的全部四个条款得到的.")
   ((proof)
    "设第" $t "步作用于" $n "."
    (P "(1) 由表1, 只有O-Insert和O-Remove写入" $pi "或" (Dom $F_γ)
       ". O-Insert以" (&in (_n $pi) (&cup (Dom (^t $F)) (cur0 $root))) "为前提, "
       "这正是它所添加的纤维的该条款, 并且它在扩大"
       (Dom $F_γ) "的同时不改变其他任何" $pi ". O-Remove有前提"
       (∀ $m (&!= (_m $pi) $n)) ", 所以没有幸存的" (_m $pi)
       "指名它所移走的纤维.")
    (P "(2) O-Insert的最后一个前提是"
       (∀ $m (&= (&cap $p_n $p_m) $empty)) ", 这正是它所添加的纤维的"
       "该条款, 而由表1, 没有其他规则写入" $p "或扩大" (Dom $F_γ)
       ". 下面要用到两个推论: 由"
       (Ref "def-48") ", " (&sube (Dom $sigma_m) $p_m) ", 所以不同的表不相交, " (_ $sigma $gamma)
       "是函数; 以及" (&in $k (&cap $p_m (_ $p $m^))) "迫使" (&= $m $m^)
       ", 所以" $k "至多有一个可能的提供者.")
    (P "(3) 由" (Ref "lem-59") "(2), 唯一写入" $omega_n "的规则是L-Begin, "
       "其前提" (&!= (&= $omega (_n^t $target)) $bottom) "使它在" $d_n
       "上是全映射, 并取值于" (Dom (^t $F)) ", 因为" $target "指名的是提供者. 由表1, "
       "唯一缩小" (Dom $F_γ) "的规则是O-Remove, 其前提"
       (&= (_n^t $theta) $Inactive) "给出" (&neg (_n^t $installed)) ", 由此由"
       (^t $gamma) "处的条款(4), 没有" $m "在" (_^ $installed $m $t) "时对某个"
       (&in $k $d_m) "有" (&= (app (_^ $omega $m $t) $k) $n) "; 而" $n
       "本身不携带" $omega ".")
    "(4) 由" (Ref "lem-59") "(2)和(4), 该条款在" (^t+1 $gamma)
    "处只可能在以下情形失败: 某个" $installed "已不再成立, 某个" $omega "已被写入, 或者"
    "某个" $omega "所指名的纤维已离开" (Dom $F_γ) ". 最后一种是O-Remove, 其移除的"
    "纤维未被安装, 因此由" (^t $gamma) "处的条款(4), 不被任何已安装的"
    $m "的" (_^ $omega $m $t) "指名. 第一种是" $n
    "的L-Unload, 其前提" (&neg (_n^t $relied)) "读作"
    (MB (∀ (&cm (&!= $m $n) (&in $k $d_m))
           (&=> (_^ $installed $m $t) (&!= (app (_^ $omega $m $t) $k) $n))))
    "而它不为" (&!= $m $n) "写入任何" (_m $omega) ", 并留下"
    (&neg (_^ $installed $n (&+ $t $1))) ", 所以该条款对" $n
    "也成立. 第二种是" $n "的L-Begin, 写入" (_n^t $target)
    ", 其值是" $d_n "的键的提供者, 因而在"
    (^t $gamma) "处处于" $Active "; 该步不改变其他任何纤维的" $theta ", 所以它们在"
    (^t+1 $gamma) "处也是已安装的.")
   (P "L-Unload上的守卫承载了条款(3)和(4). O-Remove的前提"
      (∀ $m (&!= (_m $pi) $n)) "只涉及父指针; "
      "让已提交视图不指名被移除纤维的, 是守卫, 它在若干"
      "步之前出于另一个原因被施加. 由此得出两点. "
      "O-Remove释放的名字可以被O-Insert重新发放, 因为没有过时的已提交视图能指名它; "
      "并且纤维一旦处于" $Inactive "就可以被移除, 无需另外检查"
      "是否有谁依赖它.")
   (H4. "时间可组合性" #:id "temporal-composability")
   (P "局部时间可组合性用一个累加器撤销一串效应 ("
      (Ref "effect-functions") "). 注册表为每个纤维持有一个累加器, 而各纤维交错执行: 在"
      $n "把一个逆复合到" $g_n "上的时刻与" $g_n "运行的时刻之间, 其他纤维已经移动了状态. "
      $g_n "在那里是否仍然撤销它被构造来撤销的东西, 正是该保证的全局形式所断言的, "
      "而它所依赖的条件是中间的步骤与" $g_n "交换.")
   ((Definition #:id "def-65")
    Γ "上的两个迭代器" (&cm $i $j) "称为" (Em "独立的") ", 如果它们在"
    (Ref "def-42") "的意义下独立, 其中对映射, 三元组和延续的" $simeq "按"
    (Ref "def-34") "的方式理解, 而对实例化迭代 ("
    (Ref "def-52") ") 理解为它们所命名的组件一致. 纤维" $m "和" $n
    "称为" (Em "纠缠的") ", 如果一方的提供与另一方的声明相交, 即"
    (&!= (&cap $p_m (par0 d∪p_n)) $empty) "或"
    (&!= (&cap $p_n (@cup $d_m $p_m)) $empty) ". 一个步骤序列称为"
    (Em "两两独立的") ", 如果对于它曾经持有的每两个名字" (&!= $m $n)
    -- "编排者插入的每个纤维和迭代实例化的每个纤维各对应一个名字"
    -- "要么" (_m $e) "与" $e_n "独立, 要么" $m "和" $n
    "纠缠, 且两者的操作都出现于其上的每个键都是可交换的 ("
    (Ref "def-44") ").")
   (P "这种意义下的独立性正是迹理论所取为原始概念的东西: 可交换的动作在序列上生成一个等价关系, "
      "在其下重排两个相邻的独立动作保持终点 " (Cites "46") ", 而" (Ref "lem-78") "就是针对"
      "这些规则的这种重排. 对名字而非迭代器作量化, 正是让同一组件的两个纤维保持在考虑范围内的原因: "
      "这样的一对要求该组件的效应函数与自身独立, 也就是要求" (𝔐 $i) "是可交换的. "
      (Ref "def-42") "的条款(1)是" (Ref "thm-68") "所用的, 而条款(2)是" (Ref "thm-80") "额外"
      "需要的: 重排两个纤维的步骤会在另一个纤维移动过的状态上求值一个迭代器, "
      "而映射的交换本身并不说明该迭代器在那里产生同样的逆和同样的延续. "
      "检查条款(1)只需要迭代本身, 因为" (Ref "lem-41") "(1)把"
      "交换性从生成元传递到它们所生成的幺半群.")
   (P "该范式提供了两个析取支:")
   ((Lemma #:id "lem-66")
    (B "(两两独立性.)") " 每个步骤序列都是两两独立的.")
   ((proof)
    "每个键都是可交换的, 其余效应把这一证明作为见证携带 ("
    (Ref "def-46") "), 这就在纠缠的一对上解决了第二个析取支. 一对不纠缠的纤维中, "
    "每个成员的提供都位于另一方的每个键之外, 这正是"
    (Ref "thm-47") "的假设" (&= (&cap $P_1 $S_2) (&cap $P_2 $S_1) $empty)
    "在" (Ref "def-30") "的底层成员处的解读, 因此这些成员是"
    "独立的, 每个共享操作键的交换性同样由见证提供; 独立性沿着" (Ref "def-56")
    "的提升传递, 其变换移动表的方式与各阶段移动投影的方式相同, "
    "而实例化迭代添加的是一个没有任何表映射读取的条目. 同一组件的两个纤维属于"
    "同样的两种情形, " (Ref "thm-47") "在" (&= $i_1 $i_2) "时同样成立.")
   (P "纠缠的纤维是独立性无法覆盖, 也不能指望它覆盖的那些对: "
      "消费者的操作作用于提供者的扩展所安装的那个值本身, "
      "因此在绑定缺失的每个状态上两种顺序都不同, 无论在何种等价意义下解读这一差别. "
      "在那里代替独立性的是规则本身, 它们从不以会把两个映射区分开的顺序交错这两个映射. "
      "在整个论证中, 在前提条件不成立处应用的提升不产生转移, 依照"
      (Ref "coeffect-context") "的约定, 因此遇到其键已经离开的状态的映射被视为恒等映射.")
   ((Lemma #:id "lem-67")
    (B "(纠缠的步骤.)") " 设" $n "的一个时段在" $b "开启, 并设该时段中的步骤"
    (&>= $t $b) "作用于一个与" $n "纠缠的" (&!= $m $n) ". 那么"
    (Ol (Li "当" (&!= (&cap $p_m (par0 d∪p_n)) $empty) "时, " (&= $Ψ^t (Id Γ)) ";")
        (Li "否则" (&simeq_K (app (_n^t $g) (app $Ψ^t (^t $gamma)))
                             (app $Ψ^t (app (_n^t $g) (^t $gamma)))) ";")
        (Li "此外, 当" (&= (_n^t $theta) (Reloading $- $- $-)) "时, 无论哪种情形都有"
            (&= $Ψ^t (Id Γ)) ".")))
   ((proof)
    "(1) " (&cap $p_m $p_n) "中的一个键会使两个已注册的提供发生冲突, "
    "与O-Insert的前提矛盾, 因此存在某个" (&in $k (&cap $p_m $d_n)) ", 而" $m
    "是唯一一个其提供带有" $k "的已注册纤维. " $n
    "在" (&- $b $1) "处的L-Begin的前提把" $k "解析到一个" $Active "的提供者, 因此"
    (&= (app (_^ $omega $n $b) $k) $m) "且"
    (&= (_^ $theta $m (&- $b $1)) (Active $- $-)) "; " $omega_n "持有" $m
    ", 只要时段开启 (" (Ref "lem-59") "(2)), 同时"
    (_n $installed) "成立, 这在每个这样的"
    $t "处就是" (Named $relied $m (^t $gamma)) ". 因此守卫阻止了" $m "在那里的每次L-Unload, 于是" $m
    "永远不会到达" $Inactive ", 而处于" $Active "或" $Unloading
    "的纤维只会被L-Leave, O-Retire和被阻止的L-Unload作用, 其中前两者有"
    (&= $Ψ^t (Id Γ)) " (表1)."
    (P "(2) 此时" (&= (&cap $p_m (par0 d∪p_n)) $empty) "且存在某个"
       (&in $k (&cap $p_n $d_m)) ". " $Ψ^t "是" $m "的迭代之一或"
       "累加器" (_m^t $g) ", 无论哪种情形都是"
       (Ref "def-56") "为" $m "所允许的映射的复合: 在"
       (&cup $d_m $p_m) "的键处操作映射 (正向或逆向) 的提升, 在" $p_m
       "的键处的扩展和限制, 实例化, 以及由它们产生的O-Retire. " (_n^t $g)
       "的成分是" (Ref "def-56") "为" $n "所允许的逆: 在"
       d∪p_n "的键处操作逆的提升, 在" $p_n "的键处的限制, 以及O-Retire. "
       "把" $Ψ^t "的成分一对一对地交换过" (_n^t $g) "的成分. 位于"
       "不同键的一对是一对键局部映射, 因而交换; 实例化或"
       "O-Retire写入一个新条目或一个控制字段, 没有任何表映射读取它们, 因而"
       "与视野中的每个成分交换; 位于同一共享键的一对操作映射"
       "由该键的交换性覆盖, 这一交换性由其余效应的见证提供 ("
       (Ref "def-46") "), 并经由" (Ref "def-56")
       "的提升在表上解读. 剩下的是" $m "在键" (&in $k (&cap $p_n $d_m))
       "处的操作映射对上" $n "在" $k "处的扩展或限制. 这样的映射在"
       $Ψ^t "中存在, 仅当处于" $m "的一个解析" $k "的已提交视图之下 (" (Ref "lem-59")
       "(2)), 而该视图的L-Begin要求" $k "有一个" $Active "的提供者; 只要" $m
       "处于已安装状态, 这一承诺就把该提供者固定住, 这由在"
       $m "处解读的(1)的论证给出, 而两个已注册的提供不能共享" $k ", 因此提供者就是" $n
       ", 且" $n "在开启的时段内曾处于" $Active ". 因此它的转移在"
       $t "之前已经完成, 而" (_n^t $g) "携带着位于" $k
       "处的限制, 即" $m "所解析的扩展产生的限制, 并复合在" $n
       "在" $k "处的操作逆的左边, 这由" (Ref "def-18")
       "的LIFO顺序给出. 一方面, " $m "的操作映射向左交换, 越过"
       "其他键处的成分, 并由" $k "的交换性越过" $n "在" $k
       "处的操作逆, 直到被限制吸收, 因为对" $k "处的值的写入之后跟着"
       $k "的移除就等于单独的移除; 另一方面, 它遇到一个"
       (_n^t $g) "已从中移除" $k "的状态, 不产生转移. 因此两个复合"
       "在" (^t $gamma) "处一致.")
    "(3) 提供者情形就是(1). 在消费者情形中, " $n "的消费者"
    "在" $n "处于" $Reloading "时不处于已安装状态: 它把一个键解析到" $n
    "的承诺会使" (_n $relied) "成立, 从而阻止关闭" $n
    "上一个时段的L-Unload, 而新的承诺要求一个" $Active "的提供者. "
    "未安装的纤维只会被L-Begin和编排规则作用; "
    "编排规则有" (&= $Ψ^t (Id Γ)) ", 而L-Begin不可应用, 因为"
    $n "提供的键位于" (Dom (_ $sigma (^t $gamma))) "之外, 从而"
    "声明该键的纤维的目标为" $bottom ".")
   (P "由于每一对都这样被覆盖, " (Ref "thm-7")
      "的单累加器不变式在交错下得以保持, 其形式赋予了时间可组合性以"
      "实质内容: 运行一个逆会撤回该纤维的贡献, 而不撤回任何别的东西.")
   ((Theorem #:id "thm-68")
    (B "(恢复的精确性.)") " 设" $n "的一个时段在" $b "开启, 设"
    (&>= $u $b) "位于其中, 并设" (&< $t_1 $..c $t_l) "是"
    (CO $b $u) "中作用纤维不是" $n "的那些下标. 那么"
    (MBL "(55)" (&simeq_K (app (_n^u $g) (^u $gamma)) (app Ψ-chain (^ $gamma $b))))
    "也就是说, 在" (^u $gamma) "处应用" $n "的累加器, 会把每个纤维的表"
    "留在同样那些步骤从" (^ $gamma $b) "出发会把它留下的地方, 控制字段"
    "不在比较范围内. 把右边解读为" $n
    "从未开始时所到达的状态, 就假设了" $n "实例化的任何纤维都不在" (CO $b $u)
    "中执行步骤, 因为" $n "实例化的纤维是那种本不会在场来执行它的纤维.")
   ((proof)
    "对" $u "作归纳, 范围是满足" (&+ $u $1) "在时段中的下标" $u ". "
    "当" (&= $u $b) "时, " (&- $b $1) "处的步骤是一个L-Begin, 因为按"
    (Ref "def-58") "时段由此开启, 所以由表1得" (&= (_^ $g $n $b) (Id Γ)) ", 下标集为空, "
    "而断言就是" (&simeq_K (^ $gamma $b) (^ $gamma $b)) ". 每一步都"
    "用到两个事实. " (^t $edit) "只写入控制字段, 而写入"
    (Dom $F_γ) "的两条规则让表保持原样, O-Insert添加一个带空"
    "表的条目, 而O-Remove依其前提移除一个条目, 因此"
    (MB (&simeq_K (^t+1 $gamma) (app $Ψ^t (^t $gamma))))
    "并且, 对于每个纤维" $m ", " (𝔐 (_m $e)) "中的每个映射都把" $simeq_K
    "-相关的状态映到" $simeq_K "-相关的状态, 因为" $simeq_K "蕴涵"
    (_ $simeq (&cup $d_m $p_m)) ", 而" (Ref "lem-57") "使这样的映射尊重"
    "这一关系, 并且由于限域, 它不移动两个"
    "声明之外的任何绑定, 因而接口之外的键保持它遇到时的相关状态; "
    "实例化按" (Ref "def-52") "添加一个空条目."
    (P "设步骤" $u "作用于" $n ". 由于时段在" $u "和"
       (&+ $u $1) "处都是开启的, " (Ref "lem-59") "(4)排除了" $n "的L-Begin和L-Unload"
       ", 而O-Insert和O-Remove所读取的" $theta_n "被" (_n^u $installed)
       "否定, 于是剩下两种情形. 当规则是L-Iter, L-Finish或落地的"
       "L-Divert时, 表1给出" (&= (^u Ψ) (&compose $pr_1 (_n^u $i))) "以及"
       (&= (_^ $g $n (&+ $u $1)) (&compose (_n^u $g) $h)) ", 其中" $h
       "是该迭代产生的逆. " (Ref "def-37") "的见证条件读作"
       (Sim d∪p_n (app $h (app (^u Ψ) (^u $gamma))) (^u $gamma)) ", 这就是" $simeq_K
       ", 只要" (Ref "lem-57") "补充说两个映射都不移动两个"
       "声明之外的任何绑定, 而实例化迭代是两个状态"
       "在一个带空表的条目上不同的情形, " $simeq_K "并不比较该条目. 由于"
       "由上一段, " (_n^u $g) "保持" $simeq_K ","
       (MB (&simeq_K (app (_^ $g $n (&+ $u $1)) (^ $gamma (&+ $u $1)))
                     (app (@compose (_n^u $g) $h) (app (^u Ψ) (^u $gamma)))
                     (app (_n^u $g) (^u $gamma))))
       "当规则是L-Leave, 中止的L-Divert或" $n
       "的O-Retire时, 表1给出" (&= (^u Ψ) (Id Γ)) "以及"
       (&= (_^ $g $n (&+ $u $1)) (_n^u $g)) ", 因此同一方程在"
       (&= $h (Id Γ)) "时成立. 无论哪种情形, 归纳假设都在下标"
       "集不变的情况下延续下去, 这正是逐步进行的" (Ref "thm-7") "的计算.")
    "设步骤" $u "作用于" (&!= $m $n) ". 那么由表1, " (&= (_^ $g $n (&+ $u $1)) (_n^u $g))
    ", 且" (&in (^u Ψ) (𝔐 (_m $e))) ", 或者当规则是编排规则时"
    (&= (^u Ψ) (Id Γ)) ". 当" $m "和" $n "不纠缠时, "
    (Ref "lem-66") "使" (_m $e) "与" $e_n "独立, 而"
    (Ref "def-42") "的条款(1), 在" (Ref "def-58") "的更细的" $simeq "下解读, 从而也在"
    $simeq_K "下解读, 使" (_n^u $g) "与" (^u Ψ) "交换; 当它们纠缠时, "
    (Ref "lem-67") "使两者在" (^u $gamma) "处交换, 在其第一种情形中更是直接交换. 无论哪种情形都有"
    (MB (&simeq_K (app (_n^u $g) (^ $gamma (&+ $u $1)))
                  (app (_n^u $g) (app (^u Ψ) (^u $gamma)))
                  (app (^u Ψ) (app (_n^u $g) (^u $gamma)))))
    "这就是附加了" (^u Ψ) "的归纳假设, 由上一段, " (^u Ψ) "把"
    $simeq_K "-相关的状态映到" $simeq_K "-相关的状态.")
   ((Corollary #:id "cor-69")
    (B "(终态恢复.)") " 设" $n "的一个时段在" $b "开启并在" $u
    "关闭. 那么, 取" (&< $t_1 $..c $t_l) "如" (Ref "thm-68") "中所述,"
    (MBL "(56)" (&simeq_K (^ $gamma (&+ $u $1)) (app Ψ-chain (^ $gamma $b))))
    "特别地, " (&= (_^ $sigma $n (&+ $u $1)) $empty) ", 这正是" $n
    "的O-Remove所带有的前提.")
   ((proof)
    "由" (Ref "lem-59") "(4), 步骤" $u "是" $n "的一个L-Unload, 由" (Ref "lem-59") "(3), 其" (^u Ψ) "就是"
    (_n^u $g) ", 因此"
    (&simeq_K (^ $gamma (&+ $u $1)) (app (_n^u $g) (^u $gamma))) ", 且" (Ref "thm-68")
    "适用. 至于表, 纤维进入时段时" $sigma_n "为空, 而"
    $p_n "的键只通过" $n "自己的扩展 ("
    (Ref "def-56") ") 进入" (Dom $sigma_n) ", 而右边一个都没有应用, 因此右边让"
    $sigma_n "保持为空; " (Ref "def-33") "只在两个余效应上下文的"
    "定义域一致时才使它们相关, 因此一个与空表相关的表是空的.")
   (P "这两个结果比较的是表, 因此它们所断言的受限于"
      "一个状态的键所绑定的内容, 并在每个绑定内部受限于该键的操作所诱导的" (_ $simeq $k)
      ": 每个绑定只在其键的等价所遗忘的东西的意义下被恢复, 因此单调的分配器不会被倒回, "
      (Code "free") "不会还原的堆布局也不会被还原, 而已经发出的消息仍然是已发出的. 这正是"
      (Ref "observational-equivalence") "对" (Ref "thm-7") "所施加的界限, 理由也"
      "相同: 物理状态无法按其原样恢复; "
      "系统不在任何键处具体化的位置完全位于演算之外 (" (Ref "def-56")
      "), 而" (Ref "system-boundary") "正是系统决定具体化什么的地方.")
   (P "因此上面的结果对序列不作任何假设. "
      (_^ $I:fraktur Γ (&cup $d $p)) "的见证条件和尊重条件就是" (Ref "lem-57")
      ", 两两独立性就是" (Ref "lem-66") ", 而两者都只依赖于组件"
      "本身: " (Ref "def-56") "固定了每个效应函数的形式, 效应"
      "函数的见证要求每个返回的逆都能撤销, 而余效应的"
      "见证要求每个键都具有交换性 (" (Ref "def-46") "), 这是一条接口性质, "
      (Ref "def-31") "把它变成一个设计流程.")
   (H4. "空间可组合性" #:id "spatial-composability")
   (P "局部空间可组合性让组件遵守自己的规约, 只在"
      "其依赖被提供时激活它, 并对照这些依赖对每次上下文变化进行分类 ("
      (Ref "specification-and-notification") "). 全局形式补充了"
      "对其他纤维作量化的部分: 提供者只在解析了某个绑定的每个"
      "依赖者都已停用之后才撤回该绑定, 而一个转移据以安装"
      "其效应的解析不会在它之下改变. 余效应一侧的两条性质"
      "分别给出这两点, 它们被一起证明, 因为它们是同一个不变式的两半, "
      "即" $omega_n "在时段上的固定性, 这由" (Ref "lem-59")
      "(2)建立. 排序定理是这一固定性在时段中"
      $n "处于" $Active "继而处于" $Unloading "的那部分上所给出的, 而"
      "一致性定理是它在" $n
      "正在安装其效应的那部分上所给出的.")
   ((Theorem #:id "thm-70")
    (B "(排序.)") " 纤维只在其依赖被提供时才开始一个转移:"
    (MBL "(57)" (&=> (&= (^t $step) (RuleAt "L-Begin" $m)) (&models (^t $gamma) $d_m)))
    "进一步设" (bra0 (&cm $b^ $u^)) "是" $m "的一个时段, 对某个"
    (&!= $m $n) "和" (&in $k $d_m) "有" (&= (app (_^ $omega $m $b^) $k) $n)
    ", 设" (bra0 (&cm $b $u)) "是" $n "的包含" $b^ "的时段, 并设"
    $t "取遍" (bra0 (&cm $b^ $u^)) ". 那么"
    (Ol (Li (&= (app (_m^t $omega) $k) $n) ";")
        (Li (&< $b $b^) ", 且若" (bra0 (&cm $b $u)) "关闭, 则" (&< $u^ $u) ";")
        (Li (&in $k (Dom (_n^t $sigma))) ", 且" (app (_n^t $sigma) $k)
            "只被声明" $k "的纤维在" $k "处的操作移动.")))
   ((proof)
    "第一个断言就是L-Begin的前提" (&!= (_m^t $target) $bottom) ", 由"
    (Ref "def-53") ", 它给出" (&models (^t $gamma) $d_m) "."
    (P "(1)就是" (Ref "lem-59") "(2).")
    (P "对于(2), " (&- $b^ $1) "处的L-Begin写入"
       (&= (_^ $omega $m $b^) (_^ $target $m (&- $b^ $1)))
       ", 其值都是提供者, 因此" (&= (_^ $theta $n $b^) (Active $- $-))
       "; " (&- $b $1) "处的L-Begin留下"
       (&= (_^ $theta $n $b) (Reloading $- $- $-)) ", 因此" (&!= $b $b^)
       ", 从而" (&< $b $b^) ", 因为按" (Ref "def-58") "两个时段都由L-Begin开启. 设"
       (bra0 (&cm $b $u)) "关闭并假设" (&<= $u $u^) ". 那么"
       (&in $u (bra0 (&cm $b^ $u^))) ", 因此" (_^ $installed $m $u) ", 并由(1), "
       (&= (app (_^ $omega $m $u) $k) $n) "; 这就是" (_n^u $relied)
       ", 而它为" $u "处的L-Unload所否定. 因此" (&< $u^ $u) ".")
    "对于(3), " $n "是" (^ $gamma $b^) "处" $k "的提供者, 因此"
    (&in $k (Dom (_^ $sigma $n $b^))) ". "
    (bra0 (&cm $b^ $u^)) "中没有" $n "的L-Unload: 若" (bra0 (&cm $b $u)) "关闭, 由(2)它落在"
    (&> $u $u^) ", 若不关闭, " (Ref "lem-59") "(4)使" $n
    "根本没有L-Unload. 由于" (&= (_^ $theta $n $b^) (Active $- $-))
    ", 表1因此使L-Leave成为"
    (bra0 (&cm $b^ $u^)) "内" $n "唯一可能被作用的规则, 而其" $Ψ^t "为" (Id Γ) ", 因此" $n "不撤回任何东西, "
    "并由" (Ref "lem-59") "(1), " (Dom $sigma_n) "在那里保持不变. "
    "另一个纤维的步骤可能移动的是其自身声明所命名的键处的值 (" (Ref "def-56")
    "), 因此对" (app $sigma_n $k) "的写入是一个规约中含" $k
    "的纤维在" $k "处的操作.")
   (P "否则, 一个分布在多个步骤上的转移可能会安装针对一个"
      "已在其下改变了的解析计算出的效应, 而有两个前提防止了这一点. L-Iter和"
      "L-Finish带有" (&= (Named $target $n $gamma) $omega) ", 因此转移"
      "只在其已提交视图仍是其目标视图时才继续, 而L-Divert带有其"
      "否定, 因此目标视图的任何改变都会把纤维带出转移. "
      "两个方向的改变不加区分: 依赖已消失的组件"
      "与依赖已被替换的组件经由同一路径离开, 因为一个"
      "已变为" $bottom "的目标视图与一个已变为某个其他纤维的目标视图"
      "都同样不等于" $omega ".")
   (P "L-Divert的落地分支正是使这一点不能成为关于"
      "每一步的保证的原因: 它落地的迭代所安装的效应是针对一个"
      "不再成立的解析计算出来的. 因此规则所给出的是一个析取, 而"
      "第二个分支正是使第一个分支安全的东西.")
   ((Theorem #:id "thm-71")
    (B "(解析一致性.)") " 设" $n "的一个时段" (bra0 (&cm $b $u))
    "在" $b "开启, 且" (&= (_^ $omega $n $b) $omega) ". 那么" $theta_n "在"
    "时段的一个初始区间" (bra0 (&cm $b $r)) "上为" (Reloading $- $- $-) ", "
    "且转移的每次迭代都针对同一个解析" $omega "运行:"
    (MBL "(58)" (∀ (&in $t (bra0 (&cm $b $r)))
                   (&=> (&in (^t $step) (cur0 (&cm (RuleAt "L-Iter" $n) (RuleAt "L-Finish" $n))))
                        (&= (_n^t $target) $omega))))
    "当纤维离开该区间, 即" (&< $r $u) "时, 以下"
    "恰有一条成立:"
    (Ol (Li (&= (^ $step $r) (RuleAt "L-Finish" $n)) "且"
            (&= (_^ $theta $n (&+ $r $1)) (Active $- $omega)) ";")
        (Li (&= (^ $step $r) (RuleAt "L-Divert" $n)) ", 且时段在某个"
            (&> $u $r) "处关闭, 并有" (&simeq_K (^ $gamma (&+ $u $1)) (app Ψ-chain (^ $gamma $b)))
            ", 如" (Ref "cor-69") "中那样.")))
   ((proof)
    "在" (&- $b $1) "处的L-Begin写入" $Reloading ", 并且由表1, 它是"
    "进入该生命周期状态的唯一规则; 其前提" (&= $theta_n $Inactive) "和"
    (Ref "lem-59") "(4)把它的任何第二次应用都置于时段之外. 因此"
    $Reloading "占据"
    (bra0 (&cm $b $u)) "的一个初始区间" (bra0 (&cm $b $r)) ", 且不会被再次进入. 于是第一个断言就是"
    "表1给予L-Iter和L-Finish的前提" (&= (Named $target $n $gamma) $omega^) ", "
    "再加上由" (Ref "lem-59") "(2)得到的" (&= $omega^ $omega) "."
    (P "对于这一二分, " (^ $step $r) "是一条前提中有"
       (&= $theta_n (Reloading $- $- $-)) "而结论中没有的规则, 表1中"
       "这样的规则有L-Finish和L-Divert; 前者落在" (Active $- $omega)
       ", 后者落在" (Unloading $- $omega) ", 由此" (Ref "lem-59")
       "(4)使L-Unload成为唯一的出口, 而" (Ref "cor-69") "提供了该方程. "
       "落地的L-Divert所贡献的迭代是" $n "自己的迭代之一, 因而属于"
       "该累加器所撤回的映射. 而若" (&= $r $u) ", 序列"
       "结束时转移仍在进行中, 所断言的仅是"
       "第一个断言."))
   (H4. "进展性" #:id "progress")
   (P "把提供者的撤回推迟到其依赖者都消失之后的守卫, 只有在最终会放行时才能给出"
      (Ref "thm-70") ". 注册表的纤维上的一个关系"
      "承载了这一论证.")
   ((Definition #:id "def-72")
    "注册表的名字上的" (Em "优先关系") "是"
    (MBL "(59)" (&:= (&prec $n $m) (&!= (&cap $p_n $d_m) $empty)))
    "即" $n "可能提供" $m "所声明的某个键. 它只读取" $d "和" $p
    ", 由" (Ref "lem-59") "(5), 它们随纤维的条目一同产生, "
    "且之后不再被写入.")
   (P (Ref "thm-73") "和" (Ref "thm-80") "是在" $prec "无环的假设下建立的, "
      "这是一个假设, 而非定义所能给出的: 对于声明了一个它自己所提供的键的组件, "
      (&prec $n $n) "成立. "
      $prec "所排序的是两个纤维的激活, 而不是它们的生存期: "
      (&prec $n $m) "表示" $n "必须先于" $m "变为" $Active
      ", 而提供者比其消费者存活得更久这一点是" (Ref "thm-70")
      "(2), 一个关于带守卫演算的定理.")
   (P "纤维的目标视图既取决于其提供者, 也取决于创建它的纤维. "
      "创建者所写入的是" $tau_n ", 这通过"
      (Ref "def-52") "的原语进行, 而由" (Ref "lem-59") "(5), " $tau "是单调的. 因此在子纤维的整个"
      "存在期间, 创建者至多能使其目标视图转变一次.")
   (P "进展性是关于某条规则适用的断言, 因此它是针对宿主"
      "必须提供的规则来表述的: L-Begin, L-Leave, L-Unload, 落地规则L-Iter和L-Finish, 以及"
      "L-Divert. 它在任何地方都不诉诸L-Divert的中止分支, 后者在"
      (Ref "extensions") "中派上用场.")
   ((Theorem #:id "thm-73")
    (B "(进展性.)") " 假设" $prec "无环, 对每个" $n "有" (&<= (app $len $e_n) $K)
    ", 且序列曾持有的名字的集合" $N " ("
    (Ref "def-65") ") 是有限的; 并设每一步都应用一条生命周期规则. 记" (Sn $n)
    "为作用于" $n "的步骤数, 并记"
    (MBL "(60)" (&:= (Vn $n) (&abs (cur0 (&: $t (&!= (_n^t $target)
                                                     (_^ $target $n (&+ $t $1))))))))
    "为其目标视图转变的次数. 那么"
    (Ol (Li (I "(无死锁.)") " " (&neg (^t $quiet)) "蕴涵某条生命周期"
            "规则在" (^t $gamma) "处适用;")
        (Li (I "(终止性.)") " "
            (&<= (Sn $n) (&i* (@+ $K $3) (@+ (Vn $n) $1)))
            ", 且" (Vn $n) "和" (sum $n (Sn $n)) "都是有限的."))
    "因此, 每个极大的生命周期步骤序列都终止于一个静止状态.")
   ((proof)
    (I "无死锁.") " 设" (&neg (^t $quiet)) ", 于是某个纤维" $n "不满足"
    (Ref "def-53") "的" $quiet "的任何一个子句. 对照表1考察"
    "它此时可能属于的四种情况:"
    (Ul (Li (&= (_n^t $theta) $Inactive) "且" (&!= (_n^t $target) $bottom)
            ": L-Begin适用;")
        (Li (&= (_n^t $theta) (Reloading $- $- $omega_n)) "且"
            (&= (_n^t $target) $omega_n) ": L-Iter和L-Finish中由"
            (app (_n^t $i) (^t $gamma)) "的值所选定的那一个适用;")
        (Li (&= (_n^t $theta) (Reloading $- $- $omega_n)) "且"
            (&!= (_n^t $target) $omega_n) ": L-Divert适用, 它让该迭代落地"
            "而非中止;")
        (Li (&= (_n^t $theta) (Active $- $omega_n)) "且"
            (&!= (_n^t $target) $omega_n) ": L-Leave适用."))
    "设没有纤维属于其中任何一种情况, 于是剩下某个" $m_0 "满足"
    (&= (_^ $theta $m_0 $t) (Unloading $- $-)) ". 如下构造" (&cm $m_0 $m_1 $..h)
    ": 给定处于" $Unloading "的" $m_j ", 要么"
    (&neg (_^ $relied $m_j $t)) ", 此时L-Unload适用于" $m_j
    "且构造停止, 要么存在" (&!= $m_j+1 $m_j) "和" $k_j "使得"
    (_^ $installed $m_j+1 $t) "且" (&= (app (_^ $omega $m_j+1 $t) $k_j) $m_j)
    ". 在后一种情形中"
    (MB (&sube (&in $k_j (&cap (_ $d $m_j+1) (Dom (_^ $sigma $m_j $t))))
              (&cap (_ $d $m_j+1) (_ $p $m_j))))
    "其中第二个包含关系是" (Ref "thm-70") "(3)在" $t "所在的" $m_j+1
    "的时段处的应用, 因此" (&prec $m_j $m_j+1) ". 此外"
    (&!= (_^ $target $m_j+1 $t) (_^ $omega $m_j+1 $t)) ": 处于" $Unloading
    "的纤维在定义" (_ $sigma $gamma) "的并之外, 因此在"
    (^t $gamma) "处" $k_j "要么未被提供, 要么由" $m_j "以外的纤维提供. 假如"
    $m_j+1 "处于" $Active "或" $Reloading ", 它就会属于被排除的四种情况之一, "
    "因此它处于" $Unloading ", 构造继续. 诸" $m_j
    "是" $prec "-递增的, 因而由无环性两两不同, 而" (Dom (^t $F))
    "是有限的, 因此构造会停止."
    (P (I "终止性.") " 两个断言给出" (Sn $n) "的界.")
    (P "(A) 在" (_n^t $target) "恒为"
       $omega^* "的极大区间上, 至多有" (&+ $K $3) "个步骤作用于" $n ". 读表1中" $theta_n
       "的各列, 从满足" (&!= $omega $omega^*) "的" (Active $- $omega)
       "出发, 纤维执行一次L-Leave和一次L-Unload, 然后若" (&!= $omega^* $bottom)
       ", 再执行一次L-Begin和至多" (&<= (app $len $e_n) $K) "次落地; 从针对某个"
       (&!= $omega $omega^*) "的" $Reloading "出发, 它以一次L-Divert代替"
       "L-Leave, 而从任何其他状态出发, 则执行该序列的一个后缀. 区间中不再有别的"
       "L-Divert或L-Leave, 因为L-Begin写入的" $omega "就是"
       (&= (_n^t $target) $omega^*) "本身, 而在" (Active $- $omega^*)
       "处以及在满足" (&= $omega^* $bottom) "的" $Inactive "处, 根本没有规则适用.")
    (P "(B) 若" (&!= (_n^t $target) (_^ $target $n (&+ $t $1))) "且步骤" $t
       "作用于" $m ", 那么要么" (&prec $m $n) ", 要么步骤" $t "写入" $tau_n
       ". 由" (Ref "def-53") ", " (_n $target) "的值是" $tau_n
       ", 生命周期状态以及提供者的表的定义域的函数, 而从不是"
       "某个绑定值的函数; 提供者满足" (&in $k (&cap (Dom $sigma_m) $d_n))
       ", 从而" (&prec $m $n) ", 而由" (Ref "lem-59") "(1), 表的定义域只在"
       "作用于其自身纤维的步骤中改变. 无环性在第一种情形中给出" (&!= $m $n)
       ", 而" (Ref "lem-59") "(5)的单调性使"
       "第二种情形对每个纤维只在一个" $t "处出现.")
    "由(A), 区间的个数使" (Sn $n) "满足"
    (&<= (Sn $n) (&i* (@+ $K $3) (@+ (Vn $n) $1)))
    ", 而由(B), " (_n $target) "的每次转变要么消耗一个严格"
    $prec "-低于" $n "的纤维的一步, 要么是" $tau_n "所允许的唯一一次转变, 因此"
    (&<= (Vn $n) (&+ $1 (sum (&prec $m $n) (Sn $m)))) ". 由于" $prec
    "无环且" $N "有限, 递归"
    (MB (&:= (Bn $n) (&i* (@+ $K $3)
                         (pare (&+ $2 (sum (&prec $m $n) (Bn $m)))))))
    "是良基的, 并定义了满足" (&<= (Sn $n) (Bn $n)) "的" $B "; 因此" (Vn $n)
    "是有限的, 且" (&<= (sum $n (Sn $n)) (sum $n (Bn $n)))
    ". 由(1), 一个不能再延伸的序列是静止的.")
   (P $N "的有限性是假设的, 而非推导出的, 而组件上的一个"
      "条件就能给出它. 宿主持有的组件是在任何东西运行之前就给定的有限多个程序, "
      "因此如果没有组件能够 (无论多么间接地) 实例化它自己的一个纤维, "
      "那么实例化就构成一棵深度有界的"
      "树, 而" (&<= (app $len $e_n) $K) "限制了它的分支数. "
      "该假设所排除的是一个无界地实例化自身的组件.")
   (P "目标记录的是提供纤维, 而不是一个布尔值, 而在"
      "O-Insert的单一来源纪律下, 两者驱动同样的转移, 因为在那里一个键"
      "只有一个可能的提供者. 视图提供了上述结果的词汇, "
      (Ref "thm-70") "和" (Ref "thm-71") "都谈及"
      "一个纤维据以激活的解析, 而且正是视图使这些结果在"
      (Ref "isolation-and-interception") "的作用域化解析下依然成立, 在那种解析下一个键在不同的域中"
      "解析到不同的提供者, 而提供不再决定"
      "视图. 实现承载了这种作用域化, 并把视图保存在"
      (Code "fiber.committed") " (" (Ref "component-lifecycle") ") 中.")
   (H4. "合流性" #:id "confluence")
   (P "到目前为止的结果都是关于单个纤维的. 刻画"
      "系统整体的性质是, 其动态历史不留痕迹: 无论运行中的系统经历了"
      "怎样的激活与停用序列, 它静止时所处的状态, "
      "就是假如每个最终处于活动状态的组件都按依赖顺序只加载一次且从不卸载, "
      "同样的插入和退役所会产生的那个状态. 生命周期关系是合流的, "
      "而它收敛到的正规形式就是静态组装的那个. 对于动态组合而言, "
      "这类似于变更传播为增量计算所建立的"
      "与从头求值的一致性 " (Cites "47") ".")
   (P "该断言只关乎" $--> ". 编排步骤是输入, 给定不同输入的两个序列"
      "会因为无趣的原因落在不同的地方; 问题在于"
      "生命周期规则能否被弄得结果不一致, 这些规则在下一步由哪个纤维"
      "执行, 以及一个" $Reloading "纤维走哪个出口这两点上是不确定的. "
      "哪个纤维提供一个键不在这些选择之中, 因为一个键只有一个可能的"
      "提供者 (" (Ref "def-50") "), 所以调度挑选的是顺序和出口, 别无"
      "其他.")
   (P "首先需要三条引理. 第一条在不涉及任何步骤序列的情况下确定最终处于"
      $Active "的纤维的集合, 正是这一点使它成为"
      "输入的函数, 而不是调度的函数.")
   ((Definition #:id "def-74")
    "一个纤维在" $gamma "处是" (Em "被支撑的") ", 如果它未退役, "
    "实例化它的纤维是被支撑的, 且它声明的每个键都由一个被支撑的"
    "纤维提供. " (Dom $F_γ) "上的" (Em "支撑关系") "是这些子句"
    "所读取的两个关系的并,"
    (MBL "(61)" (&:= (&lhd $m $n) (&disj (&prec $m $n) (&= (_n $pi) $m))))
    "在它良基的地方 (" (Ref "lem-75") "), 我们记" $A "为"
    (Em "支撑集") ", 即在" $gamma "处被支撑的纤维:"
    (MBL "(62)" (&:= (&in $n $A)
                     (&conj (&neg $tau_n)
                            (@disj (&= (_n $pi) $root) (&in (_n $pi) $A))
                            (∀ (&in $k $d_n) (∃ (&in $m $A) (&in $k $p_m))))))
    "其中" (&= (_n $pi) $root) "标记一个由编排者插入的纤维, 否则"
    (_n $pi) "是其激活实例化了" $n "的纤维. 这些子句除"
    (&cm $tau $pi $d $p) "外不读取任何字段. 两个半部分都把一个纤维与紧挨在它"
    "下面的纤维相关联, 是父纤维而非祖先, 是直接提供者而非"
    "传递的提供者, 因为子句读取的正是这些; 当下面的结果需要一个"
    "序时, 它们取传递闭包, 其极小元, 极大元和"
    "线性化与" $lhd "的相同.")
   (P "这些子句引用了" $A "本身, 因此该定义是沿着" $lhd
      "的递归, 而下面的引理使它成为一个有解的递归.")
   ((Lemma #:id "lem-75")
    (B "(支撑是良基的.)") " 设" $prec "无环, 并设" $gamma
    "由一个步骤序列到达. 那么" $lhd "是良基的, 且" $A
    "是" (Ref "def-74") "的唯一解, 只是" (&cm $tau $pi $d)
    "和" $p "的函数.")
   ((proof)
    "按引入每个名字的O-Insert的下标对" (Dom $F_γ) "中的名字排序, "
    (Ref "def-58") "通过让序列从空注册表开始而提供了这一下标. "
    $lhd "的父纤维半部分在该下标上递降: O-Insert以"
    (&in $pi (Dom $F_γ)) "为前提, 因此父指针所命名的是一个更早引入的"
    "纤维, 而迭代父指针在有限步内就能到达一个名字的全部祖先. "
    "因此一个环必须用到" $prec ", 而由于" $prec "无环, 它必须混合"
    "两者, 这需要某个" $m "声明一个" $m "自己子树中的纤维"
    "可能提供的键. 这样的纤维由" $m "或"
    $m "的某个后代的激活实例化, 因而处于" $m "的L-Begin之后的某一步; 该L-Begin以"
    (&models $gamma $d_m) "为前提, 因此提供该键的纤维在此之前就已处于" $Active
    ", 而" (Ref "def-63") "的条款(2)使该键不存在第二个"
    "可能的提供者. 因此本会闭合该环的纤维永远不会被"
    "引入, 而这条边不在" (Dom $F_γ) "中. 良基递归只有"
    "一个解, 而这些子句只读取这四个字段.")
   (P "最后一个子句读取的是" $p ", 即组件可能提供的键, 而目标"
      "读取的是" (Dom (_ $sigma $gamma)) ", 即其纤维已安装的键, 而"
      (Ref "def-48") "只通过" (&sube (Dom $sigma_n) $p_n) "把两者联系起来. "
      "因此一般而言, 支撑集过近似了" $Active "纤维, 而弥合这一差距的"
      "条件如下.")
   ((Definition #:id "def-76")
    "组件" (tu0 $d $p $e) "称为" (Em "在其提供上完全的") ", 如果它的每次"
    "完成的激活都已安装了" $p "的每个键, 从而"
    "在实例化它的每个" $Active "纤维处都有" (&= (Dom $sigma_n) $p_n) ".")
   (P "这是一个仅关于组件的条件, 既不涉及生命周期状态, 也不涉及"
      "步骤, 而独立性 (" (Ref "lem-66") ") 已经限制了它可能失败的程度: 假如"
      "某个组件只在另一个组件的效应所到达的上下文状态处才安装某个键, "
      "它的前向映射就不会与那个组件的前向映射交换, 因此纤维"
      "安装的键由其组件而不是由调度确定. 完全性补充的"
      "是, 这个确定的集合是整个" $p ", 而不是它的一个真子集.")
   ((Lemma #:id "lem-77")
    (B "(静止时的支撑.)") " 设" $prec "无环, 设"
    (app $quiet $gamma) ", 并设" $gamma "的每个组件都在其提供上完全 ("
    (Ref "def-76") "). 那么支撑集就是" $Active "纤维的集合:"
    (MBL "(63)" (&= $A (cur0 (&: $n (&= $theta_n (Active $- $-)))))))
   ((proof)
    "记" $A^ "为右边. " (Ref "def-53") "的" $quiet "只留下"
    $Inactive "和" $Active "两种状态, 并读作"
    (MB (&<==> (&in $n $A^) (&!= (Named $target $n $gamma) $bottom)))
    "由" (Ref "def-53") ", 右边恰好在" (&neg $tau_n)
    "且每个" (&in $k $d_n) "都位于" (Dom (_ $sigma $gamma)) "中时成立, 而由"
    (Ref "def-76") ", " (&= (Dom (_ $sigma $gamma)) (Cup (&in $m $A^) $p_m))
    ". 中间的子句是目标不再携带的那个, 而实例化"
    "提供了它: 满足" (&!= (_n $pi) $root) "的纤维只由"
    (_n $pi) "的激活实例化, 而若" (&!in (_n $pi) $A^) ", 那么" (_n $pi)
    "不处于" $Active ", 因此它的累加器已经运行, 并按"
    (Ref "def-52") "使" $n "退役, 给出" $tau_n ". 因此" $A^ "满足"
    (Ref "def-74") "的子句, 而" (Ref "lem-75") "表明它们只有一个解, 因此"
    (&= $A $A^) ".")
   ((Lemma #:id "lem-78")
    (B "(换位.)") " 设" (^t $F) "是良构的, 并设步骤" $t "和"
    (&+ $t $1) "作用于不同的纤维" $m "和" $n "."
    (Ol (Li "若两者都应用激活规则, 即L-Begin, L-Iter或L-Finish, "
            (_m $e) "与" $e_n "独立 (" (Ref "def-65") "), 且步骤"
            (&+ $t $1) "在" (^t $gamma) "处可应用, 那么步骤" $t "在步骤"
            (&+ $t $1) "从" (^t $gamma) "产生的状态处可应用, 且两种"
            "顺序到达同样的" (^ $gamma (&+ $t $2)) ".")
        (Li "若步骤" $t "在" $m "处应用激活规则, 步骤" (&+ $t $1)
            "在" $n "处应用编排规则, 且步骤" $t "不实例化" $n
            ", 那么对这两步同样成立.")))
   ((proof)
    "对于(1), 由表1, " $m "的步骤写入" $theta_m ", 并在"
    (&in $Ψ^t (𝔐 (_m $e))) "范围内写入" (&cup $d_m $p_m)
    "的键处的表. 因此它不触及" $theta_n "和" (_n $i) ", 并由"
    (Ref "def-42") "的条款(2), 也不触及" (_n $i)
    "产生的逆和延续, 因此只剩下步骤" (&+ $t $1) "中提到"
    (_n $target) "的前提需要检查. 其退役半部分不会失效, 因为没有激活"
    "规则写入" $tau ". 其解析半部分也不会移动: " (_n $target)
    "读取生命周期状态和表的定义域, 其中" $Ψ^t "只移动"
    (Dom $sigma_m) " (" (Ref "lem-59") "(1)); 步骤" (&+ $t $1)
    "在" (^t $gamma) "处可应用, 这使每个" (&in $k $d_n) "都在"
    (Dom (^t $sigma)) "中, 而" (Ref "def-63") "的条款(2)使提供"
    "这样一个" $k "的纤维成为唯一能提供它的纤维, 因此" (&!in $k $p_m) ", 且"
    $d_n "的键处没有定义域移动. 反方向的同样论证使步骤" $t
    "保持可应用. 最后, 由" (Ref "def-42") "的条款(1), " (&in $Ψ^t (𝔐 (_m $e))) "与"
    (&in (^t+1 Ψ) (𝔐 $e_n)) "交换"
    ", 而两个" $edit "写入的是不同纤维的控制字段, 因此无论顺序如何, "
    "复合都相同."
    (P "对于(2), 由表1, 编排步骤有" (&= (^t+1 Ψ) (Id Γ)) ", 因此"
       "两个状态映射直接交换, 而它的" (^t+1 $edit) "只在" $n "处写入" $tau_n "或"
       (Dom $F_γ) ", 激活步骤既不读取也不写入这些: "
       "后者的前提读取" (&cm $theta_m (_m $i) $tau_m) "和"
       (_m $target) ", 而新的" $n "的O-Insert不移动任何目标, 因为新纤维"
       "什么也不提供, 而" $n "的O-Retire或O-Remove让"
       (_ $sigma $gamma) "保持原状, 因为在前一种情形中" $n "处于" $Inactive ", 在后一种情形中"
       "其表不受影响. 因此步骤" $t "保持可应用. "
       "反之, 编排步骤的每个前提要么在" $n
       "处读取, 而步骤" $t "不写入那里, 要么是O-Insert的两个前提之一, "
       "较小的注册表只会放宽它, 由此它在" (^t+1 $gamma)
       "处的可应用性蕴涵它在" (^t $gamma) "处的可应用性; 这里正是步骤" $t "不实例化"
       $n "这一点使" $n "在O-Retire和O-Remove要求它存在的" (^t $gamma) "处存在."))
   ((Lemma #:id "lem-79")
    (B "(删除.)") " 设每个组件都在其提供上完全 (" (Ref "def-76")
    "), 设步骤序列到达一个静止的" (^T $gamma) ", 设"
    (bra0 (&cm $b $u)) "是" $n "的一个会关闭的时段, 设任何满足"
    (&prec $n $m) "的" $m
    "的时段都不在序列中关闭, 并设" $n
    "在" (bra0 (&cm $b $u)) "期间实例化的纤维都没有时段. 记" $R
    "为这些实例化所取用的名字. 那么删去" (bra0 (&cm $b $u)) "中作用于" $n
    "的步骤, 连同作用于" $R "中名字的每个步骤, 会留下一个步骤序列, 它到达的状态与" (^T $gamma)
    "是" $simeq_K "-相等的, 且在" $R "之外与它是" $simeq "-相等的.")
   ((proof)
    (I "被删除的步骤让状态保持原样.") " 设"
    (&< $t_1 $..c $t_l) "是" (bra0 (&cm $b $u)) "中作用于" $n "以外的纤维的步骤. "
    (Ref "cor-69") "读作"
    (MB (&simeq_K (^ $gamma (&+ $u $1)) (app Ψ-chain (^ $gamma $b))))
    "其右边正是" (bra0 (&cm $b $u))
    "中保留下来的步骤单独产生的结果, 因为" (&simeq_K (^ $gamma (&- $b $1)) (^ $gamma $b))
    ", 而它们的" $edit "写入的是" $n
    "以外的, 删除不触及的纤维的控制字段. 由表1, " $n
    "被删除的步骤除" $theta_n "外不编辑任何字段, 而" (Ref "lem-59") "(4)在" $u "处把它恢复为"
    $Inactive ", 它在" (^ $gamma (&- $b $1)) "处也正持有这个值."
    (P (I "一个不变式承载了后缀.") " 记" (γ′^ $t) "为保留下来的步骤"
       "在对应于" $t "的位置所到达的状态. 我们断言, 对每个"
       (&> $t $u) ", 有" (&simeq_K (^t $gamma) (γ′^ $t)) ", " $R
       "中的每个名字在" (^t $gamma) "处都是残留的, 且在" (γ′^ $t) "中不存在, 并且两个"
       "状态在" $R "之外的每个名字的每个字段上都一致. 在"
       (&= $t (&+ $u $1)) "处, 这就是上一段, 再加上" (Ref "def-52")
       ", 它使" $R "的每个名字被在" $u "处运行的累加器退役"
       ", 处于" $Inactive "且持有一个空表, 因为由假设, " $R
       "的纤维没有时段. 归纳步骤就是对" $R "的每个名字依次应用" (Ref "lem-62")
       "(1): 作用于" $R
       "之外的步骤在两个状态处有相同的前提, 再次到达" $simeq_K
       "-相等的状态, 并让" $R "的条目保持残留. 作用于"
       $R "中名字的步骤是被删除的步骤之一, 而" (Ref "lem-62") "(2)说明了为什么它必须被"
       "删除而不能保留: 对不存在的名字的O-Retire或O-Remove没有可作用的"
       "纤维; 再由(1), 这样的步骤不移动" $R
       "之外的任何字段, 因此丢弃它保持了不变式. 因此最终状态是" $simeq_K
       "-相等的, 且在" $R "之外相等.")
    (I "没有保留下来的步骤失去前提.") " 作用于"
    (&!in $m (&cup $R (cur0 $n))) "的步骤只通过"
    (Named $target $m $gamma) "或" (Named $relied $m $gamma) "读取" $n ". 当"
    $m "声明一个" $n "所提供的键时, 前者依赖于" $n ", 从而" (&prec $n $m) "; 当"
    $n "实例化了" $m "时也是如此, 这使" (&in $m $R) ". 在第一种情形中, 由假设, " $m
    "的时段不关闭, 因此它在" (^T $gamma) "处是开启的, 在那里"
    $quiet "给出" (&= $omega_m (_^ $target $m $T)) ", 而" (Ref "lem-77")
    "把它的值置于" $Active "纤维之中, 而" $n "不是这样的纤维; 由于一个键"
    "至多有一个可能的提供者, " $n "在" $m
    "的L-Begin处也没有提供" $d_m "的任何键. 后者只通过" $omega_n
    "的值读取" $n ", 而删除该时段只会使" $relied "变为假, 这放宽了"
    "L-Unload上的守卫, 而不是阻止它. 这样的步骤对" $R
    "中名字的读取由该不变式覆盖.")
   ((Theorem #:id "thm-80")
    (B "(合流性.)") " 设一个步骤序列到达一个静止的" (^T $gamma)
    ", 设每个组件都在其提供上完全 (" (Ref "def-76") "), 并设" $A
    "如" (Ref "def-74") "中所定义. 那么"
    (Ol (Li (I "(规范形式.)") " 在归约撤回其条目的那些名字的意义下, " (^T $gamma) "可以"
            "从" (^ $gamma $0) "经由这样一个序列到达: 它"
            "按原来的顺序执行同样的编排步骤, 其中作用于"
            "编排者插入的纤维的那些步骤先于每个生命周期步骤, 其余的每一步都"
            "跟在实例化了它所作用的纤维的那一步之后, 并且对于"
            $A "的一个线性化" $lhd "的枚举" (&cm $n_1 $..h $n_k)
            ", 它按该顺序执行每个" (_ $n $i) "的一个时段.")
        (Li (I "(合流性.)") " 从" (^ $gamma $0)
            "出发, 执行同样编排步骤的任意两个这样的序列, 所到达的状态在作"
            (Ref "lem-61") "中那样的重命名之后, 由" (Ref "def-58") "的" $simeq
            "相关, 从而也由" $simeq_K "相关.")))
   ((proof)
    "对于(1), 序列中的时段分为两类: 会关闭的, 以及"
    "在" (^T $gamma) "处仍然开启的, 由" (^T $quiet) "和" (Ref "lem-77")
    ", 后者恰是" $A "的每个纤维各一个时段."
    (P (I "关闭的时段先处理, 对其数目归纳.") " 在每个阶段, 选取"
       "一个纤维" $n "的关闭时段, 该纤维在时段仍会关闭的纤维中是" $lhd
       "-极大的; 由" (Ref "lem-75") "和" $N
       "的有限性, 这样的时段存在. 于是" (Ref "lem-79") "的三个假设得到满足. 由极大性, 没有满足"
       (&prec $n $m) "的" $m "有关闭的时段. 而" $n
       "在" (bra0 (&cm $b $u)) "期间实例化的纤维都没有时段: 这样的纤维"
       "被在" $u "处运行的累加器退役 (" (Ref "def-52") "), 并由"
       (Ref "lem-59") "(5)保持退役, 因此它的目标视图为" $bottom ", 而"
       (Ref "lem-77") "把它置于" $A "之外, 因此它在"
       (^T $gamma) "处没有开启的时段; 而" $lhd "通过其父指针把它与" $n "相关联, 因此"
       "由极大性它也没有关闭的时段. 该引理移除这个时段, 连同"
       "它所实例化的名字的步骤, 使" (^T $gamma) "在这些名字的意义下"
       "保持原样. 度量减少一, 因此最终不再剩下关闭的时段.")
    (P (I "位于" $A "之外的纤维不执行任何生命周期步骤.") " 由" (Ref "lem-77") "和" (^T $quiet)
       ", 它在" (^T $gamma) "处没有开启的时段, 而现在也不再剩下"
       "关闭的时段, 因此它根本没有时段, 并且始终处于" $Inactive "; L-Begin是"
       "在那里唯一适用的规则, 而应用它就会开启一个时段.")
    (P (I "接下来处理编排步骤.") " 作用于编排者"
       "插入的纤维的编排步骤可以越过另一个"
       "纤维的生命周期步骤向前移动一位, 这由" (Ref "lem-78") "(2)给出, 该引理适用, 因为" $A
       "中纤维的步骤不会实例化这样的名字: 实例化取用的是新名字, 而这里的名字"
       "是原序列中某个O-Insert引入的. 与同一纤维的生命周期步骤之间"
       "无需交换, 因为" $n "的O-Insert已经"
       "先于" $n "的每一步, 而" $n "的O-Retire或O-Remove只在"
       $A "之外适用, 而那里不执行生命周期步骤. 依次把每个这样的步骤移到最前面, "
       "保持了它们的相对顺序. 作用于某次激活所实例化的纤维的编排步骤"
       "不能移到最前面, 因为它的前提要求该纤维"
       "存在, 因此它留在实例化把它放置的地方; 由上一段, 它作用于" $A
       "之外, 因此由" (Ref "lem-78") "的同一条款, 它与它和"
       "实例化之间的一切交换.")
    (P (I "各时段被排序并变得连续, 对" (&abs $A) "归纳.")
       " 设" $n_1 "在" $A "中是" $lhd "-极小的. 那么" (&= (_ $d $n_1) $empty)
       "且" (&= (_ $pi $n_1) $root) ", 因为" (Ref "def-74") "把"
       (_ $d $n_1) "中某个键的提供者以及实例化" $n_1 "的纤维置于" $A "中, 而" $lhd
       "把两者都置于" $n_1 "之下. 因此" (_ $target $n_1) "不读取其他纤维的任何字段, "
       "并且由于不再有编排步骤写入" (_ $tau $n_1) ", 也没有"
       $n_1 "之下的纤维去使它退役, 它是常量. 作用于" $n_1 "的每一步都是"
       "激活步骤, 因为没有时段关闭, 而它的其余前提读取"
       (_ $theta $n_1) "和" (_ $i $n_1) ", 由表1, 只有" $n_1 "写入这些; 因此每一步"
       "都在每个更早的状态处可应用, 而" (Ref "lem-78") "把它向前移动一位"
       "而不移动终点. 其独立性假设得到满足, "
       "因为与" $n_1 "纠缠的纤维都不在越过的区域中执行步骤"
       -- (&= (_ $d $n_1) $empty) "使" $n_1 "没有提供者, 而"
       "声明" (_ $p $n_1) "中某个键的纤维在" $n_1 "处于"
       $Active "之前目标为" $bottom ", 因此它的步骤都在" $n_1 "的最后一步之后" -- "而"
       (Ref "lem-66") "使其他每一对都独立. 其他纤维中先于"
       $n_1 "的某一步的步骤数在每次应用时减少一, 因此"
       $n_1 "的时段成为一个初始的连续块. 论证在块之后的后缀上对"
       (&\\ $A (cur0 $n_1)) "重复, 在那里" $n_1
       "始终处于" $Active "且不再执行步骤, 因此它也贡献一个"
       "常量" $target "; 后来的" $n_j "所声明的提供者位于更早的"
       "块中, 且不在后缀中执行步骤, 因此上面的纠缠论证在"
       "每个阶段都成立. 由此产生的枚举在构造上就线性化了" $lhd ".")
    "对于(2), 两个序列都由(1)归约为一个规范序列, 而两次归约"
    "在重命名的意义下遍历同一个" $A ". " (Ref "def-74") "读取" (&cm $tau $pi $d)
    "和" $p ", 其中后三者随纤维的条目一次性写入 ("
    (Ref "lem-59") "(5)), 因此需要看到的是, 同样的名字以同样的"
    (&cm $d $p) "和" $pi "产生, 且同样的名字"
    "被退役. 由假设, 两个序列共享插入. 它们也共享实例化"
    ": " $A "中纤维的一次激活在其每次迭代处实例化"
    "迭代器在那里所命名的组件, 而交错的步骤使其保持"
    "不变" -- "对于与激活纤维不纠缠的纤维, 是" (Ref "def-42") "的条款(2) ("
    (Ref "lem-66") "), 而" (Ref "lem-67") "(3)使纠缠的"
    "纤维在激活运行期间没有" (&!= Ψ (Id Γ)) -- "因此一个"
    $A "-纤维之下的实例化树是该纤维的组件的函数; "
    "这些实例化取用的名字不是共享的, 正是在这里应用"
    (Ref "lem-61") ", 通过一个双射匹配两棵树. 而退役"
    "要么是编排步骤, 是共享的, 要么是累加器执行的O-Retire, 它"
    "恰好使同一次激活所实例化的名字退役. 两个"
    "线性化" $lhd "的枚举相差若干对不可比较时段的换位; "
    (Ref "lem-78") "使每个终点在" (Ref "def-58") "的" $simeq
    "意义下保持不变, 而" (Ref "lem-60") "把随后的步骤沿该"
    "关系传递, 因此两个规范序列一致. 结合"
    (Ref "thm-73") "的终止性, 生命周期关系因此具有唯一的正规形式.")
   (P "该定理正是让我们可以把Cordis应用当作静态组装的"
      "来推理的依据. 一个添加组件, 移除组件, 替换"
      "提供者, 又撤销替换的编排者, 保证会到达它"
      "在一开始就写下最终组合时所会得到的状态, 而推理哪些余效应在作用域中的组件"
      "作者可以只对静止状态进行推理. 它也划定了该保证的界限: 它谈论的是状态, 而不是"
      "系统沿途产生的发出, 这正是" (Ref "system-boundary")
      "在获取 (在边界内被追踪) 与发出 (穿越边界) 之间"
      "所作的区分.")
   (H3. "扩展" #:id "extensions")
   (P "我们给出演算的四个扩展, 每个都已在" (Ref "implementation-and-case-study")
      "的实现中实现, 并且每个都保持" (Ref "metatheory") "的结果不变.")
   (P (B "异步.") " 规则是同步的: 一步的状态映射" $Ψ^t " ("
      (Ref "def-58") ") 在该步被整体应用, 环境只在一个映射与下一个映射之间变动. "
      "在异步宿主中, 迭代和逆产生future, 因此一个进行中的映射无论是否仍被需要都会运行至完成, "
      "而L-Divert的中止分支不是这样的宿主能够提供的. 这样的宿主是" (Em "惯性的")
      ": 对于L-Divert, 它只取落地分支, 而一个目标视图在某次迭代期间发生转变的纤维, "
      "会在该迭代落地之后从" $Unloading "停用, 并持有它所产生的逆. "
      "因此惯性是对宿主可以采取L-Divert的哪个分支的限制; " (Ref "metatheory")
      "的每个结果都对所有步骤序列量化, 从而涵盖惯性的序列, 而" (Ref "thm-73")
      "无处诉诸中止分支, 因此受惯性约束的宿主仍然会静止. 进行中的逆不需要惯性的对应物: "
      "规则从不拒绝停用, " $Unloading "只由L-Unload离开, 且对目标视图没有前提; "
      "而落在累加器的应用期间的另一个纤维的步骤, 与尚未应用的逆交换, 依据的是"
      (Ref "thm-68") "所依赖的论证 (" (Ref "def-65") ", " (Ref "lem-67") ", " (Ref "lem-66")
      "), 因此分布在一段区间上的应用所到达的状态, 在" $simeq_K
      "意义下就是一步应用所到达的状态. 停用也可以直接链回激活: "
      "累加器运行目标视图所变成的任何东西, 而从" $Inactive "可以立即接一个L-Begin, "
      "这就是实现中" (Code "reload") "与" (Code "unload") "的相互链接 ("
      (Ref "component-lifecycle") ").")
   (P (B "失败.") " 组件安装的效应会延伸到追踪它们的上下文之外, 而它们触及的某个位置可能拒绝: "
      "已被绑定的端口, 不存在的文件, 不应答的对端. 细化迭代器, 使一次迭代可以"
      (Em "抛出") "错误而不是产生一个三元组, "
      (&-> Γ (appl $Either Ξ (&c* Γ (par0 Γ->Γ) (Maybe $I:fraktur))))
      ", 其中" Ξ "是一个错误的集合, 见证只约束" $Right "情形, 因为抛出没有需要撤销的东西. "
      "抛出经由一个去掉了关于目标视图的前提的中止L-Divert的路线离开" $Reloading
      ", 由迭代而非环境选择中止: 纤维带着累积到失败的迭代为止的累加器转入" $Unloading
      ", 到达" $Inactive "时没有安装任何东西 (" (Ref "cor-69") "), 而退出把错误作为一个"
      (Em "结果") "写到纤维上. 结果扣留重新进入: L-Begin被理解为要求纤维无错误, "
      "因此抛出过错误的效应函数不会在未改变的环境下被重试, 而" $quiet
      "无论目标视图如何都接纳失败的纤维; 失败同样留在纤维上而不传播到其父纤维, "
      "让兄弟纤维继续运行. 重试是一次修订: 配置一段中重新插入的纤维开始时没有结果. "
      "保持性与恢复不变地成立, 因为抛出经由每次停用都走的同一条" $Unloading "路线离开. "
      "合流性排除失败的纤维, 而且必须如此: 一次迭代是否抛出取决于它遇到的状态, "
      "因此一种调度可能使某个纤维失败, 而另一种调度使它完成, "
      "于是两个静止状态在该纤维的生命周期状态上不同, 并且由" (Ref "cor-69")
      ", 在其他方面没有不同. 实现中的" (Code "FAILED")
      "状态承载这一结果 (" (Ref "component-lifecycle") ").")
   (P (B "隔离.") " " (Ref "components-and-fibers") "在一个共享的域中读取每个键, "
      "并指出了携带域的演算会做出的放宽: 提供只需在一个域内不相交, 而非完全不相交, "
      "每个声明的键都对照声明它的纤维的域来解析. 对于在纤维插入时固定的域, "
      "放宽后的演算就是在更大的键集合上解读的现有演算. 取键集合为" (&c* $K $R)
      ", 每个对" (tu0 $k $r) "携带其底层键的值集合" (V_ $k)
      "和操作" (A_ $k) ", 使得" (_ $simeq (tu0 $k $r)) "就是" (_ $simeq $k)
      ", 在" (Ref "def-44") "的意义下可交换的键在每个域上都是可交换的, "
      "而一个对上的余效应继承其底层键的见证 (" (Ref "def-46") "). 于是一个在域表"
      $rho "下插入的纤维声明并提供对, 其接口中的键" $k "代表"
      (tu0 $k (app $rho $k)) "; O-Insert的最后一个前提在对上解读, 就是域内的不相交性, "
      "在不同域中提供同一个键的两个纤维提供的是不同的对, 而唯一共享的域就是对角线"
      (tu0 $k $k) ", 不在" (Dom $rho) "中的键解析到它自己的域 ("
      (Ref "def-24") "). 对规则而言, 键与名字一样是原子的: 没有规则计算键, "
      "检查其结构, 或以相等之外的任何方式关联两个键, 因此规则与" (Ref "metatheory")
      "的结果原样适用于" (&c* $K $R)
      ". 这种解读止步于" $isolate "本身 (" (Ref "def-25")
      "), 它在一个运行中的上下文上重新指定" $rho ": 在配对之下, "
      "重新指定会把一个声明从一个对移到另一个对, 而" $d_n "和" $p_n
      "随纤维的条目只写入一次 (" (Ref "lem-59") "(5)), 因此一个域在运行时改变的纤维, "
      "就是接口已经改变的纤维, 这是配置一段所承载的修订. 拦截 (" (Ref "def-26") ") "
      "不需要扩展: 元数据调整的是绑定如何被使用, 而非键解析到什么, 它在访问绑定时被查阅, "
      "并随承载它的上下文一起被丢弃, 因此没有前提读取它, 纤维也没有任何字段持有它.")
   (P (B "配置.") " 实现中的组件接受一个配置, "
      "而实例化把载荷绑定进纤维所运行的效应函数 (第5.1.3小节). 因此演算把配置放在" $e "内部: 一个绑定到两个载荷的这样的组件, 就是"
      (Ref "def-48")
      "的两个组件, 区别在于它们的效应函数. " (Ref "declarative-configuration")
      "的声明式层进一步允许编排者修订一个运行中的纤维: 替换其配置, "
      "重新指定其域, 或禁用它而之后重新启用. 每次修订都是规则的复合: "
      "禁用是一次O-Retire, 而其他每种修订都让纤维退役, 由生命周期规则将其停用, "
      "移除条目 (按O-Remove的要求先子后父), 再以同一名字重新插入纤维, "
      "带上新的效应函数, 新的域对, 或者 (在重新启用时) 不变的组件; "
      "名字可以被重新发放, 因为不存在指称已移除纤维的过时已提交视图 "
      "(" (Ref "preservation") "). 依赖者无需提示便会跟上: L-Unload上的守卫"
      "把撤回排在它所引起的停用之后, 而目标视图的比较在重新插入的纤维再次提供这些键时, "
      "重新激活每个依赖者. 重新启用采用这一复合, 而不是用一条把" $tau
      "写回" $bottom "的规则, 原因有二: " (Ref "thm-80") "依赖于被累加器退役的纤维"
      "保持退役 (" (Ref "lem-59") "(5)), 而" (Ref "def-53")
      "不读取父指针, 因此一个在实例化它的纤维的累加器运行之后才被解除退役的纤维, "
      "会在其创建者已不在的情况下激活. 实现保持同样的划分: "
      "重新启用一个条目会实例化一个新的纤维, 条目是经历修订而留存的身份, "
      "纤维则是一次启用的身份. 对这一复合的要求针对其终点而非其步骤: 由"
      (Ref "thm-80") ", 系统静止于从头加载修订后的配置所会到达的地方, "
      "而这个终点正是加载器那些更短的路线所要对齐的: 把新的载荷交给只在实质性变化时"
      "才重载的组件, 移动一个域而不重载其提供者 (第5.2.1小节).")
   (H2. "实现与案例研究" #:id "implementation-and-case-study")
   (P "本章介绍" (I "Cordis") ", 它把"
      (Ref "revertible-effects-and-reactive-coeffects") "的形式模型实现为一种实用的编程"
      "抽象. Cordis是一个时空可组合性的" (Em "元框架") ": "
      "不同于面向特定领域 (例如web路由, ORM, "
      "UI渲染) 的应用框架, 它不规定任何具体场景; 它唯一的职责是提供通用的动态组合语义. "
      "实现分为三层: (1) " (Em "核心库") " (" (Ref "core-library") ") 直接实现"
      "效应系统与余效应系统; (2) " (Em "组件加载器") " ("
      (Ref "component-loader") ") 在核心之上扩展了配置调和与"
      "热模块替换; (3) 诸如" (I "Koishi") "的应用框架 ("
      (Ref "case-study-koishi") ") 在前两层之上构建特定领域的功能"
      ".")
   (H3. "核心库" #:id "core-library")
   (P "表2总结了理论构造与其运行时对应物之间的对应关系. 特别地, "
      "本节通篇使用下面引入的运行时名称, 而把理论符号留给形式化的对应. "
      "我们还用" (Code "@@name") "表示框架内部的符号"
      "键, 因此" (Code "ctx[@@store]") "中的方括号表示以符号为键访问上下文上的一个"
      "不透明槽位, 而不是对以字符串为键的映射做索引.")
   (RTable
    (Tr #:attr* '((style "border-bottom: 1px solid"))
        (Th #:attr* '((style "text-align: left")) "理论 ("
            (Ref "revertible-effects-and-reactive-coeffects") ", "
            (Ref "a-calculus-of-dynamic-composition") ")")
        (Th #:attr* '((style "text-align: left")) "实现"))
    (R2 Γ_∞ (Span (Code "ctx") ", 一等上下文"))
    (R2 (&in $gamma Γ) "上下文树, 连同运行中的系统触及过的一切")
    (R2 (&cm $𝔈_Γ $𝔍_Γ) "返回逆 / 产生逆的效应回调")
    (R2 (Effect $e) (Code "ctx.effect(callback)"))
    (R2 (&cm Σ Σ^iso Σ^inter)
        (Span (Code "ctx[@@store]") ", " (Code "ctx[@@isolate]") ", " (Code "ctx[@@intercept]")))
    (R2 (&cm (app $get $k) (appl $set $k $v))
        (Span (Code "ctx.get(key)") ", " (Code "ctx.set(key, value)")))
    (R2 (appl $isolate $k $r) (Code "ctx.isolate(key, realm)"))
    (R2 (appl $intercept $k $nu) (Code "ctx.intercept(key, metadata)"))
    (R2 #:top? #t (Fib $d $p $e $pi $sigma $tau $theta)
        (Span (Code "fiber") ", 组件在" $ℭ_Γ "中的实例化"))
    (R2 (Dom $F_γ) (Span "通过" (Code "ctx.registry") "枚举"))
    (R2 (&: $n $N:fraktur) (Code "fiber.uid"))
    (R2 (&: $d $𝔇_Γ) (Code "fiber.inject"))
    (R2 (&: $p $𝔓_Γ) (Span "组件的" (Code "provide")))
    (R2 (&: $e (_^ $I:fraktur Γ (&cup $d $p))) (Code "fiber.apply"))
    (R2 (&: $pi $N:fraktur)
        (Span (Code "fiber.parent.fiber.uid") ", 拥有该纤维实例化时所在上下文"
              "的纤维"))
    (R2 (Span "派生的实现 (" (Ref "def-23") ")")
        (Span (Code "fiber.ctx") ", 纤维在其中运行的子上下文"))
    (R2 (Span $theta " (" (Ref "def-49") ")")
        (Span (Code "fiber.state") ", 生命周期状态, 其中" (Code "LOADING") "即"
              $Reloading ", 而" (Code "FAILED") "承载"
              (Ref "extensions") "中的错误结果"))
    (R2 (Span $recover ", 累加器" $g) (Span (Code "fiber.dispose") ", 累加器"))
    (R2 (Span $omega " (" (Ref "def-49") ")")
        (Span (Code "fiber.committed") ", 已提交视图"))
    (R2 (app (_ $provider $k) $gamma)
        (Span "提供者纤维为" (Code "ACTIVE") "的" (Code "Impl")))
    (R2 (appl $target $gamma $n)
        (Span (Code "fiber.target") ", 由" (Code "refresh") "重新计算 (" (AlgRef 5)
              "), 其中" $bottom "即" (Code "INACTIVE")))
    (R2 (Span (Sans "Future") ", 惯性 (" (Ref "extensions") ")")
        (Span (Code "fiber.inertia") ", 进行中的转移的句柄"))
    (R2 #:top? #t (Span "O-Insert, O-Retire (" (Ref "def-52") ")")
        (Span (Code "ctx.use") "及其" (Code "callback") "的逆 (" (AlgRef 4)
              ")"))
    (R2 "O-Remove" (Span "从其运行时中丢弃的纤维, 其" (Code "uid") "被清除"))
    (R2 "L-Begin, L-Iter, L-Finish" (Span (Code "execute") "的迭代循环 (" (AlgRef 1) ")"))
    (R2 "L-Divert"
        (Span (Code "guard") "在迭代边界处失败 (" (AlgRef 1) "), 或"
              (Code "reload") "链入" (Code "unload")))
    (R2 "L-Leave" (Span (Code "refresh") "把纤维标记为" (Code "UNLOADING") " (第10行)"))
    (R2 "L-Unload" (Span (Code "unload") "及其惯性链接 (" (AlgRef 5) ")"))
    (R2 "L-Unload上的守卫" (Span (Code "unload") "等待被通知的依赖者 (第25行)"))
    (R2 (Span "失败 (" (Ref "extensions") ")")
        (Span "记录在纤维上的错误, 其" (Code "target") "被设为" $bottom)))
   (FigCaption "表2 | 理论与实现的对应")
   (P "本节余下部分自底向上构建核心库. "
      (Ref "effect-tracking") "实现可撤销效应, 这是修改上下文的唯一原语; "
      (Ref "coeffect-operations") "在其之上实现响应式余效应; "
      (Ref "component-lifecycle") "把两者组合为组件生命周期; "
      (Ref "context-access") "提供建立在它们之上的上下文层面的操作.")
   (H4. "效应追踪" #:id "effect-tracking")
   (P "本小节实现可撤销效应 (" (Ref "revertible-effects") "). "
      "Cordis中的每一次上下文修改都经过单一的原语" (Code "ctx.effect")
      ": 余效应提供, 组件实例化以及其他所有修改上下文的操作都归结为一次"
      (Code "ctx.effect") "调用, 因此通过上下文执行的任何操作都会被自动追踪, "
      "并在组件卸载时被撤销. "
      "在操作上, " (Code "ctx.effect") "是" $effect^iter_Γ " ("
      (Ref "def-18") ") 的实现: 它接受类型为" $𝔍_Γ "的回调并把它提升为"
      (_ $I:fraktur ∂Γ) ", 产生一个dispose闭包, 该闭包被调用时撤销该"
      "效应. Cordis通过这一个操作同时接受" $𝔈_Γ "和" $𝔍_Γ " (特设"
      "多态); 我们以迭代器形式为代表, 因为普通的效应函数就是只产生单个逆的退化迭代器. "
      "这个操作不检查的是" $𝔈*_Γ "所携带的见证: 回调提供一个逆, "
      "而该逆撤销它所伴随的效应, 这是组件作者的义务, "
      "而不是运行时验证的性质. " (Ref "thm-68")
      "是演算诉诸这一点的地方, 而" (Ref "system-boundary") "是划定这一义务的"
      "地方. 余效应的见证 (" (Ref "def-46") ") 同样不受检查: "
      "在一个键上发布的操作彼此交换, 是提供该键的组件的义务, 由"
      (Ref "coeffect-commutativity") "的表示选择来履行.")
   (P (AlgRef 1) "展示了" (Code "ctx.effect") "的构造. 我们用"
      (&compose $f $g) "表示先运行" $g "再运行" $f "的disposer, 用" (Code "id")
      "表示空操作; 因此把每个新的逆前置就得到LIFO的恢复.")
   (Algorithm 1 "效应追踪"
    (Ln 1 0 (Kw "async function") " execute(callback, guard)")
    (Ln 2 1 "iter &larr; callback()")
    (Ln 3 1 "inverse &larr; id")
    (Ln 4 1 (Kw "while") " guard()")
    (Ln 5 2 "(value, done) &larr; " (Kw "await") " iter.next()")
    (Ln 6 2 (Kw "if") " value " (Kw "then") " inverse &larr; value &#8728; inverse")
    (Ln 7 2 (Kw "if") " done " (Kw "then break"))
    (Ln 8 1 (Kw "return") " inverse")
    (Ln 9 0 (Kw "function") " effect(ctx, callback)")
    (Ln 10 1 "armed &larr; true")
    (Ln 11 1 "task &larr; execute(callback, () &#8614; armed)")
    (Ln 12 1 (Kw "async function") " dispose()")
    (Ln 13 2 (Kw "if not") " armed " (Kw "then return"))
    (Ln 14 2 "armed &larr; false")
    (Ln 15 2 "recover &larr; " (Kw "await") " task")
    (Ln 16 2 "recover()")
    (Ln 17 1 "ctx.dispose &larr; dispose &#8728; ctx.dispose")
    (Ln 18 1 (Kw "return") " dispose"))
   (P "引擎" (Code "execute") "把回调作为效应迭代器 ("
      $𝔍_Γ ", " (Ref "def-17") ") 来驱动, 并把每一步产生的逆折叠成单个"
      "复合. 在每一步之前, 它都查询调用者提供的" (Code "guard") "; 守卫一旦"
      "触发, 迭代就停止, 只留下到此为止累积的逆. "
      "这就是" (Ref "lifecycle") "的步边界中断: "
      (Maybe $I:fraktur) "延续由迭代器的" (Code "done")
      "标志连同" (Code "guard") "来实现.")
   (P (Code "ctx.effect") "是" (Code "execute") "之上的一层薄包装, 它增加了两样"
      "东西. 第一, 自我释放: 守卫报告" (Code "armed") "标志, 而"
      "返回的" (Code "dispose") "把" (Code "armed") "翻转为false, 这同时"
      "停止任何进行中的迭代, 并使恢复至多触发一次. 触发两次"
      "会在一个并非由该效应的任何一次应用所产生的状态上应用逆, 在那里"
      "没有任何东西约束它去撤销什么. 第二, 父级复合: "
      (Code "dispose") "被前置到外层上下文累积的逆"
      (Code "ctx.dispose") "上, 因此子效应的逆本身就是"
      "父级上的一个效应, 这正是" ∂²Γ "的递归结构. 组件层面 ("
      (Ref "component-lifecycle") ") 复用同一个" (Code "execute") ", 只是守卫"
      "检测的是" (Code "fiber.target") "的稳定性, 而不是" (Code "armed") ".")
   (H4. "余效应操作" #:id "coeffect-operations")
   (P "本小节实现响应式余效应 (" (Ref "reactive-coeffects") "). 所有"
      "余效应操作都作用于每个上下文携带的三个以符号为键的槽位:"
      (Ul (Li (Code "@@store") ": 值存储"
              (&: $sigma (&p-> (@: $r $R) (_ $V:script $r)))
              ", 从域符号映射到有类型的值;")
          (Li (Code "@@isolate") ": 域表" (&: $rho (appl (Mi "Map") $K $R))
              ", 从余效应键映射到域符号;")
          (Li (Code "@@intercept") ": 拦截表"
              (&: $iota (&-> (@: $k $K) (M_ $k)))
              ", 为每个键指定其元数据.")))
   (P "前两者复合成两层解析"
      (&-> $k (app $rho $k) (app $sigma (app $rho $k))) ": " (Code "ctx.get(key)") " ("
      (AlgRef 2) ") 读取域符号" (app $rho $k) " (来自" (Code "@@isolate")
      "), 再读取绑定的值" (app $sigma (app $rho $k)) " (来自" (Code "@@store")
      "). " $rho "这一层间接让隔离能把一个键重定向到独立的绑定, "
      "而" (Code "@@intercept") "只在访问绑定时被查阅, "
      "调整的是绑定如何被使用, 而非它解析到什么. 我们分两部分实现这些"
      "操作: (1) " (Em "提供与通知") ", 安装或"
      "撤回绑定, 并把变化传播给依赖者; (2) "
      (Em "隔离与拦截") ", 重塑键的解析方式.")
   (P (B "提供与通知.") " 由于" (appl $set $k $v) "的类型为"
      (_ $E:fraktur Σ) " (" (Ref "revertible-effects") "), 余效应提供就是一次"
      (Code "ctx.effect") "调用, 并继承其自动追踪与恢复. "
      (AlgRef 2) "实现了" (Code "ctx.set(key, value)") ", 即具体的"
      (appl $set $k $v) ": 回调把一个值绑定进存储中域符号"
      (app $rho $k) "之下, 而返回的dispose函数将其移除. 安装和"
      "移除都调用" (Code "notify") "把变化传播给依赖的组件.")
   (Algorithm 2 "余效应操作"
    (Ln 1 0 (Kw "function") " get(ctx, key)")
    (Ln 2 1 "realm &larr; ctx[" (Code "@@isolate") "][key] " (Cmt (app $rho $k)))
    (Ln 3 1 (Kw "return") " ctx[" (Code "@@store") "][realm] " (Cmt (app $sigma (app $rho $k))))
    (Ln 4 0 (Kw "function") " set(ctx, key, value)")
    (Ln 5 1 (Kw "function") " callback()")
    (Ln 6 2 "realm &larr; ctx[" (Code "@@isolate") "][key] " (Cmt (app $rho $k)))
    (Ln 7 2 "ctx[" (Code "@@store") "][realm] &larr; value "
        (Cmt (Upd $sigma (app $rho $k) $v)))
    (Ln 8 2 "notify(ctx, [key])")
    (Ln 9 2 (Kw "return function") "()")
    (Ln 10 3 (Kw "delete") " ctx[" (Code "@@store") "][realm] "
        (Cmt (&\\ $sigma (app $rho $k))))
    (Ln 11 3 "notify(ctx, [key])")
    (Ln 12 1 (Kw "return") " ctx.effect(callback)"))
   (P (AlgRef 3) "把每个绑定变化传播给依赖者: 对每个存活的"
      "纤维, 检测某个变化的键是否出现在其" (Code "fiber.inject") "中并解析到"
      "同一个域; 若是, 就调用" (Code "refresh") " (" (Ref "component-lifecycle")
      ") 让该纤维对照新的状态重新求值, 并返回它重新求值过的纤维, "
      "以便调用者可以等待它们. 这就是"
      (Ref "def-22") "的响应式分类: 使满足性翻转的变化会激活或停用"
      "纤维, 而" (Code "refresh") "的幂等性使中性的变化无害. "
      "这种重新求值与多样的控制流之间的交互在"
      (Ref "component-lifecycle") "中展开.")
   (Algorithm 3 "响应式通知"
    (Ln 1 0 (Kw "function") " notify(ctx, keys)")
    (Ln 2 1 "affected &larr; &empty;")
    (Ln 3 1 (Kw "for") " fiber " (Kw "in") " all_fibers " (Kw "do"))
    (Ln 4 2 (Kw "for") " key " (Kw "in") " keys " (Kw "do"))
    (Ln 5 3 (Kw "if") " key &isin; fiber.inject " (Kw "and") " fiber.ctx["
        (Code "@@isolate") "][key] = ctx[" (Code "@@isolate") "][key] " (Kw "then"))
    (Ln 6 4 "refresh(fiber)")
    (Ln 7 4 "affected &larr; affected &cup; {fiber}")
    (Ln 8 4 (Kw "break"))
    (Ln 9 1 (Kw "return") " affected"))
   (P "只有当安装某个绑定的纤维处于"
      (Code "ACTIVE") "时, 该绑定才算对依赖者可用, 因此" (Code "refresh") "把每个声明的键对照一个"
      "活跃的提供者来解析, 而不仅仅是对照存储. 这就是" (Ref "def-53") "的"
      (Em "由...提供") "关系, 正是它使一次撤回"
      "在发生之前一步就对依赖者可见: 已进入"
      (Code "UNLOADING") "的提供者已经停止提供, 因此它的依赖者会重新计算出一个"
      "未满足的目标视图, 并在它的绑定全都"
      "还在原处时开始自己的拆除.")
   (P (B "隔离与拦截.") " 这两个操作在结构上做的是同一件"
      "事: 各自派生一个子上下文, 为"
      (Code "key") "调整一张继承来的表, 而父上下文保持不变, 因此恢复是隐式的: 丢弃"
      "子上下文就足够了, 无需运行显式的逆. "
      (Code "ctx.isolate(key, realm)") "把域映射" $rho "覆盖为"
      (Code "realm") ", 默认则覆盖为一个新生成的符号 (实现" $isolate ", "
      (Ref "def-25") "), 因此给同一个键指定不同符号的两个上下文"
      "解析到独立的绑定. " (Code "ctx.intercept(key, metadata)")
      "把" (Code "metadata") "合并进拦截表" $iota " (实现"
      $intercept ", " (Ref "def-27") "): 按照该定义, 新的元数据"
      "与上下文已为" (Code "key")
      "携带的任何元数据相结合, 并优先于它们.")
   (H4. "组件生命周期" #:id "component-lifecycle")
   (P "组件被实例化为一个" (Em "纤维") ", 由" (Code "ctx.use") "完成. "
      "本小节赋予纤维 (在" (Ref "core-library") "中引入) 操作意义, "
      "即" (Ref "extensions") "的惯性状态机. 两个字段驱动下面的"
      "算法: " (Code "fiber.parent") ", 即"
      (Code "fiber.ctx") "的父上下文, 它构成组件层次 ("
      Γ_∞ "的递归结构, " (Ref "unified-context") "); 以及" (Code "fiber.inertia") ", 指向"
      "进行中的异步转移的句柄 (空闲时为null).")
   (P (AlgRef 4) "展示了组件实例化. 一个" (Em "组件") "把余效应"
      "规约" (Code "component.inject") " (" $d ") 与效应函数"
      (Code "component.apply") "配成一对; 实例化把组件的" (Code "config")
      "绑定进" (Code "fiber.apply") " (第9行), 即已应用配置的效应函数 (" $e
      "), 随后由生命周期运行. " (Code "callback") "函数 (第2行) 是在"
      (Em "父") "纤维中被追踪的效应: 执行时, 它通过调用"
      (Code "refresh") " (" (AlgRef 5) ") 启动子纤维的生命周期; 撤销时, "
      "它把子纤维的目标强制设为" $bottom "并触发" (Code "unload")
      ". 这就是" (Ref "def-52") "的实例化原语, 其中"
      (Code "callback") "是它的O-Insert, 而" (Code "callback")
      "返回的闭包是它的O-Retire: 实例化是父纤维的一个普通的被追踪效应, "
      "因此卸载父纤维会级联到其子纤维.")
   (Algorithm 4 "组件实例化"
    (Ln 1 0 (Kw "function") " use(ctx, component, config)")
    (Ln 2 1 (Kw "function") " callback()")
    (Ln 3 2 "refresh(fiber)")
    (Ln 4 2 (Kw "return function") "()")
    (Ln 5 3 "fiber.target &larr; &perp;")
    (Ln 6 3 "unload(fiber)")
    (Ln 7 1 "fiber &larr; Fiber(parent: ctx, inject: component.inject)")
    (Ln 8 1 "fiber.ctx &larr; ctx[fiber &#8614; fiber]")
    (Ln 9 1 "fiber.apply &larr; () &#8614; component.apply(fiber.ctx, config)")
    (Ln 10 1 "ctx.effect(callback)")
    (Ln 11 1 (Kw "return") " fiber"))
   (P (AlgRef 5) "实现了" (Ref "extensions")
      "的惯性状态机, 其中" (Code "reload") "和" (Code "unload") "是惯性的: 一旦进入, "
      "转移就会运行至完成, 然后系统才响应目标状态的变化. "
      "它在余效应存储上使用两个辅助查询: " (Code "resolve(inject)")
      "返回声明的键当前解析到的绑定, 而"
      (Code "provided(fiber)") "返回其绑定由该纤维安装的键. "
      (Code "refresh") "函数根据余效应存储重新计算" (Code "fiber.target") ", "
      "并且若纤维尚未处于转移之中, 就启动一个"
      (Code "reload") "或" (Code "unload") "任务" (Sup "2") ". " (Code "reload")
      "函数记录当前目标并执行组件的效应函数"
      (Code "apply") ". 完成时, 它检查目标是否仍然一致: 若是, "
      "纤维进入" (Code "ACTIVE") "; 若否 (无论新目标"
      "是" $bottom "还是另一组提供者), 它链入" (Code "unload")
      ". 对称地, " (Code "unload") "按LIFO顺序撤销所有被追踪的效应, "
      "然后要么进入" (Code "INACTIVE") ", 要么链入" (Code "reload") ". 这种"
      "相互递归实现了惯性性质: 一旦一个转移开始, 它就会"
      "在任何新的转移能够开始之前完成.")
   (Algorithm 5 "组件生命周期"
    (Ln 1 0 (Kw "function") " refresh(fiber)")
    (Ln 2 1 "target &larr; " (appl $target $gamma $n))
    (Ln 3 1 (Kw "if") " target = fiber.target " (Kw "then return"))
    (Ln 4 1 "fiber.target &larr; target")
    (Ln 5 1 (Kw "if") " fiber.inertia " (Kw "then return"))
    (Ln 6 1 (Kw "if") " target &ne; &perp; " (Kw "then"))
    (Ln 7 2 "fiber.state &larr; " (Code "LOADING"))
    (Ln 8 2 "fiber.inertia &larr; create_task(reload(fiber))")
    (Ln 9 1 (Kw "else"))
    (Ln 10 2 "fiber.state &larr; " (Code "UNLOADING") " "
        (Cmt (I "在任何逆被调度之前停止服务")))
    (Ln 11 2 "fiber.inertia &larr; create_task(unload(fiber))")
    (Ln 12 0 (Kw "async function") " reload(fiber)")
    (Ln 13 1 "target" (Sub "0") " &larr; fiber.target")
    (Ln 14 1 "fiber.committed &larr; resolve(fiber.inject) " (Cmt (I "提交视图")))
    (Ln 15 1 "recover &larr; " (Kw "await") " execute(fiber.apply, () &#8614; fiber.target = target"
        (Sub "0") ")")
    (Ln 16 1 "fiber.dispose &larr; recover &#8728; fiber.dispose")
    (Ln 17 1 (Kw "if") " fiber.target = target" (Sub "0") " " (Kw "then"))
    (Ln 18 2 "fiber.state &larr; " (Code "ACTIVE"))
    (Ln 19 2 "notify(fiber.ctx, provided(fiber))")
    (Ln 20 2 "fiber.inertia &larr; null")
    (Ln 21 1 (Kw "else"))
    (Ln 22 2 "fiber.state &larr; " (Code "UNLOADING"))
    (Ln 23 2 "fiber.inertia &larr; create_task(unload(fiber))")
    (Ln 24 0 (Kw "async function") " unload(fiber)")
    (Ln 25 1 (Kw "await") " all(notify(fiber.ctx, provided(fiber)).map(f &#8614; f.await())) "
        (Cmt (I "排空依赖者")))
    (Ln 26 1 (Kw "await") " fiber.dispose()")
    (Ln 27 1 "fiber.dispose &larr; id")
    (Ln 28 1 "fiber.committed &larr; &perp;")
    (Ln 29 1 (Kw "if") " fiber.target = &perp; " (Kw "then"))
    (Ln 30 2 "fiber.state &larr; " (Code "INACTIVE"))
    (Ln 31 2 "fiber.inertia &larr; null")
    (Ln 32 1 (Kw "else"))
    (Ln 33 2 "fiber.state &larr; " (Code "LOADING"))
    (Ln 34 2 "fiber.inertia &larr; create_task(reload(fiber))"))
   (P (Small (Sup "2") (Code "create_task") "调度一个异步函数并发运行, "
             "并返回指向它的句柄 (存放在" (Code "fiber.inertia")
             "中). 我们为了语言无关性而显式写出它: 在急切调度下 "
             "(例如TypeScript的promise), 这个调用是隐式的, 返回的promise就是"
             "句柄; 而在惰性调度下 (例如Python的协程, Rust的"
             "future), 宿主必须派生 (spawn) 该任务, 它才能推进."))
   (P (Code "fiber.target") "的计算方式是: 对照当前的余效应存储解析每个声明的键, "
      "并把提供它的纤维的" (Code "uid") "组成"
      "元组, 因此它是" (appl $target $gamma $n) " (" (Ref "def-53") ") 的摘要. "
      "以提供者而非值来识别绑定, 正是使与记录的目标做一次"
      "比较就足够的原因: " (Code "uid")
      "总是新抽取的, 从不重用, 因此被替换的提供者不会与"
      "替换它的提供者相混淆, 即使两者提供相等的值. 由于"
      (Code "notify") " (" (Ref "coeffect-operations") ") 在每次"
      "余效应变化时都重新计算目标, 纤维恰好在它的某个声明的键改由"
      "另一个纤维提供时重载. 因此, 原地覆写自身绑定的提供者"
      "不会被观察到; 希望其替换能传播出去的组件"
      "应撤回该绑定并重新安装它.")
   (P "该算法在两个互补的层面上运作. 在" (Em "转移")
      "层面, " (Code "reload") "和" (Code "unload") "在完成时检查目标, "
      "使跨转移的惯性链接成为可能. 在每个转移内部的" (Em "迭代")
      "层面, 效应执行 (" (AlgRef 1) ") 在每个迭代边界检查"
      "目标, 使单个转移内部的部分回滚成为可能. "
      "这两种机制分别对应于"
      (Ref "extensions") "的转移间链接, 以及" (Ref "thm-71")
      "所依赖的转移内过时性检查.")
   (P "有三行承载了" (Ref "thm-70") "的余效应顺序, 而每一行"
      "所处的位置正是使该顺序成立的原因. " (Code "reload") "在第14行提交解析出的"
      "视图, 而" (Code "unload") "只在每个逆都运行完之后才丢弃它, "
      "因此纤维在加载期间 (包括它自己的拆除) 一直读取相同的绑定. "
      (Code "refresh") "在创建转移任务之前于第10行把纤维标记为" (Code "UNLOADING")
      ", 这就是L-Leave步骤: 纤维停止"
      "提供, 依赖者在它的任何逆被调度之前就据此重新计算. "
      "然后" (Code "unload") "在第25行等待每个被通知的依赖者"
      "到达" (Code "INACTIVE") ", 这就是L-Unload上的守卫; " (Code "notify")
      "只在依赖者声明的键解析到与提供者相同的域符号时才接纳它, "
      "这是守卫要求依赖者"
      (Em "从这个纤维") "看到该键, 而不仅仅是声明它的运行时形式. 等待"
      "位于整个恢复之前, 而不是位于某个被等待的逆内部, "
      "因为" (Code "fiber.dispose") "并发地启动纤维的各个效应, "
      "放在其中一个之内的等待会使其余的效应无序. 终止性依循"
      (Ref "thm-73") ": 纤维只会等待已经不再能被满足的依赖者, "
      "而本身也是提供者的依赖者以同样的方式等待"
      "它自己的依赖者, 因此提供者图是按需遍历的, 而不是预先"
      "分析的.")
   (H4. "上下文访问" #:id "context-access")
   (P (Ref "coeffect-operations") "的余效应操作构成一个"
      (Em "反射式") "API: 余效应用" (Code "ctx.set(key, value)")
      "写入, 用" (Code "ctx.get(key)") "读取, 两者都以名字为键. Cordis在这个反射式"
      "API之上叠加了第二种更原生的扩展和使用上下文的方式: "
      (Em "属性访问") ". 组件可以把余效应作为属性"
      (Code "ctx[key]") "来访问, 仿佛它是上下文的原生结构, 而不必"
      "通过方法调用. 在TypeScript中, Cordis用一个" (Code "Proxy")
      "实现这一点, 其" (Code "get") "陷阱 (trap) 中介每一次属性访问. " (AlgRef 6) "展示了"
      "上下文如何在" (Ref "coeffect-operations") "的原语"
      (Code "get") "之上把这样的访问解析为余效应.")
   (Algorithm 6 "经Proxy中介的上下文访问"
    (Ln 1 0 (Kw "function") " resolve(ctx, key)")
    (Ln 2 1 "fiber &larr; ctx.fiber")
    (Ln 3 1 (Kw "repeat"))
    (Ln 4 2 (Kw "if") " key &isin; fiber.committed " (Kw "then return")
        " fiber.committed[key]")
    (Ln 5 2 (Kw "if") " key &isin; fiber.inject " (Kw "then throw") " "
        (Code "INACTIVE_ACCESS"))
    (Ln 6 2 (Kw "if") " fiber = root " (Kw "then throw") " " (Code "UNDECLARED_ACCESS"))
    (Ln 7 2 "fiber &larr; fiber.parent.fiber"))
   (P (AlgRef 6) "从访问的上下文出发沿纤维链向上走: 在第一个"
      "已提交视图绑定了" (Code "key") "的纤维处, 访问被授权, 并返回该"
      "绑定; 若走到一个声明了" (Code "key")
      "但尚未提交它的纤维, 则该纤维未被加载, 访问失败; 若"
      "走到根仍没有任何声明, 访问作为未声明的访问被拒绝. "
      "这就是代理与裸" (Code "ctx.get") "的区别所在: "
      (Code "ctx.get(key)") "是对存储的查找, 返回绑定的值或"
      "什么也不返回, 从不失败; 而代理对照访问纤维"
      "自身的视图来解析, 并在使用处强制执行余效应规约" $d ". 读取"
      "视图而非存储也是" (Ref "thm-70") "所依赖的, 因为正是"
      "这一点使一个依赖对于因该依赖消失而被触发拆除的组件"
      "仍然可读.")
   (P "这种拒绝是在访问处执行的" (Em "运行时") "检查. "
      "由于组件的余效应规约" $d "是静态声明的, "
      "同样的违规原则上可以在编译时检测到: 在执行之前对照声明的" $d "解析每个"
      (Code "ctx[key]") "; " (Ref "language-independence-and-selection")
      "讨论了宿主语言的类型层面依赖声明和编译时"
      "元编程如何恰好完成这种中介.")
   (H3. "组件加载器" #:id "component-loader")
   (P "核心库为" (Em "组件开发者") "提供了用于动态组合的命令式原语, 例如"
      (Code "ctx.effect") ", " (Code "ctx.use") "和" (Code "ctx.set") ". "
      (Em "应用编排者") "则面临另一个关注点: 他们把已有的组件组装成一个运行中的系统, "
      "并在其生命周期内调整组合. " (Em "组件加载器") "通过引入一个声明式配置层来处理"
      "这个关注点: 编排者把期望的组合指定为一个持久的数据结构, 而加载器把对这一规约的"
      "修改翻译为相应的命令式纤维操作.")
   (H4. "声明式配置" #:id "declarative-configuration")
   (P (Ref "a-calculus-of-dynamic-composition") "把运行中的系统分解为纤维, "
      "每个纤维是一个组件的一次实例化. 一次实例化所需的一切都可以被声明, "
      "因此编排者可以把整个系统描述为一个" (Em "声明式配置")
      ": 一个由加载器实现为纤维并与之保持同步的持久记录.")
   (P (B "条目.") " 配置由" (Em "条目") "组成. 每个条目指定一个纤维并管理它, "
      "而且这种绑定是双向的: 加载器通过调整纤维来响应条目字段的修改, "
      "而一个修改自身配置或停用自身的组件, 其修改会被写回到它的条目中.")
   ((Definition #:id "def-81")
    "一个" (Em "条目") "声明单个纤维, 记录:"
    (Ul (Li (Code "id") -- "一个稳定的标识符, 当其所在组的子列表变化时用作调和的键;")
        (Li (Code "url") -- "要实例化的组件模块的URL;")
        (Li (Code "isolate") -- "作用于该条目上下文的隔离标注;")
        (Li (Code "intercept") -- "作用于该条目上下文的拦截标注;")
        (Li (Code "config") -- "绑定进组件以形成其效应函数" (Code "apply") "的配置;")
        (Li (Code "disabled") -- "该条目是否被管理性地关闭.")))
   (P "条目之所以能充当忠实的规约, 是因为支撑一个纤维的恰好就是条目所记录的东西. "
      (Ref "def-74") "的支撑集读取" (&cm $tau $pi $d) "和" $p
      ", 此外别无其他, 而条目给出了全部这四者: " (Code "disabled") "给出" $tau
      ", 条目在树中的父条目给出" $pi ", " (Code "url") "则选定声明了" $d "和" $p
      "的组件. 支撑集不读取的那些字段是纤维的运行时状态, 实例化同样不需要它们; 而且在"
      "每个组件都安装其声明的每个键 (" (Ref "def-76") ") 的范围内, " (Ref "lem-77")
      "把支撑集与静止状态 (" (Ref "def-53") ") 中的" $Active "纤维等同起来.")
   (P "这些条目构成一棵" (Em "配置树") ", 它是系统加载了什么的权威记录. "
      "一个条目可以是映射到单个纤维的叶子, 其组件也可以进而加载更多组件, "
      "使该条目成为一个分支节点. Cordis提供了用于这种分组和嵌套加载的组件: "
      (Code "@cordisjs/group") "以一个子条目列表为配置, 把它们作为一个子组加载; "
      (Code "@cordisjs/include") "加载一个外部配置文件 (YAML或JSON), "
      "并把其中的条目作为嵌套子树嫁接进来. 两者都是建立在" (Ref "def-52")
      "的实例化原语 (" (AlgRef 4) ") 之上的普通组件, 因此嵌套的树仍在演算之内, "
      "下面的结果对它成立.")
   (P (B "调和.") " 当条目的记录变化时, 加载器进行增量调和, 而不是把纤维整个拆掉再重建. "
      "这样调和的可靠性由元理论提供的理由保证."
      (Ul (Li (Ref "thm-80") "使静止状态仅仅是最终配置的函数: 无论加载器在途中执行了"
              "哪些实例化和退役, 以何种顺序执行, 系统都会静止在从头加载最终配置所会达到的"
              "状态. 最终加载了哪些组件, 只有在每个组件都安装其声明的每个键 ("
              (Ref "def-76") ") 的范围内才能从声明中读出; 一个声明了某个键却只在某些配置下"
              "才安装它的组件, 加载器仍然可以调和, 但此时已加载组件的集合也取决于这些配置.")
          (Li (Ref "thm-73") "证明了系统确实会静止, 因此一次调和在发出其实例化和退役之后"
              "就完成了.")
          (Li (Ref "cor-69") "表明离开的纤维对状态的贡献为零, 因此重建一个条目会撤回其纤维"
              "所安装的东西, 并使周围的纤维保持原样.")
          (Li (Ref "thm-70") "允许所有条目一起实例化, 编排者无需安排加载顺序: "
              "一个声明的键尚未被提供的纤维在它的L-Begin处等待, "
              "而一个其提供者离开的纤维会先于提供者被停用. 因此依赖约束的是纤维何时激活, "
              "而不是其模块何时被获取和求值, 所以加载器并发地加载模块, "
              "而启动大型配置的时间正是花在这上面.")))
   (P "在条目所声明的纤维之上, 加载器根据条目的哪些字段发生了变化进行分派, "
      "并对每个字段施加破坏性最小的操作."
      (Ul (Li (Code "id") ", " (Code "url") -- "重建该条目, 因为它的身份或组件已经改变;")
          (Li (Code "isolate") -- "重新分配该条目的域 (" (AlgRef 7) ");")
          (Li (Code "intercept") -- "就地更新, 因为拦截元数据在读取时才被查阅, 无需重新加载;")
          (Li (Code "config") -- "交给组件, 由组件决定如何应用新的载荷, 通常是把它与之前的"
              "载荷作差分, 仅在有实质变化时重新加载. 特别地, 一个" (Code "@cordisjs/group")
              "条目的" (Code "config") "是它的子条目列表, 因此它把更新作为对子条目"
              (Code "id") "的按键差分来应用, 创建, 移除或更新每个子条目; 由于更新一个保留下来的"
              "子条目会重新进入同样的按字段分派, 组的调和与条目的更新沿着树一起递归下去;")
          (Li (Code "disabled") -- "被设置时卸载纤维, 被清除时重新加载纤维.")))
   (P (B "受管理的域.") " 核心中的隔离派生出一个在某个键处覆盖域表" $rho "的子上下文 ("
      (Ref "coeffect-operations") "), 只要上下文树保持不变, 这就足够了. "
      "条目可能在运行时在组之间移动, 因此加载器自己管理域, 而" $isolate
      "字段为每个键在两种作用域规则之间进行选择. 值" (Code "true") "选择一个"
      (Em "局部") "域, 它为该条目私有, 以条目的" (Code "id")
      "为标记, 条目无论移动到哪里都随身携带它; 字符串则选择一个由所有命名该字符串的条目共享的"
      (Em "全局") "域, 因此移动这样的条目改变的是它与哪些条目共享绑定, 而不是它属于哪个域. "
      "一旦没有条目命名某个域, 该域就被丢弃.")
   (P "重新分配条目的域取决于三件事: 哪些键改变了域, 该条目本身是否是某个改变了的键处的"
      "提供者, 以及要通知哪些依赖者. 中间那个问题是难点, 因为一个域符号可能被多个纤维共享, "
      "而其中只有一个是提供者. 加载器用" (Em "定界符") "来回答它: 每个键一个符号" $delta_k
      ", 每个上下文在其下存储一个自己的标记. 定界符写在上下文上并被其后代继承, "
      "因此条目的标记与提供者的标记一致, 当且仅当两者是在对" $k "的同一个" $isolate
      "作用域内派生出来的, 而这正是" $k "处的绑定属于该条目自己, 必须随它移动的情形.")
   (Algorithm 7 "隔离域重新分配"
    (Ln 1 0 (Kw "function") " patch_isolation(entry, " $rho^ ")")
    (Ln 2 1 $rho " &larr; entry.ctx[" (Code "@@isolate") "]")
    (Ln 3 1 "store &larr; entry.ctx[" (Code "@@store") "]")
    (Ln 4 1 Δ " &larr; " (Set-of $k (&!= (app $rho $k) (app $rho^ $k))) " "
        (Cmt (I "域发生变化的键")))
    (Ln 5 1 (Kw "for") " " $k " " (Kw "in") " " Δ " " (Kw "do"))
    (Ln 6 2 "entry.ctx[" $delta_k "] &larr; fresh tag")
    (Ln 7 2 "diff[" $k "] &larr; (" (app $rho $k) ", " (app $rho^ $k) ", entry.ctx["
        $delta_k "], store[" (app $rho $k) "].fiber.ctx[" $delta_k "])")
    (Ln 8 1 "entry.ctx[" (Code "@@isolate") "] &larr; " $rho^)
    (Ln 9 1 "reload(entry.fiber)")
    (Ln 10 1 (Kw "for") " " $k " " (Kw "in") " " Δ " " (Kw "do"))
    (Ln 11 2 (tu0 $s_1 $s_2 $d_1 $d_2) " &larr; diff[" $k "]")
    (Ln 12 2 (Kw "if") " " (&= $d_1 $d_2) " " (Kw "and") " store[" $s_1 "] "
        (Kw "and not") " store[" $s_2 "] " (Kw "then") " "
        (Cmt (I "该绑定属于条目自己")))
    (Ln 13 3 "store[" $s_2 "] &larr; store[" $s_1 "]")
    (Ln 14 3 (Kw "delete") " store[" $s_1 "]")
    (Ln 15 1 (Kw "function") " affected(fiber, " $k ")")
    (Ln 16 2 (tu0 $s_1 $s_2 $d_1 $d_2) " &larr; diff[" $k "]")
    (Ln 17 2 (Kw "return") " fiber.ctx[" (Code "@@isolate") "][" $k "] &isin; "
        (cur0 (&cm $s_1 $s_2)) " " (Kw "and") " (fiber.ctx[" $delta_k "] = " $d_1 ") &ne; "
        (@= $d_2 $d_1))
    (Ln 18 1 "notify(entry.ctx, " Δ ", affected) "
        (Cmt (I "代替" (AlgRef 3) "的域测试"))))
   (P "这个测试取决于定界符的一个性质. " $delta_k "下的标记写在条目的上下文上, "
      "并被从它派生出的每个上下文继承, 而且每次重新分配时都重新抽取, 因此对于上下文" $gamma^
      (MBL "(64)" (&<==> (&= (: $gamma^ (bra0 $delta_k)) $d_1)
                         (: $gamma^ (Mtext "&nbsp;派生自该条目的上下文")))))
   (P "把这个条件记作" (app $own $gamma^) ", " (&= $d_2 $d_1)
      "是它在提供者处的实例. 重新分配把满足" $own "的上下文从" $s_1 "移到" $s_2
      ", 其余的留在原处; 而由上面的循环, 它把绑定移到" $s_2 "当且仅当提供者满足"
      $own ". 依赖者能看到绑定, 当且仅当它自己在" $k "处的域是绑定所在的域. 当" $own
      "在依赖者和提供者上一致时, 两者要么都移动, 要么都不移动, 因此依赖者之后看到绑定"
      "当且仅当它之前看到过. 当" $own "把两者区分开时, 一方移动而另一方不动, "
      "因此依赖者获得或失去该绑定. 不等式正是这种区分, 而成员测试则排除了那些在两个域中"
      "都不解析" $k "的依赖者, 移动的任何部分都触及不到它们.")
   (H4. "热模块替换" #:id "hot-module-replacement")
   (P "热模块替换 (HMR) 在" (Em "模块") "层面应用可撤销效应模式: 当源文件变化时 "
      "(通常在开发期间), 系统就地替换受影响的模块, 而无需重启进程. "
      "由于纤维已经界定了其组件的所有效应和余效应, 一个本身就是组件的模块可以仅通过纤维操作"
      "来替换: 销毁旧纤维会恢复组件安装的一切, 而从重新加载的模块实例化的新纤维会重新安装它们. "
      "因此, 与Webpack " (Cites "48") " 或Vite " (Cites "49") " 的HMR不同, "
      "这里的HMR不需要开发者标注的接受边界.")
   (P (Code "@cordisjs/hmr") "组件提供了HMR" (Em "引擎")
      ", 它分三个阶段运作.")
   (P (B "阶段1: 模块分类.") " 引擎接受两个输入: " (Em "stashed")
      "集合 (自上次重新加载以来内容发生变化的文件URL) 和" (Em "externals")
      "集合 (无法热替换, 而是触发完全重启的模块). 把" (Code "url")
      "直接导入的模块记作" (Code "get_imports(url)") ", 引擎对变化的依赖子图进行分类, "
      "把每个模块标记为" (Code "accepted") "或" (Code "declined") ":")
   (Algorithm 8 "模块分类"
    (Ln 1 0 (Kw "function") " classify(stashed, externals)")
    (Ln 2 1 "accepted &larr; stashed")
    (Ln 3 1 "declined &larr; externals")
    (Ln 4 1 "pending &larr; &empty;")
    (Ln 5 1 (Kw "for") " url " (Kw "in") " stashed " (Kw "do"))
    (Ln 6 2 "pending &larr; pending &cup; (get_imports(url) &setminus; (accepted &cup; declined))")
    (Ln 7 1 (Kw "repeat"))
    (Ln 8 2 "progress &larr; false")
    (Ln 9 2 (Kw "for") " url " (Kw "in") " pending " (Kw "do"))
    (Ln 10 3 (Kw "if") " get_imports(url) &cap; accepted &ne; &empty; " (Kw "then"))
    (Ln 11 4 "accepted &larr; accepted &cup; {url}")
    (Ln 12 4 "pending &larr; pending &setminus; {url}")
    (Ln 13 4 "progress &larr; true")
    (Ln 14 3 (Kw "else if") " get_imports(url) &sube; declined " (Kw "then"))
    (Ln 15 4 "declined &larr; declined &cup; {url}")
    (Ln 16 4 "pending &larr; pending &setminus; {url}")
    (Ln 17 4 "progress &larr; true")
    (Ln 18 3 (Kw "else"))
    (Ln 19 4 "pending &larr; pending &cup; (get_imports(url) &setminus; (accepted &cup; declined))")
    (Ln 20 1 (Kw "until not") " progress")
    (Ln 21 1 "declined &larr; declined &cup; pending")
    (Ln 22 1 (Kw "return") " (accepted, declined)"))
   (P "以stashed文件的导入为种子, 这个不动点在一个模块的某个导入被接受时接受该模块, "
      "在其所有导入都被拒绝时拒绝它; 任何仍未决定的模块 (陷于导入环中) 默认被拒绝.")
   (P (B "阶段2: 过时条目检测.") " 利用" (Code "accepted") "和"
      (Code "declined") ", 引擎接着把组件条目筛选为" (Em "过时的")
      "那些, 即依赖树触及某个已变化模块的条目. 它用" (Code "get_dependencies")
      "遍历每个条目的树, 这个函数收集一个模块的传递导入, 同时把" (Code "declined")
      "视为边界:")
   (Algorithm 9 "过时条目检测"
    (Ln 1 0 (Kw "function") " get_dependencies(root, declined)")
    (Ln 2 1 "deps &larr; &empty;")
    (Ln 3 1 (Kw "function") " traverse(url)")
    (Ln 4 2 (Kw "if") " url &isin; deps " (Kw "or") " url &isin; declined " (Kw "then return"))
    (Ln 5 2 "deps &larr; deps &cup; {url}")
    (Ln 6 2 (Kw "for") " child " (Kw "in") " get_imports(url) " (Kw "do") " traverse(child)")
    (Ln 7 1 "traverse(root)")
    (Ln 8 1 (Kw "return") " deps")
    (Ln 9 0 (Kw "function") " detect(entries, accepted, declined)")
    (Ln 10 1 "stale_entries &larr; &empty;")
    (Ln 11 1 (Kw "for") " entry " (Kw "in") " entries " (Kw "do"))
    (Ln 12 2 "tree &larr; get_dependencies(entry.url, declined)")
    (Ln 13 2 (Kw "if") " tree &cap; accepted &ne; &empty; " (Kw "then"))
    (Ln 14 3 "accepted &larr; accepted &cup; tree")
    (Ln 15 3 "stale_entries &larr; stale_entries &cup; {entry}")
    (Ln 16 1 (Kw "return") " stale_entries"))
   (P "一个条目是过时的, 当且仅当它的树与" (Code "accepted")
      "相交; 随后这棵树被并入" (Code "accepted") ", 因此沿途每个过时的模块都会在下一阶段"
      "被作废.")
   (P (B "阶段3: 事务式重新加载.") " 最后, 引擎重新加载过时的条目. "
      "它作废被接受模块的缓存" (Sup "3") ", 并备份每个被移除的模块以便回滚, "
      "然后按每个过时条目的" (Code "url") "重新导入其组件模块, 并换入一个新的纤维:")
   (Algorithm 10 "事务式模块重新加载"
    (Ln 1 0 (Kw "function") " reload(ctx, accepted, stale_entries)")
    (Ln 2 1 "backup &larr; invalidate_caches(accepted)")
    (Ln 3 1 (Kw "try"))
    (Ln 4 2 (Kw "for") " entry " (Kw "in") " stale_entries " (Kw "do"))
    (Ln 5 3 "entry.fiber.dispose()")
    (Ln 6 3 "entry.fiber &larr; ctx.use(import(entry.url), entry.config)")
    (Ln 7 1 (Kw "catch") " error")
    (Ln 8 2 "restore_caches(backup)")
    (Ln 9 2 (Kw "for") " entry " (Kw "in") " stale_entries " (Kw "do"))
    (Ln 10 3 "entry.fiber.dispose()")
    (Ln 11 3 "entry.fiber &larr; ctx.use(backup[entry.url], entry.config)")
    (Ln 12 2 (Kw "throw") " error"))
   (P "事务性保证确保系统永远不会进入半重新加载的状态: 如果任何模块导入失败 "
      "(例如由于语法错误), 缓存会被恢复, 每个过时条目都会从" (Code "backup[entry.url]")
      "重建, 即缓存刚刚被恢复的先前组件, 从而撤销已经完成的替换.")
   (P (Small (Sup "3") "在Node.js上, 这意味着要同时清除ES模块系统和CommonJS模块系统的缓存, "
             "因为通过ES加载器导入的模块可能同时出现在两者中."))
   (H3. "案例研究: Koishi" #:id "case-study-koishi")
   (P "Koishi是一个基于Cordis构建的开源聊天机器人应用框架" (Sup "4")
      ". 在四年的开发中, 它积累了超过4000个社区贡献的插件" (Sup "5")
      ", 范围从即时通讯 (IM) 适配器和数据库驱动, 到管理控制台和面向终端用户的功能. "
      "它的规模和多样性使它成为Cordis在生产环境中的动态可组合性的一个有代表性的验证.")
   (P (Small (Sup "4") "Koishi目前使用Cordis v3. 本文介绍的是Cordis v4, 它改进了效应和"
             "余效应的语义, 并重新设计了加载器; 核心的组合模型在两个版本之间是共享的."))
   (P (Small (Sup "5") "Koishi用术语" (I "插件") "来指称本文形式化为" (I "组件")
             "的概念."))
   (P (B "元框架的表达力与通用性.") " Koishi作为服务端机器人运行, 它的每个功能都实现为"
      "基于" (Ref "core-library") "的上下文原语的插件; Koishi本身只贡献聊天机器人领域的"
      "词汇. 同一个模型在一个完全不同的运行时中再次出现: Koishi的网页控制台是第二个独立的"
      "Cordis应用, 其插件组合的是浏览器及其用户界面的原语, 而不是服务端的原语. "
      "上述迥异的场景确立了" (Ref "revertible-effects-and-reactive-coeffects")
      "的模型的两个性质. (1) 它是有表达力的: 它的原语足以承载一个完整的生产系统, "
      "宿主框架只需提供领域词汇. (2) 它是通用的: 它确定了效应和余效应如何组合, "
      "而把它们的含义留给各个应用, 因此既不预设特定的领域, 也不预设特定的运行时.")
   (P (B "没有认知负担的时间可组合性.") " " (Ref "plugin-systems")
      "考察的插件系统无法在不重启扩展宿主的情况下卸载单个扩展的效应. "
      "Koishi则日常地执行这一操作: 编排者在控制台中停用一个插件, 它的效应就被就地撤销; "
      "在开发期间, HMR引擎在保存时重新应用被编辑的插件, 同时保留系统其他部分的缓存状态和"
      "活动连接. Cordis使这种移除不仅成为可能, 而且对插件作者来说毫不费力. "
      "由于经由上下文执行的效应会被追踪, 其逆会被自动复合 (" (Ref "revertible-effects")
      "), 即使是缺乏经验的作者, 也无需编写卸载路径就能为插件的经上下文中介的效应获得"
      "有序的清理. 这实现了" (Ref "plugin-systems")
      "所指出的那种缺失的关注点局部性: 原本要依赖每个作者的勤勉的正确性, "
      "改为由抽象一次性地承担.")
   (P (B "跨开放生态系统的空间可组合性.") " 与" (Ref "plugin-systems")
      "中插件间依赖基本不存在的插件系统不同, Koishi的生态系统呈现出真正的依赖拓扑: "
      "IM适配器提供对各个消息平台的访问, 数据库驱动提供持久存储, 而功能性插件把这些声明为"
      "余效应并访问它们. 在运行时重新配置一个提供者, 例如切换存储后端或重新连接一个适配器, "
      "只会重新激活那些所解析的依赖发生了变化的依赖者 (" (Ref "reactive-coeffects")
      "); 一个依赖不可用的插件会保持未激活状态, 直到依赖出现, 而不会报错. "
      "这个案例研究所证实的是, 这种组合在独立编写的代码之间成立: 一个插件和它的依赖通常"
      "由不同的作者编写, 他们除了连接彼此的余效应之外不就任何事情进行协调, "
      "因此响应式余效应在一个由独立贡献者组成的开放生态系统中保持了组装的一致性.")
   (P (B "有效性威胁.") " 这里的证据来自单一宿主语言中的单一生态系统, 因此它无法把范式本身"
      "的优点与其TypeScript实现或Koishi特定领域的优点区分开, 而且它是观察性的, "
      "而不是与另一种架构的受控比较. 因此, 这个案例研究确立的是一个存在性与采用性的结果, "
      "而不是一个定量的结果; 以某个基线为参照, 测量抽象的开销及其对开发者生产力的影响, "
      "仍是未来的工作.")
   (H2. "讨论" #:id "discussion")
   (P "前面几章给出的形式模型和实现引入了一种面向动态可组合性的编程范式. 本章考察这一范式"
      "如何推广到更广泛的工程问题, 并讨论其中的设计张力和开放问题.")
   (H3. "系统边界" #:id "system-boundary")
   (P (Ref "revertible-effects") "中的每个效应都带有一个逆, 而这个逆究竟是什么, 由"
      (Em "系统边界") "决定. 边界把系统运行时所面对的环境分成两部分. (1) 若系统能够排他地修改"
      "某个位置, 并能恢复修改之前的状态, 则该位置位于"
      (Em "内部") ", 于是对它的操作在" Γ "中被追踪, 之后可以被撤销. "
      "(2) 若两种能力中有一种不具备, 则该位置位于" (Em "外部") ", 于是对它的操作表现为"
      (Id Γ) ", 因而既不被追踪也不被撤销. "
      "本节阐述这一边界的性质及其对恢复的影响.")
   (P (B "由余效应划定的边界.") " 余效应通过具体化 (reify) 一个外部位置来移动边界: 它把对该位置"
      "的一切访问都限制在它所提供的一组操作上, 而它能为其中每个操作提供一个逆, 于是原本表现为"
      (Id Γ) "的操作转而在" Γ "中被追踪并被撤销. 因此边界是按位置而不是按介质划定的, "
      "因为上述两种能力都是位置的性质, 而具体化改变的是位置被访问的方式, 并不改变它的介质. "
      "例如, 一块内存区域在只有本系统写它时位于内部, 在其他进程也写它时位于外部; "
      "一个文件在只有本系统能触及它时位于内部, 例如私有路径下的临时文件, "
      "而当它是其他程序也会读写的路径时位于外部. 移动边界本身也是一种权衡, "
      "一方面是环境是否为某个位置提供可撤销的语义, 另一方面是提供这种语义在每次访问上的代价. "
      "我们在" (Ref "co-design-with-languages-and-operating-systems") "中讨论由此引出的协同设计.")
   (P (B "获取与发出.") " 触及边界外部的操作一般分两个阶段进行. (1) 在" (Em "获取")
      "阶段, 操作取得访问权, 并在边界内部安装一条记录: " (Code "open")
      "安装一个描述符, 由" (Code "close") "移除, " (Code "malloc")
      "预留一个内存块, 由" (Code "free") "释放, " (Code "fork") "启动一个子进程, 由"
      (Code "kill") "终止. 这条记录本身是具体化该位置的那个余效应的一部分, 例如它所维护的映射中"
      "的一个条目, 而安装该条目是一个可撤销效应. 这条记录同时也是数据得以离开的" (Em "通道")
      ". (2) 在" (Em "发出") "阶段, 操作通过该通道推送数据, 例如" (Code "write")
      "交给文件的字节, 或" (Code "send") "放到线路上的数据报, 而这一推送表现为"
      (Id Γ) ", 把数据留在其他各方可以读写的地方. 因此这两个阶段落在边界的两侧: "
      "获取留在边界内部, 而发出则越过边界到达外部.")
   (P (B "扣留与补偿.") " 一个仍然必须从发出中恢复的系统有两种办法可用. 一种是扣留发出, "
      "直到产生它的状态确定会持久保留, 这就是回滚恢复 (rollback-recovery) 中的"
      (Em "输出提交问题") " " (Cites "50") ". 另一种是" (Em "补偿") " " (Cites "51") ": "
      "一个在应用所提供的某种等价意义下恢复状态的动作, 这种等价比"
      (Ref "def-33") "的" $simeq "更粗, 例如删除已创建的文件, 或退还已收取的费用. "
      "这类动作与逆一样按LIFO顺序复合, 因此"
      (Ref "revertible-effects") "中的复合可以迁移到它们身上. 元理论则不然: "
      (Ref "def-65") "的交换性是相对" $simeq
      "证明的, 必须相对更粗的那个等价重新建立.")
   (H3. "服务多路复用" #:id "service-multiplexing")
   (P "OSGi " (Cites "52") " 这样的动态组件平台围绕"
      (Em "服务") "组织组合: 服务是功能单元, 由提供者在某个接口下发布, 由消费者绑定. "
      "Cordis的余效应模型呼应了这一概念, 一个服务对应于一个键背后的接口. " (Code "provide")
      "某个服务的组件是它的" (Em "提供者") ", " (Code "inject")
      "某个服务的组件是它的" (Em "消费者") ". 一个服务可以由多个提供者实现, "
      "这种多重性可以以两种形式实现. (1) "
      (Em "排他绑定") ": 多个实现共享一个接口, 但同一时刻至多绑定其中一个; "
      "由编排者选择绑定哪个实现, 在它们之间切换需要卸载一个提供者并加载另一个, "
      "这会暂时扰动每个消费者的依赖. (2) " (Em "服务代理")
      ": 一个充当该接口入口的中心服务同时被后端提供者和消费者注入, "
      "使多个提供者得以共存, 由代理在它们之间分派每个请求. 与排他绑定相比, 代理吸收了"
      "这种扰动: 更新某个后端提供者时代理保持不动, 因此消费者看不到其依赖的任何变化, "
      "也不会触发重新加载.")
   (P "服务代理支撑着三种能力: 负载均衡, 滚动更新和跨进程调用.")
   (P (B "负载均衡.") " 当多个提供者共存时, 代理按照可配置的策略 (例如轮询, 最小负载, "
      "按延迟加权) 或由消费者显式指定的目标, 在它们之间分发请求. 由于提供者是普通组件, "
      "可以通过增减提供者来扩大或缩小容量; 每个提供者通过一个可撤销效应向代理注册, "
      "因此卸载它会撤销该注册, 并自动把它从代理的路由集合中移除.")
   (P (B "滚动更新.") " 在运行时升级服务实现, 归结为一次受控的提供者转移 "
      (Cites "53" ", " "54") ". 为实施这一转移, 新的提供者"
      "作为一个额外的纤维被加载, 并向代理注册; 一旦它变为"
      (Code "ACTIVE") ", 流量便逐渐从旧提供者转移到新提供者 "
      "(例如通过调整选择权重), 旧提供者在不再承载进行中的请求后被卸载. "
      "这种提供者转移把传统上属于基础设施层面的操作 (例如容器编排, "
      "蓝绿部署) 变成了应用层面的组合模式.")
   (P (B "跨进程调用.") " 服务代理也可以跨进程边界应用 " (Cites "55") ". 每个进程承载"
      "各自的Cordis上下文及其本地提供者; 一个协调组件把它们连接起来, 把每个进程视为一个远程提供者. "
      "跨进程的服务访问经由一种保持接口不变的RPC机制中介, 使分布对消费者透明. "
      "需要注意的一点是, 跨进程调用会带来延迟, 并可能在途中失败, 因此若以同步方式暴露它, "
      "就会阻塞调用者. 所以打算跨进程暴露的接口必须按照异步契约来设计.")
   (H3. "访问控制与沙箱化" #:id "access-control-and-sandboxing")
   (P "对于由独立组件组装而成的应用, 保障其安全需要两种互补的机制: (1) 约束组件可以访问哪些"
      "依赖, (2) 以沙箱把不可信代码与宿主环境隔开. "
      "Cordis通过依赖声明和拦截支持前者; 后者需要外部沙箱.")
   (P (B "基于能力的访问控制.") " 依赖访问机制 ("
      (Ref "context-access") ") 本身已经构成了对经代理中介的属性的一种访问控制: "
      "组件只能访问它所声明的依赖; 未声明的访问会引发错误. 这在结构上类似于"
      "基于能力的安全 " (Cites "56" "&ndash;" "58") ", 其中权限通过持有一个引用而授予, "
      "而不是通过环境权限 (ambient authority) 授予. " (Code "inject") "声明充当"
      "能力请求, 上下文代理充当能力中介者. 由于这些请求是静态声明的, "
      "组件所需的经代理中介的能力全集在它运行之前就已知, "
      "编排者因而可以在加载时审查并批准它们, 而不是在访问发生时才发现.")
   (P "这种中介可以经由拦截机制推广到细粒度的策略. 访问控制元数据可以由上下文携带, "
      "也可以由组件声明 (" (Ref "def-26") "), 提供者在依赖被调用时查阅它, "
      "以决定是否允许请求. 例如, 文件系统依赖可以携带元数据, "
      "声明组件可以读写哪些路径, 提供者根据该元数据检查每次调用. "
      "由于这种拦截位于上下文上, 而不在任何一方的代码中, 编排者可以调整它来约束"
      "任何组件对某个依赖的访问, 而无需修改提供者, "
      "例如授予社区组件只读的数据库访问权, 而核心组件保留完全访问权. "
      "此外, 由于拦截只影响依赖如何被调用, 而不影响它是否被满足, 它可以在运行时被安装, "
      "重新配置或移除, 而不会触发任何重新加载, 也不会扰动"
      "依赖图.")
   (P (B "对不可信组件做沙箱化.") " 当组件的代码不可信时, "
      "语言层面的访问控制是不够的, 因为能访问宿主运行时的恶意组件可以直接触及底层对象, "
      "使这类检查形同虚设. 沙箱化需要一条语言层面的手段所无法逾越的执行边界, "
      "例如软件故障隔离 " (Cites "59") ", 独立的语言"
      "运行时, 沙箱化的进程, 或虚拟化容器 " (Cites "60") ". 无论采用何种"
      "机制, 不可信组件都在自己的沙箱化上下文中运行, 并通过一座桥触及宿主提供的依赖, "
      "这推广了" (Ref "service-multiplexing") "中的跨进程调用: 同样的透明性论证使"
      "这种经桥接的访问与本地注入不可区分. 在宿主一侧, "
      "桥是一个普通的纤维, 其能力可以由上述访问控制"
      "加以削弱.")
   (H3. "语言无关性与语言选择" #:id "language-independence-and-selection")
   (P "尽管Cordis是用TypeScript实现的, 上下文范式却与语言无关: "
      "时空可组合性仅由它的两个可组合性维度定义, 因而可以在任何在这两个维度上都满足"
      "一定要求的语言中实现. 我们依次沿每个维度分析这些要求.")
   (P (B "时间可组合性.") " 最基本地, 时间可组合性需要"
      (Em "闭包") ": 可撤销效应把一个动作与一个逆配对, 而这个逆必须连同它所恢复的状态"
      "一起被捕获为一个值, 以便在拆除时重放. 除此之外, 组件的代码以及加载它的副作用"
      "必须能在运行时引入和收回.")
   (P "语言如何满足第二个要求取决于它的执行模型. 在托管运行时中, "
      "它表现为一个可编程的模块注册表, 已加载的模块可以从注册表中逐出, 并在不再被引用后"
      "被垃圾回收; 例如Node.js就暴露了这样的注册表." (Sup "6") " 原生代码"
      "不暴露模块注册表, 因此引入和收回表现为显式的动态链接与解除链接 (例如Unix上的"
      (Code "dlopen") "/" (Code "dlclose")
      ", Windows上的" (Code "LoadLibrary") "/" (Code "FreeLibrary") ") " (Cites "61") ", 即"
      "把目标代码加载进正在运行的进程, 之后再将其分离. WebAssembly视其嵌入者而走"
      "这两条路之一: 在托管嵌入者 (例如JavaScript宿主) 下, 模块实例由宿主的回收器回收; "
      "在原生嵌入者 (例如Wasmtime) 下, 模块实例在被嵌入者丢弃时释放. 在所有这些机制中, "
      "可撤销效应模型都把加载视为对上下文的一种效应, 其逆撤销模块所引入的符号, 类型或"
      "处理器的注册.")
   (P (Small (Sup "6") "CommonJS通过" (Code "require.cache")
             "暴露模块缓存; ES模块没有提供公开的逐出API, 不过模块仍可以"
             "通过引擎内部的接口来管理."))
   (P (B "空间可组合性.") " 空间可组合性需要一种机制, 让"
      "组件声明其依赖, 并让运行时提供并注入这些依赖. "
      "这归结为一个依赖注入 (DI) 问题 " (Cites "39") ", 它"
      "体现在两个层面上, 而这两个层面因语言而异: 依赖如何被"
      (Em "赋予类型") ", 以及对它们的访问如何被" (Em "中介") ".")
   (P "在类型层面, 语言应当为开发者提供一种表达"
      "良类型的依赖访问的方式. 消费者通过从上下文读取某个键来获得一个余效应, "
      "因此上下文类型 (" (Ref "coeffect-context") ") 必须记录每个"
      "键的余效应. 类型类 (Haskell) " (Cites "62") " 和trait (Rust) " (Cites "63") " 做到这一点的方式是"
      "让提供者在自己的模块中经由"
      (Code "instance") "或" (Code "impl") " " (Cites "64") " 扩展上下文类型. TypeScript的模块扩充 (module augmentation) " (Cites "65") " "
      "同样允许提供者模块把声明合并进上下文类型.")
   (P "在运行时层面, 依赖访问必须被动态中介: 键背后的余效应"
      "可能随着提供者的加载和卸载而改变, 并且在不同上下文中可能被"
      "不同地解析. 因此语言需要一种透明地介入访问的方式, "
      "使消费者的代码保持不变, 例如JavaScript的"
      (Code "Proxy") "对象 " (Cites "66") " 或Python的描述符协议 (" (Code "__get__")
      ") " (Cites "67") ". 若没有这样的原语, 运行时反射 " (Cites "68" ", " "69") " 也能"
      "动态地中介访问, 代价是类型安全和开发者体验.")
   (P "在这两个层面上, 元编程设施能同时提供类型和中介. "
      "注解 " (Cites "70") " 和装饰器把元数据附加到声明上, 再由"
      "处理器把它展开为中介访问的访问器; 编译期"
      "元编程 (例如Rust过程宏, Scala宏 " (Cites "71") ", Zig comptime) "
      "为每个依赖生成一个带类型的声明以及这样一个访问器, 从而"
      "无需通用的拦截原语.")
   (H3. "相互依赖与组件粒度"
        #:id "mutual-dependencies-and-component-granularity")
   (P "在响应式余效应模型中, 依赖环只会让相关"
      "组件永久处于非活跃状态: 给定两个组件" $A "和" $B ", 若" $A
      "需要一个由" $B "提供的键, 而" $B "需要一个由" $A "提供的键, 则二者的"
      "满足谓词都不可能变为真. 并发系统中的死锁"
      "取决于调度, 必须在其发生时检测; 与之不同, 这种情况"
      "仅凭依赖声明就可以预知, 因此运行时可以在"
      "组件加载时报告它.")
   (P "在实践中, 大多数看似相互的依赖都可以分解为更细粒度的"
      "组件, 从而消除环. 考虑两个组件: 一个服务器 (提供"
      "网络接口) 和一个访问控制器 (执行授权策略). "
      "这两个组件双向交互: 访问控制器中介"
      "到达服务器的请求, 而服务器暴露一个用于修改"
      "访问控制策略的端点. 整体式的设计会让每个组件都依赖"
      "另一个. 然而, 两个交互方向在逻辑上是相互独立的关注点. "
      "把它们分解开, 得到四个组件: server-core, access-control-core, "
      "request-mediation (依赖两个核心组件, 以对传入请求施加访问控制), "
      "以及policy-management (依赖两个核心组件, 以通过服务器暴露策略"
      "修改功能). 通过这种方法, 环被消除了, 因为"
      "两个核心组件都不依赖对方; 只有集成组件同时依赖二者.")
   (P "这种分解在原则上总是可行的, 因为每个双向"
      "交互都可以分解为相互独立的单向绑定, 但它"
      "会增加组件的数量: 一般情况下, 给定" $n "个相互"
      "交互的组件, 集成组件的数量可能随" $n "二次增长"
      ", 因为每对交互的组件在每个交互方向上都可能需要一个单独的"
      "组件. 这不影响正确性或"
      "运行时性能 (组件是轻量的), 而且更细的粒度可能"
      "有益: 用户得以只加载他们需要的特定集成绑定, "
      "实际上提高了系统的可组合性. 然而, 它可能影响"
      "开发者体验: 更多的组件需要更多的配置, 更多的命名, 以及"
      "在理解依赖图时更多的认知负担.")
   (P "缓解这种粒度代价是一个工程问题, 而不是理论"
      "问题. 实用的策略包括包捆绑 (即把相关的"
      "细粒度组件归为一个可安装单元), 基于约定的连接 "
      "(即自动连接名称或类型匹配某种模式的组件), 以及"
      "脚手架工具 (即从声明式规约生成样板集成组件). "
      "这些策略保持了无环模型的形式保证, "
      "同时把编写负担降低到接近"
      "整体式情形的程度.")
   (H3. "依赖的类型与版本" #:id "dependency-typing-and-versioning")
   (P "在形式模型中, 依赖链接纯粹由键的同一性建立: "
      "提供键" $k "的组件满足任何在其依赖集中声明了" $k
      "的组件. 类型族" (V_ $k) "保证了"
      "单个编译单元内类型层面的一致, 但当组件被独立开发"
      "和构建时, 这一保证就会失效, 而这在组件生态中是常见的情形. "
      "这种失效导致两个不同的问题.")
   (P (B "接口漂移.") " 提供者可能在版本之间修改与" $k
      "关联的接口 (增加字段, 改变方法签名, 改变行为契约), "
      "而一个针对较早接口编译的消费者继续声明"
      "同一个键" $k ". 依赖在余效应层面是被满足的 ("
      (&in $k (Dom $sigma)) "), 但运行时的值已不再符合消费者的"
      "预期, 导致类型错误, 找不到方法的失败, 或无声的行为"
      "分歧 " (Cites "72") ".")
   (P (B "键冲突.") " 两个独立开发的提供者可能用同一个键名"
      $k "表示完全无关的接口. 由于仅凭键的同一性就建立"
      "链接, 期望某个提供者接口的消费者会不加任何兼容性检查地"
      "接受另一个提供者的值. 与接口漂移不同 (在那里提供者和"
      "消费者至少有共同的谱系), 键冲突中预期类型与实际类型之间"
      "毫无关系, 这使得由此产生的失败"
      "难以预测, 也难以诊断.")
   (P "这两个问题指向同一个缺口: 余效应模型只提供"
      (Em "名义的") "链接 (按键名), 而不提供" (Em "带版本的") "或"
      (Em "结构的") "链接 (按接口兼容性) " (Cites "73") ". 我们讨论弥补这一缺口的三种"
      "方法, 按与基础设施耦合最紧到最与语言无关的顺序排列.")
   (P (B "键命名空间化.") " 把键空间从" $K "扩展为" (&c* $K $P)
      ", 其中" $P "标识定义接口的包, 就从"
      "构造上消除了键冲突: 本地名称相同的独立开发的接口占据"
      "不同的键. 这是最直接的解决方案, 但也是耦合最紧的: 它把"
      "包命名空间嵌入了形式模型本身, 使系统在键的同一性上依赖"
      "外部的包注册表.")
   (P (B "Peer dependencies.") " 一种耦合较松的方法是通过"
      "宿主语言的包管理器声明版本约束 " (Cites "74") ". 这是Cordis目前"
      "采用的方法. 组件依赖在语义上是" (Em "peer dependencies")
      ": 组件不在内部捆绑其依赖, 而是期望运行时"
      "上下文提供它们. 支持peer dependencies的包管理器 (例如npm) 可以"
      "强制版本兼容性: 若提供某个键的包的版本落在"
      "消费者声明的peer范围之外, 这种不兼容会在安装"
      "时被发现, 而不是表现为运行时失败. 然而, 这种方法有两个"
      "局限: (1) 它依赖于提供者忠实地遵守语义化版本, "
      "而这是一种无法强制的约定; (2) 包管理器通常把每个"
      "依赖解析到单一版本, 这使得无法在一个应用中加载来自同一个包的"
      "多个版本的组件.")
   (P (B "结构兼容性.") " 一种完全与语言无关的方法是把"
      "成员检查" (&in $k (Dom $sigma)) "替换为一个兼容性谓词, 它"
      "验证提供者的实际接口在结构上涵盖消费者的"
      "预期. 这类似于结构子类型 " (Cites "75") ": 若所提供的接口是"
      "所需接口的子类型, 则提供者满足消费者. "
      "难点在于以与语言无关的方式定义这个谓词: 结构"
      "兼容性对记录类型是直接的 (宽度子类型), 但对行为契约 "
      "(例如前置/后置条件 " (Cites "76") ", 效应规约 "
      (Cites "22") ") 会变得复杂, 而一旦参数多态引入有界量化, 就变得不可判定 "
      (Cites "77") ".")
   (P "这三种方法针对问题的不同方面. 设计一个统一的"
      "依赖模型, 把这些方法结合起来, 同时保持余效应模型的动态"
      "组合保证, 仍是一个开放问题.")
   (H3. "与语言和操作系统的协同设计"
        #:id "co-design-with-languages-and-operating-systems")
   (P (Ref "language-independence-and-selection") "指出了宿主语言为上下文范式"
      "必须提供的最低限度. 本节讨论相反的问题: "
      "与该范式协同设计的语言或操作系统, 能在这一最低限度之外"
      "提供什么.")
   (P (B "与语言的协同设计.") " 围绕上下文范式设计的语言可以"
      "在两方面胜过库: 它赋予上下文的语义, 以及它为"
      "效应和余效应提供的原语.")
   (P "这样的语言可以让上下文重新变为隐式的, 同时保持"
      (Ref "the-context-paradigm") "的上下文语义. 命令式语言本来就让"
      "每条语句都在一个隐式的上下文上运行, 而这个单一的上下文既不追踪"
      "效应, 也不解析余效应. 上下文范式则区分多个"
      "上下文, 一个操作要么修改它所运行的上下文, 要么从中派生出"
      "另一个上下文 (" (Ref "def-23") "). 就地实现修改环境"
      "上下文, 就像命令式语言所做的那样. 派生实现则"
      "引入一个单独的上下文, 语言必须为此提供一种构造. "
      "让上下文变为隐式的, 既带来人体工学上的好处, 也带来安全上的好处. (1) 在"
      "库实现中, 每个涉及效应或余效应的函数都把上下文"
      "作为普通参数或接收者, 如" (Ref "core-library") "中那样. 若"
      "语言隐式地提供上下文, 函数就不再需要接收它. (2) "
      "每个上下文都带有自己的生命周期状态和已提交视图 ("
      (Ref "components-and-fibers") "). 库实现把上下文当作"
      "普通变量传递, 因此组件可能通过闭包或全局变量"
      "误触及另一个组件的上下文. 于是它在那里安装的效应会泄漏到"
      "它自身的生命周期之外, 它在那里读取的余效应会逃出它的依赖规约. "
      "让上下文变为隐式的, 可以同时堵住这两个漏洞.")
   (P "这样的语言还可以让编译器知晓效应和余效应. (1) 对于"
      "效应, 效应迭代器 (" (Ref "def-17") ") 在每一步都分配一个闭包, 用来"
      "保存逆以及它所恢复的状态. 有了执行"
      "效应的语法, 编译器就可以为整个迭代生成单个状态机, 并把"
      "这些逆保存在它的帧中. (2) 对于余效应, 余效应规约可以被"
      "纳入类型系统, 这有两个好处. 第一, 依赖环在编译时就会被"
      "报告, 而不是留给运行时 ("
      (Ref "mutual-dependencies-and-component-granularity") "). 第二, 依赖可以"
      "按其类型的结构来比较, 而不只是按键的同一性, 就像行类型"
      "那样 " (Cites "28") ", 这是对"
      (Ref "dependency-typing-and-versioning") "中结构兼容性的类型层面支持.")
   (P (B "与操作系统的协同设计.") " " (Ref "the-coarse-grained-workaround")
      "观察到动态可组合性的一种粗粒度替代: 操作"
      "系统以进程为粒度提供时间可组合性, 而在其之上的"
      "容器编排者以服务为粒度提供空间可组合性. "
      "与该范式协同设计的操作系统将支持"
      "细粒度的组合, 方法是让组件所声明的余效应规约"
      "成为它所能触及的全部, 并把自身的资源作为余效应提供.")
   (P "这样的操作系统可以提供"
      (Ref "access-control-and-sandboxing") "交给语言之外的机制去解决的沙箱. 它"
      "的做法是把组件限定在它所声明的依赖上, 在组件加载时提供这些依赖, "
      "并且不让任何其他东西能从组件内部触及, 就像"
      "WebAssembly模块在实例化时从其嵌入者那里接收导入一样 " (Cites "78") ". 它"
      "还可以把"
      (Ref "isolation-and-interception") "中的余效应隔离和拦截作为自身的能力提供, 为每个组件"
      "以不同方式绑定一个键, 并中介它所提供的访问.")
   (P "这样的操作系统还可以把自身的资源作为余效应提供. 位于边界之外的"
      "资源, 在运行时把每次获取记录到发起它的组件名下时, 就成为"
      "可撤销的 (" (Ref "system-boundary") "), 而"
      "每个运行时都各自保存一份记录. 把"
      "资源作为余效应提供的操作系统只需保存一次这份记录, 因为它就是分发"
      "资源的一方, 能把资源归属到请求它的组件. 内存和文件"
      "描述符是直接的候选, 为了恢复而追踪它们的工作"
      "已经在内核接口上做过 " (Cites "79" ", " "80") ". 此外, 操作系统可以"
      "让" (Ref "system-boundary") "中只能扣留"
      "或补偿的一些操作变为可撤销的. 以事务方式对持久存储执行写入的系统"
      "可以回滚它 " (Cites "81") ", 而建立在写时复制或不可变"
      "存储之上的系统通过移动一个指针就能回到较早的状态 " (Cites "82" ", " "83") ".")
   (H2. "相关工作" #:id "related-work")
   (P "动态可组合性与若干已有的研究领域相交. 我们综述其中最相关的几条工作脉络, "
      "并逐一说明我们的贡献与它们的区别.")
   (H3. "效应系统与余效应系统" #:id "effect-and-coeffect-systems")
   (P (Ref "preliminaries") "回顾了效应和余效应, 它们是我们工作的理论支柱. "
      "我们先给如今在工业实践中常见的单子的效应系统定位, 再综述三条把效应和余效应"
      "朝着与Cordis相关的方向扩展的研究脉络: 把代数效应重新表述为能力, 赋予效应可逆的语义, "
      "以及在单一的分级规范下统一效应和余效应.")
   (P (B "单子的效应系统.") " 有一类库把效应编码进现有通用语言的类型系统中, "
      "将其表示为由运行时执行的单子的值. Scala中的ZIO " (Cites "84") " 把计算建模为"
      (Code "ZIO[R,E,A]") ", TypeScript中的Effect-TS " (Cites "85") " 则建模为" (Code "Effect&lt;A,E,R&gt;")
      ", 这是一个泛型类型, 其参数描述计算的结果, 带类型的错误, 以及其上下文必须提供的服务; "
      "fp-ts库 " (Cites "86") " 通过基于Reader的单子变换器编码同样的错误通道和需求通道. "
      "这些系统与Cordis有两点不同. 第一, 追踪的代价是单子嵌入: "
      "程序只有写在效应类型之内才能获得追踪, 而Cordis把效应追踪作为普通宿主代码之上的一层叠加. "
      "第二, 需求是通过解释来消解的, 即由一个已安装的服务提供其操作, "
      "而当该服务被撤回时, 其操作所做的事情仍留在原处; Cordis则为每个效应配一个逆, "
      "并随着提供者的来去重新解析需求 (" (Ref "revertible-effects") ", " (Ref "reactive-coeffects") ").")
   (P (B "作为能力的代数效应.") " 代数效应 (" (Ref "effects")
      ") 使效应操作对类型系统可见. 与我们的工作最接近的扩展是Brachth&auml;user等人的Effekt语言, "
      "它把效应类型重新诠释为"
      (Em "能力") " " (Cites "87" ", " "88") ": 效应类型表达的是计算需要从其上下文得到什么, "
      "而不是它可能产生什么副作用. 这一视角与我们的一样, 把上下文视为能力的中介者. "
      "Cordis和Effekt在两方面不同. (1) 在目的上, 代数效应使效应可见是为了实现"
      (Em "模块化的解释") ", 给同一个操作赋予多种处理器语义, 而"
      "Cordis使效应可见是为了实现" (Em "追踪与撤销") ", 为每个"
      "上下文变换配一个逆. (2) 在设定上, Effekt在类型层面上静态地约束效应, "
      "默认采用基于作用域的推理, 其中能力是二等的, 被限制在其词法作用域内, "
      "并通过装箱恢复一等的使用, 装箱通过在类型中追踪被捕获的能力解除了这一限制; "
      "Cordis则在运行时约束效应, 目标是在组件移除时完全恢复资源; "
      (Ref "co-design-with-languages-and-operating-systems") "讨论了一个在这种意义上"
      "使上下文成为二等的语言能提供什么.")
   (P (B "可逆的效应语义.") " 一条平行的脉络赋予效应可逆的语义, 而非解释性的语义. "
      "Heunen等人 " (Cites "89") " 把Hughes的箭头 (arrows) 改造为" (Em "dagger箭头") "和"
      (Em "逆箭头") ", 在可逆的设定下为副作用建模, 刻画了序列化和可变存储这类"
      "其操作允许逆的效应. 这是与我们的可撤销效应最接近的形式化描述: "
      "两者都为每个效应配上撤销它的手段, 而不是通过处理器来消解它. "
      "两者的区别在于可逆性位于何处, 以及要求多少可逆性. Heunen等人在指称的, 范畴的设定下工作, "
      "其中可逆性是一个全局性质, 由构造保证, 因为每个计算都是可逆的, "
      "而且逆是双边的, 从范畴结构中恢复出来. Cordis在运行时追踪逆, 对逆的要求更少: "
      "不要求整个计算可逆, 只要求每个原子效应允许一个单边的逆, "
      "该逆由调用者在应用处提供而不是推导出来, 由此任何复合的逆都通过复合得到 ("
      (Ref "revertible-effects") ").")
   (P (B "作为统一的效应与余效应的分级类型.") " Orchard等人 " (Cites "90") " 提出了"
      (Em "分级模态类型") ", 作为同时涵盖效应推理 (通过分级单子) 和余效应推理 (通过分级余单子) "
      "的统括概念, 并在Granule语言中实现, 证明了单一的类型系统可以同时追踪计算做什么和需要什么; "
      "更近的工作把余效应扩展到类Java的命令式语言 " (Cites "91" ", " "92") " 以及call-by-push-value "
      (Cites "93") ". 所有这些都在类型层面上运作: 效应和余效应是在编译时, "
      "在词法上固定的作用域上检查的静态标注. 我们的贡献与这种分析正交: "
      "我们把同样的两个概念提升为运行时机制, 这使Cordis能够处理动态组合. "
      "时间上的撤回和空间上的依赖随着已加载组件集合的演化而被重新解析, "
      "而不是在一份固定的程序文本上一次性确定.")
   (H3. "编程范式" #:id "programming-paradigms")
   (P "上下文范式 (" (Ref "the-context-paradigm") ") 通过一个显式的上下文中介每个效应和"
      "余效应. 本节先把它与副作用的函数式处理和命令式处理作比较, 再与两种已有的范式作比较, "
      "其中一种与我们共用术语, 另一种与我们对横切关注点的处理方式相同.")
   (P (B "显式传递与隐式变更.") " 纯函数式语言在类型中显式地表达效应: "
      (Code "State") "单子" (&-> $S (tu0 $A $S))
      " " (Cites "23") " 把环境传递穿过每个计算, 以传递本身为代价换来等式推理, "
      "调用路径上的每个函数无论是否触及状态都要接受并返回它; "
      (Ref "effect-and-coeffect-systems") "中的单子的效应系统就是这一极的工业形式. "
      "命令式语言在调用处把效应和依赖留作隐式的, 所以要弄清一次调用对系统做了什么, "
      "就得传递地阅读其实现, 而移动或移除一次调用可能悄无声息地破坏远处的不变式. "
      "上下文范式取前一种处理的可追溯性和后一种处理的易用性: "
      "效应和余效应经过组件持有的上下文, 所以每个操作都可归因于调用它的上下文, "
      "从而归因于该组件, 而其余一切仍是普通的宿主代码. 在这个意义上, "
      "该范式是一层叠加, 可以在任一风格的语言之上实现: 它固定每个操作的指称, "
      "而把其实现交给宿主语言, 在宿主进行变更之处就地实现, 在宿主保持纯粹之处推导实现 ("
      (Ref "def-23") ").")
   (P (B "面向上下文编程.") " COP " (Cites "94" ", " "95") " 为语言配备"
      (Em "层") " -- " "即在运行时根据执行上下文被激活和停用的部分方法和类定义, "
      "使得行为能够适应而基础代码无需指明其上下文依赖 " (Cites "96") ". COP和Cordis的共同之处"
      "在于都把上下文视为一等的, 运行时可变的实体, 并动态地激活和停用行为, "
      "但这种相似只是名义上的. 在COP中, "
      (Q "上下文") "指的是周围的执行情形 (例如位置, 用户, 模式), "
      "而激活改变的是在一个动态作用域的范围内的方法分派; 层既不追踪它引起的副作用, "
      "也不撤销它们, 而且激活不受依赖满足情况的支配. 在Cordis中, 上下文是中介效应和余效应的"
      Γ_∞
      "实体: 激活执行组件的可撤销效应, 并由响应式余效应的满足情况驱动 (" (Ref "reactive-coeffects")
      "), 而停用把它们完全撤销. COP改变的是运行什么行为; Cordis组合并撤销的是组件安装了什么效应和依赖. "
      "两者的差别在于权衡. COP把激活并入宿主语言的方法分派, "
      "以语言特定性为代价换来动态作用域的层范围, 而Cordis作为与语言无关的叠加层, "
      "在共享的上下文上以响应式的方式解析激活. 因此, Cordis能够作为余效应表达的只是COP中"
      "全局的, 值驱动的片段: 依赖上下文在多个实现之间作选择, "
      "而不是动态作用域的激活.")
   (P (B "面向切面编程.") " AOP " (Cites "97" ", " "98") " 把一个横切关注点模块化为"
      "一个" (Em "切面") ": 一个" (Em "切点") "量化在基础程序中选出的"
      (Em "连接点") ", 而" (Em "通知 (advice)") "被织入到每个连接点处. "
      "Cordis针对的是同一个问题, 即本来会散布在各个组件中的上下文相关行为, "
      "但它对应于切面的东西是余效应: 一个许多组件都声明依赖于它的共享中介点, "
      "使得横切行为可以在那里被重塑, 而不必编辑其中任何一个组件. 这两种范式于是在两个维度上不同. (1) "
      (Em "声明与不知情") ": AOP的切点是不知情的和量化的, "
      "匹配任意的连接点, 而其代码并不知道自己被通知了, 而Cordis把横切限定在每个组件"
      "声明的余效应上, 所以其作用范围恰好是那个声明出来的表面. 这带来了确定性和"
      "可追溯性: 应用编排者可以在配置层检查并管控哪些东西横切了一个组件, "
      "而无需阅读或分析其源码, 而AOP的关注点只有通过量化它的切面才能看清. (2) "
      (Em "生命周期集成") ": Cordis中的横切变化由组件的效应承载, "
      "在组件卸载时被撤销, 并以响应式的方式传播到其依赖者, 所以它是动态组合模型之内的一步; "
      "动态AOP系统 " (Cites "99" ", " "100") " 也能在运行时织入和解除织入, 但那是一个独立的操作, "
      "既不绑定到组件的生命周期, 也不会在被通知的代码之间触发重新解析.")
   (H3. "时间可组合性" #:id "related-temporal-composability")
   (P "时间可组合性关注的是在运行中的程序里替换或移除一个组件, 同时恢复它安装的效应. "
      "已有的方法按照如何处理离开的组件的状态和效应来划分: 把状态向前带到后继版本, "
      "通过开发者编写的清理代码恢复效应, 在预先固定的作用域内自动逆转效应, "
      "或者根据运行时通过介入某个接口而积累的记录回收资源.")
   (P (B "有状态的向前迁移.") " 一大类系统通过把组件的状态跨版本向前携带, "
      "在不停机的情况下替换运行中程序的组件. "
      "它们都遵循同样的时机规范: 组件只有到达一个安全的, 无交互的点时才可以被换掉. "
      "Kramer和Magee把这一准则确立为" (Em "静止") " " (Cites "53") ", "
      "Vandewoude等人后来把它放宽为干扰更小的" (Em "安宁性") " " (Cites "54") "; 我们的滚动更新模式 ("
      (Ref "service-multiplexing") ") 通过在卸载提供者之前排空进行中的请求来强制实施它. "
      "动态软件更新 (DSU) 进而通过手写的变换函数把状态向前迁移: Hicks等人面向C的通用DSU "
      (Cites "101") ", Stoyle等人通过con-freeness分析得到的类型安全的更新点 " (Cites "102") ", 以及"
      "Hayden等人的Kitsune " (Cites "103") " 都把旧版本的数据映射为新版本的表示, "
      "原地继承堆对象, 打开的文件和连接, 并重新初始化未迁移的部分. 同样的规范也延伸到持久"
      "状态: Overeem等人 " (Cites "104") " 通过手写的升级操作在模式版本之间转换运行中的事件存储的数据, "
      "同时保持系统可用. "
      "Erlang/OTP " (Cites "15") " 在进程层面采取同样的立场, 通过"
      (Code "code_change/3") "迁移状态, 并通过重启受监督的进程而不是撤销其效应来从故障中恢复; "
      "JavaScript的热模块替换 (例如"
      "webpack " (Cites "48") ", Vite " (Cites "49") ") 在模块层面做同样的事, 通过"
      (Code "module.hot") "或" (Code "import.meta.hot") " API在重新加载前后把状态向前传递. "
      "与Cordis的模块替换 (" (Ref "component-loader")
      ") 相比, 这些方法迁移内存中的状态更为平滑: Cordis撤销旧组件被追踪的效应, "
      "再从一张白纸开始重新应用新组件的效应, 所以组件自己的内存状态"
      "除非放在一个寿命更长的依赖中, 否则不会在重新加载后保留下来, "
      "而在可撤销效应之上叠加DSU式的向前迁移是未来的工作. 尽管如此, Cordis的方法在两方面更"
      "通用: 它不需要DSU和HMR所要求的那种手写迁移函数, "
      "而且它支持完全卸载一个组件并恢复其资源, 而不仅仅是原地更新一个组件.")
   (P (B "开发者编写的恢复.") " 第二类方法通过开发者手写的清理或补偿逻辑来恢复组件的效应. "
      "插件生命周期约定 (例如OSGi " (Cites "52") ", Eclipse的扩展点, IntelliJ和"
      "VSCode) 把清理委托给开发者编写的卸载回调; 命令模式 "
      (Cites "105") " 把一个操作与一个" (Code "undo") "方法封装在一起, "
      "用于撤销/重做栈; saga模型 " (Cites "51") " 把一个长期事务组织为若干步骤, "
      "每一步都配有一个补偿动作; 代数效应处理器可以附加在拆除时运行的"
      "终结器 " (Cites "106") "; 而事件溯源 " (Cites "107") " 通过追加补偿事件来撤回状态, "
      "根本不执行逆操作. 在所有这些方法中, "
      "逆都是一项不被强制的义务, 与操作脱钩, 所以一旦忘了写, 就会悄无声息地泄漏资源 (如"
      (Ref "plugin-systems")
      "中的实证记录所示). React的" (Code "useEffect") "钩子 " (Cites "108") " 最接近于在结构上为效应配上"
      "其逆, 它返回一个清理函数, 由运行时在每次重新执行之前和卸载时调用. "
      "它的不足在于可组合性: 钩子只能在组件或另一个钩子的顶层调用, "
      "不能在条件, 循环或嵌套函数中调用, 而且其效应体既不接受异步函数, 也不接受"
      "迭代器. 因此效应不能由其他效应组装而成, 也不能与控制流交织, "
      "也就没有任何东西可以用来推导复合的逆. Cordis的"
      "效应没有这样的限制: 它们是可以自由复合的普通操作, "
      "可以异步运行, 并且只要求为每个原子效应手写一个逆, "
      "任何复合的逆都由此通过复合推导出来, 所以组装已有的效应完全不需要编写逆. "
      "这种为每个效应在结构上配上其逆的做法, 使完全恢复成为系统的不变式, "
      "而不是开发者自律的问题.")
   (P (B "静态作用域的逆转.") " 第三类方法通过构造自动地逆转效应, "
      "但把逆转限定在预先固定的作用域内. 软件事务内存 "
      (Cites "109" ", " "110") " 源自硬件事务内存 " (Cites "111") ", "
      "它记录一份读/写日志, 使一组内存操作要么提交, 要么中止, "
      "并把内存回滚到事务之前的状态. 可逆计算, 从"
      "Landauer和Bennett的热力学分析 " (Cites "112" ", " "113") " 到Janus "
      (Cites "114") " 这样的可逆语言, 走得更远, 使整个计算的每一步都全局可逆. "
      "可逆的进程演算把回溯直接内建在语义中: "
      "RCCS " (Cites "115") " 为每个进程附带一份记忆, 并允许在一步所通向的过去因果等价时撤回这一步, "
      "Phillips和Ulidowski " (Cites "116") " "
      "则统一地为CCS, ACP和CSP推导出可逆的算子, 同时保持它们的"
      "正向操作语义. 他们的因果一致性准则是Cordis的恢复所遵循的顺序在并发中的"
      "对应物, 这一顺序即累加器以后进先出的顺序应用组件自己的逆, 以及"
      (Ref "lifecycle") "的守卫把提供者的撤回推迟到其消费者都已"
      "停用之后 (" (Ref "thm-70") "). 然而, 其作用范围由语义固定, 执行过的每个"
      "动作都保持可撤销, 而Cordis的组件为每个原子效应提供一个逆, "
      "其累加器把上下文带回到其组合开始的地方. 线性类型 " (Cites "117") ", RAII " (Cites "4") " 和Rust的所有权系统 " (Cites "63") " 把"
      "资源的释放绑定到一个词法区域. 它们都静态地固定逆转的作用域和范围; "
      "相比之下, Cordis不预先固定这样的作用域: 它在组件的生命周期上撤销任意的"
      "上下文操作, 并把词法的资源管理视为互补的, 适用于单个组件内部的局部资源. "
      "验证在数据结构的粒度上提供了同样的配对. Kim和Rinard为一组集合和映射实现的"
      "每个改变状态的操作规约并验证了一个逆, 连同两个操作可交换的"
      "条件, 他们在抽象状态上推理, 使得留下等价而非相同结构的顺序也算作可交换 " (Cites "118") ". "
      "因此, " (Ref "attaining-independence") "对余效应要求的两种要素"
      "在大多数键所公开的接口上都是可以机械检查的, 而他们宁可用逆而不用状态的保存副本的理由, "
      "正是" (Ref "revertible-effects") "所依据的理由. 他们的逆不能复合, 每个逆都只"
      "针对一个操作验证, 而Cordis的累加器承载的是整个生命周期的逆.")
   (P (B "介入式回收.") " 第四类方法在组件本身不提供逆的情况下回收它所获取的东西, "
      "做法是在一个由运行时控制的接口处记录它的获取. Nooks " (Cites "79") " 包装了每个跨越"
      "Linux内核与其可加载扩展之间边界的调用, 使扩展触及的内核对象都经过一个对象追踪器, "
      "其记录告诉恢复管理器在扩展失败时要释放什么; 影子驱动 " (Cites "80") " 从另一侧截取同样的"
      "调用, 记录决定驱动状态的请求和配置, 使重启后的实例能被恢复到该状态. Akeso " (Cites "119") " "
      "则改用编译器插桩获得记录, 把内核执行划分为可嵌套的恢复域, "
      "这些域记录自己的状态变化和跨线程依赖, 并把出错的请求连同依赖于它的每个域一起回滚. "
      "因此, 回收源自运行时维护的记录, 而不是源自开发者记得去写的清理代码, "
      "这使这一类方法成为可撤销效应在系统层面上最接近的先例. 它与Cordis的区别在于"
      "词汇和作用范围. 平台固定了能被记录的东西, 无论是按内核对象类型编写的释放"
      "代码, 每个驱动类别一个影子, 还是每个被插桩的分配器一个逆, "
      "所以组件只能持有平台已经知道如何释放的资源; 而Cordis的组件引入它自己的效应, "
      "并为每个原子效应提供一个逆 (" (Ref "revertible-effects") "). 回收同样"
      "受限于一个提交的请求或同一扩展的一次重启, "
      "而Cordis在组件的整个生命期上撤销, 并把移除传播到其依赖者, "
      "后者再依次释放它们自己的效应 (" (Ref "reactive-coeffects") ").")
   (H3. "空间可组合性" #:id "related-spatial-composability")
   (P "空间可组合性关注的是如何声明和绑定一个组件对其他组件的依赖. "
      "已有的机制按绑定如何响应变化来划分: 在初始化时一次性连接依赖, "
      "对整个组件的可用性作出响应, 或者在单个值的粒度上传播变化.")
   (P (B "初始化时的依赖连接.") " 两种已有的机制在初始化时把组件连接在一起. "
      "依赖注入框架 " (Cites "39") " "
      "(例如Spring " (Cites "120") ", Guice, Angular, Inversify) 在初始化时把依赖注入到组件中, "
      "而UI框架的上下文 (例如Vue.js的" (Code "provide/inject")
      "和React的Context API) 沿组件树传递依赖. 有些支持动态"
      "作用域 (例如Spring的prototype/request作用域, Angular的层级注入器), "
      "但两者都不会以响应式的方式重新解析: 当提供者在运行时被替换或移除时, "
      "已有的依赖者既不会被停用, 也不会被重新初始化, 而且它们都不"
      "提供我们的组件状态机所提供的那种生命周期管理. "
      "Cordis的响应式余效应 (" (Ref "reactive-coeffects") ") 提供了这一点: "
      "每当满足谓词发生变化, 通知机制就触发生命周期转移.")
   (P (B "对可用性作出响应的组件模型.") " 与我们的响应式余效应最接近的先例"
      "对服务的可用性作出响应. OSGi的Declarative Services和iPOJO "
      (Cites "121" ", " "122") " 让组件声明所提供的和所需要的服务, 由运行时在服务出现和消失时"
      "自动激活和停用它们; "
      "iPOJO的Gravity项目 " (Cites "122") " 明确以自主地在运行时适应变化的服务可用性为目标, "
      "其提供/需要模型直接预示了"
      "Cordis的" (Code "ctx.provide/ctx.get") "模式. R-OSGi " (Cites "55") " 通过RPC把同样的"
      "抽象透明地扩展到分布式环境, 把网络故障映射为服务撤回事件, 这种模式在"
      (Ref "service-multiplexing") "中作为Cordis模型的一个扩展被讨论. "
      "所有这些系统都通过停用回调来恢复, 而这在两方面受限. 第一, 回调是手写的, "
      "所以资源安全依赖于开发者的自律, 忘了写一个就会悄无声息地泄漏. "
      "第二, 回调是同步的: 若拆除需要与正在离开的依赖进行一次异步交互, "
      "这些框架不提供等待它的协议, 只能对一个可能已经过时的引用进行阻塞等待. "
      "Cordis的响应式余效应弥补了这两个缺口: 停用撤销依赖者累积的效应, "
      "而其惯性的" $Unloading "状态 (" (Ref "extensions") ") 会把异步"
      "拆除运行到完成, 然后才对进一步的变化作出反应.")
   (P (B "值层面的响应性.") " 函数式响应式编程 (FRP) " (Cites "123") " 及其"
      "现代化身 (例如SolidJS中的信号 " (Cites "124" ", " "125") ", Vue的响应式系统, "
      "Angular Signals) 在" (Em "值层面") "的粒度上传播变化: 当一个"
      "信号变化时, 派生的计算会同步地或在一个调度器之下被重新求值 "
      (Cites "126") ". Cordis的响应式余效应在" (Em "组件层面")
      "的粒度上起作用, 增加了值层面的传播所不建模的异步生命周期语义. "
      "同样的粒度差异在一致性方面则反过来: "
      "在一个轮次中按依赖图所固定的顺序传播, 使FRP能够要求"
      "没有任何派生计算读到已更新输入和过时输入的混合, 这就是"
      (Em "无毛刺性 (glitch freedom)") " " (Cites "127") ", 而Cordis没有轮次的对应物, "
      "编排动作是逐个到来的, 它只保证没有任何单个"
      "转移横跨其余效应的两次解析 (" (Ref "thm-71") "). 两者"
      "是互补而非竞争的: Cordis的余效应本身可以携带响应式的"
      "值, 而组件只根据它实际消费的部分进行更新, 从而把"
      "组件层面的响应性细化为跨越两个层面的更细粒度的响应式余效应.")
   (H2. "结论" #:id "conclusion")
   (P "我们通过把效应和余效应这两个经典概念提升为运行时机制, 给出了动态可组合性的"
      "形式化基础. "
      (Em "可撤销效应") "解决局部时间可组合性: 每个上下文"
      "变换都带有一个由运行时持有的逆, 而且追踪和恢复都保持复合, "
      "所以在组件移除时上下文得以恢复. "
      (Em "响应式余效应") "解决局部空间可组合性: 每个上下文变化"
      "都依据组件的余效应规约被归类为激活的, 停用的或中性的, "
      "而这一归类驱动组件的激活和停用. 我们进而把效应上下文和余效应上下文统一为单一的"
      "上下文类型, 并通过它中介每个效应和余效应, 由此得到一种我们称为"
      (Em "上下文范式") "的规范; 这种中介诱导出一种观察等价, "
      "不同组件的效应在这种观察等价的意义下达到独立性. "
      "把这些机制结合进" (Em "组件") "这一概念, 我们给出了一个"
      "动态组合的演算, 其元理论把时空可组合性从单个组件推广到由交织的组件构成的整个系统. "
      "我们把这一范式实现为" (I "Cordis") "元框架, 它包括一个提供效应"
      "追踪和余效应解析的核心库, 以及一个带有配置调和与热模块替换的声明式组件加载器. "
      "Koishi的案例研究在一个拥有超过4000个社区插件的生产系统中验证了Cordis的设计.")
   (P "在由人维护的插件生态之外, 未来验证的一个引人注目的方向"
      "是自演化智能体框架 (" (Ref "self-evolving-agent-harnesses") "), 在其中"
      "AI智能体持续地, 在很少的人类监督下生成并替换它自己的框架组件. "
      "在这样的环境中应用Cordis, 将能验证在快速的组件替换下完全恢复的时间"
      "保证, 以及在频繁的拓扑变化下依赖协调的空间保证. 这样的"
      "验证将证明该范式适合作为智能体框架及其他自主系统中"
      "可恢复的, 协调的, 持续的自演化的基础.")
   (H2 #:attr* '((id "references")) "参考文献")
   (keyword-apply
    Table
    '(#:attr*)
    '(((style "width: 100%; border-collapse: collapse")))
    (list
    (Bib 1 "D. L. Parnas, &ldquo;On the criteria to be used in decomposing systems into modules,&rdquo; " (I "Communications of the ACM") ", vol. 15, no. 12, pp. 1053&ndash;1058, 1972, doi: 10.1145/361598.361623.")
    (Bib 2 "D. Birsan, &ldquo;On Plug-ins and Extensible Architectures,&rdquo; " (I "ACM Queue") ", vol. 3, no. 2, pp. 40&ndash;46, 2005, doi: 10.1145/1053331.1053345.")
    (Bib 3 "B. Burns, B. Grant, D. Oppenheimer, E. Brewer, and J. Wilkes, &ldquo;Borg, Omega, and Kubernetes,&rdquo; " (I "Communications of the ACM") ", vol. 59, no. 5, pp. 50&ndash;57, 2016, doi: 10.1145/2890784.")
    (Bib 4 "B. Stroustrup, " (I "The Design and Evolution of C++") ". Addison-Wesley, 1994.")
    (Bib 5 "S. Marlow, S. Peyton Jones, A. Moran, and J. Reppy, &ldquo;Asynchronous Exceptions in Haskell,&rdquo; in " (I "Proceedings of the ACM SIGPLAN 2001 Conference on Programming Language Design and Implementation") ", in PLDI '01. New York, NY, USA: Association for Computing Machinery, 2001, pp. 274&ndash;285. doi: 10.1145/378795.378858.")
    (Bib 6 "L. Cardelli, &ldquo;Program Fragments, Linking, and Modularization,&rdquo; in " (I "Proceedings of the 24th ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages (POPL 1997)") ", ACM Press, 1997, pp. 266&ndash;277. doi: 10.1145/263699.263735.")
    (Bib 7 "C. Szyperski, " (I "Component Software: Beyond Object-Oriented Programming") ", 2nd ed. Addison-Wesley, 2002.")
    (Bib 8 "R. Lopopolo, &ldquo;Harness Engineering: Leveraging Codex in an Agent-First World.&rdquo; [Online]. Available: " (Url "https://openai.com/index/harness-engineering/"))
    (Bib 9 "Anthropic, &ldquo;Harness Design for Long-Running Application Development.&rdquo; [Online]. Available: " (Url "https://www.anthropic.com/engineering/harness-design-long-running-apps"))
    (Bib 10 "L. Wang " (I "et al.") ", &ldquo;A Survey on Large Language Model Based Autonomous Agents,&rdquo; " (I "Frontiers of Computer Science") ", vol. 18, no. 6, p. 186345, 2024, doi: 10.1007/s11704-024-40231-1.")
    (Bib 11 "Y. Qin " (I "et al.") ", &ldquo;Tool Learning with Foundation Models,&rdquo; " (I "ACM Computing Surveys") ", 2025, doi: 10.1145/3704435.")
    (Bib 12 "C. Packer, V. Fang, S. G. Patil, K. Lin, S. Wooders, and J. E. Gonzalez, &ldquo;MemGPT: Towards LLMs as Operating Systems,&rdquo; " (I "CoRR") ", vol. abs/2310.08560, 2023.")
    (Bib 13 "T. Guo " (I "et al.") ", &ldquo;Large Language Model Based Multi-Agents: A Survey of Progress and Challenges,&rdquo; in " (I "Proceedings of the Thirty-Third International Joint Conference on Artificial Intelligence") ", in IJCAI 2024. 2024, pp. 8048&ndash;8057. doi: 10.24963/ijcai.2024/890.")
    (Bib 14 "T. Cai, X. Wang, T. Ma, X. Chen, and D. Zhou, &ldquo;Large Language Models as Tool Makers,&rdquo; in " (I "Proceedings of the Twelfth International Conference on Learning Representations") ", in ICLR 2024. 2024. [Online]. Available: " (Url "https://openreview.net/forum?id=qV83K9d5WB"))
    (Bib 15 "J. Armstrong, &ldquo;Making Reliable Distributed Systems in the Presence of Software Errors,&rdquo; Doctoral dissertation, 2003. [Online]. Available: " (Url "https://erlang.org/download/armstrong_thesis_2003.pdf"))
    (Bib 16 "E. Moggi, &ldquo;Notions of computation and monads,&rdquo; " (I "Information and Computation") ", vol. 93, no. 1, pp. 55&ndash;92, 1991, doi: 10.1016/0890-5401(91)90052-4.")
    (Bib 17 "G. Plotkin and J. Power, &ldquo;Adequacy for Algebraic Effects,&rdquo; in " (I "Foundations of Software Science and Computation Structures") ", F. Honsell and M. Miculan, Eds., Berlin, Heidelberg: Springer Berlin Heidelberg, 2001, pp. 1&ndash;24.")
    (Bib 18 "T. Petricek, D. Orchard, and A. Mycroft, &ldquo;Coeffects: unified static analysis of context-dependence,&rdquo; in " (I "Proceedings of the 40th International Conference on Automata, Languages, and Programming - Volume Part II") ", in ICALP'13. Riga, Latvia: Springer-Verlag, 2013, pp. 385&ndash;397. doi: 10.1007/978-3-642-39212-2_35.")
    (Bib 19 "M. Gaboardi, S.-ya Katsumata, D. Orchard, F. Breuvart, and T. Uustalu, &ldquo;Combining effects and coeffects via grading,&rdquo; in " (I "Proceedings of the 21st ACM SIGPLAN International Conference on Functional Programming") ", in ICFP 2016. Nara, Japan: Association for Computing Machinery, 2016, pp. 476&ndash;489. doi: 10.1145/2951913.2951939.")
    (Bib 20 "A. Church, &ldquo;A Formulation of the Simple Theory of Types,&rdquo; " (I "The Journal of Symbolic Logic") ", vol. 5, no. 2, pp. 56&ndash;68, 1940, doi: 10.2307/2266170.")
    (Bib 21 "B. C. Pierce, " (I "Types and Programming Languages") ". MIT Press, 2002.")
    (Bib 22 "J. M. Lucassen and D. K. Gifford, &ldquo;Polymorphic Effect Systems,&rdquo; in " (I "Proceedings of the 15th ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages") ", in POPL '88. San Diego, California, USA: Association for Computing Machinery, 1988, pp. 47&ndash;57. doi: 10.1145/73560.73564.")
    (Bib 23 "P. Wadler, &ldquo;Monads for functional programming,&rdquo; in " (I "Program Design Calculi") ", M. Broy, Ed., Berlin, Heidelberg: Springer Berlin Heidelberg, 1993, pp. 233&ndash;264.")
    (Bib 24 "G. Plotkin and J. Power, &ldquo;Notions of Computation Determine Monads,&rdquo; in " (I "Foundations of Software Science and Computation Structures") ", Berlin, Heidelberg: Springer Berlin Heidelberg, 2002, pp. 342&ndash;356. doi: 10.1007/3-540-45931-6_24.")
    (Bib 25 "G. Plotkin and M. Pretnar, &ldquo;Handlers of Algebraic Effects,&rdquo; in " (I "Programming Languages and Systems (ESOP)") ", Berlin, Heidelberg: Springer Berlin Heidelberg, 2009, pp. 80&ndash;94. doi: 10.1007/978-3-642-00590-9_7.")
    (Bib 26 "M. Pretnar, &ldquo;An Introduction to Algebraic Effects and Handlers. Invited tutorial paper,&rdquo; " (I "Electron. Notes Theor. Comput. Sci.") ", vol. 319, no. C, pp. 19&ndash;35, Dec. 2015, doi: 10.1016/j.entcs.2015.12.003.")
    (Bib 27 "D. Leijen, &ldquo;Koka: Programming with Row Polymorphic Effect Types,&rdquo; " (I "Electronic Proceedings in Theoretical Computer Science") ", vol. 153, pp. 100&ndash;126, Jun. 2014, doi: 10.4204/eptcs.153.8.")
    (Bib 28 "D. Leijen, &ldquo;Type directed compilation of row-typed algebraic effects,&rdquo; in " (I "Proceedings of the 44th ACM SIGPLAN Symposium on Principles of Programming Languages") ", in POPL '17. Paris, France: Association for Computing Machinery, 2017, pp. 486&ndash;499. doi: 10.1145/3009837.3009872.")
    (Bib 29 "A. Bauer and M. Pretnar, &ldquo;Programming with algebraic effects and handlers,&rdquo; " (I "Journal of Logical and Algebraic Methods in Programming") ", vol. 84, no. 1, pp. 108&ndash;123, Jan. 2015, doi: 10.1016/j.jlamp.2014.02.001.")
    (Bib 30 "K. Sivaramakrishnan " (I "et al.") ", &ldquo;Retrofitting parallelism onto OCaml,&rdquo; " (I "Proc. ACM Program. Lang.") ", vol. 4, no. ICFP, Aug. 2020, doi: 10.1145/3408995.")
    (Bib 31 "T. Petricek, D. Orchard, and A. Mycroft, &ldquo;Coeffects: a calculus of context-dependent computation,&rdquo; in " (I "Proceedings of the 19th ACM SIGPLAN International Conference on Functional Programming") ", in ICFP '14. Gothenburg, Sweden: Association for Computing Machinery, 2014, pp. 123&ndash;135. doi: 10.1145/2628136.2628160.")
    (Bib 32 "T. Uustalu and V. Vene, &ldquo;Comonadic Notions of Computation,&rdquo; " (I "Electronic Notes in Theoretical Computer Science") ", vol. 203, no. 5, pp. 263&ndash;284, 2008, doi: 10.1016/j.entcs.2008.05.029.")
    (Bib 33 "A. Brunel, M. Gaboardi, D. Mazza, and S. Zdancewic, &ldquo;A Core Quantitative Coeffect Calculus,&rdquo; in " (I "Proceedings of the 23rd European Symposium on Programming Languages and Systems - Volume 8410") ", Berlin, Heidelberg: Springer-Verlag, 2014, pp. 351&ndash;370. doi: 10.1007/978-3-642-54833-8_19.")
    (Bib 34 "J. Reed and B. C. Pierce, &ldquo;Distance makes the types grow stronger: a calculus for differential privacy,&rdquo; " (I "SIGPLAN Not.") ", vol. 45, no. 9, pp. 157&ndash;168, Sep. 2010, doi: 10.1145/1932681.1863568.")
    (Bib 35 "M. Abadi, A. Banerjee, N. Heintze, and J. G. Riecke, &ldquo;A core calculus of dependency,&rdquo; in " (I "Proceedings of the 26th ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages") ", in POPL '99. San Antonio, Texas, USA: Association for Computing Machinery, 1999, pp. 147&ndash;160. doi: 10.1145/292540.292555.")
    (Bib 36 "D. E. Denning, &ldquo;A lattice model of secure information flow,&rdquo; " (I "Commun. ACM") ", vol. 19, no. 5, pp. 236&ndash;243, May 1976, doi: 10.1145/360051.360056.")
    (Bib 37 "U. Dal Lago and F. Gavazzo, &ldquo;A relational theory of effects and coeffects,&rdquo; " (I "Proc. ACM Program. Lang.") ", vol. 6, no. POPL, Jan. 2022, doi: 10.1145/3498692.")
    (Bib 38 "R. P. James and A. Sabry, &ldquo;Yield: Mainstream Delimited Continuations,&rdquo; in " (I "First International Workshop on the Theory and Practice of Delimited Continuations (TPDC 2011)") ", 2011, pp. 20&ndash;32. [Online]. Available: " (Url "https://homes.luddy.indiana.edu/sabry/files/yield.pdf"))
    (Bib 39 "M. Fowler, &ldquo;Inversion of Control Containers and the Dependency Injection pattern.&rdquo; [Online]. Available: " (Url "https://martinfowler.com/articles/injection.html"))
    (Bib 40 "A. M. Pitts and I. D. B. Stark, &ldquo;Observable Properties of Higher Order Functions that Dynamically Create Local Names, or What's New?,&rdquo; in " (I "Mathematical Foundations of Computer Science 1993 (MFCS 1993)") ", in Lecture Notes in Computer Science, vol. 711. Springer, 1993, pp. 122&ndash;141. doi: 10.1007/3-540-57182-5\\_8.")
    (Bib 41 "G. D. Plotkin, &ldquo;LCF Considered as a Programming Language,&rdquo; " (I "Theoretical Computer Science") ", vol. 5, no. 3, pp. 223&ndash;255, 1977, doi: 10.1016/0304-3975(77)90044-5.")
    (Bib 42 "D. R. Ghica, K. Muroya, and T. Waugh Ambridge, &ldquo;A Robust Graph-Based Approach to Observational Equivalence,&rdquo; " (I "Logical Methods in Computer Science") ", vol. 21, no. 2, p. 8:1&ndash;8:95, 2025, doi: 10.46298/LMCS-21(2:8)2025.")
    (Bib 43 "M. Shapiro, N. Preguiça, C. Baquero, and M. Zawirski, &ldquo;A Comprehensive Study of Convergent and Commutative Replicated Data Types,&rdquo; technical report RR-7506, 2011.")
    (Bib 44 "X. Leroy and S. Blazy, &ldquo;Formal Verification of a C-like Memory Model and Its Uses for Verifying Program Transformations,&rdquo; " (I "Journal of Automated Reasoning") ", vol. 41, no. 1, pp. 1&ndash;31, 2008, doi: 10.1007/s10817-008-9099-0.")
    (Bib 45 "A. T. Clements, M. F. Kaashoek, N. Zeldovich, R. T. Morris, and E. Kohler, &ldquo;The Scalable Commutativity Rule: Designing Scalable Software for Multicore Processors,&rdquo; in " (I "Proceedings of the 24th ACM Symposium on Operating Systems Principles") ", 2013, pp. 1&ndash;17. doi: 10.1145/2517349.2522712.")
    (Bib 46 "A. W. Mazurkiewicz, &ldquo;Trace Theory,&rdquo; in " (I "Petri Nets: Applications and Relationships to Other Models of Concurrency, Advances in Petri Nets 1986, Part II") ", in Lecture Notes in Computer Science, vol. 255. Springer, 1987, pp. 279&ndash;324. doi: 10.1007/3-540-17906-2_30.")
    (Bib 47 "U. A. Acar, G. E. Blelloch, and R. Harper, &ldquo;Adaptive functional programming,&rdquo; " (I "ACM Transactions on Programming Languages and Systems") ", vol. 28, no. 6, pp. 990&ndash;1034, 2006, doi: 10.1145/1186632.1186634.")
    (Bib 48 "webpack, &ldquo;Hot Module Replacement.&rdquo; [Online]. Available: " (Url "https://webpack.js.org/api/hot-module-replacement/"))
    (Bib 49 "Vite, &ldquo;HMR API.&rdquo; [Online]. Available: " (Url "https://vite.dev/guide/api-hmr"))
    (Bib 50 "E. N. (M. Elnozahy, L. Alvisi, Y.-M. Wang, and D. B. Johnson, &ldquo;A Survey of Rollback-Recovery Protocols in Message-Passing Systems,&rdquo; " (I "ACM Computing Surveys") ", vol. 34, no. 3, pp. 375&ndash;408, 2002, doi: 10.1145/568522.568525.")
    (Bib 51 "H. Garcia-Molina and K. Salem, &ldquo;Sagas,&rdquo; in " (I "Proceedings of the 1987 ACM SIGMOD International Conference on Management of Data") ", in SIGMOD '87. 1987, pp. 249&ndash;259. doi: 10.1145/38713.38742.")
    (Bib 52 "OSGi Alliance, " (I "OSGi Core Release 8") ". OSGi Alliance, 2020. [Online]. Available: " (Url "https://docs.osgi.org/specification/osgi.core/8.0.0/"))
    (Bib 53 "J. Kramer and J. Magee, &ldquo;The Evolving Philosophers Problem: Dynamic Change Management,&rdquo; " (I "IEEE Transactions on Software Engineering") ", vol. 16, no. 11, pp. 1293&ndash;1306, 1990, doi: 10.1109/32.60317.")
    (Bib 54 "Y. Vandewoude, P. Ebraert, Y. Berbers, and T. D'Hondt, &ldquo;Tranquility: A Low Disruptive Alternative to Quiescence for Ensuring Safe Dynamic Updates,&rdquo; " (I "IEEE Transactions on Software Engineering") ", vol. 33, no. 12, pp. 856&ndash;868, 2007, doi: 10.1109/tse.2007.70733.")
    (Bib 55 "J. S. Rellermeyer, G. Alonso, and T. Roscoe, &ldquo;R-OSGi: Distributed Applications Through Software Modularization,&rdquo; in " (I "Proceedings of the ACM/IFIP/USENIX 8th International Middleware Conference") ", in Middleware '07. 2007, pp. 1&ndash;20. doi: 10.1007/978-3-540-76778-7_1.")
    (Bib 56 "J. B. Dennis and E. C. Van Horn, &ldquo;Programming Semantics for Multiprogrammed Computations,&rdquo; " (I "Communications of the ACM") ", vol. 9, no. 3, pp. 143&ndash;155, 1966, doi: 10.1145/365230.365252.")
    (Bib 57 "M. S. Miller, K.-P. Yee, and J. Shapiro, &ldquo;Capability Myths Demolished,&rdquo; technical report SRL2003&ndash;2, 2003. [Online]. Available: " (Url "http://zesty.ca/capmyths/usenix.pdf"))
    (Bib 58 "R. N. M. Watson, J. Anderson, B. Laurie, and K. Kennaway, &ldquo;Capsicum: Practical Capabilities for UNIX,&rdquo; in " (I "Proceedings of the 19th USENIX Security Symposium") ", 2010, pp. 29&ndash;46. [Online]. Available: " (Url "https://www.usenix.org/legacy/events/sec10/tech/full_papers/Watson.pdf"))
    (Bib 59 "R. Wahbe, S. Lucco, T. E. Anderson, and S. L. Graham, &ldquo;Efficient Software-Based Fault Isolation,&rdquo; in " (I "Proceedings of the 14th ACM Symposium on Operating Systems Principles") ", in SOSP '93. 1993, pp. 203&ndash;216. doi: 10.1145/168619.168635.")
    (Bib 60 "A. Barth, A. P. Felt, P. Saxena, and A. Boodman, &ldquo;Protecting Browsers from Extension Vulnerabilities,&rdquo; in " (I "Proceedings of the 17th Annual Network and Distributed System Security Symposium") ", in NDSS '10. 2010. [Online]. Available: " (Url "https://www.ndss-symposium.org/ndss2010/protecting-browsers-extension-vulnerabilities/"))
    (Bib 61 "W. W. Ho and R. A. Olsson, &ldquo;An Approach to Genuine Dynamic Linking,&rdquo; " (I "Software: Practice and Experience") ", vol. 21, no. 4, pp. 375&ndash;390, 1991, doi: 10.1002/SPE.4380210404.")
    (Bib 62 "P. Wadler and S. Blott, &ldquo;How to Make Ad-hoc Polymorphism Less Ad Hoc,&rdquo; in " (I "Proceedings of the 16th ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages") ", in POPL '89. 1989, pp. 60&ndash;76. doi: 10.1145/75277.75283.")
    (Bib 63 "F. Klock and N. Matsakis, &ldquo;The Rust Language and Type System,&rdquo; in " (I "ACM SIGPLAN ML Family Workshop") ", Gothenburg, Sweden, Sep. 2014.")
    (Bib 64 "D. Dreyer, R. Harper, M. M. T. Chakravarty, and G. Keller, &ldquo;Modular Type Classes,&rdquo; in " (I "Proceedings of the 34th ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages") ", in POPL '07. 2007, pp. 63&ndash;70. doi: 10.1145/1190216.1190229.")
    (Bib 65 "Microsoft, &ldquo;Declaration Merging.&rdquo; [Online]. Available: " (Url "https://www.typescriptlang.org/docs/handbook/declaration-merging.html"))
    (Bib 66 "T. Van Cutsem and M. S. Miller, &ldquo;Proxies: Design Principles for Robust Object-oriented Intercession APIs,&rdquo; in " (I "Proceedings of the 6th Symposium on Dynamic Languages") ", in DLS '10. 2010, pp. 59&ndash;72. doi: 10.1145/1869631.1869638.")
    (Bib 67 "R. Hettinger, &ldquo;Descriptor HowTo Guide.&rdquo; [Online]. Available: " (Url "https://docs.python.org/3/howto/descriptor.html"))
    (Bib 68 "P. Maes, &ldquo;Concepts and Experiments in Computational Reflection,&rdquo; in " (I "Conference on Object-Oriented Programming Systems, Languages, and Applications (OOPSLA)") ", 1987, pp. 147&ndash;155. doi: 10.1145/38765.38821.")
    (Bib 69 "G. Bracha and D. M. Ungar, &ldquo;Mirrors: design principles for meta-level facilities of object-oriented programming languages,&rdquo; in " (I "Proceedings of the 19th Annual ACM SIGPLAN Conference on Object-Oriented Programming, Systems, Languages, and Applications (OOPSLA)") ", 2004, pp. 331&ndash;344. doi: 10.1145/1028976.1029004.")
    (Bib 70 "R. Rouvoy and P. Merle, &ldquo;Leveraging component-based software engineering with Fraclet,&rdquo; " (I "Annals of Telecommunications") ", vol. 64, no. 1&ndash;2, pp. 65&ndash;79, 2009, doi: 10.1007/s12243-008-0072-z.")
    (Bib 71 "E. Burmako, &ldquo;Scala Macros: Let Our Powers Combine!,&rdquo; in " (I "Proceedings of the 4th Workshop on Scala") ", in SCALA@ECOOP '13. 2013, p. 3:1&ndash;3:10. doi: 10.1145/2489837.2489840.")
    (Bib 72 "S. Raemaekers, A. van Deursen, and J. Visser, &ldquo;Semantic Versioning and Impact of Breaking Changes in the Maven Repository,&rdquo; " (I "Journal of Systems and Software") ", vol. 129, pp. 140&ndash;158, 2017, doi: 10.1016/j.jss.2016.04.008.")
    (Bib 73 "P. Lam, J. Dietrich, and D. J. Pearce, &ldquo;Putting the Semantics into Semantic Versioning,&rdquo; in " (I "Proceedings of the 2020 ACM SIGPLAN International Symposium on New Ideas, New Paradigms, and Reflections on Programming and Software") ", in Onward! '20. 2020, pp. 157&ndash;179. doi: 10.1145/3426428.3426922.")
    (Bib 74 "P. Abate, R. Di Cosmo, R. Treinen, and S. Zacchiroli, &ldquo;Dependency Solving: A Separate Concern in Component Evolution Management,&rdquo; " (I "Journal of Systems and Software") ", vol. 85, no. 10, pp. 2228&ndash;2240, 2012, doi: 10.1016/j.jss.2012.02.018.")
    (Bib 75 "L. Cardelli, &ldquo;Structural Subtyping and the Notion of Power Type,&rdquo; in " (I "Proceedings of the 15th ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages") ", in POPL '88. 1988, pp. 70&ndash;79. doi: 10.1145/73560.73566.")
    (Bib 76 "B. Meyer, &ldquo;Applying \"Design by Contract\",&rdquo; " (I "Computer") ", vol. 25, no. 10, pp. 40&ndash;51, 1992, doi: 10.1109/2.161279.")
    (Bib 77 "B. C. Pierce, &ldquo;Bounded Quantification is Undecidable,&rdquo; " (I "Information and Computation") ", vol. 112, no. 1, pp. 131&ndash;165, 1994, doi: 10.1006/inco.1994.1055.")
    (Bib 78 "A. Haas " (I "et al.") ", &ldquo;Bringing the web up to speed with WebAssembly,&rdquo; in " (I "Proceedings of the 38th ACM SIGPLAN Conference on Programming Language Design and Implementation (PLDI)") ", ACM, 2017, pp. 185&ndash;200. doi: 10.1145/3062341.3062363.")
    (Bib 79 "M. M. Swift, B. N. Bershad, and H. M. Levy, &ldquo;Improving the reliability of commodity operating systems,&rdquo; in " (I "Proceedings of the 19th ACM Symposium on Operating Systems Principles (SOSP)") ", ACM, 2003, pp. 207&ndash;222. doi: 10.1145/945445.945466.")
    (Bib 80 "M. M. Swift, M. Annamalai, B. N. Bershad, and H. M. Levy, &ldquo;Recovering device drivers,&rdquo; " (I "ACM Transactions on Computer Systems") ", vol. 24, no. 4, pp. 333&ndash;360, 2006, doi: 10.1145/1189256.1189257.")
    (Bib 81 "D. E. Porter, O. S. Hofmann, C. J. Rossbach, A. Benn, and E. Witchel, &ldquo;Operating System Transactions,&rdquo; in " (I "Proceedings of the 22nd ACM Symposium on Operating Systems Principles (SOSP)") ", ACM, 2009, pp. 161&ndash;176. doi: 10.1145/1629575.1629591.")
    (Bib 82 "O. Kiselyov and C.-chieh Shan, &ldquo;Delimited Continuations in Operating Systems,&rdquo; in " (I "Modeling and Using Context (CONTEXT 2007)") ", in Lecture Notes in Computer Science, vol. 4635. Springer, 2007, pp. 291&ndash;302. doi: 10.1007/978-3-540-74255-5_22.")
    (Bib 83 "E. Dolstra and A. Löh, &ldquo;NixOS: a purely functional Linux distribution,&rdquo; in " (I "Proceedings of the 13th ACM SIGPLAN International Conference on Functional Programming (ICFP)") ", ACM, 2008, pp. 367&ndash;378. doi: 10.1145/1411204.1411255.")
    (Bib 84 "ZIO, &ldquo;ZIO: Type-safe, composable asynchronous and concurrent programming for Scala.&rdquo; [Online]. Available: " (Url "https://zio.dev/"))
    (Bib 85 "Effect, &ldquo;Effect: A TypeScript library for building robust applications.&rdquo; [Online]. Available: " (Url "https://effect.website/"))
    (Bib 86 "G. Canti, &ldquo;fp-ts: Functional programming in TypeScript.&rdquo; [Online]. Available: " (Url "https://github.com/gcanti/fp-ts"))
    (Bib 87 "J. I. Brachthäuser, P. Schuster, and K. Ostermann, &ldquo;Effects as capabilities: effect handlers and lightweight effect polymorphism,&rdquo; " (I "Proc. ACM Program. Lang.") ", vol. 4, no. OOPSLA, 2020, doi: 10.1145/3428194.")
    (Bib 88 "J. I. Brachthäuser, P. Schuster, E. Lee, and A. Boruch-Gruszecki, &ldquo;Effects, capabilities, and boxes: from scope-based reasoning to type-based reasoning and back,&rdquo; " (I "Proc. ACM Program. Lang.") ", vol. 6, no. OOPSLA1, 2022, doi: 10.1145/3527320.")
    (Bib 89 "C. Heunen, R. Kaarsgaard, and M. Karvonen, &ldquo;Reversible Effects as Inverse Arrows,&rdquo; in " (I "Proceedings of the Thirty-Fourth Conference on the Mathematical Foundations of Programming Semantics (MFPS XXXIV)") ", in Electronic Notes in Theoretical Computer Science, vol. 341. 2018, pp. 179&ndash;199. doi: 10.1016/j.entcs.2018.11.009.")
    (Bib 90 "D. Orchard, V.-B. Liepelt, and H. Eades III, &ldquo;Quantitative program reasoning with graded modal types,&rdquo; " (I "Proc. ACM Program. Lang.") ", vol. 3, no. ICFP, 2019, doi: 10.1145/3341714.")
    (Bib 91 "R. Bianchini, F. Dagnino, P. Giannini, E. Zucca, and M. Servetto, &ldquo;Coeffects for sharing and mutation,&rdquo; " (I "Proc. ACM Program. Lang.") ", vol. 6, no. OOPSLA2, Oct. 2022, doi: 10.1145/3563319.")
    (Bib 92 "R. Bianchini, F. Dagnino, P. Giannini, and E. Zucca, &ldquo;A Java-like calculus with heterogeneous coeffects,&rdquo; " (I "Theoretical Computer Science") ", vol. 971, p. 114063, 2023, doi: 10.1016/j.tcs.2023.114063.")
    (Bib 93 "C. Torczon, E. Suárez Acevedo, S. Agrawal, J. Velez-Ginorio, and S. Weirich, &ldquo;Effects and Coeffects in Call-by-Push-Value,&rdquo; " (I "Proc. ACM Program. Lang.") ", vol. 8, no. OOPSLA2, Oct. 2024, doi: 10.1145/3689750.")
    (Bib 94 "R. Hirschfeld, P. Costanza, and O. Nierstrasz, &ldquo;Context-oriented Programming,&rdquo; " (I "Journal of Object Technology") ", vol. 7, no. 3, pp. 125&ndash;151, 2008, doi: 10.5381/jot.2008.7.3.a4.")
    (Bib 95 "P. Costanza and R. Hirschfeld, &ldquo;Language constructs for context-oriented programming: an overview of ContextL,&rdquo; in " (I "Proceedings of the 2005 Symposium on Dynamic Languages (DLS '05)") ", ACM, 2005, pp. 1&ndash;10. doi: 10.1145/1146841.1146842.")
    (Bib 96 "G. Salvaneschi, C. Ghezzi, and M. Pradella, &ldquo;Context-oriented programming: A software engineering perspective,&rdquo; " (I "Journal of Systems and Software") ", vol. 85, no. 8, pp. 1801&ndash;1817, 2012, doi: 10.1016/j.jss.2012.03.024.")
    (Bib 97 "G. Kiczales " (I "et al.") ", &ldquo;Aspect-Oriented Programming,&rdquo; in " (I "ECOOP'97 &mdash; Object-Oriented Programming, 11th European Conference") ", in Lecture Notes in Computer Science, vol. 1241. Springer, 1997, pp. 220&ndash;242. doi: 10.1007/BFb0053381.")
    (Bib 98 "G. Kiczales, E. Hilsdale, J. Hugunin, M. Kersten, J. Palm, and W. G. Griswold, &ldquo;An Overview of AspectJ,&rdquo; in " (I "ECOOP 2001 &mdash; Object-Oriented Programming, 15th European Conference") ", in Lecture Notes in Computer Science, vol. 2072. Springer, 2001, pp. 327&ndash;353. doi: 10.1007/3-540-45337-7_18.")
    (Bib 99 "A. Popovici, T. Gross, and G. Alonso, &ldquo;Dynamic Weaving for Aspect-Oriented Programming,&rdquo; in " (I "Proceedings of the 1st International Conference on Aspect-Oriented Software Development (AOSD 2002)") ", ACM, 2002, pp. 141&ndash;147. doi: 10.1145/508386.508404.")
    (Bib 100 "J. Bonér, &ldquo;What Are the Key Issues for Commercial AOP Use: How Does AspectWerkz Address Them?,&rdquo; in " (I "Proceedings of the 3rd International Conference on Aspect-Oriented Software Development (AOSD 2004)") ", ACM, 2004, pp. 5&ndash;6. doi: 10.1145/976270.976273.")
    (Bib 101 "M. Hicks, J. T. Moore, and S. Nettles, &ldquo;Dynamic Software Updating,&rdquo; in " (I "Proceedings of the ACM SIGPLAN 2001 Conference on Programming Language Design and Implementation") ", in PLDI '01. 2001, pp. 13&ndash;23. doi: 10.1145/378795.378798.")
    (Bib 102 "G. Stoyle, M. Hicks, G. Bierman, P. Sewell, and I. Neamtiu, &ldquo;Mutatis Mutandis: Safe and Predictable Dynamic Software Updating,&rdquo; in " (I "Proceedings of the 32nd ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages") ", in POPL '05. 2005, pp. 183&ndash;194. doi: 10.1145/1040305.1040321.")
    (Bib 103 "C. M. Hayden, K. Saur, E. K. Smith, and M. Hicks, &ldquo;Kitsune: Efficient, General-Purpose Dynamic Software Updating for C,&rdquo; " (I "ACM Trans. Program. Lang. Syst.") ", vol. 36, no. 4, 2014, doi: 10.1145/2629460.")
    (Bib 104 "M. Overeem, M. Spoor, and S. Jansen, &ldquo;The Dark Side of Event Sourcing: Managing Data Conversion,&rdquo; in " (I "IEEE 24th International Conference on Software Analysis, Evolution and Reengineering") ", in SANER '17. 2017, pp. 193&ndash;204. doi: 10.1109/SANER.2017.7884621.")
    (Bib 105 "E. Gamma, R. Helm, R. Johnson, and J. Vlissides, " (I "Design Patterns: Elements of Reusable Object-Oriented Software") ". Boston, MA: Addison-Wesley, 1994.")
    (Bib 106 "D. Leijen, &ldquo;Algebraic Effect Handlers with Resources and Deep Finalization,&rdquo; technical report MSR-TR-2018-10, Apr. 2018. [Online]. Available: " (Url "https://www.microsoft.com/en-us/research/publication/algebraic-effect-handlers-resources-deep-finalization/"))
    (Bib 107 "M. Fowler, &ldquo;Event Sourcing.&rdquo; 2005.")
    (Bib 108 "J. Lee, J. Ahn, and K. Yi, &ldquo;React-tRace: A Semantics for Understanding React Hooks,&rdquo; " (I "Proc. ACM Program. Lang.") ", vol. 9, no. OOPSLA2, pp. 471&ndash;498, 2025, doi: 10.1145/3763067.")
    (Bib 109 "N. Shavit and D. Touitou, &ldquo;Software Transactional Memory,&rdquo; in " (I "Proceedings of the Fourteenth Annual ACM Symposium on Principles of Distributed Computing") ", in PODC '95. 1995, pp. 204&ndash;213. doi: 10.1145/224964.224987.")
    (Bib 110 "T. Harris, S. Marlow, S. Peyton Jones, and M. Herlihy, &ldquo;Composable Memory Transactions,&rdquo; in " (I "Proceedings of the Tenth ACM SIGPLAN Symposium on Principles and Practice of Parallel Programming") ", in PPoPP '05. 2005, pp. 48&ndash;60. doi: 10.1145/1065944.1065952.")
    (Bib 111 "M. Herlihy and J. E. B. Moss, &ldquo;Transactional Memory: Architectural Support for Lock-Free Data Structures,&rdquo; in " (I "Proceedings of the 20th Annual International Symposium on Computer Architecture") ", in ISCA '93. 1993, pp. 289&ndash;300. doi: 10.1145/165123.165164.")
    (Bib 112 "R. Landauer, &ldquo;Irreversibility and Heat Generation in the Computing Process,&rdquo; " (I "IBM Journal of Research and Development") ", vol. 5, no. 3, pp. 183&ndash;191, 1961, doi: 10.1147/rd.53.0183.")
    (Bib 113 "C. H. Bennett, &ldquo;Logical Reversibility of Computation,&rdquo; " (I "IBM Journal of Research and Development") ", vol. 17, no. 6, pp. 525&ndash;532, 1973, doi: 10.1147/rd.176.0525.")
    (Bib 114 "T. Yokoyama and R. Glück, &ldquo;A Reversible Programming Language and its Invertible Self-Interpreter,&rdquo; in " (I "Proceedings of the 2007 ACM SIGPLAN Workshop on Partial Evaluation and Semantics-Based Program Manipulation") ", in PEPM '07. 2007, pp. 144&ndash;153. doi: 10.1145/1244381.1244404.")
    (Bib 115 "V. Danos and J. Krivine, &ldquo;Reversible Communicating Systems,&rdquo; in " (I "CONCUR 2004 &mdash; Concurrency Theory, 15th International Conference") ", in Lecture Notes in Computer Science, vol. 3170. Springer, 2004, pp. 292&ndash;307. doi: 10.1007/978-3-540-28644-8_19.")
    (Bib 116 "I. Phillips and I. Ulidowski, &ldquo;Reversing Algebraic Process Calculi,&rdquo; in " (I "Foundations of Software Science and Computation Structures, 9th International Conference (FOSSACS 2006)") ", in Lecture Notes in Computer Science, vol. 3921. Springer, 2006, pp. 246&ndash;260. doi: 10.1007/11690634_17.")
    (Bib 117 "P. Wadler, &ldquo;Linear Types Can Change the World!,&rdquo; in " (I "Programming Concepts and Methods: Proceedings of the IFIP Working Group 2.2/2.3 Working Conference") ", North-Holland, 1990, pp. 561&ndash;581. [Online]. Available: " (Url "https://homepages.inf.ed.ac.uk/wadler/papers/linear/linear.ps"))
    (Bib 118 "D. Kim and M. C. Rinard, &ldquo;Verification of Semantic Commutativity Conditions and Inverse Operations on Linked Data Structures,&rdquo; in " (I "Proceedings of the 32nd ACM SIGPLAN Conference on Programming Language Design and Implementation") ", 2011, pp. 528&ndash;541. doi: 10.1145/1993498.1993561.")
    (Bib 119 "A. Lenharth, V. S. Adve, and S. T. King, &ldquo;Recovery domains: an organizing principle for recoverable operating systems,&rdquo; in " (I "Proceedings of the 14th International Conference on Architectural Support for Programming Languages and Operating Systems (ASPLOS)") ", ACM, 2009, pp. 49&ndash;60. doi: 10.1145/1508244.1508251.")
    (Bib 120 "C. Walls, " (I "Spring in Action") ", 6th ed. Manning Publications, 2022. [Online]. Available: " (Url "https://www.manning.com/books/spring-in-action-sixth-edition"))
    (Bib 121 "C. Escoffier, R. S. Hall, and P. Lalanda, &ldquo;iPOJO: an Extensible Service-Oriented Component Framework,&rdquo; in " (I "IEEE International Conference on Services Computing") ", 2007, pp. 474&ndash;481. doi: 10.1109/SCC.2007.74.")
    (Bib 122 "H. Cervantes and R. S. Hall, &ldquo;Autonomous Adaptation to Dynamic Availability Using a Service-Oriented Component Model,&rdquo; in " (I "Proceedings of the 26th International Conference on Software Engineering") ", in ICSE '04. 2004, pp. 614&ndash;623. doi: 10.1109/ICSE.2004.1317483.")
    (Bib 123 "C. Elliott and P. Hudak, &ldquo;Functional Reactive Animation,&rdquo; in " (I "Proceedings of the Second ACM SIGPLAN International Conference on Functional Programming") ", in ICFP '97. 1997, pp. 263&ndash;273. doi: 10.1145/258948.258973.")
    (Bib 124 "G. H. Cooper and S. Krishnamurthi, &ldquo;Embedding Dynamic Dataflow in a Call-by-Value Language,&rdquo; in " (I "Programming Languages and Systems (ESOP 2006)") ", in Lecture Notes in Computer Science, vol. 3924. Springer, 2006, pp. 294&ndash;308. doi: 10.1007/11693024_20.")
    (Bib 125 "I. Maier and M. Odersky, &ldquo;Deprecating the Observer Pattern with Scala.React,&rdquo; technical report EPFL-REPORT-176887, 2012. [Online]. Available: " (Url "https://infoscience.epfl.ch/record/176887"))
    (Bib 126 "E. Bainomugisha, A. L. Carreton, T. Van Cutsem, W. De Meuter, and others, &ldquo;A Survey on Reactive Programming,&rdquo; " (I "ACM Comput. Surv.") ", vol. 45, no. 4, 2013, doi: 10.1145/2501654.2501666.")
    (Bib 127 "A. Margara and G. Salvaneschi, &ldquo;On the Semantics of Distributed Reactive Programming: The Cost of Consistency,&rdquo; " (I "IEEE Trans. Software Eng.") ", vol. 44, no. 7, pp. 689&ndash;711, 2018, doi: 10.1109/TSE.2018.2833109.")))
   )))
