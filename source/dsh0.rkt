#lang racket
(provide dsh0.html)
(require SMathML)
(define App (&split 2))
(define (Pid str)
  (Mi str #:attr* '((mathvariant "bold"))))
(define (Rn str)
  (Mi str #:attr* '((mathvariant "normal"))))
(define $let (Pid "let"))
(define $in (Pid "in"))
(define (Let b e)
  (App $let b $in e))
(define (Lam x t)
  (: $lambda x $. t))
(define (∀ x P)
  (: $forall x $. P))
(define (∃ x P)
  (: $exists x $. P))
(define $id (Mi "id"))
(define $End (Mi "End"))
(define (&End Γ)
  (app $End Γ))
(define $pr (Mi "pr"))
(define (&pr i) (_ $pr i))
(define $dom (Mi "dom"))
(define (&dom f)
  (app $dom f))
(define (ext f x v)
  (: f (bra0 (&\|-> x v))))
(define $\\ (Mo "&setminus;"))
(define $p-> (Mo "&rharu;"))
(define $simeq (Mo "&simeq;"))
(define $approx (Mo "&approx;"))
(define $diamond (Mo "&diamond;"))
(define $sim (Mo "&sim;"))
(define $prec (Mo "&prec;"))
(define $:<=> (Mo ":&hArr;"))
(define-infix*
  (&:<=> $:<=>)
  (&sim $sim)
  (&prec $prec)
  (&\\ $\\)
  (&p-> $p->)
  (&simeq $simeq)
  (&approx $approx)
  (&diamond $diamond))
(define-@lized-op*
  (@p-> &p->)
  (@diamond &diamond)
  (@\|-> &\|->))
;effects
(define $eta_Γ (_ $eta Γ))
(define $Maybe (Mi "Maybe"))
(define (&Maybe A) (App $Maybe A))
(define $PEff (Mi "PEff"))
(define (&PEff Γ) (App $PEff Γ))
(define $bind (Mi "bind"))
(define (&bind a k) (appl $bind a k))
;services
(define $St (Mi "S"))
(define $Op (Mi "Op"))
(define $Out (Mi "Out"))
(define $Tok (Mi "Tok"))
(define $run (Mi "run"))
(define (&run a t s) (App $run a t s))
(define $None (Rn "None"))
(define $exec (Mi "exec"))
;observation
(define $LF (Mi "LF"))
(define $LI (Mi "LI"))
(define $runTest (Mi "runTest"))
;programs
(define $Store (Mi "Store"))
(define $setk (Mi "set"))
(define (&setk k s) (appl $setk k s))
(define $lift (Mi "lift"))
(define (&lift k a t) (App (_ $lift k) a t))
(define $Prog (Mi "Prog"))
(define $Done (Mi "Done"))
(define $Fail (Mi "Fail"))
(define $Provide (Mi "Provide"))
(define $Spawn (Mi "Spawn"))
(define $Call (Mi "Call"))
(define (Den P t) (_ (&db0 P) t))
;calculus
(define $Component (Mi "Component"))
(define $body (Mi "body"))
(define $reacts (Mi "reacts"))
(define $State (Mi "State"))
(define $Fiber (Mi "Fiber"))
(define $Binding (Mi "Binding"))
(define $next (Mi "next"))
(define $root (Rn "root"))
(define $Inactive (Mi "Inactive"))
(define $Loading (Mi "Loading"))
(define $Active (Mi "Active"))
(define $Unloading (Mi "Unloading"))
(define $UOp (Mi "UOp"))
(define $UProv (Mi "UProv"))
(define $USpawn (Mi "USpawn"))
(define $acc (Mi "acc"))
(define $visible (Mi "visible"))
(define (&visible k) (app $visible k))
(define $target (Mi "target"))
(define (&target n) (app $target n))
(define $resolves (Mi "resolves"))
(define (&resolves m p) (appl $resolves m p))
(define $held (Mi "held"))
(define (&held n a) (appl $held n a))
(define $installed (Mi "installed"))
(define (&installed n) (app $installed n))
(define $quiet (Mi "quiet"))
(define $settled (Mi "settled"))
(define (Con c . x*) (apply appl c x*))
(define (Inactive z) (app $Inactive z))
(define (Loading P a w) (appl $Loading P a w))
(define (Active a w) (appl $Active a w))
(define (Unloading a w z) (appl $Unloading a w z))
(define (Cons x l) (: x (Mo "::") l))
(define $nil (Mi "[]"))
(define θ_n (_ $theta $n))
(define τ_n (_ $tau $n))
(define c_n (_ $c $n))
(define π_m (_ $pi $m))
(define π_n (_ $pi $n))
(define τ_m (_ $tau $m))
(define θ^_n (_^ $theta $n $prime))
(define acc^_n (_^ $acc $n $prime))
(define (Step γ ℓ γ^)
  (: γ (^^ $--> ℓ) γ^))
(define (Rule str) (Mi str))
(define $O-Insert (Rule "O-Insert"))
(define $O-Dispose (Rule "O-Dispose"))
(define $O-Reset (Rule "O-Reset"))
(define $O-Restart (Rule "O-Restart"))
(define $O-React (Rule "O-React"))
(define $L-Begin (Rule "L-Begin"))
(define $L-Step (Rule "L-Step"))
(define $L-Divert (Rule "L-Divert"))
(define $L-Leave (Rule "L-Leave"))
(define $L-Undo (Rule "L-Undo"))
(define $L-RetireChild (Rule "L-RetireChild"))
(define $L-Unloaded (Rule "L-Unloaded"))
(define $L-Remove (Rule "L-Remove"))
(define (Lab r . x*) (apply App r x*))
(define (RuleLi name pre* . eff*)
  (apply Li (B name) ": 若" (append pre* (list ", 则") eff*)))
(define (Row . x*)
  (apply Tr (map Td x*)))
(define (ARow align* . x*)
  (apply Tr (map (lambda (a x) (Td #:attr* `((style ,(string-append "text-align: " a))) x))
                 align* x*)))
(define (HRow . x*)
  (apply Tr (map Th x*)))
(define (Tab . row*)
  (apply Table
         #:attr* '((align "center")
                   (border "1")
                   (style "border-collapse: collapse;"))
         row*))
(define $ell (Mi "&ell;"))
(define (&exec τ s) (appl $exec τ s))
(define (&runTest w s) (appl $runTest w s))
(define $store (Mi "store"))
(define (&store γ) (app $store γ))
(define $ops (Mi "ops"))
(define (&ops k P) (app (_ $ops k) P))
(define $meet (Mi "meet"))
(define (&meet k a b) (appl (_ $meet k) a b))
(define $RI (Mi "RevertIndep"))
(define $After (Mi "After"))
(define $pend (Mi "pend"))
(define $shadow (^^ $sigma (Mo "&Hat;")))
(define (&settled γ) (app $settled γ))
(define (&quiet γ) (app $quiet γ))
(define (Steps γ γ^) (: γ (^ $--> $*) γ^))
(define $_ (Mi "_"))
(define $comp (Mi "comp"))
(define $step (Mi "step"))
(define $Label (Mi "Label"))
(define $WF (Mi "WF"))
(define $ok (Rn "ok"))
(define $EUser (Rn "EUser"))
(define $EConflict (Rn "EConflict"))
(define $EOp (Rn "EOp"))
(define $EUnresolved (Rn "EUnresolved"))
(define $Register (Mi "Register"))
(define $q (Mi "q"))
(define $gamma_init (_ $gamma (Rn "init")))
(define $Lookup (Mi "Lookup"))
(define $Name (Mi "Name"))
(define $Lb (Mi "Tag"))
(define $Scope (Mi "Scope"))
(define $key (Mi "key"))
(define $enter (Mi "enter"))
(define $ren (Mi "ren"))
(define $compS (^ $comp (Mi "sc")))
(define $rho_c (_ $rho $c))
(define $share (Mi "share"))
(define $chk (Mi "chk"))
(define $ProvideChk (Mi "ProvideChk"))
(define $abar (Mi "&#x0101;"))
(define $Up (Mi "Up"))
(define (&Up n) (app $Up n))
(define (&meetR k a b) (appl (_^ $meet k (Rn "R")) a b))
(define $predict (Mi "predict"))
(define (&predict L c) (appl $predict L c))
(define $present (Mi "present"))
(define $live (Mi "live"))
(define $Cone (Mi "Cone"))
(define (&Cone P) (app $Cone P))
(define $ConeA (_ $Cone (Rn "act")))
(define (&ConeA n) (app $ConeA n))
(define $Rx (Mi "Rx"))
(define $mig (Mi "migrate"))
;appendices
(define appendix-start 7)
(define (format-chapter n)
  (if (>= n appendix-start)
      (string (integer->char (+ (char->integer #\A) (- n appendix-start))))
      (number->string n)))
(define (format-num section index local?)
  (cond ((or (eq? (car section) '*) (not local?))
         (and index (format "~a" index)))
        (else
         (define sec (cdr (reverse section)))
         (format "~a.~a"
                 (string-join (cons (format-chapter (car sec))
                                    (map number->string (cdr sec)))
                              ".")
                 (or index "*")))))
(define (appendix-present %heading attr* letter . html*)
  `(h2 ,(attr*-set attr* 'id (%heading-id %heading))
       ,(format "附录~a " letter) . ,html*))
(define ((appendix-cite letter) %heading)
  `(a ((href ,(string-append "#" (%heading-id %heading))))
      ,(format "附录~a" letter)))
(define (Appendix letter #:id [id #f] . html*)
  `(,(build-%heading #:present appendix-present
                     #:cite (appendix-cite letter)
                     #:level 2 #:id id)
    () ,letter . ,html*))
;lifecycle diagram
;(x, y) is the baseline point, as for a text element
(define (:label x y #:anchor [anchor "middle"] . html*)
  (define width 200)
  (define left
    (case anchor
      (("start") x)
      (("end") (- x width))
      (else (- x (/ width 2)))))
  (define justify
    (case anchor
      (("start") "flex-start")
      (("end") "flex-end")
      (else "center")))
  (ForeignObject
   #:attr* `((x ,(number->string left))
             (y ,(number->string (- y 15)))
             (width ,(number->string width))
             (height "22"))
   (Div #:attr* `((style ,(string-append
                           "display: flex; height: 100%; align-items: center; "
                           "justify-content: " justify "; white-space: nowrap;")))
        (apply Span html*))))
(define (:node x y . html*)
  (G (Rect #:attr* `((x ,(number->string (- x 58)))
                     (y ,(number->string (- y 17)))
                     (width "116")
                     (height "34")
                     (rx "8")
                     (fill "white")
                     (stroke "black")))
     (apply :label x (+ y 5) html*)))
(define (:edge d #:orchestration? [orchestration? #f])
  (Path #:attr* `((d ,d)
                  (fill "none")
                  (stroke "black")
                  (marker-end "url(#lifecycle-arrow)")
                  . ,(if orchestration? '((stroke-dasharray "5 3")) '()))))
(define lifecycle.svg
  (Svg
   #:attr* '((viewBox "0 0 740 345")
             (width "740")
             (font-size "13")
             (style "display: block; margin: auto; max-width: 100%; height: auto;"))
   (Defs (Marker #:attr* '((id "lifecycle-arrow")
                           (viewBox "0 0 10 10")
                           (refX "10")
                           (refY "5")
                           (markerWidth "8")
                           (markerHeight "8")
                           (orient "auto"))
                 (Path #:attr* '((d "M 0 0 L 10 5 L 0 10 z")))))
   (Circle #:attr* '((cx "50") (cy "80") (r "16") (fill "white") (stroke "black")))
   (:label 50 85 $empty)
   (:node 210 80 (Inactive $ok))
   (:node 420 80 $Loading)
   (:node 660 80 $Active)
   (:node 420 260 $Unloading)
   (:node 210 260 (Inactive $xi))
   (:edge "M 64 72 L 152 72" #:orchestration? #t)
   (:label 108 64 $O-Insert)
   (:edge "M 152 90 L 63 90")
   (:label 108 106 $L-Remove)
   (:edge "M 152 250 L 58 95")
   (:label 104 190 $L-Remove #:anchor "end")
   (:edge "M 268 80 L 362 80")
   (:label 315 72 $L-Begin)
   (:edge "M 400 63 C 390 25, 450 25, 440 63")
   (:label 420 22 $L-Step)
   (:edge "M 478 80 L 602 80")
   (:label 540 72 $L-Step " (" $Done ")")
   (:edge "M 640 63 C 630 25, 690 25, 680 63" #:orchestration? #t)
   (:label 660 22 $O-React)
   (:edge "M 410 97 L 410 243")
   (:label 402 160 $L-Divert #:anchor "end")
   (:label 402 178 $L-Step " (失败)" #:anchor "end")
   (:edge "M 430 97 L 430 243" #:orchestration? #t)
   (:label 438 140 $O-Restart #:anchor "start")
   (:edge "M 640 97 L 470 243")
   (:label 512 200 $L-Leave #:anchor "end")
   (:edge "M 665 97 L 478 258" #:orchestration? #t)
   (:label 585 180 $O-Restart #:anchor "start")
   (:edge "M 400 277 C 390 315, 450 315, 440 277")
   (:label 420 332 $L-Undo ", " $L-RetireChild)
   (:edge "M 370 243 L 262 97")
   (:label 300 165 $L-Unloaded #:anchor "end")
   (:edge "M 362 260 L 268 260")
   (:label 315 252 $L-Unloaded)
   (:edge "M 210 243 L 210 97" #:orchestration? #t)
   (:label 202 175 $O-Reset #:anchor "end")))
;premise lattice diagram
(define (:point x y w premise . html*)
  (G (Rect #:attr* `((x ,(number->string (- x (/ w 2))))
                     (y ,(number->string (- y 23)))
                     (width ,(number->string w))
                     (height "46")
                     (rx "8")
                     (fill "white")
                     (stroke "black")))
     (ForeignObject
      #:attr* `((x ,(number->string (- x (/ w 2))))
                (y ,(number->string (- y 23)))
                (width ,(number->string w))
                (height "46"))
      (apply Div
             #:attr* '((style "display: flex; flex-direction: column; height: 100%; justify-content: center; align-items: center; white-space: nowrap;"))
             (B premise)
             (if (null? html*) '() (list (apply Span html*)))))))
(define (:cover x1 y1 x2 y2)
  (Line #:attr* `((x1 ,(number->string x1))
                  (y1 ,(number->string (- y1 23)))
                  (x2 ,(number->string x2))
                  (y2 ,(number->string (+ y2 23)))
                  (stroke "black"))))
(define lattice.svg
  (Svg
   #:attr* '((viewBox "0 0 740 335")
             (width "740")
             (font-size "13")
             (style "display: block; margin: auto; max-width: 100%; height: auto;"))
   (:cover 370 305 190 215)
   (:cover 370 305 560 215)
   (:cover 190 215 190 125)
   (:cover 190 215 560 125)
   (:cover 560 215 560 125)
   (:cover 190 125 370 35)
   (:cover 560 125 370 35)
   (:point 370 305 150 "无前提" "安全: 可达状态都良构")
   (:point 190 215 210 "有秩" "活性; 全部处置后卸得干净")
   (:point 560 215 180 "可撤销, 相遇受控" "恢复: 卸下的fiber不留痕迹")
   (:point 190 125 240 "有秩, 相遇受控, 可合流" "合流: 干净终态与调度次序无关")
   (:point 560 125 220 "有秩, 可撤销, 相遇受控")
   (:point 370 35 300 "有秩, 相遇受控, 可撤销, 可合流")))
(define dsh0.html
  (parameterize ([parameter:format-num format-num])
  (TnTmPrelude
   #:title "deepseek harness笔记0"
   #:css "styles.css"
   (H1. "deepseek harness笔记0")
   (P "本文重新组织论文" (I "A Programming Paradigm for Spatiotemporal Composability")
      " (arXiv:2608.25512v1) 的第3章和第4章, 并以插件运行时Cordis及其在deepseek harness中的使用为背景. "
      "这不是翻译: 定义和定理的形状按本文的需要重新安排, 论文的说法只在对照时提到. "
      "目标是验证插件的生命周期性质, 插件的业务逻辑不在范围之内.")
   (P "出发点是: 插件卸载时, 它对共享状态做过的每件事都必须撤销, "
      "所以每个改动共享状态的操作都要给出它的逆; 逆可以依赖于操作作用前的状态, "
      "比如" (Q "把" $x "设为5") "的逆是" (Q "把" $x "改回原来的值")
      ". 另一方面, 插件通过服务相互依赖, 提供者卸载时依赖者必须先停下.")
   (P "重构遵循以下几条原则.")
   (Ol (Li "论文和Cordis都不是权威. 每个设计点都选合理, 直接, 简单的方案; "
           "Cordis的做法若体现了局部的最佳实践就跟着它.")
       (Li "所有跨组件共享的可变状态都是某个服务的状态, 不设另外的环境部分.")
       (Li "程序是归纳类型, 看不到状态, 只能通过操作的结果决定下一步. "
           "所以组件只碰自己声明过的东西, 这是由构造保证的.")
       (Li "服务状态从一开始就配备等价关系" $simeq
           ", 控制部分 (生命周期, 名字, 绑定的身份) 用严格相等."))
   (P "下图是一个fiber (组件的一个实例) 的生命周期, 规则的精确陈述见" (Ref "sec-rules") ".")
   lifecycle.svg
   (P "实线是生命周期规则, 由演算自己驱动; 虚线是编排规则, 代表外部输入; "
      "空心的" (Q "∅") "表示条目不在fiber表中. " $L-Step "在加载中每次执行一个操作, "
      "程序到达" $Done "时进入Active, 失败时进入Unloading. "
      $L-Unloaded "在没有错误时回到" (Inactive $ok) ", 否则停在" (Inactive $xi)
      ", 由" $O-Reset "决定是否重试. "
      "图中略去" $O-Dispose ": 它只设置" (Q "已请求移除") "标记, 在每个状态都可用, "
      "之后由" $L-Divert ", " $L-Leave "和" $L-Remove "完成移除.")
   (P "本文的结构如下.")
   (Ul (Li "第1章: 服务, 程序, 组件与fiber, 以及四个派生概念; 末尾的" (Ref "sec-notation") "汇总全文的记号.")
       (Li "第2章: 生命周期规则与设计决定.")
       (Li "第3章: 元理论; 每个定理需要的服务假设在它所在的节里引入.")
       (Li "附录A给出单个组件的语义 (论文3.1节的对应物), 附录B说明服务的等价关系应该怎样取, "
           "附录C逐条对照论文, 附录D列出各定理在Rocq形式化中的对应. 正文的定理不依赖附录; "
           "论文中本文的论证用不到的部分不再复述, 只在对照表中列出.")
       (Li "后续笔记: 模型的三项扩展 (可选依赖, 编排者, 交集生命期) 见" (A "笔记1" #:attr* '((href "dsh1.html")))
           ", 键的卫生 (默认私有, 显式导出) 见" (A "笔记2" #:attr* '((href "dsh2.html")))
           ", 错误处理 (失败按视图记录, 接纳队列, 外部读取与资源) 见" (A "笔记3" #:attr* '((href "dsh3.html")))
           ", 共享服务上的贡献键, 受限的操作库与分层见" (A "笔记4" #:attr* '((href "dsh4.html")))
           "; 演算与运行时实现, 可逆计算等相邻框架的对照见"
           (A "笔记5" #:attr* '((href "dsh5.html"))) ". 本文是对核心演算的完整描述, 核心本身的结果都收在这里."))
   (P "主要结果是四条保证, 各有自己的最小前提. 其中的术语在正文中定义.")
   (Ul (Li (B "安全") ": 无条件成立. 良构性被每条规则保持, 提供者比依赖者活得久 (" (Ref "thm-safety") ").")
       (Li (B "活性") ": 组件表有秩, 并且秩有上界时 (有限的组件表总是如此), 不会卡住, 也没有无限的生命周期执行 (" (Ref "thm-liveness") ").")
       (Li (B "恢复") ": 服务可撤销且组件相遇受控时, 卸载一个fiber的结果, "
           "等于同一次执行中略去它的全部操作所得的结果 (" (Ref "thm-sum-recovery") ").")
       (Li (B "合流") ": 服务可合流, 组件表有秩且相遇受控时, 不同调度到达的干净终态在重命名意义下一致 ("
           (Ref "thm-sum-confluence") ")."))
   (P "活性与恢复互不需要对方的前提; 合流也要求有秩, 只是不要秩的上界, 比活性的前提还弱一点, 但它不需要恢复的可撤销. 所以这些前提排不成一条链, "
      "而是构成一个格 (" (Ref "sec-summary") "中的图). 无毛刺, 波及范围, 局部保证, 可替换性与事件投递不在四层之内, "
      "它们与四层一起收进" (Ref "thm-unified") ", 每个条款只带它需要的前提, 其中有些不要前提.")

   (H2. "服务, 程序与状态" #:id "sec-model")
   (H3. "服务" #:id "sec-service")
   (P "所有跨组件共享的可变状态都放在服务里. 服务是一个记录, 包含状态类型, 等价关系和操作.")
   ((Definition)
    "一个服务" Σ "由以下部分组成: 状态类型" $St ", 其上的等价关系" $simeq
    ", 操作类型" $Op " (参数已经放进操作里), 结果类型" $Out ", 以及"
    (MB (&: $run (&-> $Op $Tok $St (&Maybe (@c* $St (&End $St) $Out)))) ".")
    "其中" (&:= (&End $St) (&-> $St $St)) ", " (&Maybe $A) "是" $A
    "加上表示失败的" $None ", " (&= $Tok $NN) "是运行时交给这次操作的新鲜令牌, "
    "用于事件钩子这类生成出来的身份 (JavaScript中由对象身份充当).")
   (P "全系统只有一个服务" Σ ", 不是每个键一个; 需要多种服务时先取它们的和, "
      "这样避开了依赖类型的映射. 操作作用在状态上, 给出新状态, 这一步的逆, 以及结果. "
      "结果是程序获得信息的唯一途径, 也是观察者区分状态的依据, 见"
      (Ref "sec-observe") ".")
   ((Definition #:id "def-pointwise")
    "设" (&: (&cm $f $f^) (&-> $St $St)) ". 我们称" $f "与" $f^ (B "逐点相关") ", 如果对每个" (∈ $x $St) "有"
    (&simeq (app $f $x) (app $f^ $x)) "; 称" $f (B "尊重") $simeq ", 如果" (&simeq $x $y) "时"
    (&simeq (app $f $x) (app $f $y)) ".")
   ((Definition #:id "def-wb")
    "我们称操作" $a "在令牌" $t "下" (B "良好") ", 如果"
    (Ol (Li (B "带见证") ": 若" (&= (&run $a $t $s) (tu0 $s^ $g $o)) ", 则"
            (&simeq (app $g $s^) $s) ";")
        (Li (B "尊重") ": 若" (&simeq $s_1 $s_2) ", 则" (&run $a $t $s_1) "与"
            (&run $a $t $s_2) "都是" $None ", 或分别是" (tu0 (_prime $s $1) $g_1 $o)
            "和" (tu0 (_prime $s $2) $g_2 $o) ", 其中"
            (&simeq (_prime $s $1) (_prime $s $2))
            ", 且" $g_1 "与" $g_2 "逐点相关 (" (Ref "def-pointwise") ");")
        (Li (B "逆尊重") ": 若" (&= (&run $a $t $s) (tu0 $s^ $g $o))
            ", 则" $g "尊重" $simeq ".")))
   ((Example #:id "ex-registry")
    "按名字索引的注册表 (如" (Code "ctx.tools") "): 状态是名字到可选值的映射, 逐点比较. "
    (appl $Register $x $v) "在" $x "已被占用时失败, 逆是删去" $x "; "
    (app $Lookup $x) "读出" $x "处的值, 逆是恒等. 每个操作都良好. "
    "名字不同的操作互不干扰; 同名的两次登记中后一次失败, 所以它们谁先谁后是看得出来的.")
   ((Example #:id "ex-bus")
    "有序事件总线 (如" (Code "ctx.on") "): 状态是钩子的列表, 每个钩子是令牌和回调的对. "
    "以令牌" $t "注册回调" $f ": 若表中已有令牌为" $t "的钩子, 注册失败; 否则在表尾加入" (tu0 $t $f) ", 逆是删去令牌为" $t
    "的钩子. 分发按顺序返回回调的列表, 逆是恒等. 两次注册不可交换, 因为分发看得到顺序 ("
    (Ref "sec-observe") "说明不论取哪个等价关系都是如此). "
    "令牌用在逆上: Cordis的旧做法按回调注销, 即删去第一个回调为" $f "的钩子; 若" $f
    "已经注册过一次, 撤销第二次注册删掉的是第一次的钩子, 所以它不是精确的逆. "
    "去掉分发并忽略顺序, 就得到监听器注册: 状态是回调的列表, 按多重集比较, "
    "注册的逆是删去第一个" $f ". 在多重集的意义下删去哪一个" $f "都一样, 所以这里不需要令牌. "
    "带令牌的总线不满足合流假设, 原因不只是分发看得到顺序, 见" (Ref "def-confhyps") "之后的说明.")

   (H3. "程序" #:id "sec-programs")
   (P "组件的行为是: 每一段执行一个操作, 再根据结果选择后续. "
      "我们把它直接做成一个归纳类型. 程序在存储上的语义见" (Ref "sec-effects")
      ", 正文只用到它的语法.")
   ((Definition)
    "设" $K "是键的集合. 对键集" (&sube (&cm $d $p) $K) ", 程序" (∈ $P (_ $Prog (&cm $d $p)))
    "由以下文法生成:"
    (MB (&::= $P (&\| $Done $Fail (Con $Call $k $a $kappa)
                      (Con $Provide $k $s $P) (Con $Spawn $c $P))) ",")
    "其中" (Con $Call $k $a $kappa) "要求" (∈ $k (&union $d $p)) ", "
    (Con $Provide $k $s $P) "要求" (∈ $k $p) ", 延续"
    (&: $kappa (&-> $Out (_ $Prog (&cm $d $p)))) "和子程序都在"
    (_ $Prog (&cm $d $p)) "中. " (Con $Call $k $a $kappa)
    "在键" $k "的服务状态上执行" $a ", 把结果交给" $kappa "; "
    (Con $Provide $k $s $P) "以初始状态" $s "提供键" $k "; "
    (Con $Spawn $c $P) "注册子组件" $c ".")
   (P "这就是一个free monad, " $kappa "是延续. 键的限制写在构造子里, "
      "所以程序只能操作它声明的依赖和它可能提供的键, 这由构造保证, 不需要另外检查; "
      "即便" $kappa "无穷分叉, 也不必遍历它的路径. 程序是良基的 (每条路径都有限, "
      "但路径长度未必有界), 看不到状态, "
      "能得到的信息只有操作的结果. 名字和提供编号由规则层分配, 程序不接触.")

   (H3. "组件, fiber与状态" #:id "sec-state")
   (P "演算的粒度是: 每个服务操作是一个原子步, 步与步之间都可以放弃, 任何一步都可能失败. "
      "组件的一个实例称为fiber, 这个词沿用Cordis (取自React), 与fibration无关.")
   ((Definition #:id "def-component")
    "一个" (B "组件") "是四元组"
    (MB (tupa0 (&sube $d $K) (&sube $p $K) (∈ $body (_ $Prog (&cm $d $p))) $reacts) ",")
    "分别是依赖, 可能提供的键, 启动程序, 以及事件处理器 (组件标识的列表), 其中"
    $d "和" $p "是" $K "的有限子集. "
    (B "组件表") "是映射" (&: $comp (&-> $C $Component)) ", 其中" $C "是组件标识的集合. 对"
    (∈ $c $C) ", 把" (app $comp $c) "的四个分量记作"
    (&cm (app $d $c) (app $p $c) (app $body $c) (app $reacts $c)) ".")
   (P "组件表不属于状态. 除非另外说明, 以下总设组件表" $comp "固定. "
      $body "的类型已经保证它只操作" (&union $d $p) "中的键, 只提供" $p "中的键. "
      "与Cordis不同, 提供的键是静态声明的. 这使得不同fiber的" $p
      "两两不相交可以在插入时检查. 若组件表有限, 并且每个程序中出现的" $Spawn
      "可以有效地列举 (例如程序只有有限条路径), 依赖与spawn关系 (" (Ref "def-prec")
      ") 是否无环也可以静态判定; 进展和合流都需要无环.")
   ((Definition #:id "def-state")
    "演算的" (B "状态") "是三元组" (&= $gamma (tupa0 $next $F $B)) ", 其中"
    (Ul (Li (∈ $next $NN) "是新鲜名字, 提供编号和令牌共用的计数器;")
        (Li (&: $F (&p-> $NN $Fiber)) "是" (B "fiber表") ", 把fiber的名字映到fiber;")
        (Li (&: $B (&p-> $K $Binding)) "是当前的" (B "服务绑定") "."))
    "其中的各部分由下面的文法给出:"
    (MB (eqn*
         ($Fiber $::= (tupa0 (∈ $c $C) (∈ $pi (&+ $NN (setE $root))) (∈ $tau $BB) $theta))
         ($Binding $::= (tupa0 (∈ $iota $NN) (∈ $q $NN) (∈ $s $St)))
         ($theta $::= (&\| (Inactive $zeta) (Loading $P $acc $omega)
                           (Active $acc $omega) (Unloading $acc $omega $zeta)))
         ($zeta $::= (&\| $ok $EUser $EOp $EUnresolved $EConflict))
         ($u $::= (&\| (appl $UOp $k $iota $t $g) (appl $UProv $k $iota) (appl $USpawn $m)))))
    "各部分的含义如下."
    (Ul (Li "fiber " (tupa0 $c $pi $tau $theta) ": " $c "是它的组件, " $pi "是父fiber的名字 (根fiber为"
            $root "), " $tau "是" (Q "已请求移除") "标记, " $theta "是" (B "生命周期状态") ".")
        (Li "绑定 " (tupa0 $iota $q $s) ": " $iota "是这次提供的" (B "提供编号") ", " $q
            "是提供者的名字, " $s "是服务状态.")
        (Li "错误 " $zeta ": " (&= $zeta $ok) "表示没有错误, 以下" $xi
            "总表示" $ok "以外的错误. 它们依次在程序执行" $Fail ", 操作失败, 解析失败, 键冲突时产生; "
            "具体的错误值不影响本文的结论.")
        (Li (B "累加器") " " $acc ": 撤销项的列表, 表头是最近的一项.")
        (Li (B "撤销项") " " $u ": " (appl $UOp $k $iota $t $g) "记下在键" $k "上, 提供编号为" $iota
            "的绑定上以令牌" $t "做过的操作, " $g "是它给出的逆; "
            (appl $UProv $k $iota) "记下这个fiber建立的, 键" $k "上编号为" $iota "的绑定; "
            (appl $USpawn $m) "记下这个fiber插入的子fiber " $m ".")
        (Li (B "视图") " " (&: $omega (&p-> $K $NN)) ": 定义域恰为该fiber的组件的依赖, "
            "记录每个依赖解析到的提供编号."))
    (B "初始状态") "是" (&:= $gamma_init (tupa0 $0 $empty $empty)) ".")
   ((Definition #:id "def-fiber-notation")
    "设" (&= $gamma (tupa0 $next $F $B)) "是状态, " (∈ $n (&dom $F)) ". 记"
    (MB (&= (app $F $n) (tupa0 c_n (_ $pi $n) τ_n θ_n)) ",")
    "我们称"
    (Ul (Li $n (B "失败") ", 如果" (&= θ_n (Inactive $xi)) ";")
        (Li $n (B "已安装") ", 记作" (&installed $n) ", 如果" (&!= θ_n (Inactive $_))
            ", 即" $n "处于Loading, Active或Unloading."))
    $n "已安装时, " θ_n "中恰有一个累加器和一个视图 (见上面" $theta "的文法), 把它们分别记作"
    (_ $acc $n) "和" (_ $omega $n) ". "
    "这些记号都相对于状态" $gamma ". 以下谈到状态" $gamma "时, 总把它的分量记作"
    $next ", " $F ", " $B ", 不再每次写出. 涉及其他状态时, 记号随状态一起加装饰: 对"
    (&= $gamma^ (tupa0 (^ $next $prime) $F^ $B^)) ", 相应的记号记作"
    (_^ $c $n $prime) ", " θ^_n ", " acc^_n
    ", " (_^ $omega $n $prime) "等; 对" (&= $gamma_i (tupa0 (_ $next $i) (_ $F $i) (_ $B $i)))
    "同理.")
   (P "几点说明.")
   (Ul (Li "部分函数 (如" $F ", " $B ", " $omega ") 不要求定义域有限. 不过良构状态 ("
           (Ref "def-wf") ") 中它们总是有限的: 由" (Q "新鲜") ", " (&dom $F) "中的名字都小于" $next
           "; 由" (Q "绑定有提供者") ", " (&dom $B) "中的键都属于" (&dom $F)
           "中某个fiber的组件可能提供的键, 而每个" (app $p $c) "都有限; 视图的定义域是有限集"
           (app $d $c) ".")
       (Li "四个生命周期状态代替Cordis的七个: " (Code "PENDING") "就是" (Inactive $ok) ", "
           (Code "FAILED") "就是" (Inactive $xi) ", " (Code "DISPOSED") "就是条目不存在, "
           (Code "LOADING") ", " (Code "ACTIVE") ", " (Code "UNLOADING") "与同名状态对应. 第七个值"
           (Code "UPDATING") "是Cordis新近加入的, 表示原地应用配置更新; 本文的组件表固定, "
           "也没有配置, 所以它没有对应物; 最接近的是" $O-Restart ", 即卸载后重新加载.")
       (Li "累加器是" (Ref "sec-effects") "中复合给出的逆, "
           "只是拆成撤销项的列表, 以便逐项撤销. "
           $UOp "项记下操作用的令牌, 这是恢复精确性的证明所需要的.")
       (Li "每次" $Provide "步建立绑定时取一个新的提供编号, 以它作为这次提供 (provision) 的身份. "
           "提供者撤销提供再重新提供时编号改变, "
           "依赖它的fiber会重新加载, 绝不会拿着过期的绑定继续运行.")
       (Li "绑定中的服务状态被提供者和所有依赖者共同操作, 是共享且可变的."))

   (P "插入新的fiber之前, 要检查它可能提供的键与现有的fiber不相交. 由于" $p
      "是静态声明的, 这一检查不必运行任何程序.")
   ((Definition #:id "def-conflict")
    "我们称组件" $c "在状态" $gamma "中" (B "不冲突") ", 如果对每个" (∈ $n (&dom $F)) "有"
    (&= (&cap (app $p $c) (app $p c_n)) $empty) ".")
   (P "这里的" $n "取遍fiber表中的所有fiber, 包括Inactive的: 一个fiber只要还在表中, "
      "即使没有运行, 也占着它可能提供的键.")

   (H3. "派生概念" #:id "sec-derived")
   (P "生命周期规则要反复回答四个问题: 一个键现在能不能被依赖? 一个fiber现在应该处于什么样子? "
      "一次提供现在有谁在用? 提供者现在能不能开始撤销? 本节依次把它们定义成状态的函数. "
      "在演算中它们不另外存储, 都由状态" $gamma "决定 (记号见" (Ref "def-fiber-notation")
      "); 涉及其他状态时按同样的约定加装饰.")
   (P "先看第一个问题. 一个键有绑定, 不等于可以被依赖: 提供者可能还没有加载完, "
      "也可能已经开始卸载. 我们只让Active的提供者的服务被新的解析看到.")
   ((Definition #:id "def-visible")
    "对键" $k ", 定义"
    (MB (&:= (&visible $k)
             (Choice0 ($iota ", 若" (&= (app $B $k) (tupa0 $iota $q $_)) "且"
                             (&= (_ $theta $q) (Active $_ $_)))
                      ($bottom ", 否则")))))
   (P (&visible $k) "是此刻对新的解析可见的提供编号. 所以提供者一进入Unloading, "
      "它的服务就对新的解析不可见; 不过绑定本身还在, 要等提供者撤销相应的" $UProv
      "项时才删除, 已经解析到它的fiber手里的视图也不变.")
   (P "第二个问题. 一个fiber应该运行, 当且仅当它没有被请求移除, 并且它的每个依赖都可见; "
      "这时它应有的视图, 就是把每个依赖映到当前可见的编号.")
   ((Definition #:id "def-target")
    "对" (∈ $n (&dom $F)) ", 定义"
    (MB (&:= (&target $n)
             (Choice0 ($bottom ", 若" τ_n "或" (∃ (∈ $k (app $d c_n)) (&= (&visible $k) $bottom)))
                      ((&\|-> (∈ $k (app $d c_n)) (&visible $k)) ", 否则")))))
   (P (&target $n) "是" $n "此刻应有的视图, 为" $bottom "表示" $n "此刻不该运行. 注意" $bottom
      "与空映射不同: 组件没有依赖时, 它的fiber只要未被请求移除, " $target
      "就是空映射, 随时可以加载.")
   (P $target "是整个演算的驱动力. 第2章的生命周期规则比较fiber的视图与它的" $target
      ", 以" $target "为前提的生命周期规则只有下面四条:")
   (Tab (HRow "fiber的状态" "条件" "可用的规则")
        (Row (Inactive $ok) (&!= (&target $n) $bottom) (Span $L-Begin ", 以" (&target $n) "为视图开始加载"))
        (Row (Loading $P $acc $omega) (&!= (&target $n) $omega) (Span $L-Divert ", 放弃加载"))
        (Row (Loading $Done $acc $omega) (&= (&target $n) $omega) (Span $L-Step ", 进入Active"))
        (Row (Active $acc $omega) (&!= (&target $n) $omega) (Span $L-Leave ", 开始卸载")))
   (P "其余的步不看" $target ": 加载中除收尾外的各步照样可走, 这是在途迭代的落地; "
      "卸载一旦开始就走完, 即使" $target "中途恢复, 也要先回到" (Inactive $ok)
      "再重新加载; 失败的fiber即使" $target "不为" $bottom "也不重新加载, 要等" $O-Reset
      ". 所以fiber追赶" $target "的方式是: 偏离时放弃加载或离开, 卸载完毕后再按新的"
      $target "重新开始.")
   (P "规则以" $target "的变化为前提, 所以演算不需要单独的通知机制. 比较用的是严格相等: "
      "视图记录的是提供编号, 提供者撤销提供再重新提供时编号改变, 依赖者的" $target
      "就不再等于它的视图.")
   (P "第三个问题. 提供由编号标识, 所以要知道一次提供现在有谁在用, 只需看哪些fiber的视图里有这个编号.")
   ((Definition #:id "def-resolves")
    "对名字" $m "和编号" $iota ", 定义"
    (MB (&:<=> (&resolves $m $iota)
               (&conj (&installed $m) (∃ $k (&= (app (_ $omega $m) $k) $iota)))) "."))
   (P "只看已安装的fiber, 因为Inactive的fiber没有视图. 只比较编号而不比较键就够了, "
      "因为编号都取自" $next ", 互不相同.")
   (P "第四个问题. 提供者只要还有某个提供被别人用着, 就不能开始撤销.")
   ((Definition #:id "def-held")
    "对名字" $n "和撤销项的列表" $acc ", 定义"
    (MB (&:<=> (&held $n $acc)
               (∃ (∈ (appl $UProv $k $iota) $acc) (∃ (&!= $m $n) (&resolves $m $iota)))) "."))
   (P (&held $n $acc) "说" $acc "中尚未撤回的某个提供仍被别的已安装fiber解析. "
      (&neg (&held $n (_ $acc $n))) "将是卸载的守卫 (" (Ref "sec-rules") "): 只要" $n
      "还有提供被别人用着, " $n "就一项都不撤, 也不请子fiber退出. "
      "提供者进入Unloading之后, 它的依赖者的" $target "变为" $bottom
      ", 加载中的不能完成加载; 它们对这个绑定剩下的动作, 只有在途迭代的落地 (见" $L-Step
      ") 和卸载时" $L-Undo "施加的逆. 由这个守卫, 这些动作发生时绑定和提供者的其他效应都还在.")
   (P "最后用一个例子把四个概念串起来. 设fiber " $q "提供键" $k ", 编号为" $iota
      ", 自己没有依赖; fiber " $m "的组件只依赖" $k ", 不提供任何键; 两者都处于Active, "
      (&= (_ $omega $m) (setE (&\|-> $k $iota))) ". 对" $q "执行" $O-Restart "之后, 各量的变化如下.")
   (let ((Row (lambda x* (apply ARow '("left" "center" "center" "center" "left") x*))))
     (Tab (HRow "时刻" (&visible $k) (&target $m) (&held $q (_ $acc $q)) "接下来")
          (Row "开始时" $iota (setE (&\|-> $k $iota)) "成立" "")
          (Row (Span $q "进入Unloading") $bottom $bottom "成立"
               (Span $m "可走" $L-Leave "; " $q "被守卫挡住"))
          (Row (Span $m "卸载完毕, 处于" (Inactive $ok)) $bottom $bottom "不成立"
               (Span $q "撤销全部效应并删除绑定, 然后重新加载"))
          (Row (Span $q "重新提供" $k ", 取得新编号" $iota^ ", 进入Active") $iota^ (setE (&\|-> $k $iota^)) "不成立"
               (Span $m "以新的视图走" $L-Begin))))
   (P "编号从" $iota "变为" $iota^ ", 保证" $m "不会拿着旧的绑定继续运行.")

   (H3. "记号一览" #:id "sec-notation")
   (P "下表汇总全文反复用到的记号, 最后两组在后文才定义, 列在这里供查阅. 精确的定义见" (Q "出处") "一列.")
   (let ((GRow (lambda (x) (Tr (Td #:attr* '((colspan "3")) (B x))))))
     (Tab (HRow "记号" "含义" "出处")
          (GRow "服务")
          (Row (Span Σ ", " $St ", " $simeq ", " $Op ", " $Out) "服务, 它的状态类型, 等价关系, 操作类型, 结果类型" (Ref "sec-service"))
          (Row (&= (&run $a $t $s) (tu0 $s^ $g $o)) (Span "以令牌" (∈ $t $Tok) "在状态" $s "上运行操作" $a ", 得到新状态, 逆和结果; 失败时为" $None) (Ref "sec-service"))
          (GRow "程序与组件")
          (Row (Span $Done ", " $Fail ", " (Con $Call $k $a $kappa) ", " (Con $Provide $k $s $P) ", " (Con $Spawn $c $P))
               (Span "程序的五种形式, " $k "是键, " $kappa "是延续") (Ref "sec-programs"))
          (Row (Span (&: $comp (&-> $C $Component)) ", " $c) "组件表, 组件标识" (Ref "def-component"))
          (Row (Span (app $d $c) ", " (app $p $c) ", " (app $body $c) ", " (app $reacts $c)) "依赖, 可能提供的键, 启动程序, 事件处理器" (Ref "def-component"))
          (GRow "状态")
          (Row (Span (&= $gamma (tupa0 $next $F $B)) ", " $gamma_init) "状态: 计数器, fiber表, 服务绑定; 初始状态" (Ref "def-state"))
          (Row (tupa0 $c $pi $tau $theta) (Span "fiber: 组件, 父fiber (根fiber为" $root "), 已请求移除标记, 生命周期状态") (Ref "def-state"))
          (Row (tupa0 $iota $q $s) "绑定: 提供编号, 提供者的名字, 服务状态" (Ref "def-state"))
          (Row (Span (Inactive $zeta) ", " (Loading $P $acc $omega) ", " (Active $acc $omega) ", " (Unloading $acc $omega $zeta)) "四个生命周期状态" (Ref "def-state"))
          (Row (Span $zeta ", " $xi) (Span "错误; " (&= $zeta $ok) "表示没有错误, " $xi "总表示" $ok "以外的错误") (Ref "def-state"))
          (Row $acc "累加器: 撤销项的列表, 表头是最近的一项" (Ref "def-state"))
          (Row (Span (appl $UOp $k $iota $t $g) ", " (appl $UProv $k $iota) ", " (appl $USpawn $m)) "三种撤销项: 做过的操作及其逆, 建立的绑定, 插入的子fiber" (Ref "def-state"))
          (Row $omega "视图: 把每个依赖映到它解析到的提供编号" (Ref "def-state"))
          (GRow "fiber的记号")
          (Row (Span c_n ", " (_ $pi $n) ", " τ_n ", " θ_n) (Span (app $F $n) "的四个分量") (Ref "def-fiber-notation"))
          (Row (Span (_ $acc $n) ", " (_ $omega $n)) (Span $n "已安装时, " θ_n "中的累加器和视图") (Ref "def-fiber-notation"))
          (Row (&installed $n) (Span $n "处于Loading, Active或Unloading; " $n "失败指" (&= θ_n (Inactive $xi))) (Ref "def-fiber-notation"))
          (Row (Span (_^ $c $n $prime) ", " θ^_n ", " acc^_n ", " (_ $F $i) ", " $B^)
               (Span "撇号表示相对另一状态" $gamma^ ", 下标" $i "表示相对" $gamma_i ", 不加装饰时相对" $gamma) (Ref "def-fiber-notation"))
          (GRow "派生概念")
          (Row (&visible $k) (Span "此刻对新的解析可见的提供编号; 提供者不处于Active时为" $bottom) (Ref "def-visible"))
          (Row (&target $n) (Span $n "此刻应有的视图; " $bottom "表示" $n "不该运行") (Ref "def-target"))
          (Row (&resolves $m $iota) (Span "已安装的" $m "的视图中有编号" $iota) (Ref "def-resolves"))
          (Row (&held $n $acc) (Span $acc "中某个提供仍被别的已安装fiber解析; 它的否定是卸载的守卫") (Ref "def-held"))
          (GRow "规则与执行")
          (Row (Span (Step $gamma $ell $gamma^) ", " (Steps $gamma $gamma^)) "一步, 一次执行" (Span (Ref "def-step") ", " (Ref "def-reach")))
          (Row (Span (&quiet $gamma) ", " (&settled $gamma)) "静止 (没有生命周期规则可用), 稳定 (每个fiber都处在应处的样子)" (Span (Ref "def-reach") ", " (Ref "def-settled")))
          (GRow "元理论")
          (Row (Span (&prec $c $c^) ", " $r) (Span $c "必须先于" $c^ " (依赖或spawn), 秩") (Span (Ref "def-prec") ", " (Ref "def-rank")))
          (Row (Span (&store $gamma) ", " $shadow) "存储, 影子存储 (略去一个fiber全部操作的存储)" (Span (Ref "def-store") ", " (Ref "def-shadow")))
          (Row (&meet $k $a $b) (Span $a "和" $b "在键" $k "上可能相遇") (Ref "def-meet"))
          (Row $G "服务规格与组件义务对接处的操作关系" (Span (Ref "def-spec") ", " (Ref "def-obligation")))))

   (H2. "规则" #:id "sec-rules")
   ((Definition #:id "def-step")
    (B "标签") "分两类:"
    (Ul (Li (B "编排标签") ": " (Lab $O-Insert $c) ", " (Lab $O-Dispose $n) ", " (Lab $O-Reset $n) ", "
            (Lab $O-Restart $n) ", " (Lab $O-React $n $i) ", 代表外部输入 (插入, 移除, 重置, 重启, 事件反应);")
        (Li (B "生命周期标签") ": 对名字" $n ", " (app $L $n) "是以下八个标签的集合: "
            (Lab $L-Begin $n) ", " (Lab $L-Divert $n) ", " (Lab $L-Step $n) ", "
            (Lab $L-Leave $n) ", " (Lab $L-Undo $n) ", " (Lab $L-RetireChild $n) ", "
            (Lab $L-Unloaded $n) ", " (Lab $L-Remove $n) "."))
    "记" $State "为状态的集合, " $Label "为标签的集合. 下面的规则定义一个函数"
    (MB (&: $step (&-> (@c* $State $Label) (&Maybe $State))) ",")
    "每条规则给出一个标签的后继; 规则的前提不满足时" (&= (appl $step $gamma $ell) $None)
    ". 若" (&= (appl $step $gamma $ell) $gamma^) ", 记作" (Step $gamma $ell $gamma^)
    "; 称" $ell "在" $gamma (B "可用") ", 如果" (&!= (appl $step $gamma $ell) $None)
    ". 编排标签的规则 (名字以O开头) 称为" (B "编排规则") ", 生命周期标签的规则 (名字以L开头) 称为"
    (B "生命周期规则") "; 按生命周期规则走的一步称为" (B "生命周期步") ".")
   ((Definition #:id "def-reach")
    "一次" (B "执行") "是一串步"
    (: (Step $gamma_0 (_ $ell $1) $gamma_1) (^^ $--> (_ $ell $2)) $..c
       (^^ $--> (_ $ell $j)) (_ $gamma $j))
    ", 记作" (Steps $gamma_0 (_ $gamma $j)) ". 我们称" $gamma (B "可达") ", 如果存在执行"
    (Steps $gamma_init $gamma) ". 称" $gamma (B "静止") ", 记作" (&quiet $gamma) ", 如果没有生命周期标签在"
    $gamma "可用:"
    (MB (&:<=> (&quiet $gamma)
               (∀ $n (∀ (∈ $ell (app $L $n)) (&= (appl $step $gamma $ell) $None)))) "."))
   (P "选择哪个标签是调度的事, 不在演算之内. "
      "凡是从" $next "取名字, 编号或令牌的规则, 都随后把" $next "加一. "
      "规则中" (&<- $x $v) "表示把状态的这一部分改为" $v ", 其余部分不变; "
      (&:= $x $e) "则只是给" $e "起名字" $x ", 比如" (&:= $m $next) "表示新fiber的名字取" $next
      "的当前值. 全文中" $:= "都表示定义, " $<- "只用于规则和影子存储 ("
      (Ref "def-shadow") ") 对状态的更新. "
      "生命周期规则由演算自己驱动, 目的是让每个fiber追上它的" $target ".")
   (H3. "编排规则")
   (Ul (RuleLi (Lab $O-Insert $c)
               (list "组件" $c "不冲突 (" (Ref "def-conflict") ")")
               "以" (&:= $m $next) "为名插入" (tupa0 $c $root $false (Inactive $ok))
               ", " $next "加一.")
       (RuleLi (Lab $O-Dispose $n) (list (∈ $n (&dom $F)))
               (&<- τ_n $true) ".")
       (RuleLi (Lab $O-Reset $n) (list (&= θ_n (Inactive $xi)))
               (&<- θ_n (Inactive $ok)) ".")
       (RuleLi (Lab $O-Restart $n)
               (list θ_n "为" (Loading $_ $acc $omega) "或" (Active $acc $omega)
                  ", 且" (&neg τ_n))
               (&<- θ_n (Unloading $acc $omega $ok)) ".")
       (RuleLi (Lab $O-React $n $i)
               (list (&= θ_n (Active $acc $omega)) ", " (&neg τ_n) ", "
                  (app $reacts c_n) "的第" $i "项为" $c ", 且" $c "不冲突")
               "插入子fiber " (tupa0 $c $n $false (Inactive $ok)) ", 名为"
               (&:= $m $next) ", 并令" (&<- θ_n (Active (Cons (appl $USpawn $m) $acc) $omega)) "."))
   (P $O-Reset "对应Cordis在失败后用" (Code "update") "重试; "
      $O-Restart "对应" (Code "restart") ", 卸载后由" $L-Begin "重新加载; "
      $O-React "把一次事件反应建模为子fiber, 反应的操作就是子fiber的操作, "
      "构成一个运行期效应, 单独撤销就是对子fiber执行" $O-Dispose ".")
   (H3. "加载")
   (P $target "偏离视图后, " $L-Divert "与除收尾外的" $L-Step
      "同时可用, 由调度选择: 前者立即放弃, 后者让在途迭代" (Q "落地")
      ": 已经开始的一步不因" $target "改变而作废, 它给出的逆照样进入累加器. 这与Cordis的对应见" (Ref "sec-design") ".")
   (Ul (RuleLi (Lab $L-Begin $n)
               (list (&= θ_n (Inactive $ok)) "且" (&!= (&target $n) $bottom)
                     ", 记" (&:= $omega (&target $n)))
               (&<- θ_n (Loading (app $body c_n) $nil $omega)) ".")
       (RuleLi (Lab $L-Divert $n)
               (list (&= θ_n (Loading $P $acc $omega)) "且" (&!= (&target $n) $omega))
               (&<- θ_n (Unloading $acc $omega $ok)) ".")
       (RuleLi (Lab $L-Step $n)
               (list (&= θ_n (Loading $P $acc $omega)))
               "按" $P "分情况:"
               (Ul (Li $Done ": 若" (&= (&target $n) $omega) ", 则" (&<- θ_n (Active $acc $omega))
                       "; 否则" $L-Step "不可用;")
                   (Li $Fail ": " (&<- θ_n (Unloading $acc $omega $EUser)) ";")
                   (Li (Con $Call $k $a $kappa) ": 依次"
                       (Ul (Li (B "解析") $k ": 若" (∈ $k (app $d c_n)) ", 取"
                               (&:= $iota (app $omega $k))
                               "; 否则要求" (&= (app $B $k) (tupa0 $iota $n $_))
                               " (即" $k "由" $n "自己提供), 取这个" $iota ". 解析失败, 或"
                               (app $B $k) "不是编号为" $iota "的绑定时, 进入Unloading并带错误" $EUnresolved ";")
                           (Li (B "运行") ": 设" (&= (app $B $k) (tupa0 $iota $q $s)) ", 取令牌"
                               (&:= $t $next) ", 运行" (&run $a $t $s)
                               ". 运行失败时进入Unloading并带错误" $EOp ";")
                           (Li (B "写回") ": 运行得到" (tu0 $s^ $g $o) "时, 令"
                               (&<- (app $B $k) (tupa0 $iota $q $s^)) ", 并令"
                               (&<- θ_n (Loading (app $kappa $o)
                                                 (Cons (appl $UOp $k $iota $t $g) $acc) $omega))
                               ";")))
                   (Li (Con $Provide $k $s $P^) ": 要求" (∈ $k (app $p c_n))
                       "且" (app $B $k) "未定义; 以" (&:= $iota $next) "为编号令"
                       (&<- (app $B $k) (tupa0 $iota $n $s)) ", "
                       (&<- θ_n (Loading $P^ (Cons (appl $UProv $k $iota) $acc) $omega))
                       ". 要求不满足时进入Unloading并带错误" $EConflict ";")
                   (Li (Con $Spawn $c $P^) ": 要求" $c
                       "不冲突; 插入子fiber " (tupa0 $c $n $false (Inactive $ok))
                       ", 名为" (&:= $m $next) ", 并令"
                       (&<- θ_n (Loading $P^ (Cons (appl $USpawn $m) $acc) $omega))
                       ". 冲突时进入Unloading并带错误" $EConflict "."))))
   (P "因此Loading的fiber不会卡住: " $L-Step "除收尾外总是可用的, 收尾时若"
      (&!= (&target $n) $omega) ", 则" $L-Divert "可用.")
   (P "对良构状态, 解析得到的编号总对应一个现存的绑定 (" (Ref "thm-outlive")
      "; 自己提供的键由解析的定义即得), 所以" $Call "情形中" (Q (app $B $k) "不是编号为" $iota "的绑定")
      "不会发生. 键" $k "同时在" (app $d c_n) "和" (app $p c_n) "中时以依赖为准, 查视图; "
      "有秩的组件表中不会出现这种情形 (见" (Ref "def-rank") "之后的说明).")
   (H3. "卸载")
   (Ul (RuleLi (Lab $L-Leave $n)
               (list (&= θ_n (Active $acc $omega)) "且" (&!= (&target $n) $omega))
               (&<- θ_n (Unloading $acc $omega $ok)) ".")
       (RuleLi (Lab $L-Undo $n)
               (list (&= θ_n (Unloading (Cons $u $acc) $omega $zeta)) ", "
                     (&neg (&held $n (Cons $u $acc))) ", 且满足下面按" $u "分情况给出的前提")
               (&<- θ_n (Unloading $acc $omega $zeta)) ", 并且:"
               (Ul (Li (appl $UOp $k $iota $t $g) ": 若" (&= (app $B $k) (tupa0 $iota $q $s)) ", 则令"
                       (&<- (app $B $k) (tupa0 $iota $q (app $g $s))) "; 否则" $B "不变;")
                   (Li (appl $UProv $k $iota) ": 删除" (app $B $k)
                       " (由守卫, 这时没有" (&!= $m $n) "满足" (&resolves $m $iota) ");")
                   (Li (appl $USpawn $m) ": 要求" (&!in $m (&dom $F))
                       ", 即子fiber已被移除.")))
       (RuleLi (Lab $L-RetireChild $n)
               (list (&= θ_n (Unloading (Cons (appl $USpawn $m) $acc) $_ $_)) ", "
                  (&neg (&held $n (Cons (appl $USpawn $m) $acc))) ", "
                  (∈ $m (&dom $F)) "且" (&neg τ_m))
               (&<- τ_m $true) ".")
       (RuleLi (Lab $L-Unloaded $n) (list (&= θ_n (Unloading $nil $omega $zeta)))
               (&<- θ_n (Inactive $zeta)) ".")
       (RuleLi (Lab $L-Remove $n)
               (list τ_n ", " (&= θ_n (Inactive $_)) ", 且没有" $m "满足" (&= π_m $n))
               "删除" (app $F $n) "."))
   (P (&neg (&held $n $acc)) "是卸载的" (B "守卫") ", 它作用于整个卸载, 而不只是"
      $UProv "这一项: 只要" $n "尚未撤回的某个提供仍被别的已安装fiber解析, " $n
      "就既不撤销任何一项, 也不请子fiber退出. 所以依赖者卸载时, 提供者的全部效应 "
      "(不只是提供本身, 还有提供之后登记的操作和spawn的子fiber) 都还在. "
      "这与Cordis一致: 卸载先等全部提供的依赖者退出, 再启动任何disposer. "
      "于是父fiber按后进先出 (LIFO) 撤销到" (appl $USpawn $m) "时, 先请求子fiber退出, "
      "然后等它卸载并被移除, 再继续撤销更早的项; 在spawn之后登记的效应此时已经撤销完毕. "
      "等依赖者离开和等子fiber被移除, 是演算中仅有的两处等待.")
   (H3. "设计决定" #:id "sec-design")
   (P "主要的设计决定如下, 与论文的差别见" (Ref "sec-compare") ".")
   (Ul (Li (B "移除") ": 只有一个外部请求" $O-Dispose ", 条目在"
           (Q "已请求移除, 已Inactive, 没有子fiber") "时由" $L-Remove
           "自动删除. 外部不必等待卸载完成再发第二个请求, 条目也不会在子fiber还在时被删掉.")
       (Li (B "卸载逐项进行") ": 累加器逐项撤销, 这样" $USpawn "才能等待子fiber.")
       (Li (B "守卫作用于整个卸载") ": 只在" $UProv "这一项上设守卫也能保证提供本身比依赖者活得久, "
           "但提供者会在依赖者离开之前先撤掉提供之后登记的效应, 依赖者卸载时看到的是被拆了一部分的服务. "
           "Cordis先等全部依赖者再启动disposer, 本文照此处理.")
       (Li (B "LIFO串行") ": Cordis用" (Code "Promise.all") "并发执行disposer. "
           "后登记的效应往往依赖先登记的, LIFO不需要任何额外假设就是对的.")
       (Li (B "放弃与落地") ": 每个服务操作是原子步. " $target "偏离视图后, 步与步之间都可以"
           $L-Divert ", 也可以先让剩下的迭代落地, 只有收尾的" $Done "要求" $target
           "等于视图. 论文的" $L-Divert "有放弃在途迭代和让它落地两支, 本文两支都保留, 落地由"
           $L-Step "承担. Cordis正是这样: 异步迭代器正在" (Code "await") "的那一步返回后, 它的逆照样收下, "
           "下一步之前才检查是否放弃; 同步迭代器则一口气跑完. 何时放弃由调度决定, 所以规则允许落地任意多步 "
           "(论文的异步宿主只落地一次迭代), Cordis的异步和同步迭代器都在其中. "
           "收尾时" $target "已经偏离就直接卸载, 不进入Active, 这也与Cordis在加载结束时的做法一致.")
       (Li (B "操作的原子性") ": 上一条的对应以操作的逻辑原子性为前提. "
           "演算中一个操作是一步, 而真实Cordis的启动函数可以在操作中途"
           (Code "await") ": 比如操作先写" $x ", 等待之后再写" $y ", 其他组件就能在中间看到只改了一半的状态, "
           "这不是演算的任何一次执行. 要让异步实现符合演算, 实现方须满足下面几条, 演算本身不检查它们:"
           (Ul (Li "操作和它给出的逆各自的行为可以解释为单个原子步, 例如对共享状态的修改集中在一个同步片段中;")
               (Li "操作失败时不留下未登记的修改;")
               (Li "在途操作提交后, 运行时先登记它的逆, 再完成卸载.")))
       (Li (B "失败之后") ": 失败的fiber停在" (Inactive $xi) ", 由外部用" $O-Reset "决定是否重试.")
       (Li (B "运行期效应") ": 不把累加器改成树, 而是用" $O-React
           "把反应编码为子fiber. 子fiber本身就是一棵子效应树.")
       (Li (B "隔离与可用性检查") ": 不需要新规则. 键是服务名加作用域标记, "
           "隔离就是对组件表做键重命名, 见" (Ref "sec-meta-derived") "; "
           "在提供时求值的检查是程序自己就能做的判断."))

   (H2. "元理论" #:id "sec-meta")
   (P "这一章陈述演算的性质, 各节如下.")
   (Ul (Li "保持性与顺序 (" (Ref "sec-preservation") ", " (Ref "sec-ordering") "): 良构性被每条规则保持, 依赖顺序被遵守, 不出现毛刺.")
       (Li "恢复精确性 (" (Ref "sec-recovery") "): 卸载精确地撤销效应.")
       (Li "进展与终止 (" (Ref "sec-progress") "): 系统不会卡住, 并且会终止.")
       (Li "合流 (" (Ref "sec-confluence") ", " (Ref "sec-react") "): 终态与执行顺序无关.")
       (Li "派生形式 (" (Ref "sec-meta-derived") "): 隔离与提供时的可用性检查不需要新规则, 前面的定理直接适用.")
       (Li "波及范围 (" (Ref "sec-reach") "): 一次输入影响多远, 失败的fiber影响多远.")
       (Li "局部保证 (" (Ref "sec-local") "): 只对一个组件集合提出要求的合流, 活性与恢复, 以及增量检查.")
       (Li "可替换性与迁移 (" (Ref "sec-subst") "): 换掉插件的实现或状态的表示, 其余插件察觉不到.")
       (Li "事件投递 (" (Ref "sec-events") "): 在场的订阅者各收到恰好一次.")
       (Li "汇总 (" (Ref "sec-summary") "): 把以上结果按假设分层, 前提构成一个格."))
   (H3. "保持性" #:id "sec-preservation")
   ((Definition #:id "def-wf")
    "我们称状态" $gamma (B "良构") ", 记作" (app $WF $gamma) ", 如果以下各条成立:"
    (Ol (Li (B "新鲜") ": " (&dom $F) "中的名字, " $B "中的提供编号, 以及各累加器的"
            $USpawn "中的名字都小于" $next ";")
        (Li (B "子fiber有父") ": 若" (∈ $m (&dom $F)) "且" (&!= π_m $root) ", 则" (∈ π_m (&dom $F))
            ", " (&installed π_m) ", 并且" (appl $USpawn $m) "在" (_ $acc π_m) "中;")
        (Li (B "提供不相交") ": 对" (∈ (&!= $m $n) (&dom $F)) ", "
            (&= (&cap (app $p (_ $c $m)) (app $p c_n)) $empty) ";")
        (Li (B "解析有绑定") ": 若" (&installed $m) "且" (&= (app (_ $omega $m) $k) $iota) ", 则"
            (&= (app $B $k) (tupa0 $iota $q $_)) ", 其中" (&!= $q $m) ";")
        (Li (B "视图完整") ": 若" (&installed $m) ", 则" (&= (&dom (_ $omega $m)) (app $d (_ $c $m))) ";")
        (Li (B "绑定有提供者") ": 若" (&= (app $B $k) (tupa0 $iota $q $_)) ", 则" (∈ $q (&dom $F)) ", "
            (&installed $q) ", " (∈ $k (app $p (_ $c $q)))
            ", 并且" (appl $UProv $k $iota) "在" (_ $acc $q) "中;")
        (Li (B "提供项有绑定") ": 若" (appl $UProv $k $iota) "在" (_ $acc $n) "中, 则"
            (&= (app $B $k) (tupa0 $iota $n $_)) ";")
        (Li (B "提供项唯一") ": 一个累加器中, 每个键至多出现在一个" $UProv "项中.")))
   ((Theorem #:id "thm-preservation")
    (app $WF $gamma_init) "成立; 若" (app $WF $gamma) "且" (Step $gamma $ell $gamma^) ", 则"
    (app $WF $gamma^) ". 所以每个可达状态都良构.")
   ((proof)
    "对规则逐条检查. 有意思的情形如下."
    (Ul (Li $O-Insert ", " $O-React "和" $Spawn "步都要求新组件不冲突, 所以" (Q "提供不相交") "保持.")
        (Li $Provide "步要求" (∈ $k (app $p c_n)) "且" (app $B $k)
            "未定义, 并同时在累加器里压入" $UProv ", 所以" (Q "绑定有提供者") ", " (Q "提供项有绑定") "和" (Q "提供项唯一") "保持.")
        (Li "撤销" $UProv "时守卫保证没有其他已安装fiber解析到这个编号, 所以删除绑定不破坏" (Q "解析有绑定") ".")
        (Li $L-Remove "要求没有子fiber, 所以" (Q "子fiber有父") "保持.")
        (Li $L-Begin "取的视图就是" $target ", 它的定义域恰为" (app $d c_n)
            ", 并且只解析到Active的提供者, 所以" (Q "解析有绑定") "和" (Q "视图完整") "保持.")))
   ((Corollary #:id "cor-wf")
    "设" (app $WF $gamma) ". 有子fiber或绑定的fiber一定已安装; 一个fiber卸载完毕 (处于Inactive) 时, "
    "它的子fiber和它提供的绑定都已经不存在了.")
   (H3. "顺序" #:id "sec-ordering")
   ((Theorem #:id "thm-outlive")
    (B "提供者比依赖者活得久") ": 设" (app $WF $gamma) ". 若" (&installed $m) "且"
    (&= (app (_ $omega $m) $k) $iota) ", 则有" (&!= $q $m) "使" (&= (app $B $k) (tupa0 $iota $q $_))
    "且" (&installed $q) ".")
   ((proof)
    "由" (Ref "def-wf") "中的" (Q "解析有绑定") ", " (&= (app $B $k) (tupa0 $iota $q $_)) ", 其中" (&!= $q $m)
    "; 由" (Q "绑定有提供者") ", " (&installed $q) ".")
   ((Theorem #:id "thm-ordering")
    "设" $gamma "是状态, " (∈ $n (&dom $F)) "."
    (Ol (Li "若" (Lab $L-Begin $n) "在" $gamma "可用, 记" (&:= $omega (&target $n))
            ", 则" (&!= $omega $bottom)
            ", 并且对" (&dom $omega) "中的每个" $k ", " (&= (app $B $k) (tupa0 (app $omega $k) $q $_))
            ", 其中" (&= (_ $theta $q) (Active $_ $_)) ". 走这一步到达" $gamma^ "之后"
            (&= θ^_n (Loading (app $body c_n) $nil $omega))
            ". 即" $n "的全部依赖都由Active的提供者绑定, " $n "针对恰好这些提供开始加载.")
        (Li "设" (&= θ_n (Unloading $acc $omega $zeta)) ", " (appl $UProv $k $iota) "在" $acc
            "中, 且有已安装的" (&!= $m $n) "满足" (&resolves $m $iota) ". 则" (Lab $L-Undo $n) "和"
            (Lab $L-RetireChild $n) "在" $gamma "都不可用. 即只要依赖者还在, 提供者就不撤销任何效应: "
            "提供者的全部效应比依赖者活得久. 特别地, 设"
            (&= θ_n (Unloading (Cons (appl $UProv $k $iota) $acc) $omega $zeta)) ", 则"
            (Lab $L-Undo $n) "可用, 当且仅当" (&neg (&held $n (Cons (appl $UProv $k $iota) $acc))) ".")
        (Li "设" (&= θ_n (Unloading (Cons (appl $USpawn $m) $acc) $omega $zeta)) ". 则"
            (Lab $L-Undo $n) "在" $gamma "可用, 当且仅当" (&neg (&held $n (Cons (appl $USpawn $m) $acc)))
            "且" (&!in $m (&dom $F)) ".")
        (Li (Lab $L-Step $n) "在" $gamma "可用, 当且仅当" (&= θ_n (Loading $P $acc $omega))
            ", 并且" $P "为" $Done "时" (&= (&target $n) $omega) ". 每一步都按视图" $omega
            "执行, 不论" $target "此后变成什么; 只有收尾要求视图仍等于" $target ".")
        (Li (Lab $L-Divert $n) "或" (Lab $L-Leave $n) "在" $gamma "可用, 当且仅当" $n
            "处于Loading或Active, 且" (&!= (&target $n) (_ $omega $n))
            ". 即fiber只在" $target "偏离视图时放弃加载或离开; 由第4条, 这时它不能收尾, 剩下的迭代仍可落地.")))
   ((proof)
    "第1条: " $L-Begin "的前提是" (&= (&target $n) $omega) ", 而由" $target "和" $visible
    "的定义 (" (Ref "def-target") ", " (Ref "def-visible")
    "), " $omega "的值都是Active的提供者的编号. 第2条: 守卫是" $L-Undo "和" $L-RetireChild
    "共同的前提, 而" (&held $n $acc) "由" (appl $UProv $k $iota) "和" $m "成立; " (appl $UProv $k $iota)
    "情形除守卫外没有别的前提. 第3条: 除守卫外, " (&!in $m (&dom $F)) "是" (appl $USpawn $m) "情形的唯一前提. 第4, 5条: 它们就是"
    $L-Step ", " $L-Divert "和" $L-Leave "的前提.")
   ((Theorem #:id "thm-moves")
    (B "值只被声明或提供该键的fiber改变") ": 设" $gamma "可达, " (Step $gamma $ell $gamma^) ", "
    (&= (app $B $k) (tupa0 $iota $q $s)) ", " (&= (app $B^ $k) (tupa0 $iota $q^ $s^)) ". 若"
    (&!= (tupa0 $iota $q^ $s^) (tupa0 $iota $q $s)) ", 则" $ell "是某个fiber " $n "的"
    (Lab $L-Step $n) "或" (Lab $L-Undo $n) ", 并且" (∈ $k (&union (app $d c_n) (app $p c_n))) ".")
   ((proof)
    "编号为" $iota "的绑定只由" $Provide "步建立, 只由撤销" (appl $UProv $k $iota)
    "删除, 所以相邻两步之间编号不变而内容改变的, 只有执行一个操作的" $L-Step
    "和撤销一项" (appl $UOp $k $iota $t $g) "的" $L-Undo ". 前者: " $body
    "的类型保证操作的键在" (&union (app $d c_n) (app $p c_n)) "中 (" (Ref "sec-programs")
    "). 后者: 累加器中的" $UOp "项只由" $L-Step "压入, 压入时它的键就是这次操作的键, "
    "其余规则只弹出累加器的项或不改动它, 新fiber的累加器为空; 所以对执行归纳, "
    "每个" (appl $UOp $k $_ $_ $_) "都在一个满足" (∈ $k (&union (app $d c_n) (app $p c_n)))
    "的fiber " $n "的累加器中.")
   (P "顺序定理不断言依赖者读到的值不变: 服务状态按设计是共享且可变的, "
      "固定的是提供的身份. 能改变它的只有声明或提供该键的fiber (" (Ref "thm-moves") ").")
   (P "下面几条说的是提供的身份在整个系统中是一致的. 先把" (Ref "thm-outlive") "沿依赖链推上去.")
   ((Definition #:id "def-upstream")
    "设" $gamma "是状态, " (∈ $n (&dom $F)) ". " $n "的" (B "上游") " " (&Up $n)
    "是满足下面两条的最小的键与编号的对的集合:"
    (Ol (Li "若" (&installed $n) "且" (&= (app (_ $omega $n) $k) $iota) ", 则"
            (∈ (tu0 $k $iota) (&Up $n)) ";")
        (Li "若" (&installed $n) ", " (&= (app (_ $omega $n) $k^) (^ $iota $prime)) ", "
            (&= (app $B $k^) (tupa0 (^ $iota $prime) $q $_)) ", 并且" (∈ (tu0 $k $iota) (&Up $q))
            ", 则" (∈ (tu0 $k $iota) (&Up $n)) "."))
    "即" $n "自己解析到的提供, 它的提供者解析到的提供, 依此类推.")
   ((Theorem #:id "thm-glitch")
    (B "[无毛刺]: ") "设" (app $WF $gamma) "."
    (Ol (Li "若" (∈ (tu0 $k $iota) (&Up $n)) ", 则" (&= (app $B $k) (tupa0 $iota $q $_))
            ", 其中" (&installed $q) ". 即上游中的每次提供都是这个键当前的绑定.")
        (Li "若" (∈ (tu0 $k $iota) (&Up $n)) "且" (∈ (tu0 $k (^ $iota $prime)) (&Up $m)) ", 则"
            (&= $iota (^ $iota $prime)) ". 特别地, 解析了同一个键的两个已安装的fiber, 解析到的是同一个编号.")
        (Li "设" $gamma "稳定 (" (Ref "def-settled") "), " (&= θ_n (Active $_ $_))
            ". 则对" (&Up $n) "中的每个" (tu0 $k $iota) ", " (&= (&visible $k) $iota)
            ", 并且它的提供者" $q "处于Active, " (&= (&target $q) (_ $omega $q)) ".")
        (Li "若" (Lab $L-Step $n) "让" $n "从" (Loading $Done $acc $omega) "进入Active, 则"
            (&= (&target $n) $omega) ", 并且" (&dom $omega) "中每个键" $k "都有"
            (&= (&visible $k) (app $omega $k)) ".")))
   ((proof)
    "第1条: 对" $Up "的定义归纳, 每一层用" (Ref "thm-outlive") ". 第2条: 由第1条, " $iota "和"
    (^ $iota $prime) "都是" (app $B $k) "的编号. 第3条: 对" $Up "的定义归纳. 稳定状态中Active的fiber "
    $m "满足" (&= (&target $m) (_ $omega $m)) ", 所以" (_ $omega $m) "的每个值都是可见的编号, "
    "即提供者处于Active; 提供者本身也稳定, 所以它的目标也等于视图, 归纳可以继续. "
    "第4条: 这正是收尾的前提, 再由" $target "的定义.")
   (P "在FRP的文献中, " (Em "毛刺") "指一次计算同时看到新的" $a "和旧的" $b
      ". 这里版本就是提供编号. 第1, 2条对任意调度, 任意多个在途的输入成立, 包括" $O-React
      ": 没有哪个fiber的上游混用同一个键的两个版本. 它们不说当前性: 目标已经转向时, 整个上游可能都是旧的. "
      "当前性由后两条给出: 稳定时上游就是现在的世界; 一个fiber开始对外服务的那一刻, "
      "它所依据的视图正是它的目标. 这不能写成每个状态上的不变式, 因为目标转向之后在途的步还可以落地 (" (Ref "thm-ordering") "第4条).")
   ((Theorem #:id "thm-noreuse")
    (B "[撤回之后不再使用]: ")
    (Ol (Li "设" (app $WF $gamma_0) ", " (&= (app (_ $B $0) $k) (tupa0 $iota $_ $_)) ", "
            (Step $gamma_0 $ell $gamma) ", 并且" (app $B $k) "无定义或编号不是" $iota
            ". 则从" $gamma "出发的任何执行所到达的状态中, " (app $B $k) "的编号都不是" $iota
            ", 也没有fiber的视图把" $k "解析到" $iota ".")
        (Li "设" (app $WF $gamma) ", " (Step $gamma $ell $gamma^) ". 若" τ_n "且"
            (∈ $n (&dom $F^)) ", 则" $n "在" $gamma^ "中仍带着" (Q "已请求移除") "标记.")))
   ((proof)
    "第1条: 提供编号取自" $next ", 而" $next "只增不减; " $iota "小于" $next
    " (" (Ref "def-wf") "中的" (Q "新鲜") "), 所以此后新建的绑定编号都不是" $iota
    ". 视图里的编号都有绑定 (" (Q "解析有绑定") "), 所以视图里也不会再出现" $iota
    ". 第2条: 没有规则清除这个标记.")
   (P "第1条是提供的" (Q "释放后不使用") ": 撤回的提供就永远死了, 拿着它的旧视图不会复活.")
   ((Theorem #:id "thm-nesting")
    (B "[生命期嵌套]: ") "设" (app $WF $gamma) "."
    (Ol (Li "若" (&installed $m) ", 则" $m "的父fiber (若有) 已安装, 且它的累加器中有" (appl $USpawn $m)
            "; " (_ $omega $m) "中每次提供的提供者都已安装, 且不是" $m ".")
        (Li "若" (&< $m $next) "而" (&!in $m (&dom $F)) ", 则从" $gamma
            "出发的任何执行所到达的状态中, " $m "都不在fiber表中.")
        (Li "所以父fiber撤销" (appl $USpawn $m) "之后, " $m "永远不再出现.")))
   ((proof)
    "第1条是" (Ref "def-wf") "中的" (Q "子fiber有父") "和" (Ref "thm-outlive")
    ". 第2条: 新fiber的名字取自" $next ", 而" $next "只增不减. 第3条: 由" (Ref "thm-ordering")
    "第3条, 撤销" (appl $USpawn $m) "时" (&!in $m (&dom $F)) ", 再由第2条.")
   (P "所以生命期沿父子边嵌套, 也沿依赖边嵌套, 整体是一个有向无环图, 不是树. "
      "第3条就是结构化并发中nursery的LIFO嵌套: 父fiber撤销spawn项下面的项时, 子fiber已经永远消失.")
   (H3. "恢复精确性" #:id "sec-recovery")
   ((Definition #:id "def-revert-indep")
    "我们称" (tu0 $a $t_a) "对" (tu0 $b $t_b) "撤销独立, 记作" (appl $RI $a $t_a $b $t_b)
    ", 如果对" $a "可能给出的每个逆" $g
    (Ol (Li (B "不在乎撤销") ": 对每个" $x ", " (&run $b $t_b $x) "与" (&run $b $t_b (app $g $x))
            "都是" $None "; 或者"
            (&= (&run $b $t_b $x) (tu0 $x_1 $h_1 $o)) ", "
            (&= (&run $b $t_b (app $g $x)) (tu0 $x_2 $h_2 $o))
            ", 其中" (&simeq $x_2 (app $g $x_1)) "且"
            $h_2 "与" $h_1 "逐点相关;")
        (Li (B "逆可交换") ": 对" $b "可能给出的每个逆" $h ", "
            (&compose $g $h) "与" (&compose $h $g) "逐点相关."))
    "前者说" $b "不在乎" $a "的效应是否已被撤销, 后者说两者的逆可以交换.")
   (P "撤销独立正是" (Q "撤销" $a "的效应而让" $b "的效应留着")
      "所需要的条件; 它不要求" $a "和" $b "本身可交换 (先" $a "后" $b "与先" $b "后" $a "结果相同). 下面的引理在单个绑定上说明这一点.")
   ((Lemma #:id "thm-omission")
    "设" $a "在令牌" $t "下带见证 (" (Ref "def-wb") "中的" (Q "带见证") "), 并且"
    (&= (&run $a $t $s_0) (tu0 $s_1 $g $o)) ". 设" $rho
    "是一串步骤, 每一步或者是以令牌" $t_b "运行操作" $b ", 或者是施加一个映射" $h
    ", 并且每一步都与" $g (B "相容") ":"
    (Ul (Li "操作" (tu0 $b $t_b) "尊重" $simeq " (" (Ref "def-wb") "中的" (Q "尊重") "), 并满足"
            (Ref "def-revert-indep") "中关于" $g "的" (Q "不在乎撤销") ";")
        (Li "映射" $h "尊重" $simeq ", 并满足" (Ref "def-revert-indep") "中关于" $g "的" (Q "逆可交换") "."))
    "记" (&exec $rho $s) "为从" $s "出发依次执行" $rho "所到达的状态 (某个操作失败时无定义). 那么"
    (&exec $rho $s_1) "与" (&exec $rho $s_0) "同时有定义或同时无定义, 有定义时"
    (MB (&simeq (app $g (&exec $rho $s_1)) (&exec $rho $s_0)) ",")
    "并且" $rho "中的每个操作在两次执行中得到相同的结果. 换言之, 在终点撤销" $a
    ", 等于" $a "从来没有执行过.")
   ((proof)
    "记从" $s_1 "出发的执行的状态为" $x ", 从" $s_0 "出发的执行的状态为" $y
    ", 对步骤归纳证明" (&simeq (app $g $x) $y) ", 并且两边的操作看到相同的结果."
    (Ul (Li "起点: " (&simeq (app $g $s_1) $s_0) "是" $a "的见证条件.")
        (Li "操作" $b ": 由相容性, " $b "在" $x "和" (app $g $x)
            "上同时失败或同时成功, 后者的后继" $simeq "前者的后继再施" $g
            ", 结果相同; 再由" $b "尊重" $simeq ", 把" (app $g $x) "换成" $y "也一样.")
        (Li "映射" $h ": "
            (&simeq (app $g (app $h $x)) (app $h (app $g $x)) (app $h $y))
            ", 第一步是相容性, 第二步是" $h "尊重" $simeq ".")))
   ((Definition #:id "def-store")
    "设" $gamma "是状态. " $gamma "的" (B "存储")
    "是部分映射" (&: (&store $gamma) (&p-> $K $St)) ": 若" (&= (app $B $k) (tupa0 $_ $_ $s))
    ", 则" (&:= (app (&store $gamma) $k) $s) "; " (app $B $k) "无定义时" (app (&store $gamma) $k)
    "也无定义. 我们称名字" $n "在" $gamma "中有" (B "待撤销操作") ", 如果" (&installed $n)
    "并且" (_ $acc $n) "中有" $UOp "项. 所以" $n "不存在或处于Inactive时, 它没有待撤销操作.")
   ((Definition #:id "def-shadow")
    "设" (Steps $gamma_0 $gamma) "是一次执行, " $n "是一个名字. 沿这次执行对" $n
    "定义" (B "影子存储") " " (&: $shadow (&p-> $K $St)) ": 起点处" (&<- $shadow (&store $gamma_0))
    ", 此后每一步按它对绑定所做的事更新:"
    (Ul (Li "某个fiber " $m "的" $L-Step "在键" $k "上以令牌" $t "成功运行了" $a ": 若"
            (&!= $m $n) ", " (app $shadow $k) "有定义, 并且"
            (&= (&run $a $t (app $shadow $k)) (tu0 $s^ $_ $_))
            ", 则令" (&<- (app $shadow $k) $s^) "; 否则" $shadow "不变;")
        (Li "某个fiber " $m "的" $L-Step "在键" $k "上运行" $a "失败: " $shadow "不变;")
        (Li "某个fiber " $m "撤销" (appl $UOp $k $iota $t $g) ", 且" (app $B $k) "的编号是" $iota ": 若"
            (&= $m $n) ", " $shadow "不变; 否则把" (app $shadow $k) "换成"
            (app $g (app $shadow $k)) ";")
        (Li $Provide "步以初始状态" $s "建立键" $k "的绑定: 令" (&<- (app $shadow $k) $s)
            "; 撤销" (appl $UProv $k $iota) "删除绑定: 令" (app $shadow $k) "无定义. "
            "这两条对所有fiber都照常进行, 包括" $n ";")
        (Li "其余的步不改动" $shadow "."))
    "所以影子跳过的只是" $n "自己的服务操作和它们的撤销, 不是" $n
    "的存在: " $n "的提供照样建立和删除, 其他fiber照样解析到它. 定义中" (Q "实际成功而影子上失败")
    "时影子不变, 只是为了让定义完整; 在" (Ref "thm-recovery") "的假设下这种情形不会出现 (见那里的证明).")
   ((Definition #:id "def-meet")
    "对程序" $P "和键" $k ", 记" (&ops $k $P) "为在" $P "的某条路径上以"
    (Con $Call $k $a $kappa) "的形式出现的" $a "之集. "
    "我们称操作" $a "和" $b "在键" $k "上" (B "可能相遇") ", 记作" (&meet $k $a $b) ", 如果"
    (MB (&:<=> (&meet $k $a $b)
               (∃ (&cm $c $c^)
                  (&conj (∈ $a (&ops $k (app $body $c)))
                         (∈ $b (&ops $k (app $body $c^)))
                         (&= (&cap (app $p $c) (app $p $c^)) $empty)))) ".")
    "这个关系依赖于组件表" $comp ".")
   (P "定义中的最后一条是说: 只有可能提供的键不相交的两个组件, 它们的操作才算可能相遇. "
      "可能提供的键相交的两个组件不会同时安装 (" (Ref "def-wf") "中的" (Q "提供不相交")
      "), 所以提供键的组件同时至多有一个实例, 它的两个操作来自同一个fiber, 按LIFO撤销, 不需要假设; "
      "它也不与提供同一个键的另一个组件相遇. 取" (&= $c $c^) ", 这一条就是" (&= (app $p $c) $empty)
      ": 不提供任何键的组件可以同时有多个实例, 所以它与自己相遇.")
   ((Definition #:id "def-H")
    (B "假设(H)") "是: 可能相遇的操作对在不同令牌下撤销独立,"
    (MB (&=> (&conj (&meet $k $a $b) (&!= $t_a $t_b))
             (appl $RI $a $t_a $b $t_b)) "."))
   ((Definition #:id "def-prov")
    "我们称状态" $gamma "满足" (B "来源不变式") ", 如果"
    (Ol (Li (B "程序来源") ": 每个处于" (Loading $P $_ $_) "的fiber " $m "的剩余程序" $P
            "是" (app $body (_ $c $m)) "的后段, 即从" (app $body (_ $c $m))
            "沿某条路径走若干步得到;")
        (Li (B "逆的来源") ": 每个fiber " $m "的累加器中的每个" (appl $UOp $k $iota $t $g) "都满足"
            (&< (&cm $iota $t) $next) ", 并且存在" (∈ $a (&ops $k (app $body (_ $c $m))))
            "和状态" $s ", 使" (&= (&run $a $t $s) (tu0 $_ $g $_)) ", 即" $g "是" (tu0 $a $t) "给出的逆;")
        (Li (B "令牌互异") ": 不同fiber的" $UOp "项所用的令牌互不相同."))
    "初始状态满足来源不变式. 若" $gamma "良构且满足来源不变式, 则它经一步到达的状态也满足: " $L-Step
    "只把剩余程序换成它的后段; 令牌取自" $next ", 每取一次" $next "加一; " (Q "逆的来源") "中的" (&< $iota $next)
    "用到了良构性 (" (Ref "def-wf") "中的" (Q "新鲜") "). 由" (Ref "thm-preservation") ", 每个可达状态都满足来源不变式.")
   (P "恢复精确性的证明要把一个fiber所有待撤销的逆一起挪过别的操作. 撤销独立只对单个逆给出, 下面的引理把它推广到逆的复合.")
   ((Lemma #:id "thm-revert-list")
    "设" (&: (&cm (_ $g $1) $..c (_ $g $l)) (&-> $St $St)) "都尊重" $simeq ", 记" $f
    "为先施加" (_ $g $1) ", 再施加" (_ $g $2) ", 依此类推, 最后施加" (_ $g $l) "的复合 (" (&= $l $0)
    "时为恒等映射)."
    (Ol (Li "若" (tu0 $b $t_b) "关于每个" (_ $g $i) "满足" (Ref "def-revert-indep") "中的" (Q "不在乎撤销")
            ", 则它关于" $f "也满足.")
        (Li "若映射" $h "与每个" (_ $g $i) "满足" (Ref "def-revert-indep") "中的" (Q "逆可交换")
            ", 即" (&compose (_ $g $i) $h) "与" (&compose $h (_ $g $i)) "逐点相关, 则"
            (&compose $f $h) "与" (&compose $h $f) "也逐点相关.")))
   ((proof)
    "两条都对" $l "归纳, " (&= $l $0) "时显然. 设" (&> $l $0) ", 记" (^ $f $prime) "为" (_ $g $2) ", " $..c ", " (_ $g $l)
    "的复合, 于是" (&= (app $f $x) (app (^ $f $prime) (app (_ $g $1) $x))) ", 并且" (^ $f $prime) "作为尊重" $simeq
    "的映射的复合仍尊重" $simeq ". 第1条: 由" (_ $g $1) ", " $b "在" $x "上和在" (app (_ $g $1) $x)
    "上同时失败, 或分别得到" (tu0 $x_1 $h_1 $o) "和" (tu0 (_prime $x $2) (_prime $h $2) $o) ", 其中"
    (&simeq (_prime $x $2) (app (_ $g $1) $x_1)) ", " (_prime $h $2) "与" $h_1 "逐点相关. 对状态"
    (app (_ $g $1) $x) "用归纳假设, " $b "在" (app (_ $g $1) $x) "上和在" (app $f $x)
    "上同时失败, 或分别得到" (tu0 (_prime $x $2) (_prime $h $2) $o) "和" (tu0 $x_2 $h_2 $o) ", 其中"
    (&simeq $x_2 (app (^ $f $prime) (_prime $x $2))) ", " $h_2 "与" (_prime $h $2) "逐点相关. 由"
    (^ $f $prime) "尊重" $simeq ", " (&simeq $x_2 (app (^ $f $prime) (_prime $x $2)) (app (^ $f $prime) (app (_ $g $1) $x_1)))
    ", 后者就是" (app $f $x_1) "; 逐点相关是等价关系, 所以" $h_2 "与" $h_1 "逐点相关. 第2条: 对每个" $y ", 由" (_ $g $1)
    "的条件和" (^ $f $prime) "尊重" $simeq ", 再对" (app (_ $g $1) $y) "用归纳假设, 得"
    (&simeq (app $f (app $h $y)) (app (^ $f $prime) (app $h (app (_ $g $1) $y))) (app $h (app $f $y))) ".")
   ((Theorem #:id "thm-recovery")
    "设组件程序中出现的服务操作都良好, 且(H)成立 (" (Ref "def-H") "). 设" $gamma_0 "良构 (" (Ref "def-wf")
    ") 并满足来源不变式 (" (Ref "def-prov") "), 名字" $n "在" $gamma_0 "中没有待撤销操作 ("
    (Ref "def-store") "), " (Steps $gamma_0 $gamma) "是一次执行, " $shadow
    "是沿这次执行对" $n "得到的影子存储 (" (Ref "def-shadow") "), 并且" $n "在" $gamma
    "中也没有待撤销操作 (比如卸载完毕). 那么对每个键" $k ", "
    (app (&store $gamma) $k) "与" (app $shadow $k) "同时无定义, 或者"
    (MB (&simeq (app (&store $gamma) $k) (app $shadow $k)) ".")
    "换言之, 卸载" $n "的结果, 就是同一次执行中略去" $n
    "全部操作所得的结果, 不论其他fiber同时做了什么. 结论也逐键成立: 不设" $n "在" $gamma
    "中没有待撤销操作时, 对" $n "在其绑定上没有待撤销操作的每个键" $k ", 上面的结论照样成立.")
   ((proof)
    "对执行中的状态" $gamma^ "和键" $k ", 若" (&= (app $B^ $k) (tupa0 $iota $_ $_)) ", 记"
    (_^ $pend $k $prime) "为" acc^_n "中所有" (appl $UOp $k $iota $_ $g)
    "项的" $g "组成的列表, 最近的在前, 并记" (app (_^ $pend $k $prime) $s)
    "为把它们依次 (最近的先) 作用于" $s "的结果; " $n "未安装时" (_^ $pend $k $prime) "是空列表. "
    "撇号表示它相对于" $gamma^ " (" (Ref "def-fiber-notation") "); 同样, 把执行到达" $gamma^
    "时的影子存储记作" (^ $shadow $prime) ". 沿执行证明" (B "主不变式") ": 对执行中的每个状态"
    $gamma^ "和每个键" $k ", "
    (app $B^ $k) "与" (app (^ $shadow $prime) $k)
    "同时无定义, 或者" (&= (app $B^ $k) (tupa0 $_ $_ $s)) "且"
    (&simeq (app (_^ $pend $k $prime) $s) (app (^ $shadow $prime) $k)) ". "
    "沿执行的每个状态都良构且满足来源不变式 (" (Ref "thm-preservation") ", " (Ref "def-prov")
    "). 来源不变式的作用是在下面的情形中让(H)适用: " $n "的" $UOp "项中的" $g "是"
    (tu0 $a $t_a) "给出的逆, 其中" (∈ $a (&ops $k (app $body c_n))) "; 若另一个fiber " $m
    "以令牌" $t_b "在" $k "上运行" $b ", 则" $b "出现在" $m "的剩余程序中, 由来源不变式中的" (Q "程序来源") ", "
    (∈ $b (&ops $k (app $body (_ $c $m)))) "; 若" $m "撤销它的一项" (appl $UOp $k $_ $t_b $h)
    ", 则由来源不变式中的" (Q "逆的来源") ", " $h "是某个" (∈ $b (&ops $k (app $body (_ $c $m))))
    "给出的逆. 又" (&!= $m $n) ", 由良构性中的" (Q "提供不相交") ", "
    (&= (&cap (app $p c_n) (app $p (_ $c $m))) $empty) ". 所以两种情形都有" (&meet $k $a $b) ", 并且由来源不变式中的" (Q "令牌互异") "和令牌的新鲜性, "
    (&!= $t_a $t_b) ". "
    "取" (&= $gamma^ $gamma_0) ", 这时" $n "没有待撤销操作, 每个" (_^ $pend $k $prime) "都是空列表, 主不变式就是"
    (&= (^ $shadow $prime) (&store $gamma_0))
    ". 下面检查执行中的一步, 其中" (_^ $pend $k $prime) "和" (^ $shadow $prime) "取这一步之前的值. 逐类检查步骤:"
    (Ul (Li $n "自己的操作: 把状态从" $s "改为" $s^ ", 并压入逆" $g
            ". 因为" (&simeq (app $g $s^) $s) ", 先施新压入的逆就回到原来的情形, 而影子不动.")
        (Li $n "撤销一项: 实际状态施加了这个逆, 待撤销的列表少了这一项, 两边的作用抵消.")
        (Li "其他fiber在同一绑定上以令牌" $t_b "执行操作" $b ": 实际状态" $s
            "变为" $b "在" $s "上的后继, 影子"
            (&simeq (app (^ $shadow $prime) $k) (app (_^ $pend $k $prime) $s))
            "也执行" $b ". 需要比较" $b "在" $s "上和在" (app (_^ $pend $k $prime) $s)
            "上的运行. 对" (_^ $pend $k $prime) "中的每个" $g ", 由上面的讨论和(H), 撤销独立中的" (Q "不在乎撤销") "成立; "
            "由" (Ref "thm-revert-list") "第1条, 它对整个复合" (_^ $pend $k $prime) "也成立. 于是"
            $b "在" $s "上和在" (app (_^ $pend $k $prime) $s) "上同时失败或同时成功, 成功时若" $b "在" $s
            "上的后继为" $s^
            ", 则它在" (app (_^ $pend $k $prime) $s) "上的后继" $simeq (app (_^ $pend $k $prime) $s^)
            "; 再由" $b "尊重" $simeq ", 把" (app (_^ $pend $k $prime) $s) "换成影子也一样. "
            "失败时实际的fiber进入Unloading, 绑定不变, 影子也不变 (" (Ref "def-shadow")
            "); 成功时主不变式在新状态上成立.")
        (Li "其他fiber的撤销项" $h ": 两边都施加" $h ". 对" (_^ $pend $k $prime) "中的每个" $g
            ", 由上面的讨论和(H), 撤销独立中的" (Q "逆可交换") "给出"
            (∀ $y (&simeq (app $g (app $h $y)) (app $h (app $g $y))))
            "; 由" (Ref "thm-revert-list") "第2条, 得到"
            (&simeq (app (_^ $pend $k $prime) (app $h $s)) (app $h (app (_^ $pend $k $prime) $s)))
            ", 再由" $h "尊重" $simeq "得到主不变式. 这里和上一种情形用" (Ref "thm-revert-list") "时都要求: " (_^ $pend $k $prime)
            "中的每个逆都尊重" $simeq ", 依据是来源不变式中的" (Q "逆的来源") "和" (Ref "def-wb") "中的" (Q "逆尊重") ".")
        (Li "绑定的创建与删除: 在两边同时发生; " $n
            "仍有待撤销操作的绑定不会被删除, 这由守卫保证."))
    "最后取" (&= $gamma^ $gamma) ", 这时" $n "没有待撤销操作, 每个"
    (_^ $pend $k $prime) "都是空列表, 并且" (&= (^ $shadow $prime) $shadow)
    ", 主不变式说的就是实际存储" $simeq "影子存储.")
   (P "这里比较的是同一次执行, 不是" (Q $n "从未存在") "的另一次执行. 影子中" $n
      "的提供照样存在过, 因它而加载的依赖者和它spawn的子fiber照样运行过, "
      "并且由" (Ref "thm-omission") ", 其他fiber的操作在实际执行和影子中得到相同的结果, "
      "所以它们走的是同一条路径. 若" $n "从未存在, 这些依赖者根本不会加载, 调度也可能完全不同, "
      "本定理对那样的执行不作断言. 依赖者自己的操作并不包括在" $n
      "的操作之中; 在" $n "撤销任何效应之前它们已经卸载, 它们的操作由它们各自的卸载撤销, "
      "对每个依赖者分别应用本定理即可.")
   ((Corollary #:id "cor-runtime")
    "设组件程序中出现的服务操作都良好, 且(H)成立. 运行期效应的撤销也是精确的: 在从可达状态出发的执行中, 从效应出现之前到它的子fiber被移除之后, "
    "每个绑定的状态都" $simeq "略去该效应全部操作所得的状态.")
   ((proof)
    "取" $n "为" $O-React "插入的子fiber, " $gamma_0 "为插入之前的状态 (设它可达), " $gamma
    "为它被移除之后的状态. " $n "在" $gamma_0 "和" $gamma "中都不存在, "
    "所以都没有待撤销操作, 由" (Ref "thm-recovery") "即得.")
   (P "注意这里只要求可能相遇的操作对撤销独立, 不要求操作本身可交换 (" (Ref "def-commute") "); "
      "同一fiber内部的操作按LIFO撤销, 不需要任何假设.")
   (P "细看证明, (H)只在两处用到: " $n "待撤销的逆要挪过别的fiber在同一绑定上的操作, 或者挪过别的fiber在那里的撤销. "
      "有一类可能相遇的操作对在这两处从不出现.")
   ((Definition #:id "def-meetR")
    "我们称" $a "和" $b "在键" $k "上" (B "需要独立") ", 记作" (&meetR $k $a $b) ", 如果存在"
    (∈ (&cm $c $c^) $C) ", 使" (∈ $a (&ops $k (app $body $c))) ", " (∈ $b (&ops $k (app $body $c^))) ", "
    (&= (&cap (app $p $c) (app $p $c^)) $empty) ", 并且并非" (∈ $k (app $d $c)) "且" (∈ $k (app $p $c^))
    ". 它是" (_ $meet $k) "去掉" (Q $a "来自声明" $k "的组件, " $b "来自提供" $k "的组件")
    "的操作对, 不再对称.")
   ((Theorem #:id "thm-recdep")
    (B "[依赖者对提供者不需要独立性]: ") "对从任何可达状态出发, 且" $n "在起点没有待撤销操作的执行, " (Ref "thm-recovery")
    "把(H)换成下面更弱的条件之后照样成立:"
    (MB (&=> (&conj (&meetR $k $a $b) (&!= $t_a $t_b)) (appl $RI $a $t_a $b $t_b)) ".")
    "取" $n "为反应的子fiber, 就是" (Ref "cor-runtime") "的相应形式.")
   ((proof)
    "沿执行再带一条不变式: 处于Loading的fiber的提供, 没有别的fiber解析 "
    "(视图只在" $L-Begin "时取自" $target ", 而" $target "只解析到Active的提供者). 提供者只在加载中操作自己的提供. 设" $n "声明" $k ", 它的逆" $g
    "要挪过的操作" $b "来自另一个fiber " $m ". 若" $m "提供" $k ", 那么" $b "是" $m "在加载中做的, "
    "这时" $n "还不可能解析到" $m "的这次提供, " $n "在这个绑定上也就还没有操作; " $m "撤销" $b
    "时, 由守卫" $held ", " $n "已经不再解析它. 所以这两处都不会遇到这样的操作对.")
   (P "换成服务的话说: 依赖者在提供者的服务上的操作, 不必与提供者自己在上面的操作撤销独立. "
      "以登记表为例, 插件可以用提供者启动时也登记的名字登记. 反方向仍然需要独立性: "
      "影子存储保留依赖者的操作而略去提供者的, 所以提供者的逆要挪过依赖者的操作. "
      "运行期的反应也是普通的fiber, 由同一个论证覆盖.")
   (P "反方向用的(H)也可以减弱, 办法是只在操作确实发生过的状态上要求它.")
   ((Theorem #:id "thm-recafter")
    (B "[只在操作之后要求撤销独立]: ") "设组件程序中出现的服务操作都良好, 逆与状态无关. 对从初始状态出发的执行, "
    (Ref "thm-recovery") "把(H)换成下面的条件之后照样成立: 若" (appl (_ $meet $k) $a $b) "且" (&!= $t_a $t_b) ", 则对"
    (tu0 $a $t_a) "给出的每个逆" $g "和每个" (∈ $x (appl (_ $After (_ $meet $k)) $a $t_a)) " (" (Ref "def-after") "), "
    (tu0 $b $t_b) "在" $x "上和在" (app $g $x) "上的两次运行满足" (Ref "def-revert-indep") "中" (Q "不在乎撤销")
    "的关系, " $b "失败的情形也算在内.")
   ((proof)
    "合流层的不变式说, 每个绑定的状态" $simeq "初始状态上按令牌次序重放尚未撤销的操作 (" (Ref "thm-state")
    "证明的第1步). 撤销一个操作, 就是从这段重放里删去它; 从最近的开始逐个撤销" $n "的操作, 等于把它们全部删去. "
    "(H)用到的两处于是都化成删除. 把" $n "待撤销的逆挪过别的fiber的新操作" $b ", 只需" $b "在" (Q $a "之后")
    "的状态上可挪, 而重放给出的正是这样的状态. 把它挪过别的fiber的撤销, 两种次序都从同一段重放里删去同样的项, "
    "这里不需要撤销的交换, 但删除本身仍要用上面的条件和逆与状态无关. 不变式只用到良构与提供表, 两者每一步都保持, "
    "所以组件表可以无界, 也可以不完整提供.")
   (P "它与" (Ref "thm-recovery") "的关系是: 这里不要求撤销本身的交换, 挪动也只在" $After
      "上要求, 但要求逆与状态无关. (H)蕴含本定理的条件, 所以在逆与状态无关的服务上本定理包含"
      (Ref "thm-recovery") ", 两者只差这一条. 起点也不必是初始状态: 任何可达, 并且" $n
      "没有待撤销项的状态都可以. 条件就是" (Ref "def-confhyps") "中"
      (Q "相关可交换") "里撤销独立的部分, 再补上" $b "失败的情形, 所以恢复与合流对服务的要求在这里合到了一起. "
      "受益的是按值撤回的服务. 冻结部分加贡献多重集的服务 (受限的操作库) 两次放入同一个条目时(H)不成立, "
      "本定理却对一切相遇关系都成立; 监听器注册同理. 两个插件往提供者给出的空袋里放同一个条目, "
      "(H)和" (Ref "thm-recdep") "的条件都不成立, 本定理成立. 它与" (Ref "thm-recdep")
      "还可以合成一条: 只对" (&meetR $k $a $b) "的操作对要求本定理的条件, 挪动与" $b "失败两种情形都是如此. "
      "这要把合流层的不变式换成一条更细的: 同一绑定上, 依赖方的项都排在提供方的项之后.")
   (P "恢复精确性还有一个推论: 动态软件更新要把旧版本的状态迁移到新版本, 而核心演算里没有可迁移的东西.")
   ((Corollary #:id "cor-nomig")
    (B "[卸载之后没有要迁移的状态]: ") "设服务满足合流假设 (" (Ref "def-confhyps")
    ") 中的" (Q "良好") ", " (Q "逆与状态无关") " (这两条只对组件程序中出现的操作要求), 以及" (Q "相关可交换") "里撤销独立的部分. 在从初始状态出发的执行中, 卸载中的提供者撤销" (appl $UProv $k $iota) "时, 这个绑定的状态"
    $simeq "创建它时的初始状态.")
   ((proof)
    "到那时, 这个绑定上的每个操作都已撤销: 依赖者的, 因为守卫" $held "等它们卸载; 提供者自己的, "
    "因为它们在累加器中压在" (appl $UProv $k $iota) "之上, 按LIFO先弹出. 证明要用一条不变式: "
    "fiber的" $UOp "项要么指向它的视图为这个键解析的那次提供 (声明的键), 要么指向同一个累加器中更下方的一次提供 (自己的键).")
   (P "这里用的是合流的服务假设, 不是恢复的, 原因是证明要把绑定的状态写成初始状态上尚未撤销的操作的重放 ("
      (Ref "thm-state") "证明的第1步). 前提不能去掉. 引言中" (Q "把" $x "设为5") "的变量存储违反" (Q "逆与状态无关")
      ": 设提供者以" (&= $x $0) "提供, 两个依赖者先后把" $x "设为1和2, 再按插入的次序卸载, "
      "提供者撤回提供时" (&= $x $1) ". 要做状态迁移的扩展 (卸载时保留一部分持久状态, 升级时把它交给新版本) 可以从这条推论出发: "
      "能活过卸载的东西, 一定在演算所跟踪的效应状态之外. 推论只说服务状态在它自己的等价关系下回到初态; "
      "新版本换了状态空间或等价关系时怎样对应, 不在它的范围内.")
   (H3. "进展与终止" #:id "sec-progress")
   ((Definition #:id "def-prec")
    "设" (∈ (&cm $c $c^) $C) ". 我们称" $c (B "可能spawn") " " $c^ ", 如果" $c^ "出现在" (app $body $c)
    "的某条路径上的某个" (Con $Spawn $c^ $_) "中, 或者是" (app $reacts $c) "的某一项. 称" $c^ "在" $c
    (B "之上") ", 记作" (&prec $c $c^) ", 如果"
    (&!= (&cap (app $p $c) (app $d $c^)) $empty) ", 或者" $c "可能spawn " $c^ ".")
   ((Definition #:id "def-rank")
    "我们称" (&: $r (&-> $C $NN)) "是" (B "秩") ", 如果"
    (MB (&=> (&prec $c $c^) (&< (app $r $c) (app $r $c^))) ";")
    "称组件表" (B "有秩") ", 如果它有一个秩. 对" (∈ $M $NN) ", 若还有" (∀ $c (&< (app $r $c) $M))
    ", 则称" $r "是以" $M "为界的秩. 另外, 对" (∈ $N $NN) ", 我们称组件表" (B "以" $N "为界") ", 如果每个程序的任一路径长度都不超过" $N
    "; 称它" (B "有界") ", 如果它以某个" $N "为界.")
   (P "有秩的组件表中, 没有组件同时依赖和提供同一个键: 若" (∈ $k (&cap (app $d $c) (app $p $c)))
      ", 则" (&prec $c $c) ", 秩要求" (&< (app $r $c) (app $r $c)) ", 不可能. 所以对有秩的组件表, 每个组件" $c "都有"
      (&= (&cap (app $d $c) (app $p $c)) $empty) ", 加载规则中解析" (Q "以依赖为准")
      "的约定只在没有秩的组件表中起作用. 即使不看秩, 这样的组件也加载不成: 它的fiber开始加载时" $k
      "可见, 即已经由别的提供者绑定, 所以它提供" $k "时必然冲突.")
   ((Definition #:id "def-settled")
    "我们称状态" $gamma (B "稳定") ", 记作" (&settled $gamma) ", 如果每个" (∈ $n (&dom $F)) "满足下列之一:"
    (MB (Choice0 ((&conj (&= θ_n (Inactive $xi)) (&neg τ_n)) ", 失败并停下")
                 ((&conj (&= θ_n (Inactive $ok)) (&neg τ_n) (&= (&target $n) $bottom))
                  ", 不该运行")
                 ((&conj (&= θ_n (Active $_ $omega)) (&= (&target $n) $omega))
                  ", 该运行且视图正确")))
    "特别地, 稳定状态中没有Loading或Unloading的fiber.")
   (P "关系" $prec "说的是谁必须先于谁. 若" (&prec $c $c^) ", 则" $c
      "的fiber在前, " $c^ "的fiber在后: 提供者要先成为Active, 依赖者才能开始加载; 子fiber要由父fiber先spawn出来 "
      "(子fiber开始加载时, 父fiber可以仍处于Loading). 撤销时次序相反. "
      "秩就是组件在这个层级中的高度: 提供者和父组件的秩比依赖者和子组件低; 秩以" $M
      "为界时, 所有组件的秩都小于" $M ". 对有限的组件表, 秩存在当且仅当" $prec "没有环: 有环时沿环走一圈秩要严格增加, 不可能; "
      "无环时取" (app $r $c) "为以" $c "结尾的最长" $prec "链的长度, " $M
      "取组件个数即可. 有限的组件表上的秩总有上界. 秩在后文有两个用处. 第一, 可以沿秩归纳: "
      (Q "沿秩归纳") "指对" (app $r $c) "从小到大归纳, 先处理提供者和父组件, 再处理依赖者和子组件. "
      "秩还有上界时, " $prec "没有无限上升链, 于是也可以沿" $prec "归纳. "
      "第二, 终止的证明把度量按秩分层, 低秩的层优先 (" (Ref "thm-termination") "). "
      "规则一章中提到, 若" (&!= (&cap (app $d $c) (app $p $c)) $empty) ", 则" (&prec $c $c)
      ", 所以没有秩.")
   ((Definition #:id "def-inv2")
    "我们称状态" $gamma "满足" (B "编号与spawn不变式") ", 如果"
    (Ol (Li (B "编号唯一") ": 不同绑定的提供编号不同, 即若" (&= (app $B $k) (tupa0 $iota $_ $_)) "且"
            (&= (app $B $k^) (tupa0 $iota $_ $_)) ", 则" (&= $k $k^) ";")
        (Li (B "spawn有据") ": 若" (appl $USpawn $m) "在" (_ $acc $n) "中, 并且" (∈ $m (&dom $F)) ", 则"
            c_n "可能spawn " (_ $c $m) " (" (Ref "def-prec") ")."))
    "初始状态满足它, 并且它被每条规则保持: 提供编号取自" $next "; " $USpawn "项只由"
    $Spawn "步和" $O-React "压入, 压入的子组件正是" c_n "可能spawn的. 所以每个可达状态都满足它.")
   ((Theorem #:id "thm-progress")
    "设" $prec "没有无限上升链" (&prec (_ $c $0) (_ $c $1) $..c)
    ". 对每个可达状态" $gamma " (" (Ref "def-reach") "),"
    (MB (&cm (&=> (&quiet $gamma) (&settled $gamma))
             (&disj (&settled $gamma)
                    (∃ (&cm $n (∈ $ell (app $L $n)) $gamma^) (Step $gamma $ell $gamma^)))) ".")
    "即: 没有生命周期规则可用的可达状态一定是稳定的. 反过来, 不稳定的可达状态总有生命周期规则可走.")
   ((proof)
    "可达状态良构 (" (Ref "thm-preservation") "), 并满足编号与spawn不变式 (" (Ref "def-inv2") "). "
    "设没有生命周期规则可用, 但状态不稳定. 先按生命周期状态检查一个不稳定的fiber " $n ":"
    (Ul (Li (Inactive $_) ": 若" τ_n ", 则" $L-Remove
            "可用 (由" (Ref "cor-wf") ", 未安装的fiber没有子fiber); 否则不稳定意味着"
            (&= θ_n (Inactive $ok)) "且" (&!= (&target $n) $bottom) ", 于是" $L-Begin "可用.")
        (Li "Loading: 剩余程序不是" $Done "时" $L-Step "可用; 是" $Done "时视"
            (&target $n) "是否等于视图, " $L-Step "或" $L-Divert "可用.")
        (Li "Active: 不稳定意味着" (&target $n) "不等于视图, 于是" $L-Leave "可用.")
        (Li "Unloading: 累加器为空时" $L-Unloaded "可用; 否则若守卫不挡 (" (&neg (&held $n (_ $acc $n)))
            "), 表头为" $UOp "或" $UProv "时" $L-Undo "可用, 表头为" (appl $USpawn $m) "且" $m "不存在时"
            $L-Undo "可用, " $m "存在但未被请求移除时" $L-RetireChild "可用."))
    "所以只剩下证明静止状态中没有Unloading的fiber. 沿" $prec
    "作良基归纳 (" $prec "没有无限上升链): 对fiber " $n
    ", 设每个满足" (&prec c_n (_ $c $m)) "的fiber " $m "都不处于Unloading, 证明" $n
    "也不处于Unloading. 若" $n "处于Unloading, 由上面的检查它只可能卡在两处之一:"
    (Ol (Li "守卫挡住: " (_ $acc $n) "中有" (appl $UProv $k $iota) ", 还有已安装的" (&!= $m $n) "解析到" $iota
            ". 由" $resolves "的定义, 有" $k^ "使" (&= (app (_ $omega $m) $k^) $iota)
            "; 由" (Ref "def-wf") "中的" (Q "解析有绑定") "和" (Q "提供项有绑定") ", "
            (&= (app $B $k^) (tupa0 $iota $_ $_))
            "且" (&= (app $B $k) (tupa0 $iota $n $_))
            "; 由" (Ref "def-inv2") "中的" (Q "编号唯一") ", " (&= $k^ $k)
            ", 即" $n "提供了" $m "声明的键, 所以" (&prec c_n (_ $c $m)) ". 又" $n
            "已经不是Active, " $iota "不再可见, 于是" (&= (&target $m) $bottom) ". " $m
            "已安装, 若它处于Loading, " $L-Divert "可用; 若处于Active, " $L-Leave
            "可用; 因此它处于Unloading, 与归纳假设矛盾.")
        (Li "撤销" (appl $USpawn $m) "时, 子fiber " $m "还在并且已被请求移除 (否则"
            $L-RetireChild "可用). 由" (Ref "def-inv2") "中的" (Q "spawn有据") ", " (&prec c_n (_ $c $m))
            ". 若" $m "未安装, 它没有子fiber, "
            (Lab $L-Remove $m) "可用; 若已安装, 由" (_ $tau $m) "有" (&= (&target $m) $bottom)
            ", 与前一种情形同理, " $m "处于Unloading, 与归纳假设矛盾."))
    "所以静止状态中没有Unloading的fiber; 结合上面的检查, 每个fiber都稳定.")
   (P "上面的归纳其实不依赖具体的规则. 把它拆出来, " (Q "卸载从不死锁") "就成了一条一般引理的实例.")
   ((Definition #:id "def-waits")
    "设" (&= θ_n (Unloading $acc $_ $_)) ", " (&installed $m) ". 我们称" $n (B "等待") " " $m
    ", 如果下面两种情况之一成立: " $acc "中有" (appl $UProv $k $iota) "并且" (&resolves $m $iota)
    " (这正是守卫" $held "所等的); 或者" (&= π_m $n) ", 并且" (appl $USpawn $m) "在" $acc "中.")
   ((Theorem #:id "thm-waits")
    (B "[无死锁]: ") "设" $gamma "可达."
    (Ol (Li "若" $n "等待" $m ", 则" (&prec c_n (_ $c $m)) ". 所以有秩时, 被等待的fiber秩更高.")
        (Li "若" $gamma "静止, " $n "处于Unloading, 则" $n "等待某个" (&= (&target $m) $bottom) "的fiber " $m ".")
        (Li "设" $S "是fiber的集合, 其中每个元素都等待" $S "中另一个元素. 若等待沿一个良基的关系上升, 则" (&= $S $empty) ".")
        (Li "由这三条, 静止的可达状态中没有Unloading的fiber, 从而重新得到" (Ref "thm-progress") ".")))
   ((proof)
    "第1, 2条是" (Ref "thm-progress") "证明中的两种情形. 第3条: 取" $S "中秩最大的元素, 它等待的元素秩更高, 矛盾; "
    "一般地对良基关系归纳. 第4条: 由第2条, 静止时Unloading的fiber组成的集合满足第3条的前提: "
    "被等待的" $m "已安装且目标为" $bottom ", 静止时它不可能处于Loading或Active, 只能处于Unloading.")
   (P "第1条对守卫的情形, 就是把论文的原则5写成不变式: 一个绑定唯一的所有者引用是它的提供项, "
      "每个客户引用都来自秩更高的fiber. 第3条是按优先级证明无死锁的论证 (Kobayashi, Padovani), 在这里只陈述一次.")
   (P "稳定的状态里, 一个没有失败, 没有被请求移除, 却停在" (Inactive $ok) "的fiber, 总能说出它为什么没有运行.")
   ((Theorem #:id "thm-blame")
    (B "[归因链]: ") "设" $gamma "可达且稳定, " (&= θ_n (Inactive $ok)) ", " (&neg τ_n) "."
    (Ol (Li "有" (∈ $k (app $d c_n)) "使" (&= (&visible $k) $bottom) ".")
        (Li "并且可以取这样的" $k ", 使" (app $B $k) "无定义.")
        (Li "设组件表有秩, 组件完整提供. 则" $n "有一条有限的原因链: 它声明的某个键" $k
            ", 或者没有现存的fiber可能提供, 或者可能提供它的是一个失败的fiber, "
            "或者可能提供它的是一个秩更低, 因自己的原因停在" (Inactive $ok) "的fiber.")))
   ((proof)
    "第1条: 稳定时" (&= (&target $n) $bottom) ", 而" $n "没有被请求移除. 第2条: 对第1条中的" $k
    ", 若" (&= (app $B $k) (tupa0 $iota $q $_)) ", 由" (Q "绑定有提供者") ", " (&installed $q)
    ", 而稳定时没有Loading或Unloading的fiber, 所以" $q "处于Active, " $iota "可见, 矛盾. 第3条: 沿秩归纳; 完整提供保证Active的fiber提供了它可能提供的全部键.")
   (P "第2条比第1条强: 原因不是提供者还没就绪, 而是这个键根本没有绑定. 顺着可能提供它的组件往上找, 就是第3条的链. "
      "EDSL的运行时据此回答" (Q "这个插件为什么没有运行") ".")
   (P (Ref "thm-blame") "第3条要求组件完整提供, 而且只讲没有失败的fiber. 去掉这两个限制, "
      "就是对用户的一条承诺: 插件没有运行时, 总说得出原因.")
   ((Theorem #:id "thm-explain")
    (B "[不静默失败]: ") "设组件表有秩, " $gamma "良构 (" (Ref "def-wf") ") 且稳定, " $n "是" $gamma
    "中不处于Active的fiber. 则" $n "有一条有限的原因链. 链的每一环是一个fiber " $m ", 它声明而没有绑定的键" $k
    ", 以及一个可能提供" $k "却不处于Active的fiber, 下一环从那个fiber开始. 链的终点是下面三种之一, 并且与" $gamma "相符:"
    (Ol (Li "某个fiber失败了, 停在" (Inactive $xi) ", 带着错误" $xi " (撞名记为" $EConflict ");")
        (Li "某个键没有任何现存的fiber可能提供;")
        (Li "可能提供某个键的fiber处于Active, 却没有提供它 (只在组件不完整提供时出现).")))
   ((proof)
    "对" $n "的秩归纳. 稳定时不处于Active的fiber停在Inactive. 带错误时是第1种终点. 没有错误时, 由"
    (Ref "thm-blame") "第2条, 它声明的某个键" $k "没有绑定. 在现存的fiber中找可能提供" $k
    "的: 没有, 是第2种终点; 有而处于Active, 是第3种终点; 有而不处于Active, 它的秩更低, 由归纳假设得到它的链.")
   (P "终点都是用户能处理的原因: 装上提供者, 重置失败的插件, 修好没有提供它声明的键的组件. "
      "有了第3种终点, 定理就不需要完整提供; 完整提供时它不会出现, 链就是" (Ref "thm-blame")
      "第3条的链, 只是失败的fiber也有了自己的原因.")
   ((Definition #:id "def-measure")
    "设组件表以" $N "为界 (" (Ref "def-rank") "), 取" (&= $D (&+ (: $3 $N) $4))
    ". 对状态" $gamma "中的fiber " $n ", 定义它的" (B "度量") (∈ (_ $mu $n) $NN) "如下; 它是" (&target $n)
    "不变时" $n "还能走的生命周期步数的上界. 其中累加器的" (B "权重") "是: 每项计1, "
    (appl $USpawn $m) "在子fiber " $m "还在且未被请求移除时再计1 (留给" $L-RetireChild ")."
    (Ul (Li (Inactive $xi) ": 已请求移除时为1 (还剩" $L-Remove "), 否则为0;")
        (Li (Inactive $ok) ": " (&target $n) "有值时为" $D " (还要整个加载一遍), 否则同上;")
        (Li "Loading, 视图等于" $target ": " (&- $D $1 (: (Mo "|") $acc (Mo "|"))) ";")
        (Li "Loading, 视图不等于" $target ": "
            (&- (&+ (: $2 $N) $1 $N) (: (Mo "|") $acc (Mo "|")))
            ", 再加上累加器为空时Unloading的度量;")
        (Li "Active, 视图等于" $target ": 0;")
        (Li "Unloading: 累加器的权重, 加上收尾的步数 (至多2步: " $L-Unloaded "和" $L-Remove
            "); 若卸载后还会重新加载 (没有错误且" $target "有值), 再加" $D ";")
        (Li "Active, 视图不等于" $target ": 按Unloading计, 再加1 (留给" $L-Leave ")."))
    "状态的度量是向量" (app $Phi $gamma) ", 它的第" $i "个分量是秩为" $i
    "的fiber的度量之和; 向量按字典序比较, 低秩的分量优先.")
   (P "关于各情形的取值:")
   (Ul (Li "卸载的步数按累加器的实际权重计, 不用常数界定: " $O-React
           "可以在Active的fiber的累加器中留下任意多条" $USpawn ".")
       (Li "常数" $D "只需覆盖从Inactive开始加载, 并可能在加载中途失败转入卸载的情形. 这时累加器的长度不超过"
           $N ", 每项的权重至多为2, 收尾至多2步, 带错误的卸载之后不再重新加载, 所以失败转入的卸载的度量至多为"
           (&+ (: $2 $N) $2) ", 小于Loading情形中的" (&- $D $1 $N) ".")
       (Li "视图不等于" $target "的Loading中, " (&+ (: $2 $N) $1)
           "加上累加器为空时Unloading的度量, 是此刻放弃 (一步" $L-Divert ") 及之后卸载所需步数的上界; "
           (&- $N (: (Mo "|") $acc (Mo "|"))) "是还能落地的步数. 后一项不能省: 它可能含" $D
           ", 所以总量不是" (&- (&+ (: $3 $N) $1) (: (Mo "|") $acc (Mo "|"))) "."))
   ((Theorem #:id "thm-termination")
    "设有以" $M "为界的秩" $r ", 并且组件表以" $N "为界 (" (Ref "def-rank")
    "). 那么从任何可达状态 (" (Ref "def-reach") ") 出发, 都不存在无限的执行"
    (MB (: (Step $gamma_0 (_ $ell $1) $gamma_1) (^^ $--> (_ $ell $2)) $..c) ",")
    "其中每个" (_ $ell $i) "都是生命周期标签.")
   ((proof)
    (B "思路") ": 每个fiber的度量在它自己走一步时严格下降; 别的fiber走一步不改变它的度量, "
    "只可能让秩更高的fiber的度量增加, 比如新spawn出的子fiber. 所以按秩分层, "
    "低秩的层优先, 按字典序比较, 每一步生命周期步都使" $Phi "严格下降. "
    "秩有界, 所以" (Ref "def-measure") "中的字典序是良基的. "
    "设这一步生命周期步由fiber " $n "走出, 它的秩为" $i ". 逐条检查规则可得:"
    (Ol (Li $n "自己的度量严格下降. " $L-Begin "从" $D "降到" (&- $D $1) "; 视图等于" $target
            "时, 加载中每个" $L-Step "都压入一项或结束加载; 视图不等于" $target "时, 落地一步压入一项, 使"
            (&- $N (: (Mo "|") $acc (Mo "|"))) "减一 (程序以" $N "为界, 所以还能走时"
            (&< (: (Mo "|") $acc (Mo "|")) $N) "), 落地时失败或" $L-Divert
            "都转入卸载, 度量降到上面的上界之下; 卸载中的每一步减少权重或走掉一步收尾; 被" $L-Remove "删除时记为0.")
        (Li "其他秩不超过" $i "的fiber " $m "的度量不变. 由定义, " $m "的度量只取决于"
            (_ $theta $m) ", " τ_m ", " (&target $m) ", 以及" (_ $acc $m) "中各" $USpawn
            "项的子fiber是否还在, 是否已被请求移除. 逐项看: " $n "的步不改变" (_ $theta $m)
            "; 它改变的" $tau "只有" $L-RetireChild "中自己的子fiber的, 而子fiber的秩高于" $i
            "; " (&target $m) "只取决于" τ_m "和" $m "声明的键是否可见, 而可见性只取决于这些键的绑定和提供者的生命周期状态, 只有提供者自己的步会改变它们; "
            "提供者的秩低于" (app $r (_ $c $m)) ", 从而低于" $i ", 所以不是" $n "; 若" $n "是" $m
            "的子fiber, 被" $L-Remove "删除, 则此前已有" (_ $tau $n) ", 对应的" $USpawn
            "项的权重本来就是1, 删除后仍是1. 这一步可能让秩更低的fiber的某条规则变得可用 "
            "(依赖者卸载后提供者才能开始撤销, 子fiber移除后父fiber才能撤销spawn), 但这不影响度量;")
        (Li "新出现的fiber (spawn的子fiber) 的秩高于" $i "."))
    "于是" (app $Phi $gamma) "的第" $i "个分量严格下降, 更低的分量不变, 更高的分量可能增加, "
    "整体按字典序严格下降. 良基序上没有无限下降链, 所以没有无限的执行.")
   (P "组件表以" $N "为界这一前提其实可以去掉. 把度量中按" $N "计数的部分换成程序的子项序 "
      "(" (app $kappa $o) "是" (Con $Call $k $a $kappa) "的子项; 程序是良基的, 见" (Ref "sec-programs") "), 按秩分层的论证不变, 字典序仍是良基的. "
      "所以只要有以" $M "为界的秩, 生命周期执行就终止, 程序路径不必有界. 按" $N
      "计数的度量另有用处: 它给出步数的数值界 (" (Ref "thm-cost") ").")
   (H3. "合流" #:id "sec-confluence")
   (P "合流分四层证明, 每层建立在前一层的基础上: 控制层 (" (Ref "thm-control") "), 服务状态 ("
      (Ref "thm-state") "), 带spawn (" (Ref "thm-spawn") "), 编排与生命周期交错 (" (Ref "thm-dynamic")
      "). 另有服务的组合 (" (Ref "thm-compose") "), 它与这四层并列, 说明服务一侧的假设对服务的和封闭. "
      "下面先固定要比较的执行和终态, 再给出服务一侧的假设和删步引理 (" (Ref "thm-delete") "), 最后给出组件一侧的假设.")
   ((Definition #:id "def-root")
    "一串编排标签称为" (B "编排输入") ". 编排输入以插入次序而不是名字指称根fiber (插入得到的名字依赖于调度): "
    "第" $i "个" $O-Insert "插入的根fiber称为第" $i "个根fiber. 只由" $O-Insert
    "以及对根fiber的" $O-Dispose ", " $O-Restart ", " $O-Reset "组成的编排输入称为" (B "根编排输入")
    "; 一次执行" (B "接受") "一个编排输入, 如果它的编排步依次就是这个输入, 生命周期步可以任意穿插在其间. "
    "我们称" $gamma (B "根可达") ", 如果存在从" $gamma_init "出发, 接受某个根编排输入的执行"
    (Steps $gamma_init $gamma) ". 称" $gamma (B "干净") ", 如果它静止 (" (Ref "def-reach")
    "), 并且没有失败的fiber (失败见" (Ref "def-fiber-notation") ").")
   (P "合流只比较干净的终态. 静止说的是没有生命周期规则可用; 没有失败要单独假设, "
      "因为失败取决于操作的结果, 不取决于调度 (见" (Ref "sec-summary") "中" (Q "失败不是义务") "一条). "
      "以插入次序指称根fiber, 是因为两次执行中同一次插入得到的名字可能不同.")
   ((Definition #:id "def-commute")
    "我们称" (tu0 $a $t_a) "与" (tu0 $b $t_b) (B "可交换") ", 如果对每个" $s ", 先" $a "后" $b
    "与先" $b "后" $a "都失败, 或都成功并给出" $simeq "相关的终态, 且" $a "和" $b
    "各自的结果在两种顺序下相同.")
   (P "失败的情形只要求两种顺序都失败, 不要求失败之前留下的状态相关. 比如同名的两次登记 ("
      (Ref "ex-tiers") "第1条) 在两种顺序下都是后一次失败, 先成功的那次留下的值却不同, 按定义它们仍可交换. "
      "这对合流已经够用: 合流只比较干净的终态, 其中每个绑定上尚未撤销的操作都成功过 (见"
      (Ref "thm-state") "的证明), 失败的序列不会出现在那里.")
   (P "恢复精确性只需要撤销独立 (" (Ref "def-revert-indep")
      "), 合流还需要可交换: 不同的调度会让操作以不同的顺序作用在同一个绑定上.")
   ((Definition #:id "def-after")
    "设" $R "是操作上的二元关系. 对操作" $a "和令牌" $t_a ", 定义" (appl (_ $After $R) $a $t_a)
    "为满足下面两条的最小状态集合:"
    (Ol (Li "若" (&= (&run $a $t_a $s) (tu0 $s^ $_ $_))
        ", 则" (∈ $s^ (appl (_ $After $R) $a $t_a)) ";")
        (Li "若" (∈ $w (appl (_ $After $R) $a $t_a)) ", " (appl $R $a $b) ", " (&!= $t_b $t_a) ", 且"
            (&= (&run $b $t_b $w) (tu0 $w^ $_ $_)) ", 则" (∈ $w^ (appl (_ $After $R) $a $t_a)) "."))
    "即" $a "之后, 只经过与它" $R "相关的其他操作所能到达的状态. " $R "越大, 这个集合越大.")
   ((Definition #:id "def-confhyps")
    "设" $R "是操作上的二元关系. 我们称服务满足" (B "相对" $R "的合流假设") ", 如果"
    (Ol (Li (B "良好") ": 每个操作在每个令牌下都良好 (" (Ref "def-wb") ");")
        (Li (B "逆与状态无关") ": 操作给出的逆与所在的状态无关, 即若" (&= (&run $a $t $s_1) (tu0 $_ $g_1 $_))
            ", " (&= (&run $a $t $s_2) (tu0 $_ $g_2 $_)) ", 则"
            $g_1 "与" $g_2 "逐点相关;")
        (Li (B "令牌无关") ": 令牌不影响后继 (在" $simeq "意义下) 和结果: 对任意令牌" $t ", " $t^ "和状态" $s ", "
            (&run $a $t $s) "与" (&run $a $t^ $s) "都是" $None
            ", 或分别是" (tu0 $s_1 $_ $o) "和" (tu0 $s_2 $_ $o)
            ", 其中" (&simeq $s_1 $s_2) ";")
        (Li (B "相关可交换") ": 若" (appl $R $a $b) "且" (&!= $t_a $t_b)
            ", 则" (tu0 $a $t_a) "与" (tu0 $b $t_b)
            "可交换 (" (Ref "def-commute") "), 并且满足撤销独立中" (Q "不在乎撤销") "的一个弱形式: 对" (tu0 $a $t_a)
            "给出的每个逆" $g "和每个" (∈ $x (appl (_ $After $R) $a $t_a)) " (" (Ref "def-after")
            "), 若" $b "在" $x "上成功, 则" $b "在" (app $g $x)
            "上也成功, 并且两次运行满足" (Ref "def-revert-indep") "中" (Q "不在乎撤销") "在成功情形下的关系."))
    "我们称服务满足" (B "合流假设") ", 如果对每个键" $k ", 它满足相对" (_ $meet $k) " ("
    (Ref "def-meet") ") 的合流假设.")
   (P (Q "良好") "已在恢复精确性中用到; " (Q "相关可交换") "中撤销独立的部分是(H)所要求的" (Q "不在乎撤销") "的弱化 (只在"
      (appl (_ $After $R) $a $t_a) "上, 只约束" $b "成功的情形); " (Q "逆与状态无关")
      ", " (Q "令牌无关") "和" (Q "相关可交换") "里的可交换是合流新加的. "
      (Q "逆与状态无关") "排除了逆依赖于起点的操作, 比如引言中的" (Q "把" $x "设为5")
      ". 原因是两次执行中同一个操作可能在不同的状态上运行, 若逆随状态而变, "
      "终态中待撤销的逆就不再是同一组, 本文的证明就无法把两次执行的逆逐一对应. "
      "所以为证明合流, 本文额外要求同一操作给出的逆逐点相关. 这是证明所用的充分条件, 不是合流的必要条件: "
      "只有一个组件, 它提供自己的变量并执行" (Q "把" $x "设为5") "时, 逆保存旧值, 依赖原状态, "
      "但没有别的组件与它交错, 稳定终态仍然唯一. 按名字注册和监听器注册都满足" (Q "逆与状态无关") ". "
      (Q "令牌无关") "是因为令牌由调度决定, 两次执行中同一个操作拿到的令牌可能不同.")
   (P (Q "令牌无关") "与" (Q "逆尊重") " (" (Ref "def-wb") ") 合在一起, 排除了逆依赖令牌的服务, 比如"
      (Ref "ex-bus") "中带令牌的总线. 从空表出发, 分别以令牌" $t "和" $t^ "注册同一个回调" $f
      ", 由" (Q "令牌无关") ", " (&simeq (Cons (tu0 $t $f) $nil) (Cons (tu0 $t^ $f) $nil))
      "; 对两边施加第一次注册给出的逆 (删去令牌为" $t "的钩子), 由" (Q "逆尊重") ", "
      (&simeq $nil (Cons (tu0 $t^ $f) $nil)) ". 有分发时这违反" (Q "尊重")
      ", 因为分发在两边返回的列表不同; 没有分发时, " $simeq "就看不出这个钩子的有无. "
      "这几条要求都不依赖" $R ", 所以带令牌的总线即使只有一个组件使用, 也不满足合流假设; "
      "这与" (Ref "sec-observe") "中两次注册不可交换是两回事. 令牌只服务于恢复精确性: "
      (Ref "thm-recovery") "只要求" (Q "良好") "和(H), 不要求" (Q "令牌无关") ".")
   ((Lemma #:id "thm-delete")
    (B "[删步]: ") "设服务满足相对" $R "的合流假设 (" (Ref "def-confhyps") "). 设"
    (&= (&run $a $t_a $s) (tu0 $s_1 $g $_)) ", 并且对" (&= $i (&cm $1 $..h $j)) "有"
    (&= (&run (_ $b $i) (_ $t $i) (_ $x (&- $i $1))) (tu0 (_ $x $i) (_ $h $i) (_ $o $i)))
    ", 其中" (&:= (_ $x $0) $s_1) ", " (appl $R $a (_ $b $i)) ", " (&!= (_ $t $i) $t_a)
    ". 那么从" $s "出发依次运行" (&cm (tu0 (_ $b $1) (_ $t $1)) $..h (tu0 (_ $b $j) (_ $t $j)))
    "都成功, 第" $i "步的结果是" (_ $o $i) ", 给出的逆与" (_ $h $i) "逐点相关 (" (Ref "def-pointwise")
    "), 终态" $simeq (app $g (_ $x $j)) ". 换言之, 从一串成功的运行中删去" $a
    ", 其后那些与" $a "有关系" $R "的运行仍然成功, 并且结果不变.")
   ((proof)
    "由" (Ref "def-after") ", 每个" (_ $x $i) "都属于" (appl (_ $After $R) $a $t_a)
    ". 记从" $s "出发的状态为" (_ $y $i) ", " (&:= (_ $y $0) $s) ". 对" $i "归纳证明"
    (&simeq (_ $y $i) (app $g (_ $x $i))) ". " $i "为0时这是" $a "的见证条件. 设"
    (&simeq (_ $y (&- $i $1)) (app $g (_ $x (&- $i $1)))) ". 由合流假设中的" (Q "相关可交换") ", " (_ $b $i) "在"
    (app $g (_ $x (&- $i $1))) "上成功, 后继" $simeq (app $g (_ $x $i)) ", 结果是" (_ $o $i)
    ", 给出的逆与" (_ $h $i) "逐点相关; 再由" (_ $b $i) "尊重" $simeq " (" (Ref "def-wb")
    "中的" (Q "尊重") "), 在" (_ $y (&- $i $1)) "上也是如此.")
   ((Definition #:id "def-total")
    "我们称组件" $c (B "完整提供") ", 如果" (app $body $c) "的每条到达" $Done "的路径都对"
    (app $p $c) "中的每个键执行过" $Provide ". 称组件" $c (B "不spawn") ", 如果"
    (app $body $c) "中没有" $Spawn ".")
   ((Definition #:id "def-canon")
    "设" $gamma "是状态, " $l "把" $gamma "的每个根fiber映到一个自然数 (称为它的" (B "标号")
    "). fiber的" (B "规范名") "归纳地定义为: 根fiber " $n "的规范名是" (app (Rn "root") (app $l $n))
    "; 若" (&= π_m $n) ", 并且" (appl $USpawn $m) "是" (_ $acc $n) "中按时间顺序的第" $j "个" $USpawn
    "项 (从0数起), 则" $m "的规范名是" (appl (Rn "child") $x $j) ", 其中" $x "是" $n "的规范名. "
    "设" (_ $l $1) ", " (_ $l $2) "分别是" (_ $gamma $1) ", " (_ $gamma $2) "的标号. 我们称" (_ $gamma $1) "与"
    (_ $gamma $2) (B "在重命名意义下一致") ", 如果"
    (Ol (Li "两个状态中每个fiber都有唯一的规范名, 并且同一状态中不同fiber的规范名不同;")
        (Li "对每个规范名, 它在" (_ $gamma $1) "中命名某个fiber当且仅当它在" (_ $gamma $2)
            "中命名某个fiber, 并且这两个fiber的组件相同, 是否Active也相同;")
        (Li "对每个键" $k ", " (app (_ $B $1) $k) "有定义当且仅当" (app (_ $B $2) $k)
            "有定义, 此时两者的提供者有相同的规范名, 服务状态" $simeq "相关."))
    "这里要求" (_ $l $1) ", " (_ $l $2) "都是单射. 两个状态都从同一个状态出发时, 标号取根fiber自己的名字.")
   ((Theorem #:id "thm-control")
    (B "[控制层, 无spawn]: ") "设组件表中的组件都不spawn, 都完整提供 (" (Ref "def-total")
    "), 并且组件表有秩 (" (Ref "def-rank") "). 设" $gamma_0 "根可达 ("
    (Ref "def-root") "), " (Steps $gamma_0 $gamma_1) "和" (Steps $gamma_0 $gamma_2)
    "只走生命周期步, " $gamma_1 "和" $gamma_2 "都干净. 那么对每个名字" $n "和键" $k ":"
    (Ol (Li (∈ $n (&dom (_ $F $1))) "当且仅当" (∈ $n (&dom (_ $F $2))) ";")
        (Li "若" (∈ $n (&dom (_ $F $1))) ", 则" (app (_ $F $1) $n) "与" (app (_ $F $2) $n)
            "的组件相同, 并且同时处于Active或同时不处于Active;")
        (Li (&= (app (_ $B $1) $k) (tupa0 $_ $q $_))
            "当且仅当" (&= (app (_ $B $2) $k) (tupa0 $_ $q $_)) ".")))
   ((proof)
    "论证不比较两次执行的过程, 而是刻画终态. 在干净的状态中, "
    "一个fiber是Active当且仅当它没有被请求移除, 且它声明的每个键都由一个Active的fiber提供. "
    "这里用到了完整提供: Active的fiber提供了它可能提供的所有键. "
    "这样, Active的fiber之集合是一个不动点方程的解, 方程只依赖" $gamma_0 ". "
    "沿秩归纳可知这个方程只有一个解. 这一步需要秩: 若" $c "提供" (_ $k $1)
    "而依赖" (_ $k $2) ", " $c^ "提供" (_ $k $2) "而依赖" (_ $k $1)
    ", 则两者都Active和两者都不Active都是这个方程的解. 不过这个例子并不说明定理本身需要秩: "
    "两个fiber谁也不能先于对方成为Active, 所以从" $gamma_0 "出发, 前一个解不可达. "
    "去掉秩之后定理是否仍成立 (比如把Active的fiber之集合刻画为方程的最小解), 本文不讨论; "
    "进展 (" (Ref "thm-progress") ") 和终止 (" (Ref "thm-termination") ") 的证明都用到秩.")
   (P "完整提供在这一层去不掉. 不带服务假设时, 操作的结果可以依赖调度给出的令牌; 一个组件若只在一种结果下提供某个键, "
      "它的依赖者就在一种调度下处于Active, 在另一种调度下不处于Active, 而其余前提都满足. "
      "服务满足合流假设时, 它可以去掉 (" (Ref "thm-state") ").")
   (P "沿秩递归就能把这个唯一的解算出来. 对组件的列表" $L "和组件" $c ", 令" (&predict $L $c)
      "为真, 当且仅当" $c "声明的每个键都由" $L "中某个预测为真的组件可能提供; 递归以" $L "中组件的秩的上界为深度, "
      "深度用尽时为假. 读成Datalog, 它是规则"
      (MB (: (app (Mi "active") $c) (Mo ":-")
             (∀ (∈ $k (app $d $c))
                (∃ (∈ $c^ $L) (&conj (∈ $k (app $p $c^)) (app (Mi "active") $c^))))) ",")
      "其中的全称量词只跑过规则自己声明的键, 所以这是一个正程序.")
   ((Theorem #:id "thm-predict")
    (B "[静态预测]: ") "设组件表有秩, 组件都完整提供."
    (Ol (Li "设" $gamma "可达, 稳定, 没有失败的fiber, " $L "列出" $gamma "中fiber的组件. 则对每个"
            (∈ $n (&dom $F)) ", " $n "处于Active当且仅当" (&predict $L c_n) ". 这一条允许spawn.")
        (Li "设组件都不spawn, " (Steps $gamma_0 $gamma) "只走生命周期步, " $gamma_0 "根可达, " $gamma
            "静止且没有失败的fiber. 则" $L "可以取" $gamma_0 "中没有被请求移除的fiber的组件, "
            "所以结局在执行之前就由起点确定.")))
   ((proof)
    "第1条: 沿秩归纳, 用" (Ref "thm-control") "证明中的刻画. 第2条: 生命周期步不插入根fiber, "
    "终态中留下的就是起点上没有被请求移除的fiber.")
   (P "预测的只是控制层, 不包括服务状态. 含spawn时, 最终在场的子fiber取决于操作的结果, 所以只有第1条适用. "
      "两条都要求没有失败, 失败的情形见" (Ref "sec-reach") ". 检查器按真实宿主的服务图预测了28个插件, "
      "再装到真实的Cordis上 (宿主服务是桩) 对照. 其中3个不在比较之内: 一个不是Cordis插件, "
      "一个加载不了, 一个在宿主桩上因配置无效而失败, 而预测要求没有失败. "
      "其余25个全部一致, 包括一个预测停下, 实际也停在" (Inactive $ok) "的插件.")
   ((Theorem #:id "thm-state")
    (B "[服务状态, 无spawn]: ") "设组件表中的组件都不spawn, 组件表有秩, 服务满足合流假设 ("
    (Ref "def-confhyps") "); 不要求组件完整提供. 设" $gamma_0 ", " $gamma_1 ", " $gamma_2 "如" (Ref "thm-control")
    ". 则" (Ref "thm-control") "的三条结论成立, 并且对每个键" $k ", 若"
    (&= (app (_ $B $1) $k) (tupa0 $_ $_ $s_1)) "且" (&= (app (_ $B $2) $k) (tupa0 $_ $_ $s_2))
    ", 则" (&simeq $s_1 $s_2) ".")
   ((proof)
    (B "思路") ": 不逐步比较两次执行, 而是把每个绑定的状态写成它的初始状态上一串尚未撤销的操作的重放, "
    "再说明两个干净终态中这串操作是同一组, 只是先后不同. 前者靠删步引理 (" (Ref "thm-delete")
    "); 后者靠每个fiber的轨迹只由它的程序和它所用绑定的初始状态决定, 再沿秩归纳. "
    "下面对每个键" $k "取" (&:= $R (_ $meet $k)) ". 同一绑定上不同fiber的两个操作总是" (_ $meet $k)
    "相关: 由" (Ref "def-wf") "中的" (Q "提供不相交") ", 两个fiber的组件可能提供的键不相交. "
    "分四步."
    (Ol (Li (B "重放") ": 在一次执行中, 每个绑定的服务状态" $simeq
            "它的初始状态依次运行它上面尚未撤销的操作 (按执行中的先后) 所得的状态, 并且每个操作得到的结果与实际执行中相同. "
            "对执行的步数归纳. 新的操作直接接在序列末尾. 撤销一个操作" $a "时, 由LIFO, 序列中" $a
            "之后只有其他fiber的操作, 它们都与" $a "相关, 由" (Ref "thm-delete") "可以把" $a
            "从序列中删去, 其余操作的结果不变; 由合流假设中的" (Q "逆与状态无关") ", 实际施加的逆与重放中" $a "给出的逆逐点相关.")
        (Li (B "理想轨迹") ": 对一个已加载的fiber " $n ", 从它解析到的那次提供的初始状态出发, 只依次运行"
            $n "自己在该绑定上的操作, 得到的结果与实际执行中相同. 由第1步, 从重放的序列出发, "
            "从右向左逐个删去其他fiber的操作: 删去其中一个时, 它之后剩下的只有" $n
            "的操作, 都与它相关, 由" (Ref "thm-delete") "这些结果不变. 由合流假设中的" (Q "令牌无关") ", 令牌不影响后继和结果. "
            "所以" $n "的整条轨迹 (每个操作的结果, 因而它的程序走过的路径) 只由它的程序和它所用绑定的初始状态决定.")
        (Li (B "秩归纳") ": 沿秩归纳, 两个终态中对应的Active fiber有相同的轨迹. 依赖者所用绑定的初始状态由提供者的"
            $Provide "给出, 而提供者的轨迹决定它提供什么; 提供者的秩更低, 由归纳假设它们在两个终态中相同.")
        (Li (B "终态") ": 在干净的终态中, 每个fiber或是Active, 或是累加器为空的Inactive. 所以每个绑定上"
            "尚未撤销的操作, 恰是Active的fiber的轨迹中在这个绑定上的操作. 由第3步, 两个终态中这些操作是同一组, "
            "只是先后可能不同; 由合流假设中" (Q "相关可交换") "的可交换, 重排不改变由第1步得到的终态的" $simeq "类."))
    "控制层的三条结论在这里不靠完整提供: 第3步的归纳把控制层一起处理. 稳定时一个fiber处于Active, "
    "当且仅当它声明的每个键都由一个Active的fiber绑定; 两个终态中对应的Active fiber轨迹相同, 所以绑定同样的键, "
    "初始状态也相同. " (Ref "thm-control") "靠完整提供得到的" (Q "Active的fiber提供了它可能提供的全部键")
    ", 在这里由轨迹相同代替.")
   ((Theorem #:id "thm-spawn")
    (B "[带spawn]: ") "设组件表有秩, 服务满足合流假设. 设" (_ $gamma $1) ", " (_ $gamma $2) "都根可达且干净, 标号分别为"
    (_ $l $1) ", " (_ $l $2) " (" (Ref "def-canon") ")."
    (Ol (Li "若两者的根fiber按标号一一对应且组件相同, 则" (_ $gamma $1) "与" (_ $gamma $2)
            "在重命名意义下一致.")
        (Li "特别地, 若" (Steps $gamma_0 (_ $gamma $1)) "和" (Steps $gamma_0 (_ $gamma $2))
            "只走生命周期步, 而" $gamma_0 "根可达, 则" (_ $gamma $1) "与"
            (_ $gamma $2) "在重命名意义下一致 (标号取根fiber自己的名字).")))
   ((proof)
    "第1条: 父fiber是否spawn, spawn什么, 取决于它的操作的结果, 所以对应关系要沿秩归纳建立: "
    "对应的fiber有相同的组件和理想轨迹 (见" (Ref "thm-state") "的证明). 归纳中轨迹的一致有两个来源: "
    "父fiber的轨迹决定子fiber是否存在, 以及它在父fiber的spawn中的序号, 从而决定它的规范名; "
    "提供者的轨迹决定依赖者所用绑定的初始状态. 两者的秩都比所讨论的fiber低. "
    "其余部分与无spawn的情形相同. 这里还需要一个不变式: Loading和Active的fiber的子fiber都还活着. "
    "它在接受根编排输入的执行中保持; 对启动时spawn的子fiber直接" $O-Dispose "会破坏它, 见下文. "
    "第2条: 生命周期步不插入根fiber, 只可能由" $L-Remove "删除已请求移除的根fiber, 而组件不变. "
    "在静止的终态中, " $gamma_0 "里已请求移除的根fiber都已被删除 (否则它处于卸载中, 或" $L-Remove
    "可用), 其余的根fiber都还在. 所以" (_ $gamma $1) "与" (_ $gamma $2) "留下的根fiber相同, 组件也相同, 由第1条即得.")
   ((Theorem #:id "thm-dynamic")
    (B "[编排与生命周期交错]: ") "设组件表和服务满足" (Ref "thm-spawn") "的前提. "
    "我们称根编排输入中的一次插入" (B "留下") ", 如果输入中没有对它的" $O-Dispose
    ". 设两次执行都从初始状态出发, 分别接受根编排输入" (_ $I $1) "和" (_ $I $2)
    ", 留下的组件按插入次序排成的序列相同, 并且都到达干净的状态. "
    "以根fiber在留下的插入中的序号为标号, 两个终态在重命名意义下一致 (" (Ref "def-canon") "). 特别地:"
    (Ol (Li "接受相同根编排输入的两次执行, 终态一致;")
        (Li "一次执行的终态, 与只按次序插入它留下的组件的执行 (" (B "静态组装")
            ") 的终态一致, 只要后者也到达干净的状态.")))
   ((proof)
    "沿执行记录一本账: 对每个留下的插入, 终态中恰有一个根fiber, "
    "组件就是插入的那个. 早先的插入, 移除请求, 重启, 重置除了留下的根fiber之外不留痕迹. "
    "于是两个终态的根fiber按它们在留下的插入中的序号一一对应, 由" (Ref "thm-spawn") "的第1条即得.")
   ((Corollary #:id "cor-restart")
    (B "[重启不留痕迹]: ") "在" (Ref "thm-dynamic") "的前提下, 设两次执行都到达干净的状态."
    (Ol (Li "若两个根编排输入删去全部" $O-Restart "和" $O-Reset "之后相同, 则两个终态一致.")
        (Li "若第二个输入是第一个输入后面再接上插入一个组件, 随即移除它, 则两个终态一致. "
            "即装了再卸等于没装.")))
   ((proof)
    "两种情形中, 留下的组件按插入次序排成的序列都相同.")
   (P "第2条推广到多个成对的插入与移除, 就是" (Q "全有或全无") "的批次在终态上的形式: 批次中有成员失败, 就把整批移除.")
   ((Theorem #:id "thm-compose")
    (B "[服务的组合]: ") (Ref "thm-state") ", " (Ref "thm-spawn")
    "和" (Ref "thm-dynamic") "中对服务的要求恰是合流假设 (" (Ref "def-confhyps")
    "), 所以它们对任何满足合流假设的服务成立. 若服务" (_ Σ $1) "满足相对" (_ $R $1) "的合流假设, "
    (_ Σ $2) "满足相对" (_ $R $2) "的合流假设, 则它们的和满足相对" (&union (_ $R $1) (_ $R $2))
    "的合流假设, 其中" (_ $R $i) "只关联" (_ Σ $i) "的操作. 对单个操作的三条也可以只对组件体里出现的操作要求: "
    "两部分各自对组件体里出现的本部分操作满足它们, 和就对组件体里出现的操作满足它们.")
   ((proof)
    "前一半是把三个定理的服务前提逐条对照. 和的状态属于两者之一, "
    "一方的操作在另一方的状态上失败; 不同部分的操作从不作用在同一个状态上, "
    "所以它们可交换, 也互不干扰. 同一部分的操作对按该部分的假设处理.")
   (P "合流不覆盖" $O-React ", 也只允许对根fiber用" $O-Dispose ". 原因是: 启动时spawn的子fiber若被直接" $O-Dispose ", "
      "父fiber在一次执行里保留原生命期, 在另一次执行里重新加载并重新spawn, "
      "两次的终态确实不同; 这在Cordis中同样成立, 不是模型的人为限制. "
      "保持性, 顺序, 恢复精确性, 进展, 终止都覆盖" $O-React "; 合流对" $O-React "的结果见下一节.")
   (H3. "含反应的合流" #:id "sec-react")
   (P $O-React "的难处在于反应不随父fiber重放: 父fiber重新加载时, 反应的子fiber随累加器一起撤销, "
      "重新激活只运行启动程序. 设" $n "的某个提供者刚被重启, " $n "仍是Active, 但已注定要重新加载. "
      "这时送达的事件, 它的反应会随" $n "的重新加载消失; 另一种调度让" $n "先重新加载完, 同一个事件的反应就留到终态. "
      "两次执行输入相同, 终态却不同. 所以合流要分两步陈述: 先说终态只取决于留下了哪些根和哪些反应, "
      "再说在什么条件下留下哪些反应由输入决定.")
   ((Definition #:id "def-survive")
    "设" (&= θ_n (Active $acc $_)) ". " $acc "中压在启动程序的轨迹之上的" $USpawn "项都来自" $O-React
    "; 把它们插入的子fiber的组件按从新到旧排成的列表记作" (app $Rx $n) ", 称为" $n (B "留下的反应")
    ". 规范名 (" (Ref "def-canon") ") 照样适用于反应的子fiber: 它们按父fiber累加器中" $USpawn
    "项的次序编号, 排在启动时spawn的子fiber之后.")
   ((Theorem #:id "thm-react")
    (B "[含反应的合流]: ") "设组件表和服务满足" (Ref "thm-spawn") "的前提. 设两次执行都从初始状态出发, "
    "接受的编排输入由根编排输入和穿插其间的任意多个" $O-React "组成, 都到达干净的状态. 若"
    (Ol (Li "两者留下的组件按插入次序排成的序列相同 (同" (Ref "thm-dynamic") "),")
        (Li "规范名相同的Active fiber " $n ", " (^ $n $prime) "留下的反应相同, " (&= (app $Rx $n) (app $Rx (^ $n $prime))) ","))
    "则两个终态在重命名意义下一致. 特别地, 若终态中没有fiber留下反应, 则它与留下的组件的静态组装一致.")
   ((proof)
    "沿执行保持" (Ref "thm-state") "证明中的理想轨迹的一个推广: Active的fiber的累加器是若干反应的" $USpawn
    "项压在一条跑完的启动轨迹之上. 每一步都保持它, 包括" $O-React ": 它只在Active的fiber的累加器顶上压入一项. "
    "反应的前缀里只有" $USpawn "项, 所以操作, 提供和初始状态都可以从下面的轨迹读出. "
    "其余与" (Ref "thm-spawn") ", " (Ref "thm-dynamic") "相同, 反应的子fiber像spawn的子fiber一样沿秩对应.")
   (P "定理对调度不提任何条件: 来过又走的反应 (随父fiber的重新加载或移除而撤销) 不留痕迹. "
      "代价是留下哪些反应要另外给出. 下面的定理回答这个问题. 记" $n "的" (B "上游锥")
      "为包含" $n ", 对父fiber封闭, 并且对成员所声明的键的提供者封闭的最小fiber集合.")
   ((Theorem #:id "thm-react-two")
    (B "[静止时送达]: ") "设" $prec "没有无限上升链."
    (Ol (Li "对服务不作要求. 设" (Step $gamma_0 (Lab $O-React $n $i) $gamma_1) ", 子fiber为" $m ", " $gamma_0
            "可达, 并且" $n "的上游锥中每个fiber都处于Active, 视图等于目标. 设" (Steps $gamma_1 $gamma)
            ", 并且" $gamma "静止. 则" (∈ $m (&dom $F)) ", 当且仅当这段执行中没有对上游锥中的fiber的"
            $O-Restart "或" $O-Dispose ", 也没有对" $m "的" $O-Dispose ".")
        (Li "再设组件表有以某个" $M "为界的秩, 服务满足合流假设. 一次执行接受的输入是根编排输入与送达的穿插, "
            "一次送达指定一个规范名" $x "和处理器的序号" $i ", 对规范名为" $x "的fiber走" $O-React
            "; 送达只在静止且没有失败的fiber的状态下进行. 若两次执行从初始状态出发, 输入相同 (次序也相同), "
            "都以静止状态结束, 则第" $t "次送达的子fiber在一边的终态中存在, 当且仅当在另一边存在. "
            "若两边的终态都没有失败的fiber, 则两者在重命名意义下一致.")))
   ((proof)
    "第1条: 没有命中时, 上游锥的成员不会" $L-Leave ", 因为它们的提供者也是成员, 始终Active, 绑定也不会撤回; "
    "也不会被" $L-RetireChild ", 因为父fiber也是成员. 有命中时, 被命中的成员从此" (Q "坏掉")
    ": 已被移除, 已被请求移除, 缺了它在" $gamma_1 "时持有的某一项, 或正在卸载. 这种情况不会消失, "
    "因为撤销项带着只取一次的编号. 而在静止的终态中子fiber若还在, 沿" $USpawn "项和" $UProv
    "项逐层向上推, 锥中每个成员都完好, 矛盾. 第2条: 对送达的次数强归纳. 到第" $t
    "次送达为止的两段执行输入相同, 反应更少, 由归纳假设和" (Ref "thm-react") ", 送达时两边的状态一致; "
    "静止时送达满足第1条的前提, 两边的上游锥对应同一组根; 命中只能来自对根的输入, 两边相同. "
    "所以两边留下的反应相同, 再由" (Ref "thm-react") ".")
   ((Example #:id "ex-race")
    "第2条要求整个状态静止, 只要求上游锥静止是不够的. 设组件0的启动程序spawn一个组件1的子fiber, 组件1提供"
    $k ", 组件2依赖" $k ", 有一个处理器. 输入是: 插入两个组件0的根, 插入一个组件2的根, 向它送达处理器, 移除第0个根. "
    "执行a中根0先加载, 它的子fiber成为" $k "的提供者; 执行b中根1先加载. 两边送达时上游锥都静止, 没有失败的fiber. "
    "移除根0在执行a中命中上游锥, 反应丢失; 在执行b中根0不在锥里, 反应留下. 两个终态都静止, 没有失败的fiber, 却不一致. "
    "竞争出在提供者由谁来当: 不同父fiber的子fiber抢同一个键, 先到的成为提供者, 后到的spawn时冲突失败 "
    "(这里后到的一方在冲突之前就被移除了). 没有反应时这种竞争不影响合流, 依赖者重新加载后总会读到胜出的提供者; "
    "反应不随重新加载重放, 竞争的结果就被记了下来.")
   (P "对Cordis的含义是: 重新加载在途的插件仍会收到事件, 其效应能否保留取决于调度. "
      "运行时可以把事件延后到没有生命周期步可走时再送达, 这就满足第2条的前提. "
      "两条定理都还只允许对根fiber用" $O-Dispose ": 单独撤销一次反应会在父fiber的累加器中留下失效的" $USpawn
      "项, 目前反应只能随父fiber的重新加载或移除消失. " (Ref "thm-react") "按列表 (含次序) 比较留下的反应, 多重集的版本还没有做.")
   (H3. "派生形式" #:id "sec-meta-derived")
   (P "Cordis的隔离 (" (Code "ctx.isolate") ") 和提供时的可用性检查都不需要新的规则: "
      "隔离是组件表的一个变换, 可用性检查是程序的一个缩写. 本节证明两者都保持第3章各定理对组件表的假设, "
      "所以那些定理直接适用.")
   ((Definition #:id "def-scoped")
    "设" $Name "是服务名的集合, " $Lb "是作用域标记的集合. 映射" (&: $phi (&-> $Name $Lb))
    "称为" (B "作用域") "; 作用域的集合记作" $Scope ". 对作用域" $phi ", 定义"
    (&: (_ $key $phi) (&-> $Name (@c* $Name $Lb))) ", "
    (&:= (app (_ $key $phi) $nu) (tu0 $nu (app $phi $nu)))
    ", 即在作用域" $phi "中, 服务名" $nu "对应的键是" (tu0 $nu (app $phi $nu))
    "; 它作用在键集上时取逐元素的像. 设" (&: $comp (&-> $C $Component)) "是以" $Name
    "为键集的组件表, 并给定映射" (&: $enter (&-> (@c* $C $Scope) $Scope)) ", "
    (appl $enter $c^ $phi) "是作用域" $phi "中的fiber spawn " $c^ "时, " $c^
    "所在的作用域. 对作用域" $phi ", 归纳定义程序的" (B "重命名") " " (_ $ren $phi) ":"
    (MB (eqn*
         ((app (_ $ren $phi) $Done) $= $Done)
         ((app (_ $ren $phi) $Fail) $= $Fail)
         ((app (_ $ren $phi) (Con $Call $nu $a $kappa)) $=
          (Con $Call (app (_ $key $phi) $nu) $a (Lam $o (app (_ $ren $phi) (app $kappa $o)))))
         ((app (_ $ren $phi) (Con $Provide $nu $s $P)) $=
          (Con $Provide (app (_ $key $phi) $nu) $s (app (_ $ren $phi) $P)))
         ((app (_ $ren $phi) (Con $Spawn $c^ $P)) $=
          (Con $Spawn (tu0 (appl $enter $c^ $phi) $c^) (app (_ $ren $phi) $P)))))
    "若" (∈ $P (_ $Prog (&cm $d $p))) ", 则"
    (∈ (app (_ $ren $phi) $P) (_ $Prog (&cm (app (_ $key $phi) $d) (app (_ $key $phi) $p))))
    ". 由" $comp "和" $enter "得到的" (B "带作用域的组件表") " " $compS
    "以" (@c* $Name $Lb) "为键集, 以" (&c* $Scope $C) "为组件标识的集合, 定义为"
    (MB (&:= (appl $compS $phi $c)
             (tupa0 (app (_ $key $phi) (app $d $c)) (app (_ $key $phi) (app $p $c))
                    (app (_ $ren $phi) (app $body $c)) $rho_c)) ",")
    "其中" $rho_c "是把" (app $reacts $c) "中的每一项" $c^ "换成" (tu0 (appl $enter $c^ $phi) $c^) "所得的列表.")
   (P "普通的spawn保持作用域, 即" (&= (appl $enter $c^ $phi) $phi) "; 隔离一棵子树, 就是让它的根进入一个新的作用域, "
      "其中被隔离的服务名换了标记. " (_ $key $phi) "的第一个分量就是服务名, 所以不同作用域中同一个服务名的键"
      "只在标记上不同, 标记不同时它们是不同的键. 这正是隔离的含义. "
      "注意" $enter "只依赖组件和父作用域, 所以同一父作用域中对同一组件的多次spawn落在同一个作用域里: "
      "这里建模的是静态分域. 若要每次实例化都分配新的作用域, 需要扩展模型.")
   ((Theorem #:id "thm-scoped")
    "设" $compS "是由" $comp "和" $enter "得到的带作用域的组件表 (" (Ref "def-scoped")
    "). 在下面各条中, 涉及" (tu0 $phi $c) "的记号相对于" $compS ", 涉及" $c "的相对于" $comp "."
    (Ol (Li (B "有界") ": 若" (app $body $c) "的每条路径的长度都不超过" $N ", 则对每个作用域" $phi ", "
            (app (_ $ren $phi) (app $body $c)) "的每条路径的长度也都不超过" $N ".")
        (Li (B "完整提供") " (" (Ref "def-total") "): 若" $c "完整提供, 则对每个作用域" $phi ", "
            (tu0 $phi $c) "完整提供.")
        (Li (B "之上") " (" (Ref "def-prec") "): 若" (&prec (tu0 $phi $c) (tu0 $phi^ $c^))
            ", 则" (&prec $c $c^) ". 所以若" $r "是" $comp "的以" $M "为界的秩 (" (Ref "def-rank") "), 则"
            (Lam (tu0 $phi $c) (app $r $c)) "是" $compS "的以" $M "为界的秩.")
        (Li (B "不spawn") " (" (Ref "def-total") "): 若" $c
            "不spawn, 则对每个作用域" $phi ", " (tu0 $phi $c) "不spawn.")
        (Li (B "可能相遇") " (" (Ref "def-meet") "): 若在" $compS "中"
            (&meet (tu0 $nu $chi) $a $b) ", 则存在" (∈ (&cm $c $c^) $C) ", 使"
            (∈ $a (&ops $nu (app $body $c))) "且" (∈ $b (&ops $nu (app $body $c^))) ".")))
   ((proof)
    "先对程序" $P "的结构归纳, 得到" (_ $ren $phi) "的三条性质: 它保持每条路径的长度; "
    (Con $Provide $nu $s $_) "出现在" $P "的某条路径上, 当且仅当" (Con $Provide (app (_ $key $phi) $nu) $s $_)
    "出现在" (app (_ $ren $phi) $P) "的对应路径上, 对" $Call "也一样; " (Con $Spawn (tu0 $psi $c^) $_)
    "出现在" (app (_ $ren $phi) $P) "中, 仅当" (Con $Spawn $c^ $_) "出现在" $P "中. "
    "第1条是第一条性质. 第2条由第二条性质和" (_ $key $phi) "是单射得到. 第4条是第三条性质. "
    "第3条: 若" (&!= (&cap (app (_ $key $phi) (app $p $c)) (app (_ $key $phi^) (app $d $c^))) $empty)
    ", 比较第一个分量得" (&!= (&cap (app $p $c) (app $d $c^)) $empty)
    "; 若" (tu0 $phi $c) "可能spawn " (tu0 $phi^ $c^) ", 由第三条性质和" $rho_c "的定义, " $c "可能spawn " $c^
    ". 秩的两个条件因此对" $compS "成立. 第5条: 由第二条性质, "
    (∈ $a (&ops (tu0 $nu $chi) (app (_ $ren $phi) $P)))
    "当且仅当" (&= (app $phi $nu) $chi) "且" (∈ $a (&ops $nu $P))
    "; 再按" (Ref "def-meet") "展开, 并舍去其中" (&= $c $c^) "时的附加条件即得.")
   ((Definition #:id "def-anymeet")
    "我们称操作" $a "和" $b "在服务名" $nu "上" (B "可能共用") ", 记作" (appl (_ $share $nu) $a $b) ", 如果存在"
    (∈ (&cm $c $c^) $C) ", 使" (∈ $a (&ops $nu (app $body $c))) "且" (∈ $b (&ops $nu (app $body $c^)))
    ". 这里的" $comp "是以" $Name "为键集的组件表. 与" (Ref "def-meet") "相比, 它不要求" $c "与" $c^ "可能提供的键不相交: "
    "隔离之后同一个组件可以在几个作用域中同时运行, 各自提供自己作用域中的键.")
   ((Corollary #:id "cor-scoped")
    "设" $comp "以" $N "为界, 有以" $M "为界的秩, 其中的组件都完整提供. "
    "设" $compS "是由" $comp "和任意" $enter "得到的带作用域的组件表."
    (Ol (Li $compS "满足同样的三条: 以" $N "为界, 有以" $M "为界的秩, 组件都完整提供;")
        (Li "若服务的操作都良好, 并且"
            (&=> (&conj (appl (_ $share $nu) $a $b) (&!= $t_a $t_b)) (appl $RI $a $t_a $b $t_b))
            " (对所有" $nu ", " $a ", " $b ", " $t_a ", " $t_b
            "), 则" $compS "满足假设(H) (" (Ref "def-H") ");")
        (Li "若服务满足相对关系" (&:<=> (appl $R $a $b) (∃ $nu (appl (_ $share $nu) $a $b)))
            "的合流假设 (" (Ref "def-confhyps") "), 则对" $compS "的每个键" (tu0 $nu $chi)
            ", 服务满足相对" (_ $meet (tu0 $nu $chi)) "的合流假设, 其中"
            (_ $meet (tu0 $nu $chi)) "按" $compS "定义."))
    "所以对" $compS ", " (Ref "thm-recovery") "在第2条的服务假设下成立, "
    (Ref "thm-progress") "和" (Ref "thm-termination")
    "成立, " (Ref "thm-spawn") "和" (Ref "thm-dynamic") "在第3条的服务假设下成立; 若" $comp "中的组件还都不spawn, "
    (Ref "thm-control") "和" (Ref "thm-state") "也在第3条的服务假设下成立 (" (Ref "thm-scoped") "的第4条). "
    "其中合流的几个定理只用到秩, 不用秩的上界, 也不用有界.")
   ((proof)
    "第1条是" (Ref "thm-scoped") "的第1至3条. 由" (Ref "thm-scoped") "的第5条, 在" $compS "中"
    (&meet (tu0 $nu $chi) $a $b) "蕴涵" (appl (_ $share $nu) $a $b) ", 由此得第2条; 它还给出"
    (&sube (_ $meet (tu0 $nu $chi)) $R) ", 而" (_ $After $R) "随" $R "增大, 所以相对" $R "的合流假设蕴涵相对"
    (_ $meet (tu0 $nu $chi)) "的合流假设, 这是第3条.")
   (P "推论对独立性的要求比(H)强. (H)只要求可能相遇的操作对撤销独立, 并豁免了可能提供的键相交的组件对, "
      "包括提供键的组件与它自己, 因为这样的两个组件不会同时安装. 隔离之后, 同一个组件可以在几个作用域中同时运行, "
      "它的两个副本操作同一服务名的键, 而这两个键只在标记不同时才分开. 所以豁免不再成立.")
   ((Definition #:id "def-checked")
    "对谓词" (&: $chk (&-> $St $BB)) ", 键" $k ", 状态" (∈ $s $St) "和程序" $P ", 定义"
    (MB (&:= (appl $ProvideChk $chk $k $s $P)
             (Choice0 ((Con $Provide $k $s $P) ", 若" (app $chk $s) "为真")
                      ($P ", 否则"))))
    "它对应Cordis中带可用性检查的" (Code "provide(name, value, check)") ", 检查在提供时对要提供的值求值.")
   ((Lemma #:id "thm-checked")
    "设" $P "的每条路径的长度都不超过" $j ", 则" (appl $ProvideChk $chk $k $s $P)
    "的每条路径的长度都不超过" (&+ $j $1) ". 若" (app $chk $s) "为假时" $P
    "的每条到达" $Done "的路径都对" $k "执行过" $Provide ", 则" (appl $ProvideChk $chk $k $s $P)
    "的每条到达" $Done "的路径都对" $k "执行过" $Provide ".")
   ((proof)
    "按" (app $chk $s) "分情况. 为真时程序是" (Con $Provide $k $s $P) ", 多出的一步本身就提供了" $k
    "; 为假时程序就是" $P ".")
   (P "所以可用性检查是程序自己就能做的判断; 由" (Ref "thm-checked") ", 有界和完整提供在上述条件下保持. "
      "Cordis在通知依赖者时还会对当前的值重新求值检查, 本文不建模这一点.")
   (P "控制层的合流与静态预测要求组件完整提供 (" (Ref "def-total") "); 服务满足合流假设时, 合流不再需要它. 此外还有两种失败是组件自己造成的: "
      "同一个键提供两次 (键冲突), 以及在提供之前操作自己的键 (解析失败). "
      "这三样都可以用一个对程序的语法判断一起排除, 逐个组件检查.")
   ((Definition #:id "def-provok")
    "设" (∈ $c $C) ", " (&sube $S (app $p $c)) ". 程序" $P "在已提供" $S "时" (B "通过检查")
    ", 是指按" $P "的形状:"
    (Ul (Li $Done ": " (&= $S (app $p $c)) ";")
        (Li $Fail ": 总是通过;")
        (Li (Con $Call $k $a $kappa) ": " (∈ $k (&union (app $d $c) $S))
            ", 并且对每个结果" $o ", " (app $kappa $o) "在已提供" $S "时通过检查;")
        (Li (Con $Provide $k $s $P^) ": " (&!in $k $S) ", 并且" $P^ "在已提供" (&union $S (setE $k)) "时通过检查;")
        (Li (Con $Spawn $c^ $P^) ": " $P^ "在已提供" $S "时通过检查."))
    "组件" $c (B "通过检查") ", 是指" (app $body $c) "在已提供" $empty "时通过检查.")
   ((Theorem #:id "thm-provok")
    "设组件表中的组件都通过检查."
    (Ol (Li "每个组件都完整提供, 所以在要求完整提供的定理 (" (Ref "thm-control") ", " (Ref "thm-predict") ", "
            (Ref "thm-fail") ", " (Ref "thm-cloc") ") 中, " (Q "完整提供") "可以换成" (Q "通过检查") ".")
        (Li "在每个可达状态中, 处于" (Loading $P $acc $_) "的fiber的剩余程序" $P
            ", 在已提供" $acc "中" $UProv "项的键时通过检查.")
        (Li "所以在可达状态中, 加载的一步不会解析失败; 以键冲突失败只会发生在" $Spawn
            "步上, 冲突的对象是别的fiber, 与调度有关.")))
   ((proof)
    "第1条: 对检查的定义归纳, 到达" $Done "时" (&= $S (app $p $c)) ". 第2条: 沿执行归纳, " $L-Step
    "只把剩余程序换成通过检查的后段, 提供时把键压进累加器. 第3条: 操作的键若是自己的, 由第2条它已提供; "
    "若是声明的依赖, 由视图解析, 而良构性保证视图中的每次提供都还有绑定, 即使目标已经离开了这个视图. "
    "提供的键不在" $S "中, 由" (Q "提供项唯一") "和" (Q "提供不相交") ", 也不在别的fiber手里.")
   (P "检查对操作的每一种结果量化, 而结果只有在运行时才知道, 所以实际的检查器对程序的有限展开做同样的判断.")
   (H3. "波及范围" #:id "sec-reach")
   (P "前面的定理都在回答整个系统的状态对不对. 合流再强, 也区分不了" (Q "重新加载插件" $P
      "时只重新加载它的依赖者") "和" (Q "先让所有fiber卸载, 再全部重新加载")
      ": 两者到达同一个终态. 区分二者的必须是一条关于过程的定理: 一次改动, 一个坏插件, 影响只到它波及的那一部分为止. "
      "论文把它作为动机和案例研究的结论 (5.3节), 元理论中没有对应的定理. 先看单独一步.")
   ((Lemma #:id "thm-fail-local")
    (B "[失败局部]: ") "设" (app $WF $gamma) "."
    (Ol (Li "加载中的fiber " $n "失败的那一步只改" $n "自己的条目: 不改任何绑定, 不改别的fiber, 也不改任何fiber的目标.")
        (Li $L-Undo "和" $L-Unloaded "不改任何fiber的目标; " $L-RetireChild "只改被请求移除的那个子fiber的目标.")))
   ((proof)
    "第1条: 加载中的fiber从未可见, 没有fiber解析它的提供, 失败时只把它转入Unloading. 第2条: 撤销"
    $UProv "时守卫保证没有已安装的fiber解析这次提供; 目标只读可见性和" (Q "已请求移除") "标记.")
   (P "所以失败只经它请求移除的子fiber, 再沿那些子fiber自己的步, 影响别的fiber. 下面把这一点推到整段执行上.")
   ((Definition #:id "def-cone")
    "设" (∈ (&cm $c $c^) $C) ". 我们称" $c (B "供给") " " $c^ ", 如果" (&!= (&cap (app $p $c) (app $d $c^)) $empty)
    ". 组件集合" $P "的" (B "波及集") " " (&Cone $P) "是包含" $P ", 并且对供给封闭的最小组件集合. "
    "对状态" $gamma_1 "和名字" $n_0 ", " $n_0 "在" $gamma_1 "中的波及集是满足下面三条的最小名字集合:"
    (Ol (Li "含" $n_0 ";")
        (Li "若" $m "属于它, " (∈ $n (&dom (_ $F $1))) ", 并且" (_ $c $m) "或" (_ $c $m)
            "可能经若干次spawn产生的某个组件供给" c_n ", 则" $n "属于它;")
        (Li "若" $m "属于它, " (&= π_n $m) ", 则" $n "属于它."))
    "此外, 不在" (&dom (_ $F $1)) "中的名字, 即执行中新建的fiber, 都算在波及集内.")
   (P "波及集按组件表静态计算, 只读" $gamma_1 "的fiber表, 与守卫和调度无关. 第2条按" (Q "可能提供")
      "传递, 而不是按" (Q "提供的内容变了") "传递: 提供者重新加载后编号一定是新的, 依赖者一定要重新加载, "
      "即使新的提供" $simeq "旧的.")
   ((Theorem #:id "thm-reach")
    (B "[一次输入的波及范围]: ") "设" $gamma_0 "可达且稳定 (对组件表没有要求). 对某个fiber " $n_0 "施加一个输入 "
    (Lab $O-Insert $c) " (这时" $n_0 "是新fiber的名字), " (Lab $O-Dispose $n_0) ", " (Lab $O-Restart $n_0) "或"
    (Lab $O-Reset $n_0) ", 得到" $gamma_1 ", 再只走生命周期步得到" $gamma ". 设" $n "不在" $n_0 "在" $gamma_1 "中的波及集内."
    (Ol (Li (&= (app $F $n) (app (_ $F $0) $n)) ", " $n "的目标与它在" $gamma_0
            "中的目标相同, 并且没有生命周期规则对" $n "可用. 即波及集外的fiber不走步, 原本Active的保持原来的视图.")
        (Li "若" (&= (app (_ $B $1) $k) (tupa0 $iota $q $_)) ", 而" $q "不在波及集内, 则"
            (&= (app $B $k) (tupa0 $iota $q $_)) ".")
        (Li "若波及集中没有fiber的组件, 也没有它们可能经spawn产生的组件, 声明或可能提供" $k ", 则"
            (&= (app $B $k) (app (_ $B $1) $k)) ", 连服务状态也不变.")
        (Li "波及集外的fiber对终止度量 (" (Ref "thm-termination") ") 的贡献不变.")))
   ((proof)
    "沿执行保持一条不变式: 波及集外的fiber的条目不变; 它们声明的键, 绑定的编号与提供者不变, 提供者也在波及集外; "
    $gamma_1 "中已有的fiber组件不变; 新建的fiber都由波及集内的fiber经spawn传下来. "
    "波及集内的fiber走一步, 只改它自己的组件可能提供的键, 而依赖这些键的fiber由第2条在波及集内; "
    "它只请求移除自己的子fiber, 而波及集内fiber的子fiber也在波及集内. 由此波及集外的fiber看到的目标不变, "
    "而一个稳定的fiber在目标不变时没有规则可用: 它处于Inactive, 或处于Active且目标等于视图. "
    "第3条再带上" (Ref "thm-moves") "的整段版本; 第4条: 度量只读fiber自己的条目和目标.")
   (P "第4条与" (Ref "thm-termination") "的证明合起来说: 每一步都降低走步的fiber所在那一层的度量, "
      "而走步的fiber都在波及集内, 所以执行的长度只由波及集支付. 这是度量形式的; 按步数的界见" (Ref "thm-cost") ". "
      "定理还有两个推广. 执行中可以夹着" $O-React ": 每次反应按一次输入计, 它的波及集从声明了处理组件 (或它可能spawn产生的组件) 可能提供的键的fiber出发, 再按第2, 3条封闭; "
      "做出反应的fiber本身不进波及集, 它仍是Active, 视图不变, 只是累加器顶上多了一项. "
      "执行中也可以夹着别的编排输入, 起点也可以不稳定: 这时把所有输入的作用对象, 以及起点上不稳定的fiber, 都当作波及集的起点.")
   ((Theorem #:id "thm-cost")
    (B "[步数的界]: ") "设组件表以" $N "为界, " (&<= $N $A) ". 记"
    (&= $W (&+ (: $3 $N) $4)) ", 即一个加载周期的步数上界: " $L-Begin ", 至多" $N "个效应步和结束加载的一步, "
    "转向或离开, 至多" (: $2 $N) "个撤销步, " $L-Unloaded "; 它就是" (Ref "thm-termination") "证明中的常数" $D "."
    (Ol (Li (B "按fiber") ": 设没有组件在自己之上 (即没有" (&prec $c $c) "), " $gamma "可达, fiber " $n "的累加器长度不超过" $A ". 则从" $gamma
            "出发的任何生命周期执行中, " $n "走的步数不超过"
            (MB (&+ (: $W (@ (&+ (app $V $n) $2))) (: $2 (@ (&- $A $N)))) ",")
            "其中" (app $V $n) "是执行中" $n "的目标改变的步数. " (app $V $n)
            "又不超过它的前驱 (它所依赖的提供者与它的父fiber) 走的步数, 所以没有前驱的fiber得到常数界.")
        (Li (B "按秩") ": 设" $r "是秩, " $gamma_0 "可达且稳定, 施加一个输入得到" $gamma_1 ". 设名字的列表" $Z "包含"
            $gamma_1 "中波及集里的全部fiber, 它们的累加器长度都不超过" $A ", 它们的组件以及经spawn从这些组件可达的组件, 秩都小于"
            $M ". 记" (app $c $i) "为" $Z "中秩为" $i "的fiber的个数, " (&= $K (&+ (: $2 $A) (: (Mn "6") $N) (Mn "24"))) ", 并令"
            (MB (&cm (&= (app $T $0) $0)
                     (&= (app $T (&+ $i $1))
                         (&+ (app $T $i) (: $K (app $c $i))
                             (: (app $T $i) $K (@ (&+ (app $c $i) (app $T $i))))))) ".")
            "则从" $gamma_1 "出发的任何生命周期执行, 步数不超过" (app $T $M) ".")))
   ((proof)
    "第1条: 给" $n "一个势, 即目标下一次改变之前" $n "还可能走的步数, 外加" $L-Remove "的一步. 一个周期在"
    $L-Begin "时整个记账, 包括它将压入的项的撤销. " $n "自己走一步, 势至少降1; 别的fiber走一步, 只在" $n
    "的目标改变时抬高它, 至多" $W "; 势始终不超过" (&+ (: $2 $W) (: $2 (@ (&- $A $N)))) ". "
    "多出的一个周期和" (: $2 (@ (&- $A $N))) "付的是起点: " $n "可能在周期中间, 累加器至多" $A
    "项 (" $O-React "会压入" $USpawn "), 要先卸载再重新加载. "
    "第2条: 把" (Ref "thm-termination") "的字典序度量按秩拆开计数. 一步在走步的fiber的秩上降低度量, "
    "在更高的秩上可以抬高度量, 因为目标跟着变的依赖者, 新建的子fiber都可以有许多; 秩" $i
    "上能被抬高的总量由" (app $c $i) "和更低各层的步数" (app $T $i) "界定.")
   (P "第1条是论文定理73的形式, 只是常数更大: 已对着变了的目标加载了" $N "个spawn的fiber, 不再有目标变化时, "
      "仍可转向, 卸载, 重新开始, 加载后失败, 再卸载, 所以一个周期不够. "
      "第2条的界只依赖" $N ", " $M ", " $A "和波及集中各秩的fiber个数, 与波及集外有多少fiber无关. "
      "这里的" $M "只需界住波及集中的组件经spawn可达的那些组件的秩, 不必是整张组件表的秩的界: "
      "能到达的秩只有这些. 所以波及集只在秩0且不spawn时取" (&= $M $1) "即可, 表再高也不影响界; "
      "反过来, " $M "每大1, 界至少平方一次.")
   (P "静态的波及集偏大: 只声明了某个键, 而这个键实际上没有被提供的组件, 它的依赖者也算在内. "
      "下面的实际波及集从状态的绑定读出, 它在重启时是紧的.")
   ((Definition #:id "def-conea")
    "设" $gamma_0 "是状态, " (∈ $n_0 (&dom (_ $F $0))) ". " $n_0 "在" $gamma_0 "中的" (B "实际波及集")
    " " (&ConeA $n_0) "是满足下面三条的最小名字集合: 含" $n_0 "; 若" $m "属于它, " $n "声明的某个键" $k "满足"
    (&= (app (_ $B $0) $k) (tupa0 $_ $m $_)) ", 则" $n "属于它; 若" $m "属于它, " (&= π_n $m) ", 则" $n "属于它.")
   ((Theorem #:id "thm-tight")
    (B "[紧性]: ") "设" $prec "没有无限上升链, " $gamma_0 "可达, " (&ConeA $n_0) "中的fiber在" $gamma_0 "中都稳定, "
    (Step $gamma_0 (Lab $O-Restart $n_0) $gamma_1) " (换成" $O-Dispose "同样成立). 设" (∈ $n (&ConeA $n_0)) "在" $gamma_0 "中处于Active. 则从" $gamma_1 "出发, 只走生命周期步 (也可以夹着"
    $O-React ") 到达静止状态的任何执行, 都会改变" $n "的条目. " (&ConeA $n_0) "包含于静态的波及集.")
   ((proof)
    "对" (&ConeA $n_0) "归纳. 依赖者若始终不动, 它仍解析着提供者的提供, 守卫" $held "拦下提供者的每一个撤销, "
    "提供者卸载不完; 子fiber若始终不动, 父fiber既不能请求移除它, 也不能在它还在时撤销spawn项. "
    "而静止状态是稳定的 (" (Ref "thm-progress") "), 卸载中或已请求移除的fiber不稳定, 所以提供者 (父fiber) 从没离开, "
    "也始终不动, 与归纳假设矛盾. 反应只在Active的fiber的累加器顶上压一项, 不让已经离开的提供者回到原样.")
   (P "这里守卫是证明的关键: 它让波及集先自上而下卸载完, 提供者才重新加载. 静态与实际的波及集之差, "
      "恰好是" (Q "可能提供") "与" (Q "被绑定") "之差.")
   (P "合流说的是终点; 过程上, 用户还关心一次改动让一个fiber重新加载几次. 理想的回答是至多一次: "
      "先自上而下拆掉, 再自下而上建起来.")
   ((Theorem #:id "thm-once")
    (B "[至多重新开始一次]: ") "设组件表有秩; 第2, 4条另设秩有上界. 在下面每种情形中, 执行里每个fiber名至多走一次" $L-Begin ":"
    (Ol (Li "组件都不spawn, " $gamma_0 "可达且稳定, 对它施加一个输入 (" $O-Insert ", " $O-Dispose ", "
            $O-Restart ", " $O-Reset ", 或者一次" $O-React "), 之后的任何生命周期执行, 允许失败;")
        (Li "组件都不spawn, 从任何可达状态出发, 第一次" $L-Begin "只在没有别的生命周期步可走时发生的生命周期执行 ("
            (Q "先拆后建") "); 这样的执行总能走到静止;")
        (Li "组件都不spawn, 从任何可达状态出发, 按秩调度的生命周期执行: fiber只在秩比它低的fiber都没有生命周期步可走时"
            $L-Begin ";")
        (Li "可以spawn, 从任何可达状态出发, " (B "耐心") "的生命周期执行: 每次" $L-Begin
            "都只在没有别的生命周期步可走时发生; 这样的执行总能走到静止;")
        (Li "可以spawn, 同第1条的单个输入, 执行" (B "安全") ": 加载失败的fiber不持有" $USpawn
            "项, 即回卷时没有子fiber要请求移除. 没有加载失败的执行都安全.")))
   ((proof)
    "第1条以输入作用的fiber " $n_0 "自己的" $L-Begin "为界分两段. 之前是下行段: 没有fiber在加载, 没有fiber变为Active, "
    "可见的绑定只减不增. 一个在下行的fiber (卸载中, Active而失去了目标, 或已请求移除) 总有一个秩更低的原因: "
    $n_0 "或另一个在下行的fiber, 它仍持有对前者的撤销项. " $n_0 "回到Inactive时累加器为空, 沿秩归纳, "
    "这时没有别的fiber在下行, 所以" $n_0 "开始加载时其余部分都已稳定. 之后是上行段: 每个Active或Loading的fiber的目标都等于它的视图, "
    $L-Leave "和" $L-Divert "都不可用, Active的提供者走不了步, 可见的绑定一直可见; 加载失败只会停在带错误的Inactive, "
    "不会回到可以开始的" (Inactive $ok) ". 所以开始过的fiber不会再开始. "
    "第2条: 先拆的那一段停下时, 没有fiber在加载或卸载, Active的都与目标一致, 这正是上行段的不变式. "
    "第3条: 按秩调度的fiber开始时, 它解析到的提供者都是Active, 目标等于视图, 并且它们的提供者也是这样; "
    "这样的fiber没有生命周期步, 别的fiber的步也不改动它们. "
    "第4条: 耐心的执行开始一个fiber时没有别的步可走, 所以与第2条一样; 此后这个fiber加载期间一直有自己的步可走, "
    "谁也不能开始, 它spawn出的子fiber只能空闲着, 它若失败, 请求移除的也只是这些空闲的子fiber, 所以可见的绑定不会减少. "
    "第5条: 下行段本来不需要无spawn; 上行段里加载失败的fiber由安全性不持有子fiber, 回卷时不请求移除任何fiber, "
    "所以可见的绑定只增不减.")
   ((Example #:id "ex-twice")
    "下面三个执行中都有fiber开始两次, 说明" (Ref "thm-once") "的条件不能随意去掉."
    (Ol (Li (B "两个输入") ". " $E "提供" $k_0 ", " $A "依赖" $k_0 "并提供" $k_1 ", " $D "依赖" $k_1
            ", 都没有操作, 不spawn. 稳定的起点中" $E ", " $A "为Active. 先插入" $D ", 还没稳定就重启" $E ". "
            $A "的目标已是" $bottom ", 但走" $L-Leave "之前它仍是Active, 所以" $D "可以对着它开始加载; "
            $A "随后离开, " $D "只能转向, 等" $E ", " $A "重新加载后再开始一次. 若" $A "先离开, " $D
            "只开始一次. 两种调度到达同一个终态. 这个执行不是先拆后建, 也不按秩.")
        (Li (B "spawn之后失败") ". " $A "依次spawn " $G "和" $P ", 然后失败; " $G "提供" $j "; " $Y
            "依赖" $j ", spawn一个" $P "; " $P "提供" $k "; " $D "依赖" $k ". 起点中只有" $Y "和" $D
            ", 都在等. 输入是插入" $A ". " $G ", " $P "加载完, " $D "对着" $P "开始, " $Y "对着" $G "开始; "
            $A "失败, 回卷时先请求移除" $P ", " $D "离开; " $Y "随后spawn的新" $P "加载完, " $D
            "第二次开始. 单个输入, 但组件spawn, 执行不安全, 也不耐心.")
        (Li (B "按秩, 含spawn") ". " $X "提供" $x "并spawn一个" $P ", " $P "提供" $k ", " $D "依赖" $k
            ", " $R "依赖" $x ". 起点中" $X ", 它的子fiber " $P ", " $R "都是Active. 插入" $D ", 再重启" $X
            ". " $R "还解析着" $x ", 守卫拦住了" $X "; " $P "还是Active, 于是秩比" $R "低的" $D "先开始. "
            $R "离开后" $X "请求移除" $P ", " $D "离开, " $X "重新加载, spawn新的" $P ", " $D
            "第二次开始. 每一步都是可走的fiber中秩最低的那个走的. 缺口是被拦住的父fiber: 它此刻没有步, "
            "却会在之后拿走一个秩比正在开始的fiber还低的子fiber.")))
   (P "第2个执行说明, 无spawn时上行段的论证靠的是: 加载中的fiber失败不会拿走任何可见的东西, 因为它的提供要到Active才可见; "
      "有了spawn, 它的子fiber可以在它加载期间就Active. 第3个执行违反" (Ref "thm-once")
      "第3条的条件 (组件不spawn), 起点上也有" $USpawn "项. "
      "只违反这一条也不行, 所以它去不掉: 第2个执行的步也可以按秩调度的次序走, 它的起点没有" $USpawn "项, " $D "照样开始两次. "
      "Cordis没有全局的调度器, fiber的依赖一旦全部可解析就开始加载, 所以对它能直接用的只有第1条与第5条.")
   (P "在终态这一层, 波及范围可以用静态预测 (" (Ref "thm-predict") ") 陈述. 对组件的列表" $L ", " $L^
      "和组件集合" $P ", 我们称" $L "与" $L^ (B "在" $P "之外一致") ", 如果不在" $P "中的组件在" $L
      "中出现当且仅当在" $L^ "中出现.")
   ((Theorem #:id "thm-mono")
    (B "[插件集合上的单调与框架]: ")
    (Ol (Li (B "单调") ": 若" $L "的每个组件都在" $L^ "中, 则" (&predict $L $c) "蕴涵" (&predict $L^ $c)
            ". 所以加入组件只会打开预测, 移除组件只会关掉预测. 有冲突时也成立.")
        (Li (B "框架") ": 若" $L "与" $L^ "在" $P "之外一致, 且" (&!in $c (&Cone $P)) ", 则"
            (&= (&predict $L $c) (&predict $L^ $c)) ". 特别地, 加入或移除一组组件, 不改变它们的波及集之外的预测.")
        (Li (B "精确") ": 设" $L "中每个键至多有一个组件可能提供它, " (&!in $c $P) ", " (&predict $L $c)
            ". 则从" $L "中移除" $P "的组件后" $c "的预测变为假, 当且仅当" $c "在" $P "沿" $L "中组件的供给所到达的波及集内.")
        (Li (B "在状态上") ": 设组件表有秩, 组件完整提供. 设" $gamma ", " $gamma^
            "可达, 稳定, 没有失败的fiber, 两者的fiber的组件在" $P "之外一致. 则对组件相同, 不在"
            (&Cone $P) "中的fiber " $n ", " (^ $n $prime) ", " $n "在" $gamma "中处于Active当且仅当"
            (^ $n $prime) "在" $gamma^ "中处于Active.")))
   ((proof)
    "第1条: 对递归深度归纳; 规则中的全称量词只跑过组件自己声明的键, 所以它是正程序. "
    "第2条: 对深度归纳, 预测" $c "只读供给" $c "的组件的预测, 它们也不在" (&Cone $P) "中. "
    "第3条: 波及集内的组件声明的某个键只有一个提供者, 它或被移除, 或自己被关掉. 第4条: 由第2条和" (Ref "thm-predict") ".")
   (P "失败也是一种改动. 论文4.4节说, 一个fiber在一种调度下失败, 在另一种调度下完成时, "
      "两个静止状态只在这个fiber的生命周期状态上不同. 这说得太窄: 它提供的键在前者不可见, 它的依赖者在两边的状态也不同. "
      "下面的定理给出精确的范围: 失败的fiber像从未插入过一样被略去.")
   ((Theorem #:id "thm-fail")
    (B "[失败等于缺席]: ") "设组件完整提供, 组件表有秩 (第4条不需要秩). 设" $gamma "可达且稳定 (可以有失败的fiber), 记"
    (app $live $gamma) "为" $gamma "中没有失败的fiber的组件的列表."
    (Ol (Li "对没有失败的fiber " $n ", " $n "处于Active当且仅当" (&predict (app $live $gamma) c_n) ".")
        (Li "设" $gamma^ "可达, 稳定, 没有失败的fiber, 它的fiber的组件恰是" (app $live $gamma)
            "中的组件. 则" $gamma "中没有失败的fiber与" $gamma^ "中组件相同的fiber同时处于Active或同时不处于Active. "
            "即含失败的终态与去掉失败的根的静态组装在活跃与否上一致.")
        (Li "设" $gamma ", " $gamma^ "都可达且稳定, fiber的组件相同, 记" $P "为在其中某一边失败的fiber的组件. "
            "则在" (&Cone $P) "之外, 两边都没有失败的fiber, 并且组件相同的fiber同时处于Active或同时不处于Active.")
        (Li "若" $n "声明的某个键只可能由失败的fiber提供, 则" $n "不处于Active.")))
   ((proof)
    "第1条: 沿秩归纳, 同" (Ref "thm-predict") ", 只是失败的fiber不提供任何键, 也不在" (app $live $gamma)
    "中. 第2条由第1条和" (Ref "thm-predict") "; 第3条由第1条和" (Ref "thm-mono") "第2条; "
    "第4条: 稳定时Active的fiber声明的键都由Active的fiber提供.")
   (P "定理只讲稳定状态, 所以不论失败从何而来都成立. 它只覆盖活跃与否, 没有覆盖绑定与服务状态. "
      "它的前提是全局的: 表里一个从未插入的自环组件就让秩不存在; 只对一个组件集合要求的版本见" (Ref "sec-local") ".")
   (P "失败等于缺席还说明了用户期待的另一件事: 原因消失以后, 插件自己恢复.")
   ((Theorem #:id "thm-recover")
    (B "[原因消失后自动恢复]: ") "设" $gamma "是编排与生命周期交错的执行 (" (Ref "thm-dynamic")
    ") 从初始状态到达的状态, 第" $i "次插入取得的名字是" $n ", 执行中没有请求移除它."
    (Ol (Li $n "仍在" $gamma "中, 组件与插入时相同, 没有被请求移除.")
        (Li "设" $gamma "稳定, " $n "没有失败. 则" $n "处于Active当且仅当它声明的每个键" $k "都有"
            (&!= (&visible $k) $bottom) " (" (Ref "def-visible") ").")
        (Li "再设组件表有秩, 组件完整提供. 则" $n "处于Active当且仅当" (&predict (app $live $gamma) c_n) ".")
        (Li "失败的根不会自己重试: 设" (&= θ_n (Inactive $xi)) ", 则在之后不含重置" $n "的输入的执行中, " $n
            "一直停在" (Inactive $xi) ".")))
   ((proof)
    "第1条: 编排执行记着每次插入取得的名字; 没有移除请求时, 这个名字上的fiber一直在, 组件不变. "
    "第2条: 稳定时没有失败的fiber若不处于Active, 它的目标是" $bottom ", 由" (Ref "def-target")
    "只能是某个依赖不可见; 反过来, 依赖都可见而不处于Active的fiber还有步可走. 不需要秩, 也不需要组件表有界或完整提供. "
    "第3条: 由第1条和" (Ref "thm-fail") "第1条. 第4条: 逐条检查规则, 能让fiber离开" (Inactive $xi) "的只有"
    $O-Reset "; " $L-Remove "要求已被请求移除, 而没有移除请求的根不会被标记.")
   (P "第3条是说, 是否运行只取决于现在装着哪些没有失败的插件; 哪些插件失败, 与之前发生过什么有关. 所以缺的提供者装上了, "
      "失败的提供者重置了, 下一个稳定状态里依赖者就在运行, 用户不必重装它. 第4条是这条承诺的边界: "
      "核心演算不重试失败, 重试是编排输入, 可以由监督者发出 (笔记1). 错误处理的演算 (笔记3) "
      "把失败连同它遇到的视图一起记下, 视图变了就清除并重试, 所以在那里因依赖而起的失败也会自己恢复.")
   (P "例如插件A声明键0, 提供键1, 插件B声明键1. 只装A和B时, 两者都停下, B的原因链是"
      (Q "B等键1, 键1由A提供; A等键0, 没有插件提供") ". 再装上提供键0的插件, 不碰A和B, "
      "下一个稳定状态里B就在运行, 还是原来那个fiber.")
   (H3. "局部保证" #:id "sec-local")
   (P "活性与合流的定理都要求整张组件表有秩 (终止还要求秩有上界), 控制层的合流与预测还要求完整提供. 一个无关的插件违反这些前提, 它们就对其余插件什么也说不出. "
      "本节把保证缩小到一个组件集合" $U "上, 只对" $U "提出要求, " $U
      "之外的组件可以失败, 卡在加载, 无界, 不完整提供, 也没有秩. 合流, 活性与恢复各有这样的版本 ("
      (Ref "thm-cloc") ", " (Ref "thm-liveloc") ", " (Ref "thm-recloc") "), 最后是插件集合增长时的增量检查 ("
      (Ref "thm-open") "). 对" $U "的要求都是下面几种封闭性.")
   ((Definition #:id "def-closed")
    "设" $U "是组件的集合. 我们称"
    (Ul (Li $U (B "对提供者封闭") ", 如果" $U "的组件所依赖的键的可能提供者都在" $U "中;")
        (Li $U (B "对共同提供者封闭") ", 如果与" $U "的组件可能提供同一个键的组件都在" $U "中;")
        (Li $U (B "对spawn双向封闭") ", 如果" $U "的组件可能spawn的组件在" $U "中, "
            $U "外的组件可能spawn的组件在" $U "外.")))
   ((Theorem #:id "thm-cloc")
    (B "[按闭包的保证]: ") "设" $U "对提供者封闭, " $U "中提供者的秩低于依赖者, " $U "的组件完整提供."
    (Ol (Li (B "活跃") ": 设" $gamma ", " $gamma^ "可达, " $U "的fiber在两边都稳定且没有失败, " $U
            "的组件在两边出现的相同. 则" $U "的每个fiber在两边同时处于Active或同时不处于Active; "
            "只可能由" $U "的组件提供的键, 在一边有绑定当且仅当在另一边有, 拥有者是同一组件的fiber.")
        (Li (B "失败") ": 允许" $U "的fiber失败时, " (Ref "thm-fail") "的四条对" $U
            "的fiber成立, 其中的前提 (秩, 完整提供, 稳定) 只对" $U "要求. " (Ref "thm-fail") "是" $U "取全体组件的特例.")
        (Li (B "服务状态") ": 再设" $U "对共同提供者封闭, 对spawn双向封闭, 并且在" $U
            "提供的键上可能做操作的组件都在" $U "中. 设服务满足合流假设 (" (Ref "def-confhyps")
            "), 但其中对单个操作的三条只对" $U "的组件体里出现的操作要求, 可能相遇的操作对只对" $U
            "的两个组件要求. 设两次执行从初始状态出发, 接受根编排输入, 两个输入可以不同, 只要投影到" $U
            "上 (见证明) 留下的组件按插入次序排成的序列相同. 设终态在" $U
            "及其上方 (依赖" $U "的外部组件, 它们可能spawn的组件, 依次往上) 的fiber上静止, 这些组件有秩, 并且"
            $U "的fiber没有失败. 则两个终态在" $U "上一致: " $U "的fiber按规范名一一对应, 组件与活跃与否相同, "
            "它们拥有的绑定一致, 绑定下的服务状态" $simeq ". 执行中也可以有" $O-React ", 只要" $U
            "中规范名相同的fiber留下相同的反应.")))
   ((proof)
    "第1, 2条沿" $U "内的秩归纳, 同" (Ref "thm-predict") "和" (Ref "thm-fail") ": 稳定时" $U
    "的fiber是否Active只读它所依赖的键的提供者, 它们都在" $U "中. 完整提供只在fiber开始加载时用到, "
    "所以它对可达状态给出" (Q "Active的fiber持有它提供的每个键的提供项") ". "
    "第3条用投影: 每个状态只保留" $U "的fiber, 它们拥有的绑定, 计数器与日志, 组件表中" $U
    "外的组件换成什么都不做的组件. " $U "的fiber走一步, 投影也走一步: 去掉外部依赖者后守卫只会更松, "
    $U "的fiber读写的键都只由" $U "提供. " $U "外的fiber走一步, 投影只是计数器变大. " $U
    "外的插入在投影里记作插入后立刻处置并移除, 对" $U "外的根的输入丢掉. 这样投影后的执行满足"
    (Ref "thm-dynamic") "的前提. 终态中" $U "的fiber稳定, 由" (Ref "thm-progress") "的证明局部化得到: 它的归纳本来就只往上看.")
   (P "第3条要求在" $U "提供的键上可能做操作的组件都在" $U "中, 原因是" $U
      "外的插件可以在一次执行中成功, 在另一次中失败. 成功时它在这些键上的操作留在终态里, 失败时随卸载被撤销, "
      $U "提供的键的服务状态于是两边不同. 只读这些键, 不做操作的外部依赖者不必进" $U
      ", 它们只通过守卫推迟" $U "的卸载. 失败仍要单独假设没有, 因为它取决于操作的结果, 不取决于调度.")
   ((Theorem #:id "thm-liveloc")
    (B "[按闭包的活性]: ") "设" $U "对提供者, 共同提供者封闭, 对spawn双向封闭, " $U "的组件有界, " $U "内有以某个" $M "为界的秩."
    (Ol (Li "在任何生命周期执行中 (可以无限), " $U "的fiber只走有限步. 不需要公平性, " $U "外的fiber可以一直走.")
        (Li "设组件集合" $P "向上封闭 (依赖" $P "的组件可能提供的键的组件, " $P "的组件可能spawn的组件都在" $P
            "中), 并且" $prec "在" $P "上没有无限上升链. 则在可达状态中, " $P "的fiber都稳定, 或者某个" $P
            "的fiber有生命周期规则可用.")
        (Li "设" $U "也向上封闭. 在对" $U "公平的调度下 (" $U "的某个fiber有规则可用时, 之后总有" $U
            "的某个fiber走一步; 按动作的弱公平蕴涵它), " $U "的fiber最终都稳定, 并且此后一直稳定, 不论" $U "外怎样运行.")))
   ((proof)
    "第1条: 取" (Ref "def-measure") "的度量在投影上的值. " $U "的fiber走一步, 度量下降; " $U
    "外的fiber走一步, 投影只在绑定的值上变, 度量不读这些值. 第2条就是" (Ref "thm-progress") "的局部化. "
    "第3条: 由第1条, 只需" $U "外的一步不关掉" $U "中已经可用的规则, 也不破坏" $U "的稳定: " $U
    "的fiber的规则只读它自己, 它的目标 (只看" $U "的键), 依赖它的提供的fiber和它的子fiber, 它们都在" $U "中.")
   (P "第2条比" (Q "只看" $U) "宽: " $U "的提供者卸载时要等依赖它的外部fiber先离开, 而那个fiber的撤销又可能等它自己的依赖者, "
      "这条链一直往上, 所以要把整个上方算进" $P ". 第3条的两个方向的封闭合起来, 意味着" $U
      "与外部之间没有依赖或spawn的关系, 只共享名字计数器; 第2条所说的外部依赖者阻塞" $U "的情形, 第3条没有覆盖. "
      "外部依赖者的退路在演算里都有界 (" $L-Divert "只要求目标与视图不同), 所以预期按动作的弱公平仍然够用, 但这一点没有证明. "
      "第1条中" $U "内秩的上界去不掉 (全局的终止也要它): 设组件" $i "只spawn组件"
      (&+ $i $1) ", " $U "取全体组件, 则其余前提都满足, 组件" $i "的秩取" $i "即可, 但这张表上没有有上界的秩. "
      "插入组件0之后, " $U "的fiber可以一个接一个地开始, spawn下一个, 永不停止.")
   ((Theorem #:id "thm-recloc")
    (B "[按fiber的恢复]: ") "设fiber " $n "的组件为" $c ", 可判定的键集" $X "包含" $c
    "可能做操作的每个键. 设" $X "中的键上任何组件可能做的操作都良好; " $c "的操作与提供的键和"
    $c "不相交的组件在同一个键上的操作, 令牌不同时撤销独立, 但" $c "依赖该键而对方提供该键的操作对除外. "
    "设执行从初始状态到达" $gamma ", " $n "在" $gamma "中存在且未安装. 则" (Ref "thm-sum-recovery")
    "的结论对" $n "成立, 并且对" $X "之外的键" $k ", " (app (&store $gamma) $k) "与" (app $shadow $k)
    "逐字相等, 不只是" $simeq ". " $n "已被移除时, 只要" $n "在执行中某个时刻以组件" $c "出现过, 结论照样成立.")
   (P "这把" (Ref "thm-sum-recovery") "对整个服务的要求收窄到" $n "碰得到的键, 并把" (Ref "thm-recdep")
      "的例外合并进来. " $X "之外逐字相等的原因是" $n "从不在那里做操作, 撤回它的贡献不会在那里造成差别. "
      "撤销项随执行变化, 这里取它的静态上界, 即" $c "可能操作的键.")
   (P "最后是插件集合增长时的检查. 对组件的列表" $L ", 称" $L (B "通过检查") ", 如果其中的组件都完整提供 ("
      (Ref "thm-provok") "中逐个组件的检查), 在" $L "内有秩, 并且" $L "中两个组件可能相遇的操作对都在" $G "内. "
      "称列表" $P (B "相容于") $S ", 如果" $S "的组件既不依赖" $P "的新组件可能提供的键, 也不由它们spawn, 并且"
      $S "与" $P "的组件在同一个键上的操作对都在" $G "内.")
   ((Theorem #:id "thm-open")
    (B "[开放世界的检查]: ") "设服务相对" $G "可合流."
    (Ol (Li (B "相对化") ": 设" $L "通过检查, 对spawn与反应封闭. 则只插入" $L "的组件的执行满足"
            (Ref "thm-sum-confluence") "的结论, 与组件表中其余的组件无关.")
        (Li (B "链接") ": 设" $S ", " $P "都通过检查, " $P "相容于" $S ". 则" $S "与" $P "拼接成的列表通过检查.")
        (Li (B "增量") ": 设拼接成的列表通过检查. 先插入" $S ", 等它静止, 再插入" $P
            ", 与一次插入两者再等它静止, 若都到达干净的状态, 则终态一致.")))
   ((proof)
    "第1条: 把" $L "外的组件换成什么都不做的组件, 只插入" $L "的组件的执行在两张表下相同. "
    "第2条: 秩取" $S "的秩, " $P "的新组件整体放在" $S "之上; 相容性给出跨两边的相遇受控. "
    "第3条: 两者是同一串输入的两个执行, 差别只在生命周期步落在插入之间的哪里, 由" (Ref "thm-sum-confluence") ".")
   (P "这是Cardelli的程序片段链接 (POPL 1997) 的形状: 两边各自通过, 接口相容, 合起来就通过. 相容性只涉及" $P
      "碰到的键, 所以检查可以增量地做. 提供不相交不必进相容性: 根的冲突插入被" $O-Insert
      "拒绝, spawn的冲突是失败, 由" (Ref "thm-sum-confluence") "的前提排除. "
      "拼接后的组装在" $P "的波及集之外等于" $S "的组装, 就是" (Ref "thm-mono") "的第4条.")
   (H3. "可替换性与迁移" #:id "sec-subst")
   (P "用户换掉一个插件的实现, 只要新实现与旧实现做同样的事, 其余插件就不该察觉. "
      "安全, 活性, 恢复与合流都只谈一张组件表, 回答不了这个问题. 下面比较两张组件表. 它们用同一套组件名, "
      "所以spawn与反应的目标按名字对应. 观察者比较服务状态所用的关系按键给出.")
   ((Definition #:id "def-subst")
    "设对每个键" $k ", " (_ $R $k) "是服务状态上的关系, " (_ $O $k) "是操作结果上的关系. 我们称两个操作在" $k
    "上" (B "相关") ", 如果在" (_ $R $k) "相关的状态上, 它们同时失败, 或者同时成功, 后继状态相关, "
    "逆把相关的状态映到相关的状态, 结果在" (_ $O $k) "下相关. 两个程序" (B "相关")
    ", 如果形状相同, 对应的操作相关, 续延在相关的结果上相关, 提供的初始状态相关, spawn的组件名相同. "
    "两个组件" (B "相关") ", 如果依赖, 提供与处理器列表相同, 程序体相关; 两张组件表" (B "逐行相关")
    ", 如果同名的组件都相关. 称键" $k (B "公共") ", 如果" (_ $R $k) "自反, " (_ $O $k)
    "相关的结果相等, 并且每个操作在" $k "上与自身相关.")
   ((Theorem #:id "thm-subst")
    (B "[可替换性]: ") "设组件表" $comp "与" (^ $comp $prime) "逐行相关."
    (Ol (Li (B "同步") ": 从初始状态出发, 两张表接受相同的标签序列, 每一步都到达相关的状态: 计数器相同, "
            "fiber的组件, 父fiber, 生命周期形状与视图相同, 绑定的编号与拥有者相同, 服务状态在" (_ $R $k)
            "下相关. 相关的状态同时静止, 同时稳定, 同时有失败的fiber. 公共键上的服务状态对任何观察者不可区分 ("
            (Ref "sec-observe") "). 只换一行时, 前提就是换上的行与原来的相关, 其余各行只碰公共键.")
        (Li (B "中途换表") ": 设" $comp "与自身相关. 在" $comp "下走过任意一段历史之后, 接着在" $comp
            "下走, 与换到" (^ $comp $prime) "下走, 到达相关的状态. 在途的段落走完旧的续延, 新的段落用新的程序体.")
        (Li (B "跳过私有步") ": 把程序的相关放宽, 允许一侧多做下面几种步: 在本次加载中自己提供过, 并且不依赖的键上的不失败的操作; "
            "紧接在同一个键上的操作之前的一次纯读取; 只有这一侧提供的私有键上的提供与操作. "
            "被跳过的操作及其逆都要保持关系, 相关的操作对任意两个令牌都要相关. "
            "则左表的每个执行对应右表的一个执行: 右表补走若干被跳过的步或它们的撤销, 名字经一个部分双射对应, 终态相关; "
            "去掉全部" $L-Step "与" $L-Undo "之后, 其余标签逐个对应. 反方向也成立. 左边以静止结束时, 右边也有一个以静止结束的对应执行.")
        (Li (B "搬前提") ": 第3条中只换一行时, 秩原样搬到新表. 设涉及新行的可能相遇的操作对在" $G "内, 并且新侧的每个结果都与旧侧的某个结果相关. "
            "若旧表满足" (Ref "thm-summary") "的前提, 新表就有活性, 恢复与合流.")
        (Li (B "搬结论") ": 第3条中, 不检查新行. 若旧表满足活性的前提, 新表可达的静止状态都是稳定的; "
            "若旧表满足合流的前提, 新表从同样的输入出发, 以静止且没有失败的fiber结束的两次执行, "
            "在两边都绑定的键上一致, 服务状态对观察者不可区分.")))
   ((proof)
    "第1条: 对规则逐条验证一步保持关系, 包括spawn, 反应与编排输入, 再对标签序列归纳. "
    "第2条: 可达状态与自身相关, 再用第1条. "
    "第3条是Leroy的star图: 左边走一步, 右边先补走若干内部步, 再走一个对应的标签, 或者不走. "
    "被跳过的操作只在一侧取令牌, 此后两侧的名字全部错开, 所以关系带一个只增不减的部分双射; "
    "遍历全部名字的派生量 (" $held ", 是否有子fiber, 冲突) 经它搬到另一侧. 跳过的键归这个fiber所有, 别的fiber碰不到. "
    "左边静止时, 右边一个正在卸载的fiber可能还压着被跳过的操作的撤销项, 把它们逐个撤销即可追平. "
    "第4条: 程序的相关从不跳过spawn, 所以新表的" $prec "含在旧表的" $prec "里. "
    "第5条: 把新表的执行经第3条追回旧表, 在旧表上用汇总定理, 再经关系带回来.")
   ((Example #:id "ex-subst")
    (Ol (Li "监听器注册 (" (Ref "ex-bus") "末尾) 的状态按置换比较时, 把一个插件的每次追加回调都改成前插, "
            "任何执行都与原来一步对一步地对应.")
        (Li "一个插件在私有键上分配句柄, 两个版本分别从0与" $d "起取号. 任何对所有键都一样, 要求结果相等的关系都联系不起它们; "
            "按键给出时, 私有键上状态与结果都差一个平移" $d ", 公共键上取相等, 两张表同步. "
            "这是Mitchell的表示无关性, 落在插件的私有状态上.")
        (Li "一个插件在私有键上维护计数器, 工作前后各加一次; 另一个版本根本不提供这个键. 两者形状不同, "
            "由第3条双向对应, 公共键上的状态相同. 后者声明了这个键却不提供, 第4条的检查通不过, 第5条照样适用.")))
   (P "第2条要求旧表与自身相关: 表示改变的键, 不能在已有状态时直接切换. 存储里是旧表示的状态, "
      "在途段落的续延和累加器里的逆也都按旧表示写. 这些要先迁移.")
   ((Theorem #:id "thm-migrate")
    (B "[迁移]: ") "对每个键" $k ", 设" (_ $mu $k) "把旧表示的服务状态映成新表示, " (_ $nu $k)
    "是它的左逆, 结果的迁移与此相同; 设服务的每个操作" $a "在新表示上有一个对应的操作, 与" $a
    "在这两个迁移的图下相关. 记" (app $mig $gamma) "为把" $gamma
    "中所有旧表示的东西换掉的结果: 绑定的服务状态过" (_ $mu $k) "; 在途段落的续延中, 操作换成对应的操作, "
    "结果先换回旧表示再交给旧续延; 累加器里的逆" $g "换成共轭" (&compose (_ $mu $k) $g (_ $nu $k))
    ". 设" (^ $comp $prime) "与" $comp "在这组关系下逐行相关. 则在" $comp "下走过任意一段历史到达"
    $gamma "之后, 从" (app $mig $gamma) "起在" (^ $comp $prime) "下的执行, 与从" $gamma "起在" $comp
    "下的执行一步对一步地对应: 两边接受相同的标签, 同时静止, 同时稳定, 同时有失败的fiber; "
    "迁移不动的键上状态相等, 迁移过的键上新的一边恰是旧的一边经" (_ $mu $k) "所得.")
   (P "任何状态都与它的迁移相关, 不要求可达, 也不要求旧表与自身相关, 剩下的就是" (Ref "thm-subst") "的第1条. "
      "迁移函数要有左逆, 所以不能丢信息, 新表示多出的信息只能由" (_ $mu $k) "算出. 对应的操作要对服务的每个操作给出, "
      "不只是在途代码用到的那些. 这是不重启的换版本; 经重启的升级卸掉效应状态, 按新版本重建, 不需要迁移, 见"
      (A "笔记1" #:attr* '((href "dsh1.html"))) ".")
   (H3. "事件投递" #:id "sec-events")
   (P "Cordis的事件总线是插件间通信的主要方式. 用户期待两件事: 一个事件送给在场的每个订阅者恰好一次, "
      "并且不送给已经离开的插件. 演算不改规则就能表达发出: 发出不是组件体里的操作, 而是一串" $O-React
      ", 每个订阅者一个. 服务取" (Ref "ex-bus") "的监听器注册, 只有登记操作 (追加与前插); "
      "每一项登记带令牌, fiber, 以及它的组件中一个处理器的编号.")
   ((Theorem #:id "thm-events")
    (B "[事件投递]: ") "设组件体中每次提供事件键时, 初始的登记列表为空. 在任何可达状态中:"
    (Ol (Li (B "登记精确") ": 每个事件键上的登记列表恰是有效的登记: 令牌互不相同, 每一项都是某个fiber的累加器上, "
            "在当前绑定的编号下的一次登记, 反之亦然; 一次登记只由一个fiber持有.")
        (Li (B "恰好一次") ": 在绑定着的事件键上发出, 产生的反应恰好送给每个处于Active, 没有被处置, "
            "并在当前编号下持有一次处理器登记的fiber各一次, 次序是登记列表的次序.")
        (Li (B "走得完") ": 设每个组件体里的登记都指向本组件的处理器, 处理器组件不提供键. 则这一串反应都能走完.")
        (Li (B "留下") ": 设" $prec "没有无限上升链, 从可达的静止状态发出. 发出中每个反应的子fiber留到之后的静止状态, 当且仅当发出之后没有标签击中它 ("
            (Ref "thm-react-two") "). 对服务不要求任何东西.")
        (Li (B "次序") ": 一次发出的投递按登记的次序取连续的名字, 先发出的事件的每个投递, 名字都小于后发出的事件的每个投递. "
            "但已投递, 还没开始的处理器可以按任意次序开始.")
        (Li (B "订阅的边界") ": 反应者离开Active以后不再收到投递. 在此之前投递, 处理器还没开始的事件, "
            "在反应者卸载时随处理器子fiber一起被请求移除; 被处置又未安装的fiber此后永不运行. 反应者还没卸载完时子fiber仍在, "
            "所以在依赖者还安装着, 守卫拦住反应者的期间, 不读反应者所提供的键的处理器照样可以开始.")))
   ((proof)
    "第1条: 一条逐步保持的不变式, 每一步归到五种情形之一 (不碰绑定与累加器, 一次操作, 一次提供, 撤销一次操作, 撤销一次提供). "
    "第2条由第1条. 第3条: 每次反应只spawn一个新的子fiber, 给反应者加一个撤销项, 后面的反应者仍是Active, 没有被处置; "
    "处理器编号有效, 由另一条不变式给出: 累加器里的每个操作项都是它所在fiber的组件体里的一个操作做出来的. "
    "第4条: 登记服务无条件满足" (Ref "thm-react-two") "第1条对服务的前提; 静止状态里每个安装着的fiber都是Active, 视图等于目标, "
    "一次反应保持这一点, 所以发出中的每个反应都在上游稳定时送达. 第5条: 名字取自单调的计数器. "
    "第6条: 安装着的fiber才有子fiber, 走完" $L-Unloaded "的反应者一个子fiber都不剩.")
   (P "第5条的先进先出是模型的构造 (同步分发, 投递时原子地spawn子fiber), 证明只用到计数器单调; 有内容的是投递按登记次序命名, 而处理不保序. "
      "要让处理也先进先出, 得像" (Ref "thm-once") "那样加调度条件. "
      "含反应的合流 (" (Ref "thm-react") ") 用不到总线上: 令牌看得见 (用不同令牌登记同一个回调得到不同的状态), "
      "两次登记的次序也看得见, 而登记的次序正是分发的次序. "
      "Cordis照登记列表分发, 不看fiber的状态, 所以会把事件送给正在卸载的插件; 演算里它已经不在名单上.")
   (H3. "汇总" #:id "sec-summary")
   (P "前面各定理的假设分散在各节. 本节把它们分成两组: 服务的规格只谈服务自身和一个操作上的关系"
      $G ", 不提任何程序; 组件的义务只谈组件表, 其中一条要求可能相遇的操作对落在" $G
      "之内. 服务的作者对" $G "证明规格, 插件的作者检查义务, 两者在" $G "处对接.")
   ((Definition #:id "def-spec")
    "设" $G "是操作上的二元关系. 我们称服务" Σ "相对" $G
    (Ol (Li (B "可撤销") ", 如果每个操作在每个令牌下良好, 并且"
            (MB (&=> (&conj (appl $G $a $b) (&!= $t_a $t_b)) (appl $RI $a $t_a $b $t_b)) ";"))
        (Li (B "可合流") ", 如果它满足相对" $G "的合流假设 (" (Ref "def-confhyps") ").")))
   ((Definition #:id "def-obligation")
    "我们称组件表" $comp "相对" $G "满足义务, 如果"
    (Ol (Li (B "有秩") ": 存在秩" $r " (" (Ref "def-rank") "), 即"
            (&=> (&prec $c $c^) (&< (app $r $c) (app $r $c^))) ";")
        (Li (B "秩有上界") ": 这个秩以某个" $M "为界, 即" (∀ $c (&< (app $r $c) $M))
            ". 四条保证中只有终止用到它; 有限的组件表自动满足;")
        (Li (B "相遇受控") ": " (&=> (&meet $k $a $b) (appl $G $a $b)) ".")))
   (P "有界 (" (Ref "def-rank") ") 和完整提供 (" (Ref "def-total") ") 不是义务. 有界只在两处用到: 步数的界 ("
      (Ref "thm-cost") "), 以及按闭包的活性 (" (Ref "thm-liveloc") "); 终止不需要它 (见" (Ref "thm-termination")
      "之后的说明). 完整提供只有控制层还要: 不带服务假设的控制层合流 (" (Ref "thm-control") ", 在那里去不掉), 静态预测 ("
      (Ref "thm-predict") "), 失败等于缺席 (" (Ref "thm-fail") "), " (Ref "thm-blame") "第3条, "
      (Ref "thm-mono") "第4条, " (Ref "thm-recover") "第3条, 以及按闭包的保证 (" (Ref "thm-cloc") "). 由" (Ref "thm-provok")
      ", 它可以换成逐个组件的语法检查.")
   ((Example #:id "ex-tiers")
    "下面三个服务说明规格的两部分之间的关系."
    (Ol (Li (B "注册表") " (" (Ref "ex-registry") "). 取" $G
            "关联名字不同的两次登记, 名字不同的登记与查询, 以及任意两次查询, 两部分都满足. "
            "相遇受控此时说的是: 可能相遇的两次登记, 以及登记与查询, 名字都不同, "
            "在插件的层面就是" (Q "不同插件不登记同名的工具, 也不查询别的插件登记的同名工具") ". "
            "同名的两次登记不满足撤销独立: 后一次在实际执行中失败, 撤销前一次之后却会成功. "
            "但若" $G "再关联同名的两次登记, 注册表仍然可合流: 两种顺序中都是后一次失败, 因而它们可交换; "
            "在第一次登记之后, 只经过与它相关的操作所到达的状态中, 这个名字总是已被占用 ("
            (Ref "def-after") "), 同名的登记在那里总是失败, 而合流假设中" (Q "相关可交换") "的撤销独立部分只约束成功的情形. "
            "所以这样取" $G "时, 注册表可合流, 但不可撤销.")
        (Li (B "监听器注册") " (" (Ref "ex-bus") "末尾). " $G
            "取全关系时可合流, 但不可撤销: 设" $f "不在列表" $x
            "中, 两个fiber各注册一次" $f ", 撤销独立的第一条要求" $x "加上" $f "之后" $simeq
            $x ", 不成立. 若" $G "只关联回调不同的注册, 两部分都满足, "
            "这时相遇受控要求可能相遇的两次注册回调不同. 即使回调相同, "
            "删去第一个" $f "在这里仍然给出正确的结果, 所以撤销独立是充分条件而非必要条件.")
        (Li (B "变量存储") ". 状态是变量到值的映射, 逐点比较; 操作" (Q "把" $x "设为" $v)
            "的逆是把" $x "改回原来的值, 也就是引言中的例子. 取" $G
            "关联不同变量上的操作, 它可撤销. 但它的逆依赖于原来的值, 违反合流假设中的" (Q "逆与状态无关") ", "
            "而这一条与" $G "无关, 因此不论" $G "怎样取, 它都不可合流."))
    "前两个说明可合流推不出可撤销, 第三个说明可撤销推不出可合流.")
   (P "下面四个定理按层陈述, 每层只带它需要的假设. 它们都是前面定理的重新陈述, "
      "证明只是把规格和义务换回原定理的前提.")
   ((Theorem #:id "thm-safety")
    (B "[安全]: ") "设" $gamma "是可达状态 (" (Ref "def-reach") "), 到达它的标签序列可以包含"
    $O-React "和对子fiber的" $O-Dispose ". 则" $gamma "良构 (" (Ref "def-wf") "), 因而"
    (Ref "thm-outlive") "在" $gamma "成立.")
   ((proof)
    "即" (Ref "thm-preservation") ".")
   ((Theorem #:id "thm-liveness")
    (B "[活性]: ") "设组件表有以某个" $M "为界的秩, " $gamma "如" (Ref "thm-safety")
    ". 则从" $gamma "出发只走生命周期步, 没有无限的执行; 走到没有生命周期规则可用时, 状态是稳定的. "
    "后一半只需" $prec "没有无限上升链.")
   ((proof)
    "以" $M "为界的秩给出" $prec "上严格上升且有界的度量, 所以" $prec
    "没有无限上升链; 由有秩及其上界, " (Ref "thm-termination")
    " (度量按程序的子项序计, 见它之后的说明) 排除无限的生命周期执行. 生命周期步的终点仍是可达状态, 若它静止, 则由"
    (Ref "thm-progress") "它是稳定的; 这一步只用到" $prec "没有无限上升链.")
   ((Theorem #:id "thm-sum-recovery")
    (B "[恢复]: ") "设服务相对" $G "可撤销, 组件表相对" $G "相遇受控. 设执行从初始状态到达" $gamma
    ", 标签序列如" (Ref "thm-safety") ", " $shadow "是沿它略去fiber " $n "全部操作所得的影子存储. 若"
    $n "在" $gamma "中不存在或未安装, 则对每个键" $k ", " (app (&store $gamma) $k) "与"
    (app $shadow $k) "同时无定义, 或者"
    (MB (&simeq (app (&store $gamma) $k) (app $shadow $k)) ".")
    "取" $n "为一次反应的子fiber, 就是运行期效应的精确撤销.")
   ((proof)
    "即" (Ref "thm-recovery") ", 取" $gamma_0 "为初始状态 (" $n
    "在其中没有待撤销操作), 而" $n "不存在或未安装时也没有待撤销操作. "
    "操作良好是可撤销的前一半; 所需的(H)由相遇受控和可撤销的后一半复合得到: " (&meet $k $a $b) "蕴涵" (appl $G $a $b)
    ", 再与" (&!= $t_a $t_b) "一起蕴涵" (appl $RI $a $t_a $b $t_b) ".")
   ((Theorem #:id "thm-sum-confluence")
    (B "[合流]: ") "设服务相对" $G "可合流, 组件表有秩 (不要求秩有上界), 并且相对" $G "相遇受控 ("
    (Ref "def-obligation") "的第1, 3条). 设两次执行从初始状态出发, 接受相同的根编排输入 (" (Ref "def-root")
    "). 若都到达干净的状态, 则两个终态在重命名意义下一致; 并且若静态组装 (只按插入次序插入留下的组件) "
    "也到达干净的状态, 它的终态与它们一致.")
   ((proof)
    "即" (Ref "thm-dynamic") ". 由相遇受控, 对每个键" $k "有"
    (&sube (_ $meet $k) $G) "; 而" (_ $After $R) "随" $R "增大, 所以相对" $G
    "的合流假设蕴涵相对" (_ $meet $k) "的合流假设, 即合流假设 (" (Ref "def-confhyps")
    "). 有秩是" (Ref "thm-spawn") "对组件表的唯一前提.")
   (P "把四层的前提合在一起, 就是引言中所说的形状.")
   ((Theorem #:id "thm-summary")
    (B "[汇总]: ") "设服务相对" $G "满足规格 (" (Ref "def-spec") "的两部分), 组件表相对" $G
    "满足义务 (" (Ref "def-obligation") "的三条). 则" (Ref "thm-safety") ", " (Ref "thm-liveness")
    ", " (Ref "thm-sum-recovery") "和" (Ref "thm-sum-confluence")
    "的结论都成立. 只满足一部分假设时, 各层分别需要:"
    (Ul (Li (B "安全") ": 不需要假设;")
        (Li (B "活性") ": 有秩, 秩有上界;")
        (Li (B "恢复") ": 服务可撤销, 相遇受控;")
        (Li (B "合流") ": 服务可合流, 有秩, 相遇受控.")))
   (P "几点说明.")
   (Ul (Li (B "为什么分两部分") ". 恢复精确性要撤销独立的两条在所有状态上成立; "
           "合流只用到" (Q "不在乎撤销") ", 并且只在" (appl (_ $After $G) $a $t_a) "上, 却另外要求可交换, "
           "逆与状态无关, 令牌无关. 由" (Ref "ex-tiers") ", 两部分互不蕴涵.")
       (Li (B "义务的粒度") ". 剩下的义务 (有秩, 相遇受控) 都是对整张组件表的要求: "
           "前者对有限的表就是" (Q "依赖与spawn关系无环") " (秩的上界这时自动满足), 后者在插件的层面读作"
           (Q "不同插件不登记同名的工具") "这一类约定. 两者本质上是全局的, "
           "因为它们说的是插件之间的关系.")
       (Li (B "失败不是义务") ". 合流以两次执行都没有失败的fiber为前提. "
           "失败可能来自" $Fail ", 操作失败或键冲突, 取决于运行时的状态, 不是组件表的静态性质. "
           "实际使用时的检查方式是: 静态组装一次, 看它是否到达干净的状态; "
           "由" (Ref "thm-sum-confluence") ", 任何其他调度到达的干净终态都与它一致. 其他调度仍可能失败 (例如程序显式执行"
           $Fail "), 这需要单独检查.")
       (Li (B "编排的范围") ". 安全, 活性和恢复对任意编排成立, 包括" $O-React
           "和对子fiber的" $O-Dispose "; 只有合流限于根编排, 原因见合流一节. 含" $O-React
           "的合流另需留下的反应相同, 或者反应都在静止时送达 (" (Ref "sec-react") ").")
       (Li (B "恢复的相遇受控可以再弱") ". 由" (Ref "thm-recdep") ", " (Ref "thm-sum-recovery")
           "中的相遇受控可以换成" (&=> (&meetR $k $a $b) (appl $G $a $b)) ": 依赖者在提供者的服务上的操作, "
           "不必与提供者自己的操作落在" $G "之内.")
       (Li (B "隔离") ". 由" (Ref "cor-scoped") ", 带作用域的组件表保持有秩和秩的上界; "
           "相遇受控则要换成: 对每个服务名" $nu ", " (&sube (_ $share $nu) $G) " (" (Ref "def-anymeet")
           "). 满足这一点时, 本节的四个定理直接适用于隔离后的组件表."))

   ((Theorem #:id "thm-clean")
    (B "[卸干净]: ") "设" $prec "没有无限上升链 (比如有以某个" $M "为界的秩). 设从初始状态出发, 接受根编排输入的执行到达静止状态" $gamma
    ", 并且插入过的组件都又被处置. 则" $gamma "中没有fiber, 也没有绑定.")
   ((proof)
    "由" (Ref "thm-progress") ", " $gamma "稳定. 沿名字归纳: 根fiber都被处置, 稳定时被处置的fiber已被移除; "
    "子fiber的名字大于父fiber, 父fiber不在时子fiber也不在. 没有fiber, 就没有拥有绑定的fiber.")
   (P "这一层不要求服务的规格, 有界, 完整提供, 也不要求没有失败的fiber. 它与" (Ref "thm-sum-recovery")
      "合起来, 就是" (Q "装了再卸等于没装") ": 生命周期上一个fiber, 一个绑定都不剩, 服务状态" $simeq "从未运行过它们.")
   (P "汇总定理的四组前提并不构成一条链, 而是落在一个格里. 前提的原子有四个: 组件一侧的有秩与相遇受控, "
      "服务一侧相对" $G "的可撤销与可合流. 秩的上界不单列: 插件的组件表是有限的, 有限的表上的秩总有上界, "
      "而有上界的秩又使" $prec "没有无限上升链. 下图就按有限的组件表来画. "
      "前提的集合按包含排序, 并就是取并; 每条保证有它的最小前提, "
      "满足一个前提集合的系统得到最小前提包含于其中的全部保证, 所以前提越强, 保证越多. "
      "四层的最小前提和它们的并是下图中的几个点; 卸干净只要" $prec "没有无限上升链, 与活性落在同一个点上.")
   lattice.svg
   (P "图中的线连接相邻的点, 下方的点包含于上方的点. 每个点只标出它新增的保证, "
      "两个点的并若没有新增的保证就不标.")
   (P "恢复的点与合流的点不可比: 合流不需要可撤销, 恢复不需要有秩. "
      "由" (Ref "ex-tiers") ", 两种服务规格互不蕴含, 所以两侧都有真实的服务停在不可比的点上: 变量存储不论" $G "怎样取都只能到活性与恢复; "
      "注册表取关联同名登记的" $G "时只能到活性与合流. 这里" $G "是固定的; " (Ref "thm-unified") "让两种规格各取各的关系. "
      "格里任何一条从底到顶的极大链都是一条前提与保证同时增强的阶梯. 按插件作者做到的次序, 常用的一条是"
      (Q "无, 有秩, 再加可撤销与相遇受控, 再加可合流") "; 但第二步与第三步可以交换, 阶梯的次序是讲法, 不是定理的结构.")
   (P "本节之前的几节 (波及范围, 局部保证, 可替换性与迁移, 事件投递) 各带自己的前提. "
      "下面把它们和四层放进一条定理, 每个条款只带它的证明用到的前提.")
   ((Theorem #:id "thm-unified")
    (B "[统一陈述]: ") "对任意服务与组件表, 下列条款在所列的前提下成立."
    (Ul (Li (B "不要前提") ": 安全 (" (Ref "thm-safety") "); 无毛刺 (" (Ref "thm-glitch")
            ", 以及笔记5中每段生命只读一个版本, 在开始加载处串行化); 可替换性与迁移 (" (Ref "thm-subst") "第1, 2条, "
            (Ref "thm-migrate") "); 按闭包的活跃 (" (Ref "thm-cloc") "第1条, 它对集合的前提写在条款里); 一次输入的波及范围 ("
            (Ref "thm-reach") ").")
        (Li (B "有秩") ": 至多重新开始一次 (" (Ref "thm-once") "第1, 5条, 情形写在条款里); 笔记5中上游的新鲜.")
        (Li (B "有以某个" $M "为界的秩") ": 终止 (" (Ref "thm-liveness") "的前一半).")
        (Li (B $prec "没有无限上升链") ": 静止即稳定 (" (Ref "thm-liveness") "的后一半); 卸干净 (" (Ref "thm-clean") ").")
        (Li (B "服务相对" (_ $G $1) "可撤销, 组件表相对" (_ $G $1) "相遇受控") ": 恢复 (" (Ref "thm-sum-recovery") ").")
        (Li (B "服务相对" (_ $G $2) "可合流, 组件表相对" (_ $G $2) "相遇受控且有秩") ": 合流 (" (Ref "thm-sum-confluence") ")."))
    "其中" (_ $G $1) "与" (_ $G $2) "分别选取.")
   (P "在有限的组件表上, 各条款的前提都是上面那个格里的点: 至多重新开始一次与新鲜落在" (Q "有秩")
      ", 与活性相同; 不要前提的条款落在底部. 不限于有限的表时, 它们不要秩的上界, 低于终止; "
      "静止即稳定与卸干净只要" $prec "没有无限上升链. "
      (Ref "thm-summary") "是取" (&= (_ $G $1) (_ $G $2)) "的推论. 分别选取是要紧的: 由" (Ref "ex-tiers")
      ", 变量存储只满足恢复一档. 两个写者在同一个键上相遇的组件表, 在变量存储上得到除合流外的全部条款; "
      "若要求同一个" $G "同时满足两档, 它就一条结论也得不到, 包括本来不要前提的那些. "
      "事件投递与" (A "笔记1" #:attr* '((href "dsh1.html"))) "中带数据的重载固定了服务或组件名的形状, 是这条定理的实例. "
      "耐心调度下的" (Ref "thm-once") ", " (Ref "thm-liveloc") "和" (Ref "thm-recloc")
      "的前提 (调度, 公平性, 集合上的条件) 不是对服务和组件表的要求, 不收进来.")
   (Appendix "A" #:id "sec-effects" "单个组件的语义")
   (P "本附录对应论文的3.1节, 以及3.3.2节中关于等价的部分. 它把一个程序解释为存储上良好的部分效应, "
      "从而说明一个组件单独卸载时存储在等价意义下复原, 并且演算中累加器的撤销项按LIFO复合起来就是这个效应的逆. "
      "正文的定理不依赖本附录. "
      "效应可能失败 (例如重复提供同一个键), 而恢复只能在某个等价关系下成立: "
      (Code "free") "不会恢复" (Code "malloc") "之前的堆布局. 下面固定一个类型" Γ "及其上的等价关系" $approx
      ", 并记" (&:= (&End Γ) (&-> Γ Γ)) ".")
   ((Definition)
    "定义部分效应"
    (MB (&:= (&PEff Γ) (&-> Γ (&Maybe (@c* Γ (&End Γ))))) ",")
    (&= (app $e $x) (tu0 $y $g)) "给出新状态" $y "和这一步的逆" $g
    ". 我们称两个结果相关, 如果它们都是" $None ", 或者状态相关且逆逐点相关. 称映射"
    $g "尊重" $approx ", 如果" (&=> (&approx $x_1 $x_2) (&approx (app $g $x_1) (app $g $x_2)))
    ".")
   ((Definition #:id "def-pwitnessed")
    "我们称" (∈ $e (&PEff Γ)) (B "良好") ", 如果"
    (Ol (Li (B "带见证") ": 若" (&= (app $e $x) (tu0 $y $g)) ", 则"
            (&approx (app $g $y) $x) ";")
        (Li (B "逆尊重") ": 上述" $g "尊重" $approx ";")
        (Li (B "尊重") ": 相关的输入给出相关的结果."))
    "这三条与" (Ref "def-wb") "的三条相对应. " (Q "带见证") "只要求" $g "在" $e "被应用的那一点撤销它, 不要求" $g "是全局的左逆. "
    "这是论文的定义8和定义36, 论文称之为witnessed.")
   ((Definition)
    "对于" (∈ $e_1 $e_2 (&PEff Γ)) ", 定义先" $e_2 "后" $e_1 "的复合"
    (MB (&:= (app (@diamond $e_1 $e_2) $x)
             (Let (&:= (tu0 $y $g) (app $e_2 $x))
                  (Let (&:= (tu0 $z $h) (app $e_1 $y))
                       (tu0 $z (&compose $g $h))))) ",")
    "任一步为" $None "时结果为" $None "; 单位元是"
    (&:= (app $eta_Γ $x) (tu0 $x $id))
    ". 对" (&: $a (&-> Γ (&Maybe (@c* Γ (&End Γ) $Out))))
    ", 记" (&: $abar (&PEff Γ)) "为" $a "去掉结果所得的部分效应: " (&= (app $a $x) (tu0 $y $g $o))
    "时" (&:= (app $abar $x) (tu0 $y $g)) ", " (&= (app $a $x) $None) "时" (&:= (app $abar $x) $None)
    ". 对这样的" $a "和" (&: $kappa (&-> $Out (&PEff Γ))) ", 按结果绑定为"
    (MB (&:= (app (&bind $a $kappa) $x)
             (Let (&:= (tu0 $y $g $o) (app $a $x))
                  (Let (&:= (tu0 $z $h) (app (app $kappa $o) $y))
                       (tu0 $z (&compose $g $h))))) ".")
    "这是monad " (&:= (app $M $A) (&-> Γ (&Maybe (@c* Γ (&End Γ) $A))))
    " 的Kleisli复合, 它组合了三层: 状态 (前一段产生的状态" $y "传给后一段), 幺半群"
    (tu0 (&End Γ) $compose) "上的writer (日志是逆, 新的一项接在右边, 撤销时最先施加), 以及失败 ("
    $Maybe "). "
    "按结果绑定是论文的式(32): 每一段执行一个操作, 再根据结果选择后续.")
   ((Theorem #:id "thm-closure")
    "若" $e_1 ", " $e_2 "良好, 则" (&diamond $e_1 $e_2) "良好; "
    "若" $abar "良好, " $a "在相关的输入上给出相同的结果" $o
    ", 且每个" (app $kappa $o) "良好, 则" (&bind $a $kappa)
    "良好. 特别地, 依次执行良好的" (&cm $e_1 $..h $e_j) "之后, "
    "按LIFO顺序施加它们各自给出的逆, 回到的状态" $approx "起点, "
    "不需要任何关于效应之间关系的假设. 复合的情形是论文的定理11(1), LIFO的情形是定理16; "
    "按结果绑定的封闭性论文没有单独陈述.")
   ((proof)
    (Ul (Li "复合: 逐条检查" (Ref "def-pwitnessed") "的三个条件."
            (Ol (Li "见证条件: 若" (&= (app $e_2 $x) (tu0 $y $g)) ", "
                    (&= (app $e_1 $y) (tu0 $z $h)) ", 则"
                    (&approx (app $g (app $h $z)) (app $g $y) $x)
                    ", 第一步要求" $g "尊重" $approx ";")
                (Li "复合的逆是尊重" $approx "的映射的复合, 仍然尊重" $approx ";")
                (Li "复合本身尊重" $approx ", 因为相关的输入在每一段都给出相关的结果.")))
        (Li "按结果绑定: 相关的输入给出相同的结果, 所以选择的是同一个后续, 论证与复合相同.")
        (Li "LIFO: 对" $j "归纳使用复合的情形, "
            (&diamond $e_j $..c $e_1) "给出的逆正是" (&compose $g_1 $..c $g_j) ".")))
   (P "论文3.1节的其余构造, 即扭曲复合, 效应上下文与track/recover, 效应函数变换" (Code "effect")
      ", 以及3.4.1节中任意顺序的撤销 (定理43), 本文都不需要; 效应的独立性 (定义42) 只用到其中一部分, 即"
      (Ref "def-revert-indep") ". "
      "演算的累加器是撤销项的列表, 按LIFO逐项撤销 (" (Ref "sec-state")
      "); 撤销与其他fiber的交错由操作级的假设处理 (" (Ref "sec-recovery") ").")
   (P "下面把部分效应用到" (Ref "sec-programs") "的程序上: 先定义存储及其上的两个基本效应, "
      "再给出程序的解释.")
   ((Definition)
    "存储是" (&:= $Store (&p-> $K $St)) "; 我们称两个存储相关, 如果它们定义域相同且逐键"
    $simeq " (论文的定义33). 定义"
    (MB (eqn*
         ((app (&setk $k $s) $sigma) $:=
          (Choice0 ((tu0 (ext $sigma $k $s) (Lam $sigma^ (&\\ $sigma^ $k)))
                    ", 若" (&!in $k (&dom $sigma)))
                   ($None ", 否则")))
         ((app (par0 (&lift $k $a $t)) $sigma) $:=
          (Let (&:= (tu0 $s^ $g $o) (&run $a $t (app $sigma $k)))
               (tu0 (ext $sigma $k $s^)
                    (Lam $sigma^ (ext $sigma^ $k (app $g (app $sigma^ $k))))
                    $o)))))
    "后者在" (&!in $k (&dom $sigma)) "或" $run "失败时为" $None
    ". 提升后的逆在" (&!in $k (&dom $sigma^)) "时保持" $sigma^ "不变, 所以它是全函数. "
    "第一个是论文定义20的set, 第二个是式(31)的提升. 提升后的逆作用在"
    (Em "撤销时") "的存储上, 只改动键" $k ", 所以别的组件在中间做过的事会保留下来.")
   ((Definition)
    "程序的解释" (&: (Den $P $t) (&PEff $Store)) " (" $t "是起始令牌) 定义为"
    (MB (eqn*
         ((Den $Done $t) $= (_ $eta $Store))
         ((Den $Fail $t) $= (Lam $sigma $None))
         ((Den (Con $Call $k $a $kappa) $t) $=
          (&bind (&lift $k $a $t) (Lam $o (Den (app $kappa $o) (&+ $t $1)))))
         ((Den (Con $Provide $k $s $P) $t) $=
          (&diamond (Den $P (&+ $t $1)) (&setk $k $s)))
         ((Den (Con $Spawn $c $P) $t) $= (Den $P (&+ $t $1)))))
    "spawn不是存储上的效应, 所以解释为恒等.")
   ((Theorem #:id "thm-denote")
    "若服务的操作都良好, 则每个程序的解释都是良好的部分效应; 特别地,"
    (MB (&=> (&= (app (Den $P $t) $sigma) (tu0 $sigma^ $g))
             (&simeq (app $g $sigma^) $sigma)) ".")
    "换言之, 一个组件单独卸载时, 存储在" $simeq "意义下复原.")
   ((proof)
    "先看两个基本效应."
    (Ul (Li (&setk $k $s) "良好: 在" (&!in $k (&dom $sigma)) "时, "
            (&= (&\\ (par0 (ext $sigma $k $s)) $k) $sigma)
            "; 它的逆尊重存储的等价, 因为存储是逐键比较的.")
        (Li (&lift $k $a $t) "良好: 它的逆只改动键" $k
            ", 在该键上就是操作" $a "的逆, 由" $a "良好即得."))
    "然后对" $P "的结构归纳:"
    (Ul (Li $Done "和" $Fail ": 平凡.")
        (Li $Call ": 由" (&lift $k $a $t) "良好和按结果绑定的封闭性 (" (Ref "thm-closure") ").")
        (Li $Provide ": 由" (&setk $k $s) "良好和" $diamond "的封闭性.")
        (Li $Spawn ": 就是归纳假设.")))
   ((Theorem #:id "thm-lone")
    "设服务的操作都良好. 把撤销项读作存储上的映射: " (appl $UOp $k $iota $t $g) "读作"
    (Lam $sigma^ (ext $sigma^ $k (app $g (app $sigma^ $k)))) " (" (&!in $k (&dom $sigma^)) "时为恒等), "
    (appl $UProv $k $iota) "读作删去" $k ", " (appl $USpawn $m) "读作恒等. 这种读法不看提供编号; "
    "同一个键被重新提供之后, 按这种读法得到的映射与演算中撤销项的实际作用可能不同, "
    "但在单独加载中不会发生这种情形. "
    "解释与演算的步骤一致: 一个" $Call "步或" $Provide "步恰好是解释的一段, "
    "它的撤销项施加这一段的逆. 特别地, 设组件" $c "的fiber从存储" $sigma
    "出发单独 (没有其他fiber走步) 加载到Active, 开始时计数器为" $t ", 则"
    (&= (app (Den (app $body $c) $t) $sigma) (tu0 $sigma^ $g))
    "有定义, 结束时的存储" $simeq $sigma^ ", 并且它累加器中新增的撤销项按上述读法, 以LIFO复合起来, 与" $g
    "在每个存储上给出" $simeq "相关的结果.")
   ((proof)
    "对" (app $body $c) "的路径归纳, 逐个比较" $L-Step "的情形与解释的一段. "
    "单独加载时, 视图" $omega "解析到的编号就是当前绑定" $B "中的编号 (" (Ref "thm-outlive")
    "), 所以无论键是依赖还是自己提供的, 操作看到的都是存储在该键上的状态. 前进的一侧:"
    (Ul (Li (Con $Call $k $a $kappa) ": 规则取令牌" (&:= $t $next) ", 运行" (&run $a $t $s)
            ", 写回后继并压入" (appl $UOp $k $iota $t $g) "; 这正是" (&lift $k $a $t)
            ", 并且" $next "加一, 与解释中延续" (app $kappa $o) "从" (&+ $t $1) "开始一致.")
        (Li (Con $Provide $k $s $P) ": 规则建立绑定并压入" $UProv
            ", 存储上就是" (&setk $k $s) "; 由于加载成功, 没有发生冲突, 与" (&setk $k $s)
            "有定义一致.")
        (Li (Con $Spawn $c $P) ": 规则插入子fiber并压入" $USpawn
            ", 不改动存储, 与解释为恒等一致."))
    "撤销项的一侧:"
    (Ul (Li $UOp "施加" $g ", 就是" (&lift $k $a $t) "的逆;")
        (Li $UProv "删除绑定, 就是" (&setk $k $s) "的逆;")
        (Li $USpawn "不改动存储."))
    "累加器的表头是最近的一项, 撤销时最先施加, 与复合中新的逆接在右边一致.")

   (Appendix "B" #:id "sec-observe" "观察等价")
   (P "服务的" $simeq "应该取什么? 论文的回答是: 观察者只能运行操作并读取结果, "
      "两个状态相关当且仅当没有观察者能区分它们.")
   ((Definition)
    "一个测试是字母的有限序列. 字母或者是" (appl $LF $a $t)
    ", 运行操作并记录结果 (操作失败则整个测试无定义); 或者是" (appl $LI $g)
    ", 施加某个操作可能给出的逆" $g ". 记" (&runTest $w $s)
    "为测试" $w "在" $s "上记录的结果序列 (无定义时为" $None "). 定义不可区分"
    (MB (&:<=> (&sim $s $s^) (∀ $w (&= (&runTest $w $s) (&runTest $w $s^)))) ".")
    "我们称等价关系" $R (B "可容许") ", 如果每个操作都尊重它 (即"
    (appl $R $s $s^) "时, " (&run $a $t $s) "与" (&run $a $t $s^)
    "同为" $None ", 或给出" $R "相关的后继和相同的结果), 并且每个可能给出的逆"
    $g "都满足" (&=> (appl $R $x $y) (appl $R (app $g $x) (app $g $y))) ".")
   ((Theorem)
    $sim "是可容许的, 并且对每个可容许的" $R "有" (&sube $R $sim)
    ". 换言之, " $sim "是操作所尊重的最粗的等价关系. 特别地, 操作良好的服务有"
    (&sube $simeq $sim) ".")
   ((proof)
    "可容许: 设" $s "与" $s^ "不可区分. 只有一个字母" (appl $LF $a $t)
    "的测试说明" $a "在两者上同时失败或同时成功, 且结果相同; 在一个测试前面加上这个字母"
    "仍是测试, 所以两个后继也不可区分. 逆字母同理. "
    "包含: 设" $R "可容许, " (appl $R $s $s^) ". 对测试的长度归纳: 每个字母都把"
    $R "相关的状态送到" $R "相关的状态, 并给出相同的结果, 所以整个测试在两边的结果相同.")
   (P "这就是最大互模拟: 测试每走一个字母, 两边同时走一步, 比较定义性与结果.")
   ((Theorem)
    "在带分发的有序事件总线上, 设" (&!= (_ $f $1) (_ $f $2)) "是两个回调, 分别用令牌"
    (&!= $t_1 $t_2) "注册; 从空的钩子列表出发, 记"
    (_ $s (Mn "12")) "为先注册" (_ $f $1) "再注册" (_ $f $2) "所得的状态, "
    (_ $s (Mn "21")) "为相反顺序所得的状态. 则对每个可容许的" $R ", "
    (&neg (appl $R (_ $s (Mn "12")) (_ $s (Mn "21"))))
    ". 换言之, 不论取哪个可容许的等价关系, 两次注册都不可交换.")
   ((proof)
    "设两种顺序得到的状态被某个可容许的等价关系联系起来. 由上一个定理, "
    "它们不可区分. 但只含一个分发字母的测试按注册顺序返回回调的列表, "
    "两种顺序给出的列表不同, 矛盾.")
   (P "按注册次序返回回调的分发会暴露注册的顺序. 所以要让注册可交换, 就不能保留这样的分发: 或者像"
      (Ref "ex-bus") "末尾那样去掉分发, 改用监听器注册, 或者让分发只返回回调的多重集. "
      "这是被迫的, 而不是随意的选择.")

   (Appendix "C" #:id "sec-compare" "与论文的对照")
   (P "对照的是arXiv:2608.25512v1, 下文的编号都按这一版. "
      "关系一栏: 忠实指与论文的陈述一致; 改写指对应物形式不同; "
      "更强, 更弱指结论或假设比论文强或弱; 部分指只对应其中一部分; 新增指论文中没有对应物; "
      "无对应指本文的论证路线用不到它们.")
   (Tab (HRow "论文" "本文" "关系")
        (Row "定义8, 9, 定理10(1), 11(1), 16" (Ref "sec-effects") "忠实, 改为部分函数并在等价意义下陈述")
        (Row "定义1–3, 6, 12, 17, 18, 40, 定理4, 5, 7, 10(2), 11(2), 13–15, 引理41"
             -- "无对应: 扭曲复合, track/recover, 效应函数变换effect, 效应迭代器, 变换幺半群")
        (Row "定义42, 定理43"
             (Span (Ref "def-revert-indep") ", " (Ref "thm-omission"))
             "改写: 撤销独立只取定义42中所需的部分, 假设更弱; 只对应定理43证明中略去一个效应的两步, 任意顺序的撤销本身用不到")
        (Row "定义19–20, 式(31)"
             (Span (Ref "sec-programs") ", " (Ref "sec-state") ", " (Ref "sec-effects"))
             (Span "改写: 演算中由绑定承载; 附录A中的" $setk "与提升同论文, 只是逆取为全函数"))
        (Row "定义29" (Ref "sec-service") "改写: 单一服务, 多一个令牌, 逆是全函数, 等价关系作为服务的一部分给出")
        (Row "定义21–22" -- "无对应: 论文第4章的规则也不用notify")
        (Row "定义53" (Ref "sec-derived") "忠实: 视图记录提供编号而非提供者")
        (Row "定义23, 26–28" -- "无对应: 未讨论")
        (Row "定义24–25" (Ref "sec-meta-derived") "改写: 键重命名")
        (Row "定义33" (Ref "sec-effects") "部分: 只取全部键上的等价")
        (Row "定义31, 引理32" (Ref "sec-observe") "改写: 论文以不可区分定义等价关系, 本文证明可容许的等价关系都包含于不可区分")
        (Row "定义34–37, 引理35, 38" (Ref "sec-effects") "部分: 只需全部键上复合与绑定的封闭性")
        (Row "定义30" (Ref "sec-programs") "改写: 按键集索引的归纳类型")
        (Row "定义44"
             (Span (Ref "def-revert-indep") ", " (Ref "def-confhyps"))
             (Span "更强的假设: 定义44蕴涵(H), 加上合流假设中的" (Q "良好") ", " (Q "逆与状态无关")
                   "和" (Q "令牌无关") "蕴涵合流假设 (" (Ref "sec-rocq") ")"))
        (Row "定义46" -- "无对应: 论文要求每个键都可交换, 本文只对可能相遇的操作对提出假设")
        (Row "定理45, 47" -- "无对应: 演算直接以操作级的假设陈述")
        (Row "4.1–4.2节" (Span (Ref "sec-state") ", " (Ref "sec-rules")) "改写")
        (Row "4.4节Asynchrony" (Ref "sec-rules")
             (Span "更强: 覆盖的执行更多. 落地由" $L-Step "承担, 可以落地任意多步, 论文的异步宿主只落地一次迭代"))
        (Row "4.4节Failure" (Span (Ref "sec-rules") ", " (Ref "thm-fail"))
             (Span "改写: 失败在本文的核心中, 论文作为扩展; 重试用" $O-Reset ", 论文用修订. "
                   "论文说两个终态只在失败的fiber上不同, 本文改正为差在它的波及集"))
        (Row "5.3节" (Span (Ref "thm-reach") ", " (Ref "thm-tight")) "新增: 论文只作为主张, 没有定理")
        (Row "4.4节Isolation" (Ref "sec-meta-derived") "改写: 键重命名, 与论文把键读成 (键, 领域) 对同一思路")
        (Row "4.4节Configuration" (Ref "sec-rules") (Span "改写: 重启是一条规则" $O-Restart ", 论文是规则的组合"))
        (Row "定理64" (Ref "thm-preservation") "更强: 不变式更多")
        (Row "定理68, 推论69" (Ref "thm-recovery") "改写: 比较的时点与略去的步骤不同, 假设更弱")
        (Row "定理70" (Span (Ref "thm-outlive") ", " (Ref "thm-ordering") ", " (Ref "thm-moves"))
             "改写: 第3条中的声明该键读作声明或提供该键")
        (Row "定理71" (Ref "thm-ordering")
             (Span "部分: 只对应式(58), 且只对收尾一步成立; 其余的步可能是落地, 对应论文" $L-Divert
                   "的落地分支, 两边都按已经不成立的解析执行"))
        (Row "定理73" (Span (Ref "thm-progress") ", " (Ref "thm-termination") ", " (Ref "thm-cost")) "改写: 终止不需要定量界; 定量界常数更大")
        (Row "引理59–62, 66, 67, 78, 79" -- "无对应")
        (Row "定理80(1)" (Ref "thm-dynamic") "更弱")
        (Row "定理80(2)" (Span (Ref "thm-dynamic") ", " (Ref "sec-react"))
             (Span "部分: " $O-React "另需留下的反应相同, 或静止时送达"))
        (Row -- (Ref "sec-rules") (Span "新增: " $O-React))
        (Row -- (Ref "sec-observe") "新增: 有序事件总线的两次注册不可交换"))
   (P "下面按正文的顺序列出与论文的具体差别.")
   (Ul (Li (Ref "sec-service") ": 论文的定义29把键" $k "上的余效应定义为二元组 (值类型, 操作集合), 每个键一个, "
           "等价关系由操作生成的测试导出 (定义31). 本文整理成一个记录, 有三处不同: 多了令牌参数; "
           "等价关系作为记录的一部分给出 (附录B说明它总包含于不可区分); 全系统只有一个服务, "
           "需要多种服务时取和. 操作的形状也与论文的式(30)不同. 式(30)里有两个部分函数: "
           "操作本身, 以及它给出的逆. 本文只保留外层的部分性, 用" $Maybe "表示; 逆的类型是"
           (&= (&End $St) (&-> $St $St)) ", 是全函数. 另外, 论文的参数类型"
           $X_a "在本文中并进了操作类型" $Op ". 论文5.1.1节说, 逆是否撤销了它所伴随的效应, "
           "键上发布的操作是否可交换 (定义46的见证), 都是作者的义务, 运行时不检查; "
           "本文同样把它们作为服务的规格, 落在服务作者一侧, 不在演算中检查.")
       (Li (Ref "sec-programs") ": 论文的定义30把经上下文的迭代器刻画为"
           (Q "每一段执行一个操作或一次提供, 再根据结果选择后续") "的闭包, 本文直接做成归纳类型.")
       (Li (Ref "sec-state") ", " (Ref "sec-rules") ": 论文的演算直接以效应迭代器给出 (4.2节), "
           "再在4.4节把异步, 失败, 隔离和配置作为扩展; 本文把失败放进核心. 设计决定中与论文的差别有: "
           "只有一个移除请求, 条目由" $L-Remove "自动删除, 代替论文的Retire加Remove; "
           "累加器逐项撤销, 论文一步应用整个累加器; 论文" $L-Divert "的两支 (放弃在途迭代, 让它落地) 都保留, "
           "但落地由" $L-Step "承担: 目标视图改变之后, 除收尾外的各步照样可走, 可以落地任意多步, "
           "论文的异步宿主只落地一次迭代 (4.4节); 增加" $O-Reset
           ", 论文中失败的fiber要经修订 (退役, 移除, 重新插入) 才能重试; 父fiber撤销到"
           (appl $USpawn $m) "时等待子fiber被移除, 论文中父fiber不等待 (定义52); "
           "卸载的守卫按fiber整体判断, 与论文的守卫 (定义54) 一样, 只是" (Q "是否仍被依赖")
           "按提供编号判断. 相同的一处是" $O-Insert ": 它要求新组件不冲突, 与论文" $O-Insert
           "的最后一个前提相同 (定义48, 4.2.1节), Cordis则到提供时才报冲突.")
       (Li (Ref "sec-derived") ": " $target "就是论文定义53的目标视图, 只是视图记录提供编号而非提供者. "
           "论文第4章的规则同样以视图与目标视图的比较为前提; 定义22的notify (把迁移分类为activating, deactivating, neutral) "
           "只出现在3.2.2节, 本文不需要它.")
       (Li (Ref "thm-preservation") ": 论文的保持性 (定理64) 只有4条不变式.")
       (Li (Ref "thm-ordering") ": 论文定理70的第3条说, 在依赖者的episode中, 提供者在该键上的表项存在, "
           "并且只被声明该键的fiber在该键上的操作改变. 前半由" (Ref "thm-outlive") "给出, 后半由" (Ref "thm-moves")
           "给出, 只是本文的fiber也可以操作自己提供的键, 所以读作声明或提供该键. "
           "本文的服务状态按设计是共享且可变的, 固定的是提供的身份.")
       (Li (Ref "thm-recovery") ": 论文的定理68不另设独立性的前提: 定义46要求每个键都可交换, "
           "由此引理66证明每次执行中的步都两两独立 (定义65), 即一方的每个正向映射和逆都与另一方的可交换. "
           "本文只要求可能相遇的操作对撤销独立, 不要求正向可交换, "
           "并且覆盖运行期效应. 两者对同一fiber内部都不需要假设, 都按LIFO撤销. 比较的对象也不同: "
           "论文的定理68在" $n "的episode中途比较, 把" $n "当前的累加器施加于当前状态, 与略去" $n
           "的步骤后从episode起点执行其他步骤所得的状态相比; 本文要求终点" $n
           "没有待撤销操作, 比较的影子存储只略去" $n "的服务操作及其撤销, 保留它的提供及撤销提供.")
       (Li (Ref "thm-termination") ": 论文的定理73假设执行涉及的名字集合有限, 并给出每个fiber的步数的定量界; "
           "本文以有界的秩和程序的子项序证明生命周期执行终止, 不要求程序路径有界, 也不用定量的界; 按fiber的定量界在" (Ref "thm-cost") "第1条, 常数比论文大, 原因见那里.")
       (Li (Ref "thm-control") ": 关于" $Done "路径的前提是论文的定义76. 论文的引理75, 77 (支持集) "
           "只在无spawn的控制层有对应, 有spawn时由规范名对应.")
       (Li (Ref "thm-dynamic") ": 论文的定理80(1)构造了一个规范执行: 支持集中的每个fiber取一个episode (一次从加载到卸载的生命期), "
           "按支持关系 (提供与注册) 的线性化排列; "
           "本文只断言终态与静态组装一致, 并把静态组装能否到达干净的状态作为前提. "
           "论文的合流同样排除失败的fiber (4.4节).")
       (Li (Ref "sec-meta-derived") ": 隔离不需要论文定义24的领域表, 与论文4.4节把键读成 (键, 领域) 对是同一思路. "
           "论文的拦截 (定义26, 27) 视为传给服务的数据, 不影响生命周期, 本文不讨论."))

   (Appendix "D" #:id "sec-rocq" "Rocq形式化")
   (P "本文的演算和各定理在Rocq中形式化 (" (Code "theories") "目录), 其中没有" (Code "Admitted")
      ". 形式化引入了函数外延性, 但只有" (Code "EffectFun.v") "和" (Code "Twisted.v")
      "中几个关于论文3.1节其余构造 (扭曲复合, 效应函数变换等) 的引理依赖它, 正文不用这些构造, 下表列出的定理都不依赖任何公理. "
      "定理的前提写成节变量或显式参数. 正文的证明是这些形式证明的概要, 下表给出对应关系.")
   (Tab (HRow "本文" "Rocq" "文件")
        (Row (Ref "thm-preservation") (Code "preservation, wf_reachable") (Code "Preservation.v"))
        (Row (Ref "thm-outlive") (Code "provider_outlives") (Code "Ordering.v"))
        (Row (Ref "thm-ordering") (Code "begin_requires_deps, unload_waits, …") (Code "Ordering.v"))
        (Row (Ref "thm-moves") (Code "value_moves, decl_reachable") (Code "Ordering.v"))
        (Row (Ref "thm-glitch")
             (Code "closure_bound, closure_coherent, view_coherent, glitch_free, settled_current, activation_current")
             (Code "Glitch.v"))
        (Row (Ref "thm-noreuse") (Code "no_use_after_withdraw, disposed_stays") (Code "NoReuse.v"))
        (Row (Ref "thm-nesting") (Code "installed_closed, gone_forever, popped_child_gone") (Code "Structured.v"))
        (Row (Ref "thm-omission") (Code "omission") (Code "Service.v"))
        (Row (Ref "thm-recovery") (Code "recovery, recovery_exact, recovery_from_init")
             (Code "Recovery.v"))
        (Row (Ref "cor-runtime") (Code "effect_exact, effect_exact_inactive") (Code "Runtime.v"))
        (Row (Ref "thm-recdep") (Code "recovery_dep, recovery_from_init_dep, summary_recovery_dep") (Code "RecoveryDep.v"))
        (Row (Ref "thm-recafter") (Code "remove_owned, shift_at_sinv, comm_at_sinv, hind_hra, recovery_after, recovery_from_init_after, recovery_exact_after, summary_recovery_after, frozen_recovery, listeners_recovery, ex_not_hind, ex_not_hind_dep, ex_recovery") (Code "RecoveryAfter.v"))
        (Row (Ref "cor-nomig") (Code "opsrc_reachable, withdraw_initial, withdraw_initial_reachable") (Code "NoMigration.v"))
        (Row (Ref "thm-progress") (Code "progress, quiet_settled, down_stuck") (Code "Progress.v"))
        (Row (Ref "thm-waits") (Code "waits_above, client_above, blocked_waits, rank_progress, quiet_settled_by_waits") (Code "Waits.v"))
        (Row (Ref "thm-blame") (Span (Code "inactive_missing") "; " (Code "blame_chain, blame_chain_reachable"))
             (Span (Code "Glitch.v") ", " (Code "Structured.v")))
        (Row (Ref "thm-explain") (Code "explain_rank, no_silent_failure, explain_sound, no_silent_failure_root, explains_blame, why_b, b_explained")
             (Span (Code "Explain.v") ", " (Code "Examples/ExplainEx.v")))
        (Row (Ref "thm-termination") (Code "termination, phi_drop, no_infinite_run, NoInfiniteRun")
             (Code "Termination.v"))
        (Row (Ref "thm-control") (Code "control_confluence") (Code "Confluence.v"))
        (Row (Ref "thm-predict") (Code "predict_settled, predict_static") (Code "Predict.v"))
        (Row (Ref "thm-state") (Code "state_confluence") (Code "StateConf.v"))
        (Row (Ref "thm-spawn") (Code "spawn_confluence") (Code "SpawnConf.v"))
        (Row (Ref "thm-dynamic") (Code "dynamic_confluence, static_assembly") (Code "Dynamic.v"))
        (Row (Ref "cor-restart") (Code "restart_invisible, back_to_old") (Code "Dynamic.v"))
        (Row (Ref "thm-compose") (Code "sum_hyps, service_confluence") (Code "Compose.v"))
        (Row (Ref "thm-react") (Code "pinv_stepR, final_agreeR, react_agree, react_confluence, react_static") (Code "ReactConf.v"))
        (Row (Ref "thm-react-two") (Span (Code "survive_no_hit, hit_loses, react_survival") "; " (Code "two_survive, two_agree"))
             (Span (Code "ReactSurv.v") ", " (Code "ReactTwo.v")))
        (Row (Ref "ex-race") (Code "upstream_race, two_survive_U") (Code "ReactRace.v"))
        (Row (Ref "thm-scoped")
             (Code "scoped_bounded, scoped_total, scoped_above, scoped_rank, scoped_nospawn, scoped_copair")
             (Code "Derived.v"))
        (Row (Ref "cor-scoped") (Code "scoped_ind") (Code "Derived.v"))
        (Row (Ref "thm-checked") (Code "checked_bounded, checked_total") (Code "Derived.v"))
        (Row (Ref "thm-provok")
             (Code "provok_total, provinv_reachable, checked_no_self_fail, summary_confluence_checked, summary_static_checked")
             (Code "ProvCheck.v"))
        (Row (Ref "thm-fail-local") (Code "fail_step_local, unload_local, retire_local") (Code "Structured.v"))
        (Row (Ref "thm-reach")
             (Span (Code "reach_L1, reach_changed") "; " (Code "state_frame, reach_L2_L3, measure_frame")
                   "; " (Code "reach_L1_multi, reach_L1_unsettled") "; " (Code "reach_L1_react, reach_react")
                   "; " (Code "reach_L2_L3_react"))
             (Span (Code "Reach.v") ", " (Code "ReachState.v") ", " (Code "ReachMulti.v") ", "
                   (Code "ReachReact.v") ", " (Code "ReachStateR.v")))
        (Row (Ref "thm-tight") (Span (Code "reach_L5, cone_actual_in") "; " (Code "reach_L5_react"))
             (Span (Code "ReachTight.v") ", " (Code "ReachTightR.v")))
        (Row (Ref "thm-mono")
             (Code "act_mono, add_keeps, remove_only_off, add_frame, remove_frame, impact_exact, settled_frame")
             (Code "Locality.v"))
        (Row (Ref "thm-cost") (Span (Code "fiber_bound, fiber_pre") "; " (Code "cost_bound, reach_L3_bound"))
             (Span (Code "ReachFiber.v") ", " (Code "ReachCost.v")))
        (Row (Ref "thm-once")
             (Span (Code "reach_L4, reach_L4_react") "; " (Code "reach_L4_exists, reach_L4_reachable, reach_L4_tfirst")
                   "; " (Code "reach_L4_rank, reach_L4_lowest") "; " (Code "reach_L4_patient, patient_exists, reach_L4_exists_spawn")
                   "; " (Code "reach_L4_safe, reach_L4_nofail, reach_L4_react_safe"))
             (Span (Code "ReachOnce.v") ", " (Code "ReachExists.v") ", " (Code "ReachRank.v") ", "
                   (Code "ReachPatient.v") ", " (Code "ReachSafe.v")))
        (Row (Ref "ex-twice")
             (Span (Code "two_inputs") "; " (Code "twice, twice_rank") "; " (Code "twice_unsafe, twice_not_patient, twice_rank_not_patient"))
             (Span (Code "ReachTwice.v") ", " (Code "ReachSpawn.v") ", " (Code "ReachSafe.v") ", " (Code "ReachPatient.v")))
        (Row (Ref "thm-fail") (Code "predict_failed, fail_absent, fail_two, fail_dependent") (Code "FailAbsent.v"))
        (Row (Ref "thm-recover") (Code "root_stays, recover_visible, active_iff_visible, root_predict, root_predict_rank, recover_auto, failed_step, failed_stays, b_recovers")
             (Span (Code "Explain.v") ", " (Code "Examples/ExplainEx.v")))
        (Row (Ref "thm-cloc")
             (Span (Code "closure_agree, closure_binds, closure_agree_run") "; "
                   (Code "predict_failed_loc, fail_absent_loc, fail_two_loc, fail_dependent_loc, failok_global") "; "
                   (Code "closure_state, closure_stateR, closure_quiet"))
             (Span (Code "ClosureLoc.v") ", " (Code "FailLoc.v") ", " (Code "ClosureProj.v")))
        (Row (Ref "thm-liveloc") (Code "finitely_many_U, local_progress, eventually_settled, eventually_settled_wf, settles_for_good") (Code "LiveLoc.v"))
        (Row (Ref "thm-recloc") (Code "summary_recovery_loc, recovery_loc_from_init, recovery_loc_present") (Code "RecoveryLoc.v"))
        (Row (Ref "thm-open") (Code "open_confluence, open_static, link_checked, link_confluence, incremental") (Code "OpenWorld.v"))
        (Row (Ref "thm-subst")
             (Span (Code "step_rel, run_rel, rel_quiet, rel_settled, rel_nofailed, rel_indist, subst_one, subst_midrun") "; "
                   (Code "subst_skip, subst_skip_back, subst_one_skip, catch_up, subst_skip_quiet") "; "
                   (Code "summary_live_subst, summary_recovery_subst, summary_confluence_subst") "; "
                   (Code "drun_back, settled_back, confluence_back"))
             (Span (Code "Subst.v") ", " (Code "SubstSkip.v") ", " (Code "SubstSummary.v") ", " (Code "SubstConclude.v")))
        (Row (Ref "ex-subst") (Span (Code "subst_prepend") "; " (Code "subst_handles") "; " (Code "subst_counter, subst_bare, bare_conclusions, bare_instance"))
             (Span (Code "Examples/SubstOn.v") ", " (Code "Examples/SubstHandle.v") ", " (Code "Examples/SubstCounter.v")))
        (Row (Ref "thm-migrate") (Span (Code "rel_migrate, migrate_midrun, migrate_one, migrate_observe") "; " (Code "handles_migrate"))
             (Span (Code "Migrate.v") ", " (Code "Examples/MigrateHandle.v")))
        (Row (Ref "thm-events")
             (Span (Code "hook_exact, reg_holder_unique, emit_exact, emit_only_active, emit_runs, emit_runs_reachable") "; "
                   (Code "bus_react_survival, emit_survival, emit_survival_quiet") "; "
                   (Code "emit_order, emit_fifo, begin_any_order, retired_never_runs") "; " (Code "late_processing, emit_always_runs"))
             (Span (Code "Events.v") ", " (Code "EventsSurv.v") ", " (Code "EventsOrder.v") ", " (Code "Examples/EmitInFlight.v")))
        (Row (Ref "thm-safety") (Code "summary_wf") (Code "Summary.v"))
        (Row (Ref "thm-liveness") (Code "summary_live") (Code "Summary.v"))
        (Row (Ref "thm-sum-recovery") (Code "summary_recovery") (Code "Summary.v"))
        (Row (Ref "thm-sum-confluence") (Code "summary_confluence, summary_static") (Code "Summary.v"))
        (Row (Ref "thm-clean") (Code "summary_clean0") (Code "Summary.v"))
        (Row (Ref "thm-unified") (Span (Code "unified_clauses, unified") "; " (Code "store_clauses, store_no_contract"))
             (Span (Code "Unified.v") ", " (Code "Examples/UnifiedStore.v")))
        (Row (Ref "thm-closure")
             (Code "witnessed_submonoid, pdiamond_witnessed, pbind_witnessed")
             (Span (Code "EffectFun.v") ", " (Code "Bridge.v")))
        (Row (Ref "thm-denote") (Code "denote_witnessed") (Code "Bridge.v"))
        (Row (Ref "thm-lone") (Code "lone_denote") (Code "Bridge.v"))
        (Row (Ref "sec-observe")
             (Code "indist_admissible, admissible_indist, wb_indist, bus_no_commute")
             (Code "Observe.v")))
   (P "几点说明.")
   (Ul (Li "恢复精确性证明中的两个不变式在Rocq中分别是" (Code "R") "和" (Code "Prov")
           "; 把撤销独立的两条 (" (Q "不在乎撤销") "和" (Q "逆可交换") ") 推广到一串逆的引理是"
           (Code "shifted_all") "和" (Code "commute_all") ".")
       (Li "合流假设 (" (Ref "def-confhyps") ") 是" (Code "Compose.v") "中的" (Code "ConfHyps")
           ", " (Q "相关可交换") "中的状态集合是" (Code "ServiceSeq.v") "中归纳定义的" (Code "After") ".")
       (Li "终止证明中的度量 (" (Ref "def-measure") ") 是" (Code "Termination.v") "中的" (Code "mu") "和" (Code "Phi")
           ", 字典序是" (Code "lexR") ".")
       (Li "服务状态合流证明中的理想轨迹是" (Code "Episode.v") "中的" (Code "Tr") ".")
       (Li (Code "Bridge.v") "还证明了: 论文的定义44蕴涵本文的假设(H) (" (Code "paper_hind")
           "); 定义44加上合流假设中的" (Q "良好") ", " (Q "逆与状态无关") "和" (Q "令牌无关")
           "蕴涵合流假设 (" (Code "paper_confhyps")
           "), 定义44本身只给出" (Q "相关可交换") ".")
       (Li "形式化中的程序不按键集索引 (" (Code "Calculus.v") "中的" (Code "Prog")
           "), 键的限制是" $L-Step "中的检查: 操作的键不在" $d "中且不归自己提供时带错误"
           $EUnresolved ", 提供的键不在" $p "中时带错误" $EConflict
           ". 正文按键集索引的程序是其特例: 对它们, 操作的键总在" (&union $d $p)
           "中, 提供的键总在" $p "中.")
       (Li "进展, 终止和合流的形式证明以可达状态满足的若干不变式为前提 ("
           (Code "Inv2") ", " (Code "TInv") ", " (Code "CInv") ", " (Code "PInv") ", " (Code "SLInv")
           "), 正文直接陈述为可达状态; 对应的推论是" (Code "progress_reachable")
           ", " (Code "termination_reachable") ", " (Code "no_infinite_run_reachable") ", 以及" (Code "Dynamic.v") "中的" (Code "drun_inv") ".")
       (Li (Ref "cor-scoped") "的第2条在Rocq中是" (Code "scoped_ind") "; 第3条 (合流假设的传递) 只在正文中证明.")
       (Li "形式化的覆盖范围与正文一致: " (Ref "thm-control") "到" (Ref "thm-dynamic") "不含" $O-React
           ", 含反应的合流在" (Ref "sec-react") "; 比较两次执行的合流结果都只允许对根fiber用" $O-Dispose
           "; 控制层和服务状态两层假设没有spawn; " (Ref "thm-lone") "只对单独加载的fiber成立.")
       (Li "波及范围一节的定理在Rocq中按名字陈述" (Q "在波及集外") ": 核心不用排中律, 波及集的成员关系不可判定, 所以写成否定形式"
           (Q "不可能在波及集内") ". " (Ref "thm-mono") "第3条的结论相应带双重否定.")
       (Li (Ref "thm-react") "中留下的反应是" (Code "Rx") ", 条件2是" (Code "RxMatch") "; "
           (Ref "thm-react-two") "第1条中的上游锥是" (Code "Cone") ", 命中是" (Code "Hit")
           ", 第2条的执行是" (Code "QRun") "."))
   (P "Rocq中的命名与正文不完全一致, 对应如下. 特别注意组件表: 正文的" $comp "在Rocq中是"
      (Code "prog") ", 而Rocq中的" (Code "comp") "是fiber记录的字段, 即正文的" c_n ".")
   (Tab (HRow "本文" "Rocq" "说明")
        (Row (Span "组件表" $comp) (Code "prog") (Code "Calculus.v"))
        (Row (Span "fiber的组件" c_n) (Span "字段" (Code "comp"))
             (Span (Code "Preservation.v") "等处记作" (Code "fcomp")))
        (Row (Span "带作用域的组件表" $compS) (Code "scoped") (Code "Derived.v"))
        (Row (Span (app $d $c) ", " (app $p $c)) (Span (Code "deps") ", " (Code "provs"))
             (Span "都是列表; 对fiber另有" (Code "fdeps") ", " (Code "fprovs")))
        (Row (Span $Done ", " $Fail ", " $Call ", " $Provide ", " $Spawn)
             (Code "PDone, PFail, POp, PProvide, PSpawn") "")
        (Row $simeq (Code "st_eq") (Span "服务记录的其余字段同名"))
        (Row (Span "可能相遇" (_ $meet $k)) (Code "CoPair k") (Code "Recovery.v"))
        (Row (Span $F ", " $B) (Code "fibers, binds")
             (Span "状态中另有两个幽灵字段" (Code "oplog") ", " (Code "inilog") ", 规则不读它们"))
        (Row (Span "fiber的" $pi ", " $tau ", " $theta) (Code "parent, disposed, life")
             (Span $root "是" (Code "None")))
        (Row (Span "绑定的" $iota ", " $q ", " $s) (Code "pid, owner, bst") "")
        (Row (Span "错误中的" $ok ", " $target "中的" $bottom) (Code "None") "")
        (Row (Span "视图" $omega) (Span (Code "View") ", 即" (Code "list (K * nat)"))
             (Span "按" (Code "deps") "的顺序排列"))
        (Row (Span $O-Insert ", " $L-Step "等标签") (Code "OInsert, LStep, …") "去掉连字符"))
   )))
