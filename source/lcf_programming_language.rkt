#lang racket
(provide lcf_programming_language.html)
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
        (list (link (car x)) ", " (cadr x))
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
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define (Center . html*)
  (keyword-apply Div '(#:attr*) '(((style "text-align: center"))) html*))
(define (Txt . x*)
  (apply : (map (lambda (x) (if (string? x) (Mtext x) x)) x*)))
(define (Tab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define (Lines . x*)
  (apply Tab "left" (map list x*)))
(define $quad (Mspace #:attr* '((width "1em"))))
(define (Side . x*) (: $quad (apply Txt x*)))
(define (Ind k . x*) (apply : (Mspace #:attr* `((width ,(format "~aem" k)))) x*))
(define (Lbl s) (Mtext (string-append "(" s ")")))
(define (Rules . row*)
  (apply Tab #:attr* '((columnspacing "2em")) "left left" row*))
(define (Steps . row*)
  (apply Tab "right center left left" row*))
(define split2 (&split 2))
(define (Chain . x*) (apply : x*))
(define split04 (&split 0.4))
;terms
(define (Ap . x*) (apply split04 x*))
(define (Comb . x*) (par0 (apply Ap x*)))
(define (Lam x . M*) (: $lambda x (apply Ap M*)))
(define (Abs x . M*) (par0 (apply Lam x M*)))
(define (Subst N x M) (: (bra0 (&/ N x)) M))
(define (Upd r d x) (: r (bra0 (&/ d x))))
(define (Inst M) (__ M (Mo "~")))
(define (Ty . x*) (apply tu0 x*))
(define (Fn s t) (par0 (&-> s t)))
(define (Va i s) (_^ $alpha i s))
(define $FV (Mi "FV"))
(define (FV M) (app $FV M))
(define $level (Mi "level"))
(define (level s) (app $level s))
(define (Kw s) (Mi s #:attr* '((mathvariant "italic"))))
(define $ttv (Kw "tt"))
(define $ffv (Kw "ff"))
(define $cond (Mi "&sup;" #:attr* '((mathvariant "normal"))))
(define (Cond s) (_ $cond s))
(define $pcond (Mi ":&sup;" #:attr* '((mathvariant "normal"))))
(define (PCond s) (_ $pcond s))
(define (Y_ s) (_ $Y s))
(define (Yn s n) (_^ $Y s (par0 n)))
(define (Om s) (_ Ω s))
(define $p1 (: (Mo "+" #:attr* '((form "prefix"))) $1))
(define $m1 (: (Mo "&minus;" #:attr* '((form "prefix"))) $1))
(define $plus1 (par0 $p1))
(define $minus1 (par0 $m1))
(define $pm1 (par0 (: (Mo "&plusmn;" #:attr* '((form "prefix"))) $1)))
(define (k_ n) (_ $k n))
(define (If_ s a b c) (Ap (if s (_ (Kw "if") s) (Kw "if")) a (Kw "then") b (Kw "else") c))
(define $AND (Mi "AND"))
(define $NEG (Mi "NEG"))
(define $EQ (Mi "EQ"))
(define $OR (Mi "OR"))
(define $EN (Mi "EN"))
(define (EN s) (^ $EN s))
(define $FIRST (Mi "FIRST"))
(define $SECOND (Mi "SECOND"))
(define $SIZE (Mi "SIZE"))
(define $COMP (Mi "COMP"))
(define $vee (Mo "&or;"))
(define (Hole) (bra0 $))
;languages and evaluation
(define $sPA (Mi "PA"))
(define $sDA (Mi "DA"))
(define $sPAE (: (Mi "PA") $+ $exists))
(define (Ls s) (_ $L:script s))
(define $LA (Ls $A:normal))
(define $L0 (Ls $0))
(define $LPA (Ls $sPA))
(define $LDA (Ls $sDA))
(define $LPAE (Ls $sPAE))
(define $Eval (Mi "Eval"))
(define (Eval s M) (app (_ $Eval s) M))
(define (->_ s) (__ $-> s))
(define (->*_ s) (__^^ $-> s $*))
(define ((red s) . x*) (apply (make-infix (->_ s) 'red) x*))
(define ((red* s) . x*) (apply (make-infix (->*_ s) 'red*) x*))
(define ((redr s) . x*) (apply (make-infix (_ $-> s) 'redr) x*))
(define ((redr* s) . x*) (apply (make-infix (_^ $-> s $*) 'redr*) x*))
(define &->L (red $L:script))
(define &->L* (red* $L:script))
(define &->LA (red $LA))
(define &->A (redr $A:normal))
(define &->A* (redr* $A:normal))
(define &->PA (redr $sPA))
(define &->PA* (redr* $sPA))
(define &->E (redr $exists))
(define &->E* (redr* $exists))
;semantics
(define $Hat (Mo "^"))
(define (Hat x) (^^ x $Hat))
(define $Ah (Hat $A:script))
(define $Bh (Hat $B:script))
(define (Den A M) (: A (&db0 M)))
(define (App f . x*) (foldl (lambda (x acc) (app acc x)) f x*))
(define (Sb A s) (_ A s))
(define $AsA (Sb $A:script $A:normal))
(define $AhA (Sb $Ah $A:normal))
(define $A1 (Sb $A:script $1))
(define $Ah1 (Sb $Ah $1))
(define $A2 (Sb $A:script $2))
(define $Ah2 (Sb $Ah $2))
(define $APA (Sb $A:script $sPA))
(define $AhPA (Sb $Ah $sPA))
(define $AhDA (Sb $Ah $sDA))
(define $AP1 (Sb $A:script (Mi "P1")))
(define $AP2 (Sb $A:script (Mi "P2")))
(define $AhP1 (Sb $Ah (Mi "P1")))
(define $AhP2 (Sb $Ah (Mi "P2")))
(define $APAE (Sb $A:script $sPAE))
(define $AhPAE (Sb $Ah $sPAE))
(define $UD (: $Cup (cur0 $D_sigma)))
(define $Env (Mi "Env"))
(define $Terms (Mi "Terms"))
(define $Comp (Mi "Comp"))
(define (Comp s) (_ $Comp s))
(define $Id (Mi "Id"))
(define (Id s) (_ $Id s))
(define (Ap^ s t) (_^ (Mi "Ap") t s))
(define (Ap^^ s t) (_^ (Mi "Ap") t (: (Mo "&prime;") s)))
(define (Phi_ s) (_ Φ s))
(define (Psi_ s) (_ Ψ s))
(define $Tp (^ $T:bold $+))
(define $Np (^ $N:bold $+))
(define $Vp (^ $V $+))
(define $D_io (_ $D (Ty $o $o $o)))
;order
(define $sqsupe (Mo "&sqsupe;"))
(define $nsqsube (Mo "&nsqsube;"))
(define $nsqsupe (Mo "&nsqsupe;"))
(define $approx (Mo "&approx;"))
(define $nequiv (Mo "&nequiv;"))
(define $napprox (Mo "&napprox;"))
(define $pce (Mo "&preccurlyeq;"))
(define $osqsube (__ (Mo "&sqsube;") (Mo "~")))
(define $o* (Mo "&compfn;"))
(define $setminus (Mo "&setminus;"))
(define-infix*
  (&sqsupe $sqsupe)
  (&nsqsube $nsqsube)
  (&nsqsupe $nsqsupe)
  (&approx $approx)
  (&pce $pce)
  (&osqsube $osqsube)
  (&o* $o*)
  (&setminus $setminus)
  (&vee $vee))
(define ((sr op s) . x*) (apply (make-infix (_ op s) 'sr) x*))
(define &apL (sr $approx $L:script))
(define &osqL (sr $osqsube $L:script))
(define &sqAc (sr $sqsube $A:script))
(define &eqAc (sr $equiv $A:script))
(define &sqA (sr $sqsube $A:normal))
(define &sq1 (sr $sqsube $1))
(define &sq2 (sr $sqsube $2))
(define &osqA (sr $osqsube $A:normal))
(define &apA (sr $approx $A:normal))
(define &sqAPA (sr $sqsube $APA))
(define &nsqAPA (sr $nsqsube $APA))
(define &eqAPA (sr $equiv $APA))
(define &osqPA (sr $osqsube $sPA))
(define &apPA (sr $approx $sPA))
(define &eqPA (sr $equiv $sPA))
(define &sqPA (sr $sqsube $sPA))
(define &sqAh (sr $sqsube $Ah))
(define &nsqAh (sr $nsqsube $Ah))
(define &eqAh (sr $equiv $Ah))
(define $Sqcup (Mo "&bigsqcup;"))
(define lub (make-bigop $Sqcup))
(define (Lub . x*) (: $Sqcup (apply : x*)))
(define (Step . x*) (par0 (apply &rArr x*)))
(define (SetOf . x*) (cur0 (apply : x*)))
(define (St a . b*) (cur0 (&: a (apply : b*))))
(define $hash (Mo "#"))
(define ((apart s) . x*) (apply (make-infix (^ $hash s) 'apart) x*))
(define (Hs s) (^ (Mi "#") s))
(define (Hn n s) (_^ (Mi "#") n s))
(define (e_ n s) (_^ $e n s))
(define $sqcupd (^^ (Mo "&sqcup;") (Mo "&middot;")))
;diagrams
(define (diagram w h . svg*)
  (keyword-apply
   Svg
   '(#:attr*)
   `(((width ,(n2s w))
      (height ,(n2s h))
      (viewBox ,(format "0 0 ~a ~a" w h))
      (stroke "black")
      (fill "none")
      (style "display: block; margin: auto;")))
   svg*))
(define (:math x y #:w [w 60] #:h [h 24] . x*)
  `(foreignObject ((x ,(n2s (- x (/ w 2)))) (y ,(n2s (- y (/ h 2))))
                   (width ,(n2s w)) (height ,(n2s h)))
                  (div ((style "display: flex; align-items: center; justify-content: center; height: 100%; white-space: nowrap"))
                       . ,x*)))
(define (:seg x1 y1 x2 y2) (:line (pt x1 y1) (pt x2 y2)))
(define fig1
  (diagram 160 100
           (:math 40 14 $ttv)
           (:math 120 14 $ffv)
           (:math 80 88 $bottom)
           (:seg 45 26 77 76)
           (:seg 115 26 83 76)))
(define $infin (Mi "&infin;"))
(define (flat-N inf?)
  (apply diagram 260 110
         (:math 40 14 $0)
         (:math 90 14 $1)
         (:math 140 14 $..h)
         (:math 180 14 $n)
         (:math 215 14 $..h)
         (:math 130 96 $bottom)
         (:seg 45 26 126 84)
         (:seg 92 26 128 84)
         (:seg 178 26 133 84)
         (:math 120 55 $..h)
         (:math 170 55 $..h)
         (if inf?
             (list (:math 245 14 $infin)
                   (:seg 241 26 135 84)
                   (:seg 180 26 180 50)
                   (:seg 180 60 134 84))
             '())))
(define fig2 (flat-N #f))
(define fig3 (flat-N #t))
(define fig4
  (diagram 400 170
           (:math 70 30 $T)
           (:math 30 85 $ffv)
           (:math 110 85 $ttv)
           (:math 70 140 $bottom)
           (:seg 64 40 36 74)
           (:seg 76 40 104 74)
           (:seg 36 96 64 130)
           (:seg 104 96 76 130)
           (:math 280 14 $T)
           (:math 210 85 $0)
           (:math 250 85 $1)
           (:math 290 85 $2)
           (:math 315 85 $..h)
           (:math 345 85 $n)
           (:math 375 85 $..h)
           (:math 280 158 $bottom)
           (:seg 276 26 213 74)
           (:seg 278 26 252 74)
           (:seg 280 26 290 74)
           (:seg 284 26 342 74)
           (:seg 213 96 276 146)
           (:seg 252 96 278 146)
           (:seg 290 96 280 146)
           (:seg 342 96 284 146)))
(define (:edge x1 y1 x2 y2 sign)
  (define mx (/ (+ x1 x2) 2))
  (define my (/ (+ y1 y2) 2))
  (G (:arrow (pt x1 y1) (pt x2 y2))
     (:math (if (< x2 x1) (- mx 12) (+ mx 12)) (- my 4) #:w 20 sign)))
(define fig5
  (diagram 440 250
           (Defs arrow-head)
           (:math 40 125 (: $lambda $alpha))
           `(path ((d "M 95 10 Q 70 125 95 240")))
           `(path ((d "M 415 10 Q 440 125 415 240")))
           (:math 230 25 #:w 90 (Comb $alpha $ttv (Om $o)))
           (:edge 220 37 172 80 $-)
           (:edge 240 37 278 80 $+)
           (:math 165 92 (Om $iota))
           (:math 285 92 #:w 90 (Comb $alpha (Om $o) $ttv))
           (:edge 275 104 232 145 $-)
           (:edge 295 104 333 145 $+)
           (:math 225 157 (Om $iota))
           (:math 340 157 #:w 90 (Comb $alpha $ffv $ffv))
           (:edge 330 169 290 210 $-)
           (:edge 350 169 383 210 $+)
           (:math 283 222 $k_i)
           (:math 388 222 (Om $iota))))
(define (TruthTable corner cols . rows)
  (define pad "padding: 2px 10px; text-align: center")
  (define (cell style x) (Td #:attr* `((style ,(string-append pad "; " style))) x))
  (apply CTable
         (apply Tr (cell "border-right: 1px solid; border-bottom: 1px solid" corner)
                (map (lambda (c) (cell "border-bottom: 1px solid" c)) cols))
         (map (lambda (r)
                (apply Tr (cell "border-right: 1px solid" (car r))
                       (map (lambda (c) (cell "" c)) (cdr r))))
              rows)))
(define lcf_programming_language.html
  (TnTmPrelude
   #:title "作为编程语言的LCF"
   #:css "styles.css"
   (H1. "作为编程语言的LCF")
   (P "G. D. Plotkin (University of Edinburgh人工智能系). 原文标题为"
      (Q "LCF considered as a programming language")
      ", 载于Theoretical Computer Science 5 (1977) 223-255, "
      "由Robin Milner推荐, 1975年7月收稿.")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("operational / denotational semantics" "操作语义 / 指称语义")
     ("behaviour (of a program)" "(程序的)行为")
     ("operational equivalence / quasi-ordering" "操作等价 / 拟序")
     ("fully abstract" "完全抽象的")
     ("ground type / level (of a type)" "基本类型 / (类型的)层级")
     ("immediate reduction relation" "直接归约关系")
     ("combination / abstraction" "组合 / 抽象")
     ("head normal form" "头规范形式")
     ("complete partial order (cpo) / directed" "完全偏序 (cpo) / 有向的")
     ("collection of domains" "domain族")
     ("interpretation (standard / general)" "(标准 / 一般)解释")
     ("computable / computability" "可计算的 / 可计算性")
     ("active subprogram / activity lemma" "活跃子程序 / 活跃性引理")
     ("parallel conditional" "并行条件")
     ("finite element" "有限元")
     ("consistently complete / algebraic (cpo)" "一致完备的 / 代数的 (cpo)")
     ("definable / definability theorem" "可定义的 / 可定义性定理")
     ("pointwise ordered" "逐点有序的")
     ("monomorphism / weak initial object" "单态射 / 弱初始对象")
     ("apartness relation" "分离关系")
     ("sequential function" "顺序函数")
     ("concrete datatype" "具体数据类型"))
    'align "center")
   (H2 "摘要")
   (P "本文研究基于LCF的一个简单编程语言的指称语义与操作语义之间的联系. "
      "它从程序的行为与其指称之间的联系开始. 原来, 在若干种可能的语义中的任何一种之下, "
      "一个程序指称" $bottom "当且仅当它不终止. 由此可知, 如果两个项在这些语义之一中有相同的指称, "
      "那么它们在所有上下文中都有相同的行为. 对于所有这些语义, 逆命题都不成立. "
      "然而, 如果扩展这个语言, 允许某些并行机制, 那么行为等价确实与所考虑的语义之一中的指称等价重合, "
      "因此这个语义可以称为" (Q "完全抽象的") ". 接着我们给出一个联系, "
      "它实际上仅从行为出发就在同构的意义下确定了语义. 反过来, 通过允许更多的并行机制, "
      "完全抽象的语义的每个r.e.元都变得可定义, 从而在可相互定义的意义下, "
      "由语义的domain的r.e.元的集合刻画了这个编程语言.")
   (H2. "引论")
   (P "我们在这里研究基于LCF " (Cites 3 5) " 的一个简单编程语言的操作语义与指称语义之间的一些联系. "
      "虽然这个语言本身与常用的语言相去甚远, 但我们确实希望, "
      "所研究的这类联系对于研究那些语言也会有所启发.")
   (P "第一个联系是程序的行为与其指称的性质之间的关系. 对我们来说, "
      "一个程序将是某个LCF中基本类型的项, 这个LCF的逻辑外常量是算术的. "
      "(这些常量的其他可能性留待后面考虑.) 程序的行为由一个求值函数给出, "
      "它指明程序是否终止, 以及终止时的值. 我们将证明一个程序终止当且仅当它不指称"
      $bottom ". 如果它终止, 其值就是其指称所指定的值.")
   (P "这类定理已经在其他情形下得到了证明. 例如, " (Cites 10) " 考虑了递归方程组, "
      (Cites 1) " 考虑了纯LISP, " (Cites 4) " 考虑了一个比ALGOL 60表达能力更强的语言MAL.")
   (P "然而, 以这种方式可以有不止一个指称语义与给定的操作语义相联系. "
      "第二个联系提出了严格得多的要求. 两个项 (更一般地, 语言规范中同一句法范畴的两个成员) "
      "是指称等价的, 当且仅当它们在任何环境中都指称同一事物. 很自然地可以规定, "
      "两个项是操作等价的, 如果其中任何一个都可以从一个程序中移除并替换为另一个, "
      "而不改变程序的行为. 这些等价关系是由以类似方式定义的拟序诱导的. "
      "我们发现语义等价 (拟序) 蕴涵操作等价 (拟序), 但反之不然. "
      "原因在于指称语义允许需要并行机制才能实现的函数, 而编程语言是确定性的. "
      "然而, 我们现在可以根据各种等价关系或拟序, 考察不同指称语义与操作语义的接近程度, "
      "从而对它们加以区分.")
   (P "向编程语言中加入有限的并行机制, 就得到了所有这些关系的完全一致. "
      "所考虑的这种并行性不允许并行计算产生不一致 (不同) 的结果. "
      "寻找一个拟序与确定性的操作拟序恰好对应的指称语义, 仍然是一个未解决的问题.")
   (P "尽管很可能有不止一个指称语义能给出与操作语义相同的拟序, "
      "但我们为带有一些并行机制的语言所给出的指称语义可以在同构的意义下被刻画为"
      "最小的这种指称语义, 其含义将在后面描述.")
   (P "最后, 我们可以考虑操作语义是如何由指称语义决定的. 显然, "
      "所考虑的第一个联系回答了这个问题, 因为如果这个联系要成立, 求值函数就被完全确定了. "
      "沿着同样的思路, 一个更有趣的问题是: 在保持指称语义的domain不变的情况下, "
      "我们是否应当向编程语言中添加什么东西. 所涉及的domain的递归可枚举元 (见下文) "
      "构成了一个值得考虑的自然的类. 事实证明, 虽然所有的闭项确实都定义了r.e.元, "
      "但并非所有的r.e.元都是可定义的. 然而, 再添加一种并行机制, "
      "既能保持迄今为止确立的所有良好性质, 又允许定义全部且仅仅是r.e.元. "
      "当然, 这一切其实都是递归论, 并且确实延续了Scott " (Cites 7)
      " 的某些工作, 他的可定义性结果需要一个不连续的搜索算子. "
      "但它也表明了人们可以如何利用指称语义来发现那些可能被语言设计者无意中遗漏的机制.")
   (P "当然, 我们本可以不发明这个编程语言, 而直接用LCF来解释这些结果. "
      "然而, 我们感到它们例示了一个研究编程语言的纲领, 事实上, "
      "这个纲领是我们从Wadsworth " (Cites 11 12) " 那里学到的. 特别地, 我们认为对于PCF而言, "
      (Ref "thm-termination") "和" (Ref "thm-full-abstraction")
      "类似于他关于" $lambda "演算的相应定理. " (Ref "thm-termination")
      "对应于这样的事实: 在" (: $lambda $beta $eta) "演算的标准Scott模型中, "
      "一个闭项指称" $bottom "当且仅当它没有头规范形式. 头规范形式是一种弱规范形式, "
      "它比通常的规范形式更好地捕捉了我们关于" $lambda "演算的不终止的直觉. "
      (Ref "thm-full-abstraction") "(2) 对应于这样的事实: 在该模型中, "
      "两个项有相同的指称, 当且仅当将其中一个嵌入某个上下文得到的项有头规范形式, "
      "当且仅当将另一个嵌入同一上下文得到的项也有头规范形式; "
      (Ref "thm-full-abstraction") "(1) 对应于一个类似的事实. 然而, 除了下面对"
      (^ $Y (par0 $n)) "的使用之外, 证明方法并不直接类似.")
   (H2. "编程语言PCF")
   (P "PCF是一个可计算函数的编程语言, 它基于LCF, 即Scott的可计算函数逻辑 " (Cites 3)
      ". PCF的句法就是LCF的句法, 只不过只考虑项, 并且其中一些项被挑选出来作为程序.")
   (P (Em "类型") "的集合是包含" $iota ", " $o ", 并且只要包含" $sigma "和" $tau
      "就包含" (Fn $sigma $tau) "的最小集合. 希腊字母" $sigma "和" $tau "取遍类型, "
      (Ty $sigma_1 $..h $sigma_n $tau) "是"
      (par0 (&-> $sigma_1 (: (par0 (&-> $sigma_2 (: $..c (par0 (&-> $sigma_n $tau)) $..c))))))
      " " (par0 (&>= $n $0)) " 的缩写, " $iota "和" $o "是" (Em "基本")
      "类型 (分别是个体的类型和真值的类型). 类型的" (Em "层级") "定义为: "
      (&= (level $iota) (level $o) $0) "且"
      (&= (level (&-> $sigma $tau)) (&+ $1 (appl $max (level $sigma) (level $tau)))) ".")
   (P "从一集常量" $L:script "出发, 每个常量有一个固定的类型, 并且每个类型有可数无穷多个变量"
      (Va $i $sigma) " " (par0 (&>= $i $0)) ", " (Em (: $L:script "项")) "由以下规则给出:"
      (Ol #:attr* '((type "1"))
          (Li "每个变量" (Va $i $sigma) "都是类型为" $sigma "的" $L:script "项.")
          (Li "每个类型为" $sigma "的常量都是类型为" $sigma "的" $L:script "项.")
          (Li "如果" $M "和" $N "分别是类型为" (Fn $sigma $tau) "和" $sigma "的"
              $L:script "项, 那么" (Comb $M $N) "是类型为" $tau "的" $L:script "项.")
          (Li "如果" $M "是类型为" $tau "的" $L:script "项, 那么" (Abs (Va $i $sigma) $M)
              "是类型为" (Fn $sigma $tau) "的项 " (par0 (&>= $i $0)) ".")))
   (P "当" $L:script "可以从上下文中理解时, 不必用它作前缀. 字母" $M "和" $N
      ", 以及偶尔还有其他大写字母, 可能带有表示类型的后缀, 将取遍" $L:script "项; "
      $c "取遍" $L:script ", " $alpha "取遍变量; " $x ", " $y ", " $z "有时是类型" $iota
      "的元变量, " $p "和" $q "有时是类型" $o "的元变量.")
   (P (FV $M) ", 即" $M "中自由变量的集合, 定义为:"
      (MB (Lines (split2 (: (&= (FV (Va $i $sigma)) (cur0 (Va $i $sigma))) ";")
                         (: (&= (FV $iota) $empty) ";")
                         (: (&= (FV (Comb $M $N)) (&cup (FV $M) (FV $N))) ";"))
                 (: (&= (FV (Abs (Va $i $sigma) $M)) (&setminus (FV $M) (cur0 (Va $i $sigma)))) "."))))
   (P "若" (&= (FV $M) $empty) ", 则称项" $M "是" (Em "闭的") ", 否则称它是" (Em "开的") ".")
   (P "形如" (Comb $M $N) "的项称为" (Em "组合") ", 有时会省略其括号, 此时理解为向左结合; "
      "形如" (Abs $alpha $M) "的项是" (Em "抽象") ". " (Em "上下文") "是其中带有一个或多个"
      (Q "洞") "的项, 写作" (: $C (bra0 (&cm $d* $..h $d*))) ". 可以用适当类型的项填充它们, 得到一个项: "
      (: $C (bra0 (&cm $M_1 $..h $M_n))) ". 我们省略形式定义.")
   (P (Subst $M_sigma (Va $i $sigma) $N) "是将" $N "中" (Va $i $sigma) "的所有自由出现代换为项"
      $M_sigma "的结果, 其中对" $N "的绑定变量做适当的改变, 使得" $M_sigma
      "的自由变量不会被绑定. 我们省略形式定义以及基本性质的推导.")
   (P (Em "程序") "是基本类型的闭" $L:script "项. 其想法是, 基本类型是数据类型, "
      "而程序 (通过操作语义) 产生数据. 其他项只有作为程序的子项才有意义.")
   (P "所考虑的所有语言" $L:script "都包含" $L0 ", 即" (Em "标准") "常量的集合. "
      "它们及其类型是:"
      (MB (Lines (: (&: $ttv $o) ",")
                 (: (&: $ffv $o) ",")
                 (: (&: (Cond $iota) (Ty $o $iota $iota $iota)) ",")
                 (: (&: (Cond $o) (Ty $o $o $o $o)) ",")
                 (: (&: (Y_ $sigma) (Fn (Fn $sigma $sigma) $sigma))
                    (Side "(每个" $sigma "一个)") "."))))
   (P "一般而言, 我们感兴趣的是一个算术语言" $LA ", 它还有:"
      (MB (Lines (: (&: $k_n $iota) (Side "(每个整数" (&>= $n $0) "一个)") ",")
                 (: (&: $plus1 (Fn $iota $iota)) ",")
                 (: (&: $minus1 (Fn $iota $iota)) ",")
                 (: (&: $Z (Fn $iota $o)) "."))))
   (P "操作语义由一个偏函数" (_ $Eval $L:script) "给出, 它从程序给出常量. "
      (_ $Eval $L:script) "借助项之间的一个" (Em "直接归约关系") (->_ $L:script) "定义如下:"
      (MB (: (&= (Eval $L:script $M) $c) (Side "当且仅当") $quad (&->L* $M $c)
             (Side "对任意程序" $M "和常量" $c) "."))
      "这里" (->*_ $L:script) "是" (->_ $L:script) "的传递自反闭包. 为了使这个定义有意义, 必须有: "
      (&->L* $M $c) "且" (&->L* $M $c^) "蕴涵" $c "与" $c^ "相同. "
      "{译注: 原文此处前一个箭头漏掉了星号.} 注意对于基本类型的常量" $c ", "
      (&= (Eval $L:script $c) $c) ".")
   (P (->_ $L:script) "的定义依赖于" $L:script ", 由一些规则给出. 它们总是包括:"
      (MB (Rules
           (list (Lbl "I1")
                 (: (split2 (: (&-> (Ap (Cond $sigma) $ttv $M_sigma $N_sigma) $M_sigma) ",")
                            (&-> (Ap (Cond $sigma) $ffv $M_sigma $N_sigma) $N_sigma))
                    (Side "(" $sigma "基本)") ","))
           (list (Lbl "I2")
                 (: (&->L (Ap (Y_ $sigma) $M) (Ap $M (Comb (Y_ $sigma) $M))) ","))
           (list (Lbl "I3")
                 (: (&->L (Comb (Abs $alpha $M) $N) (Subst $N $alpha $M)) ","))
           (list (Lbl "II1")
                 (: (&rule (&->L $M $M^) (&->L (Comb $M $N) (Comb $M^ $N))) ","))
           (list (Lbl "II2")
                 (: (&rule (&->L $M_o (_prime $M $o))
                           (&->L (Comb (Cond $sigma) $M_o) (Comb (Cond $sigma) (_prime $M $o))))
                    ".")))))
   (P "若" (&= $L:script $LA) ", 我们还添加:"
      (MB (Rules
           (list (Lbl "I4")
                 (: (&->LA (Ap $plus1 $k_m) (k_ (&+ $m $1))) (Side "(" (&>= $m $0) ")") ","))
           (list (Lbl "I5")
                 (: (&->LA (Ap $minus1 (k_ (&+ $m $1))) $k_m) (Side "(" (&>= $m $0) ")") ","))
           (list (Lbl "I6")
                 (: (split2 (: (&->LA (Ap $Z $k_0) $ttv) ",")
                            (&->LA (Ap $Z (k_ (&+ $m $1))) $ffv))
                    ","))
           (list (Lbl "II3")
                 (: (&rule (&->LA $N $N^) (&->LA (Comb $M $N) (Comb $M $N^)))
                    (Side "(若" $M "是" $p1 ", " $m1 "或" $Z ")") ".")))))
   (P "关系" (->_ $LA) "实际上是一个偏函数, 它在常量上无定义, 因此" (_ $Eval $LA)
      "是良定义的. 一般地, " (_ $Eval $LA) "缩写为" (_ $Eval $A:normal)
      ", 其他地方也会做类似的缩写. 这种风格的操作语义不同于SECD风格, "
      "尽管事实上可以给出一个等价的SECD型语义 (参见" (Cites 6) "). "
      "这里的操作语义是可证性关系的一部分, 例如, 若" (&->LA $M $N) ", 则" (&= $M $N)
      "在LCF加上算术公理 " (Cites 5) " 中是可证的. 注意, 由于 (I3) 和 (II1), "
      "函数调用是按名的而不是按值的.")
   (P "现在转到指称语义, 我们简要回顾一些定义和事实. 包含证明和其他定义的更完整的论述可见于 "
      (Cites 3) ", 我们沿用它并做了一些改动.")
   (P "由" $sqsube "偏序的集合" $D "的子集" $X "是" (Em "有向的") ", 当且仅当它非空, 并且"
      $X "中每对元素在" $X "中都有上界.")
   (P "偏序" (tu0 $D $sqsube) "是" (Em "完全偏序") " (cpo), 当且仅当它有一个最小元"
      (_ $bottom $D) " (若不致混淆则写作" $bottom "), 并且" $D "的每个有向子集" $X
      "都有最小上界" (: (_ $Sqcup $D) $X) " (若不致混淆则写作" (: $Sqcup $X) "). (在 "
      (Cites 3) " 中, Milner取的是在可数链的lub下的封闭性, 而不是有向集, "
      "但正如他所指出的, 那篇论文的全部内容在有向集之下的封闭性中都成立.)")
   (P "从cpo " $D "到另一个cpo " $E "的函数" (&: $f (&-> $D $E)) "是" (Em "连续的")
      ", 当且仅当对" $D "的所有有向子集" $X ", "
      (&= (app $f (: (_ $Sqcup $D) $X)) (: (_ $Sqcup $E) (St (app $f $x) (&in $x $X))))
      ". 那么" (par0 (&-> $D $E)) "中所有连续函数的集合" (bra0 (&-> $D $E))
      "在诱导的逐点序之下本身是一个cpo.")
   (P "以某种人为性为代价, 我们可以使用完全格来代替cpo. " (Ref "ex-lattice")
      "表明了如果以自然的方式使用它们会出什么问题. (完全格是一个每个子集都有lub的偏序; 若"
      $D ", " $E "是完全格 (因而是cpo), 那么" (bra0 (&-> $D $E)) "也是.)")
   (P (Em "PCF的domain族") "是一个cpo族" (cur0 $D_sigma) ", 每个类型一个, 使得"
      (&= (_ $D (&-> $sigma $tau)) (bra0 (&-> $D_sigma $D_tau))) ". 若" $D_o
      "是按图1排序的真值cpo " (&= $T:bold (cur0 (&cm $bottom $ttv $ffv))) ", 则称它是"
      (Em "标准的") ".")
   fig1
   (Center "图1.")
   (P "语言" $L:script "的一个" (Em "解释") "是一个PCF的domain族" (cur0 $D_sigma) "连同一个映射"
      (MB (&: $A:script (&-> $L:script $UD)))
      "它是尊重类型的; 也就是说, 如果" $c "是类型为" $sigma "的常量, 那么" (Den $A:script $c)
      "在" $D_sigma "中. 注意从句法实体过渡到指称实体时使用了装饰过的方括号.")
   (P "这样的解释是" (Em "标准的") ", 如果" (cur0 $D_sigma) "是标准的, " (&sup $L:script $L0) ", 并且:"
      (MB (Lines (: (&= (Den $A:script $ttv) $ttv) ",")
                 (: (&= (Den $A:script $ffv) $ffv) ",")
                 (: (&= (App (Den $A:script (Cond $sigma)) $p $x $y)
                        (Choice0 ($x (Txt "(若" (&= $p $ttv) ")"))
                                 ($y (Txt "(若" (&= $p $ffv) ")"))
                                 ($bottom (Txt "(若" (&= $p $bottom) ")"))))
                    (Side "(" (&in $p $D_o) ", " (&in (&cm $x $y) $D_sigma) "且" $sigma "基本)") ",")
                 (: (&= (App (Den $A:script (Y_ $sigma)) $f)
                        (: (__ (_ $Sqcup $D_sigma) (&>= $n $0)) (app (^ $f $n) $bottom)))
                    (Side "(" (&in $f (_ $D (Fn $sigma $sigma))) ")") "."))))
   (P "对于" $L0 "中类型为" $sigma "的常量" $c ", 每个" (Den $A:script $c) "都在" $D_sigma "中.")
   (P (Em "算术的标准domain族") "是按图2排序的"
      (&= $D_iota $N:bold (cur0 (&cm $bottom $0 $1 $..h))) "的标准族.")
   fig2
   (Center "图2.")
   (P (Em (: "算术语言" $LA "的标准解释")) "是算术的标准domain族" (cur0 $D_sigma) "连同标准解释"
      (MB (&: $AsA (&-> $LA $UD)))
      "使得:"
      (MB (Lines (: (&= (Den $AsA $k_n) $n) (Side "(" (&>= $n $0) ")") ",")
                 (: (&= (App (Den $AsA $plus1) $x)
                        (Choice0 ((&+ $x $1) (Txt "(" (&>= $x $0) ")"))
                                 ($bottom (Txt "(" (&= $x $bottom) ")"))))
                    (Side "(" (&in $x $D_iota) ")") ",")
                 (: (&= (App (Den $AsA $minus1) $x)
                        (Choice0 ((&- $x $1) (Txt "(" (&>= $x $1) ")"))
                                 ($bottom (Txt "(" (&= $x (&cm $bottom $0)) ")"))))
                    (Side "(" (&in $x $D_iota) ")") ",")
                 (: (&= (App (Den $AsA $Z) $x)
                        (Choice0 ($ttv (Txt "(" (&= $x $0) ")"))
                                 ($ffv (Txt "(" (&> $x $0) ")"))
                                 ($bottom (Txt "(" (&= $x $bottom) ")"))))
                    (Side "(" (&in $x $D_iota) ")") "."))))
   (P "给定" $L:script "的一个解释" (ang0 (&cm (cur0 $D_sigma) $A:script)) ", 我们就得到"
      $L:script "的一个指称语义" $Ah ".")
   (P "首先, " (Em "环境") "的集合" $Env "是从变量的集合到" $UD
      "的尊重类型的函数的集合. " $rho "取遍它. 若" (&in $x $D_sigma) ", 则"
      (Upd $rho $x (Va $i $sigma)) "是这样的环境" $rho^ ":"
      (MB (&= (: $rho^ (&db0 $alpha))
              (Choice0 ($x (Txt "(" (&= $alpha (Va $i $sigma)) ")"))
                       ((: $rho (&db0 $alpha)) (Txt "(" (&!= $alpha (Va $i $sigma)) ")")))))
      "{译注: 原文此处第一种情形的值误印为" $d ".}")
   (P "指称语义" (&: $Ah (&-> $Terms (par0 (&-> $Env $UD)))) "定义为:"
      (MB (Lines (: (&= (App (Den $Ah (Va $i $sigma)) $rho) (: $rho (&db0 (Va $i $sigma)))) ",")
                 (: (&= (App (Den $Ah $c) $rho) (Den $A:script $c)) ",")
                 (: (&= (App (Den $Ah (Comb $M $N)) $rho)
                        (App (Den $Ah $M) $rho (App (Den $Ah $N) $rho))) ",")
                 (: (&= (App (Den $Ah (Abs (Va $i $sigma) $M)) $rho $x)
                        (App (Den $Ah $M) (Upd $rho $x (Va $i $sigma))))
                    (Side "(" (&in $x $D_sigma) ")") "."))))
   (P "这是一个良好的定义, 并且若" (&in $rho $Env) ", 则" (&in (App (Den $Ah $M) $rho) $D_sigma)
      " (这里" $M "的类型为" $sigma "). 此外, 若" $A:script "是标准解释, 则LCF的所有公理和规则都被满足, 并且"
      $AsA "还满足算术公理. 特别地, 若" (&->LA $M $N) ", 则对所有" $rho "有"
      (&= (App (Den $AhA $M) $rho) (App (Den $AhA $N) $rho)) ".")
   (P "这里以及后文中, 我们把" $A:script "与" (ang0 (&cm (cur0 $D_sigma) $A:script))
      "甚至" $Ah "混为一谈.")
   (P "以下三个断言不加证明地给出. 若对" (FV $M) "中的所有" $alpha "有"
      (&= (: $rho (&db0 $alpha)) (: $rho^ (&db0 $alpha))) ", 则"
      (&= (App (Den $Ah $M) $rho) (App (Den $Ah $M) $rho^)) ". 对于项" $M "和" $N "以及任意的" $rho ", "
      (&= (App (Den $Ah (Subst $M_sigma (Va $i $sigma) $N)) $rho)
          (App (Den $Ah $N) (Upd $rho (App (Den $Ah $M) $rho) (Va $i $sigma)))) ". 若对所有"
      $rho "有" (&= (App (Den $Ah $M) $rho) (App (Den $Ah $N) $rho)) ", 那么对任何使" $M "和" $N
      "具有适当类型的上下文" (: $C (Hole)) ", 对所有" $rho "有"
      (&= (App (Den $Ah (: $C (bra0 $M))) $rho) (App (Den $Ah (: $C (bra0 $N))) $rho)) ".")
   (P "有时我们会说" $M "在环境" $rho "中" (Em "定义") " (或" (Em "指称") ") " $f ", 如果"
      (&= (App (Den $Ah $M) $rho) $f) ". 若" $M "是闭的, 则省略对" $rho "的提及. "
      (Em "未定义环境") $bottom "将" (Va $i $sigma) "送到" (_ $bottom $D_sigma) ".")
   (H2. "PCF程序的终止")
   (P "程序" $M "的行为取决于它是否终止以及终止时的值; 也就是说, 取决于"
      (Eval $A:normal $M) "是否存在, 以及如果存在的话, 它是哪个常量. 根据上面的说明, 若"
      (&= (Eval $A:normal $M) $c) ", 则" (&= (App (Den $AhA $M) $bottom) (Den $A:script $c))
      ". 所以这里终止程序的行为决定了它的指称. 我们的目标是填补这个空缺, 证明不终止的程序指称"
      $bottom ", 从而说明:")
   ((Theorem #:id "thm-termination")
    "对任意" $LA "程序" $M "和常量" $c ", " (&= (Eval $A:normal $M) $c) "当且仅当"
    (&= (App (Den $AhA $M) $bottom) (Den $AsA $c)) ".")
   (P "这里重要的是, 基本常量不能指称" $bottom ".")
   (P (Ref "thm-termination") "可以直接证明: 先对不含任何" (Y_ $sigma) "的项证明它, 然后使用下面的"
      (Ref "lem-approx") ". 然而, 有一种更灵活的方法, 它借自证明论 " (Cites 9)
      ", 正如将要看到的, 它允许轻松地推广到" $LA "以外的语言. 在证明论中, "
      "这种方法的缺点是它使用了很强的证明原理, 并且不 (直接) 给出关于某些证明论序数的信息, "
      "而那些涉及对这些序数做归纳证明的方法能给出这样的信息. 这些对我们来说并不构成缺点, "
      "因为我们没有兴趣使用弱的方法, 而且其他方法所提供的额外信息尚不知有何用处, "
      "何况那些方法也更难实施 " (Cites 2) ".")
   (P "这个方法不过是通过对项的结构归纳来证明所需的性质, 这在高阶类型上需要一个合适的归纳假设. "
      "谓词" (Comp $sigma) "通过对类型归纳定义如下:"
      (Ol #:attr* '((type "1"))
          (Li "若" $M_sigma "是程序, 则" $M_sigma "具有性质" (Comp $sigma) "当且仅当"
              (&= (App (Den $AhA $M) $bottom) (Den $AsA $c)) "蕴涵" (&= (Eval $A:normal $M) $c) ".")
          (Li "若" (_ $M (Fn $sigma $tau)) "是闭项, 则它具有性质" (Comp (Fn $sigma $tau))
              "当且仅当只要" $N_sigma "是具有性质" (Comp $sigma) "的闭项, "
              (Comb (_ $M (Fn $sigma $tau)) $N_sigma) "就具有性质" (Comp $tau) ".")
          (Li "若" $M_sigma "是开项, 其自由变量" (&cm $alpha_1 $..h $alpha_n) "的类型为"
              (&cm $sigma_1 $..h $sigma_n) ", 则它具有性质" (Comp $sigma) "当且仅当只要"
              (&cm $N_1 $..h $N_n) "是分别具有性质" (&cm (Comp $sigma_1) $..h (Comp $sigma_n))
              "的闭项, " (: (bra0 (&/ $N_1 $alpha_1)) $..c (bra0 (&/ $N_n $alpha_n)) $M_sigma)
              "就具有性质" (Comp $sigma) ".")))
   (P "一个项" $M_sigma "是" (Em "可计算的") ", 当且仅当它具有性质" (Comp $sigma) ". 显然, 若"
      (_ $M (Fn $sigma $tau)) "和" $N_sigma "是闭的可计算项, 那么" (Comb (_ $M (Fn $sigma $tau)) $N_sigma)
      "也是; 并且一个项" $M_sigma ", 其中" (&= $sigma (Ty $sigma_1 $..h $sigma_n $sigma^))
      ", 是可计算的, 当且仅当只要" (&cm $N_1 $..h $N_n) "是类型为" (&cm $sigma_1 $..h $sigma_n)
      "的闭可计算项, 且" (Inst $M_sigma) "是" $M_sigma "由可计算项得到的一个闭实例, "
      (Ap (Inst $M_sigma) $N_1 $..c $N_n) "就是可计算的. 后一个断言的证明: 若" $M_sigma
      "是开的, 先使用定义的第3条, 然后使用第2条" $n "次.")
   (P "证明所有项都可计算的唯一困难来自递归算子" (Y_ $sigma) ". 它们可以用某些项"
      (Yn $sigma $n) " " (par0 (&>= $n $0)) " 来逼近. 定义项" (Om $sigma) "为: "
      (&= (Om $iota) (Ap (Y_ $iota) (Abs (Va $0 $iota) (Va $0 $iota)))) ", "
      (&= (Om $o) (Ap (Y_ $o) (Abs (Va $0 $o) (Va $0 $o)))) "以及"
      (&= (_ Ω (Fn $sigma $tau)) (Lam (Va $0 $sigma) (Om $tau))) ". 然后项" (Yn $sigma $n)
      "定义为: " (&= (Yn $sigma $0) (_ Ω (Fn (Fn $sigma $sigma) $sigma))) "以及"
      (&= (Yn $sigma (&+ $n $1))
          (Abs (Va $0 (Fn $sigma $sigma))
               (Comb (Va $0 (Fn $sigma $sigma)) (Comb (Yn $sigma $n) (Va $0 (Fn $sigma $sigma))))))
      ".")
   (P "于是对任何标准解释" $A:script ", "
      (&= (App (Den $Ah (Y_ $sigma)) $bottom)
          (: $Sqcup (St (Den $Ah (Yn $sigma $n)) (&>= $n $0))))
      "将左边表示为一条可数链的并.")
   (P "我们还需要一些句法上的信息. 令" $pce "是项之间满足以下条件的最小关系:"
      (Ol #:attr* '((type "1"))
          (Li "对所有的" $sigma "和" (&>= $n $0) ", " (&pce (Om $sigma) $M_sigma) "且"
              (&pce (Yn $sigma $n) (Y_ $sigma)) ".")
          (Li (&pce $M_sigma $M_sigma) ".")
          (Li "若" (&pce (_ $M (Fn $sigma $tau)) (_prime $M (Fn $sigma $tau))) "且"
              (&pce $N_sigma (_prime $N $sigma)) ", 则" (&pce (Abs $alpha $N_sigma) (Abs $alpha (_prime $N $sigma)))
              "且" (&pce (Comb (_ $M (Fn $sigma $tau)) $N_sigma) (Comb (_prime $M (Fn $sigma $tau)) (_prime $N $sigma)))
              ".")))
   ((Lemma #:id "lem-approx")
    "若" (&pce $M $N) "且" (&->A $M $M^) ", 则要么" (&pce $M^ $N) ", 要么对某个" $N^ ", "
    (&->A $N $N^) "且" (&pce $M^ $N^) ".")
   ((proof)
    "对" $M "做结构归纳, 并按" (&->A $M $M^) "的原因分情况讨论.")
   ((Lemma #:id "lem-computability")
    "每个项都是可计算的.")
   ((proof)
    (Ol #:attr* '((type "1"))
        (Li "每个变量" $alpha "都是可计算的, 因为它由可计算项得到的任何闭实例" (Inst $alpha)
            "都是可计算的.")
        (Li "除" (Y_ $sigma) "以外的每个常量都是可计算的. 这对基本类型的常量是显然的. 在"
            (&cm $plus1 $minus1 $Z (Cond $iota) (Cond $o)) "中我们只以" $minus1 "为例. 只需证明当"
            $M_iota "是闭的可计算项时" (Ap $minus1 $M_iota) "是可计算的. 假设"
            (&= (App (Den $AhA (Ap $minus1 $M)) $bottom) (Den $AsA $c)) ". 那么对某个" $m ", "
            (&= $c $k_m) ", 因此" (&= (App (Den $AhA $M) $bottom) (par0 (&+ $m $1)))
            ". 因此, 由于" $M "是可计算的, " (&->A* $M (k_ (par0 (&+ $m $1)))) ", 从而"
            (&->A* (Ap $minus1 $M) (&= $k_m $c)) ".")
        (Li "若" (_ $M (Fn $sigma $tau)) "和" $N_sigma "是可计算的, 那么"
            (Comb (_ $M (Fn $sigma $tau)) $N_sigma) "也是. 若" (Comb (_ $M (Fn $sigma $tau)) $N_sigma)
            "是闭的, 那么" (_ $M (Fn $sigma $tau)) "和" $N_sigma "也是, 其可计算性由 (定义的) 第2条得出. "
            "若它是开的, 那么它由可计算项得到的任何闭实例" $L "都具有"
            (Comb (Inst (_ $M (Fn $sigma $tau))) (Inst $N_sigma)) "的形式, 其中"
            (Inst (_ $M (Fn $sigma $tau))) "和" (Inst $N_sigma) "是" (_ $M (Fn $sigma $tau)) "和"
            $N_sigma "的这样的实例, 因此它们本身是可计算的, 这又蕴涵" $L
            "的可计算性, 从而蕴涵" (Comb (_ $M (Fn $sigma $tau)) $N_sigma) "的可计算性.")
        (Li "若" $M_tau "是可计算的, 那么" (Abs $alpha^sigma $M_tau) "也是. 只需证明当"
            (&cm $N_1 $..h $N_n) "是闭的可计算项, 且" $L "是" (Abs $alpha^sigma $M_tau)
            "由可计算项得到的闭实例时, 基本类型的项" (Ap $L $N_1 $..c $N_n)
            "是可计算的. 这里" $L "必然具有" (Abs $alpha^sigma (Inst $M_tau)) "的形式, 其中"
            (Inst $M_tau) "是" $M_tau "的除" $alpha^sigma "以外的所有自由变量由闭的可计算项得到的实例. 若"
            (&= (App (Den $AhA (Ap $L $N_1 $..c $N_n)) $bottom) (Den $AsA $c)) ", 那么我们有"
            (MB (: (&= (App (Den $AhA (Ap (Subst $N_1 $alpha (Inst $M_tau)) $N_2 $..c $N_n)) $bottom)
                       (App (Den $AhA (Ap $L $N_1 $..c $N_n)) $bottom)
                       (Den $AsA $c))
                   "."))
            "而" (Subst $N_1 $alpha (Inst $M_tau)) "是可计算的, 因此"
            (Ap (Subst $N_1 $alpha (Inst $M_tau)) $N_2 $..c $N_n) "也是可计算的. 因此"
            (Chain (Ap $L $N_1 $..c $N_n) (_ $-> $A:normal)
                   (Ap (Subst $N_1 $alpha (Inst $M_tau)) $N_2 $..c $N_n) (_^ $-> $A:normal $*) $c)
            ", 正如所要求的.")
        (Li "每个" (Y_ $sigma) "都是可计算的. 只需证明当" (&cm $N_1 $..h $N_k)
            "是闭的可计算项且" (Ap (Y_ $sigma) $N_1 $..c $N_k) "是基本类型时, "
            (Ap (Y_ $sigma) $N_1 $..c $N_k) "是可计算的. 假设"
            (&= (App (Den $AhA (Ap (Y_ $sigma) $N_1 $..c $N_k)) $bottom) (Den $AsA $c)) ". 由于"
            (&= (App (Den $AhA (Y_ $sigma)) $bottom)
                (: (lub (&>= $n $0) (Den $AhA (Yn $sigma $n))) (par0 $bottom)))
            ", 对某个" $n "有" (&= (App (Den $AhA (Ap (Yn $sigma $n) $N_1 $..c $N_k)) $bottom) (Den $AsA $c))
            ". 由于对基本的" $sigma ", " (&= (App (Den $AhA (Om $sigma)) $bottom) $bottom) ", 所以对基本的"
            $sigma ", " (Om $sigma) "是可计算的. 由此以及上面证明的 (1), (3) 和 (4) 可知, 每个"
            (Om $sigma) "和" (Yn $sigma $n) "都是可计算的. 因此"
            (&->A* (Ap (Yn $sigma $n) $N_1 $..c $N_k) $c) ", 从而由" (Ref "lem-approx") ", "
            (&->A* (Ap (Y_ $sigma) $N_1 $..c $N_k) $c) ", 证明完毕. "
            "{译注: 原文在这一条中把参数的个数时而写作" $n ", 时而写作" $k
            ", 这里统一为" $k ", 以免与" (Yn $sigma $n) "的" $n "混淆.}")))
   (P (Ref "thm-termination") "立即从前面的说明和" (Ref "lem-computability") "得出.")
   (P "如果我们要求" (Ref "thm-termination") "成立, 那么指称语义" $AhA "就决定了操作语义"
      (_ $Eval $A:normal) ", 因为至多只有一个从程序到常量的偏函数" (_ $Eval $A:normal)
      "能满足这个定理的陈述. 当然, " (_ $Eval $A:normal)
      "可以用多种方式定义, 毫无疑问, 其中一些方式给出的算法比由" (_ $-> $A:normal)
      "所做的定义提供的算法更快 (参见" (Cites 10 11) "). 在最后一章中我们将说明, 从上面的domain族"
      (cur0 $D_sigma) "出发, 人们可以在多大程度上确定" $LA "和" $AsA ", 从而确定"
      (_ $Eval $A:normal) "应当是什么.")
   (P "在另一个方向上, 仅仅要求" (Ref "thm-termination") "成立, 绝不能确定" $AsA "和" $AhA
      ". 下面是一些例子.")
   ((Example #:id "ex-infinity")
    "取由按图3排序的" (&= $D_iota (cur0 (&cm $bottom $0 $1 $..h $infin)))
    "生成的标准domain族" (cur0 $D_sigma) ".")
   fig3
   (Center "图3.")
   (P "解释" $A1 "由" $AsA "的条件连同以下条件确定: "
      (&= (App (Den $A1 $plus1) $infin) (App (Den $A1 $minus1) $infin) $infin) ", "
      (&= (App (Den $A1 $Z) $infin) $ffv) ". 虽然" $Ah1
      "不是算术公理的模型, 但修改前面对" $AhA "的性质的证明, 来说明若"
      (&= (Eval $A:normal $M) $c) "则" (&= (App (Den $Ah1 $M) $bottom) (Den $A1 $c))
      ", 是相当直接的. 逆命题的证明与上面逐字相同. 然而, 由此并不能得出若一个程序不终止则它指称"
      $bottom ", 因为它可能指称" $infin ". 不过, 这也可以通过把" (Comp $sigma)
      "的定义中的第一条修改为如下而排除:"
      (Ul (Li "(1') 若" $M_sigma "是基本类型的闭项, 则" $M_sigma "具有性质" (Comp $sigma)
              "当且仅当要么" (&= (App (Den $Ah1 $M_sigma) $bottom) (Den $A1 $c)) "且"
              (&= (Eval $A:normal $M_sigma) $c) ", 要么" (&= (App (Den $Ah1 $M_sigma) $bottom) $bottom) "."))
      "这样, 可计算性引理的证明的第2部分只需稍作改动.")
   ((Example #:id "ex-lattice")
    "取由" (&= $D_o $Tp) "和" (&= $D_iota $Np) "生成的domain族, 其中"
    (&= $Tp (cur0 (&cm $bottom $T $ttv $ffv))) "和" (&= $Np (cur0 (&cm $bottom $T $0 $1 $..h)))
    "按图4排序:")
   fig4
   (Center "图4.")
   (P "解释" $A2 "由" $AsA "的条件连同以下条件确定:"
      (MB (Lines (: (&= (App (Den $A2 (Cond $sigma)) $T $x $y) $T) (Side "(" (&in (&cm $x $y) $D_sigma) ")") ",")
                 (: (&= (App (Den $A2 $plus1) $T) (App (Den $A2 $minus1) $T) $T) ",")
                 (: (&= (App (Den $A2 $Z) $T) $T) "."))))
   (P "程序的行为与其按" $A2 "的指称之间的对应类似于" (Ref "ex-infinity")
      ", 留给读者. 如果只考虑完全格而不考虑其他cpo, 那么这个例子会是一个可以自然地使用的指称语义. "
      "在下一章中我们将说明, 在某种意义上, 标准语义比" $A2 "更紧密地对应于" (_ $Eval $A:normal) ".")
   (H2. "PCF项的等价")
   (P "由于项只有在作为程序的一部分时才有意义, 如果两个项可以在程序中自由地相互替换而不影响其行为, "
      "我们就可以认为它们是操作等价的. 因此, 给定" (_ $Eval $L:script) ", 我们定义操作等价"
      (_ $approx $L:script) "为:"
      (Blockquote
       (P (&apL $M_sigma $N_sigma) "当且仅当只要" (: $C (bra0 $M_sigma)) "和" (: $C (bra0 $N_sigma))
          "是程序, " (Eval $L:script (: $C (bra0 $M_sigma))) "和" (Eval $L:script (: $C (bra0 $N_sigma)))
          "要么都无定义, 要么都有定义且相等.")))
   (P "证明" (_ $approx $L:script) "是等价关系需要一点论证. 沿着同样的思路, 可以定义操作拟序"
      (_ $osqsube $L:script) "为:"
      (Blockquote
       (P (&osqL $M_sigma $N_sigma) "当且仅当只要" (: $C (bra0 $M_sigma)) "和" (: $C (bra0 $N_sigma))
          "是程序, 若" (&= (Eval $L:script (: $C (bra0 $M_sigma))) $c) ", 则"
          (Eval $L:script (: $C (bra0 $N_sigma))) "也等于" $c ".")))
   (P "显然, " (&apL $M_sigma $N_sigma) "当且仅当" (&osqL $M_sigma $N_sigma) "且" (&osqL $N_sigma $M_sigma) ".")
   (P "将" (_ $osqsube $L:script) "和" (_ $approx $L:script) "与项之间如下定义的关系"
      (_ $sqsube $A:script) ", " (_ $equiv $A:script) "进行比较是很自然的:"
      (MB (Tab "left left"
               (list (&sqAc $M_sigma $N_sigma)
                     (: (Txt "当且仅当对所有" $rho "有") (&sqsube (App (Den $Ah $M_sigma) $rho) (App (Den $Ah $N_sigma) $rho)) ","))
               (list (&eqAc $M_sigma $N_sigma)
                     (: (Txt "当且仅当" (&sqAc $M_sigma $N_sigma) "且" (&sqAc $N_sigma $M_sigma)) ".")))))
   (P "这一关切就是操作语义与指称语义之间的第二个联系. 我们希望" (_ $osqsube $L:script) "与"
      (_ $sqsube $A:script) "会重合, 从而" (_ $approx $L:script) "与" (_ $equiv $A:script)
      "也会重合. 在前一种情形下, 我们称" $A:script (Em (: "相对于" (_ $Eval $L:script) "是完全抽象的")) ".")
   (P "在相当一般的情况下, 指称关系包含于相应的操作关系之中.")
   ((Theorem #:id "thm-model")
    "假设" $A:script "在以下意义上是" (_ $Eval $L:script) "的模型: 若" (&= (Eval $L:script $M) $c)
    ", 则" (&= (App (Den $Ah $M) $bottom) (Den $A:script $c)) "; 再假设对程序" $M ", 若"
    (&sqsupe (App (Den $Ah $M) $bottom) (Den $A:script $c)) ", 则"
    (&= (App (Den $Ah $M) $bottom) (Den $A:script $c)) ". 那么以下各条等价:"
    (Ol #:attr* '((type "1"))
        (Li "对任何程序" $M ", " (&= (App (Den $Ah $M) $bottom) (Den $A:script $c)) "蕴涵"
            (&= (Eval $L:script $M) $c) ".")
        (Li "对任何项" $M_sigma ", " $N_sigma ", " (&sqAc $M_sigma $N_sigma) "蕴涵" (&osqL $M_sigma $N_sigma) ".")
        (Li "对任何项" $M_sigma ", " $N_sigma ", " (&eqAc $M_sigma $N_sigma) "蕴涵" (&apL $M_sigma $N_sigma) ".")))
   ((proof)
    (P (&=> $1 $2) ". 假设" (: $C (bra0 $M_sigma)) "和" (: $C (bra0 $N_sigma)) "是程序, 且"
       (&= (Eval $L:script (: $C (bra0 $M_sigma))) $c) ". 那么"
       (&= (&sqsupe (App (Den $Ah (: $C (bra0 $N_sigma))) $bottom) (App (Den $Ah (: $C (bra0 $M_sigma))) $bottom))
           (Den $A:script $c))
       ". 因此由假设和 (1), " (&= (Eval $L:script (: $C (bra0 $N_sigma))) $c) ".")
    (P (&=> $2 $3) ". 平凡.")
    (P (&=> $3 $1) ". 若" (&= (App (Den $Ah $M) $bottom) (Den $A:script $c)) ", 则" (&eqAc $M $c)
       ". 因此" (&apL $M $c) ". 由于" (&= (Eval $L:script $c) $c) ", 可知" (&= (Eval $L:script $M) $c) "."))
   (P "由上一章我们知道, " $AsA ", " $A1 ", " $A2 "全都满足这个定理的假设以及 (1). 因此, 对任何项"
      $M_sigma "和" $N_sigma ", 若" (&sqA $M_sigma $N_sigma) ", " (&sq1 $M_sigma $N_sigma) "或"
      (&sq2 $M_sigma $N_sigma) ", 则" (&osqA $M_sigma $N_sigma) "; 对于" (_ $equiv $A:normal) "和"
      (_ $approx $A:normal) "也类似.")
   (P "不幸的是, 逆命题不成立. 作为反例, 定义" $M_i " " (par0 (&= $i (&cm $0 $1))) "为:"
      (MB (&= $M_i (Lam $alpha (Cond $iota) (Comb $alpha $ttv (Om $o))
                        (Comb (Cond $iota) (Comb $alpha (Om $o) $ttv)
                              (Comb (Cond $iota) (Comb $alpha $ffv $ffv) (par0 (Om $iota)) (par0 $k_i))
                              (par0 (Om $iota)))
                        (par0 (Om $iota)))))
      "其中" $alpha "的类型为" (Ty $o $o $o) ". 如果像图5那样用图示写出, 项" $M_i "或许更容易理解.")
   fig5
   (Center "图5.")
   (P "我们将证明" (&apA $M_0 $M_1) ", 但当" $sqsube "是" (_ $sqsube $A:normal) ", " (_ $sqsube $1)
      "或" (_ $sqsube $2) "中的任何一个时, " (&sqsube $M_0 $M_1) "和" (&sqsube $M_1 $M_0) "都不成立.")
   (P "对于" (_ $sqsube $A:normal) ", " (_ $sqsube $1) ", 用表1定义" $D_io "中的" $V ".")
   (Center "表1")
   (TruthTable $V (list $bottom $ffv $ttv)
               (list $bottom $bottom $bottom $ttv)
               (list $ffv $bottom $ffv $ttv)
               (list $ttv $ttv $ttv $ttv))
   (P "那么" (&= (App (Den $AhA $M_i) $bottom $V) $k_i) ", " $Ah1 "也类似. 如果用表2定义" $Vp
      ", 同样的论证对" (_ $sqsube $2) "也成立.")
   (Center "表2")
   (TruthTable $Vp (list $bottom $ffv $ttv $T)
               (list $bottom $bottom $bottom $ttv $ttv)
               (list $ffv $bottom $ffv $ttv $T)
               (list $ttv $ttv $ttv $ttv $ttv)
               (list $T $ttv $T $ttv $T))
   (P "因此, " $M_0 "和" $M_1 "在" (_ $sqsube $A:normal) ", " (_ $sqsube $1) "或" (_ $sqsube $2)
      "中的任何一个之下都不可比较. 另一方面, " (&apA $M_0 $M_1) ". 要看出这一点, 需要收集一些关于"
      (_ $-> $A:normal) "的信息.")
   (P "程序" $M "中的" (Em "活跃") "子程序 (如果有的话) 定义为:"
      (Ol #:attr* '((type "1"))
          (Li "若" $M "具有" (Comb (Abs $alpha $M_1) $..c) ", " (Comb $Y $..c) ", " (Comb $plus1 $c) ", "
              (Comb $minus1 $c) ", " (Comb $Z $c) "或" (Comb (Cond $sigma) $c $..c)
              "中的一种形式, 则" $M "是" $M "中的活跃程序.")
          (Li "若" $M "具有" (Comb $pm1 $M_1) ", " (Comb $Z $M_1) "或" (Comb (Cond $sigma) $M_1 $..c)
              "中的一种形式, 其中" $M_1 "不是常量, 则" $M "中的活跃程序 (如果有的话) 就是" $M_1
              "中的活跃程序 (如果有的话).")))
   (P "注意, 如果一个程序没有活跃程序, 那么它是常量; 并且如果一个程序终止且有活跃程序, "
      "那么该活跃程序也终止.")
   ((Lemma #:id "lem-activity")
    (B "[活跃性引理] ")
    "假设" (: $C (bra0 (&cm $M_1 $..h $M_m))) "是值为" $c "的终止程序, 其中含有闭项"
    (&cm $M_1 $..h $M_m) ". 那么要么对所有适当类型的闭项" (&cm (_prime $M $1) $..h (_prime $M $m)) ", "
    (: $C (bra0 (&cm (_prime $M $1) $..h (_prime $M $m)))) "终止且值为" $c "; 要么存在上下文"
    (: $D (bra0 (&cm $ $..h $))) ", 整数" $i ", " (&<= $1 $i $m) ", 以及整数"
    (&cm $d_1 $..h $d_k) ", 使得对所有适当类型的闭项" (&cm (_prime $M $1) $..h (_prime $M $m)) ", "
    (&->A* (: $C (bra0 (&cm (_prime $M $1) $..h (_prime $M $m)))) (: $D (bra0 (&cm (_prime $M $d_1) $..h (_prime $M $d_k)))))
    ", 并且" (: $D (bra0 (&cm (_prime $M $d_1) $..h (_prime $M $d_k))))
    "中的活跃程序存在, 且要么是一个形如" (Comb (_prime $M $i) $..c) "的项中的活跃程序, 要么具有"
    (Comb $pm1 (_prime $M $i)) ", " (Comb $Z (_prime $M $i)) "或" (Comb (Cond $sigma) (_prime $M $i) $..c) "中的一种形式.")
   ((proof)
    "我们省略证明, 它是对" $n "的直接归纳, 其中"
    (&= (: $C (bra0 (&cm $M_1 $..h $M_m))) (Chain $N_0 (_ $-> $A:normal) $..c (_ $-> $A:normal) $N_n) $c)
    ", " (&cm $N_0 $..h $N_n) "是适当的项.")
   (P "现在假设" (: $C (bra0 $M_0)) "和" (: $C (bra0 $M_1)) "是程序, " (: $C (bra0 $M_0))
      "终止, 而" (: $C (bra0 $M_1)) "如果终止的话, 则以不同的值终止. 对" (: $C (bra0 $M_0))
      "应用活跃性引理, " (&->A* (: $C (bra0 $M_0)) $M) ", 并且" $M "中的活跃程序存在且终止; 由于"
      $M_0 "的类型为" (Ty (Ty $o $o $o) $o) ", 这个活跃程序具有" (Comb $M_0 $L) "的形式. 由"
      $M_0 "的定义可知, 程序" (Ap $L $ttv (Om $o)) ", " (Ap $L (Om $o) $ttv) "和" (Ap $L $ffv $ffv)
      "分别以值" $ttv ", " $ttv "和" $ffv "终止. 对" (&= (: $C^ (bra0 (&cm $ttv (Om $o)))) (Ap $L $ttv (Om $o)))
      "应用活跃性引理, 由于" (Om $o) "不终止, 要么对所有" (_prime $M $0) ", " (_prime $N $0) "有"
      (&= (Eval $A:normal (Ap $L (_prime $M $0) (_prime $N $0))) $ttv) ", 要么对所有"
      (_prime $M $0) ", " (_prime $N $0) ", " (Ap $L (_prime $M $0) (_prime $N $0))
      (_^ $-> $A:normal $*) "某个程序" $M ", " $M "的活跃程序要么是" (_prime $M $0)
      "中的活跃程序, 要么具有" (Comb (Cond $sigma) (_prime $M $0) $..c) "的形式, 并且只要"
      (Ap $L (_prime $M $0) (_prime $N $0)) "终止它就终止. 第一种可能被排除, 因为"
      (&= (Eval $A:normal (Ap $L $ffv $ffv)) $ffv) "; 第二种被排除, 因为" (Ap $L (Om $o) $ttv)
      "终止而" (Om $o) "不终止. 这个矛盾证明了" (&osqA $M_0 $M_1) "; " (&osqA $M_1 $M_0)
      "以同样的方式证明. {译注: 原文此处把" (Ap $L (Om $o) $ttv) "误印为" (Ap $L (Om $sigma) $ttv) ".}")
   (P "如果我们要求指称语义与操作语义提供相同的等价关系, 并且" (Ref "thm-model")
      "的适当类比成立, 那么我们就必须因此拒绝" $AsA ", " $A1 "和" $A2 ". 如果我们想根据"
      $equiv "与" (_ $approx $A:normal) "的接近程度在它们之间做出选择, 那么后面将会看到, "
      $AsA "优于" $A1 "和" $A2 ", 而后两者是不可比较的.")
   (P "应当指出, 如果类型" $o "和" $iota "的参数是按名调用的, 那么像" $M_i
      "这样的例子可以在ALGOL 60中给出; 如果它们是按值调用的, 则可以给出更高类型上的其他例子.")
   (P "这种不匹配的一个实际后果是程序证明系统中一种令人不快的不完全性现象. 如果我们希望证明一个"
      (_ $approx $L:script) "关系, 但我们的证明系统基于关于" (_ $equiv $A:script)
      "的公理, 那么我们可能无法证明像" (&= $M_0 $M_1)
      "这样的等价, 而基于其他操作上的理由, 很容易看出它们成立. 此外, "
      (_ $napprox $L:script) "关系的证明甚至可能不是有效的.")
   (P "基本的困难在于, 所考虑的domain族允许像" $V "或" $Vp "这样的" (Q "并行") "函数, 而"
      (_ $-> $A:normal) "提供的是一个确定性的操作语义, 正如活跃性引理所表明的: 如果一个"
      (Q "子过程") "先被调用, 那么在相应的程序中, 对应的那个也先被调用.")
   (P "填补这一空缺的一种方法是从" (&= $D_iota $N:bold) "和" (&= $D_o $T:bold)
      "出发, 定义一个" (Q "更小") "的domain族, 它只包含能够确定性地实现的函数. Vuillemin在 "
      (Cites 10) " 中定义了一个顺序函数的概念, 对于" $sigma_i "均为基本类型的形如"
      (Ty $sigma_1 $..h $sigma_n) "的类型, 它似乎是恰当的, 但对更高的类型则不然, 因为"
      (_ $D (&-> (Fn $iota $iota) $iota)) "中的一切都是顺序的. 我们把这作为一个未解决的问题.")
   (P "更有成效的做法是通过添加一些并行机制来扩展" $LA ", 并且也扩展" $AsA ", " $A1 "和" $A2
      ". 首先, 稍微改变一下记号会比较方便: 把下标" $A:normal ", " $1 ", " $2 "分别替换为"
      (Mi "DA") ", " (Mi "D1") ", " (Mi "D2") ".")
   (P "新语言" $LPA "由" $LDA "连同两个并行条件组成:"
      (MB (: (&: (PCond $sigma) (Ty $o $sigma $sigma $sigma)) (Side "(" $sigma "基本)") ".")))
   (P "操作语义经由" (->_ $LPA) "给出, 它由" (->_ $LDA) "的规则连同以下规则指定:"
      (MB (Rules
           (list (Lbl "I7")
                 (split2 (: (&->PA (Ap (PCond $sigma) $M $c $c) $c) ",")
                         (: (&->PA (Ap (PCond $sigma) $ttv $M $N) $M) ",")
                         (&->PA (Ap (PCond $sigma) $ffv $M $N) $N)))
           (list (Lbl "II4")
                 (: (split2 (: (&rule (&->PA $M $M^) (&->PA (Ap (PCond $sigma) $M) (Ap (PCond $sigma) $M^))) ",")
                            (: (&rule (&->PA $N $N^) (&->PA (Ap (PCond $sigma) $M $N) (Ap (PCond $sigma) $M $N^))) ",")
                            (&rule (&->PA $L $L^) (&->PA (Ap (PCond $sigma) $M $N $L) (Ap (PCond $sigma) $M $N $L^))))
                    "."))))
      "{译注: 原文把第二组规则也标为 (II3), 与前面" $LA "的规则 (II3) 重名, 这里改标为 (II4).}")
   (P "显然" (_ $-> $sPA) "是非确定性的. 不难证明, 若" (&->PA $M_1 $M_i) " " (par0 (&= $i (&cm $2 $3)))
      ", 则存在" $M_4 ", 使得对每个" $i ", 要么" (&= $M_i $M_4) ", 要么" (&->PA $M_i $M_4) ". 因此"
      (_^ $-> $sPA $*) "具有Church-Rosser性质, 并且" (_ $Eval $LPA) "是良定义的.")
   (P (&: $APA (&-> $LPA $UD)) "是" $AsA "的扩展, 使得:"
      (MB (: (&= (App (Den $APA (PCond $sigma)) $p $x $y)
                 (Choice0 ($x (Txt "(" (&= $p $ttv) ")"))
                          ($y (Txt "(" (&= $p $ffv) ")"))
                          ($x (Txt "(" (&= $p $bottom) "且" (&= $x $y) ")"))
                          ($bottom (Txt "(" (&= $p $bottom) "且" (&!= $x $y) ")"))))
             (Side "(" (&in $p $D_o) ", " (&in (&cm $x $y) $D_sigma) ")") "."))
      "{译注: 原文此处写作" (&in (&cm $x $y) $D_iota) ", 但" $sigma "也可以是" $o ".}")
   (P "注意" $AhPA "是" $AhDA "的扩展. 确定性的条件" (Cond $sigma) "可以用"
      (MB (Lam $p (Lam (Va $1 $sigma) (Lam (Va $2 $sigma)
                                            (Comb (PCond $sigma) $p (Comb (PCond $sigma) $p (Va $1 $sigma) (Om $sigma))
                                                  (Comb (PCond $sigma) $p (Om $sigma) (Va $2 $sigma)))))))
      "模拟, 它与" (Cond $sigma) "有相同的指称. 此外, " $V "由" (Lam $p (Lam $q (Comb (PCond $o) $p $ttv $q))) "定义.")
   (P (Ref "thm-termination") "的类比成立, 其一个方向的证明很容易, 另一个方向只需在可计算性引理的证明的第2部分稍作补充:")
   (Blockquote
    (P "为了证明" (PCond $sigma) "是可计算的, 考虑" (Ap (PCond $sigma) $L_o $M_sigma $N_sigma) ", 其中"
       $L_o ", " $M_sigma "和" $N_sigma "是可计算的, 并假设"
       (&= (App (Den $AhPA (Ap (PCond $sigma) $L_o $M_sigma $N_sigma)) $bottom) (Den $APA $c)) ". 要么"
       (&= (App (Den $AhPA $L_o) $bottom) $ttv) "且" (&= (App (Den $AhPA $M_sigma) $bottom) (Den $APA $c))
       ", 要么" (&= (App (Den $AhPA $L_o) $bottom) $ffv) "且" (&= (App (Den $AhPA $N_sigma) $bottom) (Den $APA $c))
       ", 要么" (&= (App (Den $AhPA $M_sigma) $bottom) (App (Den $AhPA $N_sigma) $bottom) (Den $APA $c)) ".")
    (P "在第一种情形中, "
       (Chain (Ap (PCond $sigma) $L_o $M_sigma $N_sigma) (_^ $-> $sPA $*) (Ap (PCond $sigma) $ttv $M_sigma $N_sigma)
              (_ $-> $sPA) $M_sigma (_^ $-> $sPA $*) $c)
       ", 第二种情形类似. 在第三种情形中, "
       (Chain (Ap (PCond $sigma) $L_o $M_sigma $N_sigma) (_^ $-> $sPA $*) (Ap (PCond $sigma) $L_o $c $N_sigma)
              (_^ $-> $sPA $*) (Ap (PCond $sigma) $L_o $c $c) (_ $-> $sPA) $c)
       ", 这就完成了" (PCond $sigma) "可计算的证明."))
   (P $AP1 "和" $AP2 "的定义及其性质现在已经相当清楚, 留给读者.")
   (P "现在我们有了一对语义提供相同的偏序和等价关系的例子:")
   ((Theorem #:id "thm-full-abstraction")
    (Ol #:attr* '((type "1"))
        (Li "对任何" $LPA "项" $M_sigma "和" $N_sigma ", " (&sqAPA $M $N) "当且仅当" (&osqPA $M $N) ".")
        (Li "对任何" $LPA "项" $M_sigma "和" $N_sigma ", " (&eqAPA $M $N) "当且仅当" (&apPA $M $N) ".")))
   (P "证明需要一些关于" $APA "中的domain族" (cur0 $D_sigma) "以及这些domain中可由" $LPA
      "项定义的元素的信息.")
   (P "cpo " (ang0 (&cm $D $sqsube)) "的元素" $d "是" (Em "有限的") ", 当且仅当只要对有向集" $X "有"
      (&sqsube $d (: (_ $Sqcup $D) $X)) ", 就有" $X "中的某个" $e "使得" (&sqsube $d $e) ".")
   (P "cpo " (ang0 (&cm $D $sqsube)) "是" (Em "代数的") ", 如果对每个" $x ", 集合"
      (St (&sqsube $d $x) (: $d (Txt "有限"))) "是有向的, 且其lub为" $x ".")
   (P "若" $d ", " $e "分别是" $D "和" $E "的有限元, 则" (Step $d $e) "是" (bra0 (&-> $D $E))
      "中由下式定义的元素:"
      (MB (&= (app (Step $d $e) $x)
              (Choice0 ($e (Txt "(" (&sqsupe $x $d) ")"))
                       ($bottom (Txt "(" (&nsqsupe $x $d) ")"))))))
   (P "cpo " $D "是" (Em "一致完备的") ", 当且仅当只要" $D "中的" $x "和" $y "有上界, 它们就有最小上界"
      (&sqcup $x $y) ".")
   (P "若" $D "和" $E "是一致完备的cpo, " (&cm $d_1 $..h $d_n) "是" $D "的有限元, "
      (&cm $e_1 $..h $e_n) "是" $E "的有限元, 不难看出集合" (cur0 (Step $d_i $e_i)) "在"
      (bra0 (&-> $D $E)) "中有最小上界, 当且仅当只要" (cur0 $d_i) "的某个子集有lub, "
      (cur0 $e_i) "的相应子集也有lub; 此时lub由下式给出:"
      (MB (&= (app (: $Sqcup (cur0 (&rArr $d_i $e_i))) $x) (: $Sqcup (St $e_i (&sqsupe $x $d_i))))))
   ((Lemma #:id "lem-scott")
    (B "[Scott] ")
    (Ol #:attr* '((type "1"))
        (Li $T:bold "和" $N:bold "是一致完备的代数cpo.")
        (Li "若" $D "和" $E "是一致完备的代数cpo, 则" (bra0 (&-> $D $E)) "也是. 它的有限元都是形如"
            (Step $d $e) "的元素的有限集的lub, 其中" $d ", " $e "分别是" $D "和" $E "的有限元.")))
   ((proof)
    (P "(1) 显然.")
    (P "(2) 假设" (bra0 (&-> $D $E)) "中的" $f ", " $g "有上界" $h ", 那么对任意的" $x ", "
       (app $h $x) "是" (app $f $x) "和" (app $g $x) "的上界, 因此由于" $E
       "是一致完备的, 我们可以定义一个函数" (&: $k (&-> $D $E)) ":"
       (MB (: (&= (app $k $x) (&sqcup (app $f $x) (app $g $x))) (Side "(" (&in $x $D) ")") "."))
       "显然" $k "是" $f "和" $g "在" (bra0 (&-> $D $E)) "中的lub. 所以" (bra0 (&-> $D $E)) "是一致完备的.")
    (P "现在假设" (&sqsube (Step $d $e) (: $Sqcup $F)) ", 其中" $F "是" (bra0 (&-> $D $E))
       "的有向子集. 那么"
       (&= (&sqsube (&= $e (app (Step $d $e) $d)) (app (par0 (: $Sqcup $F)) $d))
           (: (_ $Sqcup (&in $f $F)) (app $f $d)))
       ". 由于" $e "是有限的, 对某个" (&in $f $F) "有" (&sqsube $e (app $f $d)) ". 于是"
       (&sqsube (Step $d $e) $f) ". 因此" (Step $d $e) "是有限的, 并且由此可知, 形如" (Step $d $e)
       "的元素的有限集的任何lub也是有限的.")
    (P "取" (&in $f (bra0 (&-> $D $E))) ", 并考虑集合"
       (&= $F (St (: $Sqcup $F^) (Txt $F^ "是" (bra0 (&-> $D $E)) "中形如" (Step $d $e) "且"
                                   (: $sqsube $f) "的元素的有限集")))
       ". 我们将证明" (&= $f (: $Sqcup $F)) ". 显然, 若" (&in $f^ $F) ", 则" (&sqsupe $f $f^)
       ", 因此" (: $Sqcup $F) "存在且" (&sqsupe $f (: $Sqcup $F)) ". 为了证明"
       (&sqsube $f (par0 (: $Sqcup $F))) ", 取" (&in $x $D) "和一个有限元" (&sqsube $e (app $f $x)) ". 那么"
       (MB (deriv0 $e $sqsube (app $f $x)
                   $= (app $f (: $Sqcup (St (&in $d $D) (Txt $d "有限且" (: $sqsube $x)))))
                   $= (: $Sqcup (St (app $f $d) (Txt $d "有限且" (: $sqsube $x))))))
       "因此对某个有限的" (&sqsube $d $x) ", " (&sqsube $e (app $f $d)) ". 因此" (&sqsube (Step $d $e) $f)
       ", 并且由于" (&in (Step $d $e) $F) ", " (&sqsupe (app (par0 (: $Sqcup $F)) $x) $e) ". 由于" $e
       "是任意的, " (&sqsupe (app (par0 (: $Sqcup $F)) $x) (app $f $x))
       ". {译注: 原文此处两次把" $e "误印为" $d ".}")
    (P "现在若" $f "是有限的, 那么由于" $F "是有向的, " $f "是形如" (Step $d $e)
       "的元素的某个有限集的lub, 正如所要求的.")
    (P "因此, 若" $f "反过来是" (bra0 (&-> $D $E)) "的任意元素, 令" $F "是" (bra0 (&-> $D $E))
       "中所有" (: $sqsube $f) "的有限元的集合. 由于" (&= $f (: $Sqcup $F)) ", "
       (bra0 (&-> $D $E)) "是代数的, 引理证毕."))
   (P "所以每个" $D_sigma "都是一致完备的代数cpo. 由" (Ref "lem-scott")
      "以及如下事实: 对于一致完备cpo " $D "的有限元" $d "以及另一个一致完备cpo " $E "的元素"
      $e ", " $e^ ", " (&= (&rArr $d (par0 (&sqcup $e $e^))) (&sqcup (Step $d $e) (Step $d $e^)))
      ", 其中一边存在当且仅当另一边存在; 可知" $D_sigma "的有限元是" $D_sigma
      "的满足以下条件的有限子集" $F "的lub:"
      (Ol #:attr* '((type "1"))
          (Li $F "的每个元素都具有" (par0 (&rArr $e_1 $..c (par0 (: (&rArr $e_n $d) $..c))))
              "的形式, 其中" (&cm $e_1 $..h $e_n) "分别是" (&cm (_ $D $sigma_1) $..h (_ $D $sigma_n))
              "的有限元, 且" (&in $d $D_tau) "不是" $bottom ".")
          (Li "若" (par0 (&rArr $e_1 $..c (par0 (: (&rArr $e_n $d) $..c)))) "和"
              (par0 (&rArr (_prime $e $1) $..c (par0 (: (&rArr (_prime $e $n) $d^) $..c)))) "在" $F "中, 且"
              (&cm (&sqcup $e_1 (_prime $e $1)) $..h (&sqcup $e_n (_prime $e $n))) "存在, 则" (&= $d $d^) "."))
      "这里" (&= $sigma (Ty $sigma_1 $..h $sigma_n $tau)) ", " $tau "基本.")
   (P "此外, 满足 (1) 的集合" $F "有lub当且仅当它满足 (2).")
   ((Lemma #:id "lem-finite-definable")
    "每个" $D_sigma "的每个有限元都可由一个" $LPA "项定义.")
   ((proof)
    (P "证明是对类型的归纳, 它表明: 若" $e ", " $f "是" $D_sigma "中的有限元, 那么" $e ", "
       (&rArr $e $ttv) ", 以及 (若存在的话) " (&sqcup (Step $e $ttv) (Step $f $ffv)) "都可由"
       $LPA "项定义.")
    (P (&= $sigma $o) ": " (&cm $bottom $ttv) "和" $ffv "分别由" (&cm (Om $o) $ttv) "和" $ffv "定义. "
       (&cm (&rArr $bottom $ttv) (&rArr $ttv $ttv)) "和" (&rArr $ffv $ttv) "分别由"
       (Lam $p $ttv) ", " (Lam $p (Comb (Cond $o) $p $ttv (Om $o))) "和"
       (Lam $p (Comb (Cond $o) $p (Om $o) $ttv)) "定义. "
       "{译注: 原文把最后一个项误印为" (Lam $p (Comb (Cond $o) $p (Om $o) $ffv)) ".} "
       (&sqcup (Step $ttv $ttv) (Step $ffv $ffv)) "和" (&sqcup (Step $ffv $ttv) (Step $ttv $ffv))
       "分别由" (Lam $p $p) "和" (Lam $p (Comb (Cond $o) $p $ffv $ttv)) "定义.")
    (P (&= $sigma $iota) ": " $bottom "和" $n "分别由" (Om $iota) "和" $k_n "定义. "
       (&rArr $bottom $ttv) "和" (&rArr $n $ttv) "分别由" (Lam $x $ttv) "和"
       (Lam $x (Comb (Cond $o) (Ap $Z (Comb (^ $minus1 $n) $x)) $ttv (Om $o))) "定义; "
       (&sqcup (Step $k_m $ttv) (Step $k_n $ffv)) "和" (&sqcup (Step $k_n $ttv) (Step $k_m $ffv))
       " (其中" (&< $m $n) ") 分别由"
       (MB (: (Lam $x (Comb (Cond $o) (par0 (Ap $Z (Comb (^ $minus1 $m) $x))) $ttv
                            (par0 (Ap (Cond $o) (par0 (Ap $Z (Comb (^ $minus1 $n) $x))) $ffv (Om $o)))))
              "和"))
       (MB (Lam $x (Comb (Cond $o) (par0 (Ap $Z (Comb (^ $minus1 $m) $x))) $ffv
                         (par0 (Ap (Cond $o) (par0 (Ap $Z (Comb (^ $minus1 $n) $x))) $ttv (Om $o))))))
       "定义.")
    (P (&= $sigma (Ty $sigma_1 $..h $sigma_n $tau)) ", " $tau "基本: 假设" $e "和" $f
       "是如上所述的有限集" $F ", " $F^ "的lub. 为了证明" $e ", " (&rArr $e $ttv)
       "是可定义的, 我们对" $F "的大小进行归纳, 然后证明" (&sqcup (Step $e $ttv) (Step $f $ffv))
       " (若存在的话) 是可定义的.")
    (P "对于" $e ", 若" (&= $F $empty) ", 则" $e "由" (Om $sigma) "定义.")
    (P "假设" (&!= $F $empty) ". 如果" $F "中有" (&rArr $e_1 $..c $e_n $d) "和"
       (&rArr (_prime $e $1) $..c (_prime $e $n) $d^) ", 使得对某个" $i ", " (&sqcup $e_i (_prime $e $i))
       "不存在, 那么" (&sqcup (Step $e_i $ttv) (Step (_prime $e $i) $ffv)) "存在且可定义, 比如说由"
       $M_1 "定义. 此外, " (: $Sqcup (par0 (&setminus $F (cur0 (&rArr $e_1 $..c $d)))))
       "和" (: $Sqcup (par0 (&setminus $F (cur0 (&rArr (_prime $e $1) $..c $d^)))))
       "可定义, 比如说分别由" $F_1 "和" $F_2 "定义. 那么" (: $Sqcup $F) "本身可由以下项定义:"
       (MB (: (Lam (Va $1 $sigma_1) $..c (Lam (Va $n $sigma_n)
                                             (Comb (PCond $tau) (Comb $M_1 (Va $i $sigma_i))
                                                   (Comb $F_2 (Va $1 $sigma_1) $..c (Va $n $sigma_n))
                                                   (Comb $F_1 (Va $1 $sigma_1) $..c (Va $n $sigma_n)))))
              ".")))
    (P "否则, 若" (&rArr $e_1 $..c $d) "和" (&rArr (_prime $e $1) $..c $d^) "在" $F "中, 则"
       (&= $d $d^) ", 并且所有的" (&sqcup $e_i (_prime $e $i)) "都存在. 取" $F "中的"
       (&rArr $e_1 $..c $e_n $d) ", 并令" (&cm $E_1 $..h $E_n) ", " $D ", " $F_1 "分别定义"
       (&cm (Step $e_1 $ttv) $..h (Step $e_n $ttv)) ", " $d "和"
       (: $Sqcup (&setminus $F (cur0 (&rArr $e_1 $..c $d)))) ". 那么" (: $Sqcup $F) "由"
       (MB (: (Lam (Va $1 $sigma_1) $..c (Lam (Va $n $sigma_n)
                                             (Comb (PCond $tau)
                                                   (par0 (Ap (Comb $E_1 (Va $1 $sigma_1)) $AND $..c $AND (Comb $E_n (Va $n $sigma_n))))
                                                   $D
                                                   (Comb $F_1 (Va $1 $sigma_1) $..c (Va $n $sigma_n)))))
              "."))
       "定义. 这里" $AND "是项" (Lam $p (Lam $q (Comb (Cond $o) $p (Comb (Cond $o) $q $ttv $ffv) $ffv)))
       ", 并用作中缀.")
    (P "对于" (&rArr $e $ttv) ", 若" (&= $F $empty) ", 则它由" (Lam $alpha^sigma $ttv) "定义.")
    (P "假设" (&!= $F $empty) ", 取" $F "中的" (&rArr $e_1 $..c $e_n $d) ", 并令"
       (&cm $E_1 $..h $E_n) ", " $D ", " $F_1 "分别定义" (&cm $e_1 $..h $e_n) ", " (&rArr $d $ttv) ", "
       (&rArr (par0 (: $Sqcup (&setminus $F (cur0 (&rArr $e_1 $..c $d))))) $ttv) ". 那么" (&rArr $e $ttv) "由"
       (MB (: (Lam $alpha^sigma (Comb (Cond $o) (par0 (Ap $D (Comb $alpha^sigma $E_1 $..c $E_n)))
                                      (Comb $F_1 $alpha^sigma) (Om $o)))
              "."))
       "定义.")
    (P "若" (&sqcup (Step $e $ttv) (Step $f $ffv)) "存在, 则" (&sqcup $e $f) "不存在, 因此" $F "中有"
       (&rArr $e_1 $..c $e_n $d) ", " $F^ "中有" (&rArr (_prime $e $1) $..c (_prime $e $n) $d^)
       ", 使得" (&cm (&sqcup $e_1 (_prime $e $1)) $..h (&sqcup $e_n (_prime $e $n))) "存在, 但"
       (&!= $d $d^) ". 令" (&cm $E_1 $..h $E_n) ", " $F_1 ", " (_prime $F $1) ", " $D "分别定义"
       (&cm (par0 (&sqcup $e_1 (_prime $e $1))) $..h (par0 (&sqcup $e_n (_prime $e $n))))
       ", " (&rArr $e $ttv) ", " (&rArr $f $ttv) ", " (&sqcup (Step $d $ttv) (Step $d^ $ffv)) ". 那么"
       (&sqcup (Step $e $ttv) (Step $f $ffv)) "由"
       (MB (Lam $alpha^sigma (Comb (Cond $o) (par0 (Ap $D (Comb $alpha^sigma $E_1 $..c $E_n)))
                                   (Comb $F_1 $alpha^sigma) (Comb $NEG (Comb (_prime $F $1) $alpha^sigma)))))
       "定义, 其中" $NEG "是项" (Lam $p (Comb (Cond $o) $p $ffv $ttv)) ".")
    (P "引理证毕."))
   (P "现在可以证明" (Ref "thm-full-abstraction") "了. 首先假设" $M_sigma "和" $N_sigma "是" $LPA
      "项, 使得" (&osqPA $M_sigma $N_sigma) "但" (&nsqAPA $M_sigma $N_sigma) ". 再假设" $M_sigma "和"
      $N_sigma "是闭的, 并且分别在" $D_sigma "中定义" $f "和" $g ", 其中"
      (&= $sigma (Ty $sigma_1 $..h $sigma_n $tau)) ", " $tau "基本. 那么" (&nsqsube $f $g) ". 因此在"
      (&cm (_ $D $sigma_1) $..h (_ $D $sigma_n)) "中存在" (&cm $x_1 $..h $x_n) ", 使得"
      (&!= (: (app $f $x_1) $..c (par0 $x_n)) $bottom) "且"
      (&!= (: (app $f $x_1) $..c (par0 $x_n)) (: (app $g $x_1) $..c (par0 $x_n)))
      ". 由于" (&cm (_ $D $sigma_1) $..h (_ $D $sigma_n)) "是代数的, 并且" $D_tau
      "的每个元素都是有限的, 我们可以假设" (&cm $x_1 $..h $x_n) "是有限的, 因此由"
      (Ref "lem-finite-definable") ", 它们可以由闭" $LPA "项定义, 比如说" (&cm $X_1 $..h $X_n)
      ". 那么由" (Ref "thm-termination") "的类比, " (Ap $M_sigma $X_1 $..c $X_n) "终止于一个常量"
      $c ", 而" (Ap $N_sigma $X_1 $..c $X_n) "如果终止, 则终止于一个不同的常量. 这与"
      (&osqPA $M_sigma $N_sigma) "矛盾, 因此对于闭的" $M_sigma ", " $N_sigma ", 若"
      (&osqPA $M_sigma $N_sigma) ", 则" (&sqAPA $M_sigma $N_sigma) ". 对于自由变量为"
      (cur0 (&cm $alpha_1 $..h $alpha_n)) "的开的" $M_sigma ", " $N_sigma ", 我们有"
      (&osqPA $M_sigma $N_sigma) "蕴涵"
      (&osqPA (Lam $alpha_1 $..c (Lam $alpha_n $M)) (Lam $alpha_1 $..c (Lam $alpha_n $N))) ", 蕴涵"
      (&sqAPA (Lam $alpha_1 $..c (Lam $alpha_n $M)) (Lam $alpha_1 $..c (Lam $alpha_n $N))) ", 蕴涵"
      (&sqAPA $M_sigma $N_sigma) ". " (&sqAPA $M_sigma $N_sigma) "蕴涵" (&osqPA $M_sigma $N_sigma)
      "这一点从上面关于" $APA "的说明中已经知道, 而" (Ref "thm-full-abstraction") "的其余部分是直接的.")
   (P "现在我们将看到, " (Ref "thm-full-abstraction") "的类比对" $AP1 "和" $AP2
      "都不成立, 因此, 如果我们想要与" (_ $Eval $sPA) "有良好的对应, 我们就更倾向于用" $APA
      "给出的" $LPA "的指称语义, 而不是任一个" (_ $A:script (: (Mi "P") $i)) ".")
   (P "对于" $AP1 ", 考虑项"
      (MB (: (&= $N (Ap (_ $Y (Fn $iota $iota))
                        (par0 (Lam $alpha (Lam $x (Comb (Cond $iota) (par0 (Ap $Z $x)) $k_0
                                                        (par0 (Ap $plus1 (par0 (Ap $alpha (Comb $minus1 $x)))))))))))
             "."))
      "{译注: 原文此处漏掉了" $plus1 ", 那样的话" $N "定义的是常数函数" $0 ", 而不是恒等函数; "
      "比较" (Ref "thm-isomorphism") "的证明中的项" $M ".} 那么" (&apPA $N (Abs $x $x)) ", 因为"
      (&eqPA $N (Abs $x $x)) ". 但由于" (&= (App (Den $AhP1 $N) $bottom $infin) $bottom) ", "
      ((sr $nequiv (Mi "P1")) $N (Abs $x $x)) ". 还要注意" ((sr $equiv (Mi "P2")) $N (Abs $x $x)) ".")
   (P "对于" $AP2 ", 考虑项" $N_i "和" $M_i " " (par0 (&= $i (&cm $0 $1))) ", 定义为: "
      (&= $N_0 (Lam $p (Comb (Cond $o) $p $ttv (Om $o)))) ", 它在" $AP2 "给出的domain族"
      (cur0 $D_sigma) "中定义" (&sqcup (Step $ttv $ttv) (Step $T $T)) "; 以及"
      (&= $N_1 (Lam $p (Comb (Cond $o) $p (Om $o) $ffv))) ", 它定义" (&sqcup (Step $ffv $ffv) (Step $T $T)) ".")
   (P "令"
      (MB (Lines (: (&= $M_0 (par0 (Lam $alpha (Comb (Cond $o) (par0 (Ap $alpha $N_0))
                                                     (par0 (Ap (Cond $o) (par0 (Ap $alpha $N_1)) (Om $o) $ttv))
                                                     (Om $o)))))
                    ",")
                 (: (&= $M_1 (par0 (Lam $alpha (Comb (Cond $o) (par0 (Ap $alpha $N_0))
                                                     (par0 (Ap (Cond $o) (par0 (Ap $alpha $N_1)) (Om $o) $ffv))
                                                     (Om $o)))))
                    ",")))
      "其中" $alpha "的类型为" (&-> (Fn $o $o) $o) ". 令"
      (&= $h (&sqcup (par0 (&rArr (Step $ttv $ttv) $ttv)) (par0 (&rArr (Step $ffv $ffv) $ffv))))
      ", 它存在, 因为" (_ $D (Ty (Ty $o $o) $o)) "是完全格.")
   (P "那么" (&= (App (Den $AhP2 $M_0) $bottom $h) (&!= $ttv $ffv) (App (Den $AhP2 $M_1) $bottom $h))
      ". 因此" ((sr $nequiv (Mi "P2")) $M_0 $M_1) ".")
   (P "转到" $APA "的domain族" (cur0 $D_sigma) ", " $N_0 "和" $N_1 "分别定义" (Step $ttv $ttv) "和"
      (Step $ffv $ffv) ". 假设" $h "在" (_ $D (Ty (Ty $o $o) $o)) "中. 若"
      (&!= (App (Den $AhPA $M_0) $bottom $h) $bottom) ", 则" (&= (app $h (Step $ttv $ttv)) $ttv) "且"
      (&= (app $h (Step $ffv $ffv)) $ffv) ", 这是一个矛盾, 因为那样的话"
      (&sqsupe (app $h (par0 (&sqcup (Step $ttv $ttv) (Step $ffv $ffv)))) (&cm $ttv $ffv))
      ". 因此对适当的" $sigma ", " (&eqPA $M_0 (Om $sigma)) ", 类似地" (&eqPA $M_1 (Om $sigma))
      ". 因此" ((sr $nequiv (Mi "P2")) $M_0 $M_1) "但" (&apPA $M_0 $M_1) ". 还要注意"
      ((sr $equiv (Mi "P1")) $M_0 $M_1) ".")
   (P "暂时回到" $LDA ", 我们现在可以验证一个先前的断言. 对任意两个" $LDA "项" $M_sigma ", " $N_sigma
      ", 对于" (&= $i (&cm $1 $2)) ", 我们有" ((sr $sqsube (: (Mi "D") $i)) $M $N) "蕴涵"
      ((sr $sqsube (: (Mi "P") $i)) $M $N) "蕴涵" (&osqPA $M $N) "蕴涵" (&sqPA $M $N) "蕴涵"
      ((sr $sqsube $sDA) $M $N) "; 并且由上面的说明, 由于各个反例都没有用到" (PCond $sigma) ", "
      (_ $sqsube (Mi "D1")) ", " (_ $sqsube (Mi "D2")) "中的任何一个都不包含于另一个之中.")
   (P "我们现在考虑, 要求" $LPA "的解释相对于" (_ $Eval $sPA)
      "是完全抽象的, 会在多大程度上限制这些解释. 答案取决于所考虑的解释的类. 例如, 我们将看到, "
      $LPA "的任何完全抽象的标准解释都同构于" $AhPA ", 但存在一种更一般的完全抽象的解释, 它不同构于"
      $AhPA ". 然而, " $AhPA "将作为由完全抽象的一般解释构成的范畴中的一种弱初始元而突显出来.")
   (P "首先我们选取一个方便的一般解释的概念. " (Em "PCF的一般domain族") "是一个cpo族"
      (cur0 $D_sigma) ", 每个类型一个, 以及一个连续映射族" (cur0 (Ap^ $sigma $tau))
      ", 每对类型一个, 使得:"
      (MB (: (&: (Ap^ $sigma $tau) (bra0 (&-> (_ $D (&-> $sigma $tau)) (bra0 (&-> $D_sigma $D_tau))))) ".")))
   (P "方便时我们将省略" (Ap^ $sigma $tau) ", 写" (app $f $x) "而不写" (App (Ap^ $sigma $tau) $f $x)
      ". 这样一个族是" (Em "逐点有序的") ", 当且仅当对任意类型" $sigma ", " $tau ":"
      (MB (: $forall (&in (&cm $f $g) (_ $D (&-> $sigma $tau))) $cm
             (&sqsube $f $g) (Side "当且仅当") $quad
             (par0 (: $forall (&in $x $D_sigma) $cm (&sqsube (Ap $f $x) (Ap $g $x)))) ".")))
   (P "显然, PCF的任何domain族, 若取" (Ap^ $sigma $tau) "为通常的应用, 都提供一个逐点有序的一般族.")
   (P $L:script "的" (Em "一般解释") "是PCF的一般domain族" (ang0 (&cm (cur0 $D_sigma) (cur0 (Ap^ $sigma $tau))))
      "连同一个尊重类型的映射"
      (MB (: (&: $Ah (&-> $Terms (par0 (&-> $Env $UD)))) ","))
      " (其中" $Env "是从变量的集合到" $UD "的尊重类型的映射的集合) 使得:"
      (Ol #:attr* '((type "1"))
          (Li (: (&= (App (Den $Ah $alpha) $rho) (: $rho (&db0 $alpha))) ","))
          (Li (: (&= (App (Den $Ah (Comb (_ $M (&-> $sigma $tau)) $N_sigma)) $rho)
                     (App (Den $Ah (_ $M (&-> $sigma $tau))) $rho (App (Den $Ah $N_sigma) $rho))) ","))
          (Li "若" $M "是闭的, 则" (App (Den $Ah $M) $rho) "与" $rho "无关.")))
   (P "有时" $Ah "会与整个一般解释" (ang0 (&cm $Ah (cur0 $D_sigma) (cur0 (Ap^ $sigma $tau))))
      "混为一谈. 显然, 任何解释都提供一个一般解释. 如果一个一般解释是" $beta "转换的模型, 那么我们有:"
      (Ul (Li "(3') 若" $rho "和" $rho^ "在" (FV $M_sigma) "上取值相同, 则"
              (&= (App (Den $Ah $M) $rho) (App (Den $Ah $M) $rho^)) "."))
      "这是因为"
      (MB (Steps
           (list (App (Den $Ah $M) $rho) $=
                 (App (Den $Ah (Ap (par0 (Lam $alpha_1 $..c (Lam $alpha_n $M))) $alpha_1 $..c $alpha_n)) $rho)
                 (Txt "(由" $beta "转换)"))
           (list $ $=
                 (: (App (Den $Ah (par0 (Lam $alpha_1 $..c (Lam $alpha_n $M)))) $rho
                         (App (Den $Ah $alpha_1) $rho))
                    $..c (par0 (App (Den $Ah $alpha_n) $rho)))
                 (Txt "(由 (2))"))
           (list $ $=
                 (: (App (Den $Ah (par0 (Lam $alpha_1 $..c (Lam $alpha_n $M)))) $rho^
                         (: $rho^ (&db0 $alpha_1)))
                    $..c (par0 (: $rho^ (&db0 $alpha_n))))
                 (Txt "(由 (1), (3) 和假设)"))
           (list $ $= (App (Den $Ah $M) $rho^) (Txt "(由 (1), (2) 和" $beta "转换)")))))
   (P $L:script "的一般解释" $Ah (Em (: "相对于" (_ $Eval $L:script) "是完全抽象的"))
      ", 当且仅当对所有项" $M_sigma ", " $N_sigma ":"
      (MB (: (&osqL $M_sigma $N_sigma) (Side "当且仅当") $quad
             (par0 (: $forall (&in $rho $Env) $cm (&sqsube (App (Den $Ah $M) $rho) (App (Den $Ah $N) $rho))))
             ".")))
   (P "右边的条件写作" (&sqAh $M $N) "; " (&eqAh $M $N) "有显然的含义.")
   (P "利用乘积的显然的定义, 可以证明" $L:script "的完全抽象的一般解释的类在乘积运算下封闭. 因此, 例如, "
      (&c* $AhPA $AhPA) "是完全抽象的, 但不同构于" $AhPA ".")
   (P "为了比较一般解释, 我们引入一个方便的态射的概念. 假设"
      (ang0 (&cm $Ah (cur0 $D_sigma) (cur0 (Ap^ $sigma $tau)))) "和"
      (ang0 (&cm $Bh (cur0 $E_sigma) (cur0 (Ap^^ $sigma $tau)))) "是" $L:script "的一般解释.")
   (P (Em "态射") (&: Φ (&-> $Ah $Bh)) "是一族连续映射" (&: (Phi_ $sigma) (&-> $D_sigma $E_sigma)) ", 使得:"
      (Ol #:attr* '((type "1"))
          (Li (&= (app (Phi_ $tau) (App (Ap^ $sigma $tau) $f $x))
                  (App (Ap^^ $sigma $tau) (app (Phi_ (&-> $sigma $tau)) $f) (app (Phi_ $sigma) $x)))
              " (对任意类型" $sigma "和" $tau "; " (_ $D (&-> $sigma $tau)) "中的" $f "和" $D_sigma "中的" $x "),")
          (Li (&sqsube (app (Phi_ $sigma) (App (Den $Ah $M_sigma) $bottom)) (App (Den $Bh $M_sigma) $bottom))
              " (" $M_sigma "是类型为" $sigma "的闭项),")
          (Li (&= (app (Phi_ $sigma) (App (Den $Ah $M_sigma) $bottom)) (App (Den $Bh $M_sigma) $bottom))
              " (" $M_sigma "是类型为" $sigma "的程序).")))
   (P "这里" $bottom "是使得" (&= (app $bottom $alpha^sigma) (_ $bottom $D_sigma)) "的环境. 若" $Ah "和" $Bh
      "是" $beta "转换的模型, 可以证明 (2) 的一个更强的版本:"
      (Ul (Li "(2') " (&sqsube (app (Phi_ $sigma) (App (Den $Ah $M_sigma) $rho))
                               (App (Den $Bh $M_sigma) (&o* (par0 (: $Cup Φ)) $rho)))
              " (" $M_sigma "是类型为" $sigma "的任意项)."))
      $Ah "上的恒等态射是" (&= (_ $Id $Ah) (cur0 (Id $D_sigma))) ", 其中对" $D_sigma "中的" $x ", "
      (&= (app (Id $D_sigma) $x) $x) ". 态射的复合定义为" (&= (&o* Φ Ψ) (cur0 (&o* (Phi_ $sigma) (Psi_ $sigma))))
      ". 这样我们就有了给定语言" $L:script "的一般解释的范畴.")
   (P "若" (&: Φ (&-> $Ah $Bh)) "是同构, 那么在条件 (2) 中可以把" $sqsube "换成" $= ", 从而在条件 (2') 中也可以.")
   ((Theorem #:id "thm-weak-initial")
    (Ol #:attr* '((type "1"))
        (Li "若" $Bh "是相对于" (_ $Eval $sPA) "完全抽象的一般解释, 则存在单态射" (&: Φ (&-> $AhPA $Bh)) ".")
        (Li "若" $Ah "是相对于" (_ $Eval $sPA) "完全抽象的一般解释, 并且它具有 (1) 中赋予" $AhPA
            "的性质, 则存在唯一的同构" (&: Φ (&-> $AhPA $Ah)) ".")))
   ((proof)
    (P "(1) 我们定义" (&= Φ (cur0 (Phi_ $sigma))) "为"
       (MB (: (&= (app (Phi_ $sigma) $x)
                  (: $Sqcup (St (App (Den $Bh $M) $bottom)
                                (Txt $M "是闭的, " (App (Den $AhPA $M) $bottom) "是有限的且" (: $sqsube $x)))))
              (Side "(" (&in $x $D_sigma) ")") ".")))
    (P "首先我们验证右边的集合是有向的. 假设对" (&= $i (&cm $1 $2)) ", " (App (Den $Bh $M_i) $bottom)
       "在这个集合中. 那么每个" (&sqsube (App (Den $AhPA $M_i) $bottom) $x) ", 因此由" (Ref "lem-scott")
       ", 存在一个有限的" (App (Den $AhPA $M) $bottom) ", 其中" $M "是闭的, 使得对" (&= $i (&cm $1 $2)) ", "
       (&sqsube (App (Den $AhPA $M_i) $bottom) (App (Den $AhPA $M) $bottom) $x) ". 于是由于" $AhPA
       "是完全抽象的, " (&osqPA $M_i $M) ", 因此对" (&= $i (&cm $1 $2)) ", "
       (&sqsube (App (Den $Bh $M_i) $bottom) (App (Den $Bh $M) $bottom)) ", 正如所要求的, 因为" $Bh
       "也是完全抽象的.")
    (P "接下来我们确立" Φ "成为态射的条件 (2). 这立即从" (Phi_ $sigma) "的定义以及如下事实得出: 若"
       $M ", " $M^ "是闭项, 使得" (&sqsube (App (Den $AhPA $M^) $bottom) (App (Den $AhPA $M) $bottom))
       ", 则" (&sqsube (App (Den $Bh $M^) $bottom) (App (Den $Bh $M) $bottom)) ", 因为" $AhPA "和" $Bh
       "都是完全抽象的. {译注: 原文此处的结论误印为"
       (&sqsube (App (Den $Bh $M) $bottom) (App (Den $Bh $M^) $bottom)) ".}")
    (P "现在, 若" $M_sigma "定义" $D_sigma "的一个有限元, 我们可以看出"
       (MB (: (&= (app (Phi_ $sigma) (App (Den $AhPA $M_sigma) $bottom)) (App (Den $Bh $M_sigma) $bottom)) "."))
       "这由条件 (2) 和" (Phi_ $sigma) "的定义得出. 它确立了" Φ "成为态射的条件 (3), 并表明对"
       $D_sigma "中的" $x ", " (&= (app (Phi_ $sigma) $x) (: $Sqcup (St (app (Phi_ $sigma) $d) (Txt (&sqsube $d $x) "且有限"))))
       ". 这后一个说明蕴涵" (Phi_ $sigma) "是连续的.")
    (P "对于条件 (1), 我们计算:"
       (MB (Steps
            (list (app (Phi_ $tau) (app $f $x)) $=
                  (: $Sqcup (St (app (Phi_ $tau) (app $f^ $x^))
                                (Txt (&cm $f^ $x^) "有限且分别" (: $sqsube (&cm $f $x)))))
                  (Txt "(" (Phi_ $tau) "是连续的)"))
            (list $ $=
                  (: $Sqcup (St (app (Phi_ $tau) (App (Den $AhPA $F) $bottom (App (Den $AhPA $X) $bottom)))
                                (Txt $F "和" $X "是定义分别" (: $sqsube (&cm $f $x)) "的有限元的" $LPA "项")))
                  $)
            (list $ $= (: $Sqcup (St (app (Phi_ $tau) (App (Den $AhPA (Ap $F $X)) $bottom)) $..c)) $)
            (list $ $= (: $Sqcup (St (App (Den $Bh (Ap $F $X)) $bottom) $..c))
                  (Txt "(每个" (Ap $F $X) "都定义一个有限元)"))
            (list $ $= (: $Sqcup (St (App (Ap^ $sigma $tau) (App (Den $Bh $F) $bottom) (App (Den $Bh $X) $bottom)) $..c)) $)
            (list $ $= (App (Ap^ $sigma $tau)
                            (: $Sqcup (St (App (Den $Bh $F) $bottom) (Txt $F "定义一个有限元" (: $sqsube $f))))
                            (: $Sqcup (St (App (Den $Bh $X) $bottom) (Txt $X "定义一个有限元" (: $sqsube $x)))))
                  (Txt "(" (Ap^ $sigma $tau) "是连续的)"))
            (list $ $= (App (Ap^ $sigma $tau) (app (Phi_ (&-> $sigma $tau)) $f) (app (Phi_ $sigma) $x)) $))))
    (P "因此" Φ "确实是一个态射. 为了证明它是单态射, 只需证明每个" (Phi_ $sigma) "都是1-1的. 对基本的"
       $sigma "这是清楚的, 因为此时" $D_sigma "的所有元素都是可定义的, 我们可以使用条件 (3). 假设对"
       (&= $i (&cm $1 $..h $n)) ", " (Phi_ $sigma_i) "是1-1的. 我们证明对" (&= $sigma (Ty $sigma_1 $..h $sigma_n $tau))
       ", " $tau "基本, " (Phi_ $sigma) "也是1-1的. 假设对" (&in (&cm $f $g) $D_sigma) "有"
       (&= (app (Phi_ $sigma) $f) (app (Phi_ $sigma) $g)) ". 分别取" (&cm (_ $D $sigma_1) $..h (_ $D $sigma_n))
       "中的" (&cm $x_1 $..h $x_n) ". 那么"
       (MB (Steps
            (list (app (Phi_ $tau) (Ap $f $x_1 $..c $x_n)) $=
                  (: (app (Phi_ $sigma) $f) (app (Phi_ $sigma_1) $x_1) $..c (app (Phi_ $sigma_n) $x_n))
                  (Txt "(由条件 (1))"))
            (list $ $= (app (Phi_ $tau) (Ap $g $x_1 $..c $x_n)) $)))
       "因此由于" (Phi_ $tau) "是1-1的, " (&= (Ap $f $x_1 $..c $x_n) (Ap $g $x_1 $..c $x_n)) ". 因此"
       (Phi_ $sigma) "是1-1的, 并且由归纳, " Φ "是单态射. {译注: 原文这里的等式左边误印为"
       (app (Phi_ $sigma) (Ap $f $x_1 $..c $x_n)) ", 最后一个因子误印为" (app (Phi_ $sigma_n) $sigma_n) ".}")
    (P "(2) 令" $Ah "是这样一个解释. 令" (&: Φ (&-> $AhPA $Ah)) "是第1部分给出的单态射, 并令"
       (&: (&prime Φ) (&-> $Ah $AhPA)) "是任一单态射" -- "由假设, 这样的单态射存在. 使用条件 (1) 和 (3) 对"
       $sigma "做直接的归纳, 可以表明" $AhPA "在以下意义上是刚性的: 唯一的态射"
       (&: Ψ (&-> $AhPA $AhPA)) "是恒等态射. 因此" (&o* (&prime Φ) Φ) "是恒等态射, 并且由于" (&prime Φ)
       "是单态射, " (&o* Φ (&prime Φ)) "也是恒等态射.")
    (P "证明完毕."))
   (P "大概第1部分的证明中定义的" (Phi_ $sigma) "一般而言并不唯一, 因此我们不能期望" $APA
      "是这个显然的范畴中的初始对象. 无论如何, 这个定理确实把" $APA "刻画为一种弱初始对象.")
   ((Theorem #:id "thm-isomorphism")
    "令" (ang0 (&cm $Ah (cur0 $E_sigma) (cur0 (Ap^ $sigma $tau)))) "是" $LPA "的一个逐点有序的一般解释, 它相对于"
    (_ $Eval $sPA) "是完全抽象的. 再假设"
    (&= (App (Den $Ah (_ $Y (Ty $iota $iota))) $bottom $f) (: (lub (&>= $n $0) (app (^ $f $n) $bottom))))
    " (" $f "在" (_ $E (Ty $iota $iota)) "中), 并且" (_ $E (Ty $o $o)) "中存在元素" $T "和" $F ", 使得:"
    (MB (Lines (: (&= (app $T $x)
                      (Choice0 ((App (Den $Ah $ttv) $bottom) (Txt "(若" (&nsqsube $x (App (Den $Ah $ffv) $bottom)) ")"))
                               ($bottom (Txt "(否则)"))))
                  ",")
               (: (&= (app $F $x)
                      (Choice0 ((App (Den $Ah $ffv) $bottom) (Txt "(若" (&nsqsube $x (App (Den $Ah $ttv) $bottom)) ")"))
                               ($bottom (Txt "(否则)"))))
                  ".")))
    "那么" $Ah "同构于" $AhPA ".")
   ((proof)
    (P "在这个证明中, 我们把闭" $LPA "项与其指称混为一谈, 并且在方便时继续省略" (Ap^ $sigma $tau) ".")
    (P "我们首先证明" $E_o "与" $D_o "是同构的. 注意到"
       (&sqAh (Ap (Va $0 (Ty $o $o)) $p) (Ap (par0 (Ap (PCond $o) $p)) (par0 (Ap (Va $0 (Ty $o $o)) $ttv)) (par0 (Ap (Va $0 (Ty $o $o)) $ffv))))
       ", 因为" (_ $sqsube $AhPA) "在这两个项之间成立, 并且" $Ah "和" $AhPA "都是完全抽象的.")
    (P "由此, 通过选择适当的" $rho "并使用一般解释的条件 (1) 和 (2), 可知对" (_ $E (Ty $o $o))
       "中任意的" $f "和" $E_o "中的" $d ", " (&sqsube (Ap $f $d) (Ap (PCond $o) $d (par0 (app $f $ttv)) (par0 (app $f $ffv)))) ".")
    (P "类似地, 对" (_ $E (Ty $o $o)) "中任意的" $f "和" $E_o "中的" $d ", "
       (&sqsupe (Ap $f $d) (Ap (Cond $o) $d (par0 (app $f $ttv)) (par0 (app $f $ffv))))
       ". 这些事实将被反复使用.")
    (P "我们现在证明" $E_o "的每个元素" $d "要么" (: $sqsube $ttv) ", 要么" (: $sqsube $ffv)
       ". 否则假设" $E_o "中的" $d "满足" (&nsqsube $d $ttv) "且" (&nsqsube $d $ffv) ". 那么"
       (&= $e (par0 (Ap (PCond $o) (par0 $d) (par0 $ttv) (par0 $ffv)))) "满足" (&sqsupe $e $ttv) "且" (&sqsupe $e $ffv) ".")
    (P "因为一方面,"
       (MB (Steps
            (list (Ap (PCond $o) (par0 $d) (par0 $ttv) (par0 $ffv)) $sqsupe
                  (Ap (PCond $o) (par0 $d) (par0 $ttv) (par0 $bottom)) $)
            (list $ $= (Ap (PCond $o) (par0 $d) (par0 (app $T $ttv)) (par0 (app $T $ffv))) $)
            (list $ $sqsupe (app $T $d) (Txt "(由上面的说明)"))
            (list $ $= $ttv (Txt "(因为" (&nsqsube $d $ffv) ")"))))
       "另一方面,"
       (MB (Steps
            (list (Ap (PCond $o) (par0 $d) (par0 $ttv) (par0 $ffv)) $sqsupe
                  (Ap (PCond $o) (par0 $d) (par0 $bottom) (par0 $ffv)) $)
            (list $ $= (Ap (PCond $o) (par0 $d) (par0 (app $F $ttv)) (par0 (app $F $ffv))) $)
            (list $ $sqsupe (app $F $d) (Txt "(由上面的说明)"))
            (list $ $= $ffv (Txt "(因为" (&nsqsube $d $ttv) ")")))))
    (P "现在" (Om $o) "指称" $bottom ", 因为" (&sqAh (Om $o) $p) ", 而且"
       (&eqAh (Om $o) (Ap (Cond $o) $p (par0 (Ap (Cond $o) $p (Om $o) $ttv)) (Om $o))) ". 因此,"
       (MB (Steps
            (list $bottom $= (Ap (Cond $o) (par0 $e) (par0 (Ap (Cond $o) (par0 $e) (par0 $bottom) (par0 $ttv))) (par0 $bottom)) $)
            (list $ $sqsupe (Ap (Cond $o) (par0 $ttv) (par0 (Ap (Cond $o) (par0 $ffv) (par0 $bottom) (par0 $ttv))) (par0 $bottom))
                  (Txt "(因为" (&sqsupe $e (&cm $ttv $ffv)) ")"))
            (list $ $= $ttv
                  (Txt "(因为" (&eqAh (Ap (Cond $o) $ffv $p $q) $q) "且" (&eqAh (Ap (Cond $o) $ttv $p $q) $p) ")"))))
       "但这与" (&nsqAh $ttv (Om $o)) "这一事实矛盾. {译注: 原文第二行误印为"
       (Ap (Cond $o) (par0 $ttv) (par0 (Ap (Cond $o) (par0 $ffv))) (par0 $bottom) (par0 $ttv) $h (par0 $bottom)) ".}")
    (P "因此我们确实证明了" $E_o "的每个元素" $d "要么" (: $sqsube $ttv) ", 要么" (: $sqsube $ffv)
       ". {译注: 原文在这里以及下面的若干处把" $E_o ", " $E_iota "误印为" $D_o ", " $D_iota ".}")
    (P "现在我们证明" $E_o "的每个元素" $d "都是" $bottom ", " $ttv "或" $ffv ". 令"
       (MB (: (&= $J (App (Den $Ah (Lam $p (Ap (PCond $o) $p (par0 (Ap (Va $0 (Ty $o $o)) $p)) (par0 (Ap (Va $1 (Ty $o $o)) $p)))))
                          (: $bottom (bra0 (&/ $T (Va $0 (Ty $o $o)))) (bra0 (&/ $F (Va $1 (Ty $o $o)))))))
              "."))
       "显然, 由于" $beta "转换在" $Ah "中有效, 对" $E_o "中任意的" $x ", "
       (&= (app $J $x) (Ap (PCond $o) (par0 $x) (par0 (app $T $x)) (par0 (app $F $x))))
       ". 我们将证明" (&= (app $J $x) $x) " (" $x "在" $E_o "中). 我们有:"
       (MB (Steps
            (list $x $= (Ap (PCond $o) (par0 $x) (par0 $ttv) (par0 $ffv))
                  (Txt "(因为" (&eqAh $p (par0 (Ap (PCond $o) $p $ttv $ffv))) ")"))
            (list $ $= (Ap (PCond $o) (par0 $x) (par0 (app $J $ttv)) (par0 (app $J $ffv))) $)
            (list $ $sqsupe (app $J $x) $)
            (list $ $sqsupe (Ap (Cond $o) (par0 $x) (par0 (app $J $ttv)) (par0 (app $J $ffv))) $)
            (list $ $= (Ap (Cond $o) (par0 $x) (par0 $ttv) (par0 $ffv)) $)
            (list $ $= $x (Txt "(因为" (&eqAh $p (par0 (Ap (Cond $o) $p $ttv $ffv))) ")")))))
    (P "现在令" $d "在" $E_o "中. 由于" (&sqsube $d $ttv) "或" (&sqsube $d $ffv) ", 有三种情形."
       (MB (Tab #:attr* '((columnspacing "1em 2em 0.3em 0.3em")) "left left right center left"
                (list (Txt "(a)") (Txt (&sqsube $d $ttv) "且" (&sqsube $d $ffv) ".") (Txt "那么" $d) $= (app $J $d))
                (list $ $ $ $= (Ap (PCond $o) (par0 $d) (par0 $bottom) (par0 $bottom)))
                (list $ $ $ $= (: $bottom (Side "(因为" (&eqAh (Ap (PCond $o) $p $q $q) $q) ")") "."))
                (list (Txt "(b)") (Txt (&sqsube $d $ttv) "且" (&nsqsube $d $ffv) ".") (Txt "那么" $d) $= (app $J $d))
                (list $ $ $ $= (Ap (PCond $o) (par0 $d) (par0 $ttv) (par0 $bottom)))
                (list $ $ $ $= (Ap (PCond $o) (par0 $d) (par0 (app $T $ttv)) (par0 (app $T $ffv))))
                (list $ $ $ $sqsupe (app $T $d))
                (list $ $ $ $= (: $ttv "."))
                (list (Txt "(c)") (Txt (&nsqsube $d $ttv) "且" (&sqsube $d $ffv) ".") (Txt "那么" $d) $= (app $J $d))
                (list $ $ $ $= (Ap (PCond $o) (par0 $d) (par0 $bottom) (par0 $ffv)))
                (list $ $ $ $= (Ap (PCond $o) (par0 $d) (par0 (app $F $ttv)) (par0 (app $F $ffv))))
                (list $ $ $ $sqsupe (app $F $d))
                (list $ $ $ $= (: $ffv ".")))))
    (P "所以" (&= $E_o (cur0 (&cm $bottom $ttv $ffv))) ". 此外, " (&sqsube $bottom (&cm $ttv $ffv)) ", 因为"
       (&sqAh (Om $o) (&cm $ttv $ffv)) "; " $ttv (: $nsqsube $bottom) "和" $ffv "中的任何一个, 因为" $ttv
       (: (_ $nsqsube $Ah) (Om $o)) "和" $ffv "中的任何一个; 类似地, " $ffv (: $nsqsube $bottom) "和" $ttv
       "中的任何一个. 因此" $E_o "同构于" $D_o ". 令" (&: (Psi_ $o) (&-> $E_o $T:bold)) "为如下定义的同构:"
       (MB (: (&= (app (Psi_ $o) $e)
                  (Choice0 ($ttv (Txt "(" (&= $e (App (Den $Ah $ttv) $bottom)) ")"))
                           ($ffv (Txt "(" (&= $e (App (Den $Ah $ffv) $bottom)) ")"))
                           ($bottom (Txt "(" (&= $e (App (Den $Ah (Om $o)) $bottom)) ")"))))
              ".")))
    (P "接下来我们证明" $E_iota "同构于" $D_iota ". 显然, 元素" (App (Den $Ah $k_n) $bottom)
       "两两不可比较, 并且都" (: $sqsupe (App (Den $Ah (Om $iota)) $bottom)) ", 而后者是" $bottom ". 现在, "
       (&eqAh $x (Ap (_ $Y (Ty $iota $iota)) $M $x)) ", 其中"
       (MB (: (&= $M (Lam (Va $0 (Ty $iota $iota))
                          (Lam $x (Comb (Cond $iota) (par0 (Ap $Z $x)) $k_0
                                        (par0 (&+ (par0 (Ap (Va $0 (Ty $iota $iota)) (par0 (&- $x $1)))) $1))))))
              "."))
       "{译注: 原文漏掉了这里的" (: $lambda $x) ".}")
    (P "由于" (&= (app (_ $Y (Ty $iota $iota)) $f) (: (lub (&>= $n $0) (app (^ $f $n) $bottom)))) ", 可知, 若"
       $d "在" $E_iota "中, 则"
       (&= $d (: (lub (&>= $n $0) (par0 (App (^ $M $n) $bottom $d)))))
       " (由" (Ap^ $iota $iota) "的连续性).")
    (P "我们对" $n "归纳证明, 对" $E_iota "中所有的" $d ", " (App (^ $M $n) $bottom $d) "在"
       (&cup (St (App (Den $Ah $k_n) $bottom) (&>= $n $0)) (cur0 $bottom)) "中. 由此立即可知" $E_iota
       "同构于" $D_iota ", 并且我们可以定义一个同构" (&: (Psi_ $iota) (&-> $E_iota $D_iota)) ":"
       (MB (&= (app (Psi_ $iota) $e)
               (Choice0 ($k_n (Txt "(" (&= $e (App (Den $Ah $k_n) $bottom)) ")"))
                        ($bottom (Txt "(否则)"))))))
    (P "对于" (&= $n $0) ", 显然" (&= (App (^ $M $0) $bottom $d) $bottom) ".")
    (P "对于" (&+ $n $1) ", " (&= (App (^ $M (&+ $n $1)) $bottom $d)
                                  (par0 (Ap (Cond $iota) (par0 (Ap $Z $d)) (par0 $k_0)
                                            (par0 (&+ (App (^ $M $n) $bottom (&- $d $1)) $1)))))
       ".")
    (P "由于" (Ap $Z $d) "在" $E_o "中, 它要么是" $bottom ", 要么是" $ttv ", 要么是" $ffv ". 若它是" $bottom
       "或" $ttv ", 则左边是" $bottom "或" $k_0 ", 因为" (&eqAh (Ap (Cond $iota) (Om $o) $x $y) (Om $iota))
       "且" (&eqAh (Ap (Cond $iota) $ttv $x $y) $x) ". 否则它是" $ffv ", 左边是"
       (&+ (App (^ $M $n) $bottom (&- $d $1)) $1) ", 因为" (&eqAh (Ap (Cond $iota) $ffv $x $y) $y)
       ". 现在" (App (^ $M $n) $bottom (&- $d $1)) "要么是" $bottom ", 要么是某个" $k_n
       ". 在第一种情形下, 左边是" $bottom ", 因为" (&eqAh (&+ (Om $iota) $1) (Om $iota))
       ". 在第二种情形下, 它是" (k_ (&+ $n $1)) ", 因为" (&eqAh (&+ $k_n $1) (k_ (&+ $n $1)))
       ". 这就完成了归纳证明.")
    (P "令" (&: Φ (&-> $AhPA $Ah)) "是" (Ref "thm-weak-initial") "的证明中构造的单态射. 我们将构造一个逆态射"
       (&: Ψ (&-> $Ah $AhPA)) ". " (Psi_ $sigma) "通过归纳定义. 首先" (Psi_ $o) "和" (Psi_ $iota) "如上定义; "
       (&: (Psi_ (&-> $sigma $tau)) (&-> (_ $E (Fn $sigma $tau)) (_ $D (Fn $sigma $tau)))) "定义为:"
       (MB (: (&= (App (Psi_ (&-> $sigma $tau)) $f $d) (app (Psi_ $tau) (App (Ap^ $sigma $tau) $f (app (Phi_ $sigma) $d))))
              (Side "(" (&in $f (_ $E (&-> $sigma $tau))) ", " (&in $d $D_sigma) ")") "."))
       "它显然是连续的. {译注: 原文此处把" (&in $d $D_sigma) "误印为" (&in $x $D_sigma) ".}")
    (P "我们现在通过归纳证明对所有的" $tau ", " (Phi_ $tau) "和" (Psi_ $tau) "互逆. 当" $tau
       "基本时这是清楚的. 对于" (&-> $sigma $tau) ", " (_ $E (&-> $sigma $tau)) "中的" $f "和" $E_sigma
       "中的" $e ", 我们计算:"
       (MB (Steps
            (list (App (Ap^ $sigma $tau) (app (&o* (Phi_ (&-> $sigma $tau)) (Psi_ (&-> $sigma $tau))) $f) $e) $=
                  (App (Ap^ $sigma $tau) (app (&o* (Phi_ (&-> $sigma $tau)) (Psi_ (&-> $sigma $tau))) $f)
                       (app (&o* (Phi_ $sigma) (Psi_ $sigma)) $e))
                  (Txt "(由归纳假设)"))
            (list $ $= (app (Phi_ $tau) (App (par0 (app (Psi_ (&-> $sigma $tau)) $f)) (app (Psi_ $sigma) $e))) $)
            (list $ $= (app (Phi_ $tau) (app (Psi_ $tau) (App (Ap^ $sigma $tau) $f (app (Phi_ $sigma) (app (Psi_ $sigma) $e)))))
                  (Txt "(由" (Psi_ (&-> $sigma $tau)) "的定义)"))
            (list $ $= (App (Ap^ $sigma $tau) $f $e) (Txt "(由归纳假设)")))))
    (P "由于" $Ah "是逐点有序的, 可知"
       (&= (&o* (Phi_ (&-> $sigma $tau)) (Psi_ (&-> $sigma $tau))) (Id (_ $E (Fn $sigma $tau))))
       ". 此外,"
       (MB (Steps
            (list (&o* (Phi_ (&-> $sigma $tau)) (par0 (&o* (Psi_ (&-> $sigma $tau)) (Phi_ (&-> $sigma $tau))))) $=
                  (&o* (par0 (&o* (Phi_ (&-> $sigma $tau)) (Psi_ (&-> $sigma $tau)))) (Phi_ (&-> $sigma $tau))))
            (list $ $= (&o* (Id (_ $E (Fn $sigma $tau))) (Phi_ (&-> $sigma $tau))))
            (list $ $= (: (&o* (Phi_ (&-> $sigma $tau)) (Id (_ $D (Fn $sigma $tau)))) "."))))
       "因此由于" (Phi_ (&-> $sigma $tau)) "是1-1的, "
       (&= (&o* (Psi_ (&-> $sigma $tau)) (Phi_ (&-> $sigma $tau))) (Id (_ $D (Fn $sigma $tau))))
       ", 归纳完毕.")
    (P "现在我们可以确立" Ψ "成为态射的条件 (1). 对于" (&in $f (_ $E (&-> $sigma $tau))) "和" $E_sigma
       "中的" $x ", 我们有:"
       (MB (Steps
            (list (App (Psi_ (&-> $sigma $tau)) $f (app (Psi_ $sigma) $x)) $=
                  (app (Psi_ $tau) (App (Ap^ $sigma $tau) $f (app (&o* (Phi_ $sigma) (Psi_ $sigma)) $x)))
                  (Txt "(由" (Psi_ (&-> $sigma $tau)) "的定义)"))
            (list $ $= (app (Psi_ $tau) (App (Ap^ $sigma $tau) $f $x))
                  (Txt "(因为" (&= (&o* (Phi_ $sigma) (Psi_ $sigma)) (Id $E_sigma)) ")")))))
    (P "对于条件 (2) 和 (3), 只需证明"
       (MB (Tab #:attr* '((columnspacing "2em")) "left left"
                (list (Txt "(*)") (: (&= (app (Phi_ $sigma) (App (Den $AhPA $M_sigma) $bottom)) (App (Den $Ah $M_sigma) $bottom)) ","))))
       " (" $M_sigma "是类型为" $sigma "的闭项), 因为那样就有"
       (MB (: (&= (app (Psi_ $sigma) (App (Den $Ah $M_sigma) $bottom))
                  (app (&o* (Psi_ $sigma) (Phi_ $sigma)) (App (Den $AhPA $M_sigma) $bottom))
                  (App (Den $AhPA $M_sigma) $bottom))
              "."))
       "{译注: 从 (*) 起直到这个证明结束, 原文沿用了" (Ref "thm-weak-initial") "的证明中的记号, 把这里的"
       $AhPA "和" $Ah "分别写成了" $Ah "和" $Bh "; 这里按本定理的记号改正.}")
    (P "当" $sigma "是基本类型时, (*) 由于" Φ "是态射的条件 (3) 而成立. 对于"
       (&= $sigma (Ty $sigma_1 $..h $sigma_n $tau)) ", " $tau "基本, 令" (&cm $e_1 $..h $e_n) "是"
       (&cm (_ $E $sigma_1) $..h (_ $E $sigma_n)) "的有限元. 那么存在类型为" (&cm $sigma_1 $..h $sigma_n)
       "的闭项" (&cm (_ $M $sigma_1) $..h (_ $M $sigma_n)) ", 它们定义有限元"
       (&cm (app (Psi_ $sigma_1) $e_1) $..h (app (Psi_ $sigma_n) $e_n)) ". 那么,"
       (MB (Steps
            (list (: (app (Phi_ $sigma) (App (Den $AhPA $M_sigma) $bottom)) (par0 $e_1) $..c (par0 $e_n)) $=
                  (: (app (Phi_ $sigma) (App (Den $AhPA $M_sigma) $bottom))
                     (par0 (app (Phi_ $sigma_1) (App (Den $AhPA (_ $M $sigma_1)) $bottom))) $..c
                     (par0 (app (Phi_ $sigma_n) (App (Den $AhPA (_ $M $sigma_n)) $bottom))))
                  $)
            (list $ $= (app (Phi_ $tau) (App (Den $AhPA (Ap $M_sigma (_ $M $sigma_1) $..c (_ $M $sigma_n))) $bottom)) $)
            (list $ $= (App (Den $Ah (Ap $M_sigma (_ $M $sigma_1) $..c (_ $M $sigma_n))) $bottom) $)
            (list $ $= (: (App (Den $Ah $M_sigma) $bottom)
                          (par0 (App (Den $Ah (_ $M $sigma_1)) $bottom)) $..c
                          (par0 (App (Den $Ah (_ $M $sigma_n)) $bottom)))
                  $)
            (list $ $= (: (App (Den $Ah $M_sigma) $bottom)
                          (par0 (app (Phi_ $sigma_1) (App (Den $AhPA (_ $M $sigma_1)) $bottom))) $..c
                          (par0 (app (Phi_ $sigma_n) (App (Den $AhPA (_ $M $sigma_n)) $bottom))))
                  (Txt "(由" Φ "的一个已知性质)"))
            (list $ $= (: (App (Den $Ah $M_sigma) $bottom) (par0 $e_1) $..c (par0 $e_n)) $))))
    (P "因此, 由于" $Ah "是逐点有序的且" $E_sigma "是代数的, (*) 成立. 因此" Ψ "是态射. 现在, 由于对所有的"
       $sigma ", " (Phi_ $sigma) "和" (Psi_ $sigma) "互逆, " Φ "和" Ψ "也互逆. 因此两者都是同构, 证明完毕."))
   (P "仔细考察证明可以看出, 我们并不需要使用完全抽象的全部力量. 实际上只需要关系"
      (St (&sqAh $M $N) (&osqPA $M $N)) "的一个递归子集.")
   (P "这个定理适用于任何完全抽象的标准解释, 实际上适用于任何其中" (_ $Y (Ty $iota $iota))
      "被赋予标准指称的完全抽象的解释. 它也适用于任何完全抽象的逐点有序的一般解释, 只要其基本domain同构于"
      $AhPA "的相应的基本domain, 尽管更快的办法是注意到, 在上面的证明中, 关于"
      (_ $Y (Ty $iota $iota)) ", " $T "和" $F "的假设仅被用来确立基本domain的同构. 我们猜想存在一个完全抽象的解释, 其中"
      (_ $Y (Ty $iota $iota)) "没有被赋予标准指称.")
   (H2. "可计算性")
   (P "现在是面对第3章中提出的一个问题的时候了. 假设给定由" $APA "提供的" $LPA "的domain族"
      (cur0 $D_sigma) ". " $LPA "是不是正确的语言, 即所有的可计算元都可由" $LPA "项定义, 并且反过来, 所有的"
      $LPA "项都定义可计算元? 把递归可枚举的有限元集合的lub取作可计算元似乎是自然的. "
      "为了使这个想法精确, 我们首先说明如何用整数对有限元进行编码.")
   (P (&= $sigma $o) ": 令" $0 "编码" (&= (e_ $0 $o) $bottom) ", " $1 "编码" (&= (e_ $1 $o) $ttv) ", "
      (&cm $2 $3 $..h) "编码" (&cm (e_ $2 $o) (e_ $3 $o) $..h) ", 其中当" (&>= $n $2) "时"
      (&= (e_ $n $o) $ffv) ". 于是" (&cm (e_ $0 $o) (e_ $1 $o) $..h) "枚举了" $D_o "的有限元.")
   (P (&= $sigma $iota) ": 令" $0 "编码" (&= (e_ $0 $iota) $bottom) ", " (par0 (&+ $n $1)) "编码"
      (&= (e_ (&+ $n $1) $iota) $n) ". 于是" (&cm (e_ $0 $iota) (e_ $1 $iota) $..h) "枚举了" $D_iota "的有限元.")
   (P (&= $sigma (Ty $sigma_1 $..h $sigma_n $tau)) ", " $tau "基本且" (&> $n $0) ": 令"
      (ang0 (&cm $d* $..h $d*)) "是任一" (par0 (&+ $n $1)) "元组整数的编码函数, 每个整数" $m "都是"
      (ang0 (&cm (_ (par0 $m) $1) $..h (_ (par0 $m) $n) (_ (par0 $m) (&+ $n $1)))) "的编码.")
   (P "那么" (&= $m (: (__ $sum (&>= $i $0)) (^ $2 $m_i))) "编码" (&= (e_ $m $sigma) (: $Sqcup $F))
      ", 其中, 若"
      (MB (&= $F^ (St (par0 (&rArr (e_ (_ (par0 $m_i) $1) $sigma_1) $..c
                                   (par0 (: (&rArr (e_ (_ (par0 $m_i) $n) $sigma_n) (e_ (_ (par0 $m_i) (&+ $n $1)) $tau)) $..c))))
                      (&>= $i $0))))
      "那么要么" $F^ "满足" (Ref "lem-scott") "之后提到的条件, 且" (&= $F $F^) "; 要么" $F^
      "不满足这些条件, 而" (&= $F $empty) ". 在第二种情形下, 我们说" $m "作为" (: $sigma "编码")
      "是平凡的. 于是" (&cm (e_ $0 $sigma) (e_ $1 $sigma) $..h) "枚举了" $D_sigma "的有限元, "
      (&= (e_ $0 $sigma) $bottom) ".")
   (P "关系" (&sqsube (e_ $m $sigma) (e_ $n $sigma)) ", " (Q (: (&sqcup (e_ $n $sigma) (e_ $m $sigma)) "存在"))
      ", 以及函数" (&= (app (e_ $n (&-> $sigma $tau)) (e_ $m $sigma)) (e_ $k $tau)) "和"
      (&= (: (e_ $n $sigma) $sqcupd (e_ $m $sigma)) (e_ $k $sigma)) " (其中若"
      (&sqcup (e_ $n $sigma) (e_ $m $sigma)) "存在, 则"
      (&= (: (e_ $n $sigma) $sqcupd (e_ $m $sigma)) (&sqcup (e_ $n $sigma) (e_ $m $sigma)))
      ", 否则为" (e_ $0 $sigma) "), 在它们的下标上都是原始递归的. "
      "{译注: 扫描件中这里的两个上确界符号无法区分; 依文意, 后一个是一个处处有定义的运算, 这里记作"
      $sqcupd "以示区别.}")
   (P "所以我们说" (&in $x $D_sigma) "是" (Em "可计算的") ", 当且仅当" (St $n (&sqsube (e_ $n $sigma) $x)) "是r.e.的.")
   (P "一个等价的定义是: " $x "是一条链" (&sqsube (e_ (_ $n $0) $sigma) (e_ (_ $n $1) $sigma) $..c)
      "的lub, 其中序列" (&cm (_ $n $0) (_ $n $1) $..h) "是原始递归的.")
   (P "事实证明, 每个" $LPA "可定义的元素都是可计算的, 但或许令人惊讶的是, 逆命题不成立. 要看出每个"
      $LPA "项都定义一个可计算元, 一种方法是首先通过通常的组合子方法注意到, 在" (_ $equiv $sPA)
      "的意义下, 所有的项都是项" (&cm $plus1 $minus1 $k_0 $ttv $ffv $Z (Cond $sigma) (PCond $sigma) (_ $Y $sigma_1)
                                 (_ $S (&cm $sigma_1 $sigma_2 $sigma_3))) "和" (_ $K (&cm $sigma_1 $sigma_2))
      " (所有的" $sigma_1 ", " $sigma_2 "和" $sigma_3 "以及基本的" $sigma ") 的组合, 其中:"
      (MB (Lines (: (&= (_ $K (&cm $sigma_1 $sigma_2)) (Lam (Va $1 $sigma_1) (Lam (Va $2 $sigma_2) (Va $1 $sigma_1)))) ",")
                 (: (&= (_ $S (&cm $sigma_1 $sigma_2 $sigma_3))
                        (Lam (Va $3 (Ty $sigma_1 $sigma_2 $sigma_3))
                             (Lam (Va $2 (Ty $sigma_1 $sigma_2))
                                  (Lam (Va $1 $sigma_1)
                                       (par0 (Ap (par0 (Ap (Va $3 (Ty $sigma_1 $sigma_2 $sigma_3)) (Va $1 $sigma_1)))
                                                 (par0 (Ap (Va $2 (Ty $sigma_1 $sigma_2)) (Va $1 $sigma_1)))))))))
                    "."))))
   (P "其次, 所有这些项都定义可计算元, 并且可计算元的类在应用下封闭. 为了对"
      (_ $K (&cm $sigma_1 $sigma_2)) ", " (_ $S (&cm $sigma_1 $sigma_2 $sigma_3)) "和" (_ $Y $sigma_1)
      "看出这一点, 可以不太困难地证明: " (_ $K (&cm $sigma_1 $sigma_2)) "定义"
      (MB (: (: $Sqcup (St (&rArr (e_ $n_1 $sigma_1) (e_ $n_2 $sigma_2) (e_ $n_1 $sigma_1)) (&>= (&cm $n_1 $n_2) $0))) ","))
      (_ $S (&cm $sigma_1 $sigma_2 $sigma_3)) "定义"
      (MB (: (: $Sqcup (St (&rArr (par0 (&rArr (e_ $n_1 $sigma_1) (e_ $n_2 $sigma_2) (e_ $n_3 $sigma_3)))
                                  (par0 (&rArr (e_ $n_1 $sigma_1) (e_ $n_2 $sigma_2)))
                                  (e_ $n_1 $sigma_1) (e_ $n_3 $sigma_3))
                           (&>= (&cm $n_1 $n_2 $n_3) $0)))
             ","))
      "而" (_ $Y $sigma_1) "定义"
      (MB (: $Sqcup (St (&rArr (par0 (&sqcup (Step (e_ $0 $sigma_1) (e_ $n_1 $sigma_1)) $..c
                                             (Step (e_ $n_k $sigma_1) (e_ (_ $n (&+ $k $1)) $sigma_1))))
                               (e_ (_ $n (&+ $k $1)) $sigma_1))
                        (Txt "若它存在, 对" (&>= $k $1) ", " (&>= (&cm $n_1 $..h (_ $n (&+ $k $1))) $0))))))
   (P "其他项是容易的, 而在应用下的封闭性由下式得出:"
      (MB (: (&= (app $f $x) (: $Sqcup (St $e (Txt (&sqsube (Step $d $e) $f) "且" (&sqsube $d $x)))))
             (Side "(" (&in $f (_ $D (&-> $sigma $tau))) ", " (&in $x $D_sigma) ")") ".")))
   (P "一个不可由" $LPA "定义的可计算元是由下式定义的" (&: $exists (_ $D (Ty (Ty $iota $o) $o))) ":"
      (MB (: (&= (app $exists $f)
                 (Choice0 ($ffv (Txt "(" (&= (app $f $bottom) $ffv) ")"))
                          ($ttv (Txt "(对某个" (&>= $n $0) ", " (&= (app $f $n) $ttv) ")"))
                          ($bottom (Txt "(否则)"))))
             ".")))
   (P "它可以被看作是对存在量词的最佳的连续逼近.")
   (P "令" $F "是定义" (&rArr (_ $bottom $iota) $ffv) "的项, 并对每个" (&>= $n $0) ", 令" $T_n "是定义"
      (&rArr $n $ttv) "的项. 我们证明: 只要" $E_sigma "是基本类型的项, "
      (&= (FV $E) (cur0 (^ $alpha (Fn $iota $o)))) ", 并且对无穷多个" (&>= $n $0) ", "
      (Subst $F (^ $alpha (Fn $iota $o)) $E) "和" (Subst $T_n (^ $alpha (Fn $iota $o)) $E)
      "指称不同的东西, 其中没有一个是" (_ $bottom $sigma) ", 那么" (Subst $F (^ $alpha (Fn $iota $o)) $E)
      "对任何" $k "都不能在少于" $k "步内终止 (即, 若" (: (Subst $F (^ $alpha (Fn $iota $o)) $E) (^^ $-> $k^) $c)
      ", 则" (&> $k^ $k) "). 由于" $exists "的一个定义" $M "会提供这样一个项, 即" (Ap $M (^ $alpha (Fn $iota $o)))
      ", 我们于是会发现" (Ap $M $F) "不能终止, 然而却指称" $ffv ", 这与" (Ref "thm-termination")
      "对于PA的类比矛盾, 从而表明" $exists "不是" $LPA "可定义的.")
   (P "证明通过对" $k "归纳并按" $E_sigma "的形式分情况进行. 不失一般性, 我们可以假设" (_ $cond $D)
      "不在" $E_sigma "中出现. 对于" (&= $k $0) ", 由于" (Subst $F (^ $alpha (Fn $iota $o)) $E_sigma)
      "不是常量, 这个断言是显然的.")
   (P "对于" (&> $k $0) ", 第一种情形是" $E_sigma "具有如下形式:"
      (MB (Ap (Abs $alpha $E_1) $E_2 $..c))
      "这里" (&->PA $E $E^) "当且仅当" (&= $E^ (Ap (Subst $E_2 $alpha $E_1) $..c)) ". 由于"
      (&eqPA $E^ $E) ", 我们可以对" $E^ "应用归纳假设.")
   (P $E "具有" (Ap $Y $E_1 $..c) "的形式的情形是类似的.")
   (P $E "是常量的情形不会出现.")
   (P "在" $E "具有" (Comb $plus1 $E_1) ", " (Comb $minus1 $E_1) "或" (Comb $Z $E_1)
      "的形式的情形下, 对" $E_1 "应用归纳假设.")
   (P (&= $E (Comb (^ $alpha (Fn $iota $o)) $E_1)) "的情形导致矛盾, 因为这时存在" (&>= (&cm $n $n^) $0)
      ", " (&!= $n $n^) ", 使得" (Subst $T_n (^ $alpha (Fn $iota $o)) $E) "和"
      (Subst (_ $T $n^) (^ $alpha (Fn $iota $o)) $E) "都不定义" (_ $bottom $sigma) ". 于是"
      (Subst $T_n (^ $alpha (Fn $iota $o)) $E_1) "和" (Subst (_ $T $n^) (^ $alpha (Fn $iota $o)) $E_1)
      "必须分别定义" $n "和" $n^ ". 所以若" $T "定义" (&sqcup (Step $n $ttv) (Step $n^ $ttv)) ", "
      (Subst $T (^ $alpha (Fn $iota $o)) $E_1) "就定义某个" (: $sqsupe (&cm $n $n^)) "的东西, 这是一个矛盾.")
   (P "最后我们考虑" $E "具有" (Ap $pcond $E_1 $E_2 $E_3) "的形式的情形.")
   (P "假设" (Subst $F (^ $alpha (Fn $iota $o)) $E) "在" $k "步内终止. 有三种子情形."
      (Ol #:attr* '((type "1"))
          (Li (Subst $F (^ $alpha (Fn $iota $o)) $E_1) "在" $k_1 "步内以值" $ttv "终止, "
              (Subst $F (^ $alpha (Fn $iota $o)) $E_2) "在" $k_2 "步内终止, 且" (&> $k (par0 (&+ $k_1 $k_2)))
              ". 由归纳假设, 对除有限多个以外的所有" (&>= $n $0) ", " (Subst $T_n $alpha $E_1) "定义"
              (_ $bottom $o) "且" (Subst $T_n $alpha $E_2) "定义" (_ $bottom $sigma) ". 那么对除有限多个以外的所有"
              (&>= $n $0) ", " (Subst $T_n (^ $alpha (Fn $iota $o)) $E) "定义" (_ $bottom $sigma)
              ". 这个矛盾完成了这一子情形.")
          (Li "与情形 (1) 相同, 只是" (Subst $F (^ $alpha (Fn $iota $o)) $E_1) "以值" $ffv "终止, 且"
              (Subst $F (^ $alpha (Fn $iota $o)) $E_3) "终止.")
          (Li "对" (&= $i (&cm $2 $3)) ", " (Subst $F (^ $alpha (Fn $iota $o)) $E_i) "在" $k_i "步内以值"
              $c "终止, 其中" (&< (&+ $k_2 $k_3) $k) ". 这里对几乎所有的" (&>= $n $0) "以及"
              (&= $i (&cm $2 $3)) ", " (Subst $T_n (^ $alpha (Fn $iota $o)) $E_i) "定义" (_ $bottom $sigma)
              ", 这就完成了证明. {译注: 原文这一子情形中的下标写作" (&= $i (&cm $1 $2)) ", 但按"
              (PCond $sigma) "的归约规则 (I7), 这里应当是第二, 第三个参数.}")))
   (P "现在很自然地向" $LPA "添加一个类型为" (Ty (Ty $iota $o) $o) "的常量" $exists ", 得到" $LPAE
      ", 并在" $APA "的定义中添加一条, 得到" $APAE "的定义. " (_ $Eval $sPAE)
      "的定义以及对其性质的考察推迟进行. 从可计算性的观点看, 不需要再引入更多的常量.")
   ((Theorem #:id "thm-definability")
    (B "[可定义性定理] ")
    $D_sigma "的一个元素是可计算的, 当且仅当它可由" $LPAE "定义.")
   (P "首先, 我们可以把一个" $n "元原始递归函数" $f "看作" $D_sigma "的一个元素" (Hat $f) ", 其中"
      (&= $sigma (Ty $iota $..h $iota $iota)) ", 方式如下:"
      (MB (: (&= (: (app (Hat $f) $x_1) $..c (par0 $x_n))
                 (Choice0 ($bottom (Txt "(若某个" (&= $x_i $bottom) ")"))
                          ((appl $f $x_1 $..h $x_n) (Txt "(否则)"))))
             ".")))
   (P "在这种等同之下, 不难证明每个原始递归函数都可由一个" $LDA "项定义.")
   (P "类似地, 如果一个" $n "元原始递归谓词" $P "以相应的方式被看作" $D_sigma "的一个元素, 其中"
      (&= $sigma (Ty $iota $..h $iota $o)) ", 那么它可以由一个" $LDA "项定义.")
   (P $D_sigma "上的" (Em "分离") "关系" (^ $hash $sigma) "定义为:"
      (MB (: ((apart $sigma) $x $y) (Side "当且仅当" $x "和" $y "没有上界") ".")))
   (P "一般地, " ((apart $sigma) $x $y) "当且仅当存在分别" (: $sqsube (&cm $x $y)) "的有限元" $d ", " $e
      ", 使得" ((apart $sigma) $d $e) ". 前面已经给出了" $d "和" $e "的上界存在的一个判据.")
   (P "对于" (&= $sigma (par0 (&-> $sigma_1 $sigma_2))) ", " ((apart $sigma) $x $y) "当且仅当对"
      (_ $D $sigma_1) "中的某个有限元" $e ", " ((apart $sigma_2) (app $x $e) (app $y $e)) ".")
   (P "由此可以证明, 对" (&in (&cm $x $y $z) $D_sigma) ", 若" (&sqcup $y $z) "存在, 则"
      ((apart $sigma) $x (par0 (&sqcup $y $z))) "当且仅当" ((apart $sigma) $x $y) "或" ((apart $sigma) $x $z) ".")
   (P ((apart $sigma) $x (e_ $n $sigma)) "的一个可计算的逼近由" (&: (Hn $n $sigma) (&-> $D_sigma $D_o)) "给出, 定义为:"
      (MB (: (&= (app (Hn $n $sigma) $x)
                 (Choice0 ($ffv (Txt "(" (&sqsupe $x $e_n) ")"))
                          ($ttv (Txt "(" ((apart $sigma) $x (e_ $n $sigma)) ")"))
                          ($bottom (Txt "(否则)"))))
             ".")))
   (P (Hn $n $sigma) "的连续性由前面的说明得出.")
   ((Lemma #:id "lem-apartness")
    "存在" $LPAE "项" (&: (Hs $sigma) (_ $D (Ty $iota $sigma $o))) ", 使得" (Comb (Hs $sigma) $k_n) "定义"
    (Hn $n $sigma) ". 若" $sigma "是基本的, 则" (Hs $sigma) "是一个" $LPA "项.")
   ((proof)
    (P "证明与" (Ref "lem-finite-definable") "的证明类似. 它是对" $sigma "的归纳, 但各个子情形可以说是在"
       (Hs $sigma) "内部原始递归地处理的, 而不是在证明中处理.")
    (P "事实上, 项" (Hs $sigma) "以及闭项" (&: (EN $sigma) (Ty $iota $iota $sigma)) "通过对" $sigma
       "归纳来定义. {译注: 原文此处把" (EN $sigma) "的类型写作" (Ty $iota $iota $o) ", 但由下面的"
       (EN $iota) "可见应为" (Ty $iota $iota $sigma) ".} 每个" (Comb (EN $sigma) $k_n) "定义一个函数" $f ", 使得:"
       (MB (: (&sqsupe (app $f $bottom) (e_ $n $sigma)) ","))
       (&cm (app $f $0) (app $f $1) $..h) "是" $D_sigma "中" (: $sqsupe (e_ $n $sigma)) "的有限元的一个列表.")
    (P (&= $sigma $o) ": 取"
       (MB (&= (Hs $o) (Lam $x (Lam $p (par0 (If_ $o (Ap $Z $x) $ffv
                                                  (par0 (If_ #f (Ap $Z (Comb $minus1 $x)) (Ap $NEG $p) $p))))))))
       "以及"
       (MB (: (&= (EN $o) (Lam $x (Lam $y (par0 (If_ $o (Ap $Z $x) (Ap $Z (Comb $minus1 $y)) (Ap $Z (Comb $minus1 $x)))))))
              "."))
       "这里" (par0 (If_ $sigma $..c (Mo "---") (Mo "~~~"))) "是"
       (par0 (Ap (Cond $sigma) (par0 $..c) (par0 (Mo "---")) (par0 (Mo "~~~")))) "的缩写; " $NEG "是在"
       (Ref "lem-finite-definable") "的证明中定义的项.")
    (P (&= $sigma $iota) ": 取"
       (MB (&= (Hs $iota) (Lam $x (Lam $y (par0 (If_ $o (Ap $Z $x) $ffv (Ap $NEG (par0 (Ap $EQ (Comb $minus1 $x) $y)))))))))
       "以及"
       (MB (: (&= (EN $iota) (Lam $x (Lam $y (par0 (If_ $iota (Ap $Z $x) (Comb $minus1 $y) (Comb $minus1 $x)))))) "."))
       "这里" $EQ "是一个" $LDA "项, 它在上述等同下定义 (原始递归的) 相等谓词.")
    (P (&= $sigma (Ty $sigma_1 $..h $sigma_n $tau)) ", " $tau "基本且" (&> $n $0) ": 首先定义上下文"
       (: $OR (Hole)) "为:"
       (MB (: (&= (: $OR (Hole))
                  (Ap (_ $Y (Fn $iota $o))
                      (par0 (Lam (^ $alpha (Fn $iota $o))
                                 (Lam $x (par0 (If_ $o (Ap $Z $x) $ffv
                                                    (Ap $V (par0 (Ap (Hole) $x))
                                                        (par0 (Ap (^ $alpha (Fn $iota $o)) (Comb $minus1 $x)))))))))))
              "."))
       "这里" $V "是前面给出的定义并行或的项.")
    (P "若" (&: $F (Fn $iota $o)) "是一个开项, 那么若" (&cm (Comb $F $k_1) $..h (Comb $F $k_m))
       "全都在环境" $rho "中定义" $ffv ", 则" (Comb (: $OR (bra0 $F)) $k_m) "在" $rho "中定义" $ffv
       "; 若它们中有一个在" $rho "中定义" $ttv ", 则" (Comb (: $OR (bra0 $F)) $k_m) "在" $rho "中定义"
       $ttv " " (par0 (&>= $m $1)) ".")
    (P "此外, " (Comb (: $OR (bra0 $F)) $k_0) "定义" $ffv ".")
    (P "然后取"
       (MB (: (&= (Hs $sigma)
                  (Lam $x (Lam $alpha^sigma
                               (par0 (Ap (: $OR (bra0 (Lam $z (Ap $exists
                                                                 (par0 (Lam $y (Ap (Hs $sigma^) (par0 (Ap $SECOND $x $z))
                                                                                   (par0 (Ap $alpha^sigma (par0 (Ap (EN $sigma_1) (par0 (Ap $FIRST $x $z)) $y)))))))))))
                                         (par0 (Ap $SIZE $x)))))))
              ".")))
    (P "这里" (&= $sigma^ (Ty $sigma_2 $..h $sigma_n $tau)) ", 而" $FIRST ", " $SECOND "和" $SIZE "定义原始递归函数"
       $f ", " $g "和" $h ", 使得若" $m "是平凡的" (: $sigma "编码") ", 或者由" $m "与" (e_ $m $sigma)
       "相联系的集合" $F "为空, 则" (&= (app $h $m) $0) "; 否则" (app $h $m) "是" $F "的大小, 且"
       (&= $F (St (&rArr (e_ (appl $f $m $i) $sigma_1) (e_ (appl $g $m $i) $sigma^)) (&= $i (&cm $1 (app $h $m))))) ".")
    (P "由以下事实: " ((apart $sigma) (e_ $m $sigma) $d) "当且仅当对" $1 "与" (app $h $m) "之间的某个" $i ", "
       ((apart $sigma) (Step (e_ (appl $f $m $i) $sigma_1) (e_ (appl $g $m $i) $sigma^)) $d)
       ", 当且仅当对" $1 "与" (app $h $m) "之间的某个" $i ", 存在有限的" (&sqsupe $e (e_ (appl $f $m $i) $sigma_1))
       "使得" ((apart $sigma^) (e_ (appl $g $m $i) $sigma^) (app $d $e)) " ("
       (&in $d $D_sigma) "; " (&>= (app $h $m) $1) "), 可知这是" (Hs $sigma) "的一个正确的定义.")
    (P "接下来令"
       (MB (&= $K (Lam (Va $1 $sigma_1) $..c
                       (Lam (Va $n $sigma_n)
                            (Lam $y
                                 (Lam (Va (par0 (&+ $n $1)) $tau)
                                      (pare (Ap (_ $Y (Fn $iota $tau))
                                                (pare (Lam (Va (par0 (&+ $n $2)) (Fn $iota $tau))
                                                           (Lam $z
                                                                (pare (Tab "left"
                                                                           (list (Ap (_ (Kw "if") $tau) (Ap $Z $z) (Kw "then") (Va (par0 (&+ $n $1)) $tau)))
                                                                           (list (Ap (Kw "else") (pare (Tab "left"
                                                                                                  (list (Ap (PCond $tau)
                                                                                                            (par0 (: (par0 (Ap (Hs $sigma_1) (par0 (Ap $COMP $y $k_1 $z)) (Va $1 $sigma_1)))
                                                                                                                     $vee $..c $vee
                                                                                                                     (par0 (Ap (Hs $sigma_n) (par0 (Ap $COMP $y $k_n $z)) (Va $n $sigma_n)))))))
                                                                                                  (list (Ind 1 (par0 (Ap (Va (par0 (&+ $n $2)) (Fn $iota $tau)) (Comb $minus1 $z)))))
                                                                                                  (list (Ind 1 (par0 (Ap (EN $tau) $k_0 (par0 (Ap $COMP $y (k_ (&+ $n $1)) $z)))))))))))))))))
                                      (par0 (Ap $SIZE $y))))))))
       "{译注: 原文最后一个因子写作" (Comb $SIZE $z) ", 但" $z "在那里并未被绑定, 应为" (Comb $SIZE $y) ".}")
    (P (&: $COMP (_ $D (Ty $iota $iota $iota $iota))) "定义一个原始递归函数" $j ", 使得若"
       (&!= (app $h $m) $0) ", 那么由" $m "与" (e_ $m $sigma) "相联系的集合" $F "是"
       (MB (: (St (&rArr (e_ (appl $j $m $1 $l) $sigma_1) $..c (e_ (appl $j $m $n $l) $sigma_n) (e_ (appl $j $m (&+ $n $1) $l) $tau))
                  (&<= $1 $l (app $h $m)))
              ".")))
    (P "注意, 若对" (&cm (_ $D $sigma_1) $..h (_ $D $sigma_n)) "中的" (&cm $x_1 $..h $x_n) ", "
       (&= (Ap (e_ $m $sigma) $x_1 $..c $x_n) (&!= $d^ $bottom)) "且" (&!= $d^ (e_ (appl $j $m (&+ $n $1) $l) $tau))
       ", 那么对某个" $i ", " (&<= $1 $i $n) ", " ((apart $sigma_i) (e_ (appl $j $m $i $l) $sigma_i) $x_i)
       " (" (&> (app $h $m) $0) "且" (&<= $1 $l (app $h $m)) ").")
    (P $K "定义" (&: $k (_ $D (Ty $sigma_1 $..h $sigma_n $iota $tau $tau))) ", 并且: 若与" $m
       "相联系的集合" $F "是" $empty ", 则" (&= (Ap $k $x_1 $..c $x_n $m $d) $d) "; 若"
       (&= (Ap (e_ $m $sigma) $x_1 $..c $x_n) (&!= $d^ $bottom)) ", 则" (&= (Ap $k $x_1 $..c $x_n $m $d) $d^)
       "; 若对所有满足" (&<= $1 $l (app $h $m)) "的" $l ", 存在满足" (&<= $1 $i $n) "的" $i ", 使得"
       ((apart $sigma_i) (^ $x_i $sigma_i) (e_ (appl $j $m $i $l) $sigma_i)) ", 则"
       (&= (Ap $k $x_1 $..c $x_n $m $d) $d) " (" (&in $x_i (_ $D $sigma_i)) ", " (&in $d $D_tau)
       "). {译注: 原文第二种情形的条件误印为" (&= (Ap (e_ $m $sigma) $x_1 $..c $x_n) $d^ $bottom) ".}")
    (P "最后, 若" (&= (Ap (e_ $m $sigma) $x_1 $..c $x_n) $bottom) ", 并且每当对" $1 "与" $n "之间的所有" $i ", "
       ((apart $sigma_i) (e_ (appl $j $m $i $l) $sigma_i) $x_i) "都为假时, 都有"
       (&= (e_ (appl $j $m (&+ $n $1) $l) $tau) $d) ", 那么" (&= (Ap $k $x_1 $..c $x_n $m $d) $d)
       ", 否则" (&= (Ap $k $x_1 $..c $x_n $m $d) $bottom) ".")
    (P "现在我们可以取"
       (MB (: (&= (EN $sigma)
                  (Lam $x (Lam $y (Lam (Va $1 $sigma_1) $..c
                                       (Lam (Va $n $sigma_n)
                                            (Comb $K (Va $1 $sigma_1) $..c (Va $n $sigma_n) $x
                                                  (Comb $K (Va $1 $sigma_1) $..c (Va $n $sigma_n) $y (Om $tau))))))))
              "."))))
   (P "现在可以证明可定义性定理了. 假设" (&in $x $D_sigma) "是可计算的. 若" $sigma
      "是基本的, 它当然是可定义的; 若它是" $bottom ", 它由" (Om $sigma) "定义. 否则存在原始递归函数"
      (&cm $f_1 $..h $f_n $g) ", 使得"
      (MB (: (&= $x (: $Sqcup (St (&rArr (e_ (app $f_1 $m) $sigma_1) $..c (e_ (app $f_n $m) $sigma_n) (e_ (app $g $m) $tau))
                                  (&>= $m $0))))
             ","))
      "其中" (&= $sigma (Ty $sigma_1 $..h $sigma_n $tau)) ", " $tau "基本, 且对所有的" (&>= $m $0) ", "
      (&> (app $g $m) $0) ". 令" (&cm $F_1 $..h $F_n $G) "分别定义" (&cm $f_1 $..h $f_n $g) ".")
   (P "那么" $x "可由以下项定义:"
      (MB (Lam (Va $1 $sigma_1) $..c
               (Lam (Va $n $sigma_n)
                    (pare (Ap (pare (Ap (_ $Y (Fn $iota $tau))
                                        (pare (Lam (Va (par0 (&+ $n $1)) (Fn $iota $tau))
                                                   (Lam $x
                                                        (pare (Tab "left"
                                                                   (list (Ap (PCond $tau)
                                                                             (par0 (: (par0 (Ap (Hs $sigma_1) (par0 (Ap $F_1 $x)) (Va $1 $sigma_1)))
                                                                                      $vee $..c $vee
                                                                                      (par0 (Ap (Hs $sigma_n) (par0 (Ap $F_n $x)) (Va $n $sigma_n)))))))
                                                                   (list (Ind 1 (par0 (Ap (Va (par0 (&+ $n $1)) (Fn $iota $tau)) (Comb $plus1 $x)))))
                                                                   (list (Ind 1 (par0 (Ap (EN $tau) $k_0 (par0 (Ap $G $x)))))))))))))
                              $k_0))))))
   (P "值得注意的是, 这里只用到了层级3的递归算子. 还要注意, " $exists "只在定义层级" (: $>= $2)
      "的元素时才需要, 这证实了这样一个印象: 要定义层级1的函数, 只需要McCarthy递归方程组, 或许再加上一些并行机制.")
   (P "定义枚举函数" (&: (^ (cur0 $) $sigma) (_ $D (&-> $iota $sigma))) "并不困难, 使得若" $n
      "编码一个有lub " $f "的有限元r.e.集, 则" (&= (^ (cur0 $n) $sigma) $f) ". 事实上, 这由可定义性定理得出. "
      "存在可计算函数" (&: (_^ $a $tau $sigma) (_ $D (Ty $iota $iota $iota))) ", 使得"
      (&= (app (^ (cur0 $n) (Fn $sigma $tau)) (^ (cur0 $m) $sigma)) (^ (cur0 (App (_^ $a $tau $sigma) $n $m)) $tau))
      " (" (&in (&cm $m $n) $D_iota) ", " (: $!= $bottom) "), 于是人们得到Kleene第二递归定理的一个版本: 若"
      (&: $f (&-> $D_iota $D_sigma)) "是可计算的, 那么对某个" (&in $n $D_iota) ", "
      (&= (app $f $n) (^ (cur0 $n) $sigma)) ". 所有这些都取自 " (Cites 7) ". 我们抵制住进一步深入递归论的诱惑.")
   (P "可定义性定理是一个完全性结果. 如果通过添加其他常量来扩展" $LPAE ", 然后扩展" $APAE
      "以给它们可计算的值, 那么它们已经可以由" $LPAE "项定义. 所以不可能再有由" $exists "或"
      (PCond $sigma) "所例示的那种类型的新的并行机制, 并且在可相互定义的意义下, " $LPAE "被确定为"
      (cur0 $D_sigma) "的可计算函数的极大语言.")
   (P "在满意地确认了" $LPAE "的可定义性资质之后, 我们给它一个操作语义, 它由" $LPA
      "的归约关系的规则 (推广到所有的" $LPAE "项) 连同以下规则提供:"
      (MB (Rules
           (list (Lbl "I8")
                 (: (split2 (: (&rule (&->E* (Ap $F (Om $iota)) $ffv) (&->E (Ap $exists $F) $ffv)) ",")
                            (&rule (&->E* (Ap $F $k_m) $ttv) (&->E (Ap $exists $F) $ttv)))
                    (Side "(" (&>= $m $0) ")") ","))
           (list (Lbl "III1") (: (&->E* $M_o $M_o) ","))
           (list (Lbl "III2") (: (&rule (: (&->E $M_o (_prime $M $o)) $cm (&->E* (_prime $M $o) (_Prime $M $o)))
                                        (&->E* $M_o (_Prime $M $o)))
                                 "."))))
      "这里" (_ $-> $exists) "是" (->_ $LPAE) "的缩写. {译注: 原文 (I8) 中第二条规则的前提误印为"
      (&->E* (Ap $F $k_m) $t) ".}")
   (P "显然, 如此定义的" (_^ $-> $exists $*) "是" (_ $-> $exists) "对类型" $o "的项的传递自反闭包. 可以 (通过同时归纳) 证明"
      (_ $-> $exists) "在以下意义上是一致的: " (&->E (Ap $exists $F) $ffv) "和" (&->E (Ap $exists $F) $ttv)
      "不能同时成立; 并且若" (&->E $M_1 $M_i) " " (par0 (&= $i (&cm $2 $3))) ", 那么对某个项" $M_4 ", "
      (&->E* $M_i $M_4) " " (par0 (&= $i (&cm $2 $3))) ". 于是Church-Rosser定理对" (_^ $-> $exists $*)
      "成立, 我们可以定义求值函数" (_ $Eval $sPAE) ":"
      (MB (: (&= (Eval $sPAE $M) $c) (Side "当且仅当") $quad (: $M (^ $-> $*) $c) (Side "对任意程序" $M) ".")))
   (P "可计算性引理像以前一样成立, 只需加上" $exists "的可计算性的简单证明. 因此我们发现"
      (&= (Eval $sPAE $M) $c) "当且仅当" (&= (App (Den $AhPAE $M) $bottom) (Den $APAE $c))
      ", 因为另一半是常规的. " (Ref "thm-full-abstraction") "的证明显然可以推广, 我们有"
      ((sr $osqsube $sPAE) $M_sigma $N_sigma) "当且仅当" ((sr $sqsube $APAE) $M_sigma $N_sigma) ", 以及"
      ((sr $approx $sPAE) $M_sigma $N_sigma) "当且仅当" ((sr $equiv $sPAE) $M_sigma $N_sigma) ". 最后, "
      (Ref "thm-weak-initial") "和" (Ref "thm-isomorphism")
      "的类比成立, 证明是类似的, 当然可定义性定理也成立. 有了这一切, 我们终于得到了一个操作语义与指称语义和谐地配合在一起的例子.")
   (P "关于把这些结果推广到整数以外的其他domain的问题, 把它们移植到其他离散cpo, 即没有长度" (: $> $2)
      "的递增链的cpo, 似乎是可行的, 为了可计算性方面的考虑, 需要以某种方式考虑能行地给出的domain以及其上的基本函数. "
      "一个更有挑战性的问题是给出" (Q "具体数据类型") "的一个好的定义, 并取" $D
      "为任意一个具体数据类型. 具体数据类型中应当包括可数的离散domain, 以" $sqsube
      "为初始子序列序的所有有限和无限的整数序列构成的cpo, 或许还有 " (Cites 8)
      " 中描述的实区间cpo. 粗略地说, 具体数据类型应当是能行地给出的cpo, "
      "对于它存在一种好的记号, 使得元素的逼近的记号可以一点一点地打印出来.")
   (H2 "致谢")
   (P "这项工作是在R. M. Burstall博士的指导下, 借助一项S.R.C.资助完成的.")
   (H2 "参考文献")
   (Bib
    (list "M. Gordon, Evaluation and denotation of pure LISP programs: a worked example in semantics, "
          "Ph.D. Thesis, University of Edinburgh, Edinburgh (1973).")
    (list "W. A. Howard, Assignment of ordinals to terms for primitive recursive functionals of finite type, in: "
          "A. Kino, J. Myhill, R. E. Vesley, eds., " (I "Intuitionism and Proof Theory")
          " (North-Holland, Amsterdam, 1970).")
    (list "R. Milner, Models of LCF, Memo. AIM-186, Stanford Artificial Intelligence Laboratory, "
          "Stanford University, Stanford, CA (1973).")
    (list "R. Milne, The formal semantics of computer languages and their implementations, Ph.D. Thesis, "
          "University of Cambridge, Cambridge (1974).")
    (list "M. Newey, Axioms and theorems for integers, lists and finite sets in LCF, Memo AIM-184, "
          "Computer Science Department, Stanford University, Stanford, CA (1973).")
    (list "G. D. Plotkin, Call-by-name, call-by-value and the " $lambda "-calculus, "
          (I "Theoret. Comput. Sci") " 1 (1975).")
    (list "D. Scott, A theory of computable functions of higher type, unpublished seminar notes, "
          "University of Oxford, Oxford (1969).")
    (list "D. Scott, Lattice theory, data types and semantics, in: P. Rustin, ed., "
          (I "Formal Semantics of Programming Languages") " (Prentice-Hall, Englewood Cliff, NJ, 1970).")
    (list "A. S. Troelstra, ed., " (I "Metamathematical Investigation of Intuitionistic Arithmetic and Analysis")
          ", Lecture Notes in Math. 344 (Springer, Berlin, 1973).")
    (list "J. Vuillemin, Correct and optimal implementations of recursion in a simple programming language, "
          (I "Proc. Fifth ACM Symposium on Theory of Computing") " (1973) 224-239.")
    (list "C. P. Wadsworth, Semantics and pragmatics of the lambda-calculus, University of Oxford, Oxford (1971).")
    (list "C. P. Wadsworth, The relationships between lambda-expressions and their denotations in Scott's "
          "models for the lambda-calculus (to appear)."))
   ))
