#lang racket
(provide sgdt_p6)
(require SMathML "sgdt_defs.rkt")
;worlds and semantic types of the appendix
(define $Wc $W:script)
(define $Tc $T:script)
(define $That (Hat $Tc))
(define $Tcc (^ $Tc (Rm "c")))
(define $tofin (Msub $-> (Rm "fin")))
(define (&tofin A B) (: A $tofin B))
(define $TcXi (^ $Tc Ξ))
;keyword application with a thin space: ref τ, fold t, ...
(define split1 (&split 1))
(define (Alt . x*)
  (apply split1 (add-between x* $\|)))
(define (K k . x*) (apply split1 k x*))
(define $void:sf (Sf "void"))
(define $fix:sf (Sf "fix"))
;⟦τ⟧φ and ⟦τ⟧^c φ
(define (SP tau) (: (Sem tau) $phi))
(define (SC tau) (: (^ (Sem tau) (Rm "c")) $phi))
(define (SPw tau w) (app (SP tau) w))
(define (SCw tau w) (app (SC tau) w))
(define $refsf $ref:sf)
(define (Ref: tau) (K $refsf tau))
;E ∈ ν ⊸_w ξ
(define (Lolli a w b) (: a (Msub (Mo "&#x22B8;") w) b))
(define $hole (Mi "&minus;"))
(define $bang:pre (Mo "!" #:attr* '((form "prefix") (lspace "0") (rspace "0"))))
(define (Deref t) (: $bang:pre t))
(define (Assign a b) (&:= a b))
;a λ over a pair, λ(v1, s1). body
(define (LamP a b . body) (apply : $lambda (tu0 a b) $dot body))
(define (ExGe w w0 . body) (apply : $exist (&>= w w0) $dot body))
(define (AllGe w w0 . body) (apply : $forall (&>= w w0) $dot body))
;app(w(l))(w')
(define (AppW w l w1) (app (app $app (app w l)) w1))
(define (EvalC . x*) (apply appl $eval x*))
;eval( a, b, c ... continued on the next line
(define (EvalOpen . x*) (: $eval $af $lp0 (apply : (add-between x* $cm))))
(define $states:it (It "states"))
(define (States w) (app $states:it w))
(define (Comp nu) (app $comp nu))
(define (Upd s l v) (: s (bra0 (&\|-> l v))))
(define (Step* . x*) (apply appl $step x*))
(define $sinit (_ $s (Rm "init")))
;judgements Ξ | Γ ⊢ t : τ and Ξ | Γ ⊨ t : τ
(define (Jd G t tau) (&entailL (&\| Ξ G) (&: t tau)))
(define (Jd0 t tau) (Jd Γ t tau))
(define (Sm t tau) (&entailS (&\| Ξ Γ) (&: t tau)))
(define GammaX (lambda (x tau) (: Γ $cm (&: x tau))))
;inference rules: (Rule (list premise ...) conclusion side-condition ...)
(define (Rule prem* concl . side*)
  (apply : (Mfrac #:attr* '((displaystyle "true")) (apply split8 prem*) concl)
         (if (null? side*) '() (list $quad (par0 (apply : side*))))))
(define (Rules . row*)
  (apply Tab #:attr* '((columnspacing "3em") (rowspacing "1.2em")) "center center"
         row*))
(define (Sub tau a b) (: tau (bra0 (: a $/ b))))
(define $MuT (Mu $alpha $tau))
(define $tau_1:A (Sub $tau $MuT $alpha))
(define (Pair a b) (ang0 (: a $cm b)))
(define (Lam:x x . body) (apply : $lambda x $dot body))
(define (LamB x . body) (apply : (Bar $lambda) x $dot body))
(define (Set: . x*) (apply cur0 x*))
(define (SetB a . b*) (cur0 (: a $\| (apply : b*))))
(define sgdt_p6
  (list
   (H2. "结论与未来工作" #:id "sec-9")
   (P "我们已经表明, 带有良基的基的完备Heyting代数上的层topos, 特别是树topos " $Sc
      ", 为依赖类型论之上的高阶逻辑带有守卫递归类型和项的一个扩展提供了模型. 此外, "
      "我们通过在这个逻辑中构造编程语言" $Fmuref
      "的一个模型论证了, 这个逻辑为编程语言和程序逻辑的步索引模型的综合构造提供了恰当的设定.")
   (P "在本文中我们只专注于守卫递归. 作为未来工作, 进一步研究" $Sc
      "中守卫递归与非守卫递归之间的联系会是很有意思的. "
      "例如, 也许可以证明只有递归变量的负出现被守卫的递归类型的存在性.")
   (P "我们计划制作一个在" $Sc
      "的内部逻辑中进行形式化推理的工具. 我们已经进行了一些初步的实验: 向Coq中添加公理, "
      "并用它把 " (Cites "7")
      " 中涉及递归定义的类型上的递归定义的关系的一些证明形式化. "
      "这些实验表明, 为操纵递归类型方程中涉及的同构提供专门的支持将会很重要, 例如 "
      (Cites "18") " 中的强制转换和规范结构. 受本文会议版本的启发, Jaber等人 " (Cites "22")
      " 最近提出了另一种方法, 他们展示了如何在Coq中内化树topos的构造, 从而为守卫递归类型建模. "
      "未来的工作包括研究在实践中用那种方法来开发步索引模型并用它们工作有多容易或多困难.")
   (P "未来的工作还包括进一步研究守卫递归在步索引模型方面的应用. 特别地, "
      "我们计划为第一作者和第三作者最近为一个带有可数非确定性的语言所给出的步索引模型 "
      (Cites "33") " 给出一个综合的描述. 那个模型使用在第一个不可数序数" $omega_1
      "上的步索引, 因此会自然地存在于" $omega_1
      "上的层之中. 事实上, 这正是把对守卫递归的模型的研究从" $Sc "推广到一般的层范畴"
      (Sh $A) "的部分动机.")
   (P "研究守卫递归依赖类型论的直谓模型也可能是有意思的, 这将扩展Moerdijk和Palmgren "
      (Cites "28" "29") " 关于" (Q "直谓topos") "的工作.")
   (H3* "致谢" #:id "sec-9.1")
   (P "我们感谢Andy Pitts和Paul Blain Levy富有鼓舞性的讨论. "
      "这项工作部分得到了丹麦研究理事会 (Birkedal和Møgelberg) "
      "以及嘉士伯基金会 (Støvring) 的资助.")
   (H2 #:attr* (quote ((id "references"))) "参考文献")
   (Bib
    (list "1" "M. Abbott, T. Altenkirch, and N. Ghani. Representing nested inductive types using W-types. In "
         (I "Proc. of ICALP") ", pages 59&ndash;71. Springer LNCS 3142, 2004年.")
    (list "2" "A. Ahmed, D. Dreyer, and A. Rossberg. State-dependent representation independence. In "
         (I "Proc. of POPL") ", pages 340&ndash;353. ACM, 2009年.")
    (list "3" "A.W. Appel, P.-A. Melliès, C.D. Richards, and J. Vouillon. "
         "A very modal model of a modern, major, general type system. In "
         (I "Proc. of POPL") ", pages 109&ndash;122. ACM 2007年.")
    (list "4" "L. Birkedal, R. Møgelberg, J. Schwinghammer, and K. Støvring. "
         "First steps in synthetic guarded domain theory: Step-indexing in the topos of trees. In "
         (I "Proc. of LICS") ", pages 55&ndash;64. IEEE Computer Society, 2011年.")
    (list "5" "L. Birkedal, B. Reus, J. Schwinghammer, K. Støvring, J. Thamsborg, and H. Yang. "
         "Step-indexed Kripke models over recursive worlds. In "
         (I "Proc. of POPL") ", pages 119&ndash;132. ACM, 2011年.")
    (list "6" "L. Birkedal, J. Schwinghammer, and K. Støvring. "
         "A metric model of lambda calculus with guarded recursion. 报告于FICS, 2010年.")
    (list "7" "L. Birkedal, J. Schwinghammer, and K. Støvring. "
         "A step-indexed Kripke model of hidden state via recursive properties on recursively defined metric spaces. In "
         (I "Proc. of FOSSACS") ", pages 305&ndash;319. Springer LNCS 6604, 2011年.")
    (list "8" "L. Birkedal, K. Støvring, and J. Thamsborg. "
         "Realisability semantics of parametric polymorphism, general references and recursive types. "
         (I "Math. Struct. Comp. Sci.") ", 20(4):655&ndash;703, 2010年.")
    (list "9" "Lars Birkedal, Kristian Støvring, and Jacob Thamsborg. "
         "The category-theoretic solution of recursive metric-space quations. "
         (I "Theoretical Computer Science") ", 411(47):4102&ndash;4122, 2010年.")
    (list "10" "P. Di Gianantonio and M. Miculan. "
          "Unifying recursive and co-recursive definitions in sheaf categories. In "
          (I "Proc. of FOSSACS") ", pages 136&ndash;150. Springer LNCS 2987, 2004年.")
    (list "11" "D. Dreyer, A. Ahmed, and L. Birkedal. Logical step-indexed logical relations. In "
          (I "Proc. of LICS") ", pages 71&ndash;80. IEEE Computer Society, 2009年.")
    (list "12" "D. Dreyer, G. Neis, and L. Birkedal. "
          "The impact of higher-order state and control effects on local relational reasoning. In "
          (I "Proc. of ICFP") ", pages 143&ndash;156. ACM, 2010年.")
    (list "13" "D. Dreyer, G. Neis, A. Rossberg, and L. Birkedal. "
          "A relational modal logic for higher-order stateful ADTs. In "
          (I "Proc. of POPL") ", pages 185&ndash;198. ACM, 2010年.")
    (list "14" "P. Dybjer. Representing inductively defined sets by wellorderings in Martin-Löf's type theory. "
          (I "Theor. Comput. Sci.") ", 176(1-2):329&ndash;335, 1997年.")
    (list "15" "P.J. Freyd. Recursive types reduced to inductive types. In "
          (I "Proc. of LICS") ", pages 498&ndash;507. IEEE Computer Society Press, 1990年.")
    (list "16" "P.J. Freyd. Algebraically complete categories. In "
          (I "Proc. of the 1990 Como Category Theory Conference")
          ", pages 95&ndash;104. Springer Verlag LNM 1488, 1991年.")
    (list "17" "P.J. Freyd. Remarks on algebraically compact categories. In "
          (I "Applications of Categories in Computer Science")
          ", volume 177 of " (I "LMS Lecture Note Series") ", pages 95&ndash;106, 1991年.")
    (list "18" "F. Garillot, G. Gonthier, A. Mahboubi, and L. Rideau. Packaging mathematical structures. In "
          (I "Proc. of TPHOLs") ", pages 327&ndash;342. Springer LNCS 5674, 2009年.")
    (list "19" "M. Hofmann. On the interpretation of type theory in locally cartesian closed categories. In "
          (I "Proc. of CSL") ", pages 427&ndash;441. Springer LNCS 933, 1994年.")
    (list "20" "J.M.E. Hyland. First steps in synthetic domain theory. In "
          (I "Proc. of the 1990 Como Category Theory Conference")
          ", pages 131&ndash;156. Springer LNM 1488, 1991年.")
    (list "21" "J.M.E. Hyland, P.T. Johnstone, and A.M. Pitts. Tripos theory. "
          (I "Math. Proc. of the Cambridge Philosophical Society") ", 88:205&ndash;232, 1980年.")
    (list "22" "G. Jaber, N. Tabareau, and M. Sozeau. Extending type theory with forcing. In "
          (I "Proc. of LICS") ", 2012年.")
    (list "23" "B. Jacobs. " (I "Categorical Logic and Type Theory")
          ", volume 141 of " (I "Studies in Logic and the Foundations of Mathematics") ". Elsevier, 1999年.")
    (list "24" "G.M. Kelly. " (I "Basic Concepts of Enriched Categories")
          ". Number 4 in Lecture Notes in Mathematics. Cambridge University Press, 1982年. "
          "TAC重印版见"
          (Href "http://www.tac.mta.ca/tac/reprints/articles/10/tr10.pdf"
                "http://www.tac.mta.ca/tac/reprints/articles/10/tr10.pdf") ".")
    (list "25" "A. Kock. Strong functors and monoidal monads. "
          (I "Arch. Math.") ", 23:113&ndash;120, 1972年.")
    (list "26" "J. Lambek and P.J. Scott. " (I "Introduction to higher order categorical logic")
          ". Cambridge University Press, 1986年.")
    (list "27" "S. Mac Lane and I. Moerdijk. "
          (I "Sheaves in Geometry and Logic. A First Introduction to Topos Theory")
          ". Springer, 1992年.")
    (list "28" "I. Moerdijk and E. Palmgren. Wellfounded trees in categories. "
          (I "Annals of Pure and Appl. Logic") ", 104:189&ndash;218, 2000年.")
    (list "29" "I. Moerdijk and E. Palmgren. "
          "Type theories, toposes and constructive set theory: Predicative aspects of ast. "
          (I "Annals of Pure and Applied Logic") ", 114:155&ndash;201, 2002年.")
    (list "30" "H. Nakano. A modality for recursion. In "
          (I "Proc. of LICS") ", pages 255&ndash;266. IEEE Computer Society, 2000年.")
    (list "31" "A.M. Pitts. Relational properties of domains. "
          (I "Inf. Comput.") ", 127(2):66&ndash;90, 1996年.")
    (list "32" "F. Pottier. A typed store-passing translation for general references. In "
          (I "Proc. of POPL") ", pages 147&ndash;158. ACM, 2011年.")
    (list "33" "J. Schwinghammer and L. Birkedal. "
          "Step-indexed relational reasoning for countable nondeterminism. In "
          (I "Proc. of CSL") ", pages 512&ndash;524. Schloss Dagstuhl, 2011年.")
    (list "34" "J. Schwinghammer, H. Yang, L. Birkedal, F. Pottier, and B. Reus. "
          "A semantic foundation for hidden state. In "
          (I "Proc. of FOSSACS") ", pages 2&ndash;17. Springer LNCS 6014, 2010年.")
    (list "35" "M.B. Smyth and G.D. Plotkin. "
          "The category-theoretic solution of recursive domain equations. "
          (I "SIAM Journal on Computing") ", 11(4):761&ndash;783, 1982年."))
   (H2 #:attr* (quote ((id "appendix-a"))) "附录A. 步索引应用的更多细节")
   (P "这里给出关于" (Ref "sec-3") "中的应用的更多细节. 本附录中的所有内容都应在"
      $Sc "的逻辑之中来理解.")
   (H3 #:attr* (quote ((id "sec-A.1"))) "A.1. 语言")
   (P "应用中所考虑的完整语言如" (Ref "fig-1") "所示.")
   ((Figure* #:id "fig-1")
    (MB (Tab #:attr* '((columnspacing "0.8em")) "left center left left"
             (list (Txt "类型:") $tau $::=
                   (Alt $1 (&c* $tau_1 $tau_2) $0 (&+ $tau_1 $tau_2) $MuT
                        (Forall $alpha $tau) $alpha (&-> $tau_1 $tau_2) (Ref: $tau)))
             (list (Txt "项:") $t $::=
                   (Alt $x $l (tu0) (Pair $t_1 $t_2) (K $fst:sf $t) (K $snd:sf $t)
                        (K $void:sf $t) (K $inl:sf $t) (K $inr:sf $t)))
             (list "" "" ""
                   (: $\| $quad (Alt (K $case:sf $t_0 (: $x_1 $dot $t_1) (: $x_2 $dot $t_2))
                                     (K $fold:sf $t) (K $unfold:sf $t))))
             (list "" "" ""
                   (: $\| $quad (Alt (: Λ $alpha $dot $t) (K $t (bra0 $tau))
                                     (Lam:x $x $t) (K $t_1 $t_2)
                                     (K $fix:sf (: $f $dot (Lam:x $x $t)))
                                     (Ref: $t) (Deref $t) (Assign $t_1 $t_2))))))
    (P "类型规则:")
    (MB (Rules
         (list (Rule '() (Jd0 $x $tau) (&entailL Ξ Γ) $cm (&= (app Γ $x) $tau))
               (Rule '() (Jd0 (tu0) $1) (&entailL Ξ Γ)))
         (list (Rule (list (Jd0 $t_1 $tau_1) (Jd0 $t_2 $tau_2))
                     (Jd0 (Pair $t_1 $t_2) (&c* $tau_1 $tau_2)))
               (Rule (list (Jd0 $t $0)) (Jd0 (K $void:sf $t) $tau) (&entailL Ξ $tau)))
         (list (Rule (list (Jd0 $t (&c* $tau_1 $tau_2))) (Jd0 (K $fst:sf $t) $tau_1))
               (Rule (list (Jd0 $t (&c* $tau_1 $tau_2))) (Jd0 (K $snd:sf $t) $tau_2)))
         (list (Rule (list (Jd0 $t $tau_1)) (Jd0 (K $inl:sf $t) (&+ $tau_1 $tau_2))
                     (&entailL Ξ $tau_2))
               (Rule (list (Jd0 $t $tau_2)) (Jd0 (K $inr:sf $t) (&+ $tau_1 $tau_2))
                     (&entailL Ξ $tau_1)))))
    (MB #:attr* '((style "margin: 1.2em 0"))
        (Rule (list (Jd0 $t_0 (&+ $tau_1 $tau_2))
                    (: (Jd (GammaX $x_i $tau_i) $t_i $tau) $quad
                       (par0 (&= $i (: $1 $cm $2)))))
              (Jd0 (K $case:sf $t_0 (: $x_1 $dot $t_1) (: $x_2 $dot $t_2)) $tau)))
    (MB (Rules
         (list (Rule (list (Jd0 $t $tau_1:A)) (Jd0 (K $fold:sf $t) $MuT))
               (Rule (list (Jd0 $t $MuT)) (Jd0 (K $unfold:sf $t) $tau_1:A)))
         (list (Rule (list (&entailL (&\| (: Ξ $cm $alpha) Γ) (&: $t $tau)))
                     (Jd0 (: Λ $alpha $dot $t) (Forall $alpha $tau))
                     (&entailL Ξ Γ))
               (Rule (list (Jd0 $t (Forall $alpha $tau_0)))
                     (Jd0 (K $t (bra0 $tau_1)) (Sub $tau_0 $tau_1 $alpha))
                     (&entailL Ξ $tau_1)))
         (list (Rule (list (Jd (GammaX $x $tau_0) $t $tau_1))
                     (Jd0 (Lam:x $x $t) (&-> $tau_0 $tau_1)))
               (Rule (list (Jd0 $t_1 (&-> $tau $tau^)) (Jd0 $t_2 $tau))
                     (Jd0 (K $t_1 $t_2) $tau^)))
         (list (Rule (list (Jd (: Γ $cm (&: $f (&-> $tau_0 $tau_1)) $cm (&: $x $tau_0)) $t $tau_1))
                     (Jd0 (K $fix:sf (: $f $dot (Lam:x $x $t))) (&-> $tau_0 $tau_1)))
               (Rule (list (Jd0 $t $tau)) (Jd0 (Ref: $t) (Ref: $tau))))
         (list (Rule (list (Jd0 $t (Ref: $tau))) (Jd0 (Deref $t) $tau))
               (Rule (list (Jd0 $t_1 (Ref: $tau)) (Jd0 $t_2 $tau))
                     (Jd0 (Assign $t_1 $t_2) $1)))))
    (Center "编程语言"))
   (P "{译注: 原文图1中" $lambda "抽象写作" (Q $lambda "x : t.")
      " (项的文法和类型规则中都是如此), 应为笔误; 这里写作"
      (Lam:x $x $t) ". 正文" (Ref "sec-3") "和A.2中写作" (LamB $x $t) ".}")
   (H3 #:attr* (quote ((id "sec-A.2"))) "A.2. 类型的解释")
   (P "回忆一下我们有"
      (MB (Eqs (list $Wc $= (&tofin $NN0 $That))
               (list $Tc $= (&monarr $Wc (Pow $Value)))
               (list $Tcc $= (&-> $Wc (Pow $Term)))))
      "以及"
      (MB (split16 (&: $app (&-> $That $Tc)) (&: $lam (&-> $Tc $That))) ",")
      "其中" (&= (&compose $app $lam) (&: $later:id (&-> $Tc $Tc))) ".")
   (P "令" $TVar "为类型变量的集合, 对于" (&in $tau $OType) ", 令"
      (&= (app $TEnv $tau)
          (SetB (&in $phi (&tofin $TVar $Tc)) (&sube (app $FV $tau) (app $dom $phi))))
      ". 编程语言类型的解释是用归纳法定义的一个函数"
      (MB (&: (Sem $d*) (: (__ (Mo "&prod;") (&in $tau $OType)) (&-> (app $TEnv $tau) $Tc))) "."))
   (let ((lw (lambda body (apply : $lambda $w $dot body))))
     (MB (Eqs
          (list (SP $alpha) $= (app $phi $alpha))
          (list (SP $1) $= (lw (Set: (tu0))))
          (list (SP $0) $= (lw $empty))
          (list (SP (&c* $tau_1 $tau_2)) $=
                (lw (SetB (tu0 $v_1 $v_2)
                          (&conj (&in $v_1 (SPw $tau_1 $w)) (&in $v_2 (SPw $tau_2 $w))))))
          (list (SP (&+ $tau_1 $tau_2)) $=
                (lw (&cup (SetB (K $inl:sf $v_1) (&in $v_1 (SPw $tau_1 $w)))
                          (SetB (K $inr:sf $v_2) (&in $v_2 (SPw $tau_2 $w))))))
          (list (SP (Ref: $tau)) $=
                (lw (SetB $l (&conj (&in $l (app $dom $w))
                                    (AllGe $w_1 $w
                                           (&= (AppW $w $l $w_1)
                                               (app (Lt (@ (SP $tau))) $w_1)))))))
          (list (SP (Forall $alpha $tau)) $=
                (lw (SetB (: Λ $alpha $dot $t)
                          (: $forall (&in $nu $Tc) $dot
                             (AllGe $w_1 $w
                                    (&in $t (app (Comp (: (Sem $tau) $phi (bra0 (&\|-> $alpha $nu)))) $w_1)))))))
          (list (SP $MuT) $=
                (app (It "fix")
                     (: $lambda $nu $dot
                        (lw (SetB (K $fold:sf $v)
                                  (Lt (@ (&in $v (app (: (Sem $tau) $phi (bra0 (&\|-> $alpha $nu))) $w)))))))))
          (list (SP (&-> $tau_1 $tau_2)) $=
                (lw (SetB (LamB $x $t)
                          (: (AllGe $w_1 $w)
                             (: $forall (&in $v (SPw $tau_1 $w_1)) $dot
                                (&in (Sub $t $v $x) (app (Comp (SP $tau_2)) $w_1))))))))))
   (P "这里运算" (&: $comp (&-> $Tc $Tcc)) "和" (&: $states:it (&-> $Wc (Pow $Store)))
      "由下式给出"
      (MB (Eqs
           (list (app (Comp $nu) $w) $=
                 (Lines
                  (: $lc0 $t $\| $forall (&in $s (States $w)) $dot
                     (EvalOpen $t $s (: (LamP $v_1 $s_1) (ExGe $w_1 $w))))
                  (Ind 6 (&conj (&in $v_1 (app $nu $w_1)) (&in $s_1 (States $w_1)))
                       $rp0 $rc0)))
           (list (States $w) $=
                 (Lines
                  (: $lc0 $s $\| (&conj (&= (app $dom $s) (app $dom $w)) ""))
                  (Ind 2 (: $forall (&in $l (app $dom $w)) $dot
                            (&in (app $s $l) (AppW $w $l $w)))
                       $rc0 "."))))))
   (H3 #:attr* (quote ((id "sec-A.3"))) "A.3. 可靠性与基本定理")
   (P "给定" Ξ "和" Γ ", 使得" Γ "在" Ξ "中是良构的, 并给定" (&in $phi $TcXi) ", 定义"
      (MB (&= (app (: (Sem Γ) $phi) $w)
              (SetB (&: $rho (^ $Value (app $dom Γ)))
                    (: $forall (&in (tu0 $x $tau) Γ) $dot
                       (&in (app $rho $x) (SPw $tau $w)))))
          ".")
      "把" (Comp (SP $tau)) "简记为" (SC $tau) ".")
   (P "现在我们定义语义有效性. 记号"
      (MB (Sm $t $tau))
      "的意思是: 对于所有的" (&in $w $Wc) ", 所有的" (&in $phi $TcXi) ", 以及所有的"
      (&in $rho (app (: (Sem Γ) $phi) $w)) ", 我们有" (&in (app $rho $t) (SCw $tau $w))
      ". (这里" (app $rho $t) "是" $rho "通过代换作用于" $t "的结果.) "
      "{译注: 原文此处写作" (&in $w $W) ", 应为" (&in $w $Wc) ".}")
   (P "为了证明基本定理, 我们必须证明所有类型规则的语义对应物. 首先我们需要" $comp
      "算子的一些" (Q "单子式") "的性质. 对于" (&in $nu $Tc) ", " (&in $xi $Tcc) "和"
      (&in $w $Wc) ", 令" (Lolli $nu $w $xi)
      "为满足下述性质的封闭求值上下文" $E "的集合: 对于所有的" (&>= $w_1 $w) "和"
      (&in $v (app $nu $w_1)) ", 我们有" (&in (: $E (bra0 $v)) (app $xi $w_1)) ".")
   (Div #:attr* '((id "e-A.1"))
        ((lemma #:n "A.1")
         (Ol (Li "如果" (&in $v (app $nu $w)) ", 那么" (&in $v (app (Comp $nu) $w)) ".")
             (Li "如果" (&in $t (app (Comp $nu_1) $w)) "且"
                 (&in $E (Lolli $nu_1 $w (Comp $nu_2))) ", 那么"
                 (&in (: $E (bra0 $t)) (app (Comp $nu_2) $w)) "."))))
   ((proof)
    "第一部分直接从" $comp "和" $eval "的定义得出. 至于第二部分, 设给定"
    (&in $t (app (Comp $nu_1) $w)) "和" (&in $E (Lolli $nu_1 $w (Comp $nu_2)))
    "; 我们必须证明" (&in (: $E (bra0 $t)) (app (Comp $nu_2) $w)) ". 我们展开" $comp
    "的定义. 设给定" (&in $s (States $w)) "; 我们必须证明" (EvalC (: $E (bra0 $t)) $s $Q)
    ", 其中"
    (MB (&= (appl $Q $v_2 $s_2)
            (ExGe $w_2 $w (&conj (&in $v_2 (app $nu_2 $w_2)) (&in $s_2 (States $w_2)))))
        ".")
    "根据" (Ref "e-3.2") ", 只需证明"
    (MBN "A.1" (EvalC $t $s (: (LamP $v_1 $s_1) (EvalC (: $E (bra0 $v_1)) $s_1 $Q))) ".")
    "由于" (&in $t (app (Comp $nu_1) $w)) "且" (&in $s (States $w)) ", 我们知道"
    (MB (Lines (EvalOpen $t $s (: (LamP $v_1 $s_1) (ExGe $w_1 $w)))
               (Ind 6 (: (&conj (&in $v_1 (app $nu_1 $w_1)) (&in $s_1 (States $w_1))) $rp0 "."))))
    "因此我们可以用" (Ref "e-3.1") "来证明 (A.1): 只需证明"
    (ExGe $w_1 $w (&conj (&in $v_1 (app $nu_1 $w_1)) (&in $s_1 (States $w_1))))
    "蕴涵" (EvalC (: $E (bra0 $v_1)) $s_1 $Q) ". 所以设给定" (&>= $w_1 $w) ", 并假设"
    (&in $v_1 (app $nu_1 $w_1)) "且" (&in $s_1 (States $w_1)) ". 那么, 由于"
    (&in $E (Lolli $nu_1 $w (Comp $nu_2))) ", 我们有"
    (&in (: $E (bra0 $v_1)) (app (Comp $nu_2) $w_1)) ", 因此"
    (MB (Lines (EvalOpen (: $E (bra0 $v_1)) $s_1 (: (LamP $v_2 $s_2) (ExGe $w_2 $w_1)))
               (Ind 6 (: (&conj (&in $v_2 (app $nu_2 $w_2)) (&in $s_2 (States $w_2))) $rp0 "."))))
    "由于" (&>= $w_1 $w) ", 再用一次" (Ref "e-3.1") "就得到" (EvalC (: $E (bra0 $v_1)) $s_1 $Q)
    ", 这正是我们要证明的.")
   (P (B (Ref "e-3.4") " (基本定理) 的证明.") " 我们给出四个关键情形.")
   (H3 #:attr* (quote ((id "sec-A.4"))) "A.4. " (Q "分配") "情形")
   (P (B "如果" (Sm $t $tau) ", 那么" (Sm (Ref: $t) (Ref: $tau)) "."))
   (P "设给定" (&in $w $Wc) ", " (&in $phi $TcXi) "以及" (&in $rho (: (Sem Γ) $phi))
      "; 我们必须证明" (&in (app $rho (Ref: $t)) (SCw (Ref: $tau) $w)) ". 由于" (Sm $t $tau)
      "成立, 我们知道" (&in (app $rho $t) (SCw $tau $w)) ". 因此, 根据"
      (Href "#e-A.1" "引理A.1") ", 只需证明" (&in (K $refsf $hole) (Lolli (SP $tau) $w (SC (Ref: $tau))))
      ". 为此, 设给定" (&>= $w_1 $w) "和" (&in $v (SPw $tau $w_1)) ". 我们必须证明"
      (&in (Ref: $v) (SCw (Ref: $tau) $w_1)) ".")
   (P "设给定" (&in $s (States $w_1)) ". 根据" $comp "的定义, 我们必须证明"
      (MB (EvalC (Ref: $v) $s
                 (: (LamP $v_1 $s_1)
                    (ExGe $w_2 $w_1 (&conj (&in $v_1 (SPw (Ref: $tau) $w_2)) (&in $s_1 (States $w_2))))))
          ".")
      "令" $l "为不在" $s "中的最小位置. 那么我们有"
      (Step* (tu0 (Ref: $v) $s) (tu0 $l $s_1)) ", 其中" (&= $s_1 (Upd $s $l $v))
      ". 因此, 根据" $eval "的定义和" (Ref "e-2.7")
      " {译注: 原文此处及本附录下文都写作" (Q "Proposition 2.7") ", 应为定理2.7.}, 只需证明"
      (MB (ExGe $w_2 $w_1 (&conj (&in $l (SPw (Ref: $tau) $w_2)) (&in $s_1 (States $w_2)))) ".")
      "(事实上, 我们只需要证明把" $later:id "作用于这个公式所得的结果, 根据"
      (Ref "e-2.7") "(1), 它更弱.) 为此, 我们选取" (&= $w_2 (Upd $w_1 $l (app $lam (SP $tau))))
      ". 剩下要证明"
      (MB (Tab #:attr* '((width "100%")) "center right"
               (list (&in $l (SPw (Ref: $tau) $w_2)) "(A.2)")
               (list (: (&in $s_1 (States $w_2)) ".") "(A.3)"))))
   (P "至于 (A.2), 我们展开" (Sem (Ref: $tau)) "的定义. 显然, 如所要求的那样, 我们有"
      (&in $l (app $dom $w_2)) ". 现在设给定" (&>= $w_3 $w_2) "; " (Ref "e-3.3") "给出"
      (MB (Eqs (list (AppW $w_2 $l $w_3) $= (app (app $app (app $lam (SP $tau))) $w_3))
               (list "" $= (app (Lt (@ (SP $tau))) $w_3))))
      "如所要求.")
   (P "至于 (A.3), 首先, 由于" (&in $s (States $w_1)) ", 我们有"
      (&= (app $dom $s_1) (app $dom $w_2)) ". 其次, 我们必须证明对于所有的"
      (&in $l^ (app $dom $s_1)) ", " (&in (app $s_1 $l^) (AppW $w_2 $l^ $w_2)) ". 对于"
      (&= $l^ $l) ", 如上所述我们有" (&= (AppW $w_2 $l $w_2) (app (Lt (@ (SP $tau))) $w_2))
      ". 但" (&= (app $s_1 $l) $v) ", 并且我们知道" (&in $v (SPw $tau $w_1)) ", 其中"
      (MB (&sube (SPw $tau $w_1) (SPw $tau $w_2) (app (Lt (@ (SP $tau))) $w_2)))
      "这是由单调性和" (Ref "e-2.7") "(1) 得出的. 我们得出结论"
      (&in (app $s_1 $l) (AppW $w_2 $l $w_2)) ".")
   (P "对于" (&!= $l^ $l) ", 我们有" (&= (app $s_1 $l^) (app $s $l^)) ". 由于"
      (&in $s (States $w_1)) ", 我们知道" (&in (app $s $l^) (AppW $w_1 $l^ $w_1)) ". 但是"
      (MB (Eqs (list (AppW $w_1 $l^ $w_1) $= (AppW $w_2 $l^ $w_1))
               (list "" $sube (AppW $w_2 $l^ $w_2))))
      "这是由单调性得出的. 因此" (&in (app $s_1 $l^) (AppW $w_2 $l^ $w_2))
      ", 这就完成了 (A.3) 的证明.")
   (H3 #:attr* (quote ((id "sec-A.5"))) "A.5. " (Q "查找") "情形")
   (P (B "如果" (Sm $t (Ref: $tau)) ", 那么" (Sm (Deref $t) $tau) "."))
   (P "设给定" (&in $w $Wc) ", " (&in $phi $TcXi) "以及" (&in $rho (: (Sem Γ) $phi))
      "; 我们必须证明" (&in (app $rho (Deref $t)) (SCw $tau $w)) ". 由于" (Sm $t (Ref: $tau))
      "成立, 我们知道" (&in (app $rho $t) (SCw (Ref: $tau) $w)) ". 因此, 根据"
      (Href "#e-A.1" "引理A.1") ", 只需证明"
      (&in (Deref $hole) (Lolli (SP (Ref: $tau)) $w (SC $tau)))
      ". {译注: 原文此处写作"
      (&in (Deref $hole) (Lolli (SP $tau) $w (SC (Ref: $tau))))
      ", 两个类型写反了, 应为笔误; 按引理A.1及下文的论证应如上.} "
      "这基本上就是正文中的证明概要所做的, 但为了完整起见, 我们在这里重复这个论证.")
   (P "设给定" (&>= $w_1 $w) "和" (&in $v (SPw (Ref: $tau) $w_1)) ". 我们必须证明"
      (&in (Deref $v) (app (Comp (SP $tau)) $w_1)) ". 我们展开" $comp "的定义. 设给定"
      (&in $s (States $w_1)) "; 我们必须证明"
      (MBN "A.4" (: (EvalC (Deref $v) $s
                           (: (LamP $v_2 $s_2)
                              (ExGe $w_2 $w_1 (&conj (&in $v_2 (SPw $tau $w_2)) (&in $s_2 (States $w_2))))))
                    ".")))
   (P "根据假设" (&in $v (SPw (Ref: $tau) $w_1)) ", 我们知道对于某个位置" $l "有" (&= $v $l)
      ", 使得" (&in $l (app $dom $w_1)) ", 并且对于所有的" (&>= $w_2 $w_1) "有"
      (&= (AppW $w_1 $l $w_2) (app (Lt (@ (SP $tau))) $w_2)) ". 由于" (&in $s (States $w_1))
      ", 我们知道" (&in $l (&= (app $dom $s) (app $dom $w_1))) "且"
      (&in (app $s $l) (AppW $w_1 $l $w_1)) ". 因此我们有"
      (Step* (tu0 (Deref $v) $s) (tu0 (app $s $l) $s))
      ". 于是, 通过在 (A.4) 中展开" $eval "的定义并使用" (Ref "e-2.7") "中的规则, 剩下要证明"
      (MB (ExGe $w_2 $w_1 (&conj (Lt (@ (&in (app $s $l) (SPw $tau $w_2))))
                                 (Lt (@ (&in $s (States $w_2))))))
          ".")
      "为此, 选取" (&= $w_2 $w_1) ". 首先, " (&in $s (States $w_1)) ", 因此"
      (Lt (@ (&in $s (States $w_1)))) ". 其次,"
      (MB (&in (app $s $l) (&= (AppW $w_1 $l $w_1) (app (Lt (@ (SP $tau))) $w_1))) ",")
      "这恰好意味着" (Lt (@ (&in (app $s $l) (SPw $tau $w_1)))) ".")
   (H3 #:attr* (quote ((id "sec-A.6"))) "A.6. " (Q "赋值") "情形")
   (P (B "如果" (Sm $t_1 (Ref: $tau)) "且" (Sm $t_2 $tau) ", 那么" (Sm (Assign $t_1 $t_2) $1) "."))
   (P "这里我们必须使用" (Href "#e-A.1" "引理A.1") "两次. 设给定" (&in $w $Wc) ", "
      (&in $phi $TcXi) "以及" (&in $rho (: (Sem Γ) $phi)) "; 我们必须证明"
      (MB (&in (app $rho (Assign $t_1 $t_2)) (SCw $1 $w)) ".")
      "由于" (Sm $t_1 (Ref: $tau)) "成立, 我们知道" (&in (app $rho $t_1) (SCw (Ref: $tau) $w))
      ". 因此, 根据" (Href "#e-A.1" "引理A.1") ", 只需证明"
      (MB (&in (@ (Assign $hole (app $rho $t_2))) (Lolli (SP (Ref: $tau)) $w (SC $1))) ".")
      "所以设给定" (&>= $w_1 $w) "和" (&in $v_1 (SPw (Ref: $tau) $w_1)) "; 我们必须证明"
      (&in (@ (Assign $v_1 (app $rho $t_2))) (SCw $1 $w_1)) ". 根据假设我们有"
      (&in (app $rho $t_2) (SCw $tau $w_1)) ", 所以再根据" (Href "#e-A.1" "引理A.1")
      ", 只需证明"
      (MB (&in (@ (Assign $v_1 $hole)) (Lolli (SP $tau) $w_1 (SC $1))) ".")
      "因此, 设给定" (&>= $w_2 $w_1) "和" (&in $v_2 (SPw $tau $w_2)) ". 最后的证明义务是证明"
      (MB (&in (@ (Assign $v_1 $v_2)) (SCw $1 $w_2)) "."))
   (P "我们展开" $comp "的定义. 假设给定" (&in $s (States $w_2)) "; 我们必须证明"
      (MB (EvalC (@ (Assign $v_1 $v_2)) $s
                 (: (LamP $v_3 $s_3)
                    (ExGe $w_3 $w_2 (&conj (&in $v_3 (SPw $1 $w_3)) (&in $s_3 (States $w_3))))))
          "."))
   (P "根据单调性我们有" (&in $v_1 (SPw (Ref: $tau) $w_2)) ", 因此对于某个"
      (&in $l (app $dom $w_2)) "有" (&= $v_1 $l) ", 使得"
      (MBN "A.5" (: (&= (AppW $w_2 $l $w_3) (app (Lt (@ (SP $tau))) $w_3))
                    (Side "对于所有的") (&>= $w_3 $w_2) "."))
      "此外, 由于" (&in $s (States $w_2)) ", 我们知道" (&= (app $dom $s) (app $dom $w_2))
      ", 因而" (&in $l (app $dom $s)) ". 因此"
      (Step* (tu0 (Assign $v_1 $v_2) $s) (tu0 (tu0) (Upd $s $l $v_2)))
      "成立. 根据" $eval "的定义和" (Ref "e-2.7") ", 于是只需证明"
      (MB (ExGe $w_3 $w_2 (&conj (&in (tu0) (SPw $1 $w_3)) (&in (Upd $s $l $v_2) (States $w_3)))) "."))
   (P "我们选取" (&= $w_3 $w_2) ". 现在" (&in (tu0) (SPw $1 $w_2)) "平凡地成立, 剩下要证明"
      (&in (Upd $s $l $v_2) (States $w_2)) ". 对于" (&!= $l^ $l) ", 我们有"
      (MB (&in (&= (app (@ (Upd $s $l $v_2)) $l^) (app $s $l^)) (AppW $w_2 $l^ $w_2)))
      "因为" (&in $s (States $w_2)) ". 此外,"
      (MB (&in (&= (app (@ (Upd $s $l $v_2)) $l) $v_2) (SPw $tau $w_2)) ",")
      "因此根据" (Ref "e-2.7") "(1) 有" (Lt (@ (&in $v_2 (SPw $tau $w_2))))
      ". 但这恰好意味着" (&in $v_2 (app (Lt (@ (SP $tau))) $w_2)) ". 我们从 (A.5) 得出结论: "
      "如所要求的那样, " (&in $v_2 (AppW $w_2 $l $w_2)) ".")
   (H3 #:attr* (quote ((id "sec-A.7"))) "A.7. " (Q "展开") "情形")
   (P (B "如果" (Sm $t $MuT) ", 那么" (Sm (K $unfold:sf $t) (Sub $tau (@ $MuT) $alpha)) ".")
      " {译注: 原文此处写作" (Sub $tau (@ $MuT) $a) ", 下一段也是如此, " $a "应为" $alpha
      "的笔误.}")
   (P "把" (Sub $tau (@ $MuT) $alpha) "简记为" $tau_1 ". 设给定" (&in $w $Wc) ", "
      (&in $phi $TcXi) "以及" (&in $rho (: (Sem Γ) $phi)) "; 我们必须证明"
      (&in (app $rho (K $unfold:sf $t)) (SCw $tau_1 $w)) ". 由于" (Sm $t $MuT)
      "成立, 我们知道" (&in (app $rho $t) (SCw $MuT $w)) ". 因此, 根据"
      (Href "#e-A.1" "引理A.1") ", 只需证明"
      (&in (K $unfold:sf $hole) (Lolli (SP $MuT) $w (SC $tau_1))) ". 为此, 设给定"
      (&>= $w_1 $w) "和" (&in $v (SPw $MuT $w_1)) ". 我们必须证明"
      (&in (K $unfold:sf $v) (SCw $tau_1 $w_1)) ".")
   (P "设给定" (&in $s (States $w_1)) ". 根据" $comp "的定义, 我们必须证明"
      (MBN "A.6" (: (EvalC (K $unfold:sf $v) $s
                           (: (LamP $v_1 $s_1)
                              (ExGe $w_2 $w_1 (&conj (&in $v_1 (SPw $tau_1 $w_2)) (&in $s_1 (States $w_2))))))
                    ".")))
   (P "根据" (Sem $MuT) "的定义, 我们知道对于某个" $v_0 "有" (&= $v (K $fold:sf $v_0))
      ", 使得" (Lt (@ (&in $v_0 (app (: (Sem $tau) $phi (bra0 (&\|-> $alpha (SP $MuT)))) $w_1))))
      "成立. 根据" (Ref "e-2.7") "和一个代换引理 (通过对类型的简单归纳来证明), 这意味着"
      (Lt (@ (&in $v_0 (SPw $tau_1 $w_1)))) "成立.")
   (P "由于" (&= $v (K $fold:sf $v_0)) ", 我们有"
      (Step* (tu0 (K $unfold:sf $v) $s) (tu0 $v_0 $s))
      ". 因此, 通过在 (A.6) 中展开" $eval "的定义并使用" (Ref "e-2.7") ", 只需证明"
      (MB (ExGe $w_2 $w_1 (&conj (Lt (@ (&in $v_0 (SPw $tau_1 $w_2)))) (Lt (@ (&in $s (States $w_2))))))
          ".")
      "我们选取" (&= $w_2 $w_1) ". 我们已经证明了" (Lt (@ (&in $v_0 (SPw $tau_1 $w_1))))
      "成立, 而" (Ref "e-2.7") "(1) 给出" (&in $s (States $w_1)) "蕴涵"
      (Lt (@ (&in $s (States $w_1)))) ", 如所要求.")
   Q.E.D.
   (P "作为基本定理的一个直接推论, 我们得到由谓词" $eval "所给出的" (Q "时间性")
      "语义的一个类型安全性结果. 它是借助一个平凡的后置条件来表述的.")
   ((corollary #:n "A.2")
    (B "[类型安全性]") " 假设" (: $vdash (&: $t $tau)) "成立. 那么" (EvalC $t $sinit $Top)
    "成立, 其中" $sinit "是空存储.")
   ((proof)
    "直接从基本定理 (使用空世界" (&in $empty $Wc) ") 和" (Ref "e-3.1") "得出.")
   ))
