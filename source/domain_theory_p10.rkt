#lang racket
(provide domain_theory_p10)
(require SMathML "domain_theory_defs.rkt")
;local notation for §7.3
(define $Om (Rm "&Omega;"))
(define $Kc (Sf "K"))
(define (Kc D) (app $Kc D))
(define (KO D) (app (: $Kc $Om) D))
(define $Cp (Sf "C"))
(define (Cp a) (app $Cp a))
(define $spec (Sf "spec"))
(define (Spec A) (app $spec A))
(define $mub (Sf "mub"))
(define $idf (Sf "id"))
(define $cdot (Mi "&middot;"))
(define (Den x) (&db0 x))
(define $den (Den $cdot))
(define (Den0 x) (^ (Den x) $0))
(define (Den0_ x s) (_^ (Den x) s $0))
(define (Den_ x s) (_ (Den x) s))
(define $lsim (Mo "&lesssim;"))
(define $gsim (Mo "&gtrsim;"))
(define $apx (Mo "&approx;"))
(define $subpl (Mo "&#8884;"))
(define $searr (Mo "&searr;"))
(define $subfin (Msub $sube (Mi "fin" #:attr* '((mathvariant "normal") (mathsize "70%")))))
(define $cong:dual (Msub $cong (Mi "dual" #:attr* '((mathvariant "normal") (mathsize "70%")))))
(define-infix*
  (&lsim $lsim)
  (&gsim $gsim)
  (&apx $apx)
  (&subpl $subpl)
  (&subfin $subfin))
(define (Arr A B) (par0 (: A $rArr B)))
(define (Gen a b) (par0 (&-> a b)))
(define (Stp a b) (par0 (: a $searr b)))
(define $bf1 (Bf "1"))
(define (Up_ s x) (: (_ $uarr:pre s) x))
(define $F_T (_ $F $T))
(define (FT . x*) (app $F_T (apply &cm x*)))
(define (TA . x*) (app $T (apply &cm x*)))
(define $a^ (&prime $a))
(define $b^ (&prime $b))
(define $c^ (&prime $c))
(define $d^ (&prime $d))
(define $e^ (&prime $e))
(define $x^ (&prime $x))
(define $A^ (&prime $A))
(define $B^ (&prime $B))
(define $D^ (&prime $D))
(define $E^ (&prime $E))
(define (^p x) (&prime x))
(define $g^ (&prime $g))
(define $a^_i (_prime $a $i))
(define $a^_k (_prime $a $k))
(define $a^_l (_prime $a $l))
(define $b^_j (_prime $b $j))
(define $c^_i (_prime $c $i))
(define $d^_i (_prime $d $i))
(define $e^_1 (_prime $e $1))
(define $e^_m (_prime $e $m))
(define (estar x) (Msup x (Mo "*")))
(define $G_-> (_ $G $->))
(define (Lbl . x*) (apply Txt x*))
(define $rec (Sf "rec"))
(define (Rec X s) (: $rec X $. s))
(define (I_D . x*) (app (_ $III $D) (apply &\; x*)))
(define (I_L . x*) (app (_ $III $L) (apply &\; x*)))
(define (Lang s) (app $LLL s))
(define $rho_D (_ $rho $D))
(define $rho_L (_ $rho $L))
(define (Upd r x v) (: r (bra0 (&\|-> x v))))
(define $FIX (Sf "FIX"))
(define $ttrue (Sf "true"))
(define $tfalse (Sf "false"))
(define $Tp (Sf "T"))
(define (Tp x) (app $Tp x))
(define $lsim:id (Mi "&lesssim;"))
(define $uplus:op (Mo "&uplus;"))
(define $otimes:op (Mo "&otimes;"))
(define-infix*
  (&uplus:op $uplus:op)
  (&otimes:op $otimes:op))
(define (Bag M) (: (Mo "&#10627;") M (Mo "&#10628;")))
(define (Kw s) (Mo s #:attr* '((mathvariant "sans-serif-bold") (form "infix") (lspace "0.3em") (rspace "0.3em"))))
(define (Fn s) (Sf s))
(define $lst (Mi "&lowast;"))
(define (Ty M s) (&: M s))
(define (Sq G M phi) (: G $vdash (&: M phi)))
(define (Sem M r) (: (Den M) r))
(define $Gamma:n (Mi "&Gamma;" #:attr* '((mathvariant "normal"))))
(define (Mp x p) (: x $\|-> p))
(define (xs v s) (^ v s))
(define $napx (Mo "&napprox;"))
(define (ImpRows . row*)
  (apply Tab #:attr* '((columnspacing "1em")) "right center left"
         (map (lambda (r) (list (car r) $==> (cadr r))) row*)))
(define (SemRows . row*)
  (apply Tab "right center left"
         (map (lambda (r) (list (or (car r) "") (if (and (car r) (not (equal? (cadr r) ""))) $= "") (cadr r))) row*)))
(define $FB (Cat "B"))
(define $DomPreloc (Cat "DomPreloc"))
(define $pt (Sf "pt"))
(define (Lam x M) (: $lambda x $. M))
(define $PP (^ (Sf "P") $P))
(define (PP x) (app $PP x))
(define $Lens (Sf "Lens"))
(define (Lens x) (app $Lens x))
(define (AO x) (app (Sf "A") x))
(define (EO x) (app (Sf "E") x))
(define (Cx x) (app (Sf "Cx") x))
(define $bilim (Sf "bilim"))
(define $box:pre (prefix-op "&#9633;"))
(define $diam:pre (prefix-op "&#9671;"))
(define (Bx a) (: $box:pre a))
(define (Dm a) (: $diam:pre a))
(define $box:id (Mi "&#9633;"))
(define $diam:id (Mi "&#9671;"))
(define $sqsube:EM (Msub $sqsube (Rm "EM")))
(define (Hat x) (Mover x (Mo "&Hat;")))
(define (lstar n) (_^ $l n (Mo "*")))
;rule names such as (→ − ∧)
(define (RN . x*) (par0 (apply : (add-between x* (Mo "&minus;")))))
;axiom tables: rows of (name formula)
(define (Axioms . row*)
  (apply Tab #:attr* '((columnspacing "2em")) "left left" row*))
;the two diagrams that recur: (Square tl tr bl br top left right bottom)
(define (Square tl tr bl br top left right bottom
                #:w [w 360] #:tw [tw 110] #:bw [bw 110] #:hook-top? [ht? #f] #:hook-bottom? [hb? #f])
  (CD w 150
      `((tl . ,(N (- (/ w 2) 90) 25 tl #:w tw)) (tr . ,(N (+ (/ w 2) 90) 25 tr #:w tw))
        (bl . ,(N (- (/ w 2) 90) 125 bl #:w bw)) (br . ,(N (+ (/ w 2) 90) 125 br #:w bw)))
      (E 'tl 'tr top #:hook? ht?) (E 'tl 'bl left #:side 1 #:lw 120) (E 'tr 'br right #:lw 120)
      (E 'bl 'br bottom #:hook? hb?)))
(define (Triangle top bottom right left diag lower #:w [w 360])
  (CD w 150
      `((t . ,(N 120 25 top #:w 110)) (b . ,(N 120 125 bottom #:w 140))
        (r . ,(N 300 125 right #:w 90)))
      (E 't 'b left #:side 1 #:lw 120) (E 't 'r diag) (E 'b 'r lower)))
(define (Rule . j*)
  (let-values (((p* c) (split-at-right j* 1)))
    (~ #:attr* '((displaystyle "true")) (apply split8 p*) (car c))))
(define domain_theory_p10
  (list
   (H3. "逻辑的观点" #:id "sec-7.3")
   (P "这部分材料基于 [Abr91b].")
   (H4* "使用紧开子集构成的格" #:id "sec-7.3.1")
   (P "既然已经建立了代数domain与其紧开子集构成的格之间的对偶, 我们现在就可以问, "
      "在多大程度上我们可以通过这些格来做domain论. 我们已经指出, 这样一种方法会带来许多新的洞见, "
      "不过目前我们的动机可以简单地就是: 使用格要比使用dcpo容易得多. " (Q "做domain论")
      "指的是实施" (Ref "sec-3.2") ", " (Ref "sec-3.3") ", " (Ref "sec-5") "和" (Ref "sec-6")
      "中的那些domain构造, 至少作为第一步近似是这样.")
   (P "让我们来试一试. 假设对于某个双有限domain" $D "你知道了" (KO $D) ", 那么你要如何构造"
      (KO (_ $D $bot)) ", 即提升后的domain的紧开子集构成的格呢? 答案很简单, 只需添加一个新的顶元素: "
      (&= (KO (_ $D $bot)) (^ (KO $D) $top)) ". 合并和也没有问题:"
      (MB (&= (KO (&oplus $D $E))
              (&union (&c* (@ (&setminus (KO $D) (en0 $D))) (@ (&setminus (KO $E) (en0 $E))))
                      (en0 (&oplus $D $E))))
          "."))
   (P "当我们考察笛卡尔积时, 就遇到了第一个问题. 虽然很清楚, " (&c* $D $E)
      "的每个紧开子集都是因子中紧开子集之积的有穷并, 但是对于这样的并, "
      "似乎没有什么简单的判据可以保证表示的唯一性.")
   (P "于是, 教训就是我们必须允许紧开子集有多种表示. 我们将不研究格, 而是研究某些预序结构. "
      "乍看之下, 这似乎是一种不必要的复杂化, 但是我们很快就会看到, 它确实让整个计划进行得顺利得多.")
   (P "格既可以由其序结构决定, 也可以由其代数结构决定, 但是在预序的情形下, 这种等价性就不再成立了. "
      "我们必须同时提到预序和格运算. 我们还在公理化中把" $disj
      "-素性显式地表达出来. 这样做的原因是我们想让所有的定义都保持为归纳的. "
      "当我们在下面讨论函数空间构造时, 这一点会变得更加清楚.")
   ((Definition #:id "e-7.3.1")
    "一个" (B "凝聚代数前位格") $A "是一个预序代数, 它带有两个二元运算" $disj "和" $conj
    ", 两个零元运算" $0 "和" $1 ", 以及" $A "上的一个一元谓词" $Cp ", 使得" (&disj $a $b)
    "是" (en0 $a $b) "的一个上确界, " (&conj $a $b) "是" (en0 $a $b) "的一个下确界, " $0
    "是一个最小元, 而" $1 "是一个最大元. " $A "上的预序记作" $lsim ", 相应的等价关系记作"
    $apx ". 谓词" (Cp $a) "被要求成立当且仅当" $a "是" $disj "-素的. 最后, " $A
    "的每个元素都必须等价于若干" $disj "-素元的一个有穷并."
    (P "我们不区分一个前位格和它的底层集合. 集合" (setI (&in $a $A) (Cp $a)) "简写为"
       (Cp $A) "."))
   (P "这基本上就是 [Abr91b] 中出现的定义. 在那里还包括了另一个谓词. "
      "我们可以省略它, 因为我们不会考察合并和构造. " (Q "一个上确界") ", " (Q "一个下确界")
      "等说法可能看起来是矛盾的, 但是它们在预序的世界中恰如其分. 不难看出, 每个凝聚代数前位格"
      $A "都产生一个格" (_ $A (: (Mo "/") $apx)) ", 它由" $disj "-素元" $disj
      "-生成, 因而是分配的.")
   (P "把" (Ref "e-7.2.30") "中的两个额外条件纳入进来, 就得到了一个" (Em "domain前位格") ":")
   (Ul (Li (: $forall (&subfin $u (Cp $A)) $exist (&subfin $v (Cp $A)) $.)
           (&sube $u $v) "并且"
           (par0 (: $forall (&sube $w $v) $exist (&sube $z $v) $. (&= (Conj $w) (Disj $z))))
           ";")
       (Li (Cp $1) "."))
   ((Definition #:id "e-7.3.2")
    "令" $A "和" $B "是domain前位格. 一个函数" (&: $phi (&-> $A $B)) "被称为一个"
    (B "前同构") ", 如果它是满射的, 保序的并且反射序的. 如果" $A "是一个domain前位格, " $D
    "是一个双有限domain, 并且还有一个前同构" (&: $den (&-> $A (KO $D))) ", 那么我们说" $A
    "是" $D "经由" $den "的一个" (B "位格描述") ".")
   (P "一个前同构" (&: $phi (&-> $A $B)) "必须保持上确界, 下确界, 以及最小元和最大元 (在等价的意义下). "
      "此外, 它可以限制和余限制为一个满射" (&: (^ $phi $0) (&-> (Cp $A) (Cp $B)))
      ". 让我们更仔细地考察一个前同构" (&: $den (&-> $A (KO $D)))
      "的情形. 一个图可能会相当有帮助:"
      (CD 440 150
          `((CA . ,(N 260 25 (Cp $A) #:w 50)) (A . ,(N 380 25 $A #:w 20))
            (KD . ,(N 40 125 (Kc $D) #:w 40)) (iso . ,(N 110 125 $cong:dual #:w 30))
            (CKO . ,(N 260 125 (Cp (KO $D)) #:w 80)) (KO . ,(N 380 125 (KO $D) #:w 50)))
          (E 'CA 'A #f #:hook? #t) (E 'CA 'CKO (^ $den $0) #:side 1)
          (E 'A 'KO $den) (E 'CKO 'KO #f #:hook? #t)))
   (P "请记住, " (Cp (KO $D)) "恰好就是那些形如" (Up $c) "的紧开子集, 其中" (&in $c (Kc $D))
      ". 这些主滤子之间的包含序与" (Kc $D) "上通常的序是对偶的.")
   (P "现在让我们把前同构提升到domain的层次. 在前面几章中, 自然的方法会是把理想完备化函子应用于"
      (Op (Cp $A)) "和" (Kc $D) "之间的前同构. 这里我们使用Stone对偶, 把" $spec "应用于" $den
      ". 这就给出了" (Spec $A) "和" (Spec (KO $D)) "之间的一个同构. 把它与单位" $eta
      "的逆复合, 就给出了同构" (&: $tau (&-> (Spec $A) $D)) "."
      (Triangle (Spec $A) (Spec (KO $D)) $D (^ (app $spec $den) (&- $1)) $tau (^ $eta (&- $1))))
   (P "对" $tau "的行为有一个具体的认识会是有益的, 至少对于" (Spec $A)
      "的紧元来说是如此. 它们是" $A "中由" $disj "-素元生成的滤子. 所以令" (&= $F (Up $a))
      ", 其中" (&in $a (Cp $A)) ". 很容易验证, " (app $tau $F) "等于" $D
      "的这样一个紧元" $c ", 它是紧开子集" (Den0 $a) "中最小的.")
   ((Proposition #:id "e-7.3.3")
    "存在一个映射" (&: $den (&-> $A (KO $D))) ", 使得domain前位格" $A "是双有限domain" $D
    "的一个位格描述, 当且仅当" (Spec $A) "和" $D "是同构的.")
   ((proof)
    "我们刚刚描述了如何从一个前同构导出一个同构. 对于反方向, 注意单位"
    (&: $epsilon (&-> $A (KO (Spec $A)))) "是满射的, 保序的并且反射序的 (" (Ref "e-7.2.4") ").")
   (P "对于domain之间更一般的函数, 我们可以把并可逼近关系翻译成domain前位格的语言. "
      "于是下面的结果只是" (Ref "e-7.2.30") "的一个小小的推广.")
   ((Theorem #:id "e-7.3.4")
    "由domain前位格和并可逼近关系构成的范畴, 对偶等价于由双有限domain和Scott连续函数构成的范畴.")
   (P "我们模仿笛卡尔积构造的尝试迫使我们过渡到预序结构, 但是一旦我们接受了这一点, "
      "我们就可以更进一步, 让前位格成为完全不做任何等同的句法对象. 更确切地说, "
      "不失一般性, 我们可以假设底层的代数是关于运算" (&cm $disj $conj $0) "和" $1
      "的一个项代数. 作为一个例子, 让我们以这种方式来描述单点domain" $II
      ". 我们取没有生成元的项代数, 也就是说, 每个项都是一些" $0 "和" $1
      "的组合. 预序是与" (Ref "e-7.3.1") "中的要求相容的最小关系. 其效果是, 关于" $apx
      "恰好有两个等价类, 即等价于" $1 "的项和等价于" $0 "的项. 前者恰好就是" $disj
      "-素的项. 我们把所得到的domain前位格记作" $bf1 ".")
   (P "句法的方法也提示我们考察domain前位格之间的如下关系:")
   ((Definition #:id "e-7.3.5")
    "令" $A "和" $B "是domain前位格. 我们说" $A "是" $B "的一个" (B "子前位格")
    ", 如果下列条件得到满足:"
    (Ol (Li $A "是" $B "关于" (&cm $disj $conj $0) "和" $1 "的一个子代数.")
        (Li $A "上的预序是" $B "上的预序在" $A "上的限制.")
        (Li (Cp $A) "等于" (&cap $A (Cp $B)) "."))
    (P "如果" $A "是" $B "的一个子前位格, 我们就写作" (&subpl $A $B) "."))
   ((Proposition #:id "e-7.3.6")
    "如果" $A "是" $B "的一个子前位格, 那么下面就定义了" (Spec $A) "和" (Spec $B)
    "之间的一个嵌入投影对:"
    (MB (Tab #:attr* '((columnspacing "3em")) "left left"
             (list (&: $e (&-> (Spec $A) (Spec $B))) (&= (app $e $F) (app (_ $uarr:pre $B) $F)))
             (list (&: $p (&-> (Spec $B) (Spec $A))) (&= (app $p $F) (&cap $F $A))))))
   ((proof)
    "很清楚, " $e "和" $p "都是连续的, 因为" (Spec $A) " (相应地, " (Spec $B)
    ") 中元素的定向并就是素滤子的定向并. 我们有" (&= (&compose $p $e) $idf)
    ", 因为" $A "上的预序是" $B "上预序的限制. 对于" (&sqsube (&compose $e $p) $idf)
    ", 我们不需要任何特殊的假设."
    (P "关键之处在于, 这两个函数是良定义的, 意思是它们确实产生素滤子. "
       "滤子的部分同样由这样一个事实得出: " $A "上的运算和预序都是" $B
       "上的运算和预序的限制. 对于素性, 假设对于某个有穷的" (&sube $M $B) "有"
       (&in (Disj $M) (Up_ $B $F)) ". 这意味着对于某个" (&in $x $F) "有" (&lsim $x (Disj $M))
       ". 这个元素本身是" $A "的若干" $disj "-素元的上确界, 又因为" $F "是" $A
       "中的一个素滤子, 我们在" $F "中有某个位于" (Disj $M) "之下的" $disj "-素元" $x^
       ". 但是我们也要求了" $A "的" $disj "-素元恰好就是" $B "的位于" $A "中的那些" $disj
       "-素元, 因此某个" (&in $m $M) "必定位于" $x^ "之上.")
    (P "另一方面, " (&cap $F $A) "的素性很容易得出, 因为" $A "中的上确界也是" $B "中的上确界."))
   ((Corollary #:id "e-7.3.7")
    "假设" $A "是" $D "经由" (_ $den $A) "的一个位格描述, " $B "经由" (_ $den $B) "描述" $E
    ", 并且" (&subpl $A $B) ". 那么下面就定义了" $D "到" $E "中的一个嵌入" $e ":"
    (P "如果" (&in $c (Kc $D)) ", " (&in $a (Cp $A)) ", " (&= (Den0_ $a $A) (Up $c)) ", "
       (&= (Den0_ $a $B) (Up $d)) ", 那么" (&= (app $e $c) $d) "."))
   ((proof)
    "如果我们用" $e^ "表示前一个命题中定义的从" (Spec $A) "到" (Spec $B)
    "中的嵌入, 那么嵌入" (&: $e (&-> $D $E)) "不过就是"
    (&compose (_ $tau $B) $e^ (_^ $tau $A (&- $1))) ".")
   (P "当然, 更常发生的情况是" (Spec $A) "是" (Spec $B) "的一个子domain, 而不是" $A "是" $B
      "的一个子前位格, 但事实是, 在求解递归domain方程的时候, 使用更强的关系完全足够, 甚至更为有利.")
   (H4* "构造: 一般技术" #:id "sec-7.3.2")
   (P "在我们演示如何通过前位格构造函数空间和Plotkin幂domain之前, 让我们先概述一般的技术. "
      "整体的图景在下面的图中. 我们在下面逐步解释如何得到它的各个组成部分."
      (CD 560 150
          `((CT . ,(N 330 25 (Cp (TA $A $A^)) #:w 80)) (T . ,(N 480 25 (TA $A $A^) #:w 60))
            (KF . ,(N 60 125 (Kc (FT $D $D^)) #:w 90)) (iso . ,(N 150 125 $cong:dual #:w 30))
            (CKO . ,(N 330 125 (Cp (KO (FT $D $D^))) #:w 140)) (KO . ,(N 480 125 (KO (FT $D $D^)) #:w 100)))
          (E 'CT 'T #f #:hook? #t) (E 'CT 'CKO (^ $den $0) #:side 1)
          (E 'T 'KO $den) (E 'CKO 'KO #f #:hook? #t)))
   (P (B "1. 设定. ")
      "我们想要研究 (双有限) domain上的一个构造" $T ". 它可以是" (Ref "sec-3.2.6")
      "的表中的任何一个, 也可以是双极限, 或者" (Ref "sec-6.2")
      "中的幂domain构造之一. 上面的图说明的是一个二元构造. 我们可以假设我们理解相应的函子"
      $F_T "在双有限domain上的作用. 特别地, 我们知道" (FT $D $D^) "的紧元是什么, 它们如何比较, 以及"
      $F_T "如何作用于嵌入 (" (Ref "e-5.2.6") "). 因此我们应该清楚地理解图的底行, 具体来说:"
      (Ul (Li (FT $D $D^) "是函子" $F_T "作用于对象" $D "和" $D^ "的效果.")
          (Li (Kc (FT $D $D^)) "是" (FT $D $D^) "的紧元.")
          (Li (KO (FT $D $D^)) "是" (FT $D $D^) "的紧开子集, 它们恰好就是那些形如" (Up $u)
              "的上集, 其中" $u "是紧元构成的一个有穷集合.")
          (Li (Cp (KO (FT $D $D^))) "是" (KO (FT $D $D^)) "的" $disj "-素元, 它们恰好就是"
              (FT $D $D^) "的那些形如" (Up $c) "的子集, 其中" $c
              "是一个紧元. 序是包含关系, 它与紧元上通常的序是对偶的."))
      "此外, 我们假设给定了domain前位格" $A "和" $A^ ", 它们分别描述了双有限domain" $D "和" $D^
      ". 这些描述编码在前同构" (&: (_ $den $A) (&-> $A (KO $D))) "和"
      (&: (_ $den $A^) (&-> $A^ (KO $D^))) "之中.")
   (P (B "2. 目标. ")
      "我们想要定义一个domain前位格" (TA $A $A^) ", 它是" (FT $D $D^)
      "的一个位格描述. 这通过下面一系列步骤来实现.")
   (P (B "3. " (TA $A $A^) "的定义. ")
      "这是整个工作中具有创造性的部分. 我们基于对" $D "和" $D^ "的紧开子集的了解, 寻求对"
      (FT $D $D^) "的紧开子集的一个描述. 要点在于直接这样做, 而" (Em "不")
      "经由" (&cm $D $D^) "以及" (FT $D $D^)
      "的紧元. 这会带来立竿见影的回报, 因为我们将以性质而非点的方式获得对构造的理解. "
      "我们下面对Plotkin幂domain的处理最令人信服地说明了这一点.")
   (P (TA $A $A^) "的定义在所有具体实例中都将一致地进行. 首先定义一个生成元的集合" (_ $G $T)
      ", 然后把" (TA $A $A^) "取为" (_ $G $T) "上关于" (&cm $disj $conj $0) "和" $1
      "的项代数. 基于解释" (_ $den $A) "和" (_ $den $A^) "定义一个解释函数"
      (&: $den (&-> (_ $G $T) (KO (FT $D $D^)))) ". 它被作为格同态扩展到整个" (TA $A $A^) "上: "
      (&= (Den (&disj $a $b)) (&union (Den $a) (Den $b)))
      ", 等等. 最后, 给出支配预序和" $disj "-素性谓词的公理和规则.")
   (P "接下来我们必须验证我们的定义是行得通的. 这项任务也分解为如下的一系列步骤.")
   (P (B "4. 可靠性. ")
      "我们验证公理和规则经由" $den "翻译为关于" (FT $D $D^)
      "的紧开子集的有效陈述. 这通常相当容易. 由可靠性我们推出" $den
      "是单调的, 并且可以限制和余限制为一个映射"
      (&: (^ $den $0) (&-> (Cp (TA $A $A^)) (Cp (KO (FT $D $D^))))) ".")
   (P (B "5. 素生成. ")
      "利用公理和规则, 我们证明" (TA $A $A^)
      "的每个元素都可以 (有效地) 变换为一个等价的项, 它是一些被断言为" $disj
      "-素的表达式的有穷上确界. 这是关键的一步, 通常包含了主要的技术工作. "
      "它使得我们可以通过" (^ $den $0) "来证明" $den "的其余性质, 而对于后者, 我们可以利用我们对"
      (FT $D $D^) "的基的了解.")
   (P (B "6. " $disj "-素元的完全性. ") "我们证明" (^ $den $0) "是反射序的.")
   (P (B "7. " $disj "-素元的可定义性. ") "我们证明" (^ $den $0) "是满射的.")
   (P "到这里, 我们就可以填补剩下的部分, 而不必涉及所考虑的具体构造.")
   (P (B "8. 完全性. ") "解释函数" $den "本身是反射序的.")
   ((proof)
    "令" (&in (&cm $a $b) (TA $A $A^)) "使得" (&sube (Den $a) (Den $b))
    ". 根据第5步, 我们可以把这些表达式替换为" $disj "-素元的形式并: "
    (&apx $a (&disj $a_1 $..h $a_n)) "以及" (&apx $b (&disj $b_1 $..h $b_m))
    ". 可靠性确保了在解释函数下的值保持不变, 并且每个" (Den $a_i) " (相应地, " (Den $b_j)
    ") 都具有" (Up $c_i) " (相应地, " (Up $d_j) ") 的形式, 其中" (&cm $c_i $d_j) "是"
    (FT $D $D^) "中的紧元. " (KO (FT $D $D^)) "上的包含序翻译为公式"
    (: $forall $i $exist $j $. (&sube (Up $c_i) (Up $d_j)))
    ", 而根据" $disj "-素元的完全性, 它可以被拉回到" (TA $A $A^) "中: "
    (: $forall $i $exist $j $. (&lsim $a_i $b_j)) ". 在每个预序格中都必定得出" (&lsim $a $b) "成立.")
   (P (B "9. 可定义性. ")
      $den "的满射性是" (^ $den $0)
      "的满射性的一个简单推论, 因为我们知道代数domain中的紧开子集就是紧生成的主滤子的有穷并.")
   (P (B "10. 良定义性. ")
      "当然, " (KO (FT $D $D^)) "是一个domain前位格, 而我们刚刚证明了" (TA $A $A^)
      "上的预序和素性谓词被" $den "保持并反射. 这构成了" (TA $A $A^)
      "满足domain前位格的两个额外条件的一个语义证明. 换言之, " $T "是domain前位格上的一个良定义的运算.")
   (P (B "11. Stone对偶. ")
      "到这里我们已经证明了" $den "是一个前同构. 如同前一小节, 我们经由Stone对偶把它提升为"
      (Spec (TA $A $A^)) "和" (FT $D $D^) "之间的一个同构" $tau ":"
      (Triangle (Spec (TA $A $A^)) (Spec (KO (FT $D $D^))) (FT $D $D^)
                (^ (app $spec $den) (&- $1)) $tau (^ $eta (&- $1))))
   (P "关于对象层次上的对应就说这么多. 我们还想看看构造" $T
      "如何一方面与子前位格关系相协调, 另一方面与同构" $tau "相协调. 因此我们假设给定了另外两个前位格"
      $B "和" $B^ ", 它们是双有限domain" $E "和" $E^ "的位格描述, 并且" (&subpl $A $B) "和"
      (&subpl $A^ $B^) "成立. 在" (Ref "e-7.3.7") "中我们已经看到如何由此定义嵌入"
      (&: $e (&-> $D $E)) "和" (&: $e^ (&-> $D^ $E^)) ". 在" (Ref "e-5.2.6")
      "中我们已经证明了与不同构造相关联的函子如何作用于嵌入, 因此我们可以毫无歧义地把这一作用的结果写作"
      (FT $e $e^) ", 它是从" (FT $D $D^) "到" (FT $E $E^) "的一个嵌入. 嵌入保持紧元, 所以"
      (FT $e $e^) "可以限制和余限制为一个单调函数"
      (&: (^ (FT $e $e^) $0) (&-> (Kc (FT $D $D^)) (Kc (FT $E $E^))))
      ". 现在对于" (TA $A $A^) "和" (TA $B $B^)
      ", 我们都有一个像本小节开头所描绘的那样的图. 我们用" (^ (FT $e $e^) $0)
      "把它们的左下角连接起来. 这也产生了一个从" (Cp (KO (FT $D $D^))) "到" (Cp (KO (FT $E $E^)))
      "的映射" $i ". 我们定义" (TA $A $A^) "的方式将使得" (Cp (TA $A $A^)) "是" (Cp (TA $B $B^))
      "的一个子集这一点是显然的, 因此有一个包含映射连接左上角. 于是我们接下来的技术步骤是:")
   (P (B "12. 自然性. ") "我们证明图"
      (Square (Cp (TA $A $A^)) (Cp (TA $B $B^)) (Cp (KO (FT $D $D^))) (Cp (KO (FT $E $E^)))
              #f (Den0_ $cdot (TA $A $A^)) (Den0_ $cdot (TA $B $B^)) $i
              #:w 420 #:tw 90 #:bw 140 #:hook-top? #t)
      "交换. 在元素的层次上, 它读作: 如果" (&in $a (Cp (TA $A $A^))) "并且"
      (&= (Den0_ $a (TA $A $A^)) (Up $c)) "以及" (&= (Den0_ $a (TA $B $B^)) (Up $d)) ", 那么"
      (&= (app (^ (FT $e $e^) $0) $c) $d) ". 现在我们又可以以一般的方式得到剩下所缺的信息了.")
   (P (B "13. 单调性. ")
      "我们证明" (&subpl (TA $A $A^) (TA $B $B^)) ". 从我们构造的形式可以清楚地看出, " (TA $A $A^)
      "是" (TA $B $B^) "的一个子集, 并且公理和规则将使得在" (TA $A $A^) "中能推导出的任何东西在"
      (TA $B $B^) "中也能推导出来. 我们必须证明, 在较大的前位格中, 对于" (TA $A $A^)
      "的元素不能证明出任何额外的东西. 论证是语义的.")
   ((proof)
    "令" (&in (&cm $a $a^) (Cp (TA $A $A^))) "使得" (&lsim $a $a^) "在" (TA $B $B^)
    "中成立. 令" (&= (Den0_ $a (TA $A $A^)) (Up $c)) ", " (&= (Den0_ $a (TA $B $B^)) (Up $d))
    ", 对于" $a^ "也类似. 正确性说的是" (&sube (Up $d) (Up $d^)) ", 因此" (&sqsupe $d $d^)
    ". 根据自然性, 我们有" (&= (app (^ (FT $e $e^) $0) $c) (&sqsupe $d (&= $d^ (app (^ (FT $e $e^) $0) $c^))))
    ". 嵌入是反射序的, 所以得出" (&sqsupe $c $c^) ". 于是完全性使我们得以断定" (&lsim $a $a^)
    "在" (TA $A $A^) "中也成立."
    (P "以同样的方式可以看出, " (TA $A $A^) "上的谓词" $Cp "是" (TA $B $B^) "上谓词的限制."))
   (P (B "14. 最小前位格. ") "由构造的正确性可得" (&subpl $bf1 (TA $A $A^)) "成立.")
   (P (B "15. " $tau "的自然性. ")
      "建立了关系" (&subpl (TA $A $A^) (TA $B $B^)) "之后, 我们就可以考察我们在" (Ref "e-7.3.6")
      "中定义的嵌入" (&: $I (&-> (Spec (TA $A $A^)) (Spec (TA $B $B^))))
      ". 我们断言下面的图交换:"
      (Square (Spec (TA $A $A^)) (Spec (TA $B $B^)) (FT $D $D^) (FT $E $E^)
              $I (_ $tau $A) (_ $tau $B) (FT $e $e^) #:w 420 #:tw 100 #:bw 70)
      "换言之, " (FT $e $e^) "等于以" (Ref "e-7.3.7") "的一般方式由"
      (&subpl (TA $A $A^) (TA $B $B^)) "导出的嵌入.")
   ((proof)
    "这是一个由双有限domain和Scott连续函数构成的图. 因此只需对紧元验证交换性即可. "
    (Spec (TA $A $A^)) "中的一个紧元是由一个项" (&in $a (Cp (TA $A $A^)))
    "生成的滤子" $F ". 它在" (_ $tau $A) "下的像是生成紧开子集" (Den0_ $a (TA $A $A^))
    "的紧元" $c ". 滤子" (app $I $F) "由同一个项" $a "生成. 把" (_ $tau $B)
    "应用于它, 就给出一个紧元" $d ", 它是" (Den0_ $a (TA $B $B^))
    "中最小的{译注: 原文此处写作" (Den0_ $a (TA $A $A^)) ", 应为笔误.}. 第12步确保了"
    (FT $e $e^) "把" $c "映射为" $d ".")
   (H4* "函数空间构造" #:id "sec-7.3.3")
   (P "我们从两个预备引理开始. 下面的记号会很有帮助. 我们用" (Arr $A $B) "表示把整个" $A
      "映射到" $B "之中的函数构成的集合.")
   ((Lemma #:id "e-7.3.8")
    "对于双有限domain" $D "和" $D^ ", 函数空间" (Fun $D $D^) "上的Scott拓扑等于紧开拓扑.")
   ((proof)
    "令" (&sube $A $D) "是紧的, " (&sube $O $D^) "是开的, 并令" (&sube $F (Fun $D $D^))
    "是一个由连续函数构成的定向集, 使得" (DJoin $F) "把" $A "映射到" $O "之中. 对于每个"
    (&in $x $A) ", 我们有" (&in (app (@ (DJoin $F)) $x) $O) ", 又因为" $O "是开的, 所以有"
    (&in (_ $f $x) $F) "使得" (&in (app (_ $f $x) $x) $O) ". 形如"
    (app (_^ $f $x (&- $1)) $O) ", " (&in $x $A) "的开集构成的族覆盖了" $A
    ". 根据紧性, 有穷多个" (app (_^ $f $x (&- $1)) $O) "就已经覆盖了" $A ". 如果我们令" $f
    "是这些" (_ $f $x) "在" $F "中的一个上界, 那么" (&sube $A (app (^ $f (&- $1)) $O))
    "成立, 这等价于" (&sube (app $f $A) $O) ". 因此" (Arr $A $O) "是" (Fun $D $D^) "中的一个Scott开集."
    (P "另一方面, 如果" $f "属于一个Scott开的开集" (&sube $O (Fun $D $D^))
       ", 那么对于某个近似" (&compose (_ $g^ $m) $f (_ $g $n)) "这也成立, 其中" (_ $g $n)
       "是" $D "上的一个幂等紧缩, " (_ $g^ $m) "是" $D^ "上的一个幂等紧缩. 对于" (_ $g $n)
       "的像中的每个元素" $x ", 我们有集合" (Arr (Up $x) (@ (WUp (app (&compose (_ $g^ $m) $f (_ $g $n)) $x))))
       ". 所有这些集合的交属于紧开拓扑, 包含" $f ", 并且包含于" $O "之中."))
   ((Lemma #:id "e-7.3.9")
    "令" $D "和" $D^ "是双有限的, 并令" (&sube $A $D) "和" (&sube $A^ $D^) "是紧开的. 那么"
    (Arr $A $A^) "在" (Fun $D $D^) "中是紧开的.")
   ((proof)
    "根据前一个引理, 我们知道" (Arr $A $A^) "定义了一个开集. 由双有限性, 我们得到" $D "上的幂等紧缩"
    (_ $g $n) "和" $D^ "上的幂等紧缩" (_ $g^ $m) ", 使得" (&= $A (Up (app (_ $g $n) $A))) "并且"
    (&= $A^ (Up (app (_ $g^ $m) $A^))) ". 由此可得, 对于" (Fun $D $D^) "上把" $f "映射为"
    (&compose (_ $g^ $m) $f (_ $g $n)) "的幂等紧缩" (_ $G (: $n $m)) ", 有"
    (&= (Arr $A $A^) (Up (app (_ $G (: $n $m)) (Arr $A $A^)))) ".")
   (P "现在令" $A "和" $A^ "是描述双有限domain" $D "和" $D^
      "的domain前位格, 如同前一小节的一般方案所概述的那样. 这两个引理为我们的位格函数空间构造"
      "所作的如下生成元和解释函数的选择提供了依据:"
      (MB (Tab "right center left"
               (list $G_-> $= (: (setI (Gen $a $a^) (&cm (&in $a $A) (&in $a^ $A^))) ";"))
               (list (Den (Gen $a $a^)) $= (Arr (Den_ $a $A) (Den_ $a^ $A^))))))
   (P "注意元素" (Gen $a $a^) "只是句法表达式. 下面是关于预序和" $Cp "-谓词的公理和规则.")
   (P (B "公理.")
      (MB (Axioms
           (list (RN $-> $conj)
                 (: (&apx (Gen $a (Conj (&in $i $I) $a^_i)) (Conj (&in $i $I) (Gen $a $a^_i))) "."))
           (list (RN $-> $disj $l)
                 (: (&apx (Gen (Disj (&in $i $I) $a_i) $a^) (Conj (&in $i $I) (Gen $a_i $a^))) "."))
           (list (Txt "(dist)")
                 (: (&apx (&conj $a (@ (&disj $b $c))) (&disj (@ (&conj $a $b)) (@ (&conj $a $c)))) ".")))))
   (P (B "规则.")
      (MB (Axioms
           (list (RN $-> $disj $r)
                 (Txt "若" (Cp $a) "则"
                      (&apx (Gen $a (Disj (&in $i $I) $a^_i)) (Disj (&in $i $I) (Gen $a $a^_i))) "."))
           (list (RN $-> $lsim)
                 (Txt "若" (&lsim $b $a) "且" (&lsim $a^ $b^) "则" (&lsim (Gen $a $a^) (Gen $b $b^)) "."))
           (list (RN $-> $Cp)
                 (Lines (Txt "若" (: $forall (&in $i $I) $.) (par0 (Txt (Cp $a_i) "且" (Cp $a^_i)))
                             "并且若" (: $forall (&sube $K $I) $exist (&sube $L $I) $.))
                        (Txt (par0 (Txt (&apx (Conj (&in $k $K) $a_k) (Disj (&in $l $L) $a_l)) "且"
                                        (par0 (: $forall (&in (&cm $k $l) (&cm $K $L)) $.
                                                 (&lsim $a^_k $a^_l)))))
                             "则" (Cp (Conj (&in $i $I) (Gen $a_i $a^_i))) "."))))))
   (P "对于这些公式, 有几点评论是恰当的. 首先是一个约定: 我们假设所有的指标集都是有穷的, "
      "这样表达式" (Conj (&in $i $I) $a_i) "等确实属于" $G_-> "上的项代数. 注意规则"
      (RN $-> $disj $r) "中对" $Cp "-谓词的使用. 没有它, 就很难表达这个性质. "
      "还要注意我们强制要求了分配性. 这将是下面证明素生成的一个前提.")
   (P "很清楚, 这些规则对于给定的解释是可靠的, 特别地, " (RN $-> $Cp)
      "恰好是我们对于阶梯函数的可并族的定义 (" (Ref "e-4.2.2") ") 的镜像. "
      "因此让我们立即转向关键的第5步. 我们不能直接使用" (Ref "e-7.3.9")
      ", 因为我们没有编码幂等紧缩. 我们必须显式地找出一个紧开子集的极小元. "
      "我们通过一个例子来说明一般的技术.")
   (P "假设" (Den_ $a $A) "具有" (&union (Up $c) (Up $d)) "的形式, 而" (Den_ $a^ $A^) "具有"
      (&union (Up $c^) (Up $d^)) "的形式. 我们通过从" (en0 $c^ $d^) "中选择一个值" (app $f $c)
      "和一个值" (app $f $d) ", 得到" (Arr (@ (&union (Up $c) (Up $d))) (@ (&union (Up $c^) (Up $d^))))
      "的一个极小元. 然后我们必须考察交集" (&cap (Up $c) (Up $d)) ", 根据凝聚性, 它又具有"
      (&union (Up $e_1) $..h (Up $e_n)) "的形式. 对于每个" $e_i ", 我们必须从"
      (&= (app $mub (en0 (app $f $c) (app $f $d))) (en0 $e^_1 $..h $e^_m))
      "中选择一个值. 依此类推. 自变量domain的双有限性确保这个过程在有穷多次迭代后停止, "
      "并且结果是一个由序对" (tupa0 $x (app $f $x))
      "构成的可并族. 结果domain的凝聚性保证了总共只有有穷多种可能的选择. "
      "(注意, 像domain中一个极小上界的集合可能是空的. 在这种情况下, 我们只是选择得不走运. 如果"
      (Den_ $a^ $A^) "不是空的, 那么就存在某个极小函数.)")
   (P "我们可以在前位格中模仿这一过程如下. 为简单起见, 也为了让类比显而易见, 我们令" (&cm $c $d)
      "代表使得" (&cm (Cp $c) (Cp $d)) "并且" (&apx $a (&disj $c $d)) "的项. 对于" $a^
      "也类似. 我们得到:"
      (MB (Calc #:rel $apx
                (list (Gen $a $a^) (Gen (@ (&disj $c $d)) (@ (&disj $c^ $d^))) (RN $-> $lsim))
                (list #f (&conj (Gen $c (@ (&disj $c^ $d^))) (Gen $d (@ (&disj $c^ $d^)))) (RN $-> $disj $l))
                (list #f (&conj (@ (&disj (Gen $c $c^) (Gen $c $d^))) (@ (&disj (Gen $d $c^) (Gen $d $d^))))
                      (RN $-> $disj $r))
                (list #f (&disj (@ (&conj (Gen $c $c^) (Gen $d $d^))) (Txt $..h "(另外3项)")) (Txt "(dist)")))))
   (P "我们只跟进这四项中的第一项. 诀窍是偷偷引入并等于" (&conj $c $d) "的" $disj "-素项"
      (&cm $e_1 $..h $e_n) "."
      (MB (Calc #:rel $apx
                (list (&conj (Gen $c $c^) (Gen $d $d^))
                      (&conj (Gen (@ (&disj $c $e_1 $..h $e_n)) $c^) (Gen (@ (&disj $d $e_1 $..h $e_n)) $d^))
                      (RN $-> $lsim))
                (list #f (&conj (Gen $c $c^) (Gen $d $d^) (Gen (@ (&disj $e_1 $..h $e_n)) (@ (&conj $c^ $d^))))
                      (RN $-> $disj $l))
                (list #f (&conj (Gen $c $c^) (Gen $d $d^) (Gen (@ (&disj $e_1 $..h $e_n)) (@ (&disj $e^_1 $..h $e^_m))))))))
   (P "现在归纳法就可以发挥作用了. 最终我们将把" (Gen $a $a^)
      "变换为可并族的析取. 对于这些可并族, " $disj "-素性可以通过规则" (RN $-> $Cp)
      "推出. 注意, 分配性允许我们把每个项替换为一个形如"
      (Disj (@ (Conj (Gen $a_i $a^_i)))) "的等价的项, 而对于每个形如" (Conj (Gen $a_i $a^_i))
      "的项, 变换都如同所示的那样进行.")
   (P "接下来我们证明" $disj "-素元的完全性. 所以假设" $a "和" $b "是使得" $Cp "-谓词成立并且"
      (&sube (Den $a) (Den $b)) "的项. 情况必定是" $a "和" $b "等价于可并族"
      (Conj (&in $i $I) (Gen $a_i $a^_i)) "和" (Conj (&in $j $J) (Gen $b_j $b^_j))
      ", 因为在" (Fun $A $A^) "中没有其他推导出" $disj "-素性的方法. 可并族之间的序关系已经在"
      (Ref "e-4.2.3") "中刻画过了. 这里它说的是: "
      (: $forall (&in $i $I) $exist (&in $j $J) $.)
      (par0 (Txt (&sube (Den $b_j) (Den $a_i)) "且" (&sube (Den $a^_i) (Den $b^_j))))
      ". 由于我们假设构成它的前位格" $A "和" $A^ "具有完全性, 我们可以推出"
      (: $forall (&in $i $I) $exist (&in $j $J) $.)
      (par0 (Txt (&lsim $b_j $a_i) "且" (&lsim $a^_i $b^_j)))
      ". 现在关系" (&lsim $a $b) "就很容易由" (RN $-> $lsim) "推导出来了.")
   (P $disj "-素元的可定义性是直接的, 因为我们知道所有紧函数都来自可并族 ("
      (Ref "e-4.2.3") "和" (Ref "e-4.2.4") ").")
   (P "性质8到11对于所有构造都一致地成立. 剩下要证明的是自然性, 即性质12. 为此, "
      "让我们首先看看嵌入" (bra0 (&--> $e $e^)) "如何变换一个阶梯函数" (Stp $a $a^)
      ". 我们有: " (&= (app (bra0 (&--> $e $e^)) (Stp $a $a^))
                       (&compose (Stp $a (app $e^ $a^)) (estar $e)))
      ", 并且" (&<=> (&= (app (&compose (Stp $a (app $e^ $a^)) (estar $e)) $x) (app $e^ $a^))
                    (&sqsube $a (app (estar $e) $x))
                    (&sqsube (app $e $a) $x))
      ". 我们得到阶梯函数" (Stp (app $e $a) (app $e^ $a^)) ".")
   (P "现在令" (&apx $a (Conj (&in $i $I) (Gen $a_i $a^_i))) "是" (Fun $A $A^) "的一个使得"
      (Cp $a) "成立的元素. " $a "的解释" (Den0_ $a (Fun $A $A^))
      "是由阶梯函数的可并族" (Stp $c_i $c^_i) "生成的上集, 其中对于所有的" (&in $i $I) ", "
      (&= (Den0_ $a_i $A) (Up $c_i)) "并且" (&= (Den0_ $a^_i $A^) (Up $c^_i)) ". 把嵌入"
      (bra0 (&--> $e $e^)) "应用于它们, 正如我们刚刚看到的, 就给出了阶梯函数"
      (Stp (app $e $c_i) (app $e^ $c^_i)) ". 根据" (Ref "e-7.3.7") ", 我们可以把它们重写为"
      (Stp $d_i $d^_i) ", 其中" (&= (Den0_ $a_i $B) (Up $d_i)) "并且" (&= (Den0_ $a^_i $B^) (Up $d^_i))
      ". 可并族" (_ (@ (Stp $d_i $d^_i)) (&in $i $I)) "的上确界是" (Den0_ $a (Fun $B $B^))
      "中最小的. 这就是要证明的.")
   (P "取" $D "为" (Spec $A) ", " $E "为" (Spec $B) ", 我们可以把我们的位格构造的忠实性相当简洁地表达如下:")
   ((Theorem #:id "e-7.3.10")
    "令" $A "和" $B "是domain前位格. 那么"
    (MB (&cong (Fun (Spec $A) (Spec $B)) (Spec (Fun $A $B))))
    "并且这个同构关于子前位格关系是自然的.")
   (H4* "Plotkin幂位格" #:id "sec-7.3.4")
   (P "接下来我们想要描述一个双有限domain" $D "的Plotkin幂domain的紧开子集构成的格. 根据"
      (Ref "e-6.2.22") ", 我们知道" (PP $D) "可以具体地表示为" $D
      "中透镜构成的集合, 按Egli-Milner序排序 (" (Ref "e-6.2.2") "). " (PP $D)
      "中的紧元是那些作为" (Kc $D) "的有穷非空子集的凸闭包的透镜 (" (Ref "e-6.2.6")
      "). " $D "上的幂等紧缩" $d "可以提升到" (PP $D) "上, 因为" $PP
      "是一个函子. 它们把一个透镜" $L "映射为" (app $d $L) "的凸闭包.")
   (P "然而, " (PP $D) "的紧开子集就不那么容易描述了. 问题在于Egli-Milner序的一半涉及的是闭的下集, "
      "而不是上集. 我们不沿着这条路走下去, 因为从序论到我们所追求的公理化并没有一条逻辑的通路. "
      "更有效的做法是, 要么查阅关于超空间的数学文献 (见 [Vie21, Vie22, Smy83b]), "
      "要么提醒我们自己, 幂domain的引入是为了给非确定性行为建模. 如果我们把" $D
      "中的紧开子集看成是关于计算结果可以做出的观察, 那么很清楚, 用它们来对非确定性程序做出陈述有两种方式: "
      "可能是程序的所有运行都满足这个性质, 也可能是至少有一次运行满足它. 让我们来验证一下其中的数学:")
   ((Lemma #:id "e-7.3.11")
    "如果" $D "是一个双有限domain, 而" $O "在" $D "中是紧开的, 那么下列集合是" (PP $D) "的紧开子集:"
    (MB (Tab "right center left"
             (list (AO $O) $= (: (setI (&in $L (Lens $D)) (&sube $L $O)) ","))
             (list (EO $O) $= (: (setI (&in $L (Lens $D)) (&!= (&cap $L $O) $empty)) ","))))
    "此外, 如果我们令" $O "取遍" $D "中的所有紧开子集, 那么所有" (AO $O) "和" (EO $O)
    "构成的族形成" (PP $D) "上Scott拓扑的一个基.")
   ((proof)
    "令" $O "是紧开的. 那么" $O "是有穷多个紧元的上集, 并且我们可以找到一个幂等紧缩" $d "使得"
    (&= $O (Up (app $d $O))) ". 很清楚, 对于" (&= (Hat $d) (app $PP $d)) ", 我们既有"
    (&= (AO $O) (Up (app (Hat $d) (AO $O)))) "又有" (&= (EO $O) (Up (app (Hat $d) (EO $O))))
    ". 因此这些集合也是紧开的."
    (P "令" $K "是一个紧透镜, 即对于" (&subfin $u (Kc $D)) "具有" (Cx $u) "的形式. " $K "在"
       (PP $D) "中的上集可以写成" (&cap (AO (Up $u)) (Intersect (&in $c $u) (EO (Up $c)))) "."))
   (P "于是下面的定义就不出所料了:")
   ((Definition #:id "e-7.3.12")
    "令" $A "是一个domain前位格, 它是双有限domain" $D "的一个位格描述. 我们把" $A "上的"
    (B "Plotkin幂位格") (PP $A) "定义为生成元"
    (MB (&= (_ $G $P) (&union (setI (Bx $a) (&in $a $A)) (setI (Dm $a) (&in $a $A)))))
    "上的项代数, 其解释函数" (&: $den (&-> (PP $A) (KO (PP $D)))) "在生成元上定义为"
    (MB (split4 (: (&= (Den (Bx $a)) (AO (Den $a))) ",") (&= (Den (Dm $a)) (EO (Den $a)))))
    "并作为格同态扩展到" (PP $A) "上."
    (P "预序和" $Cp "-谓词定义如下")
    (P (B "公理.")
       (MB (Axioms
            (list (RN $box:id $conj) (: (&= (Bx (@ (Conj (&in $i $I) $a_i))) (Conj (&in $i $I) (Bx $a_i))) ","))
            (list (RN $box:id $0) (: (&= (Bx $0) $0) ","))
            (list (RN $diam:id $disj) (: (&= (Dm (@ (Disj (&in $i $I) $a_i))) (Disj (&in $i $I) (Dm $a_i))) ","))
            (list (RN $diam:id $1) (: (&= (Dm $1) $1) ","))
            (list (RN $box:id $disj) (: (&lsim (Bx (@ (&disj $a $b))) (&disj (Bx $a) (Dm $b))) ","))
            (list (RN $diam:id $conj) (: (&lsim (&conj (Bx $a) (Dm $b)) (Dm (@ (&conj $a $b)))) ","))
            (list (Txt "(dist)") (: (&apx (&conj $a (@ (&disj $b $c))) (&disj (@ (&conj $a $b)) (@ (&conj $a $c)))) ".")))))
    (P (B "规则.")
       (MB (Axioms
            (list (RN $P $lsim) (Txt "若" (&lsim $a $b) "则" (&lsim (Bx $a) (Bx $b)) "且" (&lsim (Dm $a) (Dm $b)) ","))
            (list (RN $P $Cp) (Lines (Txt "若对于所有的" (&in $i $I) "都有" (Cp $a_i) "并且" $I "非空, 则")
                                     (: (Cp (&conj (Bx (@ (Disj (&in $i $I) $a_i))) (Conj (&in $i $I) (Dm $a_i)))) ".")))))))
   (P "注意, 我们再次显式地要求了分配性. 这个推导方案几乎是极小的 (与其余部分结合起来, "
      (RN $box:id $0) "和" (RN $diam:id $1) "是等价的). 下面这些导出的公理比" (RN $box:id $disj)
      "和" (RN $diam:id $conj) "更有用:"
      (MB (Axioms
           (list (Txt "(D1)") (: (&apx (Bx (@ (&disj $a $b))) (&disj (Bx $a) (@ (&conj (Bx (@ (&disj $a $b))) (Dm $b))))) ","))
           (list (Txt "(D2)") (: (&apx (&conj (Bx $a) (Dm $b)) (&conj (Bx $a) (Dm (@ (&conj $a $b))))) ".")))))
   (P "我们把验证可靠性的工作留给有兴趣的读者, 直接进入核心的第5步, 即由" $disj "-素元生成.")
   ((proof)
    "给定" (PP $A) "中的一个表达式, 我们首先利用分配性公理把它变换为合取的析取. 因此只需把一个形如"
    (MB (&conj (Conj (&in $i $I) (Bx $a_i)) (Conj (&in $j $J) (Dm $b_j))))
    "的项表示为" $disj "-素元的析取即可. 但是我们可以进一步简化. 利用" (RN $box:id $conj)
    ", 我们可以把所有的" $box:id "-生成元打包成单独一个项" (Bx $a) ", 而根据 (D2), 我们可以假设对于每个"
    (&in $j $J) "都有" (&lsim $b_j $a) ". 我们把每个" $b_j "表示为" $A "的" $disj
    "-素元的析取, 再次应用" (RN $diam:id $disj) "和分配性, 我们就得到了形如"
    (MB (&conj (Bx $a) (Conj (&= $j $1) $m (Dm $d_j))))
    "的项的析取, 其中每个" (&in $d_j (Cp $A)) ". 现在我们把" $a "写成" $disj "-素元" $c_i
    "的析取. 由于每个" $d_j "都位于" $a "之下, 把它们也加进去并无妨碍. 我们得到:"
    (MB (: (&conj (Bx (@ (&disj $c_1 $..h $c_n $d_1 $..h $d_m))) (Conj (&= $j $1) $m (Dm $d_j))) "."))
    "目前我们还不能应用" $disj "-素性规则" (RN $P $Cp) ", 因为两个集合"
    (en0 $c_1 $..h $c_n $d_1 $..h $d_m) "和" (en0 $d_1 $..h $d_m)
    "可能并不重合. 暂时看一看语义, 我们看到, 在由此描述的紧开子集中, 极小透镜是每个"
    (Den0_ $d_j $A) "中的最小元加上" (Den0_ $c_i $A) "的一些生成元 (所构成集合的凸闭包). "
    "因此我们把我们的项进一步拆开, 以便对" (en0 $c_1 $..h $c_n) "的每个子集都有一个" $disj
    "-素的表达式. 为此我们使用 (D1). 应用一次 (再加上一些分配性) 就得到"
    (MB (Lines (: (pare (&conj (Bx (@ (&disj $c_2 $..h $c_n $d_1 $..h $d_m))) (Conj (&= $j $1) $m (Dm $d_j))))
                  $quad $disj)
               (pare (&conj (Bx (@ (&disj $c_1 $..h $c_n $d_1 $..h $d_m))) (Dm $c_1) (Conj (&= $j $1) $m (Dm $d_j))))))
    "于是图景就很明显了.")
   (P "接下来我们验证" (^ $den $0) "是反射序的.")
   ((proof)
    "假设" (&sube (Den0 (&conj (Bx (@ (Disj (&in $i $I) $a_i))) (Conj (&in $i $I) (Dm $a_i))))
                  (Den0 (&conj (Bx (@ (Disj (&in $j $J) $b_j))) (Conj (&in $j $J) (Dm $b_j)))))
    "{译注: 原文右边第一个上确界写作" (Disj (&in $i $I) $b_j) ", 应为笔误.}, 并令" $c_i "和" $d_j
    "分别是" (Den0_ $a_i $A) "和" (Den0_ $b_j $A) "中最小的紧元. 那么我们有"
    (: (setI $d_j (&in $j $J)) $sqsube:EM (setI $c_i (&in $i $I))) ", 即"
    (MB (Tab "left left"
             (list (: $forall (&in $i $I) $exist (&in $j $J) $.) (: (&sube (Up $c_i) (Up $d_j)) ","))
             (list (: $forall (&in $j $J) $exist (&in $i $I) $.) (: (&sube (Up $c_i) (Up $d_j)) "."))))
    "由于我们假设" (_^ $den $A $0) "是反射序的, 由第一个式子我们得到"
    (&lsim (Disj (&in $i $I) $a_i) (Disj (&in $j $J) $b_j)) ", 由第二个式子得到"
    (&lsim (Conj (&in $i $I) (Dm $a_i)) (Conj (&in $j $J) (Dm $b_j))) ".")
   (P $disj "-素元的可定义性已经在" (Ref "e-7.3.11") "中证明过了. 因此剩下要验证的是自然性, 即第12步.")
   ((proof)
    "令" (&= $t (&conj (Bx (@ (Disj (&in $i $I) $a_i))) (Conj (&in $i $I) (Dm $a_i))))
    "是" (PP $A) "中的一个" $disj "-素元, 并令" $A "是" $B "的一个子前位格. 令" $e
    "是相应的从" $D "到" $E "的嵌入. " (Den0_ $t (PP $A)) "中的最小元是" (Den0_ $a_i $A)
    "中极小元" $c_i "构成的集合的凸闭包. 把" (app $PP $e) "应用于它, 就给出"
    (setI (app $e $c_i) (&in $i $I)) "的凸闭包, 正如我们在" (Ref "e-6.1.9")
    "之后的评注中论证过的那样. " (Ref "e-7.3.7") "告诉我们, 这就是" (Den0_ $t (PP $B)) "中的最小元.")
   (P "如同在函数空间构造的情形中那样, 我们总结如下:")
   ((Theorem #:id "e-7.3.13")
    "令" $A "是一个domain前位格. 那么"
    (MB (&cong (PP (Spec $A)) (Spec (PP $A))))
    "并且这个同构关于子前位格关系是自然的.")
   (P "Hoare幂domain和Smyth幂domain的前位格要容易描述得多. 我们要做的只是分别去掉所有涉及"
      $box:id "或" $diam:id "的生成元和规则.")
   (H4* "递归domain方程" #:id "sec-7.3.5")
   (P "在这一小节中, 我们将以研究有穷构造的同样方式来处理双极限. 我们假设给定了domain前位格"
      (&subpl $A_0 $A_1 $A_2 $..h) ", 使得每个" $A_n "描述某个双有限domain" $D_n ". "
      (Ref "e-7.3.7") "说明了对于" (&<= $n $m) ", " $A_n "和" $A_m "之间的子前位格关系如何翻译为一个嵌入"
      (&: (_ $e (: $m $n)) (&-> $D_n $D_m)) ". 很容易看出, "
      (tupa0 (_ (@ $D_n) (&in $n $NN)) (_ (@ (_ $e (: $m $n))) (&<= $n $m)))
      "是一个扩张系统, 即对于" (&<= $n $m $k) ", " (&= (_ $e (: $k $n)) (&compose (_ $e (: $k $m)) (_ $e (: $m $n))))
      "成立. 我们断言, 定向并" (&= $A (Union (&in $n $NN) $A_n)) "是一个描述"
      (&= $D (ap $bilim $D_n)) "的domain前位格. 第一个断言相当明显, 因为关于前位格的所有要求都只涉及有穷多个元素, "
      "因此" $A "的一个性质可以由它在某个" $A_n "中的有效性推出. 对于第二个断言, 我们需要指定解释函数. "
      "为此, 令" $l_m "是" $D_m "到双极限中的嵌入 (如" (Ref "e-3.3.7") "中所定义). 那么我们可以令"
      (&= (Den $a) (app $l_m (Den_ $a $A_m))) ", 其中" (&in $m $NN) "使得" $a "包含于" $A_m
      "之中. " $m "的确切选择无关紧要; 如果" (&<= $m $k) ", 那么根据" (Ref "e-7.3.7") "我们有: "
      (&= (Den_ $a $A_k) (app (_ $e (: $k $m)) (Den_ $a $A_m))) ", 把" $l_k "应用于它就得到"
      (&= (app $l_k (Den_ $a $A_k)) (app (&compose $l_k (_ $e (: $k $m))) (Den_ $a $A_m)) (app $l_m (Den_ $a $A_m)))
      ". 解释函数是良定义的, 因为嵌入保持近似序 (" (Ref "e-3.1.14") "), 因此紧元和紧开子集也被保持.")
   (P "为了看出" $den "是一个前同构, 我们像以前一样进行, 验证第4, 5, 6, 7和12步. "
      "事实上, 这相当简单. 可靠性成立, 因为" $l_m "是单调的, 并且把紧元映射为紧元. "
      "素生成成立, 因为它在每个" $A_m "中都成立. 由于" $l_m "也是反射序的, 我们由" (_ $den $A_m)
      "的完全性得到完全性. 可定义性由" (Ref "e-3.3.11") "得出; " $D "中仅有的紧元是逼近的" $D_n
      "中紧元 (在" $l_n "下) 的像. 如果给定了第二个前位格序列" (&subpl $B_0 $B_1 $B_2 $..h)
      " (描述" (&cm $E_0 $E_1 $..h) "), 使得对于每个" (&in $n $NN) "我们都有" (&subpl $A_n $B_n)
      ", 那么很清楚, " (&subpl $A (&= $B (Union (&in $n $NN) $B_n))) "也成立. 对于自然性 (第12步), "
      "我们必须把它与从" $D "到" (&= $E (ap $bilim $E_n)) "的嵌入" $e
      "联系起来. 后者的确切形式可以从" (Ref "e-3.3.7") "中提取出来: "
      (&= $e (Join (&in $n $NN) (&compose $k_n $e_n (lstar $n))))
      ", 其中" $k_n "是" $E_n "到" $E "中的嵌入, 而" (&: $e_n (&-> $D_n $E_n)) "是由"
      (&subpl $A_n $B_n) "导出的嵌入. 现在令" $a "在" $A "中是" $disj "-素的. 我们有"
      (MB (Calc (list (app $e (Den0_ $a $A))
                      (app (@ (Join (&in $n $NN) (&compose $k_n $e_n (lstar $n)))) (app $l_m (Den0_ $a $A_m))))
                (list #f (Join (&>= $n $m) (app (&compose $k_n $e_n) (Den0_ $a $A_m))))
                (list #f (Join (&>= $n $m) (app $k_n (Den0_ $a $B_m))))
                (list #f (: (Den0_ $a $B) ","))))
      "于是我们的证明就完成了.")
   ((Theorem #:id "e-7.3.14")
    "如果" (&subpl $A_0 $A_1 $A_2 $..h) "是一条domain前位格的链, 那么"
    (MB (: (&cong (Spec (Union (&in $n $NN) $A_n)) (_ (app $bilim (Spec $A_n)) (&in $n $NN))) ".")))
   (P "请注意, 与双极限相比, 前位格的极限运算是多么简单. 当我们考察递归domain方程时, "
      "这一点就充分显现出来了. 如果" $T "是由那些可以位格地处理的构造 (我们已经看到了函数空间, "
      "Plotkin幂domain和双极限, 但是" (Ref "sec-3.2")
      "中所有其他的构造也都可以包括进来) 构建起来的一个构造, 那么我们可以在位格一侧找到函子"
      $F_T "的初始不动点, 只需取"
      (&subpl $bf1 (TA $bf1) (TA (TA $bf1)) $..h)
      "的并即可. 为什么这是行得通的, 为什么结果描述了" $F_T "的典范不动点? 首先, 根据第14步, 我们有"
      (&subpl $bf1 (TA $bf1)) ". 根据单调性 (第13步), 把" $T "相继应用于这个关系就给出"
      (&subpl (app (^ $T $n) $bf1) (app (^ $T (&+ $n $1)) $bf1)) ". 因此我们确实有一条如上所述的链"
      (&subpl $bf1 (TA $bf1) (TA (TA $bf1)) $..h) ", 并且我们可以构造它的并" $A
      ". 它显然是构造" $T "的一个不动点, 因此由它描述的domain" $D "是函子" $F_T
      "的一个不动点. 但是请注意, 我们有" (&= (TA $A) $A) ", 而不仅仅是" (&cong (TA $A) $A)
      ". 这并不像乍看之下那样令人惊讶. domain前位格只是domain的表示, "
      "而我们在这里利用的是这样一个简单的想法: 我们可以让" $A "经由两个" (Em "不同的")
      "解释函数既表示" $D "又表示" (app $F_T $D) ". 现在让我们来处理关于典范性的问题. 只需验证对应于"
      (&subpl (TA $bf1) (app (^ $T $2) $bf1)) "的嵌入等于" (app $F_T $e) "即可, 其中"
      (&: $e (&-> $II (app $F_T $II))) "对应于" (&subpl $bf1 (TA $bf1)) ". 这恰好就是我们列为第15步的"
      $tau "的自然性. 由此可得, 这个双极限与" (Ref "sec-5") "中构造的双极限是相同的.")
   (H4* "类型, 性质和点的语言" #:id "sec-7.3.6")
   (P "我们通过如下文法定义一个由" (Em "类型") "表达式构成的形式语言:"
      (MB (: $sigma $::= (: $bf1 $\| $X $\| (par0 (&-> $sigma $sigma)) $\| (par0 (&c* $sigma $sigma))
                            $\| (par0 (&oplus $sigma $sigma)) $\| (_ (par0 $sigma) $bot) $\| (PP $sigma)
                            $\| (Rec $X $sigma))))
      "其中" $X "取遍类型变量的一个集合" (: $T $V) ". 当然, 可以往这个列表中添加更多的构造, "
      "例如严格函数空间, 压缩积, Hoare幂domain和Smyth幂domain. 另一方面, 我们不包括诸如整数和布尔值"
      "这样的基本类型的表达式, 因为它们可以在我们的语言中由简单的公式编码.")
   (P "我们已经看到了解释类型表达式的两种方式. 第一种解释直接在双有限domain范畴" $FB
      "中取值, 它基于" (Ref "sec-3.2") ", " (Ref "sec-3.3") ", " (Ref "sec-5.1") "和" (Ref "sec-6.2")
      "中的构造. 由于类型表达式可能含有自由变量, 这种解释只能相对于一个" (Em "环境")
      (&: $rho_D (&-> (: $T $V) $FB)) "来定义, 它给每个类型变量指派一个双有限domain. "
      "对应于文法各条规则的语义子句如下:"
      (MB (SemRows (list (I_D $bf1 $rho_D) (: $II ";"))
                   (list (I_D $X $rho_D) (: (app $rho_D $X) ";"))
                   (list (I_D (par0 (&-> $sigma $tau)) $rho_D) (: (Fun (I_D $sigma $rho_D) (I_D $tau $rho_D)) ";"))
                   (list (Txt "等等") "")
                   (list (I_D (Rec $X $sigma) $rho_D) (: (app $FIX $F_T) ","))
                   (list #f (Txt "其中" (&= (app $F_T $D) (I_D $sigma (Upd $rho_D $X $D))) ".")))))
   (P "表达式" (Upd $rho_D $X $D) "表示这样一个环境, 它把" $X "映射为" $D ", 而在所有其他变量上与"
      $rho_D "一致.")
   (P "我们在前面几个小节中的工作提示, 我们也可以在由domain前位格构成的范畴" $DomPreloc
      "中解释类型表达式. 把相应的映射称为" (_ $III $L) "和" $rho_L ". 这个位格解释的语义子句是:"
      (MB (SemRows (list (I_L $bf1 $rho_L) (: $bf1 ";"))
                   (list (I_L $X $rho_L) (: (app $rho_L $X) ";"))
                   (list (I_L (par0 (&-> $sigma $tau)) $rho_L) (: (bra0 (&-> (I_L $sigma $rho_L) (I_L $tau $rho_L))) ";"))
                   (list (Txt "等等") "")
                   (list (I_L (Rec $X $sigma) $rho_L) (: (Union (app (^ $T $n) $bf1)) ","))
                   (list #f (Txt "其中" (&= (TA $A) (I_L $sigma (Upd $rho_L $X $A))) ".")))))
   (P "前面几个小节意在让读者确信如下结论:")
   ((Theorem #:id "e-7.3.15")
    "如果" $rho_L "和" $rho_D "是这样的环境, 使得对于每个" (&in $X (: $T $V)) ", domain前位格"
    (app $rho_L $X) "都是" (app $rho_D $X) "的一个位格描述, 那么对于每个类型表达式" $sigma
    ", " (I_L $sigma $rho_L) "都是" (I_D $sigma $rho_D) "的一个位格描述. 写成公式就是:"
    (MB (: (&cong (Spec (I_L $sigma $rho_L)) (I_D $sigma $rho_D)) ".")))
   (P "下一步是为每个类型表达式" $sigma "定义一个由 (计算的或观察的) " (Em "性质") "构成的形式语言"
      (Lang $sigma) ". 这通过下面的归纳定义来完成:"
      (MB (ImpRows (list "" (: (&in (&cm $ttrue $tfalse) (Lang $sigma)) ";"))
                   (list (&in (&cm $phi $psi) (Lang $sigma)) (: (&in (&cm (&conj $phi $psi) (&disj $phi $psi)) (Lang $sigma)) ";"))
                   (list (&cm (&in $phi (Lang $sigma)) (&in $psi (Lang $tau))) (: (&in (par0 (&-> $phi $psi)) (Lang (&-> $sigma $tau))) ","))
                   (list (&cm (&in $phi (Lang $sigma)) (&in $psi (Lang $tau))) (: (&in (par0 (&c* $phi $psi)) (Lang (&c* $sigma $tau))) ";"))
                   (list (&in $phi (Lang $sigma)) (: (&in (par0 (&oplus $phi $tfalse)) (Lang (&oplus $sigma $tau))) ";"))
                   (list (&in $psi (Lang $tau)) (: (&in (par0 (&oplus $tfalse $psi)) (Lang (&oplus $sigma $tau))) ";"))
                   (list (&in $phi (Lang $sigma)) (: (&in (_ (par0 $phi) $bot) (Lang (_ (par0 $sigma) $bot))) ";"))
                   (list (&in $phi (Lang $sigma)) (: (&in (&cm (Bx $phi) (Dm $phi)) (Lang (PP $sigma))) ";"))
                   (list (&in $phi (Lang (: $sigma (bra0 (&/ (Rec $X $sigma) $X))))) (: (&in $phi (Lang $sigma)) ".")))))
   (P "这里我们用表达式" (: $sigma (bra0 (&/ $tau $X))) "表示在" $sigma "中用" $tau "替换" $X
      ". 关于自由变量捕获的通常的" (Em "告诫") "在这里也适用, 不过我们不在这上面停留. 上面展示的规则将为每个"
      $sigma "生成一个以前面几个小节的风格给出的 (句法的) domain前位格的载体集. "
      "注意, 对于递归定义的类型, 我们不需要特殊的性质, 因为它们就是捆绑在一起的逼近domain的性质 ("
      (Ref "e-7.3.14") ").")
   (P "在每个" (Lang $sigma) "上, 我们通过又一个归纳定义来定义一个预序" $lsim "以及谓词" $Cp "和"
      $Tp " (后者是合并和构造所需要的). 例如, 下面的公理和规则强制要求每个" (Lang $sigma)
      "都是一个预序分配格."
      (MB (ImpRows (list "" (: (&lsim $phi $phi) ";"))
                   (list (&cm (&lsim $phi $psi) (&lsim $psi $chi)) (: (&lsim $phi $chi) ";"))
                   (list "" (: (&lsim $phi $ttrue) ";"))
                   (list (&cm (&lsim $phi $psi_1) (&lsim $phi $psi_2)) (: (&lsim $phi (&conj $psi_1 $psi_2)) ";"))
                   (list "" (: (&lsim (&conj $phi $psi) $phi) ";"))
                   (list "" (: (&lsim (&conj $phi $psi) $psi) ";"))
                   (list "" (: (&lsim $tfalse $phi) ";"))
                   (list (&cm (&lsim $phi_1 $psi) (&lsim $phi_2 $psi)) (: (&lsim (&disj $phi_1 $phi_2) $psi) ";"))
                   (list "" (: (&lsim $phi (&disj $phi $psi)) ";"))
                   (list "" (: (&lsim $psi (&disj $phi $psi)) ";"))
                   (list "" (: (&lsim (&conj $phi (@ (&disj $psi $chi))) (&disj (@ (&conj $phi $psi)) (@ (&conj $phi $chi)))) ";")))))
   (P "在函数空间前位格和Plotkin幂位格的定义中, 我们已经看到了一些特定于类型的公理和规则. "
      "完整的列表请参见 [Abr91b] 第49页及以后. 如果" $sigma "是一个封闭的类型表达式, 那么domain前位格"
      (Lang $sigma) "描述了预期的双有限domain:")
   ((Theorem #:id "e-7.3.16")
    "如果" $sigma "是一个封闭的类型表达式, 那么"
    (MB (: (&cong (Spec (Lang $sigma)) (app (_ $III $D) $sigma)) ".")))
   (P "(注意这是" (Ref "e-7.3.15") "的一个特例.)")
   (P "推导" (&cm $lsim:id $Cp $Tp) "的整个方案都经过精心设计, 使得只有每条规则的前提中才出现有穷的正信息. "
      "因此整个系统可以被看作一个单调归纳定义 (在例如 [Acz77] 的技术意义上). "
      "此外, 我们已经在句法规则与所描述的domain的性质之间建立了紧密的联系. 这是下面结果的基础.")
   ((Theorem #:id "e-7.3.17")
    "性质的语言是可判定的.")
   ((proof)
    "对于domain前位格" $bf1 ", 这个陈述是平凡的, 因为在" (Lang $bf1) "中只出现" $ttrue "和" $tfalse
    "的组合. 对于复合类型, 我们依赖于" (Ref "sec-7.3.2") "中的一般发展, 我们至少已经在"
    (Ref "sec-7.3.3") "至" (Ref "sec-7.3.5") "中对三个具体实例验证了它. 首先, " (Lang $sigma)
    "中的每个表达式都可以有效地变换为" $disj "-素元 (即满足" $Cp "-谓词的表达式) 的有穷析取; 这就是第5步, "
    (Q "素生成") ". 可靠性和完全性确保了满足" $Cp "-谓词的表达式恰好就是预序格" (Lang $sigma) "中的"
    $disj "-素元. 因此, 如果我们能判定" $disj "-素元之间的预序, 我们就能判定任意表达式之间的预序. "
    "对于后者, 我们注意到我们的构造所完成的比我们到目前为止所陈述的要多. 由变换算法产生的所有" $disj
    "-素元都具有推导" $Cp "-谓词的规则中出现的显式形式, 而不仅仅是恰好等价于" $disj
    "-素元的表达式. 这些显式的" $disj "-素元之间的预序 (对于每个构造) 都可以很容易地通过语义解释函数"
    (^ $den $0) "来刻画. 于是, 建立这些素元之间的预序的任务就归结为建立某个由对类型" $sigma
    "的结构归纳定义的公式. 由于" (Lang $sigma) "中的每个表达式都是在有穷多步内由" $ttrue "和" $tfalse
    "推导出来的, 我们最终会把我们的任务归结为验证" (Lang $bf1) "中某些表达式之间的预序.")
   (P "最后, 我们引入一个用来谈论domain的点的形式语言. 到目前为止, 我们是以一种相当迂回的方式来做这件事的, "
      "依赖于读者对集合和函数的经验. 形式地做这件事将使我们能够在 (关于) 点 (的表达式) 和 (关于) 性质"
      " (的表达式) 之间建立一个精确的关系.")
   (P "我们假设对于每个 (封闭的) 类型表达式" $sigma ", 我们有一个由有类型变量构成的可数集合"
      (&= (app $V $sigma) (en0 (xs $x $sigma) (xs $y $sigma) (xs $z $sigma) $..h))
      ". 项定义如下 (其中" (Ty $M $sigma) "表示" (Q (: $M (Txt "是类型为") $sigma (Txt "的项"))) "):"
      (MB (ImpRows (list "" (: (Ty (_ $lst $sigma) $sigma) ";"))
                   (list "" (: (Ty (xs $x $sigma) $sigma) ";"))
                   (list (Ty $M $tau) (: (Ty (Lam (xs $x $sigma) $M) (par0 (&-> $sigma $tau))) ";"))
                   (list (&cm (Ty $M (par0 (&-> $sigma $tau))) (Ty $N $sigma)) (: (Ty (par0 (: $M $N)) $tau) ";"))
                   (list (&cm (Ty $M $sigma) (Ty $N $tau)) (: (Ty (tupa0 $M $N) (par0 (&c* $sigma $tau))) ";"))
                   (list (&cm (Ty $M (par0 (&c* $sigma $tau))) (Ty $N $nu))
                         (: (Ty (: (Kw "let") $M (Kw "be") (tupa0 (xs $x $sigma) (xs $y $tau)) $. $N) $nu) ";"))
                   (list (Ty $M $sigma) (: (Txt (Ty (app (Fn "inl") $M) (par0 (&oplus $sigma $tau))) "且"
                                                (Ty (app (Fn "inr") $M) (par0 (&oplus $tau $sigma)))) ";"))
                   (list (&cm (Ty $M (par0 (&oplus $sigma $tau))) (Ty $N_1 $nu) (Ty $N_2 $nu))
                         (: (Ty (: (Kw "cases") $M (Kw "of") (app (Fn "inl") (xs $x $sigma)) $. $N_1
                                   (Kw "else") (app (Fn "inr") (xs $y $tau)) $. $N_2) $nu) ";"))
                   (list (Ty $M $sigma) (: (Ty (app (Fn "up") $M) (_ (par0 $sigma) $bot)) ";"))
                   (list (&cm (Ty $M (_ (par0 $sigma) $bot)) (Ty $N $tau))
                         (: (Ty (: (Kw "lift") $M (Kw "to") (app (Fn "up") (xs $x $sigma)) $. $N) $tau) ";"))
                   (list (Ty $M $sigma) (: (Ty (Bag $M) (PP $sigma)) ";"))
                   (list (&cm (Ty $M (PP $sigma)) (Ty $N (PP $tau)))
                         (: (Ty (: (Kw "over") $M (Kw "extend") (Bag (xs $x $sigma)) $. $N) (PP $tau)) ";"))
                   (list (&cm (Ty $M (PP $sigma)) (Ty $N (PP $sigma))) (: (Ty (&uplus:op $M $N) (PP $sigma)) ";"))
                   (list (&cm (Ty $M (PP $sigma)) (Ty $N (PP $tau))) (: (Ty (&otimes:op $M $N) (PP (&c* $sigma $tau))) ";"))
                   (list (Ty $M (: $sigma (bra0 (&/ (Rec $X $sigma) $X)))) (: (Ty (app (Fn "fold") $M) (Rec $X $sigma)) ";"))
                   (list (Ty $M (Rec $X $sigma)) (: (Ty (app (Fn "unfold") $M) (: $sigma (bra0 (&/ (Rec $X $sigma) $X)))) ";"))
                   (list (Ty $M $sigma) (: (Ty (: $mu (xs $x $sigma) $. $M) $sigma) ".")))))
   (P "与类型表达式的情形一样, 对于解释类型为" $sigma "的项" $M ", 我们有两种选择. "
      "我们既可以在双有限domain" (app (_ $III $D) $sigma) "中给出一个直接的指称语义, 也可以在相应的domain前位格"
      (Lang $sigma) "中指定一个素滤子. 指称语义的问题在于, 为了挑出domain中的一个特定元素, "
      "我们使用的数学语言看起来与我们打算解释的形式语言相似得令人尴尬. 因此, 下面的一些语义子句看起来会是循环的.")
   (P "我们同样需要环境来处理自由变量. 它们是映射"
      (&: $rho (&-> (Union $sigma (app $V $sigma)) (: (Munder $Union (Mo "&middot;")) (app (_ $III $D) $sigma))))
      "{译注: 后一个并是无交并.}, 我们假设它们遵守类型. 在下面的子句中, 我们也将略去类型信息."
      (MB (SemRows (list (Sem (_ $lst $sigma) $rho) (Txt $bot ", 即" (app (_ $III $D) $sigma) "中的最小元;"))
                   (list (Sem $x $rho) (: (app $rho $x) ";"))
                   (list (Sem (Lam $x $M) $rho) (: (par0 (&\|-> $d (: (Den $M) (Upd $rho $x $d)))) ";"))
                   (list (Sem (par0 (: $M $N)) $rho) (: (Den $M) $rho (par0 (: (Den $N) $rho)) ";"))
                   (list (Sem (tupa0 $M $N) $rho) (: (tupa0 (: (Den $M) $rho) (: (Den $N) $rho)) ";"))
                   (list (Sem (: (Kw "let") $M (Kw "be") (tupa0 $x $y) $. $N) $rho)
                         (: (Den $N) $rho (bra0 (&cm (&\|-> $x $d) (&\|-> $y $e))) ","))
                   (list (Txt "其中" $d) (: (app $pi_1 (: (Den $M) $rho)) ","))
                   (list $e (: (app $pi_2 (: (Den $M) $rho)) ";"))
                   (list (Sem (app (Fn "inl") $M) $rho) (: (app (Fn "inl") (: (Den $M) $rho)) ";"))
                   (list (Sem (app (Fn "inr") $M) $rho) (: (app (Fn "inr") (: (Den $M) $rho)) ";"))
                   (list (Sem (: (Kw "cases") $M (Kw "of") (app (Fn "inl") $x) $. $N_1 (Kw "else") (app (Fn "inr") $y) $. $N_2) $rho)
                         (curb (Tab #:attr* '((columnspacing "1.5em")) "left left"
                                    (list (: (Den $N_1) (Upd $rho $x $d) ",") (: (&= (: (Den $M) $rho) (par0 (&: $d $1))) ";"))
                                    (list (: (Den $N_2) (Upd $rho $y $e) ",") (: (&= (: (Den $M) $rho) (par0 (&: $e $2))) ";"))
                                    (list (: $bot ",") (: (&= (: (Den $M) $rho) $bot) ";")))))
                   (list (Sem (app (Fn "up") $M) $rho) (: (app (Fn "up") (: (Den $M) $rho)) ";"))
                   (list (Sem (: (Kw "lift") $M (Kw "to") (app (Fn "up") (xs $x $sigma)) $. $N) $rho)
                         (curb (Tab #:attr* '((columnspacing "1.5em")) "left left"
                                    (list (: (Den $N) (Upd $rho $x $d) ",") (: (&= (: (Den $M) $rho) (app (Fn "up") $d)) ";"))
                                    (list (: $bot ",") (: (&= (: (Den $M) $rho) $bot) ";")))))
                   (list (Sem (Bag $M) $rho) (: (en0 (: (Den $M) $rho)) ";"))
                   (list (Sem (: (Kw "over") $M (Kw "extend") (Bag (xs $x $sigma)) $. $N) $rho)
                         (: (&cap (Up $X) (app (Fn "Cl") $X)) ","))
                   (list (Txt "其中" $X) (: (Union (setI (en0 (: (Den $N) (Upd $rho $x $d))) (&in $d (: (Den $M) $rho)))) ";"))
                   (list (Sem (&uplus:op $M $N) $rho) (: (&uplus:op (: (Den $M) $rho) (: (Den $N) $rho)) ";"))
                   (list (Sem (&otimes:op $M $N) $rho) (: (setI (tupa0 $d $e) (&cm (&in $d (: (Den $M) $rho)) (&in $e (: (Den $N) $rho)))) ";"))
                   (list (Sem (app (Fn "fold") $M) $rho) (: (app (Fn "fold") (: (Den $M) $rho)) ";"))
                   (list (Sem (app (Fn "unfold") $M) $rho) (: (app (Fn "unfold") (: (Den $M) $rho)) ";"))
                   (list (Sem (: $mu $x $. $M) $rho) (: (app (Fn "fix") $f) ","))
                   (list (Txt "其中" (app $f $d)) (: (Den $M) (Upd $rho $x $d) ".")))))
   (P "现在让我们给出位格的, 或者, 我们现在有理由说, " (Em "逻辑的")
      "解释. 我们使用相继式演算的风格来呈现这个" (Em "domain逻辑")
      ". 这一次, 自由变量的问题通过包含一个关于变量的假设的有穷列表" $Gamma:n
      "来处理. 我们把它们写成" (Mp $x $phi) "的形式, 并假设" $Gamma:n "对于每个变量" $x
      "至多包含一个这样的假设. 于是一个相继式具有" (Sq $Gamma:n $M $phi) "的形式, 应读作"
      (Q (: $M (Txt "在") $Gamma:n (Txt "中的假设下满足") $phi)) "."
      (MB (ImpRows (list (_ (curb (Sq $Gamma:n $M $phi_i)) (&in $i $I)) (: (Sq $Gamma:n $M (Conj (&in $i $I) $phi)) ";"))
                   (list (Lines (: (&cm (&lsim $phi^ $phi) (&lsim $psi $psi^)) ",")
                                (par0 (Sq (&cm $Gamma:n (Mp $x $phi)) $M $psi)))
                         (: (Sq (&cm $Gamma:n (Mp $x $phi^)) $M $psi^) ";"))
                   (list (_ (curb (Sq (&cm $Gamma:n (Mp $x $phi_i)) $M $psi)) (&in $i $I))
                         (: (Sq (&cm $Gamma:n (Mp $x (Disj (&in $i $I) $phi_i))) $M $psi) ";"))
                   (list (Sq $Gamma:n $M $psi) (: (Sq (&cm $Gamma:n (Mp $x $phi)) $M $psi) ";"))
                   (list "" (: (Sq (Mp $x $phi) $x $phi) ";"))
                   (list (Sq (&cm $Gamma:n (Mp $x $phi)) $M $psi) (: (Sq $Gamma:n (Lam $x $M) (par0 (&-> $phi $psi))) ";"))
                   (list (&\; (Sq $Gamma:n $M (par0 (&-> $phi $psi))) (Sq $Gamma:n $N $phi)) (: (Sq $Gamma:n (par0 (: $M $N)) $psi) ";"))
                   (list (&\; (Sq $Gamma:n $M $phi) (Sq $Gamma:n $N $psi)) (: (Sq $Gamma:n (tupa0 $M $N) (par0 (&c* $phi $psi))) ";"))
                   (list (Lines (: (Sq $Gamma:n $M (par0 (&c* $phi $psi))) ",")
                                (Sq (&cm $Gamma:n (Mp $x $phi) (Mp $y $psi)) $N $chi))
                         (: (Sq $Gamma:n (: (Kw "let") $M (Kw "be") (tupa0 $x $y) $. $N) $chi) ";"))
                   (list (Sq $Gamma:n $M $phi) (: (Sq $Gamma:n (app (Fn "inl") $M) (par0 (&oplus $phi $tfalse))) ";"))
                   (list (Sq $Gamma:n $M $phi) (: (Sq $Gamma:n (app (Fn "inr") $M) (par0 (&oplus $tfalse $phi))) ";"))
                   (list (Lines (: (&cm (Sq $Gamma:n $M (par0 (&oplus $phi $tfalse))) (Tp $phi)) ",")
                                (Sq (&cm $Gamma:n (Mp $x $phi)) $N_1 $psi))
                         (Lines (: $Gamma:n $vdash (Kw "cases") $M (Kw "of") (app (Fn "inl") $x) $. $N_1)
                                (: (Ind 6 (Kw "else")) (app (Fn "inr") $y) $. (&: $N_2 $psi) ";")))
                   (list (Lines (: (&cm (Sq $Gamma:n $M (par0 (&oplus $tfalse $phi))) (Tp $phi)) ",")
                                (Sq (&cm $Gamma:n (Mp $y $phi)) $N_2 $psi))
                         (Lines (: $Gamma:n $vdash (Kw "cases") $M (Kw "of") (app (Fn "inl") $x) $. $N_1)
                                (: (Ind 6 (Kw "else")) (app (Fn "inr") $y) $. (&: $N_2 $psi) ";")))
                   (list (Sq $Gamma:n $M $phi) (: (Sq $Gamma:n (app (Fn "up") $M) (_ (par0 $phi) $bot)) ";"))
                   (list (&\; (Sq $Gamma:n $M (_ (par0 $phi) $bot)) (Sq (&cm $Gamma:n (Mp $x $phi)) $N $psi))
                         (: (Sq $Gamma:n (: (Kw "lift") $M (Kw "to") (app (Fn "up") (xs $x $sigma)) $. $N) $psi) ";"))
                   (list (Sq $Gamma:n $M $phi) (: (Sq $Gamma:n (Bag $M) (Bx $phi)) ";"))
                   (list (Sq $Gamma:n $M $phi) (: (Sq $Gamma:n (Bag $M) (Dm $phi)) ";"))
                   (list (&\; (Sq $Gamma:n $M (Bx $phi)) (Sq (&cm $Gamma:n (Mp $x $phi)) $N (Bx $psi)))
                         (: (Sq $Gamma:n (: (Kw "over") $M (Kw "extend") (Bag (xs $x $sigma)) $. $N) (Bx $psi)) ";"))
                   (list (&\; (Sq $Gamma:n $M (Dm $phi)) (Sq (&cm $Gamma:n (Mp $x $phi)) $N (Dm $psi)))
                         (: (Sq $Gamma:n (: (Kw "over") $M (Kw "extend") (Bag (xs $x $sigma)) $. $N) (Dm $psi)) ";"))
                   (list (&\; (Sq $Gamma:n $M (Bx $phi)) (Sq $Gamma:n $N (Bx $phi))) (: (Sq $Gamma:n (&uplus:op $M $N) (Bx $phi)) ";"))
                   (list (Sq $Gamma:n $M (Dm $phi)) (: (Sq $Gamma:n (&uplus:op $M $N) (Dm $phi)) ";"))
                   (list (Sq $Gamma:n $N (Dm $phi)) (: (Sq $Gamma:n (&uplus:op $M $N) (Dm $phi)) ";"))
                   (list (&\; (Sq $Gamma:n $M (Dm $phi)) (Sq $Gamma:n $N (Dm $psi))) (: (Sq $Gamma:n (&otimes:op $M $N) (Dm (par0 (&c* $phi $psi)))) ";"))
                   (list (&\; (Sq $Gamma:n $M (Bx $phi)) (Sq $Gamma:n $N (Bx $psi))) (: (Sq $Gamma:n (&otimes:op $M $N) (Bx (par0 (&c* $phi $psi)))) ";"))
                   (list (Sq $Gamma:n $M $phi) (: (Sq $Gamma:n (app (Fn "fold") $M) $phi) ";"))
                   (list (Sq $Gamma:n $M $phi) (: (Sq $Gamma:n (app (Fn "unfold") $M) $phi) ";"))
                   (list (&\; (Sq $Gamma:n (: $mu $x $. $M) $phi) (Sq (&cm $Gamma:n (Mp $x $phi)) $M $psi))
                         (: (Sq $Gamma:n (: $mu $x $. $M) $psi) ".")))))
   (P "有几点评论可能有助于阅读这些子句. 前两条规则保证了对于一个项" $M
      "能推导出的性质的集合在domain前位格中构成一个滤子. 第三条规则表达了这样一个事实: 每个特定的" $x
      "都会满足来自一个素滤子的性质. 特别地, 它蕴涵" (Sq (&cm $Gamma:n (Mp $x $tfalse)) $M $phi)
      "总是成立. 第四条规则 (它是结构规则中的最后一条) 是普通的弱化. 我们需要它来启动一个推导. 在"
      (Kw "cases") "-构造的两条规则中出现了谓词" $Tp ". 我们本可以不写" (Tp $phi) "而写"
      (: $phi $napx $tfalse) ", 但是正如我们前面说过的, 我们想让整个逻辑保持为正的, 也就是说, "
      "我们只想使用归纳定义. 关于" (Fn "fold") "和" (Fn "unfold")
      "的两条规则可能看起来有点乏味, 但恰恰是在这一点上, 我们利用了这样一个事实: 在domain前位格的世界中, "
      "我们在等式的意义下求解domain方程. 最后, 最后一条规则必须从" (Sq $Gamma:n (: $mu $x $. $M) $ttrue)
      "开始应用有穷多次, 才能得出某些有意思的东西. 这里我们可以遗憾地指出, 我们的整个系统基于可观察性质的逻辑. "
      "像可容许谓词的不动点归纳 (" (Ref "e-2.1.20") ") 这样的标准证明原理并不适合这个框架. "
      "另一方面, 希望整个方法是多么典范这一点是显而易见的. 关于应用, 见 "
      "[Abr90c, Abr91a, Bou91, Hen93, Ong93, Jen91, Jen92].")
   (P "现在让我们比较指称语义和逻辑语义. 我们需要说明环境" $rho "和假设" $Gamma:n
      "如何配合在一起. 首先, 我们假设" $rho "把每个变量" (xs $x $sigma) "映射到" (Spec (Lang $sigma))
      "之中. 其次, 我们希望" (app $rho $x) "属于由" $Gamma:n
      "中相应条目所描述的紧开子集. 但是由于环境是在整个变量集合上定义的函数, 而假设是有穷列表, "
      "下面的定义就有点微妙了. 如果对于" $Gamma:n "中的所有条目" (Mp $x $phi) "我们都有"
      (&in (app $rho $x) (Den $phi)) ", 我们就写作" (: $rho $vDash $Gamma:n)
      ". 利用这一约定, 我们可以表述关于项的断言的有效性:"
      (MB (: (: $Gamma:n $vDash (&: $M $phi)) (Txt "&nbsp;当且仅当&nbsp;")
             (: $forall $rho $. (par0 (&==> (: $rho $vDash $Gamma:n) (&in (: (Den $M) $rho) (Den $phi))))) ".")))
   (P "于是, 类型表达式和项的两种解释之间的最终联系如下:")
   ((Theorem #:id "e-7.3.18")
    "domain逻辑是可靠且完全的. 写成公式就是:"
    (MB (: (: $forall (&cm $M $Gamma:n $phi) $.) $quad (Sq $Gamma:n $M $phi)
           (Txt "&nbsp;当且仅当&nbsp;") (: $Gamma:n $vDash (&: $M $phi)) ".")))
   ((Exercise #:id "e-7.3.19")
    (Ol (Li "证明一个完全分配格也满足对偶的分配性公理: "
            (&= (Disj (&in $i $I) (Conj $A_i))
                (Conj (&: $f (: $I (Mover $--> (Mo "&odot;")) (Union $A_i))) (Disj (&in $i $I) (app $f $i))))
            ".")
        (Li "[Ran60] 证明一个完全格" $L "是完全分配的, 当且仅当对于所有的" (&in $x $L) "下式成立:"
            (MB (: (&= $x (Disj (: $a (Mo "&ngeq;") $x) (Conj (: $b (Mo "&nleq;") $a) $b))) "."))
            "(提示: 使用" (Ref "e-7.1.3") ".)")
        (Li "证明一个拓扑空间是清醒的, 当且仅当每个不可约闭集都是唯一一个点的闭包.")
        (Li "找出一个完全格" $L ", 使得" (app $pt $L) "是空的.")
        (Li "证明每个Hausdorff空间都是清醒的. 找出一个不清醒的" (: $T_1 "-空间")
            ". 反过来, 一个不是" $T_1 "的清醒空间应该很容易找到.")
        (Li "找出一个在Scott拓扑下不清醒的dcpo. (参考文献: [Joh81]. 对于一个是完全格的例子, 见 [Isb82]. "
            "目前还不知道有是分配格的例子.)")
        (Li "用完全格" $L "的" $conj "-素元来描述拓扑空间" (app $pt $L) ".")
        (Li "令" $D "是一个连续domain. 把" $D "等同于" (app $Om $D) "中" $conj
            "-素元构成的集合. 证明" $D "上的Lawson拓扑是" (app $Om $D) "上的Lawson拓扑在" $D "上的限制.")
        (Li "假设" (&: $f (&-> $V $W)) "是一个格同态. 证明由" (: $x $R $y) "如果"
            (&<= $y (app $f $x)) "定义的" $R
            "是一个并可逼近关系. 刻画谱空间之间由这些特殊的并可逼近关系产生的连续函数.")
        (Li "把" (Ref "e-7.3.8") "推广到其他domain类.")
        (Li "尝试给出合并和构造的一个位格描述.")))
   ))
