#lang racket
(provide hott_rijke_p14)
(require SMathML "hott_rijke_defs.rkt")
;local notation
(define $S1 (^ $S:bold $1))
(define-sf*
  ($base "base")
  ($loop "loop")
  ($dgen "dgen")
  ($gen "gen")
  ($pt "pt")
  ($Prop "Prop")
  ($inv:sf "inv")
  ($left-unit "left-unit")
  ($right-unit "right-unit")
  ($coh-unit "coh-unit")
  ($tr-const "tr-const")
  ($eq-htpy "eq-htpy")
  ($base-mul "base-mul")
  ($loop-mul "loop-mul")
  ($left-inv "left-inv")
  ($right-inv "right-inv")
  ($eq-equiv "eq-equiv")
  ($equiv-eq "equiv-eq")
  ($desc "desc")
  ($tot "tot")
  ($segment-helix "segment-helix")
  ($in-neg "in-neg")
  ($in-pos "in-pos")
  ($ev:sf "ev")
  ($deg "deg")
  ($neg-bool "neg-bool")
  ($has-inverse "has-inverse")
  ($fold "fold")
  ($ev-base "ev-base")
  ($assoc "assoc")
  ($Set "Set"))
(define (S1-sub x) (_ x $S1))
(define $dgen_S (S1-sub $dgen))
(define $gen_S (S1-sub $gen))
(define $ind_S (S1-sub $ind))
(define $comp_S (S1-sub $comp))
(define $mul_S (S1-sub $mul))
(define $inv_S (S1-sub $inv:sf))
(define $left-unit_S (S1-sub $left-unit))
(define $right-unit_S (S1-sub $right-unit))
(define $coh-unit_S (S1-sub $coh-unit))
(define $left-inv_S (S1-sub $left-inv))
(define $right-inv_S (S1-sub $right-inv))
(define $base-mul_S (S1-sub $base-mul))
(define $loop-mul_S (S1-sub $loop-mul))
(define $desc_S (S1-sub $desc))
(define $assoc_S (S1-sub $assoc))
(define $id_S (S1-sub $id))
(define $succ_Z (_ $succ $ZZ))
(define $refl_x (_ $refl $x))
(define $const_X (_ $const $X))
(define $const_B (_ $const $B))
(define $E_gf (_ $E (&cm $g $f)))
(define $E_idid (_ $E (&cm $id $id)))
(define $-- (Mo "&ndash;"))
(define $ebar (OverBar $e))
(define $abar (OverBar $alpha))
;tr_P(x, ...), apd_f(p), ap_f(p)
(define (TrP P . a*) (apply appl (_ $trp P) a*))
(define (Apd f p) (app (_ $apd f) p))
(define (ApF f p) (app (_ $ap f) p))
(define (ApTr P a) (app (_ $ap (TrP P $loop)) a))
(define (Mu . a*) (apply appl $mu a*))
(define (Mul . a*) (apply appl $mul_S a*))
(define (Inv_S x) (app $inv_S x))
(define $fb (app $f $base))
(define $gb (app $g $base))
(define (Trunc x) (: (Mo "&Vert;" #:attr* '((stretchy "false"))) x (Mo "&Vert;" #:attr* '((stretchy "false")))))
;name : type, aligned on the colon
(define (Decls . r*)
  (apply Tab "right center left" #:attr* '((columnspacing "0.3em"))
         (map (lambda (r) (list (car r) $: (apply : (cdr r)))) r*)))
;diagram edges: double lines for identifications, arrows for maps
(define (:lab x y anchor . x*)
  (define w 240)
  (define x0 (case anchor ((start) x) ((end) (- x w)) (else (- x (/ w 2)))))
  (define justify (case anchor ((start) "flex-start") ((end) "flex-end") (else "center")))
  `(foreignObject ((x ,(n2s x0)) (y ,(n2s (- y 12))) (width ,(n2s w)) (height "24"))
                  (div ((style ,(string-append
                                 "display: flex; align-items: center; height: 100%; white-space: nowrap; justify-content: "
                                 justify)))
                       . ,x*)))
(define ((Edge from to label #:side [side -1] #:double? [double? #f]) tbl)
  (define a (hash-ref tbl from))
  (define b (hash-ref tbl to))
  (define p (pt (node-x a) (node-y a)))
  (define q (pt (node-x b) (node-y b)))
  (define u (vec-normalize (pt- q p)))
  (define n (vec (- (vec-y u)) (vec-x u)))
  (define start (pt+ p (vec* (box-gap a u) u)))
  (define end (pt+ q (vec* (- (box-gap b u)) u)))
  (define mid (pt-lerp start end 1/2))
  (define nx (* side (vec-x n)))
  (define anchor (cond ((< (abs nx) 0.3) 'middle) ((< nx 0) 'end) (else 'start)))
  (define lp (pt+ mid (vec* (* side (if (eq? anchor 'middle) 12 6)) n)))
  (G (if double?
         (G (:line (pt+ start (vec* 1.5 n)) (pt+ end (vec* 1.5 n)))
            (:line (pt+ start (vec* -1.5 n)) (pt+ end (vec* -1.5 n))))
         (:arrow start end))
     (if label
         (:lab (pt-x lp) (pt-y lp) anchor (sm label))
         (G))))
(define (EQ from to label #:side [side -1]) (Edge from to label #:side side #:double? #t))
(define (Ar from to label #:side [side -1]) (Edge from to label #:side side))
;a square a b / c d with edges top a-b, left a-c, right b-d, bottom c-d
(define (Square a b c d top left right bottom
                #:wa [wa 100] #:wb [wb 100] #:wc [wc 100] #:wd [wd 100]
                #:G [gap 120] #:H [h 70] #:M [m 100] #:edge [edge EQ])
  (define L (max wa wc))
  (define R (max wb wd))
  (define x1 (+ m (/ L 2)))
  (define x2 (+ m L gap (/ R 2)))
  (CD (+ m L gap R m) (+ h 64)
      `((a . ,(N x1 32 a #:w wa)) (b . ,(N x2 32 b #:w wb))
        (c . ,(N x1 (+ 32 h) c #:w wc)) (d . ,(N x2 (+ 32 h) d #:w wd)))
      (edge 'a 'b top) (edge 'a 'c left #:side 1)
      (edge 'b 'd right) (edge 'c 'd bottom #:side 1)))
;a triangle with a top edge a-b and two edges into the bottom vertex c
(define (Tri a b c top left right #:wa [wa 100] #:wb [wb 100] #:wc [wc 100]
             #:G [gap 100] #:H [h 60] #:M [m 100] #:edge [edge EQ])
  (define x1 (+ m (/ wa 2)))
  (define x2 (+ m wa gap (/ wb 2)))
  (CD (+ m wa gap wb m) (+ h 52)
      `((a . ,(N x1 32 a #:w wa)) (b . ,(N x2 32 b #:w wb))
        (c . ,(N (/ (+ x1 x2) 2) (+ 32 h) c #:w wc)))
      (edge 'a 'b top) (edge 'a 'c left #:side 1) (edge 'b 'c right)))
;a triangle with a top vertex a and a bottom edge b-c
(define (VTri a b c left right bottom #:wa [wa 100] #:wb [wb 100] #:wc [wc 100]
              #:G [gap 100] #:H [h 60] #:M [m 100] #:edge [edge Ar])
  (define x1 (+ m (/ wb 2)))
  (define x2 (+ m wb gap (/ wc 2)))
  (CD (+ m wb gap wc m) (+ h 40)
      `((a . ,(N (/ (+ x1 x2) 2) 20 a #:w wa))
        (b . ,(N x1 (+ 20 h) b #:w wb)) (c . ,(N x2 (+ 20 h) c #:w wc)))
      (edge 'a 'b left #:side 1) (edge 'a 'c right) (edge 'b 'c bottom #:side 1)))
(define (Dsc . a*) (apply appl $D:script a*))
(define $DXeb (Dsc $X $e $base))
(define (xD x) (_ x $D:script))
(define (xE x) (_ x $E:script))
(define $Ecov (_ $E:script $S1))
(define $0_cE (xE $0))
(define $evb (_ $ev:sf $base))
(define $dotS (_ (Mo "&middot;") $S1))
(define-infix*
  (&dS $dotS))
;the descent-data square for a family A with equivalence alpha
(define (SqA X e alpha)
  (Square X (app $A $base) X (app $A $base) alpha e (TrP $A $loop) alpha
          #:wa 20 #:wb 60 #:wc 20 #:wd 60 #:G 70 #:edge Ar))
(define $PiP (Pi (Ty $x $S1) (app $P $x)))
(define (SigTr y) (Sigma (Ty y (app $P $base)) (&= (TrP $P $loop y) y)))
(define hott_rijke_p14
  (list
   (H2 "第III部分 圆周" #:attr* '((id "part-3")))
   (P "经典拓扑学中许多熟悉的空间在同伦类型论中都有对应物. "
      "例如, 有表示球面, 射影空间以及许多其他CW复形的类型. "
      "这样的类型常常被构造为高阶归纳类型. "
      "对这类类型的研究引出了综合同伦论这一学科. "
      "在本书的最后, 我们通过把圆周引入为一个高阶归纳类型, "
      "为这个激动人心的新学科打开一扇小窗.")
   (P "我们已经见过许多归纳类型的例子. 它们由它们的(点)构造子规定, "
      "点构造子告诉我们如何构造它们的元素; 它们还有一个归纳原理, "
      "使我们可以构造它们上面的类型族的截面. 归纳类型是由它们的构造子自由生成的. "
      "高阶归纳类型不仅由它们的点构造子规定, 还由" (Em "路径构造子")
      "规定, 路径构造子是点构造子之间的identification. "
      "高阶归纳类型中路径构造子的存在, 使得规定它的归纳原理稍微复杂一些. "
      "对于普通的归纳类型, 归纳原理只考虑点构造子. "
      "然而, 当我们规定一个高阶归纳类型时, 我们还必须把路径构造子考虑进来. "
      "我们将在圆周这个例子中看到这是如何运作的.")
   (P "泛等性在高阶归纳类型的研究中占有突出的地位. "
      "特别地, 当我们想要刻画一个高阶归纳类型的相等类型时, "
      "我们将不得不用归纳原理在这个高阶归纳类型上构造一个类型族. "
      "高阶归纳类型上的任何类型族都必须与路径构造子相容, "
      "而这正是泛等性发挥作用的地方. "
      "用泛等公理在高阶归纳类型上构造的类型族的首要例子, 是圆周的万有覆叠. "
      "我们将看到如何用泛等公理构造万有覆叠, "
      "以及如何用万有覆叠在群的类型中构造著名的identification"
      (MB (&= (app $pi_1 $S1) $ZZ) ",")
      "它断言圆周的基本群是整数群.")
   ;chapter 21
   (H2. "圆周" #:id "ch-21")
   (H3. "圆周的归纳原理" #:id "sec-21.1")
   (P (Em "圆周") "被规定为一个高阶归纳类型" $S1 ", 它配备有"
      (MB (Decls (list $base $S1)
                 (list $loop (&= $base $base)))))
   (P "就像对于普通的归纳类型一样, 高阶归纳类型的归纳原理为我们提供了"
      "构造依赖类型的截面的方式. 然而, 我们需要在归纳原理中把"
      (Em "路径构造子") $loop "考虑进来.")
   (P "圆周的归纳原理告诉我们如何定义" $S1 "上任意类型族" $P "的截面"
      (MB (Ty $f $PiP) ".")
      "为了看出圆周的归纳原理应当是什么, 我们从任意一个截面"
      (Ty $f $PiP) "出发, 看它如何作用于" $S1 "的构造子. 把" $f
      "应用于圆周的基点, 我们得到一个元素" (Ty $fb (app $P $base))
      ". 此外, 利用" (Ref "e-5.4.2") "中" $f
      "在路径上的依赖作用, 我们还得到类型" (app $P $base) "中的一个identification"
      (MB (Ty (Apd $f $loop) (&= (TrP $P $loop $fb) $fb)) ".")
      "换言之, 对于类型族的每个截面, 我们得到一个" (Em "生成元上的依赖作用") ".")
   ((Definition #:id "e-21.1.1")
    "设" $P "是圆周上的一个类型族. " (B "生成元上的依赖作用") "是映射"
    (MBN "21.1.1" (Ty $dgen_S (&-> (pare $PiP) (pare (SigTr $u)))))
    "它由" (&:= (app $dgen_S $f) (tu0 $fb (Apd $f $loop))) "给出.")
   (P "圆周的归纳原理断言, 为了构造一个截面" (Ty $f $PiP)
      ", 只需提供一个元素" (Ty $u (app $P $base)) "和一个identification"
      (MB (&= (TrP $P $loop $u) $u) ".")
      "更精确地说, 圆周的归纳原理表述如下:")
   ((Definition #:id "e-21.1.2")
    (B "圆周") "是一个类型" $S1 ", 它配备有"
    (MB (Decls (list $base $S1)
               (list $loop (&= $base $base))))
    "并且满足" (B "圆周的归纳原理") ", 它对" $S1 "上的每个类型族" $P
    "提供一个映射"
    (MB (Ty $ind_S (&-> (pare (SigTr $u)) (pare $PiP))) ",")
    "以及一个见证" $ind_S "是" $dgen_S "的截面的同伦"
    (MB (Ty $comp_S (&htpy (&circ $dgen_S $ind_S) $id)))
    "作为计算规则.")
   ((Remark #:id "e-21.1.3")
    "类型"
    (MB (SigTr $u))
    "中的identification " (&= (tu0 $u $p) (tu0 $u^ $p^))
    "的类型等价于由一个identification " (Ty $alpha (&= $u $u^))
    "和一个见证正方形"
    (Square (TrP $P $loop $u) (TrP $P $loop $u^) $u $u^
            (ApTr $P $alpha) $p $p^ $alpha
            #:wa 100 #:wb 100 #:wc 20 #:wd 20)
    "交换的identification " $beta "组成的序对" (tu0 $alpha $beta)
    "的类型. 因此, 由圆周的归纳原理可以推出, 对于任意"
    (Ty (tu0 $u $p) (SigTr $u)) ", 都有一个依赖函数"
    (Ty $f $PiP) ", 它配备有一个identification"
    (MB (Ty $alpha (&= $fb $u)) ",")
    "以及一个见证正方形"
    (Square (TrP $P $loop $fb) (TrP $P $loop $u) $fb $u
            (ApTr $P $alpha) (Apd $f $loop) $p $alpha
            #:wa 130 #:wb 100 #:wc 60 #:wd 20)
    "交换的identification " $beta ".")
   (H3. "圆周的(依赖)泛性质" #:id "sec-21.2")
   (P "现在我们用圆周的归纳原理来导出圆周的" (Em "依赖泛性质") "和"
      (Em "泛性质") ". 圆周的泛性质断言, 对于任意类型" $X ", 典范映射"
      (MB (&-> (@ (&-> $S1 $X)) (pare (Sigma (Ty $x $X) (&= $x $x)))))
      "是一个等价, 它由" (&\|-> $f (tu0 $fb (ApF $f $loop)))
      "给出. 类型" (Sigma (Ty $x $X) (&= $x $x)) "也被称为" $X "中的"
      (B "自由圈") "的类型. 换言之, 圆周的泛性质断言, 一个映射"
      (&-> $S1 $X) "与" $X "中的一个自由圈是一回事.")
   (P "类似地, 圆周的" (Em "依赖泛性质") "断言, 对于圆周上的任意类型族"
      $P ", 典范映射"
      (MB (Ty $dgen_S (&-> (pare $PiP) (pare (SigTr $y)))))
      "是一个等价, 它由" (&\|-> $f (tu0 $fb (Apd $f $loop)))
      "给出. 注意, 归纳原理已经断言了这个映射有一个截面. "
      "因此依赖泛性质是对它的改进, 它断言这个映射还有一个收缩.")
   ((Theorem #:id "e-21.2.1")
    (B "[圆周的依赖泛性质]") " 对于圆周上的任意类型族" $P ", 映射"
    (MB (Ty $dgen_S (&-> (pare $PiP) (pare (SigTr $y)))))
    "是一个等价, 它由" (&\|-> $f (tu0 $fb (Apd $f $loop))) "给出.")
   ((proof)
    "由圆周的归纳原理, 我们知道这个映射有一个截面, 即我们有"
    (MB (Decls (list $ind_S (&-> (pare (SigTr $y)) (pare $PiP)))
               (list $comp_S (&htpy (&circ $dgen_S $ind_S) $id))))
    "因此还需要构造一个同伦"
    (MB (&htpy (&circ $ind_S $dgen_S) $id) ".")
    "于是, 对于任意" (Ty $f $PiP) ", 我们的任务是构造一个identification"
    (MB (&= (app $ind_S (app $dgen_S $f)) $f) ".")
    "由函数外延性, 只需构造一个同伦"
    (MB (Pi (Ty $x $S1) (&= (app (app $ind_S (app $dgen_S $f)) $x) (app $f $x))) ".")
    "我们用以" (Ty $x $S1) "为指标的类型族"
    (&:= (app $E_gf $x) (&= (app $g $x) (app $f $x)))
    ", 通过圆周的归纳原理来进行, 其中" $g "是函数"
    (MB (&:= $g (app $ind_S (app $dgen_S $f))) ".")
    "因此, 只需构造"
    (MB (Decls (list $alpha (&= $gb $fb))
               (list $beta (&= (TrP $E_gf $loop $alpha) $alpha))))
    "对" $p "作路径归纳的论证给出"
    (MB (&-> (pare (&= (&cdot (Apd $g $p) $r) (&cdot (app (_ $ap (TrP $P $p)) $q) (Apd $f $p))))
             (pare (&= (TrP $E_gf $p $q) $r))) ",")
    "其中" (Ty (&cm $f $g) (Pi (Ty $x $X) (app $P $x))) "任意, "
    (Ty $p (&= $x $x^)) ", " (Ty $q (&= (app $g $x) (app $f $x))) "和"
    (Ty $r (&= (app $g $x^) (app $f $x^))) "也任意. "
    "因此, 只需构造一个identification " (Ty $alpha (&= $gb $fb))
    ", 它配备有一个见证正方形"
    (Square (TrP $P $loop $gb) (TrP $P $loop $fb) $gb $fb
            (ApTr $P $alpha) (Apd $g $loop) (Apd $f $loop) $alpha
            #:wa 130 #:wb 130 #:wc 60 #:wd 60)
    "交换的identification " $beta ". 注意, 由" (Ref "e-21.1.3")
    ", 我们恰好从圆周的计算规则得到这样一个序对" (tu0 $alpha $beta) ".")
   (P "作为推论, 我们得到由圆周的归纳原理定义的依赖函数的如下唯一性原理.")
   ((Corollary #:id "e-21.2.2")
    "考虑圆周上的一个类型族" $P ", 并设"
    (MB (Decls (list $y (app $P $base))
               (list $p (&= (TrP $P $loop $y) $y))))
    "那么, 配备有一个identification"
    (MB (Ty $alpha (&= $fb $y)))
    "以及一个见证正方形"
    (Square (TrP $P $loop $fb) (TrP $P $loop $y) $fb $y
            (ApTr $P $alpha) (Apd $f $loop) $p $alpha
            #:wa 130 #:wb 100 #:wc 60 #:wd 20)
    "交换的identification " $beta "的函数" (Ty $f $PiP) "的类型是可缩的.")
   (P "现在我们用依赖泛性质来导出圆周的普通泛性质. "
      "人们很想说它是一个直接的推论, 但我们需要处理依赖泛性质中出现的传送.")
   ((Theorem #:id "e-21.2.3")
    (B "[圆周的泛性质]") " 对于每个类型" $X ", " (B "生成元上的作用")
    (MB (Ty $gen_S (&-> (@ (&-> $S1 $X)) (Sigma (Ty $x $X) (&= $x $x)))))
    "是一个等价, 它由" (&\|-> $f (tu0 $fb (ApF $f $loop))) "给出.")
   ((proof)
    "我们通过构造一个交换三角形"
    (VTri (@ (&-> $S1 $X))
          (pare (Sigma (Ty $x $X) (&= $x $x)))
          (pare (Sigma (Ty $x $X) (&= (TrP $const_X $loop $x) $x)))
          $gen_S $dgen_S $simeq
          #:wa 70 #:wb 120 #:wc 230 #:G 80)
    "来证明这个断言, 其中底边的映射是一个等价. 的确, 一旦有了这样一个三角形, "
    "我们就可以利用" (Ref "e-21.2.1") "中" $dgen_S "是等价这一事实, 推出"
    $gen_S "是一个等价."
    (Br)
    "为了构造底边的映射, 我们首先注意到, 对于类型" $A "上的任意常值类型族"
    $const_B ", " $A "中的任意" (Ty $p (&= $a $a^)) ", 以及任意" (Ty $b $B)
    ", 都有一个identification"
    (MB (Ty (appl (_ $tr-const $B) $p $b) (&= (TrP $const_B $p $b) $b)) ".")
    "这个identification很容易通过对" $p "作路径归纳构造出来. "
    "现在我们把底边的映射构造为一个映射族在全空间上诱导的映射, 这个映射族以"
    (Ty $x $X) "为指标, 由"
    (MB (&\|-> $l (&cdot (appl (_ $tr-const $X) $loop $x) $l)))
    "给出. 由于与一条路径连接是一个等价, 由"
    (Ref "e-11.1.3") "可知全空间上诱导的映射确实是一个等价."
    (Br)
    "为了证明这个三角形交换, 只需对任意" (Ty $f (&-> $S1 $X))
    "构造一个见证三角形"
    (Tri (TrP $const_X $loop $fb) $fb $fb
         (appl (_ $tr-const $X) $loop $fb) (Apd $f $loop) (ApF $f $loop)
         #:wa 170 #:wb 60 #:wc 60 #:G 200)
    "交换的identification. 这同样可以由一般的考虑得到: 对于任意"
    (Ty $f (&-> $A $B)) "以及" $A "中的任意" (Ty $p (&= $a $a^)) ", 三角形"
    (Tri (TrP $const_B $p (app $f $a)) (app $f $a) (app $f $a^)
         (appl (_ $tr-const $B) $p (app $f $a)) (Apd $f $p) (ApF $f $p)
         #:wa 150 #:wb 40 #:wc 40 #:G 200)
    "由对" $p "的路径归纳可知是交换的.")
   ((Corollary #:id "e-21.2.4")
    "对于类型" $X "中的任意圈" (Ty $l (&= $x $x)) ", 配备有一个identification"
    (MB (Ty $alpha (&= $fb $x)))
    "以及一个见证正方形"
    (Square $fb $x $fb $x $alpha (ApF $f $loop) $l $alpha
            #:wa 60 #:wb 20 #:wc 60 #:wd 20 #:G 60)
    "交换的identification " $beta "的映射" (Ty $f (&-> $S1 $X)) "的类型是可缩的.")
   (H3. "圆周上的乘法" #:id "sec-21.3")
   (P "在经典数学中, 圆周出现的一种方式是作为到原点距离为" $1
      "的复数的集合. 一个初等的事实是, 对于任意两个复数"
      (&in (&cm $x $y) $CC) ", 有" (&= (&abs (&i* $x $y)) (&i* (&abs $x) (&abs $y)))
      ", 所以当我们把两个都位于单位圆上的复数相乘时, 结果也位于单位圆上. "
      "这个运算给经典的圆周赋予了一个群结构.")
   (P "这提示我们, 也应当可以在高阶归纳类型" $S1 "上构造一个乘法. "
      "更精确地说, 我们将给" $S1 "配备一个" (Em "H-空间结构")
      ", 而在习题中你将被要求证明这个乘法结构是结合的, 交换的, 并且有逆.")
   ((Definition #:id "e-21.3.1")
    "考虑一个以" $pt "为基点的带点类型" $A ". " (tu0 $A $pt) "上的一个"
    (B "H-空间结构") "由一个满足以下" (B "相干的单位律") "的二元运算"
    (Ty $mu (&-> $A (@ (&-> $A $A)))) "组成:"
    (MB (Decls (list (app (_ $left-unit $mu) $y) (&= (Mu $pt $y) $y))
               (list (app (_ $right-unit $mu) $x) (&= (Mu $x $pt) $x))
               (list (_ $coh-unit $mu) (&= (app (_ $left-unit $mu) $pt)
                                           (app (_ $right-unit $mu) $pt)))))
    "一个" (B "H-空间") "是一个配备有H-空间结构的带点类型.")
   ((Remark #:id "e-21.3.2")
    "H-空间结构的资料可以等价地描述为一个保持基点的映射族"
    (MB (Ty $mu (Pi (Ty $x $A) (Sigma (Ty $f (&-> $A $A)) (&= (app $f $pt) $x)))))
    "以及一个identification " (&= (_ $mu $pt) (tu0 $id $refl))
    ". 资料" (&= (Mu $a $pt) $a) "对应于" $mu "的右单位律, 而资料"
    (&= (_ $mu $pt) (tu0 $id $refl))
    "把左单位律和相干性合并为单独一个identification."
    (Br)
    "注意, 对于" $A "中的任意identification " (Ty $alpha (&= $x $y))
    "以及两个保持基点的函数" (Ty (tu0 $f $p) (Sigma (Ty $f (&-> $A $A)) (&= (app $f $pt) $x)))
    "和" (Ty (tu0 $g $q) (Sigma (Ty $f (&-> $A $A)) (&= (app $f $pt) $y)))
    ", 我们有"
    (MB (Ty $tau (&-> (pare (Sigma (Ty $H (&htpy $f $g)) (&= (&cdot $p $alpha) (&cdot (app $H $pt) $q))))
                      (&= (appl $trp $alpha (tu0 $f $p)) (tu0 $g $q)))))
    "这个函数很容易通过对" $alpha "作identification消去构造出来. "
    "我们将在构造圆周上的H-空间结构时用到它.")
   ((Theorem #:id "e-21.3.3")
    "圆周上有一个H-空间结构"
    (MB (Decls (list $mul_S (&-> $S1 (@ (&-> $S1 $S1))))
               (list $left-unit_S (Pi (Ty $y $S1) (&= (Mul $base $y) $y)))
               (list $right-unit_S (Pi (Ty $x $S1) (&= (Mul $x $base) $x)))
               (list $coh-unit_S (&= (app $left-unit_S $base) (app $right-unit_S $base))))))
   ((Construction)
    "由" (Ref "e-21.3.2") ", 只需构造一个依赖函数"
    (MB (Ty $mu (Pi (Ty $x $S1) (Sigma (Ty $f (&-> $S1 $S1)) (&= $fb $x)))))
    "使得" (&= (app $mu $base) (tu0 $id $refl))
    ". 这为我们提供了一条有用的捷径, 因为这个identification将由圆周的归纳原理的计算规则得到."
    (Br)
    "设" $P "是由" (&:= (app $P $x) (Sigma (Ty $f (&-> $S1 $S1)) (&= $fb $x)))
    "给出的类型族. 由圆周的依赖泛性质, 存在唯一的"
    (MB (Ty $mu (Pi (Ty $x $S1) (Sigma (Ty $f (&-> $S1 $S1)) (&= $fb $x)))))
    "配备有一个identification " (Ty $alpha (&= (app $mu $base) (tu0 $id $refl)))
    "以及一个见证正方形"
    (Square (TrP $P $loop (app $mu $base)) (TrP $P $loop (tu0 $id $refl))
            (app $mu $base) (tu0 $id $refl)
            (ApTr $P $alpha) (Apd $mu $loop) (appl $tau $H $r) $alpha
            #:wa 130 #:wb 130 #:wc 60 #:wd 60)
    "交换的identification. 在这个正方形中, " $tau "是" (Ref "e-21.3.2")
    "中的函数, 而同伦" (Ty $H (&htpy $id $id)) "以及它所配备的identification "
    (Ty $r (&= $loop (&cdot (app $H $base) $refl))) "还有待定义."
    (Br)
    "我们对由"
    (MB (&:= (app $E_idid $x) (@ (&= $x $x))))
    "给出的类型族" $E_idid "使用圆周的依赖泛性质, 把" $H
    "定义为配备有一个identification"
    (MB (Ty $alpha (&= (app $H $base) $loop)))
    "以及一个见证正方形"
    (Square (TrP $E_idid $loop (app $H $base)) (TrP $E_idid $loop $loop)
            (app $H $base) $loop
            (ApTr $E_idid $alpha) (Apd $H $loop) $gamma $alpha
            #:wa 170 #:wb 150 #:wc 60 #:wd 40 #:G 160)
    "交换的identification " $beta "的唯一同伦. 现在还需要定义上面正方形中的路径"
    (Ty $gamma (&= (TrP $E_idid $loop $loop) $loop))
    ". 为此, 我们首先注意到, 一个简单的路径归纳论证给出一个函数"
    (MB (&-> (pare (&= (&cdot $p $r) (&cdot $q $p))) (pare (&= (TrP $E_idid $p $q) $r))) ",")
    "其中" (Ty $p (&= $base $x)) ", " (Ty $q (&= $base $base)) "和"
    (Ty $r (&= $x $x)) "任意. 特别地, 我们有一个函数"
    (MB (&-> (pare (&= (&cdot $loop $loop) (&cdot $loop $loop)))
             (pare (&= (TrP $E_idid $loop $loop) $loop))) ".")
    "现在我们把这个函数应用于" (_ $refl (&cdot $loop $loop))
    ", 就得到所需的identification"
    (MB (Ty $gamma (&= (TrP $E_idid $loop $loop) $loop)) "."))
   ((Remark #:id "e-21.3.4")
    "对于下面的某些习题, 知道以下事实可能是有用的: 二元运算" $mul_S
    "是配备有一个identification"
    (MB (Ty $base-mul_S (&= (app $mul_S $base) $id)))
    "以及一个见证正方形"
    (Square (app $mul_S $base) $id (app $mul_S $base) $id
            $base-mul_S (ApF $mul_S $loop) (app $eq-htpy $H) $base-mul_S
            #:wa 80 #:wb 20 #:wc 80 #:wd 20 #:G 110)
    "交换的identification " $loop-mul_S "的唯一映射"
    (&-> $S1 (@ (&-> $S1 $S1))) ", 其中同伦" (Ty $H (&htpy $id $id))
    "就是在" (Ref "e-21.3.3") "中构造的那个.")
   (H3 "习题")
   ((Ex "21.1")
    (Enum "a"
          (Li "证明对于任意类型" $X "和任意" (Ty $x $X) ", 映射"
              (MB (Ty (appl $ind_S $x $refl_x) (&-> $S1 $X)))
              "同伦于常值映射" (_ $const $x) ".")
          (Li "证明"
              (MB (Ty (appl $ind_S $base $loop) (&-> $S1 $S1)))
              "同伦于恒等函数.")
          (Li "考虑一个映射" (Ty $f (&-> $X $Y)) "以及" $X "中的一个自由圈"
              (tu0 $x $l) ". 构造一个同伦"
              (MB (&htpy (appl $ind_S (app $f $x) (ApF $f $l))
                         (&circ $f (appl $ind_S $x $l))) "."))))
   ((Ex "21.2")
    (Enum "a"
          (Li "证明圆周是连通的.")
          (Li "设" (Ty $P (&-> $S1 $Prop)) "是圆周上的一个命题族. 证明"
              (MB (&-> (app $P $base) $PiP) "."))
          (Li "证明任何嵌入" (Ty $m (&-> $S1 $S1)) "都是一个等价.")
          (Li "证明对于任何嵌入" (Ty $m (&-> $X $S1)) ", 都有一个命题" $P
              "和一个等价" (Ty $e (&simeq $X (&c* $S1 $P))) ", 使得三角形"
              (Tri $X (&c* $S1 $P) $S1 $e $m $pr_1
                   #:wa 20 #:wb 50 #:wc 20 #:G 60 #:edge Ar)
              "交换. 换言之, 圆周中的所有嵌入都具有" (&-> (&c* $S1 $P) $S1)
              "的形式.")))
   ((Ex "21.3")
    (Enum "a"
          (Li "证明对于任意" (Ty $x $S1) ", 函数"
              (MB (split16 (appl $mul_S $x $--) (Txt "和") (appl $mul_S $-- $x)))
              "都是等价.")
          (Li "证明函数"
              (MB (Ty $mul_S (&-> $S1 (@ (&-> $S1 $S1)))))
              "是一个嵌入.")))
   ((Ex "21.4")
    (Enum "a"
          (Li "证明类型" $X "是集合当且仅当映射"
              (MB (Ty (Lam $x (Lam $t $x)) (&-> $X (@ (&-> $S1 $X)))))
              "是一个等价.")
          (Li "证明类型" $X "是集合当且仅当映射"
              (MB (Ty (Lam $f $fb) (&-> (@ (&-> $S1 $X)) $X)))
              "是一个等价.")))
   ((Ex "21.5")
    "证明圆周上的乘法运算是结合的和交换的, 即对于每个" (Ty (&cm $x $y $z) $S1)
    "构造identification"
    (MB (Lines (&= (Mul (Mul $x $y) $z) (Mul $x (Mul $y $z)))
               (&= (Mul $x $y) (Mul $y $x)))))
   ((Ex "21.6")
    "证明配备有乘法运算" $mul_S "的圆周是一个Abel群, 即构造一个逆运算"
    (MB (Ty $inv_S (&-> $S1 $S1)))
    "并构造identification"
    (MB (Decls (list $left-inv_S (&= (Mul (Inv_S $x) $x) $base))
               (list $right-inv_S (&= (Mul $x (Inv_S $x)) $base))))
    "此外, 证明正方形"
    (Square (Inv_S $base) (Mul $base (Inv_S $base))
            (Mul (Inv_S $base) $base) $base
            #f #f #f #f
            #:wa 70 #:wb 140 #:wc 140 #:wd 30 #:G 60)
    "交换.")
   ((Ex "21.7")
    "证明对于任何乘法运算"
    (MB (Ty $mu (&-> $S1 (@ (&-> $S1 $S1)))))
    "只要它满足条件: 对于任意" (Ty $x $S1) ", " (appl $mu $x $--) "和" (appl $mu $-- $x)
    "都是等价, 就有一个元素" (Ty $e $S1) "使得对于每个" (Ty (&cm $x $y) $S1) "有"
    (MB (&= (Mu $x $y) (Mul $x (Mul $ebar $y))) ",")
    "其中" (&:= $ebar (app $inv_S $e)) "是" $e "在" $S1 "上的复共轭.")
   ((Ex "21.8")
    "考虑一个带点类型" (tu0 $A $pt) ", 它配备有一个" (B "非相干的H-空间结构")
    (tu0 $mu $H $K) ", 这个结构由一个二元运算" (Ty $mu (&-> $A (@ (&-> $A $A))))
    "和同伦"
    (MB (Decls (list $H (Pi (Ty $y $A) (&= (Mu $pt $y) $y)))
               (list $K (Pi (Ty $x $A) (&= (Mu $x $pt) $x)))))
    "组成. 证明同伦" $K "可以被调整为一个新的同伦"
    (Ty $K^ (Pi (Ty $x $A) (&= (Mu $x $pt) $x))) ", 使得"
    (MB (&= (app $H $pt) (app $K^ $pt)))
    "成立. 换言之, 任何非相干的H-空间结构都可以被改进为一个具有相同底层二元运算的H-空间结构. "
    "提示: 从" (Ref "e-10.4.5") "中汲取一些灵感, 在那里, "
    "为了得到相干可逆性, 我们调整了映射的可逆性中的一个同伦.")
   ;chapter 22
   (H2. "圆周的万有覆叠" #:id "ch-22")
   (P "在本章中, 我们用泛等公理构造圆周的" (Em "万有覆叠") ", 并证明圆周的圈空间等价于" $ZZ
      ". 圆周的万有覆叠是圆周上的一个集合族, 它的全空间是可缩的. "
      "在经典数学中, 万有覆叠被描述为一个把实直线绕在圆周上的映射" (&-> $RR $S1)
      ". 在同伦类型论中, 万有覆叠被构造为一个映到由所有集合构成的泛等类型中的映射"
      (&-> $S1 $Set) ", 而我们将用圆周的依赖泛性质证明它的全空间是可缩的.")
   (H3. "圆周的万有覆叠" #:id "sec-22.1")
   (P $S1 "上的小类型族的类型就是函数类型" (&-> $S1 $Universe)
      ". 因此, 我们可以用圆周的泛性质来构造圆周上的类型族.")
   (P "由泛性质, " $S1 "上的" $Universe "-小类型族可以等价地描述为由一个类型"
      (Ty $X $Universe) "和一个identification " (Ty $p (&= $X $X))
      "组成的序对" (tu0 $X $p) ". 泛等公理推出映射"
      (MB (Ty (_ $eq-equiv (&cm $X $X)) (&-> (@ (&simeq $X $X)) (@ (&= $X $X)))))
      "是一个等价. 因此, 圆周上的类型族可以等价地描述为由一个类型" $X
      "和一个等价" (Ty $e (&simeq $X $X)) "组成的序对" (tu0 $X $e) ". 类型"
      (Sigma (Ty $X $Universe) (&simeq $X $X)) "也被称为圆周的"
      (B "下降数据") "的类型.")
   ((Definition #:id "e-22.1.1")
    "考虑一个类型" $X "和一个等价" (Ty $e (&simeq $X $X))
    ". 我们将构造一个依赖类型" (Ty (Dsc $X $e) (&-> $S1 $Universe))
    ", 它配备有一个等价" (Ty (&\|-> $x (xD $x)) (&simeq $X $DXeb))
    ", 使得正方形"
    (Square $X $DXeb $X $DXeb
            $simeq $e (TrP (Dsc $X $e) $loop) $simeq
            #:wa 20 #:wb 110 #:wc 20 #:wd 110 #:edge Ar)
    "交换. 我们把这个等价的逆记作" (&\|-> $d (_ $d $X)) ", 于是关系"
    (MB (Tab "left left" #:attr* '((columnspacing "3em"))
             (list (&= (_ (@ (xD $x)) $X) $x)
                   (&= (@ (xD (app $e $x))) (TrP (Dsc $X $e) $loop (xD $x))))
             (list (&= (xD (@ (_ $d $X))) $d)
                   (&= (_ (@ (app (_ $trp (Dsc $X $e)) $d)) $X) (app $e (_ $d $X))))))
    "成立.")
   ((Construction)
    "一个简单的路径归纳论证表明, 对于每个依赖类型" (Ty $P (&-> $S1 $Universe)) ", 有"
    (MB (&= (app $equiv-eq (app (_ $ap $P) $loop)) (TrP $P $loop)) ".")
    "因此我们看到三角形"
    (VTri (@ (&-> $S1 $Universe))
          (Sigma (Ty $X $Universe) (&= $X $X))
          (Sigma (Ty $X $Universe) (&simeq $X $X))
          $gen_S $desc_S (app $tot (Lam $X (_ $equiv-eq (&cm $X $X))))
          #:wa 70 #:wb 100 #:wc 100 #:G 170)
    "交换, 其中映射" $desc_S "由" (&\|-> $P (tu0 (app $P $base) (TrP $P $loop)))
    "给出, 而由泛等公理和" (Ref "e-11.1.3") ", 底边的映射是一个等价. 由于由"
    (Ref "e-21.2.3") "可知" $gen_S "是一个等价, 现在由3-for-2性质可知" $desc_S
    "是一个等价. 这意味着对于每个类型" $X "和每个" (Ty $e (&simeq $X $X))
    ", 都有一个类型族" (Ty (Dsc $X $e) (&-> $S1 $Universe)) ", 它配备有一个identification"
    (MB (&= (tu0 $DXeb (TrP (Dsc $X $e) $loop)) (tu0 $X $e)) ".")
    "为方便起见, 我们把这个identification取逆. 现在我们注意到, "
    (Sigma (Ty $X $Universe) (&simeq $X $X)) "中的identification的类型可以刻画为"
    (MB (&simeq (@ (&= (tu0 $X $e) (tu0 $X^ $e^)))
                (Sigma (Ty $alpha (&simeq $X $X^)) (&htpy (&circ $e^ $alpha) (&circ $alpha $e)))) ".")
    "{译注: 原文此处右边写作" (&htpy (&circ $e^ $alpha) (&circ $alpha $e^))
    ", 应为笔误.} 这推出我们得到一个等价" (Ty (&\|-> $x (xD $x)) (&simeq $X $DXeb))
    " {译注: 原文此处把" $D:script "写成了" $D ".}, 使得正方形"
    (Square $X $DXeb $X $DXeb
            (&\|-> $x (xD $x)) $e (TrP (Dsc $X $e) $loop) (&\|-> $x (xD $x))
            #:wa 20 #:wb 110 #:wc 20 #:wd 110 #:edge Ar)
    "交换.")
   (P "回忆" (Ref "e-9.2.5") ", 后继函数" (Ty $succ_Z (&-> $ZZ $ZZ))
      "是一个等价. 它的逆是在" (ExRef "4.1" " (a)") "中定义的前驱函数.")
   ((Definition #:id "e-22.1.2")
    "圆周的" (B "万有覆叠") "通过" (Ref "e-22.1.1") "定义为唯一的依赖类型"
    (MB (Ty (&:= $Ecov (Dsc $ZZ $succ_Z)) (&-> $S1 $Universe)) ",")
    "它配备有一个等价" (Ty (&\|-> $x (xE $x)) (&-> $ZZ (app $Ecov $base)))
    "以及一个见证正方形"
    (Square $ZZ (app $Ecov $base) $ZZ (app $Ecov $base)
            (&\|-> $x (xE $x)) $succ_Z (TrP $Ecov $loop) (&\|-> $x (xE $x))
            #:wa 20 #:wb 80 #:wc 20 #:wd 80 #:edge Ar)
    "交换的同伦. 我们偶尔会把" (&\|-> $x (xE $x)) "的逆记作"
    (&\|-> $y (_ $y $ZZ)) ".")
   (P "万有覆叠的图景是圆周上的一条螺旋线. 这幅图景来自" $loop
      "在全空间中的路径提升. 在螺旋线的全空间中连接" $k "与" (&+ $k $1)
      "的螺旋线段, 在下面的引理中构造.")
   ((Lemma #:id "e-22.1.3")
    "对于任意" (Ty $k $ZZ) ", 在全空间" (Sigma (Ty $t $S1) (app $E:script $t))
    "中有一个identification"
    (MB (Ty (_ $segment-helix $k) (&= (tu0 $base (xE $k)) (tu0 $base (xE (app $succ_Z $k))))) "."))
   ((proof)
    "由" (Ref "e-9.3.4") ", 只需证明"
    (MB (Pi (Ty $k $ZZ) (Sigma (Ty $alpha (&= $base $base))
                               (&= (TrP $E:script $alpha (xE $k)) (xE (app $succ_Z $k))))) ".")
    "我们直接取" (&:= $alpha $loop) ". 那么由" $E:script
    "的定义中提供的交换正方形, 我们有" (&= (TrP $E:script $alpha (xE $k)) (xE (app $succ_Z $k))) ".")
   (H3. "使用下降数据" #:id "sec-22.2")
   (P "等价"
      (MB (&simeq (@ (&-> $S1 $Universe)) (Sigma (Ty $X $Universe) (&simeq $X $X))))
      "给出: 对于圆周上的任意类型族" $A ", 配备有一个等价" (Ty $alpha (&simeq $X (app $A $base)))
      "和一个见证正方形"
      (SqA $X $e $alpha)
      "交换的同伦" $H "的下降数据" (tu0 $X $e)
      "的类型是可缩的. 在本节余下的部分中, 我们研究配备有这样的下降数据的圆周上的任意类型族, "
      "这将使我们处于一个有利的位置来证明关于圆周的万有覆叠的事情.")
   ((Proposition #:id "e-22.2.1")
    "考虑圆周上的一个类型族" $A ", 并考虑配备有一个等价" (Ty $alpha (&simeq $X (app $A $base)))
    "和一个见证正方形"
    (SqA $X $e $alpha)
    "交换的同伦的下降数据" (tu0 $X $e) ". 此外, 考虑两个元素" (Ty (&cm $x $y) $X)
    ". 那么我们有一个等价"
    (MB (Ty $abar (&simeq (@ (&= (app $e $x) $y))
                          (@ (&= (TrP $A $loop (app $alpha $x)) (app $alpha $y))))) "."))
   ((proof)
    "注意, 正方形的交换性推出"
    (MB (&= (TrP $A $loop (app $alpha $x)) (app $alpha (app $e $x))) ".")
    "因此由" (Ref "e-11.2.2") ", 只需证明全空间"
    (MB (Sigma (Ty $y $X) (&= (TrP $A $loop (app $alpha $x)) (app $alpha $y))))
    "是可缩的. 这个类型等价于" (app (_ $fib $alpha) (TrP $A $loop (app $alpha $x)))
    ", 而由于" $alpha "是一个等价, 它是可缩的.")
   (P "在下面的命题中我们证明, 配备有下降数据" (tu0 $X $e) "的类型族" $A
      "的截面可以等价地描述为" (Ty $e (&simeq $X $X)) "的不动点.")
   ((Proposition #:id "e-22.2.2")
    "考虑圆周上的一个类型族" $A ", 以及配备有一个等价" (Ty $alpha (&simeq $X (app $A $base)))
    "和一个见证正方形"
    (SqA $X $e $alpha)
    "交换的同伦的下降数据" (tu0 $X $e) ". 那么有一个交换正方形"
    (Square (Pi (Ty $t $S1) (app $A $t)) (Sigma (Ty $x $X) (&= (app $e $x) $x))
            (app $A $base) $X
            #f $evb $pr_1 (Inv $alpha)
            #:wa 90 #:wb 110 #:wc 60 #:wd 20 #:edge Ar)
    "其中顶边的映射是一个等价.")
   ((proof)
    "由圆周的依赖泛性质, 我们有一个等价"
    (MB (&simeq (pare (Pi (Ty $t $S1) (app $A $t)))
                (Sigma (Ty $x (app $A $base)) (&= (TrP $A $loop $x) $x))) ".")
    "这个等价可以放进一个交换三角形"
    (VTri (Pi (Ty $t $S1) (app $A $t))
          (Sigma (Ty $x $X) (&= (app $e $x) $x))
          (Sigma (Ty $x (app $A $base)) (&= (TrP $A $loop $x) $x))
          #f $dgen_S (app (_ $tot $alpha) $abar)
          #:wa 70 #:wb 110 #:wc 190 #:G 80)
    "中, 其中左边的映射由"
    (&\|-> $s (tu0 (app (Inv $alpha) (app $s $base)) (app (Inv $abar) (Apd $s $loop))))
    "给出. 底边的映射和右边的映射都是等价, 所以由等价的3-for-2性质可知左边的映射是一个等价.")
   (P "下面的推论可以用来比较圆周上的类型族. 特别地, "
      "我们将用它来比较圆周的相等类型与万有覆叠.")
   ((Corollary #:id "e-22.2.3")
    "考虑圆周上的两个类型族" $A "和" $B ", 它们分别配备有下降数据" (tu0 $X $e) "和"
    (tu0 $Y $f) ", 等价" (Ty $alpha (&simeq $X (app $A $base))) "和"
    (Ty $beta (&simeq $Y (app $B $base))) ", 以及分别见证正方形"
    (CD 660 134
        `((a . ,(N 130 32 $X #:w 20)) (b . ,(N 270 32 (app $A $base) #:w 60))
          (c . ,(N 130 102 $X #:w 20)) (d . ,(N 270 102 (app $A $base) #:w 60))
          (a2 . ,(N 420 32 $Y #:w 20)) (b2 . ,(N 560 32 (app $B $base) #:w 60))
          (c2 . ,(N 420 102 $Y #:w 20)) (d2 . ,(N 560 102 (app $B $base) #:w 60)))
        (Ar 'a 'b $alpha) (Ar 'a 'c $e #:side 1) (Ar 'b 'd (TrP $A $loop)) (Ar 'c 'd $alpha #:side 1)
        (Ar 'a2 'b2 $beta) (Ar 'a2 'c2 $f #:side 1) (Ar 'b2 'd2 (TrP $B $loop)) (Ar 'c2 'd2 $beta #:side 1))
    "交换的同伦" $H "和" $K ". 那么有一个交换正方形"
    (Square (pare (Pi (Ty $t $S1) (&-> (app $A $t) (app $B $t))))
            (Sigma (Ty $h (&-> $X $Y)) (&htpy (&circ $h $e) (&circ $f $h)))
            (@ (&-> (app $A $base) (app $B $base))) (@ (&-> $X $Y))
            #f $evb $pr_1 (&\|-> $h (&circ (Inv $beta) $h $alpha))
            #:wa 180 #:wb 170 #:wc 150 #:wd 50 #:G 140 #:edge Ar)
    "其中顶边的映射是一个等价.")
   ((proof)
    "一旦我们注意到" (tu0 (^ $Y $X) (Lam $h (&circ $f $h (Inv $e))))
    "是以" (Ty $t $S1) "为指标的类型族" (@ (&-> (app $A $t) (app $B $t)))
    "的下降数据, 这个断言就得证了. 的确, 我们有等价"
    (Ty (&\|-> $h (&circ $beta $h (Inv $alpha))) (&simeq (^ $Y $X) (^ (app $B $base) (app $A $base))))
    ", 它使得正方形"
    (Square (^ $Y $X) (^ (app $B $base) (app $A $base)) (^ $Y $X) (^ (app $B $base) (app $A $base))
            (&\|-> $h (&circ $beta $h (Inv $alpha)))
            (&\|-> $h (&circ $f $h (Inv $e)))
            (TrP (&\|-> $t (&-> (app $A $t) (app $B $t))) $loop)
            (&\|-> $h (&circ $beta $h (Inv $alpha)))
            #:wa 30 #:wb 100 #:wc 30 #:wd 100 #:G 130 #:M 160 #:edge Ar)
    "交换.")
   ((Corollary #:id "e-22.2.4")
    "考虑圆周上的一个类型族" $A ", 以及配备有一个等价" (Ty $alpha (&simeq $X (app $A $base)))
    "和一个见证正方形"
    (SqA $X $e $alpha)
    "交换的同伦的下降数据" (tu0 $X $e) ". 那么有一个交换正方形"
    (Square (pare (Pi (Ty $t $S1) (&-> (app $Ecov $t) (app $A $t))))
            (Sigma (Ty $h (&-> $ZZ $X)) (&htpy (&circ $h $succ_Z) (&circ $e $h)))
            (@ (&-> (app $Ecov $base) (app $A $base))) (@ (&-> $ZZ $X))
            #f $evb $pr_1 (&\|-> $h (&circ (Inv $alpha) $h (@ (&\|-> $k (xE $k)))))
            #:wa 180 #:wb 200 #:wc 150 #:wd 50 #:G 170 #:edge Ar)
    "其中顶边的映射是一个等价.")
   (P "换言之, 以" (Ty $t $S1) "为指标的映射族" (&-> (app $Ecov $t) (app $A $t))
      "可以等价地描述为一个使得正方形"
      (Square $ZZ $X $ZZ $X $h $succ_Z $e $h
              #:wa 20 #:wb 20 #:wc 20 #:wd 20 #:G 70 #:edge Ar)
      "交换的映射" (Ty $h (&-> $ZZ $X)) ". 现在是时候证明整数的泛性质了.")
   (H3. "整数的(依赖)泛性质" #:id "sec-22.3")
   (P "依赖泛性质精确地刻画了整数上的族的截面, 这里所说的族是指那些以" (Ty $k $ZZ)
      "为指标, 并且对所有" (Ty $k $ZZ) "配备有等价族"
      (&simeq (app $A $k) (app $A (&+ $k $1))) "的族" (app $A $k) ".")
   ((Lemma #:id "e-22.3.1")
    "设" $B "是" $ZZ "上的一个族, 它配备有一个元素" (Ty $b_0 (app $B $0))
    ", 并对每个" (Ty $k $ZZ) "配备有一个等价"
    (MB (Ty $e_k (&simeq (app $B $k) (app $B (app $succ_Z $k)))) ".")
    "那么有一个依赖函数" (Ty $f (Pi (Ty $k $ZZ) (app $B $k)))
    ", 它配备有identification " (&= (app $f $0) $b_0) "以及对任意" (Ty $k $ZZ) "的"
    (MB (&= (app $f (app $succ_Z $k)) (app $e_k (app $f $k))) "."))
   ((proof)
    "这个映射是用" (Ref "e-4.5.2") "中陈述的整数的归纳原理定义的. 首先我们取"
    (MB (Tab "right center left"
             (list (app $f $-1) $:= (app (_^ $e $-1 $-1) $b_0))
             (list (app $f $0) $:= $b_0)
             (list (app $f $1) $:= (app $e_0 $b_0))))
    "对于负整数上的归纳步骤, 我们使用"
    (MB (Ty (Lam $n (_^ $e (app $in-neg (app $succ_N $n)) $-1))
            (Pi (Ty $n $NN) (&-> (app $B (app $in-neg $n)) (app $B (app $in-neg (app $succ_N $n)))))) ".")
    "对于正整数上的归纳步骤, 我们使用"
    (MB (Ty (Lam $n (_ $e (app $in-pos $n)))
            (Pi (Ty $n $NN) (&-> (app $B (app $in-pos $n)) (app $B (app $in-pos (app $succ_N $n)))))) ".")
    "计算规则以直接的方式由" $ZZ "-归纳的计算规则以及" (Inv $e) "是" $e
    "的逆这一事实得到.")
   ((Example #:id "e-22.3.2")
    "对于任意类型" $A ", 我们从任意" (Ty $x $A) "和任意等价" (Ty $e (&simeq $A $A))
    "得到一个映射" (Ty $f (&-> $ZZ $A)) ", 使得" (&= (app $f $0) $x) ", 并且正方形"
    (Square $ZZ $A $ZZ $A $f $succ_Z $e $f
            #:wa 20 #:wb 20 #:wc 20 #:wd 20 #:G 70 #:edge Ar)
    "交换. 特别地, 如果对某个" (Ty $x $X) "取" (&:= $A (@ (&= $x $x)))
    ", 那么对于任意" (Ty $p (&= $x $x)) ", 我们有等价"
    (Ty (Lam $q (&cdot $p $q)) (&-> (@ (&= $x $x)) (@ (&= $x $x))))
    ". 这个等价诱导出一个映射"
    (MB (Ty (&\|-> $k (^ $p $k)) (&-> $ZZ (@ (&= $x $x)))) ",")
    "其中" (Ty $p (&= $x $x)) "任意. 这诱导出圆周上的" (B (Span $k "次映射"))
    (MB (Ty (app $deg $k) (&-> $S1 $S1)) ",")
    "其中" (Ty $k $ZZ) "任意, 见" (ExRef "22.2") ".")
   (P "在下面的命题中, 我们证明在" (Ref "e-22.3.1")
      "中构造的依赖函数是唯一的. 这就是" (B "整数的依赖泛性质") ".")
   ((Proposition #:id "e-22.3.3")
    "考虑一个类型族" (Ty $B (&-> $ZZ $Universe)) ", 它配备有" (Ty $b (app $B $0))
    "和一个等价族"
    (MB (Ty $e (Pi (Ty $k $ZZ) (&simeq (app $B $k) (app $B (app $succ_Z $k))))) ".")
    "那么类型"
    (MB (Sigma (Ty $f (Pi (Ty $k $ZZ) (app $B $k)))
               (&c* (@ (&= (app $f $0) $b))
                    (Pi (Ty $k $ZZ) (&= (app $f (app $succ_Z $k)) (app $e_k (app $f $k)))))))
    "是可缩的.")
   ((proof)
    "在" (Ref "e-22.3.1") "中我们已经构造了所断言的类型的一个元素. "
    "因此只需证明这个类型的任意两个元素之间都有identification. 注意, 类型"
    (&= (tu0 $f $p $H) (tu0 $f^ $p^ $H^)) "等价于由以下三者组成的三元组"
    (tu0 $K $alpha $beta) "的类型:"
    (MB (Decls (list $K (&htpy $f $f^))
               (list $alpha (&= (app $K $0) (&cdot $p (Inv (@ $p^)))))
               (list $beta (Pi (Ty $k $ZZ) (&= (app $K (app $succ_Z $k))
                                               (&cdot (@ (&cdot (app $H $k) (app (_ $ap $e_k) (app $K $k))))
                                                      (Inv (app $H^ $k))))))))
    "我们把" (Ref "e-22.3.1") "应用于由" (&:= (app $C $k) (&= (app $f $k) (app $f^ $k)))
    "给出的" $ZZ "上的族" $C ", 就得到这样一个三元组; 这个族配备有基点"
    (MB (Ty (&cdot $p (Inv (@ $p^))) (app $C $0)) ",")
    "以及由" (&\|-> $r (&cdot (@ (&cdot (app $H $k) (app (_ $ap $e_k) $r))) (Inv (app $H^ $k))))
    "给出的等价族"
    (MB (Pi (Ty $k $ZZ) (&simeq (app $C $k) (app $C (app $succ_Z $k)))) "."))
   (P (B "整数的泛性质") "是依赖泛性质的一个简单推论. 它的一种表述方式是: "
      $ZZ "是" (Em "配备有一个点和一个自同构的初始类型") ".")
   ((Corollary #:id "e-22.3.4")
    "对于任何配备有基点" (Ty $x_0 $X) "和自同构" (Ty $e (&simeq $X $X)) "的类型" $X ", 类型"
    (MB (Sigma (Ty $f (&-> $ZZ $X))
               (&c* (@ (&= (app $f $0) $x_0))
                    (@ (&htpy (@ (&circ $f $succ_Z)) (@ (&circ $e $f)))))))
    "是可缩的.")
   (P "利用等价是可缩映射这一事实, 我们可以把整数的依赖泛性质重新表述如下.")
   ((Theorem #:id "e-22.3.5")
    "对于" $ZZ "上任何配备有等价族"
    (MB (Ty $e (Pi (Ty $k $ZZ) (&simeq (app $A $k) (app $A (app $succ_Z $k))))))
    "的类型族" $A ", 由" (&\|-> (tu0 $f $H) (app $f $0)) "给出的映射"
    (MB (Ty (_ $ev:sf $0)
            (&-> (pare (Sigma (Ty $f (Pi (Ty $k $ZZ) (app $A $k)))
                              (Pi (Ty $k $ZZ) (&= (app $f (app $succ_Z $k)) (app $e_k (app $f $k))))))
                 (app $A $0))))
    "是一个等价.")
   ((proof)
    "注意, " (_ $ev:sf $0) "的纤维等价于在" (Ref "e-22.3.3") "中被证明为可缩的那些类型.")
   (P "下面的推论将被用来证明圆周的万有覆叠等价于以" (Ty $base $S1)
      "为基的相等类型. {译注: 原文此处写作" (Q "fundamental cover")
      ", 本书其余各处都称之为universal cover (万有覆叠), 应为笔误.}")
   ((Corollary #:id "e-22.3.6")
    "对于任何配备有等价" (Ty $e (&simeq $X $X)) "的类型" $X ", 由"
    (&\|-> (tu0 $f $H) (app $f $0)) "给出的映射"
    (MB (&-> (pare (Sigma (Ty $f (&-> $ZZ $X)) (&htpy (&circ $f $succ_Z) (&circ $e $f)))) $X))
    "是一个等价.")
   (H3. "圆周的基本群" #:id "sec-22.4")
   (P "本书中我们还剩下两个目标. 第一个目标是证明圆周的万有覆叠是"
      (Ty $base $S1) "处的一个相等系统, 其意义见" (Ref "e-11.2.1")
      ". 由于万有覆叠是圆周上的一个集合族, 这推出圆周是一个1-类型.")
   ((Theorem #:id "e-22.4.1")
    "圆周的万有覆叠是" (Ty $base $S1) "处的一个相等系统.")
   ((proof)
    "由" (ExRef "13.9") ", 只需证明对于圆周上的每个类型族" $A ", 映射"
    (MB (Ty (&\|-> $f (app $f $0_cE)) (&-> (pare (Pi (Ty $t $S1) (&-> (app $Ecov $t) (app $A $t))))
                                          (app $A $base))))
    "是一个等价. 注意, 我们有一个交换三角形"
    (CD 700 140
        `((a . ,(N 250 32 (pare (Pi (Ty $t $S1) (&-> (app $Ecov $t) (app $A $t)))) #:w 150))
          (b . ,(N 250 112 (Sigma (Ty $h (&-> $ZZ (app $A $base)))
                                  (&htpy (&circ $h $succ_Z) (&circ (TrP $A $loop) $h))) #:w 300))
          (c . ,(N 610 112 (app $A $base) #:w 60)))
        (Ar 'a 'b #f #:side 1) (Ar 'a 'c (&\|-> $f (app $f $0_cE)))
        (Ar 'b 'c (&\|-> (tu0 $h $H) (app $h $0)) #:side 1))
    "其中左边的映射是在" (Ref "e-22.2.4") "中得到的等价, 而由"
    (Ref "e-22.3.6") ", 底边的映射是一个等价.")
   ((Corollary #:id "e-22.4.2")
    "圆周是一个1-类型, 但不是0-类型.")
   ((proof)
    "为了看出圆周是一个1-类型, 我们必须证明对于每个" (Ty (&cm $s $t) $S1) ", "
    (&= $s $t) "是一个0-类型. 由" (ExRef "21.2") ", 只需证明圆周的圈空间是一个0-类型. "
    "情况确实如此, 因为" $ZZ "是一个0-类型, 并且我们有一个等价"
    (&simeq (@ (&= $base $base)) $ZZ) "."
    (Br)
    "此外, 由于" $ZZ "是一个0-类型但不是" (@ $-1) "-类型, 可知圆周是一个1-类型但不是0-类型.")
   (P "我们的第二个目标是构造一个群同构"
      (MB (&cong (app $pi_1 $S1) $ZZ) ".")
      "然而, " (Ref "e-22.4.1") "并没有直接表明圆周的基本群是" $ZZ
      ". 它只给出一个等价"
      (MB (&simeq (app Ω $S1) $ZZ) ".")
      "为了计算圆周的基本群, 我们用下面的命题来补充相等类型的基本定理.")
   ((Proposition #:id "e-22.4.3")
    "考虑一个配备有点" (Ty $a $A) "的类型" $A ", 并考虑" $A "上" $a
    "处的一个配备有" (Ty $b (app $B $a)) "的相等系统" $B
    ". 此外, 假设对于每个" (Ty $x $A) ", 都有一个二元运算"
    (MB (Ty $mu (&-> (app $B $a) (@ (&-> (app $B $x) (app $B $x))))))
    "它配备有一个同伦" (&htpy (appl $mu $-- $b) $id) ". 那么对于使得"
    (&= (app $f $refl) $b) "的唯一映射族"
    (MB (Ty $f (Pi (Ty $x $A) (&-> (@ (&= $a $x)) (app $B $x)))))
    "以及每个" (Ty $p (&= $a $a)) "和" (Ty $q (&= $a $x)) ", 我们有"
    (MB (&= (app $f (&cdot $p $q)) (Mu (app $f $p) (app $f $q))) "."))
   ((proof)
    "考虑以" (Ty $x $A) "为指标的映射族" (Ty $f (&-> (@ (&= $a $x)) (app $B $x)))
    ", 使得" (&= (app $f $refl) $b) ", 并设" (Ty $p (&= $a $a)) "和"
    (Ty $q (&= $a $x)) ". 由对" $q "的归纳, 只需证明"
    (MB (&= (app $f $p) (Mu (app $f $p) (app $f $refl))) ".")
    "这是成立的, 因为" (&= (app $f $refl) $b) "并且"
    (&= (Mu (app $f $p) $b) (app $f $p)) ".")
   (P "现在我们准备好证明圆周的基本群是" $ZZ "了. 回忆一下, 在"
      (Ref "e-22.1.2") "中, 我们把等价"
      (MB (Ty (&\|-> $x (xE $x)) (&simeq $ZZ (app $Ecov $base))))
      "的逆记作" (&\|-> $y (_ $y $ZZ)) ".")
   ((Theorem #:id "e-22.4.4")
    "存在一个群同构"
    (MB (&cong (app $pi_1 $S1) $ZZ) "."))
   ((proof)
    "首先我们注意到, 由于圆周是一个1-类型, 我们有一个群同构"
    (&cong (app $pi_1 $S1) (app Ω $S1)) ". 为了证明群" (app Ω $S1)
    "同构于" $ZZ ", 我们证明由" (&:= (app $alpha $refl) $0_cE) "给出的等价族"
    (MB (Ty $alpha (Pi (Ty $t $S1) (&-> (@ (&= $base $t)) (app $Ecov $t)))))
    "对每个" (Ty (&cm $p $q) (app Ω $S1)) "满足"
    (MB (&= (_ (app $alpha (&cdot $p $q)) $ZZ) (&+ (_ (app $alpha $p) $ZZ) (_ (app $alpha $q) $ZZ))) ".")
    (Br)
    "为了看出这个断言成立, 注意由" (Ref "e-22.4.3") ", 只需构造一个二元运算"
    (MB (Ty $mu (&-> (app $Ecov $base) (@ (&-> (app $Ecov $x) (app $Ecov $x))))))
    "它配备有一个同伦" (&htpy (appl $mu $-- $0_cE) $id) ", 使得对每个"
    (Ty (&cm $k $l) $ZZ) ", "
    (MB (&= (Mu (xE $k) (xE $l)) (xE (@ (&+ $k $l)))))
    "成立. 等价地, 只需对每个" (Ty $k $ZZ) "构造一个以" (Ty $x $S1) "为指标的函数"
    (MB (Ty (app $mu (xE $k)) (&-> (app $Ecov $x) (app $Ecov $x))))
    "它对每个" (Ty (&cm $k $l) $ZZ) "配备有一个identification "
    (&= (Mu (xE $k) (xE $l)) (xE (@ (&+ $k $l)))) ". 由于对所有" (Ty (&cm $k $l) $ZZ) "我们有"
    (MB (&= (&+ $k (@ (&+ $l $1))) (&+ (@ (&+ $k $l)) $1)) ",")
    "这样的函数立即可以从" (Ref "e-22.2.4") "得到.")
   (P "为了证明圆周的基本群是" $ZZ ", 我们首先必须用泛等公理构造圆周的万有覆叠. "
      "这个证明最初由Mike Shulman于2011年发现, 后来发表于 [17]. "
      "这个证明对同伦类型论领域的重要性怎么估计都不为过. "
      "这个证明引出了编码-解码方法的发现, 我们在本书中把这一方法表述为相等类型的基本定理; "
      "它也开创了现在有时被称为综合同伦论的领域, 在这个领域中, "
      "相等类型的归纳原理和泛等公理与代数拓扑的方法一起被用来计算类型的代数不变量.")
   (H3 "习题")
   ((Ex "22.1")
    (Enum "a"
          (Li "证明"
              (MB (Pi (Ty $x $S1) (Trunc (&= $base $x))) "."))
          (Li "另一方面, 用圆周的万有覆叠证明"
              (MB (&neg (pare (Pi (Ty $x $S1) (&= $base $x)))) "."))
          (Li "用圆周推出"
              (MB (&neg (pare (Pi (Ty $X $Universe) (&-> (Trunc $X) $X)))) "."))))
   ((Ex "22.2")
    (Enum "a"
          (Li "证明对于每个" (Ty $x $X) ", 我们有一个等价"
              (MB (&simeq (pare (Sigma (Ty $f (&-> $S1 $X)) (&= $fb $x))) (@ (&= $x $x)))))
          (Li "证明对于每个" (Ty $t $S1) ", 我们有一个等价"
              (MB (&simeq (pare (Sigma (Ty $f (&-> $S1 $S1)) (&= $fb $t))) $ZZ))
              "与" (Ty $k $ZZ) "对应的保持基点的映射" (Ty $f (&-> $S1 $S1))
              "就是圆周上的" $k "次映射.")
          (Li "证明对于每个" (Ty $t $S1) ", 我们有一个等价"
              (MB (&simeq (pare (Sigma (Ty $e (&simeq $S1 $S1)) (&= (app $e $base) $t))) $bool)))))
   ((Ex "22.3")
    "圆周的" (B "(扭曲)二重覆叠") "定义为类型族"
    (&:= $T:script (Ty (Dsc $bool $neg-bool) (&-> $S1 $Universe)))
    ", 其中" (Ty $neg-bool (&simeq $bool $bool)) "是" (Ref "e-9.2.4") "中的否定等价."
    (Enum "a"
          (Li "证明" (&neg (@ (Pi (Ty $t $S1) (app $T:script $t)))) ".")
          (Li "构造一个等价" (Ty $e (&simeq $S1 (Sigma (Ty $t $S1) (app $T:script $t))))
              ", 使得三角形"
              (Tri $S1 (Sigma (Ty $t $S1) (app $T:script $t)) $S1
                   $e (app $deg $2) $pr_1
                   #:wa 20 #:wb 80 #:wc 20 #:G 80 #:edge Ar)
              "交换.")))
   ((Ex "22.4")
    "构造一个等价" (&simeq (@ (&simeq $S1 $S1)) (&+ $S1 $S1)) ", 使得三角形"
    (Tri (@ (&simeq $S1 $S1)) (@ (&+ $S1 $S1)) $S1
         $simeq $ev-base $fold
         #:wa 70 #:wb 70 #:wc 20 #:G 80 #:edge Ar)
    "交换. 推出包含一个圆周的泛等宇宙不是1-类型.")
   ((Ex "22.5")
    (Enum "a"
          (Li "构造一个等价族"
              (MB (Pi (Ty $t $S1) (@ (&simeq (@ (&= $t $t)) $ZZ))) "."))
          (Li "用" (ExRef "21.4") "证明" (&simeq (@ (&htpy $id_S $id_S)) $ZZ) ".")
          (Li "用" (ExRef "13.5" " (b)") "证明"
              (MB (&simeq (app $has-inverse $id_S) $ZZ) ",")
              "并推出" (: (app $has-inverse $id_S) (Mo "&#8772;") (app $is-equiv $id_S)) ".")))
   ((Ex "22.6")
    "考虑一个映射" (Ty $i (&-> $A $S1)) ", 并假设" $i "有一个收缩. 构造类型"
    (MB (&+ (app $is-contr $A) (app $is-equiv $i)))
    "的一个元素.")
   ((Ex "22.7")
    (Enum "a"
          (Li "证明圆周上的乘法运算是结合的, 即对任意" (Ty (&cm $x $y $z) $S1)
              "构造一个identification"
              (MB (Ty (appl $assoc_S $x $y $z) (&= (Mul (Mul $x $y) $z) (Mul $x (Mul $y $z)))) "."))
          (Li "证明结合子满足单位律, 即以下三角形交换:"
              (Tri (Mul (Mul $base $x) $y) (Mul $base (Mul $x $y)) (Mul $x $y)
                   #f #f #f #:wa 210 #:wb 210 #:wc 90 #:G 60)
              (Tri (Mul (Mul $x $base) $y) (Mul $x (Mul $base $y)) (Mul $x $y)
                   #f #f #f #:wa 210 #:wb 210 #:wc 90 #:G 60)
              (Tri (Mul (Mul $x $y) $base) (Mul $x (Mul $y $base)) (Mul $x $y)
                   #f #f #f #:wa 210 #:wb 210 #:wc 90 #:G 60))
          (Li "陈述计算"
              (MB (Lines (appl $assoc_S $base $base $x)
                         (appl $assoc_S $base $x $base)
                         (appl $assoc_S $x $base $base)
                         (appl $assoc_S $base $base $base)))
              "的定律. 注意: 前三条定律应当是3-胞腔, 最后一条定律应当是4-胞腔. "
              "由于圆周是一个1-类型, 这些定律自动满足.")))
   ((Ex "22.8")
    "为方便起见, 在本题中我们记" (&:= (&dS $x $y) (Mul $x $y)) ". 构造圆周的"
    (B "Mac Lane五边形") ", 即证明对于每个" (Ty (&cm $x $y $z $w) $S1) ", 五边形"
    (CD 720 200
        `((p1 . ,(N 210 32 (&dS (@ (&dS (@ (&dS $x $y)) $z)) $w) #:w 190))
          (p2 . ,(N 510 32 (&dS (@ (&dS $x $y)) (@ (&dS $z $w))) #:w 190))
          (p3 . ,(N 140 105 (&dS (@ (&dS $x (@ (&dS $y $z)))) $w) #:w 190))
          (p4 . ,(N 580 105 (&dS $x (@ (&dS $y (@ (&dS $z $w))))) #:w 190))
          (p5 . ,(N 360 170 (&dS $x (@ (&dS (@ (&dS $y $z)) $w))) #:w 190)))
        (EQ 'p1 'p2 #f) (EQ 'p1 'p3 #f) (EQ 'p2 'p4 #f) (EQ 'p3 'p5 #f) (EQ 'p4 'p5 #f))
    "交换.")
   ((Ex "22.9")
    "回忆" (ExRef "17.5") ": 如果" (Ty $f (&-> $A $B)) "是一个满射, 那么对于每个集合"
    $C ", 前复合映射"
    (MB (Ty (&circ $-- $f) (&-> (@ (&-> $B $C)) (@ (&-> $A $C)))))
    "都是一个嵌入. 给出一个满射" (Ty $f (&-> $A $B)) "的例子, 使得前复合函数"
    (MB (Ty (&circ $-- $f) (&-> (@ (&-> $B $S1)) (@ (&-> $A $S1)))))
    (Em "不是") "嵌入, 从而说明" $C "是集合这一条件是必不可少的.")
   ((Ex "22.10")
    "在本题中, 我们给出" $Ecov "的全空间可缩的另一个证明."
    (Enum "a"
          (Li "构造一个函数"
              (MB (Ty $h (Pi (Ty $k $ZZ) (&= (tu0 $base $0_cE) (tu0 $base (xE $k))))))
              "它配备有一个同伦"
              (MB (Ty $H (Pi (Ty $k $ZZ) (&= (app $h (app $succ_Z $k))
                                             (&cdot (app $h $k) (app $segment-helix $k))))) ".")
              "{译注: 原文此处左边写作" (app $h (xE (app $succ_Z $k)))
              ", 但" $h "的参数是整数, 应为笔误.}")
          (Li "证明圆周的万有覆叠的全空间" (Sigma (Ty $t $S1) (app $Ecov $t)) "是可缩的.")))
   ((Ex "22.11")
    "考虑圆周上的集合族" (Ty $A (&-> $S1 $Set)) "的类型" $C:script
    ", 其中每个族都配备有一个点" (Ty $a_0 (app $A $base)) ", 并且全空间"
    (MB (Sigma (Ty $t $S1) (app $A $t)))
    "是连通的."
    (Enum "a"
          (Li "对于圆周上任意配备有" (Ty $a_0 (app $A $base)) "的类型族" $A
              ", 证明全空间" (Sigma (Ty $t $S1) (app $A $t)) "是连通的, 当且仅当"
              (Ty (TrP $A $loop) (&-> (app $A $base) (app $A $base)))
              "只有一个轨道, 其意义是映射"
              (Ty (&\|-> $k (app (^ (TrP $A $loop) $k) $a_0)) (&-> $ZZ (app $A $base)))
              "是满射.")
          (Li "设" (tu0 $A $a_0) "和" (tu0 $B $b_0) "属于" $C:script ". 证明类型"
              (MB (&:= (@ (&<= (tu0 $A $a_0) (tu0 $B $b_0)))
                       (Sigma (Ty $f (Pi (Ty $t $S1) (&-> (app $A $t) (app $B $t))))
                              (&= (appl $f $base $a_0) $b_0))))
              "是一个命题. 此外, 证明关系" $<= "给出了" $C:script "上的一个偏序集结构.")
          (Li "证明偏序集" $C:script "同构于" $ZZ "的子群构成的偏序集.")))
   (H2 "参考文献" #:attr* '((id "bibliography")))
   (Ul #:attr* '((style "list-style: none; overflow-wrap: anywhere"))
       (Li "[1] Peter Aczel. " (Q "The type theoretic interpretation of constructive set theory")
           ". In: Logic Colloquium '77 (Proc. Conf., Wrocław, 1977). Vol. 96. Studies in "
           "Logic and the Foundations of Mathematics. North-Holland, Amsterdam-New York, 1978, pp. 55&ndash;66.")
       (Li "[2] Steve Awodey, Nicola Gambino, and Kristina Sojakova. "
           (Q "Homotopy-initial algebras in type theory") ". In: J. ACM 63.6 (2017), Art. 51, 45. "
           "issn: 0004-5411. doi: 10.1145/3006383. url: "
           (Href "https://doi.org/10.1145/3006383" "https://doi.org/10.1145/3006383") ".")
       (Li "[3] Steve Awodey and Michael A. Warren. " (Q "Homotopy theoretic models of identity types")
           ". In: Math. Proc. Cambridge Philos. Soc. 146.1 (2009), pp. 45&ndash;55. issn: 0305-0041. "
           "doi: 10.1017/S0305004108001783. url: "
           (Href "http://dx.doi.org/10.1017/S0305004108001783" "http://dx.doi.org/10.1017/S0305004108001783") ".")
       (Li "[4] Marc Bezem, Ulrik Buchholtz, Pierre Cagne, Bjørn Ian Dundas, and Daniel R. Grayson. "
           (I "Symmetry") ". "
           (Href "https://github.com/UniMath/SymmetryBook" "https://github.com/UniMath/SymmetryBook") ". 2022.")
       (Li "[5] Marc Bezem, Thierry Coquand, and Simon Huber. " (Q "A model of type theory in cubical sets")
           ". In: 19th International Conference on Types for Proofs and Programs. Vol. 26. LIPIcs. "
           "Leibniz Int. Proc. Inform. Schloss Dagstuhl. Leibniz-Zent. Inform., Wadern, 2014, pp. 107&ndash;128.")
       (Li "[6] Marc Bezem, Thierry Coquand, and Simon Huber. " (Q "The univalence axiom in cubical sets")
           ". In: J. Automat. Reason. 63.2 (2019), pp. 159&ndash;171. issn: 0168-7433. "
           "doi: 10.1007/s10817-018-9472-6. url: "
           (Href "https://doi.org/10.1007/s10817-018-9472-6" "https://doi.org/10.1007/s10817-018-9472-6") ".")
       (Li "[7] Erret Bishop. " (I "Foundations of constructive analysis")
           ". New York: McGraw-Hill Book Co., 1967, pp. xiii+370.")
       (Li "[8] G. Brunerie. " (Q "On the homotopy groups of spheres in homotopy type theory")
           ". In: ArXiv e-prints (2016年6月). arXiv: 1606.05916 [math.AT].")
       (Li "[9] Paolo Capriotti, Nicolai Kraus, and Andrea Vezzosi. " (Q "Functions out of Higher Truncations")
           ". In: 24th EACSL Annual Conference on Computer Science Logic (CSL) 2015). Vol. 41. "
           "Leibniz International Proceedings in Informatics (LIPIcs). Schloss Dagstuhl&ndash;Leibniz-Zentrum fuer Informatik, "
           "2015, pp. 359&ndash;373. isbn: 978-3-939897-90-3. doi: "
           (Href "http://dx.doi.org/10.4230/LIPIcs.CSL.2015.359" "http://dx.doi.org/10.4230/LIPIcs.CSL.2015.359") ".")
       (Li "[10] David Corfield. " (I "Modal homotopy type theory")
           ". The prospect of a new logic for philosophy. Oxford University Press, Oxford, 2020, pp. x+180. "
           "isbn: 978-0-19-885340-4. doi: 10.1093/oso/9780198853404.001.0001. url: "
           (Href "https://doi.org/10.1093/oso/9780198853404.001.0001" "https://doi.org/10.1093/oso/9780198853404.001.0001") ".")
       (Li "[11] Nicola Gambino and Peter Aczel. "
           (Q "The generalized type-theoretic interpretation of constructive set theory")
           ". In: J. Symbolic Logic 71.1 (2006), pp. 67&ndash;103. issn: 0022-4812. "
           "doi: 10.2178/jsl/1140641163. url: "
           (Href "https://doi.org/10.2178/jsl/1140641163" "https://doi.org/10.2178/jsl/1140641163") ".")
       (Li "[12] C.F. Gauss, W.C. Waterhouse, and A.A. Clarke. " (I "Disquisitiones Arithmeticae")
           ". Springer-Verlag, 1986. isbn: 9783540962540.")
       (Li "[13] Georges Gonthier, Andrea Asperti, Jeremy Avigad, and et al. "
           (Q "A machine-checked proof of the odd order theorem")
           ". In: Interactive theorem proving. Vol. 7998. Lecture Notes in Comput. Sci. Springer, Heidelberg, 2013, "
           "pp. 163&ndash;179. doi: 10.1007/978-3-642-39634-2_14. url: "
           (Href "https://doi.org/10.1007/978-3-642-39634-2_14" "https://doi.org/10.1007/978-3-642-39634-2_14") ".")
       (Li "[14] Håkon Robbestad Gylterud. " (Q "From multisets to sets in homotopy type theory")
           ". In: J. Symb. Log. 83.3 (2018), pp. 1132&ndash;1146. issn: 0022-4812. doi: 10.1017/jsl.2017.84. url: "
           (Href "https://doi.org/10.1017/jsl.2017.84" "https://doi.org/10.1017/jsl.2017.84") ".")
       (Li "[15] Martin Hofmann and Thomas Streicher. " (Q "The groupoid interpretation of type theory")
           ". In: Twenty-five years of constructive type theory (Venice, 1995). Ed. by Giovanni Sambin and Jan M. Smith. "
           "Vol. 36. Oxford Logic Guides. New York: Oxford University Press, 1998, pp. 83&ndash;111.")
       (Li "[16] Krzysztof Kapulkin and Peter LeFanu Lumsdaine. "
           (Q "The simplicial model of univalent foundations (after Voevodsky)")
           ". In: J. Eur. Math. Soc. (JEMS) 23.6 (2021), pp. 2071&ndash;2126. issn: 1435-9855. "
           "doi: 10.4171/JEMS/1050. url: "
           (Href "https://doi.org/10.4171/JEMS/1050" "https://doi.org/10.4171/JEMS/1050") ".")
       (Li "[17] Daniel R. Licata and Michael Shulman. "
           (Q "Calculating the fundamental group of the circle in homotopy type theory")
           ". In: 2013 28th Annual ACM/IEEE Symposium on Logic in Computer Science (LICS 2013). "
           "IEEE Computer Soc., Los Alamitos, CA, 2013, pp. 223&ndash;232.")
       (Li "[18] Assia Mahboubi and Enrico Tassi. " (Q "Mathematical Components") ". 2018. url: "
           (Href "https://math-comp.github.io/mcb/" "https://math-comp.github.io/mcb/") ".")
       (Li "[19] Per Martin-Löf. " (I "Intuitionistic type theory")
           ". Vol. 1. Studies in Proof Theory. Lecture Notes. Notes by Giovanni Sambin. "
           "Bibliopolis, Naples, 1984, pp. iv+91. isbn: 88-7088-105-9.")
       (Li "[20] G. Peano. " (I "Arithmetices principia: nova methodo exposita") ". Fratres Bocca, 1889.")
       (Li "[21] E. Rijke, M. Shulman, and B. Spitters. " (Q "Modalities in homotopy type theory")
           ". In: Log. Methods Comput. Sci. 16.1 (2020), Paper No. 2, 79 pp.")
       (Li "[22] Egbert Rijke, Elisabeth Bonnevier, Jonathan Prieto-Cubides, et al. "
           (I "Univalent mathematics in Agda") ". "
           (Href "https://unimath.github.io/agda-unimath/" "https://unimath.github.io/agda-unimath/")
           ". url: " (Href "https://github.com/UniMath/agda-unimath/" "https://github.com/UniMath/agda-unimath/") ".")
       (Li "[23] Michael Shulman. " (Q "All (&infin;, 1)-toposes have strict univalent universes")
           ". In: arXiv e-prints, arXiv:1904.07004 (2019年4月), arXiv:1904.07004. arXiv: 1904.07004 [math.AT].")
       (Li "[24] The Univalent Foundations Program. "
           (I "Homotopy Type Theory: Univalent Foundations of Mathematics")
           ". Institute for Advanced Study: "
           (Href "https://homotopytypetheory.org/book" "https://homotopytypetheory.org/book") ", 2013.")
       (Li "[25] Vladimir Voevodsky. " (Q "A very short note on homotopy " $lambda "-calculus") ". 2006. url: "
           (Href "http://www.math.ias.edu/~vladimir/Site3/Univalent_Foundations_files/Hlambda_short_current.pdf"
                 "http://www.math.ias.edu/~vladimir/Site3/Univalent_Foundations_files/Hlambda_short_current.pdf") ".")
       (Li "[26] Vladimir Voevodsky. " (Q "Univalent Foundations Project") ". 2010. url: "
           (Href "http://www.math.ias.edu/~vladimir/Site3/Univalent_Foundations_files/univalent_foundations_project.pdf"
                 "http://www.math.ias.edu/~vladimir/Site3/Univalent_Foundations_files/univalent_foundations_project.pdf") "."))
   ))
