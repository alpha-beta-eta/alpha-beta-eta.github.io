#lang racket
(provide hott_rijke_p7)
(require SMathML "hott_rijke_defs.rkt")
;local notation
(define-sf*
  ($tot "tot")
  ($ind-eq "ind-eq")
  ($ev-pair "ev-pair")
  ($ev-pt "ev-pt")
  ($inv "inv")
  ($is-emb "is-emb")
  ($Eq-copr "Eq-copr")
  ($Eq-copr-eq "Eq-copr-eq")
  ($Eq-fib "Eq-fib")
  ($Prop "Prop")
  ($axiom-K "axiom-K")
  ($is-trunc "is-trunc")
  ($fib-triangle "fib-triangle")
  ($is-path-split "is-path-split")
  ($sec "sec")
  ($list "list")
  ($concat-list "concat-list")
  ($is-isolated "is-isolated")
  ($refl-Eq "refl-Eq"))
(define $Eq_N (_ $Eq $NN))
(define $refl-Eq_N (_ $refl-Eq $NN))
(define (EqN m n) (appl $Eq_N m n))
(define (ReflEqN m) (app $refl-Eq_N m))
(define $Eq-copr_AB (_ $Eq-copr (&cm $A $B)))
(define (EqCopr s t) (appl $Eq-copr_AB s t))
(define (Tot f) (app $tot f))
(define (Tot_ f g) (app (_ $tot f) g))
(define (Fib f x) (app (_ $fib f) x))
(define (Apf f) (_ $ap f))
(define (Pr1 t) (app $pr_1 t))
(define (Pr2 t) (app $pr_2 t))
(define (Inl x) (app $inl x))
(define (Inr y) (app $inr y))
(define (Refl x) (_ $refl x))
(define (IsContr A) (app $is-contr A))
(define (IsProp A) (app $is-prop A))
(define (IsSet A) (app $is-set A))
(define (IsEmb f) (app $is-emb f))
(define (IsEquiv f) (app $is-equiv f))
(define (IsTrunc k A) (app (_ $is-trunc k) A))
(define (IndEq a b) (app (_ $ind-eq a) b))
(define (Sec f) (app $sec f))
(define $is-prop^ (&prime $is-prop))
(define $Prop_U (_ $Prop $Universe))
(define $const_star (_ $const $star))
(define $k+1 (&+ $k $1))
(define $k+2 (&+ $k $2))
(define $p~ (Mover #:attr* '((accent "true")) $p (Mo "~")))
(define $blank (Mi "&ndash;"))
(define-infix*
  (&emb $@->))
;embedding A ↪ B and the like
(define (Fam f B C) (Ty f (Pi (Ty $x $A) (&-> (app B $x) (app C $x)))))
(define (SxA B) (Sigma (Ty $x $A) (app B $x)))
(define (Ax= a) (&-> (@ (&= a $x)) (app $B $x)))
;pattern-matching definitions: rows of (lhs rhs)
(define (DefTab . row*)
  (apply Tab "right center left"
         (map (lambda (r) (list (car r) $:= (cadr r))) row*)))
;proof of a named entry
(define ((ProofOf id) . x*)
  (keyword-apply
   Div '(#:attr*) '(((class "proof")))
   (B (Ref id) "的证明.") " " `(,@x* ,Q.E.D.)))
;an edge drawn as a double line (an identification in a diagram)
(define ((E2 from to label #:side [side -1] #:d [d 13] #:pos [pos 1/2] #:lw [lw 90]) tbl)
  (define a (hash-ref tbl from))
  (define b (hash-ref tbl to))
  (define p (pt (node-x a) (node-y a)))
  (define q (pt (node-x b) (node-y b)))
  (define u (vec-normalize (pt- q p)))
  (define n (vec (- (vec-y u)) (vec-x u)))
  (define start (pt+ p (vec* (box-gap a u) u)))
  (define end (pt+ q (vec* (- (box-gap b u)) u)))
  (define mid (pt-lerp start end pos))
  (define lp (pt+ mid (vec* (* side d) n)))
  (G (:line (pt+ start (vec* 1.5 n)) (pt+ end (vec* 1.5 n)))
     (:line (pt+ start (vec* -1.5 n)) (pt+ end (vec* -1.5 n)))
     (if label
         (:math (pt-x lp) (pt-y lp) #:w lw #:h 24 label)
         (G))))
;the commuting triangle A --h--> B, f : A -> X, g : B -> X
(define triangle-ABX.svg
  (CD 200 130
      `((a . ,(N 40 25 $A #:w 20))
        (b . ,(N 160 25 $B #:w 20))
        (x . ,(N 100 105 $X #:w 20)))
      (E 'a 'b (sm $h))
      (E 'a 'x (sm $f) #:side 1)
      (E 'b 'x (sm $g) #:side -1)))
(define hott_rijke_p7
  (list
   (H2. "相等类型的基本定理" #:id "ch-11")
   (P "对许多类型来说, 刻画它们的相等类型是很有用的. "
      "例如, 我们曾用映射的纤维的相等类型的一个刻画, "
      "来得出任何等价都是可缩映射的结论. "
      "相等类型的基本定理是我们进行这类刻画的主要工具, "
      "有了基本定理, 只要我们关心某个相等类型, 刻画它就成了一项例行公事. "
      "我们指出, 基本定理也作为定理5.8.4出现在 [24] 中.")
   (P "在相等类型的基本定理的第一个应用中, 我们证明任何等价都是嵌入. "
      "嵌入是在相等类型上诱导出等价的映射, 也就是说, 它们是单射在同伦论中的类比. "
      "在第二个应用中, 我们刻画余积的相等类型.")
   (P "在本书中, 我们还会遇到许多需要刻画相等类型的场合. 例如, 我们将在"
      (Ref "e-11.3.1") "中证明自然数的相等类型等价于它的观察相等, 并将在"
      (Ref "e-22.4.1") "中证明圆周的圈空间等价于" $ZZ ".")
   (P "为了证明相等类型的基本定理, 我们先证明一个基本事实: "
      "一族映射是等价族, 当且仅当它在全空间上诱导出一个等价.")
   (H3. "等价族" #:id "sec-11.1")
   ((Definition #:id "e-11.1.1")
    "考虑一族映射"
    (MB (Fam $f $B $C) ".")
    "我们定义映射"
    (MB (Ty (Tot $f) (&-> (SxA $B) (SxA $C))))
    "为" (Lam (tu0 $x $y) (tu0 $x (appl $f $x $y))) ".")
   ((Lemma #:id "e-11.1.2")
    "对于任意一族映射" (Fam $f $B $C) "以及任意"
    (Ty $t (SxA $C)) ", 有一个等价"
    (MB (&simeq (Fib (Tot $f) $t) (Fib (app $f (Pr1 $t)) (Pr2 $t))) "."))
   ((proof)
    "我们首先用模式匹配定义"
    (MB (Ty $phi (Pi (Ty $t (SxA $C))
                     (&-> (Fib (Tot $f) $t) (Fib (app $f (Pr1 $t)) (Pr2 $t))))))
    "如下:"
    (MB (&:= (appl $phi (tu0 $x (appl $f $x $y)) (tu0 (tu0 $x $y) $refl))
             (tu0 $y $refl)) ".")
    "为了证明对每个" (Ty $t (SxA $C)) ", " (app $phi $t)
    "都是等价, 我们构造一个映射"
    (MB (Ty (app $psi $t) (&-> (Fib (app $f (Pr1 $t)) (Pr2 $t)) (Fib (Tot $f) $t))))
    "以及同伦" (Ty (app $G $t) (&htpy (&circ (app $phi $t) (app $psi $t)) $id))
    "和" (Ty (app $H $t) (&htpy (&circ (app $psi $t) (app $phi $t)) $id))
    ". 这些定义都由模式匹配给出, 如下:"
    (MB (DefTab (list (appl $psi (tu0 $x (appl $f $x $y)) (tu0 $y $refl))
                    (tu0 (tu0 $x $y) $refl))
              (list (appl $G (tu0 $x (appl $f $x $y)) (tu0 $y $refl))
                    $refl)
              (list (appl $H (tu0 $x (appl $f $x $y)) (tu0 (tu0 $x $y) $refl))
                    $refl))))
   ((Theorem #:id "e-11.1.3")
    "设" (Fam $f $B $C) "是一族映射. 以下几条是等价的:"
    (Enum "i"
          (Li "对每个" (Ty $x $A) ", 映射" (app $f $x)
              "都是等价. 在这种情况下, 我们说" $f "是一个" (B "等价族") ".")
          (Li "映射" (Ty (Tot $f) (&-> (SxA $B) (SxA $C))) "是等价.")))
   ((proof)
    "根据" (Ref "e-10.3.5") "和" (Ref "e-10.4.6")
    ", 只需证明: 对每个" (Ty $x $A) ", " (app $f $x)
    "都是可缩映射, 当且仅当" (Tot $f)
    "是可缩映射. 因此, 我们将证明对每个" (Ty $x $A) "和" (Ty $c (app $C $x))
    ", " (Fib (app $f $x) $c) "是可缩的当且仅当" (Fib (Tot $f) (tu0 $x $c))
    "是可缩的. 而根据" (Ref "e-11.1.2") ", 这两个类型是等价的, 所以由"
    (ExRef "10.3") "即得结论.")
   (P "现在考虑这样的情形: 我们有一个映射" (Ty $f (&-> $A $B))
      ", 以及" $B "上的一个类型族" $C ". 于是我们有映射"
      (MB (Ty (Lam (tu0 $x $z) (tu0 (app $f $x) $z))
              (&-> (Sigma (Ty $x $A) (app $C (app $f $x))) (Sigma (Ty $y $B) (app $C $y)))) ".")
      "我们断言, 当" $f "是等价时, 这个映射是等价. 证明这一断言的技巧与"
      (Ref "e-11.1.3") "中所用的技巧相同: 首先我们注意到它的纤维等价于"
      $f "的纤维, 然后利用一个映射是等价当且仅当它的纤维都是可缩的这一事实来完成证明.")
   (P "下面这个引理的逆命题不成立. 为什么?")
   ((Lemma #:id "e-11.1.4")
    "考虑一个映射" (Ty $f (&-> $A $B)) ", 并设" $C "是" $B
    "上的一个类型族. 如果" $f "是等价, 那么映射"
    (MB (Ty (&:= (app $sigma_f $C) (Lam (tu0 $x $z) (tu0 (app $f $x) $z)))
            (&-> (Sigma (Ty $x $A) (app $C (app $f $x))) (Sigma (Ty $y $B) (app $C $y)))))
    "是等价.")
   ((proof)
    "我们断言, 对每个" (Ty $t (Sigma (Ty $y $B) (app $C $y))) ", 有一个等价"
    (MB (&simeq (Fib (app $sigma_f $C) $t) (Fib $f (Pr1 $t))) ".")
    "我们通过构造以下函数和同伦得到这样一个等价:"
    (MB (Tab "right center left"
             (list (app $phi $t) $: (&-> (Fib (app $sigma_f $C) $t) (Fib $f (Pr1 $t))))
             (list (appl $phi (tu0 (app $f $x) $z) (tu0 (tu0 $x $z) $refl)) $:= (tu0 $x $refl))
             (list (app $psi $t) $: (&-> (Fib $f (Pr1 $t)) (Fib (app $sigma_f $C) $t)))
             (list (appl $psi (tu0 (app $f $x) $z) (tu0 $x $refl)) $:= (tu0 (tu0 $x $z) $refl))
             (list (app $G $t) $: (&htpy (&circ (app $phi $t) (app $psi $t)) $id))
             (list (appl $G (tu0 (app $f $x) $z) (tu0 $x $refl)) $:= $refl)
             (list (app $H $t) $: (&htpy (&circ (app $psi $t) (app $phi $t)) $id))
             (list (appl $H (tu0 (app $f $x) $z) (tu0 (tu0 $x $z) $refl)) $:= $refl)))
    "现在断言得证, 因为我们看到" (app $sigma_f $C)
    "是可缩映射当且仅当" $f "是可缩映射. "
    "{译注: 原文此处写作" $phi "是可缩映射, 应为" (app $sigma_f $C) "的笔误.}")
   (P "现在我们用" (Ref "e-11.1.4") "得到" (Ref "e-11.1.3") "的一个推广.")
   ((Definition #:id "e-11.1.5")
    "考虑一个映射" (Ty $f (&-> $A $B)) "和一族映射"
    (MB (Ty $g (Pi (Ty $x $A) (&-> (app $C $x) (app $D (app $f $x))))) ",")
    "其中" $C "是" $A "上的类型族, " $D "是" $B
    "上的类型族. 在这种情形下, 我们也说" $g "是" (B $f "之上的一族映射")
    ". 于是我们定义"
    (MB (Ty (Tot_ $f $g) (&->(Sigma (Ty $x $A) (app $C $x)) (Sigma (Ty $y $B) (app $D $y)))))
    "为" (&:= (appl (Tot_ $f $g) $x $z) (tu0 (app $f $x) (appl $g $x $z))) ".")
   ((Theorem #:id "e-11.1.6")
    "设" $g "是如" (Ref "e-11.1.5") "中那样的" $f
    "之上的一族映射, 并设" $f "是等价. 那么以下几条是等价的:"
    (Enum "i"
          (Li $f "之上的映射族" $g "是一个等价族.")
          (Li "映射" (Tot_ $f $g) "是等价.")))
   ((proof)
    "注意我们有一个交换三角形"
    (CD 440 130
        `((l . ,(N 80 25 (Sigma (Ty $x $A) (app $C $x)) #:w 80))
          (r . ,(N 360 25 (Sigma (Ty $y $B) (app $D $y)) #:w 80))
          (b . ,(N 220 105 (Sigma (Ty $x $A) (app $D (app $f $x))) #:w 100)))
        (E 'l 'r (sm (Tot_ $f $g)))
        (E 'l 'b (sm (Tot $g)) #:side 1 #:d 18)
        (E 'b 'r (sm (Lam (tu0 $x $z) (tu0 (app $f $x) $z))) #:side 1 #:d 18 #:lw 120))
    "根据" $f "是等价这一假设, 可知映射"
    (MB (&-> (Sigma (Ty $x $A) (app $D (app $f $x))) (Sigma (Ty $y $B) (app $D $y))))
    "是等价. 因此" (Tot_ $f $g) "是等价当且仅当" (Tot $g)
    "是等价. 现在断言得证, 因为" (Tot $g) "是等价当且仅当" $g "是一个等价族.")
   (H3. "基本定理" #:id "sec-11.2")
   (P "相等类型的基本定理 (" (Ref "e-11.2.2")
      ") 是一个一般性的定理, 可以用来刻画给定类型的相等类型. "
      "它描述了这样的充分必要条件: 对于带有一个点" (Ty $a $A) "的类型" $A
      "上的类型族" $B ", 要对每个" (Ty $x $A) "得到一个等价"
      (&simeq (@ (&= $a $x)) (app $B $x)) ", " $B "需要满足什么条件.")
   (P "其中一个条件是, 类型族" $B
      "满足一个与identification消去原理相似的归纳原理. 这样的类型族被称为"
      (Em "相等系统") ", 我们现在就来介绍它.")
   ((Definition #:id "e-11.2.1")
    "设" $A "是一个带有项" (Ty $a $A) "的类型. " $A "上在" $a "处的一个"
    (B "(一元)相等系统") "由" $A "上的一个类型族" $B "和一个元素"
    (Ty $b (app $B $a)) "组成, 满足: 对于任意以" (Ty $x $A) "和"
    (Ty $y (app $B $x)) "为指标的类型族" (appl $P $x $y) ", 函数"
    (MB (Ty (&\|-> $h (appl $h $a $b))
            (&-> (pare (Pi (Ty $x $A) (Pi (Ty $y (app $B $x)) (appl $P $x $y))))
                 (appl $P $a $b))))
    "有一个截面.")
   (P "换言之, 如果" $B "是" $A "上在" $a "处的一个相等系统, 而" $P
      "是一个以" (Ty $x $A) "和" (Ty $y (app $B $x))
      "为指标的类型族, 那么对每个" (Ty $p (appl $P $a $b)) ", 都有一个依赖函数"
      (MB (Ty $f (Pi (Ty $x $A) (Pi (Ty $y (app $B $x)) (appl $P $x $y)))))
      "使得" (&= (appl $f $a $b) $p)
      ". 这当然是identification消去的一个变体, "
      "其中计算规则由一个identification给出, 而不是由一个判断相等给出.")
   (P "我们将以一种适用面最广的方式陈述相等类型的基本定理. "
      "基本定理一开始假定有一个带有基点" (Ty $a $A) "的类型" $A
      ", 以及" $A "上的一个带有点" (Ty $b (app $B $a)) "的类型族" $B
      ". 此外, 它还假定有任意一族映射"
      (MB (Ty $f (Pi (Ty $x $A) (Ax= $a))))
      "以及一个identification " (&= (appl $f $a (Refl $a)) $b)
      ". 定理断言了一些与" $f "是等价族等价的条件.")
   (P "在相等类型的基本定理的设定中, 我们总是可以构造映射族"
      (MB (Ty (&:= $f (IndEq $a $b)) (Pi (Ty $x $A) (Ax= $a))) ",")
      "对于它, 判断相等" (&jeq (appl $f $a (Refl $a)) $b)
      "成立. 所以你可能会奇怪, 为什么我们选择用一般的映射族" $f
      "来表述相等类型的基本定理. 原因是, 应用相等类型的基本定理来得出" $f
      "是等价族的结论, 是比较常见的做法, 即使" $f
      "按定义并不是那个典范的映射族, 而我们希望能自由地这样做.")
   (P "基本定理中最重要的蕴涵是 (ii) 蕴涵 (i). 偶尔我们也会用到第三个等价的陈述.")
   ((Theorem #:id "e-11.2.2")
    (B "[相等类型的基本定理]") " "
    "设" $A "是一个类型, " (Ty $a $A) ", 并设" $B "是" $A
    "上的一个带有点" (Ty $b (app $B $a)) "的类型族. 此外, 考虑一族映射"
    (MB (Ty $f (Pi (Ty $x $A) (Ax= $a))))
    "以及一个identification " (&= (appl $f $a (Refl $a)) $b)
    ". 那么以下几条是等价的:"
    (Enum "i"
          (Li "映射族" $f "是一个等价族.")
          (Li "全空间"
              (MB (SxA $B))
              "是可缩的.")
          (Li "带有" (Ty $b (app $B $a)) "的类型族" $B "是一个相等系统."))
    "特别地, 我们看到对于任意" (Ty $b (app $B $a)) ", 典范的映射族"
    (MB (Ty (IndEq $a $b) (Pi (Ty $x $A) (Ax= $a))))
    "是一个等价族, 当且仅当" (SxA $B) "是可缩的.")
   ((proof)
    "首先我们证明 (i) 和 (ii) 等价. 根据" (Ref "e-11.1.3")
    ", 映射族" $f "是等价族, 当且仅当它在全空间上诱导出一个等价"
    (MB (&simeq (pare (Sigma (Ty $x $A) (&= $a $x))) (pare (SxA $B))) ".")
    "我们知道" (Sigma (Ty $x $A) (&= $a $x)) "是可缩的, 所以由"
    (ExRef "10.3") "可知, " (Tot $f) "是等价当且仅当" (SxA $B) "是可缩的."
    (Br)
    "现在我们证明 (ii) 和 (iii) 等价. 注意我们有以下交换三角形"
    (CD 520 130
        `((l . ,(N 90 25 (Pi (Ty $t (SxA $B)) (app $P $t)) #:w 120))
          (r . ,(N 420 25 (Pi (Ty $x $A) (Pi (Ty $y (app $B $x)) (appl $P $x $y))) #:w 140))
          (b . ,(N 255 105 (appl $P $a $b) #:w 50)))
        (E 'l 'r (sm $ev-pair))
        (E 'l 'b (sm (appl $ev-pt $a $b)) #:side 1 #:d 20)
        (E 'r 'b (sm (Lam $h (appl $h $a $b))) #:side -1 #:d 20))
    "在这个图中, 上方的映射有一个截面. 因此由" (ExRef "9.4")
    "可知, 左边的映射有截面当且仅当右边的映射有截面. 回忆"
    (Ref "e-10.2.1") ", 类型" (SxA $B)
    "满足单点归纳, 当且仅当对每个" $P
    ", 三角形中左边的映射都有截面. 因此我们用" (Ref "e-10.2.3")
    "来结束证明, 它表明类型" (SxA $B) "满足单点归纳当且仅当它是可缩的.")
   (H3. "自然数上的相等" #:id "sec-11.3")
   (P "作为相等类型的基本定理的第一个应用, 我们刻画自然数的相等类型. "
      "我们将使用" $NN "上的观察相等" $Eq_N ". 回忆" (Ref "e-6.3.1")
      ", " $Eq_N "定义为"
      (MB (Tab "right center left right center left"
               (list (EqN $0_NN $0_NN) $:= $unit
                     (EqN $0_NN (&+ $n $1)) $:= $emptyT)
               (list (EqN (&+ $m $1) $0_NN) $:= $emptyT
                     (EqN (&+ $m $1) (&+ $n $1)) $:= (EqN $m $n))
               #:attr* '((columnspacing "0.3em 0.3em 3em 0.3em 0.3em"))))
      "这个关系是一个等价关系. 特别地, 自反性项"
      (Ty (ReflEqN $m) (EqN $m $m)) "归纳地定义为"
      (MB (DefTab (list (ReflEqN $0_NN) $star)
                (list (ReflEqN (&+ $m $1)) (ReflEqN $m))))
      "利用自反性项, 对每个" (Ty (&cm $m $n) $NN) ", 我们得到一个典范映射"
      (MB (&-> (@ (&= $m $n)) (EqN $m $n)) "."))
   ((Theorem #:id "e-11.3.1")
    "对每个" (Ty (&cm $m $n) $NN) ", 典范映射"
    (MB (&-> (@ (&= $m $n)) (EqN $m $n)))
    "是等价.")
   ((proof)
    "根据" (Ref "e-11.2.2") ", 只需证明对每个" (Ty $m $NN) ", 类型"
    (MB (Sigma (Ty $n $NN) (EqN $m $n)))
    "是可缩的. 收缩中心定义为" (tu0 $m (ReflEqN $m)) "."
    (Br)
    "收缩"
    (MB (Ty (app $gamma $m) (Pi (Ty $n $NN) (Pi (Ty $e (EqN $m $n))
                                                 (&= (tu0 $m (ReflEqN $m)) (tu0 $n $e))))))
    "对每个" $m "通过对" (Ty (&cm $m $n) $NN) "归纳来定义. 在基础情形中, 我们定义"
    (MB (&:= (appl $gamma $0_NN $0_NN $star) $refl) ".")
    "如果" $m "和" $n "中一个是零而另一个是后继, 那么类型" (EqN $m $n)
    "是空的, 所以所需的路径可以通过空类型的归纳原理得到."
    (Br)
    "剩下的是归纳步骤, 在其中我们必须对每个带有" (Ty $e (EqN $m $n)) "的"
    (Ty (&cm $m $n) $NN) "定义identification"
    (MB (Ty (appl $gamma (&+ $m $1) (&+ $n $1) $e)
            (&= (tu0 (&+ $m $1) (ReflEqN (&+ $m $1))) (tu0 (&+ $n $1) $e))) ".")
    "我们首先观察到有一个映射"
    (MB (: (pare (Sigma (Ty $n $NN) (EqN $m $n)))
           (^^ $xrarr $f)
           (pare (Sigma (Ty $n $NN) (EqN (&+ $m $1) $n)))))
    "由" (&\|-> (tu0 $n $e) (tu0 (&+ $n $1) $e)) "给出. 对于" $f "的这个定义, 我们有"
    (MB (&jeq (app $f (tu0 $m (ReflEqN $m))) (tu0 (&+ $m $1) (ReflEqN (&+ $m $1)))) ".")
    "因此我们可以定义"
    (MB (&:= (appl $gamma (&+ $m $1) (&+ $n $1) $e) (app (Apf $f) (appl $gamma $m $n $e))) "."))
   (H3. "嵌入" #:id "sec-11.4")
   (P "在基本定理的第二个应用中, 我们证明等价都是嵌入. "
      "嵌入的概念是集合论中单射这一概念在同伦论中的类比.")
   ((Definition #:id "e-11.4.1")
    "一个" (B "嵌入") "是这样一个映射" (Ty $f (&-> $A $B)) ", 它满足性质: 对每个"
    (Ty (&cm $x $y) $A) ","
    (MB (Ty (Apf $f) (&-> (@ (&= $x $y)) (@ (&= (app $f $x) (app $f $y))))))
    "都是等价. 我们把" $f "是嵌入的见证的类型记作" (IsEmb $f) ", 并定义"
    (MB (&:= (&emb $A $B) (Sigma (Ty $f (&-> $A $B)) (IsEmb $f))) "."))
   (P "下面这个陈述的另一种说法是, 等价的类型有等价的相等类型.")
   ((Theorem #:id "e-11.4.2")
    "任何等价都是嵌入.")
   ((proof)
    "设" (Ty $e (&simeq $A $B)) "是一个等价, 并设" (Ty $x $A) ". 我们的目标是证明对每个"
    (Ty $y $A) ","
    (MB (Ty (Apf $e) (&-> (@ (&= $x $y)) (@ (&= (app $e $x) (app $e $y))))))
    "都是等价. 根据" (Ref "e-11.2.2") ", 只需证明"
    (MB (Sigma (Ty $y $A) (&= (app $e $x) (app $e $y))))
    "是可缩的. 现在注意到有一个等价"
    (MB (Tab "right center left"
             (list (Sigma (Ty $y $A) (&= (app $e $x) (app $e $y)))
                   $simeq (Sigma (Ty $y $A) (&= (app $e $y) (app $e $x))))
             (list "" $jeq (Fib $e (app $e $x)))))
    "这是由" (Ref "e-11.1.3") "得到的, 因为对每个" (Ty $y $A) ", 映射"
    (MB (Ty $inv (&-> (@ (&= (app $e $x) (app $e $y))) (@ (&= (app $e $y) (app $e $x))))))
    "根据" (ExRef "9.1") "是等价. 根据" (Ref "e-10.4.6") ", 纤维"
    (Fib $e (app $e $x)) "是可缩的, 所以由" (ExRef "10.3") "可知类型"
    (Sigma (Ty $y $A) (&= (app $e $x) (app $e $y))) "确实是可缩的.")
   (H3. "余积的不交性" #:id "sec-11.5")
   (P "在相等类型的基本定理的第三个应用中, 我们刻画余积的相等类型. "
      "本节的目标是证明下面的定理.")
   ((Theorem #:id "e-11.5.1")
    "设" $A "和" $B "是类型. 那么对任意" (Ty (&cm $x $x^) $A) "和"
    (Ty (&cm $y $y^) $B) ", 有等价"
    (MB (Lines (&simeq (@ (&= (Inl $x) (Inl $x^))) (@ (&= $x $x^)))
               (&simeq (@ (&= (Inl $x) (Inr $y^))) $emptyT)
               (&simeq (@ (&= (Inr $y) (Inl $x^))) $emptyT)
               (&simeq (@ (&= (Inr $y) (Inr $y^))) (@ (&= $y $y^))))))
   (P "为了证明" (Ref "e-11.5.1") ", 我们首先在余积" (&+ $A $B)
      "上定义一个二元关系" $Eq-copr_AB ".")
   ((Definition #:id "e-11.5.2")
    "设" $A "和" $B "是类型. 我们通过对余积的双重归纳来定义"
    (MB (Ty $Eq-copr_AB (&-> (@ (&+ $A $B)) (@ (&+ $A $B)) $Universe)) ",")
    "规定"
    (MB (DefTab (list (EqCopr (Inl $x) (Inl $x^)) (@ (&= $x $x^)))
              (list (EqCopr (Inl $x) (Inr $y^)) $emptyT)
              (list (EqCopr (Inr $y) (Inl $x^)) $emptyT)
              (list (EqCopr (Inr $y) (Inr $y^)) (@ (&= $y $y^)))))
    "关系" $Eq-copr_AB "也被称为" (B "余积的观察相等") ".")
   ((Lemma #:id "e-11.5.3")
    (&+ $A $B) "上的观察相等关系" $Eq-copr_AB "是自反的, 因此有一个映射"
    (MB (Ty $Eq-copr-eq (Pi (Ty (&cm $s $t) (&+ $A $B)) (&-> (@ (&= $s $t)) (EqCopr $s $t)))) "."))
   ((Construction)
    "自反性项" $rho "通过对" (Ty $t (&+ $A $B)) "归纳来构造, 使用"
    (MB (Tab "right center left center left"
             (list (app $rho (Inl $x)) $:= (Refl $x) $: (EqCopr (Inl $x) (Inl $x)))
             (list (app $rho (Inr $y)) $:= (Refl $y) $: (EqCopr (Inr $y) (Inr $y))))))
   (P "为了证明" $Eq-copr-eq "是一个等价族, 我们将使用相等类型的基本定理, 即"
      (Ref "e-11.2.2") ". 因此, 我们需要证明下面的命题.")
   ((Proposition #:id "e-11.5.4")
    "对于任意" (Ty $s (&+ $A $B)) ", 全空间"
    (MB (Sigma (Ty $t (&+ $A $B)) (EqCopr $s $t)))
    "是可缩的.")
   ((proof)
    "为方便起见, 我们记" (&:= $E $Eq-copr_AB) ". 通过对" $s "归纳, 只需证明全空间"
    (MB (split16 (Sigma (Ty $t (&+ $A $B)) (appl $E (Inl $x) $t))
                 (Txt "和")
                 (Sigma (Ty $t (&+ $A $B)) (appl $E (Inr $y) $t))))
    "都是可缩的. 两个证明是类似的, 所以我们只证明左边的类型是可缩的. 根据"
    (Ref "e-9.2.9") "和" (Ref "e-9.2.10") "中给出的余积和" Σ
    "-类型的定律, 我们直接计算"
    (MB (Lines (Sigma (Ty $t (&+ $A $B)) (appl $E (Inl $x) $t))
               (Ind 1 $simeq (&+ (pare (Sigma (Ty $x^ $A) (appl $E (Inl $x) (Inl $x^))))
                                 (pare (Sigma (Ty $y^ $B) (appl $E (Inl $x) (Inr $y^))))))
               (Ind 1 $simeq (&+ (pare (Sigma (Ty $x^ $A) (&= $x $x^)))
                                 (pare (Sigma (Ty $y^ $B) $emptyT))))
               (Ind 1 $simeq (Sigma (Ty $x^ $A) (&= $x $x^)))))
    "根据" (Ref "e-10.1.4") ", 这个计算中的最后一个类型是可缩的, 所以我们得出"
    (app $E (Inl $x)) "的全空间是可缩的.")
   ((ProofOf "e-11.5.1")
    "现在应用" (Ref "e-11.2.2") "并利用" (Ref "e-11.5.4") ", 就完成了证明.")
   (H3. "结构相等原理" #:id "sec-11.6")
   (P "我们经常遇到由带有进一步结构的某些对象组成的类型. 例如, 映射"
      (Ty $f (&-> $A $B)) "在" (Ty $b $B) "处的纤维, 就是带有identification "
      (Ty $p (&= (app $f $a) $b)) "的元素" (Ty $a $A) "的类型. 这样的" (Em "结构")
      "类型遍布数学, 而对它们的相等类型有一个高效的刻画是很重要的. "
      "一般的结构类型不过是一个" Σ "-类型, 而我们要求的是它的相等类型的一个刻画.")
   (P "回忆" (Ref "e-9.3.4") ", 类型" (SxA $B) "在序对" (tu0 $a $b)
      "处的相等类型可以刻画为"
      (MB (&simeq (@ (&= (tu0 $a $b) (tu0 $x $y)))
                  (Sigma (Ty $p (&= $a $x)) (&= (appl (_ $trp $B) $p $b) $y))) ".")
      "然而, " (SxA $B)
      "的相等类型的这个刻画并不像我们希望的那样清楚和有用, 因为它用到了传送函数, "
      "而传送函数是完全泛型的. 我们的计划是利用" $A "上和" (app $B $a)
      "上的相等系统, 得到" (SxA $B) "的相等类型的一个更有用的刻画.")
   (P "为了把" (SxA $B) "的相等类型的这个刻画抽象出来, 设"
      (Ty $C (&-> $A $Universe)) "是由" (&:= (app $C $x) (@ (&= $a $x)))
      "给出的类型族, 并设"
      (MB (Ty $D (Pi (Ty $x $A) (&-> (app $B $x) (@ (&-> (app $C $x) $Universe))))))
      "是由" (&:= (appl $D $x $y $p) (&= (appl (_ $trp $B) $p $b) $y))
      "给出的类型族. 那么" $C "是" $A "上在" $a "处的一个相等系统, 而类型族"
      (&\|-> $y (appl $D $a $y $refl)) "是" (app $B $a) "上在" $b
      "处的一个相等系统. 这启发了下面的依赖相等系统的定义.")
   ((Definition #:id "e-11.6.1")
    "考虑一个类型" $A ", 它带有一个以" (Ty $a $A) "为基点的相等系统" $C
    ", 并设" (Ty $c (app $C $a)) ". 此外, 考虑" $A "上的一个类型族" $B
    ". " $C "之上在" (Ty $b (app $B $a)) "处的一个" (B "依赖相等系统")
    "由一个类型族"
    (MB (Ty $D (Pi (Ty $x $A) (&-> (app $B $x) (@ (&-> (app $C $x) $Universe))))))
    "和一个元素" (Ty $d (appl $D $a $b $c)) "组成, 使得"
    (&\|-> $y (appl $D $a $y $c)) "是在" $b "处的一个相等系统.")
   ((Theorem #:id "e-11.6.2")
    (B "[结构相等原理]") " "
    "考虑" $A "上的一个类型族" $B ", 元素" (Ty $a $A) "和" (Ty $b (app $B $a))
    ", 以及" $A "的一个带有" (Ty $c (app $C $a)) "的相等系统" $C
    ". 此外, 考虑一个类型族"
    (MB (Ty $D (Pi (Ty $x $A) (&-> (app $B $x) (@ (&-> (app $C $x) $Universe))))))
    "它带有一个元素" (Ty $d (appl $D $a $b $c)) ". 那么以下几条是等价的:"
    (Enum "i"
          (Li "以" (Ty $y (app $B $a)) "为指标的任何映射族"
              (MB (&-> (@ (&= $b $y)) (appl $D $a $y $c)))
              "都是等价族.")
          (Li "全空间"
              (MB (Sigma (Ty $y (app $B $a)) (appl $D $a $y $c)))
              "是可缩的.")
          (Li $D "是" $C "之上在" (Ty $b (app $B $a)) "处的一个依赖相等系统.")
          (Li "以" (Ty (tu0 $x $y) (SxA $B)) "为指标的任何映射族"
              (MB (&-> (@ (&= (tu0 $a $b) (tu0 $x $y)))
                       (Sigma (Ty $z (app $C $x)) (appl $D $x $y $z))))
              "都是等价族.")
          (Li "全空间"
              (MB (Sigma (Ty (tu0 $x $y) (SxA $B)) (Sigma (Ty $z (app $C $x)) (appl $D $x $y $z))))
              "是可缩的.")
          (Li "类型族"
              (MB (&\|-> (tu0 $x $y) (Sigma (Ty $z (app $C $x)) (appl $D $x $y $z))))
              "是在" (Ty (tu0 $a $b) (SxA $B)) "处的一个相等系统.")))
   ((proof)
    "根据" (Ref "e-11.2.2") ", 前三条陈述是等价的, 后三条陈述也是等价的. "
    "因此只需证明 (ii) 和 (v) 等价. 注意有一个等价"
    (MB (Tab "right center left"
             (list (Sigma (Ty (tu0 $x $y) (SxA $B)) (Sigma (Ty $z (app $C $x)) (appl $D $x $y $z)))
                   $simeq
                   (Sigma (Ty (tu0 $x $z) (SxA $C)) (Sigma (Ty $y (app $B $x)) (appl $D $x $y $z))))))
    "这个等价, 它的逆, 以及见证逆确实是逆的那些同伦, 都可以用模式匹配直接构造出来. "
    "此外, 注意类型" (SxA $C) "是可缩的, 收缩中心为" (tu0 $a $c)
    ", 因为假定了" $C "是在" (Ty $a $A) "处的一个相等系统. 因此可得"
    (MB (&simeq (Sigma (Ty (tu0 $x $y) (SxA $B)) (Sigma (Ty $z (app $C $x)) (appl $D $x $y $z)))
                (Sigma (Ty $y (app $B $a)) (appl $D $a $y $c))) "."))
   ((Example #:id "e-11.6.3")
    "借助" (Ref "e-11.6.2") "的结构相等原理, 再结合相等类型的基本定理 ("
    (Ref "e-11.2.2") "), 刻画结构的相等类型就成了完全的例行公事: 我们只需证明类型"
    (MB (split16 (SxA $C) (Txt "和") (Sigma (Ty $y (app $B $a)) (appl $D $a $y $c))))
    "是可缩的. 为了说明结构相等原理的这种用法, 我们给出映射" (Ty $f (&-> $A $B))
    "在" (Ty $b $B) "处的纤维的另一个刻画. 我们断言"
    (MB (Tab "right center left"
             (list (@ (&= (tu0 $x $p) (tu0 $y $q)))
                   $simeq (Fib (Apf $f) (&cdot $p (Inv $q))))
             (list "" $jeq (Sigma (Ty $alpha (&= $x $y)) (&= (app (Apf $f) $alpha) (&cdot $p (Inv $q)))))))
    "为了看出这一点, 我们应用" (Ref "e-11.6.2") ". 注意, 根据" (Ref "e-10.1.4") ", "
    (Sigma (Ty $y $A) (&= $x $y)) "是可缩的, 收缩中心为" (tu0 $x (Refl $x))
    ". {译注: 原文此处写作" (tu0 $x (Refl (app $f $x))) ", 应为笔误.} "
    "因此只需证明类型"
    (MB (Sigma (Ty $q (&= (app $f $x) $b)) (&= (Refl (app $f $x)) (&cdot $p (Inv $q)))))
    "是可缩的. 当然, 这个类型等价于" (Sigma (Ty $q (&= (app $f $x) $b)) (&= $p $q))
    ", 而根据" (Ref "e-10.1.4") ", 后者同样是可缩的.")
   (H3 "习题")
   ((Ex "11.1")
    (Enum "a"
          (Li "证明对每个类型" $A ", 映射" (&-> $emptyT $A) "都是嵌入.")
          (Li "证明对任意两个类型" $A "和" $B ", " (Ty $inl (&-> $A (&+ $A $B)))
              "和" (Ty $inr (&-> $B (&+ $A $B))) "都是嵌入.")
          (Li "证明" (Ty $inl (&-> $A (&+ $A $B))) "是等价当且仅当" $B
              "是空的, 并且" (Ty $inr (&-> $B (&+ $A $B))) "是等价当且仅当" $A "是空的.")))
   ((Ex "11.2")
    "考虑一个等价" (Ty $e (&simeq $A $B)) ". 对每个" (Ty $x $A) "和" (Ty $y $B)
    "构造一个等价"
    (MB (Ty (&\|-> $p $p~) (&simeq (@ (&= (app $e $x) $y)) (@ (&= $x (app (Inv $e) $y))))) ",")
    "使得对每个" (Ty $p (&= (app $e $x) $y)) ", 三角形"
    (CD 260 130
        `((l . ,(N 50 25 (app $e $x) #:w 40))
          (r . ,(N 200 25 (app $e (app (Inv $e) $y)) #:w 70))
          (b . ,(N 200 105 $y #:w 16)))
        (E2 'l 'r (sm (app (Apf $e) $p~)))
        (E2 'l 'b (sm $p) #:side 1)
        (E2 'r 'b (sm (app $G $y)) #:side -1 #:d 22))
    "交换. 在这个图中, 同伦" (Ty $G (&htpy (&circ $e (Inv $e)) $id)) "是见证"
    (Inv $e) "是" $e "的截面的那个同伦.")
   ((Ex "11.3")
    "证明对任意" (Ty (&cm $f $g) (&-> $A $B)) ","
    (MB (&-> (@ (&htpy $f $g)) (@ (&<-> (IsEmb $f) (IsEmb $g)))) "."))
   ((Ex "11.4")
    "考虑一个交换三角形"
    triangle-ABX.svg
    "其中" (Ty $H (&htpy $f (&circ $g $h))) "."
    (Enum "a"
          (Li "假设" $g "是嵌入. 证明" $f "是嵌入当且仅当" $h "是嵌入.")
          (Li "假设" $h "是等价. 证明" $f "是嵌入当且仅当" $g "是嵌入.")))
   ((Ex "11.5")
    "考虑两个嵌入" (Ty $f (&emb $A $B)) "和" (Ty $g (&emb $B $C)) ". 证明以下几条是等价的:"
    (Enum "i"
          (Li "复合" (&circ $g $f) "是等价.")
          (Li $f "和" $g "都是等价.")))
   ((Ex "11.6")
    "考虑两个映射" (Ty $f (&-> $A $C)) "和" (Ty $g (&-> $B $C)) ". 用"
    (ExRef "11.1" "(b)") "证明以下几条是等价的:"
    (Enum "i"
          (Li "映射" (Ty (bra0 (&cm $f $g)) (&-> (&+ $A $B) $C)) "是嵌入.")
          (Li $f "和" $g "都是嵌入, 并且对所有" (Ty $a $A) "和" (Ty $b $B) ","
              (MB (&!= (app $f $a) (app $g $b)) "."))))
   ((Ex "11.7")
    "考虑两个映射" (Ty $f (&-> $A $A^)) "和" (Ty $g (&-> $B $B^)) "."
    (Enum "a"
          (Li "证明如果映射"
              (MB (Ty (&+ $f $g) (&-> (@ (&+ $A $B)) (@ (&+ $A^ $B^)))))
              "是等价, 那么" $f "和" $g "也都是等价 (这是" (ExRef "9.6" "(d)") "的逆命题).")
          (Li "证明" (&+ $f $g) "是嵌入当且仅当" $f "和" $g "都是嵌入.")))
   ((Ex "11.8")
    (Enum "a"
          (Li "设" (Ty (&cm $f $g) (Pi (Ty $x $A) (&-> (app $B $x) (app $C $x))))
              "是两个映射族. 证明"
              (MB (&-> (pare (Pi (Ty $x $A) (&htpy (app $f $x) (app $g $x))))
                       (pare (&htpy (Tot $f) (Tot $g)))) "."))
          (Li "设" (Fam $f $B $C) ", 并设"
              (Ty $g (Pi (Ty $x $A) (&-> (app $C $x) (app $D $x)))) ". 证明"
              (MB (&htpy (Tot (Lam $x (&circ (app $g $x) (app $f $x))))
                         (&circ (Tot $g) (Tot $f))) "."))
          (Li "对于" $A "上的任意类型族" $B ", 证明"
              (MB (&htpy (Tot (Lam $x (_ $id (app $B $x)))) $id) "."))
          (Li "设" (Ty $a $A) ", 并设" $B "是" $A "上的一个类型族. 用" (ExRef "10.2")
              "证明: 如果每个" (app $B $x) "都是" (&= $a $x) "的收缩核, 那么对每个"
              (Ty $x $A) ", " (app $B $x) "都等价于" (&= $a $x) ".")
          (Li "由此得出: 对于任意映射族"
              (MB (Ty $f (Pi (Ty $x $A) (Ax= $a))) ",")
              "如果每个" (app $f $x) "都有截面, 那么" $f "是一个等价族.")))
   ((Ex "11.9")
    "用" (ExRef "11.8") "证明: 对于任意映射" (Ty $f (&-> $A $B)) ", 如果对每个"
    (Ty (&cm $x $y) $A) ","
    (MB (Ty (Apf $f) (&-> (@ (&= $x $y)) (@ (&= (app $f $x) (app $f $y))))))
    "都有截面, 那么" $f "是嵌入.")
   ((Ex "11.10")
    "(Shulman) 我们说一个映射" (Ty $f (&-> $A $B)) "是" (B "路径分裂的")
    ", 如果" $f "有截面, 并且对每个" (Ty (&cm $x $y) $A) ", 映射"
    (MB (Ty (appl (Apf $f) $x $y) (&-> (@ (&= $x $y)) (@ (&= (app $f $x) (app $f $y))))))
    "也有截面. 我们把类型"
    (MB (&c* (Sec $f) (Pi (Ty (&cm $x $y) $A) (Sec (appl (Apf $f) $x $y)))))
    "记作" (app $is-path-split $f) ". 证明对于任意映射" (Ty $f (&-> $A $B))
    ", 以下几条是等价的:"
    (Enum "i"
          (Li "映射" $f "是等价.")
          (Li "映射" $f "是路径分裂的.")))
   ((Ex "11.11")
    "考虑一个三角形"
    triangle-ABX.svg
    "以及一个见证这个三角形交换的同伦" (Ty $H (&htpy $f (&circ $g $h))) "."
    (Enum "a"
          (Li "构造一个映射族"
              (MB (Ty (appl $fib-triangle $h $H)
                      (Pi (Ty $x $X) (&-> (Fib $f $x) (Fib $g $x)))) ",")
              "使得正方形"
              (CD 460 130
                  `((tl . ,(N 70 25 (Sigma (Ty $x $X) (Fib $f $x)) #:w 90))
                    (tr . ,(N 390 25 (Sigma (Ty $x $X) (Fib $g $x)) #:w 90))
                    (bl . ,(N 70 105 $A #:w 16))
                    (br . ,(N 390 105 $B #:w 16)))
                  (E 'tl 'tr (sm (Tot (appl $fib-triangle $h $H))) #:lw 160)
                  (E 'tl 'bl #f)
                  (E 'tr 'br #f)
                  (E 'bl 'br (sm $h) #:side 1))
              "交换, 其中竖直的映射是" (ExRef "10.8") "中构造的那些映射.")
          (Li "证明" $h "是等价当且仅当" (appl $fib-triangle $h $H) "是一个等价族.")))
   (H2. "命题, 集合, 以及更高的截断层级" #:id "ch-12")
   (P "数学的集合论基础分两个阶段建立. 第一个阶段是规定一阶逻辑的形式系统; "
      "第二个阶段是在这个形式系统中给出集合论的公理化. "
      "与集合论不同, 类型论本身就是一个形式系统. "
      "由推理规则给出的依赖类型的逻辑, 就是我们所需要的全部.")
   (P "然而, 尽管类型论并不建立在一阶逻辑这样的单独的逻辑系统之上, "
      "我们仍然可以通过把某些类型认作命题, 在类型论中找到逻辑. "
      "注意, 一阶逻辑的命题有一个有时相当有用的优点: "
      "一阶逻辑不提供任何方法来区分同一个命题的任意两个证明. "
      "因此我们说, 类型论中的命题就是那些至多有一个元素的类型.")
   (P "这个条件可以用相等类型来表达: 任意两个元素必定相等. "
      "这样的类型的例子包括空类型" $emptyT "和单位类型" $unit
      ". 我们把这样的类型称为命题. 命题是有用的, 因为如果我们知道某个类型是命题, "
      "我们就知道它的任何居留元都是相等的.")
   (P "许多重要的条件, 例如一个映射是等价这一条件, 都会被证明是命题. "
      "这一事实意味着两个等价" (&simeq $A $B) "相等, 当且仅当它们的底层映射"
      (&-> $A $B) "相等. 然而, " (Q "是等价")
      "是一个命题这一断言需要函数外延性, 这是下一章的主题.")
   (P "在本章中, 我们以另一种方式使用命题的想法. 在建立了命题的一些基本性质之后, "
      "我们将把" (Em "集合") "引入为那些相等类型都是命题的类型. "
      "这再次让人想起集合论中的情形, 在那里相等是一阶逻辑中的一个谓词. 我们将在"
      (Ref "e-12.3.2") "中看到自然数的类型是一个集合.")
   (P "接下来, 有人可能会问那些相等类型都是" (Em "集合") "的类型. 这样的类型被称为"
      (Em "1-类型") ". 以这种方式产生了一整个特殊类型的层次结构, 其中一个类型被称为"
      (@ $k+1) "-类型, 如果它的相等类型都是" $k
      "-类型. 由于1-类型的相等类型都是集合, 我们看到集合事实上是0-类型. "
      "大部分数学都发生在这个层级上, 即集合的层级. "
      "更高层级中的类型, 以及不属于这个层次结构中任何有限层级的类型, "
      "在综合同伦论中被广泛地研究.")
   (P "然而, 我们也可以再往下走一步: 由于集合的相等类型都是命题, 我们看到命题是"
      (@ $-1) "-类型. 此外, 命题的相等类型都是可缩的. 因此在这个层次结构的底部, "
      "我们找到了作为" (@ $-2) "-类型的可缩类型. 再往下走就没有意义了, "
      "因为我们在" (ExRef "10.1") "中已经看到, 可缩类型的相等类型仍然是可缩的.")
   (H3. "命题" #:id "sec-12.1")
   ((Definition #:id "e-12.1.1")
    "一个类型" $A "被称为一个" (B "命题") ", 如果它的相等类型都是可缩的, "
    "即如果它带有一个类型为"
    (MB (&:= (IsProp $A) (Pi (Ty (&cm $x $y) $A) (IsContr (&= $x $y)))))
    "的项. 给定一个宇宙" $Universe ", 我们定义" $Prop_U
    "为所有小命题的类型, 即"
    (MB (&:= $Prop_U (Sigma (Ty $X $Universe) (IsProp $X))) "."))
   ((Example #:id "e-12.1.2")
    "根据" (ExRef "10.1") ", 任何可缩类型都是命题. 特别地, 单位类型是命题. "
    "空类型也是命题, 因为由空类型的归纳原理, 我们有"
    (MB (Pi (Ty (&cm $x $y) $emptyT) (IsContr (&= $x $y))) "."))
   (P "类型" $A "上有许多条件与" $A "是命题这一条件等价. "
      "在下面的命题中, 我们陈述四个这样的条件.")
   ((Proposition #:id "e-12.1.3")
    "设" $A "是一个类型. 那么以下几条是等价的:"
    (Enum "i"
          (Li "类型" $A "是命题.")
          (Li "类型" $A "的任意两个项都可以被identify, 即有一个类型为"
              (MB (&:= (app $is-prop^ $A) (Pi (Ty (&cm $x $y) $A) (&= $x $y))))
              "的依赖函数.")
          (Li "只要类型" $A "有居留元, 它就是可缩的, 即有一个类型为"
              (MB (&-> $A (IsContr $A)))
              "的函数.")
          (Li "映射" (Ty $const_star (&-> $A $unit)) "是嵌入.")))
   ((proof)
    "如果" $A "是命题, 那么我们可以用" $A
    "的相等类型的收缩中心来identify " $A "中的任意两个项. 这表明 (i) 蕴涵 (ii)."
    (Br)
    "为了证明 (ii) 蕴涵 (iii), 假设" $A "带有"
    (Ty $p (Pi (Ty (&cm $x $y) $A) (&= $x $y))) ". 那么对于任意" (Ty $x $A)
    ", 依赖函数" (Ty (app $p $x) (Pi (Ty $y $A) (&= $x $y))) "是" $A
    "的一个收缩. 于是我们得到函数"
    (MB (Ty (Lam $x (tu0 $x (app $p $x))) (&-> $A (IsContr $A))) ".")
    "为了证明 (iii) 蕴涵 (iv), 假设" (&-> $A (IsContr $A))
    ". 我们首先做一个简单的观察: 对于任意映射" (Ty $f (&-> $X $Y)) ", 有"
    (MB (&-> (@ (&-> $X (IsEmb $f))) (IsEmb $f)) ",")
    "所以只需证明" (&-> $A (IsEmb $const_star)) ". 而假设我们有" (Ty $x $A)
    ", 由假设可知" $A "是可缩的. 因此由" (ExRef "10.3") "可知映射"
    (Ty $const_star (&-> $A $unit)) "是等价, 而根据" (Ref "e-11.4.2")
    ", 任何等价都是嵌入."
    (Br)
    "为了证明 (iv) 蕴涵 (i), 注意如果" (&-> $A $unit) "是嵌入, 那么" $A
    "的相等类型都等价于可缩类型, 因此它们必定是可缩的.")
   (P "命题的一个有用的特点是, 为了在命题之间构造一个等价" (Ty $e (&simeq $P $Q))
      ", 只需构造它们之间来回的映射.")
   ((Proposition #:id "e-12.1.4")
    "两个命题" $P "和" $Q "之间的映射" (Ty $f (&-> $P $Q))
    "是等价, 当且仅当存在一个映射" (Ty $g (&-> $Q $P))
    ". 因此, 对于任意两个命题" $P "和" $Q ", 我们有"
    (MB (&<-> (@ (&simeq $P $Q)) (@ (&<-> $P $Q))) "."))
   ((proof)
    "当然, 如果我们有一个等价" (Ty $e (&simeq $P $Q)) ", 那么就得到了" $P "和" $Q
    "之间来回的映射. 因此还需证明"
    (MB (&-> (@ (&<-> $P $Q)) (@ (&simeq $P $Q))) ".")
    "假设我们有" (Ty $f (&-> $P $Q)) "和" (Ty $g (&-> $Q $P))
    ". 那么由" $P "和" $Q "中任意两个元素都可以被identify这一事实, 我们得到同伦"
    (&htpy (&circ $f $g) $id) "和" (&htpy (&circ $g $f) $id) ". 因此" $f
    "是一个以" $g "为逆的等价.")
   (H3. "子类型" #:id "sec-12.2")
   (P "在集合论中, 一个集合" $y "被称为一个集合" $x "的子集, 如果" $y "的任何元素都是"
      $x "的元素, 即如果条件"
      (MB (: (_ $forall $z) (&-> (@ (&in $z $y)) (@ (&in $z $x)))))
      "成立. 我们已经指出, 类型论与集合论的不同之处在于, "
      "类型论中的项带有" (Em "唯一的") "类型. 此外, 在集合论中, 对于任意两个集合" $x "和" $y
      ", 命题" (&in $x $y) "都是良形的, 而在类型论中, 我们只能通过以一种得出结论"
      (Ty $a $A) "的方式应用类型论的推理规则, 来判断" (Ty $a $A)
      ". 由于这些差异, 我们必须找到一种不同的方式来谈论子类型.")
   (P "注意, 在集合论中, 集合" $x "的子集与" $x
      "上的" (Em "谓词") "之间有一个对应. " $x "上的谓词不过是一个随元素" (&in $z $x)
      "变化的命题" (app $P $z) ". 事实上, 如果" $y "是" $x
      "的一个子集, 那么对应的谓词就是命题" (&in $z $y) ". 反过来, 如果" $P "是" $x
      "上的一个谓词, 那么我们得到" $x "的子集"
      (MB (cur0 (: (&in $z $x) $\| (app $P $z))) ".")
      "这一观察启发我们, 在类型论中应当把类型" $A "的子类型定义为" $A
      "上的一族命题.")
   ((Definition #:id "e-12.2.1")
    $A "上的一个类型族" $B "被称为" $A "的一个" (B "子类型")
    ", 如果对每个" (Ty $x $A) ", 类型" (app $B $x) "都是命题. 当" $B "是" $A
    "的子类型时, 我们也说" (app $B $x) "是" (Ty $x $A) "的一个" (B "性质") ".")
   (P "子类型之所以重要而有用, 原因之一是对于" $A "的一个子类型中的任意"
      (MB (Ty (&cm (tu0 $x $p) (tu0 $y $q)) (Sigma (Ty $x $A) (app $P $x))) ",")
      "我们有" (&= (tu0 $x $p) (tu0 $y $q)) "当且仅当" (&= $x $y)
      ". 换言之, " $A "的子类型的两个项相等, 当且仅当它们作为" $A
      "的项相等. 这一事实可以用嵌入来恰当地表达: 我们断言, 对于" $A
      "的任意子类型" $P ", 投影映射"
      (MB (Ty $pr_1 (&-> (pare (Sigma (Ty $x $A) (app $P $x))) $A)))
      "是嵌入. 这一断言可以稍加加强. 我们将证明以下两个密切相关的事实:"
      (Enum "i"
            (Li "映射" (Ty $f (&-> $A $B)) "是嵌入当且仅当它的纤维都是命题.")
            (Li $A "上的类型族" $B "是" $A "的子类型, 当且仅当投影映射"
                (MB (&-> (pare (SxA $B)) $A))
                "是嵌入."))
      "第一个事实类似于一个映射是等价当且仅当它的纤维都是可缩的这一事实, 我们在"
      (Ref "e-10.3.5") "和" (Ref "e-10.4.6")
      "中见过后者. 为了证明上述断言, 我们需要命题在等价下封闭这一事实.")
   ((Lemma #:id "e-12.2.2")
    "设" $A "和" $B "是类型, 并设" (Ty $e (&simeq $A $B)) ". 那么我们有"
    (MB (&<-> (IsProp $A) (IsProp $B)) "."))
   ((proof)
    "我们将证明" (IsProp $B) "蕴涵" (IsProp $A) ". 这就足够了, 因为由"
    (Ty (Inv $e) (&-> $B $A)) "也是等价这一事实可以得到逆命题."
    (Br)
    "由于假定了" $e "是等价, 根据" (Ref "e-11.4.2") ", 对任意" (Ty (&cm $x $y) $A) ","
    (MB (Ty (Apf $e) (&-> (@ (&= $x $y)) (@ (&= (app $e $x) (app $e $y))))))
    "都是等价. 如果" $B "是命题, 那么特别地, 对任意" (Ty (&cm $x $y) $A) ", 类型"
    (&= (app $e $x) (app $e $y)) "都是可缩的, 所以由" (Ref "e-10.4.6") "即得断言.")
   ((Theorem #:id "e-12.2.3")
    "考虑一个映射" (Ty $f (&-> $A $B)) ". 以下几条是等价的:"
    (Enum "i"
          (Li "映射" $f "是嵌入.")
          (Li "对每个" (Ty $b $B) ", 纤维" (Fib $f $b) "都是命题.")))
   ((proof)
    "根据相等类型的基本定理, " $f "是嵌入当且仅当对每个" (Ty $y $A) ","
    (MB (Sigma (Ty $x $A) (&= (app $f $x) (app $f $y))))
    "都是可缩的. 换言之, " $f "是嵌入当且仅当对每个" (Ty $y $A) ", "
    (Fib $f (app $f $y)) "都是可缩的. 注意, 对任意" (Ty $b $B) "和"
    (Ty $p (&= (app $f $y) $b)) ", 通过沿着" $p "传送, 我们得到等价"
    (MB (&simeq (Fib $f (app $f $y)) (Fib $f $b)) ".")
    "因此由" (Ref "e-12.2.2") "可知, " (Fib $f (app $f $y)) "对每个" (Ty $y $A)
    "都是可缩的, 当且仅当" (Fib $f $b) "对每个" (Ty $y $A) "以及每个使得"
    (Ty $p (&= (app $f $y) $b)) "的" (Ty $b $B)
    "都是可缩的. 后一个条件成立当且仅当对任意" (Ty $b $B) ", 我们有"
    (MB (&-> (Fib $f $b) (IsContr (Fib $f $b))) ",")
    "而根据" (Ref "e-12.1.3") ", 这等价于每个" (Fib $f $b) "都是命题这一条件.")
   ((Corollary #:id "e-12.2.4")
    "考虑" $A "上的一个类型族" $B ". 以下几条是等价的:"
    (Enum "i"
          (Li "映射" (Ty $pr_1 (&-> (@ (SxA $B)) $A)) "是嵌入.")
          (Li "对每个" (Ty $x $A) ", 类型" (app $B $x) "都是命题.")))
   ((proof)
    "这个推论可以立即从" (ExRef "10.7") "得到, 我们在那里证明了"
    (MB (&simeq (Fib $pr_1 $x) (app $B $x)) "."))
   (H3. "集合" #:id "sec-12.3")
   ((Definition #:id "e-12.3.1")
    "一个类型" $A "被称为一个" (B "集合") ", 如果它的相等类型都是命题, "
    "即如果它带有一个类型为"
    (MB (&:= (IsSet $A) (Pi (Ty (&cm $x $y) $A) (IsProp (&= $x $y)))))
    "的项.")
   ((Example #:id "e-12.3.2")
    "自然数的类型是一个集合. 为了看出这一点, 回忆" (Ref "e-11.3.1")
    ", 对每个" (Ty (&cm $m $n) $NN) ", 我们有一个等价"
    (MB (&simeq (@ (&= $m $n)) (EqN $m $n)) ".")
    "因此只需证明每个" (EqN $m $n) "都是命题. 这很容易通过对" $m "和" $n
    "两者归纳得到.")
   ((Proposition #:id "e-12.3.3")
    "考虑一个类型" $A ". 以下几条是等价的:"
    (Enum "i"
          (Li "类型" $A "是集合.")
          (Li "类型" $A "满足" (B "公理K") ", 即它带有一个类型为"
              (MB (&:= (app $axiom-K $A)
                       (Pi (Ty $x $A) (Pi (Ty $p (&= $x $x)) (&= (Refl $x) $p)))))
              "的项.")))
   ((proof)
    "如果" $A "是集合, 那么" (&= $x $x) "是命题, 所以它的任意两个元素都相等. "
    "这就蕴涵了公理K."
    (Br)
    "反过来, 如果" $A "满足公理K, 那么对任意" (Ty (&cm $p $q) (&= $x $y))
    ", 我们有" (&= (&cdot $p (Inv $q)) (Refl $x)) ", 因此" (&= $p $q)
    ". 这表明" (&= $x $y) "是命题, 因此" $A "是集合.")
   ((Theorem #:id "e-12.3.4")
    "设" $A "是一个类型, 并设" (Ty $R (&-> $A $A $Universe)) "是" $A
    "上的一个二元关系, 满足"
    (Enum "i"
          (Li "每个" (appl $R $x $y) "都是命题,")
          (Li $R "是自反的, 由" (Ty $rho (Pi (Ty $x $A) (appl $R $x $x))) "见证,")
          (Li "对每个" (Ty (&cm $x $y) $A) ", 有一个映射"
              (MB (&-> (appl $R $x $y) (@ (&= $x $y))) ".")))
    "那么任何映射族"
    (MB (Pi (Ty (&cm $x $y) $A) (&-> (@ (&= $x $y)) (appl $R $x $y))))
    "都是等价族. 因此, 类型" $A "是集合.")
   ((proof)
    "设" (Ty $f (Pi (Ty (&cm $x $y) $A) (&-> (appl $R $x $y) (@ (&= $x $y)))))
    ". 由于假定了" $R "是自反的, 我们也有一族映射"
    (MB (Ty (IndEq $x (app $rho $x)) (Pi (Ty $y $A) (&-> (@ (&= $x $y)) (appl $R $x $y)))) ".")
    "由于假定了每个" (appl $R $x $y) "都是命题, 由此可知每个" (appl $R $x $y)
    "都是" (&= $x $y) "的收缩核. 因此" (Sigma (Ty $y $A) (appl $R $x $y)) "是"
    (Sigma (Ty $y $A) (&= $x $y)) "的收缩核, 而后者是可缩的. 我们得出"
    (Sigma (Ty $y $A) (appl $R $x $y)) "是可缩的, 因此任何映射族"
    (MB (Pi (Ty $y $A) (&-> (@ (&= $x $y)) (appl $R $x $y))))
    "都是等价族."
    (Br)
    "现在也可以得出" $A "是集合, 因为它的相等类型都等价于命题, 因此根据"
    (Ref "e-12.2.2") ", 它们都是命题.")
   ((Theorem #:id "e-12.3.5")
    (B "[Hedberg]") " "
    "任何具有可判定相等的类型都是集合.")
   ((proof)
    "设" $A "是一个类型, 并设"
    (Ty $d (Pi (Ty (&cm $x $y) $A) (&+ (@ (&= $x $y)) (@ (&!= $x $y)))))
    "是" $A "具有可判定相等的见证. 此外, 设" $Universe "是一个包含类型" $A
    "的宇宙. 我们将通过应用" (Ref "e-12.3.4") "来证明" $A "是集合."
    (Br)
    "对每个" (Ty (&cm $x $y) $A) ", 我们首先定义一个类型族"
    (Ty (appl $R^ $x $y) (&-> (@ (&+ (@ (&= $x $y)) (@ (&!= $x $y)))) $Universe))
    "为"
    (MB (DefTab (list (appl $R^ $x $y (Inl $p)) $unit)
              (list (appl $R^ $x $y (Inr $p)) $emptyT)))
    "注意, 对每个" (Ty (&cm $x $y) $A) "和" (Ty $q (&+ (@ (&= $x $y)) (@ (&!= $x $y))))
    ", " (appl $R^ $x $y $q) "都是命题. 现在我们定义"
    (&:= (appl $R $x $y) (appl $R^ $x $y (appl $d $x $y))) ". 那么" $R "是" $A
    "上的一个自反的二元关系, 并且每个" (appl $R $x $y) "都是命题. 因此, 为了应用"
    (Ref "e-12.3.4") ", 还需证明" $R "蕴涵相等."
    (Br)
    "由于" $R "被定义为" $R^ "的一个实例, 只需对每个"
    (Ty $q (&+ (@ (&= $x $y)) (@ (&!= $x $y)))) "构造一个函数"
    (MB (Ty (app $f $q) (&-> (app $R^ $q) (@ (&= $x $y)))) ".")
    "这样的函数定义为"
    (MB (DefTab (list (appl $f (Inl $p) $r) $p)
              (list (appl $f (Inr $p) $r) (app $ex-falso $r)))))
   (H3. "一般的截断层级" #:id "sec-12.4")
   (P "考虑宇宙" $Universe "中的一个类型" $A ". 条件"
      (MB (DefTab (list (IsContr $A) (Sigma (Ty $a $A) (Pi (Ty $x $A) (&= $a $x))))
                (list (IsProp $A) (Pi (Ty (&cm $x $y) $A) (IsContr (&= $x $y))))
                (list (IsSet $A) (Pi (Ty (&cm $x $y) $A) (IsProp (&= $x $y))))))
      "定义了截断层级的层次结构的最初几层. 这个层次结构从可缩类型的层级开始, "
      "我们称之为层级" $-2 ". 下一个层级是命题的层级, 而在层级0上的是集合.")
   (P "截断层级的指标类型将等价于大于" $-2 "的整数的类型" (_ $ZZ (: $>= $-2))
      ", 它是一个归纳类型" $TT ", 带有构造子"
      (MB (Lines (Ty (_ $-2 $TT) $TT)
                 (Ty (_ $succ $TT) (&-> $TT $TT))))
      "自然的包含映射" (Ty $i (&-> $NN $TT)) "递归地定义为"
      (MB (DefTab (list (app $i $0_NN) (app (_ $succ $TT) (app (_ $succ $TT) (_ $-2 $TT))))
                (list (app $i (app $succ_N $n)) (app (_ $succ $TT) (app $i $n)))))
      "当然, 我们将简单地把" (_ $-2 $TT) "写作" $-2 ", 把" (app (_ $succ $TT) $k)
      "写作" $k+1 ".")
   ((Definition #:id "e-12.4.1")
    "我们递归地定义" (Ty $is-trunc (&-> $TT $Universe $Universe)) ":"
    (MB (DefTab (list (IsTrunc $-2 $A) (IsContr $A))
              (list (IsTrunc $k+1 $A) (Pi (Ty (&cm $x $y) $A) (IsTrunc $k (&= $x $y))))))
    "对于任意类型" $A ", 如果有一个类型为" (IsTrunc $k $A) "的项, 我们就说" $A "是"
    (B $k "-截断的") ", 或者说它是一个" (B $k "-类型")
    ". 我们还说一个类型" $A "是一个" (B "真" (@ $k+1) "-类型") ", 如果" $A
    "是一个" (@ $k+1) "-类型而不是一个" $k "-类型."
    (Br)
    "给定一个宇宙" $Universe ", 我们定义" $k "-截断类型的宇宙"
    (^ $Universe (: $<= $k)) "为"
    (MB (&:= (^ $Universe (: $<= $k)) (Sigma (Ty $X $Universe) (IsTrunc $k $X))) ".")
    "此外, 我们说一个映射" (Ty $f (&-> $A $B)) "是" $k "-截断的, 如果它的纤维都是"
    $k "-截断的.")
   ((Remark #:id "e-12.4.2")
    "在" $is-trunc "的定义中, 关于宇宙有一个微妙之处. 注意截断层级是相对于一个宇宙"
    $Universe "定义的. 因此, 完全精确地说, 我们应当把相对于宇宙" $Universe
    "定义的类型" (IsTrunc $k $A) "写作" (app (_^ $is-trunc $k $Universe) $A)
    ". 如果" $A "也包含在第二个宇宙" $V:script "中, 那么问"
    (MB (&<-> (app (_^ $is-trunc $k $Universe) $A) (app (_^ $is-trunc $k $V:script) $A)))
    "是否成立是合理的. 一个简单的归纳论证表明确实如此, 其中基础情形由判断相等"
    (MB (Lines (&jeq (app (_^ $is-trunc $-2 $Universe) $A)
                     (Sigma (Ty $x $A) (Pi (Ty $y $A) (&= $x $y))))
               (&jeq (app (_^ $is-trunc $-2 $V:script) $A)
                     (Sigma (Ty $x $A) (Pi (Ty $y $A) (&= $x $y))))))
    "得到. 因此, 在考虑一个类型的截断性时, 我们可以放心地省略对宇宙的明确提及.")
   (P "我们在下面的定理中证明截断层级是逐层包含的.")
   ((Proposition #:id "e-12.4.3")
    "如果" $A "是一个" $k "-类型, 那么" $A "也是一个" (@ $k+1) "-类型.")
   ((proof)
    "我们在" (Ref "e-12.1.2") "中已经看到可缩类型都是命题. 这证明了基础情形. "
    "对于归纳步骤, 注意如果任何" $k "-类型也都是" (@ $k+1) "-类型, 那么任何"
    (@ $k+1) "-类型都是" (@ $k+2) "-类型, 因为它的相等类型都是" $k
    "-类型, 因而都是" (@ $k+1) "-类型.")
   (P "从" (Ref "e-12.4.3") "的证明可以直接看出, " $k "-类型的相等类型也都是" $k "-类型.")
   ((Corollary #:id "e-12.4.4")
    "如果" $A "是一个" $k "-类型, 那么它的相等类型也都是" $k "-类型.")
   ((Proposition #:id "e-12.4.5")
    "如果" (Ty $e (&simeq $A $B)) "是一个等价, 并且" $B "是一个" $k
    "-类型, 那么" $A "也是.")
   ((proof)
    "我们在" (ExRef "10.3") "中已经看到, 如果" $B "是可缩的并且"
    (Ty $e (&simeq $A $B)) "是一个等价, 那么" $A "也是可缩的. 这证明了基础情形."
    (Br)
    "对于归纳步骤, 假设" $k "-类型在等价下是稳定的, 并考虑" (Ty $e (&simeq $A $B))
    ", 其中" $B "是一个" (@ $k+1) "-类型. 在" (Ref "e-11.4.2") "中我们已经看到, 对任意"
    (&cm $x $y) ","
    (MB (Ty (Apf $e) (&-> (@ (&= $x $y)) (@ (&= (app $e $x) (app $e $y))))))
    "都是等价. 注意" (&= (app $e $x) (app $e $y)) "是一个" $k
    "-类型, 所以由归纳假设可知" (&= $x $y) "是一个" $k "-类型. 这证明了" $A "是一个"
    (@ $k+1) "-类型.")
   ((Corollary #:id "e-12.4.6")
    "如果" (Ty $f (&-> $A $B)) "是一个嵌入, 并且" $B "是一个" (@ $k+1)
    "-类型, 那么" $A "也是.")
   ((proof)
    "根据" $f "是嵌入这一假设, 函数在路径上的作用"
    (MB (Ty (Apf $f) (&-> (@ (&= $x $y)) (@ (&= (app $f $x) (app $f $y))))))
    "对每个" (Ty (&cm $x $y) $A) "都是等价. 由于假定了" $B "是一个" (@ $k+1)
    "-类型, 可知对每个" (Ty (&cm $x $y) $A) ", " (&= (app $f $x) (app $f $y))
    "都是一个" $k "-类型. 因此根据" (Ref "e-12.4.5") ", 我们得出对每个"
    (Ty (&cm $x $y) $A) ", " (&= $x $y) "都是一个" $k "-类型. 换言之, " $A
    "是一个" (@ $k+1) "-类型.")
   (P "我们以一个刻画" (@ $k+1) "-截断映射的定理来结束本节. 注意它推广了"
      (Ref "e-12.2.3") ", 后者断言一个映射是嵌入当且仅当它的纤维都是命题.")
   ((Theorem #:id "e-12.4.7")
    "设" (Ty $f (&-> $A $B)) "是一个映射. 以下几条是等价的:"
    (Enum "i"
          (Li "映射" $f "是" (@ $k+1) "-截断的.")
          (Li "对每个" (Ty (&cm $x $y) $A) ", 映射"
              (MB (Ty (Apf $f) (&-> (@ (&= $x $y)) (@ (&= (app $f $x) (app $f $y))))))
              "都是" $k "-截断的.")))
   ((proof)
    "首先我们证明对任意" (Ty (&cm $s $t) (Fib $f $b)) ", 有一个等价"
    (MB (&simeq (@ (&= $s $t)) (Fib (Apf $f) (&cdot (Pr2 $s) (Inv (Pr2 $t))))) ".")
    "我们通过对" $s "和" $t "做" Σ "-归纳来证明这一点, 然后计算"
    (MB (Tab "right center left"
             (list (@ (&= (tu0 $x $p) (tu0 $y $q))) $simeq (appl (_ $Eq-fib $f) (tu0 $x $p) (tu0 $y $q)))
             (list "" $jeq (Sigma (Ty $alpha (&= $x $y)) (&= $p (&cdot (app (Apf $f) $alpha) $q))))
             (list "" $simeq (Sigma (Ty $alpha (&= $x $y)) (&= (&cdot (app (Apf $f) $alpha) $q) $p)))
             (list "" $simeq (Sigma (Ty $alpha (&= $x $y)) (&= (app (Apf $f) $alpha) (&cdot $p (Inv $q)))))
             (list "" $jeq (Fib (Apf $f) (&cdot $p (Inv $q))))))
    "根据这些等价, 如果" (Apf $f) "是" $k "-截断的, 那么对每个"
    (Ty (&cm $s $t) (Fib $f $b)) ", 相等类型" (&= $s $t) "都等价于一个" $k
    "-截断的类型, 因此根据" (Ref "e-12.4.5") "我们得到" $f "是" (@ $k+1) "-截断的."
    (Br)
    "对于逆命题, 注意我们有等价"
    (MB (&simeq (Fib (Apf $f) $p) (@ (&= (tu0 $x $p) (tu0 $y (Refl (app $f $y)))))) ".")
    "由此可知, 如果" $f "是" (@ $k+1) "-截断的, 那么对任意"
    (Ty $p (&= (app $f $x) (app $f $y))) ", " (Fib $f (app $f $y)) "中的相等类型"
    (&= (tu0 $x $p) (tu0 $y (Refl (app $f $y)))) "都是" $k "-截断的. 根据"
    (Ref "e-12.4.5") ", 我们得出纤维" (Fib (Apf $f) $p) "是" $k "-截断的.")
   (H3 "习题")
   ((Ex "12.1")
    "应用" (Ref "e-12.3.4") ", 并利用" (ExRef "6.2") "中定义的" $bool
    "上的观察相等, 证明" $bool "是集合.")
   ((Ex "12.2")
    "回忆一个" (B "偏序集 (poset)") "被定义为一个类型" $A ", 它带有一个关系"
    (MB (Ty (&<= $blank $blank) (&-> $A (@ (&-> $A $Prop_U)))))
    "这个关系是自反的, 反对称的且传递的. 证明任何偏序集的底层类型都是集合.")
   ((Ex "12.3")
    (Enum "a"
          (Li "证明任何到集合" $B "中的单射" (Ty $f (&-> $A $B))
              "都是嵌入, 并得出在这种情况下" $A "自动是集合.")
          (Li "证明对每个" (Ty $m $NN) ", " (&\|-> $n (&+ $m $n))
              "都是嵌入. 此外, 得出有一个等价"
              (MB (&simeq (@ (&<= $m $n)) (Sigma (Ty $k $NN) (&= (&+ $m $k) $n))) "."))
          (Li "证明对每个非零的数" (Ty $m $NN) ", " (&\|-> $n (&i* $m $n))
              "都是嵌入. 得出对每个使得" (&> $d $0) "的" (Ty (&cm $d $n) $NN)
              ", 整除关系"
              (MB (: $d $\| $n))
              "都是命题.")))
   ((Ex "12.4")
    (Enum "a"
          (Li "证明对任意两个可缩类型" $A "和" $B ", 余积" (&+ $A $B) "都不是可缩的.")
          (Li "证明对任意两个命题" $P "和" $Q ", 我们有一个逻辑等价"
              (MB (&<-> (IsContr (&+ $P $Q)) (&oplus $P $Q)) ",")
              "其中" (B "排他析取") (&oplus $P $Q) "定义为"
              (MB (&:= (&oplus $P $Q) (&+ (@ (&c* $P (: $neg $Q))) (@ (&c* $Q (: $neg $P))))) "."))
          (Li "证明对任意两个命题" $P "和" $Q ", 余积" (&+ $P $Q) "是命题当且仅当"
              (&-> $P (: $neg $Q)) ".")
          (Li "证明对任意两个" (@ $k+2) "-类型" $A "和" $B ", 余积" (&+ $A $B)
              "仍是一个" (@ $k+2) "-类型. 得出" $ZZ "是集合.")))
   ((Ex "12.5")
    "设" $A "是一个类型, 并设" $A "的" (B "对角映射") "是由"
    (Lam $x (tu0 $x $x)) "给出的映射" (Ty $delta_A (&-> $A (&c* $A $A))) "."
    (Enum "a"
          (Li "证明"
              (MB (&<-> (IsEquiv $delta_A) (IsProp $A)) "."))
          (Li "对任意" (Ty (&cm $x $y) $A) ", 构造一个等价"
              (&simeq (Fib $delta_A (tu0 $x $y)) (@ (&= $x $y))) ".")
          (Li "证明" $A "是" (@ $k+1) "-截断的, 当且仅当"
              (Ty $delta_A (&-> $A (&c* $A $A))) "是" $k "-截断的.")))
   ((Ex "12.6")
    (Enum "a"
          (Li "考虑一个" $k "-截断的类型" $A "上的类型族" $B ". 证明以下几条是等价的:"
              (Enum "i"
                    (Li "对每个" (Ty $x $A) ", 类型" (app $B $x) "都是" $k "-截断的.")
                    (Li "类型" (SxA $B) "是" $k "-截断的."))
              "提示: 对于基础情形, 使用" (ExRef "10.3") "和" (ExRef "10.6") ".")
          (Li "考虑一个到" $k "-类型" $B "中的映射" (Ty $f (&-> $A $B))
              ". 证明以下几条是等价的:"
              (Enum "i"
                    (Li "类型" $A "是" $k "-截断的.")
                    (Li "映射" $f "是" $k "-截断的.")))))
   ((Ex "12.7")
    "考虑两个类型" $A "和" $B ". 证明以下几条是等价的:"
    (Enum "i"
          (Li "有函数"
              (MB (Lines (Ty $f (&-> $B (IsTrunc $k+1 $A)))
                         (Ty $g (&-> $A (IsTrunc $k+1 $B))))))
          (Li "类型" (&c* $A $B) "是" (@ $k+1) "-截断的."))
    "利用" (ExRef "10.5") "得出: 如果" $A "和" $B "都带有一个元素, 那么" $A "和" $B
    "都是" $k "-截断的, 当且仅当积" (&c* $A $B) "是" $k "-截断的.")
   ((Ex "12.8")
    (Enum "a"
          (Li "考虑一个截面-收缩对"
              (MB (: $A (^^ $xrarr $i) $B (^^ $xrarr $r) $A) ",")
              "其中" (Ty $H (&htpy (&circ $r $i) $id)) ". 证明" (&= $x $y) "是"
              (&= (app $i $x) (app $i $y)) "的收缩核.")
          (Li "用" (ExRef "10.2") "证明: 如果" $A "是一个" $k "-类型" $B
              "的收缩核, 那么" $A "也是一个" $k "-类型.")))
   ((Ex "12.9")
    "考虑一个任意的类型" $A ". 回忆列表的连接是在" (ExRef "4.4")
    "中定义的. 证明由" (&:= (appl $f $x $y) (appl $concat-list $x $y)) "给出的映射"
    (MB (Ty $f (&-> (&c* (app $list $A) (app $list $A)) (app $list $A))))
    "是0-截断的.")
   ((Ex "12.10")
    "证明一个类型" $A "是一个" (@ $k+1) "-类型, 当且仅当对每个" (Ty $x $A) ", 映射"
    (Ty (_ $const $x) (&-> $unit $A)) "都是" $k "-截断的.")
   ((Ex "12.11")
    "考虑一个交换三角形"
    triangle-ABX.svg
    "其中" (Ty $H (&htpy $f (&circ $g $h))) ", 并假设" $g "是" $k "-截断的. 证明"
    $f "是" $k "-截断的当且仅当" $h "是" $k "-截断的.")
   ((Ex "12.12")
    "设" (Fam $f $B $C) "是一族映射. 证明以下几条是等价的:"
    (Enum "i"
          (Li "对每个" (Ty $x $A) ", 映射" (app $f $x) "都是" $k "-截断的.")
          (Li "诱导出的映射"
              (MB (Ty (Tot $f) (&-> (pare (SxA $B)) (pare (SxA $C)))))
              "是" $k "-截断的.")))
   ((Ex "12.13")
    "考虑一个类型" $A ". 证明以下几条是等价的:"
    (Enum "i"
          (Li "类型" $A "是" (@ $k+1) "-截断的.")
          (Li "对于" $A "上的任意类型族" $B "以及任意" (Ty $a $A) ", 由"
              (&\|-> $y (tu0 $a $y)) "给出的" (B "纤维包含映射")
              (MB (Ty $i_a (&-> (app $B $a) (SxA $B))))
              "都是" $k "-截断映射."))
    "特别地, 如果" $A "是集合, 那么任何纤维包含映射"
    (Ty $i_a (&-> (app $B $a) (SxA $B))) "都是嵌入.")
   ((Ex "12.14")
    "考虑一个带有元素" (Ty $a $A) "的类型" $A ". 我们说" $a "是" $A "的一个"
    (B "孤立元素") ", 如果它带有一个类型为"
    (MB (&:= (app $is-isolated $a) (Pi (Ty $x $A) (&+ (@ (&= $a $x)) (@ (&!= $a $x))))))
    "的元素."
    (Enum "a"
          (Li "证明" $a "是孤立的, 当且仅当映射" (Ty (_ $const $a) (&-> $unit $A))
              "具有可判定的纤维.")
          (Li "证明如果" $a "是孤立的, 那么对每个" (Ty $x $A) ", " (&= $a $x)
              "都是命题. 得出如果" $a "是孤立的, 那么映射"
              (Ty (_ $const $a) (&-> $unit $A)) "是嵌入.")))
   ))
