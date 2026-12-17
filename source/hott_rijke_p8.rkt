#lang racket
(provide hott_rijke_p8)
(require SMathML "hott_rijke_defs.rkt")
;local notation
(define-sf*
  ($htpy-eq "htpy-eq")
  ($eq-htpy "eq-htpy")
  ($refl-htpy "refl-htpy")
  ($funext "funext")
  ($is-trunc "is-trunc")
  ($choice "choice")
  ($sec "sec")
  ($retr "retr")
  ($ev-pair "ev-pair")
  ($ev-refl "ev-refl")
  ($ev:sf "ev")
  ($ind-eq "ind-eq")
  ($eq-pair "eq-pair")
  ($strong-ind "strong-ind")
  ($refl-leq "refl-leq")
  ($inv-htpy "inv-htpy")
  ($concat-htpy "concat-htpy")
  ($concat-htpy^ "concat-htpy&prime;")
  ($is-path-split "is-path-split")
  ($is-coh-invertible "is-coh-invertible")
  ($has-inverse "has-inverse")
  ($ord-ind "ord-ind")
  ($hom "hom")
  ($Prop "Prop")
  ($is-lower-bound "is-lower-bound")
  ($is-weakly-constant "is-weakly-constant")
  ($is-decidable "is-decidable")
  ($source "source")
  ($target "target")
  ($path:sf "path"))
(define $PixAB (Pi (Ty $x $A) (app $B $x)))
(define $id_A (_ $id $A))
(define $id_B (_ $id $B))
(define $refl_a (_ $refl $a))
(define $refl_f (_ $refl $f))
(define $choice^-1 (Inv $choice))
(define $ind_Sigma (_ $ind Σ))
(define $Prop_U (_ $Prop $Universe))
(define $Fin_2 (_ $Fin $2))
(define $Fin_k (_ $Fin $k))
(define $blank (Mi "&ndash;"))
(define $caron (Mo "&#711;"))
(define $nsimeq (Mo "&nsime;"))
(define (is-trunc k x) (app (_ $is-trunc k) x))
(define (htpy-eq f g) (_ $htpy-eq (&cm f g)))
(define (Fib f y) (app (_ $fib f) y))
(define (TrP P p u) (appl (_ $trp P) p u))
(define (Ap f p) (app (_ $ap f) p))
(define (Apd f p) (app (_ $apd f) p))
(define (Neg x) (&neg x))
(define (Neg2 x) (&neg (&neg x)))
;propositional truncation
(define (Trunc x) (dve0 x))
(define (Trunc* x) (dver x))
(define (Exists b B) (: (_ $exists (@ b)) B))
(define (Forall b B) (: (_ $forall (@ b)) B))
;strong induction
(define (Tl x) (Mover x (Mo "~") #:attr* '((accent "true"))))
(define $tP (Tl $P))
(define $tp_0 (_ (Tl $p) $0))
(define $tp_S (_ (Tl $p) $S))
(define $ts (Tl $s))
(define (sind . x*) (apply appl (_ $strong-ind $NN) x*))
(define (rleq n) (app (_ $refl-leq $NN) n))
(define $n+1 (&+ $n $1))
;display helpers
(define (DTab align . row*)
  (keyword-apply Tab '(#:attr*) '(((displaystyle "true"))) align row*))
(define (Arr label) (Mover $--> (sm label)))
(define (Eqn label) (Mover (Mo "=" #:attr* '((stretchy "true"))) (sm label)))
;(E2 from to label): a double line for an identification
(define ((E2 from to label #:side [side -1] #:d [d 13] #:lw [lw 90]) tbl)
  (define a (hash-ref tbl from))
  (define b (hash-ref tbl to))
  (define p (pt (node-x a) (node-y a)))
  (define q (pt (node-x b) (node-y b)))
  (define u (vec-normalize (pt- q p)))
  (define n (vec (- (vec-y u)) (vec-x u)))
  (define start (pt+ p (vec* (box-gap a u) u)))
  (define end (pt+ q (vec* (- (box-gap b u)) u)))
  (define lp (pt+ (pt-lerp start end 1/2) (vec* (* side d) n)))
  (G (:line (pt+ start (vec* 1.5 n)) (pt+ end (vec* 1.5 n)))
     (:line (pt+ start (vec* -1.5 n)) (pt+ end (vec* -1.5 n)))
     (if label (:math (pt-x lp) (pt-y lp) #:w lw #:h 24 label) (G))))
;(E<-> from to): a double-headed arrow
(define ((E<-> from to) tbl)
  (define a (hash-ref tbl from))
  (define b (hash-ref tbl to))
  (define p (pt (node-x a) (node-y a)))
  (define q (pt (node-x b) (node-y b)))
  (define u (vec-normalize (pt- q p)))
  (define start (pt+ p (vec* (box-gap a u) u)))
  (define end (pt+ q (vec* (- (box-gap b u)) u)))
  (define mid (pt-lerp start end 1/2))
  (G (:arrow mid start) (:arrow mid end)))
;triangle A --h--> B, f : A -> X, g : B -> X
(define (Tri A B X h f g #:dashed? [dashed? #f] #:w [w 50])
  (CD 240 110
      `((a . ,(N 50 20 A #:w w)) (b . ,(N 190 20 B #:w w)) (x . ,(N 120 90 X)))
      (E 'a 'b (sm h) #:dashed? dashed?)
      (E 'a 'x (sm f) #:side 1)
      (E 'b 'x (sm g))))
;triangle f : A -> X, g : A -> Y, X --h--> Y
(define (Tri2 A X Y f g h)
  (CD 240 110
      `((a . ,(N 120 20 A)) (x . ,(N 50 90 X)) (y . ,(N 190 90 Y)))
      (E 'a 'x (sm f))
      (E 'a 'y (sm g) #:side 1)
      (E 'x 'y (sm h) #:side 1)))
;square A --i--> X, f : A -> B, g : X -> Y, B --j--> Y
(define (Sq A X B Y i f g j #:dashed? [dashed? #f] #:w [w 50])
  (CD 220 130
      `((a . ,(N 50 20 A #:w w)) (x . ,(N 170 20 X #:w w)) (b . ,(N 50 110 B #:w w)) (y . ,(N 170 110 Y #:w w)))
      (E 'a 'x (sm i))
      (E 'a 'b (sm f) #:side 1)
      (E 'x 'y (sm g))
      (E 'b 'y (sm j) #:side 1 #:dashed? dashed?)))
;corner triangle f : A -> P (down), g : A -> Q (diagonal), P --h--> Q
(define (Cor A P Q f g h #:dashed? [dashed? #t] #:w [w 50])
  (define (L x) (and x (sm x)))
  (CD 220 120
      `((a . ,(N 50 20 A #:w w)) (p . ,(N 50 100 P #:w w)) (q . ,(N 170 100 Q #:w w)))
      (E 'a 'p (L f) #:side 1)
      (E 'a 'q (L g))
      (E 'p 'q (L h) #:side 1 #:dashed? dashed?)))
(define hott_rijke_p8
  (list
   ;chapter 13
   (H2. "函数外延性" #:id "ch-13")
   (P "函数外延性公理断言, 对于任意两个依赖函数" (Ty (&cm $f $g) $PixAB)
      ", identification的类型" (&= $f $g) "等价于从" $f "到" $g "的同伦的类型"
      (&htpy $f $g) ". 换言之, 两个(依赖)函数只能通过它们的值来区分. "
      "因此, 函数外延性公理给出了(依赖)函数类型的相等类型的一个刻画. "
      "由相等类型的基本定理立即得出, 函数外延性公理至少有三种等价的形式. "
      "然而, 函数外延性公理还有第四种有用的等价形式: 弱函数外延性公理. "
      "这条公理断言, 可缩类型的任意依赖积仍是可缩的. "
      "弱函数外延性公理的一个简单推论是, 一族" $k "-类型的任意依赖积仍是" $k "-类型.")
   (P "函数外延性公理被用来推导出类型论中的许多重要性质. "
      "其中一类性质是(依赖)泛性质. 泛性质刻画了映入或映出一个类型的函数的类型. "
      "例如, 余积" (&+ $A $B) "的泛性质把映射的类型" (&-> (@ (&+ $A $B)) $X)
      "刻画为由" (Ty $f (&-> $A $X)) "和" (Ty $g (&-> $B $X))
      "组成的映射对" (tu0 $f $g) "的类型, 即余积" (&+ $A $B) "的泛性质是一个等价"
      (MB (&simeq (@ (&-> (@ (&+ $A $B)) $X)) (&c* (@ (&-> $A $X)) (@ (&-> $B $X)))) ".")
      "注意, 这个等价的两边都有函数类型. 因此, 为了构造见证逆映射既是左逆又是右逆的同伦, "
      "我们需要函数外延性. 事实上, 我们把这个特定的泛性质留作" (ExRef "13.8")
      ". 我们在正文中确实证明了的泛性质, 是" Σ "-类型的泛性质和相等类型的泛性质.")
   (P "我们以函数外延性公理的另外两个应用结束本章. 在第一个应用, 即"
      (Ref "e-13.4.1") "中, 我们证明用一个等价做前复合仍是一个等价. 更确切地说, 我们证明"
      (Ty $f (&-> $A $B)) "是等价当且仅当对于" $B "上的每个类型族" $P ", 前复合映射"
      (MB (Ty (&circ $blank $f) (&-> (pare (Pi (Ty $y $B) (app $P $y)))
                                     (pare (Pi (Ty $x $A) (app $P (app $f $x)))))))
      "是一个等价. 为了证明这个事实, 我们将用到在" (Ref "sec-10.4")
      "中引入的相干可逆映射. 在第二个应用, 即" (Ref "e-13.5.1")
      "中, 我们证明自然数的强归纳原理. 为了推导出强归纳原理的计算规则, 需要函数外延性.")
   (P "函数外延性公理的许多重要推论都留作了习题. 例如, 在" (ExRef "13.3") "中, 要求你证明"
      (app $is-contr $A) "和" (is-trunc $k $A) "都是命题; 在" (ExRef "13.4")
      "中, 要求你证明" (app $is-equiv $f) "是命题. " $emptyT ", " $unit "和"
      (&+ $A $B) "的泛性质留作" (ExRef "13.6") "至" (ExRef "13.8")
      ". 一些更高深的性质出现在后面的习题中, 例如用一个" $k "-截断的映射"
      (Ty $g (&-> $X $Y)) "做后复合"
      (MB (Ty (&circ $g $blank) (&-> (@ (&-> $A $X)) (@ (&-> $A $Y)))))
      "本身也是一个" $k "-截断的映射这一事实. 我们鼓励你把它们全部通读一遍, "
      "并至少对它们为什么成立有一个基本的想法.")
   (H3. "函数外延性的等价形式" #:id "sec-13.1")
   (P "函数外延性原理刻画了任意依赖函数类型的相等类型. "
      "它断言, 两个依赖函数之间的identification的类型" (&= $f $g)
      "等价于同伦的类型" (&htpy $f $g) ". 根据" (Ref "e-11.2.2")
      ", 有三种等价的方式来做到这一点.")
   ((Proposition #:id "e-13.1.1")
    "考虑一个依赖函数" (Ty $f $PixAB) ". 以下命题等价:"
    (Enum "i"
          (Li (B "函数外延性原理") "在" $f "处成立: 对于每个" (Ty $g $PixAB)
              ", 由" (&:= (app $htpy-eq $refl_f) (_ $refl-htpy $f)) "定义的映射族"
              (MB (Ty $htpy-eq (&-> (@ (&= $f $g)) (@ (&htpy $f $g)))))
              "是一个等价族.")
          (Li "全空间"
              (MB (Sigma (Ty $g $PixAB) (&htpy $f $g)))
              "是可缩的.")
          (Li (B "同伦归纳") "原理: 对于任意以" (Ty $g $PixAB) "和" (Ty $H (&htpy $f $g))
              "为指标的类型族" (appl $P $g $H) ", 由" (&\|-> $s (appl $s $f (_ $refl-htpy $f)))
              "给出的求值函数"
              (MB (&-> (pare (Pi (Ty $g $PixAB) (Pi (Ty $H (&htpy $f $g)) (appl $P $g $H))))
                       (appl $P $f (_ $refl-htpy $f))))
              "有一个截面.")))
   ((proof)
    "这个定理直接由" (Ref "e-11.2.2") "得出.")
   (P "然而, 还有第四个与函数外延性原理等价的条件: 弱函数外延性原理. "
      "弱函数外延性原理断言, 可缩类型的任意依赖积仍是可缩的.")
   (P "下面的定理是相对于任意一个宇宙" $Universe "陈述的, 因为我们将在"
      (Ref "e-17.3.2") "中用它来证明泛等公理推出函数外延性.")
   ((Theorem #:id "e-13.1.2")
    "考虑一个宇宙" $Universe ". 以下命题等价:"
    (Enum "i"
          (Li "函数外延性原理在" $Universe "中成立: 对于" $Universe "中" $A
              "上的每个类型族" $B "以及任意" (Ty (&cm $f $g) $PixAB) ", 映射"
              (MB (Ty $htpy-eq (&-> (@ (&= $f $g)) (@ (&htpy $f $g)))))
              "是一个等价.")
          (Li (B "弱函数外延性原理") "在" $Universe "中成立: 对于" $Universe "中" $A
              "上的每个类型族" $B ", 有"
              (MB (&-> (pare (Pi (Ty $x $A) (app $is-contr (app $B $x))))
                       (app $is-contr (pare $PixAB))) "."))))
   ((proof)
    "首先, 我们证明函数外延性推出弱函数外延性. 假设每个" (app $B $a)
    "都是可缩的, 其收缩中心为" (app $c $a) ", 收缩为"
    (Ty $C_a (Pi (Ty $y (app $B $a)) (&= (app $c $a) $y))) ". 那么我们取"
    (&:= $c (Lam $a (app $c $a))) "作为" $PixAB "的收缩中心. 为了构造收缩, 我们必须定义如下类型的一个项:"
    (MB (Pi (Ty $f $PixAB) (&= $c $f)) ".")
    "设" (Ty $f $PixAB) ". 由函数外延性, 我们有一个映射"
    (&-> (@ (&htpy $c $f)) (@ (&= $c $f))) ", 所以只需构造类型" (&htpy $c $f)
    "的一个项. 这里我们取" (Lam $a (app $C_a (app $f $a)))
    ". 这样就完成了函数外延性推出弱函数外延性的证明."
    (Br)
    "剩下要证明弱函数外延性推出函数外延性. 根据" (Ref "e-13.1.1") ", 只需证明对于任意"
    (Ty $f $PixAB) ", 类型"
    (MB (Sigma (Ty $g $PixAB) (&htpy $f $g)))
    "是可缩的. 为此, 我们首先注意到我们有一个截面-收缩对"
    (MB (Lines (: (pare (Sigma (Ty $g $PixAB) (&htpy $f $g))) (Arr $i)
                  (pare (Pi (Ty $x $A) (Sigma (Ty $b (app $B $x)) (&= (app $f $x) $b)))))
               (Ind 12 (Arr $r) (pare (Sigma (Ty $g $PixAB) (&htpy $f $g))))))
    "这里我们有函数"
    (MB (Lines (&:= $i (Lam (tu0 $g $H) (Lam $x (tu0 (app $g $x) (app $H $x)))))
               (&:= $r (Lam $p (tu0 (Lam $x (app $pr_1 (app $p $x)))
                                    (Lam $x (app $pr_2 (app $p $x)))))) ))
    "由" Σ "-类型的计算规则和" Π "-类型的" $eta "-规则, 它们的复合同伦于恒等函数:"
    (MB (deriv0 (app $r (appl $i $g $H))
                $jeq (app $r (Lam $x (tu0 (app $g $x) (app $H $x))))
                $jeq (tu0 (Lam $x (app $g $x)) (Lam $x (app $H $x)))
                $jeq (tu0 $g $H)))
    "现在我们观察到, 类型" (Pi (Ty $x $A) (Sigma (Ty $b (app $B $x)) (&= (app $f $x) $b)))
    "是可缩类型的积, 所以由我们对弱函数外延性原理的假设, 它是可缩的. "
    "由于根据" (ExRef "10.2") ", 可缩类型的收缩核是可缩的, 所以断言得证.")
   (P "从现在起, 我们将把函数外延性原理假定为一条公理.")
   ((Axiom #:id "e-13.1.3")
    (B "[函数外延性]") " 对于" $A "上的任意类型族" $B ", 以及任意两个依赖函数"
    (Ty (&cm $f $g) $PixAB) ", 映射"
    (MB (Ty $htpy-eq (&-> (@ (&= $f $g)) (@ (&htpy $f $g)))))
    "是一个等价. 我们把它的逆记作" $eq-htpy ".")
   ((Remark #:id "e-13.1.4")
    "函数外延性公理是通过添加规则"
    (MB (Rule #f (Jdg Γ (Ty $x $A) (IsType (app $B $x))) (Jdg Γ (Ty $f $PixAB))
              (Jdg Γ (Ty $g $PixAB))
              (Jdg Γ (Ty $funext (app $is-equiv (htpy-eq $f $g))))))
    "而被添加到类型论中的.")
   (P "在下面的定理中, 我们把弱函数外延性原理推广到一般的截断层级.")
   ((Theorem #:id "e-13.1.5")
    "对于" $A "上的任意类型族" $B ", 有"
    (MB (&-> (pare (Pi (Ty $x $A) (is-trunc $k (app $B $x))))
             (is-trunc $k (pare $PixAB))) "."))
   ((proof)
    "这个定理是通过对" (&>= $k $-2) "归纳来证明的. 基础情形就是弱函数外延性原理, "
    "我们在" (Ref "e-13.1.2") "中已经证明了它由函数外延性得出."
    (Br)
    "对于归纳步骤, 假设" $k "-截断的类型对" Π "-类型封闭, 并考虑一族"
    (@ (&+ $k $1)) "-截断的类型" $B ". 为了证明类型" $PixAB "是"
    (@ (&+ $k $1)) "-截断的, 我们必须证明对于每个" (Ty (&cm $f $g) $PixAB)
    ", 类型" (&= $f $g) "是" $k "-截断的. "
    "{译注: 原文此处写作" (Ty (&cm $f $g) (_ $prod (@ (Ty $x $A))))
    ", 漏掉了" (app $B $x) ".} "
    "由函数外延性, 对于任意两个依赖函数" (Ty (&cm $f $g) $PixAB) ", 类型"
    (&= $f $g) "等价于" (&htpy $f $g) ". 现在观察到, " (&htpy $f $g) "是一族"
    $k "-截断的类型的依赖积, 因此由归纳假设, 它是" $k "-截断的. 由于根据"
    (Ref "e-12.4.5") ", " $k "-截断的类型对等价封闭, 所以类型" (&= $f $g)
    "是" $k "-截断的.")
   ((Corollary #:id "e-13.1.6")
    "假设" $B "是一个" $k "-类型. 那么对于任意类型" $A ", " (&-> $A $B)
    "也是一个" $k "-类型.")
   ((Remark #:id "e-13.1.7")
    "由此得出, 对于每个类型" $A ", " (Neg $A) "是一个命题. 注意, 即使只是要证明对于任意命题"
    $P ", " (Neg $P) "是一个命题, 也需要函数外延性.")
   (H3. Π "-类型上的相等系统" #:id "sec-13.2")
   (P "回忆" (Ref "sec-11.6") ", 结构相等原理是在" Σ "-类型上得到相等系统的一种方式. "
      "相等系统是在" (Ref "e-11.2.1") "中定义的. 在本节中, 我们将描述如何在" Π
      "-类型上得到相等系统. 我们首先证明" Π "-类型对" Σ "-类型分配. "
      "这个定理有时被称为" (B "类型论的选择原理") ", 因为它可以被看作选择公理的Curry-Howard解释.")
   ((Theorem #:id "e-13.2.1")
    "考虑一个以" (Ty $x $A) "和" (Ty $y (app $B $x)) "为指标的类型族" (appl $C $x $y)
    ". 那么由"
    (MB (&:= (app $choice $h) (tu0 (Lam $x (app $pr_1 (app $h $x)))
                                   (Lam $x (app $pr_2 (app $h $x))))))
    "给出的映射"
    (MB (Ty $choice (&-> (pare (Pi (Ty $x $A) (Sigma (Ty $y (app $B $x)) (appl $C $x $y))))
                         (pare (Sigma (Ty $f $PixAB) (Pi (Ty $x $A) (appl $C $x (app $f $x))))))))
    "是一个等价.")
   ((proof)
    "我们通过" (&:= (appl $choice^-1 $f $g) (Lam $x (tu0 (app $f $x) (app $g $x))))
    "定义映射"
    (MB (Ty $choice^-1 (&-> (pare (Sigma (Ty $f $PixAB) (Pi (Ty $x $A) (appl $C $x (app $f $x)))))
                            (pare (Pi (Ty $x $A) (Sigma (Ty $y (app $B $x)) (appl $C $x $y)))))) ".")
    "那么我们必须构造同伦"
    (MB (split16 (&htpy (&circ $choice $choice^-1) $id)
                 (Txt "和")
                 (&htpy (&circ $choice^-1 $choice) $id)) ".")
    "对于第一个同伦, 只需对任意" (Ty $f $PixAB) "和任意"
    (Ty $g (Pi (Ty $x $A) (appl $C $x (app $f $x)))) "构造一个identification"
    (MB (&= (app $choice (appl $choice^-1 $f $g)) (tu0 $f $g)))
    "我们如下计算左边:"
    (MB (deriv0 (app $choice (appl $choice^-1 $f $g))
                $jeq (app $choice (Lam $x (tu0 (app $f $x) (app $g $x))))
                $jeq (tu0 (Lam $x (app $f $x)) (Lam $x (app $g $x)))))
    "由" Π "-类型的" $eta "-规则, 我们有判断相等" (&jeq $f (Lam $x (app $f $x))) "和"
    (&jeq $g (Lam $x (app $g $x))) ". 因此我们有identification"
    (MB (Ty (_ $refl (tu0 $f $g)) (&= (app $choice (appl $choice^-1 $f $g)) (tu0 $f $g))) ".")
    "这样就完成了第一个同伦的构造."
    (Br)
    "对于第二个同伦, 我们必须对任意"
    (Ty $h (Pi (Ty $x $A) (Sigma (Ty $y (app $B $x)) (appl $C $x $y))))
    "构造一个identification"
    (MB (&= (app $choice^-1 (app $choice $h)) $h))
    "我们如下计算左边:"
    (MB (deriv0 (app $choice^-1 (app $choice $h))
                $jeq (appl $choice^-1 (Lam $x (app $pr_1 (app $h $x)))
                           (@ (Lam $x (app $pr_2 (app $h $x)))))
                $jeq (Lam $x (tu0 (app $pr_1 (app $h $x)) (app $pr_2 (app $h $x))))))
    "然而, 对于任意" (Ty $h (Pi (Ty $x $A) (Sigma (Ty $y (app $B $x)) (appl $C $x $y))))
    ", " (&jeq (tu0 (app $pr_1 (app $h $x)) (app $pr_2 (app $h $x))) (app $h $x))
    (Em "并不") "成立. 尽管如此, 我们有identification"
    (MB (Ty (appl $eq-pair $refl $refl)
            (&= (tu0 (app $pr_1 (app $h $x)) (app $pr_2 (app $h $x))) (app $h $x))) ".")
    "因此, 由函数外延性我们得到所需的同伦:"
    (MB (Ty (Lam $h (app $eq-htpy (Lam $x (appl $eq-pair (_ $refl (app $pr_1 (app $h $x)))
                                                (_ $refl (app $pr_2 (app $h $x)))))))
            (&htpy (&circ $choice^-1 $choice) $id)) "."))
   (P Π "-类型对" Σ "-类型分配这一事实有许多有用的推论. 最直接的推论如下.")
   ((Corollary #:id "e-13.2.2")
    "对于任意两个类型" $A "和" $B ", 以及" $B "上的任意类型族" $C ", 我们有一个等价"
    (MB (&simeq (pare (&-> $A (Sigma (Ty $y $B) (app $C $y))))
                (pare (Sigma (Ty $f (&-> $A $B)) (Pi (Ty $x $A) (app $C (app $f $x)))))) "."))
   (P Π "-类型对" Σ "-类型的分配性的另一个直接推论是"
      (MB (&simeq (Pi (Ty $b $B) (Fib $f $b))
                  (Sigma (Ty $g (&-> $B $A)) (&htpy (&circ $f $g) $id))) ".")
      "在下面的推论中, 我们用" Π "-类型对" Σ "-类型的分配性来证明依赖函数是投影映射的截面.")
   ((Corollary #:id "e-13.2.3")
    "考虑" $A "上的一个类型族" $B ", 并考虑投影映射"
    (MB (Ty $pr_1 (&-> (@ (Sigma (Ty $x $A) (app $B $x))) $A)) ".")
    "那么我们有一个等价"
    (MB (&simeq (app $sec $pr_1) $PixAB) "."))
   ((proof)
    (Ref "e-13.2.1") "给出了以下计算中的第一个等价:"
    (MB (DTab "right center left"
              (list (Sigma (Ty $h (&-> $A (Sigma (Ty $x $A) (app $B $x)))) (&htpy (&circ $pr_1 $h) $id))
                    $simeq
                    (Sigma (Ty (tu0 $f $g) (Sigma (Ty $f (&-> $A $A)) (Pi (Ty $x $A) (app $B (app $f $x)))))
                           (&htpy $f $id)))
              (list "" $simeq
                    (Sigma (Ty (tu0 $f $H) (Sigma (Ty $f (&-> $A $A)) (&htpy $f $id)))
                           (Pi (Ty $x $A) (app $B (app $f $x)))))
              (list "" $simeq $PixAB)))
    "在第二个等价中, 我们用" (ExRef "9.5") "交换了族" (&\|-> $f (Pi (Ty $x $A) (app $B (app $f $x))))
    "和族" (&\|-> $f (&htpy $f $id)) "; 在第三个等价中, 我们用了"
    (MB (Sigma (Ty $f (&-> $A $A)) (&htpy $f $id)))
    "是可缩的这一事实, 其收缩中心为" (tu0 $id $refl-htpy) ". 看出它可缩的一种方式是用"
    (ExRef "13.1") ". 一种直接的看法是再应用一次" (Ref "e-13.2.1") ". 这给出一个等价"
    (MB (&simeq (pare (Sigma (Ty $f (&-> $A $A)) (&htpy $f $id)))
                (pare (Pi (Ty $x $A) (Sigma (Ty $y $A) (&= $y $x))))) ",")
    "而右边是可缩类型的积.")
   (P "在" Π "-类型对" Σ "-类型的分配性的最后一个应用中, 我们得到了构造" Π
      "-类型的相等系统的一种一般方式.")
   ((Theorem #:id "e-13.2.4")
    "考虑" $A "上的一族类型" $B ", 并对每个" (Ty $a $A) "和" (Ty $b (app $B $a)) "考虑" $b
    "处的一个相等系统" (app $E $b) ". {译注: 原文写作" (Q "for each " (Ty $b (app $B $a)))
    ", 其中" $a "未被约束, 应漏掉了" (Ty $a $A) ".} 此外, 考虑一个依赖函数" (Ty $f $PixAB)
    ". 那么以" (Ty $g $PixAB) "为指标的类型族"
    (MB (Pi (Ty $x $A) (appl $E (app $f $x) (app $g $x))))
    "是" $f "处的一个相等系统.")
   ((proof)
    "根据" (Ref "e-11.2.2") ", 只需证明类型"
    (MB (Sigma (Ty $g $PixAB) (Pi (Ty $x $A) (appl $E (app $f $x) (app $g $x)))))
    "是可缩的. 由" (Ref "e-13.2.1") "得出, 这个类型等价于类型"
    (MB (Pi (Ty $x $A) (Sigma (Ty $y (app $B $x)) (appl $E (app $f $x) $y))) ".")
    "这是可缩类型的积, 因为每个" (app $E (app $f $x)) "都是" (Ty (app $f $x) (app $B $x))
    "处的相等系统. 因此由弱函数外延性原理, 这个积是可缩的.")
   (H3. "泛性质" #:id "sec-13.3")
   (P "函数外延性原理使我们能够证明" (Em "泛性质") ". 泛性质是对映出或映入一个给定类型的所有映射的刻画, "
      "所以它们非常重要. 泛性质的应用之一是, 它们在等价的意义下刻画了一个类型. "
      "我们在这里证明依赖对类型和相等类型的泛性质. 在习题中, 要求你证明"
      $unit ", " $emptyT "和余积的泛性质.")
   (H4 Σ "-类型的泛性质")
   (P (B Σ "-类型的泛性质") "刻画了" (Em "映出") "依赖对类型" (Sigma (Ty $x $A) (app $B $x))
      "的映射. 它断言, 对于任意类型" $X ", 由" (&\|-> $f (Lam $x (Lam $y (appl $f $x $y))))
      "给出的映射"
      (MB (Ty $ev-pair (&-> (pare (&-> (pare (Sigma (Ty $x $A) (app $B $x))) $X))
                            (pare (Pi (Ty $x $A) (@ (&-> (app $B $x) $X)))))) ",")
      "是一个等价. 事实上, 我们将证明这个泛性质的一个稍加推广的形式. 我们将证明" Σ
      "-类型的" (Em "依赖泛性质") ", 它刻画了映出" (Sigma (Ty $x $A) (app $B $x))
      "的依赖函数.")
   ((Theorem #:id "e-13.3.1")
    "设" $B "是" $A "上的一个类型族, " $C "是" (Sigma (Ty $x $A) (app $B $x))
    "上的一个类型族. 那么由" (&\|-> $f (Lam $x (Lam $y (appl $f $x $y)))) "给出的映射"
    (MB (Ty $ev-pair (&-> (pare (Pi (Ty $z (Sigma (Ty $x $A) (app $B $x))) (app $C $z)))
                          (pare (Pi (Ty $x $A) (Pi (Ty $y (app $B $x)) (appl $C $x $y)))))) ",")
    "是一个等价.")
   ((proof)
    "反方向的映射由" Σ "-类型的归纳原理得到. 它就是映射"
    (MB (Ty $ind_Sigma (&-> (pare (Pi (Ty $x $A) (Pi (Ty $y (app $B $x)) (appl $C $x $y))))
                            (pare (Pi (Ty $z (Sigma (Ty $x $A) (app $B $x))) (app $C $z))))) ".")
    "由" Σ "-类型的计算规则, 我们有同伦"
    (MB (Ty $refl-htpy (&htpy (&circ $ev-pair $ind_Sigma) $id)) ".")
    "这表明" $ind_Sigma "是" $ev-pair "的一个截面."
    (Br)
    "为了证明" (&htpy (&circ $ind_Sigma $ev-pair) $id) ", 我们将应用函数外延性原理. 因此只需证明"
    (&= (app $ind_Sigma (Lam $x (Lam $y (appl $f $x $y)))) $f)
    ". 我们再次应用函数外延性, 所以只需证明"
    (MB (Pi (Ty $t (Sigma (Ty $x $A) (app $B $x)))
            (&= (app (app $ind_Sigma (Lam $x (Lam $y (appl $f $x $y)))) $t) (app $f $t))) ".")
    "我们再应用一次" Σ "-归纳就得到了这个同伦.")
   ((Corollary #:id "e-13.3.2")
    "设" $A ", " $B "和" $X "是类型. 那么由" (&\|-> $f (Lam $a (Lam $b (appl $f $a $b))))
    "给出的映射"
    (MB (Ty $ev-pair (&-> (@ (&-> (&c* $A $B) $X)) (@ (&-> $A (@ (&-> $B $X)))))))
    "是一个等价.")
   (H4 "相等类型的泛性质")
   (P "相等类型的泛性质是这样一个事实: 映出相等类型的映射族由它们在自反性identification上的作用唯一确定. "
      "更确切地说, 对于" $A "上的每个类型族" $B ", 由" (Lam $f (appl $f $a $refl_a))
      "给出的映射"
      (MB (Ty $ev-refl (&-> (pare (Pi (Ty $x $A) (&-> (@ (&= $a $x)) (app $B $x)))) (app $B $a))))
      "是一个等价. 由于这个结果类似于范畴论中的Yoneda引理, 相等类型的泛性质有时被称为"
      (B "类型论的Yoneda引理") ". 我们将证明相等类型的" (Em "依赖")
      "泛性质, 它是泛性质的一个稍加推广的形式.")
   ((Theorem #:id "e-13.3.3")
    "考虑一个带有" (Ty $a $A) "的类型" $A ", 并考虑一个以" (Ty $x $A) "和" (Ty $p (&= $a $x))
    "为指标的类型族" (appl $B $x $p) ". 那么由" (Lam $f (appl $f $a $refl_a)) "给出的映射"
    (MB (Ty $ev-refl (&-> (pare (Pi (Ty $x $A) (Pi (Ty $p (&= $a $x)) (appl $B $x $p))))
                          (appl $B $a $refl_a))) ",")
    "是一个等价.")
   ((proof)
    "它的逆是函数"
    (MB (Ty (_ $ind-eq $a) (&-> (appl $B $a $refl_a) (Pi (Ty $x $A) (Pi (Ty $p (&= $a $x)) (appl $B $x $p))))) ".")
    "由路径归纳原理的计算规则立即得到"
    (MB (&htpy (&circ $ev-refl (_ $ind-eq $a)) $id) ".")
    "为了看出" (&htpy (&circ (_ $ind-eq $a) $ev-refl) $id) ", 设"
    (Ty $f (Pi (Ty $x $A) (Pi (Ty $p (&= $a $x)) (appl $B $x $p))))
    ". {译注: 原文此处写作" (Ty $f (Pi (Ty $x $A) (&-> (@ (&= $a $x)) (appl $B $x $p))))
    ", 其中" $p "未绑定, 应为笔误.} 为了证明"
    (&= (app (_ $ind-eq $a) (appl $f $a $refl_a)) $f)
    ", 我们应用两次函数外延性. 因此只需证明"
    (MB (Pi (Ty $x $A) (Pi (Ty $p (&= $a $x))
                           (&= (appl (_ $ind-eq $a) (appl $f $a $refl_a) $x $p) (appl $f $x $p)))) ".")
    "这可以通过对" $p "做路径归纳得出, 因为由路径归纳的计算规则, "
    (&jeq (appl (_ $ind-eq $a) (appl $f $a $refl_a) $a $refl_a) (appl $f $a $refl_a)) ".")
   (H3. "与等价复合" #:id "sec-13.4")
   (P "我们在下面的定理中证明, 一个映射" (Ty $f (&-> $A $B))
      "是等价当且仅当用" $f "做前复合是一个等价.")
   ((Theorem #:id "e-13.4.1")
    "对于任意映射" (Ty $f (&-> $A $B)) ", 以下命题等价:"
    (Enum "i"
          (Li $f "是一个等价.")
          (Li "对于" $B "上的任意类型族" $P ", 由" (&\|-> $h (&circ $h $f)) "给出的映射"
              (MB (&-> (pare (Pi (Ty $y $B) (app $P $y))) (pare (Pi (Ty $x $A) (app $P (app $f $x))))))
              "是一个等价.")
          (Li "对于任意类型" $X ", 由" (&\|-> $g (&circ $g $f)) "给出的映射"
              (MB (&-> (@ (&-> $B $X)) (@ (&-> $A $X))))
              "是一个等价.")))
   ((proof)
    "为了证明 (i) 推出 (ii), 我们首先回忆" (Ref "e-10.4.5")
    ": 任何等价也是相干可逆的. 因此" $f "带有"
    (MB (Lines (Ty $g (&-> $B $A))
               (Ty $G (&htpy (&circ $f $g) $id_B))
               (Ty $H (&htpy (&circ $g $f) $id_A))
               (Ty $K (&htpy (&cdot $G $f) (&cdot $f $H)))))
    "那么我们把" (&circ $blank $f) "的逆定义为由"
    (&\|-> $h (Lam $y (TrP $P (app $G $y) (app $h (app $g $y))))) "给出的映射"
    (MB (Ty $phi (&-> (pare (Pi (Ty $x $A) (app $P (app $f $x)))) (pare (Pi (Ty $y $B) (app $P $y))))) ".")
    "为了看出" $phi "是" (&circ $blank $f) "的一个截面, 设" (Ty $h (Pi (Ty $x $A) (app $P (app $f $x))))
    ". 由函数外延性, 只需构造一个同伦" (&htpy (&circ (app $phi $h) $f) $h)
    ". 换言之, 我们必须对任意" (Ty $x $A) "证明"
    (MB (&= (TrP $P (app $G (app $f $x)) (app $h (app $g (app $f $x)))) (app $h $x)) ".")
    "现在我们用到由" $f "是相干可逆的这一假设而来的附加同伦" $K ". 由于我们有"
    (Ty (app $K $x) (&= (app $G (app $f $x)) (Ap $f (app $H $x)))) ", 只需证明"
    (MB (&= (TrP $P (Ap $f (app $H $x)) (app $h (app $g (app $f $x)))) (app $h $x)) ".")
    "一个简单的路径归纳论证给出, 对于" $A "中的任意路径" (Ty $p (&= $x $y)) ", 有"
    (MB (&htpy (app (_ $trp $P) (Ap $f $p)) (app (_ $trp (&circ $P $f)) $p)) ",")
    "所以只需构造一个identification"
    (MB (&= (TrP (&circ $P $f) (app $H $x) (app $h (app $g (app $f $x)))) (app $h $x)) ".")
    "由" (Apd $h (app $H $x)) "就得到这样一个identification."
    (Br)
    "为了看出" $phi "是" (&circ $blank $f) "的一个收缩, 设" (Ty $h (Pi (Ty $y $B) (app $P $y)))
    ". 由函数外延性, 只需构造一个同伦" (&htpy (app $phi (&circ $h $f)) $h)
    ". 换言之, 我们必须对任意" (Ty $y $B) "证明"
    (MB (&= (TrP $P (app $G $y) (app $h (app $f (app $g $y)))) (app $h $y)))
    "由" (Apd $h (app $G $y)) "就得到这样一个identification"
    ". 这样就完成了 (i) 推出 (ii) 的证明."
    (Br)
    "注意, (iii) 是 (ii) 的直接推论, 因为我们只需选取" $P "为常值族" $X "."
    (Br)
    "剩下要证明 (iii) 推出 (i). 假设对于每个类型" $X ","
    (MB (Ty (&circ $blank $f) (&-> (@ (&-> $B $X)) (@ (&-> $A $X)))))
    "是一个等价. 那么根据" (Ref "e-10.4.6") ", 它的纤维是可缩的. 特别地, 选取"
    (&jeq $X $A) ", 我们看到纤维"
    (MB (&jeq (Fib (&circ $blank $f) $id_A) (Sigma (Ty $h (&-> $B $A)) (&= (&circ $h $f) $id_A))))
    "是可缩的. 于是我们得到一个函数" (Ty $h (&-> $B $A)) "和一个同伦"
    (Ty $H (&htpy (&circ $h $f) $id_A)) ", 这表明" $h "是" $f "的一个收缩. 我们将证明" $h
    "也是" $f "的一个截面. 为了看出这一点, 我们用到纤维"
    (MB (&jeq (Fib (&circ $blank $f) $f) (Sigma (Ty $i (&-> $B $B)) (&= (&circ $i $f) $f))))
    "是可缩的 (选取" (&:= $X $B) "). 当然, 我们在这个纤维中有" (tu0 $id_B $refl_f)
    ". 然而我们断言, 还有一个identification " (Ty $p (&= (&circ (@ (&circ $f $h)) $f) $f))
    ", 这表明" (tu0 (&circ $f $h) $p) "也在这个纤维中, 因为"
    (MB (deriv0 (&circ (@ (&circ $f $h)) $f)
                $jeq (&circ $f (@ (&circ $h $f)))
                $= (&circ $f $id_A)
                $jeq $f))
    "由纤维的可缩性, 我们得到一个identification "
    (&= (tu0 $id_B $refl_f) (tu0 (&circ $f $h) $p)) ". 特别地, 我们得到"
    (&= $id_B (&circ $f $h)) ", 这表明" $h "是" $f "的一个截面.")
   (H3. $NN "的强归纳原理" #:id "sec-13.5")
   (P "在函数外延性原理的最后一个应用中, 我们证明自然数类型的强归纳原理. "
      "函数外延性被用来推导出强归纳原理的计算规则.")
   ((Theorem #:id "e-13.5.1")
    (B "[自然数的强归纳]") " 考虑" $NN "上的一个类型族" $P ", 它带有"
    (MB (Lines (Ty $p_0 (app $P $0))
               (Ty $p_S (Pi (Ty $n $NN) (&-> (pare (Pi (Ty $m $NN) (&-> (@ (&<= $m $n)) (app $P $m))))
                                             (app $P $n+1))))))
    "那么有一个依赖函数"
    (MB (Ty (sind $p_0 $p_S) (Pi (Ty $n $NN) (app $P $n))))
    "满足以下计算规则"
    (MB (Lines (&= (sind $p_0 $p_S $0) $p_0)
               (&= (sind $p_0 $p_S $n+1)
                   (appl $p_S $n (@ (Lam $m (Lam $p (sind $p_0 $p_S $m))))))) ))
   (P "为了构造" (sind $p_0 $p_S) ", 我们首先通过"
      (MB (&:= (app $tP $n) (Pi (Ty $m $NN) (&-> (@ (&<= $m $n)) (app $P $m)))))
      "定义" $NN "上的类型族" $tP ". 然后, 想法是首先用" $p_0 "和" $p_S "构造"
      (MB (Lines (Ty $tp_0 (app $tP $0))
                 (Ty $tp_S (Pi (Ty $n $NN) (&-> (app $tP $n) (app $tP $n+1))))))
      "这样, " $NN "的普通归纳原理就给出一个函数"
      (MB (Ty (appl $ind_N $tp_0 $tp_S) (Pi (Ty $n $NN) (app $tP $n))) ",")
      "它可以用来定义一个函数" (Pi (Ty $n $NN) (app $P $n)) ".")
   (P "在开始" (Ref "e-13.5.1") "的证明之前, 我们陈述两个引理, 在其中构造" $tp_0 "和" $tp_S
      ", 以及它们各自的计算规则. 我们将假设" $NN "上的一个类型族" $P ", 它带有"
      (MB (Lines (Ty $p_0 (app $P $0))
                 (Ty $p_S (Pi (Ty $n $NN) (&-> (app $tP $n) (app $P $n+1))))))
      "如同" (Ref "e-13.5.1") "的假设中那样.")
   ((Lemma #:id "e-13.5.2")
    "有一个元素" (Ty $tp_0 (app $tP $0)) ", 它对于任意" (Ty $p (&<= $0 $0)) "满足判断相等"
    (MB (&jeq (appl $tp_0 $0 $p) $p_0) "."))
   ((proof)
    "我们有这样一个依赖函数" $tp_0 "这一事实, 立即由对" $m "和" (Ty $p (&<= $m $0)) "归纳得出.")
   ((Lemma #:id "e-13.5.3")
    "有一个函数"
    (MB (Ty $tp_S (Pi (Ty $n $NN) (&-> (app $tP $n) (app $tP $n+1)))))
    "它带有"
    (Enum "i"
          (Li "一个identification"
              (MB (&= (appl $tp_S $n $H $m $p) (appl $H $m $q)))
              "对于每个" (Ty $H (app $tP $n)) ", 每个" (Ty $p (&<= $m $n+1)) "和"
              (Ty $q (&<= $m $n)) "成立, 以及")
          (Li "一个identification"
              (MB (&= (appl $tp_S $n $H $n+1 $p) (appl $p_S $n $H)))
              "对于每个" (Ty $p (&<= $n+1 $n+1)) "成立.")))
   ((proof)
    "为了定义函数" (appl $tp_S $n $H) ", 注意有一个函数"
    (MBL "(&lowast;)" (Ty $f (&-> (@ (&<= $m $n+1)) (&+ (@ (&<= $m $n)) (@ (&= $m $n+1))))))
    "它可以通过对" $n "和" $m "归纳来定义. 利用这个映射的定义域和陪域都是命题这一事实, "
    "容易看出这个函数是一个等价. 因此我们首先通过对"
    (Ty $x (&+ (@ (&<= $m $n)) (@ (&= $m $n+1)))) "做情形分析来定义一个函数"
    (MB (Ty (appl $h $n $H) (Pi (Ty $m $NN) (&-> (@ (&+ (@ (&<= $m $n)) (@ (&= $m $n+1)))) (app $P $m)))))
    "需要考虑两种情形: 一种是我们有" (Ty $q (&<= $m $n)) ", 另一种是我们有"
    (Ty $q (&= $m $n+1)) ". 注意, 在第二种情形中, 只需对" (&jeq $q $refl)
    "作出定义. 因此我们定义"
    (MB (&= (appl $h $n $H $m $x)
            (Choice0 ((appl $H $m $q) (Txt "若&nbsp;") (&jeq $x (app $inl $q)))
                     ((appl $p_S $n $H) (Txt "若&nbsp;") (&jeq $x (app $inr $refl))))))
    "现在我们通过"
    (MB (&:= (appl $tp_S $n $H $m $p) (appl $h $n $H $m (app $f $p))) ",")
    "定义" $tp_S ", 其中" (Ty $f (&-> (@ (&<= $m $n+1)) (&+ (@ (&<= $m $n)) (@ (&= $m $n+1)))))
    "是我们在 (&lowast;) 中提到的映射."
    (Br)
    "为了构造 (i) 和 (ii) 中断言的identification, 注意对于任意" (Ty $y (app $P $m))
    ", 有一个等价"
    (MB (&simeq (@ (&= (appl $tp_S $n $H $m $p) $y)) (@ (&= (appl $h $n $H $m $x) $y))) ",")
    "这个等价是由对于任意" (Ty $x (&+ (@ (&<= $m $n)) (@ (&= $m $n+1))))
    "有" (&= (app $f $p) $x) "这一事实得到的, 即由" (&+ (@ (&<= $m $n)) (@ (&= $m $n+1)))
    "是一个命题这一事实得到的. 现在, (i) 和 (ii) 中的identification是余积的计算规则的简单推论.")
   (P "现在我们准备好完成" (Ref "e-13.5.1") "的证明了.")
   (Div #:attr* '((class "proof"))
        (B (Ref "e-13.5.1") "的证明.") " "
        "利用" $tp_0 "和" $tp_S ", 通过对" $n "归纳, 我们得到一个函数"
        (MB (Ty $ts (Pi (Ty $n $NN) (app $tP $n))))
        "它满足计算规则"
        (MB (Lines (&jeq (app $ts $0) $tp_0)
                   (&jeq (app $ts $n+1) (appl $tp_S $n (app $ts $n)))))
        "现在我们定义"
        (MB (&:= (sind $p_0 $p_S $n) (appl $ts $n $n (rleq $n))) ",")
        "其中" (Ty (rleq $n) (&<= $n $n)) "是" $<= "的自反性的证明."
        (Br)
        "剩下要证明" (_ $strong-ind $NN) "满足强归纳原理的计算规则. 计算" (_ $strong-ind $NN)
        "在" $0 "处的值的identification很容易得到, 因为我们有判断相等"
        (MB (deriv0 (sind $p_0 $p_S $0)
                    $jeq (appl $ts $0 $0 (rleq $0))
                    $jeq (appl $tp_0 $0 (rleq $0))
                    $jeq $p_0))
        "为了构造计算" (_ $strong-ind $NN) "在后继处的值的identification, 我们从一个类似的计算开始:"
        (MB (deriv0 (sind $p_0 $p_S $n+1)
                    $jeq (appl $ts $n+1 $n+1 (rleq $n+1))
                    $jeq (appl $tp_S $n (app $ts $n) $n+1 (rleq $n+1))
                    $= (appl $p_S $n (app $ts $n))))
        "最后一个identification由" (Ref "e-13.5.3") " (ii) 得到. 因此我们看到, 为了证明"
        (MB (&= (appl $p_S $n (app $ts $n))
                (appl $p_S $n (@ (Lam $m (Lam $p (appl $ts $m $m (rleq $m))))))) ",")
        "我们需要证明"
        (MB (&= (app $ts $n) (Lam $m (Lam $p (appl $ts $m $m (rleq $m))))) ".")
        "这里我们应用函数外延性, 所以只需对每个" (Ty $m $NN) "和" (Ty $p (&<= $m $n)) "证明"
        (MB (&= (appl $ts $n $m $p) (appl $ts $m $m (rleq $m))))
        "我们对" (Ty $n $NN) "进行归纳. 基础情形是平凡的. 对于归纳步骤, 我们注意到"
        (MB (&= (appl $ts $n+1 $m $p) (appl $tp_S $n (app $ts $n) $m $p)
                (Choice0 ((appl $ts $n $m $p) (Txt "若&nbsp;") (&<= $m $n))
                         ((appl $p_S $n (app $ts $n)) (Txt "若&nbsp;") (&= $m $n+1)))))
        "因此, 由归纳假设得出, 若" (&<= $m $n) "成立, 则"
        (MB (&= (appl $ts $n+1 $m $p) (appl $ts $m $m (rleq $m))))
        "在剩下的情形, 即" (&= $m $n+1) "中, 注意我们有"
        (MB (deriv0 (appl $ts $n+1 $n+1 (rleq $n+1))
                    $= (appl $tp_S $n (app $ts $n) $n+1 (rleq $n+1))
                    $= (appl $p_S $n (app $ts $n))))
        "因此我们看到, 当" (&= $m $n+1) "时, 我们也有一个identification"
        (MB (&= (appl $ts $n+1 $m $p) (appl $ts $m $m (rleq $m))))
        "这样就完成了" $NN "的强归纳原理的计算规则的证明."
        Q.E.D.)
   (H3 "习题")
   ((Ex "13.1")
    "证明对于每个" (Ty (&cm $f $g $h) $PixAB) ", 函数"
    (MB (DTab "right center left"
              (list $inv-htpy $: (&-> (@ (&htpy $f $g)) (@ (&htpy $g $f))))
              (list (app $concat-htpy $H) $: (&-> (@ (&htpy $g $h)) (@ (&htpy $f $h))))
              (list (app $concat-htpy^ $K) $: (&-> (@ (&htpy $f $g)) (@ (&htpy $f $h))))))
    "都是等价. 这里, " (app $concat-htpy^ $K) "是由" (&\|-> $H (&cdot $H $K)) "定义的函数.")
   ((Ex "13.2")
    "刻画以下类型的相等类型:"
    (Enum "a"
          (Li (B "带点映射") "的类型" (Sigma (Ty $h (&-> $A $B)) (&= (app $h $a) $b))
              ", 其中" (Ty $a $A) "和" (Ty $b $B) "是给定的.")
          (Li "交换三角形"
              (Tri $A $B (: $X ",") $h $f $g)
              "的类型" (Sigma (Ty $h (&-> $A $B)) (&htpy $f (&circ $g $h)))
              ", 其中" (Ty $f (&-> $A $X)) "和" (Ty $g (&-> $B $X)) "是给定的.")
          (Li "交换三角形"
              (Tri2 $A $X (: $Y ",") $f $g $h)
              "的类型" (Sigma (Ty $h (&-> $X $Y)) (&htpy (&circ $h $f) $g))
              ", 其中" (Ty $f (&-> $A $X)) "和" (Ty $g (&-> $A $Y)) "是给定的.")
          (Li "交换方块"
              (Sq $A $X $B (: $Y ",") $i $f $g $j)
              "的类型" (Sigma (Ty $i (&-> $A $X)) (Sigma (Ty $j (&-> $B $Y)) (&htpy (&circ $j $f) (&circ $g $i))))
              ", 其中" (Ty $f (&-> $A $B)) "和" (Ty $g (&-> $X $Y)) "是给定的.")))
   ((Ex "13.3")
    (Enum "a"
          (Li "证明对于任意类型" $A ", 类型" (app $is-contr $A) "是一个命题.")
          (Li "证明对于任意类型" $A "和任意" (&>= $k $-2) ", 类型" (is-trunc $k $A) "是一个命题.")))
   ((Ex "13.4")
    "设" (Ty $f (&-> $A $B)) "是一个函数."
    (Enum "a"
          (Li "证明如果" $f "是一个等价, 那么" $f "的截面的类型"
              (Sigma (Ty $g (&-> $B $A)) (&htpy (&circ $f $g) $id)) "是可缩的.")
          (Li "证明如果" $f "是一个等价, 那么" $f "的收缩的类型"
              (Sigma (Ty $h (&-> $B $A)) (&htpy (&circ $h $f) $id)) "是可缩的.")
          (Li "证明" (app $is-equiv $f) "是一个命题.")
          (Li "证明对于任意两个等价" (Ty (&cm $e $e^) (&simeq $A $B)) ", 典范映射"
              (MB (&-> (@ (&= $e $e^)) (@ (&htpy $e $e^))))
              "是一个等价.")
          (Li "证明如果" $A "和" $B "都是" $k "-类型, 那么类型" (&simeq $A $B) "是一个" $k "-类型.")))
   ((Ex "13.5")
    (Enum "a"
          (Li "证明对于任意映射" (Ty $f (&-> $A $B)) ", " (app $is-path-split $f) "和"
              (app $is-coh-invertible $f) "都是命题. 由此得出我们有等价"
              (MB (&simeq (app $is-equiv $f) (app $is-path-split $f) (app $is-coh-invertible $f)) "."))
          (Li "对任意类型" $A "构造一个等价"
              (MB (&simeq (app $has-inverse $id_A) (pare (&htpy $id_A $id_A))) ".")
              (Em "注:") " 我们将在" (ExRef "22.5") "中用这个事实来证明, 存在使得"
              (: (app $has-inverse $id_A) $nsimeq (app $is-equiv $id_A)) "的类型.")))
   ((Ex "13.6")
    "考虑一个类型" $A ". 证明以下命题等价:"
    (Enum "i"
          (Li "类型" $A "是空的.")
          (Li "对于" $A "上的任意类型族" $P ", 类型" (Pi (Ty $x $A) (app $P $x))
              "是可缩的. 这个性质是" (B "空类型的依赖泛性质") ".")
          (Li "对于任意类型" $X ", 类型" (&-> $A $X) "是可缩的. 这个性质是"
              (B "空类型的泛性质") ".")))
   ((Ex "13.7")
    "考虑一个类型" $A ". 证明以下命题等价:"
    (Enum "i"
          (Li "类型" $A "是可缩的.")
          (Li "类型" $A "带有一个点" (Ty $a $A) ", 并且对于" $A "上的任意类型族" $P
              ", 由" (&\|-> $f (app $f $a)) "给出的映射"
              (MB (&-> (pare (Pi (Ty $x $A) (app $P $x))) (app $P $a)))
              "是一个等价. 这个性质是" (B "可缩类型的依赖泛性质") ".")
          (Li "类型" $A "带有一个点" (Ty $a $A) ", 并且对于任意类型" $X ", 由"
              (&\|-> $f (app $f $a)) "给出的映射"
              (MB (&-> (@ (&-> $A $X)) $X))
              "是一个等价. 这个性质是" (B "可缩类型的泛性质") ".")
          (Li "类型" $A "带有一个点" (Ty $a $A) ", 并且由" (&\|-> $f (app $f $a)) "给出的映射"
              (MB (&-> (@ (&-> $A $A)) $A))
              "是一个等价.")
          (Li "对于任意类型" $X ", 由" (&\|-> $x (Lam $y $x)) "给出的映射"
              (MB (&-> $X (@ (&-> $A $X))))
              "是一个等价.")
          (Li "由" (&\|-> $x (Lam $y $x)) "给出的映射"
              (MB (&-> $A (@ (&-> $A $A))))
              "是一个等价.")))
   ((Ex "13.8")
    "考虑两个类型" $A "和" $B ". 证明对于" (&+ $A $B) "上的任意类型族" $P ", 由"
    (&\|-> $f (tu0 (&circ $f $inl) (&circ $f $inr))) "给出的映射"
    (MB (&-> (pare (Pi (Ty $z (&+ $A $B)) (app $P $z)))
             (&c* (pare (Pi (Ty $x $A) (app $P (app $inl $x))))
                  (pare (Pi (Ty $y $B) (app $P (app $inr $y)))))))
    "是一个等价. {译注: 原文此处写作" (app $P (app $inr $b)) ", 应为" (app $P (app $inr $y))
    ".} 这个性质是" (B (Span $A "和" $B "的余积的依赖泛性质"))
    ". 由此得出, 对于任意类型" $X ", 由" (&\|-> $f (tu0 (&circ $f $inl) (&circ $f $inr)))
    "给出的映射"
    (MB (&-> (@ (&-> (&+ $A $B) $X)) (&c* (@ (&-> $A $X)) (@ (&-> $B $X)))))
    "是一个等价. 后一个性质是" (B (Span $A "和" $B "的余积的泛性质")) ".")
   ((Ex "13.9")
    "考虑一个带有元素" (Ty $a $A) "的类型" $A ", 并考虑" $A "上的一个带有元素"
    (Ty $b (app $B $a)) "的类型族" $B ". 证明以下命题等价:"
    (Enum "i"
          (Li "对于" $A "上的任意类型族" $C ", 由" (&:= (app (_ $ev:sf $b) $h) (appl $h $a $b))
              "给出的映射"
              (MB (Ty (_ $ev:sf $b) (&-> (pare (Pi (Ty $x $A) (&-> (app $B $x) (app $C $x)))) (app $C $a))))
              "是一个等价.")
          (Li "由" (&:= (appl $h $a $refl) $b) "给出的映射"
              (MB (Ty $h (Pi (Ty $x $A) (&-> (@ (&= $a $x)) (app $B $x)))))
              "是一个等价.")))
   ((Ex "13.10")
    "证明" (B (Span $NN "的泛性质")) ": 对于任意带有" (Ty $x $X) "和" (Ty $f (&-> $X $X))
    "的类型" $X ", 类型"
    (MB (Sigma (Ty $h (&-> $NN $X)) (&c* (@ (&= (app $h $0_NN) $x))
                                         (@ (&htpy (&circ $h $succ_N) (&circ $f $h))))))
    "是可缩的.")
   ((Ex "13.11")
    "证明" $NN "满足" (B "序数归纳") ", 即对于" $NN "上的任意类型族" $P
    ", 构造一个类型为"
    (MB (&-> (pare (Pi (Ty $k $NN) (&-> (pare (Pi (Ty $m $NN) (&-> (@ (&< $m $k)) (app $P $m))))
                                       (app $P $k))))
             (Pi (Ty $n $NN) (app $P $n))))
    "的函数" (_ $ord-ind $NN) ". 此外, 证明对于任意" (Ty $n $NN) "和任意"
    (Ty $h (Pi (Ty $k $NN) (&-> (pare (Pi (Ty $m $NN) (&-> (@ (&< $m $k)) (app $P $m)))) (app $P $k))))
    ", 有"
    (MB (&= (appl (_ $ord-ind $NN) $h $n) (appl $h $n (Lam $m (Lam $p (appl (_ $ord-ind $NN) $h $m))))) "."))
   ((Ex "13.12")
    (Enum "a"
          (Li "考虑一族以" (Ty $i $I) "为指标的" $k "-截断的映射" (Ty $f_i (&-> $A_i $B_i))
              ". 证明映射"
              (MB (Ty (Lam $h (Lam $i (app $f_i (app $h $i))))
                      (&-> (pare (Pi (Ty $i $I) $A_i)) (pare (Pi (Ty $i $I) $B_i)))))
              "也是" $k "-截断的.")
          (Li "考虑一个等价" (Ty $e (&simeq $I $J)) ", 以及一族以" (Ty $i $I) "为指标的等价"
              (Ty $f_i (&simeq $A_i (_ $B (app $e $i)))) ", 其中" $A "是以" $I "为指标的类型族, "
              $B "是以" $J "为指标的类型族. 证明映射"
              (MB (Ty (Lam $h (Lam $j (app (_ $f (app (Inv $e) $j)) (app $h (app (Inv $e) $j)))))
                      (&-> (pare (Pi (Ty $i $I) $A_i)) (pare (Pi (Ty $j $J) $B_j)))))
              "是一个等价.")
          (Li "考虑一族以" (Ty $i $I) "为指标的映射" (Ty $f_i (&-> $A_i $B_i))
              ". 证明以下命题等价:"
              (Enum "i"
                    (Li "每个" $f_i "都是" $k "-截断的.")
                    (Li "对于每个映射" (Ty $alpha (&-> $X $I)) ", 映射"
                        (MB (Ty (Lam $h (Lam $x (app (_ $f (app $alpha $x)) (app $h $x))))
                                (&-> (pare (Pi (Ty $x $X) (_ $A (app $alpha $x))))
                                     (pare (Pi (Ty $x $X) (_ $B (app $alpha $x)))))))
                        "是" $k "-截断的.")))
          (Li "证明对于任意映射" (Ty $f (&-> $A $B)) ", 以下命题等价:"
              (Enum "i"
                    (Li "映射" $f "是" $k "-截断的.")
                    (Li "对于每个类型" $X ", 后复合函数"
                        (MB (Ty (&circ $f $blank) (&-> (@ (&-> $X $A)) (@ (&-> $X $B)))))
                        "是" $k "-截断的."))
              "特别地, " $f "是等价当且仅当" (&circ $f $blank) "是等价, 并且" $f
              "是嵌入当且仅当" (&circ $f $blank) "是嵌入.")))
   ((Ex "13.13")
    "证明" Π "-" (Em "类型对余积分配") ", 即对于任意类型" $X "和" $X "上的任意两个族"
    $A "和" $B ", 构造一个从类型" (Pi (Ty $x $X) (&+ (app $A $x) (app $B $x))) "到类型"
    (MB (Sigma (Ty $f (&-> $X $Fin_2))
               (&c* (pare (Pi (Ty $x $X) (^ (app $A $x) (&= (app $f $x) $0))))
                    (pare (Pi (Ty $x $X) (^ (app $B $x) (&= (app $f $x) $1)))))))
    "的等价.")
   ((Ex "13.14")
    "考虑一个交换三角形"
    (Tri $A $B $X $h $f $g)
    "其中" (Ty $H (&htpy $f (&circ $g $h))) "."
    (Enum "a"
          (Li "证明如果" $h "有一个截面, 那么" (app $sec $g) "是" (app $sec $f) "的一个收缩核.")
          (Li "证明如果" $g "有一个收缩, 那么" (app $retr $h) "是" (app $sec $f) "的一个收缩核.")))
   ((Ex "13.15")
    "对于任意两个映射" (Ty $f (&-> $A $X)) "和" (Ty $g (&-> $B $X)) ", 通过"
    (MB (&:= (appl (_ $hom $X) $f $g) (Sigma (Ty $h (&-> $A $B)) (&htpy $f (&circ $g $h)))))
    "定义" (B (Span "从" $f "到" $g "的" $X "上的态射")) "的类型. 换言之, 类型"
    (appl (_ $hom $X) $f $g) "是带有一个同伦的映射" (Ty $h (&-> $A $B)) "的类型, "
    "这个同伦见证了三角形"
    (Tri $A $B $X $h $f $g #:dashed? #t)
    "交换."
    (Enum "a"
          (Li "考虑" $X "上的一族类型" $P ". 证明由"
              (&\|-> $h (appl (_ $h (app $f $a)) $a (_ $refl (app $f $a)))) "给出的映射"
              (MB (&-> (pare (Pi (Ty $x $X) (&-> (Fib $f $x) (app $P $x))))
                       (pare (Pi (Ty $a $A) (app $P (app $f $a))))))
              "是一个等价.")
          (Li "构造如下图所示的三个等价" $alpha ", " $beta "和" $gamma
              ", 并证明这个三角形交换:"
              (CD 520 120
                  `((t . ,(N 260 20 (appl (_ $hom $X) $f $g) #:w 80))
                    (l . ,(N 120 95 (pare (Pi (Ty $x $X) (&-> (Fib $f $x) (Fib $g $x)))) #:w 190))
                    (r . ,(N 410 95 (: (Pi (Ty $a $A) (Fib $g (app $f $a))) ".") #:w 140)))
                  (E 't 'l (sm $alpha))
                  (E 't 'r (sm $beta) #:side 1)
                  (E 'l 'r (sm $gamma) #:side 1))
              "给定" $X "上的一个态射" (Ty (tu0 $h $H) (appl (_ $hom $X) $f $g))
              ", 我们也说" (appl $alpha $h $H) "是它" (B "在纤维上的作用") ".")
          (Li "给定" (Ty (tu0 $h $H) (appl (_ $hom $X) $f $g)) ", 证明以下命题等价:"
              (Enum "i"
                    (Li "映射" (Ty $h (&-> $A $B)) "是一个等价.")
                    (Li "在纤维上的作用"
                        (MB (Ty (appl $alpha $h $H) (Pi (Ty $x $X) (&-> (Fib $f $x) (Fib $g $x)))))
                        "是一个等价族.")
                    (Li "对于每个映射" (Ty $i (&-> $C $X)) ", 由"
                        (&:= (&circ (tu0 $k $K) (tu0 $h $H))
                             (tu0 (&circ $k $h) (&cdot $H (@ (&cdot $K $h)))))
                        "给出的前复合函数"
                        (MB (Ty (&circ $blank (tu0 $h $H))
                                (&-> (appl (_ $hom $X) $g $i) (appl (_ $hom $X) $f $i))))
                        "是一个等价."))
              "由此得出, 类型" (Sigma (Ty $h (&simeq $A $B)) (&htpy $f (&circ $g $h)))
              "等价于等价族的类型"
              (MB (Pi (Ty $x $X) (&simeq (Fib $f $x) (Fib $g $x))) "."))))
   ((Ex "13.16")
    "设" $A "和" $B "是集合. 证明从" $A "到" $B "的等价的类型" (&simeq $A $B)
    "等价于从" $A "到" $B "的" (B "同构") "的类型" (&cong $A $B)
    ", 即由"
    (MB (Lines (Ty $f (&-> $A $B))
               (Ty $g (&-> $B $A))
               (Ty $H (&= (&circ $f $g) $id_B))
               (Ty $K (&= (&circ $g $f) $id_A))))
    "组成的四元组" (tu0 $f $g $H $K) "的类型.")
   ((Ex "13.17")
    "假设" (Ty $A (&-> $I $Universe)) "是具有可判定相等的集合" $I
    "上的一个类型族. 证明"
    (MB (&<-> (pare (Pi (Ty $i $I) (app $is-contr $A_i)))
              (app $is-contr (pare (Pi (Ty $i $I) $A_i)))) "."))
   ((Ex "13.18")
    "(Shulman) 考虑一个截面-收缩对"
    (MB (: $A (Arr $i) $X (Arr $r) $A))
    "其中" (Ty $H (&htpy (&circ $r $i) $id)) ", 并定义" (&:= $f (&circ $i $r))
    ". 构造一个等价"
    (MB (&simeq $A (Sigma (Ty $x (&-> $NN $X)) (Pi (Ty $n $NN) (&= (app $f (_ $x (&+ $n $1))) $x_n)))) "."))
   ;chapter 14
   (H2. "命题截断" #:id "ch-14")
   (P "在数学中, 常常表达某一类对象有居留元 (inhabited) 这一性质, 而不在这些对象上施加额外的结构. "
      "例如, 当我们断言一个集合是有限的这一性质时, 我们只是声称对于某个" $n
      ", 存在一个到标准有限集" (cur0 (&cm $0 $..h (&- $n $1)))
      "的双射, 而不是说这个集合带有这样一个双射. 有限集与带有一个到标准有限集的双射的集合之间, "
      "确实有概念上的区别. 后一个概念是有限" (Em "全序")
      "集的概念. 这一区别源于有限性是一个性质, 而到标准有限集的双射可能有许多个.")
   (P "对于映射的像, 也可以作类似的观察. 注意, 在一个给定映射" (Ty $f (&-> $A $B))
      "的像中是一个性质. 当我们声称" (Ty $b $B) "在" $f "的像中时, 我们只是声称使得"
      (&= (app $f $a) $b) "的" (Ty $a $A) "的类型有居留元. 另一方面, 我们在"
      (ExRef "10.8") "中看到, 带有一个使得" (&= (app $f $a) $b) "的" (Ty $a $A)
      "的" (Ty $b $B) "的类型等价于类型" $A ", 即我们有一个等价"
      (MB (&simeq $A (Sigma (Ty $b $B) (Sigma (Ty $a $A) (&= (app $f $a) $b)))) ".")
      "这里显然有些不对劲, 因为类型" $A "常常不是类型" $B "的子类型, 而我们期望" $f
      "的像是" $B "的子类型. 因此我们看到, 类型" (Sigma (Ty $a $A) (&= (app $f $a) $b))
      "并没有完全抓住" $b "在" $f "的像中这一概念. 区别仍然在于" (Fib $f $b)
      "常常不是命题, 而我们想要表达的是" $f "在" $b "处的原像有居留元这一命题.")
   (P "为了在类型论中正确地把握有限性和映射的像这两个概念, 以及许多其他数学概念, "
      "我们需要一种方式来断言一个类型有居留元这一" (Em "命题")
      ". 一个类型" $A "有居留元这一命题被称为" $A "的命题截断.")
   (H3. "命题截断的泛性质" #:id "sec-14.1")
   (P "类型" $A "的命题截断是一个命题" (Trunc $A) ", 它带有一个映射"
      (MB (Ty $eta (&-> $A (Trunc $A))) ".")
      "这个映射保证了, 如果我们有一个元素" (Ty $a $A) ", 那么" $A "有居留元这一命题"
      (Trunc $A) "成立. 命题截断的完整规定包括映射" $eta "的泛性质. 在本节中, "
      "我们将以完全的一般性规定一个映入命题" $P "的映射" (Ty $f (&-> $A $P)) "何时是命题截断.")
   ((Definition #:id "e-14.1.1")
    "设" $A "是一个类型, " (Ty $f (&-> $A $P)) "是一个映入命题" $P
    "的映射. 我们说" $f (B (Span "是" $A "的一个命题截断")) ", 如果对于每个命题" $Q
    ", 前复合映射"
    (MB (Ty (&circ $blank $f) (&-> (@ (&-> $P $Q)) (@ (&-> $A $Q)))))
    "是一个等价. " $f "的这个性质被称为" (B (Span $A "的命题截断的泛性质")) ".")
   ((Remark #:id "e-14.1.2")
    "利用等价是具有可缩纤维的映射这一事实, 我们可以重新表述命题截断的泛性质. 注意, 前复合映射"
    (Ty (&circ $blank $f) (&-> (@ (&-> $P $Q)) (@ (&-> $A $Q)))) "在映射"
    (Ty $g (&-> $A $Q)) "处的纤维是类型"
    (MB (Sigma (Ty $h (&-> $P $Q)) (&= (&circ $h $f) $g)) ".")
    "因此我们看到, 如果" $f "满足命题截断的泛性质, 那么这些纤维是可缩的. 换言之, "
    "对于每个映入命题" $Q "的映射" (Ty $g (&-> $A $Q)) ", 有唯一的映射" (Ty $h (&-> $P $Q))
    "使得" (&= (&circ $h $f) $g) ". 我们也说每个映入命题" $Q "的映射" (Ty $g (&-> $A $Q))
    "沿着" $f (Em "唯一地延拓") ", 如图所示"
    (Cor $A $P (: $Q ".") $f $g #f))
   ((Remark #:id "e-14.1.3")
    "对于任意两个命题" $P "和" $P^ ", 一个映射" (Ty $f (&-> $P $P^))
    "是等价当且仅当有一个函数" (Ty $g (&-> $P^ $P))
    ". 为了看出这一点, 只需注意任何这样的函数" $g "都是" $f "的逆, 因为" $P
    "中的任意两个元素都相等, " $P^ "中的任意两个元素也都相等."
    (Br)
    "注意, 对于任意类型" $X "和任意命题" $Q ", 类型" (&-> $X $Q)
    "是一个命题. 因此, 利用前面的观察得出, 只要有一个反方向的映射, 映射"
    (&-> (@ (&-> $P $Q)) (@ (&-> $A $Q))) "就是一个等价. 换言之, 为了证明一个映入命题" $P
    "的映射" (Ty $f (&-> $A $P)) "满足" $A "的命题截断的泛性质, 只需对每个命题" $Q
    "构造一个函数"
    (MB (&-> (@ (&-> $A $Q)) (@ (&-> $P $Q)))))
   (P "在下面的命题中, 我们证明一个类型" $A "的命题截断如果存在, 那么它在等价的意义下是唯一确定的. "
      "换言之, 一个类型" $A "的任意两个命题截断必定是等价的.")
   ((Proposition #:id "e-14.1.4")
    "设" $A "是一个类型, 并考虑映入两个命题" $P "和" $P^ "的两个映射"
    (MB (split16 (Ty $f (&-> $A $P)) (Txt "和") (Ty $f^ (&-> $A $P^))) ".")
    "如果以下三个断言中任意两个成立, 那么第三个也成立:"
    (Enum "i"
          (Li "映射" $f "是" $A "的一个命题截断.")
          (Li "映射" $f^ "是" $A "的一个命题截断.")
          (Li "有一个(唯一的)等价" (&simeq $P $P^) ".")))
   ((proof)
    "我们首先证明 (i) 和 (ii) 一起推出 (iii). 如果" $f "和" $f^ "都是" $A
    "的命题截断, 那么由" $f "和" $f^ "的泛性质, 我们有映射" (&-> $P $P^) "和"
    (&-> $P^ $P) ". 由于" $P "和" $P^ "都是命题, 由此得出" (&simeq $P $P^)
    ". 对于唯一性的断言, 注意类型" (&simeq $P $P^) "本身是一个命题."
    (Br)
    "最后, 我们证明 (iii) 推出 (i) 成立当且仅当 (ii) 成立. 假设我们有一个等价"
    (&simeq $P $P^) ", 设" $Q "是任意一个命题, 并考虑三角形"
    (CD 320 110
        `((t . ,(N 160 20 (@ (&-> $A $Q)) #:w 60))
          (l . ,(N 60 90 (@ (&-> $P $Q)) #:w 60))
          (r . ,(N 260 90 (: (@ (&-> $P^ $Q)) ",") #:w 70)))
        (E 't 'l #f #:dashed? #t)
        (E 't 'r #f #:dashed? #t)
        (E<-> 'l 'r))
    "其中" (&<-> (@ (&-> $P $Q)) (@ (&-> $P^ $Q))) "成立这一事实由" $P "等价于" $P^
    "这一假设得出. 我们从这个三角形看到"
    (MB (&<-> (pare (&-> (@ (&-> $A $Q)) (@ (&-> $P $Q))))
              (pare (&-> (@ (&-> $A $Q)) (@ (&-> $P^ $Q))))) ",")
    "而这推出 (i) 成立当且仅当 (ii) 成立.")
   ((Remark #:id "e-14.1.5")
    "人们可能会倾向于认为一个类型有居留元当且仅当它是非空的. 回忆一下, 一个类型" $A
    "是非空的, 如果它满足性质" (Neg2 $A) ". 确实, 类型" (Neg2 $A)
    "是一个命题, 并且它带有一个映射" (&-> $A (Neg2 $A)) ". 因此很自然会想知道映射"
    (&-> $A (Neg2 $A)) "是否满足命题截断的泛性质."
    (Br)
    "回忆我们在" (ExRef "4.3" " (b)") "中已经证明, 任何映射" (&-> $A (Neg2 $Q))
    "都可以延拓为一个映射" (&-> (Neg2 $A) (Neg2 $Q)) ", 如图所示"
    (Cor $A (Neg2 $A) (: (Neg2 $Q) ".") #f #f #f)
    "由此得出, 由用" (&-> $A (Neg2 $A)) "做前复合给出的自然映射"
    (MB (&-> (@ (&-> (Neg2 $A) (Neg2 $Q))) (@ (&-> $A (Neg2 $Q)))))
    "是一个等价. 然而, 这只给出了一个关于双重否定的命题的泛性质, "
    "而对于映射" (&-> $A (Neg2 $A)) ", 没有办法证明命题截断的更一般的泛性质. "
    "事实上, 在按照" (Href "#part-1" "第I部分")
    "中的方式建立起来的Martin-Löf依赖类型论中, 命题截断并不保证存在. "
    "因此, 我们将在类型论中添加新的规则来保证它们的存在.")
   (H3. "作为高阶归纳类型的命题截断" #:id "sec-14.2")
   (P "我们已经给出了类型" $A "的命题截断的一个规定, 并且已经看到, 这个由泛性质给出的规定"
      "在命题截断存在时, 在等价的意义下确定了它. 然而, 命题截断并不保证存在, "
      "所以我们将在类型论中添加新的规则, 保证任何类型都有命题截断. 我们通过把类型" $A
      "的命题截断表示为一个高阶归纳类型来做到这一点. 类型" $A "的命题截断" (Trunc $A)
      "与圆周一起, 是高阶归纳类型的最早的例子之一; 我们将在" (Ref "ch-21") "和"
      (Ref "ch-22") "中讨论圆周.")
   (P "高阶归纳类型的想法与普通归纳类型的想法类似, 只是增加了一个特性: "
      "高阶归纳类型的构造子也可以用来生成" (Em "identification")
      ". 换言之, 高阶归纳类型可以由两种构造子来规定:"
      (Enum "i"
            (Li (Em "点构造子") "用来生成高阶归纳类型的元素.")
            (Li (Em "路径构造子") "用来生成高阶归纳类型的元素之间的identification."))
      "然后, 高阶归纳类型的归纳原理告诉我们如何构造它上面的族的截面. "
      "因此, 高阶归纳类型的规则分为四组, 正如" (Ref "ch-4")
      "中普通归纳类型的规则那样: 形成规则, 构造子, 归纳原理和计算规则.")
   (H4 "形成规则与构造子")
   (P "命题截断的形成规则假定, 对于每个类型" $A ", 我们都可以形成" $A
      "的命题截断. 因此形成规则如下:"
      (MB (Rule #f (Jdg Γ (IsType $A)) (Jdg Γ (IsType (Trunc $A)))) ".")
      "此外, 我们将假设所有宇宙都对命题截断封闭. 换言之, 对于任意宇宙" $Universe
      ", 我们将假设规则"
      (MB (Rules (Rule #f $ (Jdg (Ty $X $Universe) (Ty (^ (Trunc $X) $caron) $Universe)))
                 (Rule #f $ (Jdg (Ty $X $Universe)
                                 (IsType (&jeq (app $T:script (^ (Trunc $X) $caron)) (Trunc (app $T:script $X)))))))))
   (P "一个(高阶)归纳类型的构造子说明了该类型带有什么结构. 在高阶归纳类型的情形下, "
      "可能有点构造子和路径构造子. 点构造子生成高阶归纳类型的元素, "
      "而路径构造子生成这些元素之间的identification. "
      "在命题截断的情形下, 有一个点构造子和一个路径构造子:"
      (MB (Lines (Ty $eta (&-> $A (Trunc $A)))
                 (: (Ty $alpha (Pi (Ty (&cm $x $y) (Trunc $A)) (&= $x $y))) ".")))
      "点构造子" $eta "有时被称为命题截断的" (B "单位") ". 它告诉我们, " $A
      "的任何元素也生成" (Trunc $A) "的一个元素. 路径构造子" $alpha "只是把"
      (Trunc $A) "的任意两个元素等同起来. 因此立即得出" (Trunc $A) "是一个命题.")
   ((Lemma #:id "e-14.2.1")
    "对于任意类型" $A ", 类型" (Trunc $A) "是一个命题.")
   (H4 "归纳原理与计算规则")
   (P "命题截断的归纳原理告诉我们如何构造依赖函数"
      (MB (Ty $h (Pi (Ty $t (Trunc $A)) (app $Q $t))) ".")
      "归纳原理将推出, 这样的依赖函数" $h "完全由它在" (Trunc $A)
      "的构造子上的行为决定. 类型" (Trunc $A) "有两个构造子: 点构造子" $eta
      "和路径构造子" $alpha ", 所以我们有两种情形需要考虑:"
      (Enum "i"
            (Li "把" $h "应用于形如" (app $eta $a) "的点, 给出一个依赖函数"
                (MB (Ty (&circ $h $eta) (Pi (Ty $a $A) (app $Q (app $eta $a)))) ".")
                "因此, " (Trunc $A) "的归纳原理有这样一个要求: 我们能构造"
                (MB (Ty $f (Pi (Ty $a $A) (app $Q (app $eta $a))))))
            (Li "为了把" $h "应用于路径" (appl $alpha $x $y) ", 我们需要用到"
                (Ref "e-5.4.2") "中的依赖路径作用. 对于每个" (Ty (&cm $x $y) (Trunc $A))
                ", 我们在类型" (app $Q $y) "中得到一个identification"
                (MB (Ty (Apd $h (appl $alpha $x $y)) (&= (TrP $Q (appl $alpha $x $y) (app $h $x)) (app $h $y))))
                "然而注意, " (app $h $x) "和" (app $h $y) "并不由我们对"
                (Ty $f (Pi (Ty $a $A) (app $Q (app $eta $a)))) "的选择决定. 因此, "
                (Trunc $A) "的归纳原理的第二个要求是, 无论" $h
                "取什么值, 它们都必须总是通过" $h "的依赖路径作用相联系. 因此, 这第二个要求是对于任意"
                (Ty $u (app $Q $x)) "和" (Ty $v (app $Q $y)) ", 有"
                (MB (&= (TrP $Q (appl $alpha $x $y) $u) $v) ".")
                "{译注: 原文此处写作" (_ $trp $P) ", 应为" (_ $trp $Q) ".}")))
   ((Definition #:id "e-14.2.2")
    $A "的命题截断" (Trunc $A) "的" (B "归纳原理") "断言, 对于" (Trunc $A)
    "上的任意类型族" $Q ", 如果我们有"
    (MB (Ty $f (Pi (Ty $a $A) (app $Q (app $eta $a)))))
    "并且对于任意" (Ty $u (app $Q $x)) ", " (Ty $v (app $Q $y)) "以及任意"
    (Ty (&cm $x $y) (Trunc $A)) ", 我们能构造identification"
    (MB (&= (TrP $Q (appl $alpha $x $y) $u) $v))
    "那么我们得到一个依赖函数"
    (MB (Ty $h (Pi (Ty $t (Trunc $A)) (app $Q $t))))
    "它带有一个同伦" (&htpy (&circ $h $eta) $f) ".")
   ((Remark #:id "e-14.2.3")
    "事实上, " (Trunc $A) "上的一个族" $Q "满足命题截断的归纳原理中的第二个要求, 当且仅当" $Q
    "是一族命题. 为了看出这一点, 只需注意沿着" (appl $alpha $x $y) "传送是一个嵌入. 因此对于任意"
    (Ty (&cm $u $v) (app $Q $x)) ", 我们有"
    (MB (&simeq (@ (&= (TrP $Q (appl $alpha $x $y) $u) (TrP $Q (appl $alpha $x $y) $v)))
                (@ (&= $u $v))) ".")
    "根据假设, 左边有一个identification, 所以" (app $Q $x) "中的任意两个元素" $u "和" $v "都相等.")
   (P "由于命题截断的归纳原理只适用于" (Trunc $A)
      "上的命题族, 由此也得出, 没有什么有意思的计算规则需要陈述: 命题中的任何identification都直接成立.")
   (H4 "泛性质")
   (P "现在我们已经完成了把命题截断描述为一个高阶归纳类型, 所以是时候证明它符合我们对命题截断给出的规定了. "
      "换言之, 我们必须证明映射" (Ty $eta (&-> $A (Trunc $A))) "满足命题截断的泛性质.")
   ((Theorem #:id "e-14.2.4")
    "映射" (Ty $eta (&-> $A (Trunc $A))) "满足命题截断的泛性质.")
   ((proof)
    "为了证明" (Ty $eta (&-> $A (Trunc $A))) "满足" $A "的命题截断的泛性质, 只需对于任意命题" $Q
    "构造一个映射"
    (MB (&-> (@ (&-> $A $Q)) (@ (&-> (Trunc $A) $Q))))
    "考虑一个映射" (Ty $f (&-> $A $Q)) ". 那么我们将用命题截断的归纳原理构造一个函数"
    (&-> (Trunc $A) $Q) ". 我们必须提供一个函数" (&-> $A $Q) ", 这是我们已经假设了的; 并且我们必须证明对于任意"
    (Ty (&cm $u $v) $Q) "和任意" (Ty (&cm $x $y) (Trunc $A)) ", 有"
    (MB (&= (TrP (Lam $x $Q) (appl $alpha $x $y) $u) $v) ".")
    "然而, 由" $Q "是命题这一假设, 我们有这样的identification, 所以证明完成.")
   (P "命题截断的泛性质的一个简单应用是, " (Trunc $blank) "以函子性的方式作用于函数.")
   ((Proposition #:id "e-14.2.5")
    "对于任意两个类型" $A "和" $B ", 有一个映射"
    (MB (Ty (Trunc $blank) (&-> (@ (&-> $A $B)) (@ (&-> (Trunc $A) (Trunc $B))))))
    "使得"
    (MB (Lines (&htpy (Trunc $id) $id)
               (: (&htpy (Trunc (&circ $g $f)) (&circ (Trunc $g) (Trunc $f))) "."))))
   ((proof)
    "对于任意" (Ty $f (&-> $A $B)) ", 映射" (Ty (Trunc $f) (&-> (Trunc $A) (Trunc $B)))
    "被定义为唯一的延拓"
    (Sq $A $B (Trunc $A) (: (Trunc $B) ".") $f $eta $eta (Trunc $f) #:dashed? #t)
    "为了看出" (Trunc $blank) "保持恒等映射和复合, 只需注意" (_ $id (Trunc $A)) "是" $id_A
    "的一个延拓, 而" (&circ (Trunc $g) (Trunc $f)) "是" (&circ $g $f)
    "的一个延拓. 因此由唯一性就得到了这些同伦.")
   (H3. "类型论中的逻辑" #:id "sec-14.3")
   (P "在" (Ref "ch-7") "中, 我们通过Curry-Howard对应在类型论中解释了逻辑, "
      "它规定析取 (" $disj ") 由余积解释, 存在量词 (" $exists ") 由" Σ
      "-类型解释. 然而, 当存在量词由" Σ "-类型解释时, 就不可能正确地表达某些概念, "
      "例如类型的有限性或在一个映射的像中, 因此我们将添加类型论中的逻辑的第二种解释, "
      "其中逻辑命题由类型论的命题, 即截断层级为" $-1 "的类型, 来解释.")
   (P "我们已经看到, 命题对笛卡尔积, 蕴涵以及以任意类型为指标的依赖积封闭. "
      "然而, 它们对余积不封闭, 并且如果" $P "是类型" $A "上的一族命题, 那么"
      (Sigma (Ty $x $A) (app $P $x)) "未必是命题. 因此, 我们将用命题截断来在类型论中解释析取和存在量词.")
   ((Definition #:id "e-14.3.1")
    "给定两个命题" $P "和" $Q ", 我们定义它们的" (B "析取")
    (MB (&:= (&disj $P $Q) (Trunc (&+ $P $Q))) "."))
   ((Proposition #:id "e-14.3.2")
    "考虑两个命题" $P "和" $Q ". 那么析取" (&disj $P $Q) "带有映射"
    (Ty $i (&-> $P (&disj $P $Q))) "和" (Ty $j (&-> $Q (&disj $P $Q)))
    ". 此外, 命题" (&disj $P $Q) "满足析取的泛性质: 对于任意命题" $R ", 我们有"
    (MB (&<-> (@ (&-> (&disj $P $Q) $R)) (@ (&c* (@ (&-> $P $R)) (@ (&-> $Q $R))))) "."))
   ((proof)
    "映射" $i "和" $j "定义为"
    (MB (Lines (&:= $i (&circ $eta $inl))
               (: (&:= $j (&circ $eta $inr)) ".")))
    "现在, 对于任意命题" $R ", 考虑以下映射的复合:"
    (MB (: (@ (&-> (&disj $P $Q) $R)) (Arr (&circ $blank $eta)) (@ (&-> (&+ $P $Q) $R))
           (Arr (&\|-> $h (tu0 (&circ $h $inl) (&circ $h $inr))))
           (&c* (@ (&-> $P $R)) (@ (&-> $Q $R)))) ".")
    "由命题截断的泛性质, 第一个映射是等价; 由余积的泛性质 (" (ExRef "13.8")
    "), 第二个映射是等价.")
   ((Definition #:id "e-14.3.3")
    "给定类型" $A "上的一族命题" $P ", 我们定义" (B "存在量化")
    (MB (&:= (Exists (Ty $x $A) (app $P $x)) (Trunc* (Sigma (Ty $x $A) (app $P $x)))) "."))
   ((Proposition #:id "e-14.3.4")
    "考虑类型" $A "上的一族命题" $P ". 那么存在量化" (Exists (Ty $x $A) (app $P $x))
    "带有一个依赖函数"
    (MB (Pi (Ty $a $A) (@ (&-> (app $P $a) (Exists (Ty $x $A) (app $P $x))))) ".")
    "此外, 命题" (Exists (Ty $x $A) (app $P $x)) "满足存在量化的泛性质: 对于任意命题" $Q ", 我们有"
    (MB (&<-> (pare (&-> (@ (Exists (Ty $x $A) (app $P $x))) $Q))
              (pare (Pi (Ty $x $A) (&-> (app $P $x) $Q)))) "."))
   ((proof)
    "依赖函数" (Ty $epsilon (Pi (Ty $a $A) (@ (&-> (app $P $a) (Exists (Ty $x $A) (app $P $x))))))
    "由" (&:= (appl $epsilon $a $p) (appl $eta $a $p)) "给出. "
    "现在考虑以下映射的复合"
    (MB (: (pare (&-> (@ (Exists (Ty $x $A) (app $P $x))) $Q)) $-->
           (pare (&-> (pare (Sigma (Ty $x $A) (app $P $x))) $Q)) $-->
           (pare (Pi (Ty $x $A) (&-> (app $P $x) $Q)))) ".")
    "由命题截断的泛性质, 这个复合中的第一个映射是等价; 由" Σ "-类型的泛性质 ("
    (Ref "e-13.3.1") "), 第二个映射是等价.")
   (P "在下表中, 我们概述了用类型论中的命题对逻辑联结词的解释."
      (CTable
       (Row "逻辑联结词" "类型论中的解释")
       (Row $top $unit)
       (Row $bottom $emptyT)
       (Row (&rArr $P $Q) (&-> $P $Q))
       (Row (&conj $P $Q) (&c* $P $Q))
       (Row (&disj $P $Q) (Trunc (&+ $P $Q)))
       (Row (&hArr $P $Q) (&<-> $P $Q))
       (Row (Exists (Ty $x $A) (app $P $x)) (Trunc* (Sigma (Ty $x $A) (app $P $x))))
       (Row (Forall (Ty $x $A) (app $P $x)) (Pi (Ty $x $A) (app $P $x)))))
   (H3. "把命题截断映入集合" #:id "sec-14.4")
   (P "命题截断的泛性质只在我们想要定义一个映入命题的映射时适用. 然而, "
      "在某些情形下, 我们可能想把命题截断映入一个不是命题的类型. 这里我们将看看在这种情形下可以怎么做.")
   (P "如果我们想定义一个映射" (&-> (Trunc $A) $X) ", 一种策略是找到" $X "上的一个类型族" $P
      ", 使得类型" (Sigma (Ty $x $X) (app $P $x)) "是一个命题. 在这种情形下, "
      "我们可以用命题截断的泛性质从一个映射" (&-> $A (Sigma (Ty $x $X) (app $P $x)))
      "得到一个映射" (&-> (Trunc $A) (Sigma (Ty $x $X) (app $P $x)))
      ", 然后只需与投影映射复合.")
   ((Example #:id "e-14.4.1")
    "考虑自然数的一个" (B "可判定子类型") $P ", 即一个子类型" (Ty $P (&-> $NN $Prop_U))
    ", 使得每个" (app $P $n) "都是可判定的. 我们断言有一个函数"
    (MB (&-> (Trunc* (Sigma (Ty $x $NN) (app $P $x))) (Sigma (Ty $x $NN) (app $P $x))) ".")
    "当然, 这里我们不能直接使用命题截断的泛性质. 然而, " $P
    "中至多只有一个" (Em "最小的") "自然数" $x ". 换言之, 我们断言类型"
    (MBL "(&lowast;)" (Sigma (Ty $x $NN) (&c* (app $P $x) (app (_ $is-lower-bound $P) $x))))
    "是一个命题. 为了看出这一点, 注意类型" (app (_ $is-lower-bound $P) $x)
    "是一个命题. 由每个" (app $P $x) "都是命题这一假设, 现在得出, 任意两个在" $P
    "中并且都是" $P "的下界的自然数" (Ty (&cm $x $y) $NN)
    ", 作为式(&lowast;)的类型中的元素相等, 当且仅当它们作为自然数相等. 此外, 由于" $x "和" $y
    "都是" $P "的下界, 由此得出" (&<= $x $y) "和" (&<= $y $x) ", 所以确实有" (&= $x $y) "成立."
    (Br)
    "由式(&lowast;)中的类型是命题这一观察, 我们可以由命题截断的泛性质定义一个映射"
    (MB (&-> (Trunc* (Sigma (Ty $x $NN) (app $P $x)))
             (Sigma (Ty $x $NN) (&c* (app $P $x) (app (_ $is-lower-bound $P) $x)))) ".")
    "利用" $P "的可判定性, 我们在" (Ref "e-8.3.2") "中构造过一个映射"
    (MB (&-> (Sigma (Ty $x $NN) (app $P $x))
             (Sigma (Ty $x $NN) (&c* (app $P $x) (app (_ $is-lower-bound $P) $x)))) ".")
    "作为这一观察的推论, 我们看到对于" $Fin_k "上的任意可判定子类型" $P ", 也有一个映射"
    (MB (&-> (Trunc* (Sigma (Ty $x $Fin_k) (app $P $x))) (Sigma (Ty $x $Fin_k) (app $P $x))) "."))
   ((Remark #:id "e-14.4.2")
    "我们在" (Ref "e-14.4.1") "中对" $NN "的可判定子类型构造的类型为"
    (MB (&-> (Trunc* (Sigma (Ty $x $NN) (app $P $x))) (Sigma (Ty $x $NN) (app $P $x))))
    "的函数, 是能够得到一个函数"
    (MB (&-> (Trunc $A) $A))
    "的少见情形. 如果有这样一个函数" (&-> (Trunc $A) $A) ", 我们就说类型" $A "满足"
    (B "全局选择原理") ". 利用泛等公理, 我们将在" (Ref "e-17.5.3")
    "中看到, 并非每个类型都满足全局选择原理.")
   (P "更一般地, 我们可能希望定义一个映射" (&-> (Trunc $A) $B) ", 其中类型" $B
      "是一个集合. 在这种情形下, 把" $A "的命题截断看作类型" $A "对于把" $A
      "的任意两个元素都联系起来的等价关系的商, 是有帮助的. 因此, 命题截断也可以由这个商的泛性质来刻画, "
      "当类型" $B "是集合时, 它可以用来把映射" (Ty $f (&-> $A $B)) "延拓为映射"
      (&-> (Trunc $A) $B) ". 想法是, 一个映入集合" $B "的映射" (Ty $f (&-> $A $B))
      "如果对于所有" (Ty (&cm $x $y) $A) "都满足" (&= (app $f $x) (app $f $y))
      ", 那么它就延拓为一个映射" (&-> (Trunc $A) $B) ".")
   ((Definition #:id "e-14.4.3")
    "一个映射" (Ty $f (&-> $A $B)) "被称为" (B "弱常值的") ", 如果它带有类型"
    (MB (&:= (app $is-weakly-constant $f) (Pi (Ty (&cm $x $y) $A) (&= (app $f $x) (app $f $y)))))
    "的一个元素.")
   ((Remark #:id "e-14.4.4")
    "一个常值映射" (&-> $A $B) "是形如" (_ $const $b) "的映射. 因此, 一个映射"
    (Ty $f (&-> $A $B)) "是常值的, 如果它带有一个元素" (Ty $b $B) "和一个同伦"
    (&htpy $f (_ $const $b)) ". 这是一个比弱常值映射更强的概念, 弱常值映射并不要求" $B
    "中有一个元素."
    (Br)
    "常值映射与弱常值映射之间的区别之一表现如下: 一个类型" $A "是可缩的当且仅当" $A
    "上的恒等映射是常值的, 而一个类型" $A "是命题当且仅当" $A "上的恒等映射是弱常值的.")
   ((Lemma #:id "e-14.4.5")
    "考虑一个交换三角形"
    (Cor $A (Trunc $A) $B $eta $f $g #:dashed? #f)
    "其中" $B "是任意一个类型. 那么映射" $f "是弱常值的.")
   ((proof)
    "由于假设了" $f "同伦于" (&circ $g $eta) ", 只需证明" (&circ $g $eta)
    "是弱常值的. 对于任意" (Ty (&cm $x $y) $A) ", 我们在" (Trunc $A) "中有identification "
    (Ty (appl $alpha $x $y) (&= (app $eta $x) (app $eta $y))) ". 利用" $g
    "在路径上的作用, 我们在" $B "中得到identification"
    (MB (Ty (Ap $g (appl $alpha $x $y)) (&= (app $g (app $eta $x)) (app $g (app $eta $y))))))
   (P "现在我们在一个归功于Kraus [9] 的定理中证明, 任何映入集合" $B "的弱常值映射"
      (Ty $f (&-> $A $B)) "都唯一地延拓为一个映射" (&-> (Trunc $A) $B)
      ". 因此我们得出结论: 为了定义一个映入集合" $B "的映射" (&-> (Trunc $A) $B)
      ", 只需定义一个映射" (Ty $f (&-> $A $B)) "并证明它是弱常值的.")
   ((Theorem #:id "e-14.4.6")
    (B "[Kraus]") " 设" $A "是一个类型, " $B "是一个集合. 那么由"
    (&\|-> $g (tu0 (&circ $g $eta) (Lam $x (Lam $y (Ap $g (appl $alpha $x $y))))))
    "给出的映射"
    (MB (&-> (@ (&-> (Trunc $A) $B))
             (Sigma (Ty $f (&-> $A $B)) (Pi (Ty (&cm $x $y) $A) (&= (app $f $x) (app $f $y))))))
    "是一个等价.")
   ((proof)
    "考虑一个带有" (Ty $H (Pi (Ty (&cm $x $y) $A) (&= (app $f $x) (app $f $y))))
    "的映射" (Ty $f (&-> $A $B)) ". 我们首先证明" $f "至多以一种方式延拓为映射"
    (&-> (Trunc $A) $B) ". 设" (Ty (&cm $g $h) (&-> (Trunc $A) $B))
    "是两个带有同伦" (&htpy $f (&circ $g $eta)) "和" (&htpy $f (&circ $h $eta))
    "的映射. 为了构造一个同伦" (&htpy $g $h) ", 注意由" $B "是集合这一假设, 每个相等类型"
    (&= (app $g $x) (app $h $x)) "都是命题. 因此我们可以由命题截断的归纳原理构造一个同伦"
    (&htpy $g $h) ". 由归纳原理, 只需构造一个同伦" (&htpy (&circ $g $eta) (&circ $h $eta))
    ", 而它可以从同伦" (&htpy $f (&circ $g $eta)) "和" (&htpy $f (&circ $h $eta)) "得到."
    (Br)
    "既然我们已经证明了唯一性, 剩下要构造映射" $f "的一个延拓. 我们首先断言类型"
    (MB (Sigma (Ty $b $B) (Trunc* (Sigma (Ty $x $A) (&= (app $f $x) $b)))))
    "是一个命题. 为了看出这一点, 考虑" $B "的这个子类型中的两个元素" $b "和" $b^
    ". 只需证明" (&= $b $b^) ". 由于假设了" $B "是集合, 相等类型" (&= $b $b^)
    "是一个命题. 因此我们可以假设一个带有" (Ty $p (&= (app $f $x) $b)) "的元素" (Ty $x $A)
    "和一个带有" (Ty $p^ (&= (app $f $x^) $b^)) "的元素" (Ty $x^ $A) ". 利用" $f
    "是弱常值的这一假设, 我们得到identification"
    (MB (: $b (Eqn (Inv $p)) (app $f $x) (Eqn (appl $H $x $x^)) (app $f $x^) (Eqn $p^) $b^) ".")
    "现在我们观察到映射" (Ty $f (&-> $A $B)) "如下唯一地分解"
    (CD 360 120
        `((a . ,(N 40 20 $A))
          (s . ,(N 250 20 (Sigma (Ty $b $B) (Trunc* (Sigma (Ty $x $A) (&= (app $f $x) $b)))) #:w 170 #:h 30))
          (b . ,(N 150 100 (: $B "."))))
        (E 'a 's (sm $g) #:dashed? #t)
        (E 'a 'b (sm $f) #:side 1)
        (E 's 'b (sm $pr_1)))
    "确实, 映射" $g "由" (&\|-> $x (tu0 (app $f $x) (appl $eta $x $refl))) "给出. 由于" $g
    "的陪域是一个命题, 我们通过" $A "的命题截断的泛性质得到一个唯一的映射"
    (Ty $h (&-> (Trunc $A) (Sigma (Ty $b $B) (Trunc* (Sigma (Ty $x $A) (&= (app $f $x) $b))))))
    ", 它带有一个同伦" (&htpy $g (&circ $h $eta)) ". 现在我们得到映射"
    (Ty (&circ $pr_1 $h) (&-> (Trunc $A) $B)) ", 它带有连接起来的同伦"
    (MB (: (&jeq (&circ (@ (&circ $pr_1 $h)) $eta) (&circ $pr_1 (@ (&circ $h $eta))))
           $htpy (&circ $pr_1 $g) $htpy $f) "."))
   (H3 "习题")
   ((Ex "14.1")
    "设" $A "是一个类型. 证明"
    (Enum "a"
          (Li (: (&<-> (Trunc (Trunc $A)) (Trunc $A)) "."))
          (Li (: (&<-> (Trunc (app $is-decidable $A)) (app $is-decidable (Trunc $A))) "."))
          (Li (: (&-> (app $is-decidable $A) (@ (&-> (Trunc $A) $A))) "."))
          (Li (: (&<-> (Neg2 (Trunc $A)) (Neg2 $A)) "."))
          (Li (: (&<-> (&disj (Trunc $A) (Trunc $B)) (Trunc (&+ $A $B))) "."))
          (Li (: (&<-> (Exists (Ty $x $A) (Trunc (app $B $x))) (Trunc (Sigma (Ty $x $A) (app $B $x)))) "."))
          (Li (: (Neg2 (@ (&-> (Trunc $A) $A))) "."))))
   ((Ex "14.2")
    "证明由" (&\|-> (&cm $x $y) (Trunc (&= $x $y))) "给出的" (B "仅仅相等")
    "关系是任意类型上的等价关系.")
   ((Ex "14.3")
    "考虑映入命题" $P "和" $Q "的两个映射" (Ty $f (&-> $A $P)) "和" (Ty $g (&-> $B $Q))
    ". 证明如果" $f "和" $g "都是命题截断, 那么映射" (Ty (&c* $f $g) (&-> (&c* $A $B) (&c* $P $Q)))
    "也是一个命题截断. 由此得出"
    (MB (&simeq (Trunc (&c* $A $B)) (&c* (Trunc $A) (Trunc $B))) "."))
   ((Ex "14.4")
    "考虑一个映入命题" $P "的映射" (Ty $f (&-> $A $P)) ". 我们说" $f "满足"
    (B (Span $A "的命题截断的依赖泛性质")) ", 如果对于" $P "上的任意命题族" $Q ", 前复合函数"
    (MB (Ty (&circ $blank $f) (&-> (pare (Pi (Ty $p $P) (app $Q $p))) (pare (Pi (Ty $x $A) (app $Q (app $f $x)))))))
    "是一个等价. 证明以下命题等价:"
    (Enum "i"
          (Li "映射" $f "是一个命题截断.")
          (Li "映射" $f "满足命题截断的依赖泛性质.")))
   ((Ex "14.5")
    "考虑一个映入命题" $P "的映射" (Ty $f (&-> $A $P)) "."
    (Enum "a"
          (Li "证明如果有一个映射" (Ty $g (&-> $P $A)) ", 那么" $f
              "是一个命题截断. 由此得出, 对于任意带有一个点" (Ty $a $A) "的类型" $A ", 常值映射"
              (MB (Ty (_ $const $star) (&-> $A $unit)))
              "是" $A "的一个命题截断.")
          (Li "证明如果" $A "是一个命题, 那么" $f "是命题截断当且仅当" $f
              "是等价. 由此得出, 如果" $A "是一个命题, 那么恒等函数" (Ty $id (&-> $A $A))
              "是一个命题截断.")))
   ((Ex "14.6")
    "考虑一个带有元素" (Ty $d (app $is-decidable $A)) "的类型" $A "."
    (Enum "a"
          (Li "定义一个函数" (Ty $f (&-> $A (Sigma (Ty $x $A) (&= (app $inl $x) $d))))
              ", 并证明" $f "是" $A "的一个命题截断.")
          (Li "考虑由"
              (MB (Lines (&:= (app $pi (app $inl $x)) $1)
                         (&:= (app $pi (app $inr $x)) $0)))
              "定义的函数" (Ty $pi (&-> (app $is-decidable $A) $Fin_2))
              ". 定义一个函数" (Ty $g (&-> $A (@ (&= (app $pi $d) $1))))
              ", 并证明" $g "是" $A "的一个命题截断.")))
   ((Ex "14.7")
    "考虑一个类型" $A "的命题截断" (Trunc $A) "上的一族" (@ (&+ $k $1))
    "-截断的类型" $B ". 证明由" (&\|-> $f (&circ $f $eta)) "给出的映射"
    (MB (&-> (pare (Pi (Ty $x (Trunc $A)) (app $B $x))) (pare (Pi (Ty $x $A) (app $B $x)))))
    "是一个" $k "-截断的映射.")
   ((Ex "14.8")
    "考虑一个宇宙" $Universe ", 设" $P_1 "和" $P_2 "是" $Universe "中的命题, 并且设" $P
    "是" $Universe "中的类型" $A "上的一族" $Universe "中的命题. 构造以下等价:"
    (MB (DTab "right center left"
              (list $top $simeq (: (Pi (Ty $Q $Prop_U) (&-> $Q $Q)) ","))
              (list $bottom $simeq (: (Pi (Ty $Q $Prop_U) $Q) ","))
              (list (Trunc $A) $simeq (: (Pi (Ty $Q $Prop_U) (&-> (@ (&-> $A $Q)) $Q)) ","))
              (list (&disj $P_1 $P_2) $simeq
                    (: (Pi (Ty $Q $Prop_U) (&-> (@ (&-> $P_1 $Q)) (@ (&-> (@ (&-> $P_2 $Q)) $Q)))) ","))
              (list (&conj $P_1 $P_2) $simeq
                    (: (Pi (Ty $Q $Prop_U) (&-> (@ (&-> $P_1 (@ (&-> $P_2 $Q)))) $Q)) ","))
              (list (&rArr $P_1 $P_2) $simeq
                    (: (Pi (Ty $Q $Prop_U) (&-> $P_1 (@ (&-> (@ (&-> $P_2 $Q)) $Q)))) ","))
              (list (Neg $A) $simeq (: (Pi (Ty $Q $Prop_U) (&-> $A $Q)) ","))
              (list (Exists (Ty $x $A) (app $P $x)) $simeq
                    (: (Pi (Ty $Q $Prop_U) (&-> (pare (Pi (Ty $x $A) (&-> (app $P $x) $Q))) $Q)) ","))
              (list (Forall (Ty $x $A) (app $P $x)) $simeq
                    (: (Pi (Ty $Q $Prop_U) (Pi (Ty $x $A) (&-> (@ (&-> (app $P $x) $Q)) $Q))) ","))
              (list (Trunc (&= $a $x)) $simeq
                    (: (Pi (Ty $Q (&-> $A $Prop_U)) (&-> (app $Q $a) (app $Q $x))) "."))))
    "这些是逻辑运算的" (B "非直谓编码") ". " (Em "注:")
    " 看起来我们本可以用" (Trunc $A) "的非直谓编码来定义它. 然而, 如果我们把它当作定义, "
    "就有一个微妙的问题: 映射"
    (MB (&-> $A (Pi (Ty $Q $Prop_U) (&-> (@ (&-> $A $Q)) $Q))))
    "只对等价于" $Universe "中的命题的那些命题满足命题截断的泛性质.")
   ((Ex "14.9")
    "在这个练习中, 我们把" (B "区间") "引入为一个高阶归纳类型" $II
    ", 它带有两个点构造子和一个路径构造子"
    (MB (Lines (Ty (&cm $source $target) $II)
               (: (Ty $path:sf (&= $source $target)) ".")))
    $II "的归纳原理断言, 对于" $II "上的任意类型族" $P ", 如果我们有"
    (MB (Lines (Ty $u (app $P $source))
               (Ty $v (app $P $target))
               (: (Ty $p (&= (TrP $P $path:sf $u) $v)) ",")))
    "那么有一个截面" (Ty $f (Pi (Ty $x $II) (app $P $x))) ", 它带有identification"
    (MB (Lines (Ty $alpha (&= (app $f $source) $u))
               (Ty $beta (&= (app $f $target) $v))))
    "以及一个identification " $gamma ", 它见证了方块"
    (CD 420 130
        `((a . ,(N 90 20 (TrP $P $path:sf (app $f $source)) #:w 130))
          (b . ,(N 330 20 (TrP $P $path:sf $u) #:w 90))
          (c . ,(N 90 110 (app $f $target) #:w 60))
          (d . ,(N 330 110 $v #:w 20)))
        (E2 'a 'b (sm (Ap (app (_ $trp $P) $path:sf) $alpha)) #:lw 110)
        (E2 'a 'c (sm (Apd $f $path:sf)) #:side 1)
        (E2 'b 'd (sm $p))
        (E2 'c 'd (sm $beta) #:side 1))
    "交换. 注意, " $II "的构造子诱导出一个由"
    (&\|-> $f (tu0 (app $f $source) (app $f $target) (Apd $f $path:sf))) "给出的映射"
    (MB (Ty $epsilon (&-> (pare (Pi (Ty $x $II) (app $P $x)))
                          (pare (Sigma (Ty $u (app $P $source))
                                       (Sigma (Ty $v (app $P $target)) (&= (TrP $P $path:sf $u) $v)))))) ".")
    (Enum "a"
          (Li "按以下方式刻画映射" $epsilon "的陪域的相等类型: 对于" $epsilon
              "的陪域中的任意" (tu0 $u $v $q) "和" (tu0 $u^ $v^ $q^) ", 构造一个从类型"
              (&= (tu0 $u $v $q) (tu0 $u^ $v^ $q^)) "到类型"
              (MB (Sigma (Ty $alpha (&= $u $u^)) (Sigma (Ty $beta (&= $v $v^))
                                                       (&= (&cdot $q $beta)
                                                           (&cdot (Ap (app (_ $trp $P) $path:sf) $alpha) $q^)))) ",")
              "的等价.")
          (Li "证明" $II "的依赖泛性质, 即证明映射" $epsilon "是一个等价.")
          (Li "证明" $II "是可缩的.")))
   ))
