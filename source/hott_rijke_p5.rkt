#lang racket
(provide hott_rijke_p5)
(require SMathML "hott_rijke_defs.rkt")
;local notation
(define-sf*
  ($is-decidable "is-decidable")
  ($has-decidable-eq "has-decidable-eq")
  ($is-lower-bound "is-lower-bound")
  ($is-upper-bound "is-upper-bound")
  ($is-gcd "is-gcd")
  ($gcd:sf "gcd")
  ($is-proper-divisor "is-proper-divisor")
  ($is-prime "is-prime")
  ($collatz "collatz")
  ($booleanization "booleanization")
  ($reflect "reflect")
  ($w:sf "w")
  ($prime:sf "prime")
  ($prime-factors "prime-factors")
  ($list:sf "list")
  ($dist:sf "dist")
  ($Eq-copr "Eq-copr")
  ($is-decidable-is-prime "is-decidable-is-prime")
  ($is-prime-37 "is-prime-37"))
(define (IsDec A) (app $is-decidable A))
(define (HasDecEq A) (app $has-decidable-eq A))
(define $Eq_N (_ $Eq $NN))
(define (EqN m n) (appl $Eq_N m n))
(define $dist_N (_ $dist:sf $NN))
(define $divides (Mo "&mid;"))
(define $ndivides (Mo "&nmid;"))
(define $nlt (Mo "&nlt;"))
(define-infix*
  (&dvd $divides)
  (&ndvd $ndivides)
  (&nlt $nlt))
;(x | a) with parentheses, and (x | a) × (x | b)
(define (Dv x a) (@ (&dvd x a)))
(define (CDv x a b) (&c* (Dv x a) (Dv x b)))
(define (Gcd a b) (appl $gcd:sf a b))
(define $Fin_k (_ $Fin $k))
(define (LB P n) (app (_ $is-lower-bound P) n))
(define (UB P n) (app (_ $is-upper-bound P) n))
(define (IsGcd a b d) (app (_ $is-gcd (&cm a b)) d))
(define (Mab n) (appl $M $a $b n))
(define (PropDiv n d) (appl $is-proper-divisor n d))
(define (IsPrime n) (app $is-prime n))
(define $is-prime^ (&prime $is-prime))
(define (IsPrime^ n) (app $is-prime^ n))
(define (Rnm n m) (appl $R n m))
(define (Fact+1 n) (&+ (&fact n) $1))
(define $37 (Mn "37"))
(define $f~ (^^ $f (Mo "~")))
(define $g~ (^^ $g (Mo "~")))
(define $Fin_d+1 (_ $Fin (&+ $d $1)))
(define $ZZ/p (: $ZZ (Mo "/" #:attr* '((lspace "0") (rspace "0"))) $p))
(define $slash (Mo "/" #:attr* '((lspace "0") (rspace "0"))))
;pattern-matching definitions: rows (lhs rhs) aligned at :=
(define (Clauses . lr*)
  (apply Tab "right center left"
         (map (lambda (lr) (list (car lr) $:= (cadr lr))) lr*)))
;typing declarations aligned at the colon
(define (Typings . lr*)
  (apply Tab "right center left"
         (map (lambda (lr) (list (car lr) $: (cadr lr))) lr*)))
;rows aligned at judgmental equality
(define (JEqs . lr*)
  (apply Tab "right center left"
         (map (lambda (lr) (list (car lr) $jeq (cadr lr))) lr*)))
;with-abstraction: f(x) with [g(x)/y]
(define (With fx g pat)
  (split2 fx (It "with") (bra0 (: g $slash pat))))
(define (Star . x*) (apply MBL "(&lowast;)" x*))
(define (Star2 . x*) (apply MBL "(&lowast;&lowast;)" x*))
;truth table
(define rule-style "border-bottom: 1px solid; padding: 2px 10px")
(define (TRow style . x*)
  (apply Tr (map (lambda (x) (Td #:attr* `((style ,style)) x)) x*)))
(define truth-table
  (Table
   #:attr* '((style "margin: auto; border-collapse: collapse; border-top: 1px solid; border-bottom: 1px solid"))
   (Tr (Td #:attr* `((colspan "5") (style ,(string-append "text-align: center; " rule-style))) $is-decidable))
   (TRow rule-style $A $B (&+ $A $B) (&c* $A $B) (&-> $A $B))
   (TRow "padding: 2px 10px"
         (app $inl $a) (app $inl $b) (app $inl (app $inl $a)) (appl $inl $a $b) (app $inl (Lam $x $b)))
   (TRow "padding: 2px 10px"
         (app $inl $a) (app $inr $g) (app $inl (app $inl $a)) (app $inr (&circ $g $pr_2))
         (app $inr (Lam $h (app $g (app $h $a)))))
   (TRow "padding: 2px 10px"
         (app $inr $f) (app $inl $b) (app $inl (app $inr $b)) (app $inr (&circ $f $pr_1))
         (app $inl (&circ $ex-falso $f)))
   (TRow "padding: 2px 10px"
         (app $inr $f) (app $inr $g) (: $inr $af (bra0 (&cm $f $g))) (app $inr (&circ $f $pr_1))
         (app $inl (&circ $ex-falso $f)))))
(define hott_rijke_p5
  (list
   (H2. "初等数论中的可判定性" #:id "ch-8")
   (P "Martin-Löf的依赖类型论是构造性数学的一种基础, 但在构造性数学中, "
      "没有办法证明对任意命题" $P "都有" (: $P $disj (&neg $P)) "成立. "
      "同样地, 在类型论中, 没有办法对任意类型" $A "构造出类型"
      (&+ $A (&neg $A)) "的一个元素. 因此, 如果我们想要按照" $A
      "是空的还是非空的来分情况推理, 就必须先" (Em "证明") (&+ $A (&neg $A)) "成立.")
   (P "一个配备了类型" (&+ $A (&neg $A)) "的元素的类型" $A "被称为是"
      (Em "可判定的") ". 尽管我们无法证明所有类型都是可判定的, 但许多类型确实是可判定的. "
      "例子包括空类型, 以及任何配备了一个点的类型, 例如自然数的类型.")
   (P "可判定性是一个重要的概念, 在数论和有限数学中有许多应用, "
      "而在本章中, 我们将探索可判定性在初等数论中的应用. 例如, "
      "自然数对于" $NN "上的可判定类型族满足一个良序原理; "
      "可判定性可以用来构造任意两个自然数的最大公因数; "
      "它也可以用来证明存在无穷多个素数.")
   (H3. "可判定性与可判定相等" #:id "sec-8.1")
   ((Definition #:id "e-8.1.1")
    "一个类型" $A "被称为是" (B "可判定的") ", 如果它配备了类型"
    (MB (&:= (IsDec $A) (&+ $A (&neg $A))))
    "的一个元素. 类型" $A "上的一个类型族" $P "被称为是" (B "可判定的")
    ", 如果对于每个" (Ty $x $A) ", " (app $P $x) "都是可判定的.")
   ((Example #:id "e-8.1.2")
    "证明一个类型" $A "可判定的主要方式是, 要么构造一个元素" (Ty $a $A)
    ", 要么构造一个函数" (&-> $A $emptyT) ". 例如, 类型" $unit "和" $emptyT
    "是可判定的. 事实上, 我们有"
    (MB (Typings (list (app $inl $star) (IsDec $unit))
                 (list (app $inr $id) (IsDec $emptyT))))
    "此外, 任何配备了一个元素" (Ty $a $A) "的类型" $A "都是可判定的, "
    "因为对于这样的" $A ", 我们有" (Ty (app $inl $a) (IsDec $A)) ".")
   ((Example #:id "e-8.1.3")
    "使用" $A "可判定这一假设的主要方式是运用余积的归纳原理, 即分情况讨论."
    (Br)
    "例如, 如果" $A "和" $B "是可判定类型, 那么类型" (&+ $A $B) ", "
    (&c* $A $B) "和" (&-> $A $B) "也是可判定的. 这可以直接通过对类型为"
    (IsDec $A) "和" (IsDec $B) "的变量进行模式匹配来证明. "
    "当我们过一遍这些证明时, 熟悉的真值表就出现了:"
    truth-table
    "由于只要" $A "和" $B "都是可判定的, " (&-> $A $B)
    "就是可判定的, 由此也可以得出任何可判定类型" $A "的否定" (&neg $A) "是可判定的.")
   ((Example #:id "e-8.1.4")
    "由于空类型和单位类型都是可判定类型, 由此也可以得出, 对于每个"
    (Ty (&cm $m $n) $NN) ", 类型" (EqN $m $n) ", " (&<= $m $n) "和" (&< $m $n)
    "都是可判定的. 这三种情形的证明都是对" $m "和" $n "进行归纳."
    (Br)
    "例如, 为了证明对于每个" (Ty (&cm $m $n) $NN) ", " (EqN $m $n)
    "是可判定的, 我们只需注意到类型"
    (MB (JEqs (list (EqN $0_NN $0_NN) $unit)
              (list (EqN $0_NN (app $succ_N $n)) $emptyT)
              (list (EqN (app $succ_N $m) $0_NN) $emptyT)))
    "都是可判定的, 而类型" (&jeq (EqN (app $succ_N $m) (app $succ_N $n)) (EqN $m $n))
    "由归纳假设是可判定的.")
   (P $NN "具有可判定的观察相等这一事实也蕴涵了相等本身在" $NN "上是可判定的. "
      "这引出了可判定相等的一般概念, 它在许多关于可判定性的结果中都很重要.")
   ((Definition #:id "e-8.1.5")
    "我们说一个类型" $A "具有" (B "可判定相等") ", 如果对于每个"
    (Ty (&cm $x $y) $A) ", 相等类型" (&= $x $y) "都是可判定的. 我们记"
    (MB (&:= (HasDecEq $A) (Pi (Ty (&cm $x $y) $A) (IsDec (&= $x $y)))) "."))
   (P "在证明" $NN "具有可判定相等之前, 我们先证明: 如果" (&harr $A $B)
      "并且" $A "是可判定的, 那么" $B "必定是可判定的.")
   ((Lemma #:id "e-8.1.6")
    "考虑两个类型" $A "和" $B ", 并假设" (&harr $A $B) ". 那么" $A
    "是可判定的当且仅当" $B "是可判定的.")
   ((proof)
    "由于根据假设我们有函数" (Ty $f (&-> $A $B)) "和" (Ty $g (&-> $B $A))
    ", 由" (Ref "e-4.3.4") "我们得到函数"
    (MB (Typings (list $f~ (&-> (&neg $B) (&neg $A)))
                 (list $g~ (&-> (&neg $A) (&neg $B)))))
    "因此由" (Ref "e-4.4.2") "我们有函数"
    (MB (Typings (list (&+ $f $g~) (&-> (@ (&+ $A (&neg $A))) (@ (&+ $B (&neg $B)))))
                 (list (&+ $g $f~) (&-> (@ (&+ $B (&neg $B))) (@ (&+ $A (&neg $A))))))))
   ((Proposition #:id "e-8.1.7")
    "自然数上的相等是可判定的.")
   ((proof)
    "回忆" (Ref "e-6.3.3") ", 我们有"
    (MB (&harr (@ (&= $m $n)) (EqN $m $n)) ".")
    "因此由" (Ref "e-8.1.6") "即得结论, 因为我们已经在" (Ref "e-8.1.4")
    "中看到, 对于每个" (Ty (&cm $m $n) $NN) ", " (EqN $m $n) "都是可判定的.")
   (P "用类型论的给定规则当然无法证明每个类型都具有可判定相等. 事实上, 我们将在"
      (Ref "e-12.3.5") "中证明, 如果一个类型具有可判定相等, 那么它是一个" (Em "集合") ". "
      "然而, 除非假定" (Em "排中律") ", 否则也无法证明每个集合都具有可判定相等. "
      "我们将在" (Ref "sec-14.3") "讨论这一原理. 目前, 重要的是要记住, "
      "为了使用可判定性, 我们必须先" (Em "证明它成立") ", 而许多熟悉的类型确实具有可判定相等.")
   ((Proposition #:id "e-8.1.8")
    "对于每个" (Ty $k $NN) ", 标准有限类型" $Fin_k "都具有可判定相等.")
   ((proof)
    "回忆在" (ExRef "7.5") "中, 我们对每个" (Ty $k $NN) "在" $Fin_k
    "上构造了一个观察相等关系" (_ $Eq $k) ", 它满足"
    (MB (&harr (@ (&= $x $y)) (appl (_ $Eq $k) $x $y)) ".")
    "类型" (appl (_ $Eq $k) $x $y) "是可判定的, 因为它是用可判定类型"
    $emptyT "和" $unit "递归地定义的.")
   (P "我们可以利用有限类型" $Fin_k "具有可判定相等这一事实, 来证明"
      $NN "上的整除关系是可判定的.")
   ((Theorem #:id "e-8.1.9")
    "对于任意" (Ty (&cm $d $x) $NN) ", 类型" (&dvd $d $x) "都是可判定的.")
   ((proof)
    "注意" (&dvd $0 $x) "是可判定的, 因为" (&dvd $0 $x) "当且仅当" (&= $x $0)
    ", 而后者由" (Ref "e-8.1.7") "是可判定的. 因此只需证明"
    (&dvd (&+ $d $1) $x) "是可判定的."
    (Br)
    "由" (Ref "e-7.4.7") "可知, " (&dvd (&+ $d $1) $x)
    "成立当且仅当我们在" $Fin_d+1 "中有一个identification "
    (&= (_ (bra0 $x) (&+ $d $1)) $0) ". 因此结论由" $Fin_d+1
    "具有可判定相等这一事实得出.")
   (H3. "用分情况讨论进行构造" #:id "sec-8.2")
   (P "构造函数以及证明它们的性质的一种常见方式是分情况讨论. 例如, "
      "Collatz的一个著名函数就是通过对" $n "是偶数还是奇数分情况讨论来给出的:"
      (MB (&= (app $collatz $n)
              (Choice0 ((: $n $slash $2) (Txt "若&nbsp;" $n "&nbsp;是偶数"))
                       ((&+ (&i* $3 $n) $1) (Txt "若&nbsp;" $n "&nbsp;是奇数")))))
      "Collatz函数当然由这一规范唯一确定, 但重要的是要注意, "
      "要按照依赖类型论的规则定义Collatz函数, 还有一些工作要做. "
      "首先我们注意到, 由于Collatz函数是通过对" $n
      "是偶数还是奇数分情况讨论来给出的, 我们将不得不使用一个依赖函数, "
      "它见证了每个数要么是偶数要么是奇数这一事实. 换言之, 我们将用到依赖函数"
      (MB (Ty $d (Pi (Ty $n $NN) (IsDec (&dvd $2 $n)))) ",")
      "它由" (Ref "e-8.1.9") "给出. 类型" (IsDec (&dvd $2 $n)) "是余积"
      (&+ (@ (&dvd $2 $n)) (@ (&ndvd $2 $n))) ", 所以想法是对" (app $d $n)
      "是" (app $inl $x) "的形式还是" (app $inr $x)
      "的形式分情况讨论, 即运用余积的归纳原理. 然而, " (app $d $n)
      "并不是类型" (IsDec (&dvd $2 $n)) "的一个自由变量. 因此, 在进行归纳之前, "
      "我们必须先把元素" (app $d $n) (Em "推广") "为一个自由变量"
      (Ty $y (IsDec (&dvd $2 $n))) ". 换言之, 我们将先用余积的归纳原理定义一个函数"
      (MB (Ty $h (Pi (Ty $n $NN) (@ (&-> (IsDec (&dvd $2 $n)) $NN)))))
      "然后在" (appl $h $n $y) "中用" (app $d $n) "替换" $y
      ", 就得到了Collatz函数. 把这些想法放在一起, 我们就得到了Collatz函数的如下类型论定义.")
   ((Definition #:id "e-8.2.1")
    "记" (Ty $d (Pi (Ty $n $NN) (IsDec (&dvd $2 $n)))) "为" (Ref "e-8.1.9")
    "中给出的判定" (&dvd $2 $n) "的函数."
    (Enum "i"
          (Li "我们定义函数" (Ty $h (Pi (Ty $n $NN) (@ (&-> (IsDec (&dvd $2 $n)) $NN))))
              "为"
              (MB (Clauses (list (appl $h $n (appl $inl $m $p)) $m)
                           (list (appl $h $n (app $inr $f)) (&+ (&i* $3 $n) $1)))))
          (Li "我们定义" (B "Collatz函数") (Ty $collatz (&-> $NN $NN)) "为"
              (MB (&:= (app $collatz $n) (appl $h $n (app $d $n))) "."))))
   ((Remark #:id "e-8.2.2")
    "Collatz函数的形式构造背后的一般想法引出了类型论中" (Em "with-抽象")
    " (with-abstraction) 的概念. with-抽象是分情况讨论在类型论上精确的推广."
    (Br)
    "在完全的一般性下, 如果我们的目标是定义一个依赖函数"
    (Ty $f (Pi (Ty $x $A) (app $C $x))) ", 而我们已经有一个函数"
    (Ty $g (Pi (Ty $x $A) (app $B $x))) ", 那么只需定义一个依赖函数"
    (MB (Ty $h (Pi (Ty $x $A) (&-> (app $B $x) (app $C $x)))) ".")
    "事实上, 给定如上的" $g "和" $h ", 我们可以定义"
    (&:= $f (Lam $x (appl $h $x (app $g $x)))) ". 换言之, 为了用"
    (Ty (app $g $x) (app $B $x)) "来定义" (app $f $x) ", 我们把" (app $g $x)
    "推广为任意元素" (Ty $y (app $B $x)) ", 然后去定义一个元素"
    (Ty (appl $h $x $y) (app $C $x)) "."
    (Br)
    "with-抽象是表述这种定义的一种简洁方式. 在用with-抽象给出的定义中, 我们可以写"
    (MB (&:= (With (app $f $x) (app $g $x) $y) (appl $h $x $y)) ",")
    "来定义一个满足判断相等" (&jeq $f (Lam $x (appl $h $x (app $g $x))))
    "的函数" (Ty $f (Pi (Ty $x $A) (app $C $x))) ". 换言之, " (app $f $x)
    "被定义为以" (app $g $x) "代替" $y "的" (appl $h $x $y) "."
    (Br)
    "因此, Collatz函数的定义可以用with-抽象给出为"
    (MB (&:= (With (app $collatz $n) (app $d $n) $y) (appl $h $n $y)) ".")
    "{译注: 原文此处右边写作" (appl $h $x $y) ", 应为笔误.} "
    "然而, 回忆函数" $h "是通过对" $y "进行模式匹配定义的. "
    "我们可以把with-抽象和模式匹配结合起来, 得到Collatz函数的一个" (Em "直接")
    "定义, 它不再显式地提到函数" $h ". 这给了我们定义Collatz函数的如下简洁方式:"
    (MB (Clauses (list (With (app $collatz $n) (app $d $n) (appl $inl $m $p)) $m)
                 (list (With (app $collatz $n) (app $d $n) (app $inr $f)) (&+ (&i* $3 $n) $1))))
    "注意, 除了Collatz函数的规范中的信息之外, 用with-抽象给出的定义还告诉了我们, "
    "判定" $n "是否为偶数时用的是哪个判定过程. with-抽象与模式匹配的结合"
    "使我们可以略去函数" $h "的显式定义, 这正是with-抽象如此有用的原因.")
   (P "利用with-抽象, 我们可以对" (Ref "e-8.1.3") "中" (&-> $A $B) "和"
      (&c* $A $B) "的可判定性结果稍作改进, 我们将在构造最大公因数时用到这些改进后的结论.")
   ((Proposition #:id "e-8.2.3")
    "考虑一个可判定类型" $A ", 并设" $B "是一个配备了函数"
    (MB (&-> $A (IsDec $B)))
    "的类型. 那么类型" (&c* $A $B) "和" (&-> $A $B) "也是可判定的.")
   ((proof)
    "我们只证明关于" (&-> $A $B) "的可判定性的结论, 因为关于" (&c* $A $B)
    "的可判定性的结论可以类似地证明. 由于假设了" $A "是可判定的, 我们对"
    (&+ $A (&neg $A)) "分情况讨论. 在我们有" (Ty $f (&neg $A)) "的情形中, 我们有函数"
    (CD 320 52 `((a . ,(N 30 32 $A #:w 24))
                 (e . ,(N 160 32 $emptyT #:w 24))
                 (b . ,(N 290 32 $B #:w 24)))
        (E 'a 'e (sm $f))
        (E 'e 'b (sm $ex-falso)))
    "因此我们得到了元素" (Ty (app $inl (&circ $ex-falso $f)) (IsDec (&-> $A $B)))
    ". 在我们有元素" (Ty $a $A) "的情形中, 我们必须构造一个函数"
    (MB (Ty $d (&-> (@ (&-> $A (IsDec $B))) (IsDec (&-> $A $B)))) ".")
    "给定" (Ty $H (&-> $A (IsDec $B))) ", 我们可以用with-抽象对"
    (Ty (app $H $a) (&+ $B (&neg $B))) "分情况讨论. 因此函数" $d "定义为"
    (MB (Clauses (list (With (app $d $H) (app $H $a) (app $inl $b)) (app $inl (Lam $x $b)))
                 (list (With (app $d $H) (app $H $a) (app $inr $g))
                       (app $inr (Lam $h (app $g (app $h $a))))))))
   (P "对于" $NN "上的一般的可判定类型族" $P ", 我们无法证明类型"
      (MB (Pi (Ty $x $NN) (app $P $x)))
      "是可判定的. 然而, 如果我们预先知道对于任意" (&<= $m $x) ", " (app $P $x)
      "都成立, 那么我们就可以通过逐一检查直到" $m "为止的每个" (app $P $x)
      "的可判定性, 来判定" (Pi (Ty $x $NN) (app $P $x)) ".")
   ((Proposition #:id "e-8.2.4")
    "考虑" $NN "上的一个可判定类型族" $P ", 它配备了一个自然数" $m ", 使得类型"
    (MB (Pi (Ty $x $NN) (&-> (@ (&<= $m $x)) (app $P $x))))
    "是可判定的. 那么类型" (Pi (Ty $x $NN) (app $P $x)) "是可判定的.")
   ((proof)
    "我们的证明是对" $m "进行归纳, 但我们首先要通过对" $NN
    "上的所有可判定类型族进行量化, 来确保归纳假设足够强. 当然, 我们不能直接这样做. "
    "然而, 根据存在足够多宇宙的假设 (" (Ref "e-6.2.1") "), 存在一个包含" $P
    "的宇宙" $Universe ". 我们固定这个宇宙, 并对" $m
    "进行归纳来证明: 对于每个使得类型"
    (MB (Pi (Ty $x $NN) (&-> (@ (&<= $m $x)) (app $Q $x))))
    "是可判定的可判定类型族" (Ty $Q (&-> $NN $Universe)) ", 类型"
    (Pi (Ty $x $NN) (app $Q $x)) "同样是可判定的."
    (Br)
    "在基础情形中, 由假设即得类型" (Pi (Ty $x $NN) (app $Q $x))
    "是可判定的. {译注: 原文此处写作" (Pi (Ty $x $A) (app $Q $x)) ", 应为笔误.} "
    "对于归纳步骤, 设" (Ty $Q (&-> $NN $Universe)) "是一个可判定类型族, 使得类型"
    (MB (Pi (Ty $x $NN) (&-> (@ (&<= (&+ $m $1) $x)) (app $Q $x))))
    "是可判定的. 由于假设了" $Q "是可判定的, 我们可以对"
    (&+ (app $Q $0) (&neg (app $Q $0))) "分情况讨论. 在" (&neg (app $Q $0))
    "的情形中, 可以得出" (&neg (Pi (Ty $x $NN) (app $Q $x)))
    ". 在我们有" (Ty $q (app $Q $0)) "的情形中, 考虑由"
    (MB (&:= (app $Q^ $x) (app $Q (&+ $x $1))))
    "给出的类型族" (Ty $Q^ (&-> $NN $Universe)) ". 那么由于" $Q "是可判定的, "
    $Q^ "也是可判定的, 而且可以得出类型"
    (Pi (Ty $x $NN) (&-> (@ (&<= $m $x)) (app $Q^ $x)))
    "是可判定的. 因此, 归纳假设蕴涵了类型" (Pi (Ty $x $NN) (app $Q^ $x))
    "是可判定的. 在" (&neg (Pi (Ty $x $NN) (app $Q^ $x))) "的情形中, 可以得出"
    (&neg (Pi (Ty $x $NN) (app $Q $x))) ", 而在我们有一个函数"
    (Ty $g (Pi (Ty $x $NN) (app $Q^ $x))) "的情形中, 我们可以构造函数"
    (Ty $f (Pi (Ty $x $NN) (app $Q $x))) "为"
    (MB (Clauses (list (app $f $0) $q)
                 (list (app $f (&+ $x $1)) (app $g $x)))))
   ((Corollary #:id "e-8.2.5")
    "考虑" $NN "上的两个可判定类型族" $P "和" $Q ", 并假设" $P
    "配备了一个上界" $m ". 那么类型"
    (MB (Pi (Ty $n $NN) (&-> (app $P $n) (app $Q $n))))
    "是可判定的.")
   ((proof)
    "由于假设了" $m "是" $P "的一个上界, 可以得出对于任意" (&<= $m $n) "有"
    (&-> (app $P $n) (app $Q $n)) ". 有了这一观察, 我们应用" (Ref "e-8.2.4") "即可.")
   (H3. $NN "的良序原理" #:id "sec-8.3")
   (P "经典数学中自然数的良序原理断言, " $NN
      "的任何非空子集都有一个最小元. 为了在类型论中表述良序原理, 我们将使用"
      $NN "上的类型族, 而不是" $NN "的子集. 此外, 经典的良序原理默认子集是可判定的. "
      "因此, " $NN "的类型论良序原理是用" $NN "上的" (Em "可判定") "类型族来表述的.")
   ((Definition #:id "e-8.3.1")
    "设" $P "是" $NN "上的一个类型族, 不一定是可判定的."
    (Enum "i"
          (Li "我们说一个自然数" $n "是" $P "的一个" (B "下界")
              ", 如果它配备了类型"
              (MB (&:= (LB $P $n) (Pi (Ty $x $NN) (&-> (app $P $x) (@ (&<= $n $x))))))
              "的一个元素.")
          (Li "我们说一个自然数" $n "是" $P "的一个" (B "上界")
              ", 如果它配备了类型"
              (MB (&:= (UB $P $n) (Pi (Ty $x $NN) (&-> (app $P $x) (@ (&<= $x $n))))))
              "的一个元素.")))
   (P "因此, " $P "的一个极小元就是一个使得" (app $P $n) "成立, 并且也是" $P
      "的一个下界的自然数" $n ". " $NN "的良序原理断言, 对于任何可判定类型族" $P
      ", 只要对某个" $n "有" (app $P $n) "成立, 这样的元素就存在.")
   ((Theorem #:id "e-8.3.2")
    (B "[" $NN "的良序原理]") " "
    "设" $P "是" $NN "上的一个可判定类型族, 其中" $d "见证了" $P
    "是可判定的. 那么存在一个函数"
    (MB (Ty (appl $w:sf $P $d)
            (&-> (pare (Sigma (Ty $n $NN) (app $P $n)))
                 (pare (Sigma (Ty $m $NN) (&c* (app $P $m) (LB $P $m)))))) "."))
   ((proof)
    "根据存在足够多宇宙的假设 (" (Ref "e-6.2.1") "), 存在一个包含" $P
    "的宇宙" $Universe ". 我们不对给定的类型族" $P "证明这一结论, 而是对"
    (Ty $n $NN) "进行归纳来证明: 对于每个可判定类型族" (Ty $Q (&-> $NN $Universe))
    ", 都存在一个函数"
    (Star (&-> (app $Q $n) (pare (Sigma (Ty $m $NN) (&c* (app $Q $m) (LB $Q $m))))))
    "注意, 现在我们也对可判定类型族" (Ty $Q (&-> $NN $Universe))
    "进行了量化. 这稍微加强了归纳假设, 而我们将能够利用这一点."
    (Br)
    "基础情形是平凡的, 因为" $0_NN "是" $NN "上每个类型族的下界. "
    "对于归纳步骤, 假设式(&lowast;)对每个可判定类型族" (Ty $Q (&-> $NN $Universe))
    "成立. 此外, 设" (Ty $Q (&-> $NN $Universe)) "是一个配备了元素"
    (Ty $q (app $Q (app $succ_N $n))) "的可判定类型族. 我们的目标是构造类型"
    (MB (Sigma (Ty $m $NN) (&c* (app $Q $m) (LB $Q $m))))
    "的一个元素. 由于假设了" (app $Q $0_NN) "是可判定的, 只需构造一个函数"
    (MB (&-> (@ (&+ (app $Q $0_NN) (&neg (app $Q $0_NN))))
             (Sigma (Ty $m $NN) (&c* (app $Q $m) (LB $Q $m)))) ".")
    "因此我们可以对" (&+ (app $Q $0_NN) (&neg (app $Q $0_NN)))
    "分情况讨论. 在我们有类型" (app $Q $0_NN) "的一个元素的情形中, 立即可以得出"
    $0_NN "必定是极小的. 在" (&neg (app $Q $0_NN)) "的情形中, 我们考虑由"
    (MB (&:= (app $Q^ $n) (app $Q (app $succ_N $n))))
    "给出的" $NN "的可判定子集" $Q^ ". 由于我们有" (Ty $q (app $Q^ $n))
    ", 由归纳假设我们得到" $Q^ "中的一个极小元. 当然, 根据" (app $Q $0_NN)
    "不成立的假设, " $Q^ "的极小元也就是" $Q "的极小元.")
   (H3. "最大公因数" #:id "sec-8.4")
   (P "两个自然数" $a "和" $b "的最大公因数是一个自然数" (Gcd $a $b)
      ", 它满足如下性质: 对于任意" (Ty $x $NN) ","
      (MB (Tab "center center center"
               #:attr* '((columnspacing "2em"))
               (list (Txt (&dvd $x $a) "&nbsp;且&nbsp;" (&dvd $x $b))
                     (Txt "当且仅当")
                     (&dvd $x (Gcd $a $b)))))
      "换言之, 任何整除" $a "和" $b "的数" (Ty $x $NN)
      "也整除最大公因数. 此外, 由于" (Gcd $a $b) "整除它自身, 从反方向的蕴涵可以得出"
      (Gcd $a $b) "整除" $a "和" $b ".")
   (P "这一性质也可以看作是" $a "和" $b "的最大公因数之所以为最大公因数的"
      (Em "规范") ". 在数学的形式化发展中, 当你要构造一个满足某个规范的对象时, "
      "从那个规范出发会很有用. 例如, 定义最大公因数的方式不止一种. 我们在这里将在"
      (Ref "e-8.4.6") "中用良序原理来定义它, 但用Euclid算法的另一种定义当然也同样好, "
      "因为两种定义都满足唯一刻画它的那个规范. 因此我们给出最大公因数的如下规范.")
   ((Definition #:id "e-8.4.1")
    "考虑三个自然数" $a ", " $b "和" $d ". 我们说" $d "是" $a "和" $b "的一个"
    (B "最大公因数") ", 如果它配备了类型"
    (MB (&:= (IsGcd $a $b $d) (Pi (Ty $x $NN) (&harr (CDv $x $a $b) (Dv $x $d)))))
    "的一个元素.")
   (P "作为最大公因数这一性质在如下意义上唯一刻画了最大公因数.")
   ((Proposition #:id "e-8.4.2")
    "假设" $d "和" $d^ "都是" $a "和" $b "的最大公因数. 那么" (&= $d $d^) ".")
   ((proof)
    "如果" $d "和" $d^ "都是" $a "和" $b "的最大公因数, 那么" $d "和" $d^
    "都整除" $a "和" $b ", 因此可以得出" (&dvd $d $d^) "以及" (&dvd $d^ $d)
    ". 由于在" (ExRef "7.2") "中已经证明了整除关系是一个偏序, 由反对称性可以得出"
    (&= $d $d^) ".")
   (P "注意, 对于任意两个自然数" $a "和" $b ", 类型"
      (Star (Sigma (Ty $n $NN) (Pi (Ty $x $NN) (&-> (CDv $x $a $b) (Dv $x $n)))))
      "由" $a "和" $b "的公因数的所有倍数组成, 包括" $0 ". 另一方面, 类型"
      (Star2 (Sigma (Ty $n $NN) (Pi (Ty $x $NN) (&-> (Dv $x $n) (CDv $x $a $b)))))
      "由" $a "和" $b "的所有公因数组成, 但" (&= $a $0) "且" (&= $b $0)
      "的情形除外. 在这一情形中, 式(&lowast;&lowast;)中的类型由所有自然数组成.")
   (P "式(&lowast;)和式(&lowast;&lowast;)为我们提供了定义最大公因数的两种方式. "
      "我们既可以把" $a "和" $b "的最大公因数定义为式(&lowast;&lowast;)中的类型里最大的自然数, "
      "也可以把它定义为式(&lowast;)中的类型里最小的" (Em "非零")
      "自然数, 前提是我们对" (&= $a $0) "且" (&= $b $0)
      "的情形作例外处理. 由于我们已经建立了" $NN
      "的良序原理, 我们将选择第二种方式. 在" (ExRef "8.10") "中, 你将被要求证明, "
      $NN "上任何" (Em "有界的") "可判定类型族只要包含某个自然数, 就有一个最大值.")
   (P "为了用" $NN "的良序原理正确地定义最大公因数, 我们需要对式(&lowast;)中的类型族"
      "稍作修改. 我们如下定义这个类型族:")
   ((Definition #:id "e-8.4.3")
    "给定" (Ty (&cm $a $b) $NN) ", 我们定义" $NN "上的类型族" (appl $M $a $b) "为"
    (MB (&:= (Mab $n)
             (&-> (@ (&!= (&+ $a $b) $0))
                  (&c* (@ (&!= $n $0))
                       (pare (Pi (Ty $x $NN) (&-> (CDv $x $a $b) (Dv $x $n))))))) "."))
   (P "换言之, 如果" (&= (&+ $a $b) $0) ", 那么类型" (Sigma (Ty $n $NN) (Mab $n))
      "由所有自然数组成. 另一方面, 如果" (&!= (&+ $a $b) $0) ", 它由满足如下性质的非零自然数"
      $n "组成: " $a "和" $b "的任何公因数也整除" $n ". 这些恰好是" $a "和" $b
      "的最大公因数的非零倍数.")
   (P "由于我们打算应用良序原理, 我们必须证明类型族" (appl $M $a $b)
      "是可判定的. 在经典数学中这一步可以跳过, 因为在那里" $NN
      "的所有子集都是可判定的. 然而, 在我们目前的设定中, 我们别无选择, 只能证明它.")
   ((Proposition #:id "e-8.4.4")
    "对于每个" (Ty (&cm $a $b) $NN) ", 类型族" (appl $M $a $b) "都是可判定的.")
   ((proof)
    "类型" (&!= (&+ $a $b) $0) "是可判定的, 因为它是类型" (&= (&+ $a $b) $0)
    "的否定, 而后者由" (Ref "e-8.1.7") "是可判定的. 因此只需证明类型"
    (MB (&c* (@ (&!= $n $0)) (Pi (Ty $x $NN) (&-> (CDv $x $a $b) (Dv $x $n)))))
    "是可判定的, 并且由" (Ref "e-8.2.3") "我们还可以假设" (&!= (&+ $a $b) $0)
    ". 类型" (&!= $n $0) "同样由" (Ref "e-8.1.7") "是可判定的, 所以只需证明类型"
    (MB (Pi (Ty $x $NN) (&-> (CDv $x $a $b) (Dv $x $n))))
    "是可判定的. 类型" (CDv $x $a $b) "和" (Dv $x $n) "由" (Ref "e-8.1.9")
    "是可判定的, 所以由" (Ref "e-8.2.5") ", 只需验证以" (Ty $x $NN) "为指标的类型族"
    (CDv $x $a $b) "有一个上界. 如果" $x "是" $a "和" $b "的一个公因数, 那么可以得出"
    $x "整除" (&+ $a $b) ". 此外, 由于我们假设了" (&!= (&+ $a $b) $0) ", 可以得出"
    (&<= $x (&+ $a $b)) ". 这就给出了上界.")
   (P "我们几乎可以应用" $NN "的良序原理来定义最大公因数了. 只剩下要证明存在某个"
      (Ty $n $NN) "使得" (Mab $n) "成立. 我们在下面的引理中证明这一点.")
   ((Lemma #:id "e-8.4.5")
    "存在类型" (Mab (&+ $a $b)) "的一个元素.")
   ((proof)
    "为了构造类型" (Mab (&+ $a $b)) "的一个元素, 假设" (&!= (&+ $a $b) $0)
    ". 那么我们重言地有" (&!= (&+ $a $b) $0) ", 而且" $a "和" $b
    "的任何公因数也是" (&+ $a $b) "的因数.")
   ((Definition #:id "e-8.4.6")
    "我们用" $NN "的良序原理 (" (Ref "e-8.3.2") ") 把" (B "最大公因数")
    (Ty $gcd:sf (&-> $NN (@ (&-> $NN $NN)))) "定义为使得" (Mab $n)
    "成立的最小自然数" $n ", 这里用到了" (appl $M $a $b) "是一个可判定类型族 ("
    (Ref "e-8.4.4") ") 以及" (Mab (&+ $a $b)) "总是成立 (" (Ref "e-8.4.5") ").")
   ((Lemma #:id "e-8.4.7")
    "对于任意两个自然数" $a "和" $b ", 我们有" (&= (Gcd $a $b) $0) "当且仅当"
    (&= (&+ $a $b) $0) ".")
   ((proof)
    "为了证明正方向, 假设" (&= (Gcd $a $b) $0) ". 根据" (Gcd $a $b) "的定义, 我们有"
    (Mab (Gcd $a $b)) "成立. 更明确地说, 蕴涵"
    (MB (&-> (@ (&!= (&+ $a $b) $0))
             (&c* (@ (&!= (Gcd $a $b) $0))
                  (Pi (Ty $x $NN) (&-> (CDv $x $a $b) (Dv $x (Gcd $a $b)))))))
    "成立. 然而, 我们假设了" (&= (Gcd $a $b) $0) ", 所以从上面的蕴涵可以得出"
    (&neg (@ (&!= (&+ $a $b) $0))) ". 换言之, 我们有" (&neg (&neg (@ (&= (&+ $a $b) $0))))
    ". " $NN "上的相等是可判定的这一事实通过" (ExRef "4.3" "(d)") "蕴涵了"
    (&-> (&neg (&neg (@ (&= (&+ $a $b) $0)))) (@ (&= (&+ $a $b) $0)))
    ", 所以我们得出结论" (&= (&+ $a $b) $0) "."
    (Br)
    "对于反方向, 回忆不等式" (&<= (Gcd $a $b) (&+ $a $b)) "由极小性成立, 因为由"
    (Ref "e-8.4.5") ", " (Mab (&+ $a $b)) "成立. 因此如果" (&= (&+ $a $b) $0)
    ", 那么可以得出" (&<= (Gcd $a $b) $0) ", 这蕴涵了" (&= (Gcd $a $b) $0) ".")
   ((Theorem #:id "e-8.4.8")
    "对于任意两个自然数" $a "和" $b ", 数" (Gcd $a $b) "在" (Ref "e-8.4.1")
    "的意义上是" $a "和" $b "的一个最大公因数.")
   ((proof)
    "我们通过对" (&= (&+ $a $b) $0) "是否成立分情况讨论来给出证明. 如果我们假设"
    (&= (&+ $a $b) $0) ", 那么可以得出" (&= $a $0) "且" (&= $b $0) ", 并且由"
    (Ref "e-8.4.7") "也可以得出" (&= (Gcd $a $b) $0) ". 由于任何数都整除" $0
    ", 结论立即可得."
    (Br)
    "在" (&!= (&+ $a $b) $0) "的情形中, 由" (Ref "e-8.4.7") "可以得出也有"
    (&!= (Gcd $a $b) $0) ". 因此从" (Mab (Gcd $a $b)) "这一事实我们立即得到"
    (MB (Pi (Ty $x $NN) (&-> (CDv $x $a $b) (Dv $x (Gcd $a $b)))) ".")
    "因此还需证明, 如果" $x "整除" (Gcd $a $b) ", 那么" $x "整除" $a "和" $b
    ". 由整除关系的传递性, 只需证明" (Gcd $a $b) "整除" $a "和" $b ". 我们只证明"
    (Gcd $a $b) "整除" $a ", " (Gcd $a $b) "整除" $b "的证明是类似的."
    (Br)
    "由于" (Gcd $a $b) "非零, 由带余除法 (" (ExRef "7.9") ") 可以得出, 存在数" $q
    "和" (&< $r (Gcd $a $b)) ", 使得"
    (MB (&= $a (&+ (&d* $q (Gcd $a $b)) $r)) ".")
    "由这个等式和" (Ref "e-7.1.5") "可以得出, 任何整除" $a "和" $b "的数" $x
    "也整除" $r ", 因为我们已经注意到任何这样的" $x "都整除" (Gcd $a $b)
    ". 这一观察蕴涵了" (&= $r $0) ", 因为按构造我们有" (&< $r (Gcd $a $b))
    ", 而" (Gcd $a $b) "是极小的. 因此我们得出结论: " (Gcd $a $b) "整除" $a ".")
   (H3. "素数的无穷性" #:id "sec-8.5")
   (P "当自然数按整除关系排序时, 数" $1 "位于底部. 紧挨在" $1
      "上方的是素数. 素数上方是两个素数的乘积, 然后是三个素数的乘积, 依此类推. "
      "在这一序的顶部, 我们找到" $0 ". 对于任意自然数" $n ", 严格位于" $n
      "下方的数是" $n "的真因数. 因此, 一个素数就是恰好有一个真因数的数.")
   ((Definition #:id "e-8.5.1")
    (Enum "i"
          (Li "考虑两个自然数" $d "和" $n ". 那么" $d "被称为是" $n "的一个"
              (B "真因数") ", 如果它配备了类型"
              (MB (&:= (PropDiv $n $d) (&c* (@ (&!= $d $n)) (@ (&dvd $d $n)))))
              "的一个元素.")
          (Li "一个自然数" $n "被称为是" (B "素数") ", 如果它配备了类型"
              (MB (&:= (IsPrime $n) (Pi (Ty $x $NN) (&harr (PropDiv $n $x) (@ (&= $x $1))))))
              "的一个元素.")))
   ((Proposition #:id "e-8.5.2")
    "对于任意" (Ty $n $NN) ", 类型" (IsPrime $n) "都是可判定的.")
   ((proof)
    "我们先证明" (&harr (IsPrime $n) (IsPrime^ $n)) ", 其中"
    (MB (&:= (IsPrime^ $n) (&c* (@ (&!= $n $1)) (Pi (Ty $x $NN) (&-> (PropDiv $n $x) (@ (&= $x $1)))))) ".")
    "对于正方向, 只需注意" $1 "不是它自身的真因数, 因此" $1
    "不是素数. 对于反方向, 假设" (&!= $n $1) ", 并且" $n "的任何真因数都是" $1
    ". 那么可以得出" $1 "是" $n "的一个真因数, 这蕴涵了" $n "是素数."
    (Br)
    "现在我们接着证明, 对于每个" (Ty $n $NN) ", 类型" (IsPrime^ $n)
    "都是可判定的. 证明是对" (&= $n $0) "还是" (&!= $n $0) "分情况讨论. 在"
    (&= $n $0) "的情形中, 注意任何非零的数都是" $0 "的真因数, 因此"
    (IsPrime^ $0) "不成立. 特别地, " (IsPrime^ $0) "是可判定的."
    (Br)
    "现在假设" (&!= $n $0) ". 为了证明类型" (IsPrime^ $n) "是可判定的, 注意类型"
    (&!= $n $1) "是可判定的, 因为它是可判定类型" (&= $n $1) "的否定. 因此只需证明类型"
    (MB (Pi (Ty $x $NN) (&-> (PropDiv $n $x) (@ (&= $x $1)))))
    "是可判定的. 由于类型" (&c* (@ (&!= $x $n)) (@ (&dvd $x $n))) "和" (&= $x $1)
    "是可判定的, 由" (Ref "e-8.2.5") "可知, 只需验证对于任意" (Ty $x $NN) "有"
    (MB (&-> (@ (&c* (@ (&!= $x $n)) (@ (&dvd $x $n)))) (@ (&<= $x $n))) ".")
    "这由蕴涵" (&-> (@ (&dvd $x $n)) (@ (&<= $x $n))) "得出, 而这一蕴涵成立是因为我们假设了"
    (&!= $n $0) ".")
   (P "存在无穷多个素数的证明是这样进行的: 对于任意" (Ty $n $NN) ", 构造一个大于"
      $n "的素数. 数" (Fact+1 $n) "与任何数" (&<= $x $n)
      "互素. 因此存在一个最小的数" (&< $n $m) ", 它与任何数" (&<= $x $n)
      "互素, 并且可以得出这个数" $m "必定是素数.")
   ((Definition #:id "e-8.5.3")
    "对于任意两个自然数" $n "和" $m ", 我们定义类型"
    (MB (&:= (Rnm $n $m)
             (&c* (@ (&< $n $m))
                  (Pi (Ty $x $NN) (&-> (@ (&<= $x $n)) (@ (&-> (@ (&dvd $x $m)) (@ (&= $x $1)))))))) "."))
   ((Lemma #:id "e-8.5.4")
    "对于每个" (Ty (&cm $n $m) $NN) ", 类型" (Rnm $n $m) "都是可判定的.")
   ((proof)
    "类型" (&< $n $m) "是可判定的, 并且对于每个" (Ty $x $NN) ", 类型" (&<= $x $n) "和"
    (&-> (@ (&dvd $x $m)) (@ (&= $x $1))) "都是可判定的, 所以通过" (Ref "e-8.2.5")
    "可以得出乘积"
    (MB (Pi (Ty $x $NN) (&-> (@ (&<= $x $n)) (@ (&-> (@ (&dvd $x $m)) (@ (&= $x $1)))))))
    "是可判定的.")
   ((Lemma #:id "e-8.5.5")
    "对于每个" (Ty $n $NN) ", 存在类型" (Rnm $n (Fact+1 $n)) "的一个元素.")
   ((proof)
    (&< $n (Fact+1 $n)) "这一事实由" (&<= $n (&fact $n))
    "这一事实得出, 后者可以用归纳法证明. 我们把这一点留给读者, 而集中于结论的第二个方面: "
    "每个整除" (Fact+1 $n) "的" (&<= $x $n) "必定等于" $1 "."
    (Br)
    "为了看出这一点, 注意" (Fact+1 $n) "的任何因数都自动是非零的, 并回忆由"
    (ExRef "7.3") ", 任何非零的" (&<= $x $n) "都整除" (&fact $n)
    ". 因此可以得出, 任何整除" (Fact+1 $n) "的" (&<= $x $n) "也整除" (&fact $n)
    ", 从而它也整除" $1 ". 现在我们就完成了, 因为如果" $x "整除" $1 ", 那么"
    (&= $x $1) ".")
   (P "最后, 我们证明存在无穷多个素数.")
   ((Theorem #:id "e-8.5.6")
    "对于每个" (Ty $n $NN) ", 存在一个素数" (Ty $p $NN) "使得" (&< $n $p) ".")
   ((proof)
    "只需证明对于每个" (Em "非零的") (Ty $n $NN) ", 存在一个素数" (Ty $p $NN) "使得"
    (&<= $n $p) ". 设" $n "是一个非零自然数."
    (Br)
    "由于对于每个" (Ty $m $NN) ", 类型" (Rnm $n $m) "都是可判定的, 并且由"
    (Ref "e-8.5.5") ", " (Rnm $n (Fact+1 $n)) "成立, 由" $NN "的良序原理 ("
    (Ref "e-8.3.2") ") 可以得出, 存在一个极小的" (Ty $m $NN) "使得" (Rnm $n $m)
    "成立. 为了证明这个定理, 我们将证明这个数" $m "是素数, 即存在类型"
    (MB (&c* (@ (&!= $m $1)) (Pi (Ty $x $NN) (&-> (PropDiv $m $x) (@ (&= $x $1))))))
    "的一个元素."
    (Br)
    "首先, 我们注意到" (&!= $m $1) ", 因为按构造" (&< $n $m) "成立, 而" $n
    "被假设为非零. 因此只需证明" $1 "是" $m "唯一的真因数. 设" $x "是" $m
    "的一个真因数. 由于按构造" (Rnm $n $m) "成立, 我们将通过证明" (&<= $x $n)
    "成立来证明" (&= $x $1) "."
    (Br)
    "由于" $m "非零, 从假设" (&dvd $x $m) "可以得出" (&< $x $m) ". 因此由" $m
    "的极小性可以得出" (&neg (Rnm $n $x)) "成立. 然而, 由整除关系的传递性, " $x
    "的任何因数也是" $m "的因数. 因此可以得出, 任何整除" $x "的" (&<= $y $n)
    "都必定是" $1 ". 换言之,"
    (MB (Pi (Ty $y $NN) (&-> (@ (&<= $y $n)) (@ (&-> (@ (&dvd $y $x)) (@ (&= $y $1)))))))
    "成立. 由于" (&neg (Rnm $n $x)) "成立, 我们现在得出结论" (&nlt $n $x)
    ". 为了完成证明, 由此可以得出" (&<= $x $n) ".")
   (H3. "布尔反射" #:id "sec-8.6")
   (P "我们已经证明了对于每个" $n ", 类型" (IsPrime $n) "都是可判定的. 换言之, 对于每个"
      $n ", 都有一个元素" (Ty (app $d $n) (IsDec (IsPrime $n)))
      ". 因此原则上, 我们可以通过检视元素" (app $d $n) "来检查任何" (Em "特定的") "自然数" $n
      "是否为素数: 如果它对某个" (Ty $x (IsPrime $n)) "具有" (app $inl $x)
      "的形式, 那么" $n "是素数; 如果它对某个" (Ty $f (&neg (IsPrime $n))) "具有"
      (app $inr $f) "的形式, 那么" $n "不是素数. 换言之, 我们用类型论的计算规则对元素"
      (app $d $n) "求值, 然后就能看出" $n "是不是素数.")
   (P "计算机可以进行这样的求值, 但用手来进行这样的求值往往是不可行的. 此外, "
      "即使对于计算机来说, 对像" (app $is-decidable-is-prime $n)
      "这样的证明项求值的任务也可能很快就变得无法控制. 在本书内容的形式化中, "
      "当我们只是让证明助手Agda对项" (app $is-decidable-is-prime $7)
      "求值时, 它返回了一个430行代码的证明项, 而当我们让它对项"
      (app $is-decidable-is-prime $37) "求值时, 它返回了一个69373行代码的证明项. "
      "有一个好得多的办法: " (Em "布尔反射") ".")
   ((Definition #:id "e-8.6.1")
    "对于任意类型" $A ", 我们定义映射"
    (MB (Ty $booleanization (&-> (IsDec $A) $bool)))
    "为"
    (MB (Clauses (list (app $booleanization (app $inl $a)) $btrue)
                 (list (app $booleanization (app $inr $f)) $bfalse))))
   ((Theorem #:id "e-8.6.2")
    (B "[布尔反射原理]") " "
    "对于任意类型" $A "和任意判定" (Ty $d (IsDec $A)) ", 存在一个映射"
    (MB (Ty $reflect (&-> (@ (&= (app $booleanization $d) $btrue)) $A)))
    "使得" (&jeq (app $reflect (app $inl $a)) $a) ".")
   ((proof)
    "首先, 回忆由" (ExRef "6.2") ", 存在一个映射"
    (Ty $gamma (&-> (@ (&= $bfalse $btrue)) $emptyT))
    ". 我们用它通过如下的模式匹配来构造" $reflect ":"
    (MB (Clauses (list (appl $reflect (app $inl $a) $p) $a)
                 (list (appl $reflect (app $inr $f) $p) (app $ex-falso (app $gamma $p))))))
   ((Remark #:id "e-8.6.3")
    "由于数" $37 "是素数, 可以得出项"
    (MB (Ty (app $d $37) (IsDec (IsPrime $37))))
    "的布尔化的值为" (&jeq (app $booleanization (app $d $37)) $btrue)
    ". 因此由布尔反射可以得出"
    (Star (Ty (&:= $is-prime-37 (appl $reflect (app $d $37) $refl)) (IsPrime $37)))
    "然而, " $is-prime-37 "中的项并不包含关于数" $37
    "为什么是素数的任何显式信息. 它之所以能通过类型检查, 仅仅是因为" (app $d $37)
    "判断相等于某个形如" (Ty (app $inl $t) (IsDec (IsPrime $37)))
    "的项, 因此可以得出" $refl "是类型"
    (MB (&= (app $booleanization (app $d $37)) $btrue))
    "的一个identification."
    (Br)
    "因此, 要看出" $is-prime-37 "确实是类型" (IsPrime $37)
    "的一个元素, 就要求我们对项" (app $d $37)
    "求值. 这是无法用手完成的. 然而, 计算机证明助手能够完成这个任务. 因此在证明助手中, "
    "我们可以利用布尔反射, 把对可判定类型的判定算法求值的任务交给计算机. "
    "这一技术在用Coq形式化Feit-Thompson定理 [13] 的工作中是必不可少的. 书"
    (I "Mathematical Components") " [18] 中包含了更多关于在形式化数学中有效地使用布尔反射的信息."
    (Br)
    "不过, 不要用布尔反射来" (Q "解决") "你的家庭作业. 如果你的助教无法对你的解答求值, "
    "他们就会断定你没有展示出你对问题的清楚理解.")
   (H3 "习题")
   ((Ex "8.1")
    (Enum "a"
          (Li "在类型论中陈述Goldbach猜想.")
          (Li "在类型论中陈述孪生素数猜想.")
          (Li "在类型论中陈述Collatz猜想."))
    "如果你对这些未解决问题中的任何一个有了解答, 那么在把它投给"
    (I "Annals of Mathematics") "之前, 你当然应该先把它形式化.")
   ((Ex "8.2")
    "证明对于任意类型" $P ", 有"
    (MB (&-> (IsDec (IsDec $P)) (IsDec $P)) "."))
   ((Ex "8.3")
    "对于以" $Fin_k "为指标的任意可判定类型族" $P ", 构造一个函数"
    (MB (&-> (&neg (pare (Pi (Ty $x $Fin_k) (app $P $x))))
             (Sigma (Ty $x $Fin_k) (&neg (app $P $x)))) "."))
   ((Ex "8.4")
    (Enum "a"
          (Li "定义" (B "素数函数") (Ty $prime:sf (&-> $NN $NN)) ", 使得"
              (app $prime:sf $n) "是第" $n "个素数.")
          (Li "定义" (B "素数计数函数") (Ty $pi (&-> $NN $NN)) ", 它对每个"
              (Ty $n $NN) "计数素数" (&<= $p $n) "的个数.")))
   ((Ex "8.5")
    "对于任意自然数" $n ", 证明"
    (MB (&harr (IsPrime $n)
               (&c* (@ (&<= $2 $n))
                    (Pi (Ty $x $NN) (&-> (Dv $x $n) (&+ (@ (&= $x $1)) (@ (&= $x $n))))))) "."))
   ((Ex "8.6")
    "考虑两个类型" $A "和" $B ". 证明以下条件等价:"
    (Enum "i"
          (Li "存在函数"
              (MB (Lines (&-> $B (HasDecEq $A))
                         (&-> $A (HasDecEq $B)))))
          (Li "乘积" (&c* $A $B) "具有可判定相等."))
    "由此得出: 如果" $A "和" $B "都具有可判定相等, 那么" (&c* $A $B) "也具有可判定相等.")
   ((Ex "8.7")
    "考虑两个类型" $A "和" $B ", 并考虑余积" (&+ $A $B) "上由"
    (MB (Clauses (list (appl $Eq-copr (app $inl $x) (app $inl $x^)) (&= $x $x^))
                 (list (appl $Eq-copr (app $inl $x) (app $inr $y^)) $emptyT)
                 (list (appl $Eq-copr (app $inr $y) (app $inl $x^)) $emptyT)
                 (list (appl $Eq-copr (app $inr $y) (app $inr $y^)) (&= $y $y^))))
    "定义的观察相等" $Eq-copr "."
    (Enum "a"
          (Li "证明对于每个" (Ty (&cm $x $y) (&+ $A $B)) ", 有"
              (&harr (@ (&= $x $y)) (appl $Eq-copr $x $y)) ".")
          (Li "证明以下条件等价:"
              (Enum "i"
                    (Li $A "和" $B "都具有可判定相等.")
                    (Li "余积" (&+ $A $B) "具有可判定相等."))))
    "由此得出" $ZZ "具有可判定相等.")
   ((Ex "8.8")
    "考虑" $A "上的一个类型族" $B ", 并考虑以下三个条件:"
    (Enum "i"
          (Li "类型" $A "具有可判定相等.")
          (Li "对于每个" (Ty $x $A) ", 类型" (app $B $x) "具有可判定相等.")
          (Li "类型" (Sigma (Ty $x $A) (app $B $x)) "具有可判定相等."))
    "证明如果 (i) 成立, 那么 (ii) 和 (iii) 等价; 并证明如果" $B "有一个截面"
    (Ty $b (Pi (Ty $x $A) (app $B $x))) ", 那么 (ii) 和 (iii) 合起来蕴涵 (i).")
   ((Ex "8.9")
    "考虑" $Fin_k "上的一个类型族" $B ", 其中" (Ty $k $NN) "."
    (Enum "a"
          (Li "证明如果每个" (app $B $x) "都是可判定的, 那么"
              (Pi (Ty $x $Fin_k) (app $B $x)) "也是可判定的.")
          (Li "证明如果每个" (app $B $x) "都具有可判定相等, 那么"
              (Pi (Ty $x $Fin_k) (app $B $x)) "也具有可判定相等.")))
   ((Ex "8.10")
    "考虑" $NN "上的一个配备了上界" $m "的可判定类型族" $P "."
    (Enum "a"
          (Li "证明类型" (Sigma (Ty $n $NN) (app $P $n)) "是可判定的.")
          (Li "构造一个函数"
              (MB (&-> (pare (Sigma (Ty $n $NN) (app $P $n)))
                       (pare (Sigma (Ty $n $NN) (&c* (app $P $n) (UB $P $n))))) "."))
          (Li "用 (b) 中的函数给出最大公因数的第二种构造, 并验证它满足"
              (Ref "e-8.4.1") "的规范.")))
   ((Ex "8.11")
    (Enum "a"
          (Li "对于任意三个自然数" $x ", " $y "和" $z ", 证明类型"
              (MB (Sigma (Ty $k $NN) (Sigma (Ty $l $NN) (&= (appl $dist_N (&i* $k $x) (&i* $l $y)) $z))))
              "是可判定的.")
          (Li "(Bézout恒等式) 对于任意两个自然数" $x "和" $y ", 构造两个自然数" $k "和" $l
              ", 并配备一个identification"
              (MB (&= (appl $dist_N (&i* $k $x) (&i* $l $y)) (Gcd $x $y)) "."))))
   ((Ex "8.12")
    (Enum "a"
          (Li "证明每个自然数" (&>= $n $2) "都有一个素因数.")
          (Li "定义一个函数"
              (MB (Ty $prime-factors (&-> (pare (Sigma (Ty $n $NN) (&<= $2 $n)))
                                          (app $list:sf $NN))))
              "使得" (app $prime-factors $n) "是一个递增的素数列表, 并且" $n
              "是列表" (app $prime-factors $n) "中的素数的乘积.")
          (Li "证明任何乘积为" $n "的递增素数列表" $l "都等于列表"
              (app $prime-factors $n) ".")))
   ((Ex "8.13")
    "证明存在无穷多个素数" (&equiv $p (: $3 (Mo "mod") $4)) ".")
   ((Ex "8.14")
    "证明对于每个素数" $p ", 模" $p "整数环" $ZZ/p "是一个域, 即构造一个乘法逆"
    (MB (Ty (^ (@ (Mo "&ndash;" #:attr* '((lspace "0") (rspace "0")))) $-1)
            (Pi (Ty $x $ZZ/p) (&-> (@ (&!= $x $0)) $ZZ/p))))
    "{译注: 原文此处在" Π "-类型的绑定" (@ (Ty $x $ZZ/p)) "之后多了一个箭头, 应为笔误.} "
    "并配备identification"
    (MB (split16 (&= (&i* (Inv $x) $x) $1) (&= (&i* $x (Inv $x)) $1)) "."))
   ((Ex "8.15")
    "设" (Ty $F (&-> $NN $NN)) "是Fibonacci序列. 构造" (B "余Fibonacci序列")
    ", 即使得对于所有" (Ty (&cm $m $n) $NN) "都有"
    (MB (&harr (@ (&dvd (_ $G $m) $n)) (@ (&dvd $m (_ $F $n)))))
    "的函数" (Ty $G (&-> $NN $NN)) ". 提示: 对于" (&> $m $0) ", " (_ $G $m)
    "是使得" (&dvd $m (_ $F $x)) "的最小的" (&> $x $0) ".")
   ))
