#lang racket
(provide jcc_p14)
(require "jcc_defs.rkt")
(define (Num n) (Mn (~a n)))
(define $true (It "true"))
(define $false (It "false"))
(define $eval (Rm "eval"))
(define $eps (Mi "&epsi;"))
(define $dot (Mo "." #:attr* '((lspace "0") (rspace "0.2em"))))
(define (Lam x . b*) (: $lambda x $dot (apply : b*)))
(define $sm (Mo "&setminus;"))
(define-infix*
  (&sm $sm)
  (&juxt $i*))
(define $RR^+ (^ $RR $+))
(define (Star x) (^ x (Mo "*")))
(define (Plus x) (^ x $+))
(define $star (Mo "*"))
(define $dom (Rm "dom"))
(define $rng (Rm "rng"))
(define (Dom f) (app $dom f))
(define (Rng f) (app $rng f))
(define (Pow s) (app $P:script s))
(define (Tilde x) (^^ x (Mo "~" #:attr* '((stretchy "false")))))
(define (Bar x) (^^ x (Mo "&oline;" #:attr* '((stretchy "false")))))
(define (Vect x n) (_ (^^ x (Mo "&rarr;" #:attr* '((stretchy "false")))) n))
(define (seq* x n) (&cm (_ x $1) (_ x $2) $..h (_ x n)))
(define $down (Mo "&darr;" #:attr* '((form "postfix") (stretchy "false"))))
(define $up (Mo "&uarr;" #:attr* '((form "postfix") (stretchy "false"))))
(define (Conv x) (: x $down))
(define (Div^ x) (: x $up))
(define $=>* (Msup $=> $star))
(define $=>l (_ $=> $l))
(define $=>l* (_^ $=> $l $star))
(define-infix*
  (&=>* $=>*)
  (&=>l $=>l)
  (&=>l* $=>l*)
  (&!in* $!in)
  (&bnf $::=))
(define $NT (Star (@ (&union $N $T))))
(define $G4 (&= $G (tu0 $N $T $P $S)))
(define $5t (tu0 $Q $Sigma:normal $m $q_0 $F))
(define $pr (It "pr"))
(define $hd (It "hd"))
(define $tl (It "tl"))
(define $even (Rm "even"))
(define $odd (Rm "odd"))
(define $vend (_ $v (Rm "end")))
(define $f^-1 (inv $f))
(define $T/F (setE $T $F))
(define $twice (It "twice"))
(define $apply (It "apply"))
(define $op (It "op"))
(define $log (Rm "log"))
(define @disj0 @disj)
(define @conj0 @conj)
(define $n+1 (&+ $n $1))
(define $sum1n (&+ $1 $2 $..h $n))
(define $B⊥ (_ $B $bottom))
(define $C⊥ (_ $C $bottom))
(define $R⊥ (_ $RR $bottom))
(define $AB⊥ (&-> $A $B⊥))
(define $updates
  (bra0 (&cm (&\|-> $a_1 $b_1) (&\|-> $a_2 $b_2) $..h (&\|-> $a_n $b_n))))
;(f op g)(x), defined where both f(x) and g(x) are (and g(x) is not 0)
(define (pointwise & other #:nz? [nz? #f])
  (define fx (app $f $x))
  (define gx (app $g $x))
  (MB (&= (app (@ (& $f $g)) $x)
          (Choice0
           ((& fx gx)
            (if nz?
                (Txt "若" (Conv fx) "且" (Conv gx) "且" (&!= gx $0))
                (Txt "若" (Conv fx) "且" (Conv gx))))
           ($bottom other)))))
(define (Eqs . row*)
  (MB (apply Tab #:attr* '((columnspacing "0.4em") (displaystyle "true")) "right center left"
             (map (lambda (r)
                    (if (null? (cddr r))
                        (list (car r) $= (cadr r))
                        r))
                  row*))))
;finite automata: state circles of radius 12
(define (:state x y n #:accept? [accept? #f])
  (G (:circ x y #:r 12)
     (if accept? (:circ x y #:r 9.5) (G))
     (:math x y #:w 24 #:h 24 (Num n))))
(define (:edge x1 y1 x2 y2 lab lx ly)
  (define dx (- x2 x1))
  (define dy (- y2 y1))
  (define l (sqrt (+ (* dx dx) (* dy dy))))
  (define ux (/ dx l))
  (define uy (/ dy l))
  (G (:seg (+ x1 (* 12 ux)) (+ y1 (* 12 uy)) (- x2 (* 15 ux)) (- y2 (* 15 uy)) #:arrow? #t)
     (if lab (:math lx ly #:w 24 #:h 20 lab) (G))))
;a loop below the state
(define (:loop x y lab)
  (G (:path (format "M ~a ~a C ~a ~a ~a ~a ~a ~a"
                    (n2s (+ x 9)) (n2s (+ y 8))
                    (n2s (+ x 24)) (n2s (+ y 36))
                    (n2s (- x 8)) (n2s (+ y 40))
                    (n2s (- x 3)) (n2s (+ y 15)))
            #:arrow? #t)
     (:math (+ x 26) (+ y 22) #:w 20 #:h 20 lab)))
(define (:start x y)
  (G (:seg (- x 62) y (- x 15) y #:arrow? #t)
     (:math (- x 40) (- y 11) #:w 50 #:h 20 #:size 13 "start")))
;an ε edge over the top from state 1 to state 3
(define (:over x1 x2 y top)
  (G (:path (format "M ~a ~a V ~a Q ~a ~a ~a ~a H ~a Q ~a ~a ~a ~a V ~a"
                    x1 (- y 12) (+ top 10) x1 top (+ x1 10) top (- x2 10) x2 top x2 (+ top 10) (- y 15))
            #:arrow? #t)
     (:math (/ (+ x1 x2) 2) (- top 9) #:w 24 #:h 18 $eps)))
(define part-a
  (list
   (PartH "VI" "附录")
   (Ch "A" "数学术语与概念")
   (P "本附录介绍全书中使用的一些数学概念. 数学背景很少或没有数学背景的读者可以从头到尾阅读本附录并完成其中的练习. "
      "熟悉这些概念的读者则可以在需要时查阅. 借助索引应该很容易做到这一点.")
   (P (SecRef "A.1") "简短地介绍逻辑表达式的操作. " (SecRef "A.2") "介绍集合与集合上的运算, "
      (SecRef "A.3") "讨论函数. " (SecRef "A.4") "介绍图. " (SecRef "A.5")
      "描述文法, 正则表达式和有限自动机. " (SecRef "A.6") "介绍归纳定义与归纳证明. "
      (SecRef "A.7") "描述配对函数.")
   (P (SecRef "A.7") "包含若干练习; 总的来说, 我们鼓励读者尝试所有的练习. "
      (SecRef "A.7") "还给出了进一步阅读的参考文献.")
   (Sec "A.1" "布尔代数")
   (P "布尔代数是对逻辑表达式或" (Em "命题公式") "的操作. 在布尔代数中, 我们使用两个" (Em "真值") ", "
      $true "和" $false ". 我们用" (&cm $p $q $r $..h) "表示" (Em "布尔变量") ".")
   (P "一个" (Em "布尔表达式") "或" (Em "公式") "由真值, 变量和更小的布尔表达式用下表所示的"
      (Em "布尔运算符") "组合而成:")
   (CTable #:attr* '((cellpadding "6"))
    (Row (B "运算符") (B "读作") (B "元数") (B "优先级") (B "结合性"))
    (Row $neg "非" "一元" "5" "&mdash;")
    (Row $conj "且" "二元" "4" "左")
    (Row $disj "或" "二元" "3" "左")
    (Row $=> "蕴涵" "二元" "2" "左")
    (Row $<=> "当且仅当" "二元" "1" "左"))
   (P (Q "If and only if") " (当且仅当) 通常缩写为" (Q "iff") ". " (&conj $p $q) "称为" $p "与" $q "的"
      (Em "合取") ". 类似地, " (&disj $p $q) "称为" $p "与" $q "的" (Em "析取") ", " (&neg $p) "称为" $p "的"
      (Em "否定") ".")
   (P $neg "运算符的结合力最强, 所以" (&=> (&<=> (&disj $p $q (&conj (&neg $q) $true)) $r) (&neg $false))
      "是一个布尔表达式, 它等价于"
      (&<=> (@ (&disj (@ (&disj $p $q)) (@ (&conj (@ (&neg $q)) $true)))) (@ (&=> $r (@ (&neg $false)))))
      ". {译注: 原文在后一个表达式中写作" (&=> (@ (&neg $false)) $r) ", 应为笔误.} " (Em "文字") "是一个布尔变量或其否定, 因而" $p "和" (&neg $q)
      "是文字, 而" (&neg (&neg $p)) ", " (@ (&conj $p $q)) "和" $true "不是.")
   (P "值得注意的是, 利用以下等式:"
      (MB (Tab #:attr* '((columnspacing "1.2em")) "right left left"
               (list (&equiv (&neg (@conj0 $p $q)) (&disj (&neg $p) (&neg $q)))
                     (&equiv (&neg (@disj0 $p $q)) (&conj (&neg $p) (&neg $q)))
                     (Txt "(de Morgan律)"))
               (list (&equiv (&disj (@conj0 $p $q) $r) (&conj (@disj0 $p $r) (@disj0 $q $r)))
                     (&equiv (&conj (@disj0 $p $q) $r) (&disj (@conj0 $p $r) (@conj0 $q $r)))
                     (Txt "(分配律)"))
               (list (&equiv (&conj $p (@disj0 $q $r)) (&disj (@conj0 $p $q) (@conj0 $p $r)))
                     (&equiv (&disj $p (@conj0 $q $r)) (&conj (@disj0 $p $q) (@disj0 $p $r)))
                     (Txt "(分配律)"))
               (list (&equiv (&neg (@ (&=> $p $q))) (&conj $p (&neg $q)))
                     (&equiv (&neg (@ (&<=> $p $q))) (&conj (@disj0 (&neg $p) (&neg $q)) (@disj0 $p $q)))
                     "")
               (list (&equiv (&neg (&neg $p)) $p)
                     (&equiv $true (&disj $p (&neg $p)))
                     (&equiv $false (&conj $p (&neg $p)))))))
   (P "可以把" (Em "任何") "布尔公式转换为" (Em "合取范式") " (CNF), 也就是文字的有限析取的有限合取: "
      (&conj (@ (&disj (_ $A (Num 11)) $..c (_ $A (: $1 $n_1)))) $..c
             (@ (&disj (_ $A (: $m $1)) $..c (_ $A (: $m $n_m)))))
      ". CNF布尔公式的一个具体例子是"
      (&conj (@ (&disj $p (&neg $q))) (&neg $q) (@ (&disj (&neg $p) $p $q))) ".")
   (SSec "A.1.1" "布尔表达式的求值")
   (P "当我们想要确定一个布尔表达式的真值时, 必须指明表达式中的变量应该如何解释. 为此, 我们令" $theta "为一个"
      (Em "真值赋值") ", 它将布尔变量映射到真值. 如果出现在表达式" $E "中的所有布尔变量都在" $theta
      "的定义域中, 那么我们定义" $E (Em "在真值赋值") $theta (Em "下的值") "为应用函数"
      (&: $eval (&-> (Mtext "真值赋值") (Mtext "布尔表达式") (Mtext "真值"))) "的结果, 该函数由下式给出"
      (MB (&= (split2 $eval $theta $E)
              (Choice0
               ($true (Txt "若" $E "是" $true))
               ($false (Txt "若" $E "是" $false))
               ((app $theta $E) (Txt "若" $E "是变量"))
               ((split2 (Bar $p) $op (Bar $q))
                (Txt "若" $E "是" (split2 $p $op $q) "且" (&= (Bar $p) (split2 $eval $theta $p))
                     "且" (&= (Bar $q) (split2 $eval $theta $q))))
               ((&neg (Bar $p)) (Txt "若" $E "是" (&neg $p) "且" (&= (Bar $p) (split2 $eval $theta $p)))))))
      "其中" (split2 $p $op $q) "的真值由以下" (Em "真值表") "给出:"
      (MB (Tab #:attr* '((columnlines "solid") (rowlines "solid none none none")) "center"
               (list $p $q (&neg $p) (&conj $p $q) (&disj $p $q) (&=> $p $q) (&<=> $p $q))
               (list $true $true $false $true $true $true $true)
               (list $true $false $false $false $true $false $false)
               (list $false $false $true $false $false $true $true)
               (list $false $true $true $false $true $true $false))))
   (Sec "A.2" "集合")
   (SSec "A.2.1" "定义与例子")
   (P (Em "集合") "非形式化地定义为对象的汇集. 一个汇集要被称为集合, 只需满足唯一的要求: 对于任何对象" $x
      ", 要么" $x "确定地" (Em "在") "这个汇集中, 要么" $x "确定地" (Em "不") "在其中. 如果" $S "是一个集合, " $x "是" $S
      "中的对象, 我们就说" $x "是" $S "的一个" (Em "元素") " (或者" $x (Em "在") $S "中, 或者" $x (Em "属于") $S
      ", 或者" $x "是" $S "的一个" (Em "成员") ", 甚至说" $x (Em "包含于") $S "), 并记作" (∈ $x $S) ". 如果" $x "不在" $S
      "中, 我们记作" (&!in $x $S) ".")
   (P "集合的著名例子包括:"
      (Ol (Li $NN ": 所有非负整数 (因而包括零) 的集合, 也称为" (Em "自然数") ".")
          (Li $RR ": 所有实数的集合, 例如"
              (&cm (Num 2.1) (&/ $1 $3) (Num 400) (&- (Num 32)) $pi $e) ".")
          (Li $RR^+ ": 正实数的集合, 例如" (&cm (Num 2.1) (&/ $1 $3) (Num 400) $pi $e) ".")
          (Li "所有至多有五条边的图的汇集.")))
   (P "如果一个集合只包含有限多个不同的对象" (seq* $a $n) ", 那么这个集合写作" (setE (_ $a $1) (_ $a $2) $..h (_ $a $n))
      ". 例如, 包含前三个素数 (而不包含其他东西) 的集合写作" (setE $2 $3 $5) ".")
   (P "无限集合也可以类似地描述, 只要有明显的规则列出其元素. 例如, 非负奇数的集合可以写作"
      (setE $1 $3 $5 $7 $..h) ".")
   (P "两个集合" $T "和" $S (Em "相等") ", 记作" (&= $T $S) ", 当且仅当它们包含相同的元素, 即当且仅当" $T
      "中的每个元素也是" $S "中的元素, 反之亦然. 因此集合" (setE $2 $5 $2 $5 $3) "和" (setE $2 $3 $5)
      "相等. 如果" (&= $T $S) ", 我们也说" $T "和" $S "是同一个集合.")
   (P "集合" $T "是另一个集合" $S "的" (Em "子集") ", 记作" (&sube $T $S) ", 如果" $T "的每个元素也是" $S
      "的元素. 如果" $T "是" $S "的子集且反之亦然, 那么由相等的定义, " $T "和" $S "相等.")
   (P "由相等的定义, 只有一个完全没有成员的集合. 这个集合写作" $empty ", 称为" (Em "空集") ".")
   (P "如果" $S "是某个集合而" (app $P $x) "是涉及" $x "的某个条件, 我们用记号" (setI (∈ $x $S) (app $P $x))
      "表示" $S "中所有满足条件" (app $P $x) "的成员的集合. 例如, 集合"
      (MB (setI (∈ $x $NN) (Txt (&>= $x $2) "且" $x "的因子只有" $1 "和" $x)))
      "是所有素数的集合.")
   (SSec "A.2.2" "集合上的一些运算")
   (P "如果" $T "和" $S "是两个集合, 那么" (Em "并集") (&union $S $T) "是所有属于" $T "或属于" $S
      " (或同时属于两者) 的对象的集合. 例如, "
      (&= (&union (setE $1 $3) (setE $3 $5)) (setE $1 $3 $5)) ". " (Em "交集") (&cap $S $T)
      "是所有同时属于" $T "和" $S "的对象的集合. 例如, "
      (&= (&cap (setE $1 $3 $4) (setE $3 $4 $5)) (setE $3 $4)) ". 如果" $S "和" $T "没有公共成员, 即"
      (&= (&cap $S $T) $empty) ", 则称它们" (Em "不相交") ". 最后, " (Em "差集") (&sm $S $T)
      "是所有属于" $S "但不属于" $T "的对象的集合. 因此"
      (&= (&sm (setE $1 $2 $5) (setE $3 $5 $7)) (setE $1 $2)) ".")
   (P (Em "有序对") "是括号中两个 (不必不同的) 对象的序列" (tu0 $a $b) ". 其" (Em "第一分量") "是" $a ", "
      (Em "第二分量") "是" $b ". 如果" $S "和" $T "是集合, 则" (Em "笛卡尔积") (&c* $S $T)
      "是所有第一分量属于" $S "且第二分量属于" $T "的有序对的集合. "
      "{译注: 原文此处把" $S "和" $T "写反了, 应为笔误.}")
   (P "类似地, 我们谈论" (Em "三元组") (tu0 $a $b $c) ", " (Em "四元组") (tu0 $a $b $c $d)
      ", 以及一般的" $n (Em "元组") (tu0 (_ $a $1) (_ $a $2) $..h (_ $a $n)) ", 还有" $n "个集合" (seq* $S $n)
      "的笛卡尔积.")
   (P (Pow $S) "表示" $S "的所有子集的集合. 例如,"
      (MB (&= (Pow (setE $1 $2 $3))
              (setE $empty (setE $1) (setE $2) (setE $3) (setE $1 $2) (setE $1 $3) (setE $2 $3) (setE $1 $2 $3)))))
   (P "如果" $S "是有限集合, 我们令" (&abs $S) "表示" $S "中元素的个数.")
   (SSec "A.2.3" "一种缩写")
   (P "我们用" (Em "向量记号") (Vect $x $n) "表示序列" (seq* $x $n) " (当" (seq* $x $n)
      "是数, 图等等时也是如此). 注意" (Vect $x $n) "不包括括号, 所以" (@ (Vect $x $n)) "的意思是"
      (@ (seq* $x $n)) ". 此外, 如果" (Vect $x $n) "表示" (seq* $x $n) "而" (Vect $y $m) "表示" (seq* $y $m)
      ", 那么" (tu0 (Vect $x $n) (Vect $y $m)) "的意思是" (@ (&cm (seq* $x $n) (seq* $y $m))) ".")
   (Sec "A.3" "函数")
   (SSec "A.3.1" "全函数")
   (P "从集合" $A "到集合" $B "的一个" (Em "函数") "是一种对应, 它给" $A "中的每个" $a "都关联" $B "中恰好一个" $b
      ". 更精确地说, 从" $A "到" $B "的一个函数是" (&c* $A $B) "的一个满足以下条件的子集" $f ":"
      (Ol (Li "对于" $A "中的所有" $a ", " (Em "至少") "有一个" $B "中的" $b "使得" (tu0 $a $b) "在" $f "中 ("
              (Em "有定义性") ").")
          (Li "对于" $A "中的所有" $a ", " (Em "至多") "有一个" $B "中的" $b "使得" (tu0 $a $b) "在" $f "中 ("
              (Em "唯一性") ").")))
   (P "如果" $f "是从" $A "到" $B "的函数, " $a "是" $A "的元素, " $b "是" $B "中使得" (tu0 $a $b) "在" $f
      "中的唯一的" $b ", 我们就写" (&= (app $f $a) $b) ", 并称" $a "为" (Em "参数") ", " $b "为" (Em "结果")
      ". 注意由函数的定义, 每个参数恰好对应一个结果.")
   (P "从" $A "到" $B "的所有函数的集合写作" (&-> $A $B) ", 而" $f "是从" $A "到" $B "的函数这一事实写作"
      (func $f $A $B) ".")
   (P "一些例子:"
      (Ol (Li (Em "加倍") "函数" (func $f $NN $NN) "给" $NN "中每个" $n "关联数" (&+ $n $n) ". 这就是集合"
              (setE (tu0 $0 $0) (tu0 $1 $2) (tu0 $2 $4) (tu0 $3 $6) $..h) ". 例如, " (&= (app $f $2) $4) ".")
          (Li (Em "前驱") "函数" (func $g $NN $NN) "给每个" (&!= $n $0) "关联数" (&- $n $1) ", 并给" $0 "关联" $0
              ". 这就是集合" (setE (tu0 $0 $0) (tu0 $1 $0) (tu0 $2 $1) (tu0 $3 $2) $..h) ". 例如, "
              (&= (app $g $3) $2) ". {译注: 原文此处写作" (&= (app $f $3) $2) ", 应为笔误.}")
          (Li (Em "monus") "函数" (&: (Mi "&#x2238;") (&-> (&c* $NN $NN) $NN)) "给每个满足" (&>= $m $n)
              "的序对" (tu0 $m $n) "关联差" (&- $m $n) ", 并给所有其他序对关联" $0 ". 这就是集合"
              (setE (tu0 (tu0 $0 $0) $0) (tu0 (tu0 $0 $1) $0) (tu0 (tu0 $1 $0) $1)
                    (tu0 (tu0 $2 $0) $2) (tu0 (tu0 $1 $1) $0) (tu0 (tu0 $0 $2) $0) $..h)
              ". 例如, " (&= (appl $f $0 $2) $0) ".")))
   (P "函数的集合论定义可以想成一张表, 它在一列 (第一分量) 中列出参数, 在第二列中列出将函数应用于这些参数的结果. 例如, "
      (Em "加倍") "函数是:"
      (MB (Tab #:attr* '((frame "solid") (columnlines "solid") (rowlines "solid")) "center"
               (list $0 $0) (list $1 $2) (list $2 $4) (list $..v $..v)))
      "书写这些示例函数的更惯常的方式是符号式的, 例如:"
      (Ol (Li (&= (app $f $n) (&+ $n $n)) ".")
          (Li (&= (app $f $n) (Choice0 ((&- $n $1) (Txt "若" (&> $n $0))) ($0 (Txt "若" (&= $n $0))))))
          (Li (&= (appl $f $m $n) (Choice0 ((&- $m $n) (Txt "若" (&> $m $n))) ($0 (Txt "若" (&<= $m $n))))))))
   (P "我们也将使用这种简写记号. 然而, 重要的是记住, 函数只是某种集合.")
   (P "函数有时称为" (Em "全函数") ", 以明确它与下一小节引入的" (Em "部分函数") "的区别. 不加限定的术语"
      (Em "函数") "总是指" (Em "全") "函数.")
   (SSec "A.3.2" "无穷序列")
   (P "令" $S "为某个集合. " $S "中元素的一个" (Em "无穷序列") "是从" $NN "到" $S "的一个全函数. 例如, 由"
      (&= (app $i $x) $x) "定义的恒等函数" (func $i $NN $NN) "是一个序列, 由" (&= (app $i $x) (tu0 $x (&juxt $2 $x)))
      "定义的函数" (func $i $NN (&c* $NN $NN)) "也是一个序列. {译注: 原文此处写作"
      (&= (app $i $x) (tu0 $i (&juxt $2 $i))) ", 应为笔误.}")
   (P "人们常常不用函数定义来给出序列, 而是当" $i "如何定义是显然的时候, 简单地写出最初几个值"
      (&cm (app $i $0) (app $i $1) (app $i $2)) "等等. 例如, 上面的第一个序列就简单地写成"
      (Q (&cm $0 $1 $2 $..h)) ", 第二个则写成"
      (Q (&cm (tu0 $0 $0) (tu0 $1 $2) (tu0 $2 $4) (tu0 $3 $6) $..h)) ".")
   (SSec "A.3.3" "部分函数")
   (P "从" $A "到" $B "的一个" (Em "部分函数") "是一种对应, 它给" $A "中的每个" $a "关联" $B "中" (Em "至多") "一个" $b
      ", 即" (&c* $A $B) "的一个子集" $f ", 使得对于" $A "中每个" $a ", 至多有一个" $B "中的" $b "满足"
      (∈ (tu0 $a $b) $f) ".")
   (P "这与全函数相同, 只是没有有定义性条件; 对于" $A "中的某个参数, 部分函数可以在" $B
      "中没有结果. 然而, 当部分函数对某个参数有结果时, 它就只有一个结果.")
   (P "如果" $f "是从" $A "到" $B "的部分函数且" (∈ (tu0 $a $b) $f) ", 那么我们说" $f "在" $a "上" (Em "有定义")
      "或" (Em "收敛") ", 并写作" (Conv (app $f $a)) ". 如果" $a "是" $A "中一个" $f "在其上有定义的元素, 而" $b
      "是" $B "中使得" (tu0 $a $b) "在" $f "中的唯一元素, 我们仍写" (&= (app $f $a) $b) ", 并分别称" $a "和" $b
      "为参数和结果.")
   (P "另一方面, 如果对于" $A "中的某个" $a ", " $B "中没有" $b "使得" (tu0 $a $b) "属于" $f ", 我们就说" $f "在"
      $a "上" (Em "无定义") "或" (Em "发散") ", 并写作" (Div^ (app $f $a)) ", 或者写作" (&= (app $f $a) $bottom)
      ". 在这两种记号中, 不应把" (app $f $a) "或" $bottom "想成存在于" $B "或其他某个集合中的对象; "
      "这些记号只是陈述" (Em "不存在") (∈ $b $B) "使得" (∈ (tu0 $a $b) $f) ". 如果" (Div^ (app $f $a)) "且"
      (Div^ (app $g $a)) ", 我们甚至会写" (&= (app $f $a) (app $g $a)) ". 同样, 这只是意味着" $f "和" $g
      "在它们所应用到的值上都无定义.")
   (P "从" $A "到" $B "的所有部分函数的集合写作" $AB⊥ ", 而" $f "是从" $A "到" $B "的部分函数这一事实写作"
      (func $f $A $B⊥) ".")
   (P "作为部分函数的例子, 考虑" (func $f (&c* $NN $NN) $NNb) ", 它将任何序对" (tu0 $m $n) "映射到把"
      (~ $m $n) "向上舍入到最近整数的结果. 例如" (&= (appl $f $3 $2) $2) ". 这个函数在" (tu0 $m $n)
      "上有定义当且仅当" (&!= $n $0) ", 例如" (&= (appl $f $2 $0) $bottom) ".")
   (P "细心的读者会注意到上面这个例子中有一个小错误. 回忆一下, " (&c* $NN $NN) "是所有" (∈ $m $n $NN)
      "的序对" (tu0 $m $n) "的集合. 因此" $f "给每个满足" (&!= $n $0) "的" (tu0 $m $n) "关联" $NN "中的一个数" $k
      ". 再回忆一下, 如果" (∈ $a $A) ", " (func $g $A $B⊥) "且" (∈ (tu0 $a $b) $g) ", 我们写" (&= $b (app $g $a))
      ", 也就是说, 我们在" $a "两侧加上括号. 因此上面我们本应写" (&= (app $f (tu0 $3 $2)) $2) ", 而不是"
      (&= (appl $f $3 $2) $2) ". 然而习惯上会省去一对括号, 我们也将这样做.")
   (P "对于部分函数" (func $f $A $B⊥) ", " $f "的" (Em "定义域") "是集合"
      (MB (&= (Dom $f) (setI (∈ $a $A) (Conv (app $f $a)))) ".")
      "当" $f "是全函数时, " (&= (Dom $f) $A) ".")
   (P "从" $A "到" $B "的全函数或部分函数的" (Em "陪域") "是集合" $B ".")
   (P "从" $A "到" $B "的全函数或部分函数的" (Em "值域") "是集合"
      (MB (&= (Rng $f) (setI (∈ $b $B) (Txt "存在" (∈ $a $A) "使得" (&= (app $f $a) $b)))) "."))
   (SSec "A.3.4" "全函数与部分函数")
   (P "任何全函数也都是部分函数. 对于部分函数" (func $f $A $B⊥) ", 可能碰巧对于所有" (∈ $a $A) ", " (app $f $a)
      "都有定义, 即" (&= (Dom $f) $A) ". 在这种情况下, " $f "也是全函数.")
   (P "从部分函数" (func $f $A $B⊥) "得到全函数" $f^ "有两种标准方法:"
      (Ol (Li "移除" $A "中所有" $f "在其上无定义的元素: 对于所有" (∈ $a (Dom $f)) ", 以"
              (&= (app $f^ $a) (app $f $a)) "定义" (func $f^ (Dom $f) $B) ".")
          (Li "向" $B "添加一个新元素" $star ", 并在" $f "无定义时令其为结果: 按如下方式定义"
              (func $f^ $A (@ (&union $B (setE $star)))) ": 对于所有" (∈ $a (Dom $f)) ", "
              (&= (app $f^ $a) (app $f $a)) "; 对于" (∈ $a (&sm $A (Dom $f))) ", " (&= (app $f^ $a) $star) ".")))
   (SSec "A.3.5" "函数与部分值的相等")
   (P "回忆一下, 函数只是某种集合, 而两个集合相等当且仅当它们包含相同的元素. 这意味着两个全函数"
      (func (&cm $f $g) $A $B) "相等当且仅当它们是相同的序对集合. 因此相等的全函数" $f "和" $g "对于所有"
      (∈ $a $A) "满足" (&= (app $f $a) (app $g $a)) ".")
   (P "类似地, 两个部分函数" (func (&cm $f $g) $A $B⊥) "相等当且仅当" (&= (Dom $f) (Dom $g)) "且对于所有"
      (∈ $a (Dom $f)) "有" (&= (app $f $a) (app $g $a)) ", 即当且仅当对于所有" (∈ $a $A) ":"
      (Ol (Li (Div^ (app $f $a)) "且" (Div^ (app $g $a)) "; 或者")
          (Li (Conv (app $f $a)) "且" (Conv (app $g $a)) "且" (&= (app $f $a) (app $g $a)) ".")))
   (P "如果" (∈ $b $b^ $B⊥) ", 我们写" (&simeq $b $b^) "来表示两者都在" $B
      "中且相等, 或者两者都无定义. 因此部分函数" (func (&cm $f $g) $A $B⊥) "相等当且仅当对于所有" (∈ $a $A)
      "有" (&simeq (app $f $a) (app $g $a)) ".")
   (SSec "A.3.6" "部分函数上的一些运算")
   (P "两个部分函数" (func $f $A $B⊥) "和" (func $g $B $C⊥) "的" (Em "复合") "是由下式定义的部分函数"
      (func (@compose $g $f) $A $C⊥)
      (MB (&= (app (@compose $g $f) $a)
              (Choice0 ((app $g (app $f $a)) (Txt "若" (∈ $a (Dom $f)) "且" (∈ (app $f $a) (Dom $g))))
                       ($bottom (Txt "否则")))))
      "{译注: 原文把" (&compose $g $f) "的类型写作" $AB⊥ ", 应为笔误.}")
   (P "两个部分函数" (func (&cm $f $g) $A $B⊥) "的" (Em "函数更新") "是由下式定义的部分函数"
      (func (: $f (bra0 $g)) $A $B⊥)
      (MB (&= (app (: $f (bra0 $g)) $a)
              (Choice0 ((app $g $a) (Txt "若" (∈ $a (Dom $g))))
                       ((app $f $a) (Txt "否则")))))
      "注意, 如果" $g "和" $f "都在" (∈ $a $A) "上无定义, 那么" (: $f (bra0 $g)) "也是如此.")
   (P "具有有限定义域" (&= (Dom $f) (setE (_ $a $1) (_ $a $2) $..h (_ $a $n))) "的函数" (func $f $A $B⊥) "也写作"
      $updates ", 其中"
      (&cm (&= (app $f (_ $a $1)) (_ $b $1)) (&= (app $f (_ $a $2)) (_ $b $2)) $..h (&= (app $f (_ $a $n)) (_ $b $n)))
      ". (这只是" $f "的记号" (setE (tu0 $a_1 $b_1) (tu0 $a_2 $b_2) $..h (tu0 $a_n $b_n)) "的一个小变体.) "
      "所以 (省略一对方括号)"
      (MB (: $f $updates))
      "是函数" (func $h $A $B⊥) ", 满足"
      (&cm (&= (app $h $a_1) $b_1) (&= (app $h $a_2) $b_2) $..h (&= (app $h $a_n) $b_n)) ", 并且对于"
      (∈ $a (&sm $A (setE $a_1 $a_2 $..h $a_n))) "有" (&= (app $h $a) (app $f $a)) ".")
   (P "对于某个集合" $X ", 令" (func (&cm $f $g) $X $R⊥) ". 那么"
      (Ol (Li (Em "和") (func (&+ $f $g) $X $R⊥) "定义为:" (pointwise &+ (Txt "否则")))
          (Li (Em "积") (func (&d* $f $g) $X $R⊥) "定义为:" (pointwise &d* (Txt "否则")))
          (Li (Em "差") (func (&- $f $g) $X $R⊥) "定义为:" (pointwise &- (Txt "否则")))
          (Li (Em "商") (func (&/ $f $g) $X $R⊥) "定义为:" (pointwise &/ (Txt "否则") #:nz? #t))
          (Li "当用常数" (∈ $a $RR) "代替" $f "时使用类似的记号. 例如, " (func (&d* $a $f) $X $R⊥) "由"
              (&= (app (@d* $a $f) $x) (&d* $a (app $f $x))) "定义. {译注: 原文此处写作" (∈ $a $X)
              ", 应为笔误.}")))
   (P "在" (&cm $f $g) "是全函数的特殊情形 (见" (SecRef "A.3.4")
      ") 下, 运算1-3和5给出的结果是全函数. 在4中, 即使" (&cm $f $g) "都是全函数, 结果也可能是部分函数.")
   (SSec "A.3.7" "高阶函数")
   (P (Em "高阶函数") "是以函数作为其返回值的函数.")
   (P "一个例子是" (func $twice (@-> $NN $NN) (@-> $NN $NN)) ", 根据定义, 对于任何" (func $f $NN $NN) ", 我们有"
      (&= (app $twice $f) $g) ", 其中对于所有" (∈ $n $NN) "有" (&= (app $g $n) (app $f (app $f $n))) ".")
   (P "另一个例子是" (func $apply (&c* (@-> $NN $NN) $NN) $NN) ", 其中对于任何" (func $f $NN $NN) "和" (∈ $n $NN)
      ", 我们有" (&= (appl $apply $f $n) (app $f $n)) ".")
   (SSec "A.3.8" "Lambda记号")
   (P (Em "Lambda记号") "是一种定义函数而不给它命名的手段. 例如, 我们之前把后继函数描述为"
      (MB (&cm (func $f $NN $NN) (&= (app $f $n) $n+1)))
      "使用lambda记号, 这个函数可以写成:"
      (MB (func (Lam $n $n+1) $NN $NN))
      "记号" (Lam $n $n+1) "应该读作: 将任何" $n "映射到" $n+1 "的函数.")
   (P "在通常的记号中, 我们写例如" (&= (app $f $3) (&+ $3 $1)) ". 当我们在这个等式的右边写" (&+ $3 $1)
      "时, 所做的是取" $f "的定义" (&= (app $f $n) $n+1) ", 并在定义的右边用" $3 "替换" $n
      ". 在lambda记号中, 我们做类似的事情, 写作"
      (MB (&= (split2 (@ (Lam $n $n+1)) $3) (&+ $3 $1) $4) ".")
      "注意这个表达式中不寻常的括号用法.")
   (P "多变量函数, 例如加法, 我们写作:"
      (MBL "(&lowast;)" (func (Lam (tu0 $m $n) (&+ $m $n)) (&c* $NN $NN) $NN))
      "例如" (&= (app (@ (Lam (tu0 $m $n) (&+ $m $n))) (&cm $3 $4)) (&+ $3 $4) $7) ".")
   (P "另一个略有不同的函数是同一函数的高阶版本:"
      (MBL "(&lowast;&lowast;)" (func (Lam $m (Lam $n (&+ $m $n))) $NN (@-> $NN $NN)))
      "第一个函数期待一个序对" (tu0 $m $n) ", 然后给出" (&+ $m $n) "作为结果, 而第二个函数期待一个数, "
      "然后给出一个" (Em "函数") "作为结果. 例如,"
      (MB (&= (split2 (@ (Lam $m (Lam $n (&+ $m $n)))) $3) (Lam $n (&+ $3 $n))) ".")
      "这个函数, 即" (Q "加3") ", 自身又可以应用于某个参数, 例如"
      (MB (&= (split2 (@ (Lam $m (&+ $3 $m))) $4) (&+ $3 $4) $7) ".")
      "因此"
      (MB (&= (split2 (@ (split2 (@ (Lam $m (Lam $n (&+ $m $n)))) $3)) $4)
              (split2 (@ (Lam $n (&+ $3 $n))) $4) (&+ $3 $4) $7) "."))
   (P "显然, 对于任何两个数" (∈ $k $l $NN) "有"
      (MB (&= (app (@ (Lam (tu0 $m $n) (&+ $m $n))) (&cm $k $l))
              (split2 (@ (split2 (@ (Lam $m (Lam $n (&+ $m $n)))) $k)) $l)) ".")
      "这提示我们, 可以用只有一个变量的函数来表示多变量函数. 事实上这普遍成立, 是由几个人独立发现的. "
      "从 (&lowast;) 中那样的函数到 (&lowast;&lowast;) 中那样的函数的变换称为" (Em "curry化")
      ", 得名于H. B. Curry, 这一想法的发现者之一.")
   (P "从现在开始, 多重函数应用向左结合, 所以" (split2 $e_1 $e_2 $e_3) "的意思是"
      (split2 (@ (split2 $e_1 $e_2)) $e_3) ".")
   (SSec "A.3.9" "单射, 满射, 双射, 单调的全函数")
   (P (Em "单射") "函数是函数" (func $f $A $B) ", 使得对于所有" (∈ $a $a^ $A) ", 如果" (&!= $a $a^) ", 那么"
      (&!= (app $f $a) (app $f $a^)) ". 单射函数也称为" (Em "一对一的") ".")
   (P (Em "满射") "函数是函数" (func $f $A $B) ", 使得对于所有" (∈ $b $B) ", 存在" (∈ $a $A) "满足"
      (&= (app $f $a) $b) ", 即当且仅当" (&= (Rng $f) $B) ". 注意, 这并不能从" $f "是从" $A "到" $B
      "的函数这一事实得出. 满射函数也称为" (Em "映上的") ".")
   (P (Em "双射") "函数是既为单射又为满射的函数.")
   (P "例子:"
      (Ol (Li (&cm (func $f $NN $NN) (&= (app $f $n) $n+1)) "是单射, 但不是满射.")
          (Li (&cm (func $g (&c* $NN $NN) $NN) (&= (appl $g $m $n) (&+ $m $n))) "是满射, 但不是单射.")
          (Li (func $h $NN (Mi "O")) ", 其中" (Mi "O") "是非负奇数的集合, 由" (&= (app $h $n) (&+ (&d* $2 $n) $1))
              "定义, 是双射.")))
   (P "函数" (func $f $NN $NN) "是" (Em "单调的") ", 如果" (&<= $n $m) "蕴涵" (&<= (app $f $n) (app $f $m))
      "; 是" (Em "严格单调的") ", 如果" (&< $n $m) "蕴涵" (&< (app $f $n) (app $f $m)) ". 如果函数"
      (func $f $NN $NN) "是严格单调的, 那么它也是单射, 但反过来不一定.")
   (SSec "A.3.10" "一些有用的函数")
   (P "我们回顾一些后面会用到的函数.")
   (P "以" $2 "为底的" (Em "对数函数") (func $log $NN $NN) "定义为:"
      (MB (&= (app $log $n)
              (Choice0 ($0 (Txt "若" (&= $n $0)))
                       ($m (Txt "否则, 其中" (∈ $m $NN) "是满足" (&<= (^ $2 $m) $n) "的最大的数")))))
      "例如, " (&= (app $log (Num 65536)) (Num 16)) ", 因为" (&= (^ $2 (Num 16)) (Num 65536)) ". 假定"
      (&= (app $log $0) $0) "是方便的. 因此" $log "是从" $NN "到" $NN "的全函数.")
   (P "对于自然数的非空集合" $N ", " (app $max $N) "表示" $N "中最大的数, 如果它存在的话, 否则为" $inf
      ". 因此" $max "是从" $NN "的非空子集的集合到" (&union $NN (setE $inf)) "的全函数, 即"
      (func $max (&sm (Pow $NN) (setE $empty)) (&union $NN (setE $inf))) ".")
   (P "对于自然数的非空集合" $N ", " (app (Mi "min") $N) "表示" $N "中最小的数. 这样的数在" $NN "的每个非空子集中都存在.")
   (SSec "A.3.11" "比较函数的增长")
   (P "以下所有函数都是从" $NN "到" $RR^+ "的. 给定全函数" $f "."
      (Ol (Li (app $O $f) " (读作" (Em "大O") ") 是所有满足以下条件的函数" $g "的集合: 对于某个" (∈ $r $RR^+)
              ", 以及除有限多个以外的所有" $n ","
              (MB (&< (app $g $n) (&d* $r (app $f $n)))))
          (Li (app $Omega:normal $f) "是所有满足以下条件的函数" $g "的集合: 对于某个" (∈ $r $RR^+) ", 以及无限多个" $n "," (MB (&> (app $g $n) (&d* $r (app $f $n)))))
          (Li (app $Theta:normal $f) "是所有满足以下条件的函数" $g "的集合: 对于某些" (∈ $r_1 $r_2 $RR^+)
              ", 以及除有限多个以外的所有" $n ","
              (MB (&<= (&d* $r_1 (app $f $n)) (app $g $n) (&d* $r_2 (app $f $n)))))
          (Li (app $o $f) " (读作" (Em "小o") ") 是所有满足以下条件的函数" $g "的集合:"
              (MB (&= (: (__ $lim (&-> $n $inf)) (~ (app $g $n) (app $f $n))) $0)))))
   (P "如果" (∈ $g (app $O $f)) ", 那么对于某个" $r ", 除有限多个参数以外, " $g "的图像都在"
      (&= (&d* $r $f) (Lam $x (&d* $r (app $f $x)))) "的图像之下. 如果" (∈ $g (app $o $f)) ", 那么对于所有"
      (&> $r $0) ", 除有限多个参数以外, " $g "的图像都在" (&= (&d* $r $f) (Lam $x (&d* $r (app $f $x)))) "的图像之下.")
   (P "如果" (∈ $g (app $Theta:normal $f)) ", 那么对于某些" (&cm $r_1 $r_2) ", 除有限多个参数以外, " $g
      "的图像都停留在" (&d* $r_1 $f) "和" (&d* $r_2 $f) "的图像之间. {译注: 原文此处写作" $f "的图像, 应为笔误.}")
   (P "以下性质是有用的. 它们的证明留作练习."
      (Ol (Li (∈ $g (app $Theta:normal $f)) "当且仅当" (∈ $g (app $O $f)) "且" (∈ $f (app $O $g)))
          (Li (∈ $g (app $Theta:normal $f)) "当且仅当" (∈ $f (app $Theta:normal $g)))))
   (P $O "记号的一些例子, 其证明也留作练习:"
      (Ol (Li "对于任何" (∈ $k $RR^+) ", " (∈ (Lam $n $k) (app $O (Lam $n $n))) ", 但是"
              (&!in (Lam $n $n) (app $O (Lam $n $k))) ".")
          (Li (∈ (Lam $n (ap $log $n)) (app $O (Lam $n $n))) ", 但是" (&!in (Lam $n $n) (app $O (Lam $n (ap $log $n)))) ".")
          (Li "对于所有" (∈ $a $b $RR^+) ", " (∈ (Lam $n (^ $n $a)) (app $O (Lam $n (^ $b $n)))) ", 但是"
              (&!in (Lam $n (^ $b $n)) (app $O (Lam $n (^ $n $a))))
              ". {译注: 这里实际上需要" (&> $b $1) ".}")))
   (P "一种常见但草率的记号是写" (&= $f (app $O $g)) "而非" (∈ $f (app $O $g)) ". 只要记住" $=
      "既不对称也不传递, 这样的记号就是无害的. 因此, 如果" (&= $f (app $O $g)) "且" (&= $h (app $O $g))
      ", 那么既不应得出" (&= (app $O $g) $f) ", 这是无意义的, 也不应得出" (&= $f $h) ", 这可能完全是错的.")))
(define (CF1 s) (^ (Rm s) (: $!= $empty)))
(define (Str . x*) (apply : x*))
(define (Alt . x*) (apply : (add-between x* $lv)))
(define-values (:b_1 :b_2 :b_m :b_i :c_1 :c_n :c_i)
  (values (_ :b $1) (_ :b $2) (_ :b $m) (_ :b $i) (_ :c $1) (_ :c $n) (_ :c $i)))
(define $lpr (Tt "("))
(define $rpr (Tt ")"))
(define $sumf (~ (&juxt $n (@ $n+1)) $2))
(define part-b
  (list
   (Sec "A.4" "图")
   (P (Em "图") "由若干" (Em "结点") "和这些结点之间的若干" (Em "边") "构成. 例如, 下面的图有三个结点和三条边. "
      "边带有指向一个方向的箭头, 所以这是一个" (Em "有向") "图.")
   (diagram 160 120
            (:state 80 20 1) (:state 25 95 2) (:state 135 95 3)
            (:edge 80 20 25 95 #f 0 0) (:edge 25 95 135 95 #f 0 0) (:edge 135 95 80 20 #f 0 0))
   (P "更精确地说, 我们定义" (Em "有向图") "为序对" (tu0 $V $E) ", 其中" $V "称为" (Em "结点") "或" (Em "顶点")
      "的集合, " (&sube $E (&c* $V $V)) "称为" (Em "边") "的集合. 上面的图是"
      (tu0 (setE $1 $2 $3) (setE (tu0 $1 $2) (tu0 $2 $3) (tu0 $3 $1))) ". 边" (∈ (tu0 $x $y) $E) "也可以写成"
      (&-> $x $y) ".")
   (P (tu0 $V $E) "中的一条 (从" $x_1 "到" $x_n "的) " (Em "路径") "是一个有限序列" (&cm $x_1 $..h $x_n)
      ", 其中" (&>= $n $1) ", 并且对于每个满足" (&< (&<= $1 $i) $n) "的" $i ", " (&-> $x_i (_ $x (&+ $i $1)))
      "是" $E "中的边. 路径的" (Em "长度") "是" $n ". " (Em "空路径") "是唯一的长度为" $0 "的路径. 如果" (&> $n $0) "且"
      (&= $x_1 $x_n) ", 则该路径是" (Em "环") ". 如果图中有环, 则图是" (Em "有环的") ", 否则是" (Em "无环的")
      ". " (Em "DAG") "是有向无环图.")
   (P "我们写"
      (Ul (Li (&-> $x_1 $..h $x_n) "表示路径" (seq* $x $n))
          (Li (&->* $x $y) "表示有从" $x "到" $y "的路径")
          (Li (: $x (^ $-> $n) $y) "表示有从" $x "到" $y "的长度为" $n "的路径")
          (Li (: $x (^ $-> (: $<= $n)) $y) "表示有从" $x "到" $y "的长度小于等于" $n "的路径.")))
   (P (Em "带有源结点和目标结点的有向图") "是四元组" (&= $G (tu0 $V $E $v_0 $vend)) ", 其中" (∈ $v_0 $vend $V) "且"
      (tu0 $V $E) "是有向图.")
   (P (Em "无向图") "是有向图" (tu0 $V $E) ", 其中" $E "是对称的: 每当边" (∈ (tu0 $x $y) $E)
      ", 我们也有" (∈ (tu0 $y $x) $E) ".")
   (Sec "A.5" "文法与有限自动机")
   (SSec "A.5.1" "字母表与字符串")
   (P "有限非空集合有时称为" (Em "字母表") ", 此时集合的成员称为" (Em "符号") ". 如果"
      (&= $Sigma:normal (setE (_ :a $1) $..h (_ :a $k))) "是一个字母表, 那么" $Sigma:normal "上的" (Em "字符串") "是一个序列"
      (Str :b_1 :b_2 $..h :b_m) ", 其中" (&>= $m $0) "且每个" (∈ :b_i $Sigma:normal) ". 例如, 如果"
      (&= $Sigma:normal (setE :0 :1)) ", 那么" (Tt "11") ", " (Tt "101") "和" (Tt "100011") "都是" $Sigma:normal
      "上的字符串. " (Em "空字符串") $eps "是" (&= $m $0) "的唯一字符串.")
   (P "如果" (&= $x (Str :b_1 $..h :b_m)) "且" (&= $y (Str :c_1 $..h :c_n)) ", 那么" $x "和" $y "相等, 记作"
      (&= $x $y) ", 如果" (&= $m $n) "且对于所有" (∈ $i (setE $1 $..h $n)) "有" (&= :b_i :c_i) ". 如果"
      (&= $x (Str :b_1 $..h :b_m)) "且" (&= $y (Str :c_1 $..h :c_n)) ", 它们的" (Em "连接") "是字符串"
      (&= (Str $x $y) (Str :b_1 $..h :b_m :c_1 $..h :c_n)) ". 如果" (&= $z (Str $x $y)) ", 我们就说" $x "是" $z "的"
      (Em "前缀") ", " $y "是" $z "的" (Em "后缀") ". 如果" (&= $z (Str $x $w $y)) ", 我们就说" $w "是" $z "的"
      (Em "子串") ".")
   (P "如果" (&cm $A $B) "是" $Sigma:normal "上字符串的两个集合, 那么我们定义"
      (Eqs (list (Str $A $B) (setI (Str $x $y) (&cm (∈ $x $A) (∈ $y $B))))
           (list (Star $A) (setI (Str $x_1 $x_2 $..h $x_n) (&cm (&>= $n $0) (∈ $x_1 $..h $x_n $A))))
           (list (Plus $A) (setI (Str $x_1 $x_2 $..h $x_n) (&cm (&>= $n $1) (∈ $x_1 $..h $x_n $A)))))
      "(所以" (&= (Star $A) (&union (Plus $A) (setE $eps))) ").")
   (P "字符串" (&= $x (Str :b_1 :b_2 $..h :b_m)) "的" (Em "反转") "是字符串"
      (&= (Tilde $x) (Str :b_m $..h :b_2 :b_1)) ", 即" (Q (: $x) "倒过来写") ".")
   (SSec "A.5.2" "文法")
   (P "文法包括一个重写系统" $P " (如" (SecRef "10.2.1") "所定义), 用作生成一个字母表上的字符串的工具. 我们常写"
      (&bnf $delta $gamma) "来代替" (∈ (tu0 $delta $gamma) $P) ". 例如"
      (MB (Tab "right center left"
               (list $A $::= (Str :a $A :a))
               (list $A $::= (Str :b $A :b))
               (list $A $::= :c)
               (list $A $::= (Tt "aca"))))
      "连同" (&= $Sigma:normal (setE :a :b :c)) "就是一个文法. 为简洁起见, 我们常把左边相同的产生式归并在一起, 用符号"
      (Q $lv) " (读作" (Q "或") ") 分隔. 因此上面的四条产生式可以表示为一条:"
      (MB (&bnf $A (Alt (Str :a $A :a) (Str :b $A :b) :c (Tt "aca")))))
   (P "文法的用法是, 从开始符号" $S "出发, 然后把非终结符" $A " (特别是" $S ") 替换为其产生式的右边, 所以前面的文法从" $A
      "开始, 可以生成如下的" (setE :a :b :c) "上的字符串 {译注: 原文此处写作" (setE :a :b) ", 应为笔误.}:"
      (CodeB "aacaa
aaabcbaaa
bbaacaabb
baacaab")
      "(所有这些字符串的底层结构是什么?)")
   (P "更形式化地说, " (Em "文法") "是四元组" $G4 ", 其中"
      (Ol (Li $N "是字母表, 其成员称为" (Em "非终结符") ".")
          (Li $T "是与" $N "不相交的字母表, 其成员称为" (Em "终结符") ".")
          (Li $P "是" (&union $N $T) "上的字符串重写系统, 使得" (∈ (tu0 $delta $gamma) $P) "蕴涵"
              (&!in $delta (Star $T)) ".")
          (Li $S "是" $N "的一个成员, 称为" (Em "开始符号") ".")))
   (P "在前面的例子中"
      (Ol (Li (&= $N (setE $A)) ".")
          (Li (&= $T (setE :a :b :c)) ".")
          (Li (&= $P (setE (tu0 $A (Str :a $A :a)) (tu0 $A (Str :b $A :b)) (tu0 $A :c) (tu0 $A (Tt "aca")))) ".")
          (Li (&= $S $A) ".")))
   (P "文法定义的第3部分中对" $delta "的要求表明, 没有产生式可以允许终结符的序列被进一步重写, 因此得名"
      (Q "终结符") ".")
   (P "我们现在给出一步和多步重写的精确定义. 它们称为" (Em "一步推导关系") $=> "和" (Em "多步推导关系") $=>*
      ", 定义如下, 其中" (∈ $alpha $beta $rho $sigma $NT) ":"
      (Ol (Li (&=> (Str $alpha $delta $beta) (Str $alpha $gamma $beta)) "当且仅当" (∈ (&bnf $delta $gamma) $P) ".")
          (Li "如果" (&=> $rho $sigma) ", 那么" (&=>* $rho $sigma) ".")
          (Li (&=>* $rho $rho) ".")
          (Li "如果" (&=>* $rho $alpha) "且" (&=>* $alpha $sigma) ", 那么" (&=>* $rho $sigma) ".")))
   (P (Em "由文法") $G4 (Em "生成的集合") "是:"
      (MB (&= (app $L $G) (setI (∈ $x (Star $T)) (&=>* $S $x))) ".")
      "由我们的示例文法生成的集合是所有形如" (Str $x :c (Tilde $x)) "的字符串的集合, 其中" $x "是" :a "和" :b
      "构成的字符串, " (Tilde $x) "是" $x "的反转字符串.")
   (SSec "A.5.3" "文法的类别")
   (P "某些类别的文法特别有趣, 并且因编程语言方面的应用而得到了深入研究.")
   (P (Em "正则文法") $G4 "是这样的文法, 其中每条产生式都形如" (&bnf $A $x) "或" (&bnf $A (Str $x $B)) ", 其中"
      (&cm (∈ $A $B $N) (∈ $x (Star $T))) ". 我们上面的示例文法不是正则的.")
   (P (Em "上下文无关文法") $G4 "是这样的文法, 其中对于每条产生式" (∈ (&bnf $delta $gamma) $P) ", " $delta
      "都是单个非终结符. 我们上面的示例文法是上下文无关的.")
   (P "显然每个正则文法都是上下文无关的, 但反过来不一定.")
   (P (Em "上下文有关文法") $G4 "是这样的文法, 其中对于每条产生式" (∈ (&bnf $alpha $beta) $P) ", 要么" $beta
      "的长度大于等于" $alpha "的长度, 要么" (&bnf $alpha $beta) "是" (&bnf $S $eps) ", 且" $S "不出现在" $P
      "中任何产生式的右边.")
   (P "令" $G4 "为上下文无关文法. 有一种特定形式的一步和多步重写, 其中总是重写最左边的非终结符. 它们称为"
      (Em "最左一步推导关系") $=>l "和" (Em "最左多步推导关系") $=>l* ", 定义如下, 其中"
      (∈ $rho $sigma $NT) ":"
      (Ol (Li (&=>l (Str $alpha $delta $beta) (Str $alpha $gamma $beta)) "当且仅当" (∈ (&bnf $delta $gamma) $P) "且"
              (&cm (∈ $alpha (Star $T)) (∈ $beta $NT)) ".")
          (Li "如果" (&=>l $rho $sigma) ", 那么" (&=>l* $rho $sigma) ".")
          (Li (&=>l* $rho $rho) ".")
          (Li "如果" (&=>l* $rho $alpha) "且" (&=>l* $alpha $sigma) ", 那么" (&=>l* $rho $sigma) ".")))
   (P "有时, 可以用两个不同的最左推导序列从一个上下文无关文法生成同一个终结符串. 例如, 在我们的示例文法中, 由最后一条产生式有"
      (MB (&=>l $A (Tt "aca")))
      "但是也有"
      (MB (&=>l $A (Str :a $A :a) (Tt "aca")) ".")
      "在这种情况下, 文法称为是" (Em "歧义的") ".")
   (SSec "A.5.4" "文法的可判定性问题")
   (P "我们提及一些关于文法和字符串的判定问题:"
      (Ol (Li "文法" $G4 "的" (Em "成员资格问题") "是: 给定字符串" (∈ $x (Star $T)) ", 判定是否" (∈ $x (app $L $G)) ".")
          (Li $G "的" (Em "非空性问题") "是判定是否" (&= (app $L $G) $empty) ".")
          (Li $G "的" (Em "完全性问题") "是判定是否" (&= (app $L $G) (Star $T)) ".")
          (Li "上下文无关文法" $G "的" (Em "歧义性问题") "是判定" $G "是否是歧义的.")))
   (P "这些问题的某些特殊情形非常重要, 以至于有自己的名称:"
      (Ol (Li (CF1 "CF") ": 上下文无关文法的非空性问题.")
          (Li "CFALL: 上下文无关文法的完全性问题.")
          (Li "CFAMB: 上下文无关文法的歧义性问题.")
          (Li (CF1 "REG") ": 正则文法的非空性问题.")
          (Li "REGALL: 正则文法的完全性问题.")
          (Li "REGAMB: 正则文法的歧义性问题.")))
   (SSec "A.5.5" "正则表达式")
   (P "表示字符串集合的一种方式是找到一个恰好生成该集合的文法. 另一种方式是找到一个" (Em "正则表达式") ". 令"
      $Sigma:normal "为一个字母表. " $Sigma:normal (Em "上的正则表达式") "的集合定义如下."
      (Ol (Li $eps "是" $Sigma:normal "上的正则表达式.")
          (Li "如果" (∈ :a $Sigma:normal) ", 那么" :a "是" $Sigma:normal "上的正则表达式.")
          (Li "如果" (&cm $r $s) "是" $Sigma:normal "上的正则表达式, 那么" (@ (Alt $r $s)) ", " (@ $r $s) "和"
              (@ (Star $r)) "也是."))
      "为了节省括号, 我们采用以下约定:"
      (Ol (Li $star "的优先级最高;")
          (Li "连接的优先级第二高, 并且向左结合;")
          (Li $lv "的优先级最低, 并且向左结合."))
      "例如, 正则表达式"
      (&= $r (@ (Alt (@ (Star (@ (Tt "00")))) (@ :1 (@ (Star (@ (Tt "11"))))))))
      "可以简写成" (Alt (Star (@ (Tt "00"))) (Str :1 (Star (@ (Tt "11"))))) ".")
   (P "与文法一样, 我们定义" (Em "由正则表达式") $r (Em "生成的集合") (app $L $r) "如下:"
      (Ol (Li (&= (app $L $eps) (setE $eps)) "; {译注: 原文此处写作" (&= (app $L $eps) $empty) ", 应为笔误.}")
          (Li "对于每个" (∈ :a $Sigma:normal) ", " (&= (app $L :a) (setE :a)) ";")
          (Li (&= (app $L (Alt $r $s)) (&union (app $L $r) (app $L $s))) ";")
          (Li (&= (app $L (Str $r $s)) (Str (app $L $r) (app $L $s))) ";")
          (Li (&= (app $L (Star $r)) (Star (app $L $r)))))
      "其中" (Str (app $L $r) (app $L $s)) "和" (Star (app $L $r)) "在" (SecRef "A.5.1") "中定义. 对于上面的正则表达式"
      $r ", " (app $L $r) "是由偶数个" :0 "或奇数个" :1 "构成的所有字符串的集合.")
   (P "细心的读者可能已经注意到, 有一类文法被称为" (Em "正则文法") ". 这暗示它与" (Em "正则表达式")
      "有某种联系. 事实上以下性质成立:")
   ((Proposition "A.5.1")
    (Ol (Li "对于任何正则文法" $G ", 存在正则表达式" $r "满足" (&= (app $L $G) (app $L $r)) ".")
        (Li "对于任何正则表达式" $r ", 存在正则文法" $G "满足" (&= (app $L $G) (app $L $r)) ".")))
   (P "另一方面, 有某些字符串集合可由上下文无关文法生成, 但不能由任何正则表达式或正则文法生成. 例如, 由" $n "个" :a
      "后面跟着" $n "个" :b "构成的字符串的集合就是如此.")
   (SSec "A.5.6" "NFA和DFA")
   (P "文法和正则表达式是字符串集合的紧凑表示. 我们现在引入字符串集合的第三种表示, 即" (Em "非确定性有限自动机")
      ", 简称" (Em "NFA") ". 从图上看, NFA是有向图, 其中每条边都有标号, 一个结点标为" (Em "开始结点")
      ", 零个, 一个或多个结点标为" (Em "接受结点") ". 下面是一个例子, 其中开始结点由指向它的标有" (Q "start")
      "的箭头突出显示, 而唯一的接受结点有两个圆圈, 而不是只有一个:")
   (diagram 360 85
            (:start 80 30)
            (:state 80 30 1) (:state 160 30 2) (:state 240 30 3) (:state 320 30 4 #:accept? #t)
            (:edge 80 30 160 30 :c 120 20) (:edge 160 30 240 30 :b 200 20) (:edge 240 30 320 30 :c 280 20)
            (:loop 160 30 :a) (:loop 240 30 :a))
   (P "用这个NFA表示字符串集合" $L "的想法如下. 从开始结点1, 我们可以" (Q "读") "一个" :c ", 然后前进到结点2. "
      "从这个结点我们可以读任意数量的" :a "而不离开该状态, 然后读一个" :b ", 跳到结点3. 同样, 我们可以读任意数量的" :a
      ", 然后读一个" :c ", 跳到接受结点. 因此我们总共读了一个形如"
      (Str (Tt "ca") $..h (Tt "aba") $..h (Tt "ac")) "的字符串. 集合" $L
      "由我们能以这种方式读出的所有字符串构成; 换言之, " $L "与由正则表达式"
      (Str :c (Star :a) :b (Star :a) :c) "生成的集合是同一个字符串集合.")
   (P "之所以称这些自动机为" (Q "非确定性的") ", 是因为一个结点可以有两条" (Em "相同") "标号的不同出边, 并且可以有标号为"
      $eps "的边, 如下面的NFA所示, 它接受由" (Alt $eps (Tt "ab") (Tt "ac")) "生成的字符串集合:")
   (diagram 280 130
            (:start 80 50)
            (:state 80 50 1) (:state 160 50 2) (:state 240 50 3 #:accept? #t)
            (:state 160 105 4) (:state 240 105 5 #:accept? #t)
            (:edge 80 50 160 50 :a 120 40) (:edge 160 50 240 50 :b 200 40)
            (:edge 80 50 160 105 :a 112 86) (:edge 160 105 240 105 :c 200 95)
            (:over 80 240 50 22))
   (P "更形式化地说, " (Em "NFA") "是五元组" $5t ", 其中"
      (Ul (Li $Q "是" (Em "状态") "的集合;")
          (Li $Sigma:normal "是字母表;")
          (Li (func $m (&c* $Q (@ (&union $Sigma:normal (setE $eps)))) (Pow $Q)) "是" (Em "转移函数")
              ", 它将一个状态和一个符号映射到一个状态集合;")
          (Li $q_0 "是一个状态, 即" (Em "开始状态") ";")
          (Li $F "是一个状态集合, 即" (Em "接受状态") ".")))
   (P "在上面的第一个例子中:"
      (Ul (Li (&= $Q (setE $1 $2 $3 $4)) ";")
          (Li (&= $Sigma:normal (setE :a :b :c)) ";")
          (Li (Tab "right center left"
                   (list (appl $m $1 :c) $= (setE $2))
                   (list (appl $m $2 :a) $= (setE $2))
                   (list (appl $m $2 :b) $= (setE $3))
                   (list (appl $m $3 :a) $= (setE $3))
                   (list (appl $m $3 :c) $= (setE $4))))
          (Li (&= $q_0 $1) ";")
          (Li (&= $F (setE $4)) ".")))
   (P "形式化地说, 字符串" (&= $x (Str $a_1 $..h $a_n)) " (其中每个" (∈ $a_i $Sigma:normal) ") 被NFA " $5t (Em "接受")
      ", 如果存在状态序列" (∈ $q_1 $..h (_ $q $n+1) $Q) "和符号"
      (∈ $a_1 $..h $a_n (&union $Sigma:normal (setE $eps))) ", 使得对于所有" (∈ $i (setE $1 $..h $n)) "有"
      (&ni (appl $m $q_i $a_i) (_ $q (&+ $i $1))) ", 并且" (&= $q_0 $q_1) ". {译注: 原文此处漏掉了条件"
      (∈ (_ $q $n+1) $F) ", 下文DFA的情形亦然.} 给定NFA " $N ", " (app $L $N) "表示" $N
      "接受的所有字符串的集合, 称为" $N "接受的" (Em "语言") ".")
   (P (Em "确定性有限自动机") ", 简称" (Em "DFA") ", 是这样的NFA, 其中没有边标为" $eps
      ", 并且同一结点的所有出边都标以不同的符号. 上面的第一个NFA是DFA, 第二个不是. 形式化地说, DFA可以描述为五元组"
      $5t ", 其中"
      (Ul (Li $Q "是" (Em "状态") "的集合;")
          (Li $Sigma:normal "是字母表;")
          (Li (func $m (&c* $Q $Sigma:normal) $Q) "是" (Em "转移函数") ", 它将一个状态和一个符号映射到一个状态;")
          (Li $q_0 "是一个状态, 即" (Em "开始状态") ";")
          (Li $F "是一个状态集合, 即" (Em "接受状态") ".")))
   (P "注意现在" $m "从" $Sigma:normal " (而非" (&union $Sigma:normal (setE $eps)) ") 映射到" $Q " (而非" (Pow $Q)
      "). 字符串" (&= $x (Str $a_1 $..h $a_n)) " (其中每个" (∈ $a_i $Sigma:normal) ") 被DFA " $5t (Em "接受")
      ", 如果存在状态序列" (∈ $q_1 $..h (_ $q $n+1) $Q) "和符号"
      (∈ $a_1 $..h $a_n $Sigma:normal) ", 使得对于所有" (∈ $i (setE $1 $..h $n)) "有"
      (&= (appl $m $q_i $a_i) (_ $q (&+ $i $1))) ", 并且" (&= $q_0 $q_1) ". {译注: 原文此处把开始状态写作" $s_0
      ", 并把符号的范围写作" (&union $Sigma:normal (setE $eps)) ", 应为笔误.} " (app $L $N) "表示DFA " $N
      "接受的所有字符串的集合, 称为" $N "接受的" (Em "语言") ".")
   (P "很容易将上面的第二个NFA转换为接受相同语言的DFA. 也很容易像我们已经做的那样, 用正则表达式表达这两个NFA接受的语言. "
      "自然要问, 一般而言NFA, DFA和正则表达式之间有什么联系. 以下命题解决了这一问题.")
   ((Proposition "A.5.2")
    "对于任何语言" :L ", 以下条件等价:"
    (Ol (Li "存在接受" :L "的DFA.")
        (Li "存在接受" :L "的NFA.")
        (Li "存在生成" :L "的正则表达式.")
        (Li "存在生成" :L "的正则文法.")))
   (P "这些性质的证明可以在 " (Cites 3) " 中找到.")
   (P "从1构造2时, 两个自动机的状态数相同, 因为任何DFA都可以通过对转移函数作平凡的改变 (使其给出状态的单元素集合而非一个状态) "
      "转换为等价的NFA. 从2构造1时, DFA可能有多达" (^ $2 $n) "个状态, 其中" $n
      "是NFA的状态数. 从3构造2时, NFA的状态数至多是正则表达式大小的两倍.")
   (Sec "A.6" "归纳")
   (SSec "A.6.1" "归纳证明")
   (P "考虑公式"
      (MBL "(&lowast;)" (&= $sum1n $sumf))
      "这个等式对于所有" (∈ $n $NN) "都为真吗? {原注: 回忆一下, 谓词是某种集合. 在本节中我们常讨论某件事是否"
      (Em "成立") "或" (Em "为真") ". 这总是归结为集合的成员资格, 参见" (SecRef "12.2") ".} 如果" (&= $n $0)
      ", 它说的是"
      (&= $0 (&/ (@ (&d* $0 $1)) $2)) ", 这是真的. {原注: 按照约定, 当" (&= $n $0) "时" (&= $sum1n $0)
      ".} 对于" (&= $n $1) ", 它说的是" (&= $1 (&/ (@ (&d* $1 $2)) $2))
      ", 这是真的. 对于" (&= $n (&cm $2 $3)) ", 它说的是" (&= (&+ $1 $2) (&/ (@ (&d* $2 $3)) $2)) "和"
      (&= (&+ $1 $2 $3) (&/ (@ (&d* $3 $4)) $2)) ", 它们都是真的, 依此类推.")
   (P "这个公式似乎对于所有例子都为真. 然而, 这并不构成它在所有情况下" (Em "确实") "为真的证明. 有可能公式对某个数不成立. "
      "{原注: Allenby " (Cites 5) " 提到了这类情况的一个惊人例子. 考虑数" $n "可能具有也可能不具有的以下性质: " $n "可以写成"
      (apply &+ (for/list ((k (in-range 1 9))) (_^ $n (Num k) $3))
             ) ", 其中" (∈ $n_1 $..h $n_8 $NN) ". 结果表明, 除了23和239" (Em "以外") ", 该性质对于所有自然数都成立.} "
      "另一方面, 如果我们不知道" $n "是什么, 就需要一种一般的技术来证明这个等式.")
   (P "假设我们能证明以下两点."
      (Ol (Li "(&lowast;) 对于" (&= $n $0) "成立.")
          (Li "每当 (&lowast;) 对于某个数" $n "成立时, 它也对于" $n+1 "成立."))
      "那么 (&lowast;) 将对于" $0 "成立, 对于" $1 "成立, 对于" $2 "成立, 等等. " (Em "数学归纳法原理")
      "说的是, 如果上述两条性质成立, 那么 (&lowast;) 对于" (Em "所有") "的数都成立:")
   (Blockquote
    (P (Em "数学归纳法") ". 如果对于" $NN "上的某个谓词" (app $P $n) ", " (app $P $0) "为真, 并且对于所有" (∈ $n $NN) ", "
       (app $P $n) "蕴涵" (app $P $n+1) ", 那么" (app $P $n) "对于所有" (∈ $n $NN) "成立."))
   (P "我们可以应用这一原理来证明 (&lowast;), 用 (&lowast;) 作为" (app $P $n) ":")
   (P (Em "基础情形: ") "如果" (&= $n $0) ", 那么 (&lowast;) 说的是" (&= $0 (&/ (&d* $0 $1) $2)) ", 这是真的.")
   (P (Em "归纳步骤: ") "假设 (&lowast;) 对于某个" $n "成立. (这称为" (Em "归纳假设") ".) 那么"
      (MB (&= $sum1n $sumf) ".")
      "于是"
      (Eqs (list (&+ $1 $2 $..h $n (@ $n+1)) (&+ $sumf (@ $n+1)))
           (list "" (&+ $sumf (~ (&juxt $2 (@ $n+1)) $2)))
           (list "" (~ (&+ (&juxt $n (@ $n+1)) (&juxt $2 (@ $n+1))) $2))
           (list "" (~ (&juxt (@ $n+1) (@ (&+ $n $2))) $2)))
      "所以 (&lowast;) 对于" $n+1 "也成立.")
   (P "因此由数学归纳法, (&lowast;) 对于所有" (∈ $n $NN) "成立.")
   (P "如果想要对某个谓词" (app $P $n) "证明" (app $P $n) "对于所有" (&>= $n $1) "成立, 就必须在基础情形中证明"
      (app $P $1) "成立, 并对于所有" (&>= $n $1) "证明" (app $P $n) "蕴涵" (app $P $n+1) ".")
   (P "对于谓词" (app $P $n) ", 有时如果我们知道" (app $P $k) "不仅对于" (&= $k $n) "成立, 而且对于" (Em "所有") (&<= $k $n)
      "都成立, 就能更容易地证明" (app $P $n+1) ". 这可以陈述为数学上等价的" (Em "完全归纳法") "原理, 也称" (Em "串值归纳法") ":")
   (Blockquote
    (P (Em "完全归纳法") ". 如果对于" $NN "上的某个谓词" (app $P $n) ", " (app $P $0) "为真, 并且从" (app $P $k) "对于所有" (&<= $k $n)
       "成立可以推出" (app $P $n+1) ", 那么" (app $P $n) "对于所有" (∈ $n $NN) "成立."))
   (P "同样, 如果在基础情形中证明的是" (app $P $1) ", 结论就是" (app $P $n) "对于所有" (&>= $n $1) "成立.")
   (SSec "A.6.2" "归纳定义")
   (P "可以" (Em "归纳地") " (或" (Em "递归地") ") 定义对象. 例如, 和" (&= (app $s $n) $sum1n) "可以定义如下:"
      (Eqs (list (app $s $0) $0)
           (list (app $s $n+1) (&+ (@ $n+1) (app $s $n))))
      "更一般地, 我们可以使用:")
   (Blockquote
    (P (Em "递归定义") ". 如果" $S "是某个集合, " $a "是" $S "的元素, 并且" (func $g (&c* $S $NN) $S) "是全函数, 那么函数"
       (func $f $NN $S)
       (Eqs (list (app $f $0) $a)
            (list (app $f $n+1) (appl $g (app $f $n) $n)))
       "是良定义的."))
   (P "在前面的例子中, " $S "是" $NN ", " $a "是" $0 ", 而" (&= (appl $g $x $n) (&+ (@ $n+1) $x)) ".")
   (P "这一原理存在许多变体. 例如:"
      (Ol (Li (app $f $n+1) "不仅可以使用" $n "和" (app $f $n) ", 而且可以使用所有的值" (&cm $0 $..h $n) "和"
              (&cm (app $f $0) $..h (app $f $n)) ".")
          (Li "函数" $f "可以有比来自" $NN "的单个参数更多的参数.")
          (Li "可以同时定义几个函数.")))
   (P "作为这三种变体的例子:"
      (Ol (Li "Fibonacci函数" (func $f $NN $NN) "定义为:"
              (Eqs (list (app $f $0) $1)
                   (list (app $f $1) $1)
                   (list (app $f (&+ $n $2)) (&+ (app $f $n+1) (app $f $n)))))
          (Li "幂函数" (func (Lam (tu0 $m $n) (^ $m $n)) (&c* $NN $NN) $NN) "定义为:"
              (Eqs (list (^ $m $0) $1)
                   (list (^ $m $n+1) (&d* $m (^ $m $n)))))
          (Li "函数" (func $even $NN $T/F) "在参数为偶数时且仅在此时返回" $T ", " (func $odd $NN $T/F)
              "在参数为奇数时且仅在此时返回" $T ", 它们可以通过相互递归来定义:"
              (Eqs (list (app $even $0) $T)
                   (list (app $even $n+1) (app $odd $n))
                   (list (app $odd $0) $F)
                   (list (app $odd $n+1) (app $even $n))))))
   (SSec "A.6.3" "数以外的其他结构")
   (P "由文法生成的字符串集合可以看成是归纳定义的. 下面是一个例子:")
   (P (Em "括号串") "是字母表" (setE $lpr $rpr) "上的字符串. 所有" (Em "平衡括号串") "的集合定义为由以下文法生成的字符串集合:"
      (MB (Tab "right center left"
               (list $S $::= $eps)
               (list $S $::= (split2 $S $S))
               (list $S $::= (Str $lpr $S $rpr)))))
   (P "由该文法生成的字符串的例子: " (Code "()") "和" (Code "(()())") "和" (Code "(()(()))")
      ". " (Em "不") "由该文法生成的一些例子: " (Code ")(") "和" (Code "()(()") "和" (Code "()))") ".")
   (P "有一个众所周知的算法用于测试括号串是否平衡. 令" (app $l $x) "和" (app $r $x) "分别为" $x
      "中左括号和右括号的个数. " $x "的" (Em "前缀") "是对于某个" $z "满足" (&= $x (Str $y $z)) "的字符串" $y ", 即" $x
      "的初始部分. " (Em "断言") ": 括号串" $x "是平衡的, 当且仅当" (&= (app $l $x) (app $r $x)) "且对于" $x "的所有前缀" $y
      "有" (&>= (app $l $y) (app $r $y)) ". {译注: 原文此处及下文的证明中不等号的方向都写反了, 即写作"
      (&<= (app $l $y) (app $r $y)) ", 应为笔误.}")
   (P "事实上我们可以" (Em "证明") "这一断言的正确性. 这有两个部分. 第一, 由文法生成的任何字符串" $x "都满足该测试; 第二, "
      "满足该测试的任何字符串也都由文法生成.")
   (P (Em "对于第一部分") ", 证明是对" $n ", 即推导" (&=>* $S $x) "的步数, 作完全归纳, 基础情形为" (&= $n $1) ". 所以"
      (app $P $n) "是: 具有" $n "步的推导" (&=>* $S $x) "中的任何字符串" $x "都满足该测试.")
   (P (Em "基础情形") ". 如果" (&= $n $1) ", 那么推导必定是" (&=>* $S $eps)
      " (记住每个推导出的字符串只由终结符构成). 显然, " (&= (app $l $eps) $0 (app $r $eps)) ", 又因为" $eps
      "的唯一前缀是" $eps "本身, 所以对于所有前缀" $y "有" (&>= (app $l $y) (app $r $y)) ".")
   (P (Em "归纳步骤: ") "假设从文法以" $n "步或更少步生成的所有字符串都满足该测试, 并考虑以" $n+1 "步生成的某个字符串" $x
      ". 重写必定以" (&=> $S (split2 $S $S)) "或" (&=> $S (Str $lpr $S $rpr)) "开始.")
   (P "我们首先考虑以" (&=> $S (split2 $S $S)) "开始的情形. 这里" $x "形如" (Str $u $v) ", 其中" (&=>* $S $u) "和"
      (&=>* $S $v) "是" $n "步或更少步的推导. 由归纳假设, 该测试对于" $u "和" $v "都成立. 那么"
      (Eqs (list (app $l $x) (app $l (Str $u $v)))
           (list "" (&+ (app $l $u) (app $l $v)))
           (list "" (&+ (app $r $u) (app $r $v)))
           (list "" (app $r $x)))
      "现在我们只需证明对于" (&= $x (Str $u $v)) "的任何前缀" $y "有" (&>= (app $l $y) (app $r $y)) ", 所以令" $y "为" $x
      "的某个前缀. 如果" $y "是" $u "的前缀, 那么由归纳假设有" (&>= (app $l $y) (app $r $y)) ". 如果" $y "不是" $u
      "的前缀, 那么" (&= $y (Str $u $w)) ", 其中" $w "是" $v "的前缀. 于是由归纳假设:"
      (Eqs (list (app $l $y) (app $l (Str $u $w)))
           (list "" (&+ (app $l $u) (app $l $w)))
           (list "" (&+ (app $r $u) (app $l $w)))
           (list "" $>= (&+ (app $r $u) (app $r $w)))
           (list "" (app $r (Str $u $w)))
           (list "" (app $r $y)))
      "如所要求. {译注: 原文最后一行写作" (app $r $x) ", 应为笔误.}")
   (P "推导以" (&=> $S (Str $lpr $S $rpr)) "开始的情形留作练习, " (Em "余下部分") "的证明, 即满足该测试的任何字符串" $x
      "都由文法生成, 也是练习.")
   (P "归纳证明在可计算性理论和复杂度理论中频繁出现, 在理论计算机科学的其他分支中也是如此. 掌握这类证明的唯一途径是尝试去做若干个. "
      "因此强烈鼓励读者尝试" (ExRef "A.17") "和" (ExRef "A.18") ".")
   (Sec "A.7" "配对函数")
   (P "集合" $X "的" (Em "配对分解") "由三个全函数构成:"
      (MB (&cm (func $pr (&c* $X $X) $X) (func $hd $X $X) (func $tl $X $X)))
      "使得对于所有" (∈ $x $y $X) "以及所有" (∈ $z (Rng $pr)) ":"
      (Eqs (list (app $hd (appl $pr $x $y)) $x)
           (list (app $tl (appl $pr $x $y)) $y))
      "在配对分解中, " $pr "称为" (Em "配对函数") ".")
   (P "配对函数" $pr "是一对一的, 因为" (&= (appl $pr $x $y) (appl $pr $x^ $y^)) "蕴涵"
      (&= $x (app $hd (appl $pr $x $y)) (app $hd (appl $pr $x^ $y^)) $x^) ", 对于" (&cm $y $y^) "也类似. 函数" $pr
      "不必是映上的, 尽管这样的函数确实存在.")
   (P "自然数集合" $NN "有若干个配对函数. 一个例子是" (&= (appl (_ $pr $1) $x $y) (&d* (^ $2 $x) (^ $3 $y)))
      ". 要理解可以找到相应的" (&cm $hd $tl) ", 必须知道如果"
      (&= (&juxt (^ $2 $x) (^ $3 $y)) (&juxt (^ $2 $a) (^ $3 $b))) ", 那么" (&= $x $a) "且" (&= $y $b)
      ". 这由" (Em "算术基本定理") "得出: 任何" (&!= $n $0) "都能以恰好一种方式写成乘积"
      (&juxt (_^ $p $1 $n_1) (_^ $p $2 $n_2) $..h (_^ $p $m $n_m)) ", 其中" (&< $p_1 $p_2 $..h $p_m) "是素数, 而"
      (&cm $n_1 $n_2 $..h $n_m) "都是不等于" $0 "的数.")
   (P "作为一个更经济, 并且" $pr "是映上的例子, 考虑以下述函数为配对函数的配对分解:"
      (MB (&= (appl (_ $pr $3) $x $y)
              (&+ (&/ (&juxt (@ (&+ $x $y)) (@ (&+ $x $y $1))) $2) $y)
              (&/ (@ (&+ (^ $x $2) (&juxt $2 $x $y) (^ $y $2) $x (&juxt $3 $y))) $2)) ".")
      "这个配对是满射.")
   (P "这可以用下图说明:"
      (MB (Tab #:attr* '((columnlines "solid none none none none none none")
                         (rowlines "none none none none none none solid"))
               "center"
               (list $y "" "" "" "" "" "" "")
               (list $..v $..h $..h $..h $..h $..h $..h "")
               (list $4 (Num 10) $..h $..h $..h $..h $..h "")
               (list $3 $6 (Num 11) $..h $..h $..h $..h "")
               (list $2 $3 $7 (Num 12) $..h $..h $..h "")
               (list $1 $1 $4 $8 (Num 13) $..h $..h "")
               (list $0 $0 $2 $5 $9 (Num 14) $..h "")
               (list "" $0 $1 $2 $3 $4 $..h $x)))
      "{译注: 按上面的公式, 图中" (tu0 $x $y) "处的值实际上是" (appl (_ $pr $3) $y $x) ".}")
   (P "在上面两个配对分解中, 序列"
      (MB (setE (tu0 $0 $0) (tu0 $0 $1) (tu0 $1 $0) (tu0 $2 $0) (tu0 $1 $1) (tu0 $0 $2) (tu0 $0 $3) $..h))
      "中的序对都由配对函数得到递增的值, 而在后一个例子中, 这些值甚至是连续的. {译注: 对于" (_ $pr $3)
      ", 值依次为" (&cm $0 $1 $2 $..h) "的序对实际上是"
      (&cm (tu0 $0 $0) (tu0 $1 $0) (tu0 $0 $1) (tu0 $2 $0) (tu0 $1 $1) (tu0 $0 $2) (tu0 $3 $0) $..h)
      ".} 此外, Polya证明了, 任何满射的多项式配对函数必定等同于" (appl (_ $pr $3) $x $y) "或其逆序"
      (&= (appl (_ $pr $4) $x $y) (appl (_ $pr $3) $y $x)) ".")
   (H3 "练习")
   ((Ex "A.1")
    (Ol (Li "在布尔表达式" (&<=> (&=> $p (&neg $q) (&neg $q)) (&=> (&neg $p) (&neg $q))) "中补上隐含的括号.")
        (Li "将该表达式转换为CNF, 并指出你使用了哪些等式.")
        (Li "给定真值赋值" (&= (app $theta $p) $true) ", " (&= (app $theta $q) $false)
            ", 问题1中表达式的值是什么? 转换成CNF后的表达式的值是什么?" (Br)
            "布尔表达式称为" (Em "可满足的") ", 当且仅当存在表达式中变量的一个真值赋值, 使得表达式的值为" $true
            ". 它称为" (Em "永真的") ", 当且仅当在变量的所有真值赋值下, 表达式的值都是" $true ".")
        (Li "问题1中的表达式是可满足的吗? 它是永真的吗?")))
   ((Ex "A.2")
    "假设" (func $f $A $B⊥) "和" (func $g $B $C⊥) "是两个部分函数. 集合"
    (MB (&= $h (setI (∈ (tu0 $a $c) (&c* $A $C))
                     (Txt "存在" (∈ $b $B) "使得" (∈ (tu0 $a $b) $f) "且" (∈ (tu0 $b $c) $g)))))
    "是什么函数? 对" (: $f (bra0 $g)) "给出类似的显式描述.")
   ((Ex "A.3") "证明" (SecRef "A.3.9") "中的1-3.")
   ((Ex "A.4")
    "证明: 如果" (func $f $A $B) "是双射函数, 那么恰好存在一个函数" (func $f^-1 $B $A) "满足: " (&= (app $f $a) $b)
    "当且仅当" (&= (app $f^-1 $b) $a) ". 函数" $f^-1 "称为" $f "的" (Em "逆") ".")
   ((Ex "A.5")
    "证明: 如果" (func $f $A $B) "是单射函数, 那么恰好存在一个函数" (func $f^-1 (Rng $f) $A) "满足: "
    (&= (app $f $a) $b) "当且仅当" (&= (app $f^-1 $b) $a) ". 函数" $f^-1 "同样称为" $f "的" (Em "逆") ".")
   ((Ex "A.6") "证明单射函数的逆是满射.")
   ((Ex "A.7") "给出一个既非单射也非满射的函数的例子.")
   ((Ex "A.8") "两个双射函数的复合的逆是什么?")
   ((Ex "A.9") "证明: 如果" (∈ $f (app $O $g)) "且" (∈ $g (app $O $h)) ", 那么" (∈ $f (app $O $h)) ".")
   ((Ex "A.10") "证明" (SecRef "A.3.11") "末尾的五条性质.")
   ((Ex "A.11")
    "假设" (∈ $f (app $O $f^)) "且" (∈ $g (app $O $g^)) ". 以下哪些为真?"
    (Ol (Li (∈ (&+ $f $g) (app $O (&+ $f^ $g^))) ".")
        (Li (∈ (&d* $f $g) (app $O (&d* $f^ $g^))) ".")
        (Li (∈ (&/ $f $g) (app $O (&/ $f^ $g^))) ".")
        (Li "假设" (&- $f $g) "和" (&- $f^ $g^) "是从" $NN "到" $RR^+ "的函数. 那么"
            (∈ (&- $f $g) (app $O (&- $f^ $g^))) ".")))
   ((Ex "A.12")
    "构造接受以下正则表达式的NFA:"
    (Ol (Li (Star (@ (Alt :a :b))))
        (Li (Star (@ (Alt (Star :a) (Star :b)))))
        (Li (Star (@ (@ (Alt $eps :a)) (Star :b))))))
   ((Ex "A.13") "将上一练习的NFA转换为DFA.")
   ((Ex "A.14")
    "给出一个正则表达式, 使其生成以下NFA接受的语言:"
    (diagram 290 140
             (:start 80 45)
             (:state 80 45 1) (:state 160 45 2) (:state 240 45 3)
             (:state 160 115 4) (:state 240 115 5 #:accept? #t)
             (:edge 80 45 160 45 :a 120 35) (:edge 160 45 240 45 :b 200 35)
             (:edge 80 45 160 115 :a 110 86) (:edge 240 45 160 115 :c 210 86)
             (:edge 160 115 240 115 :c 200 105)
             (:over 80 240 45 20)
             (:path "M 251 40 C 275 40 275 78 246 61" #:arrow? #t)
             (:math 274 62 #:w 20 #:h 20 :a)))
   ((Ex "A.15") "将上一练习的NFA转换为DFA.")
   ((Ex "A.16")
    "以下所谓的归纳证明错在哪里?"
    (P "自然数的集合是" (Em "奇的") ", 如果它的所有成员都是奇数.")
    (P (Em "断言: ") "自然数的每个有限集合" $N "都是奇的.")
    (P (Em "证明: ") "对" $N "中元素的个数作归纳.")
    (P (Em "基础情形: ") (&= $n $0) ". 那么平凡地, 所有元素都是奇数, 因为没有元素 [问题不在这里].")
    (P (Em "归纳步骤: ") "我们假设所有有" $n "个成员的集合都是奇的, 并且必须证明所有有" $n+1
       "个成员的集合都是奇的. {译注: 原文此处的" (Q "集合") "写作" (Q "members") ", 应为笔误.} 令" $S "有" $n+1
       "个成员. 移除一个元素" $l ", 并令所得的集合称为" $L ". 因为" $L "有" $n "个成员, 归纳假设保证" $L
       "是奇的. 现在把" $l "放回去, 并取出另一个元素" $k ", 得到集合" $K ". " $K "同样有" $n
       "个元素, 所以是奇的. 特别地, " $l "是奇数, 又因为" (&= $S (&union $L (setE $l))) "且" $L "是奇的, 所以" $S "是奇的."))
   ((Ex "A.17") "证明由平衡括号串的文法生成的每个字符串都满足括号串测试这一证明中的最后一种情形 (见" (SecRef "A.6.3") ").")
   ((Ex "A.18")
    "证明满足" (SecRef "A.6.3") "中测试的每个括号串也都由同一小节中的文法生成. " (Em "提示: ") "对字符串" $x
    "中的符号个数使用归纳法, 基础情形为" $0 ". 在归纳步骤中, 论证由于" $x "满足该测试, " $x "必定形如"
    (Str $lpr $y $rpr) ", 其中" $y "满足该测试, 或者形如" (Str $v $w) ", 其中" $v "和" $w "满足该测试. 然后使用归纳假设.")
   ((Ex "A.19") "给出算法, 对" (SecRef "A.7") "中的三个配对分解计算" $hd "和" $tl
    ". {译注: 原文正文中实际只给出了" (_ $pr $1) ", " (_ $pr $3) "以及由后者交换参数得到的" (_ $pr $4) ".}")
   (H3 "参考文献")
   (P "本附录的大部分内容都见于许多关于离散数学的书籍. 至于更专门的文献, 集合与函数的优秀介绍可以在Halmos的书 "
      (Cites 61) " 中找到, 而有限自动机则由Aho, Hopcroft和Ullman的经典著作 " (Cites 2) " 涵盖.")))
(define jcc_p14
  (append part-a part-b))
