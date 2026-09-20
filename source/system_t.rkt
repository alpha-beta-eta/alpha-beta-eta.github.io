#lang racket
(provide system_t.html)
(require SMathML)
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define (Row . x*) (apply Tr (map Td x*)))
(define (HRow . x*) (apply Tr (map Th x*)))
(define (Tab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define split1 (&split 1))
(define split16 (&split 16))
;types and terms
(define (Ap . x*) (apply split1 x*))
(define (Rm s) (Mi s #:attr* '((mathvariant "normal"))))
(define $Sc (Rm "S"))
(define $Rc (Rm "R"))
(define (Suc t) (Ap $Sc t))
(define (Rec u v t) (Ap $Rc u v t))
(define (Lam x A t) (split1 (: $lambda (^ x A) $.) t))
(define (Lm x t) (split1 (: $lambda x $.) t))
(define (Sub t u x) (: t (bra0 (&/ u x))))
(define (Sub2 t u x w y) (: t (bra0 (&cm (&/ u x) (&/ w y)))))
(define (Nm n) (OverBar n))
(define $colon0 (set-compact (Mo ":")))
(define (Ty t A) (: t $colon0 A))
(define (Jdg G t A) (: G $vdash (Ty t A)))
(define Γ^ (&cm Γ (Ty $x $A)))
(define (Vec x) (Mover x (Mo "&rarr;" #:attr* '((stretchy "false")))))
(define $u* (Vec $u))
(define $x* (Vec $x))
(define $succ (Mi "succ"))
;reduction
(define $~> (Mo "&#8605;"))
(define $~>* (^ $~> (Mo "*")))
(define-infix*
  (&~> $~>)
  (&~>* $~>*))
(define $SN (Rm "SN"))
(define (Red A) (_ (Mi "Red") A))
(define (nu t) (app $nu t))
;named functions
(define $add (Mi "add"))
(define $mul (Mi "mul"))
(define $pred (Mi "pred"))
(define $It (Mi "It"))
(define $ack (Mi "ack"))
;rules
(define (Lb s) (Mtext s))
(define (&rull label . x*)
  (: (apply &rule x*) label))
(define (Ax label j)
  (: (~ #:attr* '((displaystyle "true")) (Mrow) j) label))
(define (Rules . row*)
  (MB (apply Tab #:attr* '((rowspacing "1.5em") (columnspacing "3em")) "center" row*)))
(define (Side . x*)
  (: (Mspace #:attr* '((width "1em"))) (apply : (map (lambda (x) (if (string? x) (Mtext x) x)) x*))))
(define system_t.html
  (TnTmPrelude
   #:title "系统T: 一个现代的呈现"
   #:css "styles.css"
   (H1. "系统T: 一个现代的呈现")
   (P "这不是译文, 而是在翻译Tait的"
      (Href "intensional_functionals.html" "有穷类型泛函的内涵解释 I")
      "之后写的一份整理: 用今天的教科书写法 (有类型" $lambda
      "演算, 归约, 可约性) 重新呈现Gödel的系统T, 并在最后一章与Tait的原文逐项对照. "
      "主要参考了Girard, Lafont和Taylor的" (I "Proofs and Types") "第7章.")
   (H2. "概览")
   (P "系统T是Gödel在1958年的Dialectica论文中引入的: "
      "它是简单类型" $lambda "演算加上自然数类型" $NN
      ", 以及一个可以在任意类型上做原始递归的递归子" $Rc
      ". Gödel用它来解释Heyting算术, 从而把算术的一致性归结为一个无量词的高阶函数理论的一致性. "
      "Gödel原文对T的描述相当简略, 项的句法, 计算规则以及" (Q "定义相等")
      "的含义都没有给出精确定义. Tait在1967年把T写成了一个带转换规则的有类型项系统, "
      "并用一种按类型归纳定义的谓词证明了每个项都有唯一的规范形式. "
      "这一证明方法后来被称为" (Em "Tait的方法") ", 也就是今天的可约性 (reducibility) 或逻辑关系.")
   (P "本文依次给出: 句法与类型规则 (" (Ref "sec-syntax") "), 归约与类型保持 ("
      (Ref "sec-reduction") "), T能定义哪些函数 (" (Ref "sec-expressive")
      "), 用Tait的方法证明强规范化 (" (Ref "sec-sn") "), 合流性与规范形式 ("
      (Ref "sec-cr") "), T在证明论中的位置 (" (Ref "sec-meta") "), 以及与Tait原文的对照 ("
      (Ref "sec-tait") ").")
   (H2. "句法与类型" #:id "sec-syntax")
   ((Definition)
    (B "[类型与项]") " 类型和项由下面的文法给出:"
    (MB (Tab #:attr* '((columnspacing "0.5em")) "right center left"
             (list (&cm $A $B) $::= (: $NN (Mo "|") (&-> $A $B)))
             (list (&cm $t $u $v) $::=
                   (: $x (Mo "|") (Lam $x $A $t) (Mo "|") (Ap $t $u) (Mo "|")
                      $0 (Mo "|") (Suc $t) (Mo "|") (Rec $u $v $t)))))
    "其中" $x "取遍一个可数无穷的变量集合. " $-> "向右结合, 应用向左结合. "
    (Lam $x $A $t) "中的" $x "是约束变量; 项总是在约束变量改名 (" $alpha
    "等价) 的意义下考虑的. " (Sub $t $u $x) "表示把" $t "中自由出现的" $x
    "替换为" $u "的结果 (必要时先给约束变量改名, 避免捕获). 我们记"
    (&= (Nm $n) (Ap (^ $Sc $n) $0)) ", 称为" (Em "数码") ".")
   ((Definition)
    (B "[类型规则]") " " (Em "上下文") Γ "是互不相同的变量带上类型的有穷列表"
    (&cm (Ty $x_1 $A_1) $..h (Ty $x_n $A_n)) ". 判断" (Jdg Γ $t $A)
    "由下面的规则归纳定义:"
    (Rules
     (list (: (Ax (Lb "(var)") (Jdg Γ $x $A)) (Side "若" (Ty $x $A) "在" Γ "中"))
           (&rull (Lb "(abs)") (Jdg Γ^ $t $B) (Jdg Γ (Lam $x $A $t) (&-> $A $B)))
           (&rull (Lb "(app)") (Jdg Γ $t (&-> $A $B)) (Jdg Γ $u $A) (Jdg Γ (Ap $t $u) $B)))
     (list (Ax (Lb "(zero)") (Jdg Γ $0 $NN))
           (&rull (Lb "(succ)") (Jdg Γ $t $NN) (Jdg Γ (Suc $t) $NN))
           (&rull (Lb "(rec)") (Jdg Γ $u $A) (Jdg Γ $v (&-> $A $NN $A)) (Jdg Γ $t $NN)
                  (Jdg Γ (Rec $u $v $t) $A)))))
   (P "直觉上, " (Rec $u $v $t) "就是按" $t "做原始递归: 初值是" $u
      ", 步进函数" $v "接受" (Q "上一步的值") "和" (Q "当前的序号")
      "这两个参数. 关键在于" $A "可以是任意类型, 包括函数类型; 这正是T比原始递归算术强得多的原因 (见"
      (Ref "sec-expressive") ").")
   ((Lemma #:id "lem-subst")
    (B "[弱化与代换]") " (1) 若" (Jdg Γ $t $B) "且" $x "不在" Γ "中, 则"
    (Jdg Γ^ $t $B) ". (2) 若" (Jdg Γ^ $t $B) "且" (Jdg Γ $u $A) ", 则"
    (Jdg Γ (Sub $t $u $x) $B) ".")
   ((proof)
    "两者都对" $t "的类型推导归纳, 每种情形都是直接的. (2) 的" (Lb "(abs)")
    "情形用到 (1), 以便把" $u "的推导搬到更大的上下文中.")
   (P "由于每个约束变量都带有类型, 每个项在给定上下文下至多有一个类型, "
      "而且类型检查显然是可判定的.")
   (H2. "归约与定义相等" #:id "sec-reduction")
   ((Definition)
    (B "[归约]") " 一步归约" $~> "是由下面三条规则生成的, 并对所有项构造封闭 "
    "(即可以在任意位置归约: 若" (&~> $t $t^) ", 则" (&~> (Lam $x $A $t) (Lam $x $A $t^))
    ", " (&~> (Ap $t $u) (Ap $t^ $u)) ", " (&~> (Ap $u $t) (Ap $u $t^)) ", "
    (&~> (Suc $t) (Suc $t^)) ", 对" $Rc "的三个参数也一样) 的最小关系:"
    (MB (Tab #:attr* '((columnspacing "0.8em 0.8em 3em")) "right center left left"
             (list (Ap (@ (Lam $x $A $t)) $u) $~> (Sub $t $u $x) (: $lp0 $beta $rp0))
             (list (Rec $u $v $0) $~> $u (Lb "(R0)"))
             (list (Rec $u $v (Suc $t)) $~> (Ap $v (@ (Rec $u $v $t)) $t) (Lb "(RS)"))))
    "左边的项称为" (Em "可约式") ". " $~>* "是" $~> "的自反传递闭包, 而"
    (Em "定义相等") $equiv "是" $~> "生成的等价关系. 不含可约式的项称为"
    (Em "规范的") ".")
   ((Theorem #:id "thm-sr")
    (B "[类型保持]") " 若" (Jdg Γ $t $A) "且" (&~> $t $t^) ", 则" (Jdg Γ $t^ $A) ".")
   ((proof)
    "对" (&~> $t $t^) "的推导归纳. 封闭性的情形直接由归纳假设得出. (" $beta ") 的情形: 由"
    (Jdg Γ (Ap (@ (Lam $x $A $t)) $u) $B) "得" (Jdg Γ^ $t $B) "和" (Jdg Γ $u $A)
    ", 再用" (Ref "lem-subst") ". (R0) 的情形由" (Lb "(rec)")
    "的第一个前提得出. (RS) 的情形: 由" (Jdg Γ $v (&-> $A $NN $A)) ", "
    (Jdg Γ (Rec $u $v $t) $A) "和" (Jdg Γ $t $NN) "用两次" (Lb "(app)") "即得.")
   (H2. "表达力" #:id "sec-expressive")
   (P "下面在例子中省略" $lambda "后面的类型标注. 加法, 乘法和前驱都只需在" $NN
      "上递归:"
      (MB (Tab #:attr* '((columnspacing "0.5em")) "right center left"
               (list $add $= (Lm $x (Lm $y (Rec $x (@ (Lm $z (Lm $w (Suc $z)))) $y))))
               (list $mul $= (Lm $x (Lm $y (Rec $0 (@ (Lm $z (Lm $w (Ap $add $z $x)))) $y))))
               (list $pred $= (Lm $y (Rec $0 (@ (Lm $z (Lm $w $w))) $y)))))
      "例如" (&~>* (Ap $add (Nm $m) (@ (Suc (Nm $n))))
                   (Ap (@ (Lm $z (Lm $w (Suc $z)))) (@ (Rec (Nm $m) (@ (Lm $z (Lm $w (Suc $z)))) (Nm $n))) (Nm $n))
                   (Suc (@ (Ap $add (Nm $m) (Nm $n)))))
      " (最后一步把" (Rec (Nm $m) $..h (Nm $n)) "写回成" (Ap $add (Nm $m) (Nm $n))
      ", 二者是定义相等的). 一般地, 每个原始递归函数都可以这样在T中定义.")
   (P "在高类型上递归才显出T的力量. 先定义每个类型" $A "上的迭代子"
      (MB (: (&= (_ $It $A) (Lm $a (Lm $f (Lm $n (Rec $a (@ (Lm $z (Lm $w (Ap $f $z)))) $n)))))
             (Mo ",")))
      "它满足" (&~>* (Ap (_ $It $A) $a $f (Nm $n)) (Ap (^ $f $n) $a))
      ", 即把" $f "迭代" $n "次. 于是Ackermann函数可以写成"
      (MB (: (&= $ack (Lm $m (Ap (_ $It (&-> $NN $NN)) $succ
                                 (@ (Lm $f (Lm $n (Ap (_ $It $NN) (Nm $1) $f (@ (Suc $n))))))
                                 $m)))
             (Mo ",")))
      "其中" (&= $succ (Lm $x (Suc $x))) ". 它满足" (&= (app (_ $ack $0) $n) (&+ $n $1))
      "以及" (&= (app (_ (Mi "ack") (&+ $m $1)) $n)
                 (app (^ (_ $ack $m) (&+ $n $1)) $1))
      ", 这里" (_ $ack $m) "表示" (Ap $ack (Nm $m)) ". 关键在于迭代是在类型"
      (&-> $NN $NN) "上进行的: 每迭代一步就把一个函数变成另一个函数. Ackermann函数不是原始递归的, "
      "所以T严格地比原始递归算术强.")
   ((Remark)
    "能在T中用闭项定义的" (&-> $NN $NN) "函数, 恰好是Peano算术 (或Heyting算术) "
    "能证明其为全函数的递归函数, 也恰好是可以用小于" $epsilon_0
    "的序数上的超穷递归定义的函数. 参见" (Ref "sec-meta") ".")
   (H2. "强规范化: Tait的方法" #:id "sec-sn")
   (P "本章证明每个可类型化的项都是强规范化的: 不存在从它出发的无穷归约序列. "
      "直接对项归纳行不通, 因为" (Ap $t $u) "归约时可能产生比" $t "和" $u
      "都大的项. Tait的想法是按类型归纳定义一个比" (Q "强规范化") "更强的性质, "
      "让它对应用自动封闭.")
   ((Definition)
    "记" $SN "为强规范化的项的集合. 由于每个项只有有限个一步归约结果, 由König引理, 对"
    (&in $t $SN) ", 从" $t "出发的归约序列的长度有上界; 记最大长度为" (nu $t)
    ". 记" (&abs $t) "为" $t "的大小. 若" $t "不具有" (Lam $x $A $u)
    "的形式, 则称" $t "是" (Em "中性的") ".")
   (P "中性项的意义在于: 把中性项" $t "应用到" $u "上时, " (Ap $t $u)
      "本身不是可约式, 所以" (Ap $t $u) "的一步归约结果只能来自" $t "或" $u
      "内部. 注意" (Rec $u $v $t) "是中性的.")
   ((Definition #:id "def-red")
    (B "[可约性]") " 对每个类型" $A ", 定义" $A "型项的集合" (Red $A) ":"
    (MB (Tab #:attr* '((columnspacing "0.5em")) "right center left"
             (list (Red $NN) $= (setI $t (&in $t $SN)))
             (list (Red (&-> $A $B)) $=
                   (setI $t (: $forall $u (bra0 (&-> (&in $u (Red $A)) (&in (Ap $t $u) (Red $B)))))))))
    (Red $A) "中的项称为" (Em "可约的") ".")
   ((Lemma #:id "lem-cr")
    "对每个类型" $A ":"
    (Ol (Li (B "(CR1)") " 若" (&in $t (Red $A)) ", 则" (&in $t $SN) ".")
        (Li (B "(CR2)") " 若" (&in $t (Red $A)) "且" (&~> $t $t^) ", 则" (&in $t^ (Red $A)) ".")
        (Li (B "(CR3)") " 若" $t "是中性的, 并且对所有满足" (&~> $t $t^) "的" $t^ "都有"
            (&in $t^ (Red $A)) ", 则" (&in $t (Red $A)) ".")))
   ((proof)
    "对" $A "归纳. 对于" (&= $A $NN) ", 三条都直接来自" $SN
    "的定义 (CR3: 一个项的所有一步归约结果都强规范化, 它自己也就强规范化). 设"
    (&= $A (&-> $B $C)) ", 且三条对" $B "和" $C "成立."
    (Ul (Li "CR1: 变量" $x "是中性的且没有归约结果, 由" $B "的CR3, "
            (&in $x (Red $B)) ". 于是" (&in (Ap $t $x) (Red $C)) ", 由" $C "的CR1, "
            (&in (Ap $t $x) $SN) ". 而" $t "的每条归约序列都给出" (Ap $t $x)
            "的一条同样长的归约序列, 所以" (&in $t $SN) ".")
        (Li "CR2: 对" (&in $u (Red $B)) ", " (&~> (Ap $t $u) (Ap $t^ $u)) ", 由" $C
            "的CR2, " (&in (Ap $t^ $u) (Red $C)) ".")
        (Li "CR3: 设" (&in $u (Red $B)) ", 要证" (&in (Ap $t $u) (Red $C))
            ". 由" $B "的CR1, " (&in $u $SN) ", 对" (nu $u) "归纳. 由于" $t "是中性的, "
            (Ap $t $u) "的一步归约结果只有两种: " (Ap $t^ $u) " (其中" (&~> $t $t^)
            "), 按假设" (&in $t^ (Red $A)) ", 所以" (&in (Ap $t^ $u) (Red $C))
            "; 以及" (Ap $t $u^) " (其中" (&~> $u $u^) "), 由CR2, " (&in $u^ (Red $B))
            ", 且" (&< (nu $u^) (nu $u)) ", 由归纳假设" (&in (Ap $t $u^) (Red $C))
            ". " (Ap $t $u) "是中性的 (它不是" $lambda "抽象), 由" $C "的CR3即得.")))
   (P "特别地, 每个变量都是可约的. 在Tait的原文中, 这个角色由每个类型的标准项"
      (_ $theta $tau) "来扮演.")
   ((Lemma #:id "lem-abs")
    "若对所有" (&in $u (Red $A)) "都有" (&in (Sub $t $u $x) (Red $B)) ", 则"
    (&in (Lam $x $A $t) (Red (&-> $A $B))) ".")
   ((proof)
    "取" (&= $u $x) "可知" (&in $t (Red $B)) ", 从而" (&in $t $SN)
    ". 设" (&in $u (Red $A)) ", 对" (&+ (nu $t) (nu $u)) "归纳证明"
    (&in (Ap (@ (Lam $x $A $t)) $u) (Red $B)) ". 这个项是中性的, 它的一步归约结果有三种: "
    (Sub $t $u $x) ", 按假设可约; " (Ap (@ (Lam $x $A $t^)) $u) " (其中" (&~> $t $t^)
    "), 由于" (&~> (Sub $t $w $x) (Sub $t^ $w $x)) ", 由CR2, " $t^
    "也满足引理的假设, 而" (&< (nu $t^) (nu $t)) ", 由归纳假设可约; "
    (Ap (@ (Lam $x $A $t)) $u^) " (其中" (&~> $u $u^) "), 同样由CR2和归纳假设可约. 由CR3即得.")
   ((Lemma #:id "lem-zero-succ")
    (&in $0 (Red $NN)) "; 若" (&in $t (Red $NN)) ", 则" (&in (Suc $t) (Red $NN)) ".")
   ((proof)
    $0 "是规范的. " (Suc $t) "的归约恰好是" $t "的归约前面加上" $Sc
    ", 所以" (&= (nu (Suc $t)) (nu $t)) ".")
   ((Lemma #:id "lem-rec")
    "若" (&in $u (Red $A)) ", " (&in $v (Red (&-> $A $NN $A))) "且" (&in $t (Red $NN))
    ", 则" (&in (Rec $u $v $t) (Red $A)) ".")
   ((proof)
    "对" (tu0 (nu $t) (&abs $t)) "按字典序归纳, 并在其中对" (&+ (nu $u) (nu $v))
    "归纳 (由CR1, 这些量都有定义). " (Rec $u $v $t) "是中性的, 由CR3, 只需证明它的每个一步归约结果都可约:"
    (Ul (Li (Rec $u^ $v $t) "或" (Rec $u $v^ $t) ": 由CR2, " $u^ "和" $v^
            "可约, 且" (&+ (nu $u) (nu $v)) "变小, 由内层归纳假设.")
        (Li (Rec $u $v $t^) ", 其中" (&~> $t $t^) ": " (&< (nu $t^) (nu $t))
            ", 由外层归纳假设.")
        (Li "当" (&= $t $0) "时的" $u ": 按假设可约.")
        (Li "当" (&= $t (Suc $t^)) "时的" (Ap $v (@ (Rec $u $v $t^)) $t^) ": "
            (&= (nu $t^) (nu $t)) "而" (&< (&abs $t^) (&abs $t)) ", 由外层归纳假设"
            (&in (Rec $u $v $t^) (Red $A)) "; 又" (&in $t^ (Red $NN))
            ", 所以由" (Ref "def-red") ", " (Ap $v (@ (Rec $u $v $t^)) $t^)
            "可约.")))
   ((Theorem #:id "thm-adequacy")
    (B "[可约性定理]") " 设" (Jdg (&cm (Ty $x_1 $A_1) $..h (Ty $x_n $A_n)) $t $B)
    ", 且对每个" $i "有" (&in $u_i (Red $A_i)) ". 那么"
    (&in (: $t (bra0 (&cm (&/ $u_1 $x_1) $..h (&/ $u_n $x_n)))) (Red $B)) ".")
   ((proof)
    "对" $t "的类型推导归纳, 把同时代换简记为" (: $t (bra0 (&/ $u* $x*)))
    ". " (Lb "(var)") ": 由假设. " (Lb "(app)") ": 由归纳假设和" (Ref "def-red")
    ". " (Lb "(zero)") ", " (Lb "(succ)") ": 由" (Ref "lem-zero-succ") ". "
    (Lb "(rec)") ": 由" (Ref "lem-rec") ". " (Lb "(abs)") ": "
    (&= $t (Lam $y $C $t_0)) ", 约束变量" $y "可以取得不在" $u* "中自由出现. 那么"
    (&= (: $t (bra0 (&/ $u* $x*))) (Lam $y $C (: $t_0 (bra0 (&/ $u* $x*)))))
    ", 而对" (&in $w (Red $C)) ", "
    (&= (: $t_0 (bra0 (&/ $u* $x*)) (bra0 (&/ $w $y))) (: $t_0 (bra0 (&cm (&/ $u* $x*) (&/ $w $y)))))
    ", 由归纳假设可约. 由" (Ref "lem-abs") "即得.")
   ((Corollary #:id "cor-sn")
    (B "[强规范化]") " 每个可类型化的项都是强规范化的.")
   ((proof)
    "在" (Ref "thm-adequacy") "中取" (&= $u_i $x_i) " (由" (Ref "lem-cr")
    ", 变量是可约的), 得到" (&in $t (Red $B)) ", 再用CR1.")
   (H2. "合流性与规范形式" #:id "sec-cr")
   ((Lemma #:id "lem-wcr")
    (B "[局部合流]") " 若" (&~> $t $t_1) "且" (&~> $t $t_2) ", 则存在" $t_3
    "使得" (&~>* $t_1 $t_3) "且" (&~>* $t_2 $t_3) ".")
   ((proof)
    "对" $t "归纳. 两次归约发生在互不重叠的位置时, 依次做另一步即可. "
    "三条规则的左边互不重叠, 剩下的情形是一次归约发生在某个可约式的内部. "
    "这时用到两个代换性质: 若" (&~> $t $t^) ", 则" (&~> (Sub $t $u $x) (Sub $t^ $u $x))
    "; 若" (&~> $u $u^) ", 则" (&~>* (Sub $t $u $x) (Sub $t $u^ $x))
    ". 例如对 (RS), 若归约发生在" $t "内部, " (&~> $t $t^) ", 则"
    (Ap $v (@ (Rec $u $v $t)) $t) "经过两步归约到达" (Ap $v (@ (Rec $u $v $t^)) $t^)
    ", 而" (Rec $u $v (Suc $t^)) "一步归约也到达这个项.")
   ((Theorem #:id "thm-cr")
    (B "[合流性]") " 对可类型化的项, 若" (&~>* $t $t_1) "且" (&~>* $t $t_2)
    ", 则存在" $t_3 "使得" (&~>* $t_1 $t_3) "且" (&~>* $t_2 $t_3) ".")
   ((proof)
    "由" (Ref "cor-sn") "和" (Ref "lem-wcr") ", 用Newman引理: "
    "强规范化的局部合流关系是合流的. (不用强规范化也能证明合流性, 例如用Tait和Martin-Löf的平行归约.)")
   ((Corollary)
    "每个可类型化的项" $t "都恰有一个规范形式, 记为" (app (Mi "nf") $t) "; 并且"
    (&equiv $t $u) "当且仅当" (&= (app (Mi "nf") $t) (app (Mi "nf") $u)) ". "
    "因此定义相等是可判定的: 只需把两边都归约到规范形式再比较.")
   ((Theorem #:id "thm-canonical")
    (B "[典范形式]") " 类型为" $NN "的闭规范项都是数码" (Nm $n) ".")
   ((proof)
    "对项的大小归纳. 设" $t "是闭的, 规范的, 类型为" $NN ". " $t "不是" $lambda
    "抽象 (类型不对), 也不是变量 (它是闭的). 若" (&= $t $0) ", 结论成立; 若"
    (&= $t (Suc $t^)) ", 由归纳假设" $t^ "是数码, 结论成立. 剩下的情形是" (&= $t (Ap $h $t_1 $..h $t_k))
    ", 其中" (&>= $k $0) ", 而" $h "是" $lambda "抽象或" (Rec $u $v $s)
    " (" $h "不能是" $0 "或" (Suc $s) ", 因为它们的类型是" $NN
    ", 不能被应用; 当" (&= $k $0) "时" $h "就是" $t "本身). 若" $h "是" $lambda "抽象, 则"
    (&>= $k $1) ", " (Ap $h $t_1) "是 (" $beta ") 可约式, 矛盾. 若" (&= $h (Rec $u $v $s))
    ", 则" $s "是类型为" $NN "的闭规范项, 而且比" $t "小, 由归纳假设它是" $0 "或"
    (Suc $s^) ", 于是" $h "是 (R0) 或 (RS) 可约式, 矛盾.")
   (P "结合以上结果: 每个闭项" (Ty $t (&-> $NN $NN)) "都定义了一个全的可计算函数"
      (&\|-> $n $m) ", 其中" (&= (Nm $m) (app (Mi "nf") (Ap $t (Nm $n)))) ".")
   (H2. "系统T在证明论中的位置" #:id "sec-meta")
   (P "下面这些事实是T之所以重要的原因, 这里只陈述, 不证明; 详见Avigad和Feferman的综述.")
   (Ul
    (Li (B "Dialectica解释.") " Gödel把Heyting算术HA的每个公式" $A "翻译成形如"
        (: $exists $x $forall $y (appl (_ $A (Mi "D")) $x $y))
        "的公式, 其中" (_ $A (Mi "D")) "无量词, " $x ", " $y
        "是有穷类型的变量串. 若HA证明了" $A ", 则可以找到T的闭项" $s ", 使得"
        (appl (_ $A (Mi "D")) $s $y) "在T的无量词部分中可证. "
        "因此HA的一致性归结为T的一致性.")
    (Li (B "强度.") " 由此可以证明: T可定义的" (&-> $NN $NN)
        "函数恰好是Peano算术可证全的递归函数, 即可以用小于" $epsilon_0
        "的序数上的超穷递归定义的函数.")
    (Li (B "规范化定理不能在算术中证明.") " " (Ref "cor-sn")
        "作为一个整体的命题蕴涵Peano算术的一致性, 因而不能在Peano算术中证明. "
        "原因在于" (Ref "def-red") "中的" (Red $A) "随" $A "的复杂度增加而需要越来越多的量词交替, "
        "谓词" (Q (&in $t (Red $A))) "作为" $A "和" $t "的二元谓词不是算术的.")
    (Li (B "但每个具体的项可以.") " 对每个固定的类型, " (Red $A)
        "是一个算术公式; 因此对每个具体的项" $t ", " (Q $t "是强规范化的")
        "都能在算术中证明. 这就是Tait原文中命题VI的意思, Girard在书评中也指出了这一点.")
    (Li (B "对角线论证.") " 令" (appl (Mi "eval") $n $m)
        "为第" $n "个类型为" (&-> $NN $NN) "的闭项作用于" (Nm $m)
        "所得的数码的值. 由" (Ref "cor-sn") "和" (Ref "thm-canonical") ", "
        (&\|-> $n (&+ (appl (Mi "eval") $n $n) $1))
        "是全的可计算函数, 但它与每个T可定义的函数都至少在一点上不同, 所以不能在T中定义. "
        "也就是说, T不能定义它自己的求值器."))
   (H2. "与Tait原文的对照" #:id "sec-tait")
   (P "下表把Tait原文中的概念与本文的现代写法对应起来.")
   (CTable
    #:attr* '((border "1") (cellpadding "6") (style "margin: auto; border-collapse: collapse"))
    (HRow "Tait (1967)" "现代写法")
    (Row (Span "类型" (tu0 $sigma $tau) ", 1, 2") (Span (&-> $sigma $tau) ", " (&-> $NN $NN) ", " (&-> (@ (&-> $NN $NN)) $NN)))
    (Row (Span "组合子" $P ", " $K ", 用它们定义" (: $lambda $b $d* $t)) (Span "原生的" $lambda "抽象"))
    (Row (Span "常项" $R ", 转换规则" (Ap $R $r $s $0) $=> $r ", 等等") (Span "项构造" (Rec $u $v $t) ", 规则 (R0), (RS) 完全相同"))
    (Row (Span "严格转换: 限制归约的顺序") (Span "任意位置的归约" $~>))
    (Row (Span "每个可转换项有" $alpha "规范形式 (III), 且唯一 (II)") (Span "强规范化 (" (Ref "cor-sn") ") 与合流性 (" (Ref "thm-cr") ")"))
    (Row (Span "可转换性谓词" (appl (_ $C $tau) $alpha $x)) (Span "可约性" (Red $A)))
    (Row (Span "对扩张的单调性" (&supe $beta $alpha)) (Span "不需要 (没有自由的1变量)"))
    (Row (Span "标准项" (_ $theta $tau)) (Span "变量 (CR3保证变量可约)"))
    (Row (Span "弱定义相等: 相同的" $alpha "规范形式") (Span $equiv ": 相同的规范形式"))
    (Row (Span "命题VI: 每个常项可转换, 在" (_ $U $0) "中逐个证明") (Span (Ref "lem-zero-succ") ", " (Ref "lem-rec") ", 在元理论中一次证明"))
    (Row (Span "命题V: " (&disj (&= $s $t) (&neg (&= $s $t))) "成立") (Span "定义相等可判定"))
    (Row (Span "第3章: 杆递归" $B ", 用杆归纳证明可转换") (Span "超出系统T, 属于Spector的扩张")))
   (P "两者最大的区别在于目的. Tait不只要证明规范化, 还要在" (_ $U $0)
      " (Heyting算术) 中为每个类型分别形式化这个证明, 从而把T解释进算术并得到保守扩张; "
      "因此他要用Gödel编号把项和归约算术化, 并为" (_ $T $1)
      "引入对自由1变量的指派" $alpha ". 本文只在通常的数学元理论中证明规范化, 这些包袱就都不需要了. "
      "另外, Tait通过限制归约顺序得到的是" (Q "每个项都能归约到唯一的规范形式")
      ", 相当于弱规范化加上唯一性; 本文证明的强规范化 (任意归约顺序都终止) 则是后来才成为标准写法的.")
   (H2 "参考文献")
   (Ul
    (Li "K. Gödel, " (I "Über eine bisher noch nicht benützte Erweiterung des finiten Standpunktes")
        ", Dialectica, vol. 12 (1958), pp. 280-287.")
    (Li "W. W. Tait, " (I "Intensional interpretations of functionals of finite type I")
        ", The Journal of Symbolic Logic, vol. 32 (1967), pp. 198-212. 中译: "
        (Href "intensional_functionals.html" "有穷类型泛函的内涵解释 I") ".")
    (Li "J.-Y. Girard, Y. Lafont, P. Taylor, " (I "Proofs and Types")
        ", Cambridge University Press, 1989, 第6章与第7章.")
    (Li "J. Avigad, S. Feferman, " (I "Gödel's functional (\"Dialectica\") interpretation")
        ", in S. Buss (ed.), Handbook of Proof Theory, Elsevier, 1998, pp. 337-405.")
    (Li "R. Harper, " (I "Practical Foundations for Programming Languages")
        ", 2nd ed., Cambridge University Press, 2016, 第9章."))
   ))
