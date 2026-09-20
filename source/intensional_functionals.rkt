#lang racket
(provide intensional_functionals.html)
(require SMathML)
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (Cites . x*)
  (define (link n)
    (keyword-apply A '(#:attr*) `(((href ,(format "#ref~a" n)))) (list (number->string n))))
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
(define (Tab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define (Lines . x*)
  (apply Tab "center" (map list x*)))
(define (Pair . x*)
  (MB (apply (&split 8) x*)))
(define-entry*
  (claim "proposition" "~a."))
(define (Case n) (I (format "情形~a." n)))
(define $comma (Mo ","))
(define $period (Mo "."))
(define $semi (Mo ";"))
;types and terms
(define (Ty . x*) (apply tu0 x*))
(define (Ap . x*) (apply : x*))
(define (Lam b x) (: $lambda b $d* x))
(define (Sq s . t*) (ang0 (&\; s (apply &cm t*))))
(define (Seq . x*) (ang0 (apply &cm x*)))
(define $nil (: $la0 $ra0))
(define $cat (Mo "&#8994;"))
(define (St x) (^ x (Mo "*")))
(define (St_ x i) (_^ x i (Mo "*")))
(define $s* (St $s))
(define $t* (St $t))
(define (Num n) (^ $S n))
(define $S^m+1 (Num (&+ $m $1)))
(define $z_p-1 (_ $z (&- $p $1)))
(define $Phi_tau (_ Φ $tau))
(define $theta_st (_ $theta (Ty $sigma $tau)))
(define $alpha^_j (_prime $alpha $j))
(define $a_1^s (_^ $a $1 $sigma_1))
(define $a_k^s (_^ $a $k $sigma_k))
(define $a_m^s (_^ $a $m $sigma_m))
(define $theta_sj (_ $theta $sigma_j))
(define $theta_si (_ $theta $sigma_i))
(define $d_m+1 (_ $d (&+ $m $1)))
(define $beta_m+1 (_ $beta (&+ $m $1)))
(define $abs-a (&abs $alpha))
(define $abs-a^ (&abs $alpha^))
(define $abs-b (&abs $beta))
(define $r_1^ (_prime $r $1))
(define $r_n^ (_prime $r $n))
;systems
(define $T_0^ (_prime $T $0))
(define $T_1^ (_prime $T $1))
(define $T_i^ (_prime $T $i))
(define (Bf s) (Mi s #:attr* '((mathvariant "bold"))))
(define $AC00 (_ (Bf "AC") (Mn "00")))
(define $BI (Bf "BI"))
(define $Typ (Mi "T" #:attr* '((mathvariant "normal"))))
;relations
(define $=>> (Mo "&#8667;"))
(define $sred (Mo "&#10980;"))
(define $red (Mo "&#10981;"))
(define $=>_a (_ $=> $alpha))
(define $=>>_a (_ $=>> $alpha))
(define $sred_a (_ $sred $alpha))
(define $sred_b (_ $sred $beta))
(define $red_a (_ $red $alpha))
(define $red_b (_ $red $beta))
(define $nge (Mo "&nge;"))
(define-infix*
  (&=>_a $=>_a)
  (&=>>_a $=>>_a)
  (&sred $sred)
  (&sred_a $sred_a)
  (&sred_b $sred_b)
  (&red $red)
  (&red_a $red_a)
  (&red_b $red_b)
  (&cat $cat)
  (&nge $nge))
;logic
(define (Fa x . b*) (apply : $forall x b*))
(define (Ex x . b*) (apply : $exists x b*))
(define (Fa>= b a . b*) (apply Fa (&supe b a) b*))
(define (Ex>= b a . b*) (apply Ex (&supe b a) b*))
(define (Pf . x*) (apply : $vdash x*))
(define (Neq s t) (&neg (&= s t)))
(define (Pl x) (^ x $+))
(define $A+ (Pl $A))
(define (Pred X sub sup)
  (cond
    ((and sub sup) (_^ X sub sup))
    (sub (_ X sub))
    (sup (^ X sup))
    (else X)))
(define ((pred X) sub sup . a*) (apply appl (Pred X sub sup) a*))
(define Cp (pred $C))
(define Mp (pred $M))
(define Ep (pred $E))
(define (Ci t . a*) (apply Cp t $i a*))
(define (Ei t . a*) (apply Ep t $i a*))
(define (Mi^ t . a*) (apply Mp t $i a*))
(define (Ai . a*) (apply appl $A^i a*))
(define (Bi . a*) (apply appl $B^i a*))
(define (Di . a*) (apply appl $D^i a*))
(define (A1 . a*) (apply appl (^ $A $1) a*))
(define (G1 . a*) (apply appl $G^1 a*))
(define (Fi-conj from to f)
  (Conj (&= $j from) to f))
(define $x1..xk (&cm $x_1 $..h $x_k))
(define $Cx_j (Ci $sigma_j $alpha $x_j))
(define $Cbx_j (Ci $sigma_j $beta $x_j))
(define $F^i (^ $F $i))
(define $a1..am (Seq $alpha_1 $..h $alpha_m))
(define $Sx1..Sxk (&cm (Num $x_1) $..h (Num $x_k)))
(define $d1..dm (&cm $d_1 $..h $d_m))
(define intensional_functionals.html
  (TnTmPrelude
   #:title "有穷类型泛函的内涵解释 I"
   #:css "styles.css"
   (H1. "有穷类型泛函的内涵解释 I")
   (P "W. W. Tait (Stanford University). 原文标题为"
      (Q "Intensional Interpretations of Functionals of Finite Type I")
      ", 载于The Journal of Symbolic Logic, 第32卷第2期 (1967年6月), 第198-212页; "
      "1966年6月3日收稿. "
      "{原注: 本文所报告的工作部分得到了NSF资助 (编号GS 4926) 的支持.}")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("functional of finite type (f.t.)" "有穷类型 (f.t.) 泛函")
     ("intensional / extensional" "内涵的 / 外延的")
     ("bar recursion / bar induction" "杆递归 / 杆归纳")
     ("unsecured sequence" "未受保障的序列")
     ("infinitely proceeding sequence (i.p.s.)" "无穷进行序列 (i.p.s.)")
     ("impredicative primitive recursive (i.p.r.)" "非直谓原始递归的 (i.p.r.)")
     ("reckonable (berechenbar)" "可计算的")
     ("conversion rule / convertible" "转换规则 / 可转换的")
     ("directly / strictly convertible" "直接可转换的 / 严格可转换的")
     ("reduction / reduct" "归约 / 归约结果")
     ("normal form (n.f.)" "规范形式")
     ("definitional equality" "定义相等")
     ("conservative extension" "保守扩张")
     ("numeral" "数码")
     ("projection / application / iteration" "投影 / 应用 / 迭代")
     ("explicit definition" "显式定义")
     ("assignment / component" "指派 / 分量")
     ("cover" "覆盖")
     ("single-valued" "单值的")
     ("prime formula" "素公式")
     ("effective operation" "能行运算")
     ("modulus of continuity" "连续模")
     ("detachment" "分离规则")
     ("sequence number" "序列数")
     ("dummy symbol" "哑符号")
     ("hereditarily computable" "遗传可计算的")
     ("hereditarily recursive operation (HRO)" "遗传递归运算 (HRO)")
     ("local reflection principle" "局部反射原理")
     ("type-free calculus / cut-elimination" "无类型演算 / 切消"))
    'align "center")
   (H2 "译者说明")
   (P "原文用" $Conj "和" $Disj "表示全称量词和存在量词, 本译文改用"
      $forall "和" $exists ", 而把" $Conj "留给多个公式的合取. "
      "原文的转换与严格转换用两个形状相近的双线箭头表示, 扫描件中难以分辨, 本译文分别记作"
      $=> "和" $=>> ". 归约与严格归约沿用原文的" $red "和" $sred ".")
   (H2. "引言")
   (P $T_0 "将表示Gödel的有穷类型 (f.t.) 泛函理论" $Typ " " (Cites 3)
      ", 再对每个有穷类型添加直觉主义的量化. "
      $T_1 "将表示" $T_0 "加上0型杆递归定义, 杆归纳公理模式以及选择模式"
      (Pair $AC00 (: (&-> (Fa $x (Ex $y (appl $A $x $y)))
                          (Ex $alpha (Fa $x (appl $A $x (app $alpha $x)))))
                     $period))
      "这些系统的精确描述在下面的" (Ref "sec-interpretation")
      "中给出. 本文的主要结果是" $T_0 "在直觉主义算术" $U_0 "中的解释, 以及"
      $T_1 "在直觉主义分析" $U_1 "中的解释. "
      $U_1 "是" $U_0 "加上对" (Ty $0 $0) "型泛函的量化, 以及公理模式"
      $AC00 "和杆归纳. 这些解释确立了" $T_i "是" $U_i "的保守扩张 (对于"
      (&= $i $0) "和1). 若从" $T_1 "和" $U_1 "中去掉" $AC00
      ", 则" $T_1 "在" $U_1 "中的解释依然有效, 但" $T_1 "是否是" $U_1
      "的保守扩张就是一个公开问题了. (实际上, 为了得到保守扩张的结果, 我们只需要对无量词的"
      (appl $A $x $y) "使用" $AC00 ".)")
   (P $T_i "的素公式是同一 (任意) 有穷类型的项之间的等式" (&= $s $t)
      ". 在" $U_i "中解释" $T_i "的困难源于这样一个事实: 即使对于非数值类型的等式, "
      (&disj (&= $s $t) (Neq $s $t)) "也是" $T_i "的公理, 因此" $=
      "不能简单地解释为外延相等. Gödel自己对" (&= $s $t)
      "的解释是这样的: 项表示" (Em "可计算的") " (" (I "berechenbaren")
      ") 泛函, 其中0型的可计算泛函是自然数, 而" (Ty $sigma $tau)
      "型的可计算泛函是这样一些运算: 我们能构造性地证明, 当它们作用于"
      $sigma "型的可计算泛函时, 唯一地产生" $tau "型的可计算泛函. "
      (&= $s $t) "意味着" $s "和" $t "表示" (Em "定义相等") "的可计算项. "
      "由于缺乏关于运算可以借以引入的定义种类的一般构想, 定义相等的概念对我来说并不很清楚. "
      "但是, 如果像" $T_i "的情形那样, 我们可以把运算" $phi "看作是由转换规则"
      (MB (&=> (Ap $phi $t_1 $..h $t_n) (appl $s $t_1 $..h $t_n)) ",")
      "引入的, 那么定义相等就有了清楚的含义: 如果" $s "和" $t
      "能借助一系列转换规则的应用归约为一个共同的项, 那么它们就是"
      (Em "定义相等") "的. 当然, 只有当我们固定了一个确定的运算集合及其转换规则时, "
      "这个概念才有意义. 如果我们把可计算性的概念相对化到这些运算上, 就得到了"
      (Em "可转换") "项的概念: 一个0型的项是可转换的, 如果它借助转换规则归约为唯一的数码. "
      "一个" (Ty $sigma $tau) "型的项" $r "是可转换的, 如果对于每个可转换的"
      $sigma "项" $s ", " (Ap $r $s) "都是可转换的" $tau "项. "
      "假设转换规则的集合是原始递归的, 那么对于每个固定的" $tau
      ", 是可转换" $tau "项这一概念可以在" $U_0 "中表达. 把" $T_0 "中"
      $tau "型的项解释为可转换" $tau "项, 并把" (&= $s $t)
      "解释为 (相对化意义下的) 定义相等, 就在" $U_0 "中解释了" $T_0
      ". 实施这一解释的主要问题在于证明: 首先, " $T_0 "的每个原始运算都能在"
      $U_0 "中被证明是可转换的; 其次, 从" $s "和" $t "可转换的假设出发, 我们能在"
      $U_0 "中证明它们要么定义相等, 要么不定义相等. 实际上, 我们在这一解释中稍微作了点弊. "
      "也就是说, 我们没有允许把转换规则的任意应用序列都作为归约, "
      "而是对它们的应用顺序加了限制. 这使我们能够非常简单地确立上述事实.")
   (P $T_1 "在" $U_1 "中的解释只是把上面为" $T_0
      "描述的想法稍微复杂化了一点. 令1和2分别是类型" (Ty $0 $0) "和"
      (Ty $1 $0) "的缩写. 杆递归模式引入某些" (Ty $2 $tau) "型的泛函" $phi
      ", 使得对于2型的泛函" $psi ", " (Ap $phi $psi) "是通过在" $psi
      "的未受保障的序列上递归来定义的. 因此, " $psi
      "必须产生一个值, 不只是对所有1型的可计算泛函 (构造性函数), 而是对所有自然数的"
      (Em "无穷进行序列") " (i.p.s.). 实际上, 在缺乏任何关于所有构造性函数之全体的论题 "
      "(例如Church论题) 的情况下, 很难看出怎样才能证明" $psi
      "对构造性函数有定义, 而不至于更进一步地证明它对所有i.p.s.都有定义. "
      "但如果我们把可计算性的概念相对化到" $T_1
      "的运算, 这一说法就不再适用了: 存在这样的运算" $psi
      ", 它们对这种相对化意义下的所有可计算泛函都有定义, 事实上对所有递归函数都有定义, "
      "但并非对所有i.p.s.都有定义. 此外, 我们可以选取这样的" $psi "使得"
      (Ap $phi $psi) "不是由杆递归定义的. 因此, 对于" $T_1
      ", 我们必须以某种方式把所有i.p.s.都视为可转换的1项. "
      "为了让项保持为具体的对象, 我们可以这样做: 我们可以考虑含有1型变量的项. "
      "相对于把一个i.p.s. " $beta "作为1变量" $d "的值的指派, 我们可以引入进一步的转换规则"
      (MB (&=> (Ap $d $S^n) (Num (app $beta $n))) ",")
      "其中" $S^n "表示" $n "的数码. 令" $alpha "表示把值"
      (&cm $alpha_1 $..h $alpha_k) "指派给互不相同的1变量"
      (&cm $d_1 $..h $d_k) "的一个指派. 那么一个项的" $alpha
      "归约就是一系列转换规则的应用, 其中包括对应于" $d_i "的值" $alpha_i
      " (" (&= $i (&cm $1 $..h $k)) ") 的那些规则. 一个0型的项是"
      (Em $alpha "可转换") "的, 如果它的所有变量都被" $alpha "指派了值, 并且它"
      $alpha "归约为唯一的数码. 一个" (Ty $sigma $tau) "项" $r "是" $alpha
      "可转换的, 如果对于指派" $alpha "到可能更多的1变量上的每个扩张" $beta
      ", 以及每个" $beta "可转换的" $sigma "项" $s ", " (Ap $r $s) "都是"
      $beta "可转换的. 注意, 若" $s "是一个" $alpha "可转换的" (Ty $1 $tau)
      "项, 而" $d "是一个未被" $alpha "指派值的1变量, 则对于" $alpha "到"
      $d "上的每个扩张" $beta ", " (Ap $s $d) "都是" $beta "可转换的 (因而若"
      (&= $tau $0) ", 它就" $beta "归约为唯一的数码). 也就是说, 一个" $alpha
      "可转换的" (Ty $1 $tau) "项是" (Q "对所有i.p.s.都有定义的")
      ", 这正是杆递归要成立所需的性质 (对于" (&= $tau $0) "). 项" $s "和"
      $t "是" (Em $alpha "定义相等") "的, 如果它们" $alpha
      "归约为同一个项. 相对于对自由1变量的值的指派" $alpha ", " $T_1
      "的项将被解释为表示" $alpha "可转换项, 而" (&= $s $t) "将被解释为"
      $alpha "定义相等. 同样, 这一解释的关键在于证明: " $T_1
      "的每个原始运算都能在" $U_1 "中被证明是" $alpha "可转换的 (对所有"
      $alpha "), 并且从" $s "和" $t "的" $alpha "可转换性出发, 我们能在" $U_1
      "中证明" $s "和" $t "要么" $alpha "定义相等, 要么不" $alpha "定义相等. "
      "实际上, 在这些证明中, 只有在证明杆递归是" $alpha
      "可转换的时候才会用到杆归纳. 除此之外, 这些证明都是在通过添加对i.p.s.的量化而得到的"
      $U_0 "的保守扩张中进行的. (为方便起见, 我们也用" $U_0 "来表示这个扩张本身.)")
   (P "令" $T_i^ "是这样得到的结果: 把" $T_i
      "的素公式限制为数值等式, 并把" $T_i
      "中关于高类型的相等公理 (它们已无法表述) 替换为外延性规则"
      (MB (&rule (&= (Ap $s $a_1 $..h $a_n) (Ap $t $a_1 $..h $a_n))
                 (&-> (app $A $s) (app $A $t))) ",")
      "其中" $a_i "是选取的互不相同的新变量, 使得前提是一个数值等式. "
      "如果我们把变量解释为取遍外延泛函, 这些系统就是构造性地有效的, 因为" $T_i
      "的常项泛函都是外延的. (我们使用的是Spector " (Cites 9)
      " 中引入的杆递归的外延形式. 当然, Brouwer对在2型泛函" $psi
      "的未受保障的序列上的递归的证成 " (Cites 1) " 是内涵的, 因为它基于对"
      $psi "的定义的可能形式的分析.) 另一方面, 如果我们添加非外延的泛函, 例如"
      (Ty $2 $1 $0) "型的连续模" $phi ", 它满足"
      (MB (&-> (Fa $x (@ (&-> (&< $x (Ap $phi $s $t)) (&= (Ap $t $x) (Ap $u $x)))))
               (&= (Ap $s $t) (Ap $s $u))) ",")
      "其中" $s "是2型的, " $t "和" $u "是1型的, 那么" $T_i^
      "就变得无效了. Kreisel在 " (Cites 8) " 中表明, 把" $T_0^ "的项解释为 "
      (Cites 7) " 意义下的 (外延的) 能行运算, 并把每个关于能行运算的公式改写为关于它们的Gödel数的算术公式, 就可以在"
      $U_0 "中解释" $T_0^ ". 这一解释对" $T_0
      "不适用, 因为能行运算之间的相等是外延地解释的, 所以"
      (&disj (&= $s $t) (Neq $s $t)) " (对于类型不为0的" $s "和"
      $t ") 的算术翻译不是" $U_0 "的定理. (Kreisel " (Cites 7) ", " (Cites 8)
      " 和Spector " (Cites 9) " 没有区分" $T_i "和" $T_i^
      ", 但在每种情形下都很清楚, 他们指的是" $T_i^
      ".) 能否为能行运算引入一个合适的定义相等概念, 这是一个公开问题. "
      "(这个概念应当是可判定的, 也就是说, 从" $phi "和" $psi
      "是能行运算的证明出发, 我们应当能判定" (&= $phi $psi)
      ".) 这个问题并不完全直接, 因为定义相等的概念应当伴随着能行运算的重新定义: "
      "也就是说, 在能行运算" $phi "所满足的条件"
      (&-> (&= $a $b) (&= (Ap $phi $a) (Ap $phi $b))) "中, " $=
      "应当被解释为定义相等. 我认为这是一个有趣的问题, "
      "因为Gödel的定义相等概念是否与Church论题相容这个问题就取决于它; "
      "但我们在这里不讨论它. 利用有穷类型连续泛函的理论 " (Cites 7) ", " (Cites 10)
      ", 可以在" $U_1 "中解释" $T_1^ ". 其细节在 " (Cites 10)
      " 中给出. 此外, " $alpha "能行运算的概念 (类比于" $alpha
      "可转换性) 很可能就足以给出这样一个解释. 当然, 能行运算本身并不满足杆递归. "
      "无论如何, 这些解释对" $T_1 "都不适用, 因为目前还不知道定义相等的合适定义.")
   (P "我非常感谢William Howard, 我曾与他多次讨论这些解释, "
      "他在本文的一个较早版本中发现了一个严重的错误. "
      "这个错误影响了对0型杆递归的处理, 也影响了对有穷类型杆递归的类似处理. "
      "后一处理所需的修改十分彻底, 以至于我决定在本文的第II部分中单独发表它. "
      "无论如何, 它与这里所呈现的内容的区别在于: "
      "对有穷类型杆递归的解释 (就目前所知) 不是直觉主义有效的.")
   (H2. "有穷类型的可转换项")
   (P "我们只考虑如下归纳定义的有穷类型: 0是有穷类型; 若" $sigma "和" $tau
      "是有穷类型, 则" (Ty $sigma $tau) "也是. 对于" (&>= $n $2) ", 令"
      (MB (&= (Ty $tau_1 $..h $tau_n (_ $tau (&+ $n $1)))
              (: (Ty $tau_1 $..h (: (Ty $tau_n (_ $tau (&+ $n $1))) $..h))))
          ".")
      "(向右结合). 每个有穷类型都唯一地具有形式" (Ty $tau_1 $..h $tau_n $0)
      ", 其中" (&>= $n $0) ", 只要我们把" (Ty $0) "等同于类型0. "
      (&cm $tau_1 $..h $tau_n) "型的" $n "个变元的" $tau
      "值泛函, 可以按一种众所周知的方式等同于" (Ty $tau_1 $..h $tau_n $tau)
      "型的泛函; 所以我们把类型限制为0和" (Ty $sigma $tau)
      "这两种形式并不真正损失表达力. 对于每个" $tau ", 我们假定给定了无穷多个"
      $tau "变量, 并用" (&cm $a^tau (^ $b $tau) (^ $c $tau) (_^ $a $1 $tau))
      "等表示它们. 当类型无关紧要或已被固定时, 类型上标可以省略. "
      "给定一集常项, 每个常项都具有特定的有穷类型, " (Em $tau "项")
      "的概念由下面归纳地定义: 每个" $tau "变量和" $tau "常项 (即" $tau
      "型的常项) 都是" $tau "项; 若" $s "是" (Ty $sigma $tau) "项, " $t "是"
      $sigma "项, 则" (@ (Ap $s $t)) "是" $tau "项. 对于" (&>= $n $2) ", 项"
      (@ (Ap $..h (@ (Ap $t_1 $t_2)) $..h $t_n)) "将记作"
      (Ap $t_1 $t_2 $..h $t_n) " (向左结合). 因此, 若" $t "是"
      (Ty $tau_1 $..h $tau_n $tau) "项, 而对" (&= $i (&cm $1 $..h $n)) ", "
      $t_i "是" $tau_i "项, 则" (Ap $t $t_1 $..h $t_n) "是" $tau "项. "
      $tau "项将记作" (&cm $r^tau $s^tau $t^tau) "等 (可能带有下标). "
      "同样, 在不致引起混淆时, 类型上标可以省略.")
   (P "我们假定常项包括下列各项: " $0 " (" (Em "零") "); " $S " ("
      (Em "后继") "); 对每个" $sigma "和" $tau ", 一个" (Ty $sigma $tau $sigma)
      "型的常项" $P " (" (Em "投影") "); 对每个" $rho ", " $sigma "和" $tau
      ", 一个" (Ty (Ty $tau $sigma $rho) (Ty $tau $sigma) $tau $rho) "型的常项"
      $K " (" (Em "应用") "); 以及对每个" $tau ", 一个"
      (Ty $tau (Ty $tau $0 $tau) $0 $tau) "型的常项" $R " (" (Em "迭代")
      "). 与" $P ", " $K "和" $R "相对应的是下面的" (Em "转换规则") ":"
      (MB (Tab #:attr* '((columnspacing "3em")) "left"
               (list (: (&=> (Ap $P $s $t) $s) $comma)
                     (: (&=> (Ap $K $r $s $t) (Ap $r $t (@ (Ap $s $t)))) $comma))
               (list (: (&=> (Ap $R $r $s $0) $r) $comma)
                     (: (&=> (Ap $R $r $s (@ (Ap $S $t))) (Ap $s (@ (Ap $R $r $s $t)) $t))
                        $period))))
      "在每种情形下, " $r ", " $s "和" $t "都假定具有适当的类型. 0, " $S
      ", 投影, 应用和迭代被称为" (Em "非直谓原始递归") " (i.p.r.) 常项; "
      "所有常项都是i.p.r.的项也称为i.p.r.的. 术语" (Q "非直谓")
      "用来把i.p.r.项所表示的泛函与Kleene " (Cites 6)
      " 意义下的原始递归泛函区分开来, 后者的原始递归定义不涉及类型高于被定义泛函之类型的泛函.")
   (P "不是i.p.r.的常项" $phi "被假定具有不为0的类型, 并且恰好有一条形如"
      (MB (&=> (Ap $phi $t_1 $..h $t_n) (appl $s $t_1 $..h $t_n)) ",")
      "的转换规则与之相关联, 其中" (&> $n $0) ", 而" (appl $s $a_1 $..h $a_n)
      "是由" (&cm $a_1 $..h $a_n) "和常项构造起来的项. 条件" (&> $n $0)
      "是一种便利, 用来保证没有常项可以转换为另一个项. " $phi
      "至多有一条转换规则这一条件比所需的更强. 我们真正需要的只是转换是"
      (Em "单值的") ", 即对每个" $r ", 至多有一个" $s "使得" (&=> $r $s)
      ". 例如, 项" (Ap $R $r $s $t) "满足这一点, 尽管" $R
      "有两条转换规则. 一个项" $r "称为" (Em "直接可转换的") ", 如果对某个"
      $s "有" (&=> $r $s) ". 我们假定转换" (&=> $r $s)
      "的集合在项的标准Gödel编号下是原始递归的.")
   (P (Em "数码") "是: " (&= $S^0 $0) ", " (&= $S^1 (Ap $S $S^0)) ", "
      (&= $S^2 (Ap $S $S^1)) ", 等等.")
   (P "令" (&cm $d_1 $d_2 $d_3 $..h) "是所有1变量的一个固定枚举. 一个i.p.s. "
      $alpha "的第" $i "个" (Em "分量") $alpha_i "由"
      (MB (&= (app $alpha $x) (prod (&= $i $0) $inf (^ $p_i (app $alpha_i $x)))))
      "定义, 其中" (&cm $p_0 $p_1 $..h) "是素数的递增序列. 令"
      (&= $abs-a (app $alpha_0 $0)) ". 我们把" $alpha "看作分别把值"
      (&cm $alpha_1 $..h (_ $alpha $abs-a)) "指派给变量"
      (&cm $d_1 $..h (_ $d $abs-a)) "的一个指派. 相应地, 对每个" $alpha ", 有"
      (Em $alpha "转换规则")
      (MB ((&split 6) (&=>_a (Ap $d_j $S^n) (Num (app $alpha_j $n)))
                      (@ (&<= $j $abs-a))) ".")
      "对于给定的" $alpha ", 这也是单值的. 若" (&=> $r $s) ", 我们也写作"
      (&=>_a $r $s) ", 尽管该转换并不依赖于" $alpha ". " $r "称为"
      (Em "直接" $alpha "可转换的") ", 如果对某个" $s "有" (&=>_a $r $s) ". "
      $r "处于" (Em $alpha "规范形式") " (" $alpha "-n.f.), 如果它不含直接"
      $alpha "可转换的部分, 即不含直接可转换的部分, 也不含满足" (&<= $j $abs-a)
      "的部分" (Ap $d_j $S^n) ". 若" (&=>_a $r $s) ", 则" $r "唯一地具有形式"
      (Ap $t $u) ". 若" $t "和" $u "都处于" $alpha "规范形式, 我们就写作"
      (&=>>_a $r $s) " (" $r (Em "严格") $alpha "可转换为" $s "). 令"
      (&= $r (&cm $r_0 $r_1 $..h $r_n) $s) "是一个" $tau "项的序列, "
      (&>= $n $0) ", 使得对于" (&= $i (&cm $0 $..h (&- $n $1))) ", "
      (_ $r (&+ $i $1)) "是通过把" $r_i "的一个部分" $t "替换为" $u "而从"
      $r_i "得到的, 其中" (&=>_a $t $u) " (" (&=>>_a $t $u) "). 那么"
      (&cm $r_0 $..h $r_n) "称为" $r "到" $s "的一个" (Em "(严格)" $alpha "归约")
      ", " $s "称为" $r "的一个" (Em "(严格)" $alpha "归约结果") ", 我们写作"
      (&red_a $r $s) " (" (&sred_a $r $s) "). " (&red $r $s) " (" (&sred $r $s)
      ") 意味着对某个 (即所有) 满足" (&= $abs-a $0) "的" $alpha ", "
      (&red_a $r $s) " (" (&sred_a $r $s) ").")
   (P $U_0 "将表示添加了用原始递归定义函数以及对i.p.s. (一元函数) 的量化的直觉主义算术. "
      "这显然是算术的保守扩张.")
   (P "由于转换规则" (&=> $r $s) "构成一个原始递归集合, 一个项序列是 (严格)"
      $alpha "归约这一性质是原始递归的; 因此" (&red_a $x $y) "和"
      (&sred_a $x $y) "在" $U_0 "中由纯存在公式表达.")
   (P "对每个项" $t "和变量" $b ", 我们通过对" $t "的归纳, 原始递归地给它关联一个项"
      (&= $s (Lam $b $t)) ", 它只含有投影, 应用, " $t "中的常项以及" $t
      "中除" $b "以外的变量: 令" $b "和" $t "分别是" $sigma "型和" $tau
      "型的. " $s "将是" (Ty $sigma $tau) "型的. 若" $t "是常项或不同于" $b
      "的变量, 令" (&= $s (Ap $P $t)) ", 其中" $P "是" (Ty $tau $sigma $tau)
      "型的投影. 令" (&= $t $b) ", 从而" (&= $sigma $tau) ". 令" $P_0 "和"
      $P_1 "分别是类型" (&= $rho_0 (Ty $sigma $1 $sigma)) "和"
      (&= $rho_1 (Ty $sigma $1)) "的投影, 并令" $K "是"
      (Ty $rho_0 $rho_1 $sigma $sigma) "型的应用. 那么"
      (&= $s (Ap $K $P_0 $P_1)) ". 在其他所有情形下, " $t "具有形式"
      (Ap $t_1 $t_2) ", 其中我们可以假定" (&= $s_i (Lam $b $t_i))
      "已有定义. 令" (&= $s (Ap $K_0 $s_1 $s_2)) ", 其中" $K_0 "是"
      (Ty (Ty $sigma $tau_1) (Ty $sigma $tau_2) $sigma $tau)
      "型的应用. (这里" $tau_i "是" $t_i "的类型, 所以"
      (&= $tau_1 (Ty $tau_2 $tau)) ".) 令" (app $t $r) "表示把" $t "中的"
      $b "替换为" $r "的结果.")
   ((claim #:n "I")
    "以下是" $U_0 "的定理: 对所有项" $x ", " (Lam $b $x) "处于" $alpha
    "规范形式; 若" $y "是" $sigma "项, 则"
    (MB (&sred (Ap (@ (Lam $b $x)) $y) (app $x $y)) ",")
    "而若" $y "是处于" $alpha "规范形式的" $sigma "项, 则"
    (MB (&sred_a (Ap (@ (Lam $b $x)) $y) (app $x $y)) "."))
   (P $U_0 "中的证明是对" $x "的归纳.")
   (P "因此, 每个类型的组合子" $P "和" $K "足以作出显式定义 (在 "
      (Cites '(3 "脚注4")) " 的意义下). 在某些方面 (例如, 参见下面对弱定义相等和强定义相等的讨论), "
      "处理 (带有类型结构的) " $lambda "演算会比处理组合子更自然. "
      "使用组合子的主要原因 (大概也是当初引入它们的原因) 在于, 它们把" $lambda
      "算子中约束变量的改变所涉及的句法复杂性分析掉了. Grzegorczyk " (Cites 4)
      " 中给出了用组合子对i.p.r.泛函的类似处理.")
   ((claim #:n "II")
    "以下是" $U_0 "的定理: 若" (&sred_a $r $s) ", " (&sred_a $r $t) ", 且" $t "处于"
    $alpha "规范形式, 则" (&sred_a $s $t) ". 因此, 若" $s "也处于" $alpha
    "规范形式, 则" (&= $s $t) ".")
   (P "第二部分显然由第一部分得出, 因为若" $s "处于" $alpha "规范形式, 则"
      (&red_a $s $t) "意味着" (&= $s $t) ". 令" (&sred_a $r $s) "且"
      (&sred_a $r $t) ", 并假设" $t "处于" $alpha "规范形式. 我们对" $r "到"
      $s "的严格" $alpha "归约" (&= $r (&cm $s_1 $..h $s_k) $s) "的长度" $k
      "进行归纳, 并在其中对" $r "进行归纳, 来证明" (&sred_a $s $t) ". "
      (B (&= $k $1) ".") " 这种情形下无需证明, 因为此时" (&= $r $s) ". "
      (B (&= $k $2) ".") " 那么" (&= $r (app $r^ $u)) "且" (&= $s (app $r^ $v))
      ", 其中" (&=>>_a $u $v) ". " $r "唯一地具有形式" (Ap $r_0 $r_1 $..h $r_n)
      ", 其中" $r_0 "是常项或变量. 由于" $r "不处于" $alpha "规范形式, "
      (&> $n $0) ". 若" (&cm $r_1 $..h $r_n) "都处于" $alpha "规范形式, 则"
      (&= $u $r) ", " (&= $v $s) ", 并且" $r "的每个严格" $alpha
      "归约都必定具有形式" (&cm $r $s $..h) ". (这里我们用到了" $alpha
      "转换规则的单值性.) 特别地, " $r "到" $t "的严格" $alpha "归约包含" $s
      "到" $t "的一个严格" $alpha "归约. 若并非所有" $r_i "都处于" $alpha
      "规范形式, 则由严格" $alpha "归约的定义, 对某个"
      (&= $i (&cm $1 $..h $n)) ", " (&= $r (Ap $r_0 $r_1 $..h (app $r_i $u) $..h $r_n))
      ", " (&=>>_a $u $v) ", 且" (&= $s (Ap $r_0 $r_1 $..h (app $r_i $v) $..h $r_n))
      ". 此外, 由严格" $alpha "归约的定义, 由于" $t "处于" $alpha "规范形式且"
      (&sred_a $r $t) ", 我们必有" (&sred_a $r (Ap $r_0 $r_1^ $..h $r_n^))
      ", 其中每个" (_prime $r $j) "都处于" $alpha "规范形式, 且对"
      (&= $j (&cm $1 $..h $n)) "有" (&sred_a $r_j (_prime $r $j)) ". 由于"
      (app $r_i $u) "到" (app $r_i $v) "的严格" $alpha "归约长度为2, 且"
      (app $r_i $u) "是" $r "的子项, 由归纳假设得"
      (&sred_a (app $r_i $v) (_prime $r $i)) ". 因此, "
      (&sred_a (&= $s (Ap $r_0 $r_1 $..h (app $r_i $v) $..h $r_n))
               (Ap $r_0 $r_1^ $..h $r_n^) $t)
      ". {译注: 原文此处的" $r_n^ "漏掉了撇号.} "
      (B (&> $k $2) ".") " 那么存在" $u ", 使得" $r "到" $u "以及" $u "到"
      $s "都有长度小于" $k "的严格" $alpha "归约. 所以由归纳假设, "
      (&sred_a $u $t) " (由" (&sred_a $r $u) "和" (&sred_a $r $t) "), 从而"
      (&sred_a $s $t) " (由" (&sred_a $u $s) "和" (&sred_a $u $t) ").")
   (P "这就完成了证明. 当把" $sred_a "替换为" $red_a "时, II仍然成立, 但这更难证明.")
   (P "若对" $t "中的所有" $d_j "都有" (&<= $j $abs-a) ", 则称" $alpha
      (Em "覆盖") "项" $t ". 若" (&sred_b $r $s) "且" $alpha "覆盖" $r
      ", 则" $alpha "也覆盖" $s ". 若" $alpha "覆盖" $r "且" $r "处于" $alpha
      "规范形式, 则" $r "根本不含" (Ap $d_j $S^n) "这样的部分, 我们称它处于"
      (Em "规范形式") " (n.f.). 等价地, " $r "处于规范形式当且仅当它对所有"
      $beta "都处于" $beta "规范形式. " (&sube $alpha $beta) " ("
      (&supe $beta $alpha) ") 意味着" (&<= $abs-a $abs-b) "且对"
      (&= $i (&cm $1 $..h $abs-a)) "有" (&= $alpha_i $beta_i) "; 即" $beta "是"
      $alpha "对1变量的值指派的一个扩张. 若" (&sube $alpha $beta) ", "
      $alpha "覆盖" $r "且" (&sred_a $r $s) ", 则" (&sred_b $r $s)
      ". (若没有" $alpha "覆盖" $r "这一假设, 这只对" $red "而非" $sred "成立.)")
   (P "令" (Mp $tau $1 $alpha $x) "表示" $x "是一个除1变量外不含其他变量的"
      $tau "项, 并且" $alpha "覆盖" $x ". " (Mp $tau $0 $alpha $x) " ("
      (: $equiv (Mp $tau #f $x)) ") 表示" $x "是一个不含变量的" $tau
      "项. 对于" (&= $i $0) "和1, 我们通过对" $tau "的归纳定义谓词"
      (Ci $tau $alpha $x) ":"
      (eqn*
       ((Ci $0 $alpha $x) $equiv
        (: (&conj (Mi^ $0 $alpha $x) (Ex $z (@ (&sred_a $x $S^z)))) $comma))
       ((Ci (Ty $sigma $tau) $alpha $x) $equiv
        (: (Fa>= $beta $alpha (Fa $y (bra0 (&-> (Ci $sigma $beta $y)
                                                 (Ci $tau $beta (Ap $x $y))))))
           $period)))
      "{译注: 原文第二行漏掉了量词" (Fa $y) ", 对照下面" (Cp (Ty $sigma $tau) #f $x)
      "的定义补上.} "
      "对每个" $tau ", " (Ci $tau $alpha $x) "都在" $U_0 "中有定义; 但"
      (Ci $tau $alpha $x) "作为" $alpha ", " $x "和" $tau "的谓词不能在" $U_0
      "中定义. (参见VI的证明之后的评注.) 容易看出" (Cp $tau $0 $alpha $x)
      "在" $U_0 "中等价于" (Cp $tau #f $x) ", 其中"
      (eqn*
       ((Cp $0 #f $x) $equiv
        (: (&conj (Mp $0 #f $x) (Ex $z (@ (&sred $x $S^z)))) $comma))
       ((Cp (Ty $sigma $tau) #f $x) $equiv
        (: (Fa $y (bra0 (&-> (Cp $sigma #f $y) (Cp $tau #f (Ap $x $y))))) $period)))
      "后面这些谓词是算术的. 使用" (Cp $tau $0 $alpha $x)
      "的原因仅仅是让我们能同时处理" (^ (_ $C $tau) $0) "和" (_^ $C $tau $1)
      "这两个谓词. " (Cp $tau $0 $alpha $x) "把联系" $T_0
      "讨论过的可转换项概念算术化了, 而" (Cp $tau $1 $alpha $x) "把联系"
      $T_1 "讨论过的" $alpha "可转换项概念算术化了.")
   (P "当讨论同样适用于两种情形时, 我们常常省略" (Mp #f $i $alpha $x) "和"
      (Ci $tau $alpha $x) "上的上标" (&= $i $0) "和1. 在这样的上下文中, "
      (Cp $tau #f $alpha $x) "表达为说" $x "是" (Em $alpha "可转换的")
      ", 原文简写为" $alpha "-conv. 若" $x "对某个 (即所有) 满足"
      (&= $abs-a $0) "的" $alpha "是" $alpha "可转换的, 则称" $x "是"
      (Em "可转换的") ", 原文简写为conv. 容易看出"
      (MB (: (&equiv (Cp $tau #f $alpha $x)
                     (Fa>= $beta $alpha (Cp $tau #f $beta $x))) $comma))
      "以及对于" (&= $tau (Ty $tau_1 $..h $tau_n $sigma)) ","
      (MB (&equiv (Cp $tau #f $alpha $x)
                  (&conj (Mp $tau #f $alpha $x)
                         (Fa>= $beta $alpha
                               (Fa $y_1 $..h (Fa $y_n
                                                (brac (&-> (Conj (&= $i $1) $n (Cp $tau_i #f $beta $y_i))
                                                           (Cp $sigma #f $beta (Ap $x $y_1 $..h $y_n))))))))))
      "都是" $U_0 "的定理.")
   (P "令" (&= $theta_0 $0) "以及" (&= $theta_st (Lam $b^sigma $theta_tau))
      ". 那么每个" $theta_tau "都处于规范形式.")
   ((claim #:n "III")
    "对每个" $tau ", 我们可以在" $U_0 "中证明: " $theta_tau "是" $alpha
    "可转换的; 并且对每个" $alpha "可转换的" $tau "项" $x ", 存在处于规范形式的"
    $y "使得" (&sred_a $x $y) ". 鉴于II, 我们可以称" $y "为" $x "的" $alpha "规范形式.")
   (P "证明是对" $tau "的归纳. 对于" (&= $tau $0) ", 命题是显然的, 因为数码是"
      $alpha "可转换的并且处于" $alpha "规范形式. 令" (&= $tau (Ty $rho $sigma))
      ", 并假设命题对" $rho "和" $sigma "成立. 令" (&sube $alpha $beta) ", "
      $t "是" $beta "可转换的" $rho "项. 那么它有" $beta "规范形式" $u
      ", 并且" (&sred_b (Ap $theta_tau $t) (Ap $theta_tau $u) $theta_sigma) ". "
      $theta_sigma "是" $alpha "可转换的, 因而也是" $beta "可转换的. 因此, "
      (Ap $theta_tau $u) "显然是" $beta "可转换的. 这证明了" $theta_tau "是"
      $alpha "可转换的. 令" $r "是" $alpha "可转换的. 由于" $theta_rho
      "也是, " (Ap $r $theta_rho) "是" $alpha "可转换的并且是" $sigma
      "型的. 所以" (Ap $r $theta_rho) "有" $alpha "规范形式" $u
      ". 但由严格" $alpha "归约的定义, 这意味着"
      (&sred_a (Ap $r $theta_rho) (Ap $s $theta_rho) $u) ", 其中" $s "处于"
      $alpha "规范形式且" (&sred_a $r $s) ". 但由于" $alpha "覆盖" $s ", " $s
      "必定处于规范形式.")
   (P $alpha "可转换项的" $alpha "规范形式也是" $alpha "可转换的, 这由下面的命题得出:")
   ((claim #:n "IV")
    "我们可以在" $U_0 "中证明: 若" (&sred_a $x $y) ", 则"
    (&equiv (Cp $tau #f $alpha $x)
            (&conj (Cp $tau #f $alpha $y) (Mp #f #f $alpha $x))) ".")
   (P "令" $r "是被" $alpha "覆盖的" $tau "项, 且" (&sred_a $r $s) ". 那么"
      $alpha "覆盖" $s ". 若" (&= $tau $0) ", 则由II, " (&sred_a $r $S^m)
      "蕴涵" (&sred_a $s $S^m) ", 而" (&sred_a $s $S^m) "蕴涵"
      (&sred_a $r $s $S^m) ". 所以命题对" (&= $tau $0) "成立. 假设它对"
      $sigma "成立, 并令" (&= $tau (Ty $rho $sigma)) ". 令"
      (&sube $alpha $beta) ", " $t "是" $beta "可转换的. 那么" (Ap $r $t)
      "被" $beta "覆盖且" (&sred_b (Ap $r $t) (Ap $s $t)) ". 因此, "
      (Ap $r $t) "是" $beta "可转换的恰当" (Ap $s $t) "是. 也就是说, " $r
      "是" $alpha "可转换的恰当" $s "是.")
   (P "由此得出, 对于" (&= $tau (Ty $tau_1 $..h $tau_n $sigma)) ", 一个" $tau
      "项" $r "是" $alpha "可转换的, 当且仅当它被" $alpha "覆盖, 并且对所有"
      (&supe $beta $alpha) "以及分别为" (&cm $tau_1 $..h $tau_n)
      "型的处于规范形式的" $beta "可转换项" (&cm $t_1 $..h $t_n) ", "
      (Ap $r $t_1 $..h $t_n) "都是" $beta "可转换的. 对每个" $tau
      ", 这一等价都可以在" $U_0 "中证明.")
   (P "现在的问题是定义定义相等的概念. 最简单的定义是: 若" $s "和" $t "有相同的"
      $alpha "规范形式, 就称它们" $alpha "定义相等. 我们称之为"
      (Em "弱" $alpha "定义相等") ". 这里所说的弱指的是下面这个现象, "
      "它由本文一个较早版本的审稿人以及William Howard指出: 令" $P "是"
      (Ty $0 $0 $0) "型的投影. 那么" (&= $phi (Lam $b^0 $b)) "和"
      (&= $psi (Lam $b^0 (Ap $P $b $b))) "都处于规范形式, 因而不是弱" $alpha
      "定义相等的. 但" (Ap $phi $c^0) "和" (Ap $psi $c^0) "有相同的规范形式, 即"
      $c^0 "; 并且在归约到该规范形式的过程中, 没有用到关于" $c^0
      "取值范围的任何东西: 它只是作为一个哑符号起作用. 事实上, 如果我们选择使用"
      $lambda "演算而不是组合子, " $psi "就会" $lambda "转换为" $phi
      ". 因此, 把" $phi "和" $psi "视为定义相等看来是合理的, 甚至是令人信服的. "
      "基于这些理由, 合适的概念如下: 若" $s^0 "和" $t^0 "弱" $alpha
      "定义相等, 则它们" (Em "强") $alpha "定义相等. 令" $s "和" $t "是"
      (Ty $sigma $tau) "项, " $b "是一个不在" $s "或" $t "中出现, 且对所有"
      (&<= $j $abs-a) "都有" (&!= $b $d_j) "的" $sigma "变量. 那么若"
      (Ap $s $b) "和" (Ap $t $b) "强" $alpha "定义相等, 则" $s "和" $t "强"
      $alpha "定义相等. (像通常那样, 如果考虑外延而非内涵, 我们可以在这里互换"
      (Em "弱") "和" (Em "强") "这两个术语.) 对于在" $U_i "中解释" $T_i
      ", 弱" $alpha "定义相等或强" $alpha "定义相等都可以. "
      "我们选择前者, 因为它更简单. 也就是说, 我们定义 (对于" (&= $i $0) "和1)"
      (MB (&equiv (Ei $tau $alpha $x $y)
                  (&conj (Ci $tau $alpha $x)
                         (Ex $z (bra0 (&conj (&sred_a $x $z) (&sred_a $y $z))))))
          "."))
   (P "由IV, 我们可以在" $U_0 "中证明" (&-> (Ei $tau $alpha $x $y) (Ci $tau $alpha $y))
      ". 令"
      (MB (&equiv (Ep $tau #f $x $y)
                  (&conj (Cp $tau #f $x)
                         (Ex $z (bra0 (&conj (&sred $x $z) (&sred $y $z))))))
          ".")
      "那么" (&equiv (Ep $tau #f $x $y) (Ep $tau $0 $alpha $x $y)) "是" $U_0 "的定理.")
   ((claim #:n "V")
    "以下是" $U_0 "的定理:"
    (MB (&-> (&conj (Cp $tau #f $alpha $x) (Cp $tau #f $alpha $y))
             (&disj (Ep $tau #f $alpha $x $y) (&neg (Ep $tau #f $alpha $x $y))))
        "."))
   (P "这解决了在" $U_i "中解释" $T_i "的第一个问题. 证明就是这样: 若" $x "和" $y
      "是" $alpha "可转换的, 则由II和III, 它们分别有唯一的" $alpha "规范形式"
      $z "和" $u ". 但由II, " (appl $E $alpha $x $y) "恰当" (&= $z $u) ".")
   (P "在" $U_0 "中解释" $T_0 "的第二个问题由下面的命题解决:")
   ((claim #:n "VI")
    "对每个" $tau "型的i.p.r.常项" $phi ", " (Cp $tau #f $alpha $phi)
    "是" $U_0 "的定理.")
   (P (Case 1) " " (&= $phi $0) ". 平凡.")
   (P (Case 2) " " (&= $phi $S) ". 若" $s "是" $alpha
      "可转换的并且处于规范形式, 则" $s "是一个数码" $S^m ", 因而"
      (&= (Ap $phi $s) $S^m+1) ", 它是" $alpha "可转换的. 因此" $phi "是可转换的.")
   (P (Case 3) " " (&= $phi $P) ", 类型为" (Ty $rho $sigma $rho) ". 若" $r "和"
      $s "分别是" $rho "型和" $sigma "型的处于规范形式的" $alpha "可转换项, 则"
      (&sred_a (Ap $phi $r $s) $r) ", 因而" (Ap $phi $r $s) "是" $alpha
      "可转换的. 因此" $phi "是可转换的.")
   (P (Case 4) " " (&= $phi $K) ", 类型为"
      (Ty (Ty $pi $sigma $rho) (Ty $pi $sigma) $pi $rho) ". 若" $r ", " $s "和"
      $t "分别是" (Ty $pi $sigma $rho) ", " (Ty $pi $sigma) "和" $pi
      "型的处于规范形式的" $alpha "可转换项, 则" (Ap $s $t) "是" $alpha
      "可转换的, 因而" (Ap $r $t (@ (Ap $s $t))) "也是. 由于"
      (&sred_a (Ap $phi $r $s $t) (Ap $r $t (@ (Ap $s $t)))) ", "
      (Ap $phi $r $s $t) "是" $alpha "可转换的. 所以" $phi "是可转换的.")
   (P (Case 5) " " (&= $phi $R) ", 类型为" (Ty $rho (Ty $rho $0 $rho) $0 $rho)
      ". 令" $r "和" $s "分别是" $rho "型和" (Ty $rho $0 $rho)
      "型的处于规范形式的" $alpha "可转换项. 那么" (&sred_a (Ap $phi $r $s $0) $r)
      ", 所以" (Ap $phi $r $s $0) "是" $alpha "可转换的. 假设"
      (Ap $phi $r $s $S^m) "是" $alpha "可转换的. 那么"
      (Ap $s (@ (Ap $phi $r $s $S^m)) $S^m) "也是. 因此, 由于"
      (&sred_a (Ap $phi $r $s $S^m+1) (Ap $s (@ (Ap $phi $r $s $S^m)) $S^m)) ", "
      (Ap $phi $r $s $S^m+1) "是" $alpha "可转换的. 所以由对" $m "的归纳, "
      (Ap $phi $r $s $S^m) "对所有" $m "都是" $alpha "可转换的. 也就是说, "
      $phi "是可转换的.")
   ((remark)
    "由VI, 任何给定的i.p.r.常项项都能在" $U_0 "中被证明是可转换的. 但我们不能在"
    $U_0 "中证明每个i.p.r.常项0项都是可转换的 (在" (Cp $0 $0 $alpha $x)
    "的意义下). 因为如果我们能够, 那么" $U_0 "的这一定理的Gödel解释 (见 " (Cites 3)
    ") 将给出一个" (Ty $0 $1) "型的i.p.r.常项项" $psi ", 使得对每个i.p.r.常项1项"
    $phi ", 存在" $k "使得" (&sred (Ap $phi $S^m) $S^n) "当且仅当"
    (&sred (Ap $psi $S^k $S^m) $S^n) ". 但取"
    (&= $phi (Lam $b^0 (Ap $S (@ (Ap $psi $b $b))))) ", 就产生矛盾. "
    "出于同样的理由, 我们不能在" $U_0 "中定义一个谓词" (appl $C $x $y)
    ", 使得 (把类型与它们的Gödel数等同起来) " (appl $C $S^tau $x) "能在" $U_0
    "中被证明满足" (Cp $tau #f $x) "的归纳定义. 因为如果我们能够, "
    "我们就能证明每个i.p.r.常项" $tau "项都是可转换的. "
    "{译注: 原文此处写作" (Q "i.p.s.") ", 应为i.p.r.的笔误.} "
    "正因为如此, 我们不能把 (" $U_0 "中的) 可转换性定义扩展到超穷类型.")
   (H2. "0型杆递归")
   (P "令" $theta "是一个闭的i.p.r. " (Ty $0 $1) "项, 满足: 若" (&< $m $n) "则"
      (&sred (Ap $theta $S^m $S^n) $S^1) ", 若" (&<= $n $m) "则"
      (&sred (Ap $theta $S^m $S^n) $S^0) ". 令" $phi "和" $psi "分别是"
      (Ty $1 $0 $1) "型和" (Ty $1 $0 $0 $1)
      "型的闭i.p.r.项, 使得若" $s "是处于规范形式的1项, 则: 若" (&< $n $m) ", "
      (&sred_a (Ap $phi $s $S^m $S^n) (Ap $s $S^n)) "; 若" (&<= $m $n) ", "
      (&sred_a (Ap $phi $s $S^m $S^n) $0) "; "
      (&sred_a (Ap $psi $s $S^m $S^n $S^m) $S^n) "; 并且对" (&!= $k $m) ", "
      (&sred_a (Ap $psi $s $S^m $S^n $S^k) (Ap $s $S^k)) ". "
      "{译注: 原文第二个条件写作" (&sred_a (Ap $psi $s $S^n) $0)
      ", 应为" (Ap $phi $s $S^m $S^n) "的笔误.} 我们记"
      (MB (&= (Sq $s $t^0) (Ap $phi $s $t)))
      "以及"
      (MB (&= (Sq $s $t^0 $u^0) (Ap $psi (Sq $s $t) $t $u)) ".")
      "因此, 若" $s "表示序列" (Ty $n_0 $n_1 $..h) ", 则" (Sq $s $S^m) "表示"
      (Ty $n_0 $n_1 $..h (_ $n (&- $m $1)) $0 $0 $..h) ", 而" (Sq $s $S^m $S^k)
      "表示" (Ty $n_0 $n_1 $..h (_ $n (&- $m $1)) $k $0 $0 $..h) ". 令"
      $Phi_tau "是一个" (Ty $0 $tau (Ty $0 $tau) $0 $tau)
      "型的闭i.p.r.项, 使得若" $r "是" $tau "项, " $s "是" (Ty $0 $tau) "项, "
      $t "是0项, 且都处于规范形式, 则"
      (Pair (: (&sred_a (Ap $Phi_tau $S^1 $r $s $t) $r) $comma)
            (: (&sred_a (Ap $Phi_tau $S^0 $r $s $t) (Ap $s $t)) $period)))
   (P "对每个" $tau ", 我们引入一个"
      (Ty $tau (Ty (Ty $0 $tau) $tau) $2 $1 $0 $tau) "型的常项" $B " ("
      (Em "杆递归") "), 以及转换规则"
      (MB (&=> (Ap $B $r $s $t $u $v)
               (Ap $Phi_tau (@ (Ap $theta (@ (Ap $t (Sq $u $v))) $v)) $r
                   (@ (Lam $a^0 (Ap $s (@ (Lam $b^0 (Ap $B $r $s $t (Sq $u $v $b) (@ (Ap $S $a))))))))
                   $v))
          ".")
      "回想一下, 每个形如" (Lam $c $x) "的项都处于规范形式. 因此, 若"
      (&sred_a (Ap $t (Sq $u $S^m)) $S^n) "且" $r "处于规范形式, 则: 若"
      (&< $n $m) ", " (&sred_a (Ap $B $r $s $t $u $S^m) $r) "; 而若" (&<= $m $n)
      ", " (&sred_a (Ap $B $r $s $t $u $S^m)
                    (Ap $s (@ (Lam $b (Ap $B $r $s $t (Sq $u $S^m $b) $S^m+1)))))
      ". 所以这显然等价于Spector " (Cites 9) " 中给出的杆递归表述.")
   (P "在本章中, " $alpha "可转换和可转换总是在" (_^ $C $tau $1) "的意义下使用的.")
   ((claim #:n "VII")
    "对每个杆递归常项" $B ", " (Cp $tau $1 $alpha $B) "是" $U_1 "的定理.")
   (P $U_1 "是在" $U_0 "上添加" (Em "杆归纳") "公理模式"
      (MB ((&split 6)
           $BI
           (&-> (&conj (Fa $beta (Ex $x (app $A (app (OverBar $beta) $x))))
                       (Fa $z (@ (&-> (app $A $z) (app $Q $z))))
                       (Fa $z (@ (&-> (Fa $x (app $Q (&cat $z $x))) (app $Q $z)))))
                (app $Q $nil))))
      "以及模式" $AC00 "而得到的系统. " (app $A $x) "表示一个原始递归谓词, "
      (&= (app (OverBar $beta) $x)
          (Seq (app $beta $0) $..h (app $beta (&- $x $1)))
          (prod (&= $i $0) (&- $x $1) (^ $p_i (&+ (app $beta $i) $1))))
      ", 并且若" $z "是序列数" (Seq $z_0 $..h $z_p-1) ", 则"
      (&= (&cat $z $y) (Seq $z_0 $..h $z_p-1 $y)) ". " (&= $nil $1) "是空序列数.")
   (P "令" $B "是" (Ty $tau (Ty (Ty $0 $tau) $tau) $2 $1 $0 $tau) "型的. 我们将证明"
      $B "是可转换的. 令" $r ", " $s "和" $t "分别是" $tau ", "
      (Ty (Ty $0 $tau) $tau) "和2型的处于规范形式的" $alpha
      "可转换项. 我们必须证明, 对每个" $m "以及处于规范形式的" $alpha "可转换1项"
      $u ", " (Ap $B $r $s $t $u $S^m) "都是" $alpha "可转换的.")
   (P "令" (&= $j (&+ $abs-a $1)) ", 并令" (app $A $z) "表示" $z "是一个序列数"
      (Seq $z_0 $..h $z_p-1) ", 并且利用" (Em "附加的转换规则")
      (MB ((&split 6) (&=> (Ap $d_j $S^i) (^ $S $z_i)) (@ (&< $i $p))))
      (Ap $t $d_j) "可以被严格" $alpha "归约为一个满足" (&< $n $p) "的数码" $S^n
      ". 那么" (app $A $z) "是原始递归的, 并且"
      (MBL "(1)" (Fa $beta (Ex $x (app $A (app (OverBar $beta) $x)))))
      "在" $U_0 "中由" (Cp $2 $1 $alpha $t) "得出. 令" (app $Q $z)
      "表达这样一个命题: " $z "是一个序列数" (Seq $z_0 $..h $z_p-1)
      ", 并且对所有" (&>= $m $p) "以及所有满足对一切" (&< $i $p) "都有"
      (&sred_a (Ap $u $S^i) (^ $S $z_i)) "的处于规范形式的1型" $alpha "可转换项"
      $u ", " (Ap $B $r $s $t $u $S^m) "都是" $alpha "可转换的."
      (MBL "(2)" (&-> (app $A $z) (app $Q $z))))
   (P "因为, 假设" (app $A $z) ", " (&= $z (Seq $z_0 $..h $z_p-1)) ", "
      (&>= $m $p) ", 并且对所有" (&< $i $p) "有" (&sred_a (Ap $u $S^i) (^ $S $z_i))
      ". 由于" (&>= $m $p) ", 由此得出对所有" (&< $i $p) "有"
      (&sred_a (Ap (Sq $u $S^m) $S^i) (^ $S $z_i)) ". 由于" (app $A $z)
      ", 这意味着对某个" (&<= (&< $n $p) $m) "有" (&sred_a (Ap $t (Sq $u $S^m)) $S^n)
      ", 因而" (&sred_a (Ap $theta (@ (Ap $t (Sq $u $S^m))) $S^m) $S^1) ". 因此, "
      (&sred_a (Ap $B $r $s $t $u $S^m) $r) ", 所以" (Ap $B $r $s $t $u $S^m)
      "是" $alpha "可转换的."
      (MBL "(3)" (&-> (Fa $y (app $Q (&cat $z $y))) (app $Q $z))))
   (P "因为, 假设对所有" $y "有" (app $Q (&cat $z $y)) ", "
      (&= $z (Seq $z_0 $..h $z_p-1)) ", " (&<= $p $m) ", 并且" $u
      "是一个处于规范形式的" $alpha "可转换1项, 对所有" (&< $i $p) "有"
      (&sred_a (Ap $u $S^i) (^ $S $z_i)) ". 首先, 假设" (&>= $m (&+ $p $1))
      ", 并令" (&sred_a (Ap $u (^ $S $p)) $S^y) ". 那么由" (app $Q (&cat $z $y))
      "得出" (Ap $B $r $s $t $u $S^m) "是" $alpha "可转换的. 但若"
      (&nge $m (&+ $p $1)) ", 则" (&= $m $p) ". 因此, 对所有" (&< $i $p) "有"
      (&sred_a (Ap (Sq $u $S^m $S^y) $S^i) (^ $S $z_i)) ", 而对" (&= $i $p) "有"
      (: $sred_a $S^y) ". 由" (app $Q (&cat $z $y)) "得出"
      (Ap $B $r $s $t (Sq $u $S^m $S^y) $S^m+1) "是" $alpha
      "可转换的. 由于这对所有" $y "成立, "
      (Lam $b^0 (@ (Ap $B $r $s $t (Sq $u $S^m $b) $S^m+1))) "是" $alpha
      "可转换的, 因而" (Ap $s (@ (Lam $b (Ap $B $r $s $t (Sq $u $S^m $b) $S^m+1))))
      "也是. 但若对" (&>= $n $m) "有" (&sred_a (Ap $t (Sq $u $S^m)) $S^n) ", 则"
      (Ap $B $r $s $t $u $S^m) "严格" $alpha "归约为这个项, 否则它严格" $alpha
      "归约为" $r ". 所以无论哪种情形, 它都是" $alpha "可转换的.")
   (P (app $Q $nil) "在" $U_1 "中利用" $BI "由 (1), (2) 和 (3) 得出. 也就是说, 若"
      $r ", " $s ", " $t "和" $u "是" $alpha "可转换的, 则对所有" $m ", "
      (Ap $B $r $s $t $u $S^m) "也是. 因此, " $B "是可转换的.")
   (H2. $T_i "在" $U_i "中的解释" #:id "sec-interpretation")
   (P $T_0 "的泛函常项是i.p.r.常项. " $T_1 "除i.p.r.常项外还含有杆递归常项"
      $B ". " $T_i "的公式由等式" (&= $s^tau $t^tau) "利用命题联结词"
      (&cm $neg $disj $conj $->) "和量词" (: $exists $b^tau) "与"
      (: $forall $b^tau) "构造起来. " $T_i "的" (Em "公理") "和" (Em "推理规则") "是")
   (P (B "A.") " 直觉主义命题逻辑的公理, 以及所有公式"
      (&disj (&= $s $t) (Neq $s $t)) ".")
   (P (B "B.") " 相等公理."
      (MB (Tab #:attr* '((columnspacing "3em")) "left"
               (list (: (&= $r $r) $comma)
                     (: (&-> (&= $r $s) (@ (&-> (&= $r $t) (&= $s $t)))) $comma))
               (list (: (&-> (&= $r $s) (&= (Ap $r $t) (Ap $s $t))) $comma)
                     (: (&-> (&= $r $s) (&= (Ap $t $r) (Ap $t $s))) $period)))))
   (P (B "C.") " 后继公理."
      (Pair (: (Neq $0 (Ap $S $r)) $comma)
            (: (&-> (&= (Ap $S $r) (Ap $S $s)) (&= $r $s)) $period)))
   (P (B "D.") " 分离规则."
      (MB (&rule (&cm $A (&-> $A $B)) $B) "."))
   (P (B "E.") " 数学归纳法."
      (MB (&rule (&cm (app $A $0) (&-> (app $A $a) (app $A (Ap $S $a)))) (app $A $r)) "."))
   (P (B "F.") " 定义公理. 它们是把i.p.r.常项以及 (在" $T_1
      "的情形下) 杆递归常项的转换规则中的" $=> "替换为" $= "而得到的.")
   (P (B "G.") " 量化."
      (Pair (: (&-> (app $A $t^tau) (Ex $a^tau (app $A $a))) $comma)
            (: (&-> (Fa $a^tau (app $A $a)) (app $A $t^tau)) $comma))
      "以及规则"
      (Pair (: (&rule (&-> (app $A $a^tau) $B) (&-> (Ex $a (app $A $a)) $B)) $comma)
            (&rule (&-> $B (app $A $a^tau)) (&-> $B (Fa $a (app $A $a)))))
      "其中在公理中, " $t "可以代入" (app $A $a) "中的" $a ", 而在规则中, " $a
      "不在" $B "中自由出现.")
   (P $T_1 "还含有杆归纳公理模式" $BI "和选择公理模式" $AC00 ".")
   (P "在下文中, " (&cm $a_1^s $..h $a_k^s) "将是互不相同的变量. "
      (&= $t* (appl $t $x_1 $..h $x_k)) "将是这样一个项的Gödel数: 对"
      (&= $i (&cm $1 $..h $k)) ", 若存在Gödel数为" $x_i "的" $sigma_i
      "项, 就把" $t "中的" $a_i "替换为该项, 否则替换为" $theta_si "而得到的项.")
   ((claim #:n "VIII")
    "对" $T_i "的每个除" (&cm $a_1 $..h $a_k) "外不含其他变量的" $tau "项" $t ","
    (MB (&-> (Fi-conj $1 $k $Cx_j) (Ci $tau $alpha $t*)))
    "是" $U_i "的定理.")
   (P "证明是对" $t "的归纳. 若" $t "是常项, 则" (&= $t* $t)
      ", 结果由VI以及 (对于" (&= $i $1) ") VII得出. 若" (&= $t $a_i) ", 则"
      (&= $t* $x_i) ", 结果是平凡的. 若" (&= $t (Ap $t_1 $t_2)) ", 则"
      (&= $t* (Ap (St_ $t $1) (St_ $t $2))) ", 结果由归纳假设得出, 因为若"
      (St_ $t $1) "和" (St_ $t $2) "是" $alpha "可转换的, 则"
      (Ap (St_ $t $1) (St_ $t $2)) "也是.")
   (P "令" (&= $A (appl $A $a_1 $..h $a_k)) "是" $T_i "中只有"
      (&cm $a_1^s $..h $a_k^s) "自由出现的公式. " $U_0 "中只有"
      (&cm $alpha $x_1 $..h $x_k) "自由出现的公式"
      (&= $A^i (Ai $alpha $x_1 $..h $x_k)) "归纳地定义如下: "
      (&= (^ (@ (&= $s^tau $t^tau)) $i) (Ei $tau $alpha $s* $t*)) ", "
      (&= (^ (@ (&neg $A)) $i) (&neg $A^i)) ", "
      (&= (^ (@ (&disj $A $B)) $i) (&disj $A^i $B^i)) ", "
      (&= (^ (@ (&conj $A $B)) $i) (&conj $A^i $B^i)) "以及"
      (&= (^ (@ (&-> $A $B)) $i) (&-> $A^i $B^i)) ". 令" $b^sigma "不同于"
      (&cm $a_1 $..h $a_k) ", 并令" $m "是满足以下条件的不超过" $abs-a "的最小数: 只要" (&<= $j $abs-a) ", 并且对某个" (&= $h (&cm $1 $..h $k)) ", " $x_h
      "是一个含有" $d_j "的" $sigma_h "项的Gödel数, 就有" (&<= $j $m) ". 令"
      $alpha^ "由" (&= (app (_prime $alpha $0) $x) $m) "以及对所有" (&> $j $0) "有"
      (&= $alpha^_j $alpha_j) "定义. 那么:"
      (eqn*
       ((^ (@ (Ex $b^sigma (appl $A $a_1 $..h $a_k $b))) $i) $=
        (: (Ex>= $beta $alpha^
                 (Ex $y (bra0 (&conj (Ci $sigma $beta $y) (Ai $beta $x_1 $..h $x_k $y)))))
           $comma))
       ((^ (@ (Fa $b^sigma (appl $A $a_1 $..h $a_k $b))) $i) $=
        (: (Fa>= $beta $alpha^
                 (Fa $y (bra0 (&-> (Ci $sigma $beta $y) (Ai $beta $x_1 $..h $x_k $y)))))
           $period))))
   ((claim #:n "IX")
    "对每个" (appl $A $a_1 $..h $a_k) ", 我们可以在" $U_0 "中证明: 若" $alpha "和"
    $beta "覆盖Gödel数为" $x1..xk "的每个项, 并且对出现在这些项之一中的每个"
    $d_j "都有" (&= $alpha_j $beta_j) ", 则"
    (&equiv (Ai $alpha $x_1 $..h $x_k) (Ai $beta $x_1 $..h $x_k)) ".")
   (P "证明是对" $A "的归纳. 若" $A "是" (@ (&= $s^tau $t^tau)) ", 它由"
      (&equiv (Ei $tau $alpha $s* $t*) (Ei $tau $beta $s* $t*))
      "得出, 这是显然的 (因为" $alpha "和" $beta "给" $s* "或" $t* "中的" $d_j
      "指派相同的值). 若" $A "是" (&cm (&neg $B) (&disj $B $C) (&conj $B $C))
      "或" (&-> $B $C) ", 它由应用于" $B "和" $C "的归纳假设得出. 若" $A "是"
      (Ex $b (appl $A $a_1 $..h $a_k $b)) "或" (Fa $b (appl $A $a_1 $..h $a_k $b))
      ", 它由" (&= $alpha^ $beta^) "这一事实 (使用上面引入的记号) 得出.")
   (P "令" (&= $F^i (Fi-conj $1 $k $Cx_j)) ".")
   ((theorem)
    "若" $A "是" $T_i "的定理, 则" (Fa $alpha (@ (&-> $F^i $A^i))) "是" $U_i "的定理.")
   (P "证明是对" $A "在" $T_i "中的推导长度的归纳. 令" (Pf $B) "表示" $B "是"
      $U_i "的定理, 并令" (&= $A+ (@ (&-> $F^i $A^i))) ".")
   (P (Case 1) " " $A "是" (B "A") "的实例. 那么它要么是直觉主义命题逻辑某条公理的实例, 此时"
      $A^i "也是, 要么具有形式" (&disj (&= $s^tau $t^tau) (Neq $s^tau $t^tau))
      ". 在第一种情形下我们显然有" (Pf $A+) ", 所以假设是第二种情形. 由VIII,"
      (MB (Pf (&-> $F^i (&conj (Ci $tau $alpha $s*) (Ci $tau $alpha $t*))))
          ", 因而由V, " (Pf $A+) "."))
   (P (Case 2) " " $A "是" (B "B") "或" (B "C") "的实例. 那么利用VIII, " (Pf $A+)
      "由下列公式在" $U_0 "中的可推导性得出:"
      (MB (Lines
           (: (&-> (Ci $tau $alpha $x) (Ei $tau $alpha $x $x)) $comma)
           (: (&-> (Ei $tau $alpha $x $y)
                   (bra0 (&-> (Ei $tau $alpha $x $z) (Ei $tau $alpha $y $z)))) $comma)
           (: (&-> (&conj (Ei (Ty $sigma $tau) $alpha $x $y) (Ci $sigma $alpha $z))
                   (Ei $tau $alpha (Ap $x $z) (Ap $y $z))) $comma)
           (: (&-> (&conj (Ei $sigma $alpha $x $y) (Ci (Ty $sigma $tau) $alpha $z))
                   (appl $E $alpha (Ap $z $x) (Ap $z $y))) $comma)
           (: (&neg (Ei $0 $alpha $S^0 (Ap $S $x))) $comma)
           (: (&-> (Ei $0 $alpha (Ap $S $x) (Ap $S $y)) (Ei $0 $alpha $x $y)) $period))))
   (P "利用情形2, 我们可以通过对" $A "的归纳证明")
   ((claim #:n "X")
    "我们可以在" $U_i "中证明"
    (MB (&-> (Fi-conj $1 $k (Ei $sigma_j $alpha $x_j $y_j))
             (bra0 (&equiv (Ai $alpha $x_1 $..h $x_k) (Ai $alpha $y_1 $..h $y_k))))
        ".")
    "{译注: 原文右边写作" (A1 $alpha $y_1 $..h $y_k) ", 应为" $A^i "的笔误.}")
   (P (Case 3) " " $A "是由" (B "D") "从" $B "和" (&-> $B $A) "得到的. " $B
      "可能含有" (&cm $a_1 $..h $a_k) "以外的自由变量, 所以它具有形式"
      (appl $B $a_1^s $..h $a_m^s) ", 其中" (&<= $k $m) ", 且"
      (&cm $a_1 $..h $a_m) "包括它的所有自由变量. 由归纳假设,"
      (MB (Pf (&-> (&conj $F^i (Fi-conj (&+ $k $1) $m $Cx_j))
                   (Bi $alpha $x_1 $..h $x_m))))
      "以及"
      (MB (Pf (&-> (&conj $F^i (Fi-conj (&+ $k $1) $m $Cx_j))
                   (bra0 (&-> (Bi $alpha $x_1 $..h $x_m) $A^i))))
          ".")
      "但由VIII, " (Fi-conj (&+ $k $1) $m (Ci $sigma_j $alpha $theta_sj))
      ", 因而" (Pf $A+) ".")
   (P (Case 4) " " (&= $A (appl $B $a_1 $..h $a_k $t) (app $B $t)) "是由"
      (B "E") "从" (app $B $0) "和" (&-> (app $B $b^0) (app $B (Ap $S $b^0)))
      "得到的. 记" (&= (app $D $z) (Bi $alpha $x_1 $..h $x_k $S^z))
      ". 那么由归纳假设, " (Pf (&-> $F^i (app $D $0))) "且"
      (Pf (&-> $F^i (bra0 (&-> (app $D $z) (app $D (&+ $z $1))))))
      ". 因此, 由" $U_i "中的数学归纳法, " (Pf (app $D $z)) ". 也就是说,"
      (MB (Pf (&-> $F^i (Bi $alpha $x_1 $..h $x_k $S^z))) ".")
      "由VIII, " (Pf (&-> $F^i (Ci $0 $alpha $t*))) ", 因而"
      (Pf (&-> $F^i (Ex $z (appl $E $alpha $t* $S^z)))) ". 因此由X,"
      (MB (Pf (&-> $F^i (Bi $alpha $x_1 $..h $x_k $t*))) ",")
      "即" (Pf $A+) ".")
   (P (Case 5) " " $A "是定义公理" (B "F") "的实例. 这种情形是平凡的.")
   (P (Case 6) " " $A "是" (&-> (app $B $t^sigma) (Ex $b^sigma (app $B $b))) ", 其中"
      (&= (app $B $b) (appl $B $a_1 $..h $a_k $b)) ". 由VIII, "
      (Pf (&-> $F^i (Ci $sigma $alpha $t*))) ", 因而"
      (MB (Pf (&-> (&conj $F^i (Bi $alpha $x_1 $..h $x_k $t*))
                   (Ex $y (bra0 (&conj (Ci $sigma $alpha $y) (Bi $alpha $x_1 $..h $x_k $y)))))))
      "{译注: 原文方括号中写作" $-> ", 按" (^ (@ (Ex $b^sigma $A)) $i) "的定义应为" $conj ".} "
      "这就是" (Pf $A+) ", 因为" (&sube $alpha^ $alpha) ".")
   (P (Case 7) " " $A "是" (&-> (Fa $b^sigma (app $B $b)) (app $B $t)) ". 与情形6类似.")
   (P (Case 8) " " $A "是" (&-> (Ex $b^sigma (app $B $b)) $D) ", 并且是由"
      (&-> (app $B $b) $D) "得到的, 其中" $b "不在" $D "中自由出现. 由归纳假设,"
      (MB (Pf (&-> (&conj (Fi-conj $1 $k $Cbx_j) (Ci $sigma $beta $y))
                   (bra0 (&-> (Bi $beta $x_1 $..h $x_k $y) (Di $beta $x_1 $..h $x_k)))))
          ".")
      "令" (&sube $alpha^ $beta) ". 那么" (Pf (&-> $F^i (Fi-conj $1 $k $Cbx_j)))
      ", 并且由于" $F^i "蕴涵" $alpha "覆盖每个" $x_j ", 由IX, "
      (Pf (&-> $F^i (bra0 (&equiv (Di $alpha $x_1 $..h $x_k) (Di $beta $x_1 $..h $x_k)))))
      ". 因此,"
      (MB (Pf (&-> (&conj $F^i (Ci $sigma $beta $y) (&supe $beta $alpha^))
                   (bra0 (&-> (Bi $beta $x_1 $..h $x_k $y) (Di $alpha $x_1 $..h $x_k)))))
          ",")
      "{译注: 原文此处写作" (&sube $beta $alpha^) ", 与上文的" (&sube $alpha^ $beta)
      "不符, 应为笔误.} 因而" (Pf $A+) ".")
   (P (Case 9) " " $A "是" (&-> $D (Fa $b (app $B $b))) ", 并且是由"
      (&-> $D (app $B $b)) "得到的, 其中" $b "不在" $D "中自由出现. 与情形8类似.")
   (P "我们已经完成了" (&= $i $0) "时的证明. 对于" (&= $i $1) ", 还有两个情形.")
   (P (Case 10) " " $A "是" $BI "的实例. 那么" $A "具有形式"
      (&-> (&conj $B $C $D) (app $Q $nil)) ", 其中"
      (&= $B (Fa $d^1 (Ex $b^0 (app $G (Ap (OverBar $d) $b))))) ", " $G "无量词, "
      (&= $C (Fa $b^0 (bra0 (&-> (app $G $b) (app $Q $b))))) ", 且"
      (&= $D (Fa $b^0 (bra0 (&-> (Fa $c^0 (app $Q (&cat $b $c))) (app $Q $b)))))
      ". 在" $U_1 "中假设" $F^1 ", " $B^1 ", " $C^1 "和" $D^1 ". 由于"
      (&-> (Cp $0 #f $alpha $x) (Ex $y (appl $E_0 $alpha $x $S^y)))
      ", 由X, " $B^1 "蕴涵 (把" (G1 $beta $x_1 $..h $x_k $u) "写作" (G1 $beta $u) ")"
      (MB (Fa>= $beta $alpha^
                (Fa $y (bra0 (&-> (Cp $1 $1 $beta $y)
                                  (Ex $z (G1 $beta (Ap (OverBar $y) $S^z)))))))
          ",")
      "令" (&= $m (&+ $abs-a^ $1)) ". 那么若" (&supe $beta $alpha^) "且" (&= $abs-b $m)
      ", 由于" (Cp $1 $1 $beta $d_m) ", 有" (Ex $y (G1 $beta (Ap (OverBar $d_m) $S^y)))
      ". 每个这样的" $beta "都具有形式" (&cat $alpha^ $gamma) ", 其中对"
      (&<= $j $abs-a^) "有" (&= $beta_j $alpha^_j) ", 且" (&= $beta_m $gamma)
      ". {译注: 原文此处写作" (&= $beta_1 $alpha^_j) "和" (&= $beta_m+1 $gamma)
      ", 应为笔误: 由于" (&= $abs-b $m) ", 新增的分量是" $beta_m
      ", 它给" $d_m "指派值, 参见下面情形11中的" (Ap $d_m $S^x) ".} 由于" $G^1
      "是原始递归的, 我们可以定义一个原始递归谓词"
      (&= (appl $G_0 $alpha $z) (app $G_0 $z)) ", 它表示" $z "是一个序列数"
      (Seq $z_0 $..h $z_p-1) ", 并且存在" (&<= $u $z) ", 使得对所有满足"
      (&= (app (OverBar $gamma) $p) $z) "的" $gamma ", "
      (G1 (&cat $alpha^ $gamma) (Ap (OverBar $d_m) $S^u))
      ". {译注: 原文此处写作" (&<= $u $Z) ", 应为" (&<= $u $z) ".} 那么"
      (MBL "(1)" (Fa $gamma (Ex $x (app $G_0 (app (OverBar $gamma) $x)))))
      "令" (app $Q_0 $z) "表示" $z "是一个序列数" (Seq $z_0 $..h $z_p-1) "并且"
      (appl $Q^1 $alpha $x_1 $..h $x_k (Seq (^ $S $z_0) $..h (^ $S $z_p-1)))
      ". 那么" $C^1 "蕴涵"
      (MBL "(2)" (&-> (app $G_0 $z) (app $Q_0 $z)))
      "而" $D^1 "蕴涵"
      (MBL "(3)" (Fa $z (@ (&-> (Fa $u (app $Q_0 (&cat $z $u))) (app $Q_0 $z)))))
      "因此, 利用" $BI ", " (app $Q_0 $nil) ", 即" (^ (app $Q $nil) $1)
      ". 这就证明了" (Pf $A+) ".")
   (P (Case 11) " " $A "是" $AC00 "的实例. 也就是说, " $A "具有形式"
      (MB (&-> (Fa $b^0 (Ex $c^0 (appl $B $b^0 $c^0)))
               (Ex $d^1 (Fa $b^0 (appl $B $b^0 (Ap $d $b)))))
          ".")
      "假设" $F^1 "和" (^ (@ (Fa $b^0 (Ex $c^0 (appl $B $b $c)))) $1) ". 那么, 由于"
      (&-> (Cp $0 $0 $alpha $x) (Ex $z (appl $E_0 $alpha $x $S^z)))
      ", 由X得出"
      (MB (Fa $x (Ex $y (appl $B^1 $alpha^ $x_1 $..h $x_k $S^x $S^y))) ",")
      "因而由" $AC00 "得出"
      (MB (Ex $gamma (Fa $x (appl $B^1 $alpha^ $x_1 $..h $x_k $S^x (Num (app $gamma $x)))))
          ".")
      "令" (&= $beta (&cat $alpha^ $gamma)) ", 并令" (&= $m (&+ $abs-a^ $1) $abs-b) ". 那么"
      (MB (Fa $x (appl $B^1 $beta $x_1 $..h $x_k $S^x (Ap $d_m $S^x))) ";")
      "即" (^ (@ (Ex $d (Fa $b (appl $B $b (Ap $d $b))))) $1) ". 因此" (Pf $A+) ".")
   (P "这就完成了定理的证明.")
   (P "注意, 在" (^ $A $0) "的定义中, 我们有"
      (MB (&equiv (^ (@ (&= $s^tau $t^tau)) $0) (Ep $tau $0 $s* $t*)))
      "以及"
      (eqn*
       ((^ (@ (Ex $b^sigma (appl $B $a_1 $..h $a_k $b))) $0) $equiv
        (: (Ex $y (bra0 (&conj (Cp $sigma $0 $y) (appl (^ $B $0) $x_1 $..h $x_k $y)))) $comma))
       ((^ (@ (Fa $b^sigma (appl $B $a_1 $..h $a_k $b))) $0) $equiv
        (: (Fa $y (bra0 (&-> (Cp $sigma $0 $y) (appl (^ $B $0) $x_1 $..h $x_k $y)))) $semi)))
      "所以" (^ $A $0) "本质上是算术的. 这一情形的定理证明可以取一阶算术代替" $U_0
      "来给出. 实际给出的表述仅仅是为了尽可能地保持对两种解释的统一处理.")
   ((corollary)
    $T_i "是" $U_i "的保守扩张.")
   (P "令" (appl $A $b_1 $..h $b_k $d_1 $..h $d_m) "是" $U_i "中只有" $d1..dm "以及0变量"
      (&cm $b_1 $..h $b_k) "自由出现的公式. 令"
      (&= $beta $a1..am) "由" (&= (app $beta_0 $x) $m) ", 对"
      (&= $j (&cm $1 $..h $m)) "有" (&= $beta_j $alpha_j) ", 以及对" (&> $j $m)
      "有" (&= (app $beta_j $x) $0) "定义. 推论由下式在" $U_i "中的可推导性得出:"
      (MB (: $forall $x_1 $..h $x_k $alpha_1 $..h $alpha_m
             (brac (Tab "left"
                        (list (appl $A $x_1 $..h $x_k $alpha_1 $..h $alpha_m))
                        (list (: $equiv (Ai $a1..am $Sx1..Sxk $d1..dm)))))))
      "{译注: 原文此处把" $d_1 "误印为" $d ".} "
      "我们略去其证明中最难的部分, 即" $A "是原始递归项之间的数值等式"
      (&= $s^0 $t^0) "的情形. 显然只需对" (&= $s $b^0) "的情形证明它, 而这是通过对"
      $s "的归纳完成的. 若" $A "是" (&cm (&neg $B) (&disj $B $C) (&conj $B $C))
      "或" (&-> $B $C) ", 则" $A "的等价由" $B "和" $C "的等价得出. 令" $A "为"
      (Ex $b^0 (appl $B $b_1 $..h $b_k $b $d_1 $..h $d_m)) ". 由于"
      (&-> (Ci $0 $alpha $y) (Ex $z (appl $E_0 $alpha $y $S^z))) ", "
      (Ai $a1..am $Sx1..Sxk $d1..dm) "等价于"
      (Ex $z (Bi $a1..am $Sx1..Sxk $S^z $d1..dm))
      ", 所以同样, " $A "的等价由" $B "的等价得出. 对于"
      (&= $A (Fa $b^0 (app $B $b))) "也类似. 令" $A "为"
      (Ex $d (appl $B $b_1 $..h $b_k $d_1 $..h $d_m $d))
      ". 必要时通过改变" $B "中的约束变量, 我们可以假设" $d "就是" $d_m+1 ". "
      (Ai $a1..am $Sx1..Sxk (&cm $d_1 $..h $d_m+1)) "是"
      (MB (Ex>= $beta $a1..am
                (Ex $y (bra0 (&conj (Cp $1 $1 $beta $y)
                                    (Bi $beta $Sx1..Sxk $d1..dm $y)))))
          ".")
      "但由" $AC00 ", 若" (Cp $1 $1 $beta $y) ", 则存在" $gamma "使得对每个"
      $n ", " (&red_b (Ap $y $S^n) (Num (app $gamma $n))) ". 由此得出"
      (Ai $a1..am $Sx1..Sxk $d1..dm) "等价于"
      (MB (Ex $gamma (Bi (Seq $alpha_1 $..h $alpha_m $gamma) $Sx1..Sxk
                         (&cm $d_1 $..h $d_m+1)))
          ".")
      "因此, " $A "的等价同样由" $B "的等价得出. 对于"
      (&= $A (Fa $d^1 (app $B $d))) "也类似.")
   (P "这里需要选择公理, 因为在" $U_i "中, 1型变量取遍i.p.s., 但在" $T_i
      "的解释中, 它们取遍利用" $T_i "的运算由i.p.s.构造起来的所有1型泛函. "
      $AC00 "断言所有这样的泛函都外延地等于i.p.s..")
   (H2 "参考文献")
   (Bib
    (list "L. E. J. Brouwer, "
          (I "Über Definitionsbereiche von Funktionen")
          ", Mathematische Annalen, vol. 97 (1927), pp. 60-76.")
    (list "K. Gödel, "
          (I "Zur intuitionistischen Arithmetik und Zahlentheorie")
          ", Ergebnisse eines math. Koll., Heft. 4 für 1931-32 (1933), pp. 34-38.")
    (list "K. Gödel, "
          (I "Über eine bisher noch nicht benützte Erweiterung des finiten Standpunktes")
          ", Dialectica, vol. 12 (1958), pp. 280-287.")
    (list "A. Grzegorczyk, "
          (I "Recursive objects in all finite types")
          ", Fundamenta Mathematicae, vol. 54 (1964), pp. 73-93.")
    (list "S. C. Kleene, "
          (I "Countable functionals")
          ", Constructivity in mathematics, North Holland Publishing Co., Amsterdam, 1959, pp. 81-100.")
    (list "S. C. Kleene, "
          (I "Recursive functionals and quantifiers of finite type I")
          ", Transactions of the American Mathematical Society, vol. 91 (1959), pp. 1-56.")
    (list "G. Kreisel, "
          (I "Interpretation of classical analysis by means of constructive functionals of finite type")
          ", Constructivity in mathematics, North Holland Publishing Co., Amsterdam, 1959, pp. 101-128.")
    (list "G. Kreisel, "
          (I "Inessential extensions of Heyting's arithmetic by means of functionals of finite type")
          ", 本刊 (The Journal of Symbolic Logic), vol. 24, no. 3 (1959), p. 284 (摘要).")
    (list "C. Spector, "
          (I "Provably recursive functionals of analysis: A consistency proof of analysis "
             "by an extension of principles formulated in current intuitionistic mathematics")
          ", Recursive function theory, Proceedings of symposia in pure mathematics, "
          "American Mathematical Society, Providence, R.I., 1962, pp. 1-27.")
    (list "W. W. Tait, "
          (I "A second order theory of functionals of higher type")
          " (待发表)."))
   (H2 "附: J. Y. Girard的书评")
   (P "J. Y. Girard对本文的书评, 载于The Journal of Symbolic Logic, 第40卷第4期 (1975年12月), "
      "第624-625页. 书评中形如 (XXV 351) 的标注指The Journal of Symbolic Logic上的书评, "
      "即第XXV卷第351页.")
   (P "本文为系统" $T_0 "给出了一个模型, " $T_0 "就是Gödel的系统" $Typ
      " (XXV 351). 这些结果被推广到一个含有0型杆递归的系统" $T_1 "; " $T_1
      "的无量词部分是Spector的" (_ Σ $4) " (XXXII 128) 的一个真子系统. "
      "作者描述了一个函数符号的系统 (" $T_0 "的" (Em "项")
      "), 它们表示有穷类型的非直谓原始递归泛函. 这些项是由" $0 ", " $S
      " (后继), 有类型的组合子" $K "和" $P ", 以及所有有穷类型的非直谓递归" $R
      ", 通过应用得到的. 所考虑的所有项都有自然的定义方程; "
      "这些方程被用来定义同类型的项之间的 (非对称的) " (Em "转换") "关系" $sred ". "
      (Em "规范") "项是那些不能再被转换的项. 0型的规范项恰好是" (Em "数码") $S^n
      ". 作者证明了每个项都转换为一个 (唯一的) 规范项, 即" (Em "它的规范形式")
      ". 为了证明这一事实, 引入了遗传可计算的项 (" (Em "可转换项") "): "
      (&equiv (app $C_0 $a) (Ex $n (@ (&sred $a $S^n)))) "; "
      (&equiv (app (_ $C (&-> $sigma $tau)) $a)
              (Fa $b (@ (&-> (app $C_sigma $b) (app $C_tau (Ap $a $b))))))
      ". " (app $C_sigma $a) "读作" (Q $a "是" $sigma "型可转换的")
      ". 从每个项都可转换的证明, 可以推出每个项都有规范形式; "
      "规范形式的唯一性证明得非常简单, 因为" $sred "的限制很强. "
      (&= $s $t) "定义为" (Q $s "和" $t "有相同的规范形式")
      "; 这个关系显然是递归的. 由此就得到了" $T_0 "的模型. 事实上, 这个模型在理论" $U_0
      " (Heyting算术) 中是 (局部) 可定义的; 更精确地说, 可以把" $T_0 "解释到" $U_0
      "中; 此外" $T_0 "在" $U_0 "上是保守的. 作者利用了这样一个事实: 对每个具体的下标"
      $sigma ", 谓词" $C_sigma "都是算术地定义的. 由于Gödel解释把" $U_0 "解释到" $T_0
      "中, 这就绕成了一个圈. " $T_1 "以类似的方式处理; 在" $T_1 "和一个理论" $U_1
      "之间证明了保守扩张的结果. 本文的关键在于" $C_sigma "的定义. 注意谓词"
      (&= (appl $C $sigma $a) (app $C_sigma $a))
      "不是算术的. 由此得出, 正如从Gödel定理所预期的那样, 规范形式定理不能在" $U_0
      "中被整体地形式化. 然而, 对于" $T_0 "的那些用有限个递归符号构造起来的子系统"
      (_^ $T $0 (@ $n)) ", 可以利用" $U_0
      "中的局部反射原理证明规范形式定理, 读者可以自行确信这一点. "
      "使用组合子以及对" $sred "所加的限制都不是本质性的 (提示: 使用" $lambda
      "抽象, 并为该系统证明" (Q "Church-Rosser性质")
      "). 我们必须指出, 类型不为0的" (Q "规范") "项没有特定的含义 "
      "(与之相对, 0型的规范项是数码, 即整数). " $C_sigma
      "与Kreisel的遗传递归运算 (HRO) (Stanford课程讲义, 1958-59) 有一些联系. "
      "尽管HRO是" $T_0 "的一个模型 (例如参见下一篇书评), "
      "但并不能从这一事实推出定义方程对0型项是完全的. " $T_0
      "的定义方程的完全性已由Hanatani "
      "(" (I "Annals of the Japan Association for Philosophy of Science")
      ", vol. 3 no. 1 (1966), pp. 19-30) (独立于作者地) 证明, "
      "所用的想法与作者的完全不同, 即无类型演算和切消.")
   ))
