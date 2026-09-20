#lang racket
(provide functorial_semantics.html)
(require SMathML)
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (Ap . x*) (apply : x*))
(define (&SSSS^ x) (^ $SSSS (@ x)))
(define $SSSS^A (&SSSS^ $A:bold))
(define $SSSS^B (&SSSS^ $B:bold))
(define $SSSS^f (&SSSS^ $f))
(define $ast (Mo "*"))
(define $TTTT^* (^ $TTTT $ast))
(define $K^* (^ $K $ast))
(define $Sem $SSS)
(define $Str (^^ $SSS (Mo "^")))
(define $U_A:bold (_ $U $A:bold))
(define $U_B:bold (_ $U $B:bold))
(define $XXX^ (&prime $XXX))
(define $Hom (Mi "Hom"))
(define $? (Mo "?"))
(define $f_0/f_1 (Munderover $rrarr $f_1 $f_0))
(define functorial_semantics.html
  (TnTmPrelude
   #:title "代数理论的函子语义"
   #:css "styles.css"
   (H1. "代数理论的函子语义")
   (P "F. William Lawvere (Reed学院, 俄勒冈州波特兰). "
      "原文标题为" (Q "Functorial Semantics of Algebraic Theories")
      ", 由Saunders Mac Lane于1963年9月23日推荐, "
      "发表于Proceedings of the National Academy of Sciences 50 (1963), 第869&ndash;872页.")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("algebraic theory" "代数理论")
     ("n-ary operation" "n元运算")
     ("presentation" "展示")
     ("equational class (variety)" "等式类 (簇)")
     ("algebra of type A" "类型为A的代数")
     ("underlying set (functor)" "底集 (函子)")
     ("algebraic functor / algebraic category" "代数函子 / 代数范畴")
     ("algebraic semantics / algebraic structure" "代数语义 / 代数结构")
     ("adjoint (functor)" "伴随 (函子)")
     ("monoid ring / enveloping algebra" "幺半群环 / 包络代数")
     ("abelianization" "Abel化")
     ("covariant extension of rings" "环的协变扩张")
     ("special (Jordan algebra)" "特殊的 (Jordan代数)")
     ("map" "态射")
     ("full category" "完全范畴")
     ("equalizer / coequalizer" "等化子 / 余等化子")
     ("inverse limit / direct limit" "逆极限 / 正极限")
     ("regular epimap" "正则满态射")
     ("precongruence / congruence" "前同余 / 同余")
     ("abstractly finite" "抽象有限")
     ("G-surjective" "G满射的")
     ("regular projective generator" "正则投射生成元")
     ("finite support" "有限支撑")
     ("involution / trace" "对合 / 迹")
     ("quasi-primitive" "拟本原")
     ("torsion-free / torsion subgroup" "无挠 / 挠子群"))
    'align "center")
   (H2 "正文")
   (P "在1945年引入范畴论时 [1], Eilenberg和Mac Lane提出了将一般代数系统的研究"
      (Q "函子化") "的可能性. 作者已经完成了这一纲领的最初几步, "
      "其中大量使用了伴随函子的理论, 这一理论由Kan [3] 引入, 并由Freyd [2] 加以改进. "
      "在某些方向上可以达到非常高程度的有用的一般性; 例如, 自由代数, 张量代数, "
      "幺半群环, Lie代数的包络代数, 群的Abel化, 以及模的环的协变扩张, "
      "这些构造都可以统一地看作" (Q "代数") "函子的伴随, 而我们证明了这样的伴随"
      (Em "总是") "存在. 此外, 通过把" (Q "语义") "本身形式化为一个函子并证明它有一个伴随, "
      "我们能够给出代数的等式类 (视为抽象范畴) 的一个新刻画, "
      "并且为许多非代数的范畴和函子的部分分析提供一个典范的工具.")
   (P "所谓" (Em "代数理论") ", 我们指的是一个小范畴" $A:bold ", 其对象是自然数"
      (&cm $0 $1 $2 $..h) ", 并且其中每个对象" $n "都是对象" $1 "与自身的"
      $n "次范畴直积. 所谓" $A:bold "的一个" (Em $n "元运算") ", 指的是" $A:bold
      "中的任意态射" (&-> $n $1) ". 由于" $n "是一个积, 投影"
      (func (_^ $pi $i (@ $n)) $n $1) ", " (&= $i (&cm $0 $1 $..h (&- $n $1)))
      "在任何代数理论中对每个" $n "总是" $n "元运算, 但一般来说还会有更多. "
      "代数理论" $A:bold "中的态射" (&-> $n $m) "与" $A:bold "的" $n "元运算的"
      $m "元组一一对应. 任何代数结构概念 (例如群, 给定环上的模, Jordan代数, 格等) 的"
      (Q "展示") ", 若它包含一集表示有限元运算的符号, "
      "以及一集联系复合运算的等式 (= 恒等式), 都确定一个代数理论; "
      "反过来, 每个代数理论都有这样的展示. 所谓代数理论之间的映射, "
      "我们理解为保持积并把" $1 "映为" $1 "的函子. 于是, 代数理论以及它们之间的映射构成一个范畴"
      $TTTT ".")
   (P "每个代数理论" $A:bold "确定一个大范畴" $SSSS^A ", 其对象的类恰好是类型为" $A:bold
      "的所有代数构成的等式类 (簇), 其态射是它们之间的所有 (into) 同态. "
      "类型为" $A:bold "的代数可以看作一个从" $A:bold "到集合范畴的保积函子" (&-> $A:bold $SSSS)
      "; 于是代数的同态恰好就是这样的函子之间的自然变换. 如果" $A:bold "是"
      (Em "仅有") "投影作为" $n "元运算的代数理论 (即" $A:bold
      "等价于有限集范畴的对偶), 那么代数范畴" $SSSS^A "就是集合范畴" $SSSS
      ". 代数理论的每个态射" (func $f $A:bold $B:bold) "以一种显然的方式确定一个保持底集的函子"
      (func $SSSS^f $SSSS^B $SSSS^A) ", 即满足" (&= $U_B:bold (Ap $SSSS^f $U_A:bold)) ", 其中"
      (func $U_A:bold $SSSS^A $SSSS) ", " (func $U_B:bold $SSSS^B $SSSS)
      "是底集函子 (注意我们书写复合的顺序). 我们把任何形如" $SSSS^f "的函子称为"
      (Em "代数函子") ", 把任何形如" $SSSS^A "的范畴称为" (Em "代数范畴")
      ". 任何代数理论" $A:bold "都等价于其相应的代数范畴中由有限生成自由代数构成的完全范畴的对偶.")
   ((theorem)
    "每个代数函子都有一个伴随.")
   (P "例如, (有单位元的) 环范畴和幺半群范畴都是代数的, "
      "而把每个环映为由相同元素仅在乘法下构成的幺半群的函子是一个代数函子. "
      "这个函子的伴随就是众所周知的幺半群环构造. 这个定理的其他实例已在第一段中提到. "
      "注意, 对于" $TTTT "中的" (func $f $A:bold $B:bold) ", 从" $SSSS^A "上的恒等函子到"
      (Ap $F $SSSS^f) "的自然变换 (其中" $F "是" $SSSS^f
      "的伴随) 不一定是单态射 (例如, 并非每个Jordan代数都是特殊的"
      -- "另一方面, 每个分配格都可以嵌入一个Boole环); 刻画使之成立的那些" $f
      "将为代数中的大量问题提供统一的解答" -- "例如, 一个代数何时可以扩大到包含给定方程的一个根?")
   (P "如果我们记" (&= (Ap $A:bold $Sem) $U_A:bold) ", " (&= (Ap $f $Sem) $SSSS^f)
      ", 就得到一个函子" $Sem ", 我们称之为" (Em "代数语义") "; "
      $Sem "的定义域是代数理论范畴的对偶" $TTTT^* ", 而我们取其陪域为范畴" $KKKK
      ", 其对象是定义域范畴任意, 陪域为集合范畴的函子" (func $U $XXX $SSSS)
      ", 唯一的限制是对每个自然数" $n ", 所有自然变换" (&-> $U^n $U)
      "的类是小的, 其中" $U^n "把每个" $X "映为" (Ap $X $U) "的第" $n
      "次笛卡尔幂; " $KKKK "中的态射" (func $T $U $U^) "是任何满足"
      (&= $U (Ap $T $U^)) "的函子" (func $T $XXX $XXX^) ".")
   ((theorem)
    "代数语义有一个伴随" (func $Str $KKKK $TTTT^*) " (我们称之为" (Em "代数结构")
    "), 而且" (Ap $Sem $Str) "自然等价于" $TTTT^* "的恒等函子. 明确地说, 对于"
    $KKKK "中的任意" $U ", 代数理论" (Ap $U $Str) "的" $n "元运算就是自然变换"
    (&-> $U^n $U) ".")
   (P "因此, 任何配备了一个" (Q "底集函子") $U "的范畴" $XXX "都确定一个代数范畴"
      (&SSSS^ (Ap $U $Str)) "以及一个保持底集的函子" (func Φ $XXX (&SSSS^ (Ap $U $Str)))
      ", 并且给定任何其他这样的函子" (func Ψ $XXX $SSSS^A) ", 存在" $TTTT "中唯一的"
      (func $f $A:bold (Ap $U $Str)) "使得" (&= Ψ (Ap Φ $SSSS^f))
      ". 此外, 定义一个代数范畴的那些运算与其底集函子上的自然运算之间存在自然的一一对应. "
      "因此, 函子" $Str "在应用于非代数范畴上的" (Q "底集函子")
      "时最为有趣. 例如, 如果取" $XXX "为集合范畴的对偶, " $U
      "为 (反变的) 幂集函子, 那么" $U "的代数结构就是Boole代数的理论, 而" Φ
      "把每个集合映为其子集构成的Boole代数. 再如, 如果取" $U
      "为这样的函子: 它把每个群" $G "映为" $G "上所有具有有限支撑的整数值函数的集合, "
      "并把每个群同态" (func $g $G $G^) "映为由"
      (MB (&= (Ap (@ $x^) (@ $f) (@ (Ap $g $U)))
              (: $sum (setI (Ap $x $f) (&= (Ap $x $g) $x^)))))
      "(对" (∈ $f (Ap $G $U)) ", " (∈ $x^ $G^) ") 定义的函数"
      (func (Ap $g $U) (Ap $G $U) (Ap $G^ $U)) ", 那么" (Ap $U $Str)
      "是环的理论的一个扩张, 它包含两个额外的一元运算" (Q "对合") "和" (Q "迹") ".")
   (P "上面的定理蕴含: 一个范畴" $XXX "等价于某个代数范畴" (Em "当且仅当")
      "它具有某个底集函子" $U ", 使得上面描述的特定函子" (func Φ $XXX $SSSS^A)
      "是一个等价, 其中" (&= $A:bold (Ap $U $Str)) ". 在这种情况下, 我们实际上必须有"
      (&= $U (appl $Hom $G $?)) ", 其中" $G "是" $XXX "中的一个对象, 使得"
      (Ap $G Φ) "是一个生成元上的自由" $A:bold
      "代数. 这些观察使我们能够在下面的定理中完全刻画代数范畴. 我们先定义一些术语.")
   (P "所谓范畴" $XXX "中一对态射"
      (MB (: $X $f_0/f_1 $Y))
      "的" (Em "等化子") "和" (Em "余等化子") ", 我们分别指的是上面这个图表在Kan [3] 意义下的逆极限"
      (func $j $K $X) "和正极限" (func $p $Y $K^*) ". 一个态射" $p "称为"
      (Em "正则满态射") ", 当且仅当它是某一对态射的余等化子. 一个范畴"
      (Em "有有限极限") ", 当且仅当它有一个初始对象和一个终对象, "
      "并且所有可能的二元积和余积, 以及所有可能的等化子和余等化子都存在. "
      "如上的一对" (&cm $f_0 $f_1) "称为一个" (Em "前同余") ", 当且仅当相应的"
      (func $f $X (&c* $Y $Y)) "是单的, 并且在显然的意义下是自反, 对称和传递的; "
      "这一对态射称为一个" (Em "同余") ", 当且仅当" $f "是一对态射"
      (tupa0 (Ap $pi_0 $p) (Ap $pi_1 $p)) "的等化子, 其中"
      (func $pi_i (&c* $Y $Y) $Y) "是投影, 而" $p "是" (tupa0 $f_0 $f_1)
      "的余等化子. 在有有限极限的范畴中, 每个同余都是前同余, 而在任何代数范畴中, 反过来也成立.")
   (P "范畴" $XXX "中的一个对象" $G "是" (Em "抽象有限")
      "的, 当且仅当以下三个条件成立: (a) 对每个对象" $X ", 态射" (&-> $G $X)
      "的类" (appl $Hom $G $X) "是小的 (即是一个" (Q "集合") "); (b) 对每个小的类"
      $I ", " $I "重余积 (= 自由积) " (&d* $I $G) "存在; (c) 任何态射"
      (&-> $G (&d* $I $G)) "都经过某个" (&d* $I^ $G) "分解, 其中"
      (&sub $I^ $I) "且" $I^ "是有限的. " $XXX "中的一个态射" (func $f $Y $Z)
      "是" (Em $G "满射的") ", 当且仅当每个态射" (&-> $G $Z) "都经过" $f
      "分解. 一个对象" $G "是一个" (Em "正则投射生成元") ", 当且仅当" $G
      "满射的态射恰好是正则满态射.")
   ((theorem)
    "设" $XXX "是具有以下性质的范畴: (0) " $XXX "有有限极限, (1) " $XXX
    "有一个抽象有限的正则投射生成元" $G ". 那么存在一个代数理论" $A:bold
    "和一个完全, 忠实且有伴随的函子" (func Φ $XXX $SSSS^A) ", 并且" $XXX
    "中的自由对象与" $SSSS^A "中的自由对象相一致 (即"
    (&= (Ap (@ (&d* $I $G)) Φ) (&d* $I (@ (Ap $G Φ)))) "). 此外, " Φ
    "是一个等价当且仅当 (2) " $XXX "中的每个前同余都是同余. 条件0, 1, 2是"
    $XXX "等价于某个代数范畴的充分必要条件.")
   (P "这个定理与J. R. Isbell发现的一个未发表的定理密切相关, 该定理刻画了"
      (Q "拟本原") "的代数范畴; Isbell还指出, 我对上述定理的原始证明可以简化, "
      "只需注意到在条件0和1下, 对于" $XXX "中的" $X ", " (Ap $X Φ)
      "的每个子代数本身都具有" (Ap $X^ Φ) "的形式. 满足0和1但不满足2的一个范畴是所有无挠Abel群的范畴; "
      "在这种情况下, " Φ "的伴随就是商掉挠子群.")
   ((corollary)
    "如果" $XXX "是一个代数范畴, 而" $CCC
    "是任意一个只有有限多个对象的小范畴, 那么由函子" (&-> $CCC $XXX)
    "及其间的自然变换构成的完全范畴" (^ $XXX $CCC) "本身等价于一个代数范畴.")
   (P "这个推论的证明需要把一个函子的底集解释为所涉及的那些对象的底集的积. 当"
      $CCC "恰好只有一个对象时, " $CCC
      "是一个幺半群, 而这个推论指的就是一个幺半群通过一个代数的自同态作用于其上, "
      "从而形成一个新代数这一众所周知的概念.")
   ((corollary)
    "一个Abel范畴是代数的, 当且仅当它是某个有单位元的结合环上所有模的范畴.")
   (P "这立即从Freyd的一个定理 [2] 推出; 上述定理的条件2在Abel范畴中总是满足的. "
      "这两个推论蕴含其存在的那些环的性质正在研究之中 [4].")
   (P (B "原注"))
   (P "本文是作者为部分满足Columbia大学哲学博士学位的要求而提交的学位论文的部分摘要. "
      "作者感谢Eilenberg, Mac Lane和Freyd教授给予的启发和鼓励.")
   (P (B "参考文献")
      (Ol (Li "Eilenberg, S., and S. Mac Lane, "
              (Q "General theory of natural equivalences")
              ". Trans. Amer. Math. Soc., 58, 231&ndash;294 (1945).")
          (Li "Freyd, P. J., thesis: Functor Theory. Princeton University, 1960.")
          (Li "Kan, D. M., " (Q "Adjoint functors")
              ". Trans. Amer. Math. Soc., 87, 294&ndash;329 (1958).")
          (Li "Lawvere, F. W., " (Q "The convolution ring of a small category")
              ". Notices Amer. Math. Soc., 10, 280 (1963); "
              "Errata, Notices Amer. Math. Soc., 10, 516 (1963).")))
   ))
