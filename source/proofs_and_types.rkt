#lang racket
(provide proofs_and_types.html)
(require SMathML "proofs_and_types_defs.rkt"
         "proofs_and_types_ch1.rkt"
         "proofs_and_types_ch2.rkt"
         "proofs_and_types_ch3.rkt"
         "proofs_and_types_ch4.rkt"
         "proofs_and_types_ch5.rkt"
         "proofs_and_types_ch6.rkt"
         "proofs_and_types_ch7.rkt"
         "proofs_and_types_ch8.rkt"
         "proofs_and_types_ch9.rkt"
         "proofs_and_types_ch10.rkt"
         "proofs_and_types_ch11.rkt"
         "proofs_and_types_ch12.rkt"
         "proofs_and_types_ch13.rkt"
         "proofs_and_types_ch14.rkt"
         "proofs_and_types_ch15.rkt"
         "proofs_and_types_appA.rkt"
         "proofs_and_types_appB.rkt"
         "proofs_and_types_bib.rkt")
(define front
  (list
   (P "Jean-Yves Girard著, Paul Taylor和Yves Lafont英译并撰写附录. 原书名为" (I "Proofs and Types")
      ", Cambridge University Press 1989年出版 (Cambridge Tracts in Theoretical Computer Science 7), "
      "1990年重印时作了少量更正, 本译文依据的是2003年的网络重印版.")
   (H2 "翻译术语对照")
   (SimpleTable
    ("英文" "中文")
    ("sense / denotation" "涵义 / 指称")
    ("connector" "联结词")
    ("integer" "整数 (本书中即自然数)")
    ("natural deduction / sequent calculus" "自然演绎 / 相继式演算")
    ("introduction / elimination" "引入 / 消去")
    ("hypothesis / to discharge / parcel of hypotheses" "假设 / 解除 / 假设包")
    ("principal premise" "主前提")
    ("conversion / redex / contractum" "转换 / 可约式 / 缩约式")
    ("normal form / head normal form" "规范形式 / 头规范形式")
    ("weak / strong normalisation" "弱 / 强规范化")
    ("degree" "度")
    ("exchange / weakening / contraction" "交换 / 削弱 / 收缩")
    ("cut / cut elimination (Hauptsatz)" "切 / 切消 (Hauptsatz)")
    ("subformula property" "子公式性质")
    ("reducibility / reducibility candidate / neutral" "可归约性 / 可归约性候选 / 中性的")
    ("coherence space / web / token" "coherence空间 / 网 / token")
    ("coherence / incoherence" "相干 / 不相干")
    ("clique" "团")
    ("stable function / trace / Berry order" "稳定函数 / 迹 / Berry序")
    ("pullback" "拉回")
    ("direct product / direct sum / lifted sum" "直积 / 直和 / 提升和")
    ("directed union" "定向并")
    ("commuting conversion" "交换转换")
    ("parasitic formula" "寄生公式")
    ("universal abstraction / application" "全称抽象 / 全称应用")
    ("inductive type / free structure" "归纳类型 / 自由结构")
    ("linear implication / linear negation" "线性蕴涵 / 线性否定")
    ("linearisation / tensor product / par" "线性化 / 张量积 / par")
    ("of course / why not" "of course / why not (保留英文)")
    ("resolution" "归结")
    ("representable / provably total function" "可表示函数 / 可证明全函数")
    ("second order arithmetic" "二阶算术")
    ("realisability / junk" "可实现性 / 垃圾")
    ("rigid embedding" "刚性嵌入")
    ("variable coherence space / uniformity" "可变coherence空间 / 均匀性")
    ("total / totality" "全的 / 全性")
    ("proof structure / proof net / long trip" "证明结构 / 证明网 / 长行程")
    ("multiplicative / additive / exponential" "乘性 / 加性 / 指数性"))
   (H2 "序言")
   (P "这本小书来源于1986&ndash;7学年秋季学期在Universit&eacute; Paris VII开设的一门关于类型化"
      $lambda "演算的短期研究生课程. 它并不打算成为百科全书式的" -- "例如, Church-Rosser定理就没有证明" --
      "而且主题的选取其实相当随意.")
   (P "我们需要一些非常基本的逻辑知识, 但是我们绝不会陷入乏味的细节. 之后读一本证明论的书, 例如"
      (Cite* "Gir") ", 或许有助于补全那些欠缺的信息.")
   (P "如果没有Yves Lafont和Paul Taylor对于翻译 (并且在许多情形下是重写) 这些讲义的兴趣, "
      "它们绝不会达到一本书的标准. 例如, Yves Lafont重新组织了第" (SecRef "6")
      "章, Paul Taylor重新组织了第" (SecRef "8") "章, 而且有几节被扩展成了详细的附录.")
   (P "译者想要感谢Luke Ong, Christine Paulin-Mohring, Ramon Pino, Mark Ryan, Thomas Streicher, "
      "Bill White和Liz Wolf对于较早的草稿的建议和详细更正, 还要感谢Samson Abramsky在整个项目中给予的鼓励.")
   (P "在" (Em "重印本") "中, 第140页上的一个开放问题已经得到了解决.")))
(define proofs_and_types.html
  (apply
   TnTmPrelude
   #:title "证明与类型 (全译)"
   #:css "styles.css"
   (H1. "证明与类型")
   (append
    front
    proofs_and_types_ch1
    proofs_and_types_ch2
    proofs_and_types_ch3
    proofs_and_types_ch4
    proofs_and_types_ch5
    proofs_and_types_ch6
    proofs_and_types_ch7
    proofs_and_types_ch8
    proofs_and_types_ch9
    proofs_and_types_ch10
    proofs_and_types_ch11
    proofs_and_types_ch12
    proofs_and_types_ch13
    proofs_and_types_ch14
    proofs_and_types_ch15
    proofs_and_types_appA
    proofs_and_types_appB
    proofs_and_types_bib)))
