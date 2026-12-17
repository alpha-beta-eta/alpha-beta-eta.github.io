#lang racket
(provide hott_rijke.html)
(require SMathML "hott_rijke_defs.rkt"
         "hott_rijke_p1.rkt" "hott_rijke_p2.rkt" "hott_rijke_p3.rkt"
         "hott_rijke_p4.rkt" "hott_rijke_p5.rkt" "hott_rijke_p6.rkt"
         "hott_rijke_p7.rkt" "hott_rijke_p8.rkt" "hott_rijke_p9.rkt"
         "hott_rijke_p10.rkt" "hott_rijke_p11.rkt" "hott_rijke_p12.rkt"
         "hott_rijke_p13.rkt" "hott_rijke_p14.rkt")
(define front
  (list
   (P "Egbert Rijke. 原文标题为" (Q "Introduction to Homotopy Type Theory")
      ", arXiv:2212.11082v1, 2022年12月21日. 这是剑桥大学出版社出版前的预印版本.")
   (H2 "翻译术语对照")
   (SimpleTable
    ("英文" "中文")
    ("identity type" "相等类型")
    ("identification" "identification (不译)")
    ("judgment / judgmental equality" "判断 / 判断相等")
    ("context" "上下文")
    ("type family / section / fiber" "类型族 / 截面 / 纤维")
    ("generic judgment thesis" "一般判断论题")
    ("substitution / weakening" "替换 / 弱化")
    ("generic element / variable rule" "泛元素 / 变量规则")
    ("constant family / trivial family" "常值族 / 平凡族")
    ("derivation / derivable" "推导 / 可推导的")
    ("interchange rule" "交换规则")
    ("formation / introduction / elimination / computation rule" "形成 / 引入 / 消去 / 计算规则")
    ("congruence rule" "同余规则")
    ((Span "dependent function type / " Π "-type") (Span "依赖函数类型 / " Π "-类型"))
    ("evaluation" "求值")
    ("domain / codomain" "定义域 / 陪域")
    ("type former" "类型形成子")
    ("univalence axiom / univalent" "泛等公理 / 泛等的")
    ("contractible" "可缩的")
    ("path induction / transport" "路径归纳 / 传送")
    ("action on paths" "在路径上的作用")
    ("concatenation / inverse" "连接 / 逆")
    ("homotopy / whiskering" "同伦 / 须化")
    ("section / retraction / retract" "截面 / 收缩 / 收缩核")
    ("bi-invertible / coherently invertible" "双可逆的 / 相干可逆的")
    ("3-for-2 property" "3-for-2性质")
    ("singleton induction" "单点归纳")
    ("identity system" "相等系统")
    ("fundamental theorem of identity types" "相等类型的基本定理")
    ("embedding / structure identity principle" "嵌入 / 结构相等原理")
    ("proposition / subtype / set" "命题 / 子类型 / 集合")
    ("truncation level / k-type" "截断层级 / k-类型")
    ("function extensionality" "函数外延性")
    ("universal property" "泛性质")
    ("precomposition / postcomposition" "前复合 / 后复合")
    ("propositional truncation / set truncation" "命题截断 / 集合截断")
    ("inhabited" "有居留元的")
    ("image / surjective" "像 / 满射的")
    ("counting / finite type" "计数 / 有限类型")
    ("propositional extensionality" "命题外延性")
    ("set quotient / equivalence relation" "集合商 / 等价关系")
    ("small / locally small" "小的 / 局部小的")
    ("pointed type / loop space" "带点类型 / 圈空间")
    ("concrete / abstract group" "具体群 / 抽象群")
    ("torsor" "挠子")
    ("W-type / well-founded" "W-类型 / 良基的")
    ("universal type family" "泛类型族")
    ("universal cover / descent data" "万有覆叠 / 下降数据")
    ("encode-decode method" "编码-解码方法"))))
(define hott_rijke.html
  (apply
   TnTmPrelude
   #:title "同伦类型论引论"
   #:css "styles.css"
   (H1. "同伦类型论引论")
   (append front
           hott_rijke_p1 hott_rijke_p2 hott_rijke_p3
           hott_rijke_p4 hott_rijke_p5 hott_rijke_p6
           hott_rijke_p7 hott_rijke_p8 hott_rijke_p9
           hott_rijke_p10 hott_rijke_p11 hott_rijke_p12
           hott_rijke_p13 hott_rijke_p14)))
