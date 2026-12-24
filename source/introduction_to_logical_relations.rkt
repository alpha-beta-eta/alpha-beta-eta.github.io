#lang racket
(provide introduction_to_logical_relations.html)
(require SMathML "introduction_to_logical_relations_defs.rkt"
         "introduction_to_logical_relations_p1.rkt"
         "introduction_to_logical_relations_p2.rkt"
         "introduction_to_logical_relations_p3.rkt")
(define front
  (list
   (P "Lau Skorstengaard (奥胡斯大学). 原文标题为"
      (Q "An Introduction to Logical Relations: Proving Program Properties Using Logical Relations")
      ", 2019年7月26日 (arXiv:1907.11133).")
   (H2 "翻译术语对照")
   (SimpleTable
    ("英文" "中文")
    ("logical predicate / logical relation" "逻辑谓词 / 逻辑关系")
    ("strong normalization / strongly normalizing" "强规范化 / 强规范化的")
    ("type safety / semantic type safety" "类型安全性 / 语义类型安全性")
    ("value interpretation / expression interpretation" "值解释 / 表达式解释")
    ("rule of thumb" "经验法则")
    ("introductory form / elimination form" "引入形式 / 消去形式")
    ("irreducible / stuck / go wrong" "不可归约的 / 卡住 / 出错")
    ("progress / preservation / subject reduction" "进展 / 保持 / 主体归约")
    ("fundamental property" "基本性质")
    ("compatibility lemma / compositionality" "相容性引理 / 组合性")
    ("parametricity / free theorem" "参数性 / 免费定理")
    ("representation independence" "表示独立性")
    ("information flow control / non-interference / side channel" "信息流控制 / 无干扰性 / 侧信道")
    ("program context / hole / plug" "程序上下文 / 洞 / 填充")
    ("contextual equivalence / observational equivalence" "上下文等价 / 观察等价")
    ("relational substitution" "关系代换")
    ("universal type / existential type" "全称类型 / 存在类型")
    ("package / witness type" "包 / 见证类型")
    ("iso-recursive type" "同构递归类型")
    ("step-indexing / step-indexed" "步索引 / 步索引的")
    ("monotonicity / downwards closure" "单调性 / 向下封闭性")
    ("world / future world" "世界 / 未来世界")
    ("heap satisfaction" "堆满足")
    ("location / allocation / dereference" "位置 / 分配 / 解引用")
    ("configuration" "格局")
    ("semantic type / recursive domain equation" "语义类型 / 递归domain方程")
    ("non-expansive" "非扩张的")
    ("well-founded / canonical form" "良基的 / 典范形式")
    ("evaluation context / typing context / type environment" "求值上下文 / 定型上下文 / 类型环境")
    ("Landin's knot" "Landin之结"))))
(define introduction_to_logical_relations.html
  (apply
   TnTmPrelude
   #:title "逻辑关系引论"
   #:css "styles.css"
   (H1. "逻辑关系引论")
   (append front
           introduction_to_logical_relations_p1
           introduction_to_logical_relations_p2
           introduction_to_logical_relations_p3)))
