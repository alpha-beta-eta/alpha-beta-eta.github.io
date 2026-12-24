#lang racket
(provide thunk:categorical_logic.html)
(require SMathML "catl_defs.rkt"
         "catl_p1.rkt" "catl_p2.rkt" "catl_p3.rkt" "catl_p4.rkt" "catl_p5.rkt"
         "catl_p6.rkt" "catl_p7.rkt" "catl_p8.rkt" "catl_p9.rkt")
(define front
  (list
   (P "Andrew M. Pitts (Cambridge University Computer Laboratory). 原文标题为"
      (Q "Categorical Logic") ", 是为Handbook of Logic in Computer Science第6卷 "
      "(S. Abramsky, D. M. Gabbay, T. S. E. Maibaum编, Oxford University Press) 所写的一章, "
      "本译文依据的版本日期为1995年5月18日.")
   (H2 "翻译术语对照")
   (SimpleTable
    ("英文" "中文")
    ("categorical logic / categorical semantics" "范畴逻辑 / 范畴语义")
    ("equational logic / predicate logic" "等式逻辑 / 谓词逻辑")
    ("signature / sort / function symbol / relation symbol" "签名 / 种类 / 函数符号 / 关系符号")
    ("context" "上下文")
    ("term-in-context / equation-in-context" "上下文中的项 / 上下文中的等式")
    ("formula-in-context / sequent" "上下文中的公式 / 相继式")
    ("algebraic theory / Th-algebra" "代数理论 / Th-代数")
    ("structure / satisfy / satisfaction" "结构 / 满足 / 满足关系")
    ("environment" "环境")
    ("internal language" "内语言")
    ("generalized element (at stage I) / global element" "(阶段I的)广义元素 / 全局元素")
    ("well-pointed" "良点的")
    ("diagram-chasing" "图追踪")
    ("term-model construction" "项模型构造")
    ("sconing / glueing" "sconing / 粘合")
    ("theory-category correspondence" "理论-范畴对应")
    ("categorical datatype" "范畴数据类型")
    ("formation / introduction / elimination / equality rule" "形成 / 引入 / 消去 / 等式规则")
    ("disjoint union type / product type / function type" "无交并类型 / 积类型 / 函数类型")
    ("inductive type / computation type" "归纳类型 / 计算类型")
    ("stable coproduct / distributive category" "稳定余积 / 分配范畴")
    ("cartesian closed category" "笛卡尔闭范畴")
    ("natural number object / parameterized" "自然数对象 / 带参数的")
    ("strong monad / strength" "强单子 / 强度")
    ("change of category" "范畴的变换")
    ("classifying category" "分类范畴")
    ("generic model" "泛型模型")
    ("hyperdoctrine" "超教义")
    ("prop-category / C-property" "prop-范畴 / C-性质")
    ("pullback (along f)" "(沿f的)拉回")
    ("structural rules (Weaken, Contract, Exchange, Id, Cut, Subst)" "结构规则 (弱化, 收缩, 交换, 恒等, 切, 代换)")
    ("propositional connective / quantification" "命题联结词 / 量化")
    ("Beck-Chevalley condition / Frobenius reciprocity" "Beck-Chevalley条件 / Frobenius互反律")
    ("subobject / monomorphism" "子对象 / 单态射")
    ("Heyting algebra" "Heyting代数")
    ("dependent type / dependent product" "依赖类型 / 依赖积")
    ("generalized algebraic theory" "广义代数理论")
    ("type-category / category with attributes" "类型范畴 / 带属性的范畴")
    ("indexed type / total object / projection morphism" "索引类型 / 全对象 / 投影态射")
    ("display map / comprehension" "显示映射 / 概括")
    ("global section / monogenic" "全局截面 / 单值的")
    ("essentially algebraic theory / lim-theory" "本质代数理论 / lim理论")
    ("lex category / category with finite limits" "lex范畴 / 有有限极限的范畴")
    ("topos / effective topos" "topos / 能行topos"))))
(define (thunk:categorical_logic.html)
  (parameterize ([parameter:format-num format-num])
  (apply
   TnTmPrelude
   #:title "范畴逻辑"
   #:css "styles.css"
   (H1. "范畴逻辑")
   (append
    front
    catl_p1
    catl_p2
    catl_p3
    catl_p4
    catl_p5
    catl_p6
    catl_p7
    catl_p8
    catl_p9))))
