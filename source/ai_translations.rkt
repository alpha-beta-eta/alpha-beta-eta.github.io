#lang racket
(provide ai_translations.html)
(require SMathML "utils.rkt")
(define ai_translations.html
  (Prelude
   #:title "AI翻译"
   #:css "styles.css"
   (H1 "AI翻译")
   (columnize
    (TITLE "会话类型与邮箱类型 第1讲" "session_mailbox_01.html")
    (TITLE "会话类型与邮箱类型 第2讲" "session_mailbox_02.html")
    (TITLE "编程语言中的控制结构" "control_structures.html")
    (TITLE "HOT编译" "hot.html")
    (TITLE "使用抽象了的解释器来理解抽象解释" "ai.html")
    (TITLE "(余)代数与(余)归纳教程" "coalgebra_tutorial.html")
    (TITLE "幺半群的并行乐趣" "map_monoid_reduce.html")
    (TITLE "动机同伦论的直觉性介绍" "voevodsky_motivic.html")
    (H2 (A (Math $lambda) "演算与" (Math $lambda) "计算器"
           #:attr* '((href "lambda_calc.html"))))
    (TITLE "用基于求值的规范化检查依赖类型: 教程" "nbe.html")
    (TITLE "高效而富有洞见的泛化" "generalization.html")
    (TITLE "代数理论的函子语义" "functorial_semantics.html")
    (TITLE "操作系统中的定界延续" "context_OS.html")
    (TITLE "一种面向时空可组合性的编程范式" "cordis_paper_zh.html")
    (TITLE "没有单子的效应: 非确定性" "nondet_paper.html")
    (TITLE "求值器与抽象机之间的函数式对应" "evaluators_abstract_machines.html")
    (TITLE "塔之谜揭晓: 对反射塔的一个非反射式描述" "mystery_tower.html")
    (TITLE "代数数据类型与模式匹配" "datatypes.html")
    (TITLE "为什么高阶逻辑是规约和验证硬件的好形式体系" "ucam_cl_tr_77.html")
    (TITLE "Having an Effect" "having_an_effect.html")
    (TITLE "论逻辑常项的意义与逻辑规律的证成" "meanings_logical_constants.html")
    (TITLE "模态逻辑的判断性重构" "judgmental.html")
    (TITLE "shift与reset编程入门" "shift_reset_tutorial.html")
    (TITLE "有穷类型泛函的内涵解释 I" "intensional_functionals.html")
    )))
