#lang racket
(provide pl_classics.html)
(require SMathML)
(define (CLASSIC title link year)
  (H2 (LINK title link) (format " (~a年)" year)))
(define pl_classics.html
  (TmPrelude
   #:title "PL经典翻译"
   #:css "styles.css"
   (H1 "PL经典翻译")
   (P "以下列表是个人之见, 翻译大多是AI翻译. 按原文发表时间排序.")
   (CLASSIC "接下来的700种编程语言" "next_700.html" 1966)
   (CLASSIC "数据表示的正确性证明" "data_representations.html" 1972)
   (CLASSIC "高阶编程语言的定义性解释器" "definitional_interpreters.html" 1972)
   (CLASSIC "全局程序优化的统一方法" "unified.html" 1973)
   (CLASSIC "按名调用, 按值调用与λ演算" "cbn_cbv.html" 1975)
   (CLASSIC "抽象解释" "abstract.html" 1977)
   (CLASSIC "作为编程语言的LCF" "lcf_programming_language.html" 1977)
   (CLASSIC "一种公式即类型的控制概念" "formulae_as_types_control.html" 1990)
   (CLASSIC "论编程语言的表达能力" "expressive_power.html" 1991)
   (CLASSIC "计算的概念与单子" "notions_of_computation.html" 1991)
   (CLASSIC "类型可靠性的一种句法方法" "syntactic_type_soundness.html" 1992)
   (CLASSIC "延续的多次发现" "reynolds_discoveries.html" 1993)
   (CLASSIC "可扩展指称性语言描述" "extensible_spec.html" 1994)
   (CLASSIC "The Zipper (函数式珍珠)" "zipper.html" 1997)
   (CLASSIC "求值器与抽象机之间的函数式对应" "evaluators_abstract_machines.html" 2003)
   (CLASSIC "抽象化抽象机" "abstracting_abstract_machines.html" 2010)
   ))
