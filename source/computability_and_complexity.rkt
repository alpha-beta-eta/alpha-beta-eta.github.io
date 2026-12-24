#lang racket
(provide computability_and_complexity.html)
(require "jcc_defs.rkt"
         "jcc_p1.rkt" "jcc_p2.rkt" "jcc_p3.rkt" "jcc_p4.rkt"
         "jcc_p5.rkt" "jcc_p6.rkt" "jcc_p7.rkt" "jcc_p8.rkt"
         "jcc_p9.rkt" "jcc_p10.rkt" "jcc_p11.rkt" "jcc_p12.rkt"
         "jcc_p13.rkt" "jcc_p14.rkt" "jcc_p15.rkt")
(define front
  (list
   (P "Neil D. Jones. 原文标题为" (Q "Computability and Complexity: From a Programming Perspective")
      ", MIT Press, Foundations of Computing丛书, 1997年. 其中第9章的一部分由Torben Æ. Mogensen撰写, "
      "第11章和附录由Morten Heine Sørensen撰写, 第20章由Amir M. Ben-Amram撰写. "
      "译文依据作者公开的电子版, 省略了丛书前言和索引.")
   (H2 "翻译术语对照")
   (SimpleTable
    ("英文" "中文")
    ("computability theory / complexity theory" "可计算性理论 / 复杂度理论")
    ("effective procedure / effectively computable" "有效过程 / 有效可计算的")
    ("Church-Turing thesis" "Church-Turing论题")
    ("partial function / total function" "部分函数 / 全函数")
    ("decidable / semi-decidable / undecidable" "可判定的 / 半可判定的 / 不可判定的")
    ("(recursively) enumerable / recursive" "(递归)可枚举的 / 递归的")
    ("(un)solvable problem / intractable" "(不)可解问题 / 难解的")
    ("halting problem / busy beaver" "停机问题 / 忙碌海狸")
    ("diagonal method" "对角线方法")
    ("programs-as-data / pairing" "程序作为数据 / 配对")
    ("store / state / configuration" "存储 / 状态 / 格局")
    ("to simulate / simulation" "模拟")
    ("compiler / compiling function" "编译器 / 编译函数")
    ("interpreter / self-interpreter / universal program" "解释器 / 自解释器 / 通用程序")
    ("interpretation overhead" "解释开销")
    ("specializer / partial evaluation" "特化器 / 部分求值")
    ("binding-time analysis / static / dynamic" "绑定时间分析 / 静态 / 动态")
    ("metaprogramming / self-application / bootstrapping" "元编程 / 自应用 / 自举")
    ("extensional / nontrivial program property" "外延的 / 非平凡的程序性质")
    ("robustness" "健壮性")
    ("flowchart language / instruction / label" "流程图语言 / 指令 / 标号")
    ("tape / square / scanning position" "纸带 / 方格 / 扫描位置")
    ("counter machine / random access machine" "计数器机器 / 随机存取机器")
    ("tail recursive / call-by-value / call-by-name" "尾递归的 / 按值调用 / 按名调用")
    ("reduction (between problems) / reducible to" "归约 / 可归约到")
    ("string rewriting / Post's correspondence problem" "字符串重写 / Post对应问题")
    ("context-free grammar / ambiguous" "上下文无关文法 / 歧义的")
    ("(exponential) Diophantine equation" "(指数)丢番图方程")
    ("inference system / predicate / representable" "推理系统 / 谓词 / 可表示的")
    ("primitive recursive / minimization" "原始递归的 / 极小化")
    ("fixpoint / recursion theorem / reflexive" "不动点 / 递归定理 / 自反的")
    ("acceptable enumeration / Padding Lemma" "可接受枚举 / 填充引理")
    ("running time / time bound / time-bounded" "运行时间 / 时间界 / 时间有界的")
    ("unit-cost / logarithmic cost measure" "单位代价 / 对数代价度量")
    ("superlinear / linear speedup" "超线性的 / 线性加速")
    ("hierarchy theorem / time constructible" "层级定理 / 时间可构造的")
    ("speedup theorem / gap theorem" "加速定理 / 间隙定理")
    ("optimal algorithm / witness" "最优算法 / 见证")
    ("read-only / offline Turing machine" "只读 / 离线Turing机器")
    ("(non)deterministic" "(非)确定性的")
    ("state transition graph" "状态转移图")
    ("graph accessibility problem" "图可达性问题")
    ("complete problem / complete for / hard" "完全问题 / 对于...完全的 / 难的")
    ("satisfiability / conjunctive normal form" "可满足性 / 合取范式")
    ("monotone circuit value problem / Horn clause" "单调电路值问题 / Horn子句")
    ("two-player game" "双人博弈")
    ("clique / vertex cover / set cover" "团 / 顶点覆盖 / 集合覆盖")
    ("quantified boolean expression" "量化布尔表达式"))))
(define computability_and_complexity.html
  (apply
   TnTmPrelude
   #:title "可计算性与复杂度: 从编程的视角"
   #:css "styles.css"
   (H1. "可计算性与复杂度: 从编程的视角")
   (append front
           jcc_p1 jcc_p2 jcc_p3 jcc_p4 jcc_p5
           jcc_p6 jcc_p7 jcc_p8 jcc_p9 jcc_p10
           jcc_p11 jcc_p12 jcc_p13 jcc_p14 jcc_p15)))
