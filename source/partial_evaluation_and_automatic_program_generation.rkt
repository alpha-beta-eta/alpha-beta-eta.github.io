#lang racket
(provide partial_evaluation_and_automatic_program_generation.html)
(require "jgs_defs.rkt"
         "jgs_p1.rkt" "jgs_p2.rkt" "jgs_p3.rkt" "jgs_p4.rkt" "jgs_p5.rkt"
         "jgs_p6.rkt" "jgs_p7.rkt" "jgs_p8.rkt" "jgs_p9.rkt" "jgs_p10.rkt"
         "jgs_p11.rkt" "jgs_p12.rkt" "jgs_p13.rkt" "jgs_p14.rkt")
(define front
  (list
   (P "Neil D. Jones, Carsten K. Gomard, Peter Sestoft. 原文标题为"
      (Q "Partial Evaluation and Automatic Program Generation")
      ", Prentice Hall International, 1993年6月. 其中第9章由Torben Mogensen撰写, "
      "第11章由Lars Ole Andersen撰写. 译文依据作者公开的电子版, 省略了索引.")
   (H2 "翻译术语对照")
   (SimpleTable
    ("英文" "中文")
    ("partial evaluation / partial evaluator" "部分求值 / 部分求值器")
    ("program specialization / specializer" "程序特化 / 特化器")
    ("subject program / subject language" "主体程序 / 主体语言")
    ("residual program / residual code" "剩余程序 / 剩余代码")
    ("source / target program" "源程序 / 目标程序")
    ("static / dynamic / partially static" "静态 / 动态 / 部分静态")
    ("binding time / binding-time analysis (BTA)" "绑定时间 / 绑定时间分析 (BTA)")
    ("binding-time improvement / engineering" "绑定时间改进 / 绑定时间工程")
    ("(bounded) static variation" "(有界)静态变化")
    ("division / congruent / uniformly congruent" "划分 / 同余的 / 均匀同余的")
    ("uniform / pointwise / polyvariant division" "均匀 / 逐点 / 多变划分")
    ("annotation / well-annotated / two-level" "注解 / 良注解的 / 双层的")
    ("online / offline" "在线 / 离线")
    ("program point / specialized program point" "程序点 / 特化的程序点")
    ("polyvariant / monovariant specialization" "多变 / 单变特化")
    ("the trick" "窍门")
    ("unfolding / on the fly / folding" "展开 / 即时 / 折叠")
    ("transition compression / code duplication" "转移压缩 / 代码重复")
    ("lifting (of a static value)" "提升")
    ("generating extension" "生成扩展")
    ("compiler generator / Futamura projection" "编译器生成器 / 二村(Futamura)投影")
    ("self-application / self-applicable / self-interpreter" "自应用 / 可自应用的 / 自解释器")
    ("interpretation overhead / speedup" "解释开销 / 加速 (加速比)")
    ("flow chart / basic block" "流程图 / 基本块")
    ("store / state / environment" "存储 / 状态 / 环境")
    ("abstract interpretation / closure analysis" "抽象解释 / 闭包分析")
    ("type inference / constraint" "类型推断 / 约束")
    ("normalization / unification" "规范化 / 合一")
    ("occurrence counting / arity raising" "出现计数 / 元数提升")
    ("side effect / pointer / alias" "副作用 / 指针 / 别名")
    ("oblivious / weakly oblivious" "无感知的 / 弱无感知的")
    ("goal function / base function" "目标函数 / 基本函数")
    ("call-by-value / name / need" "按值 / 按名 / 按需调用")
    ("projection / retraction (domain theory)" "投影 / 收缩")
    ("supercompilation / driving / deforestation" "超编译 / 驱动 / 去森林化")
    ("generalization / fold/unfold transformation" "泛化 / 折叠/展开变换")
    ("memoization" "记忆化"))))
(define partial_evaluation_and_automatic_program_generation.html
  (apply
   TnTmPrelude
   #:title "部分求值与自动程序生成"
   #:css "styles.css"
   (H1. "部分求值与自动程序生成")
   (append front
           jgs_p1 jgs_p2 jgs_p3 jgs_p4 jgs_p5 jgs_p6 jgs_p7
           jgs_p8 jgs_p9 jgs_p10 jgs_p11 jgs_p12 jgs_p13 jgs_p14)))
