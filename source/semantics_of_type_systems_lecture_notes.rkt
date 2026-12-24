#lang racket
(provide semantics_of_type_systems_lecture_notes.html)
(require "sts_defs.rkt"
         "sts_p1.rkt" "sts_p2.rkt" "sts_p3.rkt" "sts_p4.rkt" "sts_p5.rkt"
         "sts_p6.rkt" "sts_p7.rkt" "sts_p8.rkt" "sts_p9.rkt" "sts_p10.rkt")
(define front
  (list
   (P "Derek Dreyer, Simon Spies, Lennard Gäher, Ralf Jung, Jan-Oliver Kaiser, Hoang-Hai Dang, "
      "David Swasey, Jan Menz, Niklas Mück, Benjamin Peters, Laila Elbeheiry, Janine Lohse (MPI-SWS). 原文标题为"
      (Q "Semantics of Type Systems: Lecture Notes") ", 2026年6月11日. "
      "原文以知识共享" (Q "署名4.0国际")
      " (" (Href "https://creativecommons.org/licenses/by/4.0/" "CC BY 4.0") ") 许可证发布.")
   (H2 "翻译术语对照")
   (SimpleTable
    ("英文" "中文")
    ("structural / contextual / big-step semantics" "结构语义 / 上下文语义 / 大步语义")
    ("evaluation context / base reduction" "求值上下文 / 基本归约")
    ("source term / runtime term / type erasure" "源项 / 运行时项 / 类型擦除")
    ("progressive / progress / preservation" "可进展的 / 进展 / 保持")
    ("value relation / expression relation" "值关系 / 表达式关系")
    ("semantic typing / semantic soundness" "语义定型 / 语义可靠性")
    ("compatibility lemma / fundamental property" "相容性引理 / 基本性质")
    ("free theorem / relational parametricity" "免费定理 / 关系参数性")
    ("contextual equivalence / contextual refinement" "上下文等价 / 上下文精化")
    ("representation independence / data abstraction" "表示独立性 / 数据抽象")
    ("step-indexing / closure under expansion" "步索引 / 展开之下的封闭性")
    ("possible world / world extension / world satisfaction" "可能世界 / 世界扩展 / 世界满足")
    ("weak polymorphism / value restriction" "弱多态 / 值限制")
    ("protocol / state transition system" "协议 / 状态迁移系统")
    ("Landin's knot" "Landin之结")
    ("program logic / axiomatic semantics" "程序逻辑 / 公理语义")
    ("precondition / postcondition / weakest precondition" "前条件 / 后条件 / 最弱前条件")
    ("separating conjunction / magic wand / frame rule" "分离合取 / 魔杖 / 框架规则")
    ("persistent / persistence modality / timeless" "持续的 / 持续模态 / 永恒的")
    ("invariant / namespace / mask" "不变量 / 命名空间 / 掩码")
    ("ghost state / ghost theory" "幽灵状态 / 幽灵理论")
    ("resource algebra / unital / core" "资源代数 / 有单位元的 / 核")
    ("authoritative / fragment / exclusive / agreement" "权威 / 片段 / 独占的 / 一致")
    ("update modality / fancy update / frame-preserving update" "更新模态 / 花式更新 / 保框更新")
    ("specification program / binary simulation" "规约程序 / 二元模拟")
    ("proof mode / tactic / proof obligation" "证明模式 / 策略 / 证明义务")
    ("uniform predicate / ordered family of equivalences" "均匀谓词 / 有序等价族")
    ("guarded fixpoint / contractive / non-expansive" "守卫不动点 / 压缩的 / 非扩张的")
    ("adequacy / consistency" "充分性 / 一致性")
    ("critical section / spin lock / channel" "临界区 / 自旋锁 / 信道"))))
(define semantics_of_type_systems_lecture_notes.html
  (apply
   TnTmPrelude
   #:title "类型系统的语义: 讲义"
   #:css "styles.css"
   (H1. "类型系统的语义: 讲义")
   (append front
           sts_p1 sts_p2 sts_p3 sts_p4 sts_p5
           sts_p6 sts_p7 sts_p8 sts_p9 sts_p10)))
