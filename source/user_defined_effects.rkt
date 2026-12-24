#lang racket
(provide user_defined_effects.html)
(require SMathML "user_defined_effects_defs.rkt"
         "user_defined_effects_p1.rkt" "user_defined_effects_p2.rkt"
         "user_defined_effects_p3.rkt" "user_defined_effects_p4.rkt")
(define front
  (list
   (P "Yannick Forster, Ohad Kammar, Sam Lindley, Matija Pretnar. 原文标题为"
      (Q "On the expressive power of user-defined effects: Effect handlers, monadic reflection, delimited control")
      ", 发表于Journal of Functional Programming 29, e15, 2019年.")
   (H2 "翻译术语对照")
   (SimpleTable
    ("英文" "中文")
    ("user-defined effect" "用户定义效应")
    ("effect handler / handling construct" "效应处理器 / 处理构造")
    ("operation call / operation clause / return clause" "运算调用 / 运算子句 / 返回子句")
    ("monadic reflection / reflect / reify" "单子反射 / 反射 / 具体化")
    ("layered monad / opaque / transparent view" "分层单子 / 不透明 / 透明视角")
    ("delimited control / delimited continuation" "定界控制 / 定界延续")
    ("macro translation / macro expressible" "宏翻译 / 宏可表达的")
    ("typeability / typeability-preserving" "可类型化性 / 保持可类型化性的")
    ("kind / kinding judgement / well-kinded" "种类 / 种类判断 / 种类良好的")
    ("returner" "返回者")
    ("pure frame / computation frame / pure context" "纯帧 / 计算帧 / 纯上下文")
    ("sequencing" "定序")
    ("may-effect system" "可能效应系统")
    ("subeffecting / effect coercion" "子效应 / 效应强制")
    ("answer-type modification / polymorphism" "回答类型修改 / 多态")
    ("ground type" "基本类型")
    ("plugged context" "填充后的上下文")
    ("contextual equivalence" "上下文等价")
    ("safety / termination" "安全性 / 终止性")
    ("compositionality / soundness / adequacy" "组合性 / 可靠性 / 充分性")
    ("finite denotation property" "有限指称性质")
    ("type variable assignment" "类型变量指派")
    ("Kleisli extension / carrier" "Kleisli扩张 / 载体")
    ("signature / operation symbol / arity" "签名 / 运算符号 / 元数")
    ("proper derivation / proper term" "恰当推导 / 恰当项")
    ("monadic lifting" "单子提升")
    ("simulation on the nose / up to congruence" "严格的模拟 / 同余意义下的模拟")
    ("suspended redex" "挂起的可约式")
    ("hygienic" "卫生的")
    ("dispatcher" "分派器")
    ("administrative reduction" "管理性归约")
    ("effect-basing" "效应基")
    ("folklore" "民间知识")
    ("boilerplate" "样板代码")
    ("specification accumulation / subordination" "规约累积 / 从属关系"))))
(define user_defined_effects.html
  (apply
   TnTmPrelude
   #:title "论用户定义效应的表达力: 效应处理器, 单子反射, 定界控制"
   #:css "styles.css"
   (H1. "论用户定义效应的表达力: 效应处理器, 单子反射, 定界控制")
   (append front user_defined_effects_p1 user_defined_effects_p2
           user_defined_effects_p3 user_defined_effects_p4)))
