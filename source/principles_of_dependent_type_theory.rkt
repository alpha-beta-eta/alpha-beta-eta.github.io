#lang racket
(provide thunk:principles_of_dependent_type_theory.html)
(require SMathML "podtt_defs.rkt"
         "podtt_p0.rkt" "podtt_p1.rkt" "podtt_p2.rkt" "podtt_p3.rkt"
         "podtt_p4.rkt" "podtt_p5.rkt" "podtt_p6.rkt"
         "podtt_refs.rkt")
(define front
  (list
   (P "Carlo Angiuli (Indiana University), Daniel Gratzer (Aarhus University). 原文标题为"
      (Q "Principles of Dependent Type Theory")
      ", 本译文依据的是v0.3版, 日期为2026年9月22日. 目前译到第2章为止.")
   (P "{原注: 本材料将由Cambridge University Press以Carlo Angiuli和Daniel Gratzer所著的"
      (I "Principles of Dependent Type Theory") "为名出版. 这一出版前的版本仅供个人免费查看和下载使用. "
      "不得再分发, 转售或用于衍生作品. &copy; Carlo Angiuli and Daniel Gratzer 2024.}")
   (H2 "翻译术语对照")
   (SimpleTable
    ("英文" "中文")
    ("judgment / presupposition" "判断 / 预设")
    ("context / substitution / substitution calculus" "上下文 / 代换 / 代换演算")
    ("simultaneous / capture-avoiding substitution" "同时代换 / 避免捕获的代换")
    ("preterm / raw syntax" "预项 / 原始句法")
    ("type former / term former / connective" "类型形成子 / 项形成子 / 联结词")
    ("internalize" "内化")
    ("full-spectrum dependency" "全谱依赖")
    ("extensional / intensional type theory" "外延/内涵类型论")
    ("homotopy / cubical / observational type theory" "同伦/立方/观察类型论")
    ("definitional / propositional / judgmental equality" "定义/命题/判断相等")
    ("equality reflection" "相等反射")
    ("dependent product / dependent sum / dependent pair" "依赖积 / 依赖和 / 依赖对")
    ("formation / introduction / elimination rule" "形成/引入/消去规则")
    ("mapping in / mapping out" "映入 / 映出")
    ("natural / naturality" "自然 / 自然性")
    ("derivable / admissible" "可推导 / 可容许")
    ("provisional rule" "暂定的规则")
    ("meta-well-typed" "元良类型的")
    ("sort" "种类")
    ("metatheory / object theory" "元理论 / 对象理论")
    ("logical framework" "逻辑框架")
    ("inductive type / induction principle" "归纳类型 / 归纳原理")
    ("inductive-recursive definition" "归纳-递归定义")
    ("initial algebra / displayed algebra" "初始代数 / 显示代数")
    ("coproduct" "余积")
    ("large elimination" "大消去")
    ("universe / universe hierarchy" "宇宙 / 宇宙层级")
    ("code (for a type)" "(类型的)代码")
    ("lift / cumulative" "提升 / 累积的")
    ("universe &agrave; la Russell / Tarski / Coquand" "Russell式/Tarski式/Coquand式宇宙")
    ("elaboration" "精化 (elaboration)")
    ("category with families / natural model" "带族范畴 / 自然模型")
    ("canonicity" "典范性")
    ("inhabited / inhabitant" "有居留元的 / 居留元")
    ("propositions as types" "命题即类型")
    ("mere proposition / subsingleton" "纯粹命题 / 子单元素集")
    ("propositional truncation" "命题截断")
    ("axiom of choice / choice function" "选择公理 / 选择函数")
    ("law of excluded middle / double-negation elimination" "排中律 / 双重否定消除")
    ("predicative / impredicative" "直谓的 / 非直谓的")
    ("Church's thesis" "Church论题")
    ("neutral constructivism" "中立构造主义"))))
(define (thunk:principles_of_dependent_type_theory.html)
  (parameterize ([parameter:format-num format-num])
  (apply
   TnTmPrelude
   #:title "依赖类型论原理"
   #:css "styles.css"
   (H1. "依赖类型论原理")
   (append front podtt_p0 podtt_p1 podtt_p2 podtt_p3
           podtt_p4 podtt_p5 podtt_p6 podtt_refs))))
