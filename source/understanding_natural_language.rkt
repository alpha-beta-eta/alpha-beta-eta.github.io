#lang racket
(provide understanding_natural_language.html)
(require "unl_defs.rkt"
         "unl_p1.rkt" "unl_p2.rkt" "unl_p3.rkt" "unl_p4.rkt" "unl_p5.rkt"
         "unl_p6.rkt" "unl_p7.rkt" "unl_p8.rkt" "unl_p9.rkt" "unl_p10.rkt"
         "unl_p11.rkt" "unl_p12.rkt" "unl_p13.rkt")
(define front
  (list
   (P "Terry Winograd. 原文标题为"
      (Q "Procedures as a Representation for Data in a Computer Program for "
         "Understanding Natural Language")
      ", 麻省理工学院人工智能实验室技术报告AI-TR-235, 1971年1月; "
      "这是1970年8月24日提交给数学系的博士论文的修订版. "
      "译文依据技术报告的扫描件. {译注: 文中所述的系统就是后来人们所说的SHRDLU. "
      "扫描件缺少原书第131页, 据美国国防技术信息中心 (DTIC) 的另一份扫描件补足. "
      "原文用单倍行距的段落表示强调, 译文改为在段落左侧加竖线. "
      "作为语言现象来讨论的英文例句保留原文. 目录予以省略. 场景图 (图4至图19) 图题中的中文说明是译者据正文所加. "
      "正文引用的少数文献 (如Schank的工作) 不见于书末的参考文献, 因而没有链接.}")
   (H2 "翻译术语对照")
   (SimpleTable
    ("英文" "中文")
    ("syntax / semantics / inference" "句法 / 语义 (学) / 推理")
    ("grammar / context-free grammar" "语法 / 上下文无关文法")
    ("systemic grammar / system network" "系统语法 / 系统网络")
    ("transformational / generative grammar" "转换语法 / 生成语法")
    ("discourse / dialog / utterance" "语篇 / 对话 / 话语")
    ("parser / parsing tree" "分析器 / 分析树")
    ("unit / rank / rankshift" "单位 / 级 / 级转移")
    ("feature / entry condition / unmarked" "特征 / 入列条件 / 无标记的")
    ("constituent / slot" "成分 / 槽")
    ("clause / group" "小句 / 词组")
    ("relative clause / bound clause" "关系小句 / 从属小句")
    ("noun / verb / preposition / adjective group" "名词 / 动词 / 介词 / 形容词词组")
    ("determiner / ordinal / classifier" "限定词 / 序数词 / 分类词")
    ("qualifier / quantifier" "后置修饰语 / 量词")
    ("complement / adjunct / particle / binder" "补语 / 附加语 / 小品词 / 从属连词")
    ("transitivity / voice / agent" "及物性 / 语态 / 施事")
    ("specialist / heuristic" "专家程序 / 启发式")
    ("interrupt / backup" "中断 / 回溯")
    ("consequent / antecedent / erasing theorem" "后件 / 前件 / 擦除定理")
    ("assertion / goal / recommendation list" "断言 / 目标 / 推荐表")
    ("procedural / declarative" "过程式的 / 陈述式的")
    ("semantic marker" "语义标记")
    ("Object / Relation / Time Semantic Structure" "对象 / 关系 / 时间语义结构 (OSS / RSS / TSS)")
    ("reference / referent" "指称 / 指称对象")
    ("plausibility / selection restriction" "似真度 / 选择限制")
    ("block / brick / cube / pyramid / steeple" "积木 / 砖块 / 立方体 / 棱锥 / 尖塔"))))
(define understanding_natural_language.html
  (apply
   TnTmPrelude
   #:title "理解自然语言的计算机程序"
   #:css "styles.css"
   (H1. "过程作为理解自然语言的计算机程序中的数据表示")
   (append front
           unl_p1 unl_p2 unl_p3 unl_p4 unl_p5 unl_p6 unl_p7
           unl_p8 unl_p9 unl_p10 unl_p11 unl_p12 unl_p13)))
