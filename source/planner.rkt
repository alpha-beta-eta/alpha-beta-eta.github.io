#lang racket
(provide planner.html)
(require "planner_defs.rkt"
         "planner_p1.rkt" "planner_p2.rkt" "planner_p3.rkt" "planner_p4.rkt"
         "planner_p5.rkt" "planner_p6.rkt" "planner_p7.rkt" "planner_p8.rkt"
         "planner_p9.rkt" "planner_p10.rkt" "planner_p11.rkt" "planner_p12.rkt"
         "planner_p13.rkt" "planner_p14.rkt" "planner_p15.rkt" "planner_p16.rkt")
(define front
  (list
   (P "Carl Hewitt. 原文标题为"
      (Q "Description and Theoretical Analysis (Using Schemata) of PLANNER: "
         "A Language for Proving Theorems and Manipulating Models in a Robot")
      ", 麻省理工学院数学系博士论文, 1971年1月; 麻省理工学院人工智能实验室技术报告AI-TR-258, 1972年4月. "
      "译文依据技术报告的扫描件. {译注: 程序的缩进和换行有所调整, 对于笔误的改正另有译注. "
      "印刷中形如" (C "¬") "的字符原样保留, 它其实是ASCII字符" (C "^") ", 在算式中表示乘方. "
      "扫描件缺少原书第88页和第89页, 据美国国防技术信息中心 (DTIC) 的另一份扫描件补足. "
      "扉页上的资助说明, 目录以及书末只列页码的过程索引予以省略.}")
   (H2 "翻译术语对照")
   (SimpleTable
    ("英文" "中文")
    ("pattern / pattern matching / pattern directed" "模式 / 模式匹配 / 模式导向的")
    ("schema (schemata) / program schema / recursive schema" "图式 / 程序图式 / 递归图式")
    ("actor (procedure in a pattern)" "演员 (模式中的过程, 与后来的actor模型含义不同)")
    ("activation / activate" "活动 / 激活")
    ("element value / segment value" "元素值 / 段值")
    ("locative" "定位符")
    ("persistent / tentative" "持久的 / 暂时的")
    ("coercion" "强制")
    ("hierarchical backtrack control structure" "分层回溯控制结构")
    ("failure / failpoint / finalize" "失败 / 失败点 / 定局")
    ("consequent / antecedent / erasing theorem" "后件 / 前件 / 擦除定理")
    ("assertion / erasure / goal" "断言 / 擦除 / 目标")
    ("recommendation" "推荐")
    ("clause / resolution" "子句 / 归结")
    ("quantificational calculus" "量词演算")
    ("intention / aim" "意图 / 目的")
    ("protocol / protocol tree" "行动记录 / 行动记录树")
    ("procedural abstraction / procedural embedding" "过程抽象 / 过程嵌入")
    ("variabilization" "变元化")
    ("canned loop" "罐装循环")
    ("interpretation / uninterpreted" "解释 / 未解释的")
    ("decompilation" "反编译")
    ("realize / realization" "实现"))))
(define planner.html
  (apply
   TnTmPrelude
   #:title "PLANNER的描述与理论分析"
   #:css "styles.css"
   (H1. "PLANNER的描述与理论分析 (使用图式): "
        "一种在机器人中证明定理和操纵模型的语言")
   (append front
           planner_p1 planner_p2 planner_p3 planner_p4 planner_p5 planner_p6
           planner_p7 planner_p8 planner_p9 planner_p10 planner_p11 planner_p12
           planner_p13 planner_p14 planner_p15 planner_p16)))
