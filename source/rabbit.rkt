#lang racket
(provide rabbit.html)
(require "rabbit_defs.rkt"
         "rabbit_p1.rkt" "rabbit_p2.rkt" "rabbit_p3.rkt" "rabbit_p4.rkt"
         "rabbit_p5.rkt" "rabbit_p6.rkt" "rabbit_p7.rkt" "rabbit_p8.rkt"
         "rabbit_p9.rkt" "rabbit_p10.rkt" "rabbit_p11.rkt")
(define front
  (list
   (H1. "RABBIT: 一个SCHEME编译器")
   (P "Guy Lewis Steele Jr. 原文标题为"
      (Q "RABBIT: A Compiler for SCHEME (A Dialect of LISP). "
         "A Study in Compiler Optimization Based on Viewing LAMBDA as RENAME "
         "and PROCEDURE CALL as GOTO, using the techniques of Macro Definition of "
         "Control and Environment Structures, Source-to-Source Transformation, "
         "Procedure Integration, and Tail-Recursion")
      ", 麻省理工学院人工智能实验室技术报告AI-TR-474, 1978年5月.")
   (P "这是一篇学位论文的修订版, 该论文 (标题为"
      (Q "Compiler Optimization Based on Viewing LAMBDA as RENAME plus GOTO")
      ") 于1977年5月12日提交给电气工程与计算机科学系, "
      "作为获得理学硕士学位的部分要求. 本研究在麻省理工学院人工智能实验室进行. "
      "对该实验室的人工智能研究的支持, 部分由国防部高级研究计划局"
      "根据海军研究办公室合同N00014-75-C-0643提供.")
   (H2 "翻译术语对照")
   (SimpleTable
    ("英文" "中文")
    ("closure / closed, partially closed, non-closed" "闭包 / 闭合, 部分闭合, 非闭合")
    ("continuation / continuation-passing style" "延续 / 延续传递风格")
    ("combination" "组合")
    ("lexical / dynamic scoping" "词法 / 动态作用域")
    ("applicative / imperative" "应用式 / 命令式")
    ("tail-recursion" "尾递归")
    ("escape function / escape operator" "逃逸函数 / 逃逸算子")
    ("predicate / consequent / alternative" "谓词 / 后件 / 备选项")
    ("procedure integration" "过程集成")
    ("source-to-source transformation" "源到源的变换")
    ("basis set" "基本集合")
    ("contour" "轮廓")
    ("trivial" "平凡")
    ("pass / phase" "趟 / 阶段")
    ("meta-evaluation" "元求值")
    ("node / slot / component" "结点 / 槽 / 部件")
    ("dispatch" "分派")
    ("known function" "已知函数")
    ("environment adjustment" "环境调整")
    ("register allocation / assignment" "寄存器分配 / 寄存器指派")
    ("peephole optimization" "窥孔优化")
    ("code motion / constant folding" "代码移动 / 常量折叠")
    ("loop unrolling / subroutinization" "循环展开 / 子例程化")
    ("property list" "属性表")
    ("user-name / new-name" "用户名 / 新名字")
    ("kludge" "权宜之计"))
   (P "{译注: 原文的目录已删去. 附录中的源码清单照录原文, 其每一页都紧跟在对该页的注解之后; "
      "不过全文代码的缩进和少数换行改成了接近现代Scheme的写法, 因而窄于原文; "
      "原文清单末尾由打印程序所产生的符号索引, 换成了本页末尾的函数索引.}")))
(define back
  (list
   (H2 #:attr* '((id "function-index")) "函数索引")
   (P "{译注: 以下是源码清单中以" (Code "DEFINE") ", " (Code "DEFMAC") ", "
      (Code "SCHMAC") ", " (Code "DEFTYPE") "等定义的名字, 及其所在的清单页.}")
   (function-index)))
(define rabbit.html
  (apply TnTmPrelude
         #:title "RABBIT: 一个SCHEME编译器"
         #:css "styles.css"
         (append front
                 rabbit_p1 rabbit_p2 rabbit_p3 rabbit_p4 rabbit_p5 rabbit_p6
                 rabbit_p7 rabbit_p8 rabbit_p9 rabbit_p10 rabbit_p11
                 back)))
