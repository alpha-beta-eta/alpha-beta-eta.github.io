#lang racket
(provide substructural_logics.html)
(require "sublog_defs.rkt"
         "sublog_p1.rkt" "sublog_p2.rkt" "sublog_p3.rkt" "sublog_p4.rkt"
         "sublog_p5.rkt" "sublog_p6.rkt" "sublog_p7.rkt" "sublog_p8.rkt"
         "sublog_p9.rkt" "sublog_p10.rkt" "sublog_p11.rkt" "sublog_p12.rkt"
         "sublog_p13.rkt" "sublog_p14.rkt" "sublog_p15.rkt" "sublog_p16.rkt"
         "sublog_p17.rkt" "sublog_p18.rkt" "sublog_p19.rkt" "sublog_p20.rkt"
         "sublog_p21.rkt" "sublog_p22.rkt" "sublog_p23.rkt")
(define front
  (list
   (P "Frank Pfenning. 原文为CMU课程15-836 " (Q "Substructural Logics") " 的讲义 (Lecture Notes), 2023年秋季学期, "
      "2023年8月29日至12月7日, 共23讲, 其中第23讲由Sophia Roshal撰写.")
   (P "{译注: 原讲义的每一讲都单独给章节, 定理和图编号. 译文将23讲合并为一页, 因而在所有编号之前加上了讲的编号: "
      "例如, 第3讲的Theorem 2在这里是定理3.2, 第3讲的第2节在这里是第3.2节. 各讲末尾的参考文献合并成了一份, 置于页末. "
      "译文沿用原文的颜色: 蓝色标出相继式中的证明项和进程.}")
   (H2 "翻译术语对照")
   (SimpleTable
    ("英文" "中文")
    ("substructural / structural" "亚结构的 / 结构的")
    ("ephemeral / persistent" "瞬态的 / 持久的")
    ("inference / derivation" "推理 / 推导")
    ("don't-care / don't-know nondeterminism" "不在乎 / 不知道非确定性")
    ("saturation / quiescence" "饱和 / 静止")
    ("adequate / adequacy" "适当的 / 适当性")
    ("(hypothetical) judgment" "(假言)判断")
    ("sequent / antecedent / succedent" "相继式 / 前件 / 后件")
    ("exchange / weakening / contraction" "交换 / 弱化 / 收缩")
    ("cut / identity / multicut" "切 / 恒等 / 多重切")
    ("cut reduction / identity expansion" "切归约 / 恒等展开")
    ("cut elimination / admissible" "切消去 / 可容许的")
    ("implication / entailment" "推出 / 蕴涵")
    ("internal / external choice" "内部 / 外部选择")
    ("fuse / twist (ordered conjunction)" "融合 / 扭合")
    ("polarity / invertible" "极性 / 可逆的")
    ("provider / client / channel" "提供者 / 客户 / 信道")
    ("spawn / forward / continuation" "派生 / 转发 / 延续")
    ("configuration / statics / dynamics" "格局 / 静态语义 / 动态语义")
    ("preservation / progress" "保持 / 进展")
    ("subtyping / equirecursive" "子类型 / 等价递归的")
    ("validity / exponential" "有效性 / 指数")
    ("adjoint logic / mode / shift" "伴随逻辑 / 模式 / 移位")
    ("independence principle / presupposition" "独立性原则 / 预设")
    ("focusing / inversion / chaining" "聚焦 / 反演 / 链接")
    ("semi-axiomatic sequent calculus (SAX) / snip" "半公理相继式演算 / 剪切")
    ("future / address / cell" "期值 / 地址 / 单元")
    ("data layout" "数据布局")
    ("inverse method / forward / backward" "反向方法 / 正向 / 反向")
    ("subsumption / strict / affine" "包摄 / 严格的 / 仿射的")
    ("resource semantics / world" "资源语义 / 世界")
    ("logical framework / canonical form" "逻辑框架 / 典范形式")
    ("spine / hereditary substitution" "脊 / 遗传替换")
    ("kind / type family" "种类 / 类型族")
    ("concurrent equality" "并发相等")
    ("natural deduction / verification / use" "自然演绎 / 验证 / 使用")
    ("bidirectional typing / checking / synthesis" "双向定型 / 检查 / 综合")
    ("local soundness / local completeness" "局部可靠性 / 局部完全性"))))
(define substructural_logics.html
  (apply
   TnTmPrelude
   #:title "亚结构逻辑 (Pfenning)"
   #:css "styles.css"
   (H1. "亚结构逻辑")
   (append front
           sublog_p1 sublog_p2 sublog_p3 sublog_p4 sublog_p5 sublog_p6
           sublog_p7 sublog_p8 sublog_p9 sublog_p10 sublog_p11 sublog_p12
           sublog_p13 sublog_p14 sublog_p15 sublog_p16 sublog_p17 sublog_p18
           sublog_p19 sublog_p20 sublog_p21 sublog_p22 sublog_p23
           (list (H2 "参考文献") (Bibliography)))))
