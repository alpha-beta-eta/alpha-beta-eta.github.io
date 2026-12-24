#lang racket
(provide thunk:domain_theory.html)
(require SMathML "domain_theory_defs.rkt"
         "domain_theory_p1.rkt" "domain_theory_p2.rkt" "domain_theory_p3.rkt" "domain_theory_p4.rkt" "domain_theory_p5.rkt" "domain_theory_p6.rkt"
         "domain_theory_p7.rkt" "domain_theory_p8.rkt" "domain_theory_p9.rkt"
         "domain_theory_p10.rkt" "domain_theory_p11.rkt")
(define front
  (list
   (P "Samson Abramsky, Achim Jung. 原文标题为" (Q "Domain Theory")
      ", 是收录于Handbook of Logic in Computer Science第3卷 (S. Abramsky, Dov M. Gabbay, "
      "T. S. E. Maibaum编, Clarendon Press, Oxford, 1994年) 的同名章节的修订扩充版, "
      "本译文依据的PDF生成于2017年3月9日.")
   (P "这份文本基于Handbook of Logic in Computer Science第3卷中的Domain Theory一章, "
      "该卷由S. Abramsky, Dov M. Gabbay和T. S. E. Maibaum编辑, 由Clarendon Press于1994年在牛津出版. "
      "虽然所有定理和定义的编号都保持不变, 但是我们收入了这些年来收到的评论和更正. "
      "为了便于阅读, 小的排印错误直接改正了. 在我们觉得原来的文本会给人造成误导的地方, "
      "我们加入了额外的解释, 并且明确地标记了出来.")
   (P "如果你想引用这份文本, 那么请尽可能引用已出版的原始版本, 否则就引用这个在线版本, "
      "我们会尽量让它可以从页面"
      (Href "http://www.cs.bham.ac.uk/~axj/papers.html" "http://www.cs.bham.ac.uk/~axj/papers.html")
      "获取.")
   (P "如能收到进一步的评论或建议, 我们将不胜感激. 请将它们发送至A.Jung@cs.bham.ac.uk.")
   (P "到目前为止, 我们已经收到了来自以下诸位的评论和/或更正: Liang-Ting Chen, "
      "Francesco Consentino, Joseph D. Darcy, Mohamed El-Zawawy, Miroslav Haviar, "
      "Weng Kin Ho, Klaus Keimel, Olaf Klinke, Xuhui Li, Homeira Pajoohesh, Dieter "
      "Spreen以及Dominic van der Zypen.")
   (P "{原注: Samson Abramsky: Computing Laboratory, University of Oxford, Wolfson Building, "
      "Parks Road, Oxford, OX1 3QD, England. Achim Jung: School of Computer Science, "
      "University of Birmingham, Edgbaston, Birmingham, B15 2TT, England.}")
   (H2 "翻译术语对照")
   (SimpleTable
    ("英文" "中文")
    ("domain / Domain Theory" "domain (不译) / domain论")
    ("partially ordered set (poset) / preorder" "偏序集 / 预序")
    ("line diagram (Hasse diagram)" "线图 (Hasse图)")
    ("upper set / lower set" "上集 / 下集")
    ("upper bound / minimal upper bound" "上界 / 极小上界")
    ("largest element / least element / bottom" "最大元 / 最小元 / 底")
    ("pointed (poset, dcpo)" "有底的")
    ("supremum (join) / infimum (meet)" "上确界 (并) / 下确界 (交)")
    ("semilattice / complete lattice" "半格 / 完备格")
    ("closure system / hull" "闭包系统 / 包")
    ("monotone / order-embedding" "单调的 / 序嵌入")
    ("directed set / filtered set" "定向集 / 滤向集")
    ("directed-complete partial order (dcpo)" "定向完备偏序 (dcpo)")
    ("chain / net / monotone net" "链 / 网 / 单调网")
    ("(Scott-)continuous" "(Scott)连续的")
    ("admissible (predicate, relation)" "可容许的")
    ("approximate / way-below relation" "逼近 / 远低于关系")
    ("order of approximation" "近似序")
    ("compact element / finite element" "紧元 / 有限元")
    ("basis / abstract basis" "基 / 抽象基")
    ("continuous domain / algebraic domain" "连续domain / 代数domain")
    ("ideal / rounded ideal / ideal completion" "理想 / 圆理想 / 理想完备化")
    ("interpolation property" "插值性质")
    ("Scott-topology / Scott-open" "Scott拓扑 / Scott开的")
    ("specialization order" "特殊化序")
    ("retraction / retract / section" "收缩 / 收缩核 / 截面")
    ("idempotent" "幂等元")
    ("adjunction / upper adjoint / lower adjoint" "伴随 / 上伴随 / 下伴随")
    ("embedding / projection" "嵌入 / 投影")
    ("closure operator / kernel operator" "闭包算子 / 核算子")
    ("coalesced sum / separated sum" "合并和 / 分离和")
    ("smash product / strict function space" "压缩积 / 严格函数空间")
    ("lifting" "提升")
    ("expanding sequence / bilimit" "扩张序列 / 双极限")
    ("limit-colimit coincidence" "极限-余极限重合")
    ("cartesian closed category" "笛卡尔闭范畴")
    ("full subcategory" "满子范畴")
    ("lattice-like / L-domain" "类格的 / L-domain")
    ("bifinite domain / FS-domain" "双有限domain / FS-domain")
    ("coherent / spectral" "凝聚的 / 谱的")
    ("recursive domain equation" "递归domain方程")
    ("invariance / minimality" "不变性 / 极小性")
    ("initial algebra / final coalgebra" "初始代数 / 终余代数")
    ("mixed variance" "混合变异")
    ("structural induction / co-induction" "结构归纳 / 余归纳")
    ("inequational theory / free algebra" "不等式理论 / 自由代数")
    ("powerdomain (convex/Plotkin, lower/Hoare, upper/Smyth)" "幂domain (凸/Plotkin, 下/Hoare, 上/Smyth)")
    ("hyperspace / probabilistic powerdomain" "超空间 / 概率幂domain")
    ("Stone duality" "Stone对偶")
    ("frame / locale / spatial" "框架 / 位格 / 空间的")
    ("sober space / locally compact" "清醒空间 / 局部紧的")
    ("prime filter / completely prime" "素滤子 / 完全素的")
    ("compact-open set" "紧开集")
    ("powerlocale" "幂位格")
    ("information system" "信息系统")
    ("stability / sequentiality" "稳定性 / 顺序性")
    ("predomain" "前domain")
    ("monotone / continuous section retraction pair (s-r-pair)" "单调 / 连续截面收缩对 (s-r对)")
    ("embedding projection pair (e-p-pair)" "嵌入投影对 (e-p对)")
    ("insertion closure pair (i-c-pair)" "插入闭包对 (i-c对)")
    ("sub-domain / quotient domain" "子domain / 商domain")
    ("open kernel / Scott-neighborhood" "开核 / Scott邻域")
    ("approximant / approximable relation" "逼近元 / 可逼近关系")
    ("join-approximable relation" "并可逼近关系")
    ("cone / cocone / mediating morphism" "锥 / 余锥 / 中介态射")
    ("expanding system / connecting morphism" "扩张系统 / 连接态射")
    ("step function / joinable" "阶梯函数 / 可并的")
    ("bounded-complete domain (bc-domain)" "有界完备domain (bc-domain)")
    ("continuous lattice / completely distributive" "连续格 / 完全分配的")
    ("mub-complete / property m" "mub完备的 / 性质m")
    ("idempotent deflation / finitely separated" "幂等紧缩 / 有限分离的")
    ("compact saturated set / Lawson-topology" "紧饱和集 / Lawson拓扑")
    ("bifurcation lemma / finite amalgam" "分歧引理 / 有限融合")
    ("locally continuous functor / F-algebra" "局部连续函子 / F-代数")
    ("Bekič's rule / simulation" "Bekič规则 / 模拟")
    ("logical / extensional action (on relations)" "逻辑的 / 外延的作用")
    ("signature / term algebra / carrier set" "签名 / 项代数 / 载体集")
    ("dcpo-algebra / domain-algebra" "dcpo代数 / domain代数")
    ("powertheory / formal union" "幂理论 / 形式并")
    ("inflationary / deflationary semilattice" "膨胀 / 紧缩半格")
    ("Egli-Milner ordering / lens / convex hull" "Egli-Milner序 / 透镜 / 凸包")
    ("set-domain" "集合domain")
    ("frame-homomorphism / schizophrenic object" "框架同态 / 精神分裂对象")
    ("irreducible closed set / soberification" "不可约闭集 / 清醒化")
    ("spectral space / spectrum" "谱空间 / 谱")
    ("prime-continuous / ∧-irreducible / ∧-prime" "素连续的 / ∧-不可约的 / ∧-素的")
    ("(coherent algebraic) prelocale / domain prelocale" "(凝聚代数)前位格 / domain前位格")
    ("Plotkin powerlocale" "Plotkin幂位格")
    ("sequent / soundness / completeness / definability" "相继式 / 可靠性 / 完全性 / 可定义性")
    ("effectively given / universal domain" "能行给定的 / 泛domain")
    ("modulus of stability / stable ordering" "稳定性模 / 稳定序")
    ("computational monad / tensorial strength" "计算单子 / 张量强度")
    ("algebraically compact category" "代数紧范畴")
    ("synthetic / axiomatic domain theory" "综合 / 公理化domain论"))))
(define (thunk:domain_theory.html)
  (parameterize ([parameter:format-num format-num])
  (apply
   TnTmPrelude
   #:title "Domain论"
   #:css "styles.css"
   (H1. "Domain论")
   (append
    front
    domain_theory_p1
    domain_theory_p2
    domain_theory_p3
    domain_theory_p4
    domain_theory_p5
    domain_theory_p6
    domain_theory_p7
    domain_theory_p8
    domain_theory_p9
    domain_theory_p10
    domain_theory_p11))))
