#lang racket
(provide sublog_p21)
(require "sublog_defs.rkt")
(use-rules! linear structural)
;a continuation line that starts with an arrow keeps the spacing of the infix operator
(define (Cont t)
  (match t
    (`(,h ,x)
     (: (Mo (if (eq? h '→) "&rarr;" "&multimap;")
            #:attr* '((lspace "0") (rspace "0.22em") (stretchy "false")))
        (->math x)))))
;signature declarations: left-aligned lines, (k <term>) is indented by k em
(define (Sig . l*)
  (MB+ (apply Lines
              (map (lambda (l)
                     (match l
                       (`(,(? number? k) (,(and h (or '→ '⊸)) ,x)) (Ind k (Cont (list h x))))
                       (`(,(? number? k) ,t) (Ind k t))
                       (_ l)))
                   l*))))
(define $M2+ (Msubsup (Mix "M" "script") $2 (Mo "+")))
(define sublog_p21
  (list
   (Ch "21" "亚结构框架")
   (Meta "Frank Pfenning" "2023年11月30日")
   (Sec "21.1" "引论")
   (P "在上一讲中我们引入了LF, 尽管我们只是刚开始谈论表示的方法论. 今天我们继续这个话题, 讨论它的一些不足之处, "
      "并探索如何在一个亚结构逻辑框架中应对它们. 关于LF及其在Twelf中的实现的参考文献, 见上一讲 (" (SecRef "20") ").")
   (Sec "21.2" "表示相继式推导")
   (P "使用逻辑框架的一个更典型的例子是表示一个逻辑. 实际上, 我们应该更精确一些: 我们所表示的不是一个逻辑, "
      "而是一个特定的推理系统. 所以, 例如, 相继式演算和半公理相继式演算会有不同的表示.")
   (P "首先, 我们从 (直觉主义) 逻辑的命题的表示开始. 这是直接的:"
      (Cd "prop : type.
and : prop -> prop -> prop.
or : prop -> prop -> prop.
imp : prop -> prop -> prop.")
      "原子命题要么是类型为" (S prop) "的变量, 要么是在我们已有的逻辑联结词之外另行声明的.")
   (P "对于对象逻辑的不同成分, 例如命题或证明, 我们有一个 (重载的) 表示函数" (S (quo -)) ". 例如, 对于命题我们有"
      (MS (⊢ ((: P_1 prop) ... (: P_k prop)) (: (quo A) prop)))
      "其由下式定义:"
      (MB+ (STab "left center left"
                 (list '(quo P) '= 'P)
                 (list '(quo (∧ A B)) '= '(ap and (quo A) (quo B)))
                 (list '(quo (∨ A B)) '= '(ap or (quo A) (quo B)))
                 (list '(quo (⊃ A B)) '= '(ap imp (quo A) (quo B)))))
      "这里, 我们不写来自聚焦的" (S (ap c (seq M_1 ... M_n))) ", 而是写" (S (ap c M_1 ... M_n))
      ", 这是基于自然演绎的逻辑框架中为人熟悉的源级句法.")
   (P "至于判断, 回想一下, 基本判断被表示为类型. 但是这里的基本判断是什么呢? 原来, 正确的表示使用两个判断: "
      (Q (Span $A "是一个前件")) "和" (Q (Span $A "是一个后件")) ", 我们将其分别写作" (S (ap ante (quo A))) "和" (S (ap succ (quo A)))
      ". 于是, 一个证明"
      (Rules '(over 𝒟 (⊢ (A_1 ... A_n) C)))
      "由LF相继式"
      (MS (⊢_Σ ((: x_1 (ap ante (quo A_1))) ... (: x_n (ap ante (quo A_n)))) (: (quo 𝒟) (ap succ (quo C)))))
      "表示, 其中" (S (quo 𝒟)) "是LF的一个对象, 而签名" (S Σ) "包含命题和证明的构造子. 实际上, 如果" (S (cm A_1 ... A_n C))
      "包含命题变量" (S P_i) ", 那么我们必须对此稍加修改, 在这种情形下它变为"
      (MS (⊢_Σ ((: P_1 prop) ... (: P_k prop) (: x_1 (ap ante (quo A_1))) ... (: x_n (ap ante (quo A_n)))) (: (quo 𝒟) (ap succ (quo C)))))
      "由于原子命题也可以表示为签名中的常量, 我们将忽略这个细节, 而专注于证明的表示.")
   (P "让我们从推出的右规则开始."
      (Rules '𝒟 '= '(<== (⊃R Γ A B) (over 𝒟^ _)))
      "写出这两个相继式在LF中的表示:"
      (Rules '(infer-- #f (⊢ ((quo Γ)) (: (quo 𝒟) (ap succ (ap imp (quo A) (quo B)))))
               (⊢ ((quo Γ) (: x (ap ante (quo A)))) (: (quo 𝒟^) (ap succ (quo B))))))
      "我们或许会猜想, 如果"
      (MS (= (quo 𝒟) (ap impR (λ x (quo 𝒟^)))))
      "那么就可以达成这一点, 于是"
      (Sig '(: impR (paren (→ (ap ante (quo A)) (ap succ (quo B))))) '(4 (→ (ap succ (ap imp (quo A) (quo B))))))
      "但是我们还需要对命题" $A "和" $B "进行抽象:"
      (Sig '(: impR (Π (: A prop) (adj Π (: B prop) "."))) '(4 (paren (→ (ap ante A) (ap succ B)))) '(4 (→ (ap succ (ap imp A B)))))
      "我们来过一遍, 如果在左侧聚焦于它会发生什么, 其中我们将类型为" (S prop) "的尚且未知的对象写作" (S (adj ? A)) "和" (S (adj ? B))
      ", 并省略上下文" (S (quo Γ)) "."
      (Rules
       '(infer ΠL (⊢ ((brack (Π (: A prop) (Π (: B prop) (→ (→ (ap ante A) (ap succ B)) (ap succ (ap imp A B))))))) δ)
         (dots (⊢ (: (adj ? A) prop)))
         (infer ΠL (⊢ ((brack (Π (: B prop) (→ (→ (ap ante (adj ? A)) (ap succ B)) (ap succ (ap imp (adj ? A) B)))))) δ)
          (dots (⊢ (: (adj ? B) prop)))
          (infer →L (⊢ ((brack (→ (→ (ap ante (adj ? A)) (ap succ (adj ? B))) (ap succ (ap imp (adj ? A) (adj ? B)))))) δ)
           (infer →R (⊢ (→ (ap ante (adj ? A)) (ap succ (adj ? B))))
            (infer #f (⊢ (ord ante (adj ? A)) (ap succ (adj ? B))) (⊢ (ord ante (adj ? A)) (ang (ap succ (adj ? B))))))
           (infer (^ id -) (⊢ ((brack (ap succ (ap imp (adj ? A) (adj ? B))))) δ)
            (= δ (ang (ap succ (ap imp (adj ? A) (adj ? B))))))))))
      "由于以负原子进行聚焦的限制, 我们看到, 只有当 (元层次的) 后件对于某些命题" $A "和" $B "具有形式"
      (S (ang (ap succ (ap imp (quo A) (quo B))))) "时, 聚焦于" (S impR) "才能成功. 将其贯彻始终, 我们得到派生规则"
      (Rules '(infer #f (⊢ ((quo Γ)) (ang (ap succ (ap imp (quo A) (quo B)))))
               (⊢ ((quo Γ) (ap ante (quo A))) (ang (ap succ (quo B))))))
      "这恰好就是我们的目标. 如果我们添加证明项, 就得到"
      (Rules '(infer #f (⊢ ((quo Γ)) (: (paren (ap impR (quo A) (quo B) (λ x (M x)))) (ang (ap succ (ap imp (quo A) (quo B))))))
               (⊢ ((quo Γ) (: x (ap ante (quo A)))) (: (M x) (ang (ap succ (quo B)))))))
      "{译注: 原文的前提写作" (S (⊢ ((quo Γ) (ap ante (quo A))) (: M (ang (ap succ (quo B)))))) ", 漏掉了变量" $x ".}")
   (P "以这种方式使用聚焦, 允许我们建立一个双射: 如果" $M "是一个证明" (S 𝒟) "的表示, 那么"
      (S (ap impR (quo A) (quo B) (λ x (M x)))) "也会是一个证明的表示. 反过来, 如果" (S (⊢ ((quo Γ)) (: M (ang (ap succ C))))) ", 那么" $M
      "必定是签名" (S Σ) "中所编码的推理规则之一的证明项. 在每种情形下, 对于前提中的未知对象, 同样的事情也必定成立, "
      "因而我们可以系统地将良类型的项翻译为相继式演算的证明.")
   (P "让我们再看一个例子, 即推出的左规则."
      (Rules '(⊃L Γ A B C))
      "我们猜想"
      (Sig '(: impL (Π (: A prop) (Π (: B prop) (adj Π (: C prop) ".")))) '(4 (→ (ap succ A) (paren (→ (ap ante B) (ap succ C))))) '(4 (→ (ap (→ (ap ante (ap imp A B)) (ap succ C))))))
      "我们不会过一遍聚焦的细节, 但我们最终得到的是"
      (Rules '(infer #f (⊢ ((quo Γ) (: x (ap ante (quo (⊃ A B))))) (: (ap impL (quo A) (quo B) (quo C) M (λ y (N y)) x) (ang (ap succ (quo C)))))
               (⊢ ((quo Γ)) (: M (ang (ap succ (quo A)))))
               (⊢ ((quo Γ) (: y (ap ante (quo B)))) (: (N y) (ang (ap succ (quo C)))))))
      "我们在这里看到, 对于结构相继式演算的编码关键性地依赖于LF元语言也是结构的这一事实. 所以, " $x "在" $M "和" $N
      "中都可以有出现, 就像假设" (S (⊃ A B)) "可以在相继式演算规则的两个前提中被再次使用一样.")
   (P "你或许还会注意到, 在不计显式的命题以及参数顺序的情况下, 这恰好就是我们在作业2中对于有序证明所用的证明项表示. "
      "当然, 这绝非巧合. 在诸如LF的逻辑框架的实际实现中, 构造子的类型为" (S prop)
      "的参数可以省略, 由实现根据上下文来确定. 一般而言, 对于LF这个问题是不可判定的, 可能需要程序员提供更多的信息, "
      "但在绝大多数情形下, 施加于它们之上的约束已经足够了.")
   (P "我们可以看到, 对象逻辑 (目前是结构的) 中的证明检查如何能够归约为对LF (也是结构的) 中的证明表示进行类型检查. "
      "而且, 这个表示是证明与某个签名 (证明系统的编码) 和特定上下文 (前件的编码) 之上的良类型的项之间的一个双射.")
   (P "在继续之前, 让我们回头看看" (S impR) "的类型."
      (Sig '(: impR (Π (: A prop) (adj Π (: B prop) "."))) '(4 (paren (→ (ap ante A) (ap succ B)))) '(4 (→ (ap succ (ap imp A B)))))
      "{译注: 原文此处的" $A "和" $B "都带有表示函数的记号, 即写作" (S (quo A)) "和" (S (quo B)) ", 应为笔误.} "
      "前一段提到的这个编码的适当性, 关键性地依赖于这里的函数空间是弱的这一事实. "
      "例如, 一个函数不能检查其参数的结构, 并根据它来决定结果. 相反, 类型为" (S (→ A B)) "的对象必定是" (S (λ x (M x)))
      ", 它在" $x "上是参数化的, 从而" (S (M N)) "就只是在" (S (M x)) "中以" $N "对" $x
      "进行遗传替换的结果, 而没有更进一步的计算.")
   (Sec "21.3" "一个线性逻辑框架")
   (P "当编码一个亚结构类型系统时, 我们在前一节中所例示的方法论对于LF就不再奏效了. 这是因为具有形式" (S (: x (ap ante (quo A))))
      "的LF前件是结构的, 所以我们不能将其用于线性逻辑的线性前件. 最直接的解决方案是推广框架, 使其也容许线性前件. "
      "我们不能丢掉非线性函数, 所以这个框架会是一个混合的线性/非线性类型论, 称为线性LF (Linear LF, 或简称LLF) "
      (Cp "cervesato96" "cervesato02llf") ".")
   (P "就我们现在关于伴随逻辑所知的而言, 我们或许会以不同的方式设计这个框架. 我们从只添加线性函数类型开始, "
      "而让语言的其余部分保持不变; 之后我们还会需要再添加一种类型. 我们也直接将" $lambda "抽象复用于线性函数, 将脊"
      (S (paren (seq M S))) "复用于线性应用, 因为这种歧义在这里无关紧要."
      (MB+ (STab #:attr* '((columnspacing "1.5em 0.6em 0.6em")) "left left center left"
                 (list "负类型" '(cm A B) '::= '(alt P (→ A B) (Π (: x A) (B x)) (red (⊸ A B))))
                 (list "稳定前件" 'Δ '::= '(alt · (cm Δ (: x_𝖲 A)) (red (cm Δ (: x_𝖫 A)))))))
      "稳定前件可以是结构的" (S (: x_𝖲 A)) ", 也可以是线性的" (S (: x_𝖫 A))
      ". 签名中的所有声明仍然是结构的: 即使在线性逻辑中, 推理规则也可以使用多次.")
   (P "聚焦的运作与之前类似" -- "我们只突出两条规则, 它们体现了线性左规则与非线性左规则之间的关键差异, 即"
      (S →L) "的第一个前提只能依赖于结构前件."
      (Rules* '((infer →L (⊢ (Γ_𝖲 Δ^ (brack (→ A B))) (: (seq M S) δ))
                 (⊢ (Γ_𝖲) (: M (brack A)))
                 (⊢ (Γ_𝖲 Δ^ (brack B)) (: S δ))))
              '((infer ⊸L (⊢ (Γ_𝖲 Δ Δ^ (brack (⊸ A B))) (: (seq M S) δ))
                 (⊢ (Γ_𝖲 Δ) (: M (brack A)))
                 (⊢ (Γ_𝖲 Δ^ (brack B)) (: S δ)))))
      "{译注: 原文中" (S ⊸L) "的第二个前提写作" (S (⊢ (Γ_𝖲 Δ^ (brack B)) (: (seq M S) δ))) ", 应为笔误.} "
      "在这两条规则的第一个前提中, 对" $A "的聚焦都会立即失去, 因为框架完全由负类型构成. 后件" $delta
      "总会是一个悬置的负原子" (S (ang P)) ", 和LF一样.")
   (P "作为我们的例子, 我们使用 (纯粹线性的) 半公理相继式演算 (SAX). 我们将一个证明"
      (Rules '(over 𝒟 (⊢ (A_1 ... A_n) C)))
      "表示为"
      (MS (⊢ ((: (_^ x 𝖫 1) (ap ante (quo A_1))) ... (: (_^ x 𝖫 n) (ap ante (quo A_n)))) (: (quo 𝒟) (ang (ap succ (quo C))))))
      "线性推出的右规则与我们在结构情形下所见的平行, 但左规则被替换为公理"
      (Rules '(⊸X A B))
      "这稍微简化了表示."
      (Sig '(: lolli (→ prop (→ prop prop))))
      (Sig '(: lolliR (Π (: A prop) (adj Π (: B prop) "."))) '(4 (paren (⊸ (ap ante A) (ap succ B)))) '(4 (⊸ (ap succ (ap lolli A B)))))
      (Sig '(: lolliX (Π (: A prop) (adj Π (: B prop) "."))) '(4 (⊸ (ap ante A) (⊸ (ap ante (ap lolli A B)) (ap succ B)))))
      "恒等与这条公理类似."
      (Sig '(: id (Π (: A prop) (⊸ (ap ante A) (ap succ A))))))
   (P "加性合取呈现出一个新的挑战."
      (Rules '(&R Δ A B) '(&X_1 A B) '(&X_2 A B))
      "这里的挑战是如何将前件" (S Δ) (Q "复制") "到规则" (S &R)
      "的两个前提中去. 在我们到目前为止所拥有的框架中, 没有容易的方式来达成这一点. 幸运的是, 外部选择是负的, "
      "所以我们可以直接将其添加到框架之中, 而不会过多地扰动它的结构."
      (MB+ (STab #:attr* '((columnspacing "1.5em 0.6em 0.6em")) "left left center left"
                 (list "负类型" '(cm A B) '::= '(alt P (→ A B) (Π (: x A) (B x)) (red (⊸ A B)) (red (& A B))))
                 (list "对象" 'M '::= '(alt (ap c S) (ap x S) (λ x (M x)) (red (paren M_1 M_2))))
                 (list "脊" 'S '::= '(alt (seq M S) () (red (seq π_1 S)) (red (seq π_2 S))))
                 (list "稳定前件" 'Δ '::= '(alt · (cm Δ (: x_𝖲 A)) (red (cm Δ (: x_𝖫 A)))))))
      "有了这个添加, 我们可以定义"
      (Sig '(: with (→ prop (→ prop prop))))
      (Sig '(: withR (Π (: A prop) (adj Π (: B prop) "."))) '(4 (paren (& (ap succ A) (ap succ B)))) '(4 (⊸ (ap succ (ap with A B)))))
      (Sig '(: withX_1 (Π (: A prop) (adj Π (: B prop) "."))) '(4 (⊸ (ap ante (ap with A B)) (ap succ A))))
      (Sig '(: withX_2 (Π (: A prop) (adj Π (: B prop) "."))) '(4 (⊸ (ap ante (ap with A B)) (ap succ B))))
      "{译注: 原文的最后一个声明也写作" (S withX_1) ", 应为笔误.} "
      "因为在" (S (& (ap succ A) (ap succ B))) "上的右反演会将所有线性前件传播到两个前提, 所以"
      (Rules '(<== (&R Δ A B) (over 𝒟 _) (over ℰ _)))
      "的翻译"
      (MS (: (ap withR (quo A) (quo B) (paren (quo 𝒟) (quo ℰ))) (ang (ap succ (ap with (quo A) (quo B))))))
      "具有适当的类型.")
   (P "如果我们还将切"
      (Rules '(cut Δ Δ^ A C))
      "编码为"
      (Sig '(: cut (Π (: A prop) (adj Π (: C prop) "."))) '(3 (⊸ (ap succ A) (paren (⊸ (ap ante A) (ap succ C))))) '(3 (⊸ (ap succ C))))
      "{译注: 原文此处的第二个量化写作" (S (Π (: B prop))) ", 应为笔误.} "
      "那么我们就可以, 例如, 证明通常的相继式演算左规则在SAX中是可推导的. 推导"
      (Rules '(as (⊢ (Δ (& A B)) C) (<== (cut ((& A B)) Δ A C) (&X_1 A B) _)))
      "变成"
      (MB+ (STab #:attr* '((columnspacing "0")) "left left"
                 (list '(⊢ (row (paren (λ f (λ y (ap cut (quo A) (quo C) (ap withX_1 (quo A) (quo B) y) (λ x (ap f x)))))) :)) (Ind 0.3 '(paren (⊸ (ap ante (quo A)) (ap succ (quo C))))))
                 (list "" (Ind 0.3 (Cont '(⊸ (ap (⊸ (ap ante (ap with (quo A) (quo B))) (ap succ (quo C)))))))))))
   (Sec "21.4" "元理论推理")
   (P "使用高层次编码的一个回报是, 它们可以使优雅而简明的元理论推理成为可能 " (Cp "schurmann00")
      ". 对于亚结构逻辑, 人们对此的理解要少得多, 而我相信Jason Reed使用资源语义的博士论文 " (Cp "reed09")
      " 目前大概是最高水准, 尽管更近期的使用完全不同技术的工作也是有前途的 " (Cp "sano23" "crary10") ".")
   (P "让我们首先考虑结构的情形, 并让我们假定已经形式化了" (Em "不带切规则")
      "的相继式演算. 那么, 在某个非形式化的层次上, 切的 (构造性的!) 可容许性证明会对应于一个函数, 它从" $A
      "的一个证明以及从" $A "到" $C "的一个证明, 得到" $C "的一个证明. 在LF中, 这或许会写作"
      (Sig '(: cutadmit (Π (: A prop) (adj Π (: C prop) "."))) '(5 (→ (ap succ A) (→ (→ (ap ante A) (ap succ C)) (ap succ C)))))
      "不幸的是, 这样一个函数在LF中是不可表示的, 因为它必须对" (S (ap succ A)) "的证明以及" (S (→ (ap ante A) (ap succ C)))
      "的假言证明区分所有不同的情形. 允许这样的情形区分会摧毁编码的适当性, 尽管存在诸如" $M2+ " " (Cp "schurmann00")
      " 和Beluga " (Cp "pientka15") " 这样支持多种不同函数空间的系统. 在Twelf " (Cp "pfenning99")
      " 中, 解决方案是转而将元理论证明表示为一个" (Em "关系") "."
      (Sig '(: cutadmit (Π (: A prop) (adj Π (: C prop) "."))) '(5 (→ (ap succ A) (→ (→ (ap ante A) (ap succ C)) (ap succ C)))) '(5 (→ (ap (bf type)))))
      "然后我们可以检查这个关系的性质以验证我们的定理. 具体来说, 它应该在" $A ", " $C
      "以及两个给定的推导上是完全的. 你可以在以下两篇论文中读到更多有关内容 " (Cp "pfenning95" "pfenning00") ".")
   (P "原来, 这种关系式的方法相当一般, 在Twelf的发行版以及网站上有许多例子和案例研究. "
      (Fn (Href "http://twelf.org/" "http://twelf.org/")))))
